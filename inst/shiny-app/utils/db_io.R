# utils/db_io.R
#
# The background I/O process of a Shiny session (design/phase2_database_spec.md 3.3, 3.6, 4.4; critiques 7 and 26).
# File work on the database folder that can block (reachability probe, lock probe, opening, archive copies, trace
# cache) runs in one persistent callr::r_session per Shiny session, as a job with a time limit, polled every 200 ms
# with 'later'. The Shiny process never waits: on a time limit the process is killed, a new one is started and the
# caller gets an 'lcqc_io_timeout' condition (the save then goes to the outbox).
#
#   db_io_start(session)    starts the process without waiting (R start-up never counts against a time limit);
#                           called when a database is configured. Idempotent.
#   db_io_job(fun, args = list(), timeout = 3, on_done, on_timeout, on_error, session, label)
#                           runs fun(<args>) in the process. 'fun' must be self-contained (it is sent to another R
#                           process: use lcqc::name, never objects of the app). The time limit counts from the
#                           job's start in the already running process. Exactly one callback is called, in the
#                           session's reactive domain and isolated:
#                             on_done(value)   fun returned 'value'
#                             on_error(cnd)    fun raised 'cnd' (its class is kept, e.g. lcqc_db_cloud_path)
#                             on_timeout(cnd)  time limit reached; cnd has class 'lcqc_io_timeout'
#                           A missing on_error / on_timeout writes the condition to the console. Jobs of one
#                           session run one after the other (a queue). Returns the job id invisibly.
#   db_io_stop(session)     kills the process (done automatically when the session ends).
#   db_io_timeout_cnd(timeout, label)   the 'lcqc_io_timeout' condition.
#
# Options: lcqc.db_io_sync = TRUE runs jobs at once in the Shiny process (no time limit; for tests and when callr is
# not installed); lcqc.db_io_poll_ms (default 200). In a development session (lcqc loaded with pkgload::load_all) the
# background process loads the same source tree, so jobs see the package under development.

# A job's result is returned as a value (never as a callr error), so its condition keeps its class.
.db_io_wrap <- function(fun, args) {
  tryCatch(list(ok = TRUE, value = do.call(fun, args)), error = function(e) list(ok = FALSE, error = e))
}

db_io_timeout_cnd <- function(timeout, label = NULL) {
  structure(class = c("lcqc_io_timeout", "lcqc_error", "error", "condition"),
            list(message = paste0("The database folder did not answer within ", timeout, " s",
                                  if (!is.null(label)) paste0(" (", label, ")"), "."),
                 call = NULL, timeout = timeout, label = label))
}

# The I/O state of a session (an environment in session$userData).
.db_io_state <- function(session) {
  ud <- session$userData
  if (is.null(ud$lcqc_db_io)) {
    io <- new.env(parent = emptyenv())
    io$proc <- NULL
    io$phase <- "none"      # none | starting | init | idle | busy
    io$queue <- list()
    io$current <- NULL
    io$n <- 0L
    io$session <- session
    ud$lcqc_db_io <- io
    if (is.function(session$onSessionEnded)) session$onSessionEnded(function() db_io_stop(session))
  }
  ud$lcqc_db_io
}

.db_io_sync <- function() isTRUE(getOption("lcqc.db_io_sync", FALSE)) || !requireNamespace("callr", quietly = TRUE)

.db_io_later <- function(fun, delay) later::later(fun, delay)

# The source tree of lcqc when it is loaded with pkgload::load_all() (NULL for an installed package).
# An installed package also has a folder R and a DESCRIPTION, but no .R files in R (R/lcqc.rdb instead) and a
# Meta/package.rds: load_all() on it gives the background process an EMPTY lcqc namespace, so that every job failed
# ("'lcqc_db_status' is not an exported object") and the database showed as offline wherever pkgload was installed
# (R users with devtools; the desktop bundle has no pkgload). 'p': the folder to look at (for tests).
.db_io_dev_path <- function(p = tryCatch(getNamespaceInfo("lcqc", "path"), error = function(e) NULL)) {
  if (isFALSE(getOption("lcqc.db_io_dev", TRUE))) return(NULL)   # (tests of the process itself: no package needed)
  if (is.null(p) || !length(p) || is.na(p[1])) return(NULL)
  src <- file.exists(file.path(p, "R", "db_connect.R")) && file.exists(file.path(p, "DESCRIPTION")) &&
    !file.exists(file.path(p, "Meta", "package.rds"))
  if (src && requireNamespace("pkgload", quietly = TRUE)) p else NULL
}

db_io_start <- function(session = shiny::getDefaultReactiveDomain()) {
  io <- .db_io_state(session)
  if (.db_io_sync()) return(invisible(io))
  if (!is.null(io$proc) && isTRUE(tryCatch(io$proc$is_alive(), error = function(e) FALSE))) return(invisible(io))
  io$proc <- tryCatch(callr::r_session$new(wait = FALSE), error = function(e) {
    message("LCQC: the background process could not be started (", conditionMessage(e), ")")
    NULL
  })
  io$phase <- if (is.null(io$proc)) "none" else "starting"
  io$started_at <- Sys.time()
  if (!is.null(io$proc)) .db_io_tick(io)
  invisible(io)
}

db_io_stop <- function(session = shiny::getDefaultReactiveDomain()) {
  io <- session$userData$lcqc_db_io
  if (is.null(io)) return(invisible(NULL))
  if (!is.null(io$proc)) try(io$proc$kill(), silent = TRUE)
  if (!is.null(io$proc)) try(io$proc$close(), silent = TRUE)
  io$proc <- NULL
  io$phase <- "none"
  io$queue <- list()
  io$current <- NULL
  invisible(NULL)
}

# Calls a job's callback in the session's reactive domain; an error in it never reaches the event loop.
.db_io_deliver <- function(io, cb, x, default_msg) {
  run <- function() {
    if (is.function(cb)) cb(x) else if (!is.null(default_msg)) message("LCQC: ", default_msg, ": ", conditionMessage(x))
  }
  tryCatch(shiny::isolate(shiny::withReactiveDomain(io$session, run())),
           error = function(e) message("LCQC: error in a database job callback: ", conditionMessage(e)))
  invisible(NULL)
}

db_io_job <- function(fun, args = list(), timeout = 3, on_done = NULL, on_timeout = NULL, on_error = NULL,
                      session = shiny::getDefaultReactiveDomain(), label = NULL) {
  io <- .db_io_state(session)
  io$n <- io$n + 1L
  job <- list(id = io$n, fun = fun, args = args, timeout = timeout, on_done = on_done, on_timeout = on_timeout,
              on_error = on_error, label = label)
  if (.db_io_sync()) {
    res <- .db_io_wrap(fun, args)
    if (isTRUE(res$ok)) .db_io_deliver(io, on_done, res$value, NULL)
    else .db_io_deliver(io, on_error, res$error, "a database job failed")
    return(invisible(job$id))
  }
  # (sent to another process: a closure's environment is not sent along, only the function and its arguments)
  if (is.function(fun) && !is.primitive(fun) && !isNamespace(environment(fun))) environment(job$fun) <- globalenv()
  io$queue[[length(io$queue) + 1L]] <- job
  if (is.null(io$proc) || !isTRUE(tryCatch(io$proc$is_alive(), error = function(e) FALSE))) db_io_start(session)
  .db_io_tick(io)
  invisible(job$id)
}

# One step of the state machine: finish the start-up, start the next job, poll the running one.
.db_io_tick <- function(io) {
  if (isTRUE(io$scheduled)) return(invisible(NULL))
  step <- function() {
    io$scheduled <- FALSE
    .db_io_step(io)
  }
  io$scheduled <- TRUE
  .db_io_later(step, getOption("lcqc.db_io_poll_ms", 200) / 1000)
  invisible(NULL)
}

.db_io_step <- function(io) {
  p <- io$proc
  if (is.null(p)) {
    # the process could not be started: the jobs fail at once
    jobs <- io$queue
    io$queue <- list()
    for (j in jobs) .db_io_deliver(io, j$on_error, simpleError("The background process could not be started."),
                                   "a database job failed")
    return(invisible(NULL))
  }
  if (io$phase %in% c("starting", "init")) {
    state <- tryCatch(p$poll_process(0), error = function(e) "error")
    if (identical(state, "ready")) {
      tryCatch(p$read(), error = function(e) NULL)
      dev <- if (identical(io$phase, "starting")) .db_io_dev_path() else NULL
      if (!is.null(dev)) {
        io$phase <- "init"
        tryCatch(p$call(function(path) {
          suppressMessages(pkgload::load_all(path, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
          TRUE
        }, list(path = dev)), error = function(e) io$phase <- "idle")
      } else {
        io$phase <- "idle"
      }
    } else if (identical(state, "error") || as.numeric(difftime(Sys.time(), io$started_at, units = "secs")) > 120) {
      try(p$kill(), silent = TRUE)
      io$proc <- NULL
      io$phase <- "none"
      return(.db_io_step(io))
    }
    if (!identical(io$phase, "idle")) return(.db_io_tick(io))
  }
  if (identical(io$phase, "idle") && length(io$queue)) {
    job <- io$queue[[1]]
    io$queue <- io$queue[-1]
    io$current <- job
    io$job_t0 <- Sys.time()
    started <- tryCatch({
      p$call(.db_io_wrap, list(fun = job$fun, args = job$args))
      TRUE
    }, error = function(e) e)
    if (!isTRUE(started)) {
      io$current <- NULL
      .db_io_deliver(io, job$on_error, started, "a database job failed")
      return(.db_io_step(io))
    }
    io$phase <- "busy"
    return(.db_io_tick(io))
  }
  if (identical(io$phase, "busy")) {
    job <- io$current
    state <- tryCatch(p$poll_process(0), error = function(e) "error")
    if (identical(state, "ready")) {
      out <- tryCatch(p$read(), error = function(e) list(error = e))
      io$current <- NULL
      io$phase <- "idle"
      res <- out$result
      if (!is.null(out$error) || !is.list(res)) {
        .db_io_deliver(io, job$on_error, if (inherits(out$error, "condition")) out$error else
          simpleError("The background process failed."), "a database job failed")
      } else if (isTRUE(res$ok)) {
        .db_io_deliver(io, job$on_done, res$value, NULL)
      } else {
        .db_io_deliver(io, job$on_error, res$error, "a database job failed")
      }
    } else if (as.numeric(difftime(Sys.time(), io$job_t0, units = "secs")) > job$timeout || identical(state, "error")) {
      # time limit: kill the process (whatever it waits for), start a new one, report the timeout
      try(p$kill(), silent = TRUE)
      try(p$close(), silent = TRUE)
      io$proc <- NULL
      io$current <- NULL
      io$phase <- "none"
      db_io_start(io$session)
      .db_io_deliver(io, job$on_timeout, db_io_timeout_cnd(job$timeout, job$label), "a database job timed out")
    }
    if (!is.null(io$current) || length(io$queue) || io$phase %in% c("starting", "init")) return(.db_io_tick(io))
    return(invisible(NULL))
  }
  if (length(io$queue)) .db_io_tick(io)
  invisible(NULL)
}
