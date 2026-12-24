# utils/db_jobs.R
#
# Long background jobs of the app (design/phase3_certificates_spec.md 4.2, F11; WP5 unit B1): a batch run, a batch
# save, a bulk approval. Built on the package's lcqc_job_start() / lcqc_job_status() / lcqc_job_result() /
# lcqc_job_cancel() (R/batch_job.R). db_bg_task() (utils/db_pages.R) stays for short tasks with a progress modal.
#
#   db_bg_job(kind, workdir, fun, args, session, on_done, on_error, label)
#       starts the job (one callr worker, no modal) and returns its handle, or NULL when a job of this kind is still
#       running in this session (an alert says so) or the start failed (on_error / the alert). The status is polled
#       every second ('later'); exactly one of on_done(value) / on_error(condition) is called when it ends (isolated,
#       in the session's domain; the condition keeps its class). With the option lcqc.bg_sync = TRUE (tests) the job
#       runs at once in this process and writes the same files. The worker ends with the session.
#       Worker rules (the worker loads only lcqc, without the app and without export_all): 'fun' is the name of an
#       lcqc function or a self-contained function that calls lcqc:: (and lcqc:::) only; 'args' are plain values
#       (a database object is a plain list and can be sent; an open DBI connection cannot). A function that writes
#       no state.json of its own reports progress with the writer of db_job_progress(workdir), passed in 'args'.
#   db_bg_job_cancel(job, session)   writes STOP into the job's folder (a handle, a kind or a folder); the worker
#                                    finishes the current item and stops
#   db_bg_jobs(session)              kind -> list(running, done, total, label, ok, error, workdir), read reactively
#   db_job_progress(workdir)         a writer function(done, total, label = NULL) of workdir/state.json in the format
#                                    lcqc_job_status() reads (self-contained: it can be sent to the worker)
#   db_job_badge_server(input, output, session, i18n)   renders the root output$db_job_badge ("Batch B-...: 7/20");
#                                    a click calls session$userData$lcqc_db_actions$job_show(kind)

`%||%` <- function(x, y) if (is.null(x)) y else x

.db_jobs_init <- function(session) {
  ud <- session$userData
  if (is.null(ud$lcqc_jobs)) {
    ud$lcqc_jobs <- new.env(parent = emptyenv())
    ud$lcqc_jobs_rev <- shiny::reactiveVal(0L)
    if (is.function(session$onSessionEnded)) {
      jobs <- ud$lcqc_jobs
      session$onSessionEnded(function() {
        for (k in ls(jobs)) {
          p <- jobs[[k]]$job$process
          if (!is.null(p)) try(p$kill(), silent = TRUE)
        }
      })
    }
  }
  ud$lcqc_jobs
}

.db_jobs_bump <- function(session) {
  rv <- session$userData$lcqc_jobs_rev
  if (is.function(rv)) rv(shiny::isolate(rv()) + 1L)
  invisible(NULL)
}

db_bg_job <- function(kind, workdir, fun, args = list(), session = shiny::getDefaultReactiveDomain(), on_done = NULL,
                      on_error = NULL, label = NULL) {
  jobs <- .db_jobs_init(session)
  tr <- db_tr(session)
  old <- jobs[[kind]]
  if (!is.null(old) && isTRUE(old$running)) {
    db_alert(session, old$label %||% tr("Background task"),
             tr("This task is still running. Wait for it to finish or stop it first."), "warning")
    return(invisible(NULL))
  }
  deliver <- function(cb, x) {
    tryCatch(shiny::isolate(shiny::withReactiveDomain(session, {
      if (is.function(cb)) cb(x) else if (inherits(x, "condition")) db_handle_condition(x, session, state_change = FALSE)
    })), error = function(e) message("LCQC: error in a background job callback: ", conditionMessage(e)))
  }
  job <- tryCatch(lcqc::lcqc_job_start(kind, workdir, fun, args, sync = isTRUE(getOption("lcqc.bg_sync", FALSE))),
                  error = function(e) e)
  if (inherits(job, "condition")) {
    deliver(on_error, job)
    return(invisible(NULL))
  }
  entry <- list(job = job, kind = kind, label = label, workdir = job$workdir, running = TRUE, done = NA_real_,
                total = NA_real_, ok = NA, error = NA_character_, started_at = Sys.time())
  update <- function(st) {
    e <- jobs[[kind]]
    if (is.null(e) || !identical(e$job$started_at, job$started_at) || !identical(e$job$workdir, job$workdir)) return(FALSE)
    changed <- !identical(e$running, st$running) || !identical(e$done, st$done) || !identical(e$total, st$total)
    e$running <- isTRUE(st$running)
    e$done <- st$done
    e$total <- st$total
    if (!e$running) {
      e$ok <- st$ok
      e$error <- st$error
    }
    jobs[[kind]] <- e
    if (changed || !e$running) .db_jobs_bump(session)
    TRUE
  }
  finish <- function() {
    res <- tryCatch(list(ok = TRUE, value = lcqc::lcqc_job_result(job)), error = function(e) list(ok = FALSE, error = e))
    if (isTRUE(res$ok)) deliver(on_done, res$value) else deliver(on_error, res$error)
  }
  jobs[[kind]] <- entry
  .db_jobs_bump(session)
  if (is.null(job$process)) {
    # (run at once: the result is in the handle)
    update(lcqc::lcqc_job_status(job))
    finish()
    return(invisible(job))
  }
  poll <- function() {
    st <- tryCatch(lcqc::lcqc_job_status(job), error = function(e) NULL)
    if (is.null(st)) return(later::later(poll, 1))
    if (!update(st)) return(invisible(NULL))
    if (isTRUE(st$running)) return(later::later(poll, 1))
    finish()
  }
  later::later(poll, 1)
  invisible(job)
}

db_bg_job_cancel <- function(job, session = shiny::getDefaultReactiveDomain()) {
  if (is.character(job) && length(job) == 1L && !is.null(session)) {
    e <- .db_jobs_init(session)[[job]]
    if (!is.null(e)) job <- e$job
  }
  if (is.null(job)) return(invisible(FALSE))
  ok <- tryCatch(lcqc::lcqc_job_cancel(job), error = function(e) FALSE)
  invisible(isTRUE(ok))
}

db_bg_jobs <- function(session = shiny::getDefaultReactiveDomain()) {
  jobs <- .db_jobs_init(session)
  session$userData$lcqc_jobs_rev()
  out <- lapply(ls(jobs), function(k) {
    e <- jobs[[k]]
    list(running = isTRUE(e$running), done = e$done, total = e$total, label = e$label, ok = e$ok, error = e$error,
         workdir = e$workdir)
  })
  names(out) <- ls(jobs)
  out
}

db_job_progress <- function(workdir) {
  workdir <- normalizePath(workdir, winslash = "/", mustWork = FALSE)
  f <- eval(bquote(function(done, total, label = NULL) {
    lcqc:::.lcqc_batch_write_json(list(n_done = done, n_total = total, label = label,
                                       updated_at = lcqc:::lcqc_now_utc()),
                                  lcqc:::.lcqc_batch_path(.(workdir), "state"))
    invisible(NULL)
  }), envir = globalenv())
  f
}

# The text of a running job for the badge: "<label>: <done>/<total>".
db_job_badge_text <- function(job, tr = function(x) x) {
  lab <- job$label %||% tr("Background task")
  n <- suppressWarnings(as.numeric(job$total))
  d <- suppressWarnings(as.numeric(job$done))
  if (length(n) && !is.na(n)) paste0(lab, ": ", if (length(d) && !is.na(d)) d else 0, "/", n) else lab
}

db_job_badge_server <- function(input, output, session, i18n = NULL) {
  .db_jobs_init(session)
  tr <- function(x) if (is.null(i18n)) x else i18n$t(x)
  output$db_job_badge <- renderUI({
    jobs <- db_bg_jobs(session)
    run <- Filter(function(j) isTRUE(j$running), jobs)
    if (!length(run)) return(NULL)
    tagList(lapply(names(run), function(k) {
      tags$a(href = "#", class = "lcqc-db-job-badge", `data-kind` = k,
             style = "margin-left: 10px; text-decoration: none; color: #555;",
             title = tr("Show the task"),
             onclick = sprintf("Shiny.setInputValue('db_job_badge_click', '%s', {priority: 'event'}); return false;", k),
             icon("spinner", class = "fa-spin"), " ", db_job_badge_text(run[[k]], tr))
    }))
  })
  observeEvent(input$db_job_badge_click, {
    k <- as.character(input$db_job_badge_click)
    act <- session$userData$lcqc_db_actions$job_show
    if (is.function(act)) act(k)
  })
  invisible(NULL)
}
