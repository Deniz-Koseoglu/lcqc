#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#BACKGROUND JOBS (design/phase3_certificates_spec.md 4.2, F11): a long package call (a batch run, a batch save, a bulk
#approval) in its own R process (callr::r_bg), with its progress in the job's working folder. The app's db_bg_job()
#(utils/db_pages.R, WP5) wraps these functions: it polls lcqc_job_status() every second for the status-bar badge and
#the wizard, cancels with lcqc_job_cancel() and keeps one running job per kind and session. With the option
#lcqc.bg_sync = TRUE (tests) the job runs at once in this process and writes the same files.
#
#A job's folder holds what its function writes (a batch: plan.json, state.json, ...); beside it,
#.<folder>.<kind>.result.rds keeps the function's value or error as the worker left it, so that a later session can
#still read how the job ended (not in the folder: a batch save removes it).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The source folder of lcqc when it is loaded with pkgload::load_all() (a worker then loads the same sources), else
#NULL (the worker loads the installed package)
.lcqc_dev_path <- function() {
  p <- tryCatch(getNamespaceInfo("lcqc", "path"), error = function(e) NULL)
  if (is.null(p) || !file.exists(file.path(p, "DESCRIPTION"))) return(NULL)
  if (!length(list.files(file.path(p, "R"), pattern = "[.][Rr]$"))) return(NULL)
  if (!requireNamespace("pkgload", quietly = TRUE)) return(NULL)
  p
}

#The file a job's result is kept in: beside its working folder (".<folder>.<kind>.result.rds"), not in it, because a
#batch save removes the working folder once its files are archived (review of WP3)
.lcqc_job_result_path <- function(workdir, kind) {
  wd <- normalizePath(workdir, winslash = "/", mustWork = FALSE)
  file.path(dirname(wd), paste0(".", basename(wd), ".", kind, ".result.rds"))
}

#Keep a job's result: written to a temporary file and renamed; a failure to write it is no error of the job
.lcqc_job_keep <- function(res, result_path) {
  tryCatch({
    dir.create(dirname(result_path), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(result_path, ".tmp")
    saveRDS(res, tmp)
    unlink(result_path)
    if (!file.rename(tmp, result_path)) {
      file.copy(tmp, result_path, overwrite = TRUE)
      unlink(tmp)
    }
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
}

#What the worker runs: loads lcqc (the same sources as the caller's when it was loaded from them), calls the function
#and keeps the result beside the job's folder. Its environment is the global one, so that callr does not load the
#installed lcqc before the sources.
.lcqc_job_worker <- function(fun, args, dev, result_path) {
  if (!is.null(dev)) {
    suppressMessages(pkgload::load_all(dev, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE, export_all = FALSE))
  } else {
    loadNamespace("lcqc")
  }
  f <- if (is.character(fun)) get(fun, envir = asNamespace("lcqc"), mode = "function") else fun
  res <- tryCatch(list(ok = TRUE, value = do.call(f, args)), error = function(e) list(ok = FALSE, error = e))
  get(".lcqc_job_keep", envir = asNamespace("lcqc"))(res, result_path)
  res
}

#' @title Run a long task in the background
#'
#' @description Starts a package function (a batch run, a batch save) in its own R process with its progress in a
#' working folder (design/phase3_certificates_spec.md 4.2), checks on it, stops it between items and collects its
#' result. The app's \code{db_bg_job()} is built on these functions.
#'
#' @param kind What the job does, a short name such as \code{"batch_run"} (its result is kept beside the working
#' folder, in \code{.<folder>.<kind>.result.rds}: a batch save removes the folder).
#' @param workdir The job's working folder (the batch's), created when missing.
#' @param fun The function: the name of an lcqc function (e.g. \code{"lcqc_batch_run"}), or a function (it must not
#' need anything but its arguments).
#' @param args The arguments, a named \code{list} (sent to the worker: an open database connection cannot be sent;
#' give its path and open it in the function).
#' @param sync \code{TRUE}: run at once in this process (option \code{lcqc.bg_sync}, for tests), writing the same
#' files. Also when the package callr is not installed.
#'
#' @return \code{lcqc_job_start()}: a job handle (class \code{lcqc_job}): \code{kind}, \code{workdir}, \code{process}
#' (the \code{callr} process, \code{NULL} when run at once), \code{started_at}.
#'
#' \code{lcqc_job_status()}: a \code{list}: \code{kind}, \code{running} (the worker is alive), \code{finished}
#' (its result is there), \code{ok} (\code{NA} until finished), \code{error} (the message), \code{state} (the
#' folder's \code{state.json}, \code{NULL} when the function writes none), \code{save} (kind \code{"batch_save"}: the
#' folder's \code{save.json}, the progress \code{\link{lcqc_db_batch_save}} writes, else \code{NULL}), \code{done} and
#' \code{total} (items done and to do: from \code{save.json} for kind \code{"batch_save"} when it is there, else from
#' \code{state.json}).
#'
#' \code{lcqc_job_result()}: the function's value; its error is raised again. \code{NULL} while it runs (or, with
#' \code{wait = TRUE}, after waiting for it).
#'
#' \code{lcqc_job_cancel()}: writes \code{STOP} into the working folder (the batch stops before its next item);
#' \code{TRUE}, invisibly.
#'
#' @details One worker per job; it ends when this R process ends (the app closes): a batch is then continued from its
#' folder (\code{\link{lcqc_batch_run}} again on it). A job started again on the same folder skips the items its
#' \code{state.json} marks done.
#'
#' @seealso \code{\link{lcqc_batch_run}}, \code{\link{lcqc_batch_load}}
#' @export
#'
#' @examples
#' \dontrun{
#' job <- lcqc_job_start("batch_run", workdir, "lcqc_batch_run",
#'                       list(plan = plan, method = def, workdir = workdir))
#' lcqc_job_status(job)$done
#' lcqc_job_cancel(job)
#' batch <- lcqc_job_result(job, wait = TRUE)
#' }
lcqc_job_start <- function(kind, workdir, fun, args = list(), sync = getOption("lcqc.bg_sync", FALSE)) {
  if (!is.character(kind) || length(kind) != 1L || !grepl("^[A-Za-z0-9_]+$", kind)) {
    stop("'kind' must be a short name (letters, digits, _).", call. = FALSE)
  }
  if (!is.character(workdir) || length(workdir) != 1L || is.na(workdir)) stop("'workdir' must be a folder.", call. = FALSE)
  if (!(is.function(fun) || (is.character(fun) && length(fun) == 1L))) stop("'fun' must be a function or its name.", call. = FALSE)
  if (!is.list(args)) stop("'args' must be a list.", call. = FALSE)
  dir.create(workdir, recursive = TRUE, showWarnings = FALSE)
  rp <- .lcqc_job_result_path(workdir, kind)
  unlink(rp)
  job <- list(kind = kind, workdir = normalizePath(workdir, winslash = "/", mustWork = FALSE), process = NULL,
              started_at = lcqc_now_utc())
  class(job) <- "lcqc_job"
  if (isTRUE(sync) || !requireNamespace("callr", quietly = TRUE)) {
    f <- if (is.character(fun)) get(fun, envir = asNamespace("lcqc"), mode = "function") else fun
    res <- tryCatch(list(ok = TRUE, value = do.call(f, args)), error = function(e) list(ok = FALSE, error = e))
    #(kept beside the folder, which a batch save removes; the value also stays with the handle)
    .lcqc_job_keep(res, rp)
    job$result <- res
    return(job)
  }
  if (is.function(fun) && !isNamespace(environment(fun))) environment(fun) <- globalenv()
  worker <- .lcqc_job_worker
  environment(worker) <- globalenv()
  job$process <- callr::r_bg(worker, args = list(fun = fun, args = args, dev = .lcqc_dev_path(), result_path = rp),
                             supervise = TRUE)
  job
}

#' @rdname lcqc_job_start
#' @param job A job handle (\code{lcqc_job_start()}).
#' @export
lcqc_job_status <- function(job) {
  if (!inherits(job, "lcqc_job")) stop("'job' must be the result of lcqc_job_start().", call. = FALSE)
  running <- !is.null(job$process) && isTRUE(tryCatch(job$process$is_alive(), error = function(e) FALSE))
  rp <- .lcqc_job_result_path(job$workdir, job$kind)
  res <- if (!running && file.exists(rp)) tryCatch(readRDS(rp), error = function(e) NULL) else NULL
  if (is.null(res) && !is.null(job$result)) res <- job$result
  state <- tryCatch(.lcqc_batch_read_json(.lcqc_batch_path(job$workdir, "state")), error = function(e) NULL)
  #a batch save writes its own progress (save.json, lcqc_db_batch_save()); state.json holds the run's counts
  save <- if (identical(job$kind, "batch_save")) {
    tryCatch(.lcqc_batch_read_json(.lcqc_batch_path(job$workdir, "save")), error = function(e) NULL)
  }
  prog <- if (is.list(save) && !is.null(save$n_total)) save else state
  err <- if (!is.null(res) && !isTRUE(res$ok)) conditionMessage(res$error) else NA_character_
  if (!running && is.null(res) && !is.null(job$process)) {
    #(the worker died without a result: killed, or out of memory)
    err <- "The background process ended without a result."
  }
  list(kind = job$kind, running = running, finished = !is.null(res), ok = if (is.null(res)) NA else isTRUE(res$ok),
       error = err, state = state, save = save, done = .lcqc_num1(prog$n_done), total = .lcqc_num1(prog$n_total))
}

#' @rdname lcqc_job_start
#' @param wait \code{TRUE}: wait for the worker to end.
#' @param timeout With \code{wait}: the longest wait in seconds.
#' @export
lcqc_job_result <- function(job, wait = FALSE, timeout = Inf) {
  if (!inherits(job, "lcqc_job")) stop("'job' must be the result of lcqc_job_start().", call. = FALSE)
  if (isTRUE(wait) && !is.null(job$process)) {
    t_end <- Sys.time() + timeout
    while (isTRUE(tryCatch(job$process$is_alive(), error = function(e) FALSE)) && Sys.time() < t_end) {
      job$process$wait(timeout = 200)
    }
  }
  if (!is.null(job$process) && isTRUE(tryCatch(job$process$is_alive(), error = function(e) FALSE))) return(NULL)
  rp <- .lcqc_job_result_path(job$workdir, job$kind)
  res <- if (file.exists(rp)) readRDS(rp) else job$result
  if (is.null(res)) {
    .lcqc_abort("lcqc_job_failed", "The background process ended without a result.", kind = job$kind)
  }
  if (!isTRUE(res$ok)) stop(res$error)
  res$value
}

#' @rdname lcqc_job_start
#' @export
lcqc_job_cancel <- function(job) {
  workdir <- if (inherits(job, "lcqc_job")) job$workdir else if (is.character(job)) job else
    stop("'job' must be the result of lcqc_job_start() or a working folder.", call. = FALSE)
  writeLines(lcqc_now_utc(), .lcqc_batch_path(workdir, "stop"))
  invisible(TRUE)
}

#' @export
#' @noRd
print.lcqc_job <- function(x, ...) {
  s <- lcqc_job_status(x)
  cat("<lcqc_job> ", x$kind, " in ", x$workdir, ": ",
      if (s$running) "running" else if (isTRUE(s$ok)) "done" else if (s$finished) "failed" else "ended", sep = "")
  if (!is.na(s$total)) cat(" (", s$done, "/", s$total, ")", sep = "")
  cat("\n")
  invisible(x)
}
