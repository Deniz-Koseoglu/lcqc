# LCQC desktop self-test.
#
# Run through the launcher so it gets exactly the app's sanitised environment:
#     LCQC.exe --selftest            (shows a PASS/FAIL dialog)
#     LCQC.exe --selftest --quiet    (exit code only; used by desktop/build_desktop.R)
# Output lands in %LOCALAPPDATA%\LCQC\desktop\logs\*-selftest.log.
# Each check prints "[PASS] ..." or "[FAIL] ...". Exit status 0 = all passed.

.libPaths(.Library)
options(warn = 1, device = function(...) grDevices::pdf(file = NULL))
failed <- 0L

check <- function(name, expr) {
  t0 <- Sys.time()
  res <- tryCatch({
    v <- force(expr)
    list(ok = !isFALSE(v), msg = if (is.character(v)) paste(v, collapse = " ") else "")
  }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("[%s] %s%s  (%.1f s)\n", if (res$ok) "PASS" else "FAIL", name,
              if (nzchar(res$msg)) paste0(" - ", res$msg) else "", el))
  if (!res$ok) failed <<- failed + 1L
  invisible(res$ok)
}

np <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
under <- function(p, root) startsWith(tolower(np(p)), tolower(np(root)))
quiet <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

cat(sprintf("LCQC desktop self-test | R %s | R_HOME %s\n", getRversion(), np(R.home())))

check("Bundled R library only", {
  lp <- .libPaths()
  if (!all(vapply(lp, under, logical(1), root = R.home()))) stop("foreign library on .libPaths(): ", paste(lp, collapse = "; "))
  paste(length(rownames(utils::installed.packages(lib.loc = lp))), "packages")
})

check("lcqc package", {
  suppressPackageStartupMessages(library(lcqc))
  paste("version", as.character(utils::packageVersion("lcqc")))
})

# Everything the package ships, to check below that running the app and the calculations writes nothing into it
# (the installed app folder may be read-only).
pkg_dir <- system.file(package = "lcqc")
pkg_files <- function() {
  f <- list.files(pkg_dir, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  i <- file.info(f)
  paste(f, i$size, as.numeric(i$mtime))
}
before <- pkg_files()

check("Instrument file import (Shimadzu .lcd, .gcd, .qgd; ANDI .cdf)", {
  ex <- system.file("extdata", c("synthetic_pda.lcd", "synthetic_fid.gcd", "synthetic_ms.qgd", "synthetic_andi.cdf"), package = "lcqc")
  if (any(!nzchar(ex))) stop("example files missing from the bundle")
  n <- vapply(ex, function(f) {
    r <- quiet(lcqc::read_chrom(f))
    if (is.null(r)) stop("nothing read from ", basename(f))
    1L
  }, integer(1))
  sprintf("%d files read", sum(n))
})

check("Processing pipeline (detection, integration, plates, symmetry, resolution)", {
  d <- lcqc::simlc1
  det <- quiet(lcqc::chrom_detect(d, vars = colnames(d)[1:2]))
  ints <- quiet(lcqc::chrom_skim(det))
  tpl <- quiet(lcqc::chrom_tplate(det, method = c("EP", "AH", "S5", "EMG"), pa = ints$integ_res$pa, ph = ints$integ_res$pk_ht, prt = ints$integ_res$acc_apex_rt, len = 250, dp = 5, t0 = 1, t0_mode = "manual"))
  asym <- quiet(lcqc::chrom_asym(det, method = c("As", "Tf"), which_peaks = seq_len(min(3L, nrow(det$results$Peak_Extents)))))
  res <- quiet(lcqc::chrom_res(det))
  np_ <- nrow(det$results$Peak_Extents)
  if (!np_) stop("no peaks detected in the example chromatogram")
  if (!any(is.finite(as.numeric(unlist(res$results[grep("^res_", names(res$results))]))))) stop("no finite resolution value")
  sprintf("%d peaks", np_)
})

check("PDF report (built-in engine)", {
  d <- lcqc::simlc1
  det <- quiet(lcqc::chrom_detect(d, vars = colnames(d)[1:2]))
  ints <- quiet(lcqc::chrom_skim(det))
  tpl <- quiet(lcqc::chrom_tplate(det, method = c("EP", "AH", "S5"), pa = ints$integ_res$pa, ph = ints$integ_res$pk_ht, prt = ints$integ_res$acc_apex_rt, len = 250, dp = 5, t0 = 1, t0_mode = "manual"))
  out <- tempfile("selftest-report-"); dir.create(out)
  tpars <- c(sn = "SN", pn = "PN", desc = "Self-test", bn = "B", dnum = "DOC", oper = "Self-test", mp = "-", sp = "-", bp = "-",
             flow = "1 mL/min", temp = "30 C", inj = "10 uL", unitc = "ppm", tform = "default")
  f <- quiet(lcqc::lcqc_render(tpl = tpl, cplot = ints$plot, tpars = tpars, expath = out))
  if (!length(f) || !file.exists(f) || file.info(f)$size < 5000) stop("no report written")
  kb <- file.info(f)$size / 1024
  unlink(out, recursive = TRUE)
  sprintf("%.0f kB", kb)
})

check("Background deconvolution worker (callr)", {
  # Tab 6 runs chrom_icf() in a separate R process (so it can be cancelled): it must start the bundled R and lcqc
  d <- lcqc::exlc1
  det <- quiet(lcqc::chrom_detect(d, vars = colnames(d)[1:2]))
  out <- callr::r(function(det) {
    suppressPackageStartupMessages(library(lcqc))
    res <- suppressWarnings(lcqc::chrom_icf(det, method = "gs", optmet = "Nelder-Mead", plotset = "none"))
    list(home = R.home(), pid = Sys.getpid(), n = nrow(res$integ_res))
  }, args = list(det = det), libpath = .libPaths())
  if (!under(out$home, R.home())) stop("worker used another R: ", out$home)
  if (out$pid == Sys.getpid()) stop("ran in this R process")
  if (!isTRUE(out$n > 0)) stop("no deconvolution result")
  sprintf("%d peaks fitted in a worker (PID %d)", out$n, out$pid)
})

app_dir <- system.file("shiny-app", package = "lcqc")
app <- NULL
check("Shiny app loads (app.R + all modules sourced)", {
  owd <- setwd(app_dir); on.exit(setwd(owd))
  app <<- quiet(shiny::shinyAppDir(app_dir))
  "ok"
})

check("Temporary folder is writable", {
  f <- tempfile("selftest-")
  writeLines("ok", f); ok <- file.exists(f); unlink(f)
  if (!ok) stop("cannot write to ", tempdir())
  np(tempdir())
})

if (!is.null(app)) {
  check("App server initialises (every module, mock session)", {
    n_warn <- 0L; obs_err <- character(); closed <- FALSE; fatal <- character()
    # An error that closes the session (an observer or a module failing at start-up) reaches shiny's global
    # unhandled-error callbacks, in a mock session too; it shows no warning.
    off <- shiny::onUnhandledError(function(e) {
      if (inherits(e, "shiny.error.fatal")) fatal <<- c(fatal, conditionMessage(e))
    }, session = NULL)
    tryCatch(withCallingHandlers(
      quiet(shiny::testServer(app, {
        session$flushReact()
        closed <<- isTRUE(tryCatch(session$isClosed(), error = function(e) FALSE))
      })),
      warning = function(w) {
        m <- conditionMessage(w); n_warn <<- n_warn + 1L
        if (startsWith(m, "Error in")) obs_err <<- c(obs_err, m)   # how Shiny reports a crashed observer
        cat("  warning:", m, "\n"); invokeRestart("muffleWarning")
      }
    ), finally = off())
    # The app closed the session because of an error: a user would see "Disconnected from the server".
    if (length(fatal)) stop("the app closed the session with an error: ", fatal[1])
    # Warnings only: a mock session has none of the input values a browser sends on connect, so code that
    # reads inputs can complain here although it is fine in a real session. Report them, don't fail: the
    # launcher's --smoke-test keeps a REAL session open through the whole module start-up and fails if the
    # app closes it.
    if (closed || length(obs_err))
      cat(sprintf("[WARN] Mock session: %d observer error(s) with browser inputs missing, e.g. '%s'\n",
                  max(1L, length(obs_err)), if (length(obs_err)) obs_err[1] else "session closed"))
    sprintf("%d warning(s)", n_warn)
  })
}

check("Nothing written into the app folder", {
  changed <- setdiff(pkg_files(), before)
  if (length(changed)) stop(length(changed), " file(s) added or changed, e.g. ", sub(" .*$", "", changed[1]))
  "ok"
})

cat(sprintf("Self-test finished: %d check(s) failed.\n", failed))
quit(save = "no", status = if (failed > 0L) 1L else 0L)
