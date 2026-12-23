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

# The packages the bundle must have (the same list as required_pkgs in desktop/build_desktop.R: keep them in step).
# The app starts without some of them (the Database tab then only says "not available"), so check each one loads.
required_pkgs <- c("shiny", "DT", "plotly", "shinyFiles", "shinyjs", "shinyalert", "htmltools", "jsonlite", "callr",
                   "processx", "later", "DBI", "RSQLite", "readxl", "digest", "stringi")
check("Required packages load (app, database, background processes)", {
  ok <- vapply(required_pkgs, function(p) isTRUE(suppressWarnings(requireNamespace(p, quietly = TRUE))), logical(1))
  if (!all(ok)) stop("missing or broken: ", paste(required_pkgs[!ok], collapse = ", "))
  sprintf("%d packages", length(ok))
})

# The per-PC data folder (database preferences, outbox) and the Documents folder the launcher passes
# (LCQC-launcher.cs, SetupDatabaseEnvironment; read by the app's utils/db_prefs.R). Desktop only.
if (identical(Sys.getenv("LCQC_DESKTOP"), "1")) {
  check("Per-PC data folder for the database preferences (LCQC_DATA_DIR)", {
    d <- Sys.getenv("LCQC_DATA_DIR")
    if (!nzchar(d)) stop("not set: the database preferences would be kept for the session only")
    if (grepl("[^ -~]", d)) stop("not an ASCII path: ", d)
    if (!dir.exists(d)) stop("does not exist: ", d)
    probe <- file.path(d, sprintf("lcqc-selftest-%d.tmp", Sys.getpid()))
    ok <- tryCatch({ writeLines("ok", probe); file.exists(probe) }, error = function(e) FALSE, warning = function(w) FALSE)
    unlink(probe)
    if (!ok) stop("cannot write to ", d)
    gsub("\\\\", "/", d)
  })
  check("Documents folder for \"Create in Documents\" (LCQC_DOCUMENTS_B64)", {
    b64 <- Sys.getenv("LCQC_DOCUMENTS_B64")
    if (!nzchar(b64)) stop("not set")
    docs <- rawToChar(jsonlite::base64_dec(b64))
    Encoding(docs) <- "UTF-8"
    if (!dir.exists(docs)) stop("the folder does not exist: ", docs)
    gsub("\\\\", "/", docs)
  })
}

# A database round trip in a temporary folder, with a non-ASCII folder name as in Documents of a user named
# "T\u00fcrker" and a space as in "LCQC Database".
# (local(): on.exit() inside a check's top-level braces would never run.)
check("Database (create, registry, save an analysis, open it back, lock probe, daily snapshot, full check, delete)", local({
  dir <- file.path(tempdir(), "selftest-db", "LCQC Database T\u00fcrker")
  on.exit(unlink(dirname(dir), recursive = TRUE, force = TRUE), add = TRUE)   # (archive files are read-only)
  old <- options(lcqc.db_snapshot_quiet_s = 0)   # the daily snapshot otherwise waits for 30 s without changes
  on.exit(options(old), add = TRUE)
  ver <- as.character(utils::packageVersion("lcqc"))
  db <- quiet(lcqc::lcqc_db_create(file.path(dir, "lcqc.sqlite"), actor = lcqc::lcqc_db_actor(login = "selftest", name = "LCQC self-test")))
  line <- lcqc::lcqc_db_line_save(db, list(name = "Self-test line", serial_pattern = "ST-####"))
  product <- lcqc::lcqc_db_product_save(db, list(part_number = "ST-P1", name = "Self-test product", line = line))
  lot <- lcqc::lcqc_db_lot_save(db, list(lot_number = "ST-L1", line = line))
  cols <- lcqc::lcqc_db_columns_add(db, "ST-0001", product = product, lot = lot)
  if (!isTRUE(all(cols$ok))) stop("the column was not added")
  # A small synthetic analysis (.lcqc) of the example chromatogram: file, peak detection and integration.
  raw_file <- system.file("extdata", "simlc1.csv", package = "lcqc")
  raw <- readBin(raw_file, "raw", file.info(raw_file)$size)
  md5 <- unname(tools::md5sum(raw_file))
  chrom <- as.data.frame(lcqc::simlc1)[, 1:2]
  names(chrom) <- c("Time", "Signal")
  det <- quiet(lcqc::chrom_detect(chrom, vars = c("Time", "Signal"), plotset = "none"))
  ints <- quiet(lcqc::chrom_skim(det, plotset = "none"))
  content <- list(settings = list(lcqc_version = ver), inputs = list(),
                  state = list(infile.files = list(shim = NULL, csv = list(name = "simlc1.csv", type = "text/csv", src = "upload",
                                                                         bytes = raw, md5 = md5))),
                  sync = list(infile = list(chromatogram = chrom, completed = TRUE),
                              peak_detection = list(completed = TRUE, outputs = det, excluded_peaks = integer(0)),
                              integration = list(completed = TRUE, outputs = ints)))
  content$results_bundle <- lcqc::lcqc_results_bundle_legacy(content)
  header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = ver, r_version = R.version.string,
                 saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "selftest", computer = "SELFTEST",
                 files = list(list(name = "simlc1.csv", md5 = md5)), steps_done = c("infile", "peak_detection", "integration"),
                 registry = list(serial = "ST-0001"))
  f <- tempfile("selftest-", fileext = ".lcqc")
  on.exit(unlink(f), add = TRUE)
  lcqc::lcqc_analysis_file_write(list(header = header, content = content), f)
  rec <- quiet(lcqc::lcqc_db_record(db, f, column = cols$column_id[1], verdict = "pass"))
  # Open it back: lcqc_db_analysis_file() checks the archived copy against its SHA-256, the reader its MD5.
  back <- lcqc::lcqc_db_analysis_file(db, rec$analysis_id)
  on.exit(unlink(back), add = TRUE)
  a <- lcqc::lcqc_analysis_file_read(back)
  if (!identical(a$content$results_bundle$peaks, content$results_bundle$peaks)) stop("the analysis read back differs")
  probe <- lcqc::lcqc_db_lock_probe(dir)
  if (!isTRUE(probe$ok)) stop("lock probe: ", probe$detail)
  snap <- quiet(lcqc::lcqc_db_backup_daily(db))
  if (!isTRUE(snap$done) || !file.exists(snap$file)) stop("no daily snapshot (", snap$reason, ")")
  snap_kb <- file.info(snap$file)$size / 1024
  chk <- quiet(lcqc::lcqc_db_check(db, "full"))
  err <- chk$problems[chk$problems$severity == "error", , drop = FALSE]
  if (nrow(err)) stop("full check: ", err$check[1], ": ", err$detail[1])
  # Every connection is closed after each call: the folder can be deleted at once (Windows refuses open files;
  # force: the archive's files are read-only).
  unlink(dirname(dir), recursive = TRUE, force = TRUE)
  if (dir.exists(dirname(dir))) stop("the database folder could not be deleted (a file is still open?)")
  sprintf("column %s, snapshot %.0f kB, %d check warning(s)", rec$column_status, snap_kb,
          sum(chk$problems$severity == "warning"))
}))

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
# (local(): on.exit() inside a check's top-level braces would never run, and the working directory would stay in
# the app folder for the rest of the self-test. shinyAppDir() itself also sources app.R from the app folder.)
check("Shiny app loads (app.R + all modules sourced)", local({
  owd <- setwd(app_dir); on.exit(setwd(owd))
  app <<- quiet(shiny::shinyAppDir(app_dir))
  "ok"
}))

check("Temporary folder is writable", {
  f <- tempfile("selftest-")
  writeLines("ok", f); ok <- file.exists(f); unlink(f)
  if (!ok) stop("cannot write to ", tempdir())
  np(tempdir())
})

if (!is.null(app)) {
  # The mock session must not open the user's own database (lock probe, daily snapshot on a network share): it gets
  # an empty per-PC data folder of its own and no configured database path; restored afterwards.
  # (The working directory needs no setting here: testServer() runs the app's onStart, which moves to the app
  # folder, and its onStop moves back.)
  db_env <- Sys.getenv(c("LCQC_DATA_DIR", "LCQC_DB_PATH", "LCQC_INSTALL_DIR"), unset = NA)
  Sys.setenv(LCQC_DATA_DIR = file.path(tempdir(), "selftest-data"))
  Sys.unsetenv(c("LCQC_DB_PATH", "LCQC_INSTALL_DIR"))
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
  for (k in names(db_env)) if (is.na(db_env[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(db_env[k]))
  unlink(file.path(tempdir(), "selftest-data"), recursive = TRUE)
}

check("Nothing written into the app folder", {
  changed <- setdiff(pkg_files(), before)
  if (length(changed)) stop(length(changed), " file(s) added or changed, e.g. ", sub(" .*$", "", changed[1]))
  "ok"
})

cat(sprintf("Self-test finished: %d check(s) failed.\n", failed))
quit(save = "no", status = if (failed > 0L) 1L else 0L)
