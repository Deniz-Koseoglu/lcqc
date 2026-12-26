# LCQC desktop self-test.
#
# Run through the launcher so it gets exactly the app's sanitised environment:
#     LCQC.exe --selftest            (shows a PASS/FAIL dialog)
#     LCQC.exe --selftest --quiet    (exit code only; used by desktop/build_desktop.R)
# Output lands in %LOCALAPPDATA%\LCQC\desktop\logs\*-selftest.log.
# Each check prints "[PASS] ..." or "[FAIL] ...". Exit status 0 = all passed.

# Developer run (not the bundle): LCQC_SELFTEST_LIB names a library with lcqc installed from the sources, put in
# front of the R installation's libraries; the bundle check is then skipped. From the folder above the sources:
#     R CMD INSTALL --no-docs --no-multiarch --no-byte-compile --library=<lib> lcqc
#     LCQC_SELFTEST_LIB=<lib> Rscript lcqc/desktop/app/selftest.R
dev_lib <- if (identical(Sys.getenv("LCQC_DESKTOP"), "1")) "" else Sys.getenv("LCQC_SELFTEST_LIB")
if (nzchar(dev_lib)) .libPaths(c(dev_lib, .libPaths())) else .libPaths(.Library)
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

if (nzchar(dev_lib)) cat(sprintf("[SKIP] Bundled R library only - developer run with LCQC_SELFTEST_LIB=%s\n", np(dev_lib))) else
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

# LCQC 1.4.0: a test method with a named peak and a specification, an analysis processed by the engine and evaluated,
# a certificate approved by a signatory and verified, the trends and LIMS exports, the test-mix presets. The checks
# share one database (in p3) in a temporary folder with a non-ASCII name; each one after the first needs the one
# before it, so a failure there makes the later ones fail with "needs ...".
p3 <- new.env()
p3$root <- file.path(tempdir(), "selftest-p3")
p3_need <- function(what) if (is.null(p3[[what]])) stop("needs the check before it (", what, ")")

check("1.4.0 database: current schema, product, approved test method (named peak, fixed specification), template, signatory", local({
  dir <- file.path(p3$root, "LCQC Database \u00c7\u0131kt\u0131")
  db <- quiet(lcqc::lcqc_db_create(file.path(dir, "lcqc.sqlite"),
                                   actor = lcqc::lcqc_db_actor(login = "SELFTEST\\qc", name = "LCQC self-test")))
  sv <- db$schema
  # (the schema of this LCQC: 2 for 1.4.0, 3 from 1.5.0)
  if (!identical(as.integer(sv), as.integer(lcqc:::LCQC_DB_SCHEMA))) stop("schema version ", sv, ", not ", lcqc:::LCQC_DB_SCHEMA)
  # The settings of the app's defaults; a first run without a method finds the largest peak of the example file,
  # which becomes the method's named peak (rt within +/- 3 %) with a fixed release specification on its rt.
  sf <- system.file("shiny-app", "config", "default_settings.json", package = "lcqc")
  settings <- c(list(lcqc_version = as.character(utils::packageVersion("lcqc"))), jsonlite::read_json(sf))
  raw_file <- file.path(p3$root, "simlc1.csv")
  file.copy(system.file("extdata", "simlc1.csv", package = "lcqc"), raw_file)
  r0 <- quiet(lcqc::lcqc_process(raw_file, settings))
  pk <- r0$summary$peaks
  if (!NROW(pk)) stop("no peak found in the example file")
  rt <- pk$rt[which.max(pk$height)]
  line <- lcqc::lcqc_db_line_save(db, list(name = "Self-test line", serial_pattern = "ST-####"))
  method <- lcqc::lcqc_db_method_save(db, "Self-test method")
  v <- lcqc::lcqc_db_method_version_new(db, method, settings, conditions = list(wl = "UV 254 nm"), change_note = "self-test")
  d <- lcqc::lcqc_db_method_definition(db, v)
  lcqc::lcqc_db_method_definition_save(db, v, row_version = d$version$row_version,
    peaks = data.frame(uid = NA_character_, name = "main peak", role = "analyte", target = rt, stringsAsFactors = FALSE),
    specs = data.frame(uid = NA_character_, seq = 1L, metric = "rt", peak = "main peak", lower = round(rt * 0.9, 2),
                       upper = round(rt * 1.1, 2), decimals = 2L, limit_rule = "fixed", severity = "release",
                       stringsAsFactors = FALSE))
  quiet(lcqc::lcqc_db_method_version_status(db, v, "approved", confirm = TRUE))
  product <- lcqc::lcqc_db_product_save(db, list(part_number = "ST-P1", name = "Self-test product", line = line,
                                                 default_method = method))
  lot <- lcqc::lcqc_db_lot_save(db, list(lot_number = "ST-L1", line = line))
  cols <- lcqc::lcqc_db_columns_add(db, "ST-0001", product = product, lot = lot)
  if (!isTRUE(all(cols$ok))) stop("the column was not added")
  tp <- lcqc::lcqc_db_template_save(db, list(name = "Self-test template"))
  lcqc::lcqc_db_template_status(db, tp$tversion_id, "approved", confirm = "placeholder")
  lcqc::lcqc_db_cert_settings(db, list(default_template = tp$template_id), reason = "self-test")
  lcqc::lcqc_db_signatory_save(db, "SELFTEST\\qc", "LCQC self-test", title = "QC", reason = "self-test")
  def <- lcqc::lcqc_db_method_definition(db, v)
  if (!identical(def$version$status, "approved")) stop("the method version is ", def$version$status)
  p3$db <- db; p3$settings <- settings; p3$raw_file <- raw_file; p3$version <- v; p3$def <- def
  p3$product <- product; p3$column <- cols$column_id[1]
  sprintf("schema %s, named peak at %.2f min", sv, rt)
}))

check("1.4.0 analysis: lcqc_process() with the method, recorded with its evaluation (automatic pass)", local({
  p3_need("db")
  run <- quiet(lcqc::lcqc_process(p3$raw_file, p3$settings, method = p3$def))
  if (!identical(run$auto_verdict, "pass")) stop("the engine's verdict is ", run$auto_verdict)
  f <- lcqc::lcqc_run_write(run, file.path(p3$root, "ST-0001.lcqc"))
  rec <- quiet(lcqc::lcqc_db_record(p3$db, f, column = p3$column, method_version = p3$version))
  if (is.na(rec$eval_id)) stop("no evaluation recorded")
  if (!identical(c(rec$auto_verdict, rec$verdict, rec$verdict_source), c("pass", "pass", "auto"))) {
    stop("verdict ", rec$verdict, " (", rec$verdict_source, "), automatic ", rec$auto_verdict)
  }
  p3$rec <- rec
  sprintf("%d peaks, %.1f s in the engine, column %s", NROW(run$summary$peaks), run$seconds, rec$column_status)
}))

check("1.4.0 certificate: request, approval by a registered signatory, PDF drawn and found again by its code", local({
  p3_need("rec")
  # (the example file's other peaks are not named in the method: their blocking flag is acknowledged with the request)
  q <- quiet(lcqc::lcqc_db_certificate_request(p3$db, p3$column, langs = "en",
                                               acks = list(unassigned_peak = "self-test: the other peaks are not named")))
  ap <- quiet(lcqc::lcqc_db_certificate_approve(p3$db, q$request_id))
  if (!isTRUE(ap$ok[1])) stop("approval refused: ", ap$code[1], " ", ap$error[1])
  pdf <- lcqc::lcqc_db_certificate_file(p3$db, ap$document_id[1], lang = "en")
  sig <- readBin(pdf, "raw", 5L)
  if (!identical(rawToChar(sig), "%PDF-") || file.info(pdf)$size < 5000) stop("the drawn certificate is no PDF")
  by_file <- lcqc::lcqc_db_certificate_verify(p3$db, file = pdf)
  by_code <- lcqc::lcqc_db_certificate_verify(p3$db, text = ap$verify_code[1])
  if (!identical(by_file$result[1], "genuine") || !identical(by_file$verify_code[1], ap$verify_code[1])) {
    stop("the PDF was not recognised (", by_file$result[1], ")")
  }
  if (!identical(by_code$result[1], "genuine") || !identical(by_code$number[1], ap$number[1])) {
    stop("the verification code was not found (", by_code$result[1], ")")
  }
  p3$cert <- ap
  sprintf("%s, code %s, %.0f kB", ap$number[1], ap$verify_code[1], file.info(pdf)$size / 1024)
}))

check("1.4.0 trends and exports: control chart, CSV and JSON export, ANDI .cdf written and read back", local({
  p3_need("rec")
  cc <- lcqc::lcqc_db_control_chart(p3$db, p3$product, "rt", list(by = "named", lineage = p3$def$peaks$lineage_uid[1]))
  if (NROW(cc$points) != 1L) stop("control chart: ", NROW(cc$points), " point(s), not 1")
  if (!identical(cc$spec$source, "method")) stop("control chart: no specification limits from the method")
  csv <- lcqc::lcqc_db_export(p3$db, file.path(p3$root, "export.csv"), product = p3$product)
  js <- lcqc::lcqc_db_export(p3$db, file.path(p3$root, "export.json"), format = "json", product = p3$product)
  if (!identical(c(attr(csv, "n_analyses"), attr(js, "n_analyses")), c(1L, 1L))) stop("the exports do not hold the analysis")
  if (nrow(utils::read.csv(csv)) < 1L) stop("the CSV export is empty")
  jsonlite::fromJSON(js, simplifyVector = FALSE)
  idx <- quiet(lcqc::lcqc_db_export_andi(p3$db, p3$rec$analysis_id, dir = file.path(p3$root, "andi")))
  if (!is.na(idx$problem[1])) stop("ANDI: ", idx$problem[1])
  back <- quiet(lcqc::read_chrom(idx$path[1]))
  if (is.null(back)) stop("the ANDI file was not read back")
  sprintf("ANDI %d points, %d peaks", as.integer(idx$n_points[1]), as.integer(idx$n_peaks[1]))
}))

# LCQC 1.5.0: the instrument's extra-column values kept in the database (schema 3) and the plate numbers from moments,
# corrected for the instrument, and the gradient peak capacity, in a report with the new columns
check("1.5.0 instrument values and corrected plates: saved, read back, Nc, MOM and peak capacity in the report", local({
  p3_need("db")
  # (an empty match text, as the Registers form sends it: stored empty, not as the text "NA" (1.5.1))
  ins <- lcqc::lcqc_db_register_save(p3$db, "instrument", list(name = "Self-test HPLC", match_text = NA_character_,
                                                                ec_volume_ul = 10, ec_variance_ul2 = 4, ec_flow_ml_min = 1,
                                                                ec_measured_on = format(Sys.Date())))
  v <- lcqc::lcqc_db_instrument_dispersion(p3$db, ins)
  if (is.null(v) || !identical(c(v$ec_vol, v$ec_var), c(10, 4))) stop("the instrument's values were not read back")
  il <- lcqc::lcqc_db_list(p3$db, "instrument")
  if (!is.na(il$match_text[il$name == "Self-test HPLC"][1])) stop("an empty match text was stored as text")
  det <- quiet(lcqc::chrom_detect(lcqc::simlc1, vars = c("Time", "Signal")))
  ints <- quiet(lcqc::chrom_skim(det))
  tpl <- quiet(lcqc::chrom_tplate(det, method = c("USP", "MOM"), len = 250, dp = 5, t0 = 1, t0_mode = "manual",
                                  ec_vol = v$ec_vol, ec_var = v$ec_var, flow = 1, tg = 20))
  if (!all(c("N_MOM", "Nc_USP", "Nc_MOM") %in% colnames(tpl$results)) || !is.data.frame(tpl$pcap)) {
    stop("chrom_tplate() gave no MOM, Nc or peak capacity")
  }
  out <- file.path(p3$root, "report-1.5.0"); dir.create(out)
  f <- quiet(lcqc::lcqc_render(tpl = tpl, cplot = ints$plot, mets = c("USP", "MOM", "NC_USP", "NC_MOM"),
                               exmets = "Peak Capacity", expath = out))
  if (!length(f) || !file.exists(f) || file.info(f)$size < 5000) stop("no report written")
  sprintf("peak capacity %.0f, Nc (USP) of the first peak %.0f", tpl$pcap$pcap, tpl$results$Nc_USP[1])
}))
unlink(p3$root, recursive = TRUE, force = TRUE)   # (archive files are read-only; every connection is closed)
if (dir.exists(p3$root)) cat("[WARN] the 1.4.0 database folder could not be deleted:", np(p3$root), "\n")
rm(p3)

check("1.4.0 test-mix presets parsed", {
  pr <- lcqc::lcqc_testmix_presets()
  if (!NROW(pr)) stop("no presets")
  n <- vapply(seq_len(nrow(pr)), function(i) length(lcqc::lcqc_testmix_preset(pr$preset[i], pr$run[i])$runs[[1]]$solutes),
              integer(1))
  if (!identical(n, as.integer(pr$n_solutes))) stop("the solutes of a preset run do not match the list")
  sprintf("%d presets, %d runs", length(unique(pr$preset)), nrow(pr))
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
