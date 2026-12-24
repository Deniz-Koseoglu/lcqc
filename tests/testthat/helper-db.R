#Helpers for the database tests (Phase 2, design/phase2_database_spec.md section 7). All tests use temporary folders.

#Skip unless the suggested database packages are installed.
skip_if_no_db <- function() {
  testthat::skip_if_not_installed("DBI")
  testthat::skip_if_not_installed("RSQLite")
  testthat::skip_if_not_installed("jsonlite")
  testthat::skip_if_not_installed("withr")
}

#A fixed test actor, so that tests do not depend on the login of the machine.
test_db_actor <- function(login = "TESTDOM\\tester", name = "Test User") lcqc_db_actor(login = login, name = name)

#A new database in a temporary folder (deleted when the calling test ends). Returns the open lcqc_db object.
local_test_db <- function(name = "lcqc.sqlite", folder = "LCQC Database", actor = test_db_actor(),
                          env = parent.frame()) {
  skip_if_no_db()
  dir <- withr::local_tempdir(pattern = "lcqcdb", .local_envir = env)
  lcqc_db_create(file.path(dir, folder, name), actor = actor)
}

#A raw connection to a database file, bypassing LCQC (to break rules the way another tool could).
raw_db_con <- function(path, env = parent.frame()) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path, synchronous = "full")
  withr::defer(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), envir = env)
  con
}

#A copy of the database at 'path' (into the folder 'dest_dir') together with a HOT rollback journal: the copy is
#taken while a transaction with cache_size = 1 has spilled changed pages into the file, then the original rolls back.
#Opening the copy read-only fails with "attempt to write a readonly database"; a read-write connection rolls it back.
#Returns the path of the copy.
make_hot_journal <- function(path, dest_dir = tempfile("hotjournal")) {
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dest_dir, basename(path))
  con <- DBI::dbConnect(RSQLite::SQLite(), path, synchronous = "full")
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, "PRAGMA cache_size = 1")
  DBI::dbExecute(con, "BEGIN IMMEDIATE")
  DBI::dbExecute(con, "CREATE TABLE zz_hot_journal (x BLOB)")
  DBI::dbExecute(con, "INSERT INTO zz_hot_journal (x) SELECT randomblob(300) FROM
                       (WITH RECURSIVE c(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM c WHERE i < 1500) SELECT i FROM c)")
  DBI::dbExecute(con, "UPDATE meta SET value = 'hot' WHERE key = 'db_name'")
  journal <- paste0(path, "-journal")
  stopifnot(file.exists(journal))
  stopifnot(file.copy(path, dest, overwrite = TRUE), file.copy(journal, paste0(dest, "-journal"), overwrite = TRUE))
  DBI::dbExecute(con, "ROLLBACK")
  dest
}

#dbExecute with optional parameters (DBI refuses an empty params list).
db_exec <- function(con, sql, ...) {
  p <- list(...)
  if (length(p)) DBI::dbExecute(con, sql, params = p) else DBI::dbExecute(con, sql)
}

#Expect a classed LCQC condition and, optionally, its $code. Returns the condition.
expect_db_error <- function(expr, class, code = NULL) {
  e <- testthat::expect_error(expr, class = class)
  if (!is.null(code)) testthat::expect_identical(e$code, code)
  invisible(e)
}

#One record of each registry table, made through the registry API (WP1): a line with the serial pattern C18-####, a
#test method with a draft version 1, product P-001 (its default method), lot L-001, columns C18-0001..0003, instrument
#HPLC-1 and test mix TM-1. Returns a list of ids.
db_test_seed <- function(db) {
  line <- lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####"))
  method <- lcqc_db_method_save(db, "RP standard test")
  version <- lcqc_db_method_version_new(db, method, list(lcqc_version = "1.3.0"), change_note = "first version")
  product <- lcqc_db_product_save(db, list(part_number = "P-001", name = "C18 150 x 4.6 mm", line = line,
                                           default_method = method))
  lot <- lcqc_db_lot_save(db, list(lot_number = "L-001", line = line))
  cols <- lcqc_db_columns_add(db, c("C18-0001", "C18-0002", "C18-0003"), product = product, lot = lot)
  stopifnot(all(cols$ok))
  instrument <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1"))
  test_mix <- lcqc_db_register_save(db, "test_mix", list(name = "RP test mix 1", lot_number = "TM-1"))
  list(line = line, method = method, version = version, product = product, lot = lot, columns = cols$column_id,
       instrument = instrument, test_mix = test_mix)
}

#Insert one analysis (with its archive_file row) inside a write; record_sha256 is computed as WP2 will do it
#(placeholder, then .lcqc_db_record_rehash). Returns the analysis_id.
db_test_analysis <- function(con, ctx, column_id = NULL, verdict = NA, purpose = "column_test", origin = "app",
                             saved_at = ctx$at, injected_at = NA, retest_of = NULL, reprocess_of = NULL,
                             created_at = ctx$at, instrument_id = NULL, test_mix_id = NULL, method_version_id = NULL) {
  uid <- .lcqc_uid(con)
  sha <- lcqc_sha256(text = uid)
  DBI::dbExecute(con, "INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, added_at, added_by)
                       VALUES (?, 'analysis', ?, 100, ?, ?)",
                 params = list(sha, paste0("analyses/", substr(sha, 1, 2), "/", sha, ".lcqc"), ctx$at, ctx$login))
  n <- function(x, na = NA) if (is.null(x)) na else x
  DBI::dbExecute(con, "INSERT INTO analysis (uid, file_sha256, column_id, purpose, method_version_id, settings_sha256,
                       instrument_id, test_mix_id, injected_at, saved_at, lcqc_version, format_version, results_status,
                       origin, verdict, retest_of, reprocess_of, record_sha256, created_at, created_by)
                       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, '1.3.0', 2, 'current', ?, ?, ?, ?, ?, ?, ?)",
                 params = list(uid, sha, n(column_id, NA_integer_), purpose, n(method_version_id, NA_integer_),
                               strrep("b", 64), n(instrument_id, NA_integer_), n(test_mix_id, NA_integer_),
                               as.character(injected_at), saved_at, origin, as.character(verdict),
                               n(retest_of, NA_integer_), n(reprocess_of, NA_integer_), strrep("0", 64), created_at,
                               ctx$login))
  id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
  .lcqc_db_record_rehash(con, ctx, id)
  id
}

#Column status / attention of a column.
db_test_column <- function(db, column_id) {
  lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT status, attention, row_version FROM lc_column WHERE column_id = ?",
                    params = list(column_id))
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Analyses (WP2): results bundles and .lcqc files built from real chrom_* calls on the bundled example chromatogram
#(simlc1, the app's default example), so that their shapes cannot drift from the functions'.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.fake_cache <- new.env(parent = emptyenv())

#The outputs of the steps (tabs 4-8) on the example chromatogram, computed once per test run. The dead time is 1 min
#(manual), the column 150 x 4.6 mm, 5 um; peak 3 is the reference of the relative retention.
fake_chrom_outputs <- function() {
  if (!is.null(.fake_cache$out)) return(.fake_cache$out)
  q <- function(expr) { out <- NULL; invisible(utils::capture.output(out <- suppressWarnings(suppressMessages(expr)))); out }
  chrom <- as.data.frame(lcqc::simlc1)[, 1:2]
  names(chrom) <- c("Time", "Signal")
  det <- q(chrom_detect(chrom, vars = c("Time", "Signal"), plotset = "none"))
  ints <- q(chrom_skim(det, plotset = "none"))
  ir <- ints$integ_res
  out <- list(
    chrom = chrom, det = det, ints = ints,
    tpl = q(chrom_tplate(det, method = c("USP", "TAN", "AH", "S5", "EMG"), pa = ir$pa, ph = ir$pk_ht,
                         prt = ir$acc_apex_rt, len = 150, dp = 5, t0 = 1, t0_mode = "manual")),
    asym = q(chrom_asym(det, method = c("As", "Tf"), plotset = "none")),
    res = q(chrom_res(det)),
    sepf = q(chrom_sepf(det)),
    pv = q(chrom_pv(det)),
    retf = q(chrom_retf(det, t0_mode = "manual", t0 = 1, ref = 3)),
    add = q(chrom_addmets(t0 = 1, len = 150, flow = 1, id = 4.6, deltap = 126, visc = 0.9, dp = 5)))
  .fake_cache$out <- out
  out
}

#The app's default settings (a method file) as get_current_settings() would return them.
fake_settings <- function(version = "1.3.0", serial = NA) {
  f <- system.file("shiny-app", "config", "default_settings.json", package = "lcqc")
  s <- if (nzchar(f)) jsonlite::read_json(f) else list(dimp = list(dataSource = list(selected = "CSV File")))
  s <- c(list(lcqc_version = version), s)
  s$rpr$tpars_sn <- if (is.na(serial)) "" else serial
  s$rpr$tpars_temp <- "30"
  s$rpr$tpars_bp <- "126"
  s$rpr$tpars_mp <- "Methanol/water 70:30"
  s
}

#The content of an analysis file in the state layout the app writes (LCQC 1.2.x / 1.3.0): the steps' results in
#'sync', the chromatogram file in state[["infile.files"]]. results = FALSE: only the file and the chromatogram (no
#step was run). excluded: peaks excluded in the peak detection tab.
fake_content <- function(raw = NULL, file_name = "simlc1.csv", version = "1.3.0", serial = NA, results = TRUE,
                         excluded = integer(0)) {
  o <- fake_chrom_outputs()
  if (is.null(raw)) raw <- readBin(system.file("extdata", "simlc1.csv", package = "lcqc"), "raw", 1e7)
  bl <- data.frame(Time = o$chrom$Time, Original_Signal = o$chrom$Signal, Corrected_Signal = o$chrom$Signal - 0.01,
                   Baseline = 0.01)
  ints <- o$ints
  if (length(excluded)) ints$integ_res <- ints$integ_res[!ints$integ_res$peak %in% excluded, , drop = FALSE]
  entry <- list(name = file_name, type = "text/csv", src = "upload", bytes = raw, md5 = .lcqc_md5_raw(raw))
  sync <- list(
    infile = list(chromatogram = o$chrom, metadata = NULL, peak_table = NULL, completed = TRUE, rt_user = NULL,
                  csv_rt_user = c(NA_real_, NA_real_)),
    baseline = list(chromatogram = NULL, method = NULL, settings = list(), completed = results,
                    corrected_data = if (results) bl, applied = results),
    smoothing = list(smoothing_data = NULL, completed = FALSE),
    peak_detection = list(peak_data = NULL, completed = results, outputs = if (results) o$det,
                          excluded_peaks = as.integer(excluded)),
    integration = list(completed = results, outputs = if (results) ints),
    deconvolution = list(completed = FALSE),
    symmetry = list(completed = results, outputs = if (results) o$asym),
    metrics = if (results) list(completed = TRUE, tplate_outputs = o$tpl, res_outputs = o$res, pv_outputs = o$pv,
                                retf_outputs = o$retf, sepf_outputs = o$sepf, addmets_outputs = o$add)
              else list(completed = FALSE),
    reporting = list(completed = FALSE),
    status_bar = list(file_name = file_name),
    settings = list(name = "-"))
  inputs <- list(`infile-dataSource` = "CSV File", `performance-tplate_len` = 150, `performance-tplate_dp` = 5,
                 `performance-addmets_len` = 150, `performance-addmets_id` = 4.6, `performance-addmets_flow` = 1,
                 `rep-tpars_sn` = if (is.na(serial)) "" else serial, `rep-tpars_temp` = "30", `rep-tpars_bp` = "126",
                 `rep-tpars_mp` = "Methanol/water 70:30", `rep-tpars_inj` = "10")
  list(settings = fake_settings(version, serial), inputs = inputs,
       state = list(infile.files = list(shim = NULL, csv = entry), baseline.data = if (results) bl,
                    peak_detect.outputs = if (results) o$det),
       sync = sync, main_tab = if (results) "perf" else "dimp")
}

#A results bundle built from the chrom_* outputs (the app's lcqc_results_bundle() does the same on its snapshot).
fake_bundle <- function(...) lcqc_results_bundle_legacy(fake_content(...))

#A small .lcqc file written with lcqc_analysis_file_write(). raw: the bytes of the chromatogram file (random by
#default, so every file has its own raw-file hash); bundle = TRUE stores content$results_bundle (LCQC 1.3.0 files).
#Returns the path.
fake_lcqc <- function(serial = NA, raw = as.raw(sample(0:255, 64, replace = TRUE)), version = "1.3.0", results = TRUE,
                      bundle = TRUE, file = tempfile(fileext = ".lcqc"), saved_at = Sys.time(), uid = NULL,
                      excluded = integer(0), file_name = "run.csv") {
  content <- fake_content(raw = raw, file_name = file_name, version = version, serial = serial, results = results,
                          excluded = excluded)
  if (isTRUE(bundle)) content$results_bundle <- lcqc_results_bundle_legacy(content)
  header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = version, r_version = R.version.string,
                 saved_at = format(saved_at, "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC",
                 files = list(list(name = file_name, md5 = .lcqc_md5_raw(raw))),
                 steps_done = if (results) c("infile", "baseline", "peak_detection", "integration", "symmetry", "metrics")
                              else "infile")
  if (!is.na(serial) || !is.null(uid)) header$registry <- list(serial = if (!is.na(serial)) serial, analysis_uid = uid)
  lcqc_analysis_file_write(list(header = header, content = content), file)
  file
}

#Path of a fixture of tests/testthat/fixtures/db.
db_fixture <- function(name) testthat::test_path("fixtures", "db", name)

#A registry made through the registry API (WP1): 2 product lines, 3 products, 2 lots (L-A with a child lot L-A1),
#8 columns, 2 instruments, 2 test mixes (one expired), an approved method version (the settings of fake_settings())
#as the default method of products P-150 and P-250. Returns a list of ids (columns named by serial).
db_registry_fixture <- function(db) {
  l1 <- lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####"))
  l2 <- lcqc_db_line_save(db, list(name = "HILIC", serial_pattern = "HIL-####"))
  m <- lcqc_db_method_save(db, "RP standard test")
  v <- lcqc_db_method_version_new(db, m, fake_settings(), conditions = list(mp = "Methanol/water 70:30", temp = "30"),
                                  change_note = "first version")
  lcqc_db_method_version_status(db, v, "approved")
  p1 <- lcqc_db_product_save(db, list(part_number = "P-150", name = "C18 150 x 4.6 mm", line = l1, length_mm = 150,
                                      id_mm = 4.6, particle_um = 5, default_method = m))
  p2 <- lcqc_db_product_save(db, list(part_number = "P-250", name = "C18 250 x 4.6 mm", line = l1, length_mm = 250,
                                      id_mm = 4.6, particle_um = 5, default_method = m))
  p3 <- lcqc_db_product_save(db, list(part_number = "H-100", name = "HILIC 100 x 2.1 mm", line = l2, length_mm = 100,
                                      id_mm = 2.1, particle_um = 3))
  la <- lcqc_db_lot_save(db, list(lot_number = "L-A", line = l1, material = "C18 silica", manufactured_on = "2026-11-02"))
  la1 <- lcqc_db_lot_save(db, list(lot_number = "L-A1", parent_lot = la, kind = "packing", line = l1))
  lb <- lcqc_db_lot_save(db, list(lot_number = "L-B", line = l2, material = "HILIC silica"))
  add <- function(serials, product, lot, ...) {
    r <- lcqc_db_columns_add(db, serials, product = product, lot = lot, ...)
    stats::setNames(r$column_id, r$serial)
  }
  cols <- c(add(c("C18-0001", "C18-0002", "C18-0003"), p1, la, station = "S1", hardware_lot = "HW-9",
                packed_on = as.Date("2026-12-01")),
            add(c("C18-0004", "C18-0005"), p2, la1, station = "S2", hardware_lot = "HW-10",
                packed_on = as.Date("2026-12-05")),
            add(c("HIL-0001", "HIL-0002", "HIL-0003"), p3, lb, station = "S1", packed_on = as.Date("2026-12-10")))
  i1 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1", match_text = "HPLC"))
  i2 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-2"))
  t1 <- lcqc_db_register_save(db, "test_mix", list(name = "RP mix", lot_number = "TM-0457", expires_on = "2030-03-01"))
  t2 <- lcqc_db_register_save(db, "test_mix", list(name = "RP mix", lot_number = "TM-0001", expires_on = "2020-01-01"))
  list(lines = c(l1, l2), method = m, version = v, products = c(P150 = p1, P250 = p2, H100 = p3),
       lots = c(A = la, A1 = la1, B = lb), columns = cols, instruments = c(i1, i2), test_mixes = c(ok = t1, expired = t2))
}

#Record a fake analysis (its own random raw file) and return the lcqc_db_record() result. saved_at: POSIXct.
db_rec <- function(db, column = NULL, ..., saved_at = Sys.time(), raw = as.raw(sample(0:255, 64, replace = TRUE)),
                   version = "1.3.0", serial = NA) {
  f <- fake_lcqc(serial = serial, raw = raw, saved_at = saved_at, version = version)
  lcqc_db_record(db, f, column = column, ...)
}
db_status <- function(db, serial) {
  lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT status, attention FROM lc_column WHERE serial = ?",
                                                 params = list(serial)))
}

#Phase 3 (design/phase3_certificates_spec.md 5.9, Q4): a column ships only with an issued certificate. The Phase 2
#tests of the shipping mechanics (status, shipments, returns, attention, trace) make no certificates, so they switch
#the gate off for the calling test (or fixture); the gate itself is tested in test-db-cert.R.
local_ship_gate_off <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(.lcqc_ship_gate = function(con, column_id) NA_character_, .package = "lcqc",
                                  .env = env)
}
