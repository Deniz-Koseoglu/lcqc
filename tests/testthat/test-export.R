# Exports for a LIMS (Phase 6 part 2, design/phase6_trending_exports_testmixes_spec.md 3.1-3.3, 6): the results export
# (CSV and JSON of schema version 1, snapshots on a fixture database, the shipped schema documents), the netCDF classic
# writer and the ANDI chromatography files (round trip through read_andi(), ncdf4 when installed).

# Volatile parts of an export (uids, hashes, times of the export, version) replaced by placeholders.
ex_mask <- function(txt) {
  txt <- gsub("[0-9a-f]{64}", "<sha256>", txt)
  txt <- gsub("[0-9a-f]{32}", "<uid>", txt)
  txt <- gsub("\"file[0-9a-f]+\\.lcqc\"", "\"<temp file>.lcqc\"", txt)
  txt <- gsub("\"exported_at\": \"[^\"]*\"", "\"exported_at\": \"<time>\"", txt)
  gsub("\"lcqc_version\": \"[^\"]*\"", "\"lcqc_version\": \"<version>\"", txt)
}
ex_text <- function(f) rawToChar(readBin(f, "raw", file.size(f)))

# A database with the test-mix method, a product with a Russian name, two columns (C18-0101 of lot L-A, C18-0102 of a
# lot with a Russian and Turkish number): analysis 1 (C18-0101)
# evaluated against the method version (Turkish analyst, instrument, test mix, injection time in UTC); analysis 2
# (C18-0102) without a method version (no evaluation, no verdict).
ex_fixture <- function(db) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  p <- lcqc_db_product_save(db, list(part_number = "TM-150",
                                     name = "\u041a\u043e\u043b\u043e\u043d\u043a\u0430 C18 150 x 4.6",
                                     line = r$lines[1], length_mm = 150, id_mm = 4.6, particle_um = 5,
                                     default_method = fm$method))
  lcqc_db_columns_add(db, "C18-0101", product = p, lot = r$lots[["A"]])
  ru_tr <- lcqc_db_lot_save(db, list(lot_number = "\u041b\u043e\u0442-\u015e1", line = r$lines[1]))
  lcqc_db_columns_add(db, "C18-0102", product = p, lot = ru_tr)
  t0 <- as.POSIXct("2026-12-20 09:00:00", tz = "UTC")
  a1 <- rec_testmix(db, "C18-0101", method_version = fm$version, run_values = list(bp = 150), saved_at = t0,
                    injected_at = "2026-12-20T08:30:00.000Z", analyst = "G\u00fcl \u015eahin",
                    instrument = r$instruments[1], test_mix = r$test_mixes[["ok"]])
  a2 <- rec_testmix(db, "C18-0102", saved_at = t0 + 3600)
  list(r = r, fm = fm, product = p, a1 = a1$analysis_id, a2 = a2$analysis_id)
}

# Required keys, documented keys and value types of a parsed JSON value against a (sub)schema of the shipped schema.
ex_check_schema <- function(x, s, path = "$") {
  types <- unlist(s$type)
  if (is.null(x)) {
    if (!is.null(types)) expect_true("null" %in% types, info = paste(path, "is null"))
    return(invisible())
  }
  if (!is.null(s$const)) expect_identical(x, s$const, info = path)
  if (!is.null(types)) {
    ok <- (is.list(x) && !is.null(names(x)) && "object" %in% types) ||
      (is.list(x) && is.null(names(x)) && ("array" %in% types || ("object" %in% types && !length(x)))) ||
      (is.character(x) && "string" %in% types) || (is.logical(x) && "boolean" %in% types) ||
      (is.numeric(x) && "number" %in% types) || (is.numeric(x) && "integer" %in% types && all(x == round(x)))
    expect_true(ok, info = paste(path, "has the type", paste(types, collapse = "/")))
  }
  if (is.list(x) && !is.null(s$required)) {
    expect_identical(setdiff(unlist(s$required), names(x)), character(0), info = paste(path, "required"))
  }
  if (is.list(x) && !is.null(s$properties)) {
    expect_identical(setdiff(names(x), names(s$properties)), character(0), info = paste(path, "undocumented"))
    for (k in intersect(names(x), names(s$properties))) ex_check_schema(x[[k]], s$properties[[k]], paste0(path, "$", k))
  }
  if (is.list(x) && is.list(s$additionalProperties) && !is.null(names(x))) {
    for (k in names(x)) ex_check_schema(x[[k]], s$additionalProperties, paste0(path, "$", k))
  }
  if (is.list(x) && is.null(names(x)) && !is.null(s$items)) {
    for (i in seq_along(x)) ex_check_schema(x[[i]], s$items, paste0(path, "[", i, "]"))
  }
  invisible()
}

test_that("CSV export: fixed columns, CRLF, UTF-8 without BOM, values, snapshot", {
  db <- local_test_db()
  fx <- ex_fixture(db)
  f <- tempfile(fileext = ".csv")
  out <- lcqc_db_export(db, f, product = "TM-150")
  expect_identical(attr(out, "n_analyses"), 2L)
  b <- readBin(f, "raw", file.size(f))
  expect_false(identical(b[1:3], as.raw(c(0xEF, 0xBB, 0xBF))))
  txt <- rawToChar(b)
  Encoding(txt) <- "UTF-8"
  expect_true(endsWith(txt, "\r\n"))
  expect_false(grepl("[^\r]\n", txt))
  lines <- strsplit(txt, "\r\n", fixed = TRUE)[[1]]
  expect_identical(strsplit(lines[1], ",", fixed = TRUE)[[1]], lcqc:::.lcqc_export_csv_cols)
  # the documented column order (inst/schemas/lcqc-results-1.csv.md) is the order written
  md <- readLines(lcqc_export_schema("csv"), encoding = "UTF-8")
  doc <- sub("^\\| *[0-9]+ *\\| *([a-z0-9_]+) *\\|.*$", "\\1", grep("^\\| *[0-9]+ *\\|", md, value = TRUE))
  expect_identical(doc, lcqc:::.lcqc_export_csv_cols)
  d <- utils::read.csv(f, colClasses = "character", na.strings = character(0), encoding = "UTF-8")
  expect_identical(names(d), lcqc:::.lcqc_export_csv_cols)
  expect_setequal(unique(d$a_number), c("A-000001", "A-000002"))
  expect_identical(unique(d$a_number), c("A-000001", "A-000002"))       # order saved
  expect_identical(unique(d$schema_version), "1")
  e1 <- d[d$a_number == "A-000001", ]
  e2 <- d[d$a_number == "A-000002", ]
  expect_identical(unique(e1$method_name), "Test mix method")
  expect_identical(unique(e1$method_version), "1")
  expect_identical(unique(e1$saved_at), "2026-12-20T09:00:00.000Z")
  expect_identical(unique(e1$injected_at), "2026-12-20T08:30:00.000Z")
  expect_setequal(unique(e1$row_type), c("peak", "pair", "column", "spec"))
  # a peak row: the named peak's name and lineage; the results of the peak
  nap <- e1[e1$row_type == "peak" & e1$peak_name == "naphthalene", ]
  expect_identical(unique(nap$peak_lineage_uid), "L-nap")
  expect_identical(nap$value[nap$metric == "k"], "5")
  expect_identical(nap$value[nap$metric == "N_USP"], "15000")
  expect_identical(nap$unit[nap$metric == "rt"], "min")
  expect_identical(nap$unit[nap$metric == "area_pct"], "%")
  pr <- e1[e1$row_type == "pair", ]
  expect_identical(pr$metric, "Rs_USP")
  expect_identical(c(pr$peak_name, pr$peak2_name, pr$peak2_lineage_uid), c("toluene", "naphthalene", "L-nap"))
  # spec rows: limits, printed value, pass, severity
  sp <- e1[e1$row_type == "spec", ]
  expect_identical(nrow(sp), 8L)
  n <- sp[sp$metric == "N_USP", ]
  expect_identical(c(n$spec_lower, n$spec_upper, n$value_printed, n$pass, n$severity, n$peak_name, n$peak_no),
                   c("12000", "", "15000", "true", "release", "naphthalene", "3"))
  expect_identical(sp$severity[sp$metric == "rt"], "info")
  # missing values are empty fields; analysis 2 has no method, no verdict, no specifications
  expect_identical(unique(e2$method_name), "")
  expect_identical(unique(e2$verdict), "")
  expect_false("spec" %in% e2$row_type)
  expect_identical(unique(e2$injected_at), "")
  expect_identical(unique(e2$lot_number), "\u041b\u043e\u0442-\u015e1")
  expect_identical(unique(e1$lot_number), "L-A")
  # snapshot of the layout (volatile uids and hashes masked)
  snap <- tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(ex_mask(txt))), snap)
  expect_snapshot_file(snap, "export-v1.csv")
})

test_that("CSV options: separator, BOM, quoting; selections and current analyses", {
  db <- local_test_db()
  fx <- ex_fixture(db)
  f <- tempfile(fileext = ".csv")
  lcqc_db_export(db, f, sep = ";", bom = TRUE, serial = "C18-0102")
  b <- readBin(f, "raw", file.size(f))
  expect_identical(b[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
  first <- strsplit(rawToChar(b[-(1:3)]), "\r\n", fixed = TRUE)[[1]][1]
  expect_identical(first, paste(lcqc:::.lcqc_export_csv_cols, collapse = ";"))
  d <- utils::read.csv(f, sep = ";", colClasses = "character", fileEncoding = "UTF-8-BOM")
  expect_identical(unique(d$serial), "C18-0102")
  # RFC 4180 quoting
  q <- lcqc:::.lcqc_csv_bytes(data.frame(a = c("x,y", "say \"hi\"", "two\nlines", "\u015fi\u015f"), b = "1"))
  expect_identical(rawToChar(q), enc2utf8(paste0("a,b\r\n\"x,y\",1\r\n\"say \"\"hi\"\"\",1\r\n\"two\nlines\",1\r\n",
                                                  "\u015fi\u015f,1\r\n")))
  expect_identical(lcqc:::.lcqc_csv_num(c(1 / 3, 15000, NA, Inf, 1e-8)),
                   c("0.333333333333333", "15000", "", "", "1e-08"))
  # selections
  sel <- function(...) {
    g <- tempfile(fileext = ".json")
    lcqc_db_export(db, g, format = "json", ...)
    vapply(jsonlite::fromJSON(g, simplifyVector = FALSE)$analyses, function(a) a$a_number, "")
  }
  expect_identical(sel(), c("A-000001", "A-000002"))
  expect_identical(sel(ids = "A-000002"), "A-000002")
  expect_identical(sel(ids = fx$a1, product = "TM-150"), "A-000001")
  expect_identical(sel(product = "P-150"), character(0))
  expect_identical(sel(lot = "L-A"), "A-000001")
  expect_identical(sel(from = "2030-01-01"), character(0))
  expect_identical(sel(to = Sys.Date() + 1), c("A-000001", "A-000002"))
  lcqc_db_invalidate(db, fx$a2, reason = "wrong vial")
  expect_identical(sel(), "A-000001")
  g <- tempfile(fileext = ".json")
  lcqc_db_export(db, g, format = "json", current_only = FALSE)
  j <- jsonlite::fromJSON(g, simplifyVector = FALSE)
  expect_identical(vapply(j$analyses, function(a) a$current, TRUE), c(TRUE, FALSE))
  # an empty selection writes the header only
  lcqc_db_export(db, f, from = "2030-01-01")
  expect_identical(rawToChar(readBin(f, "raw", file.size(f))),
                   paste0(paste(lcqc:::.lcqc_export_csv_cols, collapse = ","), "\r\n"))
  expect_error(lcqc_db_export(db, f, schema_version = 2), "schema version 1")
  expect_error(lcqc_db_export(db, f, sep = "."), "sep")
})

test_that("JSON export: the shipped schema's required keys and types, null for missing, snapshot", {
  db <- local_test_db()
  fx <- ex_fixture(db)
  f <- tempfile(fileext = ".json")
  lcqc_db_export(db, f, format = "json")
  b <- readBin(f, "raw", file.size(f))
  expect_false(identical(b[1:3], as.raw(c(0xEF, 0xBB, 0xBF))))
  j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  s <- jsonlite::fromJSON(lcqc_export_schema("json"), simplifyVector = FALSE)
  expect_identical(s$`$schema`, "https://json-schema.org/draft/2020-12/schema")
  ex_check_schema(j, s)
  expect_identical(j$schema, "lcqc-results")
  expect_identical(j$schema_version, 1L)
  expect_match(j$exported_at, "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}\\.\\d{3}Z$")
  expect_identical(j$exported_by, "TESTDOM\\tester")
  expect_identical(j$database_uid, db$uid)
  expect_identical(j$units$rt, "min")
  expect_identical(j$units$t0, "min")
  a1 <- j$analyses[[1]]
  expect_identical(a1$analyst, "G\u00fcl \u015eahin")
  expect_identical(a1$column$product_name, "\u041a\u043e\u043b\u043e\u043d\u043a\u0430 C18 150 x 4.6")
  expect_identical(a1$injected_at, "2026-12-20T08:30:00.000Z")
  expect_identical(a1$method$version_no, 1L)
  expect_identical(a1$instrument, "HPLC-1")
  expect_identical(a1$test_mix, list(name = "RP mix", lot_number = "TM-0457"))
  expect_identical(a1$column_dimensions, list(len_mm = 150L, id_mm = 4.6, dp_um = 5L))
  expect_identical(a1$conditions$mp, "ACN/water 60:40")
  expect_identical(a1$spec_source, "version")
  expect_identical(a1$files[[1]]$role, "analysis")
  nap <- Filter(function(p) identical(p$named_peak$name, "naphthalene"), a1$peaks)[[1]]
  expect_identical(nap$results$k, 5L)
  expect_identical(nap$named_peak$lineage_uid, "L-nap")
  expect_identical(a1$column_results$t0, 1L)
  expect_identical(length(a1$specs), 8L)
  expect_true(all(vapply(a1$specs, function(x) is.logical(x$pass), TRUE)))
  a2 <- j$analyses[[2]]
  expect_null(a2$method)
  expect_null(a2$verdict)
  expect_null(a2$injected_at)
  expect_null(a2$batch)
  expect_null(a2$certificate)
  expect_identical(a2$specs, list())
  expect_identical(a2$flags, list())
  # 15 significant digits
  expect_match(ex_text(f), "\"area_pct\": 9.52380952380952[,\n]")
  snap <- tempfile(fileext = ".json")
  writeBin(charToRaw(enc2utf8(ex_mask(rawToChar(b)))), snap)
  expect_snapshot_file(snap, "export-v1.json")
})

test_that("corrected plate numbers and the peak capacity are exported with the values they were calculated with (1.5.2)", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  p <- lcqc_db_product_save(db, list(part_number = "TM-150", name = "C18 test-mix column", line = r$lines[1],
                                     length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = fm$method))
  lcqc_db_columns_add(db, c("C18-0101", "C18-0102"), product = p, lot = r$lots[["A"]])
  def <- lcqc_db_method_definition(db, fm$version)
  s <- list(lcqc_version = "1.5.2",
            perf = list(tplate = list(method = list(selected = c("USP", "MOM")), tg = list(value = 10),
                                      ec_vol = list(value = 5), ec_var = list(value = 2)),
                        addmets = list(flow = list(value = 1))))
  rec <- function(serial, settings, conditions, shift = 0) {
    run <- lcqc_process(fake_testmix(serial, shift = shift), settings, method = def, conditions = conditions)
    f <- withr::local_tempfile(fileext = ".lcqc", .local_envir = parent.frame(2))
    lcqc_run_write(run, f)
    lcqc_db_record(db, f, column = serial, method_version = fm$version, run_values = list(bp = 150))
  }
  # a batch's instrument value (the run's conditions) takes the place of the settings', as in lcqc_process()
  a1 <- rec("C18-0101", s, list(bp = 150, ec_var = 20))
  # an analysis without corrected plate numbers or peak capacity: its file is not needed, nothing is added
  a2 <- rec("C18-0102", list(lcqc_version = "1.5.2"), list(bp = 150), shift = 0.05)
  js <- withr::local_tempfile(fileext = ".json")
  lcqc_db_export(db, js, "json")
  j <- jsonlite::read_json(js)
  cr <- lapply(j$analyses, function(a) a$column_results)
  names(cr) <- vapply(j$analyses, function(a) a$column$serial, "")
  expect_true(all(c("Nc_USP", "pcap") %in% c(names(j$analyses[[1]]$peaks[[1]]$results), names(cr[["C18-0101"]]))))
  expect_equal(unlist(cr[["C18-0101"]][c("ec_vol", "ec_var", "tg")]), c(ec_vol = 5, ec_var = 20, tg = 10))
  expect_false(any(c("ec_vol", "ec_var", "tg") %in% names(cr[["C18-0102"]])))
  expect_identical(unlist(j$units[c("ec_vol", "ec_var", "tg")]), c(ec_vol = "uL", ec_var = "uL2", tg = "min"))
  cs <- withr::local_tempfile(fileext = ".csv")
  lcqc_db_export(db, cs, "csv")
  d <- utils::read.csv(cs, colClasses = "character", check.names = FALSE, encoding = "UTF-8")
  expect_identical(names(d), lcqc:::.lcqc_export_csv_cols)
  x <- d[d$metric %in% c("ec_vol", "ec_var", "tg"), c("serial", "row_type", "metric", "value", "unit")]
  rownames(x) <- NULL
  expect_identical(x, data.frame(serial = "C18-0101", row_type = "column", metric = c("ec_vol", "ec_var", "tg"),
                                 value = c("5", "20", "10"), unit = c("uL", "uL2", "min"), stringsAsFactors = FALSE))
  # an analysis saved by the app has its settings only (no run conditions)
  b <- list(settings = s)
  expect_identical(lcqc:::.lcqc_plate_inputs_of(b, list()), c(ec_vol = 5, ec_var = 2, tg = 10))
  expect_identical(lcqc:::.lcqc_plate_inputs_of(list(settings = list()), list()), c(ec_vol = NA_real_, ec_var = NA_real_, tg = NA_real_))
})

test_that("a database of LCQC 1.3.0 (schema 1, read-only until upgraded) exports without evaluations", {
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  dir.create(file.path(dir, "lcqc-backups"))
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  db <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  f <- tempfile(fileext = ".json")
  out <- lcqc_db_export(db, f, format = "json", current_only = FALSE)
  expect_gt(attr(out, "n_analyses"), 0L)
  j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  ex_check_schema(j, jsonlite::fromJSON(lcqc_export_schema("json"), simplifyVector = FALSE))
  expect_true(all(vapply(j$analyses, function(a) is.null(a$batch) && is.null(a$spec_source) &&
                           !length(a$specs) && is.null(a$certificate), TRUE)))
  g <- tempfile(fileext = ".csv")
  lcqc_db_export(db, g)
  d <- utils::read.csv(g, colClasses = "character")
  expect_identical(names(d), lcqc:::.lcqc_export_csv_cols)
  expect_false("spec" %in% d$row_type)
  expect_identical(attr(lcqc_db_export(db, g, batch = 1), "n_analyses"), 0L)
})

test_that("netCDF classic writer: CDF-1 signature, UTF-8 cut on a character boundary, ANDI stamps", {
  f <- tempfile(fileext = ".nc")
  lcqc:::.nc_write_classic(f, dims = list(n = 3), vars = list(v = list(dims = "n", type = "double", data = 1:3)),
                           gatts = list(title = "t"))
  b <- readBin(f, "raw", 4)
  expect_identical(b, c(charToRaw("CDF"), as.raw(1)))
  cut <- lcqc:::.nc_utf8_cut
  expect_identical(cut("abc", 31), charToRaw("abc"))
  ru <- strrep("\u0436", 20)                                   # 2 bytes each
  r <- cut(ru, 31)
  expect_identical(length(r), 30L)
  expect_true(validUTF8(rawToChar(r)))
  r3 <- cut(paste0("a", strrep("\u20ac", 12)), 31)             # 3 bytes each after one ASCII byte
  expect_identical(length(r3), 31L)
  expect_true(validUTF8(rawToChar(r3)))
  r4 <- cut(paste0("ab", strrep("\u20ac", 12)), 31)
  expect_identical(length(r4), 29L)
  expect_identical(cut(NA, 31), raw(0))
  st <- lcqc:::.nc_andi_stamp
  expect_identical(st("2026-12-20T08:30:00.000Z"), "20261220083000+0000")
  expect_identical(st("2026-12-20T08:30:00"), "20261220083000")
  expect_identical(st(as.POSIXct("2026-12-20 11:30:00", tz = "Etc/GMT-3")), "20261220083000+0000")
  expect_identical(st("20261220083000-0500"), "20261220083000-0500")
  expect_identical(st(NULL), "")
})

test_that("lcqc_write_andi: round trip through read_andi (time, signal at float precision, peaks, names, attributes)", {
  t <- seq(0, 12, by = 0.01)
  y <- 1000 * exp(-((t - 4) / 0.05)^2) + 350.123456 * exp(-((t - 6) / 0.06)^2) + 0.1234567
  long_tr <- "\u00c7ok uzun bir pik ad\u0131: \u015fi\u015fe \u00f6l\u00e7\u00fcm\u00fc"
  peaks <- data.frame(rt = c(4, 6), rt_start = c(3.85, 5.8), rt_end = c(4.2, 6.25), height = c(1000, 350.12),
                      area = c(88.6, 37.25), area_pct = c(70.4, 29.6),
                      name = c("\u0442\u043e\u043b\u0443\u043e\u043b", long_tr), stringsAsFactors = FALSE)
  f <- tempfile(fileext = ".cdf")
  lcqc_write_andi(data.frame(Time = t, Signal = y), f, peaks = peaks,
                  meta = list(sample_name = "C18-0101", sample_id = "SN 1", operator_name = "G\u00fcl",
                              injection_date_time_stamp = "2026-12-20T08:30:00.000Z", detector_name = "UV 254 nm",
                              detector_unit = "mAU", company_method_name = "Test mix method v1",
                              source_file_reference = "run.lcd", sample_type = "column_test"))
  expect_identical(readBin(f, "raw", 4), c(charToRaw("CDF"), as.raw(1)))
  x <- read_andi(f)
  ch <- x$chromatogram[["UV 254 nm"]]
  expect_equal(ch$R_Time, t, tolerance = 1e-6)
  expect_equal(ch$Intensity, y, tolerance = 1e-6)                    # float precision
  expect_false(isTRUE(all.equal(ch$Intensity, y, tolerance = 1e-12)))  # (it is float, not double)
  pt <- x$ptable[["Peak Table"]]
  expect_equal(pt$RTime, peaks$rt, tolerance = 1e-6)
  expect_equal(pt$ITime, peaks$rt_start, tolerance = 1e-6)
  expect_equal(pt$FTime, peaks$rt_end, tolerance = 1e-6)
  expect_equal(pt$Area, peaks$area, tolerance = 1e-6)
  expect_equal(pt$Height, peaks$height, tolerance = 1e-6)
  expect_identical(pt$Name[1], "\u0442\u043e\u043b\u0443\u043e\u043b")
  expect_true(validUTF8(pt$Name[2]))
  expect_true(startsWith(long_tr, pt$Name[2]))
  expect_lte(nchar(pt$Name[2], "bytes"), 31L)
  m <- x$metadata
  expect_identical(m[["Sample Name"]], "C18-0101")
  expect_identical(m[["Sample ID"]], "SN 1")
  expect_identical(m[["Operator Name"]], "G\u00fcl")
  expect_identical(m[["Acquired"]], "20261220083000+0000")
  expect_identical(m[["Detector Unit"]], "mAU")
  expect_identical(m[["Company"]], "Test mix method v1")
  expect_identical(m[["Sample Type"]], "column_test")
  expect_match(m[["Origin"]], "^LCQC")
  nc <- lcqc:::.nc_read(f)
  ga <- nc$gatts
  expect_identical(ga$dataset_completeness, "C1+C2")
  expect_identical(ga$retention_unit, "Seconds")
  expect_identical(ga$separation_experiment_type, "liquid chromatography")
  expect_identical(ga$source_file_reference, "run.lcd")
  expect_match(ga$dataset_date_time_stamp, "^\\d{14}\\+0000$")
  expect_false("raw_data_retention" %in% nc$vars)
  expect_identical(nc$var_atts$ordinate_values$uniform_sampling_flag, "Y")
  expect_equal(nc$get("peak_area_percent"), peaks$area_pct, tolerance = 1e-6)
  # double precision: exact
  f2 <- tempfile(fileext = ".cdf")
  lcqc_write_andi(data.frame(t, y), f2, precision = "double")
  x2 <- read_andi(f2)
  expect_identical(x2$chromatogram[[1]]$Intensity, y)
  expect_identical(lcqc:::.nc_read(f2)$gatts$dataset_completeness, "C1")
  expect_identical(x2$ptable, "No peak table was found.")
  # uneven sampling: every time in raw_data_retention, flag N
  tu <- c(0, 0.1, 0.25, 0.3, 0.9, 1)
  f3 <- tempfile(fileext = ".cdf")
  lcqc_write_andi(data.frame(tu, seq_along(tu)), f3, peaks = data.frame(rt = 0.3, area = 2))
  n3 <- lcqc:::.nc_read(f3)
  expect_identical(n3$var_atts$ordinate_values$uniform_sampling_flag, "N")
  x3 <- read_andi(f3)
  expect_equal(x3$chromatogram[[1]]$R_Time, tu, tolerance = 1e-6)
  expect_identical(x3$ptable[["Peak Table"]]$Area_Percent, 100)
  expect_true(is.na(x3$ptable[["Peak Table"]]$Height))
  # read_andi()'s own result can be written back
  f4 <- tempfile(fileext = ".cdf")
  lcqc_write_andi(x, f4, peaks = x$ptable)
  expect_identical(read_andi(f4)$ptable[["Peak Table"]]$Name, pt$Name)
  expect_error(lcqc_write_andi(data.frame(t = 1), f4), "first two columns")
})

test_that("lcqc_write_andi files are read by ncdf4", {
  skip_if_not_installed("ncdf4")
  f <- tempfile(fileext = ".cdf")
  t <- seq(0, 2, by = 0.5)
  lcqc_write_andi(data.frame(t, c(1, 2, 3, 2, 1)), f, peaks = data.frame(rt = 1, area = 3, name = "uracil"),
                  meta = list(sample_name = "S1"))
  nc <- ncdf4::nc_open(f)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  expect_equal(as.numeric(ncdf4::ncvar_get(nc, "ordinate_values")), c(1, 2, 3, 2, 1))
  expect_equal(as.numeric(ncdf4::ncvar_get(nc, "actual_sampling_interval")), 30)
  expect_equal(as.numeric(ncdf4::ncvar_get(nc, "peak_retention_time")), 60)
  expect_identical(trimws(as.vector(ncdf4::ncvar_get(nc, "peak_name"))), "uracil")
  expect_identical(ncdf4::ncatt_get(nc, 0, "sample_name")$value, "S1")
  expect_identical(ncdf4::ncatt_get(nc, 0, "dataset_completeness")$value, "C1+C2")
})

test_that("lcqc_db_export_andi: raw signal of the analysis' channel, named peaks, folder and zip, processed signal", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  p <- lcqc_db_product_save(db, list(part_number = "TM-150", name = "C18 test-mix column", line = r$lines[1],
                                     length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = fm$method))
  lcqc_db_columns_add(db, "C18-0101", product = p, lot = r$lots[["A"]])
  def <- lcqc_db_method_definition(db, fm$version)
  f <- pe_file(def, "C18-0101")
  raw <- utils::read.csv(fake_testmix("C18-0101"))
  rec <- lcqc_db_record(db, f, column = "C18-0101", method_version = fm$version, run_values = list(bp = 150),
                        analyst = "G\u00fcl")
  out <- withr::local_tempdir()
  idx <- lcqc_db_export_andi(db, rec$analysis_id, dir = out)
  expect_identical(idx$file, "A-000001_C18-0101.cdf")
  expect_true(is.na(idx$problem))
  expect_true(file.exists(idx$path))
  x <- read_andi(idx$path)
  ch <- x$chromatogram[[1]]
  expect_equal(ch$R_Time, raw$Time, tolerance = 1e-6)
  expect_equal(ch$Intensity, raw$Signal, tolerance = 1e-6)
  pt <- x$ptable[["Peak Table"]]
  pk <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM analysis_peak WHERE analysis_id = ?
                                                              ORDER BY peak_no", params = list(rec$analysis_id)))
  expect_identical(nrow(pt), nrow(pk))
  expect_equal(pt$RTime, pk$rt, tolerance = 1e-6)
  expect_equal(pt$Area, pk$area, tolerance = 1e-6)
  expect_true(all(c("uracil", "toluene", "naphthalene", "biphenyl") %in% pt$Name))
  expect_identical(x$metadata[["Operator Name"]], "G\u00fcl")
  expect_identical(x$metadata[["Company"]], "Test mix method v1")
  expect_identical(x$metadata[["Sample Type"]], "column_test")
  # zip only, names that repeat, an analysis that cannot be read
  z <- tempfile(fileext = ".zip")
  bad <- db_rec(db)                                            # random bytes: no readable chromatogram
  idx2 <- lcqc_db_export_andi(db, c(rec$analysis_id, rec$analysis_id, bad$analysis_id), zip = z,
                              name = "{serial}.cdf")
  expect_identical(nrow(idx2), 2L)
  expect_identical(idx2$file[1], "C18-0101.cdf")
  expect_true(is.na(idx2$file[2]))
  expect_false(is.na(idx2$problem[2]))
  expect_identical(attr(idx2, "zip"), z)
  expect_identical(utils::unzip(z, list = TRUE)$Name, "C18-0101.cdf")
  # the processed signal: the same time axis, another signal
  idx3 <- lcqc_db_export_andi(db, rec$analysis_id, dir = out, signal = "processed", name = "{a_number}_p.cdf")
  x3 <- read_andi(idx3$path)
  expect_identical(nrow(x3$chromatogram[[1]]), nrow(ch))
  expect_false(isTRUE(all.equal(x3$chromatogram[[1]]$Intensity, ch$Intensity)))
})
