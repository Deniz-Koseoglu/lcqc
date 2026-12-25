#Exports for a LIMS in the app (Phase 6 unit E2; design/phase6_trending_exports_testmixes_spec.md 3.4, 11): the "Export for
#LIMS..." dialog (utils/db_lims_export.R: CSV and JSON equal to lcqc_db_export() for the same rows, the selection
#exported as listed, separator and BOM, an ANDI zip with one .cdf per readable analysis), the button on the Batches
#page detail, the Settings card "LIMS export" (preferences of this computer) and tab 9's "Save chromatogram as ANDI
#(.cdf)" (no database needed). shiny::testServer only (no browser).

ex2_html <- function(x) as.character(x$html %||% x)
ex2_bytes <- function(f) readBin(f, "raw", file.size(f))
ex2_json <- function(f) gsub("\"exported_at\": \"[^\"]*\"", "\"exported_at\": \"<time>\"", rawToChar(ex2_bytes(f)))

#A page module with the export dialog only ('scopes', 'stem' as db_lims_export_server() takes them).
ex2_page <- function(id, e, scopes, stem = function() "T-1") {
  shiny::moduleServer(id, function(input, output, session) {
    e$db_lims_export_server(input, output, session, scopes = scopes, stem = stem)
  })
}

test_that("dialog: CSV and JSON of the selection equal lcqc_db_export() for the same rows (invalidated rows as listed); the filter scope; separator and BOM", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 3)
  a1 <- p3_saved_pass(db, "TM-0001", fx$version)$analysis_id
  a2 <- p3_saved_pass(db, "TM-0002", fx$version)$analysis_id
  a3 <- rec_testmix(db, "TM-0003")$analysis_id
  lcqc_db_invalidate(db, a2, reason = "air bubble")
  scopes <- function() e$db_lims_scopes_rows(c(a1, a2), c(a1, a3))
  shiny::testServer(ex2_page, args = list(e = e, scopes = scopes), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    session$setInputs(lims = 1)
    expect_identical(ud$lcqc_db_modal, "lims_export")
    #CSV of the selection (no choice made: the defaults of this computer, CSV with commas, no BOM)
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".csv")
    lcqc_db_export(db, ref, ids = c(a1, a2), current_only = FALSE)
    expect_identical(ex2_bytes(f), ex2_bytes(ref))
    expect_identical(ud$lcqc_lims_last$n, 2L)
    expect_match(rawToChar(ex2_bytes(f)), "A-000002", fixed = TRUE)           # the invalidated row, as selected
    #JSON of the selection
    session$setInputs(lims_format = "json", lims_scope = "selection")
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".json")
    lcqc_db_export(db, ref, format = "json", ids = c(a1, a2), current_only = FALSE)
    expect_identical(ex2_json(f), ex2_json(ref))
    expect_identical(length(jsonlite::fromJSON(f, simplifyVector = FALSE)$analyses), 2L)
    #every row of the current filter, semicolon and BOM
    session$setInputs(lims_format = "csv", lims_scope = "filter", lims_sep = "semicolon", lims_bom = TRUE)
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".csv")
    lcqc_db_export(db, ref, ids = c(a1, a3), current_only = FALSE, sep = ";", bom = TRUE)
    b <- ex2_bytes(f)
    expect_identical(b, ex2_bytes(ref))
    expect_identical(b[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
    expect_match(rawToChar(b[-(1:3)]), "^schema_version;analysis_uid;")
    expect_identical(ud$lcqc_lims_last$scope, "filter")
    expect_length(alerts(), 0L)
  })
  #nothing to export: an alert, no dialog
  shiny::testServer(ex2_page, args = list(e = e, scopes = function() e$db_lims_scopes_rows(numeric(0), numeric(0))), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    session$setInputs(lims = 1)
    expect_null(session$userData$lcqc_db_modal)
    expect_match(alerts()[[1]]$text, "No analyses to export.", fixed = TRUE)
  })
  #a lot scope (its child lots, only analyses that count unless unticked)
  shiny::testServer(ex2_page, args = list(e = e, scopes = function() e$db_lims_scope_lot(fx$lot)), {
    p3_open(e, session, db)
    session$setInputs(lims = 1, lims_format = "csv", lims_scope = "lot")
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".csv")
    lcqc_db_export(db, ref, lot = fx$lot)
    expect_identical(ex2_bytes(f), ex2_bytes(ref))
    expect_identical(session$userData$lcqc_lims_last$n, 2L)                  # a1, a3 (a2 is invalidated)
    session$setInputs(lims_current = FALSE)
    f <- output$lims_dl
    expect_identical(session$userData$lcqc_lims_last$n, 3L)
  })
})

test_that("dialog: ANDI zip with one .cdf per readable analysis (read by read_andi(), named peaks); an unreadable one is listed", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  p <- lcqc_db_product_save(db, list(part_number = "TM-150", name = "C18 test-mix column", line = r$lines[1],
                                     length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = fm$method))
  lcqc_db_columns_add(db, c("C18-0101", "C18-0102"), product = p, lot = r$lots[["A"]])
  def <- lcqc_db_method_definition(db, fm$version)
  ids <- vapply(c("C18-0101", "C18-0102"), function(s) {
    lcqc_db_record(db, pe_file(def, s, shift = if (s == "C18-0101") 0 else 0.002), column = s, method_version = fm$version, run_values = list(bp = 150),
                   analyst = "G\u00fcl")$analysis_id
  }, numeric(1))
  bad <- db_rec(db)$analysis_id                                              # random bytes: no chromatogram
  scopes <- function() e$db_lims_scopes_rows(c(ids, bad), c(ids, bad))
  shiny::testServer(ex2_page, args = list(e = e, scopes = scopes), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    session$setInputs(lims = 1, lims_format = "andi", lims_scope = "selection")
    z <- output$lims_dl
    last <- session$userData$lcqc_lims_last
    expect_identical(last$n, 2L)
    expect_identical(last$n_total, 3L)
    out <- withr::local_tempdir()
    files <- utils::unzip(z, exdir = out)
    expect_setequal(basename(files), c("A-000001_C18-0101.cdf", "A-000002_C18-0102.cdf"))
    for (f in files) {
      x <- read_andi(f)
      pt <- x$ptable[["Peak Table"]]
      expect_true(all(c("uracil", "toluene", "naphthalene", "biphenyl") %in% pt$Name), info = basename(f))
      expect_identical(x$metadata[["Operator Name"]], "G\u00fcl")
    }
    a <- alerts()
    expect_length(a, 1L)
    expect_identical(a[[1]]$type, "warning")
    expect_match(a[[1]]$text, sprintf("A-%06d", as.integer(bad)), fixed = TRUE)
  })
})

test_that("Batches page: Export for LIMS... in the batch detail exports the batch's analyses", {
  skip_if_no_db()
  skip_on_cran()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 2)
  def <- lcqc_db_method_definition(db, fx$version)
  d <- p3_testmix_folder(c("TM-0001", "TM-0002"))
  wd <- file.path(withr::local_tempdir(), "lims-batch")
  lcqc_batch_run(lcqc_batch_plan(d, run_values = rep(150, 2), db = db, version = fx$version), def, wd)
  lcqc_db_batch_save(db, wd)
  b <- lcqc_db_batches(db)
  expect_identical(nrow(b), 1L)
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    ud$lcqc_db_actions$batch_show(b$batch_id[1])
    session$flushReact()
    h <- ex2_html(output$detail)
    expect_match(h, "Export for LIMS...", fixed = TRUE)
    expect_match(h, session$ns("lims"), fixed = TRUE)
    session$setInputs(lims = 1)
    expect_identical(ud$lcqc_db_modal, "lims_export")
    session$setInputs(lims_format = "csv", lims_scope = "batch")
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".csv")
    n <- attr(lcqc_db_export(db, ref, batch = b$batch_id[1]), "n_analyses")
    expect_gt(n, 0L)
    expect_identical(ex2_bytes(f), ex2_bytes(ref))
    expect_identical(ud$lcqc_lims_last$n, as.integer(n))
    expect_length(alerts(), 0L)
  })
})

test_that("Settings card LIMS export: default format, separator and BOM kept per computer, used by the dialog", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 1)
  a1 <- p3_saved_pass(db, "TM-0001", fx$version)$analysis_id
  expect_identical(e$lcqc_prefs_lims(), list(format = "csv", sep = "comma", bom = FALSE))
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    p3_open(e, session, db)
    h <- ex2_html(output$lims)
    expect_match(h, "LIMS export", fixed = TRUE)
    expect_match(h, "Default format", fixed = TRUE)
    session$setInputs(lims_pref_format = "json", lims_pref_sep = "semicolon", lims_pref_bom = TRUE, lims_pref_save = 1)
    expect_identical(e$lcqc_prefs_lims(), list(format = "json", sep = "semicolon", bom = TRUE))
    expect_identical(session$userData$lcqc_db_last_note, "Saved on this computer.")
  })
  #the dialog starts from them
  shiny::testServer(ex2_page, args = list(e = e, scopes = function() e$db_lims_scopes_rows(a1, a1)), {
    p3_open(e, session, db)
    session$setInputs(lims = 1)
    f <- output$lims_dl
    expect_identical(session$userData$lcqc_lims_last$format, "json")
    expect_identical(jsonlite::fromJSON(f)$schema, "lcqc-results")
  })
  #back to the defaults: the keys are removed
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    p3_open(e, session, db)
    session$setInputs(lims_pref_format = "csv", lims_pref_sep = "comma", lims_pref_bom = FALSE, lims_pref_save = 1)
    expect_identical(e$lcqc_prefs_lims(), list(format = "csv", sep = "comma", bom = FALSE))
    expect_false(any(c("lims_format", "lims_sep", "lims_bom") %in% names(e$lcqc_prefs_all())))
  })
})

test_that("tab 9: Save chromatogram as ANDI (.cdf) writes the open chromatogram with the final peaks, armed names and metadata; no database", {
  e <- db_app_test_env()
  db_test_local()
  t <- seq(0, 10, by = 0.01)
  y <- 500 * exp(-((t - 3) / 0.05)^2) + 200 * exp(-((t - 6) / 0.06)^2)
  md <- list(file_name = "run 7.txt", sample_name = "TM mix", sample_id = "SID-7", acquired_raw = "12/20/2026 9:30:00 AM",
             acquired_source = "ascii", instrument_name = "HPLC-1", signal_unit = "mAU")
  #(the final peak table of the open analysis, as db_arm_live() gives it from the detection / integration)
  e$db_arm_live <- function(sync, ...) {
    list(peaks = data.frame(peak_no = 1:2, peak_name = c("pk A", "pk B"), rt = c(3, 6), rt_start = c(2.9, 5.85),
                            rt_end = c(3.1, 6.15), height = c(500, 200), area = c(44.3, 21.3), area_pct = c(67.5, 32.5),
                            stringsAsFactors = FALSE))
  }
  page <- function(id, sync) shiny::moduleServer(id, function(input, output, session) {
    e$db_lims_tab9_server(input, output, session, sync)
  })
  empty <- shiny::reactiveValues(infile = shiny::reactiveValues(chromatogram = NULL, metadata = NULL))
  shiny::testServer(page, args = list(sync = empty), {
    expect_null(output$andi_ui)
  })
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(chromatogram = data.frame(time = t, signal = y), metadata = md))
  shiny::testServer(page, args = list(sync = sync), {
    expect_match(ex2_html(output$andi_ui), "Save chromatogram as ANDI (.cdf)", fixed = TRUE)
    link <- e$db_link_init(session)
    link$armed <- list(label = "Test mix method v3")
    link$ident <- list(ident = data.frame(peak_no = c(2L, NA), name = c("toluene", "uracil"), stringsAsFactors = FALSE))
    session$setInputs(tpars_oper = "G\u00fcl", tpars_detect = "UV 254 nm")
    f <- output$andi_dl
    expect_identical(readBin(f, "raw", 4), c(charToRaw("CDF"), as.raw(1)))
    x <- read_andi(f)
    ch <- x$chromatogram[[1]]
    expect_equal(ch$R_Time, t, tolerance = 1e-6)
    expect_equal(ch$Intensity, y, tolerance = 1e-4)
    pt <- x$ptable[["Peak Table"]]
    expect_identical(pt$Name, c("pk A", "toluene"))
    expect_equal(pt$RTime, c(3, 6), tolerance = 1e-6)
    expect_identical(x$metadata[["Operator Name"]], "G\u00fcl")
    expect_identical(x$metadata[["Company"]], "Test mix method v3")
    m <- session$userData$lcqc_lims_tab9_last$meta
    expect_identical(m$sample_name, "TM mix")
    expect_identical(m$sample_id, "SID-7")
    expect_identical(m$detector_name, "UV 254 nm")
    expect_identical(m$source_file_reference, "run 7.txt")
    expect_identical(m$injection_date_time_stamp, "2026-12-20T09:30:00")
    expect_identical(e$db_lims_tab9_name(md), "run_7.cdf")
  })
})
