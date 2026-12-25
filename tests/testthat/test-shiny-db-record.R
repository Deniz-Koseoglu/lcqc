#The link, the Save to database dialog, the history (Analyses page), the Trace page and the import of older analyses
#(Phase 2, WP4; design/phase2_database_spec.md 4.1-4.8, 2.4-2.7, 3.6). shiny::testServer only (no browser): the
#root-level part of the app (column chip, link, Save dialog, import) runs in one test app with a mock 'sync'; the
#analysis being saved is injected (snapshot_fun), and the fields of tabs 8 and 9 are a plain store (rec_env()).

# ---- harness ---------------------------------------------------------------------------------------------------------

#The app's database code with the fields of tabs 8/9 kept in e$fields (what the link reads and writes).
rec_env <- function(env = parent.frame()) {
  e <- db_app_test_env(env)
  e$fields <- new.env()
  e$writes <- list()
  e$db_link_get <- function(session, id) e$fields[[id]]
  e$db_link_update <- function(session, id, value) {
    e$fields[[id]] <- value
    e$writes[[length(e$writes) + 1L]] <- list(id = id, value = value)
    invisible(NULL)
  }
  e
}

#An analysis as lcqc_analysis_snapshot() returns it: the example chromatogram processed by the chrom_* functions, with
#its own raw file bytes (one injection = one raw file).
rec_snapshot <- function(raw = as.raw(sample(0:255, 64, replace = TRUE)), file_name = "run.csv", settings = NULL) {
  content <- fake_content(raw = raw, file_name = file_name)
  if (!is.null(settings)) content$settings <- settings
  header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.3.0", r_version = R.version.string,
                 saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC",
                 files = list(list(name = file_name, md5 = .lcqc_md5_raw(raw))),
                 steps_done = c("infile", "baseline", "peak_detection", "integration", "symmetry", "metrics"))
  list(header = header, content = content)
}

#The root of the app as far as WP4 goes: link + chip, Save dialog, import of older analyses.
rec_app <- function(e, sync, cur, io_fun = NULL) {
  function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr, sync = sync)
    e$db_link_server(input, output, session, sync, db_test_tr, snapshot_fun = function() cur$snap)
    e$db_save_server("db_save", sync, list(), input, session, i18n = db_test_tr, snapshot_fun = function() cur$snap,
                     io_fun = io_fun)
    e$db_legacy_import_server(input, output, session, db_test_tr, io_fun = io_fun)
  }
}

#A registry (helper-db.R: lines C18 / HILIC, products P-150 / P-250 / H-100, lots L-A (with L-A1) / L-B, columns
#C18-0001..5 and HIL-0001..3, instruments HPLC-1 (match text 'HPLC') / HPLC-2, test mixes) in a database that the
#app finds through LCQC_DB_PATH. Returns list(db, ids).
rec_db <- function(env = parent.frame()) {
  db <- local_test_db(env = env)
  ids <- db_registry_fixture(db)
  withr::local_envvar(LCQC_DB_PATH = db$path, .local_envir = env)
  list(db = db, ids = ids)
}

#A new chromatogram file in tab 1 (what tab 1 publishes).
rec_load <- function(session, sync, file_name, sample_id = NA, sample_name = NA, instrument = NA, id = NULL) {
  sync$infile$metadata <- list(file_name = file_name, sample_name = sample_name, sample_id = sample_id,
                               acquired_raw = NA, acquired_source = "csv", instrument_name = instrument)
  sync$infile$file_id <- id %||% paste(file_name, paste(sample(letters, 8), collapse = ""))
  session$flushReact()
}

#Opens the Save dialog with the header button and saves it with 'inputs' (dialog input ids without the prefix).
rec_save <- function(session, ..., click = TRUE) {
  n <- (session$userData$rec_clicks %||% 0L) + 1L
  session$userData$rec_clicks <- n
  session$setInputs(db_save_button = n)
  args <- list(...)
  if (length(args)) do.call(session$setInputs, stats::setNames(args, paste0("db_save-", names(args))))
  if (click) session$setInputs(`db_save-save` = n)
  invisible(session$userData$lcqc_db_last_saved)
}

rec_analysis <- function(db, id) lcqc::lcqc_db_get(db, "analysis", id = id)

# ---- the 4.1 scenarios of WP4 ----------------------------------------------------------------------------------------

test_that("4.1 'A column is tested': file named with the serial -> linked, fields filled, Apply method, Save -> passed (3 clicks)", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  e$fields[["rep-tpars_oper"]] <- ""
  e$lcqc_prefs_set("display_name", "A. Analyst")
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  applied <- NULL
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_start(session)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    ud$lcqc_db_actions$apply_method <- function(version_id, ...) applied <<- version_id
    #the file: the serial is found in its name, the column linked and the registry values written
    rec_load(session, sync, "C18-0001_run1.csv", instrument = "Shimadzu HPLC system 3")
    lk <- ud$lcqc_db_link
    expect_identical(isolate(lk$serial), "C18-0001")
    expect_identical(e$fields[["rep-tpars_sn"]], "C18-0001")
    expect_identical(e$fields[["rep-tpars_pn"]], "P-150")
    expect_identical(e$fields[["rep-tpars_bn"]], "L-A")
    expect_match(e$fields[["rep-tpars_desc"]], "C18 150 x 4.6 mm (150 x 4.6 mm, 5 \u00b5m)", fixed = TRUE)
    expect_identical(e$fields[["rep-tpars_oper"]], "A. Analyst")
    expect_identical(e$fields[["performance-tplate_len"]], 150)
    expect_identical(e$fields[["performance-addmets_id"]], 4.6)
    expect_identical(e$fields[["performance-tplate_dp"]], 5)
    #the chip names the column; the instrument comes from the file's metadata
    html <- as.character(output$db_chip$html)
    expect_match(html, "C18-0001 \u00b7 P-150 \u00b7 lot L-A", fixed = TRUE)
    expect_identical(isolate(lk$instrument$source), "metadata")
    #Apply method: offered when the settings differ from the approved version
    cur$snap$content$settings$integ <- list(method = list(selected = "something else"))
    e$db_link_check_live(session)
    expect_false(isolate(lk$method_match))
    session$flushReact()
    expect_match(as.character(output$db_chip$html), "Apply", fixed = TRUE)
    session$setInputs(db_chip_act = list(action = "apply_method", arg = as.character(isolate(lk$method$version_id))))
    expect_identical(as.numeric(applied), as.numeric(x$ids$version))
    cur$snap <- rec_snapshot()
    e$db_link_check_live(session)
    expect_true(isolate(lk$method_match))
    #Save to database: button -> verdict -> Save
    res <- rec_save(session, verdict = "pass")
    expect_false(is.null(res), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    a <- rec_analysis(x$db, res$analysis_id)
    expect_identical(a$verdict, "pass")
    expect_identical(as.numeric(a$column_id), as.numeric(x$ids$columns[["C18-0001"]]))
    expect_identical(a$instrument_source, "metadata")
    expect_identical(as.numeric(a$method_version_id), as.numeric(x$ids$version))
    expect_identical(as.integer(a$method_match), 1L)
    expect_identical(a$analyst, "A. Analyst")
    expect_identical(db_status(x$db, "C18-0001")$status, "passed")
    expect_match(res$message, sprintf("Saved as A-%06d. C18-0001: Column passed.", as.integer(res$analysis_id)), fixed = TRUE)
    #the archived file says what it is (header$registry, 2.6) and carries its results bundle
    f <- lcqc::lcqc_db_analysis_file(x$db, res$analysis_id)
    h <- lcqc::lcqc_analysis_file_read(f)
    expect_identical(h$header$registry$serial, "C18-0001")
    expect_identical(h$header$registry$analysis_uid, a$uid)
    expect_identical(h$header$registry$db_uid, x$db$uid)
    expect_true(is.list(h$content$results_bundle))
    expect_identical(isolate(lk$saved_sha), a$file_sha256)
  })
})

test_that("4.1 'Retest / re-processing': the relation is preselected (0 clicks)", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  raw1 <- as.raw(1:200)
  cur$snap <- rec_snapshot(raw = raw1)
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    rec_load(session, sync, "C18-0002.csv")
    first <- rec_save(session, verdict = "fail")
    expect_false(is.null(first))
    expect_identical(db_status(x$db, "C18-0002")$status, "failed")
    #the same injection processed again (another integration): a re-processing of the first, preselected
    cur$snap <- rec_snapshot(raw = raw1)
    cur$snap$content$settings$integ <- list(method = list(selected = "pd"))
    second <- rec_save(session, verdict = "pass")
    expect_false(is.null(second), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    a2 <- rec_analysis(x$db, second$analysis_id)
    expect_identical(as.numeric(a2$reprocess_of), as.numeric(first$analysis_id))
    expect_identical(db_status(x$db, "C18-0002")$status, "passed")
    #a new injection on the same column (next file): a retest of the deciding analysis, preselected
    rec_load(session, sync, "C18-0002_inj2.csv")
    cur$snap <- rec_snapshot(raw = as.raw(201:255))
    #(a retest says why, R28: the dialog asks for the reason code from LCQC 1.4.0 on)
    third <- rec_save(session, verdict = "pass", retest_reason = "instrument_fault")
    expect_identical(rec_analysis(x$db, third$analysis_id)$retest_reason, "instrument_fault")
    a3 <- rec_analysis(x$db, third$analysis_id)
    expect_identical(as.numeric(a3$retest_of), as.numeric(second$analysis_id))
    expect_true(is.na(a3$reprocess_of))
  })
})

test_that("4.1 'Complaint about serial X': trace report, open the original analysis, overlay with the lot", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  db <- x$db
  r1 <- db_rec(db, column = x$ids$columns[["C18-0001"]], verdict = "pass")
  r2 <- db_rec(db, column = x$ids$columns[["C18-0002"]], verdict = "pass")
  lcqc::lcqc_db_ship(db, c("C18-0001", "C18-0002"), "ORDER-4711")
  #1. the search box finds the column, the trace page reports it (with every order it was shipped against)
  shiny::testServer(e$db_trace_server, args = list(i18n = db_test_tr, sync = create_mock_sync(), config = list(),
                                                    main_input = shiny::reactiveValues(selected_language = "en"),
                                                    main_session = NULL, active = shiny::reactive(TRUE)), {
    e$db_app_init(session, i18n = db_test_tr)
    e$db_app_start(session)
    e$db_navigate("trace", kind = "serial", id = x$ids$columns[["C18-0001"]], label = "C18-0001", session = session)
    session$flushReact()
    t <- session$userData$lcqc_db_trace_run(list(serial = "C18-0001"), "C18-0001")
    expect_identical(t$direction, "backward")
    expect_identical(t$recall$order_ref, "ORDER-4711")
    expect_true(r1$analysis_id %in% t$analyses$analysis_id)
    session$flushReact()
    expect_match(as.character(output$header$html), "Backward trace", fixed = TRUE)
    #CSV export
    f <- tempfile(fileext = ".csv")
    lcqc::lcqc_trace_report(t, f, format = "csv")
    expect_true(file.exists(f))
  })
  #2. open the original analysis (verified local copy) and 3. overlay it with the lot
  shiny::testServer(e$db_analyses_server, args = list(i18n = db_test_tr, sync = create_mock_sync(), config = list(),
                                                       main_input = shiny::reactiveValues(main_tabs = "db"),
                                                       main_session = NULL, active = shiny::reactive(TRUE)), {
    e$db_app_init(session, i18n = db_test_tr, sync = create_mock_sync())
    e$db_app_start(session)
    opened <- NULL
    session$userData$lcqc_open_analysis <- function(path, name, origin = NULL) opened <<- list(path = path, name = name, origin = origin)
    session$userData$lcqc_db_actions$open(r1$analysis_id)
    expect_identical(opened$name, sprintf("A-%06d.lcqc", as.integer(r1$analysis_id)))
    expect_identical(lcqc:::lcqc_sha256(path = opened$path), rec_analysis(db, r1$analysis_id)$file_sha256)
    expect_identical(opened$origin$serial, "C18-0001")
    ok <- session$userData$lcqc_db_overlay_show(c(r1$analysis_id, r2$analysis_id))
    expect_true(ok)
    p <- session$userData$lcqc_db_overlay_figure()
    expect_s3_class(p, "plotly")
  })
})

# ---- the link belongs to one file (4.3, critique 1) -------------------------------------------------------------------

test_that("A then B: B's file replaces what A's link filled, a hand-typed A value is reported, the dialog flags the serial", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    #column A
    rec_load(session, sync, "C18-0001_A.csv")
    expect_identical(isolate(lk$serial), "C18-0001")
    expect_null(isolate(lk$notice))
    #the analyst corrects the batch number by hand (after A's link filled it)
    e$fields[["rep-tpars_bn"]] <- "L-A rework"
    a <- rec_save(session, verdict = "pass")
    expect_false(is.null(a))
    #column B (another product and lot), named with B's serial
    cur$snap <- rec_snapshot()
    rec_load(session, sync, "C18-0004_B.csv")
    expect_identical(isolate(lk$serial), "C18-0004")
    session$flushReact()
    html <- as.character(output$db_chip$html)
    expect_match(html, "C18-0004 \u00b7 P-250 \u00b7 lot L-A1", fixed = TRUE)
    #what A's link filled and nobody changed is replaced by B's values
    expect_identical(e$fields[["rep-tpars_sn"]], "C18-0004")
    expect_identical(e$fields[["rep-tpars_pn"]], "P-250")
    expect_match(e$fields[["rep-tpars_desc"]], "250 x 4.6 mm", fixed = TRUE)
    expect_identical(e$fields[["performance-tplate_len"]], 250)
    #the hand-typed value is kept and reported
    expect_identical(e$fields[["rep-tpars_bn"]], "L-A rework")
    expect_identical(isolate(lk$notice$kept), "rep-tpars_bn")
    expect_match(html, "Report fields kept from the previous file:", fixed = TRUE)
    expect_match(html, "Batch Number", fixed = TRUE)
    expect_match(html, "Use registry values", fixed = TRUE)
    session$setInputs(db_chip_act = list(action = "use_registry"))
    expect_identical(e$fields[["rep-tpars_bn"]], "L-A1")
    expect_null(isolate(lk$notice))
    #the report still says A's serial (typed into tab 9): the dialog refuses until it is answered
    e$fields[["rep-tpars_sn"]] <- "C18-0001"
    n0 <- nrow(lcqc::lcqc_db_analyses(x$db, current_only = FALSE))
    rec_save(session, verdict = "pass")
    session$flushReact()
    expect_match(as.character(output[["db_save-warnings"]]$html), "The report says C18-0001, the analysis is saved for C18-0004.", fixed = TRUE)
    expect_identical(nrow(lcqc::lcqc_db_analyses(x$db, current_only = FALSE)), n0)
    expect_match(as.character(output[["db_save-status"]]$html), "Answer the warning about the report", fixed = TRUE)
    session$setInputs(`db_save-use_serial` = 1)
    expect_identical(e$fields[["rep-tpars_sn"]], "C18-0004")
    session$setInputs(`db_save-save` = 100)
    b <- ud$lcqc_db_last_saved
    expect_identical(as.numeric(rec_analysis(x$db, b$analysis_id)$column_id), as.numeric(x$ids$columns[["C18-0004"]]))
    #a file with no serial: A's/B's linked fields are cleared, nothing stays linked
    rec_load(session, sync, "blank_injection.csv")
    expect_null(isolate(lk$column_id))
    expect_identical(e$fields[["rep-tpars_sn"]], "")
    expect_identical(e$fields[["rep-tpars_pn"]], "")
    session$flushReact()
    expect_match(as.character(output$db_chip$html), "No column", fixed = TRUE)
  })
})

test_that("a fresh session: tab-8 dimensions still at the app's defaults are filled by the link; a typed one is kept", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  #the values a new session starts with (config/default_settings.json), as the whole app has them
  defaults <- c(`performance-tplate_len` = 120, `performance-tplate_dp` = 5, `performance-addmets_len` = 120,
                `performance-addmets_id` = 8, `performance-addmets_dp` = 5)
  for (id in names(defaults)) e$fields[[id]] <- defaults[[id]]
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    lk <- session$userData$lcqc_db_link
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001_run1.csv")
    expect_identical(isolate(lk$serial), "C18-0001")
    expect_identical(e$fields[["performance-tplate_len"]], 150)
    expect_identical(e$fields[["performance-addmets_len"]], 150)
    expect_identical(e$fields[["performance-addmets_id"]], 4.6)
    expect_equal(e$fields[["performance-tplate_dp"]], 5)
    expect_null(isolate(lk$notice))
    #a file without a serial: the defaults come back
    rec_load(session, sync, "blank.csv")
    expect_identical(e$fields[["performance-tplate_len"]], 120)
    expect_identical(e$fields[["performance-addmets_id"]], 8)
    #a length typed by the user (not the default) is kept and offered as a registry value
    e$fields[["performance-tplate_len"]] <- 100
    rec_load(session, sync, "C18-0002_run1.csv")
    expect_identical(e$fields[["performance-tplate_len"]], 100)
    expect_identical(isolate(lk$notice$conflicts)[["performance-tplate_len"]], 150)
    expect_identical(e$fields[["performance-addmets_len"]], 150)
  })
})

test_that("Enter in the tab-9 serial field links; Test this column arms exactly the next file; the chip's x unlinks", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    rec_load(session, sync, "run_without_serial.csv")
    expect_null(isolate(lk$column_id))
    session$setInputs(db_serial_enter = list(value = "C18-0003", n = 1))
    expect_identical(isolate(lk$serial), "C18-0003")
    expect_identical(isolate(lk$how), "entered")
    session$setInputs(db_chip_act = list(action = "unlink"))
    expect_null(isolate(lk$column_id))
    expect_identical(e$fields[["rep-tpars_sn"]], "")
    #an unknown serial: a message, no link
    session$setInputs(db_serial_enter = list(value = "C18-9999", n = 2))
    expect_null(isolate(lk$column_id))
    expect_match(alerts()[[length(alerts())]]$text, "C18-9999", fixed = TRUE)
    #Test this column (column card): the next file is linked to it whatever its name, the one after is not
    expect_identical(ud$lcqc_db_actions$link(x$ids$columns[["HIL-0002"]], armed = TRUE), "armed")
    rec_load(session, sync, "C18-0001_named_otherwise.csv")
    expect_identical(isolate(lk$serial), "HIL-0002")
    expect_identical(isolate(lk$how), "armed")
    rec_load(session, sync, "C18-0001_next.csv")
    expect_identical(isolate(lk$serial), "C18-0001")
    #a serial found by a line pattern but not registered: the chip offers to register it
    rec_load(session, sync, "C18-0777.csv")
    expect_null(isolate(lk$column_id))
    session$flushReact()
    expect_match(as.character(output$db_chip$html), "Register C18-0777", fixed = TRUE)
    session$setInputs(db_chip_act = list(action = "register", arg = "C18-0777"))
    session$setInputs(db_reg_serial = "C18-0777", db_reg_product = as.character(x$ids$products[["P150"]]), db_reg_lot = "L-A",
                      db_reg_packed = Sys.Date(), db_reg_go = 1)
    expect_identical(isolate(lk$serial), "C18-0777")
    #several columns at one level: the chip asks to choose
    rec_load(session, sync, "C18-0001 and C18-0002.csv")
    session$flushReact()
    expect_match(as.character(output$db_chip$html), "Several columns match:", fixed = TRUE)
    session$setInputs(db_chip_act = list(action = "pick", arg = as.character(x$ids$columns[["C18-0002"]])))
    expect_identical(isolate(lk$serial), "C18-0002")
  })
})

test_that("Apply method never writes the per-run fields; a method loaded by hand while linked gets the registry values back", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  e$upd <- list()
  rec <- function(session, inputId, label = NULL, value = NULL, selected = NULL, ...) {
    e$upd[inputId] <- list(if (is.null(selected)) value else selected)
    invisible()
  }
  for (fn in c("updateCheckboxInput", "updateTextInput", "updateTextAreaInput", "updateSelectInput", "updateNumericInput",
               "updateSliderInput", "updateRadioButtons", "updateCheckboxGroupInput", "updateRadioGroupButtons",
               "updatePickerInput", "updateMaterialSwitch", "updateSwitchInput", "updatePrettyCheckbox", "updatePrettySwitch"))
    assign(fn, rec, envir = e)
  e$shinyalert <- function(...) invisible()
  shiny::testServer(rec_app(e, sync, cur), {
    ud <- session$userData
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001.csv")
    e$writes <- list()
    #the approved version holds the settings of another session (fake_settings() has a serial etc.)
    expect_true(isTRUE(ud$lcqc_db_actions$apply_method(x$ids$version, notify = FALSE)))
    for (id in c("rep-tpars_sn", "rep-tpars_pn", "rep-tpars_bn", "rep-tpars_oper", "rep-tpars_desc"))
      expect_null(e$upd[[id]], info = id)
    #(the link's values are written again by the hook)
    expect_identical(e$fields[["rep-tpars_sn"]], "C18-0001")
    #a method file loaded by hand (Save/load, all fields): the registry values are written back, with a notice
    e$fields[["rep-tpars_sn"]] <- "C18-OLD"
    e$lcqc_apply_method(list(lcqc_version = "1.3.0", rpr = list(tpars_sn = "C18-OLD")), "old_method", session = session,
                        i18n = db_test_tr, sync = sync, skip_per_run = FALSE, notify = FALSE, origin = "file")
    expect_identical(e$fields[["rep-tpars_sn"]], "C18-0001")
  })
})

test_that("instrument: preselected from the file's metadata; this PC's last one is amber 'not confirmed'", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001.csv", instrument = "Nexera HPLC system")
    expect_identical(isolate(lk$instrument$source), "metadata")
    expect_identical(isolate(lk$instrument$id), as.numeric(x$ids$instruments[1]))
    session$setInputs(db_save_button = 1)
    session$flushReact()
    expect_match(as.character(output[["db_save-instrument_mark"]]$html), "Instrument from the file", fixed = TRUE)
    session$setInputs(`db_save-instrument` = as.character(x$ids$instruments[1]))
    rec_save(session, verdict = "pass")
    #the next file names no instrument: the last one chosen on this PC, marked as not confirmed
    e$lcqc_prefs_set("instrument_id", as.numeric(x$ids$instruments[2]))
    cur$snap <- rec_snapshot()
    rec_load(session, sync, "C18-0002.csv", instrument = "GC-17A")
    expect_identical(isolate(lk$instrument$source), "remembered")
    session$setInputs(db_save_button = 2)
    session$setInputs(`db_save-instrument` = as.character(x$ids$instruments[2]))
    session$flushReact()
    expect_match(as.character(output[["db_save-instrument_mark"]]$html), "Instrument not confirmed", fixed = TRUE)
    expect_match(as.character(output[["db_save-warnings"]]$html), "not confirmed", fixed = TRUE)
    session$setInputs(`db_save-save` = 2)
    a <- rec_analysis(x$db, ud$lcqc_db_last_saved$analysis_id)
    expect_identical(a$instrument_source, "remembered")
  })
})

# ---- history: filters, Open, modified, confirmation (4.6) ---------------------------------------------------------------

rec_hist_args <- function(sync = create_mock_sync()) {
  list(i18n = db_test_tr, sync = sync, config = list(), main_input = shiny::reactiveValues(main_tabs = "db"),
       main_session = NULL, active = shiny::reactive(TRUE))
}

test_that("history: filters give the rows; Open passes a verified copy and the origin with the filters; a tampered copy is refused", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  db <- x$db
  r1 <- db_rec(db, column = x$ids$columns[["C18-0001"]], verdict = "pass")
  r2 <- db_rec(db, column = x$ids$columns[["C18-0002"]], verdict = "fail")
  r3 <- db_rec(db, column = x$ids$columns[["HIL-0001"]])
  shiny::testServer(e$db_analyses_server, args = rec_hist_args(), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_init(session, i18n = db_test_tr, sync = create_mock_sync())
    e$db_app_start(session)
    session$setInputs(text = "", current_only = TRUE, unlinked = FALSE, dates = c(Sys.Date() - 30, Sys.Date()),
                      date_field = "saved")
    session$elapse(500)
    expect_setequal(ud$lcqc_db_history_rows()$analysis_id, c(r1$analysis_id, r2$analysis_id, r3$analysis_id))
    session$setInputs(verdict = "fail")
    session$elapse(500)
    expect_identical(ud$lcqc_db_history_rows()$analysis_id, r2$analysis_id)
    session$setInputs(verdict = character(0), text = "HIL")
    session$elapse(500)
    expect_identical(ud$lcqc_db_history_rows()$analysis_id, r3$analysis_id)
    #the key metrics are columns of the table (default N (USP) min, Tf max, Rs (USP) min)
    expect_true("N_USP [min]" %in% names(ud$lcqc_db_history_rows()))
    #Open (one row): the stub gets a verified local copy and the origin with the filters and the selection
    opened <- NULL
    ud$lcqc_open_analysis <- function(path, name, origin = NULL) opened <<- list(path = path, name = name, origin = origin)
    session$setInputs(table_rows_selected = 1)
    session$setInputs(open = 1)
    expect_false(is.null(opened))
    expect_identical(opened$origin$analysis_id, as.numeric(r3$analysis_id))
    expect_identical(opened$origin$history_filters$text, "HIL")
    expect_identical(unlist(opened$origin$history_filters$selected), as.numeric(r3$analysis_id))
    expect_identical(opened$origin$results_digest, lcqc::lcqc_db_analysis_digest(db, r3$analysis_id)$results_digest)
    #a tampered archive file: refused, nothing opened
    a <- rec_analysis(db, r3$analysis_id)
    p <- file.path(db$archive, lcqc::lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT rel_path FROM archive_file WHERE sha256 = ?", params = list(a$file_sha256)))$rel_path)
    Sys.chmod(p, "0666")
    writeBin(as.raw(1:100), p)
    opened <- NULL
    ud$lcqc_db_actions$open(r3$analysis_id)
    expect_null(opened)
    expect_match(alerts()[[length(alerts())]]$text, "changed or damaged", fixed = TRUE)
    #the filters come back after the reload (the origin's history_filters)
    session$setInputs(text = "something else")
    ud$lcqc_db_history_restore(list(text = "C18", selected = list(r1$analysis_id)))
    session$flushReact()
    expect_null(ud$lcqc_db_history_restore())
  })
})

test_that("after Open: the chip reads 'Modified from' once anything differs, and the PDF footer says so; Open names an unsaved session", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001.csv")
    #Open with data loaded and nothing saved: the confirmation says the session is not saved
    sync$infile$completed <- TRUE
    asked <- NULL
    ud$lcqc_db_confirm_hook <- function(text) { asked <<- text; FALSE }
    a <- rec_save(session, verdict = "pass")
    cur$snap$content$settings$integ <- list(method = list(selected = "changed after the save"))
    e$db_open_analysis(session, a$analysis_id)
    expect_match(asked, "is not saved to the database", fixed = TRUE)
    cur$snap <- rec_snapshot()
    cur$snap$content <- lcqc::lcqc_analysis_file_read(lcqc::lcqc_db_analysis_file(x$db, a$analysis_id))$content
    e$db_open_analysis(session, a$analysis_id)
    expect_match(asked, "replaces the analysis open now", fixed = TRUE)
    #the restored analysis (what Open hands over) links the column the database names
    dg <- lcqc::lcqc_db_analysis_digest(x$db, a$analysis_id)
    lk$origin_pending <- list(analysis_id = a$analysis_id, a_number = a$a_number, settings_sha256 = dg$settings_sha256,
                              results_digest = dg$results_digest, serial = "C18-0001", file_serial = "C18-0001")
    rec_load(session, sync, "A-restored.csv")
    expect_identical(isolate(lk$serial), "C18-0001")
    expect_identical(isolate(lk$how), "origin")
    e$db_link_check_live(session)
    expect_false(isolate(lk$modified))
    expect_identical(ud$lcqc_db_footer_note(), a$a_number)
    session$flushReact()
    expect_match(as.character(output$db_chip$html), a$a_number, fixed = TRUE)
    #a setting changes: Modified from A-... (chip amber, footer note)
    cur$snap$content$settings$integ <- list(method = list(selected = "another integration"))
    e$db_link_check_live(session)
    expect_true(isolate(lk$modified))
    session$flushReact()
    expect_match(as.character(output$db_chip$html), sprintf("Modified from %s (not saved)", a$a_number), fixed = TRUE)
    expect_identical(ud$lcqc_db_footer_note(), sprintf("Modified from %s (not saved to the database)", a$a_number))
    #saving it again: a re-processing of the analysis it was opened from
    s2 <- rec_save(session, verdict = "pass")
    expect_identical(as.numeric(rec_analysis(x$db, s2$analysis_id)$reprocess_of), as.numeric(a$analysis_id))
    #the archived file opened from elsewhere (Save/load) after a re-link in the database: a warning (2.6)
    alerts <- db_test_alerts(session)
    lcqc::lcqc_db_link(x$db, a$analysis_id, "C18-0002", reason = "wrong column", row_version = rec_analysis(x$db, a$analysis_id)$row_version)
    reg <- lcqc::lcqc_analysis_file_read(lcqc::lcqc_db_analysis_file(x$db, a$analysis_id))$header$registry
    expect_true(ud$lcqc_db_registry_check(reg))
    expect_match(alerts()[[1]]$text, sprintf("saved for C18-0001; the database now links its analysis %s to C18-0002", a$a_number), fixed = TRUE)
  })
})

test_that("Open keeps its origin through the pending token of the page reload, and hands it to the link", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  sync <- create_mock_sync()
  f <- fake_lcqc()
  origin <- list(analysis_id = 7, a_number = "A-000007", history_filters = list(text = "C18", selected = list(7)))
  shiny::testServer(function(input, output, session) {
    e$db_link_init(session)
    session$userData$open <- e$lcqc_analysis_server(input, session, sync, db_test_tr)
  }, {
    ud <- session$userData
    #data loaded: the page is reloaded, the file and its origin wait under a token
    sync$infile$completed <- TRUE
    before <- ls(e$.lcqc_pending_analyses)
    ud$open(f, "A-000007.lcqc", origin = origin)
    token <- setdiff(ls(e$.lcqc_pending_analyses), before)
    expect_length(token, 1)
    p <- get(token, envir = e$.lcqc_pending_analyses)
    expect_identical(p$origin, origin)
    rm(list = token, envir = e$.lcqc_pending_analyses)
    unlink(p$path)
    #no data loaded: restored at once; the origin goes to the link and the history page gets its filters back
    sync$infile$completed <- FALSE
    ud$open(f, "A-000007.lcqc", origin = origin)
    expect_identical(isolate(ud$lcqc_db_link$origin_pending), origin)
    expect_identical(isolate(ud$lcqc_db_history_restore())$text, "C18")
  })
})

# ---- saving when the database cannot be reached: the outbox (3.6, 4.4) --------------------------------------------------

test_that("an archive copy that hangs ends in the outbox within its time limit, and the app stays responsive", {
  skip_on_cran()
  skip_if_no_db()
  skip_if_not_installed("callr")
  full <- isTRUE(as.logical(Sys.getenv("LCQC_FULL_TESTS", "false")))
  #(default run: a 10 s copy against a 1.5 s limit; LCQC_FULL_TESTS=true: a 30 s copy against the real limit)
  sleep_s <- if (full) 30 else 10
  if (!full) withr::local_options(lcqc.db_save_io_s = 1.5)
  e <- rec_env()
  data <- db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  slow_io <- function(fun, args = list(), ...) {
    e$db_io_job(function(s) { Sys.sleep(s); stop("the copy should have been stopped") }, args = list(s = sleep_s), ...)
  }
  shiny::testServer(rec_app(e, sync, cur, io_fun = slow_io), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    lk <- ud$lcqc_db_link
    on.exit(e$db_io_stop(session), add = TRUE)
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001.csv")
    withr::local_options(lcqc.db_io_sync = FALSE, lcqc.db_io_dev = FALSE, lcqc.db_io_poll_ms = 50)
    e$db_io_start(session)
    t0 <- Sys.time()
    rec_save(session, verdict = "pass")
    #while the copy runs, the app answers other inputs
    lk$notice <- list(kept = "rep-tpars_bn", conflicts = list())
    answered <- FALSE
    limit <- if (full) 20 + 5 else 1.5
    while (!length(e$db_outbox_list()$id) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < limit + 25) {
      later::run_now(0.05)
      if (!answered && as.numeric(difftime(Sys.time(), t0, units = "secs")) > 0.3) {
        session$setInputs(db_chip_act = list(action = "keep_kept", n = 1))
        answered <- is.null(isolate(lk$notice)) && !length(e$db_outbox_list()$id)
      }
    }
    took <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    expect_true(answered)
    ob <- e$db_outbox_list()
    expect_identical(nrow(ob), 1L)
    expect_lt(took, sleep_s)
    expect_identical(ob$db_uid, x$db$uid)
    expect_identical(ob$serial, "C18-0001")
    expect_match(alerts()[[length(alerts())]]$text, "outbox", fixed = TRUE)
    expect_identical(nrow(lcqc::lcqc_db_analyses(x$db, current_only = FALSE)), 0L)
  })
})

test_that("unreachable database -> outbox; saved later through the prefilled dialog; an entry for another database is refused", {
  skip_if_no_db()
  e <- rec_env()
  data <- db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_start(session)
    rec_load(session, sync, "C18-0003.csv")
    #the share goes away
    e$db_handle_condition(structure(class = c("lcqc_db_unreachable", "lcqc_db_error", "error", "condition"),
                                    list(message = "offline", call = NULL)), session, alert = FALSE)
    expect_identical(ud$lcqc_db_state()$state, "unreachable")
    expect_true(e$db_save_available(session))
    session$setInputs(db_save_button = 1)
    session$setInputs(`db_save-verdict` = "pass", `db_save-comment` = "saved offline")
    session$setInputs(`db_save-to_outbox` = 1)
    ob <- e$db_outbox_list()
    expect_identical(nrow(ob), 1L)
    g <- e$db_outbox_get(ob$id)
    expect_identical(g$form$serial, "C18-0003")
    expect_identical(g$form$verdict, "pass")
    expect_identical(lcqc::lcqc_analysis_file_read(g$lcqc)$header$registry$serial, "C18-0003")
    #an entry kept for another database
    other <- e$db_outbox_put(g$lcqc, form = list(serial = "C18-0001"), db_uid = "0123456789abcdef0123456789abcdef", session = session)
    #the path is fixed: the database is back; Save now opens each entry in the prefilled dialog
    e$db_app_connect(session, x$db$path, alert = FALSE, remember = FALSE, src = "env")
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_identical(e$db_outbox_list(ud$lcqc_db())$id, ob$id)
    ud$lcqc_db_actions$save_outbox()
    session$setInputs(`db_save-save` = 1)
    a <- rec_analysis(x$db, ud$lcqc_db_last_saved$analysis_id)
    expect_identical(a$origin, "outbox")
    expect_identical(a$verdict, "pass")
    expect_identical(a$comment, "saved offline")
    expect_identical(db_status(x$db, "C18-0003")$status, "passed")
    expect_false(ob$id %in% e$db_outbox_list()$id)
    #the other database's entry: refused
    ud$lcqc_db_actions$save_outbox(other)
    expect_match(alerts()[[length(alerts())]]$text, "kept for another database", fixed = TRUE)
    expect_true(other %in% e$db_outbox_list()$id)
  })
})

test_that("no data folder: no outbox, the dialog offers to download the .lcqc", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    ud <- session$userData
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    rec_load(session, sync, "C18-0003.csv")
    e$db_handle_condition(structure(class = c("lcqc_db_unreachable", "error", "condition"), list(message = "offline", call = NULL)),
                          session, alert = FALSE)
    e$lcqc_data_dir <- function(create = FALSE) structure(NA_character_, source = "none")
    session$setInputs(db_save_button = 1)
    f <- output[["db_save-download_lcqc"]]
    expect_true(is.character(f) && nzchar(f))
  })
})

# ---- old analyses (2.7) ---------------------------------------------------------------------------------------------------

test_that("import wizard: an LCQC 1.1.x file imports as 'outdated'; known serials are linked, unknown ones not", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  d <- withr::local_tempdir()
  old <- fake_lcqc(version = "1.1.0", file = file.path(d, "C18-0005_old.lcqc"))
  new <- fake_lcqc(serial = "C18-0004", file = file.path(d, "sub_C18-0004.lcqc"))
  unk <- fake_lcqc(file = file.path(d, "unknown_column.lcqc"))
  cur <- new.env()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_start(session)
    ud$lcqc_db_actions$import_analyses()
    r <- ud$lcqc_db_import_review(d)
    expect_identical(nrow(r), 3L)
    expect_true(all(r$state == "new"))
    expect_identical(r$results_status[basename(r$file) == "C18-0005_old.lcqc"], "outdated")
    expect_identical(r$serial[basename(r$file) == "sub_C18-0004.lcqc"], "C18-0004")
    session$flushReact()
    expect_match(as.character(output$db_imp_summary$html), "3 files: 3 new", fixed = TRUE)
    ud$lcqc_db_import_run()
    out <- ud$lcqc_db_import_last
    expect_true(all(out$state == "imported"))
    a <- lcqc::lcqc_db_analyses(x$db, current_only = FALSE)
    expect_identical(nrow(a), 3L)
    expect_identical(a$results_status[a$serial %in% "C18-0005"], "outdated")
    expect_true(all(a$origin == "import"))
    expect_identical(sum(is.na(a$column_id)), 1L)
    #imported analyses never change the status of a column (C18-0005 had none: imported tests decide only alone)
    expect_match(alerts()[[length(alerts())]]$text, "3 analyses imported, 0 failed; 1 imported without a column", fixed = TRUE)
    #the same files again: duplicates
    r2 <- ud$lcqc_db_import_review(d)
    expect_true(all(r2$state == "duplicate"))
  })
})

# ---- overlay of many analyses (4.6, acceptance of WP4) ---------------------------------------------------------------------

test_that("overlay: traces from the PC's cache and the plotly figure are fast (30 analyses with LCQC_FULL_TESTS)", {
  skip_if_no_db()
  skip_if_not_installed("plotly")
  full <- isTRUE(as.logical(Sys.getenv("LCQC_FULL_TESTS", "false")))
  n <- if (full) 30L else 4L
  e <- rec_env()
  data <- db_test_local()
  x <- rec_db()
  ids <- vapply(seq_len(n), function(i) db_rec(x$db, column = x$ids$columns[[1 + (i %% 5)]])$analysis_id, numeric(1))
  cache <- file.path(data, "cache", "traces")
  cold <- lcqc::lcqc_db_traces(x$db, ids, cache_dir = cache)
  t0 <- Sys.time()
  trc <- lcqc::lcqc_db_traces(x$db, ids, cache_dir = cache)
  warm <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_identical(length(unique(trc$analysis_id)), n)
  labels <- stats::setNames(paste("A", ids), as.character(ids))
  t1 <- Sys.time()
  p <- e$db_overlay_figure(trc, labels, normalise = "max", offset = TRUE)
  built <- plotly::plotly_build(p)
  fig <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
  expect_identical(length(built$x$data), n)
  if (full) {
    expect_lt(warm, 0.3)
    expect_lt(fig, 1)
  } else {
    expect_lt(warm, 2)
    expect_lt(fig, 5)
  }
  #normalised to max = 1: every trace tops at 1 (+ its offset)
  expect_equal(max(built$x$data[[1]]$y), 1, tolerance = 1e-9)
})

# ---- the Trace page (4.8) ------------------------------------------------------------------------------------------------

test_that("4.1 'Recall of lot L' (and of a hardware lot, a test-mix lot, an instrument period): forward trace -> recall list, CSV/PDF", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  db <- x$db
  db_rec(db, column = x$ids$columns[["C18-0001"]], verdict = "pass")
  db_rec(db, column = x$ids$columns[["C18-0004"]], verdict = "pass", test_mix = x$ids$test_mixes[["ok"]],
         instrument = x$ids$instruments[1])
  lcqc::lcqc_db_ship(db, "C18-0001", "PO-1")
  lcqc::lcqc_db_ship(db, "C18-0004", "PO-2")
  shiny::testServer(e$db_trace_server, args = list(i18n = db_test_tr, sync = create_mock_sync(), config = list(),
                                                    main_input = shiny::reactiveValues(selected_language = "ru"),
                                                    main_session = NULL, active = shiny::reactive(TRUE)), {
    e$db_app_init(session, i18n = db_test_tr)
    e$db_app_start(session)
    session$setInputs(root_submit = "L-A")
    session$flushReact()
    html <- as.character(output$header$html)
    expect_match(html, "Forward trace", fixed = TRUE)
    expect_match(html, "5 columns, 2 shipments", fixed = TRUE)
    s <- as.character(output$sections$html)
    expect_match(s, "PO-1", fixed = TRUE)
    expect_match(s, "PO-2", fixed = TRUE)   #(L-A1 is a child lot of L-A)
    #'C18-000' matches several serials: candidates
    session$setInputs(root_submit = "C18-000")
    session$flushReact()
    expect_match(as.character(output$candidates$html), "C18-0003", fixed = TRUE)
    session$setInputs(cand = 1)
    session$flushReact()
    expect_match(as.character(output$header$html), "Backward trace", fixed = TRUE)
    #exports in the app's language; the PDF can be filed in the database
    session$setInputs(root_submit = "L-A")
    p <- output$pdf
    expect_true(file.exists(p))
    session$setInputs(file_pdf = 1)
    docs <- lcqc::lcqc_db_list(db, "document", include_inactive = TRUE)
    expect_true("trace_report" %in% docs$kind)
    #a hardware lot, a test-mix lot (scanned), an instrument with dates (picked)
    session$setInputs(root_submit = "HW-10")
    session$flushReact()
    expect_match(as.character(output$header$html), "2 columns", fixed = TRUE)
    session$setInputs(root_submit = "TM-0457")
    session$flushReact()
    expect_match(as.character(output$sections$html), "PO-2", fixed = TRUE)
    session$setInputs(pick_kind = "instrument", pick_value = as.character(x$ids$instruments[1]),
                      pick_dates = c(Sys.Date() - 1, Sys.Date()), go_pick = 1)
    session$flushReact()
    h <- as.character(output$header$html)
    expect_match(h, "Forward trace", fixed = TRUE)
    expect_match(h, "1 columns", fixed = TRUE)
  })
})

# ---- tab 1 publishes the file's identity and metadata (4.3) ------------------------------------------------------------------

test_that("tab 1 publishes sync$infile$file_id (name + MD5) and sync$infile$metadata after a file is read", {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT")) skip_if_not_installed(p)
  suppressPackageStartupMessages({ library(shiny); library(shinyhelper); library(plotly); library(DT) })
  dir <- shiny_app_dir
  skip_if(dir == "", "Shiny app directory not found")
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R",
              "utils/range_badges.R", "utils/help_buttons.R", "utils/empty_state.R", "utils/data_loading.R",
              "utils/lcqc_adapter.R", "server_modules/tab1_infile_read_server.R")) {
    code <- readLines(file.path(dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$showNotification <- function(...) invisible("id")
  src <- system.file("extdata", "exlc_shim2.txt", package = "lcqc")
  skip_if(!nzchar(src))
  up <- function(name) {
    d <- tempfile("upl"); dir.create(d)
    dp <- file.path(d, "0.txt"); file.copy(src, dp)
    data.frame(name = name, size = file.size(dp), type = "", datapath = dp, stringsAsFactors = FALSE)
  }
  sync <- shiny::reactiveValues(
    infile = shiny::reactiveValues(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
    baseline = shiny::reactiveValues(completed = FALSE), smoothing = shiny::reactiveValues(completed = FALSE),
    peak_detection = shiny::reactiveValues(completed = FALSE), status_bar = shiny::reactiveValues(file_name = "-"))
  config <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
  q(shiny::testServer(e$infile_read_server, args = list(sync = sync, config = config, i18n = list(t = function(x) x)), {
    session$setInputs(dataSource = "Shimadzu TXT", mode = "lc", ptable = TRUE, simtable = TRUE, pnames = TRUE, pcas = TRUE,
                      metadata = TRUE, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                      pda_wavelengths = "", ms_mz = "", shim_trange_lower = NA, shim_trange_upper = NA)
    expect_null(sync$infile$file_id)
    session$setInputs(file1 = up("C18-0001_test.txt"))
    session$flushReact()
    id1 <- sync$infile$file_id
    expect_identical(id1, paste("C18-0001_test.txt", unname(tools::md5sum(src))))
    md <- sync$infile$metadata
    expect_identical(md$file_name, "C18-0001_test.txt")
    expect_identical(md$acquired_source, "ascii")
    ref <- suppressWarnings(read_shim(src, metadata = TRUE, ptable = FALSE, simtable = FALSE, pnames = FALSE, pcas = FALSE, mode = "lc"))$metadata
    expect_identical(md$sample_name, ref[["Sample Name"]])
    expect_identical(md$sample_id, ref[["Sample ID"]])
    #the same file chosen again keeps its id; another name is another file
    session$setInputs(file1 = up("C18-0001_test.txt"))
    session$flushReact()
    expect_identical(sync$infile$file_id, id1)
    session$setInputs(file1 = up("C18-0002_test.txt"))
    session$flushReact()
    expect_false(identical(sync$infile$file_id, id1))
  }))
})

# ---- translations and help (6) --------------------------------------------------------------------------------------------

test_that("every text of the WP4 screens is translated (EN/RU/TR); zz_db_record*.json repeat no key of another file", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  i18n <- file.path(shiny_app_dir, "www", "i18n")
  read_tr <- function(f) jsonlite::read_json(f)$translation
  own <- list.files(i18n, "^zz_db_record.*[.]json$", full.names = TRUE)
  expect_length(own, 3)
  others <- setdiff(list.files(i18n, "[.]json$", full.names = TRUE), c(file.path(i18n, "translation.json"), own))
  mine <- unlist(lapply(own, function(f) lapply(read_tr(f), function(x) {
    expect_true(all(c("en", "ru", "tr") %in% names(x)) && nzchar(x$ru) && nzchar(x$tr), info = x$en)
    x$en
  })))
  expect_false(anyDuplicated(mine) > 0)
  other_keys <- unlist(lapply(others, function(f) vapply(read_tr(f), function(x) x$en, "")))
  expect_identical(intersect(mine, other_keys), character(0))
  #the keys the WP4 files use (literals given to tr(), trs() or i18n$t())
  files <- file.path(shiny_app_dir, c("utils/db_link.R", "server_modules/db_save_server.R", "ui_modules/db_save_modal_ui.R",
                                      "server_modules/db_analyses_server.R", "ui_modules/db_analyses_ui.R",
                                      "server_modules/db_trace_server.R", "ui_modules/db_trace_ui.R",
                                      "server_modules/db_legacy_import_server.R"))
  used <- unique(unlist(lapply(files, function(f) {
    txt <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    pat <- paste0("(", "\\b", "trs?|i18n", "\\$", "t)", "\\(", "\\s*", "\"((?:[^\"", "\\\\", "]|", "\\\\", ".)*)\"")
    r <- regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1]]
    stringi::stri_unescape_unicode(gsub("\\\\\"", "\"", sub("\"$", "", sub("^[^\"]*\"", "", r))))
  })))
  #(labels of the registry pages' codes and screens, translated in zz_db*.json by WP3)
  wp3 <- c("Product", "Lot number", "Packed on", "expired", "Instrument from the file",
           "Instrument not confirmed", "Method", "Instrument", "Test mix", "Analyst", "Results", "Verdict",
           "Reference analysis", "State", "Method version", "Download .lcqc", "Packing station", "Forward trace", "Attention",
           "Shipments", "Documents", "Products", "History", "Trace report", "File", "Invalidate")
  expect_identical(setdiff(used, c(mine, other_keys, wp3)), character(0))
  #help files in the three languages, registered in helpfiles.json
  hk <- vapply(read_tr(file.path(i18n, "helpfiles.json")), function(x) x$en, "")
  for (h in c("db_record_help", "db_history_help")) {
    expect_true(paste0(h, "_en") %in% hk, info = h)
    for (l in c("en", "ru", "tr")) expect_true(file.exists(file.path(shiny_app_dir, "help_mds", paste0(h, "_", l, ".md"))), info = paste(h, l))
  }
})

# ---- the whole app with a database (app.R's WP4 block) ---------------------------------------------------------------------

test_that("the whole app with a database: the chip links by serial, the Save dialog opens, the Analyses and Trace pages render", {
  skip_on_cran()
  skip_if_no_db()
  for (p in c("callr", "pkgload", "shiny", "shiny.i18n", "shinyjs", "shinyalert", "shinyWidgets", "rintrojs", "V8",
              "shinythemes", "plotly", "shinyFiles", "fs", "shinyhelper", "waiter", "DT")) skip_if_not_installed(p)
  root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "inst", "shiny-app")), "not a source tree")
  data <- withr::local_tempdir(pattern = "lcqcdata")
  db <- local_test_db()
  db_registry_fixture(db)
  res <- callr::r(function(root, data, path) {
    Sys.setenv(LCQC_DATA_DIR = data, LCQC_DB_PATH = path)
    Sys.unsetenv(c("LCQC_INSTALL_DIR", "LCQC_DOCUMENTS_B64"))
    options(lcqc.db_io_sync = TRUE, lcqc.app_daily_backup = FALSE)
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
    out <- list()
    suppressWarnings(suppressMessages(utils::capture.output({
      app <- shiny::shinyAppDir(system.file("shiny-app", package = "lcqc"))
      shiny::testServer(app, {
        session$flushReact()
        out$state <<- session$userData$lcqc_db_state()$state
        out$chip0 <<- as.character(output$db_chip$html)
        session$setInputs(db_chip_act = list(action = "link_serial", arg = "C18-0002", n = 1))
        out$serial <<- isolate(session$userData$lcqc_db_link$serial)
        out$chip1 <<- as.character(output$db_chip$html)
        out$actions <<- vapply(session$userData$lcqc_db_actions, function(f) paste(deparse(body(f))[1:2], collapse = " "), "")
        session$setInputs(db_save_button = 1)
        out$facts <<- as.character(output[["db_save-column_facts"]]$html)
        session$setInputs(main_tabs = "db", `db-page` = "analyses")
        session$flushReact()
        out$hist <<- class(try(output[["db-analyses-summary"]], silent = TRUE))
        session$setInputs(`db-page` = "trace", `db-trace-root_submit` = "L-A")
        session$flushReact()
        out$trace_res <<- !is.null(session$userData$lcqc_db_trace_run)
        out$trace <<- as.character(output[["db-trace-header"]]$html)
      })
    })))
    out
  }, args = list(root = root, data = data, path = db$path))
  expect_identical(res$state, "ok")
  expect_match(res$chip0, "No column", fixed = TRUE)
  expect_identical(res$serial, "C18-0002")
  expect_match(res$chip1, "C18-0002", fixed = TRUE)
  #the actions of the pages are the real ones now (no stub left; the Phase 3 actions of the WP5 plan's C1 stay stubs
  #until their units replace them)
  p2 <- c("open", "overlay", "apply_method", "link", "save_outbox")
  expect_true(all(p2 %in% names(res$actions)))
  expect_false(any(grepl("later_note", res$actions[p2])))
  expect_match(res$facts, "P-150", fixed = TRUE)
  expect_false("try-error" %in% res$hist)
  expect_match(res$trace, "Forward trace", fixed = TRUE)
})

test_that("lcqc_db_trace(): a lot whose columns have no analyses yet traces (package fix for the Trace page)", {
  skip_if_no_db()
  db <- local_test_db()
  l <- lcqc_db_line_save(db, list(name = "C18", serial_pattern = "C18-####"))
  p <- lcqc_db_product_save(db, list(part_number = "P1", name = "C18 col", line = l))
  lot <- lcqc_db_lot_save(db, list(lot_number = "L-NEW", line = l))
  lcqc_db_columns_add(db, c("C18-0001", "C18-0002"), p, lot)
  t <- lcqc_db_trace(db, lot = "L-NEW")
  expect_identical(nrow(t$columns), 2L)
  expect_identical(nrow(t$analyses), 0L)
  f <- tempfile(fileext = ".csv")
  lcqc_trace_report(t, f, format = "csv")
  expect_true(file.exists(f))
})

test_that("an analysis opened while the database is still connecting is linked to its column once the database is open", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  r <- db_rec(x$db, column = x$ids$columns[["C18-0005"]], verdict = "pass")
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    db <- ud$lcqc_db()
    #(the reloaded page: the connection is still being made when the restored file arrives)
    ud$lcqc_db(NULL)
    e$db_state_set(session, "checking", path = db$path)
    lk$origin_pending <- list(analysis_id = r$analysis_id, a_number = sprintf("A-%06d", as.integer(r$analysis_id)))
    rec_load(session, sync, "restored.csv")
    expect_null(isolate(lk$column_id))
    expect_false(is.null(isolate(lk$origin)))
    ud$lcqc_db(db)
    e$db_state_set(session, "ok", path = db$path)
    session$flushReact()
    expect_identical(isolate(lk$serial), "C18-0005")
    expect_identical(isolate(lk$how), "origin")
  })
})

# ---- review fixes: states and the lab's day ------------------------------------------------------------------------------

test_that("a database that went back in time while the session is open: writes are refused (went_back), the Save goes to the outbox", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_start(session)
    db <- ud$lcqc_db()
    old <- tempfile(fileext = ".sqlite")
    file.copy(db$path, old)
    p150 <- x$ids$products[["P150"]]
    e$db_call(lcqc::lcqc_db_columns_add, "C18-0101", product = p150, lot = "L-A", write = TRUE, session = session)
    e$db_call(lcqc::lcqc_db_columns_add, "C18-0102", product = p150, lot = "L-A", write = TRUE, session = session)
    seen <- e$lcqc_prefs_seen(db$uid)
    #an older copy of the file is put back (same db_uid); the Database tab was never visited (no poll)
    file.copy(old, db$path, overwrite = TRUE)
    expect_lt(lcqc::lcqc_db_change_seq(db), seen)
    #a registry write: refused before anything is written
    r <- e$db_call(lcqc::lcqc_db_columns_add, "C18-0103", product = p150, lot = "L-A", write = TRUE, session = session)
    expect_null(r)
    expect_identical(ud$lcqc_db_state()$state, "went_back")
    expect_true(isTRUE(ud$lcqc_db()$readonly))
    expect_false("C18-0103" %in% lcqc::lcqc_db_list(db, "column")$serial)
    expect_match(alerts()[[length(alerts())]]$text, "older than what this computer saw", fixed = TRUE)
    #a Save from the header: not written, kept in the outbox for later
    rec_load(session, sync, "C18-0003.csv")
    rec_save(session, verdict = "pass")
    expect_null(ud$lcqc_db_last_saved)
    expect_identical(nrow(lcqc::lcqc_db_analyses(db)), 0L)
    expect_identical(nrow(e$db_outbox_list()), 1L)
    expect_identical(e$db_outbox_list()$db_uid, db$uid)
    #'Continue anyway' allows writes again
    e$db_app_continue_anyway(session)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_false(is.null(e$db_call(lcqc::lcqc_db_columns_add, "C18-0103", product = p150, lot = "L-A", write = TRUE,
                                   session = session)))
  })
})

test_that("outbox: an entry kept before any database was known is adopted at the first connect; one kept in the state 'different' is for the remembered database", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  dir <- dirname(x$db$path)
  away <- paste0(dir, "_away")
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    #the share is offline at this PC's very first start
    expect_true(file.rename(dir, away))
    e$db_app_start(session)
    expect_identical(ud$lcqc_db_state()$state, "unreachable")
    rec_load(session, sync, "C18-0003.csv")
    session$setInputs(db_save_button = 1)
    session$setInputs(`db_save-verdict` = "pass")
    session$setInputs(`db_save-to_outbox` = 1)
    ob <- e$db_outbox_list()
    expect_identical(nrow(ob), 1L)
    expect_true(e$.db_uid_blank(ob$db_uid))
    #the share is back: the entry belongs to this database now
    expect_true(file.rename(away, dir))
    e$db_app_connect(session, x$db$path, alert = FALSE, remember = FALSE, src = "env")
    right <- ud$lcqc_db()$uid
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_identical(e$db_outbox_list(ud$lcqc_db())$id, ob$id)
    e$db_outbox_remove(ob$id, session = session)
    #another database file at the path (an old copy or a wrongly mapped drive): state 'different'
    other_dir <- withr::local_tempdir()
    o <- lcqc::lcqc_db_create(file.path(other_dir, "lcqc.sqlite"), db_name = "other")
    keep <- paste0(x$db$path, ".keep")
    file.rename(x$db$path, keep)
    file.copy(o$path, x$db$path)
    e$db_app_connect(session, x$db$path, alert = FALSE, remember = FALSE, src = "env")
    expect_identical(ud$lcqc_db_state()$state, "different")
    session$setInputs(db_save_button = 2)
    session$setInputs(`db_save-to_outbox` = 2)
    ob <- e$db_outbox_list()
    expect_identical(ob$db_uid, right)
    #the right file is back: the entry is accepted
    unlink(x$db$path)
    file.rename(keep, x$db$path)
    e$db_app_connect(session, x$db$path, alert = FALSE, remember = FALSE, src = "env")
    expect_identical(ud$lcqc_db()$uid, right)
    expect_true(e$db_outbox_accepts(ob$db_uid, ud$lcqc_db()))
  })
})

test_that("A then B: the operator the link filled stays; A's tab-9 report is not offered for B", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  e$fields[["rep-tpars_oper"]] <- ""
  e$lcqc_prefs_set("display_name", "A. Analyst")
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001_A.csv")
    expect_identical(e$fields[["rep-tpars_oper"]], "A. Analyst")
    pdf <- tempfile("report_C18-0001_", fileext = ".pdf")
    writeBin(charToRaw("%PDF-1.4\n% report of column A\n%%EOF\n"), pdf)
    ud$lcqc_db_report_made(pdf)
    expect_false(is.null(isolate(lk$last_report_pdf)))
    a <- rec_save(session, verdict = "pass")
    expect_false(is.null(a))
    cur$snap <- rec_snapshot()
    rec_load(session, sync, "C18-0004_B.csv")
    expect_identical(isolate(lk$serial), "C18-0004")
    expect_identical(e$fields[["rep-tpars_oper"]], "A. Analyst")
    expect_null(isolate(lk$last_report_pdf))
    b <- rec_save(session, verdict = "pass")
    expect_false(is.null(b))
    docs <- lcqc::lcqc_db_list(x$db, "document", include_inactive = TRUE)
    expect_identical(sum(docs$kind == "test_report"), 1L)
    #a re-link while linked keeps it too
    session$setInputs(db_serial_enter = list(value = "C18-0002"))
    expect_identical(e$fields[["rep-tpars_oper"]], "A. Analyst")
  })
})

test_that("after Open, a change, then Save: the chip and the report footer name the new record", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shiny::testServer(rec_app(e, sync, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    lk <- ud$lcqc_db_link
    e$db_app_start(session)
    rec_load(session, sync, "C18-0001.csv")
    a <- rec_save(session, verdict = "pass")
    cur$snap$content <- lcqc::lcqc_analysis_file_read(lcqc::lcqc_db_analysis_file(x$db, a$analysis_id))$content
    dg <- lcqc::lcqc_db_analysis_digest(x$db, a$analysis_id)
    lk$origin_pending <- list(analysis_id = a$analysis_id, a_number = a$a_number, settings_sha256 = dg$settings_sha256,
                              results_digest = dg$results_digest, serial = "C18-0001", file_serial = "C18-0001")
    rec_load(session, sync, "A-restored.csv")
    cur$snap$content$settings$integ <- list(method = list(selected = "another integration"))
    e$db_link_check_live(session)
    expect_match(ud$lcqc_db_footer_note(), "not saved", fixed = TRUE)
    s2 <- rec_save(session, verdict = "pass")
    expect_false(identical(s2$a_number, a$a_number))
    e$db_link_check_live(session)
    session$flushReact()
    expect_false(isTRUE(isolate(lk$modified)))
    expect_identical(ud$lcqc_db_footer_note(), s2$a_number)
    chip <- as.character(output$db_chip$html)
    expect_false(grepl("not saved", chip, fixed = TRUE))
    expect_match(chip, s2$a_number, fixed = TRUE)
  })
})

test_that("the Save dialog shown again after an error keeps what the user entered", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  cur <- new.env()
  cur$snap <- rec_snapshot()
  sync <- create_mock_sync()
  shown <- list()
  e$showModal <- function(ui, ...) shown[[length(shown) + 1L]] <<- as.character(ui)
  fail_io <- function(fun, args = list(), timeout = 3, on_done = NULL, on_timeout = NULL, on_error = NULL, ...) {
    on_error(structure(class = c("lcqc_archive_mismatch", "lcqc_db_error", "lcqc_error", "error", "condition"),
                       list(message = "The copy in the archive differs.", call = NULL)))
  }
  shiny::testServer(rec_app(e, sync, cur, io_fun = fail_io), {
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    rec_load(session, sync, "C18-0003.csv")
    rec_save(session, verdict = "pass", comment = "my note", purpose = "system_check")
    html <- shown[[length(shown)]]
    expect_match(html, "Save to database", fixed = TRUE)
    expect_match(html, 'value="pass" checked', fixed = TRUE)
    expect_false(grepl('value="later" checked', html, fixed = TRUE))
    expect_match(html, "my note", fixed = TRUE)
    expect_match(html, '<option value="system_check" selected>', fixed = TRUE)
    expect_null(session$userData$lcqc_db_last_saved)
  })
})

test_that("test mixes: 'expired' uses the local date, as lcqc_db_record() checks it", {
  skip_if_no_db()
  db <- local_test_db()
  lcqc::lcqc_db_register_save(db, "test_mix", list(name = "Mix", lot_number = "T1", expires_on = format(Sys.Date())))
  lcqc::lcqc_db_register_save(db, "test_mix", list(name = "Mix", lot_number = "T0", expires_on = format(Sys.Date() - 1)))
  m <- lcqc::lcqc_db_list(db, "test_mix")
  expect_identical(as.logical(m$expired[m$lot_number == "T1"]), FALSE)
  expect_identical(as.logical(m$expired[m$lot_number == "T0"]), TRUE)
})

test_that("archive reads and writes of the pages run as I/O jobs (overlay, Download .lcqc, filing a trace report, snapshots)", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  db <- x$db
  r1 <- db_rec(db, column = x$ids$columns[["C18-0001"]], verdict = "pass")
  r2 <- db_rec(db, column = x$ids$columns[["C18-0002"]], verdict = "fail")
  jobs <- character(0)
  spy <- function(fun, args = list(), timeout = 3, on_done = NULL, on_timeout = NULL, on_error = NULL, session = NULL,
                  label = NULL) {
    jobs <<- c(jobs, label %||% "")
    e$db_io_job(fun, args, timeout = timeout, on_done = on_done, on_timeout = on_timeout, on_error = on_error,
                session = session, label = label)
  }
  #Analyses: overlay and Download .lcqc (a fresh header, 2.6)
  shiny::testServer(e$db_analyses_server, args = rec_hist_args(), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_init(session, i18n = db_test_tr, sync = create_mock_sync())
    e$db_app_start(session)
    ud$lcqc_db_io_fun <- spy
    expect_true(ud$lcqc_db_overlay_show(c(r1$analysis_id, r2$analysis_id)))
    expect_true("traces" %in% jobs)
    expect_s3_class(ud$lcqc_db_overlay_figure(), "plotly")
    #(re-linked after saving: the download names the column the database says now)
    lcqc::lcqc_db_link(db, r1$analysis_id, "C18-0003", reason = "wrong serial")
    got <- NULL
    jobs <<- character(0)
    e$db_lcqc_prepare(session, r1$analysis_id, function(p) got <<- p)
    expect_identical(jobs, "archive copy")
    reg <- lcqc::lcqc_analysis_file_read(got)$header$registry
    expect_identical(reg$serial, "C18-0003")
    expect_identical(reg$archived_sha256, rec_analysis(db, r1$analysis_id)$file_sha256)
  })
  #the column card's Download .lcqc: fetched in the I/O process, then served with the fresh header
  shiny::testServer(e$db_columns_server, args = rec_hist_args(), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_init(session, i18n = db_test_tr)
    e$db_app_start(session)
    ud$lcqc_db_io_fun <- spy
    jobs <<- character(0)
    session$setInputs(an_dl_id = r1$analysis_id)
    expect_identical(jobs, "archive copy")
    f <- output$an_download
    expect_true(file.exists(f))
    reg <- lcqc::lcqc_analysis_file_read(f)$header$registry
    expect_identical(reg$serial, "C18-0003")
    expect_false(is.null(reg$archived_sha256))
  })
  #Trace: the PDF is filed through an I/O job
  shiny::testServer(e$db_trace_server, args = list(i18n = db_test_tr, sync = create_mock_sync(), config = list(),
                                                    main_input = shiny::reactiveValues(selected_language = "en"),
                                                    main_session = NULL, active = shiny::reactive(TRUE)), {
    alerts <- db_test_alerts(session)
    e$db_app_init(session, i18n = db_test_tr)
    e$db_app_start(session)
    session$userData$lcqc_db_io_fun <- spy
    session$setInputs(root_submit = "L-A")
    jobs <<- character(0)
    session$setInputs(file_pdf = 1)
    expect_identical(jobs, "file trace report")
    expect_true("trace_report" %in% lcqc::lcqc_db_list(db, "document", include_inactive = TRUE)$kind)
  })
  #Settings: the snapshot folders are listed for Restore... only, in an I/O job
  shiny::testServer(e$db_settings_server, args = rec_hist_args(), {
    alerts <- db_test_alerts(session)
    e$db_app_init(session, i18n = db_test_tr)
    e$db_app_start(session)
    session$userData$lcqc_db_io_fun <- spy
    session$flushReact()
    jobs <<- character(0)
    testthat::local_mocked_bindings(.lcqc_db_snapshot_files = function(db, target = NULL) stop("listed in the app"),
                                    .package = "lcqc")
    expect_false(is.null(output$info))
    testthat::local_mocked_bindings(.lcqc_db_snapshot_files = function(db, target = NULL)
      data.frame(file = "lcqc-2026-12-01.sqlite", path = "x/lcqc-2026-12-01.sqlite", kind = "daily", size = 1,
                 modified = Sys.time()), .package = "lcqc")
    session$setInputs(restore = 1)
    expect_identical(jobs, "snapshots")
    expect_identical(session$userData$lcqc_db_modal, "restore")
  })
})

test_that("read-only database: the Analyses and Trace edit buttons are greyed out with the reason and refused at once", {
  skip_if_no_db()
  e <- rec_env()
  db_test_local()
  x <- rec_db()
  r1 <- db_rec(x$db, column = x$ids$columns[["C18-0001"]], verdict = "pass")
  shiny::testServer(e$db_analyses_server, args = rec_hist_args(), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_init(session, i18n = db_test_tr, sync = create_mock_sync())
    e$db_app_start(session)
    session$flushReact()
    expect_false(grepl("disabled", as.character(output$write_buttons$html), fixed = TRUE))
    e$.db_mark_readonly(session, "went_back")
    e$db_state_set(session, "went_back", reason = "went_back", keep = TRUE)
    session$flushReact()
    b <- as.character(output$write_buttons$html)
    expect_match(b, "Set verdict", fixed = TRUE)
    expect_identical(lengths(regmatches(b, gregexpr('disabled="disabled"', b, fixed = TRUE))), 5L)
    expect_match(as.character(output$ro_note$html), "Editing is off.", fixed = TRUE)
    n <- length(alerts())
    session$setInputs(verdict_set = 1)
    expect_identical(length(alerts()), n + 1L)
    expect_null(session$userData$lcqc_db_modal)
  })
  shiny::testServer(e$db_trace_server, args = list(i18n = db_test_tr, sync = create_mock_sync(), config = list(),
                                                    main_input = shiny::reactiveValues(selected_language = "en"),
                                                    main_session = NULL, active = shiny::reactive(TRUE)), {
    alerts <- db_test_alerts(session)
    e$db_app_init(session, i18n = db_test_tr)
    e$db_app_start(session)
    session$setInputs(root_submit = "L-A")
    session$flushReact()
    expect_false(grepl('disabled="disabled"', as.character(output$header$html), fixed = TRUE))
    e$.db_mark_readonly(session, "newer")
    e$db_state_set(session, "newer", reason = "newer", keep = TRUE)
    session$flushReact()
    expect_match(as.character(output$header$html), 'disabled="disabled"', fixed = TRUE)
  })
})

test_that("no_driver: no status-bar dot (the message is on the Database tab only)", {
  e <- db_app_test_env()
  data <- db_test_local()
  shiny::testServer(function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr)
    e$db_status_dot_server(input, output, session, db_test_tr)
  }, {
    e$db_state_set(session, "unreachable", path = "x")
    session$flushReact()
    expect_match(as.character(output$db_dot$html), "lcqc", ignore.case = TRUE)
    e$db_state_set(session, "no_driver", path = "x")
    session$flushReact()
    expect_length(as.character(output$db_dot$html), 0L)
  })
})
