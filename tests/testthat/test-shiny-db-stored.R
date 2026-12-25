#Batch-made analyses (format 2) in the app (WP5 unit U-F2; design/phase3_certificates_spec.md 3.4, 4.3 Open, 6.2
#Analyses): the stored-results page (open_stored), Open in workbench (open_in_workbench; utils/session_state.R) with
#the replay state of the chip (link$replay) and the batch row, and the settings-only load. shiny::testServer only; the
#real replay of the tabs runs through the app harness (helper-app-harness.R).

f2_q <- function(x) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- x)); o }))

#A format-2 file of a synthetic test mix: list(file, run). 'method' a method (list or lcqc_db_method_definition()),
#'settings' the settings given to the engine.
f2_file <- function(serial = "C-001", method = p3_batch_method(), settings = method$settings, steps = NULL, batch = NULL,
                    env = parent.frame()) {
  f <- fake_testmix(serial)
  run <- f2_q(lcqc_process(f, settings, method = method, steps = steps))
  out <- withr::local_tempfile(fileext = ".lcqc", .local_envir = env)
  lcqc_run_write(run, out, registry = list(serial = serial), batch = batch)
  list(file = out, run = run)
}

#The app's root-level pieces the module needs: the analysis server (Open, Open in workbench) and the shared module
f2_server <- function(e) {
  function(input, output, session) {
    sync <- create_mock_sync()
    e$db_app_init(session, i18n = db_test_tr, sync = sync)
    session$userData$lcqc_open_analysis <- e$lcqc_analysis_server(input, session, sync, db_test_tr)
    e$db_stored_server("stored", i18n = db_test_tr, sync = sync, config = list(), main_input = input, main_session = session)
  }
}

#Stand-ins of the tabs: the states the workbench sets, and Run all steps (its on_done kept)
f2_stand_ins <- function(e, session) {
  got <- new.env()
  e$lcqc_state_register("infile.files", get = function() NULL, set = function(st) got$files <- st, session = session)
  e$lcqc_state_register("peak_detect.blank", get = function() NULL, set = function(st) got$blank <- st, session = session)
  session$userData$lcqc_run_all_steps <- function(from = NULL, keep_edits = NULL, confirm = TRUE, on_done = NULL, steps = NULL) {
    got$run <- list(confirm = confirm, steps = steps)
    got$on_done <- on_done
    TRUE
  }
  got
}

#The analysis the app holds after the replay, as the Save writes it (here: the engine run's own content)
f2_snapshot <- function(run) {
  list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.4.0"),
       content = lcqc:::.lcqc_run_content(run))
}

f2_pong <- function(session, job) {
  for (k in 1:5) {
    if (is.null(job$stage)) break
    session$setInputs(lcqc_restore_pong = job$stage)
  }
}

f2_alert_texts <- function(alerts) vapply(alerts(), function(a) paste(a$title, a$text), "")

test_that("Open on a format-2 file shows the stored-results page (Save/load, the batch review): nothing restored, nothing computed", {
  skip_on_cran()
  e <- db_app_test_env()
  db_test_local()
  x <- f2_file("C-001", batch = list(uid = "b-uid-1", seq = 3L, group = NA_character_))
  run <- x$run
  shiny::testServer(f2_server(e), {
    ud <- session$userData
    alerts <- db_test_alerts(session)
    got <- f2_stand_ins(e, session)
    # Save/load "Open the complete analysis": routed to the page
    ud$lcqc_open_analysis(x$file, "C-001.lcqc")
    expect_identical(ud$lcqc_db_modal, "stored")
    expect_null(got$files)
    expect_null(ud$lcqc_restore_job$analysis)
    expect_null(ud$lcqc_restore_job$stage)
    st <- ud$lcqc_f2_stored
    d <- st$data
    expect_identical(d$serial, "C-001")
    expect_identical(d$digest, run$results_digest)
    expect_identical(d$verdict, run$auto_verdict)
    expect_identical(d$batch_uid, "b-uid-1")
    expect_identical(sort(d$flags), sort(unique(run$flags)))
    tb <- e$db_f2_tables(d)
    expect_identical(tb$ident[[1]], c("uracil", "toluene", "naphthalene", "biphenyl"))
    expect_identical(nrow(tb$specs), nrow(p3_batch_method()$specs))
    expect_true(all(attr(tb$specs, "pass") %in% c(0L, 1L, NA)))
    expect_true(nrow(tb$log) >= 3L)
    # the page itself and its chromatogram
    html <- as.character(e$db_f2_view_ui(d, function(x) x, "en", session$ns))
    expect_match(html, "Made by a batch", fixed = TRUE)
    expect_match(html, "naphthalene", fixed = TRUE)
    expect_false(is.null(output$`stored-plot`))
    # not from the batch review: no batch row, no Back
    expect_null(st$batch)
    # Close
    session$setInputs(`stored-close` = 1)
    expect_null(ud$lcqc_db_modal)

    # from the batch review (the wizard is open): Back to the batch shows the wizard again; the batch row is remembered
    shown <- NULL
    acts <- ud$lcqc_db_actions
    acts$job_show <- function(kind, ...) shown <<- kind
    ud$lcqc_db_actions <- acts
    ud$lcqc_db_modal <- "batch_wizard"
    ud$lcqc_db_actions$open_stored(file = x$file)
    expect_identical(ud$lcqc_db_modal, "stored")
    expect_identical(ud$lcqc_f2_stored$batch, list(workdir = dirname(x$file), seq = 3L, uid = "b-uid-1"))
    session$setInputs(`stored-back` = 1)
    expect_identical(shown, "batch_run")

    # an app file (format 1) given to open_stored is opened as usual (the restore starts)
    f1 <- withr::local_tempfile(fileext = ".lcqc")
    e$lcqc_analysis_write(list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.4.0"),
                               content = list(settings = list(), inputs = list(), state = list(), sync = list())), f1)
    ud$lcqc_db_actions$open_stored(file = f1)
    expect_identical(ud$lcqc_restore_job$stage, 1L)
    expect_null(ud$lcqc_restore_job$mode)
    expect_length(alerts(), 0L)
  })
})

test_that("Open in workbench: settings, raw file, per-run values and the file's method in stages, then Run all steps; same digest, a forced difference, a stopped run", {
  skip_on_cran()
  e <- db_app_test_env()
  db_test_local()
  x <- f2_file("C-002", batch = list(uid = "b-uid-2", seq = 1L, group = NA_character_))
  run <- x$run
  a <- lcqc_analysis_file_read(x$file)
  # the per-run values as inputs, the data source of the raw file, the method armed from the file
  pr <- e$db_f2_per_run_inputs(a)
  expect_identical(pr$text[["rep-tpars_sn"]], "C-002")
  expect_identical(e$db_f2_settings(a)$dimp$dataSource$selected, "CSV File")
  arm <- e$db_f2_armed(a, "file")
  expect_identical(arm$n_named, 4L)
  expect_identical(arm$uid, "MV-P3")
  expect_null(e$db_f2_armed(list(content = list(method = NULL)), "file"))
  pr2 <- e$db_f2_per_run_inputs(list(content = list(per_run = list(column = list(len_mm = 150, id_mm = "4.6 mm", dp_um = 5),
                                                                   conditions = list(flow = "1.0 mL/min", bp = 151)))))
  expect_identical(pr2$num[["performance-tplate_len"]], 150)
  expect_identical(pr2$num[["performance-addmets_id"]], 4.6)
  expect_identical(pr2$num[["performance-addmets_flow"]], 1)
  expect_identical(pr2$text[["rep-tpars_bp"]], "151")

  shiny::testServer(f2_server(e), {
    ud <- session$userData
    alerts <- db_test_alerts(session)
    got <- f2_stand_ins(e, session)
    link <- e$db_link_init(session)
    job <- ud$lcqc_restore_job
    replay <- function(snapshot, res = list(done_steps = "x")) {
      ud$lcqc_db_snapshot_fun <- function() snapshot
      ud$lcqc_db_actions$open_in_workbench(file = x$file, batch = list(workdir = "w", seq = 1L, uid = "b-uid-2"))
      expect_identical(job$mode, "workbench")
      expect_identical(job$stage, 1L)
      f2_pong(session, job)
      got$on_done(res)
    }
    replay(f2_snapshot(run))
    # stage 1 -> 2: the raw file to tab 1 (as a CSV file: the data source the file needs)
    expect_identical(got$files$csv$name, basename(run$file$name))
    expect_identical(got$files$csv$bytes, run$file$bytes)
    expect_null(got$blank)
    # stage 2 -> 3: the method armed from the file (no database)
    am <- shiny::isolate(link$armed)
    expect_identical(am$label, "method of the analysis file")
    expect_identical(am$n_named, 4L)
    # stage 3: Run all steps with the file's steps, no confirmation (no deconvolution)
    expect_identical(got$run$steps, c("baseline", "smooth", a$content$steps))
    expect_false(got$run$confirm)
    expect_null(job$stage)
    # the digest is the saved one: nothing on the chip for a file from outside the database, the batch row kept
    rp <- ud$lcqc_f2_replay
    expect_true(rp$same)
    expect_identical(rp$digest, run$results_digest)
    expect_null(shiny::isolate(link$replay))
    expect_identical(shiny::isolate(link$batch_row), list(workdir = "w", seq = 1L, uid = "b-uid-2"))
    expect_match(f2_alert_texts(alerts)[1], "this LCQC computes the saved results", fixed = TRUE)

    # a forced digest difference (the app computes other results): the amber chip
    other <- f2_q(lcqc_process(fake_testmix("C-002", shift = 0.01), p3_batch_method()$settings, method = p3_batch_method()))
    replay(f2_snapshot(other))
    expect_false(ud$lcqc_f2_replay$same)
    rp <- shiny::isolate(link$replay)
    expect_false(rp$same)
    expect_identical(rp$saved_with, a$header$lcqc_version)
    expect_match(f2_alert_texts(alerts)[2], "different results from the saved ones", fixed = TRUE)

    # Run all steps stopped: nothing compared
    replay(f2_snapshot(run), res = list(failed_step = "integ"))
    expect_true(is.na(ud$lcqc_f2_replay$same))
    expect_match(f2_alert_texts(alerts)[3], "did not complete", fixed = TRUE)

    # data loaded: the clean-session reload (the file waits under a token with its batch row)
    sy <- ud$lcqc_sync
    sy$infile$completed <- TRUE
    ud$lcqc_db_confirm_hook <- function(text) TRUE
    ud$lcqc_db_actions$open_in_workbench(file = x$file, batch = list(workdir = "w", seq = 1L, uid = "b-uid-2"))
    pend <- e$.lcqc_pending_analyses
    toks <- ls(pend)
    expect_length(toks, 1L)
    p <- get(toks, envir = pend)
    expect_identical(p$mode, "workbench")
    expect_identical(p$batch$uid, "b-uid-2")
    unlink(p$path)
    rm(list = toks, envir = pend)
  })
})

test_that("From the database: the stored page of A-number, Open in workbench links the origin and arms the version; the confirmation when data are loaded", {
  skip_on_cran()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  def <- lcqc_db_method_definition(db, fm$version)
  x <- f2_file("C18-0001", method = def, settings = def$settings)
  rec <- lcqc_db_record(db, x$file, column = "C18-0001", method_version = fm$version, uid = lcqc_db_new_uid(),
                        run_values = list(bp = 150))
  a_number <- sprintf("A-%06d", as.integer(rec$analysis_id))
  shiny::testServer(f2_server(e), {
    p3_open(e, session, db)
    ud <- session$userData
    alerts <- db_test_alerts(session)
    got <- f2_stand_ins(e, session)
    link <- e$db_link_init(session)
    job <- ud$lcqc_restore_job
    armed <- NULL
    acts <- ud$lcqc_db_actions
    acts$arm_version <- function(version_id, fill = TRUE, ...) { armed <<- version_id; TRUE }
    ud$lcqc_db_actions <- acts
    ud$lcqc_db_actions$open_stored(analysis_id = rec$analysis_id)
    expect_identical(ud$lcqc_db_modal, "stored")
    st <- ud$lcqc_f2_stored
    expect_identical(st$origin$a_number, a_number)
    expect_identical(st$analysis_id, as.numeric(rec$analysis_id))
    expect_identical(st$data$serial, "C18-0001")
    # Open in workbench from the page: the origin goes to the link before the file
    ud$lcqc_db_snapshot_fun <- function() f2_snapshot(x$run)
    session$setInputs(`stored-wb` = 1)
    expect_null(ud$lcqc_db_modal)
    expect_identical(shiny::isolate(link$origin_pending)$a_number, a_number)
    f2_pong(session, job)
    expect_identical(armed, as.numeric(fm$version))
    got$on_done(list(done_steps = "x"))
    rp <- shiny::isolate(link$replay)
    expect_identical(rp, list(a_number = a_number, same = TRUE, saved_with = x$run$lcqc_version))
    expect_null(shiny::isolate(link$batch_row))
    # the Analyses page's Open in workbench (analysis_id) with an analysis open: confirmed first
    ud$lcqc_sync$infile$completed <- TRUE
    asked <- NULL
    ud$lcqc_db_confirm_hook <- function(text) { asked <<- text; FALSE }
    ud$lcqc_db_actions$open_in_workbench(analysis_id = rec$analysis_id)
    expect_identical(asked, "Opening this analysis replaces the analysis open now.")
    expect_length(ls(e$.lcqc_pending_analyses), 0L)
    ud$lcqc_db_confirm_hook <- function(text) TRUE
    ud$lcqc_db_actions$open_in_workbench(analysis_id = rec$analysis_id)
    toks <- ls(e$.lcqc_pending_analyses)
    expect_length(toks, 1L)
    p <- get(toks, envir = e$.lcqc_pending_analyses)
    expect_identical(p$origin$a_number, a_number)
    unlink(p$path)
    rm(list = toks, envir = e$.lcqc_pending_analyses)
  })
})

test_that("the workbench replay of an lcqc_run_write() file in the real tabs gives the saved digest", {
  skip_on_cran()
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "htmltools")) skip_if_not_installed(p)
  f <- fake_testmix("C-003")
  s <- app_harness_settings(f)
  run <- f2_q(lcqc_process(f, s, steps = c("detect", "integ", "tplate")))
  out <- withr::local_tempfile(fileext = ".lcqc")
  lcqc_run_write(run, out, registry = list(serial = "C-003"), batch = list(uid = "b-3", seq = 2L, group = NA_character_))
  h <- f2_q(app_harness_run(workbench = out, workbench_batch = list(workdir = dirname(out), seq = 2L, uid = "b-3")))
  expect_identical(h$run_all$done_steps, c("baseline", "smooth", "detect", "integ", "tplate"))
  expect_identical(h$digest, run$results_digest)
  expect_null(h$f2_replay$error)
  expect_true(h$f2_replay$same)
  expect_identical(h$f2_replay$digest, run$results_digest)
  expect_match(paste(h$alerts, collapse = " "), "this LCQC computes the saved results", fixed = TRUE)
})

test_that("i18n: every text of the U-F2 files is a key; zz_p3_stored.json keys are in no other file and have RU and TR", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  files <- file.path(shiny_app_dir, c("utils/db_replay.R", "server_modules/db_stored_server.R", "utils/session_state.R"))
  code <- unlist(lapply(files, readLines, warn = FALSE, encoding = "UTF-8"))
  lit <- unique(unlist(regmatches(code, gregexpr("tr\\(\"[^\"]+\"\\)", code))))
  lit <- sub("^tr\\(\"(.*)\"\\)$", "\\1", lit)
  fs <- setdiff(list.files(file.path(shiny_app_dir, "www", "i18n"), "[.]json$", full.names = TRUE),
                file.path(shiny_app_dir, "www", "i18n", "translation.json"))
  tr <- unlist(lapply(fs, function(f) jsonlite::read_json(f)$translation), recursive = FALSE)
  en <- vapply(tr, function(x) as.character(x$en), "")
  expect_identical(setdiff(lit, en), character(0))
  mine <- jsonlite::read_json(file.path(shiny_app_dir, "www", "i18n", "zz_p3_stored.json"))$translation
  for (x in mine) {
    expect_true(nzchar(x$ru) && nzchar(x$tr), info = x$en)
    n <- function(s) lengths(regmatches(s, gregexpr("%[sd]", s)))
    expect_identical(n(x$ru), n(x$en), info = x$en); expect_identical(n(x$tr), n(x$en), info = x$en)
  }
  expect_identical(sum(en %in% vapply(mine, `[[`, "", "en")), length(mine))
})
