# The app's entry points of the example data (shiny::testServer only, no browser): the Database tab without a
# database offers the demo database (folder choice, built in the background, opened and remembered; a demo already
# there is opened or built again; another database is never replaced), the batch wizard's "Use the example files"
# (a writable copy of srm870-lot-A, then the whole wizard: 9 passes, 1 fail, certificates requested), and tab 1's
# example list. The demo database itself: test-examples.R.

test_that("Database tab without a database: Open the demo database... builds it in the background, opens and remembers it", {
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  docs <- withr::local_tempdir()
  withr::local_envvar(LCQC_DOCUMENTS_B64 = jsonlite::base64_enc(charToRaw(enc2utf8(docs))))
  # (the real build is tested in test-examples.R: here a quick stand-in with the same contract)
  calls <- list()
  testthat::local_mocked_bindings(lcqc_db_demo = function(path, overwrite = FALSE, history = TRUE, progress = NULL,
                                                          actor = lcqc_db_actor()) {
    calls[[length(calls) + 1L]] <<- list(path = path, overwrite = overwrite)
    if (!file.exists(path)) {
      lcqc_db_create(path, actor = actor)
      writeLines("demo", file.path(dirname(path), "LCQC-DEMO.txt"))
    }
    invisible(list(path = normalizePath(path, winslash = "/"), seconds = 0, counts = list()))
  }, .package = "lcqc")
  dir <- file.path(docs, "LCQC demo")
  shiny::testServer(e$db_server, args = db_server_args(), {
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    session$flushReact()
    html <- as.character(output$setup_card$html)
    for (txt in c("Try LCQC with the demo database", "Open the demo database...", "Create in Documents"))
      expect_match(html, txt, fixed = TRUE)
    expect_identical(normalizePath(e$db_demo_default_dir(), mustWork = FALSE), normalizePath(dir, mustWork = FALSE))
    session$setInputs(demo = 1)
    expect_identical(session$userData$lcqc_db_modal, "demo")
    session$setInputs(demo_path = dir)
    expect_null(output$demo_found)
    foot <- as.character(output$demo_footer$html)
    expect_match(foot, "Build and open", fixed = TRUE)
    expect_false(grepl("Open it", foot, fixed = TRUE))
    session$setInputs(demo_go = 1)
    expect_length(calls, 1L)
    expect_false(calls[[1]]$overwrite)
    expect_identical(normalizePath(calls[[1]]$path, mustWork = FALSE),
                     normalizePath(file.path(dir, "lcqc.sqlite"), mustWork = FALSE))
    db <- session$userData$lcqc_db()
    expect_s3_class(db, "lcqc_db")
    expect_identical(normalizePath(db$path), normalizePath(file.path(dir, "lcqc.sqlite")))
    expect_identical(session$userData$lcqc_db_state()$state, "ok",
                     info = paste(unlist(lapply(alerts(), `[[`, "text")), collapse = "; "))
    # remembered as the database of this computer
    expect_identical(normalizePath(unlist(e$lcqc_prefs_get("db_path")), mustWork = FALSE), normalizePath(db$path))
    # the demo is there now: open it, or build it again (replaced: overwrite = TRUE)
    session$setInputs(demo_path = paste0(dir, "/"))
    expect_match(as.character(output$demo_found$html), "A demo database is already in this folder", fixed = TRUE)
    foot <- as.character(output$demo_footer$html)
    expect_match(foot, "Open it", fixed = TRUE)
    expect_match(foot, "Build again", fixed = TRUE)
    session$setInputs(demo_go = 2)
    expect_length(calls, 2L)
    expect_true(calls[[2]]$overwrite)
    session$setInputs(demo_open = 1)
    expect_null(session$userData$lcqc_db_modal)
    expect_identical(normalizePath(session$userData$lcqc_db()$path), normalizePath(file.path(dir, "lcqc.sqlite")))
    # a folder with a database that is not a demo: refused, no Build button
    mine <- file.path(docs, "Mine")
    lcqc_db_create(file.path(mine, "lcqc.sqlite"), actor = test_db_actor())
    session$setInputs(demo_path = mine)
    expect_match(as.character(output$demo_found$html), "not a demo database", fixed = TRUE)
    foot <- as.character(output$demo_footer$html)
    expect_false(grepl("Build", foot, fixed = TRUE))
    session$setInputs(demo_go = 3)
    expect_length(calls, 2L)
    # a folder with other files (Documents itself): refused, never built there (a rebuild would only ever remove what
    # the demo made, but it is not offered either)
    writeLines("mine", file.path(docs, "notes.txt"))
    session$setInputs(demo_path = docs)
    expect_match(as.character(output$demo_found$html), "This folder is not empty", fixed = TRUE)
    expect_false(grepl("Build", as.character(output$demo_footer$html), fixed = TRUE))
    session$setInputs(demo_go = 4)
    expect_length(calls, 2L)
    expect_identical(e$db_demo_where(docs)$state, "not_empty")
    expect_identical(e$db_demo_where("")$state, "none")
    expect_identical(e$db_demo_where(file.path(mine, "lcqc.sqlite"))$state, "other")
    expect_length(alerts(), 0)
  })
})

test_that("'Work without a database' still offers the demo database", {
  e <- db_app_test_env()
  db_test_local()
  shiny::testServer(e$db_server, args = db_server_args(), {
    e$db_app_start(session)
    session$setInputs(no_db = 1)
    html <- as.character(output$setup_card$html)
    expect_match(html, "LCQC is working without a database.", fixed = TRUE)
    expect_match(html, "Open the demo database...", fixed = TRUE)
    session$setInputs(demo = 1)
    expect_identical(session$userData$lcqc_db_modal, "demo")
  })
})

test_that("batch wizard: 'Use the example files' copies srm870-lot-A; with the demo's lot DEMO-A: 9 pass, 1 fail, 9 requests", {
  skip_on_cran()
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  dd <- lcqc_db_demo(file.path(withr::local_tempdir(), "LCQC demo"), history = FALSE, actor = test_db_actor())
  db <- lcqc_db_open(dd$path, actor = test_db_actor())
  lot <- lcqc_db_get(db, "lot", key = "DEMO-A")
  v <- lcqc_db_method_for(db, "DEMO-C18-150")
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    ud$lcqc_db_actions$batch_wizard()
    w <- ud$lcqc_batw$w
    expect_identical(shiny::isolate(w$step), 1L)
    session$setInputs(`wiz-use_examples` = 1)
    copy <- file.path(e$db_batw_example_root(), "srm870-lot-A")
    expect_identical(normalizePath(dirname(copy)), normalizePath(file.path(data, "examples")))
    expect_identical(sort(list.files(copy)), sprintf("DC18-%04d.cdf", 101:110))
    expect_length(alerts(), 0)
    # (the browser takes the folder and the lot sent by updateTextInput / updateSelectInput)
    session$setInputs(`wiz-folder` = copy, `wiz-lot` = as.character(lot$lot_id))
    expect_identical(shiny::isolate(w$version), as.character(v$version_id))
    expect_match(as.character(output$`wiz-files_info`$html), "10 files", fixed = TRUE)
    session$setInputs(`wiz-version` = as.character(v$version_id), `wiz-next1` = 1)
    expect_identical(shiny::isolate(w$step), 2L)
    pl <- shiny::isolate(w$plan)
    expect_identical(pl$serial, sprintf("DC18-%04d", 101:110))
    expect_true(all(pl$mark == "ok"))
    session$setInputs(`wiz-next2` = 1)
    session$setInputs(`wiz-run_values` = "", `wiz-analyst` = "Demo analyst", `wiz-run` = 1)
    expect_identical(shiny::isolate(w$step), 5L)
    sm <- lcqc_batch_summary(shiny::isolate(w$batch))
    expect_identical(sum(sm$auto_verdict == "pass"), 9L)
    expect_identical(sm$serial[sm$auto_verdict == "fail"], "DC18-0107")
    session$setInputs(`wiz-langs` = "en", `wiz-save_req` = 1)
    r <- shiny::isolate(w$saved)
    expect_identical(r$status, "saved")
    expect_identical(c(r$n_pass, r$n_fail), c(9L, 1L))
    expect_identical(sum(!is.na(r$requests$number)), 9L)
    # a second click copies again over the same files (nothing else in the folder)
    session$setInputs(`wiz-use_examples` = 2)
    expect_length(list.files(copy), 10L)
  })
})

test_that("batch wizard: the example set srm870-replicates gives one column of lot DEMO-3 with a replicate group", {
  skip_on_cran()
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  dd <- lcqc_db_demo(file.path(withr::local_tempdir(), "LCQC demo"), history = FALSE, actor = test_db_actor())
  db <- lcqc_db_open(dd$path, actor = test_db_actor())
  lot <- lcqc_db_get(db, "lot", key = "DEMO-3")
  v <- lcqc_db_method_for(db, "DEMO-C18-150")
  # the choices: the two sets a batch can run, titled in the app's language
  ch <- e$db_batw_example_choices("en")
  expect_identical(unname(ch), c("srm870-lot-A", "srm870-replicates"))
  expect_identical(names(ch), lcqc_examples()$title[1:2])
  expect_identical(names(e$db_batw_example_choices("ru")), lcqc_examples("ru")$title[1:2])
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    ud$lcqc_db_actions$batch_wizard()
    w <- ud$lcqc_batw$w
    session$setInputs(`wiz-example_set` = "srm870-replicates", `wiz-use_examples` = 1)
    copy <- file.path(e$db_batw_example_root(), "srm870-replicates")
    expect_identical(length(list.files(copy, pattern = "[.]cdf$")), 5L)
    expect_length(alerts(), 0)
    session$setInputs(`wiz-folder` = copy, `wiz-lot` = as.character(lot$lot_id))
    expect_match(as.character(output$`wiz-files_info`$html), "5 files", fixed = TRUE)
    session$setInputs(`wiz-version` = as.character(v$version_id), `wiz-next1` = 1)
    expect_identical(shiny::isolate(w$step), 2L)
    pl <- shiny::isolate(w$plan)
    expect_identical(unique(pl$serial), "DC18-0025")
    expect_identical(nrow(pl), 5L)
    session$setInputs(`wiz-next2` = 1)
    session$setInputs(`wiz-run_values` = "", `wiz-analyst` = "Demo analyst", `wiz-run` = 1)
    expect_identical(shiny::isolate(w$step), 5L)
    sm <- lcqc_batch_summary(shiny::isolate(w$batch))
    expect_identical(sm$serial, "DC18-0025")
    expect_identical(as.integer(sm$injections), 5L)
    expect_false(is.na(sm$group))
    expect_identical(sm$auto_verdict, "pass")
  })
})

test_that("tab 1: the example list offers ANDI files of the example sets, and they are installed", {
  f <- file.path(shiny_app_dir, "server_modules", "tab1_infile_read_server.R")
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  ex <- regmatches(txt, regexpr("\"examples/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+[.]cdf\"", txt))
  ex <- gsub("\"", "", ex)
  expect_identical(length(ex), 3L)
  for (p in ex) expect_true(nzchar(system.file(p, package = "lcqc")), info = p)
  # the loader takes them from the package folder and keeps their extension (read as instrument files)
  expect_true(any(grepl("startsWith(selected_example, \"examples/\")", txt, fixed = TRUE)))
  expect_true(any(grepl("(txt|cdf)$", txt, fixed = TRUE)))
})

# --- tab 1: Load Example Data with an example-set file (the tab 1 module under testServer, as
# test-shiny-regressions.R runs it: the app's utilities in their own environment, browser updates echoed back) ---
ex1_env <- function() {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyhelper); library(plotly); library(DT) }))
  dir <- system.file("shiny-app", package = "lcqc")
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R",
              "utils/range_badges.R", "utils/help_buttons.R", "utils/empty_state.R", "utils/data_loading.R",
              "utils/lcqc_adapter.R", "server_modules/tab1_infile_read_server.R")) {
    p <- file.path(dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0)
  e$queue <- list()
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value)
    invisible()
  }
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
    ch <- unname(choices)
    val <- if (!is.null(selected) && (is.null(choices) || selected %in% ch)) selected else if (length(ch)) ch[1] else NULL
    if (!is.null(val)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = val)
    invisible()
  }
  e
}
ex1_echo <- function(e, session, input) {
  for (k in 1:20) {
    session$flushReact()
    if (!length(e$queue)) break
    its <- e$queue
    e$queue <- list()
    vals <- list()
    for (it in its) vals[[it$id]] <- it$value
    vals <- vals[vapply(names(vals), function(n) !identical(input[[n]], vals[[n]]), logical(1))]
    if (length(vals)) do.call(session$setInputs, vals)
  }
  session$flushReact()
}

test_that("tab 1: Load Example Data reads an example-set ANDI file as an instrument file (status bar marks it)", {
  e <- ex1_env()
  rv <- shiny::reactiveValues
  sync <- rv(infile = rv(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
             baseline = rv(completed = FALSE, corrected_data = NULL),
             smoothing = rv(completed = FALSE, smoothed_data = NULL, params = NULL),
             peak_detection = rv(completed = FALSE, outputs = NULL), integration = rv(completed = FALSE, outputs = NULL),
             deconvolution = rv(completed = FALSE, outputs = NULL), symmetry = rv(completed = FALSE, outputs = NULL),
             metrics = rv(completed = FALSE, tplate_outputs = NULL, addmets_outputs = NULL),
             status_bar = rv(file_name = "-"))
  config <- jsonlite::read_json(system.file("shiny-app", "config", "default_settings.json", package = "lcqc"))
  q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
  q(shiny::testServer(e$infile_read_server, args = list(sync = sync, config = config, i18n = list(t = function(x) x)), {
    session$setInputs(dataSource = "CSV File", mode = "lc", ptable = TRUE, simtable = TRUE, pnames = TRUE, pcas = TRUE,
                      metadata = TRUE, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                      pda_wavelengths = "", ms_mz = "", showAnnotations = TRUE, shim_trange_lower = NA,
                      shim_trange_upper = NA, csvHeader = TRUE, csvSep = ",", csvDecsep = ".", csv_trange_lower = NA,
                      csv_trange_upper = NA)
    ex1_echo(e, session, input)
    session$setInputs(example_select = "examples/srm870-lot-A/DC18-0107.cdf", load_example = 1)
    ex1_echo(e, session, input)
    expect_identical(input$dataSource, "Shimadzu TXT")
    expect_identical(sync$status_bar$file_name, "DC18-0107.cdf (example)")
    ch <- sync$infile$chromatogram
    expect_false(is.null(ch))
    expect_gt(nrow(ch), 3000L)
    # (the five SRM 870 peaks: amitriptyline, the largest retention, near 10.2 min)
    expect_equal(ch[[1]][which.max(ch[[2]] * (ch[[1]] > 9))], 1.42 * (1 + 6.12), tolerance = 0.03)
    expect_false(any(grepl("[error]", e$notes, fixed = TRUE)), info = paste(e$notes, collapse = "; "))
  }))
})
