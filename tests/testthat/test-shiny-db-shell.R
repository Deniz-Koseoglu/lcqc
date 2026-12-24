#The app's database shell (Phase 2, WP3 day one; design/phase2_database_spec.md 3.3-3.7, 4.2, 5.2): preferences,
#session state, db_call(), the background I/O jobs, the outbox, lcqc_apply_method() and the Database tab shell.
#testServer only (no browser). Registry pages: test-shiny-db-registry.R; link/save/history: test-shiny-db-record.R.

# ---- no database: the app as before ---------------------------------------------------------------------------

test_that("no database preferences: the Database tab shows only the setup card, nothing is loaded or written", {
  e <- db_app_test_env()
  data <- db_test_local()
  #the database packages are never asked for, and no background process is started
  testthat::local_mocked_bindings(.lcqc_db_pkgs_ok = function() stop("DBI/RSQLite must not be touched"), .package = "lcqc")
  shiny::testServer(e$db_server, args = db_server_args(), {
    alerts <- db_test_alerts(session)
    expect_identical(e$db_app_start(session), "none")
    session$flushReact()
    st <- session$userData$lcqc_db_state()
    expect_identical(st$state, "none")
    expect_identical(st$source, "none")
    expect_null(session$userData$lcqc_db())
    html <- as.character(output$setup_card$html)
    for (txt in c("Set up the database", "Create in Documents", "Open an existing database", "Work without a database"))
      expect_match(html, txt, fixed = TRUE)
    expect_null(output$banner)
    expect_false(e$db_save_available(session))
    expect_null(session$userData$lcqc_db_io)
    #the contract of the session is in place
    for (k in c("lcqc_db", "lcqc_db_state", "lcqc_db_rev", "lcqc_db_nav", "lcqc_db_outbox_rev"))
      expect_true(is.function(session$userData[[k]]), info = k)
    #(Phase 2 actions; the Phase 3 stubs are tested in test-shiny-p3-foundation.R)
    expect_true(all(c("open", "overlay", "apply_method", "link", "save_outbox") %in% names(session$userData$lcqc_db_actions)))
    expect_length(alerts(), 0)
  })
  expect_false(file.exists(file.path(data, "preferences.json")))
  expect_length(list.files(data, all.files = TRUE, no.. = TRUE), 0)
})

test_that("'Work without a database' is remembered; 'Set up a database' brings the setup card back", {
  e <- db_app_test_env()
  data <- db_test_local()
  shiny::testServer(e$db_server, args = db_server_args(), {
    e$db_app_start(session)
    session$setInputs(no_db = 1)
    expect_true(isTRUE(e$lcqc_prefs_get("no_database")))
    expect_identical(session$userData$lcqc_db_state()$source, "user_none")
    expect_match(as.character(output$setup_card$html), "LCQC is working without a database.", fixed = TRUE)
    session$setInputs(show_setup = 1)
    expect_match(as.character(output$setup_card$html), "Create in Documents", fixed = TRUE)
  })
  #the next start stays without a database, even when IT configured one
  withr::local_envvar(LCQC_DB_PATH = file.path(data, "x", "lcqc.sqlite"))
  expect_identical(attr(e$lcqc_db_path_resolve(), "source"), "user_none")
})

test_that("a configured database without DBI/RSQLite: the no_driver message on the Database tab only", {
  e <- db_app_test_env()
  data <- db_test_local()
  withr::local_envvar(LCQC_DB_PATH = file.path(data, "db", "lcqc.sqlite"))
  testthat::local_mocked_bindings(.lcqc_db_pkgs_ok = function() FALSE, .package = "lcqc")
  shiny::testServer(e$db_server, args = db_server_args(), {
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    expect_identical(session$userData$lcqc_db_state()$state, "no_driver")
    html <- as.character(output$setup_card$html)
    expect_match(html, 'install.packages(c("DBI", "RSQLite", "jsonlite"))', fixed = TRUE)
    expect_false(e$db_save_available(session))
    expect_length(alerts(), 0)   #(no pop-up at start)
  })
})

test_that("Analyses saved with an open Database tab carry none of its inputs", {
  e <- db_app_test_env()
  for (id in c("db-search", "db-page", "db-open_path", "db-columns-filter_lot", "db_chip_serial", "db_save_button"))
    expect_false(e$lcqc_input_saved(id, "x"), info = id)
  expect_true(e$lcqc_input_saved("rep-tpars_sn", "x"))
  expect_true(e$lcqc_input_saved("dbl-x", "x"))
})

# ---- preferences (3.7) -------------------------------------------------------------------------------------------

test_that("preferences: LCQC_DATA_DIR is used, the path precedence is user > LCQC_DB_PATH > site file, no folder = memory", {
  e <- db_app_test_env()
  data <- db_test_local()
  expect_identical(attr(e$lcqc_data_dir(), "source"), "env")
  expect_true(is.na(e$lcqc_db_path_resolve()))
  inst <- withr::local_tempdir()
  jsonlite::write_json(list(db_path = "//srv/QC/LCQC/lcqc.sqlite"), file.path(inst, "site-settings.json"), auto_unbox = TRUE)
  withr::local_envvar(LCQC_INSTALL_DIR = inst)
  expect_identical(as.vector(e$lcqc_db_path_resolve()), "//srv/QC/LCQC/lcqc.sqlite")
  expect_identical(attr(e$lcqc_db_path_resolve(), "source"), "site")
  withr::local_envvar(LCQC_DB_PATH = "D:/QC/lcqc.sqlite")
  expect_identical(attr(e$lcqc_db_path_resolve(), "source"), "env")
  expect_true(e$lcqc_prefs_set("db_path", "E:/mine/lcqc.sqlite"))
  expect_identical(as.vector(e$lcqc_db_path_resolve()), "E:/mine/lcqc.sqlite")
  expect_true(file.exists(file.path(data, "preferences.json")))
  #change_seq seen per database: the highest, unless set explicitly
  e$lcqc_prefs_seen_set("u1", 5)
  e$lcqc_prefs_seen_set("u1", 3)
  expect_identical(e$lcqc_prefs_seen("u1"), 5)
  e$lcqc_prefs_seen_set("u1", 3, max = FALSE)
  expect_identical(e$lcqc_prefs_seen("u1"), 3)
  expect_true(is.na(e$lcqc_prefs_seen("other")))
  #no usable folder (R from source, home not usable): kept in memory for the session
  withr::local_envvar(LCQC_DATA_DIR = NA)
  e$lcqc_home <- function(...) structure("C:/nowhere", home = FALSE)
  expect_true(is.na(e$lcqc_data_dir()))
  expect_false(e$lcqc_prefs_set("display_name", "A. Analyst"))
  expect_identical(e$lcqc_prefs_get("display_name"), "A. Analyst")
  expect_true(is.na(e$db_outbox_dir()))
  expect_true(is.na(e$lcqc_db_default_path()))
})

test_that("the default database folder comes from LCQC_DOCUMENTS_B64 (non-ASCII Documents path)", {
  e <- db_app_test_env()
  db_test_local()
  docs <- file.path(withr::local_tempdir(), "Belgeler \u00c7al\u0131\u015fma \u0414\u043e\u043a")
  dir.create(docs)
  b64 <- jsonlite::base64_enc(charToRaw(enc2utf8(docs)))
  withr::local_envvar(LCQC_DOCUMENTS_B64 = b64)
  expect_identical(normalizePath(e$lcqc_documents_dir(), mustWork = FALSE), normalizePath(docs, mustWork = FALSE))
  p <- e$lcqc_db_default_path()
  expect_identical(basename(p), "lcqc.sqlite")
  expect_identical(basename(dirname(p)), "LCQC Database")
  expect_identical(attr(p, "reason"), "documents")
})

# ---- the shell with a database -------------------------------------------------------------------------------------

test_that("setup card -> Create in Documents: the database is created, opened, remembered; writes bump lcqc_db_rev", {
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  docs <- withr::local_tempdir()
  withr::local_envvar(LCQC_DOCUMENTS_B64 = jsonlite::base64_enc(charToRaw(enc2utf8(docs))))
  shiny::testServer(e$db_server, args = db_server_args(), {
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    session$setInputs(create_docs = 1)
    ud <- session$userData
    st <- ud$lcqc_db_state()
    expect_identical(st$state, "ok", info = paste(unlist(lapply(alerts(), `[[`, "text")), collapse = "; "))
    db <- ud$lcqc_db()
    expect_s3_class(db, "lcqc_db")
    expect_false(db$readonly)
    expect_true(file.exists(file.path(docs, "LCQC Database", "lcqc.sqlite")))
    expect_true(isTRUE(st$lock_probe$ok))
    #remembered for the next start
    expect_identical(normalizePath(unlist(e$lcqc_prefs_get("db_path")), mustWork = FALSE), normalizePath(db$path, mustWork = FALSE))
    expect_identical(unlist(e$lcqc_prefs_get("db_uid_seen")), db$uid)
    expect_identical(attr(e$lcqc_db_path_resolve(), "source"), "user")
    session$flushReact()
    expect_null(output$setup_card)
    expect_true(e$db_save_available(session))
    #a write through db_call(): rev + change_seq seen
    rev0 <- ud$lcqc_db_rev()
    seq0 <- e$lcqc_prefs_seen(db$uid)
    got <- NULL
    id <- e$db_call(lcqc::lcqc_db_line_save, list(name = "C18 classic", serial_pattern = "C18-####"), write = TRUE,
                    success = function(v) got <<- v, session = session)
    expect_false(is.null(id))
    expect_identical(got, id)
    expect_identical(ud$lcqc_db_rev(), rev0 + 1L)
    expect_gt(e$lcqc_prefs_seen(db$uid), seq0)
    #search: one hit goes to its page; several are listed
    p <- lcqc::lcqc_db_product_save(db, list(part_number = "50015-150", name = "C18 150 x 4.6", line = id))
    l <- lcqc::lcqc_db_lot_save(db, list(lot_number = "L-001", line = id))
    lcqc::lcqc_db_columns_add(db, c("C18-0001", "C18-0002"), p, l)
    session$setInputs(search_submit = "C18-0002")
    nav <- ud$lcqc_db_nav()
    expect_identical(nav$page, "columns")
    expect_identical(nav$kind, "serial")
    session$setInputs(search_submit = "C18-000")
    expect_match(as.character(output$search_hits$html), "C18-0001", fixed = TRUE)
    session$setInputs(pick = 2)
    expect_identical(ud$lcqc_db_nav()$kind, "serial")
    session$setInputs(search_submit = "L-001")
    expect_identical(ud$lcqc_db_nav()$page, "lots")
    #a change made by another computer is seen by the poll
    rev1 <- ud$lcqc_db_rev()
    other <- lcqc::lcqc_db_open(db$path, actor = lcqc::lcqc_db_actor("OTHER\\pc2"))
    lcqc::lcqc_db_line_save(other, list(name = "C8"))
    e$db_poll_once(session)
    expect_identical(ud$lcqc_db_rev(), rev1 + 1L)
    e$db_poll_once(session)
    expect_identical(ud$lcqc_db_rev(), rev1 + 1L)   #(no change, no refresh)
  })
})

test_that("states: busy only warns; newer, moved and went_back make it read-only; unreachable closes it; Retry reopens", {
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  dbdir <- withr::local_tempdir()
  db0 <- lcqc::lcqc_db_create(file.path(dbdir, "lcqc.sqlite"), actor = test_db_actor())
  withr::local_envvar(LCQC_DB_PATH = db0$path)
  cnd <- function(class, ...) structure(class = c(class, "lcqc_db_error", "lcqc_error", "error", "condition"),
                                        list(message = "(any English text: never used for the translation)", call = NULL, ...))
  shiny::testServer(e$db_server, args = db_server_args(), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    e$db_app_start(session)
    expect_identical(ud$lcqc_db_state()$source, "env")
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_null(e$lcqc_prefs_get("db_path"))   #(an IT path is not copied into the preferences)
    #busy: the translated message, nothing else changes
    rev0 <- ud$lcqc_db_rev()
    expect_null(e$db_call(function(db) stop(cnd("lcqc_db_busy")), write = TRUE, session = session))
    a <- alerts()[[length(alerts())]]
    expect_identical(a$text, "The database is busy (another computer is saving). Nothing was saved. Try again.")
    expect_identical(a$type, "warning")
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_identical(ud$lcqc_db_rev(), rev0)
    #an error handled by the caller: no alert
    n <- length(alerts())
    e$db_call(function(db) stop(cnd("lcqc_db_conflict")), error = function(c) TRUE, session = session)
    expect_length(alerts(), n)
    #newer (the write identity check): read-only with its message; writes are refused before calling the package
    e$db_call(function(db) stop(cnd("lcqc_db_newer")), write = TRUE, session = session)
    expect_identical(ud$lcqc_db_state()$state, "newer")
    expect_true(ud$lcqc_db()$readonly)
    called <- FALSE
    e$db_call(function(db) called <<- TRUE, write = TRUE, session = session)
    expect_false(called)
    expect_identical(alerts()[[length(alerts())]]$text, "The database is open read-only: nothing can be saved or changed.")
    session$flushReact()
    expect_match(as.character(output$banner$html), "Database made by a newer LCQC", fixed = TRUE)
    #Retry (reconnect) -> writable again
    e$db_app_connect(session, db0$path, alert = FALSE, remember = FALSE, src = "env")
    expect_false(ud$lcqc_db()$readonly)
    #moved: the new place is offered
    e$db_call(function(db) stop(cnd("lcqc_db_moved", moved_to = "//srv/QC/new/lcqc.sqlite")), write = TRUE, session = session)
    expect_identical(ud$lcqc_db_state()$state, "moved")
    expect_match(alerts()[[length(alerts())]]$text, "//srv/QC/new/lcqc.sqlite", fixed = TRUE)
    session$flushReact()
    expect_match(as.character(output$banner$html), "Open the new database", fixed = TRUE)
    #unreachable: closed, the problem card with Retry
    e$db_call(function(db) stop(cnd("lcqc_db_unreachable")), session = session)
    expect_identical(ud$lcqc_db_state()$state, "unreachable")
    expect_null(ud$lcqc_db())
    session$flushReact()
    html <- as.character(output$setup_card$html)
    expect_match(html, "Database offline", fixed = TRUE)
    expect_match(html, "Retry", fixed = TRUE)
    expect_true(e$db_save_available(session))   #(the outbox keeps analyses for later)
    session$setInputs(retry = 1)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    #went_back: a lower change_seq than this PC has seen -> read-only; Continue anyway -> writable, logged
    db <- ud$lcqc_db()
    e$lcqc_prefs_seen_set(db$uid, lcqc::lcqc_db_change_seq(db) + 10)
    e$db_poll_once(session)
    expect_identical(ud$lcqc_db_state()$state, "went_back")
    expect_true(ud$lcqc_db()$readonly)
    session$flushReact()
    expect_match(as.character(output$banner$html), "Continue anyway", fixed = TRUE)
    e$db_app_continue_anyway(session)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_false(ud$lcqc_db()$readonly)
    ev <- lcqc::lcqc_db_read(ud$lcqc_db(), function(con) DBI::dbGetQuery(con, "SELECT action FROM event WHERE entity = 'database'"))
    expect_true("went_back" %in% ev$action)
    e$db_poll_once(session)
    expect_identical(ud$lcqc_db_state()$state, "ok")
  })
})

test_that("a missing database is never created silently; 'Create a new empty database here' creates it", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  path <- file.path(withr::local_tempdir(), "lcqc.sqlite")
  withr::local_envvar(LCQC_DB_PATH = path)
  shiny::testServer(e$db_server, args = db_server_args(), {
    e$db_app_start(session)
    expect_identical(session$userData$lcqc_db_state()$state, "missing")
    expect_false(file.exists(path))
    expect_match(as.character(output$setup_card$html), "Create a new empty database here", fixed = TRUE)
    session$setInputs(create_here = 1)
    expect_identical(session$userData$lcqc_db_state()$state, "ok")
    expect_true(file.exists(path))
  })
})

test_that("a database opened by another uid at the same path is 'different' until 'Use it'", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  dir <- withr::local_tempdir()
  db1 <- lcqc::lcqc_db_create(file.path(dir, "a", "lcqc.sqlite"), actor = test_db_actor())
  e$lcqc_prefs_set("db_path", db1$path)
  e$lcqc_prefs_set("db_uid_seen", "0123456789abcdef0123456789abcdef")
  shiny::testServer(e$db_server, args = db_server_args(), {
    e$db_app_start(session)
    ud <- session$userData
    expect_identical(ud$lcqc_db_state()$state, "different")
    expect_true(ud$lcqc_db()$readonly)
    session$flushReact()
    expect_match(as.character(output$banner$html), "Use it", fixed = TRUE)
    session$setInputs(use_it = 1)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    expect_identical(unlist(e$lcqc_prefs_get("db_uid_seen")), db1$uid)
  })
})

test_that("condition classes are translated by class; unknown codes are shown raw", {
  e <- db_app_test_env()
  tr <- function(x) paste0("<", x, ">")
  c1 <- structure(class = c("lcqc_db_duplicate", "error", "condition"),
                  list(message = "x", call = NULL, existing = data.frame(created_by = "QC\\ann", created_at = "2026-12-20")))
  m <- e$db_condition_text(c1, tr)
  expect_match(m$text, "<This record already exists.>", fixed = TRUE)
  expect_match(m$text, "<Created by:> QC\\ann (2026-12-20)", fixed = TRUE)
  m <- e$db_condition_text(simpleError("boom"), tr)
  expect_identical(m$text, "<The database operation failed:> boom")
  m <- e$db_condition_text(structure(class = c("lcqc_db_rule", "error", "condition"), list(message = "", call = NULL, code = "lot_closed")), tr)
  expect_match(m$text, "<Rule:> lot_closed", fixed = TRUE)
  expect_identical(e$db_state_text(list(state = "released"), tr)$title, "released")
  expect_identical(e$db_state_text(list(state = "ok", reason = "single_pc"), tr)$state, "single_pc")
  #every condition class and state text has its translation (zz_db*.json; Phase 3 classes: zz_p3*.json)
  keys <- unlist(lapply(list.files(file.path(shiny_app_dir, "www", "i18n"), "^zz_(db|p3).*[.]json$", full.names = TRUE),
                        function(f) vapply(jsonlite::read_json(f)$translation, function(x) x$en, "")))
  expect_true(all(e$.db_cnd_texts %in% keys), info = paste(setdiff(e$.db_cnd_texts, keys), collapse = " | "))
  for (s in names(e$.db_state_known)) {
    x <- e$db_state_text(list(state = s), function(k) k)
    expect_true(all(c(x$title, x$text) %in% keys), info = s)
  }
})

# ---- the Database tab's pages -----------------------------------------------------------------------------------------

test_that("the Database tab has its nine pages; a page module is used when its functions exist", {
  e <- db_app_test_env()
  db_test_local()
  html <- as.character(e$db_ui("db", db_test_tr))
  for (p in c("columns", "batches", "analyses", "approvals", "lots", "products", "registers", "trace", "settings"))
    expect_match(html, sprintf('data-value="%s"', p), fixed = TRUE)
  #a page whose functions do not exist shows a placeholder
  e$db_trace_ui <- NULL
  expect_match(as.character(e$db_ui("db", db_test_tr)), "This page is not available in this version yet.", fixed = TRUE)
  #a page added by its files
  e$db_trace_ui <- function(id, i18n) div(id = NS(id)("hello"), "trace page")
  seen <- new.env()
  e$db_trace_server <- function(id, i18n, sync, config, main_input, main_session, active, ...) {
    moduleServer(id, function(input, output, session) {
      seen$ns <- session$ns("x")
      seen$active <- active
    })
  }
  expect_match(as.character(e$db_ui("db", db_test_tr)), 'id="db-trace-hello"', fixed = TRUE)
  shiny::testServer(e$db_server, args = db_server_args(main_tabs = "db"), {
    expect_match(seen$ns, "trace-x$")
    session$setInputs(page = "trace")
    expect_true(isolate(seen$active()))
    session$setInputs(page = "columns")
    expect_false(isolate(seen$active()))
    #navigation requests switch the page
    e$db_navigate("lots", kind = "lot", id = 3, session = session)
    session$flushReact()
    expect_identical(session$userData$lcqc_db_nav()$id, 3)
  })
})

test_that("app.R adds the Database tab, the header button and the WP4 block; the status bar has the db placeholders", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  app <- paste(readLines(file.path(shiny_app_dir, "app.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(app, 'db_ui("db", i18n = i18n), value = "db"', fixed = TRUE)
  expect_match(app, 'inputId = "db_save_button"', fixed = TRUE)
  expect_match(app, "---- WP4 (link, column chip, Save dialog, Open/overlay actions): module calls go in this block only ----", fixed = TRUE)
  expect_match(app, 'distab_vec <- c("bline", "smooth", "pdet", "integ", "dconv", "psym", "perf", "rpr")', fixed = TRUE)
  sb <- paste(readLines(file.path(shiny_app_dir, "ui_modules", "status_bar_ui.R"), warn = FALSE), collapse = "\n")
  expect_match(sb, 'uiOutput("db_dot", inline = TRUE)', fixed = TRUE)
  expect_match(sb, 'uiOutput("db_chip", inline = TRUE)', fixed = TRUE)
})

# ---- outbox (3.6) -------------------------------------------------------------------------------------------------------

test_that("the outbox keeps an analysis with its form and target database; another database refuses it", {
  e <- db_app_test_env()
  data <- db_test_local()
  f <- tempfile(fileext = ".lcqc"); writeBin(as.raw(1:50), f)
  pdf <- tempfile(fileext = ".pdf"); writeBin(as.raw(1:10), pdf)
  id <- e$db_outbox_put(f, form = list(serial = "C18-0001", verdict = "pass"), db_uid = "uidA", files = pdf, session = NULL)
  expect_true(dir.exists(file.path(data, "outbox", id)))
  l <- e$db_outbox_list()
  expect_identical(l$id, id)
  expect_identical(l$serial, "C18-0001")
  g <- e$db_outbox_get(id)
  expect_identical(readBin(g$lcqc, "raw", 100), as.raw(1:50))
  expect_identical(g$form$verdict, "pass")
  expect_true(file.exists(g$files))
  expect_true(e$db_outbox_accepts(g, list(uid = "uidA")))
  expect_true(e$db_outbox_accepts(g, list(uid = "uidB", restored_from_uid = "uidA")))   #(its restored copy)
  expect_false(e$db_outbox_accepts(g, list(uid = "uidB", restored_from_uid = NA)))
  expect_identical(nrow(e$db_outbox_list(list(uid = "uidB", restored_from_uid = NA))), 0L)
  e$db_outbox_discard(id, session = NULL)
  expect_identical(nrow(e$db_outbox_list()), 0L)
  expect_true(dir.exists(file.path(data, "outbox", "discarded", id)))
  id2 <- e$db_outbox_put(f, db_uid = "uidA", session = NULL)
  e$db_outbox_remove(id2, session = NULL)
  expect_false(dir.exists(file.path(data, "outbox", id2)))
})

# ---- lcqc_apply_method() (the Save/load method import body) ------------------------------------------------------------

db_method_env <- function() {
  e <- db_app_test_env()
  e$upd <- list()
  rec <- function(session, inputId, label = NULL, value = NULL, selected = NULL, ...) {
    e$upd[inputId] <- list(if (is.null(selected)) value else selected)
    invisible()
  }
  for (fn in c("updateCheckboxInput", "updateTextInput", "updateTextAreaInput", "updateSelectInput", "updateNumericInput",
               "updateSliderInput", "updateRadioButtons", "updateCheckboxGroupInput", "updateRadioGroupButtons",
               "updatePickerInput", "updateMaterialSwitch", "updateSwitchInput", "updatePrettyCheckbox", "updatePrettySwitch"))
    assign(fn, rec, envir = e)
  e$alerts <- list()
  e$shinyalert <- function(title, text = "", ...) e$alerts[[length(e$alerts) + 1L]] <- list(title = title, text = text)
  e
}

test_that("lcqc_apply_method(): the Save/load import loads every field; a database method never writes per-run fields", {
  e <- db_method_env()
  sess <- list(userData = new.env())
  settings <- list(lcqc_version = "1.3.0",
                   rpr = list(tpars_sn = "C18-OLD", tpars_pn = "OLD-PN", tpars_bn = "L-OLD", tpars_oper = "Somebody",
                              tpars_mp = "ACN/water 60/40", fontsize = 10),
                   perf = list(tplate = list(len = list(value = 250), dp = list(value = 3)),
                               addmets = list(flow = list(value = 1), len = list(value = 250))))
  sync <- shiny::reactiveValues(settings = shiny::reactiveValues(name = "-"))
  #as the Save/load dialog calls it: everything is loaded (LCQC 1.2.0 behaviour), with the same message
  res <- e$lcqc_apply_method(settings, "my_method", session = sess, i18n = db_test_tr, sync = sync,
                             modules = c("perf", "rpr", "pdet"), skip_per_run = FALSE, legacy = TRUE, origin = "file")
  expect_true(res$ok)
  expect_identical(res$loaded, c("perf", "rpr"))
  expect_identical(e$upd[["rep-tpars_sn"]], "C18-OLD")
  expect_identical(e$upd[["performance-tplate_len"]], 250)
  expect_identical(shiny::isolate(sync$settings$name), "my_method")
  expect_identical(e$alerts[[1]]$text, "Settings imported successfully for: Performance Metrics, Reporting. Not in the file (left as they were): Peak Detection")
  #a method from the database: the per-run fields are never written, the method's conditions are
  e$upd <- list()
  hook <- NULL
  sess$userData$lcqc_db_method_applied <- function(config, name, origin) hook <<- origin
  res <- e$lcqc_apply_method(settings, "RP v3", session = sess, i18n = db_test_tr, sync = sync, notify = FALSE)
  expect_true(res$ok)
  for (id in c("rep-tpars_sn", "rep-tpars_pn", "rep-tpars_bn", "rep-tpars_oper", "performance-tplate_len",
               "performance-tplate_dp", "performance-addmets_len"))
    expect_null(e$upd[[id]], info = id)
  expect_identical(e$upd[["rep-tpars_mp"]], "ACN/water 60/40")
  expect_identical(e$upd[["performance-addmets_flow"]], 1)
  expect_identical(hook, "database")
  #nothing to load: the error of the dialog
  res <- e$lcqc_apply_method(list(lcqc_version = "1.3.0"), "x", session = sess, i18n = db_test_tr, sync = sync)
  expect_false(res$ok)
  expect_match(e$alerts[[length(e$alerts)]]$text, "holds no LCQC settings", fixed = TRUE)
})

test_that("Apply method version: settings without per-run fields, then the version's test conditions", {
  skip_if_no_db()
  e <- db_method_env()
  db_test_local()
  db <- local_test_db()
  m <- lcqc::lcqc_db_method_save(db, "RP standard")
  settings <- list(lcqc_version = "1.3.0", rpr = list(tpars_sn = "C18-OLD", tpars_temp = "x"),
                   integ = list(method = list(selected = "pd")))
  v <- lcqc::lcqc_db_method_version_new(db, m, settings, list(mp = "ACN/water", flow = "0,8 mL/min", temp = "30 C"),
                                        change_note = "first")
  shiny::testServer(function(input, output, session) {}, {
    e$db_app_init(session, i18n = db_test_tr, sync = shiny::reactiveValues(settings = shiny::reactiveValues(name = "-")))
    session$userData$lcqc_db(db)
    expect_true(session$userData$lcqc_db_actions$apply_method(v, notify = FALSE))
    expect_null(e$upd[["rep-tpars_sn"]])
    expect_identical(e$upd[["rep-tpars_mp"]], "ACN/water")
    expect_identical(e$upd[["rep-tpars_temp"]], "30 C")
    expect_identical(e$upd[["performance-addmets_flow"]], 0.8)
    expect_identical(shiny::isolate(session$userData$lcqc_sync$settings$name), "RP standard v1")
  })
})

# ---- the background I/O process (3.3) ------------------------------------------------------------------------------------

test_that("db_io_job(): results and condition classes come back; a job over its time limit is killed and reported", {
  skip_on_cran()
  skip_if_not_installed("callr")
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(list(lcqc.db_io_sync = FALSE, lcqc.db_io_dev = FALSE, lcqc.db_io_poll_ms = 50))
  sess <- shiny::MockShinySession$new()
  on.exit(e$db_io_stop(sess), add = TRUE)
  out <- new.env()
  pump <- function(until, max_s = 30) {
    t0 <- Sys.time()
    while (!until() && as.numeric(difftime(Sys.time(), t0, units = "secs")) < max_s) later::run_now(0.05)
    until()
  }
  e$db_io_start(sess)
  e$db_io_job(function(x) x * 2, list(x = 21), timeout = 10, session = sess, on_done = function(v) out$a <- v)
  expect_true(pump(function() !is.null(out$a)))
  expect_identical(out$a, 42)
  e$db_io_job(function() stop(structure(class = c("lcqc_db_busy", "error", "condition"), list(message = "busy", call = NULL))),
              timeout = 10, session = sess, on_error = function(c) out$b <- c)
  expect_true(pump(function() !is.null(out$b)))
  expect_s3_class(out$b, "lcqc_db_busy")
  #a copy that hangs: the time limit counts from the job's start, the process is killed, a new one serves the next job
  t0 <- Sys.time()
  e$db_io_job(function() { Sys.sleep(60); 1 }, timeout = 1, session = sess, label = "archive copy",
              on_done = function(v) out$c <- "done", on_timeout = function(c) { out$c <- c; out$tc <- Sys.time() })
  e$db_io_job(function() "next", timeout = 10, session = sess, on_done = function(v) out$d <- v)
  expect_true(pump(function() !is.null(out$d)))
  expect_s3_class(out$c, "lcqc_io_timeout")
  expect_lt(as.numeric(difftime(out$tc, t0, units = "secs")), 5)
  expect_identical(out$d, "next")
  expect_identical(e$db_condition_text(out$c)$text, "The database folder did not answer in time. Nothing was saved.")
})

# ---- the whole app ----------------------------------------------------------------------------------------------------------

test_that("the whole app starts without a database: setup card on the Database tab, no dot, no DBI, no files", {
  skip_on_cran()
  for (p in c("callr", "pkgload", "shiny", "shiny.i18n", "shinyjs", "shinyalert", "shinyWidgets", "rintrojs", "V8",
              "shinythemes", "plotly", "shinyFiles", "fs", "shinyhelper", "waiter", "DT")) skip_if_not_installed(p)
  root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "inst", "shiny-app")),
              "not a source tree")
  data <- withr::local_tempdir(pattern = "lcqcdata")
  #(in its own R process: app.R attaches its packages, which must not reach the other tests)
  res <- callr::r(function(root, data) {
    Sys.setenv(LCQC_DATA_DIR = data)
    Sys.unsetenv(c("LCQC_DB_PATH", "LCQC_INSTALL_DIR", "LCQC_DOCUMENTS_B64"))
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
    out <- list()
    suppressWarnings(suppressMessages(utils::capture.output({
      app <- shiny::shinyAppDir(system.file("shiny-app", package = "lcqc"))
      shiny::testServer(app, {
        session$flushReact()
        out$state <<- session$userData$lcqc_db_state()$state
        out$dot_null <<- is.null(output$db_dot)
        session$setInputs(main_tabs = "db")
        session$flushReact()
        out$card <<- as.character(output[["db-setup_card"]]$html)
        out$io_null <<- is.null(session$userData$lcqc_db_io)
      })
    })))
    out$dbi <- any(c("DBI", "RSQLite") %in% loadedNamespaces())
    out$files <- list.files(data, all.files = TRUE, no.. = TRUE)
    out
  }, args = list(root = root, data = data))
  expect_identical(res$state, "none")
  expect_true(res$dot_null)
  expect_match(res$card, "Set up the database", fixed = TRUE)
  expect_true(res$io_null)
  expect_false(res$dbi)
  expect_length(res$files, 0)
})
