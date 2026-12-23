#Helpers for the app's database tests (Phase 2, WP3/WP4; shiny::testServer, no browser).
#
#  e <- db_app_test_env()      the app's database code and what it uses, sourced into one environment (parent: global):
#                              utils/helper.R, tag_utils.R, session_state.R, server_modules/settings_server.R and every
#                              utils/db_*.R, ui_modules/db_*_ui.R, server_modules/db_*_server.R. A page module found
#                              there is used by the Database tab (db_page_fun() looks in this environment).
#  db_test_local(env)          a clean per-PC setup for the calling test: LCQC_DATA_DIR = a new temp folder, no
#                              LCQC_DB_PATH / LCQC_INSTALL_DIR / LCQC_DOCUMENTS_B64, background jobs run at once in this
#                              process (option lcqc.db_io_sync) and no daily backup process. Returns the data folder.
#  db_test_alerts(session)     records the alerts of the session instead of showing them: returns a function giving
#                              the list of list(title, text, type) so far.
#  db_test_tr                  a translator that returns the English key.
#  db_server_args(...)         the arguments of db_server() for testServer (sync, config, main_input, i18n).

#(the app folder comes from setup-shiny.R, whose objects only the test files see)
db_app_test_env <- function(env = parent.frame()) {
  shiny_app_dir <- get0("shiny_app_dir", envir = env, inherits = TRUE) %||% ""
  testthat::skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyalert", "shinyFiles", "jsonlite", "later", "withr")) testthat::skip_if_not_installed(p)
  suppressPackageStartupMessages({
    library(shiny)
    library(shinyjs)
    library(shinyalert)
  })
  e <- new.env(parent = globalenv())
  db <- function(sub) file.path(sub, sort(list.files(file.path(shiny_app_dir, sub), pattern = "^db_.*[.]R$")))
  files <- c("utils/helper.R", "utils/tag_utils.R", "utils/input_help.R", "utils/session_state.R",
             "server_modules/settings_server.R",
             db("utils"), db("ui_modules"), db("server_modules"))
  for (f in files) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e
}

db_test_local <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(pattern = "lcqcdata", .local_envir = env)
  withr::local_envvar(c(LCQC_DATA_DIR = dir, LCQC_DB_PATH = NA, LCQC_INSTALL_DIR = NA, LCQC_DOCUMENTS_B64 = NA),
                      .local_envir = env)
  withr::local_options(list(lcqc.db_io_sync = TRUE, lcqc.app_daily_backup = FALSE), .local_envir = env)
  dir
}

db_test_alerts <- function(session) {
  log <- new.env(parent = emptyenv())
  log$items <- list()
  session$userData$lcqc_db_alert_hook <- function(title, text, type) {
    log$items[[length(log$items) + 1L]] <- list(title = title, text = text, type = type)
    invisible(NULL)
  }
  function() log$items
}

db_test_tr <- list(t = function(x, ...) x)

db_server_args <- function(main_tabs = "db", sync = get("create_mock_sync", envir = env)(), env = parent.frame()) {
  list(sync = sync, config = list(), main_input = shiny::reactiveValues(main_tabs = main_tabs), main_session = NULL,
       i18n = db_test_tr)
}
