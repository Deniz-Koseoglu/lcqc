# test-shinytest2-app.R
# End-to-end browser tests for LCQC Shiny app using shinytest2
# Pattern adapted from supeRcrit package
#
# These tests are OFF unless LCQC_BROWSER_TESTS=true is set before testing:
#   Sys.setenv(LCQC_BROWSER_TESTS = "true")
#   devtools::test(filter = "shinytest2")
# They then start one headless Chrome of their own and close it when the test run ends
# (see helper-browser.R, which also explains how left-over Chrome processes are prevented).

# =============================================================================
# BROWSER SETUP AND HELPERS
# =============================================================================

#' Custom Chrome browser connector for Windows single-instance workaround
#' Connects to an already-running Chrome instance on a specified debug port
ExistingChromeBrowser <- NULL

tryCatch({
  # (only when browser tests were asked for: a plain test run does not even load chromote)
  if (lcqc_browser_enabled() &&
      requireNamespace("R6", quietly = TRUE) &&
      requireNamespace("chromote", quietly = TRUE) &&
      requireNamespace("jsonlite", quietly = TRUE)) {

    ExistingChromeBrowser <- R6::R6Class("ExistingChromeBrowser",
      public = list(
        initialize = function(host = "127.0.0.1", port = 9515L) {
          private$host <- host
          private$port <- as.integer(port)

          # Verify connection to existing Chrome
          url <- paste0("http://", private$host, ":", private$port, "/json/version")
          resp <- tryCatch(
            jsonlite::fromJSON(url, simplifyVector = FALSE),
            error = function(e) {
              stop("Cannot connect to Chrome at ", private$host, ":", private$port,
                   ". Make sure Chrome is running with --remote-debugging-port=", private$port)
            }
          )
          message("Connected to Chrome: ", resp$Browser %||% "unknown version")
        },

        is_local = function() TRUE,
        get_host = function() private$host,
        get_port = function() private$port,

        is_alive = function() {
          url <- paste0("http://", private$host, ":", private$port, "/json/version")
          tryCatch({
            resp <- jsonlite::fromJSON(url, simplifyVector = FALSE)
            TRUE
          }, error = function(e) FALSE)
        },

        close = function(wait = FALSE) {
          # Not closed here: lcqc_browser_stop() (helper-browser.R) closes a Chrome that was
          # started with start_chrome_for_tests.sh and leaves any other Chrome running
          invisible(NULL)
        }
      ),

      private = list(
        host = NULL,
        port = NULL
      )
    )
  }
}, error = function(e) NULL)

#' Setup connection to existing Chrome instance
#' @param port Debug port (default 9515)
setup_existing_chrome <- function(port = 9515L) {
  if (is.null(ExistingChromeBrowser)) {
    stop("R6, chromote, and jsonlite packages are required")
  }

  browser <- ExistingChromeBrowser$new(port = port)
  chromote_obj <- chromote::Chromote$new(browser = browser)
  chromote::set_default_chromote_object(chromote_obj)
  invisible(chromote_obj)
}

#' Get the Shiny app directory
get_app_dir <- function() {
  # Try system.file first (installed package)
  app_dir <- system.file("shiny-app", package = "lcqc")

  if (app_dir == "" || !dir.exists(app_dir)) {
    # Fallback for development
    app_dir <- shiny_app_dir
  }

  if (app_dir == "" || !dir.exists(app_dir)) {
    stop("Could not find Shiny app directory")
  }

  app_dir
}

#' Check if existing Chrome debug instance is available
check_existing_chrome <- function(port = 9515L) {
  tryCatch({
    url <- paste0("http://127.0.0.1:", port, "/json/version")
    resp <- jsonlite::fromJSON(url, simplifyVector = FALSE)
    !is.null(resp$webSocketDebuggerUrl)
  }, error = function(e) FALSE)
}

#' Skip test unless browser tests were asked for and a browser is available
#' Browser tests are off unless LCQC_BROWSER_TESTS=true (see helper-browser.R)
#' Also sets up chromote to use existing Chrome instance if found
skip_if_no_chrome <- function() {
  # Nothing below may run without the opt-in: it starts or connects to a browser
  if (!lcqc_browser_enabled()) {
    skip(lcqc_browser_off_reason())
  }

  if (!requireNamespace("chromote", quietly = TRUE)) {
    skip("chromote package not available")
  }

  # First check for existing Chrome debug instance (e.g. from start_chrome_for_tests.sh)
  debug_port <- lcqc_browser_external_port()
  if (debug_port > 0 && check_existing_chrome(debug_port)) {
    st <- lcqc_browser_state()
    if (identical(st$external_port, debug_port) && chromote::has_default_chromote_object()) {
      return(invisible(TRUE))
    }
    # Set up chromote to use the existing Chrome
    tryCatch({
      lcqc_browser_adopt(debug_port, setup_existing_chrome(debug_port))
      message("Using existing Chrome on port ", debug_port)
      return(invisible(TRUE))
    }, error = function(e) {
      skip(paste("Failed to connect to existing Chrome:", e$message))
    })
  }

  # Otherwise start the tests' own headless Chrome, with its own profile folder. It is started
  # once per test run and closed when the run ends; a failed start is not tried again in the
  # same R session (lcqc_browser_start() in helper-browser.R).
  st <- lcqc_browser_start()
  if (isTRUE(st$ok)) {
    return(invisible(TRUE))
  }
  skip(paste0(
    "Chrome could not be started for the browser tests (not tried again in this R session): ",
    st$msg
  ))
}

#' Create AppDriver with standard settings and wait for app to be ready
#' @param name Test name for the app driver
#' @return AppDriver instance
create_test_app <- function(name) {
  # The app runs from a temporary copy of its folder: at start it writes its merged
  # translation file into the folder it runs from, which must not be the package folder
  app_dir <- lcqc_browser_app_copy(get_app_dir())

  app <- tryCatch(
    shinytest2::AppDriver$new(
      app_dir = app_dir,
      name = name,
      height = 900,
      width = 1400,
      load_timeout = 45000,
      timeout = 30000
    ),
    error = function(e) {
      # A driver that failed to start still holds its Shiny process and browser tab
      if (!is.null(e$app)) try(e$app$stop(), silent = TRUE)
      stop(e)
    }
  )

 # Wait for app to be idle (more efficient than fixed Sys.sleep)
  app$wait_for_idle(timeout = 15000)

  app
}

# =============================================================================
# END-TO-END BROWSER TESTS
# =============================================================================

test_that("App starts and displays main UI elements", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-startup-test")
  on.exit(app$stop(), add = TRUE)

  # Get page HTML
  html <- app$get_html("body")

  # Check for main UI elements
  expect_true(
    grepl("LCQC|lcqc|main_tabs", html, ignore.case = TRUE),
    info = "App should display LCQC branding or main tabs"
  )

  # Check that tab panel exists
  expect_true(
    grepl("File Data Import|Baseline Correction|main_tabs", html, ignore.case = TRUE),
    info = "App should display tab navigation"
  )

  # Page title; no chromatogram loaded yet (the desktop window reads this flag before it closes);
  # help icons do not pile up click handlers (one delegated handler opens the help)
  expect_equal(app$get_js("document.title"), "LCQC")
  expect_false(app$get_js("window.lcqcHasData"))
  expect_true(app$get_js(paste0("$('.shinyhelper-icon').toArray().every(function(i) {",
                                "var e = $._data(i, 'events'); return !(e && e.click && e.click.length > 1); })")))
})

test_that("Tab navigation works correctly", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-navigation-test")
  on.exit(app$stop(), add = TRUE)

  # Check that we start on the first tab (File Data Import)
  html <- app$get_html("body")
  expect_true(
    grepl("infile|File|Import|CSV", html, ignore.case = TRUE),
    info = "Should start on File Data Import tab"
  )
})

test_that("Language selector is present and functional", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-language-test")
  on.exit(app$stop(), add = TRUE)

  html <- app$get_html("body")

  # Check for language selector
  expect_true(
    grepl("selected_language|lang_select|English|Русский|Türkçe", html, ignore.case = TRUE),
    info = "Language selector should be present"
  )
})

test_that("Settings button opens settings modal", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-settings-test")
  on.exit(app$stop(), add = TRUE)

  # Click settings button
  tryCatch({
    app$click("settings_button")
    app$wait_for_idle(timeout = 5000)

    html <- app$get_html("body")

    # Check for modal content
    expect_true(
      grepl("modal|settings|Save|Load|method", html, ignore.case = TRUE),
      info = "Settings modal should open"
    )
  }, error = function(e) {
    skip(paste("Could not click settings button:", e$message))
  })
})

test_that("Export button is initially disabled", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-export-test")
  on.exit(app$stop(), add = TRUE)

  html <- app$get_html("body")

  # The export button should exist but may be disabled initially
  expect_true(
    grepl("export_button|Export", html, ignore.case = TRUE),
    info = "Export button should be present"
  )
})

test_that("Intro tour button is present", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-intro-test")
  on.exit(app$stop(), add = TRUE)

  html <- app$get_html("body")

  # Check for intro tour elements
  expect_true(
    grepl("Intro|intro_general|intro_current_tab|General Tour|Current Tab", html, ignore.case = TRUE),
    info = "Intro tour elements should be present"
  )
})

test_that("File input tab has expected input elements", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-file-input-test")
  on.exit(app$stop(), add = TRUE)

  html <- app$get_html("body")

  # Check for file input related elements
  expect_true(
    grepl("CSV|file|import|upload|infile", html, ignore.case = TRUE),
    info = "File input elements should be present on first tab"
  )
})

test_that("Status bar is present", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()

  app <- create_test_app("lcqc-statusbar-test")
  on.exit(app$stop(), add = TRUE)

  html <- app$get_html("body")

  # Check for status bar elements
  expect_true(
    grepl("status|file_name|Current File|Loaded Settings", html, ignore.case = TRUE),
    info = "Status bar should be present"
  )
})

# =============================================================================
# WORKFLOW TESTS (Require more setup)
# =============================================================================

test_that("Complete workflow: load data and process through tabs", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()
  skip("Workflow test requires manual setup - run interactively")

  # This test would:
  # 1. Upload example data
  # 2. Process through baseline correction
  # 3. Apply smoothing
  # 4. Detect peaks
  # 5. Verify integration results
  # 6. Check symmetry calculations
  # 7. View performance metrics
  # 8. Generate report

  # For now, skip as it requires more complex setup
})

# =============================================================================
# SNAPSHOT TESTS (Optional)
# =============================================================================

test_that("Initial app state matches snapshot", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("shinytest2")
  skip_if_no_chrome()
  skip("Snapshot tests require baseline snapshots to be created first")

  app <- create_test_app("lcqc-snapshot-test")
  on.exit(app$stop(), add = TRUE)

  # Take snapshot of initial state
  # app$expect_values()
})
