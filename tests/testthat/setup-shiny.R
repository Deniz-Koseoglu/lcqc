# setup-shiny.R
# Setup file for Shiny app tests - mock objects and helpers
# Pattern adapted from supeRcrit package

# =============================================================================
# SHINY APP DIRECTORY DETECTION
# =============================================================================

# Try to find the Shiny app directory
shiny_app_dir <- tryCatch({
  # When running via devtools::test() or R CMD check, the package is installed
  app_dir <- system.file("shiny-app", package = "lcqc")
  if (app_dir == "" || !dir.exists(app_dir)) {
    # Fallback: look for inst/shiny-app relative to the package root
    # This handles the case when running tests during development
    pkg_root <- tryCatch({
      rprojroot::find_package_root_file()
    }, error = function(e) {
      # Try common development paths
      for (path in c(".", "..", "../..")) {
        candidate <- file.path(path, "inst", "shiny-app")
        if (dir.exists(candidate)) return(normalizePath(path))
      }
      ""
    })
    if (pkg_root != "") {
      app_dir <- file.path(pkg_root, "inst", "shiny-app")
    }
  }
  if (dir.exists(app_dir)) app_dir else ""
}, error = function(e) "")

# =============================================================================
# MOCK OBJECT FACTORIES
# =============================================================================

#' Create a mock i18n translator object
#' Returns keys as-is (passthrough) for testing purposes
create_mock_i18n <- function() {
  structure(
    list(
      t = function(key) key,
      get_translation_language = function() "en",
      set_translation_language = function(lang) invisible(NULL),
      get_languages = function() c("en", "ru", "tr"),
      get_key_translation = function() "en"
    ),
    class = c("Translator", "R6")
  )
}

#' Create a mock i18n reactive (returns a mock translator when called)
create_mock_i18n_r <- function() {
  mock_i18n <- create_mock_i18n()
  function() mock_i18n
}

#' Create mock default settings matching lcqc's config structure
create_mock_defaults <- function() {
  list(
    language = "en",
    decimal_places = 4,
    theme = "default",
    dimp = list(
      input_type = "csv",
      csv_header = TRUE,
      csv_delimiter = ","
    ),
    bline = list(
      method = "als"
    ),
    smooth = list(
      method = "savitzky-golay",
      window_size = 11,
      poly_order = 3
    ),
    pdet = list(
      method = "auto",
      threshold = 0.05
    ),
    integ = list(
      method = "trapezoid"
    ),
    dconv = list(
      method = "gaussian"
    ),
    psym = list(
      method = "usp"
    ),
    perf = list(),
    rpr = list(
      expath = "~"
    )
  )
}

#' Create mock sync reactive values (mimics the app's sync object)
create_mock_sync <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    return(list(
      infile = list(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
      baseline = list(chromatogram = NULL, method = NULL, settings = list(), completed = FALSE),
      smoothing = list(smoothing_data = NULL, completed = FALSE),
      peak_detection = list(peak_data = NULL, completed = FALSE),
      integration = list(completed = FALSE),
      deconvolution = list(completed = FALSE),
      symmetry = list(completed = FALSE),
      metrics = list(completed = FALSE),
      reporting = list(completed = FALSE),
      status_bar = list(file_name = "-"),
      settings = list(name = "-")
    ))
  }

  shiny::reactiveValues(
    infile = shiny::reactiveValues(
      chromatogram = NULL,
      metadata = NULL,
      peak_table = NULL,
      completed = FALSE
    ),
    baseline = shiny::reactiveValues(
      chromatogram = NULL,
      method = NULL,
      settings = list(),
      completed = FALSE
    ),
    smoothing = shiny::reactiveValues(
      smoothing_data = NULL,
      completed = FALSE
    ),
    peak_detection = shiny::reactiveValues(
      peak_data = NULL,
      completed = FALSE
    ),
    integration = shiny::reactiveValues(
      completed = FALSE
    ),
    deconvolution = shiny::reactiveValues(
      completed = FALSE
    ),
    symmetry = shiny::reactiveValues(
      completed = FALSE
    ),
    metrics = shiny::reactiveValues(
      completed = FALSE
    ),
    reporting = shiny::reactiveValues(
      completed = FALSE
    ),
    status_bar = shiny::reactiveValues(
      file_name = "-"
    ),
    settings = shiny::reactiveValues(
      name = "-"
    )
  )
}

# =============================================================================
# FILE HELPERS
# =============================================================================

#' Source a file from the Shiny app directory
#' @param relative_path Path relative to shiny-app directory
#' @param local Environment to source into (default: new environment)
source_shiny_file <- function(relative_path, local = new.env()) {
  if (shiny_app_dir == "") {
    stop("Shiny app directory not found")
  }
  file_path <- file.path(shiny_app_dir, relative_path)
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }
  source(file_path, local = local)
  invisible(local)
}

#' Check R file syntax validity
#' @param relative_path Path relative to shiny-app directory
#' @return List with 'valid' (logical) and 'error' (character or NULL)
check_file_syntax <- function(relative_path) {
  if (shiny_app_dir == "") {
    return(list(valid = FALSE, error = "Shiny app directory not found"))
  }
  file_path <- file.path(shiny_app_dir, relative_path)
  if (!file.exists(file_path)) {
    return(list(valid = FALSE, error = paste("File not found:", file_path)))
  }

  tryCatch({
    parse(file = file_path)
    list(valid = TRUE, error = NULL)
  }, error = function(e) {
    list(valid = FALSE, error = conditionMessage(e))
  })
}

# =============================================================================
# FILE LISTS FOR TESTING
# =============================================================================

# Server module files
server_module_files <- c(
  "server_modules/tab1_infile_read_server.R",
  "server_modules/tab2_baseline_correction_server.R",
  "server_modules/tab3_smoothing_server.R",
  "server_modules/tab4_peak_detect_server.R",
  "server_modules/tab5_integration_server.R",
  "server_modules/tab6_deconvolution_server.R",
  "server_modules/tab7_peak_symmetry_server.R",
  "server_modules/tab8_performance_metrics_server.R",
  "server_modules/tab9_report_server.R",
  "server_modules/settings_server.R",
  "server_modules/export_server.R",
  "server_modules/status_bar_server.R"
)

# UI module files
ui_module_files <- c(
  "ui_modules/tab1_infile_read_ui.R",
  "ui_modules/tab2_baseline_correction_ui.R",
  "ui_modules/tab3_smoothing_ui.R",
  "ui_modules/tab4_peak_detect_ui.R",
  "ui_modules/tab5_integration_ui.R",
  "ui_modules/tab6_deconvolution_ui.R",
  "ui_modules/tab7_peak_symmetry_ui.R",
  "ui_modules/tab8_performance_metrics_ui.R",
  "ui_modules/tab9_report_ui.R",
  "ui_modules/settings_modal_ui.R",
  "ui_modules/export_modal_ui.R",
  "ui_modules/status_bar_ui.R"
)

# Utility files
utility_files <- c(
  "utils/helper.R", "utils/session_state.R",
  "utils/info_translator.R",
  "utils/data_loading.R",
  "utils/range_badges.R",
  "utils/peak_picker_modal.R",
  "utils/peak_indices_badge.R",
  "utils/empty_state.R",
  "utils/input_help.R",
  "utils/lcqc_adapter.R",
  "utils/messages.R",
  "utils/tag_utils.R",
  "utils/help_buttons.R",
  "utils/peak_editor.R"
)

# Database (Phase 2): every db_* file of the app (a page of the Database tab is added by adding its files)
if (nzchar(shiny_app_dir)) {
  db_app_files <- function(sub) file.path(sub, sort(list.files(file.path(shiny_app_dir, sub), pattern = "^db_.*[.]R$")))
  server_module_files <- c(server_module_files, db_app_files("server_modules"))
  ui_module_files <- c(ui_module_files, db_app_files("ui_modules"))
  utility_files <- c(utility_files, db_app_files("utils"))
}

# Intro files
intro_files <- c(
  "intro/general_intro.R",
  "intro/tab1_intro.R",
  "intro/tab2_intro.R",
  "intro/tab3_intro.R",
  "intro/tab4_intro.R",
  "intro/tab5_intro.R",
  "intro/tab6_intro.R",
  "intro/tab7_intro.R",
  "intro/tab8_intro.R",
  "intro/tab9_intro.R"
)

# =============================================================================
# NULL COALESCING OPERATOR
# =============================================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

# =============================================================================
# HELPER ENVIRONMENT FACTORY
# =============================================================================

#' Create an environment with required packages loaded for testing helpers
create_helpers_env <- function() {
  local_env <- new.env()

  # Load commonly required packages
  suppressPackageStartupMessages({
    if (requireNamespace("shiny", quietly = TRUE)) library(shiny)
    if (requireNamespace("DT", quietly = TRUE)) library(DT)
    if (requireNamespace("plotly", quietly = TRUE)) library(plotly)
    if (requireNamespace("ggplot2", quietly = TRUE)) library(ggplot2)
    if (requireNamespace("shinyjs", quietly = TRUE)) library(shinyjs)
  })

  local_env
}

#' Load module dependencies into an environment
load_module_dependencies <- function(env) {
  # Load required packages
  suppressPackageStartupMessages({
    if (requireNamespace("shiny", quietly = TRUE)) library(shiny)
    if (requireNamespace("DT", quietly = TRUE)) library(DT)
    if (requireNamespace("plotly", quietly = TRUE)) library(plotly)
    if (requireNamespace("ggplot2", quietly = TRUE)) library(ggplot2)
    if (requireNamespace("shinyjs", quietly = TRUE)) library(shinyjs)
    if (requireNamespace("shinyhelper", quietly = TRUE)) library(shinyhelper)
    if (requireNamespace("shinyWidgets", quietly = TRUE)) library(shinyWidgets)
    if (requireNamespace("shinyalert", quietly = TRUE)) library(shinyalert)
    if (requireNamespace("shiny.i18n", quietly = TRUE)) library(shiny.i18n)
    if (requireNamespace("jsonlite", quietly = TRUE)) library(jsonlite)
  })

  # Source utility files first (they define functions used by server modules)
  utility_files_to_source <- c(
    "utils/helper.R", "utils/session_state.R",
    "utils/info_translator.R",
    "utils/data_loading.R",
    "utils/range_badges.R",
    "utils/peak_picker_modal.R",
    "utils/peak_indices_badge.R",
    "utils/decon_time.R",
    "utils/empty_state.R",
    "utils/input_help.R"
  )

  for (file in utility_files_to_source) {
    file_path <- file.path(shiny_app_dir, file)
    if (file.exists(file_path)) {
      tryCatch(
        source(file_path, local = env),
        error = function(e) NULL
      )
    }
  }

  invisible(env)
}
