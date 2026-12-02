# test-shiny-modules.R
# Module loading tests for LCQC Shiny app
# Pattern adapted from supeRcrit package

# =============================================================================
# SERVER MODULE LOADING TESTS
# =============================================================================

test_that("infile_read_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab1_infile_read_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("infile_read_server", envir = local_env))
  expect_true(is.function(local_env$infile_read_server))
})

test_that("baseline_correction_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab2_baseline_correction_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("baseline_correction_server", envir = local_env))
  expect_true(is.function(local_env$baseline_correction_server))
})

test_that("smoothing_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab3_smoothing_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("smoothing_server", envir = local_env))
  expect_true(is.function(local_env$smoothing_server))
})

test_that("peak_detect_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab4_peak_detect_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("peak_detect_server", envir = local_env))
  expect_true(is.function(local_env$peak_detect_server))
})

test_that("integration_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab5_integration_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("integration_server", envir = local_env))
  expect_true(is.function(local_env$integration_server))
})

test_that("deconvolution_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab6_deconvolution_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("deconvolution_server", envir = local_env))
  expect_true(is.function(local_env$deconvolution_server))
})

test_that("peak_symmetry_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab7_peak_symmetry_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("peak_symmetry_server", envir = local_env))
  expect_true(is.function(local_env$peak_symmetry_server))
})

test_that("performance_metrics_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab8_performance_metrics_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("performance_metrics_server", envir = local_env))
  expect_true(is.function(local_env$performance_metrics_server))
})

test_that("report_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/tab9_report_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("report_server", envir = local_env))
  expect_true(is.function(local_env$report_server))
})

test_that("settings_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/settings_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("settings_server", envir = local_env))
  expect_true(is.function(local_env$settings_server))
})

test_that("export_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/export_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("export_server", envir = local_env))
  expect_true(is.function(local_env$export_server))
})

test_that("status_bar_server module loads and defines server function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "server_modules/status_bar_server.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("status_bar_server", envir = local_env))
  expect_true(is.function(local_env$status_bar_server))
})

# =============================================================================
# UI MODULE LOADING TESTS
# =============================================================================

test_that("infile_read_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab1_infile_read_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("infile_read_ui", envir = local_env))
  expect_true(is.function(local_env$infile_read_ui))
})

test_that("baseline_correction_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab2_baseline_correction_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("baseline_correction_ui", envir = local_env))
  expect_true(is.function(local_env$baseline_correction_ui))
})

test_that("smoothing_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab3_smoothing_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("smoothing_ui", envir = local_env))
  expect_true(is.function(local_env$smoothing_ui))
})

test_that("peak_detect_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab4_peak_detect_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("peak_detect_ui", envir = local_env))
  expect_true(is.function(local_env$peak_detect_ui))
})

test_that("integration_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab5_integration_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("integration_ui", envir = local_env))
  expect_true(is.function(local_env$integration_ui))
})

test_that("deconvolution_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab6_deconvolution_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("deconvolution_ui", envir = local_env))
  expect_true(is.function(local_env$deconvolution_ui))
})

test_that("peak_symmetry_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab7_peak_symmetry_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("peak_symmetry_ui", envir = local_env))
  expect_true(is.function(local_env$peak_symmetry_ui))
})

test_that("performance_metrics_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab8_performance_metrics_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("performance_metrics_ui", envir = local_env))
  expect_true(is.function(local_env$performance_metrics_ui))
})

test_that("report_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/tab9_report_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("report_ui", envir = local_env))
  expect_true(is.function(local_env$report_ui))
})

test_that("settings_modal_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/settings_modal_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("settings_modal_ui", envir = local_env))
  expect_true(is.function(local_env$settings_modal_ui))
})

test_that("export_modal_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/export_modal_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("export_modal_ui", envir = local_env))
  expect_true(is.function(local_env$export_modal_ui))
})

test_that("status_bar_ui module loads and defines UI function", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "ui_modules/status_bar_ui.R")
  expect_no_error(source(file_path, local = local_env))
  expect_true(exists("status_bar_ui", envir = local_env))
  expect_true(is.function(local_env$status_bar_ui))
})

# =============================================================================
# UTILITY FILES LOADING TESTS
# =============================================================================

test_that("helper.R loads successfully", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  suppressPackageStartupMessages({
    if (requireNamespace("jsonlite", quietly = TRUE)) library(jsonlite)
  })

  file_path <- file.path(shiny_app_dir, "utils/helper.R")
  expect_no_error(source(file_path, local = local_env))

  # Check for key functions
  expect_true(exists("parse_peak_indices", envir = local_env))
  expect_true(exists("merge_translation_jsons", envir = local_env))
  expect_true(exists("distabs", envir = local_env))
})

test_that("merge_translation_jsons() writes the merged file to output_dir, not into the app folder", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("jsonlite")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)
  src <- file.path(shiny_app_dir, "www", "i18n")
  before <- file.info(list.files(src, full.names = TRUE))[, c("size", "mtime")]
  out <- tempfile("i18n_")
  suppressMessages(local_env$merge_translation_jsons(dir_path = src, output_filename = "translation.json", output_dir = out))
  merged <- jsonlite::read_json(file.path(out, "translation.json"))
  expect_setequal(unlist(merged$languages), c("en", "ru", "tr"))
  expect_gt(length(merged$translation), 100)
  expect_identical(file.info(list.files(src, full.names = TRUE))[, c("size", "mtime")], before)
  unlink(out, recursive = TRUE)
})

test_that("info_translator.R loads successfully", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "utils/info_translator.R")
  if (file.exists(file_path)) {
    expect_no_error(source(file_path, local = local_env))
  }
})

test_that("range_badges.R loads successfully", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "utils/range_badges.R")
  if (file.exists(file_path)) {
    expect_no_error(source(file_path, local = local_env))
  }
})

test_that("peak_picker_modal.R loads successfully", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "utils/peak_picker_modal.R")
  if (file.exists(file_path)) {
    expect_no_error(source(file_path, local = local_env))
  }
})

test_that("empty_state.R loads successfully", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "utils/empty_state.R")
  if (file.exists(file_path)) {
    expect_no_error(source(file_path, local = local_env))
  }
})

test_that("input_help.R loads successfully", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  file_path <- file.path(shiny_app_dir, "utils/input_help.R")
  if (file.exists(file_path)) {
    expect_no_error(source(file_path, local = local_env))
  }
})
