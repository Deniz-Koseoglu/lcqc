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

# =============================================================================
# TABS 2-4: APPLIED SETTINGS, LATER STEPS, PEAK FILTER BOXES, METHOD FILES
# =============================================================================

# The app's utilities and the given app files in one environment (their source() lines left out), with the
# notifications collected in $notes and progress boxes and pauses left out
detect_app_env <- function(files) {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper")) skip_if_not_installed(p)
  suppressPackageStartupMessages({ library(shiny); library(shinyhelper) })
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/lcqc_adapter.R", "utils/info_translator.R", files)) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0)
  e$showNotification <- function(ui, ...) { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$withProgress <- function(expr, ...) expr
  e$incProgress <- function(...) invisible()
  e$Sys.sleep <- function(...) invisible()
  e
}
detect_app_sync <- function(chrom) {
  rv <- shiny::reactiveValues
  rv(infile = rv(chromatogram = chrom, completed = TRUE), baseline = rv(completed = FALSE), smoothing = rv(completed = FALSE),
     peak_detection = rv(completed = FALSE, outputs = NULL), integration = rv(completed = FALSE, outputs = NULL),
     deconvolution = rv(completed = FALSE, outputs = NULL), symmetry = rv(completed = FALSE, outputs = NULL),
     metrics = rv(completed = FALSE, tplate_outputs = NULL))
}

test_that("Tabs 2-3: detection gets the applied settings; a new baseline or smoothing clears the later steps; blank boxes and a failed automatic estimate stop the step (M23, M24)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env(c("server_modules/tab2_baseline_correction_server.R", "server_modules/tab3_smoothing_server.R"))
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  tt <- seq(0, 10, by = 0.01)
  d <- data.frame(Time = tt, Signal = 50 + 2 * tt + 100 * exp(-((tt - 4)^2) / 0.02) + 60 * exp(-((tt - 7)^2) / 0.02))
  sync <- detect_app_sync(d)
  later_done <- function() {
    sync$smoothing$completed <- TRUE; sync$peak_detection$completed <- TRUE
    sync$peak_detection$outputs <- list(a = 1); sync$integration$outputs <- list(a = 1)
  }
  args <- list(sync = sync, config = cfg, i18n = list(t = function(x) x))
  shiny::testServer(e$baseline_correction_server, args = args, {
    session$setInputs(baseline_method = "als", als_lambda = 6, als_p = 0.001, als_prec = 1e-8, als_maxit = 50,
                      als_rm_neg = FALSE, calculate_baseline = 1)
    expect_true(sync$baseline$completed)
    expect_identical(sync$baseline$applied$params$rm_neg, FALSE)
    later_done()
    session$setInputs(als_lambda = 8)  # changed, not calculated: not applied, nothing cleared
    expect_equal(sync$baseline$applied$params$lambda, 6)
    expect_true(sync$peak_detection$completed)
    session$setInputs(calculate_baseline = 2)
    expect_equal(sync$baseline$applied$params$lambda, 8)
    expect_false(sync$smoothing$completed)
    expect_null(sync$peak_detection$outputs); expect_null(sync$integration$outputs)
    expect_true(any(grepl("were cleared", e$notes)))
    later_done()
    session$setInputs(calculate_baseline = 3)  # the same baseline again keeps the later results
    expect_true(sync$peak_detection$completed)
    # a blank Chang box blocks the calculation: nothing changes
    session$setInputs(baseline_method = "chang", chang_threshold = 0.5, chang_alpha = 0.95, chang_bfrac = 0.2,
                      chang_segments = NA, chang_sig_window = 10, chang_fit = "linear", chang_rm_neg = TRUE, calculate_baseline = 4)
    expect_identical(sync$baseline$applied$method, "als")
    expect_true(sync$peak_detection$completed)
    expect_true(any(grepl("out of range or empty", e$notes)))
  })
  # tab 3: a drift without peaks cannot be auto-smoothed; then manual points, applied only with the button
  shiny::isolate(sync$baseline$corrected_data <- data.frame(Time = tt, Original_Signal = tt, Corrected_Signal = tt * 5))
  e$notes <- character(0)
  shiny::testServer(e$smoothing_server, args = args, {
    session$setInputs(signal_smoothing_method = "tri", deriv_smoothing_method = "tri", basic_auto_smoothing = TRUE,
                      start_smooth_pts = 7, start_smooth_passes = 1, smoothing_pts = 3, smoothing_passes = 3, apply_smoothing = 1)
    expect_false(isTRUE(sync$smoothing$completed))
    expect_null(sync$smoothing$params)
    expect_true(any(grepl("could not be estimated automatically", e$notes)))
    session$setInputs(basic_auto_smoothing = FALSE, apply_smoothing = 2)
    expect_true(sync$smoothing$completed)
    expect_equal(sync$smoothing$params$ma_pts, 3)
    session$setInputs(smoothing_pts = 9)
    expect_equal(sync$smoothing$params$ma_pts, 3)
  })
})

test_that("Tab 4 peak filter boxes: any value of 0 or more is accepted, the range is a guide from heights above the peak's own baseline; same z-score grid in every mode (M19, M20, M22)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env("server_modules/tab4_peak_detect_server.R")
  tt <- seq(0, 10, by = 0.005)
  d <- data.frame(Time = tt, Signal = 1000 + 5 * tt + 400 * exp(-((tt - 3)^2) / 0.005) + 40 * exp(-((tt - 7)^2) / 0.005))
  r <- suppressWarnings(suppressMessages({ out <- NULL; invisible(capture.output(out <- chrom_detect(d, plotset = "none", rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))); out }))
  rg <- e$peak_filter_ranges(r)
  expect_true(all(rg$ht > 30 & rg$ht < 420))   # not the raw signal at the apex (> 1000)
  expect_equal(rg$sn, range(r$results$Peak_Extents$sn_ratio))
  grid <- list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005), 0)
  expect_equal(e$detect_zscore_pars(), grid)
  expect_equal(e$detect_zscore_pars(NA, NA, NA), grid)
  mod <- function(id) shiny::moduleServer(id, function(input, output, session) {
    ok <- e$register_range_check(input, output, session, "x", min_val = 0, max_val = NA, hint_range = function() c(5, 50),
                                 i18n_r = function() list(t = function(s) s), label_text = "X", allow_na = TRUE)
    req_ok <- e$register_range_check(input, output, session, "y", min_val = 1, max_val = 10,
                                     i18n_r = function() list(t = function(s) s), label_text = "Y")
  })
  shiny::testServer(mod, {
    for (v in list(0, 3, 1000, NA)) { session$setInputs(x = v); expect_true(ok()) }
    session$setInputs(x = -1); expect_false(ok())
    session$setInputs(x = 1000); expect_match(paste(as.character(output$x_badge$html)), "5\u201350")
    session$setInputs(y = 5); session$setInputs(y = NA); session$elapse(1000)
    expect_false(req_ok()); expect_true(any(grepl("Y: Enter a value.", e$notes, fixed = TRUE)))
  })
})

test_that("Method files: the version is saved; 1.0.0 files load FastChrom off; files without known settings are refused; the detection text names the methods (L-V100, L-JSON, L-INFOAPP)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env("server_modules/settings_server.R")
  old <- list(smooth = list(signal_method = "None", deriv_method = "rect"), pdet = list(enable_fast_chrom = list(value = TRUE)))
  fx <- e$legacy_method_fix(old)
  expect_true(isTRUE(attr(fx, "legacy")))
  expect_false(fx$pdet$enable_fast_chrom$value)
  expect_identical(fx$smooth$signal_method, "tri")
  expect_setequal(attr(fx, "legacy_changed"), c("pdet", "smooth"))  # the note is shown only when these are loaded
  new <- c(list(lcqc_version = "1.0.2"), old)
  expect_identical(e$legacy_method_fix(new), new)
  expect_identical(e$modules_in_file(list(pdet = 5, bline = "abc", foo = 1), c("bline", "pdet")), character(0))
  expect_identical(e$modules_in_file(list(smooth = list(signal_method = "rect")), c("bline", "smooth")), "smooth")
  expect_true("lcqc_version" %in% names(e$get_current_settings(list(), list(t = identity))))
  tl <- function(x) e$translate_info_line(x, list(t = function(s) s))
  expect_identical(tl("A signal amplitude threshold was set at 1e+05 manually."), "A signal amplitude threshold was set at 100000 manually.")
  expect_identical(lcqc:::.info_num(c(-6.82123e-12, 1e5)), c("-6.82e-12", "100000"))  # tiny values stay short
  expect_identical(e$extract_numbers("(-6.82e-12, 2.5e+03)"), c("-6.82e-12", "2500"))
  expect_match(tl("The chromatogram signal was smoothed using method: Savitzky-Golay (quadratic) ('sg_quad') with 7 points and 1 passes (set manually)."),
               "method: Savitzky-Golay (Quadratic) with 7", fixed = TRUE)
  expect_match(tl("Inferior and superior first- (-4.23, 4.23) and second- (-52.7, 52.7) derivative thresholds were determined via the Vaz et al. (2016) ('vaz') method."),
               "via the Vaz et al. (2016) method.", fixed = TRUE)
  ru <- list(t = function(s) if (s == "Dead time was not determined/provided.") "RU" else s)
  expect_identical(e$translate_info_line("Dead time was not determined/provided.", ru), "RU")
})
