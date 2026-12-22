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

# =============================================================================
# TAB 4: TARGET NUMBER OF PEAKS (detection mode, settings, notices)
# =============================================================================

test_that("Target mode sends the default detection settings, no filters and the target; Manual mode sends the tab's settings and no target (A2)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env("server_modules/tab4_peak_detect_server.R")
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  # Target: the hidden Manual settings (a manual threshold, filters, sensitivities) are not used
  inp <- list(pdet_mode = "target", target_npeaks = 7, target_by = "height", use_manual_amp_thres = TRUE, manual_amp_thres = NA,
              sens_fd = 50, det_bunch = FALSE, rej_ht = 100, rej_sn = 10, rej_logic_pre = "AND")
  tp <- e$detect_mode_params(inp, cfg)
  expect_identical(tp$amp_thres, "zscore")
  expect_equal(tp$ampfrac, 0.05)
  expect_equal(tp$sens, c(2, 1, 3))
  expect_true(tp$det_bunch)
  expect_identical(tp$der_thres, c("ncore", "iqr"))
  expect_identical(tp$rej, c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_))
  expect_identical(tp$rej_logic, c("OR", "OR"))
  expect_equal(tp$zscore_pars, e$detect_zscore_pars(1, 3, 0))
  expect_identical(tp$npeaks, 7L)
  expect_identical(tp$npeaks_by, "height")
  expect_true(tp$tp_escalate)
  expect_identical(e$detect_mode_params(modifyList(inp, list(target_by = NULL)), cfg)$npeaks_by, "area")
  # Manual (also when the mode input is not rendered yet): the tab's settings, no target
  man <- list(use_manual_amp_thres = FALSE, amp_thres_method = "zscore", sens_fd = 4, sens_sd = 1, sens_amp = 5, det_bunch = FALSE,
              der_thres_method1 = "vaz", der_thres_method2 = "sd", rej_ht = 100, rej_wd = 0, rej_logic_pre = "AND", rej_logic_post = "OR",
              amp_thres_pars_zscore_lag = 2, amp_thres_pars_zscore_thres = 4, amp_thres_pars_zscore_sens = 0.5)
  for (m in list(man, c(man, pdet_mode = "manual"))) {
    mp <- e$detect_mode_params(m, cfg)
    expect_true(is.na(mp$npeaks))
    expect_null(mp$npeaks_by)
    expect_equal(mp$sens, c(4, 1, 5))
    expect_false(mp$det_bunch)
    expect_identical(mp$der_thres, c("vaz", "sd"))
    expect_identical(mp$rej, c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = 100))
    expect_identical(mp$rej_logic, c("AND", "OR"))
    expect_equal(mp$zscore_pars, e$detect_zscore_pars(2, 4, 0.5))
  }
  mp <- e$detect_mode_params(list(use_manual_amp_thres = TRUE, manual_amp_thres = 12, amp_thres_method = "quant", sens_fd = 2, sens_sd = 1, sens_amp = 7), cfg)
  expect_equal(mp$amp_thres, 12)
  expect_equal(mp$sens, c(2, 1, 3))
  expect_equal(mp$zscore_pars, e$detect_zscore_pars(1, 3, 0))
})

test_that("Target mode: Apply is gated by the target only; the run gets the target, keeps no filter guide and gives its notices; the candidate table is shown (A2)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("plotly", "DT")) skip_if_not_installed(p)
  suppressPackageStartupMessages({ library(plotly); library(DT); library(shinyjs) })
  e <- detect_app_env("server_modules/tab4_peak_detect_server.R")
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  tt <- seq(0, 10, by = 0.01)
  sync <- detect_app_sync(data.frame(Time = tt, Signal = 100 * exp(-((tt - 4)^2) / 0.02)))
  # chrom_detect() stands in: two peaks; with a target, fewer than it after the repeated detection
  calls <- list()
  pe <- data.frame(peak = 1:2, ptype = "B", rt_finmax = c(4, 7), ind_finmax = c(401, 701), sn_ratio = c(50, 20), pk_ht = c(100, 40),
                   inf_wd = c(10, 10), top_pa = c(5, 2))
  info <- paste("Target peaks: the detection found only 2 candidate peaks above the detection floor, fewer than the target of 5, so detection was repeated with peak bunching switched off and sensitivity values of 1, 2 and 6.",
                "Target peaks: the repeated detection, with 2 candidate peaks above the detection floor, was used.",
                "Target peaks: only 2 candidate peaks were found, fewer than the target of 5, so all of them were kept.", sep = "\n")
  cand <- data.frame(cand = 1:3, rt = c(4, 7, 8), ptype = "B", own_area = c(5, 2, 0.01), own_height = c(100, 40, 0.2), own_sn = c(50, 20, 1),
                     score_pct = c(100, 40, 0.2), rank = c(1, 2, NA), status = c("kept", "kept", "not_eligible"),
                     reason = c(NA, NA, "below S/N floor"), merged_into = NA)
  e$chrom_detect_call <- function(params) {
    calls[[length(calls) + 1]] <<- params
    list(results = list(Peak_Extents = pe, information = info,
                        Target_Peaks = if (!is.na(params$npeaks)) list(summary = list(), candidates = cand, runs = data.frame())),
         plots = list())
  }
  shiny::testServer(e$peak_detect_server, args = list(sync = sync, main_input = list(), config = cfg, i18n = list(t = function(x) x)), {
    # Target: valid with a blank manual threshold, no amplitude method and an out-of-range (hidden) sensitivity
    session$setInputs(pdet_mode = "target", target_npeaks = 5, target_by = "area", mpts_signal = 3, mpts_deriv = 3,
                      apex_pars_liftoff = 0, apex_pars_touchdown = 0.1, crosspts_signal = 2, crosspts_deriv = 2,
                      use_manual_amp_thres = TRUE, manual_amp_thres = NA, amp_thres_method = character(0), sens_fd = 50, sens_sd = 1,
                      enable_fast_chrom = FALSE, sn_win = 5)
    expect_true(peak_detect_inputs_valid())
    expect_false(amp_method_missing())
    for (n in list(0, 21, 2.5, NA)) { session$setInputs(target_npeaks = n); expect_false(peak_detect_inputs_valid(), info = n) }
    e$notes <- character(0)
    session$setInputs(apply_peak_detection = 1)   # blocked: the target is not valid
    expect_true(any(grepl("Target number of peaks: enter a whole number from 1 to 20.", e$notes, fixed = TRUE)))
    session$setInputs(target_npeaks = 5)
    expect_match(paste(as.character(output$amp_thres_method_text$html)), "target number of peaks (5, ranked by area)", fixed = TRUE)
    expect_false(grepl("bunching", paste(as.character(output$det_bunch_text$html), collapse = ""), fixed = TRUE))
    n0 <- length(calls); e$notes <- character(0)
    session$setInputs(apply_peak_detection = 2)
    expect_gt(length(calls), n0)
    p <- calls[[length(calls)]]
    expect_identical(p$npeaks, 5L); expect_identical(p$npeaks_by, "area"); expect_true(p$tp_escalate)
    expect_equal(p$sens, c(2, 1, 3)); expect_identical(p$amp_thres, "zscore"); expect_true(all(is.na(p$rej)))
    expect_false("pnms" %in% names(p))
    expect_null(unfiltered_ranges())   # no filter guide ranges from the largest peaks only
    expect_true(any(grepl("only 2 peaks were found, fewer than the target of 5, even with detection repeated", e$notes, fixed = TRUE)))
    expect_false(is.null(sync$peak_detection$outputs$results$Target_Peaks))
    tbl <- output$target_table
    expect_match(tbl, "Ranking area", fixed = TRUE)      # (the rows are sent separately: the colours by status are set)
    expect_match(tbl, "value == \\\"Not ranked\\\"", fixed = TRUE)
    expect_match(tbl, "DTWidget.formatRound", fixed = TRUE)   # numbers sent as numbers, rounded in the table
    # Manual: the hidden Manual settings count again
    session$setInputs(pdet_mode = "manual")
    expect_false(peak_detect_inputs_valid())
    session$setInputs(use_manual_amp_thres = FALSE, amp_thres_method = "zscore", sens_fd = 2, sens_amp = 3, amp_thres_pars_zscore_lag = 1,
                      amp_thres_pars_zscore_thres = 3, amp_thres_pars_zscore_sens = 0, rej_sn = NA, rej_ht = NA, rej_wd = NA, rej_pa = NA,
                      det_bunch = TRUE, der_thres_method1 = "ncore", der_thres_method2 = "iqr", rej_logic_pre = "OR", rej_logic_post = "OR")
    expect_true(peak_detect_inputs_valid())
    e$notes <- character(0)
    session$setInputs(apply_peak_detection = 3)
    p <- calls[[length(calls)]]
    expect_true(is.na(p$npeaks)); expect_null(p$npeaks_by); expect_null(p$tp_escalate)
    expect_false(is.null(unfiltered_ranges()))
    expect_false(any(grepl("Target number of peaks", e$notes, fixed = TRUE)))
  })
})

test_that("Target-mode notices and the candidate table follow the information text and the candidates (A2)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env("server_modules/tab4_peak_detect_server.R")
  s3 <- "Target peaks: only 3 candidate peaks were found, fewer than the target of 5, so all of them were kept."
  s11 <- paste("Target peaks: the detection found only 3 candidate peaks above the detection floor, fewer than the target of 5, so detection was repeated with peak bunching switched off and sensitivity values of 1, 2 and 6.",
               "Target peaks: the repeated detection, with 5 candidate peaks above the detection floor, was used.", sep = "\n")
  s4 <- "Target peaks: the smallest kept peak (at 4.5) and the largest removed candidate (at 6.1) are of similar size (ratio 0.9); check the result, or use Manual Peak Filtering."
  w <- function(info, n_kept, npeaks = 5) e$target_run_warnings(info, n_kept, npeaks)
  expect_length(w("Target peaks: the heights, areas and S/N ratios in the peak table are measured again from the baseline of each peak's group, so their order can differ from the ranking order.", 5), 0)
  expect_match(w(s3, 3), "^Target number of peaks: only 3 peaks were found, fewer than the target of 5\\. All")
  expect_match(w(paste(s11, s3, sep = "\n"), 3), "even with detection repeated at higher sensitivity", fixed = TRUE)
  expect_length(w(s11, 5), 0)                      # the repeated detection reached the target
  expect_length(w(paste(s11, s4, sep = "\n"), 5), 1)
  expect_match(w(s4, 5), "of similar size", fixed = TRUE)
  expect_length(w(s3, 3, NA), 0)                   # Manual mode
  cand <- data.frame(cand = 1:4, rt = c(1.234567, 2, 3, NA), ptype = c("B", "F", "S", "B"), own_area = c(1234.5, 10, NA, 1), own_height = 1,
                     own_sn = c(55.55, 3, 1, NA), score_pct = c(100, 0.81, NA, 0.1), rank = c(1, 2, NA, NA),
                     status = c("kept", "merged", "not_eligible", "no_bounds"), reason = c(NA, "", "< 5 points", NA), merged_into = c(NA, 1, NA, NA))
  d <- e$target_candidates_display(cand, function(x) paste0("<", x, ">"))
  expect_identical(colnames(d), names(e$target_candidate_headers))
  # the measured values stay numbers, so that the table sorts them as numbers whatever the decimal mark of the language
  # (rounded in the table itself)
  expect_identical(d$rt, c(1.234567, 2, 3, NA))
  expect_identical(d$own_area, c(1234.5, 10, NA, 1))
  expect_identical(d$own_sn, c(55.55, 3, 1, NA))
  expect_identical(d$score_pct, c(100, 0.81, NA, 0.1))
  expect_identical(e$target_candidate_digits, c(rt = 3, own_area = 2, own_height = 2, own_sn = 1, score_pct = 1))
  expect_identical(d$status, c("<Kept>", "<Merged>", "<Not ranked>", "<No start or end>"))
  expect_identical(d$reason, c("-", "-", "<< 5 points>", "-"))
  expect_identical(d$merged_into, c("-", "1", "-", "-"))
  expect_identical(d$rank, c("1", "2", "-", "-"))
})

test_that("The detection mode, target number of peaks and ranking measure are saved and loaded; older files load Manual, 5 and area (A1)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env("server_modules/settings_server.R")
  got <- list()
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) { got[[inputId]] <<- value; invisible() }
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL) { got[[inputId]] <<- selected; invisible() }
  e$updateCheckboxInput <- function(session, inputId, label = NULL, value = NULL) { got[[inputId]] <<- value; invisible() }
  cfg <- e$get_current_settings(list(`peak_detect-pdet_mode` = "target", `peak_detect-target_npeaks` = 7, `peak_detect-target_by` = "height"),
                                list(t = identity))
  js <- tempfile(fileext = ".json"); on.exit(unlink(js))
  jsonlite::write_json(cfg, js, pretty = TRUE, auto_unbox = TRUE)
  back <- jsonlite::read_json(js)
  expect_identical(back$pdet$mode$selected, "target")
  expect_equal(back$pdet$target_n$value, 7)
  expect_identical(back$pdet$target_by$selected, "height")
  expect_no_warning(e$update_pdet_inputs(NULL, back, NULL))
  expect_identical(got[["peak_detect-pdet_mode"]], "target")
  expect_equal(got[["peak_detect-target_npeaks"]], 7)
  expect_identical(got[["peak_detect-target_by"]], "height")
  # nothing set: the defaults are saved
  dflt <- e$get_current_settings(list(), list(t = identity))$pdet
  expect_identical(c(dflt$mode$selected, dflt$target_by$selected), c("manual", "area"))
  expect_equal(dflt$target_n$value, 5)
  # a file of an earlier version (no mode, target or ranking measure), or with unknown values: Manual, 5, area
  old <- back; old$pdet$mode <- NULL; old$pdet$target_n <- NULL; old$pdet$target_by <- NULL
  bad <- back; bad$pdet$mode$selected <- "auto"; bad$pdet$target_n$value <- "NA"; bad$pdet$target_by$selected <- list()
  for (f in list(old, bad)) {
    got <- list()
    expect_no_warning(e$update_pdet_inputs(NULL, f, NULL))
    expect_identical(got[["peak_detect-pdet_mode"]], "manual")
    expect_equal(got[["peak_detect-target_npeaks"]], 5)
    expect_identical(got[["peak_detect-target_by"]], "area")
  }
})

test_that("Method files: the peak-to-valley pairs, the reference peak and the S/N, N/m and RRT report metrics are saved and loaded; older files load them off", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- detect_app_env("server_modules/settings_server.R")
  got <- list()
  rec <- function(session, inputId, label = NULL, value = NULL, selected = NULL, ...) { got[inputId] <<- list(if (is.null(selected)) value else selected); invisible() }
  for (fn in c("updateCheckboxInput", "updateTextInput", "updateTextAreaInput", "updateSelectInput", "updateNumericInput", "updateSliderInput")) assign(fn, rec, envir = e)
  inp <- list(`performance-pv_peaks1_manual` = "2,4", `performance-pv_peaks2_manual` = "3,5", `performance-auto_crit_width_pv` = FALSE,
              `performance-pv_crit_w` = 7, `performance-retf_ref` = "3",
              `rep-metric_SN` = TRUE, `rep-metric_NM` = TRUE, `rep-metric_RRT` = TRUE,
              `rep-spec_SN` = ">10", `rep-spec_NM` = ">50000", `rep-spec_RRT` = "0.9-1.1")
  cfg <- e$get_current_settings(inp, list(t = identity))
  js <- tempfile(fileext = ".json"); on.exit(unlink(js))
  jsonlite::write_json(cfg, js, pretty = TRUE, auto_unbox = TRUE)
  back <- jsonlite::read_json(js)
  expect_identical(back$perf$pv$peaks1_manual$value, "2,4"); expect_identical(back$perf$retf$ref$selected, "3")
  expect_no_warning(e$update_perf_inputs(NULL, back, NULL))
  expect_no_warning(e$update_rpr_inputs(NULL, back, NULL))
  expect_identical(got[["performance-pv_peaks1_manual"]], "2,4"); expect_identical(got[["performance-pv_peaks2_manual"]], "3,5")
  expect_false(got[["performance-auto_crit_width_pv"]]); expect_equal(got[["performance-pv_crit_w"]], 7)
  expect_identical(got[["performance-retf_ref"]], "3")
  for (m in c("SN", "NM", "RRT")) expect_true(got[[paste0("rep-metric_", m)]], info = m)
  expect_identical(c(got[["rep-spec_SN"]], got[["rep-spec_NM"]], got[["rep-spec_RRT"]]), c(">10", ">50000", "0.9-1.1"))
  # the defaults: no reference peak, automatic critical width, the three metrics off without a specification
  dflt <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  expect_identical(dflt$perf$retf$ref$selected, "none")
  expect_true(dflt$perf$pv$manual_crit_pv$value)
  for (m in c("SN", "NM", "RRT")) { expect_false(dflt$rpr[[paste0("metric_", m)]]); expect_identical(dflt$rpr[[paste0("spec_", m)]], "") }
  # a file saved before these settings existed: they load off, with the defaults
  old <- back
  old$perf$pv <- NULL; old$perf$retf$ref <- NULL
  old$rpr[c("metric_SN", "metric_NM", "metric_RRT", "spec_SN", "spec_NM", "spec_RRT")] <- NULL
  got <- list()
  expect_no_warning(e$update_perf_inputs(NULL, old, NULL))
  expect_no_warning(e$update_rpr_inputs(NULL, old, NULL))
  expect_identical(got[["performance-retf_ref"]], "none")
  expect_identical(got[["performance-pv_peaks1_manual"]], "all")
  expect_true(got[["performance-auto_crit_width_pv"]]); expect_equal(got[["performance-pv_crit_w"]], 5)
  for (m in c("SN", "NM", "RRT")) { expect_false(got[[paste0("rep-metric_", m)]], info = m); expect_identical(got[[paste0("rep-spec_", m)]], "", info = m) }
  # the reference peak is handed to tab 8 when it is open (it is selected once it is one of the peaks)
  handed <- NULL
  sess <- list(userData = list2env(list(perf_set_retf_ref = function(v) handed <<- v)))
  got <- list()
  e$update_perf_inputs(sess, back, NULL)
  expect_identical(handed, "3"); expect_null(got[["performance-retf_ref"]])
})
