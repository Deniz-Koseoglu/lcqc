# test-shiny-functional.R
# Functional tests for LCQC Shiny app
# Pattern adapted from supeRcrit package

# =============================================================================
# EXAMPLE DATA TESTS
# =============================================================================

test_that("example.csv exists and is valid", {
  example_path <- system.file("extdata", "example.csv", package = "lcqc")
  expect_true(file.exists(example_path),
              info = "example.csv should exist in extdata")

  data <- read.csv(example_path, stringsAsFactors = FALSE)
  expect_true(nrow(data) > 0, info = "example.csv should have rows")
  expect_true(ncol(data) >= 2, info = "example.csv should have at least 2 columns (time, intensity)")
})

test_that("simlc example data files exist and are valid", {
  for (i in 1:7) {
    filename <- sprintf("simlc%d.csv", i)
    example_path <- system.file("extdata", filename, package = "lcqc")

    if (file.exists(example_path)) {
      data <- read.csv(example_path, stringsAsFactors = FALSE)
      expect_true(nrow(data) > 0,
                  info = sprintf("%s should have rows", filename))
      expect_true(ncol(data) >= 2,
                  info = sprintf("%s should have at least 2 columns", filename))
    }
  }
})

test_that("exlc example data files exist and are valid", {
  for (i in 1:11) {
    filename <- sprintf("exlc%d.csv", i)
    example_path <- system.file("extdata", filename, package = "lcqc")

    if (file.exists(example_path)) {
      data <- read.csv(example_path, stringsAsFactors = FALSE)
      expect_true(nrow(data) > 0,
                  info = sprintf("%s should have rows", filename))
      expect_true(ncol(data) >= 2,
                  info = sprintf("%s should have at least 2 columns", filename))
    }
  }
})

test_that("Shimadzu format example files exist", {
  # Test LC shimadzu files
  for (i in 1:4) {
    filename <- sprintf("exlc_shim%d.txt", i)
    example_path <- system.file("extdata", filename, package = "lcqc")
    if (file.exists(example_path)) {
      content <- readLines(example_path, n = 10, warn = FALSE)
      expect_true(length(content) > 0,
                  info = sprintf("%s should have content", filename))
    }
  }

  # Test GC-MS shimadzu files
  for (i in 1:4) {
    filename <- sprintf("exgcms_shim%d.txt", i)
    example_path <- system.file("extdata", filename, package = "lcqc")
    if (file.exists(example_path)) {
      content <- readLines(example_path, n = 10, warn = FALSE)
      expect_true(length(content) > 0,
                  info = sprintf("%s should have content", filename))
    }
  }
})

# =============================================================================
# CONFIG FILE TESTS
# =============================================================================

test_that("default_settings.json exists and is valid JSON", {
  config_path <- system.file("shiny-app", "config", "default_settings.json", package = "lcqc")

  # Fallback for development

if (config_path == "" || !file.exists(config_path)) {
    skip("Config file not found (development mode)")
  }

  expect_true(file.exists(config_path),
              info = "default_settings.json should exist")

  config <- jsonlite::read_json(config_path)
  expect_true(is.list(config), info = "Config should parse as a list")

  # Check for expected sections
  expect_true("dimp" %in% names(config), info = "Config should have 'dimp' section")
  expect_true("bline" %in% names(config), info = "Config should have 'bline' section")
  expect_true("smooth" %in% names(config), info = "Config should have 'smooth' section")
  expect_true("pdet" %in% names(config), info = "Config should have 'pdet' section")
  expect_true("integ" %in% names(config), info = "Config should have 'integ' section")
  expect_true("dconv" %in% names(config), info = "Config should have 'dconv' section")
  expect_true("psym" %in% names(config), info = "Config should have 'psym' section")
  expect_true("perf" %in% names(config), info = "Config should have 'perf' section")
  expect_true("rpr" %in% names(config), info = "Config should have 'rpr' section")
})

# =============================================================================
# I18N TRANSLATION FILE TESTS
# =============================================================================

test_that("translation JSON files exist and are valid", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  i18n_dir <- file.path(shiny_app_dir, "www", "i18n")
  if (!dir.exists(i18n_dir)) {
    skip("i18n directory not found")
  }

  # List all JSON files
  json_files <- list.files(i18n_dir, pattern = "\\.json$", full.names = TRUE)
  expect_true(length(json_files) > 0, info = "Should have translation JSON files")

  # Check each file is valid JSON
  for (file_path in json_files) {
    tryCatch({
      json_data <- jsonlite::read_json(file_path, simplifyVector = FALSE)
      expect_true(is.list(json_data),
                  info = sprintf("%s should parse as list", basename(file_path)))
    }, error = function(e) {
      fail(sprintf("Invalid JSON in %s: %s", basename(file_path), e$message))
    })
  }
})

test_that("main translation.json has expected structure", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  translation_path <- file.path(shiny_app_dir, "www", "i18n", "translation.json")
  if (!file.exists(translation_path)) {
    skip("translation.json not found")
  }

  json_data <- jsonlite::read_json(translation_path, simplifyVector = FALSE)

  # Check for languages list
  expect_true("languages" %in% names(json_data) || "translation" %in% names(json_data),
              info = "Should have 'languages' or 'translation' key")
})

# =============================================================================
# HELP MARKDOWN FILES TESTS
# =============================================================================

test_that("help markdown files exist for each tab", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  help_dir <- file.path(shiny_app_dir, "help_mds")
  if (!dir.exists(help_dir)) {
    skip("help_mds directory not found")
  }

  # Check for help files for tabs 1-9
  for (tab in 1:9) {
    en_file <- file.path(help_dir, sprintf("tab%d_help_en.md", tab))
    if (file.exists(en_file)) {
      content <- readLines(en_file, warn = FALSE)
      expect_true(length(content) > 0,
                  info = sprintf("tab%d_help_en.md should have content", tab))
    }
  }
})

# =============================================================================
# PACKAGE FUNCTION INTEGRATION TESTS
# =============================================================================

test_that("lcqc package functions work with example data", {
  skip_if_not_installed("lcqc")

  example_path <- system.file("extdata", "example.csv", package = "lcqc")
  if (example_path == "" || !file.exists(example_path)) {
    skip("Example data not found")
  }

  data <- read.csv(example_path, stringsAsFactors = FALSE)

  # Test basic data structure
  expect_true(nrow(data) > 0)
  expect_true(ncol(data) >= 2)
})

test_that("baseline correction functions are available", {
  skip_if_not_installed("lcqc")

  # Check that baseline correction functions exist
  expect_true(exists("fastchrom_bline", where = asNamespace("lcqc")) ||
              exists("chrom_bline", where = asNamespace("lcqc")),
              info = "Baseline correction function should exist")
})

test_that("peak detection functions are available", {
  skip_if_not_installed("lcqc")

  # Check that peak detection functions exist
  expect_true(exists("chrom_detect", where = asNamespace("lcqc")) ||
              exists("find_peaks", where = asNamespace("lcqc")),
              info = "Peak detection function should exist")
})

test_that("smoothing functions are available", {
  skip_if_not_installed("lcqc")

  # Check that smoothing functions exist
  expect_true(exists("chrom_smooth", where = asNamespace("lcqc")),
              info = "Smoothing function should exist")
})

test_that("integration functions are available", {
  skip_if_not_installed("lcqc")

  # Check that integration-related functions exist
  expect_true(exists("chrom_icf", where = asNamespace("lcqc")) ||
              exists("chrom_skim", where = asNamespace("lcqc")),
              info = "Integration function should exist")
})

test_that("peak symmetry functions are available", {
  skip_if_not_installed("lcqc")

  # Check that asymmetry functions exist
  expect_true(exists("chrom_asym", where = asNamespace("lcqc")),
              info = "Peak symmetry function should exist")
})

test_that("resolution functions are available", {
  skip_if_not_installed("lcqc")

  # Check that resolution functions exist
  expect_true(exists("chrom_res", where = asNamespace("lcqc")),
              info = "Resolution function should exist")
})

test_that("theoretical plates functions are available", {
  skip_if_not_installed("lcqc")

  # Check that theoretical plates functions exist
  expect_true(exists("chrom_tplate", where = asNamespace("lcqc")),
              info = "Theoretical plates function should exist")
})

# =============================================================================
# CSS AND STYLE FILE TESTS
# =============================================================================

test_that("main style.css exists", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  css_path <- file.path(shiny_app_dir, "www", "style.css")
  if (file.exists(css_path)) {
    content <- readLines(css_path, warn = FALSE)
    expect_true(length(content) > 0, info = "style.css should have content")
  }
})

# =============================================================================
# INTRO TOUR TESTS
# =============================================================================

test_that("intro files define expected functions", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")

  local_env <- new.env()
  load_module_dependencies(local_env)

  # Test general intro
  general_intro_path <- file.path(shiny_app_dir, "intro", "general_intro.R")
  if (file.exists(general_intro_path)) {
    expect_no_error(source(general_intro_path, local = local_env))
    expect_true(exists("intro_steps_general", envir = local_env),
                info = "general_intro.R should define intro_steps_general")
  }

  # Test tab intros
  for (tab in 1:9) {
    intro_path <- file.path(shiny_app_dir, "intro", sprintf("tab%d_intro.R", tab))
    if (file.exists(intro_path)) {
      tab_env <- new.env(parent = local_env)
      expect_no_error(source(intro_path, local = tab_env))
      expect_true(
        exists(sprintf("intro_steps_current_tab%d", tab), envir = tab_env),
        info = sprintf("tab%d_intro.R should define intro_steps_current_tab%d", tab, tab)
      )
    }
  }
})

# =============================================================================
# TABS 5 AND 8 (shiny::testServer, no browser)
# =============================================================================

# The app's utilities and one tab module, evaluated without their source() lines, with a stand-in for the
# notifications and for the browser (update*Input() values are sent back by fn_echo()). The module comes first, as
# in app.R, so a utility replaces a module function of the same name as it does in the app.
fn_module_env <- function(module_file) {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "ggplot2")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(ggplot2) }))
  e <- new.env(parent = globalenv())
  for (f in c(module_file, "utils/lcqc_adapter.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/info_translator.R",
              "utils/tag_utils.R", "utils/range_badges.R", "utils/peak_picker_modal.R", "utils/peak_indices_badge.R",
              "utils/empty_state.R", "utils/input_help.R", "utils/help_buttons.R")) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list()
  e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$updateTextInput <- function(session, inputId, label = NULL, value = NULL, ...) { if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value); invisible() }
  e
}
fn_echo <- function(e, session) {
  for (k in 1:10) { session$flushReact(); if (!length(e$queue)) break
    q <- e$queue; e$queue <- list(); vals <- list(); for (it in q) vals[[it$id]] <- it$value; do.call(session$setInputs, vals) }
}
fn_args <- function() {
  rv <- shiny::reactiveValues
  list(sync = rv(infile = rv(completed = TRUE), peak_detection = rv(outputs = NULL, completed = FALSE, excluded_peaks = integer(0)),
                 integration = rv(outputs = NULL, completed = FALSE), deconvolution = rv(completed = FALSE),
                 symmetry = rv(completed = FALSE), metrics = rv(completed = FALSE)),
       config = jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json")), i18n = list(t = function(x, ...) x))
}
fn_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
# Five peaks: 1 | 2+3 (two equal fused peaks) | 4+5
fn_detect <- function() {
  g <- function(t, tr, s, H) H * exp(-(t - tr)^2 / (2 * s^2))
  set.seed(3); tt <- seq(0, 10, 0.004)
  df <- data.frame(Time = tt, Signal = g(tt, 1, .04, 60) + g(tt, 4, .06, 100) + g(tt, 4.2, .06, 100) + g(tt, 7, .08, 200) + g(tt, 7.3, .04, 15) + rnorm(length(tt), 0, .003))
  det <- fn_q(lcqc::chrom_detect(df, plotset = "none"))
  skip_if(!identical(as.numeric(det$results$Peak_Extents$group), c(1, 2, 2, 3, 3)), "unexpected peak groups")
  det
}

test_that("excluded peaks are only left out: kept neighbours keep their area and plates; plate flags and tables follow the results", {
  det <- fn_detect()
  e5 <- fn_module_env("server_modules/tab5_integration_server.R")
  a5 <- fn_args(); full <- NULL; excl <- NULL
  fn_q(shiny::testServer(e5$integration_server, args = a5, {
    session$setInputs(integration_method = "pdrop", auto_crit_width_int = TRUE, integration_skim = 10, integration_dyson = 10)
    a5$sync$peak_detection$outputs <- det; fn_echo(e5, session)
    session$setInputs(apply_integration = 1); full <<- a5$sync$integration$outputs
    a5$sync$peak_detection$excluded_peaks <- 2L; fn_echo(e5, session)
    session$setInputs(apply_integration = 2); excl <<- a5$sync$integration$outputs
  }))
  # (a fused neighbour of an excluded peak keeps the area it has with all peaks)
  expect_equal(excl$integ_res$peak, c(1, 3, 4, 5))
  expect_equal(excl$integ_res$pa, full$integ_res$pa[-2])
  expect_equal(excl$max_marks$peak, c(1, 3, 4, 5))
  # (the information, also written to the export, names the excluded peaks; the Summary shows its own note instead)
  expect_match(excl$information, "Peaks excluded manually (included in the counts above, left out of the results): 2.", fixed = TRUE)
  expect_false(grepl("Peaks excluded manually", e5$strip_excluded_info(excl$information)))
  e8 <-fn_module_env("server_modules/tab8_performance_metrics_server.R")
  a8 <- fn_args(); s <- a8$sync
  fn_q(shiny::testServer(e8$performance_metrics_server, args = a8, {
    session$setInputs(tplate_method = c("EP", "AH"), tplate_len = 120, tplate_dp = 5, tplate_show_widths = FALSE, auto_crit_width_tplate = TRUE,
                      tplate_deltap = 10, tplate_visc = 3, tplate_t0_mode = "peak", tplate_t0_peak_index = 1, tplate_imped_met = "univ")
    s$peak_detection$outputs <- det; fn_echo(e8, session)
    s$integration$outputs <- full; session$setInputs(apply_tplate = 1)
    ref <- s$metrics$tplate_outputs$results
    s$peak_detection$excluded_peaks <- 2L; fn_echo(e8, session)
    s$integration$outputs <- excl; session$setInputs(apply_tplate = 2)
    r <- s$metrics$tplate_outputs$results
    expect_equal(r$peak, c(1, 3, 4, 5))
    expect_equal(r$N_EP, ref$N_EP[-2]); expect_equal(r$N_AH, ref$N_AH[-2])
    # HETP and h shown to significant digits, Copy/CSV/Excel take the full values
    tbl <- output$tplate_results_table
    expect_match(tbl, "DTWidget.formatSignif(data, 3", fixed = TRUE)
    expect_match(tbl, "\"orthogonal\":\"export\"", fixed = TRUE)
    # each header sits over its own column (chrom_tplate gives HETP_EP, h_EP, HETP_AH, h_AH)
    w <- jsonlite::fromJSON(tbl, simplifyVector = FALSE)$x
    hdr <- regmatches(w$container, gregexpr("(?<=<th>)[^<]*(?=</th>)", w$container, perl = TRUE))[[1]]
    nms <- unlist(lapply(w$options$columnDefs, function(d) if (!is.null(d$name)) stats::setNames(d$name, unlist(d$targets))))
    expect_equal(unname(nms[as.character(seq_along(hdr) - 1)]),
                 sub("^E_Universal$", "E", sub("^(\\w+) \\((\\w+)\\)$", "\\1_\\2", sub("^Group ID$", "group", sub("^Peak ID$", "peak", hdr)))))
    # report flags: the methods of the results shown, set again by each calculation
    flags <- function() sort(grep("^is_", names(Filter(Negate(is.null), shiny::reactiveValuesToList(s$metrics))), value = TRUE))
    expect_equal(flags(), c("is_AH", "is_EP"))
    session$setInputs(tplate_method = "S5"); fn_echo(e8, session)
    expect_equal(flags(), c("is_AH", "is_EP"))
    session$setInputs(apply_tplate = 3); expect_equal(flags(), "is_S5")
    # plates with Area-Height are cleared by a new integration; others are kept
    session$setInputs(tplate_method = c("EP", "AH"), apply_tplate = 4)
    s$integration$outputs <- full; fn_echo(e8, session)
    expect_null(s$metrics$tplate_outputs); expect_equal(flags(), character(0))
  }))
})

test_that("peak pairs keep their order and repeats; viscosity fractions and a manual dead time must be valid", {
  e8 <- fn_module_env("server_modules/tab8_performance_metrics_server.R")
  expect_equal(e8$parse_peak_indices("2,3", 5, keep_order = TRUE), c(2L, 3L))
  expect_equal(e8$parse_peak_indices("5,4,4", 5, keep_order = TRUE), c(5L, 4L, 4L))
  expect_equal(e8$parse_peak_indices("5,4,4", 5), c(4L, 5L))
  det <- fn_detect()
  a8 <- fn_args(); s <- a8$sync
  fn_q(shiny::testServer(e8$performance_metrics_server, args = a8, {
    session$setInputs(res_method = "all", res_t0_mode = "peak", res_ks_peak_index = 1, auto_crit_width_res = TRUE,
                      sepf_t0_mode = "peak", sepf_ks_peak_index = 1, auto_crit_width_sepf = TRUE)
    s$peak_detection$outputs <- det; fn_echo(e8, session)
    session$setInputs(res_peaks1_manual = "2,3", res_peaks2_manual = "5,4", sepf_peaks1_manual = "2,2", sepf_peaks2_manual = "3,5")
    session$setInputs(apply_resolution = 1, apply_separation_factor = 1)
    expect_equal(as.numeric(s$metrics$res_outputs$results$id2), c(5, 4))
    expect_true("res_Wtan" %in% colnames(s$metrics$res_outputs$results))
    expect_true(all(c("USP", "FW") %in% tplate_choices()) && "Wtan" %in% res_choices())
    expect_equal(as.numeric(s$metrics$sepf_outputs$results$id1), c(2, 2))
    expect_equal(as.numeric(s$metrics$sepf_outputs$results$id2), c(3, 5))
    session$setInputs(visc_which_solv = c("meoh", "mecn"), visc_fractype = "vol", visc_temp = 25, frac_1 = 0.5, frac_2 = 0.3)
    expect_false(visc_inputs_valid())
    expect_match(paste(as.character(output$visc_total_badge$html), collapse = ""), "Fractions must sum to 1.", fixed = TRUE)
    session$setInputs(frac_2 = 0.5); expect_true(visc_inputs_valid())
    session$setInputs(res_t0_mode = "manual", res_ks_manual = 0); expect_false(res_inputs_valid())
    session$setInputs(res_ks_manual = 0.5); expect_true(res_inputs_valid())
  }))
})

test_that("a peak picker opened several times runs one Apply handler (single, report and paired pickers)", {
  e <- fn_module_env("server_modules/tab5_integration_server.R")
  e$showModal <- e$removeModal <- function(...) invisible()
  pk <- data.frame(peak = 1:3, rt_sigmax = 1:3, rt_finmax = 1:3, sn = 10, pa = 1, wd = 0.1)
  for (md in c("single", "report", "paired")) {
    n <- 0
    fn_q(shiny::testServer(function(input, output, session) {}, {
      for (k in 1:3) e$peak_picker_modal(session, input, output, i18n_r = function() list(t = function(x, ...) x), tablang = function() list(),
                                          ns = session$ns, title = "t", peak_data = pk, mode = md, picker_id_suffix = "x",
                                          on_apply = function(...) n <<- n + 1)
      session$setInputs(picker_sel_x = "1,2", picker_p1_x_1 = "1", picker_p2_x_1 = "2")
      session$setInputs(picker_apply_x = 1)
    }))
    expect_equal(n, 1, info = md)
  }
})

test_that("names already translated (tab 8 solvents, selected methods) are not translated again", {
  e <- fn_module_env("server_modules/tab8_performance_metrics_server.R")
  skip_if_not_installed("shiny.i18n")
  dir <- tempfile("i18n"); on.exit(unlink(dir, recursive = TRUE))
  fn_q(e$merge_translation_jsons(dir_path = file.path(shiny_app_dir, "www", "i18n"), output_filename = "translation.json", output_dir = dir))
  i18n <- shiny.i18n::Translator$new(translation_json_path = file.path(dir, "translation.json"))
  line <- "Dynamic viscosity was calculated for the mixture: meoh ('Methanol'), h2o ('Water') at 25 degC."
  for (lang in c("ru", "tr")) {
    i18n$set_translation_language(lang)
    solv <- i18n$t(c("Methanol", "Water"))
    ep <- i18n$t("European Pharmacopoeia (EP)")
    expect_no_warning(out <- e$translate_info(line, i18n, methods = list(visc_solvents = solv)))
    expect_match(out, paste(solv, collapse = ", "), fixed = TRUE)
    expect_no_warning(expect_equal(e$get_method_display_string(c(ep, "Full Width (FW)"), i18n),
                                   paste(ep, i18n$t("Full Width (FW)"), sep = ", ")))
    tan <- e$translate_info("No USP tangent width (NA) for peak(s) 2, 5 (no inflection point on one side); 7 (tangents that do not meet the baseline).", i18n)
    expect_false(grepl("No USP|inflection|baseline", tan))
    expect_match(tan, "2, 5 (", fixed = TRUE)
  }
})

# load_all() makes every package function visible, the installed app only the exported ones
test_that("the app uses lcqc objects that are not exported only as lcqc:::name", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  ns_file <- readLines(file.path(find.package("lcqc"), "NAMESPACE"), warn = FALSE)
  exported <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", ns_file, value = TRUE))
  internal <- setdiff(ls(asNamespace("lcqc"), all.names = TRUE), exported)
  defined <- used <- qualified <- character(0)
  for (f in list.files(shiny_app_dir, "\\.[Rr]$", recursive = TRUE, full.names = TRUE)) {
    p <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    p <- p[p$terminal, ]; p <- p[order(p$line1, p$col1), ]
    prev <- c("", utils::head(p$token, -1)); prev_text <- c("", "", utils::head(p$text, -2))
    defined <- c(defined, p$text[which(p$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN")) - 1], p$text[p$token == "SYMBOL_FORMALS"])
    sym <- p$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")
    used <- c(used, p$text[sym & !prev %in% c("'$'", "'@'", "NS_GET", "NS_GET_INT")])
    qualified <- c(qualified, p$text[sym & prev == "NS_GET" & prev_text == "lcqc"])
  }
  expect_identical(setdiff(intersect(used, internal), defined), character(0))
  expect_identical(setdiff(qualified, exported), character(0))
})

test_that("the information line of groups without a plausible deconvolution fit is translated, one peak in the singular", {
  e <- fn_module_env("server_modules/tab6_deconvolution_server.R")
  tr <- jsonlite::fromJSON(file.path(shiny_app_dir, "www", "i18n", "info_lines.json"), simplifyVector = FALSE)$translation
  ru <- list(t = function(s) { for (x in tr) if (identical(x$en, s)) return(x$ru); s })
  one <- "%1$s peak at retention times %2$s-%3$s"; many <- "%1$s peaks at retention times %2$s-%3$s"
  expect_false(identical(ru$t(one), one))
  line <- paste0("2 peak group(s) had no plausible model fit (a modelled peak had its maximum outside the peak or less than a tenth of its area) and were integrated by ",
                 "Perpendicular Drop: 3 peaks at retention times 1.585-2.296; 1 peak at retention times 2.485-2.922.")
  out <- e$translate_info_line(line, ru)
  expect_match(out, paste0(sprintf(ru$t(many), "3", "1.585", "2.296"), "; ", sprintf(ru$t(one), "1", "2.485", "2.922")), fixed = TRUE)
  expect_false(grepl("retention times", out, fixed = TRUE))
})

test_that("tab 5 shows the peak heights; tab 8 takes the height and retention time of a skimmed child above its skim for Area-Height plates", {
  det <- fn_detect()
  e5 <- fn_module_env("server_modules/tab5_integration_server.R")
  a5 <- fn_args(); gs <- NULL; tbl <- NULL
  fn_q(shiny::testServer(e5$integration_server, args = a5, {
    session$setInputs(integration_method = "gskim", auto_crit_width_int = TRUE, integration_skim = 10, integration_dyson = 1)
    a5$sync$peak_detection$outputs <- det; fn_echo(e5, session)
    session$setInputs(apply_integration = 1); gs <<- a5$sync$integration$outputs
    tbl <<- output$integration_results_table
  }))
  expect_match(tbl, "Peak Height", fixed = TRUE)
  ch <- which(gs$integ_res$integ_lb %in% "GT" | gs$integ_res$integ_rb %in% "GF")
  skip_if(!length(ch), "no Gaussian skim")
  e8 <- fn_module_env("server_modules/tab8_performance_metrics_server.R")
  a8 <- fn_args(); s <- a8$sync; r <- NULL
  fn_q(shiny::testServer(e8$performance_metrics_server, args = a8, {
    session$setInputs(tplate_method = "AH", tplate_len = 120, tplate_dp = 5, tplate_show_widths = FALSE, auto_crit_width_tplate = TRUE,
                      tplate_deltap = 10, tplate_visc = 3, tplate_t0_mode = "peak", tplate_t0_peak_index = 1, tplate_imped_met = "univ")
    s$peak_detection$outputs <- det; fn_echo(e8, session)
    s$integration$outputs <- gs; session$setInputs(apply_tplate = 1)
    r <<- s$metrics$tplate_outputs$results
  }))
  ir <- gs$integ_res
  want <- fn_q(lcqc::chrom_tplate(det, method = "AH", pa = ir$pa, ph = ir$pk_ht, prt = ir$acc_apex_rt, len = 120, dp = 5))$results$N_AH
  expect_equal(r$N_AH, want)
  expect_equal(r$N_AH[ch], 2*pi*(ir$acc_apex_rt[ch]*ir$pk_ht[ch]/ir$pa[ch])^2)
})

test_that("the tab 4 help explains the target number of peaks in all three languages; the default settings hold its settings (A5)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  heads <- c(en = "#### Target Number of Peaks (automatic mode)",
             ru = "#### \u0426\u0435\u043b\u0435\u0432\u043e\u0435 \u0447\u0438\u0441\u043b\u043e \u043f\u0438\u043a\u043e\u0432 (\u0430\u0432\u0442\u043e\u043c\u0430\u0442\u0438\u0447\u0435\u0441\u043a\u0438\u0439 \u0440\u0435\u0436\u0438\u043c)",
             tr = "#### Hedef Pik Say\u0131s\u0131 (otomatik mod)")
  mpf <- c(en = "Manual Peak Filtering also works on top of the",
           ru = "\u0420\u0443\u0447\u043d\u043e\u0439 \u043e\u0442\u0431\u043e\u0440 \u043f\u0438\u043a\u043e\u0432 \u0440\u0430\u0431\u043e\u0442\u0430\u0435\u0442 \u0438 \u043f\u043e\u0432\u0435\u0440\u0445 \u0440\u0435\u0436\u0438\u043c\u0430",
           tr = "Manuel Pik Filtreleme, **Hedef pik say\u0131s\u0131** modunun")
  for (lang in names(heads)) {
    txt <- readLines(file.path(shiny_app_dir, "help_mds", sprintf("tab4_help_%s.md", lang)), warn = FALSE, encoding = "UTF-8")
    h <- grep("^#### ", txt)
    i <- which(txt == heads[[lang]])
    expect_length(i, 1)
    # the first section of the Basic tab, before the amplitude threshold
    expect_identical(i, h[1], info = lang)
    sec <- paste(txt[i:(h[2] - 1)], collapse = " ")
    for (w in c("1-20|1\u201320", "Empower", "S/N", "3")) expect_match(sec, w, info = paste(lang, w))
    expect_true(any(grepl(mpf[[lang]], txt, fixed = TRUE)), info = lang)
  }
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  expect_identical(cfg$pdet$mode$selected, "manual")
  expect_equal(cfg$pdet$target_n$value, 5)
  expect_identical(cfg$pdet$target_by$selected, "area")
})

test_that("the sentences about the target number of peaks are translated with their values; none is taken for removed peaks (I1, I2)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- new.env(); sys.source(file.path(shiny_app_dir, "utils", "info_translator.R"), envir = e)
  rd <- function(f) jsonlite::fromJSON(file.path(shiny_app_dir, "www", "i18n", f))$translation
  info <- rd("info_lines.json"); merged <- rd("translation.json")
  # the pattern of the tab 4 notice about peaks removed without a start or end
  code <- readLines(file.path(shiny_app_dir, "server_modules", "tab4_peak_detect_server.R"), warn = FALSE, encoding = "UTF-8")
  rm_rx <- sub("^.*regexpr[(]\"(.*)\",\\s*$", "\\1", grep("(?<=Peaks removed", code, fixed = TRUE, value = TRUE))
  expect_length(rm_rx, 1)
  # values for each sentence (S1a, S1b, fused peaks of similar size, skimmed riders, S2, S3, S4, S5, S6 (a break), S6 (all of similar
  # size), S7, S8, S9, S10, S11 (bunching off; also more sensitive; the repeated run used; the first run used), S12, S13, and the
  # check of the number kept)
  vals <- list(c("5", "12", "1.02, 2.35, 3.1, 4.4, 5.9", "2", "5"), c("3", "4", "0.85, 1.5, 7.25", "1", "0"), "2.5, 2.71", "3.16", character(0),
               c("2", "4"), c("4.51", "6.02", "0.83"), "3", c("6", "5"), c("6", "5"), c("1.02, 7.5", "3.4, 5.1"), "0.12", "0.95",
               c("1", "4.47"), c("2", "4"), c("2", "4", "1", "2.5", "6"), "3", "0", character(0), c("5", "3"), c("4", "5"))
  pats <- e$target_info_patterns
  expect_length(pats, length(vals))
  mark <- list(t = function(s) paste0("<", s, ">"))
  for (k in seq_along(pats)) {
    key <- pats[[k]]$key
    row <- info[info$en == key, ]
    expect_equal(nrow(row), 1, info = key)
    n <- lengths(gregexpr("%s", key, fixed = TRUE)) * grepl("%s", key, fixed = TRUE)
    expect_equal(n, length(vals[[k]]), info = key)
    for (l in c("ru", "tr")) expect_equal(lengths(gregexpr("%s", row[[l]], fixed = TRUE)) * grepl("%s", row[[l]], fixed = TRUE), n, info = paste(l, key))
    expect_true(key %in% merged$en, info = key)   # in the shipped translation.json too
    line <- do.call(sprintf, c(list(key), as.list(vals[[k]])))
    expect_identical(e$translate_info_line(line, mark), do.call(sprintf, c(list(paste0("<", key, ">")), as.list(vals[[k]]))), info = key)
    for (l in c("ru", "tr")) {
      tl <- list(t = function(s) { j <- match(s, info$en); if (is.na(j)) s else info[[l]][j] })
      expect_identical(e$translate_info_line(line, tl), do.call(sprintf, c(list(row[[l]]), as.list(vals[[k]]))), info = paste(l, key))
    }
    expect_length(regmatches(paste0("A.\n", line), regexpr(rm_rx, paste0("A.\n", line), perl = TRUE)), 0)
  }
  # a sentence with an unexpected wording is shown as it is
  expect_identical(e$translate_info_line("Target peaks: something new.", mark), "Target peaks: something new.")
})

# =============================================================================
# TAB 8: PEAK-TO-VALLEY RATIO AND RELATIVE RETENTION
# =============================================================================

test_that("tab 8: peak-to-valley pairs are filled like Resolution, calculated, shown and cleared; the reference peak gives r and rG", {
  det <- fn_detect()
  e8 <- fn_module_env("server_modules/tab8_performance_metrics_server.R")
  a8 <- fn_args(); s <- a8$sync
  expect_identical(a8$config$perf$retf$ref$selected, "none")
  expect_true(isTRUE(a8$config$perf$pv$manual_crit_pv$value))
  fn_q(shiny::testServer(e8$performance_metrics_server, args = a8, {
    session$setInputs(auto_crit_width_pv = TRUE, retf_t0_mode = "peak", retf_t0_peak_index = 1, auto_crit_width_retf = TRUE)
    s$peak_detection$outputs <- det; fn_echo(e8, session)
    # pairs of neighbouring peaks, as for Resolution
    expect_identical(input$pv_peaks1_manual, "1,2,3,4"); expect_identical(input$pv_peaks2_manual, "2,3,4,5")
    expect_true(pv_inputs_valid())
    session$setInputs(apply_pv = 1)
    r <- s$metrics$pv_outputs$results
    expect_equal(as.numeric(r$peak1), 1:4)
    expect_true(is.na(r$pv[1]))                           # peaks 1 and 2 are baseline-resolved
    expect_equal(as.numeric(r$minor[4]), 5)               # the small peak 5 on the flank of peak 4
    expect_true(r$pv[4] > 1); expect_equal(r$pv[4], r$Hp[4] / r$Hv[4])
    expect_true(rv$pv_calculated)
    tbl <- output$pv_results_table
    for (h in c("Minor Peak", "Hp (minor peak height)", "Hv (valley height)", "p/v")) expect_match(tbl, h, fixed = TRUE)
    expect_match(tbl, "peak-to-valley", fixed = TRUE)   # the export file name
    expect_match(paste(as.character(output$pv_information_text$html), collapse = ""), "baseline-resolved", fixed = TRUE)
    # a manual critical width must be in range
    session$setInputs(auto_crit_width_pv = FALSE, pv_crit_w = 0); expect_false(pv_inputs_valid())
    session$setInputs(auto_crit_width_pv = TRUE)
    # the reference peak: 'none' and the peaks are offered; r and rG are added to the retention factors
    expect_identical(unname(retf_ref_choices()), c("none", as.character(1:5)))
    session$setInputs(retf_ref = "4", retf_peaks_manual = "2,3,4,5", apply_retention_factor = 1)
    k <- s$metrics$retf_outputs
    expect_true(all(c("r", "rG") %in% colnames(k$results)))
    expect_equal(k$results$rG[k$results$id == 4], 1)
    expect_equal(k$results$r, k$results$k / k$results$k[k$results$id == 4])
    rt <- output$retf_results_table
    for (h in c("Rel. Retention (r)", "Unadj. Rel. Retention (rG)")) expect_match(rt, h, fixed = TRUE)
    expect_match(paste(as.character(output$retf_information_text$html), collapse = ""), "reference peak 4", fixed = TRUE)
    # without a reference peak, the retention factors are as before
    session$setInputs(retf_ref = "none", apply_retention_factor = 2)
    expect_false(any(c("r", "rG") %in% colnames(s$metrics$retf_outputs$results)))
    # a reference peak loaded from a method file is kept for the peaks (selected once it is one of them)
    session$userData$perf_set_retf_ref("3"); expect_identical(retf_ref_wanted(), "3")
    session$userData$perf_set_retf_ref(NULL); expect_identical(retf_ref_wanted(), "none")
    # other excluded peaks: the results are cleared and the pairs rebuilt from the peaks left
    s$peak_detection$excluded_peaks <- 3L; fn_echo(e8, session)
    expect_null(s$metrics$pv_outputs); expect_false(rv$pv_calculated)
    expect_identical(input$pv_peaks1_manual, "1,2,4"); expect_identical(input$pv_peaks2_manual, "2,4,5")
    expect_false("3" %in% retf_ref_choices())
  }))
})

test_that("the information lines of the peak-to-valley ratio and the relative retention are translated with their values", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- new.env(); sys.source(file.path(shiny_app_dir, "utils", "info_translator.R"), envir = e)
  rd <- function(f) jsonlite::fromJSON(file.path(shiny_app_dir, "www", "i18n", f))$translation
  info <- rd("info_lines.json"); merged <- rd("translation.json")
  det <- fn_detect()
  pv <- fn_q(lcqc::chrom_pv(det))
  rr <- fn_q(lcqc::chrom_retf(det, t0_mode = "peak", t0 = 1, ref = 4))
  lines <- c(strsplit(pv$information, "\n")[[1]], strsplit(rr$information, "\n")[[1]][3])
  expect_length(lines, 3)
  for (line in lines) {
    keys <- character(0)
    e$translate_info_line(line, list(t = function(s) { keys <<- c(keys, s); s }))
    expect_length(keys, 1)                                                # a pattern matched
    key <- keys[1]
    row <- info[info$en == key, ]
    expect_equal(nrow(row), 1, info = key)
    expect_true(key %in% merged$en, info = key)
    n <- lengths(gregexpr("%s", key, fixed = TRUE))
    for (l in c("ru", "tr")) {
      expect_equal(lengths(gregexpr("%s", row[[l]], fixed = TRUE)), n, info = paste(l, key))
      tl <- list(t = function(s) { j <- match(s, info$en); if (is.na(j)) s else info[[l]][j] })
      tx <- e$translate_info_line(line, tl)
      expect_false(identical(tx, line), info = paste(l, key))
    }
  }
  # the values are kept: the pairs, the counts, the reference peak and its time
  expect_identical(e$translate_info_line(lines[1], list(t = function(s) s)), lines[1])
  expect_identical(e$translate_info_line(lines[2], list(t = function(s) s)), lines[2])
  expect_identical(e$translate_info_line(lines[3], list(t = function(s) s)), lines[3])
  named <- sub("reference peak 4 ", "reference peak 4 (Caffeine (anhydrous)) ", lines[3], fixed = TRUE)
  expect_identical(e$translate_info_line(named, list(t = function(s) s)), named)
  # pairs in touching peak groups (their baselines meet at the valley) have a sentence of their own
  key <- "The following peak pair(s) are in separate peak groups whose baselines meet at the valley between them, so they count as baseline-separated and the peak-to-valley ratio does not apply (NA): %s."
  line <- sprintf(key, "2-3, 5-6")
  keys <- character(0)
  expect_identical(e$translate_info_line(line, list(t = function(s) { keys <<- c(keys, s); s })), line)
  expect_identical(keys, key)
  row <- info[info$en == key, ]
  expect_equal(nrow(row), 1); expect_true(key %in% merged$en)
  for (l in c("ru", "tr")) expect_identical(e$translate_info_line(line, list(t = function(s) if (identical(s, key)) row[[l]] else s)), sprintf(row[[l]], "2-3, 5-6"))
})

test_that("tab 8: a reference peak loaded from a method file before the peaks are detected is selected once it is one of the peaks", {
  det <- fn_detect()
  e8 <- fn_module_env("server_modules/tab8_performance_metrics_server.R")
  a8 <- fn_args(); s <- a8$sync
  sel_opt <- function(html) sub('^<option value="([^"]*)".*$', "\\1", regmatches(html, regexpr('<option value="[^"]*" selected>', html)))
  fn_q(shiny::testServer(e8$performance_metrics_server, args = a8, {
    # the client: the select clears itself (and sends "") when asked to select a value that is not one of its choices
    e8$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
      if (identical(inputId, "retf_ref") && !is.null(selected))
        e8$queue[[length(e8$queue) + 1]] <- list(id = inputId, value = if (selected %in% shiny::isolate(retf_ref_choices())) selected else "")
      invisible()
    }
    session$setInputs(retf_ref = "none", auto_crit_width_retf = TRUE, retf_t0_mode = "peak", retf_t0_peak_index = 1)
    # a method file with the reference peak 3, before the peaks are detected: kept, the select shows None
    session$userData$perf_set_retf_ref("3"); fn_echo(e8, session)
    expect_identical(input$retf_ref, "none"); expect_identical(retf_ref_wanted(), "3")
    expect_identical(session$userData$perf_get_retf_ref(), "3")          # what a method file saved now holds
    # the peaks are detected: the select is drawn again with peak 3 selected, and the client sends it
    s$peak_detection$outputs <- det; fn_echo(e8, session)
    want <- sel_opt(paste(as.character(output$retf_ref_ui$html), collapse = ""))
    expect_identical(want, "3")
    session$setInputs(retf_ref = want, retf_peaks_manual = "2,3,4,5", apply_retention_factor = 1)
    expect_equal(s$metrics$retf_outputs$ref, 3)
    # a peak that is not detected: the select shows None and the peak is kept; a peak chosen afterwards is taken
    session$userData$perf_set_retf_ref("9"); fn_echo(e8, session)
    expect_identical(input$retf_ref, "none"); expect_identical(retf_ref_wanted(), "9")
    session$setInputs(retf_ref = "2"); expect_identical(retf_ref_wanted(), "2")
    session$setInputs(retf_ref = ""); expect_identical(retf_ref_wanted(), "2")   # an empty select is not a choice
    session$setInputs(retf_ref = "none"); expect_identical(retf_ref_wanted(), "none")
  }))
})
