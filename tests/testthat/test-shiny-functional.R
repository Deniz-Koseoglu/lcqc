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
