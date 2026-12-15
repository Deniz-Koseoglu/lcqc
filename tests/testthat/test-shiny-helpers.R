# test-shiny-helpers.R
# Tests for helper functions used in LCQC Shiny app
# Pattern adapted from supeRcrit package

# =============================================================================
# HELPER FUNCTION TESTS
# =============================================================================

test_that("parse_peak_indices handles 'all' correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("all", 10)
  expect_equal(result, "all")

  result <- local_env$parse_peak_indices("ALL", 10)
  expect_equal(result, "all")

  result <- local_env$parse_peak_indices("  all  ", 10)
  expect_equal(result, "all")
})

test_that("parse_peak_indices handles single indices correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("1", 10)
  expect_equal(result, 1L)

  result <- local_env$parse_peak_indices("5", 10)
  expect_equal(result, 5L)
})

test_that("parse_peak_indices handles comma-separated indices correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("1,3,5", 10)
  expect_equal(result, c(1L, 3L, 5L))

  result <- local_env$parse_peak_indices("2, 4, 6", 10)
  expect_equal(result, c(2L, 4L, 6L))
})

test_that("parse_peak_indices handles ranges correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("1:5", 10)
  expect_equal(result, 1L:5L)

  result <- local_env$parse_peak_indices("3:7", 10)
  expect_equal(result, 3L:7L)
})

test_that("parse_peak_indices handles mixed format correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("1,3:5,8", 10)
  expect_equal(result, c(1L, 3L, 4L, 5L, 8L))
})

test_that("parse_peak_indices removes duplicates and sorts", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("5,1,3,1,5", 10)
  expect_equal(result, c(1L, 3L, 5L))
})

test_that("parse_peak_indices rejects out-of-range indices", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  expect_error(
    local_env$parse_peak_indices("15", 10),
    "out of range"
  )

  expect_error(
    local_env$parse_peak_indices("0", 10),
    "out of range"
  )
})

test_that("parse_peak_indices handles empty input", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$parse_peak_indices("", 10)
  expect_equal(result, integer(0))

  result <- local_env$parse_peak_indices(NULL, 10)
  expect_equal(result, integer(0))

  result <- local_env$parse_peak_indices("   ", 10)
  expect_equal(result, integer(0))
})

test_that("safe_return handles NULL correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  expect_null(local_env$safe_return(NULL))
  expect_null(local_env$safe_return(list(a = NULL), "a"))
})

test_that("safe_return handles empty data frames correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  empty_df <- data.frame()
  expect_null(local_env$safe_return(empty_df))
})

test_that("safe_return passes through valid data", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  valid_df <- data.frame(a = 1:3, b = 4:6)
  result <- local_env$safe_return(valid_df)
  expect_equal(result, valid_df)

  valid_vec <- c(1, 2, 3)
  result <- local_env$safe_return(valid_vec)
  expect_equal(result, valid_vec)
})

test_that("get_num_or_auto handles 'auto' correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  expect_equal(local_env$get_num_or_auto("auto"), "auto")
  expect_equal(local_env$get_num_or_auto("AUTO"), "auto") # Should this be case-insensitive?
})

test_that("get_num_or_auto handles numeric values correctly", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  expect_equal(local_env$get_num_or_auto(5), 5)
  expect_equal(local_env$get_num_or_auto("10"), 10)
  expect_equal(local_env$get_num_or_auto("3.14"), 3.14)
})

test_that("get_num_or_auto handles invalid input by returning 'auto'", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  expect_equal(local_env$get_num_or_auto("invalid"), "auto")
  expect_equal(local_env$get_num_or_auto("abc123"), "auto")
})

test_that("distabs returns correct structure", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  suppressPackageStartupMessages({
    if (requireNamespace("jsonlite", quietly = TRUE)) library(jsonlite)
  })
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$distabs()

  expect_type(result, "list")
  expect_true("jscode" %in% names(result))
  expect_true("css" %in% names(result))
  expect_type(result$jscode, "character")
  expect_type(result$css, "character")
})

test_that("distabs jscode contains disable and enable functions", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  suppressPackageStartupMessages({
    if (requireNamespace("jsonlite", quietly = TRUE)) library(jsonlite)
  })
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$distabs()

  expect_true(grepl("disableTab", result$jscode))
  expect_true(grepl("enableTab", result$jscode))
})

test_that("copy_button_no_popup returns JS code", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  skip_if_not_installed("DT")
  suppressPackageStartupMessages({
    if (requireNamespace("jsonlite", quietly = TRUE)) library(jsonlite)
    library(DT) # JS(), attached by the app; also when this file runs on its own
  })
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$copy_button_no_popup()

  expect_s3_class(result, "JS_EVAL")
})

test_that("copy_button_no_popup uses custom labels", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  local_env <- new.env()
  skip_if_not_installed("DT")
  suppressPackageStartupMessages({
    if (requireNamespace("jsonlite", quietly = TRUE)) library(jsonlite)
    library(DT) # JS(), attached by the app; also when this file runs on its own
  })
  source(file.path(shiny_app_dir, "utils/helper.R"), local = local_env)

  result <- local_env$copy_button_no_popup("MyLabel", "Done!")

  expect_true(grepl("MyLabel", as.character(result)))
  expect_true(grepl("Done!", as.character(result)))
})

# =============================================================================
# MOCK OBJECT TESTS
# =============================================================================

test_that("create_mock_i18n returns working translator mock", {
  mock_i18n <- create_mock_i18n()

  expect_true(is.list(mock_i18n))
  expect_equal(mock_i18n$t("test_key"), "test_key")
  expect_equal(mock_i18n$get_translation_language(), "en")
  expect_equal(mock_i18n$get_languages(), c("en", "ru", "tr"))
})

test_that("create_mock_i18n_r returns reactive-like function", {
  mock_i18n_r <- create_mock_i18n_r()

  expect_true(is.function(mock_i18n_r))
  result <- mock_i18n_r()
  expect_true(is.list(result))
  expect_equal(result$t("key"), "key")
})

test_that("create_mock_defaults returns expected structure", {
  defaults <- create_mock_defaults()

  expect_true(is.list(defaults))
  expect_equal(defaults$language, "en")
  expect_true("dimp" %in% names(defaults))
  expect_true("bline" %in% names(defaults))
  expect_true("smooth" %in% names(defaults))
  expect_true("pdet" %in% names(defaults))
  expect_true("rpr" %in% names(defaults))
})

test_that("create_mock_sync returns expected structure", {
  # This test checks the return type of create_mock_sync
  # Note: When shiny is available, it returns reactiveValues which cannot

  # have names() called outside a reactive context
  sync <- create_mock_sync()

  # Check it's either a plain list or reactivevalues

  is_reactive <- inherits(sync, "reactivevalues")
  is_plain_list <- is.list(sync) && !is_reactive

  expect_true(is_reactive || is_plain_list,
              info = "Should return either reactivevalues or plain list")

  # Only check names on plain list (reactiveValues can't be accessed outside reactive context)
  if (is_plain_list) {
    expect_true("infile" %in% names(sync))
    expect_true("baseline" %in% names(sync))
    expect_true("smoothing" %in% names(sync))
    expect_true("peak_detection" %in% names(sync))
  }
})
