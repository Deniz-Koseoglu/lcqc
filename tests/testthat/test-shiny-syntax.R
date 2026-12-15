# test-shiny-syntax.R
# Syntax validation tests for all Shiny app R files
# Pattern adapted from supeRcrit package

test_that("all server module files have valid syntax", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  for (file in server_module_files) {
    result <- check_file_syntax(file)
    expect_true(
      result$valid,
      info = sprintf("Syntax error in %s: %s", file, result$error %||% "unknown")
    )
  }
})

test_that("all UI module files have valid syntax", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  for (file in ui_module_files) {
    result <- check_file_syntax(file)
    expect_true(
      result$valid,
      info = sprintf("Syntax error in %s: %s", file, result$error %||% "unknown")
    )
  }
})

test_that("all utility files have valid syntax", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  for (file in utility_files) {
    file_path <- file.path(shiny_app_dir, file)
    # Skip files that don't exist (optional utilities)
    if (!file.exists(file_path)) next

    result <- check_file_syntax(file)
    expect_true(
      result$valid,
      info = sprintf("Syntax error in %s: %s", file, result$error %||% "unknown")
    )
  }
})

test_that("all intro files have valid syntax", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  for (file in intro_files) {
    file_path <- file.path(shiny_app_dir, file)
    # Skip files that don't exist
    if (!file.exists(file_path)) next

    result <- check_file_syntax(file)
    expect_true(
      result$valid,
      info = sprintf("Syntax error in %s: %s", file, result$error %||% "unknown")
    )
  }
})

test_that("main app.R has valid syntax", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")

  result <- check_file_syntax("app.R")
  expect_true(
    result$valid,
    info = sprintf("Syntax error in app.R: %s", result$error %||% "unknown")
  )
})

test_that("app.R loads its www files from the right address and reads the app sources as UTF-8", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  app <- readLines(file.path(shiny_app_dir, "app.R"), encoding = "UTF-8", warn = FALSE)
  code <- app[!grepl("^\\s*#", app)]
  # Shiny serves www/ at the root of the page: an address starting with "www/" is not found (404)
  refs <- unlist(regmatches(code, gregexpr('(href|src) = "[^"]+"|\\.asset_v\\("[^"]+"\\)', code)))
  refs <- sub('^(href|src) = "|^\\.asset_v\\("', "", sub('"\\)?$', "", refs))
  refs <- refs[!grepl("^(#|mailto:|https?://|shinyhelper/)", refs)]
  expect_gt(length(refs), 5)
  expect_false(any(startsWith(refs, "www/")))
  expect_true(all(file.exists(file.path(shiny_app_dir, "www", refs))), info = paste(refs, collapse = ", "))
  # (source() would read them in the Windows code page where R does not run in UTF-8)
  expect_false(any(grepl("(^|[^_[:alnum:]])source\\(system\\.file", code)))
  # app.R's source_utf8() also reads a file that a module file sources, but only from a top-level source() call
  # (source / base::source is counted at any depth, whether called or passed on as in lapply(f, source); a field
  # such as cfg$source is not it)
  is_source_fun <- function(e) identical(e, quote(source)) || identical(e, quote(base::source))
  is_source <- function(e) is.call(e) && is_source_fun(e[[1]])
  n_source <- function(e) {
    if (!is.call(e) && !is.pairlist(e)) return(0)
    if (is.call(e) && (identical(e[[1]], as.name("$")) || identical(e[[1]], as.name("@")))) return(0)
    n <- 0
    for (i in seq_along(e)) {
      if (identical(e[[i]], quote(expr = ))) next
      n <- n + if (is_source_fun(e[[i]])) 1 else n_source(e[[i]])
    }
    n
  }
  expect_identical(vapply(parse(text = c("f <- function(cfg) cfg$source", "g <- function() if (TRUE) base::source('a.R')", "x[, 1]",
                                         "h <- function(f) lapply(f, source)", "Map(base::source, f)", "obj@source")),
                          n_source, numeric(1)), c(0, 1, 0, 1, 1, 0))
  mods <- list.files(file.path(shiny_app_dir, c("server_modules", "ui_modules", "utils", "intro")), "\\.R$", full.names = TRUE)
  nested <- vapply(mods, function(f) {
    ex <- parse(text = readLines(f, encoding = "UTF-8", warn = FALSE), keep.source = FALSE, encoding = "UTF-8")
    sum(vapply(ex, n_source, numeric(1))) - sum(vapply(ex, is_source, logical(1)))
  }, numeric(1))
  expect_true(length(mods) > 20 && all(nested == 0), info = paste(basename(mods)[nested != 0], collapse = ", "))
})
