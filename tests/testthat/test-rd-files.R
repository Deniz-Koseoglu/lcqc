# The help pages: every Rd file parses, and none holds "\\%" (in a roxygen block that runs through markdown, "\%"
# becomes "\\%" in the Rd file: an escaped backslash followed by an Rd comment, which cuts the rest of the line off and
# can leave a brace open; write a plain "%" there instead, and "\%" only inside \code{}).

test_that("every help page parses and none has a percent sign turned into a comment", {
  man <- testthat::test_path("..", "..", "man")
  skip_if_not(dir.exists(man), "no man/ folder next to the tests (installed package)")
  files <- list.files(man, pattern = "\\.Rd$", full.names = TRUE)
  expect_gt(length(files), 100L)
  for (f in files) {
    msg <- tryCatch({ tools::parse_Rd(f); "" },
                    warning = function(w) conditionMessage(w), error = function(e) conditionMessage(e))
    expect_identical(msg, "", info = basename(f))
    lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
    bad <- grep("\\\\%", lines, fixed = TRUE)
    expect_identical(length(bad), 0L, info = paste(basename(f), "line", paste(bad, collapse = ", ")))
  }
})
