#lcqc_render(footer_note =): the database identity of an analysis on every page of the PDF report (spec 4.2):
#"A-000124" for an analysis opened unchanged from the database, "Modified from A-000124 ..." for a changed one.

test_that("the footer note is printed on every page, and nothing is printed without it", {
  skip_if_not_installed("pdftools")
  q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
  d <- as.data.frame(lcqc::simlc1)
  det <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))
  ints <- q(chrom_skim(det))
  tpl <- q(chrom_tplate(det, method = c("USP", "AH"), pa = ints$integ_res$pa, len = 250, dp = 5, t0 = 1, t0_mode = "manual"))
  dir <- withr::local_tempdir()
  note <- "Modified from A-000124 (not saved to the database)"
  f <- q(lcqc_render(tpl = tpl, cplot = ints$plot, mets = c("USP", "AH"), expath = dir, footer_note = note))
  txt <- pdftools::pdf_text(f)
  expect_true(all(grepl("Modified from A-000124", txt, fixed = TRUE)))
  Sys.sleep(1.1)                                                     #(report file names carry the time in seconds)
  f2 <- q(lcqc_render(tpl = tpl, cplot = ints$plot, mets = c("USP", "AH"), expath = dir))
  expect_false(any(grepl("A-000124", pdftools::pdf_text(f2), fixed = TRUE)))
})
