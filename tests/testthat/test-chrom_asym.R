test_that("chrom_asym() works", {
  dt <- wf_detpeaks
  sink(nullfile())
  res <- chrom_asym(dt, which_peaks = 3:7, show_widths = FALSE)
  sink()
  expect_true(all(c("results", "call", "plots", "information") %in% names(res)))
})
