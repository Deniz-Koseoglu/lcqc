test_that("chrom_retf() works", {
  res <- chrom_retf(wf_detpeaks, t0 = 1)
  expect_true(all(c("results", "t0", "information", "call") %in% names(res)))
})

test_that("a dead time of zero stops every metric with a plain message", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  expect_error(q(chrom_retf(wf_detpeaks, t0_mode = "manual", t0 = 0)), "greater than zero", class = "lcqc_detect_error")
  expect_error(q(chrom_sepf(wf_detpeaks, ks = c(0, "manual"))), "greater than zero", class = "lcqc_detect_error")
  expect_error(q(chrom_res(wf_detpeaks, ks = c(0, "manual"))), "greater than zero", class = "lcqc_detect_error")
  expect_error(q(chrom_tplate(wf_detpeaks, method = "EP", t0 = 0, t0_mode = "manual", deltap = 100, visc = 1)), "greater than zero", class = "lcqc_detect_error")
  expect_error(chrom_addmets(t0 = 0, len = 250, id = 3.2, flow = 1.6, deltap = 70, visc = 0.33, dp = 5), "greater than zero", class = "lcqc_detect_error")
})
