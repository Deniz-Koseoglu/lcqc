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

test_that("chrom_retf() without 'ref' gives no relative retention; with it, r and rG against the reference peak", {
  r0 <- chrom_retf(wf_detpeaks, t0 = 1)
  expect_named(r0, c("results", "t0", "information", "call"))
  expect_false(any(c("r", "rG") %in% colnames(r0$results)))
  r1 <- chrom_retf(wf_detpeaks, t0 = 1, ref = 4)
  expect_named(r1, c("results", "t0", "ref", "ref_rt", "information", "call"))
  expect_identical(r1$results[, colnames(r0$results)], r0$results)
  res <- r1$results
  st <- res$id == 4
  expect_equal(r1$ref_rt, res$rt[st])
  expect_equal(res$r, (res$rt - r1$t0)/(r1$ref_rt - r1$t0))
  expect_equal(res$r, res$k/res$k[st])
  expect_equal(res$rG, res$rt/r1$ref_rt)
  expect_identical(c(res$r[st], res$rG[st]), c(1, 1))
  expect_match(r1$information, "reference peak 4", fixed = TRUE)
  # a reference outside the reported peaks is still used
  r2 <- chrom_retf(wf_detpeaks, t0 = 1, peaks = c(2, 3), ref = 4)
  expect_equal(r2$results$rG, r2$results$rt/r1$ref_rt)
})

test_that("chrom_retf() stops with a clear message for a wrong reference peak", {
  expect_error(chrom_retf(wf_detpeaks, t0 = 1, ref = 99), "Argument 'ref' must be the index of a single detected peak!", fixed = TRUE)
  expect_error(chrom_retf(wf_detpeaks, t0 = 1, ref = c(2, 3)), "Argument 'ref' must be the index of a single detected peak!", fixed = TRUE)
  expect_error(chrom_retf(wf_detpeaks, t0 = 1, ref = 2.5), "single detected peak", fixed = TRUE)
  expect_error(chrom_retf(wf_detpeaks, t0 = 1, ref = 1), "Argument 'ref' must be a peak eluting after the dead time (t0)!", fixed = TRUE)
  expect_error(suppressWarnings(chrom_retf(wf_detpeaks, t0_mode = "manual", t0 = 2, ref = 1)), "eluting after the dead time", fixed = TRUE)
})
