# chrom_pv(): peak-to-valley ratio p/v = Hp/Hv (harmonized USP <621>, Ph. Eur. 2.2.46, JP 2.00). Its conformance test on
# Gaussian peaks is in test-pharmacopoeia.R; these tests check the pairs, the heights and the argument checks.

test_that("chrom_pv() works on adjacent pairs and returns the documented columns", {
  pv <- chrom_pv(wf_detpeaks)
  expect_named(pv, c("results", "information", "call"))
  r <- pv$results
  expect_identical(colnames(r), c("peak1", "peak2", "minor", "rt1", "rt2", "Hp", "Hv", "pv"))
  n <- nrow(wf_detpeaks$results$Peak_Extents)
  expect_equal(nrow(r), n - 1)
  expect_equal(r$peak1, seq_len(n - 1)); expect_equal(r$peak2, 2:n)
  # resolved pairs: no ratio; the others: at least 1 (the valley is never above the minor peak)
  expect_true(all(is.na(r$pv) == (r$Hv == 0)))
  expect_true(all(r$pv[!is.na(r$pv)] >= 1))
})

test_that("chrom_pv() measures Hp as the apex height of the smaller peak above the group baseline (as the other metrics)", {
  r <- chrom_pv(wf_detpeaks)$results
  acc <- dtprep(wf_detpeaks)$acc_tops
  h <- acc$sig_max
  expect_equal(r$minor, ifelse(h[r$peak2] < h[r$peak1], r$peak2, r$peak1))
  expect_equal(r$Hp, h[r$minor])
  expect_equal(r$rt1, acc$rt_max[r$peak1]); expect_equal(r$rt2, acc$rt_max[r$peak2])
  # peaks of different groups are baseline-resolved
  expect_true(all(is.na(r$pv[acc$group[r$peak1] != acc$group[r$peak2]])))
})

test_that("chrom_pv() swaps a reversed pair, keeps one row per pair and adds peak names when the input has them", {
  r1 <- chrom_pv(wf_detpeaks, peaks1 = c(3, 1), peaks2 = c(1, 3))$results
  expect_equal(nrow(r1), 2); expect_equal(r1[1, ], r1[2, ], ignore_attr = TRUE)
  expect_equal(c(r1$peak1[1], r1$peak2[1]), c(1, 3))
  det <- wf_detpeaks
  pe <- det$results$Peak_Extents
  det$results$Peak_Extents <- cbind.data.frame(Compound = paste0("C", pe$peak), pe)
  r2 <- chrom_pv(det, peaks1 = 1, peaks2 = 2)$results
  expect_identical(colnames(r2)[1:2], c("Compound1", "Compound2"))
  expect_identical(c(r2$Compound1, r2$Compound2), c("C1", "C2"))
})

test_that("chrom_pv() stops with clear messages for wrong peak pairs", {
  expect_error(chrom_pv(wf_detpeaks, peaks1 = c(1, 2), peaks2 = 3), "must be equal in length")
  expect_error(chrom_pv(wf_detpeaks, peaks1 = c(1, 2), peaks2 = c(2, 2)), "duplicated in 'peaks2': 2!", fixed = TRUE)
  expect_error(chrom_pv(wf_detpeaks, peaks1 = c(2, 3), peaks2 = c(98, 99)), "were not found in the input data: 98, 99!", fixed = TRUE)
  expect_error(chrom_pv(wf_detpeaks, peaks1 = 1, peaks2 = 1), "duplicated")
  expect_error(chrom_pv(wf_detpeaks, peaks1 = numeric(0), peaks2 = numeric(0)), "At least two peaks")
})

test_that("chrom_pv() lists a pair in touching groups (a new group started at a valley above the baseline) as baseline-separated", {
  # Rs about 1.5: chrom_detect starts a new group at the valley (4 % of the minor peak), so the group baselines meet there
  q <- function(e) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o }))
  t <- seq(0, 12, by = 0.002)
  g <- function(mu, s, h) h*exp(-0.5*((t - mu)/s)^2)
  sig <- g(1, 0.02, 100) + g(5, 0.05, 100) + g(5.30, 0.05, 30)
  det <- q(chrom_detect(data.frame(Time = t, Signal = sig), plotset = "none", rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))
  pe <- det$results$Peak_Extents
  expect_equal(nrow(pe), 3)
  expect_true(pe$group[2] != pe$group[3]); expect_lte(pe$ind_starts[3], pe$ind_ends[2] + 1)
  pv <- q(chrom_pv(det))
  r <- pv$results
  expect_equal(r$Hv, c(0, 0)); expect_true(all(is.na(r$pv)))
  expect_match(pv$information, "baseline-resolved, so the peak-to-valley ratio does not apply (NA): 1-2.", fixed = TRUE)
  expect_match(pv$information, paste0("in separate peak groups whose baselines meet at the valley between them, so they count as baseline-separated ",
                                      "and the peak-to-valley ratio does not apply (NA): 2-3."), fixed = TRUE)
  expect_false(grepl("baseline-resolved, so the peak-to-valley ratio does not apply (NA): 1-2, 2-3", pv$information, fixed = TRUE))
})
