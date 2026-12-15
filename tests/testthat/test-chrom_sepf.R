test_that("chrom_sepf() works", {
  res <- chrom_sepf(wf_detpeaks)
  expect_true(all(c("results", "t0", "information", "call") %in% names(res)))
})

test_that("chrom_sepf() gives every pair the retention factors of its own two peaks", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  t0m <- min(dtprep(wf_detpeaks)$acc_tops$rt_max) / 2
  kr <- q(chrom_retf(wf_detpeaks, t0_mode = "manual", t0 = t0m))$results
  kp <- q(chrom_retf(wf_detpeaks, t0_mode = "peak", t0 = 1))$results
  for (a in list(list(c(1, 2, 4), c(3, 4, 5), c(t0m, "manual"), kr), list(c(2, 3, 2), c(3, 4, 4), c(1, "peak"), kp), list(c(5, 3), c(2, 4), c(1, "peak"), kp))) {
    r <- q(chrom_sepf(wf_detpeaks, peaks1 = a[[1]], peaks2 = a[[2]], ks = a[[3]]))$results
    expect_equal(nrow(r), length(a[[1]]))
    expect_equal(r$k1, a[[4]]$k[match(r$id1, a[[4]]$id)])
    expect_equal(r$k2, a[[4]]$k[match(r$id2, a[[4]]$id)])
    expect_equal(r$sep_factor, r$k2 / r$k1)
  }
  # retention factors given directly (no dead time)
  r <- q(chrom_sepf(wf_detpeaks, peaks1 = 2:3, peaks2 = 3:4, ks = c(1, 2, 4)))
  expect_equal(r$results$sep_factor, c(2, 2)); expect_true(is.na(r$t0))
  # a dead-time peak and two more peaks: the one pair after it is calculated
  expect_equal(q(chrom_res(wf_detpeaks, peaks1 = 1:2, peaks2 = 2:3, ks = c(1, "peak")))$results[, c("id1", "id2")], data.frame(id1 = 2, id2 = 3), ignore_attr = TRUE)
  # one row per pair, as in chrom_res(); missing peak ids are named
  expect_equal(nrow(q(chrom_sepf(wf_detpeaks, peaks1 = c(4, 6, 5), peaks2 = c(6, 4, 7)))$results), 3)
  expect_error(q(chrom_sepf(wf_detpeaks, peaks1 = 2, peaks2 = 99)), "were not found in the input data: 99!", fixed = TRUE)
})
