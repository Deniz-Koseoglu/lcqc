test_that("chrom_res() works", {
  res <- chrom_res(wf_detpeaks)
  expect_true(all(c("results", "t0", "information", "call") %in% names(res)))
})

test_that("chrom_res() 'sepret' uses the mean plate number of each pair", {
  r <- chrom_res(wf_detpeaks, method = "sepret", verbose_res = TRUE)$results
  nm <- rowMeans(cbind(r$N1, r$N2), na.rm = TRUE)
  nm[is.nan(nm)] <- NA
  expect_equal(r$res_seprt, 0.25*sqrt(nm)*((r$sep_factor - 1)/r$sep_factor)*(r$k2/(1 + r$k2)))
  expect_true(any(xor(is.na(r$N1), is.na(r$N2)) & !is.na(r$res_seprt)))
})
