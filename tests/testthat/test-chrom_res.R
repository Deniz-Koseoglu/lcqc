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

test_that("chrom_res() swaps a reversed pair and reports only pairs with a peak before t0", {
  utils::capture.output(r1 <- chrom_res(wf_detpeaks, peaks1 = c(5, 3), peaks2 = c(2, 4), method = "sepret", verbose_res = TRUE))
  utils::capture.output(r2 <- chrom_res(wf_detpeaks, peaks1 = c(2, 3), peaks2 = c(5, 4), method = "sepret", verbose_res = TRUE))
  expect_equal(r1$results, r2$results)
  # (the pair with the dead-time peak itself is left out without a notice; pairs with an earlier peak are counted)
  expect_false(any(grepl("were removed", utils::capture.output(chrom_res(wf_detpeaks, method = "W50_1")))))
  o3 <- utils::capture.output(chrom_res(wf_detpeaks, method = "W50_1", ks = c(3, "peak")))
  expect_true(any(grepl("A total of 2 peak pairs were removed due to a peak eluting earlier than t0", o3, fixed = TRUE)))
})

test_that("chrom_res() gives one row per pair (a pair given twice, once reversed, too) and names missing peak ids", {
  utils::capture.output(r <- chrom_res(wf_detpeaks, peaks1 = c(4, 6, 5), peaks2 = c(6, 4, 7), method = "all", verbose_res = TRUE)$results)
  expect_equal(nrow(r), 3)
  expect_equal(r[, c("id1", "id2")], data.frame(id1 = c(4, 4, 5), id2 = c(6, 6, 7)), ignore_attr = TRUE)
  expect_equal(r[1, ], r[2, ], ignore_attr = TRUE)
  expect_error(utils::capture.output(chrom_res(wf_detpeaks, peaks1 = c(2, 3), peaks2 = c(98, 99))), "were not found in the input data: 98, 99!", fixed = TRUE)
})

test_that("chrom_res() 'Wtan' is the tangent resolution (USP before 2022) from the tangent widths of chrom_tplate()", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  r <- q(chrom_res(wf_detpeaks, method = "all", ks = c(1e-6, "manual"), verbose_res = TRUE))$results
  expect_true(all(c("res_W0", "res_Wtan", "res_W50_1", "res_W50_2", "res_seprt") %in% colnames(r)))
  tp <- q(chrom_tplate(wf_detpeaks, method = "TAN"))$results
  w <- tp$Wtan[match(as.numeric(r$id1), tp$peak)] + tp$Wtan[match(as.numeric(r$id2), tp$peak)]
  expect_equal(r$res_Wtan, 2 * (r$rt2 - r$rt1)/w)
  expect_equal(r$Wtan_1, tp$Wtan[match(as.numeric(r$id1), tp$peak)])
  expect_true(any(is.finite(r$res_Wtan)))
})

test_that("chrom_res() 'W50_1' is the harmonized USP/EP/JP resolution with the coefficient 1.18", {
  r <- chrom_res(wf_detpeaks, method = "W50_1", verbose_res = TRUE)$results
  expect_equal(r$res_W50_1, 1.18 * (r$rt2 - r$rt1)/(r$W50_1 + r$W50_2))
})
