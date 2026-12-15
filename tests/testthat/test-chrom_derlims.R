test_that("chrom_derlims() works", {
  #Calculate derivatives
  xvals <- simlc1[,"Time"]
  yvals <- simlc1[,"Signal"]
  ders <- chrom_deriv(xvals, yvals)
  fder <- ders[[1]]
  sder <- ders[[2]]

  #Get optimal z-score peak regions
  #zlims <- z_optim(yvals)[[1]]

  #Get derivative peak detection thresholds
  res <- chrom_derlims(x = c(500,764,920,1753,2411), y = c(704,891,1054,1954,2603), fder, sder, method = "ncore", sens = c(2,1))
  thres <- c(res[["FD"]], res[["SD"]])
  expect_true(is.numeric(thres) & length(thres)==4 & !any(is.na(thres)))
  expect_true(all(names(res[["noise"]]) %in% c("FD_noise","SD_noise")) & all(sapply(res[["noise"]], is.numeric)))
})

test_that("the Vaz et al. thresholds form a noise band that widens with the sensitivity", {
  ders <- chrom_deriv(simlc1[,"Time"], simlc1[,"Signal"])
  th <- lapply(c(2, 4), function(s) chrom_derlims(x = c(500,764,920,1753,2411), y = c(704,891,1054,1954,2603), ders[[1]], ders[[2]], method = "vaz", sens = c(s, 1)))
  w <- sapply(th, function(z) c(diff(z[["FD"]]), diff(z[["SD"]])))
  expect_true(all(w[,1] > 0))
  expect_equal(w[,2], 2*w[,1])
})

test_that("ncore second-derivative thresholds always enclose the noise band about zero, and clipped zeros can be left out (C, X12)", {
  set.seed(1)
  sd2 <- c(rep(0, 600), rnorm(400, 3, 1))
  fd <- rnorm(1000)
  nr <- data.frame(start = integer(0), end = integer(0))
  th <- chrom_derlims(x = nr, fder = fd, sder = sd2, method = "ncore", outs = "none", sens = c(2, 1))
  expect_equal(unname(th$SD[["TS_SD"]]), mean(sd2) + 2*sd(sd2))
  expect_equal(unname(th$SD[["TI_SD"]]), -2*sd(sd2))
  #with the clipped zeros left out, a band centred on the mean (3 +/- 2 x 1) would have its lower threshold above zero
  nz <- sd2[sd2 != 0]
  th0 <- chrom_derlims(x = nr, fder = fd, sder = sd2, method = "ncore", outs = "none", sens = c(2, 1), zeros = FALSE)
  expect_equal(unname(th0$SD[["TI_SD"]]), -2*sd(nz))
  expect_equal(unname(th0$SD[["TS_SD"]]), mean(nz) + 2*sd(nz))
  expect_lt(unname(th0$SD[["TI_SD"]]), 0)
})
