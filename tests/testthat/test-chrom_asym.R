test_that("chrom_asym() works", {
  dt <- wf_detpeaks
  sink(nullfile())
  res <- chrom_asym(dt, which_peaks = 3:7, show_widths = FALSE)
  sink()
  expect_true(all(c("results", "call", "plots", "information") %in% names(res)))
})

test_that("TPA suitability tolerates rounding-size residuals but flags shapes the model does not describe", {
  tt <- seq(4.6, 5.4, by = 1/600)
  suit <- function(y) unname(chrom_tpa(data.frame(x = tt, y = y), opt = "optim", print_plot = FALSE)$results["tpa_suitability"])
  emg <- function(tau, s = 0.05, front = FALSE) {
    u <- if(front) 5 - tt else tt - 5
    y <- exp(s^2/(2*tau^2) - u/tau)*pnorm(u/s - s/tau)
    100*y/max(y)
  }
  #An ideal Gaussian and a mildly tailing peak (As about 1.4) are suitable (both were flagged before the tolerance)
  expect_equal(suit(100*exp(-(tt - 5)^2/(2*0.05^2))), 1)
  expect_equal(suit(emg(0.05)), 1)
  #A strongly fronting peak (As about 0.4) and a flat-topped peak are not
  expect_equal(suit(emg(0.15, front = TRUE)), 0)
  expect_equal(suit(100*exp(-abs((tt - 5)/0.05)^4/2)), 0)
})

test_that("TPA with the default optimizer (ISRES) gives the same result every run and leaves R's random numbers alone", {
  tt <- seq(4.6, 5.4, by = 1/600)
  y <- 100*exp(-(tt - 5)^2/(2*0.05^2)) + 4*exp(-(tt - 5.12)^2/(2*0.04^2))
  tpa <- function() chrom_tpa(data.frame(x = tt, y = y), print_plot = FALSE)$results
  set.seed(5); seed <- .Random.seed
  r1 <- tpa()
  expect_identical(.Random.seed, seed)
  expect_identical(tpa(), r1)
  #A peak without data points between 80 and 90% of its height (1.5 and 1 points per standard deviation) takes the sigma from its
  #width at 60% height (before, the optimizer had nothing to fit and returned an arbitrary sigma, 0.5-1.1 times the true one from
  #run to run; the width at 85% height gives 0.67 times the true one at 1 point per standard deviation)
  s <- 0.015
  for (tt2 in list(seq(5 - 6*s - 0.0037, 5 + 10*s, by = 0.01), seq(5 - 6*s, 5 + 10*s, by = s))) {
    y2 <- 100*exp(-(tt2 - 5)^2/(2*s^2))
    expect_equal(sum(y2 >= 80 & y2 <= 90), 0)
    r2 <- chrom_tpa(data.frame(x = tt2, y = y2), accmax = c(5, 100), print_plot = FALSE)$results
    expect_equal(unname(r2["sigma"]), s/sqrt(2), tolerance = 0.05)
    expect_equal(unname(r2["tpa_suitability"]), 1)
  }
})
