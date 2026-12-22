test_that("chrom_tplate() works", {
  #' #Get main data and peak areas
  dt <- wf_detpeaks
  pas <- wf_ints$integ_res$pa

  #Theoretical plates only
  res <- chrom_tplate(dt, method = c("S5","EP", "EMG"))

  #With AH method, HETP, and h
  res2 <- chrom_tplate(dt, method = "AH", pa = pas, len = 150, dp = 5)

  #With Separation Impedance E
  res3 <- chrom_tplate(dt, method = "AH", pa = pas, len = 150, dp = 5, t0 = 0.85, t0_mode = "manual", visc = 0.5264825, deltap = 105, imped_met = "all")

  expect_equal(sort(unique(c(names(res),names(res2),names(res3)))), sort(c("results", "information", "call")))
})

test_that("chrom_tplate() 'TAN' (USP before 2022) uses the tangent width: equal to the true tangent width of Gaussian and tailing peaks, NA with a reason without inflection points", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  emg <- function(t, mu, s, tau) { y <- exp(s^2/(2*tau^2) - (t - mu)/tau) * stats::pnorm((t - mu)/s - s/tau); 100 * y/max(y) }
  #(the true tangent width of a noise-free curve: tangents at the zero crossings of the second derivative)
  wtan <- function(f) { tt <- seq(2.5, 4.5, by = 2.5e-5); y <- f(tt); d1 <- diff(y)/diff(tt); d2 <- diff(d1); tm <- tt[-c(1, length(tt))]
    k <- which(diff(sign(d2)) != 0); ta <- tt[which.max(y)]; kl <- max(k[tm[k] < ta]); kr <- min(k[tm[k] > ta])
    c(apex = ta, W = (tm[kr] - y[kr + 1]/d1[kr + 1]) - (tm[kl] - y[kl + 1]/d1[kl + 1])) }
  s <- 0.05; t <- seq(0, 6, by = s/10)
  for (tau in c(0, 1, 2)) {
    f <- if (tau == 0) function(x) 100 * exp(-0.5 * ((x - 3)/s)^2) else function(x) emg(x, 3, s, tau * s)
    set.seed(1); d <- q(chrom_detect(data.frame(Time = t, Signal = f(t) + stats::rnorm(length(t), 0, 0.1)), plotset = "none", rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))
    r <- q(chrom_tplate(d, method = c("TAN", "FW")))$results
    tw <- wtan(f); j <- which.min(abs(dtprep(chkdt(d))$acc_tops$rt_max - tw[["apex"]]))
    expect_equal(r$Wtan[j], tw[["W"]], tolerance = 0.01)
    expect_equal(r$N_TAN[j], 16 * (tw[["apex"]]/tw[["W"]])^2, tolerance = 0.02)
    #(the 13.4% width equals the tangent width only for a Gaussian peak: N_FW is about 10% and 27% lower for tau = sigma and 2 sigma)
    expect_equal(r$N_FW[j]/r$N_TAN[j], c(1, 0.9, 0.73)[tau + 1], tolerance = 0.02)
  }
  #(a peak riding on the flank of another one has no inflection point on that side)
  pk <- data.frame(x = t, y = 100 * exp(-0.5 * ((t - 3)/s)^2) + 50 * stats::plogis((t - 3)/0.02))
  expect_identical(attr(.tan_width(pk[t > 2.8 & t < 3.1, ], 3, 150), "reason"), "noinf")
  expect_match(.tan_info(list(noinf = c(2, 5), tangent = 7), 1:7), "No tangent width (NA) for peak(s) 2, 5 (no inflection point on one side); 7 (tangents that do not meet the baseline).", fixed = TRUE)
  expect_identical(.tan_info(list(noinf = 2, tangent = c()), 3:4), "")
})

test_that("chrom_tplate() 'USP' is the harmonized USP/EP/JP half-height plate number (5.54), the same as 'EP'; 'all' leaves EP out", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  r <- q(chrom_tplate(wf_detpeaks, method = c("USP", "EP", "TAN")))$results
  tr <- dtprep(chkdt(wf_detpeaks))$acc_tops$rt_max
  expect_equal(r$N_USP, 5.54 * (tr/r$W50)^2)
  expect_identical(r$N_USP, r$N_EP)
  expect_false(isTRUE(all.equal(r$N_USP, r$N_TAN)))   #the tangent method is another number
  pas <- wf_ints$integ_res$pa
  a <- q(chrom_tplate(wf_detpeaks, method = "all", pa = pas))$results
  expect_true(all(paste0("N_", c("USP", "TAN", "FW", "S5", "inf", "EMG")) %in% colnames(a)))
  expect_false("N_EP" %in% colnames(a))
  expect_true("N_EP" %in% colnames(q(chrom_tplate(wf_detpeaks, method = c("all", "EP"), pa = pas))$results))
  expect_match(q(chrom_tplate(wf_detpeaks, method = "USP"))$information, "USP/EP/JP Half-Height Width (USP)", fixed = TRUE)
})
