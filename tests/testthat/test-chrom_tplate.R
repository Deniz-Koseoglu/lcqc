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

test_that("moments (MOM), the instrument correction (Nc), the peak capacity and lcqc_system_dispersion() give the analytic values", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  emg <- function(t, mu, s, tau) { y <- exp(s^2/(2*tau^2) - (t - mu)/tau) * stats::pnorm((t - mu)/s - s/tau); y/max(y) }
  t <- seq(0, 10, by = 0.002)
  set.seed(1)
  #two Gaussian peaks (sigma 0.01 and 0.03 min) and an EMG peak (sigma = tau = 0.04 min: variance 0.0032 min^2)
  y <- 50*exp(-0.5*((t - 2)/0.01)^2) + 100*exp(-0.5*((t - 5)/0.03)^2) + 80*emg(t, 8, 0.04, 0.04) + stats::rnorm(length(t), 0, 0.02)
  d <- q(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none", rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))
  r <- q(chrom_tplate(d, method = c("USP", "MOM"), show_widths = FALSE))$results
  expect_equal(r$N_MOM[1:2], (c(2, 5)/c(0.01, 0.03))^2, tolerance = 0.03)
  expect_equal(r$N_MOM[3], 8.04^2/0.0032, tolerance = 0.05)
  #(a tailing peak: the half-height plate number is too high, the moments give the true one)
  expect_gt(r$N_USP[3], 1.2 * r$N_MOM[3])
  expect_false(any(c("Nc_USP", "W50") %in% names(r)))
  #MOM is chosen by name, not part of "all"
  expect_false("N_MOM" %in% names(q(chrom_tplate(wf_detpeaks, method = "all", pa = wf_ints$integ_res$pa))$results))
  #the correction: 100 uL^2 and 5 uL at 1 mL/min are 1e-4 min^2 and 0.005 min
  r2 <- q(chrom_tplate(d, method = c("USP", "MOM"), ec_var = 100, ec_vol = 5, flow = 1, tg = 10, show_widths = FALSE))
  rr <- r2$results
  #(the function uses the fitted apex; the EMG apex lies slightly after 8 min)
  expect_equal(rr$Nc_USP[2:3], (c(5, 8) - 0.005)^2 / (c(5, 8)^2/rr$N_USP[2:3] - 1e-4), tolerance = 1e-3)
  expect_gt(rr$Nc_USP[2], rr$N_USP[2])
  expect_equal(rr$Nc_MOM[2], (5 - 0.005)^2 / (0.03^2 - 1e-4), tolerance = 0.03)
  #(peak 1 is as narrow as the instrument: the instrument makes up about all of its variance -> NA)
  expect_true(is.na(rr$Nc_USP[1]) && is.na(rr$Nc_MOM[1]))
  expect_match(r2$information, "corrected for the instrument's band broadening (Nc): extra-column variance 100 uL^2, extra-column volume 5 uL, flow rate 1 mL/min.", fixed = TRUE)
  #the peak capacity: 1 + tg / mean 4-sigma width; W50 kept for it although show_widths is FALSE
  expect_true("W50" %in% names(rr))
  expect_equal(r2$pcap$pcap, 1 + 10/(4/sqrt(8*log(2)) * mean(rr$W50)), tolerance = 1e-12)
  expect_identical(r2$pcap$n, 3L)
  expect_match(r2$information, "Gradient peak capacity: ", fixed = TRUE)
  expect_error(chrom_tplate(d, method = "USP", ec_var = 100), "needs the flow rate")
  expect_error(chrom_tplate(d, method = "USP", tg = -1), "greater than zero")
  #the instrument from a union run: peak 1 at 2 min, sigma 0.01 min, at 1 mL/min -> 2000 uL and 100 uL^2
  sd <- q(lcqc_system_dispersion(d, flow = 1, peak = 1))
  expect_equal(sd$ec_vol, 2000, tolerance = 1e-3)
  expect_equal(sd$ec_var, 100, tolerance = 0.03)
  expect_equal(sd$ec_var_w50, 100, tolerance = 0.03)
  expect_identical(q(lcqc_system_dispersion(d, flow = 1))$peak, 2L) #(the highest peak by default)
  expect_error(lcqc_system_dispersion(d, flow = 0), "flow rate")
})
