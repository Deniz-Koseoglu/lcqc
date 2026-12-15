#Regression tests for the detection pipeline fixes of fix round 2 (PIPE lane):
#  V05 base_raw() took left/right inflection points by comparing index sums, which swapped them whenever NAs made
#      sum(left) > sum(right); the main peak of a real standard then vanished with default settings.
#  V12 fastchrom_bline() excluded already-forced points by comparing intensities with indices and could loop forever.
#  V62 chrom_detect() failed with internal R errors on valid inputs (RT windows covered by peak regions, exact-zero
#      baselines, single peaks, very short or constant signals); it now works or stops with a plain-language
#      message of class 'lcqc_detect_error'.
#All data below is synthetic; the real-file block is skipped when the developer's test files are absent.

skip_unless_full_tests()

#Run an expression with an elapsed-time limit, so a regression to an endless loop fails instead of hanging
with_time_limit <- function(expr, secs = 20) {
  setTimeLimit(elapsed = secs, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  force(expr)
}

gauss <- function(t, mu, s, h) h * exp(-(t - mu)^2 / (2 * s^2))

#--- V12 -------------------------------------------------------------------------------------------------------
test_that("fastchrom_bline() terminates when an intensity equals an index already forced (V12)", {
  res <- with_time_limit(fastchrom_bline(sig = c(10, 3, 1, 8, 10), starts = 1, ends = 5, crit_w = 1))
  expect_equal(res$data$y, c(0, 0, 0, 2.5, 0))
  #Same shape on a raised baseline gives the same corrected signal
  res2 <- with_time_limit(fastchrom_bline(sig = c(10, 3, 1, 8, 10) + 470, starts = 1, ends = 5, crit_w = 1))
  expect_equal(res2$data$y, res$data$y)
  expect_equal(res2$peaklims, res$peaklims)
})

test_that("fastchrom_bline() terminates on integer signals in the range of the point indices (V12)", {
  set.seed(42)
  for(k in 1:20) {
    y <- round(abs(rnorm(30, 15, 8)))
    res <- with_time_limit(fastchrom_bline(sig = y, starts = 1, ends = 30, crit_w = 1))
    expect_true(all(res$data$y >= -1e-9))
  }
  expect_error(with_time_limit(fastchrom_bline(sig = c(10, NA, 1, 8, 10), starts = 1, ends = 5, crit_w = 1)), NA)
})

#--- V05 -------------------------------------------------------------------------------------------------------
test_that("base_raw() keeps left and right inflection points apart when NAs change the index sums (V05)", {
  t <- seq(0, 10, length.out = 501)
  apex <- c(100, 200, 300, 400)
  y <- rowSums(sapply(apex, function(a) gauss(seq_along(t), a, 8, 100)))
  d <- chrom_deriv(t, y)
  #Right inflection points of the first two peaks are missing, so sum(left) > sum(right) (the old code swapped them)
  infs <- list(left = apex - 8, right = c(NA, NA, apex[3:4] + 8))
  expect_gt(sum(infs$left, na.rm = TRUE), sum(infs$right, na.rm = TRUE))
  res <- lcqc:::base_raw(t, y, d[[1]], d[[2]], infs, sdmin = apex, sigmax = apex, fdcross = apex, fdcross_nc = apex)
  expect_length(res$starts, 2)
  expect_true(all(res$starts < apex[3:4]))
  expect_true(all(res$ends > apex[3:4]))
  expect_equal(res$initial$str_l, apex[3:4] - 8)
  expect_equal(res$initial$str_r, apex[3:4] + 8)
  #Unnamed lists are read in the documented left, right order
  res2 <- lcqc:::base_raw(t, y, d[[1]], d[[2]], unname(infs), sdmin = apex, sigmax = apex, fdcross = apex, fdcross_nc = apex)
  expect_equal(res2$starts, res$starts)
  #No peak with both inflection points: plain-language error instead of an NA passed to apexbnds()
  expect_error(lcqc:::base_raw(t, y, d[[1]], d[[2]], list(left = c(NA, 92), right = c(108, NA)), sdmin = c(100, 200),
                               sigmax = c(100, 200), fdcross = c(100, 200), fdcross_nc = c(100, 200)),
               class = "lcqc_detect_error")
})

test_that("the tallest vendor-integrated peak of a real LC channel is detected with default settings (V05; skipped without test files)", {
  fs <- test_chrom_files("LC", "lcd")
  n <- 0
  for(f in fs) {
    utils::capture.output(x <- suppressWarnings(read_shim_bin(f)))
    if(!is.list(x$ptable) || !length(x$ptable)) next
    ch <- x$chromatogram[[1]]
    #Vendor table of this (first) chromatogram: LC tables are named '...: <wavelength> nm'
    pt <- x$ptable[grep(paste0(": ", names(x$chromatogram)[1], " nm$"), names(x$ptable))]
    if(length(pt) != 1) next
    pt <- pt[[1]]
    main_rt <- pt$RTime[which.max(pt$Height)]
    n <- n + 1
    utils::capture.output(d <- chrom_detect(ch, vars = names(ch)[1:2], plotset = "none"))
    expect_true(any(abs(d$results$Peak_Extents$rt_finmax - main_rt) < 0.05),
                info = paste("tallest vendor peak not detected in", basename(f)))
  }
  if(!n) skip("No LC test file has a vendor peak table for its first chromatogram.")
})

#--- V62 -------------------------------------------------------------------------------------------------------
test_that("peakmark() copes with derivatives that cross zero only through exact zeros (V62)", {
  #A symmetric, noise-free peak sampled exactly at its apex: the first derivative goes +, 0, - (no +/-2 sign step)
  y <- c(rep(0, 20), gauss(-10:10, 0, 3, 100), rep(0, 20))
  fder <- c(NA, diff(y, lag = 2) / 2, NA)
  sder <- c(NA, diff(y, differences = 2), NA)
  res <- lcqc:::peakmark(sig = y, fder = fder, sder = sder, FD_thres = c(-1, 1), SD_thres = c(-1, 1), sig_thres = 1)
  expect_s3_class(res, "data.frame")
  expect_equal(ncol(res), 18)
  #No SD minimum above the amplitude limit: still a data.frame (it used to fail with 'differing number of rows')
  res2 <- lcqc:::peakmark(sig = y, fder = fder, sder = sder, FD_thres = c(-1, 1), SD_thres = c(-1, 1), sig_thres = 1e6)
  expect_equal(ncol(res2), 18)
})

test_that("chrom_derlims() gives finite thresholds without peak regions and with an all-zero noise baseline (V62)", {
  set.seed(3)
  fd <- rnorm(200); sd <- rnorm(200)
  res <- chrom_derlims(x = data.frame(start = integer(0), end = integer(0)), fder = fd, sder = sd)
  expect_true(all(is.finite(c(res$FD, res$SD))))
  #Every non-peak derivative value exactly zero (flat zero baseline around one peak)
  fd0 <- c(rep(0, 90), rnorm(20, 0, 50), rep(0, 90)); sd0 <- c(rep(0, 90), rnorm(20, 0, 50), rep(0, 90))
  res0 <- chrom_derlims(x = data.frame(start = 85, end = 115), fder = fd0, sder = sd0)
  expect_true(all(is.finite(c(res0$FD, res0$SD))))
})

test_that("z_optim() works on very short signals (V62)", {
  set.seed(5)
  x <- gauss(1:50, 25, 3, 100) + rnorm(50)
  expect_error(utils::capture.output(z_optim(x, lag_rng = c(0.008, 0.01, 0.012), thres_rng = c(2.4, 3, 3.6))), NA)
})

test_that("grp_pks() handles a single peak (V62)", {
  res <- lcqc:::grp_pks(10, 20, NA)
  expect_equal(res$group, 1)
})

test_that("chrom_detect() stops with a plain-language 'lcqc_detect_error' on inputs without peaks (V62)", {
  t <- seq(0, 10, by = 0.01)
  expect_error(utils::capture.output(chrom_detect(data.frame(Time = t, Signal = 0), plotset = "none")), class = "lcqc_detect_error")
  expect_error(utils::capture.output(chrom_detect(data.frame(Time = t, Signal = 5), plotset = "none")), class = "lcqc_detect_error")
  expect_error(utils::capture.output(chrom_detect(data.frame(Time = t, Signal = seq(0, 100, length.out = length(t))), plotset = "none")),
               class = "lcqc_detect_error")
  e <- tryCatch(utils::capture.output(chrom_detect(data.frame(Time = t, Signal = 0), plotset = "none")), error = function(e) e)
  expect_match(conditionMessage(e), "constant")
  expect_error(utils::capture.output(chrom_detect(data.frame(Time = t, Signal = 1), trange = c(20, 30), plotset = "none")),
               class = "lcqc_detect_error")
})

#App-like settings (tab 4 defaults: z-score amplitude limit with narrow lags, FastChrom on)
app_detect <- function(ch, rej = c(wd = "auto", pa = NA, sn = NA, ht = NA)) {
  chrom_detect(chrom = ch, vars = names(ch)[1:2], sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
               der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = rej, mpts = c(3, 3), crosspts = c(2, 2), fchrom = 1,
               rej_logic = c("OR", "OR"), plotset = "none",
               zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005)))
}
#Result of a detection run, or the condition it stopped with
detect_or_error <- function(expr) {
  res <- NULL
  utils::capture.output(res <- tryCatch(with_time_limit(expr, 120), error = function(e) e))
  res
}
expect_no_internal_error <- function(res) {
  if(inherits(res, "error")) expect_s3_class(res, "lcqc_detect_error") else expect_true(nrow(res$results$Peak_Extents) >= 1)
}

test_that("chrom_detect() works on an exact-zero baseline, one peak, a short trace and missing values (V62)", {
  t <- seq(0, 4.2, length.out = 501)
  y <- gauss(t, 1, 0.04, 1000) + gauss(t, 2.5, 0.06, 400)
  y[y < 0.5] <- 0
  ch <- data.frame(Time = t, Signal = y)
  r <- detect_or_error(app_detect(ch, rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))
  expect_false(inherits(r, "error"))
  expect_true(all(sapply(c(1, 2.5), function(a) any(abs(r$results$Peak_Extents$rt_finmax - a) < 0.02))))
  expect_no_internal_error(detect_or_error(app_detect(ch)))
  expect_no_internal_error(detect_or_error(chrom_detect(ch, plotset = "none")))
  #A single peak on noise (grp_pks() used to fail on one peak)
  set.seed(11)
  t2 <- seq(0, 10, by = 0.01)
  ch1 <- data.frame(Time = t2, Signal = gauss(t2, 5, 0.1, 100) + rnorm(length(t2), 0, 0.5))
  r1 <- detect_or_error(chrom_detect(ch1, plotset = "none"))
  expect_false(inherits(r1, "error"))
  expect_true(any(abs(r1$results$Peak_Extents$rt_finmax - 5) < 0.03))
  #A 50-point trace (z-score lag of 0 points used to fail)
  t3 <- seq(1, 3.5, length.out = 50)
  ch3 <- data.frame(Time = t3, Signal = 500 + gauss(t3, 2.2, 0.1, 28000) + gauss(t3, 3, 0.1, 9000))
  expect_no_internal_error(detect_or_error(app_detect(ch3)))
  expect_no_internal_error(detect_or_error(chrom_detect(ch3, plotset = "none")))
  #Missing and infinite values are dropped
  ch4 <- ch1; ch4$Signal[c(300, 700)] <- c(NA, Inf)
  r4 <- detect_or_error(chrom_detect(ch4, plotset = "none"))
  expect_false(inherits(r4, "error"))
  expect_equal(nrow(r4$results$Chromatogram), nrow(ch4) - 2)
  expect_true(any(abs(r4$results$Peak_Extents$rt_finmax - 5) < 0.03))
})

test_that("chrom_detect() works when peak regions cover (almost) the whole selected range (V62)", {
  #A window that starts just before a step up to a rising baseline: the z-score regions (plus the recovered peak regions)
  #cover every point, which left no points for the derivative noise estimate (NaN thresholds -> 'arguments imply
  #differing number of rows' in peakmark with the app's settings)
  set.seed(1)
  t <- seq(5, 20, length.out = 1407)
  y <- ifelse(seq_along(t) <= 20, 10, 500 + 30 * (t - 5)) + gauss(t, 16, 0.08, 4e5) + gauss(t, 17.3, 0.08, 9e4) + rnorm(length(t), 0, 1)
  ch <- data.frame(Time = t, Signal = y)
  for(r in list(detect_or_error(app_detect(ch)), detect_or_error(chrom_detect(ch, plotset = "none")))) {
    expect_false(inherits(r, "error"))
    if(!inherits(r, "error")) expect_true(all(sapply(c(16, 17.3), function(a) any(abs(r$results$Peak_Extents$rt_finmax - a) < 0.05))))
  }
})
#Regression tests for the detection pipeline fixes of fix round 3 (PIPE lane):
#  A18 chrom_detect() still ended in internal R errors on some valid inputs (narrow windows, a single ApexTrack
#      baseline, a peak without inflection points, slopes that could not be measured, a window whose signal is
#      entirely below zero); every such input now gives peaks or a plain-language 'lcqc_detect_error'.
#      Also: the peak width/area filter used to be applied to the wrong rows once a peak with a top below zero
#      had been removed.
#  A19/A22 degenerate inputs (no usable points, text columns, unsorted time, a missing end of the time range)
#      now stop with a message that names the real cause, or are handled consistently.
#  A21 the information line about removed missing values is a line of its own.
#  E09 the messages of the height/S/N and width/area filters read as plain advice.
#All data below is synthetic; the real-file block is skipped when the developer's test files are absent.

fix3_gauss <- function(t, mu, s, h) h * exp(-(t - mu)^2 / (2 * s^2))

#Run quietly with a time limit; return the result or the condition it stopped with
fix3_run <- function(expr, secs = 120) {
  res <- NULL
  setTimeLimit(elapsed = secs, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  utils::capture.output(res <- tryCatch(suppressWarnings(expr), error = function(e) e))
  res
}
#App-like settings (tab 4 defaults: z-score amplitude limit with narrow lags, FastChrom on, no filters)
fix3_app <- function(ch, rej = c(wd = NA, pa = NA, sn = NA, ht = NA), ...) {
  chrom_detect(chrom = ch, vars = names(ch)[1:2], sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
               der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = rej, mpts = c(3, 3), crosspts = c(2, 2), fchrom = 1,
               rej_logic = c("OR", "OR"), plotset = "none", trange = range(ch[, 1]),
               zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005)), ...)
}
fix3_ok_or_plain <- function(res) {
  if(inherits(res, "error")) expect_s3_class(res, "lcqc_detect_error") else expect_true(nrow(res$results$Peak_Extents) >= 1)
}
fix3_msg <- function(res) if(inherits(res, "error")) conditionMessage(res) else ""

#--- A18: internal errors ---------------------------------------------------------------------------------------
test_that("find_fused() handles a single ApexTrack baseline (A18)", {
  #One baseline from point 60 to 299: seq(60) used to make the loop compare lines that do not exist
  inp <- list(initial = data.frame(end_l = 1, str_l = 50, str_r = 70, end_r = 400), starts = 60, ends = 299,
              slopes = 0.1, intercepts = 1)
  res <- lcqc:::find_fused(inp, rtime = seq(0, 10, length.out = 400), sdmax = 100, sigmin = 200)
  expect_true(all(is.na(res$bounds)))
})

test_that("A short single peak on noise is detected (A18: find_fused failed)", {
  set.seed(2)
  tk <- seq(2.5, 3.5, length.out = 62)
  ch <- data.frame(Time = tk, Signal = fix3_gauss(tk, 3, 0.08, 1000) + rnorm(62, 0, 2))
  for(r in list(fix3_run(chrom_detect(ch, plotset = "none")), fix3_run(fix3_app(ch)))) {
    expect_false(inherits(r, "error"))
    if(!inherits(r, "error")) expect_true(any(abs(r$results$Peak_Extents$rt_finmax - 3) < 0.03))
  }
})

test_that("A peak whose inflection point slopes cannot be measured does not stop detection (A18: apexbnds)", {
  #'apexbnds' with an inflection point at the first data point: the slope there cannot be interpolated
  t <- seq(0, 2, length.out = 201)
  y <- fix3_gauss(t, 0.1, 0.1, 100)
  d <- chrom_deriv(t, y)
  expect_error(suppressWarnings(lcqc:::apexbnds(end_l = 1, str_l = 1, str_r = 21, end_r = 201, rtime = t, sig = y, fder = d[[1]], sder = d[[2]],
                                                liftoff = 0, touchdown = 0.1)), NA)
})

test_that("Noisy ramps give peaks or a plain message (A18: inf_refine got a logical NA, apexbnds an NA slope)", {
  t <- seq(0, 10, by = 0.01)
  for(s in c(6, 7, 13)) {
    set.seed(s)
    ramp <- data.frame(Time = t, Signal = t * 10 + rnorm(length(t), 0, 0.5))
    fix3_ok_or_plain(fix3_run(chrom_detect(ramp, plotset = "none")))
    fix3_ok_or_plain(fix3_run(fix3_app(ramp)))
  }
})

test_that("A window whose signal lies entirely below zero gives its peaks, as on a zero baseline (A18: grp_pks on no peaks)", {
  #(this window used to stop with a plain message, because peaks whose top lies below zero were removed: a real peak is now kept
  #whatever the signal level, as detection should not depend on a signal offset; only peaks within the noise are removed there)
  set.seed(7)
  t <- seq(0, 10, by = 0.01)
  y <- fix3_gauss(t, 3, 0.08, 1000) + fix3_gauss(t, 5, 0.1, 600) + fix3_gauss(t, 7.5, 0.12, 300) + rnorm(length(t), 0, 2) - 5000
  ch <- data.frame(Time = t, Signal = y)
  for(r in list(fix3_run(chrom_detect(ch, plotset = "none")), fix3_run(fix3_app(ch)))) {
    expect_false(inherits(r, "error"))
    if(!inherits(r, "error")) expect_true(all(sapply(c(3, 5, 7.5), function(a) any(abs(r$results$Peak_Extents$rt_finmax - a) < 0.05))))
  }
  #The same trace on a zero baseline gives the three peaks
  r0 <- fix3_run(chrom_detect(data.frame(Time = t, Signal = y + 5000), plotset = "none"))
  expect_false(inherits(r0, "error"))
})

test_that("The width filter removes the right peaks after a peak with a top below zero was dropped (A18)", {
  #A small peak on a negative baseline section (its top is below zero), then a narrow peak and two wide peaks.
  #The width filter must remove the narrow peak only; the old code applied its decisions to the wrong rows.
  set.seed(2)
  t <- seq(0, 10, by = 0.01)
  base <- -1000 + 1000 / (1 + exp(-(t - 2.5) * 6))
  y <- base + fix3_gauss(t, 1.2, 0.12, 100) + fix3_gauss(t, 4, 0.03, 500) + fix3_gauss(t, 6, 0.15, 500) + fix3_gauss(t, 8, 0.15, 400) +
    rnorm(length(t), 0, 1)
  ch <- data.frame(Time = t, Signal = y)
  r <- fix3_run(fix3_app(ch, rej = c(wd = 15, pa = NA, sn = NA, ht = NA)))
  expect_false(inherits(r, "error"))
  if(!inherits(r, "error")) {
    rts <- r$results$Peak_Extents$rt_finmax
    expect_false(any(abs(rts - 4) < 0.05))
    expect_true(any(abs(rts - 6) < 0.05))
    expect_true(any(abs(rts - 8) < 0.05))
    expect_false(anyNA(r$results$Peak_Extents$ind_starts))
  }
})

test_that("Short single-peak traces give peaks or a plain message, never an internal error (A18)", {
  for(s in c(2, 3)) for(k in c(49, 62, 63)) {
    set.seed(s)
    tk <- seq(2.5, 3.5, length.out = k)
    ch <- data.frame(Time = tk, Signal = fix3_gauss(tk, 3, 0.08, 1000) + rnorm(k, 0, 2))
    fix3_ok_or_plain(fix3_run(chrom_detect(ch, plotset = "none")))
    fix3_ok_or_plain(fix3_run(fix3_app(ch)))
  }
})

#--- E09: filter messages ---------------------------------------------------------------------------------------
test_that("Filters that remove every peak say so in plain words (E09)", {
  t <- seq(0, 10, by = 0.01)
  ch <- data.frame(Time = t, Signal = fix3_gauss(t, 3, 0.08, 1000) + fix3_gauss(t, 5, 0.1, 600))
  r1 <- fix3_run(chrom_detect(ch, rej = c(wd = NA, pa = NA, sn = NA, ht = 1e9), plotset = "none"))
  expect_s3_class(r1, "lcqc_detect_error")
  expect_match(fix3_msg(r1), "peak filters (height, S/N, width and area) removed all peaks", fixed = TRUE)
  r2 <- fix3_run(chrom_detect(ch, rej = c(wd = 1e6, pa = NA, sn = NA, ht = NA), plotset = "none"))
  expect_s3_class(r2, "lcqc_detect_error")
  expect_match(fix3_msg(r2), "peak filters (height, S/N, width and area) removed all peaks", fixed = TRUE)
  for(m in c(fix3_msg(r1), fix3_msg(r2))) {
    expect_match(m, "run peak detection again", fixed = TRUE)
    expect_false(grepl("function", m))
  }
})

#--- A19 / A22: degenerate inputs -------------------------------------------------------------------------------
test_that("Inputs without usable points or with text columns name the real cause (A19, A22)", {
  t <- seq(0, 10, by = 0.01)
  for(ch in list(data.frame(Time = t, Signal = NA_real_), data.frame(Time = t, Signal = NA), data.frame(Time = NA_real_, Signal = t),
                 data.frame(Time = t, Signal = Inf))) {
    for(r in list(fix3_run(chrom_detect(ch, plotset = "none")), fix3_run(fix3_app(ch)))) {
      expect_s3_class(r, "lcqc_detect_error")
      expect_match(fix3_msg(r), "no usable data points", fixed = TRUE)
    }
  }
  r <- fix3_run(chrom_detect(data.frame(Time = t, Signal = numeric(length(t)))[0, ], plotset = "none"))
  expect_s3_class(r, "lcqc_detect_error")
  expect_match(fix3_msg(r), "no usable data points", fixed = TRUE)
  #A text column chosen as signal (e.g. a comment column of a CSV file)
  for(ch in list(data.frame(Time = t, Comment = "ok"), data.frame(Time = as.character(t), Signal = as.character(t)))) {
    for(r in list(fix3_run(chrom_detect(ch, vars = names(ch), plotset = "none")), fix3_run(fix3_app(ch)))) {
      expect_s3_class(r, "lcqc_detect_error")
      expect_match(fix3_msg(r), "must contain numbers", fixed = TRUE)
    }
  }
  #A genuinely empty time range keeps its own message
  r <- fix3_run(chrom_detect(data.frame(Time = t, Signal = fix3_gauss(t, 3, 0.1, 100)), trange = c(20, 30), plotset = "none"))
  expect_match(fix3_msg(r), "retention time range", fixed = TRUE)
})

test_that("Unsorted, reversed or constant time columns are reported as such; repeated times are accepted (A22)", {
  set.seed(3)
  t <- seq(0, 10, by = 0.01); n <- length(t)
  y <- fix3_gauss(t, 3, 0.08, 1000) + fix3_gauss(t, 5, 0.1, 600) + rnorm(n, 0, 2)
  o <- sample(n)
  for(ch in list(data.frame(Time = t[o], Signal = y[o]), data.frame(Time = rev(t), Signal = y), data.frame(Time = 1, Signal = y))) {
    r <- fix3_run(chrom_detect(ch, plotset = "none"))
    expect_s3_class(r, "lcqc_detect_error")
    expect_match(fix3_msg(r), "retention time values must increase", fixed = TRUE)
  }
  tt <- t; tt[301:302] <- tt[301]
  r <- fix3_run(chrom_detect(data.frame(Time = tt, Signal = y), plotset = "none"))
  expect_false(inherits(r, "error"))
})

test_that("A missing end of the time range means the end of the data, with or without missing values (A22)", {
  set.seed(3)
  t <- seq(0, 10, by = 0.01); n <- length(t)
  y <- fix3_gauss(t, 3, 0.08, 1000) + fix3_gauss(t, 5, 0.1, 600) + fix3_gauss(t, 7.5, 0.12, 300) + rnorm(n, 0, 2)
  r1 <- fix3_run(chrom_detect(data.frame(Time = t, Signal = y), trange = c(NA, 6), plotset = "none"))
  y2 <- y; y2[900] <- NA
  r2 <- fix3_run(chrom_detect(data.frame(Time = t, Signal = y2), trange = c(NA, 6), plotset = "none"))
  for(r in list(r1, r2)) {
    expect_false(inherits(r, "error"))
    if(!inherits(r, "error")) {
      expect_equal(range(r$results$Chromatogram$Time), c(0, 6))
      expect_true(all(sapply(c(3, 5), function(a) any(abs(r$results$Peak_Extents$rt_finmax - a) < 0.03))))
    }
  }
})

test_that("A data.table input is accepted (A18 edge inputs)", {
  set.seed(3)
  t <- seq(0, 10, by = 0.01)
  df <- data.frame(Time = t, Signal = fix3_gauss(t, 3, 0.08, 1000) + fix3_gauss(t, 5, 0.1, 600) + rnorm(length(t), 0, 2))
  r0 <- fix3_run(chrom_detect(df, plotset = "none"))
  r1 <- fix3_run(chrom_detect(data.table::as.data.table(df), plotset = "none"))
  expect_false(inherits(r1, "error"))
  if(!inherits(r1, "error")) expect_equal(r1$results$Peak_Extents, r0$results$Peak_Extents)
})

#--- A21: information lines -------------------------------------------------------------------------------------
test_that("The note on removed missing values is a line of its own (A21)", {
  set.seed(3)
  t <- seq(0, 10, by = 0.01)
  y <- fix3_gauss(t, 3, 0.08, 1000) + fix3_gauss(t, 5, 0.1, 600) + rnorm(length(t), 0, 2)
  y[c(100, 200, 300)] <- NA
  r <- fix3_run(chrom_detect(data.frame(Time = t, Signal = y), trange = c(1, 9), plotset = "none"))
  expect_false(inherits(r, "error"))
  lines <- strsplit(r$results$information, "\n", fixed = TRUE)[[1]]
  expect_true("3 data points with a missing or infinite time or signal value were removed." %in% lines)
  expect_true(any(grepl("^The chromatogram was truncated between RT thresholds: 1, 9\\.$", lines)))
  #Without missing values the information starts with the truncation line, as before
  r2 <- fix3_run(chrom_detect(data.frame(Time = t, Signal = ifelse(is.na(y), 0, y)), trange = c(1, 9), plotset = "none"))
  expect_match(r2$results$information, "^The chromatogram was truncated between RT thresholds: 1, 9\\.\n")
})

#--- Real files (developer's test data only) --------------------------------------------------------------------
test_that("Narrow EIC windows of real GC-MS files give peaks or a plain message (A18)", {
  skip_on_cran()
  fs <- test_chrom_files("GC-MS", "qgd")
  for(f in utils::head(fs, 3)) {
    x <- suppressWarnings(read_shim_bin(f, mz = c(41, 57, 93, 136, 204)))
    for(nm in setdiff(names(x$chromatogram), "TIC")) {
      d <- as.data.frame(x$chromatogram[[nm]])[, 1:2]; names(d) <- c("Time", "Signal")
      for(w in c(5, 11, 17, 29, 35)) {
        win <- d[d$Time >= w & d$Time <= w + 2, ]
        rownames(win) <- NULL
        if(nrow(win) < 50) next
        fix3_ok_or_plain(fix3_run(fix3_app(win)))
        fix3_ok_or_plain(fix3_run(chrom_detect(win, plotset = "none")))
      }
    }
  }
})

test_that("Max Plot fallback re-estimates both threshold pairs from all points (A20, Shimadzu sample data)", {
  skip_on_cran()
  d <- .env_dirs("LCQC_TEST_VENDOR_LC", "")
  skip_if(!length(d), "Shimadzu LabSolutions LC sample data not available (set LCQC_TEST_VENDOR_LC).")
  f <- list.files(d, pattern = "^PDA_Demo_Data-001[.]lcd$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  skip_if(!length(f), "PDA_Demo_Data-001.lcd not found in LCQC_TEST_VENDOR_LC.")
  x <- suppressWarnings(read_shim_bin(f[1]))
  skip_if(is.null(x$chromatogram[["Max Plot"]]), "No Max Plot in the sample file.")
  mp <- as.data.frame(x$chromatogram[["Max Plot"]])[, 1:2]; names(mp) <- c("Time", "Signal")
  r <- fix3_run(fix3_app(mp))
  expect_false(inherits(r, "error"))
  if(!inherits(r, "error")) {
    #Max Plot with the app settings: the peak regions cover almost every point, so both threshold pairs are
    #re-estimated from all points and the 6 main peaks are left. (Fix round 3 kept the second-derivative pair of the
    #peak regions, which gave 19 peaks here; fix round 4 took that back: the extra peaks were baseline noise.)
    expect_lte(nrow(r$results$Peak_Extents), 8)
    expect_match(r$results$information, "covered (almost) the whole chromatogram", fixed = TRUE)
    #The five peaks of the 254 nm channel's vendor peak table are still found
    expect_true(all(sapply(c(2.28, 2.58, 2.81, 3.08, 3.88), function(a) any(abs(r$results$Peak_Extents$rt_finmax - a) < 0.03))))
  }
})
#Regression tests for the detection pipeline fixes of fix round 4 (PIPE lane):
#  A15 z_optim() stopped with the internal error 'undefined columns selected' when no z-score run flagged any peak
#      region (e.g. a very short retention time window with the app's z-score settings); all runs are now kept, the
#      lowest lag and threshold are used and no peak region is returned.
#  A16-A19 When the peak regions cover (almost) the whole chromatogram, BOTH derivative threshold pairs are estimated
#      from all data points again (round 3 had kept a pair from the few baseline points left, which let baseline noise
#      through as peaks); the information line therefore describes what was done.
#  A20 When the peak width/area filter removes the last peaks after peaks with a top below zero were dropped, the
#      message names the negative baseline as the likely cause.
#All data below is synthetic; the sample-data block is skipped when Shimadzu's LabSolutions sample files are absent.

fix4p_gauss <- function(t, mu, s, h) h * exp(-(t - mu)^2 / (2 * s^2))
fix4p_run <- function(expr, secs = 120) {
  res <- NULL
  setTimeLimit(elapsed = secs, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  utils::capture.output(res <- tryCatch(suppressWarnings(expr), error = function(e) e))
  res
}
#App-like settings (tab 4 defaults: z-score amplitude limit with narrow lags, FastChrom on, no filters)
fix4p_app <- function(ch, rej = c(wd = NA, pa = NA, sn = NA, ht = NA), wd_auto = FALSE) {
  if(wd_auto) rej <- c(wd = "auto", pa = NA, sn = NA, ht = NA)
  chrom_detect(chrom = ch, vars = names(ch)[1:2], sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
               der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = rej, mpts = c(3, 3), crosspts = c(2, 2), fchrom = 1,
               rej_logic = c("OR", "OR"), plotset = "none", trange = range(ch[, 1]),
               zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005)))
}
fix4p_ok_or_plain <- function(res) {
  if(inherits(res, "error")) expect_s3_class(res, "lcqc_detect_error") else expect_true(nrow(res$results$Peak_Extents) >= 1)
}
fix4p_msg <- function(res) if(inherits(res, "error")) conditionMessage(res) else ""

#--- A15 ---------------------------------------------------------------------------------------------------------
test_that("z_optim() returns no peak region (instead of an internal error) when no z-score run flags one (A15)", {
  x <- 800 * exp(-seq(0, 0.28, length.out = 27) / 0.1) + 10
  zo <- NULL
  expect_error(utils::capture.output(zo <- z_optim(x, lag_rng = c(0.008, 0.01, 0.012), thres_rng = c(2.4, 3, 3.6),
                                                   peak_thres = 0.02, noise_thres = 0.005)), NA)
  expect_equal(nrow(zo$Peak_Limits), 0)
  expect_equal(names(zo), c("Peak_Limits", "Best_ZScore_Run"))
  #the lowest lag and threshold of the grid are used
  expect_equal(unname(zo$Best_ZScore_Run$params[1:2]), c(1, 2.4))
  #signals with peak regions are not affected
  zs <- z_optim(simlc1[, "Signal"])
  expect_gt(nrow(zs$Peak_Limits), 0)
})

test_that("Short windows with the app's z-score settings give peaks or a plain message (A15)", {
  #A short random trace (132 points, one small peak) on which every z-score run of the app settings flagged nothing
  set.seed(20261201)
  nn <- sample(c(5:60, 60:400, 400:3000), 1); tt <- seq(0, runif(1, 0.2, 30), length.out = nn)
  y <- rnorm(nn, runif(1, -2000, 2000), 10^runif(1, -2, 2)) + runif(1, -50, 50) * tt / max(tt)
  for(p in seq_len(sample(0:6, 1))) y <- y + fix4p_gauss(tt, runif(1, 0, max(tt)), max(tt) * 10^runif(1, -3, -0.7), 10^runif(1, 0, 5))
  if(runif(1) < 0.15) y <- round(abs(y))
  if(runif(1) < 0.1) y[sample(nn, max(1, nn %/% 50))] <- NA
  ch <- data.frame(Time = tt, Signal = y)
  for(auto in c(TRUE, FALSE)) {
    r <- fix4p_run(fix4p_app(ch, wd_auto = auto))
    fix4p_ok_or_plain(r)
    expect_false(grepl("undefined columns", fix4p_msg(r)))
  }
  #Narrow windows around a peak top
  for(k in c(27, 41, 51, 61, 81)) for(s in 1:3) {
    set.seed(s)
    tk <- seq(2.9, 3.1, length.out = k)
    w <- data.frame(Time = tk, Signal = fix4p_gauss(tk, 3 + (s - 2) * 0.02, 0.05, 1000) + rnorm(k, 0, 2))
    r <- fix4p_run(fix4p_app(w))
    fix4p_ok_or_plain(r)
    expect_false(grepl("undefined columns", fix4p_msg(r)))
  }
})

#--- A16-A19 -----------------------------------------------------------------------------------------------------
#The fallback is reached when a threshold pair from the peak regions is not finite. A wrapped chrom_derlims() makes
#the peak-region call return one finite (and much laxer) pair and one missing pair, as on some Max Plot traces.
fix4p_partial <- function(keep) {
  real <- lcqc::chrom_derlims
  calls <- list()
  wrap <- function(x, y = NULL, fder, sder, method = "ncore", outs = "iqr", sens = c(3, 1), zeros = TRUE) {
    r <- real(x = x, y = y, fder = fder, sder = sder, method = method, outs = outs, sens = sens, zeros = zeros)
    if(NROW(x) > 0) {
      drop <- setdiff(c("FD", "SD"), keep)
      r[[keep]] <- r[[keep]] / 10
      r[[drop]][] <- NA_real_
    }
    calls[[length(calls) + 1]] <<- r
    r
  }
  testthat::local_mocked_bindings(chrom_derlims = wrap, .package = "lcqc")
  set.seed(3)
  t <- seq(0, 10, by = 0.01)
  ch <- data.frame(Time = t, Signal = fix4p_gauss(t, 2, 0.08, 1000) + fix4p_gauss(t, 4, 0.1, 600) + fix4p_gauss(t, 7, 0.12, 300) + rnorm(length(t), 0, 1))
  res <- fix4p_run(chrom_detect(ch, plotset = "none"))
  list(res = res, calls = calls)
}

test_that("Both derivative threshold pairs come from all data points when the peak regions cover the chromatogram (A16-A19)", {
  for(keep in c("FD", "SD")) {
    o <- fix4p_partial(keep)
    expect_false(inherits(o$res, "error"), info = keep)
    skip_if(inherits(o$res, "error"))
    expect_length(o$calls, 2)
    allp <- o$calls[[2]]
    rr <- o$res$results
    #the finite (laxer) pair from the peak regions is NOT kept: both pairs are the all-points pairs
    expect_equal(unname(rr$Derivative_Limits$FD), unname(c(max(allp$FD), min(allp$FD))), info = keep)
    expect_equal(unname(rr$Derivative_Limits$SD), unname(c(max(allp$SD), min(allp$SD))), info = keep)
    expect_false(isTRUE(all.equal(unname(rr$Derivative_Limits[[keep]]), unname(rev(o$calls[[1]][[keep]])))), info = keep)
    #the noise table holds the all-points noise of both derivatives
    expect_equal(unname(as.list(rr$Derivative_Noise)), unname(allp$noise), info = keep)
    #and the information line says so
    expect_match(rr$information, "The detected peak regions covered (almost) the whole chromatogram, so derivative noise was estimated from all data points.",
                 fixed = TRUE)
  }
})

test_that("Max Plot of a LabSolutions sample file: the fallback no longer adds baseline noise peaks (A16-A18)", {
  skip_on_cran()
  d <- .env_dirs("LCQC_TEST_VENDOR_LC", "")
  skip_if(!length(d), "Shimadzu LabSolutions LC sample data not available (set LCQC_TEST_VENDOR_LC).")
  f <- list.files(d, pattern = "^PDA_Demo_Data-00[1-7][.]lcd$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  skip_if(!length(f), "PDA_Demo_Data-00x.lcd not found in LCQC_TEST_VENDOR_LC.")
  for(fi in f) {
    x <- suppressWarnings(read_shim_bin(fi))
    if(is.null(x$chromatogram[["Max Plot"]])) next
    mp <- as.data.frame(x$chromatogram[["Max Plot"]])[, 1:2]; names(mp) <- c("Time", "Signal")
    r <- fix4p_run(fix4p_app(mp))
    expect_false(inherits(r, "error"), info = basename(fi))
    if(inherits(r, "error")) next
    rr <- r$results
    #Six to eight main peaks; round 3 reported 14-20 here, most of them noise spikes on the baseline
    expect_lte(nrow(rr$Peak_Extents), 8)
    if(grepl("covered (almost)", rr$information, fixed = TRUE)) {
      #both noise columns come from all points (a pair from the peak regions rested on about 8 baseline points)
      expect_gt(min(colSums(!is.na(rr$Derivative_Noise))), 100)
    }
    if(grepl("PDA_Demo_Data-001", basename(fi), fixed = TRUE)) {
      expect_match(rr$information, "covered (almost) the whole chromatogram", fixed = TRUE)
      #The five peaks of the 254 nm channel's vendor peak table are found
      expect_true(all(sapply(c(2.28, 2.58, 2.81, 3.08, 3.88), function(a) any(abs(rr$Peak_Extents$rt_finmax - a) < 0.03))))
    }
  }
})

#--- A20 ---------------------------------------------------------------------------------------------------------
test_that("The width/area filter message after real peaks with a top below zero (A20)", {
  t <- seq(0, 10, by = 0.01)
  set.seed(2)
  neg <- data.frame(Time = t, Signal = -1000 + fix4p_gauss(t, 2, 0.08, 400) + fix4p_gauss(t, 4, 0.08, 500) +
                      fix4p_gauss(t, 6, 0.1, 3000) + rnorm(length(t), 0, 2))
  #(the two peaks whose top lies below zero are 100 times the noise: they are now kept, as detection does not depend on a signal offset,
  #and removed by the width filter like the others, so the message is the plain filter message; the message naming a negative
  #baseline is left for peaks below zero that do not rise above the noise)
  newmsg <- "The peak filters (height, S/N, width and area) removed all peaks. Lower these thresholds (or switch them off) and run peak detection again."
  for(r in list(fix4p_run(chrom_detect(neg, rej = c(wd = 1e6, pa = NA, sn = NA, ht = NA), plotset = "none")),
                fix4p_run(fix4p_app(neg, rej = c(wd = 1e6, pa = NA, sn = NA, ht = NA))))) {
    expect_s3_class(r, "lcqc_detect_error")
    expect_identical(fix4p_msg(r), newmsg)
    expect_false(grepl("function", fix4p_msg(r)))
  }
  #With the filter off the peak above zero is found
  r0 <- fix4p_run(chrom_detect(neg, rej = c(wd = NA, pa = NA, sn = NA, ht = NA), plotset = "none"))
  expect_false(inherits(r0, "error"))
  #Without tops below zero the message is unchanged
  pos <- data.frame(Time = t, Signal = fix4p_gauss(t, 3, 0.08, 1000) + fix4p_gauss(t, 5, 0.1, 600))
  r2 <- fix4p_run(chrom_detect(pos, rej = c(wd = 1e6, pa = NA, sn = NA, ht = NA), plotset = "none"))
  expect_identical(fix4p_msg(r2), "The peak filters (height, S/N, width and area) removed all peaks. Lower these thresholds (or switch them off) and run peak detection again.")
})

# --- a kept peak takes over the boundary of a rejected shoulder -----------------------------------------------

test_that("a peak whose front shoulder is rejected by the width filter starts at the shoulder's start, not on its own flank", {
  #(a synthetic peak with a narrow fused front peak, removed by a width filter (in data points) between the two widths: the bundled example used
  #before no longer has a front shoulder that the automatic width filter rejects)
  set.seed(3); t <- seq(0, 10, by = 1/600)
  d <- data.frame(Time = t, Signal = fix4p_gauss(t, 5, 0.05, 1000) + fix4p_gauss(t, 4.85, 0.012, 200) + fix4p_gauss(t, 2, 0.05, 300) +
                    fix4p_gauss(t, 8, 0.05, 400) + rnorm(length(t)))
  q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
  det <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none", rej = c(wd = 30, pa = NA, sn = NA, ht = NA)))
  all <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none", rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))
  pe <- det$results$Peak_Extents; pa <- all$results$Peak_Extents
  k <- which.min(abs(pe$rt_finmax - 5)); ka <- which.min(abs(pa$rt_finmax - 5))
  expect_equal(nrow(pa), nrow(pe) + 1)
  expect_true(pa$ptype[ka - 1] %in% c("S", "F"))
  expect_equal(pe$rt_starts[k], pa$rt_starts[ka - 1])                            #the shoulder's start
  expect_lt(d[[2]][pe$ind_starts[k]], 0.05 * d[[2]][pe$ind_finmax[k]])            #on the baseline, not on the flank
  expect_equal(pe$rt_ends[k], pa$rt_ends[ka])                                    #the other boundary is unchanged
})

# --- a shoulder on the tail of the last peak group is kept as a shoulder --------------------------------------

test_that("a 45 % tail shoulder of the last peak group is typed S like the same shoulder in the earlier groups, not merged", {
  #(its neighbour's ApexTrack end fell on the shoulder's inflection point: the shoulder, without a top of its own, was typed B and
  #then merged into its neighbour as no real peak, while the same shoulder in the earlier groups was listed as S)
  #(2.3 sigma apart: at the start of this fix the last group's shoulder was lost on 4 of 4 seeds, the others were S)
  set.seed(1)
  t <- seq(0, 11, by = 1/600)
  mu <- c(2, 2.069, 5, 5.069, 8, 8.069)
  y <- rowSums(sapply(seq_along(mu), function(i) fix4p_gauss(t, mu[i], 0.03, c(1000, 450)[(i - 1) %% 2 + 1])))
  res <- fix4p_run(fix4p_app(data.frame(Time = t, Signal = y + rnorm(length(t)))))
  expect_false(inherits(res, "error"))
  pe <- res$results$Peak_Extents
  for(m in mu[c(2, 4, 6)]) {
    k <- which.min(abs(pe$rt_finmax - m))
    expect_lt(abs(pe$rt_finmax[k] - m), 0.02)
    expect_identical(pe$ptype[k], "S")
    expect_identical(pe$ind_starts[k], pe$ind_ends[k - 1])
  }
})
