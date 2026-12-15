test_that("find_peaks() works", {
  vec <- c(1,2,3,2,1,1,2,1)
  expect_equal(find_peaks(vec, m = 3), c(3,7))
  expect_equal(find_peaks(-vec, m = 3), c(5,6))
})

test_that("noise_calc() gives the peak-to-peak noise h of stretches outside the peaks, independent of the sampling rate (H5)", {
  nc <- getFromNamespace("noise_calc", "lcqc")
  #the same noise in time sampled at 1200 to 30000 points, with the peak width (in points) growing with the rate: about the same h
  #(the former estimate, between the most similar extremes, fell from 0.024 to 0.001 with the number of points)
  h <- sapply(c(1200, 6000, 30000), function(n) { set.seed(4); e <- stats::approx(seq(0, 1, length.out = 1200), rnorm(1200), seq(0, 1, length.out = n))$y
    nc(e, NA, NA, 10*n/1200) })
  expect_lt(max(h)/min(h), 1.2)
  #white noise of sd 1 on a drift, with a peak left out: about 4.6 over stretches of 5 x 1.18 x 10 points; the drift does not count
  set.seed(1); s <- rnorm(5000) + (1:5000)/100; s[2001:2100] <- s[2001:2100] + 1000
  h <- nc(s, 2001, 2100, 10)
  expect_gt(h, 4); expect_lt(h, 5.5)
  expect_equal(attr(h, "window"), 59)
  expect_equal(attr(h, "stat"), "median")
  #a signal recorded in steps coarser than its noise (most stretches flat): one recording step (the mean over the stretches, used
  #before, gave an arbitrary h, e.g. 0.06 for a step of 1, and S/N ratios 15 times too high)
  s <- rep(0, 1000); s[c(100, 300)] <- 1
  h <- nc(s, NA, NA, 10)
  expect_equal(attr(h, "stat"), "step"); expect_equal(as.numeric(h), 1)
  #a crowded chromatogram: only short parts between the peaks, and the one long part holds a small peak that was not detected; the
  #short parts are joined, so h stays that of the noise (from the long part alone it was about twice as high)
  set.seed(3); e <- rnorm(6000); st <- seq(1, 5800, by = 125); en <- st + 99
  st <- st[-(20:21)]; en <- en[-(20:21)]; s <- e; s[2400:2600] <- s[2400:2600] + 4*exp(-(-100:100)^2/(2*20^2))
  h0 <- nc(e, st, en, 10); h <- nc(s, st, en, 10)
  expect_gt(attr(h, "nwin"), 10); expect_lt(as.numeric(h)/as.numeric(h0), 1.15); expect_gt(as.numeric(h0), 4); expect_lt(as.numeric(h0), 5.5)
  #a small peak that detection missed, in a short stretch between peaks, hardly changes h (median over several short stretches)
  set.seed(2); s <- rnorm(1000); h0 <- nc(s, c(1, 401), c(100, 1000), 10)
  s[160:220] <- s[160:220] + 15*exp(-(-30:30)^2/(2*8^2))
  expect_lt(nc(s, c(1, 401), c(100, 1000), 10)/h0, 1.2)
  #crowded peaks whose tails run on past their ends into the short parts between them: the margin next to each peak keeps the tails
  #out (joined without it, h was about 6 times that of the noise)
  set.seed(5); e <- rnorm(6000); cen <- seq(60, 5940, by = 120); s <- e
  for (k in cen) s <- s + 200*exp(-((1:6000) - k)^2/(2*10^2))
  h0 <- nc(e, cen - 25, cen + 25, 20); h <- nc(s, cen - 25, cen + 25, 20)
  expect_lt(as.numeric(h)/as.numeric(h0), 1.15); expect_gt(as.numeric(h)/as.numeric(h0), 0.85)
  #a smooth signal without noise is not taken for a quantised one: a drift alone keeps its (near-zero) median
  expect_equal(attr(nc((1:1000)/100 + 0.003*sin((1:1000)/50), NA, NA, 10), "stat"), "median")
  #no noise outside the peaks, or no stretch of 10 points outside them: NA
  expect_true(is.na(nc(rep(1, 100), NA, NA, 10)))
  expect_true(is.na(nc(rnorm(30), c(1, 16), c(15, 30), 2)))
})

test_that("ptype_class() gives every peak a type (H1)", {
  pc <- getFromNamespace("ptype_class", "lcqc")
  #peak 1 lies between two baseline boundaries, but its signal maximum is 8 points from its marker; peak 2 has its own top,
  #but a boundary is its nearest marker on the left. Both used to get no type (NA) and were dropped from the results
  b <- c(B = 10, B = 50, F = 90, B = 130)
  ty <- pc(b, infs = c(25, 36, 85, 120), sdmin = c(30, 110), sigmax = c(38, 109), fdcross = 1, fdcross_nc = 1)
  expect_identical(ty, c("B", "F"))
  #with the tops found between the inflection points (.own_max), the same types
  om <- getFromNamespace(".own_max", "lcqc")(c(30, 110), c(38, 109), c(25, 85), c(36, 120), sig = rep(1, 200))
  expect_equal(om, c(NA, 109))
  expect_identical(pc(b, c(25, 36, 85, 120), c(30, 110), c(38, 109), 1, 1, own_max = om), c("B", "F"))
})

test_that("neighbouring peaks are baseline-resolved when the signal between them returns to the baseline (H3)", {
  bs <- getFromNamespace(".base_sep", "lcqc")
  x <- 1:200
  #two resolved peaks that share a boundary on the flank of the first (as ApexTrack leaves them): separated at the lowest point
  s <- 100*exp(-(x - 60)^2/50) + 50*exp(-(x - 140)^2/50)
  r <- bs(s, c(60, 140), c(20, 80), c(80, 180))
  expect_true(r$sep[1])
  expect_equal(r$bds_l[2], r$bds_r[1] + 1)
  expect_true(r$bds_r[1] > 80 && r$bds_r[1] < 140)
  #a valley at a quarter of the peak height: still fused
  s <- 100*exp(-(x - 80)^2/200) + 100*exp(-(x - 120)^2/200)
  expect_false(bs(s, c(80, 120), c(40, 100), c(100, 160))$sep[1])
  #... unless the valley lies within the peak-to-peak noise h of the signal (on GC data the point-to-point differences
  #underestimate the noise many times, so that noise peaks next to a real one kept it from being typed B)
  expect_true(bs(s, c(80, 120), c(40, 100), c(100, 160), h = 40)$sep[1])
  expect_false(bs(s, c(80, 120), c(40, 100), c(100, 160), h = 10)$sep[1])
  #a long stretch of baseline between two peaks, with a noise dip far from both: the first peak ends where its signal comes back
  #to the baseline, the next one starts where the signal leaves it (before: both at the dip, which stretched the peaks over the
  #baseline and gave low-S/N peaks up to 2-5 times their area)
  x <- 1:1000
  s <- 100*exp(-(x - 200)^2/200) + 100*exp(-(x - 800)^2/200) + 0.01*sin(1.7*x); s[600] <- -2
  r <- bs(s, c(200, 800), c(150, 500), c(500, 850), h = 1)
  expect_true(r$sep[1])
  expect_lt(r$bds_r[1], 300); expect_gt(r$bds_l[2], 700)
  #(but never inside the inflection points of the peaks)
  r <- bs(s, c(200, 800), c(150, 500), c(500, 850), h = 1, linf = c(190, 680), rinf = c(320, 810))
  expect_gt(r$bds_r[1], 320); expect_lt(r$bds_l[2], 680)
})

test_that("Liftoff/Touchdown set every peak's boundaries, independent of a linear drift; valley drops lie at the lowest point above the group baseline (B, BL-2, BL-3, BL-5)", {
  t <- seq(0, 10, by = 0.005)
  g <- function(mu, s) exp(-(t - mu)^2/(2*s^2))
  run <- function(y, ap) { o <- NULL; invisible(capture.output(o <- suppressWarnings(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none",
                           apex_pars = ap, rej = c(wd = NA, pa = NA, sn = NA, ht = NA))))); o$results$Peak_Extents }
  set.seed(1); nz <- rnorm(length(t), 0, 1e-4)
  #an isolated peak: larger Liftoff/Touchdown give narrower boundaries (before, only fused groups used them)
  y <- 2.5 + g(5, 0.05) + nz
  p0 <- run(y, c(0, 0.5)); p5 <- run(y, c(5, 5))
  expect_equal(nrow(p0), 1); expect_equal(nrow(p5), 1)
  expect_gt(p5$ind_starts, p0$ind_starts); expect_lt(p5$ind_ends, p0$ind_ends)
  #... and they do not move with a linear drift (rising or falling)
  for(dr in c(-0.2, 0.2)) {
    pd <- run(y + dr*t, c(5, 5))
    expect_equal(c(pd$ind_starts, pd$ind_ends), c(p5$ind_starts, p5$ind_ends))
  }
  #a fused pair: the same group start/end and valley with and without drift; the valley drop is the lowest point above the group baseline
  y2 <- 2.5 + g(5, 0.05) + 0.5*g(5.25, 0.05) + nz
  f0 <- run(y2, c(0, 0.5))
  expect_equal(nrow(f0), 2); expect_equal(f0$rb_type[1], "F")
  s <- f0$ind_starts[1]; e <- f0$ind_ends[2]
  ss <- f0$ind_ends[1]
  ii <- f0$ind_finmax[1]:f0$ind_finmax[2]
  low <- ii[which.min(y2[ii] - (y2[s] + (y2[e] - y2[s])*(ii - s)/(e - s)))]
  expect_lte(abs(ss - low), 1)
  for(dr in c(-0.2, 0.2)) {
    fd <- run(y2 + dr*t, c(0, 0.5))
    expect_equal(c(fd$ind_starts[1], fd$ind_ends[1], fd$ind_ends[2]), c(s, ss, e))
  }
})

test_that("boundaries do not run out along a curved (humped) baseline: the Liftoff/Touchdown thresholds are floored at the slope noise", {
  t <- seq(0, 10, by = 0.005)
  set.seed(2); y <- 60*exp(-(t - 5)^2/(2*2^2)) + 100*exp(-(t - 6)^2/(2*0.05^2)) + rnorm(length(t), 0, 0.05)
  o <- NULL; invisible(capture.output(o <- suppressWarnings(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none",
                                                                         rej = c(wd = NA, pa = NA, sn = NA, ht = NA)))))
  p <- o$results$Peak_Extents; p <- p[which.min(abs(p$rt_finmax - 6)), ]
  expect_gt(p$rt_starts, 6 - 6*0.05); expect_lt(p$rt_ends, 6 + 6*0.05)
  #the floor is at most 1 % of the peak's own slope difference at the inflection point (about 303 here), so that a small peak (or a
  #noise level raised by crowded peaks) keeps its tails; below that, the Liftoff/Touchdown thresholds and the noise decide
  ab <- getFromNamespace("apexbnds", "lcqc"); t <- seq(0, 10, by = 0.01); y <- 100*exp(-(t - 5)^2/(2*0.2^2)); d <- chrom_deriv(t, y)
  thr <- sapply(c(0, 1, 1e6), function(nz) ab(1, 481, 521, 1001, t, y, d[[1]], d[[2]], liftoff = 0, touchdown = 0.1, noise = nz)$thr[1, ])
  expect_equal(unname(thr[, 1]), c(0, 0.001*303.3), tolerance = 0.02)
  expect_equal(unname(thr[, 2]), c(1, 1), tolerance = 1e-9)
  expect_equal(unname(thr[, 3]), c(0.01*303.3, 0.01*303.3), tolerance = 0.02)
})
