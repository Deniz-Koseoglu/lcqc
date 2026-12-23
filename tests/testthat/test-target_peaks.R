#Target Peaks mode of chrom_detect() ('npeaks', 'npeaks_by', 'tp_minsn', 'tp_escalate'): of the candidates that survive the filters,
#the 'npeaks' largest are kept, ranked by their own area (or height) above the straight line between their own start and end
#(peakfind; helpers .tp_measure, .tp_select, .tp_fused_area, .tp_skim_area, .tp_flags, .tp_info in peakfind_helpers.R; escalation
#in target_peaks.R).
#All data below is synthetic except the bundled examples; the long sweeps run only with LCQC_FULL_TESTS=true.

#Run quietly (detection prints its progress)
q <- function(e) suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o })
#The Target Peaks lines of the information
tp_lines <- function(r) grep("^Target peaks:", strsplit(r$results$information, "\n")[[1]], value = TRUE)
has_line <- function(r, pat) any(grepl(pat, tp_lines(r), fixed = TRUE))
#Run an expression with an elapsed-time limit, so a regression to an endless loop fails instead of hanging
with_time_limit <- function(expr, secs = 60) {
  setTimeLimit(elapsed = secs, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  force(expr)
}
#Exponentially modified Gaussian of height 1 (a Gaussian when tau = 0)
emg <- function(t, mu, s, tau = 0) {
  if(tau <= 0) return(exp(-(t - mu)^2/(2*s^2)))
  y <- exp(s^2/(2*tau^2) - (t - mu)/tau)*stats::pnorm((t - mu)/s - s/tau)
  y/max(y)
}
#Synthetic chromatogram: each element of 'pk' is c(retention time, height, sd[, tau]) (minutes, 0.3 s sampling)
mk <- function(pk, noise = 0.2, dt = 0.005, tmax = 10, seed = 1) {
  set.seed(seed)
  t <- seq(0, tmax, by = dt)
  y <- rnorm(length(t), sd = noise)
  for(p in pk) y <- y + p[2]*emg(t, p[1], p[3], if(length(p) > 3) p[4] else 0)
  data.frame(Time = t, Signal = y)
}
#QC test mixture: a void marker (uracil-like, 1 min) and 4 compounds (heights 25-100, some tailing), plus 3 baseline-resolved
#impurities at 3-4 % of the main peak (noise 0.2 % of the main peak)
qc_comp <- list(c(1.0, 20, .02), c(2.5, 100, .04), c(4, 60, .05, .02), c(6, 40, .06, .04), c(8, 25, .07, .03))
qc_imp <- list(c(3.2, 4, .04), c(5, 3, .05), c(7, 3.5, .05))
qc_mix <- function(seed = 1, ...) mk(c(qc_comp, qc_imp), seed = seed, ...)
pe_cols <- c("ptype", "ind_starts", "ind_ends", "ind_finmax", "pk_ht", "top_pa", "sn_ratio")
#Exponentially modified Gaussian of height h, as in bench/target_peaks_bench.R (emg_curve; computed in log space, so long tails of
#narrow peaks do not overflow), and a chromatogram of such peaks: each element of 'pk' is c(retention time, height, sd[, tau]);
# 'extra' is a function of the time added to the signal (e.g. a solvent front)
emg_curve <- function(t, mu, s, tau, h = 1) {
  if(tau <= 1e-6*s) return(h*exp(-0.5*((t - mu)/s)^2))
  z <- (t - mu)/s - s/tau
  y <- exp(s^2/(2*tau^2) - (t - mu)/tau + stats::pnorm(z, log.p = TRUE))
  y[!is.finite(y)] <- 0
  h*y/max(y)
}
mk_emg <- function(pk, noise = 0.05, dt = 0.005, tmax = 10, seed = 1, extra = NULL) {
  set.seed(seed)
  t <- seq(0, tmax, by = dt)
  y <- rnorm(length(t), sd = noise)
  for(p in pk) y <- y + emg_curve(t, p[1], p[3], if(length(p) > 3) p[4] else 0, p[2])
  if(!is.null(extra)) y <- y + extra(t)
  data.frame(Time = t, Signal = y)
}
#.tp_skim_area replaced by one that never skims: the ranking by the own chord alone (for comparisons)
no_skim <- function(sig, rtime, starts, ...) rep(NA_real_, length(starts))

#--- U1: .tp_select ---------------------------------------------------------------------------------------------
test_that(".tp_select ranks by score, then the other measure, then the earlier retention time, within the pool (U1)", {
  sel <- getFromNamespace(".tp_select", "lcqc")
  score <- c(5, 10, 10, 1, 8, 10)
  tie <- c(1, 2, 3, 1, 1, 3)
  rt <- c(1, 2, 3, 4, 5, 6)
  pool <- rep(TRUE, 6)
  r <- sel(score, tie, rt, pool, 2)
  #(10/3 at rt 3 and 10/3 at rt 6 are an exact tie: the earlier one first; then 10/2)
  expect_equal(r$ord, c(3, 6, 2, 5, 1, 4))
  expect_equal(which(r$keep), c(3, 6))
  expect_equal(r$n_pool, 6); expect_equal(r$n_kept, 2)
  expect_equal(r$last_kept, 6); expect_equal(r$first_dropped, 2)
  expect_equal(r$gap, 1)
  #pool masking: candidates outside the pool are never kept, whatever their score
  r <- sel(score, tie, rt, c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE), 2)
  expect_equal(r$ord, c(5, 1, 4))
  expect_equal(which(r$keep), c(1, 5))
  expect_equal(r$gap, 1/5)
  #more requested than in the pool: all of the pool is kept, no gap
  r <- sel(score, tie, rt, c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE), 5)
  expect_equal(r$n_kept, 2); expect_equal(r$n_pool, 2); expect_true(is.na(r$gap)); expect_true(is.na(r$first_dropped))
  expect_equal(which(r$keep), c(1, 3))
  #exact ties of score and tie key go to the earlier retention time, whatever the order of the input
  r <- sel(c(3, 3, 3), c(1, 1, 1), c(9, 2, 5), rep(TRUE, 3), 1)
  expect_equal(which(r$keep), 2)
  #nested: with a fixed pool, the kept set for n is a subset of the kept set for n + 1
  set.seed(4); sc <- round(runif(30, 1, 20)); ti <- runif(30); rr <- sort(runif(30, 0, 10)); pl <- runif(30) > 0.2
  for(n in 1:25) expect_true(all(which(sel(sc, ti, rr, pl, n)$keep) %in% which(sel(sc, ti, rr, pl, n + 1)$keep)))
  #natural break: the largest drop in score (below 0.2) before n, while the cut at n is no clear drop
  r <- sel(c(100, 90, 80, 5, 4), rep(1, 5), 1:5, rep(TRUE, 5), 4)
  expect_equal(r$kstar, 3L); expect_false(r$kstar_level)
  r <- sel(c(100, 50, 8, 7, 6, 5), rep(1, 6), 1:6, rep(TRUE, 6), 4)
  expect_equal(r$kstar, 2L)
  #... or after n: candidates above a clear break were removed
  r <- sel(c(100, 90, 80, 70, 60, 1), rep(1, 6), 1:6, rep(TRUE, 6), 3)
  expect_equal(r$kstar, 5L); expect_false(r$kstar_level)
  #the drop at n confirms the target: no break reported
  r <- sel(c(100, 90, 80, 5, 4), rep(1, 5), 1:5, rep(TRUE, 5), 3)
  expect_true(is.na(r$kstar))
  #one dominant peak (the normal test mixture) is no reason for doubt: the pool kept whole, or a clear drop at n
  expect_true(is.na(sel(c(100, 10, 10), rep(1, 3), 1:3, rep(TRUE, 3), 3)$kstar))
  expect_true(is.na(sel(c(100, 14.5), rep(1, 2), 1:2, rep(TRUE, 2), 2)$kstar))
  expect_true(is.na(sel(c(100, 10, 10, 1, 0.5), rep(1, 5), 1:5, rep(TRUE, 5), 3)$kstar))
  #a level pool larger than n: all of it is one group, with no drop at all
  r <- sel(c(10, 10.1, 9.9, 10, 10.2, 9.8), rep(1, 6), 1:6, rep(TRUE, 6), 5)
  expect_equal(r$kstar, 6L); expect_true(r$kstar_level)
  #a gradual decline (some ratios between 0.2 and 0.5): no break
  r <- sel(c(100, 40, 15, 6), rep(1, 4), 1:4, rep(TRUE, 4), 2)
  expect_true(is.na(r$kstar))
})

#--- U2: .tp_measure --------------------------------------------------------------------------------------------
test_that(".tp_measure gives the area and height above a candidate's own chord, its points and its S/N (U2)", {
  meas <- getFromNamespace(".tp_measure", "lcqc")
  t <- seq(0, 10, by = 0.01)
  #an isolated Gaussian (boundaries at +-5 sd): own area within 1 % of the analytic area
  y <- 50*exp(-(t - 5)^2/(2*0.2^2))
  s <- which.min(abs(t - 4)); e <- which.min(abs(t - 6))
  m <- meas(y, t, s, e, snoise = 0.5)
  expect_equal(m$own_pa, 50*0.2*sqrt(2*pi), tolerance = 0.01)
  expect_equal(m$own_prom, 50, tolerance = 1e-3)
  expect_equal(m$npts, e - s + 1)
  expect_equal(m$own_sn, 2*m$own_prom/0.5)
  #on a linear drift the chord follows the drift: same area
  m2 <- meas(y + 3 + 2*t, t, s, e, snoise = 0.5)
  expect_equal(m2$own_pa, m$own_pa, tolerance = 1e-6)
  #a pure exponential tail segment is convex: it lies under its own chord and scores about 0
  ye <- 100*exp(-t/0.5)
  me <- meas(ye, t, which.min(abs(t - 1)), which.min(abs(t - 3)), snoise = 0.5)
  expect_lt(me$own_pa, 1e-12)
  expect_lt(me$own_prom, 1e-12)
  #a tail with a bulge: a positive area
  yb <- ye + 2*exp(-(t - 2)^2/(2*0.1^2))
  mb <- meas(yb, t, which.min(abs(t - 1.6)), which.min(abs(t - 2.4)), snoise = 0.5)
  expect_gt(mb$own_pa, 0.1)
  #NA or reversed bounds give NA; the S/N is NA without a noise estimate
  mn <- meas(y, t, c(s, NA, e, s), c(e, e, s, s), snoise = NA)
  expect_equal(is.na(mn$own_pa), c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(is.na(mn$npts), c(FALSE, TRUE, TRUE, TRUE))
  expect_true(all(is.na(mn$own_sn)))
})

#--- U3: .tp_fused_area ----------------------------------------------------------------------------------------
test_that(".tp_fused_area measures fused candidates of similar height together, divided at the valley, and leaves small flank bumps alone (U3)", {
  fa <- getFromNamespace(".tp_fused_area", "lcqc"); meas <- getFromNamespace(".tp_measure", "lcqc")
  t <- seq(0, 10, by = 0.005)
  g <- function(mu, h, s) h*exp(-(t - mu)^2/(2*s^2))
  at <- function(v) which.min(abs(t - v))
  vall <- function(y, a, b) { i <- at(a):at(b); i[which.min(y[i])] }
  #a critical pair of equal peaks (Rs about 0.9): own chords cut off about 40 %; together, divided at the valley, about the true area
  y <- g(5, 10, .05) + g(5.18, 10, .05)
  v <- vall(y, 5, 5.18)
  st <- c(at(4.7), v); en <- c(v, at(5.5))
  own <- meas(y, t, st, en)
  a <- fa(y, t, st, en, c("F", "F"), own$own_prom)
  expect_true(all(own$own_pa < 0.75*10*.05*sqrt(2*pi)))
  expect_equal(a, rep(10*.05*sqrt(2*pi), 2), tolerance = 0.05)
  #two parts of one broad top split at a shallow dip (8 %): no clear valley, not linked (each would get about half of the top)
  y <- g(5, 10, .05) + g(5.12, 10, .05)
  v <- vall(y, 5, 5.12)
  st <- c(at(4.7), v); en <- c(v, at(5.45))
  own <- meas(y, t, st, en)
  expect_gt(min(own$own_prom)/max(own$own_prom), 0.5)
  expect_true(all(is.na(fa(y, t, st, en, c("F", "F"), own$own_prom))))
  #a small fused bump on the tail of a large peak is not linked (own heights differ by more than 2 times): NA
  y <- g(4, 100, .05) + g(4.25, 4, .03)
  v <- vall(y, 4.05, 4.25)
  st <- c(at(3.7), v); en <- c(v, at(4.45))
  own <- meas(y, t, st, en)
  expect_true(all(is.na(fa(y, t, st, en, c("F", "F"), own$own_prom))))
  #two similar bumps fused on that tail: measured above the line from the first one's start, not the group baseline, so they do not
  #inherit the large peak's tail (about their own true areas, not much more)
  y <- g(4, 100, .05) + g(4.25, 4, .03) + g(4.36, 4, .03)
  v1 <- vall(y, 4.05, 4.25); v2 <- vall(y, 4.25, 4.36)
  st <- c(at(3.7), v1, v2); en <- c(v1, v2, at(4.6))
  own <- meas(y, t, st, en)
  a <- fa(y, t, st, en, c("F", "F", "F"), own$own_prom)
  expect_true(is.na(a[1]))
  expect_lt(max(a[2:3]), 1.2*4*.03*sqrt(2*pi))
  #only fused candidates ("F"), with a start and an end
  expect_true(all(is.na(fa(y, t, st, en, c("F", "S", "S"), own$own_prom))))
  expect_true(is.na(fa(y, t, c(st[1], NA, st[3]), en, rep("F", 3), own$own_prom)[2]))
  #a pair that starts at the bottom of a dip (as next to a solvent front): the line from there would lie below the baseline, so no
  y <- g(5, 10, .05) + g(5.18, 10, .05) - 8*exp(-(t - 4.68)^2/(2*.04^2))
  v <- vall(y, 5, 5.18); s0 <- vall(y, 4.6, 4.8)
  st <- c(s0, v); en <- c(v, at(5.5))
  expect_true(all(is.na(fa(y, t, st, en, c("F", "F"), meas(y, t, st, en)$own_prom))))
})

#--- U4: .tp_skim_area ----------------------------------------------------------------------------------------
test_that(".tp_skim_area measures a small rider above an exponential skim of its larger neighbour's flank, with its guards (U4)", {
  sk <- getFromNamespace(".tp_skim_area", "lcqc"); meas <- getFromNamespace(".tp_measure", "lcqc")
  t <- seq(0, 10, by = 0.005)
  at <- function(v) which.min(abs(t - v))
  vall <- function(y, a, b) { i <- at(a):at(b); i[which.min(y[i])] }
  true_area <- 20*.04*sqrt(2*pi)
  #a tail rider (20 % of a tailing peak's height, Rs about 1): its own chord starts high on the tail and cuts off much of it; the
  #skim gives more, close to its true area; the large peak itself is no rider (NA)
  y <- emg_curve(t, 4, .05, .06, 100) + emg_curve(t, 4.33, .04, 0, 20)
  v <- vall(y, 4.1, 4.33)
  st <- c(at(3.6), v); en <- c(v, at(4.65)); ap <- c(at(4.04), at(4.33))
  own <- meas(y, t, st, en, snoise = 0.3)
  a <- sk(y, t, st, en, c("F", "F"), own$own_prom, apex = ap, linf = NULL, rinf = NULL, own_sn = own$own_sn)
  expect_true(is.na(a[1]))
  expect_lt(own$own_pa[2], 0.75*true_area)
  expect_gt(a[2], own$own_pa[2])
  expect_equal(a[2], true_area, tolerance = 0.15)
  #the S/N guard: a rider whose own S/N ratio is below 6 is not skimmed; 6 or more, or an unknown noise, is
  expect_true(is.na(sk(y, t, st, en, c("F", "F"), own$own_prom, apex = ap, linf = NULL, rinf = NULL, own_sn = c(1000, 5.9))[2]))
  expect_equal(sk(y, t, st, en, c("F", "F"), own$own_prom, apex = ap, linf = NULL, rinf = NULL, own_sn = c(1000, 6))[2], a[2])
  expect_equal(sk(y, t, st, en, c("F", "F"), own$own_prom, apex = ap, linf = NULL, rinf = NULL)[2], a[2])
  #only next to a neighbour more than twice its own height (a pair of similar size is .tp_fused_area's case), only fused
  #candidates, and only with the neighbour's apex known
  expect_true(all(is.na(sk(y, t, st, en, c("F", "F"), c(own$own_prom[1], own$own_prom[1]/2), apex = ap, linf = NULL, rinf = NULL))))
  expect_equal(sk(y, t, st, en, c("F", "F"), c(2.1*own$own_prom[2], own$own_prom[2]), apex = ap, linf = NULL, rinf = NULL)[2], a[2])
  expect_true(all(is.na(sk(y, t, st, en, c("F", "S"), own$own_prom, apex = ap, linf = NULL, rinf = NULL))))
  expect_true(all(is.na(sk(y, t, st, en, c("F", "F"), own$own_prom, apex = NULL, linf = NULL, rinf = NULL))))
  #no fit when the neighbour's apex lies on the rider's side of the valley
  expect_true(is.na(sk(y, t, st, en, c("F", "F"), own$own_prom, apex = c(en[2], ap[2]), linf = NULL, rinf = NULL)[2]))
  #no skim when the neighbour's flank rises towards the valley (the curve would not decay away from the neighbour)
  yr <- ifelse(t < 3.6, 0, ifelse(t < 4.2, 50*(t - 3.6)/0.6, 50*exp(-(t - 4.2)/0.05))) + emg_curve(t, 4.33, .04, 0, 20)
  expect_true(is.na(sk(yr, t, c(at(3.6), at(4.2)), c(at(4.2), at(4.65)), c("F", "F"), c(100, 20), apex = c(at(3.65), at(4.33)),
                       linf = NULL, rinf = NULL)[2]))
  #a front rider (before a symmetric peak): skimmed the same way, towards the front
  y <- emg_curve(t, 4, .05, 0, 100) + emg_curve(t, 3.7, .04, 0, 20)
  v <- vall(y, 3.7, 3.95)
  st <- c(at(3.4), v); en <- c(v, at(4.4)); ap <- c(at(3.7), at(4))
  own <- meas(y, t, st, en, snoise = 0.3)
  a <- sk(y, t, st, en, c("F", "F"), own$own_prom, apex = ap, linf = NULL, rinf = NULL, own_sn = own$own_sn)
  expect_true(is.na(a[2]))
  expect_gt(a[1], own$own_pa[1])
  expect_equal(a[1], true_area, tolerance = 0.15)
  #the dip guard: when the baseline line under the pair starts at the bottom of a dip (as next to a solvent front), it lies below
  #the baseline and the rider would collect the whole gap: no skim
  y <- emg_curve(t, 4, .05, .06, 100) + emg_curve(t, 4.33, .04, 0, 20) - 40*exp(-(t - 3.62)^2/(2*.03^2))
  v <- vall(y, 4.1, 4.33); s0 <- vall(y, 3.55, 3.7)
  st <- c(s0, v); en <- c(v, at(4.65)); ap <- c(at(4.04), at(4.33))
  own <- meas(y, t, st, en, snoise = 0.3)
  expect_true(all(is.na(sk(y, t, st, en, c("F", "F"), own$own_prom, apex = ap, linf = NULL, rinf = NULL, own_sn = own$own_sn))))
})

#--- U5: .tp_info lines for fused peaks -------------------------------------------------------------------------
test_that(".tp_info names fused peaks of similar height and skimmed riders on separate lines (U5)", {
  info <- getFromNamespace(".tp_info", "lcqc"); sel <- getFromNamespace(".tp_select", "lcqc")
  tp <- sel(c(10, 9, 8, 1), c(1, 1, 1, 1), c(1, 2, 3, 4), rep(TRUE, 4), 3)
  l <- strsplit(info(tp, c(1, 2, 3, 4), "area", 3, fused_rt = c(1, 2), skim_rt = 3), "\n")[[1]]
  expect_true("Target peaks: the kept peaks at retention times 1, 2 are fused with peaks of similar height, so their ranking area was measured above the straight line under these peaks together, divided at the valleys between them." %in% l)
  expect_true("Target peaks: the kept peaks at retention times 3 ride on the tail or front of a larger peak, so their ranking area was measured above an exponential skim of that peak's flank." %in% l)
  l <- strsplit(info(tp, c(1, 2, 3, 4), "area", 3), "\n")[[1]]
  expect_false(any(grepl("exponential skim", l, fixed = TRUE)) || any(grepl("similar height", l, fixed = TRUE)))
})

#--- T1, T2, T3 (fast), T17: a clean QC mixture -------------------------------------------------------------------------
test_that("Target Peaks on a QC mixture keeps the compounds and returns impurities to the baseline, as a Manual height filter (T1, T2, T3, T17)", {
  d <- qc_mix()
  #(true apex of each compound: a tailing peak's apex lies after its Gaussian centre)
  tt <- seq(0, 10, by = 0.001)
  tr <- sapply(qc_comp, function(p) tt[which.max(emg(tt, p[1], p[3], if(length(p) > 3) p[4] else 0))])
  r5 <- q(chrom_detect(d, plotset = "none", npeaks = 5))
  pe <- r5$results$Peak_Extents
  expect_equal(nrow(pe), 5)
  expect_true(all(abs(sort(pe$rt_finmax) - tr) <= 0.02))
  tp <- r5$results$Target_Peaks
  expect_named(tp, c("summary", "candidates", "runs"))
  expect_true(all(c("npeaks", "npeaks_by", "tp_minsn", "n_pool", "n_kept", "gap", "kstar", "lod_relaxed", "level", "sens", "det_bunch") %in% names(tp$summary)))
  expect_named(tp$candidates, c("cand", "rt", "ptype", "own_area", "own_height", "own_sn", "score_pct", "rank", "status", "reason", "merged_into"))
  expect_named(tp$runs, c("level", "det_bunch", "sens", "n_pool", "n_ranked", "n_kept", "error"))
  expect_equal(tp$summary$level, "L0"); expect_equal(nrow(tp$runs), 1)
  cd <- tp$candidates
  imp <- sapply(sapply(qc_imp, `[`, 1), function(v) which.min(abs(cd$rt - v)))
  expect_true(all(abs(cd$rt[imp] - sapply(qc_imp, `[`, 1)) < 0.02))
  expect_true(all(cd$status[imp] == "baseline"))
  expect_equal(sum(cd$status == "kept"), 5)
  expect_false(has_line(r5, "are of similar size"))
  expect_true(has_line(r5, "Target peaks: the 5 largest of 8 candidate peaks, ranked by their area above the straight line"))
  expect_true(has_line(r5, "were merged into a neighbouring peak and 3 were returned to the baseline."))
  expect_true(has_line(r5, "Target peaks: the heights, areas and S/N ratios in the peak table are measured again"))
  #the same boundaries, heights, areas and S/N as a Manual run whose height filter removes the impurities
  man <- q(chrom_detect(d, plotset = "none", rej = c(ht = 10)))$results$Peak_Extents
  expect_equal(nrow(man), 5)
  expect_equal(pe[, pe_cols], man[, pe_cols], ignore_attr = TRUE)
  #N = 3: the 3 largest by area; N = 1: the largest alone, a baseline-resolved peak
  own <- setNames(cd$own_area, cd$cand)
  r3 <- q(chrom_detect(d, plotset = "none", npeaks = 3))
  expect_equal(nrow(r3$results$Peak_Extents), 3)
  expect_equal(sort(r3$results$Target_Peaks$candidates$cand[r3$results$Target_Peaks$candidates$status == "kept"]),
               sort(as.integer(names(sort(own, decreasing = TRUE))[1:3])))
  expect_true(has_line(r3, "ranked by their area above the straight line between their own start and end, were kept"))
  r1 <- q(chrom_detect(d, plotset = "none", npeaks = 1))
  expect_equal(nrow(r1$results$Peak_Extents), 1)
  expect_equal(r1$results$Peak_Extents$ptype, "B")
  expect_equal(r1$results$Peak_Extents$rt_finmax, 2.5, tolerance = 0.01)
  #nested selection with the same candidates: the peaks kept for N are among those kept for N + 1
  kept <- function(r) r$results$Target_Peaks$candidates$cand[r$results$Target_Peaks$candidates$status == "kept"]
  expect_true(all(kept(r1) %in% kept(r3)) && all(kept(r3) %in% kept(r5)))
  expect_identical(r1$results$Target_Peaks$candidates$cand, r5$results$Target_Peaks$candidates$cand)
  expect_identical(r3$results$Target_Peaks$candidates$own_area, r5$results$Target_Peaks$candidates$own_area)
  #(Peak_ID marks each kept peak at its apex)
  ch <- r3$results$Chromatogram
  expect_equal(ch$Peak_ID[r3$results$Peak_Extents$ind_finmax], r3$results$Peak_Extents$peak)
})

#--- T4 ---------------------------------------------------------------------------------------------------------
test_that("with npeaks equal to the peaks of a default run, no floor and no escalation, Peak_Extents is unchanged (T4)", {
  for(d in list(qc_mix(), lcqc::simlc2, lcqc::simlc4)) {
    m <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))$results$Peak_Extents
    r <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none", npeaks = nrow(m), tp_minsn = NA, tp_escalate = FALSE))
    expect_identical(r$results$Peak_Extents, m)
  }
})

#--- T7, T8, T9: merging into a neighbour -------------------------------------------------------------------------
test_that("a shoulder is kept when counted and otherwise merged into its main peak (T7)", {
  d <- mk(list(c(2, 50, .05), c(4, 100, .06), c(4.19, 30, .06), c(6.5, 60, .06), c(8.5, 40, .06)))
  r5 <- q(chrom_detect(d, plotset = "none", npeaks = 5, tp_escalate = FALSE))
  pe5 <- r5$results$Peak_Extents
  expect_equal(nrow(pe5), 5)
  sh <- which.min(abs(pe5$rt_finmax - 4.19))
  expect_true(abs(pe5$rt_finmax[sh] - 4.19) < 0.03 && pe5$ptype[sh] %in% c("S", "F"))
  main <- which.min(abs(pe5$rt_finmax - 4))
  r4 <- q(chrom_detect(d, plotset = "none", npeaks = 4, tp_escalate = FALSE))
  pe4 <- r4$results$Peak_Extents
  expect_equal(nrow(pe4), 4)
  cd <- r4$results$Target_Peaks$candidates
  k <- which.min(abs(cd$rt - 4.19))
  expect_equal(cd$status[k], "merged")
  m4 <- which.min(abs(pe4$rt_finmax - 4))
  expect_equal(cd$merged_into[k], pe4$peak[m4])
  #the main peak now spans main peak and shoulder
  expect_equal(pe4$ind_starts[m4], pe5$ind_starts[main])
  expect_equal(pe4$ind_ends[m4], pe5$ind_ends[sh])
  #its area over the new extents (above the straight line between its start and end) is within 2 % of the true area of the main
  #peak and the shoulder together
  sig <- r4$results$Chromatogram$Signal; t <- r4$results$Chromatogram$Time
  ar <- function(s, e) { i <- s:e; bl <- sig[s] + (sig[e] - sig[s])*(i - s)/(e - s); sum(diff(t[i])*(head(sig[i] - bl, -1) + tail(sig[i] - bl, -1))/2) }
  expect_equal(ar(pe4$ind_starts[m4], pe4$ind_ends[m4]), (100 + 30)*0.06*sqrt(2*pi), tolerance = 0.02)
  expect_true(has_line(r4, "1 were merged into a neighbouring peak"))
})

test_that("a small fused impurity on a tail is merged without a gap; a taller removed neighbour is never absorbed (T8)", {
  #(a) the kept peak's height is that of the full detection
  d <- mk(list(c(2, 50, .05), c(4, 100, .05, .08), c(4.35, 6, .03), c(7, 60, .06)))
  full <- q(chrom_detect(d, plotset = "none"))$results$Peak_Extents
  expect_equal(nrow(full), 4)
  r <- q(chrom_detect(d, plotset = "none", npeaks = 3, tp_escalate = FALSE))
  pe <- r$results$Peak_Extents
  expect_equal(nrow(pe), 3)
  m <- which.min(abs(pe$rt_finmax - 4.05)); f <- which.min(abs(full$rt_finmax - 4.05)); im <- which.min(abs(full$rt_finmax - 4.35))
  expect_equal(pe$pk_ht[m], full$pk_ht[f], tolerance = 0.01)
  expect_equal(c(pe$ind_starts[m], pe$ind_ends[m]), c(full$ind_starts[f], full$ind_ends[im]))
  expect_equal(r$results$Target_Peaks$candidates$status[which.min(abs(r$results$Target_Peaks$candidates$rt - 4.35))], "merged")
  expect_false(has_line(r, "could not be merged"))
  #(b) a narrow candidate that is taller than its kept, broader neighbour is not taken over: the kept peak keeps its extent, the
  #group is split there and the information says so
  d <- mk(list(c(2, 60, .05), c(4, 40, .12), c(4.3, 80, .02)))
  full <- q(chrom_detect(d, plotset = "none"))$results$Peak_Extents
  r <- q(chrom_detect(d, plotset = "none", npeaks = 2, tp_escalate = FALSE))
  pe <- r$results$Peak_Extents
  expect_equal(nrow(pe), 2)
  cd <- r$results$Target_Peaks$candidates
  nar <- which.min(abs(cd$rt - 4.3))
  expect_equal(cd$status[nar], "baseline")
  b <- which.min(abs(pe$rt_finmax - 4)); fb <- which.min(abs(full$rt_finmax - 4))
  expect_equal(c(pe$ind_starts[b], pe$ind_ends[b]), c(full$ind_starts[fb], full$ind_ends[fb]))
  expect_lte(pe$top_pa[b], full$top_pa[fb] + 1e-9)
  expect_true(has_line(r, "Target peaks: 1 removed candidate peaks could not be merged into a neighbouring peak (at retention times 4.3), so their group was split there."))
})

test_that("both compounds of a critical pair outrank a smaller isolated impurity when ranking by area (T8c)", {
  #main peak, a critical pair of equal compounds (Rs about 0.9 and 1.0) and an isolated impurity of 60 % of a pair member's area
  for(dx in c(.18, .2)) {
    d <- mk(list(c(2, 100, .05), c(5, 10, .05), c(5 + dx, 10, .05), c(8, 6, .05)), noise = .05)
    man <- q(chrom_detect(d, plotset = "none"))$results$Peak_Extents
    expect_equal(nrow(man), 4)
    r <- q(chrom_detect(d, plotset = "none", npeaks = 3, tp_escalate = FALSE))
    pe <- r$results$Peak_Extents
    expect_equal(nrow(pe), 3)
    expect_true(all(sapply(c(2, 5, 5 + dx), function(v) any(abs(pe$rt_finmax - v) < 0.02))), info = dx)
    cd <- r$results$Target_Peaks$candidates
    expect_equal(cd$status[which.min(abs(cd$rt - 8))], "baseline")
    #the pair keeps the heights and areas of the full detection
    mm <- man[abs(man$rt_finmax - 2) > 0.1 & abs(man$rt_finmax - 8) > 0.1, ]
    pp <- pe[abs(pe$rt_finmax - 2) > 0.1, ]
    expect_equal(pp$pk_ht, mm$pk_ht, tolerance = 0.01); expect_equal(pp$top_pa, mm$top_pa, tolerance = 0.01)
    #their ranking area is about the true area (10*0.05*sqrt(2*pi) = 1.25), and the information says how it was measured
    expect_equal(cd$own_area[cd$status == "kept" & abs(cd$rt - 5.1) < 0.15], rep(1.25, 2), tolerance = 0.06)
    expect_true(has_line(r, "Target peaks: the kept peaks at retention times 5, "))
    expect_true(has_line(r, "are fused with peaks of similar height, so their ranking area was measured above the straight line under these peaks together, divided at the valleys between them."))
  }
  #ranking by height is not changed
  rh <- q(chrom_detect(d, plotset = "none", npeaks = 3, npeaks_by = "height", tp_escalate = FALSE))
  expect_false(any(grepl("are fused with peaks of similar height", tp_lines(rh), fixed = TRUE)))
})

test_that("a small compound on the tail of a large one is skimmed and kept over a slightly smaller isolated impurity (T8d)", {
  #(after bench trial F6_002: void marker, a large peak, a tailing critical pair whose second compound has 18 % of the first one's
  #height at Rs about 1, and a late isolated impurity of about 0.42 area units, a fifth of the small compound's true area)
  d <- mk_emg(list(c(1.1, 12.6, .0167, .0069), c(1.66, 100, .0251, .0268), c(2.62, 92.5, .0398, .0249), c(2.785, 16.7, .0424, .0117),
                   c(17.565, 9.66, .0167, .005)), noise = .0084, tmax = 20)
  r <- q(chrom_detect(d, plotset = "none", npeaks = 4, tp_escalate = FALSE))
  pe <- r$results$Peak_Extents; cd <- r$results$Target_Peaks$candidates
  expect_equal(nrow(pe), 4)
  expect_true(any(abs(pe$rt_finmax - 2.785) < 0.02))
  expect_false(any(abs(pe$rt_finmax - 17.565) < 0.05))
  rd <- which.min(abs(cd$rt - 2.785)); im <- which.min(abs(cd$rt - 17.565))
  expect_equal(cd$ptype[rd], "F")
  expect_equal(c(cd$status[rd], cd$status[im]), c("kept", "baseline"))
  expect_gt(cd$own_area[rd], cd$own_area[im])
  expect_true(has_line(r, paste0("Target peaks: the kept peaks at retention times ", .info_num(cd$rt[rd]), " ride on the tail or front of a larger peak, ",
                                 "so their ranking area was measured above an exponential skim of that peak's flank.")))
  expect_false(any(grepl("are fused with peaks of similar height", tp_lines(r), fixed = TRUE)))
  #ranked by its own chord alone, the small compound loses its place to the impurity
  r0 <- with_mocked_bindings(q(chrom_detect(d, plotset = "none", npeaks = 4, tp_escalate = FALSE)), .tp_skim_area = no_skim)
  cd0 <- r0$results$Target_Peaks$candidates
  expect_equal(c(cd0$status[rd], cd0$status[im]), c("merged", "kept"))
  expect_lt(cd0$own_area[rd], cd0$own_area[im])
  expect_false(any(grepl("exponential skim", tp_lines(r0), fixed = TRUE)))
  #the peak table is measured as before: the same heights and areas for the peaks kept in both
  pe0 <- r0$results$Peak_Extents
  for(v in c(1.1, 1.66, 2.62)) expect_equal(pe$top_pa[which.min(abs(pe$rt_finmax - v))], pe0$top_pa[which.min(abs(pe0$rt_finmax - v))])
})

test_that("a small compound on the front of a large one is skimmed and kept over a slightly smaller isolated impurity (T8e)", {
  d <- mk_emg(list(c(2, 50, .05), c(3.8, 20, .04), c(4, 100, .05), c(7, 12, .05)))
  r <- q(chrom_detect(d, plotset = "none", npeaks = 3, tp_escalate = FALSE))
  cd <- r$results$Target_Peaks$candidates
  fr <- which.min(abs(cd$rt - 3.8)); im <- which.min(abs(cd$rt - 7))
  expect_equal(cd$ptype[fr], "F")
  expect_equal(c(cd$status[fr], cd$status[im]), c("kept", "baseline"))
  expect_true(has_line(r, paste0("Target peaks: the kept peaks at retention times ", .info_num(cd$rt[fr]), " ride on the tail or front of a larger peak")))
  r0 <- with_mocked_bindings(q(chrom_detect(d, plotset = "none", npeaks = 3, tp_escalate = FALSE)), .tp_skim_area = no_skim)
  cd0 <- r0$results$Target_Peaks$candidates
  expect_equal(c(cd0$status[fr], cd0$status[im]), c("merged", "kept"))
})

test_that("a fused front shoulder: ranked above an exponential skim of its main peak's front, and merged into the main peak when not counted (T9)", {
  d <- mk(list(c(2, 50, .05), c(4, 100, .06), c(3.81, 30, .06), c(6.5, 60, .06)))
  r4 <- q(chrom_detect(d, plotset = "none", npeaks = 4, tp_escalate = FALSE))
  cd <- r4$results$Target_Peaks$candidates
  fs <- which.min(abs(cd$rt - 3.82))
  expect_equal(cd$status[fs], "kept")
  #(pinned: a fused rider on the main peak's front, measured above an exponential skim of that front: more than the 0.3-0.8 above
  #its own chord, still much less than its true area of 30*0.06*sqrt(2*pi) = 4.5)
  expect_equal(cd$ptype[fs], "F")
  expect_gt(cd$own_area[fs], 0.8); expect_lt(cd$own_area[fs], 2)
  expect_true(has_line(r4, paste0("Target peaks: the kept peaks at retention times ", .info_num(cd$rt[fs]), " ride on the tail or front of a larger peak")))
  own <- with_mocked_bindings(q(chrom_detect(d, plotset = "none", npeaks = 4, tp_escalate = FALSE)), .tp_skim_area = no_skim)$results$Target_Peaks$candidates
  expect_gt(own$own_area[fs], 0.3); expect_lt(own$own_area[fs], 0.8)
  expect_equal(cd$rank[fs], 4L)
  r3 <- q(chrom_detect(d, plotset = "none", npeaks = 3, tp_escalate = FALSE))
  cd3 <- r3$results$Target_Peaks$candidates
  expect_equal(cd3$status[fs], "merged")
  pe3 <- r3$results$Peak_Extents
  m <- which.min(abs(pe3$rt_finmax - 4))
  expect_equal(pe3$ind_starts[m], r4$results$Peak_Extents$ind_starts[which.min(abs(r4$results$Peak_Extents$rt_finmax - 3.82))])
})

#--- T10, T11: solvent front, late broad peak ---------------------------------------------------------------------
test_that("a solvent front: a small one is ranked below the void marker by height; a kept front is flagged (T10)", {
  t <- seq(0, 10, by = .005)
  front <- function(a) { fr <- -diff(c(0, exp(-(t - 0.6)^2/(2*.03^2)))); a*fr/max(abs(fr)) }
  base <- mk(list(c(1, 20, .02), c(3, 100, .04), c(5, 60, .05), c(7, 40, .06)))
  d <- base; d$Signal <- d$Signal + front(10)
  #by height the void marker (20) beats the small front (10)
  r <- q(chrom_detect(d, plotset = "none", npeaks = 4, npeaks_by = "height", tp_escalate = FALSE))
  pe <- r$results$Peak_Extents
  expect_equal(nrow(pe), 4)
  expect_true(any(abs(pe$rt_finmax - 1) < 0.02))
  expect_false(any(pe$rt_finmax < 0.8))
  #by area the front's positive lobe outranks the narrow void marker (pinned behaviour): it is kept and flagged, and the
  #cross-check names the void marker
  r <- q(chrom_detect(d, plotset = "none", npeaks = 4, tp_escalate = FALSE))
  pe <- r$results$Peak_Extents
  expect_true(any(pe$rt_finmax < 0.8))
  fr_rt <- .info_num(pe$rt_finmax[pe$rt_finmax < 0.8])
  expect_true(has_line(r, paste0("Target peaks: the kept peak at ", fr_rt, " has a dip below the baseline next to it, as a solvent front or system peak has;")))
  expect_true(has_line(r, "Target peaks: ranking by the other measure (height instead of area, or area instead of height) would have kept the peaks at retention times 1 instead of those at"))
  #no dip flag on the clean compounds
  expect_equal(sum(grepl("has a dip below the baseline", tp_lines(r), fixed = TRUE)), 1)
})

test_that("no skim from the bottom of a solvent-front dip: the void marker next to a front is not inflated (T10b)", {
  #(after bench trial F4_070: a solvent front (derivative of a Gaussian, negative lobe first) just before the void marker, whose
  #pair with the front's positive lobe has its baseline line starting at the bottom of the dip; a small late compound of about
  #0.28 area units, a little more than the void marker's own area)
  fr <- function(t) { z <- (t - 0.944)/0.0161; -42.4*(-z)*exp(0.5 - 0.5*z^2) }
  d <- mk_emg(list(c(1.044, 9.93, .0089, .0024), c(1.566, 47.3, .0133, .0132), c(2.259, 30.9, .0192, .0362), c(2.821, 82.7, .024, .0051),
                   c(3.182, 100, .0271, .0787), c(4.2, 5.5, .02)), noise = .0442, tmax = 5, extra = fr)
  r <- q(chrom_detect(d, plotset = "none", npeaks = 6, tp_escalate = FALSE))
  cd <- r$results$Target_Peaks$candidates
  vm <- which.min(abs(cd$rt - 1.044)); sc <- which.min(abs(cd$rt - 4.2))
  expect_equal(cd$ptype[vm], "F")
  expect_equal(c(cd$status[vm], cd$status[sc]), c("baseline", "kept"))
  expect_false(any(grepl("exponential skim", tp_lines(r), fixed = TRUE)))
  #the same result as the ranking by the own chord alone
  r0 <- with_mocked_bindings(q(chrom_detect(d, plotset = "none", npeaks = 6, tp_escalate = FALSE)), .tp_skim_area = no_skim)
  expect_identical(r$results[c("Peak_Extents", "Target_Peaks", "information")], r0$results[c("Peak_Extents", "Target_Peaks", "information")])
  #without the dip guard the skim would inflate the void marker and swap it for the real compound
  r1 <- with_mocked_bindings(q(chrom_detect(d, plotset = "none", npeaks = 6, tp_escalate = FALSE)), .tp_dip = function(...) FALSE)
  cd1 <- r1$results$Target_Peaks$candidates
  expect_gt(cd1$own_area[vm], 2*cd$own_area[vm])
  expect_equal(c(cd1$status[vm], cd1$status[sc]), c("kept", "baseline"))
})

test_that("a late broad peak is kept when ranking by area and named by the cross-check when ranking by height (T11)", {
  d <- mk(list(c(2, 100, .03), c(4, 50, .03), c(6, 30, .03), c(8.5, 20, .12)))
  ra <- q(chrom_detect(d, plotset = "none", npeaks = 3, tp_escalate = FALSE))
  expect_true(any(abs(ra$results$Peak_Extents$rt_finmax - 8.5) < 0.02))
  expect_false(any(abs(ra$results$Peak_Extents$rt_finmax - 6) < 0.02))
  rh <- q(chrom_detect(d, plotset = "none", npeaks = 3, npeaks_by = "height", tp_escalate = FALSE))
  expect_false(any(abs(rh$results$Peak_Extents$rt_finmax - 8.5) < 0.02))
  expect_true(has_line(rh, "ranked by their height above the straight line"))
  expect_true(has_line(rh, "would have kept the peaks at retention times 8.5 instead of those at 6."))
  expect_equal(rh$results$Target_Peaks$summary$npeaks_by, "height")
})

#--- T13, T14, T15: too few candidates, the S/N floor, escalation ---------------------------------------------------
test_that("fewer peaks than the target: all are kept, detection is repeated once, no error (T13)", {
  d <- mk(list(c(3, 100, .05), c(6, 50, .05)))
  r <- with_time_limit(q(chrom_detect(d, plotset = "none", npeaks = 4)))
  expect_equal(nrow(r$results$Peak_Extents), 2)
  runs <- r$results$Target_Peaks$runs
  #(bunching off and more sensitive at once: bunching off alone never added a candidate in the benchmark)
  expect_equal(runs$level, c("L0", "L2"))
  expect_equal(runs$det_bunch, c(TRUE, FALSE))
  expect_equal(runs$sens, c("2, 1, 3", "1, 2, 6"))
  expect_equal(runs$n_pool, c(2L, 2L)); expect_equal(runs$n_ranked, c(2L, 2L))
  expect_equal(r$results$Target_Peaks$summary$level, "L0")
  expect_true(has_line(r, "Target peaks: only 2 candidate peaks were found, fewer than the target of 4, so all of them were kept."))
  expect_true(has_line(r, paste0("Target peaks: the detection found only 2 candidate peaks above the detection floor, fewer than the target of 4, so ",
                                 "detection was repeated with peak bunching switched off and sensitivity values of 1, 2 and 6.")))
  expect_true(has_line(r, paste0("Target peaks: the repeated detection found 2 candidate peaks above the detection floor, no more than the first, ",
                                 "so the first detection was used.")))
  #without bunching from the start: only the more sensitive run; sens beyond the app limits are not made less sensitive
  r <- q(chrom_detect(d, plotset = "none", npeaks = 4, det_bunch = FALSE, sens = c(0.5, 1, 3)))
  expect_equal(r$results$Target_Peaks$runs$level, c("L0", "L2"))
  expect_equal(r$results$Target_Peaks$runs$sens[2], "0.5, 2, 6")
  #a sensitivity that cannot be raised: only bunching is switched off
  r <- q(chrom_detect(d, plotset = "none", npeaks = 4, sens = c(1, 10, 10)))
  expect_equal(r$results$Target_Peaks$runs$level, c("L0", "L1"))
  expect_equal(r$results$Target_Peaks$runs$det_bunch, c(TRUE, FALSE))
  expect_true(has_line(r, paste0("Target peaks: the detection found only 2 candidate peaks above the detection floor, fewer than the target of 4, so ",
                                 "detection was repeated with peak bunching switched off.")))
  #... and neither, when bunching is off too: no repeat
  r <- q(chrom_detect(d, plotset = "none", npeaks = 4, sens = c(1, 10, 10), det_bunch = FALSE))
  expect_equal(r$results$Target_Peaks$runs$level, "L0")
  expect_false(has_line(r, "repeated"))
})

test_that("the S/N floor keeps noise out of the ranking; without it, noise fills the target (T14)", {
  d <- mk(list(c(1.5, 30, .04), c(3, 100, .05, .05), c(5, 60, .05), c(7, 40, .06), c(8.5, 20, .06)), noise = 1.5)
  r <- q(chrom_detect(d, plotset = "none", npeaks = 8))
  pe <- r$results$Peak_Extents
  expect_equal(nrow(pe), 5)
  expect_true(all(sapply(c(1.5, 3, 5, 7, 8.5), function(v) any(abs(pe$rt_finmax - v) < 0.05))))
  expect_true(has_line(r, "fewer than the target of 8, so all of them were kept."))
  cd <- r$results$Target_Peaks$candidates
  expect_true(any(cd$status == "not_eligible" & cd$reason %in% "below S/N floor"))
  expect_true(all(cd$own_sn[cd$status == "kept"] >= 3))
  r0 <- q(chrom_detect(d, plotset = "none", npeaks = 8, tp_minsn = NA))
  expect_gt(nrow(r0$results$Peak_Extents), 5)
  expect_true(is.na(r0$results$Target_Peaks$summary$tp_minsn))
})

test_that("when no candidate reaches the floor, the largest are kept regardless; a trace that fails at every level gives the Manual error (T15)", {
  set.seed(5)
  dn <- data.frame(Time = seq(0, 10, by = .005), Signal = rnorm(2001, sd = 1))
  r <- with_time_limit(q(chrom_detect(dn, plotset = "none", npeaks = 3)))
  expect_gte(nrow(r$results$Peak_Extents), 1)
  expect_true(r$results$Target_Peaks$summary$lod_relaxed)
  expect_true(has_line(r, "Target peaks: no candidate reached an S/N ratio of 3 above the straight line between its own start and end, so the largest candidates were kept regardless."))
  #the repeat lines count the candidates above the floor in both runs (none here), as the line above says; the counts ranked are in
  # 'runs' (the first run is kept on a tie: more candidates below the floor are only more noise)
  d6 <- mk(list(c(2, 1, .05), c(4, 1.1, .05), c(6, .9, .05), c(8, 1.2, .05)), noise = .35, seed = 6)
  r <- q(chrom_detect(d6, npeaks = 4, plotset = "none"))
  runs <- r$results$Target_Peaks$runs
  expect_equal(runs$n_pool, c(0L, 0L))
  expect_true(all(runs$n_ranked >= 1))
  expect_equal(r$results$Target_Peaks$summary$level, "L0")
  expect_equal(r$results$Target_Peaks$summary$n_pool, runs$n_ranked[1])
  expect_true(has_line(r, "Target peaks: the detection found only 0 candidate peaks above the detection floor, fewer than the target of 4"))
  expect_true(has_line(r, "Target peaks: the repeated detection found 0 candidate peaks above the detection floor, no more than the first, so the first detection was used."))
  dc <- data.frame(Time = seq(0, 10, by = .005), Signal = 0)
  em <- tryCatch(q(chrom_detect(dc, plotset = "none")), error = function(e) e)
  et <- tryCatch(q(chrom_detect(dc, plotset = "none", npeaks = 3)), error = function(e) e)
  expect_s3_class(et, "lcqc_detect_error")
  expect_identical(conditionMessage(et), conditionMessage(em))
  expect_null(conditionCall(et))
})

#--- T16: nothing can be ranked ----------------------------------------------------------------------------------
test_that("when no candidate can be ranked, nothing is removed for the target (T16)", {
  d <- qc_mix()
  man <- q(chrom_detect(d, plotset = "none"))
  local_mocked_bindings(.tp_measure = function(sig, rtime, starts, ends, snoise = NA) {
    n <- length(starts); data.frame(own_pa = rep(NA_real_, n), own_prom = rep(NA_real_, n), npts = rep(NA_real_, n), own_sn = rep(NA_real_, n))
  })
  r <- q(chrom_detect(d, plotset = "none", npeaks = 2, tp_escalate = FALSE))
  expect_identical(r$results$Peak_Extents, man$results$Peak_Extents)
  expect_true(has_line(r, paste0("Target peaks: no candidate peak could be ranked (none has a measurable area above the straight line between its own start ",
                                 "and end), so no peaks were removed for the target.")))
  expect_equal(r$results$Target_Peaks$summary$n_pool, 0L)
  expect_true(all(r$results$Target_Peaks$candidates$status %in% c("kept", "filtered", "no_bounds")))
})

#--- T18, T19: filters and peak names -----------------------------------------------------------------------------
test_that("the filters act first and the target ranks only the peaks they keep (T18)", {
  d <- qc_mix()
  r <- q(chrom_detect(d, plotset = "none", npeaks = 3, rej = c(ht = 50), tp_escalate = FALSE))
  pe <- r$results$Peak_Extents
  expect_equal(nrow(pe), 2)
  expect_true(all(pe$pk_ht >= 50))
  cd <- r$results$Target_Peaks$candidates
  expect_true(any(cd$status == "filtered"))
  expect_true(has_line(r, "Target peaks: only 2 candidate peaks were found, fewer than the target of 3, so all of them were kept."))
})

test_that("peak names must match the target; when fewer peaks are kept, the names are dropped with a warning (T19)", {
  d <- mk(list(c(3, 100, .05), c(6, 50, .05)))
  expect_error(chrom_detect(d, plotset = "none", npeaks = 3, pnms = c("a", "b")), "must hold exactly 'npeaks' names", fixed = TRUE)
  for(esc in c(FALSE, TRUE)) {
    expect_warning(r <- q(chrom_detect(d, plotset = "none", npeaks = 3, pnms = c("a", "b", "c"), tp_escalate = esc)), "names were not added")
    expect_false("Compound" %in% colnames(r$results$Peak_Extents))
    expect_true(has_line(r, "Target peaks: 3 peak names were given but 2 peaks were kept, so the names were not added."))
  }
  r <- q(chrom_detect(d, plotset = "none", npeaks = 2, pnms = c("a", "b")))
  expect_equal(r$results$Peak_Extents$Compound, c("a", "b"))
})

#--- T20, T21, T22: information lines -----------------------------------------------------------------------------
test_that("near ties, natural breaks and peaks at the edge of the time range are reported (T20, T21, T22)", {
  #two equal peaks, N = 1
  r <- q(chrom_detect(mk(list(c(3, 50, .05), c(6, 50, .05))), plotset = "none", npeaks = 1, tp_escalate = FALSE))
  expect_equal(nrow(r$results$Peak_Extents), 1)
  expect_true(has_line(r, "are of similar size (ratio"))
  cmp <- list(c(1.5, 100, .04), c(3, 80, .04), c(4.5, 60, .04), c(6, 40, .04))
  #a fifth peak 1.2 times the fourth: near tie
  r <- q(chrom_detect(mk(c(cmp, list(c(7.5, 48, .04)))), plotset = "none", npeaks = 4, tp_escalate = FALSE))
  expect_true(has_line(r, "Target peaks: the smallest kept peak (at 7.5) and the largest removed candidate (at 6) are of similar size (ratio"))
  #a fifth peak at 5 %: no near tie
  r <- q(chrom_detect(mk(c(cmp, list(c(7.5, 5, .04)))), plotset = "none", npeaks = 4, tp_escalate = FALSE))
  expect_equal(nrow(r$results$Peak_Extents), 4)
  expect_false(has_line(r, "are of similar size"))
  #six equal peaks, N = 5: all candidates are of similar size (no break)
  r <- q(chrom_detect(mk(lapply(1:6, function(i) c(1.4*i, 50, .04))), plotset = "none", npeaks = 5, tp_escalate = FALSE))
  expect_true(has_line(r, "Target peaks: all 6 candidate peaks are of similar size, with no clear drop between them; check the target number of peaks (5)."))
  expect_false(has_line(r, "clearly larger peaks"))
  expect_equal(r$results$Target_Peaks$summary$kstar, 6L); expect_true(r$results$Target_Peaks$summary$kstar_level)
  #six equal peaks and two small ones, N = 4: a natural break at 6
  r <- q(chrom_detect(mk(c(lapply(1:6, function(i) c(1.2*i, 50, .04)), list(c(8, 4, .04), c(9, 4, .04)))), plotset = "none", npeaks = 4, tp_escalate = FALSE))
  expect_true(has_line(r, "Target peaks: the candidates fall into 6 clearly larger peaks and smaller ones; check the target number of peaks (4)."))
  expect_false(r$results$Target_Peaks$summary$kstar_level)
  #one main compound and smaller ones, all counted: no natural-break line
  r <- q(chrom_detect(mk(list(c(2, 100, .04), c(4, 10, .04), c(6, 10, .04))), plotset = "none", npeaks = 3, tp_escalate = FALSE))
  expect_equal(nrow(r$results$Peak_Extents), 3)
  expect_false(has_line(r, "clearly larger peaks")); expect_false(has_line(r, "of similar size, with no clear drop"))
  #a peak cut by the end of the time range
  r <- q(chrom_detect(mk(list(c(2, 50, .05), c(5, 80, .05), c(8, 60, .05))), plotset = "none", npeaks = 3, trange = c(0, 8.1), tp_escalate = FALSE))
  expect_equal(nrow(r$results$Peak_Extents), 3)
  expect_true(has_line(r, "Target peaks: the kept peak at 8 starts or ends at the edge of the selected time range; widen the time range if it is cut off."))
  expect_equal(sum(grepl("edge of the selected time range", tp_lines(r), fixed = TRUE)), 1)
  #a broad tailing last peak that has returned to the baseline some points before the end of the data is not cut off
  r <- q(chrom_detect(mk(list(c(2, 50, .04), c(5, 60, .05), c(9, 30, .15, .1)), noise = .05), plotset = "none", npeaks = 3, tp_escalate = FALSE))
  expect_equal(nrow(r$results$Peak_Extents), 3)
  expect_lt(max(r$results$Peak_Extents$ind_ends), nrow(r$results$Chromatogram) - 2)
  expect_false(has_line(r, "edge of the selected time range"))
})

#--- T23, T24: arguments, call and printing ----------------------------------------------------------------------
test_that("Target Peaks arguments are checked (T23)", {
  d <- mk(list(c(3, 100, .05)))
  for(v in list(0, -1, 2.5, "a", c(2, 3), 101, Inf, TRUE)) {
    expect_error(chrom_detect(d, npeaks = v), "Argument 'npeaks' must be NA or a single whole number from 1 to 100!", fixed = TRUE)
  }
  expect_error(chrom_detect(d, npeaks = 2, npeaks_by = "width"), "should be one of")
  expect_error(chrom_detect(d, npeaks = 2, tp_minsn = -1), "tp_minsn")
  expect_error(chrom_detect(d, npeaks = 2, tp_minsn = c(1, 2)), "tp_minsn")
  expect_error(chrom_detect(d, npeaks = 2, tp_escalate = NA), "tp_escalate")
  #(checked in Manual mode too)
  expect_error(chrom_detect(d, npeaks = NA, tp_escalate = "yes"), "tp_escalate")
})

test_that("the result keeps the user's call, and plots are printed once after escalation (T24)", {
  d13 <- mk(list(c(3, 100, .05), c(6, 50, .05)))
  r <- q(chrom_detect(d13, plotset = "none", npeaks = 4))
  cl <- r$results$call
  expect_identical(cl[[1]], as.name("chrom_detect"))
  expect_identical(cl$chrom, as.name("d13"))
  expect_equal(cl$npeaks, 4)
  expect_identical(names(as.list(cl))[-1], c("chrom", "plotset", "npeaks"))
  #count the plots printed: the same number with escalation (2 runs) as for one Manual run
  cnt <- new.env(); cnt$n <- 0
  registerS3method("print", "lcqc_tp_dummy_plot", function(x, ...) { cnt$n <- cnt$n + 1; invisible(x) })
  dummy <- function(...) structure(list(), class = "lcqc_tp_dummy_plot")
  local_mocked_bindings(chrom_plot = dummy, noise_plot = dummy)
  q(chrom_detect(d13, plotset = "print"))
  n_man <- cnt$n
  expect_gt(n_man, 0)
  cnt$n <- 0
  r <- q(chrom_detect(d13, plotset = "print", npeaks = 4))
  expect_equal(nrow(r$results$Target_Peaks$runs), 2)
  expect_equal(cnt$n, n_man)
  expect_true(all(vapply(r$plots, inherits, logical(1), "lcqc_tp_dummy_plot")))
  #plotset = "none": no plots in any run
  cnt$n <- 0
  r <- q(chrom_detect(d13, plotset = "none", npeaks = 4))
  expect_equal(cnt$n, 0)
  expect_type(r$plots, "character")
})

#--- Full tests: sweeps, snapshots and real data ---------------------------------------------------------------------------
test_that("nested selection over N = 1..10 on a 10-compound mixture (T3, full)", {
  skip_unless_full_tests()
  pk <- lapply(1:10, function(i) c(0.9*i, 10 + 9*i, .03 + .002*i))
  d <- mk(c(pk, list(c(5.85, 2.5, .03), c(7.65, 3, .03))))
  prev <- NULL; cand <- NULL
  for(n in 1:10) {
    r <- q(chrom_detect(d, plotset = "none", npeaks = n, tp_escalate = FALSE))
    expect_equal(nrow(r$results$Peak_Extents), n)
    cd <- r$results$Target_Peaks$candidates
    k <- cd$cand[cd$status == "kept"]
    if(!is.null(prev)) expect_true(all(prev %in% k))
    if(!is.null(cand)) expect_identical(cd$cand, cand)
    prev <- k; cand <- cd$cand
  }
  expect_true(all(sapply(sapply(pk, `[`, 1), function(v) any(abs(r$results$Peak_Extents$rt_finmax - v) < 0.02))))
})

test_that("nested selection holds within one detection run; a larger target can repeat the detection with other candidates (T3b, full)", {
  skip_unless_full_tests()
  x <- NULL
  invisible(utils::capture.output(x <- suppressWarnings(read_shim(system.file("extdata", "exlc_shim1.txt", package = "lcqc"), mode = "lc"))))
  ch <- as.data.frame(x$chromatogram[[2]])
  kept <- function(r) r$results$Peak_Extents$ind_finmax
  r14 <- q(chrom_detect(ch, vars = colnames(ch)[1:2], plotset = "none", npeaks = 14))
  r15 <- q(chrom_detect(ch, vars = colnames(ch)[1:2], plotset = "none", npeaks = 15))
  expect_equal(r14$results$Target_Peaks$summary$level, "L0")
  expect_equal(r15$results$Target_Peaks$summary$level, "L2")
  #(the documented limit: the repeated run has other candidates, so the peaks kept for 14 need not all be kept for 15)
  e14 <- q(chrom_detect(ch, vars = colnames(ch)[1:2], plotset = "none", npeaks = 14, tp_escalate = FALSE))
  e15 <- q(chrom_detect(ch, vars = colnames(ch)[1:2], plotset = "none", npeaks = 15, tp_escalate = FALSE))
  expect_true(all(kept(e14) %in% kept(e15)))
  expect_identical(kept(e14), kept(r14))
})

test_that("Manual mode (npeaks = NA) gives the same peaks as before Target Peaks mode on the bundled examples (T5, full)", {
  skip_unless_full_tests()
  sets <- c(paste0("simlc", 1:7), paste0("exlc", 1:11))
  sig <- vapply(sets, function(n) {
    d <- get(n, envir = asNamespace("lcqc"))
    r <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none", npeaks = NA))
    expect_null(r$results$Target_Peaks)
    pe <- r$results$Peak_Extents
    paste(paste(pe$ptype, pe$ind_starts, pe$ind_ends, pe$ind_finmax, sep = ":"), collapse = " ")
  }, character(1))
  expect_snapshot_value(as.list(sig), style = "json2")
})

test_that("the number of peaks kept is min(N, candidates ranked) on random EMG mixtures, and Peak_ID follows (T6, full)", {
  skip_unless_full_tests()
  for(seed in 1:50) {
    set.seed(1000 + seed)
    np <- sample(1:10, 1)
    rts <- sort(runif(np, 0.8, 9.2))
    rts <- rts[c(TRUE, diff(rts) > 0.25)]
    pk <- lapply(rts, function(v) c(v, runif(1, 10, 100), runif(1, .02, .06), runif(1, 0, .06)))
    d <- mk(pk, seed = seed)
    N <- sample(1:12, 1)
    r <- tryCatch(q(chrom_detect(d, plotset = "none", npeaks = N, tp_escalate = seed %% 2 == 0)), lcqc_detect_error = function(e) NULL)
    if(is.null(r)) next
    pe <- r$results$Peak_Extents; sm <- r$results$Target_Peaks$summary
    if(sm$n_pool > 0) expect_equal(nrow(pe), min(N, sm$n_pool), info = paste("seed", seed))
    expect_equal(sm$n_kept, nrow(pe), info = paste("seed", seed))
    pid <- r$results$Chromatogram$Peak_ID
    expect_equal(pid[pe$ind_finmax], pe$peak, info = paste("seed", seed))
    expect_setequal(setdiff(unique(pid), 0), pe$peak)
    expect_false(any(grepl("peak table holds", tp_lines(r), fixed = TRUE)), info = paste("seed", seed))
  }
})

test_that("drift and a broad hump: area and height ranking both find the compounds, also after an ALS baseline correction (T12, full)", {
  skip_unless_full_tests()
  d <- mk(list(c(1.5, 30, .04), c(3, 100, .05), c(5, 60, .05), c(7, 40, .06)))
  t <- d$Time
  d$Signal <- d$Signal + 2*t + 8*exp(-(t - 6)^2/(2*.7^2))
  for(a in list(list(), list(npeaks_by = "height"), list(bline_method = "als"))) {
    r <- q(do.call(chrom_detect, c(list(d, plotset = "none", npeaks = 4), a)))
    expect_equal(sort(round(r$results$Peak_Extents$rt_finmax, 1)), c(1.5, 3, 5, 7))
  }
})

test_that("LabSolutions examples: Target Peaks with the vendor's number of peaks runs without error and keeps that many (real data, full)", {
  skip_unless_full_tests()
  for(f in 1:4) {
    x <- NULL
    invisible(utils::capture.output(x <- suppressWarnings(read_shim(system.file("extdata", paste0("exlc_shim", f, ".txt"), package = "lcqc"), mode = "lc"))))
    for(k in seq_along(x$ptable)) {
      ch <- as.data.frame(x$chromatogram[[k]]); n_v <- nrow(x$ptable[[k]])
      t0 <- Sys.time()
      r <- q(chrom_detect(ch, vars = colnames(ch)[1:2], plotset = "none", npeaks = n_v))
      el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      sm <- r$results$Target_Peaks$summary
      expect_equal(nrow(r$results$Peak_Extents), min(n_v, sm$n_pool), info = paste(f, k))
      expect_lt(el, 30)
      #where the vendor table holds 3 peaks, the same 3 are kept (within 0.02 min)
      if(n_v == 3) expect_true(all(sapply(x$ptable[[k]]$RTime, function(v) any(abs(r$results$Peak_Extents$rt_finmax - v) < 0.02))), info = paste(f, k))
    }
  }
})
