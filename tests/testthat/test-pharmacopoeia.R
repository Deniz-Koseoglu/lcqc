# test-pharmacopoeia.R
# Conformance of the system-suitability metrics with the harmonized chromatography chapters (USP <621>, Ph. Eur. 2.2.46,
# JP 2.00): synthetic peaks whose answers are known analytically, or measured directly on the noise-free model curve.
# These are the reference chromatograms of the formula specification (inst/validation/formula_specification.md).

pharm_q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
pharm_norej <- c(wd = NA, pa = NA, sn = NA, ht = NA)
# A dead-time marker at 1 min and two Gaussian peaks (sigma 0.04 and 0.05 min) at 5.0 and 5.6 min, sampled every 0.002 min
pharm_gauss <- function() {
  t <- seq(0, 12, by = 0.002)
  data.frame(Time = t, Signal = 100*exp(-0.5*((t - 1)/0.02)^2) + 100*exp(-0.5*((t - 5)/0.04)^2) + 80*exp(-0.5*((t - 5.6)/0.05)^2))
}
pharm_w50 <- function(s) 2*sqrt(2*log(2))*s   # width at half height of a Gaussian peak

test_that("Plate number: USP/EP/JP = 5.54 (tR/wh)^2 and the tangent method = 16 (tR/Wtan)^2 on Gaussian peaks", {
  det <- pharm_q(chrom_detect(pharm_gauss(), plotset = "none", rej = pharm_norej))
  tp <- pharm_q(chrom_tplate(det, method = c("USP", "EP", "TAN"), len = 150))$results
  tr <- c(1, 5, 5.6); s <- c(0.02, 0.04, 0.05)
  expect_equal(tp$N_USP, 5.54*(tr/pharm_w50(s))^2, tolerance = 0.002)
  expect_identical(tp$N_EP, tp$N_USP)
  expect_equal(tp$N_TAN, 16*(tr/(4*s))^2, tolerance = 0.01)          # (the tangent width of a Gaussian peak is 4 sigma)
  expect_equal(tp$HETP_USP, 150/tp$N_USP)                             # H = L/N (L in mm)
})

test_that("Resolution: USP/EP/JP = 1.18 (tR2 - tR1)/(wh1 + wh2) on Gaussian peaks", {
  det <- pharm_q(chrom_detect(pharm_gauss(), plotset = "none", rej = pharm_norej))
  r <- pharm_q(chrom_res(det, peaks1 = 2, peaks2 = 3, method = c("W50_1", "Wtan")))$results
  expect_equal(r$res_W50_1, 1.18*0.6/(pharm_w50(0.04) + pharm_w50(0.05)), tolerance = 0.002)
  expect_equal(r$res_Wtan, 2*0.6/(4*0.04 + 4*0.05), tolerance = 0.01)
})

test_that("Retention factor k = (tR - tM)/tM and separation factor alpha = k2/k1", {
  det <- pharm_q(chrom_detect(pharm_gauss(), plotset = "none", rej = pharm_norej))
  k <- pharm_q(chrom_retf(det, t0_mode = "peak", t0 = 1, peaks = c(2, 3)))$results
  kcol <- grep("^k", colnames(k), value = TRUE)[1]
  expect_equal(as.numeric(k[[kcol]]), c(4, 4.6), tolerance = 1e-3)
  a <- pharm_q(chrom_sepf(det, peaks1 = 2, peaks2 = 3, ks = c(1, "peak")))$results
  expect_equal(as.numeric(a$sep_factor), 4.6/4, tolerance = 1e-3)
})

test_that("Symmetry factor at 5% (Tf = w0.05/2d) and asymmetry at 10% (b/a): 1 for Gaussian peaks, the model's own values for a tailing peak", {
  det <- pharm_q(chrom_detect(pharm_gauss(), plotset = "none", rej = pharm_norej))
  a <- pharm_q(chrom_asym(det, method = c("As", "Tf"), plotset = "none"))$results
  expect_equal(a$Tf, rep(1, 3), tolerance = 0.005)
  expect_equal(a$As, rep(1, 3), tolerance = 0.005)
  # An exponentially-modified Gaussian peak (tau = sigma): the half-widths at 5% and 10% of its height on the noise-free curve
  emg <- function(t, mu = 5, s = 0.05, tau = 0.05) { y <- exp(s^2/(2*tau^2) - (t - mu)/tau)*stats::pnorm((t - mu)/s - s/tau); 100*y/max(y) }
  tt <- seq(0, 12, by = 0.0005); y <- emg(tt); im <- which.max(y)
  hw <- function(f) { l <- max(which(y[seq_len(im)] <= f*100)); r <- im - 1 + min(which(y[im:length(y)] <= f*100))
    c(a = tt[im] - stats::approx(y[l:(l + 1)], tt[l:(l + 1)], f*100)$y, b = stats::approx(y[(r - 1):r], tt[(r - 1):r], f*100)$y - tt[im]) }
  h5 <- hw(0.05); h10 <- hw(0.10)
  t <- seq(0, 12, by = 0.002)
  d2 <- pharm_q(chrom_detect(data.frame(Time = t, Signal = emg(t)), plotset = "none", rej = pharm_norej))
  a2 <- pharm_q(chrom_asym(d2, method = c("As", "Tf"), plotset = "none"))$results
  expect_equal(a2$Tf, unname((h5["a"] + h5["b"])/(2*h5["a"])), tolerance = 0.01)
  expect_equal(a2$As, unname(h10["b"]/h10["a"]), tolerance = 0.01)
})

test_that("Signal-to-noise: S/N = 2H/h with h the peak-to-peak noise of a blank over 5 widths at half height", {
  set.seed(7)
  d <- pharm_gauss()
  bl <- data.frame(Time = d$Time, Signal = stats::rnorm(nrow(d), 0, 0.3))
  pe <- pharm_q(chrom_detect(d, plotset = "none", rej = pharm_norej, blank = bl))$results$Peak_Extents
  i <- which.min(abs(pe$rt_finmax - 5))
  h <- diff(range(bl$Signal[abs(bl$Time - 5) <= 5*pharm_w50(0.04)/2]))
  expect_equal(pe$sn_ratio[i], 2*100/h, tolerance = 0.03)          # H = 100; the window width from 1.18 x the inflection width
})

test_that("Plates per metre: N/m = N/L = 1000/HETP (L in mm) from the USP plate number", {
  det <- pharm_q(chrom_detect(pharm_gauss(), plotset = "none", rej = pharm_norej))
  tp <- pharm_q(chrom_tplate(det, method = "USP", len = 150))$results
  tr <- c(1, 5, 5.6); s <- c(0.02, 0.04, 0.05)
  expect_equal(1000/tp$HETP_USP, tp$N_USP/0.150)                          # N/L with L = 150 mm = 0.150 m
  expect_equal(1000/tp$HETP_USP, 5.54*(tr/pharm_w50(s))^2/0.150, tolerance = 0.002)
})

# Two overlapping Gaussian peaks (heights 100 and 40, sigma 0.05 min, 0.25 min apart) after a resolved dead-time marker
pharm_pair <- function(t) 100*exp(-0.5*((t - 1)/0.02)^2) + 100*exp(-0.5*((t - 5)/0.05)^2) + 40*exp(-0.5*((t - 5.25)/0.05)^2)

test_that("Peak-to-valley ratio: p/v = Hp/Hv (minor peak height over valley height) on overlapping Gaussian peaks; NA for a baseline-resolved pair", {
  t <- seq(0, 12, by = 0.002)
  det <- pharm_q(chrom_detect(data.frame(Time = t, Signal = pharm_pair(t)), plotset = "none", rej = pharm_norej))
  pv <- pharm_q(chrom_pv(det))
  r <- pv$results
  expect_equal(nrow(r), 2)
  # Hp and Hv measured directly on the noise-free model curve (baseline zero)
  tt <- seq(4.9, 5.4, by = 1e-6); y <- pharm_pair(tt)
  hp <- max(y[tt > 5.15]); hv <- min(y[tt > 5 & tt < 5.25])
  expect_equal(r$minor[2], 3)
  expect_equal(r$Hp[2], hp, tolerance = 0.005)
  expect_equal(r$Hv[2], hv, tolerance = 0.005)
  expect_equal(r$pv[2], hp/hv, tolerance = 0.005)
  # the dead-time marker and the first peak are baseline-resolved: p/v does not apply
  expect_equal(r$Hv[1], 0); expect_true(is.na(r$pv[1]))
  expect_match(pv$information, "baseline-resolved, so the peak-to-valley ratio does not apply (NA): 1-2.", fixed = TRUE)
})

test_that("Relative retention: r = (tRi - tM)/(tRst - tM) = k_i/k_st and rG = tRi/tRst with the reference peak 3", {
  det <- pharm_q(chrom_detect(pharm_gauss(), plotset = "none", rej = pharm_norej))
  rr <- pharm_q(chrom_retf(det, t0_mode = "peak", t0 = 1, ref = 3))
  r <- rr$results
  expect_equal(r$id, c(2, 3))
  expect_equal(r$r, r$k/r$k[r$id == 3])                                   # r = k_i/k_st
  expect_equal(r$r, c(4/4.6, 1), tolerance = 1e-3)
  expect_equal(r$rG, c(5/5.6, 1), tolerance = 1e-3)
  expect_identical(r$r[2], 1); expect_identical(r$rG[2], 1)               # the reference peak itself
  expect_equal(rr$ref, 3); expect_equal(rr$ref_rt, 5.6, tolerance = 1e-3)
  expect_match(rr$information, "reference peak 3", fixed = TRUE)
})

test_that("The formula specification cites existing conformance tests, and each of its tables is one block", {
  f <- system.file("validation", "formula_specification.md", package = "lcqc")
  skip_if(f == "", "formula specification not found")
  spec <- readLines(f, warn = FALSE, encoding = "UTF-8")
  # every test cited in a 'Test' row (in italics, ending with an ellipsis) starts the name of a test
  cited <- unlist(regmatches(spec[startsWith(spec, "| Test |")], gregexpr("[*][^*]+ \u2026[*]", spec[startsWith(spec, "| Test |")])))
  cited <- sub(" \u2026[*]$", "", sub("^[*]", "", cited))
  expect_gt(length(cited), 5)
  src <- unlist(lapply(list.files(test_path(), pattern = "^test-.*[.]R$", full.names = TRUE), readLines, warn = FALSE, encoding = "UTF-8"))
  names_t <- unlist(regmatches(src, regexpr("(?<=test_that[(]\")[^\"]+", src, perl = TRUE)))
  for (k in cited) expect_true(any(startsWith(names_t, k)), info = k)
  # a table row after an empty line must be a header row (followed by the '| --- |' line), else it is not part of a table
  rows <- which(startsWith(spec, "|"))
  after_blank <- rows[rows > 1 & !nzchar(trimws(spec[pmax(rows - 1, 1)]))]
  for (i in after_blank) expect_match(spec[i + 1], "^[|] *-", info = spec[i])
})
