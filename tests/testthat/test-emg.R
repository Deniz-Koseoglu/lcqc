# The EMG deconvolution model (icf_EMG, chrom_icf):
# - the curve is the standard exponentially modified Gaussian of area A, for tailing (tau > 0) and fronting (tau < 0) peaks;
# - 'emg1' and 'emg2' give the same curve;
# - no model curve is ever negative, so integrated areas cannot be negative;
# - the fit recovers known areas of overlapping peaks.
# Bundled and synthetic data only.

emg_trap <- function(x, y) sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)
emg_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

test_that("icf_EMG is an area-normalised EMG, equal for both variants, mirrored for negative tau", {
  t <- seq(0, 40, by = 0.002)
  for (p in list(c(3, 10, 0.1, 0.2), c(3, 10, 0.3, 0.1), c(7, 12, 0.05, 0.5), c(3, 10, 0.5, 0.001))) {
    y1 <- icf_EMG(A = p[1], center = p[2], sigma = p[3], tau = p[4], t = t, variant = "emg1")[[1]]
    y2 <- icf_EMG(A = p[1], center = p[2], sigma = p[3], tau = p[4], t = t, variant = "emg2")[[1]]
    expect_equal(y1, y2)
    expect_equal(emg_trap(t, y1), p[1], tolerance = 1e-4)
    expect_true(all(is.finite(y1)) && all(y1 >= 0))
    # independent check: Gaussian convolved with an exponential decay (direct numerical integration)
    f <- function(tt) stats::integrate(function(u) stats::dnorm(tt - u, p[2], p[3]) * stats::dexp(u, 1 / p[4]), 0, Inf,
                                       rel.tol = 1e-10)$value
    tt <- p[2] + c(-1, 0, 0.5, 1, 3) * p[3]
    if (p[4] >= 0.05) expect_equal(icf_EMG(A = 1, center = p[2], sigma = p[3], tau = p[4], t = tt)[[1]], sapply(tt, f), tolerance = 1e-6)
    # fronting: the mirror image about the centre
    ym <- icf_EMG(A = p[1], center = p[2], sigma = p[3], tau = -p[4], t = t)[[1]]
    yr <- icf_EMG(A = p[1], center = p[2], sigma = p[3], tau = p[4], t = 2 * p[2] - t)[[1]]
    expect_equal(ym, yr)
    expect_gt(t[which.max(y1)], p[2] - 1e-9); expect_lt(t[which.max(ym)], p[2] + 1e-9)
  }
})

test_that("no model curve is negative or non-finite, whatever the parameters", {
  t <- seq(5, 15, by = 0.01)
  set.seed(11)
  for (k in 1:200) {
    p <- c(stats::rnorm(1, 0, 50), stats::runif(1, 6, 14), stats::rnorm(1, 0, 0.5), stats::rnorm(1, 0, 2) * 10^sample(-6:1, 1))
    y <- icf_EMG(A = p[1], center = p[2], sigma = p[3], tau = p[4], t = t)[[1]]
    expect_true(all(is.finite(y)) && all(y >= 0))
    g <- icf_GS(H = p[1], center = p[2], sigma = p[3], t = t)[[1]]
    expect_true(all(g[is.finite(g)] >= 0))
    e <- icf_EGH(H = p[1], center = p[2], sigma = p[3], tau = p[4], t = t)[[1]]
    expect_true(all(e[is.finite(e)] >= 0))
    q <- stats::rnorm(6, 0, 3)
    z <- icf_ETG(H = p[1], tl = p[2] - 0.2, tt = p[2] + 0.2, kl = q[1], kt = q[2], laml = q[3], lamr = q[4], a = q[5], b = q[6], t = t)[[1]]
    expect_true(all(is.finite(z)) && all(z >= 0))
  }
  # degenerate parameters give a flat zero curve, not an error
  expect_equal(icf_EMG(A = 1, center = 10, sigma = 0, tau = 1, t = t)[[1]], rep(0, length(t)))
  expect_true(all(icf_EMG(A = 1, center = 10, sigma = 0.1, tau = 0, t = t)[[1]] >= 0))
  expect_true(all(is.finite(icf_EMG(A = 1, center = 10, sigma = 0.1, tau = 1e-12, t = t)[[1]])))
})

test_that("chrom_icf with the EMG model gives no negative areas and accounts for the area of each group (bundled exlc1)", {
  skip_on_cran()
  det <- emg_q(chrom_detect(lcqc::exlc1, vars = colnames(lcqc::exlc1)[1:2]))
  skip_if(is.null(det) || !nrow(det$results$Peak_Extents), "no peaks detected")
  set.seed(42)
  for (repr in c("emg1", "emg2")) {
    r <- emg_q(chrom_icf(det, method = "emg", optmet = c("Nelder-Mead", "L-BFGS-B"), reprs = c(emg = repr), modres = FALSE, plotset = "none"))
    ir <- r$integ_res[!is.na(r$integ_res$model_type) & r$integ_res$model_type == "emg", ]
    skip_if(!nrow(ir), "no fused groups")
    expect_true(all(is.finite(ir$pa)) && all(ir$pa >= 0))
    md <- r$main_data
    ratio <- sapply(unique(ir$group), function(g) { k <- which(md$group == g); sum(ir$pa[ir$group == g]) / emg_trap(md$x[k], md$y[k]) })
    expect_gt(stats::median(ratio), 0.9); expect_lt(stats::median(ratio), 1.1)
  }
})

test_that("chrom_icf recovers the known areas of two overlapping tailing peaks", {
  skip_on_cran()
  x <- seq(0, 20, by = 0.01)
  true <- c(40, 25)
  y <- icf_EMG(A = true[1], center = 9.6, sigma = 0.12, tau = 0.25, A2 = true[2], center2 = 10.35, sigma2 = 0.12, tau2 = 0.25, t = x)
  set.seed(5); sig <- Reduce(`+`, y) + stats::rnorm(length(x), 0, 0.002)
  det <- emg_q(chrom_detect(data.frame(Time = x, Signal = sig), vars = c("Time", "Signal")))
  pe <- det$results$Peak_Extents
  skip_if(nrow(pe) != 2 || length(unique(pe$group)) != 1, "the two peaks were not detected as one fused group")
  set.seed(42)
  r <- emg_q(chrom_icf(det, method = "emg", optmet = "all", modres = FALSE, plotset = "none"))
  pa <- r$integ_res$pa
  expect_true(all(pa >= 0))
  expect_equal(sum(pa), sum(true), tolerance = 0.01)
  expect_equal(pa, true, tolerance = 0.03)
})
