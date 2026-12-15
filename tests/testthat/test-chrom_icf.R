test_that("chrom_icf() works", {
  det_res <- wf_detpeaks
  sink(nullfile())
  icf_res <- chrom_icf(det_res, method = "egh", modres = FALSE)
  sink()
  expect_true(all(c("main_data", "integ_res", "information", "call") %in% names(icf_res)))
})

test_that("chrom_export() writes a deconvolution made with excluded peaks, and the peak maxima", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  int <- q(chrom_skim(wf_detpeaks, method = "pdrop", plotset = "none"))
  icf <- q(chrom_icf(wf_detpeaks, method = "gs", optmet = "Nelder-Mead", modres = FALSE, plotset = "none"))
  # (the app leaves manually excluded peaks out of the results and names them in the information)
  icf$integ_res <- icf$integ_res[icf$integ_res$peak != 2, ]
  icf$information <- paste0(icf$information, "\nPeaks excluded manually (included in the counts above, left out of the results): 2.")
  ex <- tempfile("lcqc_export"); dir.create(ex); on.exit(unlink(ex, recursive = TRUE))
  q(chrom_export(list(int = int, icf = icf), expath = ex))
  L <- readLines(list.files(ex, "LCQC_Results.tab", recursive = TRUE, full.names = TRUE))
  expect_match(L[grep("^Accurate and baseline-corrected peak maxima", L) + 1], "acc_x")
  expect_true(any(grepl("^Peak List with Areas and Model Types", L)))
  expect_true(any(grepl("^Peaks excluded manually .*: 2\\.", L)))
})

test_that("icf_plausible rejects a peak curve that peaks outside its peak or keeps too little of its area", {
  t <- seq(0, 10, by = 0.01)
  g <- function(m, h = 1) h * exp(-((t - m) / 0.2)^2 / 2)
  lims <- rbind(c(3, 5), c(5, 7)); sig <- c(0.2, 0.2); drop <- c(0.5, 0.5)
  expect_true(icf_plausible(list(g(4), g(6)), t, lims, sig, drop))
  #(the maximum of the second curve lies at 8.5, outside its peak at 5-7 widened by sigma; at 7.15 it is within)
  expect_false(icf_plausible(list(g(4), g(8.5)), t, lims, sig, drop))
  expect_true(icf_plausible(list(g(4), g(7.15)), t, lims, sig, drop))
  #(less than 10% of the Perpendicular Drop area, zero, or not finite; 20% passes the check of the single curve, grptol = Inf,
  #but the two curves then hold only 60% of the group, which fails the check of the group)
  expect_false(icf_plausible(list(g(4), g(6, h = 1e-4)), t, lims, sig, drop, grptol = Inf))
  expect_false(icf_plausible(list(g(4), g(6, h = 0.05)), t, lims, sig, drop, grptol = Inf))
  expect_true(icf_plausible(list(g(4), g(6, h = 0.2)), t, lims, sig, drop, grptol = Inf))
  expect_false(icf_plausible(list(g(4), g(6, h = 0.2)), t, lims, sig, drop))
  expect_false(icf_plausible(list(g(4), rep(0, length(t))), t, lims, sig, drop))
  expect_false(icf_plausible(list(g(4), replace(g(6), 10, NaN)), t, lims, sig, drop))
  #(the curves together within 25% of the summed Perpendicular Drop areas: 1.0 against 1.2 passes, against 1.8 fails)
  expect_true(icf_plausible(list(g(4), g(6)), t, lims, sig, c(0.6, 0.6)))
  expect_false(icf_plausible(list(g(4), g(6)), t, lims, sig, c(0.9, 0.9)))
  #(a flat curve, above half its maximum at both ends of the group, and a curve whose maximum is the last point of the group)
  expect_false(icf_plausible(list(g(4), 0.01 * exp(-((t - 6) / 20)^2 / 2)), t, lims, sig, c(0.5, 0.1)))
  lims2 <- rbind(c(3, 5), c(5, 10))
  expect_false(icf_plausible(list(g(4), g(10)), t, lims2, sig, c(0.5, 0.25)))
  expect_true(icf_plausible(list(g(4), g(9.5)), t, lims2, sig, c(0.5, 0.49)))
})

test_that("chrom_icf integrates a group without a plausible fit by Perpendicular Drop and says so", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  ok <- q(chrom_icf(wf_detpeaks, method = "gs", optmet = "Nelder-Mead", plotset = "none"))
  expect_equal(nrow(ok$not_fitted), 0)
  fused <- ok$integ_res$group %in% ok$integ_res$group[duplicated(ok$integ_res$group)]
  skip_if(!any(fused), "no fused groups")
  local_mocked_bindings(icf_plausible = function(...) FALSE)
  r <- q(chrom_icf(wf_detpeaks, method = "gs", optmet = "Nelder-Mead", plotset = "none"))
  ir <- r$integ_res
  expect_equal(sort(r$not_fitted$peak), sort(ir$peak[fused]))
  expect_true(all(ir$model_type[fused] == "none") && all(is.na(ir$model_rmse[fused])))
  #(the areas are those between the peak boundaries)
  md <- r$main_data
  drop <- sapply(which(fused), function(j) { k <- which(md$x >= ir$start_rt[j] & md$x <= ir$end_rt[j]); sum(diff(md$x[k]) * (md$y[k][-1] + md$y[k][-length(k)]) / 2) })
  expect_equal(ir$pa[fused], drop, tolerance = 1e-6)
  expect_equal(ir$pa[!fused], ok$integ_res$pa[!fused])
  expect_match(r$information, paste0(length(unique(ir$group[fused])), " peak group(s) had no plausible model fit"), fixed = TRUE)
  #(a single modelled peak is named in the singular)
  r1 <- q(chrom_icf(wf_detpeaks, method = "gs", optmet = "Nelder-Mead", modres = TRUE, plotset = "none"))
  expect_match(r1$information, "[:;] 1 peak at retention times")
  expect_false(grepl("\\b1 peaks\\b", r1$information))
})

test_that("icf_plot draws the peak models in two layers with the original peak IDs, and thins a long chromatogram", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  r <- q(chrom_icf(wf_detpeaks, method = "gs", optmet = "Nelder-Mead", plotset = "none"))
  md <- r$main_data; ids <- r$integ_res$peak
  p <- q(icf_plot(md, plotind = TRUE))$Modeled_Peaks
  #(chromatogram, peak curves, peak areas, labels; each peak only over its own rows)
  expect_length(p$layers, 4)
  expect_equal(nrow(p$layers[[2]]$data), sum(!is.na(as.matrix(md[, paste0("peak_", ids)]))))
  expect_equal(p$layers[[4]]$aes_params$label, ids)
  p2 <- q(icf_plot(md[, colnames(md) != "peak_2"], plotind = TRUE))$Modeled_Peaks
  expect_false("peak_2" %in% p2$layers[[2]]$data$peak)
  expect_equal(p2$layers[[4]]$aes_params$label, setdiff(ids, 2))
  #A chromatogram of 60000 points: fewer points drawn, the highest and lowest kept
  n <- 60000; x <- seq(0, 60, length.out = n); y <- 100 * exp(-((x - 30) / 0.05)^2 / 2) + sin(x)
  k <- abs(x - 30) < 0.3
  long <- data.frame(ind = seq_len(n), x = x, orig_y = y, corr_y = y, bline = ifelse(k, 0, NA), y = ifelse(k, y, NA), model_type = ifelse(k, "gs", NA),
                     modsum_y = ifelse(k, y, NA), peak_1 = ifelse(k, y, NA), group = ifelse(k, 1, NA))
  pl <- q(icf_plot(long, plotind = TRUE))
  expect_lt(nrow(pl$Modeled_Groups$data), 25000)
  expect_equal(range(pl$Modeled_Peaks$data$corr_y), range(y))
  expect_equal(nrow(pl$Modeled_Peaks$layers[[2]]$data), sum(k))
  #(peak and group models of more than 20000 points are thinned the same way, keeping their first, last and highest point)
  k2 <- x > 5 & x < 55
  long2 <- data.frame(ind = seq_len(n), x = x, orig_y = y, corr_y = y, bline = ifelse(k2, 0, NA), y = ifelse(k2, y, NA), model_type = ifelse(k2, "gs", NA),
                      modsum_y = ifelse(k2, y, NA), peak_1 = ifelse(k2, y, NA), group = ifelse(k2, 1, NA))
  pl2 <- q(icf_plot(long2, plotind = TRUE))
  for (d in list(pl2$Modeled_Peaks$layers[[2]]$data, pl2$Modeled_Groups$layers[[2]]$data)) {
    yy <- if ("y" %in% names(d)) d$y else d$modsum_y
    expect_lt(nrow(d), sum(k2) / 2)
    expect_equal(range(d$x), range(x[k2]))
    expect_equal(max(yy), max(y[k2]))
  }
})

test_that("chrom_icf with the default settings no longer reports a curve of another peak, or a vanished peak (bundled exlc4)", {
  skip_unless_full_tests()
  q <- function(x) { sink(nullfile()); on.exit(sink()); suppressWarnings(x) }
  df <- as.data.frame(lcqc::exlc4)[, 1:2]
  #(peak detection as the app makes it with its default settings)
  det <- q(chrom_detect(chrom = df, vars = names(df), sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
                        der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
                        mpts = c(3, 3), crosspts = c(2, 2), fchrom = NA, trange = range(df[, 1]), pnms = NA, asprat = 0.71, rej_logic = c("OR", "OR"),
                        zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005), 0), plot_corr = TRUE,
                        plotset = "none", smooth = c("tri", "tri"), ma_pts = c("auto", 7), ma_passes = c("auto", 1)))
  set.seed(1)
  r <- q(chrom_icf(det, plotset = "none"))
  ir <- r$integ_res; md <- r$main_data
  m <- ir[ir$model_type != "none", ]
  skip_if(nrow(m) == 0, "no modelled groups")
  #(before: two curves of a group of 4 peaks had their maximum in the neighbouring peak)
  cmax <- sapply(m$peak, function(k) md$x[which.max(md[[paste0("peak_", k)]])])
  drop <- sapply(seq_len(nrow(m)), function(j) { k <- which(md$x >= m$start_rt[j] & md$x <= m$end_rt[j]); sum(diff(md$x[k]) * (md$y[k][-1] + md$y[k][-length(k)]) / 2) })
  #(a maximum may lie up to 1 sigma outside its peak, as icf_plausible allows; sigma from the inflection points)
  pe <- det$results$Peak_Extents[match(m$peak, det$results$Peak_Extents$peak), ]
  sig <- rowMeans(abs(cbind(pe$rt_finmax - pe$rt_linf, pe$rt_rinf - pe$rt_finmax)), na.rm = TRUE)
  expect_true(all(cmax >= m$start_rt - sig & cmax <= m$end_rt + sig))
  #(and it is nearer to its own apex than to the apex of any other peak)
  apx <- det$results$Peak_Extents$rt_finmax
  expect_true(all(abs(cmax - pe$rt_finmax) <= sapply(seq_along(cmax), function(j) min(abs(cmax[j] - apx[-match(m$peak[j], det$results$Peak_Extents$peak)])))))
  expect_true(all(m$pa >= 0.1 * abs(drop)))
})

test_that("chrom_icf keeps no flat curve and no curve far above its peak (bundled exgc_shim1, 20-30 min, all models and optimizers)", {
  skip_unless_full_tests()
  q <- function(x) { sink(nullfile()); on.exit(sink()); suppressWarnings(suppressMessages(x)) }
  g <- q(read_shim(system.file("extdata", "exgc_shim1.txt", package = "lcqc"), mode = "fid"))
  d <- g$chromatogram; while(!is.data.frame(d)) d <- d[[1]]
  d <- as.data.frame(d)[d[[1]] >= 20 & d[[1]] <= 30, 1:2]
  det <- q(chrom_detect(chrom = d, vars = names(d), sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
                        der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
                        mpts = c(3, 3), crosspts = c(2, 2), fchrom = NA,
                        zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005), 0), plot_corr = TRUE,
                        plotset = "none"))
  r <- q(chrom_icf(det, method = "all", optmet = "all", crit_w = "auto", plotset = "none"))
  ir <- r$integ_res; md <- r$main_data
  m <- ir[ir$model_type != "none", ]
  skip_if(nrow(m) == 0, "no modelled groups")
  #(before: an EGH curve constant over its whole group gave a small shoulder 135 times its Perpendicular Drop area)
  drop <- sapply(seq_len(nrow(m)), function(j) { k <- which(md$x >= m$start_rt[j] & md$x <= m$end_rt[j]); sum(diff(md$x[k]) * (md$y[k][-1] + md$y[k][-length(k)]) / 2) })
  #(a small peak beside a much larger one may still get a few times its drop area: the group check cannot see that)
  expect_true(all(m$pa < 10 * abs(drop)))
  edge <- sapply(seq_len(nrow(m)), function(j) { k <- which(md$group == m$group[j]); y <- md[[paste0("peak_", m$peak[j])]][k]
    which.max(y) %in% c(1, length(k)) })
  expect_false(any(edge))
})

test_that("icf_plot draws peak labels at their peaks and works for peaks at the very ends of the data", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  #(a peak region from the first to the last row: the displayed range was taken from rows 1 - 3 and n + 3, and failed)
  n <- 200; x <- seq(50, 60, length.out = n); y <- 100 * exp(-((x - 55) / 0.5)^2 / 2)
  md <- data.frame(ind = seq_len(n), x = x, orig_y = y, corr_y = y, bline = 0, y = y, model_type = "gs", modsum_y = y, peak_1 = y, group = 1)
  pl <- q(icf_plot(md, plotind = TRUE))
  #(the label was drawn 0.005 times the last retention time to the left of its peak)
  lab <- ggplot2::layer_data(pl$Modeled_Peaks, length(pl$Modeled_Peaks$layers))
  expect_equal(lab$x, x[which.max(y)])
  expect_equal(range(ggplot2::ggplot_build(pl$Modeled_Peaks)$layout$panel_params[[1]]$x.range), range(x), tolerance = 0.06)
})

test_that("chrom_icf(peaks = ) models only the groups of the chosen peaks and names the others", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  #(three pairs of fused peaks)
  x <- seq(0, 12, by = 0.01); y <- rep(0, length(x))
  for (m in c(2, 6, 10)) y <- y + 100 * exp(-((x - m)/0.06)^2/2) + 60 * exp(-((x - m - 0.18)/0.06)^2/2)
  set.seed(2); y <- y + stats::rnorm(length(x), 0, 0.05)
  det <- q(suppressWarnings(chrom_detect(data.frame(Time = x, Signal = y), vars = c("Time", "Signal"), plotset = "none")))
  pe <- det$results$Peak_Extents
  sz <- table(pe$group); fused <- as.numeric(names(sz)[sz >= 2 & sz <= 5])
  expect_gte(length(fused), 2)
  g1 <- fused[1]; p1 <- pe$peak[pe$group == g1][1]
  r0 <- q(chrom_icf(det, method = "gs", optmet = "Nelder-Mead", modres = FALSE, plotset = "none"))
  r <- q(chrom_icf(det, method = "gs", optmet = "Nelder-Mead", modres = FALSE, plotset = "none", peaks = p1))
  expect_equal(nrow(r0$not_selected), 0)
  expect_setequal(unique(r$not_selected$group), setdiff(fused, g1))
  expect_true(all(r$integ_res$model_type[r$integ_res$group %in% setdiff(fused, g1)] == "none"))
  #(the chosen group is fitted as without a choice)
  expect_equal(r$integ_res[r$integ_res$group == g1, c("model_type", "pa")], r0$integ_res[r0$integ_res$group == g1, c("model_type", "pa")])
  expect_match(r$information, paste0(length(fused) - 1, " peak group(s) were not selected for deconvolution and were integrated without models: "), fixed = TRUE)
  expect_error(chrom_icf(det, peaks = "1"), "'peaks' must be NULL")
})
