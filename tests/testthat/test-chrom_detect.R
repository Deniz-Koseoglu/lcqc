test_that("chrom_detect() works", {
  sink(nullfile())
  res <- chrom_detect(simlc1)
  sink()
  expect_equal(names(res), c("results","plots"))
})

test_that("a peak that shares a boundary with its neighbour is never typed baseline-resolved", {
  for(d in list(lcqc::exlc1, lcqc::exlc3, lcqc::exlc11)) {
    det <- suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))); out }))
    pe <- det$results$Peak_Extents; n <- nrow(pe)
    shared_l <- c(FALSE, pe$ind_starts[-1] == pe$ind_ends[-n])
    shared_r <- c(pe$ind_ends[-n] == pe$ind_starts[-1], FALSE)
    expect_false(any(pe$ptype == "B" & (shared_l | shared_r)))
    expect_false(any(shared_l & pe$lb_type == "B"))
    expect_false(any(shared_r & pe$rb_type == "B"))
  }
})

test_that("S/N, minimum height, width and area are measured from the peak's own baseline, so a signal offset does not change them", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  d <- lcqc::simlc1
  off <- d; off[[2]] <- off[[2]] + 1e5
  a <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))$results$Peak_Extents
  b <- q(chrom_detect(off, vars = colnames(off)[1:2], plotset = "none"))$results$Peak_Extents
  expect_equal(nrow(a), nrow(b))
  expect_equal(a$sn_ratio, b$sn_ratio, tolerance = 1e-6)
  expect_equal(a$inf_wd, b$inf_wd)
  expect_equal(a$top_pa, b$top_pa, tolerance = 1e-6)
  #(the shoulder's area is measured above the baseline of its group, so it stays positive)
  expect_true(any(a$ptype == "S") && all(a$top_pa > 0))
  #a S/N filter removes the same peaks with and without the offset
  ra <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(sn = 50), plotset = "none"))$results$Peak_Extents
  rb <- q(chrom_detect(off, vars = colnames(off)[1:2], rej = c(sn = 50), plotset = "none"))$results$Peak_Extents
  expect_equal(ra$ind_finmax, rb$ind_finmax)
})

test_that("shoulder and round peaks are measured from the baseline of their group; a height or area that cannot be measured never removes a peak", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  #exlc6: shoulders and a round peak on the flanks of their neighbours, whose tops lie below the line between their own boundaries
  d <- lcqc::exlc6
  pe <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
  sr <- pe$ptype %in% c("S", "R")
  expect_gte(sum(sr), 3)
  expect_true(all(pe$pk_ht[sr] > 0 & pe$sn_ratio[sr] > 3))
  expect_true(all(pe$top_pa[sr] > 0, na.rm = TRUE))
  expect_equal(pe$sn_ratio/pe$pk_ht, rep(pe$sn_ratio[1]/pe$pk_ht[1], nrow(pe)))
  #so a S/N filter of 3 keeps all of them (it removes only fused peaks less than 0.3 high next to tops of 100 and more: with the
  #pharmacopoeia S/N, 2H/h, their S/N is below 3; the one at 1055.5 s is 0.21 high since the Liftoff/Touchdown noise floor is capped
  #at 1 % of a peak's own slope difference, which fuses it with its neighbour)
  kept <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA, sn = 3), plotset = "none"))$results$Peak_Extents$ind_finmax
  expect_true(all(pe$ind_finmax[sr] %in% kept))
  expect_true(all(pe$pk_ht[!pe$ind_finmax %in% kept] < 0.3))
  #the group baseline never lies above the signal, and is the straight start-end line where the signal stays above that line
  gb <- getFromNamespace(".grp_base", "lcqc")
  s <- c(0, 5, 9, 6, 2, 3, 1)
  expect_true(all(gb(s, 1, 7)(1:7) <= s))
  expect_equal(gb(c(0, 5, 9, 6, 5, 3, 2), 1, 7)(1:7), seq(0, 2, length.out = 7))
  #a group baseline above the tops (not measurable): NA height, S/N and area, and the filters keep these peaks
  local_mocked_bindings(.grp_base = function(sig, s, e) function(x) rep(max(sig, na.rm = TRUE) + 1, length(x)))
  r <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA, sn = 1e9), plotset = "none"))$results
  #(only shoulder and round peaks are kept: those of the unmocked run, and the marker at index 1911, which the mocked baseline
  #leaves without a top above its own start-end line next to a neighbour it shares a boundary with, so it is typed S, not merged; once its neighbours are removed it is listed as B)
  expect_true(all(pe$ind_finmax[sr] %in% r$Peak_Extents$ind_finmax))
  expect_true(all(setdiff(r$Peak_Extents$ind_finmax, pe$ind_finmax[sr]) %in% 1911))
  expect_true(all(is.na(r$Peak_Extents[, c("pk_ht", "sn_ratio", "top_pa")])))
  expect_match(r$information, "could not be measured")
  #the area filter keeps them too (a peak without both inflection points still fails it); since the areas of all peak types now come
  #from the group baseline (DEC1), the mocked baseline makes every area unmeasurable, so every peak with both inflection points is kept
  #(the mocked baseline also changes the peaks found, since the baseline separation of neighbouring peaks (.base_sep) uses the group
  #baseline too: compare with the mocked run)
  pm <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
  r <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA, pa = 1e9), plotset = "none"))$results
  expect_equal(r$Peak_Extents$ind_finmax, pm$ind_finmax[pm$ptype == "R" | !is.na(pm$inf_wd)])
})

test_that("FastChrom ('auto' or a number) only moves peak boundaries inwards and never past the apex", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  for(d in list(lcqc::exlc1, lcqc::exlc3)) {
    a <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
    for(fc in list("auto", 1)) {
      b <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), fchrom = fc, plotset = "none"))$results$Peak_Extents
      expect_true(all(b$ind_starts < b$ind_finmax & b$ind_finmax < b$ind_ends))
      #no peak is lost, and no peak gets wider
      expect_equal(b$ind_finmax, a$ind_finmax)
      expect_true(all(b$ind_starts >= a$ind_starts & b$ind_ends <= a$ind_ends))
      #a boundary never moves inside the peak's inflection points
      expect_true(all(is.na(b$ind_linf) | b$ind_starts < b$ind_linf))
      expect_true(all(is.na(b$ind_rinf) | b$ind_ends > b$ind_rinf))
    }
  }
  expect_error(chrom_detect(lcqc::exlc1, vars = colnames(lcqc::exlc1)[1:2], fchrom = "wide", plotset = "none"))
})

test_that("bunching keeps closely sampled peaks that each have their own maximum and valley, and otherwise the tallest", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  n <- 600; set.seed(1)
  y <- rowSums(sapply(1:12, function(j) 1000*exp(-((1:n) - (200 + j*8))^2/(2*1.5^2)))) + rnorm(n, 0, 1)
  pe <- q(chrom_detect(data.frame(Time = (1:n)/120, Signal = y), rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
  expect_equal(sum(sapply(1:12, function(j) any(abs(pe$ind_finmax - (200 + j*8)) <= 1))), 12)
  db <- getFromNamespace("detect_bunch", "lcqc")
  sg <- c(rep(0, 20), 1, 3, 9, 10, 9.5, 9.8, 10.5, 9, 3, 1, rep(0, 20))
  expect_equal(q(db(c(24, 25, 27), numeric(0), NA, sig = sg)), 27)
})

test_that("detection options: zero-crossing points near the data ends, rm_neg, lone peak types and the information text", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  d <- lcqc::exlc1
  #a larger number of zero-crossing points used to stop the detection ("only 0's may be mixed with negative subscripts")
  expect_gt(nrow(q(chrom_detect(d, crosspts = c(8, 8), rej = c(wd = NA), plotset = "none"))$results$Peak_Extents), 0)
  #rm_neg is passed on to the baseline correction
  r <- q(chrom_detect(d, bline_method = "als", rm_neg = FALSE, rej = c(wd = NA), plotset = "none"))
  expect_lt(min(r$results$Chromatogram$Signal_als), 0)
  #a peak left alone (first, last or single) gets baseline boundaries and type "B"
  gp <- getFromNamespace("grp_pks", "lcqc")
  expect_equal(unlist(gp(10, 20, data.frame(ptype = "F", lb_type = "F", rb_type = "B"))$pclass), c(ptype = "B", lb_type = "B", rb_type = "B"))
  #method names and numbers in the information text (an even number of points is increased by 1)
  info <- q(chrom_detect(d, amp_thres = "quant", smooth = c("sg_quart", "tri"), ma_pts = c(8, 8), ma_passes = c(1, 1, 1),
                         rej = c(wd = NA), plotset = "none"))$results$information
  expect_match(info, "Savitzky-Golay (quartic) ('sg_quart') with 9 points", fixed = TRUE)
  expect_match(info, "using quantile ('quant')", fixed = TRUE)
  info <- q(chrom_detect(d, amp_thres = 1e-5, rej = c(wd = NA), plotset = "none"))$results$information
  expect_match(info, "set at 0.00001 manually", fixed = TRUE)
})

test_that("automatic smoothing follows the width of the real peaks, not of the noise (H4)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  t <- seq(0, 12, length.out = 3600); s <- 50*diff(t[1:2]); g <- function(c) 100*exp(-(t-c)^2/(2*s^2))
  set.seed(1); y <- g(4) + g(6) + g(8) + rnorm(3600, 0, 0.01)
  #(with any noise, the window used to be 3 points whatever the peak width, and these wide peaks were not found)
  w <- chrom_width(t, y)
  expect_gte(w[["points"]]*w[["passes"]] - w[["passes"]] + 1, 15)
  r <- q(chrom_detect(data.frame(Time = t, Signal = y), rej = c(wd = NA), plotset = "none"))
  expect_true(all(sapply(c(4, 6, 8), function(x) any(abs(r$results$Peak_Extents$rt_finmax - x) < s))))
})

test_that("noisy wide peaks get a wide automatic smoothing window too (H4)", {
  t <- seq(0, 12, length.out = 3600); s <- 25*diff(t[1:2]); g <- function(c) 100*exp(-(t-c)^2/(2*s^2))
  set.seed(1); y <- g(4) + g(6) + g(8) + rnorm(3600)
  #(no maximum on the noisy tops stands out from the noise at the starting smoothing: the estimate used to fall back to the
  #noise wiggles, 3 points and a width of about 29 points)
  w <- chrom_width(t, y)
  expect_gt(w[["width_5_mean"]], 100)
  expect_gte(w[["points"]]*w[["passes"]] - w[["passes"]] + 1, 9)
})

test_that("S/N is 2H/h with the noise of the unsmoothed signal outside the peaks; without a noise estimate the S/N filter is not applied (H5)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  g <- function(t, c, h, s) h * exp(-(t - c)^2 / (2 * s^2))
  #the same chromatogram (noise of sd 1, peak heights 100 and 50) sampled at 1200 and 6000 points: about the same S/N, near the
  #pharmacopoeia value 2 x 100/h with h about 6 (the former S/N grew with the number of points)
  sn <- sapply(c(1200, 6000), function(n) { t <- seq(0, 12, length.out = n); set.seed(1); e <- stats::approx(seq(0, 12, length.out = 1200), rnorm(1200), t)$y
    pe <- q(chrom_detect(data.frame(Time = t, Signal = g(t, 4, 100, 0.04) + g(t, 8, 50, 0.04) + e), rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
    pe$sn_ratio[which.min(abs(pe$rt_finmax - 4))] })
  expect_lt(max(sn)/min(sn), 1.3)
  expect_true(all(sn > 20 & sn < 50))
  #no noise outside the peaks (a rounded, noise-free signal): S/N NA, and a S/N filter keeps all peaks and says so
  t <- seq(0, 12, length.out = 1200); d <- data.frame(Time = t, Signal = round(g(t, 4, 100, 0.1) + g(t, 8, 50, 0.1)))
  a <- q(chrom_detect(d, rej = c(wd = NA), plotset = "none"))$results
  r <- q(chrom_detect(d, rej = c(wd = NA, sn = 10), plotset = "none"))$results
  expect_true(all(is.na(r$Peak_Extents$sn_ratio)))
  expect_equal(r$Peak_Extents$ind_finmax, a$Peak_Extents$ind_finmax)
  expect_match(r$information, "could not be estimated")
})

test_that("S/N does not fall with the sampling rate on a crowded chromatogram with small peaks detection may miss (H5)", {
  skip_if_not(identical(Sys.getenv("LCQC_FULL_TESTS"), "true"), "Heavy test: set LCQC_FULL_TESTS=true")
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  g <- function(t, c, h, s) h * exp(-(t - c)^2 / (2 * s^2))
  #11 peaks about 21 widths at half height apart (heights 300 to 5), the same noise in time (sd 1) at 1500 and 7500 points;
  #the noise is the median over stretches of 5 widths at half height, so a missed small peak in one stretch does not inflate it
  ht <- c(300, 8, 100, 5, 40, 12, 200, 6, 60, 10, 150)
  sn <- sapply(c(1500, 7500), function(n) { t <- seq(0, 30, length.out = n); set.seed(1); e <- stats::approx(seq(0, 30, length.out = 1500), rnorm(1500), t)$y
    d <- data.frame(Time = t, Signal = rowSums(sapply(seq_along(ht), function(i) g(t, 2.5*i, ht[i], 0.05))) + e)
    pe <- q(chrom_detect(d, rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
    pe$sn_ratio[which.min(abs(pe$rt_finmax - 2.5))] })
  expect_lt(max(sn)/min(sn), 1.25)
  expect_true(all(sn > 110 & sn < 190))
})

test_that("round peaks without inflection points are never removed by the width or area filters (RPK)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  d <- lcqc::exlc9
  pe <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
  rnd <- pe$ptype == "R" & is.na(pe$inf_wd)
  expect_gte(sum(rnd), 1)
  for(rj in list(c(wd = 1e6), c(wd = NA, pa = 1e12))) {
    r <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = rj, plotset = "none"))$results
    expect_true(all(pe$ind_finmax[rnd] %in% r$Peak_Extents$ind_finmax))
    if(!is.na(rj["wd"])) expect_true(all(is.na(r$Peak_Extents$inf_wd)))
    expect_match(r$information, "round peaks were not found")
  }
})

test_that("strongly fronting peaks are kept, each as one peak (H1, H2)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  #two overloaded (strongly fronting) peaks: the second derivative minimum lies far from the top, so the second one used to get
  #no type and was dropped
  t <- seq(0, 10, length.out = 4000); dt <- t[2] - t[1]
  emgf <- function(c, s, tau) { z <- c - t; exp(-log(tau) + pnorm(z/s - s/tau, log.p = TRUE) + s^2/(2*tau^2) - z/tau) }
  y <- 0; for(p in list(c(2.5, 6, 5), c(7, 15, 4))) { f <- emgf(p[1], p[2]*dt, p[3]*p[2]*dt); y <- y + 100*f/max(f) }
  set.seed(1); y <- y + rnorm(length(t), sd = 0.1)
  pe <- q(chrom_detect(data.frame(Time = t, Signal = y), vars = c("Time", "Signal"), plotset = "none"))$results$Peak_Extents
  tops <- c(which.max(y*(t < 5)), which.max(y*(t > 5)))
  expect_equal(nrow(pe), 2)
  expect_equal(vapply(tops, function(a) sum(pe$ind_starts <= a & pe$ind_ends >= a), 1), c(1, 1))
  expect_equal(pe$ptype, c("B", "B"))
})

test_that("GC peaks separated by baseline are typed B and a large fronting peak is not cut into shoulders (H3, H2)", {
  skip_unless_full_tests()
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  g <- q(read_shim(system.file("extdata", "exgc_shim1.txt", package = "lcqc"), mode = "fid"))
  d <- g$chromatogram; while(!is.data.frame(d)) d <- d[[1]]
  pt <- g$ptable; while(!is.data.frame(pt)) pt <- pt[[1]]
  pe <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))$results$Peak_Extents
  #before: 303 peaks, 1 of type B, and 22 peaks inside the largest LabSolutions peak (the solvent)
  k <- which.max(pt$Area)
  expect_lt(sum(pe$rt_finmax >= pt$ITime[k] & pe$rt_finmax <= pt$FTime[k]), 15)
  expect_gte(sum(pe$ptype == "B"), 8)
  expect_lt(nrow(pe), 250)
})

test_that("a merged shoulder marker and a peak outside all boundaries keep a start and an end (H1)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  #five peaks, noise 0.5% of the tallest (app settings): the 30% peak at 6 min had three markers, none with a top and both
  #inflection points of its own; merged into one, it got no ApexTrack boundaries and was removed
  t <- seq(0, 20, length.out = 6000)
  emg <- function(rt, s, tau) { f <- exp(pnorm((t - rt)/s - s/tau, log.p = TRUE) + s^2/(2*tau^2) - (t - rt)/tau); f/max(f) }
  y <- 100*exp(-(t - 3)^2/(2*.05^2)) + 30*exp(-(t - 6)^2/(2*.06^2)) + 10*emg(9, .07, .05) + 3*exp(-(t - 12)^2/(2*.08^2)) + emg(15, .1, .1)
  set.seed(2); y <- y + rnorm(6000, sd = 0.005*max(y))
  r <- q(chrom_detect(data.frame(Time = t, Signal = y), vars = c("Time", "Signal"), sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05,
                      det_bunch = TRUE, der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = c(wd = NA, pa = NA, sn = NA, ht = NA),
                      mpts = c(3, 3), crosspts = c(2, 2), fchrom = NA, plot_corr = TRUE, plotset = "none", bline_method = "none",
                      zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005), 0)))$results
  pe <- r$Peak_Extents
  expect_false(grepl("Peaks removed", r$information))
  expect_true(any(pe$rt_starts < 5.9 & pe$rt_ends > 6.1))
  #a peak at the end of the data, without a right inflection point: it gets its own start and end (it used to be removed; with only
  #an end it shared the end of the first peak, which .base_sep then moved over the baseline between them)
  t2 <- seq(0, 10, length.out = 2000); set.seed(1)
  y2 <- 100*exp(-(t2 - 4)^2/(2*.1^2)) + 60*exp(-(t2 - 9.9)^2/(2*.1^2)) + rnorm(2000, sd = 0.2)
  pe <- q(chrom_detect(data.frame(Time = t2, Signal = y2), vars = c("Time", "Signal"), plotset = "none",
                       rej = c(wd = NA, pa = NA, sn = 10, ht = NA)))$results$Peak_Extents
  expect_equal(nrow(pe), 2)
  expect_true(pe$rt_ends[1] < 4.6 && pe$rt_starts[2] > 9.3 && pe$rt_ends[2] > 9.9)
})

test_that("the removal of peaks without a start or end is reported and translated (H1)", {
  app <- system.file("shiny-app", package = "lcqc")
  skip_if(!nzchar(app) || !requireNamespace("jsonlite", quietly = TRUE))
  tr <- function(f) jsonlite::fromJSON(file.path(app, "www", "i18n", f))$translation
  info <- tr("info_lines.json"); msg <- tr("messages_tab4.json")
  key <- "Peaks removed because their start or end could not be found: %s (at retention times %s)."
  ntc <- "Peaks removed because their start or end could not be found: %s. Their retention times are listed in the peak detection information."
  for(k in list(list(info, key), list(msg, ntc))) {
    row <- k[[1]][k[[1]]$en %in% k[[2]], ]
    expect_equal(nrow(row), 1)
    expect_equal(lengths(gregexpr("%s", c(row$ru, row$tr), fixed = TRUE)), rep(lengths(gregexpr("%s", k[[2]], fixed = TRUE)), 2))
  }
  line <- sprintf(key, 2, "1.25, 7.5")
  e <- new.env(); sys.source(file.path(app, "utils", "info_translator.R"), envir = e)
  ru <- list(t = function(s) { i <- match(s, info$en); if (is.na(i)) s else info$ru[i] })
  expect_identical(e$translate_info_line(line, ru), sprintf(info$ru[info$en %in% key], "2", "1.25, 7.5"))
  #the Tab 4 notice takes the number of removed peaks from the information
  code <- readLines(file.path(app, "server_modules", "tab4_peak_detect_server.R"), warn = FALSE, encoding = "UTF-8")
  pat <- sub("^.*regexpr[(]\"(.*)\",\\s*$", "\\1", grep("(?<=Peaks removed", code, fixed = TRUE, value = TRUE))
  expect_identical(regmatches(paste0("A.\n", line), regexpr(pat, paste0("A.\n", line), perl = TRUE)), "2")
  expect_true(any(grepl(ntc, code, fixed = TRUE)))
})

test_that("a peak whose own top lies beyond its boundaries keeps its maximum between them (bundled GC-MS example)", {
  ex <- system.file("extdata", "exgcms_shim3.txt", package = "lcqc")
  skip_if(!nzchar(ex), "example file not found")
  x <- NULL; invisible(utils::capture.output(x <- suppressWarnings(suppressMessages(read_shim(ex, mode = "gcms")))))
  ch <- x$chromatogram[["87.00"]]; skip_if(is.null(ch), "m/z 87 not found")
  num <- which(vapply(ch, is.numeric, logical(1))); df <- as.data.frame(ch)[, num[1:2]]; names(df) <- c("Time", "Signal")
  det <- NULL
  invisible(utils::capture.output(det <- suppressWarnings(chrom_detect(df, vars = c("Time", "Signal"), sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05,
    det_bunch = TRUE, der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
    mpts = c(3, 3), crosspts = c(2, 2), fchrom = NA, zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005), 0),
    plot_corr = TRUE, plotset = "none"))))
  pe <- det$results$Peak_Extents
  #(before: a peak ended before its start, and every later step failed with 'arguments imply differing number of rows')
  expect_true(all(pe$ind_starts <= pe$ind_finmax & pe$ind_finmax <= pe$ind_ends))
  expect_no_error(invisible(utils::capture.output(dtprep(det))))
})

test_that("small peaks on the low part of a falling baseline are found (M1: amplitude limit also relative to the local baseline)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  s <- 0.05; t <- seq(0, 20, by = s/10); set.seed(1)
  g <- function(mu, h) h*exp(-0.5*((t - mu)/s)^2)
  y <- 20 - pmin(pmax((t - 6)/4, 0), 1)*20 + g(2, 2) + g(4, 2) + g(13, 2) + g(17, 2) + g(15, 100) + rnorm(length(t), 0, 0.02)
  r <- q(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none"))$results
  pe <- r$Peak_Extents
  expect_true(all(vapply(c(2, 4, 13, 15, 17), function(a) any(abs(pe$rt_finmax - a) < 0.05), TRUE)))
  expect_match(r$information, "A second amplitude threshold of")
  #after a baseline correction the signal is already relative to its baseline: no second limit
  r2 <- q(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none", bline_method = "chang"))$results
  expect_false(grepl("A second amplitude threshold of", r2$information))
})

test_that("a single clean peak is found: a removed marker on the same peak is not put back (SDMIN rescue)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  set.seed(901)
  t <- seq(0, 10, by = 0.1/60)
  d <- data.frame(Time = t, Signal = 100*exp(-0.5*((t - 4.3)/0.05)^2) + rnorm(length(t), 0, 0.5))
  pe <- q(chrom_detect(d, plotset = "none"))$results$Peak_Extents
  expect_equal(nrow(pe), 1)
  expect_lt(abs(pe$rt_finmax - 4.3), 0.02)
})

test_that("the tallest apex is not rejected by the curvature threshold alone (C: noise that is all peak-flank curvature)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  real <- lcqc::chrom_derlims
  #a far too strict lower second-derivative threshold, as on short, crowded traces
  wrap <- function(...) { r <- real(...); r$SD[1] <- -1e12; r }
  testthat::local_mocked_bindings(chrom_derlims = wrap, .package = "lcqc")
  set.seed(5); t <- seq(0, 10, by = 0.01)
  y <- 100*exp(-0.5*((t - 5)/0.05)^2) + 30*exp(-0.5*((t - 3)/0.05)^2) + rnorm(length(t), 0, 0.2)
  pe <- q(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none"))$results$Peak_Extents
  expect_true(any(abs(pe$rt_finmax - 5) < 0.02))
})

test_that("the width filter is off by default, and 'auto' keeps the narrowest real peak (D)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  t <- seq(0, 12, by = 0.01)
  y <- 0; for(p in list(c(2, 4), c(4.5, 6), c(7, 8), c(9.5, 10))) y <- y + 100*exp(-0.5*((t - p[1])/(p[2]*0.01))^2)
  d <- data.frame(Time = t, Signal = y)
  expect_true(is.na(formals(chrom_detect)$rej[["wd"]]))
  expect_equal(nrow(q(chrom_detect(d, plotset = "none"))$results$Peak_Extents), 4)
  ra <- q(chrom_detect(d, plotset = "none", rej = c(wd = "auto")))$results
  expect_equal(nrow(ra$Peak_Extents), 4)
  expect_match(ra$information, "Half the minimum inflection point width, [0-9]+ points")
})

test_that("a clipped (saturated) peak gives one peak and does not stop the detection (LOST-d)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  t <- seq(0, 10, by = 1/600); set.seed(8)
  y <- 1000*exp(-(t - 4)^2/(2*0.06^2)) + 100*exp(-(t - 2)^2/(2*0.04^2)) + 150*exp(-(t - 6)^2/(2*0.04^2)) + rnorm(length(t), 0, 3)
  y <- pmin(y, 600)
  pe <- q(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none"))$results$Peak_Extents
  expect_equal(sum(pe$ind_starts <= which.max(y) & pe$ind_ends >= which.max(y)), 1)
  expect_equal(sum(abs(pe$rt_finmax - 4) < 0.2), 1)
  expect_true(all(vapply(c(2, 6), function(a) any(abs(pe$rt_finmax - a) < 0.05), TRUE)))
})

test_that("a main peak and its shoulder are both found on a well-sampled noisy run (LOST-a, H4R: smoothing follows the true width)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  t <- seq(0, 10, length.out = 4000); set.seed(1)
  y <- 100*exp(-0.5*((t - 5)/0.06)^2) + 15*exp(-0.5*((t - 5.25)/0.06)^2) + rnorm(length(t), 0, 0.5)
  pe <- q(chrom_detect(data.frame(Time = t, Signal = y), plotset = "none"))$results$Peak_Extents
  expect_true(all(vapply(c(5, 5.25), function(a) any(abs(pe$rt_finmax - a) < 0.03), TRUE)))
})

test_that("big peaks whose markers lack inflection points of their own are kept (SDMIN, bundled GC-FID example)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  g <- q(read_shim(system.file("extdata", "exgc_shim1.txt", package = "lcqc"), mode = "fid"))
  d <- g$chromatogram; while(!is.data.frame(d)) d <- d[[1]]
  d <- d[d[[1]] >= 5 & d[[1]] <= 15, 1:2]; names(d) <- c("Time", "Signal"); rownames(d) <- NULL
  pe <- q(chrom_detect(d, plotset = "none", sens = c(2, 1, 3), apex_pars = c(0, 0.1),
                       zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005), 0)))$results$Peak_Extents
  for(a in c(8.072, 13.277)) expect_equal(sum(d$Time[pe$ind_starts] <= a & d$Time[pe$ind_ends] >= a), 1)
})

test_that("chrom_width() follows the true width of wide noisy peaks (H4R)", {
  t <- seq(0, 10, length.out = 4000); set.seed(100)
  s <- 100*t[2]
  y <- 100*exp(-0.5*((t - 3)/s)^2) + 60*exp(-0.5*((t - 6.5)/s)^2) + rnorm(4000, 0, 1)
  w <- NULL; invisible(utils::capture.output(w <- chrom_width(t, y)))
  #width_5_mean spans about +/- 4.9 standard deviations (see ?chrom_width); the former estimate was 160 points
  expect_gt(w[["width_5_mean"]], 4*100)
  expect_lt(w[["width_5_mean"]], 1.5*9.79*100)
})

test_that("chrom_detect() and the app use the same Liftoff/Touchdown defaults (BL-6)", {
  cfg <- jsonlite::read_json(system.file("shiny-app", "config", "default_settings.json", package = "lcqc"))
  expect_equal(eval(formals(chrom_detect)$apex_pars), c(cfg$pdet$apex_pars$liftoff$value, cfg$pdet$apex_pars$touchdown$value))
})

test_that("heights of all peak types come from the group baseline on the unsmoothed signal; a shoulder whose top lies at its boundary is merged (DEC1, R3, R4, R8)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  sigma <- 2/60
  #fused pair 100/50, 4 sigma apart: both heights reach down to the baseline under the pair (the true signal at the top), not to the valley
  #(from the valley, they were 93% and 51% of it)
  t <- seq(0, 3, by = sigma/10); y0 <- 100*exp(-0.5*((t - 1.2)/sigma)^2) + 50*exp(-0.5*((t - 1.2 - 4*sigma)/sigma)^2)
  set.seed(1); r <- q(chrom_detect(data.frame(Time = t, Signal = y0 + rnorm(length(t), 0, 0.02)), plotset = "none"))$results
  pe <- r$Peak_Extents
  expect_equal(pe$ptype, c("F", "F"))
  expect_equal(pe$pk_ht, y0[pe$ind_finmax], tolerance = 0.01)
  #the values shown are measured from the final groups: the group baseline under each peak, on the unsmoothed signal
  ch <- r$Chromatogram; gb <- getFromNamespace(".grp_base", "lcqc")
  for(g in unique(pe$group)) { k <- pe$group == g; b <- gb(ch$Smooth_tri, min(pe$ind_starts[k]), max(pe$ind_ends[k]))
    expect_equal(pe$pk_ht[k], ch$Signal_none[pe$ind_finmax[k]] - b(pe$ind_finmax[k])) }
  expect_equal(pe$sn_ratio/pe$pk_ht, rep(pe$sn_ratio[1]/pe$pk_ht[1], 2))
  #a narrow peak (1.5 points per sigma, top on a data point): its height is the unsmoothed signal at the top (smoothing gave about 88%)
  t <- seq(0, 2, by = sigma/1.5); y <- 100*exp(-0.5*((t - t[40])/sigma)^2)
  set.seed(2); pe <- q(chrom_detect(data.frame(Time = t, Signal = y + rnorm(length(t), 0, 0.05)), plotset = "none"))$results$Peak_Extents
  expect_equal(pe$pk_ht[which.min(abs(pe$rt_finmax - t[40]))], 100, tolerance = 0.01)
  #a 50% shoulder 2 sigma after the main peak (8 points per sigma) whose highest point lies at its own start: it is no peak of its own,
  #and is merged into the main peak (before, it was listed with a negative height; removing it alone lost 65% of the area)
  t <- seq(0, 3, by = sigma/8); y0 <- 100*exp(-0.5*((t - 1.2)/sigma)^2) + 50*exp(-0.5*((t - 1.2 - 2*sigma)/sigma)^2)
  set.seed(1); r <- q(chrom_detect(data.frame(Time = t, Signal = y0 + rnorm(length(t), 0, 0.02)), plotset = "none"))$results
  expect_equal(nrow(r$Peak_Extents), 1)
  expect_gt(r$Peak_Extents$rt_ends, 1.2 + 6*sigma)
  expect_match(r$information, "were merged into their neighbouring peak or removed")
})

test_that("chrom_detect() S/N from a blank injection: the peak-to-peak range of the blank over sn_win widths at half height around each peak", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  set.seed(2); t <- seq(0, 10, by = 0.01)
  d <- data.frame(Time = t, Signal = 100*exp(-0.5*((t - 3)/0.05)^2) + 60*exp(-0.5*((t - 6)/0.06)^2) + stats::rnorm(length(t), 0, 0.2))
  bl <- data.frame(Time = t, Signal = stats::rnorm(length(t), 0, 0.5))
  own <- q(chrom_detect(d, plotset = "none"))$results$Peak_Extents
  b <- q(chrom_detect(d, plotset = "none", blank = bl))$results
  pb <- b$Peak_Extents
  expect_equal(nrow(pb), 2)
  for (i in 1:2) {
    w <- 5*2*sqrt(2*log(2))*c(0.05, 0.06)[i]          #5 widths at half height of the Gaussian peak
    h <- diff(range(bl$Signal[abs(bl$Time - pb$rt_finmax[i]) <= w/2]))
    expect_equal(2*pb$pk_ht[i]/pb$sn_ratio[i], h, tolerance = 0.02)
  }
  expect_true(all(pb$sn_ratio < own$sn_ratio))            #a noisier blank gives lower S/N
  expect_match(b$information, "range of the blank injection over 5 widths at half height", fixed = TRUE)
  #a longer window of the sample's own noise, and a blank that does not cover the peaks
  expect_false(isTRUE(all.equal(q(chrom_detect(d, plotset = "none", sn_win = 10))$results$Peak_Extents$sn_ratio, own$sn_ratio)))
  expect_true(all(is.na(q(chrom_detect(d, plotset = "none", blank = data.frame(Time = 20:40, Signal = stats::rnorm(21))))$results$Peak_Extents$sn_ratio)))
  expect_error(chrom_detect(d, plotset = "none", sn_win = 0), "sn_win")
  expect_error(chrom_detect(d, plotset = "none", blank = data.frame(Time = 1:3, Signal = 1:3)), "fewer than 10")
})

test_that("Manual mode (npeaks = NA) ignores the Target Peaks settings and has no Target_Peaks element; Target mode adds it", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  d <- lcqc::simlc2
  a <- q(chrom_detect(d, plotset = "none"))$results
  b <- q(chrom_detect(d, plotset = "none", npeaks = NA, npeaks_by = "height", tp_minsn = 1, tp_escalate = FALSE))$results
  expect_identical(names(a), c("Chromatogram", "Derivative_Noise", "Peaks", "Peak_Extents", "Amplitude_Limit", "Derivative_Limits",
                               "Zscore_Limits", "information", "call", "Noise_h", "Marker_w", "Detect_args"))
  expect_identical(a[names(a) != "call"], b[names(b) != "call"])
  expect_false(grepl("Target peaks:", a$information, fixed = TRUE))
  tp <- q(chrom_detect(d, plotset = "none", npeaks = 2, tp_escalate = FALSE))$results
  expect_identical(names(tp), c(names(a), "Target_Peaks"))
  expect_named(tp$Target_Peaks, c("summary", "candidates", "runs"))
  expect_equal(nrow(tp$Peak_Extents), 2)
  expect_no_error(chkdt(list(results = tp, plots = NULL)))
})
