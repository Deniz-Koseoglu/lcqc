# Regression tests for fix round 3, DOWN lane (tabs 5-8 of the app and the functions behind them):
# - peak_hw() leaves its interpolation loop when no point lies above the height fraction (it looped forever);
# - acc_max() keeps every peak's own apex and inflection points (a missing or shared inflection point shifted the
#   other peaks) and uses only the peak's own points for the fit; dtprep() replaces a fitted apex that lies outside
#   its peak by the raw maximum;
# - tab 8 'Theoretical Plates' with the app defaults (dead time = peak 1) no longer stops because the dead-time
#   peak 'elutes before' its own retention time, and a genuinely earlier peak gives a plain message;
# - tabs 5, 7 and 8 drop the results of an earlier peak detection, and tab 7 refills its peak list.
# Only synthetic data and the bundled example datasets are used.

skip_unless_full_tests()

# --- helpers -------------------------------------------------------------------------------------------

# Peak detection with the app's default settings (tab 4)
fix3_detect <- function(df) {
  df <- as.data.frame(df)[, 1:2]; names(df) <- c("Time", "Signal")
  params <- list(chrom = df, vars = c("Time", "Signal"), sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
                 der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
                 mpts = c(3, 3), crosspts = c(2, 2), fchrom = 1, trange = range(df[, 1]), pnms = NA, asprat = 0.71, rej_logic = c("OR", "OR"),
                 zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005)),
                 plot_corr = TRUE, plotset = "none")
  out <- NULL
  invisible(utils::capture.output(out <- suppressWarnings(do.call(chrom_detect, params))))
  out
}
fix3_q <- function(expr) { out <- NULL; invisible(utils::capture.output(out <- suppressWarnings(expr))); out }

# A Gaussian peak
fix3_peak <- function(x, mu, sd, h) h * exp(-0.5 * ((x - mu) / sd)^2)

# --- peak_hw -------------------------------------------------------------------------------------------

test_that("peak_hw gives NA widths (and returns) when no point lies above the height fraction", {
  x <- seq(0, 2, by = 0.02)
  pk <- data.frame(x = x, y = fix3_peak(x, 1, 0.2, 100))
  # an apex far above the peak data (as a misplaced fitted apex was): nothing to interpolate
  res <- lcqc:::peak_hw(pk, accmax = c(15, 1e7), frac = c(0.1, 0.5), resolved = TRUE, slnt = TRUE)
  expect_equal(nrow(res), 2)
  expect_true(all(is.na(res$W)) && all(is.na(res$A)) && all(is.na(res$B)))
  # an ordinary peak: widths as before (Gaussian: W50 = 2.3548 sd)
  ok <- lcqc:::peak_hw(pk, frac = 0.5)
  expect_equal(ok$W, 2 * sqrt(2 * log(2)) * 0.2, tolerance = 0.01)
})

# --- acc_max / dtprep -----------------------------------------------------------------------------------

test_that("acc_max keeps the peaks aligned when an inflection point is missing", {
  x <- seq(0, 10, by = 0.01)
  y <- fix3_peak(x, 3, 0.2, 100) + fix3_peak(x, 7, 0.25, 80)
  at <- function(v) vapply(v, function(t) which.min(abs(x - t)), 1L)
  mx <- at(c(3, 7)); li <- at(c(2.8, 6.75)); ri <- at(c(3.2, 7.25))
  both <- acc_max(xvals = x, yvals = y, maxes = mx, linfs = li, rinfs = ri, ptypes = c("B", "B"))
  second <- acc_max(xvals = x, yvals = y, maxes = mx[2], linfs = li[2], rinfs = ri[2], ptypes = "B")
  miss <- acc_max(xvals = x, yvals = y, maxes = mx, linfs = c(NA, li[2]), rinfs = ri, ptypes = c("B", "B"))
  expect_equal(unname(unlist(miss[2, ])), unname(unlist(second[1, ])))
  expect_equal(unname(unlist(both[2, ])), unname(unlist(second[1, ])))
  # the peak without a left inflection point is not fitted: its raw maximum is kept
  expect_equal(miss$maxfit[1], "no_fit")
  expect_equal(miss$acc_x[1], x[mx[1]])
  # a peak sharing its right inflection point with the next one
  shared <- acc_max(xvals = x, yvals = y, maxes = mx, linfs = li, rinfs = c(ri[2], ri[2]), ptypes = c("B", "B"))
  expect_equal(unname(unlist(shared[2, ])), unname(unlist(second[1, ])))
})

test_that("acc_max fits only the peak's own points (equal values elsewhere in the data are not used)", {
  x <- seq(0, 10, by = 0.01)
  y <- round(fix3_peak(x, 3, 0.2, 100))          # whole-number signal: the top values repeat elsewhere
  y[x > 9] <- max(y)                             # e.g. a flat stretch at the same level late in the run
  mx <- which.max(y[x < 5]); li <- which.min(abs(x - 2.8)); ri <- which.min(abs(x - 3.2))
  res <- acc_max(xvals = x, yvals = y, maxes = mx, linfs = li, rinfs = ri, ptypes = "B")
  expect_true(res$acc_x >= x[li] && res$acc_x <= x[ri])
  expect_true(abs(res$acc_x - 3) < 0.05)
  expect_true(res$acc_y <= 1.05 * max(y[li:ri]))
})

test_that("dtprep keeps every fitted apex within its own peak (bundled whole-number LC example)", {
  det <- fix3_detect(lcqc::exlc8)
  skip_if(is.null(det) || !nrow(det$results$Peak_Extents), "no peaks detected")
  acc <- fix3_q(dtprep(det))$acc_tops
  pe <- det$results$Peak_Extents
  st <- det$results$Chromatogram[pe$ind_starts, 1]; en <- det$results$Chromatogram[pe$ind_ends, 1]
  expect_true(all(acc$rt_max >= st & acc$rt_max <= en, na.rm = TRUE))
  # the theoretical plate calculation returns (the old code could loop forever on such data)
  expect_no_error(fix3_q(chrom_tplate(det, method = c("EP", "S5", "EMG"))))
})

test_that("missing peak markers no longer stop dtprep, chrom_tplate and chrom_asym", {
  det <- fix3_detect(lcqc::simlc1)
  skip_if(is.null(det) || nrow(det$results$Peak_Extents) < 4, "too few peaks")
  run3 <- function(d) {
    expect_no_error(fix3_q(dtprep(d)))
    expect_no_error(fix3_q(chrom_tplate(d, method = c("EP", "S5"), t0 = 1, t0_mode = "peak")))
    expect_no_error(fix3_q(chrom_asym(d, method = c("As", "Tf"), plotset = "none")))
  }
  d <- det; d$results$Peak_Extents$ind_linf[1:2] <- NA        # the first two peaks without a left inflection point
  run3(d)
  d <- det; d$results$Peak_Extents$ind_finmax[3] <- NA        # a peak without an apex index
  run3(d)
  acc <- fix3_q(dtprep(d))$acc_tops
  pe <- d$results$Peak_Extents
  # ... gets the highest point of the peak as its apex
  expect_true(acc$rt_max[3] >= d$results$Chromatogram[pe$ind_starts[3], 1] && acc$rt_max[3] <= d$results$Chromatogram[pe$ind_ends[3], 1])
})

# --- chrom_tplate: dead time given as a peak -----------------------------------------------------------

test_that("chrom_tplate with the dead time as peak 1 does not stop on the dead-time peak itself", {
  for (ds in c("simlc4", "simlc5", "exlc1")) {
    det <- fix3_detect(get(ds, envir = asNamespace("lcqc")))
    skip_if(is.null(det) || nrow(det$results$Peak_Extents) < 2, "too few peaks")
    res <- fix3_q(chrom_tplate(det, method = c("EP", "S5", "EMG"), len = 120, dp = 5, deltap = 10, visc = 3,
                               t0 = 1, t0_mode = "peak", imped_met = "univ"))
    expect_equal(nrow(res$results), nrow(det$results$Peak_Extents), info = ds)
    # a dead time after the first peak: that peak elutes before t0 (unchanged behaviour)
    expect_error(fix3_q(chrom_tplate(det, method = "EP", t0 = det$results$Peak_Extents$rt_finmax[2] + 1e-6, t0_mode = "manual")),
                 "elutes before t0", info = ds)
  }
})

# --- app modules (shiny::testServer) ---------------------------------------------------------------------

fix3_app_dir <- function() {
  d <- system.file("shiny-app", package = "lcqc")
  if (!nzchar(d) || !dir.exists(d)) skip("Shiny app files not found")
  d
}

# The app's utilities and one tab module, evaluated without their source() lines, with stand-ins for the
# notifications and for the browser (update*Input() values are queued and sent back by fix3_echo()).
fix3_module_env <- function(module_file) {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT", "ggplot2")) skip_if_not_installed(p)
  # (quietly: a package built under a newer R version only warns about that)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(ggplot2) }))
  dir <- fix3_app_dir()
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/empty_state.R", "utils/info_translator.R", "utils/peak_indices_badge.R",
              "utils/peak_picker_modal.R", "utils/lcqc_adapter.R", "utils/decon_time.R", module_file)) {
    p <- file.path(dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list()
  # (no 'Long deconvolution' question unless a test asks for it: a slow test computer could estimate over 2 min)
  if (exists("DECON_LONG_SEC", envir = e, inherits = FALSE)) e$DECON_LONG_SEC <- Inf
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$updateTextInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value)
    invisible()
  }
  e
}
fix3_echo <- function(e, session) {
  for (k in 1:10) {
    session$flushReact()
    if (!length(e$queue)) break
    q <- e$queue; e$queue <- list()
    vals <- list(); for (it in q) vals[[it$id]] <- it$value
    do.call(session$setInputs, vals)
  }
}
fix3_sync <- function() {
  shiny::reactiveValues(
    infile = shiny::reactiveValues(completed = TRUE), peak_detection = shiny::reactiveValues(outputs = NULL, completed = FALSE),
    integration = shiny::reactiveValues(outputs = NULL, completed = FALSE), deconvolution = shiny::reactiveValues(completed = FALSE),
    symmetry = shiny::reactiveValues(completed = FALSE), metrics = shiny::reactiveValues(completed = FALSE))
}
fix3_args <- function(sync) {
  list(sync = sync, config = jsonlite::read_json(file.path(fix3_app_dir(), "config", "default_settings.json")),
       i18n = list(t = function(x, ...) x))
}
# The same detection with only its first k peaks (a 'new detection with fewer peaks')
fix3_first_peaks <- function(det, k) {
  det$results$Peak_Extents <- det$results$Peak_Extents[seq_len(k), ]
  det$results$Peaks <- det$results$Peaks[seq_len(k)]
  det
}

test_that("tab 7 refills its peak list from every new detection and drops old symmetry results", {
  e <- fix3_module_env("server_modules/tab7_peak_symmetry_server.R")
  det <- fix3_detect(lcqc::simlc1)
  pe <- det$results$Peak_Extents
  skip_if(sum(pe$ptype == "B") < 2, "too few resolved peaks")
  sync <- fix3_sync()
  fix3_q(shiny::testServer(e$peak_symmetry_server, args = fix3_args(sync), {
    session$setInputs(symmetry_method = c("As", "Tf"), auto_crit_width_symm = TRUE, show_widths = FALSE, symmetry_optmet = "nlp")
    sync$peak_detection$outputs <- det
    fix3_echo(e, session)
    expect_equal(input$symmetry_peaks_manual, paste(pe$peak[pe$ptype == "B"], collapse = ","))
    session$setInputs(apply_symmetry = 1); fix3_echo(e, session)
    expect_true(isTRUE(sync$symmetry$completed))
    expect_false(is.null(sync$symmetry$outputs))
    # a new detection with fewer peaks: the list follows it, the old results are gone
    det2 <- fix3_first_peaks(det, min(which(pe$ptype == "B")))
    sync$peak_detection$outputs <- det2
    fix3_echo(e, session)
    expect_equal(input$symmetry_peaks_manual, paste(det2$results$Peak_Extents$peak[det2$results$Peak_Extents$ptype == "B"], collapse = ","))
    expect_false(isTRUE(sync$symmetry$completed))
    expect_null(sync$symmetry$outputs)
    e$notes <- character(0)
    session$setInputs(apply_symmetry = 2); fix3_echo(e, session)
    expect_false(any(grepl("out of range", e$notes)))
    expect_true(isTRUE(sync$symmetry$completed))
    # no detection (e.g. another file was loaded): empty list, no results
    sync$peak_detection$outputs <- NULL
    fix3_echo(e, session)
    expect_equal(input$symmetry_peaks_manual, "")
    expect_false(isTRUE(sync$symmetry$completed))
    expect_null(sync$symmetry$outputs)
  }))
})

test_that("tab 8 Theoretical Plates with the app defaults calculates, and an early peak gives a plain message", {
  e <- fix3_module_env("server_modules/tab8_performance_metrics_server.R")
  det <- fix3_detect(lcqc::simlc4)
  pe <- det$results$Peak_Extents
  skip_if(nrow(pe) < 3, "too few peaks")
  integ <- fix3_q(chrom_skim(det, method = "pdrop", skim = 10, dyson = 10, crit_w = "auto", plotset = "none"))
  sync <- fix3_sync()
  fix3_q(shiny::testServer(e$performance_metrics_server, args = fix3_args(sync), {
    session$setInputs(tplate_method = c("EP", "S5", "AH", "EMG"), tplate_len = 120, tplate_dp = 5, tplate_show_widths = FALSE,
                      auto_crit_width_tplate = TRUE, tplate_deltap = 10, tplate_visc = 3, tplate_t0_mode = "peak",
                      tplate_t0_peak_index = 1, tplate_t0_manual = 0, tplate_imped_met = "univ", addmets_which_mets = "all")
    sync$peak_detection$outputs <- det
    sync$integration$outputs <- integ
    fix3_echo(e, session)
    session$setInputs(apply_tplate = 1); fix3_echo(e, session)
    expect_false(is.null(sync$metrics$tplate_outputs))
    expect_equal(nrow(sync$metrics$tplate_outputs$results), nrow(pe))
    expect_true(isTRUE(sync$metrics$completed))
    expect_false(any(grepl("^\\[error\\]", e$notes)))
    # a manual dead time after peak 2: a plain message, no results, the session goes on
    e$notes <- character(0)
    session$setInputs(tplate_t0_mode = "manual", tplate_t0_manual = pe$rt_finmax[3])
    session$setInputs(apply_tplate = 2); fix3_echo(e, session)
    expect_true(any(grepl("elutes before the dead time", e$notes)))
    expect_false(any(grepl("elutes before t0!", e$notes, fixed = TRUE)))
    expect_null(sync$metrics$tplate_outputs)
    expect_false(isTRUE(sync$metrics$completed))
    expect_false(session$isClosed())
    # back to the defaults; then a new detection drops the results and refills the peak lists
    session$setInputs(tplate_t0_mode = "peak", apply_tplate = 3); fix3_echo(e, session)
    expect_true(isTRUE(sync$metrics$completed))
    sync$peak_detection$outputs <- fix3_first_peaks(det, 3)
    fix3_echo(e, session)
    expect_null(sync$metrics$tplate_outputs)
    expect_false(isTRUE(sync$metrics$completed))
    expect_equal(input$retf_peaks_manual, "1,2,3")
    expect_equal(input$res_peaks1_manual, "1,2")
    expect_equal(input$res_peaks2_manual, "2,3")
  }))
})

test_that("tab 5 drops the integration of an earlier detection", {
  e <- fix3_module_env("server_modules/tab5_integration_server.R")
  det <- fix3_detect(lcqc::simlc1)
  sync <- fix3_sync()
  fix3_q(shiny::testServer(e$integration_server, args = fix3_args(sync), {
    session$setInputs(integration_method = "pdrop", auto_crit_width_int = TRUE, integration_skim = 10, integration_dyson = 10)
    sync$peak_detection$outputs <- det
    fix3_echo(e, session)
    session$setInputs(apply_integration = 1); fix3_echo(e, session)
    expect_true(isTRUE(sync$integration$completed))
    expect_equal(nrow(sync$integration$outputs$integ_res), nrow(det$results$Peak_Extents))
    sync$peak_detection$outputs <- NULL
    fix3_echo(e, session)
    expect_null(sync$integration$outputs)
    expect_false(isTRUE(sync$integration$completed))
    # Apply without a detection: a message, no error
    e$notes <- character(0)
    session$setInputs(apply_integration = 2); fix3_echo(e, session)
    expect_true(any(grepl("No peak detection data available", e$notes)))
    expect_false(isTRUE(sync$integration$completed))
  }))
})
# Regression tests for fix round 4, DOWN lane (tabs 5-8 of the app and the functions behind them):
# - acc_max() keeps the detected apex when the fitted apex overshoots or leaves the data;
# - chrom_icf() deconvolves a group of exactly 5 peaks (it stopped with 'first argument must be a vector');
# - chrom_tplate() gives NA, not Inf, for AH plates of a peak without a usable area;
# - dtprep() reuses its result for an identical call (same numbers);
# - tabs 5-8: a change of the excluded peaks clears the results made for other peaks and rebuilds the peak lists;
#   excluding a peak inside a fused group no longer breaks integration; tab 8 checks the integration by peak ID,
#   clears a metric whose Calculate failed, shows the dead time that is used, and explains too few peaks plainly.
# Only synthetic data and the bundled example datasets are used.

# --- helpers -------------------------------------------------------------------------------------------

# Peak detection with the app's default settings (tab 4)
fix4d_detect <- function(df) {
  df <- as.data.frame(df)[, 1:2]; names(df) <- c("Time", "Signal")
  params <- list(chrom = df, vars = c("Time", "Signal"), sens = c(2, 1, 3), amp_thres = "zscore", ampfrac = 0.05, det_bunch = TRUE,
                 der_thres = c("ncore", "iqr"), apex_pars = c(0, 0.1), rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
                 mpts = c(3, 3), crosspts = c(2, 2), fchrom = 1, trange = range(df[, 1]), pnms = NA, asprat = 0.71, rej_logic = c("OR", "OR"),
                 zscore_pars = list(seq(0.008, 0.012, length.out = 3), seq(2.4, 3.6, length.out = 3), c(0.02, 0.005)),
                 plot_corr = TRUE, plotset = "none")
  out <- NULL
  invisible(utils::capture.output(out <- suppressWarnings(do.call(chrom_detect, params))))
  out
}
fix4d_q <- function(expr) { out <- NULL; invisible(utils::capture.output(out <- suppressWarnings(expr))); out }
fix4d_peak <- function(x, mu, sd, h) h * exp(-0.5 * ((x - mu) / sd)^2)
# The detection with the peaks 'excl' removed, as tabs 5, 6 and 8 hand it to the calculations
fix4d_filter <- function(det, excl) {
  pe <- det$results$Peak_Extents
  kept <- !pe$peak %in% excl
  ids <- pe$peak[kept]
  det$results$Peak_Extents <- pe[kept, ]
  det$results$Peaks <- stats::setNames(det$results$Peaks[paste0("peak_", ids)], paste0("peak_", seq_along(ids)))
  det$results$Peak_Extents$peak <- seq_along(ids)
  det$results$Peak_Extents$group <- cumsum(c(TRUE, diff(pe$group[kept]) != 0 | diff(ids) != 1))
  list(det = det, ids = ids)
}
# An interior peak of a fused group of 3 or more peaks (NA if there is none)
fix4d_interior <- function(det) {
  pe <- det$results$Peak_Extents
  for (g in unique(pe$group)) { p <- pe$peak[pe$group == g]; if (length(p) >= 3) return(p[2]) }
  NA
}

# --- acc_max: plausibility of the fitted apex --------------------------------------------------------------

test_that("acc_max fits a clean peak, but keeps the detected apex for a scattered (noisy) top", {
  x <- seq(0, 10, by = 0.01)
  y <- fix4d_peak(x, 5.003, 0.2, 100)
  mx <- which.max(y); li <- which.min(abs(x - 4.8)); ri <- which.min(abs(x - 5.2))
  ok <- acc_max(xvals = x, yvals = y, maxes = mx, linfs = li, rinfs = ri, ptypes = "B")
  expect_equal(ok$maxfit, "5_point")
  expect_true(abs(ok$acc_x - 5.003) < 0.01 && ok$acc_y <= 1.05 * max(y))
  # a noisy top: the 5 highest points are scattered over the peak (not adjacent). Whatever is returned stays at the
  # data: the detected apex, or a fit at most 5 percent above and one sampling interval away from the highest point
  yn <- y; yn[c(mx - 6, mx + 9)] <- yn[mx] + c(0.5, 1)
  no <- acc_max(xvals = x, yvals = yn, maxes = mx, linfs = li, rinfs = ri, ptypes = "B")
  hp <- li - 1 + which.max(yn[li:ri])
  if (no$maxfit == "no_fit") expect_equal(c(no$acc_x, no$acc_y), c(x[mx], yn[mx])) else {
    expect_lte(no$acc_y, 1.05 * yn[hp])
    expect_lte(abs(no$acc_x - x[hp]), 0.01 * 1.0001)
  }
  # a spline that overshoots the data is rejected: three high points with a deep dip between them
  yo <- y; yo[mx + c(-2, 2)] <- yo[mx] * 3; yo[mx + c(-1, 1)] <- yo[mx] * 0.2
  ov <- acc_max(xvals = x, yvals = yo, maxes = mx, linfs = li, rinfs = ri, ptypes = "B")
  expect_lte(ov$acc_y, 1.05 * max(yo[li:ri]))
})

test_that("dtprep never gives a fitted apex above or away from the data (bundled GC-MS and LC examples)", {
  ex <- system.file("extdata", "exgcms_shim1.txt", package = "lcqc")
  skip_if(!nzchar(ex), "example file not found")
  x <- fix4d_q(read_shim(ex, mode = "gcms"))
  skip_if(is.null(x$chromatogram[["93.00"]]), "m/z 93 not found")
  ch <- x$chromatogram[["93.00"]]; num <- which(vapply(ch, is.numeric, logical(1)))
  for (det in list(fix4d_detect(ch[, num[1:2]]), fix4d_detect(lcqc::exlc8))) {
    skip_if(is.null(det) || !nrow(det$results$Peak_Extents), "no peaks detected")
    dp <- fix4d_q(dtprep(det)); at <- dp$acc_tops; bl <- dp$grp_blines; pe <- det$results$Peak_Extents
    for (k in which(at$max_type != "no_fit")) {
      i <- match(pe$ind_linf[k]:pe$ind_rinf[k], bl$ind)
      hp <- i[which.max(bl$y[i])]
      #(a narrow peak's 3-point Gaussian fit may lie up to 10% above its highest point: a Gaussian sampled at 1.25 points per
      #sigma with its top midway between two points is 8% higher than both)
      expect_lte(at$sig_max[k], (if(at$max_type[k] == "3_point_gauss") 1.10 else 1.05) * bl$y[hp] + 1e-9)
      expect_lte(abs(at$rt_max[k] - bl$x[hp]), 1.0001 * stats::median(diff(bl$x[i])))
    }
  }
})

test_that("dtprep returns the identical result for an identical call (reused, not recomputed)", {
  det <- fix4d_detect(lcqc::simlc1)
  skip_if(is.null(det) || !nrow(det$results$Peak_Extents), "no peaks detected")
  a <- fix4d_q(dtprep(det))
  b <- fix4d_q(dtprep(det))
  expect_identical(a, b)
  # the same as a fresh calculation (stored results removed)
  ce <- get(".dtprep_cache", envir = asNamespace("lcqc")); ce$entries <- NULL
  expect_identical(fix4d_q(dtprep(det)), a)
  # other data is another calculation
  det2 <- det; det2$results$Chromatogram[, 3] <- 2 * det2$results$Chromatogram[, 3]
  expect_false(identical(fix4d_q(dtprep(det2))$grp_blines, a$grp_blines))
  expect_identical(fix4d_q(dtprep(det)), a)
})

# --- chrom_icf: a group of exactly 5 peaks ------------------------------------------------------------------

test_that("chrom_icf deconvolves a group of exactly 5 peaks with every model", {
  det <- NULL
  for (ds in c("exlc1", "exlc3")) {
    d <- fix4d_detect(get(ds, envir = asNamespace("lcqc")))
    if (!is.null(d) && any(table(d$results$Peak_Extents$group) == 5)) { det <- d; break }
  }
  if (is.null(det)) {
    #(the bundled examples no longer give a group of exactly 5 peaks: a synthetic one, 5 fused peaks 3.3 sigma apart)
    set.seed(11); t <- seq(0, 6, by = 1/600)
    y <- 2 + rowSums(sapply(1:5, function(i) fix4d_peak(t, 2.8 + (i - 1) * 0.1, 0.03, c(500, 800, 600, 900, 400)[i]))) + rnorm(length(t))
    det <- fix4d_detect(data.frame(Time = t, Signal = y))
    if (!is.null(det) && !any(table(det$results$Peak_Extents$group) == 5)) det <- NULL
  }
  skip_if(is.null(det), "no group of 5 peaks detected")
  g5 <- as.numeric(names(which(table(det$results$Peak_Extents$group) == 5)))
  nmod <- 0
  for (m in list("gs", "egh", c("emg", "etg"))) {
    res <- fix4d_q(chrom_icf(det, method = m, optmet = "Nelder-Mead", reprs = c(emg = "emg2"), plotset = "none"))
    ir <- res$integ_res
    expect_equal(nrow(ir), nrow(det$results$Peak_Extents))
    # (a model without a plausible fit leaves the group to Perpendicular Drop: on exlc1 the GS fit gave 3 of the
    # 5 peaks an area below 1e-9 with their curve maxima in another peak)
    mod <- all(ir$model_type[ir$group %in% g5] %in% m)
    nmod <- nmod + mod
    expect_true(mod || (all(ir$model_type[ir$group %in% g5] == "none") && all(g5 %in% res$not_fitted$group)), info = paste(m, collapse = "+"))
    expect_true(all(is.finite(ir$pa[ir$group %in% g5])), info = paste(m, collapse = "+"))
  }
  expect_gte(nmod, 2)
  expect_error(chrom_icf(det, method = "emg", reprs = c(emg = "exact"), plotset = "none"), "emg1")
})

test_that("chrom_icf names the groups of more than 5 peaks that it cannot deconvolve", {
  det <- fix4d_q(chrom_detect(lcqc::exlc4, plotset = "none"))
  big <- as.numeric(names(which(table(det$results$Peak_Extents$group) > 5)))
  skip_if(length(big) == 0, "no group of more than 5 peaks detected")
  res <- fix4d_q(chrom_icf(det, method = "gs", optmet = "Nelder-Mead", plotset = "none"))
  expect_equal(sort(unique(res$not_modelled$group)), big)
  expect_true(all(res$integ_res$model_type[res$integ_res$peak %in% res$not_modelled$peak] == "none"))
  expect_match(res$information, paste0(length(big), " group(s) of more than 5 fused peaks could not be deconvolved"), fixed = TRUE)
})

test_that("exponential skim no longer stops the integration when a pair cannot be fitted (bundled LC example)", {
  det <- fix4d_q(chrom_detect(lcqc::exlc6, plotset = "none"))
  pd <- fix4d_q(chrom_skim(det, method = "pdrop", plotset = "none"))
  r <- fix4d_q(chrom_skim(det, method = "exskim", plotset = "none"))
  expect_true(any(r$integ_res$integ_rb %in% "ET"))
  expect_equal(tapply(r$integ_res$pa, r$integ_res$group, sum), tapply(pd$integ_res$pa, pd$integ_res$group, sum), tolerance = 1e-6)
  # tail Gaussian skims add up as well (before, one group came out 3.7% too large)
  g <- fix4d_q(chrom_skim(det, method = "gskim", plotset = "none"))
  expect_true(any(g$integ_res$integ_rb %in% "GT"))
  expect_equal(tapply(g$integ_res$pa, g$integ_res$group, sum), tapply(pd$integ_res$pa, pd$integ_res$group, sum), tolerance = 1e-6)
  # a round parent peak has no apex for the Gaussian model: that pair falls back to a drop line
  #(the first pair with a tail Gaussian skim; its parent is made round)
  j <- which(g$integ_res$integ_rb %in% "GT")[1]
  d2 <- det; d2$results$Peak_Extents$ptype[j:(j + 1)] <- c("R", "F")
  r <- fix4d_q(chrom_skim(d2, method = "gskim", plotset = "none"))
  expect_equal(r$integ_res$integ_rb[j], "PD")
  expect_match(r$information, "Gaussian Skim (GS) could not be fitted for 1 peak pair(s)", fixed = TRUE)
})

# --- chrom_tplate: AH plates without a usable area ------------------------------------------------------------

test_that("chrom_tplate gives NA (not Inf) for AH plates of a peak whose area is 0, negative or missing", {
  det <- fix4d_detect(lcqc::simlc1)
  skip_if(is.null(det) || nrow(det$results$Peak_Extents) < 4, "too few peaks")
  pa <- fix4d_q(chrom_skim(det, method = "pdrop", crit_w = "auto", plotset = "none"))$integ_res$pa
  ok <- fix4d_q(chrom_tplate(det, method = c("EP", "AH"), pa = pa, len = 150, dp = 5))$results
  pa2 <- pa; pa2[1:3] <- c(0, -1, NA)
  res <- fix4d_q(chrom_tplate(det, method = c("EP", "AH"), pa = pa2, len = 150, dp = 5))$results
  expect_true(all(is.na(res$N_AH[1:3])) && all(is.na(res$HETP_AH[1:3])) && all(is.na(res$h_AH[1:3])))
  expect_false(any(is.infinite(unlist(res[, c("N_AH", "HETP_AH", "h_AH")]))))
  expect_equal(res$N_AH[-(1:3)], ok$N_AH[-(1:3)])
  expect_equal(res$N_EP, ok$N_EP)
})

# --- app modules (shiny::testServer) ---------------------------------------------------------------------

fix4d_app_dir <- function() {
  d <- system.file("shiny-app", package = "lcqc")
  if (!nzchar(d) || !dir.exists(d)) skip("Shiny app files not found")
  d
}
# The app's utilities and one tab module, evaluated without their source() lines, with stand-ins for the
# notifications and for the browser (update*Input() values are queued and sent back by fix4d_echo()).
fix4d_module_env <- function(module_file) {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT", "ggplot2")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(ggplot2) }))
  dir <- fix4d_app_dir()
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/empty_state.R", "utils/info_translator.R", "utils/peak_indices_badge.R",
              "utils/peak_picker_modal.R", "utils/lcqc_adapter.R", "utils/decon_time.R", module_file)) {
    p <- file.path(dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list()
  # (no 'Long deconvolution' question unless a test asks for it: a slow test computer could estimate over 2 min)
  if (exists("DECON_LONG_SEC", envir = e, inherits = FALSE)) e$DECON_LONG_SEC <- Inf
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$updateTextInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value)
    invisible()
  }
  e
}
fix4d_echo <- function(e, session) {
  for (k in 1:10) {
    session$flushReact()
    if (!length(e$queue)) break
    q <- e$queue; e$queue <- list()
    vals <- list(); for (it in q) vals[[it$id]] <- it$value
    do.call(session$setInputs, vals)
  }
}
fix4d_sync <- function() {
  shiny::reactiveValues(
    infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = NULL, completed = FALSE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = NULL, completed = FALSE), deconvolution = shiny::reactiveValues(completed = FALSE),
    symmetry = shiny::reactiveValues(completed = FALSE), metrics = shiny::reactiveValues(completed = FALSE))
}
fix4d_args <- function(sync) {
  list(sync = sync, config = jsonlite::read_json(file.path(fix4d_app_dir(), "config", "default_settings.json")),
       i18n = list(t = function(x, ...) x))
}
# Integration as tab 5 makes it (peak IDs mapped back to the detection's IDs)
fix4d_integ <- function(det, excl = integer(0)) {
  f <- if (length(excl)) fix4d_filter(det, excl) else list(det = det, ids = NULL)
  r <- fix4d_q(chrom_skim(f$det, method = "pdrop", skim = 10, dyson = 10, crit_w = "auto", plotset = "none"))
  if (!is.null(f$ids)) r$integ_res$peak <- f$ids[r$integ_res$peak]
  r
}
fix4d_tplate_inputs <- function(session) {
  session$setInputs(tplate_method = c("EP", "S5", "AH", "EMG"), tplate_len = 120, tplate_dp = 5, tplate_show_widths = FALSE,
                    auto_crit_width_tplate = TRUE, tplate_deltap = 10, tplate_visc = 3, tplate_t0_mode = "peak",
                    tplate_t0_peak_index = 1, tplate_t0_manual = 0, tplate_imped_met = "univ", addmets_which_mets = "all",
                    res_method = "all", res_t0_mode = "peak", res_ks_peak_index = 1, auto_crit_width_res = TRUE,
                    retf_t0_mode = "peak", retf_t0_peak_index = 1, auto_crit_width_retf = TRUE,
                    sepf_t0_mode = "peak", sepf_ks_peak_index = 1, auto_crit_width_sepf = TRUE)
}

test_that("tab 5 integrates when a peak inside a fused group is excluded, and a new exclusion set clears it", {
  e <- fix4d_module_env("server_modules/tab5_integration_server.R")
  det <- fix4d_detect(lcqc::exlc1)
  inner <- fix4d_interior(det)
  skip_if(is.na(inner), "no fused group of 3 or more peaks")
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$integration_server, args = fix4d_args(sync), {
    session$setInputs(integration_method = "pdrop", auto_crit_width_int = TRUE, integration_skim = 10, integration_dyson = 10)
    sync$peak_detection$outputs <- det
    sync$peak_detection$excluded_peaks <- inner
    fix4d_echo(e, session)
    session$setInputs(apply_integration = 1); fix4d_echo(e, session)
    expect_false(any(grepl("same group", e$notes)))
    expect_true(isTRUE(sync$integration$completed))
    expect_equal(sync$integration$outputs$integ_res$peak, setdiff(det$results$Peak_Extents$peak, inner))
    # the same set again (given twice) keeps it; another set clears it
    sync$peak_detection$excluded_peaks <- c(inner, inner); fix4d_echo(e, session)
    expect_true(isTRUE(sync$integration$completed))
    sync$peak_detection$excluded_peaks <- integer(0); fix4d_echo(e, session)
    expect_null(sync$integration$outputs)
    expect_false(isTRUE(sync$integration$completed))
  }))
})

test_that("tab 7 clears its results and brings re-included peaks back into its list when the exclusions change", {
  e <- fix4d_module_env("server_modules/tab7_peak_symmetry_server.R")
  det <- fix4d_detect(lcqc::simlc1)
  pe <- det$results$Peak_Extents
  res_ids <- pe$peak[pe$ptype == "B"]
  skip_if(length(res_ids) < 3, "too few resolved peaks")
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$peak_symmetry_server, args = fix4d_args(sync), {
    session$setInputs(symmetry_method = c("As", "Tf"), auto_crit_width_symm = TRUE, show_widths = FALSE, symmetry_optmet = "nlp")
    sync$peak_detection$outputs <- det; fix4d_echo(e, session)
    sync$peak_detection$excluded_peaks <- res_ids[1:2]; fix4d_echo(e, session)
    expect_equal(input$symmetry_peaks_manual, paste(res_ids[-(1:2)], collapse = ","))
    session$setInputs(apply_symmetry = 1); fix4d_echo(e, session)
    expect_true(isTRUE(sync$symmetry$completed))
    # one peak included again: it is back in the list; the earlier results are gone
    sync$peak_detection$excluded_peaks <- res_ids[2]; fix4d_echo(e, session)
    expect_equal(input$symmetry_peaks_manual, paste(res_ids[-2], collapse = ","))
    expect_false(isTRUE(sync$symmetry$completed))
    expect_null(sync$symmetry$outputs)
  }))
})

test_that("tab 8: exclusions, AH peak-ID check, cleared results after a failed Calculate, dead-time badge", {
  e <- fix4d_module_env("server_modules/tab8_performance_metrics_server.R")
  det <- fix4d_detect(lcqc::exlc1)
  pe <- det$results$Peak_Extents
  skip_if(nrow(pe) < 8, "too few peaks")
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$performance_metrics_server, args = fix4d_args(sync), {
    fix4d_tplate_inputs(session)
    sync$peak_detection$outputs <- det
    sync$integration$outputs <- fix4d_integ(det)
    fix4d_echo(e, session)
    # the badge shows the dead time the plates use (fitted apex of peak 1)
    fit1 <- fix4d_q(dtprep(det))$acc_tops$rt_max[1]
    expect_match(paste(as.character(output$tplate_t0_peak_display$html), collapse = ""), sprintf("%.3f", fit1), fixed = TRUE)
    session$setInputs(apply_tplate = 1, apply_resolution = 1, apply_retention_factor = 1, apply_separation_factor = 1); fix4d_echo(e, session)
    expect_equal(nrow(sync$metrics$tplate_outputs$results), nrow(pe))
    expect_match(sync$metrics$tplate_outputs$information, sprintf("(%s min)", round(fit1, 3)), fixed = TRUE)
    expect_false(is.null(sync$metrics$res_outputs)); expect_false(is.null(sync$metrics$retf_outputs)); expect_false(is.null(sync$metrics$sepf_outputs))
    # a failed Calculate (dead-time peak outside the data) clears that metric and hides its panel
    e$notes <- character(0)
    session$setInputs(res_ks_peak_index = 999, retf_t0_peak_index = 999, sepf_ks_peak_index = 999)
    session$setInputs(apply_resolution = 2, apply_retention_factor = 2, apply_separation_factor = 2); fix4d_echo(e, session)
    expect_null(sync$metrics$res_outputs); expect_null(sync$metrics$retf_outputs); expect_null(sync$metrics$sepf_outputs)
    expect_false(isTRUE(rv$res_calculated)); expect_false(isTRUE(rv$retf_calculated)); expect_false(isTRUE(rv$sepf_calculated))
    expect_false(session$isClosed())
    session$setInputs(res_ks_peak_index = 1, retf_t0_peak_index = 1, sepf_ks_peak_index = 1)
    # exclusions change: plates cleared, lists rebuilt from the current peaks
    excl1 <- 3; excl2 <- 5
    sync$peak_detection$excluded_peaks <- excl1; fix4d_echo(e, session)
    expect_null(sync$metrics$tplate_outputs)
    expect_false(isTRUE(sync$metrics$completed))
    expect_equal(input$retf_peaks_manual, paste(setdiff(pe$peak, excl1), collapse = ","))
    # integration made with peak 3 excluded; then peak 5 excluded instead (same number of peaks): AH must not use it
    sync$integration$outputs <- fix4d_integ(det, excl1)
    sync$peak_detection$excluded_peaks <- excl2; fix4d_echo(e, session)
    expect_equal(input$retf_peaks_manual, paste(setdiff(pe$peak, excl2), collapse = ","))   # peak 3 is back
    e$notes <- character(0)
    session$setInputs(apply_tplate = 2); fix4d_echo(e, session)
    expect_true(any(grepl("no longer match the peaks", e$notes)))
    expect_null(sync$metrics$tplate_outputs)
    # with the matching integration the plates are calculated for the kept peaks
    sync$integration$outputs <- fix4d_integ(det, excl2)
    session$setInputs(apply_tplate = 3); fix4d_echo(e, session)
    expect_equal(sync$metrics$tplate_outputs$results$peak, setdiff(pe$peak, excl2))
    # 'cannot calculate' (column length missing) also clears the shown plates
    e$notes <- character(0)
    session$setInputs(tplate_len = NA); session$setInputs(apply_tplate = 4); fix4d_echo(e, session)
    expect_true(any(grepl("Column length is required", e$notes)))
    expect_null(sync$metrics$tplate_outputs)
  }))
})

test_that("tab 8 explains plainly when resolution, separation or retention factors have too few peaks", {
  e <- fix4d_module_env("server_modules/tab8_performance_metrics_server.R")
  det <- fix4d_detect(lcqc::simlc1)
  skip_if(is.null(det) || nrow(det$results$Peak_Extents) < 4, "too few peaks")
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$performance_metrics_server, args = fix4d_args(sync), {
    fix4d_tplate_inputs(session)
    sync$peak_detection$outputs <- det; fix4d_echo(e, session)
    # three peaks (dead-time peak 1 and two more): the one pair after the dead-time peak is calculated
    session$setInputs(res_peaks1_manual = "1,2", res_peaks2_manual = "2,3", sepf_peaks1_manual = "1,2", sepf_peaks2_manual = "2,3")
    e$notes <- character(0)
    session$setInputs(apply_resolution = 1, apply_separation_factor = 1); fix4d_echo(e, session)
    expect_equal(sync$metrics$res_outputs$results[, c("id1", "id2")], data.frame(id1 = 2, id2 = 3), ignore_attr = TRUE)
    expect_equal(sync$metrics$sepf_outputs$results[, c("id1", "id2")], data.frame(id1 = 2, id2 = 3), ignore_attr = TRUE)
    # only the dead-time peak and one more: too few, a plain message
    session$setInputs(res_peaks1_manual = "1", res_peaks2_manual = "2", sepf_peaks1_manual = "1", sepf_peaks2_manual = "2")
    e$notes <- character(0)
    session$setInputs(apply_resolution = 2, apply_separation_factor = 2); fix4d_echo(e, session)
    expect_true(any(grepl("Resolution needs at least two peaks that elute after the dead time", e$notes)))
    expect_true(any(grepl("Separation factors need at least two peaks that elute after the dead time", e$notes)))
    expect_false(any(grepl("More than 2 total peaks|At least two peaks must be provided", e$notes)))
    expect_null(sync$metrics$res_outputs); expect_null(sync$metrics$sepf_outputs)
    # a single detected peak: retention factors with a dead-time peak are not possible
    one <- det; one$results$Peak_Extents <- one$results$Peak_Extents[1, ]; one$results$Peaks <- one$results$Peaks[1]
    sync$peak_detection$outputs <- one; fix4d_echo(e, session)
    e$notes <- character(0)
    session$setInputs(retf_peaks_manual = "1", apply_retention_factor = 1); fix4d_echo(e, session)
    expect_true(any(grepl("Retention factors need at least two peaks", e$notes)))
    expect_false(any(grepl("must be provided explicitly", e$notes)))
    expect_false(session$isClosed())
  }))
})

test_that("tab 6 deconvolves with a peak inside a fused group excluded (the others keep their areas), and a new exclusion set clears it", {
  e <- fix4d_module_env("server_modules/tab6_deconvolution_server.R")
  det <- fix4d_detect(lcqc::exlc1)
  inner <- fix4d_interior(det)
  skip_if(is.na(inner), "no fused group of 3 or more peaks")
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$deconvolution_server, args = fix4d_args(sync), {
    session$setInputs(deconvolution_method = "gs", deconvolution_optmet = "Nelder-Mead", auto_crit_width_decon = TRUE,
                      deconvolution_modres = FALSE, deconvolution_reprs_emg = "emg1")
    sync$peak_detection$outputs <- det
    #The deconvolution runs in a background R process: advance the app's clock until it has finished
    run <- function(n) {
      session$setInputs(apply_deconvolution = n); fix4d_echo(e, session)
      for(k in 1:600) { if(isTRUE(sync$deconvolution$completed) || !is.null(sync$deconvolution$outputs)) break; Sys.sleep(0.2); session$elapse(600) }
      fix4d_echo(e, session)
      sync$deconvolution$outputs
    }
    full <- run(1)$integ_res
    sync$peak_detection$excluded_peaks <- inner
    fix4d_echo(e, session)
    out <- run(2)
    expect_false(any(grepl("^\\[error\\]", e$notes)))
    expect_true(isTRUE(sync$deconvolution$completed))
    expect_equal(sort(out$integ_res$peak), setdiff(det$results$Peak_Extents$peak, inner))
    # (all peaks are modelled: a kept neighbour does not take over the excluded peak's signal)
    expect_equal(out$integ_res$pa, full$pa[full$peak != inner])
    expect_match(out$information, paste0("Peaks excluded manually (included in the counts above, left out of the results): ", inner, "."), fixed = TRUE)
    lab <- Filter(function(l) inherits(l$geom, "GeomText"), out$modplot$Modeled_Peaks$layers)[[1]]$aes_params$label
    expect_false(inner %in% lab)
    expect_equal(sort(lab), sort(out$integ_res$peak))
    # (the app keeps main_data without the per-peak model columns: the plots are already drawn)
    expect_false(any(grepl("^peak_", colnames(out$main_data))))
    expect_true(all(c("x", "corr_y", "modsum_y", "group") %in% colnames(out$main_data)))
    sync$peak_detection$excluded_peaks <- integer(0); fix4d_echo(e, session)
    expect_null(sync$deconvolution$outputs)
    expect_false(isTRUE(sync$deconvolution$completed))
  }))
})

test_that("tab 6 runs the deconvolution in the background, and Cancel stops it without results", {
  e <- fix4d_module_env("server_modules/tab6_deconvolution_server.R")
  det <- fix4d_detect(lcqc::exlc1)
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$deconvolution_server, args = fix4d_args(sync), {
    session$setInputs(deconvolution_method = "all", deconvolution_optmet = "all", auto_crit_width_decon = TRUE,
                      deconvolution_modres = FALSE, deconvolution_reprs_emg = "emg1")
    sync$peak_detection$outputs <- det
    fix4d_echo(e, session)
    session$setInputs(apply_deconvolution = 1); fix4d_echo(e, session)
    #the app is not blocked: the job is running and the tab has no results yet
    expect_false(isTRUE(sync$deconvolution$completed))
    #(fewer than 100 model fits: no notice that the job takes several minutes)
    expect_lt(decon_job()$total, 100)
    expect_null(decon_job()$notice)
    Sys.sleep(1); session$elapse(600)
    session$setInputs(cancel_deconvolution = 1); fix4d_echo(e, session)
    for(k in 1:10) { Sys.sleep(0.2); session$elapse(600) }
    expect_null(sync$deconvolution$outputs)
    expect_false(isTRUE(sync$deconvolution$completed))
    expect_false(any(grepl("^\\[error\\]", e$notes)))
    expect_false(session$isClosed())
  }))
})

test_that("tab 6 estimates the run time, asks before a long deconvolution, and models only the groups of the chosen peaks", {
  e <- fix4d_module_env("server_modules/tab6_deconvolution_server.R")
  #(8 pairs of fused peaks: 8 groups)
  x <- seq(0, 17, by = 0.005); y <- rep(0, length(x))
  for (m in seq(1.5, 15.5, by = 2)) y <- y + 100 * exp(-((x - m)/0.04)^2/2) + 60 * exp(-((x - m - 0.12)/0.04)^2/2)
  set.seed(1); det <- fix4d_detect(data.frame(Time = x, Signal = y + stats::rnorm(length(x), 0, 0.05)))
  pe <- det$results$Peak_Extents
  elig <- e$decon_eligible_peaks(pe, FALSE)
  grps <- sort(unique(pe$group[pe$peak %in% elig]))
  expect_gte(length(grps), 7)
  #(the plan: one fit per group, model and optimizer, in the order chrom_icf() fits them; manually excluded peaks never)
  plan <- e$decon_fit_plan(pe, elig, "all", "all", FALSE)
  expect_equal(nrow(plan), 16 * length(grps))
  expect_equal(unique(plan$model), c("gs", "egh", "emg", "etg"))
  expect_true(all(plan$sec > 0))
  expect_equal(nrow(e$decon_fit_plan(pe, elig, "gs", c("BFGS", "SANN"), FALSE)), 2 * length(grps))
  expect_false(elig[1] %in% e$decon_eligible_peaks(pe, FALSE, excl = elig[1]))
  expect_equal(e$decon_minutes(59), 0L); expect_equal(e$decon_minutes(150), 3L)
  sync <- fix4d_sync()
  fix4d_q(shiny::testServer(e$deconvolution_server, args = fix4d_args(sync), {
    session$setInputs(deconvolution_method = "gs", deconvolution_optmet = "all", auto_crit_width_decon = TRUE,
                      deconvolution_modres = FALSE, deconvolution_reprs_emg = "emg1")
    sync$peak_detection$outputs <- det
    fix4d_echo(e, session)
    #(the box holds every peak that can be deconvolved)
    expect_equal(as.integer(strsplit(input$deconvolution_peaks, ",")[[1]]), as.integer(elig))
    expect_equal(nrow(decon_plan()), 4 * length(grps))
    #(estimated over the limit: a question first; nothing runs until Run anyway)
    e$DECON_LONG_SEC <- 0
    session$setInputs(apply_deconvolution = 1); fix4d_echo(e, session)
    expect_null(decon_job())
    session$setInputs(decon_run_anyway = 1); fix4d_echo(e, session)
    expect_equal(decon_job()$total, 4 * length(grps))
    session$setInputs(cancel_deconvolution = 1); fix4d_echo(e, session)
    for(k in 1:5) { Sys.sleep(0.2); session$elapse(600) }
    #(one peak of the first group chosen: only that group is modelled, the others are integrated as they are)
    e$DECON_LONG_SEC <- Inf
    first <- pe$peak[pe$group == grps[1]]
    session$setInputs(deconvolution_peaks = as.character(first[1])); fix4d_echo(e, session)
    expect_equal(nrow(decon_plan()), 4)
    session$setInputs(apply_deconvolution = 2); fix4d_echo(e, session)
    expect_equal(decon_job()$total, 4)
    for(k in 1:600) { if(!is.null(sync$deconvolution$outputs)) break; Sys.sleep(0.2); session$elapse(600) }
    out <- sync$deconvolution$outputs
    expect_false(any(grepl("^\\[error\\]", e$notes)))
    expect_setequal(unique(out$not_selected$group), setdiff(grps, grps[1]))
    expect_true(all(out$integ_res$model_type[out$integ_res$group != grps[1]] == "none"))
    expect_match(out$information, paste0(length(grps) - 1, " peak group(s) were not selected for deconvolution"), fixed = TRUE)
    #(Include all peaks fills the box again)
    session$setInputs(deconvolution_peaks_all_btn = 1); fix4d_echo(e, session)
    expect_equal(nrow(decon_plan()), 4 * length(grps))
  }))
})
