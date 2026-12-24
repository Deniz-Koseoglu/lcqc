#Peak editor PE0 (design/peak_editor_spec.md, sections 4.1, 8 and 10): the refactor guard.
#The measuring code of peakfind() (heights, areas, S/N ratios: .pk_meas, .pk_whalf, .pk_sn_h) and the table and plot code of
#chrom_detect() (.detect_tables, .detect_plot) were factored out into internal helpers that the peak editor reuses for the groups it
#changes, and the result gained 'Noise_h' (the noise h of the S/N ratios), 'Marker_w' (the marker merge width passed to peakfind)
#and 'Detect_args' (the settings the detection used, evaluated).
#Nothing else may change: every other element of chrom_detect()'s result, and the data of its plots, must be bit-identical to those of
#the code before the refactor. The one intended change: a 'plot_corr' that is not TRUE or FALSE now stops at the start with
#"Argument 'plot_corr' must be logical!" (before, it stopped later with an R error, guard_msg_changed).
#
#fixtures/detect_guard.rds holds SHA-256 hashes of every result element (except the call) and of the built data of every plot
#(ggplot_build()$data), made with the code before the refactor (commit 5e45235, from a git-archive snapshot) on R 4.5.1 and ggplot2
#4.0.0, for: every chromatogram of inst/extdata (each channel), in Manual mode and in Target mode (npeaks = the vendor's number of
#peaks, or 5), synthetic mixtures of bench/target_peaks_bench.R (qc_mix, families F1-F6, seeds 1-3) in both modes, and variants
#(FastChrom, blank injection, manual and no smoothing, baseline correction, plot_corr, filters, names, Target without escalation,
#a blank covering half of the run, a noise-free run whose Noise_h is NA without a blank, a free aspect ratio). For the variants and
#simlc1 it also holds a hash of the rest of each plot (guard_plot_meta: aspect ratio, title and axis labels, layer classes), and it
#holds the errors of four calls that must stop (guard_error_cases; the class and message of each).
#The hashes are of serialize(version = 2) without its 14-byte header, so they do not depend on the R version that writes them; a
#platform with other floating-point results can still differ, and the plot hashes are compared only with the ggplot2 version of the
#fixture. A detection change that is meant to change results must regenerate the fixture (the "write" mode below).
#
#Fast part (always): the new elements, the helpers against the detection's own values, and three small fixture cases.
#Heavy part (LCQC_FULL_TESTS=true, about 4-5 minutes): every bundled example, the variants and bench seed 1 of each family;
#LCQC_DETECT_GUARD=all adds bench seeds 2-3 (about 4 more minutes).
#Regenerating the fixture from the current code: LCQC_DETECT_GUARD=write with LCQC_FULL_TESTS=true (all cases are run and the
#fixture is rewritten instead of compared).

guard_quiet <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))

#SHA-256 of an object's serialization (version 2: no ALTREP, header without the R version stripped)
guard_hash <- function(x) {
  b <- serialize(x, NULL, xdr = TRUE, version = 2)
  b <- b[-(1:14)]
  if(getRversion() >= "4.5.0") return(unname(tools::sha256sum(bytes = b)))
  testthat::skip_if_not_installed("digest")
  digest::digest(b, algo = "sha256", serialize = FALSE)
}
guard_plot_hash <- function(p) guard_hash(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))$data)
#The rest of a plot that its built data does not show: the aspect ratio of its theme, its labels (title, axes; without attributes,
#which hold environments) and the classes of its layers (geom, stat, position)
guard_plot_meta <- function(p) {
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))
  labs <- b$plot$labels
  labs <- labs[order(names(labs))]
  labs <- lapply(labs, function(l) {
    if(is.null(l)) return(NULL)
    if(is.function(l)) return("<function>")
    l <- unclass(l); attributes(l) <- NULL
    if(is.language(l)) paste(deparse(l), collapse = " ") else l
  })
  guard_hash(list(aspect = p$theme$aspect.ratio, labels = labs,
                  layers = lapply(p$layers, function(l) c(class(l$geom)[1], class(l$stat)[1], class(l$position)[1]))))
}

guard_fixture_path <- function() testthat::test_path("fixtures", "detect_guard.rds")
guard_fx <- function() readRDS(guard_fixture_path())

#The cases, built exactly as when the fixture was made: a named list of chrom_detect() argument lists
guard_extdata_cases <- function(files = NULL) {
  fs <- list.files(system.file("extdata", package = "lcqc"), full.names = TRUE)
  fs <- fs[!dir.exists(fs)]
  if(!is.null(files)) fs <- fs[basename(fs) %in% files]
  out <- list()
  for(fl in fs) {
    x <- guard_quiet(read_chrom(fl, ptable = TRUE))
    for(k in seq_along(x$chromatogram)) {
      d <- as.data.frame(x$chromatogram[[k]])[, 1:2]; colnames(d) <- c("Time", "Signal")
      d <- d[is.finite(d$Time) & is.finite(d$Signal), ]
      nv <- if(is.list(x$ptable) && length(x$ptable) >= k && is.data.frame(x$ptable[[k]]) && nrow(x$ptable[[k]])) nrow(x$ptable[[k]]) else NA
      ch <- names(x$chromatogram)[k]; if(is.null(ch)) ch <- as.character(k)
      out[[paste(basename(fl), ch, "manual")]] <- list(d)
      out[[paste(basename(fl), ch, "target")]] <- list(d, npeaks = if(is.na(nv)) 5L else min(nv, 100L))
    }
  }
  out
}
guard_bench_cases <- function(seeds) {
  bf <- testthat::test_path("..", "..", "bench", "target_peaks_bench.R")
  if(!file.exists(bf)) return(NULL)
  benv <- new.env()
  guard_quiet(sys.source(bf, envir = benv))
  out <- list()
  for(F in paste0("F", 1:6)) for(sd in seeds) {
    g <- benv$qc_mix(sd, F)
    out[[sprintf("bench %s_%03d manual", F, sd)]] <- list(g$data)
    out[[sprintf("bench %s_%03d target", F, sd)]] <- list(g$data, npeaks = nrow(g$truth))
  }
  out
}
#(a run of five Gaussian peaks without noise: the noise h is NA, so are all S/N ratios, without a blank)
guard_clean <- function() {
  t <- seq(0, 20, by = 0.01)
  g <- function(mu, s, h) h*exp(-(t - mu)^2/(2*s^2))
  data.frame(Time = t, Signal = g(3, 0.1, 50) + g(6, 0.12, 30) + g(6.4, 0.12, 12) + g(12, 0.2, 20) + g(12.9, 0.15, 3))
}
guard_variant_cases <- function() {
  d1 <- lcqc::simlc1; e1 <- lcqc::exlc1; g1 <- lcqc::exgc1
  blank <- withr::with_seed(7, data.frame(Time = e1$Time, Signal = stats::rnorm(nrow(e1), sd = 0.02*diff(range(e1$Signal))/100)))
  half_blank <- blank[blank$Time < stats::median(blank$Time), ]
  list("var simlc1 fchrom1" = list(d1, vars = c("Time", "Signal"), fchrom = 1),
       "var simlc1 fchrom auto" = list(d1, fchrom = "auto"),
       "var exlc1 blank" = list(e1, blank = blank),
       "var exlc1 blank target" = list(e1, blank = blank, npeaks = 3),
       "var exlc1 manual smoothing" = list(e1, ma_pts = c(7, 7), ma_passes = c(1, 1, 1)),
       "var exlc1 no smoothing" = list(e1, smooth = c("none", "none")),
       "var exlc1 plot_corr asprat" = list(e1, plot_corr = TRUE, asprat = 0.5, bline_method = "als"),
       "var exgc1 als" = list(g1, bline_method = "als", det_bunch = FALSE),
       "var exlc1 filters" = list(e1, rej = c(sn = 10, ht = 1, wd = "auto", pa = 0.01), rej_logic = c("OR", "AND")),
       "var exlc1 target height noesc" = list(e1, npeaks = 3, npeaks_by = "height", tp_escalate = FALSE),
       "var exlc1 target names" = list(e1, npeaks = 2, pnms = c("a", "b")),
       "var simlc1 names" = list(d1, pnms = NA),
       "var simlc1 plotset none" = list(d1, plotset = "none"),
       "var exlc1 trange" = list(e1, trange = c(1, NA)),
       "var exlc1 half blank" = list(e1, blank = half_blank),
       "var exlc1 half blank target" = list(e1, blank = half_blank, npeaks = 8),
       "var clean noise-free" = list(guard_clean()),
       "var exlc1 asprat NULL" = list(e1, asprat = NULL))
}
#Calls that must stop (an error must stay an error, and a result must not become one)
guard_error_cases <- function() {
  e1 <- lcqc::exlc1
  list("err exlc1 plot_corr NA" = list(e1, plot_corr = NA),
       "err exlc1 plot_corr two values" = list(e1, plot_corr = c(TRUE, FALSE), plotset = "none"),
       "err exlc1 trange outside" = list(e1, trange = c(1000, 2000)),
       "err exlc1 rm_neg NA" = list(e1, rm_neg = NA))
}
#The errors whose message was changed on purpose (the case and its message now)
guard_msg_changed <- c("err exlc1 plot_corr NA" = "Argument 'plot_corr' must be logical!",
                       "err exlc1 plot_corr two values" = "Argument 'plot_corr' must be logical!")
#The new elements after 'call', in this order
guard_new_el <- c("Noise_h", "Marker_w", "Detect_args")

#The hashes of one case with the current code (as stored in the fixture)
guard_run <- function(args) {
  r <- tryCatch(guard_quiet(do.call("chrom_detect", args)), error = function(e) e)
  if(inherits(r, "error")) return(list(error = c(class(r)[1], conditionMessage(r))))
  res <- r$results
  el <- setdiff(names(res), c("call", guard_new_el))
  list(names = setdiff(names(res), guard_new_el), all_names = names(res),
       results = vapply(res[el], guard_hash, ""),
       plots = if(is.list(r$plots)) vapply(r$plots, guard_plot_hash, "") else NULL,
       plot_meta = if(is.list(r$plots)) vapply(r$plots, guard_plot_meta, "") else NULL,
       noise_h = res$Noise_h, marker_w = res$Marker_w, pe = res$Peak_Extents, blank = !is.null(args$blank),
       detect_args = guard_args_msg(res$Detect_args, args))
}
#Detect_args holds the settings as the case gave them (or their defaults)
guard_args_msg <- function(da, args) {
  nm <- c("plot_corr", "asprat", "sn_win", "mpts", "crosspts", "smooth")
  if(!is.list(da) || !identical(names(da), nm)) return("Detect_args is not a list of the six settings")
  f <- formals(chrom_detect)
  for(k in setdiff(nm, "smooth")) {
    want <- if(k %in% names(args)) args[[k]] else eval(f[[k]], baseenv())
    if(!identical(da[[k]], want)) return(paste("Detect_args$", k, " is not the value used", sep = ""))
  }
  character(0)
}

#The differences of one case from the fixture (character(0) when none)
guard_diff <- function(key, now, fx, cmp_plots) {
  ref <- fx$cases[[key]]
  if(is.null(ref)) return(paste(key, ": not in the fixture"))
  if(!is.null(ref$error) && is.null(now$error)) return(paste(key, ": an error before, a result now"))
  if(is.null(ref$error) && !is.null(now$error)) return(paste(key, ": a result before, an error now:", now$error[2]))
  if(!is.null(ref$error)) {
    want <- if(key %in% names(guard_msg_changed)) c(ref$error[1], guard_msg_changed[[key]]) else ref$error
    return(if(identical(unname(now$error), unname(want))) character(0) else paste(key, ": the error differs:", now$error[2]))
  }
  msg <- character(0)
  if(!identical(now$names, ref$names)) msg <- c(msg, "element names differ")
  if(!identical(now$all_names, append(ref$names, guard_new_el, after = match("call", ref$names)))) {
    msg <- c(msg, "Noise_h, Marker_w and Detect_args are not right after 'call'")
  }
  msg <- c(msg, now$detect_args)
  el <- intersect(names(ref$results), names(now$results))
  bad <- el[now$results[el] != ref$results[el]]
  if(length(bad)) msg <- c(msg, paste("changed:", paste(bad, collapse = ", ")))
  if(cmp_plots && !identical(names(now$plots), names(ref$plots))) msg <- c(msg, "plot names differ")
  if(cmp_plots && identical(names(now$plots), names(ref$plots))) {
    bp <- names(ref$plots)[now$plots != ref$plots]
    if(length(bp)) msg <- c(msg, paste("plot data changed:", paste(bp, collapse = ", ")))
    if(!is.null(ref$plot_meta)) {
      bm <- names(ref$plot_meta)[!identical(names(now$plot_meta), names(ref$plot_meta)) | now$plot_meta[names(ref$plot_meta)] != ref$plot_meta]
      if(length(bm)) msg <- c(msg, paste("plot aspect ratio, labels or layers changed:", paste(bm, collapse = ", ")))
    }
  }
  #(Noise_h is the h of the S/N ratios: 2H/(S/N) of every peak with both values; NA with a blank)
  if(!is.numeric(now$noise_h) || length(now$noise_h) != 1 || !is.numeric(now$marker_w) || length(now$marker_w) != 1) {
    msg <- c(msg, "Noise_h or Marker_w is not a single number")
  } else if(now$blank) {
    if(!is.na(now$noise_h)) msg <- c(msg, "Noise_h is not NA with a blank")
  } else {
    r <- 2*now$pe$pk_ht/now$pe$sn_ratio
    ok <- is.finite(r)
    if(any(ok) && !isTRUE(all.equal(r[ok], rep(now$noise_h, sum(ok)), tolerance = 1e-12))) msg <- c(msg, "Noise_h is not 2H/(S/N)")
    if(!any(ok) && any(is.finite(now$pe$sn_ratio))) msg <- c(msg, "S/N ratios without a Noise_h")
  }
  if(length(msg)) paste(key, ":", paste(msg, collapse = "; ")) else character(0)
}

#-> list(diff = the differences, plots = whether the plots were compared: only with the ggplot2 version of the fixture)
guard_compare <- function(cases) {
  fx <- guard_fx()
  cmp_plots <- identical(as.character(utils::packageVersion("ggplot2")), fx$made_with$ggplot2)
  out <- character(0)
  for(key in names(cases)) out <- c(out, guard_diff(key, guard_run(cases[[key]]), fx, cmp_plots))
  list(diff = out, plots = cmp_plots, ggplot2 = fx$made_with$ggplot2)
}
#(after the comparison: a skip that says the plots were not compared, so that a pass does not hide it)
guard_skip_plots <- function(cmp) {
  if(!cmp$plots) testthat::skip(paste0("the plots were not compared: ggplot2 ", utils::packageVersion("ggplot2"), " is installed, the fixture was made with ",
                                       cmp$ggplot2, " (the results were compared)"))
}

det_simlc1 <- function(...) guard_quiet(chrom_detect(lcqc::simlc1, ...))

#--- The new elements ------------------------------------------------------------------------------------------------------------------
test_that("chrom_detect() keeps the noise h, the marker merge width and the settings as Noise_h, Marker_w and Detect_args, after 'call'", {
  old <- c("Chromatogram", "Derivative_Noise", "Peaks", "Peak_Extents", "Amplitude_Limit", "Derivative_Limits", "Zscore_Limits",
           "information", "call")
  m <- det_simlc1(plotset = "none")$results
  expect_identical(names(m), c(old, "Noise_h", "Marker_w", "Detect_args"))
  t <- det_simlc1(plotset = "none", npeaks = 3, tp_escalate = FALSE)$results
  expect_identical(names(t), c(old, "Noise_h", "Marker_w", "Detect_args", "Target_Peaks"))
  #(Target mode with escalation keeps them too)
  expect_identical(names(det_simlc1(plotset = "none", npeaks = 3)$results), names(t))

  for(r in list(m, t)) {
    expect_type(r$Noise_h, "double"); expect_length(r$Noise_h, 1); expect_null(names(r$Noise_h)); expect_null(attributes(r$Noise_h))
    expect_type(r$Marker_w, "double"); expect_length(r$Marker_w, 1); expect_null(attributes(r$Marker_w))
    sn <- r$Peak_Extents$sn_ratio; ok <- is.finite(sn) & is.finite(r$Peak_Extents$pk_ht)
    expect_true(any(ok))
    #S/N = 2H/h with this h, to the last bits
    expect_equal(2*r$Peak_Extents$pk_ht[ok]/r$Noise_h, sn[ok], tolerance = 1e-14)
    expect_identical(2*r$Peak_Extents$pk_ht/r$Noise_h, sn)
  }
  #The automatic width reaches peakfind only when the smoothing is off (ma_pts and ma_passes are replaced by numbers before)
  expect_true(is.na(m$Marker_w))
  ns <- det_simlc1(plotset = "none", smooth = c("none", "none"))$results
  expect_true(is.finite(ns$Marker_w) && ns$Marker_w > 0)

  #With a blank injection each peak has its own h: Noise_h is NA, and the S/N ratios are still there
  e1 <- lcqc::exlc1
  blank <- withr::with_seed(7, data.frame(Time = e1$Time, Signal = stats::rnorm(nrow(e1), sd = 0.02*diff(range(e1$Signal))/100)))
  b <- guard_quiet(chrom_detect(e1, plotset = "none", blank = blank))$results
  expect_identical(b$Noise_h, NA_real_)
  expect_true(any(is.finite(b$Peak_Extents$sn_ratio)))
})

#--- The measuring helpers against the detection's own values ---------------------------------------------------------------------------
#(the signals peakfind measures on: the smoothed signal for the group baseline, the corrected unsmoothed signal for the heights and areas)
guard_signals <- function(res) {
  ch <- res$Chromatogram
  list(rtime = ch[[1]], sig = ch[[grep("^Smooth_", names(ch))[1]]], ht_sig = ch[[3]])
}

test_that(".pk_meas() and .pk_sn_h() give the heights, areas and S/N ratios of the detection exactly", {
  e1 <- lcqc::exlc1
  blank <- withr::with_seed(7, data.frame(Time = e1$Time, Signal = stats::rnorm(nrow(e1), sd = 0.02*diff(range(e1$Signal))/100)))
  runs <- list(simlc1 = list(d = lcqc::simlc1), exlc1 = list(d = e1), exgc1_als = list(d = lcqc::exgc1, bline_method = "als", det_bunch = FALSE),
               exlc1_blank = list(d = e1, blank = blank), simlc1_target = list(d = lcqc::simlc1, npeaks = 3))
  for(nm in names(runs)) {
    a <- runs[[nm]]; d <- a$d; a$d <- NULL
    res <- guard_quiet(do.call(chrom_detect, c(list(d, plotset = "none"), a)))$results
    pe <- res$Peak_Extents; s <- guard_signals(res)
    pkm <- .pk_meas(s$sig, s$ht_sig, s$rtime, pe$group, pe$ind_starts, pe$ind_ends, pe$ind_linf, pe$ind_rinf, pe$ind_finmax, final = TRUE)
    expect_identical(pkm$ht, pe$pk_ht, label = paste(nm, "heights"))
    expect_identical(pkm$pa, pe$top_pa, label = paste(nm, "areas"))
    h <- .pk_sn_h(s$rtime, pe$ind_finmax, pe$ind_linf, pe$ind_rinf, pe$ind_starts, pe$ind_ends,
                  if(is.null(a$blank)) res$Noise_h else NA, blank = a$blank, sn_win = 5)
    expect_identical(2*pkm$ht/h, pe$sn_ratio, label = paste(nm, "S/N ratios"))
    if(!is.null(a$blank)) expect_length(h, nrow(pe)) else expect_length(h, 1)
  }
})

test_that(".pk_meas() measures from the group baseline, builds it once per group and applies the final NA rule", {
  n <- 200; t <- seq(0, 19.9, by = 0.1)
  g <- function(mu, s, h) h*exp(-(t - mu)^2/(2*s^2))
  #two fused Gaussians on a sloping baseline (1 + 0.05 t), a third peak alone; indices of tops, valleys and limits by construction
  sig <- 1 + 0.05*t + g(5, 0.5, 10) + g(7, 0.5, 6) + g(15, 0.5, 4)
  a <- c(51L, 71L, 151L); bl <- c(31L, 61L, 131L); br <- c(61L, 91L, 171L); grp <- c(1, 1, 2)
  il <- a - 5L; ir <- a + 5L
  m <- .pk_meas(sig, sig, t, grp, bl, br, il, ir, a)
  base <- function(x, s, e) sig[s] + (sig[e] - sig[s])*(x - s)/(e - s)
  #fused peaks: from the straight line under their group (31 to 91), not from their valley
  expect_equal(m$ht[1:2], sig[a[1:2]] - base(a[1:2], 31, 91), tolerance = 1e-12)
  expect_equal(m$ht[3], sig[a[3]] - base(a[3], 131, 171), tolerance = 1e-12)
  #areas between the inflection points above the same line (trapezoidal rule)
  x <- il[1]:ir[1]; y <- sig[x] - base(x, 31, 91)
  expect_equal(m$pa[1], sum(diff(t[x])*(head(y, -1) + tail(y, -1))/2), tolerance = 1e-10)
  #the same values whatever the group numbers are, as long as the members are the same; a peak with an NA group is a group of its own
  expect_identical(.pk_meas(sig, sig, t, c(7, 7, 3), bl, br, il, ir, a), m)
  m_own <- .pk_meas(sig, sig, t, c(NA, NA, NA), bl, br, il, ir, a)
  expect_identical(m_own$ht[2], sig[a[2]] - .grp_base(sig, 61, 91)(a[2]))
  expect_true(m_own$ht[2] < m$ht[2])
  #missing limits or top: NA; missing inflection point: NA area only; end not after start: NA
  m2 <- .pk_meas(sig, sig, t, grp, c(NA, 61L, 131L), br, c(il[1], NA, il[3]), ir, c(a[1], a[2], a[3]))
  expect_true(is.na(m2$ht[1]) && is.na(m2$pa[1]))
  expect_true(is.finite(m2$ht[2]) && is.na(m2$pa[2]))
  expect_true(is.na(.pk_meas(sig, sig, t, 1, 50L, 50L, 45L, 55L, 50L)$ht))
  #final rule: a height or area not above 0 becomes NA and is counted
  mf <- .pk_meas(rep(1, n), rep(0, n), t, c(1, 2), c(10L, 90L), c(30L, 110L), c(15L, 95L), c(25L, 105L), c(20L, 100L), final = TRUE)
  expect_named(mf, c("ht", "pa", "n_free"))
  expect_true(all(is.na(mf$ht)))
  expect_identical(mf$n_free, c(ht = 2L, pa = 2L))
  expect_named(.pk_meas(sig, sig, t, grp, bl, br, il, ir, a), c("ht", "pa"))
})

test_that(".blank_prep() prepares a blank as chrom_detect() does, so .pk_sn_h() gives the detection's S/N ratios (review fix)", {
  e1 <- lcqc::exlc1
  b0 <- withr::with_seed(7, data.frame(Time = e1$Time, Signal = stats::rnorm(nrow(e1), sd = 0.02*diff(range(e1$Signal))/100)))
  #(a blank with an index column first, one with its columns in another order and a non-finite row)
  blanks <- list(index = cbind.data.frame(Index = seq_len(nrow(b0)), b0),
                 swapped = rbind(b0[, c("Signal", "Time")], data.frame(Signal = NA, Time = 99)))
  for(nm in names(blanks)) {
    res <- guard_quiet(chrom_detect(e1, plotset = "none", blank = blanks[[nm]]))$results
    pe <- res$Peak_Extents; s <- guard_signals(res)
    expect_true(any(is.finite(pe$sn_ratio)), label = nm)
    bp <- .blank_prep(blanks[[nm]], colnames(res$Chromatogram)[1:2])
    expect_identical(colnames(bp), c("Time", "Signal"))
    expect_true(all(is.finite(bp$Time) & is.finite(bp$Signal)))
    h <- .pk_sn_h(s$rtime, pe$ind_finmax, pe$ind_linf, pe$ind_rinf, pe$ind_starts, pe$ind_ends, NA, blank = bp, sn_win = 5)
    expect_identical(2*pe$pk_ht/h, pe$sn_ratio, label = paste(nm, "S/N ratios"))
    #(the same blank without the preparation gives other values: this is why it is needed)
    h_raw <- .pk_sn_h(s$rtime, pe$ind_finmax, pe$ind_linf, pe$ind_rinf, pe$ind_starts, pe$ind_ends, NA, blank = blanks[[nm]], sn_win = 5)
    expect_false(identical(2*pe$pk_ht/h_raw, pe$sn_ratio))
  }
  #(the first two columns when the names are not there; the checks of chrom_detect)
  bn <- .blank_prep(setNames(b0, c("a", "b")), c("Time", "Signal"))
  expect_identical(colnames(bn), c("a", "b")); expect_identical(bn$b, b0$Signal)
  expect_error(.blank_prep(b0$Signal, c("Time", "Signal")), "must be a data.frame")
  expect_error(.blank_prep(b0[1:5, ], c("Time", "Signal")), "fewer than 10")
})

test_that(".pk_whalf() and .pk_sn_h() follow the width at half height and the blank window", {
  t <- seq(0, 10, by = 0.1)
  expect_equal(.pk_whalf(t, c(41L, NA), c(61L, NA), c(31L, 31L), c(71L, 71L)), c(1.18*2, 0.43*4))
  expect_identical(.pk_sn_h(t, 51L, 41L, 61L, 31L, 71L, h = structure(0.5, window = 10)), 0.5)
  bl <- data.frame(Time = t, Signal = rep(c(0, 1), length.out = length(t)))
  expect_identical(.pk_sn_h(t, 51L, 41L, 61L, 31L, 71L, h = 0.5, blank = bl, sn_win = 5), 1)
  #(a blank that does not cover the window: NA)
  expect_identical(.pk_sn_h(t, 51L, 41L, 61L, 31L, 71L, h = 0.5, blank = transform(bl, Time = Time + 100), sn_win = 5), NA_real_)
})

#--- Tables and plot ---------------------------------------------------------------------------------------------------------------------
test_that(".detect_tables() rebuilds the Peak_ID columns and the peak list of a result", {
  for(res in list(det_simlc1(plotset = "none")$results, guard_quiet(chrom_detect(lcqc::exlc1, plotset = "none"))$results)) {
    ch <- res$Chromatogram
    tb <- .detect_tables(ch[, setdiff(names(ch), c("Peak_ID", "Peak_IDsec"))], res$Peak_Extents)
    expect_identical(tb$Chromatogram, ch)
    expect_identical(tb$Peaks, res$Peaks)
    expect_identical(tb$Peak_ID, ch$Peak_ID)
    expect_identical(tb$Peak_IDsec, ch$Peak_IDsec)
    #(review fix: the stored Chromatogram, with its Peak_ID columns, gives the same tables, without the columns twice)
    tb2 <- .detect_tables(ch, res$Peak_Extents)
    expect_identical(tb2$Chromatogram, ch)
    expect_identical(tb2$Peaks, res$Peaks)
  }
})

test_that(".detect_plot() redraws the marker plot of a result from the result and its call", {
  skip_if_not_installed("ggplot2")
  pd <- function(p) suppressWarnings(suppressMessages(ggplot2::ggplot_build(p)))$data
  dp <- function(...) guard_quiet(.detect_plot(...))
  e1 <- lcqc::exlc1
  r1 <- guard_quiet(chrom_detect(e1))
  expect_identical(pd(dp(r1$results)), pd(r1$plots$Chromatogram))
  #settings written out in the call (plot_corr, asprat) and the baseline method from the result's columns
  r2 <- guard_quiet(chrom_detect(e1, plot_corr = TRUE, asprat = 0.5, bline_method = "als"))
  p2 <- dp(r2$results)
  expect_identical(pd(p2), pd(r2$plots$Chromatogram))
  expect_identical(p2$theme$aspect.ratio, r2$plots$Chromatogram$theme$aspect.ratio)
  expect_false(identical(pd(p2), pd(dp(r2$results, plot_corr = FALSE))))
  #(review fix) settings held in variables are kept as used (Detect_args), so the plot is redrawn as it was
  pc <- TRUE; ar <- 0.4; vv <- c("Time", "Signal")
  r3 <- guard_quiet(chrom_detect(e1, vars = vv, plot_corr = pc, asprat = ar, bline_method = "als"))
  p3 <- dp(r3$results)
  expect_identical(pd(p3), pd(r3$plots$Chromatogram))
  expect_identical(p3$theme$aspect.ratio, 0.4)
  expect_identical(r3$plots$Chromatogram$theme$aspect.ratio, 0.4)
  #an older result without Detect_args: values written out in the call are used, a variable in it falls back to the default
  r3o <- r3$results; r3o$Detect_args <- NULL
  expect_identical(pd(dp(r3o)), pd(dp(r3$results, plot_corr = FALSE)))
  expect_identical(dp(r3o)$theme$aspect.ratio, 0.71)
  r2o <- r2$results; r2o$Detect_args <- NULL
  expect_identical(pd(dp(r2o)), pd(r2$plots$Chromatogram))
  expect_identical(dp(r2o)$theme$aspect.ratio, 0.5)
  #without a call (e.g. a result that lost it)
  r4 <- r1$results; r4$call <- NULL
  expect_identical(pd(dp(r4)), pd(r1$plots$Chromatogram))
})

test_that("chrom_detect() passes asprat and plot_corr to the marker plot as given (review fixes)", {
  skip_if_not_installed("ggplot2")
  e1 <- lcqc::exlc1
  #a NULL aspect ratio is a free one, in the marker plot as in the noise plots (it was replaced by 0.71)
  r <- guard_quiet(chrom_detect(e1, asprat = NULL))
  expect_null(r$plots$Chromatogram$theme$aspect.ratio)
  expect_null(r$plots$FD_noise$theme$aspect.ratio)
  expect_true("asprat" %in% names(r$results$Detect_args))
  expect_null(r$results$Detect_args$asprat)
  expect_null(guard_quiet(.detect_plot(r$results))$theme$aspect.ratio)
  #(a value of two numbers reaches the plot as given, as before)
  r2 <- guard_quiet(chrom_detect(e1, asprat = c(0.5, 0.6), plotset = "none"))
  expect_identical(r2$results$Detect_args$asprat, c(0.5, 0.6))
  expect_identical(guard_quiet(.detect_plot(r2$results, asprat = c(0.5, 0.6)))$theme$aspect.ratio, c(0.5, 0.6))
  #a 'plot_corr' that is not TRUE or FALSE stops (it was quietly replaced by FALSE), with or without plots
  for(pc in list(NA, c(TRUE, FALSE), "yes", logical(0))) {
    expect_error(guard_quiet(chrom_detect(e1, plot_corr = pc)), "Argument 'plot_corr' must be logical!", fixed = TRUE)
    expect_error(guard_quiet(chrom_detect(e1, plot_corr = pc, plotset = "none")), "Argument 'plot_corr' must be logical!", fixed = TRUE)
  }
  #and .detect_plot() does not replace a value given to it
  expect_error(.detect_plot(r$results, plot_corr = NA))
})

test_that(".detect_setting() takes a setting from Detect_args, else from the call written out, else the default (review fix)", {
  r <- guard_quiet(chrom_detect(lcqc::simlc1, plotset = "none", sn_win = 7, mpts = c(4, 4), smooth = c("rect", "rect")))$results
  expect_identical(.detect_setting(r, "sn_win"), 7)
  expect_identical(.detect_setting(r, "mpts"), c(4, 4))
  expect_identical(.detect_setting(r, "smooth"), c("rect", "rect"))
  expect_identical(.detect_setting(r, "crosspts"), c(2, 2))
  #(the values used, also when passed in variables)
  sw <- 9; mp <- c(5, 5)
  rv <- guard_quiet(chrom_detect(lcqc::simlc1, plotset = "none", sn_win = sw, mpts = mp))$results
  expect_identical(rv$Detect_args$sn_win, 9)
  expect_identical(.detect_setting(rv, "mpts"), c(5, 5))
  #an older result: the call's written-out values, a variable falls back to the default, a NULL written out stays NULL
  ro <- r; ro$Detect_args <- NULL
  expect_identical(.detect_setting(ro, "sn_win"), 7)
  expect_identical(.detect_setting(ro, "mpts"), c(4, 4))
  expect_identical(.detect_setting(ro, "plot_corr"), FALSE)
  rvo <- rv; rvo$Detect_args <- NULL
  expect_identical(.detect_setting(rvo, "sn_win"), 5)
  expect_null(.detect_setting(list(call = quote(chrom_detect(x, asprat = NULL))), "asprat"))
  expect_identical(.detect_setting(list(call = quote(chrom_detect(x, mpts = -c(1, 2)))), "mpts"), c(-1, -2))
  expect_identical(.detect_setting(list(), "asprat"), 0.71)
  #Detect_args wins over the call
  expect_identical(.detect_setting(list(Detect_args = list(sn_win = 3), call = quote(chrom_detect(x, sn_win = 8))), "sn_win"), 3)
})

#--- Bit-identity with the code before the refactor (fixture) ----------------------------------------------------------------------------
test_that("chrom_detect() results are bit-identical to those before the refactor (small cases)", {
  skip_on_cran()
  cases <- c(guard_extdata_cases("simlc1.csv"), guard_variant_cases()[c("var exlc1 blank", "var exlc1 asprat NULL", "var clean noise-free")],
             guard_error_cases())
  expect_length(cases, 9)
  cmp <- guard_compare(cases)
  expect_identical(cmp$diff, character(0))
  guard_skip_plots(cmp)
})

test_that("chrom_detect() results are bit-identical to those before the refactor (every bundled example, variants, bench)", {
  skip_unless_full_tests()
  mode <- tolower(Sys.getenv("LCQC_DETECT_GUARD"))
  seeds <- if(mode %in% c("all", "write")) 1:3 else 1
  bench <- guard_bench_cases(seeds)
  meta <- c(names(guard_extdata_cases("simlc1.csv")), names(guard_variant_cases()))
  cases <- c(guard_extdata_cases(), guard_variant_cases(), guard_error_cases(), bench)
  if(identical(mode, "write")) {
    fx <- list(made_with = list(commit = "regenerated", R = as.character(getRversion()),
                                ggplot2 = as.character(utils::packageVersion("ggplot2")), date = as.character(Sys.Date())),
               cases = Map(function(a, key) {
                 h <- guard_run(a)
                 if(!is.null(h$error)) h["error"] else h[c("names", "results", "plots", if(key %in% meta) "plot_meta")]
               }, cases, names(cases)))
    saveRDS(fx, guard_fixture_path(), version = 2)
    skip(paste("fixture rewritten with", length(cases), "cases"))
  }
  expect_gte(length(cases), 80)
  if(is.null(bench)) message("bench/target_peaks_bench.R not found: the bench cases were not run")
  cmp <- guard_compare(cases)
  expect_identical(cmp$diff, character(0))
  guard_skip_plots(cmp)
})
