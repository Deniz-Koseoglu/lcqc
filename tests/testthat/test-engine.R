# Headless engine, WP2 stage B (design/phase3_certificates_spec.md 3.1; design/phase3_engine_inventory.md 15):
# lcqc_settings_upgrade() against what the app's own loader made of method files of 1.0.0, 1.1.1 and 1.2.0,
# lcqc_read_csv() without Shiny, and lcqc_step_args() against the arguments captured from the tab code
# (tests/testthat/fixtures/engine/make_engine_fixtures.R). Stage C (3.2-3.4): lcqc_process() on the synthetic test
# mixes (analytic values, named peaks, specifications, flags, errors, nothing printed), the results bundle v2, the
# analysis files of format 2 and their replay, lcqc_file_meta() per format. The comparison with the app itself is
# test-engine-equivalence.R.

eng_fx <- function(...) testthat::test_path("fixtures", "engine", ...)

# Whole numbers held as integers (Shiny, jsonlite) or doubles (the settings) are the same values
eng_norm <- function(x) {
  if (is.data.frame(x)) {
    for (k in names(x)) if (is.integer(x[[k]]) && !is.factor(x[[k]])) x[[k]] <- as.double(x[[k]])
    return(x)
  }
  if (is.list(x)) {
    a <- attributes(x)
    x <- lapply(x, eng_norm)
    attributes(x) <- a
    return(x)
  }
  if (is.integer(x) && !is.factor(x)) {
    a <- attributes(x)
    x <- as.double(x)
    attributes(x) <- a
  }
  x
}

# The settings of a fixture case as the engine reads them
eng_case <- function(name) {
  fx <- readRDS(eng_fx(paste0("steps_", name, ".rds")))
  s <- lcqc:::.lcqc_engine_settings(jsonlite::read_json(eng_fx(paste0("case_", name, ".json"))))
  file <- if (file.exists(eng_fx(fx$file))) eng_fx(fx$file) else system.file("extdata", fx$file, package = "lcqc")
  list(fx = fx, s = s, file = file)
}
eng_calls <- function(fx, fun) Filter(function(x) identical(x$fun, fun), fx$calls)
eng_tok <- function(args) {
  if (!is.null(args$input) && is.list(args$input) && !is.null(args$input$results$Peak_Extents)) args$input <- "<prev:detect>"
  args
}

# --- lcqc_settings_upgrade ---------------------------------------------------------------------------------------

test_that("lcqc_settings_upgrade() reads method files of 1.0.0, 1.1.1 and 1.2.0 as the app's loader did before the move", {
  for (v in c("1.0.0", "1.1.1", "1.2.0")) {
    fx <- readRDS(eng_fx(paste0("upgrade_", v, ".rds")))
    m <- jsonlite::read_json(eng_fx(paste0("method_", v, ".json")))
    expect_identical(m, fx$method, info = v)
    expect_identical(lcqc_settings_upgrade(m, legacy = TRUE, fill = FALSE), fx$legacy, info = v)   # attributes included
    expect_identical(lcqc_settings_upgrade(m, legacy = FALSE, fill = FALSE), fx$analysis, info = v)
  }
  old <- readRDS(eng_fx("upgrade_1.0.0.rds"))$legacy
  expect_true(attr(old, "legacy"))
  expect_setequal(attr(old, "legacy_changed"), c("pdet", "smooth"))
  expect_setequal(attr(old, "plates_changed"), c("perf", "rpr"))
  expect_identical(unlist(old$perf$tplate$method$selected), c("USP", "S5", "AH", "EMG"))
})

test_that("lcqc_settings_upgrade(fill = TRUE) holds what a fresh app session shows after loading the file", {
  num <- function(x) { x <- unlist(x); if (!length(x)) NA_real_ else suppressWarnings(as.numeric(x[1])) }
  for (v in c("1.0.0", "1.1.1", "1.2.0")) {
    fx <- readRDS(eng_fx(paste0("upgrade_", v, ".rds")))
    s <- lcqc_settings_upgrade(fx$method)
    inp <- fx$inputs
    pairs <- list(
      `peak_detect-fast_chrom_critical_width` = c("pdet", "fast_chrom_critical_width", "value"),
      `peak_detect-sn_win` = c("pdet", "sn_win", "value"), `peak_detect-target_npeaks` = c("pdet", "target_n", "value"),
      `peak_detect-rej_wd` = c("pdet", "rej", "wd", "value"), `peak_detect-rej_sn` = c("pdet", "rej", "sn", "value"),
      `integration-manual_width_int` = c("integ", "crit_w", "value"), `deconvolution-manual_width_decon` = c("dconv", "crit_w_d", "value"),
      `symmetry-symmetry_crit_w` = c("psym", "crit_w_s", "value"), `performance-res_ks_manual` = c("perf", "res", "ks_manual", "value"),
      `performance-retf_t0_manual` = c("perf", "retf", "t0_manual", "value"), `performance-pv_crit_w` = c("perf", "pv", "crit_w_pv", "value"),
      `performance-tplate_t0_manual` = c("perf", "tplate", "t0_manual", "value"), `smoothing-start_smooth_pts` = c("smooth", "start_smooth", "pts"),
      `performance-addmets_flow` = c("perf", "addmets", "flow", "value"))
    for (id in names(pairs)) expect_identical(num(lcqc:::.lcqc_path_get(s, pairs[[id]])), num(inp[[id]]), info = paste(v, id))
    sel <- list(`peak_detect-pdet_mode` = c("pdet", "mode", "selected"), `peak_detect-target_by` = c("pdet", "target_by", "selected"),
                `deconvolution-deconvolution_reprs_emg` = c("dconv", "reprs_emg", "value"),
                `performance-retf_ref` = c("perf", "retf", "ref", "selected"), `performance-tplate_method` = c("perf", "tplate", "method", "selected"),
                `smoothing-signal_smoothing_method` = c("smooth", "signal_method"), `infile-csvTimeUnit` = c("dimp", "csvTimeUnit", "selected"),
                `peak_detect-enable_fast_chrom` = c("pdet", "enable_fast_chrom", "value"))
    for (id in names(sel)) expect_identical(unlist(lcqc:::.lcqc_path_get(s, sel[[id]])), unlist(inp[[id]]), info = paste(v, id))
  }
  # a file without the module gets the defaults; the new chromatogram keys are "" and leave the hash as it was
  s <- lcqc_settings_upgrade(list(integ = list(method = list(selected = "tskim"))))
  expect_identical(s$integ$method$selected, "tskim")
  expect_identical(s$integ$crit_w$value, NA_real_)          # the app sends an empty box for a missing width
  expect_identical(s$bline$method$selected, "None")
  expect_identical(s$dimp$chromatogram$selected, "")
  d <- lcqc:::.lcqc_default_settings()
  expect_identical(lcqc_settings_hash(lcqc:::.lcqc_settings_fill(list(dimp = list(chromatogram = list(selected = ""))), d)),
                   lcqc_settings_hash(d))
  expect_false(identical(lcqc_settings_hash(lcqc:::.lcqc_path_set(d, c("dimp", "chromatogram", "selected"), "PDA 254nm")),
                         lcqc_settings_hash(d)))
})

test_that("Target mode takes its detection settings from the installed defaults (R2: a change here is a results change for NEWS)", {
  pd <- lcqc:::.lcqc_default_settings()$pdet
  expect_identical(unlist(pd$amp_thres_method$selected), "zscore")
  expect_equal(c(pd$ampfrac$value, pd$sens_fd$value, pd$sens_sd$value, pd$sens_amp$value), c(5, 2, 1, 3))
  expect_true(pd$det_bunch$value)
  expect_identical(c(pd$der_thres_method1$selected, pd$der_thres_method2$selected), c("ncore", "iqr"))
  expect_equal(c(pd$amp_thres_pars$zscore$lag$value, pd$amp_thres_pars$zscore$thres$value, pd$amp_thres_pars$zscore$sens$value), c(1, 3, 0))
  expect_identical(c(pd$rej_logic$pre$selected, pd$rej_logic$post$selected), c("OR", "OR"))
  s <- lcqc_settings_upgrade(list(pdet = list(mode = list(selected = "target"), target_n = list(value = 4), sens_fd = list(value = 9),
                                              amp_thres_method = list(selected = list("quant")))))
  mp <- lcqc:::.lcqc_detect_mode_params(s)
  expect_identical(mp$amp_thres, "zscore")
  expect_equal(mp$sens, c(2, 1, 3))
  expect_identical(mp$npeaks, 4L)
  expect_true(all(is.na(mp$rej)))
})

# --- lcqc_read_csv -----------------------------------------------------------------------------------------------

test_that("lcqc_read_csv() reads the CSV files without Shiny; its conditions carry the app's message templates", {
  for (ex in list.files(system.file("extdata", package = "lcqc"), "\\.csv$", full.names = TRUE)) {
    if (identical(basename(ex), "synthetic_delim.csv")) next
    expect_identical(lcqc_read_csv(ex), utils::read.csv(ex), info = basename(ex))
  }
  # lines above the column names: read from the block, with a note
  f <- system.file("extdata", "synthetic_delim.csv", package = "lcqc")
  expect_message(x <- lcqc_read_csv(f, TRUE, ";", ",", name = "delim.csv"), class = "lcqc_read_csv_note")
  expect_equal(x[[1]][1:2], c(0, 0.0167))
  n <- tryCatch(lcqc_read_csv(f, TRUE, ";", ",", name = "delim.csv"), lcqc_read_csv_note = function(m) m)
  expect_identical(n$template, "'%s': the table was read from line %s of the file; the lines above it were skipped.")
  expect_identical(n$args, list("delim.csv", 4))
  # the wrong separators: an error naming the ones the file uses
  e <- tryCatch(lcqc_read_csv(f, TRUE, ",", ".", name = "delim.csv"), lcqc_read_csv = function(e) e)
  expect_s3_class(e, "lcqc_read_csv")
  expect_match(conditionMessage(e), "It seems to use 'Semicolon' as the Column Separator", fixed = TRUE)
  # an instrument file; one text column
  expect_error(lcqc_read_csv(system.file("extdata", "exlc_shim1.txt", package = "lcqc")), class = "lcqc_read_csv")
  one <- tempfile(fileext = ".csv"); writeLines(c("name", "a", "b"), one)
  expect_error(lcqc_read_csv(one), "does not look like a CSV table", class = "lcqc_read_csv")
  # the Tab choice as the app stores it; a wrong decimal separator that still gives a table is a warning
  tabf <- tempfile(fileext = ".csv")
  utils::write.table(data.frame(Time = seq(0, 1, 0.1), Signal = 1:11), tabf, sep = "\t", row.names = FALSE, quote = FALSE)
  expect_equal(names(lcqc_read_csv(tabf, TRUE, "\\t", ".")), c("Time", "Signal"))
  nohead <- tempfile(fileext = ".csv"); writeLines(paste0(0:20, ".5,", 1:21, ".25"), nohead)
  w <- tryCatch(lcqc_read_csv(nohead, TRUE, ",", "."), lcqc_read_csv_warning = function(w) w)
  expect_match(w$template, "holds numbers, not column names", fixed = TRUE)
  expect_equal(dim(lcqc_read_csv(nohead, FALSE, ",", ".")), c(21L, 2L))
  # the case file in seconds
  expect_named(lcqc_read_csv(eng_fx("case_seconds_sample.csv")), c("Time..s.", "Absorbance", "Flag"))
})

test_that("The app's read_data() shows lcqc_read_csv()'s conditions as notifications, translated", {
  app <- system.file("shiny-app", "utils", package = "lcqc")
  skip_if(!nzchar(app), "Shiny app files not found")
  e <- new.env()
  for (f in c("lcqc_adapter.R", "data_loading.R")) {
    code <- readLines(file.path(app, f), warn = FALSE, encoding = "UTF-8")
    eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e)
  }
  shown <- character(0)
  e$show_error <- function(session, message) shown <<- c(shown, paste("E", message))
  e$show_warning <- function(session, message) shown <<- c(shown, paste("W", message))
  e$showNotification <- function(ui, ...) shown <<- c(shown, paste("N", ui))
  tr <- function(x) paste0("<", x, ">")
  f <- system.file("extdata", "synthetic_delim.csv", package = "lcqc")
  x <- e$read_data(f, TRUE, ";", ",", NULL, name = "d.csv", tr = tr)
  expect_identical(x, suppressMessages(lcqc_read_csv(f, TRUE, ";", ",")))
  expect_true("N <'d.csv': the table was read from line 4 of the file; the lines above it were skipped.>" %in% shown)
  shown <- character(0)
  expect_null(e$read_data(f, TRUE, ",", ".", NULL, name = "d.csv"))
  expect_match(shown, "^E 'd.csv' could not be read with the settings chosen")
})

# --- lcqc_step_args: the arguments the tabs pass ----------------------------------------------------------------

eng_cases <- c("csv_default", "shim_window", "csv_seconds_target", "lcd_legacy")

test_that("read: the reader, its options and the chromatogram passed on are those of tab 1", {
  for (nm in eng_cases) {
    k <- eng_case(nm)
    sa <- lcqc_step_args(k$s, "read", list(file = k$file))
    rd <- suppressWarnings(suppressMessages(lcqc:::.lcqc_engine_read(sa)))
    expect_equal(rd$chrom, k$fx$chrom, info = nm, ignore_attr = "row.names")
    app <- Filter(function(x) x$fun %in% c("read_data", "read_shim", "read_andi", "read_shim_bin"), k$fx$calls)
    expect_gt(length(app), 0)
    last <- app[[length(app)]]
    if (identical(last$fun, "read_data")) {
      expect_identical(sa$fun, "lcqc_read_csv")
      expect_equal(sa$args[c("header", "sep", "dec")], last$args[c("header", "sep", "dec")], info = nm)
    } else if (identical(last$fun, "read_shim")) {
      got <- rd$calls[[length(rd$calls)]]$args
      got$file <- "<file>"
      expect_equal(eng_norm(got), eng_norm(last$args), info = nm)
    } else {
      expect_identical(sa$fun, last$fun)   # (binary files: the app decodes once and cuts the decoded data; compared by the result)
    }
  }
})

test_that("baseline, smooth and detect: the arguments of tabs 2-4", {
  for (nm in eng_cases) {
    k <- eng_case(nm)
    fx <- k$fx
    ctx <- list(chrom = fx$chrom, prev = list(baseline = fx$corrected))
    b <- lcqc_step_args(k$s, "baseline", ctx)
    app <- Filter(function(x) startsWith(x$fun, "bline_"), fx$calls)
    if (length(app)) {
      expect_identical(b$fun, app[[1]]$fun, info = nm)
      expect_equal(eng_norm(b$args), eng_norm(app[[1]]$args), info = nm)
    } else {
      expect_null(b$fun)
    }
    expect_equal(eng_norm(b$applied), eng_norm(fx$baseline_applied), info = nm)
    sm <- lcqc_step_args(k$s, "smooth", ctx)
    expect_equal(eng_norm(sm$applied), eng_norm(fx$smoothing_params), info = nm)
    w <- eng_calls(fx, "chrom_width")
    if (length(w)) {
      expect_equal(eng_norm(sm$width$args), eng_norm(w[[1]]$args), info = nm)
      est <- suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- do.call(chrom_width, sm$width$args))); o }))
      sc <- eng_calls(fx, "chrom_smooth")[[1]]$args
      expect_equal(c(as.numeric(est["points"]), as.numeric(est["passes"])), c(sc$pts, sc$passes), info = nm)
      expect_equal(sm$args[c("x", "method")], sc[c("x", "method")], info = nm)
    } else if (length(eng_calls(fx, "chrom_smooth"))) {
      expect_equal(eng_norm(sm$args), eng_norm(eng_calls(fx, "chrom_smooth")[[1]]$args), info = nm)
    } else {
      expect_null(sm$fun)
    }
    d_app <- eng_calls(fx, "chrom_detect")[[1]]$args
    ctx$blank <- d_app$blank
    d <- lcqc_step_args(k$s, "detect", ctx)
    expect_identical(names(d$args), names(d_app), info = nm)
    expect_equal(eng_norm(d$args), eng_norm(d_app), info = nm)
  }
})

test_that("The blank injection is picked as tab 4 picks it (R11)", {
  k <- eng_case("csv_seconds_target")
  d_app <- eng_calls(k$fx, "chrom_detect")[[1]]$args
  sa <- lcqc_step_args(k$s, "read", list(file = k$file))
  used <- suppressWarnings(suppressMessages(lcqc:::.lcqc_engine_read(sa)))$used
  expect_equal(lcqc:::.lcqc_engine_blank(eng_fx(k$fx$blank), used, csv = TRUE), d_app$blank)
  # a path in ctx$blank is read and picked the same way
  d <- lcqc_step_args(k$s, "detect", list(chrom = k$fx$chrom, blank = eng_fx(k$fx$blank), read_used = used, read_csv = TRUE))
  expect_equal(d$args$blank, d_app$blank)
  bad <- tempfile(fileext = ".csv"); writeLines(c("Time,Signal", "0,1", "1,2"), bad)
  expect_error(lcqc_step_args(k$s, "detect", list(chrom = k$fx$chrom, blank = bad)), class = "lcqc_engine_step")
})

test_that("integ, dconv, psym and the metrics of tab 8: the arguments of tabs 5-8, and the same refusals", {
  map <- c(integ = "chrom_skim", dconv = "chrom_icf", psym = "chrom_asym", tplate = "chrom_tplate", res = "chrom_res", pv = "chrom_pv",
           retf = "chrom_retf", sepf = "chrom_sepf", addmets = "chrom_addmets", visc = "chrom_visc")
  for (nm in eng_cases) {
    k <- eng_case(nm)
    fx <- k$fx
    ctx <- list(chrom = fx$chrom, prev = list(detect = fx$detect, integ = list(integ_res = fx$integ_res)))
    for (st in names(map)) {
      a <- lcqc_step_args(k$s, st, ctx)
      app <- eng_calls(fx, map[[st]])
      # (testServer() presses a button the browser shows disabled: Apply Deconvolution with nothing to deconvolve)
      if (st == "dconv" && length(app) && !length(app[[1]]$args$peaks)) app <- list()
      if (!length(app)) {
        expect_null(a$fun, info = paste(nm, st))
        expect_false(is.null(a$refused), info = paste(nm, st))
        next
      }
      expect_identical(a$fun, map[[st]], info = paste(nm, st))
      expect_equal(eng_norm(eng_tok(a$args)), eng_norm(app[[1]]$args), info = paste(nm, st))
    }
  }
})

# --- named-peak overrides ----------------------------------------------------------------------------------------

test_that("Named peaks set the dead-time peak, the reference peak and the pairs a specification names; a missing void marker refuses", {
  k <- eng_case("csv_default")
  fx <- k$fx
  pe <- fx$detect$results$Peak_Extents
  skip_if(nrow(pe) < 4, "fewer than 4 peaks")
  ctx <- list(chrom = fx$chrom, prev = list(detect = fx$detect, integ = list(integ_res = fx$integ_res)))
  ident <- data.frame(peak_id = 1:3, name = c("uracil", "toluene", "naphthalene"), role = c("void", "reference", "analyte"),
                      peak_no = c(2L, 3L, nrow(pe)))
  ctx$ident <- ident
  ctx$specs <- data.frame(metric = "Rs_USP", peak_id = 2L, peak2_id = 3L, scope = "pair")
  ctx$specs <- rbind(ctx$specs, data.frame(metric = "Rs_USP", peak_id = 1L, peak2_id = 3L, scope = "pair"))
  tp <- lcqc_step_args(k$s, "tplate", ctx)
  expect_equal(tp$args$t0, 2)
  expect_match(tp$notes, "t0 from the void marker uracil (peak 2)", fixed = TRUE, all = FALSE)
  rf <- lcqc_step_args(k$s, "retf", ctx)
  expect_equal(rf$args$t0, 2)
  expect_identical(rf$args$ref, 3L)
  rs <- lcqc_step_args(k$s, "res", ctx)
  expect_identical(rs$args$ks, c("2", "peak"))
  n <- nrow(pe)
  # consecutive pairs, plus the specifications' pairs toluene-naphthalene (3-n) and uracil-naphthalene (2-n)
  expect_identical(rs$args$peaks1, c(seq_len(n - 1), 3L, 2L))
  expect_identical(rs$args$peaks2, c(2:n, n, n))
  ctx$specs <- ctx$specs[0, ]
  expect_identical(lcqc_step_args(k$s, "res", ctx)$args$peaks1, seq_len(n - 1))
  pv <- lcqc_step_args(k$s, "pv", ctx)
  expect_identical(pv$args$peaks1, seq_len(n - 1))   # (the specification names Rs, not p/v)
  # the void marker not found: no dead time from another peak
  ctx$ident$peak_no[1] <- NA_integer_
  for (st in c("tplate", "retf", "res", "sepf")) {
    a <- lcqc_step_args(k$s, st, ctx)
    expect_null(a$fun, info = st)
    expect_identical(a$refused, "no void marker", info = st)
  }
  # dead time in minutes: the void marker is not used
  s2 <- lcqc:::.lcqc_path_set(k$s, c("perf", "retf", "t0_mode", "selected"), "manual")
  s2 <- lcqc:::.lcqc_path_set(s2, c("perf", "retf", "t0_manual", "value"), 0.5)
  expect_equal(lcqc_step_args(s2, "retf", ctx)$args$t0, 0.5)
})

test_that("Settings out of the app's range, and a chromatogram the file lacks, stop the step (lcqc_engine_step)", {
  k <- eng_case("csv_default")
  s <- lcqc:::.lcqc_path_set(k$s, c("bline", "als", "lambda"), 20)
  e <- tryCatch(lcqc_step_args(s, "baseline", list(chrom = k$fx$chrom)), lcqc_engine_step = function(e) e)
  expect_identical(c(e$step, e$code), c("baseline", "range"))
  s <- lcqc:::.lcqc_path_set(k$s, c("integ", "manual_crit", "value"), FALSE)
  s <- lcqc:::.lcqc_path_set(s, c("integ", "crit_w", "value"), NA)
  expect_error(lcqc_step_args(s, "integ", list(prev = list(detect = k$fx$detect))), class = "lcqc_engine_step")
  l <- eng_case("lcd_legacy")
  s <- lcqc:::.lcqc_path_set(l$s, c("dimp", "chromatogram", "selected"), "no such channel")
  sa <- lcqc_step_args(s, "read", list(file = l$file))
  e <- tryCatch(suppressWarnings(lcqc:::.lcqc_engine_read(sa)), lcqc_engine_step = function(e) e)
  expect_identical(c(e$step, e$code), c("read", "chromatogram"))
  expect_error(lcqc_step_args(k$s, "read", list(file = tempfile())), class = "lcqc_engine_step")
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Stage C: lcqc_process(), the bundle v2, format 2, lcqc_file_meta()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The method of the synthetic test mix (helper-p3.R) as lcqc_process() takes it
eng_method <- function(rrt = FALSE) {
  list(version_uid = "MV-TEST", peaks = fake_method_peaks(rrt = rrt), specs = fake_method_specs(),
       cert = list(unassigned_max_pct = 0.5), conditions = list(bp_unit = "bar", wl = "UV 254 nm"))
}

# The true values of the test-mix peaks, from the noise-free model on a fine grid: apex, W50, N (half height), Tf
# (5 %), As (10 %), k (from the uracil apex)
eng_testmix_truth <- function(...) {
  pk <- fake_testmix_peaks(...)
  t <- seq(0, 12, by = 1e-5)
  emg <- function(t, a, mu, s, tau) a / tau * exp(s^2 / (2 * tau^2) - (t - mu) / tau + stats::pnorm((t - mu) / s - s / tau, log.p = TRUE))
  out <- do.call(rbind, lapply(seq_len(nrow(pk)), function(i) {
    y <- emg(t, pk$area[i], pk$rt[i], pk$sigma[i], pk$tau[i])
    j <- which.max(y)
    w <- function(fr) { above <- which(y >= fr * y[j]); c(t[j] - t[min(above)], t[max(above)] - t[j]) }
    w5 <- w(0.05)
    w10 <- w(0.1)
    data.frame(name = pk$name[i], apex = t[j], W50 = sum(w(0.5)), Tf = sum(w5) / (2 * w5[1]), As = w10[2] / w10[1])
  }))
  out$N_USP <- 5.54 * (out$apex / out$W50)^2
  out$k <- (out$apex - out$apex[1]) / out$apex[1]
  out
}

test_that("lcqc_process() on the synthetic test mix gives the analytic N, Tf, As, k and Rs, names its peaks and evaluates the specifications", {
  f <- fake_testmix("C-001")
  run <- expect_silent(lcqc_process(f, list(lcqc_version = "1.3.0"), method = eng_method(), conditions = list(bp = 150)))
  expect_s3_class(run, "lcqc_run")
  # steps derived from the method: N, Tf, k (void marker), Rs
  expect_identical(run$steps, c("read", "baseline", "smooth", "detect", "integ", "psym", "tplate", "res", "retf"))
  expect_identical(run$log$step, run$steps)
  expect_true(all(is.na(run$log$warning)))
  expect_identical(run$ident$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
  expect_identical(run$ident$peak_no, 1:4)
  expect_match(run$log$notes[run$log$step == "retf"], "t0 from the void marker uracil (peak 1)", fixed = TRUE)
  truth <- eng_testmix_truth()
  r <- run$summary$results
  v <- function(metric, p, p2 = 0L) r$value[r$metric == metric & r$peak_no == p & r$peak2_no == p2]
  for (i in 1:4) {
    expect_equal(v("N_USP", i), truth$N_USP[i], tolerance = 0.01, info = truth$name[i])
    expect_equal(v("Tf", i), truth$Tf[i], tolerance = 0.01, info = truth$name[i])
    expect_lt(abs(v("As", i) - truth$As[i]), 0.02)
  }
  for (i in 2:4) expect_equal(v("k", i), truth$k[i], tolerance = 1e-3, info = truth$name[i])
  rs <- 1.18 * (truth$apex[3] - truth$apex[2]) / (truth$W50[2] + truth$W50[3])
  expect_equal(v("Rs_USP", 2L, 3L), rs, tolerance = 0.01)
  # the specifications: N of naphthalene (about 10970) fails ">= 12000", the others pass
  expect_identical(run$spec$pass, c(0L, 1L, 1L, 1L, 1L, 1L, 1L, 1L))
  expect_identical(run$auto_verdict, "fail")
  expect_identical(run$flags, character(0))
  expect_identical(run$results_digest, lcqc_results_digest(run$summary$peaks, run$summary$results))
  expect_identical(run$settings_sha256, lcqc_settings_hash(list(lcqc_version = "1.3.0")))
  expect_identical(run$match_sha256, lcqc:::.lcqc_settings_hash_core(list(lcqc_version = "1.3.0")))
  expect_identical(run$file$sha256, lcqc_sha256(path = f))
  expect_identical(run$metadata$format, "csv")
})

test_that("lcqc_process(): moment plates, the instrument correction (the run's conditions before the settings) and the peak capacity (LCQC 1.5.0)", {
  f <- fake_testmix("C-001")
  s <- list(lcqc_version = "1.5.0",
            perf = list(tplate = list(method = list(selected = c("USP", "MOM")), tg = list(value = 10),
                                      ec_vol = list(value = 0), ec_var = list(value = 2)),
                        addmets = list(flow = list(value = 1))))
  run <- lcqc_process(f, s, method = eng_method(), conditions = list(bp = 150))
  r <- run$summary$results
  v <- function(metric) r$value[r$metric == metric & r$peak2_no == 0L]
  expect_true(all(c("N_MOM", "Nc_USP", "Nc_MOM", "pcap") %in% r$metric))
  #(no delay: subtracting the instrument's variance can only raise the plate number)
  expect_true(all(v("Nc_USP") > v("N_USP")))
  expect_length(v("pcap"), 1L)
  #(the run's conditions, e.g. a batch on another PC, take the place of the settings' values)
  run2 <- lcqc_process(f, s, method = eng_method(), conditions = list(bp = 150, ec_var = 20))
  r2 <- run2$summary$results
  nc2 <- r2$value[r2$metric == "Nc_USP" & r2$peak2_no == 0L]
  expect_true(all(nc2 > v("Nc_USP")))
  #(the settings hash: the instrument values do not count, the gradient time does)
  s0 <- s
  s0$perf$tplate$ec_var <- s0$perf$tplate$ec_vol <- NULL
  expect_identical(run$settings_sha256, lcqc_settings_hash(s0))
  #without a gradient time or extra-column variance nothing new is calculated
  s1 <- list(lcqc_version = "1.5.0", perf = list(tplate = list(method = list(selected = c("USP")))))
  r3 <- lcqc_process(f, s1, method = eng_method(), conditions = list(bp = 150))$summary$results
  expect_false(any(c("Nc_USP", "pcap", "N_MOM") %in% r3$metric))
})

test_that("an impurity shifts the peak numbers, not the names, and raises unassigned_peak; a split peak is ambiguous", {
  # (a S/N filter of 10: the default detection also takes some noise bumps of this file)
  sn10 <- list(lcqc_version = "1.3.0", pdet = list(rej = list(sn = list(value = 10))))
  run <- lcqc_process(fake_testmix("C-002", impurity = TRUE), sn10, method = eng_method(), conditions = list(bp = 150))
  expect_identical(run$ident$peak_no, c(1L, 2L, 4L, 5L))
  expect_true("unassigned_peak" %in% run$flags)
  expect_identical(run$unassigned$peak_no, 3L)
  # (pairs of a specification by name: toluene/naphthalene are peaks 2 and 4, not consecutive)
  r <- run$summary$results
  expect_length(r$value[r$metric == "Rs_USP" & r$peak_no == 2 & r$peak2_no == 4], 1L)
  expect_identical(run$spec$problem[run$spec$spec_id == 4], NA_character_)
  b <- lcqc_run_bundle(run)
  expect_identical(b$peaks$peak_name, rep(NA_character_, 5))   # vendor names, not the method's (F2)
  expect_identical(b$ident$name[b$ident$peak_no == 4], "naphthalene")
  sp <- lcqc_process(fake_testmix("C-003", split = TRUE), sn10, method = eng_method())
  expect_true("ambiguous:naphthalene" %in% sp$flags)
  expect_true("no_bp" %in% sp$flags)   # (a bp specification, no back pressure given)
  expect_identical(sp$auto_verdict, "incomplete")
})

test_that("a missing void marker gives no k (never a k from another peak)", {
  m <- eng_method()
  m$peaks$lo[1] <- 0.5
  m$peaks$hi[1] <- 0.6
  run <- lcqc_process(fake_testmix("C-004"), list(lcqc_version = "1.3.0"), method = m)
  expect_true("missing:uracil" %in% run$flags)
  expect_match(run$log$notes[run$log$step == "retf"], "refused:retf (no void marker)", fixed = TRUE)
  expect_null(run$outputs$retf)
  expect_false(any(run$summary$results$metric == "k"))
  expect_identical(run$spec$problem[run$spec$spec_id == 3], "no_value")
})

test_that("an error in a step gives error:<step>: detection stops the run, a metric does not", {
  f <- fake_testmix("C-005")
  bad <- list(lcqc_version = "1.3.0", pdet = list(sens_fd = list(value = 50)))
  run <- expect_silent(lcqc_process(f, bad, steps = c("detect", "integ", "tplate")))
  expect_identical(run$flags, "error:detect")
  expect_null(run$summary)
  expect_identical(run$results_digest, NA_character_)
  expect_null(lcqc_run_bundle(run))
  expect_match(run$log$notes[run$log$step == "detect"], "error: detect: the setting 'sens_fd' is 50", fixed = TRUE)
  expect_identical(run$log$step, c("read", "baseline", "smooth", "detect"))
  expect_error(lcqc_run_write(run, tempfile(fileext = ".lcqc")), class = "lcqc_run_failed")
  # a plate number with a dead time after the last peaks: error:tplate, and the other steps still run
  late <- list(lcqc_version = "1.3.0", perf = list(tplate = list(t0_mode = list(selected = "manual"), t0_manual = list(value = 11))))
  run <- lcqc_process(f, late, steps = c("detect", "integ", "tplate", "retf"))
  expect_identical(run$flags, "error:tplate")
  expect_false(is.null(run$summary))
  expect_false(is.null(run$outputs$retf))
  expect_identical(run$bundle$run$flags, "error:tplate")
  # a file that is not a chromatogram, and a format that is not the file's
  txt <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a;b", "x;y"), txt)
  expect_identical(lcqc_process(txt, list())$flags, "error:read")
  expect_identical(lcqc_process(f, list(), format = "andi")$flags, "error:read")
  expect_error(lcqc_process(f, list(), steps = "nonsense"), "Unknown step")
})

test_that("the bundle of a run is version 2, and the summary reads it as the app's", {
  run <- lcqc_process(fake_testmix("C-006"), list(lcqc_version = "1.3.0"), method = eng_method(), conditions = list(bp = 150))
  b <- lcqc_run_bundle(run)
  expect_identical(b$bundle_version, 2L)
  expect_identical(b$conditions$wl, "UV 254 nm")
  expect_identical(b$conditions$bp, "150")
  expect_identical(b$run[c("engine", "batch_uid", "item_seq")], list(engine = TRUE, batch_uid = NA_character_, item_seq = NA_integer_))
  expect_s3_class(b$ident, "data.frame")
  expect_identical(b$raw_files$role, "chromatogram")
  expect_identical(b$raw_files$sha256, run$file$sha256)
  expect_identical(b$column[c("len_mm", "id_mm", "dp_um")], list(len_mm = 120, id_mm = 8, dp_um = 5))
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.4.0"))
  expect_identical(lcqc_results_digest(s$peaks, s$results), run$results_digest)
  # bp from the run conditions is a result (column value), as tab 9's back pressure is
  expect_identical(s$results$value[s$results$metric == "bp"], 150)
  # column dimensions of the run (R10) reach the plates per metre
  run2 <- lcqc_process(fake_testmix("C-006"), list(lcqc_version = "1.3.0"), column = list(len_mm = 150), steps = c("detect", "integ", "tplate"))
  r2 <- run2$summary$results
  expect_equal(r2$value[r2$metric == "Nm_USP"], r2$value[r2$metric == "N_USP"] / 0.15)
  calls <- character(0)
  lcqc_process(fake_testmix("C-006"), list(), steps = "detect", progress = function(step, i, n) calls <<- c(calls, paste(step, i, n)))
  expect_identical(calls, c("read 1 4", "baseline 2 4", "smooth 3 4", "detect 4 4"))
})

test_that("format 2: a run is saved and read back without app state, replays to the same digest, and 1.3.0 refuses it", {
  d <- withr::local_tempdir()
  blank <- file.path(d, "blank.csv")
  utils::write.csv(data.frame(Time = seq(0, 12, by = 0.01), Signal = withr::with_seed(1, stats::rnorm(1201, sd = 0.2))),
                   blank, row.names = FALSE)
  run <- lcqc_process(fake_testmix("C-007"), list(lcqc_version = "1.3.0"), method = eng_method(), conditions = list(bp = 150),
                      column = list(len_mm = 150, id_mm = 4.6, dp_um = 5), blank = blank)
  f <- file.path(d, "C-007.lcqc")
  lcqc_run_write(run, f, registry = list(serial = "C-007"), batch = list(uid = "B-1", seq = 3L, group = NA))
  a <- lcqc_analysis_file_read(f)
  expect_identical(a$header$format_version, 2L)
  expect_identical(a$header$batch$uid, "B-1")
  expect_identical(vapply(a$header$files, `[[`, "", "name"), c(run$file$name, "blank.csv"))
  ct <- a$content
  expect_identical(ct$kind, "engine")
  expect_null(ct$state)
  expect_identical(vapply(ct$raw_files, `[[`, "", "role"), c("chromatogram", "blank"))
  expect_identical(ct$per_run$serial, "C-007")
  expect_identical(ct$per_run$run_values, list(bp = 150))
  expect_identical(ct$method$version_uid, "MV-TEST")
  expect_identical(ct$results_bundle$run$batch_uid, "B-1")
  expect_identical(ct$results_bundle$run$item_seq, 3L)
  expect_identical(ct$results_bundle$raw_files$role, c("chromatogram", "blank"))
  expect_identical(ct$results_digest, run$results_digest)
  s <- lcqc_analysis_summary(ct$results_bundle, a$header)
  expect_identical(s$meta$format_version, 2L)
  expect_identical(lcqc_results_digest(s$peaks, s$results), run$results_digest)
  # opening in the workbench replays it: the same results
  rp <- lcqc_run_replay(f)
  expect_true(rp$same)
  expect_identical(rp$digest, run$results_digest)
  expect_identical(rp$run$blank$sha256, run$blank$sha256)
  # a changed saved digest is reported, not hidden
  a2 <- a
  a2$content$results_digest <- strrep("0", 64)
  expect_false(lcqc_run_replay(a2)$same)
  # an app analysis (format 1, with state) still reads, and is no engine analysis
  app <- lcqc_analysis_file_read(test_path("fixtures", "db", "example-1.3.0.lcqc"))
  expect_identical(app$header$format_version, 1L)
  expect_error(lcqc_run_replay(app), class = "lcqc_run_not_engine")
  # LCQC 1.3.0 (format 1 at most) refuses a batch-made file as made by a later version
  local_mocked_bindings(LCQC_ANALYSIS_FORMAT_VERSION = 1L)
  expect_error(lcqc_analysis_file_read(f), class = "lcqc_analysis_newer")
})

test_that("lcqc_file_meta() reads sample, method, vial, injection and pressure per format", {
  ext <- function(f) system.file("extdata", f, package = "lcqc")
  m <- lcqc_file_meta(ext("exgc_shim1.txt"))
  expect_identical(m[c("format", "sample_name", "sample_id", "acquired_raw", "instrument_name", "acq_method", "vial", "injection_no")],
                   list(format = "shimadzu_ascii", sample_name = "example_gc_1", sample_id = "example_gc_1",
                        acquired_raw = "11/15/2018 12:20:51 PM", instrument_name = "GC-2014", acq_method = "example_gc_method.gcm",
                        vial = "16", injection_no = 1L))
  expect_identical(m$acquired_utc, "2018-11-15T12:20:51")
  expect_identical(m$sequence_no, NA_integer_)
  expect_identical(m$bp_hint, NA_real_)
  m <- lcqc_file_meta(ext("exlc_shim1.txt"))
  expect_identical(m[c("acq_method", "vial", "signal_unit")], list(acq_method = "example_lc_method.lcm", vial = "6", signal_unit = "mAU"))
  m <- lcqc_file_meta(ext("synthetic_pda.lcd"))
  expect_identical(m[c("format", "sample_name", "vial", "acquired_source")],
                   list(format = "shimadzu_bin", sample_name = "Synthetic standard mix", vial = "1", acquired_source = "lcd"))
  expect_false(is.na(m$acquired_utc))
  m <- lcqc_file_meta(ext("synthetic_andi.cdf"))
  expect_identical(m[c("format", "sample_name", "signal_unit")], list(format = "andi", sample_name = "Synthetic test mix", signal_unit = "mAU"))
  m <- lcqc_file_meta(ext("exlc1.csv"))
  expect_identical(m$format, "csv")
  expect_true(all(is.na(unlist(m[c("sample_name", "sample_id", "acq_method", "vial", "bp_hint")]))))
  # a Shimadzu ASCII export with a pressure trace: its median in its unit
  d <- withr::local_tempdir()
  f <- file.path(d, "with_pressure.txt")
  x <- readLines(ext("exlc_shim1.txt"), warn = FALSE)
  writeLines(c(x, "", "[LC Status Trace(Pump A Pressure)]", "Interval(msec)\t500", "# of Points\t4", "Start Time(min)\t0.000",
               "End Time(min)\t0.025", "Intensity Units\tMPa", "Intensity Multiplier\t0.1", "R.Time (min)\tIntensity",
               "0.00000\t120", "0.00833\t121", "0.01667\t123", "0.02500\t200"), f)
  m <- lcqc_file_meta(f)
  expect_equal(m$bp_hint, 12.2)
  expect_identical(m$bp_hint_unit, "MPa")
  expect_identical(m$bp_hint_source, "LC Status Trace(Pump A Pressure)")
  expect_identical(m$sample_name, "example_lc_1")
})

test_that("fake_run() gives an lcqc_run with known results (for the batch and certificate tests)", {
  r <- fake_run("C-100", verdict = "pass")
  expect_s3_class(r, "lcqc_run")
  expect_identical(r$auto_verdict, "pass")
  expect_identical(r$ident$peak_no, 1:4)
  expect_identical(r$metadata$sample_id, "C-100")
  expect_true("unassigned_peak" %in% fake_run("C-101", impurity = TRUE)$flags)
})

test_that("performance (spec 9): lcqc_process() takes less than 3 s per synthetic test mix (median, no deconvolution)", {
  skip_on_cran()
  skip_unless_full_tests()
  secs <- vapply(1:5, function(i) {
    f <- fake_testmix(sprintf("C-%03d", 200 + i), shift = i / 200)
    lcqc_process(f, list(lcqc_version = "1.3.0"), method = eng_method(), conditions = list(bp = 150))$seconds
  }, numeric(1))
  expect_lt(stats::median(secs), 3)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Review fixes of WP2 (one regression test each)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("lcqc_settings_upgrade() is idempotent: settings it upgraded keep their plate numbers when upgraded again", {
  strip <- function(x) { attributes(x) <- attributes(x)["names"]; x }
  plates <- function(s) unlist(s$perf$tplate$method$selected)
  this <- as.character(utils::packageVersion("lcqc"))
  for (v in c("1.0.0", "1.1.1", "1.2.0")) {
    m <- jsonlite::read_json(eng_fx(paste0("method_", v, ".json")))
    u1 <- lcqc_settings_upgrade(m)
    expect_identical(u1$lcqc_version, this, info = v)
    expect_identical(strip(lcqc_settings_upgrade(u1)), strip(u1), info = v)
    expect_identical(strip(lcqc:::.lcqc_engine_settings(u1)), strip(u1), info = v)
    # (also after a trip through JSON, which drops the attributes)
    j <- jsonlite::fromJSON(jsonlite::toJSON(u1, auto_unbox = TRUE, null = "null", na = "null", digits = NA), simplifyVector = FALSE)
    expect_identical(plates(lcqc_settings_upgrade(j)), plates(u1), info = v)
    # fill = FALSE keeps the version of the file (the app's loader applies it once)
    expect_identical(lcqc_settings_upgrade(m, fill = FALSE)$lcqc_version, m$lcqc_version, info = v)
  }
  expect_true("USP" %in% plates(lcqc_settings_upgrade(lcqc_settings_upgrade(jsonlite::read_json(eng_fx("method_1.1.1.json"))))))
  d <- lcqc_settings_upgrade(list())
  expect_identical(plates(lcqc_settings_upgrade(d)), plates(d))
  expect_true("USP" %in% plates(d))
  # the documented use: lcqc_process() of upgraded settings gives what the settings themselves give, N_USP included
  f <- fake_testmix("C-020")
  st <- c("detect", "integ", "tplate")
  a <- lcqc_process(f, list(), steps = st)
  b <- lcqc_process(f, d, steps = st)
  expect_identical(b$results_digest, a$results_digest)
  expect_true("N_USP" %in% b$summary$results$metric)
})

test_that("a blank given as a data frame is saved with the run and replayed with it", {
  d <- withr::local_tempdir()
  bl <- data.frame(Time = seq(0, 12, by = 0.01), Signal = withr::with_seed(2, stats::rnorm(1201, sd = 0.2)))
  path <- file.path(d, "blank.csv")
  utils::write.csv(bl, path, row.names = FALSE)
  f <- fake_testmix("C-021")
  st <- c("detect", "integ")
  run_df <- lcqc_process(f, list(), blank = bl, steps = st)
  expect_identical(run_df$blank$type, "data.frame")
  expect_identical(run_df$results_digest, lcqc_process(f, list(), blank = path, steps = st)$results_digest)
  out <- file.path(d, "C-021.lcqc")
  lcqc_run_write(run_df, out)
  ct <- lcqc_analysis_file_read(out)$content
  expect_identical(vapply(ct$raw_files, `[[`, "", "role"), c("chromatogram", "blank"))
  expect_identical(vapply(ct$raw_files, `[[`, "", "type"), c("file", "data.frame"))
  expect_identical(unserialize(ct$raw_files[[2]]$bytes), bl)
  rp <- lcqc_run_replay(out)
  expect_true(rp$same)
  expect_identical(rp$run$blank$type, "data.frame")
  expect_identical(rp$run$blank$sha256, run_df$blank$sha256)
  # (without the blank the run differs: the replay did use it)
  expect_false(identical(lcqc_process(f, list(), steps = st)$results_digest, run_df$results_digest))
})

test_that("nothing is printed when the blank is a Shimadzu file (read_chrom()'s progress is captured)", {
  ext <- function(f) system.file("extdata", f, package = "lcqc")
  run <- expect_silent(lcqc_process(ext("exlc_shim2.txt"), list(), blank = ext("exlc_shim3.txt"), steps = "detect"))
  expect_false("error:detect" %in% run$flags)
  expect_false(is.null(run$outputs$detect))
})

test_that("deconvolution: 'all' together with other models or optimisers is dropped, as tab 6's selects drop it", {
  expect_identical(lcqc:::.lcqc_dconv_choice(c("all", "gs")), "gs")
  expect_identical(lcqc:::.lcqc_dconv_choice(c("egh", "all", "etg")), c("egh", "etg"))
  expect_identical(lcqc:::.lcqc_dconv_choice("all"), "all")
  expect_identical(lcqc:::.lcqc_dconv_choice(c("gs", "emg")), c("gs", "emg"))
  expect_null(lcqc:::.lcqc_dconv_choice(NULL))
  done <- 0L
  for (nm in eng_cases) {
    k <- eng_case(nm)
    ctx <- list(chrom = k$fx$chrom, prev = list(detect = k$fx$detect))
    s <- lcqc:::.lcqc_path_set(k$s, c("dconv", "method", "selected"), list("all", "gs"))
    s <- lcqc:::.lcqc_path_set(s, c("dconv", "optmet", "selected"), list("all", "Nelder-Mead"))
    a <- lcqc_step_args(s, "dconv", ctx)
    if (is.null(a$fun)) next
    done <- done + 1L
    expect_identical(a$args$method, "gs", info = nm)
    expect_identical(a$args$optmet, "Nelder-Mead", info = nm)
  }
  expect_gt(done, 0L)
})

test_that("lcqc_process() refuses arguments it cannot use with class lcqc_process_args; 'read' may be named among the steps", {
  f <- fake_testmix("C-022")
  expect_identical(expect_error(lcqc_process(tempfile(), list()), class = "lcqc_process_args")$arg, "file")
  expect_identical(expect_error(lcqc_process(f, "not a list"), class = "lcqc_process_args")$arg, "settings")
  expect_identical(expect_error(lcqc_process(f, list(), column = 1), class = "lcqc_process_args")$arg, "column")
  expect_identical(expect_error(lcqc_process(f, list(), conditions = "x"), class = "lcqc_process_args")$arg, "conditions")
  expect_identical(expect_error(lcqc_process(f, list(), blank = 1), class = "lcqc_process_args")$arg, "blank")
  expect_identical(expect_error(lcqc_process(f, list(), method = "x"), class = "lcqc_process_args")$arg, "method")
  e <- expect_error(lcqc_process(f, list(), steps = "read,nonsense"), "Unknown step(s): nonsense. Steps: baseline", fixed = TRUE,
                    class = "lcqc_process_args")
  expect_identical(e$arg, "steps")
  run <- lcqc_process(f, list(), steps = c("read", "detect"))
  expect_identical(run$steps, c("read", "baseline", "smooth", "detect"))
})

test_that("the engine leaves the caller's random-number state as it was (deconvolution runs in this process)", {
  withr::local_seed(42)
  before <- get(".Random.seed", envir = globalenv())
  x <- lcqc:::.lcqc_run_keep_seed(function() stats::runif(10))
  expect_length(x, 10)
  expect_identical(get(".Random.seed", envir = globalenv()), before)
})

test_that("the engine's code is ASCII (R CMD check); the Russian unit words and 'nm' still count", {
  rus <- function(...) intToUtf8(c(...))
  expect_identical(lcqc:::.lcqc_time_unit_hint(paste0("Time (", rus(0x0441, 0x0435, 0x043a), ")")), "s")
  expect_identical(lcqc:::.lcqc_time_unit_hint(paste0("T ", rus(0x043c, 0x0438, 0x043d, 0x0443, 0x0442, 0x044b))), "min")
  expect_identical(lcqc:::.lcqc_num_list(paste0("254 ", rus(0x043d, 0x043c), ", 280")), c(254, 280))
  src <- test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "package sources not found")
  for (f in c("engine.R", "engine_args.R", "settings_upgrade.R", "read_csv.R")) {
    b <- readBin(file.path(src, f), "raw", file.size(file.path(src, f)))
    expect_false(any(as.integer(b) > 127L), info = f)
  }
})
