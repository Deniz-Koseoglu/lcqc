#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#HEADLESS ENGINE: FROM METHOD SETTINGS TO chrom_* ARGUMENTS (design/phase3_certificates_spec.md 3.1, WP2 stage B).
#One builder per processing step reproduces the argument list that the app's tab passes to its chrom_* call, from the
#method settings alone (after lcqc_settings_upgrade()) and a context (the file, the outputs of the earlier steps, the
#named-peak identification, the column and the run conditions). The rules are those of the engine inventory
#(design/phase3_engine_inventory.md, sections 1-8) with the decisions of its section 15: what the app does in a fresh
#session in which the method was applied before the file was loaded, with no peak exclusions and no hand-edited peak
#lists, each Apply pressed once in order. The tabs keep their own code in 1.4.0 (no tab refactor); the argument
#fixtures captured from the tab code (tests/testthat/fixtures/engine/) and the equivalence test keep the two equal.
#Pure functions, except that the read step looks at the file (its kind and chromatogram mode) and that
#.lcqc_engine_read() reads it.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The steps in their fixed order
.lcqc_engine_steps <- c("read", "baseline", "smooth", "detect", "integ", "dconv", "psym", "tplate", "res", "pv",
                        "retf", "sepf", "addmets", "visc")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Settings values as the app's inputs hold them
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A setting by its path (names), unlisted (JSON arrays are read as lists)
.es <- function(s, ...) unlist(.lcqc_path_get(s, c(...)), use.names = FALSE)
#A number box: what the box gives after updateNumericInput(value = x): a number, NA when blank, empty or not a number
.es_num <- function(s, ...) {
  x <- .es(s, ...)
  if (!length(x)) return(NA_real_)
  suppressWarnings(as.numeric(x[1]))
}
#A checkbox
.es_lgl <- function(s, ...) isTRUE(as.logical(.es(s, ...))[1])
#A select (one value; NULL when nothing is selected)
.es_chr <- function(s, ...) {
  x <- as.character(.es(s, ...))
  if (length(x)) x[1] else NULL
}
#A select of several values (NULL when nothing is selected, as Shiny gives it)
.es_chrs <- function(s, ...) {
  x <- as.character(.es(s, ...))
  if (length(x)) x else NULL
}
#A blank number box of the app (Shiny NULL or NA)
.es_missing <- function(x) is.null(x) || length(x) != 1 || is.na(x)

#Stop the run at a step (class lcqc_engine_step, with $step and $code): a setting out of range (the app refuses the
#button), a file without the chromatogram the method names, a blank that cannot be read.
.lcqc_engine_stop <- function(step, code, message, ...) {
  .lcqc_abort("lcqc_engine_step", paste0(step, ": ", message), step = step, code = code, ...)
}

#The range check of the app's number boxes (utils/range_badges.R register_range_check()): a blank box is invalid
#unless 'allow_na'; a bound of 1 or more is rounded outwards (floor of the minimum, ceiling of the maximum), a smaller
#one kept; a bound that is NA (data not known yet) is no check. With 'each' (boxes with a guide range) each bound is a
#limit on its own, otherwise both are needed for a check.
.lcqc_engine_range <- function(step, label, v, lo, hi, allow_na = FALSE, each = FALSE, blank_refuse = FALSE) {
  #(tab 8: a blank box is a refusal, R8 of the inventory: the caller refuses the step)
  if (blank_refuse && .es_missing(v)) return(invisible(FALSE))
  rb <- function(b, f) if (is.null(b) || is.na(b) || abs(b) < 1) b else f(b)
  ok <- if (.es_missing(v)) {
    isTRUE(allow_na)
  } else {
    lo <- rb(lo, floor)
    hi <- rb(hi, ceiling)
    if (each) (is.null(lo) || is.na(lo) || v >= lo) && (is.null(hi) || is.na(hi) || v <= hi)
    else if (is.null(lo) || is.na(lo) || is.null(hi) || is.na(hi)) TRUE
    else v >= lo && v <= hi
  }
  if (!isTRUE(ok)) {
    .lcqc_engine_stop(step, "range", sprintf("the setting '%s' is %s (allowed: %s to %s)", label,
                                             if (.es_missing(v)) "blank" else format(v), format(lo), format(hi)),
                      setting = label)
  }
  invisible(TRUE)
}

#The app's parse_peak_indices() (utils/helper.R): "1,2,5:7" -> integers (sorted, once each, except with keep_order),
#"all" -> "all", "" -> integer(0); an index out of 1..max_peaks is an error.
.lcqc_peak_indices <- function(text, max_peaks, keep_order = FALSE) {
  if (is.null(text) || trimws(text) == "") return(integer(0))
  text <- tolower(gsub("\\s+", "", text))
  if (text == "all") return("all")
  idx <- integer(0)
  for (part in unlist(strsplit(text, ","))) {
    if (grepl("^\\d+:\\d+$", part)) {
      r <- as.integer(strsplit(part, ":")[[1]])
      idx <- c(idx, seq(r[1], r[2]))
    } else if (grepl("^\\d+$", part)) {
      idx <- c(idx, as.integer(part))
    } else {
      stop("Invalid format: '", part, "'. Use numbers and ranges (e.g., 1,2,5:7) or 'all'", call. = FALSE)
    }
  }
  if (!keep_order) idx <- sort(unique(idx))
  if (any(idx < 1 | idx > max_peaks)) stop("Peak indices out of range: ", paste(idx[idx < 1 | idx > max_peaks], collapse = ", "), call. = FALSE)
  idx
}

#A typed list of numbers ("254, 280 330", "m/z 93; 136") as the app's parse_num_list() (utils/lcqc_adapter.R) reads
#it: numbers, once each, or NULL.
.lcqc_num_list <- function(txt) {
  if (is.null(txt) || length(txt) != 1 || is.na(txt) || !nzchar(trimws(txt))) return(NULL)
  #(\u043d\u043c: "nm" in Russian; code is ASCII, R CMD check)
  s <- gsub("m\\s*/?\\s*z|nm|\u043d\u043c", " ", txt, ignore.case = TRUE)
  tok <- unlist(strsplit(trimws(s), "[,;[:space:]]+"))
  v <- suppressWarnings(as.numeric(tok[nzchar(tok)]))
  v <- v[is.finite(v)]
  if (length(v)) unique(v) else NULL
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#read (tab 1; inventory 1, 15.2, 15.4)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The unit a CSV time column's name gives ("Time (s)", "RT_sec", "Zaman (dk)", ...): "s", "min" or NULL. The name is
#split into words of letters, so an 's' inside a word does not count. (Tab 1 csv_time_unit_hint().)
.lcqc_time_unit_hint <- function(nm) {
  if (!is.character(nm) || length(nm) != 1 || is.na(nm) || !nzchar(nm)) return(NULL)
  words <- tolower(strsplit(enc2utf8(nm), "[^\\p{L}]+", perl = TRUE)[[1]])
  #(the Russian words as \u escapes: code is ASCII, R CMD check)
  s_words <- c("s", "sec", "secs", "second", "seconds", "sn", "saniye",
               "\u0441", "\u0441\u0435\u043a", "\u0441\u0435\u043a\u0443\u043d\u0434",
               "\u0441\u0435\u043a\u0443\u043d\u0434\u044b", "\u0441\u0435\u043a\u0443\u043d\u0434\u0430")
  min_words <- c("min", "mins", "minute", "minutes", "dk", "dakika",
                 "\u043c\u0438\u043d", "\u043c\u0438\u043d\u0443\u0442",
                 "\u043c\u0438\u043d\u0443\u0442\u044b", "\u043c\u0438\u043d\u0443\u0442\u0430")
  if (any(words %in% s_words)) return("s")
  if (any(words %in% min_words)) return("min")
  NULL
}

#The time and signal columns a CSV table starts with (tab 1 csv_default_cols()): time = the first name like
#time/retention/rt, else the first column; signal = among the other numeric columns the first named like a signal,
#else the first that varies, else the first numeric one.
.lcqc_csv_default_cols <- function(cols, time = NULL, df = NULL) {
  if (!length(cols)) return(c(time = "", intensity = ""))
  if (is.null(time)) {
    t_hit <- grep("time|retention|^rt$", cols, ignore.case = TRUE)
    time <- if (length(t_hit)) cols[t_hit[1]] else cols[1]
  }
  others <- setdiff(cols, time)
  if (is.data.frame(df)) {
    num <- others[vapply(others, function(k) is.numeric(df[[k]]), logical(1))]
    varies <- num[vapply(num, function(k) length(unique(stats::na.omit(df[[k]]))) > 1, logical(1))]
    s_hit <- grep("signal|intens|absorb|abund|response|mau|\\bmv\\b|\\buv\\b|counts", num, ignore.case = TRUE, perl = TRUE)
    pick <- if (length(s_hit)) num[s_hit[1]] else if (length(varies)) varies[1] else if (length(num)) num[1] else NULL
    if (!is.null(pick)) return(c(time = time, intensity = pick))
  }
  s_hit <- grep("signal|intens", others, ignore.case = TRUE)
  c(time = time, intensity = if (length(s_hit)) others[s_hit[1]] else if (length(others)) others[1] else time)
}

#The RT window of the settings: c(lower, upper), NA for a side not set
.lcqc_engine_rt_window <- function(s, csv) {
  pre <- if (csv) "csv_trange_" else "shim_trange_"
  c(.es_num(s, "dimp", paste0(pre, "lower"), "value"), .es_num(s, "dimp", paste0(pre, "upper"), "value"))
}

.lcqc_args_read <- function(s, ctx) {
  file <- ctx$file
  if (is.null(file) || !is.character(file) || length(file) != 1 || !file.exists(file)) {
    .lcqc_engine_stop("read", "file", "no file (ctx$file) to read")
  }
  fmt <- tryCatch(chrom_format(file), error = function(e) NA_character_)
  notes <- character(0)
  sel <- list(chromatogram = .es_chr(s, "dimp", "chromatogram", "selected") %||% "",
              time_col = .es_chr(s, "dimp", "time_col", "selected") %||% "",
              signal_col = .es_chr(s, "dimp", "signal_col", "selected") %||% "")
  if (isTRUE(fmt %in% c("shimadzu_ascii", "shimadzu_bin", "andi"))) {
    win <- .lcqc_engine_rt_window(s, csv = FALSE)
    mz <- .lcqc_num_list(.es_chr(s, "dimp", "ms_mz", "value") %||% "")
    if (identical(fmt, "andi")) {
      fun <- "read_andi"
      args <- list(file = file, ptable = .es_lgl(s, "dimp", "ptable", "value"), metadata = .es_lgl(s, "dimp", "metadata", "value"),
                   fix_names = .es_lgl(s, "dimp", "fix_names", "value"), trange = NA, mz = mz)
    } else if (identical(fmt, "shimadzu_bin")) {
      wl <- .lcqc_num_list(.es_chr(s, "dimp", "pda_wavelengths", "value") %||% "")
      fun <- "read_shim_bin"
      args <- list(file = file, ptable = .es_lgl(s, "dimp", "ptable", "value"), pnames = .es_lgl(s, "dimp", "pnames", "value"),
                   metadata = .es_lgl(s, "dimp", "metadata", "value"), wavelengths = if (length(wl)) wl else "method",
                   mz = mz, fix_names = .es_lgl(s, "dimp", "fix_names", "value"), trange = NA, pda = FALSE)
    } else {
      det <- .lcqc_detect_mode(file)
      mode <- det %||% .es_chr(s, "dimp", "mode", "selected")
      if (!is.null(det)) notes <- c(notes, paste0("chromatogram mode from the file: ", det))
      fun <- "read_shim"
      args <- list(file = file, ptable = .es_lgl(s, "dimp", "ptable", "value"), simtable = .es_lgl(s, "dimp", "simtable", "value"),
                   pnames = .es_lgl(s, "dimp", "pnames", "value"), pcas = .es_lgl(s, "dimp", "pcas", "value"),
                   metadata = .es_lgl(s, "dimp", "metadata", "value"), mode = mode, sep = .es_chr(s, "dimp", "sep", "selected"),
                   decsep = .es_chr(s, "dimp", "decsep", "selected"), fix_names = .es_lgl(s, "dimp", "fix_names", "value"),
                   fil_cols = .es_lgl(s, "dimp", "fil_cols", "value"), trange = NA)
    }
    return(list(fun = fun, args = args, notes = notes, refused = NULL, format = fmt, rt_window = win, select = sel))
  }
  #CSV (the reader is chosen from the file, not from dimp$dataSource)
  args <- list(file_path = file, header = .es_lgl(s, "dimp", "csvHeader", "value"), sep = .es_chr(s, "dimp", "csvSep", "selected"),
               dec = .es_chr(s, "dimp", "csvDecsep", "selected"))
  if (!is.null(ctx$name)) args$name <- ctx$name
  list(fun = "lcqc_read_csv", args = args, notes = notes, refused = NULL, format = "csv",
       rt_window = .lcqc_engine_rt_window(s, csv = TRUE), select = sel,
       time_unit = .es_chr(s, "dimp", "csvTimeUnit", "selected") %||% "min")
}

#The full retention-time range over all chromatograms of an instrument file, widened to 3 decimals (tab 1
#shim_full_range())
.lcqc_engine_full_range <- function(d) {
  if (is.null(d) || !is.list(d$chromatogram)) return(c(NA_real_, NA_real_))
  tv <- unlist(lapply(d$chromatogram, function(x) {
    if (!is.data.frame(x) || !nrow(x)) return(NULL)
    tc <- grep("time", colnames(x), ignore.case = TRUE)[1]
    suppressWarnings(as.numeric(x[[if (is.na(tc)) 1 else tc]]))
  }))
  tv <- tv[is.finite(tv)]
  if (!length(tv)) return(c(NA_real_, NA_real_))
  c(floor(min(tv) * 1000) / 1000, ceiling(max(tv) * 1000) / 1000)
}

#Reads the file of a read step (lcqc_step_args(, "read")) and picks the chromatogram passed on, as tab 1 does: the
#instrument file read whole, then again with the RT window only when the window cuts it (binary files: read with the
#window directly); the chromatogram and columns of the settings ("" = the app's rule: the first chromatogram, the
#columns chosen by their names); CSV times in seconds divided by 60 (the unit from the time column's name when it gives
#one, else the setting), then the RT window by base-R subsetting. Returns list(chrom = the data frame passed on (time
#and signal first, the other columns kept), raw = the reader's result, calls = the reader calls made (list(fun, args)),
#used = list(chromatogram, time_col, signal_col, time_unit)). A chromatogram or column the settings name that the file
#lacks, or data that are not a chromatogram, stop with lcqc_engine_step (step 'read').
.lcqc_engine_read <- function(sa) {
  call <- function(fun, args) {
    f <- switch(fun, read_shim = read_shim, read_andi = read_andi, read_shim_bin = read_shim_bin, lcqc_read_csv = lcqc_read_csv)
    calls[[length(calls) + 1L]] <<- list(fun = fun, args = args)
    do.call(f, args)
  }
  calls <- list()
  win <- sa$rt_window
  sel <- sa$select
  if (!identical(sa$format, "csv")) {
    lo <- if (is.na(win[1])) -Inf else win[1]
    hi <- if (is.na(win[2])) Inf else win[2]
    if (identical(sa$fun, "read_shim_bin")) {
      args <- sa$args
      if (!all(is.na(win))) args$trange <- c(lo, hi)
      raw <- call(sa$fun, args)
    } else {
      raw <- call(sa$fun, sa$args)
      full <- .lcqc_engine_full_range(raw)
      if (!all(is.na(win)) && !(!anyNA(full) && lo <= full[1] && hi >= full[2])) {
        args <- sa$args
        args$trange <- c(lo, hi)
        raw <- call(sa$fun, args)
      }
    }
    chs <- if (is.list(raw$chromatogram) && !is.data.frame(raw$chromatogram)) raw$chromatogram else NULL
    if (!length(chs)) .lcqc_engine_stop("read", "no_chromatogram", "the file holds no chromatogram")
    nm <- if (nzchar(sel$chromatogram)) sel$chromatogram else names(chs)[1]
    if (!nm %in% names(chs)) {
      .lcqc_engine_stop("read", "chromatogram", sprintf("the file has no chromatogram '%s' (it has: %s)", nm,
                                                        paste(names(chs), collapse = ", ")), name = nm)
    }
    d <- chs[[nm]]
    cols <- names(d)
    tcol <- if (nzchar(sel$time_col)) sel$time_col else {
      g <- grep("time", cols, ignore.case = TRUE, value = TRUE)[1]
      if (!is.na(g)) g else if (length(cols)) cols[1] else ""
    }
    avail <- setdiff(cols, tcol)
    scol <- if (nzchar(sel$signal_col)) sel$signal_col else {
      g <- grep("intensity", avail, ignore.case = TRUE, value = TRUE)[1]
      if (!is.na(g)) g else if (length(avail)) avail[1] else ""
    }
    unit <- NA_character_
  } else {
    raw <- call(sa$fun, sa$args)
    nm <- NA_character_
    cols <- names(raw)
    def <- .lcqc_csv_default_cols(cols, df = raw)
    tcol <- if (nzchar(sel$time_col)) sel$time_col else def[["time"]]
    scol <- if (nzchar(sel$signal_col)) sel$signal_col
            else if (identical(tcol, def[["time"]])) def[["intensity"]]
            else .lcqc_csv_default_cols(cols, time = tcol, df = raw)[["intensity"]]
    unit <- .lcqc_time_unit_hint(tcol) %||% sa$time_unit
    d <- raw
    if (identical(unit, "s") && tcol %in% names(d) && is.numeric(d[[tcol]])) d[[tcol]] <- d[[tcol]] / 60
    if (!all(is.na(win)) && tcol %in% names(d)) {
      lo <- if (is.na(win[1])) -Inf else win[1]
      hi <- if (is.na(win[2])) Inf else win[2]
      d <- d[d[[tcol]] >= lo & d[[tcol]] <= hi, ]
    }
  }
  for (k in c(tcol, scol)) {
    if (!k %in% names(d)) .lcqc_engine_stop("read", "column", sprintf("the chromatogram has no column '%s'", k), name = k)
  }
  if (identical(sa$format, "csv")) {
    txt <- c(tcol, scol)[!vapply(c(tcol, scol), function(k) is.numeric(d[[k]]), logical(1))]
    if (length(txt)) .lcqc_engine_stop("read", "column", sprintf("the column '%s' does not hold numbers", txt[1]), name = txt[1])
  }
  if (!is.data.frame(d) || !nrow(d) || ncol(d) < 2) .lcqc_engine_stop("read", "no_data", "no data points to process")
  cols <- c(tcol, scol)
  if (cols[1] != cols[2] && !identical(cols, names(d)[1:2])) d <- d[, c(cols, setdiff(names(d), cols)), drop = FALSE]
  list(chrom = d, raw = raw, calls = calls, used = list(chromatogram = nm, time_col = tcol, signal_col = scol, time_unit = unit))
}

#The blank injection for the S/N of detection (inventory 15.3 R11, the app's blank_pick()): read with read_chrom()'s
#defaults (no RT window, no time unit, no reader options); its chromatogram named like the sample's (instrument
#samples) else its first; the sample's CSV time and signal columns when the sample is a CSV file and the blank has
#both, else its first two columns; rows that are not numbers dropped. 'used': .lcqc_engine_read()$used of the sample,
#and 'csv': whether the sample is a CSV file. Fewer than 10 points, or a file that cannot be read: lcqc_engine_step
#(step 'detect').
.lcqc_engine_blank <- function(file, used = list(), csv = FALSE) {
  #(read_chrom() writes its progress with cat(): captured, as nothing of a run is printed)
  rd <- NULL
  err <- tryCatch({
    utils::capture.output(rd <- suppressMessages(suppressWarnings(read_chrom(file))))
    NULL
  }, error = function(e) e)
  if (inherits(err, "error")) rd <- err
  if (inherits(rd, "error")) .lcqc_engine_stop("detect", "blank", paste("the blank injection could not be read:", conditionMessage(rd)))
  ch <- rd$chromatogram
  if (is.data.frame(ch)) ch <- list(Chromatogram = ch)
  if (!is.list(ch) || !length(ch)) .lcqc_engine_stop("detect", "blank", "the blank injection holds no chromatogram")
  want <- if (!csv) used$chromatogram else NULL
  nm <- if (length(want) == 1 && !is.na(want) && want %in% names(ch)) want else names(ch)[1]
  d <- ch[[nm]]
  cols <- if (csv) c(used$time_col, used$signal_col) else NULL
  d <- if (length(cols) == 2 && all(nzchar(cols)) && all(cols %in% names(d))) d[, cols] else d[, 1:2]
  d <- d[is.finite(suppressWarnings(as.numeric(d[[1]]))) & is.finite(suppressWarnings(as.numeric(d[[2]]))), , drop = FALSE]
  if (nrow(d) < 10) .lcqc_engine_stop("detect", "blank", "the blank injection holds fewer than 10 data points")
  data.frame(Time = as.numeric(d[[1]]), Signal = as.numeric(d[[2]]))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#baseline (tab 2) and smooth (tab 3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The baseline method and its parameters as tab 2 applies them (T2:478-491): list(method, params), the parameters in
#the app's order, each as its box gives it.
.lcqc_engine_bline <- function(s) {
  method <- .es_chr(s, "bline", "method", "selected") %||% "None"
  n <- function(k) .es_num(s, "bline", method, k)
  l <- function(k) .es_lgl(s, "bline", method, k)
  params <- switch(method,
                   als = list(lambda = n("lambda"), p = n("p"), prec = n("prec"), maxit = n("maxit"), rm_neg = l("rm_neg")),
                   chang = list(threshold = n("threshold"), alpha = n("alpha"), bfrac = n("bfrac"), segments = n("segments"),
                                sig_window = n("sig_window"), fit = .es_chr(s, "bline", "chang", "fit"), rm_neg = l("rm_neg")),
                   isrea = list(eta = n("eta"), maxit = n("maxit"), rm_neg = l("rm_neg")),
                   poly = list(deg = n("deg"), prec = n("prec"), maxit = n("maxit"), rm_neg = l("rm_neg")),
                   NULL)
  list(method = method, params = params)
}

.lcqc_args_baseline <- function(s, ctx) {
  chrom <- ctx$chrom
  if (!is.data.frame(chrom)) .lcqc_engine_stop("baseline", "input", "no chromatogram (ctx$chrom)")
  b <- .lcqc_engine_bline(s)
  if (identical(b$method, "None")) return(list(fun = NULL, args = list(), notes = "no baseline correction", refused = NULL, applied = b))
  if (!b$method %in% c("als", "chang", "isrea", "poly")) .lcqc_engine_stop("baseline", "method", paste("unknown baseline method", b$method))
  p <- b$params
  n10 <- floor(nrow(chrom) / 10)
  rng <- switch(b$method,
                als = list(lambda = c(0, 12), p = c(0.001, 0.999), prec = c(1e-12, 1), maxit = c(1, 10000)),
                chang = list(threshold = c(0, 1), alpha = c(0, 1), bfrac = c(0.01, 1), segments = c(2, n10), sig_window = c(1, n10)),
                isrea = list(eta = c(0.1, 10), maxit = c(1, 10000)),
                poly = list(deg = c(1, 12), prec = c(1e-8, 1), maxit = c(1, 10000)))
  for (k in names(rng)) .lcqc_engine_range("baseline", paste0(b$method, "_", k), p[[k]], rng[[k]][1], rng[[k]][2])
  list(fun = paste0("bline_", b$method), args = c(list(input = chrom[[2]]), p), notes = character(0), refused = NULL, applied = b)
}

#The smoothing settings as tab 3 applies them (T3:367-374), the ones Peak Detection takes (sync$smoothing$params)
.lcqc_engine_smooth_params <- function(s) {
  is_auto <- .es_lgl(s, "smooth", "autosmooth")
  sp <- .es_num(s, "smooth", "start_smooth", "pts")
  spa <- .es_num(s, "smooth", "start_smooth", "passes")
  list(signal_method = .es_chr(s, "smooth", "signal_method"), deriv_method = .es_chr(s, "smooth", "deriv_method"),
       is_auto = is_auto,
       ma_pts = if (is_auto) sp else .es_num(s, "smooth", "smoothing_pts", "value"),
       ma_passes = if (is_auto) spa else .es_num(s, "smooth", "smoothing_passes", "value"))
}

.lcqc_args_smooth <- function(s, ctx) {
  sm <- .lcqc_engine_smooth_params(s)
  cd <- ctx$prev$baseline
  if (is.null(cd) && is.data.frame(ctx$chrom)) {
    cd <- data.frame(Time = ctx$chrom[[1]], Original_Signal = ctx$chrom[[2]], Corrected_Signal = ctx$chrom[[2]],
                     Baseline = rep(0, nrow(ctx$chrom)))
  }
  if (!is.data.frame(cd)) .lcqc_engine_stop("smooth", "input", "no baseline-corrected data (ctx$prev$baseline)")
  signal <- sm$signal_method
  if (identical(signal, "None")) {
    return(list(fun = NULL, args = list(), notes = "signal smoothing None: no call", refused = NULL, applied = sm))
  }
  n2 <- floor(nrow(cd) / 2)
  if (sm$is_auto) {
    .lcqc_engine_range("smooth", "start_smooth_pts", sm$ma_pts, 3, n2)
    .lcqc_engine_range("smooth", "start_smooth_passes", sm$ma_passes, 1, 10)
  } else {
    .lcqc_engine_range("smooth", "smoothing_pts", sm$ma_pts, 3, n2)
    .lcqc_engine_range("smooth", "smoothing_passes", sm$ma_passes, 1, 10)
  }
  if (isTRUE(sm$deriv_method %in% c("sg_quad", "sg_quart"))) {
    .lcqc_engine_stop("smooth", "deriv_sg", "Savitzky-Golay smoothing is not supported for derivatives")
  }
  width <- NULL
  if (sm$is_auto) {
    to_cw <- function(m) if (identical(m, "None")) "none" else m
    width <- list(fun = "chrom_width",
                  args = list(rtime = cd$Time, sig = cd$Corrected_Signal, start_smooth = c(sm$ma_pts, sm$ma_passes),
                              bcorr = "none", bpars = "default", ampfrac = 0.05,
                              smooth_method = c(to_cw(signal), to_cw(sm$deriv_method))))
  }
  #(with the automatic estimate, pts and passes are those chrom_width() returns: "auto" here)
  list(fun = "chrom_smooth",
       args = list(x = cd$Corrected_Signal, method = signal,
                   pts = if (sm$is_auto) "auto" else .es_num(s, "smooth", "smoothing_pts", "value"),
                   passes = if (sm$is_auto) "auto" else .es_num(s, "smooth", "smoothing_passes", "value")),
       width = width, notes = character(0), refused = NULL, applied = sm)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#detect (tab 4)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The z-score settings of chrom_detect() from the lag (% of the points), threshold and influence boxes: 3 x 3 runs
#around the lag and the threshold; blank boxes take 1 %, 3, 0. (Tab 4 detect_zscore_pars().)
.lcqc_zscore_pars <- function(lag = 1, thres = 3, sens = 0) {
  num <- function(v, def) { v <- suppressWarnings(as.numeric(v)); if (length(v) != 1 || !is.finite(v)) def else v }
  lag <- num(lag, 1) / 100
  thres <- num(thres, 3)
  list(seq(lag * 0.8, lag * 1.2, length.out = 3), seq(thres * 0.8, thres * 1.2, length.out = 3), c(0.02, 0.005), num(sens, 0))
}

#Peak filters of chrom_detect() from the four boxes: blank, not a number or <= 0 -> NA (not filtered). (The app's
#detect_rej_param().)
.lcqc_rej_param <- function(wd = NA, pa = NA, sn = NA, ht = NA) {
  val <- function(v) {
    v <- suppressWarnings(as.numeric(v))
    if (length(v) != 1 || !is.finite(v) || v <= 0) NA_real_ else v
  }
  c(wd = val(wd), pa = val(pa), sn = val(sn), ht = val(ht))
}

#The detection settings that depend on the mode (tab 4 detect_mode_params()): Manual takes the method's settings,
#Target the installed default settings (inventory 15.3 R2), with the target number of peaks.
.lcqc_detect_mode_params <- function(s, defaults = .lcqc_default_settings()) {
  pd <- defaults$pdet
  zs_def <- pd$amp_thres_pars$zscore
  if (identical(.es_chr(s, "pdet", "mode", "selected"), "target")) {
    amp <- as.character(unlist(pd$amp_thres_method$selected))
    if (!length(amp)) amp <- "zscore"
    return(list(
      amp_thres = amp,
      ampfrac = if (any(c("quant", "diff") %in% amp)) as.numeric(pd$ampfrac$value %||% 5) else 0.05,
      sens = as.numeric(c(pd$sens_fd$value %||% 2, pd$sens_sd$value %||% 1, if ("zscore" %in% amp) pd$sens_amp$value %||% 3 else 3)),
      det_bunch = !isFALSE(pd$det_bunch$value),
      der_thres = c(pd$der_thres_method1$selected %||% "ncore", pd$der_thres_method2$selected %||% "iqr"),
      zscore_pars = .lcqc_zscore_pars(zs_def$lag$value, zs_def$thres$value, zs_def$sens$value),
      rej = c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_),
      rej_logic = c(pd$rej_logic$pre$selected %||% "OR", pd$rej_logic$post$selected %||% "OR"),
      npeaks = suppressWarnings(as.integer(.es_num(s, "pdet", "target_n", "value"))),
      npeaks_by = if (identical(.es_chr(s, "pdet", "target_by", "selected"), "height")) "height" else "area",
      tp_escalate = TRUE))
  }
  manual_amp <- .es_lgl(s, "pdet", "amp_thres_manual", "value")
  meth <- .es_chrs(s, "pdet", "amp_thres_method", "selected")
  amp <- if (manual_amp) .es_num(s, "pdet", "amp_manual", "value") else meth
  #(the amplitude fraction box is always there, so the quant/diff boxes of the settings are never read: R3)
  ampfrac <- if (!manual_amp && any(c("quant", "diff") %in% meth)) .es_num(s, "pdet", "ampfrac", "value") else 0.05
  zs <- if (!manual_amp && "zscore" %in% meth) {
    .lcqc_zscore_pars(.es_num(s, "pdet", "amp_thres_pars", "zscore", "lag", "value"),
                      .es_num(s, "pdet", "amp_thres_pars", "zscore", "thres", "value"),
                      .es_num(s, "pdet", "amp_thres_pars", "zscore", "sens", "value"))
  } else {
    .lcqc_zscore_pars(zs_def$lag$value, zs_def$thres$value, zs_def$sens$value)
  }
  list(amp_thres = amp,
       ampfrac = ampfrac,
       sens = c(.es_num(s, "pdet", "sens_fd", "value"), .es_num(s, "pdet", "sens_sd", "value"),
                if (!manual_amp && "zscore" %in% meth) .es_num(s, "pdet", "sens_amp", "value") else 3),
       det_bunch = .es_lgl(s, "pdet", "det_bunch", "value"),
       der_thres = c(.es_chr(s, "pdet", "der_thres_method1", "selected"), .es_chr(s, "pdet", "der_thres_method2", "selected")),
       zscore_pars = zs,
       rej = .lcqc_rej_param(wd = .es_num(s, "pdet", "rej", "wd", "value"), pa = .es_num(s, "pdet", "rej", "pa", "value"),
                             sn = .es_num(s, "pdet", "rej", "sn", "value"), ht = .es_num(s, "pdet", "rej", "ht", "value")),
       rej_logic = c(.es_chr(s, "pdet", "rej_logic", "pre", "selected"), .es_chr(s, "pdet", "rej_logic", "post", "selected")),
       npeaks = NA)
}

.lcqc_args_detect <- function(s, ctx, defaults = .lcqc_default_settings()) {
  chrom <- ctx$chrom
  if (!is.data.frame(chrom) || ncol(chrom) < 2) .lcqc_engine_stop("detect", "input", "no chromatogram (ctx$chrom)")
  target <- identical(.es_chr(s, "pdet", "mode", "selected"), "target")
  #Range checks of the boxes the mode uses (T4:945-990)
  n <- function(...) .es_num(s, "pdet", ...)
  rg <- function(label, v, lo, hi, allow_na = FALSE, each = FALSE) .lcqc_engine_range("detect", label, v, lo, hi, allow_na, each)
  rg("mpts_signal", n("mpts", "signal", "value"), 1, 20); rg("mpts_deriv", n("mpts", "deriv", "value"), 1, 20)
  rg("apex_pars_liftoff", n("apex_pars", "liftoff", "value"), 0, 50); rg("apex_pars_touchdown", n("apex_pars", "touchdown", "value"), 0, 50)
  rg("crosspts_signal", n("crosspts", "signal", "value"), 1, 20); rg("crosspts_deriv", n("crosspts", "deriv", "value"), 1, 20)
  if (.es_lgl(s, "pdet", "enable_fast_chrom", "value") && isFALSE(as.logical(.es(s, "pdet", "fast_chrom_auto", "value"))[1])) {
    rg("fast_chrom_critical_width", n("fast_chrom_critical_width", "value"), 0, floor(nrow(chrom) / 5), allow_na = TRUE)
  }
  if (target) {
    tn <- n("target_n", "value")
    rg("target_npeaks", tn, 1, 20)
    if (!isTRUE(tn == round(tn))) .lcqc_engine_stop("detect", "range", "the target number of peaks must be a whole number", setting = "target_npeaks")
  } else {
    meth <- .es_chrs(s, "pdet", "amp_thres_method", "selected")
    rg("sens_fd", n("sens_fd", "value"), 1, 10); rg("sens_sd", n("sens_sd", "value"), 1, 10)
    if (any(c("quant", "diff") %in% meth)) rg("ampfrac_advanced", n("ampfrac", "value"), 0.001, 50)
    if ("zscore" %in% meth) {
      rg("sens_amp", n("sens_amp", "value"), 1, 10)
      rg("amp_thres_pars_zscore_lag", n("amp_thres_pars", "zscore", "lag", "value"), 0.1, 20)
      rg("amp_thres_pars_zscore_thres", n("amp_thres_pars", "zscore", "thres", "value"), 1, 6)
      rg("amp_thres_pars_zscore_sens", n("amp_thres_pars", "zscore", "sens", "value"), 0, 1)
    }
    if (.es_lgl(s, "pdet", "amp_thres_manual", "value")) {
      mx <- suppressWarnings(max(suppressWarnings(as.numeric(chrom[[2]])), na.rm = TRUE))
      rg("manual_amp_thres", n("amp_manual", "value"), 0, if (is.finite(mx)) mx else NA_real_)
    } else if (!length(meth)) {
      .lcqc_engine_stop("detect", "range", "no amplitude threshold method is chosen", setting = "amp_thres_method")
    }
    for (k in c("sn", "ht", "wd", "pa")) rg(paste0("rej_", k), n("rej", k, "value"), 0, NA, allow_na = TRUE, each = TRUE)
  }
  mp <- .lcqc_detect_mode_params(s, defaults)
  fast_chrom <- NA
  if (.es_lgl(s, "pdet", "enable_fast_chrom", "value")) {
    fw <- n("fast_chrom_critical_width", "value")
    if (!isFALSE(as.logical(.es(s, "pdet", "fast_chrom_auto", "value"))[1])) fast_chrom <- "auto"
    else if (!is.na(fw) && fw != 0) fast_chrom <- as.numeric(fw)
  }
  #Baseline and smoothing as tabs 2 and 3 applied them (the settings, under the contract of inventory 15.2)
  b <- ctx$baseline_applied %||% .lcqc_engine_bline(s)
  bline_method <- b$method %||% "None"
  bline_set <- b$params
  bline_pars <- if (bline_method %in% c("als", "chang", "isrea", "poly")) unlist(bline_set[setdiff(names(bline_set), "rm_neg")]) else "default"
  rm_neg <- if (is.null(bline_set$rm_neg)) TRUE else isTRUE(bline_set$rm_neg)
  sm <- ctx$smoothing_applied %||% .lcqc_engine_smooth_params(s)
  to_method <- function(m) if (is.null(m) || identical(m, "None")) "none" else m
  smooth <- c(to_method(sm$signal_method), to_method(sm$deriv_method))
  if (isTRUE(sm$is_auto)) {
    ma_pts <- c("auto", sm$ma_pts)
    ma_passes <- c("auto", sm$ma_passes)
  } else {
    ma_pts <- rep(sm$ma_pts, 2)
    ma_passes <- rep(sm$ma_passes, 3)
  }
  blank <- ctx$blank
  if (is.character(blank) && length(blank) == 1) blank <- .lcqc_engine_blank(blank, ctx$read_used %||% list(), isTRUE(ctx$read_csv))
  sn_win <- n("sn_win", "value")
  args <- list(chrom = chrom, vars = c(names(chrom)[1], names(chrom)[2]), sens = mp$sens, amp_thres = mp$amp_thres,
               ampfrac = mp$ampfrac, det_bunch = mp$det_bunch, der_thres = mp$der_thres,
               apex_pars = c(n("apex_pars", "liftoff", "value"), n("apex_pars", "touchdown", "value")), rej = mp$rej,
               mpts = c(n("mpts", "signal", "value"), n("mpts", "deriv", "value")),
               crosspts = c(n("crosspts", "signal", "value"), n("crosspts", "deriv", "value")),
               fchrom = fast_chrom, trange = range(chrom[, 1]), pnms = NA, asprat = 0.71, rej_logic = mp$rej_logic,
               zscore_pars = mp$zscore_pars, plot_corr = TRUE, plotset = "make",
               sn_win = if (isTRUE(is.finite(sn_win) && sn_win > 0)) sn_win else 5,
               blank = if (is.data.frame(blank)) blank else NULL, npeaks = mp$npeaks)
  if (target) {
    args$npeaks_by <- mp$npeaks_by
    args$tp_escalate <- mp$tp_escalate
    args$pnms <- NULL
  }
  args$smooth <- smooth
  args$ma_pts <- ma_pts
  args$ma_passes <- ma_passes
  if (bline_method != "None") {
    args$bline_method <- bline_method
    args$bline_pars <- bline_pars
  }
  args$rm_neg <- rm_neg
  list(fun = "chrom_detect", args = args, notes = if (target) "Target mode: detection settings of the installed defaults" else character(0),
       refused = NULL)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#integ (tab 5), dconv (tab 6), psym (tab 7)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The detection result of the context (an error when there is none)
.lcqc_engine_det <- function(ctx, step) {
  det <- ctx$prev$detect
  pe <- det$results$Peak_Extents
  if (is.null(det) || is.null(pe)) .lcqc_engine_stop(step, "input", "no peak detection result (ctx$prev$detect)")
  det
}
#floor(N/5) of the detection's chromatogram (the critical-width limit of tabs 5-7)
.lcqc_engine_n5 <- function(det) {
  ch <- det$results$Chromatogram
  if (is.null(ch)) NA_real_ else floor(nrow(ch) / 5)
}
#The critical width of a step: "auto" when the (misnamed) manual_crit box is ticked, else the number (range-checked)
.lcqc_engine_crit <- function(s, step, auto_path, w_path, hi, label) {
  if (isTRUE(as.logical(.es(s, auto_path))[1])) return("auto")
  w <- .es_num(s, w_path)
  .lcqc_engine_range(step, label, w, 1, hi)
  as.numeric(w)
}

.lcqc_args_integ <- function(s, ctx) {
  det <- .lcqc_engine_det(ctx, "integ")
  skim <- .es_num(s, "integ", "skim", "value")
  dyson <- .es_num(s, "integ", "dyson", "value")
  .lcqc_engine_range("integ", "integration_skim", skim, 0.001, 50, allow_na = TRUE)
  .lcqc_engine_range("integ", "integration_dyson", dyson, 0.001, 100, allow_na = TRUE)
  crit <- .lcqc_engine_crit(s, "integ", c("integ", "manual_crit", "value"), c("integ", "crit_w", "value"), .lcqc_engine_n5(det),
                            "manual_width_int")
  list(fun = "chrom_skim", args = list(input = det, method = .es_chr(s, "integ", "method", "selected"), skim = skim, dyson = dyson,
                                       crit_w = crit, asprat = 0.75, plotset = "make"),
       notes = character(0), refused = NULL)
}

#Peaks that can be deconvolved: those of fused groups of 2-5 peaks, and single peaks when they are modelled ('modres').
#(The app's decon_eligible_peaks(), utils/decon_time.R; no excluded peaks in the engine.)
.lcqc_decon_eligible <- function(pe, modres) {
  if (is.null(pe) || !nrow(pe) || !all(c("group", "peak") %in% colnames(pe))) return(integer(0))
  size <- as.vector(table(pe$group)[as.character(pe$group)])
  ok <- (size >= 2 & size <= 5) | (isTRUE(modres) & size == 1)
  pe$peak[ok]
}

#The models or optimisers of tab 6 as its selects hold them after the method was loaded: "all" together with other
#entries is dropped (the tab's "all" remover observers, tab6_deconvolution_server.R; a fresh session starts at "all",
#so a loaded list such as ["all", "gs"] becomes "gs"). Without this, chrom_icf() would read "all" as every model.
.lcqc_dconv_choice <- function(x) {
  if (length(x) > 1 && "all" %in% x) x <- x[x != "all"]
  x
}

.lcqc_args_dconv <- function(s, ctx) {
  det <- .lcqc_engine_det(ctx, "dconv")
  pe <- det$results$Peak_Extents
  modres <- .es_lgl(s, "dconv", "modres", "value")
  crit <- .lcqc_engine_crit(s, "dconv", c("dconv", "manual_crit_d", "value"), c("dconv", "crit_w_d", "value"), .lcqc_engine_n5(det),
                            "manual_width_decon")
  #(Apply is off when nothing can be deconvolved)
  if (nrow(pe) && !modres && "ptype" %in% colnames(pe) && sum(pe$ptype != "B", na.rm = TRUE) == 0) {
    return(list(fun = NULL, args = NULL, notes = "refused:dconv (only baseline-resolved peaks)", refused = "no_groups"))
  }
  peaks <- as.integer(.lcqc_decon_eligible(pe, modres))
  if (!length(peaks)) return(list(fun = NULL, args = NULL, notes = "refused:dconv (no peaks to deconvolve)", refused = "no_groups"))
  reprs <- .es_chr(s, "dconv", "reprs_emg", "value")
  if (identical(reprs, "exact")) reprs <- "emg1"
  if (identical(reprs, "approx")) reprs <- "emg2"
  if (is.null(reprs) || !reprs %in% c("emg1", "emg2")) reprs <- "emg1"
  #(the arguments of the app's deconvolution job: plotset 'none', the plots drawn afterwards)
  list(fun = "chrom_icf", args = list(input = det, method = .lcqc_dconv_choice(.es_chrs(s, "dconv", "method", "selected")),
                                      crit_w = crit, optmet = .lcqc_dconv_choice(.es_chrs(s, "dconv", "optmet", "selected")),
                                      reprs = c(emg = reprs), modres = modres,
                                      plotset = "none", peaks = peaks),
       notes = character(0), refused = NULL)
}

.lcqc_args_psym <- function(s, ctx) {
  det <- .lcqc_engine_det(ctx, "psym")
  pe <- det$results$Peak_Extents
  crit <- .lcqc_engine_crit(s, "psym", c("psym", "manual_crit_s", "value"), c("psym", "crit_w_s", "value"), .lcqc_engine_n5(det),
                            "symmetry_crit_w")
  method <- .es_chrs(s, "psym", "method", "selected")
  if ("all" %in% method) method <- "all"
  #(baseline-resolved peaks only, as tab 7 fills its box: R4)
  ids <- if (!"ptype" %in% colnames(pe)) pe$peak else pe$peak[pe$ptype == "B"]
  peaks <- .lcqc_peak_indices(paste(ids, collapse = ","), nrow(pe))
  if (identical(peaks, "all")) peaks <- seq_len(nrow(pe))
  if (!length(peaks)) return(list(fun = NULL, args = NULL, notes = "refused:psym (no baseline-resolved peaks)", refused = "no_peaks"))
  notes <- character(0)
  if (is.data.frame(ctx$ident) && nrow(ctx$ident)) {
    fused <- ctx$ident$name[!is.na(ctx$ident$peak_no) & !ctx$ident$peak_no %in% ids]
    if (length(fused)) notes <- paste0("not baseline-resolved (no Tf/As): ", paste(fused, collapse = ", "))
  }
  list(fun = "chrom_asym", args = list(input = det, method = method, which_peaks = peaks, crit_w = crit,
                                       show_widths = .es_lgl(s, "psym", "show_widths", "value"),
                                       optmet = .es_chr(s, "psym", "optmet", "selected"), plotset = "make"),
       notes = notes, refused = NULL)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Performance metrics (tab 8)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The data-dependent limits of tab 8 (T8:181-214): n - 1, the retention time of the penultimate peak, the largest
#inflection-point width
.lcqc_engine_bounds <- function(pe) {
  np <- nrow(pe)
  pen <- NA_real_
  if (np >= 2) {
    rt <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else if ("rt_sigmax" %in% colnames(pe)) pe$rt_sigmax else NULL
    if (!is.null(rt) && is.finite(rt[np - 1])) pen <- rt[np - 1]
  }
  mw <- NA_real_
  if ("inf_wd" %in% colnames(pe) && np) {
    mx <- suppressWarnings(max(pe$inf_wd, na.rm = TRUE))
    if (is.finite(mx)) mw <- mx
  }
  list(n = np, n_minus_1 = if (np > 1) np - 1 else NA_real_, penultimate_rt = pen, max_width = mw)
}

#The named-peak overrides (spec 3.1; only LCQC_PEAK_NUMBER_FIELDS): the detected peak of a role ("void",
#"reference") in ctx$ident, NA when the role is named but its peak was not found, NULL when no peak has the role.
.lcqc_engine_role <- function(ctx, role) {
  id <- ctx$ident
  if (!is.data.frame(id) || !nrow(id) || !all(c("role", "peak_no") %in% names(id))) return(NULL)
  r <- id[!is.na(id$role) & id$role == role, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  p <- r$peak_no[!is.na(r$peak_no)]
  list(peak_no = if (length(p)) as.integer(p[1]) else NA_integer_, name = r$name[1] %||% role)
}

#The dead time of a step in 'peak' mode: the void marker's position in the peak table when the identification names
#one (spec 3.1), else the setting. Returns list(value, note, missing).
.lcqc_engine_t0_peak <- function(ctx, pe, value) {
  v <- .lcqc_engine_role(ctx, "void")
  if (is.null(v)) return(list(value = value, note = character(0), missing = FALSE))
  pos <- match(v$peak_no, pe$peak)
  if (is.na(pos)) return(list(value = NA_real_, note = paste0("void marker ", v$name, " not found: no dead time"), missing = TRUE))
  list(value = as.numeric(pos), note = paste0("t0 from the void marker ", v$name, " (peak ", v$peak_no, ")"), missing = FALSE)
}

#The peak pairs of Rs, alpha and p/v (R5): consecutive detected peaks, plus (with named peaks) every pair a
#specification names, by the identification. 'metrics': the specification metrics of this step.
.lcqc_engine_pairs <- function(ids, ctx, metrics) {
  p1 <- if (length(ids) >= 2) ids[-length(ids)] else integer(0)
  p2 <- if (length(ids) >= 2) ids[-1] else integer(0)
  sp <- ctx$specs
  id <- ctx$ident
  if (is.data.frame(sp) && nrow(sp) && is.data.frame(id) && nrow(id) && all(c("metric", "peak_id", "peak2_id") %in% names(sp))) {
    sp <- sp[sp$metric %in% metrics & !is.na(sp$peak2_id), , drop = FALSE]
    for (i in seq_len(nrow(sp))) {
      a <- id$peak_no[match(sp$peak_id[i], id$peak_id)]
      b <- id$peak_no[match(sp$peak2_id[i], id$peak_id)]
      if (is.na(a) || is.na(b) || a == b || !all(c(a, b) %in% ids)) next
      pr <- sort(c(a, b))
      if (!any(p1 == pr[1] & p2 == pr[2])) {
        p1 <- c(p1, pr[1])
        p2 <- c(p2, pr[2])
      }
    }
  }
  list(p1 = as.integer(p1), p2 = as.integer(p2))
}

#Tab 8's .too_few_peaks() (T8:86-109): TRUE when the calculation would be refused for too few peaks
.lcqc_engine_too_few <- function(metric, pe, p1, p2, t0_mode, t0) {
  if (is.null(pe) || identical(p1, "all") || identical(p2, "all")) return(FALSE)
  mode <- if (identical(t0_mode, "manual")) "manual" else "peak"
  t0 <- suppressWarnings(as.numeric(t0))
  if (metric == "retf") return(mode == "peak" && nrow(pe) < 2)
  if (length(t0) != 1 || is.na(t0) || length(p1) != length(p2)) return(FALSE)
  if (mode == "peak" && (t0 < 1 || t0 > nrow(pe))) return(FALSE)
  p1 <- as.integer(p1)
  p2 <- as.integer(p2)
  rt <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax
  keep <- if (mode == "peak") p1 > t0 & p2 > t0 else rt[match(p1, pe$peak)] > t0 & rt[match(p2, pe$peak)] > t0
  keep[is.na(keep)] <- TRUE
  length(unique(c(p1[keep], p2[keep]))) < 2
}

#Column dimensions and flow (R9, R10): ctx$column / ctx$conditions, else the settings' value when it is a number, else
#the default
.lcqc_engine_colval <- function(s, ctx_val, path, defaults) {
  if (!is.null(ctx_val)) {
    v <- if (is.character(ctx_val)) .lcqc_first_number(ctx_val) else suppressWarnings(as.numeric(unlist(ctx_val))[1])
    if (length(v) == 1 && is.finite(v)) return(v)
  }
  v <- .es_num(s, path)
  if (is.finite(v)) return(v)
  .es_num(defaults, path)
}
#The first number in a text such as "1.0 mL/min" or "0,8" (NA when there is none; the app's db_first_number())
.lcqc_first_number <- function(x) {
  x <- as.character(unlist(x))[1]
  if (is.na(x)) return(NA_real_)
  m <- regmatches(x, regexpr("[0-9]+([.,][0-9]+)?", x))
  if (!length(m)) return(NA_real_)
  suppressWarnings(as.numeric(sub(",", ".", m, fixed = TRUE)))
}

.lcqc_refused <- function(step, why, note = character(0)) {
  list(fun = NULL, args = NULL, notes = c(paste0("refused:", step, " (", why, ")"), note), refused = why)
}

.lcqc_args_tplate <- function(s, ctx, defaults = .lcqc_default_settings()) {
  det <- .lcqc_engine_det(ctx, "tplate")
  integ <- ctx$prev$integ
  if (is.null(integ)) return(.lcqc_refused("tplate", "no integration"))
  pe <- det$results$Peak_Extents
  bd <- .lcqc_engine_bounds(pe)
  p <- function(...) c("perf", "tplate", ...)
  len <- .lcqc_engine_colval(s, ctx$column$len_mm, p("len", "value"), defaults)
  dp <- .lcqc_engine_colval(s, ctx$column$dp_um, p("dp", "value"), defaults)
  deltap <- .es_num(s, p("deltap", "value"))
  visc <- .es_num(s, p("visc", "value"))
  mode <- .es_chr(s, p("t0_mode", "selected"))
  notes <- character(0)
  t0m <- .es_num(s, p("t0_manual", "value"))
  t0p <- .es_num(s, p("t0_peak_index", "value"))
  if (identical(mode, "peak")) {
    o <- .lcqc_engine_t0_peak(ctx, pe, t0p)
    if (o$missing) return(.lcqc_refused("tplate", "no void marker", o$note))
    t0p <- o$value
    notes <- c(notes, o$note)
  }
  rg <- function(label, v, lo, hi) .lcqc_engine_range("tplate", label, v, lo, hi, blank_refuse = TRUE)
  ok <- c(rg("tplate_len", len, 5, 300), rg("tplate_dp", dp, 1, 10), rg("tplate_deltap", deltap, 1, 1500), rg("tplate_visc", visc, 0.1, 10),
          if (identical(mode, "manual")) rg("tplate_t0_manual", t0m, 0.001, bd$penultimate_rt),
          if (identical(mode, "peak")) rg("tplate_t0_peak_index", t0p, 1, bd$n_minus_1))
  if (!all(ok)) return(.lcqc_refused("tplate", "a blank setting"))
  crit <- .lcqc_engine_crit(s, "tplate", p("manual_crit_tplate", "value"), p("crit_w_tplate", "value"), bd$max_width, "tplate_crit_w")
  method <- .es_chrs(s, p("method", "selected"))
  pa <- ph <- prt <- NA
  if ("AH" %in% method || "all" %in% method) {
    ir <- integ$integ_res
    if (length(ir$pa) != nrow(pe) || !identical(as.integer(ir$peak), as.integer(pe$peak))) {
      return(.lcqc_refused("tplate", "integration does not match the peaks"))
    }
    pa <- rep(NA_real_, nrow(pe))
    pa[seq_len(nrow(pe))] <- ir$pa
    ph <- prt <- rep(NA_real_, nrow(pe))
    if (!is.null(ir$pk_ht)) ph[seq_len(nrow(pe))] <- ir$pk_ht
    if (!is.null(ir$acc_apex_rt)) prt[seq_len(nrow(pe))] <- ir$acc_apex_rt
  }
  t0 <- NA
  if (identical(mode, "manual")) {
    t0 <- t0m
  } else {
    if (.es_missing(t0p) || t0p > nrow(pe) || t0p < 1) return(.lcqc_refused("tplate", "invalid dead-time peak"))
    t0 <- t0p
  }
  imped <- .es_chrs(s, p("imped_met", "selected"))
  if (any(c("all", "indiv", "univ") %in% imped)) {
    if (.es_missing(deltap) || .es_missing(visc)) return(.lcqc_refused("tplate", "impedance without back pressure or viscosity"))
    if (identical(mode, "manual") && .es_missing(t0m)) return(.lcqc_refused("tplate", "impedance without dead time"))
    if (!identical(mode, "manual") && .es_missing(t0p)) return(.lcqc_refused("tplate", "impedance without dead-time peak"))
  }
  if (!.es_missing(len) || !.es_missing(dp)) {
    if (.es_missing(len)) return(.lcqc_refused("tplate", "no column length"))
    if (.es_missing(dp)) return(.lcqc_refused("tplate", "no particle size"))
  }
  #the instrument's extra-column volume and variance (per run: the run's conditions, e.g. a batch on this PC, else the
  #settings), the flow rate they need, and the gradient time of the peak capacity (LCQC 1.5.0)
  ecv <- function(key) { v <- .lcqc_num1(ctx$conditions[[key]]); if (is.na(v)) v <- .es_num(s, p(key, "value")); if (.es_missing(v)) NA else v }
  ec_vol <- ecv("ec_vol")
  ec_var <- ecv("ec_var")
  #(the flow rate as tab 8's input holds it: .lcqc_run_column_inputs)
  flow <- .lcqc_engine_colval(s, ctx$conditions$flow, c("perf", "addmets", "flow", "value"), defaults)
  if (.es_missing(flow) || !isTRUE(flow > 0)) flow <- NA
  tg <- .es_num(s, p("tg", "value"))
  if (.es_missing(tg)) tg <- NA
  if (!is.na(ec_var) && is.na(flow)) {
    ec_var <- ec_vol <- NA
    notes <- c(notes, "no instrument correction: the flow rate is missing")
  }
  #(the new arguments only when they are set, as tab 8 gives them: a run without them calls chrom_tplate as before)
  args <- list(input = det, method = method, pa = pa, ph = ph, prt = prt, len = if (.es_missing(len)) NA else len,
               dp = if (.es_missing(dp)) NA else dp, show_widths = .es_lgl(s, p("show_widths", "value")), crit_w = crit,
               which_peaks = "all", deltap = if (.es_missing(deltap)) NA else deltap, visc = if (.es_missing(visc)) NA else visc,
               t0 = t0, t0_mode = mode, imped_met = imped)
  if (!is.na(ec_var)) args <- c(args, list(ec_vol = ec_vol, ec_var = ec_var, flow = flow))
  if (!is.na(tg)) args$tg <- tg
  list(fun = "chrom_tplate", args = args, notes = notes, refused = NULL)
}

#Resolution and separation factor: the dead time 'ks' (c(value, mode), a character vector as tab 8 builds it)
.lcqc_engine_ks <- function(s, ctx, pe, step, key, bd) {
  mode <- .es_chr(s, "perf", key, "t0_mode", "selected")
  km <- .es_num(s, "perf", key, "ks_manual", "value")
  kp <- .es_num(s, "perf", key, "ks_peak_index", "value")
  notes <- character(0)
  if (identical(mode, "peak")) {
    o <- .lcqc_engine_t0_peak(ctx, pe, kp)
    if (o$missing) return(list(refused = .lcqc_refused(step, "no void marker", o$note)))
    kp <- o$value
    notes <- o$note
  }
  if (identical(mode, "manual")) .lcqc_engine_range(step, paste0(key, "_ks_manual"), km, 0.001, bd$penultimate_rt, blank_refuse = TRUE)
  if (identical(mode, "peak")) .lcqc_engine_range(step, paste0(key, "_ks_peak_index"), kp, 1, bd$n_minus_1, blank_refuse = TRUE)
  #(req(): a blank dead time stops the calculation without a message)
  if (identical(mode, "manual")) {
    if (.es_missing(km)) return(list(refused = .lcqc_refused(step, "no dead time")))
    return(list(ks = c(km, "manual"), note = notes))
  }
  if (.es_missing(kp)) return(list(refused = .lcqc_refused(step, "no dead-time peak")))
  list(ks = c(kp, "peak"), note = notes, mode = mode)
}

.lcqc_args_res <- function(s, ctx, which = "res") {
  det <- .lcqc_engine_det(ctx, which)
  pe <- det$results$Peak_Extents
  bd <- .lcqc_engine_bounds(pe)
  key <- which
  k <- .lcqc_engine_ks(s, ctx, pe, which, key, bd)
  if (!is.null(k$refused)) return(k$refused)
  crit <- .lcqc_engine_crit(s, which, c("perf", key, paste0("manual_crit_", key), "value"), c("perf", key, paste0("crit_w_", key), "value"),
                            bd$max_width, paste0(key, "_crit_w"))
  pr <- .lcqc_engine_pairs(pe$peak, ctx, if (which == "res") c("Rs_USP", "Rs_TAN", "Rs_W50_2", "Rs_W0") else "alpha")
  mode <- .es_chr(s, "perf", key, "t0_mode", "selected")
  if (.lcqc_engine_too_few(which, pe, pr$p1, pr$p2, mode, k$ks[1])) return(.lcqc_refused(which, "too few peaks"))
  args <- if (which == "res") {
    list(input = det, peaks1 = pr$p1, peaks2 = pr$p2, method = .es_chrs(s, "perf", "res", "method", "selected"), ks = k$ks, crit_w = crit,
         verbose_res = FALSE)
  } else {
    list(input = det, peaks1 = pr$p1, peaks2 = pr$p2, ks = k$ks, crit_w = crit)
  }
  list(fun = if (which == "res") "chrom_res" else "chrom_sepf", args = args, notes = k$note %||% character(0), refused = NULL)
}

.lcqc_args_pv <- function(s, ctx) {
  det <- .lcqc_engine_det(ctx, "pv")
  pe <- det$results$Peak_Extents
  bd <- .lcqc_engine_bounds(pe)
  crit <- if (!isFALSE(as.logical(.es(s, "perf", "pv", "manual_crit_pv", "value"))[1])) "auto" else {
    w <- .es_num(s, "perf", "pv", "crit_w_pv", "value")
    .lcqc_engine_range("pv", "pv_crit_w", w, 1, bd$max_width)
    as.numeric(w)
  }
  pr <- .lcqc_engine_pairs(pe$peak, ctx, "pv")
  list(fun = "chrom_pv", args = list(input = det, peaks1 = pr$p1, peaks2 = pr$p2, crit_w = crit), notes = character(0), refused = NULL)
}

.lcqc_args_retf <- function(s, ctx) {
  det <- .lcqc_engine_det(ctx, "retf")
  pe <- det$results$Peak_Extents
  bd <- .lcqc_engine_bounds(pe)
  mode <- .es_chr(s, "perf", "retf", "t0_mode", "selected")
  t0m <- .es_num(s, "perf", "retf", "t0_manual", "value")
  t0p <- .es_num(s, "perf", "retf", "t0_peak_index", "value")
  notes <- character(0)
  if (identical(mode, "peak")) {
    o <- .lcqc_engine_t0_peak(ctx, pe, t0p)
    if (o$missing) return(.lcqc_refused("retf", "no void marker", o$note))
    t0p <- o$value
    notes <- c(notes, o$note)
  }
  if (identical(mode, "manual")) .lcqc_engine_range("retf", "retf_t0_manual", t0m, 0.001, bd$penultimate_rt, blank_refuse = TRUE)
  if (identical(mode, "peak")) .lcqc_engine_range("retf", "retf_t0_peak_index", t0p, 1, bd$n_minus_1, blank_refuse = TRUE)
  crit <- .lcqc_engine_crit(s, "retf", c("perf", "retf", "manual_crit_retf", "value"), c("perf", "retf", "crit_w_retf", "value"),
                            bd$max_width, "retf_crit_w")
  t0 <- if (identical(mode, "manual")) t0m else t0p
  if (.es_missing(t0)) return(.lcqc_refused("retf", "no dead time"))
  peaks <- .lcqc_peak_indices(paste(pe$peak, collapse = ","), nrow(pe))
  #The reference peak: the setting when it is one of the peaks (R6), or the named reference peak
  ref <- suppressWarnings(as.integer(.es_chr(s, "perf", "retf", "ref", "selected") %||% "none"))
  if (length(ref) != 1 || is.na(ref) || !ref %in% pe$peak) ref <- NULL
  r <- .lcqc_engine_role(ctx, "reference")
  if (!is.null(r)) {
    ref <- if (!is.na(r$peak_no) && r$peak_no %in% pe$peak) r$peak_no else NULL
    notes <- c(notes, if (is.null(ref)) paste0("reference peak ", r$name, " not found: no relative retention")
                      else paste0("reference peak ", r$name, " (peak ", ref, ")"))
  }
  if (.lcqc_engine_too_few("retf", pe, peaks, NULL, mode, t0)) return(.lcqc_refused("retf", "too few peaks"))
  list(fun = "chrom_retf", args = list(input = det, t0_mode = mode, t0 = t0, peaks = peaks, crit_w = crit, ref = ref),
       notes = notes, refused = NULL)
}

.lcqc_args_addmets <- function(s, ctx, defaults = .lcqc_default_settings()) {
  if (is.null(ctx$prev$detect)) .lcqc_engine_stop("addmets", "input", "no peak detection result (ctx$prev$detect)")
  pe <- ctx$prev$detect$results$Peak_Extents
  bd <- if (is.null(pe)) list(penultimate_rt = NA_real_) else .lcqc_engine_bounds(pe)
  p <- function(...) c("perf", "addmets", ...)
  v <- list(t0 = .es_num(s, p("t0", "value")),
            len = .lcqc_engine_colval(s, ctx$column$len_mm, p("len", "value"), defaults),
            flow = .lcqc_engine_colval(s, ctx$conditions$flow, p("flow", "value"), defaults),
            id = .lcqc_engine_colval(s, ctx$column$id_mm, p("id", "value"), defaults),
            deltap = .es_num(s, p("deltap", "value")), visc = .es_num(s, p("visc", "value")),
            dp = .lcqc_engine_colval(s, ctx$column$dp_um, p("dp", "value"), defaults))
  rg <- list(t0 = c(0.001, bd$penultimate_rt), len = c(5, 300), flow = c(0.02, 100), id = c(0.075, 50), deltap = c(1, 1500),
             visc = c(0.1, 10), dp = c(1, 10))
  ok <- vapply(names(rg), function(k) .lcqc_engine_range("addmets", paste0("addmets_", k), v[[k]], rg[[k]][1], rg[[k]][2],
                                                         blank_refuse = TRUE), logical(1))
  if (!all(ok)) return(.lcqc_refused("addmets", "a blank setting"))
  mets <- .es_chrs(s, p("which_mets", "selected"))
  if ("all" %in% mets || any(mets %in% c("linvel", "porosity", "flowres", "pabil", "spabil"))) {
    if (.es_missing(v$t0) || .es_missing(v$len)) return(.lcqc_refused("addmets", "no dead time or column length"))
    if (any(c("porosity", "flowres", "pabil", "spabil", "all") %in% mets) &&
        any(vapply(v[c("flow", "id", "deltap", "visc", "dp")], .es_missing, logical(1)))) {
      return(.lcqc_refused("addmets", "missing flow, diameter, back pressure, viscosity or particle size"))
    }
  }
  list(fun = "chrom_addmets", args = c(list(which_mets = mets), v), notes = character(0), refused = NULL)
}

.lcqc_args_visc <- function(s, ctx) {
  solv <- .es_chrs(s, "perf", "visc", "which_solv", "selected")
  #(water only as a binary mixture with methanol or acetonitrile: otherwise tab 8 resets the choice to water)
  if ("h2o" %in% solv && length(solv) > 1 &&
      !(length(solv) == 2 && (all(c("h2o", "meoh") %in% solv) || all(c("h2o", "mecn") %in% solv)))) solv <- "h2o"
  temp <- .es_num(s, "perf", "visc", "temp", "value")
  if (!length(solv) || .es_missing(temp)) return(.lcqc_refused("visc", "no solvent or temperature"))
  #The temperature range of the solvents' tables (T8:362-406)
  b <- if (length(solv) == 2 && "h2o" %in% solv && any(c("meoh", "mecn") %in% solv)) {
    range((if ("meoh" %in% solv) visc_meoh_h2o else visc_mecn_h2o)[, "T_degC"], na.rm = TRUE)
  } else {
    rows <- match(solv, visc_vogel[, "Short_Name"])
    rows <- rows[!is.na(rows)]
    if (length(rows)) c(max(c(visc_vogel[rows, "T_min"], visc_dippr105[rows, "T_min"]), na.rm = TRUE),
                        min(c(visc_vogel[rows, "T_max"], visc_dippr105[rows, "T_max"]), na.rm = TRUE)) else c(NA_real_, NA_real_)
  }
  .lcqc_engine_range("visc", "visc_temp", temp, b[1], b[2])
  n <- length(solv)
  fracs <- rep(round(1 / n, 5), n)
  tot <- sum(fracs)
  if (!(is.finite(tot) && abs(tot - 1) <= if (n >= 3) 0.01 else 1e-6)) return(.lcqc_refused("visc", "fractions do not sum to 1"))
  if (tot != 1) fracs <- fracs / tot
  list(fun = "chrom_visc", args = list(ids = solv, fracs = fracs, frac_type = .es_chr(s, "perf", "visc", "fractype", "selected"),
                                       temp = temp),
       notes = character(0), refused = NULL)
}

#' @title Arguments of a processing step, from the method settings
#'
#' @description Builds the call the app's tab makes for one processing step (the \code{chrom_*} function and its
#' arguments) from the method settings alone, so that a batch processes a file exactly as the app does. The headless
#' engine (\code{lcqc_process()}) calls it for every step.
#'
#' @param settings The method settings after \code{\link{lcqc_settings_upgrade}} (settings that were not upgraded are
#' upgraded first, as a method file: \code{legacy = TRUE}).
#' @param step One of \code{"read"}, \code{"baseline"}, \code{"smooth"}, \code{"detect"}, \code{"integ"},
#' \code{"dconv"}, \code{"psym"}, \code{"tplate"}, \code{"res"}, \code{"pv"}, \code{"retf"}, \code{"sepf"},
#' \code{"addmets"}, \code{"visc"}.
#' @param ctx The context, a \code{list}: \code{file} (read: the path; \code{name} the name for messages),
#' \code{chrom} (the chromatogram passed on by the read step: time and signal first), \code{prev} (outputs of earlier
#' steps: \code{baseline} = the corrected data frame (\code{Time}, \code{Original_Signal}, \code{Corrected_Signal},
#' \code{Baseline}), \code{detect} = the \code{chrom_detect()} result, \code{integ} = the \code{chrom_skim()} result),
#' \code{blank} (blank chromatogram for the S/N: a data frame \code{Time}, \code{Signal}, or a file path, read and
#' picked as the app picks it), \code{read_used} and \code{read_csv} (the chromatogram and columns the read step used,
#' for a blank given as a path), \code{ident} (the identification of \code{\link{lcqc_identify_peaks}}), \code{specs}
#' (the specifications, for the pairs they name), \code{column} = \code{list(len_mm, id_mm, dp_um)},
#' \code{conditions} = \code{list(flow, ...)}, and optionally \code{baseline_applied} / \code{smoothing_applied} (the
#' settings tabs 2 and 3 applied, when they differ from \code{settings}).
#'
#' @return A \code{list}: \code{fun} (the name of the function called, \code{NULL} when the step makes no call: no
#' baseline correction, signal smoothing \code{"None"}, or a refusal), \code{args} (its arguments, in the app's order),
#' \code{notes} (\code{character}: e.g. \code{"t0 from the void marker uracil (peak 1)"}, \code{"refused:retf (no dead
#' time)"}) and \code{refused} (\code{NULL}, or why the app would give no result without an error: a blank dead time,
#' too few peaks, ...). The read step adds \code{format}, \code{rt_window}, \code{select} (the chromatogram and
#' columns of the settings) and, for CSV files, \code{time_unit}; the smooth step \code{width} (the
#' \code{chrom_width()} call of the automatic estimate, whose points and passes replace the \code{"auto"} of
#' \code{args}) and \code{applied}.
#'
#' @details The rules are those of the app (design/phase3_engine_inventory.md, decisions in its section 15): the
#' result equals the arguments the tab passes in a fresh session in which the method was applied before the file was
#' loaded, with no peak exclusions and no hand-edited peak lists, each Apply pressed once in order. In short: the
#' reader is chosen from the file and the chromatogram mode detected from it; detection rebuilds the baseline and
#' smoothing arguments as tab 4 does (Target mode takes its detection settings from the installed default settings);
#' symmetry is calculated for the baseline-resolved peaks; the peak lists of tab 8 are the detected peaks (all peaks for
#' k, consecutive pairs for Rs, alpha and p/v); the dead-time peak fields are positions in the peak table; the
#' reference peak counts only when it is one of the peaks; column dimensions come from \code{ctx$column}, the flow
#' rate from \code{ctx$conditions$flow}, back pressure and viscosity from the settings.
#'
#' With an identification (\code{ctx$ident}), the named peaks override the peak-number fields
#' (\code{\link{LCQC_PEAK_NUMBER_FIELDS}}): in dead-time mode "peak" the dead time is the void marker's peak (a missing
#' void marker refuses the step: no k is computed from another peak), the reference peak of relative retention is the
#' reference peak, and the pairs of Rs, alpha and p/v also hold every pair a specification names
#' (\code{ctx$specs}).
#'
#' A setting out of the app's range (the app refuses the button), a chromatogram or column the settings name that the
#' file lacks, and a blank that cannot be read stop with an error of class \code{lcqc_engine_step} (fields \code{step},
#' \code{code}).
#'
#' @seealso \code{\link{lcqc_settings_upgrade}}, \code{\link{lcqc_read_csv}}
#' @export
#'
#' @examples
#' s <- lcqc_settings_upgrade(list())   # the default settings
#' f <- system.file("extdata", "exlc1.csv", package = "lcqc")
#' a <- lcqc_step_args(s, "read", list(file = f))
#' a$fun                                  # "lcqc_read_csv"
#' chrom <- utils::read.csv(f)
#' d <- lcqc_step_args(s, "detect", list(chrom = chrom))
#' d$args$smooth                          # c("tri", "tri")
lcqc_step_args <- function(settings, step, ctx = list()) {
  step <- match.arg(step, .lcqc_engine_steps)
  if (!is.list(ctx)) stop("'ctx' must be a list.", call. = FALSE)
  if (!isTRUE(attr(settings, "lcqc_upgraded"))) settings <- .lcqc_engine_settings(settings)
  defaults <- .lcqc_default_settings()
  switch(step,
         read = .lcqc_args_read(settings, ctx),
         baseline = .lcqc_args_baseline(settings, ctx),
         smooth = .lcqc_args_smooth(settings, ctx),
         detect = .lcqc_args_detect(settings, ctx, defaults),
         integ = .lcqc_args_integ(settings, ctx),
         dconv = .lcqc_args_dconv(settings, ctx),
         psym = .lcqc_args_psym(settings, ctx),
         tplate = .lcqc_args_tplate(settings, ctx, defaults),
         res = .lcqc_args_res(settings, ctx, "res"),
         pv = .lcqc_args_pv(settings, ctx),
         retf = .lcqc_args_retf(settings, ctx),
         sepf = .lcqc_args_res(settings, ctx, "sepf"),
         addmets = .lcqc_args_addmets(settings, ctx, defaults),
         visc = .lcqc_args_visc(settings, ctx))
}

#The settings as the engine uses them: upgraded once (a method file: legacy = TRUE) and marked, so that the builders do
#not upgrade them again (the plate renaming of files before 1.2.0 must not run twice). The attribute only saves the
#work: lcqc_settings_upgrade() itself marks its result with the running version, so settings it upgraded (also after
#a trip through JSON, which drops the attribute) are not renamed again.
.lcqc_engine_settings <- function(settings, legacy = TRUE) {
  s <- lcqc_settings_upgrade(settings, legacy = legacy, fill = TRUE)
  attr(s, "lcqc_upgraded") <- TRUE
  s
}
