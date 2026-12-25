#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# EXAMPLE DATA AND THE DEMO DATABASE
# Synthetic, deterministic chromatograms of the NIST SRM 870 test mix and of the Tanaka test (no customer data),
# written as ANDI netCDF files (inst/examples, made by data-raw/examples.R with the same code), and a demo database
# built from them with the package's public functions only, as a user would build it.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Runs 'code' with the random-number seed 'seed' and leaves the caller's random-number state as it was.
.lcqc_ex_seeded <- function(seed, code) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else
    suppressWarnings(rm(".Random.seed", envir = globalenv())), add = TRUE)
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  code
}

#Exponentially modified gaussian of unit area (gaussian sigma s, exponential time constant tau), in log form so that
#no term overflows; tau = 0 is the gaussian.
.lcqc_ex_emg <- function(t, mu, s, tau) {
  if (tau <= 0) return(stats::dnorm(t, mu, s))
  1 / tau * exp(s^2 / (2 * tau^2) - (t - mu) / tau + stats::pnorm((t - mu) / s - s / tau, log.p = TRUE))
}

#The shape table of the EMG with sigma 1 and tau = tf (tf from 0 to 4): the apex position, the apex height of the
#unit-area peak and the asymmetry factor at 10 % of the height (As). Computed once per session.
.lcqc_ex_cache <- new.env(parent = emptyenv())
.lcqc_ex_shape <- function() {
  if (!is.null(.lcqc_ex_cache$shape)) return(.lcqc_ex_cache$shape)
  tf <- seq(0, 4, by = 0.02)
  one <- function(f) {
    x <- seq(-7, 8 + 14 * f, by = 0.002)
    y <- .lcqc_ex_emg(x, 0, 1, f)
    i <- which.max(y)
    h <- y[i]
    cut <- 0.1 * h
    left <- max(which(y[seq_len(i)] < cut))
    right <- i - 1L + min(which(y[i:length(y)] < cut))
    xl <- stats::approx(y[c(left, left + 1L)], x[c(left, left + 1L)], cut)$y
    xr <- stats::approx(y[c(right - 1L, right)], x[c(right - 1L, right)], cut)$y
    c(apex = x[i], height = h, as = (xr - x[i]) / (x[i] - xl))
  }
  m <- vapply(tf, one, numeric(3))
  .lcqc_ex_cache$shape <- data.frame(tf = tf, apex = m[1, ], height = m[2, ], as = m[3, ])
  .lcqc_ex_cache$shape
}

#A synthetic chromatogram (time in min, signal in mAU) from a peak table: rt (apex, min), n (plates of the gaussian
#core, rt^2 / sigma^2), height (mAU) and as (asymmetry factor at 10 % height, 1 = symmetric; from 1 to about 3.9),
#plus a baseline offset, a linear drift over the run and gaussian noise (sd in mAU). Deterministic for one seed.
.lcqc_ex_chrom <- function(peaks, tmax, dt = 0.2 / 60, noise = 0.02, drift = 0.5, offset = 0.3, seed = 1L) {
  sh <- .lcqc_ex_shape()
  t <- round(seq(0, tmax, by = dt), 6)
  y <- numeric(length(t))
  for (i in seq_len(nrow(peaks))) {
    as <- min(max(peaks$as[i], 1), max(sh$as))
    tf <- stats::approx(sh$as, sh$tf, as, ties = "ordered")$y
    s <- peaks$rt[i] / sqrt(peaks$n[i])
    apex <- stats::approx(sh$tf, sh$apex, tf)$y
    hmax <- stats::approx(sh$tf, sh$height, tf)$y
    area <- peaks$height[i] * s / hmax
    y <- y + area * .lcqc_ex_emg(t, peaks$rt[i] - apex * s, s, tf * s)
  }
  e <- .lcqc_ex_seeded(seed, stats::rnorm(length(t), sd = noise))
  data.frame(time = t, signal = round(y + offset + drift * t / tmax + e, 5))
}

#The design of the example data: the lots (with their SRM 870 and Tanaka properties) and the columns (with their
#serial numbers, test times and the parameters of their chromatograms). Deterministic (seed 870).
.lcqc_ex_design <- function() {
  if (!is.null(.lcqc_ex_cache$design)) return(.lcqc_ex_cache$design)
  lots <- data.frame(lot = c("DEMO-1", "DEMO-2", "DEMO-3", "DEMO-A"),
                     manufactured_on = c("2026-06-22", "2026-08-24", "2026-10-26", "2026-12-07"),
                     tested_on = c("2026-07-06", "2026-09-07", "2026-11-09", "2026-12-14"),
                     n = c(8L, 8L, 8L, 10L), first = c(1L, 9L, 17L, 101L),
                     k_eb = c(3.00, 3.02, NA, 3.01), alpha = c(1.505, 1.508, 1.515, 1.506),
                     k_qui = c(4.45, 4.47, 4.55, 4.46), k_ami = c(6.10, 6.15, 6.35, 6.12),
                     as_ami = c(1.32, 1.36, 1.48, 1.34),
                     t_kpb = c(3.60, 3.64, 3.78, 3.62), t_ch2 = c(1.500, 1.505, 1.510, 1.502),
                     t_to = c(1.45, 1.46, 1.50, 1.45), t_cp = c(0.42, 0.43, 0.44, 0.42),
                     t_bp76 = c(0.36, 0.38, 0.45, 0.37), t_bp27 = c(0.10, 0.11, 0.13, 0.10),
                     stringsAsFactors = FALSE)
  cols <- .lcqc_ex_seeded(870L, {
    do.call(rbind, lapply(seq_len(nrow(lots)), function(j) {
      L <- lots[j, ]
      n <- L$n
      k_eb <- if (is.na(L$k_eb)) seq(3.07, 3.17, length.out = n) else rep(L$k_eb, n)   #DEMO-3 drifts upwards
      at <- as.POSIXct(paste(L$tested_on, "09:00:00"), tz = "UTC") + (seq_len(n) - 1) * 25 * 60
      data.frame(lot = L$lot, serial = sprintf("DC18-%04d", L$first + seq_len(n) - 1L),
                 injected = format(at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                 k_eb = round(k_eb + stats::rnorm(n, sd = 0.012), 4),
                 alpha = round(L$alpha + stats::rnorm(n, sd = 0.002), 4),
                 k_qui = round(L$k_qui + stats::rnorm(n, sd = 0.02), 4),
                 k_ami = round(L$k_ami + stats::rnorm(n, sd = 0.05), 4),
                 n_eb = round(stats::rnorm(n, 13000, 450)),
                 as_ami = round(L$as_ami + stats::rnorm(n, sd = 0.05), 3),
                 as_qui = round(1.12 + stats::rnorm(n, sd = 0.04), 3),
                 amount = round(1 + stats::rnorm(n, sd = 0.03), 4),
                 seed = 1000L + L$first + seq_len(n) - 1L, stringsAsFactors = FALSE)
    }))
  })
  #the two failing columns: DC18-0013 (lot DEMO-2) badly packed (plates), DC18-0107 (lot DEMO-A) tails on
  #amitriptyline (silanol activity)
  cols$n_eb[cols$serial == "DC18-0013"] <- 8600
  cols$as_ami[cols$serial == "DC18-0107"] <- 2.05
  #the column of the replicate injections (lot DEMO-3, not tested in the demo database), and the Tanaka columns
  rep_col <- data.frame(lot = "DEMO-3", serial = "DC18-0025", injected = "2026-12-15T10:00:00Z", k_eb = 3.152,
                        alpha = 1.5148, k_qui = 4.556, k_ami = 6.338, n_eb = 13150, as_ami = 1.46, as_qui = 1.10,
                        amount = 1, seed = 1200L, stringsAsFactors = FALSE)
  out <- list(lots = lots, columns = cols, replicate = rep_col,
              tanaka = data.frame(serial = c("DC18-0004", "DC18-0012", "DC18-0020"),
                                  lot = c("DEMO-1", "DEMO-2", "DEMO-3"),
                                  tested_on = c("2026-11-18", "2026-11-19", "2026-11-20"), stringsAsFactors = FALSE),
              t0 = 1.42)
  .lcqc_ex_cache$design <- out
  out
}

#The SRM 870 peak table of a column (a row of the design's columns): uracil (void), toluene, ethylbenzene,
#quinizarin, amitriptyline. 'jitter' (0: none) adds the small differences between injections of one column.
.lcqc_ex_srm870_peaks <- function(x, jitter = 0) {
  t0 <- .lcqc_ex_design()$t0
  j <- function(sd) if (jitter > 0) stats::rnorm(1, sd = sd) else 0
  k_eb <- x$k_eb * (1 + j(0.0008))
  k <- c(0, k_eb / x$alpha, k_eb, x$k_qui * (1 + j(0.001)), x$k_ami * (1 + j(0.0015)))
  data.frame(name = c("uracil", "toluene", "ethylbenzene", "quinizarin", "amitriptyline"),
             rt = t0 * (1 + k),
             n = c(3200, 12600, x$n_eb, 11200, 9800) * (1 + j(0.012)),
             height = c(45, 110, 95, 38, 28) * x$amount * (1 + j(0.004)),
             as = c(1.15, 1.07, 1.08, x$as_qui, x$as_ami) + c(0, 0, 0, j(0.008), j(0.012)),
             stringsAsFactors = FALSE)
}

#The Tanaka peak table of a column of 'lot' for run 1 to 4 (the solutes of inst/testmixes/tanaka.json, uracil as
#the void marker).
.lcqc_ex_tanaka_peaks <- function(lot, run) {
  d <- .lcqc_ex_design()
  L <- d$lots[d$lots$lot == lot, ]
  t0 <- d$t0
  pk <- switch(as.character(run),
    "1" = {
      kpb <- L$t_kpb
      kbb <- kpb / L$t_ch2
      kot <- kpb * 0.83
      data.frame(name = c("uracil", "butylbenzene", "o-terphenyl", "pentylbenzene", "triphenylene"),
                 k = c(0, kbb, kot, kpb, kot * L$t_to), n = c(3200, 12800, 11500, 13000, 11800),
                 height = c(40, 70, 55, 60, 85), as = c(1.15, 1.06, 1.10, 1.07, 1.12))
    },
    "2" = data.frame(name = c("uracil", "caffeine", "phenol"), k = c(0, 3.50 * L$t_cp, 3.50),
                     n = c(3200, 9000, 11500), height = c(40, 65, 50), as = c(1.15, 1.20, 1.10)),
    "3" = data.frame(name = c("uracil", "benzylamine", "phenol"), k = c(0, 3.30 * L$t_bp76, 3.30),
                     n = c(3200, 6500, 11500), height = c(40, 30, 50), as = c(1.15, 1.25 + 0.6 * (L$t_bp76 - 0.36), 1.10)),
    "4" = data.frame(name = c("uracil", "benzylamine", "phenol"), k = c(0, 3.40 * L$t_bp27 + 0.02, 3.40),
                     n = c(3200, 5000, 11500), height = c(40, 32, 50), as = c(1.15, 1.30, 1.10)))
  pk$rt <- t0 * (1 + pk$k)
  pk$k <- NULL
  pk
}

#The windows of the named peaks of a demo method (preset "srm870" or "tanaka", its run): the retention range of every
#column of the design, +/- 3 %; target in the middle. data.frame(target, lo, hi) in the order of the preset's solutes.
.lcqc_ex_windows <- function(preset, run = "1") {
  d <- .lcqc_ex_design()
  rt <- if (identical(preset, "srm870")) {
    rows <- rbind(d$columns, d$replicate)
    vapply(seq_len(nrow(rows)), function(i) .lcqc_ex_srm870_peaks(rows[i, ])$rt, numeric(5))
  } else {
    vapply(d$lots$lot, function(l) .lcqc_ex_tanaka_peaks(l, run)$rt, numeric(nrow(.lcqc_ex_tanaka_peaks("DEMO-1", run))))
  }
  lo <- apply(rt, 1, min)
  hi <- apply(rt, 1, max)
  data.frame(target = round((lo + hi) / 2, 3), lo = round(lo * 0.97, 3), hi = round(hi * 1.03, 3))
}

#Writes one example chromatogram as an ANDI file: the peak table 'peaks' (see .lcqc_ex_chrom), the Sample ID (the
#serial number), the Sample Name and the injection time (UTC text).
.lcqc_ex_write <- function(peaks, file, serial, sample_name, injected, tmax, seed, method) {
  ch <- .lcqc_ex_chrom(peaks, tmax = tmax, seed = seed)
  lcqc_write_andi(ch, file, meta = list(sample_name = sample_name, sample_id = serial,
                                        injection_date_time_stamp = injected, dataset_date_time_stamp = injected,
                                        operator_name = "LCQC example",
                                        experiment_title = "LCQC example data (synthetic)", company_method_name = method,
                                        sample_type = "test mix", detector_name = "UV 254 nm", detector_unit = "mAU",
                                        source_file_reference = paste0("lcqc example, seed ", seed)))
}

#The files of one example set ("srm870-lot-A", "srm870-replicates", "tanaka") or of the history of a lot of the demo
#database ("history:DEMO-1"...), written into 'dir'. Returns the paths.
.lcqc_ex_write_set <- function(set, dir) {
  d <- .lcqc_ex_design()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  srm <- function(x, file, jitter = 0, injected = x$injected, seed = x$seed) {
    pk <- .lcqc_ex_seeded(seed + 7L, .lcqc_ex_srm870_peaks(x, jitter = jitter))
    .lcqc_ex_write(pk, file, x$serial, x$serial, injected, tmax = 12, seed = seed, method = "SRM 870")
  }
  if (set == "srm870-lot-A" || startsWith(set, "history:")) {
    lot <- if (set == "srm870-lot-A") "DEMO-A" else sub("^history:", "", set)
    cols <- d$columns[d$columns$lot == lot, , drop = FALSE]
    if (!nrow(cols)) stop("Unknown lot of the example data: ", lot, call. = FALSE)
    return(vapply(seq_len(nrow(cols)), function(i) {
      srm(cols[i, ], file.path(dir, paste0(cols$serial[i], ".cdf")))
    }, ""))
  }
  if (set == "srm870-replicates") {
    x <- d$replicate
    at <- as.POSIXct("2026-12-15 10:00:00", tz = "UTC") + (0:4) * 15 * 60
    return(vapply(1:5, function(i) {
      srm(x, file.path(dir, sprintf("%s-inj%d.cdf", x$serial, i)), jitter = 1,
          injected = format(at[i], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), seed = x$seed + i)
    }, ""))
  }
  if (set == "tanaka") {
    tk <- d$tanaka
    out <- character()
    for (i in seq_len(nrow(tk))) for (r in 1:4) {
      at <- as.POSIXct(paste(tk$tested_on[i], "09:00:00"), tz = "UTC") + (r - 1) * 40 * 60
      f <- file.path(dir, sprintf("%s-tanaka-run%d.cdf", tk$serial[i], r))
      .lcqc_ex_write(.lcqc_ex_tanaka_peaks(tk$lot[i], r), f, tk$serial[i],
                     sprintf("%s Tanaka run %d", tk$serial[i], r), format(at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                     tmax = if (r == 1) 9 else 7, seed = 2000L + 10L * i + r, method = paste("Tanaka run", r))
      out <- c(out, f)
    }
    return(out)
  }
  stop("Unknown example set: ", set, call. = FALSE)
}

#' @title Example data of LCQC
#'
#' @description The example sets shipped with LCQC: synthetic chromatograms (ANDI netCDF, \code{.cdf}) of the NIST
#' SRM 870 test mix and of the Tanaka test, made to show what the app does with a batch of columns, replicate
#' injections and test-mix profiles. They go with the demo database (\code{\link{lcqc_db_demo}}), whose lots and
#' columns they belong to. \code{lcqc_example_path()} gives the folder of a set, or copies it to a folder of yours.
#'
#' @param lang The language of \code{title} and \code{shows}: \code{"en"}, \code{"ru"} or \code{"tr"}.
#' @param set The name of an example set (\code{lcqc_examples()$name}).
#' @param copy_to \code{NULL}, or a folder: the files of the set are copied into \code{<copy_to>/<set>} (created;
#' files already there are replaced) and that folder is returned. Use it when the files must be in a writable place,
#' for example to run them as a batch.
#'
#' @return \code{lcqc_examples()}: a \code{data.frame}, one row per set: \code{name}, \code{title_en},
#' \code{title_ru}, \code{title_tr}, \code{title} and \code{shows} (what the set shows, in \code{lang}),
#' \code{folder} (the installed folder) and \code{n_files}. \code{lcqc_example_path()}: the folder of the set.
#'
#' @details The data are synthetic and deterministic (exponentially modified gaussian peaks with realistic retention,
#' plate numbers and tailing, baseline noise and a slight drift; data-raw/examples.R makes them): no customer data.
#' Every file names its column in the Sample ID, so a batch finds the serial numbers by itself.
#' \describe{
#'   \item{srm870-lot-A}{SRM 870 on the 10 columns of lot DEMO-A (DC18-0101 to DC18-0110), one file per column:
#'   DC18-0107 fails on the tailing of amitriptyline (As above 1.80). With the demo database: Database > Lots >
#'   DEMO-A > Test columns of this lot...}
#'   \item{srm870-replicates}{Five injections of column DC18-0025 (lot DEMO-3): the mean and percent RSD of every
#'   parameter of a replicate group.}
#'   \item{tanaka}{The four Tanaka runs of columns DC18-0004, DC18-0012 and DC18-0020 (lots DEMO-1, DEMO-2 and
#'   DEMO-3): the test-mix profile and radar of a column card (the demo database holds these analyses).}
#' }
#'
#' @seealso \code{\link{lcqc_db_demo}}, \code{\link{read_chrom}}, \code{\link{lcqc_batch_plan}}
#' @export
#'
#' @examples
#' lcqc_examples()[, c("name", "n_files", "title")]
#' f <- list.files(lcqc_example_path("srm870-lot-A"), full.names = TRUE)[1]
#' x <- read_chrom(f)
lcqc_examples <- function(lang = "en") {
  lang <- if (is.character(lang) && length(lang) == 1L && lang %in% c("en", "ru", "tr")) lang else "en"
  sets <- c("srm870-lot-A", "srm870-replicates", "tanaka")
  title <- list(
    en = c("SRM 870 test mix: a new lot of 10 columns (lot DEMO-A)",
           "SRM 870 test mix: 5 injections of one column",
           "Tanaka test: 4 runs for 3 columns of different lots"),
    ru = c("\u0422\u0435\u0441\u0442\u043e\u0432\u0430\u044f \u0441\u043c\u0435\u0441\u044c SRM 870: \u043d\u043e\u0432\u0430\u044f \u043f\u0430\u0440\u0442\u0438\u044f \u0438\u0437 10 \u043a\u043e\u043b\u043e\u043d\u043e\u043a (\u043f\u0430\u0440\u0442\u0438\u044f DEMO-A)",
           "\u0422\u0435\u0441\u0442\u043e\u0432\u0430\u044f \u0441\u043c\u0435\u0441\u044c SRM 870: 5 \u0432\u0432\u043e\u0434\u043e\u0432 \u043e\u0434\u043d\u043e\u0439 \u043a\u043e\u043b\u043e\u043d\u043a\u0438",
           "\u0422\u0435\u0441\u0442 \u0422\u0430\u043d\u0430\u043a\u0438: 4 \u0430\u043d\u0430\u043b\u0438\u0437\u0430 \u0434\u043b\u044f 3 \u043a\u043e\u043b\u043e\u043d\u043e\u043a \u0440\u0430\u0437\u043d\u044b\u0445 \u043f\u0430\u0440\u0442\u0438\u0439"),
    tr = c("SRM 870 test kar\u0131\u015f\u0131m\u0131: 10 kolonluk yeni bir lot (lot DEMO-A)",
           "SRM 870 test kar\u0131\u015f\u0131m\u0131: bir kolonun 5 enjeksiyonu",
           "Tanaka testi: farkl\u0131 lotlardan 3 kolon i\u00e7in 4 analiz"))
  shows <- list(
    en = c("A batch: one file per column, the serial number in the Sample ID. DC18-0107 fails on the tailing of amitriptyline (As above 1.80). With the demo database: Database > Lots > DEMO-A > Test columns of this lot...",
           "Replicate injections of column DC18-0025: the mean and %RSD of every parameter of a replicate group.",
           "The four Tanaka runs of columns DC18-0004, DC18-0012 and DC18-0020: the test-mix profile and the Tanaka radar on a column card."),
    ru = c("\u041f\u0430\u043a\u0435\u0442: \u043f\u043e \u043e\u0434\u043d\u043e\u043c\u0443 \u0444\u0430\u0439\u043b\u0443 \u043d\u0430 \u043a\u043e\u043b\u043e\u043d\u043a\u0443, \u0441\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440 \u0432 Sample ID. \u041a\u043e\u043b\u043e\u043d\u043a\u0430 DC18-0107 \u043d\u0435 \u043f\u0440\u043e\u0445\u043e\u0434\u0438\u0442 \u043f\u043e \u0430\u0441\u0438\u043c\u043c\u0435\u0442\u0440\u0438\u0438 \u0430\u043c\u0438\u0442\u0440\u0438\u043f\u0442\u0438\u043b\u0438\u043d\u0430 (As \u0432\u044b\u0448\u0435 1,80). \u0421 \u0434\u0435\u043c\u043e\u043d\u0441\u0442\u0440\u0430\u0446\u0438\u043e\u043d\u043d\u043e\u0439 \u0431\u0430\u0437\u043e\u0439 \u0434\u0430\u043d\u043d\u044b\u0445: \u0411\u0430\u0437\u0430 \u0434\u0430\u043d\u043d\u044b\u0445 > \u041f\u0430\u0440\u0442\u0438\u0438 > DEMO-A > \u0418\u0441\u043f\u044b\u0442\u0430\u0442\u044c \u043a\u043e\u043b\u043e\u043d\u043a\u0438 \u044d\u0442\u043e\u0439 \u043f\u0430\u0440\u0442\u0438\u0438...",
           "\u041f\u043e\u0432\u0442\u043e\u0440\u043d\u044b\u0435 \u0432\u0432\u043e\u0434\u044b \u043a\u043e\u043b\u043e\u043d\u043a\u0438 DC18-0025: \u0441\u0440\u0435\u0434\u043d\u0435\u0435 \u0438 %RSD \u043a\u0430\u0436\u0434\u043e\u0433\u043e \u043f\u0430\u0440\u0430\u043c\u0435\u0442\u0440\u0430 \u0433\u0440\u0443\u043f\u043f\u044b \u043f\u043e\u0432\u0442\u043e\u0440\u043d\u044b\u0445 \u0432\u0432\u043e\u0434\u043e\u0432.",
           "\u0427\u0435\u0442\u044b\u0440\u0435 \u0430\u043d\u0430\u043b\u0438\u0437\u0430 \u0442\u0435\u0441\u0442\u0430 \u0422\u0430\u043d\u0430\u043a\u0438 \u0434\u043b\u044f \u043a\u043e\u043b\u043e\u043d\u043e\u043a DC18-0004, DC18-0012 \u0438 DC18-0020: \u043f\u0440\u043e\u0444\u0438\u043b\u044c \u0442\u0435\u0441\u0442\u043e\u0432\u043e\u0439 \u0441\u043c\u0435\u0441\u0438 \u0438 \u043b\u0435\u043f\u0435\u0441\u0442\u043a\u043e\u0432\u0430\u044f \u0434\u0438\u0430\u0433\u0440\u0430\u043c\u043c\u0430 \u0422\u0430\u043d\u0430\u043a\u0438 \u0432 \u043a\u0430\u0440\u0442\u043e\u0447\u043a\u0435 \u043a\u043e\u043b\u043e\u043d\u043a\u0438."),
    tr = c("Toplu test: kolon ba\u015f\u0131na bir dosya, seri numaras\u0131 Sample ID alan\u0131nda. DC18-0107 amitriptilin kuyruklanmas\u0131 nedeniyle ba\u015far\u0131s\u0131z (As 1,80'in \u00fczerinde). Demo veritaban\u0131yla: Veritaban\u0131 > Lotlar > DEMO-A > Bu lotun kolonlar\u0131n\u0131 test et...",
           "DC18-0025 kolonunun tekrarlanan enjeksiyonlar\u0131: bir tekrar grubunun her parametresinin ortalamas\u0131 ve %RSD'si.",
           "DC18-0004, DC18-0012 ve DC18-0020 kolonlar\u0131n\u0131n d\u00f6rt Tanaka analizi: kolon kart\u0131nda test kar\u0131\u015f\u0131m\u0131 profili ve Tanaka radar\u0131."))
  folder <- vapply(sets, function(s) system.file("examples", s, package = "lcqc"), "", USE.NAMES = FALSE)
  n <- vapply(folder, function(f) if (nzchar(f)) length(list.files(f, pattern = "[.]cdf$")) else 0L, 0L,
              USE.NAMES = FALSE)
  data.frame(name = sets, title_en = title$en, title_ru = title$ru, title_tr = title$tr, title = title[[lang]],
             shows = shows[[lang]], folder = folder, n_files = n, stringsAsFactors = FALSE)
}

#' @rdname lcqc_examples
#' @export
lcqc_example_path <- function(set, copy_to = NULL) {
  ex <- lcqc_examples()
  if (!is.character(set) || length(set) != 1L || !set %in% ex$name) {
    stop("'set' must be one of: ", paste(ex$name, collapse = ", "), ".", call. = FALSE)
  }
  src <- ex$folder[ex$name == set]
  if (!nzchar(src) || !dir.exists(src)) stop("The example set ", set, " is not installed.", call. = FALSE)
  if (is.null(copy_to)) return(src)
  if (!is.character(copy_to) || length(copy_to) != 1L || is.na(copy_to)) stop("'copy_to' must be one folder.", call. = FALSE)
  dest <- file.path(copy_to, set)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  f <- list.files(src, full.names = TRUE)
  ok <- file.copy(f, file.path(dest, basename(f)), overwrite = TRUE)
  if (!all(ok)) stop("The example files could not be copied to ", dest, ".", call. = FALSE)
  dest
}

#' @title A demo database to try LCQC with
#'
#' @description Builds a database of the current schema with a short history, to try the Database tab with the
#' example data (\code{\link{lcqc_examples}}): a product, its SRM 870 release method with limits, the Tanaka
#' characterisation methods, a certificate template and signatory, three tested lots with certificates and a saved
#' control chart, and lot DEMO-A registered with its 10 columns untested, ready for the example batch
#' \code{"srm870-lot-A"}. Everything is synthetic.
#'
#' @param path The folder of the demo database (its file is \code{<path>/lcqc.sqlite}), or the path of the
#' \code{.sqlite} file.
#' @param overwrite \code{FALSE}: a database already there is refused (class \code{lcqc_demo_exists}). \code{TRUE}:
#' it is replaced, but only a demo database (its folder holds the file \code{LCQC-DEMO.txt} that this function
#' writes, and no other database); any other database is refused (class \code{lcqc_demo_not_demo}). Only what the
#' demo made is removed (the database file with its journal files, its archive and backup folders); other files of
#' the folder are left alone. A new demo database is built only in a new or empty folder: a folder holding other
#' files is refused (class \code{lcqc_demo_not_empty}).
#' @param history \code{TRUE} (default): with the tested lots, certificates, Tanaka runs and saved charts.
#' \code{FALSE}: only the registry, methods, template and signatory, and the untested columns of every lot (a few
#' seconds; for tests and for trying the example batch on an empty history).
#' @param progress \code{NULL}, or a function called before each step with \code{(i, n, text)} (an English text).
#' @param actor Who builds it (\code{\link{lcqc_db_actor}}): the login is registered as the signatory, so the
#' certificates of the demo can be approved by the person trying it.
#'
#' @return Invisibly, a \code{list}: \code{path} (the database file), \code{seconds}, and \code{counts}
#' (\code{lots}, \code{columns}, \code{analyses}, \code{batches}, \code{certificates}, \code{pending_requests},
#' \code{methods}, \code{trend_charts}).
#'
#' @details Built only with the package's public functions, as a user would: a product line and the product
#' DEMO-C18-150 (C18, 150 x 4.6 mm, 5 micrometres); an instrument and a bottle of SRM 870; the method "NIST SRM 870
#' column performance test" made from the test-mix preset (\code{\link{lcqc_db_method_from_testmix}}: the preset's
#' parameters as information specifications without limits, version 1) and version 2 with release limits on four of
#' them as if set from measured data (\code{\link{lcqc_db_method_spec_limits}}: k of ethylbenzene 2.85-3.25, the
#' methylene selectivity 1.470-1.540, plates of ethylbenzene at least 9000, asymmetry of amitriptyline at most 1.80);
#' the four Tanaka methods (information parameters only); a certificate template (its company is "LCQC demo columns"),
#' made the default; the actor as signatory. History: lots DEMO-1, DEMO-2 and DEMO-3 of 8 columns each, tested as
#' batches in July, September and November 2026 (\code{\link{lcqc_batch_plan}}, \code{\link{lcqc_batch_run}},
#' \code{\link{lcqc_db_batch_save}} with certificate requests); DC18-0013 fails on plates; lot DEMO-3 drifts upwards
#' in retention, so its points break the control limits of the saved chart of k (ethylbenzene), frozen on lots
#' DEMO-1 and DEMO-2; the certificates of every passed column are approved except the last two of DEMO-3, which wait
#' on the Approvals page; five columns of DEMO-1 are shipped. The Tanaka runs of DC18-0004, DC18-0012 and DC18-0020
#' are recorded with purpose "other". Lot DEMO-A holds DC18-0101 to DC18-0110, untested, and DEMO-3 also holds
#' DC18-0025 (the column of the replicate example). Saved control charts: k (ethylbenzene, frozen limits) and As
#' (amitriptyline, trial limits).
#'
#' The chromatograms of the history are made in a temporary folder with the same code as the example files and
#' processed by the headless engine; it takes under a minute on a usual computer (about 45 s on the development
#' computer; \code{history = FALSE}: a few seconds).
#'
#' @seealso \code{\link{lcqc_examples}}, \code{\link{lcqc_db_open}}
#' @export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("RSQLite", quietly = TRUE)) {
#'   d <- lcqc_db_demo(file.path(tempdir(), "LCQC demo"), history = FALSE)
#'   d$counts
#' }
#' }
lcqc_db_demo <- function(path, overwrite = FALSE, history = TRUE, progress = NULL, actor = lcqc_db_actor()) {
  .lcqc_need_db()
  t_start <- proc.time()[["elapsed"]]
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("'path' must be the folder of the demo database.", call. = FALSE)
  }
  w <- .lcqc_demo_where(path)
  file <- w$file
  folder <- w$folder
  marker <- file.path(folder, "LCQC-DEMO.txt")
  #(only what a demo made is ever removed - the database file with its journal files, its archive and backup folders -
  #never another file of the folder; the marker stays until it is written again)
  drop_own <- function() unlink(file.path(folder, setdiff(w$own, "LCQC-DEMO.txt")), recursive = TRUE, force = TRUE)
  if (file.exists(file)) {
    if (!isTRUE(overwrite)) {
      stop(structure(class = c("lcqc_demo_exists", "error", "condition"),
                     list(message = paste0("A database already exists at ", file, "."), call = NULL, path = file)))
    }
    if (!identical(w$state, "demo")) {
      stop(structure(class = c("lcqc_demo_not_demo", "error", "condition"),
                     list(message = paste0("The database at ", file, " is not a demo database, or its folder holds ",
                                           "another database: it is not replaced."), call = NULL, path = file)))
    }
    drop_own()
    if (file.exists(file)) stop("The demo database at ", file, " could not be removed (is it open?).", call. = FALSE)
  } else if (identical(w$state, "not_empty")) {
    stop(structure(class = c("lcqc_demo_not_empty", "error", "condition"),
                   list(message = paste0("The folder ", folder, " is not empty: the demo database is built only in a ",
                                         "new or empty folder."), call = NULL, path = file)))
  } else if (length(w$own)) {
    drop_own()                                                   #(what a demo build that stopped half-way left)
  }
  steps <- c("Creating the database", "Product, instrument and test mix", "SRM 870 method", "Tanaka methods",
             "Certificate template and signatory", "Lots and columns", "Lot DEMO-1", "Lot DEMO-2", "Lot DEMO-3",
             "Certificates", "Tanaka runs", "Control charts")
  if (!isTRUE(history)) steps <- steps[1:6]
  step <- function(i) if (is.function(progress)) progress(i, length(steps), steps[i])
  work <- tempfile("lcqc-demo-")
  dir.create(work, recursive = TRUE)
  on.exit(unlink(work, recursive = TRUE, force = TRUE), add = TRUE)
  d <- .lcqc_ex_design()
  ver <- as.character(utils::packageVersion("lcqc"))
  colum <- list(len_mm = 150, id_mm = 4.6, dp_um = 5)
  why <- "LCQC demo database"

  step(1)
  db <- lcqc_db_create(file, db_name = "LCQC demo", actor = actor)
  writeLines(c("LCQC demo database (synthetic data), made by lcqc_db_demo().",
               "lcqc_db_demo(overwrite = TRUE) replaces it only while this file is here."), marker, useBytes = TRUE)

  step(2)
  line <- lcqc_db_line_save(db, list(name = "Demo C18", serial_pattern = "DC18-####",
                                     notes = "Demo product line (synthetic data)"))
  inst <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1 (demo)", model = "Demo LC",
                                                       qualified_until = "2031-12-31", qualification_ref = "OQ-DEMO-01"))
  mix <- lcqc_db_register_save(db, "test_mix", list(name = "NIST SRM 870", lot_number = "SRM870-DEMO",
                                                    expires_on = "2031-12-31",
                                                    composition = "uracil; toluene; ethylbenzene; quinizarin; amitriptyline"))

  step(3)
  #(the detection: an amplitude threshold of 1 mAU and a signal-to-noise ratio of at least 10, so that the noise of the
  #baseline gives no peaks; every peak above them is detected, as a release method needs)
  settings <- list(lcqc_version = ver, pdet = list(amp_thres_manual = list(value = TRUE), amp_manual = list(value = 1),
                                                   rej = list(sn = list(value = 10))))
  #(the windows of the named peaks: from the retention range of the columns made so far, +/- 3 %, as the lab would
  #set them after its first lots; the preset's +/- 3 % around one run would lose the peaks of a drifting lot)
  windows <- function(version, preset, run) {
    w <- .lcqc_ex_windows(preset, run)
    def0 <- lcqc_db_method_definition(db, version)
    pk <- def0$peaks[, intersect(c("uid", "seq", "name", "name_ru", "name_tr", "role", "id_by", "target", "lo", "hi",
                                   "pick", "required", "on_certificate"), names(def0$peaks)), drop = FALSE]
    pk$target <- w$target
    pk$lo <- w$lo
    pk$hi <- w$hi
    lcqc_db_method_definition_save(db, version, peaks = pk, row_version = def0$version$row_version)
  }
  mean_row <- d$columns[1, ]
  pk <- .lcqc_ex_srm870_peaks(mean_row)
  sm <- function(pk) list(peaks = data.frame(peak_no = seq_len(nrow(pk)), rt = pk$rt, area = pk$height),
                          results = data.frame(metric = "t0", peak_no = 0, value = d$t0))
  srm <- lcqc_db_method_from_testmix(db, "srm870", "1", settings = settings, summary = sm(pk),
                                     conditions = list(mix = "NIST SRM 870"))
  windows(srm$version_id, "srm870", "1")
  lcqc_db_method_version_status(db, srm$version_id, "approved")
  v1 <- lcqc_db_method_definition(db, srm$version_id)
  lim <- list(k = c(2.85, 3.25), k_ratio = c(1.470, 1.540), N_USP = c(9000, NA), As = c(NA, 1.80))
  ami <- lcqc_testmix_lineage("srm870", "1", "amitriptyline")
  sp <- v1$specs
  pid <- function(uid) v1$peaks$lineage_uid[match(uid, v1$peaks$uid)]
  first <- TRUE
  v2 <- NULL
  for (m in names(lim)) {
    r <- sp[sp$metric == m, , drop = FALSE]
    if (m == "As") r <- r[pid(r$peak_uid) == ami, , drop = FALSE]
    v2 <- lcqc_db_method_spec_limits(db, r$uid[1], lower = lim[[m]][1], upper = lim[[m]][2], severity = "release",
                               on_certificate = 1L, reason = "Release limits from the first production columns",
                               basis = "natural process limits", into_draft = !first)
    first <- FALSE
  }
  v2 <- v2$version_id
  lcqc_db_method_version_status(db, v2, "approved")
  def <- lcqc_db_method_definition(db, v2)
  prod <- lcqc_db_product_save(db, list(part_number = "DEMO-C18-150", name = "Demo C18, 150 x 4.6 mm, 5 \u00b5m",
                                        line = line, length_mm = 150, id_mm = 4.6, particle_um = 5,
                                        default_method = srm$method_id))

  step(4)
  tk <- lapply(1:4, function(r) {
    pk <- .lcqc_ex_tanaka_peaks("DEMO-1", r)
    m <- lcqc_db_method_from_testmix(db, "tanaka", as.character(r), settings = settings, summary = sm(pk))
    windows(m$version_id, "tanaka", r)
    lcqc_db_method_version_status(db, m$version_id, "approved")
    list(version_id = m$version_id, def = lcqc_db_method_definition(db, m$version_id))
  })

  step(5)
  lay <- lcqc_template_layout()
  lay$company$name <- list(en = "LCQC demo columns", ru = "LCQC demo columns", tr = "LCQC demo columns")
  lay$company$address <- list(en = c("Example data only", "Not a real company"))
  tpl <- lcqc_db_template_save(db, list(name = "Demo column certificate", layout = lay,
                                        notes = "Template of the LCQC demo database"))
  lcqc_db_template_status(db, tpl$tversion_id, "approved", confirm = "placeholder")
  lcqc_db_cert_settings(db, list(default_template = tpl$template_id), reason = why)
  who <- .lcqc_txt1(actor$name)
  if (is.na(who) || !nzchar(who)) who <- sub("^.*[\\/]", "", actor$login)
  lcqc_db_signatory_save(db, actor$login, display_name = who,
                         title = list(en = "QC Manager", ru = "\u041d\u0430\u0447\u0430\u043b\u044c\u043d\u0438\u043a \u041e\u0422\u041a",
                                      tr = "Kalite Kontrol M\u00fcd\u00fcr\u00fc"),
                         reason = why)

  step(6)
  for (i in seq_len(nrow(d$lots))) {
    L <- d$lots[i, ]
    lot <- lcqc_db_lot_save(db, list(lot_number = L$lot, line = line, material = "C18 bonded silica, 5 \u00b5m (demo)",
                                     manufactured_on = L$manufactured_on))
    s <- d$columns$serial[d$columns$lot == L$lot]   #(without the history, the columns of DEMO-1 to DEMO-3 stay untested)
    if (L$lot == "DEMO-3") s <- c(s, d$replicate$serial)
    lcqc_db_columns_add(db, s, product = prod, lot = lot, packed_on = as.Date(L$manufactured_on) + 3,
                        station = "S1", hardware_lot = "HW-DEMO")
  }

  if (isTRUE(history)) {
    requests <- list()
    for (j in 1:3) {
      step(6 + j)
      lot <- d$lots$lot[j]
      dir <- file.path(work, lot)
      .lcqc_ex_write_set(paste0("history:", lot), dir)
      plan <- lcqc_batch_plan(dir, db = db, lot = lot, version = v2)
      b <- lcqc_batch_run(plan, def, file.path(work, paste0("batch-", j)))
      s <- lcqc_db_batch_save(db, b, instrument = inst, test_mix = mix, analyst = "Demo analyst", request = TRUE,
                              langs = "en")
      rq <- s$requests
      requests[[j]] <- rq$request_id[!is.na(rq$request_id)]
    }

    step(10)
    ids <- unlist(requests)
    keep <- utils::tail(requests[[3]], 2L)                        #(waiting on the Approvals page)
    lcqc_db_certificate_approve(db, setdiff(ids, keep), reason = "Demo")
    certified <- lcqc_db_certificates(db, lot = "DEMO-1", status = "issued")
    ship <- setdiff(intersect(d$columns$serial[d$columns$lot == "DEMO-1"], certified$serial), d$tanaka$serial)
    if (length(ship)) lcqc_db_ship(db, utils::head(ship, 5L), order_ref = "SO-DEMO-1001")

    step(11)
    for (i in seq_len(nrow(d$tanaka))) for (r in 1:4) {
      x <- d$tanaka[i, ]
      at <- as.POSIXct(paste(x$tested_on, "09:00:00"), tz = "UTC") + (r - 1) * 40 * 60
      f <- file.path(work, sprintf("%s-tanaka-run%d.cdf", x$serial, r))
      .lcqc_ex_write(.lcqc_ex_tanaka_peaks(x$lot, r), f, x$serial, sprintf("%s Tanaka run %d", x$serial, r),
                     format(at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), tmax = if (r == 1) 9 else 7,
                     seed = 2000L + 10L * i + r, method = paste("Tanaka run", r))
      run <- lcqc_process(f, tk[[r]]$def$settings, method = tk[[r]]$def, column = colum)
      lf <- lcqc_run_write(run, sub("[.]cdf$", ".lcqc", f))
      lcqc_db_record(db, lf, column = x$serial, purpose = "other", method_version = tk[[r]]$version_id,
                     instrument = inst, analyst = "Demo analyst")
    }

    step(12)
    eb <- lcqc_testmix_lineage("srm870", "1", "ethylbenzene")
    cc <- lcqc_db_control_chart(db, prod, "k", list(by = "named", lineage = eb))
    base <- cc$points$uid[cc$points$lot_number %in% c("DEMO-1", "DEMO-2") & !is.na(cc$points$value)]
    cc <- lcqc_db_control_chart(db, prod, "k", list(by = "named", lineage = eb), limits = list(baseline_uids = base))
    lcqc_db_trend_charts(db, prod, list(
      list(metric = "k", peak_lineage = eb, chart = "columns", x = "date", rules = c(1L, 2L, 3L), include_failed = TRUE,
           limits = cc$freeze),
      list(metric = "As", peak_lineage = ami, chart = "columns", x = "date", rules = c(1L, 2L, 3L),
           include_failed = TRUE)),
      reason = "Limits frozen on lots DEMO-1 and DEMO-2")
  }

  n <- lcqc_db_read(db, function(con) {
    q <- function(sql) DBI::dbGetQuery(con, sql)[[1]]
    list(lots = q("SELECT COUNT(*) FROM lot"), columns = q("SELECT COUNT(*) FROM lc_column"),
         analyses = q("SELECT COUNT(*) FROM analysis"), batches = q("SELECT COUNT(*) FROM batch_run"),
         certificates = q("SELECT COUNT(*) FROM certificate"),
         pending_requests = q("SELECT COUNT(*) FROM cert_request WHERE status = 'pending'"),
         methods = q("SELECT COUNT(*) FROM test_method"))
  })
  n$trend_charts <- length(lcqc_db_trend_charts(db, prod)$charts)
  invisible(list(path = db$path, seconds = proc.time()[["elapsed"]] - t_start, counts = n))
}

#What the folder of a demo database holds (also the app's Open the demo database... dialog): list(state, file,
#folder, own, other). state: "none" (no path), "new" (no database there and the folder missing, empty, or holding only
#what a demo build that stopped half-way left beside its marker), "demo" (a demo database: the marker LCQC-DEMO.txt
#and no other database in the folder), "other" (a database that is not a demo, or a demo beside another database:
#never replaced) or "not_empty" (no database there, but other files: never built there). own: the entries a demo
#makes (the database file with its journal files, the archive and backup folders, the probes of the database code and
#the marker) - the only ones a rebuild removes; other: every other entry.
.lcqc_demo_where <- function(path) {
  p <- if (is.character(path) && length(path) >= 1L) trimws(path[1]) else NA_character_
  if (is.na(p) || !nzchar(p)) {
    return(list(state = "none", file = NA_character_, folder = NA_character_, own = character(), other = character()))
  }
  file <- if (grepl("[.]sqlite$", p, ignore.case = TRUE)) p else file.path(p, "lcqc.sqlite")
  folder <- dirname(file)
  e <- if (dir.exists(folder)) list.files(folder, all.files = TRUE, no.. = TRUE) else character()
  b <- basename(file)
  mine <- tolower(e) %in% tolower(c(b, paste0(b, c("-wal", "-shm", "-journal")), "lcqc-archive", "lcqc-backups",
                                    "LCQC-DEMO.txt")) | grepl("^[.]lcqc-", e)
  demo <- "lcqc-demo.txt" %in% tolower(e)
  other <- e[!mine]
  state <- if (file.exists(file)) {
    if (demo && !any(grepl("[.]sqlite$", other, ignore.case = TRUE))) "demo" else "other"
  } else if (!length(other) && (demo || all(grepl("^[.]lcqc-", e)))) "new" else "not_empty"
  list(state = state, file = file, folder = folder, own = e[mine], other = other)
}
