# utils/decon_time.R
# Rough run time of a deconvolution (tab 6), shown before it starts.
#
# chrom_icf() fits every modelled peak group once per model and optimization
# method. One fit takes about
#   DECON_FIT_COEF[model, method] * (points / 1000)^DECON_FIT_EXP["n"] * peaks^DECON_FIT_EXP["k"]
# seconds (points: data points of the group; peaks: peaks in the group).
# The values come from timing all 1024 fits of the bundled examples with all
# models and optimization methods (exgc_shim1, exgc1, exlc1, exlc5, simlc1,
# exlc_shim1-4; a gamma regression on the log scale): the totals of the
# examples come out between 0.9 and 1.8 times the measured times (exgc_shim1
# at the app's defaults: 15 min estimated, 16 min measured). decon_speed()
# scales this to the computer the app runs on with a short timing of a
# similar fit.

DECON_MODELS <- c("gs", "egh", "emg", "etg")                     # the order chrom_icf() fits them in
DECON_OPTMETS <- c("Nelder-Mead", "BFGS", "L-BFGS-B", "SANN")
DECON_FIT_COEF <- matrix(c(0.0452, 0.0266, 0.0477, 0.533,
                           0.0961, 0.0401, 0.0699, 0.546,
                           0.113,  0.0766, 0.126,  0.714,
                           0.325,  0.234,  0.738,  1.1), nrow = 4, byrow = TRUE,
                         dimnames = list(DECON_MODELS, DECON_OPTMETS))
DECON_FIT_EXP <- c(n = 0.31, k = 1.9)
DECON_REF_PROBE <- 0.18   # seconds decon_speed_probe() took where the values above were measured

# Estimated time above which Apply Deconvolution asks first (Change settings / Run anyway)
DECON_LONG_SEC <- 120

# Peaks that can be deconvolved: those of fused groups of 2-5 peaks, and the
# single (baseline-resolved) peaks when they are modelled ('modres'); groups of
# more than 5 peaks are never modelled. Manually excluded peaks ('excl') are left out.
decon_eligible_peaks <- function(pe, modres, excl = integer(0)) {
  if (is.null(pe) || !nrow(pe) || !all(c("group", "peak") %in% colnames(pe))) return(integer(0))
  size <- as.vector(table(pe$group)[as.character(pe$group)])
  ok <- (size >= 2 & size <= 5) | (isTRUE(modres) & size == 1)
  pe$peak[ok & !pe$peak %in% excl]
}

# The fits chrom_icf() will run for the chosen peaks, in its order (group,
# model, optimization method), with the estimated seconds of each ('speed':
# decon_speed()). Zero rows when nothing is modelled.
decon_fit_plan <- function(pe, peaks, method, optmet, modres, speed = 1) {
  none <- data.frame(group = numeric(0), model = character(0), optmet = character(0), sec = numeric(0))
  if (is.null(pe) || !nrow(pe) || !all(c("group", "peak") %in% colnames(pe))) return(none)
  models <- if (any(method %in% "all")) DECON_MODELS else DECON_MODELS[DECON_MODELS %in% method]
  opts <- if (any(optmet %in% "all")) DECON_OPTMETS else unique(optmet[optmet %in% DECON_OPTMETS])
  grps <- sort(unique(pe$group[pe$peak %in% decon_eligible_peaks(pe, modres) & pe$peak %in% peaks]))
  if (!length(grps) || !length(models) || !length(opts)) return(none)
  rows <- lapply(grps, function(g) {
    gp <- pe[pe$group == g, , drop = FALSE]
    npts <- if (all(c("ind_starts", "ind_ends") %in% colnames(gp))) max(gp$ind_ends, na.rm = TRUE) - min(gp$ind_starts, na.rm = TRUE) + 1 else 100
    if (!is.finite(npts) || npts < 1) npts <- 100
    f <- expand.grid(optmet = opts, model = models, stringsAsFactors = FALSE)
    f$sec <- DECON_FIT_COEF[cbind(f$model, f$optmet)] * (npts / 1000)^DECON_FIT_EXP[["n"]] * nrow(gp)^DECON_FIT_EXP[["k"]] * speed
    data.frame(group = g, model = f$model, optmet = f$optmet, sec = f$sec)
  })
  do.call(rbind, rows)
}

# A short fit like those of a deconvolution (three fused Gaussian peaks,
# Nelder-Mead): its time compared with DECON_REF_PROBE gives the speed of
# this computer (two runs of about 0.2 s; the faster one is used).
decon_speed_probe <- function() {
  t <- seq(0, 1, length.out = 800)
  y <- exp(-((t - 0.40) / 0.05)^2) + 0.6 * exp(-((t - 0.50) / 0.05)^2) + 0.3 * exp(-((t - 0.60) / 0.06)^2)
  pen <- function(p) mean(abs(y - p[1] * exp(-((t - p[2]) / p[3])^2) - p[4] * exp(-((t - p[5]) / p[6])^2) - p[7] * exp(-((t - p[8]) / p[9])^2)))
  p0 <- c(0.9, 0.41, 0.06, 0.5, 0.49, 0.06, 0.4, 0.61, 0.05)
  min(vapply(1:2, function(i) system.time(stats::optim(p0, pen, method = "Nelder-Mead", control = list(maxit = 2000)))[["elapsed"]], numeric(1)))
}

# Speed factor of this computer (1 = where the estimate was measured; 2 = half
# as fast), measured once per R session and kept within 0.5-5.
decon_speed <- local({
  val <- NULL
  function() {
    if (is.null(val)) {
      p <- tryCatch(decon_speed_probe(), error = function(e) NA_real_)
      val <<- if (is.finite(p) && p > 0) min(max(p / DECON_REF_PROBE, 0.5), 5) else 1
    }
    val
  }
})

# Whole minutes for the messages ('about %d min'); 0 when under a minute.
decon_minutes <- function(sec) if (!is.finite(sec) || sec < 60) 0L else as.integer(floor(sec / 60 + 0.5))
