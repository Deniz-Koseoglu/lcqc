#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#CONTROL CHARTS AND CAPABILITY (Phase 6 part 1, design/phase6_trending_exports_testmixes_spec.md 2.2): the
#individuals and moving-range chart (Shewhart I-MR; ISO 7870-2:2023; Montgomery), the run rules numbered as Nelson
#(1984, J. Qual. Technol. 16:237-239), process capability (ISO 22514-2) with the Bissell (1990) interval of Cpk, and
#the lot table with one-way random-effects variance components. Pure functions, no database.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The constants of the I-MR chart (moving ranges of two points): sigma = MR-bar / d2, MR upper limit = D4 * MR-bar.
.lcqc_spc_d2 <- 1.128
.lcqc_spc_D4 <- 3.267

#Indices of 'x' (1..n) given as a logical vector of length n or as integers; NULL stays NULL.
.lcqc_spc_index <- function(sel, n, what) {
  if (is.null(sel)) return(NULL)
  if (is.logical(sel)) {
    if (length(sel) != n) stop("'", what, "' must be a logical vector as long as 'x', or indices.", call. = FALSE)
    return(which(sel %in% TRUE))
  }
  i <- suppressWarnings(as.integer(sel))
  i <- i[!is.na(i)]
  if (any(i < 1L | i > n)) stop("'", what, "' must be indices of 'x' (1 to ", n, ").", call. = FALSE)
  sort(unique(i))
}

#The run rules checked.
.lcqc_spc_rules_arg <- function(rules) {
  r <- suppressWarnings(as.integer(unlist(rules)))
  if (anyNA(r) || any(!r %in% 1:8)) stop("'rules' must be rule numbers 1 to 8 (Nelson).", call. = FALSE)
  sort(unique(r))
}

#The run rules (Nelson numbering) on values v (no NA, in order) with a centre and a sigma: a logical matrix
#length(v) x 8 (columns "1".."8"); a point is marked with the rules it completes (the last point of a run). Rules not
#in 'rules' stay FALSE; nothing is marked when sigma is not positive.
#  1 one point beyond 3 sigma; 2 nine in a row on one side of the centre; 3 six in a row steadily rising or falling;
#  4 fourteen in a row alternating up and down; 5 two of three beyond 2 sigma, same side (the last one among them);
#  6 four of five beyond 1 sigma, same side (the last one among them); 7 fifteen in a row within 1 sigma;
#  8 eight in a row beyond 1 sigma, either side.
.lcqc_spc_rule_hits <- function(v, center, sigma, rules = 1:8) {
  n <- length(v)
  hit <- matrix(FALSE, n, 8L, dimnames = list(NULL, as.character(1:8)))
  if (!n || !is.finite(center) || !is.finite(sigma) || sigma <= 0) return(hit)
  z <- (v - center) / sigma
  run <- function(cond) {
    r <- integer(n)
    k <- 0L
    for (i in seq_len(n)) {
      k <- if (isTRUE(cond[i])) k + 1L else 0L
      r[i] <- k
    }
    r
  }
  side <- sign(z)
  hit[, 1] <- abs(z) > 3
  hit[, 2] <- run(side > 0) >= 9L | run(side < 0) >= 9L
  d <- c(NA, diff(v))
  hit[, 3] <- run(d > 0) >= 5L | run(d < 0) >= 5L
  alt <- integer(n)
  for (i in seq_len(n)[-1]) {
    s <- sign(d[i])
    alt[i] <- if (s == 0) 0L else if (i > 2L && alt[i - 1L] > 0L && s == -sign(d[i - 1L])) alt[i - 1L] + 1L else 1L
  }
  hit[, 4] <- alt >= 13L
  win <- function(k, lim, need) {
    up <- dn <- logical(n)
    for (i in seq_len(n)) {
      w <- max(1L, i - k + 1L):i
      up[i] <- z[i] > lim && sum(z[w] > lim) >= need
      dn[i] <- z[i] < -lim && sum(z[w] < -lim) >= need
    }
    up | dn
  }
  hit[, 5] <- win(3L, 2, 2L)
  hit[, 6] <- win(5L, 1, 4L)
  hit[, 7] <- run(abs(z) < 1) >= 15L
  hit[, 8] <- run(abs(z) > 1) >= 8L
  hit[, setdiff(1:8, rules)] <- FALSE
  hit
}

#Out of specification: the values rounded half up to the specification's decimals, then compared with the limits as
#they are (inclusive or not), exactly as lcqc_spec_eval() gives verdicts (a limit may carry more decimals than are
#printed). NA values are not out.
.lcqc_spc_oos <- function(x, lower = NA, upper = NA, decimals = NA, lower_incl = TRUE, upper_incl = TRUE) {
  x <- as.numeric(x)
  lo <- suppressWarnings(as.numeric(lower)[1])
  up <- suppressWarnings(as.numeric(upper)[1])
  d <- suppressWarnings(as.numeric(decimals)[1])
  xr <- if (is.na(d)) x else lcqc_round_half_up(x, d)
  out <- rep(FALSE, length(x))
  ok <- !is.na(xr)
  if (!is.na(lo)) out[ok] <- out[ok] | (if (isTRUE(lower_incl)) xr[ok] < lo else xr[ok] <= lo)
  if (!is.na(up)) out[ok] <- out[ok] | (if (isTRUE(upper_incl)) xr[ok] > up else xr[ok] >= up)
  out
}

#' @title Individuals and moving-range control chart
#'
#' @description The statistics of a Shewhart individuals and moving-range (I-MR) chart of values in test order:
#' centre line, control limits and zones from a baseline, the run rules (Nelson numbering) each point completes,
#' points out of specification, and the capability of the values.
#'
#' @param x Numeric values in test order (\code{NA}: a point without a value; it is skipped).
#' @param baseline The points the limits are computed from: \code{NULL} (default: the first \code{min(25, n)} points
#' with a value that are not excluded), a logical vector as long as \code{x}, or indices.
#' @param limits \code{NULL} (trial limits from the baseline), or frozen limits \code{list(center, sigma, mr_bar, n)}
#' (as set with \code{\link{lcqc_db_trend_charts}}): used as they are, whatever the values; \code{n} is the size of
#' the baseline they were set from.
#' @param rules The run rules checked (1 to 8, Nelson numbering; see \code{lcqc_labels(lang, "spc_rule")}). Default
#' 1, 2 and 3.
#' @param lower,upper The specification limits (\code{NA}: none).
#' @param decimals The decimals of the specification: values and limits are rounded half up to them
#' (\code{\link{lcqc_round_half_up}}) before they are compared, as verdicts are. \code{NA}: not rounded.
#' @param min_points No control limits with fewer baseline points (default 8).
#' @param provisional_below Limits from fewer baseline points are provisional (default 20).
#' @param exclude Points excluded from the baseline (a logical vector or indices).
#' @param lower_incl,upper_incl Whether a value equal to the limit is within the specification (default \code{TRUE}).
#'
#' @return An object of class \code{lcqc_spc}: a list with
#' \describe{
#'   \item{points}{\code{data.frame(i, value, baseline, excluded, mr, mr_out, rules, ooc, oos)}: \code{mr} the
#'   moving range to the previous point with a value, \code{mr_out} above the MR upper limit, \code{rules} the run
#'   rules the point completes (\code{"1,5"}; \code{""} none), \code{ooc} out of control (a rule hit), \code{oos} out
#'   of specification. Out of control and out of specification are different questions and are marked separately.}
#'   \item{limits}{\code{list(center, sigma, mr_bar, ucl, lcl, z1_lower, z1_upper, z2_lower, z2_upper, mr_ucl, mr_lcl,
#'   n, n_mr, shown, provisional, frozen, d2, D4)}: \code{sigma} = \code{mr_bar / d2} (d2 = 1.128), limits at
#'   centre +/- 3 sigma, zones at +/- 1 and 2 sigma, MR upper limit \code{D4 * mr_bar} (D4 = 3.267). \code{shown} is
#'   \code{FALSE} below \code{min_points} baseline points (then the limits are \code{NA} and no rule is checked);
#'   \code{provisional} below \code{provisional_below}.}
#'   \item{rules}{The rules checked.}
#'   \item{capability}{\code{\link{lcqc_capability}} of the values with sigma within from the chart, or \code{NULL}
#'   without specification limits.}
#'   \item{notes}{Codes of \code{lcqc_labels(lang, "spc_stat")}: \code{"no_limits"}, \code{"provisional"},
#'   \code{"no_variation"}.}
#'   \item{n}{The number of points with a value.}
#' }
#'
#' @details The moving ranges of the baseline are those between consecutive points (with values) that are both in the
#' baseline. A point excluded from the baseline is still drawn and checked against the rules.
#'
#' @seealso \code{\link{lcqc_capability}}, \code{\link{lcqc_db_control_chart}}
#' @export
#'
#' @examples
#' x <- c(10.2, 9.8, 10.1, 10.0, 9.9, 10.3, 10.1, 9.7, 10.0, 10.2, 11.5)
#' s <- lcqc_spc(x, lower = 9, upper = 11, decimals = 1)
#' s$limits[c("center", "sigma", "ucl", "lcl")]
#' s$points[s$points$ooc | s$points$oos, ]
lcqc_spc <- function(x, baseline = NULL, limits = NULL, rules = c(1, 2, 3), lower = NA, upper = NA, decimals = NA,
                     min_points = 8L, provisional_below = 20L, exclude = NULL, lower_incl = TRUE, upper_incl = TRUE) {
  x <- suppressWarnings(as.numeric(x))
  n <- length(x)
  rules <- .lcqc_spc_rules_arg(rules)
  ok <- is.finite(x)
  excl <- .lcqc_spc_index(exclude, n, "exclude") %||% integer()
  B <- if (is.null(baseline)) utils::head(setdiff(which(ok), excl), 25L) else
    setdiff(intersect(.lcqc_spc_index(baseline, n, "baseline"), which(ok)), excl)
  in_b <- seq_len(n) %in% B
  vi <- which(ok)
  mr <- rep(NA_real_, n)
  if (length(vi) > 1L) mr[vi[-1]] <- abs(diff(x[vi]))
  mr_b <- if (length(vi) > 1L) mr[vi[-1]][in_b[vi[-1]] & in_b[vi[-length(vi)]]] else numeric()
  num <- function(v) suppressWarnings(as.numeric(unlist(v))[1]) %|na|% NA_real_
  frozen <- !is.null(limits)
  if (frozen) {
    center <- num(limits$center)
    sigma <- num(limits$sigma)
    mr_bar <- num(limits$mr_bar)
    if (is.na(sigma) && !is.na(mr_bar)) sigma <- mr_bar / .lcqc_spc_d2
    if (is.na(mr_bar) && !is.na(sigma)) mr_bar <- sigma * .lcqc_spc_d2
    nb <- suppressWarnings(as.integer(num(limits$n)))
    if (is.na(nb)) nb <- length(B)
  } else {
    center <- if (length(B)) mean(x[B]) else NA_real_
    mr_bar <- if (length(mr_b)) mean(mr_b) else NA_real_
    sigma <- mr_bar / .lcqc_spc_d2
    nb <- length(B)
  }
  shown <- nb >= min_points && is.finite(center) && is.finite(sigma)
  provisional <- shown && nb < provisional_below
  lim <- function(k) if (shown) center + k * sigma else NA_real_
  limits_out <- list(center = center, sigma = sigma, mr_bar = mr_bar, ucl = lim(3), lcl = lim(-3), z1_lower = lim(-1),
                     z1_upper = lim(1), z2_lower = lim(-2), z2_upper = lim(2),
                     mr_ucl = if (shown) .lcqc_spc_D4 * mr_bar else NA_real_, mr_lcl = if (shown) 0 else NA_real_,
                     n = as.integer(nb), n_mr = length(mr_b), shown = shown, provisional = provisional, frozen = frozen,
                     d2 = .lcqc_spc_d2, D4 = .lcqc_spc_D4)
  hits <- matrix(FALSE, n, 8L)
  if (shown && length(vi)) hits[vi, ] <- .lcqc_spc_rule_hits(x[vi], center, sigma, rules)
  rule_txt <- apply(hits, 1L, function(h) paste(which(h), collapse = ","))
  if (!n) rule_txt <- character()
  pts <- data.frame(i = seq_len(n), value = x, baseline = in_b, excluded = seq_len(n) %in% excl, mr = mr,
                    mr_out = shown & !is.na(mr) & mr > limits_out$mr_ucl, rules = rule_txt,
                    ooc = rowSums(hits) > 0, oos = .lcqc_spc_oos(x, lower, upper, decimals, lower_incl, upper_incl),
                    stringsAsFactors = FALSE)
  notes <- c(if (!shown) "no_limits", if (provisional) "provisional", if (isTRUE(sigma == 0)) "no_variation")
  has_spec <- !is.na(num(lower)) || !is.na(num(upper))
  cap <- if (has_spec) {
    lcqc_capability(x[ok], lower = lower, upper = upper, sigma_within = if (is.finite(sigma)) sigma else NULL,
                    decimals = decimals, lower_incl = lower_incl, upper_incl = upper_incl)
  }
  structure(list(points = pts, limits = limits_out, rules = rules, capability = cap, notes = as.character(notes),
                 n = sum(ok)), class = "lcqc_spc")
}

#' @title Process capability
#'
#' @description Cp, Cpk, Pp and Ppk of values against specification limits (ISO 22514-2), the Bissell interval of
#' Cpk, the points observed out of specification and the share expected under a normal model.
#'
#' @param x Numeric values (\code{NA} dropped), in test order when \code{sigma_within} is not given.
#' @param lower,upper The specification limits (\code{NA}: none; one limit gives the one-sided indices and no Cp or
#' Pp).
#' @param sigma_within The short-term sigma (from the control chart). \code{NULL}: the mean moving range of \code{x}
#' (in the order given) divided by d2 = 1.128.
#' @param decimals The decimals of the specification, for the observed count (values and limits rounded half up, as
#' verdicts are). \code{NA}: not rounded.
#' @param conf The confidence level of the Cpk interval (default 0.95).
#' @param lower_incl,upper_incl Whether a value equal to the limit is within the specification.
#'
#' @return A \code{list(n, mean, sd, sigma_within, lower, upper, cp, cpk, cpk_lower, cpk_upper, pp, ppk, conf, n_oos,
#' pct_oos, ppm, shapiro_p, shown, notes)}: \code{sd} the overall sample SD (for Pp, Ppk and the expected share),
#' \code{cpk_lower}/\code{cpk_upper} Cpk +/- z sqrt(1/(9n) + Cpk^2/(2(n - 1))) (Bissell 1990), \code{n_oos} and
#' \code{pct_oos} observed out of specification, \code{ppm} expected out of specification (parts per million) from
#' the mean and \code{sd}, \code{shapiro_p} the Shapiro-Wilk p (3 to 5000 values). \code{shown} is \code{FALSE}
#' below 10 values (the indices are then \code{NA}). \code{notes}: codes of \code{lcqc_labels(lang, "spc_stat")}:
#' \code{"spec_none"} (no limit), \code{"too_few"} (n < 10), \code{"few_points"} (n < 25), \code{"not_normal"}
#' (p < 0.05: Cpk may mislead), \code{"no_variation"}.
#'
#' @seealso \code{\link{lcqc_spc}}
#' @export
#'
#' @examples
#' set.seed(1)
#' x <- rnorm(30, 10, 0.2)
#' cap <- lcqc_capability(x, lower = 9.4, upper = 10.6, decimals = 1)
#' cap[c("cp", "cpk", "cpk_lower", "cpk_upper", "pp", "ppk")]
lcqc_capability <- function(x, lower = NA, upper = NA, sigma_within = NULL, decimals = NA, conf = 0.95,
                            lower_incl = TRUE, upper_incl = TRUE) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  n <- length(x)
  lo <- suppressWarnings(as.numeric(lower)[1])
  up <- suppressWarnings(as.numeric(upper)[1])
  if (!is.na(lo) && !is.na(up) && lo > up) stop("'lower' must not be above 'upper'.", call. = FALSE)
  if (!is.numeric(conf) || length(conf) != 1L || !(conf > 0 && conf < 1)) stop("'conf' must be between 0 and 1.", call. = FALSE)
  m <- if (n) mean(x) else NA_real_
  s <- if (n > 1L) stats::sd(x) else NA_real_
  sw <- if (!is.null(sigma_within)) suppressWarnings(as.numeric(sigma_within)[1]) else
    if (n > 1L) mean(abs(diff(x))) / .lcqc_spc_d2 else NA_real_
  idx <- function(sig) {
    if (!is.finite(sig) || sig <= 0 || is.na(m)) return(c(NA_real_, NA_real_))
    cp <- if (!is.na(lo) && !is.na(up)) (up - lo) / (6 * sig) else NA_real_
    k <- c(if (!is.na(up)) (up - m) / (3 * sig), if (!is.na(lo)) (m - lo) / (3 * sig))
    c(cp, if (length(k)) min(k) else NA_real_)
  }
  shown <- n >= 10L
  c1 <- idx(sw)
  p1 <- idx(s)
  if (!shown) c1 <- p1 <- c(NA_real_, NA_real_)
  z <- stats::qnorm(1 - (1 - conf) / 2)
  half <- if (!is.na(c1[2]) && n > 1L) z * sqrt(1 / (9 * n) + c1[2]^2 / (2 * (n - 1))) else NA_real_
  n_oos <- sum(.lcqc_spc_oos(x, lo, up, decimals, lower_incl, upper_incl))
  ppm <- if (is.finite(s) && s > 0 && (!is.na(lo) || !is.na(up))) {
    1e6 * ((if (!is.na(lo)) stats::pnorm(lo, m, s) else 0) + (if (!is.na(up)) stats::pnorm(up, m, s, lower.tail = FALSE) else 0))
  } else NA_real_
  sw_p <- if (n >= 3L && n <= 5000L && is.finite(s) && s > 0) {
    tryCatch(stats::shapiro.test(x)$p.value, error = function(e) NA_real_)
  } else NA_real_
  notes <- c(if (is.na(lo) && is.na(up)) "spec_none", if (!shown) "too_few", if (shown && n < 25L) "few_points",
             if (shown && isTRUE(sw_p < 0.05)) "not_normal",
             if (n > 1L && (isTRUE(s == 0) || isTRUE(sw == 0))) "no_variation")
  list(n = n, mean = m, sd = s, sigma_within = sw, lower = lo, upper = up, cp = c1[1], cpk = c1[2],
       cpk_lower = c1[2] - half, cpk_upper = c1[2] + half, pp = p1[1], ppk = p1[2], conf = conf, n_oos = n_oos,
       pct_oos = if (n) 100 * n_oos / n else NA_real_, ppm = ppm, shapiro_p = sw_p, shown = shown,
       notes = as.character(notes))
}

#' @title Lot table of trend points
#'
#' @description One row per lot of the points of a trend (\code{\link{lcqc_db_trend}} with \code{per = "column"}):
#' n, mean, SD, %RSD, min, max and failed columns, with the variance components between and within lots.
#'
#' @param points A \code{data.frame} with \code{value} and \code{lot_number} (and, when present, \code{lot_id} to
#' group by and \code{verdict} to count failed columns), in test order.
#'
#' @return A \code{data.frame(lot_id, lot_number, n_columns, n, mean, sd, rsd, min, max, n_failed, first, last)},
#' lots in the order of their first point (\code{first}, \code{last}: the rows of their first and last point;
#' \code{n}: points with a value; \code{sd} and \code{rsd} = 100 sd / |mean| need two values). Attribute
#' \code{"variance"}: the one-way random-effects variance components (unbalanced lots allowed),
#' \code{list(g, N, n0, df_between, df_within, ms_between, ms_within, sd_within, sd_between, sd_total)}:
#' \code{sd_within^2} the pooled mean square within lots, \code{sd_between^2 = max(0, (ms_between - ms_within) / n0)}
#' with \code{n0 = (N - sum(n_j^2) / N) / (g - 1)}; \code{NA} with fewer than two lots or no replication.
#'
#' @seealso \code{\link{lcqc_db_trend}}, \code{\link{lcqc_db_control_chart}}
#' @export
#'
#' @examples
#' p <- data.frame(lot_number = rep(c("L1", "L2", "L3"), c(3, 4, 2)),
#'                 value = c(10, 10.2, 9.9, 10.5, 10.6, 10.4, 10.7, 9.8, 9.9))
#' lt <- lcqc_trend_lots(p)
#' lt
#' attr(lt, "variance")$sd_between
lcqc_trend_lots <- function(points) {
  if (!is.data.frame(points) || !all(c("value", "lot_number") %in% names(points))) {
    stop("'points' must be a data.frame with 'value' and 'lot_number'.", call. = FALSE)
  }
  v <- suppressWarnings(as.numeric(points$value))
  has_id <- "lot_id" %in% names(points)
  key <- if (has_id) as.character(points$lot_id) else as.character(points$lot_number)
  key[is.na(key)] <- if (has_id) paste0("~", as.character(points$lot_number[is.na(key)])) else "~"
  lv <- unique(key)
  rows <- lapply(lv, function(k) {
    w <- which(key == k)
    xv <- v[w][is.finite(v[w])]
    nj <- length(xv)
    mj <- if (nj) mean(xv) else NA_real_
    sj <- if (nj > 1L) stats::sd(xv) else NA_real_
    data.frame(lot_id = if (has_id) suppressWarnings(as.numeric(points$lot_id[w[1]])) else NA_real_,
               lot_number = as.character(points$lot_number[w[1]]), n_columns = length(w), n = nj, mean = mj, sd = sj,
               rsd = if (nj > 1L && isTRUE(mj != 0)) 100 * sj / abs(mj) else NA_real_,
               min = if (nj) min(xv) else NA_real_, max = if (nj) max(xv) else NA_real_,
               n_failed = if ("verdict" %in% names(points)) sum(points$verdict[w] %in% "fail") else NA_integer_,
               first = min(w), last = max(w), stringsAsFactors = FALSE)
  })
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(lot_id = numeric(), lot_number = character(), n_columns = integer(), n = integer(), mean = numeric(),
               sd = numeric(), rsd = numeric(), min = numeric(), max = numeric(), n_failed = integer(),
               first = integer(), last = integer(), stringsAsFactors = FALSE)
  out$n_failed <- as.integer(out$n_failed)
  rownames(out) <- NULL
  #variance components (one-way random effects, unbalanced)
  use <- out$n >= 1L
  nj <- out$n[use]
  mj <- out$mean[use]
  g <- length(nj)
  N <- sum(nj)
  vc <- list(g = g, N = N, n0 = NA_real_, df_between = NA_real_, df_within = NA_real_, ms_between = NA_real_,
             ms_within = NA_real_, sd_within = NA_real_, sd_between = NA_real_, sd_total = NA_real_)
  if (g >= 2L && N > g) {
    ss_w <- 0
    for (k in lv[use]) {
      xv <- v[key == k]
      xv <- xv[is.finite(xv)]
      ss_w <- ss_w + sum((xv - mean(xv))^2)
    }
    grand <- sum(nj * mj) / N
    ms_w <- ss_w / (N - g)
    ms_b <- sum(nj * (mj - grand)^2) / (g - 1)
    n0 <- (N - sum(nj^2) / N) / (g - 1)
    s2_b <- max(0, (ms_b - ms_w) / n0)
    vc <- list(g = g, N = N, n0 = n0, df_between = g - 1, df_within = N - g, ms_between = ms_b, ms_within = ms_w,
               sd_within = sqrt(ms_w), sd_between = sqrt(s2_b), sd_total = sqrt(ms_w + s2_b))
  }
  attr(out, "variance") <- vc
  out
}

#' @title Specification limits proposed from a control chart
#'
#' @description Proposes specification limits for a result from measured data: the natural process limits of the
#' individuals chart (centre \eqn{\pm} 3 sigma within, from the chart's baseline) or the range observed, rounded to
#' the decimals of the specification. Meant for the parameters of a test mix (or any information specification)
#' whose limits can only be determined experimentally; the user edits the proposal before it becomes a draft method
#' version (\code{\link{lcqc_db_method_spec_limits}}).
#'
#' @param cc A control chart of the columns (\code{\link{lcqc_db_control_chart}} with \code{chart = "columns"}), or
#' the statistics of \code{\link{lcqc_spc}}.
#' @param type \code{"natural"} (default): centre \eqn{\pm} 3 sigma within of the chart, as its control limits (the
#' trial limits from the baseline, or the frozen ones); \code{"range"}: the smallest and largest value of the points
#' that are not excluded from the baseline.
#' @param sides \code{"both"} (default), \code{"lower"} (a lower limit only: e.g. plates or resolution) or
#' \code{"upper"} (an upper limit only: e.g. asymmetry).
#' @param decimals The decimals of the limits (0 to 6). \code{NULL}: those of the specification the chart matches
#' (\code{cc$spec_target}, else \code{cc$spec}); without one, two significant digits of sigma.
#' @param min_points No proposal from fewer points (default 8, as the chart shows no control limits below it).
#' @param provisional_below A proposal from fewer points is marked provisional (default 20, as the chart).
#'
#' @return A \code{list}: \code{lower}, \code{upper} (rounded half up to \code{decimals}; \code{NA} for the side
#' not asked), \code{lower_incl}, \code{upper_incl} (\code{TRUE}), \code{decimals}, \code{type}, \code{sides},
#' \code{center}, \code{sigma} (sigma within of the chart), \code{n} (the points the proposal is computed from: the
#' baseline for \code{"natural"}, the points with a value for \code{"range"}), \code{raw_lower}, \code{raw_upper}
#' (before rounding), \code{provisional} and \code{notes} (codes of \code{lcqc_labels(lang, "spc_stat")}:
#' \code{"provisional"}, \code{"no_variation"}).
#'
#' @details Refused (condition of class \code{lcqc_spc_propose}, with \code{reason}) for a chart of the lot means
#' (\code{"lots"}: limits apply to single columns) and below \code{min_points} points (\code{"too_few"}). Natural
#' process limits describe what the process gives, not what the customer needs: check them against the column's
#' purpose before they are used for release. Rounding half up to the specification's decimals keeps the limits
#' consistent with the evaluation, which compares the value rounded to the same decimals.
#'
#' @seealso \code{\link{lcqc_db_control_chart}}, \code{\link{lcqc_spc}}, \code{\link{lcqc_db_method_spec_limits}}
#' @export
#'
#' @examples
#' x <- c(10.2, 9.8, 10.1, 10.0, 9.9, 10.3, 10.1, 9.7, 10.0, 10.2)
#' lcqc_spc_propose_limits(lcqc_spc(x), decimals = 1)[c("lower", "upper", "provisional")]
#' lcqc_spc_propose_limits(lcqc_spc(x), type = "range", sides = "lower", decimals = 1)$lower
lcqc_spc_propose_limits <- function(cc, type = c("natural", "range"), sides = c("both", "lower", "upper"),
                                    decimals = NULL, min_points = 8L, provisional_below = 20L) {
  type <- match.arg(type)
  sides <- match.arg(sides)
  num <- function(v) suppressWarnings(as.numeric(unlist(v))[1]) %|na|% NA_real_
  if (inherits(cc, "lcqc_control_chart")) {
    if (identical(cc$chart, "lots")) {
      .lcqc_abort("lcqc_spc_propose", paste0("Specification limits are proposed from a chart of the columns (one point ",
                                             "per column), not from the lot means."), reason = "lots")
    }
    sc <- cc$spc
    d0 <- num(cc$spec_target$decimals)
    if (is.na(d0)) d0 <- num(cc$spec$decimals)
  } else if (inherits(cc, "lcqc_spc")) {
    sc <- cc
    d0 <- NA_real_
  } else {
    stop("'cc' must be a control chart (lcqc_db_control_chart()) or the result of lcqc_spc().", call. = FALSE)
  }
  lim <- sc$limits
  pts <- sc$points
  sigma <- num(lim$sigma)
  if (type == "natural") {
    n <- as.integer(num(lim$n) %|na|% 0)
    center <- num(lim$center)
    if (!isTRUE(lim$shown) || n < min_points || !is.finite(center) || !is.finite(sigma)) {
      .lcqc_abort("lcqc_spc_propose", paste0("Natural process limits need at least ", min_points,
                                             " baseline points (the chart has ", n, ")."), reason = "too_few", n = n)
    }
    lo <- center - 3 * sigma
    hi <- center + 3 * sigma
  } else {
    v <- suppressWarnings(as.numeric(pts$value))
    v <- v[is.finite(v) & !(pts$excluded %in% TRUE)]
    n <- length(v)
    if (n < min_points) {
      .lcqc_abort("lcqc_spc_propose", paste0("The observed range needs at least ", min_points, " points (the chart has ",
                                             n, ")."), reason = "too_few", n = n)
    }
    center <- mean(v)
    lo <- min(v)
    hi <- max(v)
  }
  d <- if (!is.null(decimals)) num(decimals) else d0
  if (is.na(d)) {
    s <- if (is.finite(sigma) && sigma > 0) sigma else abs(hi - lo) / 6
    d <- if (is.finite(s) && s > 0) 1 - floor(log10(s)) else 2
  }
  d <- as.integer(min(6, max(0, round(d))))
  lower <- if (sides == "upper") NA_real_ else lcqc_round_half_up(lo, d)
  upper <- if (sides == "lower") NA_real_ else lcqc_round_half_up(hi, d)
  provisional <- n < provisional_below
  novar <- if (type == "natural") isTRUE(sigma == 0) else isTRUE(hi == lo)
  list(lower = lower, upper = upper, lower_incl = TRUE, upper_incl = TRUE, decimals = d, type = type, sides = sides,
       center = center, sigma = sigma, n = n, raw_lower = lo, raw_upper = hi, provisional = provisional,
       notes = c(if (provisional) "provisional", if (novar) "no_variation"))
}
