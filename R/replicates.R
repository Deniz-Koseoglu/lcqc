#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#REPLICATE INJECTIONS AND %RSD (Phase 3, design/phase3_certificates_spec.md section 2.4, critique R4, R5): the %RSD
#limits of replicate specifications (a fixed in-house limit, the harmonised %RSDmax of USP <621> / Ph. Eur. 2.2.46 /
#JP 2.00 and the JP limit for fewer than six injections), the statistics of a replicate group per named peak, and the
#evaluation of a group's specifications. Everything here is pure (no database): the group step of the record and the
#Analyses page call the same functions. The formulas, their sources and the tests that reproduce the pharmacopoeia
#tables are in inst/validation/formula_specification.md (section 9).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#K of the harmonised %RSDmax as the pharmacopoeias print it (0.6 / sqrt(2) * t(90 %, 5) / sqrt(6) = 0.34902).
.LCQC_RSDMAX_K <- 0.349

#The JP conversion factor of an n = 6 %RSD limit to n injections (3 <= n <= 5): sqrt(chi2(0.05, n - 1) / (n - 1)) /
#sqrt(chi2(0.05, 5) / 5), with chi2(0.05, df) the lower 5 % point of the chi-squared distribution. JP General
#Information G1 "System Suitability" tabulates limit x factor with the factor rounded to 4 decimals (0.8807, 0.7155,
#0.4732): the exact factor gives 7.15 for 10 % at n = 4 where the JP table prints 7.16 (10 x 0.7155 = 7.155). The
#factor is therefore rounded to 4 decimals as well, so that every value of the table is reproduced (implementation
#note WP1 in 2.4 of the design).
.lcqc_jp_factor <- function(n) {
  f <- sqrt(stats::qchisq(0.05, n - 1) / (n - 1)) / sqrt(stats::qchisq(0.05, 5) / 5)
  lcqc_round_half_up(f, 4)
}

#' @title The \%RSD limit of a replicate specification
#'
#' @description Gives the \%RSD limit that applies to a replicate group of \code{n} injections under a limit rule: a
#' fixed limit, the harmonised maximum permitted relative standard deviation (\%RSDmax) of USP <621>, Ph. Eur. 2.2.46
#' and JP 2.00, or the Japanese Pharmacopoeia limit for fewer than six injections.
#'
#' @param rule \code{"fixed"} (default), \code{"rsdmax"} or \code{"jp_reduced"} (\code{method_spec.limit_rule}).
#' @param n The number of injections in the group (a whole number).
#' @param b For \code{"rsdmax"}: B, the upper limit of the content definition of the monograph minus 100, in percent
#' (\code{method_spec.rule_b}, for example 2.0 for a content limit of 98.0-102.0 \%).
#' @param limit6 For \code{"fixed"}: the limit itself; for \code{"jp_reduced"}: the limit for six injections
#' (\code{method_spec.upper}).
#'
#' @return A \code{list}: \code{limit} (the \%RSD limit, \code{NA} when there is none), \code{problem} (\code{NA}, or
#' \code{"rsd_n"} when the group is too small for the rule) and \code{detail} (a \code{list} for
#' \code{analysis_spec_result.detail}: \code{n}, and \code{B}, \code{t}, \code{K} for \code{"rsdmax"}, \code{limit6}
#' and \code{factor} for \code{"jp_reduced"}, and \code{note} when the limit for n = 6 is applied to more injections).
#'
#' @details
#' \describe{
#'   \item{fixed}{The limit as given (an in-house limit); needs n \eqn{\ge} 2.}
#'   \item{rsdmax}{\%RSDmax = K B \eqn{\sqrt{n}} / \eqn{t_{90\%,n-1}} with K = 0.349 and \eqn{t_{90\%,n-1}} =
#'   \code{qt(0.95, n - 1)} (Student's t, 90 \% two-sided), rounded half away from zero to 2 decimals. The
#'   pharmacopoeias define it for 3 \eqn{\le} n \eqn{\le} 6; for n > 6 the limit for n = 6 is applied (it is the
#'   stricter one, so a group of more injections is never a dead end) with \code{detail$note = "n > 6: limit for n =
#'   6"}; n < 3 gives \code{"rsd_n"}. The values for B = 2.0, 2.5 and 3.0 are those of the pharmacopoeia table (0.41
#'   ... 1.27).}
#'   \item{jp_reduced}{The n = 6 limit converted to 3 \eqn{\le} n \eqn{\le} 5 injections as limit6 \eqn{\times}
#'   \eqn{\sqrt{\chi^2_{0.05,n-1}/(n-1)} / \sqrt{\chi^2_{0.05,5}/5}} (the factor rounded to 4 decimals as the JP
#'   tabulates it), rounded to 2 decimals; n = 6 gives limit6, n > 6 limit6 with the note; n < 3 gives
#'   \code{"rsd_n"}. The values are those of the JP table (1 \% -> 0.88, 0.72, 0.47 for n = 5, 4, 3).}
#' }
#' \%RSDmax is meant for the system suitability of an assay (the peak response of the reference solution); for a
#' column test mix there is no monograph content limit, so B is the laboratory's choice.
#'
#' @seealso \code{\link{lcqc_replicate_eval}}, \code{\link{lcqc_replicate_stats}}
#' @noMd
#' @export
#'
#' @examples
#' lcqc_rsd_limit("rsdmax", n = 6, b = 2.0)$limit       # 0.85
#' lcqc_rsd_limit("jp_reduced", n = 4, limit6 = 1)$limit  # 0.72
lcqc_rsd_limit <- function(rule = c("fixed", "rsdmax", "jp_reduced"), n, b = NULL, limit6 = NULL) {
  rule <- match.arg(rule)
  n <- .lcqc_num1(n)
  if (is.na(n) || n < 0 || n != round(n)) stop("'n' must be a whole number of injections.", call. = FALSE)
  n <- as.integer(n)
  out <- function(limit, problem = NA_character_, detail = list()) {
    list(limit = as.numeric(limit), problem = problem, detail = c(list(n = n), detail))
  }
  note <- if (n > 6L) list(note = "n > 6: limit for n = 6")
  if (rule == "fixed") {
    lim <- .lcqc_num1(limit6)
    if (n < 2L) return(out(NA_real_, "rsd_n"))
    return(out(lim))
  }
  if (rule == "rsdmax") {
    b <- .lcqc_num1(b)
    if (is.na(b) || b <= 0) stop("The %RSDmax rule needs B (rule_b), a positive number.", call. = FALSE)
    if (n < 3L) return(out(NA_real_, "rsd_n", list(B = b)))
    ne <- min(n, 6L)
    t <- stats::qt(0.95, ne - 1L)
    lim <- lcqc_round_half_up(.LCQC_RSDMAX_K * b * sqrt(ne) / t, 2)
    return(out(lim, detail = c(list(B = b, t = round(t, 3), K = .LCQC_RSDMAX_K), note)))
  }
  l6 <- .lcqc_num1(limit6)
  if (is.na(l6) || l6 <= 0) stop("The JP rule needs the limit for six injections (upper), a positive number.",
                                  call. = FALSE)
  if (n < 3L) return(out(NA_real_, "rsd_n", list(limit6 = l6)))
  if (n >= 6L) return(out(lcqc_round_half_up(l6, 2), detail = c(list(limit6 = l6, factor = 1), note)))
  f <- .lcqc_jp_factor(n)
  out(lcqc_round_half_up(l6 * f, 2), detail = list(limit6 = l6, factor = f))
}

#The members of a group: summaries and identifications as two lists of the same length (at least 'min_n').
.lcqc_rep_members <- function(summaries, idents, min_n = 1L) {
  if (is.data.frame(idents)) idents <- list(idents)
  if (!is.list(summaries) || !is.list(idents) || is.data.frame(summaries)) {
    stop("'summaries' and 'idents' must be lists, one element per injection.", call. = FALSE)
  }
  if (length(summaries) != length(idents)) {
    stop("'summaries' and 'idents' must have one element per injection each (", length(summaries), " and ",
         length(idents), " given).", call. = FALSE)
  }
  if (length(summaries) < min_n) stop("A replicate group needs at least ", min_n, " injections.", call. = FALSE)
  ok <- vapply(idents, function(x) is.data.frame(x) && all(c("peak_id", "lineage_uid", "peak_no") %in% names(x)),
               logical(1))
  if (!all(ok)) stop("Every element of 'idents' must be the result of lcqc_identify_peaks().", call. = FALSE)
  invisible(TRUE)
}

#The value of 'quantity' of the named peak 'lineage' in one injection (NA when the peak was not found).
.lcqc_rep_value <- function(summary, ident, lineage, quantity) {
  i <- match(lineage, ident$lineage_uid)
  p <- if (is.na(i)) NA else ident$peak_no[i]
  pk <- if (is.list(summary) && is.data.frame(summary$peaks)) summary$peaks else NULL
  if (is.na(p) || is.null(pk) || !quantity %in% names(pk)) return(NA_real_)
  v <- suppressWarnings(as.numeric(pk[[quantity]][match(p, pk$peak_no)]))
  if (length(v) && is.finite(v)) v else NA_real_
}

#' @title Statistics of replicate injections
#'
#' @description For each named peak of a replicate group (identified by its \code{lineage_uid}) and each quantity
#' (retention time, area, height): the number of values, the mean, the standard deviation, the %RSD, the minimum and
#' the maximum over the injections.
#'
#' @param summaries The results of the injections, a \code{list} with one element per injection in injection order:
#' each a \code{list} with \code{peaks} (\code{data.frame(peak_no, rt, height, area, ...)}), as
#' \code{\link{lcqc_analysis_summary}} gives it or the database stores it.
#' @param idents The identifications of the injections (\code{\link{lcqc_identify_peaks}}) under the same method
#' version, a \code{list} in the same order.
#' @param quantities The peak-table columns to summarise (default \code{c("rt", "area", "height")}).
#'
#' @return A \code{data.frame}, one row per named peak and quantity (peaks in method order): \code{peak_id},
#' \code{lineage_uid}, \code{name}, \code{quantity}, \code{n} (injections with a value), \code{n_total} (injections in
#' the group), \code{mean}, \code{sd}, \code{rsd}, \code{min} and \code{max}. Attribute \code{values}: a matrix of the
#' individual values (rows as the data frame, one column per injection; \code{NA} where the peak was not found).
#'
#' @details SD is the sample standard deviation (divisor n - 1) and %RSD = 100 SD / mean (USP <621>, Ph. Eur.
#' 2.2.46, JP 2.00: System repeatability). Values are not rounded here; a specification rounds the %RSD to its
#' decimals. With fewer than two values SD and %RSD are \code{NA}, as is the %RSD of a mean of 0. The peaks are those
#' of the first identification; a peak is matched in the others by \code{lineage_uid}, so the statistics never mix up
#' peaks whose numbers moved (an impurity in one injection).
#'
#' @seealso \code{\link{lcqc_replicate_eval}}, \code{\link{lcqc_rsd_limit}}
#' @export
lcqc_replicate_stats <- function(summaries, idents, quantities = c("rt", "area", "height")) {
  if (is.data.frame(idents)) idents <- list(idents)
  .lcqc_rep_members(summaries, idents, 1L)
  quantities <- as.character(quantities)
  if (!length(quantities) || anyNA(quantities)) stop("'quantities' must name peak-table columns.", call. = FALSE)
  id1 <- idents[[1]]
  id1 <- id1[order(if ("seq" %in% names(id1)) id1$seq else seq_len(nrow(id1)), id1$peak_id), , drop = FALSE]
  m <- length(summaries)
  rows <- expand.grid(q = seq_along(quantities), p = seq_len(nrow(id1)))
  vals <- matrix(NA_real_, nrow = nrow(rows), ncol = m)
  for (r in seq_len(nrow(rows))) {
    for (j in seq_len(m)) {
      vals[r, j] <- .lcqc_rep_value(summaries[[j]], idents[[j]], id1$lineage_uid[rows$p[r]], quantities[rows$q[r]])
    }
  }
  st <- t(apply(vals, 1, function(v) {
    v <- v[!is.na(v)]
    k <- length(v)
    mu <- if (k) mean(v) else NA_real_
    s <- if (k >= 2L) stats::sd(v) else NA_real_
    c(n = k, mean = mu, sd = s, rsd = if (!is.na(s) && mu != 0) 100 * s / mu else NA_real_,
      min = if (k) min(v) else NA_real_, max = if (k) max(v) else NA_real_)
  }))
  if (!nrow(rows)) st <- matrix(numeric(), 0, 6, dimnames = list(NULL, c("n", "mean", "sd", "rsd", "min", "max")))
  out <- data.frame(peak_id = id1$peak_id[rows$p], lineage_uid = id1$lineage_uid[rows$p],
                    name = if ("name" %in% names(id1)) as.character(id1$name[rows$p]) else rep(NA_character_, nrow(rows)),
                    quantity = quantities[rows$q], n = as.integer(st[, "n"]), n_total = rep(m, nrow(rows)),
                    mean = st[, "mean"], sd = st[, "sd"], rsd = st[, "rsd"], min = st[, "min"], max = st[, "max"],
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  attr(out, "values") <- vals
  out
}

#The problem of a named peak in one injection, as lcqc_spec_eval() would give it: list(problem, pass).
.lcqc_rep_peak_state <- function(ident, pid) {
  i <- match(pid, ident$peak_id)
  if (is.na(pid) || is.na(i)) return(list(problem = "no_value", pass = NA_integer_))
  if (!is.na(ident$peak_no[i])) return(list(problem = NA_character_, pass = NA_integer_))
  switch(if (is.na(ident$flag[i])) "none" else ident$flag[i],
         missing = list(problem = "missing_peak", pass = 0L),
         optional_absent = list(problem = "optional_absent", pass = NA_integer_),
         ambiguous = list(problem = "ambiguous", pass = NA_integer_),
         list(problem = "no_value", pass = NA_integer_))
}

#The problem of a group from the problems of its members (NA: none). A failed member (pass 0, a required peak
#missing) makes the group fail; an optional peak absent from every injection is optional_absent; otherwise the worst
#problem counts (ambiguous before no_reference, no_value), with the injections it came from.
.lcqc_rep_combine <- function(problems, passes) {
  has <- !is.na(problems)
  if (!any(has)) return(NULL)
  inj <- which(has)
  if (any(passes %in% 0L)) {
    k <- which(passes %in% 0L)[1]
    return(list(problem = problems[k], pass = 0L, detail = list(injections = I(which(passes %in% 0L)))))
  }
  if (all(problems %in% "optional_absent")) return(list(problem = "optional_absent", pass = NA_integer_, detail = NULL))
  rank <- c(ambiguous = 1, no_reference = 2, no_value = 3, rsd_n = 4, optional_absent = 5)
  p <- problems[has]
  r <- rank[p]
  r[is.na(r)] <- 6
  worst <- p[order(r)][1]
  if (worst == "optional_absent") worst <- "no_value"
  list(problem = worst, pass = NA_integer_, detail = list(injections = I(inj)))
}

#' @title Evaluate the specifications of a replicate group
#'
#' @description Evaluates the specifications of a method version on a group of replicate injections of one column:
#' the replicate specifications (%RSD of retention time, area or height of a named peak, with a fixed limit,
#' %RSDmax or the JP rule) on the group's statistics, and the other specifications on the mean of the injections
#' (\code{stat = "mean"}) or on every injection (\code{stat = "each"}).
#'
#' @param summaries,idents The injections, in injection order: their results and identifications, as for
#' \code{\link{lcqc_replicate_stats}} (at least two).
#' @param specs The specifications of the method version (rows of \code{method_spec}, as for
#' \code{\link{lcqc_spec_eval}}, with \code{limit_rule} and \code{rule_b} for replicate specifications).
#' @param stat How the specifications of a peak, a pair or the column are evaluated (\code{method_version.
#' replicate_stat}): \code{"mean"} (default) on the mean of the injections' values; \code{"each"}: every injection
#' must pass, and the result shows the worst value.
#' @param run_values Per-run values of the injections (back pressure), \code{NULL} or a \code{list} with one
#' \code{list} per injection, as for \code{\link{lcqc_spec_eval}}.
#' @param reference For \code{rt_dev_ref}: the named peaks of the method version's reference analysis (see
#' \code{\link{lcqc_spec_eval}}).
#'
#' @return A \code{data.frame} as \code{\link{lcqc_spec_eval}} gives it (\code{spec_id}, \code{value},
#' \code{value_printed}, \code{limit_lower}, \code{limit_upper}, \code{pass}, \code{problem}, \code{detail}), for the
#' rows of \code{replicate_spec_result}. Attributes: \code{flags} (the flags of the injections' identifications) and
#' \code{stats} (\code{\link{lcqc_replicate_stats}} of the group, for \code{replicate_group.stats_json}).
#'
#' @details
#' \itemize{
#'   \item Replicate specifications: the value is the %RSD of the peak's quantity over the injections (\code{rsd_rt},
#'   \code{rsd_area}, \code{rsd_height}); the limit comes from \code{\link{lcqc_rsd_limit}} (\code{limit_upper}, with
#'   its detail), and the %RSD rounded to the specification's decimals is compared with it (\eqn{\le}, or < when
#'   \code{upper_incl} is 0). A group too small for the rule gives \code{"rsd_n"}.
#'   \item \code{"mean"}: each injection is evaluated with \code{\link{lcqc_spec_eval}}; the value is the mean of
#'   their unrounded values, rounded and compared as for one analysis (detail \code{{"stat":"mean","n":n}}).
#'   \item \code{"each"}: the result passes only when every injection passes; the value shown is the injection's value
#'   closest to a limit, or furthest outside it (detail \code{{"stat":"each","n":n,"injection":k,"all_within":...}}).
#'   \item A required peak missing in any injection fails the specification (\code{missing_peak}); an optional peak
#'   absent from every injection is \code{optional_absent}; any other missing value leaves the specification
#'   unevaluated with the worst problem and the injections it came from.
#' }
#' Each member also keeps its own evaluation (\code{\link{lcqc_spec_eval}}, where a replicate specification is
#' \code{"rsd_n"}); the group's evaluation decides the group's verdict (\code{\link{lcqc_spec_verdict}}).
#'
#' @seealso \code{\link{lcqc_rsd_limit}}, \code{\link{lcqc_replicate_stats}}, \code{\link{lcqc_spec_eval}},
#' \code{\link{lcqc_spec_verdict}}
#' @export
lcqc_replicate_eval <- function(summaries, idents, specs, stat = c("mean", "each"), run_values = NULL,
                                reference = NULL) {
  stat <- match.arg(stat)
  if (is.data.frame(idents)) idents <- list(idents)
  .lcqc_rep_members(summaries, idents, 2L)
  sp <- .lcqc_spec_rows(specs)
  m <- length(summaries)
  rule_b <- if ("rule_b" %in% names(specs)) suppressWarnings(as.numeric(specs$rule_b)) else rep(NA_real_, nrow(sp))
  if (!is.null(run_values) && (!is.list(run_values) || length(run_values) != m)) {
    stop("'run_values' must be NULL or a list with one list per injection.", call. = FALSE)
  }
  bad_rule <- !sp$limit_rule %in% c("fixed", "rsdmax", "jp_reduced") |
    (sp$limit_rule != "fixed" & !(sp$scope == "replicate" & sp$metric %in% c("rsd_area", "rsd_height")))
  if (any(bad_rule)) {
    stop("Specifications: the rules rsdmax and jp_reduced apply only to replicate specifications of rsd_area or ",
         "rsd_height.", call. = FALSE)
  }
  evs <- lapply(seq_len(m), function(j) {
    lcqc_spec_eval(summaries[[j]], idents[[j]], specs, run_values = if (is.null(run_values)) list() else run_values[[j]],
                   reference = reference)
  })
  quant <- c(rsd_rt = "rt", rsd_area = "area", rsd_height = "height")
  stats <- lcqc_replicate_stats(summaries, idents)
  json <- function(x) .lcqc_canonical_json(x)
  n <- nrow(sp)
  out <- data.frame(spec_id = sp$spec_id, value = rep(NA_real_, n), value_printed = rep(NA_character_, n),
                    limit_lower = sp$lower, limit_upper = sp$upper, pass = rep(NA_integer_, n),
                    problem = rep(NA_character_, n), detail = rep(NA_character_, n), stringsAsFactors = FALSE)
  #compare a printed value with limits (as lcqc_spec_eval does; no limit at all - an information specification of a
  #test-mix parameter whose limits are not set yet - is neither a pass nor a fail: NA)
  within <- function(pv, lo, hi, lo_incl, hi_incl) {
    if (is.na(lo) && is.na(hi)) return(NA_integer_)
    ok_lo <- is.na(lo) || (if (lo_incl == 1L) pv >= lo else pv > lo)
    ok_hi <- is.na(hi) || (if (hi_incl == 1L) pv <= hi else pv < hi)
    as.integer(ok_lo && ok_hi)
  }
  for (k in seq_len(n)) {
    s <- sp[k, ]
    detail <- NULL
    if (s$scope == "replicate") {
      q <- quant[[s$metric]]
      lin <- idents[[1]]$lineage_uid[match(s$peak_id, idents[[1]]$peak_id)]
      st <- lapply(idents, .lcqc_rep_peak_state, pid = s$peak_id)
      comb <- .lcqc_rep_combine(vapply(st, `[[`, "", "problem"), vapply(st, `[[`, 0L, "pass"))
      lim <- lcqc_rsd_limit(s$limit_rule, m, b = rule_b[k], limit6 = s$upper)
      if (s$limit_rule != "fixed") {
        out$limit_lower[k] <- NA_real_
        out$limit_upper[k] <- lim$limit
      }
      if (!is.null(comb)) {
        out$problem[k] <- comb$problem
        out$pass[k] <- comb$pass
        detail <- comb$detail
      } else if (!is.na(lim$problem)) {
        out$problem[k] <- lim$problem
        detail <- lim$detail
      } else {
        v <- stats$rsd[stats$lineage_uid %in% lin & stats$quantity == q]
        v <- if (length(v) && is.finite(v[1])) v[1] else NA_real_
        detail <- lim$detail
        if (is.na(v)) {
          out$problem[k] <- "no_value"
        } else {
          out$value[k] <- v
          out$value_printed[k] <- .lcqc_spec_printed(v, s$decimals)
          out$pass[k] <- within(as.numeric(out$value_printed[k]), out$limit_lower[k], out$limit_upper[k],
                                s$lower_incl, s$upper_incl)
        }
      }
    } else {
      r <- do.call(rbind, lapply(evs, function(e) e[k, , drop = FALSE]))
      comb <- .lcqc_rep_combine(r$problem, r$pass)
      if (!is.null(comb)) {
        out$problem[k] <- comb$problem
        out$pass[k] <- comb$pass
        detail <- comb$detail
      } else if (stat == "mean") {
        v <- mean(r$value)
        out$value[k] <- v
        out$value_printed[k] <- .lcqc_spec_printed(v, s$decimals)
        out$pass[k] <- within(as.numeric(out$value_printed[k]), s$lower, s$upper, s$lower_incl, s$upper_incl)
        detail <- list(stat = "mean", n = m)
      } else {
        pv <- as.numeric(r$value_printed)
        #margin to the nearest limit (negative outside); the smallest margin is the worst injection
        margin <- pmin(if (is.na(s$lower)) Inf else pv - s$lower, if (is.na(s$upper)) Inf else s$upper - pv)
        w <- if (all(is.infinite(margin))) 1L else which.min(margin)
        out$value[k] <- r$value[w]
        out$value_printed[k] <- r$value_printed[w]
        if (is.na(s$lower) && is.na(s$upper)) {
          #(no limit: nothing to be within, neither a pass nor a fail)
          detail <- list(stat = "each", n = m, injection = w)
        } else {
          out$pass[k] <- as.integer(all(r$pass %in% 1L))
          detail <- list(stat = "each", n = m, injection = w, all_within = all(r$pass %in% 1L))
        }
      }
    }
    if (!is.null(detail) && length(detail)) out$detail[k] <- json(detail)
  }
  attr(out, "flags") <- unique(unlist(lapply(evs, attr, "flags")))
  if (is.null(attr(out, "flags"))) attr(out, "flags") <- character()
  attr(out, "stats") <- stats
  out
}
