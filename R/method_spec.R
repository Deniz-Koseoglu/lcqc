#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#PRODUCT TEST METHODS (Phase 3, design/phase3_certificates_spec.md sections 2.1-2.3): the peak-number fields of the
#method settings and the method match, named peaks and their identification by retention-time windows, the metrics a
#specification can use, rounding, the evaluation of specifications and the automatic verdict, and the review flags.
#Everything here is pure (no database): the app, the headless engine and the record step call the same functions on
#the same peak table, so they give the same answer for the same file.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Peak-number fields and the method match (2.1, critique F1)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Settings that hold peak numbers
#'
#' @description The paths of the method settings (as \code{get_current_settings()} of the app writes them) whose
#' values are peak numbers: the manual peak pairs of resolution, peak-to-valley ratio and separation factor, the dead
#' time and reference peaks of the retention factor and plate number, the peaks of the retention-factor table, the
#' void-marker peaks of resolution and separation factor, and the peak list, names and concentrations of the report.
#'
#' @format A \code{list} of \code{character} vectors (paths into the nested settings list), like
#' \code{\link{LCQC_SETTINGS_HASH_EXCLUDE}}.
#'
#' @details Peak numbers move when an extra peak (an impurity, a split peak) appears before a named peak. When a method
#' version has a named peak table, these fields are therefore filled at run time from the identification of the
#' named peaks (\code{\link{lcqc_identify_peaks}}), never taken from the version, and \code{\link{lcqc_method_match}}
#' leaves them out of the comparison. Mode fields (dead-time mode, pair mode) are not peak numbers and stay part of the
#' method. \code{\link{lcqc_settings_hash}} itself is unchanged, so every stored settings hash stays valid.
#'
#' The specification texts of tab 9 (\code{rpr$spec_*}, report texts only) are not peak numbers and are not in this
#' list, but a version with a named peak table fills them from its own specifications as well, so
#' \code{\link{lcqc_method_match}} (\code{named = TRUE}) leaves them out too. Without a named peak table they count, as
#' in LCQC 1.3.0.
#'
#' @seealso \code{\link{lcqc_method_match}}
#' @export
LCQC_PEAK_NUMBER_FIELDS <- list(
  c("perf", "res", "peaks1_manual"), c("perf", "res", "peaks2_manual"),
  c("perf", "pv", "peaks1_manual"), c("perf", "pv", "peaks2_manual"),
  c("perf", "sepf", "peaks1_manual"), c("perf", "sepf", "peaks2_manual"),
  c("perf", "retf", "t0_peak_index"), c("perf", "retf", "ref"),
  c("perf", "tplate", "t0_peak_index"),
  c("rpr", "peak_indices"), c("rpr", "which_pks"), c("rpr", "pnms"), c("rpr", "pcons"),
  #not in the list of spec 2.1, but peak numbers as well (implementation note WP1): the peaks of the retention-factor
  #table and the void-marker peak of resolution and separation factor (their t0 modes stay part of the method)
  c("perf", "retf", "peaks_manual"), c("perf", "res", "ks_peak_index"), c("perf", "sepf", "ks_peak_index")
)

#The settings hash without the peak-number fields and without tab 9's specification texts (rpr$spec_*: report texts
#that the arming fills from the version's specifications; decided 2026-12-25, Phase 3 spec 6.5): what a version with
#a named peak table is compared by. Both sides of every named comparison (lcqc_method_match(named = TRUE), the
#engine's match_sha256) use this one function. lcqc_settings_hash() (the 1.3.0 comparison) is unchanged.
.lcqc_settings_hash_core <- function(settings) {
  if (is.list(settings)) {
    for (p in LCQC_PEAK_NUMBER_FIELDS) settings <- .lcqc_path_drop(settings, p)
    #(the fields lcqc_settings_hash() leaves out are dropped here first, so that an rpr left empty by both - say
    #only spec texts and the font size - goes as a whole on either side, as if it had never been there)
    for (p in LCQC_SETTINGS_HASH_EXCLUDE) settings <- .lcqc_path_drop(settings, p)
    r <- settings$rpr
    if (is.list(r)) {
      if (!is.null(names(r))) r <- r[!startsWith(names(r), "spec_") & !startsWith(names(r), "tpars_")]
      settings$rpr <- if (length(r)) r else NULL
    }
  }
  lcqc_settings_hash(settings)
}

#' @title Were these settings the method version's?
#'
#' @description Compares the settings an analysis was processed with against the settings of a method version, as
#' the record step, the batch save and the app's Save dialog do, so that all three give the same answer.
#'
#' @param settings The settings of the analysis (\code{content$settings} of an analysis file).
#' @param version_settings The settings of the method version (its \code{settings_json} read as a list). Without a
#' named peak table (\code{named = FALSE}) the version's stored \code{settings_sha256} (64 hexadecimal characters) may
#' be given instead; any other text (for example the \code{settings_json} itself) is an error.
#' @param named \code{TRUE} when the version has a named peak table: the fields of
#' \code{\link{LCQC_PEAK_NUMBER_FIELDS}} are then left out on both sides, because they are filled from the
#' identification at run time, and so are the specification texts of tab 9 (\code{rpr$spec_*}), which the app fills
#' from the version's specifications.
#'
#' @return \code{1L} when the settings match, \code{0L} when they differ (the settings were adjusted), \code{NA} when
#' either side is missing.
#'
#' @details Without a named peak table the comparison is that of LCQC 1.3.0: \code{\link{lcqc_settings_hash}} of both
#' (the tab-9 report texts \code{rpr$tpars_*}, the LCQC version and the column dimensions are not part of a method; the
#' specification texts \code{rpr$spec_*} are). A mismatch does not stop an evaluation; a certificate then needs a
#' deviation reference.
#'
#' @seealso \code{\link{LCQC_PEAK_NUMBER_FIELDS}}, \code{\link{lcqc_settings_hash}}
#' @export
#'
#' @examples
#' v <- list(perf = list(res = list(method = list(selected = "USP"), peaks1_manual = list(value = "2"))))
#' a <- v
#' a$perf$res$peaks1_manual$value <- "3"     # an impurity moved the peak numbers
#' lcqc_method_match(a, v)                   # 0: the numbers differ
#' lcqc_method_match(a, v, named = TRUE)     # 1: the method is the same
#' a$rpr$spec_USP <- ">= 12 000"             # a specification text filled from the method
#' lcqc_method_match(a, v, named = TRUE)     # 1: still the same method
lcqc_method_match <- function(settings, version_settings, named = FALSE) {
  if (is.null(settings) || is.null(version_settings)) return(NA_integer_)
  if (is.character(version_settings)) {
    if (isTRUE(named)) stop("With named = TRUE, give the version's settings, not its hash.", call. = FALSE)
    if (length(version_settings) != 1L || is.na(version_settings)) return(NA_integer_)
    #only a SHA-256 is a hash: any other text (the stored settings_json, say) would silently never match
    if (!grepl("^[0-9a-fA-F]{64}$", version_settings)) {
      stop("'version_settings' must be the version's settings (a list) or its settings_sha256 (64 hexadecimal ",
           "characters); read settings_json with jsonlite::fromJSON(simplifyVector = FALSE) first.", call. = FALSE)
    }
    return(as.integer(identical(lcqc_settings_hash(settings), tolower(version_settings))))
  }
  h <- if (isTRUE(named)) .lcqc_settings_hash_core else lcqc_settings_hash
  as.integer(identical(h(settings), h(version_settings)))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Review flags (4.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The flag list of spec 4.3: flag code, blocking, whether the code carries a method peak name (':<peak>') or a step
#(':<step>' for error), and where it is raised. serial_unknown blocks the plan's Next button rather than a request;
#error items are never saved; both are marked blocking.
.lcqc_flag_table <- function() {
  f <- function(flag, blocking, suffix, stage) {
    data.frame(flag = flag, blocking = blocking, suffix = suffix, stage = stage, stringsAsFactors = FALSE)
  }
  rbind(
    f(c("missing", "optional_absent"), FALSE, "peak", "identification"),
    f(c("ambiguous", "contested", "anchor_missing"), TRUE, "peak", "identification"),
    f(c("unassigned_peak", "ident_mismatch"), TRUE, "", "identification"),
    f("target_short", TRUE, "", "processing"),
    #manual peak edits and exclusions (PE4, peak editor spec 6.1): peaks_excluded informs; an excluded peak at or
    #above the version's unassigned_max_pct that no method window claims blocks (peaks_excluded_unclaimed)
    f("peak_edit", TRUE, "", "processing"),
    f("peaks_excluded", FALSE, "", "processing"),
    f("peaks_excluded_unclaimed", TRUE, "", "processing"),
    f(c("replicates_n", "injection_gap", "same_injection", "duplicate"), TRUE, "", "plan"),
    f(c("serial_conflict", "serial_other_lot", "status_shipped", "retest"), TRUE, "", "plan"),
    f(c("instrument_mismatch", "method_not_linked"), TRUE, "", "plan"),
    f("serial_unknown", TRUE, "", "plan"),
    f("mixed_acq_method", FALSE, "", "plan"),
    f("no_bp", FALSE, "", "evaluation"),
    #no release specification: the test is evaluated for information only and never passes automatically (LCQC
    #1.4.0: a method made from a test-mix preset carries its parameters as information specifications without limits)
    f("no_release_spec", FALSE, "", "evaluation"),
    f("error", TRUE, "step", "processing")
  )
}

#The flag codes, built once per session: lcqc_db_codes() lists them, and .lcqc_db_log() calls lcqc_db_codes() for
#every event inside the write transaction, so the table must not be rebuilt on each call (review of WP1 M1).
.lcqc_flag_cache <- new.env(parent = emptyenv())
.lcqc_flag_codes <- function() {
  if (is.null(.lcqc_flag_cache$codes)) .lcqc_flag_cache$codes <- .lcqc_flag_table()$flag
  .lcqc_flag_cache$codes
}

#' @title Review flags
#'
#' @description The flags LCQC raises on a test while it identifies the peaks, evaluates the specifications and plans
#' or reviews a batch: missing or ambiguous peaks, unassigned peaks, serial conflicts, injection gaps and so on.
#'
#' @return A \code{data.frame} with the columns \code{flag} (the code), \code{blocking} (\code{TRUE}: a certificate
#' cannot be requested for the test until the flag is acknowledged with a reason), \code{suffix} (\code{"peak"} when
#' the stored flag is \code{<flag>:<method peak name>}, \code{"step"} for \code{error:<step>}, else \code{""}),
#' \code{stage} (\code{"identification"}, \code{"evaluation"}, \code{"plan"} or \code{"processing"}) and
#' \code{help_key} (the name of the flag's help text in \code{lcqc_labels(lang, "flag_help")}).
#'
#' @details \code{serial_unknown} blocks the next step of a batch plan (the row must be registered, chosen or
#' excluded); \code{error} items are not saved. \code{peak_edit} is raised for an analysis whose peaks were edited by
#' hand (\code{\link{lcqc_peak_edit}}); \code{peaks_excluded} (information) for one with peaks excluded by hand, and
#' \code{peaks_excluded_unclaimed} (blocking) when an excluded peak has an area share of at least the method version's
#' \code{unassigned_max_pct} and no window of the method claims it. \code{no_release_spec} (information) is raised
#' for a test evaluated against a method version without any release specification (for example one made from a
#' test-mix preset whose parameters have no limits yet): its automatic verdict stays \code{"incomplete"}. The labels
#' and help texts are in \code{\link{lcqc_labels}}.
#'
#' @seealso \code{\link{lcqc_identify_peaks}}, \code{\link{lcqc_spec_eval}}, \code{\link{lcqc_labels}}
#' @export
#'
#' @examples
#' lcqc_flags()[lcqc_flags()$blocking, "flag"]
lcqc_flags <- function() {
  out <- .lcqc_flag_table()
  out$help_key <- out$flag
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Metrics of specifications (2.3) and rounding
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Metrics a specification can use
#'
#' @description Lists the metric codes a specification of a method version can name, with their scope, unit and where
#' the value comes from.
#'
#' @return A \code{data.frame} with the columns \code{metric} (the code), \code{scope} (\code{"peak"}, \code{"pair"},
#' \code{"column"} or \code{"replicate"}), \code{unit} (\code{""} when dimensionless or in signal units) and
#' \code{source}: \code{"peak_table"} (retention time, area, height, area percent of the named peak),
#' \code{"result"} (the stored results, see \code{\link{lcqc_metric_map}}), \code{"run_value"} (the back pressure,
#' given per run), \code{"reference"} (\code{rt_dev_ref}: the deviation of the retention time from the same peak in the
#' method version's reference analysis, in percent), \code{"derived"} (\code{k_ratio}: computed from the stored
#' results of two named peaks) or \code{"replicate"} (%RSD of a replicate group).
#'
#' @details The codes are those of \code{\link{lcqc_metric_map}} (so that specifications and trends share one
#' vocabulary) plus \code{rt}, \code{area}, \code{height}, \code{area_pct}, \code{rt_dev_ref} and the replicate codes
#' \code{rsd_rt}, \code{rsd_area} and \code{rsd_height}. Pair metrics are stored for the earlier and the later peak and
#' looked up in either order. \code{k_ratio} (LCQC 1.4.0) is the directed ratio of the retention factors of the two
#' peaks of a pair specification, \eqn{k(peak2) / k(peak)} (the second peak is the numerator), taken from their stored
#' \code{k} whatever peaks lie between them; it is unitless and gives the selectivities of the standard test mixes
#' (Tanaka, SRM 870), which compare peaks that are not neighbours. Plates per metre (\code{Nm_*}) need the column length. The specific permeability
#' (\code{spermeability}), stored in mm\eqn{^2}, is evaluated and printed in \eqn{10^{-14}} m\eqn{^2} (unit
#' \code{"1e-14 m2"}), so that it can be printed with the at most 6 decimals of a specification. Labels in English,
#' Russian and Turkish are in \code{lcqc_labels(lang, "metric")}.
#'
#' @seealso \code{\link{lcqc_spec_eval}}, \code{\link{lcqc_labels}}
#' @export
#'
#' @examples
#' subset(lcqc_spec_metrics(), scope == "pair")
lcqc_spec_metrics <- function() {
  map <- lcqc_metric_map()
  pm <- .lcqc_plate_methods
  row <- function(metric, scope, source) {
    unit <- map$unit[match(metric, map$metric)]
    unit[is.na(unit)] <- ""
    data.frame(metric = metric, scope = scope, unit = unit, source = source, stringsAsFactors = FALSE)
  }
  out <- rbind(
    row(c("rt", "area", "height", "area_pct"), "peak", "peak_table"),
    row(c("k", "r", paste0("N_", pm), paste0("Nm_", pm), paste0("h_", pm), paste0("Nc_", pm), "W50", "Tf", "As", "SN"), "peak",
        "result"),
    row("rt_dev_ref", "peak", "reference"),
    row(c("Rs_USP", "Rs_TAN", "Rs_W50_2", "Rs_W0", "alpha", "pv"), "pair", "result"),
    row("k_ratio", "pair", "derived"),
    row("bp", "column", "run_value"),
    row(c("t0", "linvel", "porosity", "flowres", "permeability", "spermeability", "n_peaks", "pcap"), "column", "result"),
    row(c("rsd_rt", "rsd_area", "rsd_height"), "replicate", "replicate")
  )
  out$unit[out$metric %in% c("rt")] <- "min"
  out$unit[out$metric %in% c("area_pct", "rt_dev_ref", "rsd_rt", "rsd_area", "rsd_height")] <- "%"
  sc <- match(names(.lcqc_spec_scale), out$metric)
  out$unit[sc] <- unname(vapply(.lcqc_spec_scale, `[[`, "", "unit"))
  rownames(out) <- NULL
  out
}

#Metrics whose stored value is too small to print with at most 6 decimals (method_spec.decimals is 0 to 6) are
#evaluated in a scaled unit: the stored value times 'factor'. The specific permeability is stored in mm2 (about
#4e-8 for a 5 um column, which prints as 0.000000) and is compared in 1e-14 m2 (1 mm2 = 1e8 x 1e-14 m2), the unit of
#the literature (review of WP1 M1).
.lcqc_spec_scale <- list(spermeability = list(factor = 1e8, unit = "1e-14 m2"))

#' @title Round half away from zero
#'
#' @description Rounds numbers to a number of decimals the way results are printed and compared with specification
#' limits: halves are rounded away from zero (1.25 -> 1.3, -1.25 -> -1.3), unlike \code{round()}, which rounds halves to
#' even and is subject to binary representation (\code{round(2.675, 2)} is 2.67).
#'
#' @param x A \code{numeric} vector.
#' @param digits The number of decimals (a whole number from 0 to 15; negative values round to tens, hundreds, ...).
#'
#' @return A \code{numeric} vector of the same length (\code{NA} stays \code{NA}).
#'
#' @details A small tolerance is added before rounding, so that a half stored slightly below its decimal value (2.675
#' is 2.67499999999999982 in binary, 1.25 computed as 1.2499999999) still rounds up, while a value genuinely below the
#' half stays below it (12000.49999 rounds to 12000, 10000000.4995 to 10000000). The tolerance is 1e-10 of the value,
#' but at most 1e-9 in the value's own unit, and never less than a few units in the last place of the binary number.
#' This is the pharmacopoeial convention: the result is rounded to the digits of the limit and then compared with
#' it.
#'
#' @seealso \code{\link{lcqc_spec_eval}}
#' @export
#'
#' @examples
#' lcqc_round_half_up(c(1.25, 2.675, 1.24, -1.25), c(1, 2, 1, 1))
lcqc_round_half_up <- function(x, digits = 0) {
  x <- as.numeric(x)
  digits <- as.numeric(digits)
  if (any(!is.na(digits) & (digits != round(digits) | digits > 15))) {
    stop("'digits' must be whole numbers up to 15.", call. = FALSE)
  }
  s <- 10^digits
  y <- abs(x) * s
  #The tolerance, in units of the last digit kept (y): 1e-10 relative (spec 2.3 says 1e-9, which rounds 12000.49999
  #up to 12001; implementation note WP1), but at most 1e-9 absolute in x (1e-9 * s in y), so that a large value
  #genuinely below the half is not pushed over it (a relative 1e-10 alone rounds 10000000.4995 up to 10000001: review
  #of WP1, finding 7); and at least 64 units in the last place, the error of a computed half.
  tol <- pmax(pmin(1e-10 * y, 1e-9 * s), 64 * .Machine$double.eps * y)
  sign(x) * floor(y + tol + 0.5) / s
}

#The printed form of a value rounded to 'decimals' (a decimal point, no thousands separator, no '-0').
.lcqc_spec_printed <- function(x, decimals) {
  r <- lcqc_round_half_up(x, decimals)
  d <- rep_len(as.integer(decimals), length(r))
  out <- rep(NA_character_, length(r))
  ok <- !is.na(r) & !is.na(d)
  out[ok] <- sprintf("%.*f", pmax(d[ok], 0L), r[ok])
  out[ok] <- sub("^-(0(\\.0*)?)$", "\\1", out[ok])
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Identification of the named peaks (2.2, critique F21, R3, R16)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A 0/1 column of a method table (required, lower_incl, upper_incl) as integers. The database gives integers, but a
#definition built from JSON or app inputs may give TRUE/FALSE or text: "1"/"0", "true"/"false" (any case) are read as
#such. Anything else, NA included, is refused: as.logical("1") is NA, and treating that as 0 would fail open (an
#optional peak, an exclusive limit; review of WP1 M1).
.lcqc_bool01 <- function(x, what) {
  if (is.logical(x)) {
    v <- as.integer(x)
  } else if (is.numeric(x)) {
    v <- ifelse(x %in% c(0, 1), as.integer(x), NA_integer_)
  } else {
    t <- tolower(trimws(as.character(x)))
    v <- ifelse(t %in% c("1", "true"), 1L, ifelse(t %in% c("0", "false"), 0L, NA_integer_))
  }
  if (anyNA(v)) stop("'", what, "' must be 1 or 0 (TRUE or FALSE) in every row.", call. = FALSE)
  as.integer(v)
}

#The method peak table with every column of method_peak that identification uses (defaults filled), validated.
.lcqc_ident_method_peaks <- function(mp) {
  if (!is.data.frame(mp)) stop("'method_peaks' must be a data.frame.", call. = FALSE)
  n <- nrow(mp)
  g <- function(k, d) if (k %in% names(mp)) mp[[k]] else rep_len(d, n)
  out <- data.frame(peak_id = as.numeric(g("peak_id", seq_len(n))), stringsAsFactors = FALSE)
  out$uid <- as.character(g("uid", NA_character_))
  out$uid[is.na(out$uid)] <- as.character(out$peak_id[is.na(out$uid)])
  out$lineage_uid <- as.character(g("lineage_uid", NA_character_))
  out$lineage_uid[is.na(out$lineage_uid)] <- out$uid[is.na(out$lineage_uid)]
  out$seq <- as.integer(g("seq", seq_len(n)))
  out$name <- as.character(g("name", NA_character_))
  out$role <- as.character(g("role", "analyte"))
  out$id_by <- as.character(g("id_by", "rt"))
  out$target <- as.numeric(g("target", NA_real_))
  out$lo <- as.numeric(g("lo", NA_real_))
  out$hi <- as.numeric(g("hi", NA_real_))
  out$anchor_id <- as.numeric(g("anchor_id", NA_real_))
  out$pick <- as.character(g("pick", "flag"))
  out$required <- .lcqc_bool01(g("required", 1L), "required")
  codes <- lcqc_db_codes()
  bad <- c(if (anyNA(out$name) || any(!nzchar(trimws(out$name)))) "every method peak needs a name",
           if (anyDuplicated(out$peak_id) || anyNA(out$peak_id)) "peak_id must be unique",
           if (anyDuplicated(out$uid)) "uid must be unique",
           if (any(is.na(out$lo) | is.na(out$hi) | out$lo > out$hi)) "every window needs lo <= hi",
           if (!all(out$role %in% codes$peak_role)) "unknown role",
           if (!all(out$id_by %in% codes$ident_by)) "unknown id_by",
           if (!all(out$pick %in% codes$ident_pick)) "unknown pick rule")
  if (length(bad)) stop("Method peaks: ", paste(bad, collapse = "; "), ".", call. = FALSE)
  out$target[is.na(out$target)] <- ((out$lo + out$hi) / 2)[is.na(out$target)]
  out
}

#The detected peak table: peak_no, rt, area, area_pct (computed from the areas when not given); rows without a peak
#number or a retention time are dropped.
.lcqc_ident_peaks <- function(pk) {
  if (is.null(pk)) pk <- data.frame(peak_no = integer(), rt = numeric())
  if (!is.data.frame(pk) || !all(c("peak_no", "rt") %in% names(pk))) {
    stop("'peaks' must be a data.frame with the columns peak_no and rt.", call. = FALSE)
  }
  n <- nrow(pk)
  out <- data.frame(peak_no = as.integer(pk$peak_no), rt = as.numeric(pk$rt),
                    area = if ("area" %in% names(pk)) as.numeric(pk$area) else rep(NA_real_, n),
                    area_pct = if ("area_pct" %in% names(pk)) as.numeric(pk$area_pct) else rep(NA_real_, n),
                    stringsAsFactors = FALSE)
  out <- out[!is.na(out$peak_no) & !is.na(out$rt) & !duplicated(out$peak_no), , drop = FALSE]
  if (nrow(out) && all(is.na(out$area_pct)) && any(!is.na(out$area))) {
    tot <- sum(out$area, na.rm = TRUE)
    if (tot > 0) out$area_pct <- 100 * out$area / tot
  }
  out <- out[order(out$rt, out$peak_no), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#One round of identification. pos: a matrix (method peaks x detected peaks) of the peaks' positions on each method
#peak's own scale (minutes, or relative retention to its anchor); cands: a list of candidate peak indices per method
#peak; fixed: peak indices already taken (by a choice or an earlier round), which always win. Rules (2.2):
#* several candidates: pick 'flag' chooses none (ambiguous), 'largest' the largest area, 'nearest' the one nearest
#  the target;
#* a peak picked by two method peaks goes to the one whose target is nearer (then the lower seq); the other drops it
#  and falls back to its next candidate (contested);
#* a candidate of an undecided ('flag') method peak that another method peak picked is dropped (contested): a
#  definite pick is not taken away by an undecided window;
#* a peak already taken (fixed) is dropped from every candidate list; contested when it was the pick or one of the
#  undecided candidates.
#Returns list(pick (peak index or NA), n_cand, contested, ambiguous, cands).
.lcqc_ident_round <- function(mp, pos, area, cands, fixed = integer()) {
  n <- nrow(mp)
  pick1 <- function(i, cs) {
    if (!length(cs)) return(NA_integer_)
    if (length(cs) == 1L) return(cs)
    near <- cs[order(abs(pos[i, cs] - mp$target[i]), pos[i, cs])[1]]
    switch(mp$pick[i],
           flag = NA_integer_,
           nearest = near,
           largest = if (all(is.na(area[cs]))) near else cs[order(-area[cs], abs(pos[i, cs] - mp$target[i]))[1]])
  }
  contested <- logical(n)
  for (i in seq_len(n)) {
    hit <- intersect(cands[[i]], fixed)
    if (!length(hit)) next
    p0 <- pick1(i, cands[[i]])
    if ((is.na(p0) && length(cands[[i]]) > 1L) || (!is.na(p0) && p0 %in% hit)) contested[i] <- TRUE
    cands[[i]] <- setdiff(cands[[i]], hit)
  }
  repeat {
    picks <- vapply(seq_len(n), function(i) pick1(i, cands[[i]]), integer(1))
    got <- picks[!is.na(picks)]
    dup <- unique(got[duplicated(got)])
    if (length(dup)) {
      p <- dup[1]
      who <- which(picks %in% p)
      winner <- who[order(abs(pos[cbind(who, p)] - mp$target[who]), mp$seq[who])[1]]
      for (l in setdiff(who, winner)) {
        cands[[l]] <- setdiff(cands[[l]], p)
        contested[l] <- TRUE
      }
      next
    }
    changed <- FALSE
    for (i in which(is.na(picks) & lengths(cands) > 1L)) {
      hit <- intersect(cands[[i]], got)
      if (length(hit)) {
        cands[[i]] <- setdiff(cands[[i]], hit)
        contested[i] <- TRUE
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  list(pick = picks, n_cand = lengths(cands), contested = contested,
       ambiguous = is.na(picks) & lengths(cands) > 1L, cands = cands)
}

#' @title Identify the named peaks of a test method
#'
#' @description Gives each named peak of a method version (uracil, toluene, naphthalene, ...) the detected peak that
#' lies in its retention-time window, by the rules of the method's peak table, and flags every doubtful case.
#'
#' @param peaks The detected peak table: a \code{data.frame} with \code{peak_no} and \code{rt} (apex retention time,
#' min), and \code{area} and/or \code{area_pct} (the final peak table of \code{\link{lcqc_analysis_summary}}, or the
#' rows of \code{analysis_peak}).
#' @param method_peaks The named peaks (rows of \code{method_peak}): \code{peak_id}, \code{name}, \code{lo}, \code{hi},
#' and optionally \code{uid}, \code{lineage_uid}, \code{seq}, \code{role} (\code{"void"}, \code{"reference"},
#' \code{"analyte"}), \code{id_by} (\code{"rt"}: window in minutes; \code{"rrt"}: window in retention relative to the
#' peak \code{anchor_id}), \code{target}, \code{anchor_id}, \code{pick} (\code{"flag"} (default), \code{"largest"} or
#' \code{"nearest"}) and \code{required} (1/0).
#' @param choice \code{NULL}, or a resolved identification: a named \code{list} or vector, method peak \code{uid} ->
#' detected \code{peak_no} (from \emph{Resolve identification}). Only peaks of \code{peaks} can be chosen.
#' @param unassigned_max_pct Area percent from which a detected peak that no window took is reported (default 0.5;
#' the method version's \code{unassigned_max_pct}).
#'
#' @return A \code{data.frame}, one row per method peak in \code{seq} order: \code{peak_id}, \code{uid},
#' \code{lineage_uid}, \code{seq}, \code{name}, \code{role}, \code{peak_no} (\code{NA}: none given), \code{rt} (of the
#' detected peak), \code{n_candidates} (the peaks it chose from) and \code{flag} (\code{NA}, \code{"missing"},
#' \code{"optional_absent"}, \code{"ambiguous"}, \code{"contested"}, \code{"anchor_missing"} or \code{"resolved"}).
#' Attributes: \code{unassigned} (a \code{data.frame(peak_no, rt, area_pct)} of the detected peaks above
#' \code{unassigned_max_pct} that no window took), \code{candidates} (a named \code{list}, method peak uid -> the
#' detected peak numbers it chose from) and \code{flags} (the review flags: \code{"<flag>:<name>"} per flagged peak, and
#' \code{"unassigned_peak"}; see \code{\link{lcqc_flags}}).
#'
#' @details The rules (spec 2.2):
#' \enumerate{
#'   \item The \code{rt} peaks first. Candidates are the detected peaks whose apex lies in \code{[lo, hi]} (inclusive).
#'   Several candidates: \code{pick = "flag"} chooses none (flag \code{ambiguous}; its specifications are not
#'   evaluated until it is resolved), \code{"largest"} takes the largest area and \code{"nearest"} the one nearest the
#'   target, both flagged \code{ambiguous}.
#'   \item A detected peak goes to one method peak only. When two method peaks pick the same peak, the one whose
#'   target is nearer keeps it; the other falls back to its next candidate under its own rule and is flagged
#'   \code{contested}, or is missing when none is left. A candidate of an undecided (\code{"flag"}) peak that another
#'   method peak picked is dropped (\code{contested}).
#'   \item Then the \code{rrt} peaks, with \code{rrt = rt / rt(anchor)} and the same rules; peaks taken in step 1 are
#'   no longer available. A missing anchor gives \code{anchor_missing}. An undecided \code{rt} peak drops a candidate
#'   an \code{rrt} peak picked (\code{contested}) and is decided again among the rest; an \code{rrt} peak anchored on
#'   it is then placed. Window bounds are compared with a relative tolerance of \eqn{10^{-9}}.
#'   \item \code{choice} overrides steps 1-3 for the peaks it names (flag \code{resolved}); the peaks it gives are
#'   taken first.
#'   \item A required peak not found is \code{missing} (its specifications fail); an optional one is
#'   \code{optional_absent} (left out of the certificate and of the verdict).
#'   \item Unassigned peaks: every detected peak that no method peak took (and that is not a candidate of an undecided
#'   peak) with an area percent of at least \code{unassigned_max_pct} gives the blocking flag \code{unassigned_peak}.
#' }
#' The function is pure: the app, the headless engine and the record step run it on the same peak table and get the
#' same result.
#'
#' @seealso \code{\link{lcqc_spec_eval}}, \code{\link{lcqc_flags}}
#' @export
#'
#' @examples
#' pk <- data.frame(peak_no = 1:4, rt = c(1.02, 3.1, 4.95, 7.6), area = c(5, 40, 50, 30))
#' mp <- data.frame(peak_id = 1:3, name = c("uracil", "toluene", "naphthalene"), role = c("void", "reference", "analyte"),
#'                  lo = c(0.9, 4.8, 7.3), hi = c(1.1, 5.2, 7.9))
#' lcqc_identify_peaks(pk, mp)   # peak 2 (3.1 min) is unassigned
lcqc_identify_peaks <- function(peaks, method_peaks, choice = NULL, unassigned_max_pct = 0.5) {
  mp <- .lcqc_ident_method_peaks(method_peaks)
  pk <- .lcqc_ident_peaks(peaks)
  thr <- if (is.null(unassigned_max_pct) || !length(unassigned_max_pct) || is.na(unassigned_max_pct[1])) 0.5
         else as.numeric(unassigned_max_pct[1])
  n <- nrow(mp)
  np <- nrow(pk)
  pick <- rep(NA_integer_, n)
  ncand <- integer(n)
  flag <- rep(NA_character_, n)
  cand_list <- vector("list", n)

  #4. the choice: peaks named by uid, taken first
  #every wrong choice is a condition of class lcqc_ident_choice (the Resolve dialog shows its message)
  if (!is.null(choice) && length(choice)) {
    ch <- unlist(choice)
    if (is.null(names(ch)) || anyNA(names(ch)) || any(!nzchar(names(ch)))) {
      .lcqc_abort("lcqc_ident_choice", "The choice must be named by method peak uid.")
    }
    if (anyDuplicated(names(ch))) {
      .lcqc_abort("lcqc_ident_choice", "The choice names a method peak twice.", uids = unique(names(ch)[duplicated(names(ch))]))
    }
    unknown <- setdiff(names(ch), mp$uid)
    if (length(unknown)) {
      .lcqc_abort("lcqc_ident_choice", paste0("The choice names method peaks that do not exist: ",
                                              paste(unknown, collapse = ", "), "."), uids = unknown)
    }
    num <- suppressWarnings(as.numeric(ch))
    whole <- !is.na(num) & is.finite(num) & num == round(num)
    if (!all(whole)) {
      .lcqc_abort("lcqc_ident_choice", paste0("A chosen peak must be a peak number (a whole number), not: ",
                                              paste(ch[!whole], collapse = ", "), "."))
    }
    rows <- match(as.integer(num), pk$peak_no)
    if (anyNA(rows)) {
      .lcqc_abort("lcqc_ident_choice", paste0("Only peaks of the analysis's own peak table can be chosen (not: ",
                                              paste(ch[is.na(rows)], collapse = ", "), ")."),
                  peak_no = as.integer(num[is.na(rows)]))
    }
    if (anyDuplicated(rows)) {
      .lcqc_abort("lcqc_ident_choice", "One detected peak cannot be chosen for two method peaks.",
                  peak_no = unique(as.integer(num[duplicated(rows)])))
    }
    i <- match(names(ch), mp$uid)
    pick[i] <- rows
    flag[i] <- "resolved"
  }
  chosen <- !is.na(flag)
  #inclusive bounds with a relative tolerance of 1e-9: a relative retention is a quotient, and 3.45 / 3 is
  #1.1500000000000001 in binary, which a plain comparison puts outside a window ending at 1.15 (review of WP1 M1)
  window <- function(i, x) {
    which(x >= mp$lo[i] - 1e-9 * abs(mp$lo[i]) & x <= mp$hi[i] + 1e-9 * abs(mp$hi[i]))
  }

  #one round over the method peaks 'idx' with positions 'x_of(i)'
  run_round <- function(idx, x_of) {
    if (!length(idx)) return(invisible(NULL))
    pos <- matrix(NA_real_, nrow = n, ncol = max(np, 1L))
    cands <- vector("list", length(idx))
    for (k in seq_along(idx)) {
      x <- x_of(idx[k])
      if (np) pos[idx[k], seq_len(np)] <- x
      cands[[k]] <- if (np) window(idx[k], x) else integer()
    }
    r <- .lcqc_ident_round(mp[idx, , drop = FALSE], pos[idx, , drop = FALSE], pk$area, cands,
                           fixed = pick[!is.na(pick)])
    pick[idx] <<- r$pick
    ncand[idx] <<- r$n_cand
    for (k in seq_along(idx)) {
      i <- idx[k]
      cand_list[[i]] <<- r$cands[[k]]
      flag[i] <<- if (!is.na(r$pick[k])) {
        if (r$contested[k]) "contested" else if (r$n_cand[k] > 1L) "ambiguous" else NA_character_
      } else if (r$ambiguous[k]) {
        "ambiguous"
      } else if (mp$required[i] == 1L) "missing" else "optional_absent"
    }
  }
  #1-2. the rt peaks
  rt_idx <- which(!chosen & mp$id_by == "rt")
  run_round(rt_idx, function(i) pk$rt)
  #3. the rrt peaks: their anchor (an rt peak, or a chosen one) must have a peak
  rrt <- which(!chosen & mp$id_by == "rrt")
  anchor_of <- function(i) {
    a <- match(mp$anchor_id[i], mp$peak_id)
    if (is.na(a) || (mp$id_by[a] != "rt" && !chosen[a]) || is.na(pick[a])) NA_real_ else pk$rt[pick[a]]
  }
  rrt_round <- function(idx) {
    art <- vapply(idx, anchor_of, numeric(1))
    flag[idx[is.na(art) | art <= 0]] <<- "anchor_missing"
    ok <- idx[!is.na(art) & art > 0]
    run_round(ok, function(i) pk$rt / art[match(i, idx)])
  }
  rrt_round(rrt)
  #rule (a) across the rounds: an undecided rt window drops a candidate an rrt peak picked (contested) and is decided
  #again among the rest; an rrt peak whose anchor was that undecided window is then placed. Each pass removes a
  #candidate, so this ends.
  for (pass in seq_len(n + np + 1L)) {
    taken <- pick[!is.na(pick)]
    und <- rt_idx[is.na(pick[rt_idx]) & flag[rt_idx] %in% "ambiguous" &
                    vapply(rt_idx, function(i) any(cand_list[[i]] %in% taken), logical(1))]
    if (!length(und)) break
    run_round(und, function(i) pk$rt)
    waiting <- rrt[flag[rrt] %in% "anchor_missing" & !is.na(vapply(rrt, anchor_of, numeric(1)))]
    if (length(waiting)) rrt_round(waiting)
  }
  #the candidates of the undecided peaks (not reported as unassigned)
  undecided <- unlist(cand_list[is.na(pick) & flag %in% "ambiguous"])

  #the window candidates of the chosen peaks (for the record; their anchors are known now)
  for (i in which(chosen)) {
    x <- if (mp$id_by[i] == "rt") pk$rt else {
      a <- match(mp$anchor_id[i], mp$peak_id)
      if (!is.na(a) && !is.na(pick[a])) pk$rt / pk$rt[pick[a]] else rep(NA_real_, np)
    }
    cand_list[[i]] <- window(i, x)
    ncand[i] <- length(cand_list[[i]])
  }

  #5. unassigned peaks
  taken <- pick[!is.na(pick)]
  free <- setdiff(seq_len(np), c(taken, undecided))
  free <- free[!is.na(pk$area_pct[free]) & pk$area_pct[free] >= thr]
  unassigned <- data.frame(peak_no = pk$peak_no[free], rt = pk$rt[free], area_pct = pk$area_pct[free],
                           stringsAsFactors = FALSE)

  out <- data.frame(peak_id = mp$peak_id, uid = mp$uid, lineage_uid = mp$lineage_uid, seq = mp$seq, name = mp$name,
                    role = mp$role, peak_no = pk$peak_no[pick], rt = pk$rt[pick], n_candidates = as.integer(ncand),
                    flag = flag, stringsAsFactors = FALSE)
  if (all(is.na(pick))) {
    out$peak_no <- rep(NA_integer_, n)
    out$rt <- rep(NA_real_, n)
  }
  ord <- order(out$seq, out$peak_id)
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  cands <- lapply(cand_list[ord], function(ix) pk$peak_no[ix])
  names(cands) <- out$uid
  fl <- !is.na(out$flag) & out$flag != "resolved"
  flags <- c(if (any(fl)) paste0(out$flag[fl], ":", out$name[fl]), if (nrow(unassigned)) "unassigned_peak")
  if (is.null(flags)) flags <- character()
  attr(out, "unassigned") <- unassigned
  attr(out, "candidates") <- cands
  attr(out, "flags") <- flags
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Evaluation of specifications and the automatic verdict (2.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The specification table with every column the evaluation uses (defaults filled), validated.
.lcqc_spec_rows <- function(specs) {
  if (!is.data.frame(specs)) stop("'specs' must be a data.frame.", call. = FALSE)
  n <- nrow(specs)
  g <- function(k, d) if (k %in% names(specs)) specs[[k]] else rep_len(d, n)
  metrics <- lcqc_spec_metrics()
  out <- data.frame(spec_id = as.numeric(g("spec_id", seq_len(n))), metric = as.character(g("metric", NA)),
                    stringsAsFactors = FALSE)
  out$scope <- as.character(g("scope", NA_character_))
  miss <- is.na(out$scope)
  out$scope[miss] <- metrics$scope[match(out$metric[miss], metrics$metric)]
  out$peak_id <- as.numeric(g("peak_id", NA_real_))
  out$peak2_id <- as.numeric(g("peak2_id", NA_real_))
  out$lower <- as.numeric(g("lower", NA_real_))
  out$upper <- as.numeric(g("upper", NA_real_))
  out$lower_incl <- .lcqc_bool01(g("lower_incl", 1L), "lower_incl")
  out$upper_incl <- .lcqc_bool01(g("upper_incl", 1L), "upper_incl")
  out$decimals <- as.integer(g("decimals", NA_integer_))
  out$limit_rule <- as.character(g("limit_rule", "fixed"))
  out$limit_rule[is.na(out$limit_rule)] <- "fixed"
  out$severity <- as.character(g("severity", "release"))
  out$severity[is.na(out$severity)] <- "release"
  bad <- c(if (anyNA(out$metric)) "every specification needs a metric",
           if (anyNA(out$scope) || !all(out$scope %in% lcqc_db_codes()$spec_scope)) "unknown or missing scope",
           if (anyNA(out$decimals) || any(out$decimals < 0L | out$decimals > 6L)) "decimals must be 0 to 6",
           if (anyDuplicated(out$spec_id)) "spec_id must be unique")
  if (length(bad)) stop("Specifications: ", paste(bad, collapse = "; "), ".", call. = FALSE)
  out
}

#' @title Evaluate the specifications of a test method
#'
#' @description Evaluates each specification of a method version against the results of one analysis: takes the
#' value through the identification of the named peaks, rounds it to the specification's decimals as it is printed,
#' and compares the rounded value with the limits.
#'
#' @param summary The results of the analysis: a \code{list} with \code{peaks} (\code{data.frame(peak_no, rt,
#' height, area, area_pct)}) and \code{results} (\code{data.frame(metric, peak_no, peak2_no, value)}, column values
#' under peak 0), as \code{\link{lcqc_analysis_summary}} gives them or the database stores them
#' (\code{analysis_peak}, \code{analysis_result}).
#' @param ident The identification (\code{\link{lcqc_identify_peaks}}) of the analysis under the method version.
#' @param specs The specifications (rows of \code{method_spec}): \code{spec_id}, \code{metric}, \code{scope},
#' \code{peak_id}, \code{peak2_id} (method peaks, as in \code{ident}), \code{lower}, \code{upper}, \code{lower_incl},
#' \code{upper_incl} (1: \eqn{\ge}/\eqn{\le}, 0: >/<), \code{decimals} and \code{severity}.
#' @param run_values Per-run values, a \code{list}: \code{bp} (the back pressure, in the method's unit) and
#' \code{bp_unit} (the method's \code{bp_unit}). Without \code{bp}, the summary's own back pressure (tab 9, in bar) is
#' used only when \code{bp_unit} is \code{"bar"} (detail \code{{"source":"file"}}); otherwise the \code{bp}
#' specification has no value and the flag \code{no_bp} is raised. Names are matched exactly.
#' @param reference For \code{rt_dev_ref}: the named peaks of the method version's reference analysis, a
#' \code{data.frame(lineage_uid, rt)}; its attribute \code{"analysis"} (for example \code{"A-000101"}) goes into the
#' detail. \code{NULL}: none.
#'
#' @return A \code{data.frame}, one row per specification: \code{spec_id}, \code{value} (unrounded),
#' \code{value_printed} (rounded half away from zero to \code{decimals}, with a decimal point), \code{limit_lower},
#' \code{limit_upper}, \code{pass} (1, 0, or \code{NA} when not evaluated), \code{problem} (\code{NA},
#' \code{"missing_peak"}, \code{"optional_absent"}, \code{"ambiguous"}, \code{"no_value"}, \code{"rsd_n"} or
#' \code{"no_reference"}) and \code{detail} (JSON or \code{NA}). Attribute \code{flags}: the review flags of the
#' identification (see \code{\link{lcqc_flags}}), \code{"no_bp"} when a back-pressure specification has no value,
#' and \code{"no_release_spec"} when none of the specifications is a release one (the test is evaluated for
#' information only and gets no automatic pass, \code{\link{lcqc_spec_verdict}}).
#'
#' @details A required peak that was not found fails its specifications (\code{pass = 0}, \code{missing_peak}); an
#' optional one that was not found (\code{optional_absent}), an undecided (\code{ambiguous}) peak, a missing anchor or
#' a missing value leave the specification unevaluated (\code{pass = NA}). A \code{replicate} specification (%RSD)
#' cannot be evaluated on a single injection (\code{rsd_n}); a replicate group evaluates it. \code{k_ratio} is
#' \eqn{k(peak2) / k(peak)} from the stored \code{k} of the two identified peaks (no value when either \code{k} is
#' missing or the first is 0). The comparison is the
#' simple acceptance rule (no guard band) on the rounded value: \code{value_printed} \eqn{\ge} \code{lower} (or >)
#' and \eqn{\le} \code{upper} (or <). A \code{fixed} specification without any limit (allowed for an information
#' specification only: a test-mix parameter whose limits are still to be determined from measured data) stores its
#' value and \code{value_printed} with \code{pass = NA} and no problem: it is neither passed nor failed.
#'
#' @seealso \code{\link{lcqc_spec_verdict}}, \code{\link{lcqc_identify_peaks}}, \code{\link{lcqc_round_half_up}},
#' \code{\link{lcqc_spec_metrics}}
#' @export
lcqc_spec_eval <- function(summary, ident, specs, run_values = list(), reference = NULL) {
  sp <- .lcqc_spec_rows(specs)
  peaks <- if (is.list(summary) && is.data.frame(summary$peaks)) summary$peaks else data.frame(peak_no = integer())
  res <- if (is.list(summary) && is.data.frame(summary$results)) summary$results else
    data.frame(metric = character(), peak_no = integer(), peak2_no = integer(), value = numeric())
  if (!"peak2_no" %in% names(res)) res$peak2_no <- rep(0L, nrow(res))
  if (!is.data.frame(ident)) stop("'ident' must be the result of lcqc_identify_peaks().", call. = FALSE)
  json <- function(x) .lcqc_canonical_json(x)
  n <- nrow(sp)
  out <- data.frame(spec_id = sp$spec_id, value = rep(NA_real_, n), value_printed = rep(NA_character_, n),
                    limit_lower = sp$lower, limit_upper = sp$upper, pass = rep(NA_integer_, n),
                    problem = rep(NA_character_, n), detail = rep(NA_character_, n), stringsAsFactors = FALSE)
  #state of one method peak: list(peak_no, problem, pass, detail)
  rank <- c(missing_peak = 1, optional_absent = 2, ambiguous = 3, no_value = 4)
  peak_state <- function(pid) {
    i <- match(pid, ident$peak_id)
    if (is.na(pid) || is.na(i)) return(list(peak_no = NA_integer_, problem = "no_value", pass = NA_integer_, detail = NULL))
    f <- ident$flag[i]
    p <- ident$peak_no[i]
    if (!is.na(p)) return(list(peak_no = as.integer(p), problem = NA_character_, pass = NA_integer_, detail = NULL))
    switch(if (is.na(f)) "none" else f,
           missing = list(peak_no = NA_integer_, problem = "missing_peak", pass = 0L, detail = NULL),
           optional_absent = list(peak_no = NA_integer_, problem = "optional_absent", pass = NA_integer_, detail = NULL),
           ambiguous = list(peak_no = NA_integer_, problem = "ambiguous", pass = NA_integer_, detail = NULL),
           list(peak_no = NA_integer_, problem = "no_value", pass = NA_integer_,
                detail = if (!is.na(f)) list(flag = f)))
  }
  result_value <- function(metric, p1, p2 = 0L) {
    if (p2 == 0L) {
      v <- res$value[res$metric == metric & res$peak_no == p1 & res$peak2_no == 0L]
    } else {
      v <- res$value[res$metric == metric & ((res$peak_no == p1 & res$peak2_no == p2) |
                                               (res$peak_no == p2 & res$peak2_no == p1))]
    }
    v <- suppressWarnings(as.numeric(v))
    v <- v[!is.na(v)]
    if (length(v)) v[1] else NA_real_
  }
  peak_value <- function(metric, p) {
    if (!metric %in% names(peaks)) return(NA_real_)
    v <- suppressWarnings(as.numeric(peaks[[metric]][match(p, peaks$peak_no)]))
    if (length(v) && is.finite(v)) v else NA_real_
  }
  flags <- attr(ident, "flags") %||% character()
  for (k in seq_len(n)) {
    s <- sp[k, ]
    value <- NA_real_
    state <- list(problem = NA_character_, pass = NA_integer_, detail = NULL)
    if (s$scope == "replicate") {
      state <- list(problem = "rsd_n", pass = NA_integer_, detail = list(n = 1L))
    } else if (s$scope == "column") {
      if (s$metric == "bp") {
        #exact names: run_values$bp would also match bp_system or bp_unit (partial matching of lists)
        value <- .lcqc_num1(run_values[["bp", exact = TRUE]])
        #the summary's own value (a bare number typed in tab 9) is taken as bar; it is used only when the caller says
        #the method's unit is bar, and the detail says where it came from
        unit <- tolower(.lcqc_txt1(run_values[["bp_unit", exact = TRUE]]) %|na|% "")
        if (is.na(value) && identical(unit, "bar")) {
          value <- result_value("bp", 0L)
          if (!is.na(value)) state$detail <- list(source = "file")
        }
        if (is.na(value)) flags <- c(flags, "no_bp")
      } else {
        value <- result_value(s$metric, 0L)
        if (is.na(value) && s$metric == "n_peaks" && "peak_no" %in% names(peaks)) value <- nrow(peaks)
        if (s$metric %in% names(.lcqc_spec_scale)) value <- value * .lcqc_spec_scale[[s$metric]]$factor
      }
    } else if (s$scope == "peak") {
      st <- peak_state(s$peak_id)
      if (is.na(st$peak_no)) {
        state <- st
      } else if (s$metric %in% c("rt", "area", "height", "area_pct")) {
        value <- peak_value(s$metric, st$peak_no)
      } else if (s$metric == "rt_dev_ref") {
        rt <- peak_value("rt", st$peak_no)
        lin <- ident$lineage_uid[match(s$peak_id, ident$peak_id)]
        ref_rt <- if (is.data.frame(reference) && all(c("lineage_uid", "rt") %in% names(reference)))
          suppressWarnings(as.numeric(reference$rt[match(lin, reference$lineage_uid)])) else NA_real_
        ref_lab <- attr(reference, "analysis")
        if (!length(ref_rt) || is.na(ref_rt) || ref_rt <= 0) {
          state <- list(problem = "no_reference", pass = NA_integer_,
                        detail = if (!is.null(ref_lab)) list(reference = as.character(ref_lab)))
        } else {
          value <- 100 * (rt - ref_rt) / ref_rt
          state$detail <- c(list(reference_rt = ref_rt), if (!is.null(ref_lab)) list(reference = as.character(ref_lab)))
        }
      } else {
        value <- result_value(s$metric, st$peak_no)
      }
    } else if (s$scope == "pair") {
      a <- peak_state(s$peak_id)
      b <- peak_state(s$peak2_id)
      if (is.na(a$peak_no) || is.na(b$peak_no)) {
        cand <- Filter(function(z) !is.na(z$problem), list(a, b))
        state <- cand[[order(rank[vapply(cand, function(z) z$problem, "")])[1]]]
      } else if (s$metric == "k_ratio") {
        #directed: k of the second peak over k of the first, whatever lies between them (Phase 6, 2.1)
        value <- result_value("k", b$peak_no) / result_value("k", a$peak_no)
      } else {
        value <- result_value(s$metric, a$peak_no, b$peak_no)
      }
    }
    if (!is.finite(value)) value <- NA_real_
    out$value[k] <- value
    if (!is.na(value)) {
      printed <- .lcqc_spec_printed(value, s$decimals)
      pv <- as.numeric(printed)
      ok_lo <- is.na(s$lower) || (if (s$lower_incl == 1L) pv >= s$lower else pv > s$lower)
      ok_hi <- is.na(s$upper) || (if (s$upper_incl == 1L) pv <= s$upper else pv < s$upper)
      out$value_printed[k] <- printed
      #a fixed specification without limits (an information one: a test-mix parameter) stores its value and is not
      #judged: neither pass nor fail
      no_limit <- s$limit_rule == "fixed" && is.na(s$lower) && is.na(s$upper)
      out$pass[k] <- if (no_limit) NA_integer_ else as.integer(ok_lo && ok_hi)
    } else {
      out$problem[k] <- if (is.na(state$problem)) "no_value" else state$problem
      out$pass[k] <- state$pass
    }
    if (!is.null(state$detail) && length(state$detail)) out$detail[k] <- json(state$detail)
  }
  #no release specification at all: evaluated for information only, no automatic pass (lcqc_spec_verdict())
  if (n && !any(sp$severity == "release")) flags <- c(flags, "no_release_spec")
  attr(out, "flags") <- unique(flags)
  out
}

#' @title Automatic verdict of an evaluation
#'
#' @description Gives the automatic verdict of a test from its specification results: \code{"fail"} when a release
#' specification failed, \code{"incomplete"} when nothing failed but something could not be evaluated, else
#' \code{"pass"}.
#'
#' @param results The specification results (\code{\link{lcqc_spec_eval}}, or the stored \code{analysis_spec_result}
#' rows): \code{spec_id}, \code{pass} and \code{problem}.
#' @param specs The specifications (\code{spec_id} and \code{severity}: \code{"release"} decides, \code{"info"} is
#' printed only; without \code{severity} every specification is a release one).
#'
#' @return \code{"pass"}, \code{"fail"} or \code{"incomplete"}.
#'
#' @details Only release specifications decide, and not those of an optional peak that is absent
#' (\code{optional_absent}). Any \code{pass = 0} gives \code{"fail"}; else any unevaluated one (\code{pass = NA})
#' gives \code{"incomplete"}; else \code{"pass"}. With no deciding specification at all the verdict is
#' \code{"incomplete"}: nothing was checked, so nothing can pass. This is the case of a method version with
#' information specifications only (a method made from a test-mix preset, whose parameters carry no limits until
#' they are set from measured data): its tests are evaluated (values stored, trended and profiled) and raise the
#' flag \code{"no_release_spec"} (\code{\link{lcqc_spec_eval}}), but never pass automatically, so no conforming
#' certificate can be requested from them.
#'
#' @seealso \code{\link{lcqc_spec_eval}}
#' @export
lcqc_spec_verdict <- function(results, specs) {
  if (!is.data.frame(results) || !nrow(results)) return("incomplete")
  sev <- if (is.data.frame(specs) && "severity" %in% names(specs)) {
    as.character(specs$severity[match(results$spec_id, specs$spec_id)])
  } else rep("release", nrow(results))
  sev[is.na(sev)] <- "release"
  prob <- if ("problem" %in% names(results)) as.character(results$problem) else rep(NA_character_, nrow(results))
  deciding <- sev == "release" & (is.na(prob) | prob != "optional_absent")
  p <- suppressWarnings(as.integer(results$pass[deciding]))
  if (!length(p)) return("incomplete")
  if (any(p %in% 0L)) return("fail")
  if (anyNA(p)) return("incomplete")
  "pass"
}
