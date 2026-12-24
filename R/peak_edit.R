#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Peak editor: manual edits of a chrom_detect() result (design/peak_editor_spec.md)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The analyst can move the start or end of a group of peaks, move the drop line between two fused peaks, give two fused peaks
#separate baselines (valley to valley) or join two neighbouring groups under one baseline, merge a peak into its taller neighbour,
#delete a peak (its range becomes baseline), split a peak at a drop line placed inside it, and add a peak that the detection missed.
#Every edit is a row of an edit log (lcqc_peak_edits). lcqc_peak_edit() replays the log, row by row, on the unedited detection
#result (the 'base') and returns a result of the same shape, as if the detection had found the edited peaks: tabs 5-9 of the app,
#the headless engine and every chrom_* function read it unchanged. Nothing about a peak is typed in by hand: the limits move along
#the trace (a baseline always starts and ends on the signal), and the top, inflection points and type of a split or added peak are
#found by the detection's own marker functions (peakmark, markmerge, det_infs, inf_refine, find_ups) on the stored chromatogram. An
#added peak, and the new part of a split peak, must pass a noise test. Rows that break a rule are refused with a plain-language
#message (a condition of class 'lcqc_peak_edit_error' with the English text as 'key' and the values as 'args', so that the app can
#translate it); a broken invariant of the result is a bug and stops with class 'lcqc_peak_edit_invariant'.
#The edits are marked inside LCQC only (the 'edit' column, the information lines, results$Peak_Edits); they are never printed on
#the PDF report or a certificate.

#Constants of the peak editor (section numbers of design/peak_editor_spec.md):
#.PE_SPLIT_HT, .PE_SPLIT_VALLEY: a merged peak whose height is at least 10 % of the survivor's, or whose valley lies at least 50 % of
#  the survivor's height above the group baseline, may be half of a split peak (4.4; the editor warns)
#.PE_MIN_SN: the S/N ratio (2H/h) an added peak or the new part of a split peak must reach (3, the detection limit; 4.11, Q10)
#.PE_WANDER_K: its own height must be at least this many times the baseline wander at peak scale (.pe_noise_block; 4.11)
#.PE_MARGIN: a limit keeps this many points from the apex of its peak (4.3)
#.PE_MIN_DIFF: a peak keeps at least 5 points (end - start >= 4; 4.3)
#.PE_PAD: the fewest points added on either side of a peak when its markers are found on a window of the chromatogram (4.10; the
#  peak's own width when that is larger)
#.PE_FOOT_K, .PE_FOOT_F: a limit of a peak added by a click is the first valley (seen from its top) that lies within the larger of
#  .PE_FOOT_K times the baseline wander and .PE_FOOT_F times the top's height of the lowest point on that side (at most half way to
#  the top; .pe_click_limits; 4.11)
.PE_SPLIT_HT <- 0.10
.PE_SPLIT_VALLEY <- 0.50
.PE_MIN_SN <- 3
.PE_WANDER_K <- 3
.PE_MARGIN <- 2
.PE_MIN_DIFF <- 4
.PE_PAD <- 20
.PE_FOOT_K <- 3
.PE_FOOT_F <- 0.05
.PE_ACTIONS <- c("set", "join", "separate", "merge", "delete", "split", "add")
.PE_LOG_TYPES <- c(action = "character", rt_apex = "numeric", limit = "character", rt_to = "numeric", how = "character",
                   rt_lo = "numeric", rt_hi = "numeric", rt_new = "numeric", rt_from = "numeric", rt_apex_was = "numeric",
                   at = "character", by = "character", reason = "character")
.PE_RECORD_COLS <- c("rt_from", "rt_apex_was", "at", "by", "reason")
.PE_TAGS <- c("moved", "merged", "joined", "separated", "split", "added", "recomputed")

#The refusal messages (4.2, 4.12). Each is also the i18n key of the app; '%s' are filled with 'args', which are only numbers (times
#in minutes, peak numbers, S/N ratios, row numbers), never words, so that the app can format them in its language; a refusal that
#differs only by a word (the kind of limit, the side) has a key of its own.
.PE_KEYS <- list(
  no_top = "No detected peak has its top at %s min.",
  no_start = "The peak at %s min is not the first peak of its group, so it has no start to move.",
  no_end = "The peak at %s min is not the last peak of its group.",
  no_drop = "The peak at %s min is not fused with a next peak, so it has no boundary with it.",
  b_start = "The start of the peak at %s min must lie between %s and %s min.",
  b_end = "The end of the peak at %s min must lie between %s and %s min.",
  b_drop = "The boundary of the peak at %s min with the next peak must lie between %s and %s min.",
  min_pts = "A peak must keep at least 5 data points.",
  no_nb_left = "The peak at %s min has no neighbour on the left to merge with.",
  no_nb_right = "The peak at %s min has no neighbour on the right to merge with.",
  nb_sep_left = "The peak at %s min is not fused with its neighbour on the left: join the two groups first, then merge.",
  nb_sep_right = "The peak at %s min is not fused with its neighbour on the right: join the two groups first, then merge.",
  not_lower = "The peak at %s min is not lower than its neighbour; merge from the other peak.",
  no_next = "There is no next group to join.",
  join_at = "The groups cannot be joined at %s min: the meeting point must lie between %s and %s min.",
  last = "The only remaining peak cannot be deleted.",
  other = "These edits were made on another detection result. Run the detection again or discard the edits.",
  blank = "Pass the blank explicitly.",
  sep_room = "The peaks at %s and %s min cannot be given separate baselines: the next peak starts too close to its top.",
  sep_at = "The boundary of the peak at %s min is not at %s min.",
  split_b = "The peak at %s min cannot be split at %s min: each part needs at least 5 data points, and the drop line must keep 2 points from the top.",
  split_done = "The peak at %s min is already split near %s min.",
  split_own = "The part of the peak at %s min from %s to %s min has no peak of its own.",
  click_top = "No peak top near %s min: zoom in and click closer to the top, or draw its baseline.",
  click_room = "The peak at %s min lies too close to its neighbours to be added by a click: draw its baseline (an end may lie on a neighbour's outer limit).",
  in_peak = "That top lies inside peak %s; use Split to separate it.",
  crosses = "The baseline drawn crosses peak %s; draw it outside the peaks.",
  short = "The line drawn is too short: drag from the start to the end of the peak.",
  draw_top = "There is no peak top between %s and %s min.",
  detected = "The signal between %s and %s min is now detected as peak %s.",
  sn = "The signal at %s min does not rise clearly above the noise (S/N %s; at least %s is needed).",
  wander = "The signal at %s min does not stand out from the baseline wander around it.",
  shape = "The signal between %s and %s min has no peak shape (no curvature of its own).",
  moved_new = "The new peak at %s min is found at %s min in this LCQC version.",
  invalid = "The edit log is not valid.",
  invalid_row = "Row %s of the edit log is not valid."
)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: conditions, results and the context of a detection
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the number of decimals of the retention times in the edit lines and refusals: enough to tell neighbouring data points
#apart (the decimals of the median sampling interval 'dt'; at least 2, at most 8). Rounded to 2 decimals as in the information of the
#detection, a move of a few points read "moved from 2.04 to 2.04 min" (dt = 0.002 min).
.pe_tdig <- function(dt) if(isTRUE(is.finite(dt) && dt > 0)) as.integer(min(8, max(2, ceiling(-log10(dt) - 1e-9)))) else 2L

#INTERNAL: retention times 'x' as text with 'dig' decimals (a fixed number, so that the times of one line line up)
.pe_tnum <- function(x, dig) vapply(as.numeric(x), function(v) if(!is.finite(v)) as.character(v) else formatC(v, format = "f", digits = dig), character(1))

#INTERNAL: marks the retention times 'x' among the values of a refusal: the message writes them with the decimals of
#the context 'ctx' (.pe_tdig); 'args' of the condition keep the plain numbers
.pe_t <- function(x, ctx) structure(as.numeric(x), pe_digits = ctx$tdig)

#INTERNAL: a value of a refusal message as text (times marked by .pe_t with their decimals; other numbers with .info_num, as in the
#information of the detection)
.pe_fmt <- function(v) {
  dg <- attr(v, "pe_digits")
  if(!is.null(dg)) paste(.pe_tnum(v, dg), collapse = ", ") else
    if(is.numeric(v)) paste(.info_num(v), collapse = ", ") else paste(as.character(v), collapse = ", ")
}

#INTERNAL: stop with a refusal: a condition of class c("lcqc_peak_edit_error", "lcqc_detect_error", "error", "condition") whose
#message is the key (an element of .PE_KEYS, the English text) filled with the values '...', and which also holds 'key', the plain
#values 'args' (so the app translates the key and formats the numbers in its language) and 'tdigits' (the decimals of the times in
#the message, NA when it has none). '.detail' (English, for the R console only: the reason an edit log is not valid) is appended
#to the message in brackets and kept as 'detail'. 'lcqc_detect_error' lets callers that show detection messages as they are (the
#app, the engine) show these too.
.pe_stop <- function(key, ..., .detail = NULL) {
  args <- list(...)
  msg <- if(length(args)) do.call(sprintf, c(list(key), lapply(args, .pe_fmt))) else key
  if(!is.null(.detail)) msg <- paste0(msg, " (", .detail, ")")
  dg <- unlist(lapply(args, function(v) attr(v, "pe_digits")))
  args <- lapply(args, function(v) { attr(v, "pe_digits") <- NULL; v })
  stop(structure(class = c("lcqc_peak_edit_error", "lcqc_detect_error", "error", "condition"),
                 list(message = msg, call = NULL, key = key, args = args, tdigits = if(length(dg)) dg[1] else NA_integer_,
                      detail = .detail)))
}

#INTERNAL: stop on a broken invariant of an edited result (a bug, not a user error; 4.6): class 'lcqc_peak_edit_invariant'
.pe_bug <- function(msg) {
  stop(structure(class = c("lcqc_peak_edit_invariant", "error", "condition"),
                 list(message = paste0("Peak editor: an internal check of the edited result failed (", msg, "). Please report this."), call = NULL)))
}

#INTERNAL: the 'results' element of a chrom_detect() result 'det' (given whole, as list(results, plots), or as its results)
.pe_results <- function(det) {
  if(is.list(det) && is.list(det[["results"]]) && is.data.frame(det[["results"]][["Peak_Extents"]]) &&
     is.data.frame(det[["results"]][["Chromatogram"]])) return(det[["results"]])
  if(is.list(det) && is.data.frame(det[["Peak_Extents"]]) && is.data.frame(det[["Chromatogram"]])) return(det)
  stop("Argument 'det' must be a result of chrom_detect() (or its 'results' element)!")
}

#INTERNAL: the blank injection the S/N ratios of changed peaks are measured with (4.1). 'blank = "auto"': the blank in the call of
#the detection when it is absent or NULL there (no blank) or a data.frame (a call made with do.call holds the data itself); a blank
#given as a variable name or another expression cannot be looked up safely and is refused ("Pass the blank explicitly."). Else a
#data.frame, or NULL. Every blank is prepared as chrom_detect() prepares it (.blank_prep).
.pe_blank <- function(res, blank = "auto") {
  vars <- colnames(res[["Chromatogram"]])[1:2]
  if(identical(blank, "auto")) {
    cl <- res[["call"]]
    b <- if((is.call(cl) || is.list(cl)) && "blank" %in% names(cl)) cl[["blank"]] else NULL
    if(is.null(b)) return(NULL)
    if(is.data.frame(b)) return(.blank_prep(b, vars))
    .pe_stop(.PE_KEYS$blank)
  }
  if(is.null(blank)) return(NULL)
  .blank_prep(blank, vars)
}

#INTERNAL: the points of a peak at peak scale for the block noise (.pe_noise_block): max(20, 5 times the median width at half height
#of the peaks in points, W1/2 = 1.18 times the inflection point width), so that a block is about five peaks wide whatever the time base
.pe_block_pts <- function(pe) {
  w <- 1.18*suppressWarnings(as.numeric(pe[["inf_wd"]]))
  w <- w[is.finite(w) & w > 0]
  if(!length(w)) return(20)
  max(20, round(5*stats::median(w)))
}

#INTERNAL: what the editor needs of a detection result 'res' (its 'results' element), in one list: the time, the baseline-corrected
#signal ('csig': heights and areas are measured on it), the smoothed signal ('ssig': the detection's markers, group baselines and
#valleys), the derivatives, the derivative thresholds, the settings of the detection (.detect_setting: mpts, crosspts, smooth,
#sn_win), the marker merge width 'Marker_w', the median sampling interval 'dt' (and 'tdig', the decimals of the times in the edit
#lines and refusals, .pe_tdig), the blank and the noise h of the S/N ratios with its
#source (4.5 step 4): with a blank, "blank" (h per peak); else results$Noise_h ("stored"; a NA there means the detection had no h:
#"none"); for results made before Noise_h was kept, 2*pk_ht/sn_ratio of the first peak where both are finite ("ratio"), else "none".
#The block size of the block noise comes from the base: an edited result keeps it in Peak_Edits$block_pts.
.pe_ctx <- function(res, blank = NULL) {
  ch <- res[["Chromatogram"]]
  nm <- colnames(ch)
  sm <- grep("^Smooth_", nm)[1]
  if(is.na(sm)) sm <- 3
  col <- function(x, alt) if(x %in% nm) ch[[x]] else ch[[alt]]
  ctx <- list(t = as.numeric(ch[[1]]), csig = as.numeric(ch[[3]]), ssig = as.numeric(ch[[sm]]),
              fd = col("FDs", "FDs"), sd = col("SDs", "SDs"), fds = col("FDs_smooth", "FDs"), sds = col("SDs_smooth", "SDs"),
              n = nrow(ch))
  dt <- stats::median(diff(ctx$t))
  if(!is.finite(dt) || dt <= 0) dt <- diff(range(ctx$t))/max(1, ctx$n - 1)
  ctx$dt <- dt
  ctx$tdig <- .pe_tdig(dt)
  dl <- res[["Derivative_Limits"]]
  ctx$FD <- unname(as.numeric(dl[["FD"]])); ctx$SD <- unname(as.numeric(dl[["SD"]]))
  ctx$mpts <- rep_len(as.numeric(.detect_setting(res, "mpts")), 2)
  ctx$crosspts <- rep_len(as.numeric(.detect_setting(res, "crosspts")), 2)
  ctx$smooth <- rep_len(as.character(.detect_setting(res, "smooth")), 2)
  ctx$sn_win <- as.numeric(.detect_setting(res, "sn_win"))[1]
  mw <- res[["Marker_w"]]
  ctx$marker_w <- if(is.numeric(mw) && length(mw) == 1) as.numeric(mw) else NA_real_
  ctx$blank <- blank
  pe <- res[["Peak_Extents"]]
  if(!is.null(blank)) {
    ctx$h <- NA_real_; ctx$h_src <- "blank"
  } else if("Noise_h" %in% names(res)) {
    ctx$h <- as.numeric(res[["Noise_h"]])[1]; ctx$h_src <- if(is.finite(ctx$h)) "stored" else "none"
  } else {
    ok <- which(is.finite(pe[["pk_ht"]]) & is.finite(pe[["sn_ratio"]]) & pe[["sn_ratio"]] != 0)
    ctx$h <- if(length(ok)) 2*pe[["pk_ht"]][ok[1]]/pe[["sn_ratio"]][ok[1]] else NA_real_
    ctx$h_src <- if(is.finite(ctx$h)) "ratio" else "none"
  }
  pe_old <- res[["Peak_Edits"]]
  ctx$block_pts <- if(is.list(pe_old) && is.numeric(pe_old[["block_pts"]])) pe_old[["block_pts"]] else .pe_block_pts(pe)
  ctx
}

#INTERNAL: the index of the data point nearest to each time 'x' (the earlier one on a tie)
.pe_idx <- function(ctx, x) {
  tt <- ctx$t
  j <- findInterval(x, tt, all.inside = TRUE)
  as.integer(ifelse(abs(tt[j + 1] - x) < abs(x - tt[j]), j + 1, j))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: the edit log
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Edit log of manual peak edits
#'
#' @description Returns an empty edit log, or checks and normalises one, for \code{\link{lcqc_peak_edit}}. One row is one edit (a
#' gesture of the peak editor); rows are applied in order.
#'
#' @param x \code{NULL} (an empty log), or a \code{data.frame} (or a \code{list} of columns, or a list of such lists, one per row)
#' with some or all of the columns below. Missing columns are added as \code{NA}; columns that are not part of the log (e.g.
#' \code{status}, \code{peak} and \code{text}, which \code{\link{lcqc_peak_edit}} adds to the log it returns) are dropped.
#'
#' @details The columns (all times in the time unit of the chromatogram, at full precision, never rounded for display):
#' \describe{
#'  \item{action}{\code{"set"} (move a limit), \code{"join"} (join a group with the next one), \code{"separate"} (separate
#'  baselines, valley to valley), \code{"merge"}, \code{"delete"}, \code{"split"} or \code{"add"}.}
#'  \item{rt_apex}{The retention time of the top (\code{rt_finmax}) of the peak the row acts on; \code{NA} for \code{"add"}.}
#'  \item{limit}{\code{"start"} (of a group), \code{"end"} (of a group) or \code{"drop"} (the boundary shared with the next peak) for
#'  \code{"set"}; \code{"end"} for \code{"join"}; \code{"drop"} for \code{"separate"}; \code{NA} otherwise.}
#'  \item{rt_to}{\code{"set"}: the new time of the limit; \code{"join"}: the meeting point of the two groups; \code{"separate"}: the
#'  drop line; \code{"split"}: the new drop line. \code{NA} for \code{"join"} and \code{"separate"} lets \code{\link{lcqc_peak_edit}}
#'  find it (the lowest point of the smoothed signal between the two peaks; the current drop line) and write it into the log it returns.}
#'  \item{how}{\code{"merge"}: \code{"left"} or \code{"right"}, the side of the surviving neighbour (the target \code{rt_apex} must be
#'  the lower of the two peaks); \code{"add"}: \code{"click"} or \code{"draw"} (a record only).}
#'  \item{rt_lo, rt_hi}{\code{"add"}: the start and end of the new peak.}
#'  \item{rt_new}{\code{"split"}, \code{"add"}: the top of the new peak, as found when the row was made. On replay, a top found
#'  elsewhere refuses the row. \code{NA} lets \code{\link{lcqc_peak_edit}} fill it in.}
#'  \item{rt_from, rt_apex_was, at, by, reason}{Record only (never change the result): the limit's time before the row, the
#'  \code{rt_apex} before a re-application rewrote it, the time of the edit (UTC, ISO 8601), the login and the reason given.}
#' }
#'
#' @return A \code{data.frame} with the 13 columns above, in this order, with atomic types (it serialises to JSON and to the
#' database without conversion). Stops with an error of class \code{"lcqc_peak_edit_error"} when an action, a limit or a side is
#' unknown, or a time the action needs is missing.
#'
#' @seealso \code{\link{lcqc_peak_edit}}
#' @export
#'
#' @examples
#' lcqc_peak_edits()
#' lcqc_peak_edits(data.frame(action = "delete", rt_apex = 6.13))
#' lcqc_peak_edits(list(action = c("set", "merge"), rt_apex = c(4.21, 6.13), limit = c("end", NA),
#'                      rt_to = c(4.4, NA), how = c(NA, "left")))
lcqc_peak_edits <- function(x = NULL) {
  tp <- .PE_LOG_TYPES
  mk <- function(n) as.data.frame(lapply(tp, function(t) vector(t, n)), stringsAsFactors = FALSE)
  if(is.null(x)) return(mk(0))
  #(the reason is English text for the R console; the key holds only the row number, so that the app can translate it)
  bad <- function(why, row = NULL) if(is.null(row)) .pe_stop(.PE_KEYS$invalid, .detail = why) else .pe_stop(.PE_KEYS$invalid_row, row, .detail = why)
  if(is.list(x) && !is.data.frame(x)) {
    if(!length(x)) return(mk(0))
    if(all(vapply(x, is.list, logical(1)))) {
      #(a list of rows: each is checked alone, and a refusal gives its number in the list)
      x <- do.call(rbind, lapply(seq_along(x), function(k) {
        r <- x[[k]]
        tryCatch(lcqc_peak_edits(as.data.frame(r[!vapply(r, is.null, logical(1))], stringsAsFactors = FALSE)),
                 lcqc_peak_edit_error = function(e) bad(if(is.null(e$detail)) conditionMessage(e) else e$detail, k))
      }))
    } else x <- tryCatch(as.data.frame(x, stringsAsFactors = FALSE), error = function(e) bad("its columns have different lengths"))
  }
  if(!is.data.frame(x)) bad("it must be a table (data.frame)")
  n <- nrow(x)
  if(n == 0) return(mk(0))
  if(!"action" %in% names(x)) bad("the column 'action' is missing")
  out <- lapply(names(tp), function(nm) {
    v <- if(nm %in% names(x)) x[[nm]] else rep(NA, n)
    if(is.factor(v)) v <- as.character(v)
    if(tp[[nm]] == "numeric") {
      if(!(is.numeric(v) || all(is.na(v)))) bad(paste0("the column '", nm, "' must hold numbers"))
      as.numeric(v)
    } else as.character(v)
  })
  names(out) <- names(tp)
  out <- as.data.frame(out, stringsAsFactors = FALSE)
  fin <- function(v) !is.na(v) & is.finite(v)
  for(i in seq_len(n)) {
    a <- out$action[i]; lim <- out$limit[i]; how <- out$how[i]
    if(is.na(a) || !a %in% .PE_ACTIONS) bad(paste0("unknown action '", a, "'"), i)
    needs <- switch(a, set = c("rt_apex", "rt_to"), join = "rt_apex", separate = "rt_apex", merge = "rt_apex", delete = "rt_apex",
                    split = c("rt_apex", "rt_to"), add = c("rt_lo", "rt_hi"))
    for(cn in needs) if(!fin(out[[cn]][i])) bad(paste0("'", cn, "' must be a time"), i)
    for(cn in c("rt_apex", "rt_to", "rt_lo", "rt_hi", "rt_new")) if(!is.na(out[[cn]][i]) && !is.finite(out[[cn]][i])) bad(paste0("'", cn, "' must be a time"), i)
    if(a == "set" && !isTRUE(lim %in% c("start", "end", "drop"))) bad("the limit of 'set' must be 'start', 'end' or 'drop'", i)
    if(a == "join") { if(!is.na(lim) && lim != "end") bad("the limit of 'join' must be 'end'", i); out$limit[i] <- "end" }
    if(a == "separate") { if(!is.na(lim) && lim != "drop") bad("the limit of 'separate' must be 'drop'", i); out$limit[i] <- "drop" }
    if(a %in% c("merge", "delete", "split", "add") && !is.na(lim)) bad(paste0("'", a, "' takes no limit"), i)
    if(a == "merge" && !isTRUE(how %in% c("left", "right"))) bad("'how' of 'merge' must be 'left' or 'right'", i)
    if(a == "add" && !is.na(how) && !how %in% c("click", "draw")) bad("'how' of 'add' must be 'click' or 'draw'", i)
    if(!a %in% c("merge", "add") && !is.na(how)) bad(paste0("'", a, "' takes no 'how'"), i)
    if(a == "add") {
      if(!is.na(out$rt_apex[i])) bad("'add' has no 'rt_apex'", i)
      if(!(out$rt_lo[i] < out$rt_hi[i])) bad("'rt_lo' must lie before 'rt_hi'", i)
    }
  }
  rownames(out) <- NULL
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the working state of a replay and the rules of the limits
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the working state of a replay: 'pk' = the peak table (the columns of Peak_Extents, indices only until the end) with the
#identity '.id' of each peak (its base peak number; split and added peaks get numbers after the last base peak) and '.new' (a peak
#without a base peak); 'ev' = what the rows did, by identity (for the 'edit' column, the map and the information). The moves of
#the 'set' rows are kept as runs ('runs': the identities of the peaks a limit belongs to, its index before the run and after it): a run
#is a series of consecutive 'set' rows on the same limit of the same peak ('last_set' = that limit of the row just applied, NULL
#after any other row), so that a run whose net effect is zero (a drag away and back) tags nothing, as compaction drops it (3.1).
.pe_state <- function(pe) {
  pk <- pe
  rownames(pk) <- NULL
  pk[[".id"]] <- seq_len(nrow(pk))
  pk[[".new"]] <- rep(FALSE, nrow(pk))
  list(pk = pk, ev = list(runs = list(), last_set = NULL, joined = integer(0), separated = integer(0), merged_surv = integer(0), split_kept = integer(0),
                          split_new = integer(0), added = integer(0), deleted = integer(0), merged = list(), split = list(),
                          mratio = data.frame(id = integer(0), ht_ratio = numeric(0), valley_ratio = numeric(0)), sn_own = list(),
                          next_id = nrow(pk) + 1L))
}

#INTERNAL: for each pair of neighbouring peaks of 'pk', whether they share a limit (are fused into one group)
.pe_shared <- function(pk) {
  n <- nrow(pk)
  if(n < 2) logical(0) else pk$ind_ends[-n] == pk$ind_starts[-1]
}
.pe_first <- function(pk, i) i == 1 || pk$ind_ends[i - 1] != pk$ind_starts[i]
.pe_last <- function(pk, i) i == nrow(pk) || pk$ind_ends[i] != pk$ind_starts[i + 1]

#INTERNAL: the left and right inflection points of peak 'i' that the rules of the limits use (4.3): an inflection point that lies on
#or beyond the peak's own top, or on or outside its own limits, is ignored (NA) for that peak (the base survey found such points on
#sparsely sampled GC-MS channels); it stays in the result.
.pe_linf <- function(pk, i) { v <- pk$ind_linf[i]; if(is.na(v) || v >= pk$ind_finmax[i] || v <= pk$ind_starts[i]) NA_real_ else v }
.pe_rinf <- function(pk, i) { v <- pk$ind_rinf[i]; if(is.na(v) || v <= pk$ind_finmax[i] || v >= pk$ind_ends[i]) NA_real_ else v }

#INTERNAL: the strict rules of a moved limit (4.3): the highest index the start of peak 'i' may take (before its left inflection point,
#2 points before its top, and keeping at least 5 points, or as many as it has when it has fewer) and the lowest index its end may take
.pe_hi_start <- function(pk, i) {
  minw <- min(.PE_MIN_DIFF, pk$ind_ends[i] - pk$ind_starts[i])
  min(c(.pe_linf(pk, i) - 1, pk$ind_finmax[i] - .PE_MARGIN, pk$ind_ends[i] - minw), na.rm = TRUE)
}
.pe_lo_end <- function(pk, i) {
  minw <- min(.PE_MIN_DIFF, pk$ind_ends[i] - pk$ind_starts[i])
  max(c(.pe_rinf(pk, i) + 1, pk$ind_finmax[i] + .PE_MARGIN, pk$ind_starts[i] + minw), na.rm = TRUE)
}

#INTERNAL: the allowed index range of a limit of peak 'i' (4.3): "start" (the group's start; from the previous group's end + 1),
#"end" (the group's end; up to the next group's start - 1), "drop" (the boundary with the next peak) and "join" (the meeting point
#with the next group). The range is then widened to include the limit's current position ('lo = min(lo, cur)', 'hi = max(hi, cur)'),
#so that a peak of the detection that already breaks the rules can still be moved, toward the allowed side. Returns c(lo, hi).
.pe_bounds_idx <- function(pk, n, i, kind) {
  np <- nrow(pk)
  switch(kind,
         start = { lo <- if(i == 1) 1 else pk$ind_ends[i - 1] + 1; hi <- .pe_hi_start(pk, i); cur <- pk$ind_starts[i] },
         end = { lo <- .pe_lo_end(pk, i); hi <- if(i == np) n else pk$ind_starts[i + 1] - 1; cur <- pk$ind_ends[i] },
         drop = { lo <- .pe_lo_end(pk, i); hi <- .pe_hi_start(pk, i + 1); cur <- pk$ind_ends[i] },
         join = { lo <- .pe_lo_end(pk, i); hi <- .pe_hi_start(pk, i + 1); cur <- c(pk$ind_ends[i], pk$ind_starts[i + 1]) })
  c(lo = min(c(lo, cur)), hi = max(c(hi, cur)))
}

#INTERNAL: the meeting point of a join: the lowest point of the smoothed signal within the join range 'b' (index c(lo, hi))
.pe_meet <- function(ctx, b) b[1] + which.min(ctx$ssig[b[1]:b[2]]) - 1

#INTERNAL: the row of the peak a log row addresses by 'rt' (4.2, 3.2). "exact": the peak whose top lies within half the median sampling
#interval of 'rt'. "extent" (re-application to a new detection): the peak whose start and end enclose 'rt'; of two (a shared boundary)
#the one with the nearer top. NA when there is none.
.peak_edit_match <- function(pk, ctx, rt, match = "exact") {
  ta <- ctx$t[pk$ind_finmax]
  if(match == "exact") {
    d <- abs(ta - rt)
    i <- which(d <= ctx$dt/2*(1 + 1e-9))
  } else {
    i <- which(ctx$t[pk$ind_starts] <= rt & ctx$t[pk$ind_ends] >= rt)
    d <- abs(ta - rt)
  }
  if(!length(i)) return(NA_integer_)
  i[which.min(d[i])]
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: markers, new peaks and the noise test (split and add; 4.10, 4.11)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the detection's peak markers (peakmark on the corrected and on the smoothed signal, merged by markmerge, as chrom_detect()
#and peakfind() find them) on the rows lo..hi of the stored chromatogram, with as many points on either side as the peak is wide (at
#least 20; more when mpts or crosspts need them), so that the markers inside the peak are those of the whole trace: on the base
#survey of 4.6 (983 peaks), the second derivative minima and maxima and the signal maxima inside every peak are those of the whole
#trace; of the second derivative crossings, a few near the window's edge can differ in being compliant or not (a crossing is
#compliant when it is the nearest one to a second derivative minimum, and a minimum outside the window is not seen; 4 of 983 peaks
#with this window, 23 with 20 points). The amplitude test is off ('sig_thres = -Inf'): the
#analyst has decided that a peak is there, and the noise test (.pe_noise_test) takes its place. The thresholds are those of the
#detection (results$Derivative_Limits), mpts, crosspts and smooth its settings, 'max_w' its Marker_w (NA: markmerge's default).
#Returns the list of markmerge with indices into the whole chromatogram. The window starts at an odd row (an even offset):
#markmerge places a merged marker at round(mean()) of two indices, and R rounds a half to the even number, so an odd offset moved
#some markers by one point.
.pe_markers <- function(ctx, lo, hi) {
  pad <- max(.PE_PAD, hi - lo, 2*max(c(ctx$mpts, ctx$crosspts)) + 2)
  w1 <- max(1, lo - pad)
  if((w1 - 1) %% 2 == 1) w1 <- w1 - 1
  w <- w1:min(ctx$n, hi + pad)
  m1 <- peakmark(sig = ctx$csig[w], fder = ctx$fd[w], sder = ctx$sd[w], FD_thres = ctx$FD, SD_thres = ctx$SD, sig_thres = -Inf,
                 mpts = ctx$mpts[1], crosspts = ctx$crosspts[1])
  m2 <- if(all(ctx$smooth %in% "none")) NA else
    peakmark(sig = ctx$ssig[w], fder = ctx$fds[w], sder = ctx$sds[w], FD_thres = ctx$FD, SD_thres = ctx$SD, sig_thres = -Inf,
             mpts = ctx$mpts[2], crosspts = ctx$crosspts[2])
  mk <- NULL
  invisible(utils::capture.output(mk <- markmerge(m1, m2, max_w = ctx$marker_w, minsim = 3)))
  lapply(mk, function(v) as.numeric(v) + (w[1] - 1))
}

#INTERNAL: the markers of one peak (a split part or an added peak) with limits 'p' and 'q', from the markers 'mk' of .pe_markers, as
#peakfind() derives them (4.10 step 4): the second derivative minimum ('ind_dermax': the compliant one in p+2..q-2 with the lowest
#smoothed second derivative, else a non-compliant one below zero), the inflection points (det_infs for this one marker with the
#part's limits as outer limits, then inf_refine: the 0.606-height rule above the part's own baseline; an inflection point that does
#not lie between a limit and the top is left out), the signal maximum ('ind_sigmax', .own_max of the maxima in p+2..q-2), the top
#('ind_finmax': the signal maximum, else the second derivative minimum), the upslope points (find_ups) and the type before grouping
#("F" with a top of its own, "S" when its nearest markers on both sides are inflection points, else "R"). 'keep' (the part of a split
#peak that holds its top): list(apex, dermax, sigmax) of the peak; its top stays 'apex', and its own second derivative minimum and
#signal maximum are kept when they lie in p+2..q-2 (else they are searched; without any second derivative minimum the top is used).
#With 'nc = FALSE' (the new part of a split peak), it accepts only a compliant second derivative minimum, a marker of the detection itself:
#inside a peak the second derivative is below zero everywhere between the inflection points, so a non-compliant minimum there is a
#wiggle of noise, and a flank cut off a single peak would otherwise pass as a peak of its own. An added peak (outside every peak)
#may use a non-compliant one: it was often missed because its curvature lies below the thresholds, and the noise test decides.
#Returns NULL when a new peak has no second derivative minimum (no curvature of its own).
.pe_new_peak <- function(ctx, p, q, mk, keep = NULL, nc = TRUE) {
  lo <- p + .PE_MARGIN; hi <- q - .PE_MARGIN
  inr <- function(v) { v <- v[!is.na(v)]; v[v >= lo & v <= hi] }
  d <- NA_real_
  if(!is.null(keep) && isTRUE(keep$dermax >= lo && keep$dermax <= hi)) d <- keep$dermax
  if(is.na(d)) {
    c1 <- inr(mk$SD_minima); c1 <- c1[is.finite(ctx$sds[c1])]
    if(length(c1)) d <- c1[which.min(ctx$sds[c1])]
  }
  if(is.na(d) && nc) {
    c2 <- inr(mk$SD_minima_nc); c2 <- c2[is.finite(ctx$sds[c2]) & ctx$sds[c2] < 0]
    if(length(c2)) d <- c2[which.min(ctx$sds[c2])]
  }
  if(is.na(d)) {
    if(is.null(keep)) return(NULL)
    d <- keep$apex
  }
  dn <- as.numeric(mk$SD_downcr); dnc <- as.numeric(mk$SD_downcr_nc); up <- as.numeric(mk$SD_upcr); upc <- as.numeric(mk$SD_upcr_nc)
  l0 <- as.numeric(raw_infs(d, p, dn, dnc, "left"))
  r0 <- as.numeric(raw_infs(d, q, up, upc, "right"))
  sm <- inr(mk$sig_maxima)
  own <- if(length(sm)) .own_max(d, sm, l0, r0, ctx$ssig) else NA_real_
  sigmax <- if(!is.null(keep)) { if(isTRUE(keep$sigmax >= lo && keep$sigmax <= hi)) keep$sigmax else own } else own
  apex <- if(!is.null(keep)) keep$apex else if(!is.na(sigmax)) sigmax else d
  rf <- inf_refine(ctx$ssig, d, apex, c(dn, dnc), c(up, upc), l0, r0, p, q)
  il <- as.numeric(rf$left); ir <- as.numeric(rf$right)
  if(!is.na(il) && !(il > p && il < apex)) il <- NA_real_
  if(!is.na(ir) && !(ir > apex && ir < q)) ir <- NA_real_
  ups <- find_ups(p, q, il, ir, d, c(as.numeric(mk$SD_maxima), as.numeric(mk$SD_maxima_nc)), ctx$sds)
  ptype <- if(!is.na(sigmax)) "F" else if(!is.na(l0) && !is.na(r0)) "S" else "R"
  list(dermax = d, sigmax = as.numeric(sigmax), finmax = apex, linf = il, rinf = ir, lups = as.numeric(ups$left), rups = as.numeric(ups$right),
       inf_wd = abs(ir - il), ptype = ptype, l0 = l0, r0 = r0)
}

#INTERNAL: the baseline noise at the scale of a peak (4.11, the rule of simdisR's .pe_noise): the smoothed signal 'ssig' is cut into
#blocks of 'B' points, the spread of each block about its own least-squares line is measured (stats::mad of the residuals, i.e.
#1.4826 times their median absolute deviation), and the 10th percentile over the blocks of at least 20 points is taken (with fewer
#than 4 blocks: the mad of the point-to-point differences / sqrt(2)). The slow wander of a baseline counts here, which the
#point-to-point noise h misses. The last value is cached (by identical() of the signal and B), so that the editor pays for it once.
.pe_cache <- new.env(parent = emptyenv())
.pe_noise_block <- function(ssig, B) {
  if(identical(.pe_cache$sig, ssig) && identical(.pe_cache$B, B)) return(.pe_cache$hb)
  ok <- which(is.finite(ssig))
  hb <- 0
  if(length(ok) >= 20) {
    blk <- split(ok, (ok - 1) %/% B)
    m <- vapply(blk, function(k) {
      if(length(k) < 20) return(NA_real_)
      x <- k - mean(k); y <- ssig[k] - mean(ssig[k])
      r <- y - sum(x*y)/sum(x*x)*x
      stats::mad(r)
    }, numeric(1))
    m <- m[is.finite(m) & m > 0]
    hb <- if(length(m) < 4) stats::mad(diff(ssig[ok]))/sqrt(2) else stats::quantile(m, 0.1, names = FALSE, type = 7)
  }
  assign("sig", ssig, envir = .pe_cache); assign("B", B, envir = .pe_cache); assign("hb", hb, envir = .pe_cache)
  hb
}

#INTERNAL: the start and end of the group a peak with limits 'p' and 'q' belongs to (or will belong to) on the peaks 'pk': 'gi' are
#the rows of 'pk' it is fused with (none: a group of its own; for a split part, the peak being split; for an added peak, the
#neighbours whose outer limit it shares), and the group runs over their whole groups
.pe_grp_ext <- function(pk, p, q, gi = integer(0)) {
  np <- nrow(pk); gs <- p; ge <- q
  for(i in gi) {
    g0 <- i; while(g0 > 1 && pk$ind_ends[g0 - 1] == pk$ind_starts[g0]) g0 <- g0 - 1
    g1 <- i; while(g1 < np && pk$ind_ends[g1] == pk$ind_starts[g1 + 1]) g1 <- g1 + 1
    gs <- min(gs, pk$ind_starts[g0]); ge <- max(ge, pk$ind_ends[g1])
  }
  c(gs, ge)
}

#INTERNAL: the noise test of an added peak and of the new part of a split peak (4.11), with limits 'p', 'q', top 'a', inflection
#points 'il', 'ir', in the group from 'gs' to 'ge' (.pe_grp_ext: the group it is part of right after the row). Its height is measured
#as the detection measures it (.pk_meas, final): the unsmoothed signal at the top above the baseline of its group (.grp_base on the
#smoothed signal), so that the S/N ratio of the test, of the notice and of map$sn_own is the S/N ratio the peak table then shows
#(the noise h of .pk_sn_h: the detection's, or the blank over sn_win widths at half height of this peak). 1. S/N: 2H/h >= 3; skipped
#when h is not known. 2. Baseline wander: the smoothed signal at the top above the group baseline is at least 3 times the block noise
#(.pe_noise_block; on the smoothed signal, as the block noise is). A top that does not rise above the group baseline (no peak of its
#own) is refused by 'no_own()' (the caller's message) before these tests. Refuses with the keys of 4.2; returns the S/N (NA when h is
#not known).
#(Measured above the straight line between the part's own limits, as first built, the new part of a split peak on a tail or a steep
#flank lay under that line or just above it, so about a third of the fused peaks of the detection itself, merged and split again at
#their drop line, were refused as noise, some with an S/N above 40. The new part of a split peak needs a compliant second
#derivative minimum of the detection (.pe_new_peak), which keeps noise wiggles on a flank out; an added peak lies outside every
#peak, where its group baseline is about the line between its limits.)
.pe_noise_test <- function(ctx, gs, ge, p, q, a, il, ir, no_own) {
  ht <- .pk_meas(ctx$ssig, ctx$csig, ctx$t, 1, gs, ge, NA, NA, a, final = TRUE)[["ht"]]
  hs <- ctx$ssig[a] - .grp_base(ctx$ssig, gs, ge)(a)
  if(!isTRUE(ht > 0) || !isTRUE(hs > 0)) no_own()
  h <- .pk_sn_h(ctx$t, a, il, ir, p, q, ctx$h, blank = ctx$blank, sn_win = ctx$sn_win)
  sn <- if(isTRUE(is.finite(h) && h > 0)) 2*ht/h else NA_real_
  if(!is.na(sn) && !(sn >= .PE_MIN_SN)) .pe_stop(.PE_KEYS$sn, .pe_t(ctx$t[a], ctx), round(sn, 2), .PE_MIN_SN)
  hb <- .pe_noise_block(ctx$ssig, ctx$block_pts)
  if(!isTRUE(hs >= .PE_WANDER_K*hb)) .pe_stop(.PE_KEYS$wander, .pe_t(ctx$t[a], ctx))
  sn
}

#INTERNAL: the limits of a peak added by a click (4.11), with its top at index 'a' of the smoothed signal 's', found independently of
#the zoom of the editor's figure: on each side, the walk from the top outward stops where the signal rises above the top or enters a
#peak ('inpk': the points inside a peak's limits); the limit is the first point of the walk that lies no higher than the lowest
#point m of the walk + max(.PE_FOOT_K times the block noise 'hb', .PE_FOOT_F times the top's height above m), at most half way
#between m and the top, and beyond which the signal does not fall further (the foot of the peak, where the signal is back at its
#baseline; on a Gaussian peak at least 2.45 sigma from the top, then down to the next valley of the noise). The block noise alone
#(the 10th percentile over the blocks) set the level so close to m that the limits went to the deepest dips of the noise, at up to 6
#sigma. The walk covers
#the 'look' points: 'B' (the block size of the block noise, about five widths at half height of the detected peaks), or three times
#this peak's own width at half height above the lowest points within 'B' points when that is more. Returns c(left, right, held),
#with 'held' = 1 when a limit is the last point of a walk that a neighbouring peak ended (the point next to that peak).
#(The rule of simdisR, the lowest point within four click tolerances, took limits from the visible span of the figure: the same click
#gave peaks of other widths and areas, from -30 % to +28 %, at other zooms.)
.pe_click_limits <- function(s, a, B, hb, inpk) {
  n <- length(s)
  walk <- function(dir, look) {
    k <- if(dir < 0) a - seq_len(min(look, a - 1L)) else a + seq_len(min(look, n - a))
    stop_at <- which(!is.finite(s[k]) | s[k] > s[a] | inpk[k])
    list(k = if(length(stop_at)) k[seq_len(min(stop_at) - 1L)] else k, by_pk = length(stop_at) > 0 && isTRUE(inpk[k[min(stop_at)]]))
  }
  half_w <- function(k) { if(!length(k)) return(0L); m <- min(s[c(a, k)]); j <- which(s[k] <= (s[a] + m)/2); if(length(j)) j[1] else length(k) }
  foot <- function(w) {
    k <- w$k
    if(!length(k)) return(c(a, 0))
    v <- s[k]; m <- min(s[c(a, k)])
    thr <- m + min(max(.PE_FOOT_K*hb, .PE_FOOT_F*(s[a] - m)), (s[a] - m)/2)
    ok <- which(v <= thr & c(v[-1], Inf) >= v)
    j <- if(length(ok)) ok[1] else which.min(v)
    c(k[j], as.numeric(w$by_pk && j == length(k)))
  }
  B <- max(5L, as.integer(B))
  look <- max(B, 3L*(half_w(walk(-1, B)$k) + half_w(walk(1, B)$k)))
  l <- foot(walk(-1, look)); r <- foot(walk(1, look))
  c(l[1], r[1], as.numeric(l[2] > 0 || r[2] > 0))
}

#INTERNAL: the test of a peak to add with limits 'p' and 'q' (indices) on the peaks 'pk' (4.11), shared by lcqc_peak_edit_candidate()
#and the replay: the range touches no peak's interior (an end may coincide only with a group's outer limit: the two then share it and
#fuse); at least 5 points; a top (the highest point of the smoothed signal in p+2..q-2) that is not at either end of that range and
#not inside a peak; the markers of the new peak (.pe_new_peak; none: no peak shape); its top at least 2 points from its limits; the
#noise test (in the group it joins); and, when 'rt_new' is given, the identity of its top (on replay with match = "exact"). With
#match = "extent", a range holding the top of a peak of the new detection is refused ("now detected"). Returns list(p, q, nw = the
#markers, sn, lsh, rsh: the neighbours whose outer limit it shares) or stops with a refusal.
.pe_add_eval <- function(ctx, pk, p, q, rt_new = NA_real_, match = "exact") {
  if(p > q) { z <- p; p <- q; q <- z }
  tt <- ctx$t; np <- nrow(pk); tm <- function(x) .pe_t(x, ctx)
  lsh <- which(pk$ind_ends == p); lsh <- lsh[vapply(lsh, function(i) .pe_last(pk, i), logical(1))]
  rsh <- which(pk$ind_starts == q); rsh <- rsh[vapply(rsh, function(i) .pe_first(pk, i), logical(1))]
  if(match == "extent") {
    ap <- which(pk$ind_finmax >= p & pk$ind_finmax <= q)
    if(length(ap)) .pe_stop(.PE_KEYS$detected, tm(tt[p]), tm(tt[q]), ap[1])
  }
  over <- which(pk$ind_starts < q & pk$ind_ends > p)
  if(length(over)) .pe_stop(.PE_KEYS$crosses, over[1])
  if(q - p < .PE_MIN_DIFF) .pe_stop(.PE_KEYS$short)
  rng <- (p + .PE_MARGIN):(q - .PE_MARGIN)
  a <- rng[which.max(ctx$ssig[rng])]
  if(!length(a) || (length(rng) > 1 && (a == rng[1] || a == rng[length(rng)]))) .pe_stop(.PE_KEYS$draw_top, tm(tt[p]), tm(tt[q]))
  inside <- which(pk$ind_starts < a & pk$ind_ends > a)
  if(length(inside)) .pe_stop(.PE_KEYS$in_peak, inside[1])
  mk <- .pe_markers(ctx, p, q)
  nw <- .pe_new_peak(ctx, p, q, mk)
  if(is.null(nw)) .pe_stop(.PE_KEYS$shape, tm(tt[p]), tm(tt[q]))
  if(nw$finmax < p + .PE_MARGIN || nw$finmax > q - .PE_MARGIN) .pe_stop(.PE_KEYS$draw_top, tm(tt[p]), tm(tt[q]))
  g <- .pe_grp_ext(pk, p, q, c(lsh[1], rsh[1])[!is.na(c(lsh[1], rsh[1]))])
  sn <- .pe_noise_test(ctx, g[1], g[2], p, q, nw$finmax, nw$linf, nw$rinf, function() .pe_stop(.PE_KEYS$shape, tm(tt[p]), tm(tt[q])))
  if(match == "exact" && !is.na(rt_new) && abs(tt[nw$finmax] - rt_new) > ctx$dt/2*(1 + 1e-9)) .pe_stop(.PE_KEYS$moved_new, tm(rt_new), tm(tt[nw$finmax]))
  list(p = p, q = q, nw = nw, sn = sn, lsh = lsh, rsh = rsh)
}

#INTERNAL: one row of the peak table for a new peak or a split part, copied from row 'i' of 'pk' (so that every column keeps its type)
#with the limits 'p', 'q' and the markers 'nw' of .pe_new_peak
.pe_row_from <- function(pk, i, p, q, nw) {
  r <- pk[i, , drop = FALSE]
  r$ind_starts <- p; r$ind_ends <- q
  r$ind_dermax <- nw$dermax; r$ind_sigmax <- nw$sigmax; r$ind_finmax <- nw$finmax
  r$ind_linf <- nw$linf; r$ind_rinf <- nw$rinf; r$ind_lups <- nw$lups; r$ind_rups <- nw$rups
  r$inf_wd <- nw$inf_wd; r$ptype <- nw$ptype
  r
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: applying one row of the log (4.2-4.4, 4.10, 4.11)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the index ranges of a drop line that splits a peak with limits 's', 'e' and top 'a' (4.10 step 1): c(lo, hi) for the new
#part on the left ("left": the drop line before the top) and on the right ("right"). Each part keeps at least 5 points (the new part
#and the part that holds the top: d - s >= 4 and e - d >= 4), and the drop line keeps 2 points from the top. A side without room has
#lo > hi. (With only the new part's 5 points, a peak whose start lay 1 point before its top could be split 2 points after it, which
#left the part with the top 4 points and stopped with an internal error instead of a refusal.)
.pe_split_idx <- function(s, e, a) {
  rbind(left = c(s + .PE_MIN_DIFF, min(a - .PE_MARGIN, e - .PE_MIN_DIFF)), right = c(max(a + .PE_MARGIN, s + .PE_MIN_DIFF), e - .PE_MIN_DIFF))
}

#INTERNAL: applies the log row 'row' (one row of lcqc_peak_edits) to the state 'st' (.pe_state); refuses with .pe_stop. With
#match = "extent", rt_apex is rewritten to the matched peak's top (the old value kept in rt_apex_was), and values that are found here
#(rt_to of join and separate, rt_new of split and add) are written into the row. Returns list(st, row, text = the line of 4.7, id = the
#identity of the peak the row acted on: the target, the survivor of a merge, the part of a split peak that holds its top, the added
#peak; NA for a deletion). The times of the line and of the refusals are written with the decimals of the sampling interval (.pe_tdig).
.pe_apply <- function(st, ctx, row, match = "exact") {
  pk <- st$pk; ev <- st$ev; tt <- ctx$t; np <- nrow(pk)
  fmt <- function(x) .pe_tnum(x, ctx$tdig); tm <- function(x) .pe_t(x, ctx)
  prev_set <- ev$last_set; ev$last_set <- NULL
  a <- row$action
  if(a == "add") {
    p <- .pe_idx(ctx, row$rt_lo); q <- .pe_idx(ctx, row$rt_hi)
    r <- .pe_add_eval(ctx, pk, p, q, row$rt_new, match)
    nw <- r$nw; p <- r$p; q <- r$q
    nr <- pk[1, , drop = FALSE]
    for(cn in setdiff(names(nr), c(".id", ".new"))) nr[1, cn] <- NA
    nr <- .pe_row_from(nr, 1, p, q, nw)
    nr$lb_type <- nr$rb_type <- "B"; nr$ptype <- "B"
    if(length(r$lsh)) {
      j <- r$lsh[1]; ty <- if(!is.na(nw$sigmax) && !is.na(pk$ind_sigmax[j])) "F" else "S"
      nr$lb_type <- ty; pk$rb_type[j] <- ty; nr$ptype <- nw$ptype
    }
    if(length(r$rsh)) {
      j <- r$rsh[1]; ty <- if(!is.na(nw$sigmax) && !is.na(pk$ind_sigmax[j])) "F" else "S"
      nr$rb_type <- ty; pk$lb_type[j] <- ty; nr$ptype <- nw$ptype
    }
    id <- ev$next_id; ev$next_id <- id + 1L
    nr$.id <- id; nr$.new <- TRUE
    pos <- sum(pk$ind_ends <= p)
    pk <- rbind(pk[seq_len(pos), , drop = FALSE], nr, pk[seq_len(np - pos) + pos, , drop = FALSE])
    ev$added <- c(ev$added, id); ev$sn_own[[as.character(id)]] <- r$sn
    row$rt_lo <- tt[p]; row$rt_hi <- tt[q]; row$rt_new <- tt[nw$finmax]
    text <- sprintf("Peak added by hand at %s min (from %s to %s min, type %s, S/N %s).", fmt(tt[nw$finmax]), fmt(tt[p]), fmt(tt[q]),
                    nr$ptype, if(is.na(r$sn)) "NA" else .info_num(r$sn))
    st$pk <- pk; st$ev <- ev
    return(list(st = st, row = row, text = text, id = id, peak = match(id, pk$.id)))
  }
  i <- .peak_edit_match(pk, ctx, row$rt_apex, match)
  if(is.na(i)) .pe_stop(.PE_KEYS$no_top, tm(row$rt_apex))
  if(match == "extent" && tt[pk$ind_finmax[i]] != row$rt_apex) { row$rt_apex_was <- row$rt_apex; row$rt_apex <- tt[pk$ind_finmax[i]] }
  ta <- tt[pk$ind_finmax[i]]; id <- pk$.id[i]
  no_lim <- function(lim) .pe_stop(.PE_KEYS[[paste0("no_", lim)]], tm(ta))
  if(a == "set") {
    lim <- row$limit
    ok <- switch(lim, start = .pe_first(pk, i), end = .pe_last(pk, i), drop = !.pe_last(pk, i))
    if(!ok) no_lim(lim)
    k <- .pe_idx(ctx, row$rt_to)
    b <- .pe_bounds_idx(pk, ctx$n, i, lim)
    if(k < b[1] || k > b[2]) .pe_stop(.PE_KEYS[[paste0("b_", lim)]], tm(ta), tm(tt[b[1]]), tm(tt[b[2]]))
    if(lim == "start") {
      old <- pk$ind_starts[i]; pk$ind_starts[i] <- k
      text <- sprintf("Peak at %s min: start moved from %s to %s min.", fmt(ta), fmt(tt[old]), fmt(tt[k]))
      ids <- id
    } else if(lim == "end") {
      old <- pk$ind_ends[i]; pk$ind_ends[i] <- k
      text <- sprintf("Peak at %s min: end moved from %s to %s min.", fmt(ta), fmt(tt[old]), fmt(tt[k]))
      ids <- id
    } else {
      old <- pk$ind_ends[i]; pk$ind_ends[i] <- pk$ind_starts[i + 1] <- k
      text <- sprintf("Boundary between the peaks at %s and %s min moved from %s to %s min.", fmt(ta), fmt(tt[pk$ind_finmax[i + 1]]),
                      fmt(tt[old]), fmt(tt[k]))
      ids <- c(id, pk$.id[i + 1])
    }
    #(a run of moves of this limit: continued by consecutive rows on it, its start kept; the "moved" tag needs a run that ends
    #elsewhere than it began)
    key <- paste(id, lim)
    if(!identical(prev_set, key)) ev$runs[[length(ev$runs) + 1]] <- list(ids = ids, from = old, to = k) else ev$runs[[length(ev$runs)]]$to <- k
    ev$last_set <- key
  } else if(a == "join") {
    if(!.pe_last(pk, i)) no_lim("end")
    if(i == np) .pe_stop(.PE_KEYS$no_next)
    b <- .pe_bounds_idx(pk, ctx$n, i, "join")
    k <- if(is.na(row$rt_to)) .pe_meet(ctx, b) else .pe_idx(ctx, row$rt_to)
    if(k < b[1] || k > b[2]) .pe_stop(.PE_KEYS$join_at, tm(if(is.na(row$rt_to)) tt[k] else row$rt_to), tm(tt[b[1]]), tm(tt[b[2]]))
    pk$ind_ends[i] <- pk$ind_starts[i + 1] <- k
    pk$rb_type[i] <- pk$lb_type[i + 1] <- "F"
    row$rt_to <- tt[k]
    g0 <- i; while(g0 > 1 && pk$ind_ends[g0 - 1] == pk$ind_starts[g0]) g0 <- g0 - 1
    text <- sprintf("Groups joined: the peaks at %s and %s min now share a baseline from %s min.", fmt(ta), fmt(tt[pk$ind_finmax[i + 1]]),
                    fmt(tt[pk$ind_starts[g0]]))
    ev$joined <- c(ev$joined, id, pk$.id[i + 1])
  } else if(a == "separate") {
    if(.pe_last(pk, i)) no_lim("drop")
    v <- pk$ind_ends[i]
    if(!is.na(row$rt_to) && .pe_idx(ctx, row$rt_to) != v && match == "exact") .pe_stop(.PE_KEYS$sep_at, tm(ta), tm(row$rt_to))
    if(v + 1 > .pe_hi_start(pk, i + 1)) .pe_stop(.PE_KEYS$sep_room, tm(ta), tm(tt[pk$ind_finmax[i + 1]]))
    pk$ind_starts[i + 1] <- v + 1
    pk$rb_type[i] <- pk$lb_type[i + 1] <- "B"
    row$rt_to <- tt[v]
    text <- sprintf("Peaks at %s and %s min given separate baselines at %s min.", fmt(ta), fmt(tt[pk$ind_finmax[i + 1]]), fmt(tt[v]))
    ev$separated <- c(ev$separated, id, pk$.id[i + 1])
  } else if(a == "merge") {
    how <- row$how
    j <- if(how == "left") i - 1 else i + 1
    #(no neighbour on that side at all, or one in another group: the groups must be joined first)
    if(j < 1 || j > np) .pe_stop(.PE_KEYS[[paste0("no_nb_", how)]], tm(ta))
    shared <- if(how == "left") pk$ind_ends[i - 1] == pk$ind_starts[i] else pk$ind_ends[i] == pk$ind_starts[i + 1]
    if(!shared) .pe_stop(.PE_KEYS[[paste0("nb_sep_", how)]], tm(ta))
    hi_i <- ctx$ssig[pk$ind_finmax[i]]; hi_j <- ctx$ssig[pk$ind_finmax[j]]
    if(!isTRUE(hi_i < hi_j || (hi_i == hi_j && i > j))) .pe_stop(.PE_KEYS$not_lower, tm(ta))
    #(the absorbed peak's height and the valley's height above the group baseline, over the survivor's height: a possible split peak)
    g <- .pe_grp_ext(pk, pk$ind_starts[i], pk$ind_ends[i], i)
    bf <- .grp_base(ctx$ssig, g[1], g[2])
    v <- if(how == "left") pk$ind_starts[i] else pk$ind_ends[i]
    hs <- ctx$ssig[pk$ind_finmax[j]] - bf(pk$ind_finmax[j])
    hr <- if(isTRUE(hs > 0)) (ctx$ssig[pk$ind_finmax[i]] - bf(pk$ind_finmax[i]))/hs else NA_real_
    vr <- if(isTRUE(hs > 0)) (ctx$ssig[v] - bf(v))/hs else NA_real_
    if(how == "left") { pk$ind_ends[j] <- pk$ind_ends[i]; pk$rb_type[j] <- pk$rb_type[i] } else
                      { pk$ind_starts[j] <- pk$ind_starts[i]; pk$lb_type[j] <- pk$lb_type[i] }
    sid <- pk$.id[j]
    text <- sprintf("Peak at %s min merged into the peak at %s min.", fmt(ta), fmt(tt[pk$ind_finmax[j]]))
    pk <- pk[-i, , drop = FALSE]
    ev$merged[[as.character(id)]] <- sid; ev$merged_surv <- c(ev$merged_surv, sid)
    ev$mratio <- rbind(ev$mratio, data.frame(id = id, ht_ratio = hr, valley_ratio = vr))
    id <- sid
  } else if(a == "delete") {
    if(np == 1) .pe_stop(.PE_KEYS$last)
    pk <- pk[-i, , drop = FALSE]
    ev$deleted <- c(ev$deleted, id)
    text <- sprintf("Peak at %s min deleted; its range is now baseline.", fmt(ta))
    id <- NA_integer_
  } else if(a == "split") {
    s <- pk$ind_starts[i]; e <- pk$ind_ends[i]; ap <- pk$ind_finmax[i]
    d <- .pe_idx(ctx, row$rt_to)
    #(re-application: a detection that already has a limit within 2 points of the drop line splits there already; tested before
    #the bounds, which a drop line that close to a limit never meets)
    if(match == "extent") {
      lims <- c(pk$ind_starts[-i], pk$ind_ends[-i])
      if(any(abs(lims - d) <= 2)) .pe_stop(.PE_KEYS$split_done, tm(ta), tm(row$rt_to))
    }
    sb <- .pe_split_idx(s, e, ap)
    left <- d >= sb["left", 1] && d <= sb["left", 2]
    right <- d >= sb["right", 1] && d <= sb["right", 2]
    if(!left && !right) .pe_stop(.PE_KEYS$split_b, tm(ta), tm(row$rt_to))
    mk <- .pe_markers(ctx, s, e)
    if(left) { pn <- c(s, d); pkp <- c(d, e) } else { pkp <- c(s, d); pn <- c(d, e) }
    own <- function() .pe_stop(.PE_KEYS$split_own, tm(ta), tm(tt[pn[1]]), tm(tt[pn[2]]))
    nw <- .pe_new_peak(ctx, pn[1], pn[2], mk, nc = FALSE)
    if(is.null(nw) || nw$finmax < pn[1] + .PE_MARGIN || nw$finmax > pn[2] - .PE_MARGIN) own()
    kp <- .pe_new_peak(ctx, pkp[1], pkp[2], mk, keep = list(apex = ap, dermax = pk$ind_dermax[i], sigmax = pk$ind_sigmax[i]))
    #(the noise test in the group of the peak, which the split does not change)
    g <- .pe_grp_ext(pk, s, e, i)
    sn <- .pe_noise_test(ctx, g[1], g[2], pn[1], pn[2], nw$finmax, nw$linf, nw$rinf, own)
    if(!is.na(row$rt_new) && abs(tt[nw$finmax] - row$rt_new) > ctx$dt/2*(1 + 1e-9) && match == "exact") .pe_stop(.PE_KEYS$moved_new, tm(row$rt_new), tm(tt[nw$finmax]))
    dty <- if(!is.na(kp$sigmax) && !is.na(nw$sigmax)) "F" else "S"
    kr <- .pe_row_from(pk, i, pkp[1], pkp[2], kp)
    nr <- .pe_row_from(pk, i, pn[1], pn[2], nw)
    if("Compound" %in% names(nr)) nr$Compound <- NA
    nid <- ev$next_id; ev$next_id <- nid + 1L
    nr$.id <- nid; nr$.new <- TRUE
    if(left) { nr$rb_type <- dty; kr$lb_type <- dty; ins <- rbind(nr, kr) } else { kr$rb_type <- dty; nr$lb_type <- dty; ins <- rbind(kr, nr) }
    pk <- rbind(pk[seq_len(i - 1), , drop = FALSE], ins, pk[seq_len(np - i) + i, , drop = FALSE])
    ev$split[[as.character(id)]] <- nid; ev$split_kept <- c(ev$split_kept, id); ev$split_new <- c(ev$split_new, nid)
    ev$sn_own[[as.character(nid)]] <- sn
    row$rt_to <- tt[d]; row$rt_new <- tt[nw$finmax]
    text <- sprintf("Peak at %s min split at %s min; the new peak has its top at %s min (type %s).", fmt(ta), fmt(tt[d]),
                    fmt(tt[nw$finmax]), nw$ptype)
  }
  rownames(pk) <- NULL
  st$pk <- pk; st$ev <- ev
  list(st = st, row = row, text = text, id = id, peak = match(id, pk$.id))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the edited result (4.5) and its invariants (4.6)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the area of each peak (limits 's', 'e', groups 'grp') above the baseline of its group (.grp_base on the smoothed signal, as
#.pk_meas), measured on the corrected signal, clipped at 0, trapezoidal rule over the peak's extent (4.5 step 7)
.pe_area <- function(ctx, s, e, grp) {
  out <- numeric(length(s))
  for(g in unique(grp)) {
    k <- which(grp == g)
    gs <- min(s[k]); ge <- max(e[k])
    if(!is.finite(gs) || !is.finite(ge) || ge <= gs) next
    idx <- gs:ge
    y <- ctx$csig[idx] - .grp_base(ctx$ssig, gs, ge)(idx)
    y[!is.finite(y)] <- 0; y <- pmax(y, 0)
    for(j in k) {
      ii <- (s[j]:e[j]) - gs + 1
      x <- ctx$t[s[j]:e[j]]; yy <- y[ii]
      out[j] <- if(length(ii) > 1) sum(diff(x)*(yy[-1] + yy[-length(yy)])/2) else 0
    }
  }
  out
}

#INTERNAL: the areas of the base peaks (.pe_area), cached for the last base (by identical() of the limits, groups and signals): the
#editor replays the log on the same base at every gesture
.pe_base_area <- function(ctx, bpk) {
  key <- list(bpk$ind_starts, bpk$ind_ends, bpk$group, ctx$ssig, ctx$csig, ctx$t)
  if(identical(.pe_cache$area_key, key)) return(.pe_cache$area)
  a <- .pe_area(ctx, bpk$ind_starts, bpk$ind_ends, bpk$group)
  assign("area_key", key, envir = .pe_cache); assign("area", a, envir = .pe_cache)
  a
}

#INTERNAL: Chromatogram (with Peak_ID and Peak_IDsec), Peaks of the edited peaks 'pk' on the base result 'res0', exactly as
#.detect_tables(res0$Chromatogram, pk) builds them (a test asserts identical()), but without copying the whole chromatogram: only its
#two Peak_ID columns are replaced, and the table of a peak whose limits are those of a base peak ('bpk') is taken from the base.
.pe_tables <- function(res0, pk, bpk) {
  ch <- res0[["Chromatogram"]]; n <- nrow(ch); np <- nrow(pk)
  s <- pk$ind_starts; e <- pk$ind_ends
  pid <- pid2 <- rep(0, n)
  for(i in seq_len(np)) {
    pid[s[i]:e[i]] <- pk$peak[i]
    if(i > 1 && e[i - 1] == s[i]) { pid[e[i - 1]] <- pk$peak[i - 1]; pid2[e[i - 1]] <- pk$peak[i] }
  }
  keep <- !colnames(ch) %in% c("Peak_ID", "Peak_IDsec")
  bk <- match(paste(s, e), paste(bpk$ind_starts, bpk$ind_ends))
  peaks <- lapply(seq_len(np), function(i) if(!is.na(bk[i]) && length(res0[["Peaks"]]) >= bk[i]) res0[["Peaks"]][[bk[i]]] else ch[s[i]:e[i], keep, drop = FALSE])
  names(peaks) <- paste0("peak_", seq_len(np))
  ch[["Peak_ID"]] <- pid; ch[["Peak_IDsec"]] <- pid2
  list(Chromatogram = ch, Peaks = peaks)
}

#INTERNAL: the final identity of 'id' in the peaks 'pk' (its row), following merges (an absorbed peak to its survivor); NA when gone
.pe_resolve <- function(id, pk, merged) {
  k <- 0
  while(!is.na(id) && is.na(match(id, pk$.id)) && k < 10000) {
    nx <- merged[[as.character(id)]]
    id <- if(is.null(nx)) NA else nx
    k <- k + 1
  }
  if(is.na(id)) NA_integer_ else match(id, pk$.id)
}

#INTERNAL: builds the edited result from the replayed state (4.5 steps 1-12) and checks it (.peak_edit_check)
.pe_finish <- function(st, ctx, det, res0, log, texts, ids, skipped, plot) {
  pk <- st$pk; ev <- st$ev; tt <- ctx$t
  base <- res0[["Peak_Extents"]]; bcols <- names(base)
  bpk <- base; rownames(bpk) <- NULL; bpk[[".id"]] <- seq_len(nrow(bpk))
  np <- nrow(pk)
  #1-2. Groups and types as after the detection (grp_pks), peak numbers
  g <- grp_pks(pk$ind_starts, pk$ind_ends, reclass = pk[, c("ptype", "lb_type", "rb_type")])
  pk$group <- g[["group"]]
  pk[, c("ptype", "lb_type", "rb_type")] <- g[["pclass"]]
  pk$peak <- seq_len(np)
  #3. Changed groups: a group is unchanged when its members are base peaks with their base limits, it holds exactly the members of
  #their base group, and none of them was split or absorbed another; its rows are then copied from the base (bit-identical values)
  bid <- ifelse(pk$.new, NA_integer_, pk$.id)
  changed_grp <- vapply(unique(pk$group), function(gg) {
    r <- which(pk$group == gg); b <- bid[r]
    if(anyNA(b)) return(TRUE)
    bm <- which(bpk$group == bpk$group[b[1]])
    if(!identical(sort(as.integer(b)), sort(bm))) return(TRUE)
    if(any(pk$ind_starts[r] != bpk$ind_starts[b]) || any(pk$ind_ends[r] != bpk$ind_ends[b])) return(TRUE)
    any(b %in% c(ev$split_kept, ev$merged_surv))
  }, logical(1))
  names(changed_grp) <- unique(pk$group)
  chg <- changed_grp[as.character(pk$group)]
  keepcols <- setdiff(bcols, c("peak", "group", "ptype", "lb_type", "rb_type"))
  uc <- which(!chg)
  if(length(uc)) for(cn in keepcols) pk[[cn]][uc] <- bpk[[cn]][bid[uc]]
  ch <- which(chg)
  if(length(ch)) {
    for(cn in c("ind_lups", "ind_rups", "ind_sigmax", "ind_dermax")) {
      v <- pk[[cn]][ch]
      out <- !is.na(v) & (v < pk$ind_starts[ch] | v > pk$ind_ends[ch])
      if(any(out)) pk[ch[out], cn] <- NA
    }
    pkm <- .pk_meas(ctx$ssig, ctx$csig, tt, pk$group[ch], pk$ind_starts[ch], pk$ind_ends[ch], pk$ind_linf[ch], pk$ind_rinf[ch],
                    pk$ind_finmax[ch], final = TRUE)
    #4. h of the S/N ratios: the detection's (stored or recovered), or the blank per peak
    sn_h <- .pk_sn_h(tt, pk$ind_finmax[ch], pk$ind_linf[ch], pk$ind_rinf[ch], pk$ind_starts[ch], pk$ind_ends[ch], ctx$h,
                     blank = ctx$blank, sn_win = ctx$sn_win)
    pk$pk_ht[ch] <- pkm[["ht"]]; pk$top_pa[ch] <- pkm[["pa"]]; pk$sn_ratio[ch] <- 2*pkm[["ht"]]/sn_h
    #5. Retention times of the indices
    for(ic in grep("^ind_", bcols, value = TRUE)) {
      rc <- paste0("rt_", sub("^ind_", "", ic))
      if(rc %in% bcols) pk[ch, rc] <- tt[as.integer(pk[[ic]][ch])]
    }
  }
  #(the base column types are kept: an index written as a whole number into a column of doubles stays a double, and so on)
  for(cn in bcols) {
    if(is.integer(base[[cn]]) && !is.integer(pk[[cn]])) pk[[cn]] <- as.integer(pk[[cn]])
    if(is.double(base[[cn]]) && !is.double(pk[[cn]])) pk[[cn]] <- as.double(pk[[cn]])
    if(is.character(base[[cn]]) && !is.character(pk[[cn]])) pk[[cn]] <- as.character(pk[[cn]])
  }
  #6. The 'edit' column (character, so that the digest of an unedited analysis does not change). "moved": a run of 'set' rows that
  #ended elsewhere than it began touched the peak, and a limit of the peak differs from its base peak (a move and back, or a move to
  #where the limit already was, tags nothing, as compaction drops such rows)
  moved_ids <- unique(unlist(lapply(ev$runs, function(u) if(u$to != u$from) u$ids)))
  tags <- lapply(seq_len(np), function(r) {
    id <- pk$.id[r]; b <- bid[r]; tg <- character(0)
    if(id %in% moved_ids && (pk$.new[r] || pk$ind_starts[r] != bpk$ind_starts[b] || pk$ind_ends[r] != bpk$ind_ends[b])) tg <- c(tg, "moved")
    if(id %in% ev$merged_surv) tg <- c(tg, "merged")
    if(id %in% ev$joined) tg <- c(tg, "joined")
    if(id %in% ev$separated) tg <- c(tg, "separated")
    if(id %in% c(ev$split_kept, ev$split_new)) tg <- c(tg, "split")
    if(id %in% ev$added) tg <- c(tg, "added")
    if(!length(tg) && chg[r] && !is.na(b) && !(identical(pk$pk_ht[r], bpk$pk_ht[b]) && identical(pk$top_pa[r], bpk$top_pa[b]) &&
                                                 identical(pk$sn_ratio[r], bpk$sn_ratio[b]))) tg <- "recomputed"
    tg
  })
  edit <- vapply(tags, function(x) if(length(x)) paste(.PE_TAGS[.PE_TAGS %in% x], collapse = ",") else NA_character_, character(1))
  out_pk <- pk[, bcols, drop = FALSE]
  out_pk[["edit"]] <- edit
  rownames(out_pk) <- NULL
  #7. The map: one row per base peak, then one per new part of a split peak and per added peak
  N <- nrow(bpk)
  barea <- .pe_base_area(ctx, bpk)
  bshare <- if(sum(barea) > 0) barea/sum(barea) else rep(NA_real_, N)
  #(the published areas: those of unchanged groups are the base areas, only changed groups are measured)
  parea <- rep(NA_real_, np); parea[!chg] <- barea[bid[!chg]]
  if(any(chg)) parea[chg] <- .pe_area(ctx, out_pk$ind_starts[chg], out_pk$ind_ends[chg], out_pk$group[chg])
  pshare <- if(sum(parea) > 0) parea/sum(parea) else rep(NA_real_, np)
  newn <- match(seq_len(N), pk$.id)
  fate <- ifelse(!is.na(newn), ifelse(seq_len(N) %in% ev$split_kept, "split", "kept"),
                 ifelse(seq_len(N) %in% ev$deleted, "deleted", "merged"))
  into <- vapply(seq_len(N), function(k) {
    if(fate[k] == "split") .pe_resolve(ev$split[[as.character(k)]], pk, ev$merged) else
      if(fate[k] == "merged") .pe_resolve(ev$merged[[as.character(k)]], pk, ev$merged) else NA_integer_
  }, integer(1))
  mi <- match(seq_len(N), ev$mratio$id)
  extra <- c(ev$split_new, ev$added)
  en <- match(extra, pk$.id)
  sn_own <- vapply(extra, function(x) { v <- ev$sn_own[[as.character(x)]]; if(is.null(v)) NA_real_ else as.numeric(v) }, numeric(1))
  map <- data.frame(old = c(seq_len(N), rep(NA_integer_, length(extra))), new = c(newn, en),
                    fate = c(fate, rep(c("split", "added"), c(length(ev$split_new), length(ev$added)))),
                    into = c(into, rep(NA_integer_, length(extra))),
                    area_share = c(bshare, pshare[en]),
                    ht_ratio = c(ev$mratio$ht_ratio[mi], rep(NA_real_, length(extra))),
                    valley_ratio = c(ev$mratio$valley_ratio[mi], rep(NA_real_, length(extra))),
                    sn_own = c(rep(NA_real_, N), sn_own), stringsAsFactors = FALSE)
  map$old <- as.integer(map$old); map$new <- as.integer(map$new); map$into <- as.integer(map$into)
  #8. Peak_ID, Peak_IDsec, Peaks (as .detect_tables builds them; the table of a peak with its base limits is taken from the base)
  tabs <- .pe_tables(res0, out_pk, bpk)
  out <- res0
  out[["Chromatogram"]] <- tabs[["Chromatogram"]]
  out[["Peaks"]] <- tabs[["Peaks"]]
  out[["Peak_Extents"]] <- out_pk
  #9. Target Peaks: merged_into through the map; candidates$edit for kept candidates the analyst changed
  tp <- out[["Target_Peaks"]]
  if(is.list(tp) && is.data.frame(tp[["candidates"]])) {
    cand <- tp[["candidates"]]
    tgt <- ifelse(map$fate[seq_len(N)] %in% c("kept", "split"), map$new[seq_len(N)], ifelse(map$fate[seq_len(N)] == "merged", map$into[seq_len(N)], NA))
    if("merged_into" %in% names(cand)) cand$merged_into <- as.integer(tgt[cand$merged_into])
    bk <- match(cand$rt, base$rt_finmax)
    ce <- rep(NA_character_, nrow(cand))
    kc <- which(cand$status %in% "kept" & !is.na(bk))
    ce[kc] <- ifelse(map$fate[bk[kc]] %in% c("deleted", "merged", "split"), map$fate[bk[kc]], NA_character_)
    cand$edit <- ce
    tp[["candidates"]] <- cand
    out[["Target_Peaks"]] <- tp
  }
  #10. Information
  cnt <- table(factor(out_pk$ptype, levels = c("B", "F", "S", "R")))
  n_nosn <- if(ctx$h_src == "none") sum(chg & !is.na(out_pk$pk_ht) & is.na(out_pk$sn_ratio)) else 0
  info <- c(sprintf("Manual peak edits: %s. They were applied after the detection; the peak filters and the target number of peaks were not applied again.", nrow(log)),
            sprintf("After manual edits: %s peaks (B: %s, F: %s, S: %s, R: %s).", np, cnt[["B"]], cnt[["F"]], cnt[["S"]], cnt[["R"]]),
            texts,
            if(n_nosn > 0) sprintf("The S/N ratio of %s edited peaks could not be measured (the noise of the detection is not known).", n_nosn),
            if(any(log$action %in% c("delete", "merge", "split", "add"))) "Deleting or merging peaks can change the automatic critical width of the integration (the smallest inflection-point width).")
  out[["information"]] <- paste0(res0[["information"]], "\n", paste(info, collapse = "\n"))
  #11. Peak_Edits: the applied log (+ status, the number of the peak each row acted on right after that row, its line), the map
  #and the lines
  lg <- log
  lg$status <- rep("applied", nrow(lg))
  lg$peak <- as.integer(ids)
  lg$text <- texts
  rownames(lg) <- NULL
  out[["Peak_Edits"]] <- c(list(log = lg, map = map, info = info, noise_h_source = ctx$h_src, noise_h = ctx$h, block_pts = ctx$block_pts),
                           if(!is.null(skipped)) list(skipped = skipped))
  .peak_edit_check(res0, out)
  #12. The plot of the peak markers, when the base has one
  if(is.list(det) && !is.null(det[["results"]])) {
    det_out <- det
    det_out[["results"]] <- out
    if(isTRUE(plot) && is.list(det[["plots"]]) && inherits(det[["plots"]][["Chromatogram"]], "ggplot")) {
      det_out[["plots"]][["Chromatogram"]] <- .detect_plot(out)
    }
    return(det_out)
  }
  out
}

#INTERNAL: the invariants of an edited result 'res' made from the base 'base' (4.6); both are chrom_detect() results or their
#results element. Stops with class 'lcqc_peak_edit_invariant' (a bug) at the first check that fails. The peaks are related to the base
#through res$Peak_Edits$map. Checks 1-6 hold for every peak; for a changed peak, a limit that moved must satisfy the strict rule of
#4.3 or lie between its base position and the strict range (moved toward the allowed side), a limit at its base position only what
#its base peak satisfied (7), and it keeps at least 5 points, or as many as its base peak had (8); a new peak (a part of a split peak
#without the original top, an added peak) satisfies the strict rules (7n, 8n) and its top is that of its log row (10); an untouched
#peak (in a group that did not change) equals its base peak in every column but the peak number, the group and the types (9).
.peak_edit_check <- function(base, res) {
  b <- .pe_results(base); r <- .pe_results(res)
  bp <- b[["Peak_Extents"]]; rp <- r[["Peak_Extents"]]; chr <- r[["Chromatogram"]]
  n <- nrow(chr); np <- nrow(rp); tt <- chr[[1]]
  map <- r[["Peak_Edits"]][["map"]]
  if(!is.data.frame(map)) .pe_bug("no map")
  #1. indices, order, numbers
  for(cn in c("ind_starts", "ind_ends", "ind_finmax")) {
    v <- rp[[cn]]
    if(anyNA(v) || any(v != round(v)) || any(v < 1 | v > n)) .pe_bug(paste("check 1:", cn))
  }
  if(!identical(as.integer(rp$peak), seq_len(np))) .pe_bug("check 1: peak numbers")
  if(np > 1 && (any(diff(rp$ind_starts) <= 0) || any(diff(rp$ind_ends) <= 0))) .pe_bug("check 1: order")
  if(any(rp$ind_ends <= rp$ind_starts)) .pe_bug("check 1: end before start")
  #2. no overlap, groups, types
  if(np > 1) {
    sh <- rp$ind_ends[-np] == rp$ind_starts[-1]
    if(any(rp$ind_ends[-np] > rp$ind_starts[-1])) .pe_bug("check 2: overlap")
    if(any(sh & (rp$rb_type[-np] == "B" | rp$lb_type[-1] == "B"))) .pe_bug("check 2: a shared limit typed B")
    if(any(!sh & (rp$rb_type[-np] != "B" | rp$lb_type[-1] != "B"))) .pe_bug("check 2: a separate limit not typed B")
    grp <- cumsum(c(1, !sh))
  } else grp <- 1
  if(!isTRUE(all(as.numeric(rp$group) == grp))) .pe_bug("check 2: groups")
  gp <- grp_pks(rp$ind_starts, rp$ind_ends, reclass = rp[, c("ptype", "lb_type", "rb_type")])[["pclass"]]
  if(!isTRUE(all(as.matrix(gp) == as.matrix(rp[, c("ptype", "lb_type", "rb_type")])))) .pe_bug("check 2: types")
  #3. retention times, Peak_ID, Peaks
  for(ic in grep("^ind_", names(rp), value = TRUE)) {
    rc <- paste0("rt_", sub("^ind_", "", ic)); if(!rc %in% names(rp)) next
    v <- rp[[ic]]; rv <- rp[[rc]]
    if(!identical(is.na(v), is.na(rv)) || any(rv[!is.na(v)] != tt[as.integer(v[!is.na(v)])])) .pe_bug(paste("check 3:", rc))
  }
  pid <- pid2 <- numeric(n)
  for(i in seq_len(np)) {
    pid[rp$ind_starts[i]:rp$ind_ends[i]] <- i
    if(i > 1 && rp$ind_ends[i - 1] == rp$ind_starts[i]) { pid[rp$ind_ends[i - 1]] <- i - 1; pid2[rp$ind_ends[i - 1]] <- i }
  }
  if(!isTRUE(all(chr$Peak_ID == pid)) || !isTRUE(all(chr$Peak_IDsec == pid2)) || length(r[["Peaks"]]) != np) .pe_bug("check 3: Peak_ID or Peaks")
  #4. columns
  if(!identical(names(rp), c(names(bp), "edit")) || !is.character(rp$edit)) .pe_bug("check 4: columns")
  for(cn in names(bp)) if(!identical(class(bp[[cn]]), class(rp[[cn]])) || !identical(typeof(bp[[cn]]), typeof(rp[[cn]]))) .pe_bug(paste("check 4: type of", cn))
  #(the base peak of each published peak, and the new peaks)
  bid <- rep(NA_integer_, np)
  okm <- !is.na(map$old) & !is.na(map$new)
  bid[map$new[okm]] <- map$old[okm]
  isnew <- is.na(bid)
  #5. kept peaks keep their top, inflection points and inflection width; the part of a split peak that holds its top keeps its top
  kp <- which(!isnew); fk <- map$fate[match(bid[kp], map$old)]
  for(cn in c("ind_finmax", "ind_linf", "ind_rinf", "inf_wd")) {
    j <- if(cn == "ind_finmax") kp else kp[fk != "split"]
    if(!identical(rp[[cn]][j], bp[[cn]][bid[j]])) .pe_bug(paste("check 5:", cn))
  }
  #6. Target Peaks
  tp <- r[["Target_Peaks"]]
  if(is.list(tp) && is.data.frame(tp[["candidates"]]) && "merged_into" %in% names(tp[["candidates"]])) {
    mi <- tp[["candidates"]][["merged_into"]]
    if(any(!is.na(mi) & !(mi %in% seq_len(np)))) .pe_bug("check 6: merged_into")
  }
  #(untouched: a peak whose whole group is unchanged: the same base peaks as in the base, each at its base limits, none split or
  #having absorbed a neighbour)
  bgrp <- function(k) which(bp$group == bp$group[k])
  same_pk <- !isnew & rp$ind_starts == bp$ind_starts[bid] & rp$ind_ends == bp$ind_ends[bid] &
    !(map$fate[match(bid, map$old)] %in% "split") & !grepl("merged", rp$edit, fixed = TRUE)
  same_pk[is.na(same_pk)] <- FALSE
  ug <- vapply(split(seq_len(np), rp$group), function(ing) {
    mem <- bid[ing]
    all(same_pk[ing]) && !anyNA(mem) && identical(sort(as.integer(mem)), bgrp(mem[1]))
  }, logical(1))
  untouched <- unname(ug[as.character(rp$group)])
  #9. untouched peaks equal their base peak
  skip9 <- c("peak", "group", "ptype", "lb_type", "rb_type")
  u <- which(untouched)
  for(cn in setdiff(names(bp), skip9)) if(!identical(rp[[cn]][u], bp[[cn]][bid[u]])) .pe_bug(paste("check 9:", cn))
  #7-8. changed peaks (per limit) and 7n-8n new peaks
  for(j in which(!untouched)) {
    s <- rp$ind_starts[j]; e <- rp$ind_ends[j]; a <- rp$ind_finmax[j]
    li <- rp$ind_linf[j]; ri <- rp$ind_rinf[j]
    if(!(s < a && a < e)) .pe_bug(paste("check 7: top outside the limits of peak", j))
    li_ok <- !is.na(li) && li > s && li < a; ri_ok <- !is.na(ri) && ri < e && ri > a
    hi_s <- min(c(if(li_ok) li - 1, a - .PE_MARGIN)); lo_e <- max(c(if(ri_ok) ri + 1, a + .PE_MARGIN))
    if(isnew[j]) {
      if(s > hi_s || e < lo_e) .pe_bug(paste("check 7n: a limit of new peak", j))
      if(e - s < .PE_MIN_DIFF) .pe_bug(paste("check 8n: points of new peak", j))
      d <- rp$ind_dermax[j]; sx <- rp$ind_sigmax[j]
      if(is.na(d) || !(d > s && d < e)) .pe_bug(paste("check 7n: dermax of new peak", j))
      if(!is.na(sx) && !(sx > s && sx < e)) .pe_bug(paste("check 7n: sigmax of new peak", j))
      if(!identical(as.numeric(a), as.numeric(if(!is.na(sx)) sx else d))) .pe_bug(paste("check 7n: top of new peak", j))
      wd <- abs(ri - li)
      if(!identical(is.na(wd), is.na(rp$inf_wd[j])) || (!is.na(wd) && wd != rp$inf_wd[j])) .pe_bug(paste("check 7n: inflection width of new peak", j))
      if(!is.na(li) && !li_ok || !is.na(ri) && !ri_ok) .pe_bug(paste("check 7n: inflection points of new peak", j))
      #10. its top is that of a split or add row of the log
      lg <- r[["Peak_Edits"]][["log"]]
      rn <- lg$rt_new[lg$action %in% c("split", "add")]
      dt <- stats::median(diff(tt))
      if(!any(abs(rn - tt[a]) <= dt/2*(1 + 1e-9))) .pe_bug(paste("check 10: top of new peak", j))
    } else {
      k <- bid[j]
      if(s != bp$ind_starts[k] && s > max(hi_s, bp$ind_starts[k])) .pe_bug(paste("check 7: start of peak", j))
      if(e != bp$ind_ends[k] && e < min(lo_e, bp$ind_ends[k])) .pe_bug(paste("check 7: end of peak", j))
      if(map$fate[match(k, map$old)] == "split" && (!is.na(li) && !li_ok || !is.na(ri) && !ri_ok)) .pe_bug(paste("check 7: inflection points of peak", j))
      if(e - s < min(.PE_MIN_DIFF, bp$ind_ends[k] - bp$ind_starts[k])) .pe_bug(paste("check 8: points of peak", j))
    }
  }
  invisible(TRUE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: apply an edit log to a detection result
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Apply manual peak edits to a peak detection result
#'
#' @description Replays an edit log (\code{\link{lcqc_peak_edits}}) on an unedited result of \code{\link{chrom_detect}} and returns
#' a result of the same shape, as if the detection had found the edited peaks, so that every later step (integration, metrics, the
#' report) uses it unchanged. This is what the peak editor of the app and the engine (\code{lcqc_process}) call; the same log
#' always gives the same result.
#'
#' @param det An \strong{unedited} result of \code{\link{chrom_detect}} (\code{list(results, plots)}, or its \code{results}). A
#' result that already holds \code{Peak_Edits} is refused: edits are always replayed from the unedited detection.
#' @param edits An edit log (see \code{\link{lcqc_peak_edits}}; a \code{data.frame} or list is normalised by it). With zero rows,
#' \code{det} is returned unchanged.
#' @param match How a row finds its peak: \code{"exact"} (default): the peak whose top lies within half a sampling interval of
#' \code{rt_apex}; \code{"extent"} (re-applying edits to a new detection of the same chromatogram): the peak whose start and end
#' enclose \code{rt_apex} (of two, the one with the nearer top). With \code{"extent"}, \code{rt_apex} (and \code{rt_new} of split and
#' added peaks) are rewritten to the matched values in the log that is returned (the old value in \code{rt_apex_was}), so that log
#' replays with \code{"exact"}.
#' @param on_fail \code{"error"} (default): the first row that breaks a rule stops with an error of class
#' \code{"lcqc_peak_edit_error"} (its \code{key} is the English message, also the translation key of the app, and \code{args} its
#' values; \code{row} is the row number). \code{"skip"}: such rows are left out and listed in \code{Peak_Edits$skipped} (or, when no
#' row applies, \code{det} is returned with the attribute \code{"peak_edit_skipped"}).
#' @param blank The blank injection for the S/N ratios of changed peaks: \code{"auto"} (default) takes the blank of the detection's
#' call when it is absent or \code{NULL} there or a \code{data.frame} (a blank passed as a variable is refused: pass it explicitly),
#' or a \code{data.frame}, or \code{NULL}.
#' @param plot \code{TRUE} (default) redraws the plot of the peak markers (\code{plots$Chromatogram}) when \code{det} has one;
#' \code{FALSE} leaves the plots as they are (faster, for previews).
#'
#' @details The actions (one row each):
#' \describe{
#'  \item{set}{Moves the start of a group (\code{limit = "start"}, on its first peak), the end of a group (\code{"end"}, on its last
#'  peak) or the drop line between two fused peaks (\code{"drop"}, on the left peak) to \code{rt_to}. A limit cannot enter the upper
#'  part of its peak (it stays before the left inflection point and at least 2 points before the top, or after the right inflection
#'  point and 2 points after the top), cannot run into the next group, and a peak keeps at least 5 points (see
#'  \code{\link{lcqc_peak_edit_bounds}}). Baseline ends always lie on the trace.}
#'  \item{join}{Joins the group of the peak (its last peak) with the next group: both meet at \code{rt_to} (by default the lowest
#'  point of the smoothed signal between the two peaks) and share one baseline.}
#'  \item{separate}{Gives two fused peaks separate baselines (valley to valley): the left peak ends at the drop line, the right one
#'  starts one point later.}
#'  \item{merge}{The lower peak (\code{rt_apex}; by the smoothed signal at the top) is absorbed by its fused neighbour on the side
#'  \code{how}, which takes over its outer limit and keeps its own top and inflection points. The taller top always survives (a row
#'  whose target is the taller peak is refused). Unlike the detection's own merging, there is no condition on the width.}
#'  \item{delete}{The peak is removed and its range becomes baseline; a fused neighbour then ends (starts) at the old drop line,
#'  which becomes its baseline limit.}
#'  \item{split}{The peak gets a drop line at \code{rt_to}: the part that holds its top keeps its number, top and name; the other
#'  part is a new peak. The top, inflection points, upslope points and type of both parts are found by the detection's own marker
#'  functions on the chromatogram (never typed in), and the new part must pass the noise test below. Each part keeps at least 5
#'  points, and the drop line keeps 2 points from the top.}
#'  \item{add}{Adds a peak from \code{rt_lo} to \code{rt_hi} outside every peak (an end may coincide with a group's outer limit: they
#'  then share it and fuse). Its top and markers are found as for \code{split}, and it must pass the noise test: its height H
#'  above the baseline of its group, measured as the detection measures it, gives an S/N ratio 2H/h of at least 3 with the noise h
#'  of the detection (the S/N ratio the peak table then shows; skipped when h is not known), the smoothed signal at its top lies at
#'  least 3 times the baseline wander at peak scale above that baseline (the 10th percentile of the spread of the smoothed signal
#'  about straight lines over blocks of about five peak widths), and the signal has a second derivative minimum below zero of its
#'  own. The new part of a split peak passes the same test in the group of the peak, and needs a second derivative minimum that
#'  the detection itself marks. Use \code{\link{lcqc_peak_edit_candidate}} to find the limits of a peak from a click.}
#' }
#' After the rows are applied, groups and peak types are settled as after the detection (\code{grp_pks}), the peaks are numbered
#' again, and the height, area and S/N ratio of every peak in a changed group are measured as the detection measures them (from the
#' group baseline; the S/N ratio with the noise h of the detection, \code{results$Noise_h}, or the blank). Groups that did not change
#' keep their values bit for bit. The peak filters and the target number of peaks are \strong{not} applied again. The automatic
#' critical width of the integration (the smallest inflection point width) can change when peaks are deleted, merged, split or added.
#'
#' @return \code{det} with the edited peaks: \code{Peak_Extents} with a character column \code{edit} (\code{"moved"},
#' \code{"merged"}, \code{"joined"}, \code{"separated"}, \code{"split"}, \code{"added"}, \code{"recomputed"} for an unmoved peak
#' whose values changed with its group's baseline, comma-joined, or \code{NA}), \code{Chromatogram} (\code{Peak_ID},
#' \code{Peak_IDsec}), \code{Peaks}, \code{information} (the lines of the edits appended), \code{Target_Peaks} (\code{merged_into}
#' renumbered; a column \code{edit} for kept candidates that were deleted, merged or split), the plot of the peak markers, and
#' \code{results$Peak_Edits}: a list of \code{log} (the rows applied, with \code{status}, \code{peak}: the number of the peak
#' each row acted on, right after that row, and \code{text}: the row in words), \code{map} (one row per base peak, then per new part
#' of a split peak and per
#' added peak: \code{old}, \code{new} peak number, \code{fate} (\code{"kept"}, \code{"deleted"}, \code{"merged"}, \code{"split"},
#' \code{"added"}), \code{into} (the survivor of a merged peak; the new part of a split peak), \code{area_share} (the area above the
#' group baseline as a fraction of all peaks: of the base peaks, or of the published peaks for new ones), \code{ht_ratio} and
#' \code{valley_ratio} of merged peaks (their height and the valley's height over the survivor's height; at least 0.10 or 0.50:
#' possibly a split peak), \code{sn_own} of new peaks), \code{info} (the information lines), \code{noise_h_source} (\code{"stored"},
#' \code{"ratio"}, \code{"blank"} or \code{"none"}), \code{noise_h} and \code{block_pts} (the block size of the baseline wander). These
#' marks are for LCQC itself; the PDF report and certificates do not show them.
#'
#' @seealso \code{\link{lcqc_peak_edits}}, \code{\link{lcqc_peak_edit_bounds}}, \code{\link{lcqc_peak_edit_candidate}},
#' \code{\link{lcqc_peak_edit_text}}, \code{\link{lcqc_peak_edit_summary}}, \code{\link{lcqc_peak_renumber}}, \code{\link{chrom_detect}}
#' @export
#'
#' @examples
#' det <- chrom_detect(lcqc::simlc1, plotset = "none")
#' pe <- det$results$Peak_Extents
#' #Move the end of peak 4, then merge the shoulder (peak 2) into the taller peak on its right
#' b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "end")
#' log <- lcqc_peak_edits(list(action = c("set", "merge"), rt_apex = pe$rt_finmax[c(4, 2)],
#'                             limit = c("end", NA), rt_to = c(b[["hi"]], NA), how = c(NA, "right")))
#' ed <- lcqc_peak_edit(det, log)
#' ed$results$Peak_Extents[, c("peak", "ptype", "rt_starts", "rt_ends", "pk_ht", "edit")]
#' cat(ed$results$Peak_Edits$info, sep = "\n")
lcqc_peak_edit <- function(det, edits, match = c("exact", "extent"), on_fail = c("error", "skip"), blank = "auto", plot = TRUE) {
  match <- match.arg(match); on_fail <- match.arg(on_fail)
  res0 <- .pe_results(det)
  if(!is.null(res0[["Peak_Edits"]])) .pe_stop(.PE_KEYS$other)
  log <- lcqc_peak_edits(edits)
  if(nrow(log) == 0) return(det)
  blk <- .pe_blank(res0, blank)
  ctx <- .pe_ctx(res0, blk)
  rng <- range(ctx$t) + c(-1, 1)*ctx$dt/2
  tv <- unlist(log[, c("rt_apex", "rt_to", "rt_lo", "rt_hi", "rt_new")], use.names = FALSE); tv <- tv[!is.na(tv)]
  if(any(tv < rng[1] | tv > rng[2])) .pe_stop(.PE_KEYS$other)
  st <- .pe_state(res0[["Peak_Extents"]])
  rows <- list(); texts <- character(0); ids <- integer(0); skipped <- NULL
  for(k in seq_len(nrow(log))) {
    row <- log[k, , drop = FALSE]
    r <- tryCatch(.pe_apply(st, ctx, row, match), lcqc_peak_edit_error = function(e) e)
    if(inherits(r, "lcqc_peak_edit_error")) {
      r$row <- k
      if(on_fail == "error") stop(r)
      skipped <- rbind(skipped, cbind(row, status = "skipped", key = r$key, message = conditionMessage(r), stringsAsFactors = FALSE))
      next
    }
    st <- r$st; rows[[length(rows) + 1]] <- r$row; texts <- c(texts, r$text); ids <- c(ids, as.integer(r$peak))
  }
  if(!is.null(skipped)) rownames(skipped) <- NULL
  if(!length(rows)) {
    attr(det, "peak_edit_skipped") <- skipped
    return(det)
  }
  lg <- do.call(rbind, rows); rownames(lg) <- NULL
  .pe_finish(st, ctx, det, res0, lg, texts, ids, skipped, plot)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: where a limit may be moved (shared with the editor)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Allowed range of a peak limit for manual edits
#'
#' @description The retention-time range within which a limit of a peak may be moved (\code{\link{lcqc_peak_edit}}), on the
#' current peaks of a detection result (unedited, or edited). The peak editor clamps a dragged limit with it, and
#' \code{\link{lcqc_peak_edit}} validates every row with the same rule.
#'
#' @param det A result of \code{\link{chrom_detect}} (or its \code{results}), edited or not.
#' @param rt_apex The retention time of the peak's top (\code{rt_finmax}, at full precision).
#' @param limit \code{"start"} (the start of the peak's group: the peak must be its first), \code{"end"} (the end of its group: its
#' last peak), \code{"drop"} (the boundary with the next, fused peak), \code{"split"} (where a drop line splitting the peak may lie)
#' or \code{"join"} (where the peak's group, of which it is the last peak, may meet the next group).
#'
#' @details A start lies after the previous group's end and before both the left inflection point and the point 2 before the top;
#' an end likewise after the right inflection point and 2 points after the top, and before the next group's start; a drop line
#' between the two (the end rule of the left peak and the start rule of the right peak); a peak keeps at least 5 points (or as many
#' as it has, if fewer). An inflection point that lies on or beyond the peak's own top, or outside its limits, is ignored. The range
#' always includes the limit's current position, so a detected peak that already breaks these rules can still be moved toward the
#' allowed side. For \code{"split"}, each part (the new one and the one that keeps the top) keeps at least 5 points and the drop
#' line keeps 2 points from the top. Two fused peaks
#' can be given separate baselines (action \code{"separate"}) when the \code{"drop"} range reaches past the current drop line (the
#' right peak then starts one point later).
#'
#' @return A named \code{numeric} \code{c(lo, hi)} of retention times. For \code{"join"}, its attribute \code{"meet"} is the
#' default meeting point (the lowest point of the smoothed signal in the range). For \code{"split"}, a 2 x 2 \code{matrix} with rows
#' \code{"left"} and \code{"right"} (the drop line before or after the top) and columns \code{"lo"} and \code{"hi"}; \code{NA} where
#' that side has no room. Stops with an error of class \code{"lcqc_peak_edit_error"} when no peak has its top at \code{rt_apex} or
#' the peak has no such limit.
#'
#' @seealso \code{\link{lcqc_peak_edit}}
#' @export
#'
#' @examples
#' det <- chrom_detect(lcqc::simlc1, plotset = "none")
#' pe <- det$results$Peak_Extents
#' lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "start")
#' lcqc_peak_edit_bounds(det, pe$rt_finmax[1], "drop")
#' lcqc_peak_edit_bounds(det, pe$rt_finmax[4], "split")
lcqc_peak_edit_bounds <- function(det, rt_apex, limit = c("start", "end", "drop", "split", "join")) {
  limit <- match.arg(limit)
  res <- .pe_results(det)
  ctx <- .pe_ctx(res, NULL)
  pk <- .pe_state(res[["Peak_Extents"]])$pk
  tt <- ctx$t
  i <- .peak_edit_match(pk, ctx, rt_apex, "exact")
  if(is.na(i)) .pe_stop(.PE_KEYS$no_top, .pe_t(rt_apex, ctx))
  ta <- tt[pk$ind_finmax[i]]
  if(limit == "split") {
    m <- .pe_split_idx(pk$ind_starts[i], pk$ind_ends[i], pk$ind_finmax[i])
    out <- matrix(NA_real_, 2, 2, dimnames = list(c("left", "right"), c("lo", "hi")))
    for(k in 1:2) if(m[k, 1] <= m[k, 2]) out[k, ] <- tt[m[k, ]]
    return(out)
  }
  ok <- switch(limit, start = .pe_first(pk, i), end = .pe_last(pk, i), drop = !.pe_last(pk, i), join = .pe_last(pk, i))
  if(!ok) .pe_stop(.PE_KEYS[[paste0("no_", if(limit == "join") "end" else limit)]], .pe_t(ta, ctx))
  if(limit == "join" && i == nrow(pk)) .pe_stop(.PE_KEYS$no_next)
  b <- .pe_bounds_idx(pk, ctx$n, i, limit)
  out <- c(lo = tt[b[[1]]], hi = tt[b[[2]]])
  if(limit == "join") attr(out, "meet") <- tt[.pe_meet(ctx, b)]
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: a peak to add, before it is added (the editor)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Find and test a peak to add by hand
#'
#' @description Finds a peak the detection missed from a click near its top, or tests one whose baseline was drawn, before it is
#' added with \code{\link{lcqc_peak_edit}} (action \code{"add"}). The peak editor calls it for its preview; the replay runs the same
#' test on the stored limits.
#'
#' @param det A result of \code{\link{chrom_detect}} (or its \code{results}), edited or not: the peaks as they are now.
#' @param rt_lo,rt_hi The drawn start and end (in either order); used when \code{rt_click} is \code{NA}.
#' @param rt_click The time of a click near the top of the peak. Of the points of the smoothed signal within the click tolerance
#' (the larger of 5 sampling intervals and 1.5 \% of \code{span}) that lie outside every peak, the highest is the top (one at the
#' edge of that window is a slope, not a top). The limits do not depend on \code{span}: on either side, the smoothed signal is
#' followed from the top outward (stopping where it rises above the top, or one point before a neighbouring peak, so the new peak
#' is a group of its own) to the first valley that lies within the larger of 3 times the baseline wander (\code{h_block}) and 5 \%
#' of the top's height of the lowest point on that side, and below half the top's height above it (the foot of the peak); the
#' search covers about five widths at half height
#' of the detected peaks, or three widths at half height of this peak when that is more. A click inside a peak is refused (use a
#' split instead).
#' @param blank The blank injection for the S/N test, as in \code{\link{lcqc_peak_edit}}.
#' @param span The visible time span of the editor's figure (sets the click tolerance, which only finds the top); \code{NA}
#' (default): the whole chromatogram.
#'
#' @return A \code{list}: \code{ok} (\code{TRUE} when the peak can be added), \code{key}, \code{args} and \code{message} (the
#' refusal when not), \code{how} (\code{"click"} or \code{"draw"}), \code{rt_lo}, \code{rt_hi} (the limits), \code{rt_new} (the top
#' as \code{\link{lcqc_peak_edit}} finds it), \code{rt_top} (a click: the highest point found), \code{sn_own} (its S/N ratio, the
#' one the peak table will show), \code{h_block} (the baseline wander), \code{held} (a click: a limit is the point next to a
#' neighbouring peak) and \code{row} (a
#' one-row edit log to append when \code{ok}).
#'
#' @seealso \code{\link{lcqc_peak_edit}}
#' @export
#'
#' @examples
#' det <- chrom_detect(lcqc::simlc1, plotset = "none")
#' #A click on the flat baseline: no peak there
#' cand <- lcqc_peak_edit_candidate(det, rt_click = 1.5)
#' cand$ok; cand$message
lcqc_peak_edit_candidate <- function(det, rt_lo = NA, rt_hi = NA, rt_click = NA, blank = "auto", span = NA) {
  res <- .pe_results(det)
  ctx <- .pe_ctx(res, .pe_blank(res, blank))
  pk <- .pe_state(res[["Peak_Extents"]])$pk
  tt <- ctx$t; n <- ctx$n
  how <- if(!is.na(rt_click)) "click" else "draw"
  out <- list(ok = FALSE, key = NA_character_, args = list(), message = NA_character_, how = how, rt_lo = NA_real_, rt_hi = NA_real_,
              rt_new = NA_real_, rt_top = NA_real_, sn_own = NA_real_, h_block = .pe_noise_block(ctx$ssig, ctx$block_pts),
              held = FALSE, row = lcqc_peak_edits())
  r <- tryCatch({
    if(how == "click") {
      sp <- if(is.na(span)) diff(range(tt)) else as.numeric(span)
      tol <- max(5*ctx$dt, 0.015*sp)
      cov <- integer(n + 1)
      for(i in seq_len(nrow(pk))) { cov[pk$ind_starts[i]] <- cov[pk$ind_starts[i]] + 1L; cov[pk$ind_ends[i] + 1] <- cov[pk$ind_ends[i] + 1] - 1L }
      inpk <- cumsum(cov)[seq_len(n)] > 0
      kc <- .pe_idx(ctx, rt_click)
      hit <- which(pk$ind_starts < kc & pk$ind_ends > kc)
      if(length(hit)) .pe_stop(.PE_KEYS$in_peak, hit[1])
      j <- which(tt >= rt_click - tol & tt <= rt_click + tol & !inpk)
      if(length(j) < 3) .pe_stop(.PE_KEYS$click_top, .pe_t(rt_click, ctx))
      a <- j[which.max(ctx$ssig[j])]
      if(!((a - 1) %in% j && (a + 1) %in% j)) .pe_stop(.PE_KEYS$click_top, .pe_t(rt_click, ctx))
      out$rt_top <- tt[a]
      #(the limits do not depend on the zoom: the click tolerance only finds the top)
      v <- .pe_click_limits(ctx$ssig, a, ctx$block_pts, out$h_block, inpk)
      out$held <- v[3] > 0
      if(v[1] > a - .PE_MARGIN || v[2] < a + .PE_MARGIN) .pe_stop(.PE_KEYS$click_room, .pe_t(tt[a], ctx))
      p <- v[1]; q <- v[2]
    } else {
      if(!is.finite(rt_lo) || !is.finite(rt_hi)) stop("Give 'rt_click', or both 'rt_lo' and 'rt_hi'!")
      p <- .pe_idx(ctx, rt_lo); q <- .pe_idx(ctx, rt_hi)
    }
    .pe_add_eval(ctx, pk, p, q)
  }, lcqc_peak_edit_error = function(e) e)
  if(inherits(r, "lcqc_peak_edit_error")) {
    out$key <- r$key; out$args <- r$args; out$message <- conditionMessage(r)
    return(out)
  }
  out$ok <- TRUE
  out$rt_lo <- tt[r$p]; out$rt_hi <- tt[r$q]; out$rt_new <- tt[r$nw$finmax]; out$sn_own <- r$sn
  out$row <- lcqc_peak_edits(data.frame(action = "add", how = how, rt_lo = out$rt_lo, rt_hi = out$rt_hi, rt_new = out$rt_new,
                                        stringsAsFactors = FALSE))
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: the edits in words, counts, and renumbering
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Manual peak edits in words
#'
#' @description One line per applied edit (the lines of the information of \code{\link{lcqc_peak_edit}}), for display inside LCQC
#' (the editor's list, the export sheet). Not used by the PDF report.
#'
#' @param x An edited result of \code{\link{lcqc_peak_edit}} (or its \code{results}), or an edit log. A log without its
#' \code{text} column (as returned by \code{\link{lcqc_peak_edit}}) needs \code{det}.
#' @param lang The language: \code{"en"} (the app translates the lines with its information translator).
#' @param det The unedited detection result the log belongs to (only for a log without \code{text}).
#'
#' @return A \code{character} vector, one line per edit (empty when there are none).
#'
#' @seealso \code{\link{lcqc_peak_edit}}
#' @export
#'
#' @examples
#' det <- chrom_detect(lcqc::simlc1, plotset = "none")
#' pe <- det$results$Peak_Extents
#' ed <- lcqc_peak_edit(det, data.frame(action = "delete", rt_apex = pe$rt_finmax[5]))
#' lcqc_peak_edit_text(ed)
lcqc_peak_edit_text <- function(x, lang = "en", det = NULL) {
  lang <- match.arg(lang, "en")
  if(is.data.frame(x)) {
    if("text" %in% names(x)) return(as.character(x$text))
    if(!nrow(x)) return(character(0))
    if(is.null(det)) stop("Argument 'det' (the unedited detection result) is needed to describe a log without its 'text' column!")
    ed <- lcqc_peak_edit(det, x, plot = FALSE)
    return(as.character(.pe_results(ed)[["Peak_Edits"]][["log"]][["text"]]))
  }
  r <- .pe_results(x)
  lg <- r[["Peak_Edits"]][["log"]]
  if(is.null(lg)) character(0) else as.character(lg$text)
}

#' @title Counts of manual peak edits
#'
#' @description How many peaks were edited by hand in a result of \code{\link{lcqc_peak_edit}}, by kind (for the badge, the
#' database record and the review flag of LCQC).
#'
#' @param det A result of \code{\link{chrom_detect}} or \code{\link{lcqc_peak_edit}} (or its \code{results}).
#'
#' @return A \code{list} of whole numbers: \code{n_peaks} (published peaks changed by an edit, other than only re-measured, plus
#' base peaks deleted or merged away; 0 when not edited), \code{moved}, \code{merged} (base peaks merged into a neighbour),
#' \code{deleted}, \code{joined} and \code{separated} (published peaks), \code{split} (base peaks split) and \code{added}.
#'
#' @seealso \code{\link{lcqc_peak_edit}}
#' @export
#'
#' @examples
#' det <- chrom_detect(lcqc::simlc1, plotset = "none")
#' lcqc_peak_edit_summary(det)
#' pe <- det$results$Peak_Extents
#' ed <- lcqc_peak_edit(det, data.frame(action = "delete", rt_apex = pe$rt_finmax[5]))
#' lcqc_peak_edit_summary(ed)
lcqc_peak_edit_summary <- function(det) {
  r <- .pe_results(det)
  z <- list(n_peaks = 0L, moved = 0L, merged = 0L, deleted = 0L, joined = 0L, separated = 0L, split = 0L, added = 0L)
  pe <- r[["Peak_Edits"]]
  if(!is.list(pe) || !is.data.frame(pe[["map"]])) return(z)
  map <- pe[["map"]]; ed <- r[["Peak_Extents"]][["edit"]]
  has <- function(tag) if(is.null(ed)) rep(FALSE, nrow(r[["Peak_Extents"]])) else !is.na(ed) & grepl(paste0("(^|,)", tag, "(,|$)"), ed)
  base <- !is.na(map$old)
  real <- if(is.null(ed)) rep(FALSE, nrow(r[["Peak_Extents"]])) else !is.na(ed) & ed != "recomputed"
  z$n_peaks <- as.integer(sum(real) + sum(base & map$fate %in% c("deleted", "merged")))
  z$moved <- as.integer(sum(has("moved")))
  z$merged <- as.integer(sum(base & map$fate == "merged"))
  z$deleted <- as.integer(sum(base & map$fate == "deleted"))
  z$joined <- as.integer(sum(has("joined")))
  z$separated <- as.integer(sum(has("separated")))
  z$split <- as.integer(sum(base & map$fate == "split"))
  z$added <- as.integer(sum(map$fate == "added" & !is.na(map$new)))
  z
}

#' @title Peak numbers after manual peak edits
#'
#' @description Translates peak numbers of the unedited detection into those of the edited result (e.g. the dead-time peak, the
#' reference peak or the peaks named in a report), through the \code{map} of \code{\link{lcqc_peak_edit}}; or, with \code{to}, the
#' peak numbers of one result into those of another result of the same detection (from one set of edits to the next).
#'
#' @param x Peak numbers (a \code{numeric} vector) of the unedited result (or, with \code{to}, of the result \code{old_to_new}).
#' @param old_to_new An edited result of \code{\link{lcqc_peak_edit}} (or its \code{results}), its \code{Peak_Edits$map} (a
#' \code{data.frame} with columns \code{old} and \code{new}), or a \code{numeric} vector whose element \code{k} is the new number of
#' peak \code{k}. An unedited result leaves the numbers as they are. With \code{to}: the result (edited or not) whose peak numbers
#' \code{x} are.
#' @param to \code{NULL} (default), or a result of \code{\link{chrom_detect}} or \code{\link{lcqc_peak_edit}} (or its \code{results})
#' made from the same detection as \code{old_to_new} (the same chromatogram). The peaks are then matched by their top: an edit never
#' moves the top of a peak it keeps, so a peak keeps its top from one set of edits to the next, also a part of a split peak and an
#' added peak (which have no number in the unedited result, so the maps alone cannot carry them over).
#'
#' @return The new peak numbers (\code{integer}), \code{NA} for a peak that is gone (deleted or merged into a neighbour) and for
#' numbers that are not peaks. A split peak maps to the part that holds its top.
#'
#' @seealso \code{\link{lcqc_peak_edit}}
#' @export
#'
#' @examples
#' det <- chrom_detect(lcqc::simlc1, plotset = "none")
#' pe <- det$results$Peak_Extents
#' ed <- lcqc_peak_edit(det, data.frame(action = "delete", rt_apex = pe$rt_finmax[2]))
#' lcqc_peak_renumber(1:7, ed)
#' #from one set of edits to the next (here: one more deletion)
#' ed2 <- lcqc_peak_edit(det, data.frame(action = "delete", rt_apex = pe$rt_finmax[c(2, 4)]))
#' lcqc_peak_renumber(1:6, ed, to = ed2)
lcqc_peak_renumber <- function(x, old_to_new, to = NULL) {
  if(!is.numeric(x) && !all(is.na(x))) stop("Argument 'x' must hold peak numbers!")
  x <- as.numeric(x)
  ok <- !is.na(x) & x == round(x) & x >= 1
  out <- rep(NA_integer_, length(x))
  if(!is.null(to)) {
    #(two results of the same detection: the peaks matched by their top index)
    if(!is.list(old_to_new) || is.data.frame(old_to_new)) stop("With 'to', argument 'old_to_new' must be a detection result (edited or not)!")
    a <- .pe_results(old_to_new); b <- .pe_results(to)
    if(!identical(as.numeric(a[["Chromatogram"]][[1]]), as.numeric(b[["Chromatogram"]][[1]])))
      stop("Arguments 'old_to_new' and 'to' must be results of the same chromatogram!")
    fa <- a[["Peak_Extents"]][["ind_finmax"]]; fb <- b[["Peak_Extents"]][["ind_finmax"]]
    k <- ok & x <= length(fa)
    out[k] <- match(fa[x[k]], fb)
    return(out)
  }
  if(is.data.frame(old_to_new)) {
    if(!all(c("old", "new") %in% names(old_to_new))) stop("A map 'old_to_new' must have the columns 'old' and 'new'!")
    m <- old_to_new[!is.na(old_to_new$old), , drop = FALSE]
    out[ok] <- as.integer(m$new[match(x[ok], m$old)])
    return(out)
  }
  if(is.list(old_to_new)) {
    r <- .pe_results(old_to_new)
    map <- r[["Peak_Edits"]][["map"]]
    if(is.null(map)) { np <- nrow(r[["Peak_Extents"]]); out[ok & x <= np] <- as.integer(x[ok & x <= np]); return(out) }
    return(lcqc_peak_renumber(x, map))
  }
  if(!is.numeric(old_to_new)) stop("Argument 'old_to_new' must be an edited result, its map, or a vector of new peak numbers!")
  k <- ok & x <= length(old_to_new)
  out[k] <- as.integer(old_to_new[x[k]])
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: helpers of the editor (compaction, merge rows, cores)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: a merge row for a click on the peak at 'rt_apex' and its fused neighbour on 'side' ("left" or "right"): whichever of the
#two is clicked, the row targets the lower one (by the smoothed signal at the top) with 'how' = the side of the taller one, so the
#taller top survives (4.4). Returns a one-row log.
.peak_edit_merge_row <- function(det, rt_apex, side = c("left", "right")) {
  side <- match.arg(side)
  res <- .pe_results(det)
  ctx <- .pe_ctx(res, NULL)
  pk <- .pe_state(res[["Peak_Extents"]])$pk
  i <- .peak_edit_match(pk, ctx, rt_apex, "exact")
  if(is.na(i)) .pe_stop(.PE_KEYS$no_top, .pe_t(rt_apex, ctx))
  j <- if(side == "left") i - 1 else i + 1
  if(j < 1 || j > nrow(pk)) .pe_stop(.PE_KEYS[[paste0("no_nb_", side)]], .pe_t(ctx$t[pk$ind_finmax[i]], ctx))
  shared <- if(side == "left") pk$ind_ends[i - 1] == pk$ind_starts[i] else pk$ind_ends[i] == pk$ind_starts[i + 1]
  if(!shared) .pe_stop(.PE_KEYS[[paste0("nb_sep_", side)]], .pe_t(ctx$t[pk$ind_finmax[i]], ctx))
  hi_i <- ctx$ssig[pk$ind_finmax[i]]; hi_j <- ctx$ssig[pk$ind_finmax[j]]
  lower_i <- hi_i < hi_j || (hi_i == hi_j && i > j)
  tg <- if(lower_i) i else j
  how <- if(lower_i) side else c(left = "right", right = "left")[[side]]
  lcqc_peak_edits(data.frame(action = "merge", rt_apex = ctx$t[pk$ind_finmax[tg]], how = how, stringsAsFactors = FALSE))
}

#INTERNAL: the part of a result that the edits decide, for comparing two replays (compaction, re-application): $results without
#Peak_Edits, with the information of the base ('base_info') in place of the edit lines and the row names of the tables reset.
#With 'keep_edit = FALSE', it also drops the 'edit' columns (comparing an edited result with its base).
.pe_core <- function(res, base_info, keep_edit = TRUE) {
  r <- .pe_results(res)
  r[["Peak_Edits"]] <- NULL
  r[["information"]] <- base_info
  pe <- r[["Peak_Extents"]]; rownames(pe) <- NULL
  if(!keep_edit) pe[["edit"]] <- NULL
  r[["Peak_Extents"]] <- pe
  tp <- r[["Target_Peaks"]]
  if(!keep_edit && is.list(tp) && is.data.frame(tp[["candidates"]])) { tp[["candidates"]][["edit"]] <- NULL; r[["Target_Peaks"]] <- tp }
  r
}

#INTERNAL: compacts an edit log on Apply (3.1): consecutive 'set' rows on the same limit of the same peak keep only the last (with
#the first one's rt_from), and a 'set' row that leaves its limit where it is is dropped. 'split' and 'add' rows (and every other row)
#are kept. With 'check = TRUE' the compacted log must give the same result as the full one (.pe_core; when the compacted log is
#empty, the full one must give the base's peaks): otherwise the full log is returned and a warning is written to the R console.
#A log that does not replay (the compacted or the full one) is returned as it is (lcqc_peak_edit then gives the refusal); so is a
#log whose blank cannot be found ('blank' as in lcqc_peak_edit: a blank given to the detection as a variable must be passed).
#Returns the log to apply (zero rows: not edited).
.peak_edit_compact <- function(det, log, check = TRUE, blank = "auto") {
  log <- lcqc_peak_edits(log)
  if(nrow(log) == 0) return(log)
  res0 <- .pe_results(det)
  keep <- rep(TRUE, nrow(log)); rt_from <- log$rt_from
  if(nrow(log) > 1) for(k in 2:nrow(log)) {
    p <- k - 1; while(p >= 1 && !keep[p]) p <- p - 1
    if(p >= 1 && log$action[k] == "set" && log$action[p] == "set" && identical(log$limit[k], log$limit[p]) && identical(log$rt_apex[k], log$rt_apex[p])) {
      keep[p] <- FALSE; rt_from[k] <- rt_from[p]
    }
  }
  log$rt_from <- rt_from
  cl <- log[keep, , drop = FALSE]
  ctx <- tryCatch(.pe_ctx(res0, .pe_blank(res0, blank)), error = function(e) NULL)
  if(is.null(ctx)) return(log)
  st <- .pe_state(res0[["Peak_Extents"]]); drop <- rep(FALSE, nrow(cl))
  for(k in seq_len(nrow(cl))) {
    row <- cl[k, , drop = FALSE]
    if(row$action == "set") {
      i <- .peak_edit_match(st$pk, ctx, row$rt_apex, "exact")
      if(!is.na(i)) {
        cur <- if(row$limit == "start") st$pk$ind_starts[i] else st$pk$ind_ends[i]
        if(.pe_idx(ctx, row$rt_to) == cur) { drop[k] <- TRUE; next }
      }
    }
    r <- tryCatch(.pe_apply(st, ctx, row, "exact"), lcqc_peak_edit_error = function(e) NULL)
    if(is.null(r)) return(log)
    st <- r$st
  }
  cl <- cl[!drop, , drop = FALSE]; rownames(cl) <- NULL
  if(!check || nrow(cl) == nrow(log)) return(cl)
  full <- tryCatch(lcqc_peak_edit(det, log, plot = FALSE, blank = blank), lcqc_peak_edit_error = function(e) NULL)
  if(is.null(full)) return(log)
  comp <- if(nrow(cl) > 0) tryCatch(lcqc_peak_edit(det, cl, plot = FALSE, blank = blank), lcqc_peak_edit_error = function(e) NULL)
  same <- if(nrow(cl) == 0) identical(.pe_core(full, res0[["information"]], keep_edit = FALSE), .pe_core(res0, res0[["information"]])) else
    !is.null(comp) && identical(.pe_core(full, res0[["information"]]), .pe_core(comp, res0[["information"]]))
  if(!same) {
    warning("Peak editor: the compacted edit log gives another result than the full log; the full log is kept.", call. = FALSE)
    return(log)
  }
  cl
}
