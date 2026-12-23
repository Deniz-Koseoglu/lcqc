#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#EVALUATIONS IN THE DATABASE (Phase 3, design/phase3_certificates_spec.md 1.3, 2.2-2.4, 4.3 and 7.1): the stored
#evaluation of an analysis against the specifications of a method version (at record time, later, after an amended
#run value or a resolved identification, after acknowledgements), replicate groups with their own evaluation and
#verdict, and the queries of evaluations and specification results.
#
#Evaluations are append-only: every evaluation is a numbered row of 'evaluation' with its identification
#(analysis_ident) and specification rows (analysis_spec_result / replicate_spec_result) and the SHA-256 of those rows
#(results_sha256). The newest is current (analysis.eval_id, replicate_group.eval_id only move forward). The
#identification and the evaluation themselves are the pure functions of R/method_spec.R (lcqc_identify_peaks,
#lcqc_spec_eval, lcqc_spec_verdict), so the app, the headless engine and the database give the same answer.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Helpers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The number shown for a replicate group: G-000034.
.lcqc_g_number <- function(id) ifelse(is.na(id), NA_character_, sprintf("G-%06d", as.integer(id)))

#A JSON array of texts (flags), '[]' when empty.
.lcqc_json_array <- function(x) as.character(jsonlite::toJSON(as.character(x)))

#A stored JSON text read back (NULL when empty or unreadable).
.lcqc_json_read <- function(x, simplify = TRUE) {
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) return(NULL)
  tryCatch(jsonlite::fromJSON(x[1], simplifyVector = simplify), error = function(e) NULL)
}

#The flags of an evaluation as stored (a character vector).
.lcqc_eval_flags_of <- function(json) {
  f <- .lcqc_json_read(json)
  if (is.null(f)) character() else as.character(unlist(f))
}

#Acknowledgements given as a named list or vector (flag -> reason): checked, as a named list of texts. Every reason
#must be filled.
.lcqc_acks_in <- function(acks) {
  if (is.null(acks) || !length(acks)) return(list())
  acks <- as.list(acks)
  nm <- names(acks)
  if (is.null(nm) || any(is.na(nm) | !nzchar(nm))) stop("'acks' must be named by flag.", call. = FALSE)
  if (anyDuplicated(nm)) stop("'acks' names a flag twice.", call. = FALSE)
  out <- lapply(nm, function(k) {
    r <- .lcqc_db_reason(acks[[k]])
    if (is.null(r)) {
      .lcqc_abort("lcqc_db_reason_needed", paste0("Acknowledging the flag ", k, " needs a reason."),
                  code = "acknowledge", flag = k)
    }
    r
  })
  names(out) <- nm
  out
}

#Per-run values given by a caller (lcqc_db_record(), lcqc_db_record_check(), lcqc_db_amend_run_values()), checked
#the same way everywhere (review of WP1, finding 8): a named list; no bp_unit (the unit of the back pressure is the
#method's, conditions$bp_unit); bp a positive number (lcqc_db_rule, code 'number'). na_ok: a bp of NA counts as not
#given and is dropped (the record step), else it is refused (an amendment must give a value). NULL stays NULL.
.lcqc_run_values_in <- function(values, na_ok = FALSE) {
  if (is.null(values)) return(NULL)
  if (!is.list(values) && !is.atomic(values)) stop("'run_values' must be a named list of run values.", call. = FALSE)
  values <- as.list(values)
  if (length(values) && (is.null(names(values)) || any(is.na(names(values)) | !nzchar(names(values))))) {
    stop("'run_values' must be a named list of run values.", call. = FALSE)
  }
  if ("bp_unit" %in% names(values)) {
    stop("The unit of the back pressure is the method's (bp_unit of its conditions); give 'bp' in that unit.",
         call. = FALSE)
  }
  if ("bp" %in% names(values)) {
    given <- values$bp
    if (na_ok && (is.null(given) || !length(given) || (length(given) == 1L && is.na(given)))) {
      values$bp <- NULL
    } else {
      bp <- suppressWarnings(as.numeric(given[1]))
      if (!length(bp) || is.na(bp) || !is.finite(bp) || bp <= 0) {
        .lcqc_abort("lcqc_db_rule", paste0("'", format(given[1]), "' is not a back pressure (a positive number)."),
                    code = "number", field = "bp")
      }
      values$bp <- bp
    }
  }
  values
}

#Acknowledgements must name flags that were raised.
.lcqc_acks_check <- function(acks, flags) {
  bad <- setdiff(names(acks), flags)
  if (length(bad)) {
    .lcqc_abort("lcqc_db_rule", paste0("Only raised flags can be acknowledged (not raised: ", paste(bad, collapse = ", "),
                                       ")."), code = "ack_flag", flags = bad)
  }
  invisible(TRUE)
}

#A replicate group given by id, uid or its number "G-000034" (inside a transaction).
.lcqc_group_ref <- function(con, x) {
  if (is.character(x) && length(x) == 1L && grepl("^G-[0-9]+$", trimws(x))) x <- as.numeric(sub("^G-", "", trimws(x)))
  .lcqc_ref_id(con, x, "replicate_group", "group_id", entity = "replicate group")
}

#The replicate group of an analysis row when it is valid (not invalidated), else NULL.
.lcqc_valid_group <- function(con, group_id) {
  if (is.null(group_id) || !length(group_id) || is.na(group_id)) return(NULL)
  g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(.lcqc_id(group_id)))
  if (!nrow(g) || !is.na(g$invalidated_at)) NULL else g
}

#The stored results of an analysis as a summary for the evaluation: list(peaks, results), from analysis_peak and
#analysis_result.
.lcqc_eval_summary_db <- function(con, aid) {
  list(peaks = DBI::dbGetQuery(con, "SELECT peak_no, peak_name, rt, rt_start, rt_end, height, area, area_pct
                                       FROM analysis_peak WHERE analysis_id = ? ORDER BY peak_no",
                               params = list(.lcqc_id(aid))),
       results = DBI::dbGetQuery(con, "SELECT metric, peak_no, peak2_no, value, value_text FROM analysis_result
                                        WHERE analysis_id = ?", params = list(.lcqc_id(aid))))
}

#The stored identification of an evaluation as lcqc_identify_peaks() returns it (with uid, lineage_uid, seq, name,
#role, peak_no, rt, n_candidates, flag).
.lcqc_eval_ident_db <- function(con, eval_id, analysis_id) {
  DBI::dbGetQuery(con, "SELECT i.peak_id, mp.uid, mp.lineage_uid, mp.seq, mp.name, mp.role, i.peak_no, p.rt,
                               i.n_candidates, i.flag
                          FROM analysis_ident i JOIN method_peak mp ON mp.peak_id = i.peak_id
                          LEFT JOIN analysis_peak p ON p.analysis_id = ? AND p.peak_no = i.peak_no
                         WHERE i.eval_id = ? ORDER BY mp.seq, i.peak_id",
                  params = list(.lcqc_id(analysis_id), .lcqc_id(eval_id)))
}

#The named peaks of the reference analysis of a version (for rt_dev_ref): data.frame(lineage_uid, rt) with
#attr(, "analysis") = its number; from its current evaluation, else identified with the version's own peaks. NULL
#when the version has no reference analysis.
.lcqc_eval_reference <- function(con, def) {
  ref <- def$version$reference_analysis_id
  if (is.null(ref) || is.na(ref) || !any(def$specs$metric == "rt_dev_ref")) return(NULL)
  r <- DBI::dbGetQuery(con, "SELECT lineage_uid, rt FROM v_analysis_peak_named WHERE analysis_id = ? AND rt IS NOT NULL",
                       params = list(ref))
  if (!nrow(r) && nrow(def$peaks)) {
    sm <- .lcqc_eval_summary_db(con, ref)
    id <- lcqc_identify_peaks(sm$peaks, def$peaks, unassigned_max_pct = def$version$unassigned_max_pct)
    r <- data.frame(lineage_uid = id$lineage_uid, rt = id$rt, stringsAsFactors = FALSE)
    r <- r[!is.na(r$rt), , drop = FALSE]
  }
  attr(r, "analysis") <- .lcqc_a_number(ref)
  r
}

#Flags that are not recomputed by an evaluation from the stored results (they came from the run or the batch: an
#identification that differed from the run's, Target Peaks short of peaks, plan flags): kept by a later evaluation
#of the same version, except ident_mismatch after a resolved identification.
.lcqc_eval_carried_flags <- function(prev_flags, same_version, cause) {
  if (!same_version || !length(prev_flags)) return(character())
  base <- sub(":.*$", "", prev_flags)
  recomputed <- base %in% c("missing", "optional_absent", "ambiguous", "contested", "anchor_missing",
                            "unassigned_peak", "no_bp")
  keep <- prev_flags[!recomputed]
  if (identical(cause, "resolve")) keep <- keep[keep != "ident_mismatch"]
  keep
}

#Evaluate a summary (list(peaks, results)) against a version's definition (.lcqc_method_def_con): identification,
#specification results, flags, automatic verdict and results_sha256. run_values: the per-run values (bp, ...);
#bp_unit is always the method's (conditions$bp_unit, bar by default). choice: a resolved identification (method
#peak uid -> peak number). run_ident: the identification of the run (results bundle), compared with this one
#(ident_mismatch). Returns list(ident, results, flags, auto_verdict, run_values, results_sha256).
.lcqc_eval_compute <- function(con, summary, def, run_values = list(), choice = NULL, run_ident = NULL) {
  ident <- lcqc_identify_peaks(summary$peaks, def$peaks, choice = choice,
                               unassigned_max_pct = def$version$unassigned_max_pct)
  rv <- if (is.list(run_values)) run_values else as.list(run_values)
  rv <- rv[!vapply(rv, function(x) is.null(x) || !length(x) || (length(x) == 1L && is.na(x)), logical(1))]
  #the unit is always the method's: a caller's bp_unit would let a bar value from the file be compared with a limit
  #in psi (review of WP1, finding 8)
  rv$bp_unit <- def$conditions$bp_unit %||% "bar"
  res <- lcqc_spec_eval(summary, ident, def$specs, run_values = rv, reference = .lcqc_eval_reference(con, def))
  flags <- attr(res, "flags") %||% character()
  #the record step compares its identification with the run's (2.2): any other peak for a named peak blocks
  if (is.data.frame(run_ident) && nrow(run_ident) && "peak_no" %in% names(run_ident)) {
    key <- if ("uid" %in% names(run_ident) && any(run_ident$uid %in% ident$uid)) "uid" else "lineage_uid"
    if (key %in% names(run_ident)) {
      their <- suppressWarnings(as.integer(run_ident$peak_no[match(ident[[key]], run_ident[[key]])]))
      if (!identical(is.na(their), is.na(ident$peak_no)) || any(their != ident$peak_no, na.rm = TRUE)) {
        flags <- c(flags, "ident_mismatch")
      }
    }
  }
  res$spec_uid <- def$specs$uid[match(res$spec_id, def$specs$spec_id)]
  list(ident = ident, results = res, flags = unique(flags), auto_verdict = lcqc_spec_verdict(res, def$specs),
       run_values = rv, results_sha256 = .lcqc_eval_results_sha256(ident, res))
}

#Write an evaluation with its rows (inside a write). target: list(analysis_id = ) or list(group_id = ). ev: as
#.lcqc_eval_compute() returns it (for a group: ident NULL). Returns list(eval_id, eval_no, uid).
.lcqc_eval_insert <- function(con, ctx, target, version_id, ev, cause, reason = NULL, acks = list(), choice = NULL) {
  key <- names(target)[1]
  tid <- .lcqc_id(target[[1]])
  no <- DBI::dbGetQuery(con, sprintf("SELECT COALESCE(MAX(eval_no), 0) + 1 AS n FROM evaluation WHERE %s = ?", key),
                        params = list(tid))$n
  row <- list(eval_no = as.integer(no), version_id = .lcqc_id(version_id), cause = cause,
              run_values = if (length(ev$run_values)) .lcqc_canonical_json(ev$run_values) else NA_character_,
              ident_choice = if (length(choice)) .lcqc_canonical_json(as.list(choice)) else NA_character_,
              flags = .lcqc_json_array(ev$flags),
              acks = if (length(acks)) .lcqc_canonical_json(acks) else NA_character_,
              reason = .lcqc_chr(reason), auto_verdict = ev$auto_verdict, results_sha256 = ev$results_sha256,
              evaluated_at = ctx$at, evaluated_by = ctx$login, lcqc_version = ctx$lcqc_version %||% .lcqc_version())
  row[[key]] <- tid
  eid <- .lcqc_db_insert(con, "evaluation", row)
  id <- ev$ident
  if (is.data.frame(id) && nrow(id)) {
    DBI::dbExecute(con, "INSERT INTO analysis_ident (eval_id, peak_id, peak_no, n_candidates, flag) VALUES (?, ?, ?, ?, ?)",
                   params = list(rep(eid, nrow(id)), as.numeric(id$peak_id), as.integer(id$peak_no),
                                 as.integer(id$n_candidates), as.character(id$flag)))
  }
  r <- ev$results
  if (is.data.frame(r) && nrow(r)) {
    tab <- if (key == "group_id") "replicate_spec_result" else "analysis_spec_result"
    DBI::dbExecute(con, sprintf("INSERT INTO %s (eval_id, spec_id, value, value_printed, limit_lower, limit_upper, pass,
                                 problem, detail) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)", tab),
                   params = list(rep(eid, nrow(r)), as.numeric(r$spec_id), as.numeric(r$value),
                                 as.character(r$value_printed), as.numeric(r$limit_lower), as.numeric(r$limit_upper),
                                 as.integer(r$pass), as.character(r$problem), as.character(r$detail)))
  }
  uid <- DBI::dbGetQuery(con, "SELECT uid FROM evaluation WHERE eval_id = ?", params = list(eid))$uid
  list(eval_id = eid, eval_no = as.integer(no), uid = uid)
}

#The verdict of an analysis after a new automatic verdict (1.3): a member of a valid group keeps the group's; an
#override stays; an automatic verdict (or none) follows the new automatic one (incomplete -> none); a verdict set
#by hand before (manual, or from before LCQC 1.4.0) stays, as 'auto' when it agrees and as 'override' when not.
#Returns list(verdict, source).
.lcqc_verdict_follow <- function(a, auto, grouped = FALSE) {
  if (grouped) return(list(verdict = a$verdict, source = a$verdict_source))
  autov <- if (isTRUE(auto %in% c("pass", "fail"))) auto else NA_character_
  src <- a$verdict_source
  if (identical(src, "override")) return(list(verdict = a$verdict, source = "override"))
  if (identical(src, "auto") || is.na(a$verdict)) return(list(verdict = autov, source = "auto"))
  if (identical(a$verdict, autov)) list(verdict = a$verdict, source = "auto") else
    list(verdict = a$verdict, source = "override")
}

#Make a new evaluation current for an analysis (inside a write, after .lcqc_eval_insert): eval_id, auto_verdict, the
#verdict by .lcqc_verdict_follow(), manifest version 2, record hash, the event of the cause (and a 'verdict' event
#when the verdict changed), the status of its column(s). Returns the result list of the public functions.
.lcqc_eval_apply <- function(con, ctx, a, ins, ev, cause, reason, version_id) {
  aid <- .lcqc_id(a$analysis_id)
  grouped <- !is.null(.lcqc_valid_group(con, a$group_id)) && identical(a$verdict_source, "group")
  vf <- .lcqc_verdict_follow(a, ev$auto_verdict, grouped)
  vchanged <- !.lcqc_same(a$verdict, vf$verdict)
  DBI::dbExecute(con, "UPDATE analysis SET eval_id = ?, auto_verdict = ?, verdict = ?, verdict_source = ?,
                       verdict_by = ?, verdict_at = ?, manifest_version = 2, updated_at = ?, updated_by = ?,
                       row_version = row_version + 1 WHERE analysis_id = ?",
                 params = list(ins$eval_id, ev$auto_verdict, vf$verdict, vf$source,
                               if (vchanged) (if (is.na(vf$verdict)) NA_character_ else ctx$login) else a$verdict_by,
                               if (vchanged) (if (is.na(vf$verdict)) NA_character_ else ctx$at) else a$verdict_at,
                               ctx$at, ctx$login, aid))
  rh <- .lcqc_db_record_rehash(con, ctx, aid)
  nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
  action <- if (cause %in% c("evaluate", "amend", "resolve", "acknowledge")) cause else "evaluate"
  .lcqc_db_log(con, ctx, "analysis", aid, action, analysis_id = aid, reason = .lcqc_chr(reason),
               detail = list(eval_id = ins$eval_id, eval_no = ins$eval_no, version_id = .lcqc_id(version_id),
                             cause = cause, auto_verdict = list(nn(a$auto_verdict), ev$auto_verdict),
                             flags = as.list(ev$flags), results_sha256 = ev$results_sha256,
                             verdict_source = list(nn(a$verdict_source), nn(vf$source)),
                             record_sha256 = list(rh$old, rh$new)))
  if (vchanged) {
    .lcqc_db_log(con, ctx, "analysis", aid, "verdict", analysis_id = aid, reason = .lcqc_chr(reason),
                 detail = list(verdict = list(nn(a$verdict), nn(vf$verdict)), verdict_source = nn(vf$source),
                               eval_id = ins$eval_id))
  }
  cols <- unique(stats::na.omit(c(a$column_id, .lcqc_related_columns(con, c(a$retest_of, a$reprocess_of)))))
  st <- lapply(cols, function(cl) .lcqc_db_column_recompute(con, ctx, cl, aid))
  rv <- DBI::dbGetQuery(con, "SELECT a.row_version, c.status FROM analysis a LEFT JOIN lc_column c
                               ON c.column_id = a.column_id WHERE a.analysis_id = ?", params = list(aid))
  list(analysis_id = aid, eval_id = ins$eval_id, eval_no = ins$eval_no, auto_verdict = ev$auto_verdict,
       verdict = vf$verdict, verdict_source = vf$source, flags = ev$flags, row_version = rv$row_version,
       column_status = rv$status, attention = any(vapply(st, function(s) isTRUE(s$attention), logical(1))))
}

#A new evaluation of an analysis from its stored results (inside a write): the core of lcqc_db_evaluate(),
#lcqc_db_amend_run_values() and lcqc_db_resolve_ident(). version_id NULL: the version of the current evaluation, else
#the analysis's method version. run_values / choice are merged into those of the current evaluation (the choice only
#within the same version). Acknowledgements of flags still raised are kept.
#A member of a valid replicate group is refused (code 'grouped'): the group's statistics and evaluation are frozen on
#the members' evaluations as they were when it was formed, so a new member evaluation (another back pressure, a
#resolved peak, another version) would leave the group deciding on stale inputs. Invalidate the group, correct the
#member, and form the group again (review of WP1, finding 1).
.lcqc_db_reevaluate <- function(con, ctx, id, version_id = NULL, cause, reason = NULL, run_values = NULL,
                                choice = NULL) {
  aid <- .lcqc_a_ref(con, id)
  a <- .lcqc_analysis_row(con, aid)
  if (!is.na(a$invalidated_at)) {
    .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: it cannot be evaluated.", code = "invalidated")
  }
  g <- .lcqc_valid_group(con, a$group_id)
  if (!is.null(g)) {
    .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id), ", whose ",
                                       "statistics and evaluation are frozen: invalidate the group, correct the ",
                                       "analysis, and form the group again."),
                code = "grouped", group_id = g$group_id)
  }
  prev <- if (is.na(a$eval_id)) NULL else
    DBI::dbGetQuery(con, "SELECT * FROM evaluation WHERE eval_id = ?", params = list(a$eval_id))
  vid <- if (!is.null(version_id)) .lcqc_version_ref(con, version_id) else if (!is.null(prev)) .lcqc_id(prev$version_id)
         else if (!is.na(a$method_version_id)) .lcqc_id(a$method_version_id) else NA
  if (is.na(vid)) {
    .lcqc_abort("lcqc_db_rule", "The analysis is linked to no method version: give the version to evaluate against.",
                code = "no_version")
  }
  def <- .lcqc_method_def_con(con, vid)
  if (identical(def$version$status, "draft")) {
    .lcqc_abort("lcqc_db_rule", "A draft method version can still change: approve it before evaluating against it.",
                code = "version_draft", version_id = vid)
  }
  if (!nrow(def$specs)) {
    .lcqc_abort("lcqc_db_rule", "The method version has no specifications to evaluate.", code = "no_specs",
                version_id = vid)
  }
  same <- !is.null(prev) && identical(.lcqc_id(prev$version_id), vid)
  rv <- if (!is.null(prev)) .lcqc_json_read(prev$run_values, simplify = FALSE) else NULL
  rv <- if (is.list(rv)) rv else list()
  if (!same) rv$bp_unit <- NULL
  for (k in names(run_values)) rv[[k]] <- run_values[[k]]
  ch <- if (same) .lcqc_json_read(prev$ident_choice, simplify = FALSE) else NULL
  ch <- if (is.list(ch)) ch else list()
  for (k in names(choice)) ch[[k]] <- choice[[k]]
  ev <- .lcqc_eval_compute(con, .lcqc_eval_summary_db(con, aid), def, rv, if (length(ch)) ch else NULL)
  if (!is.null(prev)) {
    pf <- .lcqc_eval_flags_of(prev$flags)
    ev$flags <- unique(c(ev$flags, .lcqc_eval_carried_flags(pf, same, cause)))
  }
  acks <- if (!is.null(prev)) .lcqc_json_read(prev$acks, simplify = FALSE) else NULL
  acks <- if (is.list(acks)) acks[intersect(names(acks), ev$flags)] else list()
  ins <- .lcqc_eval_insert(con, ctx, list(analysis_id = aid), vid, ev, cause, reason, acks, if (length(ch)) ch)
  .lcqc_eval_apply(con, ctx, a, ins, ev, cause, reason, vid)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Evaluations of an analysis (2.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Evaluate a saved analysis against the specifications of a method version
#'
#' @description \code{lcqc_db_evaluate()} evaluates an analysis from its stored results (peaks and results) against
#' a method version: an analysis saved before LCQC 1.4.0, one without a version link, or one to be checked against a
#' newer version. \code{lcqc_db_amend_run_values()} evaluates it again with a per-run value given late (the back
#' pressure, for example). \code{lcqc_db_resolve_ident()} evaluates it again with an ambiguous peak resolved by hand.
#' Each writes a new, numbered evaluation that becomes the current one; nothing earlier is changed.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param id The analysis (\code{analysis_id}, uid or its number \code{"A-000124"}).
#' @param version The method version to evaluate against (id or uid). \code{NULL}: the version of the current
#' evaluation, else the analysis's method version.
#' @param reason The reason. Needed by \code{lcqc_db_evaluate()} when the analysis already has a verdict, and always
#' by \code{lcqc_db_amend_run_values()} and \code{lcqc_db_resolve_ident()} (\code{lcqc_db_reason_needed}).
#' @param values The per-run values, a named \code{list}: \code{bp} (the back pressure, a positive number in the
#' method's unit) and any other value the evaluation reads. They are merged into the run values of the current
#' evaluation.
#' @param choice The resolved identification: a named \code{list} (or vector), method peak uid -> detected peak
#' number. Only peaks of the analysis's own peak table can be chosen (\code{lcqc_ident_choice} otherwise). It is
#' merged into the choices made before under the same version.
#'
#' @return Invisibly, a \code{list} with \code{analysis_id}, \code{eval_id}, \code{eval_no}, \code{auto_verdict}
#' (\code{"pass"}, \code{"fail"} or \code{"incomplete"}), \code{verdict} and \code{verdict_source} afterwards,
#' \code{flags}, \code{row_version}, \code{column_status} and \code{attention} (\code{TRUE} when a shipped or
#' returned column's release basis changed).
#'
#' @details The identification and the specification results are computed by \code{\link{lcqc_identify_peaks}} and
#' \code{\link{lcqc_spec_eval}} from \code{analysis_peak} and \code{analysis_result}; the vendor's peak names and the
#' results digest of the analysis do not change (the names of the method's peaks are read through
#' \code{v_analysis_peak_named}). The evaluation keeps the run values, the choices and the acknowledgements of flags
#' that are still raised, and stores the SHA-256 of its rows; the analysis moves to record manifest version 2.
#'
#' The verdict: when it came from the automatic verdict (or there was none), it follows the new automatic verdict
#' (\code{"incomplete"} leaves it undecided) and a \code{verdict} event is written; an overridden verdict stays (the
#' new automatic verdict is shown next to it); a verdict set by hand before LCQC 1.4.0 stays, marked \code{"auto"}
#' when it agrees and \code{"override"} when it does not. The column's status is recomputed.
#'
#' Refused: an invalidated analysis; a draft method version (it can still change) or one without specifications
#' (\code{lcqc_db_rule}, codes \code{"version_draft"}, \code{"no_specs"}); an analysis without a version link and no
#' \code{version} (\code{"no_version"}); \code{lcqc_db_amend_run_values()} and \code{lcqc_db_resolve_ident()} on an
#' analysis never evaluated (\code{"not_evaluated"}); all three on a member of a valid replicate group
#' (\code{"grouped"}: the group's statistics and evaluation are frozen on its members' evaluations; invalidate the
#' group, correct the analysis, and form the group again).
#'
#' @seealso \code{\link{lcqc_db_evaluations}}, \code{\link{lcqc_db_spec_results}}, \code{\link{lcqc_db_record}}
#' @export
lcqc_db_evaluate <- function(db, id, version = NULL, reason = NULL) {
  .lcqc_need_db()
  out <- lcqc_db_write(db, function(con, ctx) {
    a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
    if (!is.na(a$verdict)) .lcqc_need_reason(reason, "evaluate", "Evaluating an analysis that has a verdict needs a reason.")
    .lcqc_db_reevaluate(con, ctx, a$analysis_id, version, "evaluate", reason)
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_evaluate
#' @export
lcqc_db_amend_run_values <- function(db, id, values, reason) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_need_reason(reason, "amend", "Amending a run value needs a reason.")
  values <- as.list(values)
  if (!length(values) || is.null(names(values)) || any(!nzchar(names(values)))) {
    stop("'values' must be a named list of run values.", call. = FALSE)
  }
  values <- .lcqc_run_values_in(values)
  out <- lcqc_db_write(db, function(con, ctx) {
    a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
    if (is.na(a$eval_id)) {
      .lcqc_abort("lcqc_db_rule", "The analysis has no evaluation yet: evaluate it first.", code = "not_evaluated")
    }
    .lcqc_db_reevaluate(con, ctx, a$analysis_id, NULL, "amend", reason, run_values = values)
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_evaluate
#' @export
lcqc_db_resolve_ident <- function(db, id, choice, reason) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_need_reason(reason, "resolve", "Resolving an identification needs a reason.")
  if (missing(choice) || is.null(choice) || !length(choice)) stop("'choice' must name the peaks chosen.", call. = FALSE)
  choice <- as.list(choice)
  if (is.null(names(choice)) || any(!nzchar(names(choice)))) {
    .lcqc_abort("lcqc_ident_choice", "The choice must be named by method peak uid.")
  }
  out <- lcqc_db_write(db, function(con, ctx) {
    a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
    if (is.na(a$eval_id)) {
      .lcqc_abort("lcqc_db_rule", "The analysis has no evaluation yet: evaluate it first.", code = "not_evaluated")
    }
    #a member of a valid replicate group is refused by .lcqc_db_reevaluate() (code 'grouped')
    .lcqc_db_reevaluate(con, ctx, a$analysis_id, NULL, "resolve", reason, choice = choice)
  }, reason = reason)
  invisible(out)
}

#' @title Acknowledge the flags of an evaluation
#'
#' @description Records acknowledgements (a reason per flag) of flags raised by the current evaluation of an
#' analysis or a replicate group, outside a batch review and outside a certificate request; a blocking flag must be
#' acknowledged before a certificate can be requested.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param eval_id The evaluation (\code{eval_id} or uid); it must be the current evaluation of its analysis or group.
#' @param flags The flags acknowledged, as the evaluation stores them (e.g. \code{"ambiguous:naphthalene"},
#' \code{"unassigned_peak"}).
#' @param reasons The reasons, one per flag (or one for all).
#'
#' @return Invisibly, a \code{list} with \code{eval_id} (the new current evaluation), \code{eval_no}, \code{acks}
#' (every acknowledgement it holds: flag -> reason) and \code{analysis_id} or \code{group_id}.
#'
#' @details Evaluations are never changed, so the acknowledgements are recorded as a new evaluation (cause
#' \code{"acknowledge"}) with the same identification, specification results, flags, automatic verdict and
#' \code{results_sha256} as the current one, and its acknowledgements plus the new ones; it becomes the current
#' evaluation (the record hash follows) and an \code{acknowledge} event is written. Only raised flags can be
#' acknowledged (\code{lcqc_db_rule}, code \code{"ack_flag"}); an evaluation that is no longer current is refused
#' (code \code{"not_current"}), and so is one of an invalidated analysis or group (code \code{"invalidated"}). An
#' acknowledgement made earlier for the same flag is replaced.
#'
#' @seealso \code{\link{lcqc_flags}}, \code{\link{lcqc_db_evaluations}}
#' @export
lcqc_db_acknowledge <- function(db, eval_id, flags, reasons) {
  .lcqc_need_db()
  flags <- as.character(flags)
  if (!length(flags) || anyNA(flags)) stop("'flags' must name the flags acknowledged.", call. = FALSE)
  if (missing(reasons)) reasons <- NULL
  reasons <- rep_len(as.list(reasons %||% list(NULL)), length(flags))
  names(reasons) <- flags
  new_acks <- .lcqc_acks_in(reasons)
  out <- lcqc_db_write(db, function(con, ctx) {
    eid <- .lcqc_ref_id(con, eval_id, "evaluation", "eval_id", entity = "evaluation")
    e <- DBI::dbGetQuery(con, "SELECT * FROM evaluation WHERE eval_id = ?", params = list(eid))
    is_group <- !is.na(e$group_id)
    owner <- if (is_group) DBI::dbGetQuery(con, "SELECT eval_id, invalidated_at FROM replicate_group WHERE group_id = ?",
                                           params = list(e$group_id))
             else DBI::dbGetQuery(con, "SELECT eval_id, invalidated_at FROM analysis WHERE analysis_id = ?",
                                  params = list(e$analysis_id))
    cur <- owner$eval_id
    #no further change is accepted on an invalidated analysis or group (Phase 2 rule; review of WP1, finding 3)
    if (!is.na(owner$invalidated_at)) {
      .lcqc_abort("lcqc_db_rule", paste0("The ", if (is_group) "replicate group" else "analysis", " is invalidated: ",
                                         "its flags cannot be acknowledged."), code = "invalidated", eval_id = eid)
    }
    if (!isTRUE(as.numeric(cur) == as.numeric(eid))) {
      .lcqc_abort("lcqc_db_rule", "This evaluation is no longer the current one: acknowledge the flags of the current one.",
                  code = "not_current", eval_id = eid)
    }
    fl <- .lcqc_eval_flags_of(e$flags)
    .lcqc_acks_check(new_acks, fl)
    acks <- .lcqc_json_read(e$acks, simplify = FALSE)
    acks <- if (is.list(acks)) acks else list()
    for (k in names(new_acks)) acks[[k]] <- new_acks[[k]]
    reason <- .lcqc_reason_text(new_acks)
    no <- DBI::dbGetQuery(con, sprintf("SELECT COALESCE(MAX(eval_no), 0) + 1 AS n FROM evaluation WHERE %s = ?",
                                       if (is_group) "group_id" else "analysis_id"),
                          params = list(if (is_group) e$group_id else e$analysis_id))$n
    #the same results, flags and verdict; the acknowledgements added
    row <- list(analysis_id = e$analysis_id, group_id = e$group_id, eval_no = as.integer(no), version_id = e$version_id,
                cause = "acknowledge", run_values = e$run_values, ident_choice = e$ident_choice, flags = e$flags,
                acks = .lcqc_canonical_json(acks), reason = reason, auto_verdict = e$auto_verdict,
                results_sha256 = e$results_sha256, evaluated_at = ctx$at, evaluated_by = ctx$login,
                lcqc_version = ctx$lcqc_version %||% .lcqc_version())
    nid <- .lcqc_db_insert(con, "evaluation", row)
    DBI::dbExecute(con, "INSERT INTO analysis_ident (eval_id, peak_id, peak_no, n_candidates, flag)
                         SELECT ?, peak_id, peak_no, n_candidates, flag FROM analysis_ident WHERE eval_id = ?",
                   params = list(nid, eid))
    tab <- if (is_group) "replicate_spec_result" else "analysis_spec_result"
    DBI::dbExecute(con, sprintf("INSERT INTO %1$s (eval_id, spec_id, value, value_printed, limit_lower, limit_upper,
                                 pass, problem, detail) SELECT ?, spec_id, value, value_printed, limit_lower,
                                 limit_upper, pass, problem, detail FROM %1$s WHERE eval_id = ?", tab),
                   params = list(nid, eid))
    detail <- list(eval_id = nid, eval_no = as.integer(no), acknowledged = new_acks)
    if (is_group) {
      DBI::dbExecute(con, "UPDATE replicate_group SET eval_id = ?, updated_at = ?, updated_by = ?,
                           row_version = row_version + 1 WHERE group_id = ?", params = list(nid, ctx$at, ctx$login,
                                                                                         e$group_id))
      rh <- .lcqc_db_group_rehash(con, ctx, e$group_id)
      detail$record_sha256 <- list(rh$old, rh$new)
      .lcqc_db_log(con, ctx, "replicate_group", e$group_id, "acknowledge", reason = reason, detail = detail)
    } else {
      DBI::dbExecute(con, "UPDATE analysis SET eval_id = ?, manifest_version = 2, updated_at = ?, updated_by = ?,
                           row_version = row_version + 1 WHERE analysis_id = ?",
                     params = list(nid, ctx$at, ctx$login, e$analysis_id))
      rh <- .lcqc_db_record_rehash(con, ctx, e$analysis_id)
      detail$record_sha256 <- list(rh$old, rh$new)
      .lcqc_db_log(con, ctx, "analysis", e$analysis_id, "acknowledge", analysis_id = e$analysis_id, reason = reason,
                   detail = detail)
    }
    c(list(eval_id = nid, eval_no = as.integer(no), acks = acks),
      if (is_group) list(group_id = .lcqc_id(e$group_id)) else list(analysis_id = .lcqc_id(e$analysis_id)))
  })
  invisible(out)
}

#' @title Evaluations and specification results of analyses
#'
#' @description \code{lcqc_db_evaluations()} lists every evaluation of an analysis or a replicate group, the newest
#' last. \code{lcqc_db_spec_results()} gives the specification results of analyses as one long table, for the
#' Analyses page, exports and trends.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param id An analysis (\code{analysis_id}, uid or \code{"A-000124"}) or a replicate group (\code{"G-000034"} or
#' its uid).
#' @param ids Analyses (\code{analysis_id} values or uids).
#' @param current \code{TRUE} (default): the current evaluation of each analysis only; \code{FALSE}: every
#' evaluation.
#'
#' @return \code{lcqc_db_evaluations()}: a \code{data.frame}, one row per evaluation with \code{eval_id}, \code{uid},
#' \code{analysis_id}, \code{group_id}, \code{eval_no}, \code{cause}, \code{reason}, \code{version_id},
#' \code{method_name}, \code{version_no}, \code{auto_verdict}, \code{flags}, \code{acks}, \code{run_values},
#' \code{ident_choice} (the stored JSON texts), \code{results_sha256}, \code{evaluated_at}, \code{evaluated_by},
#' \code{lcqc_version} and \code{current}. \code{lcqc_db_spec_results()}: a \code{data.frame}, one row per analysis,
#' evaluation and specification: \code{analysis_id}, \code{a_number}, \code{eval_id}, \code{eval_no}, \code{cause},
#' \code{auto_verdict}, \code{current}, \code{spec_id}, \code{spec_uid}, \code{seq}, \code{metric}, \code{scope},
#' \code{peak}, \code{peak_lineage}, \code{peak2}, \code{peak2_lineage}, \code{lower}, \code{upper},
#' \code{lower_incl}, \code{upper_incl}, \code{decimals}, \code{limit_rule}, \code{unit}, \code{severity},
#' \code{value}, \code{value_printed}, \code{limit_lower}, \code{limit_upper}, \code{pass}, \code{problem} and
#' \code{detail}.
#'
#' @seealso \code{\link{lcqc_db_evaluate}}, \code{\link{lcqc_db_group_save}}
#' @export
lcqc_db_evaluations <- function(db, id) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    grp <- is.character(id) && length(id) == 1L &&
      (grepl("^G-[0-9]+$", trimws(id)) ||
         nrow(DBI::dbGetQuery(con, "SELECT 1 FROM replicate_group WHERE uid = ?", params = list(tolower(trimws(id))))) > 0)
    if (grp) {
      tid <- .lcqc_group_ref(con, id)
      cur <- DBI::dbGetQuery(con, "SELECT eval_id FROM replicate_group WHERE group_id = ?", params = list(tid))$eval_id
      key <- "group_id"
    } else {
      tid <- .lcqc_a_ref(con, id)
      cur <- DBI::dbGetQuery(con, "SELECT eval_id FROM analysis WHERE analysis_id = ?", params = list(tid))$eval_id
      key <- "analysis_id"
    }
    out <- DBI::dbGetQuery(con, sprintf("SELECT e.eval_id, e.uid, e.analysis_id, e.group_id, e.eval_no, e.cause,
                                                e.reason, e.version_id, m.name AS method_name, v.version_no,
                                                e.auto_verdict, e.flags, e.acks, e.run_values, e.ident_choice,
                                                e.results_sha256, e.evaluated_at, e.evaluated_by, e.lcqc_version
                                           FROM evaluation e JOIN method_version v ON v.version_id = e.version_id
                                           JOIN test_method m ON m.method_id = v.method_id
                                          WHERE e.%s = ? ORDER BY e.eval_no", key), params = list(tid))
    out$current <- !is.na(cur) & out$eval_id == cur
    out
  })
}

#' @rdname lcqc_db_evaluations
#' @export
lcqc_db_spec_results <- function(db, ids, current = TRUE) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    aids <- vapply(as.list(ids), function(x) as.numeric(.lcqc_a_ref(con, x)), numeric(1))
    out <- DBI::dbGetQuery(con, paste0("
      SELECT a.analysis_id, e.eval_id, e.eval_no, e.cause, e.auto_verdict, (e.eval_id = a.eval_id) AS current,
             s.spec_id, s.uid AS spec_uid, s.seq, s.metric, s.scope, p1.name AS peak, p1.lineage_uid AS peak_lineage,
             p2.name AS peak2, p2.lineage_uid AS peak2_lineage, s.lower, s.upper, s.lower_incl, s.upper_incl,
             s.decimals, s.limit_rule, s.unit, s.severity, r.value, r.value_printed, r.limit_lower, r.limit_upper,
             r.pass, r.problem, r.detail
        FROM analysis a
        JOIN evaluation e ON e.analysis_id = a.analysis_id
        JOIN analysis_spec_result r ON r.eval_id = e.eval_id
        JOIN method_spec s ON s.spec_id = r.spec_id
        LEFT JOIN method_peak p1 ON p1.peak_id = s.peak_id
        LEFT JOIN method_peak p2 ON p2.peak_id = s.peak2_id
       WHERE a.analysis_id IN (", .lcqc_id_list(aids), ")", if (isTRUE(current)) " AND e.eval_id = a.eval_id", "
       ORDER BY a.analysis_id, e.eval_no, s.seq"))
    out$current <- as.logical(out$current)
    out <- cbind(out[, 1, drop = FALSE], a_number = .lcqc_a_number(out$analysis_id), out[, -1, drop = FALSE],
                 stringsAsFactors = FALSE)
    out
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Replicate groups (2.4, 1.3, critique F8)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Set the verdict of the members of a group (inside a write): verdict and source of each valid member, manifest
#version 2, record hash, a 'verdict' event when it changed. Returns the member ids changed.
.lcqc_group_members_verdict <- function(con, ctx, gid, verdict, source, reason, skip = NULL) {
  m <- DBI::dbGetQuery(con, "SELECT * FROM analysis WHERE group_id = ? AND invalidated_at IS NULL ORDER BY analysis_id",
                       params = list(.lcqc_id(gid)))
  changed <- integer()
  nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
  for (i in seq_len(nrow(m))) {
    a <- m[i, ]
    if (!is.null(skip) && a$analysis_id %in% skip) next
    v <- if (is.function(verdict)) verdict(a) else verdict
    s <- if (is.function(source)) source(a, v) else source
    if (.lcqc_same(a$verdict, v) && .lcqc_same(a$verdict_source, s)) next
    vch <- !.lcqc_same(a$verdict, v)
    DBI::dbExecute(con, "UPDATE analysis SET verdict = ?, verdict_source = ?, verdict_by = ?, verdict_at = ?,
                         manifest_version = 2, updated_at = ?, updated_by = ?, row_version = row_version + 1
                         WHERE analysis_id = ?",
                   params = list(v, s, if (vch) (if (is.na(v)) NA_character_ else ctx$login) else a$verdict_by,
                                 if (vch) (if (is.na(v)) NA_character_ else ctx$at) else a$verdict_at,
                                 ctx$at, ctx$login, a$analysis_id))
    rh <- .lcqc_db_record_rehash(con, ctx, a$analysis_id)
    .lcqc_db_log(con, ctx, "analysis", a$analysis_id, "verdict", analysis_id = a$analysis_id, reason = .lcqc_chr(reason),
                 detail = list(verdict = list(nn(a$verdict), nn(v)), verdict_source = list(nn(a$verdict_source), nn(s)),
                               group_id = .lcqc_id(gid), record_sha256 = list(rh$old, rh$new)))
    changed <- c(changed, as.integer(a$analysis_id))
  }
  changed
}

#Invalidate a replicate group (inside a write): the group is marked invalidated with the reason, its record hash
#recomputed, and every valid member other than 'skip' goes back to its own automatic verdict (pass/fail, else none;
#source 'auto'). Returns the column ids to recompute.
.lcqc_group_invalidate_con <- function(con, ctx, gid, reason, skip = NULL) {
  gid <- .lcqc_id(gid)
  g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
  DBI::dbExecute(con, "UPDATE replicate_group SET invalidated_at = ?, invalidated_by = ?, invalid_reason = ?,
                       updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE group_id = ?",
                 params = list(ctx$at, ctx$login, .lcqc_clean_text(reason), ctx$at, ctx$login, gid))
  rh <- .lcqc_db_group_rehash(con, ctx, gid)
  .lcqc_db_log(con, ctx, "replicate_group", gid, "invalidate", reason = .lcqc_chr(reason),
               detail = list(invalidated_at = list(NULL, ctx$at), record_sha256 = list(rh$old, rh$new)))
  .lcqc_group_members_verdict(con, ctx, gid,
                              verdict = function(a) if (isTRUE(a$auto_verdict %in% c("pass", "fail"))) a$auto_verdict
                                                    else NA_character_,
                              source = function(a, v) if (is.na(a$auto_verdict)) NA_character_ else "auto",
                              reason = paste0("replicate group ", .lcqc_g_number(gid), " invalidated: ", reason),
                              skip = skip)
  g$column_id
}

#Invalidate one analysis inside a write (the Phase 2 rule plus the group rule of 1.3): returns the columns to
#recompute.
.lcqc_invalidate_con <- function(con, ctx, aid, reason) {
  a <- .lcqc_analysis_row(con, aid)
  if (!is.na(a$invalidated_at)) .lcqc_abort("lcqc_db_rule", "The analysis is already invalidated.", code = "invalidated")
  DBI::dbExecute(con, "UPDATE analysis SET invalidated_at = ?, invalidated_by = ?, invalid_reason = ?, updated_at = ?,
                       updated_by = ?, row_version = row_version + 1 WHERE analysis_id = ?",
                 params = list(ctx$at, ctx$login, .lcqc_clean_text(reason), ctx$at, ctx$login, a$analysis_id))
  g <- .lcqc_valid_group(con, a$group_id)
  if (!is.null(g)) {
    .lcqc_group_invalidate_con(con, ctx, g$group_id,
                               paste0("member ", .lcqc_a_number(a$analysis_id), " invalidated: ", reason),
                               skip = a$analysis_id)
  }
  rh <- .lcqc_db_record_rehash(con, ctx, a$analysis_id)
  .lcqc_db_log(con, ctx, "analysis", a$analysis_id, "invalidate", analysis_id = a$analysis_id, reason = .lcqc_chr(reason),
               detail = list(invalidated_at = list(NULL, ctx$at),
                             group_invalidated = if (!is.null(g)) .lcqc_id(g$group_id),
                             record_sha256 = list(rh$old, rh$new)))
  c(a$column_id, .lcqc_related_columns(con, c(a$retest_of, a$reprocess_of)))
}

#' @title Replicate groups
#'
#' @description \code{lcqc_db_group_save()} forms a replicate group from injections of one column under one method
#' version (the Analyses page; a batch forms its groups itself): the statistics of the named peaks, the group's own
#' evaluation and its verdict, which every member carries. \code{lcqc_db_group_set_verdict()} changes the group's
#' verdict (and every member's). \code{lcqc_db_group_invalidate()} invalidates a group.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param analyses The member analyses (ids, uids or \code{"A-000124"}), at least two.
#' @param invalidate The analyses of the column left out of the group, to be invalidated in the same transaction: a
#' named \code{list} (analysis -> reason) or a \code{data.frame(analysis, reason)}.
#' @param reason The reason; needed when the verdict of a member changes (and for the verdict and the invalidation of
#' a group, see below).
#' @param id The replicate group (id, uid or \code{"G-000034"}).
#' @param verdict \code{"pass"}, \code{"fail"} or \code{NA}.
#'
#' @return Invisibly, a \code{list}: \code{group_id}, \code{eval_id} (\code{lcqc_db_group_save()}), \code{n},
#' \code{auto_verdict}, \code{verdict}, \code{verdict_source}, \code{column_status} and \code{attention}.
#'
#' @details \strong{No selection of injections} (spec 2.4): every current column test of that column evaluated under
#' that version (or linked to it and not evaluated) that is not in a valid group must be in the group or in
#' \code{invalidate}; otherwise \code{lcqc_db_rule} (code \code{"group_incomplete"}, the left-out analyses in
#' \code{$missing}). The members must be valid, current (not superseded by a re-processing) column tests of one
#' column, each of its own injection (no two with the same raw chromatogram), whose current evaluations are of one
#' approved method version and that are in no valid group (codes \code{"group_n"}, \code{"not_current"},
#' \code{"same_injection"}, \code{"group_column"}, \code{"group_version"}, \code{"not_evaluated"}, \code{"grouped"},
#' \code{"invalidated"}).
#'
#' The injection order is the injection time, else the order given. The statistics are
#' \code{\link{lcqc_replicate_stats}} of the members' stored results and identifications, stored as
#' \code{stats_json}; the group's evaluation (cause \code{"group"}) is \code{\link{lcqc_replicate_eval}} with the
#' version's \code{replicate_stat}, the members' run values (back pressure) and the version's reference analysis, and
#' its automatic verdict \code{\link{lcqc_spec_verdict}}. The group's verdict is
#' the automatic one (pass or fail; none when incomplete); every member mirrors it (\code{verdict_source = "group"})
#' while each keeps its own evaluation, so the column's status follows the group. Fewer injections than the version
#' asks for raise the flag \code{replicates_n}. The group's evaluation also raises every flag of its members' current
#' evaluations; a flag that every member raising it has acknowledged is acknowledged for the group with their reasons.
#' While the group is valid, its members cannot be evaluated again, amended, resolved or linked to another column
#' (code \code{"grouped"}).
#'
#' A member's verdict is changed only through the group: \code{lcqc_db_group_set_verdict()} (a reason when a verdict
#' exists; against the automatic verdict it is an override, which always needs a reason).
#' \code{lcqc_db_group_invalidate()} (reason required) and the invalidation of any member
#' (\code{\link{lcqc_db_invalidate}}) invalidate the group: the other members go back to their own automatic verdicts
#' and the column's status is recomputed; a new group can then be formed. Groups are never deleted; their record hash
#' (\code{record_sha256}) is kept with every change.
#'
#' @seealso \code{\link{lcqc_replicate_stats}}, \code{\link{lcqc_db_evaluations}}
#' @export
lcqc_db_group_save <- function(db, analyses, invalidate = list(), reason = NULL) {
  .lcqc_need_db()
  inv <- invalidate
  if (is.data.frame(inv)) inv <- stats::setNames(as.list(inv$reason), as.character(inv$analysis))
  inv <- as.list(inv %||% list())
  if (length(inv) && (is.null(names(inv)) || any(!nzchar(names(inv))))) {
    stop("'invalidate' must be named by analysis (analysis -> reason).", call. = FALSE)
  }
  for (k in names(inv)) .lcqc_need_reason(inv[[k]], "invalidate", paste0("Invalidating ", k, " needs a reason."))
  out <- lcqc_db_write(db, function(con, ctx) {
    aids <- unique(vapply(as.list(analyses), function(x) as.numeric(.lcqc_a_ref(con, x)), numeric(1)))
    if (length(aids) < 2L) {
      .lcqc_abort("lcqc_db_rule", "A replicate group needs at least two injections.", code = "group_n")
    }
    a <- DBI::dbGetQuery(con, paste0("SELECT a.*, e.version_id AS eval_version FROM analysis a
                                       LEFT JOIN evaluation e ON e.eval_id = a.eval_id
                                      WHERE a.analysis_id IN (", .lcqc_id_list(aids), ")"))
    a <- a[match(aids, a$analysis_id), , drop = FALSE]
    num <- .lcqc_a_number(a$analysis_id)
    rule <- function(code, msg, ...) .lcqc_abort("lcqc_db_rule", msg, code = code, ...)
    if (any(!is.na(a$invalidated_at))) rule("invalidated", paste0("Invalidated analyses cannot be grouped: ",
                                                                  paste(num[!is.na(a$invalidated_at)], collapse = ", "), "."))
    #only current analyses (an analysis superseded by a valid re-processing no longer counts), and every member its
    #own injection: two members with the same raw chromatogram would count one injection twice (review of WP1,
    #finding 5)
    cur <- DBI::dbGetQuery(con, paste0("SELECT a.analysis_id FROM analysis a WHERE a.analysis_id IN (",
                                       .lcqc_id_list(aids), ") AND ", .lcqc_sql_current("a")))$analysis_id
    if (!all(aids %in% cur)) {
      rule("not_current", paste0("Superseded by a re-processing, so not current: ",
                                 paste(num[!(aids %in% cur)], collapse = ", "), "."))
    }
    raw <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT analysis_id, sha256 FROM analysis_raw_file
                                         WHERE role = 'chromatogram' AND analysis_id IN (", .lcqc_id_list(aids), ")"))
    dup_sha <- unique(raw$sha256[duplicated(raw$sha256)])
    if (length(dup_sha)) {
      same <- sort(unique(raw$analysis_id[raw$sha256 %in% dup_sha]))
      rule("same_injection", paste0("These analyses are of the same chromatogram (one injection): ",
                                    paste(.lcqc_a_number(same), collapse = ", "), "."),
           analyses = .lcqc_a_number(same))
    }
    if (any(a$purpose != "column_test")) rule("group_column", "Only column tests form a replicate group.")
    if (anyNA(a$column_id) || length(unique(a$column_id)) != 1L) {
      rule("group_column", "The injections of a replicate group belong to one column.")
    }
    if (anyNA(a$eval_id)) rule("not_evaluated", paste0("Not evaluated against a method version: ",
                                                       paste(num[is.na(a$eval_id)], collapse = ", "), "."))
    if (length(unique(a$eval_version)) != 1L) {
      rule("group_version", "The injections of a replicate group are evaluated against one method version.")
    }
    for (i in seq_len(nrow(a))) {
      g <- .lcqc_valid_group(con, a$group_id[i])
      if (!is.null(g)) rule("grouped", paste0(num[i], " is in replicate group ", .lcqc_g_number(g$group_id), "."),
                            group_id = g$group_id)
    }
    col <- .lcqc_id(a$column_id[1])
    vid <- .lcqc_id(a$eval_version[1])
    def <- .lcqc_method_def_con(con, vid)
    #completeness (R4): every current analysis of this column and version that is in no valid group
    others <- DBI::dbGetQuery(con, paste0("
      SELECT a.analysis_id FROM analysis a LEFT JOIN evaluation e ON e.eval_id = a.eval_id
       WHERE a.column_id = ? AND a.purpose = 'column_test' AND ", .lcqc_sql_current("a"), "
         AND (e.version_id = ? OR (a.eval_id IS NULL AND a.method_version_id = ?))
         AND (a.group_id IS NULL OR EXISTS (SELECT 1 FROM replicate_group g WHERE g.group_id = a.group_id
                                              AND g.invalidated_at IS NOT NULL))
         AND a.analysis_id NOT IN (", .lcqc_id_list(aids), ")
       ORDER BY a.analysis_id"), params = list(col, vid, vid))$analysis_id
    inv_ids <- vapply(names(inv), function(x) {
      as.numeric(.lcqc_a_ref(con, if (grepl("^[0-9]+$", x)) as.numeric(x) else x))
    }, numeric(1))
    missing <- setdiff(others, inv_ids)
    if (length(missing)) {
      .lcqc_abort("lcqc_db_rule", paste0("Every injection of the column under this method version belongs in the group ",
                                         "or must be invalidated with a reason: ",
                                         paste(.lcqc_a_number(missing), collapse = ", "), "."),
                  code = "group_incomplete", missing = .lcqc_a_number(missing), missing_id = as.integer(missing))
    }
    extra <- setdiff(inv_ids, others)
    if (length(extra)) {
      rule("group_invalidate", paste0("Only injections left out of the group can be invalidated here: ",
                                      paste(.lcqc_a_number(extra), collapse = ", "), "."))
    }
    cols <- col
    for (k in seq_along(inv_ids)) cols <- c(cols, .lcqc_invalidate_con(con, ctx, inv_ids[k], inv[[k]]))
    #injection order: the injection time, else the order given
    ord <- order(is.na(a$injected_at), a$injected_at, seq_len(nrow(a)))
    a <- a[ord, , drop = FALSE]
    summaries <- lapply(a$analysis_id, function(x) .lcqc_eval_summary_db(con, x))
    idents <- lapply(seq_len(nrow(a)), function(i) .lcqc_eval_ident_db(con, a$eval_id[i], a$analysis_id[i]))
    #each member's current evaluation: its flags, acknowledgements and run values
    mev <- lapply(a$eval_id, function(e) DBI::dbGetQuery(con, "SELECT flags, acks, run_values FROM evaluation
                                                                WHERE eval_id = ?", params = list(e)))
    #the stored identification rows carry no flags, so each member's own flags (identification, unassigned_peak,
    #ident_mismatch, flags carried from its run) are given to lcqc_replicate_eval() as the flags of its
    #identification, and the group's evaluation raises them too (review of WP1, finding 4)
    mflags <- lapply(mev, function(e) .lcqc_eval_flags_of(e$flags))
    for (i in seq_along(idents)) attr(idents[[i]], "flags") <- mflags[[i]]
    #the run values of each member's current evaluation (back pressure, in the method's unit), and the reference
    #analysis of the version
    rvs <- lapply(mev, function(e) {
      x <- .lcqc_json_read(e$run_values, simplify = FALSE)
      x <- if (is.list(x)) x else list()
      x$bp_unit <- def$conditions$bp_unit %||% "bar"
      x
    })
    rev_out <- lcqc_replicate_eval(summaries, idents, def$specs, stat = def$version$replicate_stat, run_values = rvs,
                                   reference = .lcqc_eval_reference(con, def))
    stats <- attr(rev_out, "stats") %||% lcqc_replicate_stats(summaries, idents)
    res <- as.data.frame(rev_out, stringsAsFactors = FALSE)
    attr(res, "flags") <- attr(rev_out, "flags")
    for (k in c("value", "value_printed", "limit_lower", "limit_upper", "pass", "problem", "detail")) {
      if (!k %in% names(res)) res[[k]] <- rep(NA, nrow(res))
    }
    res$spec_uid <- def$specs$uid[match(res$spec_id, def$specs$spec_id)]
    auto <- lcqc_spec_verdict(res, def$specs)
    n <- nrow(a)
    flags <- unique(c(attr(res, "flags"), unlist(mflags), if (n < def$version$replicates) "replicates_n"))
    #a member flag that every member raising it has acknowledged is acknowledged for the group too, with the
    #members' reasons ("A-000124: reason; A-000125: reason"); any other flag is acknowledged on the group itself
    macks <- lapply(mev, function(e) { x <- .lcqc_json_read(e$acks, simplify = FALSE); if (is.list(x)) x else list() })
    gacks <- list()
    for (f in flags) {
      who <- which(vapply(mflags, function(x) f %in% x, logical(1)))
      if (length(who) && all(vapply(who, function(i) !is.null(macks[[i]][[f]]), logical(1)))) {
        gacks[[f]] <- paste(paste0(.lcqc_a_number(a$analysis_id[who]), ": ",
                                   vapply(who, function(i) as.character(macks[[i]][[f]])[1], "")), collapse = "; ")
      }
    }
    ev <- list(ident = NULL, results = res, flags = flags %||% character(), auto_verdict = auto, run_values = list(),
               results_sha256 = .lcqc_eval_results_sha256(NULL, res))
    gv <- if (auto %in% c("pass", "fail")) auto else NA_character_
    if (any(!is.na(a$verdict) & !vapply(a$verdict, .lcqc_same, logical(1), b = gv))) {
      .lcqc_need_reason(reason, "verdict_change", "Forming the group changes the verdict of a member: give a reason.")
    }
    members <- as.character(jsonlite::toJSON(as.character(a$uid)))
    if (is.data.frame(stats)) attr(stats, "values") <- NULL
    stats_json <- if (is.character(stats) && length(stats) == 1L) stats else .lcqc_canonical_json(stats)
    gid <- .lcqc_db_insert(con, "replicate_group", list(
      column_id = col, method_version_id = vid, n = n, members = members, stats_json = stats_json,
      record_sha256 = strrep("0", 64), created_at = ctx$at, created_by = ctx$login))
    ins <- .lcqc_eval_insert(con, ctx, list(group_id = gid), vid, ev, "group", reason, acks = gacks)
    DBI::dbExecute(con, "UPDATE replicate_group SET eval_id = ?, auto_verdict = ?, verdict = ?, verdict_source = 'auto',
                         verdict_by = ?, verdict_at = ? WHERE group_id = ?",
                   params = list(ins$eval_id, auto, gv, if (is.na(gv)) NA_character_ else ctx$login,
                                 if (is.na(gv)) NA_character_ else ctx$at, gid))
    for (i in seq_len(n)) {
      DBI::dbExecute(con, "UPDATE analysis SET group_id = ?, injection_no = ?, manifest_version = 2, updated_at = ?,
                           updated_by = ?, row_version = row_version + 1 WHERE analysis_id = ?",
                     params = list(gid, i, ctx$at, ctx$login, a$analysis_id[i]))
      rh <- .lcqc_db_record_rehash(con, ctx, a$analysis_id[i])
      .lcqc_db_log(con, ctx, "analysis", a$analysis_id[i], "group", analysis_id = a$analysis_id[i],
                   reason = .lcqc_chr(reason), detail = list(group_id = gid, injection_no = i,
                                                             record_sha256 = list(rh$old, rh$new)))
    }
    .lcqc_group_members_verdict(con, ctx, gid, gv, "group", reason)
    rh <- .lcqc_db_group_rehash(con, ctx, gid)
    .lcqc_db_log(con, ctx, "replicate_group", gid, "group", reason = .lcqc_chr(reason),
                 detail = list(column_id = col, method_version_id = vid, n = n, members = as.list(a$uid),
                               eval_id = ins$eval_id, auto_verdict = auto, verdict = if (is.na(gv)) NULL else gv,
                               flags = as.list(flags), invalidated = if (length(inv_ids)) as.list(inv_ids),
                               record_sha256 = list(rh$old, rh$new)))
    st <- lapply(unique(stats::na.omit(cols)), function(cl) .lcqc_db_column_recompute(con, ctx, cl, a$analysis_id[n]))
    list(group_id = gid, eval_id = ins$eval_id, n = n, auto_verdict = auto, verdict = gv, verdict_source = "auto",
         flags = flags, column_status = DBI::dbGetQuery(con, "SELECT status FROM lc_column WHERE column_id = ?",
                                                        params = list(col))$status,
         attention = any(vapply(st, function(s) isTRUE(s$attention), logical(1))))
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_group_save
#' @export
lcqc_db_group_set_verdict <- function(db, id, verdict, reason = NULL) {
  .lcqc_need_db()
  if (is.null(verdict) || !length(verdict) || is.na(verdict)) verdict <- NA_character_ else
    verdict <- match.arg(verdict, lcqc_db_codes()$verdict)
  out <- lcqc_db_write(db, function(con, ctx) {
    gid <- .lcqc_group_ref(con, id)
    g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
    if (!is.na(g$invalidated_at)) {
      .lcqc_abort("lcqc_db_rule", "The replicate group is invalidated: its verdict cannot change.", code = "invalidated")
    }
    res <- function(st = NULL) {
      list(group_id = gid, n = g$n, auto_verdict = g$auto_verdict, verdict = verdict,
           verdict_source = if (is.null(st)) g$verdict_source else st$source,
           column_status = DBI::dbGetQuery(con, "SELECT status FROM lc_column WHERE column_id = ?",
                                           params = list(g$column_id))$status,
           attention = isTRUE(st$attention))
    }
    if (.lcqc_same(g$verdict, verdict)) return(res())
    if (!is.na(g$verdict)) .lcqc_need_reason(reason, "verdict_change", "Changing a verdict needs a reason.")
    autov <- if (isTRUE(g$auto_verdict %in% c("pass", "fail"))) g$auto_verdict else NA_character_
    src <- if (.lcqc_same(verdict, autov)) "auto" else "override"
    if (src == "override") {
      .lcqc_need_reason(reason, "verdict_override", "A verdict against the automatic verdict needs a reason.")
    }
    DBI::dbExecute(con, "UPDATE replicate_group SET verdict = ?, verdict_source = ?, verdict_by = ?, verdict_at = ?,
                         verdict_reason = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                         WHERE group_id = ?",
                   params = list(verdict, src, if (is.na(verdict)) NA_character_ else ctx$login,
                                 if (is.na(verdict)) NA_character_ else ctx$at, .lcqc_chr(.lcqc_db_reason(reason)),
                                 ctx$at, ctx$login, gid))
    .lcqc_group_members_verdict(con, ctx, gid, verdict, "group", reason)
    rh <- .lcqc_db_group_rehash(con, ctx, gid)
    nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
    .lcqc_db_log(con, ctx, "replicate_group", gid, "verdict", reason = .lcqc_chr(.lcqc_db_reason(reason)),
                 detail = list(verdict = list(nn(g$verdict), nn(verdict)), verdict_source = list(nn(g$verdict_source), src),
                               record_sha256 = list(rh$old, rh$new)))
    last <- DBI::dbGetQuery(con, "SELECT MAX(analysis_id) AS id FROM analysis WHERE group_id = ?", params = list(gid))$id
    st <- .lcqc_db_column_recompute(con, ctx, g$column_id, last)
    res(list(source = src, attention = st$attention))
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_group_save
#' @export
lcqc_db_group_invalidate <- function(db, id, reason) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_need_reason(reason, "invalidate", "Invalidating a replicate group needs a reason.")
  out <- lcqc_db_write(db, function(con, ctx) {
    gid <- .lcqc_group_ref(con, id)
    g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
    if (!is.na(g$invalidated_at)) .lcqc_abort("lcqc_db_rule", "The replicate group is already invalidated.",
                                              code = "invalidated")
    col <- .lcqc_group_invalidate_con(con, ctx, gid, reason)
    last <- DBI::dbGetQuery(con, "SELECT MAX(analysis_id) AS id FROM analysis WHERE group_id = ?", params = list(gid))$id
    st <- .lcqc_db_column_recompute(con, ctx, col, last)
    list(group_id = gid, n = g$n, auto_verdict = g$auto_verdict, verdict = g$verdict, verdict_source = g$verdict_source,
         column_status = st$status, attention = isTRUE(st$attention))
  }, reason = reason)
  invisible(out)
}
