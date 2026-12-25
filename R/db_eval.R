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

#TRUE when x names a replicate group ("G-000034" or a group uid) rather than an analysis (inside a transaction).
.lcqc_is_group_ref <- function(con, x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    (grepl("^G-[0-9]+$", trimws(x)) ||
       nrow(DBI::dbGetQuery(con, "SELECT 1 FROM replicate_group WHERE uid = ?", params = list(tolower(trimws(x))))) > 0)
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
  #(the flags of manual peak edits are raised again from the flag detail of the previous evaluation, .lcqc_edit_carry)
  recomputed <- base %in% c("missing", "optional_absent", "ambiguous", "contested", "anchor_missing",
                            "unassigned_peak", "no_bp", "no_release_spec", .lcqc_edit_flags)
  keep <- prev_flags[!recomputed]
  if (identical(cause, "resolve")) keep <- keep[keep != "ident_mismatch"]
  keep
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Manual peak edits and exclusions in an evaluation (PE4, peak editor spec 6.1; WP5 plan C7)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_edit_flags <- c("peak_edit", "peaks_excluded", "peaks_excluded_unclaimed")

#The edits part of a summary (lcqc_analysis_summary() of a file): list(peak_edit = <base detail> or NULL,
#peaks_excluded = list(n, peaks = data.frame(peak_no, rt, area_pct)) or NULL). The base detail of peak_edit:
#n (lcqc_peak_edit_summary()$n_peaks), counts (moved, merged, deleted, joined, separated, split, added), by (the
#logins of the edits), reasons (given at Apply), lines (lcqc_peak_edit_text()), peaks (one row per base peak deleted,
#merged or split and per added peak or new part: old, new, fate, into, area_share, ht_ratio, valley_ratio,
#possible_split, sn_own).
.lcqc_edit_parts <- function(summary) {
  out <- list(peak_edit = NULL, peaks_excluded = NULL)
  pe <- summary$peak_edits
  if (is.list(pe) && is.data.frame(pe$log) && nrow(pe$log)) {
    log <- pe$log
    txt <- function(x) { x <- trimws(as.character(x)); unique(x[!is.na(x) & nzchar(x)]) }
    cnt <- if (is.list(pe$counts)) pe$counts else list()
    ci <- function(k) as.integer(.lcqc_num1(cnt[[k]]) %|na|% 0L)
    peaks <- NULL
    map <- pe$map
    if (is.data.frame(map) && nrow(map) && "fate" %in% names(map)) {
      m <- map[map$fate %in% c("deleted", "merged", "split", "added"), , drop = FALSE]
      if (nrow(m)) {
        g <- function(k) if (k %in% names(m)) suppressWarnings(as.numeric(m[[k]])) else rep(NA_real_, nrow(m))
        ht <- g("ht_ratio")
        va <- g("valley_ratio")
        peaks <- data.frame(old = as.integer(g("old")), new = as.integer(g("new")), fate = as.character(m$fate),
                            into = as.integer(g("into")), area_share = g("area_share"), ht_ratio = ht,
                            valley_ratio = va,
                            possible_split = m$fate == "merged" & ((!is.na(ht) & ht >= .PE_SPLIT_HT) |
                                                                     (!is.na(va) & va >= .PE_SPLIT_VALLEY)),
                            sn_own = g("sn_own"), stringsAsFactors = FALSE)
      }
    }
    n <- ci("n_peaks")
    if (!length(cnt)) n <- nrow(log)
    out$peak_edit <- list(n = n, counts = list(moved = ci("moved"), merged = ci("merged"), deleted = ci("deleted"),
                                               joined = ci("joined"), separated = ci("separated"),
                                               split = ci("split"), added = ci("added")),
                          #(I(): JSON arrays also with one element)
                          by = I(txt(log$by)), reasons = I(txt(log$reason)),
                          lines = I(if ("text" %in% names(log)) as.character(log$text) else character()),
                          peaks = peaks)
  }
  xp <- summary$peaks_excluded
  nx <- .lcqc_num1(summary$meta$n_peaks_excluded)
  if ((is.data.frame(xp) && nrow(xp)) || isTRUE(nx > 0)) {
    out$peaks_excluded <- list(n = as.integer(if (is.data.frame(xp) && nrow(xp)) nrow(xp) else nx),
                               peaks = if (is.data.frame(xp) && nrow(xp)) xp else NULL)
  }
  out
}

#Whether a window of the method version claims a retention time: a named peak identified by retention time whose
#window [lo, hi] holds it, or one identified by relative retention whose anchor was identified (its rt times lo..hi).
.lcqc_window_claims <- function(rt, def, ident, peaks) {
  mp <- def$peaks
  if (!is.data.frame(mp) || !nrow(mp) || is.na(rt)) return(FALSE)
  for (i in seq_len(nrow(mp))) {
    lo <- suppressWarnings(as.numeric(mp$lo[i]))
    hi <- suppressWarnings(as.numeric(mp$hi[i]))
    if (is.na(lo) || is.na(hi)) next
    if (identical(mp$id_by[i], "rrt")) {
      if (!is.data.frame(ident) || is.na(mp$anchor_id[i])) next
      pn <- ident$peak_no[match(mp$anchor_id[i], ident$peak_id)]
      art <- if (length(pn) && !is.na(pn)) peaks$rt[match(pn, peaks$peak_no)] else NA
      if (length(art) && !is.na(art) && rt >= art * lo && rt <= art * hi) return(TRUE)
    } else if (rt >= lo && rt <= hi) {
      return(TRUE)
    }
  }
  FALSE
}

#The flags and the flag detail of the edits (inside .lcqc_eval_compute()): parts as .lcqc_edit_parts() gives them (or
#carried from an earlier evaluation, .lcqc_edit_carry()), auto_verdict the evaluation's (the edited analysis),
#automatic the evaluation of the unedited analysis: list(verdict, failing = data.frame(spec_uid, metric, value_printed,
#limit_lower, limit_upper, problem)), or list(not_available = reason). Returns list(flags, detail) (detail: a list
#keyed by flag, or NULL).
.lcqc_edit_flag_detail <- function(parts, def, ident, peaks, auto_verdict, automatic = NULL) {
  flags <- character()
  detail <- list()
  d <- parts$peak_edit
  if (!is.null(d)) {
    flags <- "peak_edit"
    d$edited_verdict <- auto_verdict
    prior <- isTRUE(d$fail_to_pass_before)
    d$fail_to_pass_before <- NULL
    if (is.list(automatic) && !is.null(automatic$verdict) && !is.na(automatic$verdict)) {
      d$automatic <- list(verdict = automatic$verdict, failing = automatic$failing)
      d$automatic_reason <- NULL
    } else if (is.null(d$automatic) || !is.null(automatic)) {
      d$automatic <- "not_available"
      d$automatic_reason <- if (is.list(automatic)) automatic$not_available %||% "not_run" else "not_run"
    }
    av <- if (is.list(d$automatic)) d$automatic$verdict else NA
    #(sticky: an edit that once turned a fail into a pass keeps saying so after a later evaluation)
    d$fail_to_pass <- prior || (identical(av, "fail") && identical(auto_verdict, "pass"))
    d$with_exclusions <- !is.null(parts$peaks_excluded)
    detail$peak_edit <- d
  }
  x <- parts$peaks_excluded
  if (!is.null(x)) {
    flags <- c(flags, "peaks_excluded")
    mx <- suppressWarnings(as.numeric(def$version$unassigned_max_pct))
    xp <- x$peaks
    if (is.data.frame(xp) && nrow(xp)) {
      xp$claimed <- vapply(seq_len(nrow(xp)), function(i) .lcqc_window_claims(xp$rt[i], def, ident, peaks), logical(1))
      xp$blocking <- !xp$claimed & !is.na(xp$area_pct) & length(mx) == 1L & !is.na(mx) & xp$area_pct >= mx
      if (any(xp$blocking)) flags <- c(flags, "peaks_excluded_unclaimed")
    }
    detail$peaks_excluded <- list(n = x$n, unassigned_max_pct = if (length(mx) && !is.na(mx[1])) mx[1] else NULL,
                                  peaks = xp)
  }
  list(flags = flags, detail = if (length(detail)) detail else NULL)
}

#The edits parts carried from the flag detail of an earlier evaluation (a re-evaluation from the stored results, which
#hold no edit log), or from the analysis row alone (an edited analysis first evaluated after it was saved: counts
#only, the automatic verdict not available). same: the same method version (else the automatic verdict of the earlier
#version is dropped; whether an edit turned a fail into a pass stays).
.lcqc_edit_carry <- function(prev_detail, a, same) {
  d <- .lcqc_json_read(prev_detail, simplify = FALSE)
  out <- list(peak_edit = NULL, peaks_excluded = NULL)
  if (is.list(d$peak_edit)) {
    p <- d$peak_edit
    p$fail_to_pass_before <- isTRUE(p$fail_to_pass)
    p$fail_to_pass <- NULL
    p$edited_verdict <- NULL
    p$with_exclusions <- NULL
    if (!same && is.list(p$automatic)) {
      p$automatic <- "not_available"
      p$automatic_reason <- "other_version"
    }
    out$peak_edit <- p
  } else if (isTRUE(.lcqc_num1(a$n_peaks_edited) > 0)) {
    out$peak_edit <- list(n = as.integer(a$n_peaks_edited), automatic = "not_available",
                          automatic_reason = "not_recorded")
  }
  if (is.list(d$peaks_excluded)) {
    x <- d$peaks_excluded
    pk <- x$peaks
    if (is.list(pk) && length(pk) && !is.data.frame(pk)) {
      pk <- data.frame(peak_no = vapply(pk, function(r) as.integer(.lcqc_num1(r$peak_no)), integer(1)),
                       rt = vapply(pk, function(r) .lcqc_num1(r$rt), numeric(1)),
                       area_pct = vapply(pk, function(r) .lcqc_num1(r$area_pct), numeric(1)))
    }
    out$peaks_excluded <- list(n = as.integer(.lcqc_num1(x$n)), peaks = if (is.data.frame(pk) && nrow(pk)) pk else NULL)
  } else if (isTRUE(.lcqc_num1(a$n_peaks_excluded) > 0)) {
    out$peaks_excluded <- list(n = as.integer(a$n_peaks_excluded), peaks = NULL)
  }
  out
}

#The automatic verdict of the unedited analysis as the flag detail keeps it: the evaluation ev of the unedited
#summary against def. Returns list(verdict, failing).
.lcqc_edit_automatic <- function(ev, def) {
  r <- ev$results
  bad <- if (is.data.frame(r) && nrow(r)) r[!is.na(r$pass) & r$pass == 0L, , drop = FALSE] else NULL
  failing <- NULL
  if (!is.null(bad) && nrow(bad)) {
    failing <- data.frame(spec_uid = as.character(bad$spec_uid),
                          metric = as.character(def$specs$metric[match(bad$spec_id, def$specs$spec_id)]),
                          value_printed = as.character(bad$value_printed), limit_lower = as.numeric(bad$limit_lower),
                          limit_upper = as.numeric(bad$limit_upper), problem = as.character(bad$problem),
                          stringsAsFactors = FALSE)
  }
  list(verdict = ev$auto_verdict, failing = failing)
}

#Two logins are the same person (four-eyes of edits): compared case-insensitively; DOMAIN\user and user are the same
#when one side has no domain.
.lcqc_login_same <- function(a, b) {
  a <- tolower(trimws(as.character(a)))
  b <- tolower(trimws(as.character(b)))
  if (!length(a) || !length(b) || is.na(a) || is.na(b) || !nzchar(a) || !nzchar(b)) return(FALSE)
  if (identical(a, b)) return(TRUE)
  ua <- sub("^.*\\\\", "", a)
  ub <- sub("^.*\\\\", "", b)
  (!grepl("\\", a, fixed = TRUE) || !grepl("\\", b, fixed = TRUE)) && identical(ua, ub)
}

#Four-eyes of manual peak edits (PE Q5): with meta.cert_four_eyes on and an edit that turned a fail into a pass
#(flag_detail$peak_edit$fail_to_pass), the login of an editor may not acknowledge peak_edit. detail: the flag detail
#(JSON text or list). Returns the editor's login that matches 'login', or NULL when the acknowledgement is allowed.
.lcqc_four_eyes_edit_hit <- function(con, detail, login) {
  d <- if (is.character(detail)) .lcqc_json_read(detail, simplify = FALSE) else detail
  pe <- if (is.list(d)) d$peak_edit else NULL
  if (!is.list(pe) || !isTRUE(pe$fail_to_pass)) return(NULL)
  if (!isTRUE(.lcqc_cert_meta(con)$four_eyes)) return(NULL)
  by <- as.character(unlist(pe$by))
  hit <- by[vapply(by, function(x) .lcqc_login_same(x, login), logical(1))]
  if (length(hit)) hit[1] else NULL
}

#Refuse an acknowledgement of peak_edit by an editor under four-eyes (lcqc_db_rule, code four_eyes_edit).
.lcqc_four_eyes_edit_check <- function(con, detail, login) {
  hit <- .lcqc_four_eyes_edit_hit(con, detail, login)
  if (!is.null(hit)) {
    .lcqc_abort("lcqc_db_rule", paste0("The manual peak edits turned a fail into a pass: another person must acknowledge ",
                                       "them (", hit, " edited the peaks)."), code = "four_eyes_edit", login = hit)
  }
  invisible(TRUE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Specification sets applied on the fly (Q11, spec 2.3): a one-off specification of one analysis or one replicate
#group, or the changed set saved as a new method version
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The fields of a specification that a set changed on the fly may change, by type. Metric, scope and peaks identify a
#specification and stay; a specification not in the set is removed from it; a new specification needs a new method
#version made in the method editor.
.lcqc_spec_edit_num <- c("lower", "upper", "rule_b")
.lcqc_spec_edit_int <- c("lower_incl", "upper_incl", "decimals", "on_certificate")
.lcqc_spec_edit_chr <- c("limit_rule", "severity", "unit", "label", "label_ru", "label_tr")
.lcqc_spec_edit_fields <- c(.lcqc_spec_edit_num, .lcqc_spec_edit_int, .lcqc_spec_edit_chr)

#A value of an editable field in its type.
.lcqc_spec_field_as <- function(k, x) {
  if (k %in% .lcqc_spec_edit_num) suppressWarnings(as.numeric(x))
  else if (k %in% .lcqc_spec_edit_int) suppressWarnings(as.integer(x))
  else { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
}

#The canonical JSON of a specification set (rows as .lcqc_method_def_con() reads them, possibly changed): an array in
#seq order, one object per specification with its uid, seq, metric, scope, the uids of its peaks and the editable
#fields. Stored as evaluation.spec_json (the complete set applied) and hashed with the results.
.lcqc_spec_set_json <- function(specs) {
  if (!is.data.frame(specs) || !nrow(specs)) return("[]")
  one <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA else x[1]
  rows <- lapply(order(specs$seq, specs$spec_id), function(i) {
    r <- list(uid = one(as.character(specs$uid[i])), seq = one(as.integer(specs$seq[i])),
              metric = one(as.character(specs$metric[i])), scope = one(as.character(specs$scope[i])),
              peak_uid = one(as.character(specs$peak_uid[i])), peak2_uid = one(as.character(specs$peak2_uid[i])))
    for (k in .lcqc_spec_edit_fields) r[[k]] <- one(.lcqc_spec_field_as(k, specs[[k]][i]))
    r
  })
  .lcqc_canonical_json(rows)
}

#The rows of a stored set (evaluation.spec_json) on the specifications of its version (def_specs, as
#.lcqc_method_def_con() reads them): the version's rows that the set lists, with the set's values of the editable
#fields, in the set's order. NULL / NA json: the version's own specifications.
.lcqc_spec_set_apply <- function(def_specs, json) {
  if (is.null(json) || !length(json) || is.na(json[1]) || !nzchar(json[1])) return(def_specs)
  x <- jsonlite::fromJSON(json[1], simplifyVector = FALSE)
  uid <- vapply(x, function(r) as.character(r$uid %||% NA_character_), character(1))
  i <- match(uid, def_specs$uid)
  if (anyNA(i)) {
    .lcqc_abort("lcqc_db_rule", "A stored specification set names a specification that is not of its method version.",
                code = "spec_set", uids = uid[is.na(i)])
  }
  out <- def_specs[i, , drop = FALSE]
  for (k in .lcqc_spec_edit_fields) {
    v <- lapply(x, function(r) if (is.null(r[[k]]) || !length(r[[k]])) NA else r[[k]][[1]])
    out[[k]] <- .lcqc_spec_field_as(k, unlist(v))
  }
  rownames(out) <- NULL
  out
}

#A specification set given by a caller (lcqc_db_spec_one_off(), lcqc_db_spec_save_version()), checked against the
#specifications of the version (def, .lcqc_method_def_con()): a table like the specs of lcqc_db_method_definition()
#(a data.frame or a list of rows), one row per specification applied, each naming a specification of the version by
#uid (or spec_id). Metric, scope and peaks, when given, must be the specification's; columns not given keep the
#values of base (the rows of the set applied now, .lcqc_spec_set_apply()) for a specification in it, else the
#version's; a specification of the version not in the table is removed. The set is checked by the rules of
#the method editor (.lcqc_def_specs_in(), lcqc_db_rule code "definition") and by the approval checks of spec 2.1 that
#cannot be confirmed. Returns the rows applied (def$specs rows with the changed values).
.lcqc_spec_set_in <- function(def, specs, base = NULL) {
  rule <- function(code, msg, ...) .lcqc_abort("lcqc_db_rule", msg, code = code, ...)
  d <- .lcqc_def_table(specs, "specs")
  vs <- def$specs
  if (!nrow(d)) rule("no_specs", "A specification set needs at least one specification.")
  key <- if ("uid" %in% names(d)) tolower(trimws(as.character(d$uid))) else rep(NA_character_, nrow(d))
  if ("spec_id" %in% names(d)) {
    by_id <- vs$uid[match(suppressWarnings(as.numeric(d$spec_id)), vs$spec_id)]
    key[is.na(key)] <- by_id[is.na(key)]
  }
  i <- match(key, vs$uid)
  if (anyNA(i)) {
    rule("spec_new", paste0("Only the specifications of version ", def$version$version_no, " of ",
                            def$version$method_name, " can be changed here (", sum(is.na(i)), " row(s) name none of ",
                            "them): a new specification needs a new method version, made in the method editor."))
  }
  if (anyDuplicated(i)) rule("definition", "A specification is given twice.", problems = "a specification is given twice")
  m <- vs[i, , drop = FALSE]
  #metric, scope and peaks identify a specification
  low <- function(x) tolower(trimws(as.character(x)))
  bad <- character()
  for (k in c("metric", "scope")) {
    if (k %in% names(d)) {
      g <- as.character(d[[k]])
      w <- !is.na(g) & nzchar(trimws(g)) & low(g) != low(m[[k]])
      if (any(w)) bad <- c(bad, paste0(m$metric[w], " (", k, ")"))
    }
  }
  for (p in c("peak", "peak2")) {
    cols <- intersect(paste0(p, c("", "_uid", "_name", "_id")), names(d))
    if (!length(cols)) next
    g <- as.character(d[[cols[1]]])
    #(an empty cell is not given)
    same <- function(x) { r <- low(g) == low(x); r[is.na(r)] <- FALSE; r }
    ok <- is.na(g) | !nzchar(trimws(g)) | same(m[[paste0(p, "_uid")]]) | same(m[[paste0(p, "_name")]]) |
      same(m[[paste0(p, "_id")]])
    if (any(!ok)) bad <- c(bad, paste0(m$metric[!ok], " (", p, ")"))
  }
  if (length(bad)) {
    rule("spec_identity", paste0("The metric, scope and peaks of a specification cannot change on the fly: ",
                                 paste(unique(bad), collapse = ", "), ". Make a new method version in the method editor."))
  }
  #the values a column left out keeps: those of the set applied now (base) for a specification in it, else the
  #version's (review of the WP1 follow-up, finding 5: editing a one-off again does not undo its earlier changes)
  if (is.data.frame(base) && nrow(base)) {
    j <- match(m$uid, base$uid)
    w <- !is.na(j)
    for (k in .lcqc_spec_edit_fields) m[[k]][w] <- .lcqc_spec_field_as(k, base[[k]][j[w]])
  }
  for (k in intersect(.lcqc_spec_edit_fields, names(d))) m[[k]] <- .lcqc_spec_field_as(k, d[[k]])
  #the rules of the method editor; its defaults (decimals of the limits, inclusive limits, ...) only for values left
  #empty, except the unit (a specification without its own unit keeps none: the metric's is used when printed)
  chk <- data.frame(uid = m$uid, seq = m$seq, metric = m$metric, scope = m$scope, peak = m$peak_uid,
                    peak2 = m$peak2_uid, stringsAsFactors = FALSE)
  for (k in .lcqc_spec_edit_fields) chk[[k]] <- m[[k]]
  chk <- .lcqc_def_specs_in(chk)
  for (k in setdiff(.lcqc_spec_edit_fields, "unit")) {
    w <- is.na(m[[k]]) & !is.na(chk[[k]])
    if (any(w)) m[[k]][w] <- .lcqc_spec_field_as(k, chk[[k]][w])
  }
  #the approval checks of the version that the change could break and that cannot be confirmed (a %RSD rule with too
  #few replicates, for example); those of the version itself were settled when it was approved
  d2 <- def
  d2$specs <- m
  had <- .lcqc_method_problems(def)
  pr <- .lcqc_method_problems(d2)
  pr <- pr[!pr$confirm & !(pr$detail %in% had$detail), , drop = FALSE]
  if (nrow(pr)) {
    .lcqc_abort("lcqc_db_rule", paste0("Specifications: ", paste(pr$detail, collapse = "; "), "."), code = "definition",
                problems = pr$detail)
  }
  m <- m[order(m$seq, m$spec_id), , drop = FALSE]
  rownames(m) <- NULL
  m
}

#What changed from one specification set to another (rows of def$specs): a list for the event detail, one entry per
#specification changed, removed or added back: list(uid, metric, peak, peak2, changes = list(field = list(old, new))),
#or removed = TRUE, or added = TRUE (a row of 'to' not in 'from': a one-off that removed it ends, review of the WP1
#follow-up, finding 7).
.lcqc_spec_set_diff <- function(from, to) {
  nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
  out <- list()
  for (j in which(!(to$uid %in% from$uid))) {
    out <- c(out, list(list(uid = to$uid[j], metric = to$metric[j], peak = nn(to$peak_name[j]),
                            peak2 = nn(to$peak2_name[j]), added = TRUE)))
  }
  for (j in seq_len(nrow(from))) {
    lab <- list(uid = from$uid[j], metric = from$metric[j], peak = nn(from$peak_name[j]), peak2 = nn(from$peak2_name[j]))
    k <- match(from$uid[j], to$uid)
    if (is.na(k)) {
      out <- c(out, list(c(lab, list(removed = TRUE))))
      next
    }
    ch <- list()
    for (f in .lcqc_spec_edit_fields) {
      a <- .lcqc_spec_field_as(f, from[[f]][j])
      b <- .lcqc_spec_field_as(f, to[[f]][k])
      if (!.lcqc_same(a, b)) ch[[f]] <- list(nn(a), nn(b))
    }
    if (length(ch)) out <- c(out, list(c(lab, list(changes = ch))))
  }
  out
}

#Evaluate a summary (list(peaks, results)) against a version's definition (.lcqc_method_def_con): identification,
#specification results, flags, automatic verdict and results_sha256. run_values: the per-run values (bp, ...);
#bp_unit is always the method's (conditions$bp_unit, bar by default). choice: a resolved identification (method
#peak uid -> peak number). run_ident: the identification of the run (results bundle), compared with this one
#(ident_mismatch). spec_json: a specification set applied on the fly (Q11; def$specs are then its rows,
#.lcqc_spec_set_apply()), hashed with the results, or NULL. edits: the manual peak edits and exclusions
#(.lcqc_edit_parts(); NULL: those of the summary). automatic: the automatic verdict of the unedited analysis
#(.lcqc_edit_automatic(), or list(not_available = reason)) for the peak_edit detail. Returns list(ident, results,
#flags, auto_verdict, run_values, spec_json, flag_detail (JSON text or NA), results_sha256).
.lcqc_eval_compute <- function(con, summary, def, run_values = list(), choice = NULL, run_ident = NULL,
                               spec_json = NULL, edits = NULL, automatic = NULL) {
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
  sj <- if (is.null(spec_json) || !length(spec_json) || is.na(spec_json[1])) NA_character_ else spec_json[1]
  av <- lcqc_spec_verdict(res, def$specs)
  #manual peak edits and exclusions (PE4)
  ef <- .lcqc_edit_flag_detail(edits %||% .lcqc_edit_parts(summary), def, ident, summary$peaks, av, automatic)
  flags <- c(flags, ef$flags)
  fd <- if (is.null(ef$detail)) NA_character_ else .lcqc_canonical_json(ef$detail)
  list(ident = ident, results = res, flags = unique(flags), auto_verdict = av, run_values = rv, spec_json = sj,
       flag_detail = fd, results_sha256 = .lcqc_eval_results_sha256(ident, res, sj, fd))
}

#Write an evaluation with its rows (inside a write). target: list(analysis_id = ) or list(group_id = ). ev: as
#.lcqc_eval_compute() returns it (for a group: ident NULL; ev$spec_json: a set applied on the fly, or NA). Returns
#list(eval_id, eval_no, uid).
.lcqc_eval_insert <- function(con, ctx, target, version_id, ev, cause, reason = NULL, acks = list(), choice = NULL) {
  key <- names(target)[1]
  tid <- .lcqc_id(target[[1]])
  no <- DBI::dbGetQuery(con, sprintf("SELECT COALESCE(MAX(eval_no), 0) + 1 AS n FROM evaluation WHERE %s = ?", key),
                        params = list(tid))$n
  row <- list(eval_no = as.integer(no), version_id = .lcqc_id(version_id), cause = cause,
              spec_json = .lcqc_chr(ev$spec_json),
              run_values = if (length(ev$run_values)) .lcqc_canonical_json(ev$run_values) else NA_character_,
              ident_choice = if (length(choice)) .lcqc_canonical_json(as.list(choice)) else NA_character_,
              flags = .lcqc_json_array(ev$flags),
              acks = if (length(acks)) .lcqc_canonical_json(acks) else NA_character_,
              flag_detail = .lcqc_chr(ev$flag_detail),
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
#by hand before (manual, or from before LCQC 1.4.0) stays, as 'auto' when it agrees and as 'override' when not,
#except a 'manual' pass that the evaluation does not confirm: under 1.4.0 a pass is never set by hand against the
#automatic verdict (Q11, override_pass), so it follows the automatic verdict (review of the WP1 follow-up, finding
#1). Only a pass set before LCQC 1.4.0 (verdict_source NULL) is kept as an override. Returns list(verdict, source).
.lcqc_verdict_follow <- function(a, auto, grouped = FALSE) {
  if (grouped) return(list(verdict = a$verdict, source = a$verdict_source))
  autov <- if (isTRUE(auto %in% c("pass", "fail"))) auto else NA_character_
  src <- a$verdict_source
  #(an override pass, which only LCQC before 1.4.0 could set, becomes automatic once an evaluation confirms it, so that
  #a test saved before 1.4.0 can be certified after its run values are completed; review 1 of WP4, finding 6)
  if (identical(src, "override") && identical(a$verdict, "pass") && identical(autov, "pass")) {
    return(list(verdict = "pass", source = "auto"))
  }
  if (identical(src, "override")) return(list(verdict = a$verdict, source = "override"))
  if (identical(src, "auto") || is.na(a$verdict)) return(list(verdict = autov, source = "auto"))
  if (identical(src, "manual") && identical(a$verdict, "pass") && !identical(autov, "pass")) {
    return(list(verdict = autov, source = "auto"))
  }
  if (identical(a$verdict, autov)) list(verdict = a$verdict, source = "auto") else
    list(verdict = a$verdict, source = "override")
}

#A verdict set by hand against the automatic verdict may only reject (Q11, decided 2026-12-23): "pass" against a
#"fail" or "incomplete" evaluation is refused (lcqc_db_rule, code "override_pass"); the specification is changed
#instead (lcqc_db_spec_one_off(), lcqc_db_spec_save_version()) so that the evaluation decides. "fail" against any
#automatic verdict stays allowed with a reason. Verdicts overridden to "pass" before this rule are kept and read.
.lcqc_override_pass_refuse <- function(verdict, auto) {
  if (identical(verdict, "pass") && !identical(auto, "pass")) {
    .lcqc_abort("lcqc_db_rule", paste0("A pass cannot be set by hand against the automatic verdict (", auto, "): ",
                                       "change the specification (a one-off specification, or save it as a new ",
                                       "specification) so that the evaluation decides."),
                code = "override_pass", auto_verdict = auto)
  }
  invisible(TRUE)
}

#Make a new evaluation current for an analysis (inside a write, after .lcqc_eval_insert): eval_id, auto_verdict, the
#verdict by .lcqc_verdict_follow(), manifest version 2, record hash, the event of the cause (and a 'verdict' event
#when the verdict changed), the status of its column(s). Returns the result list of the public functions.
.lcqc_eval_apply <- function(con, ctx, a, ins, ev, cause, reason, version_id, extra = NULL) {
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
  action <- if (cause %in% c("evaluate", "amend", "resolve", "acknowledge", "one_off")) cause else "evaluate"
  .lcqc_db_log(con, ctx, "analysis", aid, action, analysis_id = aid, reason = .lcqc_chr(reason),
               detail = c(list(eval_id = ins$eval_id, eval_no = ins$eval_no, version_id = .lcqc_id(version_id),
                               cause = cause, auto_verdict = list(nn(a$auto_verdict), ev$auto_verdict),
                               flags = as.list(ev$flags), results_sha256 = ev$results_sha256,
                               spec_source = if (is.na(.lcqc_chr(ev$spec_json))) "version" else "one_off",
                               verdict_source = list(nn(a$verdict_source), nn(vf$source)),
                               record_sha256 = list(rh$old, rh$new)), extra))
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
       verdict = vf$verdict, verdict_source = vf$source,
       spec_source = if (is.na(.lcqc_chr(ev$spec_json))) "version" else "one_off", flags = ev$flags,
       row_version = rv$row_version, column_status = rv$status,
       attention = any(vapply(st, function(s) isTRUE(s$attention), logical(1))))
}

#The current evaluation of an analysis row (a one-row data.frame) or NULL, and the version a new evaluation is made
#against: version_id given, else the version of the current evaluation, else the analysis's method version. The
#version must be approved (or retired) and have specifications (codes "no_version", "version_draft", "no_specs").
#Returns list(prev, vid, def).
.lcqc_eval_target <- function(con, a, version_id = NULL) {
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
  list(prev = prev, vid = vid, def = def)
}

#Identification choices made under one version (method peak uid -> peak number) carried to a copy of it (a version
#saved from an analysis by lcqc_db_spec_save_version(), whose peaks are copies with the same windows): the peaks are
#matched by lineage_uid. Returns the choices under the new version (a list, possibly empty).
.lcqc_choice_remap <- function(con, choice, from_vid, to_vid) {
  if (!length(choice)) return(list())
  pk <- DBI::dbGetQuery(con, "SELECT uid, lineage_uid, version_id FROM method_peak WHERE version_id IN (?, ?)",
                        params = list(.lcqc_id(from_vid), .lcqc_id(to_vid)))
  old <- pk[pk$version_id == .lcqc_id(from_vid), , drop = FALSE]
  new <- pk[pk$version_id == .lcqc_id(to_vid), , drop = FALSE]
  uid <- new$uid[match(old$lineage_uid[match(names(choice), old$uid)], new$lineage_uid)]
  keep <- !is.na(uid)
  out <- choice[keep]
  names(out) <- uid[keep]
  out
}

#A new evaluation of an analysis from its stored results (inside a write): the core of lcqc_db_evaluate(),
#lcqc_db_amend_run_values(), lcqc_db_resolve_ident() and lcqc_db_spec_one_off(). version_id NULL: the version of the
#current evaluation, else the analysis's method version. run_values / choice are merged into those of the current
#evaluation (the choice only within the same version). Acknowledgements of flags still raised are kept.
#A member of a valid replicate group is refused (code 'grouped'): the group's statistics and evaluation are frozen on
#the members' evaluations as they were when it was formed, so a new member evaluation (another back pressure, a
#resolved peak, another version) would leave the group deciding on stale inputs. Invalidate the group, correct the
#member, and form the group again (review of WP1, finding 1).
#The specifications (Q11): spec_json given (cause 'one_off') is the set applied; an amendment or a resolved
#identification under the same version keeps the one-off set of the current evaluation; 'evaluate' is always against
#the version's own specifications (it ends a one-off specification).
#in_group = TRUE: a member of a valid group is evaluated again with its identification and run values unchanged
#(lcqc_db_spec_one_off() on a group: only the specifications change, so the group's inputs stay valid).
#copy_of = TRUE: version_id is a copy of the current evaluation's version (lcqc_db_spec_save_version()): the choices
#(by lineage) and the flags of the run are carried as within one version.
.lcqc_db_reevaluate <- function(con, ctx, id, version_id = NULL, cause, reason = NULL, run_values = NULL,
                                choice = NULL, spec_json = NULL, in_group = FALSE, copy_of = FALSE, extra = NULL) {
  aid <- .lcqc_a_ref(con, id)
  a <- .lcqc_analysis_row(con, aid)
  if (!is.na(a$invalidated_at)) {
    .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: it cannot be evaluated.", code = "invalidated")
  }
  g <- .lcqc_valid_group(con, a$group_id)
  if (!is.null(g) && !isTRUE(in_group)) {
    .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id), ", whose ",
                                       "statistics and evaluation are frozen: invalidate the group, correct the ",
                                       "analysis, and form the group again."),
                code = "grouped", group_id = g$group_id)
  }
  x <- .lcqc_reeval_compute(con, a, version_id, cause, run_values, choice, spec_json, copy_of)
  prev <- x$prev
  ev <- x$ev
  ch <- x$choice
  acks <- if (!is.null(prev)) .lcqc_json_read(prev$acks, simplify = FALSE) else NULL
  acks <- if (is.list(acks)) acks[intersect(names(acks), ev$flags)] else list()
  ins <- .lcqc_eval_insert(con, ctx, list(analysis_id = aid), x$vid, ev, cause, reason, acks, if (length(ch)) ch)
  .lcqc_eval_apply(con, ctx, a, ins, ev, cause, reason, x$vid, extra = extra)
}

#The evaluation .lcqc_db_reevaluate() writes, computed without writing (also for lcqc_db_spec_preview()): a the
#analysis row; the other arguments as there. Returns list(prev, vid, def (its specs the set applied), ev, choice).
.lcqc_reeval_compute <- function(con, a, version_id = NULL, cause, run_values = NULL, choice = NULL, spec_json = NULL,
                                 copy_of = FALSE) {
  aid <- .lcqc_id(a$analysis_id)
  tg <- .lcqc_eval_target(con, a, version_id)
  prev <- tg$prev
  vid <- tg$vid
  def <- tg$def
  same <- !is.null(prev) && identical(.lcqc_id(prev$version_id), vid)
  lineage <- same || (isTRUE(copy_of) && !is.null(prev))
  rv <- if (!is.null(prev)) .lcqc_json_read(prev$run_values, simplify = FALSE) else NULL
  rv <- if (is.list(rv)) rv else list()
  if (!same) rv$bp_unit <- NULL
  for (k in names(run_values)) rv[[k]] <- run_values[[k]]
  ch <- if (lineage) .lcqc_json_read(prev$ident_choice, simplify = FALSE) else NULL
  ch <- if (is.list(ch)) ch else list()
  if (!same && length(ch)) ch <- .lcqc_choice_remap(con, ch, prev$version_id, vid)
  for (k in names(choice)) ch[[k]] <- choice[[k]]
  #the specifications applied: a one-off set given, or the one of the current evaluation kept by an amendment or a
  #resolved identification under the same version
  sj <- if (!is.null(spec_json)) spec_json else if (same && cause %in% c("amend", "resolve")) prev$spec_json else NULL
  sj <- .lcqc_chr(sj)
  dd <- def
  if (!is.na(sj)) dd$specs <- .lcqc_spec_set_apply(def$specs, sj)
  #(the stored results hold no edit log: the edits are carried from the previous evaluation's flag detail, PE4)
  ed <- .lcqc_edit_carry(if (!is.null(prev)) prev$flag_detail, a, same)
  ev <- .lcqc_eval_compute(con, .lcqc_eval_summary_db(con, aid), dd, rv, if (length(ch)) ch else NULL, spec_json = sj,
                           edits = ed)
  if (!is.null(prev)) {
    pf <- .lcqc_eval_flags_of(prev$flags)
    ev$flags <- unique(c(ev$flags, .lcqc_eval_carried_flags(pf, lineage, cause)))
  }
  list(prev = prev, vid = vid, def = dd, ev = ev, choice = ch)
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
#' \code{lcqc_db_evaluate()} is always against the version's own specifications (it ends a one-off specification,
#' \code{\link{lcqc_db_spec_one_off}}); an amended run value or a resolved identification under the same version keeps
#' the one-off specification of the current evaluation.
#'
#' The verdict: when it came from the automatic verdict (or there was none), it follows the new automatic verdict
#' (\code{"incomplete"} leaves it undecided) and a \code{verdict} event is written; an overridden verdict stays (the
#' new automatic verdict is shown next to it); a verdict set by hand before LCQC 1.4.0 stays, marked \code{"auto"}
#' when it agrees and \code{"override"} when it does not. A verdict set by hand on an analysis without an evaluation
#' (\code{"manual"}) stays the same way, except a \code{"pass"} the new evaluation does not confirm: a pass is never
#' set by hand against the automatic verdict (Q11), so it follows the automatic verdict (\code{"fail"}, or undecided
#' for \code{"incomplete"}) with a \code{verdict} event. The column's status is recomputed.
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
#' acknowledgement made earlier for the same flag is replaced. With "always a second person" on
#' (\code{cert_four_eyes}), \code{peak_edit} of manual peak edits that turned a fail into a pass (its
#' \code{flag_detail}) cannot be acknowledged by a login that made the edits (code \code{"four_eyes_edit"}).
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
    #four-eyes of manual peak edits that turned a fail into a pass (PE Q5)
    #(a group's peak_edit is its members': their current evaluations hold the flag detail)
    if ("peak_edit" %in% names(new_acks)) {
      dets <- if (is_group) DBI::dbGetQuery(con, "SELECT ev.flag_detail FROM analysis a
                                                   JOIN evaluation ev ON ev.eval_id = a.eval_id
                                                  WHERE a.group_id = ?", params = list(e$group_id))$flag_detail
              else e$flag_detail
      for (d in dets) .lcqc_four_eyes_edit_check(con, d, ctx$login)
    }
    acks <- .lcqc_json_read(e$acks, simplify = FALSE)
    acks <- if (is.list(acks)) acks else list()
    for (k in names(new_acks)) acks[[k]] <- new_acks[[k]]
    reason <- .lcqc_reason_text(new_acks)
    no <- DBI::dbGetQuery(con, sprintf("SELECT COALESCE(MAX(eval_no), 0) + 1 AS n FROM evaluation WHERE %s = ?",
                                       if (is_group) "group_id" else "analysis_id"),
                          params = list(if (is_group) e$group_id else e$analysis_id))$n
    #the same results, flags, verdict and specification set; the acknowledgements added
    row <- list(analysis_id = e$analysis_id, group_id = e$group_id, eval_no = as.integer(no), version_id = e$version_id,
                cause = "acknowledge", spec_json = e$spec_json, run_values = e$run_values,
                ident_choice = e$ident_choice, flags = e$flags, flag_detail = e$flag_detail,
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
#' \code{ident_choice}, \code{spec_json}, \code{flag_detail} (the stored JSON texts; \code{spec_json} is the
#' specification set of a one-off specification, else \code{NA}; \code{flag_detail} what a flag needs shown, keyed by
#' flag: \code{peak_edit} with the automatic verdict of the unedited analysis, \code{peaks_excluded}; else
#' \code{NA}), \code{results_sha256}, \code{evaluated_at}, \code{evaluated_by},
#' \code{lcqc_version}, \code{current} and \code{spec_source} (\code{"version"} or \code{"one_off"}).
#' \code{lcqc_db_spec_results()}: a \code{data.frame}, one row per analysis, evaluation and specification: \code{analysis_id}, \code{a_number}, \code{eval_id}, \code{eval_no}, \code{cause},
#' \code{auto_verdict}, \code{current}, \code{spec_id}, \code{spec_uid}, \code{seq}, \code{metric}, \code{scope},
#' \code{peak}, \code{peak_lineage}, \code{peak2}, \code{peak2_lineage}, \code{lower}, \code{upper},
#' \code{lower_incl}, \code{upper_incl}, \code{decimals}, \code{limit_rule}, \code{unit}, \code{severity},
#' \code{value}, \code{value_printed}, \code{limit_lower}, \code{limit_upper}, \code{pass}, \code{problem},
#' \code{detail} and \code{spec_source}. For an evaluation against a one-off specification (\code{spec_source =
#' "one_off"}, \code{\link{lcqc_db_spec_one_off}}) the limits, inclusive flags, decimals, rule, unit and severity
#' are those of the set applied; a specification the set removed has no row.
#'
#' @seealso \code{\link{lcqc_db_evaluate}}, \code{\link{lcqc_db_group_save}}
#' @export
lcqc_db_evaluations <- function(db, id) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    if (.lcqc_is_group_ref(con, id)) {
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
                                                e.spec_json, e.flag_detail, e.results_sha256, e.evaluated_at,
                                                e.evaluated_by, e.lcqc_version
                                           FROM evaluation e JOIN method_version v ON v.version_id = e.version_id
                                           JOIN test_method m ON m.method_id = v.method_id
                                          WHERE e.%s = ? ORDER BY e.eval_no", key), params = list(tid))
    out$current <- !is.na(cur) & out$eval_id == cur
    out$spec_source <- ifelse(is.na(out$spec_json), "version", "one_off")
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
             e.version_id, e.spec_json,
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
    #a one-off specification (Q11): the limits, decimals and severity applied are those of its set, not the version's
    out$spec_source <- ifelse(is.na(out$spec_json), "version", "one_off")
    for (e in unique(out$eval_id[!is.na(out$spec_json)])) {
      w <- which(out$eval_id == e)
      def <- .lcqc_method_def_con(con, out$version_id[w[1]])
      ap <- .lcqc_spec_set_apply(def$specs, out$spec_json[w[1]])
      k <- match(out$spec_id[w], ap$spec_id)
      for (f in c("lower", "upper", "lower_incl", "upper_incl", "decimals", "limit_rule", "unit", "severity")) {
        out[[f]][w] <- ap[[f]][k]
      }
    }
    out$spec_json <- NULL
    out$version_id <- NULL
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
#' \code{"invalidated"}). Members evaluated against different specification sets (a one-off specification on some)
#' are refused (code \code{"group_spec"}, with \code{$analyses}: \code{analysis_id}, \code{a_number},
#' \code{spec_source} and \code{spec_set}, the number of the set each is on): apply one set to all of them first
#' (\code{\link{lcqc_db_spec_set}} of one, given to \code{\link{lcqc_db_spec_one_off}} of the others).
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
#' exists; against the automatic verdict it is an override, which always needs a reason; only a \code{"fail"} can be
#' set against it, a \code{"pass"} is refused with code \code{"override_pass"}: change the specification of the
#' group instead, \code{\link{lcqc_db_spec_one_off}}).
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
  out <- lcqc_db_write(db, function(con, ctx) .lcqc_group_save_con(con, ctx, analyses, inv, reason), reason = reason)
  invisible(out)
}

#The evaluation of a replicate group from its members' current evaluations (inside a transaction): a = the member
#analysis rows in injection order, def = the version's definition, spec_json = a specification set applied on the
#fly (def$specs are then its rows) or NA. Returns list(ev (as .lcqc_eval_compute() returns it, ident NULL), stats,
#acks (the group acknowledgements made of its members': a flag that every member raising it has acknowledged)).
.lcqc_group_eval_con <- function(con, a, def, spec_json = NA_character_) {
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
  sj <- .lcqc_chr(spec_json)
  ev <- list(ident = NULL, results = res, flags = flags %||% character(), auto_verdict = auto, run_values = list(),
             spec_json = sj, results_sha256 = .lcqc_eval_results_sha256(NULL, res, sj))
  list(ev = ev, stats = stats, acks = gacks)
}

#Form a replicate group inside a write (lcqc_db_group_save(), and lcqc_db_spec_save_version() for a group): the
#checks, the invalidation of the injections left out (inv: analysis -> reason), the group's evaluation and verdict,
#the members. Returns the result list of lcqc_db_group_save().
.lcqc_group_save_con <- function(con, ctx, analyses, inv = list(), reason = NULL) {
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
  #the specifications the members were evaluated against: the version's, or one set applied on the fly to all of
  #them (Q11); members evaluated against different sets are refused (evaluate them against one set first)
  sjs <- vapply(a$eval_id, function(e) .lcqc_chr(DBI::dbGetQuery(con, "SELECT spec_json FROM evaluation
                                                                   WHERE eval_id = ?", params = list(e))$spec_json),
                character(1))
  if (length(unique(sjs)) != 1L) {
    #which analysis is on which set, so that the app can offer to apply one set to the others (review of the WP1
    #follow-up, finding 6): lcqc_db_spec_set() of one member, given to lcqc_db_spec_one_off() of the others
    set_no <- match(sjs, unique(sjs))
    srcs <- ifelse(is.na(sjs), "version", "one_off")
    who <- vapply(unique(set_no), function(k) {
      paste0(paste(.lcqc_a_number(a$analysis_id[set_no == k]), collapse = ", "), " (",
             if (is.na(sjs[set_no == k][1])) "the version's own" else paste0("one-off specification ", k), ")")
    }, character(1))
    rule("group_spec", paste0("The injections were evaluated against different specifications: ",
                              paste(who, collapse = "; "), ". Apply one specification to all of them first ",
                              "(the one-off specification of one, lcqc_db_spec_set(), to the others)."),
         analyses = data.frame(analysis_id = as.integer(a$analysis_id), a_number = .lcqc_a_number(a$analysis_id),
                               spec_source = srcs, spec_set = set_no, stringsAsFactors = FALSE))
  }
  if (!is.na(sjs[1])) def$specs <- .lcqc_spec_set_apply(def$specs, sjs[1])
  ge <- .lcqc_group_eval_con(con, a, def, sjs[1])
  ev <- ge$ev
  stats <- ge$stats
  gacks <- ge$acks
  auto <- ev$auto_verdict
  flags <- ev$flags
  n <- nrow(a)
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
                             spec_source = if (is.na(sjs[1])) "version" else "one_off",
                             flags = as.list(flags), invalidated = if (length(inv_ids)) as.list(inv_ids),
                             record_sha256 = list(rh$old, rh$new)))
  st <- lapply(unique(stats::na.omit(cols)), function(cl) .lcqc_db_column_recompute(con, ctx, cl, a$analysis_id[n]))
  list(group_id = gid, eval_id = ins$eval_id, n = n, auto_verdict = auto, verdict = gv, verdict_source = "auto",
       flags = flags, column_status = DBI::dbGetQuery(con, "SELECT status FROM lc_column WHERE column_id = ?",
                                                      params = list(col))$status,
       attention = any(vapply(st, function(s) isTRUE(s$attention), logical(1))))
}

#' @rdname lcqc_db_group_save
#' @export
lcqc_db_group_set_verdict <- function(db, id, verdict, reason = NULL) {
  .lcqc_need_db()
  if (is.null(verdict) || !length(verdict) || is.na(verdict)) verdict <- NA_character_ else
    verdict <- match.arg(verdict, lcqc_db_codes()$verdict)
  out <- lcqc_db_write(db, function(con, ctx) .lcqc_group_set_verdict_con(con, ctx, id, verdict, reason), reason = reason)
  invisible(out)
}

#The verdict of a replicate group set inside a write (lcqc_db_group_set_verdict(); a batch's review decision, WP3):
#the rules, the group and its members, the record hashes, the events and the column's status. verdict: "pass",
#"fail" or NA. Returns the result list of lcqc_db_group_set_verdict().
.lcqc_group_set_verdict_con <- function(con, ctx, id, verdict, reason = NULL) {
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
      .lcqc_override_pass_refuse(verdict, g$auto_verdict)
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

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Specifications changed on the fly (Q11, decided 2026-12-23; spec 2.3, 5.9): a one-off specification of one analysis
#or one replicate group, or the changed specifications saved as a new method version
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#What a set given on the fly does to an evaluation against version def whose current set is current_sj (NA: the
#version's own): list(applied (rows), sj (the set's JSON, NA when it is the version's own), cause ('one_off', or the
#cause 'evaluate' when the set given is the version's own again), changes (for the event), unchanged (TRUE when it is
#the set applied now)). Columns left out keep the values of the set applied now. The set already applied is refused
#(code "spec_unchanged") unless refuse_same = FALSE (a preview). The rows applied are read back from the set's JSON
#(.lcqc_spec_set_apply()), so that what is evaluated is exactly what is stored and hashed.
.lcqc_spec_plan <- function(def, specs, current_sj = NA_character_, refuse_same = TRUE) {
  cur_sj <- .lcqc_chr(current_sj)
  cur_rows <- .lcqc_spec_set_apply(def$specs, cur_sj)
  applied <- .lcqc_spec_set_in(def, specs, cur_rows)
  sj <- .lcqc_spec_set_json(applied)
  own <- .lcqc_spec_set_json(def$specs)
  cur <- if (is.na(cur_sj)) own else cur_sj
  same <- identical(sj, cur)
  if (same && refuse_same) {
    .lcqc_abort("lcqc_db_rule", "These specifications are the ones already applied: nothing to change.",
                code = "spec_unchanged")
  }
  if (identical(sj, own)) {
    #the version's own specifications again: the one-off specification ends
    return(list(applied = def$specs, sj = NA_character_, cause = "evaluate",
                changes = .lcqc_spec_set_diff(cur_rows, def$specs), unchanged = same))
  }
  list(applied = .lcqc_spec_set_apply(def$specs, sj), sj = sj, cause = "one_off",
       changes = .lcqc_spec_set_diff(def$specs, applied), unchanged = same)
}

#A new evaluation of a replicate group against a specification set (plan of .lcqc_spec_plan(), inside a write):
#every valid member is evaluated again against the same set (its identification, choices and run values unchanged,
#so the group's statistics stay valid; its verdict stays the group's), then the group from its members' new
#evaluations. The group's verdict follows the new automatic verdict unless it was overridden; the members mirror it.
#Returns the result list of lcqc_db_spec_one_off() for a group.
.lcqc_group_spec_con <- function(con, ctx, gid, plan, reason) {
  g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(.lcqc_id(gid)))
  vid <- .lcqc_id(g$method_version_id)
  sj <- .lcqc_chr(plan$sj)
  m <- DBI::dbGetQuery(con, "SELECT analysis_id FROM analysis WHERE group_id = ? AND invalidated_at IS NULL
                              ORDER BY injection_no, analysis_id", params = list(.lcqc_id(gid)))$analysis_id
  for (mid in m) {
    .lcqc_db_reevaluate(con, ctx, mid, vid, plan$cause, reason, spec_json = if (is.na(sj)) NULL else sj,
                        in_group = TRUE, extra = list(group_id = .lcqc_id(gid)))
  }
  a <- DBI::dbGetQuery(con, paste0("SELECT * FROM analysis WHERE analysis_id IN (", .lcqc_id_list(m), ")
                                    ORDER BY injection_no, analysis_id"))
  def <- .lcqc_method_def_con(con, vid)
  def$specs <- plan$applied
  ge <- .lcqc_group_eval_con(con, a, def, sj)
  prev <- DBI::dbGetQuery(con, "SELECT acks FROM evaluation WHERE eval_id = ?", params = list(g$eval_id))
  pa <- .lcqc_json_read(prev$acks, simplify = FALSE)
  acks <- ge$acks
  if (is.list(pa)) for (k in intersect(names(pa), ge$ev$flags)) acks[[k]] <- pa[[k]]
  ins <- .lcqc_eval_insert(con, ctx, list(group_id = .lcqc_id(gid)), vid, ge$ev, plan$cause, reason, acks = acks)
  auto <- ge$ev$auto_verdict
  autov <- if (auto %in% c("pass", "fail")) auto else NA_character_
  if (identical(g$verdict_source, "override")) {
    v <- g$verdict
    src <- "override"
  } else {
    v <- autov
    src <- "auto"
  }
  vch <- !.lcqc_same(g$verdict, v)
  DBI::dbExecute(con, "UPDATE replicate_group SET eval_id = ?, auto_verdict = ?, verdict = ?, verdict_source = ?,
                       verdict_by = ?, verdict_at = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                       WHERE group_id = ?",
                 params = list(ins$eval_id, auto, v, src,
                               if (vch) (if (is.na(v)) NA_character_ else ctx$login) else g$verdict_by,
                               if (vch) (if (is.na(v)) NA_character_ else ctx$at) else g$verdict_at,
                               ctx$at, ctx$login, .lcqc_id(gid)))
  .lcqc_group_members_verdict(con, ctx, gid, v, "group", reason)
  rh <- .lcqc_db_group_rehash(con, ctx, gid)
  nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
  .lcqc_db_log(con, ctx, "replicate_group", gid, plan$cause, reason = .lcqc_chr(reason),
               detail = list(eval_id = ins$eval_id, eval_no = ins$eval_no, version_id = vid, cause = plan$cause,
                             auto_verdict = list(nn(g$auto_verdict), auto), verdict = list(nn(g$verdict), nn(v)),
                             verdict_source = list(nn(g$verdict_source), src),
                             spec_source = if (is.na(sj)) "version" else "one_off", spec_changes = plan$changes,
                             flags = as.list(ge$ev$flags), record_sha256 = list(rh$old, rh$new)))
  st <- .lcqc_db_column_recompute(con, ctx, g$column_id, max(m))
  list(group_id = .lcqc_id(gid), eval_id = ins$eval_id, eval_no = ins$eval_no, auto_verdict = auto, verdict = v,
       verdict_source = src, spec_source = if (is.na(sj)) "version" else "one_off", flags = ge$ev$flags,
       column_status = st$status, attention = isTRUE(st$attention))
}

#The override of replicate group 'old' (a one-row data.frame, verdict_source 'override') carried onto the group formed
#again from its members (res: the result of .lcqc_group_save_con(), inside the same write): the new group gets the
#same verdict as an override with the original verdict_reason, its members mirror it, a 'verdict' event records
#where it came from, and the column is recomputed. Returns res with verdict, verdict_source, column_status and
#attention updated.
.lcqc_group_override_carry <- function(con, ctx, old, res) {
  gid <- .lcqc_id(res$group_id)
  g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
  v <- .lcqc_chr(old$verdict)
  why <- .lcqc_chr(old$verdict_reason)
  DBI::dbExecute(con, "UPDATE replicate_group SET verdict = ?, verdict_source = 'override', verdict_by = ?,
                       verdict_at = ?, verdict_reason = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                       WHERE group_id = ?",
                 params = list(v, .lcqc_chr(old$verdict_by), .lcqc_chr(old$verdict_at), why, ctx$at, ctx$login, gid))
  txt <- paste0("override of replicate group ", .lcqc_g_number(old$group_id), " kept",
                if (!is.na(why)) paste0(": ", why))
  .lcqc_group_members_verdict(con, ctx, gid, v, "group", txt)
  rh <- .lcqc_db_group_rehash(con, ctx, gid)
  nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
  .lcqc_db_log(con, ctx, "replicate_group", gid, "verdict", reason = why,
               detail = list(verdict = list(nn(g$verdict), nn(v)), verdict_source = list(nn(g$verdict_source), "override"),
                             carried_from = .lcqc_id(old$group_id), record_sha256 = list(rh$old, rh$new)))
  last <- DBI::dbGetQuery(con, "SELECT MAX(analysis_id) AS id FROM analysis WHERE group_id = ?", params = list(gid))$id
  st <- .lcqc_db_column_recompute(con, ctx, g$column_id, last)
  res$verdict <- v
  res$verdict_source <- "override"
  res$column_status <- st$status
  res$attention <- isTRUE(res$attention) || isTRUE(st$attention)
  res
}

#Save a changed specification set as a new method version (inside a write; lcqc_db_spec_save_version() and
#lcqc_db_record(spec_save = "version")): def the definition of the version the test is evaluated against (it must be
#the method's approved version, code "version_not_current", and no draft of the method may be open, "draft_exists");
#specs the set given, base the rows of the set applied now (columns left out keep their values); label what it was
#saved from ("A-000124", "G-000034" or a file name), part of the change note. The new version is a copy of def's
#(settings, conditions, certificate choices, named peaks), gets the changed specifications and is approved at once by
#the operator's login (self_approved; Q11, Q2). Returns list(version_id, version_no, changes).
.lcqc_spec_version_save_con <- function(con, ctx, def, specs, base, label, reason, confirm = NULL) {
  vid <- .lcqc_id(def$version$version_id)
  v <- def$version
  if (!identical(v$status, "approved")) {
    .lcqc_abort("lcqc_db_rule", paste0("Version ", v$version_no, " of ", v$method_name, " is ", v$status, ": a new ",
                                       "specification is saved from the method's approved version only; make the ",
                                       "new version in the method editor."),
                code = "version_not_current", version_id = vid)
  }
  #a draft of the same method, made from the version approved now, would retire the version saved here when it is
  #approved, and drop this change without anyone noticing (review of the WP1 follow-up, finding 2)
  dr <- DBI::dbGetQuery(con, "SELECT version_id, version_no FROM method_version WHERE method_id = ? AND status = 'draft'
                              ORDER BY version_no", params = list(.lcqc_id(v$method_id)))
  if (nrow(dr)) {
    .lcqc_abort("lcqc_db_rule", paste0("Version ", paste(dr$version_no, collapse = ", "), " of ", v$method_name,
                                       " is a draft in the method editor: approving it later would replace the ",
                                       "specification saved here. Approve or retire the draft first, or apply a ",
                                       "one-off specification."),
                code = "draft_exists", draft_id = as.integer(dr$version_id), draft_no = as.integer(dr$version_no))
  }
  applied <- .lcqc_spec_set_in(def, specs, base)
  if (identical(.lcqc_spec_set_json(applied), .lcqc_spec_set_json(def$specs))) {
    .lcqc_abort("lcqc_db_rule", "These specifications are the version's own: nothing to save.", code = "spec_unchanged")
  }
  changes <- .lcqc_spec_set_diff(def$specs, applied)
  #the new version: a copy of this one (settings, conditions, certificate choices, named peaks, specifications)
  note <- paste0("Specification changed from ", label, ": ", reason)
  nv <- .lcqc_method_version_new_con(con, ctx, .lcqc_id(v$method_id), v$settings_json, v$settings_sha256,
                                     def$conditions, note, .lcqc_chr(v$steps), copy_from = vid)
  #its specifications changed as given (the copies keep their seq)
  nsp <- DBI::dbGetQuery(con, "SELECT spec_id, seq FROM method_spec WHERE version_id = ?", params = list(nv))
  for (j in seq_len(nrow(def$specs))) {
    nid <- nsp$spec_id[match(def$specs$seq[j], nsp$seq)]
    k <- match(def$specs$uid[j], applied$uid)
    if (is.na(k)) {
      DBI::dbExecute(con, "DELETE FROM method_spec WHERE spec_id = ?", params = list(nid))
    } else {
      vals <- lapply(.lcqc_spec_edit_fields, function(f) .lcqc_param(applied[[f]][k]))
      DBI::dbExecute(con, paste0("UPDATE method_spec SET ", paste0(.lcqc_spec_edit_fields, " = ?", collapse = ", "),
                                 " WHERE spec_id = ?"), params = c(vals, list(nid)))
    }
  }
  DBI::dbExecute(con, "UPDATE method_version SET updated_at = ?, updated_by = ?, row_version = row_version + 1
                       WHERE version_id = ?", params = list(ctx$at, ctx$login, nv))
  .lcqc_db_log(con, ctx, "method_version", nv, "update", reason = reason,
               detail = list(definition = TRUE, saved_from = label, spec_changes = changes))
  #approved at once by the operator's own login (Q11; no second person, Q2), recorded as a self-approval
  had <- unique(.lcqc_method_problems(def)$code)
  cf <- if (isTRUE(confirm)) TRUE else unique(c(had, as.character(unlist(confirm))))
  .lcqc_method_version_status_con(con, ctx, nv, "approved", reason, confirm = cf,
                                  detail = list(self_approved = TRUE, saved_from = label, source_version_id = vid))
  no <- DBI::dbGetQuery(con, "SELECT version_no FROM method_version WHERE version_id = ?", params = list(nv))$version_no
  list(version_id = nv, version_no = as.integer(no), changes = changes)
}

#The specification changed in the Save dialog (lcqc_db_record(specs = ), inside its write; Q11, spec 6.5): mv the
#version the file is evaluated against; spec_save "one_off" (the set applied to this analysis only) or "version" (saved
#as a new approved version first, .lcqc_spec_version_save_con(), which the analysis is then linked to and evaluated
#against); label the file name (part of the change note). Returns list(version_id (the version to evaluate against),
#version_no, sj (the one-off set's JSON, NA: the version's own), changes, saved).
.lcqc_record_spec_con <- function(con, ctx, mv, specs, spec_save, spec_reason, label) {
  if (is.null(mv) || !length(mv) || is.na(mv)) {
    .lcqc_abort("lcqc_db_rule", "The specification can only be changed for a file evaluated against a method version.",
                code = "no_version")
  }
  def <- .lcqc_method_def_con(con, mv)
  if (identical(def$version$status, "draft")) {
    .lcqc_abort("lcqc_db_rule", "A draft method version can still change: approve it before evaluating against it.",
                code = "version_draft", version_id = .lcqc_id(mv))
  }
  if (!nrow(def$specs)) {
    .lcqc_abort("lcqc_db_rule", "The method version has no specifications to evaluate.", code = "no_specs",
                version_id = .lcqc_id(mv))
  }
  if (identical(spec_save, "version")) {
    sv <- .lcqc_spec_version_save_con(con, ctx, def, specs, def$specs, label, spec_reason)
    return(list(version_id = sv$version_id, version_no = sv$version_no, sj = NA_character_, changes = sv$changes,
                saved = TRUE))
  }
  plan <- .lcqc_spec_plan(def, specs, NA_character_, refuse_same = FALSE)
  list(version_id = .lcqc_id(mv), version_no = as.integer(def$version$version_no), sj = .lcqc_chr(plan$sj),
       changes = plan$changes, saved = FALSE)
}

#' @title Change the specification of a test on the fly
#'
#' @description \code{lcqc_db_spec_one_off()} evaluates an analysis, or a replicate group's decision, against a
#' \emph{one-off specification}: the specifications of its method version with limits, decimals or severity changed,
#' or some removed, for this test only. The method version is not changed. \code{lcqc_db_spec_save_version()} saves
#' the changed specifications as a new method version instead (approved by the operator's own login) and evaluates
#' the analysis or the group against it. Both are the \emph{Change specification} of the Save dialog, the batch review
#' and the column card (design/phase3_certificates_spec.md 2.3, Q11).
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param id An analysis (\code{analysis_id}, uid or \code{"A-000124"}) or a replicate group (\code{"G-000034"} or
#' its uid).
#' @param specs The complete specification set to apply: a \code{data.frame} (or a list of rows) like the
#' \code{specs} of \code{\link{lcqc_db_method_definition}}, one row per specification, each naming a specification
#' of the version by \code{uid} (or \code{spec_id}). The columns \code{lower}, \code{upper}, \code{lower_incl},
#' \code{upper_incl}, \code{decimals}, \code{limit_rule}, \code{rule_b}, \code{severity}, \code{unit}, \code{label},
#' \code{label_ru}, \code{label_tr} and \code{on_certificate} may change; columns left out keep the values of the set
#' applied now (a one-off specification given before; else the version's), so start from
#' \code{\link{lcqc_db_spec_set}}; \code{metric}, \code{scope} and the peaks, when given, must be the specification's. A
#' specification of the version not in the table is removed for this test.
#' @param reason The reason (required, \code{lcqc_db_reason_needed}).
#' @param confirm For \code{lcqc_db_spec_save_version()}: approval checks to confirm (as for
#' \code{\link{lcqc_db_method_version_status}}); those the version had are confirmed already.
#'
#' @return Invisibly, a \code{list} as \code{\link{lcqc_db_evaluate}} returns it (for a group: \code{group_id},
#' \code{eval_id}, \code{eval_no}, \code{auto_verdict}, \code{verdict}, \code{verdict_source}, \code{flags},
#' \code{column_status}, \code{attention}), with \code{spec_source} (\code{"one_off"}, or \code{"version"} when the
#' set given is the version's own again). \code{lcqc_db_spec_save_version()} adds \code{version_id} and
#' \code{version_no} of the new version (for a group, the result is that of \code{\link{lcqc_db_group_save}} for the
#' group formed again, with \code{replaced_group}).
#'
#' @details \strong{One-off specification.} The set is checked by the rules of the method editor (\code{lcqc_db_rule},
#' code \code{"definition"}); a row that names no specification of the version is refused (code \code{"spec_new"}: a
#' new specification needs a new method version), and so is a changed metric, scope or peak (\code{"spec_identity"}).
#' A new numbered evaluation (cause \code{"one_off"}) stores the complete set applied (\code{evaluation.spec_json},
#' canonical JSON), whose text is part of the evaluation's \code{results_sha256} and so of the record hash. The
#' verdict follows the new automatic verdict as for \code{\link{lcqc_db_evaluate}}. The analysis then counts as
#' tested against a one-off specification (\code{spec_source = "one_off"} in \code{\link{lcqc_db_analyses}},
#' \code{\link{lcqc_db_evaluations}} and the column listing): the One-off spec mark inside LCQC; the certificate prints
#' the set applied. An amended run value or a resolved identification keeps the set; \code{\link{lcqc_db_evaluate}}
#' evaluates against the version's own specifications again, and so does this function given the version's own set
#' (cause \code{"evaluate"}). The set already applied is refused (code \code{"spec_unchanged"}).
#'
#' For a replicate group, each member is evaluated again against the set (its identification and run values do not
#' change, so the group's statistics stay valid), then the group (cause \code{"one_off"}); the group's verdict
#' follows unless it was overridden, and the members mirror it. A member of a valid group is refused on its own
#' (code \code{"grouped"}).
#'
#' \strong{Save as new specification.} Allowed from the method's approved version only (code
#' \code{"version_not_current"}): a new version (a copy of it: settings, conditions, certificate choices, named
#' peaks; change note "Specification changed from A-000124: reason") gets the changed specifications and is approved
#' at once by the operator's login (the previous approved version is retired; the \code{status} event records
#' \code{self_approved}; no second person, Q2). The analysis is then evaluated against it (cause \code{"evaluate"};
#' identification choices are carried by peak lineage, and the flags of its run are kept). A group is invalidated,
#' its members are evaluated against the new version and the group is formed again with the same members; a verdict
#' overridden on the group (a rejection) stays on the group formed again, with its reason. Refused while a draft of
#' the method is open in the method editor (code \code{"draft_exists"}, with \code{draft_id} and \code{draft_no}):
#' approving that draft later would retire the version saved here and drop the change.
#'
#' Refused for both: an invalidated analysis or group (\code{"invalidated"}); see \code{\link{lcqc_db_evaluate}} for
#' the version checks (\code{"no_version"}, \code{"version_draft"}, \code{"no_specs"}).
#'
#' The changes, the results and the verdict can be shown before anything is written with
#' \code{\link{lcqc_db_spec_preview}}.
#'
#' @seealso \code{\link{lcqc_db_spec_set}}, \code{\link{lcqc_db_spec_preview}}, \code{\link{lcqc_db_evaluate}},
#' \code{\link{lcqc_db_method_definition}}, \code{\link{lcqc_db_spec_results}}
#' @export
lcqc_db_spec_one_off <- function(db, id, specs, reason) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_need_reason(reason, "one_off", "A one-off specification needs a reason.")
  if (missing(specs) || is.null(specs)) stop("'specs' must be the specification set to apply.", call. = FALSE)
  out <- lcqc_db_write(db, function(con, ctx) {
    if (.lcqc_is_group_ref(con, id)) {
      gid <- .lcqc_group_ref(con, id)
      g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
      if (!is.na(g$invalidated_at)) {
        .lcqc_abort("lcqc_db_rule", "The replicate group is invalidated: it cannot be evaluated.", code = "invalidated")
      }
      cur <- DBI::dbGetQuery(con, "SELECT spec_json FROM evaluation WHERE eval_id = ?", params = list(g$eval_id))$spec_json
      plan <- .lcqc_spec_plan(.lcqc_method_def_con(con, g$method_version_id), specs, cur)
      return(.lcqc_group_spec_con(con, ctx, gid, plan, reason))
    }
    a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
    if (!is.na(a$invalidated_at)) {
      .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: it cannot be evaluated.", code = "invalidated")
    }
    g <- .lcqc_valid_group(con, a$group_id)
    if (!is.null(g)) {
      .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id), ", which ",
                                         "decides: apply the specification to the group."),
                  code = "grouped", group_id = g$group_id)
    }
    tg <- .lcqc_eval_target(con, a)
    cur <- if (!is.null(tg$prev) && identical(.lcqc_id(tg$prev$version_id), tg$vid)) tg$prev$spec_json else NA
    plan <- .lcqc_spec_plan(tg$def, specs, cur)
    .lcqc_db_reevaluate(con, ctx, a$analysis_id, tg$vid, plan$cause, reason,
                        spec_json = if (is.na(plan$sj)) NULL else plan$sj, extra = list(spec_changes = plan$changes))
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_spec_one_off
#' @export
lcqc_db_spec_save_version <- function(db, id, specs, reason, confirm = NULL) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_need_reason(reason, "spec_version", "Saving a new specification needs a reason (it becomes the change note).")
  if (missing(specs) || is.null(specs)) stop("'specs' must be the specification set to save.", call. = FALSE)
  reason <- .lcqc_clean_text(reason)
  out <- lcqc_db_write(db, function(con, ctx) {
    grp <- .lcqc_is_group_ref(con, id)
    if (grp) {
      gid <- .lcqc_group_ref(con, id)
      g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
      if (!is.na(g$invalidated_at)) {
        .lcqc_abort("lcqc_db_rule", "The replicate group is invalidated: it cannot be evaluated.", code = "invalidated")
      }
      vid <- .lcqc_id(g$method_version_id)
      label <- .lcqc_g_number(gid)
      cur_sj <- DBI::dbGetQuery(con, "SELECT spec_json FROM evaluation WHERE eval_id = ?", params = list(g$eval_id))$spec_json
    } else {
      a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
      if (!is.na(a$invalidated_at)) {
        .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: it cannot be evaluated.", code = "invalidated")
      }
      g <- .lcqc_valid_group(con, a$group_id)
      if (!is.null(g)) {
        .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id),
                                           ", which decides: save the specification from the group."),
                    code = "grouped", group_id = g$group_id)
      }
      tg <- .lcqc_eval_target(con, a)
      vid <- tg$vid
      label <- .lcqc_a_number(a$analysis_id)
      cur_sj <- if (!is.null(tg$prev) && identical(.lcqc_id(tg$prev$version_id), vid)) tg$prev$spec_json else NA
    }
    def <- .lcqc_method_def_con(con, vid)
    #columns left out keep the values of the set applied now (a one-off specification), else the version's
    base <- .lcqc_spec_set_apply(def$specs, .lcqc_chr(cur_sj))
    sv <- .lcqc_spec_version_save_con(con, ctx, def, specs, base, label, reason, confirm)
    nv <- sv$version_id
    no <- sv$version_no
    changes <- sv$changes
    if (grp) {
      #the group is frozen on its version: invalidated, its members evaluated against the new version, formed again
      .lcqc_group_invalidate_con(con, ctx, gid, paste0("specification saved as version ", no, ": ", reason))
      m <- DBI::dbGetQuery(con, "SELECT analysis_id FROM analysis WHERE group_id = ? AND invalidated_at IS NULL
                                  ORDER BY injection_no, analysis_id", params = list(gid))$analysis_id
      for (mid in m) {
        .lcqc_db_reevaluate(con, ctx, mid, nv, "evaluate", reason, copy_of = TRUE,
                            extra = list(saved_version_id = nv, spec_changes = changes))
      }
      res <- .lcqc_group_save_con(con, ctx, m, list(), reason)
      res$replaced_group <- gid
      #a verdict overridden on the group (a rejection) stays on the group formed again, with its reason, as the one-off
      #specification of a group and the analysis path keep an override (review of the WP1 follow-up, finding 1/2)
      if (identical(g$verdict_source, "override")) res <- .lcqc_group_override_carry(con, ctx, g, res)
    } else {
      res <- .lcqc_db_reevaluate(con, ctx, a$analysis_id, nv, "evaluate", reason, copy_of = TRUE,
                                 extra = list(saved_version_id = nv, spec_changes = changes))
    }
    res$version_id <- nv
    res$version_no <- as.integer(no)
    res
  }, reason = reason)
  invisible(out)
}

#' @title The specification set of a test, and a preview of a change
#'
#' @description \code{lcqc_db_spec_set()} returns the specification set an analysis or a replicate group is evaluated
#' against now (the version's own, or its one-off specification) in the shape of the \code{specs} of
#' \code{\link{lcqc_db_method_definition}}, with the peaks' names: the table the \emph{Change specification} dialog
#' starts from and passes back, changed, to \code{\link{lcqc_db_spec_one_off}} or
#' \code{\link{lcqc_db_spec_save_version}} (also to apply the one-off specification of one injection to the others
#' before a replicate group is formed). \code{lcqc_db_spec_preview()} computes, without writing anything, what
#' \code{lcqc_db_spec_one_off()} would store for a changed set: the same checks and defaults, the same evaluation.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param id An analysis (\code{analysis_id}, uid or \code{"A-000124"}) or a replicate group (\code{"G-000034"} or
#' its uid).
#' @param specs The specification set, as for \code{\link{lcqc_db_spec_one_off}} (columns left out keep the values
#' of the set applied now).
#' @param run_values For an analysis: per-run values to use instead of those of its current evaluation (as for
#' \code{\link{lcqc_db_amend_run_values}}), or \code{NULL}.
#'
#' @return \code{lcqc_db_spec_set()}: a \code{data.frame} like the \code{specs} of
#' \code{\link{lcqc_db_method_definition}} (the values applied), with the attributes \code{version_id} and
#' \code{spec_source} (\code{"version"} or \code{"one_off"}). An analysis never evaluated gives its method version's
#' own specifications (\code{lcqc_db_rule} \code{"no_version"} without one).
#'
#' \code{lcqc_db_spec_preview()}: a \code{list} with \code{version_id}, \code{applied} (the rows that would be
#' applied, defaults filled in), \code{spec_source} (\code{"one_off"}, or \code{"version"} when the set is the
#' version's own), \code{unchanged} (\code{TRUE} when it is the set applied now: \code{lcqc_db_spec_one_off()} would
#' refuse it), \code{changes} (as in the event), \code{results} (the specification rows, as
#' \code{\link{lcqc_spec_eval}} returns them, with \code{spec_uid}), \code{auto_verdict}, \code{flags},
#' \code{verdict} and \code{verdict_source} (afterwards), and \code{problems} (\code{data.frame(code, detail,
#' confirm)}: approval checks of spec 2.1 that the change raises and that can be confirmed; those that cannot are
#' refused, as by \code{lcqc_db_spec_one_off()}).
#'
#' @details Refused as \code{lcqc_db_spec_one_off()} refuses: an invalidated analysis or group, a member of a valid
#' group (\code{"grouped"}), and a set that breaks the rules (\code{"definition"}, \code{"spec_new"},
#' \code{"spec_identity"}). For a file not saved yet, \code{\link{lcqc_db_record_check}} takes \code{specs}.
#'
#' @seealso \code{\link{lcqc_db_spec_one_off}}, \code{\link{lcqc_db_spec_results}}
#' @export
lcqc_db_spec_set <- function(db, id) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    if (.lcqc_is_group_ref(con, id)) {
      g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(.lcqc_group_ref(con, id)))
      vid <- .lcqc_id(g$method_version_id)
      sj <- DBI::dbGetQuery(con, "SELECT spec_json FROM evaluation WHERE eval_id = ?", params = list(g$eval_id))$spec_json
    } else {
      a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
      if (!is.na(a$eval_id)) {
        e <- DBI::dbGetQuery(con, "SELECT version_id, spec_json FROM evaluation WHERE eval_id = ?", params = list(a$eval_id))
        vid <- .lcqc_id(e$version_id)
        sj <- e$spec_json
      } else {
        vid <- .lcqc_eval_target(con, a)$vid
        sj <- NA_character_
      }
    }
    sj <- .lcqc_chr(sj)
    out <- .lcqc_spec_set_apply(.lcqc_method_def_con(con, vid)$specs, sj)
    attr(out, "version_id") <- vid
    attr(out, "spec_source") <- if (is.na(sj)) "version" else "one_off"
    out
  })
}

#' @rdname lcqc_db_spec_set
#' @export
lcqc_db_spec_preview <- function(db, id, specs, run_values = NULL) {
  .lcqc_need_db()
  if (missing(specs) || is.null(specs)) stop("'specs' must be the specification set to apply.", call. = FALSE)
  run_values <- .lcqc_run_values_in(run_values)
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    if (.lcqc_is_group_ref(con, id)) {
      if (length(run_values)) stop("'run_values' are those of the members: give them for an analysis.", call. = FALSE)
      gid <- .lcqc_group_ref(con, id)
      g <- DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?", params = list(gid))
      if (!is.na(g$invalidated_at)) {
        .lcqc_abort("lcqc_db_rule", "The replicate group is invalidated: it cannot be evaluated.", code = "invalidated")
      }
      def <- .lcqc_method_def_con(con, g$method_version_id)
      cur <- DBI::dbGetQuery(con, "SELECT spec_json FROM evaluation WHERE eval_id = ?", params = list(g$eval_id))$spec_json
      plan <- .lcqc_spec_plan(def, specs, cur, refuse_same = FALSE)
      a <- DBI::dbGetQuery(con, "SELECT * FROM analysis WHERE group_id = ? AND invalidated_at IS NULL
                                 ORDER BY injection_no, analysis_id", params = list(gid))
      d2 <- def
      d2$specs <- plan$applied
      ev <- .lcqc_group_eval_con(con, a, d2, plan$sj)$ev
      autov <- if (ev$auto_verdict %in% c("pass", "fail")) ev$auto_verdict else NA_character_
      vf <- if (identical(g$verdict_source, "override")) list(verdict = g$verdict, source = "override") else
        list(verdict = autov, source = "auto")
    } else {
      a <- .lcqc_analysis_row(con, .lcqc_a_ref(con, id))
      if (!is.na(a$invalidated_at)) {
        .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: it cannot be evaluated.", code = "invalidated")
      }
      g <- .lcqc_valid_group(con, a$group_id)
      if (!is.null(g)) {
        .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id), ", which ",
                                           "decides: apply the specification to the group."),
                    code = "grouped", group_id = g$group_id)
      }
      tg <- .lcqc_eval_target(con, a)
      def <- tg$def
      cur <- if (!is.null(tg$prev) && identical(.lcqc_id(tg$prev$version_id), tg$vid)) tg$prev$spec_json else NA
      plan <- .lcqc_spec_plan(def, specs, cur, refuse_same = FALSE)
      ev <- .lcqc_reeval_compute(con, a, tg$vid, plan$cause, run_values,
                                 spec_json = if (is.na(plan$sj)) NULL else plan$sj)$ev
      vf <- .lcqc_verdict_follow(a, ev$auto_verdict)
    }
    d2 <- def
    d2$specs <- plan$applied
    had <- .lcqc_method_problems(def)
    pr <- .lcqc_method_problems(d2)
    pr <- pr[pr$confirm & !(pr$detail %in% had$detail), intersect(c("code", "detail", "confirm"), names(pr)), drop = FALSE]
    rownames(pr) <- NULL
    list(version_id = .lcqc_id(def$version$version_id), applied = plan$applied,
         spec_source = if (is.na(plan$sj)) "version" else "one_off", unchanged = isTRUE(plan$unchanged),
         changes = plan$changes, results = ev$results, auto_verdict = ev$auto_verdict, flags = ev$flags,
         verdict = vf$verdict, verdict_source = vf$source, problems = pr)
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The group rule for a re-processing (1.3; WP1 follow-up)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#An analysis 'of' re-processed by the valid analysis 'by' is no longer current; when it is a member of a valid
#replicate group, the group no longer holds current injections only, so it is invalidated in the same transaction
#(reason "member A-000412 superseded by re-processing A-000415: <reason>") and its other members go back to their own
#automatic verdicts, as when a member is invalidated (inside a write; the caller recomputes the column). Returns the
#group id invalidated, or NA.
.lcqc_group_superseded_con <- function(con, ctx, of, by, reason = NULL) {
  if (is.null(of) || !length(of) || is.na(of)) return(NA_integer_)
  a <- .lcqc_analysis_row(con, of)
  g <- .lcqc_valid_group(con, a$group_id)
  if (is.null(g)) return(NA_integer_)
  txt <- paste0("member ", .lcqc_a_number(of), " superseded by re-processing ", .lcqc_a_number(by),
                if (!.lcqc_blank(reason)) paste0(": ", .lcqc_clean_text(reason)))
  .lcqc_group_invalidate_con(con, ctx, g$group_id, txt)
  .lcqc_id(g$group_id)
}

#The other direction (review of the WP1 follow-up, finding 3): an analysis 'x' that was re-processed becomes current
#again when its re-processing 'by' is unlinked from it, re-pointed elsewhere or invalidated. When x is then a current
#column test of a column and version with a valid replicate group that does not hold it, that group no longer holds
#every current injection (no selection of injections, R4), so it is invalidated in the same transaction (reason
#"A-000412 current again (re-processing A-000415 ...): <reason>"; its members go back to their own automatic
#verdicts; inside a write, the caller recomputes the column). Returns the group ids invalidated (integer(0): none).
.lcqc_group_current_again_con <- function(con, ctx, x, by, why, reason = NULL) {
  if (is.null(x) || !length(x) || is.na(x)) return(integer())
  a <- DBI::dbGetQuery(con, paste0("SELECT a.analysis_id, a.column_id, a.group_id,
                                           COALESCE(e.version_id, a.method_version_id) AS version_id
                                      FROM analysis a LEFT JOIN evaluation e ON e.eval_id = a.eval_id
                                     WHERE a.analysis_id = ? AND a.purpose = 'column_test' AND a.column_id IS NOT NULL
                                       AND ", .lcqc_sql_current("a")), params = list(.lcqc_id(x)))
  if (!nrow(a) || is.na(a$version_id)) return(integer())
  gs <- DBI::dbGetQuery(con, "SELECT group_id FROM replicate_group WHERE column_id = ? AND method_version_id = ?
                                AND invalidated_at IS NULL ORDER BY group_id",
                        params = list(.lcqc_id(a$column_id), .lcqc_id(a$version_id)))$group_id
  gs <- setdiff(gs, a$group_id)
  txt <- paste0(.lcqc_a_number(x), " current again (re-processing ", .lcqc_a_number(by), " ", why, ")",
                if (!.lcqc_blank(reason)) paste0(": ", .lcqc_clean_text(reason)))
  for (g in gs) .lcqc_group_invalidate_con(con, ctx, g, txt)
  as.integer(gs)
}
