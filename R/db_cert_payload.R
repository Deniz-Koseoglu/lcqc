#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CERTIFICATE BASIS, RULES AND PAYLOAD (Phase 3 WP4, design/phase3_certificates_spec.md 5.5, 5.6, 5.7): what a column
# certificate rests on (the basis: one analysis or one replicate group with its current evaluation), the rules
# checked at request and again at approval (.lcqc_cert_rules), and the payload: the language-neutral canonical JSON
# of everything a certificate prints, built only from database rows (never from the analysis file's state, so the
# hand edits of peaks, which live in the file, never reach it).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The verification code of a payload hash: the first 10 hex digits upper case as XXXX-XXXX-XX (12 digits,
# XXXX-XXXX-XXXX, on a clash).
.lcqc_cert_verify_code <- function(sha, digits = 10L) {
  h <- toupper(substr(sha, 1, digits))
  if (digits == 12L) paste(substr(h, 1, 4), substr(h, 5, 8), substr(h, 9, 12), sep = "-")
  else paste(substr(h, 1, 4), substr(h, 5, 8), substr(h, 9, 10), sep = "-")
}

# The date of a stored time in the company time zone ('YYYY-MM-DD'): a UTC time ('...Z') is converted; a local
# time as written (no zone) keeps its date.
.lcqc_cert_day <- function(x, tz = "UTC") {
  x <- .lcqc_txt1(x)
  if (is.na(x)) return(NA_character_)
  if (grepl("Z$", x)) {
    t <- as.POSIXct(sub("Z$", "", sub("T", " ", x)), tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
    if (!is.na(t)) return(format(t, "%Y-%m-%d", tz = tz))
  }
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)) substr(x, 1, 10) else NA_character_
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Basis
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The basis of a column certificate (inside a transaction): basis NULL = the column's deciding analysis (its valid
# replicate group when it is in one), else an analysis (id, uid, "A-000124") or a group ("G-000034", uid). Returns
# list(column_id, analyses (rows), group (row or NULL), eval (the deciding evaluation row: the group's, else the
# analysis's), member_evals (the analyses' own current evaluations), version_id, problems (rule rows)).
.lcqc_cert_basis_con <- function(con, column_id, basis = NULL) {
  probs <- .lcqc_cert_rule_rows()
  no <- function(code, params = list(), rule = "basis") {
    probs <<- rbind(probs, .lcqc_cert_rule_rows(rule, code, "refuse", list(params)))
  }
  out <- list(column_id = column_id, analyses = NULL, group = NULL, eval = NULL, member_evals = NULL, version_id = NA)
  aid <- NA
  gid <- NA
  if (is.null(basis) || (length(basis) == 1L && is.na(basis))) {
    aid <- .lcqc_db_deciding(con, column_id)$analysis_id
    if (is.na(aid)) { no("basis_missing"); out$problems <- probs; return(out) }
  } else if (.lcqc_is_group_ref(con, basis)) {
    gid <- .lcqc_group_ref(con, basis)
  } else {
    aid <- .lcqc_a_ref(con, basis)
  }
  if (!is.na(aid)) {
    a <- .lcqc_q(con, "SELECT * FROM analysis WHERE analysis_id = ?", aid)
    if (!.lcqc_same(a$column_id, column_id) || !identical(a$purpose, "column_test")) {
      no("basis_other_column", list(analysis = .lcqc_a_number(aid)))
      out$problems <- probs
      return(out)
    }
    g <- .lcqc_valid_group(con, a$group_id)
    if (!is.null(g)) gid <- g$group_id
  }
  if (!is.na(gid)) {
    g <- .lcqc_q(con, "SELECT * FROM replicate_group WHERE group_id = ?", gid)
    if (!.lcqc_same(g$column_id, column_id)) {
      no("basis_other_column", list(analysis = .lcqc_g_number(gid)))
      out$problems <- probs
      return(out)
    }
    if (!is.na(g$invalidated_at)) no("group_invalid", list(group = .lcqc_g_number(gid)))
    an <- .lcqc_q(con, "SELECT * FROM analysis WHERE group_id = ? AND invalidated_at IS NULL
                        ORDER BY injection_no, saved_at, analysis_id", gid)
    out$group <- g
    ev_id <- g$eval_id
  } else {
    an <- a
    ev_id <- a$eval_id
  }
  out$analyses <- an
  for (i in seq_len(nrow(an))) {
    if (!is.na(an$invalidated_at[i])) no("basis_invalidated", list(analysis = .lcqc_a_number(an$analysis_id[i])))
    rp <- .lcqc_q(con, "SELECT analysis_id FROM analysis WHERE reprocess_of = ? AND invalidated_at IS NULL", an$analysis_id[i])
    if (nrow(rp)) no("basis_reprocessed", list(analysis = .lcqc_a_number(an$analysis_id[i])))
  }
  if (!is.null(ev_id) && length(ev_id) && !is.na(ev_id)) {
    out$eval <- .lcqc_q(con, "SELECT * FROM evaluation WHERE eval_id = ?", ev_id)
    out$version_id <- out$eval$version_id
  }
  if (is.na(out$version_id)) out$version_id <- an$method_version_id[1]
  # (the match of each analysis against the version the certificate names: the evaluation's, which may differ from
  # the version the analysis was recorded with; review 1 of WP4, findings 1 and 6)
  out$method_match <- vapply(seq_len(nrow(an)), function(i) .lcqc_cert_method_match(con, an[i, , drop = FALSE], out$version_id),
                             integer(1))
  me <- an$eval_id[!is.na(an$eval_id)]
  out$member_evals <- if (length(me)) DBI::dbGetQuery(con, paste0("SELECT * FROM evaluation WHERE eval_id IN (",
                                                                  .lcqc_id_list(me), ") ORDER BY eval_id")) else NULL
  out$problems <- probs
  out
}

# The method match of analysis row 'a' against method version 'version_id' (the version a certificate names): 1 when
# the test was run with that version's settings, 0 when not, NA without a version. The analysis's own match when it
# was recorded with that version; else 1 when it matched its own version and that version's settings are the same
# (the same settings hash; for a version with named peaks the same method as the record step compares it, peak
# numbers and specification texts left out: lcqc_method_match(named = TRUE)), or when its settings hash is that
# version's (as LCQC 1.3.0 compared, for a test saved without a method version); else 0 (a deviation is needed).
.lcqc_cert_method_match <- function(con, a, version_id) {
  if (is.null(version_id) || !length(version_id) || is.na(version_id)) return(NA_integer_)
  own <- .lcqc_num1(a$method_version_id)
  if (!is.na(own) && own == version_id) return(if (isTRUE(a$method_match == 1L)) 1L else 0L)
  v <- .lcqc_q(con, "SELECT settings_sha256, settings_json FROM method_version WHERE version_id = ?", version_id)
  vs <- if (nrow(v)) .lcqc_txt1(v$settings_sha256) else NA_character_
  if (is.na(vs)) return(0L)
  if (!is.na(own) && isTRUE(a$method_match == 1L)) {
    o <- .lcqc_q(con, "SELECT settings_sha256, settings_json FROM method_version WHERE version_id = ?", own)
    if (identical(.lcqc_txt1(o$settings_sha256), vs)) return(1L)
    named <- nrow(.lcqc_q(con, "SELECT 1 FROM method_peak WHERE version_id = ? LIMIT 1", version_id)) > 0
    if (named && nrow(o)) {
      js <- function(x) tryCatch(jsonlite::fromJSON(.lcqc_txt1(x), simplifyVector = FALSE), error = function(e) NULL)
      os <- js(o$settings_json); cs <- js(v$settings_json)
      if (is.list(os) && is.list(cs) && isTRUE(lcqc_method_match(os, cs, named = TRUE) == 1)) return(1L)
    }
  }
  if (identical(.lcqc_txt1(a$settings_sha256), vs)) 1L else 0L
}

# The identity of a basis as stored in cert_request.basis_json and compared again at approval.
.lcqc_cert_basis_identity <- function(con, b) {
  if (is.null(b$analyses) || !nrow(b$analyses)) return(NULL)
  col <- .lcqc_q(con, "SELECT uid FROM lc_column WHERE column_id = ?", b$column_id)$uid
  mv <- if (is.na(b$version_id)) NA_character_ else .lcqc_q(con, "SELECT uid FROM method_version WHERE version_id = ?", b$version_id)$uid
  list(column = col, analyses = as.list(b$analyses$uid), group = if (!is.null(b$group)) b$group$uid else NA,
       evaluation = if (!is.null(b$eval)) b$eval$uid else NA,
       results_sha256 = if (!is.null(b$eval)) b$eval$results_sha256 else NA,
       member_evaluations = if (!is.null(b$member_evals)) as.list(b$member_evals$uid) else list(),
       method_version = mv)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Specification rows of the basis evaluation (the limits actually applied) and the firm rule
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The specification rows of an evaluation, with the fields of the set applied (a one-off specification's own limits,
# decimals, rule, unit, severity, labels and on_certificate; 2.3, Q11): the method_spec columns, the result columns
# (value, value_printed, limit_lower, limit_upper, pass, problem, detail) and the peak names and lineages.
.lcqc_cert_spec_rows <- function(con, ev) {
  if (is.null(ev) || !nrow(ev)) return(NULL)
  tab <- if (!is.na(ev$group_id)) "replicate_spec_result" else "analysis_spec_result"
  r <- .lcqc_q(con, sprintf("SELECT r.value, r.value_printed, r.limit_lower, r.limit_upper, r.pass, r.problem, r.detail,
                                    s.spec_id, s.uid AS spec_uid, s.seq, s.metric, s.scope,
                                    p1.name AS peak_name, p1.name_ru AS peak_name_ru, p1.name_tr AS peak_name_tr,
                                    p1.lineage_uid AS peak_lineage, p2.name AS peak2_name, p2.name_ru AS peak2_name_ru,
                                    p2.name_tr AS peak2_name_tr, p2.lineage_uid AS peak2_lineage
                               FROM %s r JOIN method_spec s ON s.spec_id = r.spec_id
                               LEFT JOIN method_peak p1 ON p1.peak_id = s.peak_id
                               LEFT JOIN method_peak p2 ON p2.peak_id = s.peak2_id
                              WHERE r.eval_id = ? ORDER BY s.seq, s.spec_id", tab), ev$eval_id)
  if (!nrow(r)) return(r)
  def <- .lcqc_method_def_con(con, ev$version_id)
  ap <- .lcqc_spec_set_apply(def$specs, ev$spec_json)
  k <- match(r$spec_id, ap$spec_id)
  for (f in c(.lcqc_spec_edit_fields)) r[[f]] <- ap[[f]][k]
  r <- r[order(r$seq, r$spec_id), , drop = FALSE]
  rownames(r) <- NULL
  r
}

# The firm rule (Q4), judged as printed: TRUE when the printed value of a specification row lies inside its printed
# limits (the limits rounded half up to the row's decimals, as lcqc_spec_format() prints them; inclusive or exclusive
# as specified) and the printed value is the value rounded half up to those decimals. 's' is a list with printed,
# value, decimals, lower, upper, lower_incl, upper_incl, rule (limit_rule), limit_upper, n and rule_b, as in a payload's
# 'specs'. The one judge of the rule: the request and approval rules (.lcqc_cert_conform_bad) and the drawing code
# (.cert_spec_rows) both call it (review 1 of WP4, finding 3: they judged differently).
.lcqc_cert_inside_printed <- function(s) {
  p <- suppressWarnings(as.numeric(.cert_t1(s$printed)))
  if (is.na(p)) return(FALSE)
  rule <- .cert_t1(s$rule) %|na|% "fixed"
  d <- .cert_n1(s$decimals)
  if (is.na(d)) d <- if (rule != "fixed") 2 else 0
  v <- .cert_n1(s$value)
  if (!is.na(v)) {
    redo <- suppressWarnings(as.numeric(.lcqc_spec_printed(v, d)))
    if (!is.na(redo) && abs(redo - p) > 1e-9 * max(1, abs(p))) return(FALSE)
  }
  lo <- .cert_n1(s$lower)
  hi <- .cert_n1(s$upper)
  if (rule != "fixed") {
    l6 <- hi
    lo <- NA_real_
    hi <- .cert_n1(s$limit_upper)
    n <- .cert_n1(s$n)
    if (is.na(hi) && !is.na(n)) hi <- tryCatch(lcqc_rsd_limit(rule, n, b = .cert_n1(s$rule_b), limit6 = l6)$limit,
                                               error = function(e) NA_real_)
    if (is.na(hi) && rule == "jp_reduced") hi <- l6
  }
  pr <- function(x) if (is.na(x)) NA_real_ else as.numeric(.lcqc_spec_printed(x, d))
  lo <- pr(lo)
  hi <- pr(hi)
  incl <- function(x) !isFALSE(as.logical(unlist(x)[1]))
  tol <- 1e-9 * max(1, abs(p))
  ok_lo <- is.na(lo) || (if (incl(s$lower_incl)) p >= lo - tol else p > lo + tol)
  ok_hi <- is.na(hi) || (if (incl(s$upper_incl)) p <= hi + tol else p < hi - tol)
  ok_lo && ok_hi
}

# The firm rule (Q4) on specification rows (.lcqc_cert_spec_rows(): value, value_printed, decimals, lower, upper or
# limit_lower, limit_upper, lower_incl, upper_incl, limit_rule, rule_b, detail): a row that would print a pass word must
# be inside its printed limits, judged as printed (.lcqc_cert_inside_printed). Returns the rows that break it.
.lcqc_cert_conform_bad <- function(r) {
  if (is.null(r) || !nrow(r)) return(integer())
  col <- function(k, i, alt = NULL) {
    if (k %in% names(r)) r[[k]][i] else if (!is.null(alt) && alt %in% names(r)) r[[alt]][i] else NA
  }
  bad <- integer()
  for (i in seq_len(nrow(r))) {
    if (!isTRUE(r$pass[i] == 1L)) next
    if (is.na(r$value[i])) { bad <- c(bad, i); next }
    det <- if ("detail" %in% names(r)) .lcqc_json_read(r$detail[i], simplify = FALSE) else NULL
    s <- list(printed = r$value_printed[i], value = r$value[i], decimals = r$decimals[i],
              lower = col("lower", i, "limit_lower"), upper = col("upper", i, "limit_upper"),
              lower_incl = col("lower_incl", i), upper_incl = col("upper_incl", i), rule = col("limit_rule", i),
              limit_upper = col("limit_upper", i), n = det$n, rule_b = col("rule_b", i))
    if (!.lcqc_cert_inside_printed(s)) bad <- c(bad, i)
  }
  bad
}

# The rule rows without repeats: the same rule, code, state and parameters once (an expired test mix of two
# injections), but two rows with different parameters both kept (review 1 of WP4, doubt 1: two analyses
# re-processed were one row).
.lcqc_cert_rows_unique <- function(rows) {
  if (!nrow(rows)) return(rows)
  key <- paste(rows$rule, rows$code, rows$state,
               vapply(rows$params, function(p) .lcqc_canonical_json(p %||% list()), ""), sep = "\r")
  rows[!duplicated(key), , drop = FALSE]
}

# The lookup URL of a column certificate as long as it can print (the verification code with 12 digits, the number of
# the request or the longest of the column number format), in bytes: the QR code holds at most 213 (version 10-M,
# 5.7). NA without a URL template.
.lcqc_cert_lookup_bytes <- function(con, column_id, url_template, number = NA, revision = 0L) {
  u <- .lcqc_txt1(url_template)
  if (is.na(u) || !nzchar(u)) return(NA_integer_)
  col <- .lcqc_q(con, "SELECT c.uid, c.serial, p.part_number, l.lot_number FROM lc_column c JOIN product p ON
                       p.product_id = c.product_id LEFT JOIN lot l ON l.lot_id = c.lot_id WHERE c.column_id = ?", column_id)
  if (is.na(.lcqc_txt1(number))) {
    # (the counter is padded to its width, so the first number is as long as any)
    m <- .lcqc_cert_meta(con)
    number <- tryCatch(.lcqc_cert_number_format(m$format_column, 1L, Sys.time(), m$company_tz)$number,
                       error = function(e) "")
  }
  pl <- list(lookup = list(url_template = u, values = list(serial = col$serial, part_number = col$part_number,
                                                            lot = .lcqc_txt1(col$lot_number), number = number,
                                                            revision = as.integer(revision), uid = col$uid)))
  nchar(.lcqc_cert_lookup_url(pl, "XXXX-XXXX-XXXX"), type = "bytes")
}
.lcqc_cert_qr_max_bytes <- 213L

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The rules (5.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A request as the rules read it: list(kind, column_id, basis (as given), langs, deviation (list(ref, reason) or
# NULL), acks (named list), reason, supersedes_id, request_id (a pending request being approved: not counted as
# "already requested"), tversion_id (its template version: another approved since refuses, template_changed),
# number and revision (its number, for the length of the lookup URL)), requested_by (the login of the requester, for the
# four-eyes rule of manual peak edits; NULL: not known).
.lcqc_cert_request_in <- function(kind = "column_certificate", column_id, basis = NULL, langs = NULL, deviation = NULL,
                                  acks = list(), reason = NULL, supersedes_id = NULL, request_id = NULL, tversion_id = NULL,
                                  number = NA_character_, revision = 0L, requested_by = NULL) {
  list(kind = kind, column_id = column_id, basis = basis, langs = langs, deviation = deviation, acks = acks %||% list(),
       reason = .lcqc_db_reason(reason), supersedes_id = supersedes_id, request_id = request_id, tversion_id = tversion_id,
       number = number, revision = revision, requested_by = requested_by)
}

# The deviation of a request: NULL, or list(ref, reason) cleaned (either part may be NA: refused by the rules).
.lcqc_cert_deviation_in <- function(deviation) {
  if (is.null(deviation) || !length(deviation)) return(NULL)
  d <- as.list(deviation)
  ref <- .lcqc_clean_text(.lcqc_txt1(d$ref %||% d[[1]]))[1]
  rs <- .lcqc_db_reason(d$reason %||% (if (length(d) > 1L) d[[2]]))
  list(ref = ref, reason = rs %||% NA_character_)
}

# The languages of a request: a character vector of rendition codes (NULL / empty: none).
.lcqc_cert_langs_in <- function(langs) {
  if (is.null(langs) || !length(langs)) return(character())
  l <- trimws(tolower(unlist(strsplit(as.character(unlist(langs)), ",", fixed = TRUE))))
  unique(l[nzchar(l)])
}

# The rules of a column certificate request (5.5), inside a transaction. Returns the rule rows (rule, code, state,
# params) with attr(, "basis") (.lcqc_cert_basis_con) and attr(, "template") (the template version row) and
# attr(, "specs") (the spec rows). State 'ok' rows name the rules that passed (rule = code), 'warn' rows a rule passed
# with a reason or a deviation, 'refuse' rows what stops the request.
.lcqc_cert_rules <- function(con, request) {
  rows <- .lcqc_cert_rule_rows()
  put <- function(rule, code, state = "refuse", params = list()) {
    rows <<- rbind(rows, .lcqc_cert_rule_rows(rule, code, state, list(params)))
  }
  meta <- .lcqc_cert_meta(con)
  if (!identical(request$kind, "column_certificate")) {
    put("basis", "lot_certificate")
    return(rows)
  }
  cid <- request$column_id
  dev <- request$deviation
  dev_ok <- !is.null(dev) && !is.na(dev$ref) && !is.na(dev$reason)
  col <- .lcqc_q(con, "SELECT c.*, l.status AS lot_status, pl.status AS parent_status FROM lc_column c
                       LEFT JOIN lot l ON l.lot_id = c.lot_id LEFT JOIN lot pl ON pl.lot_id = l.parent_lot_id
                       WHERE c.column_id = ?", cid)

  # 1. basis current and recorded for this column; 2. automatic pass, deciding analysis in the basis
  b <- .lcqc_cert_basis_con(con, cid, request$basis)
  if (nrow(b$problems)) rows <- rbind(rows, b$problems)
  if (!is.null(b$analyses) && nrow(b$analyses)) {
    src <- if (!is.null(b$group)) b$group$verdict_source else b$analyses$verdict_source[1]
    verdict <- if (!is.null(b$group)) b$group$verdict else b$analyses$verdict[1]
    if (is.null(b$eval)) {
      put("verdict", "no_evaluation")
    } else {
      if (!identical(src, "auto")) put("verdict", "verdict_source", params = list(source = src %|na|% "none"))
      if (identical(b$eval$auto_verdict, "fail")) put("verdict", "not_passed")
      else if (!identical(b$eval$auto_verdict, "pass")) put("verdict", "incomplete")
      if (!identical(verdict, "pass")) put("verdict", "verdict_not_pass")
    }
    dec <- .lcqc_db_deciding(con, cid)$analysis_id
    if (!is.na(dec) && !(dec %in% b$analyses$analysis_id)) put("verdict", "newer_test", params = list(analysis = .lcqc_a_number(dec)))
  }
  if (!any(rows$rule == "basis")) put("basis", "basis", "ok")
  if (!any(rows$rule == "verdict")) put("verdict", "verdict", "ok")

  # 3. blocking flags acknowledged (evaluations, batch items, the request)
  if (!is.null(b$analyses) && nrow(b$analyses)) {
    evs <- rbind(if (!is.null(b$eval)) b$eval[, c("flags", "acks")], if (!is.null(b$member_evals)) b$member_evals[, c("flags", "acks")])
    flags <- unique(unlist(lapply(evs$flags, .lcqc_eval_flags_of)))
    acked <- unique(unlist(lapply(evs$acks, function(x) names(.lcqc_json_read(x, simplify = FALSE) %||% list()))))
    bi <- .lcqc_q(con, paste0("SELECT flags, acks FROM batch_item WHERE analysis_id IN (", .lcqc_id_list(b$analyses$analysis_id), ")"))
    flags <- unique(c(flags, unlist(lapply(bi$flags, .lcqc_eval_flags_of))))
    flags <- flags[!grepl("^error:", flags)]
    acked <- unique(c(acked, unlist(lapply(bi$acks, function(x) names(.lcqc_json_read(x, simplify = FALSE) %||% list()))),
                      names(request$acks)))
    blocking <- lcqc_flags()$flag[lcqc_flags()$blocking]
    open <- flags[sub(":.*$", "", flags) %in% blocking & !(flags %in% acked)]
    if (length(open)) put("flags", "unacknowledged", params = list(flags = as.list(open)))
    # (PE Q5: with cert_four_eyes, manual peak edits that turned a fail into a pass need an acknowledgement by a login
    # other than the editors: of an evaluation (its evaluated_by) or of the request (its requester))
    if (!length(open) && "peak_edit" %in% flags) {
      fe <- .lcqc_cert_four_eyes_edit(con, rbind(if (!is.null(b$eval)) b$eval, if (!is.null(b$member_evals)) b$member_evals),
                                      request)
      if (!is.null(fe)) put("flags", "four_eyes_edit", params = list(login = fe))
    }
  }
  if (!any(rows$rule == "flags")) put("flags", "flags", "ok")

  # 4. the column and its lot
  if (col$status %in% c("scrapped", "void")) put("column", "column_status", params = list(status = col$status))
  if (identical(col$lot_status, "blocked") || identical(col$parent_status, "blocked")) {
    if (is.null(request$reason)) put("column", "lot_blocked") else put("column", "lot_blocked", "warn")
  }
  if (col$status %in% c("shipped", "returned")) {
    if (is.null(request$reason)) put("column", "shipped_reason") else put("column", "shipped_reason", "warn")
  }
  if (!any(rows$rule == "column")) put("column", "column", "ok")

  # 5. the method version and a deviation
  if (!is.null(dev)) {
    if (!dev_ok) put("method", "deviation_incomplete")
  }
  # (against the version the certificate names, the evaluation's: a test recorded with another version, or saved by
  # LCQC 1.3.0 without one, matches when its settings are that version's; review 1 of WP4, findings 1 and 6)
  if (!is.null(b$analyses) && nrow(b$analyses)) {
    if (is.na(b$version_id)) put("method", "no_method_version")
    else if (!all(b$method_match %in% 1L)) {
      if (dev_ok) put("method", "method_mismatch", "warn") else put("method", "method_mismatch")
    }
  }
  if (!any(rows$rule == "method")) put("method", "method", "ok")

  # 6. the test mix in date on the test date; instrument qualification only when required (Q10)
  tz <- meta$company_tz
  if (!is.null(b$analyses) && nrow(b$analyses)) {
    for (i in seq_len(nrow(b$analyses))) {
      a <- b$analyses[i, , drop = FALSE]
      day <- .lcqc_cert_day(a$injected_at, tz) %|na|% .lcqc_cert_day(a$saved_at, tz)
      if (!is.na(a$test_mix_id)) {
        ex <- .lcqc_q(con, "SELECT expires_on FROM test_mix WHERE test_mix_id = ?", a$test_mix_id)$expires_on
        if (length(ex) && !is.na(ex) && !is.na(day) && ex < day) {
          put("materials", "test_mix_expired", if (dev_ok) "warn" else "refuse", list(expires_on = ex))
        }
      }
      q <- .lcqc_instrument_qualification(con, a$instrument_id, on = if (is.na(day)) Sys.Date() else as.Date(day))
      if (!is.null(q) && meta$require_qualification) {
        put("materials", q$code, if (dev_ok) "warn" else "refuse", list(qualified_until = q$qualified_until))
      }
    }
    rows <- .lcqc_cert_rows_unique(rows)
  }
  if (!any(rows$rule == "materials")) put("materials", "materials", "ok")

  # 7. an approved template and the languages it allows
  tv <- .lcqc_cert_template_for_con(con, cid, b$version_id)
  langs <- .lcqc_cert_langs_in(request$langs)
  if (is.null(tv)) {
    put("template", "no_template")
  } else {
    val <- lcqc_template_validate(tv$layout_json, kind = "column")
    if (!val$ok) put("template", "template_invalid", params = list(problems = val$problems$message[val$problems$severity == "error"]))
    attr(tv, "layout") <- val$layout
    if (!length(langs)) langs <- val$layout$languages$default
    unk <- setdiff(langs, lcqc_db_codes()$cert_lang)
    if (length(unk)) put("template", "lang_unknown", params = list(langs = as.list(unk)))
    na <- setdiff(intersect(langs, lcqc_db_codes()$cert_lang), val$layout$languages$allowed)
    if (length(na)) put("template", "lang_not_allowed", params = list(langs = as.list(na)))
    # (a request is drawn with the template version it was made under: another one approved since refuses, so that
    # the certificate's template version is the one its payload holds; review 1 of WP4, finding 2)
    if (!is.null(request$tversion_id) && !is.na(request$tversion_id) && !.lcqc_same(tv$tversion_id, request$tversion_id)) {
      put("template", "template_changed")
    }
    # (the QR code holds at most 213 bytes, version 10-M (5.7), so that its modules stay large enough to scan)
    qr_on <- isTRUE(val$layout$lookup$qr) && any(vapply(val$layout$blocks, function(x) identical(x$type, "qr"), logical(1)))
    nb <- if (qr_on) .lcqc_cert_lookup_bytes(con, cid, val$layout$lookup$url, request$number, request$revision %||% 0L) else NA
    if (!is.na(nb) && nb > .lcqc_cert_qr_max_bytes) {
      put("template", "lookup_too_long", params = list(bytes = nb, max = .lcqc_cert_qr_max_bytes))
    }
  }
  if (!length(langs)) put("template", "no_langs")
  if (!any(rows$rule == "template")) put("template", "template", "ok")

  # 8. no other certificate and no other pending request (a reissue: the certificate it supersedes is issued)
  iss <- .lcqc_q(con, "SELECT document_id, number, revision FROM document WHERE column_id = ? AND kind = 'column_certificate'
                       AND status = 'issued'", cid)
  if (is.null(request$supersedes_id)) {
    if (nrow(iss)) put("unique", "already_issued", params = list(number = iss$number[1]))
  } else {
    s <- .lcqc_q(con, "SELECT number, status, column_id FROM document WHERE document_id = ?", request$supersedes_id)
    if (!identical(s$status, "issued") || !.lcqc_same(s$column_id, cid)) {
      put("unique", "not_issued", params = list(number = s$number, status = s$status))
    }
  }
  pend <- .lcqc_q(con, "SELECT request_id, number FROM cert_request WHERE column_id = ? AND status = 'pending'", cid)
  if (!is.null(request$request_id)) pend <- pend[pend$request_id != request$request_id, , drop = FALSE]
  if (nrow(pend)) put("unique", "already_requested", params = list(number = pend$number[1]))
  if (!any(rows$rule == "unique")) put("unique", "unique", "ok")

  # the firm rule: never a pass word beside a value outside its printed limit
  sp <- .lcqc_cert_spec_rows(con, b$eval)
  spc <- if (!is.null(sp) && nrow(sp)) sp[sp$on_certificate %in% 1L, , drop = FALSE] else NULL
  for (i in .lcqc_cert_conform_bad(spc)) {
    put("specs", "conform_mismatch", params = list(spec = paste0(spc$metric[i], if (!is.na(spc$peak_name[i])) paste0(" ", spc$peak_name[i]))))
  }
  if (!any(rows$rule == "specs")) put("specs", "specs", "ok")

  rows <- .lcqc_cert_rows_unique(rows)
  rownames(rows) <- NULL
  attr(rows, "basis") <- b
  attr(rows, "template") <- tv
  attr(rows, "langs") <- langs
  attr(rows, "specs") <- sp
  rows
}

# Four-eyes of manual peak edits in rule 3 (PE Q5): evs the basis evaluations (rows of evaluation), request as the
# rules read it (requested_by, when known, is the requester of its acks; unknown counts as an editor). Returns the
# editor's login when every acknowledgement of peak_edit of an evaluation whose edits turned a fail into a pass comes
# from an editor; NULL otherwise (also with cert_four_eyes off). The acknowledgements counted for an analysis are its
# own, the replicate group's (an evaluation with a group_id among evs) and the request's.
.lcqc_cert_four_eyes_edit <- function(con, evs, request) {
  if (!is.data.frame(evs) || !nrow(evs) || !"flag_detail" %in% names(evs)) return(NULL)
  if (!isTRUE(.lcqc_cert_meta(con)$four_eyes)) return(NULL)
  acked <- function(i) {
    ak <- .lcqc_json_read(evs$acks[i], simplify = FALSE)
    is.list(ak) && "peak_edit" %in% names(ak)
  }
  gi <- if ("group_id" %in% names(evs)) which(!is.na(evs$group_id)) else integer()
  group_ackers <- as.list(evs$evaluated_by[gi[vapply(gi, acked, logical(1))]])
  for (i in seq_len(nrow(evs))) {
    d <- .lcqc_json_read(evs$flag_detail[i], simplify = FALSE)
    pe <- if (is.list(d)) d$peak_edit else NULL
    if (!is.list(pe) || !isTRUE(pe$fail_to_pass)) next
    by <- as.character(unlist(pe$by))
    editor <- function(login) {
      if (is.null(login) || !length(login) || is.na(login[1])) return(if (length(by)) by[1] else "?")
      hit <- by[vapply(by, function(x) .lcqc_login_same(x, login), logical(1))]
      if (length(hit)) hit[1] else NULL
    }
    ackers <- if (i %in% gi) list() else group_ackers
    if (acked(i)) ackers <- c(ackers, list(evs$evaluated_by[i]))
    if ("peak_edit" %in% names(request$acks)) ackers <- c(ackers, list(request$requested_by %||% NA_character_))
    if (!length(ackers)) next
    hits <- lapply(ackers, editor)
    if (all(!vapply(hits, is.null, logical(1)))) return(hits[[1]])
  }
  NULL
}

# The approval rules (5.5): the approving login is an active signatory; with cert_four_eyes it differs from the
# requester's and from the login that saved each basis analysis. Self-approval is otherwise allowed and recorded
# (Q2), also with a deviation. Returns rule rows with attr(, "signatory") and attr(, "self_approved").
.lcqc_cert_approval_rules <- function(con, req, login, basis = NULL) {
  rows <- .lcqc_cert_rule_rows()
  put <- function(code, state = "refuse", params = list()) {
    rows <<- rbind(rows, .lcqc_cert_rule_rows("approval", code, state, list(params)))
  }
  s <- .lcqc_cert_signatory(con, login)
  if (is.null(s)) put("not_signatory", params = list(login = login))
  same <- function(a, b) !is.na(a) && !is.na(b) && identical(tolower(trimws(a)), tolower(trimws(b)))
  # (self-approval: the approver requested the certificate or saved a test it rests on, the persons four-eyes
  # excludes; review 1 of WP4, doubt 3)
  savers <- if (!is.null(basis$analyses)) unique(stats::na.omit(c(basis$analyses$created_by, basis$analyses$saved_by))) else character()
  hit <- c(if (same(login, req$requested_by)) req$requested_by, savers[vapply(savers, function(x) same(login, x), logical(1))])
  self <- length(hit) > 0L
  if (.lcqc_cert_meta(con)$four_eyes) {
    if (length(hit)) put("four_eyes", params = list(login = hit[1]))
  } else if (self) {
    put("self_approved", "warn")
  }
  if (!any(rows$state == "refuse") && !any(rows$code == "self_approved")) put("approval", "ok")
  attr(rows, "signatory") <- s
  attr(rows, "self_approved") <- self
  rows
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Payload (5.6)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A finite number or NULL (for the JSON).
.lcqc_pl_num <- function(x) { x <- suppressWarnings(as.numeric(x)); if (!length(x) || is.na(x[1]) || !is.finite(x[1])) NULL else x[1] }
# A text or NULL.
.lcqc_pl_txt <- function(x) { x <- .lcqc_txt1(x); if (is.na(x)) NULL else x }
# A name in every language (a missing translation falls back to the English one).
.lcqc_pl_names <- function(en, ru = NA, tr = NA) {
  en <- .lcqc_txt1(en)
  if (is.na(en)) return(NULL)
  list(en = en, ru = .lcqc_txt1(ru) %|na|% en, tr = .lcqc_txt1(tr) %|na|% en)
}
# A value with its printed form ('.' decimal point, rounded half up to 'decimals'), or NULL.
.lcqc_pl_value <- function(v, decimals) {
  v <- .lcqc_pl_num(v)
  if (is.null(v)) return(NULL)
  list(value = v, printed = .lcqc_spec_printed(v, decimals))
}

# The values of the named peaks of one analysis under its evaluation 'eval_id': one row per method peak with seq,
# lineage, role, names, on_certificate, conc, peak_no, rt, k, N, Nm, asym, Rs, Rs_named (the adjacent earlier peak is
# named), alpha, area, area_pct, height.
.lcqc_cert_peak_values <- function(con, aid, eval_id, metrics, length_mm = NA) {
  id <- .lcqc_q(con, "SELECT mp.seq, mp.lineage_uid, mp.role, mp.name, mp.name_ru, mp.name_tr, mp.on_certificate,
                             mp.conc_text, i.peak_no, p.rt, p.area, p.area_pct, p.height
                        FROM analysis_ident i JOIN method_peak mp ON mp.peak_id = i.peak_id
                        LEFT JOIN analysis_peak p ON p.analysis_id = ? AND p.peak_no = i.peak_no
                       WHERE i.eval_id = ? ORDER BY mp.seq, mp.peak_id", aid, eval_id)
  res <- .lcqc_q(con, "SELECT metric, peak_no, peak2_no, value FROM analysis_result WHERE analysis_id = ?", aid)
  one <- function(m, p) {
    if (is.na(m) || is.na(p)) return(NA_real_)
    v <- res$value[res$metric == m & res$peak_no == p & res$peak2_no == 0L]
    if (length(v)) v[1] else NA_real_
  }
  pair <- function(m, a, b) {
    if (is.na(m) || is.na(a) || is.na(b) || a < 1) return(NA_real_)
    v <- res$value[res$metric == m & ((res$peak_no == a & res$peak2_no == b) | (res$peak_no == b & res$peak2_no == a))]
    if (length(v)) v[1] else NA_real_
  }
  named <- id$peak_no[!is.na(id$peak_no)]
  nm_metric <- if (!is.na(metrics$plate)) sub("^N_", "Nm_", metrics$plate) else NA_character_
  id$k <- vapply(id$peak_no, function(p) one("k", p), 0)
  id$N <- vapply(id$peak_no, function(p) one(metrics$plate, p), 0)
  id$Nm <- vapply(id$peak_no, function(p) one(nm_metric, p), 0)
  if (!is.na(length_mm) && length_mm > 0) {
    miss <- is.na(id$Nm) & !is.na(id$N)
    id$Nm[miss] <- id$N[miss] / (length_mm / 1000)
  }
  id$asym <- vapply(id$peak_no, function(p) one(metrics$asym, p), 0)
  id$Rs <- vapply(id$peak_no, function(p) pair(metrics$res, p - 1L, p), 0)
  id$alpha <- vapply(id$peak_no, function(p) pair("alpha", p - 1L, p), 0)
  id$Rs_named <- !is.na(id$peak_no) & (id$peak_no - 1L) %in% named
  id
}

# The decimals of a peak-table value: the specification's where one exists for that metric and peak (a pair metric
# on its later peak), else the template's.
.lcqc_cert_decimals <- function(spec, metric, lineage, default) {
  if (is.null(spec) || !nrow(spec) || is.na(metric)) return(default)
  k <- if (all(is.na(lineage))) which(spec$metric == metric & spec$scope == "column") else
    which(spec$metric == metric & ((spec$scope == "peak" & spec$peak_lineage %in% lineage) |
                                     (spec$scope == "pair" & spec$peak2_lineage %in% lineage)))
  if (length(k)) as.integer(spec$decimals[k[1]]) else default
}

# The value of a field block's source ('<entity>.<column>' or 'lot_property.<name>') as text, inside a transaction.
.lcqc_cert_field_value <- function(con, source, ids) {
  parts <- strsplit(source, ".", fixed = TRUE)[[1]]
  ent <- parts[1]
  att <- parts[2]
  if (ent == "lot_property") {
    if (is.na(ids$lot_id)) return(NULL)
    p <- .lcqc_q(con, "SELECT value_num, value_text, unit FROM lot_property WHERE lot_id = ? AND name = ?", ids$lot_id, att)
    if (!nrow(p)) return(NULL)
    v <- if (!is.na(p$value_text)) p$value_text else format(p$value_num, digits = 15)
    return(trimws(paste(v, if (!is.na(p$unit)) p$unit else "")))
  }
  tab <- switch(ent, product = c("product", "product_id"), line = c("product_line", "line_id"),
                column = c("lc_column", "column_id"), lot = c("lot", "lot_id"), method = c("method_version", "version_id"),
                instrument = c("instrument", "instrument_id"), test_mix = c("test_mix", "test_mix_id"))
  id <- ids[[tab[2]]]
  if (is.null(id) || is.na(id)) return(NULL)
  if (ent == "method" && att == "name") {
    return(.lcqc_pl_txt(.lcqc_q(con, "SELECT m.name FROM method_version v JOIN test_method m ON m.method_id = v.method_id
                                      WHERE v.version_id = ?", id)$name))
  }
  if (!(att %in% DBI::dbListFields(con, tab[1]))) return(NULL)
  v <- .lcqc_q(con, sprintf("SELECT %s AS v FROM %s WHERE %s = ?", att, tab[1], tab[2]), id)$v
  if (!length(v) || is.na(v)) return(NULL)
  if (is.numeric(v)) format(v, digits = 15) else as.character(v)
}

# The labels a payload stores (5.10: "the payload stores the labels it used"), per language, with the template's
# overrides of the fixed terms.
.lcqc_cert_payload_labels <- function(layout) {
  groups <- c("cert_term", "cert_section", "cert_field", "cert_col", "cert_release", "metric", "unit", "spec_problem",
              "limit_rule", "spec_severity", "peak_role", "auto_verdict")
  out <- list()
  for (l in c("en", "ru", "tr")) {
    g <- lcqc_labels(l, groups)
    g <- lapply(g, as.list)
    ov <- layout$terms[[l]]
    for (k in names(ov)) g$cert_term[[k]] <- ov[[k]]
    out[[l]] <- g
  }
  out
}

# Build the payload of a column certificate (inside a read or write transaction) from the rules' result 'rules'
# (basis, template, langs, specs attributes). number/revision: of the request (NA for a preview); issued_at: the
# approval time (UTC text; NA for a preview); release: list(requested_by, approved_by, approved_name, approved_title
# (by language), self_approved); supersedes: list(number, revision, reason) or NULL; deviation: list(ref, reason) or
# NULL; acks: the request's acknowledgements; request_reason: why (reissue, shipped column, blocked lot).
.lcqc_cert_payload_con <- function(con, db, rules, number = NA, revision = 0L, issued_at = NA, release = list(),
                                   supersedes = NULL, deviation = NULL, acks = list(), request_by = NA) {
  b <- attr(rules, "basis")
  tv <- attr(rules, "template")
  sp <- attr(rules, "specs")
  if (is.null(b$analyses) || !nrow(b$analyses) || is.null(b$eval)) stop("The certificate has no basis to build a payload from.", call. = FALSE)
  if (is.null(tv)) stop("The certificate has no approved template.", call. = FALSE)
  meta <- .lcqc_cert_meta(con)
  tz <- meta$company_tz
  layout <- attr(tv, "layout") %||% lcqc_template_validate(tv$layout_json, kind = "column")$layout
  an <- b$analyses
  a1 <- an[1, , drop = FALSE]
  def <- .lcqc_method_def_con(con, b$version_id)
  v <- def$version
  cond <- def$conditions
  metrics <- list(plate = .lcqc_txt1(v$plate_metric) %|na|% "N_USP", plates_per = .lcqc_txt1(v$plates_per) %|na|% "column",
                  asym = .lcqc_txt1(v$asym_metric) %|na|% "Tf", res = .lcqc_txt1(v$res_metric) %|na|% "Rs_USP")
  col <- .lcqc_q(con, "SELECT c.column_id, c.uid, c.serial, c.status, c.packed_on, c.lot_id, c.product_id, p.part_number,
                              p.name AS product_name, p.phase, p.usp_class, p.length_mm, p.id_mm, p.particle_um, p.pore_A,
                              p.storage_solvent, p.line_id, pl.name AS line_name, l.lot_number, l.status AS lot_status
                         FROM lc_column c JOIN product p ON p.product_id = c.product_id
                         LEFT JOIN product_line pl ON pl.line_id = p.line_id LEFT JOIN lot l ON l.lot_id = c.lot_id
                        WHERE c.column_id = ?", b$column_id)

  # the peaks: one analysis, or the means of the group's injections (with %RSD of tR and area)
  per <- lapply(seq_len(nrow(an)), function(i) .lcqc_cert_peak_values(con, an$analysis_id[i], an$eval_id[i], metrics, col$length_mm))
  pk <- per[[1]]
  if (length(per) > 1L) {
    for (f in c("rt", "k", "N", "Nm", "asym", "Rs", "alpha", "area", "area_pct", "height")) {
      m <- vapply(per, function(d) d[[f]][match(pk$lineage_uid, d$lineage_uid)], numeric(nrow(pk)))
      if (is.null(dim(m))) m <- matrix(m, nrow = nrow(pk))
      pk[[f]] <- apply(m, 1, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
    }
    st <- tryCatch(jsonlite::fromJSON(b$group$stats_json), error = function(e) NULL)
    rsd <- function(q) {
      if (!is.data.frame(st) || !all(c("lineage_uid", "quantity", "rsd") %in% names(st))) return(rep(NA_real_, nrow(pk)))
      s <- st[st$quantity == q, , drop = FALSE]
      s$rsd[match(pk$lineage_uid, s$lineage_uid)]
    }
    pk$rsd_rt <- rsd("rt")
    pk$rsd_area <- rsd("area")
  }
  dd <- layout$decimals
  spc <- if (!is.null(sp) && nrow(sp)) sp[sp$on_certificate %in% 1L, , drop = FALSE] else sp
  t0 <- pk$name[pk$role %in% "void"][1]
  peaks <- lapply(which(pk$on_certificate %in% 1L), function(i) {
    L <- pk$lineage_uid[i]
    dN <- .lcqc_cert_decimals(sp, metrics$plate, L, dd$N)
    list(seq = as.integer(pk$seq[i]), lineage = L, role = pk$role[i], found = !is.na(pk$peak_no[i]),
         peak_no = if (!is.na(pk$peak_no[i])) as.integer(pk$peak_no[i]),
         name = .lcqc_pl_names(pk$name[i], pk$name_ru[i], pk$name_tr[i]), conc = .lcqc_pl_txt(pk$conc_text[i]),
         rt = .lcqc_pl_value(pk$rt[i], .lcqc_cert_decimals(sp, "rt", L, dd$rt)),
         k = .lcqc_pl_value(pk$k[i], .lcqc_cert_decimals(sp, "k", L, dd$k)),
         N = .lcqc_pl_value(pk$N[i], dN),
         Nm = .lcqc_pl_value(pk$Nm[i], .lcqc_cert_decimals(sp, sub("^N_", "Nm_", metrics$plate), L, dN)),
         asym = .lcqc_pl_value(pk$asym[i], .lcqc_cert_decimals(sp, metrics$asym, L, dd$asym)),
         Rs = .lcqc_pl_value(pk$Rs[i], .lcqc_cert_decimals(sp, metrics$res, L, dd$Rs)),
         Rs_adjacent_named = isTRUE(pk$Rs_named[i]),
         alpha = .lcqc_pl_value(pk$alpha[i], .lcqc_cert_decimals(sp, "alpha", L, dd$alpha)),
         area = .lcqc_pl_value(pk$area[i], .lcqc_cert_decimals(sp, "area", L, 2L)),
         area_pct = .lcqc_pl_value(pk$area_pct[i], .lcqc_cert_decimals(sp, "area_pct", L, 2L)),
         height = .lcqc_pl_value(pk$height[i], .lcqc_cert_decimals(sp, "height", L, 2L)),
         rsd_rt = if (!is.null(pk$rsd_rt)) .lcqc_pl_value(pk$rsd_rt[i], .lcqc_cert_decimals(sp, "rsd_rt", L, 2L)),
         rsd_area = if (!is.null(pk$rsd_area)) .lcqc_pl_value(pk$rsd_area[i], .lcqc_cert_decimals(sp, "rsd_area", L, 2L)))
  })

  # the specifications as applied (a one-off set's own limits: Q11), the rows printed on certificates
  specs <- lapply(seq_len(if (is.null(spc)) 0L else nrow(spc)), function(i) {
    r <- spc[i, , drop = FALSE]
    det <- .lcqc_json_read(r$detail, simplify = FALSE)
    list(seq = as.integer(r$seq), uid = r$spec_uid, metric = r$metric, scope = r$scope,
         label = .lcqc_pl_names(r$label, r$label_ru, r$label_tr),
         peak = if (!is.na(r$peak_lineage)) list(lineage = r$peak_lineage, name = .lcqc_pl_names(r$peak_name, r$peak_name_ru, r$peak_name_tr)),
         peak2 = if (!is.na(r$peak2_lineage)) list(lineage = r$peak2_lineage, name = .lcqc_pl_names(r$peak2_name, r$peak2_name_ru, r$peak2_name_tr)),
         lower = .lcqc_pl_num(r$lower), upper = .lcqc_pl_num(r$upper),
         lower_incl = isTRUE(r$lower_incl == 1L), upper_incl = isTRUE(r$upper_incl == 1L),
         limit_lower = .lcqc_pl_num(r$limit_lower), limit_upper = .lcqc_pl_num(r$limit_upper),
         decimals = as.integer(r$decimals), unit = .lcqc_pl_txt(r$unit), rule = .lcqc_txt1(r$limit_rule) %|na|% "fixed",
         rule_b = .lcqc_pl_num(r$rule_b), n = .lcqc_pl_num(det$n), value = .lcqc_pl_num(r$value),
         printed = .lcqc_pl_txt(r$value_printed), pass = if (is.na(r$pass)) NULL else isTRUE(r$pass == 1L),
         severity = r$severity, problem = .lcqc_pl_txt(r$problem), detail = det)
  })

  # acknowledged flags (the reasons are printed nowhere by default; they are on the record)
  evs <- rbind(b$eval[, c("flags", "acks", "evaluated_by")], if (!is.null(b$member_evals)) b$member_evals[, c("flags", "acks", "evaluated_by")])
  fa <- list()
  for (i in seq_len(nrow(evs))) {
    ak <- .lcqc_json_read(evs$acks[i], simplify = FALSE) %||% list()
    for (f in names(ak)) fa[[f]] <- list(flag = f, reason = as.character(unlist(ak[[f]]))[1], by = evs$evaluated_by[i])
  }
  for (f in names(acks)) fa[[f]] <- list(flag = f, reason = as.character(unlist(acks[[f]]))[1], by = .lcqc_txt1(request_by))
  # (manual peak edits and exclusions stay on the record, never in the certificate: PE Q2, 6.4)
  fa <- fa[!(sub(":.*$", "", names(fa)) %in% .lcqc_edit_flags)]
  run <- lapply(an$eval_id, function(e) {
    rv <- .lcqc_q(con, "SELECT run_values FROM evaluation WHERE eval_id = ?", e)$run_values
    .lcqc_json_read(rv, simplify = FALSE)
  })
  bps <- unlist(lapply(run, function(x) .lcqc_num1(x$bp)))
  bp <- if (length(bps) && any(!is.na(bps))) mean(bps, na.rm = TRUE) else NA_real_
  ins <- if (!is.na(a1$instrument_id)) .lcqc_q(con, "SELECT name, model, serial_no, qualification_ref, qualified_until
                                                       FROM instrument WHERE instrument_id = ?", a1$instrument_id) else NULL
  tm <- if (!is.na(a1$test_mix_id)) .lcqc_q(con, "SELECT name, lot_number, expires_on FROM test_mix WHERE test_mix_id = ?",
                                            a1$test_mix_id) else NULL
  days <- vapply(seq_len(nrow(an)), function(i) .lcqc_cert_day(an$injected_at[i], tz) %|na|% .lcqc_cert_day(an$saved_at[i], tz), "")
  test_date <- if (all(is.na(days))) NA_character_ else min(days, na.rm = TRUE)
  ev <- b$eval
  test <- list(
    seq = 1L,
    method = list(name = v$method_name, version_no = as.integer(v$version_no), uid = v$uid,
                  settings_sha256 = v$settings_sha256, match = all(b$method_match %in% 1L)),
    metrics = metrics,
    t0_marker = if (!is.na(t0)) .lcqc_pl_names(t0, pk$name_ru[pk$role %in% "void"][1], pk$name_tr[pk$role %in% "void"][1]),
    analyses = lapply(seq_len(nrow(an)), function(i) {
      list(uid = an$uid[i], number = .lcqc_a_number(an$analysis_id[i]), record_sha256 = an$record_sha256[i],
           file_sha256 = an$file_sha256[i], injection_no = if (!is.na(an$injection_no[i])) as.integer(an$injection_no[i]))
    }),
    group = if (!is.null(b$group)) list(uid = b$group$uid, number = .lcqc_g_number(b$group$group_id), n = as.integer(nrow(an)),
                                        record_sha256 = b$group$record_sha256),
    # (the evaluation's cause and reason are not in the payload: a one-off specification is a mark inside LCQC only,
    # Q4; its limits are in 'specs')
    evaluation = list(uid = ev$uid, no = as.integer(ev$eval_no), results_sha256 = ev$results_sha256),
    flags_acknowledged = unname(fa),
    test_date = test_date, analyst = .lcqc_pl_txt(a1$analyst),
    instrument = if (!is.null(ins) && nrow(ins)) list(name = ins$name, model = .lcqc_pl_txt(ins$model), serial_no = .lcqc_pl_txt(ins$serial_no),
                                                     qualification_ref = .lcqc_pl_txt(ins$qualification_ref),
                                                     qualified_until = .lcqc_pl_txt(ins$qualified_until)),
    test_mix = if (!is.null(tm) && nrow(tm)) list(name = tm$name, lot_number = tm$lot_number, expires_on = .lcqc_pl_txt(tm$expires_on)),
    conditions = list(mobile_phase = .lcqc_pl_txt(cond$mp), flow = .lcqc_pl_txt(cond$flow), temperature = .lcqc_pl_txt(cond$temp),
                      detection = .lcqc_pl_txt(cond$wl), injection_volume = .lcqc_pl_txt(cond$inj),
                      test_mix_text = .lcqc_pl_txt(cond$mix), sample = .lcqc_pl_txt(cond$sp)),
    injections = as.integer(nrow(an)),
    bp = list(value = .lcqc_pl_num(bp), printed = if (!is.na(bp)) .lcqc_spec_printed(bp, .lcqc_cert_decimals(sp, "bp", NA, 0L)),
              unit = .lcqc_txt1(cond$bp_unit) %|na|% "bar", corrected = isTRUE(as.logical(cond$bp_corrected))),
    peaks = peaks, specs = specs)

  ids <- list(product_id = col$product_id, line_id = col$line_id, column_id = col$column_id, lot_id = col$lot_id,
              version_id = b$version_id, instrument_id = a1$instrument_id, test_mix_id = a1$test_mix_id)
  fields <- list()
  for (bl in layout$blocks) if (identical(bl$type, "field") && !is.null(bl$source)) fields[[bl$source]] <- .lcqc_cert_field_value(con, bl$source, ids)
  title_of <- function(s) if (is.null(s)) NULL else .lcqc_pl_names(s$title, s$title_ru, s$title_tr)
  pl <- list(
    payload_version = 1L, kind = "column_certificate", number = .lcqc_pl_txt(number), revision = as.integer(revision),
    supersedes = supersedes, issued_at = .lcqc_pl_txt(issued_at), company_tz = tz,
    template = list(uid = tv$template_uid, name = tv$template_name, version_uid = tv$uid,
                    version_no = as.integer(tv$version_no), logo_sha256 = .lcqc_pl_txt(tv$logo_sha256), layout = layout),
    labels = .lcqc_cert_payload_labels(layout),
    column = list(uid = col$uid, serial = col$serial, part_number = col$part_number, product_name = col$product_name,
                  line = .lcqc_pl_txt(col$line_name), phase = .lcqc_pl_txt(col$phase), usp_class = .lcqc_pl_txt(col$usp_class),
                  length_mm = .lcqc_pl_num(col$length_mm), id_mm = .lcqc_pl_num(col$id_mm),
                  particle_um = .lcqc_pl_num(col$particle_um), pore_A = .lcqc_pl_num(col$pore_A),
                  lot_number = .lcqc_pl_txt(col$lot_number), packed_on = .lcqc_pl_txt(col$packed_on),
                  storage_solvent = .lcqc_pl_txt(col$storage_solvent),
                  lot_block = if (identical(col$lot_status, "blocked")) list(status = "blocked")),
    tests = list(test),
    verdict = if (identical(ev$auto_verdict, "pass")) "pass" else ev$auto_verdict,
    figure = list(analysis_file_sha256 = a1$file_sha256, reference = NULL),
    release = list(analyst = .lcqc_pl_txt(a1$analyst), requested_by = .lcqc_pl_txt(release$requested_by),
                   approved_by = .lcqc_pl_txt(release$approved_by), approved_name = .lcqc_pl_txt(release$approved_name),
                   approved_title = title_of(release$signatory), approved_at = .lcqc_pl_txt(issued_at),
                   self_approved = isTRUE(release$self_approved)),
    deviation = if (!is.null(deviation) && !is.na(deviation$ref)) list(ref = deviation$ref, reason = deviation$reason),
    retest_after_return = col$status %in% c("shipped", "returned"),
    order_ref = NULL,
    lookup = list(url_template = .lcqc_pl_txt(layout$lookup$url), qr = isTRUE(layout$lookup$qr),
                  print_url = isTRUE(layout$lookup$print_url),
                  values = list(serial = col$serial, part_number = col$part_number, lot = .lcqc_pl_txt(col$lot_number),
                                number = .lcqc_pl_txt(number), revision = as.integer(revision), uid = col$uid)),
    fields = fields,
    software = list(lcqc_version = .lcqc_version(), r_version = R.version.string, db_uid = .lcqc_pl_txt(db$uid),
                    db_name = .lcqc_pl_txt(db$name)))
  pl
}

# The canonical JSON of a payload and its hash.
.lcqc_cert_payload_json <- function(payload) {
  json <- .lcqc_canonical_json(payload)
  list(json = json, sha256 = lcqc_sha256(text = json))
}

# The lookup URL of a payload with its tokens filled in (URL-encoded UTF-8), or NA without a URL template.
.lcqc_cert_lookup_url <- function(payload, verify_code = NA) {
  u <- .lcqc_txt1(payload$lookup$url_template)
  if (is.na(u) || !nzchar(u)) return(NA_character_)
  vals <- payload$lookup$values
  vals$verify <- verify_code
  for (k in .lcqc_cert_url_tokens) {
    v <- .lcqc_txt1(vals[[k]]) %|na|% ""
    u <- gsub(paste0("{", k, "}"), utils::URLencode(enc2utf8(v), reserved = TRUE), u, fixed = TRUE)
  }
  u
}

# The payload as the drawing code receives it: the stored payload (parsed) with verify_code, payload_sha256 and the
# lookup URL filled in (lookup$url). The stored JSON does not hold them (the code is derived from its hash).
.lcqc_cert_render_payload <- function(payload_json, verify_code = NA, payload_sha256 = NA) {
  p <- if (is.list(payload_json)) payload_json else jsonlite::fromJSON(payload_json, simplifyVector = FALSE)
  p$verify_code <- verify_code
  p$payload_sha256 <- payload_sha256
  p$lookup$url <- .lcqc_cert_lookup_url(p, verify_code)
  p
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Drawing (by name: R/cert_pdf.R provides lcqc_certificate_pdf())
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Draw one rendition of a payload to 'file' (a PDF). The drawing function is looked up by name, so that the records
# do not depend on the drawing code being present (a missing one refuses the approval: lcqc_cert_render, code
# renderer_missing, and the request stays pending with its number).
.lcqc_cert_renderer <- function() get0("lcqc_certificate_pdf", envir = asNamespace("lcqc"), mode = "function", inherits = FALSE)
.lcqc_cert_render <- function(payload, file, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
  fun <- .lcqc_cert_renderer()
  if (is.null(fun)) {
    .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"), "The certificate drawing code is not available in this LCQC.",
                code = "renderer_missing")
  }
  fun(payload, file, lang = lang, chrom = chrom, ref_chrom = NULL, logo = logo, preview = preview, images = images)
  invisible(file)
}

# The chromatogram of the certificate figure: the baseline-corrected signal of the analysis file at full
# resolution, else its stored 1,500-point trace; data.frame(time, signal) or NULL.
.lcqc_cert_chrom <- function(db, analysis_file_sha256) {
  sha <- .lcqc_txt1(analysis_file_sha256)
  if (is.na(sha)) return(NULL)
  ch <- tryCatch({
    f <- lcqc_archive_get(db, sha)
    on.exit(unlink(f), add = TRUE)
    rd <- .lcqc_read_for_record(f)
    x <- rd$bundle$chromatogram
    if (is.data.frame(x) && nrow(x) && all(c("time", "signal") %in% names(x))) {
      y <- if ("corrected" %in% names(x) && any(!is.na(x$corrected))) x$corrected else x$signal
      data.frame(time = as.numeric(x$time), signal = as.numeric(y))
    } else NULL
  }, error = function(e) NULL)
  if (!is.null(ch)) return(ch)
  aid <- tryCatch(lcqc_db_read(db, function(con) .lcqc_q(con, "SELECT analysis_id FROM analysis WHERE file_sha256 = ?
                                                             ORDER BY analysis_id LIMIT 1", sha)$analysis_id),
                  error = function(e) integer())
  if (!length(aid)) return(NULL)
  tr <- tryCatch(lcqc_db_traces(db, aid), error = function(e) NULL)
  if (is.null(tr) || !nrow(tr)) return(NULL)
  data.frame(time = tr$time_min, signal = tr$signal)
}

# The logo and images of a payload's template as verified local files: list(logo, images (named by SHA-256)).
.lcqc_cert_assets <- function(db, payload) {
  logo <- .lcqc_txt1(payload$template$logo_sha256)
  shas <- unique(unlist(lapply(payload$template$layout$blocks, function(b) if (identical(b$type, "image")) b$sha256)))
  list(logo = if (!is.na(logo)) tryCatch(lcqc_archive_get(db, logo), error = function(e) NULL),
       images = stats::setNames(lapply(shas, function(s) tryCatch(lcqc_archive_get(db, s), error = function(e) NULL)), shas))
}

# Draw the renditions of a stored payload: a named list lang -> temporary PDF file. Errors are classed
# lcqc_cert_render (code render_failed) unless already an LCQC condition.
.lcqc_cert_draw_all <- function(db, payload_json, verify_code, payload_sha256, langs, preview = FALSE) {
  p <- .lcqc_cert_render_payload(payload_json, verify_code, payload_sha256)
  chrom <- .lcqc_cert_chrom(db, p$figure$analysis_file_sha256)
  as <- .lcqc_cert_assets(db, p)
  on.exit(unlink(c(as$logo, unlist(as$images))), add = TRUE)
  out <- list()
  for (l in langs) {
    f <- tempfile(fileext = ".pdf")
    r <- tryCatch(.lcqc_cert_render(p, f, l, chrom = chrom, logo = as$logo, images = as$images, preview = preview),
                  error = function(e) e)
    if (inherits(r, "error")) {
      unlink(unlist(out))
      if (inherits(r, "lcqc_error")) stop(r)
      .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"), paste0("The certificate could not be drawn: ", conditionMessage(r)),
                  code = "render_failed", lang = l, parent = r)
    }
    if (!file.exists(f) || is.na(file.size(f)) || file.size(f) <= 0) {
      unlink(unlist(out))
      .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"), "The certificate could not be drawn: no file was written.",
                  code = "render_failed", lang = l)
    }
    out[[l]] <- f
  }
  out
}
