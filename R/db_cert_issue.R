#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CERTIFICATES: REQUEST, APPROVAL, REISSUE, VOID, RENDITIONS, QUERIES, VERIFICATION, EXPORT, SHIP GATE AND CHECK
# (Phase 3 WP4, design/phase3_certificates_spec.md 5.4-5.7, 5.9). The rules and the payload are in
# R/db_cert_payload.R, templates, signatories, settings and numbering in R/db_cert.R.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A request given by id, uid or number (the pending one with that number, else the newest), inside a transaction.
.lcqc_cert_request_ref <- function(con, x) {
  if (is.character(x) && length(x) == 1L && !grepl("^[0-9a-f]{32}$", tolower(trimws(x)))) {
    r <- .lcqc_q(con, "SELECT request_id FROM cert_request WHERE number = ? COLLATE NOCASE
                       ORDER BY (status = 'pending') DESC, revision DESC, request_id DESC LIMIT 1", trimws(x))
    if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("No certificate request ", x, "."), entity = "cert_request", key = x)
    return(.lcqc_id(r$request_id))
  }
  .lcqc_ref_id(con, x, "cert_request", "request_id", entity = "certificate request")
}

# A certificate (document) given by id, uid, number (the issued revision, else the newest) or verification code,
# inside a transaction.
.lcqc_cert_doc_ref <- function(con, x) {
  if (is.character(x) && length(x) == 1L && !grepl("^[0-9a-f]{32}$", tolower(trimws(x)))) {
    s <- trimws(x)
    r <- .lcqc_q(con, "SELECT document_id FROM document WHERE number = ? COLLATE NOCASE AND kind IN ('column_certificate',
                       'lot_certificate') ORDER BY (status = 'issued') DESC, revision DESC LIMIT 1", s)
    if (!nrow(r)) r <- .lcqc_q(con, "SELECT document_id FROM certificate WHERE verify_code = ?", toupper(s))
    if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("No certificate ", x, "."), entity = "certificate", key = x)
    return(.lcqc_id(r$document_id))
  }
  id <- .lcqc_ref_id(con, x, "document", "document_id", entity = "document")
  if (!nrow(.lcqc_q(con, "SELECT 1 FROM certificate WHERE document_id = ?", id))) {
    .lcqc_abort("lcqc_db_not_found", paste0("Document ", x, " is not a certificate."), entity = "certificate", id = id)
  }
  id
}

# The stored request as the rules read it (inside a transaction).
.lcqc_cert_request_of <- function(con, rid) {
  r <- .lcqc_q(con, "SELECT * FROM cert_request WHERE request_id = ?", rid)
  b <- .lcqc_json_read(r$basis_json, simplify = FALSE)
  basis <- if (!is.null(b$group) && !is.na(.lcqc_txt1(b$group))) b$group else unlist(b$analyses)[1]
  dev <- if (!is.na(r$deviation_ref)) list(ref = r$deviation_ref, reason = r$deviation_reason) else NULL
  req <- .lcqc_cert_request_in(r$kind, r$column_id, basis = basis, langs = strsplit(r$langs, ",", fixed = TRUE)[[1]],
                               deviation = dev, acks = .lcqc_json_read(r$acks, simplify = FALSE) %||% list(),
                               reason = r$reason, supersedes_id = if (!is.na(r$supersedes_id)) r$supersedes_id,
                               request_id = rid, tversion_id = r$tversion_id, number = r$number, revision = r$revision,
                               requested_by = r$requested_by)
  list(row = r, req = req, basis_identity = b)
}

#' @title Request, check and preview a column certificate
#'
#' @description \code{lcqc_db_certificate_request()} asks for a certificate for a column: the rules of
#' design/phase3_certificates_spec.md 5.5 are checked, a number is reserved and the request waits for approval by a
#' signatory (\code{\link{lcqc_db_certificate_approve}}). \code{lcqc_db_certificate_check()} checks the same rules
#' without writing anything (the dry run). \code{lcqc_db_certificate_payload()} builds what a certificate would print
#' (a preview), without writing anything.
#'
#' @param db An open database (writable for a request).
#' @param column The column (id or serial number).
#' @param basis \code{NULL} (the column's deciding analysis, or its replicate group when it is in a valid one), an
#' analysis (id, uid or \code{"A-000124"}) or a replicate group (\code{"G-000034"} or its uid).
#' @param lot A lot: lot certificates come with LCQC 1.4.1 (refused, code \code{"lot_certificate"}).
#' @param langs The renditions wanted: codes of \code{lcqc_db_codes()$cert_lang} (\code{"en"}, \code{"ru"},
#' \code{"tr"}, \code{"en+ru"}, ...); \code{NULL}: the template's default language.
#' @param deviation \code{NULL}, or \code{list(ref, reason)}: the lab's deviation reference (e.g. \code{"DV-0042"})
#' and why, for a test whose settings differ from its method version or whose test mix had expired.
#' @param acks Acknowledgements (\code{list(flag = reason)}) of blocking flags not acknowledged when the test was
#' saved.
#' @param reason Why: needed for a shipped or returned column and for a blocked lot.
#' @param request For \code{lcqc_db_certificate_payload()}: a pending request (id, uid or number); \code{NULL} for a
#' preview from \code{column} / \code{basis} with the column's template.
#'
#' @return \code{lcqc_db_certificate_request()}: \code{list(request_id, uid, number, revision, langs, rules)} (the
#' rules that passed with a warning, e.g. a deviation). \code{lcqc_db_certificate_check()}: the rule table, a
#' \code{data.frame} with \code{rule}, \code{code}, \code{state} (\code{"ok"}, \code{"warn"} or \code{"refuse"}),
#' \code{params} (a list column) and \code{message} (English), and \code{attr(, "ok")}.
#' \code{lcqc_db_certificate_payload()}: the payload (a \code{list}, 5.6) with \code{number} and \code{issued_at}
#' \code{NULL} for a preview.
#'
#' @details A refused request writes nothing and raises \code{lcqc_cert_rules} with \code{$rules}, \code{$code} (the
#' first refusing rule) and \code{$params}. The codes (labels in \code{lcqc_labels(lang, "cert_rule")}):
#' \code{basis_missing}, \code{basis_other_column}, \code{basis_invalidated}, \code{basis_reprocessed},
#' \code{group_invalid}, \code{no_evaluation}, \code{verdict_source} (a verdict set by hand or overridden: a
#' certificate needs an automatic pass against the specification actually applied, Q4/Q11), \code{not_passed},
#' \code{incomplete}, \code{verdict_not_pass}, \code{newer_test}, \code{unacknowledged}, \code{column_status},
#' \code{lot_blocked}, \code{shipped_reason}, \code{no_method_version}, \code{method_mismatch},
#' \code{deviation_incomplete}, \code{test_mix_expired}, \code{instrument_unqualified},
#' \code{instrument_qualification_expired} (only with \code{require_qualification}), \code{no_template},
#' \code{template_invalid}, \code{lang_unknown}, \code{lang_not_allowed}, \code{no_langs}, \code{already_issued},
#' \code{already_requested} and \code{conform_mismatch} (a pass word would be printed beside a value outside its
#' printed limit: never). The request runs in one write transaction: the rules, the number (reserved in the company
#' time zone's year), the request row and its \code{reserve} and \code{request} events; two computers asking for the
#' same column at once get one request, and the other is refused without a number being consumed.
#'
#' @seealso \code{\link{lcqc_db_certificate_approve}}, \code{\link{lcqc_db_cert_settings}}
#' @export
lcqc_db_certificate_request <- function(db, column = NULL, basis = NULL, lot = NULL, langs = NULL, deviation = NULL,
                                        acks = list(), reason = NULL) {
  .lcqc_need_db()
  if (!is.null(lot)) .lcqc_cert_refuse(.lcqc_cert_rule_rows("basis", "lot_certificate", "refuse"))
  if (is.null(column)) stop("Give the column to certify.", call. = FALSE)
  dev <- .lcqc_cert_deviation_in(deviation)
  acks <- .lcqc_acks_in(acks)
  rs <- .lcqc_db_reason(reason)
  at <- .lcqc_cert_now()
  lcqc_db_write(db, function(con, ctx) {
    cid <- .lcqc_column_id(con, column)
    rq <- .lcqc_cert_request_in("column_certificate", cid, basis, langs, dev, acks, rs, requested_by = ctx$login)
    rules <- .lcqc_cert_rules(con, rq)
    if (any(rules$state == "refuse")) .lcqc_cert_refuse(rules)
    b <- attr(rules, "basis")
    tv <- attr(rules, "template")
    lg <- attr(rules, "langs")
    num <- .lcqc_cert_reserve(con, ctx, "column_certificate", at)
    rid <- .lcqc_db_insert(con, "cert_request", list(
      kind = "column_certificate", number = num$number, revision = 0L, column_id = cid, tversion_id = tv$tversion_id,
      langs = paste(lg, collapse = ","), basis_json = .lcqc_canonical_json(.lcqc_cert_basis_identity(con, b)),
      acks = if (length(acks)) .lcqc_canonical_json(acks) else NA_character_,
      deviation_ref = if (!is.null(dev)) dev$ref else NA_character_,
      deviation_reason = if (!is.null(dev)) dev$reason else NA_character_, reason = .lcqc_chr(rs),
      requested_at = ctx$at, requested_by = ctx$login, status = "pending"))
    .lcqc_db_log(con, ctx, "cert_request", rid, "reserve", detail = list(kind = "column_certificate", number = num$number,
                                                                        period = num$period, seq = num$seq))
    warn <- rules[rules$state == "warn", , drop = FALSE]
    .lcqc_db_log(con, ctx, "cert_request", rid, "request", to_status = "pending", reason = rs,
                 analysis_id = b$analyses$analysis_id[1],
                 detail = list(number = num$number, revision = 0L, column_id = cid, langs = as.list(lg),
                               tversion_id = tv$tversion_id, analyses = as.list(b$analyses$analysis_id),
                               group_id = if (!is.null(b$group)) b$group$group_id,
                               eval_id = b$eval$eval_id, deviation_ref = if (!is.null(dev)) dev$ref,
                               acks = if (length(acks)) acks, warnings = if (nrow(warn)) as.list(warn$code)))
    list(request_id = rid, uid = .lcqc_q(con, "SELECT uid FROM cert_request WHERE request_id = ?", rid)$uid,
         number = num$number, revision = 0L, langs = lg, rules = warn)
  }, reason = rs)
}

#' @rdname lcqc_db_certificate_request
#' @export
lcqc_db_certificate_check <- function(db, column = NULL, basis = NULL, lot = NULL, langs = NULL, deviation = NULL,
                                      acks = list(), reason = NULL) {
  .lcqc_need_db()
  rows <- if (!is.null(lot)) .lcqc_cert_rule_rows("basis", "lot_certificate", "refuse") else {
    if (is.null(column)) stop("Give the column to certify.", call. = FALSE)
    lcqc_db_read(db, function(con) {
      DBI::dbExecute(con, "BEGIN")
      on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
      cid <- .lcqc_column_id(con, column)
      .lcqc_cert_rules(con, .lcqc_cert_request_in("column_certificate", cid, basis, langs,
                                                  .lcqc_cert_deviation_in(deviation), .lcqc_acks_in(acks), reason,
                                                  requested_by = .lcqc_txt1(db$actor$login)))
    })
  }
  out <- rows[, c("rule", "code", "state")]
  out$params <- rows$params
  out$message <- vapply(seq_len(nrow(rows)), function(i) .lcqc_cert_rule_text(rows$code[i], rows$params[[i]]), "")
  attr(out, "ok") <- !any(rows$state == "refuse")
  out
}

#' @rdname lcqc_db_certificate_request
#' @export
lcqc_db_certificate_payload <- function(db, request = NULL, column = NULL, basis = NULL, langs = NULL) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    if (!is.null(request)) {
      rid <- .lcqc_cert_request_ref(con, request)
      x <- .lcqc_cert_request_of(con, rid)
      rules <- .lcqc_cert_rules(con, x$req)
      sup <- if (!is.na(x$row$supersedes_id)) {
        s <- .lcqc_q(con, "SELECT number, revision FROM document WHERE document_id = ?", x$row$supersedes_id)
        list(number = s$number, revision = as.integer(s$revision), reason = x$row$reason)
      }
      return(.lcqc_cert_payload_con(con, db, rules, number = x$row$number, revision = x$row$revision,
                                    release = list(requested_by = x$row$requested_by), supersedes = sup,
                                    deviation = x$req$deviation, acks = x$req$acks, request_by = x$row$requested_by))
    }
    if (is.null(column)) stop("Give a request, or the column to preview.", call. = FALSE)
    cid <- .lcqc_column_id(con, column)
    rules <- .lcqc_cert_rules(con, .lcqc_cert_request_in("column_certificate", cid, basis, langs))
    if (is.null(attr(rules, "basis")$eval)) .lcqc_cert_refuse(rules[rules$rule %in% c("basis", "verdict"), , drop = FALSE])
    if (is.null(attr(rules, "template"))) .lcqc_cert_refuse(rules[rules$code == "no_template", , drop = FALSE])
    .lcqc_cert_payload_con(con, db, rules)
  })
}

#' @title Approve, reject or withdraw certificate requests
#'
#' @description \code{lcqc_db_certificate_approve()} approves pending requests: the rules are checked again (the
#' basis may have changed since the request), the approver must be an active signatory, the payload is built and
#' hashed, every requested language is drawn and archived, and one transaction issues the certificate.
#' \code{lcqc_db_certificate_reject()} (the approver) and \code{lcqc_db_certificate_withdraw()} (anyone) close a
#' pending request with a reason; its number lapses (a reissue's number stays used).
#'
#' @param db An open, writable database.
#' @param requests One or more requests (ids, uids or numbers), approved one at a time.
#' @param request One request.
#' @param reason The approval note (optional), or why a request is rejected or withdrawn (required).
#' @param progress \code{NULL} or \code{function(done, total, number)}, called after each request.
#'
#' @return \code{lcqc_db_certificate_approve()}: a \code{data.frame} with \code{request_id}, \code{number},
#' \code{revision}, \code{document_id}, \code{verify_code}, \code{ok}, \code{code} (the refusing rule or error code)
#' and \code{error} (its English text), one row per request. The others: the request id, invisibly.
#'
#' @details Approval rules: the approving login (the database actor) must be an active signatory
#' (\code{not_signatory}); with \code{four_eyes} (\code{\link{lcqc_db_cert_settings}}, off by default, Q2) it must
#' differ from the requester and from whoever saved the tests (\code{four_eyes}). Otherwise self-approval is allowed,
#' also with a deviation, and recorded (\code{certificate.self_approved}: the approver requested it or saved a test it
#' rests on; printed nowhere). A request whose basis changed after it was made is refused (\code{basis_changed}), and
#' so is one made under a template version replaced since (\code{template_changed}): withdraw it and ask again. The
#' approval rules are checked again in the transaction that issues the certificate (\code{approval_changed} when the
#' approver's register entry or four-eyes changed while it was drawn). A signatory rejects; the requester or a
#' signatory withdraws (\code{not_signatory}, \code{not_own_request}). The payload
#' (\code{\link{lcqc_db_certificate_payload}}) is hashed (\code{payload_sha256}); the verification code is its first
#' 10 hexadecimal digits (\code{XXXX-XXXX-XX}), 12 on a clash. A failure while drawing (\code{lcqc_cert_render}),
#' archiving or writing leaves the request pending with its number: nothing was written, and the approval can be
#' repeated. A reissue marks the certificate it supersedes \code{superseded} in the same transaction.
#'
#' @seealso \code{\link{lcqc_db_certificate_request}}, \code{\link{lcqc_db_certificate_reissue}}
#' @export
lcqc_db_certificate_approve <- function(db, requests, reason = NULL, progress = NULL) {
  .lcqc_need_db()
  rs <- .lcqc_db_reason(reason)
  requests <- as.list(requests)
  out <- data.frame(request_id = NA_real_, number = NA_character_, revision = NA_integer_, document_id = NA_real_,
                    verify_code = NA_character_, ok = FALSE, code = NA_character_, error = NA_character_,
                    stringsAsFactors = FALSE)[rep(1L, length(requests)), , drop = FALSE]
  rownames(out) <- NULL
  for (i in seq_along(requests)) {
    r <- tryCatch(.lcqc_cert_approve_one(db, requests[[i]], rs), error = function(e) e)
    if (inherits(r, "error")) {
      out$code[i] <- .lcqc_txt1(r$code) %|na|% class(r)[1]
      out$error[i] <- conditionMessage(r)
      out$request_id[i] <- .lcqc_num1(r$request_id)
      out$number[i] <- .lcqc_txt1(r$number)
    } else {
      out[i, c("request_id", "number", "revision", "document_id", "verify_code")] <- r[c("request_id", "number", "revision",
                                                                                        "document_id", "verify_code")]
      out$ok[i] <- TRUE
    }
    if (is.function(progress)) try(progress(i, length(requests), out$number[i]), silent = TRUE)
  }
  out
}

# Approve one request (5.5 steps 1-6). Errors carry $request_id and $number.
.lcqc_cert_approve_one <- function(db, request, reason = NULL) {
  login <- .lcqc_chr((db$actor %||% lcqc_db_actor())$login)
  tag <- function(e, rid, num) { e$request_id <- rid; e$number <- num; e }
  rid <- NA
  num <- NA
  prep <- tryCatch(lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    rid <<- .lcqc_cert_request_ref(con, request)
    x <- .lcqc_cert_request_of(con, rid)
    num <<- x$row$number
    .lcqc_cert_prepare(con, db, x, login)
  }), error = function(e) stop(tag(e, rid, num)))
  issued_at <- prep$payload$issued_at
  for (attempt in 1:2) {
    digits <- if (attempt == 1L && !prep$clash) 10L else 12L
    code <- .lcqc_cert_verify_code(prep$sha256, digits)
    files <- tryCatch(.lcqc_cert_draw_all(db, prep$json, code, prep$sha256, prep$langs), error = function(e) stop(tag(e, rid, num)))
    puts <- tryCatch(lapply(names(files), function(l) {
      p <- lcqc_archive_put(db, files[[l]], "document", original_name = .lcqc_cert_file_name(prep$payload, l))
      p$kind <- "document"
      p
    }), error = function(e) { unlink(unlist(files)); stop(tag(e, rid, num)) })
    unlink(unlist(files))
    names(puts) <- names(files)
    res <- tryCatch(lcqc_db_write(db, function(con, ctx) {
      .lcqc_cert_issue_con(con, ctx, db, rid, prep, code, puts, login, reason)
    }, reason = reason), error = function(e) e)
    if (!inherits(res, "error")) return(c(res, list(request_id = rid, number = num)))
    # (a verification code taken meanwhile: once more with 12 digits, drawn again)
    if (attempt == 1L && inherits(res, "lcqc_db_duplicate") && any(grepl("verify_code", res$columns))) next
    stop(tag(res, rid, num))
  }
}

# Steps 1-3 of the approval inside a read transaction: the rules again, the approval rules, the basis unchanged, the
# payload with issued_at = now, its JSON and hash, and whether the 10-digit code is taken.
.lcqc_cert_prepare <- function(con, db, x, login) {
  r <- x$row
  if (!identical(r$status, "pending")) {
    .lcqc_cert_refuse(.lcqc_cert_rule_rows("approval", "not_pending", "refuse", list(list(status = r$status))),
                      "lcqc_cert_approval", "The request cannot be approved")
  }
  rules <- .lcqc_cert_rules(con, x$req)
  if (any(rules$state == "refuse")) .lcqc_cert_refuse(rules, "lcqc_cert_rules", "The certificate cannot be issued")
  b <- attr(rules, "basis")
  now_id <- .lcqc_cert_basis_identity(con, b)
  if (!identical(.lcqc_canonical_json(now_id), r$basis_json)) {
    .lcqc_cert_refuse(.lcqc_cert_rule_rows("basis", "basis_changed", "refuse"), "lcqc_cert_rules",
                      "The certificate cannot be issued")
  }
  ap <- .lcqc_cert_approval_rules(con, r, login, b)
  if (any(ap$state == "refuse")) .lcqc_cert_refuse(ap, "lcqc_cert_approval", "The request cannot be approved")
  s <- attr(ap, "signatory")
  sup <- if (!is.na(r$supersedes_id)) {
    d <- .lcqc_q(con, "SELECT number, revision FROM document WHERE document_id = ?", r$supersedes_id)
    list(number = d$number, revision = as.integer(d$revision), reason = r$reason)
  }
  issued_at <- lcqc_now_utc(.lcqc_cert_now())
  pl <- .lcqc_cert_payload_con(con, db, rules, number = r$number, revision = r$revision, issued_at = issued_at,
                               release = list(requested_by = r$requested_by, approved_by = login,
                                              approved_name = s$display_name, signatory = s,
                                              self_approved = attr(ap, "self_approved")),
                               supersedes = sup, deviation = x$req$deviation, acks = x$req$acks,
                               request_by = r$requested_by)
  pj <- .lcqc_cert_payload_json(pl)
  clash <- nrow(.lcqc_q(con, "SELECT 1 FROM certificate WHERE verify_code = ?", .lcqc_cert_verify_code(pj$sha256))) > 0
  list(payload = pl, json = pj$json, sha256 = pj$sha256, clash = clash, langs = strsplit(r$langs, ",", fixed = TRUE)[[1]],
       rules = rules, basis = b, signatory = s, self_approved = attr(ap, "self_approved"), request = r, basis_json = r$basis_json,
       payload_tversion_id = attr(rules, "template")$tversion_id)
}

# Step 6 of the approval: one write transaction (the rules and the basis are checked again inside it).
.lcqc_cert_issue_con <- function(con, ctx, db, rid, prep, code, puts, login, reason) {
  x <- .lcqc_cert_request_of(con, rid)
  r <- x$row
  if (!identical(r$status, "pending")) {
    .lcqc_cert_refuse(.lcqc_cert_rule_rows("approval", "not_pending", "refuse", list(list(status = r$status))),
                      "lcqc_cert_approval", "The request cannot be approved")
  }
  rules <- .lcqc_cert_rules(con, x$req)
  if (any(rules$state == "refuse")) .lcqc_cert_refuse(rules, "lcqc_cert_rules", "The certificate cannot be issued")
  if (!identical(.lcqc_canonical_json(.lcqc_cert_basis_identity(con, attr(rules, "basis"))), r$basis_json)) {
    .lcqc_cert_refuse(.lcqc_cert_rule_rows("basis", "basis_changed", "refuse"), "lcqc_cert_rules", "The certificate cannot be issued")
  }
  # the approval rules again, inside the write (the signatory register or four-eyes may have changed while the
  # renditions were drawn; review 1 of WP4, finding 4), and the approver as the payload prints them
  ap <- .lcqc_cert_approval_rules(con, r, login, attr(rules, "basis"))
  if (any(ap$state == "refuse")) .lcqc_cert_refuse(ap, "lcqc_cert_approval", "The request cannot be approved")
  s_now <- attr(ap, "signatory")
  fields <- c("display_name", "title", "title_ru", "title_tr")
  if (!identical(as.list(s_now[1, intersect(fields, names(s_now)), drop = TRUE]),
                 as.list(prep$signatory[1, intersect(fields, names(prep$signatory)), drop = TRUE])) ||
      !identical(isTRUE(attr(ap, "self_approved")), isTRUE(prep$self_approved)) ||
      !.lcqc_same(attr(rules, "template")$tversion_id, prep$payload_tversion_id)) {
    .lcqc_cert_refuse(.lcqc_cert_rule_rows("approval", "approval_changed", "refuse"), "lcqc_cert_approval",
                      "The request cannot be approved")
  }
  b <- prep$basis
  pl <- prep$payload
  for (p in puts) .lcqc_archive_row(con, ctx, p)
  if (!is.na(r$supersedes_id)) {
    n <- .lcqc_x(con, "UPDATE document SET status = 'superseded', row_version = row_version + 1
                       WHERE document_id = ? AND status = 'issued'", r$supersedes_id)
    if (n != 1L) .lcqc_cert_refuse(.lcqc_cert_rule_rows("unique", "not_issued", "refuse", list(list(number = r$number, status = "not issued"))))
    .lcqc_db_log(con, ctx, "document", r$supersedes_id, "supersede", from_status = "issued", to_status = "superseded",
                 reason = r$reason, detail = list(number = r$number, superseded_by_revision = r$revision, by_request = rid))
  }
  aid1 <- b$analyses$analysis_id[1]
  col <- .lcqc_q(con, "SELECT product_id, lot_id FROM lc_column WHERE column_id = ?", r$column_id)
  title <- paste(lcqc_labels("en", "cert_term")[["title_column"]], r$number, if (r$revision > 0) paste0("rev. ", r$revision))
  did <- .lcqc_db_insert(con, "document", list(
    kind = "column_certificate", file_sha256 = puts[[1]]$sha256, number = r$number, revision = as.integer(r$revision),
    title = trimws(title), analysis_id = aid1, column_id = r$column_id, product_id = col$product_id,
    lot_id = .lcqc_int(col$lot_id), status = "issued", supersedes_id = .lcqc_int(r$supersedes_id),
    issued_at = pl$issued_at, issued_by = login, lcqc_version = .lcqc_chr(ctx$lcqc_version)))
  .lcqc_db_insert(con, "certificate", list(
    document_id = did, request_id = rid, tversion_id = prep$payload_tversion_id, test_date = .lcqc_chr(pl$tests[[1]]$test_date),
    analyst = .lcqc_chr(pl$tests[[1]]$analyst), requested_by = r$requested_by, approved_by = login,
    approved_name = prep$signatory$display_name, approved_at = pl$issued_at, self_approved = as.integer(prep$self_approved),
    deviation_ref = r$deviation_ref, deviation_reason = r$deviation_reason, payload_json = prep$json,
    payload_sha256 = prep$sha256, verify_code = code))
  .lcqc_x(con, "INSERT INTO certificate_test (document_id, seq, method_version_id, analysis_id, group_id, eval_id)
                VALUES (?, 1, ?, ?, ?, ?)", did, b$version_id, if (is.null(b$group)) aid1 else NA_integer_,
          if (!is.null(b$group)) b$group$group_id else NA_integer_, b$eval$eval_id)
  for (l in names(puts)) {
    .lcqc_x(con, "INSERT INTO certificate_file (document_id, lang, sha256, created_at, created_by) VALUES (?, ?, ?, ?, ?)",
            did, l, puts[[l]]$sha256, ctx$at, ctx$login)
  }
  role <- if (is.null(b$group)) "subject" else "replicate"
  for (a in b$analyses$analysis_id) {
    .lcqc_x(con, "INSERT INTO document_link (document_id, entity, entity_id, role) VALUES (?, 'analysis', ?, ?)", did, a, role)
  }
  if (r$revision == 0L) {
    .lcqc_x(con, "UPDATE cert_number SET document_id = ? WHERE kind = ? AND number = ?", did, r$kind, r$number)
  }
  .lcqc_x(con, "UPDATE cert_request SET status = 'approved', decided_at = ?, decided_by = ?, decision_reason = ?,
                document_id = ?, row_version = row_version + 1 WHERE request_id = ?",
          ctx$at, login, .lcqc_chr(reason), did, rid)
  .lcqc_db_log(con, ctx, "cert_request", rid, "approve", from_status = "pending", to_status = "approved", reason = reason,
               analysis_id = aid1, detail = list(document_id = did, number = r$number, revision = r$revision,
                                                 self_approved = isTRUE(prep$self_approved)))
  .lcqc_db_log(con, ctx, "document", did, "issue", to_status = "issued", analysis_id = aid1,
               detail = list(kind = "column_certificate", number = r$number, revision = r$revision, column_id = r$column_id,
                             verify_code = code, payload_sha256 = prep$sha256,
                             files = lapply(names(puts), function(l) list(lang = l, sha256 = puts[[l]]$sha256)),
                             supersedes_id = .lcqc_int(r$supersedes_id) %|na|% NULL))
  list(document_id = did, revision = as.integer(r$revision), verify_code = code)
}

# The default file name of a rendition: CC-2027-00012_r0_C18-2026000123_en.pdf (5.10).
.lcqc_cert_file_name <- function(payload, lang) {
  s <- function(x) gsub("[^A-Za-z0-9._-]+", "-", .lcqc_txt1(x) %|na|% "")
  paste0(s(payload$number), "_r", payload$revision %||% 0L, "_", s(payload$column$serial), "_", sub("+", "-", lang, fixed = TRUE), ".pdf")
}

# Close a pending request (reject / withdraw) with its number lapsed (unless a reissue, whose number is in use).
.lcqc_cert_close <- function(db, request, reason, to, action) {
  .lcqc_need_db()
  if (is.null(reason)) .lcqc_db_need_reason(NULL, paste("a request", to))
  .lcqc_db_need_reason(reason, paste("a request", to))
  reason <- .lcqc_db_reason(reason)
  out <- lcqc_db_write(db, function(con, ctx) {
    rid <- .lcqc_cert_request_ref(con, request)
    r <- .lcqc_q(con, "SELECT * FROM cert_request WHERE request_id = ?", rid)
    # (who may: a signatory rejects; the requester or a signatory withdraws (6.2); review 1 of WP4, doubt 2)
    sig <- .lcqc_cert_signatory(con, ctx$login)
    own <- !is.na(r$requested_by) && identical(tolower(trimws(r$requested_by)), tolower(trimws(.lcqc_chr(ctx$login))))
    if (identical(to, "rejected") && is.null(sig)) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("approval", "not_signatory", "refuse", list(list(login = ctx$login))),
                        "lcqc_cert_approval", "The request cannot be rejected")
    }
    if (identical(to, "withdrawn") && is.null(sig) && !own) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("approval", "not_own_request", "refuse", list(list(login = ctx$login))),
                        "lcqc_cert_approval", "The request cannot be withdrawn")
    }
    .lcqc_db_transition_row(con, "cert_request", r$status, to)
    .lcqc_x(con, "UPDATE cert_request SET status = ?, decided_at = ?, decided_by = ?, decision_reason = ?,
                  row_version = row_version + 1 WHERE request_id = ?", to, ctx$at, ctx$login, reason, rid)
    .lcqc_db_log(con, ctx, "cert_request", rid, action, from_status = "pending", to_status = to, reason = reason,
                 detail = list(number = r$number, revision = r$revision, column_id = r$column_id))
    if (r$revision == 0L) .lcqc_cert_lapse_con(con, ctx, r$kind, r$number, paste0("request ", to, ": ", reason), rid)
    rid
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_certificate_approve
#' @export
lcqc_db_certificate_reject <- function(db, request, reason) {
  if (missing(reason)) reason <- NULL
  .lcqc_cert_close(db, request, reason, "rejected", "reject")
}

#' @rdname lcqc_db_certificate_approve
#' @export
lcqc_db_certificate_withdraw <- function(db, request, reason) {
  if (missing(reason)) reason <- NULL
  .lcqc_cert_close(db, request, reason, "withdrawn", "withdraw")
}

#' @title Reissue, void, or add a language to a certificate
#'
#' @description \code{lcqc_db_certificate_reissue()} asks for a new revision of an issued certificate (the same
#' number, revision + 1), built from the current basis and the current approved template version; it is approved like
#' any request, and its approval marks the old revision \code{superseded}. \code{lcqc_db_certificate_void()} voids a
#' certificate that must not exist (its number stays used). \code{lcqc_db_certificate_render()} adds a rendition in
#' another language to an issued certificate, without a reissue (nothing new is certified).
#'
#' @param db An open, writable database.
#' @param id The certificate: document id, uid, number (its issued revision) or verification code.
#' @param reason Why (required for a reissue and a void).
#' @param basis,langs For a reissue: the basis (default: the column's current deciding test) and the languages
#' (default: those of the certificate).
#' @param deviation,acks For a reissue: as in \code{\link{lcqc_db_certificate_request}}.
#' @param customer_notified For a void of a shipped column: how and when the customer was told (text), recorded in the
#' event with the shipments and order references.
#' @param lang The language of the new rendition (a code of \code{lcqc_db_codes()$cert_lang}).
#'
#' @return \code{lcqc_db_certificate_reissue()}: as \code{\link{lcqc_db_certificate_request}}.
#' \code{lcqc_db_certificate_void()}: the document id, invisibly. \code{lcqc_db_certificate_render()}:
#' \code{list(document_id, lang, sha256)}.
#'
#' @details Reissue = the certificate was wrong but the test is right (a typo, a template correction, a retest, a
#' column re-certified after return); void = the certificate must not exist (wrong column, wrong data); another
#' language is not a reissue (R24). A reissue is refused while another request for the column is pending. A rendition
#' is drawn from the stored payload only, so it states exactly what the certificate states; a language the template
#' does not allow, or one the certificate has, is refused.
#'
#' @seealso \code{\link{lcqc_db_certificate_approve}}
#' @export
lcqc_db_certificate_reissue <- function(db, id, reason, basis = NULL, langs = NULL, deviation = NULL, acks = list()) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "reissuing a certificate")
  rs <- .lcqc_db_reason(reason)
  dev <- .lcqc_cert_deviation_in(deviation)
  acks <- .lcqc_acks_in(acks)
  lcqc_db_write(db, function(con, ctx) {
    did <- .lcqc_cert_doc_ref(con, id)
    d <- .lcqc_q(con, "SELECT * FROM document WHERE document_id = ?", did)
    if (!identical(d$status, "issued")) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("unique", "not_issued", "refuse", list(list(number = d$number, status = d$status))))
    }
    lg <- langs %||% .lcqc_q(con, "SELECT lang FROM certificate_file WHERE document_id = ? ORDER BY created_at, lang", did)$lang
    rq <- .lcqc_cert_request_in(d$kind, d$column_id, basis, lg, dev, acks, rs, supersedes_id = did, requested_by = ctx$login)
    rules <- .lcqc_cert_rules(con, rq)
    if (any(rules$state == "refuse")) .lcqc_cert_refuse(rules, what = "The certificate cannot be reissued")
    b <- attr(rules, "basis")
    tv <- attr(rules, "template")
    lg <- attr(rules, "langs")
    # (the next revision after every revision issued or asked for: a rejected or withdrawn reissue keeps its revision
    # number, as ux_request_number keeps one request per number and revision)
    rev <- as.integer(max(d$revision, .lcqc_q(con, "SELECT MAX(revision) AS r FROM cert_request WHERE kind = ? AND number = ?",
                                              d$kind, d$number)$r, na.rm = TRUE)) + 1L
    rid <- .lcqc_db_insert(con, "cert_request", list(
      kind = d$kind, number = d$number, revision = rev, supersedes_id = did, column_id = d$column_id,
      tversion_id = tv$tversion_id, langs = paste(lg, collapse = ","),
      basis_json = .lcqc_canonical_json(.lcqc_cert_basis_identity(con, b)),
      acks = if (length(acks)) .lcqc_canonical_json(acks) else NA_character_,
      deviation_ref = if (!is.null(dev)) dev$ref else NA_character_,
      deviation_reason = if (!is.null(dev)) dev$reason else NA_character_, reason = rs,
      requested_at = ctx$at, requested_by = ctx$login, status = "pending"))
    .lcqc_db_log(con, ctx, "cert_request", rid, "request", to_status = "pending", reason = rs,
                 analysis_id = b$analyses$analysis_id[1],
                 detail = list(number = d$number, revision = rev, supersedes_id = did, column_id = d$column_id,
                               langs = as.list(lg), tversion_id = tv$tversion_id, analyses = as.list(b$analyses$analysis_id),
                               group_id = if (!is.null(b$group)) b$group$group_id, eval_id = b$eval$eval_id))
    warn <- rules[rules$state == "warn", , drop = FALSE]
    list(request_id = rid, uid = .lcqc_q(con, "SELECT uid FROM cert_request WHERE request_id = ?", rid)$uid,
         number = d$number, revision = rev, langs = lg, rules = warn)
  }, reason = rs)
}

#' @rdname lcqc_db_certificate_reissue
#' @export
lcqc_db_certificate_void <- function(db, id, reason, customer_notified = NULL) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "voiding a certificate")
  rs <- .lcqc_db_reason(reason)
  out <- lcqc_db_write(db, function(con, ctx) {
    did <- .lcqc_cert_doc_ref(con, id)
    d <- .lcqc_q(con, "SELECT * FROM document WHERE document_id = ?", did)
    .lcqc_db_transition_row(con, "document", d$status, "void")
    sh <- .lcqc_q(con, "SELECT shipment_id, order_ref, shipped_on, returned_on FROM shipment WHERE column_id = ?
                        AND undone_at IS NULL ORDER BY shipped_on", .lcqc_int(d$column_id))
    .lcqc_x(con, "UPDATE document SET status = 'void', void_reason = ?, row_version = row_version + 1 WHERE document_id = ?",
            rs, did)
    .lcqc_db_log(con, ctx, "document", did, "void", from_status = d$status, to_status = "void", reason = rs,
                 analysis_id = .lcqc_int(d$analysis_id) %|na|% NULL,
                 detail = list(number = d$number, revision = d$revision, customer_notified = .lcqc_db_note(customer_notified),
                               shipments = if (nrow(sh)) lapply(seq_len(nrow(sh)), function(i) as.list(sh[i, ]))))
    did
  }, reason = rs)
  invisible(out)
}

#' @rdname lcqc_db_certificate_reissue
#' @export
lcqc_db_certificate_render <- function(db, id, lang) {
  .lcqc_need_db()
  lang <- .lcqc_cert_langs_in(lang)
  if (length(lang) != 1L) stop("Give one language.", call. = FALSE)
  pre <- lcqc_db_read(db, function(con) {
    did <- .lcqc_cert_doc_ref(con, id)
    d <- .lcqc_q(con, "SELECT d.status, d.number, c.payload_json, c.payload_sha256, c.verify_code FROM document d
                       JOIN certificate c ON c.document_id = d.document_id WHERE d.document_id = ?", did)
    if (!identical(d$status, "issued")) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("unique", "not_issued", "refuse", list(list(number = d$number, status = d$status))),
                        what = "No rendition can be added")
    }
    if (nrow(.lcqc_q(con, "SELECT 1 FROM certificate_file WHERE document_id = ? AND lang = ?", did, lang))) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("template", "lang_exists", "refuse", list(list(lang = lang))),
                        what = "No rendition can be added")
    }
    p <- jsonlite::fromJSON(d$payload_json, simplifyVector = FALSE)
    allowed <- unlist(p$template$layout$languages$allowed)
    if (!(lang %in% lcqc_db_codes()$cert_lang)) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("template", "lang_unknown", "refuse", list(list(langs = lang))), what = "No rendition can be added")
    }
    if (!(lang %in% allowed)) {
      .lcqc_cert_refuse(.lcqc_cert_rule_rows("template", "lang_not_allowed", "refuse", list(list(langs = lang))),
                        what = "No rendition can be added")
    }
    c(list(document_id = did, payload = p), as.list(d))
  })
  files <- .lcqc_cert_draw_all(db, pre$payload_json, pre$verify_code, pre$payload_sha256, lang)
  on.exit(unlink(unlist(files)), add = TRUE)
  put <- lcqc_archive_put(db, files[[1]], "document", original_name = .lcqc_cert_file_name(pre$payload, lang))
  put$kind <- "document"
  lcqc_db_write(db, function(con, ctx) {
    .lcqc_archive_row(con, ctx, put)
    .lcqc_x(con, "INSERT INTO certificate_file (document_id, lang, sha256, created_at, created_by) VALUES (?, ?, ?, ?, ?)",
            pre$document_id, lang, put$sha256, ctx$at, ctx$login)
    .lcqc_db_log(con, ctx, "document", pre$document_id, "render", detail = list(number = pre$number, lang = lang,
                                                                               sha256 = put$sha256))
    list(document_id = pre$document_id, lang = lang, sha256 = put$sha256)
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Queries
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Certificates and certificate requests
#'
#' @description \code{lcqc_db_certificate_requests()} lists certificate requests; \code{lcqc_db_certificates()} lists
#' certificates; \code{lcqc_db_certificate()} returns one certificate with its payload, renditions, tests and history;
#' \code{lcqc_db_certificate_file()} gives a verified local copy of a rendition.
#'
#' @param db An open database.
#' @param status For requests: \code{"pending"} (default), \code{"approved"}, \code{"rejected"},
#' \code{"withdrawn"} or \code{NULL} (all). For certificates: \code{"issued"}, \code{"superseded"}, \code{"void"} or
#' \code{NULL} (all, the default).
#' @param column,lot,batch Filters: a column (id or serial), a lot (id or number), a batch (id, uid or
#' \code{"B-000012"}: requests whose tests the batch saved).
#' @param product For requests: one or more products (ids, uids or part numbers) of the columns.
#' @param from,to Dates (issued, company time zone days; \code{Date} or \code{"YYYY-MM-DD"}).
#' @param id A certificate: document id, uid, number or verification code.
#' @param lang The rendition (\code{NULL}: the first one made).
#'
#' @return \code{lcqc_db_certificate_requests()} and \code{lcqc_db_certificates()}: \code{data.frame}s (the
#' certificates with \code{needs_review}: their basis changed after issue, \code{v_certificate_basis}). The requests
#' also have, from the basis each was made on (the Approvals page): \code{auto_verdict} (of the deciding evaluation),
#' \code{verdict} (the group's, else the analysis's), \code{flags} (a list column: the blocking flags of the basis
#' evaluations and batch items), \code{acks} (a list column: their acknowledgements merged with the request's, flag ->
#' reason; the request's own as JSON in \code{request_acks}), \code{flag_detail} (a list column: the basis
#' evaluation's flag detail, such as the automatic verdict of a test with peaks edited by hand; \code{NULL} when there
#' is none), \code{analysis_numbers}, \code{group_number}, \code{batch_numbers} (texts), \code{self_approval}
#' (\code{TRUE} when the current login requested it or saved a test it rests on) and \code{four_eyes_block}
#' (\code{TRUE} when "always a second person" is on and the current login therefore cannot approve it).
#' \code{lcqc_db_certificate()}: a \code{list} with \code{document}, \code{certificate} (without the payload text),
#' \code{payload} (parsed), \code{files}, \code{tests}, \code{links}, \code{basis} (the row of
#' \code{v_certificate_basis}, issued certificates only), \code{request} and \code{events}.
#' \code{lcqc_db_certificate_file()}: the path of the verified copy.
#' @export
lcqc_db_certificate_requests <- function(db, status = "pending", column = NULL, lot = NULL, batch = NULL, product = NULL) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    w <- character()
    p <- list()
    if (!is.null(status)) { w <- c(w, paste("r.status IN", .lcqc_in(length(status)))); p <- c(p, as.list(status)) }
    if (!is.null(column)) { w <- c(w, "r.column_id = ?"); p <- c(p, list(.lcqc_column_id(con, column))) }
    if (!is.null(product)) {
      pids <- vapply(as.list(product), function(x) as.numeric(.lcqc_ref_id(con, x, "product", "product_id", keycol = "part_key",
                                                                         entity = "product")), numeric(1))
      w <- c(w, paste("c.product_id IN", .lcqc_in(length(pids))))
      p <- c(p, as.list(pids))
    }
    if (!is.null(lot)) {
      lids <- .lcqc_lot_tree(con, .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot"))
      w <- c(w, paste0("(c.lot_id IN (", .lcqc_id_list(lids), ") OR r.lot_id IN (", .lcqc_id_list(lids), "))"))
    }
    d <- DBI::dbGetQuery(con, paste("SELECT r.request_id, r.uid, r.kind, r.number, r.revision, r.status, r.column_id,
                                            c.serial, p.part_number, l.lot_number, r.langs, r.requested_at, r.requested_by,
                                            r.reason, r.deviation_ref, r.deviation_reason, r.acks, r.supersedes_id,
                                            r.decided_at, r.decided_by, r.decision_reason, r.document_id, r.basis_json,
                                            v.version_no AS template_version, t.name AS template_name
                                       FROM cert_request r LEFT JOIN lc_column c ON c.column_id = r.column_id
                                       LEFT JOIN product p ON p.product_id = c.product_id
                                       LEFT JOIN lot l ON l.lot_id = c.lot_id
                                       JOIN cert_template_version v ON v.tversion_id = r.tversion_id
                                       JOIN cert_template t ON t.template_id = v.template_id",
                                    if (length(w)) paste("WHERE", paste(w, collapse = " AND ")),
                                    "ORDER BY r.requested_at, r.request_id"), params = if (length(p)) p)
    if (!is.null(batch)) {
      bid <- .lcqc_batch_ref(con, batch)
      uids <- .lcqc_q(con, "SELECT a.uid FROM batch_item bi JOIN analysis a ON a.analysis_id = bi.analysis_id
                            WHERE bi.batch_id = ?", bid)$uid
      keep <- vapply(d$basis_json, function(j) any(unlist(.lcqc_json_read(j, simplify = FALSE)$analyses) %in% uids), logical(1))
      d <- d[keep, , drop = FALSE]
    }
    d$age_days <- as.numeric(difftime(Sys.time(), as.POSIXct(sub("Z$", "", sub("T", " ", d$requested_at)), tz = "UTC"),
                                      units = "days"))
    d <- .lcqc_cert_requests_basis(con, db, d)
    rownames(d) <- NULL
    d
  })
}

# The Approvals page's columns of request rows d (inside a transaction), from each request's stored basis (basis_json:
# what was requested, as the approval compares it): auto_verdict and verdict (the deciding evaluation's automatic
# verdict and the group's, else the analysis's verdict), flags (list: the blocking flags of the basis evaluations and
# batch items), acks (list: their acknowledgements merged with the request's, flag -> reason; the request's own JSON
# stays in request_acks), flag_detail (list: the
# basis evaluation's flag_detail when the database has it, PE4), analysis_numbers, group_number, batch_numbers,
# self_approval (the current login requested it or saved a test it rests on) and four_eyes_block (self_approval with
# "always a second person" on: the current login cannot approve it). A few queries for all rows, not one per row.
.lcqc_cert_requests_basis <- function(con, db, d) {
  n <- nrow(d)
  req_acks <- d$acks
  d$request_acks <- req_acks
  d$auto_verdict <- rep(NA_character_, n)
  d$verdict <- rep(NA_character_, n)
  d$flags <- rep(list(character()), n)
  d$acks <- rep(list(list()), n)
  d$flag_detail <- rep(list(NULL), n)
  d$analysis_numbers <- rep(NA_character_, n)
  d$group_number <- rep(NA_character_, n)
  d$batch_numbers <- rep(NA_character_, n)
  d$self_approval <- rep(FALSE, n)
  d$four_eyes_block <- rep(FALSE, n)
  if (!n) return(d)
  bs <- lapply(d$basis_json, function(j) .lcqc_json_read(j, simplify = FALSE) %||% list())
  txt <- function(x) as.character(unlist(x))
  uids_a <- unique(unlist(lapply(bs, function(b) txt(b$analyses))))
  uids_e <- unique(unlist(lapply(bs, function(b) c(txt(b$evaluation), txt(b$member_evaluations)))))
  uids_g <- unique(unlist(lapply(bs, function(b) txt(b$group))))
  inq <- function(sql, ids) {
    ids <- ids[!is.na(ids) & nzchar(ids)]
    if (!length(ids)) return(NULL)
    DBI::dbGetQuery(con, sprintf(sql, .lcqc_in(length(ids))), params = as.list(ids))
  }
  an <- inq("SELECT analysis_id, uid, verdict, auto_verdict, batch_id, saved_by, created_by FROM analysis WHERE uid IN %s", uids_a)
  has_fd <- "flag_detail" %in% DBI::dbListFields(con, "evaluation")
  ev <- inq(paste0("SELECT uid, flags, acks, auto_verdict", if (has_fd) ", flag_detail" else "", " FROM evaluation WHERE uid IN %s"), uids_e)
  gr <- inq("SELECT group_id, uid, verdict FROM replicate_group WHERE uid IN %s", uids_g)
  bi <- if (!is.null(an) && nrow(an)) {
    DBI::dbGetQuery(con, paste0("SELECT analysis_id, flags, acks FROM batch_item WHERE analysis_id IN (",
                                .lcqc_id_list(an$analysis_id), ")"))
  }
  blocking <- lcqc_flags()$flag[lcqc_flags()$blocking]
  # (logins compared ignoring letter case and surrounding spaces; normalised once for all rows: trimws() per row and
  # login took most of the time of 200 requests, WP6 performance)
  norm <- function(x) tolower(trimws(x))
  login_n <- norm(.lcqc_txt1(db$actor$login))
  req_n <- norm(d$requested_by)
  if (!is.null(an)) {
    an$created_n <- norm(an$created_by)
    an$saved_n <- norm(an$saved_by)
  }
  four <- .lcqc_cert_meta(con)$four_eyes
  ackl <- function(j) { x <- .lcqc_json_read(j, simplify = FALSE); if (is.list(x)) x else list() }
  for (i in seq_len(n)) {
    b <- bs[[i]]
    ai <- if (!is.null(an)) an[an$uid %in% txt(b$analyses), , drop = FALSE] else NULL
    e_main <- if (!is.null(ev)) ev[ev$uid %in% txt(b$evaluation), , drop = FALSE] else NULL
    e_all <- if (!is.null(ev)) ev[ev$uid %in% c(txt(b$evaluation), txt(b$member_evaluations)), , drop = FALSE] else NULL
    g <- if (!is.null(gr)) gr[gr$uid %in% txt(b$group), , drop = FALSE] else NULL
    if (!is.null(e_main) && nrow(e_main)) d$auto_verdict[i] <- e_main$auto_verdict[1]
    d$verdict[i] <- if (!is.null(g) && nrow(g)) g$verdict[1] else if (!is.null(ai) && nrow(ai)) ai$verdict[1] else NA_character_
    fl <- unlist(lapply(e_all$flags, .lcqc_eval_flags_of))
    ak <- list()
    for (j in seq_len(if (is.null(e_all)) 0L else nrow(e_all))) { x <- ackl(e_all$acks[j]); ak[names(x)] <- x }
    bii <- if (!is.null(bi) && !is.null(ai)) bi[bi$analysis_id %in% ai$analysis_id, , drop = FALSE] else NULL
    for (j in seq_len(if (is.null(bii)) 0L else nrow(bii))) {
      fl <- c(fl, .lcqc_eval_flags_of(bii$flags[j]))
      x <- ackl(bii$acks[j])
      ak[names(x)] <- x
    }
    x <- ackl(req_acks[i])
    ak[names(x)] <- x
    fl <- unique(fl[!grepl("^error:", fl)])
    d$flags[[i]] <- fl[sub(":.*$", "", fl) %in% blocking]
    d$acks[[i]] <- lapply(ak, function(v) as.character(unlist(v))[1])
    if (has_fd && !is.null(e_main) && nrow(e_main) && !is.na(e_main$flag_detail[1])) {
      d$flag_detail[i] <- list(.lcqc_json_read(e_main$flag_detail[1], simplify = FALSE))
    }
    if (!is.null(ai) && nrow(ai)) {
      d$analysis_numbers[i] <- paste(.lcqc_a_number(ai$analysis_id), collapse = ", ")
      bn <- unique(stats::na.omit(ai$batch_id))
      if (length(bn)) d$batch_numbers[i] <- paste(.lcqc_b_number(bn), collapse = ", ")
    }
    if (!is.null(g) && nrow(g)) d$group_number[i] <- .lcqc_g_number(g$group_id[1])
    savers <- if (!is.null(ai) && nrow(ai)) unique(stats::na.omit(c(ai$created_n, ai$saved_n))) else character()
    d$self_approval[i] <- !is.na(login_n) && (isTRUE(req_n[i] == login_n) || login_n %in% savers)
    d$four_eyes_block[i] <- four && d$self_approval[i] && identical(d$status[i], "pending")
  }
  d
}

#' @rdname lcqc_db_certificate_requests
#' @export
lcqc_db_certificates <- function(db, column = NULL, lot = NULL, status = NULL, from = NULL, to = NULL) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    w <- "d.kind IN ('column_certificate', 'lot_certificate')"
    p <- list()
    if (!is.null(status)) { w <- c(w, paste("d.status IN", .lcqc_in(length(status)))); p <- c(p, as.list(status)) }
    if (!is.null(column)) { w <- c(w, "d.column_id = ?"); p <- c(p, list(.lcqc_column_id(con, column))) }
    if (!is.null(lot)) {
      lids <- .lcqc_lot_tree(con, .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot"))
      w <- c(w, paste0("(c.lot_id IN (", .lcqc_id_list(lids), ") OR d.lot_id IN (", .lcqc_id_list(lids), "))"))
    }
    d <- DBI::dbGetQuery(con, paste("SELECT d.document_id, d.uid, d.kind, d.number, d.revision, d.status, d.column_id,
                                            c.serial, p.part_number, l.lot_number, d.issued_at, d.issued_by, d.supersedes_id,
                                            s.number AS supersedes_number, s.revision AS supersedes_revision, d.void_reason,
                                            ce.approved_name, ce.test_date, ce.analyst, ce.verify_code, ce.payload_sha256,
                                            ce.self_approved, ce.deviation_ref, ce.request_id,
                                            (SELECT group_concat(f.lang, ',') FROM certificate_file f
                                              WHERE f.document_id = d.document_id) AS langs,
                                            (SELECT b.n_analyses_changed + b.n_deciders_moved + b.n_properties_changed + b.n_evaluations_changed
                                               FROM v_certificate_basis b WHERE b.document_id = d.document_id) AS review
                                       FROM document d JOIN certificate ce ON ce.document_id = d.document_id
                                       LEFT JOIN document s ON s.document_id = d.supersedes_id
                                       LEFT JOIN lc_column c ON c.column_id = d.column_id
                                       LEFT JOIN product p ON p.product_id = c.product_id
                                       LEFT JOIN lot l ON l.lot_id = c.lot_id
                                      WHERE", paste(w, collapse = " AND "), "ORDER BY d.issued_at, d.document_id"),
                         params = if (length(p)) p)
    tz <- .lcqc_cert_meta(con)$company_tz
    day <- vapply(d$issued_at, .lcqc_cert_day, "", tz = tz, USE.NAMES = FALSE)
    keep <- rep(TRUE, nrow(d))
    if (!is.null(from)) keep <- keep & day >= .lcqc_db_date(from, "from")
    if (!is.null(to)) keep <- keep & day <= .lcqc_db_date(to, "to")
    d <- d[keep, , drop = FALSE]
    d$needs_review <- !is.na(d$review) & d$review > 0
    d$review <- NULL
    d$self_approved <- as.logical(d$self_approved)
    rownames(d) <- NULL
    d
  })
}

#' @rdname lcqc_db_certificate_requests
#' @export
lcqc_db_certificate <- function(db, id) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    did <- .lcqc_cert_doc_ref(con, id)
    ce <- .lcqc_q(con, "SELECT * FROM certificate WHERE document_id = ?", did)
    payload <- jsonlite::fromJSON(ce$payload_json, simplifyVector = FALSE)
    ce$payload_json <- NULL
    list(document = .lcqc_q(con, "SELECT * FROM document WHERE document_id = ?", did), certificate = ce, payload = payload,
         files = .lcqc_q(con, "SELECT * FROM certificate_file WHERE document_id = ? ORDER BY created_at, lang", did),
         tests = .lcqc_q(con, "SELECT * FROM certificate_test WHERE document_id = ? ORDER BY seq", did),
         links = .lcqc_q(con, "SELECT * FROM document_link WHERE document_id = ?", did),
         basis = .lcqc_q(con, "SELECT * FROM v_certificate_basis WHERE document_id = ?", did),
         request = .lcqc_q(con, "SELECT * FROM cert_request WHERE request_id = ?", ce$request_id),
         events = .lcqc_q(con, "SELECT * FROM event WHERE (entity = 'document' AND entity_id = ?)
                                 OR (entity = 'cert_request' AND entity_id = ?) ORDER BY event_id", did, ce$request_id))
  })
}

#' @rdname lcqc_db_certificate_requests
#' @export
lcqc_db_certificate_file <- function(db, id, lang = NULL) {
  .lcqc_need_db()
  f <- lcqc_db_read(db, function(con) {
    did <- .lcqc_cert_doc_ref(con, id)
    r <- .lcqc_q(con, "SELECT lang, sha256 FROM certificate_file WHERE document_id = ? ORDER BY created_at, lang", did)
    if (!is.null(lang)) r <- r[r$lang == lang, , drop = FALSE]
    if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("The certificate has no rendition ", lang %||% "", "."),
                              entity = "certificate_file", key = lang)
    r[1, ]
  })
  lcqc_archive_get(db, f$sha256, dest = tempfile(fileext = ".pdf"))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Verification and export (5.6, 5.7)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Verify a certificate
#'
#' @description Tells whether a certificate is genuine: by its number or verification code (as printed), or by a PDF
#' file (compared with every rendition this database issued).
#'
#' @param db An open database.
#' @param text A certificate number (e.g. \code{"CC-2027-00012"}) or a verification code (\code{"3FA2-91C0-7B"};
#' letter case, spaces and dashes do not matter).
#' @param file A PDF file to check.
#'
#' @return A \code{data.frame} with \code{result} (\code{"genuine"}: the file is a rendition this database issued, or
#' the number or code exists, and the certificate is issued (valid); \code{"superseded"} or \code{"void"}: it was
#' issued by this database but is no longer valid (a later revision replaced it, or it was voided); \code{"not_issued_copy"}: the number of the file exists but the file is not the issued
#' copy (re-saved, stamped or altered: check it by the verification code); \code{"unknown"}: not issued by this
#' database; \code{"altered_record"}: the stored record does not match its hash), \code{document_id}, \code{number},
#' \code{revision}, \code{status}, \code{lang} (the rendition, for a file), \code{issued_at}, \code{serial},
#' \code{part_number}, \code{verify_code} and \code{message} (English; labels in
#' \code{lcqc_labels(lang, "cert_verify")}). A number gives one row per revision.
#'
#' @details The verification code is the main check (R27): it is derived from the hash of the certificate's payload,
#' so it identifies what was certified whatever the file. The stored payload is hashed again on every check. A file is
#' recognised by its SHA-256; a file that is not a rendition is reported as \code{"not_issued_copy"} when a certificate
#' number of this database appears in its name or in its uncompressed text (or in \code{text}).
#' @export
lcqc_db_certificate_verify <- function(db, text = NULL, file = NULL) {
  .lcqc_need_db()
  if (is.null(text) && is.null(file)) stop("Give a number, a verification code or a file.", call. = FALSE)
  sha <- if (!is.null(file)) lcqc_sha256(path = file) else NA_character_
  hints <- character()
  if (!is.null(file)) {
    hints <- c(hints, basename(file))
    raw <- tryCatch(readBin(file, "raw", min(file.size(file), 5e6)), error = function(e) raw())
    hints <- c(hints, tryCatch(rawToChar(raw[raw != as.raw(0)]), error = function(e) ""))
  }
  lcqc_db_read(db, function(con) {
    base <- "SELECT d.document_id, d.number, d.revision, d.status, d.issued_at, c.serial, p.part_number, ce.verify_code,
                    ce.payload_json, ce.payload_sha256
               FROM document d JOIN certificate ce ON ce.document_id = d.document_id
               LEFT JOIN lc_column c ON c.column_id = d.column_id LEFT JOIN product p ON p.product_id = c.product_id"
    res <- function(rows, result, lang = NA_character_) {
      if (!nrow(rows)) {
        return(data.frame(result = result, document_id = NA_real_, number = NA_character_, revision = NA_integer_,
                          status = NA_character_, lang = lang, issued_at = NA_character_, serial = NA_character_,
                          part_number = NA_character_, verify_code = NA_character_,
                          message = .lcqc_cert_verify_text(result, list()), stringsAsFactors = FALSE))
      }
      ok <- vapply(rows$payload_json, function(j) lcqc_sha256(text = j), "") == rows$payload_sha256
      r <- ifelse(ok, result, "altered_record")
      # (a genuine certificate that is no longer valid says so in its result, not only in its message; review 1 of
      # WP4, doubt 5)
      r <- ifelse(r == "genuine" & rows$status %in% c("void", "superseded"), rows$status, r)
      data.frame(result = r, document_id = rows$document_id, number = rows$number, revision = rows$revision,
                 status = rows$status, lang = lang, issued_at = rows$issued_at, serial = rows$serial,
                 part_number = rows$part_number, verify_code = rows$verify_code,
                 message = vapply(seq_len(nrow(rows)), function(i) .lcqc_cert_verify_text(
                   if (r[i] == "genuine" && is.na(lang)) "found" else r[i],
                   list(number = rows$number[i], revision = rows$revision[i], lang = lang, issued = rows$issued_at[i],
                        status = rows$status[i])), ""), stringsAsFactors = FALSE)
    }
    if (!is.na(sha)) {
      f <- .lcqc_q(con, "SELECT document_id, lang FROM certificate_file WHERE sha256 = ?", sha)
      if (nrow(f)) {
        return(res(DBI::dbGetQuery(con, paste(base, "WHERE d.document_id = ?"), params = list(f$document_id[1])),
                   "genuine", f$lang[1]))
      }
    }
    if (!is.null(text)) {
      s <- trimws(as.character(text)[1])
      code <- toupper(gsub("[^0-9A-Fa-f]", "", s))
      if (nchar(code) %in% c(10L, 12L) && grepl("^[0-9A-Fa-f -]+$", s)) {
        vc <- .lcqc_cert_verify_code(tolower(code), nchar(code))
        r <- DBI::dbGetQuery(con, paste(base, "WHERE ce.verify_code = ?"), params = list(vc))
        if (nrow(r)) return(res(r, if (!is.na(sha)) "not_issued_copy" else "genuine"))
      }
      r <- DBI::dbGetQuery(con, paste(base, "WHERE d.number = ? COLLATE NOCASE ORDER BY d.revision"), params = list(s))
      if (nrow(r)) return(res(r, if (!is.na(sha)) "not_issued_copy" else "genuine"))
      if (is.na(sha)) return(res(r, "unknown"))
    }
    # a file that is not a rendition: does it name a certificate of this database?
    nums <- .lcqc_q(con, "SELECT DISTINCT number FROM document WHERE kind IN ('column_certificate', 'lot_certificate')")$number
    hit <- nums[vapply(nums, function(n) any(grepl(n, hints, fixed = TRUE, useBytes = TRUE)), logical(1))]
    if (length(hit)) {
      return(res(DBI::dbGetQuery(con, paste(base, "WHERE d.number = ? ORDER BY d.revision"), params = list(hit[1])), "not_issued_copy"))
    }
    res(data.frame(), "unknown")
  })
}

# The words of the certificates section of the trace report (R/db_trace.R), from lcqc_labels().
.lcqc_trace_cert_labels <- function(lang = "en") {
  if (!lang %in% c("en", "ru", "tr")) lang <- "en"
  s <- lcqc_labels(lang, "cert_section")
  k <- lcqc_labels(lang, "cert_col")
  t <- lcqc_labels(lang, "cert_term")
  r <- lcqc_labels(lang, "cert_release")
  c(certificates = s[["certificates"]], cert_number = k[["number"]], cert_revision = trimws(sub("{revision}", "", t[["revision"]], fixed = TRUE)),
    cert_approved = r[["approved_by"]], cert_verify = t[["verify_code"]], cert_langs = t[["languages"]])
}

# The English text of a verification result.
.lcqc_cert_verify_text <- function(result, params) {
  txt <- lcqc_labels("en", "cert_verify")[[result]]
  for (k in names(params)) txt <- gsub(paste0("{", k, "}"), as.character(params[[k]] %|na|% ""), txt, fixed = TRUE)
  txt
}

#' @title Export certificates for web upload
#'
#' @description Copies the renditions of issued certificates out of the archive into a folder, with an
#' \code{index.csv} that lists them (and the superseded and void ones with their status, without files), for upload
#' to a web site that serves the lookup URL.
#'
#' @param db An open database.
#' @param ids Certificates: document ids, uids, numbers or verification codes.
#' @param dir The folder (created when needed).
#' @param lang \code{NULL} (every rendition) or the languages to export.
#' @param name The file name pattern with the tokens \code{\{part_number\}}, \code{\{serial\}}, \code{\{number\}},
#' \code{\{revision\}} and \code{\{lang\}} (characters not allowed in file names become \code{-}).
#'
#' @param zip \code{NULL}, or the path of a zip file to write the renditions and \code{index.csv} into (the
#' "Download" of the Approvals page; entries stored, readable by any zip program). With \code{zip}, \code{dir} may be
#' left out: the files are then gathered in a temporary folder that is removed afterwards.
#'
#' @return The \code{index.csv} table (a \code{data.frame}: serial, part number, lot, number, revision, language,
#' status, issued at, verification code, file), invisibly; with \code{zip}, its path is attribute \code{zip}. Pending
#' requests are never exported.
#' @export
lcqc_db_certificate_export <- function(db, ids, dir = NULL, lang = NULL,
                                       name = "{part_number}_{serial}_{number}_r{revision}_{lang}.pdf", zip = NULL) {
  .lcqc_need_db()
  if (is.null(dir)) {
    if (is.null(zip)) stop("Give the folder to export to, or a zip file.", call. = FALSE)
    dir <- tempfile("lcqc_export_")
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  }
  rows <- lcqc_db_read(db, function(con) {
    dids <- vapply(as.list(ids), function(x) as.numeric(.lcqc_cert_doc_ref(con, x)), numeric(1))
    DBI::dbGetQuery(con, paste0("SELECT d.document_id, d.number, d.revision, d.status, d.issued_at, c.serial, p.part_number,
                                        l.lot_number, ce.verify_code, f.lang, f.sha256
                                   FROM document d JOIN certificate ce ON ce.document_id = d.document_id
                                   JOIN certificate_file f ON f.document_id = d.document_id
                                   LEFT JOIN lc_column c ON c.column_id = d.column_id
                                   LEFT JOIN product p ON p.product_id = c.product_id LEFT JOIN lot l ON l.lot_id = c.lot_id
                                  WHERE d.document_id IN (", .lcqc_id_list(dids), ") ORDER BY d.number, d.revision, f.lang"))
  })
  if (!is.null(lang)) rows <- rows[rows$lang %in% lang, , drop = FALSE]
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  safe <- function(x) gsub("[^A-Za-z0-9._+-]+", "-", ifelse(is.na(x), "", as.character(x)))
  rows$file <- NA_character_
  for (i in seq_len(nrow(rows))) {
    if (rows$status[i] != "issued") next
    fn <- name
    for (k in c("part_number", "serial", "number", "revision", "lang")) {
      fn <- gsub(paste0("{", k, "}"), safe(if (k == "lang") sub("+", "-", rows$lang[i], fixed = TRUE) else rows[[k]][i]),
                 fn, fixed = TRUE)
    }
    dest <- file.path(dir, fn)
    if (file.exists(dest)) { Sys.chmod(dest, "0666"); unlink(dest) }
    lcqc_archive_get(db, rows$sha256[i], dest = dest)
    rows$file[i] <- fn
  }
  idx <- data.frame(serial = rows$serial, part_number = rows$part_number, lot = rows$lot_number, number = rows$number,
                    revision = rows$revision, language = rows$lang, status = rows$status, issued_at = rows$issued_at,
                    verification_code = rows$verify_code, file = rows$file, stringsAsFactors = FALSE)
  # (UTF-8 with a byte-order mark, so that spreadsheet programs read it as UTF-8)
  txt <- enc2utf8(utils::capture.output(utils::write.csv(idx, row.names = FALSE, na = "")))
  con <- file(file.path(dir, "index.csv"), open = "wb")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(paste0(paste(txt, collapse = "\r\n"), "\r\n"))), con)
  close(con)
  if (!is.null(zip)) {
    fs <- c(rows$file[!is.na(rows$file)], "index.csv")
    .lcqc_zip_store(zip, file.path(dir, fs), fs)
    attr(idx, "zip") <- zip
  }
  invisible(idx)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The ship gate (5.9, Q4) and the 'certificates' check
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Why a column cannot ship for want of a certificate (inside a transaction): NA when it has an issued column
# certificate whose basis still matches the record; else "no_template" (no approved column template resolves at
# all: "set up a certificate template"), "no_certificate" or "certificate_review" (with attr(, "number")). There is
# no policy and no way round it (Q4): a column always ships with a certificate.
.lcqc_ship_gate <- function(con, column_id) {
  d <- .lcqc_q(con, "SELECT document_id, number FROM document WHERE column_id = ? AND kind = 'column_certificate'
                     AND status = 'issued'", column_id)
  if (!nrow(d)) {
    dec <- .lcqc_db_deciding(con, column_id)$analysis_id
    v <- if (is.na(dec)) NA else .lcqc_q(con, "SELECT method_version_id AS v FROM analysis WHERE analysis_id = ?", dec)$v
    if (is.null(.lcqc_cert_template_for_con(con, column_id, v))) return("no_template")
    return("no_certificate")
  }
  # (a replaced evaluation counts too: run values amended, a one-off specification or a re-evaluation after issue;
  # review 1 of WP4, finding 5)
  b <- .lcqc_q(con, "SELECT n_analyses_changed + n_deciders_moved + n_properties_changed + n_evaluations_changed AS n FROM v_certificate_basis
                     WHERE document_id = ?", d$document_id)$n
  if (length(b) && !is.na(b) && b > 0) return(structure("certificate_review", number = d$number))
  NA_character_
}

# The 'certificates' check of lcqc_db_check() (registered in .lcqc_db_checks): pending requests older than 30 days
# (info: a reminder), certificates whose payload no longer matches its hash or verification code (error), numbers
# that are neither on a certificate nor on a pending request nor lapsed (error), issued certificates whose basis
# changed (warning), renditions whose archive file is not recorded (error); deep: a sample of renditions drawn again
# from the stored payload (.cert_draw(dump = TRUE) of R/cert_pdf.R, when present), which must show the number and
# verification code, and their archived copies read back (hash verified) as PDFs of as many pages.
.lcqc_db_check_certificates <- function(db, scope = c("quick", "full", "deep"), progress = NULL) {
  scope <- match.arg(scope)
  out <- .lcqc_db_problems()
  add <- function(sev, obj, det) out <<- rbind(out, .lcqc_db_problems("certificates", sev, obj, det))
  rows <- lcqc_db_read(db, function(con) {
    if (.lcqc_con_schema(con) < 2L) return(NULL)
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    list(pending = .lcqc_q(con, "SELECT request_id, number, requested_at FROM cert_request WHERE status = 'pending'"),
         certs = if (scope == "quick") .lcqc_q(con, "SELECT document_id, payload_json, payload_sha256, verify_code FROM certificate
                                                     ORDER BY document_id DESC LIMIT 50")
                 else .lcqc_q(con, "SELECT document_id, payload_json, payload_sha256, verify_code FROM certificate"),
         numbers = .lcqc_q(con, "SELECT n.kind, n.number FROM cert_number n WHERE n.document_id IS NULL AND n.lapsed_at IS NULL
                                 AND NOT EXISTS (SELECT 1 FROM cert_request r WHERE r.kind = n.kind AND r.number = n.number
                                                  AND r.status = 'pending')"),
         review = .lcqc_q(con, "SELECT number, revision, n_analyses_changed, n_deciders_moved, n_properties_changed, n_evaluations_changed
                                FROM v_certificate_basis WHERE n_analyses_changed + n_deciders_moved + n_properties_changed
                                                               + n_evaluations_changed > 0"),
         files = .lcqc_q(con, "SELECT f.document_id, f.lang, f.sha256 FROM certificate_file f
                               LEFT JOIN archive_file a ON a.sha256 = f.sha256 WHERE a.sha256 IS NULL"),
         sample = .lcqc_q(con, "SELECT c.document_id, c.payload_json, c.payload_sha256, c.verify_code, f.lang, f.sha256,
                                       d.number
                                FROM certificate c JOIN certificate_file f ON f.document_id = c.document_id
                                JOIN document d ON d.document_id = c.document_id
                                ORDER BY c.document_id DESC LIMIT 3"))
  })
  if (is.null(rows)) return(out)
  age <- as.numeric(difftime(Sys.time(), as.POSIXct(sub("Z$", "", sub("T", " ", rows$pending$requested_at)), tz = "UTC"),
                             units = "days"))
  for (i in which(!is.na(age) & age > 30)) {
    add("info", paste("request", rows$pending$number[i]), sprintf("pending for %d days: approve, reject or withdraw it", floor(age[i])))
  }
  for (i in seq_len(nrow(rows$certs))) {
    h <- lcqc_sha256(text = rows$certs$payload_json[i])
    if (!identical(h, rows$certs$payload_sha256[i])) add("error", paste("certificate", rows$certs$document_id[i]), "the payload does not match its hash")
    else if (!rows$certs$verify_code[i] %in% c(.lcqc_cert_verify_code(h, 10L), .lcqc_cert_verify_code(h, 12L))) {
      add("error", paste("certificate", rows$certs$document_id[i]), "the verification code does not match the payload")
    }
  }
  for (i in seq_len(nrow(rows$numbers))) add("error", paste("number", rows$numbers$number[i]), "reserved, but on no certificate or pending request and not lapsed")
  for (i in seq_len(nrow(rows$review))) {
    add("warning", paste("certificate", rows$review$number[i]), "no longer matches the record (basis changed): reissue or void it")
  }
  for (i in seq_len(nrow(rows$files))) add("error", paste("certificate", rows$files$document_id[i], rows$files$lang[i]), "the rendition is not in the archive records")
  if (scope == "deep") {
    draw <- get0(".cert_draw", envir = asNamespace("lcqc"), mode = "function", inherits = FALSE)
    if (is.null(draw)) {
      add("info", NA_character_, "renditions not re-drawn: the drawing code is not available")
    } else {
      # (each sampled rendition: drawn again from its stored payload, which must name the certificate's number and
      # verification code, and its archived copy (hash verified on retrieval) a PDF of as many pages; review 1 of WP4,
      # doubt 4: two drawings of one payload compared with each other could never differ)
      for (i in seq_len(nrow(rows$sample))) {
        s <- rows$sample[i, ]
        what <- tryCatch({
          p <- .lcqc_cert_render_payload(s$payload_json, s$verify_code, s$payload_sha256)
          d <- draw(p, s$lang, dump = TRUE)
          txt <- paste(d$text, collapse = "\n")
          if (!grepl(s$verify_code, txt, fixed = TRUE) || !grepl(s$number, txt, fixed = TRUE)) {
            "the rendition drawn again from its payload does not show its number and verification code"
          } else {
            f <- lcqc_archive_get(db, s$sha256)
            n <- .lcqc_pdf_pages(f)
            unlink(f)
            if (is.na(n)) "the archived rendition is not a PDF"
            else if (n > 0L && n != max(d$page)) sprintf("the archived rendition has %d page(s), drawn again %d", n, max(d$page))
            else NA_character_
          }
        }, error = function(e) paste("the rendition cannot be drawn again or read:", conditionMessage(e)))
        if (!is.na(what)) add("error", paste("certificate", s$document_id, s$lang), what)
      }
    }
  }
  .lcqc_db_progress(progress, 1, "certificates")
  out
}

# The number of pages of a PDF file counted from its page objects (/Type /Page), in the plain text and in the
# compressed object streams (/ObjStm, Flate: cairo writes them); NA when it is not a PDF, 0 when none are found.
.lcqc_pdf_pages <- function(path) {
  r <- readBin(path, "raw", file.size(path))
  if (length(r) < 5L || !identical(rawToChar(r[1:5]), "%PDF-")) return(NA_integer_)
  count <- function(x) {
    txt <- rawToChar(x[x != as.raw(0)])
    m <- gregexpr("/Type\\s*/Page([^s]|$)", txt, useBytes = TRUE)[[1]]
    if (m[1] < 0) 0L else length(m)
  }
  n <- count(r)
  objs <- grepRaw("/ObjStm", r, fixed = TRUE, all = TRUE)
  for (o in objs) {
    s <- grepRaw("stream", r, fixed = TRUE, offset = o)
    if (!length(s)) next
    a <- s + 6L
    if (a <= length(r) && r[a] == as.raw(13L)) a <- a + 1L
    if (a <= length(r) && r[a] == as.raw(10L)) a <- a + 1L
    e <- grepRaw("endstream", r, fixed = TRUE, offset = a)
    if (!length(e)) next
    z <- tryCatch(memDecompress(r[a:(e - 1L)], type = "gzip"), error = function(err) raw())
    n <- n + count(z)
  }
  n
}
