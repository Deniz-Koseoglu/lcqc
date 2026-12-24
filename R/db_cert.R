#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CERTIFICATE RECORDS (Phase 3 WP4, design/phase3_certificates_spec.md 1.2-1.5, 5.3-5.7, 5.9, 7.1, 11): the database
# side of column test certificates.
#
# * Settings (meta): the number formats (Q1), the company time zone, "always a second person" (cert_four_eyes, off by
#   default: Q2), instrument qualification (off: Q10), the default template; lcqc_db_cert_settings().
# * Templates and their versions (draft -> approved (frozen by trigger) -> retired), logos and images as archived
#   assets, template files (.lcqctemplate) in and out; signatories (the Windows logins that approve).
# * Numbering: a number is reserved at request (cert_number, MAX(seq) + 1 per kind and period under BEGIN IMMEDIATE),
#   used at approval, or lapsed with the reason. A gap is always explained; a number is never reused.
# * The rules (.lcqc_cert_rules(): one function for the dry run, the request and again at approval) and the approval
#   rules; request, approve, reject, withdraw, reissue (the same number, revision + 1), void, a further language
#   rendition, lapse.
# * The payload (R/db_cert_payload.R): the language-neutral canonical JSON of everything a certificate prints, frozen
#   and hashed (payload_sha256, the verification code) and logged in the event chain. It never holds the hand edits
#   of peaks (the peak editor's log; the user: "Do NOT include that in the report"), never the cause or reason of a
#   one-off specification (a mark inside LCQC only, Q4), and never a pass word beside a value outside the printed
#   limit (checked as printed, rounded half up to the printed decimals: rule "specs").
# * Verification, export for web upload, the ship gate of lcqc_db_ship() (Q4: a column ships only with an issued
#   certificate that still matches its record, v_certificate_basis), the 'certificates' check of lcqc_db_check().
# * Phase 4 hooks (section 11), built and unused: extra certificate and approval rules (.lcqc_cert_hooks) and the
#   compliance switches cert_four_eyes, cert_forbid_deviation and require_qualification.
#
# Drawing (R/cert_pdf.R, WP4 build 3) is called by name through .lcqc_cert_render(): lcqc_certificate_pdf(payload,
# file, lang, chrom, ref_chrom, logo, preview, images).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The clock of the certificate functions (a function of its own so that tests can move it across New Year).
.lcqc_cert_now <- function() Sys.time()

# Phase 4 hooks (spec 11): functions added here are consulted by .lcqc_cert_rules() (function(con, request, basis)
# -> rule rows, see .lcqc_cert_rule_rows) and by the approval rules (function(con, request, login) -> rule rows).
# Empty in 1.4.0.
.lcqc_cert_hooks <- new.env(parent = emptyenv())
.lcqc_cert_hooks$rules <- list()
.lcqc_cert_hooks$approval <- list()

# A refusal of the certificate rules: class lcqc_cert_rules (request, dry run) or lcqc_cert_approval (approval), with
# $rules (the rule table), $code (the first refusing code) and $params.
.lcqc_cert_refuse <- function(rules, class = "lcqc_cert_rules", what = "The certificate cannot be requested") {
  r <- rules[rules$state == "refuse", , drop = FALSE]
  msg <- vapply(seq_len(nrow(r)), function(i) .lcqc_cert_rule_text(r$code[i], r$params[[i]]), "")
  .lcqc_abort(c(class, "lcqc_cert_error"), paste0(what, ": ", paste(msg, collapse = " ")), code = r$code[1],
              rules = rules, params = r$params[[1]])
}

# The English text of a rule code with its parameters filled in (lcqc_labels("en", "cert_rule")).
.lcqc_cert_rule_text <- function(code, params = list(), lang = "en") {
  lab <- lcqc_labels(lang, "cert_rule")
  txt <- if (code %in% names(lab)) lab[[code]] else code
  for (k in names(params)) {
    v <- params[[k]]
    txt <- gsub(paste0("{", k, "}"), paste(as.character(unlist(v)), collapse = ", "), txt, fixed = TRUE)
  }
  txt
}

# Rule rows: data.frame(rule, code, state, params (a list column)).
.lcqc_cert_rule_rows <- function(rule = character(), code = character(), state = character(), params = list()) {
  d <- data.frame(rule = as.character(rule), code = as.character(code), state = as.character(state),
                  stringsAsFactors = FALSE)
  d$params <- if (length(params)) params else rep(list(list()), nrow(d))
  d
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Settings (meta)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The certificate settings as read inside a transaction.
.lcqc_cert_meta <- function(con) {
  g <- function(k, d) { v <- .lcqc_db_meta_get(con, k); if (is.na(v) || !nzchar(trimws(v))) d else trimws(v) }
  list(format_column = g("cert_format_column", "CC-{YYYY}-{#####}"), format_lot = g("cert_format_lot", "LC-{YYYY}-{####}"),
       company_tz = g("company_tz", "UTC"), four_eyes = identical(g("cert_four_eyes", "0"), "1"),
       require_qualification = identical(g("require_qualification", "0"), "1"),
       forbid_deviation = identical(g("cert_forbid_deviation", "0"), "1"),
       default_template_uid = g("default_cert_template_uid", NA_character_))
}

#' @title Certificate settings of a database
#'
#' @description Reads or changes the database-wide certificate settings: the number formats, the company time zone,
#' "always a second person", the instrument qualification check, deviations and the default certificate template.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); writable to change settings.
#' @param values \code{NULL} to read, or a named \code{list} of the settings to change: \code{format_column},
#' \code{format_lot} (number formats with the tokens \code{\{YYYY\}}, \code{\{YY\}} and one counter
#' \code{\{#####\}}, the number of \code{#} giving its width), \code{company_tz} (an Olson time zone, e.g.
#' \code{"Europe/Istanbul"}: the year of a number and the dates printed are this zone's), \code{four_eyes}
#' (\code{TRUE}: the approver must differ from the requester and from whoever saved the tests), \code{require_qualification}
#' (\code{TRUE}: a chosen instrument must be qualified on the test date), \code{forbid_deviation} (\code{TRUE}: no
#' certificate on a deviation) and \code{default_template} (a column certificate template, by id, uid or name, used
#' when neither the method version nor the product line names one; \code{NA} clears it).
#' @param reason Why (required to change settings).
#'
#' @return A \code{list} of the settings (after the change): \code{format_column}, \code{format_lot},
#' \code{company_tz}, \code{four_eyes}, \code{require_qualification}, \code{forbid_deviation},
#' \code{default_template_uid} and \code{default_template} (its name).
#'
#' @details The defaults: \code{CC-\{YYYY\}-\{#####\}} and \code{LC-\{YYYY\}-\{####\}} (decision Q1), the time zone of
#' the computer that upgraded the database, \code{four_eyes = FALSE} (Q2: self-approval is allowed and recorded),
#' \code{require_qualification = FALSE} (Q10), \code{forbid_deviation = FALSE}. A format restarts its counter each
#' calendar year (company time zone) when it has \code{\{YYYY\}} or \code{\{YY\}}. Changing a format renumbers nothing;
#' a format that would give a number already used is refused when the number is reserved. Each change is logged as a
#' \code{database} event with the old and new values and the reason.
#'
#' @seealso \code{\link{lcqc_db_certificate_request}}
#' @export
lcqc_db_cert_settings <- function(db, values = NULL, reason = NULL) {
  .lcqc_need_db()
  read <- function(con) {
    m <- .lcqc_cert_meta(con)
    nm <- if (is.na(m$default_template_uid)) NA_character_ else
      .lcqc_q(con, "SELECT name FROM cert_template WHERE uid = ?", m$default_template_uid)$name[1]
    c(m, list(default_template = nm %||% NA_character_))
  }
  if (is.null(values) || !length(values)) return(lcqc_db_read(db, read))
  values <- as.list(values)
  allowed <- c("format_column", "format_lot", "company_tz", "four_eyes", "require_qualification", "forbid_deviation",
               "default_template")
  bad <- setdiff(names(values), allowed)
  if (is.null(names(values)) || length(bad)) stop("Unknown certificate setting(s): ", paste(bad, collapse = ", "), call. = FALSE)
  .lcqc_db_need_reason(reason, "changing the certificate settings")
  reason <- .lcqc_db_reason(reason)
  for (k in intersect(names(values), c("format_column", "format_lot"))) .lcqc_cert_format_parse(values[[k]], error = TRUE)
  if (!is.null(values$company_tz)) {
    tz <- .lcqc_txt1(values$company_tz)
    if (is.na(tz) || !(tz %in% c("UTC", OlsonNames()))) {
      .lcqc_abort("lcqc_db_rule", paste0("'", values$company_tz, "' is not a time zone."), code = "time_zone", value = tz)
    }
  }
  lcqc_db_write(db, function(con, ctx) {
    old <- .lcqc_cert_meta(con)
    fc <- .lcqc_txt1(values$format_column %||% old$format_column)
    fl <- .lcqc_txt1(values$format_lot %||% old$format_lot)
    if (identical(toupper(fc), toupper(fl))) {
      .lcqc_abort(c("lcqc_cert_number", "lcqc_cert_error"), "Column and lot certificates need different number formats.",
                  code = "number_formats_same", format = fc)
    }
    keys <- c(format_column = "cert_format_column", format_lot = "cert_format_lot", company_tz = "company_tz",
              four_eyes = "cert_four_eyes", require_qualification = "require_qualification",
              forbid_deviation = "cert_forbid_deviation", default_template = "default_cert_template_uid")
    changes <- list()
    for (k in names(values)) {
      v <- values[[k]]
      new <- if (k %in% c("four_eyes", "require_qualification", "forbid_deviation")) {
        if (isTRUE(as.logical(v[1]))) "1" else "0"
      } else if (k == "default_template") {
        if (.lcqc_blank(v)) "" else {
          tid <- .lcqc_cert_template_ref(con, v)
          t <- .lcqc_q(con, "SELECT uid, kind FROM cert_template WHERE template_id = ?", tid)
          if (!identical(t$kind, "column")) {
            .lcqc_abort("lcqc_db_rule", "The default template must be a column certificate template.", code = "template_kind")
          }
          t$uid
        }
      } else .lcqc_txt1(v)
      before <- .lcqc_db_meta_get(con, keys[[k]])
      if (.lcqc_same(before, new)) next
      .lcqc_db_meta_set(con, keys[[k]], new)
      changes[[keys[[k]]]] <- list(before, new)
    }
    if (length(changes)) .lcqc_db_log(con, ctx, "database", NULL, "update", detail = changes, reason = reason)
    invisible(NULL)
  }, reason = reason)
  lcqc_db_read(db, read)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Numbering (5.4)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A number format checked: list(ok, width, yearly, message). error = TRUE stops (lcqc_cert_number, code
# number_format) when it is not valid. A format has exactly one counter {#...} (1-12 #), may have {YYYY} and {YY},
# and literal text without braces or control characters.
.lcqc_cert_format_parse <- function(format, error = FALSE) {
  f <- .lcqc_txt1(format)
  no <- function(msg) {
    if (error) .lcqc_abort(c("lcqc_cert_number", "lcqc_cert_error"), msg, code = "number_format", format = f)
    list(ok = FALSE, width = NA_integer_, yearly = NA, message = msg)
  }
  if (is.na(f)) return(no("A number format must be given."))
  tk <- regmatches(f, gregexpr("\\{[^{}]*\\}", f))[[1]]
  rest <- gsub("\\{[^{}]*\\}", "", f)
  if (grepl("[{}]", rest) || grepl("[[:cntrl:]]", f)) return(no(paste0("The number format '", f, "' has unmatched braces or control characters.")))
  inner <- gsub("[{}]", "", tk)
  bad <- inner[!(inner %in% c("YYYY", "YY") | grepl("^#{1,12}$", inner))]
  if (length(bad)) return(no(paste0("Unknown token(s) of the number format: ", paste0("{", bad, "}", collapse = ", "), ".")))
  cnt <- inner[grepl("^#+$", inner)]
  if (length(cnt) != 1L) return(no("A number format needs exactly one counter such as {#####}."))
  list(ok = TRUE, width = nchar(cnt), yearly = any(inner %in% c("YYYY", "YY")), message = NA_character_)
}

# The number of counter value n under a format, at time 'date' in time zone 'tz': list(number, period) (period: the
# year when the format restarts yearly, else "").
.lcqc_cert_number_format <- function(format, n, date = Sys.time(), tz = "UTC") {
  p <- .lcqc_cert_format_parse(format, error = TRUE)
  yr <- format(as.POSIXct(date), "%Y", tz = tz)
  num <- gsub("{YYYY}", yr, format, fixed = TRUE)
  num <- gsub("{YY}", substr(yr, 3, 4), num, fixed = TRUE)
  num <- sub("\\{#+\\}", formatC(as.integer(n), width = p$width, flag = "0", format = "d"), num)
  list(number = num, period = if (isTRUE(p$yearly)) yr else "")
}

# Reserve the next number of a kind inside the caller's write transaction (BEGIN IMMEDIATE: no other writer runs, so
# MAX(seq) + 1 is free). Returns list(number, period, seq). The 'reserve' event is logged by the caller once the
# request exists (it names it).
.lcqc_cert_reserve <- function(con, ctx, kind, at = .lcqc_cert_now()) {
  m <- .lcqc_cert_meta(con)
  fmt <- if (kind == "lot_certificate") m$format_lot else m$format_column
  p <- .lcqc_cert_number_format(fmt, 1L, at, m$company_tz)
  n <- .lcqc_q(con, "SELECT COALESCE(MAX(seq), 0) + 1 AS n FROM cert_number WHERE kind = ? AND period = ?", kind, p$period)$n
  num <- .lcqc_cert_number_format(fmt, n, at, m$company_tz)
  # (a number of either kind: column and lot certificates never share a number; review 1 of WP4, doubt 6)
  if (nrow(.lcqc_q(con, "SELECT 1 FROM cert_number WHERE number = ? COLLATE NOCASE", num$number))) {
    .lcqc_abort(c("lcqc_cert_number", "lcqc_cert_error"),
                paste0("The number format gives a number already used (", num$number, "): change the format."),
                code = "number_used", number = num$number)
  }
  .lcqc_x(con, "INSERT INTO cert_number (kind, period, seq, number, reserved_at, reserved_by, computer)
                VALUES (?, ?, ?, ?, ?, ?, ?)", kind, num$period, as.integer(n), num$number, ctx$at, ctx$login,
          .lcqc_chr(ctx$computer))
  list(number = num$number, period = num$period, seq = as.integer(n))
}

# Lapse a reserved number inside a write: lapsed_at and the reason, with a 'lapse' event on the request (or the
# database when there is none).
.lcqc_cert_lapse_con <- function(con, ctx, kind, number, reason, request_id = NULL) {
  n <- .lcqc_x(con, "UPDATE cert_number SET lapsed_at = ?, lapsed_reason = ? WHERE kind = ? AND number = ?
                       AND document_id IS NULL AND lapsed_at IS NULL", ctx$at, reason, kind, number)
  if (n != 1L) {
    .lcqc_abort(c("lcqc_cert_number", "lcqc_cert_error"), paste0("The number ", number, " is not reserved and open."),
                code = "number_closed", number = number)
  }
  .lcqc_db_log(con, ctx, if (is.null(request_id)) "database" else "cert_request", request_id, "lapse", reason = reason,
               detail = list(kind = kind, number = number))
  invisible(TRUE)
}

#' @title Lapse a reserved certificate number
#'
#' @description Marks a reserved certificate number that was never issued as lapsed, with the reason. Numbers are
#' lapsed automatically when their request is rejected or withdrawn; this function is for a number left reserved
#' without a pending request.
#'
#' @param db An open, writable database.
#' @param kind \code{"column_certificate"} or \code{"lot_certificate"}.
#' @param number The number.
#' @param reason Why (required).
#'
#' @return \code{TRUE}, invisibly.
#'
#' @details A number on a pending request is refused (\code{lcqc_cert_number}, code \code{"number_lapse"}): withdraw
#' the request instead. A number already used or lapsed is refused (code \code{"number_closed"}). Numbers are never
#' reused: every number is on a certificate, on a pending request, or lapsed with a reason.
#' @export
lcqc_db_cert_lapse <- function(db, kind, number, reason) {
  .lcqc_need_db()
  kind <- match.arg(kind, c("column_certificate", "lot_certificate"))
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "lapsing a certificate number")
  reason <- .lcqc_db_reason(reason)
  lcqc_db_write(db, function(con, ctx) {
    p <- .lcqc_q(con, "SELECT request_id FROM cert_request WHERE kind = ? AND number = ? AND status = 'pending'", kind, number)
    if (nrow(p)) {
      .lcqc_abort(c("lcqc_cert_number", "lcqc_cert_error"),
                  paste0("The number ", number, " is on a pending request: withdraw the request instead."),
                  code = "number_lapse", number = number, request_id = p$request_id[1])
    }
    .lcqc_cert_lapse_con(con, ctx, kind, number, reason)
  }, reason = reason)
  invisible(TRUE)
}

#' @title The next certificate number and the numbers handed out
#'
#' @description \code{lcqc_db_cert_next_number()} gives the number the next request would reserve under the current
#' (or a proposed) number format, at a given time, as the Settings card shows it beside the format; nothing is
#' reserved. \code{lcqc_db_cert_numbers()} lists the numbers handed out with their state: used (on a certificate),
#' reserved (on a pending request, or left open) or lapsed (with the reason).
#'
#' @param db An open database.
#' @param kind \code{"column_certificate"} (default) or \code{"lot_certificate"}; for \code{lcqc_db_cert_numbers()}
#' \code{NULL} lists both.
#' @param format A number format to try (as \code{format_column} of \code{\link{lcqc_db_cert_settings}}), or
#' \code{NULL} for the database's.
#' @param at The time of the request (the year of a yearly format is that of the company time zone).
#' @param status \code{NULL} (all) or one or more of \code{"used"}, \code{"reserved"} and \code{"lapsed"}.
#'
#' @return \code{lcqc_db_cert_next_number()}: a \code{list} with \code{number}, \code{period} (the year when the
#' format restarts yearly, else \code{""}), \code{seq} (the counter value), \code{format}, \code{tz} and \code{used}
#' (\code{TRUE} when that number is already handed out, so that a request under this format would be refused with
#' code \code{"number_used"}: change the format). An invalid format is refused (\code{lcqc_cert_number}, code
#' \code{"number_format"}). \code{lcqc_db_cert_numbers()}: a \code{data.frame} with \code{kind}, \code{number},
#' \code{period}, \code{seq}, \code{status}, \code{reserved_at}, \code{reserved_by}, \code{lapsed_at},
#' \code{lapsed_reason}, \code{request_id}, \code{request_status}, \code{document_id} and \code{document_status},
#' newest first.
#'
#' @seealso \code{\link{lcqc_db_cert_settings}}, \code{\link{lcqc_db_cert_lapse}}
#' @export
lcqc_db_cert_next_number <- function(db, kind = c("column_certificate", "lot_certificate"), format = NULL, at = Sys.time()) {
  .lcqc_need_db()
  kind <- match.arg(kind)
  if (!is.null(format)) .lcqc_cert_format_parse(format, error = TRUE)
  lcqc_db_read(db, function(con) {
    m <- .lcqc_cert_meta(con)
    fmt <- .lcqc_txt1(format %||% (if (kind == "lot_certificate") m$format_lot else m$format_column))
    p <- .lcqc_cert_number_format(fmt, 1L, at, m$company_tz)
    n <- .lcqc_q(con, "SELECT COALESCE(MAX(seq), 0) + 1 AS n FROM cert_number WHERE kind = ? AND period = ?", kind, p$period)$n
    num <- .lcqc_cert_number_format(fmt, n, at, m$company_tz)
    used <- nrow(.lcqc_q(con, "SELECT 1 FROM cert_number WHERE number = ? COLLATE NOCASE", num$number)) > 0
    list(number = num$number, period = num$period, seq = as.integer(n), format = fmt, tz = m$company_tz, used = used)
  })
}

#' @rdname lcqc_db_cert_next_number
#' @export
lcqc_db_cert_numbers <- function(db, kind = NULL, status = NULL) {
  .lcqc_need_db()
  if (!is.null(status)) {
    bad <- setdiff(status, c("used", "reserved", "lapsed"))
    if (length(bad)) stop("Unknown number status: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  lcqc_db_read(db, function(con) {
    w <- character()
    p <- list()
    if (!is.null(kind)) { w <- c(w, paste("n.kind IN", .lcqc_in(length(kind)))); p <- c(p, as.list(kind)) }
    d <- DBI::dbGetQuery(con, paste("SELECT n.kind, n.number, n.period, n.seq,
                                            CASE WHEN n.document_id IS NOT NULL THEN 'used'
                                                 WHEN n.lapsed_at IS NOT NULL THEN 'lapsed' ELSE 'reserved' END AS status,
                                            n.reserved_at, n.reserved_by, n.lapsed_at, n.lapsed_reason,
                                            (SELECT r.request_id FROM cert_request r WHERE r.kind = n.kind AND r.number = n.number
                                              ORDER BY r.request_id DESC LIMIT 1) AS request_id,
                                            (SELECT r.status FROM cert_request r WHERE r.kind = n.kind AND r.number = n.number
                                              ORDER BY r.request_id DESC LIMIT 1) AS request_status,
                                            n.document_id, d.status AS document_status
                                       FROM cert_number n LEFT JOIN document d ON d.document_id = n.document_id",
                                    if (length(w)) paste("WHERE", paste(w, collapse = " AND ")),
                                    "ORDER BY n.reserved_at DESC, n.number DESC"), params = if (length(p)) p)
    if (!is.null(status)) d <- d[d$status %in% status, , drop = FALSE]
    rownames(d) <- NULL
    d
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Signatories
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Signatories: the logins that approve certificates
#'
#' @description \code{lcqc_db_signatory_save()} adds a signatory (a Windows login that may approve certificates) or
#' changes one; \code{lcqc_db_signatories()} lists them.
#'
#' @param db An open database (writable to save).
#' @param login The Windows login (\code{DOMAIN\\user}, as \code{\link{lcqc_db_actor}} gives it), compared ignoring
#' letter case. A login cannot be changed: retire it and add the new one.
#' @param display_name The name printed as the approver (never typed at approval).
#' @param title The title printed under the name: one text, or a list by language (\code{en}, \code{ru}, \code{tr}).
#' @param status \code{"active"} or \code{"retired"}.
#' @param reason Why (required: the register is editable by anyone before Phase 4, so every change is logged with its
#' reason).
#'
#' @return \code{lcqc_db_signatory_save()}: the login, invisibly. \code{lcqc_db_signatories()}: a \code{data.frame}
#' (\code{status = NULL}: every signatory).
#'
#' @details The printed name and title are copied into each certificate at approval, so a later change of the register
#' does not change an issued certificate. Each change is a \code{signatory} event with the old and new values.
#' @export
lcqc_db_signatory_save <- function(db, login, display_name, title = list(), status = "active", reason) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "a change of the signatory register")
  reason <- .lcqc_db_reason(reason)
  login <- .lcqc_clean_text(login)[1]
  if (is.na(login)) stop("A signatory needs a login.", call. = FALSE)
  status <- match.arg(status, c("active", "retired"))
  tt <- .lcqc_tpl_langtext(title)
  if (identical(tt, NA)) stop("'title' must be one text or a list by language (en, ru, tr).", call. = FALSE)
  tt <- tt %||% list()
  dn <- if (missing(display_name) || is.null(display_name)) NULL else .lcqc_clean_text(display_name)[1]
  out <- lcqc_db_write(db, function(con, ctx) {
    old <- .lcqc_q(con, "SELECT * FROM signatory WHERE login = ?", login)
    row <- list(display_name = dn %||% (if (nrow(old)) old$display_name else NA_character_),
                title = .lcqc_chr(tt$en[1] %||% if (nrow(old)) old$title),
                title_ru = .lcqc_chr(tt$ru[1] %||% if (nrow(old)) old$title_ru),
                title_tr = .lcqc_chr(tt$tr[1] %||% if (nrow(old)) old$title_tr))
    if (is.na(row$display_name)) stop("A signatory needs a display name.", call. = FALSE)
    if (!nrow(old)) {
      if (status != "active") stop("A new signatory is active.", call. = FALSE)
      .lcqc_x(con, "INSERT INTO signatory (login, display_name, title, title_ru, title_tr, status, created_at, created_by)
                    VALUES (?, ?, ?, ?, ?, 'active', ?, ?)", login, row$display_name, row$title, row$title_ru,
              row$title_tr, ctx$at, ctx$login)
      .lcqc_db_log(con, ctx, "signatory", NULL, "create", reason = reason, to_status = "active",
                   detail = c(list(login = login), row))
      return(login)
    }
    login <- old$login
    changes <- list()
    for (f in names(row)) if (!.lcqc_same(old[[f]], row[[f]])) changes[[f]] <- list(old[[f]], row[[f]])
    if (length(changes)) {
      .lcqc_x(con, "UPDATE signatory SET display_name = ?, title = ?, title_ru = ?, title_tr = ?, updated_at = ?,
                    updated_by = ?, row_version = row_version + 1 WHERE login = ?", row$display_name, row$title,
              row$title_ru, row$title_tr, ctx$at, ctx$login, login)
      .lcqc_db_log(con, ctx, "signatory", NULL, "update", reason = reason, detail = c(list(login = login), changes))
    }
    if (!identical(old$status, status)) {
      .lcqc_db_transition_row(con, "record", old$status, status)
      .lcqc_x(con, "UPDATE signatory SET status = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                    WHERE login = ?", status, ctx$at, ctx$login, login)
      .lcqc_db_log(con, ctx, "signatory", NULL, "status", from_status = old$status, to_status = status, reason = reason,
                   detail = list(login = login))
    }
    login
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_signatory_save
#' @export
lcqc_db_signatories <- function(db, status = "active") {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    if (is.null(status)) return(.lcqc_q(con, "SELECT * FROM signatory ORDER BY login"))
    DBI::dbGetQuery(con, paste("SELECT * FROM signatory WHERE status IN", .lcqc_in(length(status)), "ORDER BY login"),
                    params = as.list(as.character(status)))
  })
}

# The active signatory row of a login (inside a transaction), or NULL.
.lcqc_cert_signatory <- function(con, login) {
  s <- .lcqc_q(con, "SELECT * FROM signatory WHERE login = ? AND status = 'active'", .lcqc_chr(login))
  if (nrow(s)) s else NULL
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Templates and their versions (5.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A template given by id, uid or name (inside a transaction).
.lcqc_cert_template_ref <- function(con, x) .lcqc_ref_id(con, x, "cert_template", "template_id", namecol = "name",
                                                       entity = "certificate template")
# A template version given by id or uid (inside a transaction).
.lcqc_cert_tversion_ref <- function(con, x) .lcqc_ref_id(con, x, "cert_template_version", "tversion_id",
                                                       entity = "certificate template version")

# A logo or image file archived as an asset (outside any transaction): the archive result (with kind) or NULL.
.lcqc_cert_asset_put <- function(db, file, what = "logo") {
  if (is.null(file)) return(NULL)
  prep <- .lcqc_cert_image_prepare(file, what)
  if (isTRUE(prep$scaled)) on.exit(unlink(prep$path), add = TRUE)
  put <- lcqc_archive_put(db, prep$path, "asset", original_name = paste0(what, ".", prep$ext))
  put$kind <- "asset"
  put
}

#' @title Certificate templates and their versions
#'
#' @description \code{lcqc_db_template_save()} creates a certificate template (with a draft version 1) or saves its
#' draft version; saving on an approved or retired version makes a new draft copy. \code{lcqc_db_template_status()}
#' approves or retires a version. \code{lcqc_db_template_for()} finds the approved template version a certificate
#' uses. \code{lcqc_db_templates()} lists templates and versions; \code{lcqc_db_template_assign()} sets the template
#' of a product line.
#'
#' @param db An open database (writable for the changes).
#' @param values A named \code{list}: \code{name} (required for a new template; renames the template otherwise),
#' \code{kind} (\code{"column"}, the default, or \code{"lot"}; a new template only), \code{layout} (the layout, a list or
#' JSON, see \code{\link{lcqc_template_validate}}; a new template without one gets the compact starting layout of
#' \code{\link{lcqc_template_layout}}), \code{change_note} and \code{notes}.
#' @param id \code{NULL} for a new template, else a template version (id or uid): a draft is saved in place; an
#' approved or retired one is copied into a new draft (refused when the template has a draft already: code
#' \code{"draft_exists"}).
#' @param row_version The draft's \code{row_version} from the editor (\code{lcqc_db_conflict} when it changed);
#' \code{NULL} skips the check.
#' @param logo A PNG or JPEG file of the logo (scaled to at most 800 pixels and archived), \code{FALSE} to remove the
#' logo, or \code{NULL} to keep it. SVG and PDF are refused with the reason (code \code{"image_format"}).
#' @param reason Why (optional; logged).
#' @param version_id A template version (id or uid).
#' @param status \code{"approved"} or \code{"retired"}.
#' @param confirm For approval: \code{"placeholder"} approves a layout that still has the placeholder company data.
#' @param column,version For \code{lcqc_db_template_for()}: the column (id or serial) and optionally the method version
#' whose template is wanted (default: the method version of the column's deciding analysis).
#' @param lot A lot (lot certificates, LCQC 1.4.1).
#' @param kind,template,line For \code{lcqc_db_templates()} and \code{lcqc_db_template_assign()}: the kind, a
#' template (id, uid or name; \code{NULL} in \code{lcqc_db_template_assign()} clears the line's template) and a product
#' line.
#'
#' @return \code{lcqc_db_template_save()}: \code{list(template_id, tversion_id, version_no, row_version, created,
#' problems)}. \code{lcqc_db_template_status()}: the version id, invisibly. \code{lcqc_db_template_for()}: a one-row
#' \code{data.frame} of the approved version (with \code{template_name}, \code{template_uid}, \code{kind} and
#' \code{source}: \code{"method_version"}, \code{"line"} or \code{"default"}), or \code{NULL} when none resolves.
#' \code{lcqc_db_templates()}: a \code{data.frame} of versions.
#'
#' @details Image blocks of the layout may give \code{file} (a PNG or JPEG file): it is archived and replaced by its
#' \code{sha256}. Approval validates the layout (errors refuse it, class \code{lcqc_template_invalid}) and retires the
#' version approved before in the same transaction; only approved versions are used for certificates. An approved
#' version is frozen by the database. Every change is a \code{cert_template} event (the old and the new layout of a
#' draft edit).
#'
#' Which template a column certificate uses: the method version's (\code{cert_template_id}), else the product
#' line's, else the default (\code{\link{lcqc_db_cert_settings}}).
#'
#' @seealso \code{\link{lcqc_template_validate}}, \code{\link{lcqc_db_template_export}}
#' @export
lcqc_db_template_save <- function(db, values, id = NULL, row_version = NULL, logo = NULL, reason = NULL) {
  .lcqc_need_db()
  values <- .lcqc_db_values(values, c("name", "kind", "layout", "change_note", "notes"))
  reason <- .lcqc_db_reason(reason)
  layout <- values$layout
  if (is.character(layout) && length(layout) == 1L) layout <- jsonlite::fromJSON(layout, simplifyVector = FALSE)
  # images of image blocks given as files: archived first (outside the transaction)
  if (is.list(layout) && is.list(layout$blocks)) {
    for (i in seq_along(layout$blocks)) {
      b <- layout$blocks[[i]]
      if (is.list(b) && identical(b$type, "image") && !is.null(b$file)) {
        put <- .lcqc_cert_asset_put(db, as.character(unlist(b$file))[1], "image")
        layout$blocks[[i]]$sha256 <- put$sha256
        layout$blocks[[i]]$file <- NULL
        attr(layout, "puts") <- c(attr(layout, "puts"), list(put))
      }
    }
  }
  puts <- attr(layout, "puts")
  lput <- if (is.character(logo) || inherits(logo, "character")) .lcqc_cert_asset_put(db, logo, "logo") else NULL
  out <- lcqc_db_write(db, function(con, ctx) {
    for (p in c(puts, if (!is.null(lput)) list(lput))) .lcqc_archive_row(con, ctx, p)
    note <- .lcqc_db_note(values$change_note)
    if (is.null(id)) {
      name <- .lcqc_clean_text(values$name)[1]
      if (is.na(name)) stop("A new template needs a name.", call. = FALSE)
      kind <- .lcqc_db_code(values$kind %||% "column", c("column", "lot"), "kind")
      if (nrow(.lcqc_q(con, "SELECT 1 FROM cert_template WHERE name = ? COLLATE NOCASE", name))) {
        .lcqc_abort("lcqc_db_duplicate", paste0("A certificate template named ", name, " exists already."),
                    table = "cert_template", columns = "name", existing = NULL, entity = "cert_template")
      }
      v <- lcqc_template_validate(layout %||% lcqc_template_layout("compact", kind), kind = kind)
      tid <- .lcqc_db_insert(con, "cert_template", list(name = name, kind = kind, notes = .lcqc_db_note(values$notes),
                                                         created_at = ctx$at, created_by = ctx$login))
      tvid <- .lcqc_db_insert(con, "cert_template_version", list(
        template_id = tid, version_no = 1L, status = "draft", layout_json = .lcqc_canonical_json(v$layout),
        logo_sha256 = if (!is.null(lput)) lput$sha256 else NA_character_, change_note = note,
        created_at = ctx$at, created_by = ctx$login))
      .lcqc_db_log(con, ctx, "cert_template", tid, "create", reason = reason, to_status = "draft",
                   detail = list(name = name, kind = kind, tversion_id = tvid, version_no = 1L,
                                 logo_sha256 = if (!is.null(lput)) lput$sha256))
      return(list(template_id = tid, tversion_id = tvid, version_no = 1L, row_version = 1L, created = TRUE,
                  problems = v$problems))
    }
    vid <- .lcqc_cert_tversion_ref(con, id)
    cur <- .lcqc_q(con, "SELECT v.*, t.kind, t.name FROM cert_template_version v JOIN cert_template t
                         ON t.template_id = v.template_id WHERE v.tversion_id = ?", vid)
    tid <- cur$template_id
    if (!is.null(values$name)) {
      nn <- .lcqc_clean_text(values$name)[1]
      if (!is.na(nn) && !identical(nn, cur$name)) {
        if (nrow(.lcqc_q(con, "SELECT 1 FROM cert_template WHERE name = ? COLLATE NOCASE AND template_id <> ?", nn, tid))) {
          .lcqc_abort("lcqc_db_duplicate", paste0("A certificate template named ", nn, " exists already."),
                      table = "cert_template", columns = "name", existing = NULL, entity = "cert_template")
        }
        .lcqc_x(con, "UPDATE cert_template SET name = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                      WHERE template_id = ?", nn, ctx$at, ctx$login, tid)
        .lcqc_db_log(con, ctx, "cert_template", tid, "update", reason = reason, detail = list(name = list(cur$name, nn)))
      }
    }
    if (!is.null(values$notes)) {
      .lcqc_x(con, "UPDATE cert_template SET notes = ?, updated_at = ?, updated_by = ? WHERE template_id = ?",
              .lcqc_db_note(values$notes), ctx$at, ctx$login, tid)
    }
    logo_sha <- if (!is.null(lput)) lput$sha256 else if (isFALSE(logo)) NA_character_ else cur$logo_sha256
    new_layout <- if (!is.null(layout)) .lcqc_canonical_json(lcqc_template_validate(layout, kind = cur$kind)$layout)
                  else cur$layout_json
    if (cur$status == "draft") {
      .lcqc_check_row_version(con, "cert_template_version", "tversion_id", vid, row_version)
      ch <- list()
      if (!identical(new_layout, cur$layout_json)) ch$layout_json <- list(cur$layout_json, new_layout)
      if (!.lcqc_same(logo_sha, cur$logo_sha256)) ch$logo_sha256 <- list(cur$logo_sha256, logo_sha)
      if (!is.null(note) && !.lcqc_same(note, cur$change_note)) ch$change_note <- list(cur$change_note, note)
      if (length(ch)) {
        .lcqc_x(con, "UPDATE cert_template_version SET layout_json = ?, logo_sha256 = ?, change_note = ?, updated_at = ?,
                      updated_by = ?, row_version = row_version + 1 WHERE tversion_id = ?", new_layout,
                .lcqc_chr(logo_sha), .lcqc_chr(note %||% cur$change_note), ctx$at, ctx$login, vid)
        .lcqc_db_log(con, ctx, "cert_template", tid, "update", reason = reason,
                     detail = c(list(tversion_id = vid, version_no = cur$version_no), ch))
      }
      rv <- .lcqc_q(con, "SELECT row_version FROM cert_template_version WHERE tversion_id = ?", vid)$row_version
      return(list(template_id = tid, tversion_id = vid, version_no = cur$version_no, row_version = rv, created = FALSE,
                  problems = lcqc_template_validate(new_layout, kind = cur$kind)$problems))
    }
    # an approved or retired version: a new draft copy (one draft per template)
    d <- .lcqc_q(con, "SELECT tversion_id, version_no FROM cert_template_version WHERE template_id = ? AND status = 'draft'", tid)
    if (nrow(d)) {
      .lcqc_abort("lcqc_db_rule", paste0("The template has a draft already (version ", d$version_no, "): edit it."),
                  code = "draft_exists", tversion_id = d$tversion_id)
    }
    no <- .lcqc_q(con, "SELECT MAX(version_no) + 1 AS n FROM cert_template_version WHERE template_id = ?", tid)$n
    nv <- .lcqc_db_insert(con, "cert_template_version", list(
      template_id = tid, version_no = as.integer(no), status = "draft", layout_json = new_layout,
      logo_sha256 = .lcqc_chr(logo_sha), change_note = note, created_at = ctx$at, created_by = ctx$login))
    .lcqc_db_log(con, ctx, "cert_template", tid, "create", reason = reason, to_status = "draft",
                 detail = list(tversion_id = nv, version_no = as.integer(no), copy_of = vid,
                               layout_json = if (!identical(new_layout, cur$layout_json)) list(cur$layout_json, new_layout)))
    list(template_id = tid, tversion_id = nv, version_no = as.integer(no), row_version = 1L, created = TRUE,
         problems = lcqc_template_validate(new_layout, kind = cur$kind)$problems)
  }, reason = reason)
  out
}

#' @rdname lcqc_db_template_save
#' @export
lcqc_db_template_status <- function(db, version_id, status, reason = NULL, confirm = NULL) {
  .lcqc_need_db()
  status <- match.arg(status, c("approved", "retired"))
  rs <- .lcqc_db_reason(reason)
  out <- lcqc_db_write(db, function(con, ctx) {
    vid <- .lcqc_cert_tversion_ref(con, version_id)
    v <- .lcqc_q(con, "SELECT v.*, t.kind FROM cert_template_version v JOIN cert_template t ON t.template_id = v.template_id
                       WHERE v.tversion_id = ?", vid)
    if (identical(v$status, status)) return(vid)
    tr <- .lcqc_db_transition_row(con, "template_version", v$status, status)
    if (isTRUE(tr$needs_reason == 1)) .lcqc_db_need_reason(reason, paste0("template version ", v$status, " -> ", status))
    if (status == "approved") {
      val <- .lcqc_cert_layout(v$layout_json, kind = v$kind)
      ph <- val$problems$code == "placeholder"
      if (any(ph) && !("placeholder" %in% as.character(unlist(confirm)))) {
        .lcqc_abort("lcqc_db_rule", paste0("The template still has the placeholder company data LCQC ships: replace it ",
                                           "or confirm (placeholder) to approve it anyway."),
                    code = "placeholder", confirm = "placeholder")
      }
      prev <- .lcqc_q(con, "SELECT tversion_id, version_no FROM cert_template_version WHERE template_id = ?
                            AND status = 'approved'", v$template_id)
      for (i in seq_len(nrow(prev))) {
        .lcqc_x(con, "UPDATE cert_template_version SET status = 'retired', retired_at = ?, retired_by = ?, updated_at = ?,
                      updated_by = ?, row_version = row_version + 1 WHERE tversion_id = ?",
                ctx$at, ctx$login, ctx$at, ctx$login, prev$tversion_id[i])
        .lcqc_db_log(con, ctx, "cert_template", v$template_id, "status", from_status = "approved", to_status = "retired",
                     reason = paste0("superseded by version ", v$version_no),
                     detail = list(tversion_id = prev$tversion_id[i], version_no = prev$version_no[i], superseded_by = vid))
      }
      # (the layout is stored as validated: the drawing code reads every default)
      .lcqc_x(con, "UPDATE cert_template_version SET layout_json = ?, status = 'approved', approved_at = ?, approved_by = ?,
                    updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE tversion_id = ?",
              .lcqc_canonical_json(val$layout), ctx$at, ctx$login, ctx$at, ctx$login, vid)
    } else {
      .lcqc_x(con, "UPDATE cert_template_version SET status = 'retired', retired_at = ?, retired_by = ?, updated_at = ?,
                    updated_by = ?, row_version = row_version + 1 WHERE tversion_id = ?",
              ctx$at, ctx$login, ctx$at, ctx$login, vid)
    }
    .lcqc_db_log(con, ctx, "cert_template", v$template_id, "status", from_status = v$status, to_status = status,
                 reason = rs, detail = list(tversion_id = vid, version_no = v$version_no,
                                            confirmed = if (!is.null(confirm)) as.list(as.character(unlist(confirm)))))
    vid
  }, reason = rs)
  invisible(out)
}

# The approved template version for a column certificate (inside a transaction): the method version's template,
# else the product line's, else the default (meta.default_cert_template_uid). Returns the version row (with
# template_name, template_uid, kind, source) or NULL (rule code no_template).
.lcqc_cert_template_for_con <- function(con, column_id = NULL, version_id = NULL, kind = "column", lot_id = NULL) {
  cand <- list()
  if (kind == "lot") {
    t <- .lcqc_q(con, "SELECT pl.lot_template_id AS t FROM lot l JOIN product_line pl ON pl.line_id = l.line_id
                       WHERE l.lot_id = ?", .lcqc_int(lot_id))$t
    if (length(t) && !is.na(t)) cand$line <- t
  } else {
    if (!is.null(version_id) && !is.na(version_id)) {
      t <- .lcqc_q(con, "SELECT cert_template_id AS t FROM method_version WHERE version_id = ?", .lcqc_id(version_id))$t
      if (length(t) && !is.na(t)) cand$method_version <- t
    }
    if (!is.null(column_id) && !is.na(column_id)) {
      t <- .lcqc_q(con, "SELECT pl.cert_template_id AS t FROM lc_column c JOIN product p ON p.product_id = c.product_id
                         JOIN product_line pl ON pl.line_id = p.line_id WHERE c.column_id = ?", .lcqc_id(column_id))$t
      if (length(t) && !is.na(t)) cand$line <- t
    }
    du <- .lcqc_cert_meta(con)$default_template_uid
    if (!is.na(du)) {
      t <- .lcqc_q(con, "SELECT template_id AS t FROM cert_template WHERE uid = ?", du)$t
      if (length(t)) cand$default <- t
    }
  }
  for (src in names(cand)) {
    v <- .lcqc_q(con, "SELECT v.*, t.name AS template_name, t.uid AS template_uid, t.kind, t.status AS template_status
                       FROM cert_template_version v JOIN cert_template t ON t.template_id = v.template_id
                       WHERE v.template_id = ? AND v.status = 'approved'", cand[[src]])
    if (nrow(v) && identical(v$kind, kind) && identical(v$template_status, "active")) {
      v$source <- src
      return(v)
    }
  }
  NULL
}

#' @rdname lcqc_db_template_save
#' @export
lcqc_db_template_for <- function(db, column = NULL, lot = NULL, version = NULL) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    if (!is.null(lot)) {
      lid <- .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot")
      return(.lcqc_cert_template_for_con(con, kind = "lot", lot_id = lid))
    }
    cid <- if (is.null(column)) NA else .lcqc_column_id(con, column)
    vid <- if (!is.null(version)) .lcqc_version_ref(con, version) else if (!is.na(cid)) {
      a <- .lcqc_db_deciding(con, cid)$analysis_id
      if (is.na(a)) NA else .lcqc_q(con, "SELECT method_version_id AS v FROM analysis WHERE analysis_id = ?", a)$v
    } else NA
    .lcqc_cert_template_for_con(con, cid, vid)
  })
}

#' @rdname lcqc_db_template_save
#' @export
lcqc_db_templates <- function(db, kind = NULL, status = NULL) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    d <- .lcqc_q(con, "SELECT v.tversion_id, v.uid, v.template_id, t.uid AS template_uid, t.name, t.kind,
                              t.status AS template_status, v.version_no, v.status, v.logo_sha256, v.change_note,
                              v.approved_at, v.approved_by, v.retired_at, v.created_at, v.created_by, v.updated_at,
                              v.row_version
                         FROM cert_template_version v JOIN cert_template t ON t.template_id = v.template_id
                        ORDER BY t.name COLLATE NOCASE, v.version_no")
    if (!is.null(kind)) d <- d[d$kind %in% kind, , drop = FALSE]
    if (!is.null(status)) d <- d[d$status %in% status, , drop = FALSE]
    rownames(d) <- NULL
    d
  })
}

#' @rdname lcqc_db_template_save
#' @export
lcqc_db_template_assign <- function(db, line, template = NULL, kind = c("column", "lot"), reason = NULL) {
  .lcqc_need_db()
  kind <- match.arg(kind)
  col <- if (kind == "lot") "lot_template_id" else "cert_template_id"
  rs <- .lcqc_db_reason(reason)
  lcqc_db_write(db, function(con, ctx) {
    lid <- .lcqc_db_find_id(con, "product_line", line)
    tid <- if (is.null(template) || .lcqc_blank(template)) NA_integer_ else .lcqc_cert_template_ref(con, template)
    if (!is.na(tid) && !identical(.lcqc_q(con, "SELECT kind FROM cert_template WHERE template_id = ?", tid)$kind, kind)) {
      .lcqc_abort("lcqc_db_rule", paste0("The template is not a ", kind, " certificate template."), code = "template_kind")
    }
    old <- .lcqc_q(con, sprintf("SELECT %s AS t, row_version FROM product_line WHERE line_id = ?", col), lid)
    if (.lcqc_same(old$t, tid)) return(invisible(lid))
    .lcqc_x(con, sprintf("UPDATE product_line SET %s = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                          WHERE line_id = ?", col), tid, ctx$at, ctx$login, lid)
    ch <- list()
    ch[[col]] <- list(old$t, tid)
    .lcqc_db_log(con, ctx, "product_line", lid, "update", reason = rs, detail = ch)
    invisible(lid)
  }, reason = rs)
}

#' @title Export and import certificate templates
#'
#' @description \code{lcqc_db_template_export()} writes a template version as a \code{.lcqctemplate} file (with its
#' logo and images); \code{lcqc_db_template_import()} creates a new template (a draft version 1) from one.
#'
#' @param db An open database (writable to import).
#' @param version_id The template version (id or uid).
#' @param file The \code{.lcqctemplate} file.
#' @param name For the import: the new template's name (default: the name in the file; a name in use is refused,
#' \code{lcqc_db_duplicate}).
#' @param reason Why (optional; logged).
#'
#' @return \code{lcqc_db_template_export()}: \code{file}, invisibly. \code{lcqc_db_template_import()}: as
#' \code{\link{lcqc_db_template_save}}.
#'
#' @seealso \code{\link{lcqc_template_write}}, \code{\link{lcqc_template_read}}
#' @export
lcqc_db_template_export <- function(db, version_id, file) {
  .lcqc_need_db()
  v <- lcqc_db_read(db, function(con) {
    vid <- .lcqc_cert_tversion_ref(con, version_id)
    .lcqc_q(con, "SELECT v.*, t.name, t.kind, t.notes FROM cert_template_version v JOIN cert_template t
                  ON t.template_id = v.template_id WHERE v.tversion_id = ?", vid)
  })
  layout <- jsonlite::fromJSON(v$layout_json, simplifyVector = FALSE)
  shas <- unique(unlist(lapply(layout$blocks, function(b) if (identical(b$type, "image")) b$sha256)))
  images <- stats::setNames(lapply(shas, function(s) lcqc_archive_get(db, s)), shas)
  logo <- if (!is.na(v$logo_sha256)) lcqc_archive_get(db, v$logo_sha256) else NULL
  on.exit(unlink(c(unlist(images), logo)), add = TRUE)
  lcqc_template_write(layout, file, name = v$name, kind = v$kind, logo = logo, images = images, notes = v$notes)
}

#' @rdname lcqc_db_template_export
#' @export
lcqc_db_template_import <- function(db, file, name = NULL, reason = NULL) {
  .lcqc_need_db()
  x <- lcqc_template_read(file)
  on.exit(unlink(c(x$logo$path, unlist(lapply(x$images, `[[`, "path")))), add = TRUE)
  layout <- x$layout
  for (i in seq_along(layout$blocks)) {
    b <- layout$blocks[[i]]
    if (identical(b$type, "image")) {
      k <- which(vapply(x$images, `[[`, "", "sha256") == b$sha256)[1]
      layout$blocks[[i]]$file <- x$images[[k]]$path
      layout$blocks[[i]]$sha256 <- NULL
    }
  }
  lcqc_db_template_save(db, list(name = name %||% x$name, kind = x$kind, layout = layout, notes = x$notes,
                                 change_note = paste0("imported from ", basename(file))),
                        logo = x$logo$path, reason = reason)
}
