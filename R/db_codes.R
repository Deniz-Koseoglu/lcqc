#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE CODES AND RULES: code lists, identifier keys, SHA-256, the record manifest of an analysis,
#and the status and attention rules of a column (section 1.3 of design/phase2_database_spec.md).
#The status/kind/purpose code lists are validated here in R (the schema has no CHECK on them, 1.1);
#statuses are also enforced by status_transition + triggers.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Code lists of the LCQC database
#'
#' @description Returns the code lists used by the LCQC database (statuses, kinds, purposes, verdicts and so on), for
#' building choices in the user interface and validating input.
#'
#' @return A named \code{list} of \code{character} vectors: \code{column_status}, \code{lot_status},
#' \code{method_version_status}, \code{record_status} (products, product lines, instruments, test mixes),
#' \code{lot_kind}, \code{pattern_policy}, \code{purpose}, \code{verdict}, \code{origin}, \code{results_status},
#' \code{instrument_source}, \code{raw_role}, \code{trace_kind}, \code{archive_kind}, \code{document_kind},
#' \code{document_status}, \code{link_entity}, \code{link_role}, \code{attention}, \code{event_entity},
#' \code{event_action} and \code{transition_mode}; from LCQC 1.4.0 (Phase 3: test methods, identification,
#' specifications, batches and certificates) also \code{peak_role}, \code{ident_by}, \code{ident_pick},
#' \code{ident_flag}, \code{spec_scope}, \code{limit_rule}, \code{spec_severity}, \code{spec_problem},
#' \code{auto_verdict}, \code{verdict_source}, \code{eval_cause}, \code{spec_source}, \code{retest_reason},
#' \code{plates_per}, \code{replicate_stat}, \code{asym_metric}, \code{plate_metric}, \code{res_metric},
#' \code{batch_status}, \code{batch_item_state}, \code{batch_item_role}, \code{batch_item_source},
#' \code{template_kind}, \code{template_version_status}, \code{request_status}, \code{lot_basis}, \code{cert_lang},
#' \code{cert_kind} and \code{flag} (the review flags of \code{\link{lcqc_flags}}).
#'
#' @details The database stores these codes as plain text without \code{CHECK} constraints, so that later versions can
#' add codes without rebuilding tables. Status changes are checked by the database itself (table
#' \code{status_transition} and triggers). A code that this version of LCQC does not know (for example a status added
#' by a newer LCQC) should be shown as it is, never hidden. Every code has a label in English, Russian and Turkish in
#' \code{\link{lcqc_labels}}.
#'
#' @seealso \code{\link{lcqc_labels}}, \code{\link{lcqc_flags}}
#' @export
#'
#' @examples
#' lcqc_db_codes()$column_status
lcqc_db_codes <- function() {
  list(
    column_status = c("packed", "in_test", "passed", "failed", "shipped", "returned", "scrapped", "void"),
    lot_status = c("open", "blocked", "closed"),
    method_version_status = c("draft", "approved", "retired"),
    record_status = c("active", "retired"),
    lot_kind = c("media", "packing"),
    pattern_policy = c("warn", "refuse"),
    purpose = c("column_test", "reference", "system_check", "other"),
    verdict = c("pass", "fail"),
    origin = c("app", "import", "outbox"),
    results_status = c("current", "outdated", "none"),
    instrument_source = c("metadata", "remembered", "chosen"),
    raw_role = c("chromatogram", "blank", "other"),
    trace_kind = c("corrected", "raw"),
    archive_kind = c("analysis", "document", "import", "trace", "asset", "batch"),
    document_kind = c("test_report", "lot_coa", "media_coa", "trace_report", "other", "column_certificate",
                      "lot_certificate", "batch_report"),
    document_status = c("issued", "superseded", "void"),
    link_entity = c("analysis", "column", "lot", "product"),
    link_role = c("subject", "replicate", "reference", "basis"),
    attention = c("release_basis_changed"),
    event_entity = c("product_line", "product", "method", "method_version", "lot", "column", "instrument",
                     "test_mix", "analysis", "document", "database", "cert_template", "lot_spec", "batch",
                     "replicate_group", "cert_request", "signatory"),
    event_action = c("create", "update", "status", "link", "relation", "verdict", "invalidate", "ship", "return",
                     "unship", "repack", "attention", "attention_resolved", "import", "migrate", "backup", "check",
                     "move", "restore", "recovered", "went_back", "archive_issue", "evaluate", "amend", "resolve",
                     "group", "batch_save", "reserve", "lapse", "request", "approve", "reject", "withdraw", "issue",
                     "render", "supersede", "void", "acknowledge", "one_off"),
    transition_mode = c("manual", "auto", "ship", "import", "repack", "certificate"),
    #Phase 3 (schema 2; design/phase3_certificates_spec.md, 1.4)
    peak_role = c("void", "reference", "analyte"),
    ident_by = c("rt", "rrt"),
    ident_pick = c("flag", "largest", "nearest"),
    ident_flag = c("missing", "optional_absent", "ambiguous", "contested", "anchor_missing", "resolved"),
    spec_scope = c("peak", "pair", "column", "replicate"),
    limit_rule = c("fixed", "rsdmax", "jp_reduced"),
    spec_severity = c("release", "info"),
    spec_problem = c("missing_peak", "optional_absent", "ambiguous", "no_value", "rsd_n", "no_reference"),
    auto_verdict = c("pass", "fail", "incomplete"),
    verdict_source = c("auto", "manual", "override", "group"),
    #acknowledge: flags acknowledged outside a batch or a request (lcqc_db_acknowledge(), a copy of the current
    #evaluation with the acknowledgements added; evaluations are never changed)
    #one_off: evaluated against a one-off specification (lcqc_db_spec_one_off(), Q11): the set applied is stored with
    #the evaluation (spec_json); the method version is unchanged
    eval_cause = c("record", "evaluate", "amend", "resolve", "group", "acknowledge", "one_off"),
    #where the specifications of an evaluation came from: the method version's own, or a one-off set (Q11)
    spec_source = c("version", "one_off"),
    retest_reason = c("instrument_fault", "equilibration", "injection_error", "oos_investigation", "other"),
    plates_per = c("column", "m", "both"),
    replicate_stat = c("mean", "each"),
    asym_metric = c("Tf", "As"),
    plate_metric = c("N_USP", "N_TAN", "N_EP", "N_AH", "N_S5", "N_EMG"),
    res_metric = c("Rs_USP", "Rs_TAN", "Rs_W50_2", "Rs_W0"),
    batch_status = c("saving", "saved", "abandoned"),
    batch_item_state = c("saved", "excluded", "error"),
    batch_item_role = c("test", "blank"),
    batch_item_source = c("engine", "app"),
    template_kind = c("column", "lot"),
    template_version_status = c("draft", "approved", "retired"),
    request_status = c("pending", "approved", "rejected", "withdrawn"),
    lot_basis = c("tested", "passed"),
    cert_lang = c("en", "ru", "tr", "en+ru", "en+tr", "ru+en", "tr+en"),
    cert_kind = c("column_certificate", "lot_certificate"),
    flag = .lcqc_flag_codes()
  )
}

#The status_transition entity of a table or entity name (product, product_line, instrument, test_mix, cert_template
#and signatory -> record; batch_run -> batch; cert_template_version -> template_version).
.lcqc_db_status_entity <- function(entity) {
  entity <- match.arg(entity, c("column", "lc_column", "lot", "method_version", "record", "product", "product_line",
                                "instrument", "test_mix", "document", "batch", "batch_run", "cert_request",
                                "template_version", "cert_template_version", "lot_spec_version", "cert_template",
                                "signatory"))
  switch(entity, lc_column = "column", product = , product_line = , instrument = , test_mix = , cert_template = ,
         signatory = "record", batch_run = "batch", cert_template_version = "template_version", entity)
}

#' @title Status changes a user can make
#'
#' @description Lists the status changes of a record that a user can make by hand (or through the Ship and Repack
#' actions), as stored in the database's table of allowed transitions.
#'
#' @param db An open database (\code{lcqc_db} object from \code{\link{lcqc_db_open}}).
#' @param entity One of \code{"column"}, \code{"lot"}, \code{"method_version"}, or \code{"record"}; \code{"product"},
#' \code{"product_line"}, \code{"instrument"} and \code{"test_mix"} are accepted for \code{"record"}.
#' @param from The current status (a \code{character} string).
#'
#' @return A \code{data.frame} with the columns \code{to_status}, \code{mode} (\code{"manual"}, \code{"ship"} or
#' \code{"repack"}) and \code{needs_reason} (\code{logical}). Automatic changes (from analyses) and import-only rows
#' are not listed.
#'
#' @seealso \code{\link{lcqc_db_codes}}
#' @export
lcqc_db_allowed_status <- function(db, entity, from) {
  ent <- .lcqc_db_status_entity(entity)
  out <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT to_status, mode, needs_reason FROM status_transition
                          WHERE entity = ? AND from_status = ? AND mode IN ('manual', 'ship', 'repack')
                          ORDER BY to_status", params = list(ent, as.character(from)))
  })
  out$needs_reason <- as.logical(out$needs_reason)
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Identifiers and hashes
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Clean a user-typed identifier or name for storage "as typed" (1.1): control and format characters removed, runs of
#white space inside kept as typed except tabs/new lines (-> one space), leading and trailing space trimmed.
#Empty results become NA. Vectorised.
.lcqc_clean_text <- function(x) {
  if (is.null(x)) return(NA_character_)
  x <- enc2utf8(as.character(x))
  #printable ASCII (the usual case) needs only the trim; anything else goes through ICU
  fast <- !is.na(x) & grepl("^[ -~]*$", x, useBytes = TRUE)
  if (any(fast)) x[fast] <- sub(" +$", "", sub("^ +", "", x[fast]))
  slow <- !is.na(x) & !fast
  if (any(slow)) {
    y <- stringi::stri_replace_all_regex(x[slow], "[\\t\\n\\r\\f\\v\\u0085\\u2028\\u2029]+", " ")
    y <- stringi::stri_replace_all_regex(y, "[\\p{Cc}\\p{Cf}]", "")
    x[slow] <- stringi::stri_trim_both(y)
  }
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

#' @title Normalised key of an identifier
#'
#' @description Builds the comparison key of a serial number, lot number, part number, order or return reference, under
#' which the LCQC database checks uniqueness and searches. Two identifiers that differ only in letter case (in any
#' alphabet), Unicode normalisation, the kind of dash or the white space have the same key.
#'
#' @param x A \code{character} vector (other types are converted with \code{as.character}).
#'
#' @return A \code{character} vector of the same length; \code{NA} (and text that is empty after cleaning) gives
#' \code{NA}.
#'
#' @details The steps are: Unicode normalisation form C (\code{stringi::stri_trans_nfc}); runs of white space
#' (tabs and line breaks included) replaced by one space; control and invisible format characters removed; the Turkish capital dotted I (U+0130) and small dotless i (U+0131) replaced by
#' \code{i}; lower case (\code{stringi::stri_trans_tolower}, locale \code{"en"}), which folds Cyrillic, Greek and other
#' alphabets as well as Latin; every Unicode dash (and the minus sign) replaced by \code{-}; runs of white space
#' replaced by one space; leading and trailing space removed. The text a user typed is kept for display in its own
#' column; only the key carries the \code{UNIQUE} constraint and the search index.
#'
#' @export
#'
#' @examples
#' lcqc_key(c("C18-2026-0001", "c18-2026-0001", " C18-2026  0001 "))
lcqc_key <- function(x) {
  if (is.null(x) || !length(x)) return(character())
  x <- enc2utf8(as.character(x))
  #printable ASCII (the usual case): the same steps without ICU (locale-independent lower case, one space, trim)
  fast <- !is.na(x) & grepl("^[ -~]*$", x, useBytes = TRUE)
  if (all(fast)) {
    x <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
    x <- sub(" $", "", sub("^ ", "", gsub(" {2,}", " ", x)))
    x[!nzchar(x)] <- NA_character_
    return(x)
  }
  if (any(fast)) {
    out <- x
    out[fast] <- lcqc_key(x[fast])
    out[!fast] <- lcqc_key(x[!fast])
    return(out)
  }
  x <- stringi::stri_trans_nfc(x)
  x <- stringi::stri_replace_all_regex(x, "[\\s\\p{Z}]+", " ")
  x <- stringi::stri_replace_all_regex(x, "[\\p{Cc}\\p{Cf}]", "")
  x <- stringi::stri_replace_all_regex(x, "[\\u0130\\u0131]", "i")
  x <- stringi::stri_trans_tolower(x, locale = "en")
  x <- stringi::stri_replace_all_regex(x, "[\\p{Pd}\\u2212]", "-")
  x <- stringi::stri_replace_all_regex(x, "[\\s\\p{Z}]+", " ")
  x <- stringi::stri_trim_both(x)
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

#Whether tools::sha256sum() can be used (R >= 4.5). A function so that tests can mock it to exercise the fallback.
.lcqc_sha256_tools <- function() {
  v <- .lcqc_sha256_state$tools
  if (is.null(v)) {
    v <- getRversion() >= "4.5.0" && exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
    .lcqc_sha256_state$tools <- v
  }
  v
}
.lcqc_sha256_state <- new.env(parent = emptyenv())

#' @title SHA-256 of files or text
#'
#' @description Computes SHA-256 fingerprints (lower-case hexadecimal) of files, or of text encoded as UTF-8.
#'
#' @param path A \code{character} vector of file paths, or \code{NULL}.
#' @param text A \code{character} vector of texts, or \code{NULL}. Exactly one of \code{path} and \code{text} must be
#' given.
#'
#' @return An unnamed \code{character} vector of 64-character hexadecimal hashes, one per element.
#'
#' @details Uses \code{tools::sha256sum} (R 4.5 or later), otherwise the \pkg{digest} package (suggested). Text is
#' hashed as its UTF-8 bytes. A missing file is an error.
#'
#' @keywords internal
#' @noRd
lcqc_sha256 <- function(path = NULL, text = NULL) {
  if (is.null(path) == is.null(text)) stop("Give either 'path' or 'text' to lcqc_sha256().", call. = FALSE)
  use_tools <- .lcqc_sha256_tools()
  if (!use_tools && !requireNamespace("digest", quietly = TRUE)) {
    .lcqc_abort("lcqc_db_no_driver", "SHA-256 needs R 4.5 or later, or the R package digest: install.packages(\"digest\").")
  }
  if (!is.null(text)) {
    if (anyNA(text)) stop("lcqc_sha256(): 'text' must not be NA.", call. = FALSE)
    if (use_tools && length(text) == 1L) return(unname(tools::sha256sum(bytes = charToRaw(enc2utf8(as.character(text))))))
    return(vapply(as.character(text), function(t) {
      b <- charToRaw(enc2utf8(t))
      if (use_tools) unname(tools::sha256sum(bytes = b)) else digest::digest(b, algo = "sha256", serialize = FALSE)
    }, character(1), USE.NAMES = FALSE))
  }
  p <- enc2utf8(path.expand(as.character(path)))
  bad <- is.na(p) | !file.exists(p) | dir.exists(p)
  if (any(bad)) stop("lcqc_sha256(): file not found: ", paste(p[bad], collapse = ", "), call. = FALSE)
  if (use_tools) return(unname(tools::sha256sum(p)))
  vapply(p, function(f) digest::digest(file = f, algo = "sha256"), character(1), USE.NAMES = FALSE)
}

#Canonical JSON (1.5, 1.7): list names sorted recursively, auto_unbox, all digits, NULL and NA as null.
.lcqc_sort_names <- function(x) {
  if (is.list(x)) {
    if (!is.null(names(x))) x <- x[order(names(x), method = "radix")]
    x[] <- lapply(x, .lcqc_sort_names)
  }
  x
}
.lcqc_canonical_json <- function(x) {
  as.character(jsonlite::toJSON(.lcqc_sort_names(x), auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Record manifest of an analysis (1.7)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The fields of the manifest, in the names used in its JSON (version 1: every analysis recorded before LCQC 1.4.0;
#their record_sha256 must stay valid, so this list never changes).
.lcqc_manifest_fields <- c("analysis_uid", "analyst", "column_uid", "file_sha256", "instrument_uid", "invalid_reason",
                           "invalidated_at", "method_match", "method_version_uid", "purpose", "reprocess_of_uid",
                           "retest_of_uid", "serial", "test_mix_uid", "verdict", "verdict_at", "verdict_by")

#Version 2 (Phase 3, spec 1.5) = version 1 + what decides the verdict from LCQC 1.4.0 on: the automatic verdict and
#where the verdict came from, the retest reason, the batch, the replicate group and the injection number, and the
#current evaluation (its uid and its results_sha256: identification + specification rows), and the manual peak edits
#(PE4: the counts of peaks edited and excluded by hand, the hash of the edit log's computing columns).
#analysis.manifest_version selects the list; an analysis moves to version 2 when a 1.4.0 write changes one of these
#fields, never back.
.lcqc_manifest_fields_v2 <- sort(c(.lcqc_manifest_fields, "auto_verdict", "verdict_source", "retest_reason",
                                   "batch_uid", "group_uid", "injection_no", "eval_uid", "eval_results_sha256",
                                   "n_peaks_edited", "n_peaks_excluded", "peak_edits_sha256"),
                                 method = "radix")

#The field list of a manifest version. An unknown version (a newer one, or a value written outside LCQC) cannot be
#verified here: a condition of class lcqc_db_manifest_version, which the records check reports per analysis.
.lcqc_manifest_fields_for <- function(version) {
  version <- if (is.null(version) || !length(version) || is.na(version[1])) 1L else as.integer(version[1])
  switch(as.character(version), `1` = .lcqc_manifest_fields, `2` = .lcqc_manifest_fields_v2,
         .lcqc_abort("lcqc_db_manifest_version", paste0("Record manifest version ", version,
                                                       " is not known to this LCQC."), version = version))
}

#The columns behind the manifest fields that only version 2 has (the row ids, not the uids, so that a link to a row
#that does not exist is caught as well), as .lcqc_manifest_rows() returns them. LCQC moves an analysis to
#version 2 whenever it writes one of them (spec 1.5), so a version-1 row with any of them set was changed outside LCQC.
.lcqc_manifest_v2_only <- c("auto_verdict", "verdict_source", "retest_reason", "batch_id", "group_id", "injection_no",
                            "eval_id", "n_peaks_edited", "n_peaks_excluded", "peak_edits_sha256")

#' @title Record manifest of an archived analysis
#'
#' @description Returns the canonical JSON of what a saved analysis record means: its file, identity, column, purpose,
#' verdict, method version, instrument, test mix, analyst, relations and invalidation. Its SHA-256 is stored in
#' \code{analysis.record_sha256}; a later electronic signature (Phase 4) signs that hash.
#'
#' @param con An open DBI connection to an LCQC database (for example the \code{con} given to the function of
#' \code{lcqc_db_read} or \code{lcqc_db_write}).
#' @param analysis_id The \code{analysis_id} of the analysis (a single whole number).
#'
#' @return A \code{character} string of JSON with the keys (sorted) \code{analysis_uid}, \code{analyst},
#' \code{column_uid}, \code{file_sha256}, \code{instrument_uid}, \code{invalid_reason}, \code{invalidated_at},
#' \code{method_match}, \code{method_version_uid}, \code{purpose}, \code{reprocess_of_uid}, \code{retest_of_uid},
#' \code{serial}, \code{test_mix_uid}, \code{verdict}, \code{verdict_at} and \code{verdict_by} (manifest version 1).
#' An analysis with \code{manifest_version = 2} (LCQC 1.4.0 and later) also has \code{auto_verdict},
#' \code{verdict_source}, \code{retest_reason}, \code{batch_uid}, \code{group_uid}, \code{injection_no},
#' \code{eval_uid} and \code{eval_results_sha256} (the current evaluation and the hash of its identification and
#' specification results), \code{n_peaks_edited}, \code{n_peaks_excluded} and \code{peak_edits_sha256} (the manual
#' peak edits: counts, and the SHA-256 of the computing columns of the edit log). Missing values are \code{null}.
#'
#' @details The JSON is canonical: keys sorted, single values unboxed, numbers with all digits
#' (\code{jsonlite::toJSON(auto_unbox = TRUE, digits = NA)}). Linked records (column, method version, instrument, test
#' mix, the analyses repeated or re-processed) are identified by their permanent \code{uid}, never by their row
#' number. Every change of one of these fields recomputes \code{record_sha256} in the same transaction, and the full
#' database check verifies all of them. An analysis that does not exist raises a condition of class
#' \code{lcqc_db_not_found}.
#'
#' @export
lcqc_record_manifest <- function(con, analysis_id) {
  r <- .lcqc_manifest_rows(con, .lcqc_id(analysis_id))
  if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("Analysis ", analysis_id, " does not exist."),
                            entity = "analysis", id = analysis_id)
  .lcqc_manifest_json(r[1, , drop = FALSE])
}

#The schema version of the database behind a connection (PRAGMA user_version).
.lcqc_con_schema <- function(con) {
  as.integer(DBI::dbGetQuery(con, "SELECT user_version AS v FROM pragma_user_version")$v)
}

#The manifest fields of one analysis (ids = a single id) or of all analyses (ids = NULL), with analysis_id and
#manifest_version (1 on a schema-1 database, which has neither the column nor the version-2 fields).
.lcqc_manifest_rows <- function(con, ids = NULL) {
  v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
  sql <- paste0("
    SELECT a.analysis_id, a.file_sha256, a.uid AS analysis_uid, c.uid AS column_uid, c.serial, a.purpose, a.verdict,
           a.verdict_by, a.verdict_at, mv.uid AS method_version_uid, a.method_match, i.uid AS instrument_uid,
           t.uid AS test_mix_uid, a.analyst, rt.uid AS retest_of_uid, rp.uid AS reprocess_of_uid, a.invalidated_at,
           a.invalid_reason, ",
    if (v2) "a.manifest_version, a.auto_verdict, a.verdict_source, a.retest_reason, b.uid AS batch_uid,
             g.uid AS group_uid, a.injection_no, e.uid AS eval_uid, e.results_sha256 AS eval_results_sha256,
             a.batch_id, a.group_id, a.eval_id, a.n_peaks_edited, a.n_peaks_excluded, a.peak_edits_sha256"
    else "1 AS manifest_version", "
      FROM analysis a
      LEFT JOIN lc_column c       ON c.column_id = a.column_id
      LEFT JOIN method_version mv ON mv.version_id = a.method_version_id
      LEFT JOIN instrument i      ON i.instrument_id = a.instrument_id
      LEFT JOIN test_mix t        ON t.test_mix_id = a.test_mix_id
      LEFT JOIN analysis rt       ON rt.analysis_id = a.retest_of
      LEFT JOIN analysis rp       ON rp.analysis_id = a.reprocess_of",
    if (v2) "
      LEFT JOIN batch_run b       ON b.batch_id = a.batch_id
      LEFT JOIN replicate_group g ON g.group_id = a.group_id
      LEFT JOIN evaluation e      ON e.eval_id = a.eval_id" else "")
  if (is.null(ids)) DBI::dbGetQuery(con, paste(sql, "ORDER BY a.analysis_id"))
  else DBI::dbGetQuery(con, paste(sql, "WHERE a.analysis_id = ?"), params = list(ids))
}

#Canonical JSON of one row of .lcqc_manifest_rows(), with the field list of the row's manifest_version (version 1
#when the row has none).
.lcqc_manifest_json <- function(r) {
  fields <- .lcqc_manifest_fields_for(r[["manifest_version"]])
  vals <- lapply(fields, function(f) {
    v <- r[[f]][1]
    if (is.null(v) || is.na(v)) NULL else if (is.numeric(v)) as.integer(v) else enc2utf8(as.character(v))
  })
  names(vals) <- fields
  .lcqc_canonical_json(vals)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Record hash of a replicate group and results hash of an evaluation (Phase 3, spec 1.5, critique F16)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The fields of a replicate group's manifest. members and stats_json are hashed as the JSON text stored (never parsed
#and written again, so a number cannot change its spelling on the way).
.lcqc_group_manifest_fields <- c("column_uid", "eval_results_sha256", "eval_uid", "invalidated_at", "members",
                                 "method_version_uid", "stats_json", "uid", "verdict", "verdict_source")

#The manifest fields of one replicate group (ids = a single id) or of all of them (ids = NULL), with group_id.
.lcqc_group_manifest_rows <- function(con, ids = NULL) {
  sql <- "
    SELECT g.group_id, g.uid, c.uid AS column_uid, mv.uid AS method_version_uid, g.members, g.stats_json,
           e.uid AS eval_uid, e.results_sha256 AS eval_results_sha256, g.verdict, g.verdict_source, g.invalidated_at
      FROM replicate_group g
      LEFT JOIN lc_column c       ON c.column_id = g.column_id
      LEFT JOIN method_version mv ON mv.version_id = g.method_version_id
      LEFT JOIN evaluation e      ON e.eval_id = g.eval_id"
  if (is.null(ids)) DBI::dbGetQuery(con, paste(sql, "ORDER BY g.group_id"))
  else DBI::dbGetQuery(con, paste(sql, "WHERE g.group_id = ?"), params = list(ids))
}

#Canonical JSON of one row of .lcqc_group_manifest_rows().
.lcqc_group_manifest_json <- function(r) {
  vals <- lapply(.lcqc_group_manifest_fields, function(f) {
    v <- r[[f]][1]
    if (is.null(v) || is.na(v)) NULL else enc2utf8(as.character(v))
  })
  names(vals) <- .lcqc_group_manifest_fields
  .lcqc_canonical_json(vals)
}

#The manifest of a replicate group (canonical JSON; its SHA-256 is replicate_group.record_sha256).
.lcqc_group_manifest <- function(con, group_id) {
  r <- .lcqc_group_manifest_rows(con, .lcqc_id(group_id))
  if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("Replicate group ", group_id, " does not exist."),
                            entity = "replicate_group", id = group_id)
  .lcqc_group_manifest_json(r[1, , drop = FALSE])
}

#Recompute replicate_group.record_sha256 after a change of one of its manifest's fields (inside the write
#transaction; insert the group with record_sha256 = strrep("0", 64), then call this). Returns list(old, new,
#changed) invisibly, as .lcqc_db_record_rehash() does.
.lcqc_db_group_rehash <- function(con, ctx, group_id) {
  old <- DBI::dbGetQuery(con, "SELECT record_sha256 FROM replicate_group WHERE group_id = ?",
                         params = list(.lcqc_id(group_id)))$record_sha256
  if (!length(old)) .lcqc_abort("lcqc_db_not_found", paste0("Replicate group ", group_id, " does not exist."),
                                entity = "replicate_group", id = group_id)
  new <- lcqc_sha256(text = .lcqc_group_manifest(con, group_id))
  changed <- !identical(old, new)
  if (changed) DBI::dbExecute(con, "UPDATE replicate_group SET record_sha256 = ? WHERE group_id = ?",
                              params = list(new, .lcqc_id(group_id)))
  invisible(list(old = old, new = new, changed = changed))
}

#results_sha256 of an evaluation (evaluation.results_sha256): SHA-256 over its identification rows in peak_id order
#and its specification rows in spec_id order, through the canonical serialiser .lcqc_hash_fields(). The rows name
#method peaks and specifications by uid when given (columns uid / spec_uid), else by id. ident: data.frame(peak_id,
#[uid], peak_no, n_candidates, flag), as lcqc_identify_peaks() returns or analysis_ident holds; specs:
#data.frame(spec_id, [spec_uid], value, value_printed, limit_lower, limit_upper, pass, problem, detail), as
#lcqc_spec_eval() returns or analysis_spec_result / replicate_spec_result hold. Either may be NULL or empty.
#applied: the one-off specification set of the evaluation (evaluation.spec_json, Q11), or NULL / NA for the
#version's own specifications; when given, its text is hashed after the rows, so that the record and group hashes
#(which cover results_sha256) also cover the limits, decimals and inclusive flags that were applied. Without it the
#hash is the one of WP1 (no evaluation written before changes its hash). detail: evaluation.flag_detail (PE4), hashed
#after it as the stored text when not NULL / NA (so the automatic verdict of an edited analysis is covered too).
.lcqc_eval_results_sha256 <- function(ident, specs, applied = NULL, detail = NULL) {
  col <- function(d, k) if (k %in% names(d)) d[[k]] else rep(NA, nrow(d))
  num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[!is.finite(x)] <- NA_real_; x }
  txt <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(x)] <- NA_character_; x }
  f <- list("ident")
  if (is.data.frame(ident) && nrow(ident)) {
    ident <- ident[order(as.numeric(ident$peak_id)), , drop = FALSE]
    key <- txt(col(ident, "uid"))
    key[is.na(key)] <- as.character(as.integer(ident$peak_id[is.na(key)]))
    pk <- num(col(ident, "peak_no")); nc <- num(col(ident, "n_candidates")); fl <- txt(col(ident, "flag"))
    for (i in seq_len(nrow(ident))) f <- c(f, list(key[i], pk[i], nc[i], fl[i]))
  }
  f <- c(f, list("spec"))
  if (is.data.frame(specs) && nrow(specs)) {
    specs <- specs[order(as.numeric(specs$spec_id)), , drop = FALSE]
    key <- txt(col(specs, "spec_uid"))
    key[is.na(key)] <- as.character(as.integer(specs$spec_id[is.na(key)]))
    v <- num(col(specs, "value")); vp <- txt(col(specs, "value_printed")); lo <- num(col(specs, "limit_lower"))
    hi <- num(col(specs, "limit_upper")); ps <- num(col(specs, "pass")); pr <- txt(col(specs, "problem"))
    de <- txt(col(specs, "detail"))
    for (i in seq_len(nrow(specs))) f <- c(f, list(key[i], v[i], vp[i], lo[i], hi[i], ps[i], pr[i], de[i]))
  }
  #any stored text, '' included (evaluation.spec_json NULL is the version's own set; review of the WP1 follow-up)
  if (!is.null(applied) && length(applied) && !is.na(applied[1])) {
    f <- c(f, list("applied", enc2utf8(as.character(applied[1]))))
  }
  #the flag detail (PE4: the automatic verdict of an edited analysis), as the JSON text stored, when there is one
  if (!is.null(detail) && length(detail) && !is.na(detail[1])) {
    f <- c(f, list("flag_detail", enc2utf8(as.character(detail[1]))))
  }
  lcqc_sha256(text = do.call(.lcqc_hash_fields, f))
}

#Recompute analysis.record_sha256 after a change of one of the manifest's fields (inside the write transaction).
#Returns list(old, new, changed) invisibly: the caller puts old and new into the detail of its event.
#Insert an analysis row with record_sha256 = strrep("0", 64) and call this right after the insert.
.lcqc_db_record_rehash <- function(con, ctx, analysis_id) {
  old <- DBI::dbGetQuery(con, "SELECT record_sha256 FROM analysis WHERE analysis_id = ?",
                         params = list(.lcqc_id(analysis_id)))$record_sha256
  if (!length(old)) .lcqc_abort("lcqc_db_not_found", paste0("Analysis ", analysis_id, " does not exist."),
                                entity = "analysis", id = analysis_id)
  new <- lcqc_sha256(text = lcqc_record_manifest(con, analysis_id))
  changed <- !identical(old, new)
  if (changed) DBI::dbExecute(con, "UPDATE analysis SET record_sha256 = ? WHERE analysis_id = ?",
                              params = list(new, .lcqc_id(analysis_id)))
  invisible(list(old = old, new = new, changed = changed))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Column status and attention (1.3). The ONLY owner of these rules: every change to a column's analyses (new
#analysis, verdict change, invalidation, re-link [call it for both columns], relation change) calls this inside the
#same write transaction, after the change.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#column_id: the column to recompute. analysis_id: the analysis whose change triggered the call (the new analysis, the
#one whose verdict, column, relation or validity changed), or NULL.
#* packed | in_test | passed | failed: the status of the deciding analysis (v_column_latest): pass -> passed,
#  fail -> failed, no verdict -> in_test; no current column test -> packed.
#* returned: moves (as above) only when analysis_id is the deciding analysis and was recorded (created_at) after
#  the return.
#* shipped | returned: when the release basis changed - the deciding analysis is not the one recorded as the basis
#  of the last 'ship' event (its analysis_id), or is missing or not 'pass' - attention = 'release_basis_changed'
#  is set (once) with an 'attention' event. lcqc_db_ship() therefore logs its 'ship' event with
#  analysis_id = the deciding analysis at shipping time. After lcqc_db_attention_resolve() (event
#  'attention_resolved' with analysis_id = the deciding analysis then), that analysis is the accepted basis: the flag
#  is set again only when the deciding analysis changes once more.
#* scrapped | void: never change.
#* A repack (event 'repack') is a boundary: column tests recorded (created_at) before the column's last repack no
#  longer decide, so a repacked column stays packed until it is tested again.
#* An imported analysis (origin 'import') as the trigger never raises the attention flag.
#Each change writes an event (action 'status' with from/to and the analysis behind it). Returns
#list(status, from, changed, attention, deciding) invisibly.
.lcqc_db_column_recompute <- function(con, ctx, column_id, analysis_id = NULL) {
  column_id <- .lcqc_id(column_id)
  col <- DBI::dbGetQuery(con, "SELECT status, attention FROM lc_column WHERE column_id = ?", params = list(column_id))
  if (!nrow(col)) .lcqc_abort("lcqc_db_not_found", paste0("Column ", column_id, " does not exist."),
                              entity = "column", id = column_id)
  status <- col$status
  dec <- DBI::dbGetQuery(con, "SELECT l.analysis_id, a.verdict, a.created_at FROM v_column_latest l
                               LEFT JOIN analysis a ON a.analysis_id = l.analysis_id WHERE l.column_id = ?",
                         params = list(column_id))
  #a repack is a release-basis boundary: column tests recorded before the column's last repack no longer decide
  rp_at <- DBI::dbGetQuery(con, "SELECT MAX(at) AS at FROM event WHERE entity = 'column' AND entity_id = ?
                                 AND action = 'repack'", params = list(column_id))$at
  if (length(rp_at) && !is.na(rp_at) && nrow(dec) && !is.na(dec$analysis_id) && isTRUE(dec$created_at < rp_at)) {
    dec <- DBI::dbGetQuery(con, "SELECT a.analysis_id, a.verdict, a.created_at FROM v_analysis_current a
                                  WHERE a.column_id = ? AND a.purpose = 'column_test' AND a.created_at >= ?
                                    AND NOT EXISTS (SELECT 1 FROM v_analysis_current r WHERE r.retest_of = a.analysis_id)
                                  ORDER BY (a.origin = 'import'),
                                           CASE WHEN a.origin = 'import' THEN COALESCE(a.injected_at, a.saved_at)
                                                ELSE a.saved_at END DESC, a.analysis_id DESC LIMIT 1",
                           params = list(column_id, rp_at))
  }
  deciding <- if (nrow(dec) && !is.na(dec$analysis_id)) as.integer(dec$analysis_id) else NA_integer_
  verdict <- if (is.na(deciding)) NA_character_ else dec$verdict
  target <- if (is.na(deciding)) "packed" else if (is.na(verdict)) "in_test" else if (verdict == "pass") "passed" else "failed"
  out <- list(status = status, from = status, changed = FALSE, attention = FALSE, deciding = deciding)
  trigger_id <- if (is.null(analysis_id) || is.na(analysis_id)) NA_integer_ else .lcqc_id(analysis_id)

  move <- FALSE
  if (status %in% c("packed", "in_test", "passed", "failed")) {
    move <- target != status
  } else if (status == "returned" && !is.na(trigger_id) && identical(trigger_id, deciding)) {
    ret_at <- DBI::dbGetQuery(con, "SELECT MAX(at) AS at FROM event WHERE entity = 'column' AND entity_id = ?
                                    AND to_status = 'returned'", params = list(column_id))$at
    move <- target != "packed" && (is.na(ret_at) || isTRUE(dec$created_at >= ret_at))
  }
  if (move) {
    DBI::dbExecute(con, "UPDATE lc_column SET status = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                         WHERE column_id = ?", params = list(target, ctx$at, ctx$login, column_id))
    .lcqc_db_log(con, ctx, "column", column_id, "status", from_status = status, to_status = target,
                 analysis_id = if (!is.na(deciding)) deciding else trigger_id,
                 detail = list(deciding_analysis = if (is.na(deciding)) NULL else deciding, verdict = verdict))
    out$status <- target
    out$changed <- TRUE
    return(invisible(out))
  }

  #an imported legacy analysis never raises the attention flag (2.7: it never changes the status of a tested column)
  trigger_import <- !is.na(trigger_id) && identical(
    DBI::dbGetQuery(con, "SELECT origin FROM analysis WHERE analysis_id = ?", params = list(trigger_id))$origin, "import")
  if (status %in% c("shipped", "returned") && is.na(col$attention) && !trigger_import) {
    ev <- DBI::dbGetQuery(con, "SELECT action, analysis_id, detail FROM event WHERE entity = 'column' AND entity_id = ?
                                AND action IN ('ship', 'attention_resolved') ORDER BY event_id DESC LIMIT 1",
                          params = list(column_id))
    basis <- if (nrow(ev) && !is.na(ev$analysis_id)) as.integer(ev$analysis_id) else NA_integer_
    passing <- !is.na(deciding) && identical(verdict, "pass")
    basis_ok <- if (nrow(ev) && ev$action == "attention_resolved") {
      #a resolved attention accepts the deciding analysis and its verdict of that moment: only a further change
      #(another deciding analysis, or a verdict change of the same one) flags it again
      accepted <- tryCatch(jsonlite::fromJSON(ev$detail)$deciding_verdict, error = function(e) NULL)
      identical(deciding, basis) &&
        (is.null(accepted) || identical(accepted, if (is.na(deciding) || is.na(verdict)) "none" else verdict))
    } else if (!is.na(basis)) {
      passing && identical(deciding, basis)
    } else {
      passing || (is.na(deciding) && is.na(trigger_id))
    }
    if (!basis_ok) {
      DBI::dbExecute(con, "UPDATE lc_column SET attention = 'release_basis_changed', attention_at = ?, updated_at = ?,
                           updated_by = ?, row_version = row_version + 1 WHERE column_id = ?",
                     params = list(ctx$at, ctx$at, ctx$login, column_id))
      .lcqc_db_log(con, ctx, "column", column_id, "attention", analysis_id = trigger_id,
                   detail = list(attention = "release_basis_changed", status = status,
                                 release_basis = if (is.na(basis)) NULL else basis,
                                 deciding_analysis = if (is.na(deciding)) NULL else deciding, verdict = verdict))
      out$attention <- TRUE
    }
  }
  invisible(out)
}
