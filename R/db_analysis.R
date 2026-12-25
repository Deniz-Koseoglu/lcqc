#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ANALYSES IN THE DATABASE (sections 1.3, 2.4-2.7 and 4.4-4.6 of design/phase2_database_spec.md): recording an
#analysis (.lcqc file) with its summary, duplicates and relations, verdicts, invalidation, re-linking and relation
#corrections, documents, the history queries (filters, peak selectors, results, traces, trends), the modified
#detection and the import of older analysis files. Column status and attention are recomputed by
#.lcqc_db_column_recompute() (R/db_codes.R, the only owner of those rules).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Helpers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#DBI query / statement with optional parameters (DBI refuses an empty params list).
.lcqc_q <- function(con, sql, ...) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
}
.lcqc_x <- function(con, sql, ...) {
  p <- list(...)
  if (length(p)) DBI::dbExecute(con, sql, params = p) else DBI::dbExecute(con, sql)
}
.lcqc_last_id <- function(con) .lcqc_id(DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id)

#The number shown for an analysis: A-000124.
.lcqc_a_number <- function(id) ifelse(is.na(id), NA_character_, sprintf("A-%06d", as.integer(id)))

#A whole-number id list for 'IN (...)' (validated numbers only, so safe to paste into SQL).
.lcqc_id_list <- function(ids) {
  ids <- suppressWarnings(as.numeric(ids))
  ids <- unique(ids[!is.na(ids) & is.finite(ids) & ids == round(ids)])
  if (!length(ids)) return("NULL")
  paste(format(ids, scientific = FALSE, trim = TRUE), collapse = ",")
}

.lcqc_blank <- function(x) is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(as.character(x[1])))

#Stop with lcqc_db_reason_needed unless a reason is given.
.lcqc_need_reason <- function(reason, code, message) {
  if (.lcqc_blank(reason)) .lcqc_abort("lcqc_db_reason_needed", message, code = code)
  invisible(.lcqc_clean_text(reason))
}

#Optimistic locking: the row's row_version must equal the one the form was filled from (3.2).
.lcqc_check_row_version <- function(con, table, idcol, id, row_version) {
  if (is.null(row_version) || (length(row_version) == 1L && is.na(row_version))) return(invisible(TRUE))
  cur <- .lcqc_q(con, sprintf("SELECT row_version FROM %s WHERE %s = ?", table, idcol), .lcqc_id(id))$row_version
  if (!length(cur)) .lcqc_abort("lcqc_db_not_found", paste0("Record ", id, " of ", table, " does not exist."), entity = table, id = id)
  if (!identical(as.numeric(cur), as.numeric(row_version))) {
    .lcqc_abort("lcqc_db_conflict", "The record was changed on another computer; the current values are shown.",
                entity = table, id = id, row_version = cur)
  }
  invisible(TRUE)
}

#Resolve a column given as its id or its serial number (matched by lcqc_key). NULL/NA -> NA.
.lcqc_column_id <- function(con, column) {
  if (is.null(column) || (length(column) == 1L && is.na(column))) return(NA_integer_)
  if (is.numeric(column)) {
    id <- .lcqc_id(column)
    if (!nrow(.lcqc_q(con, "SELECT 1 FROM lc_column WHERE column_id = ?", id))) {
      .lcqc_abort("lcqc_db_not_found", paste0("Column ", id, " does not exist."), entity = "column", id = id)
    }
    return(id)
  }
  key <- lcqc_key(column)
  r <- .lcqc_q(con, "SELECT column_id FROM lc_column WHERE serial_key = ?", key)
  if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("No column has the serial number ", column, "."), entity = "column", key = column)
  .lcqc_id(r$column_id)
}

#Resolve a registry record given as its id, uid, or key / name.
.lcqc_ref_id <- function(con, value, table, idcol, keycol = NULL, namecol = NULL, entity = table) {
  if (is.null(value) || (length(value) == 1L && is.na(value))) return(NA_integer_)
  if (is.numeric(value)) {
    id <- .lcqc_id(value)
    if (!nrow(.lcqc_q(con, sprintf("SELECT 1 FROM %s WHERE %s = ?", table, idcol), id))) {
      .lcqc_abort("lcqc_db_not_found", paste0(entity, " ", id, " does not exist."), entity = entity, id = id)
    }
    return(id)
  }
  v <- as.character(value)[1]
  r <- .lcqc_q(con, sprintf("SELECT %s AS id FROM %s WHERE uid = ?", idcol, table), tolower(v))
  if (!nrow(r) && !is.null(keycol)) r <- .lcqc_q(con, sprintf("SELECT %s AS id FROM %s WHERE %s = ?", idcol, table, keycol), lcqc_key(v))
  if (!nrow(r) && !is.null(namecol)) r <- .lcqc_q(con, sprintf("SELECT %s AS id FROM %s WHERE %s = ? COLLATE NOCASE", idcol, table, namecol), trimws(v))
  if (nrow(r) != 1L) {
    .lcqc_abort("lcqc_db_not_found", paste0("No single ", entity, " matches '", v, "'."), entity = entity, key = v)
  }
  .lcqc_id(r$id)
}
.lcqc_analysis_ref <- function(con, value) .lcqc_ref_id(con, value, "analysis", "analysis_id", entity = "analysis")

#Insert an archive_file row unless the archive already records that file (append-only table).
.lcqc_archive_row <- function(con, ctx, put) {
  if (is.null(put)) return(invisible(NULL))
  if (!.lcqc_is_sha(put$sha256)) stop("Not an archive result: ", put$sha256, call. = FALSE)
  if (!nrow(.lcqc_q(con, "SELECT 1 FROM archive_file WHERE sha256 = ?", put$sha256))) {
    .lcqc_x(con, "INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, original_name, added_at, added_by, added_on)
                  VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
            put$sha256, put$kind %||% "analysis", put$rel_path, as.numeric(put$size), .lcqc_chr(put$original_name),
            ctx$at, ctx$login, .lcqc_chr(ctx$computer))
  }
  invisible(put$sha256)
}

#Reasons given in the Save dialog, as one text for the event (code: text; ...).
.lcqc_reason_text <- function(reasons) {
  reasons <- Filter(function(r) !.lcqc_blank(r), reasons %||% list())
  if (!length(reasons)) return(NULL)
  nm <- names(reasons) %||% rep("", length(reasons))
  paste0(ifelse(nzchar(nm), paste0(nm, ": "), ""), vapply(reasons, function(r) as.character(r)[1], character(1)),
         collapse = "; ")
}

#The column's blocking problems for a new analysis.
.lcqc_column_state <- function(con, column_id) {
  .lcqc_q(con, "SELECT c.column_id, c.serial, c.status, c.attention, c.product_id, c.lot_id, l.status AS lot_status,
                       l.lot_number, pl.status AS parent_status, pl.lot_number AS parent_lot
                  FROM lc_column c LEFT JOIN lot l ON l.lot_id = c.lot_id LEFT JOIN lot pl ON pl.lot_id = l.parent_lot_id
                 WHERE c.column_id = ?", column_id)
}

#Valid analyses (not invalidated) whose raw chromatogram files have one of these SHA-256 values. Only the chromatogram
#role counts: a file left in the unused data-source slot (role 'other') is not the injection of that analysis.
.lcqc_raw_matches <- function(con, shas) {
  shas <- unique(shas[!is.na(shas)])
  if (!length(shas)) return(data.frame(analysis_id = integer(), column_id = integer(), serial = character()))
  ph <- paste(rep("?", length(shas)), collapse = ",")
  DBI::dbGetQuery(con, paste0("SELECT DISTINCT a.analysis_id, a.column_id, c.serial, a.saved_at, a.verdict
                                 FROM analysis_raw_file r JOIN analysis a ON a.analysis_id = r.analysis_id
                                 LEFT JOIN lc_column c ON c.column_id = a.column_id
                                WHERE r.sha256 IN (", ph, ") AND r.role = 'chromatogram'
                                  AND a.invalidated_at IS NULL ORDER BY a.analysis_id"), params = as.list(shas))
}

#Columns whose deciding analysis can change when the analyses ids stop or start superseding others: the columns of
#ids and of every analysis they repeat, followed up the retest_of / reprocess_of chain (a relation may point to an
#analysis on another column or on none; v_column_latest does not look at columns).
.lcqc_related_columns <- function(con, ids) {
  ids <- unique(as.numeric(ids[!is.na(ids)]))
  if (!length(ids)) return(integer())
  ph <- paste(rep("?", length(ids)), collapse = ",")
  r <- DBI::dbGetQuery(con, paste0("WITH RECURSIVE up(id) AS (
                                      SELECT analysis_id FROM analysis WHERE analysis_id IN (", ph, ")
                                      UNION
                                      SELECT COALESCE(a.retest_of, a.reprocess_of) FROM analysis a JOIN up ON a.analysis_id = up.id
                                       WHERE COALESCE(a.retest_of, a.reprocess_of) IS NOT NULL)
                                    SELECT DISTINCT a.column_id FROM analysis a JOIN up ON a.analysis_id = up.id
                                     WHERE a.column_id IS NOT NULL"), params = as.list(ids))
  as.integer(r$column_id)
}

#Read an analysis file and its summary (the bundle stored in the file, else the legacy reader). The bundle is
#returned too (its settings decide the method match, its identification is compared with the record's, Phase 3);
#NULL when a summary was given and the file stores none.
.lcqc_read_for_record <- function(file, summary = NULL) {
  a <- lcqc_analysis_file_read(file)
  bundle <- a$content$results_bundle
  if (is.null(summary)) {
    if (!is.list(bundle)) bundle <- lcqc_results_bundle_legacy(a$content)
    summary <- lcqc_analysis_summary(bundle, a$header)
  }
  list(header = a$header, content = a$content, summary = summary, bundle = if (is.list(bundle)) bundle else NULL)
}

#The summary of an edited analysis processed again WITHOUT its manual peak edits (PE4, peak editor spec 6.1: the
#automatic verdict), for the method version def (lcqc_db_method_definition(): its steps and named peaks): the raw
#chromatogram, settings, blank and per-run values of the file through lcqc_process(peak_edits = NULL). Outside any
#transaction; cached per file and version for the session (the Save dialog checks the same file again and again).
#Returns list(summary) or list(not_available = reason): "deconvolution" (the version deconvolves: not run by
#default), "processing" (the file cannot be processed again; message = why).
.lcqc_auto_cache <- new.env(parent = emptyenv())
.lcqc_unedited_summary <- function(content, sha, def) {
  if ("dconv" %in% unlist(def$steps)) return(list(not_available = "deconvolution"))
  key <- paste(sha, def$version$uid %||% def$version$version_id, sep = ":")
  hit <- .lcqc_auto_cache[[key]]
  if (!is.null(hit)) return(hit)
  out <- tryCatch({
    run <- .lcqc_unedited_run(content, method = def)
    if (is.null(run$summary)) list(not_available = "processing", message = paste(run$flags, collapse = ", "))
    else list(summary = run$summary)
  }, error = function(e) list(not_available = "processing", message = conditionMessage(e)))
  if (length(ls(.lcqc_auto_cache)) >= 20L) rm(list = ls(.lcqc_auto_cache), envir = .lcqc_auto_cache)
  assign(key, out, envir = .lcqc_auto_cache)
  out
}

#The unedited summary an edited analysis needs before it is evaluated against a method version (record and record
#check): def as .lcqc_method_def_con() or lcqc_db_method_definition() gives it. NULL when the summary holds no edits
#or the version has no specifications or is a draft.
.lcqc_unedited_for <- function(sm, content, sha, def) {
  if (!is.list(sm$peak_edits) || is.null(def) || !nrow(def$specs) || identical(def$version$status, "draft")) return(NULL)
  if (is.null(def$steps)) def$steps <- .lcqc_method_steps_of(def$version$steps, def$specs, def$cert, def$peaks, def$settings)
  .lcqc_unedited_summary(content, sha, def)
}

#The counts of manual peak edits and exclusions of a summary (WP5 plan C7, the Save dialog's line): list(n_peaks,
#moved, merged, deleted, joined, separated, split, added, n_excluded), zeros for none.
.lcqc_peak_edit_counts <- function(sm) {
  z <- list(n_peaks = 0L, moved = 0L, merged = 0L, deleted = 0L, joined = 0L, separated = 0L, split = 0L, added = 0L)
  cnt <- if (is.list(sm$peak_edits) && is.list(sm$peak_edits$counts)) sm$peak_edits$counts else list()
  for (k in names(z)) z[[k]] <- as.integer(.lcqc_num1(cnt[[k]]) %|na|% 0L)
  if (is.list(sm$peak_edits) && !length(cnt)) z$n_peaks <- as.integer(.lcqc_num1(sm$meta$n_peaks_edited) %|na|% 0L)
  z$n_excluded <- as.integer(.lcqc_num1(sm$meta$n_peaks_excluded) %|na|% 0L)
  z
}

#The automatic verdict of the unedited analysis (inside a transaction): un from .lcqc_unedited_for(), evaluated against
#def (with the specification set applied) and the same run values. NULL when there is nothing to compare.
.lcqc_unedited_eval <- function(con, un, def, run_values, spec_json = NULL) {
  if (is.null(un)) return(NULL)
  if (is.null(un$summary)) return(list(not_available = un$not_available))
  ev <- .lcqc_eval_compute(con, un$summary, def, run_values, spec_json = spec_json,
                           edits = list(peak_edit = NULL, peaks_excluded = NULL))
  .lcqc_edit_automatic(ev, def)
}

#The method match of an analysis against a method version (2.1, lcqc_method_match()): with a named peak table the
#settings are compared without the peak-number fields; without one the settings hash is compared as in LCQC 1.3.0.
#settings: the analysis's settings (results bundle or file content), NULL when unknown (then the summary's hash is
#compared). v: the method_version row; named: whether it has named peaks.
.lcqc_record_match <- function(settings, settings_sha256, v, named) {
  if (!is.list(settings) || !length(settings)) {
    return(if (is.na(settings_sha256) || is.na(v$settings_sha256)) NA_integer_
           else as.integer(identical(v$settings_sha256, settings_sha256)))
  }
  if (isTRUE(named)) {
    vs <- tryCatch(jsonlite::fromJSON(v$settings_json, simplifyVector = FALSE), error = function(e) NULL)
    if (is.list(vs)) return(lcqc_method_match(settings, vs, named = TRUE))
  }
  lcqc_method_match(settings, v$settings_sha256)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Recording an analysis (4.4)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Check an analysis before it is saved to the database
#'
#' @description A dry run of \code{\link{lcqc_db_record}} for the Save dialog: what the database already knows about
#' the file and the column, and what the dialog should suggest or warn about. Nothing is written.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param file The path of the \code{.lcqc} file to be saved.
#' @param column The column (its \code{column_id} or serial number), or \code{NULL}.
#' @param summary The summary of the file (\code{\link{lcqc_analysis_summary}}), or \code{NULL} to compute it.
#' @param new_column Instead of \code{column}: the column the dialog would create (\code{list(serial, product, ...)},
#' as for \code{\link{lcqc_db_record}}), to check its serial against the product line's pattern.
#' @param run_values The per-run values for the evaluation preview (\code{list(bp = )}), as for
#' \code{\link{lcqc_db_record}}.
#' @param specs A specification set changed in the dialog (as \code{specs} of \code{\link{lcqc_db_record}}): the
#' evaluation preview is against it, with the same checks and defaults; \code{NULL}: the version's own.
#' @param method_version The method version the analysis will be recorded against (\code{version_id} or uid; the
#' version armed in the app), as \code{method_version} of \code{\link{lcqc_db_record}}; \code{NULL}: the approved
#' version of the default method of the column's product. A draft version is reported and matched but not evaluated
#' (as \code{\link{lcqc_db_record}}). With a version given, the method part is checked also without a column.
#'
#' @return A \code{list} with
#' \describe{
#'   \item{duplicate}{the valid analysis already holding this very file (\code{data.frame} row: \code{analysis_id},
#'   \code{a_number}, \code{serial}, \code{verdict}, \code{saved_at}), or \code{NULL};}
#'   \item{invalidated_duplicate}{invalidated analyses of this file (with \code{invalid_reason}), or \code{NULL};}
#'   \item{raw_duplicates}{valid analyses of the same raw chromatogram (\code{analysis_id}, \code{column_id},
#'   \code{serial}, \code{same_column}); under another column, saving needs a reason;}
#'   \item{suggested_relation}{\code{list(type = "reprocess" | "retest", of = analysis_id)}, or \code{NULL};}
#'   \item{method_version}{the version given in \code{method_version}, else the approved version of the product's
#'   default method (\code{version_id}, \code{name}, \code{version_no}, \code{settings_sha256}), or \code{NULL};}
#'   \item{method_match}{\code{TRUE} when the file's settings are the version's (\code{\link{lcqc_method_match}}:
#'   without the peak-number fields when the version has named peaks), \code{FALSE}, or \code{NA};}
#'   \item{column_problems}{codes: \code{"shipped"} (refused: mark it returned first), \code{"scrapped"},
#'   \code{"void"} (refused);}
#'   \item{lot_problems}{codes: \code{"blocked"}, \code{"parent_blocked"} (a reason is needed), \code{"closed"};}
#'   \item{test_mix_problems}{always empty here (the test mix is chosen in the dialog);}
#'   \item{attention_risk}{\code{TRUE} when the column is shipped or returned, so that the release basis may change;}
#'   \item{serial_pattern}{with \code{new_column}: \code{list(ok, policy, pattern)}, the check of the new serial
#'   against its product line's pattern (\code{ok = FALSE} with policy \code{"refuse"}: refused; \code{"warn"}: the
#'   user must confirm, see \code{new_column} of \code{\link{lcqc_db_record}}); else \code{NULL};}
#'   \item{evaluation}{when the method version has specifications: what the record step would store,
#'   \code{list(version_id, ident, results, flags, auto_verdict, run_values, spec_source, applied, changes)} (see
#'   \code{\link{lcqc_spec_eval}}; with \code{specs}, against the set changed in the dialog: \code{applied} its rows
#'   with the defaults filled in, \code{changes} as in the event) and \code{flag_detail} (the flag detail as a list,
#'   or \code{NULL}: \code{peak_edit} with the automatic verdict of the analysis processed again without its manual
#'   peak edits, \code{peaks_excluded}); else \code{NULL};}
#'   \item{peak_edits}{the manual peak edits of the file: \code{list(n_peaks, moved, merged, deleted, joined,
#'   separated, split, added, n_excluded)} (zeros for none), for the Save dialog's line;}
#'   \item{instrument_default}{the only active instrument (\code{instrument_id}, \code{uid}, \code{name}), offered
#'   by default, or \code{NULL} (none or several; choosing an instrument is optional, Q10).}
#' }
#'
#' @seealso \code{\link{lcqc_db_record}}
#' @export
lcqc_db_record_check <- function(db, file, column = NULL, summary = NULL, new_column = NULL, run_values = NULL,
                                 specs = NULL, method_version = NULL) {
  .lcqc_need_db()
  run_values <- .lcqc_run_values_in(run_values, na_ok = TRUE)
  sha <- lcqc_sha256(path = file)
  rd <- .lcqc_read_for_record(file, summary)
  summary <- rd$summary
  bundle <- rd$bundle
  settings <- bundle$settings %||% rd$content$settings
  raw_sha <- summary$raw_files$sha256[summary$raw_files$role %in% "chromatogram"]
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    col <- .lcqc_column_id(con, column)
    same <- .lcqc_q(con, "SELECT a.analysis_id, c.serial, a.verdict, a.saved_at, a.invalidated_at, a.invalid_reason
                            FROM analysis a LEFT JOIN lc_column c ON c.column_id = a.column_id
                           WHERE a.file_sha256 = ? ORDER BY a.analysis_id", sha)
    same$a_number <- .lcqc_a_number(same$analysis_id)
    dup <- same[is.na(same$invalidated_at), , drop = FALSE]
    inv <- same[!is.na(same$invalidated_at), , drop = FALSE]
    raw <- .lcqc_raw_matches(con, raw_sha)
    raw <- raw[!(raw$analysis_id %in% dup$analysis_id), , drop = FALSE]
    raw$same_column <- !is.na(col) & !is.na(raw$column_id) & raw$column_id == col
    out <- list(duplicate = if (nrow(dup)) dup[1, c("analysis_id", "a_number", "serial", "verdict", "saved_at")] else NULL,
                invalidated_duplicate = if (nrow(inv)) inv[, c("analysis_id", "a_number", "serial", "invalidated_at", "invalid_reason")] else NULL,
                raw_duplicates = raw, suggested_relation = NULL, method_version = NULL, method_match = NA,
                column_problems = character(), lot_problems = character(), test_mix_problems = character(),
                attention_risk = FALSE, serial_pattern = NULL, evaluation = NULL,
                peak_edits = .lcqc_peak_edit_counts(summary),
                #choosing an instrument is optional (Q10): the only one registered is offered
                instrument_default = .lcqc_default_instrument_con(con))
    if (!is.null(new_column)) {
      serial <- .lcqc_clean_text(new_column$serial)
      product <- tryCatch(.lcqc_ref_id(con, new_column$product, "product", "product_id", keycol = "part_key",
                                       entity = "product"), error = function(e) NA)
      pat <- .lcqc_record_serial_pattern(con, product)
      ok <- is.na(pat$pattern) || is.na(serial) || isTRUE(lcqc_pattern_check(serial, pat$pattern))
      out$serial_pattern <- list(ok = ok, policy = pat$policy, pattern = pat$pattern)
    }
    #the method version given (the one armed in the app), else the approved version of the product's default method
    mvid <- if (!is.null(method_version)) .lcqc_ref_id(con, method_version, "method_version", "version_id",
                                                       entity = "method version")
    if (is.na(col) && is.null(mvid)) return(out)
    cs <- if (!is.na(col)) .lcqc_column_state(con, col)
    if (!is.null(cs)) {
      if (cs$status %in% c("shipped", "scrapped", "void")) out$column_problems <- cs$status
      if (identical(cs$lot_status, "blocked")) out$lot_problems <- c(out$lot_problems, "blocked")
      if (identical(cs$parent_status, "blocked")) out$lot_problems <- c(out$lot_problems, "parent_blocked")
      if (identical(cs$lot_status, "closed")) out$lot_problems <- c(out$lot_problems, "closed")
      out$attention_risk <- cs$status %in% c("shipped", "returned")
      same_col <- raw[raw$same_column, , drop = FALSE]
      if (nrow(same_col)) {
        out$suggested_relation <- list(type = "reprocess", of = as.integer(max(same_col$analysis_id)))
      } else {
        dec <- .lcqc_q(con, "SELECT analysis_id FROM v_column_latest WHERE column_id = ?", col)$analysis_id
        if (length(dec) && !is.na(dec)) out$suggested_relation <- list(type = "retest", of = as.integer(dec))
      }
    }
    mv <- if (!is.null(mvid)) {
      .lcqc_q(con, "SELECT v.version_id, m.name, v.version_no, v.settings_sha256 FROM method_version v
                      JOIN test_method m ON m.method_id = v.method_id WHERE v.version_id = ?", mvid)
    } else {
      .lcqc_q(con, "SELECT v.version_id, m.name, v.version_no, v.settings_sha256 FROM product p
                      JOIN method_version v ON v.method_id = p.default_method_id AND v.status = 'approved'
                      JOIN test_method m ON m.method_id = v.method_id WHERE p.product_id = ?", cs$product_id)
    }
    if (nrow(mv)) {
      out$method_version <- as.list(mv[1, ])
      def <- .lcqc_method_def_con(con, mv$version_id[1])
      out$method_match <- as.logical(.lcqc_record_match(settings, summary$meta$settings_sha256, def$version,
                                                        nrow(def$peaks) > 0))
      #the evaluation the record step would store (Phase 3, 6.5): identification, specification results, flags and
      #the automatic verdict (a draft version can still change: not evaluated, as lcqc_db_record())
      if (nrow(def$specs) && !identical(def$version$status, "draft")) {
        #a specification changed in the dialog (Q11): previewed with the checks and defaults lcqc_db_record() applies
        plan <- if (!is.null(specs)) .lcqc_spec_plan(def, specs, NA_character_, refuse_same = FALSE)
        dd <- def
        if (!is.null(plan)) dd$specs <- plan$applied
        #an edited analysis: its automatic verdict without the edits (PE4; the run is cached per file and version)
        un <- if (is.list(summary$peak_edits)) .lcqc_unedited_for(summary, rd$content, sha, def)
        auto <- .lcqc_unedited_eval(con, un, dd, run_values %||% list(), spec_json = if (!is.null(plan)) plan$sj)
        ev <- .lcqc_eval_compute(con, summary, dd, run_values %||% list(), run_ident = summary$ident %||% bundle$ident,
                                 spec_json = if (!is.null(plan)) plan$sj, automatic = auto)
        out$evaluation <- list(version_id = .lcqc_id(mv$version_id[1]), ident = ev$ident, results = ev$results,
                               flags = ev$flags, auto_verdict = ev$auto_verdict, run_values = ev$run_values,
                               spec_source = if (is.na(ev$spec_json)) "version" else "one_off",
                               applied = dd$specs, changes = if (!is.null(plan)) plan$changes else list(),
                               flag_detail = .lcqc_json_read(ev$flag_detail, simplify = FALSE))
      }
    }
    out
  })
}

#The serial pattern of a product's line: list(pattern, policy, line_id, line).
.lcqc_record_serial_pattern <- function(con, product) {
  line <- if (is.na(product)) NA else .lcqc_q(con, "SELECT line_id FROM product WHERE product_id = ?", product)$line_id
  .lcqc_db_line_pattern(con, if (length(line)) line else NA, "serial")
}

#Create a column inside the record transaction (a serial not yet registered, from the Save dialog).
.lcqc_record_new_column <- function(con, ctx, nc) {
  serial <- .lcqc_clean_text(nc$serial)
  if (is.na(serial)) stop("'new_column' needs a serial number.", call. = FALSE)
  product <- .lcqc_ref_id(con, nc$product, "product", "product_id", keycol = "part_key", entity = "product")
  if (is.na(product)) stop("'new_column' needs a product.", call. = FALSE)
  lot <- .lcqc_ref_id(con, nc$lot, "lot", "lot_id", keycol = "lot_key", entity = "lot")
  pstat <- .lcqc_q(con, "SELECT status FROM product WHERE product_id = ?", product)$status
  if (identical(pstat, "retired")) .lcqc_abort("lcqc_db_rule", "A retired product gets no new columns.", code = "product_retired")
  if (!is.na(lot) && identical(.lcqc_q(con, "SELECT status FROM lot WHERE lot_id = ?", lot)$status, "closed")) {
    .lcqc_abort("lcqc_db_rule", "The lot is closed: reopen it to add columns.", code = "lot_closed")
  }
  packed_on <- if (is.null(nc$packed_on)) NA_character_ else format(as.Date(nc$packed_on), "%Y-%m-%d")
  #the serial pattern of the product's line (1.4): 'refuse' blocks, 'warn' needs the user's confirmation
  pok <- .lcqc_db_pattern_gate(serial, .lcqc_record_serial_pattern(con, product), what = "serial",
                               accept = isFALSE(nc$pattern_ok) || isTRUE(nc$accept_pattern))
  key <- lcqc_key(serial)
  ex <- .lcqc_q(con, "SELECT column_id, serial, created_by, created_at FROM lc_column WHERE serial_key = ?", key)
  if (nrow(ex)) {
    .lcqc_abort("lcqc_db_duplicate", paste0(ex$serial, " already exists (created by ", ex$created_by, " at ", ex$created_at, ")."),
                table = "lc_column", columns = "serial_key", existing = ex)
  }
  .lcqc_x(con, "INSERT INTO lc_column (serial, serial_key, product_id, lot_id, packed_on, packing_station, packed_by,
                                       pattern_ok, notes, created_at, created_by)
                VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
          serial, key, product, lot, packed_on, .lcqc_chr(nc$station), .lcqc_chr(nc$packed_by),
          pok, .lcqc_chr(nc$notes), ctx$at, ctx$login)
  id <- .lcqc_last_id(con)
  .lcqc_db_log(con, ctx, "column", id, "create", to_status = "packed",
               detail = list(serial = serial, product_id = product, lot_id = if (is.na(lot)) NULL else lot,
                             packed_on = if (is.na(packed_on)) NULL else packed_on, source = "save dialog"))
  id
}

#' @title Save an analysis to the database
#'
#' @description Records a complete analysis (\code{.lcqc} file): archives the file and its trace, and stores in one
#' transaction the analysis with its peaks, results, raw-file hashes, trace index, documents, relations and verdict,
#' then recomputes the status of its column.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param file The path of the \code{.lcqc} file (normally a temporary file the app has just written, with
#' \code{header$registry}).
#' @param column The column tested (its \code{column_id} or serial number), or \code{NULL} for an analysis not linked
#' to a column.
#' @param new_column Instead of \code{column}: a column to create in the same transaction, \code{list(serial,
#' product, lot, packed_on, station, packed_by, pattern_ok, notes)} (product and lot as ids or numbers). The serial is
#' checked against the pattern of the product's line: with policy \code{"refuse"} a mismatch is refused, with
#' \code{"warn"} it is refused unless confirmed (\code{pattern_ok = FALSE} or \code{accept_pattern = TRUE}), and is then
#' stored with \code{pattern_ok = 0} (\code{lcqc_db_pattern}, with \code{$policy}).
#' @param purpose \code{"column_test"} (default), \code{"reference"}, \code{"system_check"} or \code{"other"}. Only
#' column tests decide the status of a column.
#' @param method_version The method version used (\code{version_id} or uid), or \code{NULL}.
#' @param instrument The instrument (id, uid or name), or \code{NULL}: choosing an instrument is optional (Q10;
#' \code{\link{lcqc_db_default_instrument}} offers the only one registered), and nothing about it is checked here.
#' @param instrument_source How it was chosen: \code{"metadata"}, \code{"remembered"} or \code{"chosen"}.
#' @param test_mix The test mix (id or uid), or \code{NULL}.
#' @param analyst Who ran the analysis (text), or \code{NULL}.
#' @param verdict \code{"pass"}, \code{"fail"} or \code{NA} (decide later).
#' @param verdict_note An optional note to the verdict.
#' @param retest_of,reprocess_of The analysis this one repeats with a new injection (\emph{retest}) or processes again
#' (\emph{re-processing} of the same injection), as \code{analysis_id} or uid; at most one of them.
#' @param comment An optional comment.
#' @param documents Documents to file with the analysis: a \code{list} of \code{list(file, kind, title)} (kind as in
#' \code{lcqc_db_codes()$document_kind}, default \code{"test_report"}).
#' @param origin \code{"app"} (default), \code{"import"} (an older file imported) or \code{"outbox"} (saved later).
#' @param reasons Reasons for warnings that need one, a named \code{list}: \code{raw_duplicate} (the chromatogram is
#' already saved for another column), \code{blocked_lot} (the column's lot is blocked), \code{test_mix_expired}.
#' @param summary The summary (\code{\link{lcqc_analysis_summary}}) when already computed, else \code{NULL}.
#' @param uid The analysis uid; by default the one in \code{header$registry}, else a new one.
#' @param archived Results of \code{\link{lcqc_archive_put}} done earlier (the app copies in its background process):
#' \code{list(analysis = , trace = , documents = list(...))}, or just the analysis file's result. \code{NULL} copies
#' here.
#' @param batch The batch the analysis was made in (\code{batch_id} or uid of \code{batch_run}), or \code{NULL}.
#' @param group A replicate group whose \code{members} already list this analysis's uid (a batch writes its analyses
#' with their uids first, then the group, F8), or \code{NULL}. The analysis then carries the group's verdict.
#' @param injection_no The injection number within its replicate group or batch (a whole number >= 1), or
#' \code{NULL}.
#' @param run_values The per-run values of the evaluation, a named \code{list}: \code{bp} (the back pressure in the
#' method's \code{bp_unit}, a positive number; \code{NA}: not given) and others; \code{NULL}: none. The unit is
#' always the method's: a \code{bp_unit} given here is refused.
#' @param acks Acknowledgements of flags raised by the evaluation, a named \code{list} flag -> reason (e.g.
#' \code{list("ambiguous:naphthalene" = "checked by hand")}); stored with the evaluation.
#' @param retest_reason With \code{retest_of}, required: why the column was tested again, a code of
#' \code{lcqc_db_codes()$retest_reason} (\code{"instrument_fault"}, \code{"equilibration"},
#' \code{"injection_error"}, \code{"oos_investigation"}, \code{"other"}).
#' @param verdict_reason The reason for a \code{"fail"} against the automatic verdict (an override); required then.
#' A \code{"pass"} against it is refused (Q11): the specification is changed instead
#' (\code{\link{lcqc_db_spec_one_off}}, or \code{specs} here).
#' @param specs The specification set changed in the Save dialog (Q11, design/phase3_certificates_spec.md 6.5), as
#' for \code{\link{lcqc_db_spec_one_off}} (columns left out keep the version's values), applied in the same
#' transaction; \code{NULL}: the version's own. Needs \code{method_version} (\code{"no_version"}) and is refused for
#' a member of a replicate group (\code{"grouped"}).
#' @param spec_reason With \code{specs}, required: the reason (a one-off specification) or the change note (a new
#' specification).
#' @param spec_save With \code{specs}: \code{"one_off"} (default) evaluates this analysis against the set, the method
#' version unchanged (its evaluation stores the set, \code{spec_source = "one_off"}); \code{"version"} first saves
#' the set as a new method version, approved at once by the operator's login, as
#' \code{\link{lcqc_db_spec_save_version}} does (refused for a version that is not the method's approved one,
#' \code{"version_not_current"}, or while a draft of the method is open, \code{"draft_exists"}), and the analysis is
#' linked to it and evaluated against it.
#'
#' @return A \code{list} with \code{analysis_id}, \code{uid}, \code{sha256} (of the file), \code{column_status} (the
#' column's status afterwards, or \code{NA}), \code{attention} (\code{TRUE} when the column's release basis
#' changed), and (LCQC 1.4.0) \code{eval_id}, \code{auto_verdict}, \code{verdict}, \code{verdict_source} and
#' \code{flags} (\code{NA} / empty without an evaluation), \code{flag_detail} (the evaluation's flag detail as JSON
#' text, or \code{NA}), and \code{group_invalidated} (the replicate group
#' invalidated because this analysis re-processes one of its members, or \code{NA}), \code{spec_source}
#' (\code{"version"}, \code{"one_off"}, or \code{NA} without an evaluation), \code{version_id} (the method version
#' linked) and \code{version_no} (of the version saved with \code{spec_save = "version"}, else \code{NA}).
#'
#' @details Refused with a classed condition: the same file already saved as a valid analysis
#' (\code{lcqc_db_duplicate}, with \code{$existing}); the same raw chromatogram saved under another column without
#' \code{reasons$raw_duplicate} (\code{lcqc_db_raw_duplicate}, with \code{$existing}); a shipped, scrapped or void
#' column (\code{lcqc_db_transition}, \code{$code} \code{"column_shipped"} or \code{"column_closed"}; with
#' \code{origin = "import"} a shipped column is accepted, and also when \code{retest_of} / \code{reprocess_of} points to
#' an analysis of a shipped column, whose deciding analysis it would change); a blocked lot or
#' an expired test mix without a reason (\code{lcqc_db_reason_needed}, \code{$code} \code{"blocked_lot"} /
#' \code{"test_mix_expired"}). A file whose analysis was invalidated can be saved again. Files are copied into the
#' archive before the transaction; the transaction is short.
#'
#' The analysis keeps the time it was saved (\code{header$saved_at}, in UTC), which decides which analysis counts for
#' its column (with relations first); \code{created_at} is the time it was recorded. Every change is logged in the
#' hash-chained history, and the record hash (\code{record_sha256}, record manifest version 2) is computed.
#'
#' \strong{Evaluation} (LCQC 1.4.0, design/phase3_certificates_spec.md 2.3): when \code{method_version} is an approved
#' (or retired) version with specifications, the named peaks are identified in the final peak table
#' (\code{\link{lcqc_identify_peaks}}), the specifications evaluated (\code{\link{lcqc_spec_eval}}, with
#' \code{run_values} and the method's \code{bp_unit}) and the evaluation stored in the same transaction (cause
#' \code{"record"}), with its flags (\code{ident_mismatch} when the run's identification in the results bundle
#' differs; \code{peak_edit}, \code{peaks_excluded} and \code{peaks_excluded_unclaimed} for manual peak edits and
#' exclusions, see \code{\link{lcqc_flags}}) and \code{acks}. An analysis with manual peak edits is also processed
#' again without them (\code{\link{lcqc_process}}) and evaluated against the same specifications: the evaluation's
#' \code{flag_detail} keeps that automatic verdict (or why it is not available, e.g. \code{"deconvolution"}) next to
#' the edited one. With "always a second person" on (\code{cert_four_eyes}), an acknowledgement of \code{peak_edit}
#' when the edits turned a fail into a pass is refused from a login that made them (\code{lcqc_db_rule}, code
#' \code{"four_eyes_edit"}). The analysis keeps \code{n_peaks_edited}, \code{n_peaks_excluded} and
#' \code{peak_edits_sha256} (record manifest version 2). The verdict is then the automatic one: \code{verdict = NA} takes it (pass or fail; an
#' \code{"incomplete"} evaluation leaves the verdict undecided), the same verdict is \code{"auto"}, a \code{"fail"}
#' against it is an override and needs \code{verdict_reason} (\code{lcqc_db_reason_needed}, code
#' \code{"verdict_override"}), and a \code{"pass"} against it is refused (\code{lcqc_db_rule}, code
#' \code{"override_pass"}: change the specification, \code{\link{lcqc_db_spec_one_off}}). Without
#' specifications a verdict given is \code{"manual"}. A member of a replicate group carries the group's verdict
#' (\code{"group"}; a verdict given is refused). The method match is \code{\link{lcqc_method_match}} (without the
#' peak-number fields when the version has named peaks). A retest needs \code{retest_reason}
#' (\code{lcqc_db_reason_needed}, code \code{"retest_reason"}).
#'
#' @seealso \code{\link{lcqc_db_record_check}}, \code{\link{lcqc_db_set_verdict}}, \code{\link{lcqc_db_analyses}},
#' \code{\link{lcqc_db_evaluate}}
#' @export
lcqc_db_record <- function(db, file, column = NULL, new_column = NULL, purpose = "column_test", method_version = NULL,
                           instrument = NULL, instrument_source = NULL, test_mix = NULL, analyst = NULL, verdict = NA,
                           verdict_note = NULL, retest_of = NULL, reprocess_of = NULL, comment = NULL,
                           documents = list(), origin = "app", reasons = list(), summary = NULL, uid = NULL,
                           archived = NULL, batch = NULL, group = NULL, injection_no = NULL, run_values = NULL,
                           acks = NULL, retest_reason = NULL, verdict_reason = NULL, specs = NULL,
                           spec_reason = NULL, spec_save = c("one_off", "version")) {
  tx <- .lcqc_record_prep(db = db, file = file, column = column, new_column = new_column, purpose = purpose,
                          method_version = method_version, instrument = instrument, instrument_source = instrument_source,
                          test_mix = test_mix, analyst = analyst, verdict = verdict, verdict_note = verdict_note,
                          retest_of = retest_of, reprocess_of = reprocess_of, comment = comment, documents = documents,
                          origin = origin, reasons = reasons, summary = summary, uid = uid, archived = archived,
                          batch = batch, group = group, injection_no = injection_no, run_values = run_values,
                          acks = acks, retest_reason = retest_reason, verdict_reason = verdict_reason, specs = specs,
                          spec_reason = spec_reason, spec_save = spec_save)
  lcqc_db_write(db, tx, reason = attr(tx, "reason"))
}

#The two parts of lcqc_db_record() (WP3: a batch writes the analyses of one column in one transaction, 4.4): this
#function checks the arguments, reads and summarises the file and copies it into the archive (outside any
#transaction), and returns the write as a function(con, ctx) to run inside a write transaction (attribute "reason":
#the reason text of the event). extra_flags: flags raised outside the evaluation (a batch row's plan and run flags,
#4.3) added to the evaluation's flags, so that they can be acknowledged with it and are carried by later evaluations.
.lcqc_record_prep <- function(db, file, column = NULL, new_column = NULL, purpose = "column_test", method_version = NULL,
                              instrument = NULL, instrument_source = NULL, test_mix = NULL, analyst = NULL, verdict = NA,
                              verdict_note = NULL, retest_of = NULL, reprocess_of = NULL, comment = NULL,
                              documents = list(), origin = "app", reasons = list(), summary = NULL, uid = NULL,
                              archived = NULL, batch = NULL, group = NULL, injection_no = NULL, run_values = NULL,
                              acks = NULL, retest_reason = NULL, verdict_reason = NULL, specs = NULL,
                              spec_reason = NULL, spec_save = c("one_off", "version"), extra_flags = character()) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (isTRUE(db$readonly)) .lcqc_db_abort_readonly(db)
  #a specification changed in the Save dialog (Q11, 6.5): applied in the same transaction
  spec_save <- match.arg(spec_save)
  if (!is.null(specs)) {
    if (spec_save == "one_off") {
      .lcqc_need_reason(spec_reason, "one_off", "A one-off specification needs a reason.")
    } else {
      .lcqc_need_reason(spec_reason, "spec_version",
                        "Saving a new specification needs a reason (it becomes the change note).")
    }
    spec_reason <- .lcqc_clean_text(spec_reason)
    if (!is.null(group)) {
      .lcqc_abort("lcqc_db_rule", "A member of a replicate group is evaluated with its group: change the group's specification.",
                  code = "grouped")
    }
  } else if (!.lcqc_blank(spec_reason)) {
    stop("'spec_reason' goes with 'specs'.", call. = FALSE)
  }
  codes <- lcqc_db_codes()
  purpose <- match.arg(purpose, codes$purpose)
  origin <- match.arg(origin, codes$origin)
  if (!is.null(verdict) && length(verdict) && !is.na(verdict)) verdict <- match.arg(verdict, codes$verdict) else verdict <- NA_character_
  if (!is.null(instrument_source) && !is.na(instrument_source)) instrument_source <- match.arg(instrument_source, codes$instrument_source)
  if (!is.null(retest_of) && !is.null(reprocess_of)) stop("An analysis is either a retest or a re-processing, not both.", call. = FALSE)
  if (!is.null(column) && !is.null(new_column)) stop("Give either 'column' or 'new_column'.", call. = FALSE)
  #a retest says why (Phase 3, R28)
  if (!is.null(retest_of)) {
    .lcqc_need_reason(retest_reason, "retest_reason", paste0("A retest needs a retest reason (",
                                                             paste(codes$retest_reason, collapse = ", "), ")."))
    retest_reason <- .lcqc_db_code(retest_reason, codes$retest_reason, "retest reason")
  } else if (!.lcqc_blank(retest_reason)) {
    stop("'retest_reason' goes with 'retest_of'.", call. = FALSE)
  } else {
    retest_reason <- NA_character_
  }
  if (!is.null(injection_no)) {
    inj <- suppressWarnings(as.numeric(injection_no[1]))
    if (is.na(inj) || inj < 1 || inj != round(inj)) stop("'injection_no' must be a whole number >= 1.", call. = FALSE)
    injection_no <- as.integer(inj)
  } else {
    injection_no <- NA_integer_
  }
  acks <- .lcqc_acks_in(acks)
  #the same rules as lcqc_db_amend_run_values(): no bp_unit (the method's), bp a positive number (review of WP1)
  run_values <- .lcqc_run_values_in(run_values, na_ok = TRUE)

  #before the transaction: read, summarise, archive
  rd <- .lcqc_read_for_record(file, summary)
  sm <- rd$summary
  meta <- sm$meta
  if (!is.null(archived) && !is.null(archived$sha256)) archived <- list(analysis = archived)
  put <- archived$analysis
  sha <- lcqc_sha256(path = file)
  if (is.null(put)) {
    put <- lcqc_archive_put(db, file, "analysis", original_name = basename(file))
  } else if (!identical(put$sha256, sha)) {
    stop("'archived$analysis' does not belong to this file.", call. = FALSE)
  }
  put$kind <- put$kind %||% "analysis"
  tput <- archived$trace
  if (is.null(tput) && !is.null(sm$trace) && sm$trace$n > 0) {
    tf <- tempfile(fileext = ".trace")
    on.exit(unlink(tf), add = TRUE)
    lcqc_trace_write(sm$trace, tf)
    tput <- lcqc_archive_put(db, tf, "trace", original_name = NA_character_)
  }
  if (!is.null(tput)) tput$kind <- "trace"
  docs <- lapply(seq_along(documents), function(i) {
    d <- documents[[i]]
    if (is.character(d)) d <- list(file = d)
    kind <- match.arg(d$kind %||% "test_report", codes$document_kind)
    dp <- archived$documents[[i]] %||% lcqc_archive_put(db, d$file, "document", original_name = basename(d$file))
    dp$kind <- "document"
    list(put = dp, kind = kind, title = d$title %||% basename(d$file %||% dp$original_name %||% ""))
  })
  raw_sha <- sm$raw_files$sha256[sm$raw_files$role %in% "chromatogram"]
  reason_txt <- .lcqc_reason_text(reasons)
  extra_flags <- unique(as.character(extra_flags[!is.na(extra_flags)]))
  #an edited analysis (PE4): processed again without its edits for the automatic verdict, outside the transaction
  unedited <- if (is.list(sm$peak_edits) && !is.null(method_version)) {
    .lcqc_unedited_for(sm, rd$content, sha, tryCatch(lcqc_db_method_definition(db, method_version),
                                                     error = function(e) NULL))
  }

  tx <- function(con, ctx) {
    col <- if (!is.null(new_column)) .lcqc_record_new_column(con, ctx, new_column) else .lcqc_column_id(con, column)
    attention_note <- NULL
    if (!is.na(col)) {
      cs <- .lcqc_column_state(con, col)
      #an imported older analysis is history of the column, not a new test: a shipped column accepts it
      if (cs$status == "shipped" && origin != "import") {
        .lcqc_abort("lcqc_db_transition", paste0(cs$serial, " is shipped: mark it returned before saving a new analysis."),
                    code = "column_shipped", serial = cs$serial)
      }
      if (cs$status %in% c("scrapped", "void")) {
        .lcqc_abort("lcqc_db_transition", paste0(cs$serial, " is ", cs$status, ": no analyses can be saved for it."),
                    code = "column_closed", serial = cs$serial)
      }
      if ((identical(cs$lot_status, "blocked") || identical(cs$parent_status, "blocked")) && .lcqc_blank(reasons$blocked_lot)) {
        .lcqc_abort("lcqc_db_reason_needed", paste0("The lot ", cs$lot_number, " is blocked: give a reason to save this analysis."),
                    code = "blocked_lot")
      }
    }
    #the same file
    dup <- .lcqc_q(con, "SELECT a.analysis_id, a.uid, c.serial, a.verdict, a.saved_at FROM analysis a
                          LEFT JOIN lc_column c ON c.column_id = a.column_id
                         WHERE a.file_sha256 = ? AND a.invalidated_at IS NULL", sha)
    if (nrow(dup)) {
      dup$a_number <- .lcqc_a_number(dup$analysis_id)
      .lcqc_abort("lcqc_db_duplicate", paste0("Already saved as ", dup$a_number[1],
                                             if (!is.na(dup$serial[1])) paste0(" (", dup$serial[1], ")"), "."),
                  table = "analysis", columns = "file_sha256", existing = dup)
    }
    #the same raw chromatogram under another column
    raw <- .lcqc_raw_matches(con, raw_sha)
    other <- raw[!is.na(raw$column_id) & !is.na(col) & raw$column_id != col, , drop = FALSE]
    if (nrow(other) && .lcqc_blank(reasons$raw_duplicate)) {
      other$a_number <- .lcqc_a_number(other$analysis_id)
      .lcqc_abort("lcqc_db_raw_duplicate", paste0("This chromatogram is already saved for ", other$serial[1], " (",
                                                 other$a_number[1], "): give a reason to save it for this column too."),
                  existing = other)
    }
    mv <- .lcqc_ref_id(con, method_version, "method_version", "version_id", entity = "method version")
    match <- NA_integer_
    mname <- meta$method_name
    ev <- NULL
    def <- NULL
    sp <- NULL
    if (!is.null(specs)) {
      sp <- .lcqc_record_spec_con(con, ctx, mv, specs, spec_save, spec_reason, basename(file))
      mv <- sp$version_id
    }
    if (!is.na(mv)) {
      def <- .lcqc_method_def_con(con, mv)
      if (!is.null(sp) && !is.na(sp$sj)) def$specs <- .lcqc_spec_set_apply(def$specs, sp$sj)
      v <- def$version
      match <- .lcqc_record_match(rd$bundle$settings %||% rd$content$settings, meta$settings_sha256, v,
                                  nrow(def$peaks) > 0)
      if (is.na(mname)) mname <- paste0(v$method_name, " v", v$version_no)
      #the evaluation of 2.3, from the final peak table (a draft version can still change: not evaluated)
      if (nrow(def$specs) && !identical(v$status, "draft")) {
        auto <- .lcqc_unedited_eval(con, unedited, def, run_values %||% list(), spec_json = if (!is.null(sp)) sp$sj)
        ev <- .lcqc_eval_compute(con, sm, def, run_values %||% list(), run_ident = sm$ident %||% rd$bundle$ident,
                                 spec_json = if (!is.null(sp)) sp$sj, automatic = auto)
      }
    }
    if (!is.null(ev) && length(extra_flags)) ev$flags <- unique(c(ev$flags, extra_flags))
    if (length(acks)) .lcqc_acks_check(acks, if (is.null(ev)) character() else ev$flags)
    #four-eyes of manual peak edits that turned a fail into a pass (PE Q5)
    if ("peak_edit" %in% names(acks)) .lcqc_four_eyes_edit_check(con, ev$flag_detail, ctx$login)
    #the batch and the replicate group (a group lists its members' uids before they are written, F8)
    bid <- .lcqc_ref_id(con, batch, "batch_run", "batch_id", entity = "batch")
    gid <- if (is.null(group)) NA_integer_ else .lcqc_group_ref(con, group)
    grp <- NULL
    if (!is.na(gid)) {
      grp <- .lcqc_valid_group(con, gid)
      if (is.null(grp)) .lcqc_abort("lcqc_db_rule", "The replicate group is invalidated.", code = "invalidated")
      if (!.lcqc_same(grp$column_id, col) || !.lcqc_same(grp$method_version_id, mv)) {
        .lcqc_abort("lcqc_db_rule", "A replicate group holds injections of its own column and method version.",
                    code = "group_column")
      }
      if (!is.na(verdict)) {
        .lcqc_abort("lcqc_db_rule", "A member of a replicate group carries the group's verdict.", code = "grouped")
      }
    }
    #the verdict and where it comes from (1.3)
    auto <- if (is.null(ev)) NA_character_ else ev$auto_verdict
    vsrc <- NA_character_
    if (!is.null(grp)) {
      verdict <- grp$verdict
      vsrc <- "group"
    } else if (!is.null(ev)) {
      autov <- if (auto %in% c("pass", "fail")) auto else NA_character_
      if (is.na(verdict) || identical(verdict, autov)) {
        verdict <- autov
        vsrc <- "auto"
      } else {
        #only a rejection is set by hand against the evaluation (Q11): a fail is passed by changing the specification
        .lcqc_override_pass_refuse(verdict, auto)
        .lcqc_need_reason(verdict_reason, "verdict_override",
                          paste0("The verdict differs from the automatic one (", auto, "): give a reason."))
        vsrc <- "override"
      }
    } else if (!is.na(verdict)) {
      vsrc <- "manual"
    }
    ins <- .lcqc_ref_id(con, instrument, "instrument", "instrument_id", namecol = "name", entity = "instrument")
    tm <- .lcqc_ref_id(con, test_mix, "test_mix", "test_mix_id", entity = "test mix")
    if (!is.na(tm)) {
      exp <- .lcqc_q(con, "SELECT expires_on FROM test_mix WHERE test_mix_id = ?", tm)$expires_on
      if (!is.na(exp) && exp < format(Sys.Date(), "%Y-%m-%d") && .lcqc_blank(reasons$test_mix_expired)) {
        .lcqc_abort("lcqc_db_reason_needed", paste0("The test mix expired on ", exp, ": give a reason to use it."),
                    code = "test_mix_expired")
      }
    }
    rt_of <- .lcqc_analysis_ref(con, retest_of)
    rp_of <- .lcqc_analysis_ref(con, reprocess_of)
    #re-processing a member of the group this analysis joins would leave the group with a superseded member
    if (!is.na(rp_of) && !is.null(grp) &&
        .lcqc_same(.lcqc_q(con, "SELECT group_id FROM analysis WHERE analysis_id = ?", rp_of)$group_id, gid)) {
      .lcqc_abort("lcqc_db_rule", paste0(.lcqc_a_number(rp_of), " is a member of replicate group ", .lcqc_g_number(gid),
                                         ": its re-processing cannot join the same group."), code = "grouped",
                  group_id = gid)
    }
    #a relation to an analysis on another column can change that column's deciding analysis: a shipped one is refused
    #as for the column itself (an imported older analysis is not: it never changes a tested column's status)
    rel_cols <- setdiff(.lcqc_related_columns(con, c(rt_of, rp_of)), col)
    if (origin != "import") {
      for (rc_id in rel_cols) {
        rs <- .lcqc_column_state(con, rc_id)
        if (identical(rs$status, "shipped")) {
          .lcqc_abort("lcqc_db_transition", paste0("The analysis repeated here belongs to ", rs$serial, ", which is ",
                                                   "shipped: mark it returned before saving a new analysis."),
                      code = "column_shipped", serial = rs$serial)
        }
      }
    }
    #archive rows (append-only)
    .lcqc_archive_row(con, ctx, put)
    .lcqc_archive_row(con, ctx, tput)
    for (d in docs) .lcqc_archive_row(con, ctx, d$put)
    #the analysis
    a_uid <- tolower(uid %||% meta$analysis_uid %||% NA_character_)
    if (is.na(a_uid) || !grepl("^[0-9a-f]{32}$", a_uid) ||
        nrow(.lcqc_q(con, "SELECT 1 FROM analysis WHERE uid = ?", a_uid))) a_uid <- .lcqc_uid(con)
    if (!is.null(grp)) {
      mem <- tryCatch(as.character(unlist(jsonlite::fromJSON(grp$members))), error = function(e) character())
      if (!(a_uid %in% mem)) {
        .lcqc_abort("lcqc_db_rule", paste0("Replicate group ", .lcqc_g_number(gid), " does not list this analysis."),
                    code = "group_member")
      }
    }
    saved_at <- meta$saved_at
    if (is.na(saved_at)) saved_at <- ctx$at
    .lcqc_x(con, "INSERT INTO analysis (uid, file_sha256, column_id, purpose, method_version_id, method_name,
                    settings_sha256, method_match, instrument_id, instrument_source, test_mix_id, analyst, sample_name,
                    sample_id, injected_at, injected_tz_known, injected_at_raw, saved_at, saved_by, saved_on,
                    lcqc_version, r_version, format_version, results_status, report_fields, origin, verdict,
                    verdict_by, verdict_at, verdict_note, retest_of, reprocess_of, comment, record_sha256,
                    created_at, created_by, batch_id, group_id, injection_no, auto_verdict, verdict_source,
                    retest_reason, n_peaks_edited, n_peaks_excluded, peak_edits_sha256, manifest_version)
                  VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?,
                          ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 2)",
            a_uid, sha, col, purpose, mv, .lcqc_chr(mname), meta$settings_sha256, match, ins,
            .lcqc_chr(instrument_source), tm, .lcqc_chr(.lcqc_clean_text(analyst)), .lcqc_chr(meta$sample_name),
            .lcqc_chr(meta$sample_id), .lcqc_chr(meta$injected_at), .lcqc_int(meta$injected_tz_known),
            .lcqc_chr(meta$injected_at_raw), saved_at, .lcqc_chr(meta$saved_by), .lcqc_chr(meta$saved_on),
            .lcqc_chr(meta$lcqc_version) %|na|% "unknown", .lcqc_chr(meta$r_version),
            .lcqc_int(meta$format_version) %|na|% 1L, meta$results_status, .lcqc_chr(meta$report_fields), origin,
            verdict, if (is.na(verdict)) NA_character_ else ctx$login, if (is.na(verdict)) NA_character_ else ctx$at,
            .lcqc_chr(verdict_note), rt_of, rp_of, .lcqc_chr(comment), strrep("0", 64), ctx$at, ctx$login,
            bid, gid, injection_no, auto, vsrc, retest_reason, .lcqc_int(meta$n_peaks_edited %|na|% 0L),
            .lcqc_int(meta$n_peaks_excluded %|na|% 0L), .lcqc_chr(meta$peak_edits_sha256))
    id <- .lcqc_last_id(con)
    #peaks, results, raw files, trace
    pk <- sm$peaks
    if (nrow(pk)) {
      DBI::dbExecute(con, "INSERT INTO analysis_peak (analysis_id, peak_no, peak_name, rt, rt_start, rt_end, height,
                           area, area_pct) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
                     params = list(rep(id, nrow(pk)), pk$peak_no, as.character(pk$peak_name), pk$rt, pk$rt_start,
                                   pk$rt_end, pk$height, pk$area, pk$area_pct))
    }
    rs <- sm$results
    if (nrow(rs)) {
      DBI::dbExecute(con, "INSERT INTO analysis_result (analysis_id, metric, peak_no, peak2_no, value, value_text)
                           VALUES (?, ?, ?, ?, ?, ?)",
                     params = list(rep(id, nrow(rs)), rs$metric, rs$peak_no, rs$peak2_no, rs$value,
                                   as.character(rs$value_text)))
    }
    rf <- sm$raw_files
    if (nrow(rf)) {
      DBI::dbExecute(con, "INSERT INTO analysis_raw_file (analysis_id, seq, role, file_name, size_bytes, md5, sha256)
                           VALUES (?, ?, ?, ?, ?, ?, ?)",
                     params = list(rep(id, nrow(rf)), rf$seq, rf$role, rf$file_name, rf$size_bytes,
                                   ifelse(is.na(rf$md5), "", rf$md5), rf$sha256))
    }
    if (!is.null(tput)) {
      .lcqc_x(con, "INSERT INTO analysis_trace (analysis_id, kind, n, trace_sha256, signal_unit) VALUES (?, ?, ?, ?, ?)",
              id, sm$trace$kind, as.integer(sm$trace$n), tput$sha256, .lcqc_chr(sm$trace$signal_unit))
    }
    #documents
    doc_ids <- integer()
    for (d in docs) {
      .lcqc_x(con, "INSERT INTO document (kind, file_sha256, title, analysis_id, column_id, lot_id, product_id, issued_at,
                                          issued_by, lcqc_version) VALUES (?, ?, ?, ?, ?, NULL, NULL, ?, ?, ?)",
              d$kind, d$put$sha256, .lcqc_chr(d$title), id, col, ctx$at, ctx$login, .lcqc_chr(ctx$lcqc_version))
      did <- .lcqc_last_id(con)
      doc_ids <- c(doc_ids, did)
      .lcqc_db_log(con, ctx, "document", did, "create", analysis_id = id,
                   detail = list(kind = d$kind, file_sha256 = d$put$sha256, title = .lcqc_chr(d$title)))
    }
    #the evaluation (cause 'record'), then the analysis points to it
    ins <- NULL
    if (!is.null(ev)) {
      ins <- .lcqc_eval_insert(con, ctx, list(analysis_id = id), mv, ev, "record",
                               reason = if (!is.null(sp)) spec_reason, acks = acks)
      .lcqc_x(con, "UPDATE analysis SET eval_id = ? WHERE analysis_id = ?", ins$eval_id, id)
    }
    #the group rule (1.3, WP1 follow-up): re-processing a member of a valid replicate group supersedes it, so the group
    #is invalidated in the same transaction
    g_sup <- .lcqc_group_superseded_con(con, ctx, rp_of, id, reason_txt)
    rh <- .lcqc_db_record_rehash(con, ctx, id)
    .lcqc_db_log(con, ctx, "analysis", id, "create", analysis_id = id, reason = reason_txt,
                 detail = list(uid = a_uid, file_sha256 = sha, column_id = if (is.na(col)) NULL else col,
                               purpose = purpose, origin = origin, verdict = if (is.na(verdict)) NULL else verdict,
                               method_version_id = if (is.na(mv)) NULL else mv, method_match = if (is.na(match)) NULL else match,
                               retest_of = if (is.na(rt_of)) NULL else rt_of, reprocess_of = if (is.na(rp_of)) NULL else rp_of,
                               results_status = meta$results_status, saved_at = saved_at,
                               raw_duplicate_of = if (nrow(other)) as.list(other$analysis_id) else NULL,
                               documents = if (length(doc_ids)) as.list(doc_ids) else NULL,
                               retest_reason = if (is.na(retest_reason)) NULL else retest_reason,
                               batch_id = if (is.na(bid)) NULL else bid, group_id = if (is.na(gid)) NULL else gid,
                               injection_no = if (is.na(injection_no)) NULL else injection_no,
                               eval_id = ins$eval_id, auto_verdict = if (is.na(auto)) NULL else auto,
                               verdict_source = if (is.na(vsrc)) NULL else vsrc,
                               verdict_reason = if (identical(vsrc, "override")) .lcqc_chr(verdict_reason),
                               flags = if (!is.null(ev)) as.list(ev$flags), acks = if (length(acks)) acks,
                               run_values = if (!is.null(ev) && length(ev$run_values)) ev$run_values,
                               group_invalidated = if (!is.na(g_sup)) g_sup,
                               spec_source = if (!is.null(ev)) (if (is.na(ev$spec_json)) "version" else "one_off"),
                               spec_changes = if (!is.null(sp) && length(sp$changes)) sp$changes,
                               spec_reason = if (!is.null(sp)) spec_reason,
                               saved_version_id = if (!is.null(sp) && isTRUE(sp$saved)) sp$version_id,
                               record_sha256 = list(rh$old, rh$new)))
    rc <- if (!is.na(col)) .lcqc_db_column_recompute(con, ctx, col, id) else NULL
    rel <- lapply(rel_cols, function(cl) .lcqc_db_column_recompute(con, ctx, cl, id))
    list(analysis_id = id, uid = a_uid, sha256 = sha, column_status = if (is.null(rc)) NA_character_ else rc$status,
         attention = isTRUE(rc$attention) || any(vapply(rel, function(x) isTRUE(x$attention), logical(1))),
         eval_id = if (is.null(ins)) NA_integer_ else ins$eval_id, auto_verdict = auto, verdict = verdict,
         verdict_source = vsrc, flags = if (is.null(ev)) character() else ev$flags, group_invalidated = g_sup,
         flag_detail = if (is.null(ev)) NA_character_ else ev$flag_detail,
         spec_source = if (is.null(ev)) NA_character_ else if (is.na(ev$spec_json)) "version" else "one_off",
         version_id = if (is.na(mv)) NA_real_ else mv,
         version_no = if (!is.null(sp) && isTRUE(sp$saved)) sp$version_no else NA_integer_)
  }
  attr(tx, "reason") <- reason_txt
  tx
}

#x %|na|% y: y when x is NA or NULL.
`%|na|%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Changes to a recorded analysis (1.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The analysis row as it is inside the transaction.
.lcqc_analysis_row <- function(con, id) {
  r <- .lcqc_q(con, "SELECT * FROM analysis WHERE analysis_id = ?", .lcqc_id(id))
  if (!nrow(r)) .lcqc_abort("lcqc_db_not_found", paste0("Analysis ", id, " does not exist."), entity = "analysis", id = id)
  r
}

#Common end of a change: record hash, event, status of the column(s). Returns the result list.
.lcqc_analysis_changed <- function(con, ctx, id, action, detail, reason, columns) {
  rh <- .lcqc_db_record_rehash(con, ctx, id)
  detail$record_sha256 <- list(rh$old, rh$new)
  .lcqc_db_log(con, ctx, "analysis", id, action, analysis_id = id, reason = .lcqc_chr(reason), detail = detail)
  columns <- unique(columns[!is.na(columns)])
  st <- lapply(columns, function(cl) .lcqc_db_column_recompute(con, ctx, cl, id))
  rv <- .lcqc_q(con, "SELECT a.row_version, c.status FROM analysis a LEFT JOIN lc_column c ON c.column_id = a.column_id
                       WHERE a.analysis_id = ?", id)
  list(analysis_id = id, row_version = rv$row_version, column_status = rv$status,
       attention = any(vapply(st, function(s) isTRUE(s$attention), logical(1))))
}

#' @title Change a recorded analysis
#'
#' @description Set or change the verdict of an analysis, invalidate it, link it to (another) column, or correct its
#' relation to an earlier analysis. Each change is one transaction that re-checks the current values, logs the change
#' with old and new values (and the reason), recomputes the record hash and the status of the column(s) concerned.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param id The analysis (\code{analysis_id} or uid).
#' @param verdict \code{"pass"}, \code{"fail"}, or \code{NA} (undecided again).
#' @param reason The reason for the change. Required to change a verdict that was already set, to invalidate, to
#' re-link an analysis that is linked, and to correct a relation (\code{lcqc_db_reason_needed} otherwise).
#' @param row_version The \code{row_version} the change was based on (as shown); a different current value raises
#' \code{lcqc_db_conflict} (another computer changed it). \code{NULL} skips this check.
#' @param column The column to link to (id or serial number), or \code{NULL} to unlink.
#' @param retest_of,reprocess_of The corrected relation (an analysis id or uid each, at most one; both \code{NULL}
#' removes the relation).
#'
#' @return Invisibly, a \code{list} with \code{analysis_id}, \code{row_version} (new), \code{column_status} (of the
#' analysis's column afterwards) and \code{attention} (\code{TRUE} when a shipped or returned column's release basis
#' changed: it is then on the Attention list). \code{lcqc_db_invalidate()} adds \code{group_invalidated} (the
#' replicate group invalidated with it, or \code{NA}) and \code{certificates} (the numbers of issued certificates
#' this analysis is the basis of: they now need review).
#'
#' @details An invalidated analysis stays visible but no longer counts (status, trends, overlays); its file may be
#' saved again. Invalidation cannot be undone and no further change is accepted on an invalidated analysis. A column
#' that is scrapped or void cannot receive an analysis. When a change removes the passing test of a shipped or
#' returned column, the column is flagged for attention (see \code{.lcqc_db_column_recompute}).
#'
#' From LCQC 1.4.0 (design/phase3_certificates_spec.md 1.3, 2.4): \code{lcqc_db_set_verdict()} records where the
#' verdict comes from (\code{verdict_source}): \code{"auto"} when it is the automatic verdict of the current
#' evaluation, \code{"override"} when it is set against it (a reason is then always needed, code
#' \code{"verdict_override"}), \code{"manual"} for an analysis without an evaluation (a manual \code{"pass"} follows
#' the automatic verdict of a later evaluation that does not confirm it, \code{\link{lcqc_db_evaluate}}). Only a
#' \code{"fail"} can be set
#' against the automatic verdict: a \code{"pass"} against a fail or an incomplete evaluation is refused
#' (\code{lcqc_db_rule}, code \code{"override_pass"}; Q11: the specification is changed instead,
#' \code{\link{lcqc_db_spec_one_off}}). The verdict of a member of a
#' valid replicate group is changed only through the group (\code{\link{lcqc_db_group_set_verdict}}; refused with
#' code \code{"grouped"}). Invalidating a member of a valid replicate group invalidates the group in the same
#' transaction (reason "member A-000412 invalidated: ..."); the other members go back to their own automatic
#' verdicts and the column's status is recomputed. A member of a valid replicate group cannot be linked to another
#' column (or unlinked) while the group is valid (code \code{"grouped"}). A relation that makes an analysis the
#' re-processing of a member of a valid replicate group (here or in \code{\link{lcqc_db_record}}) supersedes that
#' member, so the group is invalidated in the same transaction (reason "member A-000412 superseded by re-processing
#' A-000415: ..."), as for an invalidated member; \code{lcqc_db_set_relation()} then returns
#' \code{group_invalidated}. The other way round, an analysis whose re-processing is unlinked from it, pointed to
#' another analysis or invalidated is current again: a valid replicate group of its column and method version that
#' does not hold it no longer holds every current injection (no selection of injections), so it is invalidated in the
#' same transaction (reason "A-000412 current again (re-processing A-000415 unlinked): ...");
#' \code{lcqc_db_set_relation()} and \code{lcqc_db_invalidate()} return those groups as
#' \code{groups_invalidated_current} (\code{integer(0)}: none).
#'
#' @name lcqc_db_analysis_change
#' @seealso \code{\link{lcqc_db_record}}
#' @export
lcqc_db_set_verdict <- function(db, id, verdict, reason = NULL, row_version = NULL) {
  .lcqc_need_db()
  if (is.null(verdict) || !length(verdict) || is.na(verdict)) verdict <- NA_character_ else
    verdict <- match.arg(verdict, lcqc_db_codes()$verdict)
  out <- lcqc_db_write(db, function(con, ctx) {
    aid <- .lcqc_analysis_ref(con, id)
    a <- .lcqc_analysis_row(con, aid)
    if (!is.na(a$invalidated_at)) .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: its verdict cannot change.", code = "invalidated")
    .lcqc_check_row_version(con, "analysis", "analysis_id", aid, row_version)
    #a member of a valid replicate group carries the group's verdict (2.4)
    g <- .lcqc_valid_group(con, a$group_id)
    if (!is.null(g)) {
      .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id),
                                         ": change the group's verdict."), code = "grouped", group_id = g$group_id)
    }
    if (identical(a$verdict, verdict) || (is.na(a$verdict) && is.na(verdict))) {
      return(list(analysis_id = aid, row_version = a$row_version, column_status = NA_character_, attention = FALSE))
    }
    if (!is.na(a$verdict)) .lcqc_need_reason(reason, "verdict_change", "Changing a verdict needs a reason.")
    #where the verdict comes from (1.3): the automatic verdict of the current evaluation, set by hand without one, or
    #an override against it (with a reason)
    autov <- if (isTRUE(a$auto_verdict %in% c("pass", "fail"))) a$auto_verdict else NA_character_
    src <- if (is.na(a$auto_verdict)) (if (is.na(verdict)) NA_character_ else "manual")
           else if (.lcqc_same(verdict, autov)) "auto" else "override"
    if (identical(src, "override")) {
      #only a rejection is set by hand against the evaluation (Q11): a fail is passed by changing the specification
      .lcqc_override_pass_refuse(verdict, a$auto_verdict)
      .lcqc_need_reason(reason, "verdict_override", paste0("The verdict differs from the automatic one (",
                                                           a$auto_verdict, "): give a reason."))
    }
    .lcqc_x(con, "UPDATE analysis SET verdict = ?, verdict_source = ?, verdict_by = ?, verdict_at = ?,
                  manifest_version = 2, updated_at = ?, updated_by = ?, row_version = row_version + 1
                  WHERE analysis_id = ?",
            verdict, src, if (is.na(verdict)) NA_character_ else ctx$login,
            if (is.na(verdict)) NA_character_ else ctx$at, ctx$at, ctx$login, aid)
    nn <- function(x) if (is.null(x) || !length(x) || is.na(x)) NULL else x
    .lcqc_analysis_changed(con, ctx, aid, "verdict", list(verdict = list(a$verdict, verdict),
                                                          verdict_source = list(nn(a$verdict_source), nn(src))),
                           reason, a$column_id)
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_analysis_change
#' @export
lcqc_db_invalidate <- function(db, id, reason, row_version = NULL) {
  .lcqc_need_db()
  .lcqc_need_reason(reason, "invalidate", "Invalidating an analysis needs a reason.")
  out <- lcqc_db_write(db, function(con, ctx) {
    aid <- .lcqc_analysis_ref(con, id)
    a <- .lcqc_analysis_row(con, aid)
    if (!is.na(a$invalidated_at)) .lcqc_abort("lcqc_db_rule", "The analysis is already invalidated.", code = "invalidated")
    .lcqc_check_row_version(con, "analysis", "analysis_id", aid, row_version)
    .lcqc_x(con, "UPDATE analysis SET invalidated_at = ?, invalidated_by = ?, invalid_reason = ?, updated_at = ?,
                  updated_by = ?, row_version = row_version + 1 WHERE analysis_id = ?",
            ctx$at, ctx$login, .lcqc_clean_text(reason), ctx$at, ctx$login, aid)
    #the group rule (1.3): invalidating a member invalidates its replicate group; the other members go back to their
    #own automatic verdicts, and the column is recomputed below
    g <- .lcqc_valid_group(con, a$group_id)
    if (!is.null(g)) {
      .lcqc_group_invalidate_con(con, ctx, g$group_id, paste0("member ", .lcqc_a_number(aid), " invalidated: ",
                                                             .lcqc_clean_text(reason)), skip = aid)
    }
    #the analysis it re-processed is current again: a valid group of that column and version without it is
    #invalidated (R4; review of the WP1 follow-up, finding 3)
    g_again <- .lcqc_group_current_again_con(con, ctx, a$reprocess_of, aid, "invalidated", reason)
    #the certificates this analysis is the basis of (5.9): they are to be reviewed (v_certificate_basis)
    certs <- .lcqc_q(con, "SELECT DISTINCT d.number FROM document_link l JOIN document d ON d.document_id = l.document_id
                            WHERE l.entity = 'analysis' AND l.entity_id = ? AND l.role IN ('subject', 'replicate', 'basis')
                              AND d.kind IN ('column_certificate', 'lot_certificate') AND d.status = 'issued'
                            ORDER BY d.number", aid)$number
    res <- .lcqc_analysis_changed(con, ctx, aid, "invalidate",
                                  list(invalidated_at = list(NULL, ctx$at),
                                       group_invalidated = if (!is.null(g)) .lcqc_id(g$group_id),
                                       groups_invalidated_current = if (length(g_again)) as.list(g_again),
                                       certificates = if (length(certs)) as.list(certs)), reason,
                                  c(a$column_id, .lcqc_related_columns(con, c(a$retest_of, a$reprocess_of))))
    res$group_invalidated <- if (is.null(g)) NA_integer_ else .lcqc_id(g$group_id)
    res$groups_invalidated_current <- g_again
    res$certificates <- as.character(certs)
    res
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_analysis_change
#' @export
lcqc_db_link <- function(db, id, column, reason = NULL, row_version = NULL) {
  .lcqc_need_db()
  out <- lcqc_db_write(db, function(con, ctx) {
    aid <- .lcqc_analysis_ref(con, id)
    a <- .lcqc_analysis_row(con, aid)
    if (!is.na(a$invalidated_at)) .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: it cannot be linked.", code = "invalidated")
    .lcqc_check_row_version(con, "analysis", "analysis_id", aid, row_version)
    col <- .lcqc_column_id(con, column)
    if (identical(as.numeric(col), as.numeric(a$column_id)) || (is.na(col) && is.na(a$column_id))) {
      return(list(analysis_id = aid, row_version = a$row_version, column_status = NA_character_, attention = FALSE))
    }
    #a member of a valid replicate group stays on the group's column: the group is frozen on that column and its
    #verdict would otherwise decide another column's status (Phase 3 group rule; review of WP1, finding 2)
    g <- .lcqc_valid_group(con, a$group_id)
    if (!is.null(g)) {
      .lcqc_abort("lcqc_db_rule", paste0("The analysis is in replicate group ", .lcqc_g_number(g$group_id), " of its ",
                                         "column: invalidate the group before linking it to another column."),
                  code = "grouped", group_id = g$group_id)
    }
    if (!is.na(a$column_id)) .lcqc_need_reason(reason, "relink", "Linking an analysis to another column needs a reason.")
    if (!is.na(col)) {
      cs <- .lcqc_column_state(con, col)
      if (cs$status %in% c("scrapped", "void")) {
        .lcqc_abort("lcqc_db_transition", paste0(cs$serial, " is ", cs$status, ": no analyses can be linked to it."),
                    code = "column_closed", serial = cs$serial)
      }
    }
    .lcqc_x(con, "UPDATE analysis SET column_id = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                  WHERE analysis_id = ?", col, ctx$at, ctx$login, aid)
    .lcqc_analysis_changed(con, ctx, aid, "link",
                           list(column_id = list(if (is.na(a$column_id)) NULL else a$column_id, if (is.na(col)) NULL else col)),
                           reason, c(col, a$column_id))
  }, reason = reason)
  invisible(out)
}

#' @rdname lcqc_db_analysis_change
#' @export
lcqc_db_set_relation <- function(db, id, retest_of = NULL, reprocess_of = NULL, reason, row_version = NULL) {
  .lcqc_need_db()
  if (!is.null(retest_of) && !is.null(reprocess_of)) stop("An analysis is either a retest or a re-processing, not both.", call. = FALSE)
  .lcqc_need_reason(reason, "relation", "Correcting a relation needs a reason.")
  out <- lcqc_db_write(db, function(con, ctx) {
    aid <- .lcqc_analysis_ref(con, id)
    a <- .lcqc_analysis_row(con, aid)
    if (!is.na(a$invalidated_at)) .lcqc_abort("lcqc_db_rule", "The analysis is invalidated: its relation cannot change.", code = "invalidated")
    .lcqc_check_row_version(con, "analysis", "analysis_id", aid, row_version)
    rt <- .lcqc_analysis_ref(con, retest_of)
    rp <- .lcqc_analysis_ref(con, reprocess_of)
    if (identical(rt, aid) || identical(rp, aid)) .lcqc_abort("lcqc_db_rule", "An analysis cannot repeat itself.", code = "check")
    .lcqc_x(con, "UPDATE analysis SET retest_of = ?, reprocess_of = ?, updated_at = ?, updated_by = ?,
                  row_version = row_version + 1 WHERE analysis_id = ?", rt, rp, ctx$at, ctx$login, aid)
    #the group rule (1.3, WP1 follow-up): a member of a valid replicate group that becomes re-processed is superseded,
    #so its group is invalidated in the same transaction
    g_sup <- if (!.lcqc_same(rp, a$reprocess_of)) .lcqc_group_superseded_con(con, ctx, rp, aid, reason) else NA_integer_
    #and the other direction: the analysis it re-processed before is current again, outside a group that holds every
    #current injection of its column and version (R4), which is then invalidated too (review of the WP1 follow-up)
    g_again <- if (!is.na(a$reprocess_of) && !.lcqc_same(rp, a$reprocess_of)) {
      .lcqc_group_current_again_con(con, ctx, a$reprocess_of, aid,
                                    if (is.na(rp)) "unlinked" else paste0("now of ", .lcqc_a_number(rp)), reason)
    } else integer()
    nn <- function(x) if (is.na(x)) NULL else x
    res <- .lcqc_analysis_changed(con, ctx, aid, "relation",
                                  list(retest_of = list(nn(a$retest_of), nn(rt)),
                                       reprocess_of = list(nn(a$reprocess_of), nn(rp)), group_invalidated = nn(g_sup),
                                       groups_invalidated_current = if (length(g_again)) as.list(g_again)),
                                  reason, c(a$column_id, .lcqc_related_columns(con, c(a$retest_of, a$reprocess_of, rt, rp))))
    res$group_invalidated <- g_sup
    res$groups_invalidated_current <- g_again
    res
  }, reason = reason)
  invisible(out)
}

#' @title File a document in the database
#'
#' @description Archives a document (a report PDF, a lot or media certificate, a trace report...) and records it for
#' an analysis, a column, a lot and/or a product.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param file The path of the document.
#' @param kind \code{"test_report"}, \code{"lot_coa"}, \code{"media_coa"}, \code{"trace_report"} or \code{"other"}.
#' @param analysis,column,lot,product The primary subject(s) (ids; column by serial number, lot by lot number and
#' product by part number are accepted too); at least one.
#' @param title An optional title (default: the file name).
#' @param links Further subjects: \code{data.frame(entity, entity_id, role)} (entity \code{analysis}, \code{column},
#' \code{lot} or \code{product}; role \code{subject}, \code{replicate} or \code{reference}).
#'
#' @return The \code{document_id}, invisibly.
#'
#' @details The file is copied into the archive first (\code{\link{lcqc_archive_put}}), then the document row, its
#' links and an event are written in one transaction. Documents are never deleted.
#'
#' @export
lcqc_db_add_document <- function(db, file, kind, analysis = NULL, column = NULL, lot = NULL, product = NULL,
                                 title = NULL, links = NULL) {
  .lcqc_need_db()
  codes <- lcqc_db_codes()
  kind <- match.arg(kind, codes$document_kind)
  #(Phase 3: certificates are issued only by approval, lcqc_db_certificate_approve())
  if (kind %in% codes$cert_kind) {
    .lcqc_abort("lcqc_db_rule", paste0("A ", gsub("_", " ", kind), " is issued by approving a certificate request, not ",
                                       "added as a document."), code = "certificate_kind", kind = kind)
  }
  if (is.null(analysis) && is.null(column) && is.null(lot) && is.null(product)) {
    stop("A document needs at least one subject (analysis, column, lot or product).", call. = FALSE)
  }
  if (!is.null(links)) {
    links <- as.data.frame(links, stringsAsFactors = FALSE)
    if (!all(c("entity", "entity_id") %in% names(links))) stop("'links' needs the columns entity and entity_id.", call. = FALSE)
    if (is.null(links$role)) links$role <- "subject"
    if (!all(links$entity %in% codes$link_entity) || !all(links$role %in% codes$link_role)) {
      stop("'links': unknown entity or role.", call. = FALSE)
    }
  }
  put <- lcqc_archive_put(db, file, "document", original_name = basename(file))
  put$kind <- "document"
  ttl <- title %||% basename(file)
  out <- lcqc_db_write(db, function(con, ctx) {
    an <- .lcqc_analysis_ref(con, analysis)
    cl <- .lcqc_column_id(con, column)
    lt <- .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot")
    pr <- .lcqc_ref_id(con, product, "product", "product_id", keycol = "part_key", entity = "product")
    .lcqc_archive_row(con, ctx, put)
    .lcqc_x(con, "INSERT INTO document (kind, file_sha256, title, analysis_id, column_id, lot_id, product_id, issued_at,
                                        issued_by, lcqc_version) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
            kind, put$sha256, .lcqc_chr(.lcqc_clean_text(ttl)), an, cl, lt, pr, ctx$at, ctx$login, .lcqc_chr(ctx$lcqc_version))
    did <- .lcqc_last_id(con)
    if (!is.null(links) && nrow(links)) {
      DBI::dbExecute(con, "INSERT INTO document_link (document_id, entity, entity_id, role) VALUES (?, ?, ?, ?)",
                     params = list(rep(did, nrow(links)), links$entity, as.numeric(links$entity_id), links$role))
    }
    nn <- function(x) if (is.na(x)) NULL else x
    .lcqc_db_log(con, ctx, "document", did, "create", analysis_id = nn(an),
                 detail = list(kind = kind, file_sha256 = put$sha256, title = ttl, analysis_id = nn(an), column_id = nn(cl),
                               lot_id = nn(lt), product_id = nn(pr), links = if (!is.null(links)) nrow(links) else NULL))
    did
  })
  invisible(out)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Queries (4.6)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#SQL of a current analysis (not invalidated, not superseded by a valid re-processing) for the alias 'x'.
.lcqc_sql_current <- function(x) {
  sprintf("(%1$s.invalidated_at IS NULL AND NOT EXISTS (SELECT 1 FROM analysis b WHERE b.reprocess_of = %1$s.analysis_id
           AND b.invalidated_at IS NULL))", x)
}

#The SQL of the spec_source of analysis alias x (Phase 3, Q11): "one_off" when its current evaluation applied a
#one-off specification, "version" when it is against the version's own specifications, NULL without an evaluation.
#Only on a schema-2 database.
.lcqc_sql_spec_source <- function(x) {
  sprintf("(SELECT CASE WHEN e.spec_json IS NULL THEN 'version' ELSE 'one_off' END FROM evaluation e
            WHERE e.eval_id = %s.eval_id)", x)
}

#A spec_source filter checked against lcqc_db_codes()$spec_source: an unknown value is refused, not matched by no
#row (review of the WP1 follow-up, finding 8).
.lcqc_spec_source_in <- function(x) {
  x <- as.character(unlist(x))
  ok <- lcqc_db_codes()$spec_source
  bad <- setdiff(x, ok)
  if (length(bad)) {
    stop("Unknown 'spec_source': ", paste(bad, collapse = ", "), " (one of ", paste(ok, collapse = ", "), ").",
         call. = FALSE)
  }
  intersect(x, ok)
}

#v2: the database has schema 2 (Phase 3): spec_source is read, else it is NULL.
.lcqc_analysis_select <- function(v2 = FALSE) {
  paste0("
  SELECT a.analysis_id, a.uid, a.saved_at, a.injected_at, a.injected_tz_known, a.column_id, c.serial,
         c.status AS column_status, p.product_id, p.part_number, p.name AS product_name, l.lot_id, l.lot_number,
         a.purpose, a.verdict, a.verdict_by, a.verdict_at, a.verdict_note, a.retest_of, a.reprocess_of,
         a.invalidated_at, a.invalidated_by, a.invalid_reason, a.method_version_id, m.name AS method,
         mv.version_no AS method_version_no, a.method_name, a.method_match, a.instrument_id, i.name AS instrument,
         a.instrument_source, a.test_mix_id, t.name AS test_mix, t.lot_number AS test_mix_lot,
         t.expires_on AS test_mix_expires, a.analyst, a.sample_name, a.sample_id, a.saved_by, a.saved_on,
         a.lcqc_version, a.results_status, a.origin, a.comment, a.file_sha256, a.record_sha256, a.created_at,
         a.row_version, a.format_version, ", if (v2) .lcqc_sql_spec_source("a") else "NULL", " AS spec_source,
         ", if (v2) "a.auto_verdict, a.verdict_source, a.group_id, a.batch_id, a.injection_no, a.eval_id,
                     a.n_peaks_edited, a.n_peaks_excluded"
            else "NULL AS auto_verdict, NULL AS verdict_source, NULL AS group_id, NULL AS batch_id,
                  NULL AS injection_no, NULL AS eval_id, NULL AS n_peaks_edited, NULL AS n_peaks_excluded", ",
         ", .lcqc_sql_current("a"), " AS is_current,
         EXISTS (SELECT 1 FROM analysis r WHERE r.retest_of = a.analysis_id AND ", .lcqc_sql_current("r"), ") AS retested
    FROM analysis a
    LEFT JOIN lc_column c       ON c.column_id = a.column_id
    LEFT JOIN product p         ON p.product_id = c.product_id
    LEFT JOIN lot l             ON l.lot_id = c.lot_id
    LEFT JOIN instrument i      ON i.instrument_id = a.instrument_id
    LEFT JOIN test_mix t        ON t.test_mix_id = a.test_mix_id
    LEFT JOIN method_version mv ON mv.version_id = a.method_version_id
    LEFT JOIN test_method m     ON m.method_id = mv.method_id")
}

#Tidy the rows of .lcqc_analysis_select().
.lcqc_analysis_tidy <- function(d) {
  d$a_number <- .lcqc_a_number(d$analysis_id)
  d$g_number <- .lcqc_g_number(suppressWarnings(as.integer(d$group_id)))
  d$b_number <- .lcqc_b_number(suppressWarnings(as.integer(d$batch_id)))
  for (k in c("is_current", "retested")) d[[k]] <- as.logical(d[[k]])
  d$method_match <- as.logical(d$method_match)
  front <- c("analysis_id", "a_number")
  d[, c(front, setdiff(names(d), front)), drop = FALSE]
}

#A date limit 'YYYY-MM-DD' (from a Date or text); 'end' gives the day after, for '<'.
.lcqc_day <- function(x, end = FALSE) {
  if (is.null(x) || (length(x) == 1L && is.na(x))) return(NULL)
  d <- as.Date(x)
  if (end) d <- d + 1
  format(d, "%Y-%m-%d")
}

#The same day limit as a UTC instant, for time stamps stored in UTC (saved_at, injected_at): the user's days are local
#days (1.1), so the limit is local midnight of the day (end = TRUE: of the next day), in the stored text form.
.lcqc_day_utc <- function(x, end = FALSE) {
  d <- .lcqc_day(x, end)
  if (is.null(d)) return(NULL)
  lcqc_now_utc(as.POSIXct(paste(d, "00:00:00"), format = "%Y-%m-%d %H:%M:%S", tz = ""))
}

#Lot ids of a lot and all its child lots.
.lcqc_lot_tree <- function(con, lot_id) {
  .lcqc_q(con, "WITH RECURSIVE sub(id) AS (SELECT ? UNION SELECT l.lot_id FROM lot l JOIN sub ON l.parent_lot_id = sub.id)
                SELECT id FROM sub", lot_id)$id
}

#' @title Search the analyses of the database
#'
#' @description The history viewer's query: analyses filtered by text, product, lot, serial number, order reference,
#' dates, verdict, analyst, instrument, test mix, method version and state, optionally with key metrics.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param text Free text found in the serial number, lot number, part number, an order reference of any shipment of the
#' column, or the sample name or ID (case and dashes ignored as in \code{\link{lcqc_key}}).
#' @param product A product (id or part number).
#' @param lot A lot (id or lot number); its child lots are included.
#' @param serial A column (id or serial number).
#' @param order_ref An order reference: the columns ever shipped against it.
#' @param from,to A date range (\code{Date} or \code{"YYYY-MM-DD"}, both ends included) on the date chosen by
#' \code{date_field}: \code{"saved"} (default) or \code{"injected"}. The days are days of this computer's time
#' zone (times are stored in UTC).
#' @param date_field See \code{from}.
#' @param verdict One or more of \code{"pass"}, \code{"fail"} and \code{"none"} (undecided).
#' @param analyst The analyst (exact text, case ignored).
#' @param instrument An instrument (id or name).
#' @param test_mix A test mix (id or name).
#' @param test_mix_lot A test-mix lot number.
#' @param method_version A method version (id).
#' @param current_only \code{TRUE} (default): only analyses that count (not invalidated, not superseded by a
#' re-processing, not repeated by a current retest).
#' @param unlinked \code{TRUE}: only analyses linked to no column.
#' @param key_metrics Up to a few key metrics as columns, each \code{list(metric, peak)} with a peak selector
#' (\code{\link{lcqc_db_peak_select}}), e.g. \code{list(list(metric = "N_USP", peak = list(by = "min")))}.
#' @param limit The largest number of rows (default 5,000).
#' @param spec_source \code{NULL} (all), or \code{"one_off"} and/or \code{"version"}: only analyses whose current
#' evaluation applied a one-off specification (\code{\link{lcqc_db_spec_one_off}}) or the version's own
#' specifications. Another value is an error.
#'
#' @return A \code{data.frame}, newest first (by the time saved), with \code{analysis_id}, \code{a_number}
#' (\code{"A-000124"}), the analysis fields, the column, product and lot, method version, instrument, test mix,
#' \code{spec_source} (\code{"one_off"}: the One-off spec mark; \code{"version"}; \code{NA} without an evaluation),
#' \code{format_version}, \code{auto_verdict}, \code{verdict_source}, \code{group_id} and \code{g_number}
#' (\code{"G-000034"}), \code{batch_id} and \code{b_number} (\code{"B-000012"}), \code{injection_no}, \code{eval_id},
#' \code{n_peaks_edited} and \code{n_peaks_excluded} (peaks edited and excluded by hand: the "edited" mark; \code{NA}
#' for analyses recorded before LCQC 1.4.0; all \code{NA} on a database of schema 1),
#' \code{is_current} and \code{retested}. Each key metric adds a column named \code{"<metric> [<selector>]"} with the
#' value and a column with the suffix \code{" flag"}: \code{NA} when one peak matched, else \code{"no peak"} or
#' \code{"<n> peaks"} (the value is then \code{NA}, never taken from the wrong peak).
#'
#' @seealso \code{\link{lcqc_db_peak_select}}, \code{\link{lcqc_db_results}}
#' @export
lcqc_db_analyses <- function(db, text = NULL, product = NULL, lot = NULL, serial = NULL, order_ref = NULL, from = NULL,
                             to = NULL, date_field = c("saved", "injected"), verdict = NULL, analyst = NULL,
                             instrument = NULL, test_mix = NULL, test_mix_lot = NULL, method_version = NULL,
                             current_only = TRUE, unlinked = FALSE, key_metrics = NULL, limit = 5000L,
                             spec_source = NULL) {
  .lcqc_need_db()
  date_field <- match.arg(date_field)
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    w <- character()
    p <- list()
    add <- function(cond, ...) { w <<- c(w, cond); p <<- c(p, list(...)) }
    if (!.lcqc_blank(text)) {
      k <- lcqc_key(text)
      add("(instr(c.serial_key, ?) > 0 OR instr(l.lot_key, ?) > 0 OR instr(p.part_key, ?) > 0 OR
            EXISTS (SELECT 1 FROM shipment s WHERE s.column_id = a.column_id AND instr(s.order_key, ?) > 0) OR
            instr(lower(a.sample_name), lower(?)) > 0 OR instr(lower(a.sample_id), lower(?)) > 0)",
          k, k, k, k, trimws(text), trimws(text))
    }
    if (!is.null(product)) add("c.product_id = ?", .lcqc_ref_id(con, product, "product", "product_id", keycol = "part_key", entity = "product"))
    if (!is.null(lot)) {
      ids <- .lcqc_lot_tree(con, .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot"))
      w <- c(w, paste0("c.lot_id IN (", .lcqc_id_list(ids), ")"))
    }
    if (!is.null(serial)) add("a.column_id = ?", .lcqc_column_id(con, serial))
    if (!.lcqc_blank(order_ref)) add("EXISTS (SELECT 1 FROM shipment s WHERE s.column_id = a.column_id AND s.order_key = ?)", lcqc_key(order_ref))
    fld <- if (date_field == "saved") "a.saved_at" else "a.injected_at"
    if (!is.null(.lcqc_day(from))) add(paste0(fld, " >= ?"), .lcqc_day_utc(from))
    if (!is.null(.lcqc_day(to))) add(paste0(fld, " < ?"), .lcqc_day_utc(to, end = TRUE))
    if (length(verdict)) {
      v <- as.character(verdict)
      none <- any(is.na(v) | v %in% c("none", "undecided"))
      v <- v[!is.na(v) & v %in% c("pass", "fail")]
      cond <- c(if (length(v)) paste0("a.verdict IN (", paste(sprintf("'%s'", v), collapse = ","), ")"),
                if (none) "a.verdict IS NULL")
      w <- c(w, paste0("(", paste(cond, collapse = " OR "), ")"))
    }
    if (!.lcqc_blank(analyst)) add("a.analyst = ? COLLATE NOCASE", trimws(analyst))
    if (!is.null(instrument)) add("a.instrument_id = ?", .lcqc_ref_id(con, instrument, "instrument", "instrument_id", namecol = "name", entity = "instrument"))
    if (!is.null(test_mix)) {
      if (is.numeric(test_mix)) add("a.test_mix_id = ?", .lcqc_id(test_mix)) else add("t.name = ? COLLATE NOCASE", trimws(test_mix))
    }
    if (!.lcqc_blank(test_mix_lot)) add("t.lot_number = ? COLLATE NOCASE", trimws(test_mix_lot))
    if (!is.null(method_version)) add("a.method_version_id = ?", .lcqc_id(method_version))
    if (isTRUE(unlinked)) w <- c(w, "a.column_id IS NULL")
    v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
    if (length(spec_source)) {
      ss <- .lcqc_spec_source_in(spec_source)
      if (!length(ss) || !v2) w <- c(w, "0") else
        w <- c(w, paste0(.lcqc_sql_spec_source("a"), " IN (", paste(sprintf("'%s'", ss), collapse = ","), ")"))
    }
    if (isTRUE(current_only)) {
      w <- c(w, .lcqc_sql_current("a"),
             paste0("NOT EXISTS (SELECT 1 FROM analysis r WHERE r.retest_of = a.analysis_id AND ", .lcqc_sql_current("r"), ")"))
    }
    sql <- paste0(.lcqc_analysis_select(v2), if (length(w)) paste0("\n WHERE ", paste(w, collapse = "\n   AND ")),
                  "\n ORDER BY a.saved_at DESC, a.analysis_id DESC LIMIT ", as.integer(limit))
    d <- if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
    d <- .lcqc_analysis_tidy(d)
    for (km in key_metrics) {
      vals <- .lcqc_key_metric(con, d$analysis_id, km$metric, km$peak %||% list(by = "min"))
      nm <- paste0(km$metric, " [", .lcqc_selector_label(km$peak %||% list(by = "min")), "]")
      d[[nm]] <- vals$value[match(d$analysis_id, vals$analysis_id)]
      d[[paste0(nm, " flag")]] <- vals$flag[match(d$analysis_id, vals$analysis_id)]
    }
    d
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Peak selectors (4.6, critique 15)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_selector_label <- function(peak) {
  by <- peak$by %||% "min"
  switch(by,
         rt = sprintf("rt %s", format(signif(peak$rt, 6))),
         rrt = sprintf("rrt %s", format(signif(peak$rrt, 6))),
         name = paste("name", peak$name),
         no = paste("peak", peak$no),
         by)
}

#Scope of a metric: 'column' (peak 0), 'pair' (two peaks) or 'peak', from the map or from the stored rows.
.lcqc_metric_scope <- function(con, metric) {
  m <- lcqc_metric_map()
  s <- m$scope[m$metric == metric]
  if (length(s)) return(s[1])
  r <- .lcqc_q(con, "SELECT MAX(peak_no) AS p1, MAX(peak2_no) AS p2 FROM analysis_result WHERE metric = ?", metric)
  if (!nrow(r) || is.na(r$p1)) return("peak")
  if (r$p2 > 0) "pair" else if (r$p1 == 0) "column" else "peak"
}

#The peak selected in each analysis: data.frame(analysis_id, peak_no, peak2_no, n_match). For a pair metric the
#selected peak is the second (later) peak of the pair (peak2_no).
.lcqc_peak_select_con <- function(con, ids, peak) {
  ids <- unique(as.numeric(ids))
  by <- match.arg(peak$by %||% "min", c("rt", "rrt", "name", "no", "min", "max"))
  empty <- data.frame(analysis_id = ids, peak_no = NA_integer_, peak2_no = 0L, n_match = 0L)
  if (!length(ids)) return(empty[0, ])
  idl <- .lcqc_id_list(ids)
  pk <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, peak_name, rt, area FROM analysis_peak
                                     WHERE analysis_id IN (", idl, ") ORDER BY analysis_id, peak_no"))
  pick <- function(hit) {
    #hit: logical over pk rows -> one row per analysis
    h <- pk[hit, c("analysis_id", "peak_no")]
    n <- tabulate(match(h$analysis_id, ids), length(ids))
    first <- h$peak_no[match(ids, h$analysis_id)]
    data.frame(analysis_id = ids, peak_no = ifelse(n == 1L, as.integer(first), NA_integer_), peak2_no = 0L,
               n_match = as.integer(n))
  }
  if (by == "rt" || by == "rrt") {
    target <- as.numeric(if (by == "rt") peak$rt else peak$rrt)
    if (length(target) != 1L || is.na(target)) stop("The peak selector needs a target ('rt' or 'rrt').", call. = FALSE)
    tol <- as.numeric(peak$tol %||% 0.03)
    rel <- !isFALSE(peak$rel)
    x <- pk$rt
    if (by == "rrt") {
      big <- vapply(split(seq_len(nrow(pk)), pk$analysis_id), function(i) pk$rt[i][which.max(pk$area[i])], numeric(1))
      ref <- big[as.character(pk$analysis_id)]
      x <- pk$rt / ref
    }
    win <- if (rel) tol * abs(target) else tol
    return(pick(!is.na(x) & abs(x - target) <= win + 1e-12))
  }
  if (by == "name") {
    if (.lcqc_blank(peak$name)) stop("The peak selector needs a peak 'name'.", call. = FALSE)
    return(pick(!is.na(pk$peak_name) & lcqc_key(pk$peak_name) %in% lcqc_key(peak$name)))
  }
  if (by == "no") {
    no <- as.integer(peak$no)
    return(pick(!is.na(pk$peak_no) & pk$peak_no == no))
  }
  #min / max of the metric over the peaks with k >= k_min (or all but the first peak when k is missing)
  metric <- peak$metric
  if (.lcqc_blank(metric)) stop("A 'min' or 'max' peak selector needs the metric.", call. = FALSE)
  kmin <- as.numeric(peak$k_min %||% 1)
  kk <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, value FROM analysis_result
                                     WHERE metric = 'k' AND peak2_no = 0 AND analysis_id IN (", idl, ")"))
  vals <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, peak2_no, value FROM analysis_result
                                       WHERE metric = ? AND analysis_id IN (", idl, ") AND value IS NOT NULL"),
                          params = list(metric))
  if (!nrow(vals)) return(empty)
  owner <- ifelse(vals$peak2_no > 0, vals$peak2_no, vals$peak_no)
  ok <- logical(nrow(vals))
  for (aid in unique(vals$analysis_id)) {
    i <- which(vals$analysis_id == aid)
    k <- kk[kk$analysis_id == aid & !is.na(kk$value), , drop = FALSE]
    if (nrow(k)) {
      good <- k$peak_no[k$value >= kmin]
      ok[i] <- owner[i] %in% good
    } else {
      first <- min(pk$peak_no[pk$analysis_id == aid], owner[i])
      ok[i] <- owner[i] != first & owner[i] > 0
    }
  }
  v <- vals[ok, , drop = FALSE]
  if (!nrow(v)) return(empty)
  o <- order(v$analysis_id, if (by == "min") v$value else -v$value)
  v <- v[o, , drop = FALSE]
  v <- v[!duplicated(v$analysis_id), , drop = FALSE]
  out <- empty
  m <- match(out$analysis_id, v$analysis_id)
  out$peak_no <- as.integer(v$peak_no[m])
  out$peak2_no <- as.integer(ifelse(is.na(m), 0L, v$peak2_no[m]))
  out$n_match <- ifelse(is.na(m), 0L, 1L)
  out
}

#Values of one metric with a peak selector: data.frame(analysis_id, value, peak_no, peak2_no, n_match, flag).
.lcqc_key_metric <- function(con, ids, metric, peak) {
  ids <- unique(as.numeric(ids))
  if (!length(ids)) return(data.frame(analysis_id = numeric(), value = numeric(), peak_no = integer(),
                                      peak2_no = integer(), n_match = integer(), flag = character()))
  scope <- .lcqc_metric_scope(con, metric)
  idl <- .lcqc_id_list(ids)
  vals <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, peak2_no, value FROM analysis_result
                                       WHERE metric = ? AND analysis_id IN (", idl, ")"), params = list(metric))
  if (scope == "column") {
    v <- vals[vals$peak_no == 0, , drop = FALSE]
    m <- match(ids, v$analysis_id)
    return(data.frame(analysis_id = ids, value = v$value[m], peak_no = 0L, peak2_no = 0L,
                      n_match = ifelse(is.na(m), 0L, 1L), flag = ifelse(is.na(m), "no value", NA_character_)))
  }
  pk <- peak
  if ((pk$by %||% "min") %in% c("min", "max")) pk$metric <- metric
  sel <- .lcqc_peak_select_con(con, ids, pk)
  value <- rep(NA_real_, nrow(sel))
  p2 <- sel$peak2_no
  for (i in which(sel$n_match == 1L)) {
    r <- vals[vals$analysis_id == sel$analysis_id[i], , drop = FALSE]
    if ((pk$by %||% "min") %in% c("min", "max")) {
      j <- which(r$peak_no == sel$peak_no[i] & r$peak2_no == sel$peak2_no[i])
    } else if (scope == "pair") {
      j <- which(r$peak2_no == sel$peak_no[i])
      if (!length(j)) j <- which(r$peak_no == sel$peak_no[i])
    } else {
      j <- which(r$peak_no == sel$peak_no[i] & r$peak2_no == 0)
    }
    if (length(j)) { value[i] <- r$value[j[1]]; p2[i] <- r$peak2_no[j[1]] }
  }
  flag <- ifelse(sel$n_match == 1L, NA_character_, ifelse(sel$n_match == 0L, "no peak", paste(sel$n_match, "peaks")))
  data.frame(analysis_id = sel$analysis_id, value = value, peak_no = sel$peak_no, peak2_no = p2,
             n_match = sel$n_match, flag = flag)
}

#' @title Select one peak in each of several analyses
#'
#' @description Resolves a \emph{peak selector} in each analysis: which of its peaks a key metric, a comparison or a
#' trend refers to. Peak numbers alone are not safe across analyses (one run may have an extra peak), so peaks are
#' usually found by retention time.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param ids The analyses (\code{analysis_id}s).
#' @param peak The selector, a \code{list} with \code{by} and its settings:
#' \describe{
#'   \item{\code{by = "rt"}}{\code{rt}: the target retention time (min); \code{tol}: the tolerance (default 0.03);
#'   \code{rel}: \code{TRUE} (default) for a tolerance relative to \code{rt} (3 percent), \code{FALSE} for minutes;}
#'   \item{\code{by = "rrt"}}{\code{rrt}: the retention time relative to the largest peak by area; \code{tol},
#'   \code{rel} as for \code{"rt"};}
#'   \item{\code{by = "name"}}{\code{name}: the peak name;}
#'   \item{\code{by = "no"}}{\code{no}: the peak number;}
#'   \item{\code{by = "min"} or \code{"max"}}{\code{metric}: the peak with the smallest or largest value of that metric
#'   among the peaks with a retention factor \code{k >= k_min} (default 1), or all but the first peak when the analysis
#'   has no \code{k}; so the void marker (k near 0) does not decide.}
#' }
#'
#' @return A \code{data.frame(analysis_id, peak_no, peak2_no, n_match)}: \code{peak_no} is \code{NA} unless exactly one
#' peak matched (\code{n_match} is 0 or the number of peaks in the window). For a pair metric chosen by
#' \code{"min"}/\code{"max"}, \code{peak_no} and \code{peak2_no} are its two peaks.
#'
#' @export
lcqc_db_peak_select <- function(db, ids, peak) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) .lcqc_peak_select_con(con, ids, peak))
}

#' @title Results of analyses
#'
#' @description The stored results (table \code{analysis_result}) of some analyses, in long or wide form.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param ids The analyses (\code{analysis_id}s).
#' @param metrics Metric codes to return (\code{NULL}: all; see \code{\link{lcqc_metric_map}}).
#' @param wide \code{FALSE} (default): one row per value, \code{data.frame(analysis_id, metric, peak_no, peak2_no,
#' value, value_text)}. \code{TRUE}: one row per analysis and peak (\code{analysis_id}, \code{peak_no},
#' \code{peak2_no}) and one column per metric.
#'
#' @return A \code{data.frame}.
#' @export
lcqc_db_results <- function(db, ids, metrics = NULL, wide = FALSE) {
  .lcqc_need_db()
  d <- lcqc_db_read(db, function(con) {
    sql <- paste0("SELECT analysis_id, metric, peak_no, peak2_no, value, value_text FROM analysis_result
                   WHERE analysis_id IN (", .lcqc_id_list(ids), ")")
    if (length(metrics)) {
      sql <- paste0(sql, " AND metric IN (", paste(rep("?", length(metrics)), collapse = ","), ")")
      DBI::dbGetQuery(con, paste(sql, "ORDER BY analysis_id, peak_no, peak2_no, metric"), params = as.list(as.character(metrics)))
    } else {
      DBI::dbGetQuery(con, paste(sql, "ORDER BY analysis_id, peak_no, peak2_no, metric"))
    }
  })
  if (!isTRUE(wide) || !nrow(d)) return(d)
  key <- paste(d$analysis_id, d$peak_no, d$peak2_no, sep = "\r")
  rows <- d[!duplicated(key), c("analysis_id", "peak_no", "peak2_no")]
  rk <- paste(rows$analysis_id, rows$peak_no, rows$peak2_no, sep = "\r")
  for (m in unique(d$metric)) {
    s <- d[d$metric == m, , drop = FALSE]
    rows[[m]] <- s$value[match(rk, key[d$metric == m])]
  }
  rownames(rows) <- NULL
  rows
}

#' @title Traces of analyses for overlays
#'
#' @description The down-sampled chromatograms of some analyses, read from their verified trace files, through a
#' cache on this computer.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param ids The analyses (\code{analysis_id}s).
#' @param cache_dir A folder on this computer that keeps trace files (the app uses \code{<data dir>/cache/traces});
#' \code{NULL} uses a folder in the R session's temporary folder.
#'
#' @return A long \code{data.frame(analysis_id, time_min, signal)}. Analyses without a trace, or whose trace file is
#' missing or altered, are left out; they are listed in the attribute \code{"problems"} (\code{data.frame(analysis_id,
#' problem)}).
#'
#' @details Trace files never change (they are named by their SHA-256), so a cached copy never goes stale; each cached
#' file is still checked against its name before use, and fetched again from the archive when it does not match.
#' @export
lcqc_db_traces <- function(db, ids, cache_dir = NULL) {
  .lcqc_need_db()
  if (is.null(cache_dir)) cache_dir <- file.path(tempdir(), "lcqc-trace-cache")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  rows <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, paste0("SELECT t.analysis_id, t.trace_sha256, f.rel_path FROM analysis_trace t
                                 JOIN archive_file f ON f.sha256 = t.trace_sha256
                                 WHERE t.analysis_id IN (", .lcqc_id_list(ids), ")"))
  })
  ids <- unique(as.numeric(ids))
  none <- setdiff(ids, rows$analysis_id)
  problems <- data.frame(analysis_id = none, problem = rep("no trace", length(none)), stringsAsFactors = FALSE)
  out <- list()
  for (i in seq_len(nrow(rows))) {
    sha <- rows$trace_sha256[i]
    cf <- file.path(cache_dir, paste0(sha, ".trace"))
    ok <- file.exists(cf) && identical(lcqc_sha256(path = cf), sha)
    if (!ok) {
      ok <- tryCatch({ .lcqc_archive_get_row(db, rows$rel_path[i], sha, cf); TRUE }, error = function(e) {
        problems[nrow(problems) + 1L, ] <<- list(rows$analysis_id[i], conditionMessage(e))
        FALSE
      })
    }
    if (!ok) next
    tr <- tryCatch(lcqc_trace_read(cf), error = function(e) NULL)
    if (is.null(tr)) {
      problems[nrow(problems) + 1L, ] <- list(rows$analysis_id[i], "unreadable trace")
      next
    }
    out[[length(out) + 1L]] <- data.frame(analysis_id = rows$analysis_id[i], time_min = tr$time_min, signal = tr$signal)
  }
  res <- if (length(out)) do.call(rbind, out) else data.frame(analysis_id = numeric(), time_min = numeric(), signal = numeric())
  res <- res[order(match(res$analysis_id, ids)), , drop = FALSE]
  rownames(res) <- NULL
  attr(res, "problems") <- problems
  res
}

#' @title Trend of a result
#'
#' @description One metric with a peak selector over a set of analyses: the analyses of a lot or a product (their
#' current column tests) or given ones, with summary statistics.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param metric The metric code (e.g. \code{"N_USP"}).
#' @param peak The peak selector (\code{\link{lcqc_db_peak_select}}).
#' @param lot A lot (id or number, child lots included), or \code{NULL}.
#' @param product A product (id or part number), or \code{NULL}.
#' @param ids Analyses (\code{analysis_id}s), or \code{NULL}.
#' @param include_invalid \code{TRUE} to include analyses that do not count (invalidated, re-processed, retested over).
#'
#' @return A \code{list(points, stats)}: \code{points} is a \code{data.frame(analysis_id, a_number, serial, saved_at,
#' injected_at, verdict, value, peak_no, n_match, flagged)}, ordered by the time saved (\code{flagged}: no peak or
#' several peaks in the window; such points have no value); \code{stats} has \code{n}, \code{mean}, \code{sd},
#' \code{rsd} (percent), \code{min} and \code{max} of the values.
#' @export
lcqc_db_trend <- function(db, metric, peak, lot = NULL, product = NULL, ids = NULL, include_invalid = FALSE) {
  .lcqc_need_db()
  base <- lcqc_db_analyses(db, lot = lot, product = product, current_only = !isTRUE(include_invalid), limit = 1e6L)
  if (!is.null(ids)) base <- base[base$analysis_id %in% as.numeric(ids), , drop = FALSE]
  if (is.null(lot) && is.null(product) && is.null(ids)) base <- base[0, , drop = FALSE]
  if (is.null(ids)) base <- base[base$purpose == "column_test", , drop = FALSE]
  vals <- lcqc_db_read(db, function(con) .lcqc_key_metric(con, base$analysis_id, metric, peak))
  m <- match(base$analysis_id, vals$analysis_id)
  pts <- data.frame(analysis_id = base$analysis_id, a_number = base$a_number, serial = base$serial,
                    saved_at = base$saved_at, injected_at = base$injected_at, verdict = base$verdict,
                    value = vals$value[m], peak_no = vals$peak_no[m], n_match = vals$n_match[m],
                    flagged = !is.na(vals$flag[m]), stringsAsFactors = FALSE)
  pts <- pts[order(pts$saved_at, pts$analysis_id), , drop = FALSE]
  rownames(pts) <- NULL
  v <- pts$value[!is.na(pts$value)]
  sd <- if (length(v) > 1) stats::sd(v) else NA_real_
  stats <- list(n = length(v), mean = if (length(v)) mean(v) else NA_real_, sd = sd,
                rsd = if (length(v) > 1 && mean(v) != 0) 100 * sd / abs(mean(v)) else NA_real_,
                min = if (length(v)) min(v) else NA_real_, max = if (length(v)) max(v) else NA_real_)
  list(points = pts, stats = stats)
}

#' @title The archived file of an analysis
#'
#' @description A verified local copy of the \code{.lcqc} file of a recorded analysis (\code{\link{lcqc_archive_get}}).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param id The analysis (\code{analysis_id} or uid).
#'
#' @return The path of the local copy.
#' @export
lcqc_db_analysis_file <- function(db, id) {
  .lcqc_need_db()
  sha <- lcqc_db_read(db, function(con) .lcqc_analysis_row(con, .lcqc_analysis_ref(con, id))$file_sha256)
  lcqc_archive_get(db, sha)
}

#' @title Fingerprints of a recorded analysis
#'
#' @description The settings hash and the results digest of a recorded analysis, to tell whether the analysis open in
#' the app still equals it (the "Modified from A-000124" marking).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param id The analysis (\code{analysis_id} or uid).
#'
#' @return A \code{list(settings_sha256, results_digest)}; compare with \code{\link{lcqc_settings_hash}} of the
#' current settings and \code{\link{lcqc_results_digest}} of the current summary.
#' @export
lcqc_db_analysis_digest <- function(db, id) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    aid <- .lcqc_analysis_ref(con, id)
    a <- .lcqc_analysis_row(con, aid)
    pk <- .lcqc_q(con, "SELECT peak_no, peak_name, rt, rt_start, rt_end, height, area, area_pct FROM analysis_peak
                         WHERE analysis_id = ?", aid)
    rs <- .lcqc_q(con, "SELECT metric, peak_no, peak2_no, value, value_text FROM analysis_result WHERE analysis_id = ?", aid)
    list(settings_sha256 = a$settings_sha256, results_digest = lcqc_results_digest(pk, rs))
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Import of older analysis files (2.7)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Registered serial numbers found in some texts (first text with a hit wins): exact whole text, a token, or the
#longest registered serial (>= 5 characters) contained in the text. data.frame(serial, column_id, source, how).
.lcqc_guess_serial <- function(con, texts) {
  none <- data.frame(serial = NA_character_, column_id = NA_integer_, source = NA_character_, how = NA_character_)
  texts <- texts[!is.na(texts) & nzchar(trimws(texts))]
  for (src in names(texts)) {
    t <- texts[[src]]
    k <- lcqc_key(t)
    r <- .lcqc_q(con, "SELECT column_id, serial FROM lc_column WHERE serial_key = ?", k)
    if (nrow(r)) return(data.frame(serial = r$serial, column_id = r$column_id, source = src, how = "exact"))
    toks <- unique(lcqc_key(strsplit(t, "[_ .;,()\\[\\]/\\\\]+", perl = TRUE)[[1]]))
    toks <- toks[!is.na(toks)]
    if (length(toks)) {
      r <- DBI::dbGetQuery(con, paste0("SELECT column_id, serial FROM lc_column WHERE serial_key IN (",
                                       paste(rep("?", length(toks)), collapse = ","), ")"), params = as.list(toks))
      if (nrow(r) == 1L) return(data.frame(serial = r$serial, column_id = r$column_id, source = src, how = "token"))
    }
    r <- .lcqc_q(con, "SELECT column_id, serial FROM lc_column WHERE length(serial_key) >= 5 AND instr(?, serial_key) > 0
                        ORDER BY length(serial_key) DESC LIMIT 1", k)
    if (nrow(r)) return(data.frame(serial = r$serial, column_id = r$column_id, source = src, how = "contained"))
  }
  none
}

#' @title Import analyses saved before the database
#'
#' @description Reads older \code{.lcqc} files (saved with \emph{Save/load}) into the history: a review table first
#' (\code{dry_run = TRUE}), then the import itself.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}; writable for the import).
#' @param files Paths of \code{.lcqc} files, or folders (searched recursively for \code{*.lcqc}).
#' @param serials Serial numbers to use instead of the guessed ones (one per file; \code{NA} keeps the guess, \code{""}
#' imports the file unlinked), or \code{NULL}.
#' @param verdicts Verdicts (\code{"pass"}, \code{"fail"} or \code{NA}), one per file, or \code{NULL}.
#' @param dry_run \code{TRUE} (default): only the review table; \code{FALSE}: import.
#'
#' @return A \code{data.frame} with one row per file: \code{file}, \code{sha256}, \code{saved_at}, \code{saved_by},
#' \code{lcqc_version}, \code{serial} (guessed or given), \code{column_id}, \code{source} and \code{how} of the guess,
#' \code{state} (\code{"new"}, \code{"duplicate"}, \code{"damaged"}, \code{"newer_format"}, \code{"not_lcqc"};
#' after the import \code{"imported"} or \code{"failed"}), \code{results_status}, \code{verdict}, \code{analysis_id}
#' and \code{problem}.
#'
#' @details The serial number is guessed from \code{header$registry$serial}, the tab-9 serial number, the Sample ID, the
#' Sample Name, then the file name: a registered serial (whole text, a token, or contained). Unknown serials are
#' imported unlinked (Analyses > not linked). Each file is archived unchanged and recorded with \code{origin = "import"}
#' in a short transaction of its own; imported analyses never change the status of a column already tested in LCQC.
#' Files saved before LCQC 1.2.0 are imported with \code{results_status = "outdated"} (no results). One event
#' (\code{database}/\code{import}) summarises the batch. The original files are not touched.
#' @export
lcqc_db_import_analyses <- function(db, files, serials = NULL, verdicts = NULL, dry_run = TRUE) {
  .lcqc_need_db()
  files <- unlist(lapply(files, function(f) {
    if (dir.exists(f)) list.files(f, pattern = "\\.lcqc$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE) else f
  }))
  n <- length(files)
  if (!is.null(serials) && length(serials) != n) stop("'serials' needs one value per file.", call. = FALSE)
  if (!is.null(verdicts) && length(verdicts) != n) stop("'verdicts' needs one value per file.", call. = FALSE)
  rows <- vector("list", n)
  prep <- vector("list", n)
  for (i in seq_len(n)) {
    f <- files[i]
    r <- list(file = f, sha256 = NA_character_, saved_at = NA_character_, saved_by = NA_character_,
              lcqc_version = NA_character_, serial = NA_character_, column_id = NA_integer_, source = NA_character_,
              how = NA_character_, state = "new", results_status = NA_character_,
              verdict = if (is.null(verdicts)) NA_character_ else as.character(verdicts[i]),
              analysis_id = NA_integer_, problem = NA_character_)
    rd <- tryCatch(.lcqc_read_for_record(f), error = function(e) e)
    if (inherits(rd, "error")) {
      r$state <- if (inherits(rd, "lcqc_analysis_damaged")) "damaged" else if (inherits(rd, "lcqc_analysis_newer")) "newer_format" else "not_lcqc"
      r$problem <- conditionMessage(rd)
      rows[[i]] <- r
      next
    }
    prep[[i]] <- rd
    m <- rd$summary$meta
    r$sha256 <- lcqc_sha256(path = f)
    r$saved_at <- m$saved_at; r$saved_by <- m$saved_by; r$lcqc_version <- m$lcqc_version
    r$results_status <- m$results_status
    rpr <- rd$content$settings$rpr
    texts <- c(registry = .lcqc_txt1(m$registry$serial), tpars_sn = .lcqc_txt1(rpr$tpars_sn %||% rd$content$inputs[["rep-tpars_sn"]]),
               sample_id = .lcqc_txt1(m$sample_id), sample_name = .lcqc_txt1(m$sample_name),
               file_name = tools::file_path_sans_ext(basename(f)))
    lcqc_db_read(db, function(con) {
      dup <- .lcqc_q(con, "SELECT analysis_id FROM analysis WHERE file_sha256 = ? AND invalidated_at IS NULL", r$sha256)
      if (nrow(dup)) { r$state <<- "duplicate"; r$analysis_id <<- as.integer(dup$analysis_id[1]) }
      given <- if (is.null(serials)) NA else serials[i]
      if (!is.na(given) && !nzchar(trimws(given))) {
        r$serial <<- NA_character_
      } else if (!is.na(given)) {
        g <- .lcqc_q(con, "SELECT column_id, serial FROM lc_column WHERE serial_key = ?", lcqc_key(given))
        r$serial <<- if (nrow(g)) g$serial else given
        r$column_id <<- if (nrow(g)) as.integer(g$column_id) else NA_integer_
        r$source <<- "given"; r$how <<- if (nrow(g)) "exact" else "unknown"
      } else {
        g <- .lcqc_guess_serial(con, texts)
        r$serial <<- g$serial; r$column_id <<- as.integer(g$column_id); r$source <<- g$source; r$how <<- g$how
      }
    })
    rows[[i]] <- r
  }
  out <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  if (is.null(out)) out <- data.frame(file = character(), state = character())
  if (isTRUE(dry_run) || !n) return(out)
  for (i in which(out$state == "new")) {
    res <- tryCatch(lcqc_db_record(db, out$file[i], column = if (is.na(out$column_id[i])) NULL else out$column_id[i],
                                   verdict = out$verdict[i], origin = "import", summary = prep[[i]]$summary,
                                   reasons = list(raw_duplicate = "imported analysis")),
                    error = function(e) e)
    if (inherits(res, "error")) {
      out$state[i] <- "failed"; out$problem[i] <- conditionMessage(res)
    } else {
      out$state[i] <- "imported"; out$analysis_id[i] <- as.integer(res$analysis_id)
    }
  }
  lcqc_db_write(db, function(con, ctx) {
    .lcqc_db_log(con, ctx, "database", NULL, "import",
                 detail = list(what = "analyses", files = n, imported = sum(out$state == "imported"),
                               duplicates = sum(out$state == "duplicate"), failed = sum(out$state == "failed"),
                               refused = sum(out$state %in% c("damaged", "newer_format", "not_lcqc")),
                               unlinked = sum(out$state == "imported" & is.na(out$column_id))))
  })
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Check of the stored summaries (2.3 'deep'): registered as 'summaries' in .lcqc_db_checks (R/db_maint.R runs it)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#deep: every archived analysis is read again, its summary re-extracted and compared (results digest) with the
#stored analysis_peak / analysis_result rows; a missing trace file is rebuilt from the analysis (when the rebuilt
#file has the recorded SHA-256). quick and full: nothing (the archive check covers the files).
.lcqc_db_check_summaries <- function(db, scope = c("quick", "full", "deep"), progress = NULL) {
  scope <- match.arg(scope)
  out <- .lcqc_check_rows()
  if (scope != "deep") return(out)
  add <- function(severity, object, detail) out[nrow(out) + 1L, ] <<- list("summaries", severity, object, detail)
  rows <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT a.analysis_id, a.file_sha256, a.results_status, a.format_version, t.trace_sha256,
                                 f.rel_path AS trace_rel
                            FROM analysis a LEFT JOIN analysis_trace t ON t.analysis_id = a.analysis_id
                            LEFT JOIN archive_file f ON f.sha256 = t.trace_sha256 ORDER BY a.analysis_id")
  })
  root <- .lcqc_archive_root(db)
  n <- nrow(rows)
  #analyses saved in a later file format (by a newer LCQC) cannot be read here: they are listed in one note, never
  #reported as unreadable (Phase 3 WP0, spec 1.6)
  newer <- integer()
  for (i in seq_len(n)) {
    if (is.function(progress)) try(progress(i / n, "summaries"), silent = TRUE)
    id <- rows$analysis_id[i]
    obj <- .lcqc_a_number(id)
    if (isTRUE(rows$format_version[i] > LCQC_ANALYSIS_FORMAT_VERSION)) { newer <- c(newer, id); next }
    local <- tryCatch(lcqc_archive_get(db, rows$file_sha256[i]), error = function(e) e)
    if (inherits(local, "error")) { add("error", obj, paste("file not readable:", conditionMessage(local))); next }
    sm <- tryCatch(.lcqc_read_for_record(local)$summary, error = function(e) e)
    unlink(local)
    if (inherits(sm, "lcqc_analysis_newer")) { newer <- c(newer, id); next }
    if (inherits(sm, "error")) { add("error", obj, paste("analysis not readable:", conditionMessage(sm))); next }
    stored <- lcqc_db_analysis_digest(db, id)$results_digest
    if (!identical(stored, lcqc_results_digest(sm$peaks, sm$results))) {
      add("error", obj, "the stored peaks/results differ from those re-extracted from the archived file")
    }
    if (!is.na(rows$trace_sha256[i]) && !file.exists(file.path(root, rows$trace_rel[i])) && !is.null(sm$trace)) {
      tf <- tempfile(fileext = ".trace")
      lcqc_trace_write(sm$trace, tf)
      if (identical(lcqc_sha256(path = tf), rows$trace_sha256[i])) {
        lcqc_archive_put(db, tf, "trace", original_name = NA_character_)
        add("info", rows$trace_rel[i], paste0("missing trace file rebuilt (", obj, ")"))
      } else {
        add("warning", rows$trace_rel[i], paste0("trace file missing and could not be rebuilt identically (", obj, ")"))
      }
      unlink(tf)
    }
  }
  if (length(newer)) {
    add("info", paste(length(newer), if (length(newer) == 1L) "analysis" else "analyses"),
        paste0(.lcqc_db_newer_records, " (saved in a later file format: ",
               paste(.lcqc_a_number(utils::head(newer, 20L)), collapse = ", "), if (length(newer) > 20L) ", ...", ")"))
  }
  out
}
