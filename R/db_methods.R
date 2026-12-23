#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#TEST METHODS AND METHOD VERSIONS (section 1.5 of design/phase2_database_spec.md): a named test method, its versions
#(frozen settings and test conditions; draft -> approved -> retired), the method a product uses.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The test conditions a method version stores (existing tab-9 keys; wavelength and test mix come in Phase 3).
.lcqc_method_conditions <- c("mp", "flow", "temp", "inj", "sp")

#Blank one path of the settings: a plain value becomes "", a list(value = ...) / list(selected = ...) gets "" there.
.lcqc_path_blank <- function(x, path) {
  if (!is.list(x) || !length(path) || is.null(names(x)) || !(path[1] %in% names(x))) return(x)
  if (length(path) == 1L) {
    v <- x[[path[1]]]
    if (is.list(v)) {
      for (k in intersect(c("value", "selected"), names(v))) v[k] <- list("")
      if (!any(c("value", "selected") %in% names(v))) v <- ""
    } else {
      v <- ""
    }
    x[path[1]] <- list(v)
    return(x)
  }
  sub <- x[[path[1]]]
  if (is.list(sub)) x[path[1]] <- list(.lcqc_path_blank(sub, path[-1]))
  x
}

#The settings with every per-run field blanked (LCQC_METHOD_PER_RUN_FIELDS, 1.5).
.lcqc_settings_blank <- function(settings, paths = LCQC_METHOD_PER_RUN_FIELDS) {
  for (p in paths) settings <- .lcqc_path_blank(settings, if (is.list(p)) unlist(p) else p)
  settings
}

#' @title Test methods and their versions
#'
#' @description \code{lcqc_db_method_save()} creates or renames a test method (a named test, e.g. "RP standard test
#' 150 mm"). \code{lcqc_db_method_version_new()} stores the current LCQC settings as a new draft version of a method.
#' \code{lcqc_db_method_version_status()} approves or retires a version. \code{lcqc_db_method_for()} returns the
#' approved version of a product's default method.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); writable for the functions that change it.
#' @param name The method's name (unique, letter case ignored).
#' @param description An optional description.
#' @param id \code{NULL} to create a method, or its id (or name) to edit it.
#' @param row_version When editing: the \code{row_version} the form was filled from (\code{lcqc_db_conflict} when it
#' changed meanwhile).
#' @param method The method: its id or name.
#' @param settings The LCQC settings (a \code{list} as the app's \code{get_current_settings(..., rt_user)} returns it,
#' or that list as JSON text).
#' @param conditions The test conditions printed on reports: a named \code{list} with any of \code{mp} (mobile phase),
#' \code{flow}, \code{temp}, \code{inj} (injection volume) and \code{sp} (shipment phase); the names may also carry
#' the tab-9 prefix \code{tpars_}.
#' @param change_note What changed in this version (required).
#' @param version_id The id of the method version.
#' @param to The new status: \code{"approved"} or \code{"retired"}.
#' @param reason The reason; required to retire a version.
#' @param product A product: its id or part number.
#'
#' @return \code{lcqc_db_method_save()}, \code{lcqc_db_method_version_new()}, \code{lcqc_db_method_version_status()}:
#' the id, invisibly. \code{lcqc_db_method_for()}: a one-row \code{data.frame} of the approved version (with the
#' method's \code{name}), or \code{NULL} when the product has no default method or the method has no approved version.
#'
#' @details A new version gets the next \code{version_no} of its method and the status \code{"draft"}. Its settings are
#' stored with every per-run field blanked (\code{\link{LCQC_METHOD_PER_RUN_FIELDS}}: serial, part and batch numbers,
#' description, operator, document number, back pressure and the column dimensions), so that the serial, lot and
#' analyst of the session that made the method can never reach another analysis. Its \code{settings_sha256} is
#' \code{\link{lcqc_settings_hash}} of the settings: an analysis processed with these settings has the same hash.
#'
#' Approving a version retires the approved version before it in the same transaction (one approved version per
#' method). An approved or retired version cannot be changed (the database refuses it). Retiring needs a reason.
#' Every change is recorded as an event.
#'
#' @seealso \code{\link{lcqc_settings_hash}}, \code{\link{lcqc_db_product_save}}
#' @export
lcqc_db_method_save <- function(db, name, description = NULL, id = NULL, row_version = NULL) {
  row <- list()
  if (!missing(name) && !is.null(name)) {
    row$name <- .lcqc_clean_text(name)[1]
    if (is.na(row$name)) stop("A test method needs a name.", call. = FALSE)
  } else if (is.null(id)) {
    stop("A test method needs a name.", call. = FALSE)
  }
  if (!is.null(description)) row$description <- .lcqc_db_note(description)
  res <- lcqc_db_write(db, function(con, ctx) {
    id2 <- if (is.null(id)) NULL else .lcqc_db_find_id(con, "method", id)
    .lcqc_db_save_row(con, ctx, .lcqc_db_entity("method"), row, id2, row_version)
  })
  invisible(res$id)
}

#' @rdname lcqc_db_method_save
#' @export
lcqc_db_method_version_new <- function(db, method, settings, conditions = list(), change_note) {
  if (missing(change_note)) change_note <- NULL
  note <- .lcqc_db_note(change_note)
  if (is.na(note)) .lcqc_abort("lcqc_db_reason_needed", "A change note is needed for a new method version.",
                               what = "change_note")
  if (is.character(settings) && length(settings) == 1L) settings <- jsonlite::fromJSON(settings, simplifyVector = FALSE)
  if (!is.list(settings) || !length(settings)) stop("'settings' must be the LCQC settings (a list).", call. = FALSE)
  settings <- .lcqc_settings_blank(settings)
  sha <- lcqc_settings_hash(settings)
  json <- as.character(jsonlite::toJSON(settings, auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
  cond <- NA_character_
  if (length(conditions)) {
    conditions <- as.list(conditions)
    nm <- sub("^tpars_", "", names(conditions))
    if (is.null(names(conditions)) || any(!nzchar(nm))) stop("'conditions' must be a named list.", call. = FALSE)
    bad <- setdiff(nm, .lcqc_method_conditions)
    if (length(bad)) {
      stop("Unknown test condition(s): ", paste(bad, collapse = ", "), ". Allowed: ",
           paste(.lcqc_method_conditions, collapse = ", "), ".", call. = FALSE)
    }
    names(conditions) <- nm
    conditions <- lapply(conditions, function(v) if (is.null(v) || !length(v) || is.na(v[1])) NULL else
      enc2utf8(as.character(v[1])))
    conditions <- conditions[!vapply(conditions, is.null, logical(1))]
    if (length(conditions)) cond <- .lcqc_canonical_json(conditions)
  }
  res <- lcqc_db_write(db, function(con, ctx) {
    mid <- .lcqc_db_find_id(con, "method", method)
    no <- DBI::dbGetQuery(con, "SELECT COALESCE(MAX(version_no), 0) + 1 AS n FROM method_version WHERE method_id = ?",
                          params = list(mid))$n
    vid <- .lcqc_db_insert(con, "method_version", list(method_id = mid, version_no = as.integer(no), status = "draft",
                                                       settings_json = json, settings_sha256 = sha,
                                                       conditions_json = cond, change_note = note,
                                                       lcqc_version = ctx$lcqc_version %||% .lcqc_version(),
                                                       created_at = ctx$at, created_by = ctx$login))
    .lcqc_db_log(con, ctx, "method_version", vid, "create", to_status = "draft",
                 detail = list(method_id = mid, version_no = as.integer(no), settings_sha256 = sha,
                               conditions_json = if (is.na(cond)) NULL else cond, change_note = note))
    vid
  })
  invisible(res)
}

#' @rdname lcqc_db_method_save
#' @export
lcqc_db_method_version_status <- function(db, version_id, to, reason = NULL) {
  to <- as.character(to)
  res <- lcqc_db_write(db, function(con, ctx) {
    vid <- .lcqc_db_find_id(con, "method_version", version_id)
    v <- DBI::dbGetQuery(con, "SELECT method_id, version_no, status FROM method_version WHERE version_id = ?",
                         params = list(vid))
    if (identical(v$status, to)) return(vid)
    tr <- .lcqc_db_transition_row(con, "method_version", v$status, to)
    if (isTRUE(tr$needs_reason == 1)) .lcqc_db_need_reason(reason, paste0("method version ", v$status, " -> ", to))
    rs <- .lcqc_db_reason(reason)
    if (to == "approved") {
      prev <- DBI::dbGetQuery(con, "SELECT version_id, version_no FROM method_version WHERE method_id = ?
                                    AND status = 'approved'", params = list(v$method_id))
      for (i in seq_len(nrow(prev))) {
        DBI::dbExecute(con, "UPDATE method_version SET status = 'retired', retired_at = ?, retired_by = ?,
                             updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE version_id = ?",
                       params = list(ctx$at, ctx$login, ctx$at, ctx$login, prev$version_id[i]))
        .lcqc_db_log(con, ctx, "method_version", prev$version_id[i], "status", from_status = "approved",
                     to_status = "retired", reason = paste0("superseded by version ", v$version_no),
                     detail = list(superseded_by = vid))
      }
      DBI::dbExecute(con, "UPDATE method_version SET status = 'approved', approved_at = ?, approved_by = ?,
                           updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE version_id = ?",
                     params = list(ctx$at, ctx$login, ctx$at, ctx$login, vid))
    } else if (to == "retired") {
      DBI::dbExecute(con, "UPDATE method_version SET status = 'retired', retired_at = ?, retired_by = ?,
                           updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE version_id = ?",
                     params = list(ctx$at, ctx$login, ctx$at, ctx$login, vid))
    } else {
      DBI::dbExecute(con, "UPDATE method_version SET status = ?, updated_at = ?, updated_by = ?,
                           row_version = row_version + 1 WHERE version_id = ?", params = list(to, ctx$at, ctx$login, vid))
    }
    .lcqc_db_log(con, ctx, "method_version", vid, "status", from_status = v$status, to_status = to, reason = rs)
    vid
  }, reason = reason)
  invisible(res)
}

#' @rdname lcqc_db_method_save
#' @export
lcqc_db_method_for <- function(db, product) {
  lcqc_db_read(db, function(con) {
    pid <- .lcqc_db_find_id(con, "product", product)
    r <- DBI::dbGetQuery(con, "SELECT v.*, m.name FROM product p JOIN test_method m ON m.method_id = p.default_method_id
                               JOIN method_version v ON v.method_id = m.method_id AND v.status = 'approved'
                               WHERE p.product_id = ?", params = list(pid))
    if (nrow(r)) r else NULL
  })
}
