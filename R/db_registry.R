#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE REGISTRY: product lines, products, lots, columns, instruments and test mixes; manual status changes,
#shipping, returns, attention and repacking; lookups, lists, search and column detection (sections 1.3, 1.4, 3.2,
#4.3, 4.5 and 4.7 of design/phase2_database_spec.md).
#
#Every write runs in one lcqc_db_write() transaction and logs its events there (create = the new row, update =
#{"field": [old, new]}). Editable rows carry row_version: an edit with a stale row_version raises lcqc_db_conflict.
#Nothing is deleted: records are retired, lots closed, columns scrapped or voided, shipments undone.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Entities and small helpers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Table, id column, key column (key = lcqc_key() column; name = NOCASE name), status entity and event entity.
.lcqc_db_entities <- list(
  product_line = list(table = "product_line", id = "line_id", key = "name", key_type = "name", status = "record",
                      label = "name"),
  product = list(table = "product", id = "product_id", key = "part_key", key_type = "key", status = "record",
                 label = "part_number"),
  method = list(table = "test_method", id = "method_id", key = "name", key_type = "name", status = NA,
                label = "name"),
  method_version = list(table = "method_version", id = "version_id", key = NA, key_type = NA,
                        status = "method_version", label = "version_no"),
  lot = list(table = "lot", id = "lot_id", key = "lot_key", key_type = "key", status = "lot", label = "lot_number"),
  column = list(table = "lc_column", id = "column_id", key = "serial_key", key_type = "key", status = "column",
                label = "serial"),
  instrument = list(table = "instrument", id = "instrument_id", key = "name", key_type = "name", status = "record",
                    label = "name"),
  test_mix = list(table = "test_mix", id = "test_mix_id", key = "lot_number", key_type = "name", status = "record",
                  label = "name"),
  shipment = list(table = "shipment", id = "shipment_id", key = NA, key_type = NA, status = NA, label = "order_ref"),
  analysis = list(table = "analysis", id = "analysis_id", key = "uid", key_type = "uid", status = NA,
                  label = "analysis_id"),
  document = list(table = "document", id = "document_id", key = "uid", key_type = "uid", status = NA, label = "title")
)

#Entity name (with aliases) -> its definition (with $entity).
.lcqc_db_entity <- function(entity) {
  if (!is.character(entity) || length(entity) != 1L) stop("'entity' must be one entity name.", call. = FALSE)
  e <- switch(entity, line = , product_line = "product_line", lc_column = , column = "column",
              test_method = , method = "method", entity)
  def <- .lcqc_db_entities[[e]]
  if (is.null(def)) stop("Unknown entity: ", entity, call. = FALSE)
  c(def, list(entity = e))
}

#A value for a DBI parameter: length 1, NULL -> NA, Date -> 'YYYY-MM-DD'.
.lcqc_param <- function(x) {
  if (is.null(x) || !length(x)) return(NA)
  if (inherits(x, "Date")) return(format(x[1]))
  if (is.factor(x)) x <- as.character(x)
  x[[1]]
}

#Insert a row (named list of columns) and return its id. With ctx$bulk (see .lcqc_db_bulk_start) the row gets the
#next id of its table and is kept until .lcqc_db_bulk_flush().
.lcqc_db_insert <- function(con, table, row, ctx = NULL) {
  row <- row[!vapply(row, is.null, logical(1))]
  if (!is.null(ctx) && is.environment(ctx$bulk)) return(.lcqc_db_bulk_add(con, ctx$bulk, table, row))
  sql <- sprintf("INSERT INTO %s (%s) VALUES (%s)", table, paste(names(row), collapse = ", "),
                 paste(rep("?", length(row)), collapse = ", "))
  .lcqc_id(DBI::dbGetQuery(con, paste(sql, "RETURNING rowid AS id"), params = unname(lapply(row, .lcqc_param)))$id)
}

#Bulk mode for large writes inside one transaction (imports): rows get their ids from the running maximum of their
#table and are written with one statement per table and column set by .lcqc_db_bulk_flush(); foreign keys are checked
#at COMMIT (PRAGMA defer_foreign_keys), so the order of the rows does not matter. Nothing in the transaction may read
#the rows of a bulk table before the flush. Events go the same way (.lcqc_db_log_buffer).
.lcqc_db_bulk_tables <- c(product_line = "line_id", test_method = "method_id", method_version = "version_id",
                          product = "product_id", lot = "lot_id", lc_column = "column_id", shipment = "shipment_id",
                          instrument = "instrument_id", test_mix = "test_mix_id")
.lcqc_db_bulk_start <- function(con, ctx) {
  DBI::dbExecute(con, "PRAGMA defer_foreign_keys = ON")
  b <- new.env(parent = emptyenv())
  b$next_id <- list()
  b$rows <- list()
  ctx$bulk <- b
  .lcqc_db_log_buffer(ctx)
}
.lcqc_db_bulk_add <- function(con, b, table, row) {
  idcol <- .lcqc_db_bulk_tables[[table]]
  if (is.null(b$next_id[[table]])) {
    m <- DBI::dbGetQuery(con, sprintf("SELECT COALESCE(MAX(%s), 0) AS m FROM %s", idcol, table))$m
    b$next_id[[table]] <- as.numeric(m) + 1
  }
  id <- .lcqc_id(b$next_id[[table]])
  b$next_id[[table]] <- b$next_id[[table]] + 1
  row[[idcol]] <- id
  b$rows[[table]][[length(b$rows[[table]]) + 1L]] <- lapply(row, .lcqc_param)
  id
}
.lcqc_db_bulk_flush <- function(con, ctx) {
  b <- ctx$bulk
  for (table in names(b$rows)) {
    rows <- b$rows[[table]]
    sig <- vapply(rows, function(r) paste(names(r), collapse = ","), character(1))
    for (g in unique(sig)) {
      rs <- rows[sig == g]
      nm <- names(rs[[1]])
      cols <- lapply(nm, function(f) {
        v <- lapply(rs, `[[`, f)
        if (all(vapply(v, function(x) is.na(x) || is.numeric(x), logical(1)))) as.numeric(unlist(v))
        else vapply(v, function(x) if (is.na(x)) NA_character_ else as.character(x), character(1))
      })
      DBI::dbExecute(con, sprintf("INSERT INTO %s (%s) VALUES (%s)", table, paste(nm, collapse = ", "),
                                  paste(rep("?", length(nm)), collapse = ", ")), params = unname(cols))
    }
  }
  b$rows <- list()
  .lcqc_db_log_flush(con, ctx)
}

#One row of an entity by id as a list, or NULL.
.lcqc_db_row <- function(con, def, id) {
  r <- DBI::dbGetQuery(con, sprintf("SELECT * FROM %s WHERE %s = ?", def$table, def$id), params = list(.lcqc_id(id)))
  if (nrow(r)) as.list(r[1, , drop = FALSE]) else NULL
}

.lcqc_db_not_found <- function(entity, x) {
  .lcqc_abort("lcqc_db_not_found", paste0("No ", gsub("_", " ", entity), " '", x, "' in the database."),
              entity = entity, value = x)
}

#The id of a record given by its id (a number) or its key / name (text). NULL / NA -> NA (unless required).
.lcqc_db_find_id <- function(con, entity, x, required = TRUE) {
  def <- .lcqc_db_entity(entity)
  if (is.null(x) || !length(x) || (length(x) == 1L && is.na(x)) || (is.character(x) && !nzchar(trimws(x[1])))) {
    if (required) stop("A ", gsub("_", " ", def$entity), " must be given.", call. = FALSE)
    return(NA_integer_)
  }
  if (length(x) != 1L) stop("Give one ", gsub("_", " ", def$entity), ".", call. = FALSE)
  if (is.numeric(x)) {
    id <- .lcqc_id(x)
    n <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s WHERE %s = ?", def$table, def$id),
                         params = list(id))$n
    if (n == 0) .lcqc_db_not_found(def$entity, x)
    return(id)
  }
  x <- enc2utf8(as.character(x))
  if (is.na(def$key)) .lcqc_db_not_found(def$entity, x)
  ids <- switch(def$key_type,
    key = DBI::dbGetQuery(con, sprintf("SELECT %s AS id FROM %s WHERE %s = ?", def$id, def$table, def$key),
                          params = list(lcqc_key(x)))$id,
    uid = DBI::dbGetQuery(con, sprintf("SELECT %s AS id FROM %s WHERE %s = ?", def$id, def$table, def$key),
                          params = list(tolower(trimws(x))))$id,
    name = if (def$entity == "test_mix") {
      i <- DBI::dbGetQuery(con, "SELECT test_mix_id AS id FROM test_mix WHERE lot_number = ? COLLATE NOCASE",
                           params = list(.lcqc_clean_text(x)))$id
      if (!length(i)) i <- DBI::dbGetQuery(con, "SELECT test_mix_id AS id FROM test_mix WHERE name = ? COLLATE NOCASE",
                                           params = list(.lcqc_clean_text(x)))$id
      i
    } else {
      DBI::dbGetQuery(con, sprintf("SELECT %s AS id FROM %s WHERE %s = ? COLLATE NOCASE", def$id, def$table, def$key),
                      params = list(.lcqc_clean_text(x)))$id
    })
  if (!length(ids)) .lcqc_db_not_found(def$entity, x)
  if (length(ids) > 1L) {
    .lcqc_abort("lcqc_db_rule", paste0("'", x, "' names more than one ", gsub("_", " ", def$entity), "; give its id."),
                code = "ambiguous", entity = def$entity, value = x)
  }
  .lcqc_id(ids)
}

#Values as stored: text cleaned (NA when empty), dates 'YYYY-MM-DD', positive numbers.
.lcqc_db_date <- function(x, field = "date") {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NA_character_)
  if (inherits(x, "Date") || inherits(x, "POSIXt")) return(format(as.Date(x[1])))
  s <- trimws(as.character(x[1]))
  if (!nzchar(s)) return(NA_character_)
  d <- suppressWarnings(as.Date(s, format = "%Y-%m-%d"))
  if (is.na(d) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s)) {
    .lcqc_abort("lcqc_db_rule", paste0("'", s, "' is not a date (YYYY-MM-DD) for ", field, "."), code = "date",
                field = field, value = s)
  }
  format(d)
}
.lcqc_db_nonnegnum <- function(x, field) {
  if (is.null(x) || !length(x) || is.na(x[1]) || (is.character(x) && !nzchar(trimws(x[1])))) return(NA_real_)
  v <- suppressWarnings(as.numeric(x[1]))
  if (is.na(v) || !is.finite(v) || v < 0) {
    .lcqc_abort("lcqc_db_rule", paste0("'", x[1], "' is not a number of zero or more for ", field, "."), code = "number",
                field = field, value = x[1])
  }
  v
}
.lcqc_db_posnum <- function(x, field) {
  if (is.null(x) || !length(x) || is.na(x[1]) || (is.character(x) && !nzchar(trimws(x[1])))) return(NA_real_)
  v <- suppressWarnings(as.numeric(x[1]))
  if (is.na(v) || !is.finite(v) || v <= 0) {
    .lcqc_abort("lcqc_db_rule", paste0("'", x[1], "' is not a positive number for ", field, "."), code = "number",
                field = field, value = x[1])
  }
  v
}
#Notes keep their line breaks; only control characters (other than new lines and tabs) go.
.lcqc_db_note <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NA_character_)
  s <- stringi::stri_replace_all_regex(enc2utf8(as.character(x[1])), "\\r\\n?", "\n")
  s <- stringi::stri_replace_all_regex(s, "[\\p{Cc}\\p{Cf}&&[^\\n\\t]]", "")
  s <- stringi::stri_trim_both(s)
  if (nzchar(s)) s else NA_character_
}
.lcqc_db_code <- function(x, codes, field) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NA_character_)
  s <- trimws(as.character(x[1]))
  if (!(s %in% codes)) {
    .lcqc_abort("lcqc_db_rule", paste0("'", s, "' is not a valid ", field, " (", paste(codes, collapse = ", "), ")."),
                code = "code", field = field, value = s)
  }
  s
}
.lcqc_db_reason <- function(reason) {
  r <- .lcqc_db_note(reason)
  if (is.na(r)) NULL else r
}
.lcqc_db_need_reason <- function(reason, what) {
  if (is.null(.lcqc_db_reason(reason))) {
    .lcqc_abort("lcqc_db_reason_needed", paste0("A reason is needed: ", what, "."), what = what)
  }
  invisible(TRUE)
}

#Check the names of 'values' against the allowed fields (aliases: line_id -> line and so on).
.lcqc_db_values <- function(values, fields, aliases = c(line_id = "line", product_id = "product", lot_id = "lot",
                                                        parent_lot_id = "parent_lot",
                                                        default_method_id = "default_method",
                                                        reference_analysis_id = "reference_analysis",
                                                        station = "packing_station")) {
  if (is.null(values)) values <- list()
  if (is.data.frame(values)) values <- as.list(values[1, , drop = FALSE])
  if (!is.list(values)) values <- as.list(values)
  nm <- names(values)
  if (length(values) && (is.null(nm) || any(!nzchar(nm)))) stop("'values' must be a named list.", call. = FALSE)
  hit <- nm %in% names(aliases)
  nm[hit] <- aliases[nm[hit]]
  names(values) <- nm
  bad <- setdiff(nm, fields)
  if (length(bad)) stop("Unknown field(s): ", paste(bad, collapse = ", "), ". Allowed: ", paste(fields, collapse = ", "),
                        call. = FALSE)
  values
}

#Whether two stored values are the same (NA = NULL).
.lcqc_same <- function(a, b) {
  na <- is.null(a) || !length(a) || is.na(a)
  nb <- is.null(b) || !length(b) || is.na(b)
  if (na || nb) return(na && nb)
  if (is.numeric(a) && is.numeric(b)) return(isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 0)))
  identical(enc2utf8(as.character(a)), enc2utf8(as.character(b)))
}

#Create (id NULL) or update a row inside a write. row: named list of column values (only the fields given). For an
#update only changed fields are written; row_version (when given) must match; unique keys are checked first so that a
#duplicate names the existing record. Logs 'create' (detail = the row) or 'update' (detail = field -> [old, new]).
#Returns list(id, created, changes).
.lcqc_db_save_row <- function(con, ctx, def, row, id = NULL, row_version = NULL, reason = NULL, extra = list(),
                              status = NULL, log = TRUE, check_unique = TRUE) {
  if (check_unique) .lcqc_db_unique_check(con, def, row, id)
  if (is.null(id)) {
    full <- c(row, list(created_at = ctx$at, created_by = ctx$login))
    if (!is.null(status)) full$status <- status
    new_id <- .lcqc_db_insert(con, def$table, full, ctx)
    if (log) {
      .lcqc_db_log(con, ctx, def$entity, new_id, "create", detail = c(row, if (!is.null(status)) list(status = status),
                                                                      extra), reason = reason,
                   to_status = status)
    }
    return(list(id = new_id, created = TRUE, changes = list()))
  }
  id <- .lcqc_id(id)
  old <- .lcqc_db_row(con, def, id)
  if (is.null(old)) .lcqc_db_not_found(def$entity, id)
  if (!is.null(row_version) && !isTRUE(as.numeric(row_version) == as.numeric(old$row_version))) {
    .lcqc_abort("lcqc_db_conflict", paste0("The ", gsub("_", " ", def$entity), " was changed on another computer; the ",
                                           "current values are shown."), entity = def$entity, id = id,
                current = old)
  }
  changes <- list()
  for (f in names(row)) if (!.lcqc_same(old[[f]], row[[f]])) changes[[f]] <- list(old[[f]], row[[f]])
  if (!length(changes)) return(list(id = id, created = FALSE, changes = list()))
  sets <- paste0(names(changes), " = ?", collapse = ", ")
  n <- DBI::dbExecute(con, sprintf("UPDATE %s SET %s, updated_at = ?, updated_by = ?, row_version = row_version + 1
                                    WHERE %s = ? AND row_version = ?", def$table, sets, def$id),
                      params = c(unname(lapply(row[names(changes)], .lcqc_param)),
                                 list(ctx$at, ctx$login, id, old$row_version)))
  if (n != 1L) {
    .lcqc_abort("lcqc_db_conflict", paste0("The ", gsub("_", " ", def$entity), " was changed meanwhile."),
                entity = def$entity, id = id)
  }
  if (log) .lcqc_db_log(con, ctx, def$entity, id, "update", detail = c(changes, extra), reason = reason)
  list(id = id, created = FALSE, changes = changes)
}

#Unique keys checked before writing, so that lcqc_db_duplicate carries the existing record ($existing).
.lcqc_db_unique_check <- function(con, def, row, id = NULL) {
  q <- switch(def$entity,
    product_line = list(sql = "line_id, name, created_at, created_by FROM product_line WHERE name = ? COLLATE NOCASE",
                        p = list(row$name), what = row$name),
    product = list(sql = "product_id, part_number, created_at, created_by FROM product WHERE part_key = ?",
                   p = list(row$part_key), what = row$part_number),
    method = list(sql = "method_id, name, created_at, created_by FROM test_method WHERE name = ? COLLATE NOCASE",
                  p = list(row$name), what = row$name),
    lot = list(sql = "lot_id, lot_number, created_at, created_by FROM lot WHERE lot_key = ?",
               p = list(row$lot_key), what = row$lot_number),
    column = list(sql = "column_id, serial, created_at, created_by FROM lc_column WHERE serial_key = ?",
                  p = list(row$serial_key), what = row$serial),
    instrument = list(sql = "instrument_id, name, created_at, created_by FROM instrument WHERE name = ? COLLATE NOCASE",
                      p = list(row$name), what = row$name),
    test_mix = list(sql = "test_mix_id, name, lot_number, created_at, created_by FROM test_mix
                           WHERE name = ? COLLATE NOCASE AND lot_number = ? COLLATE NOCASE",
                    p = list(row$name, row$lot_number), what = paste(row$name, row$lot_number)),
    NULL)
  if (is.null(q) || any(vapply(q$p, function(v) is.null(v) || is.na(v), logical(1)))) return(invisible(NULL))
  ex <- DBI::dbGetQuery(con, paste("SELECT", q$sql), params = lapply(q$p, .lcqc_param))
  if (!is.null(id)) ex <- ex[ex[[1]] != .lcqc_id(id), , drop = FALSE]
  if (nrow(ex)) {
    ev <- DBI::dbGetQuery(con, "SELECT computer FROM event WHERE entity = ? AND entity_id = ? AND action = 'create'
                                ORDER BY event_id LIMIT 1", params = list(def$entity, ex[[1]][1]))
    existing <- c(as.list(ex[1, , drop = FALSE]), list(computer = if (nrow(ev)) ev$computer else NA_character_))
    .lcqc_abort("lcqc_db_duplicate", paste0(q$what, " already exists, created by ", ex$created_by[1], " at ",
                                            ex$created_at[1], if (nrow(ev) && !is.na(ev$computer)) paste0(" on ", ev$computer),
                                            "."),
                table = def$table, columns = def$key, existing = existing, entity = def$entity)
  }
  invisible(NULL)
}

#The pattern of a product line for serials ("serial") or lots ("lot"): list(pattern, policy, line_id).
.lcqc_db_line_pattern <- function(con, line_id, what = c("serial", "lot")) {
  what <- match.arg(what)
  if (is.null(line_id) || is.na(line_id)) return(list(pattern = NA_character_, policy = "warn", line_id = NA))
  r <- DBI::dbGetQuery(con, sprintf("SELECT %s_pattern AS pattern, pattern_policy AS policy, name FROM product_line
                                     WHERE line_id = ?", what), params = list(.lcqc_id(line_id)))
  if (!nrow(r)) return(list(pattern = NA_character_, policy = "warn", line_id = NA))
  list(pattern = r$pattern, policy = r$policy, line_id = line_id, line = r$name)
}

#Pattern check of one identifier: TRUE when it matches; otherwise refused ('refuse') or, for 'warn', refused unless
#accepted (lcqc_db_pattern with $policy). Returns pattern_ok (1/0).
.lcqc_db_pattern_gate <- function(x, pat, accept, what) {
  if (is.na(pat$pattern) || isTRUE(lcqc_pattern_check(x, pat$pattern))) return(1L)
  if (identical(pat$policy, "refuse") || !isTRUE(accept)) {
    .lcqc_abort("lcqc_db_pattern", paste0("The ", what, " '", x, "' does not match the pattern ", pat$pattern,
                                          " of the line", if (!is.null(pat$line)) paste0(" ", pat$line),
                                          if (identical(pat$policy, "refuse")) " (refused)." else
                                            " (confirm to store it anyway)."),
                policy = pat$policy, pattern = pat$pattern, value = x)
  }
  0L
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Product lines, products, lots
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Create or edit registry records
#'
#' @description Create (\code{id = NULL}) or edit (\code{id} given) a product line, product, lot, column, instrument
#' or test mix in the LCQC database.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param values A named \code{list} of the fields to set (see \strong{Details}); fields not given are left unchanged
#' when editing. Linked records (line, product, lot, method) are given by id (a number) or by name / number (text).
#' @param id \code{NULL} to create a record, or the id of the record to edit (for \code{lcqc_db_column_save}: also
#' the serial number).
#' @param row_version When editing: the \code{row_version} the user's form was filled from. If the record was changed
#' meanwhile (on another computer), \code{lcqc_db_conflict} is raised and nothing is saved. \code{NULL} skips the check.
#' @param reason A reason for the change. Needed to edit a product that has columns or a column that has analyses, to
#' create a lot under a line with a blocked lot, and so on (\code{lcqc_db_reason_needed} otherwise).
#' @param properties For \code{lcqc_db_lot_save}: the lot's own data (its CoA), as a \code{data.frame} with the
#' columns \code{name}, \code{value_num} and/or \code{value_text}, and optionally \code{unit} and \code{method}; or a
#' named \code{list} of values. A property with neither value is removed.
#' @param accept_pattern \code{TRUE} to store a lot number that does not match the lot pattern of its line when the
#' line's policy is \code{"warn"} (it is stored with \code{pattern_ok = 0}).
#' @param table For \code{lcqc_db_register_save}: \code{"instrument"} or \code{"test_mix"}.
#'
#' @return The id of the record, invisibly.
#'
#' @details Fields:
#' \describe{
#'   \item{Product line}{\code{name}, \code{serial_pattern}, \code{lot_pattern} (templates or \code{"re:<regex>"},
#'   see \code{\link{lcqc_pattern_regex}}), \code{pattern_policy} (\code{"warn"} or \code{"refuse"}), \code{notes}.}
#'   \item{Product}{\code{part_number}, \code{name}, \code{line}, \code{phase}, \code{length_mm}, \code{id_mm},
#'   \code{particle_um}, \code{pore_A}, \code{hardware}, \code{default_method}, \code{reference_analysis},
#'   \code{notes}, and (printed on certificates, LCQC 1.4.0) \code{storage_solvent} (the shipping solvent) and
#'   \code{usp_class} (the USP L-designation of the phase, e.g. \code{"L1"}).}
#'   \item{Lot}{\code{lot_number}, \code{kind} (\code{"media"} or \code{"packing"}), \code{parent_lot}, \code{line},
#'   \code{material}, \code{manufactured_on}, \code{supplier}, \code{supplier_lot}, \code{notes}.}
#'   \item{Column}{\code{serial}, \code{product}, \code{lot}, \code{packed_on}, \code{packing_station},
#'   \code{packed_by}, \code{hardware_lot}, \code{notes}.}
#'   \item{Instrument}{\code{name}, \code{model}, \code{serial_no}, \code{location}, \code{match_text} (one name per
#'   line, matched against the instrument name in the raw files and the file name), \code{notes}, and (LCQC 1.4.0)
#'   \code{qualified_until} (the date its qualification is valid until) and \code{qualification_ref} (the OQ/PQ
#'   report number, printed on certificates), and (LCQC 1.5.0, database schema 3) the instrument's own band broadening,
#'   measured with a zero-dead-volume union in place of the column (\code{\link{lcqc_system_dispersion}}):
#'   \code{ec_volume_ul} (extra-column volume, uL), \code{ec_variance_ul2} (extra-column variance, uL^2),
#'   \code{ec_flow_ml_min} (the flow rate it was measured at) and \code{ec_measured_on} (the date). See
#'   \code{\link{lcqc_db_instrument_dispersion}}.}
#'   \item{Test mix}{\code{name}, \code{lot_number}, \code{expires_on}, \code{composition}, \code{notes}.}
#' }
#' Statuses are changed with \code{\link{lcqc_db_set_status}}, never here. Dates are \code{Date} values or
#' \code{"YYYY-MM-DD"}. Identifiers and names are trimmed and cleaned of control characters and stored as typed; serial,
#' lot and part numbers are unique by their key (\code{\link{lcqc_key}}: letter case, dashes and spaces ignored), so a
#' duplicate raises \code{lcqc_db_duplicate} with the existing record in \code{$existing}. A serial or lot number that
#' does not match the pattern of its line raises \code{lcqc_db_pattern} (with \code{$policy}).
#'
#' Every change is recorded as an event with the old and new values, who, when and the reason.
#'
#' @seealso \code{\link{lcqc_db_columns_add}}, \code{\link{lcqc_db_set_status}}, \code{\link{lcqc_db_get}}
#' @export
lcqc_db_line_save <- function(db, values, id = NULL, row_version = NULL, reason = NULL) {
  values <- .lcqc_db_values(values, c("name", "serial_pattern", "lot_pattern", "pattern_policy", "notes"))
  row <- list()
  if ("name" %in% names(values)) row$name <- .lcqc_clean_text(values$name)
  for (f in c("serial_pattern", "lot_pattern")) {
    if (f %in% names(values)) {
      p <- .lcqc_clean_text(values[[f]])
      if (!is.na(p)) lcqc_pattern_regex(p)
      row[[f]] <- p
    }
  }
  if ("pattern_policy" %in% names(values)) {
    row$pattern_policy <- .lcqc_db_code(values$pattern_policy, lcqc_db_codes()$pattern_policy, "pattern policy")
    if (is.na(row$pattern_policy)) row$pattern_policy <- "warn"
  }
  if ("notes" %in% names(values)) row$notes <- .lcqc_db_note(values$notes)
  if (is.null(id) && (is.null(row$name) || is.na(row$name))) stop("A product line needs a name.", call. = FALSE)
  if (!is.null(id) && "name" %in% names(row) && is.na(row$name)) stop("The name cannot be empty.", call. = FALSE)
  res <- lcqc_db_write(db, function(con, ctx) {
    id2 <- if (is.null(id)) NULL else .lcqc_db_find_id(con, "product_line", id)
    .lcqc_db_save_row(con, ctx, .lcqc_db_entity("product_line"), row, id2, row_version, .lcqc_db_reason(reason))
  }, reason = reason)
  invisible(res$id)
}

#' @rdname lcqc_db_line_save
#' @export
lcqc_db_product_save <- function(db, values, id = NULL, row_version = NULL, reason = NULL) {
  values <- .lcqc_db_values(values, c("part_number", "name", "line", "phase", "length_mm", "id_mm", "particle_um",
                                      "pore_A", "hardware", "default_method", "reference_analysis", "notes",
                                      "storage_solvent", "usp_class"))
  row <- list()
  if ("part_number" %in% names(values)) {
    row$part_number <- .lcqc_clean_text(values$part_number)
    if (is.na(row$part_number)) stop("A product needs a part number.", call. = FALSE)
    row$part_key <- lcqc_key(row$part_number)
  }
  if ("name" %in% names(values)) row$name <- .lcqc_clean_text(values$name)
  for (f in c("phase", "hardware", "storage_solvent", "usp_class")) {
    if (f %in% names(values)) row[[f]] <- .lcqc_clean_text(values[[f]])
  }
  for (f in c("length_mm", "id_mm", "particle_um", "pore_A")) {
    if (f %in% names(values)) row[[f]] <- .lcqc_db_posnum(values[[f]], f)
  }
  if ("notes" %in% names(values)) row$notes <- .lcqc_db_note(values$notes)
  if (is.null(id)) {
    if (is.null(row$part_number)) stop("A product needs a part number.", call. = FALSE)
    if (is.null(row$name) || is.na(row$name)) row$name <- row$part_number
  }
  res <- lcqc_db_write(db, function(con, ctx) {
    if ("line" %in% names(values)) row$line_id <- .lcqc_db_find_id(con, "product_line", values$line, required = FALSE)
    if ("default_method" %in% names(values)) {
      row$default_method_id <- .lcqc_db_find_id(con, "method", values$default_method, required = FALSE)
    }
    if ("reference_analysis" %in% names(values)) {
      row$reference_analysis_id <- .lcqc_db_find_id(con, "analysis", values$reference_analysis, required = FALSE)
    }
    id2 <- if (is.null(id)) NULL else .lcqc_db_find_id(con, "product", id)
    if (!is.null(id2)) {
      n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM lc_column WHERE product_id = ?", params = list(id2))$n
      old <- .lcqc_db_row(con, .lcqc_db_entity("product"), id2)
      changed <- any(!mapply(.lcqc_same, old[names(row)], row))
      if (n > 0 && changed) .lcqc_db_need_reason(reason, "the product has columns")
    }
    .lcqc_db_save_row(con, ctx, .lcqc_db_entity("product"), row, id2, row_version, .lcqc_db_reason(reason))
  }, reason = reason)
  invisible(res$id)
}

#Lot properties: data.frame(name, value_num, value_text, unit, method) or a named list of values.
.lcqc_db_properties <- function(properties) {
  if (is.null(properties)) return(NULL)
  if (!is.data.frame(properties)) {
    if (!is.list(properties) && !is.atomic(properties)) stop("'properties' must be a data.frame or a named list.",
                                                              call. = FALSE)
    nm <- names(properties)
    if (is.null(nm) || any(!nzchar(nm))) stop("'properties' must be named.", call. = FALSE)
    v <- lapply(properties, function(x) if (is.null(x) || !length(x)) NA else x[[1]])
    num <- vapply(v, function(x) is.numeric(x) && !is.na(x), logical(1))
    properties <- data.frame(name = nm, value_num = ifelse(num, vapply(v, function(x) suppressWarnings(as.numeric(x)),
                                                                       numeric(1)), NA_real_),
                             value_text = ifelse(num, NA_character_, vapply(v, function(x) if (is.na(x)) NA_character_
                                                                            else as.character(x), character(1))),
                             stringsAsFactors = FALSE)
  }
  p <- properties
  if (is.null(p$name)) stop("'properties' needs a column 'name'.", call. = FALSE)
  n <- nrow(p)
  col <- function(f, fun) if (is.null(p[[f]])) rep(NA, n) else fun(p[[f]])
  out <- data.frame(name = .lcqc_clean_text(p$name),
                    value_num = col("value_num", function(x) suppressWarnings(as.numeric(x))),
                    value_text = col("value_text", .lcqc_clean_text),
                    unit = col("unit", .lcqc_clean_text), method = col("method", .lcqc_clean_text),
                    stringsAsFactors = FALSE)
  if (anyNA(out$name)) stop("Every lot property needs a name.", call. = FALSE)
  out
}

#' @rdname lcqc_db_line_save
#' @export
lcqc_db_lot_save <- function(db, values, id = NULL, row_version = NULL, properties = NULL, accept_pattern = FALSE,
                             reason = NULL) {
  values <- .lcqc_db_values(values, c("lot_number", "kind", "parent_lot", "line", "material", "manufactured_on",
                                      "supplier", "supplier_lot", "notes"))
  props <- .lcqc_db_properties(properties)
  row <- list()
  if ("lot_number" %in% names(values)) {
    row$lot_number <- .lcqc_clean_text(values$lot_number)
    if (is.na(row$lot_number)) stop("A lot needs a lot number.", call. = FALSE)
    row$lot_key <- lcqc_key(row$lot_number)
  }
  if (is.null(id) && is.null(row$lot_number)) stop("A lot needs a lot number.", call. = FALSE)
  if ("kind" %in% names(values)) {
    row$kind <- .lcqc_db_code(values$kind, lcqc_db_codes()$lot_kind, "lot kind")
    if (is.na(row$kind)) row$kind <- "media"
  }
  for (f in c("material", "supplier", "supplier_lot")) if (f %in% names(values)) row[[f]] <- .lcqc_clean_text(values[[f]])
  if ("manufactured_on" %in% names(values)) row$manufactured_on <- .lcqc_db_date(values$manufactured_on, "manufactured_on")
  if ("notes" %in% names(values)) row$notes <- .lcqc_db_note(values$notes)
  res <- lcqc_db_write(db, function(con, ctx) {
    def <- .lcqc_db_entity("lot")
    id2 <- if (is.null(id)) NULL else .lcqc_db_find_id(con, "lot", id)
    old <- if (is.null(id2)) NULL else .lcqc_db_row(con, def, id2)
    if ("line" %in% names(values)) row$line_id <- .lcqc_db_find_id(con, "product_line", values$line, required = FALSE)
    if ("parent_lot" %in% names(values)) {
      row$parent_lot_id <- .lcqc_db_find_id(con, "lot", values$parent_lot, required = FALSE)
      if (!is.null(id2) && isTRUE(row$parent_lot_id == id2)) {
        .lcqc_abort("lcqc_db_rule", "A lot cannot be its own parent.", code = "check")
      }
    }
    number <- row$lot_number %||% old$lot_number
    line <- if ("line_id" %in% names(row)) row$line_id else old$line_id
    if (is.null(old) || !.lcqc_same(old$lot_key, lcqc_key(number)) || !.lcqc_same(old$line_id, line)) {
      ok <- .lcqc_db_pattern_gate(number, .lcqc_db_line_pattern(con, line, "lot"), accept_pattern, "lot number")
      row$pattern_ok <- ok
    }
    r <- .lcqc_db_save_row(con, ctx, def, row, id2, row_version, .lcqc_db_reason(reason),
                           status = if (is.null(id2)) "open" else NULL)
    if (!is.null(props) && nrow(props)) .lcqc_db_lot_properties(con, ctx, r$id, props, reason)
    r
  }, reason = reason)
  invisible(res$id)
}

#Write lot properties (upsert; neither value -> remove) and log one 'update' event with the changes.
.lcqc_db_lot_properties <- function(con, ctx, lot_id, props, reason = NULL) {
  old <- DBI::dbGetQuery(con, "SELECT * FROM lot_property WHERE lot_id = ?", params = list(lot_id))
  changes <- list()
  for (i in seq_len(nrow(props))) {
    p <- props[i, ]
    o <- old[old$name == p$name, , drop = FALSE]
    oldv <- if (nrow(o)) list(value_num = o$value_num, value_text = o$value_text, unit = o$unit, method = o$method) else NULL
    if (is.na(p$value_num) && is.na(p$value_text)) {
      if (nrow(o)) {
        DBI::dbExecute(con, "DELETE FROM lot_property WHERE lot_id = ? AND name = ?", params = list(lot_id, p$name))
        changes[[paste0("property:", p$name)]] <- list(oldv, NULL)
      }
      next
    }
    newv <- list(value_num = p$value_num, value_text = p$value_text, unit = p$unit, method = p$method)
    if (!is.null(oldv) && all(mapply(.lcqc_same, oldv, newv))) next
    DBI::dbExecute(con, "INSERT INTO lot_property (lot_id, name, value_num, value_text, unit, method, updated_at,
                         updated_by) VALUES (?, ?, ?, ?, ?, ?, ?, ?)
                         ON CONFLICT(lot_id, name) DO UPDATE SET value_num = excluded.value_num,
                         value_text = excluded.value_text, unit = excluded.unit, method = excluded.method,
                         updated_at = excluded.updated_at, updated_by = excluded.updated_by",
                   params = list(lot_id, p$name, p$value_num, p$value_text, p$unit, p$method, ctx$at, ctx$login))
    changes[[paste0("property:", p$name)]] <- list(oldv, newv)
  }
  if (length(changes)) .lcqc_db_log(con, ctx, "lot", lot_id, "update", detail = changes, reason = .lcqc_db_reason(reason))
  invisible(length(changes))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Columns
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Product and lot checks for new columns (inside a write): returns list(product, lot, line_id); raises for a retired
#product, a closed lot, or a blocked lot (or blocked parent) without a reason.
.lcqc_db_column_targets <- function(con, product, lot, reason, lot_required = TRUE) {
  pid <- .lcqc_db_find_id(con, "product", product)
  p <- DBI::dbGetQuery(con, "SELECT product_id, part_number, status, line_id FROM product WHERE product_id = ?",
                       params = list(pid))
  if (p$status != "active") {
    .lcqc_abort("lcqc_db_rule", paste0("The product ", p$part_number, " is retired: no new columns."),
                code = "product_retired", product_id = pid)
  }
  lid <- .lcqc_db_find_id(con, "lot", lot, required = lot_required)
  if (!is.na(lid)) {
    l <- DBI::dbGetQuery(con, "SELECT l.lot_number, l.status, pl.status AS parent_status FROM lot l
                               LEFT JOIN lot pl ON pl.lot_id = l.parent_lot_id WHERE l.lot_id = ?", params = list(lid))
    if (l$status == "closed") {
      .lcqc_abort("lcqc_db_rule", paste0("The lot ", l$lot_number, " is closed: reopen it first."),
                  code = "lot_closed", lot_id = lid)
    }
    if (l$status == "blocked" || identical(l$parent_status, "blocked")) {
      .lcqc_db_need_reason(reason, paste0("the lot ", l$lot_number, " is blocked"))
    }
  }
  list(product = pid, lot = lid, line_id = p$line_id, part_number = p$part_number)
}

#' @title Add columns
#'
#' @description Registers new packed columns (one per serial number) of a product from a lot, in one transaction.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param serials A \code{character} vector of serial numbers (for example from \code{\link{lcqc_serial_range}}).
#' @param product The product (SKU): its id or part number.
#' @param lot The lot the columns were packed from: its id or lot number.
#' @param packed_on The packing date (\code{Date} or \code{"YYYY-MM-DD"}; default today).
#' @param station,hardware_lot,packed_by Optional packing station, hardware lot and who packed them (one value for all
#' columns).
#' @param accept_pattern \code{TRUE} to register serial numbers that do not match the serial pattern of the product's
#' line when its policy is \code{"warn"} (stored with \code{pattern_ok = 0}).
#' @param reason A reason, needed when the lot (or its parent lot) is blocked.
#'
#' @return A \code{data.frame} with one row per serial: \code{serial} (as cleaned), \code{column_id} (\code{NA} when
#' not added), \code{ok} and \code{problem} (\code{NA}, or a code: \code{"empty"}, \code{"duplicate_input"},
#' \code{"exists"}, \code{"pattern"} (not matching under a \code{"warn"} policy without \code{accept_pattern}) or
#' \code{"pattern_refused"}).
#'
#' @details Columns start as \code{"packed"}. A retired product or a closed lot refuses the whole call
#' (\code{lcqc_db_rule} with \code{$code} \code{"product_retired"} or \code{"lot_closed"}); a blocked lot needs a reason
#' (\code{lcqc_db_reason_needed}). Serials with a problem are skipped and reported; the others are added. Serial
#' numbers are unique across the company, by their key (\code{\link{lcqc_key}}).
#'
#' @seealso \code{\link{lcqc_serial_range}}, \code{\link{lcqc_db_column_save}}
#' @export
lcqc_db_columns_add <- function(db, serials, product, lot, packed_on = Sys.Date(), station = NULL, hardware_lot = NULL,
                                packed_by = NULL, accept_pattern = FALSE, reason = NULL) {
  serials <- .lcqc_clean_text(as.character(serials))
  packed_on <- .lcqc_db_date(packed_on, "packed_on")
  station <- .lcqc_clean_text(station)[1]
  hardware_lot <- .lcqc_clean_text(hardware_lot)[1]
  packed_by <- .lcqc_clean_text(packed_by)[1]
  if (missing(lot)) lot <- NULL
  lcqc_db_write(db, function(con, ctx) {
    tg <- .lcqc_db_column_targets(con, product, lot, reason)
    pat <- .lcqc_db_line_pattern(con, tg$line_id, "serial")
    keys <- lcqc_key(serials)
    out <- data.frame(serial = serials, column_id = NA_real_, ok = FALSE, problem = NA_character_,
                      stringsAsFactors = FALSE)
    def <- .lcqc_db_entity("column")
    for (i in seq_along(serials)) {
      s <- serials[i]
      if (is.na(s) || is.na(keys[i])) {
        out$problem[i] <- "empty"
        next
      }
      if (i > 1L && keys[i] %in% keys[seq_len(i - 1L)]) {
        out$problem[i] <- "duplicate_input"
        next
      }
      if (DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM lc_column WHERE serial_key = ?", params = list(keys[i]))$n) {
        out$problem[i] <- "exists"
        next
      }
      pok <- 1L
      if (!is.na(pat$pattern) && !isTRUE(lcqc_pattern_check(s, pat$pattern))) {
        if (identical(pat$policy, "refuse")) {
          out$problem[i] <- "pattern_refused"
          next
        }
        if (!isTRUE(accept_pattern)) {
          out$problem[i] <- "pattern"
          next
        }
        pok <- 0L
      }
      row <- list(serial = s, serial_key = keys[i], product_id = tg$product, lot_id = tg$lot, packed_on = packed_on,
                  packing_station = station, packed_by = packed_by, hardware_lot = hardware_lot,
                  hardware_key = lcqc_key(hardware_lot), pattern_ok = pok)
      r <- .lcqc_db_save_row(con, ctx, def, row, reason = .lcqc_db_reason(reason), status = "packed")
      out$column_id[i] <- r$id
      out$ok[i] <- TRUE
    }
    out
  }, reason = reason)
}

#' @rdname lcqc_db_line_save
#' @export
lcqc_db_column_save <- function(db, values, id, row_version, reason = NULL) {
  values <- .lcqc_db_values(values, c("serial", "product", "lot", "packed_on", "packing_station", "packed_by",
                                      "hardware_lot", "notes"))
  if (missing(row_version)) row_version <- NULL
  row <- list()
  if ("serial" %in% names(values)) {
    row$serial <- .lcqc_clean_text(values$serial)
    if (is.na(row$serial)) stop("The serial number cannot be empty.", call. = FALSE)
    row$serial_key <- lcqc_key(row$serial)
  }
  if ("packed_on" %in% names(values)) row$packed_on <- .lcqc_db_date(values$packed_on, "packed_on")
  for (f in c("packing_station", "packed_by")) if (f %in% names(values)) row[[f]] <- .lcqc_clean_text(values[[f]])
  if ("hardware_lot" %in% names(values)) {
    row$hardware_lot <- .lcqc_clean_text(values$hardware_lot)
    row$hardware_key <- lcqc_key(row$hardware_lot)
  }
  if ("notes" %in% names(values)) row$notes <- .lcqc_db_note(values$notes)
  res <- lcqc_db_write(db, function(con, ctx) {
    def <- .lcqc_db_entity("column")
    id2 <- .lcqc_db_find_id(con, "column", id)
    old <- .lcqc_db_row(con, def, id2)
    if ("product" %in% names(values)) row$product_id <- .lcqc_db_find_id(con, "product", values$product)
    if ("lot" %in% names(values)) row$lot_id <- .lcqc_db_find_id(con, "lot", values$lot, required = FALSE)
    changed <- names(row)[!mapply(.lcqc_same, old[names(row)], row)]
    if (!length(changed)) return(list(id = id2))
    n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM analysis WHERE column_id = ?", params = list(id2))$n
    if (n > 0) .lcqc_db_need_reason(reason, "the column has analyses")
    if (any(c("product_id", "lot_id") %in% changed)) {
      .lcqc_db_column_targets(con, row$product_id %||% old$product_id, if ("lot_id" %in% names(row)) row$lot_id
                              else old$lot_id, reason, lot_required = FALSE)
    }
    if ("serial" %in% changed || "product_id" %in% changed) {
      pid <- row$product_id %||% old$product_id
      line <- DBI::dbGetQuery(con, "SELECT line_id FROM product WHERE product_id = ?", params = list(pid))$line_id
      row$pattern_ok <- .lcqc_db_pattern_gate(row$serial %||% old$serial, .lcqc_db_line_pattern(con, line, "serial"),
                                              accept = TRUE, "serial number")
    }
    r <- .lcqc_db_save_row(con, ctx, def, row, id2, row_version, .lcqc_db_reason(reason), log = FALSE)
    detail <- r$changes
    if ("serial" %in% names(r$changes)) {
      #the serial is part of the record manifest of its analyses (1.7): their record hashes change with it
      aids <- DBI::dbGetQuery(con, "SELECT analysis_id FROM analysis WHERE column_id = ? ORDER BY analysis_id",
                              params = list(id2))$analysis_id
      rh <- lapply(aids, function(a) .lcqc_db_record_rehash(con, ctx, a))
      if (length(aids)) {
        detail$record_sha256 <- stats::setNames(lapply(rh, function(h) list(h$old, h$new)), paste0("A", aids))
      }
    }
    if (length(r$changes)) .lcqc_db_log(con, ctx, "column", id2, "update", detail = detail, reason = .lcqc_db_reason(reason))
    r
  }, reason = reason)
  invisible(res$id)
}

#' @rdname lcqc_db_line_save
#' @export
lcqc_db_register_save <- function(db, table = c("instrument", "test_mix"), values, id = NULL, row_version = NULL) {
  table <- match.arg(table)
  if (table == "instrument") {
    values <- .lcqc_db_values(values, c("name", "model", "serial_no", "location", "match_text", "notes",
                                        "qualified_until", "qualification_ref", "ec_volume_ul", "ec_variance_ul2",
                                        "ec_flow_ml_min", "ec_measured_on"))
  } else {
    values <- .lcqc_db_values(values, c("name", "lot_number", "expires_on", "composition", "notes"))
  }
  row <- list()
  for (f in intersect(names(values), c("name", "model", "serial_no", "location", "lot_number", "composition",
                                       "qualification_ref"))) {
    row[[f]] <- .lcqc_clean_text(values[[f]])
  }
  if ("match_text" %in% names(values)) {
    # (an empty match text is NA: LCQC 1.4.0 and 1.5.0 pasted it into the text "NA", which detection then found in every
    # name containing "na")
    mt <- as.character(unlist(values$match_text))
    mt <- mt[!is.na(mt)]
    m <- .lcqc_db_note(if (length(mt)) paste(mt, collapse = "\n") else NA_character_)
    if (!is.na(m)) {
      l <- unique(.lcqc_clean_text(strsplit(m, "\n", fixed = TRUE)[[1]]))
      m <- if (length(l <- l[!is.na(l)])) paste(l, collapse = "\n") else NA_character_
    }
    row$match_text <- m
  }
  if ("expires_on" %in% names(values)) row$expires_on <- .lcqc_db_date(values$expires_on, "expires_on")
  if ("qualified_until" %in% names(values)) {
    row$qualified_until <- .lcqc_db_date(values$qualified_until, "qualified_until")
  }
  if ("notes" %in% names(values)) row$notes <- .lcqc_db_note(values$notes)
  #(LCQC 1.5.0: the instrument's extra-column volume and variance; zero is allowed, a blank clears them)
  for (f in intersect(names(values), c("ec_volume_ul", "ec_variance_ul2"))) row[[f]] <- .lcqc_db_nonnegnum(values[[f]], f)
  if ("ec_flow_ml_min" %in% names(values)) row$ec_flow_ml_min <- .lcqc_db_posnum(values$ec_flow_ml_min, "ec_flow_ml_min")
  if ("ec_measured_on" %in% names(values)) row$ec_measured_on <- .lcqc_db_date(values$ec_measured_on, "ec_measured_on")
  need <- if (table == "instrument") "name" else c("name", "lot_number")
  for (f in need) {
    if ((is.null(id) && (is.null(row[[f]]) || is.na(row[[f]]))) || (!is.null(row[[f]]) && is.na(row[[f]]))) {
      stop("A ", gsub("_", " ", table), " needs a ", gsub("_", " ", f), ".", call. = FALSE)
    }
  }
  res <- lcqc_db_write(db, function(con, ctx) {
    if (any(startsWith(names(row), "ec_")) && !isTRUE(.lcqc_con_schema(con) >= 3L)) {
      .lcqc_abort("lcqc_db_rule", "This database has no place for the instrument's extra-column values: upgrade it first.",
                  code = "schema", needs = 3L)
    }
    def <- .lcqc_db_entity(table)
    id2 <- if (is.null(id)) NULL else .lcqc_db_find_id(con, table, id)
    if (!is.null(id2) && table == "test_mix") {
      old <- .lcqc_db_row(con, def, id2)
      row2 <- row
      row2$name <- row$name %||% old$name
      row2$lot_number <- row$lot_number %||% old$lot_number
      .lcqc_db_unique_check(con, def, row2, id2)
    }
    .lcqc_db_save_row(con, ctx, def, row, id2, row_version)
  })
  invisible(res$id)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Status changes
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The allowed transition row (or abort lcqc_db_transition): modes = the modes this caller may use.
.lcqc_db_transition_row <- function(con, status_entity, from, to, modes = "manual") {
  tr <- DBI::dbGetQuery(con, "SELECT mode, needs_reason FROM status_transition WHERE entity = ? AND from_status = ?
                              AND to_status = ?", params = list(status_entity, from, to))
  if (!nrow(tr) || !(tr$mode %in% modes)) {
    .lcqc_abort("lcqc_db_transition", paste0("The status cannot change from ", from, " to ", to,
                                             if (nrow(tr)) paste0(" this way (", tr$mode, ")"), "."),
                code = "status_change", entity = status_entity, from = from, to = to)
  }
  tr
}

#' @title Change the status of a record
#'
#' @description Makes a manual status change of a column, lot, method version, product, product line, instrument or
#' test mix, if the database's table of allowed transitions permits it.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param entity \code{"column"}, \code{"lot"}, \code{"method_version"}, \code{"product"}, \code{"product_line"},
#' \code{"instrument"} or \code{"test_mix"}.
#' @param id The record: its id, or its serial / lot number / part number / name.
#' @param to The new status (see \code{\link{lcqc_db_codes}}).
#' @param reason The reason; required for most changes (see \code{\link{lcqc_db_allowed_status}}).
#' @param row_version Optional \code{row_version} from the user's screen (\code{lcqc_db_conflict} when it changed).
#'
#' @return The id of the record, invisibly.
#'
#' @details Only transitions of mode \code{"manual"} are made here; automatic ones follow the analyses, shipping uses
#' \code{\link{lcqc_db_ship}} and repacking \code{\link{lcqc_db_repack}}. A shipped column marked \code{"returned"}
#' goes through \code{\link{lcqc_db_return}} and one set back to \code{"passed"} through \code{\link{lcqc_db_unship}}.
#' A method version goes through \code{\link{lcqc_db_method_version_status}}. A column can be voided only when it has
#' no analyses (the fix for a mistyped serial number). A refused change raises \code{lcqc_db_transition}, a missing
#' reason \code{lcqc_db_reason_needed}. The change is recorded as an event (\code{status}) with the reason.
#'
#' @seealso \code{\link{lcqc_db_allowed_status}}
#' @export
lcqc_db_set_status <- function(db, entity, id, to, reason = NULL, row_version = NULL) {
  def <- .lcqc_db_entity(entity)
  if (is.na(def$status)) stop("The entity ", entity, " has no status.", call. = FALSE)
  to <- as.character(to)
  if (def$entity == "method_version") return(lcqc_db_method_version_status(db, id, to, reason))
  if (def$entity == "column") {
    cur <- lcqc_db_read(db, function(con) {
      i <- .lcqc_db_find_id(con, "column", id)
      DBI::dbGetQuery(con, "SELECT column_id, serial, status FROM lc_column WHERE column_id = ?", params = list(i))
    })
    if (cur$status == "shipped" && to == "returned") {
      return(invisible(lcqc_db_return(db, cur$serial, reason = reason)))
    }
    if (cur$status == "shipped" && to == "passed") return(invisible(lcqc_db_unship(db, cur$serial, reason = reason)))
  }
  res <- lcqc_db_write(db, function(con, ctx) {
    id2 <- .lcqc_db_find_id(con, def$entity, id)
    old <- .lcqc_db_row(con, def, id2)
    if (!is.null(row_version) && !isTRUE(as.numeric(row_version) == as.numeric(old$row_version))) {
      .lcqc_abort("lcqc_db_conflict", "The record was changed on another computer; the current values are shown.",
                  entity = def$entity, id = id2, current = old)
    }
    if (identical(old$status, to)) return(id2)
    tr <- .lcqc_db_transition_row(con, def$status, old$status, to)
    if (isTRUE(tr$needs_reason == 1)) .lcqc_db_need_reason(reason, paste0("status ", old$status, " -> ", to))
    if (def$entity == "column" && to == "void") {
      n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM analysis WHERE column_id = ?", params = list(id2))$n
      if (n > 0) .lcqc_abort("lcqc_db_rule", "A column with analyses cannot be voided; scrap it instead.",
                             code = "void_with_analyses", column_id = id2)
    }
    DBI::dbExecute(con, sprintf("UPDATE %s SET status = ?, updated_at = ?, updated_by = ?, row_version = row_version + 1
                                 WHERE %s = ?", def$table, def$id), params = list(to, ctx$at, ctx$login, id2))
    .lcqc_db_log(con, ctx, def$entity, id2, "status", from_status = old$status, to_status = to,
                 reason = .lcqc_db_reason(reason))
    id2
  }, reason = reason)
  invisible(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Shipping, return, undo, attention, repack (1.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The deciding analysis of a column: list(analysis_id, verdict, n_analyses).
.lcqc_db_deciding <- function(con, column_id) {
  r <- DBI::dbGetQuery(con, "SELECT l.analysis_id, a.verdict, l.n_analyses FROM v_column_latest l
                             LEFT JOIN analysis a ON a.analysis_id = l.analysis_id WHERE l.column_id = ?",
                       params = list(column_id))
  if (!nrow(r)) return(list(analysis_id = NA_integer_, verdict = NA_character_, n_analyses = 0))
  list(analysis_id = if (is.na(r$analysis_id)) NA_integer_ else .lcqc_id(r$analysis_id), verdict = r$verdict,
       n_analyses = r$n_analyses)
}

#A column row for a status action, by serial (or id), inside a transaction.
.lcqc_db_column_for <- function(con, serial) {
  id <- .lcqc_db_find_id(con, "column", serial)
  as.list(DBI::dbGetQuery(con, "SELECT * FROM lc_column WHERE column_id = ?", params = list(id))[1, , drop = FALSE])
}

#' @title Ship, return and undo shipping of columns
#'
#' @description \code{lcqc_db_ship()} records that columns were shipped against an order or delivery reference.
#' \code{lcqc_db_return()} records that a shipped column came back, \code{lcqc_db_unship()} undoes a shipment entered
#' by mistake, \code{lcqc_db_attention_resolve()} closes the attention flag of a column, and \code{lcqc_db_repack()}
#' puts a returned or failed column back to \code{"packed"} (it keeps its serial number).
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param serials,serial Serial number(s) (or column ids).
#' @param order_ref The order or delivery reference (free text, required).
#' @param shipped_on,returned_on,packed_on Dates (\code{Date} or \code{"YYYY-MM-DD"}; default today).
#' @param return_ref An optional RMA or complaint reference (searchable).
#' @param reason The reason: required for a return, an undo, closing an attention flag and a repack, and to ship a
#' returned column again.
#' @param lot,station For \code{lcqc_db_repack()}: optionally the lot and packing station of the repacking.
#'
#' @return \code{lcqc_db_ship()}: a \code{data.frame} with \code{serial}, \code{column_id}, \code{ok} and
#' \code{problem} (\code{NA} or a code: \code{"not_found"}, \code{"duplicate_input"}, \code{"already_shipped"},
#' \code{"not_passed"} (status not passed/returned, or the latest current verdict is not pass), \code{"lot_blocked"}
#' (the lot or its parent lot is blocked), \code{"attention"} (an attention flag is open) or \code{"reason_needed"}
#' (a returned column is shipped again without a reason), and from LCQC 1.4.0 the ship gate: \code{"no_certificate"}
#' (the column has no issued column certificate), \code{"certificate_review"} (its certificate no longer matches the
#' record: reissue or void it) or \code{"no_template"} (no approved certificate template at all: set one up)). The
#' others return the column id invisibly.
#'
#' @details Every shipment is a row of its own (table \code{shipment}), never overwritten: re-shipping a returned
#' column adds a row, a return fills the return date, RMA reference and reason of the open shipment, and an undo marks
#' it (the row stays). The column's \code{order_ref} and \code{shipped_on} mirror the open shipment. The trace report
#' and the recall list therefore find every order a column was ever shipped against.
#'
#' A column always ships with a certificate (design/phase3_certificates_spec.md 5.9, decision Q4): on every product
#' line, a column without an issued certificate (\code{\link{lcqc_db_certificate_request}},
#' \code{\link{lcqc_db_certificate_approve}}), or whose certificate's basis changed after issue, is refused; there is
#' no policy and no way to ship anyway. Columns shipped before LCQC 1.4.0 keep their state; shipping a returned one
#' again needs a certificate.
#'
#' Shipping records the deciding analysis (the release basis). When that basis later changes (a verdict change,
#' invalidation, re-link or relation change), the column gets the attention flag \code{"release_basis_changed"}; it
#' is cleared only by \code{lcqc_db_attention_resolve()} with a reason. After an undo, the column's status follows its
#' analyses again.
#'
#' @seealso \code{\link{lcqc_db_set_status}}, \code{\link{lcqc_db_column}}
#' @export
lcqc_db_ship <- function(db, serials, order_ref, shipped_on = Sys.Date(), reason = NULL) {
  order_ref <- .lcqc_clean_text(order_ref)[1]
  if (is.na(order_ref)) stop("An order reference is needed to ship.", call. = FALSE)
  shipped_on <- .lcqc_db_date(shipped_on, "shipped_on")
  if (is.na(shipped_on)) shipped_on <- format(Sys.Date())
  serials <- .lcqc_clean_text(as.character(serials))
  reason <- .lcqc_db_reason(reason)
  lcqc_db_write(db, function(con, ctx) {
    out <- data.frame(serial = serials, column_id = NA_real_, ok = FALSE, problem = NA_character_,
                      stringsAsFactors = FALSE)
    keys <- lcqc_key(serials)
    for (i in seq_along(serials)) {
      if (is.na(keys[i])) {
        out$problem[i] <- "not_found"
        next
      }
      if (i > 1L && keys[i] %in% keys[seq_len(i - 1L)]) {
        out$problem[i] <- "duplicate_input"
        next
      }
      c0 <- DBI::dbGetQuery(con, "SELECT c.column_id, c.status, c.attention, l.status AS lot_status,
                                         pl.status AS parent_status
                                    FROM lc_column c LEFT JOIN lot l ON l.lot_id = c.lot_id
                                    LEFT JOIN lot pl ON pl.lot_id = l.parent_lot_id WHERE c.serial_key = ?",
                            params = list(keys[i]))
      if (!nrow(c0)) {
        out$problem[i] <- "not_found"
        next
      }
      cid <- .lcqc_id(c0$column_id)
      out$column_id[i] <- cid
      dec <- .lcqc_db_deciding(con, cid)
      legacy <- c0$status == "passed" && is.na(dec$analysis_id) && dec$n_analyses == 0
      problem <- if (c0$status == "shipped") "already_shipped"
        else if (!(c0$status %in% c("passed", "returned"))) "not_passed"
        else if (!legacy && !identical(dec$verdict, "pass")) "not_passed"
        else if (!is.na(c0$attention)) "attention"
        else if (identical(c0$lot_status, "blocked") || identical(c0$parent_status, "blocked")) "lot_blocked"
        else if (c0$status == "returned" && is.null(reason)) "reason_needed"
        #(Phase 3, Q4: a column ships only with an issued certificate that still matches its record)
        else .lcqc_ship_gate(con, cid)
      problem <- as.character(problem)
      if (!is.na(problem)) {
        out$problem[i] <- problem
        next
      }
      sid <- .lcqc_db_insert(con, "shipment", list(column_id = cid, order_ref = order_ref,
                                                   order_key = lcqc_key(order_ref), shipped_on = shipped_on,
                                                   shipped_by = ctx$login, created_at = ctx$at,
                                                   created_by = ctx$login))
      DBI::dbExecute(con, "UPDATE lc_column SET status = 'shipped', order_ref = ?, shipped_on = ?, updated_at = ?,
                           updated_by = ?, row_version = row_version + 1 WHERE column_id = ?",
                     params = list(order_ref, shipped_on, ctx$at, ctx$login, cid))
      .lcqc_db_log(con, ctx, "column", cid, "ship", from_status = c0$status, to_status = "shipped",
                   analysis_id = if (is.na(dec$analysis_id)) NULL else dec$analysis_id, reason = reason,
                   detail = list(shipment_id = sid, order_ref = order_ref, shipped_on = shipped_on))
      out$ok[i] <- TRUE
    }
    out
  }, reason = reason)
}

#' @rdname lcqc_db_ship
#' @export
lcqc_db_return <- function(db, serial, returned_on = Sys.Date(), return_ref = NULL, reason) {
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "a return")
  returned_on <- .lcqc_db_date(returned_on, "returned_on")
  if (is.na(returned_on)) returned_on <- format(Sys.Date())
  return_ref <- .lcqc_clean_text(return_ref)[1]
  reason <- .lcqc_db_reason(reason)
  res <- lcqc_db_write(db, function(con, ctx) {
    col <- .lcqc_db_column_for(con, serial)
    .lcqc_db_transition_row(con, "column", col$status, "returned", modes = "manual")
    sh <- DBI::dbGetQuery(con, "SELECT shipment_id, order_ref, shipped_on FROM shipment WHERE column_id = ?
                                AND returned_on IS NULL AND undone_at IS NULL", params = list(col$column_id))
    if (nrow(sh)) {
      if (returned_on < sh$shipped_on) {
        .lcqc_abort("lcqc_db_rule", paste0("The return date ", returned_on, " is before the shipping date ",
                                           sh$shipped_on, "."), code = "date")
      }
      DBI::dbExecute(con, "UPDATE shipment SET returned_on = ?, return_ref = ?, return_key = ?, return_reason = ?,
                           updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE shipment_id = ?",
                     params = list(returned_on, return_ref, lcqc_key(return_ref), reason, ctx$at, ctx$login,
                                   sh$shipment_id))
    }
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'returned', order_ref = NULL, shipped_on = NULL, updated_at = ?,
                         updated_by = ?, row_version = row_version + 1 WHERE column_id = ?",
                   params = list(ctx$at, ctx$login, col$column_id))
    .lcqc_db_log(con, ctx, "column", col$column_id, "return", from_status = col$status, to_status = "returned",
                 reason = reason, detail = list(shipment_id = if (nrow(sh)) sh$shipment_id else NULL,
                                                order_ref = if (nrow(sh)) sh$order_ref else NULL,
                                                returned_on = returned_on, return_ref = return_ref))
    col$column_id
  }, reason = reason)
  invisible(res)
}

#' @rdname lcqc_db_ship
#' @export
lcqc_db_unship <- function(db, serial, reason) {
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "undoing a shipment")
  reason <- .lcqc_db_reason(reason)
  res <- lcqc_db_write(db, function(con, ctx) {
    col <- .lcqc_db_column_for(con, serial)
    .lcqc_db_transition_row(con, "column", col$status, "passed", modes = "manual")
    sh <- DBI::dbGetQuery(con, "SELECT shipment_id, order_ref FROM shipment WHERE column_id = ?
                                AND returned_on IS NULL AND undone_at IS NULL", params = list(col$column_id))
    if (nrow(sh)) {
      DBI::dbExecute(con, "UPDATE shipment SET undone_at = ?, undo_reason = ?, updated_at = ?, updated_by = ?,
                           row_version = row_version + 1 WHERE shipment_id = ?",
                     params = list(ctx$at, reason, ctx$at, ctx$login, sh$shipment_id))
    }
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'passed', order_ref = NULL, shipped_on = NULL, updated_at = ?,
                         updated_by = ?, row_version = row_version + 1 WHERE column_id = ?",
                   params = list(ctx$at, ctx$login, col$column_id))
    .lcqc_db_log(con, ctx, "column", col$column_id, "unship", from_status = "shipped", to_status = "passed",
                 reason = reason, detail = list(shipment_id = if (nrow(sh)) sh$shipment_id else NULL,
                                                order_ref = if (nrow(sh)) sh$order_ref else NULL))
    #the status follows the analyses again (e.g. failed when the release test was failed meanwhile)
    if (.lcqc_db_deciding(con, col$column_id)$n_analyses > 0) .lcqc_db_column_recompute(con, ctx, col$column_id)
    col$column_id
  }, reason = reason)
  invisible(res)
}

#' @rdname lcqc_db_ship
#' @export
lcqc_db_attention_resolve <- function(db, serial, reason) {
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "closing an attention flag")
  reason <- .lcqc_db_reason(reason)
  res <- lcqc_db_write(db, function(con, ctx) {
    col <- .lcqc_db_column_for(con, serial)
    if (is.na(col$attention)) {
      .lcqc_abort("lcqc_db_rule", paste0("The column ", col$serial, " has no open attention flag."),
                  code = "no_attention", column_id = col$column_id)
    }
    dec <- .lcqc_db_deciding(con, col$column_id)
    DBI::dbExecute(con, "UPDATE lc_column SET attention = NULL, attention_at = NULL, updated_at = ?, updated_by = ?,
                         row_version = row_version + 1 WHERE column_id = ?",
                   params = list(ctx$at, ctx$login, col$column_id))
    .lcqc_db_log(con, ctx, "column", col$column_id, "attention_resolved", reason = reason,
                 analysis_id = if (is.na(dec$analysis_id)) NULL else dec$analysis_id,
                 detail = list(attention = col$attention, attention_at = col$attention_at, status = col$status,
                               deciding_verdict = if (is.na(dec$analysis_id) || is.na(dec$verdict)) "none"
                                                  else dec$verdict))
    col$column_id
  }, reason = reason)
  invisible(res)
}

#' @rdname lcqc_db_ship
#' @export
lcqc_db_repack <- function(db, serial, reason, lot = NULL, packed_on = Sys.Date(), station = NULL) {
  if (missing(reason)) reason <- NULL
  .lcqc_db_need_reason(reason, "repacking a column")
  reason <- .lcqc_db_reason(reason)
  packed_on <- .lcqc_db_date(packed_on, "packed_on")
  station <- .lcqc_clean_text(station)[1]
  res <- lcqc_db_write(db, function(con, ctx) {
    col <- .lcqc_db_column_for(con, serial)
    if (!(col$status %in% c("returned", "failed"))) {
      .lcqc_abort("lcqc_db_transition", paste0("Only a returned or failed column can be repacked (status ",
                                                col$status, ")."), code = "status_change", entity = "column",
                  from = col$status, to = "packed")
    }
    .lcqc_db_transition_row(con, "column", col$status, "packed", modes = c("repack", "auto"))
    lot_id <- col$lot_id
    if (!is.null(lot)) {
      tg <- .lcqc_db_column_targets(con, col$product_id, lot, reason)
      lot_id <- tg$lot
    }
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'packed', lot_id = ?, packed_on = ?, packing_station = ?,
                         updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE column_id = ?",
                   params = list(.lcqc_param(lot_id), packed_on, if (is.na(station)) col$packing_station else station,
                                 ctx$at, ctx$login, col$column_id))
    changes <- list()
    if (!.lcqc_same(col$lot_id, lot_id)) changes$lot_id <- list(col$lot_id, lot_id)
    if (!.lcqc_same(col$packed_on, packed_on)) changes$packed_on <- list(col$packed_on, packed_on)
    if (!is.na(station) && !.lcqc_same(col$packing_station, station)) changes$packing_station <- list(col$packing_station,
                                                                                                    station)
    .lcqc_db_log(con, ctx, "column", col$column_id, "repack", from_status = col$status, to_status = "packed",
                 reason = reason, detail = changes)
    col$column_id
  }, reason = reason)
  invisible(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Reading: get, list, column card, search, history
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Read registry records
#'
#' @description \code{lcqc_db_get()} returns one record; \code{lcqc_db_list()} lists records with filters;
#' \code{lcqc_db_column()} returns everything about one column (its card); \code{lcqc_db_search()} finds what a typed
#' or scanned text refers to; \code{lcqc_db_history()} returns the recorded changes of one record.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param entity \code{"product_line"}, \code{"product"}, \code{"method"}, \code{"method_version"}, \code{"lot"},
#' \code{"column"}, \code{"instrument"}, \code{"test_mix"}, \code{"shipment"}, \code{"analysis"} or
#' \code{"document"}.
#' @param id The id of the record (a number).
#' @param key Instead of \code{id}: the serial number, lot number, part number or name (matched by
#' \code{\link{lcqc_key}} or ignoring letter case), a test mix's lot number or name, or an analysis or document uid.
#' @param filters A named \code{list} of filters (see \strong{Details}).
#' @param include_inactive \code{TRUE} to include retired records, closed lots, retired method versions and scrapped or
#' voided columns.
#' @param limit The most rows to return.
#' @param serial A serial number (or column id).
#' @param text The typed or scanned text.
#'
#' @return \code{lcqc_db_get()}: a one-row \code{data.frame} (\code{lcqc_db_not_found} when there is none).
#' \code{lcqc_db_list()}: a \code{data.frame}. \code{lcqc_db_column()}: a \code{list} with \code{column} (one row,
#' with part number, lot number, deciding analysis, latest verdict and counts), \code{product}, \code{line},
#' \code{lot}, \code{shipments}, \code{analyses} (with \code{current} and \code{deciding} flags), \code{documents},
#' \code{events} and \code{allowed_status}. \code{lcqc_db_search()}: a \code{data.frame} with \code{kind}
#' (\code{"serial"}, \code{"lot"}, \code{"order_ref"}, \code{"return_ref"}, \code{"part_number"},
#' \code{"hardware_lot"}, \code{"test_mix_lot"}, and from LCQC 1.4.0 \code{"certificate"} (a certificate number) and
#' \code{"verify_code"} (a verification code as printed, exact match only), \code{"batch"} and \code{"group"} (a batch
#' or replicate group number as shown, \code{"B-000012"}, \code{"G-000034"}, exact match only)), \code{id} (the column,
#' lot, product, test mix, certificate document, batch or group id; \code{NA} for references) and \code{label}. The card
#' of \code{lcqc_db_column()} also has \code{certificates} and \code{requests} (from LCQC 1.4.0), and its
#' \code{analyses} have \code{verdict_source}, \code{auto_verdict}, \code{group_id}, \code{g_number},
#' \code{batch_id}, \code{b_number}, \code{injection_no}, \code{eval_id}, \code{n_peaks_edited},
#' \code{n_peaks_excluded} (\code{NA} before LCQC 1.4.0) and \code{cert_numbers} (the issued certificates the analysis
#' is a basis of, "CC-2027-00012 rev. 0"). \code{lcqc_db_history()}: the events of the record, oldest first.
#'
#' @details Column filters: \code{product} and \code{lot} (ids or numbers; a lot includes its child lots),
#' \code{status} (one or more), \code{attention} (\code{TRUE}), \code{packed_from} and \code{packed_to} (dates),
#' \code{station}, \code{hardware_lot}, \code{order_ref} (any shipment, not only the open one),
#' \code{pattern_mismatch} (\code{TRUE}), \code{serial} (one or more serial numbers) and \code{spec_source}
#' (\code{"one_off"} and/or \code{"version"}: the column's deciding analysis was evaluated against a one-off
#' specification or the version's own, \code{\link{lcqc_db_spec_one_off}}; another value is an error). The column
#' list has \code{spec_source}
#' of the deciding analysis (\code{"one_off"}: the One-off spec mark; \code{NA} without an evaluation), and so do the
#' \code{analyses} of \code{lcqc_db_column()}. The column list also has \code{cert_state} (schema 2; \code{NA} on a
#' 1.3.0 database): \code{"issued"} (an issued column certificate whose basis still matches the record),
#' \code{"review"} (issued, but its basis changed since), \code{"pending"} (a pending request, also a reissue of a
#' certificate to review) or \code{"none"}, and \code{cert_number} (the issued certificate's number, else the pending
#' request's). The filter \code{cert_state} selects one or more of those states, and \code{"passed_none"}: the
#' deciding verdict is a pass and there is no issued or pending certificate (the chip "Passed, no certificate").
#' For the other entities, a
#' filter named like a column of the table (for example \code{status}, \code{line_id}, \code{method_id}) selects rows
#' with that value (several values allowed).
#'
#' \code{lcqc_db_search()} compares the keys of the text and the records (letter case, dashes and spaces ignored): exact
#' matches first; when there is none, records whose key starts with the text.
#'
#' @seealso \code{\link{lcqc_db_line_save}}, \code{\link{lcqc_db_trace}}
#' @export
lcqc_db_get <- function(db, entity, id = NULL, key = NULL) {
  def <- .lcqc_db_entity(entity)
  lcqc_db_read(db, function(con) {
    i <- .lcqc_db_find_id(con, def$entity, if (!is.null(id)) id else key)
    DBI::dbGetQuery(con, sprintf("SELECT * FROM %s WHERE %s = ?", def$table, def$id), params = list(i))
  })
}

#SQL "IN (?, ?)" for a vector.
.lcqc_in <- function(n) paste0("(", paste(rep("?", n), collapse = ", "), ")")

#The certificate state of a column (Phase 3 WP5, schema 2): "issued" (an issued column certificate whose basis still
#matches), "review" (issued, but its basis changed since: 5.9), "pending" (a pending request, also a reissue of one to
#review), "none". SQL over the aliases of .lcqc_sql_cert_joins() (c = lc_column).
.lcqc_cert_states <- c("issued", "review", "pending", "none")
.lcqc_sql_cert_state <- function() {
  "(CASE WHEN ci.document_id IS NULL THEN (CASE WHEN cr.request_id IS NOT NULL THEN 'pending' ELSE 'none' END)
         WHEN COALESCE(cb.n_analyses_changed + cb.n_deciders_moved + cb.n_properties_changed + cb.n_evaluations_changed, 0) > 0
           THEN (CASE WHEN cr.request_id IS NOT NULL THEN 'pending' ELSE 'review' END)
         ELSE 'issued' END)"
}
.lcqc_sql_cert_joins <- function() {
  "
                 LEFT JOIN document ci ON ci.document_id = (SELECT MAX(d.document_id) FROM document d
                                                              WHERE d.column_id = c.column_id AND d.kind = 'column_certificate'
                                                                AND d.status = 'issued')
                 LEFT JOIN v_certificate_basis cb ON cb.document_id = ci.document_id
                 LEFT JOIN cert_request cr ON cr.column_id = c.column_id AND cr.status = 'pending'"
}

#' @rdname lcqc_db_get
#' @export
lcqc_db_list <- function(db, entity, filters = list(), include_inactive = FALSE, limit = 5000L) {
  def <- .lcqc_db_entity(entity)
  if (is.null(filters)) filters <- list()
  lcqc_db_read(db, function(con) {
    where <- character()
    params <- list()
    add <- function(sql, p = list()) {
      where <<- c(where, sql)
      params <<- c(params, p)
    }
    if (def$entity == "column") {
      #spec_source of the deciding analysis (Phase 3, Q11): the One-off spec mark of a column (schema 2 only)
      v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
      #the certificate state (Phase 3 WP5: tile marks and chips): the issued column certificate, the pending request
      cs <- if (v2) .lcqc_sql_cert_state() else "NULL"
      base <- paste0("SELECT c.*, p.part_number, p.name AS product_name, l.lot_number, v.analysis_id AS deciding_analysis_id,
                      a.verdict AS latest_verdict, a.saved_at AS tested_at, v.n_analyses, v.n_retests,
                      ", if (v2) .lcqc_sql_spec_source("a") else "NULL", " AS spec_source,
                      ", cs, " AS cert_state,
                      ", if (v2) "COALESCE(ci.number, cr.number)" else "NULL", " AS cert_number
                 FROM lc_column c JOIN product p ON p.product_id = c.product_id
                 LEFT JOIN lot l ON l.lot_id = c.lot_id
                 LEFT JOIN v_column_latest v ON v.column_id = c.column_id
                 LEFT JOIN analysis a ON a.analysis_id = v.analysis_id",
                 if (v2) .lcqc_sql_cert_joins())
      f <- filters
      if (!is.null(f$product)) {
        ids <- vapply(as.list(f$product), function(x) as.numeric(.lcqc_db_find_id(con, "product", x)), numeric(1))
        add(paste("c.product_id IN", .lcqc_in(length(ids))), as.list(ids))
      }
      if (!is.null(f$lot)) {
        ids <- vapply(as.list(f$lot), function(x) as.numeric(.lcqc_db_find_id(con, "lot", x)), numeric(1))
        add(paste("(c.lot_id IN", .lcqc_in(length(ids)), "OR l.parent_lot_id IN", .lcqc_in(length(ids)), ")"),
            c(as.list(ids), as.list(ids)))
      }
      if (!is.null(f$status)) add(paste("c.status IN", .lcqc_in(length(f$status))), as.list(as.character(f$status)))
      if (isTRUE(f$attention)) add("c.attention IS NOT NULL")
      if (!is.null(f$packed_from)) add("c.packed_on >= ?", list(.lcqc_db_date(f$packed_from, "packed_from")))
      if (!is.null(f$packed_to)) add("c.packed_on <= ?", list(.lcqc_db_date(f$packed_to, "packed_to")))
      if (!is.null(f$station)) add("c.packing_station = ? COLLATE NOCASE", list(.lcqc_clean_text(f$station)[1]))
      if (!is.null(f$hardware_lot)) add("c.hardware_key = ?", list(lcqc_key(f$hardware_lot)[1]))
      if (!is.null(f$order_ref)) {
        add("EXISTS (SELECT 1 FROM shipment s WHERE s.column_id = c.column_id AND s.order_key = ?)",
            list(lcqc_key(f$order_ref)[1]))
      }
      if (isTRUE(f$pattern_mismatch)) add("c.pattern_ok = 0")
      if (!is.null(f$spec_source)) {
        ss <- .lcqc_spec_source_in(f$spec_source)
        if (!length(ss) || !v2) add("0") else add(paste(.lcqc_sql_spec_source("a"), "IN", .lcqc_in(length(ss))), as.list(ss))
      }
      if (!is.null(f$cert_state)) {
        st <- unique(as.character(unlist(f$cert_state)))
        bad <- setdiff(st, c(.lcqc_cert_states, "passed_none"))
        if (length(bad)) stop("Unknown cert_state filter: ", paste(bad, collapse = ", "), call. = FALSE)
        if (!v2) {
          add("0")
        } else {
          parts <- character()
          pp <- list()
          plain <- intersect(st, .lcqc_cert_states)
          if (length(plain)) { parts <- c(parts, paste(cs, "IN", .lcqc_in(length(plain)))); pp <- c(pp, as.list(plain)) }
          if ("passed_none" %in% st) parts <- c(parts, paste0("(", cs, " = 'none' AND a.verdict = 'pass')"))
          add(paste0("(", paste(parts, collapse = " OR "), ")"), pp)
        }
      }
      if (!is.null(f$serial)) {
        #(one or more serial numbers or column ids; the app checks a list of typed or scanned serials in one read)
        sk <- unique(lcqc_key(as.character(unlist(f$serial))))
        sk <- sk[!is.na(sk)]
        if (!length(sk)) add("0") else add(paste("c.serial_key IN", .lcqc_in(length(sk))), as.list(sk))
      }
      if (!include_inactive && is.null(f$status)) add("c.status NOT IN ('scrapped', 'void')")
      order <- "ORDER BY c.serial_key"
    } else {
      alias <- switch(def$entity,
        product = "SELECT t.*, pl.name AS line_name, m.name AS default_method_name,
                          (SELECT COUNT(*) FROM lc_column c WHERE c.product_id = t.product_id) AS n_columns
                     FROM product t LEFT JOIN product_line pl ON pl.line_id = t.line_id
                     LEFT JOIN test_method m ON m.method_id = t.default_method_id",
        lot = "SELECT t.*, pl.name AS line_name, pr.lot_number AS parent_lot_number,
                      (SELECT COUNT(*) FROM lc_column c WHERE c.lot_id = t.lot_id) AS n_columns
                 FROM lot t LEFT JOIN product_line pl ON pl.line_id = t.line_id
                 LEFT JOIN lot pr ON pr.lot_id = t.parent_lot_id",
        method = "SELECT t.*, (SELECT MAX(version_no) FROM method_version v WHERE v.method_id = t.method_id) AS latest_version,
                         (SELECT version_id FROM method_version v WHERE v.method_id = t.method_id AND v.status = 'approved')
                           AS approved_version_id
                    FROM test_method t",
        method_version = "SELECT t.*, m.name AS method_name FROM method_version t
                            JOIN test_method m ON m.method_id = t.method_id",
        # (the local date, as lcqc_db_record() checks it; SQLite's date('now') is UTC)
        test_mix = paste0("SELECT t.*, (t.expires_on IS NOT NULL AND t.expires_on < '", format(Sys.Date(), "%Y-%m-%d"),
                          "') AS expired FROM test_mix t"),
        sprintf("SELECT t.* FROM %s t", def$table))
      base <- alias
      cols <- DBI::dbListFields(con, def$table)
      for (nm in names(filters)) {
        if (!(nm %in% cols)) stop("Unknown filter for ", def$entity, ": ", nm, call. = FALSE)
        v <- filters[[nm]]
        if (is.null(v)) next
        if (!length(v)) {
          add("0")
          next
        }
        add(paste0("t.", nm, " IN ", .lcqc_in(length(v))), lapply(as.list(v), .lcqc_param))
      }
      if (!include_inactive && "status" %in% cols && is.null(filters$status)) {
        inactive <- switch(def$status, record = "retired", lot = "closed", method_version = "retired", NA)
        if (!is.na(inactive)) add("t.status <> ?", list(inactive))
      }
      order <- sprintf("ORDER BY t.%s", def$id)
    }
    sql <- paste(base, if (length(where)) paste("WHERE", paste(where, collapse = " AND ")), order, "LIMIT ?")
    DBI::dbGetQuery(con, sql, params = c(params, list(as.integer(limit))))
  })
}

#' @rdname lcqc_db_get
#' @export
lcqc_db_column <- function(db, serial) {
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    id <- .lcqc_db_find_id(con, "column", serial)
    col <- DBI::dbGetQuery(con, "SELECT c.*, p.part_number, p.name AS product_name, l.lot_number,
                                        v.analysis_id AS deciding_analysis_id, a.verdict AS latest_verdict,
                                        a.saved_at AS tested_at, v.n_analyses, v.n_retests
                                   FROM lc_column c JOIN product p ON p.product_id = c.product_id
                                   LEFT JOIN lot l ON l.lot_id = c.lot_id
                                   LEFT JOIN v_column_latest v ON v.column_id = c.column_id
                                   LEFT JOIN analysis a ON a.analysis_id = v.analysis_id
                                  WHERE c.column_id = ?", params = list(id))
    product <- DBI::dbGetQuery(con, "SELECT * FROM product WHERE product_id = ?", params = list(col$product_id))
    line <- DBI::dbGetQuery(con, "SELECT * FROM product_line WHERE line_id = ?", params = list(.lcqc_param(product$line_id)))
    lot <- DBI::dbGetQuery(con, "SELECT l.*, pr.lot_number AS parent_lot_number, pr.status AS parent_status
                                   FROM lot l LEFT JOIN lot pr ON pr.lot_id = l.parent_lot_id WHERE l.lot_id = ?",
                           params = list(.lcqc_param(col$lot_id)))
    shipments <- DBI::dbGetQuery(con, "SELECT * FROM shipment WHERE column_id = ? ORDER BY shipped_on, shipment_id",
                                 params = list(id))
    #(Phase 3 WP5: the verdict source, group, batch and evaluation of each analysis for the card's marks; the counts
    #of hand-edited and excluded peaks (PE4) when the database has them; the certificates an analysis is the basis of)
    v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
    acols <- DBI::dbListFields(con, "analysis")
    opt <- function(col) if (col %in% acols) paste0("a.", col) else "NULL"
    p3 <- if (v2) paste0("a.verdict_source, a.auto_verdict, a.group_id, a.batch_id, a.injection_no, a.eval_id,
             ", opt("n_peaks_edited"), " AS n_peaks_edited, ", opt("n_peaks_excluded"), " AS n_peaks_excluded,
             (SELECT group_concat(d.number || ' rev. ' || d.revision, ', ') FROM document_link dl
                JOIN document d ON d.document_id = dl.document_id
               WHERE dl.entity = 'analysis' AND dl.entity_id = a.analysis_id AND d.status = 'issued'
                 AND d.kind IN ('column_certificate', 'lot_certificate')) AS cert_numbers,") else
      "NULL AS verdict_source, NULL AS auto_verdict, NULL AS group_id, NULL AS batch_id, NULL AS injection_no,
             NULL AS eval_id, NULL AS n_peaks_edited, NULL AS n_peaks_excluded, NULL AS cert_numbers,"
    analyses <- DBI::dbGetQuery(con, paste0("
      SELECT a.analysis_id, a.uid, a.saved_at, a.injected_at, a.purpose, a.verdict, a.verdict_by, a.verdict_at,
             a.method_version_id, m.name AS method_name, mv.version_no, a.method_match, i.name AS instrument_name,
             a.instrument_source, t.name AS test_mix_name, t.lot_number AS test_mix_lot, a.analyst, a.retest_of,
             a.reprocess_of, a.invalidated_at, a.invalid_reason, a.origin, a.results_status, a.file_sha256,
             a.record_sha256, a.lcqc_version, a.row_version,
             ", p3, "
             ", if (v2) .lcqc_sql_spec_source("a") else "NULL", " AS spec_source,
             (a.analysis_id IN (SELECT analysis_id FROM v_analysis_current)) AS current,
             (a.analysis_id = (SELECT analysis_id FROM v_column_latest WHERE column_id = a.column_id)) AS deciding
        FROM analysis a
        LEFT JOIN method_version mv ON mv.version_id = a.method_version_id
        LEFT JOIN test_method m ON m.method_id = mv.method_id
        LEFT JOIN instrument i ON i.instrument_id = a.instrument_id
        LEFT JOIN test_mix t ON t.test_mix_id = a.test_mix_id
       WHERE a.column_id = ? ORDER BY a.saved_at, a.analysis_id"), params = list(id))
    analyses$current <- as.logical(analyses$current)
    analyses$deciding <- !is.na(analyses$deciding) & as.logical(analyses$deciding)
    analyses$g_number <- .lcqc_g_number(analyses$group_id)
    analyses$b_number <- .lcqc_b_number(analyses$batch_id)
    documents <- DBI::dbGetQuery(con, "
      SELECT d.* FROM document d
       WHERE d.column_id = ? OR d.analysis_id IN (SELECT analysis_id FROM analysis WHERE column_id = ?)
          OR d.document_id IN (SELECT document_id FROM document_link WHERE entity = 'column' AND entity_id = ?)
       ORDER BY d.issued_at", params = list(id, id, id))
    events <- DBI::dbGetQuery(con, "SELECT * FROM event WHERE entity = 'column' AND entity_id = ? ORDER BY event_id",
                              params = list(id))
    allowed <- DBI::dbGetQuery(con, "SELECT to_status, mode, needs_reason FROM status_transition
                                     WHERE entity = 'column' AND from_status = ? AND mode IN ('manual', 'ship', 'repack')
                                     ORDER BY to_status", params = list(col$status))
    allowed$needs_reason <- as.logical(allowed$needs_reason)
    if (col$status %in% c("packed", "in_test", "passed", "failed", "returned") && nrow(analyses) > 0) {
      allowed <- allowed[allowed$to_status != "void", , drop = FALSE]
    }
    #(Phase 3: the column's certificates, with needs_review when the basis changed after issue, and its requests)
    certificates <- requests <- NULL
    if (isTRUE(.lcqc_con_schema(con) >= 2L)) {
      certificates <- DBI::dbGetQuery(con, "
        SELECT d.document_id, d.number, d.revision, d.status, d.issued_at, d.issued_by, d.void_reason, d.supersedes_id,
               c.approved_name, c.verify_code, c.test_date, c.self_approved, c.deviation_ref,
               (SELECT group_concat(f.lang, ',') FROM certificate_file f WHERE f.document_id = d.document_id) AS langs,
               (SELECT b.n_analyses_changed + b.n_deciders_moved + b.n_properties_changed + b.n_evaluations_changed
                  FROM v_certificate_basis b
                 WHERE b.document_id = d.document_id) AS review
          FROM document d JOIN certificate c ON c.document_id = d.document_id
         WHERE d.column_id = ? ORDER BY d.issued_at, d.document_id", params = list(id))
      certificates$needs_review <- !is.na(certificates$review) & certificates$review > 0
      certificates$review <- NULL
      requests <- DBI::dbGetQuery(con, "SELECT request_id, number, revision, status, langs, requested_at, requested_by,
                                               reason, deviation_ref, decided_at, decided_by, decision_reason, document_id
                                          FROM cert_request WHERE column_id = ? ORDER BY requested_at, request_id",
                                  params = list(id))
    }
    list(column = col, product = product, line = line, lot = lot, shipments = shipments, analyses = analyses,
         documents = documents, events = events, allowed_status = allowed, certificates = certificates,
         requests = requests)
  })
}

#' @rdname lcqc_db_get
#' @export
lcqc_db_search <- function(db, text) {
  empty <- data.frame(kind = character(), id = numeric(), label = character(), stringsAsFactors = FALSE)
  key <- lcqc_key(text)[1]
  if (is.na(key)) return(empty)
  clean <- .lcqc_clean_text(text)[1]
  hex <- toupper(gsub("[^0-9A-Fa-f]", "", clean))
  vcode <- if (grepl("^[0-9A-Fa-f -]+$", clean) && nchar(hex) %in% c(10L, 12L)) .lcqc_cert_verify_code(tolower(hex), nchar(hex)) else NA_character_
  #a batch or replicate group number as shown ("B-000012", "g-34"): c(kind, id), else NA
  bg <- NA
  m <- regmatches(clean, regexec("^([BbGg])[- ]?([0-9]{1,9})$", clean))[[1]]
  if (length(m) == 3L && as.numeric(m[3]) > 0) bg <- c(kind = if (toupper(m[2]) == "B") "batch" else "group", id = m[3])
  lcqc_db_read(db, function(con) {
    v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
    run <- function(exact) {
      pred <- function(col, nocase = FALSE) {
        if (exact) paste(col, if (nocase) "= ? COLLATE NOCASE" else "= ?") else paste(col, "LIKE ? ESCAPE '\\'")
      }
      q <- list(
        serial = c("SELECT 'serial' AS kind, c.column_id AS id, c.serial || ' (' || p.part_number || ')' AS label
                      FROM lc_column c JOIN product p ON p.product_id = c.product_id WHERE ", pred("c.serial_key")),
        lot = c("SELECT 'lot' AS kind, lot_id AS id, lot_number AS label FROM lot WHERE ", pred("lot_key")),
        order_ref = c("SELECT DISTINCT 'order_ref' AS kind, NULL AS id, order_ref AS label FROM shipment WHERE ",
                      pred("order_key")),
        return_ref = c("SELECT DISTINCT 'return_ref' AS kind, NULL AS id, return_ref AS label FROM shipment WHERE ",
                       pred("return_key")),
        part_number = c("SELECT 'part_number' AS kind, product_id AS id, part_number || ' ' || name AS label
                           FROM product WHERE ", pred("part_key")),
        hardware_lot = c("SELECT DISTINCT 'hardware_lot' AS kind, NULL AS id, hardware_lot AS label FROM lc_column
                           WHERE ", pred("hardware_key")),
        test_mix_lot = c("SELECT 'test_mix_lot' AS kind, test_mix_id AS id, name || ' ' || lot_number AS label
                            FROM test_mix WHERE ", pred("lot_number", nocase = TRUE)))
      #(Phase 3: certificate numbers, and verification codes as printed, exact only)
      if (v2) {
        q$certificate <- c("SELECT 'certificate' AS kind, d.document_id AS id,
                                   d.number || ' rev. ' || d.revision || ' (' || d.status || ')' AS label
                              FROM document d WHERE d.kind IN ('column_certificate', 'lot_certificate') AND ",
                           pred("lower(d.number)"))
        if (exact && !is.na(vcode)) {
          q$verify_code <- c("SELECT 'verify_code' AS kind, d.document_id AS id,
                                     d.number || ' rev. ' || d.revision || ' (' || d.status || ')' AS label
                                FROM certificate c JOIN document d ON d.document_id = c.document_id WHERE ",
                             "c.verify_code = ?")
        }
        #(Phase 3 WP5: batch and replicate group numbers as shown, "B-000012" and "G-000034", exact only)
        if (exact && is.character(bg)) {
          q[[bg[["kind"]]]] <- if (bg[["kind"]] == "batch") {
            c("SELECT 'batch' AS kind, b.batch_id AS id,
                      printf('B-%06d', b.batch_id) || ' (' || b.n_columns || ' / ' || b.n_files || ')' AS label
                 FROM batch_run b WHERE ", "b.batch_id = ?")
          } else {
            c("SELECT 'group' AS kind, g.group_id AS id,
                      printf('G-%06d', g.group_id) || ' (' || c.serial || ', n = ' || g.n ||
                        CASE WHEN g.invalidated_at IS NOT NULL THEN ', invalidated' ELSE '' END || ')' AS label
                 FROM replicate_group g JOIN lc_column c ON c.column_id = g.column_id WHERE ", "g.group_id = ?")
          }
        }
      }
      out <- lapply(names(q), function(k) {
        arg <- if (k == "test_mix_lot") clean else if (k == "verify_code") vcode else if (k %in% c("batch", "group")) as.numeric(bg[["id"]]) else key
        if (!exact) arg <- paste0(.lcqc_like_escape(arg), "%")
        r <- DBI::dbGetQuery(con, paste0(q[[k]][1], q[[k]][2], " LIMIT 50"), params = list(arg))
        r$id <- as.numeric(r$id)
        r
      })
      do.call(rbind, out)
    }
    r <- run(TRUE)
    if (!nrow(r)) r <- run(FALSE)
    rownames(r) <- NULL
    r
  })
}

#Escape LIKE wildcards (with ESCAPE '\').
.lcqc_like_escape <- function(x) gsub("([%_\\\\])", "\\\\\\1", x)

#' @rdname lcqc_db_get
#' @export
lcqc_db_history <- function(db, entity, id) {
  def <- .lcqc_db_entity(entity)
  lcqc_db_read(db, function(con) {
    i <- .lcqc_db_find_id(con, def$entity, id)
    DBI::dbGetQuery(con, "SELECT event_id, at, tz_offset, by_login, by_name, computer, action, from_status, to_status,
                                 analysis_id, detail, reason, tx_id FROM event
                           WHERE entity = ? AND entity_id = ? ORDER BY event_id", params = list(def$entity, i))
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Detection of the column and instrument of a chromatogram (4.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Candidate texts of a source: the whole text and its tokens (split on separators, with and without '-').
.lcqc_text_tokens <- function(x) {
  x <- .lcqc_clean_text(x)
  if (is.na(x)) return(character())
  t1 <- stringi::stri_split_regex(x, "[_\\s.,;:()\\[\\]{}/\\\\|+#=]+")[[1]]
  t2 <- unlist(stringi::stri_split_regex(t1, "[\\p{Pd}\\u2212]+"))
  u <- unique(c(x, t1, t2))
  u[nzchar(u)]
}

#' @title Find the column or instrument of a chromatogram
#'
#' @description \code{lcqc_db_find_column()} finds the registered column a chromatogram belongs to, from its Sample ID,
#' Sample Name and file name. \code{lcqc_db_find_instrument()} finds the instrument it was run on.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param texts For \code{lcqc_db_find_column()}: a named \code{character} vector with any of \code{sample_id},
#' \code{sample_name} and \code{file_name} (with or without extension). For \code{lcqc_db_find_instrument()}: any of
#' \code{instrument_name} (from the raw file's metadata) and \code{file_name}.
#' @param armed A column armed with \emph{Test this column} (serial or column id), used for exactly this file.
#' @param origin When an analysis is opened from the database: its analysis id, or a \code{list} with
#' \code{analysis_id} (or \code{column_id}).
#'
#' @return \code{lcqc_db_find_column()}: a \code{data.frame} with \code{serial}, \code{column_id} (\code{NA} when not
#' registered), \code{part_number}, \code{source} (\code{"armed"}, \code{"origin"}, \code{"sample_id"},
#' \code{"sample_name"} or \code{"file_name"}), \code{how} (\code{"armed"}, \code{"origin"}, \code{"exact"},
#' \code{"pattern"}, \code{"contains"} or \code{"unregistered"}) and \code{registered}. Several rows: the user chooses;
#' zero rows: nothing found. \code{lcqc_db_find_instrument()}: a \code{data.frame} with \code{instrument_id},
#' \code{name} and \code{how} (\code{"metadata"} or \code{"file_name"}).
#'
#' @details Column detection, first hit wins: (1) the armed column; (2) the column of the analysis being opened;
#' (3) Sample ID, then Sample Name, then the file name without extension: (a) a registered serial equal to the whole
#' text or to one of its parts (split at \code{_}, spaces, dots, dashes and similar), (b) serials found by the patterns
#' of the active product lines that are registered, (c) the longest registered serial of at least 5 characters
#' contained in the text; (4) a serial found by a pattern that is not registered (\code{registered = FALSE}: the app
#' offers to register it). Serial numbers are compared by their key (\code{\link{lcqc_key}}). The tab-9 serial number
#' of the report is not a source.
#'
#' Instrument detection: the lines of \code{match_text} of each active instrument are compared (case ignored,
#' substring) with the instrument name of the file, then with the file name.
#'
#' @export
lcqc_db_find_column <- function(db, texts, armed = NULL, origin = NULL) {
  out0 <- data.frame(serial = character(), column_id = numeric(), part_number = character(), source = character(),
                     how = character(), registered = logical(), stringsAsFactors = FALSE)
  texts <- as.list(texts)
  lcqc_db_read(db, function(con) {
    by_ids <- function(ids, source, how) {
      if (!length(ids)) return(out0)
      r <- DBI::dbGetQuery(con, paste("SELECT c.serial, c.column_id, p.part_number FROM lc_column c
                                         JOIN product p ON p.product_id = c.product_id WHERE c.column_id IN",
                                      .lcqc_in(length(ids)), "ORDER BY c.serial_key"), params = as.list(as.numeric(ids)))
      if (!nrow(r)) return(out0)
      data.frame(serial = r$serial, column_id = as.numeric(r$column_id), part_number = r$part_number, source = source,
                 how = how, registered = TRUE, stringsAsFactors = FALSE)
    }
    by_keys <- function(keys) {
      keys <- unique(keys[!is.na(keys)])
      if (!length(keys)) return(numeric())
      DBI::dbGetQuery(con, paste("SELECT column_id FROM lc_column WHERE serial_key IN", .lcqc_in(length(keys))),
                      params = as.list(keys))$column_id
    }
    if (!is.null(armed) && length(armed) && !is.na(armed[1])) {
      id <- tryCatch(.lcqc_db_find_id(con, "column", armed), error = function(e) NA)
      if (!is.na(id)) return(by_ids(id, "armed", "armed"))
    }
    if (!is.null(origin) && length(origin)) {
      cid <- if (is.list(origin) && !is.null(origin$column_id)) origin$column_id else {
        aid <- if (is.list(origin)) origin$analysis_id else origin
        if (is.null(aid) || is.na(aid)) NA else
          DBI::dbGetQuery(con, "SELECT column_id FROM analysis WHERE analysis_id = ?", params = list(.lcqc_id(aid)))$column_id
      }
      if (length(cid) && !is.na(cid[1])) return(by_ids(cid[1], "origin", "origin"))
    }
    lines <- DBI::dbGetQuery(con, "SELECT line_id, serial_pattern AS pattern FROM product_line
                                   WHERE status = 'active' AND serial_pattern IS NOT NULL")
    sources <- c("sample_id", "sample_name", "file_name")
    unregistered <- out0
    for (s in sources) {
      x <- texts[[s]]
      if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(x[1]))) next
      x <- as.character(x[1])
      if (s == "file_name") x <- sub("\\.[A-Za-z0-9]{1,5}$", "", basename(gsub("\\\\", "/", x)))
      #(a) exact registered serial: the whole text or one of its parts
      ids <- by_keys(lcqc_key(.lcqc_text_tokens(x)))
      if (length(ids)) return(by_ids(ids, s, "exact"))
      #(b) serials found by the line patterns, registered
      found <- if (nrow(lines)) lcqc_pattern_find(x, lines) else NULL
      if (!is.null(found) && nrow(found)) {
        ids <- by_keys(lcqc_key(found$match))
        if (length(ids)) return(by_ids(ids, s, "pattern"))
        if (!nrow(unregistered)) {
          u <- unique(found$match)
          unregistered <- data.frame(serial = u, column_id = NA_real_, part_number = NA_character_, source = s,
                                     how = "unregistered", registered = FALSE, stringsAsFactors = FALSE)
        }
      }
      #(c) the longest registered serial (>= 5 characters) contained in the text
      k <- lcqc_key(x)
      r <- DBI::dbGetQuery(con, "SELECT column_id, length(serial_key) AS n FROM lc_column
                                 WHERE length(serial_key) >= 5 AND instr(?, serial_key) > 0
                                 ORDER BY length(serial_key) DESC", params = list(k))
      if (nrow(r)) return(by_ids(r$column_id[r$n == r$n[1]], s, "contains"))
    }
    unregistered
  })
}

#' @rdname lcqc_db_find_column
#' @export
lcqc_db_find_instrument <- function(db, texts) {
  texts <- as.list(texts)
  empty <- data.frame(instrument_id = numeric(), name = character(), how = character(), stringsAsFactors = FALSE)
  ins <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT instrument_id, name, match_text FROM instrument WHERE status = 'active'
                          AND match_text IS NOT NULL ORDER BY name")
  })
  if (!nrow(ins)) return(empty)
  for (s in c("instrument_name", "file_name")) {
    x <- texts[[s]]
    if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(x[1]))) next
    x <- stringi::stri_trans_tolower(enc2utf8(as.character(x[1])), locale = "en")
    hit <- vapply(seq_len(nrow(ins)), function(i) {
      m <- strsplit(ins$match_text[i], "\n", fixed = TRUE)[[1]]
      # (the line "NA" is what LCQC 1.4.0 and 1.5.0 stored for an empty match text: not a name)
      m <- m[m != "NA"]
      m <- stringi::stri_trans_tolower(trimws(m[nzchar(trimws(m))]), locale = "en")
      any(stringi::stri_detect_fixed(x, m))
    }, logical(1))
    if (any(hit)) {
      return(data.frame(instrument_id = as.numeric(ins$instrument_id[hit]), name = ins$name[hit],
                        how = if (s == "instrument_name") "metadata" else "file_name", stringsAsFactors = FALSE))
    }
  }
  empty
}

#' @title The instrument offered by default
#'
#' @description Choosing an instrument is optional (design/phase3_certificates_spec.md Q10, decided 2026-12-23): a lab
#' with one instrument registers it once and it is preselected in the Save dialog and the batch wizard; with none,
#' nothing is asked.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#'
#' @return A one-row \code{data.frame} (\code{instrument_id}, \code{uid}, \code{name}) of the only active instrument,
#' or \code{NULL} when none or several are registered (the user chooses, or leaves it empty).
#'
#' @details Nothing about the instrument is required: \code{\link{lcqc_db_record}} accepts \code{instrument = NULL};
#' its qualification (\code{qualified_until}, \code{qualification_ref}) is optional and checked only when the setting
#' \code{meta.require_qualification} is \code{1} (off by default) and an instrument was chosen; the batch flag
#' \code{instrument_mismatch} is raised only when an instrument is chosen and has a match text.
#'
#' @seealso \code{\link{lcqc_db_find_instrument}}
#' @export
lcqc_db_default_instrument <- function(db) {
  .lcqc_need_db()
  lcqc_db_read(db, .lcqc_default_instrument_con)
}

#' @title The extra-column volume and variance of an instrument
#'
#' @description The instrument's own band broadening as the database holds it (LCQC 1.5.0, database schema 3), for the
#' plate numbers corrected for the instrument (\code{Nc}, see \code{\link{chrom_tplate}}). The values are measured with a
#' zero-dead-volume union in place of the column (\code{\link{lcqc_system_dispersion}}) and saved with
#' \code{\link{lcqc_db_register_save}} (or on the Registers page of the app, or from tab 8).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param instrument The instrument: its id, uid or name.
#'
#' @return A one-row \code{data.frame} with \code{instrument_id}, \code{name}, \code{ec_vol} (extra-column volume, uL;
#' \code{NA} when not given), \code{ec_var} (extra-column variance, uL^2), \code{flow} (the flow rate it was measured
#' at, mL/min; \code{NA} when not given) and \code{measured_on} (\code{"YYYY-MM-DD"} or \code{NA}); \code{NULL} when the
#' instrument has no extra-column variance or the database is older than schema 3.
#'
#' @details In the app, a batch run on an instrument with these values uses them for the corrected plate numbers
#' (the values of tab 8 otherwise). The variance is given in volume units (uL^2), so it holds at other flow rates; it is
#' converted to time units with the flow rate of the run.
#'
#' @seealso \code{\link{lcqc_system_dispersion}}, \code{\link{chrom_tplate}}
#' @export
lcqc_db_instrument_dispersion <- function(db, instrument) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    if (!isTRUE(.lcqc_con_schema(con) >= 3L)) return(NULL)
    id <- .lcqc_db_find_id(con, "instrument", instrument)
    r <- DBI::dbGetQuery(con, "SELECT instrument_id, name, ec_volume_ul, ec_variance_ul2, ec_flow_ml_min, ec_measured_on
                               FROM instrument WHERE instrument_id = ?", params = list(.lcqc_id(id)))
    if (!nrow(r) || is.na(r$ec_variance_ul2[1])) return(NULL)
    data.frame(instrument_id = as.numeric(r$instrument_id[1]), name = r$name[1], ec_vol = as.numeric(r$ec_volume_ul[1]),
               ec_var = as.numeric(r$ec_variance_ul2[1]), flow = as.numeric(r$ec_flow_ml_min[1]),
               measured_on = as.character(r$ec_measured_on[1]), stringsAsFactors = FALSE)
  })
}

#The instrument offered by default inside a transaction (lcqc_db_default_instrument(), lcqc_db_record_check()): the
#only active instrument (instrument_id, uid, name), or NULL.
.lcqc_default_instrument_con <- function(con) {
  ins <- DBI::dbGetQuery(con, "SELECT instrument_id, uid, name FROM instrument WHERE status = 'active' ORDER BY name")
  if (nrow(ins) == 1L) ins else NULL
}

#The batch flag instrument_mismatch (4.1, Q10) inside a transaction: TRUE only when an instrument is chosen, it has a
#match text, and the file names an instrument (instrument_name) that none of the match lines finds (case ignored,
#substring, as lcqc_db_find_instrument()). No instrument chosen, no match text, or a file without an instrument name:
#FALSE.
.lcqc_instrument_mismatch <- function(con, instrument_id, instrument_name) {
  if (is.null(instrument_id) || !length(instrument_id) || is.na(instrument_id[1])) return(FALSE)
  if (.lcqc_blank(instrument_name)) return(FALSE)
  m <- DBI::dbGetQuery(con, "SELECT match_text FROM instrument WHERE instrument_id = ?",
                       params = list(.lcqc_id(instrument_id)))$match_text
  if (!length(m) || .lcqc_blank(m)) return(FALSE)
  lines <- trimws(strsplit(m, "\n", fixed = TRUE)[[1]])
  lines <- stringi::stri_trans_tolower(lines[nzchar(lines)], locale = "en")
  if (!length(lines)) return(FALSE)
  x <- stringi::stri_trans_tolower(enc2utf8(as.character(instrument_name[1])), locale = "en")
  !any(stringi::stri_detect_fixed(x, lines))
}

#The instrument part of certificate rule 6 (5.5, Q10) inside a transaction: qualification is optional and off; it is
#checked only when meta.require_qualification is '1' and an instrument is chosen. on: the injection date (a Date or
#text 'YYYY-MM-DD'). Returns NULL (nothing to object), or list(code = "instrument_unqualified" (no qualified_until) |
#"instrument_qualification_expired", qualified_until).
.lcqc_instrument_qualification <- function(con, instrument_id, on = Sys.Date()) {
  if (is.null(instrument_id) || !length(instrument_id) || is.na(instrument_id[1])) return(NULL)
  if (!identical(trimws(.lcqc_db_meta_get(con, "require_qualification")), "1")) return(NULL)
  q <- DBI::dbGetQuery(con, "SELECT qualified_until FROM instrument WHERE instrument_id = ?",
                       params = list(.lcqc_id(instrument_id)))$qualified_until
  if (!length(q) || is.na(q)) return(list(code = "instrument_unqualified", qualified_until = NA_character_))
  if (q < format(as.Date(on), "%Y-%m-%d")) return(list(code = "instrument_qualification_expired", qualified_until = q))
  NULL
}
