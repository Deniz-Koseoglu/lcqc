#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE INFORMATION for the app's Settings and Lots pages (design/phase2_database_spec.md 4.7, 4.10): what the
#database holds and how it is backed up, the backup settings, and everything about one lot. The app builds no SQL,
#so these reads and the one meta write live here.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title What an LCQC database holds and how it is backed up
#'
#' @description \code{lcqc_db_info()} returns the facts the Settings page of the app shows: file and archive size,
#' record counts, the \code{meta} values (last snapshot and its lock time, last external backup, last check, backup
#' target) and the snapshots available for a restore. \code{lcqc_db_backup_settings()} sets the second backup target,
#' its interval and whether IT backs up the database folder.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); writable for \code{lcqc_db_backup_settings()}.
#' @param snapshots \code{TRUE} (default) to list the snapshot files of the backup folder and of the backup target.
#' @param target The folder of the second backup (another disk or server; a UNC path is preferred), \code{""} to
#' remove it, or \code{NULL} to leave it unchanged.
#' @param every_days How often (in days) the backup to \code{target} runs with the daily snapshot (default 7), or
#' \code{NULL} to leave it unchanged.
#' @param it_backup \code{TRUE} when IT backs up the database folder (the weekly reminder then stops), \code{FALSE}, or
#' \code{NULL} to leave it unchanged.
#'
#' @return \code{lcqc_db_info()}: a \code{list} with \code{path}, \code{uid}, \code{name}, \code{schema},
#' \code{readonly}, \code{file_size} (bytes), \code{meta} (a named \code{list} of the \code{meta} values),
#' \code{counts} (a named \code{list}: \code{product_lines}, \code{products}, \code{lots}, \code{columns},
#' \code{analyses}, \code{documents}, \code{events}, \code{shipments}, \code{attention}), \code{archive}
#' (\code{list(dir, exists, files, bytes)} from the archive register) and \code{snapshots} (a \code{data.frame} with
#' \code{file}, \code{path}, \code{kind} (\code{"daily"}, \code{"before_schema"}, \code{"external"} or
#' \code{"other"}), \code{size} and \code{modified}, newest first). \code{lcqc_db_backup_settings()}: the changed
#' values (a named \code{list} of old and new values), invisibly.
#'
#' @details The backup settings are recorded as one event (\code{database}/\code{update}) with the old and new
#' values. A target in a cloud-sync folder is accepted (it is a copy, not the live database) but the path must be a
#' folder, not the database folder itself.
#'
#' @seealso \code{\link{lcqc_db_backup}}, \code{\link{lcqc_db_check}}
#' @export
lcqc_db_info <- function(db, snapshots = TRUE) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  out <- lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    m <- DBI::dbGetQuery(con, "SELECT key, value FROM meta")
    n <- function(sql) as.numeric(DBI::dbGetQuery(con, sql)[[1]][1])
    counts <- list(product_lines = n("SELECT COUNT(*) FROM product_line"), products = n("SELECT COUNT(*) FROM product"),
                   lots = n("SELECT COUNT(*) FROM lot"), columns = n("SELECT COUNT(*) FROM lc_column"),
                   analyses = n("SELECT COUNT(*) FROM analysis"), documents = n("SELECT COUNT(*) FROM document"),
                   events = n("SELECT COUNT(*) FROM event"), shipments = n("SELECT COUNT(*) FROM shipment"),
                   attention = n("SELECT COUNT(*) FROM lc_column WHERE attention IS NOT NULL"))
    arch <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n, COALESCE(SUM(size_bytes), 0) AS bytes FROM archive_file")
    list(meta = stats::setNames(as.list(m$value), m$key), counts = counts,
         archive = list(files = as.numeric(arch$n), bytes = as.numeric(arch$bytes)))
  })
  info <- list(path = db$path, uid = db$uid, name = db$name, schema = db$schema, readonly = isTRUE(db$readonly),
               file_size = suppressWarnings(as.numeric(file.size(db$path))), meta = out$meta, counts = out$counts,
               archive = c(list(dir = db$archive, exists = dir.exists(db$archive)), out$archive))
  info$snapshots <- if (isTRUE(snapshots)) .lcqc_db_snapshot_files(db, out$meta$backup_target) else
    .lcqc_db_snapshot_files(NULL, NULL)
  info
}

#The snapshot files of the backup folder and of the backup target, newest first.
.lcqc_db_snapshot_files <- function(db, target = NULL) {
  empty <- data.frame(file = character(), path = character(), kind = character(), size = numeric(),
                      modified = as.POSIXct(character()), stringsAsFactors = FALSE)
  if (is.null(db)) return(empty)
  dirs <- c(daily = db$backups)
  if (!is.null(target) && length(target) == 1L && !is.na(target) && nzchar(target)) {
    dirs <- c(dirs, external = file.path(gsub("\\\\", "/", target), "db"))
  }
  rows <- lapply(names(dirs), function(k) {
    d <- dirs[[k]]
    f <- tryCatch(if (dir.exists(d)) list.files(d, pattern = "[.]sqlite$", full.names = TRUE) else character(),
                  error = function(e) character())
    if (!length(f)) return(NULL)
    kind <- if (k == "external") rep("external", length(f)) else
      ifelse(grepl("^lcqc-[0-9]{4}-[0-9]{2}-[0-9]{2}[.]sqlite$", basename(f)), "daily",
             ifelse(grepl("^before-schema-", basename(f)), "before_schema", "other"))
    fi <- file.info(f)
    data.frame(file = basename(f), path = normalizePath(f, winslash = "/", mustWork = FALSE), kind = kind,
               size = as.numeric(fi$size), modified = fi$mtime, stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  out <- out[order(out$modified, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' @rdname lcqc_db_info
#' @export
lcqc_db_backup_settings <- function(db, target = NULL, every_days = NULL, it_backup = NULL) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (isTRUE(db$readonly)) .lcqc_db_abort_readonly(db)
  new <- list()
  if (!is.null(target)) {
    target <- .lcqc_clean_text(as.character(target))[1]
    if (!is.na(target)) {
      target <- gsub("\\\\", "/", enc2utf8(target))
      if (identical(.lcqc_db_norm_path(target), .lcqc_db_norm_path(db$dir))) {
        .lcqc_abort("lcqc_db_rule", "The backup target must be another folder than the database folder.",
                    code = "backup_target", path = target)
      }
    }
    new$backup_target <- target
  }
  if (!is.null(every_days)) {
    d <- suppressWarnings(as.numeric(every_days))[1]
    if (is.na(d) || d < 1 || d > 365 || d != round(d)) {
      .lcqc_abort("lcqc_db_rule", "The backup interval must be a whole number of days from 1 to 365.",
                  code = "backup_every_days")
    }
    new$backup_every_days <- format(d, scientific = FALSE)
  }
  if (!is.null(it_backup)) new$it_backup <- if (isTRUE(as.logical(it_backup))) "1" else "0"
  if (!length(new)) return(invisible(list()))
  res <- lcqc_db_write(db, function(con, ctx) {
    changes <- list()
    for (k in names(new)) {
      old <- .lcqc_db_meta_get(con, k)
      v <- new[[k]]
      if (identical(if (is.na(old)) NA_character_ else old, if (is.null(v)) NA_character_ else v)) next
      .lcqc_db_meta_set(con, k, v)
      changes[[k]] <- list(if (is.na(old)) NULL else old, if (is.na(v)) NULL else v)
    }
    if (length(changes)) .lcqc_db_log(con, ctx, "database", NULL, "update", detail = changes)
    changes
  })
  invisible(res)
}

#' @title Everything about one lot
#'
#' @description Returns a lot with its properties (its CoA data), documents, child lots, the products packed from it
#' (with column counts by status) and its columns: what the Lots page of the app shows.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param lot The lot: its id or lot number.
#'
#' @return A \code{list} with \code{lot} (one row, with \code{line_name}, \code{parent_lot_number} and
#' \code{parent_status}), \code{properties}, \code{documents} (linked to the lot directly or through
#' \code{document_link}), \code{children} (child lots), \code{products} (\code{product_id}, \code{part_number},
#' \code{name}, \code{n_columns}) and \code{columns} (as \code{\link{lcqc_db_list}} gives them, child lots included,
#' scrapped and voided columns too).
#'
#' @seealso \code{\link{lcqc_db_lot_save}}, \code{\link{lcqc_db_column}}
#' @export
lcqc_db_lot <- function(db, lot) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  out <- lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    id <- .lcqc_db_find_id(con, "lot", lot)
    l <- DBI::dbGetQuery(con, "SELECT l.*, pl.name AS line_name, pr.lot_number AS parent_lot_number,
                                      pr.status AS parent_status
                                 FROM lot l LEFT JOIN product_line pl ON pl.line_id = l.line_id
                                 LEFT JOIN lot pr ON pr.lot_id = l.parent_lot_id WHERE l.lot_id = ?", params = list(id))
    props <- DBI::dbGetQuery(con, "SELECT name, value_num, value_text, unit, method, updated_at, updated_by
                                     FROM lot_property WHERE lot_id = ? ORDER BY name", params = list(id))
    docs <- DBI::dbGetQuery(con, "SELECT d.* FROM document d WHERE d.lot_id = ?
                                     OR d.document_id IN (SELECT document_id FROM document_link
                                                           WHERE entity = 'lot' AND entity_id = ?)
                                   ORDER BY d.issued_at", params = list(id, id))
    children <- DBI::dbGetQuery(con, "SELECT lot_id, lot_number, kind, status FROM lot WHERE parent_lot_id = ?
                                       ORDER BY lot_key", params = list(id))
    products <- DBI::dbGetQuery(con, "SELECT p.product_id, p.part_number, p.name, COUNT(*) AS n_columns
                                        FROM lc_column c JOIN product p ON p.product_id = c.product_id
                                        LEFT JOIN lot l ON l.lot_id = c.lot_id
                                       WHERE c.lot_id = ? OR l.parent_lot_id = ?
                                       GROUP BY p.product_id ORDER BY p.part_key", params = list(id, id))
    list(id = id, lot = l, properties = props, documents = docs, children = children, products = products)
  })
  out$columns <- lcqc_db_list(db, "column", filters = list(lot = out$id), include_inactive = TRUE, limit = 100000L)
  out$id <- NULL
  out
}
