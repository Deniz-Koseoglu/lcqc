#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#THE ARCHIVE of an LCQC database (section 2 of design/phase2_database_spec.md): every saved analysis, trace, document
#and imported spreadsheet, kept unchanged in '<database folder>/lcqc-archive/<kind>/<ab>/<sha256>.<ext>' and named by
#its SHA-256, so a swapped or damaged file is detected when it is opened. Files are copied in before the database
#transaction that records them (a file without a row is a harmless orphan; a row without a file cannot arise from
#LCQC), and never changed or deleted afterwards.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The sub-folder of each kind of archived file.
.lcqc_archive_dirs <- c(analysis = "analyses", trace = "traces", document = "documents", import = "imports",
                        asset = "assets", batch = "batches")

#The archive root of a database: an lcqc_db object, or a list with $archive (the background I/O process gets one).
.lcqc_archive_root <- function(db) {
  root <- if (is.character(db) && length(db) == 1L) db else db$archive
  if (is.null(root) || is.na(root) || !nzchar(root)) stop("The database has no archive folder.", call. = FALSE)
  gsub("\\\\", "/", root)
}

#The file extension (with its dot) under which a file of this kind is archived. Assets (certificate logos, Phase 3)
#are PNG or JPEG images (.png / .jpg); a batch summary is JSON (.json).
.lcqc_archive_ext <- function(kind, original_name = NULL) {
  if (kind == "analysis") return(".lcqc")
  if (kind == "trace") return(".trace")
  if (kind == "batch") return(".json")
  ext <- tolower(tools::file_ext(as.character(original_name %||% "")))
  if (kind == "asset") {
    if (length(ext) == 1L && !is.na(ext) && ext %in% c("jpg", "jpeg")) return(".jpg")
    if (length(ext) == 1L && !is.na(ext) && ext == "png") return(".png")
    stop("An asset must be a PNG or JPEG image (.png, .jpg or .jpeg).", call. = FALSE)
  }
  if (length(ext) != 1L || is.na(ext) || !grepl("^[a-z0-9]{1,8}$", ext)) "" else paste0(".", ext)
}

#The relative path of a file in the archive (archive_file.rel_path).
.lcqc_archive_rel <- function(kind, sha, ext) paste0(.lcqc_archive_dirs[[kind]], "/", substr(sha, 1, 2), "/", sha, ext)

#Is this a SHA-256 in lower-case hexadecimal?
.lcqc_is_sha <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && grepl("^[0-9a-f]{64}$", x)

#' @title Put a file into the archive of an LCQC database
#'
#' @description Copies a file (an analysis, a trace, a document such as a report PDF or a certificate, or an imported
#' spreadsheet) into the archive of the database, under its SHA-256 fingerprint, and checks the copy.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}), or a \code{list} with \code{archive}, the archive folder
#' (as the background I/O process of the app receives it).
#' @param file The path of the local file to archive.
#' @param kind \code{"analysis"} (a \code{.lcqc} file), \code{"document"}, \code{"import"}, \code{"trace"},
#' \code{"asset"} (a PNG or JPEG image such as a certificate logo) or \code{"batch"} (a batch summary, JSON).
#' @param original_name The file's own name, kept with the archive record (default: \code{basename(file)}).
#'
#' @return A \code{list} with \code{sha256}, \code{rel_path} (relative to the archive folder, with \code{/}),
#' \code{size} (bytes), \code{existed} (\code{TRUE} when the archive already held this content), \code{kind} and
#' \code{original_name}: what the transaction that records the file needs.
#'
#' @details The file is hashed, copied to a short temporary name in \code{lcqc-archive/tmp}, the copy hashed again
#' (which proves the copy over the network), then renamed into place (atomic on one volume) and made read-only. When
#' the archive already holds a file of that name with the same content it is reused (two computers saving the same
#' file get one copy); with other content the archive file was altered, and \code{lcqc_archive_mismatch} is raised
#' without writing anything. No database row is written here: this runs outside any transaction (in the app, in its
#' background I/O process). A file archived without a row (the save stopped later) is an orphan, listed by the
#' database check, and recorded when it is saved again.
#'
#' @seealso \code{\link{lcqc_archive_get}}
#' @export
lcqc_archive_put <- function(db, file, kind = c("analysis", "document", "import", "trace", "asset", "batch"),
                             original_name = basename(file)) {
  kind <- match.arg(kind)
  root <- .lcqc_archive_root(db)
  if (!file.exists(file) || dir.exists(file)) stop("File not found: ", file, call. = FALSE)
  size <- file.size(file)
  if (is.na(size) || size <= 0) stop("An empty file cannot be archived: ", file, call. = FALSE)
  sha <- lcqc_sha256(path = file)
  rel <- .lcqc_archive_rel(kind, sha, .lcqc_archive_ext(kind, original_name))
  dest <- file.path(root, rel)
  out <- list(sha256 = sha, rel_path = rel, size = size, existed = FALSE, kind = kind,
              original_name = .lcqc_chr(original_name))
  same <- function() file.exists(dest) && identical(lcqc_sha256(path = dest), sha)
  if (file.exists(dest)) {
    if (!same()) {
      .lcqc_abort("lcqc_archive_mismatch", paste0("The archive file ", rel, " was altered: its content does not match ",
                                                  "its name. Nothing was written."),
                  sha256 = sha, rel_path = rel, path = dest)
    }
    out$existed <- TRUE
    return(out)
  }
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmpdir <- file.path(root, "tmp")
  dir.create(tmpdir, recursive = TRUE, showWarnings = FALSE)
  part <- file.path(tmpdir, sprintf("%s-%d.part", substr(sha, 1, 16), Sys.getpid()))
  on.exit(if (file.exists(part)) { Sys.chmod(part, "0666"); unlink(part) }, add = TRUE)
  if (!isTRUE(file.copy(file, part, overwrite = TRUE))) {
    .lcqc_abort("lcqc_db_unreachable", paste0("The file could not be copied into the archive folder ", root, "."),
                path = root)
  }
  if (!identical(lcqc_sha256(path = part), sha)) {
    .lcqc_abort("lcqc_archive_mismatch", "The copy in the archive differs from the file (a network or disk error). Try again.",
                sha256 = sha, rel_path = rel, path = part)
  }
  if (!isTRUE(file.rename(part, dest))) {
    #another computer may have just written the same file
    if (!same()) {
      .lcqc_abort("lcqc_db_unreachable", paste0("The file could not be moved into place in the archive (", rel, ")."),
                  path = dest)
    }
    out$existed <- TRUE
    return(out)
  }
  Sys.chmod(dest, "0444")
  out
}

#Copy an archive file to 'dest' and check the local copy against its name: list(ok, found) or a missing file.
.lcqc_archive_fetch <- function(root, rel, sha, dest) {
  src <- file.path(root, rel)
  if (!file.exists(src)) return(list(ok = FALSE, missing = TRUE, path = src))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(dest)) { Sys.chmod(dest, "0666"); unlink(dest) }
  if (!isTRUE(file.copy(src, dest, overwrite = TRUE))) return(list(ok = FALSE, missing = TRUE, path = src))
  Sys.chmod(dest, "0666")
  found <- lcqc_sha256(path = dest)
  list(ok = identical(found, sha), missing = FALSE, found = found, path = src)
}

#Log an archive problem (database/archive_issue) when the database can be written; never fails.
.lcqc_archive_log_issue <- function(db, sha, rel, problem, found = NULL) {
  if (!inherits(db, "lcqc_db") || isTRUE(db$readonly)) return(invisible(FALSE))
  ok <- tryCatch({
    lcqc_db_write(db, function(con, ctx) {
      .lcqc_db_log(con, ctx, "database", NULL, "archive_issue",
                   detail = list(sha256 = sha, rel_path = rel, problem = problem, found = found))
    })
    TRUE
  }, error = function(e) FALSE)
  invisible(ok)
}

#' @title Get a verified copy of an archived file
#'
#' @description Copies a file from the archive of the database to a local file and checks that its content still
#' matches its fingerprint.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param sha256 The SHA-256 of the file (as in \code{archive_file}, e.g. \code{analysis.file_sha256}).
#' @param dest The local path of the copy (default: a temporary file with the archived file's extension).
#'
#' @return The path of the verified local copy (\code{dest}).
#'
#' @details The archive file is copied first and the \emph{local} copy is hashed, so the network is read only once and
#' what is checked is exactly what is then used. A missing file raises \code{lcqc_archive_missing}; a copy whose hash
#' differs raises \code{lcqc_archive_mismatch} (with \code{$expected} and \code{$found}), deletes the copy and logs
#' the event \code{database}/\code{archive_issue}. A fingerprint the database does not know raises
#' \code{lcqc_db_not_found}. Analysis files are then checked by their own MD5 when they are read
#' (\code{\link{lcqc_analysis_file_read}}).
#'
#' @seealso \code{\link{lcqc_archive_put}}, \code{\link{lcqc_db_analysis_file}}
#' @export
lcqc_archive_get <- function(db, sha256, dest = NULL) {
  .lcqc_check_db(db)
  if (!.lcqc_is_sha(sha256)) stop("'sha256' must be a SHA-256 (64 lower-case hexadecimal characters).", call. = FALSE)
  row <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT sha256, kind, rel_path FROM archive_file WHERE sha256 = ?", params = list(sha256))
  })
  if (!nrow(row)) {
    .lcqc_abort("lcqc_db_not_found", paste0("The archive has no file ", substr(sha256, 1, 12), "..."),
                entity = "archive_file", id = sha256)
  }
  if (is.null(dest)) dest <- tempfile(fileext = paste0(".", tools::file_ext(row$rel_path)))
  .lcqc_archive_get_row(db, row$rel_path, sha256, dest)
}

#The work of lcqc_archive_get() once the row is known (used for many files at once).
.lcqc_archive_get_row <- function(db, rel, sha, dest) {
  root <- .lcqc_archive_root(db)
  res <- .lcqc_archive_fetch(root, rel, sha, dest)
  if (isTRUE(res$missing)) {
    .lcqc_abort("lcqc_archive_missing", paste0("The archive file ", rel, " is missing (", res$path, ")."),
                sha256 = sha, rel_path = rel, path = res$path)
  }
  if (!res$ok) {
    unlink(dest)
    .lcqc_archive_log_issue(db, sha, rel, "mismatch", res$found)
    .lcqc_abort("lcqc_archive_mismatch", paste0("The archive file ", rel, " was altered: its content does not match ",
                                                "its fingerprint. It was not opened."),
                expected = sha, found = res$found, sha256 = sha, rel_path = rel, path = res$path)
  }
  dest
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Check of the archive (2.3): registered as 'archive' in .lcqc_db_checks (R/db_maint.R runs it)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_check_rows <- function(check = character(), severity = character(), object = character(), detail = character()) {
  data.frame(check = check, severity = severity, object = object, detail = detail, stringsAsFactors = FALSE)
}

#Problems of the archive: function(db, scope, progress) -> data.frame(check, severity, object, detail).
#quick: the files recorded since the last check exist (archive folder present); full and deep: every file exists and
#matches its SHA-256, orphans (files without a row) are listed, stale tmp/*.part (older than a day) are deleted.
.lcqc_db_check_archive <- function(db, scope = c("quick", "full", "deep"), progress = NULL) {
  scope <- match.arg(scope)
  root <- .lcqc_archive_root(db)
  out <- .lcqc_check_rows()
  add <- function(severity, object, detail) out[nrow(out) + 1L, ] <<- list("archive", severity, object, detail)
  if (!dir.exists(root)) {
    add("error", root, "the archive folder is missing: analyses cannot be opened")
    return(out)
  }
  rows <- lcqc_db_read(db, function(con) {
    if (scope == "quick") {
      last <- DBI::dbGetQuery(con, "SELECT MAX(at) AS at FROM event WHERE entity = 'database' AND action = 'check'")$at
      if (length(last) && !is.na(last)) {
        DBI::dbGetQuery(con, "SELECT sha256, kind, rel_path, size_bytes FROM archive_file WHERE added_at >= ?",
                        params = list(last))
      } else {
        DBI::dbGetQuery(con, "SELECT sha256, kind, rel_path, size_bytes FROM archive_file")
      }
    } else {
      DBI::dbGetQuery(con, "SELECT sha256, kind, rel_path, size_bytes FROM archive_file")
    }
  })
  n <- nrow(rows)
  for (i in seq_len(n)) {
    if (is.function(progress) && (i %% 50L == 0L || i == n)) try(progress(i / n, "archive"), silent = TRUE)
    p <- file.path(root, rows$rel_path[i])
    if (!file.exists(p)) {
      add("error", rows$rel_path[i], "file missing")
      next
    }
    if (scope != "quick") {
      h <- tryCatch(lcqc_sha256(path = p), error = function(e) NA_character_)
      if (!identical(h, rows$sha256[i])) add("error", rows$rel_path[i], paste0("content changed (SHA-256 ", h, ")"))
    }
  }
  if (scope != "quick") {
    known <- rows$rel_path
    for (k in unname(.lcqc_archive_dirs)) {
      fs <- list.files(file.path(root, k), recursive = TRUE, all.files = FALSE)
      if (!length(fs)) next
      fs <- paste0(k, "/", fs)
      for (f in setdiff(fs, known)) add("warning", f, "orphan: archived but not recorded in the database")
    }
    parts <- list.files(file.path(root, "tmp"), pattern = "\\.part$", full.names = TRUE)
    old <- parts[!is.na(file.mtime(parts)) & difftime(Sys.time(), file.mtime(parts), units = "days") > 1]
    for (f in old) {
      Sys.chmod(f, "0666")
      if (unlink(f) == 0L) add("info", paste0("tmp/", basename(f)), "stale partial copy deleted")
    }
  }
  out
}
