#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE CONNECTIONS: status, creation, opening, reads and writes of the LCQC database (sections 1.6, 1.7 and 3 of
#design/phase2_database_spec.md). SQLite through DBI/RSQLite (both suggested; every entry point calls .lcqc_need_db()).
#
#Rules: one short connection per operation (lcqc_db_read / lcqc_db_write open, run, close); rollback journal, never
#WAL; synchronous = FULL; read-write flags for every connection of a writable database (so a hot journal is rolled
#back by the first read); writes in BEGIN IMMEDIATE with an identity check inside the transaction, change_seq + 1
#and one hash-chained event per change (.lcqc_db_log). Errors are classed conditions (lcqc_db_*), trigger errors are
#mapped by their 'lcqc:<code>:' prefix (.lcqc_db_map_error).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Small helpers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Build (not raise) a classed LCQC condition. Classes: c(class, 'lcqc_db_error' for lcqc_db_*, 'lcqc_error').
#Extra named arguments become fields of the condition (e.g. $code, $path, $existing).
.lcqc_cnd <- function(class, message, ..., parent = NULL) {
  cls <- unique(c(class, if (any(startsWith(class, "lcqc_db_"))) "lcqc_db_error", "lcqc_error"))
  rlang::error_cnd(class = cls, message = message, ..., parent = parent, call = NULL)
}
#Raise a classed LCQC condition (English message; the app translates by class).
.lcqc_abort <- function(class, message, ..., parent = NULL) {
  stop(.lcqc_cnd(class, message, ..., parent = parent))
}

#Whether the database packages are installed. A function of its own so that tests can mock it
#(testthat::local_mocked_bindings(.lcqc_db_pkgs_ok = function() FALSE, .package = "lcqc")).
.lcqc_db_pkgs_ok <- function() {
  all(vapply(c("DBI", "RSQLite", "jsonlite"), requireNamespace, logical(1), quietly = TRUE))
}
#Stop with lcqc_db_no_driver unless the database packages are installed.
.lcqc_need_db <- function() {
  if (!.lcqc_db_pkgs_ok()) {
    cmd <- 'install.packages(c("DBI", "RSQLite", "jsonlite"))'
    .lcqc_abort("lcqc_db_no_driver", paste0("The LCQC database needs the R packages DBI, RSQLite and jsonlite. ",
                                            "Install them with: ", cmd), install = cmd)
  }
  invisible(TRUE)
}

#NULL / empty -> NA of the type; used for DBI parameters, which must be length 1.
.lcqc_chr <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_character_ else enc2utf8(as.character(x[1]))
.lcqc_int <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_integer_ else .lcqc_id(x)
#A single whole number (a row id): integer when it fits, else a whole double. Stops otherwise.
.lcqc_id <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) stop("An id must be a single number.", call. = FALSE)
  x <- as.numeric(x)
  if (!is.finite(x) || x != round(x)) stop("An id must be a whole number.", call. = FALSE)
  if (abs(x) < 2^31) as.integer(x) else x
}
.lcqc_version <- function() tryCatch(as.character(utils::packageVersion("lcqc")), error = function(e) NA_character_)
.lcqc_tz_offset <- function(time = Sys.time()) {
  z <- format(time, "%z")
  if (!grepl("^[+-][0-9]{4}$", z)) return(NA_character_)
  paste0(substr(z, 1, 3), ":", substr(z, 4, 5))
}
.lcqc_computer <- function() {
  pc <- Sys.getenv("COMPUTERNAME")
  if (!nzchar(pc)) pc <- tryCatch(unname(Sys.info()[["nodename"]]), error = function(e) "")
  enc2utf8(pc)
}

#Clock and sleep of the maintenance code, functions of their own so that tests can mock them.
.lcqc_db_time <- function() Sys.time()
.lcqc_db_sleep <- function(s) Sys.sleep(s)

#' Current time in UTC as stored in the database
#'
#' @param time A \code{POSIXct} time (default: now).
#' @return A \code{character} string \code{YYYY-MM-DDTHH:MM:SS.sssZ}.
#' @keywords internal
#' @noRd
lcqc_now_utc <- function(time = Sys.time()) {
  format(as.POSIXct(time), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
}

#A random 32-hex uid from SQLite's randomblob() (never R's RNG, which set.seed() makes repeatable).
.lcqc_uid <- function(con = NULL) {
  if (is.null(con)) {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }
  DBI::dbGetQuery(con, "SELECT lower(hex(randomblob(16))) AS u")$u
}

#JSON for event details and other text columns: NULL -> NA (SQL NULL); a single string is stored as it is.
.lcqc_json <- function(x) {
  if (is.null(x)) return(NA_character_)
  if (is.character(x) && length(x) == 1L && is.null(names(x))) return(enc2utf8(x))
  flat <- .lcqc_json_flat(x)
  if (!is.null(flat)) return(flat)
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
}

#Fast JSON of a flat named list of single values (text, whole numbers, logicals, NULL/NA), the usual event detail of a
#created row; NULL when the list is not of that kind (jsonlite is used then).
.lcqc_json_flat <- function(x) {
  if (!is.list(x) || !length(x) || is.null(names(x))) return(NULL)
  nm <- names(x)
  if (any(!nzchar(nm)) || any(grepl("[\"\\\001-\037]", nm, useBytes = TRUE))) return(NULL)
  len <- lengths(x)
  if (any(len > 1L) || !all(vapply(x, function(v) is.null(v) || (is.atomic(v) && is.null(attributes(v))),
                                   logical(1)))) return(NULL)
  vals <- rep("null", length(x))
  ok <- len == 1L
  v <- x[ok]
  isna <- vapply(v, is.na, logical(1))
  chr <- vapply(v, is.character, logical(1)) & !isna
  lgl <- vapply(v, is.logical, logical(1)) & !isna
  num <- vapply(v, is.numeric, logical(1)) & !isna
  out <- rep("null", length(v))
  if (any(chr)) {
    s <- enc2utf8(unlist(v[chr], use.names = FALSE))
    if (any(grepl("[\001-\010\013\014\016-\037]", s, useBytes = TRUE))) return(NULL)
    s <- gsub("\\", "\\\\", s, fixed = TRUE)
    s <- gsub("\"", "\\\"", s, fixed = TRUE)
    s <- gsub("\n", "\\n", gsub("\r", "\\r", gsub("\t", "\\t", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    out[chr] <- paste0("\"", s, "\"")
  }
  if (any(lgl)) out[lgl] <- ifelse(unlist(v[lgl], use.names = FALSE), "true", "false")
  if (any(num)) {
    n <- unlist(v[num], use.names = FALSE)
    if (any(!is.finite(n) | n != round(n) | abs(n) >= 2^31)) return(NULL)
    out[num] <- formatC(n, format = "d", big.mark = "")
  }
  vals[ok] <- out
  enc2utf8(paste0("{", paste0("\"", enc2utf8(nm), "\":", vals, collapse = ","), "}"))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Actor and process-level state
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Who is making database changes
#'
#' @description Builds the description of the person and computer making changes to the LCQC database. It is stored
#' with every recorded change.
#'
#' @param login The login, by default \code{USERDOMAIN\\USERNAME} on Windows (or \code{USERNAME} / \code{USER}).
#' @param name An optional display name (for example from the user's preferences), or \code{NULL}.
#'
#' @return A \code{list} with \code{login}, \code{name} (\code{NA} when not given), \code{computer} (the computer name),
#' \code{tz_offset} (the offset of the computer's local time from UTC, e.g. \code{"+03:00"}) and \code{lcqc_version}.
#'
#' @details Until user accounts arrive (Phase 4), the login text identifies who made a change. The time-zone offset is
#' taken again for each write transaction, so a change of daylight saving time during a session is recorded correctly.
#'
#' @export
#'
#' @examples
#' lcqc_db_actor(name = "A. Analyst")
lcqc_db_actor <- function(login = NULL, name = NULL) {
  if (is.null(login) || is.na(login) || !nzchar(trimws(login))) {
    user <- Sys.getenv("USERNAME")
    if (!nzchar(user)) user <- Sys.getenv("USER")
    if (!nzchar(user)) user <- tryCatch(unname(Sys.info()[["user"]]), error = function(e) "unknown")
    dom <- Sys.getenv("USERDOMAIN")
    login <- if (.Platform$OS.type == "windows" && nzchar(dom)) paste0(dom, "\\", user) else user
  }
  name <- if (is.null(name) || is.na(name) || !nzchar(trimws(name))) NA_character_ else enc2utf8(trimws(name))
  list(login = enc2utf8(as.character(login)), name = name, computer = .lcqc_computer(), tz_offset = .lcqc_tz_offset(),
       lcqc_version = .lcqc_version())
}

#The highest change_seq this R process committed or read, per db_uid (3.2). The app stores it in its preferences.
.lcqc_db_cache <- new.env(parent = emptyenv())
.lcqc_db_seen_set <- function(uid, seq) {
  if (is.null(uid) || is.na(uid) || is.null(seq) || is.na(seq)) return(invisible(NULL))
  old <- .lcqc_db_cache[[uid]]
  .lcqc_db_cache[[uid]] <- max(c(old, as.numeric(seq)))
  invisible(NULL)
}
#Highest change_seq of this database seen by this R process (NA when none).
.lcqc_db_last_seq <- function(db) {
  v <- .lcqc_db_cache[[db$uid %||% ""]]
  if (is.null(v)) NA_real_ else v
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Paths, cloud folders, markers, file header
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Absolute path with '/' separators (the folder normalised when it exists; the file name kept as given).
.lcqc_db_norm_path <- function(path) {
  path <- enc2utf8(path.expand(as.character(path)))
  d <- dirname(path)
  if (dir.exists(d)) d <- normalizePath(d, winslash = "/", mustWork = FALSE)
  d <- gsub("\\\\", "/", d)
  if (grepl("^[A-Za-z]:$", d)) d <- paste0(d, "/")
  file.path(sub("/$", "", d), basename(path))
}
.lcqc_is_abs <- function(x) grepl("^([A-Za-z]:)?[/\\\\]", x)
.lcqc_path_segments <- function(p) {
  s <- strsplit(gsub("\\\\", "/", enc2utf8(p)), "/", fixed = TRUE)[[1]]
  stringi::stri_trans_tolower(s[nzchar(s)])
}

#Known cloud-sync roots (3.3): OneDrive environment variables, Dropbox paths from info.json, Google Drive, iCloud
#Drive and Box folders in the user profile.
.lcqc_db_cloud_roots <- function() {
  roots <- Sys.getenv(c("OneDrive", "OneDriveCommercial", "OneDriveConsumer"), unset = "")
  up <- Sys.getenv("USERPROFILE")
  if (nzchar(up)) roots <- c(roots, file.path(up, c("Google Drive", "iCloudDrive", "Box")))
  for (f in c(file.path(Sys.getenv("APPDATA"), "Dropbox", "info.json"),
              file.path(Sys.getenv("LOCALAPPDATA"), "Dropbox", "info.json"))) {
    if (nzchar(f) && file.exists(f)) {
      info <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
      if (is.list(info)) {
        p <- unlist(lapply(info, function(e) if (is.list(e)) e$path else NULL))
        roots <- c(roots, as.character(p))
      }
    }
  }
  unique(roots[!is.na(roots) & nzchar(roots)])
}

#Whether a path lies in a cloud-sync folder: whole path segments compared (case-insensitive), never substrings
#(\\srv\QC\Toolbox is not Box). A segment named exactly 'My Drive' or 'Google Drive' also counts.
.lcqc_db_is_cloud <- function(path, roots = .lcqc_db_cloud_roots()) {
  segs <- .lcqc_path_segments(path)
  if (any(segs %in% c("my drive", "google drive"))) return(TRUE)
  for (r in roots) {
    rs <- .lcqc_path_segments(r)
    if (length(rs) && length(rs) <= length(segs) && all(segs[seq_along(rs)] == rs)) return(TRUE)
  }
  FALSE
}

#The new path that MOVED.txt in the database folder gives for this file, or NA. MOVED.txt is JSON
#{"<old file name>": "<new path>", ...}, written by a move or a restore (3.5); names compared ignoring case.
.lcqc_db_moved_marker <- function(path) {
  f <- file.path(dirname(path), "MOVED.txt")
  if (!file.exists(f)) return(NA_character_)
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(x) || is.null(names(x))) return(NA_character_)
  hit <- which(tolower(names(x)) == tolower(basename(path)))
  if (!length(hit)) return(NA_character_)
  v <- x[[hit[1]]]
  if (is.null(v) || !length(v)) NA_character_ else enc2utf8(as.character(v[[1]]))
}

#The first 100 bytes of an SQLite file, read without SQLite (no lock needed: the lock bytes lie at 1 GiB).
.lcqc_db_header <- function(path) {
  size <- file.size(path)
  h <- tryCatch({
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    readBin(con, "raw", 100L)
  }, error = function(e) raw(0))
  if (length(h) < 100L) return(list(sqlite = FALSE, size = size))
  be <- function(b) sum(as.numeric(as.integer(b)) * 256^((length(b) - 1):0))
  ps <- be(h[17:18])
  if (ps == 1) ps <- 65536
  list(sqlite = identical(h[1:16], c(charToRaw("SQLite format 3"), as.raw(0))), size = size, page_size = ps,
       change = be(h[25:28]), n_pages = be(h[29:32]), valid_for = be(h[93:96]), user_version = be(h[61:64]),
       app_id = be(h[69:72]))
}
#A file shorter than its header says (only meaningful when no journal is present).
.lcqc_db_truncated <- function(hdr) {
  isTRUE(hdr$sqlite) && hdr$n_pages > 0 && hdr$change == hdr$valid_for && hdr$size < hdr$page_size * hdr$n_pages
}

#Write access to the database file and its folder (SQLite creates the journal next to the file).
#Functions of their own so that tests can mock them.
.lcqc_db_dir_writable <- function(dir) {
  f <- file.path(dir, sprintf(".lcqc-writeprobe-%s-%d.tmp", gsub("[^A-Za-z0-9_-]", "_", .lcqc_computer()),
                              Sys.getpid()))
  ok <- tryCatch(suppressWarnings(file.create(f, showWarnings = FALSE)), error = function(e) FALSE)
  if (isTRUE(ok)) unlink(f)
  isTRUE(ok)
}
.lcqc_db_can_write <- function(path) {
  isTRUE(file.access(path, 2L) == 0L) && .lcqc_db_dir_writable(dirname(path))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Connections and error mapping
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Open one connection with the flags and PRAGMAs of 3.1. rw: read-write flags (never create, except create = TRUE).
.lcqc_db_connect_path <- function(path, rw, busy_ms = getOption("lcqc.db_busy_ms", 10000L), create = FALSE) {
  flags <- if (create) RSQLite::SQLITE_RWC else if (rw) RSQLite::SQLITE_RW else RSQLite::SQLITE_RO
  #synchronous is set below, after the busy handler, so that a locked or damaged file raises an error (mapped by the
  #caller) instead of RSQLite's warning; RSQLite's own default would be "off".
  con <- DBI::dbConnect(RSQLite::SQLite(), enc2utf8(path), flags = flags, synchronous = NULL)
  ok <- FALSE
  on.exit(if (!ok) try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)
  RSQLite::sqliteSetBusyHandler(con, as.integer(busy_ms))
  for (p in c(if (rw || create) "PRAGMA synchronous = FULL", "PRAGMA foreign_keys = ON", "PRAGMA temp_store = MEMORY",
              "PRAGMA mmap_size = 0", "PRAGMA trusted_schema = OFF")) DBI::dbExecute(con, p)
  ok <- TRUE
  con
}

#Run fun(con) on a connection of its own, closed when done.
.lcqc_db_with_con <- function(path, rw, fun, busy_ms = getOption("lcqc.db_busy_ms", 10000L)) {
  con <- .lcqc_db_connect_path(path, rw = rw, busy_ms = busy_ms)
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)
  fun(con)
}

#One connection to an open database (3.1): read-write flags whenever the database is writable from this PC (also
#for reads, so the first read rolls back a hot journal); read-only flags only in the readonly / newer / corrupt /
#single_pc states. write = TRUE refuses a read-only database.
.lcqc_db_connect <- function(db, write = FALSE) {
  .lcqc_check_db(db)
  if (write && isTRUE(db$readonly)) .lcqc_db_abort_readonly(db)
  .lcqc_db_connect_path(db$path, rw = isTRUE(db$rw))
}

.lcqc_check_db <- function(db) {
  if (!inherits(db, "lcqc_db")) stop("'db' must be an open database (lcqc_db_open()).", call. = FALSE)
  invisible(TRUE)
}
.lcqc_db_abort_readonly <- function(db) {
  .lcqc_abort("lcqc_db_readonly", paste0("The database is open read-only (", db$readonly_reason %||% "read-only",
                                         "): nothing can be saved or changed."),
              reason = db$readonly_reason, path = db$path)
}

#Map a database error to a classed condition (returned, not raised). Trigger errors carry 'lcqc:<code>:' (1.1) and
#are mapped by the code only: status_initial / status_change -> lcqc_db_transition, any other -> lcqc_db_rule; both
#with $code. SQLite errors: UNIQUE -> lcqc_db_duplicate ($table, $columns, $existing = NULL), locked/busy ->
#lcqc_db_busy, malformed -> lcqc_db_corrupt, cannot open / I/O error -> lcqc_db_unreachable, read-only database ->
#lcqc_db_hot_journal on a read (write = FALSE) or lcqc_db_readonly otherwise, FOREIGN KEY / CHECK / NOT NULL ->
#lcqc_db_rule with code foreign_key / check / not_null. Conditions that are already LCQC conditions, and other errors,
#are returned unchanged.
.lcqc_db_map_error <- function(e, write = NA) {
  if (inherits(e, "lcqc_error")) return(e)
  msg <- if (inherits(e, "condition")) conditionMessage(e) else as.character(e)
  if (!inherits(e, "condition")) e <- simpleError(msg)
  m <- regmatches(msg, regexec("lcqc:([A-Za-z0-9_]+):[[:space:]]*([^\n]*)", msg))[[1]]
  if (length(m) == 3L) {
    cls <- if (m[2] %in% c("status_initial", "status_change")) "lcqc_db_transition" else "lcqc_db_rule"
    return(.lcqc_cnd(cls, m[3], code = m[2], parent = e))
  }
  has <- function(p) grepl(p, msg, ignore.case = TRUE)
  if (has("UNIQUE constraint failed")) {
    cols <- trimws(strsplit(sub("^.*UNIQUE constraint failed:[[:space:]]*", "", sub("\n.*$", "", msg)), ",")[[1]])
    tab <- unique(sub("\\..*$", "", cols))
    return(.lcqc_cnd("lcqc_db_duplicate", "This record already exists.", table = tab[1],
                     columns = sub("^[^.]*\\.", "", cols), existing = NULL, parent = e))
  }
  if (has("database is locked|database is busy|database table is locked|SQLITE_BUSY")) {
    return(.lcqc_cnd("lcqc_db_busy", "The database is busy (another computer is saving). Nothing was saved. Try again.",
                     parent = e))
  }
  if (has("attempt to write a readonly database")) {
    if (isFALSE(write)) {
      return(.lcqc_cnd("lcqc_db_hot_journal", paste0("A write to the database was interrupted; a computer with write ",
                                                    "access must open the database once."), parent = e))
    }
    return(.lcqc_cnd("lcqc_db_readonly", "The database file cannot be written from this computer.", parent = e))
  }
  if (has("malformed|file is not a database|is encrypted or is not a database")) {
    return(.lcqc_cnd("lcqc_db_corrupt", "The database file is damaged.", parent = e))
  }
  if (has("unable to open database file|disk I/O error|cannot open")) {
    return(.lcqc_cnd("lcqc_db_unreachable", "The database cannot be reached.", parent = e))
  }
  for (k in list(c("FOREIGN KEY constraint failed", "foreign_key"), c("CHECK constraint failed", "check"),
                 c("NOT NULL constraint failed", "not_null"))) {
    if (has(k[1])) return(.lcqc_cnd("lcqc_db_rule", msg, code = k[2], parent = e))
  }
  e
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Status (3.4)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_db_status_template <- function() {
  list(state = "none", path = NA_character_, dir = NA_character_, db_uid = NA_character_, db_name = NA_character_,
       schema = NA_integer_, app_schema = LCQC_DB_SCHEMA, min_reader = NA_integer_, readonly_reason = NA_character_,
       cloud = FALSE, moved_to = NA_character_, restored_from_uid = NA_character_, change_seq = NA_real_,
       path_warning = NA_character_, detail = NA_character_, genesis_uid = NA_character_, writable = NA,
       journal_mode = NA_character_, recovered = FALSE, meta = list())
}

#Database state from a mapped condition.
.lcqc_db_state_of <- function(cnd) {
  if (inherits(cnd, "lcqc_db_busy")) "locked"
  else if (inherits(cnd, "lcqc_db_hot_journal")) "hot_journal"
  else if (inherits(cnd, "lcqc_db_unreachable")) "unreachable"
  else if (inherits(cnd, "lcqc_db_readonly")) "readonly"
  else "corrupt"
}

#A read on an SQLITE_RO connection: TRUE when it fails with "attempt to write a readonly database" (a hot journal:
#a pure read only needs to write to roll one back; 3.1), "locked" when busy, else FALSE.
.lcqc_db_probe_hot <- function(path, busy_ms) {
  tryCatch({
    .lcqc_db_with_con(path, rw = FALSE, busy_ms = busy_ms,
                      function(con) DBI::dbGetQuery(con, "SELECT count(*) AS n FROM sqlite_master"))
    FALSE
  }, error = function(e) {
    m <- conditionMessage(e)
    if (grepl("readonly database", m)) TRUE else if (grepl("locked|busy", m)) "locked" else FALSE
  })
}

#user_version, journal_mode and meta of a database file.
.lcqc_db_read_info <- function(path, rw, busy_ms) {
  .lcqc_db_with_con(path, rw = rw, busy_ms = busy_ms, function(con) {
    info <- DBI::dbGetQuery(con, "SELECT (SELECT user_version FROM pragma_user_version) AS uv,
                                         (SELECT journal_mode FROM pragma_journal_mode) AS jm")
    meta <- DBI::dbGetQuery(con, "SELECT key, value FROM meta")
    list(schema = as.integer(info$uv), journal_mode = tolower(as.character(info$jm)),
         meta = stats::setNames(as.list(meta$value), meta$key))
  })
}

#' @title State of an LCQC database file
#'
#' @description Checks a database path and reports the state of the database: whether it exists, can be reached,
#' is an LCQC database, needs an upgrade, was made by a newer LCQC, was moved, is read-only, damaged, and so on. It
#' never creates or changes the database, with one exception: an interrupted write (a hot journal) is rolled back
#' when this computer has write access (see \strong{Details}).
#'
#' @param path The path of the database file (e.g. \code{".../LCQC Database/lcqc.sqlite"}), or \code{NULL} / \code{NA}
#' / \code{""} when no database is configured.
#' @param timeout The longest time, in seconds, to wait for a lock held by another computer before reporting the state
#' \code{"locked"}.
#'
#' @return A \code{list} with \code{state} (see \strong{Details}), \code{path} (normalised, with \code{/}), \code{dir},
#' \code{db_uid}, \code{db_name}, \code{schema} (schema version of the file), \code{app_schema} (schema version of this
#' LCQC), \code{min_reader} (oldest schema version that can read the file), \code{readonly_reason}, \code{cloud}
#' (\code{TRUE} in a cloud-sync folder), \code{moved_to}, \code{restored_from_uid}, \code{change_seq},
#' \code{path_warning} (\code{"path_too_long"} when the folder path has more than 150 characters), \code{detail} (an
#' English explanation), and also \code{genesis_uid}, \code{writable}, \code{journal_mode}, \code{recovered} (a hot
#' journal was rolled back) and \code{meta} (all key/value pairs of the \code{meta} table).
#'
#' @details States: \code{"none"} (no path), \code{"no_driver"} (DBI, RSQLite or jsonlite missing),
#' \code{"unreachable"} (the folder does not exist or cannot be reached), \code{"missing"} (the folder is there, the
#' file is not; a database is never created silently), \code{"not_lcqc"} (not an LCQC database), \code{"moved"}
#' (\code{MOVED.txt} in the folder names the file, or \code{meta.moved_to} is set), \code{"hot_journal"} (a write was
#' interrupted and this computer cannot write to roll it back), \code{"locked"} (busy beyond \code{timeout}),
#' \code{"corrupt"} (damaged or truncated), \code{"too_new"} (needs a newer LCQC even to read), \code{"newer"} (made by
#' a newer LCQC: read-only), \code{"upgrade"} (older schema: read-only until upgraded), \code{"readonly"} (no write
#' access to the file or its folder), \code{"cloud"} (in a cloud-sync folder; usable with a warning) and \code{"ok"}.
#'
#' A hot journal is detected from a read on a read-only connection failing with "attempt to write a readonly
#' database", never from the presence of a \code{-journal} file, which also exists while another computer writes.
#' With write access, one read-write connection rolls the journal back, the event \code{database}/\code{recovered} is
#' logged and the file is checked again.
#'
#' The states \code{"different"} (another database at a remembered path) and \code{"went_back"} (fewer changes than
#' this computer has seen) need what the computer remembers and are reported by \code{\link{lcqc_db_open}} (argument
#' \code{seen}). The app runs this function in its background process with a time limit, which gives the state
#' \code{"unreachable"} when a network folder does not answer.
#'
#' @seealso \code{\link{lcqc_db_open}}, \code{\link{lcqc_db_create}}
#' @export
lcqc_db_status <- function(path, timeout = 3) {
  st <- .lcqc_db_status_template()
  if (missing(path) || is.null(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) return(st)
  set_state <- function(st, state, detail = NA_character_) {
    st$state <- state
    st$detail <- detail
    st
  }
  path <- .lcqc_db_norm_path(path)
  st$path <- path
  st$dir <- dir <- dirname(path)
  if (nchar(dir) > 150L) st$path_warning <- "path_too_long"
  if (!.lcqc_db_pkgs_ok()) return(set_state(st, "no_driver", "The R packages DBI, RSQLite and jsonlite are needed."))
  st$cloud <- .lcqc_db_is_cloud(path)
  if (!dir.exists(dir)) return(set_state(st, "unreachable", paste0("The folder ", dir, " cannot be reached.")))
  st$moved_to <- .lcqc_db_moved_marker(path)
  moved <- !is.na(st$moved_to)
  if (!file.exists(path)) {
    return(set_state(st, if (moved) "moved" else "missing",
                     if (moved) paste0("The database was moved to ", st$moved_to, ".")
                     else paste0("There is no database at ", path, ".")))
  }
  hdr <- .lcqc_db_header(path)
  if (!isTRUE(hdr$sqlite) || !isTRUE(hdr$app_id == .lcqc_db_application_id)) {
    return(set_state(st, if (moved) "moved" else "not_lcqc",
                     if (moved) paste0("The database was moved to ", st$moved_to, ".")
                     else paste0(path, " is not an LCQC database.")))
  }
  st$writable <- .lcqc_db_can_write(path)
  busy_ms <- max(0L, as.integer(round(timeout * 1000)))
  journal <- paste0(path, "-journal")
  if (file.exists(journal)) {
    hot <- .lcqc_db_probe_hot(path, busy_ms)
    if (identical(hot, "locked")) return(set_state(st, "locked", "The database is busy."))
    if (isTRUE(hot)) {
      if (!isTRUE(st$writable)) {
        return(set_state(st, if (moved) "moved" else "hot_journal",
                         "A write was interrupted; a computer with write access must open the database once."))
      }
      rec <- tryCatch({
        .lcqc_db_with_con(path, rw = TRUE, busy_ms = busy_ms, function(con) DBI::dbGetQuery(con, "SELECT 1 AS one"))
        TRUE
      }, error = function(e) .lcqc_db_map_error(e, write = TRUE))
      if (!isTRUE(rec)) return(set_state(st, .lcqc_db_state_of(rec), conditionMessage(rec)))
      st$recovered <- TRUE
    }
  }
  info <- tryCatch(.lcqc_db_read_info(path, rw = isTRUE(st$writable), busy_ms = busy_ms),
                   error = function(e) .lcqc_db_map_error(e, write = FALSE))
  if (inherits(info, "condition")) {
    return(set_state(st, if (moved) "moved" else .lcqc_db_state_of(info), conditionMessage(info)))
  }
  meta <- info$meta
  st$meta <- meta
  st$schema <- info$schema
  st$journal_mode <- info$journal_mode
  st$db_uid <- meta$db_uid %||% NA_character_
  st$genesis_uid <- meta$genesis_uid %||% NA_character_
  st$db_name <- meta$db_name %||% NA_character_
  st$min_reader <- suppressWarnings(as.integer(meta$min_reader_schema %||% NA))
  st$restored_from_uid <- meta$restored_from_uid %||% NA_character_
  st$change_seq <- suppressWarnings(as.numeric(meta$change_seq %||% NA))
  if (!is.null(meta$moved_to) && !is.na(meta$moved_to) && nzchar(meta$moved_to) && !moved) {
    st$moved_to <- meta$moved_to
    moved <- TRUE
  }
  truncated <- !file.exists(journal) && .lcqc_db_truncated(.lcqc_db_header(path))
  if (moved) {
    st <- set_state(st, "moved", paste0("The database was moved to ", st$moved_to, "."))
  } else if (truncated || is.na(st$db_uid) || is.na(st$genesis_uid)) {
    st <- set_state(st, "corrupt", if (truncated) "The database file is shorter than its header says (truncated)."
                    else "The meta table of the database is incomplete.")
  } else if (!is.na(st$min_reader) && st$min_reader > LCQC_DB_SCHEMA) {
    st <- set_state(st, "too_new", paste0("This database needs a newer LCQC (schema ", st$min_reader, ")."))
  } else if (st$schema > LCQC_DB_SCHEMA) {
    st <- set_state(st, "newer", "The database was made by a newer LCQC; update LCQC to edit it.")
  } else if (st$schema < LCQC_DB_SCHEMA) {
    st <- set_state(st, "upgrade", "The database must be upgraded before it can be edited.")
  } else if (!isTRUE(st$writable)) {
    st <- set_state(st, "readonly", "This computer cannot write to the database file or its folder.")
    st$readonly_reason <- "readonly"
  } else {
    st <- set_state(st, if (isTRUE(st$cloud)) "cloud" else "ok",
                    if (isTRUE(st$cloud)) "The database is in a cloud-sync folder; this can damage it." else NA)
  }
  if (st$recovered && st$state %in% c("ok", "cloud")) {
    db <- .lcqc_db_object(st, lcqc_db_actor(), readonly = FALSE, readonly_reason = NA_character_, state = st$state)
    try(lcqc_db_write(db, function(con, ctx) {
      .lcqc_db_log(con, ctx, "database", NULL, "recovered",
                   detail = list(detail = "an interrupted write (hot journal) was rolled back"))
    }), silent = TRUE)
    st$change_seq <- tryCatch(lcqc_db_change_seq(db), error = function(e) st$change_seq)
  }
  st
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Create and open
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Build the lcqc_db object from a status list.
.lcqc_db_object <- function(st, actor, readonly, readonly_reason, state) {
  meta <- st$meta
  folder <- function(x, default) {
    x <- if (is.null(x) || is.na(x) || !nzchar(x)) default else x
    if (.lcqc_is_abs(x)) gsub("\\\\", "/", x) else file.path(st$dir, x)
  }
  rw <- isTRUE(st$writable) && !(state %in% c("readonly", "newer", "corrupt", "single_pc", "moved")) &&
    !(readonly_reason %in% c("requested", "single_pc"))
  structure(list(path = st$path, dir = st$dir, archive = folder(meta$archive_dir, "lcqc-archive"),
                 backups = folder(meta$backup_dir, "lcqc-backups"), uid = st$db_uid, genesis_uid = st$genesis_uid,
                 name = st$db_name, schema = st$schema, min_reader = st$min_reader, readonly = isTRUE(readonly),
                 readonly_reason = if (isTRUE(readonly)) readonly_reason else NA_character_, actor = actor,
                 state = state, rw = rw, cloud = isTRUE(st$cloud), path_warning = st$path_warning,
                 moved_to = st$moved_to, restored_from_uid = st$restored_from_uid, change_seq = st$change_seq,
                 restored = FALSE, opened_at = lcqc_now_utc()),
            class = "lcqc_db")
}

#' @title Create a new LCQC database
#'
#' @description Creates a new, empty LCQC database file (schema version 1) with its archive and backup folders.
#'
#' @param path The path of the new database file, e.g. \code{"D:/QC/LCQC/lcqc.sqlite"}. When \code{path} is an existing
#' folder, the file \code{lcqc.sqlite} is created in it. Missing folders are created.
#' @param db_name A name for the database shown in LCQC (default: the name of its folder).
#' @param actor Who creates it (\code{\link{lcqc_db_actor}}).
#'
#' @return The open database (an \code{lcqc_db} object, as from \code{\link{lcqc_db_open}}).
#'
#' @details The file is built under a temporary name in the same folder, in one transaction, and renamed when complete,
#' so an interrupted creation never leaves a half-made database. It gets a random identity (\code{db_uid}, also its
#' \code{genesis_uid}, the start of the hash-chained history), the rollback journal (\code{journal_mode = DELETE}, never
#' WAL, which network folders cannot support), the LCQC \code{application_id}, and a first event
#' (\code{database}/\code{create}). Next to it, the folders \code{lcqc-archive} (with \code{analyses}, \code{traces},
#' \code{documents}, \code{imports}, \code{tmp}) and \code{lcqc-backups} are created.
#'
#' Refused, with a classed condition: an existing file (\code{lcqc_db_exists}), a path that \code{MOVED.txt} marks as
#' moved (\code{lcqc_db_moved}), a folder in a cloud-sync folder such as OneDrive, Dropbox or Google Drive
#' (\code{lcqc_db_cloud_path}: sync clients break the file locking the database relies on), a folder path longer than
#' 150 characters (\code{lcqc_db_path_too_long}: archive paths would exceed the Windows path limit), and a folder that
#' cannot be created or written (\code{lcqc_db_readonly}).
#'
#' @seealso \code{\link{lcqc_db_open}}, \code{\link{lcqc_db_status}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_create(file.path(tempdir(), "LCQC Database", "lcqc.sqlite"))
#' }
lcqc_db_create <- function(path, db_name = NULL, actor = lcqc_db_actor()) {
  .lcqc_need_db()
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("'path' must be the path of the new database file.", call. = FALSE)
  }
  if (dir.exists(path)) path <- file.path(path, "lcqc.sqlite")
  path <- .lcqc_db_norm_path(path)
  dir <- dirname(path)
  if (nchar(dir) > 150L) {
    .lcqc_abort("lcqc_db_path_too_long", paste0("The folder path has ", nchar(dir), " characters (at most 150). ",
                                                "Choose a shorter folder or map a drive letter to it."), path = path)
  }
  if (.lcqc_db_is_cloud(path)) {
    .lcqc_abort("lcqc_db_cloud_path", paste0(dir, " is in a cloud-sync folder (OneDrive, Dropbox, Google Drive, ",
                                             "iCloud or Box), which breaks database locking. Choose another folder."),
                path = path)
  }
  if (file.exists(path)) .lcqc_abort("lcqc_db_exists", paste0("A file already exists at ", path, "."), path = path)
  mv <- .lcqc_db_moved_marker(path)
  if (!is.na(mv)) {
    .lcqc_abort("lcqc_db_moved", paste0("MOVED.txt says the database ", basename(path), " in this folder was moved to ",
                                        mv, ". Choose another file name."), path = path, moved_to = mv)
  }
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dir) || !.lcqc_db_dir_writable(dir)) {
    .lcqc_abort("lcqc_db_readonly", paste0("The folder ", dir, " cannot be created or written."), path = path)
  }
  tmp <- file.path(dir, sprintf(".lcqc-creating-%s-%d.sqlite", gsub("[^A-Za-z0-9_-]", "_", .lcqc_computer()),
                                Sys.getpid()))
  unlink(c(tmp, paste0(tmp, "-journal")))
  con <- .lcqc_db_connect_path(tmp, rw = TRUE, create = TRUE)
  done <- FALSE
  open <- TRUE
  on.exit({
    if (open) try(DBI::dbDisconnect(con), silent = TRUE)
    if (!done) unlink(c(tmp, paste0(tmp, "-journal")))
  }, add = TRUE)
  res <- tryCatch({
    DBI::dbGetQuery(con, "PRAGMA journal_mode = DELETE")
    DBI::dbExecute(con, sprintf("PRAGMA application_id = %d", .lcqc_db_application_id))
    DBI::dbExecute(con, "BEGIN EXCLUSIVE")
    .lcqc_db_migrate(con, actor = actor)
    uid <- .lcqc_uid(con)
    now <- lcqc_now_utc()
    name <- .lcqc_clean_text(db_name %||% basename(dir))
    if (is.na(name)) name <- "LCQC"
    meta <- c(db_uid = uid, genesis_uid = uid, db_name = name, created_at = now, created_by = .lcqc_chr(actor$login),
              created_lcqc = .lcqc_chr(actor$lcqc_version %||% .lcqc_version()), archive_dir = "lcqc-archive",
              backup_dir = "lcqc-backups", change_seq = "1", it_backup = "0")
    for (k in names(meta)) {
      DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES (?, ?)", params = list(k, unname(meta[[k]])))
    }
    ctx <- .lcqc_db_ctx(con, list(uid = uid, actor = actor), reason = NULL)
    ctx$at <- now
    .lcqc_db_log(con, ctx, "database", NULL, "create",
                 detail = list(db_name = name, schema = LCQC_DB_SCHEMA, path = path))
    DBI::dbExecute(con, "COMMIT")
    TRUE
  }, error = function(e) {
    try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
    .lcqc_db_map_error(e, write = TRUE)
  })
  DBI::dbDisconnect(con)
  open <- FALSE
  if (!isTRUE(res)) stop(res)
  if (file.exists(path)) .lcqc_abort("lcqc_db_exists", paste0("A file already exists at ", path, "."), path = path)
  if (!file.rename(tmp, path)) {
    .lcqc_abort("lcqc_db_readonly", paste0("The new database could not be renamed to ", path, "."), path = path)
  }
  done <- TRUE
  for (d in c(file.path(dir, "lcqc-archive", c("analyses", "traces", "documents", "imports", "tmp")),
              file.path(dir, "lcqc-backups"))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  lcqc_db_open(path, actor = actor)
}

#' @title Open an LCQC database
#'
#' @description Opens an existing LCQC database for reading and writing, or read-only when it cannot or must not be
#' changed from this computer. A missing file is never created.
#'
#' @param path The path of the database file.
#' @param readonly \code{TRUE} to open it read-only in any case (reason \code{"requested"}), or the reason as a
#' \code{character} string, e.g. \code{"single_pc"} when the lock check (\code{\link{lcqc_db_lock_probe}}) failed and
#' the database is not marked as used from this computer only. Both use read-only connections.
#' @param actor Who will make changes (\code{\link{lcqc_db_actor}}).
#' @param seen What this computer remembers about the database at \code{path}: \code{NULL}, or
#' \code{list(db_uid, change_seq)} from its preferences, optionally with \code{continue = TRUE} (see \strong{Details}).
#'
#' @return An object of class \code{lcqc_db}: a \code{list} with \code{path}, \code{dir}, \code{archive} and
#' \code{backups} (absolute folders), \code{uid} (\code{db_uid}), \code{genesis_uid}, \code{name}, \code{schema},
#' \code{min_reader}, \code{readonly}, \code{readonly_reason}, \code{actor}, and also \code{state} (as in
#' \code{\link{lcqc_db_status}}, or \code{"different"} / \code{"went_back"}), \code{rw} (connections use read-write
#' flags), \code{cloud}, \code{path_warning}, \code{moved_to}, \code{restored_from_uid}, \code{restored},
#' \code{change_seq} and \code{opened_at}. It holds no connection: every operation opens and closes its own.
#'
#' @details \code{lcqc_db_open()} calls \code{\link{lcqc_db_status}} first. States that cannot be opened raise a
#' condition of class \code{lcqc_db_no_driver}, \code{lcqc_db_unreachable}, \code{lcqc_db_missing},
#' \code{lcqc_db_not_lcqc}, \code{lcqc_db_too_new}, \code{lcqc_db_hot_journal}, \code{lcqc_db_busy},
#' \code{lcqc_db_corrupt} (when not even readable) or \code{lcqc_db_moved} (when the old file is not readable); each
#' carries \code{$path} and \code{$status}. Read-only (with \code{readonly_reason}): \code{"upgrade"} (older schema,
#' until upgraded), \code{"newer"}, \code{"readonly"} (no write access), \code{"corrupt"}, \code{"moved"},
#' \code{"wal"} (switched to WAL by another tool and not switchable back now), \code{"different"},
#' \code{"went_back"}, \code{"requested"} and \code{"single_pc"} (or another reason given as \code{readonly}). A
#' database never migrates when opened: see \code{\link{lcqc_db_upgrade}}.
#'
#' With \code{seen}: a different \code{db_uid} at the same path gives the state \code{"different"} (read-only;
#' \code{restored = TRUE} when the file is a restored copy of the remembered database); reopen with
#' \code{seen = NULL} to use it. A \code{change_seq} lower than remembered gives \code{"went_back"} (read-only: the
#' database is older than what this computer saw, so changes may have been lost); reopen with
#' \code{seen$continue = TRUE} to write anyway, which logs the event \code{database}/\code{went_back}.
#'
#' @seealso \code{\link{lcqc_db_create}}, \code{\link{lcqc_db_status}}
#' @export
lcqc_db_open <- function(path, readonly = FALSE, actor = lcqc_db_actor(), seen = NULL) {
  .lcqc_need_db()
  st <- lcqc_db_status(path)
  fail <- function(class, msg) .lcqc_abort(class, msg, path = st$path, status = st, moved_to = st$moved_to)
  readable <- !is.na(st$db_uid)
  switch(st$state,
         none = fail("lcqc_db_missing", "No database path is given."),
         no_driver = .lcqc_need_db(),
         unreachable = fail("lcqc_db_unreachable", st$detail),
         missing = fail("lcqc_db_missing", st$detail),
         not_lcqc = fail("lcqc_db_not_lcqc", st$detail),
         too_new = fail("lcqc_db_too_new", st$detail),
         hot_journal = fail("lcqc_db_hot_journal", st$detail),
         locked = fail("lcqc_db_busy", "The database is busy (another computer is saving). Try again."),
         corrupt = if (!readable) fail("lcqc_db_corrupt", st$detail),
         moved = if (!readable) fail("lcqc_db_moved", st$detail),
         NULL)
  state <- st$state
  reason <- switch(state, upgrade = "upgrade", newer = "newer", readonly = "readonly", corrupt = "corrupt",
                   moved = "moved", NA_character_)
  if (is.na(reason) && is.character(readonly) && length(readonly) == 1L && !is.na(readonly) && nzchar(readonly)) {
    reason <- readonly
  } else if (is.na(reason) && isTRUE(readonly)) {
    reason <- "requested"
  }
  if (is.na(reason) && identical(st$journal_mode, "wal")) {
    ok <- tryCatch(.lcqc_db_with_con(st$path, rw = TRUE, busy_ms = 0L, function(con) {
      identical(tolower(DBI::dbGetQuery(con, "PRAGMA journal_mode = DELETE")[[1]]), "delete")
    }), error = function(e) FALSE)
    if (ok) st$journal_mode <- "delete" else reason <- "wal"
  }
  if (!is.null(seen) && !is.null(seen$db_uid) && !is.na(seen$db_uid) && nzchar(seen$db_uid) && readable &&
      !identical(seen$db_uid, st$db_uid) && !(state %in% c("moved", "corrupt"))) {
    db <- .lcqc_db_object(st, actor, readonly = TRUE, readonly_reason = "different", state = "different")
    db$restored <- identical(st$restored_from_uid, seen$db_uid)
    return(db)
  }
  went_back <- !is.null(seen) && !is.null(seen$change_seq) && !is.na(seen$change_seq) && readable &&
    !is.na(st$change_seq) && st$change_seq < as.numeric(seen$change_seq)
  if (went_back && !isTRUE(seen$continue)) {
    return(.lcqc_db_object(st, actor, readonly = TRUE, readonly_reason = "went_back", state = "went_back"))
  }
  db <- .lcqc_db_object(st, actor, readonly = !is.na(reason), readonly_reason = reason, state = state)
  if (went_back && !db$readonly) {
    lcqc_db_write(db, function(con, ctx) {
      .lcqc_db_log(con, ctx, "database", NULL, "went_back", reason = "continue anyway",
                   detail = list(seen_change_seq = as.numeric(seen$change_seq), change_seq = st$change_seq))
    })
  }
  .lcqc_db_seen_set(db$uid, st$change_seq)
  db
}

#' @export
#' @noRd
print.lcqc_db <- function(x, ...) {
  cat("<lcqc_db> ", x$name, "\n  ", x$path, "\n  schema ", x$schema, ", state ", x$state,
      if (isTRUE(x$readonly)) paste0(", read-only (", x$readonly_reason, ")") else ", writable", "\n", sep = "")
  invisible(x)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Reads and writes (3.1)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Read from or write to an LCQC database
#'
#' @description Low-level access used by the other database functions: run a function on a fresh connection, and for
#' writes inside one checked transaction. Scripts normally use the higher-level functions instead.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param fun For \code{lcqc_db_read}: \code{function(con)}; for \code{lcqc_db_write}: \code{function(con, ctx)}.
#' \code{con} is a DBI connection; \code{ctx} is a \code{list} with \code{tx_id} (random id of the transaction),
#' \code{at} (its UTC time, \code{YYYY-MM-DDTHH:MM:SS.sssZ}), \code{login}, \code{name}, \code{computer},
#' \code{tz_offset}, \code{lcqc_version}, \code{reason}, \code{actor} and \code{db}.
#' @param reason A reason given by the user for the change, passed on as \code{ctx$reason}.
#' @param retries How often a write is tried again when the database stays busy.
#'
#' @return The value of \code{fun}.
#'
#' @details Each call opens one connection and closes it (no connection or lock is held while a user looks at a dialog;
#' each operation sees the other computers' changes). Connections of a writable database use read-write flags, also
#' for reads, so that the first read rolls back an interrupted write. A read that finds the database busy is tried
#' twice more after 200 ms. Several queries that must see one consistent state go into one \code{fun} with
#' \code{BEGIN} ... \code{COMMIT}.
#'
#' \code{lcqc_db_write()}: checks \code{MOVED.txt}; \code{BEGIN IMMEDIATE} (the write lock up front); checks inside the
#' transaction that the file is still the database that was opened (schema version, \code{moved_to}, \code{db_uid}),
#' raising \code{lcqc_db_newer}, \code{lcqc_db_moved} or \code{lcqc_db_different} after rolling back; runs
#' \code{fun(con, ctx)}; adds 1 to \code{meta.change_seq}; commits. Any error rolls everything back. When the database
#' stays busy beyond its busy timeout (option \code{lcqc.db_busy_ms}, 10 s), the whole transaction is tried again after
#' 0.5-2 s, \code{retries} times, then \code{lcqc_db_busy} is raised: \code{fun} must therefore have no effects outside
#' the database. Errors raised by the database's rules are mapped to classed conditions (\code{lcqc_db_transition},
#' \code{lcqc_db_rule}, \code{lcqc_db_duplicate}, ...). Every change made in \code{fun} must be logged with an event
#' in the same transaction. A read-only database raises \code{lcqc_db_readonly}.
#'
#' @keywords internal
#' @export
lcqc_db_read <- function(db, fun) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  attempt <- 0L
  repeat {
    res <- tryCatch(list(ok = TRUE, value = .lcqc_db_with_con(db$path, rw = isTRUE(db$rw), fun)), error = function(e) list(ok = FALSE, error = e))
    if (res$ok) return(res$value)
    #on a read-only connection, "attempt to write a readonly database" means a hot journal (3.1)
    cnd <- .lcqc_db_map_error(res$error, write = isTRUE(db$rw))
    again <- inherits(cnd, "lcqc_db_busy") || grepl("no such table", conditionMessage(res$error))
    if (again && attempt < 2L) {
      attempt <- attempt + 1L
      Sys.sleep(0.2)
      next
    }
    stop(cnd)
  }
}

#The transaction context given to fun(con, ctx).
.lcqc_db_ctx <- function(con, db, reason = NULL) {
  a <- db$actor %||% lcqc_db_actor()
  list(tx_id = .lcqc_uid(con), at = lcqc_now_utc(), login = .lcqc_chr(a$login), name = .lcqc_chr(a$name),
       computer = .lcqc_chr(a$computer %||% .lcqc_computer()), tz_offset = .lcqc_tz_offset(),
       lcqc_version = .lcqc_chr(a$lcqc_version %||% .lcqc_version()), reason = reason, actor = a, db = db)
}

#The identity check inside a write transaction (3.1, critique 2).
.lcqc_db_identity_check <- function(con, db) {
  id <- DBI::dbGetQuery(con, "SELECT (SELECT user_version FROM pragma_user_version) AS uv,
                                     (SELECT value FROM meta WHERE key = 'min_reader_schema') AS mr,
                                     (SELECT value FROM meta WHERE key = 'moved_to') AS mv,
                                     (SELECT value FROM meta WHERE key = 'db_uid') AS uid")
  uv <- as.integer(id$uv)
  if (!is.na(id$mv) && nzchar(id$mv)) {
    .lcqc_abort("lcqc_db_moved", paste0("The database was moved to ", id$mv, "; nothing was saved here."),
                path = db$path, moved_to = id$mv)
  }
  if (is.na(id$uid) || !identical(id$uid, db$uid)) {
    .lcqc_abort("lcqc_db_different", "The file is no longer the database that was opened; nothing was saved.",
                path = db$path, db_uid = id$uid, expected_uid = db$uid)
  }
  if (uv > db$schema || isTRUE(suppressWarnings(as.integer(id$mr)) > LCQC_DB_SCHEMA)) {
    .lcqc_abort("lcqc_db_newer", "The database was upgraded by a newer LCQC; nothing was saved. Update LCQC to edit it.",
                path = db$path, schema = uv)
  }
  if (uv != db$schema) {
    .lcqc_abort("lcqc_db_different", "The file is no longer the database that was opened; nothing was saved.",
                path = db$path, schema = uv)
  }
  invisible(TRUE)
}

.lcqc_db_write_once <- function(db, fun, reason) {
  con <- NULL
  in_tx <- FALSE
  tryCatch({
    con <- .lcqc_db_connect(db, write = TRUE)
    DBI::dbExecute(con, "BEGIN IMMEDIATE")
    in_tx <- TRUE
    .lcqc_db_identity_check(con, db)
    ctx <- .lcqc_db_ctx(con, db, reason)
    value <- fun(con, ctx)
    DBI::dbExecute(con, "UPDATE meta SET value = CAST(value AS INTEGER) + 1 WHERE key = 'change_seq'")
    seq <- DBI::dbGetQuery(con, "SELECT CAST(value AS INTEGER) AS s FROM meta WHERE key = 'change_seq'")$s
    DBI::dbExecute(con, "COMMIT")
    in_tx <- FALSE
    list(ok = TRUE, value = value, change_seq = seq)
  }, error = function(e) {
    if (in_tx) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
    list(ok = FALSE, error = .lcqc_db_map_error(e, write = TRUE))
  }, finally = {
    if (!is.null(con)) try(DBI::dbDisconnect(con), silent = TRUE)
  })
}

#' @rdname lcqc_db_read
#' @export
lcqc_db_write <- function(db, fun, reason = NULL, retries = 2L) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (isTRUE(db$readonly)) .lcqc_db_abort_readonly(db)
  attempt <- 0L
  repeat {
    mv <- .lcqc_db_moved_marker(db$path)
    if (!is.na(mv)) {
      .lcqc_abort("lcqc_db_moved", paste0("The database was moved to ", mv, "; nothing was saved here."),
                  path = db$path, moved_to = mv)
    }
    out <- .lcqc_db_write_once(db, fun, reason)
    if (out$ok) {
      .lcqc_db_seen_set(db$uid, out$change_seq)
      .lcqc_db_clock_check(db)
      return(out$value)
    }
    if (inherits(out$error, "lcqc_db_busy") && attempt < retries) {
      attempt <- attempt + 1L
      Sys.sleep(stats::runif(1, 0.5, 2))
      next
    }
    stop(out$error)
  }
}

#' @title Change counter of an LCQC database
#'
#' @description Reads the database's change counter, which every write transaction increases by one.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#'
#' @return The counter (a whole number, as \code{numeric}).
#'
#' @details The app polls the counter to refresh its lists when another computer has saved something, and remembers
#' the highest value it has seen per database: a lower value later means the database went back in time (a copy put
#' over the live file, a restored server snapshot or a lost write; see \code{seen} in \code{\link{lcqc_db_open}}).
#'
#' @export
lcqc_db_change_seq <- function(db) {
  seq <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT CAST(value AS INTEGER) AS s FROM meta WHERE key = 'change_seq'")$s
  })
  seq <- as.numeric(seq)
  .lcqc_db_seen_set(db$uid, seq)
  seq
}

#' @title New random identifier
#'
#' @description Returns a new random identifier (32 hexadecimal characters, 128 bits from SQLite's
#' \code{randomblob()}), as used for the \code{uid} of every record.
#'
#' @param db An open database, or \code{NULL} (the default) to use an in-memory SQLite connection.
#'
#' @return A \code{character} string of 32 lower-case hexadecimal characters.
#'
#' @details The identifier of an analysis is made before its file is written, because the file carries it in its
#' header. R's random number generator is not used, so \code{set.seed()} cannot make identifiers repeat.
#'
#' @export
lcqc_db_new_uid <- function(db = NULL) {
  .lcqc_need_db()
  if (is.null(db)) return(.lcqc_uid(NULL))
  lcqc_db_read(db, .lcqc_uid)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The event hash chain (1.7)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#One field of the canonical serialiser: NULL/NA -> 'N'; whole numbers (integer or double) -> 'I<len>:<digits>'
#(never '1e+05'); other numbers -> 'R<len>:<%.17g>'; text -> 'T<bytes>:<UTF-8>'. Logical -> 0/1.
.lcqc_hash_field <- function(x) {
  if (is.null(x) || !length(x)) return("N")
  if (length(x) != 1L) stop("Each hashed field must be a single value.", call. = FALSE)
  if (is.factor(x)) x <- as.character(x)
  if (is.list(x)) stop("A hashed field cannot be a list.", call. = FALSE)
  if (is.na(x)) return("N")
  if (is.logical(x)) x <- as.integer(x)
  if (is.numeric(x)) {
    if (!is.finite(x)) stop("A hashed number must be finite.", call. = FALSE)
    if (x == round(x)) {
      s <- if (abs(x) < 2^31) formatC(x, format = "d", big.mark = "") else sprintf("%.0f", x)
      return(paste0("I", nchar(s, "bytes"), ":", s))
    }
    s <- sprintf("%.17g", x)
    return(paste0("R", nchar(s, "bytes"), ":", s))
  }
  if (is.character(x)) {
    s <- enc2utf8(x)
    return(paste0("T", nchar(s, "bytes"), ":", s))
  }
  stop("Unsupported type of a hashed field: ", class(x)[1], call. = FALSE)
}

#The one canonical serialiser (1.7, critique 14), used by the event chain and lcqc_record_manifest(): each field as
#<tag><byte length>:<bytes>, concatenated in the order given, no separator. Returns one UTF-8 string.
.lcqc_hash_fields <- function(...) {
  fields <- list(...)
  enc2utf8(paste(vapply(fields, .lcqc_hash_field, character(1)), collapse = ""))
}

#prev_hash of the first event: sha256('lcqc-genesis' + 0x1f + genesis_uid).
.lcqc_genesis_hash <- function(genesis_uid) lcqc_sha256(text = paste0("lcqc-genesis\x1f", genesis_uid))

#The hash of an event from its fields (a one-row data.frame or a list with the event columns).
.lcqc_event_hash <- function(prev_hash, e) {
  txt <- list(prev_hash, e$at, e$tz_offset, e$by_login, e$by_name, e$computer, e$lcqc_version, e$tx_id, e$entity,
              e$action, e$from_status, e$to_status, e$detail, e$reason)
  ids <- list(e$event_id, e$entity_id, e$analysis_id)
  #fast path (the usual case: single texts and whole-number ids), the same bytes as .lcqc_hash_fields()
  if (all(lengths(txt) == 1L) && all(lengths(ids) == 1L) &&
      all(vapply(txt, function(v) is.character(v) || (is.logical(v) && is.na(v)), logical(1))) &&
      all(vapply(ids, function(v) (is.numeric(v) && (is.na(v) || (v == round(v) && abs(v) < 2^31))) ||
                   (is.logical(v) && is.na(v)), logical(1)))) {
    t <- enc2utf8(as.character(unlist(txt, use.names = FALSE)))
    tf <- ifelse(is.na(t), "N", paste0("T", nchar(t, "bytes"), ":", t))
    n <- as.numeric(unlist(ids, use.names = FALSE))
    ns <- formatC(n, format = "d", big.mark = "")
    nf <- ifelse(is.na(n), "N", paste0("I", nchar(ns, "bytes"), ":", ns))
    s <- paste0(tf[1], nf[1], paste(tf[2:9], collapse = ""), nf[2], paste(tf[10:12], collapse = ""), nf[3],
                tf[13], tf[14])
    return(lcqc_sha256(text = enc2utf8(s)))
  }
  lcqc_sha256(text = .lcqc_hash_fields(prev_hash, e$event_id, e$at, e$tz_offset, e$by_login, e$by_name, e$computer,
                                       e$lcqc_version, e$tx_id, e$entity, e$entity_id, e$action, e$from_status,
                                       e$to_status, e$analysis_id, e$detail, e$reason))
}

#Log one event inside the caller's write transaction (1.7). Writers are serialised by BEGIN IMMEDIATE, so the
#previous event read here is the last one. detail: a list (stored as JSON: create = the new row; update =
#list(field = list(old, new)); others free), a JSON string, or NULL. entity_id / analysis_id: whole numbers or NULL.
#Returns the event_id invisibly.
.lcqc_db_log <- function(con, ctx, entity, entity_id, action, detail = NULL, reason = NULL, from_status = NULL,
                         to_status = NULL, analysis_id = NULL) {
  codes <- lcqc_db_codes()
  if (!(entity %in% codes$event_entity)) stop("Unknown event entity: ", entity, call. = FALSE)
  if (!(action %in% codes$event_action)) stop("Unknown event action: ", action, call. = FALSE)
  #ctx$chain (optional, an environment): the tip of the chain within this transaction, so that bulk writes (imports)
  #need not read it back for every event. Whoever sets it must reset it after a ROLLBACK TO a savepoint.
  tip <- if (is.environment(ctx$chain)) ctx$chain$tip else NULL
  #(a plain list for the cached tip: building a data.frame per event is slow in bulk writes)
  prev <- if (!is.null(tip)) list(event_id = tip$id, hash = tip$hash)
          else DBI::dbGetQuery(con, "SELECT event_id, hash FROM event ORDER BY event_id DESC LIMIT 1")
  if (length(prev$event_id)) {
    prev_hash <- prev$hash
    id <- .lcqc_id(prev$event_id + 1)
  } else {
    genesis <- DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = 'genesis_uid'")$value
    if (!length(genesis) || is.na(genesis)) stop("meta.genesis_uid is missing.", call. = FALSE)
    prev_hash <- .lcqc_genesis_hash(genesis)
    id <- 1L
  }
  e <- list(event_id = id, at = .lcqc_chr(ctx$at), tz_offset = .lcqc_chr(ctx$tz_offset),
            by_login = .lcqc_chr(ctx$login), by_name = .lcqc_chr(ctx$name), computer = .lcqc_chr(ctx$computer),
            lcqc_version = .lcqc_chr(ctx$lcqc_version), tx_id = .lcqc_chr(ctx$tx_id), entity = entity,
            entity_id = .lcqc_int(entity_id), action = action, from_status = .lcqc_chr(from_status),
            to_status = .lcqc_chr(to_status), analysis_id = .lcqc_int(analysis_id), detail = .lcqc_json(detail),
            reason = .lcqc_chr(reason))
  hash <- .lcqc_event_hash(prev_hash, e)
  row <- c(e, list(prev_hash = prev_hash, hash = hash))
  if (is.environment(ctx$chain) && isTRUE(ctx$chain$buffered)) {
    #bulk mode: kept until .lcqc_db_log_flush() writes all buffered events with one statement
    ctx$chain$events[[length(ctx$chain$events) + 1L]] <- row
  } else {
    DBI::dbExecute(con, .lcqc_event_insert_sql, params = unname(row))
  }
  if (is.environment(ctx$chain)) ctx$chain$tip <- list(id = id, hash = hash)
  invisible(id)
}

.lcqc_event_insert_sql <- "INSERT INTO event (event_id, at, tz_offset, by_login, by_name, computer, lcqc_version, tx_id,
  entity, entity_id, action, from_status, to_status, analysis_id, detail, reason, prev_hash, hash)
  VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"

#Bulk mode of .lcqc_db_log() for large writes inside one transaction (imports): events are hashed as usual but kept
#in ctx$chain and written by .lcqc_db_log_flush() with one statement. Nothing in the transaction may read the event
#table between the two (imports do not), and the flush must run before the transaction ends.
.lcqc_db_log_buffer <- function(ctx) {
  ch <- new.env(parent = emptyenv())
  ch$buffered <- TRUE
  ch$events <- list()
  ctx$chain <- ch
  ctx
}
.lcqc_db_log_flush <- function(con, ctx) {
  ev <- ctx$chain$events
  if (!length(ev)) return(invisible(0L))
  cols <- lapply(seq_along(ev[[1]]), function(k) {
    v <- lapply(ev, `[[`, k)
    if (k %in% c(1L, 10L, 14L)) as.numeric(unlist(v)) else as.character(unlist(v))
  })
  DBI::dbExecute(con, .lcqc_event_insert_sql, params = unname(cols))
  ctx$chain$events <- list()
  invisible(length(ev))
}

#Verify the event chain (used by lcqc_db_check(): 'full' = all events, 'quick' = last = 100).
#Returns data.frame(event_id, problem): ids not consecutive (a deleted event), prev_hash not the previous event's
#hash, or a hash that does not match the event's fields (a changed event). No rows: the chain verifies.
.lcqc_db_chain_verify <- function(con, last = NULL) {
  ev <- if (is.null(last)) {
    DBI::dbGetQuery(con, "SELECT * FROM event ORDER BY event_id")
  } else {
    DBI::dbGetQuery(con, "SELECT * FROM (SELECT * FROM event ORDER BY event_id DESC LIMIT ?) ORDER BY event_id",
                    params = list(as.integer(last)))
  }
  problems <- data.frame(event_id = numeric(), problem = character(), stringsAsFactors = FALSE)
  add <- function(id, p) problems[nrow(problems) + 1L, ] <<- list(as.numeric(id), p)
  if (!nrow(ev)) return(problems)
  first <- ev$event_id[1]
  prev_hash <- if (first == 1) {
    .lcqc_genesis_hash(DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = 'genesis_uid'")$value)
  } else if (is.null(last)) {
    add(first, "the history does not start with event 1 (events deleted)")
    ev$prev_hash[1]
  } else {
    ev$prev_hash[1]
  }
  prev_id <- first - 1
  for (i in seq_len(nrow(ev))) {
    e <- ev[i, , drop = FALSE]
    if (e$event_id != prev_id + 1) add(e$event_id, paste0("event ", prev_id + 1, " is missing (deleted)"))
    if (!identical(e$prev_hash, prev_hash)) add(e$event_id, "prev_hash does not match the previous event")
    h <- .lcqc_event_hash(e$prev_hash, e)
    if (!identical(h, e$hash)) add(e$event_id, "the event was changed (its hash does not match its fields)")
    prev_hash <- e$hash
    prev_id <- e$event_id
  }
  problems
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Lock probe (3.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#One lock probe on a scratch file: A takes BEGIN EXCLUSIVE and writes a row; B (no busy wait) must fail
#BEGIN IMMEDIATE; A commits; B must then read the row. Returns list(ok, detail).
.lcqc_db_lock_probe_once <- function(f) {
  unlink(c(f, paste0(f, "-journal")))
  a <- b <- NULL
  on.exit({
    for (cn in list(a, b)) if (!is.null(cn)) try(DBI::dbDisconnect(cn), silent = TRUE)
    unlink(c(f, paste0(f, "-journal")))
  }, add = TRUE)
  tryCatch({
    a <- DBI::dbConnect(RSQLite::SQLite(), enc2utf8(f), flags = RSQLite::SQLITE_RWC, synchronous = NULL)
    DBI::dbExecute(a, "PRAGMA synchronous = FULL")
    DBI::dbGetQuery(a, "PRAGMA journal_mode = DELETE")
    DBI::dbExecute(a, "CREATE TABLE probe (x TEXT)")
    token <- .lcqc_uid(a)
    DBI::dbExecute(a, "BEGIN EXCLUSIVE")
    DBI::dbExecute(a, "INSERT INTO probe (x) VALUES (?)", params = list(token))
    if (!file.exists(paste0(f, "-journal"))) {
      DBI::dbExecute(a, "ROLLBACK")
      return(list(ok = FALSE, detail = "no rollback journal could be created next to the scratch file"))
    }
    b <- DBI::dbConnect(RSQLite::SQLite(), enc2utf8(f), flags = RSQLite::SQLITE_RW, synchronous = NULL)
    RSQLite::sqliteSetBusyHandler(b, 0L)
    blocked <- tryCatch({
      DBI::dbExecute(b, "BEGIN IMMEDIATE")
      try(DBI::dbExecute(b, "ROLLBACK"), silent = TRUE)
      FALSE
    }, error = function(e) grepl("locked|busy", conditionMessage(e), ignore.case = TRUE))
    DBI::dbExecute(a, "COMMIT")
    seen <- tryCatch(DBI::dbGetQuery(b, "SELECT count(*) AS n FROM probe WHERE x = ?", params = list(token))$n == 1,
                     error = function(e) FALSE)
    if (!blocked) return(list(ok = FALSE, detail = "a second connection was not stopped by the lock"))
    if (!isTRUE(seen)) return(list(ok = FALSE, detail = "a second connection did not see the committed row"))
    list(ok = TRUE, detail = "file locking works in this folder")
  }, error = function(e) list(ok = FALSE, detail = paste("the probe failed:", conditionMessage(e))))
}

#' @title Check that file locking works in a database folder
#'
#' @description A basic check, run when a database is created or chosen and once per app start, that the folder of a
#' database supports the file locks and the rollback journal SQLite needs.
#'
#' @param dir The folder (of the database file).
#'
#' @return A \code{list} with \code{ok} (\code{TRUE} when locking works), \code{detail} (an English explanation) and
#' \code{attempts} (1 or 2).
#'
#' @details On a scratch file named after the computer and the process
#' (\code{.lcqc-lockprobe-<COMPUTERNAME>-<pid>.sqlite}, deleted afterwards, so computers starting together never meet),
#' connection A takes an exclusive lock and writes a row; connection B, not waiting, must be refused a write lock;
#' after A commits, B must read the row. A failure is checked once more after 2 seconds.
#'
#' This proves that the folder supports byte-range locks and that the journal can be created. It does not prove that
#' locking works between computers (two handles of one computer may be arbitrated by that computer alone); the
#' two-computer test of the validation protocol and the change counter check (\code{seen} in
#' \code{\link{lcqc_db_open}}) cover that. When it fails, the database should be opened read-only
#' (\code{readonly = "single_pc"}) unless the user states that it is used from this computer only.
#'
#' @export
lcqc_db_lock_probe <- function(dir) {
  .lcqc_need_db()
  if (is.null(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    return(list(ok = FALSE, detail = "the folder does not exist", attempts = 0L))
  }
  f <- file.path(enc2utf8(dir), sprintf(".lcqc-lockprobe-%s-%d.sqlite", gsub("[^A-Za-z0-9_-]", "_", .lcqc_computer()),
                                         Sys.getpid()))
  res <- .lcqc_db_lock_probe_once(f)
  attempts <- 1L
  if (!isTRUE(res$ok)) {
    .lcqc_db_sleep(2)
    res <- .lcqc_db_lock_probe_once(f)
    attempts <- 2L
  }
  list(ok = isTRUE(res$ok), detail = res$detail, attempts = attempts)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Clock check (risk 5 of section 9): the modification time of the database file, set by the file server at the commit,
#against this PC's clock
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_db_clock <- new.env(parent = emptyenv())

#After a commit: this PC's time minus the file's modification time, in seconds (positive: the PC is ahead). Kept per
#database for .lcqc_db_clock_skew(). The first time it is above lcqc.db_clock_skew_s (120 s) in this R session, one
#event (database/check, detail kind = "clock") records it.
.lcqc_db_clock_check <- function(db) {
  mt <- suppressWarnings(file.mtime(db$path))
  if (is.na(mt)) return(invisible(NA_real_))
  skew <- as.numeric(Sys.time()) - as.numeric(mt)
  uid <- db$uid %||% ""
  .lcqc_db_clock[[uid]] <- skew
  limit <- getOption("lcqc.db_clock_skew_s", 120)
  key <- paste0("reported:", uid)
  if (abs(skew) > limit && is.null(.lcqc_db_clock[[key]])) {
    .lcqc_db_clock[[key]] <- TRUE
    try(lcqc_db_write(db, function(con, ctx) {
      .lcqc_db_log(con, ctx, "database", NULL, "check",
                   detail = list(kind = "clock", clock_skew_s = round(skew), computer = ctx$computer,
                                 detail = "this PC's clock differs from the file server's time"))
    }), silent = TRUE)
  }
  invisible(skew)
}

#The clock difference measured at the last write to this database in this R session: seconds (this PC's time minus
#the file server's), or NA. The app shows the database dot amber above 120 s ("this PC's clock is off by n minutes").
.lcqc_db_clock_skew <- function(db) {
  v <- .lcqc_db_clock[[db$uid %||% ""]]
  if (is.null(v)) NA_real_ else v
}
