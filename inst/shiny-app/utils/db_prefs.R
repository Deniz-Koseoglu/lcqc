# utils/db_prefs.R
#
# Per-PC preferences of the database (design/phase2_database_spec.md 3.7): where they are kept, reading and
# writing them, the database path in effect and the default path for "Create in Documents".
#
#   lcqc_data_dir()          the per-PC data folder: LCQC_DATA_DIR (set by the desktop launcher) when usable, else
#                            <home>/LCQC when R can use the home folder, else NA ("none": preferences are kept for the
#                            R session only and there is no outbox). Holds preferences.json, outbox/ and cache/.
#   lcqc_prefs_get(key, default = NULL), lcqc_prefs_set(key, value), lcqc_prefs_all()
#   lcqc_prefs_seen(uid) / lcqc_prefs_seen_set(uid, seq, max = TRUE)   change_seq seen per database uid (3.2)
#   lcqc_prefs_lims() / lcqc_prefs_lims_set(format, sep, bom)   defaults of the LIMS export dialog (Phase 6)
#   lcqc_db_path_resolve()   the database path: user preference > LCQC_DB_PATH > site-settings.json in
#                            LCQC_INSTALL_DIR > none (attribute 'source': "user", "env", "site", "none", "user_none")
#   lcqc_documents_dir()     the Documents folder (LCQC_DOCUMENTS_B64 from the launcher, else lcqc_home())
#   lcqc_db_default_path()   <Documents>/LCQC Database/lcqc.sqlite (%USERPROFILE%/LCQC Database when Documents is in a
#                            cloud-sync folder: attribute 'reason' = "cloud"); NA when no folder is known
#
# Keys of preferences.json: db_path, db_uid_seen, change_seq_seen (named list uid -> number), display_name,
# instrument_id, test_mix_id, single_pc, history_columns, key_metrics, no_database, backup_reminder_at, lims_format, lims_sep,
# lims_bom. Values are
# read back with jsonlite::read_json(simplifyVector = FALSE): a vector comes back as a list (unlist() it). Nothing of
# this goes into method files, .lcqc files or config/default_settings.json.
#
# No file or folder is created before the first lcqc_prefs_set(): an app without a database leaves no trace.

# Preferences kept in memory when there is no data folder (R run from source without a usable home folder).
.lcqc_prefs_mem <- new.env(parent = emptyenv())

# The per-PC data folder, or NA (attribute 'source': "env", "home" or "none"). 'create = TRUE' creates it.
lcqc_data_dir <- function(create = FALSE) {
  usable <- function(d) {
    if (is.na(d) || !nzchar(d)) return(FALSE)
    ok <- tryCatch(dir.exists(d) || dir.exists(dirname(d)), error = function(e) FALSE)
    if (ok && create && !dir.exists(d)) {
      tryCatch(dir.create(d, recursive = TRUE, showWarnings = FALSE), error = function(e) FALSE)
      ok <- dir.exists(d)
    }
    ok
  }
  norm <- function(d) gsub("\\\\", "/", tryCatch(suppressWarnings(normalizePath(d, winslash = "/", mustWork = FALSE)),
                                                 error = function(e) d))
  env <- Sys.getenv("LCQC_DATA_DIR", unset = "")
  # As given, not normalised: normalizePath() would turn the launcher's ASCII 8.3 short form back into the long
  # (non-ASCII) path that the launcher avoids.
  if (nzchar(env) && usable(env)) return(structure(gsub("\\\\", "/", env), source = "env"))
  h <- tryCatch(lcqc_home(winslash = "/"), error = function(e) structure(NA_character_, home = FALSE))
  if (isTRUE(attr(h, "home"))) {
    d <- file.path(as.vector(h), "LCQC")
    if (usable(d)) return(structure(norm(d), source = "home"))
  }
  structure(NA_character_, source = "none")
}

# The preferences file (NA when there is no data folder).
lcqc_prefs_file <- function() {
  d <- lcqc_data_dir()
  if (is.na(d)) NA_character_ else file.path(d, "preferences.json")
}

# All preferences as a named list (empty when none are stored).
lcqc_prefs_all <- function() {
  f <- lcqc_prefs_file()
  if (is.na(f)) return(as.list(.lcqc_prefs_mem))
  if (!file.exists(f)) return(list())
  p <- tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) list())
  if (is.list(p)) p else list()
}

# One preference ('default' when it is not stored or is null).
lcqc_prefs_get <- function(key, default = NULL) {
  v <- lcqc_prefs_all()[[key]]
  if (is.null(v)) default else v
}

# Stores one preference (NULL removes it). Returns TRUE when it was written to the preferences file, FALSE when it is
# kept for this R session only (no data folder) or could not be written.
lcqc_prefs_set <- function(key, value) {
  d <- lcqc_data_dir(create = TRUE)
  if (is.na(d)) {
    if (is.null(value)) {
      if (exists(key, envir = .lcqc_prefs_mem, inherits = FALSE)) rm(list = key, envir = .lcqc_prefs_mem)
    } else {
      assign(key, value, envir = .lcqc_prefs_mem)
    }
    return(invisible(FALSE))
  }
  p <- lcqc_prefs_all()
  p[[key]] <- value
  f <- file.path(d, "preferences.json")
  tmp <- tempfile("preferences-", tmpdir = d, fileext = ".tmp")
  ok <- tryCatch({
    jsonlite::write_json(if (length(p)) p else structure(list(), names = character(0)), tmp, auto_unbox = TRUE,
                         pretty = TRUE, digits = NA, null = "null")
    file.copy(tmp, f, overwrite = TRUE)
  }, error = function(e) {
    message("LCQC: could not write the preferences (", conditionMessage(e), ")")
    FALSE
  })
  unlink(tmp)
  invisible(isTRUE(ok))
}

# The highest change_seq this PC has seen of the database 'uid' (NA when none).
lcqc_prefs_seen <- function(uid) {
  if (is.null(uid) || is.na(uid) || !nzchar(uid)) return(NA_real_)
  v <- lcqc_prefs_get("change_seq_seen", list())[[uid]]
  v <- suppressWarnings(as.numeric(unlist(v)))
  if (length(v) == 1L && !is.na(v)) v else NA_real_
}

# Records the change_seq of database 'uid': the higher of the stored and the new value (max = TRUE), or the new value
# itself (max = FALSE, after "Continue anyway" in the went_back state). Written only when it changes.
lcqc_prefs_seen_set <- function(uid, seq, max = TRUE) {
  seq <- suppressWarnings(as.numeric(seq))
  if (is.null(uid) || is.na(uid) || !nzchar(uid) || !length(seq) || is.na(seq[1])) return(invisible(FALSE))
  old <- lcqc_prefs_seen(uid)
  new <- if (max && !is.na(old)) base::max(old, seq[1]) else seq[1]
  if (identical(old, new)) return(invisible(FALSE))
  all <- lcqc_prefs_get("change_seq_seen", list())
  if (!is.list(all)) all <- list()
  all[[uid]] <- new
  lcqc_prefs_set("change_seq_seen", all)
}

# The defaults of the "Export for LIMS..." dialog (Phase 6, utils/db_lims_export.R): list(format = "csv" | "json" |
# "andi", sep = "comma" | "semicolon" | "tab", bom = TRUE/FALSE); unknown or missing values give CSV, comma, no BOM.
lcqc_prefs_lims <- function() {
  one <- function(k, ok, def) {
    v <- as.character(unlist(lcqc_prefs_get(k)))[1]
    if (length(v) && !is.na(v) && v %in% ok) v else def
  }
  list(format = one("lims_format", c("csv", "json", "andi"), "csv"),
       sep = one("lims_sep", c("comma", "semicolon", "tab"), "comma"),
       bom = isTRUE(as.logical(unlist(lcqc_prefs_get("lims_bom", FALSE)))[1]))
}

# Stores the defaults of the LIMS export (the defaults themselves are not stored: the key is removed).
lcqc_prefs_lims_set <- function(format = "csv", sep = "comma", bom = FALSE) {
  format <- if (length(format) && isTRUE(format[1] %in% c("csv", "json", "andi"))) format[1] else "csv"
  sep <- if (length(sep) && isTRUE(sep[1] %in% c("comma", "semicolon", "tab"))) sep[1] else "comma"
  lcqc_prefs_set("lims_format", if (format == "csv") NULL else format)
  lcqc_prefs_set("lims_sep", if (sep == "comma") NULL else sep)
  lcqc_prefs_set("lims_bom", if (isTRUE(bom)) TRUE else NULL)
}

# The database path in effect (3.7), NA when none; attribute 'source'.
lcqc_db_path_resolve <- function() {
  ok <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  if (isTRUE(as.logical(unlist(lcqc_prefs_get("no_database", FALSE)))[1])) {
    return(structure(NA_character_, source = "user_none"))
  }
  p <- unlist(lcqc_prefs_get("db_path"))
  if (ok(p)) return(structure(enc2utf8(trimws(p)), source = "user"))
  p <- Sys.getenv("LCQC_DB_PATH", unset = "")
  if (ok(p)) return(structure(enc2utf8(trimws(p)), source = "env"))
  inst <- Sys.getenv("LCQC_INSTALL_DIR", unset = "")
  if (nzchar(inst)) {
    f <- file.path(inst, "site-settings.json")
    site <- if (file.exists(f)) tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    p <- unlist(site$db_path)
    if (ok(p)) return(structure(enc2utf8(trimws(p)), source = "site"))
  }
  structure(NA_character_, source = "none")
}

# The Documents folder: the launcher's LCQC_DOCUMENTS_B64 (base64 of the UTF-8 path; works for non-ASCII user names
# without 8.3 names), else lcqc_home() when it is the real home folder, else NA.
lcqc_documents_dir <- function() {
  b64 <- Sys.getenv("LCQC_DOCUMENTS_B64", unset = "")
  if (nzchar(b64)) {
    d <- tryCatch({
      x <- rawToChar(jsonlite::base64_dec(b64))
      Encoding(x) <- "UTF-8"
      x
    }, error = function(e) NA_character_)
    if (!is.na(d) && nzchar(d) && isTRUE(tryCatch(dir.exists(d), error = function(e) FALSE))) return(gsub("\\\\", "/", d))
  }
  h <- tryCatch(lcqc_home(winslash = "/"), error = function(e) structure(NA_character_, home = FALSE))
  if (isTRUE(attr(h, "home"))) as.vector(h) else NA_character_
}

# Default path for "Create in Documents" (3.7); attribute 'reason' = "cloud" when Documents is in a cloud-sync folder
# and the user profile is used instead.
lcqc_db_default_path <- function() {
  docs <- lcqc_documents_dir()
  if (is.na(docs)) return(structure(NA_character_, reason = "none"))
  cloud <- tryCatch(isTRUE(lcqc:::.lcqc_db_is_cloud(docs)), error = function(e) FALSE)
  if (cloud) {
    up <- Sys.getenv("USERPROFILE", unset = "")
    if (nzchar(up)) return(structure(file.path(gsub("\\\\", "/", up), "LCQC Database", "lcqc.sqlite"), reason = "cloud"))
  }
  structure(file.path(docs, "LCQC Database", "lcqc.sqlite"), reason = if (cloud) "cloud" else "documents")
}
