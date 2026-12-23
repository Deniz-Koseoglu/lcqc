# Database probe for Test-InSandbox.ps1 -UserTests (Windows Sandbox only; never shipped).
#
# The sandbox test copies this file over app\selftest.R of a test user's own (per-user) install for one run of
# "LCQC.exe --selftest --quiet", so it runs with exactly the environment the launcher gives R for that user, then puts
# the real self-test back. <install>\app\sbprobe.json says what to do:
#   {"mode": "...", "out": "<folder for probe-<mode>.json>", "expect_env_path_file": "<UTF-8 file>"}
# Modes:
#   info     the database environment as R sees it (also part of every other mode)
#   create   create a database at the default path of "Create in Documents", remember it as the app does
#            (preferences.json: db_path, db_uid_seen, change_seq_seen) and put one entry into the outbox
#   reopen   after a restart (a new R process): the database in effect comes from the preferences and opens
#   envdb1   LCQC_DB_PATH (set by the test for the launcher) reached R unchanged and is the database in effect;
#            creates the database there
#   envdb2   the same, and the database created by envdb1 opens
# Writes <out>/probe-<mode>.json (UTF-8) and exits with status 0 when every check of the mode passed.

.libPaths(.Library)
options(warn = 1)
res <- list(ok = TRUE, errors = list())
fail <- function(...) {
  m <- paste0(...)
  res$ok <<- FALSE
  res$errors[[length(res$errors) + 1L]] <<- m
  cat("[FAIL]", m, "\n")
}
cfg <- jsonlite::read_json(file.path(Sys.getenv("LCQC_INSTALL_DIR"), "app", "sbprobe.json"))
res$mode <- cfg$mode
out_file <- file.path(cfg$out, paste0("probe-", cfg$mode, ".json"))
u8 <- function(x) if (is.null(x) || length(x) == 0L || is.na(x[1])) NA_character_ else enc2utf8(as.character(x[1]))

tryCatch({
  suppressPackageStartupMessages(library(lcqc))
  # The app's own code for the per-PC preferences, the default path and the outbox.
  app <- system.file("shiny-app", package = "lcqc")
  for (f in c("helper.R", "db_prefs.R", "db_app.R")) sys.source(file.path(app, "utils", f), envir = globalenv())

  b64 <- Sys.getenv("LCQC_DOCUMENTS_B64")
  docs <- if (nzchar(b64)) { x <- rawToChar(jsonlite::base64_dec(b64)); Encoding(x) <- "UTF-8"; x } else NA_character_
  dd <- lcqc_data_dir()
  def <- lcqc_db_default_path()
  rp <- lcqc_db_path_resolve()
  res$env <- list(LCQC_DATA_DIR = u8(Sys.getenv("LCQC_DATA_DIR")), LCQC_DB_PATH = u8(Sys.getenv("LCQC_DB_PATH")),
                  LCQC_DOCUMENTS = u8(docs), TMPDIR = u8(Sys.getenv("TMPDIR")), HOME = u8(Sys.getenv("HOME")),
                  R_USER = u8(Sys.getenv("R_USER")), USERNAME = u8(Sys.getenv("USERNAME")), tempdir = u8(tempdir()))
  res$data_dir <- u8(dd); res$data_dir_source <- attr(dd, "source")
  res$documents_dir <- u8(lcqc_documents_dir())
  res$default_path <- u8(def); res$default_path_reason <- attr(def, "reason")
  res$resolved <- u8(rp); res$resolved_source <- attr(rp, "source")
  res$prefs_file <- u8(lcqc_prefs_file())
  actor <- lcqc_db_actor(login = "sandbox-user-test", name = "Sandbox user test")

  if (identical(cfg$mode, "create")) {
    if (is.na(def)) stop("no default path for \"Create in Documents\"")
    db <- suppressMessages(lcqc_db_create(def, actor = actor))
    line <- lcqc_db_line_save(db, list(name = "Sandbox line", serial_pattern = "SB-####"))
    product <- lcqc_db_product_save(db, list(part_number = "SB-P1", name = "Sandbox product", line = line))
    lot <- lcqc_db_lot_save(db, list(lot_number = "SB-L1", line = line))
    cols <- lcqc_db_columns_add(db, "SB-0001", product = product, lot = lot)
    if (!isTRUE(all(cols$ok))) fail("the column SB-0001 was not added")
    db <- lcqc_db_open(def, actor = actor)
    # What the app remembers after "Create in Documents" (db_app_connect(remember = TRUE)).
    lcqc_prefs_set("db_path", enc2utf8(as.vector(def)))
    lcqc_prefs_set("no_database", NULL)
    lcqc_prefs_set("db_uid_seen", db$uid)
    lcqc_prefs_seen_set(db$uid, db$change_seq)
    # One analysis waiting in the outbox (a stand-in file: only the folder matters here).
    f <- tempfile(fileext = ".lcqc"); writeLines("sandbox stand-in", f)
    res$outbox_id <- db_outbox_put(f, form = list(serial = "SB-0001"), db_uid = db$uid, session = NULL)
    res$db_uid <- db$uid
    res$db_exists <- file.exists(def)
    res$prefs_exists <- file.exists(lcqc_prefs_file())
    res$outbox_dir <- u8(db_outbox_dir())
    if (!res$prefs_exists) fail("preferences.json was not written")
    if (is.null(res$outbox_id)) fail("no outbox")
  }

  if (identical(cfg$mode, "reopen")) {
    if (!identical(attr(rp, "source"), "user")) fail("the database in effect does not come from the preferences: ", attr(rp, "source"))
    if (!identical(u8(rp), u8(def))) fail("the database in effect is ", u8(rp), ", not ", u8(def))
    db <- lcqc_db_open(rp, actor = actor, seen = db_app_seen())
    res$db_uid <- db$uid; res$db_state <- db$state
    if (!identical(db$uid, unlist(lcqc_prefs_get("db_uid_seen")))) fail("another database (uid ", db$uid, ")")
    if (isTRUE(db$readonly)) fail("opened read-only: ", db$readonly_reason)
    col <- lcqc_db_column(db, "SB-0001")
    res$column_found <- !is.null(col)
    ob <- db_outbox_list(db)
    res$outbox_entries <- NROW(ob)
    if (!NROW(ob)) fail("the outbox entry is not listed for this database")
  }

  if (cfg$mode %in% c("envdb1", "envdb2")) {
    want <- readLines(cfg$expect_env_path_file, encoding = "UTF-8", warn = FALSE)[1]
    got <- Sys.getenv("LCQC_DB_PATH")
    res$expected <- want
    res$env_unchanged <- identical(enc2utf8(got), enc2utf8(want))
    res$env_bytes <- paste(as.character(charToRaw(enc2utf8(got))), collapse = " ")
    if (!res$env_unchanged) fail("LCQC_DB_PATH differs: got '", u8(got), "', expected '", want, "'")
    if (!identical(attr(rp, "source"), "env")) fail("the database in effect does not come from LCQC_DB_PATH: ", attr(rp, "source"))
    if (!identical(u8(rp), enc2utf8(want))) fail("the database in effect is ", u8(rp))
    if (identical(cfg$mode, "envdb1")) {
      db <- suppressMessages(lcqc_db_create(as.vector(rp), actor = actor))
    } else {
      db <- lcqc_db_open(as.vector(rp), actor = actor)
      before <- jsonlite::read_json(file.path(cfg$out, "probe-envdb1.json"))
      if (!identical(db$uid, before$db_uid)) fail("another database than envdb1 created (uid ", db$uid, ")")
      if (isTRUE(db$readonly)) fail("opened read-only: ", db$readonly_reason)
      res$db_state <- db$state
    }
    res$db_uid <- db$uid
    res$db_exists <- file.exists(as.vector(rp))
  }
}, error = function(e) fail("error: ", conditionMessage(e)))

jsonlite::write_json(res, out_file, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
cat(sprintf("Sandbox probe %s: %s\n", cfg$mode, if (res$ok) "OK" else "FAILED"))
quit(save = "no", status = if (res$ok) 0L else 1L)
