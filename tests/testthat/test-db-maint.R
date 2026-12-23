#Snapshots, backups, restore, move and the check framework (spec 2.3, 3.5)

#Archive a small document with its archive_file row; returns the sha256.
maint_archive_doc <- function(db, text) {
  f <- tempfile(fileext = ".txt")
  writeLines(text, f)
  put <- lcqc_archive_put(db, f, "document")
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT OR IGNORE INTO archive_file (sha256, kind, rel_path, size_bytes, original_name, added_at,
                         added_by) VALUES (?, 'document', ?, ?, ?, ?, ?)",
                   params = list(put$sha256, put$rel_path, as.numeric(put$size), basename(f), ctx$at, ctx$login))
  })
  put$sha256
}
maint_events <- function(db, action) {
  lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE action = ? ORDER BY event_id",
                                                  params = list(action)))
}

test_that("the daily snapshot is made once per day, recorded, and followed by a quick check", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  r1 <- lcqc_db_backup_daily(db)
  expect_true(r1$done)
  f <- file.path(db$backups, paste0("lcqc-", format(Sys.Date()), ".sqlite"))
  expect_true(file.exists(f))
  r2 <- lcqc_db_backup_daily(db)
  expect_false(r2$done)
  expect_identical(r2$reason, "exists")
  ev <- maint_events(db, "backup")
  expect_identical(nrow(ev), 1L)
  d <- jsonlite::fromJSON(ev$detail)
  expect_identical(d$sha256, lcqc_sha256(f))
  expect_true(is.numeric(d$lock_ms))
  m <- lcqc_db_status(db$path)$meta
  expect_identical(m$last_snapshot, format(Sys.Date()))
  expect_false(is.null(m$last_snapshot_lock_ms))
  expect_identical(nrow(maint_events(db, "check")), 1L)
  expect_identical(.lcqc_db_with_con(f, rw = FALSE, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]]),
                   "ok")
  #a read-only database makes no daily snapshot
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  expect_identical(lcqc_db_backup_daily(ro)$reason, "readonly")
})

test_that("pruning keeps the newest 14 daily snapshots and the first of each of the last 12 months", {
  dir <- withr::local_tempdir()
  days <- seq(as.Date("2025-06-01"), as.Date("2026-12-23"), by = "day")
  for (d in format(days)) file.create(file.path(dir, paste0("lcqc-", d, ".sqlite")))
  file.create(file.path(dir, "before-schema-2-20261201T000000Z.sqlite"))
  gone <- .lcqc_db_backup_prune(dir, today = as.Date("2026-12-23"), keep_days = 14L, keep_months = 12L)
  left <- sort(list.files(dir, pattern = "^lcqc-"))
  exp_daily <- paste0("lcqc-", format(seq(as.Date("2026-12-10"), as.Date("2026-12-23"), by = "day")), ".sqlite")
  exp_month <- paste0("lcqc-", format(seq(as.Date("2026-01-01"), as.Date("2026-12-01"), by = "month")), ".sqlite")
  expect_identical(left, sort(unique(c(exp_daily, exp_month))))
  expect_true(file.exists(file.path(dir, "before-schema-2-20261201T000000Z.sqlite")))
  expect_identical(length(gone), length(days) - length(left))
})

test_that("the quiet-moment wait follows change_seq on a stubbed clock", {
  db <- local_test_db()
  clock <- 0
  seqs <- c(1, 2, 3, 3, 3, 3, 3, 3)
  i <- 0
  local_mocked_bindings(.lcqc_db_time = function() as.POSIXct(clock, origin = "1970-01-01", tz = "UTC"),
                        .lcqc_db_sleep = function(s) clock <<- clock + s,
                        lcqc_db_change_seq = function(db) { i <<- i + 1; seqs[min(i, length(seqs))] })
  expect_true(.lcqc_db_wait_quiet(db, quiet_s = 30, max_wait_s = 900, poll_s = 10))
  #quiet since the third poll (t = 20 s): done at t = 50 s
  expect_identical(clock, 50)
  #always changing: gives up after max_wait_s
  clock <- 0
  i <- 0
  seqs <- 1:1000
  expect_false(.lcqc_db_wait_quiet(db, quiet_s = 30, max_wait_s = 120, poll_s = 10))
  expect_identical(clock, 120)
})

test_that("external backup: snapshot, incremental archive mirror and manifest; the second run copies only new files", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  s1 <- maint_archive_doc(db, "first document")
  s2 <- maint_archive_doc(db, "second document")
  target <- withr::local_tempdir()
  b1 <- lcqc_db_backup(db, target)
  expect_true(file.exists(b1$file))
  expect_identical(dirname(b1$file), normalizePath(file.path(target, "db"), winslash = "/"))
  expect_identical(b1$archive$copied, 2L)
  expect_length(b1$archive$missing, 0L)
  man <- jsonlite::fromJSON(b1$manifest)
  expect_identical(man$db_uid, db$uid)
  expect_identical(man$snapshot_sha256, lcqc_sha256(b1$file))
  expect_identical(man$archive_files, 2L)
  expect_match(man$last_event_hash, "^[0-9a-f]{64}$")
  for (s in c(s1, s2)) {
    expect_length(list.files(file.path(target, "archive"), pattern = s, recursive = TRUE), 1L)
  }
  s3 <- maint_archive_doc(db, "third document")
  Sys.sleep(1.1)
  b2 <- lcqc_db_backup(db, target)
  expect_identical(b2$archive$copied, 1L)
  expect_length(list.files(file.path(target, "db"), pattern = "\\.sqlite$"), 2L)
  expect_false(is.null(lcqc_db_status(db$path)$meta$last_external_backup))
  ev <- maint_events(db, "backup")
  expect_identical(jsonlite::fromJSON(ev$detail[2])$kind, "external")
})

test_that("restore in place: a new file in the same folder, archive shared, old file marked three ways", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  ids <- db_test_seed(db)
  sha <- maint_archive_doc(db, "a CoA")
  lcqc_db_backup(db)
  snap <- file.path(db$backups, paste0("lcqc-", format(Sys.Date()), ".sqlite"))
  #work after the snapshot, then a bad edit: restore the snapshot
  lcqc_db_columns_add(db, "C18-0009", ids$product, ids$lot)
  old_path <- db$path
  new <- lcqc_db_restore(db, snap)
  expect_identical(dirname(new$path), dirname(old_path))
  expect_match(basename(new$path), "^lcqc-restored-.*\\.sqlite$")
  expect_false(identical(new$uid, db$uid))
  expect_identical(new$genesis_uid, db$genesis_uid)
  expect_identical(new$restored_from_uid, db$uid)
  expect_identical(new$archive, db$archive)
  #the work after the snapshot is not in the restored copy
  expect_error(lcqc_db_get(new, "column", key = "C18-0009"), class = "lcqc_db_not_found")
  expect_identical(nrow(lcqc_db_list(new, "column")), 3L)
  ck <- attr(new, "check")
  expect_identical(ck$scope, "full")
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("sqlite", "chain", "records"), ]), 0L)
  expect_identical(maint_events(new, "restore")$action, "restore")
  #the old database: moved_to, MOVED.txt, renamed
  mk <- attr(new, "marked")
  expect_true(mk$meta)
  expect_true(file.exists(file.path(dirname(old_path), "MOVED.txt")))
  expect_false(is.na(mk$renamed))
  expect_false(file.exists(old_path))
  st <- lcqc_db_status(old_path)
  expect_identical(st$state, "moved")
  expect_identical(st$moved_to, new$path)
  expect_error(lcqc_db_write(db, function(con, ctx) NULL), class = "lcqc_db_moved")
  #a PC that remembered the old uid sees the restored copy
  seen <- lcqc_db_open(new$path, actor = test_db_actor(), seen = list(db_uid = db$uid))
  expect_identical(seen$state, "different")
  expect_true(seen$restored)
})

test_that("restore into a new folder after disk loss copies the archive; a non-empty folder is refused", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  db_test_seed(db)
  sha <- maint_archive_doc(db, "a CoA")
  target <- withr::local_tempdir()
  b <- lcqc_db_backup(db, target)
  busy <- withr::local_tempdir()
  writeLines("x", file.path(busy, "something.txt"))
  expect_error(lcqc_db_restore(db$path, b$file, archive = "copy", new_dir = busy), class = "lcqc_db_exists")
  new_dir <- file.path(withr::local_tempdir(), "Restored DB")
  new <- lcqc_db_restore(db$path, b$file, archive = "copy", new_dir = new_dir)
  expect_identical(dirname(new$path), normalizePath(new_dir, winslash = "/"))
  expect_identical(attr(new, "archive")$copied, 1L)
  expect_length(list.files(file.path(new_dir, "lcqc-archive"), pattern = sha, recursive = TRUE), 1L)
  expect_identical(new$archive, file.path(normalizePath(new_dir, winslash = "/"), "lcqc-archive"))
  expect_identical(lcqc_db_read(new, .lcqc_db_chain_verify)$problem, character())
  expect_identical(lcqc_db_status(db$path)$state, "moved")
})

test_that("move: copy and use the copy; the old database is marked; same identity", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  ids <- db_test_seed(db)
  sha <- maint_archive_doc(db, "a CoA")
  new_dir <- file.path(withr::local_tempdir(), "Share", "LCQC")
  seq_before <- lcqc_db_change_seq(db)
  moved <- lcqc_db_move(db, new_dir)
  expect_identical(moved$uid, db$uid)
  expect_identical(basename(moved$path), basename(db$path))
  expect_length(list.files(file.path(new_dir, "lcqc-archive"), pattern = sha, recursive = TRUE), 1L)
  expect_identical(nrow(lcqc_db_list(moved, "column")), 3L)
  #the change counter never goes back for a PC that saw the old file
  expect_gt(lcqc_db_change_seq(moved), seq_before + 1)
  expect_identical(lcqc_db_status(db$path)$state, "moved")
  expect_error(lcqc_db_write(db, function(con, ctx) NULL), class = "lcqc_db_moved")
  expect_identical(lcqc_db_read(moved, .lcqc_db_chain_verify)$problem, character())
  expect_identical(nrow(maint_events(moved, "move")), 1L)
  expect_error(lcqc_db_move(moved, new_dir), class = "lcqc_db_exists")
})

test_that("a move that fails inside its transaction leaves the old database writable and unmarked", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  db_test_seed(db)
  maint_archive_doc(db, "a CoA")
  new_dir <- file.path(withr::local_tempdir(), "Share", "LCQC")
  real_snapshot <- .lcqc_db_snapshot
  real_copy <- .lcqc_db_copy_archive
  n_copy <- 0L
  #pretend a change was saved after the snapshot, and let the second archive pass fail (a network error)
  local_mocked_bindings(
    .lcqc_db_snapshot = function(db, dest, ...) {
      r <- real_snapshot(db, dest, ...)
      r$change_seq <- r$change_seq - 1
      r
    },
    .lcqc_db_copy_archive = function(...) {
      n_copy <<- n_copy + 1L
      if (n_copy >= 2L) stop("network error")
      real_copy(...)
    })
  expect_error(lcqc_db_move(db, new_dir), "network error")
  expect_false(file.exists(file.path(new_dir, basename(db$path))))
  st <- lcqc_db_status(db$path)
  expect_identical(st$state, "ok")
  expect_true(is.na(st$moved_to %||% NA))
  expect_false(file.exists(file.path(dirname(db$path), "MOVED.txt")))
  expect_identical(nrow(maint_events(db, "move")), 0L)
  #the old database can still be written, and the move can be done again
  expect_no_error(lcqc_db_write(db, function(con, ctx) NULL))
  n_copy <- -10L
  moved <- lcqc_db_move(db, file.path(withr::local_tempdir(), "Other"))
  expect_identical(moved$uid, db$uid)
  expect_identical(lcqc_db_status(db$path)$state, "moved")
})

test_that("restoring a snapshot with an older schema places a complete copy that opens for upgrade", {
  db <- local_test_db()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  db_test_seed(db)
  m2 <- list(version = 3L, name = "0003_test", min_reader = 1L, sql = "CREATE TABLE zz_new (id INTEGER PRIMARY KEY)",
             r = NULL)
  local_mocked_bindings(LCQC_DB_SCHEMA = 3L)
  old <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_identical(old$readonly_reason, "upgrade")
  up <- lcqc_db_upgrade(old, migrations = c(.lcqc_db_migrations, list(m2)))
  snap <- list.files(up$backups, pattern = "^before-schema-3-", full.names = TRUE)
  expect_length(snap, 1L)
  new <- lcqc_db_restore(up, snap)
  expect_identical(new$readonly_reason, "upgrade")
  expect_identical(new$restored_from_uid, up$uid)
  expect_identical(nrow(maint_events(new, "restore")), 1L)
  expect_identical(lcqc_db_read(new, .lcqc_db_chain_verify)$problem, character())
  expect_identical(lcqc_db_status(up$path)$state, "moved")
  expect_length(list.files(dirname(up$path), pattern = "^lcqc-restored-"), 1L)
  #the restored copy is upgraded like any older database
  again <- lcqc_db_upgrade(new, migrations = c(.lcqc_db_migrations, list(m2)))
  expect_false(isTRUE(again$readonly))
})

test_that("a snapshot of another database is refused unless forced; a failed restore leaves no file behind", {
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  d1 <- local_test_db()
  d2 <- local_test_db()
  b2 <- lcqc_db_backup(d2)
  expect_error(lcqc_db_restore(d1, b2$file), class = "lcqc_db_different")
  expect_error(lcqc_db_restore(d1$path, b2$file), class = "lcqc_db_different")
  expect_length(list.files(dirname(d1$path), pattern = "^lcqc-restored-"), 0L)
  expect_identical(lcqc_db_status(d1$path)$state, "ok")
  #a failure after the copy is placed removes it again
  local_mocked_bindings(.lcqc_db_mark_moved = function(...) stop("disk full"))
  b1 <- lcqc_db_backup(d1)
  expect_error(lcqc_db_restore(d1, b1$file), "disk full")
  expect_length(list.files(dirname(d1$path), pattern = "^lcqc-restored-"), 0L)
  local_mocked_bindings(.lcqc_db_mark_moved = function(old_path, new_path, actor, ...) list(meta = FALSE))
  forced <- lcqc_db_restore(d1, b2$file, force = TRUE)
  expect_false(attr(forced, "genesis_match"))
  expect_identical(forced$genesis_uid, d2$genesis_uid)
})

test_that("checks run through .lcqc_db_checks; a failing check is reported; one event per run", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  q <- lcqc_db_check(db, "quick")
  expect_named(q, c("scope", "at", "summary", "problems", "logged"))
  expect_true(all(c("sqlite", "chain", "records", "backups") %in% q$summary$check))
  expect_true(q$logged)
  expect_identical(nrow(q$problems[q$problems$severity == "error", ]), 0L)
  ev <- maint_events(db, "check")
  expect_identical(jsonlite::fromJSON(ev$detail)$scope, "quick")
  #a changed record hash is found by the full check only
  lcqc_db_write(db, function(con, ctx) db_test_analysis(con, ctx, column_id = ids$columns[1], verdict = "pass"))
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "UPDATE analysis SET verdict = 'fail'")
  expect_identical(sum(lcqc_db_check(db, "quick")$problems$check == "records"), 0L)
  f <- lcqc_db_check(db, "full")
  expect_identical(f$problems$object[f$problems$check == "records"], "analysis 1")
  #injected checks: one fails, one reports; progress is reported
  steps <- c()
  local_mocked_bindings(.lcqc_db_checks = list(
    ok = function(db, scope, progress) .lcqc_db_problems(),
    boom = function(db, scope, progress) stop("disk on fire"),
    deep_only = function(db, scope, progress) if (scope == "deep") .lcqc_db_problems("deep_only", "warning", "x", "y")
                                              else .lcqc_db_problems(),
    missing = ".lcqc_no_such_check_function"))
  d <- lcqc_db_check(db, "deep", progress = function(value, detail) steps <<- c(steps, value))
  expect_identical(d$summary$check, c("ok", "boom", "deep_only"))
  expect_identical(d$summary$status, c("ok", "failed", "problems"))
  expect_match(d$problems$detail[d$problems$check == "boom"], "disk on fire")
  expect_identical(max(steps), 1)
  expect_false(is.unsorted(steps))
  #a read-only database is checked but not logged
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  n <- nrow(maint_events(db, "check"))
  expect_false(lcqc_db_check(ro, "quick")$logged)
  expect_identical(nrow(maint_events(db, "check")), n)
})

test_that("snapshot while another process writes every 500 ms: every write succeeds (small N by default)", {
  skip_on_cran()
  skip_if_no_db()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")), "package sources not available")
  full <- identical(tolower(Sys.getenv("LCQC_FULL_TESTS")), "true")
  db <- local_test_db()
  target_mb <- if (full) 200 else 8
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "CREATE TABLE zz_bulk (x BLOB)")
    DBI::dbExecute(con, sprintf("INSERT INTO zz_bulk SELECT randomblob(4000) FROM (WITH RECURSIVE c(i) AS
                                 (SELECT 1 UNION ALL SELECT i + 1 FROM c WHERE i < %d) SELECT i FROM c)",
                                as.integer(target_mb * 256)))
  })
  expect_gt(file.size(db$path), target_mb * 0.9 * 2^20)
  work <- withr::local_tempdir()
  writer <- function(root, path, work, n) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, export_all = TRUE))
    db <- lcqc_db_open(path, actor = lcqc_db_actor(login = "TEST\\writer"))
    writeLines("ready", file.path(work, "ready"))
    ok <- 0L
    errs <- character()
    for (i in seq_len(n)) {
      r <- tryCatch({
        lcqc_db_write(db, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check", detail = list(i = i)))
        TRUE
      }, error = function(e) conditionMessage(e))
      if (isTRUE(r)) ok <- ok + 1L else errs <- c(errs, r)
      Sys.sleep(0.5)
    }
    list(ok = ok, errs = errs)
  }
  n <- if (full) 40L else 12L
  p <- callr::r_bg(writer, args = list(root = root, path = db$path, work = work, n = n), supervise = TRUE)
  on.exit(if (p$is_alive()) p$kill(), add = TRUE)
  t0 <- Sys.time()
  while (!file.exists(file.path(work, "ready")) && p$is_alive() && Sys.time() - t0 < 120) Sys.sleep(0.05)
  skip_if_not(file.exists(file.path(work, "ready")), "the writer process did not start")
  Sys.sleep(1)
  snap <- .lcqc_db_snapshot(db, file.path(withr::local_tempdir(), "snap.sqlite"), quiet_s = 0)
  p$wait(180000)
  res <- p$get_result()
  expect_identical(res$ok, n)
  expect_length(res$errs, 0L)
  expect_true(is.numeric(snap$lock_ms))
  expect_identical(.lcqc_db_with_con(snap$file, rw = FALSE, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]]),
                   "ok")
  expect_identical(snap$sha256, lcqc_sha256(snap$file))
})

test_that("WP0: on a database of a newer schema the record checks report 'not checked' instead of altered records", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  a <- lcqc_db_write(db, function(con, ctx) db_test_analysis(con, ctx, column_id = ids$columns[1], verdict = "pass"))
  #a record this LCQC verifies; then the same database seen by an LCQC whose schema is one lower (mocked)
  ck <- lcqc_db_check(db, "full")
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("records", "groups"), ]), 0L)
  local_mocked_bindings(LCQC_DB_SCHEMA = LCQC_DB_SCHEMA - 1L)
  old <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_identical(old$readonly_reason, "newer")
  #even a record whose hash no longer matches is not reported as altered: it is not checked at all
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "UPDATE analysis SET analyst = 'changed outside' WHERE analysis_id = ?", params = list(a))
  ck <- lcqc_db_check(old, "full")
  p <- ck$problems[ck$problems$check %in% c("records", "groups"), ]
  expect_identical(p$check, c("records", "groups"))
  expect_identical(p$severity, c("info", "info"))
  expect_identical(p$detail, c(.lcqc_db_newer_records, .lcqc_db_newer_records))
  expect_identical(ck$summary$status[ck$summary$check %in% c("records", "groups")], c("ok", "ok"))
  #a quick check does not look at records at all
  expect_identical(nrow(lcqc_db_check(old, "quick")$problems[lcqc_db_check(old, "quick")$problems$check == "records", ]), 0L)
})

test_that("records: an unknown manifest version is reported for its analysis and the check goes on", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  a <- lcqc_db_write(db, function(con, ctx) {
    c(db_test_analysis(con, ctx, column_id = ids$columns[1], verdict = "pass"),
      db_test_analysis(con, ctx, column_id = ids$columns[2], verdict = "pass"))
  })
  con <- raw_db_con(db$path)
  #a version no LCQC writes (the forward-only trigger allows a higher number), and an ordinary change on the other
  DBI::dbExecute(con, "UPDATE analysis SET manifest_version = 7 WHERE analysis_id = ?", params = list(a[1]))
  DBI::dbExecute(con, "UPDATE analysis SET analyst = 'changed outside' WHERE analysis_id = ?", params = list(a[2]))
  expect_error(.lcqc_manifest_fields_for(7L), class = "lcqc_db_manifest_version")
  ck <- lcqc_db_check(db, "full")
  expect_identical(ck$summary$status[ck$summary$check == "records"], "problems")
  p <- ck$problems[ck$problems$check == "records", ]
  expect_setequal(p$object, paste("analysis", a))
  expect_match(p$detail[p$object == paste("analysis", a[1])], "manifest version 7 is not known")
  expect_match(p$detail[p$object == paste("analysis", a[2])], "does not match")
})

test_that("records: a version-1 record with version-2 fields set is reported as changed outside LCQC", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  a <- lcqc_db_write(db, function(con, ctx) db_test_analysis(con, ctx, column_id = ids$columns[1], verdict = "pass"))
  expect_identical(nrow(lcqc_db_check(db, "full")$problems[lcqc_db_check(db, "full")$problems$check == "records", ]), 0L)
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "UPDATE analysis SET auto_verdict = 'fail', verdict_source = 'override' WHERE analysis_id = ?",
                 params = list(a))
  #the version-1 hash does not cover these fields: it still matches
  expect_identical(lcqc_db_read(db, function(c) lcqc_sha256(text = lcqc_record_manifest(c, a))),
                   DBI::dbGetQuery(con, "SELECT record_sha256 FROM analysis WHERE analysis_id = ?", params = list(a))[[1]])
  p <- lcqc_db_check(db, "full")$problems
  p <- p[p$check == "records", ]
  expect_identical(p$object, paste("analysis", a))
  expect_identical(p$severity, "error")
  expect_match(p$detail, "version-1 record with version-2 fields set (auto_verdict, verdict_source)", fixed = TRUE)
})

test_that("lcqc_db_codes() does not rebuild the flag table on every call (it runs for every logged event)", {
  first <- lcqc_db_codes()
  local_mocked_bindings(.lcqc_flag_table = function() stop("the flag table was rebuilt"))
  expect_identical(lcqc_db_codes(), first)
  expect_identical(first$flag, .lcqc_flag_codes())
})
