#Concurrency (a)(b)(d)(e)(f) of the test plan (spec 3.1, 3.2, 3.3, 7). Case (c) is in test-db-concurrency-archive.R.
#At most two background R processes at a time; small N unless LCQC_FULL_TESTS=true.

conc_root <- function() {
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = FALSE)
  if (!file.exists(file.path(root, "DESCRIPTION"))) testthat::skip("package sources not available")
  root
}
conc_skip <- function() {
  skip_on_cran()
  skip_if_no_db()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
}
#Wait until files exist (or the processes died).
conc_wait <- function(files, procs = list(), secs = 180) {
  t0 <- Sys.time()
  while (!all(file.exists(files)) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < secs &&
         all(vapply(procs, function(p) p$is_alive(), logical(1)))) Sys.sleep(0.05)
  all(file.exists(files))
}

test_that("(a) a write waits for another connection's lock, gives lcqc_db_busy after its retries, then succeeds", {
  db <- local_test_db()
  withr::local_options(lcqc.db_busy_ms = 200L)
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "BEGIN IMMEDIATE")
  t0 <- Sys.time()
  e <- expect_db_error(lcqc_db_write(db, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check")),
                       "lcqc_db_busy")
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  #3 attempts of 0.2 s plus 2 random back-offs of 0.5-2 s
  expect_gt(el, 1.5)
  expect_lt(el, 8)
  expect_match(conditionMessage(e), "Nothing was saved")
  DBI::dbExecute(con, "COMMIT")
  expect_no_error(lcqc_db_write(db, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check")))
  #a reader is not blocked by a writer's reserved lock
  DBI::dbExecute(con, "BEGIN IMMEDIATE")
  expect_identical(lcqc_db_change_seq(db), 2)
  DBI::dbExecute(con, "ROLLBACK")
})

test_that("(b) two processes add columns (some shared) and analyses: every row once, chain and counter consistent", {
  conc_skip()
  root <- conc_root()
  full <- identical(tolower(Sys.getenv("LCQC_FULL_TESTS")), "true")
  n_cols <- if (full) 300L else 40L
  n_an <- if (full) 30L else 6L
  db <- local_test_db()
  lcqc_db_line_save(db, list(name = "C18", serial_pattern = "C18-#####"))
  lcqc_db_product_save(db, list(part_number = "P-1", line = "C18"))
  lcqc_db_lot_save(db, list(lot_number = "L-1"))
  seq0 <- lcqc_db_change_seq(db)
  work <- withr::local_tempdir()
  child <- function(root, path, work, who, n_cols, n_an) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, export_all = TRUE))
    db <- lcqc_db_open(path, actor = lcqc_db_actor(login = paste0("TEST\\", who)))
    writeLines("ready", file.path(work, paste0("ready-", who)))
    t0 <- Sys.time()
    while (!file.exists(file.path(work, "go")) && Sys.time() - t0 < 120) Sys.sleep(0.02)
    off <- if (who == "A") 0L else 50000L
    own <- sprintf("C18-%05d", off + seq_len(n_cols))
    shared <- sprintf("C18-%05d", 90000L + seq_len(10L))
    commits <- 0L
    dup <- 0L
    other <- character()
    #own serials in blocks of 10 (one transaction each)
    for (b in split(own, ceiling(seq_along(own) / 10))) {
      lcqc_db_columns_add(db, b, "P-1", "L-1")
      commits <- commits + 1L
    }
    #shared serials one by one through the registry's create path: the loser gets lcqc_db_duplicate
    for (s in shared) {
      r <- tryCatch({
        lcqc_db_write(db, function(con, ctx) {
          row <- list(serial = s, serial_key = lcqc_key(s), product_id = 1L, lot_id = 1L, pattern_ok = 1L)
          .lcqc_db_save_row(con, ctx, .lcqc_db_entity("column"), row, status = "packed")
        })
        "ok"
      }, lcqc_db_duplicate = function(e) "dup", error = function(e) conditionMessage(e))
      if (r == "ok") commits <- commits + 1L else if (r == "dup") dup <- dup + 1L else other <- c(other, r)
    }
    #analyses on own columns, each with the status recomputation
    for (i in seq_len(n_an)) {
      s <- own[i]
      lcqc_db_write(db, function(con, ctx) {
        cid <- DBI::dbGetQuery(con, "SELECT column_id FROM lc_column WHERE serial = ?", params = list(s))$column_id
        uid <- .lcqc_uid(con)
        sha <- lcqc_sha256(text = uid)
        DBI::dbExecute(con, "INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, added_at, added_by)
                             VALUES (?, 'analysis', ?, 100, ?, ?)",
                       params = list(sha, paste0("analyses/", substr(sha, 1, 2), "/", sha, ".lcqc"), ctx$at, ctx$login))
        DBI::dbExecute(con, "INSERT INTO analysis (uid, file_sha256, column_id, settings_sha256, saved_at, lcqc_version,
                             format_version, results_status, verdict, record_sha256, created_at, created_by)
                             VALUES (?, ?, ?, ?, ?, '1.3.0', 1, 'current', 'pass', ?, ?, ?)",
                       params = list(uid, sha, cid, strrep("b", 64), ctx$at, strrep("0", 64), ctx$at, ctx$login))
        id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
        h <- .lcqc_db_record_rehash(con, ctx, id)
        .lcqc_db_log(con, ctx, "analysis", id, "create", detail = list(record_sha256 = h$new))
        .lcqc_db_column_recompute(con, ctx, cid, id)
      })
      commits <- commits + 1L
    }
    list(commits = commits, dup = dup, other = other)
  }
  procs <- lapply(c("A", "B"), function(w) {
    callr::r_bg(child, args = list(root = root, path = db$path, work = work, who = w, n_cols = n_cols, n_an = n_an),
                supervise = TRUE)
  })
  on.exit(for (p in procs) if (p$is_alive()) p$kill(), add = TRUE)
  if (!conc_wait(file.path(work, c("ready-A", "ready-B")), procs)) {
    errs <- paste(unlist(lapply(procs, function(p) tryCatch(p$read_all_error_lines(), error = function(e) ""))),
                  collapse = " | ")
    skip(paste("the background processes did not start:", errs))
  }
  writeLines("go", file.path(work, "go"))
  for (p in procs) p$wait(600000)
  res <- lapply(procs, function(p) p$get_result())
  expect_length(unlist(lapply(res, `[[`, "other")), 0L)
  #shared serials exactly once, the loser told it is a duplicate
  expect_identical(sum(vapply(res, `[[`, integer(1), "dup")), 10L)
  cols <- lcqc_db_list(db, "column", limit = 100000L)
  expect_identical(nrow(cols), 2L * n_cols + 10L)
  expect_false(anyDuplicated(cols$serial) > 0)
  expect_identical(sum(cols$status == "passed"), 2L * n_an)
  an <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM analysis")$n)
  expect_identical(an, 2L * n_an)
  #integrity, the event chain and the change counter (one per committed transaction)
  expect_identical(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]]), "ok")
  expect_identical(lcqc_db_read(db, .lcqc_db_chain_verify)$problem, character())
  expect_identical(lcqc_db_change_seq(db), seq0 + sum(vapply(res, `[[`, integer(1), "commits")))
  ck <- lcqc_db_check(db, "full")
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("sqlite", "chain", "records"), ]), 0L)
})

test_that("(d) lost update: two computers edit the same record from the same row_version", {
  db <- local_test_db()
  lcqc_db_register_save(db, "instrument", list(name = "HPLC-1"))
  pc1 <- lcqc_db_open(db$path, actor = test_db_actor("DOM\\pc1"))
  pc2 <- lcqc_db_open(db$path, actor = test_db_actor("DOM\\pc2"))
  rv1 <- lcqc_db_get(pc1, "instrument", key = "HPLC-1")$row_version
  rv2 <- lcqc_db_get(pc2, "instrument", key = "HPLC-1")$row_version
  lcqc_db_register_save(pc1, "instrument", list(location = "Lab 1"), id = "HPLC-1", row_version = rv1)
  e <- expect_db_error(lcqc_db_register_save(pc2, "instrument", list(location = "Lab 2"), id = "HPLC-1",
                                             row_version = rv2), "lcqc_db_conflict")
  expect_identical(e$current$location, "Lab 1")
  expect_identical(lcqc_db_get(db, "instrument", key = "HPLC-1")$location, "Lab 1")
  #status changes re-read the status inside the transaction
  lcqc_db_set_status(pc1, "instrument", "HPLC-1", "retired", reason = "sold")
  expect_error(lcqc_db_set_status(pc2, "instrument", "HPLC-1", "retired", reason = "x", row_version = rv2 + 1),
               class = "lcqc_db_conflict")
})

test_that("(e) the lock probe works on a local folder; two probes started together do not interfere", {
  skip_if_no_db()
  dir <- withr::local_tempdir()
  p <- lcqc_db_lock_probe(dir)
  expect_true(p$ok)
  expect_identical(p$attempts, 1L)
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
  #a failing probe is tried once more after 2 s (stubbed sleep)
  slept <- 0
  local({
    local_mocked_bindings(.lcqc_db_lock_probe_once = function(f) list(ok = FALSE, detail = "no locks"),
                          .lcqc_db_sleep = function(s) slept <<- slept + s)
    p2 <- lcqc_db_lock_probe(dir)
    expect_false(p2$ok)
    expect_identical(p2$attempts, 2L)
    expect_identical(p2$detail, "no locks")
  })
  expect_identical(slept, 2)
  expect_false(lcqc_db_lock_probe(file.path(dir, "nope"))$ok)
  #two processes at once
  conc_skip()
  root <- conc_root()
  work <- withr::local_tempdir()
  child <- function(root, dir, work, who) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, export_all = TRUE))
    writeLines("ready", file.path(work, paste0("ready-", who)))
    t0 <- Sys.time()
    while (!file.exists(file.path(work, "go")) && Sys.time() - t0 < 120) Sys.sleep(0.01)
    lapply(1:5, function(i) lcqc_db_lock_probe(dir)$ok)
  }
  procs <- lapply(c("A", "B"), function(w) callr::r_bg(child, args = list(root = root, dir = dir, work = work, who = w),
                                                       supervise = TRUE))
  on.exit(for (p in procs) if (p$is_alive()) p$kill(), add = TRUE)
  skip_if_not(conc_wait(file.path(work, c("ready-A", "ready-B")), procs), "the background processes did not start")
  writeLines("go", file.path(work, "go"))
  for (p in procs) p$wait(120000)
  res <- unlist(lapply(procs, function(p) p$get_result()))
  expect_true(all(res))
  expect_length(list.files(dir, pattern = "lockprobe", all.files = TRUE), 0L)
})

test_that("(f) a write after another process moved the database or replaced it with a restored copy is refused", {
  skip_if_no_db()
  skip_if_not_installed("callr")
  db <- local_test_db()
  log1 <- function(d) lcqc_db_write(d, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check"))
  expect_no_error(log1(db))
  #another process sets moved_to
  callr::r(function(path) {
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES ('moved_to', '//srv/QC/LCQC/lcqc.sqlite')")
    DBI::dbDisconnect(con)
  }, args = list(path = db$path))
  e <- expect_db_error(log1(db), "lcqc_db_moved")
  expect_identical(e$moved_to, "//srv/QC/LCQC/lcqc.sqlite")
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DELETE FROM meta WHERE key = 'moved_to'")
  DBI::dbDisconnect(con)
  expect_no_error(log1(db))
  #another process copies a restored copy (another db_uid) over the file
  copy <- tempfile(fileext = ".sqlite")
  file.copy(db$path, copy)
  con2 <- DBI::dbConnect(RSQLite::SQLite(), copy)
  DBI::dbExecute(con2, "UPDATE meta SET value = ? WHERE key = 'db_uid'", params = list(strrep("e", 32)))
  DBI::dbExecute(con2, "INSERT INTO meta (key, value) VALUES ('restored_from_uid', ?)", params = list(db$uid))
  DBI::dbDisconnect(con2)
  callr::r(function(from, to) file.copy(from, to, overwrite = TRUE), args = list(from = copy, to = db$path))
  n <- lcqc_db_status(db$path)$change_seq
  expect_db_error(log1(db), "lcqc_db_different")
  expect_identical(lcqc_db_status(db$path)$change_seq, n)
  re <- lcqc_db_open(db$path, actor = test_db_actor(), seen = list(db_uid = db$uid))
  expect_identical(re$state, "different")
  expect_true(re$restored)
})
