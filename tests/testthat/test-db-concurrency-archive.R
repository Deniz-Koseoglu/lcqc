#Concurrency (c) of the test plan (design/phase2_database_spec.md section 7): the same archive file put by two
#processes at once gives one file and one archive_file row; the same analysis saved by both is recorded once, the
#other process gets lcqc_db_duplicate. (The other concurrency cases, (a)(b)(d)(e)(f), are in test-db-concurrency.R.)
#One background R process (callr) and the test process.

test_that("the same file archived and recorded by two processes at once: one file, one row, one analysis", {
  skip_on_cran()
  skip_if_no_db()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")), "package sources not available")
  db <- local_test_db()
  work <- withr::local_tempdir()
  f_put <- fake_lcqc(file = file.path(work, "put.lcqc"))
  f_rec <- fake_lcqc(file = file.path(work, "rec.lcqc"))
  child <- function(root, dbpath, f_put, f_rec, work, who) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, export_all = TRUE))
    db <- lcqc_db_open(dbpath, actor = lcqc_db_actor(login = paste0("TEST\\", who)))
    wait <- function(f) { t <- Sys.time(); while (!file.exists(f) && Sys.time() - t < 60) Sys.sleep(0.02) }
    writeLines("ready", file.path(work, paste0("ready-", who)))
    wait(file.path(work, "go1"))
    p <- lcqc_archive_put(db, f_put, "analysis")
    lcqc_db_write(db, function(con, ctx) .lcqc_archive_row(con, ctx, p))
    writeLines("done", file.path(work, paste0("put-", who)))
    wait(file.path(work, "go2"))
    rec <- tryCatch(lcqc_db_record(db, f_rec), error = function(e) e)
    list(existed = p$existed, rec = if (inherits(rec, "error")) class(rec) else rec$analysis_id)
  }
  #one background process (B) and this test process (A) at the same moment (machine limit: few R processes)
  procs <- list(callr::r_bg(child, args = list(root = root, dbpath = db$path, f_put = f_put, f_rec = f_rec, work = work,
                                               who = "B"), supervise = TRUE))
  on.exit(for (p in procs) if (p$is_alive()) p$kill(), add = TRUE)
  wait_files <- function(files, secs = 120) {
    t <- Sys.time()
    while (!all(file.exists(files)) && Sys.time() - t < secs && all(vapply(procs, function(p) p$is_alive(), logical(1)))) Sys.sleep(0.02)
    all(file.exists(files))
  }
  if (!wait_files(file.path(work, "ready-B"))) {
    errs <- tryCatch(paste(procs[[1]]$read_all_error_lines(), collapse = " | "), error = function(e) "")
    skip(paste("the background process did not start:", errs))
  }
  dbA <- lcqc_db_open(db$path, actor = lcqc_db_actor(login = "TEST\\A"))
  writeLines("go", file.path(work, "go1"))
  pA <- lcqc_archive_put(dbA, f_put, "analysis")
  lcqc_db_write(dbA, function(con, ctx) .lcqc_archive_row(con, ctx, pA))
  expect_true(wait_files(file.path(work, "put-B")))
  writeLines("go", file.path(work, "go2"))
  recA <- tryCatch(lcqc_db_record(dbA, f_rec), error = function(e) e)
  procs[[1]]$wait(120000)
  res <- list(list(existed = pA$existed, rec = if (inherits(recA, "error")) class(recA) else recA$analysis_id),
              procs[[1]]$get_result())
  #(c) one archive file and one row for the file put by both
  sha_put <- lcqc_sha256(path = f_put)
  expect_length(list.files(file.path(db$archive, "analyses"), recursive = TRUE, pattern = sha_put), 1L)
  expect_identical(sum(vapply(res, function(r) isTRUE(r$existed), logical(1))) <= 1L, TRUE)
  rows <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT sha256 FROM archive_file WHERE kind = 'analysis'"))
  expect_identical(sum(rows$sha256 == sha_put), 1L)
  expect_length(list.files(file.path(db$archive, "tmp")), 0L)
  #the same analysis saved by both: recorded once, the other process told it is a duplicate
  recs <- lapply(res, `[[`, "rec")
  ok_ids <- Filter(is.numeric, recs)
  dups <- Filter(is.character, recs)
  expect_length(ok_ids, 1L)
  expect_length(dups, 1L)
  expect_true("lcqc_db_duplicate" %in% dups[[1]])
  n <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM analysis")$n)
  expect_identical(n, 1L)
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
  expect_identical(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]]), "ok")
})

test_that("traces of 30 analyses: under 300 ms from a warm cache, under 1.5 s cold (full tests)", {
  skip_unless_full_tests()
  db <- local_test_db()
  ids <- vapply(1:30, function(i) lcqc_db_record(db, fake_lcqc())$analysis_id, numeric(1))
  cache <- withr::local_tempdir()
  cold <- system.time(t1 <- lcqc_db_traces(db, ids, cache_dir = cache))[["elapsed"]]
  warm <- system.time(t2 <- lcqc_db_traces(db, ids, cache_dir = cache))[["elapsed"]]
  expect_identical(t1, t2)
  expect_identical(length(unique(t1$analysis_id)), 30L)
  expect_lt(cold, 1.5)
  expect_lt(warm, 0.3)
})
