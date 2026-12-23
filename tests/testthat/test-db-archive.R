#R/db_archive.R: the content-addressed archive (put, get, integrity, duplicates, orphans) and the trace cache.

archive_rows <- function(db) lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM archive_file ORDER BY rel_path"))
writable <- function(p) { Sys.chmod(p, "0666"); p }

test_that("put and get round trip: named by SHA-256, read-only, no partial copies left, verified copy returned", {
  db <- local_test_db()
  src <- withr::local_tempfile(fileext = ".pdf")
  writeBin(as.raw(c(37, 80, 68, 70, sample(0:255, 5000, replace = TRUE))), src)
  sha <- lcqc_sha256(path = src)
  p <- lcqc_archive_put(db, src, "document", original_name = "Report 1.pdf")
  expect_identical(p$sha256, sha)
  expect_identical(p$rel_path, paste0("documents/", substr(sha, 1, 2), "/", sha, ".pdf"))
  expect_identical(p$size, file.size(src))
  expect_false(p$existed)
  dest <- file.path(db$archive, p$rel_path)
  expect_true(file.exists(dest))
  expect_identical(unname(file.access(dest, 2)), -1L)                       #read-only
  expect_length(list.files(file.path(db$archive, "tmp")), 0L)                #the .part copy was renamed into place
  #the archive file is registered by the write transaction that uses it (here by hand)
  lcqc_db_write(db, function(con, ctx) .lcqc_archive_row(con, ctx, p))
  got <- lcqc_archive_get(db, sha)
  expect_identical(tools::file_ext(got), "pdf")
  expect_identical(readBin(got, "raw", 1e5), readBin(src, "raw", 1e5))
  out <- withr::local_tempfile(fileext = ".bin")
  expect_identical(lcqc_archive_get(db, sha, dest = out), out)
  #kinds and their folders and extensions
  f2 <- fake_lcqc()
  p2 <- lcqc_archive_put(db, f2, "analysis")
  expect_match(p2$rel_path, "^analyses/[0-9a-f]{2}/[0-9a-f]{64}\\.lcqc$")
  expect_match(.lcqc_archive_rel("trace", sha, ".trace"), "^traces/")
  expect_identical(.lcqc_archive_ext("import", "Columns 2026.XLSX"), ".xlsx")
  expect_identical(.lcqc_archive_ext("document", "noext"), "")
  expect_error(lcqc_archive_get(db, strrep("0", 64)), class = "lcqc_db_not_found")
  expect_error(lcqc_archive_get(db, "abc"), "SHA-256")
  expect_error(lcqc_archive_put(db, file.path(tempdir(), "no-such-file.pdf"), "document"), "not found")
})

test_that("the same content twice is stored once; a different file under the same name is refused", {
  db <- local_test_db()
  f <- fake_lcqc()
  p1 <- lcqc_archive_put(db, f, "analysis")
  copy <- withr::local_tempfile(fileext = ".lcqc")
  file.copy(f, copy)
  p2 <- lcqc_archive_put(db, copy, "analysis", original_name = "other name.lcqc")
  expect_true(p2$existed)
  expect_identical(p2$rel_path, p1$rel_path)
  expect_length(list.files(file.path(db$archive, "analyses"), recursive = TRUE), 1L)
  #someone altered the archived file: putting the original again must not overwrite it, and must say so
  dest <- writable(file.path(db$archive, p1$rel_path))
  writeBin(as.raw(1:10), dest)
  expect_error(lcqc_archive_put(db, f, "analysis"), class = "lcqc_archive_mismatch")
  expect_identical(readBin(dest, "raw", 100), as.raw(1:10))
})

test_that("a tampered archive file is refused on open and an event is written; a deleted file is reported missing", {
  db <- local_test_db()
  rec <- lcqc_db_record(db, fake_lcqc())
  path <- writable(file.path(db$archive, archive_rows(db)$rel_path[archive_rows(db)$kind == "analysis"]))
  con <- file(path, "r+b")
  seek(con, 100, rw = "write")
  writeBin(as.raw(0), con)
  close(con)
  e <- expect_error(lcqc_db_analysis_file(db, rec$analysis_id), class = "lcqc_archive_mismatch")
  expect_identical(e$expected, rec$sha256)
  expect_false(identical(e$found, rec$sha256))
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE action = 'archive_issue'"))
  expect_identical(nrow(ev), 1L)
  expect_match(ev$detail, rec$sha256)
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
  unlink(path)
  expect_error(lcqc_db_analysis_file(db, rec$analysis_id), class = "lcqc_archive_missing")
  #the check lists both kinds of problem
  chk <- .lcqc_db_check_archive(db, "quick")
  expect_true(any(chk$detail == "file missing"))
})

test_that("a crash between the copy and the transaction leaves no row; the orphan is listed and can be recorded", {
  db <- local_test_db()
  f <- fake_lcqc()
  p <- lcqc_archive_put(db, f, "analysis")
  expect_error(lcqc_db_write(db, function(con, ctx) {
    .lcqc_archive_row(con, ctx, p)
    stop("power cut")
  }), "power cut")
  expect_identical(nrow(archive_rows(db)), 0L)
  chk <- .lcqc_db_check_archive(db, "full")
  expect_identical(chk$object[chk$severity == "warning"], p$rel_path)
  expect_match(chk$detail[chk$severity == "warning"], "orphan")
  #adopt it: recording the same file reuses the archived copy
  rec <- lcqc_db_record(db, f)
  expect_identical(rec$sha256, p$sha256)
  chk <- .lcqc_db_check_archive(db, "full")
  expect_identical(nrow(chk), 0L)
  #a stale partial copy (over a day old) is deleted by the full check; a fresh one is kept
  old <- file.path(db$archive, "tmp", paste0(substr(p$sha256, 1, 16), "-123.part"))
  new <- file.path(db$archive, "tmp", paste0(substr(p$sha256, 1, 16), "-456.part"))
  writeBin(as.raw(1:3), old); writeBin(as.raw(1:3), new)
  Sys.setFileTime(old, Sys.time() - 3 * 86400)
  chk <- .lcqc_db_check_archive(db, "full")
  expect_false(file.exists(old))
  expect_true(file.exists(new))
  expect_identical(chk$severity, "info")
  expect_identical(nchar(basename(new)), 25L)                               #short temporary names
})

test_that("the full check finds a changed archive file; the quick check only looks at files added since the last check", {
  db <- local_test_db()
  rec <- lcqc_db_record(db, fake_lcqc())
  rows <- archive_rows(db)
  expect_identical(sort(rows$kind), c("analysis", "trace"))
  expect_identical(nrow(.lcqc_db_check_archive(db, "full")), 0L)
  tr <- writable(file.path(db$archive, rows$rel_path[rows$kind == "trace"]))
  writeBin(c(readBin(tr, "raw", 1e6), as.raw(0)), tr)
  chk <- .lcqc_db_check_archive(db, "full")
  expect_identical(chk$object, rows$rel_path[rows$kind == "trace"])
  expect_match(chk$detail, "content changed")
  expect_identical(nrow(.lcqc_db_check_archive(db, "quick")), 0L)            #quick: only existence
  #registered in the check framework of WP1
  skip_if_not(exists("lcqc_db_check", mode = "function"), "lcqc_db_check() not available")
  res <- lcqc_db_check(db, "full")
  expect_true(any(res$problems$check == "archive"))
  file.rename(db$archive, paste0(db$archive, "-gone"))
  expect_match(.lcqc_db_check_archive(db, "quick")$detail, "archive folder is missing")
})

test_that("traces come from the cache after the first read; a tampered cache file is fetched again", {
  db <- local_test_db()
  rec <- lcqc_db_record(db, fake_lcqc())
  cache <- withr::local_tempdir()
  t1 <- lcqc_db_traces(db, rec$analysis_id, cache_dir = cache)
  expect_gt(nrow(t1), 100L)
  expect_identical(unique(t1$analysis_id), rec$analysis_id)
  rows <- archive_rows(db)
  sha <- rows$sha256[rows$kind == "trace"]
  cf <- file.path(cache, paste0(sha, ".trace"))
  expect_true(file.exists(cf))
  #the archive copy goes away: the cache still serves it
  arch <- file.path(db$archive, rows$rel_path[rows$kind == "trace"])
  keep <- withr::local_tempfile()
  file.copy(arch, keep)
  unlink(writable(arch))
  expect_identical(lcqc_db_traces(db, rec$analysis_id, cache_dir = cache), t1)
  #a tampered cache file is not used: fetched again from the archive (back in place)
  file.copy(keep, arch)
  writeBin(as.raw(1:20), writable(cf))
  t3 <- lcqc_db_traces(db, rec$analysis_id, cache_dir = cache)
  expect_identical(t3, t1)
  expect_identical(lcqc_sha256(path = cf), sha)
  #a missing trace (archive and cache) is reported, not fatal
  unlink(writable(arch)); unlink(cf)
  t4 <- lcqc_db_traces(db, c(rec$analysis_id, 999), cache_dir = cache)
  expect_identical(nrow(t4), 0L)
  expect_setequal(attr(t4, "problems")$analysis_id, c(rec$analysis_id, 999))
})

test_that("the deep check re-extracts every summary, finds a changed result and rebuilds a missing trace file", {
  db <- local_test_db()
  a1 <- lcqc_db_record(db, fake_lcqc())
  a2 <- lcqc_db_record(db, fake_lcqc(version = "1.1.1"))
  expect_identical(nrow(.lcqc_db_check_summaries(db, "full")), 0L)          #deep only
  expect_identical(nrow(.lcqc_db_check_summaries(db, "deep")), 0L)
  #a trace file lost from the archive is written again, under its recorded hash
  rows <- archive_rows(db)
  tr <- rows$rel_path[rows$kind == "trace"][1]
  unlink(writable(file.path(db$archive, tr)))
  chk <- .lcqc_db_check_summaries(db, "deep")
  expect_identical(chk$severity, "info")
  expect_match(chk$detail, "rebuilt")
  expect_true(file.exists(file.path(db$archive, tr)))
  expect_identical(nrow(.lcqc_db_check_archive(db, "full")), 0L)
  #a stored result changed by another tool (the append-only trigger dropped) is found
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER analysis_result_no_update")
  DBI::dbExecute(con, "UPDATE analysis_result SET value = value + 1 WHERE analysis_id = ? AND metric = 'N_USP' AND peak_no = 5",
                 params = list(a1$analysis_id))
  DBI::dbDisconnect(con)
  chk <- .lcqc_db_check_summaries(db, "deep")
  expect_identical(chk$object, sprintf("A-%06d", a1$analysis_id))
  expect_identical(chk$severity, "error")
  skip_if_not(exists("lcqc_db_check", mode = "function"))
  res <- lcqc_db_check(db, "deep")
  expect_true(any(res$problems$check == "summaries" & res$problems$severity == "error"))
})

test_that("WP0: the deep check lists analyses of a later file format in one note instead of reporting them unreadable", {
  db <- local_test_db()
  a1 <- lcqc_db_record(db, fake_lcqc())
  a2 <- lcqc_db_record(db, fake_lcqc(version = "1.1.1"))
  #an LCQC that reads only an older format (mocked): both analyses are of a later format, by their database row
  local({
    local_mocked_bindings(LCQC_ANALYSIS_FORMAT_VERSION = 0L)
    chk <- .lcqc_db_check_summaries(db, "deep")
    expect_identical(chk$severity, "info")
    expect_identical(chk$object, "2 analyses")
    expect_match(chk$detail, .lcqc_db_newer_records, fixed = TRUE)
    expect_match(chk$detail, sprintf("A-%06d", a2$analysis_id), fixed = TRUE)
  })
  #the file itself says so (lcqc_analysis_newer): the same note, not an error
  local({
    local_mocked_bindings(.lcqc_read_for_record = function(...) .lcqc_abort("lcqc_analysis_newer", "later format"))
    chk <- .lcqc_db_check_summaries(db, "deep")
    expect_identical(c(chk$severity, chk$object), c("info", "2 analyses"))
    res <- lcqc_db_check(db, "deep")
    expect_identical(res$summary$status[res$summary$check == "summaries"], "ok")
  })
})
