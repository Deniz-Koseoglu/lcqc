#R/db_analysis.R: recording analyses (lcqc_db_record), duplicates, relations, the deciding analysis, verdicts,
#invalidation, re-linking, relation corrections, documents and the import of older files.

cnt <- function(db, sql, ...) lcqc_db_read(db, function(con) db_exec_q(con, sql, ...))[[1]]
db_exec_q <- function(con, sql, ...) { p <- list(...); if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql) }
arow <- function(db, id) lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM analysis WHERE analysis_id = ?", params = list(id)))
t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")

test_that("recording writes the analysis, peaks, results, raw files, trace, documents and events in one transaction", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  pdf <- withr::local_tempfile(fileext = ".pdf")
  writeBin(as.raw(c(37, 80, 68, 70, 1:50)), pdf)
  f <- fake_lcqc(serial = "C18-0001", saved_at = t0)
  sm <- .lcqc_read_for_record(f)$summary
  chk <- lcqc_db_record_check(db, f, column = "C18-0001")
  expect_null(chk$duplicate)
  expect_null(chk$suggested_relation)
  expect_equal(chk$method_version$version_id, r$version)
  expect_true(chk$method_match)
  rec <- lcqc_db_record(db, f, column = "C18-0001", method_version = r$version, instrument = "HPLC-1",
                        instrument_source = "metadata", test_mix = r$test_mixes[["ok"]], analyst = "A. Analyst",
                        verdict = "pass", documents = list(list(file = pdf, kind = "test_report", title = "Report")))
  expect_identical(rec$column_status, "passed")
  expect_false(rec$attention)
  expect_match(rec$uid, "^[0-9a-f]{32}$")
  a <- arow(db, rec$analysis_id)
  expect_identical(a$file_sha256, lcqc_sha256(path = f))
  expect_identical(a$saved_at, "2026-12-20T08:00:00.000Z")
  expect_identical(a$method_match, 1L)
  expect_identical(a$instrument_source, "metadata")
  expect_identical(a$verdict_by, "TESTDOM\\tester")
  expect_identical(a$results_status, "current")
  expect_identical(a$origin, "app")
  expect_identical(a$record_sha256, lcqc_sha256(text = lcqc_db_read(db, function(con) lcqc_record_manifest(con, rec$analysis_id))))
  expect_identical(cnt(db, "SELECT COUNT(*) FROM analysis_peak WHERE analysis_id = ?", rec$analysis_id), nrow(sm$peaks))
  expect_identical(cnt(db, "SELECT COUNT(*) FROM analysis_result WHERE analysis_id = ?", rec$analysis_id), nrow(sm$results))
  expect_identical(cnt(db, "SELECT COUNT(*) FROM analysis_raw_file WHERE analysis_id = ?", rec$analysis_id), 1L)
  expect_identical(cnt(db, "SELECT n FROM analysis_trace WHERE analysis_id = ?", rec$analysis_id), as.integer(sm$trace$n))
  expect_identical(cnt(db, "SELECT COUNT(*) FROM archive_file"), 3L)                 #analysis, trace, report
  expect_identical(cnt(db, "SELECT COUNT(*) FROM document WHERE analysis_id = ? AND kind = 'test_report'", rec$analysis_id), 1L)
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT entity, action, to_status FROM event
                                                             WHERE tx_id = (SELECT tx_id FROM event ORDER BY event_id DESC LIMIT 1)"))
  expect_setequal(paste(ev$entity, ev$action), c("document create", "analysis create", "column status"))
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
  #the stored results give back the summary's digest
  expect_identical(lcqc_db_analysis_digest(db, rec$analysis_id),
                   list(settings_sha256 = sm$meta$settings_sha256, results_digest = lcqc_results_digest(sm$peaks, sm$results)))
  #a forced error inside the transaction leaves nothing behind
  n_ev <- cnt(db, "SELECT COUNT(*) FROM event")
  expect_error(lcqc_db_record(db, fake_lcqc(), column = "C18-0002", retest_of = 999, retest_reason = "other"),
               class = "lcqc_db_not_found")
  expect_identical(cnt(db, "SELECT COUNT(*) FROM analysis"), 1L)
  expect_identical(cnt(db, "SELECT COUNT(*) FROM event"), n_ev)
})

test_that("the same file twice is refused; after an invalidation it may be recorded again, without a raw warning", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  f <- fake_lcqc(saved_at = t0)
  a1 <- lcqc_db_record(db, f, column = "C18-0001")
  e <- expect_error(lcqc_db_record(db, f, column = "C18-0001"), class = "lcqc_db_duplicate")
  expect_identical(e$existing$analysis_id, a1$analysis_id)
  expect_identical(e$existing$a_number, sprintf("A-%06d", a1$analysis_id))
  expect_identical(lcqc_db_record_check(db, f, column = "C18-0001")$duplicate$analysis_id, a1$analysis_id)
  lcqc_db_invalidate(db, a1$analysis_id, reason = "wrong column entered")
  chk <- lcqc_db_record_check(db, f, column = "C18-0002")
  expect_null(chk$duplicate)
  expect_identical(chk$invalidated_duplicate$invalid_reason, "wrong column entered")
  expect_identical(nrow(chk$raw_duplicates), 0L)
  a2 <- lcqc_db_record(db, f, column = "C18-0002")                        #no lcqc_db_raw_duplicate
  expect_false(identical(a2$uid, a1$uid))
  expect_identical(a2$sha256, a1$sha256)
  expect_identical(cnt(db, "SELECT COUNT(*) FROM archive_file WHERE kind = 'analysis'"), 1L)
})

test_that("the same raw chromatogram: same column -> re-processing suggested; another column -> a reason is needed", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  raw <- as.raw(1:100)
  a1 <- db_rec(db, "C18-0001", raw = raw, saved_at = t0)
  f2 <- fake_lcqc(raw = raw, saved_at = t0 + 3600)                       #processed again: another .lcqc, same raw file
  chk <- lcqc_db_record_check(db, f2, column = "C18-0001")
  expect_identical(chk$suggested_relation, list(type = "reprocess", of = as.integer(a1$analysis_id)))
  expect_true(chk$raw_duplicates$same_column)
  e <- expect_error(lcqc_db_record(db, f2, column = "C18-0002"), class = "lcqc_db_raw_duplicate")
  expect_identical(e$existing$serial, "C18-0001")
  ok <- lcqc_db_record(db, f2, column = "C18-0002", reasons = list(raw_duplicate = "the vial was labelled wrongly"))
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT reason, detail FROM event WHERE entity = 'analysis'
                                                             AND entity_id = ? AND action = 'create'", params = list(ok$analysis_id)))
  expect_match(ev$reason, "raw_duplicate: the vial was labelled wrongly", fixed = TRUE)
  expect_match(ev$detail, "raw_duplicate_of")
  #a new injection on a column with analyses: retest of the deciding one suggested
  chk3 <- lcqc_db_record_check(db, fake_lcqc(), column = "C18-0001")
  expect_identical(chk3$suggested_relation, list(type = "retest", of = as.integer(a1$analysis_id)))
})

test_that("a re-processing supersedes the analysis it repeats (v_analysis_current)", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  raw <- as.raw(5:90)
  a1 <- db_rec(db, "C18-0001", raw = raw, verdict = "fail", saved_at = t0)
  a2 <- db_rec(db, "C18-0001", raw = raw, verdict = "pass", reprocess_of = a1$analysis_id, saved_at = t0 + 60)
  cur <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT analysis_id FROM v_analysis_current"))$analysis_id
  expect_identical(as.numeric(cur), as.numeric(a2$analysis_id))
  expect_identical(db_status(db, "C18-0001")$status, "passed")
  h <- lcqc_db_analyses(db, serial = "C18-0001")
  expect_identical(h$analysis_id, a2$analysis_id)
  h_all <- lcqc_db_analyses(db, serial = "C18-0001", current_only = FALSE)
  expect_identical(h_all$is_current, c(TRUE, FALSE))
})

test_that("the deciding analysis: relations first, then the time saved; references and imports never override", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  #a test at 10:00 fails, its retest at 11:00 passes; an outbox entry saved at 10:30 arrives last
  a1 <- db_rec(db, "C18-0001", verdict = "fail", saved_at = t0 + 2 * 3600)
  a2 <- db_rec(db, "C18-0001", verdict = "pass", retest_of = a1$analysis_id,
                 retest_reason = "other", saved_at = t0 + 3 * 3600)
  expect_identical(a2$column_status, "passed")
  a3 <- db_rec(db, "C18-0001", verdict = "fail", origin = "outbox", saved_at = t0 + 2.5 * 3600)
  expect_identical(a3$column_status, "passed")
  expect_identical(cnt(db, "SELECT analysis_id FROM v_column_latest WHERE column_id = ?", r$columns[["C18-0001"]]),
                   as.integer(a2$analysis_id))
  #a retest decides over the analysis it repeats, whatever the clock
  b1 <- db_rec(db, "C18-0002", verdict = "pass", saved_at = t0 + 5 * 3600)
  b2 <- db_rec(db, "C18-0002", verdict = "fail", retest_of = b1$analysis_id,
                 retest_reason = "other", saved_at = t0 + 1 * 3600)
  expect_identical(b2$column_status, "failed")
  #a reference analysis never decides
  c1 <- db_rec(db, "C18-0003", verdict = "pass", saved_at = t0)
  c2 <- db_rec(db, "C18-0003", verdict = "fail", purpose = "reference", saved_at = t0 + 3600)
  expect_identical(c2$column_status, "passed")
  #importing an old failed analysis into a passed column leaves it passed
  d1 <- db_rec(db, "C18-0001", verdict = "fail", origin = "import", saved_at = t0 + 9 * 3600)
  expect_identical(d1$column_status, "passed")
  expect_identical(db_status(db, "C18-0001")$status, "passed")
})

test_that("status after verdict changes and invalidations: falls back to the earlier test, then to packed", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  a1 <- db_rec(db, "C18-0001", saved_at = t0)
  expect_identical(a1$column_status, "in_test")
  v <- lcqc_db_set_verdict(db, a1$analysis_id, "pass")
  expect_identical(v$column_status, "passed")
  expect_error(lcqc_db_set_verdict(db, a1$analysis_id, "fail"), class = "lcqc_db_reason_needed")
  e <- expect_error(lcqc_db_set_verdict(db, a1$analysis_id, "fail", reason = "x", row_version = 1),
                    class = "lcqc_db_conflict")
  v <- lcqc_db_set_verdict(db, a1$analysis_id, "fail", reason = "peak 3 out of specification", row_version = v$row_version)
  expect_identical(v$column_status, "failed")
  a2 <- db_rec(db, "C18-0001", verdict = "pass", retest_of = a1$analysis_id,
                 retest_reason = "other", saved_at = t0 + 3600)
  expect_identical(a2$column_status, "passed")
  expect_error(lcqc_db_invalidate(db, a2$analysis_id, reason = ""), class = "lcqc_db_reason_needed")
  iv <- lcqc_db_invalidate(db, a2$analysis_id, reason = "wrong test mix")
  expect_identical(iv$column_status, "failed")                          #back to the analysis it repeated
  iv <- lcqc_db_invalidate(db, a1$analysis_id, reason = "wrong column")
  expect_identical(iv$column_status, "packed")
  expect_error(lcqc_db_invalidate(db, a1$analysis_id, reason = "again"), class = "lcqc_db_rule")
  expect_error(lcqc_db_set_verdict(db, a1$analysis_id, "pass", reason = "x"), class = "lcqc_db_rule")
  #the history of the verdict, with old and new values and the record hash
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT detail, reason FROM event WHERE action = 'verdict' ORDER BY event_id"))
  expect_identical(nrow(ev), 2L)
  d <- jsonlite::fromJSON(ev$detail[2], simplifyVector = FALSE)
  expect_identical(d$verdict, list("pass", "fail"))
  expect_length(d$record_sha256, 2L)
  expect_identical(ev$reason[2], "peak 3 out of specification")
})

test_that("relink and relation corrections need reasons, recompute both columns and the record hash", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  a1 <- db_rec(db, "C18-0001", verdict = "pass", saved_at = t0)
  a2 <- db_rec(db, NULL, verdict = "pass", saved_at = t0 + 60)
  expect_true(is.na(a2$column_status))
  h0 <- arow(db, a2$analysis_id)$record_sha256
  l <- lcqc_db_link(db, a2$analysis_id, "C18-0002")                    #first link: no reason needed
  expect_identical(l$column_status, "passed")
  expect_false(identical(arow(db, a2$analysis_id)$record_sha256, h0))
  expect_error(lcqc_db_link(db, a1$analysis_id, "C18-0002"), class = "lcqc_db_reason_needed")
  l <- lcqc_db_link(db, a1$analysis_id, "C18-0002", reason = "serial typed wrongly")
  expect_identical(db_status(db, "C18-0001")$status, "packed")
  expect_identical(db_status(db, "C18-0002")$status, "passed")
  expect_error(lcqc_db_set_relation(db, a2$analysis_id, retest_of = a1$analysis_id, reason = NULL),
               class = "lcqc_db_reason_needed")
  s <- lcqc_db_set_relation(db, a1$analysis_id, retest_of = a2$analysis_id, reason = "it was the retest")
  expect_identical(arow(db, a1$analysis_id)$retest_of, as.integer(a2$analysis_id))
  expect_identical(cnt(db, "SELECT analysis_id FROM v_column_latest WHERE column_id = ?", r$columns[["C18-0002"]]),
                   as.integer(a1$analysis_id))
  expect_error(lcqc_db_set_relation(db, a1$analysis_id, retest_of = a1$analysis_id, reason = "x"), class = "lcqc_db_rule")
  #scrapped / void columns take no analyses
  lcqc_db_set_status(db, "column", r$columns[["C18-0003"]], "scrapped", reason = "cracked")
  expect_error(lcqc_db_link(db, a2$analysis_id, "C18-0003", reason = "x"), class = "lcqc_db_transition")
  #every record hash matches its manifest (the 'records' check of the database)
  rows <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT analysis_id, record_sha256 FROM analysis"))
  for (i in seq_len(nrow(rows))) {
    expect_identical(rows$record_sha256[i], lcqc_sha256(text = lcqc_db_read(db, function(con) lcqc_record_manifest(con, rows$analysis_id[i]))))
  }
  skip_if_not(exists("lcqc_db_check", mode = "function"))
  res <- lcqc_db_check(db, "full")
  expect_identical(nrow(res$problems[res$problems$severity == "error", ]), 0L)
})

test_that("shipped, scrapped and void columns are refused; a blocked lot and an expired test mix need a reason", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- local_test_db()
  r <- db_registry_fixture(db)
  a1 <- db_rec(db, "C18-0001", verdict = "pass", saved_at = t0)
  sh <- lcqc_db_ship(db, "C18-0001", order_ref = "O-4711")
  expect_true(sh$ok)
  e <- expect_error(db_rec(db, "C18-0001"), class = "lcqc_db_transition")
  expect_identical(e$code, "column_shipped")
  chk <- lcqc_db_record_check(db, fake_lcqc(), column = "C18-0001")
  expect_identical(chk$column_problems, "shipped")
  expect_true(chk$attention_risk)
  #invalidating the release test of a shipped column puts it on the Attention list
  iv <- lcqc_db_invalidate(db, a1$analysis_id, reason = "integration was wrong")
  expect_true(iv$attention)
  expect_identical(db_status(db, "C18-0001")$attention, "release_basis_changed")
  lcqc_db_set_status(db, "column", r$columns[["C18-0002"]], "scrapped", reason = "cracked")
  e <- expect_error(db_rec(db, "C18-0002"), class = "lcqc_db_transition")
  expect_identical(e$code, "column_closed")
  lcqc_db_set_status(db, "lot", r$lots[["A"]], "blocked", reason = "media complaint")
  e <- expect_error(db_rec(db, "C18-0003"), class = "lcqc_db_reason_needed")
  expect_identical(e$code, "blocked_lot")
  expect_identical(lcqc_db_record_check(db, fake_lcqc(), column = "C18-0004")$lot_problems, "parent_blocked")
  ok <- db_rec(db, "C18-0003", reasons = list(blocked_lot = "test for the investigation"))
  expect_identical(ok$column_status, "in_test")
  e <- expect_error(db_rec(db, "HIL-0001", test_mix = r$test_mixes[["expired"]]), class = "lcqc_db_reason_needed")
  expect_identical(e$code, "test_mix_expired")
  expect_identical(db_rec(db, "HIL-0001", test_mix = r$test_mixes[["expired"]],
                          reasons = list(test_mix_expired = "only one available"))$column_status, "in_test")
})

test_that("a column can be created in the same transaction as its first analysis", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  rec <- lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "C18-0099", product = "P-150", lot = "L-A",
                                                           packed_on = as.Date("2026-12-20")), verdict = "pass")
  expect_identical(rec$column_status, "passed")
  expect_identical(db_status(db, "c18-0099")$status, character())          #stored as typed
  expect_identical(db_status(db, "C18-0099")$status, "passed")
  e <- expect_error(lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "c18-0099", product = "P-150")),
                    class = "lcqc_db_duplicate")
  expect_identical(cnt(db, "SELECT COUNT(*) FROM lc_column WHERE serial_key = ?", "c18-0099"), 1L)
})

test_that("documents are filed with their links", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  a1 <- db_rec(db, "C18-0001", verdict = "pass", saved_at = t0)
  a2 <- db_rec(db, "C18-0002", verdict = "pass", saved_at = t0)
  coa <- withr::local_tempfile(fileext = ".pdf")
  writeBin(as.raw(c(37, 80, 68, 70, 9:60)), coa)
  did <- lcqc_db_add_document(db, coa, "lot_coa", lot = "L-A", title = "CoA L-A",
                              links = data.frame(entity = c("column", "column", "analysis"),
                                                 entity_id = c(r$columns[["C18-0001"]], r$columns[["C18-0002"]], a2$analysis_id),
                                                 role = c("subject", "subject", "reference")))
  expect_identical(cnt(db, "SELECT COUNT(*) FROM document_link WHERE document_id = ?", did), 3L)
  expect_identical(cnt(db, "SELECT lot_id FROM document WHERE document_id = ?", did), as.integer(r$lots[["A"]]))
  expect_error(lcqc_db_add_document(db, coa, "lot_coa"), "subject")
  expect_error(lcqc_db_add_document(db, coa, "lot_coa", lot = "L-A", links = data.frame(entity = "planet", entity_id = 1)), "unknown")
})

test_that("older analysis files are imported: linked by their serial, unlinked when unknown, outdated before 1.2.0", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  a_pass <- db_rec(db, "C18-0001", verdict = "pass", saved_at = t0 + 86400)
  dir <- withr::local_tempdir()
  f1 <- fake_lcqc(serial = "C18-0001", bundle = FALSE, version = "1.2.0", saved_at = t0, file = file.path(dir, "a.lcqc"))
  f2 <- fake_lcqc(bundle = FALSE, version = "1.2.0", saved_at = t0, file = file.path(dir, "run_C18-0002_x.lcqc"))
  f3 <- fake_lcqc(bundle = FALSE, version = "1.1.1", saved_at = t0, file = file.path(dir, "old ZZZ-1.lcqc"))
  f4 <- file.path(dir, "broken.lcqc")
  writeLines("not an analysis", f4)
  dry <- lcqc_db_import_analyses(db, dir)
  expect_identical(nrow(dry), 4L)
  expect_identical(cnt(db, "SELECT COUNT(*) FROM analysis"), 1L)              #nothing written by a dry run
  rownames(dry) <- basename(dry$file)
  expect_identical(dry["a.lcqc", "serial"], "C18-0001")
  expect_identical(dry["a.lcqc", "source"], "registry")
  expect_identical(dry["run_C18-0002_x.lcqc", "serial"], "C18-0002")
  expect_identical(dry["run_C18-0002_x.lcqc", "how"], "token")
  expect_true(is.na(dry["old ZZZ-1.lcqc", "serial"]))
  expect_identical(dry["old ZZZ-1.lcqc", "results_status"], "outdated")
  expect_identical(dry["broken.lcqc", "state"], "not_lcqc")
  verdicts <- ifelse(basename(dry$file) == "run_C18-0002_x.lcqc", "fail", NA)
  out <- lcqc_db_import_analyses(db, dir, verdicts = verdicts, dry_run = FALSE)
  rownames(out) <- basename(out$file)
  expect_identical(sum(out$state == "imported"), 3L)
  ids <- out$analysis_id[out$state == "imported"]
  a <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, paste0("SELECT analysis_id, origin, column_id, results_status
                                                                    FROM analysis WHERE analysis_id IN (", paste(ids, collapse = ","), ")")))
  expect_true(all(a$origin == "import"))
  old <- a[a$analysis_id == out["old ZZZ-1.lcqc", "analysis_id"], ]
  expect_true(is.na(old$column_id))
  expect_identical(old$results_status, "outdated")
  expect_identical(cnt(db, "SELECT COUNT(*) FROM analysis_result WHERE analysis_id = ?", old$analysis_id), 0L)
  expect_identical(db_status(db, "C18-0001")$status, "passed")                #imports never override
  expect_identical(nrow(lcqc_db_analyses(db, unlinked = TRUE)), 1L)
  expect_identical(cnt(db, "SELECT COUNT(*) FROM event WHERE entity = 'database' AND action = 'import'"), 1L)
  again <- lcqc_db_import_analyses(db, dir)
  expect_identical(sort(unique(again$state)), c("duplicate", "not_lcqc"))
})

test_that("a relation to an analysis of another column recomputes that column; a shipped one is refused", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- local_test_db()
  r <- db_registry_fixture(db)
  dec <- function(s) cnt(db, "SELECT analysis_id FROM v_column_latest WHERE column_id = ?", r$columns[[s]])
  #a re-processing of a shipped column's release test, saved unlinked, is refused (mark it returned first)
  a1 <- db_rec(db, "C18-0001", verdict = "pass", saved_at = t0)
  expect_true(lcqc_db_ship(db, "C18-0001", order_ref = "O-1")$ok)
  e <- expect_error(db_rec(db, NULL, verdict = "fail", reprocess_of = a1$analysis_id, saved_at = t0 + 60),
                    class = "lcqc_db_transition")
  expect_identical(e$code, "column_shipped")
  expect_identical(dec("C18-0001"), as.integer(a1$analysis_id))
  expect_identical(db_status(db, "C18-0001")$status, "shipped")
  #a retest recorded on another column takes the deciding analysis away from the first column: it is recomputed
  a2 <- db_rec(db, "C18-0002", verdict = "pass", saved_at = t0)
  db_rec(db, "C18-0003", verdict = "fail", retest_of = a2$analysis_id,
                 retest_reason = "other", saved_at = t0 + 60)
  expect_true(is.na(dec("C18-0002")))
  expect_identical(db_status(db, "C18-0002")$status, "packed")
  #a relation correction pointing to another column's analysis recomputes that column too, and its removal again
  a5 <- db_rec(db, "C18-0005", verdict = "pass", saved_at = t0)
  x <- db_rec(db, NULL, verdict = "fail", saved_at = t0 + 60)
  lcqc_db_set_relation(db, x$analysis_id, reprocess_of = a5$analysis_id, reason = "it was a re-processing")
  expect_identical(db_status(db, "C18-0005")$status, "packed")
  lcqc_db_set_relation(db, x$analysis_id, reason = "it was not")
  expect_identical(db_status(db, "C18-0005")$status, "passed")
  #invalidating the re-processing gives the original back to its column
  lcqc_db_set_relation(db, x$analysis_id, reprocess_of = a5$analysis_id, reason = "it was a re-processing")
  expect_identical(db_status(db, "C18-0005")$status, "packed")
  lcqc_db_invalidate(db, x$analysis_id, reason = "wrong file")
  expect_identical(db_status(db, "C18-0005")$status, "passed")
  #a relation change that takes the release basis of a shipped column puts it on the Attention list
  a4 <- db_rec(db, "C18-0004", verdict = "pass", saved_at = t0)
  expect_true(lcqc_db_ship(db, "C18-0004", order_ref = "O-2")$ok)
  y <- db_rec(db, NULL, verdict = "fail", saved_at = t0 + 60)
  s <- lcqc_db_set_relation(db, y$analysis_id, retest_of = a4$analysis_id, reason = "it repeated A4")
  expect_true(s$attention)
  expect_identical(db_status(db, "C18-0004")$attention, "release_basis_changed")
})

test_that("a new column from the Save dialog is checked against its line's serial pattern", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  ln <- lcqc_db_line_save(db, list(name = "Strict", serial_pattern = "S-####", pattern_policy = "refuse"))
  p <- lcqc_db_product_save(db, list(part_number = "S-1", name = "Strict 1", line = ln))
  chk <- lcqc_db_record_check(db, fake_lcqc(), new_column = list(serial = "S-9", product = p))
  expect_false(chk$serial_pattern$ok)
  expect_identical(chk$serial_pattern$policy, "refuse")
  e <- expect_error(lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "S-9", product = p)),
                    class = "lcqc_db_pattern")
  expect_identical(e$policy, "refuse")
  expect_error(lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "S-9", product = p, pattern_ok = FALSE)),
               class = "lcqc_db_pattern")
  expect_identical(cnt(db, "SELECT COUNT(*) FROM lc_column WHERE serial = 'S-9'"), 0L)
  expect_true(lcqc_db_record_check(db, fake_lcqc(), new_column = list(serial = "S-0009", product = p))$serial_pattern$ok)
  lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "S-0009", product = p))
  expect_identical(cnt(db, "SELECT pattern_ok FROM lc_column WHERE serial = 'S-0009'"), 1L)
  #'warn': refused until confirmed, then stored as a mismatch
  e <- expect_error(lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "X-1", product = "P-150")),
                    class = "lcqc_db_pattern")
  expect_identical(e$policy, "warn")
  lcqc_db_record(db, fake_lcqc(), new_column = list(serial = "X-1", product = "P-150", accept_pattern = TRUE))
  expect_identical(cnt(db, "SELECT pattern_ok FROM lc_column WHERE serial = 'X-1'"), 0L)
})

test_that("older analyses can be imported for a shipped column, without an attention flag", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("serial,part_number,lot,status,order_ref,shipped_on", "C18-0900,P-150,L-A,shipped,ORD-OLD,2025-05-01"),
             csv)
  lcqc_db_import(db, csv, what = "columns", dry_run = FALSE)
  expect_identical(db_status(db, "C18-0900")$status, "shipped")
  old <- fake_lcqc(saved_at = as.POSIXct("2025-04-30 10:00:00", tz = "UTC"), version = "1.2.0", bundle = FALSE)
  out <- lcqc_db_import_analyses(db, old, serials = "C18-0900", verdicts = "fail", dry_run = FALSE)
  expect_identical(out$state, "imported")
  st <- db_status(db, "C18-0900")
  expect_identical(st$status, "shipped")
  expect_true(is.na(st$attention))
  #a new test from the app is still refused
  expect_error(db_rec(db, "C18-0900"), class = "lcqc_db_transition")
})

test_that("a file left in the unused data-source slot is not a raw duplicate", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  x <- as.raw(sample(0:255, 64, TRUE))
  y <- as.raw(sample(0:255, 64, TRUE))
  write_lcqc <- function(content) {
    f <- tempfile(fileext = ".lcqc")
    header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.3.0", r_version = R.version.string,
                   saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC")
    lcqc_analysis_file_write(list(header = header, content = content), f)
    f
  }
  lcqc_db_record(db, write_lcqc(fake_content(raw = x, file_name = "C18-0001.csv")), column = "C18-0001")
  #the instrument file y is in use; the CSV x stays in the CSV slot
  c2 <- fake_content(raw = x, file_name = "C18-0001.csv")
  c2$state[["infile.files"]]$shim <- list(name = "C18-0002.txt", type = "text/plain", src = "upload", bytes = y,
                                           md5 = .lcqc_md5_raw(y))
  c2$inputs[["infile-dataSource"]] <- "Shimadzu TXT"
  c2$settings$dimp$dataSource <- list(selected = "Shimadzu TXT")
  rf <- lcqc_results_bundle_legacy(c2)$raw_files
  expect_identical(rf$role[rf$file_name == "C18-0001.csv"], "other")
  f2 <- write_lcqc(c2)
  expect_identical(nrow(lcqc_db_record_check(db, f2, column = "C18-0002")$raw_duplicates), 0L)
  rec <- lcqc_db_record(db, f2, column = "C18-0002")
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT detail FROM event WHERE entity = 'analysis'
                                                             AND action = 'create' AND entity_id = ?",
                                                       params = list(rec$analysis_id)))
  expect_null(jsonlite::fromJSON(ev$detail)$raw_duplicate_of)
  #the same instrument file as the chromatogram of another column is still a raw duplicate
  c3 <- fake_content(raw = y, file_name = "again.csv")
  expect_error(lcqc_db_record(db, write_lcqc(c3), column = "C18-0003"), class = "lcqc_db_raw_duplicate")
})

test_that("history and instrument trace dates are local days", {
  withr::local_timezone("Europe/Istanbul")
  db <- local_test_db()
  r <- db_registry_fixture(db)
  #saved at 01:30 local on 21 December = 22:30 UTC on 20 December
  late <- as.POSIXct("2026-12-21 01:30:00", tz = "Europe/Istanbul")
  a <- db_rec(db, "C18-0002", instrument = "HPLC-2", saved_at = late)
  b <- db_rec(db, "C18-0004", instrument = "HPLC-2", saved_at = as.POSIXct("2026-12-21 23:30:00", tz = "Europe/Istanbul"))
  db_rec(db, "C18-0005", instrument = "HPLC-2", saved_at = as.POSIXct("2026-12-22 00:30:00", tz = "Europe/Istanbul"))
  expect_setequal(lcqc_db_analyses(db, from = "2026-12-21", to = "2026-12-21")$analysis_id,
                  c(a$analysis_id, b$analysis_id))
  expect_setequal(lcqc_db_trace(db, instrument = "HPLC-2", from = "2026-12-21", to = "2026-12-21")$columns$serial,
                  c("C18-0002", "C18-0004"))
  expect_length(lcqc_db_analyses(db, from = "2026-12-20", to = "2026-12-20")$analysis_id, 0L)
})

test_that("a repacked column stays packed until it is tested again", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  a1 <- db_rec(db, "C18-0002", verdict = "fail", saved_at = t0)
  expect_identical(a1$column_status, "failed")
  lcqc_db_repack(db, "C18-0002", reason = "repacked")
  expect_identical(db_status(db, "C18-0002")$status, "packed")
  #a reference analysis and a verdict change of the old test decide nothing
  db_rec(db, "C18-0002", verdict = "fail", purpose = "reference", saved_at = t0 + 60)
  expect_identical(db_status(db, "C18-0002")$status, "packed")
  lcqc_db_set_verdict(db, a1$analysis_id, "pass", reason = "re-evaluated")
  expect_identical(db_status(db, "C18-0002")$status, "packed")
  #a new test decides; invalidating it goes back to packed, not to the test before the repack
  a2 <- db_rec(db, "C18-0002", verdict = "pass", saved_at = t0 + 120)
  expect_identical(a2$column_status, "passed")
  expect_identical(lcqc_db_invalidate(db, a2$analysis_id, reason = "wrong mix")$column_status, "packed")
})

#Phase 3, Q10 (decided 2026-12-23): choosing an instrument is optional; qualification is optional and off.
test_that("instrument optional (Q10): no instrument needed; the only one offered; qualification and mismatch rules", {
  db <- local_test_db()
  #no instrument registered: nothing is offered, and saving needs none
  expect_null(lcqc_db_default_instrument(db))
  r <- db_registry_fixture(db)
  expect_null(lcqc_db_default_instrument(db))                    #two registered: the user chooses (or not)
  lcqc_db_set_status(db, "instrument", r$instruments[2], "retired", reason = "sold")
  d <- lcqc_db_default_instrument(db)
  expect_identical(d$name, "HPLC-1")
  rec <- db_rec(db, "C18-0001")
  expect_true(is.na(arow(db, rec$analysis_id)$instrument_id))
  f <- fake_lcqc()
  expect_identical(lcqc_db_record_check(db, f, column = "C18-0002")$instrument_default$name, "HPLC-1")
  lcqc_db_read(db, function(con) {
    i1 <- r$instruments[1]
    #qualification: not checked unless meta.require_qualification = 1, and only for a chosen instrument
    expect_null(.lcqc_instrument_qualification(con, i1, "2027-01-01"))
    expect_null(.lcqc_instrument_qualification(con, NA, "2027-01-01"))
    #mismatch: only with an instrument chosen that has a match text, and a file naming an instrument
    expect_false(.lcqc_instrument_mismatch(con, NA, "Nexera X2"))
    expect_false(.lcqc_instrument_mismatch(con, r$instruments[2], "Nexera X2"))     #no match text
    expect_false(.lcqc_instrument_mismatch(con, i1, NA))
    expect_false(.lcqc_instrument_mismatch(con, i1, "my hplc system"))
    expect_true(.lcqc_instrument_mismatch(con, i1, "Nexera X2"))
  })
  lcqc_db_write(db, function(con, ctx) .lcqc_db_meta_set(con, "require_qualification", "1"))
  lcqc_db_register_save(db, "instrument", list(qualified_until = "2027-06-30"), id = r$instruments[1])
  lcqc_db_read(db, function(con) {
    expect_identical(.lcqc_instrument_qualification(con, r$instruments[2], "2027-01-01")$code, "instrument_unqualified")
    expect_null(.lcqc_instrument_qualification(con, r$instruments[1], "2027-06-30"))
    expect_identical(.lcqc_instrument_qualification(con, r$instruments[1], as.Date("2027-07-01"))$code,
                     "instrument_qualification_expired")
    expect_null(.lcqc_instrument_qualification(con, NA, "2027-07-01"))
  })
})

test_that("the record check takes the method version given (the one armed in the app), else the product's approved one", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_product_save(db, list(default_method = fm$method), id = r$products[["P150"]], reason = "test mix method")
  #a newer approved version whose specification fails the test mix (at most 3 peaks): the product's default now
  v2 <- fake_version_from(db, fm, drop = c("N_USP", "Tf", "n_peaks"),
                          specs = data.frame(metric = "n_peaks", scope = "column", peak = NA, peak2 = NA, lower = NA,
                                             upper = 3, lower_incl = 1L, upper_incl = 1L, decimals = 0L,
                                             severity = "release"))
  expect_identical(lcqc_db_method_definition(db, fm$version)$version$status, "retired")
  f <- fake_lcqc()
  sm <- .lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary()
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  rv <- list(bp = 150)
  #no version given: the approved version of the default method
  d <- lcqc_db_record_check(db, f, column = "C18-0001", summary = sm, run_values = rv)
  expect_identical(as.numeric(d$method_version$version_id), as.numeric(v2))
  expect_identical(d$evaluation$version_id, .lcqc_id(v2))
  expect_identical(d$evaluation$auto_verdict, "fail")
  #the armed (here retired) version, by id and by uid: checked and evaluated against it
  a <- lcqc_db_record_check(db, f, column = "C18-0001", summary = sm, run_values = rv, method_version = fm$version)
  expect_identical(as.numeric(a$method_version$version_id), as.numeric(fm$version))
  expect_identical(a$method_version$name, "Test mix method")
  expect_identical(a$evaluation$version_id, .lcqc_id(fm$version))
  expect_identical(a$evaluation$auto_verdict, "pass")
  expect_false(is.na(a$method_match))
  uid <- lcqc_db_method_definition(db, fm$version)$version$uid
  expect_identical(lcqc_db_record_check(db, f, column = "C18-0001", summary = sm, run_values = rv,
                                        method_version = uid)$evaluation$auto_verdict, "pass")
  #without a column: the method part only with a version given
  n0 <- lcqc_db_record_check(db, f, summary = sm, run_values = rv)
  expect_null(n0$method_version)
  expect_null(n0$evaluation)
  n1 <- lcqc_db_record_check(db, f, summary = sm, run_values = rv, method_version = fm$version)
  expect_identical(n1$evaluation$auto_verdict, "pass")
  expect_identical(n1$column_problems, character())
  expect_null(n1$suggested_relation)
  #a draft is reported and matched, not evaluated (as lcqc_db_record())
  v3 <- fake_version_from(db, fm, approve = FALSE)
  dr <- lcqc_db_record_check(db, f, column = "C18-0001", summary = sm, run_values = rv, method_version = v3)
  expect_identical(as.numeric(dr$method_version$version_id), as.numeric(v3))
  expect_null(dr$evaluation)
  expect_error(lcqc_db_record_check(db, f, column = "C18-0001", summary = sm, method_version = 9999),
               class = "lcqc_db_not_found")
  #the record step stores what the check showed for the same version
  rec <- lcqc_db_record(db, f, column = "C18-0001", summary = sm, run_values = rv, method_version = fm$version)
  expect_identical(rec$auto_verdict, a$evaluation$auto_verdict)
  expect_identical(arow(db, rec$analysis_id)$method_version_id, as.integer(fm$version))
})

test_that("tab 9's specification texts filled from a version with named peaks: recorded as the method (decided 2026-12-25)", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_product_save(db, list(default_method = fm$method), id = r$products[["P150"]], reason = "test mix method")
  rv <- list(bp = 150)
  #the arming filled the specification texts and the peak numbers; one text was then changed by hand
  s <- fake_settings()
  s$rpr$spec_USP <- ">= 12 000 (naphthalene)"
  s$rpr$spec_Tf <- "typed by hand"
  s$rpr$peak_indices <- "1,2,4,5"
  s$rpr$pnms <- "uracil; toluene; naphthalene; biphenyl"
  f <- fake_lcqc_settings(s)
  sm <- .lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary()
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  chk <- lcqc_db_record_check(db, f, column = "C18-0001", summary = sm, run_values = rv, method_version = fm$version)
  expect_true(chk$method_match)
  expect_identical(chk$evaluation$auto_verdict, "pass")
  rec <- lcqc_db_record(db, f, column = "C18-0001", summary = sm, run_values = rv, method_version = fm$version,
                        verdict = "pass")
  a <- arow(db, rec$analysis_id)
  expect_identical(a$method_match, 1L)
  #no deviation: the certificate's method match of the analysis against its version is 1
  expect_identical(lcqc_db_read(db, function(con) .lcqc_cert_method_match(con, a, fm$version)), 1L)
  #a certificate naming another version with named peaks whose settings differ only in a specification text: the
  #same method, no deviation; a version with another setting: a deviation
  s2 <- fake_settings()
  s2$rpr$spec_USP <- ">= 15 000 (naphthalene)"
  v2 <- lcqc_db_method_version_new(db, fm$method, s2, change_note = "spec text", copy_from = fm$version)
  expect_identical(lcqc_db_read(db, function(con) .lcqc_cert_method_match(con, a, v2)), 1L)
  s3 <- fake_settings()
  s3$another_setting <- 42
  v3 <- lcqc_db_method_version_new(db, fm$method, s3, change_note = "other setting", copy_from = fm$version)
  expect_identical(lcqc_db_read(db, function(con) .lcqc_cert_method_match(con, a, v3)), 0L)
  #a version without named peaks (r$version) counts the texts, as LCQC 1.3.0 did: only the texts differ -> 0
  s0 <- fake_settings()
  s0$rpr$spec_USP <- ">= 12 000"
  expect_false(lcqc_db_record_check(db, fake_lcqc_settings(s0), column = "C18-0002", method_version = r$version)$method_match)
  expect_true(lcqc_db_record_check(db, fake_lcqc_settings(fake_settings()), column = "C18-0002",
                                   method_version = r$version)$method_match)
})
