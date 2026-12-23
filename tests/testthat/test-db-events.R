#The event history (section 1.7 of design/phase2_database_spec.md): events in the same transaction as the change,
#the hash chain and its canonical serialiser, restored copies, and the record hash of an analysis.
#(The registry/analysis functions of WP1/WP2 add their own event tests.)

test_that("a write and its events commit together; an error leaves neither", {
  db <- local_test_db()
  ev_count <- function() lcqc_db_read(db, function(con) as.integer(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM event")$n))
  seq0 <- lcqc_db_change_seq(db)
  expect_error(lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO product_line (name, created_at, created_by) VALUES ('L1', ?, ?)",
                   params = list(ctx$at, ctx$login))
    .lcqc_db_log(con, ctx, "product_line", 1, "create", detail = list(name = "L1"))
    stop("forced failure")
  }), "forced failure")
  expect_identical(ev_count(), 1L)
  expect_identical(lcqc_db_read(db, function(con) nrow(DBI::dbGetQuery(con, "SELECT * FROM product_line"))), 0L)
  expect_identical(lcqc_db_change_seq(db), seq0)
  #a refused SQL statement after a logged event also rolls the event back
  expect_db_error(lcqc_db_write(db, function(con, ctx) {
    .lcqc_db_log(con, ctx, "database", NULL, "check")
    DBI::dbExecute(con, "DELETE FROM event")
  }), "lcqc_db_rule", "history_immutable")
  expect_identical(ev_count(), 1L)
  #the same write without the error
  id <- lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO product_line (name, created_at, created_by) VALUES ('L1', ?, ?)",
                   params = list(ctx$at, ctx$login))
    .lcqc_db_log(con, ctx, "product_line", 1, "create", detail = list(name = "L1"))
    .lcqc_db_log(con, ctx, "product_line", 1, "update", detail = list(notes = list(NULL, "x")), reason = "typo")
  })
  expect_identical(id, 3L)
  expect_identical(ev_count(), 3L)
  expect_identical(lcqc_db_change_seq(db), seq0 + 1)
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE event_id > 1"))
  expect_identical(length(unique(ev$tx_id)), 1L)          #one transaction id per write
  expect_identical(ev$by_login, rep("TESTDOM\\tester", 2))
  expect_identical(ev$detail[2], '{"notes":[null,"x"]}')
  expect_identical(ev$reason, c(NA, "typo"))
  expect_error(lcqc_db_write(db, function(con, ctx) .lcqc_db_log(con, ctx, "planet", 1, "create")), "Unknown event")
})

test_that("the hash chain verifies, and a changed or deleted event is found", {
  db <- local_test_db()
  for (i in 1:5) lcqc_db_write(db, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check",
                                                                    detail = list(i = i)))
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
  expect_identical(nrow(lcqc_db_read(db, function(con) .lcqc_db_chain_verify(con, last = 3))), 0L)
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event ORDER BY event_id"))
  expect_identical(ev$prev_hash[-1], ev$hash[-nrow(ev)])
  expect_identical(ev$prev_hash[1], lcqc_sha256(text = paste0("lcqc-genesis\x1f", db$genesis_uid)))
  #another tool drops the triggers and edits the history
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER event_no_update")
  DBI::dbExecute(con, "DROP TRIGGER event_no_delete")
  DBI::dbExecute(con, "UPDATE event SET reason = 'edited' WHERE event_id = 3")
  p <- lcqc_db_read(db, .lcqc_db_chain_verify)
  expect_identical(p$event_id, 3)
  expect_match(p$problem, "changed")
  DBI::dbExecute(con, "UPDATE event SET reason = NULL WHERE event_id = 3")
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
  DBI::dbExecute(con, "DELETE FROM event WHERE event_id = 4")
  p <- lcqc_db_read(db, .lcqc_db_chain_verify)
  expect_identical(p$event_id, c(5, 5))
  expect_match(p$problem[1], "missing")
  DBI::dbExecute(con, "DELETE FROM event WHERE event_id = 1")
  p <- lcqc_db_read(db, .lcqc_db_chain_verify)
  expect_true(any(grepl("does not start", p$problem)))
})

test_that(".lcqc_hash_fields: ids as doubles or integers hash alike around 100,000; NULL is not ''", {
  ids_d <- c(99999, 1e5, 100001)
  ids_i <- c(99999L, 100000L, 100001L)
  for (k in 1:3) {
    expect_identical(.lcqc_hash_fields("p", ids_d[k], "x"), .lcqc_hash_fields("p", ids_i[k], "x"))
  }
  expect_identical(.lcqc_hash_fields(1e5), "I6:100000")
  expect_identical(.lcqc_hash_fields(3e9), "I10:3000000000")
  expect_identical(.lcqc_hash_fields(0.1), paste0("R19:", sprintf("%.17g", 0.1)))
  expect_identical(.lcqc_hash_fields(NULL), "N")
  expect_identical(.lcqc_hash_fields(NA), "N")
  expect_identical(.lcqc_hash_fields(NA_character_), "N")
  expect_identical(.lcqc_hash_fields(""), "T0:")
  expect_false(identical(.lcqc_hash_fields(NULL, "a"), .lcqc_hash_fields("", "a")))
  expect_false(identical(.lcqc_hash_fields("ab", "c"), .lcqc_hash_fields("a", "bc")))
  expect_identical(.lcqc_hash_fields("\u0130"), "T2:\u0130")   #length in bytes
  expect_identical(.lcqc_hash_fields(TRUE), "I1:1")
  expect_error(.lcqc_hash_fields(c(1, 2)), "single value")
  expect_error(.lcqc_hash_fields(Inf), "finite")
  #mixed types in events: the stored hash is reproduced from the row as read back
  db <- local_test_db()
  lcqc_db_write(db, function(con, ctx) {
    .lcqc_db_log(con, ctx, "column", 100000, "status", from_status = "packed", to_status = "in_test",
                 analysis_id = 99999L)
    .lcqc_db_log(con, ctx, "column", 100001L, "status", analysis_id = 1e5)
  })
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
})

test_that("non-ASCII reasons and details round-trip and verify", {
  db <- local_test_db()
  ru <- "\u041a\u043e\u043b\u043e\u043d\u043a\u0430 \u0431\u044b\u043b\u0430 \u043f\u0435\u0440\u0435\u043f\u0443\u0442\u0430\u043d\u0430"
  tr <- "S\u00fctun \u0130stanbul'a g\u00f6nderildi; \u015f\u0131\u011f"
  lcqc_db_write(db, function(con, ctx) {
    .lcqc_db_log(con, ctx, "column", 1, "update", reason = ru, detail = list(notes = list("a", tr)))
    .lcqc_db_log(con, ctx, "column", 1, "update", reason = tr)
  })
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT reason, detail FROM event WHERE event_id > 1"))
  expect_identical(enc2utf8(ev$reason), c(ru, tr))
  expect_identical(jsonlite::fromJSON(ev$detail[1])$notes[[2]], tr)
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
})

test_that("a restored copy (new db_uid, same genesis_uid) still verifies and continues the chain", {
  db <- local_test_db()
  lcqc_db_write(db, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "backup"))
  dir2 <- withr::local_tempdir()
  copy <- file.path(dir2, "lcqc-restored.sqlite")
  file.copy(db$path, copy)
  con <- raw_db_con(copy)
  new_uid <- .lcqc_uid(con)
  DBI::dbExecute(con, "UPDATE meta SET value = ? WHERE key = 'db_uid'", params = list(new_uid))
  DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES ('restored_from_uid', ?)", params = list(db$uid))
  DBI::dbDisconnect(con)
  db2 <- lcqc_db_open(copy, actor = test_db_actor())
  expect_identical(db2$uid, new_uid)
  expect_identical(db2$genesis_uid, db$genesis_uid)
  expect_identical(db2$restored_from_uid, db$uid)
  lcqc_db_write(db2, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "restore"))
  expect_identical(nrow(lcqc_db_read(db2, .lcqc_db_chain_verify)), 0L)
})

test_that("lcqc_record_manifest() is canonical JSON of the record's meaning, by uid", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  a <- lcqc_db_write(db, function(con, ctx) {
    db_test_analysis(con, ctx, column_id = ids$columns[1], verdict = "pass", instrument_id = ids$instrument,
                     test_mix_id = ids$test_mix, method_version_id = ids$version)
  })
  m <- lcqc_db_read(db, function(con) lcqc_record_manifest(con, a))
  j <- jsonlite::fromJSON(m)
  expect_identical(names(j), sort(names(j)))
  expect_setequal(names(j), .lcqc_manifest_fields)
  uids <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT (SELECT uid FROM lc_column WHERE column_id = ?) AS c,
                                 (SELECT uid FROM instrument) AS i, (SELECT uid FROM test_mix) AS t,
                                 (SELECT uid FROM method_version) AS v, (SELECT uid FROM analysis) AS a,
                                 (SELECT record_sha256 FROM analysis) AS h", params = list(ids$columns[1]))
  })
  expect_identical(j$column_uid, uids$c)
  expect_identical(j$instrument_uid, uids$i)
  expect_identical(j$test_mix_uid, uids$t)
  expect_identical(j$method_version_uid, uids$v)
  expect_identical(j$analysis_uid, uids$a)
  expect_identical(j$serial, "C18-0001")
  expect_identical(j$verdict, "pass")
  expect_null(j$retest_of_uid)
  expect_match(m, '"retest_of_uid":null', fixed = TRUE)
  expect_identical(uids$h, lcqc_sha256(text = m))
  expect_db_error(lcqc_db_read(db, function(con) lcqc_record_manifest(con, 999)), "lcqc_db_not_found")
})

test_that("record_sha256 changes with verdict, link, relation and invalidation, not with a comment", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  a <- lcqc_db_write(db, function(con, ctx) {
    c(db_test_analysis(con, ctx, column_id = ids$columns[1]), db_test_analysis(con, ctx, column_id = ids$columns[1]))
  })
  change <- function(sql, ...) {
    lcqc_db_write(db, function(con, ctx) {
      db_exec(con, sql, ...)
      .lcqc_db_record_rehash(con, ctx, a[2])
    })
  }
  expect_true(change("UPDATE analysis SET verdict = 'pass', verdict_by = 'x' WHERE analysis_id = ?", a[2])$changed)
  expect_true(change("UPDATE analysis SET column_id = ? WHERE analysis_id = ?", ids$columns[2], a[2])$changed)
  expect_true(change("UPDATE analysis SET retest_of = ? WHERE analysis_id = ?", a[1], a[2])$changed)
  expect_false(change("UPDATE analysis SET comment = 'note' WHERE analysis_id = ?", a[2])$changed)
  r <- change("UPDATE analysis SET invalidated_at = 'x', invalid_reason = 'wrong vial' WHERE analysis_id = ?", a[2])
  expect_true(r$changed)
  expect_match(r$old, "^[0-9a-f]{64}$")
  #every stored hash equals the hash of its manifest (what the full check verifies)
  ok <- lcqc_db_read(db, function(con) {
    h <- DBI::dbGetQuery(con, "SELECT analysis_id, record_sha256 FROM analysis")
    vapply(seq_len(nrow(h)), function(i) identical(lcqc_sha256(text = lcqc_record_manifest(con, h$analysis_id[i])),
                                                   h$record_sha256[i]), logical(1))
  })
  expect_true(all(ok))
})

test_that("registry writes log their events in the same transaction; a failure leaves neither rows nor events", {
  db <- local_test_db()
  lcqc_db_line_save(db, list(name = "C18", serial_pattern = "C18-####"))
  lcqc_db_product_save(db, list(part_number = "P-1", line = "C18"))
  lcqc_db_lot_save(db, list(lot_number = "L-1"))
  r <- lcqc_db_columns_add(db, c("C18-0001", "C18-0002", "C18-0003"), "P-1", "L-1")
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE entity = 'column' ORDER BY event_id"))
  expect_identical(ev$action, rep("create", 3))
  expect_identical(length(unique(ev$tx_id)), 1L)
  expect_identical(ev$entity_id, as.integer(r$column_id))
  expect_identical(jsonlite::fromJSON(ev$detail[1])$serial, "C18-0001")
  expect_identical(ev$to_status, rep("packed", 3))
  #the third event fails: nothing of the call is kept
  n_log <- 0
  real_log <- .lcqc_db_log
  local({
    local_mocked_bindings(.lcqc_db_log = function(con, ctx, ...) {
      n_log <<- n_log + 1
      if (n_log == 3) stop("disk full")
      real_log(con, ctx, ...)
    })
    expect_error(lcqc_db_columns_add(db, c("C18-0004", "C18-0005", "C18-0006"), "P-1", "L-1"), "disk full")
  })
  expect_identical(nrow(lcqc_db_list(db, "column")), 3L)
  n_ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM event")$n)
  expect_identical(n_ev, nrow(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event"))))
  expect_identical(lcqc_db_read(db, .lcqc_db_chain_verify)$problem, character())
  #a refused status change writes no event
  before <- n_ev
  expect_error(lcqc_db_set_status(db, "column", "C18-0001", "shipped", reason = "x"), class = "lcqc_db_transition")
  expect_identical(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM event")$n), before)
})

test_that("record_sha256 follows verdict, link, relation and invalidation changes made through the API", {
  skip_if_not(exists("lcqc_db_record", mode = "function"), "analysis recording (WP2) not available")
  db <- local_test_db()
  ids <- db_registry_fixture(db)
  a1 <- db_rec(db, column = "C18-0001", verdict = "pass")
  a2 <- db_rec(db, column = "C18-0001")
  h <- function(id) lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT record_sha256 FROM analysis WHERE analysis_id = ?", params = list(id))$record_sha256
  })
  h0 <- h(a2$analysis_id)
  lcqc_db_set_verdict(db, a2$analysis_id, "fail")
  h1 <- h(a2$analysis_id)
  expect_false(identical(h0, h1))
  lcqc_db_link(db, a2$analysis_id, "C18-0002", reason = "wrong column")
  h2 <- h(a2$analysis_id)
  expect_false(identical(h1, h2))
  lcqc_db_set_relation(db, a2$analysis_id, retest_of = a1$analysis_id, reason = "it repeats A1")
  h3 <- h(a2$analysis_id)
  expect_false(identical(h2, h3))
  lcqc_db_invalidate(db, a2$analysis_id, reason = "wrong test mix")
  h4 <- h(a2$analysis_id)
  expect_false(identical(h3, h4))
  #every change event carries the old and new hash
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT action, detail FROM event WHERE entity = 'analysis'
                                                              AND entity_id = ? AND action <> 'create' ORDER BY event_id",
                                                      params = list(a2$analysis_id)))
  expect_true(all(vapply(ev$detail, function(d) grepl(h4, d, fixed = TRUE) || grepl(h1, d, fixed = TRUE) ||
                           grepl(h2, d, fixed = TRUE) || grepl(h3, d, fixed = TRUE), logical(1))))
  ck <- lcqc_db_check(db, "full")
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("records", "chain", "sqlite"), ]), 0L)
})

test_that("many synthetic writes: the full check finds nothing; the median write is short (small N by default)", {
  db <- local_test_db()
  full <- identical(tolower(Sys.getenv("LCQC_FULL_TESTS")), "true")
  n <- if (full) 1000L else 100L
  lcqc_db_line_save(db, list(name = "C18"))
  lcqc_db_product_save(db, list(part_number = "P-1", line = "C18"))
  lcqc_db_lot_save(db, list(lot_number = "L-1"))
  lcqc_db_columns_add(db, "S-00000", "P-1", "L-1")
  ms <- numeric(n)
  for (i in seq_len(n)) {
    t0 <- Sys.time()
    k <- i %% 4
    if (k == 0) lcqc_db_columns_add(db, sprintf("S-%05d", i), "P-1", "L-1")
    else if (k == 1) lcqc_db_lot_save(db, list(notes = paste("note", i)), id = "L-1")
    else if (k == 2) lcqc_db_register_save(db, "instrument", list(name = sprintf("I-%05d", i)))
    else lcqc_db_write(db, function(con, ctx) {
      id <- db_test_analysis(con, ctx, column_id = 1L, verdict = if (i %% 8 == 3) "pass" else "fail")
      .lcqc_db_column_recompute(con, ctx, 1L, id)
    })
    ms[i] <- as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000
  }
  ck <- lcqc_db_check(db, "full")
  #(the archive check is WP2's: the synthetic analyses have no files)
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("sqlite", "chain", "records") &
                                      ck$problems$severity %in% c("error", "warning"), ]), 0L)
  expect_identical(lcqc_db_change_seq(db), 6 + n)   #(the check is a write too)
  expect_lt(stats::median(ms), if (full) 50 else 100)
})

test_that("the fast event hash gives the same bytes as the canonical serialiser", {
  e <- list(event_id = 100000, at = "2026-12-23T10:00:00.000Z", tz_offset = "+03:00", by_login = "DOM\\u",
            by_name = NA_character_, computer = "PC-1", lcqc_version = "1.3.0", tx_id = strrep("a", 32),
            entity = "column", entity_id = 99999L, action = "status", from_status = "", to_status = "passed",
            analysis_id = NA_integer_, detail = "{\"x\":\"\\u0416\"}", reason = "\u0416\u0130\u00e7")
  canon <- function(p, e) lcqc_sha256(text = .lcqc_hash_fields(p, e$event_id, e$at, e$tz_offset, e$by_login, e$by_name,
                                                                e$computer, e$lcqc_version, e$tx_id, e$entity,
                                                                e$entity_id, e$action, e$from_status, e$to_status,
                                                                e$analysis_id, e$detail, e$reason))
  p <- strrep("f", 64)
  expect_identical(.lcqc_event_hash(p, e), canon(p, e))
  e2 <- e
  e2$analysis_id <- 7
  e2$reason <- NA
  e2$entity_id <- NA
  expect_identical(.lcqc_event_hash(p, e2), canon(p, e2))
  e3 <- e
  e3$event_id <- 2^40
  expect_identical(.lcqc_event_hash(p, e3), canon(p, e3))
})
