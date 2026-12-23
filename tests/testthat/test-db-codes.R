#R/db_codes.R: identifier keys, SHA-256, code lists, allowed status changes, and the column status / attention rules
#of section 1.3 (.lcqc_db_column_recompute, owned by WP1; WP2's record/verdict/invalidate/link call it).

test_that("lcqc_key folds case in any alphabet, Turkish I, dashes, spaces and invisible characters", {
  skip_if_not_installed("stringi")
  expect_identical(lcqc_key("\u0417\u0410\u041a\u0410\u0417-12"), "\u0437\u0430\u043a\u0430\u0437-12")
  expect_identical(lcqc_key(c("\u0130STANBUL", "\u0131stanbul", "Istanbul")), rep("istanbul", 3))
  expect_identical(lcqc_key(c("C18\u20132026\u20140001", "C18\u22122026\u20110001")), rep("c18-2026-0001", 2))
  expect_identical(lcqc_key("  A \t\n B\u00a0C  "), "a b c")
  expect_identical(lcqc_key("AB\u200bC\u0007"), "abc")
  expect_identical(lcqc_key("e\u0301"), "\u00e9")                     #NFC
  expect_identical(lcqc_key(c(NA, "", "  ")), rep(NA_character_, 3))
  expect_identical(lcqc_key(12), "12")
  expect_identical(lcqc_key(character()), character())
  expect_identical(.lcqc_clean_text(c(" C18-0001\t", "a\u0007b", "  ")), c("C18-0001", "ab", NA))
})

test_that("lcqc_sha256 hashes files and UTF-8 text; the digest fallback gives the same values", {
  skip_if_not_installed("digest")
  expect_identical(lcqc_sha256(text = "abc"), "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  f <- withr::local_tempfile(fileext = ".txt")
  writeBin(charToRaw("abc"), f)
  expect_identical(lcqc_sha256(path = f), lcqc_sha256(text = "abc"))
  u <- "\u0130stanbul \u0437\u0430\u043a\u0430\u0437"
  h <- lcqc_sha256(text = c(u, "abc"))
  expect_length(h, 2L)
  testthat::local_mocked_bindings(.lcqc_sha256_tools = function() FALSE)
  expect_identical(lcqc_sha256(text = c(u, "abc")), h)
  expect_identical(lcqc_sha256(path = f), h[2])
  expect_error(lcqc_sha256(path = file.path(tempdir(), "no-such-file")), "not found")
  expect_error(lcqc_sha256(), "either")
  expect_error(lcqc_sha256(text = NA), "NA")
})

test_that("code lists and the status changes a user can make", {
  codes <- lcqc_db_codes()
  expect_true(all(vapply(codes, is.character, logical(1))))
  expect_true(all(c("packed", "shipped", "void") %in% codes$column_status))
  db <- local_test_db()
  a <- lcqc_db_allowed_status(db, "column", "returned")
  expect_setequal(a$to_status, c("packed", "scrapped", "shipped"))
  expect_true(all(a$needs_reason))
  expect_identical(a$mode[a$to_status == "packed"], "repack")
  expect_setequal(lcqc_db_allowed_status(db, "product", "active")$to_status, "retired")
  expect_setequal(lcqc_db_allowed_status(db, "lot", "open")$to_status, c("blocked", "closed"))
  expect_identical(nrow(lcqc_db_allowed_status(db, "column", "void")), 0L)
  expect_error(lcqc_db_allowed_status(db, "planet", "x"))
})

#A column test: add an analysis to column 'col' in one write and recompute, as lcqc_db_record() will.
add_test <- function(db, col, ...) {
  lcqc_db_write(db, function(con, ctx) {
    a <- db_test_analysis(con, ctx, column_id = col, ...)
    .lcqc_db_column_recompute(con, ctx, col, a)
    a
  })
}
#Change an analysis with SQL and recompute its column (as set_verdict / invalidate / set_relation will).
change_test <- function(db, col, a, sql, ...) {
  lcqc_db_write(db, function(con, ctx) {
    db_exec(con, sql, ...)
    .lcqc_db_record_rehash(con, ctx, a)
    .lcqc_db_column_recompute(con, ctx, col, a)
  })
}
col_status <- function(db, col) db_test_column(db, col)$status

test_that("status follows the deciding analysis: none -> in_test, pass -> passed, fail -> failed, none left -> packed", {
  db <- local_test_db()
  col <- db_test_seed(db)$columns[1]
  expect_identical(col_status(db, col), "packed")
  a1 <- add_test(db, col, saved_at = "2026-12-01T10:00:00.000Z")
  expect_identical(col_status(db, col), "in_test")
  change_test(db, col, a1, "UPDATE analysis SET verdict = 'pass' WHERE analysis_id = ?", a1)
  expect_identical(col_status(db, col), "passed")
  change_test(db, col, a1, "UPDATE analysis SET verdict = 'fail' WHERE analysis_id = ?", a1)
  expect_identical(col_status(db, col), "failed")
  a2 <- add_test(db, col, verdict = "pass", saved_at = "2026-12-02T10:00:00.000Z", retest_of = a1)
  expect_identical(col_status(db, col), "passed")
  change_test(db, col, a2, "UPDATE analysis SET invalidated_at = 'x', invalid_reason = 'bad vial' WHERE analysis_id = ?", a2)
  expect_identical(col_status(db, col), "failed")                #falls back to the analysis the retest repeated
  change_test(db, col, a1, "UPDATE analysis SET invalidated_at = 'x', invalid_reason = 'bad' WHERE analysis_id = ?", a1)
  expect_identical(col_status(db, col), "packed")
  ev <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT from_status, to_status, analysis_id FROM event WHERE entity = 'column' AND action = 'status'
                          ORDER BY event_id")
  })
  expect_identical(ev$to_status, c("in_test", "passed", "failed", "passed", "failed", "packed"))
  expect_identical(ev$from_status, c("packed", "in_test", "passed", "failed", "passed", "failed"))
  expect_false(anyNA(ev$analysis_id))
  expect_identical(nrow(lcqc_db_read(db, .lcqc_db_chain_verify)), 0L)
})

test_that("the deciding analysis: saved_at not recording order, retests first, reference and imports never override", {
  db <- local_test_db()
  cols <- db_test_seed(db)$columns
  #an outbox entry saved earlier (10:00) but recorded after a later retest (11:00) does not decide
  r <- add_test(db, cols[1], verdict = "pass", saved_at = "2026-12-01T11:00:00.000Z")
  add_test(db, cols[1], verdict = "fail", saved_at = "2026-12-01T10:00:00.000Z", origin = "outbox")
  expect_identical(col_status(db, cols[1]), "passed")
  #a retest decides over the analysis it repeats, whatever the clocks say
  a <- add_test(db, cols[2], verdict = "fail", saved_at = "2026-12-05T10:00:00.000Z")
  add_test(db, cols[2], verdict = "pass", saved_at = "2026-12-04T10:00:00.000Z", retest_of = a)
  expect_identical(col_status(db, cols[2]), "passed")
  #a reference-purpose analysis never decides
  add_test(db, cols[2], verdict = "fail", purpose = "reference", saved_at = "2026-12-09T10:00:00.000Z")
  expect_identical(col_status(db, cols[2]), "passed")
  #importing an old failed analysis into a passed column leaves it passed; alone, an import decides
  add_test(db, cols[2], verdict = "fail", origin = "import", saved_at = "2026-12-20T10:00:00.000Z")
  expect_identical(col_status(db, cols[2]), "passed")
  add_test(db, cols[3], verdict = "fail", origin = "import", saved_at = "2026-12-20T10:00:00.000Z",
           injected_at = "2020-01-01T10:00:00Z")
  expect_identical(col_status(db, cols[3]), "failed")
  #a re-processing supersedes the analysis it repeats
  rp <- add_test(db, cols[1], verdict = "fail", saved_at = "2026-12-01T12:00:00.000Z", reprocess_of = r)
  expect_identical(col_status(db, cols[1]), "failed")
  latest <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM v_column_latest WHERE column_id = ?",
                                                           params = list(cols[1])))
  expect_identical(latest$analysis_id, rp)
})

test_that("shipped, scrapped and void never change automatically; a returned column moves after a new test", {
  db <- local_test_db()
  cols <- db_test_seed(db)$columns
  a <- add_test(db, cols[1], verdict = "pass", saved_at = "2026-12-01T10:00:00.000Z")
  #ship it (as lcqc_db_ship() will: the 'ship' event records the release basis)
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'shipped' WHERE column_id = ?", params = list(cols[1]))
    .lcqc_db_log(con, ctx, "column", cols[1], "ship", from_status = "passed", to_status = "shipped", analysis_id = a)
  })
  b <- add_test(db, cols[1], verdict = "fail", saved_at = "2026-12-02T10:00:00.000Z", retest_of = a)
  expect_identical(col_status(db, cols[1]), "shipped")
  expect_identical(db_test_column(db, cols[1])$attention, "release_basis_changed")
  #return: an old analysis does not move it; a new one recorded after the return does
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'returned', attention = NULL WHERE column_id = ?",
                   params = list(cols[1]))
    .lcqc_db_log(con, ctx, "column", cols[1], "return", from_status = "shipped", to_status = "returned")
  })
  lcqc_db_write(db, function(con, ctx) .lcqc_db_column_recompute(con, ctx, cols[1], b))
  expect_identical(col_status(db, cols[1]), "returned")
  add_test(db, cols[1], verdict = "pass", saved_at = "2026-12-10T10:00:00.000Z")
  expect_identical(col_status(db, cols[1]), "passed")
  #scrapped
  lcqc_db_write(db, function(con, ctx) DBI::dbExecute(con, "UPDATE lc_column SET status = 'scrapped' WHERE column_id = ?",
                                                      params = list(cols[2])))
  add_test(db, cols[2], verdict = "pass")
  expect_identical(col_status(db, cols[2]), "scrapped")
})

test_that("attention is set when the release basis of a shipped column changes, once, with an event", {
  db <- local_test_db()
  cols <- db_test_seed(db)$columns
  a <- add_test(db, cols[1], verdict = "pass", saved_at = "2026-12-01T10:00:00.000Z")
  old <- add_test(db, cols[1], verdict = "fail", saved_at = "2026-11-01T10:00:00.000Z")
  expect_identical(col_status(db, cols[1]), "passed")
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'shipped' WHERE column_id = ?", params = list(cols[1]))
    .lcqc_db_log(con, ctx, "column", cols[1], "ship", from_status = "passed", to_status = "shipped", analysis_id = a)
  })
  #a change that does not touch the deciding analysis: no attention
  change_test(db, cols[1], old, "UPDATE analysis SET invalidated_at = 'x', invalid_reason = 'old' WHERE analysis_id = ?", old)
  expect_true(is.na(db_test_column(db, cols[1])$attention))
  #the deciding analysis loses its pass: attention, status unchanged
  r <- change_test(db, cols[1], a, "UPDATE analysis SET verdict = 'fail' WHERE analysis_id = ?", a)
  expect_true(r$attention)
  x <- db_test_column(db, cols[1])
  expect_identical(x$status, "shipped")
  expect_identical(x$attention, "release_basis_changed")
  r2 <- change_test(db, cols[1], a, "UPDATE analysis SET invalidated_at = 'x', invalid_reason = 'y' WHERE analysis_id = ?", a)
  expect_false(r2$attention)                                     #already flagged: not again
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE action = 'attention'"))
  expect_identical(nrow(ev), 1L)
  expect_identical(ev$analysis_id, a)
  expect_identical(jsonlite::fromJSON(ev$detail)$release_basis, a)
  expect_db_error(lcqc_db_write(db, function(con, ctx) .lcqc_db_column_recompute(con, ctx, 999)), "lcqc_db_not_found")
})
