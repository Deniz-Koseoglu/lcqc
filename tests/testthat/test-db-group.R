#Replicate groups (Phase 3, design/phase3_certificates_spec.md 2.4, 1.3, 6.9): the group's verdict mirrored to its
#members, member verdicts refused, the override reason, the completeness rule, invalidation of a member and of a
#group, and the group record hash. The statistics and the group evaluation are lcqc_replicate_stats() and
#lcqc_replicate_eval() (WP1 rest, R/ of the parallel work package); these tests run once they exist.

skip_if_no_replicates <- function() {
  skip_if_not(exists("lcqc_replicate_stats", mode = "function") && exists("lcqc_replicate_eval", mode = "function"),
              "lcqc_replicate_stats() / lcqc_replicate_eval() not available yet")
}
arow <- function(db, id) lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM analysis WHERE analysis_id = ?",
                                                                       params = list(id)))
grow <- function(db, id) lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM replicate_group WHERE group_id = ?",
                                                                       params = list(id)))
q <- function(db, sql, ...) lcqc_db_read(db, function(con) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
})
expect_hashes_ok <- function(db) {
  ck <- lcqc_db_check(db, "full")
  bad <- ck$problems[ck$problems$check %in% c("records", "groups", "chain") & ck$problems$severity == "error", ]
  expect_identical(nrow(bad), 0L, info = paste(bad$object, bad$detail))
}
t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
inj <- function(k) format(t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

#A version of the test-mix method with a replicate specification (%RSD of the retention time of naphthalene <= 1.0)
#and 3 replicates, and three injections of C18-0001 under it (back pressure 150 bar each), recorded in reverse
#injection order.
group_fixture <- function(db) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L),
                         cert = list(replicates = 3))
  a <- lapply(3:1, function(k) rec_testmix(db, "C18-0001", method_version = v, shift = (k - 2) * 0.001,
                                           injected_at = inj(k), saved_at = t0 + k * 600, run_values = list(bp = 150)))
  list(r = r, fm = fm, version = v, a = rev(vapply(a, function(z) as.numeric(z$analysis_id), numeric(1))))
}

test_that("a group: statistics, its own evaluation, its verdict mirrored to the members, record hash", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  #each member alone is incomplete (a %RSD needs replicates)
  expect_true(all(arow(db, x$a[1])$auto_verdict %in% "incomplete"))
  g <- lcqc_db_group_save(db, x$a)
  expect_identical(g$n, 3L)
  expect_true(g$auto_verdict %in% c("pass", "fail", "incomplete"))
  gr <- grow(db, g$group_id)
  expect_identical(gr$eval_id, g$eval_id)
  expect_identical(gr$auto_verdict, g$auto_verdict)
  expect_identical(gr$verdict_source, "auto")
  uids <- vapply(x$a, function(id) arow(db, id)$uid, character(1))
  expect_identical(jsonlite::fromJSON(gr$members), uids)                     #injection order
  expect_true(nchar(gr$stats_json) > 2)
  e <- q(db, "SELECT * FROM evaluation WHERE eval_id = ?", g$eval_id)
  expect_identical(e$cause, "group")
  expect_identical(e$group_id, as.integer(g$group_id))
  n_specs <- nrow(lcqc_db_method_definition(db, x$version)$specs)
  expect_identical(nrow(q(db, "SELECT * FROM replicate_spec_result WHERE eval_id = ?", g$eval_id)), n_specs)
  #the members: the group's verdict, their own evaluation, injection numbers
  for (k in seq_along(x$a)) {
    m <- arow(db, x$a[k])
    expect_identical(m$group_id, as.integer(g$group_id))
    expect_identical(m$injection_no, k)
    expect_identical(m$verdict_source, "group")
    expect_true(identical(m$verdict, gr$verdict) || (is.na(m$verdict) && is.na(gr$verdict)))
    expect_identical(q(db, "SELECT cause FROM evaluation WHERE eval_id = ?", m$eval_id)$cause, "record")
  }
  expect_identical(lcqc_db_evaluations(db, paste0("G-", sprintf("%06d", g$group_id)))$cause, "group")
  expect_identical(gr$record_sha256, lcqc_sha256(text = lcqc_db_read(db, function(con) .lcqc_group_manifest(con, g$group_id))))
  expect_hashes_ok(db)
  #a member of a valid group: its own verdict cannot be set, and its identification cannot be resolved
  expect_db_error(lcqc_db_set_verdict(db, x$a[1], "pass", reason = "x"), "lcqc_db_rule", "grouped")
  nap <- q(db, "SELECT uid FROM method_peak WHERE version_id = ? AND name = 'naphthalene'", x$version)$uid
  expect_db_error(lcqc_db_resolve_ident(db, x$a[1], stats::setNames(list(3L), nap), reason = "x"), "lcqc_db_rule",
                  "grouped")
  #a member is not grouped twice
  expect_db_error(lcqc_db_group_save(db, x$a[1:2]), "lcqc_db_rule", "grouped")
})

test_that("the group verdict: set through the group only; against the automatic verdict an override with a reason", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  other <- if (identical(g$auto_verdict, "fail")) "pass" else "fail"
  e <- expect_error(lcqc_db_group_set_verdict(db, g$group_id, other), class = "lcqc_db_reason_needed")
  gv <- lcqc_db_group_set_verdict(db, g$group_id, other, reason = "peak shape judged by the QC manager")
  expect_identical(gv$verdict_source, "override")
  gr <- grow(db, g$group_id)
  expect_identical(gr$verdict, other)
  expect_identical(gr$verdict_reason, "peak shape judged by the QC manager")
  for (id in x$a) {
    expect_identical(arow(db, id)$verdict, other)
    expect_identical(arow(db, id)$verdict_source, "group")
  }
  expect_identical(db_status(db, "C18-0001")$status, if (other == "pass") "passed" else "failed")
  #back to the automatic verdict: 'auto' (a reason, since a verdict exists)
  autov <- if (g$auto_verdict %in% c("pass", "fail")) g$auto_verdict else NA
  gv2 <- lcqc_db_group_set_verdict(db, sprintf("G-%06d", g$group_id), autov, reason = "back to the result")
  expect_identical(gv2$verdict_source, "auto")
  expect_hashes_ok(db)
})

test_that("completeness: a left-out injection must be added or invalidated in the same step", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  e <- expect_db_error(lcqc_db_group_save(db, x$a[1:2]), "lcqc_db_rule", "group_incomplete")
  expect_identical(e$missing, sprintf("A-%06d", x$a[3]))
  expect_identical(nrow(q(db, "SELECT * FROM replicate_group")), 0L)
  expect_error(lcqc_db_group_save(db, x$a[1:2], invalidate = stats::setNames(list(""), x$a[3])),
               class = "lcqc_db_reason_needed")
  expect_db_error(lcqc_db_group_save(db, x$a[1]), "lcqc_db_rule", "group_n")
  g <- lcqc_db_group_save(db, x$a[1:2], invalidate = stats::setNames(list("air bubble in the injection"), x$a[3]))
  expect_identical(g$n, 2L)
  expect_false(is.na(arow(db, x$a[3])$invalidated_at))
  expect_true("replicates_n" %in% g$flags)
  #analyses of another column or another version are refused
  a4 <- rec_testmix(db, "C18-0002", method_version = x$version)
  a5 <- rec_testmix(db, "C18-0002", method_version = x$fm$version)
  expect_db_error(lcqc_db_group_save(db, c(a4$analysis_id, x$a[1])), "lcqc_db_rule")
  expect_db_error(lcqc_db_group_save(db, c(a4$analysis_id, a5$analysis_id)), "lcqc_db_rule", "group_version")
  expect_hashes_ok(db)
})

test_that("invalidating a member invalidates the group; the others go back to their own verdicts", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  lcqc_db_group_set_verdict(db, g$group_id, "pass", reason = "accepted")
  expect_identical(db_status(db, "C18-0001")$status, "passed")
  iv <- lcqc_db_invalidate(db, x$a[2], reason = "wrong vial")
  expect_identical(iv$group_invalidated, as.integer(g$group_id))
  gr <- grow(db, g$group_id)
  expect_false(is.na(gr$invalidated_at))
  expect_match(gr$invalid_reason, sprintf("member A-%06d invalidated: wrong vial", x$a[2]), fixed = TRUE)
  for (id in x$a[-2]) {
    m <- arow(db, id)
    expect_identical(m$verdict_source, "auto")
    expect_true(is.na(m$verdict))                                       #their own evaluations are incomplete
  }
  expect_identical(db_status(db, "C18-0001")$status, "in_test")
  expect_identical(iv$column_status, "in_test")
  #the invalidated group can be replaced by a new one (the invalidated member left out: it no longer counts)
  g2 <- lcqc_db_group_save(db, x$a[-2])
  expect_identical(arow(db, x$a[1])$group_id, as.integer(g2$group_id))
  #invalidating a group needs a reason; members revert as above
  expect_error(lcqc_db_group_invalidate(db, g2$group_id, reason = ""), class = "lcqc_db_reason_needed")
  gi <- lcqc_db_group_invalidate(db, g2$group_id, reason = "regrouped")
  expect_identical(gi$column_status, "in_test")
  expect_db_error(lcqc_db_group_invalidate(db, g2$group_id, reason = "again"), "lcqc_db_rule", "invalidated")
  expect_db_error(lcqc_db_group_set_verdict(db, g2$group_id, "pass", reason = "x"), "lcqc_db_rule", "invalidated")
  #its own evaluation is incomplete (a %RSD needs replicates): a pass by hand is refused (Q11), a rejection is not
  expect_db_error(lcqc_db_set_verdict(db, x$a[3], "pass", reason = "decided alone"), "lcqc_db_rule", "override_pass")
  expect_identical(lcqc_db_set_verdict(db, x$a[3], "fail", reason = "decided alone")$column_status, "failed")
  expect_hashes_ok(db)
})

#WP1 follow-up (open doubt of the WP1 review): superseding a member by a re-processing invalidates its group in the
#same transaction, as invalidating it does (1.3).

test_that("a re-processing of a member, recorded or set as a relation, invalidates the group with a reason", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  expect_identical(db_status(db, "C18-0001")$status, "passed")
  #recorded as the re-processing of member 1
  rp <- rec_testmix(db, "C18-0001", method_version = x$version, injected_at = inj(1), saved_at = t0 + 5000,
                    run_values = list(bp = 150), reprocess_of = x$a[1])
  expect_equal(rp$group_invalidated, g$group_id)
  gr <- grow(db, g$group_id)
  expect_false(is.na(gr$invalidated_at))
  expect_match(gr$invalid_reason, sprintf("member A-%06d superseded by re-processing A-%06d", x$a[1], rp$analysis_id),
               fixed = TRUE)
  for (id in x$a[2:3]) {
    expect_identical(arow(db, id)$verdict_source, "auto")
    expect_true(is.na(arow(db, id)$verdict))                         #their own evaluations are incomplete
  }
  ev <- q(db, "SELECT detail FROM event WHERE analysis_id = ? AND action = 'create'", rp$analysis_id)
  expect_equal(jsonlite::fromJSON(ev$detail)$group_invalidated, g$group_id)
  expect_hashes_ok(db)
  #a new group of the current injections, then a relation set afterwards: the same rule
  g2 <- lcqc_db_group_save(db, c(rp$analysis_id, x$a[2:3]))
  other <- rec_testmix(db, "C18-0001", saved_at = t0 + 6000)
  expect_true(is.na(lcqc_db_set_relation(db, other$analysis_id, retest_of = x$a[2], reason = "a retest")$group_invalidated))
  expect_true(is.na(grow(db, g2$group_id)$invalidated_at))            #a retest supersedes nothing
  sr <- lcqc_db_set_relation(db, other$analysis_id, reprocess_of = x$a[3], reason = "integrated again")
  expect_equal(sr$group_invalidated, g2$group_id)
  expect_match(grow(db, g2$group_id)$invalid_reason,
               sprintf("member A-%06d superseded by re-processing A-%06d: integrated again", x$a[3], other$analysis_id),
               fixed = TRUE)
  expect_identical(q(db, "SELECT reason FROM event WHERE entity = 'replicate_group' AND entity_id = ?
                          AND action = 'invalidate'", g2$group_id)$reason,
                   sprintf("member A-%06d superseded by re-processing A-%06d: integrated again", x$a[3],
                           other$analysis_id))
  expect_hashes_ok(db)
})

test_that("a re-processing of a member cannot join the member's own group", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  uid <- lcqc_db_new_uid(db)
  #a group (as a batch writes it) that lists a member to come and an existing analysis
  gid <- lcqc_db_write(db, function(con, ctx) {
    u1 <- DBI::dbGetQuery(con, "SELECT uid FROM analysis WHERE analysis_id = ?", params = list(x$a[1]))$uid
    g <- .lcqc_db_insert(con, "replicate_group", list(column_id = x$r$columns[["C18-0001"]], method_version_id = x$version,
                                                      n = 2L, members = jsonlite::toJSON(c(u1, uid)), stats_json = "{}",
                                                      verdict_source = "auto", record_sha256 = strrep("0", 64),
                                                      created_at = ctx$at, created_by = ctx$login))
    DBI::dbExecute(con, "UPDATE analysis SET group_id = ? WHERE analysis_id = ?", params = list(g, x$a[1]))
    g
  })
  expect_db_error(rec_testmix(db, "C18-0001", method_version = x$version, group = gid, uid = uid,
                              run_values = list(bp = 150), reprocess_of = x$a[1]), "lcqc_db_rule", "grouped")
  expect_true(is.na(grow(db, gid)$invalidated_at))
})

test_that("a batch writes its members with their uids first: lcqc_db_record() joins a group that lists it", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  expect_db_error(rec_testmix(db, "C18-0001", method_version = x$version, group = g$group_id), "lcqc_db_rule",
                  "group_member")
  #a group whose member list names the uid to come (as a batch save writes it)
  uid <- lcqc_db_new_uid(db)
  gid <- lcqc_db_write(db, function(con, ctx) {
    .lcqc_db_insert(con, "replicate_group", list(column_id = x$r$columns[["C18-0002"]], method_version_id = x$version,
                                                 n = 2L, members = jsonlite::toJSON(c(uid, "u2")), stats_json = "{}",
                                                 verdict = "pass", verdict_source = "auto",
                                                 record_sha256 = strrep("0", 64), created_at = ctx$at,
                                                 created_by = ctx$login))
  })
  expect_db_error(rec_testmix(db, "C18-0002", method_version = x$version, group = gid, verdict = "fail"),
                  "lcqc_db_rule", "grouped")
  rec <- rec_testmix(db, "C18-0002", method_version = x$version, group = gid, injection_no = 1, uid = uid)
  expect_identical(rec$verdict, "pass")
  expect_identical(rec$verdict_source, "group")
  expect_identical(arow(db, rec$analysis_id)$group_id, as.integer(gid))
  expect_identical(arow(db, rec$analysis_id)$injection_no, 1L)
})

#Regression tests of the adversarial review of WP1 (findings 1 to 6).

test_that("review of WP1: a member of a valid group cannot be evaluated again, amended or linked elsewhere", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  ev0 <- arow(db, x$a[1])$eval_id
  col0 <- arow(db, x$a[2])$column_id
  #finding 1: a new member evaluation would leave the group deciding on stale inputs
  expect_db_error(lcqc_db_amend_run_values(db, x$a[1], list(bp = 250), reason = "typo"), "lcqc_db_rule", "grouped")
  v2 <- fake_version_from(db, x$fm)
  expect_db_error(lcqc_db_evaluate(db, x$a[3], version = v2, reason = "newer version"), "lcqc_db_rule", "grouped")
  #finding 2: the group is frozen on its column
  expect_db_error(lcqc_db_link(db, x$a[2], "C18-0002", reason = "wrong column"), "lcqc_db_rule", "grouped")
  expect_db_error(lcqc_db_link(db, x$a[2], NULL, reason = "unlink"), "lcqc_db_rule", "grouped")
  expect_identical(arow(db, x$a[1])$eval_id, ev0)
  expect_identical(arow(db, x$a[2])$column_id, col0)
  expect_true(is.na(grow(db, g$group_id)$invalidated_at))
  #once the group is invalidated the member can be corrected
  lcqc_db_group_invalidate(db, g$group_id, reason = "back pressure typed wrong")
  am <- lcqc_db_amend_run_values(db, x$a[1], list(bp = 250), reason = "typo")
  expect_identical(am$auto_verdict, "fail")
  expect_identical(lcqc_db_link(db, x$a[2], "C18-0002", reason = "wrong column")$column_status, "in_test")
  expect_hashes_ok(db)
})

test_that("review of WP1: the group's evaluation raises its members' flags; no acknowledgement once invalidated", {
  skip_if_no_replicates()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L), cert = list(replicates = 3))
  a <- lapply(1:3, function(k) rec_testmix(db, "C18-0001", method_version = v, shift = (k - 2) * 0.001,
                                           impurity = k <= 2, injected_at = inj(k), saved_at = t0 + k * 600,
                                           run_values = list(bp = 150)))
  ids <- vapply(a, function(z) as.numeric(z$analysis_id), numeric(1))
  expect_true("unassigned_peak" %in% a[[1]]$flags)
  expect_false("unassigned_peak" %in% a[[3]]$flags)
  lcqc_db_acknowledge(db, a[[1]]$eval_id, "unassigned_peak", "impurity of the test mix lot")
  #finding 4: the blocking flag of members 1 and 2 is raised by the group; only member 1 acknowledged it
  g <- lcqc_db_group_save(db, ids)
  expect_true("unassigned_peak" %in% g$flags)
  e <- q(db, "SELECT flags, acks FROM evaluation WHERE eval_id = ?", g$eval_id)
  expect_true("unassigned_peak" %in% jsonlite::fromJSON(e$flags))
  expect_true(is.na(e$acks))
  ack <- lcqc_db_acknowledge(db, g$eval_id, "unassigned_peak", "seen on both injections")
  #finding 3: an invalidated group (and an invalidated analysis) takes no acknowledgement
  gi <- lcqc_db_group_invalidate(db, g$group_id, reason = "regrouped")
  rv <- grow(db, g$group_id)$row_version
  expect_db_error(lcqc_db_acknowledge(db, ack$eval_id, "unassigned_peak", "again"), "lcqc_db_rule", "invalidated")
  expect_identical(grow(db, g$group_id)$row_version, rv)
  expect_identical(grow(db, g$group_id)$eval_id, ack$eval_id)
  #when every member raising a flag has acknowledged it, the new group carries the acknowledgement
  lcqc_db_acknowledge(db, arow(db, ids[2])$eval_id, "unassigned_peak", "same lot")
  g2 <- lcqc_db_group_save(db, ids)
  acks <- jsonlite::fromJSON(q(db, "SELECT acks FROM evaluation WHERE eval_id = ?", g2$eval_id)$acks)
  expect_identical(acks$unassigned_peak, sprintf("A-%06d: impurity of the test mix lot; A-%06d: same lot", ids[1],
                                                 ids[2]))
  lcqc_db_group_invalidate(db, g2$group_id, reason = "again")
  cur <- arow(db, ids[1])$eval_id
  lcqc_db_invalidate(db, ids[1], reason = "bad injection")
  rv <- arow(db, ids[1])$row_version
  expect_db_error(lcqc_db_acknowledge(db, cur, "unassigned_peak", "seen"), "lcqc_db_rule", "invalidated")
  expect_identical(arow(db, ids[1])$row_version, rv)
  expect_identical(arow(db, ids[1])$eval_id, cur)
  expect_hashes_ok(db)
})

test_that("review of WP1: an analysis and its re-processing, or one chromatogram twice, do not form a group", {
  skip_if_no_replicates()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_area", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L), cert = list(replicates = 2))
  #finding 5: the re-processing supersedes the original, which is no longer current
  a1 <- rec_testmix(db, "C18-0001", method_version = v, injected_at = inj(1), saved_at = t0 + 600,
                    run_values = list(bp = 150))
  a1r <- rec_testmix(db, "C18-0001", method_version = v, injected_at = inj(1), saved_at = t0 + 700,
                     run_values = list(bp = 150), reprocess_of = a1$analysis_id)
  e <- expect_db_error(lcqc_db_group_save(db, c(a1$analysis_id, a1r$analysis_id)), "lcqc_db_rule", "not_current")
  expect_match(conditionMessage(e), sprintf("A-%06d", a1$analysis_id), fixed = TRUE)
  #two analyses of the same raw chromatogram, saved without a relation
  raw <- as.raw(1:64)
  rec_raw <- function(saved_at) {
    f <- fake_lcqc(raw = raw, saved_at = saved_at)
    sm <- .lcqc_read_for_record(f)$summary
    tm <- fake_testmix_summary()
    sm$peaks <- tm$peaks
    sm$results <- tm$results
    lcqc_db_record(db, f, column = "C18-0002", summary = sm, method_version = v, run_values = list(bp = 150))
  }
  b1 <- rec_raw(t0 + 800)
  b2 <- rec_raw(t0 + 900)
  e <- expect_db_error(lcqc_db_group_save(db, c(b1$analysis_id, b2$analysis_id)), "lcqc_db_rule", "same_injection")
  expect_identical(e$analyses, sprintf("A-%06d", sort(c(b1$analysis_id, b2$analysis_id))))
  expect_identical(nrow(q(db, "SELECT * FROM replicate_group")), 0L)
})

test_that("review of WP1: the full check recomputes results_sha256 from the evaluation rows", {
  skip_if_no_replicates()
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  expect_hashes_ok(db)
  m <- arow(db, x$a[1])
  #finding 6: rows changed by another tool after dropping the guards; the record and group hashes cover only the
  #stored results_sha256 text, so only the recomputed hash shows it
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER analysis_spec_result_no_update")
  DBI::dbExecute(con, "DROP TRIGGER replicate_spec_result_no_update")
  expect_gt(DBI::dbExecute(con, "UPDATE analysis_spec_result SET value_printed = '99999', pass = 1 WHERE eval_id = ?",
                           params = list(m$eval_id)), 0L)
  expect_gt(DBI::dbExecute(con, "UPDATE replicate_spec_result SET detail = 'changed' WHERE eval_id = ?",
                           params = list(g$eval_id)), 0L)
  DBI::dbDisconnect(con)
  ck <- lcqc_db_check(db, "full")
  p <- ck$problems[ck$problems$severity == "error", ]
  expect_identical(p$object[p$check == "records"], paste("evaluation", m$eval_id))
  expect_identical(p$object[p$check == "groups"], paste("evaluation", g$eval_id))
  expect_match(p$detail[p$check == "records"], "results_sha256 does not match")
})
