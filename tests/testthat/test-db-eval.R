#R/db_eval.R and the evaluation inside lcqc_db_record() (Phase 3, design/phase3_certificates_spec.md 2.3, 1.3, 1.5):
#evaluation at record time, later evaluations of analyses saved before LCQC 1.4.0, amended run values, resolved
#identifications, acknowledgements, record manifest version 2 and the results hash of each evaluation.

arow <- function(db, id) lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM analysis WHERE analysis_id = ?",
                                                                       params = list(id)))
q <- function(db, sql, ...) lcqc_db_read(db, function(con) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
})
#every record hash equals the hash of its manifest, and the full check's records and groups find nothing
expect_hashes_ok <- function(db) {
  ck <- lcqc_db_check(db, "full")
  bad <- ck$problems[ck$problems$check %in% c("records", "groups", "chain") & ck$problems$severity == "error", ]
  expect_identical(nrow(bad), 0L, info = paste(bad$object, bad$detail))
}
#the results hash of an evaluation recomputed from its stored rows
eval_sha_db <- function(db, eval_id) {
  lcqc_db_read(db, function(con) {
    id <- DBI::dbGetQuery(con, "SELECT i.peak_id, mp.uid, i.peak_no, i.n_candidates, i.flag FROM analysis_ident i
                                 JOIN method_peak mp ON mp.peak_id = i.peak_id WHERE i.eval_id = ?", params = list(eval_id))
    sp <- DBI::dbGetQuery(con, "SELECT r.*, s.uid AS spec_uid FROM analysis_spec_result r JOIN method_spec s
                                 ON s.spec_id = r.spec_id WHERE r.eval_id = ?", params = list(eval_id))
    .lcqc_eval_results_sha256(id, sp)
  })
}

test_that("evaluation at record: identification, specification rows, automatic verdict, manifest version 2", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  rec <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  expect_identical(rec$auto_verdict, "pass")
  expect_identical(rec$verdict, "pass")
  expect_identical(rec$verdict_source, "auto")
  expect_identical(rec$column_status, "passed")
  expect_identical(rec$flags, character())
  a <- arow(db, rec$analysis_id)
  expect_identical(a$eval_id, rec$eval_id)
  expect_identical(a$manifest_version, 2L)
  expect_identical(a$auto_verdict, "pass")
  e <- q(db, "SELECT * FROM evaluation WHERE eval_id = ?", rec$eval_id)
  expect_identical(e$cause, "record")
  expect_identical(e$eval_no, 1L)
  expect_identical(e$version_id, as.integer(fm$version))
  expect_identical(jsonlite::fromJSON(e$run_values), list(bp = 150L, bp_unit = "bar"))
  expect_identical(e$flags, "[]")
  expect_identical(nrow(q(db, "SELECT * FROM analysis_ident WHERE eval_id = ?", rec$eval_id)), 4L)
  res <- lcqc_db_spec_results(db, rec$analysis_id)
  expect_identical(nrow(res), 8L)
  expect_identical(res$value_printed[res$metric == "N_USP"], "15000")
  expect_true(all(res$pass[res$severity == "release"] == 1L))
  expect_identical(e$results_sha256, eval_sha_db(db, rec$eval_id))
  #the names of the method's peaks through the view; the vendor's peak names are unchanged
  nm <- q(db, "SELECT name, peak_no FROM v_analysis_peak_named WHERE analysis_id = ? ORDER BY seq", rec$analysis_id)
  expect_identical(nm$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
  expect_identical(nm$peak_no, 1:4)
  expect_true(all(is.na(q(db, "SELECT peak_name FROM analysis_peak WHERE analysis_id = ?", rec$analysis_id)$peak_name)))
  #the manifest carries the evaluation
  m <- jsonlite::fromJSON(lcqc_db_read(db, function(con) lcqc_record_manifest(con, rec$analysis_id)))
  expect_setequal(names(m), .lcqc_manifest_fields_v2)
  expect_identical(m$eval_uid, e$uid)
  expect_identical(m$eval_results_sha256, e$results_sha256)
  expect_identical(m$verdict_source, "auto")
  ev <- q(db, "SELECT detail FROM event WHERE entity = 'analysis' AND action = 'create'")
  expect_identical(jsonlite::fromJSON(ev$detail)$eval_id, rec$eval_id)
  expect_hashes_ok(db)
})

test_that("at record: no back pressure -> incomplete; an override needs a reason; acknowledgements of raised flags", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  #no back pressure: the bp spec has no value, the verdict stays undecided
  a1 <- rec_testmix(db, "C18-0001", method_version = fm$version)
  expect_identical(a1$auto_verdict, "incomplete")
  expect_true(is.na(a1$verdict))
  expect_identical(a1$verdict_source, "auto")
  expect_true("no_bp" %in% a1$flags)
  expect_identical(a1$column_status, "in_test")
  #a fail against the automatic one is an override with a reason; a pass against it is refused (Q11: the
  #specification is changed instead, test-db-oneoff.R)
  e <- expect_error(rec_testmix(db, "C18-0002", method_version = fm$version, verdict = "fail"),
                    class = "lcqc_db_reason_needed")
  expect_identical(e$code, "verdict_override")
  expect_db_error(rec_testmix(db, "C18-0002", method_version = fm$version, verdict = "pass",
                              verdict_reason = "back pressure read from the display: 150 bar"),
                  "lcqc_db_rule", "override_pass")
  a2 <- rec_testmix(db, "C18-0002", method_version = fm$version, verdict = "fail",
                    verdict_reason = "back pressure read from the display: 250 bar")
  expect_identical(a2$verdict_source, "override")
  expect_identical(a2$column_status, "failed")
  expect_match(q(db, "SELECT detail FROM event WHERE analysis_id = ? AND action = 'create'", a2$analysis_id)$detail,
               "back pressure read from the display")
  #the same verdict as the automatic one is 'auto'
  a3 <- rec_testmix(db, "C18-0003", method_version = fm$version, verdict = "pass", run_values = list(bp = 120))
  expect_identical(a3$verdict_source, "auto")
  #acknowledgements: only raised flags, each with a reason
  expect_error(rec_testmix(db, "C18-0004", method_version = fm$version, run_values = list(bp = 150),
                           acks = list(unassigned_peak = "seen")), class = "lcqc_db_rule")
  expect_error(rec_testmix(db, "C18-0004", method_version = fm$version, impurity = TRUE, run_values = list(bp = 150),
                           acks = list(unassigned_peak = " ")), class = "lcqc_db_reason_needed")
  a4 <- rec_testmix(db, "C18-0004", method_version = fm$version, impurity = TRUE, run_values = list(bp = 150),
                    acks = list(unassigned_peak = "known impurity of the test mix lot"))
  expect_identical(a4$flags, "unassigned_peak")
  expect_identical(jsonlite::fromJSON(q(db, "SELECT acks FROM evaluation WHERE eval_id = ?", a4$eval_id)$acks),
                   list(unassigned_peak = "known impurity of the test mix lot"))
  #the impurity case: numbers shift, names do not
  nm <- q(db, "SELECT name, peak_no FROM v_analysis_peak_named WHERE analysis_id = ? ORDER BY seq", a4$analysis_id)
  expect_identical(nm$peak_no, c(1L, 2L, 4L, 5L))
  expect_identical(a4$auto_verdict, "pass")
  #a product without specifications: the verdict given is 'manual', and nothing is evaluated
  a5 <- db_rec(db, "C18-0005", verdict = "pass", method_version = r$version)
  expect_identical(a5$verdict_source, "manual")
  expect_true(is.na(a5$eval_id))
  expect_identical(arow(db, a5$analysis_id)$manifest_version, 2L)
  expect_hashes_ok(db)
})

test_that("at record: retest reason, a draft version, the run's identification and the method match", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a1 <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  e <- expect_error(rec_testmix(db, "C18-0001", method_version = fm$version, retest_of = a1$analysis_id),
                    class = "lcqc_db_reason_needed")
  expect_identical(e$code, "retest_reason")
  expect_error(rec_testmix(db, "C18-0001", method_version = fm$version, retest_of = a1$analysis_id,
                           retest_reason = "bad luck"), class = "lcqc_db_rule")
  expect_error(rec_testmix(db, "C18-0001", retest_reason = "other"), "goes with")
  a2 <- rec_testmix(db, "C18-0001", method_version = fm$version, retest_of = a1$analysis_id,
                    retest_reason = "injection_error", run_values = list(bp = 150))
  expect_identical(arow(db, a2$analysis_id)$retest_reason, "injection_error")
  #a draft version is not evaluated (it can still change)
  v <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "draft")
  a3 <- rec_testmix(db, "C18-0002", method_version = v)
  expect_true(is.na(a3$eval_id))
  expect_true(is.na(a3$verdict_source))
  #the run's identification differs from the record's: ident_mismatch
  run_id <- data.frame(uid = q(db, "SELECT uid FROM method_peak WHERE version_id = ? ORDER BY seq", fm$version)$uid,
                       peak_no = c(1L, 2L, 4L, 3L))
  a4 <- rec_testmix(db, "C18-0003", method_version = fm$version, run_values = list(bp = 150), ident = run_id)
  expect_true("ident_mismatch" %in% a4$flags)
  run_id$peak_no <- 1:4
  a5 <- rec_testmix(db, "C18-0004", method_version = fm$version, run_values = list(bp = 150), ident = run_id)
  expect_false("ident_mismatch" %in% a5$flags)
  #method match with a named peak table: peak numbers moved by arming do not count, a mode field does
  s <- fake_settings()
  s$rpr$peak_indices <- list(value = c(1, 2, 4, 5))
  a6 <- rec_testmix(db, "C18-0005", method_version = fm$version, run_values = list(bp = 150), settings = s)
  expect_identical(arow(db, a6$analysis_id)$method_match, 1L)
  s$integ$method$selected <- if (identical(s$integ$method$selected, "pd")) "eg" else "pd"
  a7 <- rec_testmix(db, "HIL-0001", method_version = fm$version, run_values = list(bp = 150), settings = s)
  expect_identical(arow(db, a7$analysis_id)$method_match, 0L)
  #the record check previews the same evaluation
  f <- fake_lcqc()
  sm <- .lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary()
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  lcqc_db_product_save(db, list(default_method = fm$method), id = r$products[["P250"]], reason = "test mix method")
  chk <- lcqc_db_record_check(db, f, column = "C18-0004", summary = sm, run_values = list(bp = 150))
  expect_identical(chk$evaluation$auto_verdict, "pass")
  expect_identical(nrow(chk$evaluation$results), 8L)
  chk2 <- lcqc_db_record_check(db, f, column = "C18-0004", summary = sm)
  expect_identical(chk2$evaluation$auto_verdict, "incomplete")
  expect_true("no_bp" %in% chk2$evaluation$flags)
})

test_that("lcqc_db_evaluate on analyses saved before 1.4.0: named through the view, digest unchanged, v1 untouched", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  ids <- v1_testmix(db, r$columns[["C18-0001"]], verdicts = c("pass", NA))
  other <- v1_testmix(db, r$columns[["C18-0002"]], verdicts = "pass")
  h_other <- arow(db, other)$record_sha256
  dig <- lcqc_db_analysis_digest(db, ids[1])
  expect_identical(arow(db, ids[1])$manifest_version, 1L)
  #a verdict exists: a reason is needed
  e <- expect_error(lcqc_db_evaluate(db, ids[1], version = fm$version), class = "lcqc_db_reason_needed")
  expect_identical(e$code, "evaluate")
  ev <- lcqc_db_evaluate(db, ids[1], version = fm$version, reason = "evaluated for re-shipping")
  #no back pressure: incomplete; the verdict set by hand stays, against the automatic one
  expect_identical(ev$auto_verdict, "incomplete")
  expect_identical(ev$verdict, "pass")
  expect_identical(ev$verdict_source, "override")
  a <- arow(db, ids[1])
  expect_identical(a$manifest_version, 2L)
  expect_identical(a$eval_id, ev$eval_id)
  expect_true(is.na(a$method_version_id))
  nm <- q(db, "SELECT name, peak_no FROM v_analysis_peak_named WHERE analysis_id = ? ORDER BY seq", ids[1])
  expect_identical(nm$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
  expect_identical(lcqc_db_analysis_digest(db, ids[1]), dig)
  expect_identical(q(db, "SELECT cause FROM evaluation WHERE eval_id = ?", ev$eval_id)$cause, "evaluate")
  #the analysis without a verdict follows the automatic verdict; no reason needed
  ev2 <- lcqc_db_evaluate(db, ids[2], version = fm$version)
  expect_true(is.na(ev2$verdict))
  expect_identical(ev2$verdict_source, "auto")
  #other version-1 records are untouched
  expect_identical(arow(db, other)$manifest_version, 1L)
  expect_identical(arow(db, other)$record_sha256, h_other)
  expect_hashes_ok(db)
  #refusals: no version link and none given; a draft version; a version without specifications
  expect_db_error(lcqc_db_evaluate(db, other, reason = "x"), "lcqc_db_rule", "no_version")
  v <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "draft")
  expect_db_error(lcqc_db_evaluate(db, other, version = v, reason = "x"), "lcqc_db_rule", "version_draft")
  expect_db_error(lcqc_db_evaluate(db, other, version = r$version, reason = "x"), "lcqc_db_rule", "no_specs")
  lcqc_db_invalidate(db, other, reason = "wrong column")
  expect_db_error(lcqc_db_evaluate(db, other, version = fm$version, reason = "x"), "lcqc_db_rule", "invalidated")
})

test_that("amend back pressure: a new evaluation; the verdict follows when auto and stays when overridden", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a1 <- rec_testmix(db, "C18-0001", method_version = fm$version)
  expect_identical(a1$auto_verdict, "incomplete")
  expect_error(lcqc_db_amend_run_values(db, a1$analysis_id, list(bp = 150), reason = ""), class = "lcqc_db_reason_needed")
  expect_db_error(lcqc_db_amend_run_values(db, a1$analysis_id, list(bp = -3), reason = "x"), "lcqc_db_rule", "number")
  expect_error(lcqc_db_amend_run_values(db, a1$analysis_id, list(bp_unit = "psi"), reason = "x"), "method's")
  h1 <- arow(db, a1$analysis_id)$record_sha256
  am <- lcqc_db_amend_run_values(db, a1$analysis_id, list(bp = 150), reason = "back pressure noted late")
  expect_identical(am$eval_no, 2L)
  expect_identical(am$auto_verdict, "pass")
  expect_identical(am$verdict, "pass")
  expect_identical(am$verdict_source, "auto")
  expect_identical(am$column_status, "passed")
  e <- lcqc_db_evaluations(db, a1$analysis_id)
  expect_identical(e$cause, c("record", "amend"))
  expect_identical(e$current, c(FALSE, TRUE))
  expect_identical(jsonlite::fromJSON(e$run_values[2])$bp, 150L)
  expect_false(identical(e$results_sha256[1], e$results_sha256[2]))
  expect_identical(e$results_sha256[2], eval_sha_db(db, am$eval_id))
  expect_false(identical(arow(db, a1$analysis_id)$record_sha256, h1))
  ev <- q(db, "SELECT action, reason FROM event WHERE analysis_id = ? ORDER BY event_id", a1$analysis_id)
  expect_true(all(c("amend", "verdict") %in% ev$action))
  #an amended value that fails: the auto verdict follows to fail
  am2 <- lcqc_db_amend_run_values(db, a1$analysis_id, list(bp = 200), reason = "the value was 200 bar")
  expect_identical(am2$verdict, "fail")
  expect_identical(am2$column_status, "failed")
  #overridden: stays
  a2 <- rec_testmix(db, "C18-0002", method_version = fm$version, verdict = "fail", verdict_reason = "visual tailing")
  am3 <- lcqc_db_amend_run_values(db, a2$analysis_id, list(bp = 150), reason = "late value")
  expect_identical(am3$auto_verdict, "pass")
  expect_identical(am3$verdict, "fail")
  expect_identical(am3$verdict_source, "override")
  #never evaluated
  a3 <- db_rec(db, "C18-0003")
  expect_db_error(lcqc_db_amend_run_values(db, a3$analysis_id, list(bp = 150), reason = "x"), "lcqc_db_rule",
                  "not_evaluated")
  expect_hashes_ok(db)
})

test_that("resolve identification: an ambiguous peak chosen by hand; the choice is kept and flagged 'resolved'", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, split = TRUE, run_values = list(bp = 150))
  expect_true("ambiguous:naphthalene" %in% a$flags)
  expect_identical(a$auto_verdict, "incomplete")
  res <- lcqc_db_spec_results(db, a$analysis_id)
  expect_identical(unique(res$problem[res$peak %in% "naphthalene"]), "ambiguous")
  nap <- q(db, "SELECT uid FROM method_peak WHERE version_id = ? AND name = 'naphthalene'", fm$version)$uid
  expect_error(lcqc_db_resolve_ident(db, a$analysis_id, stats::setNames(list(3L), nap), reason = ""),
               class = "lcqc_db_reason_needed")
  expect_error(lcqc_db_resolve_ident(db, a$analysis_id, stats::setNames(list(99L), nap), reason = "x"),
               class = "lcqc_ident_choice")
  expect_error(lcqc_db_resolve_ident(db, a$analysis_id, list(nope = 3L), reason = "x"), class = "lcqc_ident_choice")
  rs <- lcqc_db_resolve_ident(db, a$analysis_id, stats::setNames(list(3L), nap), reason = "the main peak of the split pair")
  expect_identical(rs$eval_no, 2L)
  expect_false("ambiguous:naphthalene" %in% rs$flags)
  e <- q(db, "SELECT * FROM evaluation WHERE eval_id = ?", rs$eval_id)
  expect_identical(e$cause, "resolve")
  expect_identical(jsonlite::fromJSON(e$ident_choice), stats::setNames(list(3L), nap))
  i <- q(db, "SELECT mp.name, i.peak_no, i.flag FROM analysis_ident i JOIN method_peak mp ON mp.peak_id = i.peak_id
              WHERE i.eval_id = ? AND mp.name = 'naphthalene'", rs$eval_id)
  expect_identical(i$peak_no, 3L)
  expect_identical(i$flag, "resolved")
  res2 <- lcqc_db_spec_results(db, a$analysis_id)
  expect_false(any(res2$problem %in% "ambiguous"))
  expect_identical(nrow(lcqc_db_spec_results(db, a$analysis_id, current = FALSE)), 16L)
  #a later amend keeps the choice
  am <- lcqc_db_amend_run_values(db, a$analysis_id, list(bp = 151), reason = "corrected value")
  expect_identical(q(db, "SELECT ident_choice FROM evaluation WHERE eval_id = ?", am$eval_id)$ident_choice, e$ident_choice)
  expect_hashes_ok(db)
})

test_that("acknowledgements: a new evaluation with the same results; only raised flags of the current evaluation", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, impurity = TRUE, run_values = list(bp = 150))
  expect_identical(a$flags, "unassigned_peak")
  expect_error(lcqc_db_acknowledge(db, a$eval_id, "unassigned_peak", ""), class = "lcqc_db_reason_needed")
  expect_db_error(lcqc_db_acknowledge(db, a$eval_id, "ambiguous:toluene", "x"), "lcqc_db_rule", "ack_flag")
  h <- arow(db, a$analysis_id)$record_sha256
  ack <- lcqc_db_acknowledge(db, a$eval_id, "unassigned_peak", "impurity of the test mix lot TM-0457")
  expect_identical(ack$eval_no, 2L)
  expect_identical(ack$acks, list(unassigned_peak = "impurity of the test mix lot TM-0457"))
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause, c("record", "acknowledge"))
  expect_identical(e$results_sha256[1], e$results_sha256[2])
  expect_identical(e$flags[1], e$flags[2])
  expect_identical(eval_sha_db(db, ack$eval_id), e$results_sha256[2])
  expect_identical(arow(db, a$analysis_id)$eval_id, ack$eval_id)
  expect_false(identical(arow(db, a$analysis_id)$record_sha256, h))
  expect_db_error(lcqc_db_acknowledge(db, a$eval_id, "unassigned_peak", "again"), "lcqc_db_rule", "not_current")
  #a later evaluation keeps the acknowledgement while the flag is raised
  am <- lcqc_db_amend_run_values(db, a$analysis_id, list(bp = 140), reason = "late value")
  expect_identical(jsonlite::fromJSON(q(db, "SELECT acks FROM evaluation WHERE eval_id = ?", am$eval_id)$acks),
                   list(unassigned_peak = "impurity of the test mix lot TM-0457"))
  expect_identical(nrow(q(db, "SELECT * FROM event WHERE action = 'acknowledge'")), 1L)
  expect_hashes_ok(db)
})

test_that("review of WP1: run values at record follow the rules of amend; the unit is always the method's", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  n0 <- nrow(q(db, "SELECT analysis_id FROM analysis"))
  #finding 8: a caller's bp_unit would turn on the bar fallback against a limit in another unit
  expect_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150, bp_unit = "psi")),
               "method's")
  expect_db_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = -5)),
                  "lcqc_db_rule", "number")
  expect_db_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 0)),
                  "lcqc_db_rule", "number")
  expect_db_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = "high")),
                  "lcqc_db_rule", "number")
  expect_identical(nrow(q(db, "SELECT analysis_id FROM analysis")), n0)
  #NA at record time: not given
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = NA))
  expect_true("no_bp" %in% a$flags)
  expect_identical(a$auto_verdict, "incomplete")
  #the record check refuses the same
  f <- fake_lcqc()
  expect_error(lcqc_db_record_check(db, f, column = "C18-0002", run_values = list(bp_unit = "bar")), "method's")
  expect_db_error(lcqc_db_record_check(db, f, column = "C18-0002", run_values = list(bp = -1)), "lcqc_db_rule",
                  "number")
  #inside, the unit is the method's whatever the run values say
  def <- lcqc_db_read(db, function(con) .lcqc_method_def_con(con, fm$version))
  ev <- lcqc_db_read(db, function(con) .lcqc_eval_compute(con, fake_testmix_summary(), def,
                                                          list(bp = 150, bp_unit = "psi")))
  expect_identical(ev$run_values$bp_unit, "bar")
  e <- q(db, "SELECT run_values FROM evaluation WHERE eval_id = ?", a$eval_id)
  expect_identical(jsonlite::fromJSON(e$run_values)$bp_unit, "bar")
})
