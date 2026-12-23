#Specifications changed on the fly (Phase 3, Q11; design/phase3_certificates_spec.md 2.3, 5.9): a one-off
#specification of an analysis or of a replicate group (a new numbered evaluation against the set applied, the version
#unchanged, the One-off spec mark in the listings, the set covered by the results and record hashes), the changed
#specification saved as a new approved method version, and the verdict override that stays (pass -> fail only).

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
#the specification table of a version as the editor gives it (the set a caller changes and passes back)
spec_table <- function(db, version) {
  d <- lcqc_db_method_definition(db, version)$specs
  d[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl", "upper_incl",
        "decimals", "limit_rule", "rule_b", "severity")]
}
t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
inj <- function(k) format(t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
#A version with a %RSD specification and 3 replicates, and three injections of C18-0001 under it (bp 150 bar).
group_fixture <- function(db) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L),
                         cert = list(replicates = 3))
  a <- lapply(1:3, function(k) rec_testmix(db, "C18-0001", method_version = v, shift = (k - 2) * 0.001,
                                           injected_at = inj(k), saved_at = t0 + k * 600, run_values = list(bp = 150)))
  list(r = r, fm = fm, version = v, a = vapply(a, function(z) as.numeric(z$analysis_id), numeric(1)))
}

test_that("a one-off specification: a new evaluation against the set applied; the version unchanged; the mark", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200))
  expect_identical(a$auto_verdict, "fail")
  expect_identical(a$column_status, "failed")
  sp <- spec_table(db, fm$version)
  sp$upper[sp$metric == "bp"] <- 250
  expect_error(lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = " "), class = "lcqc_db_reason_needed")
  expect_error(lcqc_db_spec_one_off(db, a$analysis_id, sp), class = "lcqc_db_reason_needed")
  o <- lcqc_db_spec_one_off(db, sprintf("A-%06d", a$analysis_id), sp, reason = "customer accepts 250 bar")
  expect_identical(o$auto_verdict, "pass")
  expect_identical(o$verdict, "pass")
  expect_identical(o$verdict_source, "auto")
  expect_identical(o$spec_source, "one_off")
  expect_identical(o$column_status, "passed")
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause, c("record", "one_off"))
  expect_identical(e$spec_source, c("version", "one_off"))
  expect_true(is.na(e$spec_json[1]))
  set <- jsonlite::fromJSON(e$spec_json[2])
  expect_identical(nrow(set), 8L)
  expect_equal(set$upper[set$metric == "bp"], 250)
  expect_identical(e$reason[2], "customer accepts 250 bar")
  #the method version is unchanged
  expect_identical(lcqc_db_method_definition(db, fm$version)$specs$upper[sp$metric == "bp"], 180)
  #the specification results show the limits applied (the earlier evaluation the version's)
  res <- lcqc_db_spec_results(db, a$analysis_id, current = FALSE)
  expect_identical(res$upper[res$metric == "bp" & res$current], 250)
  expect_identical(res$upper[res$metric == "bp" & !res$current], 180)
  expect_identical(unique(res$spec_source[res$current]), "one_off")
  expect_identical(res$pass[res$metric == "bp" & res$current], 1L)
  #the results hash covers the set applied; the record hash follows it
  h <- lcqc_db_read(db, function(con) {
    id <- DBI::dbGetQuery(con, "SELECT i.peak_id, mp.uid, i.peak_no, i.n_candidates, i.flag FROM analysis_ident i
                                 JOIN method_peak mp ON mp.peak_id = i.peak_id WHERE i.eval_id = ?", params = list(o$eval_id))
    rs <- DBI::dbGetQuery(con, "SELECT r.*, s.uid AS spec_uid FROM analysis_spec_result r JOIN method_spec s
                                 ON s.spec_id = r.spec_id WHERE r.eval_id = ?", params = list(o$eval_id))
    c(with = .lcqc_eval_results_sha256(id, rs, e$spec_json[2]), without = .lcqc_eval_results_sha256(id, rs))
  })
  expect_identical(e$results_sha256[2], h[["with"]])
  expect_false(identical(h[["with"]], h[["without"]]))
  m <- jsonlite::fromJSON(lcqc_db_read(db, function(con) lcqc_record_manifest(con, a$analysis_id)))
  expect_identical(m$eval_results_sha256, e$results_sha256[2])
  #the One-off spec mark: the analyses, the column card and the column list, with filters
  an <- lcqc_db_analyses(db, serial = "C18-0001")
  expect_identical(an$spec_source, "one_off")
  expect_identical(nrow(lcqc_db_analyses(db, spec_source = "one_off")), 1L)
  expect_identical(nrow(lcqc_db_analyses(db, spec_source = "version")), 0L)
  expect_identical(lcqc_db_column(db, "C18-0001")$analyses$spec_source, "one_off")
  cl <- lcqc_db_list(db, "column", filters = list(spec_source = "one_off"))
  expect_identical(cl$serial, "C18-0001")
  expect_identical(cl$spec_source, "one_off")
  expect_true(all(is.na(lcqc_db_list(db, "column")$spec_source[lcqc_db_list(db, "column")$serial != "C18-0001"])))
  #the event: action one_off, the reason and the changed limit
  ev <- q(db, "SELECT action, reason, detail FROM event WHERE analysis_id = ? AND action = 'one_off'", a$analysis_id)
  expect_identical(nrow(ev), 1L)
  expect_identical(ev$reason, "customer accepts 250 bar")
  d <- jsonlite::fromJSON(ev$detail, simplifyVector = FALSE)
  expect_identical(d$spec_source, "one_off")
  expect_identical(d$spec_changes[[1]]$metric, "bp")
  expect_equal(as.numeric(unlist(d$spec_changes[[1]]$changes$upper)), c(180, 250))
  #the code lists and labels
  expect_true("one_off" %in% lcqc_db_codes()$eval_cause)
  expect_identical(unname(lcqc_labels("en", "spec_source")[["one_off"]]), "One-off spec")
  expect_hashes_ok(db)
  #the set applied is part of the results hash: changed outside LCQC, the full check finds it
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER evaluation_no_update")
  DBI::dbExecute(con, "UPDATE evaluation SET spec_json = replace(spec_json, '250', '260') WHERE eval_id = ?",
                 params = list(o$eval_id))
  DBI::dbDisconnect(con)
  ck <- lcqc_db_check(db, "full")
  p <- ck$problems[ck$problems$severity == "error" & ck$problems$check == "records", ]
  expect_identical(p$object, paste("evaluation", o$eval_id))
})

test_that("one-off: the set is checked like method specifications; rows removed or made info; refusals", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version)
  expect_identical(a$auto_verdict, "incomplete")
  sp <- spec_table(db, fm$version)
  #a new specification needs a new method version; metric, scope and peaks stay
  new <- sp[1, ]
  new$uid <- NA
  new$seq <- 99L
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, rbind(sp, new), reason = "x"), "lcqc_db_rule", "spec_new")
  bad <- sp
  bad$metric[1] <- "Tf"
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, bad, reason = "x"), "lcqc_db_rule", "spec_identity")
  bad <- sp
  bad$peak_uid[1] <- bad$peak_uid[sp$metric == "area_pct"]
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, bad, reason = "x"), "lcqc_db_rule", "spec_identity")
  #the rules of the method editor
  bad <- sp
  bad$lower[bad$metric == "Tf"] <- 2
  e <- expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, bad, reason = "x"), "lcqc_db_rule", "definition")
  expect_match(paste(e$problems, collapse = " "), "lower > upper")
  bad <- sp
  bad$decimals[1] <- 9L
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, bad, reason = "x"), "lcqc_db_rule", "definition")
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, sp[0, ], reason = "x"), "lcqc_db_rule", "no_specs")
  #the version's own set: nothing to change
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = "x"), "lcqc_db_rule", "spec_unchanged")
  expect_identical(nrow(lcqc_db_evaluations(db, a$analysis_id)), 1L)
  #a row removed: not evaluated for this test (only uid and the changed columns are needed)
  o <- lcqc_db_spec_one_off(db, a$analysis_id, sp[sp$metric != "bp", "uid", drop = FALSE],
                            reason = "no back pressure gauge on this system")
  expect_identical(o$auto_verdict, "pass")
  res <- lcqc_db_spec_results(db, a$analysis_id)
  expect_false("bp" %in% res$metric)
  expect_identical(nrow(res), 7L)
  expect_false("no_bp" %in% o$flags)
  #a row made info, and decimals changed: printed and compared at the digits applied
  sp2 <- sp
  sp2$severity[sp2$metric == "bp"] <- "info"
  sp2$decimals[sp2$metric == "N_USP"] <- 1L
  a2 <- rec_testmix(db, "C18-0002", method_version = fm$version)
  o2 <- lcqc_db_spec_one_off(db, a2$analysis_id, sp2, reason = "bp for information only")
  expect_identical(o2$auto_verdict, "pass")
  res2 <- lcqc_db_spec_results(db, a2$analysis_id)
  expect_identical(res2$severity[res2$metric == "bp"], "info")
  expect_identical(res2$value_printed[res2$metric == "N_USP"], "15000.0")
  #the same set again: nothing to change
  expect_db_error(lcqc_db_spec_one_off(db, a2$analysis_id, sp2, reason = "again"), "lcqc_db_rule", "spec_unchanged")
  #an invalidated analysis; an analysis on a draft version
  lcqc_db_invalidate(db, a2$analysis_id, reason = "wrong column")
  expect_db_error(lcqc_db_spec_one_off(db, a2$analysis_id, sp2, reason = "x"), "lcqc_db_rule", "invalidated")
  v <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "draft")
  a3 <- rec_testmix(db, "C18-0003", method_version = v)
  expect_db_error(lcqc_db_spec_one_off(db, a3$analysis_id, sp2, reason = "x"), "lcqc_db_rule", "version_draft")
  expect_hashes_ok(db)
})

test_that("after a one-off: amend keeps the set; acknowledge keeps it; the version's set or evaluate ends it", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, impurity = TRUE)
  expect_identical(a$auto_verdict, "incomplete")
  expect_true(all(c("no_bp", "unassigned_peak") %in% a$flags))
  sp <- spec_table(db, fm$version)
  sp1 <- sp
  sp1$upper[sp1$metric == "bp"] <- 250
  o <- lcqc_db_spec_one_off(db, a$analysis_id, sp1, reason = "250 bar for this customer")
  expect_identical(o$auto_verdict, "incomplete")
  #an amended back pressure is evaluated against the one-off set
  am <- lcqc_db_amend_run_values(db, a$analysis_id, list(bp = 200), reason = "value noted late")
  expect_identical(am$auto_verdict, "pass")
  expect_identical(am$spec_source, "one_off")
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause, c("record", "one_off", "amend"))
  expect_identical(e$spec_json[3], e$spec_json[2])
  #an acknowledgement copies the evaluation with its set
  ack <- lcqc_db_acknowledge(db, am$eval_id, "unassigned_peak", "known impurity")
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause[4], "acknowledge")
  expect_identical(e$spec_json[4], e$spec_json[3])
  expect_identical(e$results_sha256[4], e$results_sha256[3])
  expect_identical(lcqc_db_analyses(db, serial = "C18-0001")$spec_source, "one_off")
  expect_hashes_ok(db)
  #the version's own set given again ends the one-off specification (cause evaluate): 200 bar fails
  back <- lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = "back to the method's limits")
  expect_identical(back$spec_source, "version")
  expect_identical(back$auto_verdict, "fail")
  expect_identical(back$verdict, "fail")
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause[5], "evaluate")
  expect_true(is.na(e$spec_json[5]))
  expect_identical(jsonlite::fromJSON(e$acks[5]), list(unassigned_peak = "known impurity"))
  expect_identical(lcqc_db_analyses(db, serial = "C18-0001")$spec_source, "version")
  #lcqc_db_evaluate() is against the version's own specifications
  lcqc_db_spec_one_off(db, a$analysis_id, sp1, reason = "250 bar again")
  ev <- lcqc_db_evaluate(db, a$analysis_id, reason = "re-checked against the method")
  expect_identical(ev$spec_source, "version")
  expect_identical(ev$auto_verdict, "fail")
  expect_hashes_ok(db)
})

test_that("a verdict by hand against the evaluation only rejects: pass refused, fail allowed with a reason", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  #at record: a pass against a fail or an incomplete evaluation is refused, whatever the reason
  expect_db_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200),
                              verdict = "pass", verdict_reason = "the gauge reads high"), "lcqc_db_rule", "override_pass")
  expect_db_error(rec_testmix(db, "C18-0001", method_version = fm$version, verdict = "pass",
                              verdict_reason = "bp read from the display"), "lcqc_db_rule", "override_pass")
  expect_identical(nrow(q(db, "SELECT * FROM analysis")), 0L)
  #afterwards, by hand: refused too
  a1 <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200))
  expect_db_error(lcqc_db_set_verdict(db, a1$analysis_id, "pass", reason = "accepted"), "lcqc_db_rule", "override_pass")
  a2 <- rec_testmix(db, "C18-0002", method_version = fm$version)
  expect_db_error(lcqc_db_set_verdict(db, a2$analysis_id, "pass", reason = "accepted"), "lcqc_db_rule", "override_pass")
  #a rejection stays allowed, with a reason
  a3 <- rec_testmix(db, "C18-0003", method_version = fm$version, run_values = list(bp = 150))
  expect_error(lcqc_db_set_verdict(db, a3$analysis_id, "fail"), class = "lcqc_db_reason_needed")
  sv <- lcqc_db_set_verdict(db, a3$analysis_id, "fail", reason = "visible tailing")
  expect_identical(arow(db, a3$analysis_id)$verdict_source, "override")
  expect_identical(sv$column_status, "failed")
  a4 <- rec_testmix(db, "C18-0004", method_version = fm$version, verdict = "fail", verdict_reason = "peak shape")
  expect_identical(a4$verdict_source, "override")
  #the way to pass a fail: change the specification
  sp <- spec_table(db, fm$version)
  sp$upper[sp$metric == "bp"] <- 250
  expect_identical(lcqc_db_spec_one_off(db, a1$analysis_id, sp, reason = "250 bar agreed")$verdict, "pass")
  #a method without specifications: a verdict by hand is 'manual', pass included
  a5 <- db_rec(db, "C18-0005", verdict = "pass", method_version = r$version)
  expect_identical(a5$verdict_source, "manual")
  expect_hashes_ok(db)
})

test_that("a one-off specification of a replicate group: members and the group evaluated against the set", {
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  expect_identical(g$auto_verdict, "pass")
  stats0 <- grow(db, g$group_id)$stats_json
  sp <- spec_table(db, x$version)
  sp$lower[sp$metric == "N_USP"] <- 20000
  #a member alone is refused: the group decides
  expect_db_error(lcqc_db_spec_one_off(db, x$a[1], sp, reason = "x"), "lcqc_db_rule", "grouped")
  gn <- sprintf("G-%06d", g$group_id)
  go <- lcqc_db_spec_one_off(db, gn, sp, reason = "20000 plates for this order")
  expect_identical(go$auto_verdict, "fail")
  expect_identical(go$verdict, "fail")
  expect_identical(go$verdict_source, "auto")
  expect_identical(go$spec_source, "one_off")
  expect_identical(go$column_status, "failed")
  gr <- grow(db, g$group_id)
  expect_true(is.na(gr$invalidated_at))
  expect_identical(gr$eval_id, go$eval_id)
  expect_identical(gr$stats_json, stats0)
  ge <- lcqc_db_evaluations(db, gn)
  expect_identical(ge$cause, c("group", "one_off"))
  expect_identical(ge$spec_source, c("version", "one_off"))
  for (id in x$a) {
    m <- arow(db, id)
    expect_identical(m$verdict, "fail")
    expect_identical(m$verdict_source, "group")
    e <- lcqc_db_evaluations(db, id)
    expect_identical(e$cause, c("record", "one_off"))
    expect_identical(e$spec_json[2], ge$spec_json[2])
  }
  expect_identical(unique(lcqc_db_analyses(db, serial = "C18-0001")$spec_source), "one_off")
  expect_identical(lcqc_db_list(db, "column", filters = list(spec_source = "one_off"))$serial, "C18-0001")
  ev <- q(db, "SELECT reason FROM event WHERE entity = 'replicate_group' AND action = 'one_off'")
  expect_identical(ev$reason, "20000 plates for this order")
  expect_hashes_ok(db)
  #a passing set: the group's automatic verdict follows, and the members mirror it
  sp2 <- spec_table(db, x$version)
  sp2$lower[sp2$metric == "N_USP"] <- 13000
  go2 <- lcqc_db_spec_one_off(db, gn, sp2, reason = "13000 plates")
  expect_identical(go2$verdict, "pass")
  expect_identical(arow(db, x$a[2])$verdict, "pass")
  expect_identical(lcqc_db_evaluations(db, gn)$cause, c("group", "one_off", "one_off"))
  #a rejection by hand stays when the set changes again; a pass by hand against a fail is refused
  lcqc_db_group_set_verdict(db, gn, "fail", reason = "split peak seen")
  go3 <- lcqc_db_spec_one_off(db, gn, sp, reason = "20000 plates after all")
  expect_identical(go3$auto_verdict, "fail")
  expect_identical(go3$verdict_source, "override")
  expect_db_error(lcqc_db_group_set_verdict(db, gn, "pass", reason = "x"), "lcqc_db_rule", "override_pass")
  #an invalidated group is refused
  lcqc_db_group_invalidate(db, gn, reason = "regroup")
  expect_db_error(lcqc_db_spec_one_off(db, gn, sp, reason = "x"), "lcqc_db_rule", "invalidated")
  expect_hashes_ok(db)
})

test_that("a group is formed against the one set its members were evaluated against", {
  db <- local_test_db()
  x <- group_fixture(db)
  sp <- spec_table(db, x$version)
  sp$lower[sp$metric == "N_USP"] <- 13000
  lcqc_db_spec_one_off(db, x$a[1], sp, reason = "13000 plates")
  expect_db_error(lcqc_db_group_save(db, x$a), "lcqc_db_rule", "group_spec")
  for (id in x$a[2:3]) lcqc_db_spec_one_off(db, id, sp, reason = "13000 plates")
  g <- lcqc_db_group_save(db, x$a)
  e <- lcqc_db_evaluations(db, sprintf("G-%06d", g$group_id))
  expect_identical(e$spec_source, "one_off")
  expect_identical(e$spec_json, lcqc_db_evaluations(db, x$a[1])$spec_json[2])
  expect_hashes_ok(db)
})

test_that("save as new specification: a new approved version (self-approved), the analysis evaluated against it", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  run_id <- data.frame(uid = q(db, "SELECT uid FROM method_peak WHERE version_id = ? ORDER BY seq", fm$version)$uid,
                       peak_no = c(1L, 2L, 4L, 3L))
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200), ident = run_id)
  expect_identical(a$auto_verdict, "fail")
  expect_true("ident_mismatch" %in% a$flags)
  sp <- spec_table(db, fm$version)
  sp$upper[sp$metric == "bp"] <- 250
  expect_error(lcqc_db_spec_save_version(db, a$analysis_id, sp, reason = ""), class = "lcqc_db_reason_needed")
  expect_db_error(lcqc_db_spec_save_version(db, a$analysis_id, spec_table(db, fm$version), reason = "x"),
                  "lcqc_db_rule", "spec_unchanged")
  sv <- as_login(db, "TESTDOM\\operator", function(db) {
    lcqc_db_spec_save_version(db, a$analysis_id, sp, reason = "bp limit raised to 250 bar")
  })
  expect_identical(sv$version_no, 2L)
  expect_identical(sv$auto_verdict, "pass")
  expect_identical(sv$verdict, "pass")
  expect_identical(sv$spec_source, "version")
  expect_identical(sv$column_status, "passed")
  #the flags of the run are kept under the copy (they cannot be recomputed from the stored results)
  expect_true("ident_mismatch" %in% sv$flags)
  #the new version: approved by the operator's own login, the old one retired, the specifications changed
  nv <- lcqc_db_method_definition(db, sv$version_id)
  expect_identical(nv$version$status, "approved")
  expect_identical(nv$version$approved_by, "TESTDOM\\operator")
  expect_match(nv$version$change_note, sprintf("Specification changed from A-%06d: bp limit raised", a$analysis_id),
               fixed = TRUE)
  expect_identical(nv$specs$upper[nv$specs$metric == "bp"], 250)
  expect_identical(nrow(nv$specs), 8L)
  expect_identical(nrow(nv$peaks), 4L)
  expect_identical(nv$version$settings_sha256, lcqc_db_method_definition(db, fm$version)$version$settings_sha256)
  expect_identical(lcqc_db_method_definition(db, fm$version)$version$status, "retired")
  st <- q(db, "SELECT by_login, detail FROM event WHERE entity = 'method_version' AND entity_id = ? AND action = 'status'",
          sv$version_id)
  expect_identical(st$by_login, "TESTDOM\\operator")
  expect_true(isTRUE(jsonlite::fromJSON(st$detail)$self_approved))
  #the analysis: evaluated against the new version; its own method version (the settings used) unchanged
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause, c("record", "evaluate"))
  expect_identical(e$version_id[2], as.integer(sv$version_id))
  expect_identical(arow(db, a$analysis_id)$method_version_id, as.integer(fm$version))
  #from a version that is no longer the approved one: refused
  a2 <- rec_testmix(db, "C18-0002", method_version = fm$version, run_values = list(bp = 200))
  expect_db_error(lcqc_db_spec_save_version(db, a2$analysis_id, sp, reason = "x"), "lcqc_db_rule",
                  "version_not_current")
  expect_hashes_ok(db)
})

test_that("save as new specification from a replicate group: the group is formed again under the new version", {
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  sp <- spec_table(db, x$version)
  sp$lower[sp$metric == "N_USP"] <- 13000
  expect_db_error(lcqc_db_spec_save_version(db, x$a[1], sp, reason = "x"), "lcqc_db_rule", "grouped")
  sv <- lcqc_db_spec_save_version(db, sprintf("G-%06d", g$group_id), sp, reason = "13000 plates from now on")
  expect_equal(sv$replaced_group, g$group_id)
  expect_false(identical(sv$group_id, g$group_id))
  expect_identical(sv$n, 3L)
  old <- grow(db, g$group_id)
  expect_match(old$invalid_reason, sprintf("specification saved as version %d: 13000 plates", sv$version_no),
               fixed = TRUE)
  new <- grow(db, sv$group_id)
  expect_identical(new$method_version_id, as.integer(sv$version_id))
  expect_identical(jsonlite::fromJSON(new$members), jsonlite::fromJSON(old$members))
  for (id in x$a) {
    m <- arow(db, id)
    expect_identical(m$group_id, as.integer(sv$group_id))
    expect_identical(m$verdict_source, "group")
    expect_identical(q(db, "SELECT version_id FROM evaluation WHERE eval_id = ?", m$eval_id)$version_id,
                     as.integer(sv$version_id))
  }
  expect_identical(lcqc_db_method_definition(db, sv$version_id)$specs$lower[sp$metric == "N_USP"], 13000)
  expect_hashes_ok(db)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Review of the WP1 follow-up (one-off specification, save as new specification, group rule): regressions
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("a pass set by hand before the first evaluation does not become a pass against the evaluation", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  #no method version at record: no evaluation, the pass is 'manual'
  a <- rec_testmix(db, "C18-0001")
  lcqc_db_set_verdict(db, a$analysis_id, "pass")
  expect_identical(arow(db, a$analysis_id)$verdict_source, "manual")
  ev <- lcqc_db_evaluate(db, a$analysis_id, version = fm$version, reason = "checked against the method")
  expect_identical(ev$auto_verdict, "incomplete")
  expect_true(is.na(ev$verdict))
  expect_identical(ev$verdict_source, "auto")
  expect_false(identical(ev$column_status, "passed"))
  vev <- q(db, "SELECT reason FROM event WHERE entity = 'analysis' AND entity_id = ? AND action = 'verdict'
                ORDER BY event_id", a$analysis_id)
  expect_identical(vev$reason[nrow(vev)], "checked against the method")
  am <- lcqc_db_amend_run_values(db, a$analysis_id, list(bp = 200), reason = "bp noted late")
  expect_identical(am$auto_verdict, "fail")
  expect_identical(am$verdict, "fail")
  expect_identical(am$verdict_source, "auto")
  expect_identical(am$column_status, "failed")
  #a version without specifications at record (manual pass), evaluated later against one with specifications
  v0 <- fake_version_from(db, fm, drop = fake_method_specs()$metric)
  b <- rec_testmix(db, "C18-0002", method_version = v0, verdict = "pass")
  expect_identical(b$verdict_source, "manual")
  eb <- lcqc_db_evaluate(db, b$analysis_id, version = fm$version, reason = "the method's limits")
  expect_true(is.na(eb$verdict))
  expect_identical(eb$verdict_source, "auto")
  #a pass the evaluation confirms stays (marked auto); a rejection by hand stays as an override
  c3 <- rec_testmix(db, "C18-0003")
  lcqc_db_set_verdict(db, c3$analysis_id, "fail")
  ec <- lcqc_db_evaluate(db, c3$analysis_id, version = fm$version, reason = "checked")
  expect_identical(ec$verdict, "fail")
  expect_identical(ec$verdict_source, "override")
  expect_hashes_ok(db)
})

test_that("save as new specification from a group keeps a rejection by hand on the group formed again", {
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  gn <- sprintf("G-%06d", g$group_id)
  lcqc_db_group_set_verdict(db, gn, "fail", reason = "split peak seen")
  sp <- spec_table(db, x$version)
  sp$lower[sp$metric == "N_USP"] <- 13000
  sv <- lcqc_db_spec_save_version(db, gn, sp, reason = "13000 plates from now on")
  expect_identical(sv$auto_verdict, "pass")
  expect_identical(sv$verdict, "fail")
  expect_identical(sv$verdict_source, "override")
  expect_identical(sv$column_status, "failed")
  new <- grow(db, sv$group_id)
  expect_identical(new$verdict, "fail")
  expect_identical(new$verdict_source, "override")
  expect_identical(new$verdict_reason, "split peak seen")
  for (id in x$a) {
    m <- arow(db, id)
    expect_identical(m$verdict, "fail")
    expect_identical(m$verdict_source, "group")
  }
  ev <- q(db, "SELECT reason, detail FROM event WHERE entity = 'replicate_group' AND entity_id = ? AND action = 'verdict'",
          sv$group_id)
  expect_identical(ev$reason, "split peak seen")
  expect_equal(jsonlite::fromJSON(ev$detail)$carried_from, g$group_id)
  expect_identical(db_status(db, "C18-0001")$status, "failed")
  expect_hashes_ok(db)
})

test_that("a re-processed analysis that is current again invalidates a group without it (R4)", {
  db <- local_test_db()
  x <- group_fixture(db)
  y <- rec_testmix(db, "C18-0001", method_version = x$version, reprocess_of = x$a[1], injected_at = inj(1),
                   run_values = list(bp = 150))
  g <- lcqc_db_group_save(db, c(y$analysis_id, x$a[2:3]))
  expect_identical(g$column_status, "passed")
  rel <- lcqc_db_set_relation(db, y$analysis_id, reason = "not a re-processing of A-1")
  expect_identical(rel$groups_invalidated_current, as.integer(g$group_id))
  gr <- grow(db, g$group_id)
  expect_false(is.na(gr$invalidated_at))
  expect_match(gr$invalid_reason, sprintf("A-%06d current again (re-processing A-%06d unlinked): not a re-processing",
                                          x$a[1], y$analysis_id), fixed = TRUE)
  expect_identical(arow(db, x$a[2])$verdict_source, "auto")
  #re-pointed to another analysis: the earlier one is current again too
  db2 <- local_test_db()
  x2 <- group_fixture(db2)
  y2 <- rec_testmix(db2, "C18-0001", method_version = x2$version, reprocess_of = x2$a[1], injected_at = inj(1),
                    run_values = list(bp = 150))
  g2 <- lcqc_db_group_save(db2, c(y2$analysis_id, x2$a[2:3]))
  z <- rec_testmix(db2, "C18-0002", method_version = x2$version, run_values = list(bp = 150))
  rel2 <- lcqc_db_set_relation(db2, y2$analysis_id, reprocess_of = z$analysis_id, reason = "linked to the wrong run")
  expect_identical(rel2$groups_invalidated_current, as.integer(g2$group_id))
  #nothing to do when no valid group misses it
  expect_identical(lcqc_db_set_relation(db2, y2$analysis_id, reason = "no relation")$groups_invalidated_current,
                   integer())
  expect_hashes_ok(db)
  expect_hashes_ok(db2)
})

test_that("evaluation.spec_json is NULL or a non-empty JSON array; the results hash covers any stored text", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER evaluation_no_update")
  for (bad in c("", "[]", "{}", "not json")) {
    expect_error(DBI::dbExecute(con, "UPDATE evaluation SET spec_json = ? WHERE eval_id = ?",
                                params = list(bad, a$eval_id)), "CHECK constraint")
  }
  DBI::dbDisconnect(con)
  expect_false(identical(.lcqc_eval_results_sha256(NULL, NULL, ""), .lcqc_eval_results_sha256(NULL, NULL, NA)))
  expect_identical(.lcqc_eval_results_sha256(NULL, NULL, NULL), .lcqc_eval_results_sha256(NULL, NULL, NA))
})

test_that("save as new specification is refused while a draft of the method is open; an older draft is confirmed", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200))
  sp <- spec_table(db, fm$version)
  sp$upper[sp$metric == "bp"] <- 250
  d <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "draft", copy_from = fm$version)
  e <- expect_db_error(lcqc_db_spec_save_version(db, a$analysis_id, sp, reason = "250 bar"), "lcqc_db_rule",
                       "draft_exists")
  expect_identical(e$draft_no, 2L)
  expect_identical(lcqc_db_method_definition(db, fm$version)$version$status, "approved")
  #an approved version newer than the draft: approving the draft needs the confirmation
  v3 <- fake_version_from(db, fm)
  ed <- expect_db_error(lcqc_db_method_version_status(db, d, "approved"), "lcqc_db_rule", "draft_older")
  expect_identical(ed$confirm, "draft_older")
  expect_identical(lcqc_db_method_definition(db, v3)$version$status, "approved")
  lcqc_db_method_version_status(db, d, "approved", confirm = "draft_older")
  expect_identical(lcqc_db_method_definition(db, v3)$version$status, "retired")
  st <- q(db, "SELECT detail FROM event WHERE entity = 'method_version' AND entity_id = ? AND action = 'status'", d)
  expect_true("draft_older" %in% jsonlite::fromJSON(st$detail)$confirmed)
})

test_that("lcqc_db_spec_preview: the one-off's checks, defaults and results, nothing written", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  sp <- spec_table(db, fm$version)
  sp$lower[sp$metric == "N_USP"] <- 14500.5
  sp$decimals[sp$metric == "N_USP"] <- NA
  n0 <- q(db, "SELECT COUNT(*) AS n FROM event")$n
  #the preview fills the empty decimals as the write does
  pv <- lcqc_db_spec_preview(db, a$analysis_id, sp)
  expect_identical(q(db, "SELECT COUNT(*) AS n FROM event")$n, n0)
  expect_identical(pv$spec_source, "one_off")
  expect_false(pv$unchanged)
  expect_false(is.na(pv$applied$decimals[pv$applied$metric == "N_USP"]))
  expect_identical(pv$verdict, "pass")
  o <- lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = "14500.5 plates")
  expect_identical(pv$auto_verdict, o$auto_verdict)
  st <- q(db, "SELECT spec_id, value_printed, limit_lower, pass FROM analysis_spec_result WHERE eval_id = ?
               ORDER BY spec_id", o$eval_id)
  pr <- pv$results[order(pv$results$spec_id), ]
  expect_identical(as.character(pr$value_printed), st$value_printed)
  expect_equal(as.numeric(pr$limit_lower), st$limit_lower)
  expect_identical(as.integer(pr$pass), st$pass)
  expect_true(lcqc_db_spec_preview(db, a$analysis_id, sp)$unchanged)
  #with another back pressure
  expect_identical(lcqc_db_spec_preview(db, a$analysis_id, sp, run_values = list(bp = 200))$auto_verdict, "fail")
  #a group: the members' evaluations against the set; a member alone is refused
  db2 <- local_test_db()
  x <- group_fixture(db2)
  g <- lcqc_db_group_save(db2, x$a)
  sp2 <- spec_table(db2, x$version)
  sp2$lower[sp2$metric == "N_USP"] <- 20000
  gp <- lcqc_db_spec_preview(db2, sprintf("G-%06d", g$group_id), sp2)
  expect_identical(gp$auto_verdict, "fail")
  expect_identical(gp$verdict, "fail")
  expect_db_error(lcqc_db_spec_preview(db2, x$a[1], sp2), "lcqc_db_rule", "grouped")
  expect_identical(lcqc_db_spec_one_off(db2, sprintf("G-%06d", g$group_id), sp2, reason = "20000")$auto_verdict,
                   gp$auto_verdict)
})

test_that("the Save dialog's changed specification is applied by lcqc_db_record() in the same transaction", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  sp <- spec_table(db, fm$version)
  sp$upper[sp$metric == "bp"] <- 250
  expect_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200), specs = sp),
               class = "lcqc_db_reason_needed")
  #a set refused leaves nothing behind
  bad <- sp
  bad$decimals[1] <- 9L
  expect_db_error(rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200), specs = bad,
                              spec_reason = "x"), "lcqc_db_rule", "definition")
  expect_db_error(rec_testmix(db, "C18-0001", run_values = list(bp = 200), specs = sp, spec_reason = "x"),
                  "lcqc_db_rule", "no_version")
  expect_identical(nrow(q(db, "SELECT * FROM analysis")), 0L)
  #a one-off specification: the record evaluation stores the set and the reason; no failed state in between
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200), specs = sp,
                   spec_reason = "customer accepts 250 bar")
  expect_identical(a$auto_verdict, "pass")
  expect_identical(a$verdict, "pass")
  expect_identical(a$spec_source, "one_off")
  expect_identical(a$column_status, "passed")
  e <- lcqc_db_evaluations(db, a$analysis_id)
  expect_identical(e$cause, "record")
  expect_identical(e$spec_source, "one_off")
  expect_identical(e$reason, "customer accepts 250 bar")
  expect_identical(nrow(q(db, "SELECT * FROM event WHERE entity = 'analysis' AND entity_id = ? AND action = 'verdict'",
                          a$analysis_id)), 0L)
  cr <- jsonlite::fromJSON(q(db, "SELECT detail FROM event WHERE entity = 'analysis' AND entity_id = ? AND action = 'create'",
                             a$analysis_id)$detail, simplifyVector = FALSE)
  expect_identical(cr$spec_source, "one_off")
  expect_identical(cr$spec_changes[[1]]$metric, "bp")
  expect_identical(lcqc_db_method_definition(db, fm$version)$version$status, "approved")
  #saved as a new specification: the version is saved and approved, the analysis linked to it and evaluated
  b <- rec_testmix(db, "C18-0002", method_version = fm$version, run_values = list(bp = 200), specs = sp,
                   spec_reason = "250 bar from now on", spec_save = "version")
  expect_identical(b$version_no, 2L)
  expect_identical(b$spec_source, "version")
  expect_identical(b$auto_verdict, "pass")
  expect_identical(arow(db, b$analysis_id)$method_version_id, as.integer(b$version_id))
  expect_identical(lcqc_db_method_definition(db, fm$version)$version$status, "retired")
  expect_match(lcqc_db_method_definition(db, b$version_id)$version$change_note, "250 bar from now on", fixed = TRUE)
  #the record check previews against the changed set
  f <- fake_lcqc()
  sm <- .lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary()
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  lcqc_db_product_save(db, list(default_method = fm$method), id = r$products[["P250"]], reason = "test mix method")
  sp3 <- spec_table(db, b$version_id)
  sp3$upper[sp3$metric == "bp"] <- 180
  chk <- lcqc_db_record_check(db, f, column = "C18-0004", summary = sm, run_values = list(bp = 200), specs = sp3)
  expect_identical(chk$evaluation$auto_verdict, "fail")
  expect_identical(chk$evaluation$spec_source, "one_off")
  expect_identical(lcqc_db_record_check(db, f, column = "C18-0004", summary = sm, run_values = list(bp = 200))$evaluation$auto_verdict,
                   "pass")
  expect_hashes_ok(db)
})

test_that("editing a one-off again keeps its earlier changes; lcqc_db_spec_set gives the set applied", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 200))
  s0 <- lcqc_db_spec_set(db, a$analysis_id)
  expect_identical(attr(s0, "spec_source"), "version")
  sp <- spec_table(db, fm$version)
  sp$upper[sp$metric == "bp"] <- 250
  sp$label <- NA_character_
  sp$label[sp$metric == "N_USP"] <- "Plates"
  sp$on_certificate <- 1L
  sp$on_certificate[sp$metric == "rt"] <- 0L
  lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = "250 bar")
  s1 <- lcqc_db_spec_set(db, a$analysis_id)
  expect_identical(attr(s1, "spec_source"), "one_off")
  expect_identical(s1$label[s1$metric == "N_USP"], "Plates")
  expect_identical(s1$upper[s1$metric == "bp"], 250)
  expect_true("peak_name" %in% names(s1))
  #only k's lower limit changed, from a table without the label and on_certificate columns
  sp2 <- spec_table(db, fm$version)
  sp2$upper[sp2$metric == "bp"] <- 250
  sp2$lower[sp2$metric == "k"] <- 3.5
  lcqc_db_spec_one_off(db, a$analysis_id, sp2, reason = "k 3.5")
  s2 <- lcqc_db_spec_set(db, a$analysis_id)
  expect_identical(s2$label[s2$metric == "N_USP"], "Plates")
  expect_identical(s2$on_certificate[s2$metric == "rt"], 0L)
  expect_equal(s2$lower[s2$metric == "k"], 3.5)
  #the set given back as it is: nothing to change
  expect_db_error(lcqc_db_spec_one_off(db, a$analysis_id, s2, reason = "x"), "lcqc_db_rule", "spec_unchanged")
})

test_that("a one-off group whose member is re-processed: group_spec names the sets; the set applied to the new one", {
  db <- local_test_db()
  x <- group_fixture(db)
  g <- lcqc_db_group_save(db, x$a)
  sp <- spec_table(db, x$version)
  sp$lower[sp$metric == "N_USP"] <- 13000
  lcqc_db_spec_one_off(db, sprintf("G-%06d", g$group_id), sp, reason = "13000 plates")
  y <- rec_testmix(db, "C18-0001", method_version = x$version, reprocess_of = x$a[1], injected_at = inj(1),
                   run_values = list(bp = 150))
  expect_equal(y$group_invalidated, g$group_id)
  e <- expect_db_error(lcqc_db_group_save(db, c(y$analysis_id, x$a[2:3])), "lcqc_db_rule", "group_spec")
  expect_identical(e$analyses$spec_source[e$analyses$analysis_id == y$analysis_id], "version")
  expect_identical(unique(e$analyses$spec_source[e$analyses$analysis_id != y$analysis_id]), "one_off")
  expect_match(conditionMessage(e), sprintf("A-%06d (the version's own)", y$analysis_id), fixed = TRUE)
  lcqc_db_spec_one_off(db, y$analysis_id, lcqc_db_spec_set(db, x$a[2]), reason = "the group's 13000 plates")
  g2 <- lcqc_db_group_save(db, c(y$analysis_id, x$a[2:3]))
  expect_identical(lcqc_db_evaluations(db, sprintf("G-%06d", g2$group_id))$spec_source, "one_off")
  expect_hashes_ok(db)
})

test_that("ending a one-off that removed a specification records it as added back; unknown spec_source refused", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  sp <- spec_table(db, fm$version)
  lcqc_db_spec_one_off(db, a$analysis_id, sp[sp$metric != "bp", "uid", drop = FALSE], reason = "no bp")
  back <- lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = "bp back")
  expect_identical(back$spec_source, "version")
  ev <- q(db, "SELECT detail FROM event WHERE entity = 'analysis' AND entity_id = ? AND action = 'evaluate'
               ORDER BY event_id DESC LIMIT 1", a$analysis_id)
  ch <- jsonlite::fromJSON(ev$detail, simplifyVector = FALSE)$spec_changes
  expect_identical(length(ch), 1L)
  expect_identical(ch[[1]]$metric, "bp")
  expect_true(isTRUE(ch[[1]]$added))
  expect_error(lcqc_db_analyses(db, spec_source = "oneoff"), "Unknown 'spec_source'")
  expect_error(lcqc_db_list(db, "column", filters = list(spec_source = "oneoff")), "Unknown 'spec_source'")
  expect_identical(nrow(lcqc_db_analyses(db, spec_source = "version")), 1L)
})
