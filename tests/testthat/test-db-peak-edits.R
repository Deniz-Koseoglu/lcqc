# Manual peak edits in the database (PE4, peak editor spec 6.1, 6.2, 6.4, Q3, Q5; WP5 plan A1, C7): the record's
# counts and edit hash (manifest version 2), the flags peak_edit, peaks_excluded and peaks_excluded_unclaimed, the
# automatic verdict of the unedited analysis in the flag detail, the four-eyes rule of edits that turn a fail into a
# pass (acknowledgements and certificate rule 3), the certificate payload without the edits, re-evaluation, and the
# Analyses columns of the WP5 plan (G2).

pe_cq <- function(db, sql, ...) lcqc_db_read(db, function(con) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
})
pe_fake_pdf <- function(payload, file, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
  grDevices::pdf(file, width = 8.27, height = 11.69)
  grid::grid.newpage()
  grid::grid.text(paste(payload$number, lang))
  grDevices::dev.off()
  invisible(file)
}
pe_check_ok <- function(db) {
  ck <- lcqc_db_check(db, "full")
  bad <- ck$problems[ck$problems$severity == "error", , drop = FALSE]
  expect_identical(nrow(bad), 0L, info = paste(bad$check, bad$object, bad$detail, collapse = "; "))
}

# A registry, the test-mix method, the version for edited analyses (made the product's default method through its
# method), a product using it with column C18-0101, the definition, and the split test mix's merge log by
# TESTDOM\ana. max_pct: unassigned_max_pct of the version.
pe_fixture <- function(db, max_pct = NULL) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- pe_version(db, fm, unassigned_max_pct = max_pct)
  p <- lcqc_db_product_save(db, list(part_number = "TM-150", name = "C18 test-mix column", line = r$lines[1],
                                     length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = fm$method))
  lcqc_db_columns_add(db, c("C18-0101", "C18-0102"), product = p, lot = r$lots[["A"]])
  def <- lcqc_db_method_definition(db, v)
  det <- lcqc_process(fake_testmix("C18-0101", split = TRUE), fake_settings(), method = def,
                      conditions = list(bp = 150), steps = "detect")$outputs$detect
  list(r = r, fm = fm, version = v, def = def, log = pe_merge_log(det))
}
pe_rec <- function(db, fx, file, serial = "C18-0101", ...) {
  lcqc_db_record(db, file, column = serial, method_version = fx$version, run_values = list(bp = 150), ...)
}
pe_detail <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)

test_that("an edited analysis: counts, edit hash in manifest v2, the automatic verdict fail -> pass, full check", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  f <- pe_file(fx$def, "C18-0101", log = fx$log, split = TRUE)
  run <- attr(f, "run")
  expect_identical(run$auto_verdict, "pass")
  # the Save dialog's check: the counts and the evaluation with its flag detail
  chk <- lcqc_db_record_check(db, f, column = "C18-0101", run_values = list(bp = 150))
  expect_identical(chk$peak_edits$merged, 1L)
  expect_identical(chk$peak_edits$n_peaks, run$summary$meta$n_peaks_edited)
  expect_identical(chk$peak_edits$n_excluded, 0L)
  expect_true("peak_edit" %in% chk$evaluation$flags)
  d <- chk$evaluation$flag_detail$peak_edit
  expect_identical(d$automatic$verdict, "fail")
  expect_identical(d$edited_verdict, "pass")
  expect_true(d$fail_to_pass)
  expect_identical(unlist(d$by), "TESTDOM\\ana")
  expect_identical(unlist(d$reasons), "naphthalene split by the detection")
  expect_identical(unlist(d$lines), run$bundle$peak_edits$log$text)
  expect_identical(d$counts$merged, 1L)
  expect_true(d$peaks[[1]]$possible_split)
  expect_identical(d$peaks[[1]]$fate, "merged")
  expect_identical(vapply(d$automatic$failing, function(x) x$metric, ""), "n_peaks")
  # the record
  rec <- pe_rec(db, fx, f)
  expect_identical(rec$auto_verdict, "pass")
  expect_identical(rec$flags, "peak_edit")
  expect_identical(pe_detail(rec$flag_detail)$peak_edit$automatic$verdict, "fail")
  a <- pe_cq(db, "SELECT * FROM analysis WHERE analysis_id = ?", rec$analysis_id)
  expect_identical(a$n_peaks_edited, run$summary$meta$n_peaks_edited)
  expect_identical(a$n_peaks_excluded, 0L)
  expect_identical(a$peak_edits_sha256, lcqc:::.lcqc_peak_edits_sha256(fx$log))
  m <- jsonlite::fromJSON(lcqc_db_read(db, function(con) lcqc_record_manifest(con, rec$analysis_id)))
  expect_identical(m$peak_edits_sha256, a$peak_edits_sha256)
  expect_identical(m$n_peaks_edited, a$n_peaks_edited)
  expect_identical(m$n_peaks_excluded, 0L)
  # the evaluation keeps the detail; its results hash covers it
  ev <- lcqc_db_evaluations(db, rec$analysis_id)
  expect_identical(ev$flag_detail, rec$flag_detail)
  pe_check_ok(db)
  h <- lcqc:::.lcqc_eval_results_sha256
  expect_false(identical(h(NULL, NULL, NULL, rec$flag_detail), h(NULL, NULL, NULL)))
  expect_identical(h(NULL, NULL, NULL, NA_character_), h(NULL, NULL, NULL))
})

test_that("the edit hash: a computing column changes it, at, by and reason do not; the columns are frozen", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  log2 <- fx$log
  log2$by <- "TESTDOM\\other"
  log2$reason <- "another reason"
  log2$at <- "2026-12-25T08:00:00Z"
  r1 <- pe_rec(db, fx, pe_file(fx$def, "C18-0101", log = fx$log, split = TRUE))
  r2 <- pe_rec(db, fx, pe_file(fx$def, "C18-0102", log = log2, split = TRUE))
  h <- pe_cq(db, "SELECT analysis_id, peak_edits_sha256 FROM analysis ORDER BY analysis_id")
  expect_identical(h$peak_edits_sha256[1], h$peak_edits_sha256[2])
  log3 <- fx$log
  log3$how <- if (identical(log3$how, "left")) "right" else "left"
  expect_false(identical(lcqc:::.lcqc_peak_edits_sha256(log3), h$peak_edits_sha256[1]))
  # changed outside LCQC: refused by the trigger
  raw <- raw_db_con(db$path)
  expect_error(DBI::dbExecute(raw, "UPDATE analysis SET n_peaks_edited = 0 WHERE analysis_id = ?",
                              params = list(r1$analysis_id)), "identity_frozen")
  DBI::dbDisconnect(raw)
})

test_that("an analysis without edits: no flags, counts 0, no edit hash", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  rec <- pe_rec(db, fx, pe_file(fx$def, "C18-0101"))
  a <- pe_cq(db, "SELECT n_peaks_edited, n_peaks_excluded, peak_edits_sha256 FROM analysis WHERE analysis_id = ?",
             rec$analysis_id)
  expect_identical(c(a$n_peaks_edited, a$n_peaks_excluded), c(0L, 0L))
  expect_true(is.na(a$peak_edits_sha256))
  expect_false(any(lcqc:::.lcqc_edit_flags %in% rec$flags))
  expect_true(is.na(rec$flag_detail))
  # a 1.3.0 test file (no evaluation): 0 as well
  r <- db_rec(db, "C18-0002")
  a <- pe_cq(db, "SELECT n_peaks_edited, n_peaks_excluded FROM analysis WHERE analysis_id = ?", r$analysis_id)
  expect_identical(c(a$n_peaks_edited, a$n_peaks_excluded), c(0L, 0L))
  # the Analyses list (G2): the Phase 3 columns
  al <- lcqc_db_analyses(db)
  expect_true(all(c("format_version", "auto_verdict", "verdict_source", "group_id", "g_number", "batch_id", "b_number",
                    "injection_no", "eval_id", "n_peaks_edited", "n_peaks_excluded") %in% names(al)))
  expect_identical(al$n_peaks_edited[al$analysis_id == rec$analysis_id], 0L)
  expect_identical(al$format_version[al$analysis_id == rec$analysis_id], 2L)
})

test_that("the automatic verdict not available: deconvolution, or a file that cannot be processed again", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  testthat::local_mocked_bindings(.lcqc_unedited_run = function(ct, method = NULL) stop("no raw file"), .package = "lcqc")
  rec <- pe_rec(db, fx, pe_file(fx$def, "C18-0101", log = fx$log, split = TRUE))
  d <- pe_detail(rec$flag_detail)$peak_edit
  expect_identical(d$automatic, "not_available")
  expect_identical(d$automatic_reason, "processing")
  expect_false(d$fail_to_pass)
  expect_identical(rec$flags, "peak_edit")
  un <- lcqc:::.lcqc_unedited_summary(list(), "x", list(steps = c("detect", "dconv"), version = list(uid = "u")))
  expect_identical(un$not_available, "deconvolution")
})

test_that("excluded peaks: information flag, blocking only for an unclaimed peak over the version's limit", {
  db <- local_test_db()
  fx <- pe_fixture(db, max_pct = 1)
  m <- fx$def
  det <- lcqc_process(fake_testmix("C18-0101", impurity = TRUE), fake_settings(), method = m,
                      conditions = list(bp = 150), steps = "detect")$outputs$detect
  pe <- det$results$Peak_Extents
  imp <- which.min(abs(pe$rt_finmax - 5.0))
  noise <- which.min(pe$top_pa)
  # a noise peak: information only
  r1 <- pe_rec(db, fx, pe_file(m, "C18-0101", format = 1L, excluded = noise, impurity = TRUE))
  expect_true("peaks_excluded" %in% r1$flags)
  expect_false("peaks_excluded_unclaimed" %in% r1$flags)
  d <- pe_detail(r1$flag_detail)$peaks_excluded
  expect_identical(d$n, 1L)
  expect_false(d$peaks[[1]]$blocking)
  # the impurity (about 1.8 % of the area, outside every window): blocking
  r2 <- pe_rec(db, fx, pe_file(m, "C18-0102", format = 1L, excluded = imp, impurity = TRUE))
  expect_true(all(c("peaks_excluded", "peaks_excluded_unclaimed") %in% r2$flags))
  d <- pe_detail(r2$flag_detail)$peaks_excluded
  expect_false(d$peaks[[1]]$claimed)
  expect_true(d$peaks[[1]]$blocking)
  expect_identical(d$unassigned_max_pct, 1L)
  expect_identical(pe_cq(db, "SELECT n_peaks_excluded FROM analysis WHERE analysis_id = ?", r2$analysis_id)[[1]], 1L)
  # a claimed peak (a part of the naphthalene window) never blocks
  expect_true(lcqc:::.lcqc_window_claims(6.05, list(peaks = fake_method_peaks()), NULL, NULL))
  expect_false(lcqc:::.lcqc_window_claims(5.0, list(peaks = fake_method_peaks()), NULL, NULL))
  # without a method version: no evaluation, no flags; the count is recorded
  f3 <- pe_file(m, "C18-0101", format = 1L, excluded = imp, impurity = TRUE)
  r3 <- lcqc_db_record(db, f3, column = "C18-0001", reasons = list(raw_duplicate = "same injection, other test"))
  expect_identical(r3$flags, character())
  expect_identical(pe_cq(db, "SELECT n_peaks_excluded FROM analysis WHERE analysis_id = ?", r3$analysis_id)[[1]], 1L)
})

test_that("four-eyes on: the editor cannot acknowledge an edit that turned a fail into a pass; off: recorded", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  lcqc_db_cert_settings(db, list(four_eyes = TRUE), reason = "second person")
  f <- pe_file(fx$def, "C18-0101", log = fx$log, split = TRUE)
  # at record: the editor (any case, with or without the domain) is refused
  e <- expect_error(as_login(db, "testdom\\ANA", function(d) pe_rec(d, fx, f, acks = list(peak_edit = "checked"))),
                    class = "lcqc_db_rule")
  expect_identical(e$code, "four_eyes_edit")
  e <- expect_error(as_login(db, "ana", function(d) pe_rec(d, fx, f, acks = list(peak_edit = "checked"))),
                    class = "lcqc_db_rule")
  expect_identical(e$code, "four_eyes_edit")
  expect_true(lcqc:::.lcqc_login_same("OTHERDOM\\ana", "ana"))
  expect_false(lcqc:::.lcqc_login_same("OTHERDOM\\ana", "TESTDOM\\ana"))
  # saved by the editor without the acknowledgement; lcqc_db_acknowledge() refuses the editor, accepts another login
  rec <- as_login(db, "TESTDOM\\ana", function(d) pe_rec(d, fx, f))
  e <- expect_error(as_login(db, "TESTDOM\\ana", function(d) lcqc_db_acknowledge(d, rec$eval_id, "peak_edit", "ok")),
                    class = "lcqc_db_rule")
  expect_identical(e$code, "four_eyes_edit")
  ak <- as_login(db, "TESTDOM\\rev", function(d) lcqc_db_acknowledge(d, rec$eval_id, "peak_edit", "edits checked"))
  expect_identical(ak$acks$peak_edit, "edits checked")
  ev <- lcqc_db_evaluations(db, rec$analysis_id)
  expect_identical(ev$flag_detail[ev$current], rec$flag_detail)
  # off: the editor's acknowledgement is recorded
  lcqc_db_cert_settings(db, list(four_eyes = FALSE), reason = "self allowed")
  f2 <- pe_file(fx$def, "C18-0102", log = fx$log, split = TRUE)
  r2 <- as_login(db, "TESTDOM\\ana", function(d) pe_rec(d, fx, f2, acks = list(peak_edit = "checked")))
  expect_identical(pe_cq(db, "SELECT acks FROM evaluation WHERE eval_id = ?", r2$eval_id)[[1]],
                   "{\"peak_edit\":\"checked\"}")
  pe_check_ok(db)
})

test_that("certificate: refused with four_eyes_edit for the editor's acknowledgement; the payload never holds the edits", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  testthat::local_mocked_bindings(.lcqc_cert_render = pe_fake_pdf, .package = "lcqc")
  local_ship_gate_off()
  lcqc_db_cert_settings(db, list(default_template = fx$fm$template, four_eyes = TRUE), reason = "set up")
  f <- pe_file(fx$def, "C18-0101", log = fx$log, split = TRUE)
  rec <- as_login(db, "TESTDOM\\ana", function(d) pe_rec(d, fx, f))
  # not acknowledged: the flag blocks
  e <- expect_error(lcqc_db_certificate_request(db, "C18-0101"), class = "lcqc_cert_rules")
  expect_true("unacknowledged" %in% e$rules$code)
  # acknowledged by the editor in the request: four_eyes_edit
  e <- expect_error(as_login(db, "TESTDOM\\ana", function(d) {
    lcqc_db_certificate_request(d, "C18-0101", acks = list(peak_edit = "I checked my edits"))
  }), class = "lcqc_cert_rules")
  expect_true("four_eyes_edit" %in% e$rules$code[e$rules$state == "refuse"])
  expect_identical(lcqc_labels("en", "cert_rule")[["four_eyes_edit"]] != "", TRUE)
  # acknowledged by a second person: requested, approved and issued
  as_login(db, "TESTDOM\\rev", function(d) lcqc_db_acknowledge(d, rec$eval_id, "peak_edit", "edits checked"))
  q <- as_login(db, "TESTDOM\\rev", function(d) lcqc_db_certificate_request(d, "C18-0101"))
  as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_approve(d, q$request_id))
  ce <- pe_cq(db, "SELECT payload_json FROM certificate")
  expect_identical(nrow(ce), 1L)
  pl <- ce$payload_json
  for (w in c("peak_edit", "peaks_excluded", "edits checked", "naphthalene split", "Manual peak edits", "edited",
              "TESTDOM\\\\ana")) {
    expect_false(grepl(w, pl, fixed = TRUE), info = w)
  }
  pe_check_ok(db)
})

test_that("a re-evaluation carries the edits: flags and detail, also against another version", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  rec <- pe_rec(db, fx, pe_file(fx$def, "C18-0101", log = fx$log, split = TRUE))
  am <- lcqc_db_amend_run_values(db, rec$analysis_id, list(bp = 160), reason = "bp read late")
  expect_true("peak_edit" %in% am$flags)
  d0 <- pe_detail(rec$flag_detail)$peak_edit
  ev <- lcqc_db_evaluations(db, rec$analysis_id)
  d1 <- pe_detail(ev$flag_detail[ev$current])$peak_edit
  expect_identical(d1$automatic, d0$automatic)
  expect_true(d1$fail_to_pass)
  # another version: the automatic verdict of the earlier version is dropped, fail -> pass stays
  ev2 <- lcqc_db_evaluate(db, rec$analysis_id, version = fx$fm$version, reason = "other version")
  expect_true("peak_edit" %in% ev2$flags)
  ev <- lcqc_db_evaluations(db, rec$analysis_id)
  d2 <- pe_detail(ev$flag_detail[ev$current])$peak_edit
  expect_identical(d2$automatic, "not_available")
  expect_identical(d2$automatic_reason, "other_version")
  expect_true(d2$fail_to_pass)
  pe_check_ok(db)
})

test_that("four-eyes on: an editor's acknowledgement on a replicate group neither passes nor is accepted (gate)", {
  db <- local_test_db()
  fx <- pe_fixture(db)
  testthat::local_mocked_bindings(.lcqc_cert_render = pe_fake_pdf, .package = "lcqc")
  local_ship_gate_off()
  lcqc_db_cert_settings(db, list(default_template = fx$fm$template, four_eyes = TRUE), reason = "set up")
  ids <- vapply(1:2, function(k) {
    s <- (k - 1) * 0.001
    det <- lcqc_process(fake_testmix("C18-0101", split = TRUE, shift = s), fake_settings(), method = fx$def,
                        conditions = list(bp = 150), steps = "detect")$outputs$detect
    f <- pe_file(fx$def, "C18-0101", log = pe_merge_log(det), split = TRUE, shift = s)
    as.numeric(as_login(db, "TESTDOM\\ana", function(d) pe_rec(d, fx, f))$analysis_id)
  }, 0)
  g <- as_login(db, "TESTDOM\\ana", function(d) lcqc_db_group_save(d, ids))
  ge <- pe_cq(db, "SELECT flags FROM evaluation WHERE eval_id = ?", g$eval_id)
  expect_true(grepl("peak_edit", ge$flags, fixed = TRUE))
  # the editor acknowledges on the group: refused like on the analysis
  e <- expect_error(as_login(db, "TESTDOM\\ana", function(d) lcqc_db_acknowledge(d, g$eval_id, "peak_edit", "ok")),
                    class = "lcqc_db_rule")
  expect_identical(e$code, "four_eyes_edit")
  # acknowledged on the group by the editor while four-eyes was off: rule 3 refuses once it is on
  lcqc_db_cert_settings(db, list(four_eyes = FALSE), reason = "self allowed")
  as_login(db, "TESTDOM\\ana", function(d) lcqc_db_acknowledge(d, g$eval_id, "peak_edit", "ok"))
  lcqc_db_cert_settings(db, list(four_eyes = TRUE), reason = "second person")
  e <- expect_error(as_login(db, "TESTDOM\\rev", function(d) lcqc_db_certificate_request(d, "C18-0101")),
                    class = "lcqc_cert_rules")
  expect_true("four_eyes_edit" %in% e$rules$code[e$rules$state == "refuse"])
  # a second person acknowledges on the group: the request passes
  cur <- pe_cq(db, "SELECT eval_id FROM replicate_group WHERE group_id = ?", g$group_id)$eval_id
  as_login(db, "TESTDOM\\rev", function(d) lcqc_db_acknowledge(d, cur, "peak_edit", "edits checked"))
  q <- as_login(db, "TESTDOM\\rev", function(d) lcqc_db_certificate_request(d, "C18-0101"))
  expect_false(is.null(q$request_id))
  pe_check_ok(db)
})
