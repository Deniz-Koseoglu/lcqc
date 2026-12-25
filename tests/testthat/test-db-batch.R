# Batches, WP3 (design/phase3_certificates_spec.md 4.1-4.3, 9): the plan (order, SHA-256, duplicates, every serial
# source, pasted lists, run values, roles, replicate groups, consistency flags with and without the register), the run
# through the headless engine (format-2 files in the working folder, groups, STOP, resume after a stop and after a
# forced stop), loading a batch again, the review table, and the background job runner. The synthetic test mixes of
# helper-p3.R; the file metadata of the plan tests is mocked where a CSV file cannot carry it.

# The settings and method of the batch tests: the test-mix method with N >= 9000 (the synthetic mix gives about
# 10 970, so it passes) and a S/N filter of 10 (the default detection also takes noise bumps of the impurity file)
bt_settings <- function() list(lcqc_version = "1.3.0", pdet = list(rej = list(sn = list(value = 10))))
bt_method <- function(settings = bt_settings()) {
  sp <- fake_method_specs()
  sp$lower[sp$metric == "N_USP"] <- 9000
  list(version_uid = "MV-BATCH", settings = settings, peaks = fake_method_peaks(), specs = sp,
       cert = list(unassigned_max_pct = 0.5), conditions = list(bp_unit = "bar", wl = "UV 254 nm"),
       replicate_stat = "mean")
}

# A synthetic test mix in 'dir' under 'name'
bt_mix <- function(dir, name, serial = "C-000", ...) {
  fake_testmix(serial, file = file.path(dir, name), ...)
  file.path(dir, name)
}

# What lcqc_file_meta() would say of a file, for the files of 'meta' (by file name); other files are CSV files that say
# nothing
bt_meta0 <- function(file) {
  list(file_name = basename(file), format = "csv", sample_name = NA_character_, sample_id = NA_character_,
       acquired_raw = NA_character_, acquired_utc = NA_character_, acquired_tz_known = NA, acquired_source = "csv",
       instrument_name = NA_character_, signal_unit = NA_character_, acq_method = NA_character_,
       acq_method_path = NA_character_, sequence_no = NA_integer_, vial = NA_character_, injection_no = NA_integer_,
       bp_hint = NA_real_, bp_hint_unit = NA_character_, bp_hint_source = NA_character_)
}
bt_mock_meta <- function(meta, env = parent.frame()) {
  testthat::local_mocked_bindings(lcqc_file_meta = function(file, format = "auto") {
    m <- bt_meta0(file)
    x <- meta[[basename(file)]]
    for (k in names(x)) m[[k]] <- x[[k]]
    m
  }, .env = env)
}

flags_of <- function(plan, seq) plan$flags[[match(seq, plan$seq)]]

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Plan (4.1)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("plan: natural file-name order, SHA-256, the same file twice refused, blank role, pasted list of the wrong length refused", {
  d <- withr::local_tempdir()
  bt_mix(d, "col10.csv", shift = 0.003)
  bt_mix(d, "col2.csv", shift = 0.002)
  bt_mix(d, "col1.csv", shift = 0.001)
  file.copy(file.path(d, "col2.csv"), file.path(d, "col20.csv"))
  bt_mix(d, "Blank_1.csv", noise = 0.5)
  writeLines("not a chromatogram", file.path(d, "notes.docx"))   # (not a type of tab 1: left out)
  p <- lcqc_batch_plan(d)
  expect_identical(p$file_name, c("Blank_1.csv", "col1.csv", "col2.csv", "col10.csv", "col20.csv"))
  expect_identical(p$seq, 1:5)
  expect_identical(attr(p, "batch")$order_by, "file_name")
  expect_identical(p$sha256[2], lcqc_sha256(path = file.path(d, "col1.csv")))
  expect_identical(p$role, c("blank", "test", "test", "test", "test"))
  expect_identical(p$state, c("ok", "ok", "ok", "ok", "error"))
  expect_identical(p$reason[5], "same file as row 3")
  expect_identical(p$reason_code[5], "same_file")
  # without a database the file name is the serial; every test row has the blank before it
  expect_identical(p$serial, c(NA, "col1", "col2", "col10", NA))
  expect_identical(p$serial_source[2], "file_name")
  expect_identical(p$blank_seq, c(NA, 1L, 1L, 1L, NA))
  expect_identical(p$group, c(NA, 1L, 2L, 3L, NA))
  expect_identical(p$injection_no, c(NA, 1L, 1L, 1L, NA))
  # three test rows (the refused copy is no injection): a list of four is refused with both counts
  e <- expect_error(lcqc_batch_plan(d, serials = "C-1\nC-2\nC-3\nC-4"), class = "lcqc_batch_plan")
  expect_identical(e$code, "serial_count")
  expect_identical(c(e$n_pasted, e$n_test), c(4L, 3L))
  p <- lcqc_batch_plan(d, serials = c("C-1", "C-2", "C-3", ""))   # (a trailing empty line is no serial)
  expect_identical(p$serial, c(NA, "C-1", "C-2", "C-3", NA))
  expect_identical(p$serial_source[2:4], rep("pasted", 3))
  # (the pasted serial and the file name disagree only with a database to resolve file names)
  expect_true(all(lengths(p$flags[2:4]) == 0L))
  # a list of files is planned the same way; the blank pattern is an option
  withr::local_options(lcqc.batch_blank_pattern = "^none$")
  p2 <- lcqc_batch_plan(file.path(d, c("col2.csv", "Blank_1.csv")))
  expect_identical(p2$role, c("test", "test"))
  expect_error(lcqc_batch_plan(file.path(d, "missing.csv")), class = "lcqc_batch_plan")
  expect_error(lcqc_batch_plan(withr::local_tempdir()), class = "lcqc_batch_plan")
})

test_that("plan: injection-time order, every serial source resolved, a conflict blocks until a serial is chosen with a reason, same_injection", {
  d <- withr::local_tempdir()
  for (f in c("a.csv", "b.csv", "c.csv", "d.csv", "e.csv")) bt_mix(d, f, shift = match(substr(f, 1, 1), letters) / 1000)
  bt_mock_meta(list(
    a.csv = list(format = "shimadzu_ascii", sample_id = "C-003", sample_name = "C-003", acquired_utc = "2026-12-20T10:02:00"),
    b.csv = list(format = "shimadzu_ascii", sample_id = "C-001", sample_name = "C-001", acquired_utc = "2026-12-20T10:00:00"),
    c.csv = list(format = "shimadzu_ascii", sample_id = "C-002", sample_name = "C-009", acquired_utc = "2026-12-20T10:01:00"),
    d.csv = list(format = "shimadzu_ascii", sample_id = "C-004", acquired_utc = "2026-12-20T10:02:00"),
    e.csv = list(format = "shimadzu_ascii", sample_name = "blank run", acquired_utc = "2026-12-20T09:59:00")))
  p <- lcqc_batch_plan(d)
  expect_identical(attr(p, "batch")$order_by, "acquired")
  expect_identical(p$file_name, c("e.csv", "b.csv", "c.csv", "a.csv", "d.csv"))
  expect_identical(p$role, c("blank", "test", "test", "test", "test"))   # (by its Sample Name)
  expect_identical(p$serial, c(NA, "C-001", NA, "C-003", "C-004"))
  expect_identical(p$serial_source, c(NA, "sample_id", NA, "sample_id", "sample_id"))
  # every source as resolved
  cand <- jsonlite::fromJSON(p$serial_candidates[3])
  expect_identical(cand[c("sample_id", "sample_name", "file_name")], list(sample_id = "C-002", sample_name = "C-009", file_name = "c"))
  expect_identical(flags_of(p, 3), "serial_conflict")
  expect_identical(p$mark[3], "unknown")
  expect_identical(p$blocks_next, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  # the two files injected at the same time
  expect_true("same_injection" %in% flags_of(p, 4))
  expect_true("same_injection" %in% flags_of(p, 5))
  expect_false("same_injection" %in% flags_of(p, 2))
  # choosing the serial needs a reason; it is kept in the row's acknowledgements
  e <- expect_error(lcqc_batch_plan_set(p, 3, serial = "C-002"), class = "lcqc_batch_plan")
  expect_identical(e$code, "reason_needed")
  p <- lcqc_batch_plan_set(p, 3, serial = "C-002", reason = "label on the column checked")
  expect_identical(p$serial[3], "C-002")
  expect_identical(p$serial_source[3], "chosen")
  expect_identical(p$acks[[3]], list(serial_conflict = "label on the column checked"))
  expect_false("serial_conflict" %in% flags_of(p, 3))
  expect_false(any(p$blocks_next))
  # back to the sources
  p <- lcqc_batch_plan_set(p, 3, serial = NA)
  expect_true("serial_conflict" %in% flags_of(p, 3))
  # the pasted serial is one more source: it agrees with the Sample ID of rows 2, 4 and 5 and settles nothing in row 3
  p <- lcqc_batch_plan(d, serials = "C-001\nC-002\nC-003\nC-004")
  expect_identical(p$serial_source[c(2, 4)], c("pasted", "pasted"))
  expect_true("serial_conflict" %in% flags_of(p, 3))   # (C-009 in the Sample Name)
})

test_that("plan: sequence-number order, replicate groups and injection numbers, replicates_n, injection_gap, mixed_acq_method", {
  d <- withr::local_tempdir()
  nm <- sprintf("f%d.csv", 1:6)
  for (i in 1:6) bt_mix(d, nm[i], shift = i / 1000)
  # sequence numbers 1-7: number 4 is not in the batch (a hidden injection of C-001)
  seqn <- c(f1.csv = 7L, f2.csv = 1L, f3.csv = 2L, f4.csv = 3L, f5.csv = 5L, f6.csv = 6L)
  ids <- c(f1.csv = "C-002", f2.csv = "C-001", f3.csv = "C-001", f4.csv = "C-002", f5.csv = "C-001", f6.csv = "C-003")
  bt_mock_meta(lapply(stats::setNames(names(seqn), names(seqn)), function(f) {
    list(sample_id = ids[[f]], sequence_no = seqn[[f]], acq_method = if (f == "f6.csv") "other.lcm" else "test.lcm")
  }))
  p <- lcqc_batch_plan(d, replicates = 3)
  expect_identical(attr(p, "batch")$order_by, "sequence")
  expect_identical(p$file_name, c("f2.csv", "f3.csv", "f4.csv", "f5.csv", "f6.csv", "f1.csv"))
  expect_identical(p$serial, c("C-001", "C-001", "C-002", "C-001", "C-003", "C-002"))
  expect_identical(p$group, c(1L, 1L, 2L, 1L, 3L, 2L))
  expect_identical(p$injection_no, c(1L, 2L, 1L, 3L, 1L, 2L))
  expect_identical(p$group_n, c(3L, 3L, 2L, 3L, 1L, 2L))
  # C-001 has 3 injections (as the method asks): no replicates_n; C-002 and C-003 have it
  expect_false("replicates_n" %in% flags_of(p, 1))
  expect_true(all(vapply(c(3, 5, 6), function(s) "replicates_n" %in% flags_of(p, s), logical(1))))
  # C-001: numbers 1, 2, 5 (3 is C-002, 4 is missing from the batch) -> injection_gap; C-002: 3, 7 (4 missing)
  expect_true("injection_gap" %in% flags_of(p, 1))
  expect_true("injection_gap" %in% flags_of(p, 3))
  expect_false("injection_gap" %in% flags_of(p, 5))
  # two acquisition methods in the batch (not blocking)
  expect_true(all(vapply(p$flags, function(f) "mixed_acq_method" %in% f, logical(1))))
  expect_false(lcqc_flags()$blocking[lcqc_flags()$flag == "mixed_acq_method"])
  # excluding an injection takes it out of its group (with a reason) and back
  e <- expect_error(lcqc_batch_plan_set(p, 4, exclude = TRUE), class = "lcqc_batch_plan")
  p2 <- lcqc_batch_plan_set(p, 4, exclude = TRUE, reason = "air bubble in the pump")
  expect_identical(p2$state[4], "excluded")
  expect_identical(p2$reason[4], "air bubble in the pump")
  expect_identical(p2$group_n[1], 2L)
  expect_true("replicates_n" %in% flags_of(p2, 1))
  p3 <- lcqc_batch_plan_set(p2, 4, exclude = FALSE)
  expect_identical(p3$group_n[1], 3L)
  expect_identical(p3$flags, p$flags)
})

test_that("plan: run values by serial, by row count, typed, from the file's pressure hint (in the method's unit); wrong lists refused", {
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("r%d.csv", i), shift = i / 1000)
  bt_mock_meta(list(r3.csv = list(bp_hint = 12.2, bp_hint_unit = "MPa")))
  serials <- "C-001\nC-002\nC-003"
  p <- lcqc_batch_plan(d, serials = serials, run_values = "C-002\t165,5\nC-001;150")
  expect_equal(p$bp, c(150, 165.5, 122))
  expect_identical(p$bp_source, c("pasted", "pasted", "file"))
  p <- lcqc_batch_plan(d, serials = serials, run_values = c(150, 151, 152))
  expect_identical(p$bp, c(150, 151, 152))
  p <- lcqc_batch_plan(d, serials = serials, run_values = "150\n151\n152,5")
  expect_identical(p$bp, c(150, 151, 152.5))
  p <- lcqc_batch_plan(d, serials = serials, run_values = data.frame(serial = "C-003", value = 170))
  expect_identical(p$bp, c(NA, NA, 170))
  expect_identical(p$bp_source, c(NA, NA, "pasted"))
  p <- lcqc_batch_plan_set(p, 1, run_value = "149,5")
  expect_identical(p$bp[1], 149.5)
  expect_identical(p$bp_source[1], "typed")
  e <- expect_error(lcqc_batch_plan(d, serials = serials, run_values = "150\n151"), class = "lcqc_batch_plan")
  expect_identical(c(e$code, e$n_pasted, e$n_test), c("run_value_count", "2", "3"))
  e <- expect_error(lcqc_batch_plan(d, serials = serials, run_values = "150\nabc\n152"), class = "lcqc_batch_plan")
  expect_identical(e$code, "run_value_number")
  e <- expect_error(lcqc_batch_plan(d, serials = serials, run_values = "C-001 150\n151"), class = "lcqc_batch_plan")
  expect_identical(e$code, "run_value_format")
  # a hint in an unknown unit is not used
  expect_identical(lcqc:::.lcqc_batch_bp_convert(1, "furlongs", "bar"), NA_real_)
  expect_equal(lcqc:::.lcqc_batch_bp_convert(1000, "psi", "bar"), 68.9475729)
})

test_that("plan with the register: serial_unknown, serial_other_lot, status_shipped, retest, duplicate, method_not_linked, instrument_mismatch (only when an instrument is chosen)", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- local_test_db()
  r <- db_registry_fixture(db)
  d <- withr::local_tempdir()
  files <- c("C18-0001.csv", "C18-0002_inj.csv", "C18-0003.csv", "C18-0004.csv", "HIL-0001.csv", "XYZ-9999.csv", "C18-0005.csv")
  for (i in seq_along(files)) bt_mix(d, files[i], shift = i / 1000)
  # C18-0002 tested before (and the same raw file is already saved: duplicate); C18-0003 passed and shipped
  db_rec(db, "C18-0002", raw = readBin(file.path(d, "C18-0002_inj.csv"), "raw", 1e6))
  db_rec(db, "C18-0003", verdict = "pass")
  lcqc_db_ship(db, "C18-0003", "O-1")
  bt_mock_meta(stats::setNames(lapply(files, function(f) list(instrument_name = if (f == "C18-0005.csv") "GC-2014" else "HPLC Nexera")), files))
  p <- lcqc_batch_plan(d, db = db, lot = "L-A", version = r$version)
  expect_identical(p$serial, c("C18-0001", "C18-0002", "C18-0003", "C18-0004", "C18-0005", "HIL-0001", NA))
  expect_identical(p$serial_source[1:6], rep("file_name", 6))
  expect_identical(p$registered, c(rep(TRUE, 6), FALSE))
  expect_identical(p$len_mm[c(1, 4, 6)], c(150, 250, 100))
  expect_identical(p$part_number[1], "P-150")
  expect_identical(p$lot_number[4], "L-A1")
  expect_identical(flags_of(p, 1), character(0))
  expect_identical(p$mark[1], "ok")
  expect_true(all(c("duplicate", "retest") %in% flags_of(p, 2)))
  expect_false(is.na(p$duplicate_of[2]))
  expect_identical(p$prior_tests[2], 1L)
  expect_true(all(c("status_shipped", "retest") %in% flags_of(p, 3)))
  expect_identical(p$prior_verdict[3], "pass")
  # (lot L-A1 is a packing lot of L-A: the same lot, as lcqc_db_batches() counts it; review of WP3)
  expect_false("serial_other_lot" %in% flags_of(p, 4))
  expect_true(all(c("serial_other_lot", "method_not_linked") %in% flags_of(p, 6)))   # (HILIC: another line, no method)
  expect_false("method_not_linked" %in% flags_of(p, 1))
  expect_identical(flags_of(p, 7), "serial_unknown")
  expect_identical(p$mark[c(2, 7)], c("warn", "unknown"))
  expect_identical(p$blocks_next, c(rep(FALSE, 6), TRUE))
  # two instruments registered and none chosen: no instrument_mismatch (Q10)
  expect_false(any(vapply(p$flags, function(f) "instrument_mismatch" %in% f, logical(1))))
  # HPLC-1 (match text "HPLC") chosen: the GC file does not match it
  p <- lcqc_batch_plan(d, db = db, instrument = "HPLC-1")
  expect_identical(which(vapply(p$flags, function(f) "instrument_mismatch" %in% f, logical(1))), 5L)
  # another method version than the products': method_not_linked everywhere
  fm <- fake_method(db)
  p <- lcqc_batch_plan(d, db = db, version = fm$version, product = "P-150")
  expect_true(all(vapply(p$flags[1:6], function(f) "method_not_linked" %in% f, logical(1))))
  expect_true("serial_other_lot" %in% flags_of(p, 4))      # (product P-250)
  # a registered serial chosen by hand for the unknown row: its reason under serial_unknown
  p <- lcqc_batch_plan_set(p, 7, serial = "HIL-0002", reason = "relabelled", db = db)
  expect_identical(p$acks[[7]], list(serial_unknown = "relabelled"))
  expect_equal(p$column_id[7], as.numeric(r$columns[["HIL-0002"]]))
  expect_false("serial_unknown" %in% flags_of(p, 7))
  expect_error(lcqc_batch_plan_set(p, 7, serial = "HIL-0002", reason = "x"), "database")
  # the pasted serial, resolved through the register, against the file name
  p <- lcqc_batch_plan(d[1], serials = c("C18-0001", "C18-0001", "C18-0003", "C18-0004", "C18-0005", "HIL-0001", "XYZ-9999"), db = db)
  expect_true("serial_conflict" %in% flags_of(p, 2))
  expect_false("serial_conflict" %in% flags_of(p, 1))
  expect_identical(jsonlite::fromJSON(p$serial_candidates[2])[c("pasted", "file_name")],
                   list(pasted = "C18-0001", file_name = "C18-0002"))
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Run, load and review (4.2, 4.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A batch folder: a 3-injection group (C-001), a failing column (C-002: every peak 10 % late, the void marker is
# missing), a passing one with an impurity (C-003), a file that is no chromatogram (C-005), a copy of a file
# (refused) and a file to exclude (C-004)
bt_folder <- function(d) {
  bt_mix(d, "r01.csv", shift = 0)
  bt_mix(d, "r02.csv", shift = 0.002)
  bt_mix(d, "r03.csv", shift = 0.004)
  bt_mix(d, "r04.csv", shift = 0.10)
  bt_mix(d, "r05.csv", impurity = TRUE)
  # (numbers, so the plan takes it, but one column of them: the reader refuses it when the batch runs)
  writeLines(c("a b", "1 2", "3 4", "5 6"), file.path(d, "r06.csv"))
  file.copy(file.path(d, "r05.csv"), file.path(d, "r07.csv"))
  bt_mix(d, "r08.csv", shift = 0.006)
  d
}
bt_serials <- c("C-001", "C-001", "C-001", "C-002", "C-003", "C-005", "C-004")

test_that("run: each injection a format-2 file, a group evaluated on its mean, errors kept, excluded and refused files not run; load gives the same batch", {
  d <- bt_folder(withr::local_tempdir())
  wd <- file.path(withr::local_tempdir(), "batches", "B1")
  p <- lcqc_batch_plan(d, serials = bt_serials, run_values = rep(150, 7))
  p <- lcqc_batch_plan_set(p, 8, exclude = TRUE, reason = "vial cracked")
  seen <- character(0)
  b <- expect_silent(lcqc_batch_run(p, bt_method(), wd, progress = function(done, total, seq, name) {
    seen <<- c(seen, paste(done, total, seq, name))
  }))
  expect_s3_class(b, "lcqc_batch")
  expect_identical(b$status, "done")
  expect_identical(seen, paste(0:5, 6, 1:6, sprintf("r%02d.csv", 1:6)))
  it <- b$items
  expect_identical(it$state, c("done", "done", "done", "done", "done", "error", "error", "excluded"))
  expect_identical(it$reason[7:8], c("same file as row 5", "vial cracked"))
  expect_match(it$reason[6], "does not look like a CSV table", fixed = TRUE)   # (the reader's own message)
  expect_true("error:read" %in% it$flags[[6]])
  expect_identical(it$auto_verdict[1:5], c("pass", "pass", "pass", "fail", "pass"))
  expect_true("missing:uracil" %in% it$flags[[4]])
  expect_true("unassigned_peak" %in% it$flags[[5]])
  expect_true(all(nchar(it$analysis_uid[1:5]) == 32))
  expect_identical(length(unique(it$analysis_uid[1:5])), 5L)
  # the working folder
  expect_true(all(file.exists(file.path(wd, c("plan.json", "method.json", "state.json", "summary.json", paste0(1:5, ".lcqc"))))))
  expect_false(file.exists(file.path(wd, "6.lcqc")))
  expect_false(file.exists(file.path(wd, "RUNNING")))
  st <- jsonlite::fromJSON(file.path(wd, "state.json"))
  expect_identical(st$status, "done")
  expect_identical(c(st$n_total, st$n_done, st$n_error), c(6L, 5L, 1L))
  expect_identical(st$items$state, it$state)
  # one analysis file: format 2, the batch, its group and serial, the back pressure and the product's column
  a <- lcqc_analysis_file_read(file.path(wd, "2.lcqc"))
  expect_identical(a$header$format_version, 2L)
  expect_identical(a$header$batch[c("uid", "seq", "group", "injection_no", "analysis_uid")],
                   list(uid = b$uid, seq = 2L, group = 1L, injection_no = 2L, analysis_uid = it$analysis_uid[2]))
  expect_identical(a$header$registry$serial, "C-001")
  expect_identical(a$header$registry$analysis_uid, it$analysis_uid[2])
  expect_identical(a$content$per_run$run_values$bp, 150)
  expect_identical(a$content$results_bundle$run$batch_uid, b$uid)
  expect_identical(a$content$results_digest, it$results_digest[2])
  # the group: 3 injections, evaluated on their mean
  expect_length(b$groups, 1L)
  g <- b$groups[["1"]]
  expect_identical(g[c("serial", "n", "n_done")], list(serial = "C-001", n = 3L, n_done = 3L))
  expect_identical(unname(g$analysis_uids), it$analysis_uid[1:3])
  expect_identical(g$auto_verdict, "pass")
  expect_match(g$spec$detail[g$spec$spec_id == 1], '"stat":"mean"', fixed = TRUE)
  n_each <- vapply(1:3, function(k) b$runs[[as.character(k)]]$spec$value[1], 0)
  expect_equal(g$spec$value[1], mean(n_each))
  expect_true(all(c("rt", "area", "height") %in% g$stats$quantity))
  # lean: no step outputs, chromatogram, plots or raw bytes in memory
  r1 <- b$runs[["1"]]
  expect_null(r1$outputs)
  expect_null(r1$chrom)
  expect_null(r1$file$bytes)
  expect_lt(as.numeric(utils::object.size(b)), 5e6)
  # loading the folder gives the same batch without processing anything
  testthat::local_mocked_bindings(lcqc_process = function(...) stop("nothing is processed when a batch is loaded"))
  l <- lcqc_batch_load(wd)
  expect_identical(l$status, "done")
  expect_identical(l$uid, b$uid)
  expect_identical(l$items[, c("seq", "state", "reason", "serial", "analysis_uid", "auto_verdict", "results_digest")],
                   b$items[, c("seq", "state", "reason", "serial", "analysis_uid", "auto_verdict", "results_digest")])
  expect_identical(l$items$flags, b$items$flags)
  for (s in names(b$runs)) {
    expect_equal(l$runs[[s]]$summary[c("peaks", "results", "trace")], b$runs[[s]]$summary[c("peaks", "results", "trace")], info = s)
    expect_equal(l$runs[[s]]$spec, b$runs[[s]]$spec, info = s)
    expect_equal(l$runs[[s]]$ident, b$runs[[s]]$ident, info = s)
  }
  expect_equal(l$groups[["1"]]$spec, g$spec)
  expect_equal(l$groups[["1"]]$stats, g$stats)
  expect_identical(l$plan, b$plan)
  e <- expect_error(lcqc_batch_load(withr::local_tempdir()), class = "lcqc_batch_resume")
  expect_identical(e$code, "no_batch")
})

test_that("review: one row per column with each release specification, the group's mean, verdicts, flags and blocking; headings in en, ru, tr", {
  d <- bt_folder(withr::local_tempdir())
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = bt_serials, run_values = rep(150, 7))
  p <- lcqc_batch_plan_set(p, 8, exclude = TRUE, reason = "vial cracked")
  b <- lcqc_batch_run(p, bt_method(), wd)
  s <- lcqc_batch_summary(b)
  expect_identical(s$serial, c("C-001", "C-002", "C-003", "C-005"))
  expect_identical(s$rows, c("1, 2, 3", "4", "5", "6"))
  expect_identical(s$injections, c(3L, 1L, 1L, 1L))
  expect_identical(s$group, c(1L, NA, NA, NA))
  expect_identical(s$auto_verdict, c("pass", "fail", "pass", NA))
  expect_identical(s$state, c("done", "done", "done", "error"))
  # release specifications only (rt of uracil is info)
  sp <- bt_method()$specs
  rel <- sp$spec_id[sp$severity == "release"]
  expect_true(all(paste0("spec_", rel) %in% names(s)))
  expect_false("spec_6" %in% names(s))
  expect_identical(s$spec_1[1], b$groups[["1"]]$spec$value_printed[1])
  expect_identical(s$spec_1_pass[1:3], c("pass", "fail", "pass"))   # (C-002: naphthalene not found, a required peak)
  expect_identical(s$spec_3_pass[2], "fail")   # (k of naphthalene: no void marker in C-002)
  expect_identical(s$spec_5[1:3], c("150", "150", "150"))
  expect_match(s$flags[2], "missing:uracil")
  # (C-002 and C-003: peaks no window took, unassigned_peak; C-005: error:read)
  expect_identical(s$blocking, c(FALSE, TRUE, TRUE, TRUE))
  expect_match(s$flags[2], "unassigned_peak", fixed = TRUE)
  expect_true(is.na(s$flags[1]))
  h <- attr(s, "labels")
  expect_identical(names(h), names(s))
  expect_identical(h[["serial"]], "Serial number")
  expect_match(h[["spec_1"]], "naphthalene", fixed = TRUE)
  expect_match(h[["spec_1"]], "9000", fixed = TRUE)
  ru <- attr(lcqc_batch_summary(b, "ru"), "labels")
  expect_identical(ru[["serial"]], "Серийный номер")
  tr <- attr(lcqc_batch_summary(b, "tr"), "labels")
  expect_identical(tr[["serial"]], "Seri numarası")
  expect_false(identical(unname(ru), unname(h)))
})

test_that("a STOP file stops the run between items; the next run keeps what was done and stops again only for a newer STOP", {
  d <- withr::local_tempdir()
  for (i in 1:4) bt_mix(d, sprintf("s%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = sprintf("C-%03d", 1:4), run_values = rep(150, 4))
  b1 <- lcqc_batch_run(p, bt_method(), wd, progress = function(done, total, seq, name) if (done == 2) lcqc_job_cancel(wd))
  expect_identical(b1$status, "stopped")
  expect_identical(b1$items$state, c("done", "done", "pending", "pending"))
  expect_identical(jsonlite::fromJSON(file.path(wd, "state.json"))$status, "stopped")
  expect_identical(lcqc_batch_load(wd)$status, "stopped")
  expect_true(file.exists(file.path(wd, "STOP")))
  m1 <- file.mtime(file.path(wd, c("1.lcqc", "2.lcqc")))
  # the STOP that made it stop is older than the stop: removed, and the run continues with items 3 and 4 only;
  # items 1 and 2 keep their files and uids
  seen <- integer(0)
  b2 <- lcqc_batch_run(p, bt_method(), wd, progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(b2$status, "done")
  expect_identical(seen, 3:4)
  expect_false(file.exists(file.path(wd, "STOP")))
  expect_identical(b2$items$state, rep("done", 4))
  expect_identical(b2$items$analysis_uid[1:2], b1$items$analysis_uid[1:2])
  expect_identical(b2$uid, b1$uid)
  expect_identical(file.mtime(file.path(wd, c("1.lcqc", "2.lcqc"))), m1)
  # nothing left to do: nothing is run again
  b3 <- lcqc_batch_run(p, bt_method(), wd, progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(seen, 3:4)
  expect_identical(b3$items$analysis_uid, b2$items$analysis_uid)
  # a STOP written after a stop (the user pressed Stop again before the job started) is honoured
  wd2 <- withr::local_tempdir()
  lcqc_batch_run(p, bt_method(), wd2, progress = function(done, total, seq, name) if (done == 1) lcqc_job_cancel(wd2))
  Sys.setFileTime(file.path(wd2, "STOP"), Sys.time() + 60)
  seen <- integer(0)
  b4 <- lcqc_batch_run(p, bt_method(), wd2, progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(b4$status, "stopped")
  expect_identical(seen, integer(0))
  expect_identical(b4$items$state, c("done", "pending", "pending", "pending"))
})

test_that("resume after a forced stop: an item whose file was written but not marked done is run again; nothing else is", {
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("k%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = sprintf("C-%03d", 1:3), run_values = rep(150, 3))
  b1 <- lcqc_batch_run(p, bt_method(), wd)
  # the worker was killed after writing 3.lcqc and before marking it done (state.json still 'running')
  st <- jsonlite::fromJSON(file.path(wd, "state.json"), simplifyVector = FALSE)
  st$status <- "running"
  st$pid <- 999999L
  st$items[[3]]$state <- "pending"
  writeLines(jsonlite::toJSON(st, auto_unbox = TRUE, null = "null", na = "null", digits = NA), file.path(wd, "state.json"))
  writeLines("999999", file.path(wd, "RUNNING"))   # (the lock of the dead worker)
  l <- lcqc_batch_load(wd)
  expect_identical(l$status, "interrupted")
  expect_identical(l$items$state, c("done", "done", "pending"))
  seen <- integer(0)
  b2 <- lcqc_batch_run(p, bt_method(), wd, progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(seen, 3L)
  expect_identical(b2$items$analysis_uid[1:2], b1$items$analysis_uid[1:2])
  expect_false(identical(b2$items$analysis_uid[3], b1$items$analysis_uid[3]))
  expect_identical(b2$items$results_digest, b1$items$results_digest)
})

test_that("a run resumes with the method lcqc_batch_load() reads back from the folder", {
  #(wave-2 gate: the method key did not survive method.json's JSON round trip, so this resume was refused as
  #"other_method")
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("m%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = sprintf("C-%03d", 1:2), run_values = rep(150, 2))
  b1 <- lcqc_batch_run(p, bt_method(), wd)
  l <- lcqc_batch_load(wd)
  seen <- integer(0)
  b2 <- lcqc_batch_run(l$plan, l$method, wd, progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(seen, integer(0))
  expect_identical(b2$items$analysis_uid, b1$items$analysis_uid)
  #and another method is still refused after the reload
  e <- expect_error(lcqc_batch_run(l$plan, bt_method(list(lcqc_version = "1.3.0")), wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "other_method")
})

test_that("a changed serial runs that item again; another method or a running job on the folder is refused", {
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("m%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = sprintf("C-%03d", 1:3), run_values = rep(150, 3))
  b1 <- lcqc_batch_run(p, bt_method(), wd)
  p2 <- lcqc_batch_plan_set(p, 2, serial = "C-009", reason = "relabelled")
  seen <- integer(0)
  b2 <- lcqc_batch_run(p2, bt_method(), wd, progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(seen, 2L)
  expect_identical(b2$items$serial, c("C-001", "C-009", "C-003"))
  expect_identical(lcqc_analysis_file_read(file.path(wd, "2.lcqc"))$header$registry$serial, "C-009")
  # run values given to the run replace the plan's (item 3 only changes)
  seen <- integer(0)
  b3 <- lcqc_batch_run(p2, bt_method(), wd, run_values = c(150, 150, 170), progress = function(done, total, seq, name) seen <<- c(seen, seq))
  expect_identical(seen, 3L)
  expect_identical(b3$plan$bp, c(150, 150, 170))
  e <- expect_error(lcqc_batch_run(p, bt_method(list(lcqc_version = "1.3.0")), wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "other_method")
  skip_if_not_installed("ps")
  writeLines(as.character(ps::ps_ppid()), file.path(wd, "RUNNING"))
  e <- expect_error(lcqc_batch_run(p2, bt_method(), wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "running")
  unlink(file.path(wd, "RUNNING"))
})

test_that("a blank row is the S/N blank of the injections after it, and is kept with them", {
  d <- withr::local_tempdir()
  bt_mix(d, "a1.csv", shift = 0.001)
  t <- seq(0, 12, by = 0.01)
  utils::write.csv(data.frame(Time = t, Signal = round(withr::with_seed(7, stats::rnorm(length(t), sd = 0.2)), 5)),
                   file.path(d, "a2_blank.csv"), row.names = FALSE)
  bt_mix(d, "a3.csv", shift = 0.003)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C-001", "C-002"), run_values = c(150, 150))
  expect_identical(p$role, c("test", "blank", "test"))
  expect_identical(p$blank_seq, c(NA, NA, 2L))
  b <- lcqc_batch_run(p, bt_method(), wd)
  expect_identical(b$items$state, c("done", "blank", "done"))
  expect_null(b$runs[["1"]]$blank)
  expect_identical(b$runs[["3"]]$blank$sha256, p$sha256[2])
  a <- lcqc_analysis_file_read(file.path(wd, "3.lcqc"))
  expect_identical(vapply(a$content$raw_files, function(f) f$role, ""), c("chromatogram", "blank"))
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Background job (4.2)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("job runner (synchronous test mode): the same files, the result kept in the folder, an error raised again, cancel writes STOP", {
  withr::local_options(lcqc.bg_sync = TRUE)
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("j%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C-001", "C-002"), run_values = c(150, 150))
  job <- lcqc_job_start("batch_run", wd, "lcqc_batch_run", list(plan = p, method = bt_method(), workdir = wd))
  expect_s3_class(job, "lcqc_job")
  s <- lcqc_job_status(job)
  expect_identical(s[c("running", "finished", "ok", "done", "total")],
                   list(running = FALSE, finished = TRUE, ok = TRUE, done = 2, total = 2))
  b <- lcqc_job_result(job)
  expect_s3_class(b, "lcqc_batch")
  # (the result is kept beside the working folder: a batch save removes the folder)
  expect_true(file.exists(.lcqc_job_result_path(wd, "batch_run")))
  expect_false(file.exists(file.path(wd, "batch_run.result.rds")))
  expect_true(all(file.exists(file.path(wd, c("1.lcqc", "2.lcqc", "state.json")))))
  lcqc_job_cancel(job)
  expect_true(file.exists(file.path(wd, "STOP")))
  bad <- lcqc_job_start("batch_run", withr::local_tempdir(), "lcqc_batch_run", list(plan = "no plan", method = bt_method(), workdir = wd))
  expect_false(lcqc_job_status(bad)$ok)
  expect_error(lcqc_job_result(bad), "lcqc_batch_plan")
})

test_that("job runner: a real background worker runs the batch and the app's process stays free", {
  skip_on_cran()
  skip_unless_full_tests()
  skip_if_not_installed("callr")
  withr::local_options(lcqc.bg_sync = FALSE)
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("w%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C-001", "C-002"), run_values = c(150, 150))
  job <- lcqc_job_start("batch_run", wd, "lcqc_batch_run", list(plan = p, method = bt_method(), workdir = wd))
  expect_false(is.null(job$process))
  b <- lcqc_job_result(job, wait = TRUE, timeout = 300)
  expect_s3_class(b, "lcqc_batch")
  expect_identical(b$items$state, c("done", "done"))
  s <- lcqc_job_status(job)
  expect_identical(c(s$running, s$ok), c(FALSE, TRUE))
  sync <- lcqc_batch_run(p, bt_method(), withr::local_tempdir())
  expect_identical(b$items$results_digest, sync$items$results_digest)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Save (4.4, 4.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The registry of db_registry_fixture() and an approved version of the test-mix method (fake_method()) with the batch
# settings and N >= 9000: returns list(r (the registry), fm, version, def (lcqc_db_method_definition()))
bt_db <- function(db) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- lcqc_db_method_version_new(db, fm$method, bt_settings(), change_note = "batch settings", copy_from = fm$version)
  d <- lcqc_db_method_definition(db, v)
  sp <- d$specs[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl",
                    "upper_incl", "decimals", "limit_rule", "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  sp$lower[sp$metric == "N_USP"] <- 9000
  lcqc_db_method_definition_save(db, v, specs = sp, row_version = d$version$row_version)
  lcqc_db_method_version_status(db, v, "approved")
  list(r = r, fm = fm, version = v, def = lcqc_db_method_definition(db, v))
}
bt_q <- function(db, sql, ...) {
  p <- list(...)
  lcqc_db_read(db, function(con) if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql))
}
# every record and group hash verifies and the event chain is intact (the full check)
bt_hashes_ok <- function(db) {
  ck <- lcqc_db_check(db, "full")
  bad <- ck$problems[ck$problems$check %in% c("records", "groups", "chain") & ck$problems$severity == "error", ]
  expect_identical(nrow(bad), 0L, info = paste(bad$object, bad$detail))
}

test_that("save: a 3-injection group, a failed column, an excluded file, a refused copy and a processing error; every file a batch item; counts, statuses, report and queries", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- bt_folder(withr::local_tempdir())
  bt_mix(d, "r09.csv", shift = 0.008)
  wd <- file.path(withr::local_tempdir(), "B")
  serials <- c("C18-0001", "C18-0001", "C18-0001", "C18-0002", "C18-0003", "C18-0004", "C18-0005", "HIL-0001")
  p <- lcqc_batch_plan(d, serials = serials, run_values = rep(150, 8), db = db, version = m$version)
  b <- lcqc_batch_run(p, m$def, wd)
  expect_identical(b$items$state, c(rep("done", 5), "error", "error", "done", "done"))
  # saving needs no acknowledgement; one that names a flag not raised is refused before anything is written
  e <- expect_error(lcqc_db_batch_save(db, b, acks = list("C18-0002" = list(ambiguous = "looked at it"))),
                    class = "lcqc_batch_save")
  expect_identical(e$code, "problems")
  expect_identical(e$problems$code, "ack_flag")
  expect_identical(nrow(bt_q(db, "SELECT * FROM batch_run")), 0L)
  e <- expect_error(lcqc_db_batch_save(db, b, decisions = list(list(seq = 8, exclude = TRUE))), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "reason_needed")
  s <- lcqc_db_batch_save(db, b, analyst = "A. Analyst",
                          decisions = list(list(seq = 8, exclude = TRUE, reason = "vial cracked")),
                          acks = list("C18-0003" = list(unassigned_peak = "impurity of the test mix, checked")))
  expect_identical(s$status, "saved")
  expect_identical(s$number, "B-000001")
  expect_identical(c(s$n_columns, s$n_pass, s$n_fail, s$n_incomplete, s$n_excluded), c(4L, 3L, 1L, 0L, 1L))
  expect_false(dir.exists(wd))   # (its files verified in the archive)
  x <- lcqc_db_batch(db, "B-000001")
  expect_s3_class(x, "lcqc_db_batch")
  expect_identical(x$run$status, "saved")
  expect_identical(x$run$analyst, "A. Analyst")
  # every file of the batch is a batch item
  it <- x$items
  expect_identical(it$seq, 1:9)
  expect_identical(it$state, c("saved", "saved", "saved", "saved", "saved", "error", "error", "excluded", "saved"))
  expect_identical(it$source[c(1:5, 9)], rep("engine", 6))
  expect_match(it$reason[6], "CSV", fixed = TRUE)
  expect_identical(it$reason[7:8], c("same file as row 5", "vial cracked"))
  expect_identical(it$serial_text, c(serials[1:5], serials[6], NA, serials[7:8]))
  expect_true(all(!is.na(it$serial_candidates[-7])))
  expect_identical(jsonlite::fromJSON(it$serial_candidates[1])$pasted, "C18-0001")
  expect_identical(jsonlite::fromJSON(it$acks[5]), list(unassigned_peak = "impurity of the test mix, checked"))
  expect_true("method_not_linked" %in% jsonlite::fromJSON(it$flags[1]))
  expect_identical(it$injection_no[1:3], 1:3)
  # the analyses: the uids made when the items ran, the batch, the group and its mirrored verdict
  a <- x$analyses
  expect_identical(nrow(a), 6L)
  expect_setequal(a$uid, b$items$analysis_uid[c(1:5, 9)])
  expect_true(all(a$batch_id == x$run$batch_id))
  expect_identical(nrow(x$groups), 1L)
  g <- x$groups
  expect_identical(g$n, 3L)
  expect_identical(jsonlite::fromJSON(g$members), b$items$analysis_uid[1:3])
  expect_identical(c(g$auto_verdict, g$verdict), c("pass", "pass"))
  ga <- a[match(b$items$analysis_uid[1:3], a$uid), ]
  expect_identical(ga$verdict_source, rep("group", 3))
  expect_identical(ga$injection_no, 1:3)
  expect_identical(bt_q(db, "SELECT batch_id FROM replicate_group")$batch_id, x$run$batch_id)
  # the plan's flags are carried by the evaluation, and acknowledged there
  a5 <- a[a$uid == b$items$analysis_uid[5], ]
  expect_true(all(c("unassigned_peak", "method_not_linked") %in% jsonlite::fromJSON(a5$flags)))
  expect_identical(jsonlite::fromJSON(a5$acks), list(unassigned_peak = "impurity of the test mix, checked"))
  expect_identical(a$verdict[a$uid == b$items$analysis_uid[4]], "fail")
  # column statuses follow
  expect_identical(db_status(db, "C18-0001")$status, "passed")
  expect_identical(db_status(db, "C18-0002")$status, "failed")
  expect_identical(db_status(db, "C18-0005")$status, "packed")
  # the summary and the report are in the archive; the report is a document of the batch
  expect_identical(bt_q(db, "SELECT kind FROM archive_file WHERE sha256 = ?", x$run$summary_sha256)$kind, "batch")
  expect_identical(x$documents$kind[x$documents$document_id == x$run$report_document_id], "batch_report")
  expect_identical(x$documents$analysis_id[x$documents$document_id == x$run$report_document_id], min(a$analysis_id))
  # the events: one batch_save per column, the batch created and saved
  ev <- bt_q(db, "SELECT action, to_status FROM event WHERE entity = 'batch' ORDER BY event_id")
  expect_identical(ev$action, c("create", rep("batch_save", 4), "status"))
  expect_identical(ev$to_status[6], "saved")
  # the queries
  l <- lcqc_db_batches(db)
  expect_identical(l$number, "B-000001")
  expect_identical(l$method_name, "Test mix method")
  expect_identical(nrow(lcqc_db_batches(db, lot = "L-A")), 1L)       # (C18-0001..3 are of lot L-A)
  # (a batch is found by every column it holds, its failed and excluded files included: C18-0004 and -0005 are P-250)
  expect_identical(nrow(lcqc_db_batches(db, product = "P-250")), 1L)
  expect_identical(nrow(lcqc_db_batches(db, status = "saving")), 0L)
  expect_identical(nrow(lcqc_db_batches(db, from = Sys.Date() - 1, to = Sys.Date() + 1)), 1L)
  expect_identical(nrow(lcqc_db_batches(db, to = Sys.Date() - 2)), 0L)
  # the trace lists the batch with the files it did not save (review of WP3), forward from the lot and backward from a
  # serial number
  tr <- lcqc_db_trace(db, lot = "L-A")
  expect_identical(tr$batches$number, "B-000001")
  expect_match(tr$batches$not_saved, "vial cracked", fixed = TRUE)
  expect_match(tr$batches$not_saved, "same file as row 5", fixed = TRUE)
  expect_identical(lcqc_db_trace(db, serial = "HIL-0001")$batches$number, "B-000001")
  f <- withr::local_tempfile(fileext = ".csv")
  lcqc_trace_report(tr, f, format = "csv")
  expect_true(any(grepl("^\"?batches", readLines(f, encoding = "UTF-8"))))
  bt_hashes_ok(db)
  # a batch is saved once
  e <- expect_error(lcqc_db_batch_save(db, b), class = "lcqc_batch_save")
  expect_identical(e$code, "already_saved")
})

test_that("save: a retest needs its reason; a row processed by hand is used; a forced stop between two columns and the resume write nothing twice", {
  db <- local_test_db()
  m <- bt_db(db)
  # C18-0001 was tested before (its deciding analysis)
  prior <- rec_testmix(db, column = "C18-0001", method_version = m$version)
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("t%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002", "C18-0003"), run_values = rep(150, 3), db = db,
                       version = m$version)
  expect_true("retest" %in% p$flags[[1]])
  b <- lcqc_batch_run(p, m$def, wd)
  # row 2 opened in the workbench and saved from the Save dialog after the batch started
  hand <- lcqc_db_record(db, file.path(wd, "2.lcqc"), column = "C18-0002", method_version = m$version,
                         uid = lcqc_db_new_uid(), run_values = list(bp = 150))
  e <- expect_error(lcqc_db_batch_save(db, b), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "retest_reason")
  expect_identical(e$problems$serial, "C18-0001")
  e <- expect_error(lcqc_db_batch_save(db, b, retest_reasons = "bad_luck"), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "retest_code")
  # the worker is killed after the first column's transaction
  expect_error(lcqc_db_batch_save(db, b, retest_reasons = list("C18-0001" = "equilibration"),
                                  progress = function(done, total, serial) if (done == 1) stop("worker killed")),
               "worker killed")
  run <- bt_q(db, "SELECT * FROM batch_run")
  expect_identical(run$status, "saving")
  expect_identical(bt_q(db, "SELECT seq FROM batch_item")$seq, 1L)
  n_an <- bt_q(db, "SELECT COUNT(*) AS n FROM analysis")$n
  expect_identical(n_an, 3L)   # (the prior test, the hand-processed row, row 1)
  expect_true(dir.exists(wd))
  # the resume skips the column written and writes the others once
  s <- lcqc_db_batch_save(db, b, retest_reasons = list("C18-0001" = "equilibration"))
  expect_identical(s$status, "saved")
  expect_identical(s$skipped, "C18-0001")
  expect_identical(s$written, c("C18-0002", "C18-0003"))
  expect_identical(bt_q(db, "SELECT COUNT(*) AS n FROM analysis")$n, 4L)
  expect_identical(bt_q(db, "SELECT COUNT(*) AS n FROM batch_run")$n, 1L)
  it <- bt_q(db, "SELECT * FROM batch_item ORDER BY seq")
  expect_identical(it$seq, 1:3)
  expect_identical(it$source, c("engine", "app", "engine"))
  expect_identical(it$analysis_id[2], as.integer(hand$analysis_id))
  # no analysis, file or event twice
  a <- bt_q(db, "SELECT * FROM analysis")
  expect_false(anyDuplicated(a$uid) > 0)
  expect_false(anyDuplicated(a$file_sha256) > 0)
  cr <- bt_q(db, "SELECT entity_id FROM event WHERE entity = 'analysis' AND action = 'create'")
  expect_identical(nrow(cr), nrow(a))
  expect_identical(nrow(bt_q(db, "SELECT 1 FROM event WHERE entity = 'batch' AND action = 'batch_save'")), 3L)
  # the retest relation and its reason (F6, R28); the hand-processed row keeps its own analysis (not of the batch)
  r1 <- a[a$uid == b$items$analysis_uid[1], ]
  expect_identical(c(r1$retest_of, r1$retest_reason), c(as.integer(prior$analysis_id), "equilibration"))
  expect_true(is.na(a$batch_id[a$analysis_id == hand$analysis_id]))
  expect_identical(sum(!is.na(a$batch_id)), 2L)
  bt_hashes_ok(db)
})

test_that("save: a STOP file stops it between columns; abandon needs a reason and is final", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("u%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002", "C18-0003"), run_values = rep(150, 3), db = db,
                       version = m$version)
  b <- lcqc_batch_run(p, m$def, wd)
  s <- lcqc_db_batch_save(db, b, progress = function(done, total, serial) if (done == 1) lcqc_job_cancel(wd))
  expect_identical(s$status, "saving")
  expect_true(s$stopped)
  expect_identical(s$written, "C18-0001")
  expect_identical(jsonlite::fromJSON(file.path(wd, "save.json"))$status, "stopped")
  expect_identical(lcqc_db_batches(db, status = "saving")$number, "B-000001")
  e <- expect_error(lcqc_db_batch_abandon(db, "B-000001", ""), class = "lcqc_db_reason_needed")
  lcqc_db_batch_abandon(db, "B-000001", "wrong vials loaded")
  l <- lcqc_db_batches(db)
  expect_identical(c(l$status, l$comment), c("abandoned", "wrong vials loaded"))
  ev <- bt_q(db, "SELECT reason FROM event WHERE entity = 'batch' AND to_status = 'abandoned'")
  expect_identical(ev$reason, "wrong vials loaded")
  e <- expect_error(lcqc_db_batch_abandon(db, b$uid, "again"), class = "lcqc_db_transition")
  e <- expect_error(lcqc_db_batch_save(db, b), class = "lcqc_batch_save")
  expect_identical(e$code, "abandoned")
  # (the column saved before the stop stays saved, with its batch item)
  expect_identical(bt_q(db, "SELECT state FROM batch_item")$state, "saved")
  expect_error(lcqc_db_batch_abandon(db, "B-000009", "x"), class = "lcqc_db_not_found")
})

test_that("save: review decisions: a group rejected with a reason, a one-off specification stays one-off, a pass set by hand refused; certificate requests after the save", {
  db <- local_test_db()
  m <- bt_db(db)
  lcqc_db_cert_settings(db, list(default_template = m$fm$template), reason = "certificate template")
  d <- withr::local_tempdir()
  for (i in 1:4) bt_mix(d, sprintf("v%d.csv", i), shift = i / 1000)
  bt_mix(d, "v5.csv", shift = 0.10)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0001", "C18-0002", "C18-0003", "C18-0004"),
                       run_values = rep(150, 5), db = db, version = m$version)
  b <- lcqc_batch_run(p, m$def, wd)
  expect_identical(b$items$auto_verdict[5], "fail")
  e <- expect_error(lcqc_db_batch_save(db, b, decisions = list(list(serial = "C18-0004", verdict = "pass", reason = "x"))),
                    class = "lcqc_batch_save")
  expect_identical(e$problems$code, "override_pass")
  sp <- m$def$specs[, c("uid", "lower")]
  sp$lower[m$def$specs$metric == "N_USP"] <- 20000
  e <- expect_error(lcqc_db_batch_save(db, b, decisions = list(list(serial = "C18-0002", specs = sp, spec_save = "version",
                                                                    reason = "x"))), class = "lcqc_batch_save")
  expect_identical(e$code, "spec_version")
  s <- lcqc_db_batch_save(db, b, request = TRUE,
                          decisions = list(list(serial = "C18-0001", verdict = "fail", reason = "tailing seen on the trace"),
                                           list(serial = "C18-0002", specs = sp, reason = "customer asks for N >= 20 000")),
                          acks = list("C18-0003" = list(method_not_linked = "the test-mix method is used for this product")))
  x <- lcqc_db_batch(db, s$batch_id)
  g <- x$groups
  expect_identical(c(g$auto_verdict, g$verdict, g$verdict_source, g$verdict_reason),
                   c("pass", "fail", "override", "tailing seen on the trace"))
  expect_identical(x$analyses$verdict[!is.na(x$analyses$group_id)], c("fail", "fail"))
  a2 <- x$analyses[x$analyses$uid == b$items$analysis_uid[3], ]
  expect_identical(c(a2$spec_source, a2$auto_verdict, a2$verdict), c("one_off", "fail", "fail"))
  expect_identical(c(s$n_pass, s$n_fail), c(1L, 3L))
  # (the method version is unchanged: one approved version of the method; the one-off set is with the evaluation)
  expect_identical(bt_q(db, "SELECT COUNT(*) AS n FROM method_version WHERE method_id = ? AND status = 'approved'",
                        m$fm$method)$n, 1L)
  # requests (WP4): only C18-0003 passes with its blocking flag acknowledged, and its certificate is requested
  rq <- s$requests
  expect_identical(rq$serial, c("C18-0001", "C18-0002", "C18-0003", "C18-0004"))
  expect_identical(rq$problem, c("not_passed", "not_passed", NA, "not_passed"))
  expect_identical(rq$eligible, c(FALSE, FALSE, TRUE, FALSE))
  expect_match(rq$number[3], "^CC-[0-9]{4}-00001$")
  expect_identical(lcqc_db_certificate_requests(db, batch = s$batch_id)$serial, "C18-0003")
  bt_hashes_ok(db)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Performance (spec 9): a 20-file batch < 90 s from Run to review
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("a 20-column synthetic batch runs from plan to review well within 90 s", {
  skip_on_cran()
  d <- withr::local_tempdir()
  for (i in 1:20) bt_mix(d, sprintf("col%02d.csv", i), shift = i / 400)
  wd <- withr::local_tempdir()
  t0 <- proc.time()[["elapsed"]]
  p <- lcqc_batch_plan(d, serials = sprintf("C-%03d", 201:220), run_values = rep(150, 20))
  b <- lcqc_batch_run(p, bt_method(), wd)
  s <- lcqc_batch_summary(b)
  secs <- proc.time()[["elapsed"]] - t0
  expect_identical(nrow(s), 20L)
  expect_identical(sum(b$items$state == "done"), 20L)
  expect_lt(secs, 90)
  # (the time of this PC, for the work-package notes: LCQC_BATCH_TIMING=true prints it)
  if (identical(Sys.getenv("LCQC_BATCH_TIMING"), "true")) {
    cat(sprintf("\n20-file batch: %.1f s from plan to review; lcqc_process() median %.2f s\n", secs,
                stats::median(b$items$seconds)))
  }
})

test_that("a 20-column synthetic batch saves well within 30 s, every record hash valid", {
  skip_on_cran()
  db <- local_test_db()
  m <- bt_db(db)
  serials <- sprintf("C18-%04d", 101:120)
  lcqc_db_columns_add(db, serials, product = m$r$products[["P150"]], lot = m$r$lots[["A"]])
  d <- withr::local_tempdir()
  for (i in 1:20) bt_mix(d, sprintf("col%02d.csv", i), shift = i / 400)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = serials, run_values = rep(150, 20), db = db, version = m$version)
  b <- lcqc_batch_run(p, m$def, wd)
  expect_identical(sum(b$items$state == "done"), 20L)
  t0 <- proc.time()[["elapsed"]]
  s <- lcqc_db_batch_save(db, b)
  secs <- proc.time()[["elapsed"]] - t0
  expect_identical(s$status, "saved")
  expect_identical(s$n_columns, 20L)
  expect_identical(nrow(bt_q(db, "SELECT 1 FROM analysis WHERE batch_id = ?", s$batch_id)), 20L)
  expect_lt(secs, 30)
  bt_hashes_ok(db)
  if (identical(Sys.getenv("LCQC_BATCH_TIMING"), "true")) cat(sprintf("\n20-column batch saved in %.1f s\n", secs))
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Review of WP3: one regression test per defect found
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("plan: a text file without a table of numbers and files that cannot be read are refused, without warnings; two unreadable files are not the same file", {
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("r%02d.csv", i), shift = i / 1000)
  writeLines("lab notebook", file.path(d, "notes.txt"))
  p <- expect_silent(lcqc_batch_plan(d, serials = "C-1\nC-2\nC-3"))
  r <- match("notes.txt", p$file_name)
  expect_identical(c(p$state[r], p$reason_code[r]), c("error", "unreadable"))
  expect_identical(p$serial[p$state == "ok"], c("C-1", "C-2", "C-3"))
  # (r02 and r03 held by the acquisition software: no SHA-256)
  real <- lcqc_sha256
  testthat::local_mocked_bindings(lcqc_sha256 = function(path = NULL, text = NULL) {
    if (!is.null(path) && basename(path) %in% c("r02.csv", "r03.csv")) {
      warning("cannot open file: Permission denied")
      return(NA_character_)
    }
    real(path = path, text = text)
  })
  p <- expect_silent(lcqc_batch_plan(d))
  k <- match(c("r02.csv", "r03.csv"), p$file_name)
  expect_identical(p$state[k], c("error", "error"))
  expect_identical(p$reason_code[k], c("unreadable", "unreadable"))
  expect_false(any(grepl("same file", p$reason, fixed = TRUE)))
})

test_that("plan: run values: an empty cell is no value, a unit after the number is read and converted, 0 or less is refused, a value for a serial not in the batch is refused", {
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("v%d.csv", i), shift = i / 1000)
  s <- "C-1\nC-2\nC-3"
  expect_identical(lcqc_batch_plan(d, serials = s, run_values = "C-1\t150\nC-2\t\nC-3\t160,5")$bp, c(150, NA, 160.5))
  expect_equal(lcqc_batch_plan(d, serials = s, run_values = "150 bar\n15 MPa\n2000 psi")$bp, c(150, 150, 2000 * 0.0689475729))
  expect_identical(lcqc_batch_plan(d, serials = s, run_values = "C-1 150 bar\nC-2 151\nC-3 152")$bp, c(150, 151, 152))
  for (rv in list("150\n0\n-5", c(150, 0, 150), "C-1\t150\nC-2\t-3\nC-3\t150")) {
    e <- expect_error(lcqc_batch_plan(d, serials = s, run_values = rv), class = "lcqc_batch_plan")
    expect_identical(e$code, "run_value_number")
  }
  e <- expect_error(lcqc_batch_plan(d, serials = s, run_values = "C-1\t150\nC-20\t150\nC-3\t150"), class = "lcqc_batch_plan")
  expect_identical(c(e$code, e$serial), c("run_value_serial", "C-20"))
  p <- lcqc_batch_plan(d, serials = s)
  for (v in list(0, "-3", "0,0")) {
    e <- expect_error(lcqc_batch_plan_set(p, 1, run_value = v), class = "lcqc_batch_plan")
    expect_identical(e$code, "run_value_number")
  }
  expect_identical(lcqc_batch_plan_set(p, 1, run_value = "155 bar")$bp[1], 155)
  expect_identical(.lcqc_batch_bp_convert(0, "bar", "bar"), NA_real_)   # (a file's hint of 0 is no value)
})

test_that("plan: an .lcd file and its ASCII export are one injection; times of other time-zone knowledge do not order the plan; the same Sample Name and vial within a minute", {
  d <- withr::local_tempdir()
  bt_mix(d, "inj1.lcd")
  bt_mix(d, "inj1.txt", shift = 0.001)
  bt_mix(d, "inj2.csv", shift = 0.002)
  bt_mix(d, "inj3.csv", shift = 0.003)
  bt_mix(d, "inj4.csv", shift = 0.004)
  bt_mock_meta(list(
    inj1.lcd = list(format = "shimadzu_bin", sample_name = "C-1", acquired_utc = "2026-12-20T07:00:00.000Z", acquired_tz_known = TRUE),
    inj1.txt = list(sample_name = "C-1", acquired_utc = "2026-12-20T10:00:00", acquired_tz_known = FALSE),
    inj2.csv = list(sample_name = "C-2", vial = "5", acquired_utc = "2026-12-20T10:20:00", acquired_tz_known = FALSE),
    inj3.csv = list(sample_name = "C-2", vial = "5", acquired_utc = "2026-12-20T10:20:40", acquired_tz_known = FALSE),
    inj4.csv = list(sample_name = "C-2", vial = "5", acquired_utc = "2026-12-20T10:40:00", acquired_tz_known = FALSE)))
  p <- lcqc_batch_plan(d)
  expect_identical(attr(p, "batch")$order_by, "file_name")
  expect_identical(p$file_name, c("inj1.lcd", "inj1.txt", "inj2.csv", "inj3.csv", "inj4.csv"))
  same <- vapply(p$flags, function(f) "same_injection" %in% f, NA)
  expect_identical(same, c(TRUE, TRUE, TRUE, TRUE, FALSE))
  # times of one kind order the plan
  p2 <- lcqc_batch_plan(file.path(d, c("inj4.csv", "inj2.csv", "inj1.txt")))
  expect_identical(attr(p2, "batch")$order_by, "acquired")
  expect_identical(p2$file_name, c("inj1.txt", "inj2.csv", "inj4.csv"))
  expect_false(any(vapply(p2$flags, function(f) "same_injection" %in% f, NA)))
})

test_that("plan: a serial chosen by hand stays when the row is a blank and a test again; cleared, its acknowledgement goes too", {
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("c%d.csv", i), shift = i / 1000)
  p <- lcqc_batch_plan(d, serials = "C-1\nC-99")
  p <- lcqc_batch_plan_set(p, 2, serial = "C-2", reason = "label misread")
  p <- lcqc_batch_plan_set(p, 2, role = "blank")
  expect_true(is.na(p$serial[2]))
  p <- lcqc_batch_plan_set(p, 2, role = "test")
  expect_identical(c(p$serial[2], p$serial_source[2]), c("C-2", "chosen"))
  expect_identical(p$acks[[2]], list(serial_chosen = "label misread"))
  p <- lcqc_batch_plan_set(p, 2, serial = NA)
  expect_identical(c(p$serial[2], p$serial_source[2]), c("C-99", "pasted"))
  expect_length(p$acks[[2]], 0L)
})

test_that("plan with the register: a column of a child lot of the batch's lot is of that lot", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("l%d.csv", i), shift = i / 1000)
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0004", "HIL-0001"), db = db, lot = "L-A", version = m$version)
  expect_false("serial_other_lot" %in% flags_of(p, 1))
  expect_false("serial_other_lot" %in% flags_of(p, 2))   # (L-A1, a packing lot of L-A)
  expect_true("serial_other_lot" %in% flags_of(p, 3))    # (L-B)
})

test_that("run: the working folder holds the batch only; a stale lock (process id used again) or one of another computer; unlock; a Stop after the last item; the rows are fixed once a save started", {
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("w%d.csv", i), shift = i / 1000)
  p <- lcqc_batch_plan(d, serials = c("C-1", "C-2"), run_values = c(150, 150))
  e <- expect_error(lcqc_batch_run(p, bt_method(), d), class = "lcqc_batch_resume")
  expect_identical(e$code, "workdir_foreign")
  wd <- withr::local_tempdir()
  writeLines("x", file.path(wd, "notes.txt"))
  e <- expect_error(lcqc_batch_run(p, bt_method(), wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "workdir_foreign")
  unlink(file.path(wd, "notes.txt"))
  b <- lcqc_batch_run(p, bt_method(), wd)
  expect_identical(b$status, "done")
  # a Stop pressed just after the last item (older than the end of the run) is used up by the next run
  writeLines("x", file.path(wd, "STOP"))
  Sys.setFileTime(file.path(wd, "STOP"), Sys.time() - 3600)
  p2 <- lcqc_batch_plan_set(p, 2, serial = "C-9", reason = "relabelled")
  b2 <- lcqc_batch_run(p2, bt_method(), wd)
  expect_identical(b2$status, "done")
  expect_false(file.exists(file.path(wd, "STOP")))
  skip_if_not_installed("ps")
  # a lock left by a crash whose process id is now another live program (another start time): not held
  parent <- ps::ps_ppid()
  writeLines(c(as.character(parent), "12345", .lcqc_host()), file.path(wd, "RUNNING"))
  st <- jsonlite::fromJSON(file.path(wd, "state.json"), simplifyVector = FALSE)
  st$status <- "running"
  st$pid <- parent
  st$pid_created <- 12345
  st$host <- .lcqc_host()
  .lcqc_batch_write_json(st, file.path(wd, "state.json"))
  expect_identical(lcqc_batch_load(wd)$status, "interrupted")
  p3 <- lcqc_batch_plan_set(p2, 2, serial = "C-8", reason = "relabelled again")
  expect_identical(lcqc_batch_run(p3, bt_method(), wd)$status, "done")
  # a lock written on another computer is held until it is broken
  writeLines(c("4242", "1", "OTHER-PC"), file.path(wd, "RUNNING"))
  e <- expect_error(lcqc_batch_run(p3, bt_method(), wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "running")
  expect_true(lcqc_batch_unlock(wd))
  expect_false(file.exists(file.path(wd, "RUNNING")))
  expect_false(lcqc_batch_unlock(wd))
  # a lock of a live process with its own start time is not broken
  writeLines(c(as.character(parent), format(.lcqc_pid_created(parent), digits = 15), .lcqc_host()), file.path(wd, "RUNNING"))
  e <- expect_error(lcqc_batch_unlock(wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "running")
  unlink(file.path(wd, "RUNNING"))
  # once a save started, the same plan still runs, a changed one is refused
  writeLines("{}", file.path(wd, "save.json"))
  expect_identical(lcqc_batch_run(p3, bt_method(), wd)$status, "done")
  e <- expect_error(lcqc_batch_run(p2, bt_method(), wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "save_started")
})

test_that("save: numeric serial numbers are serials in decisions and acknowledgements; a name that is no serial is a row", {
  db <- local_test_db()
  m <- bt_db(db)
  # (a maker whose serial numbers are digits only)
  ln <- lcqc_db_line_save(db, list(name = "Numbered", serial_pattern = "######"))
  pn <- lcqc_db_product_save(db, list(part_number = "N-150", name = "C18 150 x 4.6 mm", line = ln, length_mm = 150,
                                      id_mm = 4.6, particle_um = 5))
  lt <- lcqc_db_lot_save(db, list(lot_number = "N-1", line = ln))
  added <- lcqc_db_columns_add(db, c("000002", "102345", "102346"), product = pn, lot = lt)
  expect_true(all(added$ok))
  d <- withr::local_tempdir()
  for (i in 1:4) bt_mix(d, sprintf("n%d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("102345", "102345", "000002", "102346"), run_values = rep(150, 4), db = db,
                       version = m$version)
  b <- lcqc_batch_run(p, m$def, wd)
  s <- lcqc_db_batch_save(db, b, decisions = list(list(serial = "000002", exclude = TRUE, reason = "wrong vial")),
                          acks = list("102346" = list(method_not_linked = "test-mix method used"),
                                      "2" = list(method_not_linked = "row two")))
  it <- lcqc_db_batch(db, s$batch_id)$items
  expect_identical(it$state, c("saved", "saved", "excluded", "saved"))
  expect_identical(it$reason[3], "wrong vial")
  expect_false(is.na(it$group_id[1]))
  expect_identical(it$group_id[1], it$group_id[2])
  expect_identical(jsonlite::fromJSON(it$acks[4]), list(method_not_linked = "test-mix method used"))
  expect_identical(jsonlite::fromJSON(it$acks[2]), list(method_not_linked = "row two"))
  expect_true(is.na(it$acks[1]))
  expect_identical(.lcqc_batch_rows_of(p, 3, "auto")$rows, 3L)
  expect_identical(.lcqc_batch_rows_of(p, "102346", "auto")$rows, 4L)
})

test_that("save: refusals before anything is written (a missing analysis file, a back pressure of 0, a verdict for a single row processed by hand, an analysis file saved already); a refused copy of a blank keeps its reason", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("t%d.csv", i), shift = i / 1000)
  tt <- seq(0, 12, by = 0.01)
  utils::write.csv(data.frame(Time = tt, Signal = round(withr::with_seed(7, stats::rnorm(length(tt), sd = 0.2)), 5)),
                   file.path(d, "t4_blank.csv"), row.names = FALSE)
  file.copy(file.path(d, "t4_blank.csv"), file.path(d, "t5_blank.csv"))
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002", "C18-0003"), run_values = rep(150, 3), db = db,
                       version = m$version)
  expect_identical(p$state[5], "error")
  b <- lcqc_batch_run(p, m$def, wd)
  none_written <- function() expect_identical(nrow(bt_q(db, "SELECT * FROM batch_run")), 0L)
  file.rename(file.path(wd, "3.lcqc"), file.path(wd, "3.lcqc.bak"))
  e <- expect_error(lcqc_db_batch_save(db, b), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "file_missing")
  none_written()
  file.rename(file.path(wd, "3.lcqc.bak"), file.path(wd, "3.lcqc"))
  b0 <- b
  b0$plan$bp[2] <- 0
  e <- expect_error(lcqc_db_batch_save(db, b0), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "run_value")
  none_written()
  # row 3's analysis file opened from the working folder and saved for another column
  wrong <- lcqc_db_record(db, file.path(wd, "3.lcqc"), column = "C18-0005", method_version = m$version,
                          uid = lcqc_db_new_uid(), run_values = list(bp = 150))
  e <- expect_error(lcqc_db_batch_save(db, b, reasons = list(raw_duplicate = "checked")), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "analysis_exists")
  none_written()
  lcqc_db_invalidate(db, wrong$analysis_id, "saved for the wrong column")
  # row 2 saved from the workbench: its verdict is set on that analysis, not in the batch review
  hand <- lcqc_db_record(db, file.path(wd, "2.lcqc"), column = "C18-0002", method_version = m$version,
                         uid = lcqc_db_new_uid(), run_values = list(bp = 150))
  e <- expect_error(lcqc_db_batch_save(db, b, decisions = list(list(serial = "C18-0002", verdict = "fail",
                                                                    reason = "cracked frit seen"))), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "decision_row")
  none_written()
  s <- lcqc_db_batch_save(db, b)
  it <- lcqc_db_batch(db, s$batch_id)$items
  expect_identical(it$state, c("saved", "saved", "saved", "excluded", "error"))
  expect_identical(it$reason[4:5], c("blank injection", "same file as row 4"))
  expect_identical(it$source[2], "app")
  expect_true(is.na(it$injection_no[2]))   # (the analysis of the workbench has none)
  expect_identical(it$injection_no[c(1, 3)], c(1L, 1L))
  bt_hashes_ok(db)
})

test_that("save resumed: decisions and acknowledgements of a column already saved cannot change; a plan changed after the save started is refused; skipped columns are reported", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("r%02d.csv", i), shift = i / 1000)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002", "C18-0003"), run_values = rep(150, 3), db = db,
                       version = m$version)
  b <- lcqc_batch_run(p, m$def, wd)
  expect_error(lcqc_db_batch_save(db, b, progress = function(done, total, serial) if (done == 1) stop("worker killed")),
               "worker killed")
  e <- expect_error(lcqc_db_batch_save(db, b, decisions = list(list(seq = 1, exclude = TRUE, reason = "wrong vial"))),
                    class = "lcqc_batch_save")
  expect_identical(e$problems$code, "already_written")
  e <- expect_error(lcqc_db_batch_save(db, b, acks = list("1" = list(method_not_linked = "ok"))), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "already_written")
  # a late file that sorts first: the folder cannot be planned and run again into this batch
  bt_mix(d, "r00.csv", shift = 0.0005)
  p2 <- lcqc_batch_plan(d, serials = c("C18-0004", "C18-0001", "C18-0002", "C18-0003"), run_values = rep(150, 4), db = db,
                        version = m$version)
  e <- expect_error(lcqc_batch_run(p2, m$def, wd), class = "lcqc_batch_resume")
  expect_identical(e$code, "save_started")
  # (nor saved: the row saved first holds another file)
  bx <- b
  bx$plan$sha256[1] <- p2$sha256[1]
  e <- expect_error(lcqc_db_batch_save(db, bx), class = "lcqc_batch_save")
  expect_true("plan_changed" %in% e$problems$code)
  s <- lcqc_db_batch_save(db, b)
  expect_identical(s$skipped, "C18-0001")
  expect_identical(s$written, c("C18-0002", "C18-0003"))
  expect_identical(bt_q(db, "SELECT COUNT(*) AS n FROM analysis")$n, 3L)
})

test_that("save: a chromatogram saved already for the same column gets duplicate; a row processed by hand is used by one batch only", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("h%d.csv", i), shift = i / 1000)
  plan <- function() lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002"), run_values = c(150, 150), db = db,
                                     version = m$version)
  # the same folder planned and run on two computers
  ba <- lcqc_batch_run(plan(), m$def, withr::local_tempdir())
  bb <- lcqc_batch_run(plan(), m$def, withr::local_tempdir())
  expect_identical(nrow(lcqc_db_batch_hand_rows(db, ba)), 0L)
  hand <- lcqc_db_record(db, file.path(ba$workdir, "2.lcqc"), column = "C18-0002", method_version = m$version,
                         uid = lcqc_db_new_uid(), run_values = list(bp = 150))
  # the rows processed by hand before saving (A3): both batches see row 2 until one of them is saved
  ha <- lcqc_db_batch_hand_rows(db, ba)
  expect_identical(ha$seq, 2L)
  expect_identical(ha$serial, "C18-0002")
  expect_identical(ha$analysis_id, as.numeric(hand$analysis_id))
  expect_identical(ha$a_number, sprintf("A-%06d", as.integer(hand$analysis_id)))
  expect_identical(lcqc_db_batch_hand_rows(db, bb$workdir)$seq, 2L)
  sa <- lcqc_db_batch_save(db, ba)
  expect_identical(sa$items$source, c("engine", "app"))
  expect_identical(lcqc_db_batch_hand_rows(db, ba)$seq, 2L)
  expect_identical(nrow(lcqc_db_batch_hand_rows(db, bb)), 0L)
  expect_error(lcqc_db_batch_hand_rows(db, list()), "lcqc_batch_load")
  sb <- lcqc_db_batch_save(db, bb, retest_reasons = "equilibration")
  x <- lcqc_db_batch(db, sb$batch_id)
  expect_identical(x$items$source, c("engine", "engine"))
  expect_true(all(vapply(x$items$flags, function(f) "duplicate" %in% jsonlite::fromJSON(f), NA)))
  expect_true(all(vapply(x$analyses$flags, function(f) "duplicate" %in% jsonlite::fromJSON(f), NA)))
  bt_hashes_ok(db)
})

test_that("save: a column tested on another computer during the save stops the save before that column; saved again it is a retest", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("x%d.csv", i), shift = i / 1000)
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002"), run_values = c(150, 150), db = db, version = m$version)
  b <- lcqc_batch_run(p, m$def, withr::local_tempdir())
  other <- NULL
  e <- expect_error(lcqc_db_batch_save(db, b, progress = function(done, total, serial) {
    if (done == 1) other <<- rec_testmix(db, column = "C18-0002", method_version = m$version)
  }), class = "lcqc_batch_save")
  expect_identical(e$code, "changed")
  e <- expect_error(lcqc_db_batch_save(db, b), class = "lcqc_batch_save")
  expect_identical(e$problems$code, "retest_reason")
  s <- lcqc_db_batch_save(db, b, retest_reasons = list("C18-0002" = "equilibration"))
  expect_identical(s$status, "saved")
  a <- bt_q(db, "SELECT retest_of, retest_reason FROM analysis WHERE uid = ?", b$items$analysis_uid[2])
  expect_identical(c(a$retest_of, a$retest_reason), c(as.integer(other$analysis_id), "equilibration"))
  bt_hashes_ok(db)
})

test_that("save: a member excluded in the review leaves the group the verdict of the injections saved", {
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  bt_mix(d, "g1.csv", shift = 0.001)
  bt_mix(d, "g2.csv", shift = 0.002)
  bt_mix(d, "g3.csv", shift = 0.10)
  p <- lcqc_batch_plan(d, serials = rep("C18-0001", 3), run_values = rep(150, 3), db = db, version = m$version)
  b <- lcqc_batch_run(p, m$def, withr::local_tempdir())
  expect_identical(b$groups[["1"]]$auto_verdict, "fail")
  s <- lcqc_db_batch_save(db, b, decisions = list(list(seq = 3, exclude = TRUE, reason = "late peaks: wrong mobile phase"),
                                                  list(serial = "C18-0001", verdict = "pass", reason = "two good injections")))
  g <- lcqc_db_batch(db, s$batch_id)$groups
  expect_identical(c(g$n, g$auto_verdict, g$verdict, g$verdict_source), c("2", "pass", "pass", "auto"))
})

test_that("save with a version without specifications: acknowledgements stay in the batch items; two injections of one column count once", {
  db <- local_test_db()
  m <- bt_db(db)
  v0 <- lcqc_db_method_version_new(db, m$fm$method, bt_settings(), change_note = "no specifications", copy_from = m$version)
  d0 <- lcqc_db_method_definition(db, v0)
  sp <- d0$specs[0, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl",
                      "upper_incl", "decimals", "limit_rule", "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  lcqc_db_method_definition_save(db, v0, specs = sp, row_version = d0$version$row_version)
  lcqc_db_method_version_status(db, v0, "approved")
  def0 <- lcqc_db_method_definition(db, v0)
  d <- withr::local_tempdir()
  for (i in 1:3) bt_mix(d, sprintf("z%d.csv", i), shift = i / 1000)
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0001", "C18-0002"), run_values = rep(150, 3), db = db, version = v0)
  b <- lcqc_batch_run(p, def0, withr::local_tempdir())
  s <- lcqc_db_batch_save(db, b, acks = list("C18-0002" = list(method_not_linked = "the test-mix method is used")))
  expect_identical(s$status, "saved")
  expect_identical(s$n_columns, 2L)
  x <- lcqc_db_batch(db, s$batch_id)
  expect_identical(jsonlite::fromJSON(x$items$acks[3]), list(method_not_linked = "the test-mix method is used"))
  expect_true(all(is.na(x$analyses$eval_id)))
})

test_that("save: an instrument offered because it is the only one registered is recorded as from the file's metadata only where the file names it", {
  db <- local_test_db()
  m <- bt_db(db)
  lcqc_db_set_status(db, "instrument", m$r$instruments[2], "retired", reason = "sold")
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("i%d.csv", i), shift = i / 1000)
  p <- local({
    bt_mock_meta(list(i1.csv = list(instrument_name = "HPLC-1 (LC-2030)")))
    lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002"), run_values = c(150, 150), db = db, version = m$version)
  })
  expect_true(attr(p, "batch")$instrument_auto)
  b <- lcqc_batch_run(p, m$def, withr::local_tempdir())
  s <- lcqc_db_batch_save(db, b)
  a <- bt_q(db, "SELECT uid, instrument_id, instrument_source FROM analysis ORDER BY analysis_id")
  expect_identical(a$instrument_source, c("metadata", NA))
  expect_true(all(a$instrument_id == m$r$instruments[1]))
})

test_that("save: only the batch's own files are removed from the working folder; a folder left by a crash is cleaned by the next save; a synchronous save job keeps its result beside the folder", {
  withr::local_options(lcqc.bg_sync = TRUE)
  db <- local_test_db()
  m <- bt_db(db)
  d <- withr::local_tempdir()
  for (i in 1:2) bt_mix(d, sprintf("f%d.csv", i), shift = i / 1000)
  wd <- file.path(withr::local_tempdir(), "B1")
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002"), run_values = c(150, 150), db = db, version = m$version)
  lcqc_batch_run(p, m$def, wd)
  writeLines("kept", file.path(wd, "my notes.txt"))   # (put there after the run)
  job <- lcqc_job_start("batch_save", wd, "lcqc_db_batch_save", list(db = db, batch = wd))
  expect_true(lcqc_job_status(job)$ok)
  expect_identical(lcqc_job_result(job)$status, "saved")
  expect_true(file.exists(.lcqc_job_result_path(wd, "batch_save")))
  expect_identical(list.files(wd, all.files = TRUE, no.. = TRUE), "my notes.txt")
  expect_identical(list.files(d), c("f1.csv", "f2.csv"))
  # a batch saved but its folder left behind (a crash before the clean-up): the next save is refused and cleans it
  d2 <- withr::local_tempdir()
  bt_mix(d2, "k1.csv", shift = 0.003)
  wd2 <- file.path(withr::local_tempdir(), "B2")
  p2 <- lcqc_batch_plan(d2, serials = "C18-0003", run_values = 150, db = db, version = m$version)
  b2 <- lcqc_batch_run(p2, m$def, wd2)
  withr::with_options(list(lcqc.batch_keep_workdir = TRUE), lcqc_db_batch_save(db, b2))
  expect_true(file.exists(file.path(wd2, "1.lcqc")))
  e <- expect_error(lcqc_db_batch_save(db, wd2), class = "lcqc_batch_save")
  expect_identical(e$code, "already_saved")
  expect_false(dir.exists(wd2))
})
