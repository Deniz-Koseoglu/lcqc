# Manual peak edits in the engine (PE4, peak editor spec 6.2, 6.3, 8 "Engine"): lcqc_process(peak_edits =) equals
# lcqc_peak_edit() applied to the detection followed by the later steps, the bundle carries the log (and nothing
# without edits), lcqc_run_replay() and an app file replay the log, a bad log is refused, the settings hash does not
# change.

pe_method <- function() list(peaks = fake_method_peaks(), specs = fake_method_specs(), conditions = list(bp_unit = "bar"))

test_that("lcqc_process(peak_edits =) applies the log right after the detection, flags it and logs each row", {
  f <- fake_testmix("S1", split = TRUE)
  steps <- c("detect", "integ", "tplate", "res")
  r0 <- lcqc_process(f, list(), steps = steps)
  log <- pe_merge_log(r0$outputs$detect)
  r1 <- lcqc_process(f, list(), steps = steps, peak_edits = log)
  # the detection is the one lcqc_peak_edit() gives on the unedited detection
  ed <- lcqc_peak_edit(r0$outputs$detect, log, plot = FALSE)
  expect_identical(r1$outputs$detect$results$Peak_Extents, ed$results$Peak_Extents)
  expect_identical(r1$outputs$detect$results$Peak_Edits$map, ed$results$Peak_Edits$map)
  # the later steps use the edited peaks: one peak fewer, the integration and plates of the merged table
  expect_identical(nrow(r1$summary$peaks), nrow(r0$summary$peaks) - 1L)
  expect_identical(nrow(r1$outputs$integ$integ_res), nrow(ed$results$Peak_Extents))
  expect_identical(nrow(r1$outputs$integ$integ_res), nrow(r0$outputs$integ$integ_res) - 1L)
  expect_true("peak_edit" %in% r1$flags)
  expect_false("peak_edit" %in% r0$flags)
  notes <- r1$log$notes[r1$log$step == "detect"]
  expect_match(notes, "peak edit: Peak at 6.12 min merged into the peak at 5.99 min.", fixed = TRUE)
  # a per-run input: the settings hash is the same
  expect_identical(r1$settings_sha256, r0$settings_sha256)
  expect_identical(r1$match_sha256, r0$match_sha256)
  # the bundle: the log, the map and the counts; the summary's counts and hash
  b <- r1$bundle$peak_edits
  expect_identical(names(b), c("log", "map", "counts"))
  expect_identical(nrow(b$log), 1L)
  expect_identical(b$counts$merged, 1L)
  expect_identical(r1$summary$meta$n_peaks_edited, b$counts$n_peaks)
  expect_identical(r1$summary$meta$n_peaks_excluded, 0L)
  expect_match(r1$summary$meta$peak_edits_sha256, "^[0-9a-f]{64}$")
  # without edits: no bundle element, counts 0, no hash
  expect_false(any(c("peak_edits", "peaks_excluded", "peaks_excluded_peaks") %in% names(r0$bundle)))
  expect_identical(r0$summary$meta$n_peaks_edited, 0L)
  expect_true(is.na(r0$summary$meta$peak_edits_sha256))
  expect_null(r0$summary$peak_edits)
  # an empty log is no edit
  r2 <- lcqc_process(f, list(), steps = steps, peak_edits = lcqc_peak_edits())
  expect_identical(r2$results_digest, r0$results_digest)
})

test_that("the edit hash covers the computing columns only", {
  log <- lcqc_peak_edits(data.frame(action = c("merge", "set"), rt_apex = c(6.12, 4.01), how = c("left", NA),
                                    limit = c(NA, "end"), rt_to = c(NA, 4.3), by = "a", reason = "r", at = "t1"))
  h <- lcqc:::.lcqc_peak_edits_sha256(log)
  rec <- log
  rec$by <- "someone else"
  rec$reason <- "another reason"
  rec$at <- "t2"
  rec$rt_from <- 4.2
  rec$rt_apex_was <- 4.0
  expect_identical(lcqc:::.lcqc_peak_edits_sha256(rec), h)
  comp <- log
  comp$rt_to[2] <- 4.31
  expect_false(identical(lcqc:::.lcqc_peak_edits_sha256(comp), h))
  comp <- log
  comp$how[1] <- "right"
  expect_false(identical(lcqc:::.lcqc_peak_edits_sha256(comp), h))
  expect_true(is.na(lcqc:::.lcqc_peak_edits_sha256(lcqc_peak_edits())))
  expect_true(is.na(lcqc:::.lcqc_peak_edits_sha256(NULL)))
  # a bundle element (list(log, ...)) gives the hash of its log
  expect_identical(lcqc:::.lcqc_peak_edits_sha256(list(log = log)), h)
})

test_that("a log that is not a log, or whose rows do not apply, is refused as lcqc_process_args", {
  f <- fake_testmix("S1", split = TRUE)
  e <- expect_error(lcqc_process(f, list(), peak_edits = data.frame(action = "squeeze", rt_apex = 6)),
                    class = "lcqc_process_args")
  expect_identical(e$arg, "peak_edits")
  e <- expect_error(lcqc_process(f, list(), steps = "detect",
                                 peak_edits = data.frame(action = "merge", rt_apex = 3.3333, how = "left")),
                    class = "lcqc_process_args")
  expect_identical(e$arg, "peak_edits")
  expect_match(conditionMessage(e), "could not be applied")
})

test_that("lcqc_run_replay() applies the log of the bundle again; an app file replays with its log", {
  m <- pe_method()
  f0 <- fake_testmix("S1", split = TRUE)
  det <- lcqc_process(f0, fake_settings(), method = m, conditions = list(bp = 150), steps = "detect")$outputs$detect
  log <- pe_merge_log(det)
  # format 2 (engine)
  f2 <- pe_file(m, "S1", log = log, split = TRUE)
  rp <- lcqc_run_replay(f2)
  expect_true(rp$same)
  expect_true("peak_edit" %in% rp$run$flags)
  expect_identical(nrow(rp$run$bundle$peak_edits$log), 1L)
  # format 1 (the app's layout): the log of its results bundle, the blank, column and conditions of the file
  f1 <- pe_file(m, "S1", log = log, format = 1L, split = TRUE)
  a <- lcqc_analysis_file_read(f1)
  sm <- lcqc_analysis_summary(lcqc_results_bundle_legacy(a$content), a$header)
  expect_identical(sm$meta$n_peaks_edited, attr(f2, "run")$summary$meta$n_peaks_edited)
  expect_identical(sm$meta$peak_edits_sha256, attr(f2, "run")$summary$meta$peak_edits_sha256)
  run <- lcqc:::.lcqc_app_file_process(a$content, method = m)
  expect_identical(run$results_digest, lcqc_results_digest(sm$peaks, sm$results))
  expect_true("peak_edit" %in% run$flags)
  # and without its edits: the unedited run
  un <- lcqc:::.lcqc_unedited_run(a$content, method = m)
  expect_false("peak_edit" %in% un$flags)
  expect_identical(nrow(un$summary$peaks), nrow(sm$peaks) + 1L)
})

test_that("excluded peaks: the bundle counts them and keeps their share among all detected peaks", {
  m <- pe_method()
  f1 <- pe_file(m, "S1", format = 1L, excluded = c(1L, 3L), impurity = TRUE)
  a <- lcqc_analysis_file_read(f1)
  b <- lcqc_results_bundle_legacy(a$content)
  expect_identical(b$peaks_excluded, 2L)
  xp <- b$peaks_excluded_peaks
  expect_identical(xp$peak_no, c(1L, 3L))
  pe <- a$content$sync$peak_detection$outputs$results$Peak_Extents
  expect_equal(xp$area_pct, 100 * pe$top_pa[c(1, 3)] / sum(pe$top_pa, na.rm = TRUE))
  expect_null(b$peak_edits)
  sm <- lcqc_analysis_summary(b, a$header)
  expect_identical(sm$meta$n_peaks_excluded, 2L)
  expect_identical(sm$meta$n_peaks_edited, 0L)
  expect_identical(sm$peaks_excluded, xp)
})
