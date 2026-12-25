#R/batch_job.R: the progress of a batch save (save.json, written by lcqc_db_batch_save()) in lcqc_job_status() for
#kind "batch_save" (WP5 A3; the badge of the app's background jobs).

test_that("lcqc_job_status(): a batch save reports save.json, a batch run state.json", {
  withr::local_options(lcqc.bg_sync = TRUE)
  wd <- withr::local_tempdir()
  #the run's counts (state.json) and a save stopped after 3 of 5 columns (save.json)
  .lcqc_batch_write_json(list(n_done = 8, n_total = 8), .lcqc_batch_path(wd, "state"))
  .lcqc_batch_save_state(wd, list(status = "saving", batch_id = 7, n_total = 5, n_done = 3))
  js <- lcqc_job_start("batch_save", wd, function() TRUE)
  s <- lcqc_job_status(js)
  expect_identical(s[c("kind", "finished", "ok", "done", "total")],
                   list(kind = "batch_save", finished = TRUE, ok = TRUE, done = 3, total = 5))
  expect_identical(s$save$status, "saving")
  expect_identical(s$state$n_total, 8L)
  #another kind on the same folder: state.json, no save
  jr <- lcqc_job_start("batch_run", wd, function() TRUE)
  r <- lcqc_job_status(jr)
  expect_identical(r[c("done", "total")], list(done = 8, total = 8))
  expect_null(r$save)
  #a save that has not written its progress yet: the run's counts
  unlink(file.path(wd, "save.json"))
  expect_identical(lcqc_job_status(js)[c("done", "total")], list(done = 8, total = 8))
  #the folder removed by a finished save: nothing to count, the result still there
  wd2 <- withr::local_tempdir()
  j2 <- lcqc_job_start("batch_save", wd2, function() "saved")
  unlink(wd2, recursive = TRUE)
  s2 <- lcqc_job_status(j2)
  expect_true(s2$ok)
  expect_identical(c(s2$done, s2$total), c(NA_real_, NA_real_))
  expect_identical(lcqc_job_result(j2), "saved")
})
