# Performance of the Batches and Approvals pages (design/phase3_certificates_spec.md 9, WP6): with 500 saved batches and
# 200 pending certificate requests both pages open (shiny::testServer: the database set in the session and every output
# of the page rendered) within the target of 300 ms on the developer PC; the test allows 1 s so that a slower PC passes.
# The measured times are printed with LCQC_BATCH_TIMING=true; bench/p3_perf_bench.R measures every item of 9.
# Heavy (about a minute and a half): only with LCQC_FULL_TESTS=true.

skip_unless_full_tests()

test_that("Batches and Approvals pages open well within 1 s with 500 saved batches and 200 pending requests", {
  skip_on_cran()
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 220)
  # one real batch of 20 files saved, copied with SQL to 500 saved batches of 20 items each
  serials <- sprintf("TM-%04d", 1:20)
  d <- p3_testmix_folder(serials)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = serials, run_values = rep(150, 20), db = db, version = fx$version)
  b <- lcqc_batch_run(p, lcqc_db_method_definition(db, fx$version), wd)
  expect_identical(lcqc_db_batch_save(db, b)$status, "saved")
  lcqc_db_write(db, function(con, ctx) {
    b1 <- DBI::dbGetQuery(con, "SELECT * FROM batch_run")
    it <- DBI::dbGetQuery(con, "SELECT * FROM batch_item WHERE batch_id = ?", params = list(b1$batch_id))
    for (i in 1:499) {
      r <- b1
      r$batch_id <- NULL
      r$uid <- paste0(substr(b1$uid, 1, 20), sprintf("%012d", i))
      r$status <- "saving"
      r$started_at <- lcqc_now_utc(as.POSIXct("2026-01-05 08:00:00", tz = "UTC") + i * 43200)
      r$report_document_id <- NA_integer_
      DBI::dbAppendTable(con, "batch_run", r)
      it$batch_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
      DBI::dbAppendTable(con, "batch_item", it)
      DBI::dbExecute(con, "UPDATE batch_run SET status = 'saved' WHERE batch_id = ?", params = list(it$batch_id[1]))
    }
  })
  # 200 pending requests: columns with a passing test-mix analysis each
  for (s in sprintf("TM-%04d", 21:220)) {
    p3_saved_pass(db, s, fx$version)
    lcqc_db_certificate_request(db, s)
  }
  expect_identical(nrow(lcqc_db_batches(db)), 500L)
  expect_identical(nrow(lcqc_db_certificate_requests(db)), 200L)
  open_page <- function(server, outs) {
    t <- NA_real_
    shiny::testServer(server, args = p3_page_args(), {
      t0 <- proc.time()[["elapsed"]]
      p3_open(e, session, db)
      for (o in outs) expect_false(is.null(output[[o]]), info = o)
      t <<- proc.time()[["elapsed"]] - t0
      if (identical(outs[1], "count")) expect_match(paste(as.character(output$count$html), collapse = ""), 'data-count="200"')
    })
    t
  }
  ta <- vapply(1:4, function(i) open_page(e$db_approvals_server, c("count", "actions", "list")), numeric(1))
  tb <- vapply(1:4, function(i) open_page(e$db_batches_server, c("toolbar", "filters", "table")), numeric(1))
  expect_lt(stats::median(ta[-1]), 1)
  expect_lt(stats::median(tb[-1]), 1)
  if (identical(Sys.getenv("LCQC_BATCH_TIMING"), "true")) {
    cat(sprintf("\nApprovals page: %.3f s first, %.3f s median; Batches page: %.3f s first, %.3f s median\n",
                ta[1], stats::median(ta[-1]), tb[1], stats::median(tb[-1])))
  }
})
