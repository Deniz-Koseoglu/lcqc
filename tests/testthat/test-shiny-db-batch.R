#The Batches page and the batch wizard (WP5 unit U-BATCH; design/phase3_certificates_spec.md 4.1-4.5, 6.2, 6.6; 6.1 rows
#"Test the 20 columns of lot L and request certificates" and "5 replicate injections", batch path). shiny::testServer
#only; background jobs run at once (option lcqc.bg_sync).

bw_nl <- intToUtf8(10L)

#The app, a database with p3_app_fixture() and a version the synthetic files pass (N (USP) >= 9000, as test-db-batch.R),
#approved as the product's method version: list(e, db, fx) (fx$version is that version; fx$draft a draft copy of it).
bw_setup <- function(n = 20, env = parent.frame()) {
  e <- db_app_test_env(env)
  db_test_local(env)
  withr::local_options(lcqc.bg_sync = TRUE, .local_envir = env)
  db <- local_test_db(env = env)
  fx <- p3_app_fixture(db, n = n)
  v <- lcqc_db_method_version_new(db, fx$method, fake_settings(), change_note = "batch limits", copy_from = fx$version)
  d <- lcqc_db_method_definition(db, v)
  sp <- d$specs[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl",
                    "upper_incl", "decimals", "limit_rule", "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  sp$lower[sp$metric == "N_USP"] <- 9000
  lcqc_db_method_definition_save(db, v, specs = sp, row_version = d$version$row_version)
  lcqc_db_method_version_status(db, v, "approved")
  fx$version <- v
  fx$draft <- lcqc_db_method_version_new(db, fx$method, fake_settings(), change_note = "draft", copy_from = v)
  list(e = e, db = db, fx = fx)
}
bw_alert_texts <- function(alerts) vapply(alerts(), function(a) paste(a$title, a$text), "")
bw_html <- function(x) as.character(x$html %||% x)

#Opens the wizard and goes through files -> plan -> run settings -> run, inside testServer (session of the page).
bw_run <- function(session, ud, folder, version, run_values = NULL, lot = NULL, product = NULL, dry_run = FALSE) {
  ud$lcqc_db_actions$batch_wizard(lot = lot, product = product, version = if (dry_run) version, dry_run = dry_run)
  session$setInputs(`wiz-folder` = folder, `wiz-version` = as.character(version))
  session$setInputs(`wiz-next1` = 1)
  w <- ud$lcqc_batw$w
  if (!identical(shiny::isolate(w$step), 2L)) return(invisible(w))
  session$setInputs(`wiz-next2` = 1)
  session$setInputs(`wiz-run_values` = run_values %||% "", `wiz-analyst` = "A. Analyst", `wiz-run` = 1)
  invisible(w)
}

#Acknowledges every blocking flag of every column of the review (reason "checked").
bw_ack_all <- function(session, ud, e) {
  w <- ud$lcqc_batw$w
  sm <- lcqc_batch_summary(shiny::isolate(w$batch))
  for (i in seq_len(nrow(sm))) {
    f <- if (is.na(sm$flags[i])) character(0) else strsplit(sm$flags[i], "; ", fixed = TRUE)[[1]]
    f <- f[e$db_flag_blocking(f)]
    if (!length(f)) next
    session$setInputs(`wiz-review_table_rows_selected` = i)
    session$setInputs(`wiz-r_ack` = i)
    vals <- stats::setNames(as.list(rep("checked", length(unique(f)))), paste0("wiz-e_ack_", seq_along(unique(f))))
    do.call(session$setInputs, vals)
    session$setInputs(`wiz-edit_ok` = i)
  }
}

test_that("6.1 lot L: 20 columns from batch_wizard(lot =), plan side by side, a wrong paste refused, run, review, save and request certificates", {
  skip_on_cran()
  s <- bw_setup(20)
  e <- s$e
  db <- s$db
  fx <- s$fx
  serials <- names(fx$columns)
  d <- p3_testmix_folder(serials)
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    ud$lcqc_db_actions$batch_wizard(lot = fx$lot)
    expect_identical(ud$lcqc_db_modal, "batch_wizard")
    w <- ud$lcqc_batw$w
    # the version is preselected from the lot's product's default method
    expect_identical(shiny::isolate(w$version), as.character(fx$version))
    expect_identical(shiny::isolate(w$step), 1L)
    session$setInputs(`wiz-folder` = d)
    expect_match(bw_html(output$`wiz-files_info`), "20 files", fixed = TRUE)
    expect_match(bw_html(output$`wiz-files_info`), "20 CSV", fixed = TRUE)
    session$setInputs(`wiz-version` = as.character(fx$version), `wiz-next1` = 1)
    expect_identical(shiny::isolate(w$step), 2L)
    pl <- shiny::isolate(w$plan)
    expect_identical(nrow(pl), 20L)
    expect_identical(pl$serial, serials)
    expect_true(all(pl$mark == "ok"))
    # side by side: file, Sample ID, Sample Name, pasted, serial with its mark
    expect_match(output$`wiz-plan_table`, "Pasted serial", fixed = TRUE)
    tab <- ud$lcqc_batw$plan_df()
    expect_identical(names(tab)[1:6], c("#", "File", "Sample ID", "Sample Name", "Pasted serial", "Serial number"))
    expect_identical(tab$File[1], "TM-0001.csv")
    expect_match(tab[["Serial number"]][1], "data-mark=\"ok\"", fixed = TRUE)
    expect_match(tab[["Serial number"]][1], "TM-0001", fixed = TRUE)
    # a pasted list of the wrong length is refused with both counts; the plan stays
    session$setInputs(`wiz-paste_serials` = paste(serials[1:3], collapse = bw_nl), `wiz-paste_go` = 1)
    expect_true(any(grepl("batch plan", bw_alert_texts(alerts), ignore.case = TRUE)))
    expect_identical(shiny::isolate(w$plan)$serial, serials)
    session$setInputs(`wiz-paste_serials` = paste(serials, collapse = bw_nl), `wiz-paste_go` = 2)
    expect_identical(shiny::isolate(w$plan)$serial_source, rep("pasted", 20))
    session$setInputs(`wiz-next2` = 1)
    expect_identical(shiny::isolate(w$step), 3L)
    expect_match(bw_html(output$`wiz-body`), "20 test injections", fixed = TRUE)
    session$setInputs(`wiz-run_values` = paste(rep("150", 20), collapse = bw_nl), `wiz-analyst` = "A. Analyst",
                      `wiz-run` = 1)
    # (synchronous job: done at once) -> review
    expect_identical(shiny::isolate(w$step), 5L)
    b <- shiny::isolate(w$batch)
    expect_identical(b$status, "done")
    expect_true(dir.exists(shiny::isolate(w$workdir)))
    expect_match(shiny::isolate(w$workdir), "batches", fixed = TRUE)
    sm <- lcqc_batch_summary(b)
    expect_identical(nrow(sm), 20L)
    expect_true(all(sm$auto_verdict == "pass"))
    rv <- ud$lcqc_batw$review_df()
    expect_identical(nrow(rv), 20L)
    # no row processed by hand yet; one that was (saved from the workbench, A3) is named in the Decision column
    hr <- ud$lcqc_batw$hand_rows()
    expect_true(is.data.frame(hr))
    expect_identical(nrow(hr), 0L)
    expect_false(any(grepl("Processed by hand", rv$Decision, fixed = TRUE)))
    k <- which(vapply(strsplit(sm$rows, ",\\s*"), function(r) "2" %in% r, TRUE))
    hr[1, ] <- list(2L, sm$serial[k], 1, 42, "A-000042")
    rv2 <- ud$lcqc_batw$review_df(hand = hr)
    expect_identical(rv2$Decision[k], "Processed by hand: A-000042")
    expect_identical(sum(grepl("Processed by hand", rv2$Decision, fixed = TRUE)), 1L)
    expect_match(rv$Trace[1], "<svg class=\"lcqc-batw-thumb\"", fixed = TRUE)
    expect_match(rv[["Automatic verdict"]][1], "data-verdict=\"pass\"", fixed = TRUE)
    expect_match(bw_html(output$`wiz-review_note`), "20 columns: 20 pass", fixed = TRUE)
    bw_ack_all(session, ud, e)
    session$setInputs(`wiz-langs` = c("en", "ru"), `wiz-save_req` = 1)
    r <- shiny::isolate(w$saved)
    expect_identical(r$status, "saved")
    expect_identical(r$number, "B-000001")
    expect_identical(shiny::isolate(w$step), 6L)
    pass <- sm$serial[sm$auto_verdict %in% "pass"]
    expect_gt(length(pass), 0)
    rq <- r$requests
    expect_setequal(rq$serial[!is.na(rq$number)], pass)
    expect_true(all(grepl("^CC-", stats::na.omit(rq$number))))
    expect_match(bw_html(output$`wiz-body`), "Certificate requests", fixed = TRUE)
    x <- lcqc_db_batch(db, r$batch_id)
    expect_identical(x$run$analyst, "A. Analyst")
    expect_identical(nrow(x$requests), length(pass))
    expect_identical(unique(x$requests$langs), "en,ru")
    # the working folder is gone once saved; the batch is listed on the page
    expect_false(dir.exists(shiny::isolate(w$workdir)))
    session$setInputs(`wiz-show_batch` = 1)
    expect_identical(ud$lcqc_db_nav()$kind, "batch")
    expect_match(bw_html(output$detail), "B-000001", fixed = TRUE)
  })
})

test_that("plan: a serial conflict chosen with a reason, an unknown serial registered inline, exclude / include and role; Next blocked until settled", {
  s <- bw_setup(3)
  e <- s$e
  db <- s$db
  fx <- s$fx
  d <- p3_testmix_folder(c("TM-0001", "TM-0002", "TM-0099"))
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    ud$lcqc_db_actions$batch_wizard(product = fx$product)
    w <- ud$lcqc_batw$w
    expect_identical(shiny::isolate(w$version), as.character(fx$version))
    session$setInputs(`wiz-folder` = d, `wiz-version` = as.character(fx$version), `wiz-next1` = 1)
    # pasted serials that disagree with the file names: a conflict on rows 1 and 2
    session$setInputs(`wiz-paste_serials` = paste(c("TM-0002", "TM-0001", "TM-0099"), collapse = bw_nl), `wiz-paste_go` = 1)
    pl <- shiny::isolate(w$plan)
    expect_true("serial_conflict" %in% unlist(pl$flags[1]))
    expect_identical(pl$mark[1:2], c("unknown", "unknown"))
    expect_true("serial_unknown" %in% unlist(pl$flags[3]))
    # Next is blocked (disabled with the reason; pressing it anyway is refused)
    expect_match(bw_html(output$`wiz-footer`), "disabled", fixed = TRUE)
    session$setInputs(`wiz-next2` = 1)
    expect_identical(shiny::isolate(w$step), 2L)
    # choose the serial of row 1: without a reason refused, with a reason taken
    session$setInputs(`wiz-plan_table_rows_selected` = 1, `wiz-p_serial` = 1)
    expect_identical(shiny::isolate(w$edit)$kind, "serial")
    expect_match(bw_html(output$`wiz-edit`), "lcqc-batw-edit", fixed = TRUE)
    n0 <- length(alerts())
    session$setInputs(`wiz-e_serial` = "TM-0001", `wiz-e_reason` = "", `wiz-edit_ok` = 1)
    expect_gt(length(alerts()), n0)
    expect_false(identical(shiny::isolate(w$plan)$serial_source[1], "chosen"))
    session$setInputs(`wiz-e_reason` = "label on the vial is right", `wiz-edit_ok` = 2)
    pl <- shiny::isolate(w$plan)
    expect_identical(pl$serial[1], "TM-0001")
    expect_identical(pl$serial_source[1], "chosen")
    expect_identical(pl$acks[[1]]$serial_conflict, "label on the vial is right")
    expect_null(shiny::isolate(w$edit))
    session$setInputs(`wiz-plan_table_rows_selected` = 2, `wiz-p_serial` = 2)
    session$setInputs(`wiz-e_serial` = "TM-0002", `wiz-e_reason` = "label on the vial is right", `wiz-edit_ok` = 3)
    # register the unknown column inline (product and lot of the batch), then it resolves
    session$setInputs(`wiz-plan_table_rows_selected` = 3, `wiz-p_register` = 1)
    session$setInputs(`wiz-e_serial` = "TM-0099", `wiz-e_product` = as.character(fx$product),
                      `wiz-e_lot` = as.character(fx$lot), `wiz-edit_ok` = 4)
    expect_identical(lcqc_db_column(db, "TM-0099")$column$serial, "TM-0099")
    pl <- shiny::isolate(w$plan)
    expect_identical(pl$mark, rep("ok", 3))
    # exclude row 3 with a reason, then include it again; a row made a blank and back
    session$setInputs(`wiz-plan_table_rows_selected` = 3, `wiz-p_exclude` = 1)
    session$setInputs(`wiz-e_reason` = "vial cracked", `wiz-edit_ok` = 5)
    expect_identical(shiny::isolate(w$plan)$state[3], "excluded")
    session$setInputs(`wiz-p_include` = 1)
    expect_identical(shiny::isolate(w$plan)$state[3], "ok")
    session$setInputs(`wiz-p_role` = 1)
    expect_identical(shiny::isolate(w$plan)$role[3], "blank")
    session$setInputs(`wiz-p_role` = 2)
    expect_identical(shiny::isolate(w$plan)$role[3], "test")
    # settled: Next goes on; Back returns to the plan
    expect_false(grepl("disabled", bw_html(output$`wiz-footer`), fixed = TRUE))
    session$setInputs(`wiz-next2` = 2)
    expect_identical(shiny::isolate(w$step), 3L)
    session$setInputs(`wiz-back` = 1)
    expect_identical(shiny::isolate(w$step), 2L)
  })
})

test_that("5 replicate injections: one group; override with a reason, exclude an injection; report before and after saving; detail by search", {
  s <- bw_setup(3)
  e <- s$e
  db <- s$db
  fx <- s$fx
  d <- withr::local_tempdir()
  for (i in 1:5) fake_testmix("TM-0001", shift = 0.001 * i, file = file.path(d, sprintf("TM-0001_inj%d.csv", i)))
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    w <- bw_run(session, ud, d, fx$version, run_values = paste(rep("150", 5), collapse = bw_nl), product = fx$product)
    pl <- shiny::isolate(w$plan)
    expect_identical(pl$serial, rep("TM-0001", 5))
    expect_identical(pl$injection_no, 1:5)
    expect_identical(shiny::isolate(w$step), 5L)
    sm <- lcqc_batch_summary(shiny::isolate(w$batch))
    expect_identical(nrow(sm), 1L)
    expect_identical(sm$injections, 5L)
    # override: refused without a reason, kept with one; Clear decisions takes it back
    session$setInputs(`wiz-review_table_rows_selected` = 1, `wiz-r_override` = 1)
    expect_identical(shiny::isolate(w$edit)$kind, "override")
    n0 <- length(alerts())
    session$setInputs(`wiz-e_reason` = "", `wiz-edit_ok` = 1)
    expect_gt(length(alerts()), n0)
    expect_length(shiny::isolate(w$decisions), 0)
    session$setInputs(`wiz-e_reason` = "peak shape looked wrong", `wiz-edit_ok` = 2)
    dec <- shiny::isolate(w$decisions)
    expect_identical(dec[[1]][c("serial", "verdict", "reason")], list(serial = "TM-0001", verdict = "fail", reason = "peak shape looked wrong"))
    expect_match(ud$lcqc_batw$review_df()$Decision, "Fail set by hand", fixed = TRUE)
    session$setInputs(`wiz-r_clear` = 1)
    expect_length(shiny::isolate(w$decisions), 0)
    # exclude the 5th injection with a reason (kept beside the working folder for a resumed save)
    session$setInputs(`wiz-r_exclude` = 1)
    session$setInputs(`wiz-e_rows` = "5", `wiz-e_reason` = "air bubble", `wiz-edit_ok` = 3)
    expect_identical(shiny::isolate(w$decisions)[[1]][c("seq", "exclude", "reason")], list(seq = 5L, exclude = TRUE, reason = "air bubble"))
    expect_true(file.exists(e$db_batw_review_path(shiny::isolate(w$workdir))))
    bw_ack_all(session, ud, e)
    # the batch report before saving ("not saved")
    f <- output$`wiz-report_dl`
    expect_true(file.exists(f))
    expect_identical(readBin(f, "raw", 4), charToRaw("%PDF"))
    session$setInputs(`wiz-save` = 1)
    r <- shiny::isolate(w$saved)
    expect_identical(r$status, "saved")
    expect_false(file.exists(e$db_batw_review_path(shiny::isolate(w$workdir))))
    x <- lcqc_db_batch(db, r$batch_id)
    expect_identical(nrow(x$groups), 1L)
    expect_identical(x$groups$n, 4L)
    expect_identical(x$items$state, c(rep("saved", 4), "excluded"))
    expect_identical(x$items$reason[5], "air bubble")
    expect_identical(nrow(x$requests), 0L)
    # the report after saving, and the detail opened like a search hit (kind batch, id = batch_id)
    f2 <- output$`wiz-report_dl`
    expect_identical(readBin(f2, "raw", 4), charToRaw("%PDF"))
    db_navigate <- e$db_navigate
    db_navigate("batches", kind = "batch", id = r$batch_id, session = session)
    session$flushReact()
    det <- bw_html(output$detail)
    expect_match(det, r$number, fixed = TRUE)
    expect_match(det, x$groups$g_number, fixed = TRUE)
    expect_match(det, "air bubble", fixed = TRUE)
    f3 <- output$report_dl
    expect_identical(readBin(f3, "raw", 4), charToRaw("%PDF"))
  })
})

test_that("stop and resume: a stopped run resumes from the unsaved list without running done items again; a stopped save resumes without writing twice; abandon needs a reason", {
  s <- bw_setup(5)
  e <- s$e
  db <- s$db
  fx <- s$fx
  root <- e$db_batw_root()
  def <- lcqc_db_method_definition(db, fx$version)
  d1 <- p3_testmix_folder(c("TM-0001", "TM-0002", "TM-0003"))
  wd1 <- file.path(root, "run-stop")
  p1 <- lcqc_batch_plan(d1, run_values = rep(150, 3), db = db, version = fx$version)
  b1 <- lcqc_batch_run(p1, def, wd1, progress = function(done, total, seq, name) if (done == 1) lcqc_job_cancel(wd1))
  expect_identical(b1$status, "stopped")
  uid1 <- b1$items$analysis_uid[1]
  # a second batch whose save stops after its first column (to abandon)
  d2 <- p3_testmix_folder(c("TM-0004", "TM-0005"), shift = c(0.004, 0.005))
  wd2 <- file.path(root, "save-stop")
  b2 <- lcqc_batch_run(lcqc_batch_plan(d2, run_values = rep(150, 2), db = db, version = fx$version), def, wd2)
  s2 <- lcqc_db_batch_save(db, wd2, progress = function(done, total, serial) if (done == 1) lcqc_job_cancel(wd2))
  expect_identical(s2$status, "saving")
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    w <- ud$lcqc_batw$w
    fo <- bw_html(output$folders)
    expect_match(fo, "run-stop", fixed = TRUE)
    expect_match(fo, "save-stop", fixed = TRUE)
    f <- shiny::isolate(e$db_batw_folders(root))
    i <- match("run-stop", f$name)
    expect_identical(f$status[i], "stopped")
    session$setInputs(folder_act = paste0("open:", i))
    expect_identical(ud$lcqc_db_modal, "batch_wizard")
    expect_identical(shiny::isolate(w$step), 4L)
    expect_match(bw_html(output$`wiz-footer`), "wiz-resume", fixed = TRUE)
    session$setInputs(`wiz-resume` = 1)
    expect_identical(shiny::isolate(w$step), 5L)
    b <- shiny::isolate(w$batch)
    expect_identical(b$items$state, rep("done", 3))
    expect_identical(b$items$analysis_uid[1], uid1)
    # the save is stopped after its first column (STOP written once it started), then resumed from the page
    orig <- lcqc:::lcqc_db_batch_save
    stop_after_one <- function(db, batch, ...) orig(db, batch, ..., progress = function(done, total, serial) {
      if (done == 1) lcqc_job_cancel(batch)
    })
    testthat::with_mocked_bindings(session$setInputs(`wiz-save` = 1), lcqc_db_batch_save = stop_after_one,
                                   .package = "lcqc")
    expect_identical(shiny::isolate(w$saved)$status, "saving")
    expect_true(file.exists(e$db_batw_review_path(wd1)))
    bt <- lcqc_db_batches(db)
    bid <- bt$batch_id[bt$uid == b$uid]
    expect_identical(bt$status[bt$uid == b$uid], "saving")
    ud$lcqc_db_actions$batch_show(bid)
    session$flushReact()
    expect_match(bw_html(output$detail), "Resume save", fixed = TRUE)
    session$setInputs(resume = 1)
    x <- lcqc_db_batch(db, bid)
    expect_identical(x$run$status, "saved")
    expect_identical(sort(x$analyses$uid), sort(b$items$analysis_uid))
    expect_identical(sum(lcqc_db_analyses(db, current_only = FALSE)$batch_id %in% bid), 3L)
    # abandon the other saving batch: a reason is needed
    bid2 <- s2$batch_id
    ud$lcqc_db_actions$batch_show(bid2)
    session$flushReact()
    session$setInputs(abandon = 1)
    expect_identical(ud$lcqc_db_modal, "batch_abandon")
    n0 <- length(alerts())
    session$setInputs(reason = "", abandon_ok = 1)
    expect_gt(length(alerts()), n0)
    expect_identical(lcqc_db_batch(db, bid2)$run$status, "saving")
    session$setInputs(reason = "files belong to another lot", abandon_ok = 2)
    expect_identical(lcqc_db_batch(db, bid2)$run$status, "abandoned")
    expect_identical(lcqc_db_batch(db, bid2)$run$comment, "files belong to another lot")
    # unlock and discard on the unsaved list
    f <- shiny::isolate(e$db_batw_folders(root))
    i <- match("save-stop", f$name)
    session$setInputs(folder_act = paste0("unlock:", i))
    expect_match(alerts()[[length(alerts())]]$text, "lock", fixed = TRUE)
    session$setInputs(folder_act = paste0("discard:", i))
    expect_identical(ud$lcqc_db_modal, "batch_discard")
    session$setInputs(discard_ok = 1)
    expect_false(dir.exists(wd2))
  })
})

test_that("Try on files: a draft version in a temporary folder, never saved; job_show brings the wizard back and passes other kinds on", {
  s <- bw_setup(2)
  e <- s$e
  db <- s$db
  fx <- s$fx
  d <- p3_testmix_folder(c("TM-0001", "TM-0002"))
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    ud$lcqc_db_actions$batch_wizard(version = fx$draft, dry_run = TRUE)
    session$flushReact()
    w <- ud$lcqc_batw$w
    expect_true(shiny::isolate(w$dry))
    body <- bw_html(output$`wiz-body`)
    expect_match(body, "nothing is saved", fixed = TRUE)
    expect_match(body, "Version draft", fixed = TRUE)
    session$setInputs(`wiz-folder` = d, `wiz-version` = as.character(fx$draft), `wiz-next1` = 1)
    session$setInputs(`wiz-next2` = 1)
    session$setInputs(`wiz-run_values` = paste(c("150", "150"), collapse = bw_nl), `wiz-run` = 1)
    expect_identical(shiny::isolate(w$step), 5L)
    expect_identical(shiny::isolate(w$batch)$status, "done")
    expect_false(startsWith(shiny::isolate(w$workdir), e$db_batw_root()))
    expect_false(grepl("wiz-save", bw_html(output$`wiz-footer`), fixed = TRUE))
    session$setInputs(`wiz-save` = 1, `wiz-save_req` = 1)
    expect_identical(nrow(lcqc_db_batches(db)), 0L)
    expect_identical(shiny::isolate(e$db_bg_jobs(session))$batch_run$label, "Try on files")
    # the badge's job_show: our kinds show the wizard again, others go to the earlier action
    ud$lcqc_db_modal <- NULL
    ud$lcqc_db_actions$job_show("batch_run")
    expect_identical(ud$lcqc_db_modal, "batch_wizard")
    n0 <- length(alerts())
    ud$lcqc_db_actions$job_show("cert_approve")
    expect_identical(alerts()[[n0 + 1]]$text, "This action is not available yet.")
    # a run value refused before anything runs (wrong count)
    session$setInputs(`wiz-back` = 1)
    expect_identical(shiny::isolate(w$step), 3L)
    n0 <- length(alerts())
    session$setInputs(`wiz-run_values` = "150", `wiz-run` = 2)
    expect_gt(length(alerts()), n0)
    expect_identical(shiny::isolate(w$step), 3L)
  })
})

test_that("a 1.3.0-schema database: the page shows the upgrade note, and the wizard refuses with it", {
  e <- db_app_test_env()
  db_test_local()
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  dir <- file.path(withr::local_tempdir(), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  file.copy(src, file.path(dir, "lcqc.sqlite"))
  db1 <- tryCatch(lcqc_db_open(file.path(dir, "lcqc.sqlite")), error = function(e) NULL)
  skip_if(is.null(db1), "the 1.3.0 database does not open without an upgrade")
  expect_lt(as.integer(db1$schema), 2L)
  shiny::testServer(e$db_batches_server, args = p3_page_args(), {
    p3_open(e, session, db1, state = "upgrade")
    alerts <- db_test_alerts(session)
    ud <- session$userData
    expect_match(bw_html(output$ro_note), "LCQC 1.4.0", fixed = TRUE)
    expect_error(output$table)
    ud$lcqc_db_actions$batch_wizard()
    expect_null(ud$lcqc_db_modal)
    expect_match(alerts()[[1]]$text, "LCQC 1.4.0", fixed = TRUE)
  })
})

test_that("i18n and help: every text of the unit is a key with EN/RU/TR, zz_p3_batch.json keys in no other file; help in three languages", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- db_app_test_env()
  i18n_dir <- file.path(shiny_app_dir, "www", "i18n")
  mine <- jsonlite::read_json(file.path(i18n_dir, "zz_p3_batch.json"))$translation
  en <- vapply(mine, function(x) x$en, "")
  expect_false(anyDuplicated(en) > 0)
  n_pct <- function(s) lengths(regmatches(s, gregexpr("%[sd]", s)))
  for (x in mine) {
    expect_true(nzchar(x$ru %||% "") && nzchar(x$tr %||% ""), info = x$en)
    expect_identical(n_pct(x$ru), n_pct(x$en), info = x$en)
    expect_identical(n_pct(x$tr), n_pct(x$en), info = x$en)
  }
  others <- setdiff(list.files(i18n_dir, "[.]json$"), c("translation.json", "zz_p3_batch.json"))
  other_en <- unlist(lapply(others, function(f) vapply(jsonlite::read_json(file.path(i18n_dir, f))$translation,
                                                       function(x) as.character(x$en %||% ""), "")))
  expect_identical(intersect(en, other_en), character(0))
  code <- paste(unlist(lapply(c("utils/db_batch_wizard.R", "server_modules/db_batches_server.R"), function(f) {
    readLines(file.path(shiny_app_dir, f), warn = FALSE)
  })), collapse = " ")
  lits <- function(pattern) {
    m <- regmatches(code, gregexpr(pattern, code))[[1]]
    vapply(m, function(s) {
      q <- regmatches(s, gregexpr('"[^"]*"', s))[[1]]
      q <- q[length(q)]
      substr(q, 2, nchar(q) - 1)
    }, "", USE.NAMES = FALSE)
  }
  lit <- c(lits('(^|[^a-z_])(tr|trp)[(] *"[^"]*"'), lits('btn[(]"[^"]*", "[^"]*"'), lits(' a[(]"[a-z]+", i, "[^"]*"'),
           unlist(e$DB_BATW_ITEM_STATES), unlist(e$DB_BATW_REQUEST_PROBLEMS),
           "Files", "Serials and roles", "Run settings", "Progress", "Review")
  lit <- stringi::stri_unescape_unicode(unique(lit))
  expect_gt(length(lit), 100)
  expect_identical(setdiff(lit, c(en, other_en)), character(0))
  for (l in c("en", "ru", "tr")) {
    h <- readLines(file.path(shiny_app_dir, "help_mds", paste0("db_batch_help_", l, ".md")), encoding = "UTF-8", warn = FALSE)
    expect_gt(length(h), 10)
    expect_false(any(grepl("being written", h, fixed = TRUE)))
  }
})

test_that("LCQC 1.5.0: a batch on an instrument with extra-column values runs with them; one without runs without", {
  s <- bw_setup(2)
  e <- s$e
  db <- s$db
  fx <- s$fx
  ins1 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-EC", ec_volume_ul = 11, ec_variance_ul2 = 3.5, ec_flow_ml_min = 1))
  ins2 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-plain"))
  d <- p3_testmix_folder(c("TM-0001", "TM-0002"))
  #(the run's arguments, as the background job gets them)
  got <- list()
  e$db_bg_job <- function(kind, workdir, fun, args = list(), ...) { got[[length(got) + 1L]] <<- args; invisible(NULL) }
  for (ins in c(ins1, ins2)) {
    shiny::testServer(e$db_batches_server, args = p3_page_args(), {
      p3_open(e, session, db)
      ud <- session$userData
      ud$lcqc_db_actions$batch_wizard(version = fx$draft, dry_run = TRUE)
      session$flushReact()
      session$setInputs(`wiz-folder` = d, `wiz-version` = as.character(fx$draft), `wiz-next1` = 1)
      session$setInputs(`wiz-next2` = 1)
      session$setInputs(`wiz-instrument` = as.character(ins), `wiz-run_values` = paste(c("150", "150"), collapse = bw_nl), `wiz-run` = 1)
    })
  }
  expect_length(got, 2L)
  expect_identical(c(got[[1]]$method$conditions$ec_vol, got[[1]]$method$conditions$ec_var), c(11, 3.5))
  expect_null(got[[2]]$method$conditions$ec_var)
  expect_null(got[[2]]$method$conditions$ec_vol)
})
