#The 1.4.0 rows of design/phase3_certificates_spec.md 6.1 end to end over the real modules (WP5 wave 4, unit U-SCEN):
#one shiny::testServer session runs the Save to database dialog at the root and the whole Database tab (db_server():
#every page and the shared certificate dialogs), so that a click on one page goes through the actions of another unit
#as in the app. The single-file path runs the tabs 1-8 of the app through the app harness (helper-app-harness.R) with
#the database's link and arming. No browser; the certificate drawing is mocked (p3_fake_renderer) and background jobs
#run at once (lcqc.bg_sync). The unit tests of each piece are in test-shiny-db-*.R; these check that the pieces meet.
#Also: no database (the app behaves as 1.3.0 and Run all steps works) and a database of LCQC 1.3.0 (the real fixture
#fixtures/db/db-1.3.0.sqlite: the upgrade prompt, the Phase 3 pages show the upgrade note, nothing else changes).

sc_html <- function(x) paste(as.character(x$html %||% x), collapse = " ")
sc_q <- function(x) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- x)); o }))

#The app's database code with the fields of tabs 8/9 kept in e$fields (the Save dialog reads them there)
sc_env <- function(env = parent.frame()) {
  e <- db_app_test_env(env)
  e$fields <- new.env()
  e$db_link_get <- function(session, id) e$fields[[id]]
  e$db_link_update <- function(session, id, value) {
    e$fields[[id]] <- value
    invisible(NULL)
  }
  e
}

#The test app: the Save dialog at the root (its snapshot is cur$snap) and the Database tab as module "db"
sc_app <- function(e, cur) {
  function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr, sync = create_mock_sync())
    e$db_save_server("db_save", create_mock_sync(), list(), input, session, i18n = db_test_tr,
                     snapshot_fun = function() cur$snap)
    e$db_server("db", sync = create_mock_sync(), config = list(), main_input = input, main_session = session,
                i18n = db_test_tr)
  }
}

#Opens the Database tab on a page (as the pill does)
sc_page <- function(session, page) {
  session$setInputs(main_tabs = "db", selected_language = "en", `db-page` = page)
  session$flushReact()
}

#A button press of an input id (its value goes up by one)
sc_click <- function(session, id) {
  n <- (session$userData$sc_btn[[id]] %||% 0L) + 1L
  session$userData$sc_btn[[id]] <- n
  do.call(session$setInputs, stats::setNames(list(n), id))
}
sc_set <- function(session, id, value) do.call(session$setInputs, stats::setNames(list(value), id))

#The Save dialog for the column 'serial' (a new file in the link: nothing saved or opened from the database yet)
sc_save_open <- function(session, serial) {
  ud <- session$userData
  ud$lcqc_db_link$saved <- NULL
  ud$lcqc_db_link$origin <- NULL
  ud$lcqc_db_link$serial <- serial
  sc_click(session, "db_save_button")
}

#The analysis of a chromatogram file as the app saves it (format 1), processed by the engine against 'def'
sc_snap <- function(def, path, bp = 150) {
  run <- lcqc_process(path, fake_settings(), method = def, conditions = if (!is.null(bp)) list(bp = bp) else list())
  content <- lcqc:::.lcqc_run_content(run)
  content$settings <- fake_settings()
  content$results_bundle <- lcqc_results_bundle_legacy(content)
  header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.4.0", r_version = R.version.string,
                 saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC",
                 files = list(list(name = run$file$name, md5 = run$file$md5)),
                 steps_done = c("infile", "baseline", "peak_detection", "integration", "symmetry", "metrics"))
  list(header = header, content = content)
}

sc_alert_texts <- function(alerts) vapply(alerts(), function(a) paste(a$title, a$text), "")

#Approves the pending requests listed on the Approvals page (all, or the rows 'rows') through the approval dialog
sc_approve_listed <- function(session, rows = NULL) {
  sc_page(session, "approvals")
  n <- nrow(shiny::isolate(lcqc_db_certificate_requests(session$userData$lcqc_db(), status = "pending")))
  sc_set(session, "db-approvals-list_rows_selected", rows %||% seq_len(n))
  sc_click(session, "db-approvals-approve")
  testthat::expect_identical(session$userData$lcqc_db_modal, "cert_approve")
  sc_click(session, "db-cert_dialogs-ap_go")
  session$userData$lcqc_cert_approve_result
}

# ---- one column, one file -----------------------------------------------------------------------------------------------

test_that("6.1 one column, one file: Apply arms the method, Run all steps fills the peaks, Save requests the certificate; ship refused until approved", {
  skip_on_cran()
  skip_if_no_db()
  skip_if_not_installed("shinyhelper")
  skip_if_not_installed("plotly")
  e <- sc_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  p3_fake_renderer()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 2)
  v <- pe_version(db, fx$fm)
  cid <- fx$columns[["TM-0001"]]
  f <- fake_testmix("TM-0001")
  steps <- c("detect", "integ", "psym", "tplate", "res", "pv", "retf", "sepf")
  cap <- new.env()
  tr0 <- list(t = function(x, ...) x)
  #the database, the link and the arming in the harness session (the writes of the link go to the browser's echo)
  with_db <- function(input, output, session, sync, he) {
    cap$session <- session
    he$db_link_update <- function(session, id, value) {
      if (identical(unname(he$LCQC_DB_LINK_FIELDS[id]), "num")) value <- suppressWarnings(as.numeric(value))
      if (is.null(value) || (length(value) == 1L && is.na(value) && !is.numeric(value))) value <- ""
      he$queue[[length(he$queue) + 1L]] <- list(id = id, value = value)
      invisible(NULL)
    }
    session$userData$lcqc_db_alert_hook <- function(title, text, type) cap$alerts <- c(cap$alerts, text)
    he$db_app_init(session, i18n = tr0, sync = sync)
    session$userData$lcqc_db(db)
    he$db_state_set(session, "ok", path = db$path, source = "user", reason = db$readonly_reason, db_uid = db$uid)
    he$db_link_server(input, output, session, sync, tr0)
  }
  #the chip: the column linked, then Apply (the version's settings, conditions and arming)
  apply_version <- function(session, input, sync, he) {
    he$db_link_set(session, cid, how = "card")
    cap$applied <- session$userData$lcqc_db_actions$apply_method(v)
  }
  r <- sc_q(app_harness_run(f, app_harness_settings(f), steps = steps, run_all = TRUE, before_run_all = apply_version,
                            extra_files = c("utils/db_app.R", "utils/db_io.R", "utils/db_prefs.R", "utils/db_p3.R",
                                            "utils/db_pages.R", "utils/db_link.R", "utils/db_flag_detail.R",
                                            "utils/db_jobs.R"),
                            extra_server = with_db))
  expect_true(isTRUE(cap$applied), info = paste(cap$alerts, collapse = "; "))
  link <- cap$session$userData$lcqc_db_link
  armed <- shiny::isolate(link$armed)
  expect_equal(armed$version_id, v)
  idn <- shiny::isolate(link$ident)
  expect_identical(idn$n_named, 4L)
  expect_length(idn$missing, 0L)
  #Run all steps waited for the fields and went through every step
  expect_false(isTRUE(shiny::isolate(link$fill_pending)))
  expect_identical(r$run_all$done_steps, c("baseline", "smooth", steps))
  expect_null(r$run_all$failed_step)
  #the fields the arming filled: tab 8's dead-time peak = the void marker (uracil) found
  ura <- idn$ident$peak_no[match("uracil", armed$peaks$name)]
  expect_equal(as.numeric(shiny::isolate(cap$session$input[["performance-tplate_t0_peak_index"]])), as.numeric(ura))
  expect_false(is.na(r$digest))
  #Save to database (the app's own analysis of the harness): specifications shown, PASS preselected, request ticked
  cur <- new.env()
  cur$snap <- list(header = r$header, content = r$content)
  shiny::testServer(sc_app(e, cur), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    sc_save_open(session, "TM-0001")
    session$setInputs(`db_save-bp` = 150)
    res <- sc_html(output$`db_save-results`)
    expect_match(res, "data-verdict=\"pass\"", fixed = TRUE)
    expect_match(sc_html(output$`db_save-request`), "data-ok=\"true\"", fixed = TRUE)
    sc_click(session, "db_save-save")
    last <- ud$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(sc_alert_texts(alerts), collapse = "; "))
    expect_identical(last$result$auto_verdict, "pass")
    expect_match(last$request$number, "^CC-")
    #the column card: the pending request; Ship refused (no issued certificate yet)
    sc_page(session, "columns")
    sc_set(session, "db-columns-tile", cid)
    expect_identical(ud$lcqc_db_modal, "column_card")
    card <- sc_html(output$`db-columns-card`)
    expect_match(card, last$request$number, fixed = TRUE)
    expect_match(card, "Pending requests", fixed = TRUE)
    sc_click(session, "db-columns-card_ship")
    session$setInputs(`db-columns-ship_order` = "PO-1", `db-columns-ship_on` = Sys.Date())
    expect_match(sc_html(output$`db-columns-ship_preview`), "No issued certificate", fixed = TRUE)
    expect_match(sc_html(output$`db-columns-ship_go_ui`), "Ship 0 columns", fixed = TRUE)
    #the approver approves on the Approvals page; the column ships
    ap <- sc_approve_listed(session)
    expect_true(all(ap$ok))
    ce <- lcqc_db_certificates(db, column = "TM-0001")
    expect_identical(ce$status, "issued")
    expect_identical(ce$number, last$request$number)
    sc_page(session, "columns")
    sc_click(session, "db-columns-card_ship")
    session$setInputs(`db-columns-ship_order` = "PO-1", `db-columns-ship_on` = Sys.Date())
    expect_match(sc_html(output$`db-columns-ship_go_ui`), "Ship 1 columns", fixed = TRUE)
    sc_click(session, "db-columns-ship_go")
    expect_identical(lcqc_db_column(db, "TM-0001")$column$status, "shipped")
  })
})

# ---- a lot: batch, a row processed by hand, save and request, approve them --------------------------------------------------

test_that("6.1 lot L from the Lot page: batch, a row processed by hand in the workbench, save and request; Approvals by batch approves them; zip", {
  skip_on_cran()
  skip_if_no_db()
  e <- sc_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  p3_fake_renderer()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 3)
  #(a version the synthetic files pass: N (USP) >= 9000, as test-shiny-db-batch.R)
  v <- lcqc_db_method_version_new(db, fx$method, fake_settings(), change_note = "batch limits", copy_from = fx$version)
  d <- lcqc_db_method_definition(db, v)
  sp <- d$specs[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl",
                    "upper_incl", "decimals", "limit_rule", "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  sp$lower[sp$metric == "N_USP"] <- 9000
  lcqc_db_method_definition_save(db, v, specs = sp, row_version = d$version$row_version)
  lcqc_db_method_version_status(db, v, "approved")
  serials <- names(fx$columns)
  folder <- p3_testmix_folder(serials)
  cur <- new.env()
  shiny::testServer(sc_app(e, cur), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    #Lot page -> Test columns of this lot... -> the wizard of the Batches page with the lot's product version
    sc_page(session, "lots")
    e$db_navigate("lots", kind = "lot", id = fx$lot, label = "L-TM1", session = session)
    session$flushReact()
    expect_match(sc_html(output$`db-lots-detail`), "Test columns of this lot...", fixed = TRUE)
    sc_click(session, "db-lots-test_lot")
    expect_identical(ud$lcqc_db_modal, "batch_wizard")
    w <- ud$lcqc_batw$w
    expect_identical(shiny::isolate(w$version), as.character(v))
    session$setInputs(`db-batches-wiz-folder` = folder, `db-batches-wiz-version` = as.character(v))
    sc_click(session, "db-batches-wiz-next1")
    expect_identical(shiny::isolate(w$plan)$serial, serials)
    sc_click(session, "db-batches-wiz-next2")
    session$setInputs(`db-batches-wiz-run_values` = paste(rep("150", 3), collapse = "\n"),
                      `db-batches-wiz-analyst` = "A. Analyst")
    sc_click(session, "db-batches-wiz-run")
    expect_identical(shiny::isolate(w$step), 5L)
    sm <- lcqc_batch_summary(shiny::isolate(w$batch))
    expect_true(all(sm$auto_verdict == "pass"))
    #TM-0002 processed by hand in the workbench and saved there (its raw file of the batch; no request from the dialog)
    cur$snap <- sc_snap(lcqc_db_method_definition(db, v), file.path(folder, "TM-0002.csv"))
    sc_save_open(session, "TM-0002")
    session$setInputs(`db_save-request` = FALSE)
    sc_click(session, "db_save-save")
    hand <- ud$lcqc_db_last_saved
    expect_false(is.null(hand), info = paste(sc_alert_texts(alerts), collapse = "; "))
    a_hand <- sprintf("A-%06d", as.integer(hand$analysis_id))
    #back in the review: the row is named "Processed by hand"
    hr <- ud$lcqc_batw$hand_rows()
    expect_identical(nrow(hr), 1L)
    rv <- ud$lcqc_batw$review_df()
    k <- which(sm$serial == "TM-0002")
    expect_identical(rv$Decision[k], paste0("Processed by hand: ", a_hand))
    #Save and request certificates
    session$setInputs(`db-batches-wiz-langs` = "en")
    sc_click(session, "db-batches-wiz-save_req")
    s <- shiny::isolate(w$saved)
    expect_identical(s$status, "saved", info = paste(sc_alert_texts(alerts), collapse = "; "))
    b_no <- s$number
    #(the hand-processed column keeps its own analysis as the deciding one)
    col2 <- lcqc_db_column(db, "TM-0002")
    expect_true(hand$analysis_id %in% col2$analyses$analysis_id)
    pend <- lcqc_db_certificate_requests(db, status = "pending")
    expect_setequal(pend$serial, serials)
    #Approvals -> filter by the batch -> Approve all -> results; the renditions as a zip. (The hand-processed
    #column's request rests on its own analysis, not on one the batch saved: the batch filter leaves it out.)
    sc_page(session, "approvals")
    session$setInputs(`db-approvals-f_batch` = b_no)
    ap <- sc_approve_listed(session, rows = 1:2)
    expect_identical(nrow(ap), 2L)
    expect_true(all(ap$ok))
    for (s in c("TM-0001", "TM-0003")) expect_identical(lcqc_db_certificates(db, column = s)$status, "issued", info = s)
    expect_identical(NROW(lcqc_db_certificates(db, column = "TM-0002")), 0L)
    expect_identical(ud$lcqc_db_modal, "cert_approve_result")
    z <- tempfile(fileext = ".zip")
    e$db_cert_zip(db, ap$document_id, z)
    expect_true("index.csv" %in% utils::unzip(z, list = TRUE)$Name)
    session$setInputs(`db-approvals-f_batch` = "")
    ap2 <- sc_approve_listed(session, rows = 1L)
    expect_true(all(ap2$ok))
    expect_identical(nrow(lcqc_db_certificates(db, status = "issued")), 3L)
  })
})

# ---- 5 replicate injections, back pressure forgotten, passed columns without a certificate ---------------------------------

test_that("6.1 replicates, back pressure forgotten and passed without a certificate: group -> Request certificate dialog; amend -> chip -> Request certificates...", {
  skip_if_no_db()
  e <- sc_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  p3_fake_renderer()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 3)
  v <- fake_version_from(db, fx$fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                       upper = 1.0, decimals = 2L), cert = list(replicates = 5))
  t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
  a <- vapply(1:5, function(k) {
    as.numeric(rec_testmix(db, "TM-0001", method_version = v, shift = (k - 3) * 0.001,
                           injected_at = format(t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                           saved_at = t0 + k * 600, run_values = list(bp = 150))$analysis_id)
  }, 0)
  #TM-0002 tested without its back pressure (incomplete); TM-0003 passed
  a_bp <- as.numeric(rec_testmix(db, "TM-0002", method_version = fx$version)$analysis_id)
  p3_saved_pass(db, "TM-0003", fx$version)
  expect_identical(lcqc_db_get(db, "analysis", id = a_bp)$auto_verdict, "incomplete")
  cur <- new.env()
  shiny::testServer(sc_app(e, cur), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    sc_page(session, "analyses")
    session$setInputs(`db-analyses-text` = "", `db-analyses-current_only` = TRUE)
    session$elapse(500)
    #Analyses: the five injections -> Replicate statistics -> Save as group -> Request certificate (the real dialog)
    ud$lcqc_db_history_select(a)
    sc_click(session, "db-analyses-p3_stats")
    expect_identical(ud$lcqc_db_modal, "db_group")
    sc_click(session, "db-analyses-grp_save")
    g <- shiny::isolate(ud$lcqc_db_group_state$saved)
    expect_false(is.null(g), info = paste(sc_alert_texts(alerts), collapse = "; "))
    sc_click(session, "db-analyses-grp_request")
    expect_identical(ud$lcqc_db_modal, "cert_request")
    expect_match(sc_html(output$`db-cert_dialogs-req_checks`), "data-ok=\"1\"", fixed = TRUE)
    sc_click(session, "db-cert_dialogs-req_go")
    rq <- lcqc_db_certificate_requests(db, status = "pending")
    expect_identical(rq$serial, "TM-0001")
    g_uid <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT uid FROM replicate_group")$uid)
    expect_identical(jsonlite::fromJSON(rq$basis_json)$group, g_uid)
    #Back pressure forgotten: Amend run value -> pass
    ud$lcqc_db_history_select(a_bp)
    sc_click(session, "db-analyses-p3_amend")
    expect_identical(ud$lcqc_db_modal, "db_amend")
    session$setInputs(`db-analyses-am_bp` = 150, `db-analyses-am_reason` = "from the instrument logbook")
    sc_click(session, "db-analyses-am_go")
    expect_identical(lcqc_db_get(db, "analysis", id = a_bp)$verdict, "pass")
    #Columns: chip "Passed, no certificate" lists TM-0002 and TM-0003 -> Request certificates... -> Request 2
    sc_page(session, "columns")
    session$setInputs(`db-columns-f_cert` = "passed_none")
    sc_click(session, "db-columns-cert_bulk")
    expect_identical(ud$lcqc_db_modal, "cert_bulk_request")
    expect_match(sc_html(output$`db-cert_dialogs-bulk_body`), "2 of 2 columns can be requested now.", fixed = TRUE)
    sc_click(session, "db-cert_dialogs-bulk_go")
    rq <- lcqc_db_certificate_requests(db, status = "pending")
    expect_setequal(rq$serial, c("TM-0001", "TM-0002", "TM-0003"))
    ap <- sc_approve_listed(session)
    expect_true(all(ap$ok))
    expect_identical(nrow(lcqc_db_certificates(db, status = "issued")), 3L)
  })
})

# ---- the certificate's life: reissue after a template correction, a Russian copy, void, a customer's certificate ---------

test_that("6.1 column card: reissue after a template correction, add a Russian copy, void a shipped column; a customer's certificate by search and by Verify", {
  skip_if_no_db()
  e <- sc_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  p3_fake_renderer()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 2)
  for (s in c("TM-0001", "TM-0002")) p3_saved_pass(db, s, fx$version)
  d1 <- lcqc_db_certificate_approve(db, lcqc_db_certificate_request(db, column = "TM-0001")$request_id)$document_id
  d2 <- lcqc_db_certificate_approve(db, lcqc_db_certificate_request(db, column = "TM-0002")$request_id)$document_id
  lcqc_db_ship(db, "TM-0002", order_ref = "PO-9")
  n1 <- lcqc_db_certificates(db, column = "TM-0001")$number
  #the template corrected: a new version approved (the old one retires)
  t2 <- lcqc_db_template_save(db, list(layout = lcqc_template_layout("compact"), change_note = "address corrected"),
                              id = fx$tversion)
  lcqc_db_template_status(db, t2$tversion_id, "approved", confirm = "placeholder")
  cur <- new.env()
  shiny::testServer(sc_app(e, cur), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    sc_page(session, "columns")
    #column card -> certificate -> Reissue -> reason -> Request; the approver approves: revision 1 on the new template
    sc_set(session, "db-columns-tile", fx$columns[["TM-0001"]])
    expect_match(sc_html(output$`db-columns-card`), n1, fixed = TRUE)
    sc_set(session, "db-columns-cert_reissue", as.character(d1))
    expect_identical(ud$lcqc_db_modal, "cert_reissue")
    session$setInputs(`db-cert_dialogs-ri_langs` = "en", `db-cert_dialogs-ri_reason` = "template corrected")
    sc_click(session, "db-cert_dialogs-ri_go")
    rq <- lcqc_db_certificate_requests(db, status = "pending")
    expect_identical(rq$revision, 1L)
    expect_identical(rq$number, n1)
    expect_identical(rq$template_version, 2L)
    ap <- sc_approve_listed(session)
    expect_true(all(ap$ok))
    ce <- lcqc_db_certificates(db, column = "TM-0001")
    expect_identical(ce$status, c("superseded", "issued"))
    d1b <- ce$document_id[ce$status == "issued"]
    #Add language -> RU on the issued revision
    sc_page(session, "columns")
    sc_set(session, "db-columns-tile", fx$columns[["TM-0001"]] + 0)
    sc_set(session, "db-columns-cert_addlang", as.character(d1b))
    expect_identical(ud$lcqc_db_modal, "cert_add_language")
    session$setInputs(`db-cert_dialogs-al_lang` = "ru")
    sc_click(session, "db-cert_dialogs-al_go")
    expect_setequal(lcqc_db_certificate(db, d1b)$files$lang, c("en", "ru"))
    #Void the shipped column's certificate: reason and "customer notified"
    sc_page(session, "columns")
    sc_set(session, "db-columns-tile", fx$columns[["TM-0002"]])
    sc_set(session, "db-columns-cert_void", as.character(d2))
    expect_identical(ud$lcqc_db_modal, "cert_void")
    session$setInputs(`db-cert_dialogs-vo_notified` = "2026-12-24 by e-mail", `db-cert_dialogs-vo_reason` = "wrong column labelled")
    sc_click(session, "db-cert_dialogs-vo_go")
    expect_identical(lcqc_db_certificates(db, column = "TM-0002")$status, "void")
    #A customer sends a certificate: the number in the search box (both revisions are found: the issued one picked)
    #opens the column card ...
    e$db_modal_close(session)
    hits <- lcqc_db_search(db, n1)
    session$setInputs(`db-search_submit` = n1)
    if (nrow(hits) > 1L) {
      expect_match(sc_html(output$`db-search_hits`), n1, fixed = TRUE)
      i <- which(hits$id == d1b)
      expect_length(i, 1L)
      sc_set(session, "db-pick", if (length(i)) i[1] else 1L)
    }
    session$flushReact()
    expect_identical(ud$lcqc_db_modal, "column_card")
    expect_match(sc_html(output$`db-columns-card`), "lcqc-db-cert-hit", fixed = TRUE)
    #... or Trace -> Verify a certificate PDF: the issued Russian rendition is genuine
    pdf <- lcqc_db_certificate_file(db, d1b, lang = "ru")
    sc_page(session, "trace")
    sc_click(session, "db-trace-verify")
    expect_identical(ud$lcqc_db_modal, "cert_verify")
    session$setInputs(`db-cert_dialogs-vf_file` = data.frame(name = basename(pdf), size = file.size(pdf),
                                                             type = "application/pdf", datapath = pdf))
    sc_click(session, "db-cert_dialogs-vf_go")
    h <- sc_html(output$`db-cert_dialogs-vf_result`)
    expect_match(h, "data-result=\"genuine\"", fixed = TRUE)
    expect_match(h, n1, fixed = TRUE)
  })
})

# ---- small fixes where the units meet ------------------------------------------------------------------------------------

test_that("tab 9 Preview certificate with an analysis file's own method armed uses the product's approved version", {
  e <- sc_env()
  pv <- e$db_arm_preview_version
  expect_identical(pv(list(armed = list(version_id = 5), method = list(version_id = 7))), 5)
  #(Open in workbench arms the file's own method when the database has no version of it: version_id NA)
  expect_identical(pv(list(armed = list(version_id = NA_real_, from_file = TRUE), method = list(version_id = 7))), 7)
  expect_identical(pv(list(armed = list(version_id = NULL), method = list(version_id = 7))), 7)
  expect_identical(pv(list(armed = NULL, method = list(version_id = 7))), 7)
  expect_null(pv(list(armed = list(version_id = NA_real_), method = NULL)))
})

# ---- no database; a database of LCQC 1.3.0 -------------------------------------------------------------------------------

test_that("no database: the Database tab offers the setup, Phase 3 actions refuse, Save is hidden, and Run all steps works", {
  e <- sc_env()
  db_test_local()
  cur <- new.env()
  shiny::testServer(sc_app(e, cur), {
    e$db_state_set(session, "none", source = "user_none")
    alerts <- db_test_alerts(session)
    ud <- session$userData
    sc_page(session, "columns")
    expect_match(sc_html(output$`db-setup_card`), "LCQC is working without a database.", fixed = TRUE)
    expect_false(isTRUE(e$db_save_available(session)))
    expect_false(isTRUE(e$db_arm_preview_ok(session)))
    expect_false(isTRUE(ud$lcqc_db_actions$cert_request(1)))
    ud$lcqc_db_actions$batch_wizard()
    expect_null(ud$lcqc_db_modal)
  })
  skip_on_cran()
  skip_if_not_installed("shinyhelper")
  skip_if_not_installed("plotly")
  f <- fake_testmix("C-001")
  r <- sc_q(app_harness_run(f, app_harness_settings(f), steps = c("detect", "integ", "tplate"), run_all = TRUE))
  expect_identical(r$run_all$done_steps, c("baseline", "smooth", "detect", "integ", "tplate"))
  expect_false(is.na(r$digest))
  expect_false(r$db)
})

test_that("a database of LCQC 1.3.0 (the real fixture): the upgrade prompt; Phase 3 screens show the upgrade note; the rest works as in 1.3.0", {
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  e <- sc_env()
  db_test_local()
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  old <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  expect_identical(old$readonly_reason, "upgrade")
  expect_lt(as.integer(old$schema), 2L)
  col <- lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT column_id, serial FROM lc_column ORDER BY column_id LIMIT 1"))
  n_cols <- lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM lc_column")$n)
  cur <- new.env()
  shiny::testServer(sc_app(e, cur), {
    p3_open(e, session, old, state = "upgrade")
    alerts <- db_test_alerts(session)
    ud <- session$userData
    up <- "need the database upgrade of LCQC 1.4.0"
    #the prompt: the banner with the way to Settings, and Settings' Upgrade button
    sc_page(session, "columns")
    b <- sc_html(output$`db-banner`)
    expect_match(b, "Database upgrade needed", fixed = TRUE)
    expect_match(b, "db-go_settings", fixed = TRUE)
    sc_page(session, "settings")
    expect_match(sc_html(output$`db-settings-info`), "Upgrade the database", fixed = TRUE)
    #Phase 3 screens: the upgrade note, nothing to click
    sc_page(session, "batches")
    expect_match(sc_html(output$`db-batches-ro_note`), "LCQC 1.4.0", fixed = TRUE)
    sc_page(session, "approvals")
    expect_match(sc_html(output$`db-approvals-note`), up, fixed = TRUE)
    expect_false(grepl("approve", sc_html(output$`db-approvals-actions`), fixed = TRUE))
    for (act in c("cert_request", "cert_approve")) expect_false(isTRUE(ud$lcqc_db_actions[[act]](1)))
    ud$lcqc_db_actions$batch_wizard()
    expect_null(ud$lcqc_db_modal)
    sc_page(session, "trace")
    n0 <- length(alerts())
    sc_click(session, "db-trace-verify")
    expect_null(ud$lcqc_db_modal)
    expect_match(alerts()[[length(alerts())]]$text, up, fixed = TRUE)
    expect_gt(length(alerts()), n0)
    #nothing else changes: the columns listed, no Phase 3 toolbar or chips; a scanned serial opens the card
    sc_page(session, "columns")
    tb <- sc_html(output$`db-columns-toolbar`)
    expect_false(grepl("Test a batch...", tb, fixed = TRUE))
    expect_false(grepl("Request certificates...", tb, fixed = TRUE))
    expect_identical(sc_html(output$`db-columns-cert_chips`), "")
    session$setInputs(`db-search_submit` = col$serial)
    session$flushReact()
    expect_identical(ud$lcqc_db_modal, "column_card")
    card <- sc_html(output$`db-columns-card`)
    expect_match(card, col$serial, fixed = TRUE)
    expect_false(grepl("lcqc-db-card-certs", card, fixed = TRUE))
    expect_gt(n_cols, 0)
  })
})
