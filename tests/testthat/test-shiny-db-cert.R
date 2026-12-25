#The certificate dialogs and the Approvals page (WP5 unit U-CERT; design/phase3_certificates_spec.md 5.5-5.7, 6.1,
#6.2, 6.7, 6.10): shiny::testServer only (no browser), the drawing mocked (p3_fake_renderer), background jobs at once
#(lcqc.bg_sync). 6.1 rows: "Approve them", "Reissue after a template correction" (reissue part), "Add a Russian copy",
#"Void a certificate", the bulk part of "Find columns that passed but have no certificate" and the verify part of "A
#customer sends a certificate".

html_of <- function(x) as.character(x$html %||% x)

cert_dialog_args <- function(lang = "en") {
  list(i18n = db_test_tr, sync = NULL, config = list(),
       main_input = shiny::reactiveValues(main_tabs = "db", selected_language = lang), main_session = NULL)
}

#A database with the Phase 3 fixture (n columns, approved method version with specifications, approved default
#template, the test login a signatory) and passing tests of the first 'n_pass' columns.
cert_app_db <- function(n = 4, n_pass = 1, env = parent.frame()) {
  db <- local_test_db(env = env)
  x <- p3_app_fixture(db, n = n)
  for (i in seq_len(n_pass)) p3_saved_pass(db, sprintf("TM-%04d", i), x$version)
  list(db = db, x = x)
}

#Writes into an evaluation as another tool could (the evaluation is append-only in LCQC).
cert_set_eval <- function(db, eval_id, flags, flag_detail = NULL) {
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER IF EXISTS evaluation_no_update")
  DBI::dbExecute(con, "UPDATE evaluation SET flags = ?, flag_detail = ? WHERE eval_id = ?",
                 params = list(flags, flag_detail %||% NA_character_, eval_id))
  DBI::dbDisconnect(con)
}

cert_eval_of <- function(db, serial) {
  lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT a.eval_id FROM analysis a JOIN lc_column c ON
                                                       c.column_id = a.column_id WHERE c.serial = ?", params = list(serial))$eval_id[1])
}

# ---- Request ----------------------------------------------------------------------------------------------------------

test_that("Request dialog: the checks pass, Preview offers an unnumbered PDF, Request makes a pending request", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db()
  p3_fake_renderer()
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    expect_true(acts$cert_request("TM-0001"))
    session$flushReact()
    expect_identical(session$userData$lcqc_db_modal, "cert_request")
    h <- html_of(output$req_checks)
    expect_match(h, 'data-ok="1"', fixed = TRUE)
    expect_false(grepl('data-state="refuse"', h, fixed = TRUE))
    for (code in c("basis", "verdict", "flags", "template", "unique")) expect_match(h, sprintf('data-code="%s"', code), fixed = TRUE)
    st <- session$userData$lcqc_cert_state
    expect_identical(shiny::isolate(st$req$info$serial), "TM-0001")
    expect_match(shiny::isolate(st$req$info$template_label), "Compact column certificate v1", fixed = TRUE)
    expect_true("en" %in% shiny::isolate(st$req$info$allowed))
    #Preview: an unnumbered, watermarked rendition offered as a download
    session$setInputs(req_langs = "en", req_preview = 1)
    dl <- session$userData$lcqc_cert_download
    expect_true(file.exists(dl$path))
    expect_match(dl$name, "^preview_TM-0001")
    expect_true(isTRUE(p3_render_calls$last$preview))
    expect_null(p3_render_calls$last$payload$number)
    #Request
    session$setInputs(req_go = 1)
    expect_null(session$userData$lcqc_db_modal)
    rq <- lcqc_db_certificate_requests(f$db, status = "pending")
    expect_identical(rq$serial, "TM-0001")
    expect_identical(rq$langs, "en")
    a <- alerts()
    expect_identical(a[[length(a)]]$type, "success")
    expect_match(a[[length(a)]]$text, rq$number, fixed = TRUE)
    #a second request for the same column: the check refuses (already requested), the dialog shows it
    acts$cert_request("TM-0001")
    session$flushReact()
    expect_match(html_of(output$req_checks), 'data-code="already_requested"', fixed = TRUE)
    expect_match(html_of(output$req_checks), 'data-ok="0"', fixed = TRUE)
    #a column without a test: refused with its rules shown, nothing written
    acts$cert_request("TM-0003")
    session$flushReact()
    expect_match(html_of(output$req_checks), 'data-state="refuse"', fixed = TRUE)
    session$setInputs(req_go = 2)
    expect_identical(session$userData$lcqc_db_modal, "cert_request")
    expect_identical(nrow(lcqc_db_certificate_requests(f$db, status = "pending")), 1L)
  })
})

test_that("Request dialog: an unacknowledged flag needs a reason (pre-filled from a hand edit), a deviation when settings differ, a reason for a shipped column", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db(n = 4, n_pass = 2)
  p3_fake_renderer()
  local_ship_gate_off()
  #TM-0001: a blocking flag of hand peak edits with its detail (the automatic verdict without the edits)
  fd <- '{"peak_edit":{"automatic":{"verdict":"fail"},"by":["TESTDOM\\\\ana"],"edited_verdict":"pass","fail_to_pass":true,"n":1,"reasons":["merged a split peak"]}}'
  cert_set_eval(f$db, cert_eval_of(f$db, "TM-0001"), '["peak_edit"]', fd)
  #TM-0003: settings that differ from the method version
  s <- fake_settings()
  s$integ$method$selected <- if (identical(s$integ$method$selected, "pd")) "eg" else "pd"
  rec_testmix(f$db, "TM-0003", method_version = f$x$version, run_values = list(bp = 150), settings = s)
  #TM-0002: shipped (the ship gate is off for this test)
  lcqc_db_ship(f$db, "TM-0002", order_ref = "PO-77")
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    acts$cert_request("TM-0001")
    session$flushReact()
    expect_match(html_of(output$req_checks), 'data-code="unacknowledged"', fixed = TRUE)
    ex <- html_of(output$req_extra)
    expect_match(ex, "req_ack_1", fixed = TRUE)
    expect_match(ex, "merged a split peak", fixed = TRUE)
    expect_match(html_of(output$req_detail), "without the (hand|manual) edits: Fail")
    #acknowledged: the check passes, the box stays
    session$setInputs(req_ack_1 = "merged a split peak; checked by QC", req_check = 1)
    expect_match(html_of(output$req_checks), 'data-ok="1"', fixed = TRUE)
    expect_match(html_of(output$req_extra), "req_ack_1", fixed = TRUE)
    session$setInputs(req_go = 1)
    rq <- lcqc_db_certificate_requests(f$db, status = "pending", column = "TM-0001")
    expect_identical(rq$acks[[1]]$peak_edit, "merged a split peak; checked by QC")
    #a deviation: reference and reason fields appear; one alone is incomplete; both make it a warning
    acts$cert_request("TM-0003")
    session$flushReact()
    expect_match(html_of(output$req_checks), 'data-code="method_mismatch"', fixed = TRUE)
    expect_match(html_of(output$req_extra), "req_dev_ref", fixed = TRUE)
    session$setInputs(req_dev_ref = "DV-0042", req_check = 2)
    expect_match(html_of(output$req_checks), 'data-code="deviation_incomplete"', fixed = TRUE)
    session$setInputs(req_dev_reason = "new column oven", req_check = 3)
    h <- html_of(output$req_checks)
    expect_match(h, 'data-ok="1"', fixed = TRUE)
    expect_match(h, 'data-state="warn" data-code="method_mismatch"', fixed = TRUE)
    session$setInputs(req_go = 2)
    expect_identical(lcqc_db_certificate_requests(f$db, status = "pending", column = "TM-0003")$deviation_ref, "DV-0042")
    #a shipped column: a reason is needed
    acts$cert_request("TM-0002")
    session$flushReact()
    expect_match(html_of(output$req_checks), 'data-code="shipped_reason"', fixed = TRUE)
    expect_match(html_of(output$req_extra), "req_reason", fixed = TRUE)
    session$setInputs(req_go = 3)
    expect_identical(session$userData$lcqc_db_modal, "cert_request")
    session$setInputs(req_reason = "re-certified after return", req_go = 4)
    expect_null(session$userData$lcqc_db_modal)
    expect_identical(lcqc_db_certificate_requests(f$db, status = "pending", column = "TM-0002")$reason,
                     "re-certified after return")
  })
})

test_that("Bulk request: one row per column with its check; refused rows keep the reason; Request n", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db(n = 4, n_pass = 3)
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    ids <- unname(f$x$columns)
    acts$cert_bulk_request(ids)
    session$flushReact()
    expect_identical(session$userData$lcqc_db_modal, "cert_bulk_request")
    b <- shiny::isolate(session$userData$lcqc_cert_state$bulk)
    expect_identical(b$rows$serial, sprintf("TM-%04d", 1:4))
    expect_identical(b$rows$ok, c(TRUE, TRUE, TRUE, FALSE))
    expect_match(b$rows$why[4], lcqc_labels("en", "cert_rule")[["basis_missing"]] %||% "", fixed = TRUE)
    h <- html_of(output$bulk_body)
    expect_match(h, "3 of 4 columns can be requested now.", fixed = TRUE)
    session$setInputs(bulk_go = 1)
    b <- shiny::isolate(session$userData$lcqc_cert_state$bulk)
    expect_identical(sum(!is.na(b$results$number)), 3L)
    expect_match(html_of(output$bulk_body), "3 certificates requested; they wait for approval.", fixed = TRUE)
    expect_setequal(lcqc_db_certificate_requests(f$db)$serial, sprintf("TM-%04d", 1:3))
    #pressed again: nothing more
    session$setInputs(bulk_go = 2)
    expect_identical(nrow(lcqc_db_certificate_requests(f$db)), 3L)
  })
})

# ---- Approvals page ---------------------------------------------------------------------------------------------------

test_that("Approvals page: list with verdict, flags and age; badge for signatories; filters; buttons call the dialogs", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db(n = 3, n_pass = 3)
  for (s in c("TM-0001", "TM-0002")) lcqc_db_certificate_request(f$db, column = s)
  calls <- new.env()
  shiny::testServer(e$db_approvals_server, args = p3_page_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    rec <- function(name) { force(name); function(...) calls[[name]] <- list(...) }
    a <- session$userData$lcqc_db_actions
    for (k in c("cert_preview", "cert_approve", "cert_reject", "cert_withdraw")) a[[k]] <- rec(k)
    session$userData$lcqc_db_actions <- a
    session$flushReact()
    res <- session$getReturned()
    expect_identical(shiny::isolate(res$badge()), 2L)
    expect_match(html_of(output$count), 'data-count="2"', fixed = TRUE)
    expect_false(grepl('data-signatory="0"', html_of(output$count), fixed = TRUE))
    act <- html_of(output$actions)
    for (b in c("approve", "reject", "withdraw", "withdraw_again", "preview")) expect_match(act, sprintf('id="proxy1-%s"|id="%s"', b, b))
    tab <- e$db_approvals_table(shiny::isolate(pending()), function(x) x, "en")
    expect_identical(tab$`Serial number`, c("TM-0001", "TM-0002"))
    expect_identical(tab$`Automatic verdict`, rep("Pass", 2))
    #filters: product and lot as the requests have them; a batch number none of them has
    session$setInputs(f_product = "TM-150")
    expect_identical(nrow(shown()), 2L)
    session$setInputs(f_lot = "L-OTHER")
    expect_identical(nrow(shown()), 0L)
    session$setInputs(f_lot = "", f_batch = "b12")
    expect_identical(nrow(shown()), 0L)
    session$setInputs(f_batch = "")
    #buttons
    session$setInputs(list_rows_selected = c(1L, 2L), approve = 1)
    expect_identical(calls$cert_approve[[1]], shiny::isolate(pending())$request_id)
    session$setInputs(preview = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Select one request.", fixed = TRUE)
    session$setInputs(list_rows_selected = 2L, preview = 2, reject = 1, withdraw_again = 1)
    expect_identical(calls$cert_preview$request, shiny::isolate(pending())$request_id[2])
    expect_identical(calls$cert_reject[[1]], shiny::isolate(pending())$request_id[2])
    expect_identical(calls$cert_withdraw$again, TRUE)
    expect_identical(calls$cert_withdraw$column_id, shiny::isolate(pending())$column_id[2])
    #a request made on another computer appears with the database change counter
    lcqc_db_certificate_request(f$db, column = "TM-0003")
    e$db_rev_bump(session)
    session$flushReact()
    expect_identical(shiny::isolate(res$badge()), 3L)
  })
  #the batch filter: "B-000012", "b12" and "12" find a request whose tests the batch saved
  rq <- data.frame(request_id = 1:3, batch_numbers = c("B-000012", NA, "B-000003, B-000012"), lot_number = "L",
                   part_number = "P", stringsAsFactors = FALSE)
  for (b in c("B-000012", "b12", "12")) expect_identical(e$db_approvals_rows(rq, batch = b)$request_id, c(1L, 3L))
  expect_identical(e$db_approvals_rows(rq, batch = "B-3")$request_id, 3L)
})

test_that("Approvals page: a non-signatory sees the list read-only and withdraws only own requests; schema 1 shows the upgrade note", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db(n = 3, n_pass = 2)
  other <- f$db
  other$actor <- lcqc_db_actor(login = "TESTDOM\\ana", name = "Ana")
  lcqc_db_certificate_request(other, column = "TM-0001")
  lcqc_db_certificate_request(f$db, column = "TM-0002")
  calls <- new.env()
  shiny::testServer(e$db_approvals_server, args = p3_page_args(), {
    p3_open(e, session, other)
    alerts <- db_test_alerts(session)
    a <- session$userData$lcqc_db_actions
    a$cert_withdraw <- function(...) calls$wd <- list(...)
    session$userData$lcqc_db_actions <- a
    session$flushReact()
    expect_null(shiny::isolate(session$getReturned()$badge()))
    expect_match(html_of(output$count), 'data-signatory="0"', fixed = TRUE)
    act <- html_of(output$actions)
    expect_false(grepl("approve", act, fixed = TRUE))
    expect_false(grepl("reject", act, fixed = TRUE))
    #own request: withdraw; another's: refused here
    p <- shiny::isolate(pending())
    session$setInputs(list_rows_selected = which(p$serial == "TM-0002"), withdraw = 1)
    expect_null(calls$wd)
    expect_match(alerts()[[length(alerts())]]$text, "You can withdraw only your own requests.", fixed = TRUE)
    session$setInputs(list_rows_selected = which(p$serial == "TM-0001"), withdraw = 2)
    expect_identical(calls$wd[[1]], p$request_id[p$serial == "TM-0001"])
  })
  #a database without the 1.4.0 upgrade (schema 1): the upgrade note, no list, no badge; the dialogs refuse
  old <- f$db
  old$schema <- 1L
  shiny::testServer(e$db_approvals_server, args = p3_page_args(), {
    p3_open(e, session, old, state = "upgrade")
    session$flushReact()
    expect_match(html_of(output$note), "need the database upgrade of LCQC 1.4.0", fixed = TRUE)
    expect_null(shiny::isolate(session$getReturned()$badge()))
    expect_null(shiny::isolate(pending()))
    expect_false(any(grepl("approve|withdraw", html_of(output$actions))))
  })
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, old, state = "upgrade")
    alerts <- db_test_alerts(session)
    expect_false(session$userData$lcqc_db_actions$cert_request("TM-0001"))
    expect_false(session$userData$lcqc_db_actions$cert_approve(1))
    expect_match(alerts()[[1]]$text, "need the database upgrade of LCQC 1.4.0", fixed = TRUE)
    expect_null(session$userData$lcqc_db_modal)
  })
})

# ---- Approve, reject, withdraw ------------------------------------------------------------------------------------------

test_that("Approve 20 in the background job: per-request cards, results, zip of the renditions; four-eyes", {
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  f <- cert_app_db(n = 21, n_pass = 21)
  p3_fake_renderer()
  ids <- vapply(sprintf("TM-%04d", 1:20), function(s) lcqc_db_certificate_request(f$db, column = s)$request_id, numeric(1))
  #a request with an acknowledged flag of hand peak edits and a deviation shows them in its card
  fd <- '{"peak_edit":{"automatic":{"verdict":"fail"},"by":["TESTDOM\\\\ana"],"fail_to_pass":true,"n":1,"reasons":["merged"]}}'
  cert_set_eval(f$db, cert_eval_of(f$db, "TM-0021"), '["peak_edit"]', fd)
  q21 <- lcqc_db_certificate_request(f$db, column = "TM-0021", acks = list(peak_edit = "split peak merged, checked"))
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    expect_true(acts$cert_approve(c(ids, q21$request_id)))
    expect_identical(session$userData$lcqc_db_modal, "cert_approve")
    ap <- shiny::isolate(session$userData$lcqc_cert_state$ap)
    expect_identical(length(ap$ids), 21L)
    rq <- ap$rows
    card <- as.character(e$db_cert_request_card(rq[rq$request_id == q21$request_id, , drop = FALSE], NULL, function(x) x, "en"))
    expect_match(card, 'data-flag="peak_edit"', fixed = TRUE)
    expect_match(card, "Acknowledged:[[:space:]]+split peak merged, checked")
    expect_match(card, "without the (hand|manual) edits: Fail")
    expect_match(card, 'data-self="1"', fixed = TRUE)
    specs <- lcqc_db_spec_results(f$db, rq$analysis_numbers[1])
    specs$a_number <- sprintf("A-%06d", as.integer(specs$analysis_id))
    card1 <- as.character(e$db_cert_request_card(rq[1, , drop = FALSE], specs, function(x) x, "en"))
    expect_match(card1, "Specification results", fixed = TRUE)
    session$setInputs(ap_note = "batch released", ap_go = 1)
    res <- session$userData$lcqc_cert_approve_result
    expect_identical(nrow(res), 21L)
    expect_true(all(res$ok))
    expect_identical(session$userData$lcqc_db_modal, "cert_approve_result")
    expect_identical(p3_render_calls$n, 21L)
    expect_identical(nrow(lcqc_db_certificates(f$db, status = "issued")), 21L)
    #job_show of the finished job shows the results again; the zip holds the renditions and index.csv
    session$userData$lcqc_db_modal <- NULL
    acts$job_show("cert_approve")
    expect_identical(session$userData$lcqc_db_modal, "cert_approve_result")
    z <- tempfile(fileext = ".zip")
    e$db_cert_zip(f$db, res$document_id, z)
    zl <- utils::unzip(z, list = TRUE)$Name
    expect_identical(length(zl), 22L)
    expect_true("index.csv" %in% zl)
    expect_true(all(grepl("^TM-150_TM-00", setdiff(zl, "index.csv"))))
  })
  #four-eyes on: the requester cannot approve (refused, stays pending); off: approved and recorded as self-approval
  f2 <- cert_app_db(n = 2, n_pass = 2)
  p3_fake_renderer()
  lcqc_db_cert_settings(f2$db, list(four_eyes = TRUE), reason = "second person")
  r1 <- lcqc_db_certificate_request(f2$db, column = "TM-0001")
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f2$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    acts$cert_approve(r1$request_id)
    rq <- shiny::isolate(session$userData$lcqc_cert_state$ap)$rows
    expect_true(rq$four_eyes_block)
    expect_match(as.character(e$db_cert_request_card(rq, NULL, function(x) x, "en")), 'data-four-eyes="block"', fixed = TRUE)
    session$setInputs(ap_go = 1)
    res <- session$userData$lcqc_cert_approve_result
    expect_false(res$ok)
    expect_identical(res$code, "four_eyes")
    expect_identical(lcqc_db_certificate_requests(f2$db)$status, "pending")
    lcqc_db_cert_settings(f2$db, list(four_eyes = FALSE), reason = "one person lab")
    acts$cert_approve(r1$request_id)
    session$setInputs(ap_go = 2)
    expect_true(session$userData$lcqc_cert_approve_result$ok)
    expect_true(lcqc_db_certificates(f2$db, column = "TM-0001")$self_approved)
  })
  #a login that is not a signatory cannot open the approval
  other <- f2$db
  other$actor <- lcqc_db_actor(login = "TESTDOM\\ana", name = "Ana")
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, other)
    alerts <- db_test_alerts(session)
    expect_false(session$userData$lcqc_db_actions$cert_approve(1))
    expect_match(alerts()[[1]]$text, "Only active signatories approve certificates.", fixed = TRUE)
  })
})

test_that("Reject and withdraw need a reason; withdraw and request again opens the Request dialog", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db(n = 2, n_pass = 2)
  r1 <- lcqc_db_certificate_request(f$db, column = "TM-0001")
  r2 <- lcqc_db_certificate_request(f$db, column = "TM-0002")
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    acts$cert_reject(r1$request_id)
    expect_identical(session$userData$lcqc_db_modal, "cert_reject")
    session$setInputs(rj_go = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Give a reason.", fixed = TRUE)
    session$setInputs(rj_reason = "wrong lot on the label", rj_go = 2)
    expect_null(session$userData$lcqc_db_modal)
    expect_identical(lcqc_db_certificate_requests(f$db, status = NULL, column = "TM-0001")$status, "rejected")
    acts$cert_withdraw(r2$request_id, column_id = "TM-0002", again = TRUE)
    expect_identical(session$userData$lcqc_db_modal, "cert_withdraw")
    session$setInputs(wd_reason = "template changed", wd_again = TRUE, wd_go = 1)
    st <- lcqc_db_certificate_requests(f$db, status = NULL, column = "TM-0002")$status
    expect_identical(st, "withdrawn")
    expect_identical(session$userData$lcqc_db_modal, "cert_request")
    session$flushReact()
    expect_match(html_of(output$req_checks), 'data-ok="1"', fixed = TRUE)
  })
})

# ---- Reissue, add language, download, void, verify ---------------------------------------------------------------------

test_that("Reissue (same number, revision + 1, the old one superseded), add a Russian copy, download, void a shipped column", {
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  f <- cert_app_db(n = 2, n_pass = 2)
  p3_fake_renderer()
  local_ship_gate_off()
  q <- lcqc_db_certificate_request(f$db, column = "TM-0001")
  d1 <- lcqc_db_certificate_approve(f$db, q$request_id)$document_id
  q2 <- lcqc_db_certificate_request(f$db, column = "TM-0002")
  d2 <- lcqc_db_certificate_approve(f$db, q2$request_id)$document_id
  lcqc_db_ship(f$db, "TM-0002", order_ref = "PO-9")
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    #add a Russian copy (the compact template allows en, ru, tr, en+ru, en+tr)
    acts$cert_add_language(d1)
    expect_identical(session$userData$lcqc_db_modal, "cert_add_language")
    session$setInputs(al_lang = "ru", al_go = 1)
    expect_null(session$userData$lcqc_db_modal)
    expect_setequal(lcqc_db_certificate(f$db, d1)$files$lang, c("en", "ru"))
    #a second time Russian is no longer offered
    acts$cert_add_language(d1)
    expect_false("ru" %in% setdiff(shiny::isolate(session$userData$lcqc_cert_state$al$cert$allowed),
                                   shiny::isolate(session$userData$lcqc_cert_state$al$cert$langs)))
    session$userData$lcqc_db_modal <- NULL
    #download a rendition
    acts$cert_download(d1, lang = "ru")
    dl <- session$userData$lcqc_cert_download
    expect_true(file.exists(dl$path))
    expect_identical(dl$name, paste0(q$number, "_r0_ru.pdf"))
    #reissue: the guide line, a reason, then approval makes revision 1 and supersedes revision 0
    acts$cert_reissue(d1)
    expect_identical(session$userData$lcqc_db_modal, "cert_reissue")
    session$setInputs(ri_langs = c("en", "ru"), ri_go = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Give a reason.", fixed = TRUE)
    session$setInputs(ri_reason = "template corrected", ri_go = 2)
    expect_null(session$userData$lcqc_db_modal)
    rq <- lcqc_db_certificate_requests(f$db, status = "pending")
    expect_identical(rq$revision, 1L)
    expect_identical(rq$number, q$number)
    acts$cert_approve(rq$request_id)
    session$setInputs(ap_go = 1)
    ce <- lcqc_db_certificates(f$db, column = "TM-0001")
    expect_identical(ce$status, c("superseded", "issued"))
    expect_identical(ce$revision, c(0L, 1L))
    #void of a shipped column: its shipments and "customer notified"
    acts$cert_void(d2)
    expect_identical(session$userData$lcqc_db_modal, "cert_void")
    expect_identical(shiny::isolate(session$userData$lcqc_cert_state$vo)$shipments$order_ref, "PO-9")
    session$setInputs(vo_notified = "2026-12-24 by e-mail", vo_reason = "wrong column labelled", vo_go = 1)
    expect_null(session$userData$lcqc_db_modal)
    expect_identical(lcqc_db_certificates(f$db, column = "TM-0002")$status, "void")
    ev <- lcqc_db_certificate(f$db, d2)$events
    det <- ev$detail[ev$action == "void"]
    expect_match(det, "2026-12-24 by e-mail", fixed = TRUE)
    expect_match(det, "PO-9", fixed = TRUE)
    #a void certificate: no reissue, void or language
    acts$cert_reissue(d2)
    expect_match(alerts()[[length(alerts())]]$text, "Only an issued certificate", fixed = TRUE)
  })
})

test_that("Verify a certificate PDF: genuine, re-saved, not issued here; by verification code", {
  e <- db_app_test_env()
  db_test_local()
  f <- cert_app_db(n = 1, n_pass = 1)
  p3_fake_renderer()
  q <- lcqc_db_certificate_request(f$db, column = "TM-0001")
  ap <- lcqc_db_certificate_approve(f$db, q$request_id)
  genuine <- lcqc_db_certificate_file(f$db, ap$document_id)
  resaved <- file.path(withr::local_tempdir(), paste0(q$number, "_signed.pdf"))
  file.copy(genuine, resaved)
  cat("% stamped\n", file = resaved, append = TRUE)
  foreign <- tempfile(fileext = ".pdf")
  grDevices::pdf(foreign)
  plot(1)
  grDevices::dev.off()
  up <- function(p) data.frame(name = basename(p), size = file.size(p), type = "application/pdf", datapath = p)
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    acts <- session$userData$lcqc_db_actions
    acts$cert_verify_file()
    expect_identical(session$userData$lcqc_db_modal, "cert_verify")
    session$setInputs(vf_go = 1)
    expect_match(alerts()[[1]]$text, "Choose a PDF file", fixed = TRUE)
    session$setInputs(vf_file = up(genuine), vf_go = 2)
    h <- html_of(output$vf_result)
    expect_match(h, 'data-result="genuine"', fixed = TRUE)
    expect_match(h, paste0("Genuine: ", q$number, " rev. 0 (English)"), fixed = TRUE)
    session$setInputs(vf_file = up(resaved), vf_go = 3)
    expect_match(html_of(output$vf_result), 'data-result="not_issued_copy"', fixed = TRUE)
    session$setInputs(vf_file = up(foreign), vf_go = 4)
    expect_match(html_of(output$vf_result), 'data-result="unknown"', fixed = TRUE)
    session$setInputs(vf_file = NULL, vf_text = tolower(ap$verify_code), vf_go = 5)
    expect_match(html_of(output$vf_result), paste0("Certificate ", q$number, " rev. 0"), fixed = TRUE)
  })
  #in Russian: the package's words
  shiny::testServer(e$db_cert_dialogs_server, args = cert_dialog_args("ru"), {
    p3_open(e, session, f$db)
    session$rootScope()$setInputs(selected_language = "ru")
    session$userData$lcqc_db_actions$cert_verify_file()
    session$setInputs(vf_text = q$number, vf_go = 1)
    expect_match(html_of(output$vf_result), substr(lcqc_labels("ru", "cert_verify")[["found"]], 1, 8), fixed = TRUE)
  })
})

test_that("the dialogs' words are in zz_p3_cert.json (or another file), with Russian and Turkish texts", {
  e <- db_app_test_env()
  dir <- file.path(shiny_app_dir, "www", "i18n")
  mine <- jsonlite::read_json(file.path(dir, "zz_p3_cert.json"))$translation
  en <- vapply(mine, `[[`, "", "en")
  expect_false(anyDuplicated(en) > 0)
  for (t in mine) {
    expect_true(nzchar(t$ru) && nzchar(t$tr), info = t$en)
    #placeholders kept in the translations
    for (ph in regmatches(t$en, gregexpr("[{][a-z]+[}]", t$en))[[1]]) {
      expect_true(grepl(ph, t$ru, fixed = TRUE) && grepl(ph, t$tr, fixed = TRUE), info = t$en)
    }
  }
  all_en <- unlist(lapply(list.files(dir, "[.]json$", full.names = TRUE), function(f) {
    x <- tryCatch(jsonlite::read_json(f)$translation, error = function(e) NULL)
    vapply(x, function(t) t$en %||% "", "")
  }))
  files <- file.path(shiny_app_dir, c("ui_modules/db_cert_ui.R", "server_modules/db_cert_server.R",
                                      "ui_modules/db_approvals_ui.R", "server_modules/db_approvals_server.R"))
  lits <- unlist(lapply(files, function(f) {
    s <- paste(readLines(f, warn = FALSE), collapse = "\n")
    m <- regmatches(s, gregexpr('\\btrs?\\("([^"]*)"\\)', s))[[1]]
    sub('^trs?\\("', "", sub('"\\)$', "", m))
  }))
  expect_true(length(lits) > 50)
  expect_identical(setdiff(c(lits, e$DB_CERT_GUIDE), all_en), character(0))
  #the help files of the certificates exist in the three languages
  for (l in c("en", "ru", "tr")) {
    h <- file.path(shiny_app_dir, "help_mds", paste0("db_cert_help_", l, ".md"))
    expect_true(file.exists(h))
    expect_gt(length(readLines(h, warn = FALSE, encoding = "UTF-8")), 20)
  }
})

test_that("flag lines on a request card: the label first, then the detail; the blocking exclusion lists its peaks", {
  #(wave-2 gate: the label of peak_edit was lost, and peaks_excluded_unclaimed showed no detail at all)
  e <- db_app_test_env()
  fd <- jsonlite::fromJSON(paste0(
    '{"peak_edit":{"automatic":{"verdict":"fail"},"by":["ana"],"edited_verdict":"pass","fail_to_pass":true,"n":1,',
    '"counts":{"merged":1},"reasons":["merged"]},',
    '"peaks_excluded":{"n":1,"peaks":[{"area_pct":0.8,"blocking":true,"claimed":false,"peak_no":7,"rt":7.25}],',
    '"unassigned_max_pct":0.5}}'), simplifyVector = FALSE)
  pe <- e$db_cert_flag_lines("peak_edit", fd, "en")
  expect_identical(pe[1], e$db_flag_text("peak_edit", "en"))
  expect_identical(pe[2], "Peaks edited by hand: 1 (merged 1)")
  expect_true("Verdict without the manual edits: Fail" %in% pe)
  un <- e$db_cert_flag_lines("peaks_excluded_unclaimed", fd, "en")
  expect_identical(un[1], e$db_flag_text("peaks_excluded_unclaimed", "en"))
  expect_match(un[2], "Excluded peaks in no method window above the limit for unassigned peaks (0.5 %): 1", fixed = TRUE)
  expect_match(un[3], "^Peak 7 ")
  #a flag without detail, and no detail at all: the label alone
  expect_identical(e$db_cert_flag_lines("bp_missing", fd, "en"), e$db_flag_text("bp_missing", "en"))
  expect_identical(e$db_cert_flag_lines("peak_edit", NULL, "en"), e$db_flag_text("peak_edit", "en"))
  #Russian lines
  ru <- e$db_cert_flag_lines("peak_edit", fd, "ru")
  expect_identical(ru[1], e$db_flag_text("peak_edit", "ru"))
  expect_gt(length(ru), 2L)
})
