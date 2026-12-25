#Columns, Lots and Registers additions of Phase 3 (WP5 unit U-PAGESA; design/phase3_certificates_spec.md 5.9, 6.1,
#6.2): shiny::testServer only (no browser), the certificate drawing mocked (p3_fake_renderer). 6.1 rows: "Ship passed
#columns", "Find columns that passed but have no certificate" (chip + Request certificates...), the card parts of
#"Reissue after a template correction", "Add a Russian copy", "Void a certificate" and "A customer sends a
#certificate" (search -> card), and the Lot page start of "Test the 20 columns of lot L".

html_of <- function(x) as.character(x$html %||% x)

#Records every call of the C1 actions given (the dialogs themselves are tested in test-shiny-db-cert.R and
#test-shiny-db-batch.R).
cols_spy <- function(session, names) {
  calls <- new.env(parent = emptyenv())
  for (k in names) {
    local({
      kk <- k
      session$userData$lcqc_db_actions[[kk]] <- function(...) assign(kk, list(...), envir = calls)
    })
  }
  calls
}

#Five columns of the Phase 3 fixture: TM-0001 passed without certificate, TM-0002 passed with a pending request,
#TM-0003 issued, TM-0004 issued then its basis invalidated (to review), TM-0005 issued then voided.
cols_cert_db <- function(env = parent.frame()) {
  db <- local_test_db(env = env)
  x <- p3_app_fixture(db, n = 5)
  a <- lapply(sprintf("TM-%04d", 1:5), function(s) p3_saved_pass(db, s, x$version))
  q2 <- lcqc_db_certificate_request(db, column = "TM-0002")
  d <- lapply(c("TM-0003", "TM-0004", "TM-0005"), function(s) {
    lcqc_db_certificate_approve(db, lcqc_db_certificate_request(db, column = s)$request_id)$document_id
  })
  names(d) <- c("TM-0003", "TM-0004", "TM-0005")
  lcqc_db_invalidate(db, a[[4]]$analysis_id, reason = "wrong test mix")
  lcqc_db_certificate_void(db, d[["TM-0005"]], reason = "wrong column labelled")
  list(db = db, x = x, a = a, q2 = q2, d = d)
}

test_that("Columns: certificate chips filter; Test a batch and Request certificates call the actions with the columns", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  p3_fake_renderer()
  f <- cols_cert_db()
  ids <- f$x$columns
  shiny::testServer(e$db_columns_server, args = p3_page_args(), {
    p3_open(e, session, f$db)
    alerts <- db_test_alerts(session)
    calls <- cols_spy(session, c("batch_wizard", "cert_bulk_request"))
    tb <- html_of(output$toolbar)
    expect_match(tb, "Test a batch...", fixed = TRUE)
    expect_match(tb, "Request certificates...", fixed = TRUE)
    ch <- html_of(output$cert_chips)
    for (s in c("Passed, no certificate", "Pending approval", "Certificate to review", "One-off spec")) expect_match(ch, s, fixed = TRUE)
    #the table shows the certificate state and number
    session$setInputs(view = "table")
    expect_true("Certificate" %in% names(table_df()))
    expect_match(table_df()$Certificate[cols()$serial == "TM-0003"], "Certificate issued", fixed = TRUE)
    #chips
    session$setInputs(f_cert = "passed_none")
    expect_setequal(cols()$serial, c("TM-0001", "TM-0005"))
    session$setInputs(f_cert = "pending")
    expect_identical(cols()$serial, "TM-0002")
    session$setInputs(f_cert = "review")
    expect_identical(cols()$serial, "TM-0004")
    session$setInputs(f_cert = c("pending", "review"))
    expect_setequal(cols()$serial, c("TM-0002", "TM-0004"))
    session$setInputs(f_cert = character(0), f_oneoff = TRUE)
    expect_identical(nrow(cols()), 0L)
    session$setInputs(f_oneoff = FALSE)
    expect_identical(nrow(cols()), 5L)
    #Request certificates...: the listed columns that passed without a certificate, in the list's order
    session$setInputs(cert_bulk = 1)
    expect_setequal(calls$cert_bulk_request[[1]], unname(ids[c("TM-0001", "TM-0005")]))
    #with a chip that lists none of them: nothing is requested, a warning says why
    session$setInputs(f_cert = "pending")
    rm("cert_bulk_request", envir = calls)
    session$setInputs(cert_bulk = 2)
    expect_false(exists("cert_bulk_request", envir = calls, inherits = FALSE))
    expect_match(alerts()[[length(alerts())]]$text, "None of the listed columns passed without a certificate.", fixed = TRUE)
    #Test a batch...
    session$setInputs(batch = 1)
    expect_true(exists("batch_wizard", envir = calls, inherits = FALSE))
    expect_length(calls$batch_wizard, 0)
  })
})

test_that("column card: certificates (struck when void, banner when to review), pending requests, actions with ids", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  p3_fake_renderer()
  f <- cols_cert_db()
  ids <- f$x$columns
  shiny::testServer(e$db_columns_server, args = p3_page_args(), {
    p3_open(e, session, f$db)
    calls <- cols_spy(session, c("cert_download", "cert_add_language", "cert_reissue", "cert_void", "cert_withdraw",
                                 "cert_request"))
    #an issued certificate: number, revision, rendition, verification code; Add language, Reissue, Void
    session$setInputs(tile = ids[["TM-0003"]])
    expect_identical(session$userData$lcqc_db_modal, "column_card")
    h <- html_of(output$card)
    ce <- lcqc_db_column(f$db, "TM-0003")$certificates
    expect_match(h, ce$number, fixed = TRUE)
    expect_match(h, ce$verify_code, fixed = TRUE)
    expect_match(h, sprintf('data-document="%s" data-status="issued"', f$d[["TM-0003"]]), fixed = TRUE)
    for (a in c("cert_addlang", "cert_reissue", "cert_void", "cert_dl")) expect_match(h, paste0("-", a, '"'), fixed = TRUE)
    expect_false(grepl("lcqc-db-cert-review-banner", h, fixed = TRUE))
    expect_false(grepl("card_cert_request", h, fixed = TRUE))   #(already certified)
    session$setInputs(cert_dl = paste0(f$d[["TM-0003"]], "|en"))
    expect_equal(calls$cert_download[[1]], f$d[["TM-0003"]])
    expect_identical(calls$cert_download$lang, "en")
    session$setInputs(cert_addlang = as.character(f$d[["TM-0003"]]))
    expect_equal(calls$cert_add_language[[1]], f$d[["TM-0003"]])
    session$setInputs(cert_reissue = as.character(f$d[["TM-0003"]]))
    expect_equal(calls$cert_reissue[[1]], f$d[["TM-0003"]])
    session$setInputs(cert_void = as.character(f$d[["TM-0003"]]))
    expect_equal(calls$cert_void[[1]], f$d[["TM-0003"]])
    #to review: the red banner with the number, Reissue and Void there too
    session$setInputs(tile = ids[["TM-0004"]])
    h <- html_of(output$card)
    expect_match(h, "lcqc-db-cert-review-banner", fixed = TRUE)
    n4 <- lcqc_db_column(f$db, "TM-0004")$certificates$number
    expect_match(h, sprintf("Certificate %s no longer matches the record: reissue or void it.", n4), fixed = TRUE)
    #void: struck through, the reason as tooltip, no actions; the column can be requested again
    session$setInputs(tile = ids[["TM-0005"]])
    h <- html_of(output$card)
    expect_match(h, 'class="lcqc-db-struck"', fixed = TRUE)
    expect_match(h, 'title="wrong column labelled"', fixed = TRUE)
    expect_match(h, 'data-status="void"', fixed = TRUE)
    expect_false(grepl('-cert_void"', h, fixed = TRUE))
    expect_match(h, "card_cert_request", fixed = TRUE)
    #pending request: listed with Withdraw (the request id and the column)
    session$setInputs(tile = ids[["TM-0002"]])
    h <- html_of(output$card)
    expect_match(h, "Pending requests", fixed = TRUE)
    expect_match(h, f$q2$number, fixed = TRUE)
    session$setInputs(cert_withdraw = as.character(f$q2$request_id))
    expect_equal(calls$cert_withdraw[[1]], f$q2$request_id)
    expect_equal(calls$cert_withdraw$column_id, ids[["TM-0002"]])
    #passed without a certificate: Request certificate (the check allows it)
    session$setInputs(tile = ids[["TM-0001"]])
    h <- html_of(output$card)
    expect_match(h, "No certificates yet.", fixed = TRUE)
    expect_match(h, "card_cert_request", fixed = TRUE)
    session$setInputs(card_cert_request = 1)
    expect_equal(calls$cert_request[[1]], ids[["TM-0001"]])
    expect_true(is.function(calls$cert_request$on_done))
  })
})

test_that("column card: the hand-edited mark of an analysis and the One-off spec badge", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  x <- p3_app_fixture(db, n = 1)
  a <- p3_saved_pass(db, "TM-0001", x$version)
  #(the card reads n_peaks_edited and spec_source of lcqc_db_column(): given here as the package returns them for a
  #hand-edited analysis judged against a one-off specification)
  real <- lcqc::lcqc_db_column
  mode <- new.env()
  mode$edited <- FALSE
  testthat::local_mocked_bindings(lcqc_db_column = function(...) {
    cd <- real(...)
    if (mode$edited) {
      cd$analyses$n_peaks_edited <- 2
      cd$analyses$spec_source <- "one_off"
    }
    cd
  }, .package = "lcqc")
  shiny::testServer(e$db_columns_server, args = p3_page_args(), {
    p3_open(e, session, db)
    session$setInputs(tile = x$columns[["TM-0001"]])
    h <- html_of(output$card)
    pen <- intToUtf8(0x270e)
    expect_false(grepl(pen, h, fixed = TRUE))
    expect_false(grepl("lcqc-db-oneoff-mark", h, fixed = TRUE))
    mode$edited <- TRUE
    e$db_rev_bump(session)
    session$flushReact()
    h <- html_of(output$card)
    expect_match(h, paste(pen, "Edited (2)"), fixed = TRUE)
    expect_match(h, "lcqc-db-oneoff-mark", fixed = TRUE)
  })
})

test_that("Ship passed columns: refused without an issued certificate or when it is to review, with the reason", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  p3_fake_renderer()
  f <- cols_cert_db()
  #(the real gate first; then the other two reasons as the gate gives them: no approved template at all, and a
  #certificate to review on a column that still passes, as after a lot property change)
  real_gate <- lcqc:::.lcqc_ship_gate
  mode <- new.env()
  mode$fake <- FALSE
  testthat::local_mocked_bindings(.lcqc_ship_gate = function(con, column_id) {
    if (!mode$fake) return(real_gate(con, column_id))
    if (column_id == f$x$columns[["TM-0001"]]) "no_template" else structure("certificate_review", number = "CC-X")
  }, .package = "lcqc")
  shiny::testServer(e$db_columns_server, args = p3_page_args(), {
    p3_open(e, session, f$db)
    session$setInputs(ship = 1)
    session$setInputs(ship_order = "PO-77", ship_on = Sys.Date())
    for (s in c("TM-0001", "TM-0002", "TM-0003", "TM-0005")) session$setInputs(ship_scan_enter = s)
    pv <- html_of(output$ship_preview)
    expect_identical(lengths(regmatches(pv, gregexpr("No issued certificate", pv, fixed = TRUE))), 3L)
    expect_match(html_of(output$ship_go_ui), "Ship 1 columns", fixed = TRUE)
    session$setInputs(ship_go = 1)
    expect_identical(lcqc_db_column(f$db, "TM-0003")$column$status, "shipped")
    expect_identical(lcqc_db_column(f$db, "TM-0001")$column$status, "passed")
    expect_setequal(ship_list(), c("TM-0001", "TM-0002", "TM-0005"))
    mode$fake <- TRUE
    ship_list(c("TM-0001", "TM-0002"))
    session$flushReact()
    pv <- html_of(output$ship_preview)
    expect_match(pv, "No certificate template", fixed = TRUE)
    expect_match(pv, "Certificate to review", fixed = TRUE)
    expect_match(html_of(output$ship_go_ui), "Ship 0 columns", fixed = TRUE)
  })
})

test_that("A customer sends a certificate: the number or the verification code found by the search opens the card", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  p3_fake_renderer()
  f <- cols_cert_db()
  ids <- f$x$columns
  ce <- lcqc_db_column(f$db, "TM-0003")$certificates
  hits <- lcqc_db_search(f$db, ce$verify_code)
  expect_true("verify_code" %in% hits$kind)
  shiny::testServer(e$db_columns_server, args = p3_page_args(), {
    p3_open(e, session, f$db)
    e$db_navigate("columns", kind = "certificate", id = f$d[["TM-0003"]], label = ce$number, session = session)
    session$flushReact()
    expect_identical(session$userData$lcqc_db_modal, "column_card")
    expect_equal(card_id(), ids[["TM-0003"]])
    expect_match(html_of(output$card), "lcqc-db-cert-hit", fixed = TRUE)
    #the verification code as typed (no id): found by the code
    e$db_modal_close(session)
    card_id(NULL)
    e$db_navigate("columns", kind = "verify_code", id = NULL, label = ce$verify_code, session = session)
    session$flushReact()
    expect_equal(card_id(), ids[["TM-0003"]])
    #the hit row of the search (id = document_id)
    h <- hits[hits$kind == "verify_code", , drop = FALSE]
    card_id(NULL)
    e$db_navigate("columns", kind = h$kind[1], id = h$id[1], label = h$label[1], session = session)
    session$flushReact()
    expect_equal(card_id(), ids[["TM-0003"]])
    #opening the card from a tile: no row marked
    session$setInputs(tile = ids[["TM-0003"]] + 0)
    expect_false(grepl("lcqc-db-cert-hit", html_of(output$card), fixed = TRUE))
  })
})

test_that("Lots: Test columns of this lot... opens the batch wizard with the lot", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  x <- p3_app_fixture(db, n = 2)
  shiny::testServer(e$db_lots_server, args = p3_page_args(), {
    p3_open(e, session, db)
    calls <- cols_spy(session, "batch_wizard")
    e$db_navigate("lots", kind = "lot", id = x$lot, label = "L-TM1", session = session)
    session$flushReact()
    expect_match(html_of(output$detail), "Test columns of this lot...", fixed = TRUE)
    session$setInputs(test_lot = 1)
    expect_equal(calls$batch_wizard$lot, x$lot)
  })
})

test_that("Registers: an instrument's qualification (qualified until, reference) is saved and shown", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  shiny::testServer(e$db_registers_server, args = p3_page_args(), {
    p3_open(e, session, db)
    session$setInputs(i_new = 1)
    expect_identical(session$userData$lcqc_db_modal, "instrument_new")
    session$setInputs(if_name = "HPLC-1", if_model = "Nexera", if_sn = "", if_loc = "", if_match = "", if_notes = "",
                      if_qual_until = as.Date("2027-06-30"), if_qual_ref = "OQ-2026-14", if_save = 1)
    i <- lcqc_db_list(db, "instrument")
    expect_identical(i$qualified_until, "2027-06-30")
    expect_identical(i$qualification_ref, "OQ-2026-14")
    #edit: the stored values come back; a past date is kept and marked expired in the list
    session$setInputs(i_table_rows_selected = 1)
    session$setInputs(i_edit = 1)
    expect_identical(session$userData$lcqc_db_instr_edit$qualification_ref, "OQ-2026-14")
    session$setInputs(if_qual_until = as.Date("2020-01-31"), if_qual_ref = "OQ-2019-02", if_save = 2)
    i <- lcqc_db_list(db, "instrument")
    expect_identical(i$qualified_until, "2020-01-31")
    expect_identical(i$qualification_ref, "OQ-2019-02")
  })
})

test_that("a database without the 1.4.0 upgrade: no Phase 3 buttons, chips or certificate section", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  x <- p3_app_fixture(db, n = 1)
  db1 <- db
  db1$schema <- 1L
  shiny::testServer(e$db_columns_server, args = p3_page_args(), {
    p3_open(e, session, db1, state = "upgrade")
    tb <- html_of(output$toolbar)
    expect_false(grepl("Test a batch...", tb, fixed = TRUE))
    expect_false(grepl("Request certificates...", tb, fixed = TRUE))
    expect_false(nzchar(paste(html_of(output$cert_chips), collapse = "")))
    session$setInputs(tile = x$columns[["TM-0001"]])
    expect_false(grepl("lcqc-db-card-certs", html_of(output$card), fixed = TRUE))
  })
  shiny::testServer(e$db_lots_server, args = p3_page_args(), {
    p3_open(e, session, db1, state = "upgrade")
    e$db_navigate("lots", kind = "lot", id = x$lot, label = "L-TM1", session = session)
    session$flushReact()
    expect_false(grepl("Test columns of this lot...", html_of(output$detail), fixed = TRUE))
  })
})

test_that("i18n: zz_p3_pages_cols.json has EN/RU/TR and no English key of another file", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  dir <- file.path(shiny_app_dir, "www", "i18n")
  mine <- jsonlite::read_json(file.path(dir, "zz_p3_pages_cols.json"))$translation
  en <- vapply(mine, function(x) x$en, "")
  for (x in mine) for (l in c("ru", "tr")) expect_true(nzchar(x[[l]] %||% ""), info = paste(x$en, l))
  expect_false(anyDuplicated(en) > 0)
  others <- setdiff(list.files(dir, "[.]json$"), c("translation.json", "zz_p3_pages_cols.json"))
  other_en <- unlist(lapply(others, function(f) {
    vapply(jsonlite::read_json(file.path(dir, f))$translation, function(x) as.character(x$en %||% "")[1], "")
  }))
  expect_length(intersect(en, other_en), 0)
})
