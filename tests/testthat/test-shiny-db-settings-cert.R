#Database > Settings, the Certificates card and the batch preferences of this computer (WP5 unit U-TPL;
#design/phase3_certificates_spec.md 5.4, 6.11): number formats with the next number, refused formats, the company time
#zone, "always a second person" and "instrument qualification required" with a reason, the default template, the
#signatory register (add, edit, retire, reactivate with reasons), lapsed and open numbers (Lapse), the batch working
#folder and workers, and a 1.3.0 database. shiny::testServer only (no browser).

html_of <- function(x) as.character(x$html %||% x)
setc_last_alert <- function(alerts) {
  a <- alerts()
  if (length(a)) a[[length(a)]]$text else ""
}

test_that("Certificates card: formats with the next number, refused formats, time zone, switches and default template with a reason", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 1)
  t2 <- lcqc_db_template_save(db, list(name = "Second template", layout = lcqc_template_layout("detailed")))
  lcqc_db_template_status(db, t2$tversion_id, "approved", confirm = "placeholder")
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    h <- html_of(output$cert)
    expect_match(h, "Certificates", fixed = TRUE)
    expect_match(h, "CC-{YYYY}-{#####}", fixed = TRUE)
    expect_match(h, "Always a second person", fixed = TRUE)
    expect_match(h, "Instrument qualification required", fixed = TRUE)
    expect_false(grepl("forbid", h, ignore.case = TRUE))
    expect_match(h, "Compact column certificate", fixed = TRUE)
    #the next number, live, under a typed format; an invalid format shows why
    session$setInputs(cs_format_column = "QC-{YY}-{####}", cs_format_lot = "LC-{YYYY}-{####}")
    nx <- lcqc_db_cert_next_number(db, "column_certificate", format = "QC-{YY}-{####}")$number
    expect_match(html_of(output$cs_next_column), nx, fixed = TRUE)
    session$setInputs(cs_format_column = "QC-{YY}-{##")
    expect_match(html_of(output$cs_next_column), "lcqc-db-err", fixed = TRUE)
    #nothing changed yet (the invalid format is still typed): a format change needs a valid format, saved with a reason
    session$setInputs(cs_format_column = "QC-{YY}-{####}", cs_tz = "UTC", cs_four_eyes = FALSE, cs_require_qualification = FALSE,
                      cs_default_template = as.character(fx$template))
    session$setInputs(cs_save = 1)
    expect_identical(session$userData$lcqc_db_modal, "cert_settings")
    session$setInputs(cs_reason = "", cs_save_ok = 1)
    expect_match(setc_last_alert(alerts), "Give a reason.", fixed = TRUE)
    session$setInputs(cs_reason = "new numbering", cs_save_ok = 2)
    expect_null(session$userData$lcqc_db_modal)
    expect_identical(lcqc_db_cert_settings(db)$format_column, "QC-{YY}-{####}")
    #the same format for both kinds is refused, with the reason
    session$setInputs(cs_format_lot = "QC-{YY}-{####}", cs_save = 2)
    session$setInputs(cs_reason = "try", cs_save_ok = 3)
    expect_match(setc_last_alert(alerts), "certificate number", fixed = TRUE)
    expect_identical(lcqc_db_cert_settings(db)$format_lot, "LC-{YYYY}-{####}")
    #time zone, the two switches and the default template
    session$setInputs(cs_format_lot = "LC-{YYYY}-{####}", cs_tz = "Europe/Istanbul", cs_four_eyes = TRUE,
                      cs_require_qualification = TRUE, cs_default_template = as.character(t2$template_id), cs_save = 3)
    session$setInputs(cs_reason = "quality manual rev. 4", cs_save_ok = 4)
    s <- lcqc_db_cert_settings(db)
    expect_identical(s$company_tz, "Europe/Istanbul")
    expect_true(s$four_eyes)
    expect_true(s$require_qualification)
    expect_identical(s$default_template, "Second template")
    ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT reason FROM event WHERE entity = 'database' ORDER BY event_id DESC LIMIT 1"))
    expect_identical(ev$reason, "quality manual rev. 4")
    #nothing changed: no prompt
    session$flushReact()
    session$setInputs(cs_save = 4)
    expect_match(session$userData$lcqc_db_last_note, "Nothing to save", fixed = TRUE)
  })
})

test_that("signatory register: add, edit, retire and reactivate, each with a reason", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    expect_match(html_of(output$sg_list), "No signatories yet", fixed = TRUE)
    session$setInputs(sg_add = 1)
    expect_identical(session$userData$lcqc_db_modal, "signatory")
    session$setInputs(sg_login = "TESTDOM\\qa1", sg_name = "A. Approver", sg_title_en = "QC Manager",
                      sg_title_ru = "", sg_title_tr = "Kalite Kontrol M\u00fcd\u00fcr\u00fc", sg_reason = "", sg_save = 1)
    expect_match(setc_last_alert(alerts), "Give a reason.", fixed = TRUE)
    session$setInputs(sg_reason = "new QC manager", sg_save = 2)
    s <- lcqc_db_signatories(db)
    expect_identical(s$login, "TESTDOM\\qa1")
    expect_identical(s$title_tr, "Kalite Kontrol M\u00fcd\u00fcr\u00fc")
    expect_match(html_of(output$sg_list), "A. Approver", fixed = TRUE)
    #edit
    session$setInputs(sg_edit = "TESTDOM\\qa1")
    expect_identical(session$userData$lcqc_db_modal, "signatory")
    session$setInputs(sg_name = "A. B. Approver", sg_reason = "name corrected", sg_save = 3)
    expect_identical(lcqc_db_signatories(db)$display_name, "A. B. Approver")
    #retire, then reactivate
    session$setInputs(sg_retire = "TESTDOM\\qa1")
    expect_identical(session$userData$lcqc_db_modal, "signatory_status")
    session$setInputs(sg_status_reason = "left the company", sg_status_ok = 1)
    expect_identical(lcqc_db_signatories(db, status = NULL)$status, "retired")
    expect_match(html_of(output$sg_list), "Reactivate", fixed = TRUE)
    session$setInputs(sg_reactivate = "TESTDOM\\qa1")
    session$setInputs(sg_status_reason = "back", sg_status_ok = 2)
    expect_identical(lcqc_db_signatories(db)$status, "active")
    ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT action, reason FROM event WHERE entity = 'signatory' ORDER BY event_id"))
    expect_identical(ev$reason, c("new QC manager", "name corrected", "left the company", "back"))
  })
})

test_that("certificate numbers: the lapsed ones with their reasons; an open reserved number can be lapsed", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 1)
  p3_saved_pass(db, "TM-0001", fx$version)
  q <- lcqc_db_certificate_request(db, "TM-0001")
  lcqc_db_certificate_withdraw(db, q$request_id, reason = "wrong basis")
  #a number left reserved without a request (as another tool could leave it)
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO cert_number (kind, period, seq, number, reserved_at, reserved_by) VALUES (?, ?, ?, ?, ?, ?)",
                   params = list("column_certificate", "1999", 1L, "CC-1999-00001", ctx$at, ctx$login))
  })
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    h <- html_of(output$ln_list)
    expect_match(h, q$number, fixed = TRUE)
    expect_match(h, "wrong basis", fixed = TRUE)
    expect_match(h, "CC-1999-00001", fixed = TRUE)
    expect_match(h, "Lapse...", fixed = TRUE)
    session$setInputs(ln_lapse = list(kind = "column_certificate", number = "CC-1999-00001"))
    expect_identical(session$userData$lcqc_db_modal, "lapse_number")
    session$setInputs(ln_reason = "", ln_lapse_ok = 1)
    expect_match(setc_last_alert(alerts), "Give a reason.", fixed = TRUE)
    session$setInputs(ln_reason = "left by a test tool", ln_lapse_ok = 2)
    n <- lcqc_db_cert_numbers(db, status = "lapsed")
    expect_true("CC-1999-00001" %in% n$number)
    expect_identical(n$lapsed_reason[n$number == "CC-1999-00001"], "left by a test tool")
    expect_false(grepl("Lapse...", html_of(output$ln_list), fixed = TRUE))
  })
})

test_that("batch preferences of this computer: working folder and workers", {
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  db <- local_test_db()
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    h <- html_of(output$batch_prefs)
    expect_match(h, "batches", fixed = TRUE)
    dir <- file.path(withr::local_tempdir(), "lcqc-batches")
    session$setInputs(bp_workdir = dir, bp_workers = 0, bp_save = 1)
    expect_match(setc_last_alert(alerts), "from 1 to 16", fixed = TRUE)
    session$setInputs(bp_workers = 3, bp_save = 2)
    expect_identical(unlist(e$lcqc_prefs_get("batch_workdir")), gsub("\\\\", "/", dir))
    expect_identical(as.integer(unlist(e$lcqc_prefs_get("batch_workers"))), 3L)
    expect_match(session$userData$lcqc_db_last_note, "Saved on this computer.", fixed = TRUE)
  })
})

test_that("a 1.3.0 database (schema 1, upgrade): the Certificates card shows the upgrade note only", {
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  e <- db_app_test_env()
  db_test_local()
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  old <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  shiny::testServer(e$db_settings_server, args = p3_page_args(), {
    p3_open(e, session, old, state = "upgrade")
    h <- html_of(output$cert)
    expect_match(h, "need the database upgrade", fixed = TRUE)
    expect_false(grepl("cs_format_column", h, fixed = TRUE))
    expect_match(html_of(output$batch_prefs), "Batch working folder", fixed = TRUE)
  })
})
