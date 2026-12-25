#The Phase 6 hooks placed at the wave-2 gate (design/phase6_trending_exports_testmixes_spec.md 3.4, 4.4, 11): Export for
#LIMS... on the Analyses page (the selection) and on the Lots page (the lot, also on a read-only database), Test-mix
#parameters on the Analyses page and New method from a test mix... on the Products & methods page. shiny::testServer
#only (no browser).

p6h_html <- function(x) paste(as.character(x$html %||% x), collapse = " ")
p6h_bytes <- function(f) readBin(f, "raw", file.size(f))

test_that("Analyses page: Export for LIMS... exports the selection, Test-mix parameters answers for a plain method; Lots page: the lot, read-only too", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 2)
  a1 <- p3_saved_pass(db, "TM-0001", fx$version)$analysis_id
  a2 <- p3_saved_pass(db, "TM-0002", fx$version)$analysis_id
  ui <- p6h_html(e$db_analyses_ui("db-analyses", db_test_tr))
  expect_match(ui, 'id="db-analyses-lims"', fixed = TRUE)
  expect_match(ui, 'id="db-analyses-tm_params"', fixed = TRUE)
  shiny::testServer(e$db_analyses_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    session$setInputs(text = "", current_only = TRUE)
    session$elapse(500)
    ud$lcqc_db_history_select(c(a1, a2))
    session$setInputs(lims = 1)
    expect_identical(ud$lcqc_db_modal, "lims_export")
    session$setInputs(lims_format = "csv", lims_scope = "selection")
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".csv")
    lcqc_db_export(db, ref, ids = c(a1, a2), current_only = FALSE)
    expect_identical(p6h_bytes(f), p6h_bytes(ref))
    expect_identical(ud$lcqc_lims_last$n, 2L)
    expect_length(alerts(), 0L)
    #Test-mix parameters of analyses of a method not made from a preset: an answer, no table
    session$setInputs(tm_params = 1)
    expect_match(alerts()[[length(alerts())]]$text,
                 "None of the selected analyses was made with a method from a test mix preset.", fixed = TRUE)
  })
  #Lots page, read-only database: the lot header has the button and the export works (a read)
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  shiny::testServer(e$db_lots_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, ro, state = "readonly")
    e$db_navigate("lots", kind = "lot", id = as.numeric(fx$lot), session = session)
    session$flushReact()
    expect_match(p6h_html(output$detail), sprintf('id="%s"', session$ns("lims")), fixed = TRUE)
    session$setInputs(lims = 1)
    expect_identical(session$userData$lcqc_db_modal, "lims_export")
    session$setInputs(lims_format = "csv", lims_scope = "lot")
    f <- output$lims_dl
    ref <- withr::local_tempfile(fileext = ".csv")
    lcqc_db_export(db, ref, lot = fx$lot)
    expect_identical(p6h_bytes(f), p6h_bytes(ref))
    expect_identical(session$userData$lcqc_lims_last$n, 2L)
    expect_length(alerts(), 0L)
  })
})

test_that("an ANDI export with no readable chromatogram stops with a translated message (gate fix)", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  bad <- db_rec(db)$analysis_id                                              # random bytes: no chromatogram
  f <- withr::local_tempfile(fileext = ".zip")
  tr <- function(x) paste0("<", x, ">")
  expect_error(e$db_lims_write(db, bad, "andi", f, tr = tr), "<No chromatogram could be written.>", fixed = TRUE)
  expect_error(e$db_lims_write(db, numeric(0), "csv", f, tr = tr), "<No analyses to export.>", fixed = TRUE)
})

test_that("Products & methods: New method from a test mix... in the methods toolbar makes the method and its draft version", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  args <- p3_page_args()
  args$settings_fun <- function() fake_settings()
  args$current_fun <- function() NULL
  n0 <- NROW(lcqc_db_list(db, "method", include_inactive = TRUE))
  shiny::testServer(e$db_products_server, args = args, {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    session$setInputs(tab = "methods")
    expect_match(p6h_html(output$m_toolbar), sprintf('id="%s"', session$ns("tm_new")), fixed = TRUE)
    session$setInputs(tm_new = 1)
    expect_identical(ud$lcqc_db_modal, "testmix_new")
    session$setInputs(tm_run = "srm870|1", tm_windows = FALSE, tm_name = "SRM 870 (lab)", tm_lot = "")
    session$setInputs(tm_ok = 1)
    m <- lcqc_db_list(db, "method", include_inactive = TRUE)
    expect_identical(NROW(m), n0 + 1L)
    expect_true("SRM 870 (lab)" %in% m$name)
    expect_match(ud$lcqc_db_last_note, "Method SRM 870 (lab) made with a draft version", fixed = TRUE)
    expect_length(alerts(), 0L)
  })
})
