#The registry pages of the Database tab (Phase 2, WP3; design/phase2_database_spec.md 4.1, 4.5, 4.7, 4.9, 4.10):
#Columns (board, table, New columns, Ship / Return / Undo, Attention, column card), Lots, Products & methods,
#Registers, Settings and the import wizard. shiny::testServer only (no browser). One test_that per WP3 row of the
#lab's-day table of 4.1. The shell itself: test-shiny-db-shell.R; link/save/history: test-shiny-db-record.R.

#A page module with an open database: testServer(<page server>) with the session contract in place.
db_page_args <- function(sync = create_mock_sync(), main_input = shiny::reactiveValues(main_tabs = "db")) {
  list(i18n = db_test_tr, sync = sync, config = list(), main_input = main_input, main_session = NULL,
       active = shiny::reactive(TRUE))
}
db_page_open <- function(e, session, db, state = "ok") {
  e$db_app_init(session, i18n = db_test_tr)
  session$userData$lcqc_db(db)
  e$db_state_set(session, state, path = db$path, source = "user", reason = db$readonly_reason, db_uid = db$uid)
  session$flushReact()
  invisible(session)
}
#The id of the modal shown last (NULL when closed).
db_modal_name <- function(session) session$userData$lcqc_db_modal
html_of <- function(x) as.character(x$html %||% x)

# ---- 4.1: N columns of SKU S are packed from lot L ---------------------------------------------------------------------

test_that("4.1 columns packed: New columns by first serial + count, live check, Create n columns, the lot's board", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  l1 <- lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####"))
  p1 <- lcqc_db_product_save(db, list(part_number = "50015-150", name = "C18 150 x 4.6 mm", line = l1, length_mm = 150,
                                      id_mm = 4.6, particle_um = 5))
  lcqc_db_lot_save(db, list(lot_number = "L2612", line = l1))
  lcqc_db_columns_add(db, c("C18-0007", "C18-0010"), p1, "L2612")
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    session$setInputs(new = 1)
    expect_identical(db_modal_name(session), "new_columns")
    session$setInputs(nc_product = as.character(p1), nc_lot = "L2612", nc_mode = "range")
    #the next free serial of the line is suggested
    expect_match(html_of(output$nc_product_info), "C18-0011", fixed = TRUE)
    #a range overlapping an existing serial: the preview marks it
    session$setInputs(nc_first = "C18-0009", nc_count = 3)
    pv <- html_of(output$nc_preview)
    expect_match(pv, "C18-0011", fixed = TRUE)
    expect_match(pv, "Exists already", fixed = TRUE)
    session$setInputs(nc_first = "C18-0011", nc_count = 24, nc_station = "S1", nc_hw = "HW-9", nc_by = "A. Packer")
    expect_match(html_of(output$nc_go_ui), "Create 24 columns", fixed = TRUE)
    session$setInputs(nc_go = 1)
    expect_null(db_modal_name(session))
    x <- lcqc_db_list(db, "column", filters = list(lot = "L2612"))
    expect_identical(nrow(x), 26L)
    expect_true(all(x$hardware_lot[x$serial == "C18-0034"] == "HW-9"))
    #the lot's board: one tile per column, coloured by status, with the summary line
    session$flushReact()
    expect_match(html_of(output$summary), "Lot L2612", fixed = TRUE)
    board <- html_of(output$board)
    expect_identical(lengths(regmatches(board, gregexpr("lcqc-db-tile\"", board))) +
                       lengths(regmatches(board, gregexpr("lcqc-db-tile ", board))), 26L)
    expect_match(board, 'data-serial="C18-0034"', fixed = TRUE)
    expect_length(Filter(function(a) a$type == "error", alerts()), 0)
  })
})

test_that("New columns: a serial of another product is refused and names that product (serials unique company-wide)", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  l1 <- lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####"))
  p1 <- lcqc_db_product_save(db, list(part_number = "50015-150", line = l1))
  p2 <- lcqc_db_product_save(db, list(part_number = "50015-250", line = l1))
  lcqc_db_lot_save(db, list(lot_number = "L2612", line = l1))
  lcqc_db_columns_add(db, "C18-0007", p1, "L2612")
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    db_page_open(e, session, db)
    session$setInputs(new = 1)
    session$setInputs(nc_product = as.character(p2), nc_lot = "L2612", nc_mode = "range", nc_first = "C18-0006", nc_count = 2)
    pv <- html_of(output$nc_preview)
    expect_match(pv, "Exists already: 50015-150", fixed = TRUE)
    expect_match(html_of(output$nc_go_ui), "Create 1 columns", fixed = TRUE)
    session$setInputs(nc_go = 1)
    x <- lcqc_db_list(db, "column")
    expect_identical(x$part_number[x$serial == "C18-0007"], "50015-150")
    expect_identical(x$part_number[x$serial == "C18-0006"], "50015-250")
  })
})

test_that("one lot level: no kind or parent lot in the Lots page until the database holds packing lots", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  l1 <- lcqc_db_line_save(db, list(name = "C18 classic"))
  lid <- lcqc_db_lot_save(db, list(lot_number = "L-1", line = l1))
  shiny::testServer(e$db_lots_server, args = db_page_args(), {
    db_page_open(e, session, db)
    expect_false(two_levels())
    tab <- paste(as.character(output$table), collapse = "")   #(DT: JSON with the header HTML)
    expect_false(grepl("Parent lot", tab, fixed = TRUE))
    expect_false(grepl("Media lot", tab, fixed = TRUE))
    session$setInputs(new = 1)
    expect_false(edit_row()$levels)
    #a stale kind input (from an earlier form) is not used: a new lot is a media lot without a parent
    session$setInputs(lf_number = "L-2", lf_line = "", lf_kind = "packing", lf_parent = as.character(lid), lf_save = 1)
    x <- lcqc_db_lot(db, "L-2")$lot
    expect_identical(x$kind, "media")
    expect_true(is.na(x$parent_lot_id))
    e$db_navigate("lots", kind = "lot", id = lid, label = "L-1", session = session)
    session$flushReact()
    expect_false(grepl(">Kind<", html_of(output$detail), fixed = TRUE))
  })
  #two-level data (imported, or made before the decision): kind and parent lot are shown and kept
  lcqc_db_lot_save(db, list(lot_number = "P-1", kind = "packing", parent_lot = lid, line = l1))
  shiny::testServer(e$db_lots_server, args = db_page_args(), {
    db_page_open(e, session, db)
    expect_true(two_levels())
    expect_match(paste(as.character(output$table), collapse = ""), "Parent lot", fixed = TRUE)
    p <- lcqc_db_lot(db, "P-1")$lot
    e$db_navigate("lots", kind = "lot", id = p$lot_id, label = "P-1", session = session)
    session$flushReact()
    session$setInputs(edit = 1)
    expect_true(edit_row()$levels)
    session$setInputs(lf_number = "P-1", lf_line = as.character(l1), lf_kind = "packing", lf_parent = as.character(lid),
                      lf_material = "C18", lf_save = 1)
    p <- lcqc_db_lot(db, "P-1")$lot
    expect_identical(c(p$kind, p$material), c("packing", "C18"))
    expect_equal(p$parent_lot_id, lid)
  })
})

#A registry with tested columns: lot L-A of P-150 with C18-0001..0003 (fixture), analyses recorded through the
#package: C18-0001 pass, C18-0002 fail, C18-0003 untested; C18-0004 / 0005 (lot L-A1) pass.
db_tested_fixture <- function(db) {
  ids <- db_registry_fixture(db)
  t0 <- Sys.time() - 3600
  db_rec(db, column = "C18-0001", verdict = "pass", saved_at = t0)
  db_rec(db, column = "C18-0002", verdict = "fail", saved_at = t0)
  db_rec(db, column = "C18-0004", verdict = "pass", saved_at = t0)
  db_rec(db, column = "C18-0005", verdict = "pass", saved_at = t0)
  ids
}

# ---- 4.1: a media lot arrives -----------------------------------------------------------------------------------------

test_that("4.1 lot arrives: Lots > New lot with its properties grid, then Attach CoA archives the certificate", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  l1 <- lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####", lot_pattern = "L####"))
  shiny::testServer(e$db_lots_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    session$setInputs(new = 1)
    expect_identical(db_modal_name(session), "lot_new")
    session$setInputs(lf_number = "L2612", lf_line = as.character(l1), lf_kind = "media", lf_material = "C18 silica 5 um",
                      lf_supplier_lot = "SUP-77")
    expect_match(html_of(output$lf_pattern), "Matches the lot pattern", fixed = TRUE)
    session$setInputs(lp_name_1 = "Carbon load (%)", lp_value_1 = "17,2", lp_unit_1 = "%",
                      lp_name_2 = "Surface area", lp_value_2 = "320", lp_unit_2 = "m2/g", lp_method_2 = "BET")
    session$setInputs(lf_save = 1)
    expect_null(db_modal_name(session))
    x <- lcqc_db_lot(db, "L2612")
    expect_identical(x$lot$supplier_lot, "SUP-77")
    expect_setequal(x$properties$name, c("Carbon load (%)", "Surface area"))
    expect_equal(x$properties$value_num[x$properties$name == "Carbon load (%)"], 17.2)
    #the lot page shows it; Attach CoA archives the file (background I/O job, here in this process)
    session$flushReact()
    expect_match(html_of(output$detail), "L2612", fixed = TRUE)
    expect_match(html_of(output$detail), "Carbon load (%)", fixed = TRUE)
    session$setInputs(attach = 1)
    expect_identical(db_modal_name(session), "attach_coa")
    pdf <- tempfile(fileext = ".pdf")
    writeBin(charToRaw("%PDF-1.4 certificate"), pdf)
    session$setInputs(coa_file = data.frame(name = "CoA L2612.pdf", size = 20, type = "application/pdf", datapath = pdf),
                      coa_title = "CoA L2612", coa_kind = "media_coa")
    session$setInputs(coa_go = 1)
    expect_null(db_modal_name(session))
    d <- lcqc_db_lot(db, "L2612")$documents
    expect_identical(d$kind, "media_coa")
    expect_identical(d$title, "CoA L2612")
    session$flushReact()
    expect_match(html_of(output$detail), "Media certificate (CoA)", fixed = TRUE)
    #a lot number that does not match the line's pattern is flagged and needs a confirmation
    session$setInputs(new = 2)
    session$setInputs(lf_number = "XYZ", lf_line = as.character(l1))
    expect_match(html_of(output$lf_pattern), "Does not match the lot pattern", fixed = TRUE)
    session$setInputs(lf_save = 2)
    expect_identical(alerts()[[length(alerts())]]$text, "The number does not match the pattern of its product line.")
    session$setInputs(lf_accept = TRUE, lf_save = 3)
    expect_identical(lcqc_db_get(db, "lot", key = "XYZ")$pattern_ok, 0L)
  })
})

# ---- 4.1: which columns of lot L are untested or failed? -------------------------------------------------------------------

test_that("4.1 untested or failed columns: one lot's tile board coloured by status, the summary line and the table", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_tested_fixture(db)
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    db_page_open(e, session, db)
    session$setInputs(f_lot = as.character(ids$lots[["A"]]), view = "board")
    s <- html_of(output$summary)
    expect_match(s, "Lot L-A", fixed = TRUE)
    expect_match(s, "5 columns:", fixed = TRUE)   #(the child lot L-A1 is included)
    expect_match(s, "1 Column packed", fixed = TRUE)
    expect_match(s, "1 Column failed", fixed = TRUE)
    expect_match(s, "3 Column passed", fixed = TRUE)
    b <- html_of(output$board)
    expect_match(b, 'data-status="failed" data-serial="C18-0002"', fixed = TRUE)
    expect_match(b, 'data-status="packed" data-serial="C18-0003"', fixed = TRUE)
    #filter untested and failed: the table
    session$setInputs(f_lot = "", f_status = c("packed", "failed"), view = "table")
    expect_setequal(table_df()[["Serial number"]], c("C18-0002", "C18-0003", "HIL-0001", "HIL-0002", "HIL-0003"))
    session$setInputs(f_lot = as.character(ids$lots[["A"]]))
    expect_setequal(table_df()[["Serial number"]], c("C18-0002", "C18-0003"))
    expect_true("N_USP [min]" %in% names(table_df()))
    #a tile click opens the column card
    session$setInputs(tile = ids$columns[["C18-0002"]])
    expect_identical(db_modal_name(session), "column_card")
    card <- html_of(output$card)
    expect_match(card, "C18-0002", fixed = TRUE)
    expect_match(card, "Verdict: fail", fixed = TRUE)
  })
})

# ---- 4.1: ship against an order -------------------------------------------------------------------------------------------

test_that("4.1 ship: order reference, scanned serials each with why not, all passed columns of a lot, Ship n columns", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_tested_fixture(db)
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    db_page_open(e, session, db)
    session$setInputs(ship = 1)
    expect_identical(db_modal_name(session), "ship")
    session$setInputs(ship_order = "PO-4711", ship_on = Sys.Date())
    for (s in c("C18-0001", "C18-0002", "NOPE-1", "c18-0001")) session$setInputs(ship_scan_enter = s)
    pv <- html_of(output$ship_preview)
    expect_match(pv, "Not passed", fixed = TRUE)
    expect_match(pv, "Serial not in the database", fixed = TRUE)
    expect_identical(ship_list(), c("C18-0001", "C18-0002", "NOPE-1"))   #(scanned twice: once)
    #all passed columns of a lot
    session$setInputs(ship_lot = as.character(ids$lots[["A1"]]), ship_lot_add = 1)
    expect_true(all(c("C18-0004", "C18-0005") %in% ship_list()))
    expect_match(html_of(output$ship_go_ui), "Ship 3 columns", fixed = TRUE)
    session$setInputs(ship_go = 1)
    #shipped ones leave the list; the refused stay with their reason
    expect_setequal(ship_list(), c("C18-0002", "NOPE-1"))
    expect_identical(db_modal_name(session), "ship")
    expect_match(session$userData$lcqc_db_last_note, "3 columns shipped against order PO-4711", fixed = TRUE)
    x <- lcqc_db_list(db, "column", filters = list(order_ref = "PO-4711"))
    expect_setequal(x$serial, c("C18-0001", "C18-0004", "C18-0005"))
    expect_true(all(x$status == "shipped"))
    #the order search lists them (navigation from the search box)
    e$db_navigate("columns", kind = "order_ref", label = "PO-4711", session = session)
    session$flushReact()
    expect_match(html_of(output$restrict_note), "Order reference PO-4711", fixed = TRUE)
    expect_setequal(cols()$serial, c("C18-0001", "C18-0004", "C18-0005"))
  })
})

# ---- 4.1: a column comes back; undo shipping ------------------------------------------------------------------------------

test_that("4.1 return: scan serial -> card -> Return with date, RMA reference and reason; undo shipping keeps the row", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_tested_fixture(db)
  lcqc_db_ship(db, c("C18-0001", "C18-0004"), "PO-1", shipped_on = Sys.Date() - 5)
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    #the search box found the serial: its card
    e$db_navigate("columns", kind = "serial", id = ids$columns[["C18-0001"]], label = "C18-0001", session = session)
    session$flushReact()
    expect_identical(db_modal_name(session), "column_card")
    card <- html_of(output$card)
    expect_match(card, "PO-1", fixed = TRUE)
    expect_match(card, "Undo shipping", fixed = TRUE)
    session$setInputs(card_return = 1)
    expect_identical(db_modal_name(session), "return")
    #a reason is required
    session$setInputs(ret_serial = "C18-0001", ret_on = Sys.Date(), ret_ref = "RMA-77", ret_reason = "")
    session$setInputs(ret_go = 1)
    expect_identical(alerts()[[length(alerts())]]$text, "A reason is needed for this change.")
    session$setInputs(ret_reason = "Customer complaint: high back pressure", ret_go = 2)
    expect_identical(db_modal_name(session), "column_card")   #(back on the card)
    sh <- lcqc_db_column(db, "C18-0001")$shipments
    expect_identical(sh$return_ref, "RMA-77")
    expect_identical(lcqc_db_column(db, "C18-0001")$column$status, "returned")
    expect_match(html_of(output$card), "RMA-77", fixed = TRUE)
    #a return reference found by the search lists its column(s)
    e$db_navigate("columns", kind = "return_ref", label = "RMA-77", session = session)
    session$flushReact()
    expect_identical(cols()$serial, "C18-0001")
    #undo shipping of the other one, with a reason: the shipment stays, struck through
    e$db_navigate("columns", kind = "serial", id = ids$columns[["C18-0004"]], label = "C18-0004", session = session)
    session$flushReact()
    session$setInputs(card_unship = 1)
    expect_identical(db_modal_name(session), "unship")
    session$setInputs(reason = "Shipped by mistake", card_unship_ok = 1)
    cd <- lcqc_db_column(db, "C18-0004")
    expect_identical(cd$column$status, "passed")
    expect_false(is.na(cd$shipments$undone_at))
    expect_match(html_of(output$card), "line-through", fixed = TRUE)
  })
})

# ---- 4.1: a shipped column's test is failed or invalidated later --------------------------------------------------------------

test_that("4.1 attention: the Attention chip lists the column; its card shows the banner; Resolve needs a reason", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_registry_fixture(db)
  a <- db_rec(db, column = "C18-0001", verdict = "pass", saved_at = Sys.time() - 3600)
  lcqc_db_ship(db, "C18-0001", "PO-9")
  lcqc_db_invalidate(db, a$analysis_id, reason = "wrong test mix",
                     row_version = lcqc_db_get(db, "analysis", a$analysis_id)$row_version)
  expect_false(is.na(lcqc_db_column(db, "C18-0001")$column$attention))
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    expect_match(html_of(output$toolbar), "Attention (1)", fixed = TRUE)
    session$setInputs(attention = 1)
    expect_identical(cols()$serial, "C18-0001")
    session$setInputs(view = "table")
    session$setInputs(table_rows_selected = 1)
    expect_identical(db_modal_name(session), "column_card")
    card <- html_of(output$card)
    expect_match(card, "Release basis changed", fixed = TRUE)
    expect_match(card, "Resolve", fixed = TRUE)
    session$setInputs(card_resolve = 1)
    expect_identical(db_modal_name(session), "attention_resolve")
    session$setInputs(reason = "", card_resolve_ok = 1)
    expect_identical(alerts()[[length(alerts())]]$text, "A reason is needed for this change.")
    session$setInputs(reason = "Customer informed; column retested on site", card_resolve_ok = 2)
    expect_true(is.na(lcqc_db_column(db, "C18-0001")$column$attention))
    session$flushReact()
    expect_match(html_of(output$toolbar), "Attention (0)", fixed = TRUE)
    ev <- lcqc_db_history(db, "column", ids$columns[["C18-0001"]])
    expect_true("attention_resolved" %in% ev$action)
  })
})

# ---- 4.1: lot review ----------------------------------------------------------------------------------------------------------

test_that("4.1 lot review: Lots > lot > Results: current result of every column, stats row, trend and CSV", {
  skip_if_no_db()
  skip_if_not_installed("plotly")
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_tested_fixture(db)
  shiny::testServer(e$db_lots_server, args = db_page_args(), {
    db_page_open(e, session, db)
    session$setInputs(f_status = c("open", "blocked"))
    session$setInputs(table_rows_selected = which(lots()$lot_number == "L-A"))
    det <- html_of(output$detail)
    expect_match(det, "Lot L-A", fixed = TRUE)
    expect_match(det, "data-serial=\"C18-0003\"", fixed = TRUE)
    session$setInputs(res_metric = "N_USP", res_by = "min")
    df <- res_df()
    expect_setequal(df$serial, c("C18-0001", "C18-0002", "C18-0004", "C18-0005"))
    expect_true(all(c("N_USP [min]", "Tf [max]") %in% names(df)))
    expect_true(all(is.finite(df[["N_USP [min]"]])))
    tab <- html_of(output$res_table)
    for (k in c("Mean", "SD", "RSD %")) expect_match(tab, k, fixed = TRUE)
    expect_identical(nrow(results()$trend$points), 4L)
    #CSV
    f <- output$res_csv
    csv <- utils::read.csv(f, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    expect_identical(nrow(csv), 4L)
    expect_true("N_USP [min]" %in% names(csv))
    #a tile of the lot opens the column on the Columns page
    session$setInputs(tile = ids$columns[["C18-0003"]])
    expect_identical(session$userData$lcqc_db_nav()$page, "columns")
  })
})

# ---- 4.1: backup / integrity proof -------------------------------------------------------------------------------------------

test_that("4.1 backup and check: Settings > Back up now (lock time shown), second backup target, Check", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  db <- local_test_db()
  db_test_seed(db)
  target <- withr::local_tempdir()
  shiny::testServer(e$db_settings_server, args = db_page_args(), {
    db_page_open(e, session, db)
    info_html <- html_of(output$info)
    expect_match(info_html, db$uid, fixed = TRUE)
    expect_match(info_html, "3 columns", fixed = TRUE)
    #second backup target and IT backup
    session$setInputs(bk_target = target, bk_every = 3, bk_it = FALSE, bk_save = 1)
    expect_identical(lcqc_db_info(db, snapshots = FALSE)$meta$backup_target, gsub("\\\\", "/", target))
    session$setInputs(bk_now = 1)
    expect_null(db_modal_name(session))
    expect_false(is.null(last$backup))
    expect_true(file.exists(last$backup$file))
    expect_match(html_of(output$backup), "Backup made:", fixed = TRUE)
    expect_length(list.files(file.path(target, "db"), "[.]manifest[.]json$"), 1L)
    session$flushReact()
    #check: full
    session$setInputs(ck_scope = "full", ck_go = 1)
    expect_identical(last$check$scope, "full")
    ck <- html_of(output$check)
    expect_match(ck, "Check run:", fixed = TRUE)
    expect_match(ck, "chain", fixed = TRUE)
    expect_false(is.null(lcqc_db_info(db, snapshots = FALSE)$meta$last_check))
    session$flushReact()
    expect_match(html_of(output$info), "problems", fixed = TRUE)
    #restore offers the snapshots
    session$setInputs(restore = 1)
    expect_identical(db_modal_name(session), "restore")
  })
})

# ---- Settings: create, restore, move, lock probe, outbox, disconnect ------------------------------------------------------------

test_that("Settings: create a database, restore (another database's snapshot needs 'anyway'), move, outbox, disconnect", {
  skip_if_no_db()
  e <- db_app_test_env()
  data <- db_test_local()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  db <- local_test_db()
  other <- local_test_db()
  p2 <- file.path(withr::local_tempdir(), "second", "lcqc.sqlite")
  newdir <- file.path(withr::local_tempdir(), "share", "LCQC")
  shiny::testServer(e$db_settings_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    ud <- session$userData
    #create a new database through the settings module
    session$setInputs(create = 1)
    expect_identical(db_modal_name(session), "create")
    session$setInputs(open_path = p2, create_name = "QC lab B", create_at = 1)
    expect_identical(ud$lcqc_db_state()$state, "ok", info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_identical(ud$lcqc_db()$name, "QC lab B")
    expect_true(file.exists(p2))
    db2 <- ud$lcqc_db()
    session$flushReact()
    #restore a snapshot of another database: refused first, then 'restore it anyway'
    snap_other <- lcqc::lcqc_db_backup(other)$file
    session$setInputs(restore = 1)
    session$setInputs(rs_other = snap_other, rs_mode = "in_place", rs_go = 1)
    expect_true(last$restore_force)
    expect_match(html_of(output$rs_force_ui), "This snapshot is of another database.", fixed = TRUE)
    session$setInputs(rs_force = TRUE, rs_go = 2)
    expect_identical(ud$lcqc_db_state()$state, "ok", info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_match(ud$lcqc_db()$path, "lcqc-restored-", fixed = TRUE)
    expect_identical(ud$lcqc_db()$restored_from_uid, other$uid)
    #move: copy and use the copy
    old_uid <- ud$lcqc_db()$uid
    session$setInputs(move = 1, move_dir = newdir, move_ok = 1)
    expect_identical(ud$lcqc_db_state()$state, "ok", info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_identical(normalizePath(dirname(ud$lcqc_db()$path)), normalizePath(newdir))
    expect_identical(ud$lcqc_db()$uid, old_uid)
    #lock probe again
    session$setInputs(probe = 1)
    expect_true(isTRUE(ud$lcqc_db_state()$lock_probe$ok))
    #your name in records
    session$setInputs(pc_name = "A. Analyst", pc_name_save = 1)
    expect_identical(unlist(e$lcqc_prefs_get("display_name")), "A. Analyst")
    expect_identical(ud$lcqc_db()$actor$name, "A. Analyst")
    #outbox: an entry for this database can be saved, one for another only discarded
    f <- tempfile(fileext = ".lcqc")
    writeBin(as.raw(1:20), f)
    id1 <- e$db_outbox_put(f, form = list(serial = "C18-0001"), db_uid = ud$lcqc_db()$uid, session = session)
    id2 <- e$db_outbox_put(f, form = list(serial = "C18-0002"), db_uid = "another-uid", session = session)
    session$flushReact()
    ob <- html_of(output$outbox)
    expect_match(ob, "for another database", fixed = TRUE)
    expect_identical(lengths(regmatches(ob, gregexpr("ob_save", ob))), 1L)
    called <- NULL
    ud$lcqc_db_actions$save_outbox <- function(entry_id, ...) called <<- entry_id
    session$setInputs(ob_save = id1)
    expect_identical(called, id1)
    session$setInputs(ob_discard = id2)
    session$setInputs(ob_discard_ok = 1)
    expect_true(dir.exists(file.path(data, "outbox", "discarded", id2)))
    #disconnect
    session$setInputs(pc_disconnect = 1)
    session$setInputs(pc_disconnect_ok = 1)
    expect_identical(ud$lcqc_db_state()$state, "none")
    expect_identical(ud$lcqc_db_state()$source, "user_none")
  })
})

test_that("Settings: went_back offers Continue anyway; an older database offers Upgrade", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  shiny::testServer(e$db_settings_server, args = db_page_args(), {
    db_page_open(e, session, db)
    ud <- session$userData
    e$lcqc_prefs_set("db_uid_seen", db$uid)
    e$lcqc_prefs_seen_set(db$uid, lcqc::lcqc_db_change_seq(db) + 5)
    e$db_poll_once(session)
    expect_identical(ud$lcqc_db_state()$state, "went_back")
    session$flushReact()
    expect_match(html_of(output$pc), "Continue anyway", fixed = TRUE)
    session$setInputs(pc_continue = 1)
    expect_identical(db_modal_name(session), "continue_anyway")
    session$setInputs(pc_continue_ok = 1)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    db2 <- db
    db2$readonly <- TRUE
    db2$readonly_reason <- "upgrade"
    ud$lcqc_db(db2)
    e$db_state_set(session, "upgrade", reason = "upgrade", keep = TRUE)
    session$flushReact()
    expect_match(html_of(output$info), "Upgrade the database", fixed = TRUE)
  })
})

# ---- read-only and problem states: edits disabled with the reason ----------------------------------------------------------------

test_that("read-only, offline, upgrade, newer, moved, different and went_back states disable edits with their message", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  db_test_seed(db)
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    db_page_open(e, session, db)
    ud <- session$userData
    tb <- html_of(output$toolbar)
    expect_false(grepl("disabled", tb, fixed = TRUE))
    expect_null(output$ro_note)
    titles <- c(readonly = "Database read-only", upgrade = "Database upgrade needed", newer = "Database made by a newer LCQC",
                moved = "Database moved", different = "Another database at this path",
                went_back = "Database older than before")
    for (s in names(titles)) {
      d <- db
      d$readonly <- TRUE
      d$readonly_reason <- s
      ud$lcqc_db(d)
      e$db_state_set(session, s, reason = s, keep = TRUE)
      session$flushReact()
      tb <- html_of(output$toolbar)
      expect_match(tb, "disabled", fixed = TRUE, info = s)
      expect_match(tb, titles[[s]], fixed = TRUE, info = s)
      expect_match(html_of(output$ro_note), titles[[s]], fixed = TRUE, info = s)
      #a write is refused before the package is called
      expect_null(e$db_call(lcqc::lcqc_db_line_save, list(name = paste("x", s)), write = TRUE, session = session,
                            alert = FALSE))
    }
    expect_identical(nrow(lcqc_db_list(db, "product_line")), 1L)
    #offline: no database object; the page says so
    ud$lcqc_db(NULL)
    e$db_state_set(session, "unreachable")
    session$flushReact()
    expect_match(html_of(output$ro_note), "No database is open.", fixed = TRUE)
  })
  #the shell's card for the offline state
  shiny::testServer(e$db_server, args = db_server_args(), {
    e$db_app_init(session)
    e$db_state_set(session, "unreachable", path = db$path)
    session$flushReact()
    expect_match(html_of(output$setup_card), "Database offline", fixed = TRUE)
  })
})

test_that("a busy database gives the translated message and keeps the dialog's input", {
  local_ship_gate_off()  # (Phase 3, Q4: the ship dialog checks the certificate first; this column has none)
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  db_registry_fixture(db)
  db_rec(db, column = "C18-0001", verdict = "pass")
  testthat::local_mocked_bindings(lcqc_db_ship = function(...) {
    stop(structure(class = c("lcqc_db_busy", "lcqc_db_error", "lcqc_error", "error", "condition"),
                   list(message = "database is locked", call = NULL)))
  }, .package = "lcqc")
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    session$setInputs(ship = 1)
    session$setInputs(ship_order = "PO-1", ship_scan_enter = "C18-0001")
    session$setInputs(ship_go = 1)
    a <- alerts()[[length(alerts())]]
    expect_identical(a$text, "The database is busy (another computer is saving). Nothing was saved. Try again.")
    expect_identical(a$type, "warning")
    expect_identical(db_modal_name(session), "ship")
    expect_identical(ship_list(), "C18-0001")
    expect_identical(session$userData$lcqc_db_state()$state, "ok")
  })
})

# ---- the column card: status change, edit, repack, Open / Overlay / Test this column through the actions -------------------------

test_that("column card: Change status offers only allowed transitions; Edit; Repack; actions go to lcqc_db_actions", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_registry_fixture(db)
  a <- db_rec(db, column = "C18-0002", verdict = "fail")
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    ud <- session$userData
    calls <- list()
    ud$lcqc_db_actions$open <- function(analysis_id, ...) calls$open <<- analysis_id
    ud$lcqc_db_actions$overlay <- function(ids, ...) calls$overlay <<- ids
    ud$lcqc_db_actions$link <- function(column_id, ...) calls$link <<- list(column_id, list(...))
    session$setInputs(tile = ids$columns[["C18-0003"]])
    session$setInputs(card_status = 1)
    expect_identical(db_modal_name(session), "column_status")
    session$setInputs(card_status_to = "void", reason = "mistyped serial", card_status_ok = 1)
    expect_identical(lcqc_db_column(db, "C18-0003")$column$status, "void")
    #edit with row_version
    session$setInputs(tile = ids$columns[["C18-0001"]])
    session$setInputs(card_edit = 1)
    expect_identical(db_modal_name(session), "column_edit")
    session$setInputs(ed_serial = "C18-0001", ed_product = as.character(ids$products[["P150"]]),
                      ed_lot = as.character(ids$lots[["A"]]), ed_packed_on = as.Date("2026-12-01"), ed_station = "S9",
                      ed_hw = "HW-9", ed_by = "", ed_notes = "re-labelled", card_edit_ok = 1)
    expect_identical(lcqc_db_column(db, "C18-0001")$column$packing_station, "S9")
    #repack a failed column
    session$setInputs(tile = ids$columns[["C18-0002"]])
    expect_match(html_of(output$card), "Repack", fixed = TRUE)
    session$setInputs(card_repack = 1)
    session$setInputs(repack_lot = "", repack_station = "S2", repack_on = Sys.Date(), reason = "voids in the bed",
                      card_repack_ok = 1)
    expect_identical(lcqc_db_column(db, "C18-0002")$column$status, "packed")
    #the analysis row: Open; Test this column; Overlay with lot; Trace report
    session$setInputs(an_open = a$analysis_id)
    expect_equal(calls$open, a$analysis_id)
    session$setInputs(tile = ids$columns[["C18-0002"]] + 0)
    session$setInputs(card_test = 1)
    expect_equal(calls$link[[1]], ids$columns[["C18-0002"]])
    expect_true(calls$link[[2]]$armed)
    session$setInputs(card_overlay_lot = 1)
    expect_true(a$analysis_id %in% calls$overlay)
    session$setInputs(card_trace = 1)
    expect_identical(ud$lcqc_db_nav()$page, "trace")
    expect_identical(ud$lcqc_db_nav()$kind, "serial")
  })
})

# ---- Products & methods ---------------------------------------------------------------------------------------------------------

test_that("Products & methods: line with a live pattern test, product, method version from current settings, approve, load", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  settings <- list(lcqc_version = "1.3.0", rpr = list(tpars_sn = "C18-OLD", tpars_oper = "Somebody", tpars_mp = "x"),
                   integ = list(method = list(selected = "pd")))
  args <- db_page_args(main_input = shiny::reactiveValues(main_tabs = "db", `rep-tpars_mp` = "ACN/water 60:40"))
  args$settings_fun <- function() settings
  shiny::testServer(e$db_products_server, args = args, {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    ud <- session$userData
    #product line with a pattern test box
    session$setInputs(l_new = 1)
    expect_identical(db_modal_name(session), "line_new")
    session$setInputs(ln_name = "C18 classic", ln_serial = "C18-YYYY####", ln_serial_test = "C18-20260042")
    expect_match(html_of(output$ln_serial_res), "matches", fixed = TRUE)
    session$setInputs(ln_serial_test = "C18-42")
    expect_match(html_of(output$ln_serial_res), "does not match", fixed = TRUE)
    session$setInputs(ln_lot = "re:[", ln_lot_test = "")
    expect_match(html_of(output$ln_lot_res), "The pattern is not valid.", fixed = TRUE)
    session$setInputs(ln_lot = "L####", ln_policy = "refuse", ln_notes = "", ln_save = 1)
    ln <- lcqc_db_list(db, "product_line")
    expect_identical(ln$serial_pattern, "C18-YYYY####")
    expect_identical(ln$pattern_policy, "refuse")
    #test method and a version from the current settings
    session$setInputs(tab = "methods", m_new = 1)
    session$setInputs(mf_name = "RP standard", mf_desc = "toluene, naphthalene", mf_save = 1)
    session$setInputs(m_table_rows_selected = 1)
    session$setInputs(v_new = 1)
    expect_identical(db_modal_name(session), "version_new")
    session$setInputs(vf_mp = "ACN/water 60:40", vf_flow = "1.0 mL/min", vf_temp = "30 C", vf_inj = "", vf_sp = "",
                      vf_note = "", vf_save = 1)
    expect_identical(alerts()[[length(alerts())]]$text, "A reason is needed for this change.")
    session$setInputs(vf_note = "first version", vf_save = 2)
    v <- lcqc_db_list(db, "method_version", include_inactive = TRUE)
    expect_identical(v$status, "draft")
    st <- jsonlite::fromJSON(v$settings_json, simplifyVector = FALSE)
    expect_false(identical(st$rpr$tpars_sn, "C18-OLD"))   #(per-run fields blanked by the package)
    expect_identical(jsonlite::fromJSON(v$conditions_json)$mp, "ACN/water 60:40")
    session$setInputs(v_table_rows_selected = 1)
    expect_match(html_of(output$v_detail), "Approve", fixed = TRUE)
    session$setInputs(v_approve = 1)
    session$setInputs(v_approve_ok = 1)
    expect_identical(lcqc_db_list(db, "method_version")$status, "approved")
    loaded <- NULL
    ud$lcqc_db_actions$apply_method <- function(version_id, ...) loaded <<- version_id
    session$flushReact()
    session$setInputs(v_load = 1)
    expect_identical(loaded, v$version_id)
    #product with the method as default; the detail lists the lots used
    session$setInputs(tab = "products", p_new = 1)
    session$setInputs(pf_pn = "50015-150", pf_name = "C18 150 x 4.6 mm", pf_line = as.character(ln$line_id),
                      pf_phase = "C18", pf_hw = "", pf_len = 150, pf_id = 4.6, pf_dp = 5, pf_pore = 100,
                      pf_method = as.character(lcqc_db_list(db, "method")$method_id), pf_notes = "", pf_save = 1)
    p <- lcqc_db_get(db, "product", key = "50015-150")
    expect_equal(p$length_mm, 150)
    lcqc_db_lot_save(db, list(lot_number = "L0001", line = ln$line_id))
    lcqc_db_columns_add(db, c("C18-20260001", "C18-20260002"), p$product_id, "L0001")
    e$db_rev_bump(session)
    session$flushReact()
    det <- html_of(output$p_detail)
    expect_match(det, "L0001", fixed = TRUE)
    expect_match(det, "RP standard v1", fixed = TRUE)
    #retire the product (reason)
    session$setInputs(p_status = 1)
    expect_identical(db_modal_name(session), "record_status")
    session$setInputs(reason = "discontinued", rs_ok = 1)
    expect_identical(lcqc_db_get(db, "product", key = "50015-150")$status, "retired")
  })
})

test_that("Products (Phase 3): the line's column certificate template, the product's USP class and storage solvent", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  t <- lcqc_db_template_save(db, list(name = "Compact", layout = lcqc_template_layout("compact")))
  lcqc_db_template_status(db, t$tversion_id, "approved", confirm = "placeholder")
  shiny::testServer(e$db_products_server, args = db_page_args(), {
    alerts <- db_test_alerts(session)
    db_page_open(e, session, db)
    #a new line with the template; the table shows it
    session$setInputs(tab = "lines", l_new = 1)
    expect_identical(db_modal_name(session), "line_new")
    session$setInputs(ln_name = "C18 classic", ln_serial = "", ln_lot = "", ln_policy = "warn", ln_notes = "",
                      ln_template = as.character(t$template_id), ln_save = 1)
    ln <- lcqc_db_list(db, "product_line")
    expect_equal(ln$cert_template_id, t$template_id)
    expect_match(as.character(output$l_table), "Certificate template", fixed = TRUE)
    ev <- lcqc_db_history(db, "product_line", ln$line_id)
    expect_true(any(grepl("cert_template_id", ev$detail, fixed = TRUE)))
    #Edit: the template is preselected; removing it
    session$setInputs(l_table_rows_selected = 1)
    session$setInputs(l_edit = 1)
    expect_identical(db_modal_name(session), "line_edit")
    session$setInputs(ln_template = "", ln_save = 2)
    expect_true(is.na(lcqc_db_list(db, "product_line")$cert_template_id))
    #a product with its USP class and storage solvent, shown in its detail
    session$setInputs(tab = "products", p_new = 1)
    session$setInputs(pf_pn = "50015-150", pf_name = "C18 150 x 4.6 mm", pf_line = as.character(ln$line_id),
                      pf_phase = "C18", pf_hw = "", pf_len = 150, pf_id = 4.6, pf_dp = 5, pf_pore = 100, pf_method = "",
                      pf_usp = "L1", pf_solvent = "Acetonitrile/water 65:35", pf_notes = "", pf_save = 1)
    p <- lcqc_db_get(db, "product", key = "50015-150")
    expect_identical(p$usp_class, "L1")
    expect_identical(p$storage_solvent, "Acetonitrile/water 65:35")
    session$flushReact()
    det <- html_of(output$p_detail)
    expect_match(det, "Acetonitrile/water 65:35", fixed = TRUE)
    expect_match(det, "USP class (e.g. L1)", fixed = TRUE)
    expect_length(alerts(), 0)
  })
})

# ---- Registers ----------------------------------------------------------------------------------------------------------------------

test_that("Registers: instrument with match text tested on the loaded file; test mix; a test-mix lot search shows it", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  sync <- create_mock_sync()
  shiny::isolate({
    sync$infile$metadata <- list(instrument_name = "Nexera X2 (LC-30AD)")
    sync$status_bar <- shiny::reactiveValues(file_name = "HPLC2_C18-0001_run3.lcd")
  })
  shiny::testServer(e$db_registers_server, args = db_page_args(sync = sync), {
    db_page_open(e, session, db)
    session$setInputs(i_new = 1)
    expect_identical(db_modal_name(session), "instrument_new")
    session$setInputs(if_name = "HPLC-2", if_model = "Nexera", if_sn = "L2014", if_loc = "QC lab",
                      if_match = "nexera x2\nHPLC2_\nAgilent", if_notes = "")
    session$setInputs(if_test = 1)
    r <- html_of(output$if_test_res)
    expect_match(r, "found in the instrument name", fixed = TRUE)
    expect_match(r, "found in the file name", fixed = TRUE)
    expect_match(r, "not found", fixed = TRUE)
    session$setInputs(if_save = 1)
    i <- lcqc_db_list(db, "instrument")
    expect_identical(i$match_text, "nexera x2\nHPLC2_\nAgilent")
    expect_identical(lcqc_db_find_instrument(db, c(instrument_name = "Nexera X2 (LC-30AD)"))$name, "HPLC-2")
    session$setInputs(tab = "test_mixes", t_new = 1)
    session$setInputs(tf_name = "RP mix 1", tf_lot = "TM-0457", tf_exp = as.Date("2027-03-31"),
                      tf_comp = "uracil; toluene; naphthalene", tf_notes = "", tf_save = 1)
    tm <- lcqc_db_list(db, "test_mix")
    expect_identical(tm$lot_number, "TM-0457")
    e$db_navigate("registers", kind = "test_mix_lot", id = tm$test_mix_id, label = "RP mix 1 TM-0457", session = session)
    session$flushReact()
    expect_match(html_of(output$t_found), "TM-0457", fixed = TRUE)
    #retire the instrument with a reason
    session$setInputs(i_table_rows_selected = 1)
    session$setInputs(i_status = 1)
    session$setInputs(reason = "sold", rs_ok = 1)
    expect_identical(lcqc_db_list(db, "instrument", include_inactive = TRUE)$status, "retired")
  })
})

# ---- import wizard --------------------------------------------------------------------------------------------------------------------

test_that("import wizard: a ';' CSV with a Russian header, automatic mapping, check, import, rows not imported as CSV", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_test_seed(db)
  csv <- file.path(withr::local_tempdir(), "columns.csv")
  con <- file(csv, "w", encoding = "UTF-8")
  writeLines(c("\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440;SKU;Lot;Packed on",
               "C18-0100;P-001;L-001;01.12.2026", "C18-0101;P-001;L-001;02.12.2026", "C18-0001;P-001;L-001;02.12.2026",
               "C18-0102;NOPE;L-001;02.12.2026"), con)
  close(con)
  shiny::testServer(e$db_columns_server, args = db_page_args(), {
    db_page_open(e, session, db)
    session$setInputs(import = 1)
    expect_identical(db_modal_name(session), "import")
    session$setInputs(`import-what` = "columns")
    session$setInputs(`import-file` = data.frame(name = "columns.csv", size = file.size(csv), type = "text/csv",
                                                 datapath = csv))
    expect_match(html_of(output$`import-body`), "4 rows and 4 columns read", fixed = TRUE)
    session$setInputs(`import-next1` = 1)
    expect_match(html_of(output$`import-body`), "Serial number", fixed = TRUE)
    session$setInputs(`import-existing` = "skip", `import-check` = 1)
    expect_match(html_of(output$`import-body`), "Nothing is written yet.", fixed = TRUE)
    expect_identical(nrow(lcqc_db_list(db, "column", filters = list(serial = c("C18-0100", "C18-0101")))), 0L)
    session$setInputs(`import-go` = 1)
    expect_identical(nrow(lcqc_db_list(db, "column", filters = list(serial = c("C18-0100", "C18-0101")))), 2L)
    expect_match(html_of(output$`import-body`), "Imported: 2 new", fixed = TRUE)
    sk <- utils::read.csv(output$`import-skipped`, fileEncoding = "UTF-8-BOM", check.names = FALSE)
    expect_identical(nrow(sk), 2L)
    expect_true(all(nzchar(sk$reason)))
    expect_true(file.exists(output$`import-template`))
  })
})

# ---- the whole tab: navigation from the search box to a column card -----------------------------------------------------------------

test_that("the Database tab with its pages: a scanned serial opens the column card on the Columns page", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_test_seed(db)
  shiny::testServer(e$db_server, args = db_server_args(), {
    db_page_open(e, session, db)
    session$setInputs(page = "columns")
    session$setInputs(search_submit = "C18-0002")
    session$flushReact()
    expect_identical(session$userData$lcqc_db_modal, "column_card")
    expect_match(html_of(output$`columns-card`), "C18-0002", fixed = TRUE)
    session$setInputs(`columns-card_lot` = 1)
    expect_identical(session$userData$lcqc_db_nav()$page, "lots")
  })
})

# ---- i18n -------------------------------------------------------------------------------------------------------------------------

test_that("i18n: every text of the registry pages has EN/RU/TR; no English key has two RU or TR texts; unknown codes raw", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- db_app_test_env()
  i18n_dir <- file.path(shiny_app_dir, "www", "i18n")
  files <- setdiff(list.files(i18n_dir, "[.]json$"), "translation.json")
  entries <- do.call(rbind, lapply(files, function(f) {
    tr <- jsonlite::read_json(file.path(i18n_dir, f), simplifyVector = FALSE)$translation
    if (!length(tr)) return(NULL)
    one <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
    data.frame(file = f, en = vapply(tr, function(x) one(x$en), ""), ru = vapply(tr, function(x) one(x$ru), ""),
               tr = vapply(tr, function(x) one(x$tr), ""), stringsAsFactors = FALSE)
  }))
  mine <- entries[grepl("^zz_db", entries$file), , drop = FALSE]
  bad_lang <- is.na(mine$ru) | !nzchar(mine$ru) | is.na(mine$tr) | !nzchar(mine$tr)
  expect_false(any(bad_lang), info = paste(mine$en[bad_lang], collapse = " | "))
  #cross-file conflict (spec 6): an English key of a zz_db* file found in another file with another RU or TR text
  clash <- character(0)
  for (i in seq_len(nrow(mine))) {
    o <- entries[entries$en == mine$en[i] & entries$file != mine$file[i], , drop = FALSE]
    bad <- o[o$ru != mine$ru[i] | o$tr != mine$tr[i], , drop = FALSE]
    if (nrow(bad)) clash <- c(clash, paste0(mine$en[i], " (", mine$file[i], " vs ", paste(bad$file, collapse = ", "), ")"))
  }
  expect_length(unique(clash), 0)
  if (length(clash)) message("i18n conflicts: ", paste(unique(clash), collapse = " | "))
  #any English key found in several files (or twice in one) has one RU and one TR text: the merge keeps the first
  #file in alphabetical order, so a second text would never be shown and the wording would depend on file names
  multi <- vapply(split(entries, entries$en), function(x) length(unique(x$ru)) > 1 || length(unique(x$tr)) > 1, TRUE)
  expect_length(names(multi)[multi], 0)
  if (any(multi)) message("i18n keys with more than one RU or TR text: ", paste(names(multi)[multi], collapse = " | "))
  #every literal text of the WP3 pages is a key somewhere
  keys <- unique(entries$en)
  src <- c(file.path(shiny_app_dir, "utils", "db_pages.R"),
           file.path(shiny_app_dir, "server_modules",
                     paste0("db_", c("columns", "lots", "products", "registers", "settings", "import", "method_editor"),
                            "_server.R")),
           file.path(shiny_app_dir, "ui_modules", paste0("db_", c("columns", "lots", "products", "registers", "settings"), "_ui.R")))
  txt <- unlist(lapply(src, function(f) {
    code <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    m <- regmatches(code, gregexpr('\\b(trp?|i18n\\$t)\\(\\s*"((?:[^"\\\\]|\\\\.)*)"', code, perl = TRUE))[[1]]
    sub('"$', "", sub('^[^"]*"', "", m))
  }))
  txt <- unique(vapply(txt, function(s) eval(parse(text = paste0('"', s, '"'))), ""))
  labels <- unique(c(unlist(e$DB_CODE_LABELS), unname(e$DB_IMPORT_WHAT), unname(e$DB_IMPORT_FIELDS),
                     vapply(e$LCQC_DB_PAGES, `[[`, "", "label"), e$DB_PATTERN_HELP, e$DB_PATH_HELP,
                     e$DB_PEAK_SELECTOR_HELP))
  missing <- setdiff(c(txt, labels), keys)
  expect_length(missing, 0)
  if (length(missing)) message("Missing translations: ", paste(missing, collapse = " | "))
  #metric labels of the package map
  ml <- unique(lcqc::lcqc_metric_map()$label)
  expect_length(setdiff(ml, keys), 0)
  #a code this LCQC has no label for is shown raw, in grey
  b <- as.character(e$db_badge("lot", "released"))
  expect_match(b, "lcqc-db-raw", fixed = TRUE)
  expect_match(b, ">released<", fixed = TRUE)
  expect_identical(e$db_code_text("column", "recalled"), "recalled")
  #help files in three languages, keys in helpfiles.json
  hf <- jsonlite::read_json(file.path(i18n_dir, "helpfiles.json"))$translation
  for (k in c("db_registry_help", "db_admin_help")) {
    for (l in c("en", "ru", "tr")) {
      expect_true(file.exists(file.path(shiny_app_dir, "help_mds", paste0(k, "_", l, ".md"))), info = paste(k, l))
    }
    h <- Filter(function(x) identical(x$en, paste0(k, "_en")), hf)
    expect_length(h, 1)
    expect_identical(h[[1]]$tr, paste0(k, "_tr"))
  }
})

test_that(".db_io_dev_path(): only a source tree is loaded with load_all() in the background, never an installed lcqc", {
  skip_if_not_installed("pkgload")
  e <- db_app_test_env()
  withr::local_options(list(lcqc.db_io_dev = TRUE))
  # (this test run: lcqc loaded from its source tree)
  src <- getNamespaceInfo("lcqc", "path")
  expect_identical(e$.db_io_dev_path(src), src)
  # an installed package: folder R with lcqc.rdb, DESCRIPTION, Meta/package.rds (LCQC 1.4.0 and 1.5.0 took it for a source tree:
  # the background process then had an empty lcqc namespace and the database showed as offline)
  inst <- withr::local_tempdir()
  dir.create(file.path(inst, "R")); dir.create(file.path(inst, "Meta"))
  writeLines("Package: lcqc", file.path(inst, "DESCRIPTION"))
  file.create(file.path(inst, "R", c("lcqc", "lcqc.rdb", "lcqc.rdx")), file.path(inst, "Meta", "package.rds"))
  expect_null(e$.db_io_dev_path(inst))
  # the same with the source file but the installed marker
  file.create(file.path(inst, "R", "db_connect.R"))
  expect_null(e$.db_io_dev_path(inst))
  expect_null(e$.db_io_dev_path(NULL))
  withr::local_options(list(lcqc.db_io_dev = FALSE))
  expect_null(e$.db_io_dev_path(src))
})

test_that("db_bg_task(): a long task runs in its own background process; the result and the error class come back", {
  skip_on_cran()
  skip_if_no_db()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(list(lcqc.db_io_sync = FALSE, lcqc.db_io_dev = TRUE))   #(the process loads this source tree)
  db <- local_test_db()
  sess <- shiny::MockShinySession$new()
  e$db_app_init(sess, i18n = db_test_tr)
  sess$userData$lcqc_db(db)
  out <- new.env()
  pump <- function(until, max_s = 90) {
    t0 <- Sys.time()
    while (!until() && as.numeric(difftime(Sys.time(), t0, units = "secs")) < max_s) later::run_now(0.1)
    until()
  }
  e$db_bg_task(function(db) lcqc::lcqc_db_check(db, "quick"), list(db = db), session = sess,
               on_done = function(r) out$r <- r, on_error = function(cnd) out$err <- cnd)
  expect_identical(sess$userData$lcqc_db_modal, "progress")
  expect_true(pump(function() !is.null(out$r) || !is.null(out$err)))
  expect_null(out$err, info = if (!is.null(out$err)) conditionMessage(out$err))
  expect_identical(out$r$scope, "quick")
  expect_null(sess$userData$lcqc_db_modal)
  e$db_bg_task(function(db) stop(structure(class = c("lcqc_db_busy", "error", "condition"), list(message = "busy", call = NULL))),
               list(db = db), session = sess, on_error = function(cnd) out$err2 <- cnd)
  expect_true(pump(function() !is.null(out$err2)))
  expect_s3_class(out$err2, "lcqc_db_busy")
})

test_that("Lots: Edit shows the stored properties; a property emptied is removed; Add a property; Change status", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  lid <- lcqc_db_lot_save(db, list(lot_number = "L-7"), properties = data.frame(name = c("Carbon load (%)", "Pore size (A)"),
                                                                                  value_num = c(17.2, 100), unit = c("%", "A")))
  shiny::testServer(e$db_lots_server, args = db_page_args(), {
    db_page_open(e, session, db)
    e$db_navigate("lots", kind = "lot", id = lid, label = "L-7", session = session)
    session$flushReact()
    expect_match(html_of(output$detail), "Carbon load (%)", fixed = TRUE)
    session$setInputs(edit = 1)
    expect_identical(db_modal_name(session), "lot_edit")
    g <- html_of(output$lf_props)
    expect_match(g, 'value="17.2"', fixed = TRUE)
    expect_match(g, 'value="100"', fixed = TRUE)
    expect_identical(nrow(prop_rows()), 3L)
    #add a row: the typed values are kept
    session$setInputs(lp_name_3 = "Surface area", lp_value_3 = "310")
    session$setInputs(lf_more = 1)
    expect_identical(nrow(prop_rows()), 4L)
    expect_identical(prop_rows()$name[3], "Surface area")
    session$setInputs(lf_number = "L-7", lf_line = "", lf_kind = "media", lf_parent = "",
                      lp_name_1 = "Carbon load (%)", lp_value_1 = "17.5", lp_name_2 = "", lp_value_2 = "", lf_save = 1)
    pr <- lcqc_db_lot(db, lid)$properties
    expect_setequal(pr$name, c("Carbon load (%)", "Surface area"))
    expect_equal(pr$value_num[pr$name == "Carbon load (%)"], 17.5)
    #a new lot form starts with an empty grid
    session$setInputs(new = 1)
    expect_false(grepl("17.5", html_of(output$lf_props), fixed = TRUE))
    #status: open -> blocked with a reason
    session$setInputs(status = 1)
    expect_identical(db_modal_name(session), "lot_status")
    session$setInputs(status_to = "blocked", reason = "CoA out of specification", status_ok = 1)
    expect_identical(lcqc_db_get(db, "lot", lid)$status, "blocked")
    session$setInputs(history = 1)
    expect_identical(db_modal_name(session), "history")
  })
})

test_that("a missing database file: the problem card offers Restore... from the snapshots next to it", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(lcqc.db_snapshot_quiet_s = 0)
  db <- local_test_db()
  db_test_seed(db)
  snap <- lcqc::lcqc_db_backup(db)$file
  file.rename(db$path, paste0(db$path, ".lost"))
  withr::local_envvar(LCQC_DB_PATH = db$path)
  shiny::testServer(e$db_server, args = db_server_args(), {
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    ud <- session$userData
    expect_identical(ud$lcqc_db_state()$state, "missing")
    session$flushReact()
    expect_match(html_of(output$setup_card), "Restore...", fixed = TRUE)
    session$setInputs(restore_card = 1)
    expect_identical(ud$lcqc_db_modal, "restore")
    session$setInputs(rc_snap = snap, rc_other = "", rc_go = 1)
    expect_identical(ud$lcqc_db_state()$state, "ok", info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_match(ud$lcqc_db()$path, "lcqc-restored-", fixed = TRUE)
    expect_identical(nrow(lcqc_db_list(ud$lcqc_db(), "column")), 3L)
  })
})
