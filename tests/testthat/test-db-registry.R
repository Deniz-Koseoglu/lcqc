#Registry: lines, products, lots, columns, instruments, test mixes; statuses, shipping, attention, repack (spec 1.3, 3.2)

#A small registry built through the API. Returns ids.
reg_seed <- function(db) {
  line <- lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####", lot_pattern = "L-###"))
  method <- lcqc_db_method_save(db, "RP standard test")
  product <- lcqc_db_product_save(db, list(part_number = "50015-150", name = "C18 150 x 4.6", line = line,
                                           length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = method))
  lot <- lcqc_db_lot_save(db, list(lot_number = "L-001", line = line, manufactured_on = as.Date("2026-12-01")))
  cols <- lcqc_db_columns_add(db, sprintf("C18-%04d", 1:4), product, lot, packed_on = "2026-12-10",
                              station = "Station A", hardware_lot = "HW-7")
  list(line = line, method = method, product = product, lot = lot, columns = cols$column_id)
}

#Record an analysis with a verdict for a column (WP2's lcqc_db_record on a fake .lcqc file). Returns its id.
reg_analysis <- function(db, column_id, verdict = "pass") {
  db_rec(db, column = column_id, verdict = verdict)$analysis_id
}
reg_invalidate <- function(db, analysis_id, column_id) {
  lcqc_db_invalidate(db, analysis_id, reason = "wrong")
}

test_that("create, edit, get and list every registry table; events carry old and new values", {
  db <- local_test_db()
  ids <- reg_seed(db)
  p <- lcqc_db_get(db, "product", key = "50015\u2013150")
  expect_identical(p$part_number, "50015-150")
  expect_identical(p$default_method_id, as.integer(ids$method))
  expect_identical(p$row_version, 1L)
  lcqc_db_product_save(db, list(name = "C18 150 x 4.6 mm", pore_A = 100), id = ids$product, row_version = 1,
                       reason = "datasheet")
  p2 <- lcqc_db_get(db, "product", ids$product)
  expect_identical(p2$row_version, 2L)
  expect_identical(p2$pore_A, 100)
  h <- lcqc_db_history(db, "product", ids$product)
  expect_identical(h$action, c("create", "update"))
  d <- jsonlite::fromJSON(h$detail[2], simplifyVector = FALSE)
  expect_identical(d$name, list("C18 150 x 4.6", "C18 150 x 4.6 mm"))
  expect_identical(d$pore_A, list(NULL, 100L))
  #saving the same values writes nothing
  n <- nrow(lcqc_db_history(db, "product", ids$product))
  lcqc_db_product_save(db, list(name = "C18 150 x 4.6 mm"), id = ids$product)
  expect_identical(nrow(lcqc_db_history(db, "product", ids$product)), n)
  #instruments and test mixes
  i <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-2 (Nexera)", model = "Nexera X2",
                                                    match_text = "Nexera\n  nexera \n"))
  expect_identical(lcqc_db_get(db, "instrument", i)$match_text, "Nexera\nnexera")
  tm <- lcqc_db_register_save(db, "test_mix", list(name = "RP mix 1", lot_number = "TM-0457", expires_on = "2027-03-31"))
  expect_identical(lcqc_db_get(db, "test_mix", key = "tm-0457")$test_mix_id, as.integer(tm))
  expect_error(lcqc_db_register_save(db, "test_mix", list(name = "rp MIX 1", lot_number = "tm-0457")),
               class = "lcqc_db_duplicate")
  lcqc_db_register_save(db, "test_mix", list(name = "RP mix 1", lot_number = "TM-0458", expires_on = "2020-01-01"))
  expect_identical(as.integer(lcqc_db_list(db, "test_mix")$expired), c(0L, 1L))
  #lot with properties; property removed when given without values
  lcqc_db_lot_save(db, list(notes = "CoA attached"), id = "L-001",
                   properties = data.frame(name = c("psd_d50_um", "carbon_pct"), value_num = c(5.1, 18.2),
                                           unit = c("um", "%")))
  lcqc_db_lot_save(db, list(), id = "L-001", properties = list(carbon_pct = NA, surface_area_m2g = 310))
  props <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT name, value_num FROM lot_property ORDER BY name"))
  expect_identical(props$name, c("psd_d50_um", "surface_area_m2g"))
  #lists and filters
  cl <- lcqc_db_list(db, "column", list(lot = "L-001", station = "station a", hardware_lot = "hw-7"))
  expect_identical(cl$serial, sprintf("C18-%04d", 1:4))
  expect_identical(unique(cl$part_number), "50015-150")
  expect_identical(nrow(lcqc_db_list(db, "column", list(packed_from = "2026-12-11"))), 0L)
  expect_identical(nrow(lcqc_db_list(db, "product", list(line_id = ids$line))), 1L)
  expect_error(lcqc_db_list(db, "product", list(nonsense = 1)), "Unknown filter")
  expect_error(lcqc_db_get(db, "column", key = "C18-9999"), class = "lcqc_db_not_found")
  #a child lot is included in its parent's column list
  child <- lcqc_db_lot_save(db, list(lot_number = "L-002", parent_lot = "L-001", kind = "packing", line = ids$line))
  lcqc_db_columns_add(db, "C18-0005", ids$product, child)
  expect_identical(nrow(lcqc_db_list(db, "column", list(lot = "L-001"))), 5L)
  expect_identical(nrow(lcqc_db_list(db, "column", list(lot = "L-002"))), 1L)
  #search kinds
  expect_identical(lcqc_db_search(db, "c18\u20110003")$kind, "serial")
  expect_identical(lcqc_db_search(db, "l-001")$kind, "lot")
  expect_identical(lcqc_db_search(db, "50015-150")$kind, "part_number")
  expect_identical(lcqc_db_search(db, "HW-7")$kind, "hardware_lot")
  expect_identical(lcqc_db_search(db, "tm-0457")$kind, "test_mix_lot")
  expect_identical(nrow(lcqc_db_search(db, "C18-")), 5L)
  expect_identical(nrow(lcqc_db_search(db, "  ")), 0L)
})

test_that("duplicates name the existing record; row_version conflicts are refused", {
  db <- local_test_db()
  ids <- reg_seed(db)
  e <- lcqc_db_columns_add(db, "c18-0001", ids$product, ids$lot)
  expect_identical(e$problem, "exists")
  e <- expect_error(lcqc_db_product_save(db, list(part_number = "50015\u2013150")), class = "lcqc_db_duplicate")
  expect_identical(e$existing$part_number, "50015-150")
  expect_match(conditionMessage(e), "already exists, created by TESTDOM")
  e <- expect_error(lcqc_db_line_save(db, list(name = "c18 CLASSIC")), class = "lcqc_db_duplicate")
  expect_identical(e$existing$line_id, as.integer(ids$line))
  e <- expect_error(lcqc_db_column_save(db, list(serial = "C18-0002"), id = "C18-0001", row_version = 1),
                    class = "lcqc_db_duplicate")
  #lost update: two forms filled from row_version 1
  lcqc_db_lot_save(db, list(material = "Silica A"), id = ids$lot, row_version = 1)
  e <- expect_error(lcqc_db_lot_save(db, list(material = "Silica B"), id = ids$lot, row_version = 1),
                    class = "lcqc_db_conflict")
  expect_identical(e$current$material, "Silica A")
  expect_identical(lcqc_db_get(db, "lot", ids$lot)$material, "Silica A")
  expect_error(lcqc_db_set_status(db, "lot", ids$lot, "closed", row_version = 1), class = "lcqc_db_conflict")
})

test_that("every manual transition is allowed through the API and every other pair refused", {
  db <- local_test_db()
  ids <- reg_seed(db)
  tr <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM status_transition"))
  #records (product): active <-> retired with a reason
  expect_error(lcqc_db_set_status(db, "product", ids$product, "retired"), class = "lcqc_db_reason_needed")
  lcqc_db_set_status(db, "product", ids$product, "retired", reason = "discontinued")
  expect_error(lcqc_db_columns_add(db, "C18-0009", ids$product, ids$lot), class = "lcqc_db_rule")
  expect_identical(tryCatch(lcqc_db_columns_add(db, "C18-0009", ids$product, ids$lot), error = function(e) e$code),
                   "product_retired")
  lcqc_db_set_status(db, "product", "50015-150", "active", reason = "back")
  expect_error(lcqc_db_set_status(db, "product", ids$product, "void", reason = "x"), class = "lcqc_db_transition")
  #lots: every manual pair from every status
  lots <- tr[tr$entity == "lot" & tr$from_status != "", ]
  for (st in c("open", "blocked", "closed")) {
    for (to in setdiff(c("open", "blocked", "closed"), st)) {
      l <- lcqc_db_lot_save(db, list(lot_number = paste0("L-", st, "-", to)), accept_pattern = TRUE)
      path <- switch(st, open = character(), blocked = "blocked", closed = "closed")
      for (p in path) lcqc_db_set_status(db, "lot", l, p, reason = "setup")
      ok <- any(lots$from_status == st & lots$to_status == to)
      if (ok) {
        expect_no_error(lcqc_db_set_status(db, "lot", l, to, reason = "test"))
        expect_identical(lcqc_db_get(db, "lot", l)$status, to)
      } else {
        expect_error(lcqc_db_set_status(db, "lot", l, to, reason = "test"), class = "lcqc_db_transition")
      }
    }
  }
  #columns: manual pairs only; auto / ship / repack pairs are refused here
  for (to in c("in_test", "passed", "failed", "shipped", "returned")) {
    expect_error(lcqc_db_set_status(db, "column", "C18-0001", to, reason = "x"), class = "lcqc_db_transition")
  }
  expect_error(lcqc_db_set_status(db, "column", "C18-0001", "scrapped"), class = "lcqc_db_reason_needed")
  lcqc_db_set_status(db, "column", "C18-0001", "scrapped", reason = "cracked bed")
  for (to in c("packed", "void", "passed")) {
    expect_error(lcqc_db_set_status(db, "column", "C18-0001", to, reason = "x"), class = "lcqc_db_transition")
  }
  #void only without analyses
  reg_analysis(db, ids$columns[2], verdict = NA)
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'packed' WHERE column_id = ?", params = list(ids$columns[2]))
  })
  e <- expect_error(lcqc_db_set_status(db, "column", "C18-0002", "void", reason = "typo"), class = "lcqc_db_rule")
  expect_identical(e$code, "void_with_analyses")
  lcqc_db_set_status(db, "column", "C18-0003", "void", reason = "mistyped serial")
  ev <- lcqc_db_history(db, "column", "C18-0003")
  expect_identical(ev$action[nrow(ev)], "status")
  expect_identical(c(ev$from_status[nrow(ev)], ev$to_status[nrow(ev)], ev$reason[nrow(ev)]),
                   c("packed", "void", "mistyped serial"))
  expect_identical(lcqc_db_allowed_status(db, "column", "void")$to_status, character())
})

test_that("blocked lots need a reason, closed lots refuse new columns", {
  db <- local_test_db()
  ids <- reg_seed(db)
  parent <- lcqc_db_lot_save(db, list(lot_number = "L-100", line = ids$line))
  child <- lcqc_db_lot_save(db, list(lot_number = "L-101", line = ids$line, parent_lot = parent))
  lcqc_db_set_status(db, "lot", parent, "blocked", reason = "QC hold")
  expect_error(lcqc_db_columns_add(db, "C18-0100", ids$product, child), class = "lcqc_db_reason_needed")
  r <- lcqc_db_columns_add(db, "C18-0100", ids$product, child, reason = "released by QA")
  expect_true(r$ok)
  lcqc_db_set_status(db, "lot", ids$lot, "closed")
  e <- expect_error(lcqc_db_columns_add(db, "C18-0101", ids$product, ids$lot), class = "lcqc_db_rule")
  expect_identical(e$code, "lot_closed")
  expect_error(lcqc_db_columns_add(db, "C18-0101", ids$product, "L-404"), class = "lcqc_db_not_found")
})

test_that("ship: passed only, lot and parent not blocked, a returned column needs a reason", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- local_test_db()
  ids <- reg_seed(db)
  reg_analysis(db, ids$columns[1], "pass")
  reg_analysis(db, ids$columns[2], "fail")
  reg_analysis(db, ids$columns[3], "pass")
  r <- lcqc_db_ship(db, c("C18-0001", "C18-0002", "C18-0004", "C18-0404", "c18-0001"), "ORD-1",
                    shipped_on = "2026-12-20")
  expect_identical(r$ok, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(r$problem, c(NA, "not_passed", "not_passed", "not_found", "duplicate_input"))
  expect_identical(lcqc_db_ship(db, "C18-0001", "ORD-1b")$problem, "already_shipped")
  expect_error(lcqc_db_ship(db, "C18-0003", " "), "order reference")
  lcqc_db_set_status(db, "lot", ids$lot, "blocked", reason = "complaint")
  expect_identical(lcqc_db_ship(db, "C18-0003", "ORD-2")$problem, "lot_blocked")
  lcqc_db_set_status(db, "lot", ids$lot, "open", reason = "cleared")
  #blocked parent lot
  parent <- lcqc_db_lot_save(db, list(lot_number = "L-200", line = ids$line))
  lcqc_db_lot_save(db, list(parent_lot = parent), id = ids$lot)
  lcqc_db_set_status(db, "lot", parent, "blocked", reason = "hold")
  expect_identical(lcqc_db_ship(db, "C18-0003", "ORD-2")$problem, "lot_blocked")
  lcqc_db_set_status(db, "lot", parent, "open", reason = "cleared")
  expect_true(lcqc_db_ship(db, "C18-0003", "ORD-2")$ok)
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_identical(c(c1$status, c1$order_ref, c1$shipped_on), c("shipped", "ORD-1", "2026-12-20"))
  ev <- lcqc_db_history(db, "column", "C18-0001")
  expect_identical(ev$action[nrow(ev)], "ship")
  expect_false(is.na(ev$analysis_id[nrow(ev)]))
  #a returned column ships again only with a reason
  lcqc_db_return(db, "C18-0001", returned_on = "2026-12-22", return_ref = "RMA-1", reason = "leaking fitting")
  expect_identical(lcqc_db_ship(db, "C18-0001", "ORD-3")$problem, "reason_needed")
  expect_true(lcqc_db_ship(db, "C18-0001", "ORD-3", reason = "fitting replaced, retested")$ok)
})

test_that("ship O1, return with RMA R1, re-ship O2: both shipments kept and searchable; undo keeps the row", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- local_test_db()
  ids <- reg_seed(db)
  reg_analysis(db, ids$columns[1], "pass")
  lcqc_db_ship(db, "C18-0001", "O1", shipped_on = "2026-12-01")
  expect_error(lcqc_db_return(db, "C18-0001", return_ref = "R1"), class = "lcqc_db_reason_needed")
  expect_error(lcqc_db_return(db, "C18-0001", returned_on = "2026-11-01", return_ref = "R1", reason = "x"),
               class = "lcqc_db_rule")
  lcqc_db_return(db, "C18-0001", returned_on = "2026-12-05", return_ref = "R1", reason = "high back pressure")
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_identical(c1$status, "returned")
  expect_true(is.na(c1$order_ref))
  lcqc_db_ship(db, "C18-0001", "O2", shipped_on = "2026-12-10", reason = "repaired")
  sh <- lcqc_db_column(db, "C18-0001")$shipments
  expect_identical(sh$order_ref, c("O1", "O2"))
  expect_identical(sh$return_ref, c("R1", NA))
  expect_identical(sh$return_reason, c("high back pressure", NA))
  for (o in c("O1", "o2")) expect_identical(lcqc_db_list(db, "column", list(order_ref = o))$serial, "C18-0001")
  expect_identical(lcqc_db_search(db, "o1")$kind, "order_ref")
  expect_identical(lcqc_db_search(db, "r1")$kind, "return_ref")
  #a second open shipment is refused by the database itself
  expect_error(lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO shipment (column_id, order_ref, order_key, shipped_on, shipped_by, created_at,
                         created_by) VALUES (?, 'O3', 'o3', '2026-12-11', 'x', ?, 'x')",
                   params = list(ids$columns[1], ctx$at))
  }), class = "lcqc_db_duplicate")
  #undo shipping: the row stays, marked; the column is passed again
  expect_error(lcqc_db_unship(db, "C18-0001"), class = "lcqc_db_reason_needed")
  lcqc_db_unship(db, "C18-0001", reason = "entered by mistake")
  sh <- lcqc_db_column(db, "C18-0001")$shipments
  expect_identical(nrow(sh), 2L)
  expect_false(is.na(sh$undone_at[2]))
  expect_identical(sh$undo_reason[2], "entered by mistake")
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_identical(c(c1$status, c1$order_ref), c("passed", NA))
  expect_identical(lcqc_db_list(db, "column", list(order_ref = "O2"))$serial, "C18-0001")
  #the return is a status change only through lcqc_db_set_status -> lcqc_db_return
  lcqc_db_ship(db, "C18-0001", "O4")
  lcqc_db_set_status(db, "column", "C18-0001", "returned", reason = "complaint")
  expect_identical(lcqc_db_get(db, "column", key = "C18-0001")$status, "returned")
  expect_identical(lcqc_db_read(db, function(con) .lcqc_db_chain_verify(con))$problem, character())
})

test_that("attention: set when the release basis of a shipped column changes; resolve needs a reason", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- local_test_db()
  ids <- reg_seed(db)
  a0 <- reg_analysis(db, ids$columns[1], "pass")
  a1 <- reg_analysis(db, ids$columns[1], "pass")
  lcqc_db_ship(db, "C18-0001", "O1")
  expect_error(lcqc_db_attention_resolve(db, "C18-0001", reason = "x"), class = "lcqc_db_rule")
  #the release basis (a1) is invalidated: a0 decides now
  reg_invalidate(db, a1, ids$columns[1])
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_identical(c(c1$status, c1$attention), c("shipped", "release_basis_changed"))
  expect_identical(lcqc_db_list(db, "column", list(attention = TRUE))$serial, "C18-0001")
  expect_identical(lcqc_db_ship(db, "C18-0001", "O2")$problem, "already_shipped")
  expect_error(lcqc_db_attention_resolve(db, "C18-0001"), class = "lcqc_db_reason_needed")
  lcqc_db_attention_resolve(db, "C18-0001", reason = "customer informed, column replaced")
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_true(is.na(c1$attention))
  ev <- lcqc_db_history(db, "column", "C18-0001")
  expect_identical(utils::tail(ev$action, 2), c("attention", "attention_resolved"))
  #nothing changed since: an unrelated recompute does not flag it again
  lcqc_db_write(db, function(con, ctx) .lcqc_db_column_recompute(con, ctx, ids$columns[1]))
  expect_true(is.na(lcqc_db_get(db, "column", key = "C18-0001")$attention))
  #a new analysis cannot be saved for a shipped column
  expect_error(reg_analysis(db, ids$columns[1], "fail"), class = "lcqc_db_transition")
  #a further change of the accepted release basis (a verdict change of the deciding analysis) flags it again
  lcqc_db_set_verdict(db, a0, "fail", reason = "re-evaluated")
  expect_identical(lcqc_db_get(db, "column", key = "C18-0001")$attention, "release_basis_changed")
  #attention blocks shipping a returned column
  lcqc_db_return(db, "C18-0001", reason = "complaint")
  lcqc_db_set_verdict(db, a0, "pass", reason = "re-evaluated again")
  expect_identical(lcqc_db_get(db, "column", key = "C18-0001")$status, "returned")
  expect_identical(lcqc_db_ship(db, "C18-0001", "O3", reason = "x")$problem, "attention")
})

test_that("repack keeps the serial; reason required; returned or failed only", {
  db <- local_test_db()
  ids <- reg_seed(db)
  expect_error(lcqc_db_repack(db, "C18-0001", reason = "x"), class = "lcqc_db_transition")
  reg_analysis(db, ids$columns[1], "fail")
  expect_error(lcqc_db_repack(db, "C18-0001"), class = "lcqc_db_reason_needed")
  lot2 <- lcqc_db_lot_save(db, list(lot_number = "L-002", line = ids$line))
  lcqc_db_repack(db, "C18-0001", reason = "bed collapsed, repacked", lot = "L-002", packed_on = "2026-12-21",
                 station = "Station B")
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_identical(c(c1$status, c1$packed_on, c1$packing_station), c("packed", "2026-12-21", "Station B"))
  expect_identical(c1$lot_id, as.integer(lot2))
  ev <- lcqc_db_history(db, "column", "C18-0001")
  last <- ev[nrow(ev), ]
  expect_identical(c(last$action, last$from_status, last$to_status), c("repack", "failed", "packed"))
  expect_identical(jsonlite::fromJSON(last$detail)$lot_id, c(as.integer(ids$lot), as.integer(lot2)))
  #a new passing test after the repack decides
  reg_analysis(db, ids$columns[1], "pass")
  expect_identical(lcqc_db_get(db, "column", key = "C18-0001")$status, "passed")
})

test_that("editing a product with columns or a column with analyses needs a reason; the column card", {
  db <- local_test_db()
  ids <- reg_seed(db)
  expect_error(lcqc_db_product_save(db, list(phase = "C18, endcapped"), id = ids$product),
               class = "lcqc_db_reason_needed")
  lcqc_db_product_save(db, list(phase = "C18, endcapped"), id = ids$product, reason = "datasheet")
  lcqc_db_column_save(db, list(notes = "first\nsecond"), id = "C18-0002", row_version = 1)
  reg_analysis(db, ids$columns[2], "pass")
  rv <- lcqc_db_get(db, "column", key = "C18-0002")$row_version
  expect_error(lcqc_db_column_save(db, list(packed_by = "AK"), id = "C18-0002", row_version = rv),
               class = "lcqc_db_reason_needed")
  lcqc_db_column_save(db, list(packed_by = "AK", serial = "C18-0012"), id = "C18-0002", row_version = rv,
                      reason = "typo in serial")
  card <- lcqc_db_column(db, "c18-0012")
  #(certificates and requests: LCQC 1.4.0, design/phase3_certificates_spec.md 7.1)
  expect_named(card, c("column", "product", "line", "lot", "shipments", "analyses", "documents", "events",
                       "allowed_status", "certificates", "requests"))
  expect_identical(card$column$notes, "first\nsecond")
  expect_identical(card$column$latest_verdict, "pass")
  expect_true(card$analyses$deciding)
  expect_true(card$analyses$current)
  expect_identical(card$line$name, "C18 classic")
  expect_true("shipped" %in% card$allowed_status$to_status)
  expect_false("void" %in% card$allowed_status$to_status)
  #the record hash follows the serial edit (the manifest names the serial), with old and new hash in the event
  chk <- lcqc_db_check(db, "full")
  expect_identical(nrow(chk$problems[chk$problems$check %in% c("records", "chain", "sqlite"), ]), 0L)
  ev <- lcqc_db_history(db, "column", "C18-0012")
  d <- jsonlite::fromJSON(ev$detail[ev$action == "update"][2], simplifyVector = FALSE)
  expect_identical(d$serial, list("C18-0002", "C18-0012"))
  expect_length(d$record_sha256[[1]], 2L)
})

test_that("Phase 3 fields: storage solvent and USP class of products, qualification of instruments, in saves and imports", {
  db <- local_test_db()
  p <- lcqc_db_product_save(db, list(part_number = "P-1", storage_solvent = "  ACN/water 65:35 ", usp_class = "L1"))
  row <- lcqc_db_get(db, "product", p)
  expect_identical(row$storage_solvent, "ACN/water 65:35")
  expect_identical(row$usp_class, "L1")
  lcqc_db_product_save(db, list(usp_class = "L7"), id = p, row_version = row$row_version)
  expect_identical(lcqc_db_get(db, "product", p)$usp_class, "L7")
  i <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-9", qualified_until = as.Date("2027-06-30"),
                                                    qualification_ref = "OQ-2026-014"))
  row <- lcqc_db_get(db, "instrument", i)
  expect_identical(row$qualified_until, "2027-06-30")
  expect_identical(row$qualification_ref, "OQ-2026-014")
  expect_db_error(lcqc_db_register_save(db, "instrument", list(qualified_until = "30.06.2027"), id = i), "lcqc_db_rule",
                  "date")
  expect_error(lcqc_db_register_save(db, "test_mix", list(name = "M", lot_number = "1", qualified_until = "2027-01-01")),
               "Unknown field")
  #the import mapping and the import
  m <- lcqc_import_mapping(c("Part number", "USP class", "Shipping solvent"), "products")
  expect_identical(m[c("part_number", "usp_class", "storage_solvent")],
                   c(part_number = "Part number", usp_class = "USP class", storage_solvent = "Shipping solvent"))
  m <- lcqc_import_mapping(c("Name", "Qualified until", "Qualification report"), "instruments")
  expect_identical(m[c("name", "qualified_until", "qualification_ref")],
                   c(name = "Name", qualified_until = "Qualified until", qualification_ref = "Qualification report"))
  r <- lcqc_db_import(db, data.frame(`Part number` = "P-2", `USP class` = "L11", `Shipping solvent` = "methanol",
                                     check.names = FALSE), "products", dry_run = FALSE)
  expect_identical(r$action, "create")
  row <- lcqc_db_get(db, "product", key = "P-2")
  expect_identical(c(row$usp_class, row$storage_solvent), c("L11", "methanol"))
  r <- lcqc_db_import(db, data.frame(Name = "HPLC-10", `Qualified until` = "2027-03-31", `Qualification report` = "PQ-7",
                                     check.names = FALSE), "instruments", dry_run = FALSE)
  row <- lcqc_db_get(db, "instrument", key = "HPLC-10")
  expect_identical(c(row$qualified_until, row$qualification_ref), c("2027-03-31", "PQ-7"))
  expect_identical(lcqc_db_import(db, data.frame(Name = "HPLC-11", `Qualified until` = "soon", check.names = FALSE),
                                  "instruments")$action, "error")
})

test_that("lot properties keep their history: every replaced or removed value goes to lot_property_history", {
  db <- local_test_db()
  l <- lcqc_db_lot_save(db, list(lot_number = "L-1"), properties = list(carbon_pct = 17.2, pore_size_A = 100))
  lcqc_db_lot_save(db, list(), id = l, properties = data.frame(name = "carbon_pct", value_num = 17.5, unit = "%"),
                   reason = "CoA corrected")
  lcqc_db_lot_save(db, list(), id = l, properties = list(pore_size_A = NA), reason = "not measured")
  h <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT name, value_num, change, changed_by FROM
                                                            lot_property_history WHERE lot_id = ? ORDER BY changed_at, name",
                                                     params = list(l)))
  expect_identical(h$name, c("carbon_pct", "pore_size_A"))
  expect_identical(h$value_num, c(17.2, 100))
  expect_identical(h$change, c("update", "delete"))
  expect_identical(h$changed_by[1], "TESTDOM\\tester")
  cur <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT name, value_num FROM lot_property WHERE lot_id = ?",
                                                       params = list(l)))
  expect_identical(cur$value_num, 17.5)
})
