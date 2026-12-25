#The Trends page of Phase 6 (WP E1; design/phase6_trending_exports_testmixes_spec.md 2.5) and its links from the
#Products, Lots and Analyses pages: shiny::testServer only (no browser). Fixture: the registry of helper-db.R and the
#test-mix method of helper-p3.R with a release specification of the retention time of naphthalene (5.90 to 6.10 min),
#ten tested columns of P-150 in the lots L-A and L-A1 (as cc_fixture() of test-db-trend.R).

html_of <- function(x) as.character(x$html %||% x)
plot_txt <- function(x) paste(as.character(unlist(x)), collapse = " ")

tr_t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
tr_shifts <- c(0, 0.01, -0.01, 0.005, 0, -0.005, 0.01, 0.0168, -0.01, 0.02)
trends_fixture <- function(db) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rt", scope = "peak", peak = "naphthalene", lower = 5.90,
                                                    upper = 6.10, decimals = 2L))
  lcqc_db_product_save(db, list(default_method = fm$method), id = r$products[["P150"]], reason = "test mix method")
  lcqc_db_columns_add(db, sprintf("C18-%04d", 10:12), product = r$products[["P150"]], lot = r$lots[["A"]])
  lcqc_db_columns_add(db, sprintf("C18-%04d", 13:16), product = r$products[["P150"]], lot = r$lots[["A1"]])
  serials <- c(sprintf("C18-%04d", 1:3), sprintf("C18-%04d", 10:16))
  a <- vapply(seq_along(serials), function(k) {
    as.integer(rec_testmix(db, serials[k], method_version = v, run_values = list(bp = 150), shift = tr_shifts[k],
                           injected_at = format(tr_t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                           saved_at = tr_t0 + k * 600)$analysis_id)
  }, integer(1))
  list(r = r, fm = fm, v = v, a = a, serials = serials, values = 6 * (1 + tr_shifts), pid = as.numeric(r$products[["P150"]]))
}
tr_events <- function(db) {
  lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT entity, action, reason, detail FROM event ORDER BY event_id"))
}
test_that("Trends: charts from the specifications; the rt chart of naphthalene with I and MR charts, capability, lots, rule hits and CSV", {
  skip_if_no_db()
  skip_if_not_installed("plotly")
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  f <- trends_fixture(db)
  shiny::testServer(e$db_trends_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    session$setInputs(product = as.character(f$pid))
    expect_identical(prod(), f$pid)
    expect_length(charts(), 0L)
    expect_match(html_of(output$charts), "No charts yet", fixed = TRUE)
    expect_match(html_of(output$help), "db_trends_help_en", fixed = TRUE)
    #one chart per release specification of the approved version (peak, pair and column scopes), none twice
    session$setInputs(preset = 1)
    cs <- charts()
    expect_gte(length(cs), 5L)
    expect_false(any(vapply(cs, function(x) isTRUE(x$saved), TRUE)))
    rt <- Filter(function(x) identical(x$metric, "rt") && identical(x$peak_lineage, "L-nap"), cs)
    expect_length(rt, 1L)
    rs <- Filter(function(x) identical(x$metric, "Rs_USP"), cs)
    expect_identical(c(rs[[1]]$peak_lineage, rs[[1]]$peak2_lineage), c("L-tol", "L-nap"))
    session$setInputs(preset = 2)
    expect_identical(length(charts()), length(cs))
    expect_match(html_of(output$charts), "not saved", fixed = TRUE)
    #the rt chart: one point per column in test order, the method's specification, trial limits
    session$setInputs(pick = rt[[1]]$uid)
    x <- cc()
    expect_s3_class(x, "lcqc_control_chart")
    expect_identical(x$points$serial, f$serials)
    expect_equal(x$points$value, f$values)
    expect_equal(c(x$spec$lower, x$spec$upper), c(5.90, 6.10))
    h <- html_of(output$head)
    expect_match(h, "P-150", fixed = TRUE)
    expect_match(h, "Trial limits", fixed = TRUE)
    expect_match(h, "naphthalene", fixed = TRUE)
    #plotly: hover with serial, lot and A-number; limits and specification lines; MR chart
    ip <- plot_txt(output$i_plot)
    for (s in c("C18-0001", "L-A1", sprintf("A-%06d", f$a[1]), "UCL", "LSL", "USL")) expect_match(ip, s, fixed = TRUE)
    expect_match(plot_txt(output$mr_plot), "Moving range chart", fixed = TRUE)
    fig <- e$db_trend_cc_figure(x, "en", hl_lot = f$r$lots[["A1"]])
    expect_s3_class(fig, "plotly")
    #capability (10 points: shown, marked few points), lot table with the two lots
    cp <- html_of(output$cap)
    expect_match(cp, "Process capability index Cpk", fixed = TRUE)
    lt <- html_of(output$lots)
    expect_match(lt, "L-A1", fixed = TRUE)
    expect_match(lt, "SD between lots", fixed = TRUE)
    expect_match(html_of(output$hits), "Run rule signals", fixed = TRUE)
    #a rule-hit row opens the analysis on the Analyses page
    session$setInputs(hit = f$a[8])
    nav <- session$userData$lcqc_db_nav()
    expect_identical(c(nav$page, nav$kind), c("analyses", "analysis"))
    expect_equal(nav$id, f$a[8])
    #one point per lot
    session$setInputs(kind = "lots")
    expect_identical(cc()$chart, "lots")
    expect_identical(nrow(cc()$points), 2L)
    #without failed columns (C18-0016, rt 6.12 > 6.10), within the test days
    session$setInputs(kind = "columns", failed = FALSE, from = as.Date("2026-12-20"), to = as.Date("2026-12-20"))
    expect_identical(cc()$points$serial, f$serials[-10])
    session$setInputs(from = as.Date("2026-12-21"), to = as.Date(NA))
    expect_identical(nrow(cc()$points), 0L)
    session$setInputs(failed = TRUE, from = as.Date(NA))
    expect_identical(nrow(cc()$points), 10L)
    #CSV: the points with the flag and the limits
    csv <- utils::read.csv(output$csv, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    expect_identical(nrow(csv), 10L)
    expect_true(all(c("serial", "lot_number", "a_number", "value", "flag", "rules", "ooc", "oos", "center", "ucl", "lcl",
                      "lsl", "usl", "limits") %in% names(csv)))
    expect_identical(unique(csv$limits), "trial")
    #Add chart: k_ratio needs a second peak; a column metric none
    session$setInputs(add = 1)
    session$setInputs(add_metric = "k_ratio", add_peak = "L-tol", add_peak2 = "", add_ok = 1)
    expect_match(alerts()[[length(alerts())]]$text, "k_ratio needs a second peak.", fixed = TRUE)
    session$setInputs(add_peak2 = "L-nap", add_ok = 2)
    expect_identical(cur()$metric, "k_ratio")
    expect_identical(c(cur()$peak_lineage, cur()$peak2_lineage), c("L-tol", "L-nap"))
    expect_true(all(cc()$points$value > 1))
    expect_match(html_of(output$charts), "k(naphthalene) / k(toluene)", fixed = TRUE)
    #a chart not saved is removed without a reason
    n <- length(charts())
    session$setInputs(remove = 1)
    expect_identical(length(charts()), n - 1L)
  })
})

test_that("Trends: Set limits (a point left out, reason) and Clear limits write the saved chart with a database event; read-only shows trial limits and refuses", {
  skip_if_no_db()
  skip_if_not_installed("plotly")
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  f <- trends_fixture(db)
  shiny::testServer(e$db_trends_server, args = p3_page_args(), {
    p3_open(e, session, db)
    alerts <- db_test_alerts(session)
    ud <- session$userData
    session$setInputs(product = as.character(f$pid))
    session$setInputs(add = 1)
    session$setInputs(add_metric = "rt", add_peak = "L-nap", add_peak2 = "", add_ok = 1)
    uid <- cur()$uid
    x <- cc()
    n_ev <- nrow(tr_events(db))
    session$setInputs(set_limits = 1)
    expect_identical(ud$lcqc_db_modal, "trend_limits")
    #no reason: refused by the package, nothing written
    session$setInputs(lim_excl = x$points$uid[2], reason = "", limits_ok = 1)
    expect_identical(nrow(tr_events(db)), n_ev)
    expect_gt(length(alerts()), 0L)
    session$setInputs(reason = "baseline: the first ten columns", limits_ok = 2)
    ev <- tr_events(db)
    expect_identical(nrow(ev), n_ev + 1L)
    expect_identical(ev$entity[nrow(ev)], "database")
    expect_identical(ev$reason[nrow(ev)], "baseline: the first ten columns")
    expect_match(ev$detail[nrow(ev)], '"limits":"set"', fixed = TRUE)
    s <- lcqc_db_trend_charts(db, "P-150")$charts
    expect_length(s, 1L)
    expect_identical(s[[1]]$uid, uid)
    expect_identical(s[[1]]$limits$n, 9L)
    expect_identical(s[[1]]$limits$excluded[[1]]$uid, x$points$uid[2])
    expect_identical(s[[1]]$limits$baseline_uids, x$points$uid[-2])
    expect_true(isTRUE(charts()[[1]]$saved))
    expect_true(isTRUE(cc()$limits$frozen))
    expect_true(cc()$points$excluded[2])
    h <- html_of(output$head)
    expect_match(h, "Fixed limits", fixed = TRUE)
    expect_match(h, "baseline: the first ten columns", fixed = TRUE)
    expect_match(html_of(output$charts), "fa-lock", fixed = TRUE)
    expect_identical(unique(utils::read.csv(output$csv, fileEncoding = "UTF-8-BOM")$limits), "fixed")
    #PDF report of the product's charts (lcqc_trend_report(); needs R's cairo graphics)
    if (isTRUE(capabilities("cairo"))) {
      pdf <- output$pdf
      expect_true(file.exists(pdf))
      expect_identical(readBin(pdf, "raw", 4L), charToRaw("%PDF"))
    }
    #Clear limits
    session$setInputs(clear_limits = 1)
    expect_identical(ud$lcqc_db_modal, "trend_clear")
    session$setInputs(reason = "new resin supplier", clear_ok = 1)
    expect_null(lcqc_db_trend_charts(db, "P-150")$charts[[1]]$limits)
    ev <- tr_events(db)
    expect_identical(nrow(ev), n_ev + 2L)
    expect_match(ev$detail[nrow(ev)], '"limits":"cleared"', fixed = TRUE)
    expect_false(isTRUE(cc()$limits$frozen))
    #Remove chart (saved: reason)
    session$setInputs(remove = 1)
    expect_identical(ud$lcqc_db_modal, "trend_remove")
    session$setInputs(reason = "not needed", remove_ok = 1)
    expect_length(lcqc_db_trend_charts(db, "P-150")$charts, 0L)
    expect_length(charts(), 0L)
  })
  #a read-only database: the saved limits are not used (trial limits), the write buttons are off and refuse
  cc0 <- lcqc_db_control_chart(db, "P-150", "rt", list(by = "named", lineage = "L-nap"))
  lcqc_db_trend_charts(db, "P-150", list(metric = "rt", peak_lineage = "L-nap", limits = cc0$freeze), reason = "set")
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  shiny::testServer(e$db_trends_server, args = p3_page_args(), {
    p3_open(e, session, ro, state = "readonly")
    alerts <- db_test_alerts(session)
    session$setInputs(product = as.character(f$pid))
    expect_false(is.null(charts()[[1]]$limits))
    expect_false(isTRUE(cc()$limits$frozen))
    expect_match(html_of(output$head), "Trial limits", fixed = TRUE)
    a <- html_of(output$actions)
    expect_match(a, 'disabled="disabled" id="[^"]*set_limits"')
    n_ev <- nrow(tr_events(db))
    session$setInputs(set_limits = 1)
    expect_null(session$userData$lcqc_db_modal)
    expect_gt(length(alerts()), 0L)
    expect_identical(nrow(tr_events(db)), n_ev)
  })
})

test_that("links: Products > Trends, Lots > In product trend (lot highlighted, named peak per column), Analyses > Trend with the named peak and k_ratio, Open as control chart", {
  skip_if_no_db()
  skip_if_not_installed("plotly")
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  f <- trends_fixture(db)
  lot_a1 <- as.numeric(f$r$lots[["A1"]])
  #Products: the product detail's Trends button
  shiny::testServer(e$db_products_server, args = p3_page_args(), {
    p3_open(e, session, db)
    e$db_navigate("products", kind = "part_number", id = f$pid, session = session)
    session$flushReact()
    expect_match(html_of(output$p_detail), "Trends", fixed = TRUE)
    session$setInputs(p_trends = 1)
    nav <- session$userData$lcqc_db_nav()
    expect_identical(c(nav$page, nav$kind), c("trends", "product"))
    expect_equal(nav$id, f$pid)
  })
  #Lots: In product trend, and the named peak in Results (one point per column)
  shiny::testServer(e$db_lots_server, args = p3_page_args(), {
    p3_open(e, session, db)
    e$db_navigate("lots", kind = "lot", id = lot_a1, session = session)
    session$flushReact()
    det <- html_of(output$detail)
    expect_match(det, "In product trend", fixed = TRUE)
    expect_match(html_of(output$res_controls), "Named peak of the method", fixed = TRUE)
    session$setInputs(res_metric = "rt", res_by = "named", res_named = "L-nap", res_named2 = "")
    r <- results()
    expect_identical(sort(r$trend$points$serial), sprintf("C18-%04d", 13:16))
    expect_equal(sort(r$trend$points$value), sort(f$values[7:10]))
    expect_true(any(grepl("rt [named naphthalene]", names(res_df()), fixed = TRUE)))
    session$setInputs(in_trend = f$pid)
    nav <- session$userData$lcqc_db_nav()
    expect_identical(nav$page, "trends")
    expect_equal(session$userData$lcqc_db_trend_open$lot, lot_a1)
  })
  #the Trends page receives a request: the chart selected (added), the lot highlighted
  shiny::testServer(e$db_trends_server, args = p3_page_args(), {
    p3_open(e, session, db)
    session$userData$lcqc_db_trend_open <- list(metric = "k_ratio", peak_lineage = "L-tol", peak2_lineage = "L-nap", lot = lot_a1)
    e$db_navigate("trends", kind = "product", id = f$pid, session = session)
    session$flushReact()
    expect_identical(prod(), f$pid)
    expect_identical(cur()$metric, "k_ratio")
    expect_identical(hl_lot(), lot_a1)
    expect_null(session$userData$lcqc_db_trend_open)
    h <- html_of(output$head)
    expect_match(h, "Lot highlighted:", fixed = TRUE)
    expect_match(h, "L-A1", fixed = TRUE)
    expect_match(html_of(output$lots), "#fff3c4", fixed = TRUE)
  })
  #Analyses: the Trend dialog's named peak (both method versions' peaks by lineage), k_ratio, CSV with flag, Open as control chart
  shiny::testServer(e$db_analyses_server, args = p3_page_args(), {
    p3_open(e, session, db)
    ud <- session$userData
    alerts <- db_test_alerts(session)
    session$setInputs(text = "", current_only = TRUE)
    session$elapse(500)
    ud$lcqc_db_history_select(f$a[1:3])
    session$setInputs(trend = 1)
    session$setInputs(tr_metric = "rt", tr_by = "named", tr_named = "L-nap", tr_named2 = "", tr_value = "",
                      tr_scope = "product", tr_x = "saved")
    t <- trend()
    expect_identical(nrow(t$points), 10L)
    expect_equal(sort(t$points$value), sort(f$values))
    csv <- utils::read.csv(output$tr_csv, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    expect_true("flag" %in% names(csv))
    session$setInputs(tr_metric = "k_ratio", tr_named = "L-tol", tr_named2 = "L-nap")
    expect_true(all(trend()$points$value > 1))
    expect_identical(e$db_metric_label("k_ratio"), lcqc::lcqc_labels("en", "metric")[["k_ratio"]])
    #a peak metric without a named peak cannot be a control chart
    session$setInputs(tr_metric = "rt", tr_by = "rt", tr_value = "", tr_cc = 1)
    expect_null(ud$lcqc_db_trend_open)
    expect_match(alerts()[[length(alerts())]]$text, "named peak of the method", fixed = TRUE)
    session$setInputs(tr_metric = "k_ratio", tr_by = "named", tr_cc = 2)
    expect_identical(ud$lcqc_db_nav()$page, "trends")
    expect_equal(ud$lcqc_db_nav()$id, f$pid)
    expect_identical(ud$lcqc_db_trend_open[c("metric", "peak_lineage", "peak2_lineage")],
                     list(metric = "k_ratio", peak_lineage = "L-tol", peak2_lineage = "L-nap"))
  })
})

test_that("the Trends page is in the Database tab after Lots; its words are in zz_p6_trends.json with Russian and Turkish, and in no other file; help in three languages", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- db_app_test_env()
  pages <- vapply(e$LCQC_DB_PAGES, `[[`, "", "value")
  expect_identical(match("trends", pages), match("lots", pages) + 1L)
  expect_identical(e$LCQC_DB_PAGES[[match("trends", pages)]]$icon, "chart-area")
  i18n <- file.path(shiny_app_dir, "www", "i18n")
  read_tr <- function(f) jsonlite::read_json(f)$translation
  own <- file.path(i18n, "zz_p6_trends.json")
  mine <- vapply(read_tr(own), function(x) {
    expect_true(all(c("en", "ru", "tr") %in% names(x)) && nzchar(x$ru) && nzchar(x$tr), info = x$en)
    x$en
  }, "")
  expect_false(anyDuplicated(mine) > 0)
  others <- setdiff(list.files(i18n, "[.]json$", full.names = TRUE), c(file.path(i18n, "translation.json"), own))
  other_keys <- unlist(lapply(others, function(f) vapply(read_tr(f), function(x) x$en, "")))
  expect_identical(intersect(mine, other_keys), character(0))
  #every literal text of the page is a key
  code <- paste(c(readLines(file.path(shiny_app_dir, "server_modules", "db_trends_server.R"), encoding = "UTF-8"),
                  readLines(file.path(shiny_app_dir, "ui_modules", "db_trends_ui.R"), encoding = "UTF-8")), collapse = "\n")
  m <- regmatches(code, gregexpr('\\b(tr|i18n\\$t)\\(\\s*"((?:[^"\\\\]|\\\\.)*)"', code, perl = TRUE))[[1]]
  txt <- unique(vapply(sub('"$', "", sub('^[^"]*"', "", m)), function(s) eval(parse(text = paste0('"', s, '"'))), ""))
  expect_identical(setdiff(c(txt, "Trends", "Peak", "Pair of peaks", "Column"), c(mine, other_keys)), character(0))
  for (l in c("en", "ru", "tr")) {
    expect_true(file.exists(file.path(shiny_app_dir, "help_mds", paste0("db_trends_help_", l, ".md"))), info = l)
  }
  #(the help page is registered in helpfiles.json, as the Phase 3 help pages are)
  expect_true("db_trends_help_en" %in% vapply(read_tr(file.path(i18n, "helpfiles.json")), function(x) x$en, ""))
})
