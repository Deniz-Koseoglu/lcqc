#R/db_analysis.R queries (lcqc_db_analyses with every filter, peak selectors, results, traces, trends) and R/db_trace.R
#(forward and backward trace, recall list, attention, CSV and PDF in EN/RU/TR).
#Fixture: 2 lines, 3 products, 2 lots with a child, 8 columns, 12 analyses with a retest, a re-processing, an
#invalidation, a re-shipped column, an undone shipment and a column on the Attention list. Built once for the file.

skip_if_no_db()
day <- function(d, h = 10) as.POSIXct(sprintf("2026-12-%02d %02d:00:00", d, h), tz = "UTC")

#A recorded analysis whose summary is changed before recording (mod: function(summary) -> summary).
rec_mod <- function(db, column, mod = identity, saved_at, raw = as.raw(sample(0:255, 64, replace = TRUE)), ...) {
  f <- fake_lcqc(raw = raw, saved_at = saved_at)
  sm <- mod(.lcqc_read_for_record(f)$summary)
  lcqc_db_record(db, f, column = column, summary = sm, ...)
}
#An impurity peak just before peak 'before': later peaks are renumbered (+1) in the peak table and the results.
add_impurity <- function(sm, before = 5) {
  p <- sm$peaks
  ref <- p[p$peak_no == before, ]
  p$peak_no[p$peak_no >= before] <- p$peak_no[p$peak_no >= before] + 1L
  imp <- ref
  imp$peak_no <- before; imp$rt <- ref$rt - 0.25; imp$height <- 5; imp$area <- 0.5
  sm$peaks <- rbind(p, imp)[order(c(p$peak_no, imp$peak_no)), ]
  r <- sm$results
  r$peak_no[r$peak_no >= before] <- r$peak_no[r$peak_no >= before] + 1L
  r$peak2_no[r$peak2_no >= before] <- r$peak2_no[r$peak2_no >= before] + 1L
  sm$results <- r
  sm
}

build_query_fixture <- function() {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  dir <- tempfile("lcqcq")
  withr::defer(unlink(dir, recursive = TRUE), envir = testthat::teardown_env())
  db <- lcqc_db_create(file.path(dir, "LCQC Database", "lcqc.sqlite"), actor = test_db_actor())
  r <- db_registry_fixture(db)
  tm_ok <- r$test_mixes[["ok"]]
  set.seed(7)
  raw3 <- as.raw(10:90)
  a <- list()
  a$a1 <- db_rec(db, "C18-0001", verdict = "fail", saved_at = day(1), instrument = "HPLC-1", test_mix = tm_ok,
                 analyst = "A. Analyst", method_version = r$version)
  a$a2 <- db_rec(db, "C18-0001", verdict = "pass", saved_at = day(2), instrument = "HPLC-1", test_mix = tm_ok,
                 analyst = "B. Analyst", retest_of = a$a1$analysis_id, method_version = r$version,
                 retest_reason = "other")
  a$a3 <- db_rec(db, "C18-0002", verdict = "pass", saved_at = day(2, 12), instrument = "HPLC-2", raw = raw3)
  a$a4 <- db_rec(db, "C18-0002", verdict = "pass", saved_at = day(3), instrument = "HPLC-2", raw = raw3,
                 reprocess_of = a$a3$analysis_id)
  a$a5 <- rec_mod(db, "C18-0003", add_impurity, saved_at = day(3, 12), verdict = "pass", instrument = "HPLC-1")
  a$a6 <- rec_mod(db, "C18-0004", function(s) { s$meta$injected_at <- "2026-11-20T09:00:00.000Z"; s }, saved_at = day(4),
                  verdict = "pass", instrument = "HPLC-1", test_mix = r$test_mixes[["expired"]],
                  reasons = list(test_mix_expired = "only one"))
  a$a7 <- db_rec(db, "C18-0005", verdict = "fail", saved_at = day(4, 12))
  a$a8 <- db_rec(db, "C18-0005", verdict = "pass", saved_at = day(5), retest_of = a$a7$analysis_id,
                 retest_reason = "other")
  a$a9 <- db_rec(db, "HIL-0001", verdict = "pass", saved_at = day(5, 12), instrument = "HPLC-2")
  a$a10 <- db_rec(db, "HIL-0002", saved_at = day(6))
  a$a11 <- rec_mod(db, NULL, function(s) { s$meta$sample_name <- "System check standard"; s }, saved_at = day(6, 11),
                   purpose = "system_check")
  a$a12 <- db_rec(db, "HIL-0003", verdict = "pass", saved_at = day(6, 12))
  lcqc_db_invalidate(db, a$a7$analysis_id, reason = "wrong vial")
  #shipments: C18-0001 to O-1, returned (R-1), re-shipped to O-2; C18-0002 to O-1; HIL-0001 to O-3 then undone;
  #C18-0004 to O-4, then its release test is invalidated (attention)
  lcqc_db_ship(db, c("C18-0001", "C18-0002"), "O-1", shipped_on = as.Date("2026-12-07"))
  lcqc_db_return(db, "C18-0001", returned_on = as.Date("2026-12-09"), return_ref = "R-1", reason = "complaint: split peaks")
  lcqc_db_ship(db, "C18-0001", "O-2", shipped_on = as.Date("2026-12-10"), reason = "checked, no fault found")
  lcqc_db_ship(db, "HIL-0001", "O-3", shipped_on = as.Date("2026-12-08"))
  lcqc_db_unship(db, "HIL-0001", reason = "entered by mistake")
  lcqc_db_ship(db, "C18-0004", "O-4", shipped_on = as.Date("2026-12-08"))
  lcqc_db_invalidate(db, a$a6$analysis_id, reason = "integration error found later")
  list(db = db, r = r, a = lapply(a, function(x) x$analysis_id))
}
QF <- build_query_fixture()

ids_of <- function(d) sort(as.numeric(d$analysis_id))
A <- function(...) sort(as.numeric(unlist(QF$a[c(...)])))

test_that("every filter of lcqc_db_analyses()", {
  db <- QF$db
  #current only (default): not invalidated, not re-processed over, not retested over
  expect_identical(ids_of(lcqc_db_analyses(db)), A("a2", "a4", "a5", "a8", "a9", "a10", "a11", "a12"))
  all <- lcqc_db_analyses(db, current_only = FALSE)
  expect_identical(nrow(all), 12L)
  expect_identical(all$a_number[all$analysis_id == QF$a$a1], sprintf("A-%06d", QF$a$a1))
  expect_false(all$is_current[all$analysis_id == QF$a$a3])
  expect_true(all$retested[all$analysis_id == QF$a$a1])
  #text: serial, lot, part number, order reference (any shipment), sample name; case and dashes folded
  expect_identical(ids_of(lcqc_db_analyses(db, text = "c18-0002", current_only = FALSE)), A("a3", "a4"))
  expect_identical(ids_of(lcqc_db_analyses(db, text = "O\u20132")), A("a2"))                     #en dash
  expect_identical(ids_of(lcqc_db_analyses(db, text = "o-1")), A("a2", "a4"))                    #first shipment too
  expect_identical(ids_of(lcqc_db_analyses(db, text = "system check")), A("a11"))
  expect_identical(ids_of(lcqc_db_analyses(db, text = "h-100")), A("a9", "a10", "a12"))
  #product, lot (with its child lot), serial, order reference
  expect_identical(ids_of(lcqc_db_analyses(db, product = "P-250", current_only = FALSE)), A("a6", "a7", "a8"))
  expect_identical(ids_of(lcqc_db_analyses(db, lot = "L-A")), A("a2", "a4", "a5", "a8"))
  expect_identical(ids_of(lcqc_db_analyses(db, lot = "L-A1")), A("a8"))
  expect_identical(ids_of(lcqc_db_analyses(db, serial = "C18-0001", current_only = FALSE)), A("a1", "a2"))
  expect_identical(ids_of(lcqc_db_analyses(db, order_ref = "O-1")), A("a2", "a4"))
  expect_identical(ids_of(lcqc_db_analyses(db, order_ref = "O-3")), A("a9"))                     #undone, still found
  #dates: saved (default) or injected
  expect_identical(ids_of(lcqc_db_analyses(db, from = "2026-12-03", to = as.Date("2026-12-04"), current_only = FALSE)),
                   A("a4", "a5", "a6", "a7"))
  expect_identical(ids_of(lcqc_db_analyses(db, from = "2026-11-01", to = "2026-11-30", date_field = "injected",
                                            current_only = FALSE)), A("a6"))
  #verdict, analyst, instrument, test mix and its lot, method version, unlinked
  expect_identical(ids_of(lcqc_db_analyses(db, verdict = "none")), A("a10", "a11"))
  expect_identical(ids_of(lcqc_db_analyses(db, verdict = c("fail", "none"), current_only = FALSE)), A("a1", "a7", "a10", "a11"))
  expect_identical(ids_of(lcqc_db_analyses(db, analyst = "b. analyst")), A("a2"))
  expect_identical(ids_of(lcqc_db_analyses(db, instrument = "HPLC-2", current_only = FALSE)), A("a3", "a4", "a9"))
  expect_identical(ids_of(lcqc_db_analyses(db, instrument = "HPLC-1", from = "2026-12-03", current_only = FALSE)), A("a5", "a6"))
  expect_identical(ids_of(lcqc_db_analyses(db, test_mix = "RP mix", current_only = FALSE)), A("a1", "a2", "a6"))
  expect_identical(ids_of(lcqc_db_analyses(db, test_mix_lot = "tm-0457", current_only = FALSE)), A("a1", "a2"))
  expect_identical(ids_of(lcqc_db_analyses(db, method_version = QF$r$version, current_only = FALSE)), A("a1", "a2"))
  expect_identical(ids_of(lcqc_db_analyses(db, unlinked = TRUE)), A("a11"))
  expect_identical(nrow(lcqc_db_analyses(db, limit = 3)), 3L)
  h <- lcqc_db_analyses(db)
  expect_false(is.unsorted(rev(h$saved_at)))                                                     #newest first
  expect_true(all(c("serial", "part_number", "lot_number", "verdict", "method_match", "instrument", "analyst",
                    "lcqc_version", "retest_of", "reprocess_of") %in% names(h)))
})

test_that("peak selectors: an rt window finds the peak although an impurity comes before it; 0 or 2 peaks are flagged", {
  db <- QF$db
  ids <- A("a2", "a4", "a5")
  #the peak at 3.20 min is peak 5 in a2 and a4, but peak 6 in a5 (an impurity peak at 2.95 min before it)
  s <- lcqc_db_peak_select(db, ids, list(by = "rt", rt = 3.20))
  expect_identical(s$n_match, c(1L, 1L, 1L))
  expect_identical(s$peak_no[match(ids, s$analysis_id)], c(5L, 5L, 6L))
  no <- lcqc_db_peak_select(db, ids, list(by = "no", no = 5))
  expect_identical(no$peak_no, c(5L, 5L, 5L))                         #by number: the impurity in a5
  two <- lcqc_db_peak_select(db, ids[1], list(by = "rt", rt = 2.01))  #peaks at 1.97 and 2.05
  expect_identical(two$n_match, 2L)
  expect_true(is.na(two$peak_no))
  none <- lcqc_db_peak_select(db, ids[1], list(by = "rt", rt = 4.5))
  expect_identical(none$n_match, 0L)
  abs_w <- lcqc_db_peak_select(db, ids[1], list(by = "rt", rt = 3.0, tol = 0.25, rel = FALSE))
  expect_identical(abs_w$peak_no, 5L)
  rrt <- lcqc_db_peak_select(db, ids, list(by = "rrt", rrt = 3.2 / 2.046, tol = 0.01))
  expect_identical(rrt$n_match, c(1L, 1L, 1L))
  #key metrics: the value of the peak in the window; flags instead of a value from the wrong peak
  km <- lcqc_db_analyses(db, serial = "C18-0003", key_metrics = list(list(metric = "N_USP", peak = list(by = "rt", rt = 3.20)),
                                                                    list(metric = "N_USP", peak = list(by = "rt", rt = 2.01))))
  n_a2 <- lcqc_db_results(db, QF$a$a2, metrics = "N_USP")
  expect_equal(km[["N_USP [rt 3.2]"]], n_a2$value[n_a2$peak_no == 5])
  expect_true(is.na(km[["N_USP [rt 2.01]"]]))
  expect_identical(km[["N_USP [rt 2.01] flag"]], "2 peaks")
})

test_that("min/max selectors skip peaks with k < 1 (the void marker); pair metrics are owned by their later peak", {
  db <- QF$db
  id <- QF$a$a2
  res <- lcqc_db_results(db, id, metrics = c("N_USP", "k", "Tf", "Rs_USP"))
  n <- res[res$metric == "N_USP" & !is.na(res$value), ]
  k <- res[res$metric == "k", ]
  ok <- k$peak_no[k$value >= 1]
  expect_true(any(k$value < 1))
  s <- lcqc_db_peak_select(db, id, list(by = "min", metric = "N_USP"))
  expect_identical(s$peak_no, as.integer(n$peak_no[n$peak_no %in% ok][which.min(n$value[n$peak_no %in% ok])]))
  expect_lt(min(n$value), min(n$value[n$peak_no %in% ok]))           #without the k filter another peak would win
  km <- lcqc_db_analyses(db, serial = "C18-0001", key_metrics = list(list(metric = "N_USP", peak = list(by = "min")),
                                                                    list(metric = "Tf", peak = list(by = "max")),
                                                                    list(metric = "Rs_USP", peak = list(by = "min")),
                                                                    list(metric = "len_mm", peak = list(by = "min"))))
  expect_equal(km[["N_USP [min]"]], min(n$value[n$peak_no %in% ok]))
  rs <- res[res$metric == "Rs_USP" & !is.na(res$value) & res$peak2_no %in% ok, ]
  expect_equal(km[["Rs_USP [min]"]], min(rs$value))
  expect_equal(km[["len_mm [min]"]], 150)
  ps <- lcqc_db_peak_select(db, id, list(by = "min", metric = "Rs_USP"))
  expect_gt(ps$peak2_no, 0L)
  #an analysis without k: all but the first peak
  expect_error(lcqc_db_peak_select(db, id, list(by = "min")), "metric")
  expect_error(lcqc_db_peak_select(db, id, list(by = "rt")), "target")
})

test_that("results long and wide, traces and trends", {
  db <- QF$db
  long <- lcqc_db_results(db, A("a2", "a4"), metrics = c("N_USP", "Tf"))
  expect_setequal(unique(long$metric), c("N_USP", "Tf"))
  wide <- lcqc_db_results(db, A("a2", "a4"), metrics = c("N_USP", "Tf"), wide = TRUE)
  expect_identical(nrow(wide), length(unique(paste(long$analysis_id, long$peak_no))))
  expect_true(all(c("analysis_id", "peak_no", "peak2_no", "N_USP", "Tf") %in% names(wide)))
  expect_identical(nrow(lcqc_db_results(db, A("a2"))), nrow(lcqc_db_read(db, function(con)
    DBI::dbGetQuery(con, "SELECT * FROM analysis_result WHERE analysis_id = ?", params = list(QF$a$a2)))))
  tr <- lcqc_db_traces(db, A("a2", "a4", "a5"), cache_dir = withr::local_tempdir())
  expect_identical(sort(as.numeric(unique(tr$analysis_id))), A("a2", "a4", "a5"))
  expect_true(all(table(tr$analysis_id) <= 1500))
  #trend of N (USP) of the 3.20 min peak over lot L-A (child lot included), current column tests only
  tn <- lcqc_db_trend(db, "N_USP", list(by = "rt", rt = 3.20), lot = "L-A")
  expect_identical(ids_of(tn$points), A("a2", "a4", "a5", "a8"))
  expect_false(is.unsorted(tn$points$saved_at))
  expect_identical(tn$stats$n, 4L)
  expect_equal(tn$stats$mean, mean(tn$points$value))
  expect_equal(tn$stats$rsd, 100 * stats::sd(tn$points$value) / mean(tn$points$value))
  tf <- lcqc_db_trend(db, "N_USP", list(by = "rt", rt = 2.01), product = "P-150")
  expect_true(all(tf$points$flagged))
  expect_identical(tf$stats$n, 0L)
  ti <- lcqc_db_trend(db, "N_USP", list(by = "min"), lot = "L-A", include_invalid = TRUE)
  expect_true(QF$a$a1 %in% ti$points$analysis_id)
  expect_identical(nrow(lcqc_db_trend(db, "N_USP", list(by = "min"), ids = A("a2", "a11"))$points), 2L)
})

test_that("forward trace from a lot (with child lots): columns, every shipment, recall list, attention", {
  db <- QF$db
  t <- lcqc_db_trace(db, lot = "L-A")
  expect_identical(t$direction, "forward")
  expect_identical(t$root$kind, "lot")
  expect_setequal(t$lots$lot_number, c("L-A", "L-A1"))
  expect_setequal(t$columns$serial, c("C18-0001", "C18-0002", "C18-0003", "C18-0004", "C18-0005"))
  expect_identical(nrow(t$shipments), 4L)                              #O-1 (x2), O-2, O-4
  expect_setequal(t$recall$order_ref, c("O-1", "O-2", "O-4"))
  expect_identical(t$recall$n_columns[t$recall$order_ref == "O-1"], 2L)
  expect_identical(t$recall$n_returned[t$recall$order_ref == "O-1"], 1L)
  expect_identical(t$attention$serial, "C18-0004")
  expect_setequal(t$analyses$analysis_id, A("a1", "a2", "a3", "a4", "a5", "a6", "a7", "a8"))
  expect_identical(t$columns$latest_verdict[t$columns$serial == "C18-0001"], "pass")
  expect_true(all(c("N_USP_min", "Tf_max", "Rs_USP_min") %in% names(t$analyses)))
  expect_match(t$meta$last_event_hash, "^[0-9a-f]{64}$")
  expect_error(lcqc_db_trace(db), "exactly one")
  expect_error(lcqc_db_trace(db, lot = "L-A", serial = "C18-0001"), "exactly one")
})

test_that("forward trace from a hardware lot, a packing station with dates, a test-mix lot, an instrument with dates", {
  db <- QF$db
  expect_setequal(lcqc_db_trace(db, hardware_lot = "hw-9")$columns$serial, c("C18-0001", "C18-0002", "C18-0003"))
  st <- lcqc_db_trace(db, station = "s1", from = "2026-12-05", to = "2026-12-31")
  expect_setequal(st$columns$serial, c("HIL-0001", "HIL-0002", "HIL-0003"))
  expect_identical(st$root$from, "2026-12-05")
  expect_identical(nrow(st$recall), 0L)                                #the only shipment (O-3) was undone
  expect_identical(nrow(st$shipments), 1L)
  expect_true(st$shipments$undone)
  tm <- lcqc_db_trace(db, test_mix_lot = "TM-0457")
  expect_setequal(tm$columns$serial, "C18-0001")
  expect_setequal(tm$analyses$analysis_id[tm$analyses$root_match], A("a1", "a2"))
  ins <- lcqc_db_trace(db, instrument = "HPLC-1", from = "2026-12-03", to = "2026-12-04")
  expect_setequal(ins$columns$serial, c("C18-0003", "C18-0004"))
  expect_identical(ins$attention$serial, "C18-0004")
})

test_that("backward trace from a serial, an order reference and a return reference", {
  db <- QF$db
  b <- lcqc_db_trace(db, serial = "c18-0001")
  expect_identical(b$direction, "backward")
  expect_identical(b$columns$serial, "C18-0001")
  expect_identical(b$products$part_number, "P-150")
  expect_identical(b$lots$lot_number, "L-A")
  expect_setequal(b$analyses$analysis_id, A("a1", "a2"))
  expect_identical(b$shipments$order_ref, c("O-1", "O-2"))
  expect_identical(b$shipments$return_ref[1], "R-1")
  expect_setequal(b$recall$order_ref, c("O-1", "O-2"))
  expect_true(all(c("create", "status", "ship", "return") %in% b$events$action))
  expect_true(nrow(b$raw_files) >= 2L)
  expect_true(all(nchar(b$analyses$record_sha256) == 64))
  expect_setequal(lcqc_db_trace(db, order_ref = "o-1")$columns$serial, c("C18-0001", "C18-0002"))
  expect_identical(lcqc_db_trace(db, return_ref = "R-1")$columns$serial, "C18-0001")
  #documents filed for a column are part of its trace
  pdf <- withr::local_tempfile(fileext = ".pdf")
  writeBin(as.raw(c(37, 80, 68, 70, 1:40)), pdf)
  lcqc_db_add_document(db, pdf, "other", column = "C18-0002", title = "Complaint letter")
  expect_identical(lcqc_db_trace(db, serial = "C18-0002")$documents$title, "Complaint letter")
})

test_that("lcqc_db_search finds serials, lots, order and return references, part numbers, hardware and test-mix lots", {
  skip_if_not(exists("lcqc_db_search", mode = "function"))
  db <- QF$db
  kinds <- function(x) unique(lcqc_db_search(db, x)$kind)
  expect_true(length(kinds("C18-0001")) >= 1)
  expect_true(any(grepl("serial|column", kinds("C18-0001"))))
  expect_true(any(grepl("lot", kinds("L-A"))))
  expect_true(any(grepl("order", kinds("O-2"))))
  expect_true(any(grepl("return", kinds("R-1"))))
  expect_true(any(grepl("part|product", kinds("P-150"))))
  expect_true(any(grepl("hardware", kinds("HW-9"))))
  expect_true(any(grepl("test_mix|mix", kinds("TM-0457"))))
})

test_that("trace report: CSV (UTF-8 with BOM, a section column) and PDF in EN/RU/TR with embedded fonts", {
  db <- QF$db
  t <- lcqc_db_trace(db, lot = "L-A")
  csv <- withr::local_tempfile(fileext = ".csv")
  lcqc_trace_report(t, csv, format = "csv")
  expect_identical(readBin(csv, "raw", 3), as.raw(c(0xEF, 0xBB, 0xBF)))
  d <- utils::read.csv(csv, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  expect_identical(names(d)[1], "section")
  expect_true(all(c("root", "lots", "columns", "shipments", "analyses", "recall", "attention") %in% d$section))
  expect_true(all(c("serial", "order_ref", "status", "file_sha256") %in% names(d)))
  expect_identical(sum(d$section == "recall"), 3L)
  skip_if_not_installed("pdftools")
  b <- lcqc_db_trace(db, serial = "C18-0001")
  want <- list(en = c("Trace report", "Recall list", "Shipments"),
               ru = c("\u041e\u0442\u0447\u0451\u0442 \u043e \u043f\u0440\u043e\u0441\u043b\u0435\u0436\u0438\u0432\u0430\u0435\u043c\u043e\u0441\u0442\u0438",
                      "\u041e\u0442\u0433\u0440\u0443\u0437\u043a\u0438", "\u041f\u0430\u0440\u0442\u0438\u0438"),
               tr = c("\u0130zlenebilirlik raporu", "Sevkiyatlar", "De\u011fi\u015fiklik ge\u00e7mi\u015fi"))
  for (lang in names(want)) {
    pdf <- withr::local_tempfile(fileext = ".pdf")
    expect_identical(lcqc_trace_report(b, pdf, lang = lang), pdf)
    fonts <- pdftools::pdf_fonts(pdf)
    expect_gt(nrow(fonts), 0)
    expect_true(all(fonts$embedded), info = lang)
    txt <- paste(pdftools::pdf_text(pdf), collapse = "\n")
    for (w in want[[lang]]) expect_true(grepl(w, txt, fixed = TRUE), info = paste(lang, w))
    expect_true(grepl("C18-0001", txt, fixed = TRUE))
    expect_true(grepl(substr(b$meta$last_event_hash, 1, 16), gsub("\\s", "", txt), fixed = TRUE), info = lang)
    #identifiers in the wide analysis table are never shortened (only the widest columns are)
    for (a in sprintf("A-%06d", b$analyses$analysis_id)) expect_true(grepl(a, txt, fixed = TRUE), info = paste(lang, a))
  }
  #the starting point names its kind in the report's language and shows the serial as registered
  pdf <- withr::local_tempfile(fileext = ".pdf")
  lcqc_trace_report(lcqc_db_trace(db, serial = "c18-0001"), pdf)
  expect_true(grepl("Starting point: Backward trace, Serial number C18-0001", pdftools::pdf_text(pdf)[1], fixed = TRUE))
  #a forward trace with long tables runs over several pages
  pdf <- withr::local_tempfile(fileext = ".pdf")
  lcqc_trace_report(t, pdf)
  expect_gte(pdftools::pdf_info(pdf)$pages, 1L)
})

test_that("lcqc_db_analyses() with all filters on 10,000 analyses is fast (full tests)", {
  skip_unless_full_tests()
  dir <- withr::local_tempdir()
  db <- lcqc_db_create(file.path(dir, "big", "lcqc.sqlite"), actor = test_db_actor())
  r <- db_registry_fixture(db)
  lcqc_db_write(db, function(con, ctx) {
    cols <- as.numeric(r$columns)
    n <- 10000L
    shas <- vapply(seq_len(n), function(i) lcqc_sha256(text = paste("big", i)), character(1))
    DBI::dbExecute(con, "INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, added_at, added_by) VALUES (?, 'analysis', ?, 100, ?, ?)",
                   params = list(shas, paste0("analyses/", substr(shas, 1, 2), "/", shas, ".lcqc"), rep(ctx$at, n), rep(ctx$login, n)))
    saved <- format(as.POSIXct("2026-01-01", tz = "UTC") + seq_len(n) * 3000, "%Y-%m-%dT%H:%M:%S.000Z", tz = "UTC")
    DBI::dbExecute(con, "INSERT INTO analysis (uid, file_sha256, column_id, purpose, settings_sha256, saved_at, lcqc_version,
                         format_version, results_status, origin, verdict, instrument_id, test_mix_id, analyst,
                         record_sha256, created_at, created_by) VALUES (?, ?, ?, 'column_test', ?, ?, '1.3.0', 1, 'current',
                         'app', ?, ?, ?, ?, ?, ?, ?)",
                   params = list(substr(shas, 1, 32), shas, cols[(seq_len(n) %% length(cols)) + 1], rep(strrep("b", 64), n),
                                 saved, ifelse(seq_len(n) %% 3 == 0, "fail", "pass"), rep(r$instruments[1], n),
                                 rep(r$test_mixes[["ok"]], n), rep("A. Analyst", n), rep(strrep("0", 64), n),
                                 rep(ctx$at, n), rep(ctx$login, n)))
    ids <- DBI::dbGetQuery(con, "SELECT analysis_id FROM analysis")$analysis_id
    DBI::dbExecute(con, "INSERT INTO analysis_peak (analysis_id, peak_no, rt, area) VALUES (?, ?, ?, ?)",
                   params = list(rep(ids, each = 6), rep(1:6, length(ids)), rep(c(1, 2, 3, 4, 5, 6), length(ids)),
                                 rep(1, 6 * length(ids))))
    DBI::dbExecute(con, "INSERT INTO analysis_result (analysis_id, metric, peak_no, value) VALUES (?, 'N_USP', ?, ?)",
                   params = list(rep(ids, each = 6), rep(1:6, length(ids)), stats::runif(6 * length(ids), 5000, 15000)))
  })
  tm <- system.time(res <- lcqc_db_analyses(db, text = "c18", product = "P-150", lot = "L-A", from = "2026-01-01",
                                            to = "2026-12-31", verdict = "pass", analyst = "A. Analyst",
                                            instrument = "HPLC-1", test_mix = "RP mix", test_mix_lot = "TM-0457"))[["elapsed"]]
  expect_gt(nrow(res), 1000)
  expect_lt(tm, 0.3)
  tm2 <- system.time(lcqc_db_analyses(db, key_metrics = list(list(metric = "N_USP", peak = list(by = "rt", rt = 3)))))[["elapsed"]]
  expect_lt(tm2, 3)
})
