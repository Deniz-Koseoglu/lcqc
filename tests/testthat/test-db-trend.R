#Trends (Phase 6 part 1, design/phase6_trending_exports_testmixes_spec.md 2.1): the named-peak selector through the
#current evaluation across method versions, one point per column (deciding analysis, retest, invalidation, group
#mean), lot levels, the order of points, and the derived pair metric k_ratio in a method version and a trend.
#Fixtures: the registry of helper-db.R and the test-mix method of helper-p3.R (k of toluene 3, of naphthalene 5).

skip_if_no_db()
t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
at <- function(k) t0 + k * 600
inj <- function(k) format(at(k), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
aid <- function(r) as.integer(r$analysis_id)
named <- function(lineage, lineage2 = NULL) list(by = "named", lineage = lineage, lineage2 = lineage2)

test_that("named selector: the same lineage across two method versions; no evaluation; peak not found", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v2 <- fake_version_from(db, fm)
  lin <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT version_id, peak_id FROM method_peak
                                                             WHERE lineage_uid = 'L-nap' ORDER BY version_id"))
  expect_identical(nrow(lin), 2L)                                       #one method peak per version, one lineage
  expect_false(lin$peak_id[1] == lin$peak_id[2])
  a1 <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150), saved_at = at(1))
  #version 2, retention 1 % later and an impurity before naphthalene: its peak number moves, the lineage does not
  a2 <- rec_testmix(db, "C18-0002", method_version = v2, run_values = list(bp = 150), saved_at = at(2), shift = 0.01,
                    impurity = TRUE)
  a3 <- db_rec(db, "C18-0003", saved_at = at(3))                        #no evaluation (no method version)
  a4 <- rec_testmix(db, "C18-0004", method_version = fm$version, run_values = list(bp = 150), saved_at = at(4),
                    split = TRUE)                                       #naphthalene ambiguous: not identified
  tr <- lcqc_db_trend(db, "rt", named("L-nap"), lot = "L-A")
  p <- tr$points
  expect_identical(p$analysis_id, c(aid(a1), aid(a2), aid(a3), aid(a4)))
  expect_equal(p$value[1:2], c(6.00, 6.06))
  expect_identical(p$peak_no[1:2], c(3L, 4L))
  expect_identical(p$flag, c(NA, NA, "no evaluation", "peak not found"))
  expect_identical(p$flagged, c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(tr$stats$n, 2L)
  #a stored result of the named peak, and the selector in lcqc_db_peak_select() and key metrics
  expect_equal(lcqc_db_trend(db, "k", named("L-nap"), ids = c(aid(a1), aid(a2)))$points$value, c(5, 5))
  s <- lcqc_db_peak_select(db, c(aid(a1), aid(a2), aid(a3)), named("L-tol", "L-nap"))
  expect_identical(s$peak_no, c(2L, 2L, NA))
  expect_identical(s$peak2_no, c(3L, 4L, 0L))
  km <- lcqc_db_analyses(db, serial = "C18-0002", key_metrics = list(list(metric = "k", peak = c(named("L-tol"), label = "toluene"))))
  expect_equal(km[["k [named toluene]"]], 4 * 1.01 - 1)                #k = rt - 1 in the fixture
  #an unknown lineage is not found; a selector without a lineage is refused
  expect_true(all(lcqc_db_trend(db, "rt", named("L-none"), ids = aid(a1))$points$flag == "peak not found"))
  expect_error(lcqc_db_trend(db, "rt", list(by = "named"), ids = aid(a1)), "lineage")
  #a column metric ignores the peak
  expect_equal(lcqc_db_trend(db, "t0", named("L-nap"), ids = aid(a1))$points$value, 1)
})

test_that("k_ratio: a pair specification of a method version and a trend, directed, with its problems", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "k_ratio", scope = "pair", peak = "toluene",
                                                    peak2 = "naphthalene", lower = 1.60, upper = 1.70, decimals = 2L))
  sp <- lcqc_db_method_definition(db, v)$specs
  expect_identical(sp$scope[sp$metric == "k_ratio"], "pair")
  a <- rec_testmix(db, "C18-0001", method_version = v, run_values = list(bp = 150), saved_at = at(1))
  res <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT r.value, r.value_printed, r.pass FROM analysis_spec_result r
                                                             JOIN method_spec s ON s.spec_id = r.spec_id
                                                             WHERE r.eval_id = ? AND s.metric = 'k_ratio'",
                                                        params = list(a$eval_id)))
  expect_equal(res$value, 5 / 3)
  expect_identical(c(res$value_printed, as.character(res$pass)), c("1.67", "1"))
  #the trend: k(lineage2) / k(lineage), directed
  expect_equal(lcqc_db_trend(db, "k_ratio", named("L-tol", "L-nap"), ids = aid(a))$points$value, 5 / 3)
  expect_equal(lcqc_db_trend(db, "k_ratio", named("L-nap", "L-tol"), ids = aid(a))$points$value, 3 / 5)
  #two named peaks are needed
  for (pk in list(named("L-tol"), list(by = "min"), list(by = "rt", rt = 6))) {
    p <- lcqc_db_trend(db, "k_ratio", pk, ids = aid(a))$points
    expect_true(is.na(p$value) && p$flag == "needs two named peaks")
  }
  #the steps of a version with k_ratio include the retention factor
  expect_true("retf" %in% lcqc:::.lcqc_metric_step("k_ratio"))
})

test_that("per column: the deciding analysis, retest, invalidation, lot levels, order by date or serial", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  rec <- function(serial, k, ...) rec_testmix(db, serial, method_version = fm$version, run_values = list(bp = 150),
                                              saved_at = at(k), ...)
  #C18-0001: a test, then a retest (decides); C18-0002: tested twice, the later one invalidated; C18-0003: untested;
  #C18-0004 (lot L-A1, child of L-A, product P-250) injected before the others but saved last
  a1 <- rec("C18-0001", 1, injected_at = inj(1))
  b1 <- rec("C18-0001", 5, injected_at = inj(5), shift = 0.02, retest_of = aid(a1), retest_reason = "injection_error")
  a2 <- rec("C18-0002", 2, injected_at = inj(2), shift = 0.01)
  c2 <- rec("C18-0002", 6, injected_at = inj(6), shift = 0.03)
  lcqc_db_invalidate(db, aid(c2), reason = "wrong vial")
  a4 <- rec("C18-0004", 9, injected_at = inj(0), shift = -0.01)
  tr <- lcqc_db_trend(db, "rt", named("L-nap"), lot = "L-A", per = "column")
  p <- tr$points
  expect_named(p, c("column_id", "serial", "lot_id", "lot_number", "product_id", "part_number", "analysis_id", "a_number",
                    "g_number", "n_inj", "version_label", "version_uid", "saved_at", "injected_at", "tested_at",
                    "verdict", "value", "peak_no", "peak2_no", "n_match", "flagged", "flag"))
  #ordered by the injection time: C18-0004 first although saved last
  expect_identical(p$serial, c("C18-0004", "C18-0002", "C18-0001"))
  expect_identical(p$analysis_id, c(aid(a4), aid(a2), aid(b1)))
  expect_equal(p$value, 6 * c(0.99, 1.01, 1.02))
  expect_identical(p$lot_number, c("L-A1", "L-A", "L-A"))
  expect_identical(p$part_number, c("P-250", "P-150", "P-150"))
  expect_identical(p$n_inj, c(1L, 1L, 1L))
  expect_true(all(is.na(p$g_number)))
  expect_identical(unique(p$version_label), "Test mix method v1")
  expect_identical(unique(p$version_uid), lcqc_db_read(db, function(con) DBI::dbGetQuery(con,
    "SELECT uid FROM method_version WHERE version_id = ?", params = list(fm$version))$uid))
  expect_identical(p$tested_at, c(inj(0), inj(2), inj(5)))
  expect_identical(tr$stats$n, 3L)
  #the top parent lot
  expect_identical(lcqc_db_trend(db, "rt", named("L-nap"), lot = "L-A", per = "column", lot_level = "top")$points$lot_number,
                   rep("L-A", 3))
  #by serial
  expect_identical(lcqc_db_trend(db, "rt", named("L-nap"), lot = "L-A", per = "column", x = "serial")$points$serial,
                   c("C18-0001", "C18-0002", "C18-0004"))
  #a product; the columns of given analyses (their deciding analysis); old selectors work per column too
  expect_identical(lcqc_db_trend(db, "rt", named("L-nap"), product = "P-250", per = "column")$points$serial, "C18-0004")
  expect_identical(lcqc_db_trend(db, "k", named("L-nap"), ids = aid(a1), per = "column")$points$analysis_id, aid(b1))
  expect_equal(lcqc_db_trend(db, "N_USP", list(by = "rt", rt = 6), lot = "L-A", per = "column")$points$value,
               rep(15000, 3))
  #the core returns every given column, an untested one with "no test"
  cv <- lcqc_db_read(db, function(con) lcqc:::.lcqc_trend_column_values(con, r$columns[c("C18-0001", "C18-0003")],
                                                                        "rt", named("L-nap")))
  expect_identical(cv$flag, c(NA, "no test"))
  expect_identical(cv$n_inj, c(1L, 0L))
  #per analysis: the default is unchanged (current column tests, ordered by the time saved)
  pa <- lcqc_db_trend(db, "rt", named("L-nap"), lot = "L-A")$points
  expect_identical(pa$analysis_id, c(aid(a2), aid(b1), aid(a4)))
  expect_identical(names(pa), c("analysis_id", "a_number", "serial", "saved_at", "injected_at", "verdict", "value",
                                "peak_no", "n_match", "flagged", "flag"))
  #the retest invalidated: the first test of C18-0001 decides again
  lcqc_db_invalidate(db, aid(b1), reason = "wrong vial")
  p <- lcqc_db_trend(db, "rt", named("L-nap"), lot = "L-A", per = "column")$points
  expect_identical(p$analysis_id[p$serial == "C18-0001"], aid(a1))
})

test_that("per column: a valid replicate group gives the mean of its members; an invalidated group does not", {
  skip_if_not(exists("lcqc_replicate_stats", mode = "function"), "replicate groups not available")
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, cert = list(replicates = 3))
  a <- vapply(1:3, function(k) aid(rec_testmix(db, "C18-0001", method_version = v, shift = (k - 2) * 0.01,
                                               injected_at = inj(k), saved_at = at(k), run_values = list(bp = 150))),
              integer(1))
  g <- lcqc_db_group_save(db, a)
  p <- lcqc_db_trend(db, "rt", named("L-nap"), ids = a[1], per = "column")$points
  expect_identical(nrow(p), 1L)
  expect_identical(p$analysis_id, a[3])                                 #the latest member decides
  expect_equal(p$value, mean(6 * c(0.99, 1, 1.01)))
  expect_identical(p$n_inj, 3L)
  expect_identical(p$g_number, sprintf("G-%06d", as.integer(g$group_id)))
  expect_identical(p$version_label, "Test mix method v2")
  #k_ratio of the group: the mean of the members' ratios (k of toluene = rt - 1 moves with the shift)
  pk <- lcqc_db_trend(db, "k_ratio", named("L-tol", "L-nap"), ids = a[1], per = "column")$points
  expect_equal(pk$value, mean(5 / (4 * c(0.99, 1, 1.01) - 1)))
  #a lineage the members do not have: the group has no value (as the group evaluation)
  expect_identical(lcqc_db_trend(db, "rt", named("L-none"), ids = a[1], per = "column")$points$flag, "peak not found")
  #the group invalidated: the deciding analysis alone
  lcqc_db_group_invalidate(db, g$group_id, reason = "wrong mix")
  p <- lcqc_db_trend(db, "rt", named("L-nap"), ids = a[1], per = "column")$points
  expect_identical(p$n_inj, 1L)
  expect_true(is.na(p$g_number))
  expect_equal(p$value, 6 * 1.01)
})

#~~ Control charts (WP-B, spec 2.2-2.4) ~~
#Product P-150 on the test-mix method (version 2 with a release spec rt of naphthalene 5.90-6.10, 2 decimals); ten
#columns tested in this order: C18-0001..0003 and C18-0010..0012 in lot L-A, C18-0013..0016 in lot L-A1. rt of
#naphthalene = 6 (1 + shift).
cc_shifts <- c(0, 0.01, -0.01, 0.005, 0, -0.005, 0.01, 0.0168, -0.01, 0.02)
cc_fixture <- function(db) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rt", scope = "peak", peak = "naphthalene", lower = 5.90,
                                                    upper = 6.10, decimals = 2L))
  lcqc_db_product_save(db, list(default_method = fm$method), id = r$products[["P150"]], reason = "test mix method")
  lcqc_db_columns_add(db, sprintf("C18-%04d", 10:12), product = r$products[["P150"]], lot = r$lots[["A"]])
  lcqc_db_columns_add(db, sprintf("C18-%04d", 13:16), product = r$products[["P150"]], lot = r$lots[["A1"]])
  serials <- c(sprintf("C18-%04d", 1:3), sprintf("C18-%04d", 10:16))
  a <- vapply(seq_along(serials), function(k) {
    aid(rec_testmix(db, serials[k], method_version = v, run_values = list(bp = 150), shift = cc_shifts[k],
                    injected_at = inj(k), saved_at = at(k)))
  }, integer(1))
  list(r = r, fm = fm, v = v, a = a, serials = serials, values = 6 * (1 + cc_shifts))
}

test_that("control chart of a product: points per column, I-MR limits, the method's spec, capability, lots", {
  db <- local_test_db()
  f <- cc_fixture(db)
  cc <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"))
  expect_s3_class(cc, "lcqc_control_chart")
  p <- cc$points
  v <- f$values
  expect_identical(p$serial, f$serials)
  expect_equal(p$value, v)
  expect_identical(p$i, 1:10)
  expect_identical(p$uid, lcqc_db_read(db, function(con) DBI::dbGetQuery(con, paste0(
    "SELECT uid FROM analysis WHERE analysis_id IN (", paste(f$a, collapse = ","), ") ORDER BY analysis_id"))$uid))
  #limits by hand: all ten points are the baseline (provisional below 20)
  expect_equal(cc$limits$center, mean(v))
  expect_equal(cc$limits$sigma, mean(abs(diff(v))) / 1.128)
  expect_equal(cc$limits$ucl, mean(v) + 3 * mean(abs(diff(v))) / 1.128)
  expect_true(cc$limits$shown && cc$limits$provisional && !cc$limits$frozen)
  expect_true("provisional" %in% cc$notes)
  #the release spec of the current approved version (v2), same lineage; rounding to its 2 decimals:
  #6.1008 -> 6.10 is in, 6.12 is out
  expect_identical(cc$spec$source, "method")
  expect_equal(c(cc$spec$lower, cc$spec$upper), c(5.90, 6.10))
  expect_identical(cc$spec$decimals, 2L)
  expect_identical(cc$spec$version_label, "Test mix method v2")
  expect_identical(which(p$oos), 10L)
  expect_identical(cc$rules, 1:3)
  #capability with the chart's sigma; few points
  cap <- cc$capability
  expect_identical(cap$n, 10L)
  expect_equal(cap$sigma_within, cc$limits$sigma)
  expect_equal(cap$cpk, min(6.10 - mean(v), mean(v) - 5.90) / (3 * cc$limits$sigma))
  expect_equal(cap$cp, 0.20 / (6 * cc$limits$sigma))
  expect_identical(cap$n_oos, 1L)
  expect_true("few_points" %in% cc$notes)
  #lots in the order of their first point, with variance components
  expect_identical(cc$lots$lot_number, c("L-A", "L-A1"))
  expect_equal(cc$lots$mean, c(mean(v[1:6]), mean(v[7:10])))
  expect_identical(cc$variance$g, 2L)
  #the freeze: the baseline uids
  expect_identical(cc$freeze$baseline_uids, p$uid)
  expect_equal(cc$freeze$center, cc$limits$center)
  #an override of the specification keeps the method's decimals
  co <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), spec = list(lower = 6.00, upper = 6.10))
  expect_identical(co$spec$source, "override")
  expect_identical(which(co$points$oos), c(3L, 6L, 9L, 10L))
  #a column metric finds its spec without a peak; a peak without a release spec has none
  expect_identical(lcqc:::lcqc_db_control_chart(db, "P-150", "bp", named("L-nap"))$spec$upper, 180)
  cn <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-tol"))
  expect_identical(cn$spec$source, "none")
  expect_null(cn$capability)
  expect_true("spec_none" %in% cn$notes)
  #one point per lot: the lot means, too few for limits
  cl <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), chart = "lots")
  expect_equal(cl$points$value, c(mean(v[1:6]), mean(v[7:10])))
  expect_identical(cl$points$n, c(6L, 4L))
  expect_identical(cl$points$uid, lcqc_db_read(db, function(con) DBI::dbGetQuery(con,
    "SELECT uid FROM lot WHERE lot_number IN ('L-A', 'L-A1') ORDER BY lot_number")$uid))
  expect_false(cl$limits$shown)
  expect_true("no_limits" %in% cl$notes)
  expect_identical(cl$capability$n, 10L)                                 #capability of the columns
  #the top lot: one lot; dates; serial order; rules; failed columns
  expect_identical(lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), lot_level = "top")$lots$lot_number, "L-A")
  expect_identical(nrow(lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), from = "2026-12-21")$points), 0L)
  expect_identical(nrow(lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), from = as.Date("2026-12-20"),
                                                     to = "2026-12-20")$points), 10L)
  expect_identical(lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), x = "serial")$points$serial,
                   sort(f$serials))
  cf <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), include_failed = FALSE)
  expect_identical(nrow(cf$points), sum(!(p$verdict %in% "fail")))
  expect_identical(lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), rules = c(5, 1))$rules, c(1L, 5L))
  #trial limits with an excluded point
  ce <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"),
                                     limits = list(excluded = list(list(uid = p$uid[10], reason = "bad vial"))))
  expect_equal(ce$limits$center, mean(v[1:9]))
  expect_identical(ce$freeze$excluded[[1]]$uid, p$uid[10])
  #the plot: two facets, a note when capped
  g <- lcqc:::lcqc_control_chart_plot(cc, lang = "ru")
  expect_s3_class(g, "ggplot")
  expect_null(g$labels$caption)
  expect_match(lcqc:::lcqc_control_chart_plot(cc, max_points = 5)$labels$caption, "Only the last 5 points")
  expect_s3_class(ggplot2::ggplot_build(lcqc:::lcqc_control_chart_plot(cl, lang = "tr")), "ggplot_built")
})

test_that("saved charts: frozen limits round trip with the database event; frozen stays frozen; read-only refused", {
  db <- local_test_db()
  f <- cc_fixture(db)
  expect_identical(lcqc:::lcqc_db_trend_charts(db, "P-150")$charts, list())
  cc <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"))
  ch <- list(metric = "rt", peak_lineage = "L-nap", rules = c(1, 2, 3, 5), spec_override = list(lower = 6, upper = NULL),
             limits = cc$freeze)
  expect_error(lcqc:::lcqc_db_trend_charts(db, "P-150", ch), class = "lcqc_db_reason_needed")
  n_ev <- function() lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM event")$n)
  n0 <- n_ev()
  s <- lcqc:::lcqc_db_trend_charts(db, "P-150", ch, reason = "limits from the first ten columns")
  expect_identical(n_ev(), n0 + 1L)
  expect_identical(length(s$charts), 1L)
  sc <- s$charts[[1]]
  expect_match(sc$uid, "^[0-9a-f]{32}$")
  expect_identical(sc$rules, c(1L, 2L, 3L, 5L))
  expect_equal(sc$spec_override$lower, 6)
  expect_true(is.na(sc$spec_override$upper))
  expect_equal(sc$limits$center, cc$limits$center)
  expect_equal(sc$limits$sigma, cc$limits$sigma)
  expect_identical(sc$limits$n, 10L)
  expect_identical(sc$limits$baseline_uids, cc$points$uid)
  expect_identical(sc$limits$set_by, "TESTDOM\\tester")
  expect_identical(sc$limits$reason, "limits from the first ten columns")
  #the meta key and the event
  pu <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT uid FROM product WHERE part_number = 'P-150'")$uid)
  expect_identical(s$key, paste0("trend:", pu))
  js <- jsonlite::fromJSON(lcqc_db_read(db, function(con) lcqc:::.lcqc_db_meta_get(con, s$key)), simplifyVector = FALSE)
  expect_identical(js$version, 1L)
  expect_identical(js$charts[[1]]$chart, "columns")
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT entity, action, reason, detail FROM event
                                                             ORDER BY event_id DESC LIMIT 1"))
  expect_identical(c(ev$entity, ev$action, ev$reason), c("database", "update", "limits from the first ten columns"))
  det <- jsonlite::fromJSON(ev$detail, simplifyVector = FALSE)
  expect_identical(det$key, s$key)
  expect_identical(c(det$charts[[1]]$action, det$charts[[1]]$limits), c("added", "set"))
  #saving the same chart again changes nothing and logs nothing
  lcqc:::lcqc_db_trend_charts(db, "P-150", sc, reason = "again")
  expect_identical(n_ev(), n0 + 1L)
  #frozen limits stay frozen: a baseline analysis invalidated -> the same numbers, a note
  lcqc_db_invalidate(db, f$a[2], reason = "wrong vial")
  fz <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), limits = sc$limits)
  expect_true(fz$limits$frozen)
  expect_equal(fz$limits$center, sc$limits$center)
  expect_equal(fz$limits$sigma, sc$limits$sigma)
  expect_identical(fz$limits$n, 10L)
  expect_true("baseline_changed" %in% fz$notes)
  expect_identical(nrow(fz$points), 9L)
  expect_identical(fz$limits_set$set_by, "TESTDOM\\tester")
  expect_false("baseline_changed" %in% lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"))$notes)
  #a second chart; limits cleared on the first; then the first deleted
  s2 <- lcqc:::lcqc_db_trend_charts(db, "P-150", list(metric = "bp", chart = "lots"), reason = "back pressure")
  expect_identical(vapply(s2$charts, `[[`, "", "metric"), c("rt", "bp"))
  sc$limits <- NULL
  s3 <- lcqc:::lcqc_db_trend_charts(db, "P-150", sc, reason = "new baseline after the column change")
  expect_null(s3$charts[[1]]$limits)
  det <- jsonlite::fromJSON(lcqc_db_read(db, function(con) DBI::dbGetQuery(con,
    "SELECT detail FROM event ORDER BY event_id DESC LIMIT 1")$detail), simplifyVector = FALSE)
  expect_identical(c(det$charts[[1]]$action, det$charts[[1]]$limits), c("changed", "cleared"))
  s4 <- lcqc:::lcqc_db_trend_charts(db, "P-150", list(uid = sc$uid, delete = TRUE), reason = "not needed")
  expect_identical(vapply(s4$charts, `[[`, "", "metric"), "bp")
  #refused: too few baseline points, unknown chart kind, a chart to delete that is not there
  bad <- cc$freeze
  bad$n <- 5L
  expect_error(lcqc:::lcqc_db_trend_charts(db, "P-150", list(metric = "rt", limits = bad), reason = "x"), "8 baseline")
  expect_error(lcqc:::lcqc_db_trend_charts(db, "P-150", list(metric = "rt", chart = "bars"), reason = "x"), "columns")
  expect_error(lcqc:::lcqc_db_trend_charts(db, "P-150", list(uid = "nope", delete = TRUE), reason = "x"), "nope")
  #read-only: charts are read, a change is refused
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  expect_identical(vapply(lcqc:::lcqc_db_trend_charts(ro, "P-150")$charts, `[[`, "", "metric"), "bp")
  expect_error(lcqc:::lcqc_db_trend_charts(ro, "P-150", list(metric = "rt"), reason = "x"), class = "lcqc_db_readonly")
  expect_s3_class(lcqc:::lcqc_db_control_chart(ro, "P-150", "rt", named("L-nap")), "lcqc_control_chart")
})

test_that("the PDF trend report is written in English, Russian and Turkish", {
  skip_if_not(isTRUE(capabilities("cairo")), "no cairo PDF device")
  db <- local_test_db()
  f <- cc_fixture(db)
  cc <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"))
  cl <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), chart = "lots")
  for (lang in c("en", "ru", "tr")) {
    out <- withr::local_tempfile(fileext = ".pdf")
    expect_identical(lcqc:::lcqc_trend_report(list(cc, cl), out, lang = lang), out)
    expect_gt(file.size(out), 5000)
    expect_identical(readBin(out, "raw", 5L), charToRaw("%PDF-"))
  }
  expect_error(lcqc:::lcqc_trend_report(list(1), tempfile()), "control chart")
  #without cairo the report is refused
  local_mocked_bindings(.cert_cairo_ok = function() FALSE)
  expect_error(lcqc:::lcqc_trend_report(cc, withr::local_tempfile(fileext = ".pdf")), class = "lcqc_trend_report")
})

test_that("spec_target of a control chart and specification limits proposed from it (LCQC 1.4.0)", {
  db <- local_test_db()
  f <- cc_fixture(db)
  cc <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"))
  tg <- cc$spec_target
  expect_identical(c(tg$severity, tg$metric, tg$scope), c("release", "rt", "peak"))
  expect_equal(c(tg$lower, tg$upper), c(5.90, 6.10))
  expect_identical(tg$decimals, 2L)
  expect_identical(tg$spec_uid, cc$spec$spec_uid)
  expect_identical(tg$version_label, "Test mix method v2")
  #the information specification of the void marker (rt 0.95-1.05) is a target too, but not the chart's limits
  cu <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-ura"))
  expect_identical(cu$spec$source, "none")
  expect_identical(cu$spec_target$severity, "info")
  #a column metric; a peak without any specification has none
  expect_identical(lcqc:::lcqc_db_control_chart(db, "P-150", "bp", named("L-nap"))$spec_target$scope, "column")
  expect_null(lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-tol"))$spec_target)
  #natural process limits of the chart, both sides, one side, the observed range
  p <- lcqc_spc_propose_limits(cc)
  expect_equal(p$raw_lower, cc$limits$center - 3 * cc$limits$sigma)
  expect_equal(c(p$lower, p$upper), lcqc_round_half_up(c(p$raw_lower, p$raw_upper), 2))
  expect_identical(p$n, 10L)
  expect_true(p$provisional)
  expect_true(is.na(lcqc_spc_propose_limits(cc, sides = "lower")$upper))
  expect_true(is.na(lcqc_spc_propose_limits(cc, sides = "upper")$lower))
  r <- lcqc_spc_propose_limits(cc, type = "range")
  expect_equal(c(r$lower, r$upper), lcqc_round_half_up(range(f$values), 2))
  #frozen limits: the proposal follows the chart's (frozen) limits
  fr <- cc$freeze
  fr$center <- 6
  fz <- lcqc:::lcqc_db_control_chart(db, "P-150", "rt", named("L-nap"), limits = fr)
  expect_equal(lcqc_spc_propose_limits(fz)$raw_upper, 6 + 3 * fr$sigma)
  #pure: too few points refused; decimals from sigma when the chart has no specification; no variation noted
  e <- tryCatch(lcqc_spc_propose_limits(lcqc_spc(c(1, 2, 3))), lcqc_spc_propose = function(e) e)
  expect_identical(c(e$reason, as.character(e$n)), c("too_few", "3"))
  x <- c(10.21, 9.83, 10.12, 10.04, 9.91, 10.33, 10.12, 9.74, 10.05, 10.2)
  p2 <- lcqc_spc_propose_limits(lcqc_spc(x))
  expect_identical(p2$decimals, as.integer(1 - floor(log10(lcqc_spc(x)$limits$sigma))))
  p3 <- lcqc_spc_propose_limits(lcqc_spc(rep(5, 10)), type = "range", decimals = 1)
  expect_true("no_variation" %in% p3$notes)
  expect_equal(c(p3$lower, p3$upper), c(5, 5))
  expect_error(lcqc_spc_propose_limits(list()), "control chart")
})
