#Identification of the named peaks of a test method (Phase 3, spec 2.2; lcqc_identify_peaks()).

ident_of <- function(id, name) id[id$name == name, , drop = FALSE]

test_that("rt windows name the four peaks of the test mix; output columns and order", {
  pk <- fake_testmix_peaks()
  id <- lcqc_identify_peaks(pk, fake_method_peaks())
  expect_named(id, c("peak_id", "uid", "lineage_uid", "seq", "name", "role", "peak_no", "rt", "n_candidates", "flag"))
  expect_identical(id$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
  expect_identical(id$peak_no, 1:4)
  expect_identical(id$n_candidates, rep(1L, 4))
  expect_true(all(is.na(id$flag)))
  expect_identical(nrow(attr(id, "unassigned")), 0L)
  expect_identical(attr(id, "flags"), character())
  #window bounds are inclusive
  mp <- fake_method_peaks()
  mp$lo[3] <- 6.00
  mp$hi[3] <- 6.00
  expect_identical(ident_of(lcqc_identify_peaks(pk, mp), "naphthalene")$peak_no, 3L)
})

test_that("the impurity case: numbers shift, names do not, and unassigned_peak is raised", {
  pk <- fake_testmix_peaks(impurity = TRUE)
  id <- lcqc_identify_peaks(pk, fake_method_peaks())
  expect_identical(id$peak_no, c(1L, 2L, 4L, 5L))
  expect_equal(id$rt, c(1, 4, 6, 9))
  un <- attr(id, "unassigned")
  expect_identical(un$peak_no, 3L)
  expect_equal(un$rt, 5)
  expect_identical(attr(id, "flags"), "unassigned_peak")
  #below the limit it is not reported
  expect_identical(nrow(attr(lcqc_identify_peaks(pk, fake_method_peaks(), unassigned_max_pct = 5), "unassigned")), 0L)
})

test_that("several candidates: flag (default) chooses none; largest and nearest choose and are flagged", {
  pk <- fake_testmix_peaks(split = TRUE)   #naphthalene 5.97 (area 60) and 6.09 (area 20)
  mp <- fake_method_peaks()
  mp$hi[3] <- 6.18
  id <- lcqc_identify_peaks(pk, mp)
  n <- ident_of(id, "naphthalene")
  expect_true(is.na(n$peak_no))
  expect_identical(n$flag, "ambiguous")
  expect_identical(n$n_candidates, 2L)
  expect_identical(attr(id, "candidates")[[n$uid]], c(3L, 4L))
  expect_true("ambiguous:naphthalene" %in% attr(id, "flags"))
  #the undecided candidates are not also reported as unassigned
  expect_false("unassigned_peak" %in% attr(id, "flags"))
  mp$pick[3] <- "largest"
  n <- ident_of(lcqc_identify_peaks(pk, mp), "naphthalene")
  expect_identical(c(n$peak_no, n$flag), c(3L, "ambiguous"))
  mp$pick[3] <- "nearest"
  mp$target[3] <- 6.08
  n <- ident_of(lcqc_identify_peaks(pk, mp), "naphthalene")
  expect_identical(n$peak_no, 4L)
  expect_identical(n$flag, "ambiguous")
})

test_that("a split peak outside the window is unassigned", {
  pk <- fake_testmix_peaks(split = TRUE)
  mp <- fake_method_peaks()   #window 5.82-6.18 holds both; narrow it to the main part
  mp$lo[3] <- 5.90
  mp$hi[3] <- 6.03
  id <- lcqc_identify_peaks(pk, mp)
  expect_identical(ident_of(id, "naphthalene")$peak_no, 3L)
  expect_identical(attr(id, "unassigned")$peak_no, 4L)
  expect_identical(attr(id, "flags"), "unassigned_peak")
})

test_that("one peak claimed by two windows: the nearer target keeps it, the other falls back or is missing", {
  pk <- data.frame(peak_no = 1:3, rt = c(4.00, 4.20, 6.00), area = c(10, 10, 10))
  mp <- data.frame(peak_id = 1:3, name = c("a", "b", "c"), target = c(4.05, 4.25, 6), lo = c(3.9, 4.1, 5.9),
                   hi = c(4.3, 4.3, 6.1), pick = c("nearest", "nearest", "flag"))
  #a: candidates 4.00 and 4.20, nearest 4.00; b: only 4.20 -> no conflict
  id <- lcqc_identify_peaks(pk, mp)
  expect_identical(id$peak_no, c(1L, 2L, 3L))
  expect_identical(id$flag, c("ambiguous", NA, NA))
  #a's nearest is now 4.20, also b's pick; b's target (4.21) is nearer: a falls back to 4.00 (contested)
  mp$target[1:2] <- c(4.15, 4.21)
  id <- lcqc_identify_peaks(pk, mp)
  expect_identical(id$peak_no, c(1L, 2L, 3L))
  expect_identical(id$flag, c("contested", NA, NA))
  expect_true("contested:a" %in% attr(id, "flags"))
  #nothing left to fall back to: missing (required) or optional_absent
  mp2 <- mp
  mp2$lo[1] <- 4.1
  id <- lcqc_identify_peaks(pk, mp2)
  expect_identical(c(id$peak_no[1], id$flag[1]), c(NA, "missing"))
  mp2$required <- c(0L, 1L, 1L)
  id <- lcqc_identify_peaks(pk, mp2)
  expect_identical(id$flag[1], "optional_absent")
  #an undecided (flag) window drops the candidate another window picked, and takes the one left (contested)
  mp3 <- mp
  mp3$pick[1] <- "flag"
  id <- lcqc_identify_peaks(pk, mp3)
  expect_identical(id$peak_no[1:2], c(1L, 2L))
  expect_identical(id$flag[1], "contested")
})

test_that("missing required and optional peaks", {
  pk <- fake_testmix_peaks()[-4, ]   #no biphenyl
  id <- lcqc_identify_peaks(pk, fake_method_peaks())
  b <- ident_of(id, "biphenyl")
  expect_identical(c(b$peak_no, b$flag, b$n_candidates), c(NA, "missing", 0L))
  expect_identical(attr(id, "flags"), "missing:biphenyl")
  id <- lcqc_identify_peaks(pk, fake_method_peaks(required = c(1L, 1L, 1L, 0L)))
  expect_identical(ident_of(id, "biphenyl")$flag, "optional_absent")
  #no peaks at all
  id <- lcqc_identify_peaks(pk[0, ], fake_method_peaks())
  expect_identical(id$flag, rep("missing", 4))
  expect_true(all(is.na(id$peak_no)))
})

test_that("rrt windows are relative to their anchor; a missing anchor gives anchor_missing", {
  pk <- fake_testmix_peaks(shift = 0.04)   #everything 4 % later: the rrt of biphenyl stays 2.25
  mp <- fake_method_peaks(rrt = TRUE)
  mp$lo[1:3] <- mp$target[1:3] * 0.94
  mp$hi[1:3] <- mp$target[1:3] * 1.06
  id <- lcqc_identify_peaks(pk, mp)
  expect_identical(id$peak_no, 1:4)
  expect_true(all(is.na(id$flag)))
  #a fixed window of biphenyl (9.00 +/- 3 %) would have missed it
  expect_identical(ident_of(lcqc_identify_peaks(pk, fake_method_peaks()), "biphenyl")$flag, "missing")
  #no toluene: biphenyl cannot be placed
  id <- lcqc_identify_peaks(pk[pk$name != "toluene", ], mp)
  expect_identical(ident_of(id, "toluene")$flag, "missing")
  b <- ident_of(id, "biphenyl")
  expect_identical(c(b$peak_no, b$flag), c(NA, "anchor_missing"))
  expect_true("anchor_missing:biphenyl" %in% attr(id, "flags"))
})

test_that("a choice resolves an ambiguous peak (flag resolved); only own peaks can be chosen", {
  pk <- fake_testmix_peaks(split = TRUE)
  mp <- fake_method_peaks()
  mp$hi[3] <- 6.18
  id <- lcqc_identify_peaks(pk, mp, choice = list(`mp-3` = 3L))
  n <- ident_of(id, "naphthalene")
  expect_identical(c(n$peak_no, n$flag), c(3L, "resolved"))
  expect_identical(n$n_candidates, 2L)
  #the other part of the split peak is now unassigned (above 0.5 %)
  expect_identical(attr(id, "unassigned")$peak_no, 4L)
  expect_identical(attr(id, "flags"), "unassigned_peak")
  expect_error(lcqc_identify_peaks(pk, mp, choice = list(`mp-3` = 99L)), class = "lcqc_ident_choice")
  expect_error(lcqc_identify_peaks(pk, mp, choice = list(`mp-9` = 3L)), class = "lcqc_ident_choice")
  expect_error(lcqc_identify_peaks(pk, mp, choice = c(3L, 4L)), "named")
  #every wrong choice has the class (review of WP1 M1): unnamed, one peak for two method peaks, not a peak number
  expect_error(lcqc_identify_peaks(pk, mp, choice = c(3L, 4L)), class = "lcqc_ident_choice")
  expect_error(lcqc_identify_peaks(pk, mp, choice = list(`mp-3` = 3L, `mp-4` = 3L)), class = "lcqc_ident_choice")
  expect_error(lcqc_identify_peaks(pk, mp, choice = list(`mp-3` = 3.9)), "whole number", class = "lcqc_ident_choice")
  expect_error(lcqc_identify_peaks(pk, mp, choice = list(`mp-3` = 3L, `mp-3` = 4L)), class = "lcqc_ident_choice")
  #a whole number given as text or double is a peak number
  expect_identical(ident_of(lcqc_identify_peaks(pk, mp, choice = list(`mp-3` = "4")), "naphthalene")$peak_no, 4L)
})

test_that("an rrt window includes a peak exactly on its bound (relative retention is a quotient)", {
  pk <- data.frame(peak_no = 1:2, rt = c(3.00, 3.45), area = c(10, 10))
  expect_true(3.45 / 3 > 1.15)   #why a plain comparison fails
  mp <- data.frame(peak_id = 1:2, name = c("a", "b"), id_by = c("rt", "rrt"), anchor_id = c(NA, 1L),
                   lo = c(2.9, 1.10), hi = c(3.1, 1.15))
  id <- lcqc_identify_peaks(pk, mp)
  expect_identical(id$peak_no, 1:2)
  expect_true(all(is.na(id$flag)))
  mp$lo[2] <- 1.15
  mp$hi[2] <- 1.20
  expect_identical(lcqc_identify_peaks(pk, mp)$peak_no, 1:2)
  #a peak clearly outside stays outside
  mp$lo[2] <- 1.151
  expect_identical(lcqc_identify_peaks(pk, mp)$flag[2], "missing")
})

test_that("rule (a) across the rounds: an undecided rt window gives up the peak an rrt peak took", {
  pk <- data.frame(peak_no = 1:4, rt = c(1.0, 4.0, 4.3, 8.0), area = c(10, 10, 10, 10))
  mp <- data.frame(peak_id = 1:3, name = c("uracil", "toluene", "bip"), id_by = c("rt", "rt", "rrt"),
                   anchor_id = c(NA, NA, 1L), lo = c(0.95, 3.8, 4.25), hi = c(1.05, 4.4, 4.35), pick = "flag")
  pk3 <- pk[1:3, ]
  id <- lcqc_identify_peaks(pk3, mp)
  expect_identical(id$peak_no, 1:3)
  expect_identical(id$flag, c(NA, "contested", NA))
  expect_identical(attr(id, "flags"), "contested:toluene")
  #an rrt peak anchored on the undecided window is placed once the window is decided
  mp2 <- rbind(mp, data.frame(peak_id = 4L, name = "late", id_by = "rrt", anchor_id = 2L, lo = 1.95, hi = 2.05,
                              pick = "flag"))
  id <- lcqc_identify_peaks(pk, mp2)
  expect_identical(id$peak_no, 1:4)
  expect_identical(id$flag, c(NA, "contested", NA, NA))
  expect_identical(nrow(attr(id, "unassigned")), 0L)
  #without the rrt pick the window stays undecided
  mp3 <- mp
  mp3$lo[3] <- 9
  mp3$hi[3] <- 9.5
  id <- lcqc_identify_peaks(pk3, mp3)
  expect_identical(id$flag[2:3], c("ambiguous", "missing"))
})

test_that("required given as text is read as 1/0; anything else is refused", {
  pk <- fake_testmix_peaks()[-4, ]   #no biphenyl
  mp <- fake_method_peaks()
  mp$required <- c("1", "1", "1", "1")
  expect_identical(ident_of(lcqc_identify_peaks(pk, mp), "biphenyl")$flag, "missing")
  mp$required <- c("TRUE", "true", "1", "0")
  expect_identical(ident_of(lcqc_identify_peaks(pk, mp), "biphenyl")$flag, "optional_absent")
  mp$required <- c(1L, 1L, NA, 1L)
  expect_error(lcqc_identify_peaks(pk, mp), "required")
  mp$required <- c("1", "1", "yes", "1")
  expect_error(lcqc_identify_peaks(pk, mp), "required")
})

test_that("bad method peak tables are refused", {
  pk <- fake_testmix_peaks()
  mp <- fake_method_peaks()
  expect_error(lcqc_identify_peaks(pk, transform(mp, lo = hi + 1)), "lo <= hi")
  expect_error(lcqc_identify_peaks(pk, transform(mp, pick = "first")), "pick")
  expect_error(lcqc_identify_peaks(pk[, c("peak_no", "area")], mp), "peak_no and rt")
})

test_that("the same result from the bundle peaks and from analysis_peak", {
  db <- local_test_db()
  ids <- db_registry_fixture(db)
  f <- fake_lcqc()
  x <- lcqc_analysis_file_read(f)
  s <- lcqc_analysis_summary(x$content$results_bundle, x$header)
  expect_gt(nrow(s$peaks), 2L)
  #windows around three of the example's peaks
  p <- s$peaks[c(1, 2, 3), ]
  mp <- data.frame(peak_id = 1:3, name = c("p1", "p2", "p3"), lo = p$rt - 0.01, hi = p$rt + 0.01,
                   target = p$rt)
  rec <- lcqc_db_record(db, f, column = ids$columns[["C18-0001"]])
  stored <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT peak_no, rt, area, area_pct FROM analysis_peak WHERE analysis_id = ? ORDER BY peak_no",
                    params = list(rec$analysis_id))
  })
  a <- lcqc_identify_peaks(s$peaks, mp)
  b <- lcqc_identify_peaks(stored, mp)
  expect_identical(a, b)
  expect_identical(a$peak_no, p$peak_no)
})

test_that("the synthetic test mix file has its four peaks where fake_testmix_peaks() puts them", {
  f <- fake_testmix("C18-0001", noise = 0)
  d <- utils::read.csv(f)
  expect_named(d, c("Time", "Signal"))
  expect_identical(nrow(d), 1201L)
  pk <- attr(f, "peaks")
  for (i in seq_len(nrow(pk))) {
    near <- abs(d$Time - pk$rt[i]) < 0.15
    expect_gt(max(d$Signal[near]), 100)
    expect_lt(abs(d$Time[near][which.max(d$Signal[near])] - pk$rt[i]), 0.05)
  }
  #the area of each peak is the area given
  expect_equal(sum(d$Signal) * 0.01, sum(pk$area), tolerance = 0.01)
  expect_identical(attr(f, "sample_id"), "C18-0001")
  expect_identical(nrow(attr(fake_testmix("x", impurity = TRUE), "peaks")), 5L)
})

test_that("method rows stored in the database identify and evaluate the test mix like the pure tables", {
  db <- local_test_db()
  m <- fake_method(db)
  rows <- lcqc_db_read(db, function(con) {
    list(peaks = DBI::dbGetQuery(con, "SELECT * FROM method_peak WHERE version_id = ? ORDER BY seq", params = list(m$version)),
         specs = DBI::dbGetQuery(con, "SELECT * FROM method_spec WHERE version_id = ? ORDER BY seq", params = list(m$version)),
         st = DBI::dbGetQuery(con, "SELECT status, asym_metric FROM method_version WHERE version_id = ?",
                              params = list(m$version)),
         sig = DBI::dbGetQuery(con, "SELECT login FROM signatory")$login,
         tv = DBI::dbGetQuery(con, "SELECT status FROM cert_template_version")$status)
  })
  expect_identical(c(rows$st$status, rows$st$asym_metric), c("approved", "Tf"))
  expect_identical(c(nrow(rows$peaks), nrow(rows$specs)), c(4L, 8L))
  expect_identical(rows$sig, "TESTDOM\\qcm")
  expect_identical(rows$tv, "approved")
  s <- fake_testmix_summary()
  id <- lcqc_identify_peaks(s$peaks, rows$peaks)
  expect_identical(id$peak_no, 1:4)
  expect_identical(id$uid, rows$peaks$uid)
  r <- lcqc_spec_eval(s, id, rows$specs, run_values = list(bp = 150))
  expect_identical(r$pass, rep(1L, 8))
  expect_identical(lcqc_spec_verdict(r, rows$specs), "pass")
  #with an impurity: same names, a blocking flag
  s2 <- fake_testmix_summary(impurity = TRUE)
  id2 <- lcqc_identify_peaks(s2$peaks, rows$peaks)
  expect_identical(id2$peak_no, c(1L, 2L, 4L, 5L))
  expect_true("unassigned_peak" %in% attr(lcqc_spec_eval(s2, id2, rows$specs, list(bp = 150)), "flags"))
})
