#Replicate injections and %RSD (Phase 3, spec 2.4, 9; critique R4, R5): the harmonised %RSDmax table of USP <621>,
#Ph. Eur. 2.2.46 and JP 2.00 (Table 2.00-1), the JP table for fewer than six injections (General Information G1,
#System Suitability), the statistics of a group and the evaluation of its specifications (mean vs each).

#The harmonised table "Maximum permitted relative standard deviation (assay)": rows B = 2.0, 2.5, 3.0 %, columns
#n = 3, 4, 5, 6 injections.
rsdmax_table <- rbind(`2.0` = c(0.41, 0.59, 0.73, 0.85),
                      `2.5` = c(0.52, 0.74, 0.92, 1.06),
                      `3.0` = c(0.62, 0.89, 1.10, 1.27))
#The JP table "Allowable limits to be attained in the test at 3-5 replicate injections": rows the limit for n = 6
#(1, 2, 3, 4, 5, 10 %), columns n = 5, 4, 3.
jp_table <- rbind(`1` = c(0.88, 0.72, 0.47),
                  `2` = c(1.76, 1.43, 0.95),
                  `3` = c(2.64, 2.15, 1.42),
                  `4` = c(3.52, 2.86, 1.89),
                  `5` = c(4.40, 3.58, 2.37),
                  `10` = c(8.81, 7.16, 4.73))

test_that("%RSDmax reproduces the harmonised table (B 2.0/2.5/3.0 x n 3-6) exactly", {
  got <- t(vapply(c(2.0, 2.5, 3.0), function(b) vapply(3:6, function(n) lcqc_rsd_limit("rsdmax", n, b = b)$limit,
                                                         numeric(1)), numeric(4)))
  dimnames(got) <- dimnames(rsdmax_table)
  expect_identical(got, rsdmax_table)
  #K as the pharmacopoeias print it: 0.6 / sqrt(2) * t(90 %, 5) / sqrt(6) = 0.349
  expect_identical(round(0.6 / sqrt(2) * stats::qt(0.95, 5) / sqrt(6), 3), 0.349)
  r <- lcqc_rsd_limit("rsdmax", 5, b = 2)
  expect_identical(r$detail, list(n = 5L, B = 2, t = 2.132, K = 0.349))
  expect_true(is.na(r$problem))
  expect_identical(jsonlite::fromJSON(lcqc:::.lcqc_canonical_json(r$detail))$t, 2.132)
})

test_that("%RSDmax: n < 3 gives rsd_n, n > 6 the n = 6 limit with a note", {
  for (n in 0:2) {
    r <- lcqc_rsd_limit("rsdmax", n, b = 2)
    expect_true(is.na(r$limit))
    expect_identical(r$problem, "rsd_n")
    expect_identical(r$detail$n, as.integer(n))
  }
  for (n in c(7L, 10L)) {
    r <- lcqc_rsd_limit("rsdmax", n, b = 2)
    expect_identical(r$limit, 0.85)
    expect_identical(r$detail$note, "n > 6: limit for n = 6")
    expect_identical(r$detail$n, n)
  }
  expect_null(lcqc_rsd_limit("rsdmax", 6, b = 2)$detail$note)
  expect_error(lcqc_rsd_limit("rsdmax", 6), "B")
  expect_error(lcqc_rsd_limit("rsdmax", 6, b = 0), "B")
  expect_error(lcqc_rsd_limit("rsdmax", 2.5, b = 2), "whole")
  expect_error(lcqc_rsd_limit("rsdmax", NA, b = 2), "whole")
  expect_error(lcqc_rsd_limit("other", 6, b = 2))
})

test_that("jp_reduced reproduces the JP table (1-10 % at n = 6 -> n = 5/4/3) exactly", {
  got <- t(vapply(c(1, 2, 3, 4, 5, 10), function(l6) vapply(5:3, function(n) lcqc_rsd_limit("jp_reduced", n,
                                                                                             limit6 = l6)$limit,
                                                             numeric(1)), numeric(3)))
  dimnames(got) <- dimnames(jp_table)
  expect_identical(got, jp_table)
  #the JP factor is tabulated to 4 decimals: with the exact factor 10 % at n = 4 would be 7.15, not 7.16
  expect_identical(lcqc:::.lcqc_jp_factor(5:3), c(0.8807, 0.7155, 0.4732))
  expect_identical(lcqc_round_half_up(10 * sqrt(stats::qchisq(0.05, 3) / 3) / sqrt(stats::qchisq(0.05, 5) / 5), 2),
                   7.15)
  r <- lcqc_rsd_limit("jp_reduced", 4, limit6 = 2)
  expect_identical(r$detail, list(n = 4L, limit6 = 2, factor = 0.7155))
  #n = 6: the limit itself; n > 6: the n = 6 limit with the note; n < 3: rsd_n
  expect_identical(lcqc_rsd_limit("jp_reduced", 6, limit6 = 2)$limit, 2)
  r <- lcqc_rsd_limit("jp_reduced", 8, limit6 = 2)
  expect_identical(c(r$limit, r$detail$note), c("2", "n > 6: limit for n = 6"))
  r <- lcqc_rsd_limit("jp_reduced", 2, limit6 = 2)
  expect_identical(c(r$limit, r$problem), c(NA, "rsd_n"))
  expect_error(lcqc_rsd_limit("jp_reduced", 4), "six")
})

test_that("fixed limits: the limit itself from two injections on", {
  expect_identical(lcqc_rsd_limit("fixed", 2, limit6 = 2)$limit, 2)
  expect_identical(lcqc_rsd_limit(n = 10, limit6 = 0.5)$limit, 0.5)
  r <- lcqc_rsd_limit("fixed", 1, limit6 = 2)
  expect_identical(c(r$limit, r$problem), c(NA, "rsd_n"))
})

#A group of injections of the synthetic test mix: per injection, the areas and retention times of the four peaks can
#be set (NULL: as fake_testmix_summary() gives them), Tf of every peak, and an impurity (peak numbers shift).
rep_member <- function(area = NULL, rt = NULL, tf = 1.05, impurity = FALSE, drop = NULL) {
  s <- fake_testmix_summary(impurity = impurity)
  named <- match(c("uracil", "toluene", "naphthalene", "biphenyl"),
                 fake_testmix_peaks(impurity = impurity)$name)
  if (!is.null(area)) s$peaks$area[named] <- area
  if (!is.null(rt)) s$peaks$rt[named] <- rt
  s$results$value[s$results$metric == "Tf"] <- tf
  if (!is.null(drop)) s$peaks <- s$peaks[s$peaks$peak_no != named[drop], ]
  s
}
rep_group <- function(members, mp = fake_method_peaks()) {
  list(summaries = members, idents = lapply(members, function(s) lcqc_identify_peaks(s$peaks, mp)))
}
rep_specs <- function() {
  sp <- fake_method_specs()
  sp$limit_rule <- "fixed"
  sp$rule_b <- NA_real_
  rbind(sp, data.frame(spec_id = 9:12, seq = 9:12, metric = c("rsd_area", "rsd_area", "rsd_rt", "rsd_area"),
                       scope = "replicate", peak_id = c(3L, 3L, 2L, 3L), peak2_id = NA_integer_,
                       lower = NA_real_, upper = c(2.0, NA, 0.5, 1.0), lower_incl = 1L, upper_incl = 1L,
                       decimals = 2L, severity = "release", limit_rule = c("fixed", "rsdmax", "fixed", "jp_reduced"),
                       rule_b = c(NA, 2.0, NA, NA), stringsAsFactors = FALSE))
}

test_that("lcqc_replicate_stats against hand-computed values, by lineage even when peak numbers move", {
  g <- rep_group(list(rep_member(area = c(20, 60, 98, 50), rt = c(1, 4.00, 6.00, 9)),
                      rep_member(area = c(20, 60, 100, 50), rt = c(1, 4.01, 6.02, 9), impurity = TRUE),
                      rep_member(area = c(20, 60, 102, 50), rt = c(1, 4.02, 6.04, 9))))
  st <- lcqc_replicate_stats(g$summaries, g$idents)
  expect_named(st, c("peak_id", "lineage_uid", "name", "quantity", "n", "n_total", "mean", "sd", "rsd", "min", "max"))
  expect_identical(nrow(st), 12L)
  expect_identical(st$quantity[1:3], c("rt", "area", "height"))
  nap <- st[st$name == "naphthalene" & st$quantity == "area", ]
  #98, 100, 102: mean 100, SD (n - 1) 2, %RSD 2
  expect_identical(c(nap$n, nap$n_total), c(3L, 3L))
  expect_equal(c(nap$mean, nap$sd, nap$rsd, nap$min, nap$max), c(100, 2, 2, 98, 102))
  tol <- st[st$name == "toluene" & st$quantity == "rt", ]
  expect_equal(c(tol$mean, tol$sd), c(4.01, 0.01))
  expect_equal(tol$rsd, 100 * 0.01 / 4.01)
  #the same peak in every injection although naphthalene is peak 4 in the second one (impurity)
  expect_identical(g$idents[[2]]$peak_no[3], 4L)
  expect_equal(attr(st, "values")[st$name == "naphthalene" & st$quantity == "area", ], c(98, 100, 102))
  #a constant value: SD 0, %RSD 0
  ura <- st[st$name == "uracil" & st$quantity == "area", ]
  expect_equal(c(ura$sd, ura$rsd), c(0, 0))
  #a peak missing in one injection: n counts the values
  g2 <- rep_group(list(rep_member(), rep_member(drop = 4), rep_member()))
  st2 <- lcqc_replicate_stats(g2$summaries, g2$idents, quantities = "area")
  expect_identical(st2$n[st2$name == "biphenyl"], 2L)
  expect_identical(st2$n_total[1], 3L)
  #one injection: SD and %RSD NA
  st1 <- lcqc_replicate_stats(list(rep_member()), list(g$idents[[1]]))
  expect_true(all(is.na(st1$sd)) && all(is.na(st1$rsd)))
  expect_error(lcqc_replicate_stats(g$summaries, g$idents[1:2]), "one element per injection")
})

test_that("group evaluation: replicate specs with fixed, rsdmax and JP limits", {
  #naphthalene areas 98/100/102 (%RSD 2.00), toluene rt 4.00/4.01/4.02 (%RSD 0.25)
  g <- rep_group(list(rep_member(area = c(20, 60, 98, 50), rt = c(1, 4.00, 6, 9)),
                      rep_member(area = c(20, 60, 100, 50), rt = c(1, 4.01, 6, 9)),
                      rep_member(area = c(20, 60, 102, 50), rt = c(1, 4.02, 6, 9))))
  r <- lcqc_replicate_eval(g$summaries, g$idents, rep_specs(), run_values = rep(list(list(bp = 165)), 3))
  expect_named(r, c("spec_id", "value", "value_printed", "limit_lower", "limit_upper", "pass", "problem", "detail"))
  rr <- r[r$spec_id %in% 9:12, ]
  expect_identical(rr$value_printed, c("2.00", "2.00", "0.25", "2.00"))
  #fixed 2.0 inclusive: 2.00 passes; %RSDmax n = 3, B = 2.0: 0.41; JP 1 % at n = 3: 0.47
  expect_identical(rr$limit_upper, c(2.0, 0.41, 0.5, 0.47))
  expect_identical(rr$pass, c(1L, 0L, 1L, 0L))
  expect_identical(jsonlite::fromJSON(rr$detail[2]), list(B = 2L, K = 0.349, n = 3L, t = 2.92))
  expect_identical(jsonlite::fromJSON(rr$detail[4])$factor, 0.4732)
  expect_identical(lcqc_spec_verdict(r, rep_specs()), "fail")
  expect_s3_class(attr(r, "stats"), "data.frame")
  #two injections: the rules need three (rsd_n), a fixed limit does not
  r2 <- lcqc_replicate_eval(g$summaries[1:2], g$idents[1:2], rep_specs(), run_values = rep(list(list(bp = 165)), 2))
  r2 <- r2[r2$spec_id %in% 9:12, ]
  expect_identical(r2$problem, c(NA, "rsd_n", NA, "rsd_n"))
  expect_identical(r2$pass, c(1L, NA, 1L, NA))
  expect_identical(lcqc_spec_verdict(r2, rep_specs()), "incomplete")
  #a member's own evaluation leaves the replicate specs to the group (rsd_n, n = 1)
  own <- lcqc_spec_eval(g$summaries[[1]], g$idents[[1]], rep_specs(), run_values = list(bp = 165))
  expect_identical(own$problem[own$spec_id %in% 9:12], rep("rsd_n", 4))
  #one injection is not a group
  expect_error(lcqc_replicate_eval(g$summaries[1], g$idents[1], rep_specs()), "at least 2")
  #rules only on rsd_area / rsd_height
  bad <- rep_specs()
  bad$limit_rule[11] <- "rsdmax"
  bad$rule_b[11] <- 2
  expect_error(lcqc_replicate_eval(g$summaries, g$idents, bad), "rsd_area")
})

test_that("mean vs each: the mean passes where one injection fails; each shows the worst injection", {
  g <- rep_group(list(rep_member(tf = 1.00), rep_member(tf = 1.29), rep_member(tf = 1.31)))
  sp <- rep_specs()[2, ]   #Tf of naphthalene 0.90-1.30, 2 decimals
  m <- lcqc_replicate_eval(g$summaries, g$idents, sp)
  expect_equal(m$value, 1.2)
  expect_identical(c(m$value_printed, m$pass), c("1.20", "1"))
  expect_identical(jsonlite::fromJSON(m$detail), list(n = 3L, stat = "mean"))
  e <- lcqc_replicate_eval(g$summaries, g$idents, sp, stat = "each")
  expect_identical(c(e$value_printed, e$pass), c("1.31", "0"))
  expect_identical(jsonlite::fromJSON(e$detail), list(all_within = FALSE, injection = 3L, n = 3L, stat = "each"))
  #all within: each passes and shows the value closest to a limit
  g <- rep_group(list(rep_member(tf = 1.00), rep_member(tf = 1.25), rep_member(tf = 1.10)))
  e <- lcqc_replicate_eval(g$summaries, g$idents, sp, stat = "each")
  expect_identical(c(e$value_printed, e$pass), c("1.25", "1"))
  expect_identical(jsonlite::fromJSON(e$detail)$injection, 2L)
  expect_true(jsonlite::fromJSON(e$detail)$all_within)
  #the whole method under each: N, k, Rs, bp, area % and n_peaks per injection
  e <- lcqc_replicate_eval(g$summaries, g$idents, rep_specs()[1:8, ], stat = "each",
                           run_values = list(list(bp = 160), list(bp = 179), list(bp = 170)))
  expect_identical(e$pass, rep(1L, 8))
  expect_identical(e$value_printed[5], "179")
  m <- lcqc_replicate_eval(g$summaries, g$idents, rep_specs()[1:8, ],
                           run_values = list(list(bp = 160), list(bp = 179), list(bp = 170)))
  expect_identical(m$value_printed[5], "170")
  #an information specification without limits (a test-mix parameter whose limits are not set yet): the value is
  #stored, neither a pass nor a fail, under mean and each (as lcqc_spec_eval() for one injection)
  nl <- transform(rep_specs()[2, ], lower = NA_real_, upper = NA_real_, severity = "info")
  for (stat in c("mean", "each")) {
    r <- lcqc_replicate_eval(g$summaries, g$idents, nl, stat = stat)
    expect_true(is.na(r$pass), info = stat)
    expect_true(is.na(r$problem), info = stat)
    expect_false(is.na(r$value_printed), info = stat)
  }
  one <-lcqc_spec_eval(g$summaries[[1]], g$idents[[1]], nl)
  expect_true(is.na(one$pass))
})

test_that("group evaluation: missing, optional and ambiguous peaks in some injections", {
  #biphenyl (required) missing in injection 2: its specs fail in the group, under mean and each
  g <- rep_group(list(rep_member(), rep_member(drop = 4), rep_member()))
  sp <- rep_specs()
  sp <- rbind(sp, transform(sp[9, ], spec_id = 13L, seq = 13L, peak_id = 4L))
  for (stat in c("mean", "each")) {
    r <- lcqc_replicate_eval(g$summaries, g$idents, sp, stat = stat, run_values = rep(list(list(bp = 165)), 3))
    expect_identical(c(r$pass[7], r$problem[7]), c("0", "missing_peak"))
    expect_identical(jsonlite::fromJSON(r$detail[7])$injections, 2L)
    expect_identical(c(r$pass[13], r$problem[13]), c("0", "missing_peak"))
    expect_identical(lcqc_spec_verdict(r, sp), "fail")
  }
  #optional biphenyl absent from every injection: optional_absent, does not decide
  mp <- fake_method_peaks(required = c(1L, 1L, 1L, 0L))
  g <- rep_group(list(rep_member(drop = 4), rep_member(drop = 4), rep_member(drop = 4)), mp = mp)
  r <- lcqc_replicate_eval(g$summaries, g$idents, sp, run_values = rep(list(list(bp = 165)), 3))
  expect_identical(r$problem[c(7, 13)], c("optional_absent", "optional_absent"))
  expect_true(all(is.na(r$pass[c(7, 13)])))
  #optional biphenyl absent from one injection only: no value (the group cannot be compared)
  g <- rep_group(list(rep_member(), rep_member(drop = 4), rep_member()), mp = mp)
  r <- lcqc_replicate_eval(g$summaries, g$idents, sp, run_values = rep(list(list(bp = 165)), 3))
  expect_identical(r$problem[c(7, 13)], c("no_value", "no_value"))
  #no back pressure in one injection: no value, flag no_bp
  g <- rep_group(list(rep_member(), rep_member(), rep_member()))
  r <- lcqc_replicate_eval(g$summaries, g$idents, sp, run_values = list(list(bp = 165), list(), list(bp = 165)))
  expect_identical(c(r$pass[5], r$problem[5]), c(NA, "no_value"))
  expect_true("no_bp" %in% attr(r, "flags"))
  expect_identical(lcqc_spec_verdict(r, sp), "incomplete")
  expect_error(lcqc_replicate_eval(g$summaries, g$idents, sp, run_values = list(list(bp = 1))), "one list per")
})
