#Control charts and capability (Phase 6 part 1, design/phase6_trending_exports_testmixes_spec.md 2.2): I-MR limits
#against a hand-computed example, each Nelson rule with a hitting and a non-hitting sequence, Cp/Cpk/Pp/Ppk one- and
#two-sided, the Bissell interval, the thresholds 8/10/20/25, NA and constant data, variance components on unbalanced
#lots, and the labels of the rules.

hits <- function(v, rule) which(lcqc:::.lcqc_spc_rule_hits(v, 0, 1, 1:8)[, as.character(rule)])

test_that("I-MR limits: a hand-computed example", {
  x <- c(10, 12, 11, 13, 12, 14, 13, 12, 11, 12)
  s <- lcqc:::lcqc_spc(x)
  #MR = 2,1,2,1,2,1,1,1,1: MR-bar = 12/9; centre = 120/10 = 12; sigma = MR-bar/1.128
  expect_equal(s$points$mr, c(NA, 2, 1, 2, 1, 2, 1, 1, 1, 1))
  expect_equal(s$limits$mr_bar, 12 / 9)
  expect_equal(s$limits$center, 12)
  expect_equal(s$limits$sigma, (12 / 9) / 1.128)
  expect_equal(s$limits$ucl, 12 + 3 * (12 / 9) / 1.128)
  expect_equal(s$limits$lcl, 12 - 3 * (12 / 9) / 1.128)
  expect_equal(s$limits$z2_upper, 12 + 2 * (12 / 9) / 1.128)
  expect_equal(s$limits$mr_ucl, 3.267 * 12 / 9)
  expect_equal(round(c(s$limits$ucl, s$limits$lcl, s$limits$mr_ucl), 3), c(15.546, 8.454, 4.356))
  expect_identical(s$limits$n, 10L)
  expect_identical(s$limits$n_mr, 9L)
  expect_true(s$limits$shown)
  expect_true(s$limits$provisional)
  expect_false(s$limits$frozen)
  expect_identical(s$notes, "provisional")
  expect_false(any(s$points$ooc))
  expect_identical(s$points$rules, rep("", 10))
  expect_s3_class(s, "lcqc_spc")
  #a point excluded from the baseline: its two moving ranges leave MR-bar, it is still checked
  s2 <- lcqc:::lcqc_spc(c(x, 30), exclude = 11)
  expect_equal(s2$limits$center, 12)
  expect_equal(s2$limits$mr_bar, 12 / 9)
  expect_true(s2$points$excluded[11] && !s2$points$baseline[11])
  expect_identical(s2$points$rules[11], "1")
  expect_true(s2$points$mr_out[11])
  #a baseline given as indices; frozen limits are used as they are
  s3 <- lcqc:::lcqc_spc(x, baseline = 1:8, min_points = 8)
  expect_equal(s3$limits$center, mean(x[1:8]))
  expect_equal(s3$limits$mr_bar, mean(abs(diff(x[1:8]))))
  s4 <- lcqc:::lcqc_spc(x, limits = list(center = 11, sigma = 0.5, n = 30))
  expect_true(s4$limits$frozen && !s4$limits$provisional)
  expect_equal(c(s4$limits$ucl, s4$limits$mr_bar), c(12.5, 0.5 * 1.128))
  expect_identical(which(s4$points$ooc), c(4L, 6L, 7L))                #13, 14, 13 beyond 12.5 (rule 1)
})

test_that("each Nelson rule: a hitting and a non-hitting sequence; the last point of a run is marked", {
  #1 one point beyond 3 sigma
  expect_identical(hits(c(0, 3.5, 0, -3.1), 1), c(2L, 4L))
  expect_identical(hits(c(2.9, -2.9, 3), 1), integer())
  #2 nine in a row on one side
  expect_identical(hits(rep(0.5, 9), 2), 9L)
  expect_identical(hits(c(rep(-0.5, 10)), 2), c(9L, 10L))
  expect_identical(hits(c(rep(0.5, 8), 0, 0.5), 2), integer())
  expect_identical(hits(c(rep(0.5, 4), -0.5, rep(0.5, 4)), 2), integer())
  #3 six in a row steadily rising or falling (five steps)
  expect_identical(hits(c(-1, -0.6, -0.2, 0.2, 0.6, 1.0), 3), 6L)
  expect_identical(hits(c(1, 0.8, 0.6, 0.4, 0.2, 0, -0.2), 3), c(6L, 7L))
  expect_identical(hits(c(-1, -0.6, -0.2, 0.2, 0.6, 0.5), 3), integer())
  expect_identical(hits(c(-1, -0.6, -0.2, -0.2, 0.6, 1.0), 3), integer())  #a tie breaks the run
  #4 fourteen alternating up and down (13 alternating steps)
  expect_identical(hits(rep(c(0.5, -0.5), 7), 4), 14L)
  expect_identical(hits(rep(c(0.5, -0.5), length.out = 13), 4), integer())
  expect_identical(hits(c(rep(c(0.5, -0.5), 3), -0.5, rep(c(0.5, -0.5), 4)), 4), integer())
  #5 two of three beyond 2 sigma on the same side
  expect_identical(hits(c(0, 2.5, 0, 2.2), 5), 4L)
  expect_identical(hits(c(-2.5, -2.1), 5), 2L)
  expect_identical(hits(c(2.5, 0, 0, 2.5), 5), integer())
  expect_identical(hits(c(2.5, -2.5, 0), 5), integer())
  expect_identical(hits(c(2.5, 2.5, 0), 5), 2L)                           #the third point is not among them
  #6 four of five beyond 1 sigma on the same side
  expect_identical(hits(c(1.5, 1.5, 0, 1.5, 1.5), 6), 5L)
  expect_identical(hits(c(1.5, 1.5, 0, 0, 1.5), 6), integer())
  expect_identical(hits(c(1.5, 1.5, -1.5, 1.5, 1.5), 6), 5L)
  expect_identical(hits(c(-1.5, 1.5, -1.5, 1.5, -1.5), 6), integer())
  #7 fifteen in a row within 1 sigma
  expect_identical(hits(rep(c(0.2, -0.3), length.out = 15), 7), 15L)
  expect_identical(hits(c(rep(0.2, 14), 1.5), 7), integer())
  #8 eight in a row beyond 1 sigma, either side
  expect_identical(hits(rep(c(1.5, -1.5), 4), 8), 8L)
  expect_identical(hits(c(rep(1.5, 7), 0.5), 8), integer())
  #only the rules asked for; the default is 1, 2 and 3; no rules without a positive sigma
  v <- c(0, 2.5, 0, 2.2, rep(0.5, 9))
  frz <- list(center = 0, sigma = 1, n = 25)
  s <- lcqc:::lcqc_spc(v, limits = frz)
  expect_identical(s$rules, 1:3)
  expect_identical(s$points$rules[4], "")
  expect_identical(s$points$rules[13], "2")
  s5 <- lcqc:::lcqc_spc(v, limits = frz, rules = c(5, 2))
  expect_identical(s5$points$rules[c(4, 13)], c("5", "2"))
  expect_identical(lcqc:::lcqc_spc(c(0, 3.5), limits = frz, rules = 1:8)$points$rules, c("", "1"))
  expect_false(any(lcqc:::.lcqc_spc_rule_hits(c(0, 5), 0, 0)))
  expect_error(lcqc:::lcqc_spc(v, rules = 9), "rules")
  #out of specification is marked apart from out of control, after rounding half up to the decimals
  s6 <- lcqc:::lcqc_spc(c(1.34, 1.35, 1.2, 3), limits = list(center = 1.3, sigma = 0.1, n = 25), upper = 1.3,
                        decimals = 1)
  expect_identical(s6$points$oos, c(FALSE, TRUE, FALSE, TRUE))
  expect_identical(s6$points$ooc, c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(lcqc:::lcqc_spc(c(1.3, 1.31), upper = 1.3, upper_incl = FALSE, decimals = 1)$points$oos, c(TRUE, TRUE))
  #the limits are not rounded, as in the verdicts of lcqc_spec_eval(): 1.52 prints 1.5, below a lower limit of 1.54
  expect_identical(lcqc:::lcqc_spc(c(1.52, 1.56), lower = 1.54, decimals = 1)$points$oos, c(TRUE, FALSE))
  expect_identical(lcqc:::lcqc_capability(c(1.52, 1.56), lower = 1.54, decimals = 1)$n_oos, 1L)
  #labels of the rules
  for (lang in c("en", "ru", "tr")) expect_identical(names(lcqc_labels(lang, "spc_rule")), as.character(1:8))
  expect_match(lcqc_labels("ru", "spc_stat")[["control_chart"]], "\u041a\u043e\u043d\u0442\u0440\u043e\u043b\u044c\u043d\u0430\u044f \u043a\u0430\u0440\u0442\u0430")
  expect_match(lcqc_labels("tr", "spc_stat")[["cpk"]], "S\u00fcre\u00e7 yeterlilik indeksi (Cpk)", fixed = TRUE)
})

test_that("capability: Cp, Cpk, Pp, Ppk two- and one-sided, the Bissell interval, observed and expected", {
  x <- c(9, 10, 11, 10, 10, 9, 11, 10, 10, 10)                          #mean 10, s = 2/3
  s <- sqrt(4 / 9)
  cap <- lcqc:::lcqc_capability(x, lower = 8, upper = 13, sigma_within = 0.5)
  expect_equal(cap$mean, 10)
  expect_equal(cap$sd, s)
  expect_equal(cap$cp, 5 / 3)
  expect_equal(cap$cpk, 2 / 1.5)
  expect_equal(cap$pp, 5 / (6 * s))
  expect_equal(cap$ppk, 2 / (3 * s))
  half <- stats::qnorm(0.975) * sqrt(1 / (9 * 10) + (4 / 3)^2 / (2 * 9))
  expect_equal(c(cap$cpk_lower, cap$cpk_upper), 4 / 3 + c(-1, 1) * half)
  expect_equal(round(c(cap$cpk_lower, cap$cpk_upper), 3), c(0.684, 1.983))
  expect_equal(cap$ppm, 1e6 * (stats::pnorm(8, 10, s) + stats::pnorm(13, 10, s, lower.tail = FALSE)))
  expect_identical(cap$n_oos, 0L)
  expect_equal(cap$shapiro_p, stats::shapiro.test(x)$p.value)
  expect_true(cap$shown)
  expect_true("few_points" %in% cap$notes)
  #a 90 % interval is narrower
  c90 <- lcqc:::lcqc_capability(x, lower = 8, upper = 13, sigma_within = 0.5, conf = 0.9)
  expect_lt(c90$cpk_upper - c90$cpk_lower, cap$cpk_upper - cap$cpk_lower)
  #one-sided: no Cp, no Pp; Cpk of that side
  up <- lcqc:::lcqc_capability(x, upper = 13, sigma_within = 0.5)
  expect_true(is.na(up$cp) && is.na(up$pp))
  expect_equal(c(up$cpk, up$ppk), c(2, 3 / (3 * s)))
  lo <- lcqc:::lcqc_capability(x, lower = 8, sigma_within = 0.5)
  expect_equal(c(lo$cpk, lo$ppk), c(4 / 3, 2 / (3 * s)))
  expect_equal(lo$ppm, 1e6 * stats::pnorm(8, 10, s))
  #sigma within from the moving ranges when not given
  expect_equal(lcqc:::lcqc_capability(x, 8, 13)$sigma_within, mean(abs(diff(x))) / 1.128)
  #observed out of specification after rounding half up to the decimals
  o <- lcqc:::lcqc_capability(c(1.34, 1.35, 1.2, 1.26, 1.3, 1.25, 1.29, 1.31, 1.22, 1.28), upper = 1.3, decimals = 1)
  expect_identical(o$n_oos, 1L)
  expect_equal(o$pct_oos, 10)
  expect_identical(lcqc:::lcqc_capability(c(1.34, 1.35), upper = 1.3)$n_oos, 2L)
  #no limits; limits the wrong way round
  expect_true("spec_none" %in% lcqc:::lcqc_capability(x)$notes)
  expect_error(lcqc:::lcqc_capability(x, lower = 2, upper = 1), "lower")
  #not normal
  sk <- lcqc:::lcqc_capability(exp(1:30 / 3), upper = 1e6)
  expect_lt(sk$shapiro_p, 0.05)
  expect_true("not_normal" %in% sk$notes)
})

test_that("thresholds: limits from 8 points, provisional below 20; capability from 10, few points below 25", {
  set.seed(42)
  v <- round(rnorm(40, 10, 0.3), 3)
  s7 <- lcqc:::lcqc_spc(v[1:7])
  expect_false(s7$limits$shown)
  expect_true(is.na(s7$limits$ucl) && is.na(s7$limits$mr_ucl))
  expect_identical(s7$notes, "no_limits")
  expect_true(is.finite(s7$limits$center))
  expect_identical(lcqc:::lcqc_spc(c(v[1:7], 100))$points$rules[8], "1")  #8 points: limits and rules
  expect_true(lcqc:::lcqc_spc(v[1:8])$limits$shown)
  expect_true(lcqc:::lcqc_spc(v[1:19])$limits$provisional)
  expect_false(lcqc:::lcqc_spc(v[1:20])$limits$provisional)
  #the default baseline is the first 25 points
  s40 <- lcqc:::lcqc_spc(v)
  expect_identical(s40$limits$n, 25L)
  expect_identical(which(s40$points$baseline), 1:25)
  expect_equal(s40$limits$center, mean(v[1:25]))
  expect_identical(lcqc:::lcqc_spc(v[1:30], exclude = 2)$limits$n, 25L)
  expect_false(lcqc:::lcqc_spc(v[1:30], exclude = 2)$points$baseline[2])
  #frozen limits from fewer than 8 points are not shown either
  expect_false(lcqc:::lcqc_spc(v, limits = list(center = 10, sigma = 0.3, n = 5))$limits$shown)
  #capability
  c9 <- lcqc:::lcqc_capability(v[1:9], 9, 11)
  expect_false(c9$shown)
  expect_true(is.na(c9$cpk) && is.na(c9$cp) && is.na(c9$ppk))
  expect_true("too_few" %in% c9$notes)
  c10 <- lcqc:::lcqc_capability(v[1:10], 9, 11)
  expect_true(c10$shown && is.finite(c10$cpk))
  expect_true("few_points" %in% c10$notes)
  expect_true("few_points" %in% lcqc:::lcqc_capability(v[1:24], 9, 11)$notes)
  expect_false("few_points" %in% lcqc:::lcqc_capability(v[1:25], 9, 11)$notes)
  #in the chart: capability with the chart's sigma
  sc <- lcqc:::lcqc_spc(v, lower = 9, upper = 11)
  expect_equal(sc$capability$sigma_within, sc$limits$sigma)
  expect_identical(sc$capability$n, 40L)
  expect_null(lcqc:::lcqc_spc(v)$capability)
})

test_that("NA and constant data", {
  x <- c(10, NA, 12, 11, NA, 13, 12, 14, 13, 12, 11, 12)
  s <- lcqc:::lcqc_spc(x)
  expect_identical(s$n, 10L)
  expect_identical(s$limits$n, 10L)
  expect_equal(s$points$mr[c(2, 3, 5, 6)], c(NA, 2, NA, 2))             #to the previous point with a value
  expect_equal(s$limits$center, 12)
  expect_equal(s$limits$mr_bar, 12 / 9)
  expect_false(any(s$points$ooc[is.na(x)]))
  expect_identical(s$points$rules[is.na(x)], c("", ""))
  expect_false(any(s$points$oos[is.na(x)]))
  #all NA, empty
  e <- lcqc:::lcqc_spc(c(NA, NA))
  expect_false(e$limits$shown)
  expect_identical(e$n, 0L)
  expect_identical(nrow(lcqc:::lcqc_spc(numeric())$points), 0L)
  expect_identical(lcqc:::lcqc_capability(numeric(), 1, 2)$n, 0L)
  #constant: sigma zero, no rule marked, no indices
  k <- lcqc:::lcqc_spc(c(rep(5, 25), 6), lower = 4, upper = 7)
  expect_equal(k$limits$sigma, 0)
  expect_true("no_variation" %in% k$notes)
  expect_false(any(k$points$ooc))
  kc <- lcqc:::lcqc_capability(rep(5, 12), 4, 7)
  expect_true(is.na(kc$cp) && is.na(kc$cpk) && is.na(kc$shapiro_p) && is.na(kc$ppm))
  expect_true("no_variation" %in% kc$notes)
})

test_that("lot table and variance components on unbalanced lots", {
  p <- data.frame(lot_id = c(1, 1, 1, 2, 2, 2, 2, 3, 3, 4), lot_number = rep(c("L1", "L2", "L3", "L4"), c(3, 4, 2, 1)),
                  value = c(10, 10.2, 9.9, 10.5, 10.6, 10.4, 10.7, 9.8, 9.9, NA),
                  verdict = c("pass", "pass", "fail", rep("pass", 6), "fail"), stringsAsFactors = FALSE)
  lt <- lcqc:::lcqc_trend_lots(p)
  expect_identical(lt$lot_number, c("L1", "L2", "L3", "L4"))
  expect_identical(lt$n, c(3L, 4L, 2L, 0L))
  expect_identical(lt$n_columns, c(3L, 4L, 2L, 1L))
  expect_identical(lt$n_failed, c(1L, 0L, 0L, 1L))
  expect_equal(lt$mean[1:3], c(mean(c(10, 10.2, 9.9)), 10.55, 9.85))
  expect_equal(lt$sd[2], stats::sd(c(10.5, 10.6, 10.4, 10.7)))
  expect_equal(lt$rsd[3], 100 * stats::sd(c(9.8, 9.9)) / 9.85)
  expect_true(is.na(lt$mean[4]) && is.na(lt$sd[4]))
  expect_identical(c(lt$first, lt$last), c(1L, 4L, 8L, 10L, 3L, 7L, 9L, 10L))
  #variance components against the one-way ANOVA
  vc <- attr(lt, "variance")
  d <- p[!is.na(p$value), ]
  a <- stats::anova(stats::lm(value ~ factor(lot_number), data = d))
  expect_equal(vc$ms_between, a[["Mean Sq"]][1])
  expect_equal(vc$ms_within, a[["Mean Sq"]][2])
  expect_identical(c(vc$g, vc$N, vc$df_between, vc$df_within), c(3L, 9L, 2, 6))
  n0 <- (9 - (9 + 16 + 4) / 9) / 2
  expect_equal(vc$n0, n0)
  expect_equal(vc$sd_between^2, (a[["Mean Sq"]][1] - a[["Mean Sq"]][2]) / n0)
  expect_equal(vc$sd_within^2, a[["Mean Sq"]][2])
  expect_equal(vc$sd_total^2, vc$sd_within^2 + vc$sd_between^2)
  #between-lot variance below zero is set to zero; one lot: no components
  p2 <- data.frame(lot_number = rep(c("A", "B"), each = 3), value = c(1, 3, 2, 1.1, 2.9, 2), stringsAsFactors = FALSE)
  expect_equal(attr(lcqc:::lcqc_trend_lots(p2), "variance")$sd_between, 0)
  expect_true(is.na(attr(lcqc:::lcqc_trend_lots(p2[1:3, ]), "variance")$sd_within))
  expect_error(lcqc:::lcqc_trend_lots(data.frame(value = 1)), "lot_number")
})
