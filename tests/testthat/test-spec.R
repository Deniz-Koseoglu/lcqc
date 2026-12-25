#Specifications of test methods (Phase 3, spec 2.1, 2.3, 4.3, 8): rounding, the metrics, the evaluation per scope, the
#automatic verdict, the method match, the flags and the labels.

eval_testmix <- function(summary = fake_testmix_summary(), ident = NULL, specs = fake_method_specs(),
                         run_values = list(bp = 165), reference = NULL, mp = fake_method_peaks()) {
  if (is.null(ident)) ident <- lcqc_identify_peaks(summary$peaks, mp)
  lcqc_spec_eval(summary, ident, specs, run_values = run_values, reference = reference)
}

test_that("lcqc_round_half_up rounds halves away from zero, robust to binary representation", {
  expect_identical(lcqc_round_half_up(1.25, 1), 1.3)
  expect_identical(lcqc_round_half_up(2.675, 2), 2.68)
  expect_identical(lcqc_round_half_up(1.24, 1), 1.2)
  expect_identical(lcqc_round_half_up(-1.25, 1), -1.3)
  expect_identical(lcqc_round_half_up(1.2499999999, 1), 1.3)
  expect_identical(lcqc_round_half_up(0.5, 0), 1)
  expect_identical(lcqc_round_half_up(12345.5, 0), 12346)
  expect_identical(lcqc_round_half_up(1234, -2), 1200)
  expect_identical(lcqc_round_half_up(c(NA, 0.125), 2), c(NA, 0.13))
  expect_error(lcqc_round_half_up(1, 0.5), "whole")
  expect_identical(.lcqc_spec_printed(c(0.9, 12345.67, -0.04, 1.25), c(2, 0, 1, 1)), c("0.90", "12346", "0.0", "1.3"))
  #values genuinely below the half are not rounded up (a 1e-9 tolerance did: 12001 fails <= 12000)
  expect_identical(lcqc_round_half_up(12000.49999, 0), 12000)
  expect_identical(lcqc_round_half_up(250000.4998, 0), 250000)
  expect_identical(lcqc_round_half_up(1.2449999, 2), 1.24)
})

test_that("lcqc_spec_metrics: scopes, sources and the codes of the metric map", {
  m <- lcqc_spec_metrics()
  expect_named(m, c("metric", "scope", "unit", "source"))
  expect_false(anyDuplicated(m$metric) > 0)
  expect_setequal(m$scope, c("peak", "pair", "column", "replicate"))
  expect_true(all(c("rt", "area", "height", "area_pct", "k", "r", "N_USP", "Nm_EMG", "h_TAN", "W50", "Tf", "As", "SN",
                    "rt_dev_ref") %in% m$metric[m$scope == "peak"]))
  expect_setequal(m$metric[m$scope == "pair"], c("Rs_USP", "Rs_TAN", "Rs_W50_2", "Rs_W0", "alpha", "pv", "k_ratio"))
  #(Phase 6: k_ratio is derived from the stored k of two peaks, unitless)
  expect_identical(unlist(m[m$metric == "k_ratio", c("scope", "unit", "source")], use.names = FALSE),
                   c("pair", "", "derived"))
  expect_setequal(m$metric[m$scope == "column"], c("bp", "t0", "linvel", "porosity", "flowres", "permeability",
                                                   "spermeability", "n_peaks", "pcap"))
  expect_setequal(m$metric[m$scope == "replicate"], c("rsd_rt", "rsd_area", "rsd_height"))
  #every result metric is a code of lcqc_metric_map() with the same scope
  map <- lcqc_metric_map()
  r <- m[m$source == "result", ]
  expect_true(all(r$metric %in% map$metric))
  expect_identical(map$scope[match(r$metric, map$metric)], r$scope)
  expect_identical(m$unit[m$metric %in% c("rt", "rsd_area", "t0")], c("min", "min", "%"))
  #the code lists of method choices are metric codes
  codes <- lcqc_db_codes()
  expect_true(all(c(codes$asym_metric, codes$plate_metric, codes$res_metric) %in% m$metric))
})

test_that("evaluation per scope: values through the identification, rounded as printed, all pass", {
  r <- eval_testmix()
  expect_named(r, c("spec_id", "value", "value_printed", "limit_lower", "limit_upper", "pass", "problem", "detail"))
  expect_identical(r$spec_id, as.numeric(1:8))
  expect_equal(r$value, c(15000, 1.05, 5.0, 3.2, 165, 1.0, 100 * 50 / 210, 4))
  expect_identical(r$value_printed, c("15000", "1.05", "5.0", "3.2", "165", "1.00", "23.8", "4"))
  expect_identical(r$pass, rep(1L, 8))
  expect_true(all(is.na(r$problem)))
  expect_identical(lcqc_spec_verdict(r, fake_method_specs()), "pass")
  expect_identical(attr(r, "flags"), character())
  #the pair is looked up in either order
  sp <- fake_method_specs()
  sp[4, c("peak_id", "peak2_id")] <- c(3L, 2L)
  expect_identical(eval_testmix(specs = sp)$pass[4], 1L)
})

test_that("the impurity shifts peak numbers but the specs still read the named peaks", {
  s <- fake_testmix_summary(impurity = TRUE)
  r <- eval_testmix(summary = s)
  expect_identical(r$pass, rep(1L, 8))
  expect_true("unassigned_peak" %in% attr(r, "flags"))
  #the area % of biphenyl now comes from peak 5
  expect_equal(r$value[7], s$peaks$area_pct[5])
})

test_that("k_ratio (Phase 6): k(peak2) / k(peak), directed, whatever lies between; missing peaks as usual; labels", {
  #k in the fixture: uracil 0, toluene 3, naphthalene 5, biphenyl 8
  sp <- data.frame(spec_id = 1:3, metric = "k_ratio", scope = "pair", peak_id = c(2L, 3L, 2L), peak2_id = c(3L, 2L, 4L),
                   lower = c(1.6, 0.5, 2.0), upper = c(1.7, 0.7, NA), decimals = 2L, stringsAsFactors = FALSE)
  r <- eval_testmix(specs = sp)
  expect_equal(r$value, c(5 / 3, 3 / 5, 8 / 3))
  expect_identical(r$value_printed, c("1.67", "0.60", "2.67"))
  expect_identical(r$pass, c(1L, 1L, 1L))
  expect_true(all(is.na(r$problem)))
  #an impurity between toluene and naphthalene renumbers the peaks: the ratio of the named peaks stays
  expect_equal(eval_testmix(summary = fake_testmix_summary(impurity = TRUE), specs = sp)$value, r$value)
  #a required peak missing: fails (missing_peak); an ambiguous one: not evaluated
  s <- fake_testmix_summary()
  s$peaks <- s$peaks[s$peaks$peak_no != 4, ]
  r <- eval_testmix(summary = s, specs = sp)
  expect_identical(r$problem, c(NA, NA, "missing_peak"))
  expect_identical(r$pass, c(1L, 1L, 0L))
  r <- eval_testmix(summary = fake_testmix_summary(split = TRUE), specs = sp)
  expect_identical(r$problem, c("ambiguous", "ambiguous", NA))
  expect_identical(r$pass[1:2], c(NA_integer_, NA_integer_))
  #no k stored (no void marker), or k of the first peak 0: no value
  s <- fake_testmix_summary()
  s$results <- s$results[s$results$metric != "k", ]
  expect_identical(eval_testmix(summary = s, specs = sp)$problem, rep("no_value", 3))
  sp0 <- data.frame(spec_id = 1, metric = "k_ratio", scope = "pair", peak_id = 1L, peak2_id = 2L, lower = 1,
                    decimals = 1L)
  expect_identical(eval_testmix(specs = sp0)$problem, "no_value")
  #labels in three languages, and the specification text
  lab <- vapply(c("en", "ru", "tr"), function(l) lcqc_labels(l, "metric")[["k_ratio"]], "")
  expect_identical(lab[["en"]], "Retention factor ratio (k2/k1)")
  expect_true(all(grepl("k2/k1", lab, fixed = TRUE)))
  expect_false(anyDuplicated(lab) > 0)
  expect_true(all(validUTF8(lab)))
  expect_type(lcqc_spec_format(list(metric = "k_ratio", lower = 1.6, upper = 1.7, decimals = 2), lang = "ru"), "character")
})

test_that("inclusive and exclusive bounds are compared on the printed value", {
  sp <- fake_method_specs()[2, ]   #Tf 0.90-1.30, 2 decimals
  s <- fake_testmix_summary()
  set_tf <- function(v) { s$results$value[s$results$metric == "Tf"] <- v; s }
  ev <- function(v, sp) eval_testmix(summary = set_tf(v), specs = sp)
  expect_identical(ev(1.304, sp)$pass, 1L)        #prints 1.30 <= 1.30
  expect_identical(ev(1.305, sp)$pass, 0L)        #prints 1.31
  expect_identical(ev(0.895, sp)$pass, 1L)        #prints 0.90 (half up)
  expect_identical(ev(0.8949, sp)$pass, 0L)       #prints 0.89
  sp$upper_incl <- 0L
  sp$lower_incl <- 0L
  expect_identical(ev(1.304, sp)$pass, 0L)        #1.30 < 1.30 is false
  expect_identical(ev(0.895, sp)$pass, 0L)
  expect_identical(ev(1.0, sp)$value_printed, "1.00")
})

test_that("missing, optional, ambiguous peaks and missing values: pass 0 or NA with their problem", {
  #biphenyl missing (required): its area % spec fails
  s <- fake_testmix_summary()
  s$peaks <- s$peaks[s$peaks$peak_no != 4, ]
  r <- eval_testmix(summary = s)
  expect_identical(c(r$pass[7], r$problem[7]), c("0", "missing_peak"))
  expect_identical(lcqc_spec_verdict(r, fake_method_specs()), "fail")
  #optional and absent: not evaluated, does not decide
  r <- eval_testmix(summary = s, mp = fake_method_peaks(required = c(1L, 1L, 1L, 0L)))
  expect_identical(c(r$pass[7], r$problem[7]), c(NA, "optional_absent"))
  expect_identical(lcqc_spec_verdict(r, fake_method_specs()), "pass")
  #ambiguous naphthalene (split, flag): N, Tf, k and Rs not evaluated -> incomplete
  s <- fake_testmix_summary(split = TRUE)
  mp <- fake_method_peaks()
  r <- eval_testmix(summary = s, mp = mp)
  expect_identical(r$problem[1:4], rep("ambiguous", 4))
  expect_true(all(is.na(r$pass[1:4])))
  expect_identical(lcqc_spec_verdict(r, fake_method_specs()), "incomplete")
  expect_true("ambiguous:naphthalene" %in% attr(r, "flags"))
  #no back pressure: no value, flag no_bp, incomplete
  r <- eval_testmix(run_values = list())
  expect_identical(c(r$pass[5], r$problem[5]), c(NA, "no_value"))
  expect_true("no_bp" %in% attr(r, "flags"))
  expect_identical(lcqc_spec_verdict(r, fake_method_specs()), "incomplete")
  #back pressure from the summary (tab 9, bar) when no run value is given and the method's unit is bar
  s <- fake_testmix_summary()
  s$results <- rbind(s$results, data.frame(metric = "bp", peak_no = 0L, peak2_no = 0L, value = 190, value_text = NA))
  r <- eval_testmix(summary = s, run_values = list(bp_unit = "bar"))
  expect_identical(c(r$value[5], r$pass[5]), c(190, 0))
  expect_identical(jsonlite::fromJSON(r$detail[5])$source, "file")
  expect_false("no_bp" %in% attr(r, "flags"))
  #a run value wins over the summary's
  r <- eval_testmix(summary = s, run_values = list(bp = "170", bp_unit = "bar"))
  expect_identical(r$pass[5], 1L)
  expect_true(is.na(r$detail[5]))
  #the summary's value is in bar: not used for a method in psi, nor when the unit is not given
  for (rv in list(list(bp_unit = "psi"), list())) {
    r <- eval_testmix(summary = s, run_values = rv)
    expect_identical(c(r$pass[5], r$problem[5]), c(NA, "no_value"))
    expect_true("no_bp" %in% attr(r, "flags"))
  }
  #names are matched exactly (run_values$bp would partially match bp_system)
  r <- eval_testmix(run_values = list(bp_system = 20))
  expect_identical(c(r$pass[5], r$problem[5]), c(NA, "no_value"))
})

test_that("0/1 flags given as text are read as such; inclusive limits stay inclusive", {
  sp <- fake_method_specs()[2, ]   #Tf 0.90-1.30, 2 decimals
  s <- fake_testmix_summary()
  s$results$value[s$results$metric == "Tf"] <- 1.30
  for (incl in list("1", "TRUE", TRUE, 1)) {
    sp$upper_incl <- incl
    expect_identical(eval_testmix(summary = s, specs = sp)$pass, 1L)
  }
  sp$upper_incl <- "0"
  expect_identical(eval_testmix(summary = s, specs = sp)$pass, 0L)
  sp$upper_incl <- NA
  expect_error(eval_testmix(summary = s, specs = sp), "upper_incl")
  sp$upper_incl <- "yes"
  expect_error(eval_testmix(summary = s, specs = sp), "upper_incl")
})

test_that("the specific permeability (stored in mm2) is evaluated in 1e-14 m2", {
  m <- lcqc_spec_metrics()
  expect_identical(m$unit[m$metric == "spermeability"], "1e-14 m2")
  s <- fake_testmix_summary()
  s$results <- rbind(s$results, data.frame(metric = "spermeability", peak_no = 0L, peak2_no = 0L, value = 3.87e-8,
                                           value_text = NA))
  sp <- data.frame(spec_id = 1L, metric = "spermeability", scope = "column", lower = 3.5, upper = 4.5, decimals = 1L)
  r <- eval_testmix(summary = s, specs = sp)
  expect_equal(r$value, 3.87)
  expect_identical(c(r$value_printed, r$pass), c("3.9", "1"))
  sp$lower <- 4
  expect_identical(eval_testmix(summary = s, specs = sp)$pass, 0L)
})

test_that("anchor missing, replicate specs, rt_dev_ref with and without a reference, Nm without a length", {
  mp <- fake_method_peaks(rrt = TRUE)
  s <- fake_testmix_summary()
  s$peaks <- s$peaks[s$peaks$peak_no != 2, ]   #no toluene
  r <- eval_testmix(summary = s, mp = mp)
  expect_identical(r$problem[7], "no_value")
  expect_identical(jsonlite::fromJSON(r$detail[7])$flag, "anchor_missing")
  expect_identical(r$problem[4], "missing_peak")   #the pair with toluene fails
  sp <- data.frame(spec_id = 1:3, metric = c("rsd_area", "rt_dev_ref", "Nm_USP"),
                   scope = c("replicate", "peak", "peak"), peak_id = c(3L, 3L, 3L), lower = c(NA, -2, 50000),
                   upper = c(2, 2, NA), decimals = c(2L, 1L, 0L), stringsAsFactors = FALSE)
  r <- eval_testmix(specs = sp)
  expect_identical(r$problem, c("rsd_n", "no_reference", "no_value"))
  expect_true(all(is.na(r$pass)))
  ref <- structure(data.frame(lineage_uid = "L-nap", rt = 5.9), analysis = "A-000101")
  r <- eval_testmix(specs = sp, reference = ref)
  expect_equal(r$value[2], 100 * (6 - 5.9) / 5.9)
  expect_identical(c(r$value_printed[2], r$pass[2]), c("1.7", "1"))
  expect_identical(jsonlite::fromJSON(r$detail[2])$reference, "A-000101")
})

test_that("the verdict: info rows never decide; any fail -> fail; any NA -> incomplete; nothing -> incomplete", {
  sp <- fake_method_specs()
  res <- data.frame(spec_id = 1:8, pass = c(1L, 1L, 1L, 1L, 1L, 0L, 1L, 1L), problem = NA_character_)
  expect_identical(lcqc_spec_verdict(res, sp), "pass")             #spec 6 is info
  res$pass[6] <- NA
  expect_identical(lcqc_spec_verdict(res, sp), "pass")
  res$pass[1] <- NA
  expect_identical(lcqc_spec_verdict(res, sp), "incomplete")
  res$pass[2] <- 0L
  expect_identical(lcqc_spec_verdict(res, sp), "fail")
  res$pass[2] <- 1L
  res$problem[1] <- "optional_absent"
  expect_identical(lcqc_spec_verdict(res, sp), "pass")
  expect_identical(lcqc_spec_verdict(res[6, ], sp), "incomplete")  #only info
  expect_identical(lcqc_spec_verdict(res[0, ], sp), "incomplete")
  expect_identical(lcqc_spec_verdict(res[-6, ], NULL), "pass")      #no severity: all release
})

test_that("bad specification tables are refused", {
  sp <- fake_method_specs()
  expect_error(eval_testmix(specs = transform(sp, decimals = NA)), "decimals")
  expect_error(eval_testmix(specs = transform(sp, scope = "lot")), "scope")
  expect_error(lcqc_spec_eval(fake_testmix_summary(), NULL, sp), "lcqc_identify_peaks")
})

test_that("method match: without a peak table as in 1.3.0; with one, the peak-number fields do not count", {
  v <- fake_settings()
  v$perf$res$peaks1_manual$value <- "2"
  v$perf$res$t0_mode$selected <- "peak"
  a <- v
  a$perf$res$peaks1_manual$value <- "3"
  a$rpr$pnms <- "uracil, toluene"
  a$rpr$tpars_sn <- "C18-0001"
  expect_identical(lcqc_method_match(v, v), 1L)
  expect_identical(lcqc_method_match(a, v), 0L)
  expect_identical(lcqc_method_match(a, v, named = TRUE), 1L)
  expect_identical(lcqc_method_match(a, lcqc_settings_hash(a)), 1L)
  expect_error(lcqc_method_match(a, lcqc_settings_hash(a), named = TRUE), "settings")
  #a text that is not a SHA-256 (the stored settings_json, say) is refused, not compared as a hash
  expect_error(lcqc_method_match(a, as.character(jsonlite::toJSON(a, auto_unbox = TRUE))), "settings_sha256")
  expect_identical(lcqc_method_match(a, toupper(lcqc_settings_hash(a))), 1L)
  #a mode field is part of the method
  b <- a
  b$perf$res$t0_mode$selected <- "manual"
  expect_identical(lcqc_method_match(b, v, named = TRUE), 0L)
  expect_identical(lcqc_method_match(NULL, v), NA_integer_)
  #the stored settings hash is unchanged
  expect_identical(lcqc_settings_hash(v), lcqc_settings_hash(v))
  expect_false(identical(.lcqc_settings_hash_core(v), lcqc_settings_hash(v)))
  w <- v
  for (p in LCQC_PEAK_NUMBER_FIELDS) w <- .lcqc_path_drop(w, p)
  w$rpr <- w$rpr[!startsWith(names(w$rpr), "spec_")]
  expect_identical(.lcqc_settings_hash_core(v), lcqc_settings_hash(w))
  expect_true(all(vapply(LCQC_PEAK_NUMBER_FIELDS, is.character, logical(1))))
})

test_that("method match: tab 9's specification texts do not count for a version with named peaks (decided 2026-12-25)", {
  v <- fake_settings()
  expect_true(all(c("spec_USP", "spec_Tf", "metric_USP") %in% names(v$rpr)))
  #the arming filled the texts from the method's specifications (and the peak numbers from the identification)
  a <- v
  a$rpr$spec_USP <- "\u2265 12\u00a0000 (naphthalene)"
  a$rpr$spec_Tf <- "\u2264 1.5"
  a$rpr$peak_indices <- "1,2,4,5"
  expect_identical(lcqc_method_match(a, v, named = TRUE), 1L)
  #a text the user changed by hand afterwards: still the method
  b <- a
  b$rpr$spec_USP <- "my own text"
  expect_identical(lcqc_method_match(b, v, named = TRUE), 1L)
  #...in either direction (the version's own texts do not count either)
  expect_identical(lcqc_method_match(v, b, named = TRUE), 1L)
  #the 1.3.0 comparison (a version without named peaks, the stored settings_sha256) counts them, unchanged
  s <- v
  s$rpr$spec_USP <- ">10000"
  expect_identical(lcqc_method_match(s, v), 0L)
  expect_identical(lcqc_method_match(s, lcqc_settings_hash(v)), 0L)
  expect_identical(lcqc_method_match(s, lcqc_settings_hash(s)), 1L)
  expect_false(identical(lcqc_settings_hash(s), lcqc_settings_hash(v)))
  #only the texts: the metric choices of tab 9 and the other report fields still count for a named version
  m <- v
  m$rpr$metric_TAN <- !isTRUE(v$rpr$metric_TAN)
  expect_identical(lcqc_method_match(m, v, named = TRUE), 0L)
  m <- v
  m$rpr$which_chart$selected <- "other"
  expect_identical(lcqc_method_match(m, v, named = TRUE), 0L)
  #an rpr that held only specification texts is as no rpr at all
  expect_identical(.lcqc_settings_hash_core(list(integ = list(a = 1), rpr = list(spec_USP = "x"))),
                   .lcqc_settings_hash_core(list(integ = list(a = 1))))
  #...and so is an rpr left with only fields the settings hash leaves out anyway (the font size, report texts), or
  #an empty one (gate review: these gave a false deviation)
  expect_identical(lcqc_method_match(list(x = 1, rpr = list(spec_USP = ">= 1")),
                                     list(x = 1, rpr = list(spec_USP = "", fontsize = 12)), named = TRUE), 1L)
  expect_identical(lcqc_method_match(list(x = 1, rpr = list(tpars_sn = "C-1", spec_As = "<= 2")),
                                     list(x = 1, rpr = setNames(list(), character())), named = TRUE), 1L)
  expect_identical(lcqc_method_match(list(x = 1, rpr = list(fontsize = 9)), list(x = 1), named = TRUE), 1L)
  expect_identical(lcqc_method_match(list(x = 1, rpr = list(metric_USP = TRUE)), list(x = 1), named = TRUE), 0L)
  #both sides of every named comparison are this one function: the engine's match_sha256 and lcqc_method_match()
  expect_identical(.lcqc_settings_hash_core(a), .lcqc_settings_hash_core(v))
})

test_that("flags: the list of 4.3 with blocking and help keys; flag codes are a code list", {
  f <- lcqc_flags()
  expect_named(f, c("flag", "blocking", "suffix", "stage", "help_key"))
  expect_identical(f$flag, lcqc_db_codes()$flag)
  expect_false(anyDuplicated(f$flag) > 0)
  expect_true(all(f$blocking[f$flag %in% c("ambiguous", "contested", "anchor_missing", "unassigned_peak",
                                           "ident_mismatch", "serial_conflict", "injection_gap")]))
  expect_false(any(f$blocking[f$flag %in% c("missing", "optional_absent", "mixed_acq_method", "no_bp")]))
  expect_identical(f$suffix[f$flag == "ambiguous"], "peak")
  expect_identical(f$suffix[f$flag == "error"], "step")
})

test_that("labels: every code of every code list, every metric, flag help and units in en, ru and tr, distinct", {
  codes <- lcqc_db_codes()
  #(WP3: the batch words, design/phase3_certificates_spec.md 4.1-4.3)
  groups <- c(names(codes), "metric", "unit", "flag_help", "batch_summary", "batch_reason", "batch_refusal",
              "batch_run_status", "batch_report", "batch_save")
  #(WP4: the certificate words, design/phase3_certificates_spec.md 5.10, 8)
  cert_groups <- c("cert_term", "cert_section", "cert_field", "cert_col", "cert_release", "cert_rule", "cert_verify",
                   "template_problem")
  groups <- c(groups, cert_groups)
  #(WP5: the refusal codes of lcqc_db_rule (A1, R/labels.R); the certificate states and method-check codes (A2,
  #R/cert_labels.R))
  wp5_groups <- c("db_rule", "cert_state", "method_check")
  groups <- c(groups, wp5_groups)
  #(Phase 6: the groups of R/trend_labels.R, R/export_labels.R and R/testmix_labels.R, each checked like the
  #certificate groups)
  p6_groups <- unique(c(lcqc:::.lcqc_spc_label_rows()$what, lcqc:::.lcqc_export_label_rows()$what,
                        lcqc:::.lcqc_testmix_label_rows()$what))
  groups <- c(groups, p6_groups)
  cert_groups <- c(cert_groups, p6_groups)
  for (lang in c("en", "ru", "tr")) {
    for (g in "db_rule") {
      expect_identical(names(lab_g <- lcqc_labels(lang, g)), names(lcqc_labels("en", g)))
      expect_false(anyDuplicated(lab_g) > 0, label = paste(lang, g, "labels distinct"))
      expect_true(all(nzchar(lab_g)))
    }
    lab <- lcqc_labels(lang)
    expect_setequal(names(lab), groups)
    for (g in cert_groups) {
      expect_identical(names(lab[[g]]), names(lcqc_labels("en", g)))
      expect_false(anyDuplicated(lab[[g]]) > 0, label = paste(lang, g, "labels distinct"))
    }
    for (g in names(codes)) {
      expect_setequal(names(lab[[g]]), codes[[g]])
      expect_false(anyDuplicated(lab[[g]]) > 0, label = paste(lang, g, "labels distinct"))
    }
    expect_setequal(names(lab$metric), lcqc_spec_metrics()$metric)
    expect_false(anyDuplicated(lab$metric) > 0)
    expect_setequal(names(lab$flag_help), lcqc_flags()$help_key)
    expect_true(all(c("min", "%", "bar") %in% names(lab$unit)))
    #every unit a metric is evaluated in has a label
    u <- unique(lcqc_spec_metrics()$unit)
    expect_true(all(u[nzchar(u)] %in% names(lab$unit)), label = paste(lang, "metric units labelled"))
    expect_true(all(nzchar(unlist(lab))))
    expect_true(all(validUTF8(unlist(lab))))
  }
  #Russian and Turkish are translations, not copies of the English
  en <- lcqc_labels("en", "auto_verdict")
  expect_identical(unname(lcqc_labels("ru", "auto_verdict")),
                   c("Соответствует",
                     "Не соответствует",
                     "Не завершено"))
  expect_identical(unname(lcqc_labels("tr", "auto_verdict")), c("Uygun", "Uygun değil", "Eksik"))
  expect_identical(unname(en), c("Pass", "Fail", "Incomplete"))
  expect_identical(lcqc_labels("en+ru", "auto_verdict"), en)
  expect_type(lcqc_labels("en", c("flag", "unit")), "list")
  expect_error(lcqc_labels("de"), "lang")
  expect_error(lcqc_labels("en", "planets"), "Unknown")
  #the package source stays ASCII
  src <- testthat::test_path("..", "..", "R", "labels.R")
  if (file.exists(src)) expect_false(any(grepl("[^\x01-\x7f]", readLines(src, warn = FALSE), perl = TRUE)))
})

#~~~ WP1 rest: lcqc_spec_parse() and lcqc_spec_format() (spec 2.3, 5.10; critique F14, F29, R19, R20) ~~~

#The parsed limits as a plain vector: lower, upper, lower_incl, upper_incl, decimals.
parsed <- function(text) {
  r <- lcqc_spec_parse(text)
  c(r$lower, r$upper, r$lower_incl, r$upper_incl, r$decimals)
}
parse_reason <- function(text) tryCatch({ lcqc_spec_parse(text); "parsed" }, lcqc_spec_parse = function(e) e$reason)

test_that("lcqc_spec_parse reads the one-sided forms in use (EN, RU, TR, signs, words)", {
  ge12000 <- c(12000, NA, 1, 1, 0)
  for (t in c(">= 12000", "≥ 12 000", "≥ 12 000", "≥ 12 000", "=> 12000", "NLT 12000",
              "nlt 12000", "NLT 12'000", "not less than 12000", "min. 12000", "minimum 12000", "≥12000",
              "не менее 12000", "Не менее 12 000",
              "en az 12000", "En az 12 000")) {
    expect_identical(parsed(t), ge12000, info = t)
  }
  expect_identical(parsed(">10000"), c(10000, NA, 0, 1, 0))
  expect_identical(parsed("более 10000"), c(10000, NA, 0, 1, 0))
  le15 <- c(NA, 1.5, 1, 1, 1)
  for (t in c("NMT 1.5", "<= 1.5", "≤ 1.5", "=< 1,5", "max 1.5", "not more than 1.5",
              "не более 1,5", "en fazla 1,5", "en çok 1,5")) {
    expect_identical(parsed(t), le15, info = t)
  }
  expect_identical(parsed("< 2"), c(NA, 2, 1, 0, 0))
  expect_identical(parsed("менее 2"), c(NA, 2, 1, 0, 0))
  #units are kept as typed, not converted
  r <- lcqc_spec_parse("<= 2.0 %")
  expect_identical(c(r$upper, r$decimals), c(2, 1))
  expect_identical(attr(r, "unit"), "%")
  expect_identical(attr(lcqc_spec_parse("≤ 180 bar"), "unit"), "bar")
  expect_identical(attr(lcqc_spec_parse("NLT 12000 plates/m"), "unit"), "plates/m")
  expect_true(is.na(attr(lcqc_spec_parse("NLT 12000"), "unit")))
  #decimals as typed
  expect_identical(lcqc_spec_parse(">= 0.90")$decimals, 2L)
  expect_identical(lcqc_spec_parse("NLT 0,800")$lower, 0.8)
  expect_identical(lcqc_spec_parse("NLT 0,800")$decimals, 3L)
})

test_that("lcqc_spec_parse reads ranges, decimal commas, thousands and signs", {
  expect_identical(parsed("0.8-1.2"), c(0.8, 1.2, 1, 1, 1))
  expect_identical(parsed("0,80–1,20"), c(0.8, 1.2, 1, 1, 2))
  expect_identical(parsed("0.80 — 1.20"), c(0.8, 1.2, 1, 1, 2))
  expect_identical(parsed("0.8 to 1.2"), c(0.8, 1.2, 1, 1, 1))
  expect_identical(parsed("0.8...1.2"), c(0.8, 1.2, 1, 1, 1))
  expect_identical(parsed("between 0.8 and 1.20"), c(0.8, 1.2, 1, 1, 2))
  expect_identical(parsed("от 0,8 до 1,2"), c(0.8, 1.2, 1, 1, 1))
  expect_identical(parsed("0,8 ile 1,2 arasında"), c(0.8, 1.2, 1, 1, 1))
  expect_identical(parsed("1.00 ± 0.05"), c(0.95, 1.05, 1, 1, 2))
  expect_identical(parsed("1.00 +/- 0.05"), c(0.95, 1.05, 1, 1, 2))
  expect_identical(parsed("−2.0–2.0"), c(-2, 2, 1, 1, 1))
  expect_identical(parsed("-2.0 - -1.0"), c(-2, -1, 1, 1, 1))
  expect_identical(parsed("12 000 - 15 000"), c(12000, 15000, 1, 1, 0))
  r <- lcqc_spec_parse("0.95 - 1.05 min")
  expect_identical(c(r$lower, r$upper), c(0.95, 1.05))
  expect_identical(attr(r, "unit"), "min")
  #thousands with a decimal mark, or more than one group: not ambiguous
  expect_identical(lcqc_spec_parse(">= 12,000.5")$lower, 12000.5)
  expect_identical(lcqc_spec_parse(">= 1.000,5")$lower, 1000.5)
  expect_identical(lcqc_spec_parse(">= 1,000,000")$lower, 1e6)
  expect_identical(lcqc_spec_parse(">= 1.000.000")$lower, 1e6)
  expect_identical(lcqc_spec_parse("NLT 1234,500")$lower, 1234.5)
})

test_that("lcqc_spec_parse refuses what it cannot read, with a reason", {
  expect_identical(parse_reason("1,500"), "ambiguous_comma")
  expect_identical(parse_reason(">= 1,500"), "ambiguous_comma")
  expect_identical(parse_reason("NMT 12,000"), "ambiguous_comma")
  expect_identical(parse_reason("1,500-2,000"), "ambiguous_comma")
  expect_identical(parse_reason("12000"), "no_operator")
  expect_identical(parse_reason(""), "empty")
  expect_identical(parse_reason("   "), "empty")
  expect_identical(parse_reason(NA), "empty")
  expect_identical(parse_reason("abc"), "unrecognised")
  expect_identical(parse_reason(">= 1 2"), "unrecognised")
  expect_identical(parse_reason(">= 12000 <= 15000"), "unrecognised")
  expect_identical(parse_reason("NLT 12000 #1"), "unrecognised")
  expect_identical(parse_reason("1.2-0.8"), "reversed")
  expect_identical(parse_reason(">= 0.1234567"), "decimals")
  e <- tryCatch(lcqc_spec_parse("1,500"), error = function(e) e)
  expect_s3_class(e, "lcqc_spec_parse")
  expect_s3_class(e, "lcqc_error")
  expect_identical(e$text, "1,500")
  expect_match(conditionMessage(e), "decimal")
  expect_error(lcqc_spec_parse(c(">1", ">2")), "one string")
})

test_that("lcqc_spec_format writes limits per language: signs, en dash, decimal comma, thin-space thousands, units", {
  sp <- fake_method_specs()
  th <- " "
  expect_identical(lcqc_spec_format(sp),
                   c(paste0("≥ 12", th, "000"), "0.90–1.30", "≥ 4.0", "≥ 2.0", "≤ 180 bar",
                     "0.95–1.05 min", "≥ 10.0 %", "≤ 6"))
  expect_identical(lcqc_spec_format(sp, "ru")[c(2, 5, 6)],
                   c("0,90–1,30", "≤ 180 бар", "0,95–1,05 мин"))
  expect_identical(lcqc_spec_format(sp, "tr")[c(1, 2, 6)], c(paste0("≥ 12", th, "000"), "0,90–1,30",
                                                              "0,95–1,05 dk"))
  #a bilingual rendition uses its first language
  expect_identical(lcqc_spec_format(sp[2, ], "ru+en"), "0,90–1,30")
  #limits are rounded half up to the decimals; four digits are not grouped; exclusive bounds; negative ranges
  expect_identical(lcqc_spec_format(list(lower = 5000, decimals = 0, metric = "N_USP")), "≥ 5000")
  expect_identical(lcqc_spec_format(list(lower = 0.895, decimals = 2, metric = "Tf")), "≥ 0.90")
  expect_identical(lcqc_spec_format(list(lower = 0.9, upper = 1.3, lower_incl = 0, decimals = 2, metric = "Tf")),
                   "> 0.90 and ≤ 1.30")
  expect_identical(lcqc_spec_format(list(lower = 0.9, upper = 1.3, upper_incl = 0, decimals = 2, metric = "Tf"), "ru"),
                   "≥ 0,90 и < 1,30")
  expect_identical(lcqc_spec_format(list(lower = -2, upper = 2, decimals = 1, metric = "rt_dev_ref")),
                   "−2.0 – 2.0 %")
  expect_identical(lcqc_spec_format(list(upper = 1250000.5, decimals = 1, unit = "psi"), "tr"),
                   paste0("≤ 1", th, "250", th, "000,5 psi"))
  expect_identical(lcqc_spec_format(list(lower = 3.9, decimals = 1, metric = "spermeability")), "≥ 3.9 10⁻¹⁴ m²")
  expect_true(is.na(lcqc_spec_format(list(decimals = 1, metric = "Tf"))))
  expect_error(lcqc_spec_format(sp, "de"), "lang")
})

test_that("lcqc_spec_format: %RSD specs with fixed, %RSDmax and JP limits, the rule basis on request", {
  rs <- list(metric = "rsd_area", scope = "replicate", limit_rule = "rsdmax", rule_b = 2, decimals = 2)
  expect_identical(lcqc_spec_format(c(rs, n = 6)), "%RSD area ≤ 0.85")
  expect_identical(lcqc_spec_format(c(rs, n = 6), basis = TRUE), "%RSD area ≤ 0.85 (Harmonised %RSDmax, n = 6, B = 2.0)")
  expect_identical(lcqc_spec_format(c(rs, n = 5), "ru"), "%RSD площади ≤ 0,73")
  #the effective limit of an evaluation wins; without n or a limit: the rule itself
  expect_identical(lcqc_spec_format(c(rs, limit_upper = 0.59)), "%RSD area ≤ 0.59")
  expect_identical(lcqc_spec_format(rs, "tr"), "%RSD alan ≤ %RSDmax")
  expect_identical(lcqc_spec_format(rs, basis = TRUE), "%RSD area ≤ %RSDmax (Harmonised %RSDmax, B = 2.0)")
  jp <- list(metric = "rsd_area", scope = "replicate", limit_rule = "jp_reduced", upper = 1, decimals = 2)
  expect_identical(lcqc_spec_format(jp), "%RSD area ≤ 1.00 (n = 6)")
  expect_identical(lcqc_spec_format(c(jp, n = 4)), "%RSD area ≤ 0.72")
  expect_identical(lcqc_spec_format(c(jp, n = 4), basis = TRUE),
                   "%RSD area ≤ 0.72 (JP limit for fewer injections, n = 4; n = 6: 1.00)")
  expect_identical(lcqc_spec_format(list(metric = "rsd_rt", scope = "replicate", upper = 0.5, decimals = 1)),
                   "%RSD tR ≤ 0.5")
  expect_identical(lcqc_spec_format(list(metric = "rsd_height", upper = 2, decimals = 1), "tr"),
                   "%RSD yükseklik ≤ 2,0")
})

test_that("what lcqc_spec_format writes, lcqc_spec_parse reads back (en, ru, tr)", {
  specs <- list(list(lower = 12000, decimals = 0, metric = "N_USP"), list(lower = 0.9, upper = 1.3, decimals = 2),
                list(upper = 180, decimals = 0, metric = "bp"), list(lower = 12000.5, decimals = 1),
                list(lower = -2, upper = 2, decimals = 1, metric = "rt_dev_ref"), list(upper = 2, upper_incl = 0, decimals = 1))
  for (lang in c("en", "ru", "tr")) {
    for (s in specs) {
      txt <- lcqc_spec_format(s, lang)
      r <- lcqc_spec_parse(txt)
      expect_identical(c(r$lower, r$upper, r$lower_incl, r$upper_incl, r$decimals),
                       c(s$lower %||% NA, s$upper %||% NA, s$lower_incl %||% 1, s$upper_incl %||% 1, s$decimals),
                       info = paste(lang, txt))
    }
  }
})

test_that("review of WP1: a large value genuinely below the half is not rounded up; computed halves still are", {
  #finding 7: a relative tolerance alone rounded 10000000.4995 up to 10000001
  expect_identical(lcqc_round_half_up(10000000.4995, 0), 1e7)
  expect_identical(lcqc_round_half_up(-10000000.4995, 0), -1e7)
  expect_identical(lcqc_round_half_up(1234567.49999, 0), 1234567)
  expect_identical(lcqc_round_half_up(10000000.5, 0), 10000001)
  expect_identical(lcqc_round_half_up(123456789.5, 0), 123456790)
  #halves that binary representation puts slightly below, and the ten-digit example of the spec
  expect_identical(lcqc_round_half_up(1.005, 2), 1.01)
  expect_identical(lcqc_round_half_up(4.35, 1), 4.4)
  expect_identical(lcqc_round_half_up(1.2499999999, 1), 1.3)
  expect_identical(lcqc_round_half_up(12000.49999, 0), 12000)
})

test_that("an information specification without limits stores its value and is never judged; info only gives no pass", {
  #(LCQC 1.4.0, user decision 2026-12-25: test-mix methods carry the preset's parameters as information specifications;
  #their limits can only be determined experimentally)
  mp <- data.frame(peak_id = 1:2, uid = c("u1", "u2"), lineage_uid = c("l1", "l2"), seq = 1:2, name = c("void", "tol"),
                   role = c("void", "analyte"), lo = c(0.9, 2.8), hi = c(1.1, 3.2))
  s <- list(peaks = data.frame(peak_no = 1:2, rt = c(1, 3), area = c(5, 50)),
            results = data.frame(metric = "k", peak_no = 1:2, peak2_no = 0L, value = c(0, 2.004)))
  ident <- lcqc_identify_peaks(s$peaks, mp)
  sp <- data.frame(spec_id = 1:3, metric = "k", scope = "peak", peak_id = 2L, peak2_id = NA_integer_,
                   lower = c(NA, 1.5, NA), upper = c(NA, NA, NA), decimals = 2L,
                   severity = c("info", "info", "info"), stringsAsFactors = FALSE)
  ev <- lcqc_spec_eval(s, ident, sp)
  expect_equal(ev$value, rep(2.004, 3))
  expect_identical(ev$value_printed, rep("2.00", 3))
  expect_identical(ev$pass, c(NA, 1L, NA))
  expect_true(all(is.na(ev$problem)))
  #no release specification at all: the flag, and the verdict is incomplete (never pass)
  expect_identical(attr(ev, "flags"), "no_release_spec")
  expect_identical(lcqc_spec_verdict(ev, sp), "incomplete")
  #a limitless fixed specification called release (not storable: the database refuses it) is not passed either
  sp2 <- sp
  sp2$severity <- c("release", "info", "info")
  ev2 <- lcqc_spec_eval(s, ident, sp2)
  expect_true(is.na(ev2$pass[1]))
  expect_identical(lcqc_spec_verdict(ev2, sp2), "incomplete")
  expect_false("no_release_spec" %in% attr(ev2, "flags"))
  #a release specification with a limit decides as before, the info ones do not
  sp3 <- sp
  sp3$severity <- c("info", "release", "info")
  ev3 <- lcqc_spec_eval(s, ident, sp3)
  expect_identical(lcqc_spec_verdict(ev3, sp3), "pass")
  expect_length(attr(ev3, "flags"), 0L)
  #the flag: information, raised at evaluation, a code of the code list
  f <- lcqc_flags()
  expect_false(f$blocking[f$flag == "no_release_spec"])
  expect_identical(f$stage[f$flag == "no_release_spec"], "evaluation")
  expect_true("no_release_spec" %in% lcqc_db_codes()$flag)
  #the method editor's rules: an info specification may have no limit, a release one may not
  ok <- lcqc_method_check(data.frame(name = c("void", "tol"), role = c("void", "analyte"), target = c(1, 3)),
                          data.frame(metric = "k", peak = "tol", decimals = 2L, severity = "info"))
  expect_false("limits" %in% ok$code)
  bad <- lcqc_method_check(data.frame(name = c("void", "tol"), role = c("void", "analyte"), target = c(1, 3)),
                           data.frame(metric = "k", peak = "tol", decimals = 2L, severity = "release"))
  expect_true("limits" %in% bad$code)
})
