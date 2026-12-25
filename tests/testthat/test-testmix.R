#Standard test mixes (Phase 6 part 3, design/phase6_trending_exports_testmixes_spec.md 4 and 6): the presets parse
#with names in three languages and golden lineages; k_ratio parameters are directed and report their problems; a
#method from a preset on a synthetic run; SRM 870 and Engelhardt parameters; a Tanaka profile from the database with
#a missing run; radar scaling; the PDF report. Synthetic runs: k given per peak, rt = t0 * (1 + k) with t0 = 1 min.

t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
at <- function(k) t0 + k * 600
inj <- function(k) format(at(k), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

#A summary with one peak per k (rt = 1 + k), areas 'area', k and t0 results, and extra result rows.
tm_summary <- function(k, area = rep(30, length(k)), extra = NULL) {
  n <- length(k)
  rt <- 1 + k
  peaks <- data.frame(peak_no = seq_len(n), peak_name = NA_character_, rt = rt, rt_start = rt - 0.05,
                      rt_end = rt + 0.08, height = area * 10, area = area, area_pct = 100 * area / sum(area))
  results <- rbind(data.frame(metric = "k", peak_no = seq_len(n), peak2_no = 0L, value = k),
                   data.frame(metric = "t0", peak_no = 0L, peak2_no = 0L, value = 1))
  if (!is.null(extra)) results <- rbind(results, extra[, c("metric", "peak_no", "peak2_no", "value")])
  results$value_text <- NA_character_
  list(peaks = peaks, results = results)
}
res_rows <- function(metric, peak_no, value, peak2_no = 0L) {
  data.frame(metric = metric, peak_no = peak_no, peak2_no = peak2_no, value = value)
}

#The k of the Tanaka runs in the expected order (void first): run 1 BB 2.0, O 2.4, PB 3.0, T 4.8 (alpha_CH2 1.5,
#alpha_T/O 2.0); run 2 C 0.8, P 1.6 (alpha_C/P 0.5); run 3 B 0.6, P 1.5 (0.4); run 4 B 0.35, P 1.5.
tanaka_k <- list("1" = c(0, 2.0, 2.4, 3.0, 4.8), "2" = c(0, 0.8, 1.6), "3" = c(0, 0.6, 1.5), "4" = c(0, 0.35, 1.5))

#Method peaks (rows of method_peak) from lcqc_testmix_peaks() with a summary.
tm_method_peaks <- function(pk) {
  cbind(data.frame(peak_id = seq_len(nrow(pk)), uid = paste0("u", seq_len(nrow(pk))), anchor_id = NA_integer_),
        pk[, c("lineage_uid", "seq", "name", "role", "id_by", "target", "lo", "hi", "pick", "required")])
}

test_that("every preset parses, has names in three languages, its label codes and golden lineages", {
  pr <- lcqc_testmix_presets()
  expect_identical(pr$preset, c("srm870", "engelhardt", rep("tanaka", 4)))
  expect_identical(pr$run, c("1", "1", "1", "2", "3", "4"))
  expect_identical(pr$kind, c("release", "characterisation", rep("characterisation", 4)))
  expect_identical(pr$n_solutes, c(5L, 10L, 5L, 3L, 3L, 3L))
  expect_identical(pr$confirm, c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE))
  expect_identical(lcqc_testmix_presets("ru")$preset_title[1], "\u0422\u0435\u0441\u0442 \u044d\u0444\u0444\u0435\u043a\u0442\u0438\u0432\u043d\u043e\u0441\u0442\u0438 \u043a\u043e\u043b\u043e\u043d\u043a\u0438 NIST SRM 870")
  lab <- list(en = lcqc_labels("en", "testmix"), ru = lcqc_labels("ru", "testmix"), tr = lcqc_labels("tr", "testmix"))
  seen <- list()
  for (p in c("srm870", "engelhardt", "tanaka")) {
    x <- lcqc_testmix_preset(p)
    expect_true(nzchar(x$reference))
    expect_true(paste0("preset:", p) %in% names(lab$en))
    for (r in x$runs) {
      expect_true(all(names(r$conditions) %in% c("mp", "flow", "temp", "inj", "wl", "mix")))
      expect_true(all(c("mp", "temp", "wl") %in% names(r$conditions)))
      expect_true(paste0("run:", p, "/", r$run) %in% names(lab$ru))
      for (s in r$solutes) {
        expect_true(all(nzchar(unlist(s$name[c("en", "ru", "tr")]))), label = s$key)
        expect_true(grepl("[\u0400-\u04ff]", s$name$ru), label = paste(s$key, "ru is Cyrillic"))
        expect_match(s$cas, "^[0-9]{2,7}-[0-9]{2}-[0-9]$")
        #a key used by several presets has the same names everywhere (one label code)
        if (!is.null(seen[[s$key]])) expect_identical(s$name, seen[[s$key]], label = s$key)
        seen[[s$key]] <- s$name
        for (l in c("en", "ru", "tr")) expect_identical(unname(lab[[l]][[paste0("solute:", s$key)]]), s$name[[l]])
      }
      for (q in r$params) {
        for (l in c("en", "ru", "tr")) expect_identical(unname(lab[[l]][[paste0("param:", q$key)]]), q$label[[l]])
      }
    }
  }
  expect_identical(unname(lab$ru[["solute:uracil"]]), "\u0443\u0440\u0430\u0446\u0438\u043b")
  expect_identical(unname(lab$tr[["solute:thiourea"]]), "tiyo\u00fcre")
  expect_identical(names(lab$en)[startsWith(names(lab$en), "axis:")],
                   paste0("axis:", c("k_PB", "alpha_CH2", "alpha_TO", "alpha_CP", "alpha_BP76", "alpha_BP27")))
  expect_identical(unname(lab$ru[["axis:alpha_BP76"]]), "\u03b1B/P 7,6")
  #golden lineages: the first 32 hex of SHA-256("lcqc-testmix/<preset>/<run>/<solute>") (computed outside R)
  expect_identical(lcqc_testmix_lineage("srm870", "1", c("uracil", "ethylbenzene")),
                   c("7d6f91655ca2d471aff2e3a1d1807a9a", "c51ec3cf5f9a22309e1b140ccbd1d10d"))
  expect_identical(lcqc_testmix_lineage("engelhardt", 1, "aniline"), "d709161eef8c60db70beac055d462df7")
  expect_identical(lcqc_testmix_lineage("tanaka", "1", "pentylbenzene"), "1f99798aa6253beb0c77913ef48911db")
  expect_identical(lcqc_testmix_lineage("tanaka", "3", "benzylamine"), "a46a65e7e8f91554ba542c4872478b81")
  expect_identical(lcqc_testmix_lineage("tanaka", "4", "benzylamine"), "f0d2928255b6ddaa4e2b29782737273c")
  r3 <- lcqc_testmix_preset("tanaka", "3")
  expect_length(r3$runs, 1L)
  expect_identical(r3$runs[[1]]$solutes[[2]]$lineage_uid, "a46a65e7e8f91554ba542c4872478b81")
  expect_error(lcqc_testmix_preset("nope"), "Unknown test-mix preset")
  expect_error(lcqc_testmix_preset("tanaka", "5"), "no run '5'")
})

test_that("named peaks of a preset: matched to a run (void k < 0.3, largest peaks in order), windows +/- 3 %", {
  pk0 <- lcqc_testmix_peaks("srm870", "1")
  expect_identical(pk0$solute, c("uracil", "toluene", "ethylbenzene", "quinizarin", "amitriptyline"))
  expect_identical(pk0$role, c("void", rep("analyte", 4)))
  expect_true(all(is.na(pk0$target)))
  expect_identical(attr(pk0, "unmatched"), pk0$solute)
  #two small impurities between the solutes are not taken
  s <- tm_summary(c(0, 1.0, 2.0, 3.1, 4.0, 5.2, 6.5), area = c(5, 1, 40, 35, 2, 20, 30))
  pk <- lcqc_testmix_peaks("srm870", "1", s)
  expect_identical(pk$peak_no, c(1L, 3L, 4L, 6L, 7L))
  expect_equal(pk$target, c(1, 3, 4.1, 6.2, 7.5))
  expect_equal(pk$lo, pk$target * 0.97)
  expect_equal(pk$hi, pk$target * 1.03)
  expect_length(attr(pk, "unmatched"), 0L)
  expect_identical(pk$lineage_uid[1], "7d6f91655ca2d471aff2e3a1d1807a9a")
  expect_identical(pk$name_ru[5], "\u0430\u043c\u0438\u0442\u0440\u0438\u043f\u0442\u0438\u043b\u0438\u043d")
  #without stored k the void comes from t0; with neither, it is the first peak; too few peaks leave solutes open
  s2 <- s
  s2$results <- s2$results[s2$results$metric != "k", ]
  expect_identical(lcqc_testmix_peaks("srm870", "1", s2)$peak_no, c(1L, 3L, 4L, 6L, 7L))
  s3 <- list(peaks = s$peaks[c(1, 3, 4), ])
  pk3 <- lcqc_testmix_peaks("srm870", "1", s3)
  expect_identical(pk3$peak_no, c(1L, 3L, 4L, NA, NA))
  expect_identical(attr(pk3, "unmatched"), c("quinizarin", "amitriptyline"))
})

test_that("k_ratio parameters are directed and report their problems (Tanaka run 2)", {
  s <- tm_summary(tanaka_k[["2"]], area = c(5, 40, 40))
  mp <- tm_method_peaks(lcqc_testmix_peaks("tanaka", "2", s))
  id <- lcqc_identify_peaks(s$peaks, mp)
  pr <- lcqc_testmix_params(s, id)
  expect_identical(pr$preset, "tanaka")
  expect_identical(pr$run, "2")
  expect_identical(pr$param, "alpha_CP")
  expect_identical(pr$peaks, "phenol/caffeine")
  expect_equal(pr$value, 0.8 / 1.6)                                    #k(caffeine) / k(phenol), not the inverse
  expect_true(is.na(pr$problem))
  #phenol not found: missing peak; caffeine not in the method; the k of phenol 0: no value
  s_miss <- s
  s_miss$peaks <- s$peaks[1:2, ]
  expect_identical(lcqc_testmix_params(s_miss, lcqc_identify_peaks(s_miss$peaks, mp))$problem, "missing_peak")
  mp2 <- mp[mp$name != "caffeine", ]
  p2 <- lcqc_testmix_params(s, lcqc_identify_peaks(s$peaks, mp2))
  expect_identical(p2$problem, "not_in_method")
  expect_true(is.na(p2$value))
  s0 <- s
  s0$results$value[s0$results$metric == "k" & s0$results$peak_no == 3] <- 0
  expect_identical(lcqc_testmix_params(s0, id)$problem, "no_value")
  #another preset's lineages: nothing; a given preset that the identification does not hold: nothing
  expect_identical(nrow(lcqc_testmix_params(s, id, preset = "srm870")), 0L)
  expect_error(lcqc_testmix_params(s, data.frame(peak_id = 1)), "lineage_uid")
})

test_that("parameters of SRM 870 and of the Engelhardt test", {
  #SRM 870: uracil, toluene k 2.0, ethylbenzene k 3.1, quinizarin, amitriptyline
  s <- tm_summary(c(0, 2.0, 3.1, 5.2, 6.5),
                  extra = rbind(res_rows("N_USP", 3L, 12500), res_rows("Nm_USP", 3L, 83333),
                                res_rows("As", 4L, 1.25), res_rows("As", 5L, 1.9)))
  mp <- tm_method_peaks(lcqc_testmix_peaks("srm870", "1", s))
  pr <- lcqc_testmix_params(s, lcqc_identify_peaks(s$peaks, mp))
  expect_identical(pr$param, c("k_EB", "alpha_EB_T", "N_EB", "Nm_EB", "As_AMI", "As_QUI"))
  expect_equal(pr$value, c(3.1, 3.1 / 2.0, 12500, 83333, 1.9, 1.25))
  expect_identical(pr$decimals, c(2L, 3L, 0L, 0L, 2L, 2L))
  expect_true(all(is.na(pr$problem)))
  #Engelhardt: aniline before phenol (silanol activity below 1); Rs stored for p-/m-toluidine only
  k <- c(0, 0.5, 0.7, 1.0, 1.2, 1.4, 2.5, 3.0, 4.0, 6.0)
  s <- tm_summary(k, extra = rbind(res_rows("As", 2L, 1.1), res_rows("As", 7L, 1.6),
                                   res_rows("Rs_USP", 4L, 2.2, peak2_no = 5L)))
  mp <- tm_method_peaks(lcqc_testmix_peaks("engelhardt", "1", s))
  pr <- lcqc_testmix_params(s, lcqc_identify_peaks(s$peaks, mp))
  expect_identical(pr$param, c("k_EB", "alpha_EB_T", "alpha_ANI_PHE", "As_ANI", "As_DMA", "Rs_PT_MT", "Rs_MT_OT"))
  expect_equal(pr$value, c(6.0, 6.0 / 4.0, 0.5 / 0.7, 1.1, 1.6, 2.2, NA))
  expect_identical(pr$problem, c(rep(NA, 6), "no_value"))
})

test_that("a method from a preset: draft version, conditions, named peaks with lineages, test mix, the parameters as info specs", {
  skip_if_no_db()
  db <- local_test_db()
  s <- tm_summary(c(0, 2.0, 3.1, 5.2, 6.5), area = c(5, 40, 35, 20, 30))
  m <- lcqc_db_method_from_testmix(db, "srm870", "1", settings = fake_settings(), summary = s,
                                   test_mix = list(lot_number = "870-0001", expires_on = "2030-12-31"))
  expect_true(m$peaks_saved)
  expect_identical(m$name, "NIST SRM 870 column performance test")
  d <- lcqc_db_method_definition(db, m$version_id)
  expect_identical(d$version$status, "draft")
  expect_identical(d$peaks$name, c("uracil", "toluene", "ethylbenzene", "quinizarin", "amitriptyline"))
  expect_identical(d$peaks$name_tr[4], "kinizarin")
  expect_identical(d$peaks$role, c("void", rep("analyte", 4)))
  expect_identical(d$peaks$lineage_uid, lcqc_testmix_lineage("srm870", "1", d$peaks$name))
  expect_equal(d$peaks$target, c(1, 3, 4.1, 6.2, 7.5))
  expect_equal(d$peaks$hi, d$peaks$target * 1.03)
  #the preset's parameters as information specifications without limits, not on the certificate (LCQC 1.4.0)
  expect_identical(d$specs$metric, c("k", "k_ratio", "N_USP", "Nm_USP", "As", "As"))
  expect_identical(d$specs$peak_name, c("ethylbenzene", "toluene", "ethylbenzene", "ethylbenzene", "amitriptyline", "quinizarin"))
  expect_identical(d$specs$peak2_name, c(NA, "ethylbenzene", NA, NA, NA, NA))
  expect_true(all(d$specs$severity == "info") && all(is.na(d$specs$lower)) && all(is.na(d$specs$upper)))
  expect_identical(d$specs$decimals, c(2L, 3L, 0L, 0L, 2L, 2L))
  expect_identical(d$specs$on_certificate, rep(0L, 6))
  expect_identical(d$specs$label[2], "Methylene selectivity \u03b1 (ethylbenzene/toluene)")
  expect_true(m$specs_saved)
  expect_identical(nrow(d$problems), 0L)
  expect_identical(d$conditions$temp, "23 \u00b0C")
  expect_match(d$conditions$mp, "pH 7.0, 80:20", fixed = TRUE)
  expect_identical(d$conditions$wl, "UV 254 nm")
  expect_identical(d$conditions$mix, "NIST SRM 870 column performance test")
  expect_identical(d$version$asym_metric, "As")
  expect_identical(d$version$plate_metric, "N_USP")
  expect_true("retf" %in% d$steps && "psym" %in% d$steps)
  tm <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT name, lot_number, expires_on, composition FROM test_mix
                                                             WHERE test_mix_id = ?", params = list(m$test_mix_id)))
  expect_identical(tm$lot_number, "870-0001")
  expect_identical(tm$composition, "uracil; toluene; ethylbenzene; quinizarin; amitriptyline")
  #again without a run: a unique name, the peaks are returned for the editor and not saved; conditions replaced
  m2 <- lcqc_db_method_from_testmix(db, "srm870", "1", settings = fake_settings(), conditions = list(temp = "30 \u00b0C"))
  expect_identical(m2$name, "NIST SRM 870 column performance test (2)")
  expect_false(m2$peaks_saved)
  expect_length(m2$unmatched, 5L)
  d2 <- lcqc_db_method_definition(db, m2$version_id)
  expect_identical(nrow(d2$peaks), 0L)
  #(the specifications name the peaks: returned for the editor with them)
  expect_false(m2$specs_saved)
  expect_identical(nrow(d2$specs), 0L)
  expect_identical(m2$specs$param, c("k_EB", "alpha_EB_T", "N_EB", "Nm_EB", "As_AMI", "As_QUI"))
  expect_identical(d2$conditions$temp, "30 \u00b0C")
  expect_identical(d2$version$asym_metric, "As")
  #a Tanaka run gets ", run n" in its name; the version can be approved (the definition is complete)
  m3 <- lcqc_db_method_from_testmix(db, "tanaka", "2", name = NULL, settings = fake_settings(),
                                    summary = tm_summary(tanaka_k[["2"]]))
  expect_identical(m3$name, "Tanaka test, run 2")
  lcqc_db_method_version_status(db, m3$version_id, "approved")
  expect_identical(lcqc_db_method_definition(db, m3$version_id)$version$status, "approved")
})

test_that("Tanaka profile from the database: four analyses, a missing run, newest analysis; radar scaling; report", {
  skip_if_no_db()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  ks <- function(run, f = 1) tanaka_k[[run]] * f
  v <- list()
  for (run in c("1", "2", "3", "4")) {
    v[[run]] <- lcqc_db_method_from_testmix(db, "tanaka", run, settings = fake_settings(), summary = tm_summary(ks(run)))$version_id
  }
  #run 1 gets an information specification and is approved, so its analyses are evaluated (the other runs stay drafts
  #without specifications: identified by the profile itself)
  d1 <- lcqc_db_method_definition(db, v[["1"]])
  lcqc_db_method_definition_save(db, v[["1"]], specs = data.frame(metric = "k_ratio", scope = "pair",
                                                                  peak = "butylbenzene", peak2 = "pentylbenzene",
                                                                  lower = 1, decimals = 2L, severity = "info"),
                                 row_version = d1$version$row_version)
  lcqc_db_method_version_status(db, v[["1"]], "approved", confirm = TRUE)
  rec <- function(serial, run, k, f = 1) {
    sm <- tm_summary(ks(run, f), area = c(5, rep(40, length(tanaka_k[[run]]) - 1)))
    file <- fake_lcqc(saved_at = at(k))
    s0 <- lcqc:::.lcqc_read_for_record(file)$summary
    s0$peaks <- sm$peaks
    s0$results <- sm$results
    s0$meta$injected_at <- inj(k)
    lcqc_db_record(db, file, column = serial, purpose = "other", method_version = v[[run]], summary = s0)
  }
  a1 <- rec("C18-0001", "1", 1)
  a2 <- rec("C18-0001", "2", 2)
  a3 <- rec("C18-0001", "3", 3)                                         #no run 4 for C18-0001
  b_old <- rec("C18-0002", "1", 4, f = 0.99)
  b_new <- rec("C18-0002", "1", 5, f = 1.02)
  b4 <- rec("C18-0002", "4", 6)
  expect_false(is.na(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT eval_id FROM analysis WHERE analysis_id = ?",
                                                                    params = list(a1$analysis_id))$eval_id)))
  pr <- lcqc_db_testmix_profile(db, c("C18-0001", "C18-0002"), "tanaka")
  expect_identical(nrow(pr), 12L)
  expect_identical(pr$serial, rep(c("C18-0001", "C18-0002"), each = 6))
  expect_identical(pr$param[1:6], c("k_PB", "alpha_CH2", "alpha_TO", "alpha_CP", "alpha_BP76", "alpha_BP27"))
  p1 <- pr[pr$serial == "C18-0001", ]
  expect_equal(p1$value, c(3.0, 1.5, 2.0, 0.5, 0.4, NA))
  expect_identical(p1$flag, c(NA, NA, NA, NA, NA, "no analysis"))
  expect_identical(p1$n_inj, c(1L, 1L, 1L, 1L, 1L, 0L))
  expect_identical(p1$a_number[c(1, 4, 5)], lcqc:::.lcqc_a_number(c(a1$analysis_id, a2$analysis_id, a3$analysis_id)))
  expect_identical(p1$tested_at[1], inj(1))
  p2 <- pr[pr$serial == "C18-0002", ]
  expect_equal(p2$value, c(3.06, 1.5, 2.0, NA, NA, 0.35 / 1.5))           #the newer run 1 (k x 1.02)
  expect_identical(p2$analysis_id[1], as.numeric(b_new$analysis_id))
  expect_identical(p2$flag[4:5], c("no analysis", "no analysis"))
  #the newer run 1 invalidated: the older one (k x 0.99) is used
  lcqc_db_invalidate(db, b_new$analysis_id, reason = "wrong vial")
  pr_b <- lcqc_db_testmix_profile(db, "C18-0002", "tanaka")
  expect_equal(pr_b$value[1], 2.97)
  #radar data: auto scaling (0 to 1.1 x the largest value of each axis), fixed ranges, the reference, 8 columns
  g <- lcqc_testmix_radar(pr, reference = "C18-0001")
  expect_s3_class(g, "ggplot")
  rd <- attr(g, "lcqc_radar")
  expect_identical(nrow(rd), 12L)
  kpb <- rd[rd$param == "k_PB", ]
  expect_equal(kpb$hi, rep(1.1 * 3.06, 2))
  expect_equal(kpb$scaled, c(3.0, 3.06) / (1.1 * 3.06))
  expect_identical(kpb$reference, c(TRUE, FALSE))
  expect_true(is.na(rd$scaled[rd$column == "C18-0001" & rd$param == "alpha_BP27"]))
  expect_identical(rd$axis[rd$column == "C18-0001"], c("kPB", "\u03b1CH2", "\u03b1T/O", "\u03b1C/P", "\u03b1B/P 7.6", "\u03b1B/P 2.7"))
  rf <- attr(lcqc_testmix_radar(pr, scale = "fixed", ranges = list(k_PB = c(0, 6), alpha_CH2 = c(1, 2))), "lcqc_radar")
  expect_equal(rf$scaled[rf$param == "k_PB"], c(0.5, 0.51))
  expect_equal(rf$scaled[rf$param == "alpha_CH2"], c(0.5, 0.5))
  expect_equal(rf$hi[rf$param == "alpha_TO"], rep(2.2, 2))            #not given: automatic
  expect_error(lcqc_testmix_radar(pr, scale = "fixed", ranges = list(k_PB = c(6, 0))), "two numbers")
  many <- data.frame(serial = sprintf("C-%02d", 1:9), param = "k_PB", value = 1:9)
  expect_error(lcqc_testmix_radar(many), "at most 8")
  expect_error(lcqc_testmix_radar(data.frame(serial = "C-1", param = "k_EB", value = 1, preset = "srm870")),
               "no parameters of a radar plot")
  #the PDF report (Russian: decimal comma)
  skip_if_not(isTRUE(capabilities("cairo")), "no cairo graphics")
  f <- withr::local_tempfile(fileext = ".pdf")
  expect_identical(lcqc_testmix_report(pr, f, lang = "ru", reference = "C18-0001"), f)
  expect_gt(file.size(f), 1000)
  expect_identical(readBin(f, "raw", 4L), charToRaw("%PDF"))
  skip_if_not_installed("pdftools")
  txt <- paste(pdftools::pdf_text(f), collapse = "\n")
  expect_match(txt, "3,06", fixed = TRUE)
  expect_match(txt, "\u041f\u0440\u043e\u0444\u0438\u043b\u044c \u0442\u0435\u0441\u0442\u043e\u0432\u043e\u0439 \u0441\u043c\u0435\u0441\u0438", fixed = TRUE)
})

#~~ LCQC 1.4.0 (user decision 2026-12-25): the preset's parameters as information specifications without limits; the
#limits are set later from measured data ~~

#SRM 870 run 1 with k of ethylbenzene f * 3.1 (alpha = 1.55 f / 1) on product P-150, whose default method is the preset's
srm_k <- function(f = 1) c(0, 2.0, 3.1 * f, 5.2, 6.5)
srm_fixture <- function(db) {
  r <- db_registry_fixture(db)
  m <- lcqc_db_method_from_testmix(db, "srm870", "1", settings = fake_settings(), summary = tm_summary(srm_k(), area = c(5, 40, 35, 20, 30)))
  lcqc_db_method_version_status(db, m$version_id, "approved")
  lcqc_db_product_save(db, list(default_method = m$method_id), id = r$products[["P150"]], reason = "SRM 870 test")
  rec <- function(serial, k, f = 1, version = m$version_id) {
    sm <- tm_summary(srm_k(f), area = c(5, 40, 35, 20, 30))
    file <- fake_lcqc(saved_at = at(k))
    s0 <- lcqc:::.lcqc_read_for_record(file)$summary
    s0$peaks <- sm$peaks
    s0$results <- sm$results
    s0$meta$injected_at <- inj(k)
    lcqc_db_record(db, file, column = serial, method_version = version, summary = s0)
  }
  list(r = r, m = m, rec = rec, lin = lcqc_testmix_lineage("srm870", "1", c("toluene", "ethylbenzene")))
}

test_that("an approved preset version is evaluated: values stored, no_release_spec, never a pass; profile and trends use the evaluation", {
  skip_if_no_db()
  db <- local_test_db()
  f <- srm_fixture(db)
  a <- f$rec("C18-0001", 1)
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT e.flags, a.auto_verdict, a.verdict FROM analysis a
                                                             JOIN evaluation e ON e.eval_id = a.eval_id
                                                             WHERE a.analysis_id = ?", params = list(a$analysis_id)))
  expect_identical(nrow(ev), 1L)
  expect_identical(ev$auto_verdict, "incomplete")
  expect_true(is.na(ev$verdict))
  expect_match(ev$flags, "no_release_spec", fixed = TRUE)
  res <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT s.metric, r.value, r.value_printed, r.pass, r.problem
                                                              FROM analysis_spec_result r JOIN method_spec s ON s.spec_id = r.spec_id
                                                              WHERE r.eval_id = ? ORDER BY s.seq", params = list(a$eval_id)))
  expect_equal(res$value[1:2], c(3.1, 1.55))
  expect_identical(res$value_printed[1:2], c("3.10", "1.550"))
  expect_true(all(is.na(res$pass)))
  #no certificate from it: the automatic verdict is not pass
  ck <- lcqc_db_certificate_check(db, "C18-0001")
  expect_false(attr(ck, "ok"))
  expect_true("incomplete" %in% ck$code[ck$state == "refuse"])
  #the profile and the named trend selector read the evaluation (the fallback for unevaluated analyses is not used)
  testthat::local_mocked_bindings(.lcqc_testmix_unevaluated = function(...) stop("fallback used"), .package = "lcqc")
  pr <- lcqc_db_testmix_profile(db, "C18-0001", "srm870")
  expect_equal(pr$value[pr$param %in% c("k_EB", "alpha_EB_T")], c(3.1, 1.55))
  expect_true(all(is.na(pr$flag[pr$param %in% c("k_EB", "alpha_EB_T")])))
  tr <- lcqc_db_trend(db, "k_ratio", list(by = "named", lineage = f$lin[1], lineage2 = f$lin[2]), ids = a$analysis_id)
  expect_equal(tr$points$value, 1.55)
  expect_true(is.na(tr$points$flag))
})

test_that("limits from measured data: control chart, proposal, a draft version with the limits, then pass and fail", {
  skip_if_no_db()
  db <- local_test_db()
  f <- srm_fixture(db)
  fs <- c(1, 1.01, 0.99, 1.005, 1, 0.995, 1.01, 0.985, 1.0, 1.015)
  lcqc_db_columns_add(db, sprintf("C18-%04d", 10:16), product = f$r$products[["P150"]], lot = f$r$lots[["A"]])
  serials <- c(sprintf("C18-%04d", 1:3), sprintf("C18-%04d", 10:16))
  for (k in seq_along(serials)) f$rec(serials[k], k, fs[k])
  sel <- list(by = "named", lineage = f$lin[1], lineage2 = f$lin[2])
  cc <- lcqc_db_control_chart(db, "P-150", "k_ratio", sel)
  expect_equal(cc$points$value, 1.55 * fs)
  #the release limits are none (spec_none), the information specification is the target
  expect_identical(cc$spec$source, "none")
  tg <- cc$spec_target
  expect_identical(c(tg$severity, tg$metric), c("info", "k_ratio"))
  expect_true(is.na(tg$lower) && is.na(tg$upper))
  expect_identical(tg$decimals, 3L)
  #the proposal: centre +/- 3 sigma within, rounded to the specification's 3 decimals; provisional (10 points)
  p <- lcqc_spc_propose_limits(cc)
  expect_equal(p$lower, lcqc_round_half_up(cc$limits$center - 3 * cc$limits$sigma, 3))
  expect_equal(p$upper, lcqc_round_half_up(cc$limits$center + 3 * cc$limits$sigma, 3))
  expect_identical(p$decimals, 3L)
  expect_true(p$provisional && "provisional" %in% p$notes)
  pr <- lcqc_spc_propose_limits(cc, type = "range", sides = "lower")
  expect_equal(pr$lower, lcqc_round_half_up(min(1.55 * fs), 3))
  expect_true(is.na(pr$upper))
  #lot means are refused
  cl <- lcqc_db_control_chart(db, "P-150", "k_ratio", sel, chart = "lots")
  expect_error(lcqc_spc_propose_limits(cl), class = "lcqc_spc_propose")
  #a draft version with the limits; the approved one is unchanged
  expect_error(lcqc_db_method_spec_limits(db, tg$spec_uid, lower = p$lower, upper = p$upper, severity = "release"),
               class = "lcqc_db_reason_needed")
  d <- lcqc_db_method_spec_limits(db, tg$spec_uid, lower = p$lower, upper = p$upper, severity = "release",
                                  reason = "first ten production columns", basis = "natural process limits, 10 columns")
  expect_true(d$created)
  expect_identical(d$version_no, 2L)
  dd <- lcqc_db_method_definition(db, d$version_id)
  expect_identical(dd$version$status, "draft")
  s2 <- dd$specs[dd$specs$metric == "k_ratio", ]
  expect_equal(c(s2$lower, s2$upper), c(p$lower, p$upper))
  expect_identical(c(s2$severity, as.character(s2$on_certificate)), c("release", "1"))
  expect_identical(dd$peaks$lineage_uid, lcqc_db_method_definition(db, f$m$version_id)$peaks$lineage_uid)
  expect_match(dd$version$change_note, "Specification limits from measured data (k_ratio toluene/ethylbenzene; natural process limits, 10 columns): first ten production columns", fixed = TRUE)
  expect_true(is.na(lcqc_db_method_definition(db, f$m$version_id)$specs$lower[2]))
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT entity, action, reason, detail FROM event ORDER BY event_id DESC LIMIT 1"))
  expect_identical(c(ev$entity, ev$action, ev$reason), c("method_version", "update", "first ten production columns"))
  expect_match(ev$detail, '"spec_limits"', fixed = TRUE)
  #a second proposal while the draft is open: refused, or written into the draft
  e <- tryCatch(lcqc_db_method_spec_limits(db, tg$spec_uid, lower = 1.5, reason = "x"), lcqc_db_rule = function(e) e)
  expect_identical(c(e$code, as.character(e$draft_no)), c("draft_exists", "2"))
  k <- lcqc_db_method_definition(db, f$m$version_id)$specs
  d2 <- lcqc_db_method_spec_limits(db, k$uid[k$metric == "k"], lower = 3.0, severity = "release", reason = "k too",
                                   into_draft = TRUE)
  expect_false(d2$created)
  expect_identical(d2$version_id, d$version_id)
  dd <- lcqc_db_method_definition(db, d$version_id)
  expect_equal(dd$specs$lower[dd$specs$metric == "k"], 3.0)
  #written into the draft again: the draft's own row is the base (its severity "release" stays although none is
  #given and the approved version's is "info"; the change list has only what changed from the draft)
  d3 <- lcqc_db_method_spec_limits(db, k$uid[k$metric == "k"], lower = 3.0, upper = 5.0, reason = "k upper too",
                                   into_draft = TRUE)
  expect_identical(names(d3$changes), "upper")
  dd <- lcqc_db_method_definition(db, d$version_id)
  expect_identical(dd$specs$severity[dd$specs$metric == "k"], "release")
  expect_equal(dd$specs$upper[dd$specs$metric == "k"], 5.0)
  #refused: a release specification without a limit, a version that is not the approved one, nothing changed
  e <- tryCatch(lcqc_db_method_spec_limits(db, k$uid[k$metric == "As"][1], severity = "release", reason = "x",
                                           into_draft = TRUE), lcqc_db_rule = function(e) e)
  expect_identical(e$code, "definition")
  e <- tryCatch(lcqc_db_method_spec_limits(db, s2$uid, lower = 1, reason = "x"), lcqc_db_rule = function(e) e)
  expect_identical(e$code, "version_not_current")
  e <- tryCatch(lcqc_db_method_spec_limits(db, k$uid[k$metric == "N_USP"], reason = "x", into_draft = TRUE),
                lcqc_db_rule = function(e) e)
  expect_identical(e$code, "spec_unchanged")
  #approved: the next column passes or fails on the release limits
  lcqc_db_method_version_status(db, d$version_id, "approved")
  lcqc_db_columns_add(db, c("C18-0020", "C18-0021"), product = f$r$products[["P150"]], lot = f$r$lots[["A"]])
  ok <- f$rec("C18-0020", 20, 1, version = d$version_id)
  bad <- f$rec("C18-0021", 21, 1.2, version = d$version_id)
  v <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, paste0("SELECT analysis_id, auto_verdict, eval_id FROM analysis WHERE analysis_id IN (",
                                                                   ok$analysis_id, ",", bad$analysis_id, ") ORDER BY analysis_id")))
  expect_identical(v$auto_verdict, c("pass", "fail"))
  fl <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT flags FROM evaluation WHERE eval_id = ?", params = list(v$eval_id[1]))$flags)
  expect_false(grepl("no_release_spec", if (is.na(fl)) "" else fl, fixed = TRUE))
  #read-only: refused
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  expect_error(lcqc_db_method_spec_limits(ro, tg$spec_uid, lower = 1, reason = "x"), class = "lcqc_db_readonly")
})
