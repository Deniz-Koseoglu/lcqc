#R/analysis_summary.R: results bundle (legacy reader), metric map, summary, trace down-sampling and files, injection
#time per file format, settings hash, results digest.

#The value of one metric of a summary for one peak (or pair, or the column).
sm_value <- function(s, metric, p1 = 0, p2 = 0) {
  r <- s$results
  v <- r$value[r$metric == metric & r$peak_no == p1 & r$peak2_no == p2]
  if (length(v) == 1L) v else NA_real_
}

test_that("the summary of fake_bundle() equals the chrom_* outputs for every mapped metric", {
  o <- fake_chrom_outputs()
  b <- fake_bundle()
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.3.0", saved_at = "2026-12-20T10:41:00+0300"))
  expect_identical(s$meta$results_status, "current")
  map <- lcqc_metric_map()
  outs <- list(tplate = o$tpl$results, asym = o$asym$results, detect = o$det$results$Peak_Extents,
               retf = o$retf$results, res = o$res$results, sepf = o$sepf$results, pv = o$pv$results)
  checked <- 0L
  for (el in names(outs)) {
    d <- outs[[el]]
    m <- map[map$element == el & map$column %in% names(d), , drop = FALSE]
    expect_gt(nrow(m), 0)
    for (i in seq_len(nrow(m))) {
      v <- as.numeric(d[[m$column[i]]])
      if (m$scope[i] == "column") {
        expect_equal(sm_value(s, m$metric[i]), v[!is.na(v)][1], tolerance = 1e-9, info = m$metric[i])
        checked <- checked + 1L
        next
      }
      p1 <- if (el %in% c("res", "sepf")) d$id1 else if (el == "pv") d$peak1 else if (el == "retf") d$id else d$peak
      p2 <- if (el %in% c("res", "sepf")) d$id2 else if (el == "pv") d$peak2 else rep(0, nrow(d))
      for (j in seq_len(nrow(d))) {
        expect_equal(sm_value(s, m$metric[i], p1[j], p2[j]), v[j], tolerance = 1e-9,
                     info = paste(m$metric[i], p1[j], p2[j]))
        checked <- checked + 1L
      }
    }
  }
  expect_gt(checked, 200L)
  #every plate number of tab 8 and the metrics the report shows
  for (mt in c("N_USP", "N_TAN", "N_AH", "N_S5", "N_EMG", "HETP_USP", "Tf", "As", "SN", "k", "rG", "Rs_USP", "alpha", "pv")) {
    expect_true(mt %in% s$results$metric, info = mt)
  }
  #plates per metre = N / column length in m
  expect_equal(sm_value(s, "Nm_USP", 5), o$tpl$results$N_USP[5] / 0.150, tolerance = 1e-9)
  #column metrics (addmets) and the column / conditions
  ad <- o$add$results
  expect_equal(sm_value(s, "linvel"), ad$value[ad$metric == "Linear Velocity"], tolerance = 1e-9)
  expect_equal(sm_value(s, "permeability"), ad$value[ad$metric == "Permeability"], tolerance = 1e-9)
  expect_equal(sm_value(s, "t0"), 1)
  expect_equal(sm_value(s, "len_mm"), 150)
  expect_equal(sm_value(s, "id_mm"), 4.6)
  expect_equal(sm_value(s, "dp_um"), 5)
  expect_equal(sm_value(s, "flow"), 1)
  expect_equal(sm_value(s, "temp"), 30)
  expect_equal(sm_value(s, "bp"), 126)
  expect_equal(sm_value(s, "n_peaks"), nrow(o$ints$integ_res))
  #the peak table: integration results, area percent, retention time of the fitted apex
  ir <- o$ints$integ_res
  expect_equal(s$peaks$peak_no, as.integer(ir$peak))
  expect_equal(s$peaks$area, ir$pa, tolerance = 1e-12)
  expect_equal(s$peaks$rt, ir$acc_apex_rt, tolerance = 1e-12)
  expect_equal(s$peaks$height, ir$pk_ht, tolerance = 1e-12)
  expect_equal(sum(s$peaks$area_pct), 100, tolerance = 1e-9)
  #no duplicated keys (the primary key of analysis_result)
  expect_false(anyDuplicated(s$results[, c("metric", "peak_no", "peak2_no")]) > 0)
  #the data-point positions of the detection are not stored
  expect_false(any(startsWith(s$results$metric, "detect.ind_")))
})

test_that("the legacy reader on example-1.2.0.lcqc gives the same summary as the bundle stored in example-1.3.0.lcqc", {
  old <- lcqc_analysis_file_read(db_fixture("example-1.2.0.lcqc"))
  new <- lcqc_analysis_file_read(db_fixture("example-1.3.0.lcqc"))
  s_old <- lcqc_analysis_summary(lcqc_results_bundle_legacy(old$content), old$header)
  s_new <- lcqc_analysis_summary(new$content$results_bundle, new$header)
  expect_identical(s_old$results, s_new$results)
  expect_identical(s_old$peaks, s_new$peaks)
  expect_identical(s_old$raw_files, s_new$raw_files)
  expect_identical(s_old$trace, s_new$trace)
  expect_identical(lcqc_results_digest(s_old$peaks, s_old$results), lcqc_results_digest(s_new$peaks, s_new$results))
  expect_identical(s_old$meta$settings_sha256, s_new$meta$settings_sha256)   #the LCQC version is not hashed
  expect_identical(s_old$meta$saved_at, "2026-12-20T07:41:00.000Z")          #+03:00 converted to UTC
  expect_identical(s_new$meta$lcqc_version, "1.3.0")
  #the bundle of the new file is what the legacy reader makes of its own content
  expect_identical(lcqc_results_bundle_legacy(new$content)[names(new$content$results_bundle)], new$content$results_bundle)
  expect_identical(s_new$raw_files$file_name, "simlc1.csv")
  expect_identical(s_new$raw_files$sha256, lcqc_sha256(path = system.file("extdata", "simlc1.csv", package = "lcqc")))
})

test_that("an unmapped numeric column is stored as <element>.<column>; text columns are not", {
  b <- fake_bundle()
  b$tplate$new_metric <- seq_len(nrow(b$tplate)) * 1.5
  b$tplate$a_label <- "x"
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.3.0"))
  expect_equal(sm_value(s, "tplate.new_metric", 4), 6)
  expect_false(any(grepl("a_label", s$results$metric)))
  expect_true("res.rt1" %in% s$results$metric)
  b$addmets <- rbind(b$addmets, data.frame(metric = "Some New Thing", value = 2.5, units = ""))
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.3.0"))
  expect_equal(sm_value(s, "addmets.some_new_thing"), 2.5)
})

test_that("excluded peaks are left out of the peak table and the results", {
  b <- fake_bundle(excluded = 2L)
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.3.0"))
  expect_false(2L %in% s$peaks$peak_no)
  expect_false(any(s$results$peak_no == 2L | s$results$peak2_no == 2L))
  expect_false(2 %in% b$detect$peak)
  expect_equal(sm_value(s, "n_peaks"), nrow(s$peaks))
})

test_that("a file saved before LCQC 1.2.0 gives no results; chromatogram, raw hashes, trace and header fields are kept", {
  b <- fake_bundle(version = "1.1.1")
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.1.1", saved_at = "2025-01-02T03:04:05+0000"))
  expect_identical(s$meta$results_status, "outdated")
  expect_identical(nrow(s$results), 0L)
  expect_identical(nrow(s$peaks), 0L)
  expect_identical(nrow(s$raw_files), 1L)
  expect_identical(s$trace$kind, "corrected")
  expect_identical(s$meta$saved_at, "2025-01-02T03:04:05.000Z")
  expect_true(nchar(s$meta$settings_sha256) == 64)
})

test_that("missing pieces are skipped, never fatal", {
  b <- fake_bundle(results = FALSE)
  expect_null(b$tplate)
  expect_null(b$peaks)
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.3.0"))
  expect_identical(s$meta$results_status, "none")
  expect_identical(nrow(s$peaks), 0L)
  expect_identical(s$trace$kind, "raw")
  expect_equal(sm_value(s, "n_peaks"), 0)
  s0 <- lcqc_analysis_summary(list(bundle_version = 1L), NULL)
  expect_null(s0$trace)
  expect_identical(s0$meta$results_status, "outdated")   #no LCQC version: treated as the app treats it
  expect_true(is.na(s0$meta$saved_at))
  #a bundle with a step but no peak ids, and odd types
  b2 <- list(tplate = data.frame(N_USP = 1:3), retf = "not a table", column = list(len_mm = "abc"))
  s2 <- lcqc_analysis_summary(b2, list(lcqc_version = "1.3.0"))
  expect_false("N_USP" %in% s2$results$metric)
  expect_false("len_mm" %in% s2$results$metric)
  expect_identical(lcqc_results_bundle_legacy(list(state = list()))$bundle_version, 1L)
})

test_that("down-sampling keeps the apex values and at most n points", {
  set.seed(42)
  t <- seq(0, 30, length.out = 20000)
  y <- 0.2 * sin(t * 7) + rnorm(length(t), 0, 0.01)
  centres <- c(2.123, 5.5, 9.81, 15.02, 22.2, 29.1)
  for (cc in centres) y <- y + 100 * exp(-(t - cc)^2 / (2 * 0.01^2))
  d <- lcqc_trace_downsample(t, y)
  expect_lte(nrow(d), 1500L)
  expect_false(is.unsorted(d$time_min))
  for (cc in centres) {
    w <- abs(t - cc) < 0.05
    expect_true(max(y[w]) %in% d$signal, info = cc)
  }
  expect_true(min(y) %in% d$signal)
  small <- lcqc_trace_downsample(1:10, (1:10)^2)
  expect_identical(nrow(small), 10L)
  expect_identical(nrow(lcqc_trace_downsample(c(1, NA, 3), c(1, 2, NA))), 1L)
  expect_lte(nrow(lcqc_trace_downsample(t, y, n = 100)), 100L)
  expect_error(lcqc_trace_downsample(1:3, 1:2), "same length")
})

test_that("trace files round trip (32-bit floats) and other files are refused", {
  s <- lcqc_analysis_summary(fake_bundle(), list(lcqc_version = "1.3.0"))
  f <- withr::local_tempfile(fileext = ".trace")
  lcqc_trace_write(s$trace, f)
  expect_identical(file.size(f), 12 + 8 * s$trace$n)
  expect_identical(readBin(f, "raw", 8), charToRaw("LCQCTRC1"))
  back <- lcqc_trace_read(f)
  expect_identical(nrow(back), as.integer(s$trace$n))
  expect_equal(back$time_min, s$trace$time_min, tolerance = 1e-6)
  expect_equal(back$signal, s$trace$signal, tolerance = 1e-6)
  #the same trace always gives the same bytes (so a lost trace file can be rebuilt under its hash)
  f2 <- withr::local_tempfile(fileext = ".trace")
  lcqc_trace_write(lcqc_analysis_summary(fake_bundle(), list(lcqc_version = "1.3.0"))$trace, f2)
  expect_identical(lcqc_sha256(path = f2), lcqc_sha256(path = f))
  bad <- withr::local_tempfile(fileext = ".trace")
  writeBin(charToRaw("NOTATRACEFILE0000"), bad)
  expect_error(lcqc_trace_read(bad), class = "lcqc_trace_invalid")
  writeBin(c(charToRaw("LCQCTRC1"), as.raw(c(5, 0, 0, 0)), as.raw(1:4)), bad)
  expect_error(lcqc_trace_read(bad), class = "lcqc_trace_invalid")
})

test_that("raw-file SHA-256 and MD5 are those of the chromatogram file's bytes", {
  raw <- as.raw(c(1:200, 0, 255))
  b <- fake_bundle(raw = raw, file_name = "C18-0001_run.csv")
  expect_identical(b$raw_files$sha256, .lcqc_sha256_raw(raw))
  tf <- withr::local_tempfile(fileext = ".csv")
  writeBin(raw, tf)
  expect_identical(b$raw_files$sha256, lcqc_sha256(path = tf))
  expect_identical(b$raw_files$md5, unname(tools::md5sum(tf)))
  expect_identical(b$raw_files$size_bytes, 202)
  expect_identical(b$raw_files$role, "chromatogram")
  expect_identical(b$raw_files$file_name, "C18-0001_run.csv")
})

test_that("the blank injection of tab 4 (kept as a file entry, as the app stores it) is a raw file with role blank", {
  content <- fake_content(raw = as.raw(1:100), file_name = "sample.csv")
  bytes <- as.raw(c(200:255, 0:10))
  entry <- list(name = "blank.csv", type = "text/csv", src = "upload", bytes = bytes, md5 = .lcqc_md5_raw(bytes))
  content$state[["peak_detect.blank"]] <- list(name = "blank.csv", file = entry, channel = "Signal")
  rf <- lcqc_results_bundle_legacy(content)$raw_files
  expect_identical(rf$role, c("chromatogram", "blank"))
  bl <- rf[rf$role == "blank", ]
  expect_identical(bl$file_name, "blank.csv")
  expect_identical(bl$sha256, .lcqc_sha256_raw(bytes))
  expect_identical(bl$md5, .lcqc_md5_raw(bytes))
  expect_identical(bl$size_bytes, length(bytes) + 0)
  #an entry without md5 or name still works
  content$state[["peak_detect.blank"]] <- list(file = list(name = "b2.csv", bytes = bytes), channel = "Signal")
  bl <- lcqc_results_bundle_legacy(content)$raw_files
  bl <- bl[bl$role == "blank", ]
  expect_identical(bl$file_name, "b2.csv")
  expect_identical(bl$md5, .lcqc_md5_raw(bytes))
})

test_that("the bundle reads sample name, ID and acquisition time from a Shimadzu ASCII file kept in the analysis", {
  f <- system.file("extdata", "exlc_shim1.txt", package = "lcqc")
  skip_if(!nzchar(f), "example file missing")
  raw <- readBin(f, "raw", file.size(f))
  m <- .lcqc_raw_file_metadata(list(name = "exlc_shim1.txt", bytes = raw))
  expect_identical(m$acquired_source, "ascii")
  expect_identical(m$sample_name, "example_lc_1")
  expect_identical(m$acquired_raw, "8/28/2023 11:01:08 PM")
  expect_identical(m$instrument_name, "HPLC")
  expect_identical(m$signal_unit, "mAU")
  inj <- lcqc_acquired_utc(m$acquired_raw, m$acquired_source)
  expect_identical(inj$at, "2023-08-28T23:01:08")
  expect_identical(inj$tz_known, 0L)
})

test_that("lcqc_acquired_utc reads each file format, and never guesses", {
  #Shimadzu LabSolutions binary: UTC offset recorded -> UTC
  a <- lcqc_acquired_utc("03.02.2001 04:05:06 (UTC+01:00)", "lcd")
  expect_identical(a[c("at", "tz_known")], list(at = "2001-02-03T03:05:06.000Z", tz_known = 1L))
  expect_identical(a$raw, "03.02.2001 04:05:06 (UTC+01:00)")
  expect_identical(lcqc_acquired_utc("28.08.2023 23:30:00 (UTC-03:30)", "lcd")$at, "2023-08-29T03:00:00.000Z")
  #.qgd and LCsolution: local time as written (an offset label of the reading PC is ignored)
  q <- lcqc_acquired_utc("03.02.2001 04:05:06", "qgd")
  expect_identical(q[c("at", "tz_known")], list(at = "2001-02-03T04:05:06", tz_known = 0L))
  expect_identical(lcqc_acquired_utc("03.02.2001 04:05:06 (UTC+03:00)", "qgd")$at, "2001-02-03T04:05:06")
  #ASCII exports: the instrument PC's locale
  expect_identical(lcqc_acquired_utc("28.08.2023 23:01:08", "ascii")$at, "2023-08-28T23:01:08")
  expect_identical(lcqc_acquired_utc("8/28/2023 11:01:08 PM", "ascii")$at, "2023-08-28T23:01:08")
  expect_identical(lcqc_acquired_utc("8/28/2023 12:01:08 AM", "ascii")$at, "2023-08-28T00:01:08")
  expect_identical(lcqc_acquired_utc("2/3/2023 1:05 PM", "ascii")$at, "2023-02-03T13:05:00")
  expect_identical(lcqc_acquired_utc("28/08/2023 23:01:08", "ascii")$at, "2023-08-28T23:01:08")
  expect_identical(lcqc_acquired_utc("2023-08-28 23:01:08", "ascii")$at, "2023-08-28T23:01:08")
  amb <- lcqc_acquired_utc("03/04/2023 10:00:00", "ascii")
  expect_true(is.na(amb$at))
  expect_identical(amb$raw, "03/04/2023 10:00:00")
  expect_true(is.na(lcqc_acquired_utc("31.02.2023 10:00:00", "ascii")$at))     #no such day
  expect_identical(lcqc_acquired_utc("8/28/2023 11:01:08 PM", "ascii")$tz_known, 0L)
  #ANDI netCDF: with and without an offset
  expect_identical(lcqc_acquired_utc("20230828230108+0300", "cdf")[c("at", "tz_known")],
                   list(at = "2023-08-28T20:01:08.000Z", tz_known = 1L))
  expect_identical(lcqc_acquired_utc("20230828230108", "cdf")[c("at", "tz_known")],
                   list(at = "2023-08-28T23:01:08", tz_known = 0L))
  #CSV, missing, garbage
  expect_true(is.na(lcqc_acquired_utc("2023-08-28 23:01:08", "csv")$at))
  expect_true(is.na(lcqc_acquired_utc(NA, "lcd")$at))
  expect_true(is.na(lcqc_acquired_utc("yesterday", "ascii")$at))
  expect_true(is.na(lcqc_acquired_utc("03.02.2001 04:05:06", NA)$at))
})

test_that("the settings hash ignores the LCQC version, report texts and column dimensions, not processing settings", {
  s1 <- fake_settings("1.3.0", serial = "C18-0001")
  s2 <- fake_settings("1.3.1", serial = "C18-0002")
  s2$rpr$tpars_oper <- "Someone else"
  s2$rpr$fontsize <- 12
  s2$perf$tplate$len$value <- 250
  s2$perf$addmets$id$value <- 2.1
  s2$rpr$tpars_new_field <- "x"
  attr(s2, "plates_changed") <- TRUE
  expect_identical(lcqc_settings_hash(s1), lcqc_settings_hash(s2))
  s3 <- s1
  s3$integ$method$selected <- if (identical(s1$integ$method$selected, "pd")) "gs" else "pd"
  expect_false(identical(lcqc_settings_hash(s3), lcqc_settings_hash(s1)))
  s4 <- s1
  s4$perf$addmets$flow$value <- 1.5                       #the flow rate is a method condition
  expect_false(identical(lcqc_settings_hash(s4), lcqc_settings_hash(s1)))
  s5 <- s1[rev(names(s1))]                                #order of names does not matter
  expect_identical(lcqc_settings_hash(s5), lcqc_settings_hash(s1))
  expect_identical(lcqc_settings_hash(NULL), lcqc_settings_hash(list()))
  expect_match(lcqc_settings_hash(s1), "^[0-9a-f]{64}$")
  expect_true(all(vapply(LCQC_METHOD_PER_RUN_FIELDS, is.character, logical(1))))
  expect_true(list(c("rpr", "tpars_sn")) %in% LCQC_METHOD_PER_RUN_FIELDS)
  expect_false(list(c("rpr", "tpars_mp")) %in% LCQC_METHOD_PER_RUN_FIELDS)
  #LCQC 1.5.0: the instrument's extra-column values never count and never travel with a method version; a blank
  #gradient time hashes as before (every stored settings_sha256 stays valid), a gradient time counts
  s6 <- s1
  s6$perf$tplate$ec_vol <- list(value = 5)
  s6$perf$tplate$ec_var <- list(value = 12.5)
  expect_identical(lcqc_settings_hash(s6), lcqc_settings_hash(s1))
  expect_true(list(c("perf", "tplate", "ec_var")) %in% LCQC_METHOD_PER_RUN_FIELDS)
  for (blank in list(NULL, NA, "")) {
    s7 <- s1
    s7$perf$tplate$tg <- list(value = blank)
    expect_identical(lcqc_settings_hash(s7), lcqc_settings_hash(s1))
  }
  s7$perf$tplate$tg <- list(value = 15)
  expect_false(identical(lcqc_settings_hash(s7), lcqc_settings_hash(s1)))
})

test_that("the summary stores the moment and instrument-corrected plate numbers and the gradient peak capacity (LCQC 1.5.0)", {
  b <- fake_bundle()
  tp <- b$tplate
  tp$W50 <- seq(0.05, by = 0.01, length.out = nrow(tp))
  tp$N_MOM <- tp$N_USP * 0.9
  tp$Nc_USP <- tp$N_USP * 1.1
  b$tplate <- tp
  b$column$len_mm <- 150
  b$settings$perf$tplate$tg <- list(value = 20)
  s <- lcqc_analysis_summary(b, list(lcqc_version = "1.5.0", saved_at = "2026-12-26T10:00:00+0300"))
  r <- s$results
  expect_equal(r$value[r$metric == "pcap"], 1 + 20/(4/sqrt(8*log(2)) * mean(tp$W50)), tolerance = 1e-9)
  expect_equal(r$value[r$metric == "N_MOM"], tp$N_MOM)
  expect_equal(r$value[r$metric == "Nc_USP"], tp$Nc_USP)
  expect_equal(r$value[r$metric == "Nm_MOM"], tp$N_MOM / 0.15)
  #(no gradient time: no peak capacity)
  b$settings$perf$tplate$tg <- list(value = NA)
  expect_false("pcap" %in% lcqc_analysis_summary(b, list(lcqc_version = "1.5.0"))$results$metric)
  #the codes can be specified, and need the plate step
  sm <- lcqc_spec_metrics()
  expect_true(all(c("N_MOM", "Nm_MOM", "h_MOM", "Nc_USP", "Nc_MOM", "pcap") %in% sm$metric))
  expect_identical(sm$scope[sm$metric == "pcap"], "column")
  expect_identical(lcqc:::.lcqc_metric_step(c("Nc_USP", "pcap", "N_MOM")), rep("tplate", 3))
})

test_that("the results digest is canonical: row order and float noise do not change it, a value does", {
  s <- lcqc_analysis_summary(fake_bundle(), list(lcqc_version = "1.3.0"))
  d <- lcqc_results_digest(s$peaks, s$results)
  expect_match(d, "^[0-9a-f]{64}$")
  expect_identical(lcqc_results_digest(s$peaks[rev(seq_len(nrow(s$peaks))), ], s$results[sample(nrow(s$results)), ]), d)
  r2 <- s$results
  r2$value <- r2$value * (1 + 1e-13)
  expect_identical(lcqc_results_digest(s$peaks, r2), d)
  r2$value[r2$metric == "N_USP" & r2$peak_no == 5] <- r2$value[r2$metric == "N_USP" & r2$peak_no == 5] + 1
  expect_false(identical(lcqc_results_digest(s$peaks, r2), d))
  p2 <- cbind(analysis_id = 9L, s$peaks)
  expect_identical(lcqc_results_digest(p2, s$results), d)
  expect_false(identical(lcqc_results_digest(NULL, NULL), d))
})

test_that("the metric map is one table with unique codes per element and column", {
  m <- lcqc_metric_map()
  expect_named(m, c("element", "column", "metric", "scope", "label", "unit"))
  expect_false(anyDuplicated(m[, c("element", "column", "metric")]) > 0)
  expect_true(all(m$scope %in% c("peak", "pair", "column")))
  expect_true(all(c("N_USP", "Rs_USP", "Rs_TAN", "alpha", "SN", "k", "Tf", "As", "pv", "linvel") %in% m$metric))
})
