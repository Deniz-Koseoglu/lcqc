#Helpers for the Phase 3 tests (design/phase3_certificates_spec.md section 9): a synthetic test mix with known peaks,
#a method version with named peaks and specifications, a signatory and an approved certificate template, and a way to
#act under another login. All tests use temporary folders. fake_run() builds an lcqc_run (the result of lcqc_process(),
#WP2) with known results without the engine.

#The four peaks of the synthetic test mix: uracil (void marker), toluene (reference), naphthalene and biphenyl, as
#EMG peaks (gaussian sigma in min, exponential tau in min, area in signal x min). shift moves every retention time
#by a fraction (0.02 = 2 % later); impurity adds a small peak between toluene and naphthalene; split cuts naphthalene
#into two close peaks.
fake_testmix_peaks <- function(shift = 0, impurity = FALSE, split = FALSE) {
  pk <- data.frame(name = c("uracil", "toluene", "naphthalene", "biphenyl"), rt = c(1.00, 4.00, 6.00, 9.00),
                   sigma = c(0.020, 0.040, 0.055, 0.075), tau = c(0.004, 0.012, 0.018, 0.026),
                   area = c(20, 60, 80, 50), stringsAsFactors = FALSE)
  if (isTRUE(impurity)) {
    pk <- rbind(pk, data.frame(name = "impurity", rt = 5.00, sigma = 0.045, tau = 0.014, area = 4))
  }
  if (isTRUE(split)) {
    n <- which(pk$name == "naphthalene")
    pk <- rbind(pk[-n, ], data.frame(name = c("naphthalene", "naphthalene_split"), rt = c(5.97, 6.09),
                                     sigma = 0.045, tau = 0.015, area = c(60, 20)))
  }
  pk$rt <- pk$rt * (1 + shift)
  pk <- pk[order(pk$rt), ]
  pk$peak_no <- seq_len(nrow(pk))
  pk$area_pct <- 100 * pk$area / sum(pk$area)
  pk$height <- pk$area / (sqrt(2 * pi) * sqrt(pk$sigma^2 + pk$tau^2))   #approximate
  rownames(pk) <- NULL
  pk
}

#A synthetic test-mix chromatogram file: EMG peaks of fake_testmix_peaks() on a 0-12 min time axis (100 points per
#min) plus gaussian noise of sd 'noise' (fixed seed). format = "csv" writes Time,Signal. The Sample ID of a real file
#would be the serial: it is returned as attr(, "sample_id") together with attr(, "peaks"), "acquired" and "seq_no".
fake_testmix <- function(serial, shift = 0, impurity = FALSE, split = FALSE, noise = 0.2, format = "csv",
                         acquired = NULL, seq_no = NULL, file = tempfile(fileext = ".csv")) {
  if (!identical(format, "csv")) stop("fake_testmix(): only format = \"csv\" is written so far.", call. = FALSE)
  pk <- fake_testmix_peaks(shift, impurity, split)
  t <- seq(0, 12, by = 0.01)
  #exponentially modified gaussian of area a (log form, so that no term overflows)
  emg <- function(t, a, mu, s, tau) {
    a / tau * exp(s^2 / (2 * tau^2) - (t - mu) / tau + stats::pnorm((t - mu) / s - s / tau, log.p = TRUE))
  }
  y <- Reduce(`+`, lapply(seq_len(nrow(pk)), function(i) emg(t, pk$area[i], pk$rt[i], pk$sigma[i], pk$tau[i])))
  y <- y + withr::with_seed(42, stats::rnorm(length(t), sd = noise))
  utils::write.csv(data.frame(Time = t, Signal = round(y, 5)), file, row.names = FALSE)
  structure(file, sample_id = serial, peaks = pk, acquired = acquired, seq_no = seq_no)
}

#The named peaks of the test-mix method: uracil (void), toluene (reference), naphthalene, biphenyl; windows of +/- 3 %
#around the targets. biphenyl is identified by relative retention to toluene (2.25) when rrt = TRUE.
fake_method_peaks <- function(rrt = FALSE, pick = "flag", required = c(1L, 1L, 1L, 1L)) {
  mp <- data.frame(peak_id = 1:4, uid = paste0("mp-", 1:4), lineage_uid = paste0("L-", c("ura", "tol", "nap", "bip")),
                   seq = 1:4, name = c("uracil", "toluene", "naphthalene", "biphenyl"),
                   role = c("void", "reference", "analyte", "analyte"), id_by = "rt", target = c(1, 4, 6, 9),
                   anchor_id = NA_integer_, pick = pick, required = required, stringsAsFactors = FALSE)
  mp$lo <- mp$target * 0.97
  mp$hi <- mp$target * 1.03
  if (isTRUE(rrt)) {
    mp$id_by[4] <- "rrt"
    mp$anchor_id[4] <- 2L
    mp$target[4] <- 2.25
    mp$lo[4] <- 2.20
    mp$hi[4] <- 2.30
  }
  mp
}

#The 8 specifications of the test-mix method (spec_id 1-8): N (USP) of naphthalene >= 12000; Tf of naphthalene
#0.90-1.30; k of naphthalene >= 4.0; Rs (USP) toluene/naphthalene >= 2.0; back pressure <= 180 bar; rt of uracil
#0.95-1.05 (info only); area % of biphenyl >= 10; number of peaks <= 6.
fake_method_specs <- function() {
  data.frame(spec_id = 1:8, seq = 1:8,
             metric = c("N_USP", "Tf", "k", "Rs_USP", "bp", "rt", "area_pct", "n_peaks"),
             scope = c("peak", "peak", "peak", "pair", "column", "peak", "peak", "column"),
             peak_id = c(3L, 3L, 3L, 2L, NA, 1L, 4L, NA), peak2_id = c(NA, NA, NA, 3L, NA, NA, NA, NA),
             lower = c(12000, 0.90, 4.0, 2.0, NA, 0.95, 10, NA), upper = c(NA, 1.30, NA, NA, 180, 1.05, NA, 6),
             lower_incl = 1L, upper_incl = 1L, decimals = c(0L, 2L, 1L, 1L, 0L, 2L, 1L, 0L),
             severity = c(rep("release", 5), "info", "release", "release"), stringsAsFactors = FALSE)
}

#A summary (as lcqc_analysis_summary() gives it) of the synthetic test mix: its peak table and results that pass the
#specifications of fake_method_specs() (N 15000, Tf 1.05, k 5.0, Rs 3.2 between toluene and naphthalene).
fake_testmix_summary <- function(...) {
  pk <- fake_testmix_peaks(...)
  peaks <- data.frame(peak_no = pk$peak_no, peak_name = NA_character_, rt = pk$rt, rt_start = pk$rt - 0.1,
                      rt_end = pk$rt + 0.15, height = pk$height, area = pk$area, area_pct = pk$area_pct)
  nap <- pk$peak_no[pk$name == "naphthalene"][1]
  tol <- pk$peak_no[pk$name == "toluene"]
  r <- function(metric, p1, p2 = 0L, value) data.frame(metric = metric, peak_no = p1, peak2_no = p2, value = value,
                                                       value_text = NA_character_, stringsAsFactors = FALSE)
  results <- rbind(r("N_USP", pk$peak_no, value = 15000), r("Tf", pk$peak_no, value = 1.05),
                   r("k", pk$peak_no, value = pk$rt - 1), r("Rs_USP", tol, nap, value = 3.2),
                   r("t0", 0L, value = 1), r("n_peaks", 0L, value = nrow(pk)))
  results$value[results$metric == "k" & results$peak_no == nap] <- 5.0
  list(peaks = peaks, results = results)
}

#Run code under another actor login: every lcqc_db_* call made with db inside 'code' writes as 'login'.
as_login <- function(db, login, code, name = NULL) {
  db$actor <- lcqc_db_actor(login = login, name = name %||% login)
  code(db)
}

#A method version with the named peaks and specifications of the test mix (spec 9): an approved version (4 peaks,
#8 specs, replicates = 1) of a new test method, an approved certificate template version and one signatory. Written
#with SQL inside one write (the definition editor of WP1 is not used, so this works before it exists).
#Returns list(method, version, peaks (peak_ids by name), specs (spec_ids), template, tversion, signatory).
fake_method <- function(db, name = "Test mix method", rrt = FALSE, signatory = "TESTDOM\\qcm") {
  method <- lcqc_db_method_save(db, name)
  version <- lcqc_db_method_version_new(db, method, fake_settings(),
                                        conditions = list(mp = "ACN/water 60:40", wl = "UV 254 nm"),
                                        change_note = "test-mix method")
  mp <- fake_method_peaks(rrt = rrt)
  sp <- fake_method_specs()
  out <- lcqc_db_write(db, function(con, ctx) {
    ids <- integer(nrow(mp))
    for (i in seq_len(nrow(mp))) {
      anchor <- if (is.na(mp$anchor_id[i])) NA_integer_ else ids[mp$anchor_id[i]]
      DBI::dbExecute(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, role, id_by, target, lo, hi,
                           anchor_id, pick, required) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                     params = list(mp$lineage_uid[i], version, mp$seq[i], mp$name[i], mp$role[i], mp$id_by[i],
                                   mp$target[i], mp$lo[i], mp$hi[i], anchor, mp$pick[i], mp$required[i]))
      ids[i] <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
    }
    sids <- integer(nrow(sp))
    for (i in seq_len(nrow(sp))) {
      DBI::dbExecute(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, peak2_id, lower, upper,
                           lower_incl, upper_incl, decimals, severity) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                     params = list(version, sp$seq[i], sp$metric[i], sp$scope[i],
                                   if (is.na(sp$peak_id[i])) NA_integer_ else ids[sp$peak_id[i]],
                                   if (is.na(sp$peak2_id[i])) NA_integer_ else ids[sp$peak2_id[i]],
                                   sp$lower[i], sp$upper[i], sp$lower_incl[i], sp$upper_incl[i], sp$decimals[i],
                                   sp$severity[i]))
      sids[i] <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
    }
    DBI::dbExecute(con, "UPDATE method_version SET asym_metric = 'Tf', plate_metric = 'N_USP', res_metric = 'Rs_USP'
                         WHERE version_id = ?", params = list(version))
    DBI::dbExecute(con, "INSERT INTO cert_template (name, created_at, created_by) VALUES (?, ?, ?)",
                   params = list(paste(name, "template"), ctx$at, ctx$login))
    tid <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
    DBI::dbExecute(con, "INSERT INTO cert_template_version (template_id, version_no, layout_json, created_at, created_by)
                         VALUES (?, 1, '{}', ?, ?)", params = list(tid, ctx$at, ctx$login))
    tvid <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
    DBI::dbExecute(con, "UPDATE cert_template_version SET status = 'approved', approved_at = ?, approved_by = ?
                         WHERE tversion_id = ?", params = list(ctx$at, ctx$login, tvid))
    DBI::dbExecute(con, "INSERT OR IGNORE INTO signatory (login, display_name, title, created_at, created_by)
                         VALUES (?, 'Q. C. Manager', 'QC Manager', ?, ?)", params = list(signatory, ctx$at, ctx$login))
    list(peaks = stats::setNames(ids, mp$name), specs = sids, template = tid, tversion = tvid)
  })
  lcqc_db_method_version_status(db, version, "approved")
  c(list(method = method, version = version, signatory = signatory), out)
}

#Record a synthetic test-mix analysis (WP1 rest): a .lcqc file of its own whose summary carries the peak table and
#results of fake_testmix_summary() (shift, impurity, split), so that the named peaks of fake_method() identify and its
#specifications evaluate. injected_at: the injection time (UTC text) of the summary; ident: a run identification put
#into the summary (as the bundle of the engine would carry it). Further arguments go to lcqc_db_record(). Returns
#its result.
rec_testmix <- function(db, column = NULL, ..., shift = 0, impurity = FALSE, split = FALSE, saved_at = Sys.time(),
                        injected_at = NULL, ident = NULL, settings = NULL) {
  f <- if (is.null(settings)) fake_lcqc(saved_at = saved_at) else fake_lcqc_settings(settings, saved_at = saved_at)
  sm <- .lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary(shift = shift, impurity = impurity, split = split)
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  if (!is.null(injected_at)) sm$meta$injected_at <- injected_at
  if (!is.null(ident)) sm$ident <- ident
  lcqc_db_record(db, f, column = column, summary = sm, ...)
}

#A .lcqc file like fake_lcqc() whose settings (content and results bundle) are 'settings'.
fake_lcqc_settings <- function(settings, saved_at = Sys.time(), file = tempfile(fileext = ".lcqc")) {
  raw <- as.raw(sample(0:255, 64, replace = TRUE))
  content <- fake_content(raw = raw, file_name = "run.csv")
  content$settings <- settings
  content$results_bundle <- lcqc_results_bundle_legacy(content)
  content$results_bundle$settings <- settings
  header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.3.0", r_version = R.version.string,
                 saved_at = format(saved_at, "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC",
                 files = list(list(name = "run.csv", md5 = .lcqc_md5_raw(raw))),
                 steps_done = c("infile", "baseline", "peak_detection", "integration", "symmetry", "metrics"))
  lcqc_analysis_file_write(list(header = header, content = content), file)
  file
}

#Analyses as LCQC 1.3.0 saved them (record manifest version 1, no evaluation, a verdict set by hand) with the peak
#table and results of the synthetic test mix: rows written with SQL. Returns the analysis ids.
v1_testmix <- function(db, column_id, verdicts = c("pass", NA), method_version_id = NULL) {
  tm <- fake_testmix_summary()
  lcqc_db_write(db, function(con, ctx) {
    vapply(verdicts, function(v) {
      id <- db_test_analysis(con, ctx, column_id = column_id, verdict = v, method_version_id = method_version_id)
      p <- tm$peaks
      DBI::dbExecute(con, "INSERT INTO analysis_peak (analysis_id, peak_no, peak_name, rt, rt_start, rt_end, height, area,
                           area_pct) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
                     params = list(rep(id, nrow(p)), p$peak_no, p$peak_name, p$rt, p$rt_start, p$rt_end, p$height,
                                   p$area, p$area_pct))
      r <- tm$results
      DBI::dbExecute(con, "INSERT INTO analysis_result (analysis_id, metric, peak_no, peak2_no, value) VALUES (?, ?, ?, ?, ?)",
                     params = list(rep(id, nrow(r)), r$metric, r$peak_no, r$peak2_no, r$value))
      as.numeric(id)
    }, numeric(1))
  })
}

#The definition of fake_method() made through the definition editor in a new draft version of its method, with
#changes: specs (a data.frame of extra specification rows), cert (certificate choices), drop (metrics of
#specifications left out). Approved unless approve = FALSE. Returns the version id.
fake_version_from <- function(db, fm, specs = NULL, cert = NULL, drop = character(), approve = TRUE, confirm = NULL) {
  v <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "derived", copy_from = fm$version)
  d <- lcqc_db_method_definition(db, v)
  sp <- d$specs[!(d$specs$metric %in% drop), c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower",
                                                 "upper", "lower_incl", "upper_incl", "decimals", "limit_rule",
                                                 "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  if (!is.null(specs)) {
    for (k in setdiff(names(sp), names(specs))) specs[[k]] <- NA
    for (k in setdiff(names(specs), names(sp))) sp[[k]] <- NA
    specs$seq <- max(sp$seq) + seq_len(nrow(specs))
    sp <- rbind(sp, specs[, names(sp)])
  }
  lcqc_db_method_definition_save(db, v, specs = sp, cert = cert, row_version = d$version$row_version)
  if (approve) lcqc_db_method_version_status(db, v, "approved", confirm = confirm)
  v
}

#An lcqc_run (as lcqc_process() returns it) with known results, built without the engine, for the batch and
#certificate tests (spec 9): the file is fake_testmix(serial) (Sample ID = serial), the summary fake_testmix_summary(),
#identified and evaluated against 'method' (list(peaks, specs, conditions); default: the test-mix method) with the
#back pressure 'bp'; auto_verdict = 'verdict' (as given, not the evaluation's), flags = the evaluation's plus 'flags'.
#'...' goes to fake_testmix() / fake_testmix_summary() (shift, impurity, split).
fake_run <- function(serial, method = NULL, verdict = "pass", flags = character(), bp = 150, ...) {
  if (is.null(method)) method <- list(peaks = fake_method_peaks(), specs = fake_method_specs(), conditions = list(bp_unit = "bar"))
  f <- fake_testmix(serial, ...)
  bytes <- readBin(f, "raw", file.size(f))
  tm <- fake_testmix_summary(...)
  ident <- lcqc_identify_peaks(tm$peaks, method$peaks)
  spec <- lcqc_spec_eval(tm, ident, method$specs, run_values = list(bp = bp, bp_unit = "bar"))
  meta <- list(file_name = basename(f), format = "csv", sample_name = serial, sample_id = serial,
               acquired_raw = NA_character_, acquired_utc = NA_character_, acquired_tz_known = NA, acquired_source = "csv",
               instrument_name = NA_character_, signal_unit = NA_character_, acq_method = NA_character_,
               acq_method_path = NA_character_, sequence_no = NA_integer_, vial = NA_character_, injection_no = NA_integer_,
               bp_hint = NA_real_, bp_hint_unit = NA_character_, bp_hint_source = NA_character_)
  run <- list(file = list(name = basename(f), sha256 = lcqc:::.lcqc_sha256_raw(bytes), md5 = lcqc:::.lcqc_md5_raw(bytes),
                          size = length(bytes), bytes = bytes),
              metadata = meta, chrom = utils::read.csv(f), outputs = list(), ident = ident,
              unassigned = attr(ident, "unassigned"), bundle = NULL,
              summary = list(meta = list(sample_name = serial, sample_id = serial), peaks = tm$peaks, results = tm$results,
                             raw_files = NULL, trace = NULL),
              spec = spec, auto_verdict = verdict, flags = unique(c(attr(spec, "flags"), flags)),
              log = data.frame(step = "read", fun = "fake_run", seconds = 0, notes = NA_character_, warning = NA_character_),
              settings_sha256 = lcqc_settings_hash(list()), match_sha256 = lcqc_settings_hash(list()),
              results_digest = lcqc_results_digest(tm$peaks, tm$results), settings = list(), settings_used = list(),
              method = method, column = list(), conditions = list(bp = bp), blank = NULL,
              steps = c("read", "baseline", "smooth", "detect", "integ", "psym", "tplate", "res", "retf"), format = "csv",
              inputs = list(), seconds = 0, lcqc_version = as.character(utils::packageVersion("lcqc")),
              r_version = R.version.string, started_at = lcqc_now_utc())
  structure(run, class = "lcqc_run")
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Manual peak edits (PE4): real files of the synthetic test mix processed by the engine, with an edit log
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A version of the test-mix method for edited analyses: the specifications of fake_method() without N, Tf and the
#number of peaks, plus "number of peaks <= 16" (the noise of fake_testmix() gives 17 peaks with the split naphthalene,
#16 once its two parts are merged), so that the unedited split test mix fails (and its naphthalene is ambiguous) and
#the merged one passes. unassigned_max_pct: set on the version (NULL: none). Approved; returns the version id.
pe_version <- function(db, fm, unassigned_max_pct = NULL) {
  v <- fake_version_from(db, fm, drop = c("N_USP", "Tf", "n_peaks"), approve = FALSE,
                         specs = data.frame(metric = "n_peaks", scope = "column", peak = NA, peak2 = NA, lower = NA,
                                            upper = 16, lower_incl = 1L, upper_incl = 1L, decimals = 0L,
                                            severity = "release"))
  if (!is.null(unassigned_max_pct)) {
    lcqc_db_write(db, function(con, ctx) {
      DBI::dbExecute(con, "UPDATE method_version SET unassigned_max_pct = ? WHERE version_id = ?",
                     params = list(unassigned_max_pct, v))
    })
  }
  lcqc_db_method_version_status(db, v, "approved")
  v
}

#The merge of the split naphthalene of fake_testmix(split = TRUE) as an edit log (by 'by', with 'reason'), for the
#detection 'det' of that file.
pe_merge_log <- function(det, by = "TESTDOM\\ana", reason = "naphthalene split by the detection") {
  pe <- det$results$Peak_Extents
  nap <- which(pe$rt_finmax > 5.8 & pe$rt_finmax < 6.2)
  lower <- nap[which.min(pe$pk_ht[nap])]
  lcqc_peak_edits(data.frame(action = "merge", rt_apex = pe$rt_finmax[lower],
                             how = if (lower == max(nap)) "left" else "right", by = by, reason = reason,
                             at = "2026-12-24T10:00:00Z"))
}

#An analysis file of the synthetic test mix ('...' to fake_testmix(): split, impurity) processed by the engine against the method
#definition 'def' (lcqc_db_method_definition()) with the edit log 'log' (NULL: unedited) and bp 150: format 2
#(lcqc_run_write(), the default) or format 1 (the app's layout from .lcqc_run_content(); 'excluded': peak numbers
#excluded by hand in tab 4). Returns the path with attr(, "run").
pe_file <- function(def, serial = "C18-0001", log = NULL, format = 2L, excluded = integer(), ...,
                    file = tempfile(fileext = ".lcqc")) {
  f <- fake_testmix(serial, ...)
  run <- lcqc_process(f, fake_settings(), method = def, conditions = list(bp = 150), peak_edits = log)
  if (identical(as.integer(format), 2L)) {
    lcqc_run_write(run, file)
  } else {
    content <- lcqc:::.lcqc_run_content(run)
    content$sync$peak_detection$excluded_peaks <- as.integer(excluded)
    header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.4.0", r_version = R.version.string,
                   saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC",
                   files = list(list(name = run$file$name, md5 = run$file$md5)))
    lcqc_analysis_file_write(list(header = header, content = content), file)
  }
  structure(file, run = run)
}
