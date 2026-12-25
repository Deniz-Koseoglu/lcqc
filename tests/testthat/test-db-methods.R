#Test methods and method versions (spec 1.5)

#The app's default settings, filled like a real session (per-run fields set, as get_current_settings() saves them).
method_settings <- function(version = "1.3.0") {
  f <- system.file("shiny-app", "config", "default_settings.json", package = "lcqc")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny-app", "config", "default_settings.json")
  s <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  s <- c(list(lcqc_version = version), s)
  s$rpr$tpars_sn <- "C18-2026000123"
  s$rpr$tpars_pn <- "50015-150"
  s$rpr$tpars_desc <- "C18 150 x 4.6 mm"
  s$rpr$tpars_bn <- "L2612"
  s$rpr$tpars_oper <- "A. Analyst"
  s$rpr$tpars_dnum <- "QC-17"
  s$rpr$tpars_bp <- "112 bar"
  s$rpr$tpars_mp <- "ACN/water 60:40"
  s$perf$tplate$len$value <- 150
  s$perf$tplate$dp$value <- 5
  s$perf$addmets$len$value <- 150
  s$perf$addmets$id$value <- 4.6
  s$perf$addmets$dp$value <- 5
  s
}
path_get <- function(x, p) {
  for (k in p) x <- x[[k]]
  if (is.list(x)) x$value %||% x$selected else x
}

test_that("version lifecycle: draft -> approved -> retired; approving retires the previous approved version", {
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "RP standard test 150 mm", description = "uracil, toluene, naphthalene")
  expect_error(lcqc_db_method_save(db, "rp STANDARD test 150 MM"), class = "lcqc_db_duplicate")
  expect_error(lcqc_db_method_version_new(db, m, method_settings(), change_note = " "), class = "lcqc_db_reason_needed")
  v1 <- lcqc_db_method_version_new(db, m, method_settings(), list(mp = "ACN/water", tpars_flow = "1.0 mL/min"),
                                   change_note = "first version")
  v2 <- lcqc_db_method_version_new(db, "RP standard test 150 mm", method_settings(), change_note = "second")
  vs <- lcqc_db_list(db, "method_version", list(method_id = m))
  expect_identical(vs$version_no, 1:2)
  expect_identical(vs$status, c("draft", "draft"))
  expect_identical(jsonlite::fromJSON(vs$conditions_json[1]), list(flow = "1.0 mL/min", mp = "ACN/water"))
  expect_error(lcqc_db_method_version_new(db, m, method_settings(), list(wavelength = "254"), change_note = "x"),
               "Unknown test condition")
  #drafts can be changed; approved and retired versions cannot
  lcqc_db_write(db, function(con, ctx) DBI::dbExecute(con, "UPDATE method_version SET change_note = 'edited',
                                                            conditions_json = NULL WHERE version_id = ?", params = list(v2)))
  lcqc_db_method_version_status(db, v1, "approved")
  expect_identical(lcqc_db_get(db, "method_version", v1)$status, "approved")
  expect_false(is.na(lcqc_db_get(db, "method_version", v1)$approved_at))
  expect_db_error(lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "UPDATE method_version SET settings_json = '{}' WHERE version_id = ?", params = list(v1))
  }), "lcqc_db_rule", "identity_frozen")
  lcqc_db_method_version_status(db, v2, "approved")
  expect_identical(lcqc_db_list(db, "method_version", list(method_id = m), include_inactive = TRUE)$status,
                   c("retired", "approved"))
  h <- lcqc_db_history(db, "method_version", v1)
  expect_identical(h$to_status[nrow(h)], "retired")
  expect_match(h$reason[nrow(h)], "superseded by version 2")
  expect_identical(lcqc_db_list(db, "method_version", list(method_id = m))$version_no, 2L)
  #refused and reason-needing changes
  expect_error(lcqc_db_method_version_status(db, v2, "draft"), class = "lcqc_db_transition")
  expect_error(lcqc_db_method_version_status(db, v2, "retired"), class = "lcqc_db_reason_needed")
  v3 <- lcqc_db_method_version_new(db, m, method_settings(), change_note = "third")
  expect_error(lcqc_db_set_status(db, "method_version", v3, "retired"), class = "lcqc_db_reason_needed")
  lcqc_db_set_status(db, "method_version", v3, "retired", reason = "withdrawn")
  expect_identical(lcqc_db_get(db, "method_version", v3)$status, "retired")
  expect_error(lcqc_db_method_version_status(db, v3, "approved"), class = "lcqc_db_transition")
  expect_identical(lcqc_db_list(db, "method")$approved_version_id, as.integer(v2))
})

test_that("a new version blanks every per-run field; its hash equals the hash of the settings", {
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "RP test")
  s <- method_settings()
  v <- lcqc_db_method_version_new(db, m, s, change_note = "from the current settings")
  row <- lcqc_db_get(db, "method_version", v)
  stored <- jsonlite::fromJSON(row$settings_json, simplifyVector = FALSE)
  for (p in LCQC_METHOD_PER_RUN_FIELDS) {
    expect_identical(path_get(stored, p), "", info = paste(p, collapse = "$"))
    expect_false(identical(path_get(s, p), ""), info = paste(p, collapse = "$"))
  }
  #method conditions and other settings are kept
  expect_identical(stored$rpr$tpars_mp, "ACN/water 60:40")
  expect_identical(stored$integ, s$integ)
  expect_identical(row$settings_sha256, lcqc_settings_hash(s))
  expect_identical(lcqc_settings_hash(stored), row$settings_sha256)
  expect_identical(row$lcqc_version, as.character(utils::packageVersion("lcqc")))
  #JSON text is accepted too
  v2 <- lcqc_db_method_version_new(db, m, jsonlite::toJSON(s, auto_unbox = TRUE, digits = NA, null = "null"),
                                    change_note = "json")
  expect_identical(lcqc_db_get(db, "method_version", v2)$settings_sha256, row$settings_sha256)
})

test_that("lcqc_settings_hash ignores the LCQC version, report texts, column dimensions and auto-filled RT ranges", {
  a <- method_settings("1.3.0")
  b <- method_settings("1.3.1")
  b$rpr$tpars_sn <- "C18-2026000999"
  b$rpr$tpars_bn <- "L2701"
  b$perf$tplate$len$value <- 250
  b$rpr$fontsize <- 12
  expect_identical(lcqc_settings_hash(a), lcqc_settings_hash(b))
  #with a mocked package version: the settings saved by two LCQC versions hash alike
  local_mocked_bindings(packageVersion = function(pkg, ...) package_version("1.3.1"), .package = "utils")
  b$lcqc_version <- as.character(utils::packageVersion("lcqc"))
  expect_identical(b$lcqc_version, "1.3.1")
  expect_identical(lcqc_settings_hash(a), lcqc_settings_hash(b))
  #two files with different automatic RT ranges: saved blank by get_current_settings(..., rt_user)
  a$dimp$shim_trange_lower$value <- ""
  b$dimp$shim_trange_lower$value <- ""
  expect_identical(lcqc_settings_hash(a), lcqc_settings_hash(b))
  #a range the user set, and a changed integration setting, change it
  b$dimp$shim_trange_lower$value <- 0.5
  expect_false(identical(lcqc_settings_hash(a), lcqc_settings_hash(b)))
  b$dimp$shim_trange_lower$value <- ""
  b$integ$method$selected <- if (identical(a$integ$method$selected, "pd")) "eg" else "pd"
  expect_false(identical(lcqc_settings_hash(a), lcqc_settings_hash(b)))
})

test_that("lcqc_db_method_for gives the approved version of the product's default method", {
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "RP test")
  lcqc_db_product_save(db, list(part_number = "P-1", default_method = "RP test"))
  lcqc_db_product_save(db, list(part_number = "P-2"))
  expect_null(lcqc_db_method_for(db, "P-1"))
  v <- lcqc_db_method_version_new(db, m, method_settings(), change_note = "first")
  expect_null(lcqc_db_method_for(db, "P-1"))
  lcqc_db_method_version_status(db, v, "approved")
  r <- lcqc_db_method_for(db, "p-1")
  expect_identical(r$version_id, as.integer(v))
  expect_identical(r$name, "RP test")
  expect_null(lcqc_db_method_for(db, "P-2"))
  expect_error(lcqc_db_method_for(db, "P-3"), class = "lcqc_db_not_found")
  lcqc_db_method_save(db, "RP test (150 mm)", id = m)
  expect_identical(lcqc_db_method_for(db, "P-1")$name, "RP test (150 mm)")
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Phase 3 (design/phase3_certificates_spec.md 2.1-2.4, 7.1): the definition of a method version, copy_from, approval
#checks, steps and conditions, and the method match
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The named peaks and specifications of the test mix as editor input (peaks by name, no ids).
def_peaks <- function() {
  mp <- fake_method_peaks()
  mp[, c("name", "role", "id_by", "target", "lo", "hi", "pick", "required", "lineage_uid")]
}
def_specs <- function() {
  sp <- fake_method_specs()
  nm <- fake_method_peaks()$name
  sp$peak <- nm[sp$peak_id]
  sp$peak2 <- nm[sp$peak2_id]
  sp[, setdiff(names(sp), c("spec_id", "peak_id", "peak2_id"))]
}
mq <- function(db, sql, ...) lcqc_db_read(db, function(con) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
})

test_that("definition save on a draft: peaks in place by uid, specs remapped, removed peaks with their specs", {
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "Mix")
  v <- lcqc_db_method_version_new(db, m, method_settings(), list(wl = "UV 254 nm"), change_note = "v1")
  rv <- lcqc_db_get(db, "method_version", v)$row_version
  s1 <- lcqc_db_method_definition_save(db, v, peaks = def_peaks(), specs = def_specs(),
                                       cert = list(asym_metric = "Tf", plate_metric = "N_USP", res_metric = "Rs_USP",
                                                   bp_unit = "psi", mix = "RP mix"),
                                       row_version = rv)
  expect_identical(s1$row_version, rv + 1L)
  expect_identical(s1$peaks$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
  expect_identical(nrow(s1$specs), 8L)
  #the foreign keys are on for every connection
  expect_identical(mq(db, "PRAGMA foreign_keys")[[1]], 1L)
  d <- lcqc_db_method_definition(db, v)
  expect_identical(d$conditions, list(bp_unit = "psi", mix = "RP mix", wl = "UV 254 nm"))
  expect_identical(d$specs$peak_name[d$specs$metric == "Rs_USP"], "toluene")
  expect_identical(d$specs$peak2_name[d$specs$metric == "Rs_USP"], "naphthalene")
  expect_identical(d$peaks$lineage_uid, paste0("L-", c("ura", "tol", "nap", "bip")))
  expect_identical(nrow(d$problems), 0L)
  #a stale row_version is refused
  expect_error(lcqc_db_method_definition_save(db, v, peaks = def_peaks(), row_version = rv), class = "lcqc_db_conflict")
  #second save: rename toluene and swap two seq numbers (kept peaks keep their uid and lineage), remove biphenyl (its
  #area % spec goes with it), add ethylbenzene identified relative to a new peak inserted in the same save
  pk <- d$peaks[, c("uid", "seq", "name", "role", "id_by", "target", "lo", "hi", "pick", "required")]
  pk$name[2] <- "Toluene (ref)"
  pk$seq[1:2] <- c(2L, 1L)
  pk <- pk[pk$name != "biphenyl", ]
  pk$anchor <- NA
  pk <- rbind(pk, data.frame(uid = NA, seq = 5:6, name = c("ethylbenzene", "propylbenzene"), role = "analyte",
                             id_by = c("rrt", "rt"), target = c(1.2, 8), lo = c(1.15, 7.8), hi = c(1.25, 8.2),
                             pick = "flag", required = 1L, anchor = c("propylbenzene", NA)))
  s2 <- lcqc_db_method_definition_save(db, v, peaks = pk, row_version = s1$row_version)
  d2 <- lcqc_db_method_definition(db, v)
  expect_identical(d2$peaks$name, c("Toluene (ref)", "uracil", "naphthalene", "ethylbenzene", "propylbenzene"))
  expect_identical(d2$peaks$uid[1:3], d$peaks$uid[c(2, 1, 3)])
  expect_identical(d2$peaks$lineage_uid[1:3], d$peaks$lineage_uid[c(2, 1, 3)])
  expect_identical(d2$peaks$anchor_name[d2$peaks$name == "ethylbenzene"], "propylbenzene")
  expect_false("area_pct" %in% d2$specs$metric)
  expect_identical(nrow(d2$specs), 7L)
  expect_identical(d2$specs$peak_name[d2$specs$metric == "Rs_USP"], "Toluene (ref)")
  ev <- lcqc_db_history(db, "method_version", v)
  det <- jsonlite::fromJSON(ev$detail[nrow(ev)])
  expect_identical(unlist(det$peaks), c(added = 2L, updated = 3L, removed = 1L))
  #specs given again by uid and by name: updated in place, one removed, one added
  sp <- d2$specs[, c("uid", "seq", "metric", "peak_uid", "peak2_uid", "lower", "upper", "decimals", "severity")]
  names(sp)[4:5] <- c("peak", "peak2")
  sp$lower[sp$metric == "N_USP"] <- 15000
  sp <- sp[sp$metric != "n_peaks", ]
  sp <- rbind(sp, data.frame(uid = NA, seq = 20L, metric = "k", peak = "ethylbenzene", peak2 = NA, lower = 0.5,
                             upper = NA, decimals = 1L, severity = "info"))
  s3 <- lcqc_db_method_definition_save(db, v, specs = sp, row_version = s2$row_version)
  d3 <- lcqc_db_method_definition(db, v)
  expect_identical(d3$specs$uid[d3$specs$metric == "N_USP"], d2$specs$uid[d2$specs$metric == "N_USP"])
  expect_identical(d3$specs$lower[d3$specs$metric == "N_USP"], 15000)
  expect_identical(nrow(d3$specs), 7L)
  expect_identical(d3$specs$peak_name[d3$specs$seq == 20L], "ethylbenzene")
  #wrong tables are refused with their problems, and nothing is written
  bad <- pk
  bad$name[3] <- "TOLUENE (REF)"
  e <- expect_db_error(lcqc_db_method_definition_save(db, v, peaks = bad, row_version = NULL), "lcqc_db_rule", "definition")
  expect_match(e$problems, "two peaks are named", all = FALSE)
  bad <- pk
  bad$anchor[bad$name == "ethylbenzene"] <- NA
  expect_db_error(lcqc_db_method_definition_save(db, v, peaks = bad, row_version = NULL), "lcqc_db_rule", "definition")
  bad <- sp
  bad$peak[bad$metric == "Tf"] <- "biphenyl"
  expect_db_error(lcqc_db_method_definition_save(db, v, specs = bad, row_version = NULL), "lcqc_db_rule", "definition")
  bad <- sp
  bad$metric[1] <- "bogus"
  expect_db_error(lcqc_db_method_definition_save(db, v, specs = bad, row_version = NULL), "lcqc_db_rule", "definition")
  bad <- sp
  bad$scope <- NA
  bad$scope[1] <- "pair"
  expect_db_error(lcqc_db_method_definition_save(db, v, specs = bad, row_version = NULL), "lcqc_db_rule", "definition")
  expect_db_error(lcqc_db_method_definition_save(db, v, cert = list(bp_unit = "atm"), row_version = NULL),
                  "lcqc_db_rule", "code")
  expect_error(lcqc_db_method_definition_save(db, v, cert = list(colour = "red"), row_version = NULL), "Unknown")
  expect_identical(lcqc_db_method_definition(db, v)$version$row_version, s3$row_version)
})

test_that("an approved version's definition is frozen; the database refuses changes too", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  d <- lcqc_db_method_definition(db, fm$version)
  expect_db_error(lcqc_db_method_definition_save(db, fm$version, peaks = d$peaks, row_version = NULL), "lcqc_db_rule",
                  "identity_frozen")
  expect_db_error(lcqc_db_method_definition_save(db, fm$version, cert = list(wl = "UV 220 nm"), row_version = NULL),
                  "lcqc_db_rule", "identity_frozen")
  expect_db_error(lcqc_db_write(db, function(con, ctx) DBI::dbExecute(con, "UPDATE method_peak SET hi = hi + 1
                                                                        WHERE version_id = ?", params = list(fm$version))),
                  "lcqc_db_rule", "identity_frozen")
  expect_db_error(lcqc_db_write(db, function(con, ctx) DBI::dbExecute(con, "DELETE FROM method_spec WHERE version_id = ?",
                                                                      params = list(fm$version))),
                  "lcqc_db_rule", "identity_frozen")
})

test_that("copy_from keeps the lineage, remaps anchors and spec peaks, copies certificate choices and conditions", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db, rrt = TRUE)
  d1 <- lcqc_db_method_definition(db, fm$version)
  #default: the newest earlier version of the method
  v2 <- lcqc_db_method_version_new(db, fm$method, fake_settings(), list(mp = "ACN/water 50:50"), change_note = "v2")
  d2 <- lcqc_db_method_definition(db, v2)
  expect_identical(d2$peaks$lineage_uid, d1$peaks$lineage_uid)
  expect_false(any(d2$peaks$uid %in% d1$peaks$uid))
  expect_false(any(d2$peaks$peak_id %in% d1$peaks$peak_id))
  bip <- d2$peaks[d2$peaks$name == "biphenyl", ]
  expect_identical(bip$id_by, "rrt")
  expect_identical(bip$anchor_name, "toluene")
  expect_true(bip$anchor_id %in% d2$peaks$peak_id)
  expect_identical(d2$specs[, c("metric", "peak_name", "peak2_name", "lower", "upper", "decimals")],
                   d1$specs[, c("metric", "peak_name", "peak2_name", "lower", "upper", "decimals")])
  expect_true(all(stats::na.omit(c(d2$specs$peak_id, d2$specs$peak2_id)) %in% d2$peaks$peak_id))
  expect_identical(d2$cert[c("asym_metric", "plate_metric", "res_metric", "replicates")],
                   d1$cert[c("asym_metric", "plate_metric", "res_metric", "replicates")])
  expect_identical(d2$conditions, list(mp = "ACN/water 50:50", wl = "UV 254 nm"))
  expect_identical(jsonlite::fromJSON(lcqc_db_history(db, "method_version", v2)$detail[1])$copy_from, fm$version)
  #copy_from = FALSE: nothing; an explicit version of another method
  v3 <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "empty", copy_from = FALSE)
  expect_identical(nrow(lcqc_db_method_definition(db, v3)$peaks), 0L)
  m2 <- lcqc_db_method_save(db, "Other method")
  v4 <- lcqc_db_method_version_new(db, m2, fake_settings(), change_note = "from the mix", copy_from = fm$version)
  expect_identical(lcqc_db_method_definition(db, v4)$peaks$lineage_uid, d1$peaks$lineage_uid)
  #Phase 2 hashes are unchanged: settings_sha256 is lcqc_settings_hash() of the settings
  expect_identical(lcqc_db_get(db, "method_version", v2)$settings_sha256, lcqc_settings_hash(fake_settings()))
})

test_that("approval checks: problems refused with their list, confirm items approved with a confirmation", {
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "Mix")
  v <- lcqc_db_method_version_new(db, m, method_settings(), change_note = "v1", steps = c("baseline", "detect", "integ"))
  pk <- def_peaks()
  pk$pick[3] <- "largest"
  pk$hi[2] <- 6.0                                      #toluene's window reaches naphthalene's
  pk$lineage_uid <- NULL
  sp <- def_specs()
  sp <- rbind(sp, data.frame(seq = 9:10, metric = c("rsd_height", "rt_dev_ref"), scope = c("replicate", "peak"),
                             lower = NA, upper = c(1.0, 2.0), lower_incl = 1L, upper_incl = 1L, decimals = 2L,
                             severity = "release", peak = "naphthalene", peak2 = NA))
  sp$limit_rule <- c(rep("fixed", 8), "jp_reduced", "fixed")
  rv <- lcqc_db_get(db, "method_version", v)$row_version
  lcqc_db_method_definition_save(db, v, peaks = pk, specs = sp, cert = list(asym_metric = "Tf"), row_version = rv)
  s <- method_settings()
  d <- lcqc_db_method_definition(db, v)
  codes <- d$problems$code
  expect_true(all(c("window_overlap", "pick_not_flag", "steps", "replicates", "rsd_height", "reference_missing",
                    "wl_missing") %in% codes))
  expect_identical(d$steps, c("baseline", "detect", "integ"))
  expect_false(d$steps_derived)
  e <- expect_error(lcqc_db_method_version_status(db, v, "approved", confirm = TRUE), class = "lcqc_method_incomplete")
  expect_s3_class(e, "lcqc_db_rule")
  expect_identical(e$code, "method_incomplete")
  expect_setequal(e$problems$code, c("steps", "replicates", "reference_missing", "wl_missing"))
  expect_identical(lcqc_db_get(db, "method_version", v)$status, "draft")
  #fix the problems that need fixing; the confirm items remain
  ref <- lcqc_db_write(db, function(con, ctx) db_test_analysis(con, ctx))
  rv <- lcqc_db_get(db, "method_version", v)$row_version
  lcqc_db_method_definition_save(db, v, cert = list(steps = NA, replicates = 3, reference_analysis = sprintf("A-%06d", ref),
                                                    wl = "UV 254 nm"), row_version = rv)
  d <- lcqc_db_method_definition(db, v)
  expect_true(d$steps_derived)
  expect_true(all(c("baseline", "detect", "integ", "tplate", "psym", "res", "retf") %in% d$steps))
  expect_true(all(d$problems$confirm))
  e <- expect_error(lcqc_db_method_version_status(db, v, "approved", confirm = c("window_overlap", "pick_not_flag")),
                    class = "lcqc_method_incomplete")
  expect_identical(e$confirm, "rsd_height")
  lcqc_db_method_version_status(db, v, "approved", confirm = c("window_overlap", "pick_not_flag", "rsd_height"))
  expect_identical(lcqc_db_get(db, "method_version", v)$status, "approved")
  h <- lcqc_db_history(db, "method_version", v)
  expect_setequal(unlist(jsonlite::fromJSON(h$detail[h$action == "status"])$confirmed),
                  c("window_overlap", "pick_not_flag", "rsd_height"))
  #Target Peaks with release specifications needs a confirmation; an rrt peak on an rrt anchor is a problem
  s$pdet$mode$selected <- "target"
  v2 <- lcqc_db_method_version_new(db, m, s, list(wl = "UV 254 nm"), change_note = "target", copy_from = FALSE)
  pk <- def_peaks()
  pk$lineage_uid <- NULL
  pk$id_by[4] <- "rrt"; pk$anchor <- c(NA, NA, NA, "toluene"); pk$target[4] <- 2.25; pk$lo[4] <- 2.2; pk$hi[4] <- 2.3
  lcqc_db_method_definition_save(db, v2, peaks = pk, specs = def_specs(), row_version = NULL)
  expect_identical(lcqc_db_method_definition(db, v2)$problems$code, "target_mode")
  expect_error(lcqc_db_method_version_status(db, v2, "approved"), class = "lcqc_method_incomplete")
  lcqc_db_method_version_status(db, v2, "approved", confirm = "target_mode")
  #a version without named peaks and specifications is approved as in 1.3.0 (no wavelength needed)
  v3 <- lcqc_db_method_version_new(db, m, method_settings(), change_note = "plain", copy_from = FALSE)
  lcqc_db_method_version_status(db, v3, "approved")
  expect_identical(lcqc_db_get(db, "method_version", v3)$status, "approved")
})

test_that("conditions: wl, mix, bp_unit and bp_corrected are kept; steps are checked", {
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "Mix")
  v <- lcqc_db_method_version_new(db, m, method_settings(), list(wl = "UV 254 nm", tpars_mix = "RP mix",
                                                                  bp_unit = "PSI", bp_corrected = "true"),
                                  change_note = "v1", steps = "baseline, detect,integ,tplate")
  row <- lcqc_db_get(db, "method_version", v)
  expect_identical(jsonlite::fromJSON(row$conditions_json),
                   list(bp_corrected = TRUE, bp_unit = "psi", mix = "RP mix", wl = "UV 254 nm"))
  expect_identical(row$steps, "baseline,detect,integ,tplate")
  expect_db_error(lcqc_db_method_version_new(db, m, method_settings(), list(bp_unit = "atm"), change_note = "x"),
                  "lcqc_db_rule", "code")
  expect_db_error(lcqc_db_method_version_new(db, m, method_settings(), change_note = "x", steps = "magic"),
                  "lcqc_db_rule", "code")
})

test_that("method match: arming the peak-number fields keeps 1 with a named peak table; a mode field gives 0", {
  v <- method_settings()
  a <- v
  a$rpr$peak_indices <- list(value = c(1, 3, 4, 6))
  a$perf$retf$t0_peak_index <- list(value = 2)
  expect_identical(lcqc_method_match(a, v, named = TRUE), 1L)
  expect_identical(lcqc_method_match(a, v), 0L)
  a$integ$method$selected <- if (identical(a$integ$method$selected, "pd")) "eg" else "pd"
  expect_identical(lcqc_method_match(a, v, named = TRUE), 0L)
  #recorded: the database's method_match uses the same rule (see also test-db-eval.R)
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  s <- fake_settings()
  s$perf$res$peaks1_manual <- list(value = "3")
  rec <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150), settings = s)
  expect_identical(lcqc_db_get(db, "analysis", rec$analysis_id)$method_match, 1L)
  rec2 <- rec_testmix(db, "C18-0002", method_version = r$version, settings = s)
  expect_identical(lcqc_db_get(db, "analysis", rec2$analysis_id)$method_match, 0L)
})

test_that("an information specification may have no limit (editor and database); a release one may not", {
  #(LCQC 1.4.0: migration 0002 amended in place, method_spec CHECK; user decision 2026-12-25)
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- lcqc_db_method_version_new(db, fm$method, fake_settings(), change_note = "info specs", copy_from = fm$version)
  d <- lcqc_db_method_definition(db, v)
  sp <- d$specs[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "decimals", "severity")]
  names(sp)[5:6] <- c("peak", "peak2")
  add <- data.frame(uid = NA, seq = 20L, metric = "k", scope = "peak", peak = "toluene", peak2 = NA, lower = NA,
                    upper = NA, decimals = 2L, severity = "info")
  lcqc_db_method_definition_save(db, v, specs = rbind(sp, add), row_version = d$version$row_version)
  d2 <- lcqc_db_method_definition(db, v)
  s <- d2$specs[d2$specs$seq == 20L, ]
  expect_true(is.na(s$lower) && is.na(s$upper) && s$severity == "info")
  #a release one without a limit: refused by the editor's rules and by the database
  add$severity <- "release"
  add$seq <- 21L
  expect_db_error(lcqc_db_method_definition_save(db, v, specs = rbind(sp, add), row_version = NULL), "lcqc_db_rule",
                  "definition")
  expect_error(lcqc_db_write(db, function(con, ctx) DBI::dbExecute(con, "UPDATE method_spec SET severity = 'release'
                                                                      WHERE spec_id = ?", params = list(s$spec_id))),
               "CHECK constraint failed")
  #the approval checks have nothing against it; approved, it is frozen as any other
  lcqc_db_method_version_status(db, v, "approved")
  expect_identical(lcqc_db_method_definition(db, v)$version$status, "approved")
})
