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
