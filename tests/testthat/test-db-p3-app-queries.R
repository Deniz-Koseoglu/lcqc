# Package queries the Phase 3 screens need (Phase 3 WP5, unit A2; design/phase3_certificates_spec.md 6.2, 6.3, 6.7,
# 6.9, 6.10, 6.11): the certificate state of the column list and its filter, search for batch and group numbers, the
# Approvals page's request columns and product filter, the zip of a download, the next certificate number and the
# number list, the replicate statistics preview, and the live check of a method definition.

aq <- function(db, sql, ...) lcqc_db_read(db, function(con) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
})
aq_render <- function(payload, file, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
  grDevices::pdf(file, width = 8.27, height = 11.69)
  grid::grid.newpage()
  grid::grid.text(paste(payload$number, lang))
  grDevices::dev.off()
  invisible(file)
}
aq_fixture <- function(db, serials) {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_cert_settings(db, list(default_template = fm$template, company_tz = "Europe/Istanbul"), reason = "set up")
  a <- lapply(serials, function(s) rec_testmix(db, s, method_version = fm$version, run_values = list(bp = 150)))
  names(a) <- serials
  list(r = r, fm = fm, a = a)
}
aq_approve <- function(db, req) as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_approve(d, req))

test_that("column list: certificate state issued / review / pending / none, passed_none, and the filter", {
  skip_if_no_db()
  db <- local_test_db()
  x <- aq_fixture(db, c("C18-0001", "C18-0002", "C18-0003", "C18-0004"))
  testthat::local_mocked_bindings(.lcqc_cert_render = aq_render, .package = "lcqc")
  q1 <- lcqc_db_certificate_request(db, "C18-0001")
  aq_approve(db, q1$request_id)
  q2 <- lcqc_db_certificate_request(db, "C18-0002")
  aq_approve(db, q2$request_id)
  lcqc_db_invalidate(db, x$a[["C18-0002"]]$analysis_id, reason = "wrong vial")   # -> review
  q3 <- lcqc_db_certificate_request(db, "C18-0003")                              # -> pending
  st <- function() {
    l <- lcqc_db_list(db, "column")
    stats::setNames(l$cert_state, l$serial)
  }
  s <- st()
  expect_identical(unname(s[c("C18-0001", "C18-0002", "C18-0003", "C18-0004", "C18-0005")]),
                   c("issued", "review", "pending", "none", "none"))
  l <- lcqc_db_list(db, "column")
  expect_identical(l$cert_number[l$serial == "C18-0001"], q1$number)
  expect_identical(l$cert_number[l$serial == "C18-0003"], q3$number)
  expect_true(is.na(l$cert_number[l$serial == "C18-0004"]))
  f <- function(...) sort(lcqc_db_list(db, "column", filters = list(cert_state = c(...)))$serial)
  expect_identical(f("issued"), "C18-0001")
  expect_identical(f("review", "pending"), c("C18-0002", "C18-0003"))
  expect_identical(f("passed_none"), "C18-0004")              # (passed, nothing issued or pending; C18-0005 untested)
  expect_identical(f("none", "issued"), c("C18-0001", "C18-0004", "C18-0005", "HIL-0001", "HIL-0002", "HIL-0003"))
  expect_identical(lcqc_db_list(db, "column", filters = list(cert_state = "passed_none", product = "P-250"))$serial, "C18-0004")
  expect_error(lcqc_db_list(db, "column", filters = list(cert_state = "shipped")), "Unknown cert_state")
  # a reissue requested for the certificate to review -> pending
  rec_testmix(db, "C18-0002", method_version = x$fm$version, run_values = list(bp = 150))
  lcqc_db_certificate_reissue(db, q2$number, reason = "new test")
  expect_identical(st()[["C18-0002"]], "pending")
  # the card: the Phase 3 columns of the analyses
  cd <- lcqc_db_column(db, "C18-0001")$analyses
  for (k in c("verdict_source", "auto_verdict", "group_id", "g_number", "batch_id", "b_number", "injection_no", "eval_id",
              "n_peaks_edited", "n_peaks_excluded", "cert_numbers")) {
    expect_true(k %in% names(cd), info = k)
  }
  expect_identical(cd$verdict_source, "auto")
  expect_identical(cd$cert_numbers, paste(q1$number, "rev. 0"))
})

test_that("search: batch and replicate group numbers as shown, exact only", {
  skip_if_no_db()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L), cert = list(replicates = 2))
  a <- vapply(1:2, function(k) as.numeric(rec_testmix(db, "C18-0001", method_version = v, shift = k * 0.001,
                                                      run_values = list(bp = 150))$analysis_id), 0)
  g <- lcqc_db_group_save(db, a)
  gid <- aq(db, "SELECT group_id FROM replicate_group")$group_id
  s <- lcqc_db_search(db, sprintf("G-%06d", gid))
  expect_identical(s$kind, "group")
  expect_identical(s$id, as.numeric(gid))
  expect_match(s$label, "C18-0001")
  expect_identical(lcqc_db_search(db, paste0("g", gid))$kind, "group")
  expect_identical(nrow(lcqc_db_search(db, "G-000999")), 0L)
  # a batch row (written as lcqc_db_batch_save() writes it, without running a batch)
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO batch_run (batch_id, uid, method_version_id, settings_sha256, n_files, n_columns,
                         started_at, lcqc_version, created_at, created_by)
                         VALUES (12, 'b-uid-12', ?, ?, 3, 2, ?, '1.4.0', ?, ?)",
                   params = list(fm$version, strrep("a", 64), ctx$at, ctx$at, ctx$login))
  })
  s <- lcqc_db_search(db, "B-000012")
  expect_identical(s$kind, "batch")
  expect_identical(s$id, 12)
  expect_identical(lcqc_db_search(db, "b12")$id, 12)
})

test_that("requests for the Approvals page: verdicts, blocking flags and acknowledgements, numbers, self-approval, product filter", {
  skip_if_no_db()
  db <- local_test_db()
  x <- aq_fixture(db, c("C18-0001", "C18-0004"))
  q1 <- lcqc_db_certificate_request(db, "C18-0001")
  q2 <- lcqc_db_certificate_request(db, "C18-0004")
  r <- lcqc_db_certificate_requests(db)
  expect_identical(nrow(r), 2L)
  for (k in c("auto_verdict", "verdict", "flags", "acks", "flag_detail", "analysis_numbers", "group_number",
              "batch_numbers", "self_approval", "four_eyes_block", "request_acks")) {
    expect_true(k %in% names(r), info = k)
  }
  expect_identical(r$auto_verdict, c("pass", "pass"))
  expect_identical(r$verdict, c("pass", "pass"))
  expect_identical(r$analysis_numbers[r$serial == "C18-0001"], lcqc:::.lcqc_a_number(x$a[["C18-0001"]]$analysis_id))
  expect_true(all(is.na(r$group_number)) && all(is.na(r$batch_numbers)))
  expect_identical(r$flags[[1]], character())
  # the requester (and saver) sees self-approval; another login does not
  expect_identical(r$self_approval, c(TRUE, TRUE))
  expect_identical(r$four_eyes_block, c(FALSE, FALSE))
  r2 <- as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_requests(d))
  expect_identical(r2$self_approval, c(FALSE, FALSE))
  # logins compare ignoring letter case and surrounding spaces (normalised once for all rows, WP6 performance); the
  # saver of the test counts as well as the requester
  r2b <- as_login(db, "TESTDOM\\qcm", function(d) {
    d$actor$login <- " testdom\\TESTER "
    lcqc_db_certificate_requests(d)
  })
  expect_identical(r2b$self_approval, c(TRUE, TRUE))
  lcqc_db_cert_settings(db, list(four_eyes = TRUE), reason = "second person")
  expect_identical(lcqc_db_certificate_requests(db)$four_eyes_block, c(TRUE, TRUE))
  # product filter
  expect_identical(lcqc_db_certificate_requests(db, product = "P-250")$serial, "C18-0004")
  expect_identical(lcqc_db_certificate_requests(db, product = c("P-150", "P-250"))$serial, c("C18-0001", "C18-0004"))
  # a blocking flag acknowledged at save is listed with its reason; the request's own acknowledgements merge in
  a3 <- rec_testmix(db, "C18-0002", method_version = x$fm$version, run_values = list(bp = 150), impurity = TRUE)
  fl <- aq(db, "SELECT e.flags FROM evaluation e JOIN analysis a ON a.eval_id = e.eval_id WHERE a.analysis_id = ?",
           a3$analysis_id)$flags
  fls <- lcqc:::.lcqc_eval_flags_of(fl)
  blk <- fls[sub(":.*$", "", fls) %in% lcqc_flags()$flag[lcqc_flags()$blocking]]
  skip_if(!length(blk), "the impurity raised no blocking flag")
  acks <- stats::setNames(as.list(rep("impurity known from the packing", length(blk))), blk)
  q3 <- lcqc_db_certificate_request(db, "C18-0002", acks = acks)
  r3 <- lcqc_db_certificate_requests(db, column = "C18-0002")
  expect_identical(sort(r3$flags[[1]]), sort(blk))
  expect_identical(r3$acks[[1]][[blk[1]]], "impurity known from the packing")
  # 200 pending requests list quickly (target < 300 ms on the app's PC; generous here)
  t <- system.time(for (i in 1:3) lcqc_db_certificate_requests(db))[["elapsed"]] / 3
  expect_lt(t, 2)
  # self-approval through the saver of the test: requested by another login, saved by the test actor
  rec_testmix(db, "C18-0003", method_version = x$fm$version, run_values = list(bp = 150))
  as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_request(d, "C18-0003"))
  sa <- function(login) as_login(db, login, function(d) lcqc_db_certificate_requests(d, column = "C18-0003")$self_approval)
  expect_identical(lcqc_db_certificate_requests(db, column = "C18-0003")$self_approval, TRUE)
  expect_identical(sa("TESTDOM\\QCM"), TRUE)
  expect_identical(sa("TESTDOM\\rev"), FALSE)
})

test_that("export into a zip: renditions and index.csv, read back with utils::unzip()", {
  skip_if_no_db()
  db <- local_test_db()
  x <- aq_fixture(db, c("C18-0001", "C18-0002"))
  testthat::local_mocked_bindings(.lcqc_cert_render = aq_render, .package = "lcqc")
  for (s in c("C18-0001", "C18-0002")) aq_approve(db, lcqc_db_certificate_request(db, s, langs = c("en", "ru"))$request_id)
  ids <- aq(db, "SELECT document_id FROM document WHERE kind = 'column_certificate'")$document_id
  z <- file.path(withr::local_tempdir(), "sub folder", "certificates.zip")
  idx <- lcqc_db_certificate_export(db, ids, zip = z)
  expect_identical(attr(idx, "zip"), z)
  ls <- utils::unzip(z, list = TRUE)
  expect_setequal(ls$Name, c(idx$file, "index.csv"))
  out <- withr::local_tempdir()
  utils::unzip(z, exdir = out)
  for (f in idx$file) {
    expect_identical(unname(tools::md5sum(file.path(out, f))),
                     unname(tools::md5sum(lcqc_db_certificate_file(db, sub("_r0_.*$", "", sub("^[^_]*_[^_]*_", "", f)),
                                                                    lang = sub("^.*_([a-z+-]+)[.]pdf$", "\\1", f)))))
  }
  ix <- utils::read.csv(file.path(out, "index.csv"), encoding = "UTF-8", check.names = FALSE)
  expect_identical(nrow(ix), 4L)
  # the CRC-32 of the R fallback equals digest's
  b <- as.raw(c(0:255, 255:0, 1:7))
  expect_identical(lcqc:::.lcqc_crc32(b), as.numeric(paste0("0x", digest::digest(b, algo = "crc32", serialize = FALSE))))
  expect_identical(lcqc:::.lcqc_crc32(b, use_digest = FALSE), as.numeric(paste0("0x", digest::digest(b, algo = "crc32", serialize = FALSE))))
  expect_identical(lcqc:::.lcqc_crc32(charToRaw("123456789"), use_digest = FALSE), 3421780262)   # (the standard check value 0xCBF43926)
  expect_error(lcqc_db_certificate_export(db, ids), "folder to export to")
})

test_that("next number across New Year in UTC+3; a proposed format; the number list with a lapsed one", {
  skip_if_no_db()
  db <- local_test_db()
  x <- aq_fixture(db, c("C18-0001", "C18-0002"))
  t1 <- as.POSIXct("2026-12-31 20:30:00", tz = "UTC")   # (23:30 in Istanbul)
  t2 <- as.POSIXct("2026-12-31 21:30:00", tz = "UTC")   # (00:30 on 1 January in Istanbul)
  expect_identical(lcqc_db_cert_next_number(db, at = t1)$number, "CC-2026-00001")
  n2 <- lcqc_db_cert_next_number(db, at = t2)
  expect_identical(n2[c("number", "period", "seq", "used")], list(number = "CC-2027-00001", period = "2027", seq = 1L, used = FALSE))
  expect_identical(lcqc_db_cert_next_number(db, "lot_certificate", at = t2)$number, "LC-2027-0001")
  testthat::local_mocked_bindings(.lcqc_cert_now = function() t2, .package = "lcqc")
  q <- lcqc_db_certificate_request(db, "C18-0001")
  expect_identical(q$number, "CC-2027-00001")
  expect_identical(lcqc_db_cert_next_number(db, at = t2)$number, "CC-2027-00002")
  expect_identical(lcqc_db_cert_next_number(db, at = t1)$number, "CC-2026-00001")   # (each year its own counter)
  expect_identical(lcqc_db_cert_next_number(db, format = "Q-{####}", at = t2)$number, "Q-0001")
  e <- expect_error(lcqc_db_cert_next_number(db, format = "Q-{YYYY}"), class = "lcqc_cert_number")
  expect_identical(e$code, "number_format")
  lcqc_db_certificate_withdraw(db, q$request_id, reason = "asked too early")
  q2 <- lcqc_db_certificate_request(db, "C18-0002")
  n <- lcqc_db_cert_numbers(db)
  expect_identical(n$number, c("CC-2027-00002", "CC-2027-00001"))
  expect_identical(n$status, c("reserved", "lapsed"))
  expect_match(n$lapsed_reason[2], "asked too early", fixed = TRUE)
  expect_identical(n$request_status, c("pending", "withdrawn"))
  expect_identical(lcqc_db_cert_numbers(db, status = "lapsed")$number, "CC-2027-00001")
  expect_identical(nrow(lcqc_db_cert_numbers(db, kind = "lot_certificate")), 0L)
})

test_that("replicate statistics preview equals what lcqc_db_group_save() stores; missing injections and refusals", {
  skip_if_no_db()
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L), cert = list(replicates = 3))
  t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
  a <- vapply(1:3, function(k) as.numeric(rec_testmix(db, "C18-0001", method_version = v, shift = (k - 2) * 0.001,
                                                      injected_at = format(t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                                                      saved_at = t0 + k * 600, run_values = list(bp = 150))$analysis_id), 0)
  # two of three: the third is missing (the completeness rule)
  p2 <- lcqc_db_group_preview(db, a[1:2])
  expect_false(p2$ok)
  expect_identical(p2$problems$code, "group_incomplete")
  expect_identical(p2$missing$analysis_id, as.integer(a[3]))
  expect_true(is.data.frame(p2$stats))
  p <- lcqc_db_group_preview(db, rev(a))
  expect_true(p$ok)
  expect_identical(p$analyses$analysis_id, as.integer(a))       # (injection order)
  expect_identical(nrow(aq(db, "SELECT * FROM replicate_group")), 0L)   # (nothing written)
  g <- lcqc_db_group_save(db, a)
  st <- aq(db, "SELECT stats_json, eval_id, auto_verdict FROM replicate_group")
  expect_identical(lcqc:::.lcqc_canonical_json(p$stats), st$stats_json)
  rs <- aq(db, "SELECT spec_id, value, value_printed, pass, problem FROM replicate_spec_result WHERE eval_id = ? ORDER BY spec_id",
           st$eval_id)
  ps <- p$specs[order(p$specs$spec_id), ]
  expect_identical(as.numeric(ps$spec_id), as.numeric(rs$spec_id))
  expect_equal(as.numeric(ps$value), rs$value)
  expect_identical(as.character(ps$value_printed), rs$value_printed)
  expect_identical(as.integer(ps$pass), rs$pass)
  expect_identical(p$auto_verdict, st$auto_verdict)
  expect_true("rsd_rt" %in% p$specs$metric)
  # refusals: already grouped; fewer than two; another column
  p3 <- lcqc_db_group_preview(db, a)
  expect_true("grouped" %in% p3$problems$code)
  expect_identical(lcqc_db_group_preview(db, a[1])$problems$code[1], "group_n")
  b <- rec_testmix(db, "C18-0002", method_version = v, run_values = list(bp = 150))$analysis_id
  p4 <- lcqc_db_group_preview(db, c(a[1], b))
  expect_true("group_column" %in% p4$problems$code)
  expect_null(p4$stats)
})

test_that("live check of a method definition: codes with rows and fields", {
  pk <- data.frame(name = c("uracil", "toluene", "naphthalene", "biphenyl", "uracil 2"),
                   role = c("void", "reference", "analyte", "analyte", "void"),
                   target = c(1, 4, 6, 9, 9.1), pick = c("flag", "flag", "largest", "flag", "flag"))
  ck <- lcqc_method_check(pk)
  expect_identical(ck$code, "void_count")
  expect_identical(ck$row, 5L)
  expect_identical(ck$field, "role")
  pk$role[5] <- "analyte"
  ck <- lcqc_method_check(pk)
  expect_identical(ck$code[ck$table == "peaks"], c("window_overlap", "window_overlap"))
  expect_identical(sort(ck$row), c(4L, 5L))
  expect_true(all(ck$severity == "warning"))
  pk$target[5] <- 11
  expect_identical(nrow(lcqc_method_check(pk)), 0L)
  # a release specification on a peak picked automatically; an exclusive limit off the printed decimals
  sp <- data.frame(metric = c("N_USP", "Tf"), peak = c("naphthalene", "biphenyl"), lower = c(12000, 0.905),
                   lower_incl = c(1L, 0L), upper = c(NA, 1.3), decimals = c(0L, 2L))
  ck <- lcqc_method_check(pk, sp)
  expect_identical(ck$code, "limit_decimals")
  expect_identical(c(ck$table, ck$row, ck$field), c("specs", "2", "lower"))
  sp$lower[2] <- 0.9
  ck <- lcqc_method_check(pk, sp)
  expect_identical(ck$code, "pick_not_flag")
  expect_identical(c(ck$severity, ck$row, ck$field), c("warning", "3", "pick"))
  # an rrt peak without an anchor; an anchor not in the table; a specification of a peak not in the table
  pk2 <- pk
  pk2$id_by <- c("rt", "rt", "rt", "rrt", "rt")
  ck <- lcqc_method_check(pk2)
  expect_identical(ck$code, "anchor_missing")
  expect_identical(ck$row, 4L)
  pk2$anchor <- c(NA, NA, NA, "benzene", NA)
  expect_identical(lcqc_method_check(pk2)$code, "anchor_not_found")
  sp2 <- data.frame(metric = "k", peak = "benzene", lower = 2)
  ck <- lcqc_method_check(pk, sp2)
  expect_identical(ck$code, "peak_unknown")
  # duplicate and missing names; certificate choices: steps and the detection wavelength
  pk3 <- pk
  pk3$name[2] <- "Uracil"
  pk3$name[3] <- NA
  ck <- lcqc_method_check(pk3)
  expect_setequal(ck$code, c("name_missing", "name_duplicate"))
  expect_identical(ck$row[ck$code == "name_duplicate"], 2L)
  expect_identical(ck$row[ck$code == "name_missing"], 3L)
  pk$pick <- "flag"
  ck <- lcqc_method_check(pk, data.frame(metric = "N_USP", peak = "naphthalene", lower = 12000),
                          cert = list(steps = c("baseline", "detect", "integ"), plate_metric = "N_USP"))
  expect_setequal(ck$code, c("steps", "wl_missing"))
  expect_true(all(ck$table == "cert"))
  # every code has a label in EN, RU and TR
  for (l in c("en", "ru", "tr")) {
    lab <- lcqc_labels(l, "method_check")
    expect_true(all(c("void_count", "window_overlap", "pick_not_flag", "limit_decimals", "anchor_missing",
                      "peak_unknown", "steps", "wl_missing", "name_missing", "name_duplicate") %in% names(lab)), info = l)
    expect_identical(names(lcqc_labels(l, "cert_state")), c("issued", "review", "pending", "none", "passed_none"))
  }
})
