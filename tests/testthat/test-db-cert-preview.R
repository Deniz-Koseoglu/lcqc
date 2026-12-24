# Certificate previews for the app (Phase 3 WP5, unit A2; design/phase3_certificates_spec.md 5.3, 5.6, 6.3, 6.7):
# lcqc_db_certificate_preview() by request, by column, with a draft template and as a page image, never numbered;
# lcqc_cert_payload_file() for an analysis file not yet saved equals the payload of the same file once saved.

# A stand-in for lcqc_certificate_pdf() that keeps what it was given (the dispatcher .lcqc_cert_render is mocked).
.pv <- new.env()
pv_render <- function(payload, file, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
  .pv$last <- list(payload = payload, lang = lang, chrom = chrom, preview = preview)
  grDevices::pdf(file, width = 8.27, height = 11.69)
  grid::grid.newpage()
  grid::grid.text(paste("preview", payload$number, lang))   # (each rendition its own file)
  grDevices::dev.off()
  invisible(file)
}
pv_fixture <- function(db, serials = "C18-0001") {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_cert_settings(db, list(default_template = fm$template, company_tz = "Europe/Istanbul"), reason = "set up")
  a <- lapply(serials, function(s) rec_testmix(db, s, method_version = fm$version, run_values = list(bp = 150)))
  list(r = r, fm = fm, a = a)
}
# The text a payload prints (the drawing code's text dump of the real drawing).
pv_text <- function(p, lang = "en") {
  d <- lcqc:::.cert_draw(p, lang, preview = TRUE, dump = TRUE)
  on.exit(unlink(d$file))
  paste(d$dump$text, collapse = "\n")
}

test_that("preview by request and by column: watermarked, never numbered, no verification code in the text", {
  skip_if_no_db()
  db <- local_test_db()
  x <- pv_fixture(db, c("C18-0001", "C18-0002"))
  testthat::local_mocked_bindings(.lcqc_cert_render = pv_render, .package = "lcqc")
  q <- lcqc_db_certificate_request(db, "C18-0001", langs = c("en", "ru"))
  f <- lcqc_db_certificate_preview(db, request = q$request_id)
  expect_true(file.exists(f))
  expect_identical(attr(f, "pages"), 1L)
  expect_true(.pv$last$preview)
  p <- .pv$last$payload
  expect_null(p$number)
  expect_null(p$issued_at)
  expect_true(is.na(p$verify_code))
  expect_null(p$lookup$values$number)
  expect_identical(p$column$serial, "C18-0001")
  expect_identical(.pv$last$lang, "en")
  txt <- pv_text(p)
  expect_false(grepl(q$number, txt, fixed = TRUE))
  expect_false(grepl("CC-20", txt, fixed = TRUE))
  # the request's payload otherwise as lcqc_db_certificate_payload() builds it
  full <- lcqc_db_certificate_payload(db, request = q$request_id)
  expect_identical(full$number, q$number)
  expect_identical(p$tests, full$tests)
  # by column (what a request would issue), in Russian
  f2 <- lcqc_db_certificate_preview(db, column = "C18-0002", lang = "ru")
  expect_identical(.pv$last$payload$column$serial, "C18-0002")
  expect_identical(attr(f2, "lang"), "ru")
  expect_identical(.pv$last$payload$tests, lcqc_db_certificate_payload(db, column = "C18-0002")$tests)
  # a stored certificate's payload given as JSON is drawn without its number and code
  res <- as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_approve(d, q$request_id))
  expect_true(res$ok, info = paste(res$code, res$error))
  pj <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT payload_json FROM certificate")$payload_json)
  lcqc_db_certificate_preview(db, payload = pj)
  expect_null(.pv$last$payload$number)
  expect_false(grepl(res$verify_code, pv_text(.pv$last$payload), fixed = TRUE))
  # nothing to preview
  expect_error(lcqc_db_certificate_preview(db), "request, a column or a payload")
  expect_error(lcqc_db_certificate_preview(db, column = "C18-0003"), class = "lcqc_cert_rules")
})

test_that("preview with another template: a layout, a draft template version; png with the block boxes", {
  skip_if_no_db()
  db <- local_test_db()
  x <- pv_fixture(db)
  testthat::local_mocked_bindings(.lcqc_cert_render = pv_render, .package = "lcqc")
  lay <- lcqc_template_layout("detailed")
  lcqc_db_certificate_preview(db, column = "C18-0001", template = lay)
  expect_identical(.pv$last$payload$template$layout, lcqc:::.lcqc_cert_layout(lay, kind = "column")$layout)
  expect_identical(.pv$last$payload$labels, lcqc:::.lcqc_cert_payload_labels(.pv$last$payload$template$layout))
  # a draft version of the database
  t <- lcqc_db_template_save(db, list(name = "Draft certificate"))
  s <- lcqc_db_template_save(db, list(layout = lcqc_template_layout("bilingual"), change_note = "draft"), id = t$tversion_id,
                             row_version = t$row_version)
  lcqc_db_certificate_preview(db, column = "C18-0001", template = t$tversion_id)
  pt <- .pv$last$payload$template
  tv <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT uid, status, layout_json FROM cert_template_version
                                                              WHERE tversion_id = ?", params = list(t$tversion_id)))
  expect_identical(tv$status, "draft")
  expect_identical(pt$version_uid, tv$uid)
  expect_identical(pt$name, "Draft certificate")
  expect_identical(pt$layout, lcqc:::.lcqc_cert_layout(tv$layout_json, kind = "column")$layout)
  # one page as an image, through the real drawing code
  png <- lcqc_db_certificate_preview(db, column = "C18-0001", as = "png", dpi = 30)
  on.exit(unlink(png), add = TRUE)
  expect_true(file.exists(png))
  expect_gte(attr(png, "pages"), 1L)
  b <- attr(png, "boxes")
  expect_true(all(c("id", "x_mm", "y_mm", "w_mm", "h_mm") %in% names(b)))
  expect_gt(nrow(b), 3L)
  expect_identical(attr(png, "page"), 1L)
})

test_that("payload of an unsaved file equals the saved payload's test once the same file is recorded", {
  skip_if_no_db()
  db <- local_test_db()
  x <- pv_fixture(db, "C18-0002")
  f <- fake_lcqc()
  sm <- lcqc:::.lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary()
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  p0 <- lcqc_cert_payload_file(db, f, "C18-0001", run_values = list(bp = 150), summary = sm,
                               method_version = x$fm$version)
  expect_true(p0$sample)
  expect_true(p0$preview_unsaved)
  expect_null(p0$number)
  expect_identical(p0$column$serial, "C18-0001")
  expect_identical(attr(p0, "evaluation")$auto_verdict, "pass")
  expect_identical(p0$tests[[1]]$analyses[[1]]$file_sha256, lcqc_sha256(path = f))
  lcqc_db_record(db, f, column = "C18-0001", summary = sm, method_version = x$fm$version, run_values = list(bp = 150))
  p1 <- lcqc_db_certificate_payload(db, column = "C18-0001")
  t0 <- p0$tests[[1]]
  t1 <- p1$tests[[1]]
  for (k in c("method", "metrics", "t0_marker", "peaks", "specs", "bp", "conditions", "injections", "test_date")) {
    expect_identical(t0[[k]], t1[[k]], info = k)
  }
  expect_identical(t0$evaluation$results_sha256, t1$evaluation$results_sha256)
  for (k in c("column", "template", "labels", "verdict", "lookup", "fields", "company_tz")) {
    expect_identical(p0[[k]], p1[[k]], info = k)
  }
  # a specification changed in the dialog is previewed against the changed set
  sp <- lcqc_db_method_definition(db, x$fm$version)$specs
  sp$lower[sp$metric == "N_USP"] <- 20000
  p2 <- lcqc_cert_payload_file(db, f, "C18-0001", run_values = list(bp = 150), summary = sm, method_version = x$fm$version,
                               specs = sp[, c("uid", "lower")])
  n2 <- Filter(function(s) identical(s$metric, "N_USP"), p2$tests[[1]]$specs)[[1]]
  expect_identical(n2$lower, 20000)
  expect_false(n2$pass)
  expect_identical(p2$verdict, "fail")
  expect_identical(attr(p2, "evaluation")$spec_source, "one_off")
  # previewed with the file's own chromatogram; without one, the "no chromatogram" box, never the sample trace
  testthat::local_mocked_bindings(.lcqc_cert_render = pv_render, .package = "lcqc")
  expect_gt(nrow(attr(p0, "chrom")), 100L)
  lcqc_db_certificate_preview(db, payload = p0)
  expect_identical(.pv$last$chrom, attr(p0, "chrom"))
  attr(p0, "chrom") <- NULL
  lcqc_db_certificate_preview(db, payload = p0)
  expect_identical(nrow(.pv$last$chrom), 0L)
  # refused without a method version with specifications, or without a template
  expect_error(lcqc_cert_payload_file(db, f, "C18-0001", summary = sm), class = "lcqc_cert_rules")
  lcqc_db_cert_settings(db, list(default_template = NA), reason = "none")
  e <- expect_error(lcqc_cert_payload_file(db, f, "C18-0001", summary = sm, method_version = x$fm$version),
                    class = "lcqc_cert_rules")
  expect_identical(e$code, "no_template")
})
