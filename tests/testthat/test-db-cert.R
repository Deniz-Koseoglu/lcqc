# Certificate records (Phase 3 WP4, design/phase3_certificates_spec.md 5.3-5.7, 5.9, 7.1, 11): settings and numbering,
# templates and their versions, template files, signatories, the rules of 5.5 with their codes, request, approval,
# reject, withdraw, reissue, void, renditions, the payload and its hash, verification, export, the ship gate (Q4), the
# basis view, trace and search, the Phase 4 hooks, a two-process numbering race and the full database check.
# Drawing is mocked (.lcqc_cert_render): R/cert_pdf.R is tested in test-cert-pdf.R.

orig_render <- lcqc:::.lcqc_cert_render   # (the real dispatcher, before any test mocks it)
cq <- function(db, sql, ...) lcqc_db_read(db, function(con) {
  p <- list(...)
  if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql)
})
.cert_calls <- new.env()
# A stand-in for lcqc_certificate_pdf(): a one-page PDF with the number, revision, language and verification code.
fake_pdf <- function(payload, file, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
  .cert_calls$n <- (.cert_calls$n %||% 0L) + 1L
  .cert_calls$last <- list(payload = payload, lang = lang, chrom = chrom, logo = logo, images = images, preview = preview)
  grDevices::pdf(file, width = 8.27, height = 11.69)
  grid::grid.newpage()
  grid::grid.text(paste(payload$number, "rev", payload$revision, lang, payload$verify_code, payload$tests[[1]]$evaluation$uid))
  grDevices::dev.off()
  invisible(file)
}
local_renderer <- function(fun = fake_pdf, env = parent.frame()) {
  testthat::local_mocked_bindings(.lcqc_cert_render = fun, .package = "lcqc", .env = env)
}
# A registry, the test-mix method (approved, with an approved template made the default, and the signatory
# TESTDOM\qcm), the company time zone UTC+3, and a passing test of each serial.
cert_fixture <- function(db, serials = "C18-0001") {
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_cert_settings(db, list(default_template = fm$template, company_tz = "Europe/Istanbul"), reason = "set up")
  a <- lapply(serials, function(s) rec_testmix(db, s, method_version = fm$version, run_values = list(bp = 150)))
  names(a) <- serials
  list(r = r, fm = fm, a = a)
}
approve_as <- function(db, req, login = "TESTDOM\\qcm") as_login(db, login, function(d) lcqc_db_certificate_approve(d, req))
codes_of <- function(e) e$rules$code[e$rules$state == "refuse"]
check_ok <- function(db) {
  ck <- lcqc_db_check(db, "full")
  bad <- ck$problems[ck$problems$severity == "error", , drop = FALSE]
  expect_identical(nrow(bad), 0L, info = paste(bad$check, bad$object, bad$detail, collapse = "; "))
  invisible(ck)
}
# A one-row table of the certificate of a column.
cert_of <- function(db, serial) lcqc_db_certificates(db, column = serial)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Settings and numbering
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("number formats: tokens, width, yearly restart in the company time zone; invalid formats refused", {
  f <- lcqc:::.lcqc_cert_number_format
  t <- as.POSIXct("2026-12-31 21:30:00", tz = "UTC")
  expect_identical(f("CC-{YYYY}-{#####}", 12, t, "UTC"), list(number = "CC-2026-00012", period = "2026"))
  expect_identical(f("CC-{YYYY}-{#####}", 12, t, "Europe/Istanbul"), list(number = "CC-2027-00012", period = "2027"))
  expect_identical(f("LC{YY}/{####}", 3, t, "UTC"), list(number = "LC26/0003", period = "2026"))
  expect_identical(f("Q-{###}", 1234, t, "UTC"), list(number = "Q-1234", period = ""))
  for (bad in c("CC-{YYYY}", "CC-{#}-{##}", "CC-{MM}-{###}", "CC-{##", "", NA)) {
    e <- expect_error(lcqc:::.lcqc_cert_format_parse(bad, error = TRUE), class = "lcqc_cert_number")
    expect_identical(e$code, "number_format")
  }
})

test_that("certificate settings: defaults (four eyes off, Q2), changes need a reason and are logged", {
  db <- local_test_db()
  s <- lcqc_db_cert_settings(db)
  expect_identical(s$format_column, "CC-{YYYY}-{#####}")
  expect_identical(s$format_lot, "LC-{YYYY}-{####}")
  expect_false(s$four_eyes)
  expect_false(s$require_qualification)
  expect_false(s$forbid_deviation)
  expect_error(lcqc_db_cert_settings(db, list(four_eyes = TRUE)), class = "lcqc_db_reason_needed")
  expect_error(lcqc_db_cert_settings(db, list(company_tz = "Mars/Olympus"), reason = "x"), class = "lcqc_db_rule")
  expect_error(lcqc_db_cert_settings(db, list(format_column = "CC-{MM}"), reason = "x"), class = "lcqc_cert_number")
  expect_error(lcqc_db_cert_settings(db, list(colour = "red"), reason = "x"), "Unknown certificate setting")
  s <- lcqc_db_cert_settings(db, list(four_eyes = TRUE, format_column = "COA-{YY}-{####}"), reason = "QA decision 12")
  expect_true(s$four_eyes)
  expect_identical(s$format_column, "COA-{YY}-{####}")
  ev <- cq(db, "SELECT detail, reason FROM event WHERE entity = 'database' AND action = 'update' ORDER BY event_id DESC LIMIT 1")
  expect_identical(ev$reason, "QA decision 12")
  expect_match(ev$detail, "cert_four_eyes")
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Templates
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("lcqc_template_validate: defaults filled, problems with codes, starting layouts valid with placeholders only", {
  for (st in c("compact", "detailed", "bilingual")) {
    l <- lcqc_template_layout(st)
    v <- lcqc_template_validate(l)
    expect_true(v$ok, info = st)
    expect_true(all(c("header", "specs", "result", "release") %in% vapply(l$blocks, `[[`, "", "type")))
    expect_identical(v$problems$code[v$problems$severity == "warning"], c("placeholder", "qr_no_url"), info = st)
  }
  # the starting layouts shipped as files (inst/templates): readable, placeholders only, no logo
  shipped <- list.files(system.file("templates", package = "lcqc"), pattern = "[.]lcqctemplate$", full.names = TRUE)
  expect_identical(length(shipped), 3L)
  for (f in shipped) {
    x <- lcqc_template_read(f)
    expect_identical(x$layout$company$name$en, "Company name", info = f)
    expect_null(x$logo)
  }
  lot <- lcqc_template_layout("compact", kind = "lot")
  expect_true(lcqc_template_validate(lot)$ok)
  # no company's branding: the placeholders only
  expect_identical(lcqc_template_layout()$company$name$en, "Company name")
  expect_identical(lcqc_template_layout()$company$web, "www.example.com")
  # an empty layout becomes the compact one
  v <- lcqc_template_validate("{}")
  expect_true(v$ok)
  expect_identical(length(v$layout$blocks), length(lcqc_template_layout()$blocks))
  pc <- function(l) { v <- lcqc_template_validate(l); v$problems$code[v$problems$severity == "error"] }
  b <- lcqc_template_layout()$blocks
  expect_identical(pc(list(blocks = c(b, list(list(type = "nonsense"))))), "unknown_block")
  expect_identical(pc(list(blocks = c(b, list(list(type = "lot_stats"))))), "block_kind")
  expect_identical(pc(list(blocks = b[-which(vapply(b, `[[`, "", "type") == "specs")])), "missing_block")
  expect_identical(pc(list(blocks = c(b, list(list(type = "header"))))), "duplicate_block")
  expect_identical(pc(list(page = list(size = "Letter"), blocks = b)), "page_size")
  expect_identical(pc(list(blocks = c(b, list(list(type = "column", fields = c("serial", "sorbent_carbon")))))), "unknown_field")
  expect_identical(pc(list(blocks = c(b, list(list(type = "peaks", columns = c("no", "plates?")))))), "unknown_column")
  expect_identical(pc(list(blocks = c(b, list(list(type = "chromatogram", height_mm = 500))))), "bad_value")
  expect_identical(pc(list(languages = list(allowed = c("en", "de")), blocks = b)), "lang_unknown")
  expect_identical(pc(list(languages = list(allowed = "en", default = "ru"), blocks = b)), "lang_default")
  expect_identical(pc(list(blocks = c(b, list(list(type = "text", text = list(ru = "x")))))), "text_missing_en")
  expect_identical(pc(list(blocks = c(b, list(list(type = "field", label = "x", source = "sorbent.carbon"))))), "field_source")
  expect_identical(pc(list(blocks = c(b, list(list(type = "image"))))), "image_missing")
  expect_identical(pc(list(lookup = list(url = "ftp://x/{serial}"), blocks = b)), "url_scheme")
  expect_identical(pc(list(lookup = list(url = "https://x.org/?a={colour}"), blocks = b)), "url_token")
  v <- lcqc_template_validate(list(foo = 1, blocks = c(b, list(list(type = "text", text = list(en = "only English")),
                                                             list(type = "chromatogram", reference_overlay = TRUE)))))
  expect_true(v$ok)
  expect_true(all(c("unknown_key", "text_missing", "reference_overlay") %in% v$problems$code))
  expect_false(v$layout$blocks[[length(v$layout$blocks)]]$reference_overlay)
  expect_null(v$layout$foo)
  # every block gets an id; ids given are kept
  ids <- vapply(lcqc_template_validate(list(blocks = c(list(list(type = "header", id = "top")), b[-1])))$layout$blocks, `[[`, "", "id")
  expect_identical(ids[1], "top")
  expect_false(anyDuplicated(ids) > 0)
  # every problem code has labels
  expect_true(all(v$problems$code %in% names(lcqc_labels("ru", "template_problem"))))
})

test_that("templates: draft, edit with row_version, approve freezes, edit of an approved version makes a new draft", {
  db <- local_test_db()
  t <- lcqc_db_template_save(db, list(name = "Our column certificate"))
  expect_identical(t$version_no, 1L)
  expect_true(t$created)
  expect_error(lcqc_db_template_save(db, list(name = "our column certificate")), class = "lcqc_db_duplicate")
  l <- lcqc_template_layout()
  l$company$name <- list(en = "Example Columns Ltd")
  l$company$address <- list(en = c("1 Lab Street", "Testville"))
  s <- lcqc_db_template_save(db, list(layout = l, change_note = "our data"), id = t$tversion_id, row_version = t$row_version)
  expect_identical(s$row_version, 2L)
  expect_error(lcqc_db_template_save(db, list(layout = l), id = t$tversion_id, row_version = 1L), class = "lcqc_db_conflict")
  # the placeholders are refused at approval unless confirmed
  t2 <- lcqc_db_template_save(db, list(name = "Placeholder only"))
  e <- expect_db_error(lcqc_db_template_status(db, t2$tversion_id, "approved"), "lcqc_db_rule", "placeholder")
  expect_identical(lcqc_db_template_status(db, t2$tversion_id, "approved", confirm = "placeholder"), t2$tversion_id)
  # a layout with errors cannot be approved
  bad <- l
  bad$blocks <- bad$blocks[-1]
  lcqc_db_template_save(db, list(layout = bad), id = t$tversion_id)
  expect_error(lcqc_db_template_status(db, t$tversion_id, "approved"), class = "lcqc_template_invalid")
  lcqc_db_template_save(db, list(layout = l), id = t$tversion_id)
  lcqc_db_template_status(db, t$tversion_id, "approved")
  # approved = frozen (by trigger too)
  con <- raw_db_con(db$path)
  expect_error(DBI::dbExecute(con, "UPDATE cert_template_version SET layout_json = '{}' WHERE tversion_id = ?",
                              params = list(t$tversion_id)), "identity_frozen")
  DBI::dbDisconnect(con)
  n2 <- lcqc_db_template_save(db, list(layout = l, change_note = "v2"), id = t$tversion_id)
  expect_identical(n2$version_no, 2L)
  expect_db_error(lcqc_db_template_save(db, list(layout = l), id = t$tversion_id), "lcqc_db_rule", "draft_exists")
  lcqc_db_template_status(db, n2$tversion_id, "approved")
  v <- lcqc_db_templates(db)
  v <- v[v$template_id == t$template_id, ]
  expect_identical(v$status, c("retired", "approved"))
  expect_error(lcqc_db_template_status(db, n2$tversion_id, "retired"), class = "lcqc_db_reason_needed")
  ev <- cq(db, "SELECT action, from_status, to_status FROM event WHERE entity = 'cert_template' AND entity_id = ?", t$template_id)
  expect_true(all(c("create", "update", "status") %in% ev$action))
})

test_that("logo and images: PNG and JPEG archived as assets (scaled to 800 px), SVG and PDF refused; export and import", {
  db <- local_test_db()
  png_f <- tempfile(fileext = ".png")
  grDevices::png(png_f, width = 1600, height = 400)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::text(0.5, 0.5, "LOGO", cex = 5)
  grDevices::dev.off()
  jpg_f <- tempfile(fileext = ".jpg")
  grDevices::jpeg(jpg_f, width = 200, height = 100)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  grDevices::dev.off()
  svg_f <- tempfile(fileext = ".svg")
  writeLines('<svg xmlns="http://www.w3.org/2000/svg"></svg>', svg_f)
  pdf_f <- tempfile(fileext = ".png")
  writeLines("%PDF-1.4 not an image", pdf_f)
  e <- expect_db_error(lcqc_db_template_save(db, list(name = "T"), logo = svg_f), "lcqc_db_rule", "image_format")
  expect_identical(e$found, "svg")
  expect_identical(expect_db_error(lcqc_db_template_save(db, list(name = "T"), logo = pdf_f), "lcqc_db_rule", "image_format")$found, "pdf")
  l <- lcqc_template_layout()
  l$blocks <- c(l$blocks, list(list(type = "image", file = jpg_f, width_mm = 20)))
  t <- lcqc_db_template_save(db, list(name = "With logo", layout = l), logo = png_f)
  v <- lcqc_db_templates(db)
  expect_false(is.na(v$logo_sha256))
  a <- cq(db, "SELECT kind, rel_path FROM archive_file WHERE sha256 = ?", v$logo_sha256)
  expect_identical(a$kind, "asset")
  logo <- lcqc_archive_get(db, v$logo_sha256)
  expect_identical(magick::image_info(magick::image_read(logo))$width, 800L)
  lay <- jsonlite::fromJSON(cq(db, "SELECT layout_json FROM cert_template_version")$layout_json, simplifyVector = FALSE)
  img <- lay$blocks[[length(lay$blocks)]]
  expect_identical(img$sha256, lcqc_sha256(path = jpg_f))
  expect_null(img$file)
  # export -> import into another database: the same layout, logo and image
  f <- tempfile(fileext = ".lcqctemplate")
  lcqc_db_template_export(db, t$tversion_id, f)
  x <- lcqc_template_read(f)
  expect_identical(x$name, "With logo")
  expect_identical(x$logo$sha256, v$logo_sha256)
  db2 <- local_test_db(folder = "Other")
  i <- lcqc_db_template_import(db2, f)
  v2 <- lcqc_db_templates(db2)
  expect_identical(v2$name, "With logo")
  expect_identical(v2$logo_sha256, v$logo_sha256)
  expect_identical(cq(db2, "SELECT layout_json FROM cert_template_version")$layout_json,
                   cq(db, "SELECT layout_json FROM cert_template_version")$layout_json)
  expect_error(lcqc_db_template_import(db2, f), class = "lcqc_db_duplicate")
  expect_identical(lcqc_db_template_import(db2, f, name = "Copy")$version_no, 1L)
  # a changed file, a newer format, not a template
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  g <- tempfile(fileext = ".lcqctemplate")
  writeLines(sub("With logo", "With logo!", txt, fixed = TRUE), g, useBytes = TRUE)
  expect_identical(expect_error(lcqc_template_read(g), class = "lcqc_template_file")$code, "checksum")
  writeLines(sub("\"format_version\":1", "\"format_version\":9", txt, fixed = TRUE), g, useBytes = TRUE)
  expect_identical(expect_error(lcqc_template_read(g), class = "lcqc_template_file")$code, "newer")
  writeLines("{\"format\":\"something\"}", g)
  expect_identical(expect_error(lcqc_template_read(g), class = "lcqc_template_file")$code, "format")
  # the starting layouts as files, without a database
  h <- tempfile(fileext = ".lcqctemplate")
  lcqc_template_write(lcqc_template_layout("bilingual"), h, name = "Two languages")
  expect_identical(lcqc_template_read(h)$layout$languages$default, "en+ru")
})

test_that("which template: the method version's, else the product line's, else the default; none -> NULL", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  a <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  expect_null(lcqc_db_template_for(db, "C18-0001"))
  lcqc_db_cert_settings(db, list(default_template = fm$template), reason = "default")
  expect_identical(lcqc_db_template_for(db, "C18-0001")$source, "default")
  lt <- lcqc_db_template_save(db, list(name = "Line template"))
  lcqc_db_template_status(db, lt$tversion_id, "approved", confirm = "placeholder")
  lcqc_db_template_assign(db, "C18 classic", "Line template", reason = "line layout")
  w <- lcqc_db_template_for(db, "C18-0001")
  expect_identical(c(w$source, w$template_name), c("line", "Line template"))
  mt <- lcqc_db_template_save(db, list(name = "Method template"))
  lcqc_db_template_status(db, mt$tversion_id, "approved", confirm = "placeholder")
  v2 <- fake_version_from(db, fm, cert = list(cert_template = mt$template_id))
  expect_identical(lcqc_db_template_for(db, "C18-0001", version = v2)$source, "method_version")
  # a retired template version is not used
  lcqc_db_template_status(db, lt$tversion_id, "retired", reason = "replaced")
  expect_identical(lcqc_db_template_for(db, "C18-0001")$source, "default")
})

test_that("signatories: a reason for every change, the login frozen, retire and list", {
  db <- local_test_db()
  expect_error(lcqc_db_signatory_save(db, "DOM\\anna", "Anna Example"), class = "lcqc_db_reason_needed")
  lcqc_db_signatory_save(db, "DOM\\anna", "Anna Example", title = list(en = "QC Manager", ru = "x", tr = "y"),
                         reason = "new QC manager")
  s <- lcqc_db_signatories(db)
  expect_identical(c(s$login, s$display_name, s$title, s$title_ru), c("DOM\\anna", "Anna Example", "QC Manager", "x"))
  lcqc_db_signatory_save(db, "dom\\ANNA", "Anna B. Example", reason = "name changed")
  expect_identical(lcqc_db_signatories(db)$display_name, "Anna B. Example")
  expect_identical(lcqc_db_signatories(db)$title, "QC Manager")
  lcqc_db_signatory_save(db, "DOM\\anna", status = "retired", reason = "left")
  expect_identical(nrow(lcqc_db_signatories(db)), 0L)
  expect_identical(lcqc_db_signatories(db, NULL)$status, "retired")
  con <- raw_db_con(db$path)
  expect_error(DBI::dbExecute(con, "UPDATE signatory SET login = 'x'"), "identity_frozen")
  DBI::dbDisconnect(con)
  ev <- cq(db, "SELECT action, reason FROM event WHERE entity = 'signatory' ORDER BY event_id")
  expect_identical(ev$action, c("create", "update", "status"))
  expect_identical(ev$reason, c("new QC manager", "name changed", "left"))
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Request and approval
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("request reserves a number per year in the company time zone (stubbed clock across New Year in UTC+3)", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002", "C18-0003"))
  local_mocked_bindings(.lcqc_cert_now = function() as.POSIXct("2026-12-31 21:30:00", tz = "UTC"), .package = "lcqc")
  q1 <- lcqc_db_certificate_request(db, "C18-0001")
  expect_identical(q1$number, "CC-2027-00001")
  expect_identical(q1$langs, "en")
  local_mocked_bindings(.lcqc_cert_now = function() as.POSIXct("2026-12-31 20:30:00", tz = "UTC"), .package = "lcqc")
  expect_identical(lcqc_db_certificate_request(db, "C18-0002", langs = c("en", "ru"))$number, "CC-2026-00001")
  local_mocked_bindings(.lcqc_cert_now = function() as.POSIXct("2027-01-02 08:00:00", tz = "UTC"), .package = "lcqc")
  expect_identical(lcqc_db_certificate_request(db, "C18-0003")$number, "CC-2027-00002")
  n <- cq(db, "SELECT period, seq, number, document_id, lapsed_at FROM cert_number ORDER BY reserved_at, number")
  expect_identical(sort(n$number), c("CC-2026-00001", "CC-2027-00001", "CC-2027-00002"))
  expect_true(all(is.na(n$document_id) & is.na(n$lapsed_at)))
  r <- lcqc_db_certificate_requests(db)
  expect_identical(r$status, rep("pending", 3))
  expect_identical(r$langs[r$serial == "C18-0002"], "en,ru")
  ev <- cq(db, "SELECT action FROM event WHERE entity = 'cert_request' AND entity_id = ? ORDER BY event_id", q1$request_id)
  expect_identical(ev$action, c("reserve", "request"))
  # one pending request per column
  e <- expect_error(lcqc_db_certificate_request(db, "C18-0001"), class = "lcqc_cert_rules")
  expect_identical(e$code, "already_requested")
  expect_identical(nrow(cq(db, "SELECT * FROM cert_number")), 3L)
  # the dry run
  ck <- lcqc_db_certificate_check(db, "C18-0004")
  expect_false(attr(ck, "ok"))
  expect_identical(ck$code[ck$state == "refuse"], "basis_missing")
  expect_true(attr(lcqc_db_certificate_check(db, "C18-0001", langs = "tr"), "ok") == FALSE)
})

test_that("approval issues the certificate: document, certificate, test, renditions, links, number used, events, hash", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001", langs = c("en", "ru", "en+ru"))
  res <- approve_as(db, q$request_id)
  expect_true(res$ok)
  expect_identical(res$number, q$number)
  did <- res$document_id
  d <- cq(db, "SELECT * FROM document WHERE document_id = ?", did)
  expect_identical(c(d$kind, d$number, d$status, d$issued_by), c("column_certificate", q$number, "issued", "TESTDOM\\qcm"))
  ce <- cq(db, "SELECT * FROM certificate WHERE document_id = ?", did)
  expect_identical(ce$payload_sha256, lcqc_sha256(text = ce$payload_json))
  expect_identical(ce$verify_code, lcqc:::.lcqc_cert_verify_code(ce$payload_sha256))
  expect_match(ce$verify_code, "^[0-9A-F]{4}-[0-9A-F]{4}-[0-9A-F]{2}$")
  expect_identical(c(ce$approved_by, ce$approved_name, ce$requested_by), c("TESTDOM\\qcm", "Q. C. Manager", "TESTDOM\\tester"))
  expect_identical(ce$self_approved, 0L)
  expect_identical(ce$approved_at, d$issued_at)
  f <- cq(db, "SELECT lang, sha256 FROM certificate_file WHERE document_id = ? ORDER BY lang", did)
  expect_identical(f$lang, c("en", "en+ru", "ru"))
  expect_true(all(f$sha256 %in% cq(db, "SELECT sha256 FROM archive_file WHERE kind = 'document'")$sha256))
  expect_identical(d$file_sha256, f$sha256[f$lang == "en"])
  tt <- cq(db, "SELECT * FROM certificate_test WHERE document_id = ?", did)
  expect_identical(c(tt$analysis_id, tt$method_version_id), c(x$a[[1]]$analysis_id, x$fm$version))
  expect_identical(cq(db, "SELECT role FROM document_link WHERE document_id = ?", did)$role, "subject")
  expect_equal(cq(db, "SELECT document_id FROM cert_number WHERE number = ?", q$number)$document_id, did)
  rq <- cq(db, "SELECT status, document_id, decided_by FROM cert_request WHERE request_id = ?", q$request_id)
  expect_identical(c(rq$status, rq$decided_by), c("approved", "TESTDOM\\qcm"))
  ev <- cq(db, "SELECT entity, action FROM event ORDER BY event_id DESC LIMIT 2")
  expect_identical(ev$action, c("issue", "approve"))
  # the payload: language-neutral, what the certificate prints
  p <- jsonlite::fromJSON(ce$payload_json, simplifyVector = FALSE)
  expect_identical(c(p$number, p$verdict, p$kind, p$column$serial), c(q$number, "pass", "column_certificate", "C18-0001"))
  expect_identical(p$release$approved_name, "Q. C. Manager")
  expect_identical(p$release$approved_title$en, "QC Manager")
  expect_false(p$release$self_approved)
  expect_identical(p$company_tz, "Europe/Istanbul")
  sp <- p$tests[[1]]$specs
  expect_identical(length(sp), 8L)
  n <- sp[[which(vapply(sp, `[[`, "", "metric") == "N_USP")]]
  expect_identical(c(n$printed, n$severity), c("15000", "release"))
  expect_true(n$pass)
  pk <- p$tests[[1]]$peaks
  expect_identical(vapply(pk, function(z) z$name$en, ""), c("uracil", "toluene", "naphthalene", "biphenyl"))
  nap <- pk[[3]]
  expect_identical(nap$N$printed, "15000")
  expect_identical(nap$k$printed, "5.0")   # the spec's decimals (k >= 4.0)
  expect_identical(nap$Rs$printed, "3.2")
  expect_true(nap$Rs_adjacent_named)
  expect_identical(p$tests[[1]]$t0_marker$en, "uracil")
  expect_identical(p$tests[[1]]$bp$printed, "150")
  expect_identical(p$labels$ru$cert_term$title_column, lcqc_labels("ru", "cert_term")[["title_column"]])
  expect_identical(p$template$name, "Test mix method template")
  # never the hand edits of peaks, never the cause or reason of the evaluation
  expect_false(grepl("Peak_Edits|\"edits?\"|peak_edit", ce$payload_json))
  expect_null(p$tests[[1]]$evaluation$cause)
  expect_null(p$tests[[1]]$evaluation$reason)
  # what the drawing code received: the stored payload plus its code and hash
  lp <- .cert_calls$last$payload
  expect_identical(c(lp$verify_code, lp$payload_sha256), c(ce$verify_code, ce$payload_sha256))
  expect_true(is.na(lp$lookup$url))
  expect_true(is.data.frame(.cert_calls$last$chrom))
  # the record: card, list, detail, file
  card <- lcqc_db_column(db, "C18-0001")
  expect_identical(card$certificates$number, q$number)
  expect_identical(card$requests$status, "approved")
  expect_false(cert_of(db, "C18-0001")$needs_review)
  cd <- lcqc_db_certificate(db, q$number)
  expect_identical(cd$payload$number, q$number)
  expect_identical(nrow(cd$files), 3L)
  pf <- lcqc_db_certificate_file(db, ce$verify_code, lang = "ru")
  expect_identical(lcqc_sha256(path = pf), f$sha256[f$lang == "ru"])
  # documents of the certificate kinds are only made by approval
  expect_db_error(lcqc_db_add_document(db, pf, "column_certificate", column = "C18-0001"), "lcqc_db_rule", "certificate_kind")
  check_ok(db)
})

test_that("reject and withdraw lapse the number with the reason; a failed draw leaves the request pending with its number", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002"))
  q1 <- lcqc_db_certificate_request(db, "C18-0001")
  expect_error(lcqc_db_certificate_reject(db, q1$request_id), class = "lcqc_db_reason_needed")
  # (a signatory rejects; anyone else is refused, review 1 of WP4, doubt 2)
  e <- expect_error(lcqc_db_certificate_reject(db, q1$request_id, reason = "wrong language"), class = "lcqc_cert_approval")
  expect_identical(e$code, "not_signatory")
  as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_reject(d, q1$request_id, reason = "wrong language"))
  n <- cq(db, "SELECT lapsed_at, lapsed_reason, document_id FROM cert_number WHERE number = ?", q1$number)
  expect_false(is.na(n$lapsed_at))
  expect_match(n$lapsed_reason, "rejected: wrong language")
  e <- expect_error(lcqc_db_certificate_withdraw(db, q1$request_id, "x"), class = "lcqc_db_transition")
  q2 <- lcqc_db_certificate_request(db, "C18-0001")
  expect_false(identical(q2$number, q1$number))   # never reused
  # (the requester or a signatory withdraws; someone else is refused)
  e <- expect_error(as_login(db, "TESTDOM\\other", function(d) lcqc_db_certificate_withdraw(d, q2$number, reason = "mine?")),
                    class = "lcqc_cert_approval")
  expect_identical(e$code, "not_own_request")
  lcqc_db_certificate_withdraw(db, q2$number, reason = "asked twice")
  expect_identical(cq(db, "SELECT status FROM cert_request WHERE request_id = ?", q2$request_id)$status, "withdrawn")
  # a draw that fails: nothing written, pending with its number; the approval repeated works
  q3 <- lcqc_db_certificate_request(db, "C18-0002")
  local_renderer(function(...) stop("printer on fire"))
  r <- approve_as(db, q3$request_id)
  expect_false(r$ok)
  expect_identical(r$code, "render_failed")
  expect_match(r$error, "printer on fire")
  expect_identical(cq(db, "SELECT status FROM cert_request WHERE request_id = ?", q3$request_id)$status, "pending")
  expect_identical(nrow(cq(db, "SELECT * FROM certificate")), 0L)
  expect_true(is.na(cq(db, "SELECT document_id FROM cert_number WHERE number = ?", q3$number)$document_id))
  local_renderer()
  expect_true(approve_as(db, q3$number)$ok)
  # the drawing code missing (mocked away): refused with the code renderer_missing
  testthat::local_mocked_bindings(.lcqc_cert_render = orig_render, .lcqc_cert_renderer = function() NULL, .package = "lcqc")
  q4 <- lcqc_db_certificate_reissue(db, q3$number, reason = "template corrected")
  r4 <- approve_as(db, q4$request_id)
  expect_identical(r4$code, "renderer_missing")
  local_renderer()
  # lapse by hand: only a number without a pending request
  q5 <- lcqc_db_certificate_request(db, "C18-0001")
  expect_identical(expect_error(lcqc_db_cert_lapse(db, "column_certificate", q5$number, "x"), class = "lcqc_cert_number")$code,
                   "number_lapse")
  check_ok(db)
})

test_that("every rule of 5.5 is refused with its code", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001"))
  r <- x$r
  fm <- x$fm
  local_renderer()
  ref <- function(...) codes_of(expect_error(lcqc_db_certificate_request(db, ...), class = "lcqc_cert_rules"))
  # not passed (back pressure over 180 bar), incomplete (no back pressure)
  rec_testmix(db, "C18-0002", method_version = fm$version, run_values = list(bp = 200))
  expect_true("not_passed" %in% ref("C18-0002"))
  rec_testmix(db, "C18-0003", method_version = fm$version)
  expect_true("incomplete" %in% ref("C18-0003"))
  # a verdict set by hand: no automatic pass (a version without specifications) or an override (pass -> fail)
  db_rec(db, "C18-0005", verdict = "pass", method_version = r$version)
  expect_true("no_evaluation" %in% ref("C18-0005"))
  a4 <- rec_testmix(db, "C18-0004", method_version = fm$version, run_values = list(bp = 150))
  lcqc_db_set_verdict(db, a4$analysis_id, "fail", reason = "tailing seen on the trace")
  expect_true(all(c("verdict_source", "verdict_not_pass") %in% ref("C18-0004")))
  # an unacknowledged blocking flag (written outside LCQC into the evaluation), then acknowledged in the request
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER evaluation_no_update")
  DBI::dbExecute(con, "UPDATE evaluation SET flags = '[\"ident_mismatch\"]' WHERE eval_id = ?", params = list(x$a[[1]]$eval_id))
  DBI::dbDisconnect(con)
  e <- expect_error(lcqc_db_certificate_request(db, "C18-0001"), class = "lcqc_cert_rules")
  expect_identical(e$code, "unacknowledged")
  expect_identical(unlist(e$params$flags), "ident_mismatch")
  q <- lcqc_db_certificate_request(db, "C18-0001", acks = list(ident_mismatch = "checked against the reference"))
  lcqc_db_certificate_withdraw(db, q$request_id, "test")
  # an invalidated analysis; a later retest decides; a re-processing supersedes
  a1 <- x$a[[1]]$analysis_id
  b2 <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150), retest_of = a1,
                    retest_reason = "injection_error")
  expect_true("newer_test" %in% ref("C18-0001", basis = sprintf("A-%06d", a1)))
  lcqc_db_invalidate(db, a1, reason = "wrong vial")
  expect_true("basis_invalidated" %in% ref("C18-0001", basis = a1))
  rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150), reprocess_of = b2$analysis_id)
  expect_true("basis_reprocessed" %in% ref("C18-0001", basis = b2$analysis_id))
  expect_true("basis_other_column" %in% ref("C18-0002", basis = b2$analysis_id))
  # a scrapped column; a blocked lot needs a reason
  h1 <- rec_testmix(db, "HIL-0001", method_version = fm$version, run_values = list(bp = 150))
  lcqc_db_set_status(db, "column", "HIL-0001", "scrapped", reason = "dropped")
  expect_true("column_status" %in% ref("HIL-0001"))
  rec_testmix(db, "HIL-0002", method_version = fm$version, run_values = list(bp = 150))
  lcqc_db_set_status(db, "lot", "L-B", "blocked", reason = "investigation")
  expect_true("lot_blocked" %in% ref("HIL-0002"))
  q <- lcqc_db_certificate_request(db, "HIL-0002", reason = "investigation closed for this column")
  expect_identical(q$rules$code, "lot_blocked")
  lcqc_db_certificate_withdraw(db, q$request_id, "test")
  lcqc_db_set_status(db, "lot", "L-B", "open", reason = "released")
  # the method: settings that differ need a deviation with a reference and a reason
  s <- fake_settings()
  s$integ$method$selected <- if (identical(s$integ$method$selected, "pd")) "eg" else "pd"
  m <- rec_testmix(db, "HIL-0003", method_version = fm$version, run_values = list(bp = 150), settings = s)
  expect_identical(lcqc_db_get(db, "analysis", m$analysis_id)$method_match, 0L)
  expect_true("method_mismatch" %in% ref("HIL-0003"))
  expect_true("deviation_incomplete" %in% ref("HIL-0003", deviation = list(ref = "DV-0042")))
  # (deviations can be forbidden: a Phase 4 compliance switch)
  lcqc_db_cert_settings(db, list(forbid_deviation = TRUE), reason = "audit")
  ck <- lcqc_db_certificate_check(db, "HIL-0003", deviation = list(ref = "DV-1", reason = "x"))
  expect_true("deviation_forbidden" %in% ck$code[ck$state == "refuse"])
  lcqc_db_cert_settings(db, list(forbid_deviation = FALSE), reason = "audit closed")
  q <- lcqc_db_certificate_request(db, "HIL-0003", deviation = list(ref = "DV-0042", reason = "new column oven"))
  expect_identical(q$rules$code, "method_mismatch")
  lcqc_db_certificate_withdraw(db, q$request_id, "test")
  # an expired test mix (a refusal unless handled as a deviation); instrument qualification only when required
  rec_testmix(db, "C18-0002", method_version = fm$version, run_values = list(bp = 150), test_mix = r$test_mixes[["expired"]],
              reasons = list(test_mix_expired = "last vial"), instrument = "HPLC-1", retest_reason = "other",
              retest_of = cq(db, "SELECT analysis_id FROM analysis a JOIN lc_column c ON c.column_id = a.column_id
                                  WHERE c.serial = 'C18-0002'")$analysis_id[1])
  expect_true("test_mix_expired" %in% ref("C18-0002"))
  ck <- lcqc_db_certificate_check(db, "C18-0002", deviation = list(ref = "DV-7", reason = "mix checked"))
  expect_identical(ck$state[ck$code == "test_mix_expired"], "warn")
  expect_false("instrument_unqualified" %in% ck$code)
  lcqc_db_cert_settings(db, list(require_qualification = TRUE), reason = "OQ policy")
  ck <- lcqc_db_certificate_check(db, "C18-0002", deviation = list(ref = "DV-7", reason = "mix checked"))
  expect_identical(ck$state[ck$code == "instrument_unqualified"], "warn")
  expect_true("instrument_unqualified" %in% ref("C18-0002", deviation = list(ref = "DV-7")))
  lcqc_db_cert_settings(db, list(require_qualification = FALSE), reason = "OQ policy off")
  # languages; no approved template; a lot certificate (1.4.1)
  expect_true("lang_unknown" %in% ref("HIL-0002", langs = "de"))
  nv <- lcqc_db_template_save(db, list(layout = modifyList(lcqc_template_layout(), list(languages = list(allowed = "en")))),
                              id = fm$tversion)
  lcqc_db_template_status(db, nv$tversion_id, "approved", confirm = "placeholder")
  expect_true("lang_not_allowed" %in% ref("HIL-0002", langs = "ru"))
  lcqc_db_template_status(db, nv$tversion_id, "retired", reason = "withdrawn")
  expect_true("no_template" %in% ref("HIL-0002"))
  e <- expect_error(lcqc_db_certificate_request(db, lot = "L-A"), class = "lcqc_cert_rules")
  expect_identical(e$code, "lot_certificate")
  # every refusal code has labels in the three languages
  all_codes <- c("basis_missing", "basis_other_column", "basis_invalidated", "basis_reprocessed", "group_invalid",
                 "basis_changed", "no_evaluation", "verdict_source", "not_passed", "incomplete", "verdict_not_pass",
                 "newer_test", "unacknowledged", "column_status", "lot_blocked", "shipped_reason", "no_method_version",
                 "method_mismatch", "deviation_incomplete", "deviation_forbidden", "test_mix_expired",
                 "instrument_unqualified", "instrument_qualification_expired", "no_template", "template_invalid",
                 "lang_unknown", "lang_not_allowed", "no_langs", "already_issued", "already_requested", "not_issued",
                 "conform_mismatch", "lot_certificate", "not_signatory", "four_eyes", "self_approved", "not_pending",
                 "no_certificate", "certificate_review", "render_failed", "renderer_missing", "lang_exists")
  for (l in c("en", "ru", "tr")) expect_true(all(all_codes %in% names(lcqc_labels(l, "cert_rule"))), info = l)
})

test_that("approval rules: a signatory only; self-approval allowed and recorded (also with a deviation); four eyes on: refused", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002", "C18-0003"))
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001")
  r <- lcqc_db_certificate_approve(db, q$request_id)   # the requester is not a signatory
  expect_identical(r$code, "not_signatory")
  expect_identical(cq(db, "SELECT status FROM cert_request WHERE request_id = ?", q$request_id)$status, "pending")
  lcqc_db_signatory_save(db, "TESTDOM\\tester", "Test User", title = "Analyst", reason = "may approve")
  r <- lcqc_db_certificate_approve(db, q$request_id)
  expect_true(r$ok)
  expect_identical(cq(db, "SELECT self_approved FROM certificate WHERE document_id = ?", r$document_id)$self_approved, 1L)
  # with a deviation, too (Q2)
  s <- fake_settings()
  s$integ$method$selected <- if (identical(s$integ$method$selected, "pd")) "eg" else "pd"
  rec_testmix(db, "C18-0004", method_version = x$fm$version, run_values = list(bp = 150), settings = s)
  qd <- lcqc_db_certificate_request(db, "C18-0004", deviation = list(ref = "DV-0042", reason = "new oven"))
  rd <- lcqc_db_certificate_approve(db, qd$request_id)
  expect_true(rd$ok)
  ce <- cq(db, "SELECT self_approved, deviation_ref, payload_json FROM certificate WHERE document_id = ?", rd$document_id)
  expect_identical(c(ce$self_approved, ce$deviation_ref), c("1", "DV-0042"))
  expect_identical(jsonlite::fromJSON(ce$payload_json)$deviation$ref, "DV-0042")
  # four eyes: the requester (and whoever saved the test) may not approve
  lcqc_db_cert_settings(db, list(four_eyes = TRUE), reason = "audit finding")
  q2 <- lcqc_db_certificate_request(db, "C18-0002")
  expect_identical(lcqc_db_certificate_approve(db, q2$request_id)$code, "four_eyes")
  q3 <- as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_request(d, "C18-0003"))
  expect_identical(approve_as(db, q3$request_id, "TESTDOM\\tester")$code, "four_eyes")   # tester saved the test
  expect_true(approve_as(db, q2$request_id)$ok)
  check_ok(db)
})

test_that("reissue: the same number, revision + 1, the old one superseded; another language without reissue; void keeps the number", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001")
  d0 <- approve_as(db, q$request_id)$document_id
  expect_error(lcqc_db_certificate_reissue(db, q$number), class = "lcqc_db_reason_needed")
  expect_identical(expect_error(lcqc_db_certificate_request(db, "C18-0001"), class = "lcqc_cert_rules")$code, "already_issued")
  r1 <- lcqc_db_certificate_reissue(db, q$number, reason = "storage solvent corrected")
  expect_identical(c(r1$number, as.character(r1$revision)), c(q$number, "1"))
  # rejecting a reissue keeps the number used
  as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_reject(d, r1$request_id, "not needed"))
  n <- cq(db, "SELECT document_id, lapsed_at FROM cert_number WHERE number = ?", q$number)
  expect_equal(n$document_id, d0)
  expect_true(is.na(n$lapsed_at))
  r2 <- lcqc_db_certificate_reissue(db, q$number, reason = "storage solvent corrected")
  expect_identical(r2$revision, 2L)
  a <- approve_as(db, r2$request_id)
  expect_true(a$ok)
  d <- cq(db, "SELECT document_id, revision, status, supersedes_id FROM document WHERE number = ? ORDER BY revision", q$number)
  expect_identical(d$status, c("superseded", "issued"))
  expect_equal(d$supersedes_id[2], d0)
  p <- jsonlite::fromJSON(cq(db, "SELECT payload_json FROM certificate WHERE document_id = ?", a$document_id)$payload_json)
  expect_identical(c(p$supersedes$number, p$supersedes$reason), c(q$number, "storage solvent corrected"))
  # another language: a rendition of the same certificate, no new number, no approval
  n_req <- nrow(cq(db, "SELECT * FROM cert_request"))
  rr <- lcqc_db_certificate_render(db, q$number, "tr")
  expect_equal(rr$document_id, a$document_id)
  expect_identical(nrow(cq(db, "SELECT * FROM cert_request")), n_req)
  expect_identical(cq(db, "SELECT lang FROM certificate_file WHERE document_id = ? ORDER BY lang", a$document_id)$lang, c("en", "tr"))
  expect_identical(.cert_calls$last$payload$verify_code, a$verify_code)
  expect_identical(expect_error(lcqc_db_certificate_render(db, q$number, "tr"), class = "lcqc_cert_rules")$code, "lang_exists")
  expect_identical(expect_error(lcqc_db_certificate_render(db, q$number, "de"), class = "lcqc_cert_rules")$code, "lang_unknown")
  expect_identical(expect_error(lcqc_db_certificate_render(db, d0, "ru"), class = "lcqc_cert_rules")$code, "not_issued")
  # void: the number stays used; a void certificate cannot be voided again
  expect_error(lcqc_db_certificate_void(db, q$number), class = "lcqc_db_reason_needed")
  lcqc_db_certificate_void(db, q$number, reason = "wrong column", customer_notified = "phone, 2027-01-14")
  expect_identical(cq(db, "SELECT status FROM document WHERE document_id = ?", a$document_id)$status, "void")
  expect_error(lcqc_db_certificate_void(db, a$document_id, reason = "again"), class = "lcqc_db_transition")
  ev <- cq(db, "SELECT detail FROM event WHERE entity = 'document' AND action = 'void'")
  expect_match(ev$detail, "phone, 2027-01-14", fixed = TRUE)
  # after a void, a new certificate gets a new number
  q2 <- lcqc_db_certificate_request(db, "C18-0001")
  expect_false(identical(q2$number, q$number))
  check_ok(db)
})

test_that("payload hash and verification code: a clash gives 12 digits; verification by number, code and file", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002"))
  local_renderer()
  expect_identical(lcqc:::.lcqc_cert_verify_code(strrep("ab", 32)), "ABAB-ABAB-AB")
  expect_identical(lcqc:::.lcqc_cert_verify_code(strrep("ab", 32), 12L), "ABAB-ABAB-ABAB")
  q1 <- lcqc_db_certificate_request(db, "C18-0001")
  a1 <- approve_as(db, q1$request_id)
  # a clash of the 10-digit code with an existing certificate: 12 digits
  q2 <- lcqc_db_certificate_request(db, "C18-0002")
  testthat::local_mocked_bindings(.lcqc_cert_verify_code = function(sha, digits = 10L) {
    if (digits == 10L) a1$verify_code else paste(substr(toupper(sha), 1, 4), substr(toupper(sha), 5, 8), substr(toupper(sha), 9, 12), sep = "-")
  }, .package = "lcqc")
  a2 <- approve_as(db, q2$request_id)
  expect_true(a2$ok)
  expect_match(a2$verify_code, "^[0-9A-F]{4}-[0-9A-F]{4}-[0-9A-F]{4}$")
  testthat::local_mocked_bindings(.lcqc_cert_verify_code = function(sha, digits = 10L) {
    h <- toupper(substr(sha, 1, digits))
    if (digits == 12L) paste(substr(h, 1, 4), substr(h, 5, 8), substr(h, 9, 12), sep = "-") else paste(substr(h, 1, 4), substr(h, 5, 8), substr(h, 9, 10), sep = "-")
  }, .package = "lcqc")
  # by number, by code (any case, without dashes), by file
  v <- lcqc_db_certificate_verify(db, q1$number)
  expect_identical(c(v$result, v$status), c("genuine", "issued"))
  v <- lcqc_db_certificate_verify(db, tolower(gsub("-", "", a1$verify_code)))
  expect_identical(c(v$result, v$number), c("genuine", q1$number))
  f <- lcqc_db_certificate_file(db, q1$number)
  v <- lcqc_db_certificate_verify(db, file = f)
  expect_identical(c(v$result, v$lang), c("genuine", "en"))
  expect_match(v$message, "^Genuine")
  # a re-saved copy named like the certificate: not the issued copy
  g <- file.path(withr::local_tempdir(), paste0(q1$number, "_r0_C18-0001_en.pdf"))
  writeBin(c(readBin(f, "raw", file.size(f)), charToRaw("\n% stamped\n")), g)
  v <- lcqc_db_certificate_verify(db, file = g)
  expect_identical(c(v$result, v$number), c("not_issued_copy", q1$number))
  # a foreign file and an unknown number
  h <- tempfile(fileext = ".pdf")
  writeLines("%PDF-1.4 foreign", h)
  expect_identical(lcqc_db_certificate_verify(db, file = h)$result, "unknown")
  expect_identical(lcqc_db_certificate_verify(db, "CC-1999-00001")$result, "unknown")
  # a stored payload changed outside LCQC: altered_record, and the check reports it
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER certificate_no_update")
  DBI::dbExecute(con, "UPDATE certificate SET payload_json = replace(payload_json, '\"pass\"', '\"PASS\"') WHERE document_id = ?",
                 params = list(a1$document_id))
  DBI::dbDisconnect(con)
  expect_identical(lcqc_db_certificate_verify(db, q1$number)$result, "altered_record")
  ck <- lcqc_db_check(db, "full")
  expect_true(any(ck$problems$check == "certificates" & ck$problems$severity == "error"))
})

test_that("export for web upload: names from the pattern, index.csv with every revision and status, no pending request", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002"))
  local_renderer()
  q1 <- lcqc_db_certificate_request(db, "C18-0001", langs = c("en", "ru"))
  approve_as(db, q1$request_id)
  r <- lcqc_db_certificate_reissue(db, q1$number, reason = "typo")
  approve_as(db, r$request_id)
  lcqc_db_certificate_request(db, "C18-0002")
  out <- withr::local_tempdir()
  idx <- lcqc_db_certificate_export(db, cq(db, "SELECT document_id FROM document WHERE kind = 'column_certificate'")$document_id, out)
  expect_identical(idx$status, c("superseded", "superseded", "issued", "issued"))
  expect_identical(idx$language, c("en", "ru", "en", "ru"))
  expect_identical(idx$file, c(NA, NA, sprintf("P-150_C18-0001_%s_r1_%s.pdf", q1$number, c("en", "ru"))))
  expect_true(all(file.exists(file.path(out, idx$file[3:4]))))
  ix <- utils::read.csv(file.path(out, "index.csv"), encoding = "UTF-8", check.names = FALSE)
  expect_identical(names(ix)[1], "serial")
  expect_identical(nrow(ix), 4L)
  idx2 <- lcqc_db_certificate_export(db, q1$number, out, lang = "ru", name = "{serial}-{number}-{lang}.pdf")
  expect_identical(idx2$file, sprintf("C18-0001-%s-ru.pdf", q1$number))   # the issued revision
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The ship gate, the basis view, one-off specifications, groups, the firm rule
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("ship gate (Q4): no certificate, a certificate under review, an overridden fail and no template at all are refused", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  local_renderer()
  a1 <- rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  # no approved template resolves at all (the method's is not assigned anywhere)
  expect_identical(lcqc_db_ship(db, "C18-0001", "O-1")$problem, "no_template")
  # a line with its own template, a line without (the default)
  lcqc_db_template_assign(db, "C18 classic", fm$template)
  expect_identical(lcqc_db_ship(db, "C18-0001", "O-1")$problem, "no_certificate")
  db_rec(db, "HIL-0001", verdict = "pass")
  expect_identical(lcqc_db_ship(db, "HIL-0001", "O-1")$problem, "no_template")
  lcqc_db_cert_settings(db, list(default_template = fm$template), reason = "default")
  expect_identical(lcqc_db_ship(db, "HIL-0001", "O-1")$problem, "no_certificate")
  # certified: ships
  q <- lcqc_db_certificate_request(db, "C18-0001")
  approve_as(db, q$request_id)
  s <- lcqc_db_ship(db, c("C18-0001", "HIL-0001"), "O-1")
  expect_identical(s$ok, c(TRUE, FALSE))
  # an overridden fail can never be certified, so never shipped
  a2 <- rec_testmix(db, "C18-0002", method_version = fm$version, run_values = list(bp = 150))
  lcqc_db_set_verdict(db, a2$analysis_id, "fail", reason = "tailing")
  expect_identical(lcqc_db_ship(db, "C18-0002", "O-2")$problem, "not_passed")
  expect_error(lcqc_db_certificate_request(db, "C18-0002"), class = "lcqc_cert_rules")
  # under review: the basis changed after issue (a retest saved without the relation)
  a3 <- rec_testmix(db, "C18-0003", method_version = fm$version, run_values = list(bp = 150))
  q3 <- lcqc_db_certificate_request(db, "C18-0003")
  approve_as(db, q3$request_id)
  rec_testmix(db, "C18-0003", method_version = fm$version, run_values = list(bp = 150), retest_of = a3$analysis_id,
              retest_reason = "other")
  expect_true(cert_of(db, "C18-0003")$needs_review)
  s <- lcqc_db_ship(db, "C18-0003", "O-3")
  expect_identical(s$problem, "certificate_review")
  # reissued from the retest: ships again
  r3 <- lcqc_db_certificate_reissue(db, q3$number, reason = "retest after equilibration")
  approve_as(db, r3$request_id)
  expect_false(any(cert_of(db, "C18-0003")$needs_review))
  expect_true(lcqc_db_ship(db, "C18-0003", "O-3")$ok)
  # a shipped column re-certified needs a reason (and the payload marks the re-test after return)
  lcqc_db_return(db, "C18-0001", reason = "complaint")
  lcqc_db_certificate_void(db, q$number, reason = "re-certified after return")
  expect_identical(expect_error(lcqc_db_certificate_request(db, "C18-0001"), class = "lcqc_cert_rules")$code, "shipped_reason")
  q1 <- lcqc_db_certificate_request(db, "C18-0001", reason = "returned unopened, no fault found")
  a <- approve_as(db, q1$request_id)
  expect_true(jsonlite::fromJSON(cq(db, "SELECT payload_json FROM certificate WHERE document_id = ?", a$document_id)$payload_json)$retest_after_return)
  expect_true(lcqc_db_ship(db, "C18-0001", "O-9", reason = "replacement")$ok)
  check_ok(db)
})

test_that("basis changed after invalidation and re-processing (v_certificate_basis); invalidation names the certificate", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002"))
  local_renderer()
  for (s in c("C18-0001", "C18-0002")) approve_as(db, lcqc_db_certificate_request(db, s)$request_id)
  inv <- lcqc_db_invalidate(db, x$a[["C18-0001"]]$analysis_id, reason = "wrong vial")
  expect_identical(inv$certificates, cert_of(db, "C18-0001")$number)
  expect_true(cert_of(db, "C18-0001")$needs_review)
  expect_false(lcqc_db_ship(db, "C18-0001", "O-1")$ok)   # (no current test left: not passed)
  rec_testmix(db, "C18-0002", method_version = x$fm$version, run_values = list(bp = 150), reprocess_of = x$a[["C18-0002"]]$analysis_id)
  expect_true(cert_of(db, "C18-0002")$needs_review)
  expect_identical(lcqc_db_ship(db, "C18-0002", "O-1")$problem, "certificate_review")
  ck <- lcqc_db_check(db, "full")
  expect_identical(sum(ck$problems$check == "certificates" & ck$problems$severity == "warning"), 2L)
  # a request made before the basis changed is refused at approval (basis_changed)
  rec_testmix(db, "C18-0003", method_version = x$fm$version, run_values = list(bp = 150))
  q <- lcqc_db_certificate_request(db, "C18-0003")
  a3 <- cq(db, "SELECT analysis_id, eval_id FROM analysis a JOIN lc_column c ON c.column_id = a.column_id WHERE c.serial = 'C18-0003'")
  lcqc_db_amend_run_values(db, a3$analysis_id, list(bp = 151), reason = "read again")
  r <- approve_as(db, q$request_id)
  expect_identical(r$code, "basis_changed")
})

test_that("a one-off specification: certified and shipped; the certificate prints the limits applied and no mark", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  a <- rec_testmix(db, "C18-0002", method_version = x$fm$version, run_values = list(bp = 200))
  expect_identical(a$auto_verdict, "fail")
  d <- lcqc_db_method_definition(db, x$fm$version)$specs
  sp <- d[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl", "upper_incl",
              "decimals", "limit_rule", "rule_b", "severity")]
  sp$upper[sp$metric == "bp"] <- 250
  lcqc_db_spec_one_off(db, a$analysis_id, sp, reason = "customer accepts 250 bar")
  q <- lcqc_db_certificate_request(db, "C18-0002")
  ap <- approve_as(db, q$request_id)
  pj <- cq(db, "SELECT payload_json FROM certificate WHERE document_id = ?", ap$document_id)$payload_json
  p <- jsonlite::fromJSON(pj, simplifyVector = FALSE)
  bp <- Filter(function(s) s$metric == "bp", p$tests[[1]]$specs)[[1]]
  expect_equal(c(bp$upper, bp$limit_upper), c(250, 250))
  expect_identical(bp$printed, "200")
  expect_true(bp$pass)
  expect_false(grepl("one_off|one-off|customer accepts", pj))
  expect_true(lcqc_db_ship(db, "C18-0002", "O-1")$ok)
})

test_that("the firm rule: a pass printed beside a value outside its printed limit is refused (conform_mismatch)", {
  f <- lcqc:::.lcqc_cert_conform_bad
  r <- data.frame(pass = c(1L, 1L, 1L, 1L, 0L, 1L), value = c(11999.6, 1.304, 0.95, 1.30, 1.4, 12000.4),
                  value_printed = c("12000", "1.30", "0.95", "1.30", "1.40", "12000"), decimals = c(0L, 2L, 2L, 2L, 2L, 0L),
                  limit_lower = c(12000, NA, 0.95, NA, NA, 12000), limit_upper = c(NA, 1.30, NA, 1.30, 1.30, NA),
                  lower_incl = c(1L, 1L, 0L, 1L, 1L, 1L), upper_incl = c(1L, 1L, 1L, 0L, 1L, 1L))
  # 1: 11999.6 prints 12000 >= 12000 (conforms as printed); 2: 1.304 prints 1.30 <= 1.30; 3: > 0.95 exclusive with
  # 0.95 printed; 4: < 1.30 exclusive with 1.30 printed; 5: not a pass; 6: fine
  expect_identical(f(r), c(3L, 4L))
  r$value_printed[6] <- "11999"
  expect_identical(f(r), c(3L, 4L, 6L))
  # end to end: a stored result row changed outside LCQC
  db <- local_test_db()
  x <- cert_fixture(db)
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "DROP TRIGGER analysis_spec_result_no_update")
  DBI::dbExecute(con, "UPDATE analysis_spec_result SET value_printed = '190' WHERE eval_id = ? AND spec_id =
                       (SELECT spec_id FROM method_spec WHERE metric = 'bp' AND version_id = ?)",
                 params = list(x$a[[1]]$eval_id, x$fm$version))
  DBI::dbDisconnect(con)
  e <- expect_error(lcqc_db_certificate_request(db, "C18-0001"), class = "lcqc_cert_rules")
  expect_identical(e$code, "conform_mismatch")
})

test_that("a replicate group as the basis: means and %RSD in the payload, the injections linked as replicates", {
  db <- local_test_db()
  r <- db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_cert_settings(db, list(default_template = fm$template), reason = "set up")
  v <- fake_version_from(db, fm, specs = data.frame(metric = "rsd_rt", scope = "replicate", peak = "naphthalene",
                                                    upper = 1.0, decimals = 2L), cert = list(replicates = 3))
  t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
  a <- vapply(1:3, function(k) as.numeric(rec_testmix(db, "C18-0001", method_version = v, shift = (k - 2) * 0.001,
                                                      injected_at = format(t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                                                      saved_at = t0 + k * 600, run_values = list(bp = 150))$analysis_id), 0)
  g <- lcqc_db_group_save(db, a)
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001")
  ap <- approve_as(db, q$request_id)
  expect_true(ap$ok)
  p <- jsonlite::fromJSON(cq(db, "SELECT payload_json FROM certificate WHERE document_id = ?", ap$document_id)$payload_json,
                          simplifyVector = FALSE)
  t1 <- p$tests[[1]]
  expect_identical(t1$group$number, sprintf("G-%06d", g$group_id))
  expect_identical(t1$injections, 3L)
  expect_identical(length(t1$analyses), 3L)
  nap <- t1$peaks[[3]]
  expect_equal(nap$rt$value, 6.0, tolerance = 1e-9)
  expect_false(is.null(nap$rsd_rt))
  expect_identical(t1$test_date, "2026-12-20")
  tt <- cq(db, "SELECT analysis_id, group_id FROM certificate_test WHERE document_id = ?", ap$document_id)
  expect_true(is.na(tt$analysis_id))
  expect_identical(tt$group_id, g$group_id)
  expect_identical(cq(db, "SELECT role FROM document_link WHERE document_id = ?", ap$document_id)$role, rep("replicate", 3))
  # invalidating a member invalidates the group: the certificate needs review
  lcqc_db_invalidate(db, a[2], reason = "air bubble")
  expect_true(cert_of(db, "C18-0001")$needs_review)
  check_ok(db)
})

test_that("trace, search and the batch hook include certificates; Phase 4 hooks are consulted only when set", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001")
  ap <- approve_as(db, q$request_id)
  tr <- lcqc_db_trace(db, serial = "C18-0001")
  expect_identical(tr$certificates$number, q$number)
  expect_identical(tr$requests$status, "approved")
  f <- tempfile(fileext = ".pdf")
  lcqc_trace_report(tr, f, "pdf", "ru")
  expect_gt(file.size(f), 0)
  ftr <- lcqc_db_trace(db, lot = "L-A")
  expect_identical(ftr$certificates$serial, "C18-0001")
  s <- lcqc_db_search(db, q$number)
  expect_identical(s$kind, "certificate")
  expect_identical(s$id, as.numeric(ap$document_id))
  expect_identical(lcqc_db_search(db, ap$verify_code)$kind, "verify_code")
  expect_identical(lcqc_db_search(db, "cc-")$kind, "certificate")
  # Phase 4 hooks: an extra rule refuses only while it is registered
  h <- lcqc:::.lcqc_cert_hooks
  h$rules <- list(function(con, request, basis) lcqc:::.lcqc_cert_rule_rows("signature", "not_signed", "refuse"))
  withr::defer(h$rules <- list())
  ck <- lcqc_db_certificate_check(db, "C18-0002")
  expect_true("not_signed" %in% ck$code)
  h$rules <- list()
  expect_false("not_signed" %in% lcqc_db_certificate_check(db, "C18-0002")$code)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Reviews of WP4 (rules and records)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("the method version a certificate names: a test matches it only with its settings (review 1 of WP4, findings 1 and 6)", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002"))
  local_renderer()
  # a version with other settings: a test evaluated against it does not match it (a deviation is needed)
  s2 <- fake_settings()
  s2$pdet$ampfrac <- 0.123
  v2 <- lcqc_db_method_version_new(db, x$fm$method, s2, change_note = "other settings", copy_from = x$fm$version)
  lcqc_db_method_version_status(db, v2, "approved")
  a1 <- x$a[["C18-0001"]]
  lcqc_db_evaluate(db, a1$analysis_id, version = v2, reason = "judged against version 2")
  ck <- lcqc_db_certificate_check(db, "C18-0001")
  expect_identical(ck$code[ck$state == "refuse"], "method_mismatch")
  dev <- list(ref = "DV-0007", reason = "judged against another version")
  expect_true(attr(lcqc_db_certificate_check(db, "C18-0001", deviation = dev), "ok"))
  q <- lcqc_db_certificate_request(db, "C18-0001", deviation = dev)
  ap <- approve_as(db, q$request_id)
  expect_true(ap$ok)
  p <- jsonlite::fromJSON(cq(db, "SELECT payload_json FROM certificate WHERE document_id = ?", ap$document_id)$payload_json,
                          simplifyVector = FALSE)
  expect_false(p$tests[[1]]$method$match)
  expect_identical(p$tests[[1]]$method$settings_sha256,
                   cq(db, "SELECT settings_sha256 FROM method_version WHERE version_id = ?", v2)$settings_sha256)
  expect_equal(cq(db, "SELECT method_version_id FROM certificate_test WHERE document_id = ?", ap$document_id)$method_version_id, v2)
  # a version with the same settings as the test's own: it matches, no deviation
  v3 <- fake_version_from(db, x$fm)
  lcqc_db_evaluate(db, x$a[["C18-0002"]]$analysis_id, version = v3, reason = "judged against version 3")
  ck <- lcqc_db_certificate_check(db, "C18-0002")
  expect_true(attr(ck, "ok"), info = paste(ck$code[ck$state == "refuse"], collapse = ", "))
  expect_true(lcqc_db_certificate_payload(db, column = "C18-0002")$tests[[1]]$method$match)
  # a test saved by LCQC 1.3.0 (no method version, a pass set by hand): evaluated, completed, then certifiable
  aid <- v1_testmix(db, x$r$columns[["C18-0003"]], verdicts = "pass")
  ev <- lcqc_db_evaluate(db, aid, version = v3, reason = "evaluated for re-shipping")
  expect_identical(c(ev$auto_verdict, ev$verdict_source), c("incomplete", "override"))
  am <- lcqc_db_amend_run_values(db, aid, list(bp = 150), reason = "from the logbook")
  expect_identical(c(am$auto_verdict, am$verdict, am$verdict_source), c("pass", "pass", "auto"))
  ck <- lcqc_db_certificate_check(db, "C18-0003")
  refused <- ck$code[ck$state == "refuse"]
  expect_false(any(c("no_method_version", "verdict_source") %in% refused))
  expect_true("method_mismatch" %in% refused)   # (its settings hash is not the version's)
  ck <- lcqc_db_certificate_check(db, "C18-0003", deviation = list(ref = "DV-0008", reason = "tested before 1.4.0"))
  expect_true(attr(ck, "ok"), info = paste(ck$code[ck$state == "refuse"], collapse = ", "))
})

test_that("a request is approved only under the template version it was made under (review 1 of WP4, finding 2)", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001")
  tv1 <- cq(db, "SELECT tversion_id FROM cert_request WHERE request_id = ?", q$request_id)$tversion_id
  n2 <- lcqc_db_template_save(db, list(layout = lcqc_template_layout("detailed"), change_note = "v2"), id = tv1)
  lcqc_db_template_status(db, n2$tversion_id, "approved", confirm = "placeholder")
  r <- approve_as(db, q$request_id)
  expect_identical(r$code, "template_changed")
  expect_identical(cq(db, "SELECT status FROM cert_request WHERE request_id = ?", q$request_id)$status, "pending")
  expect_identical(nrow(cq(db, "SELECT * FROM certificate")), 0L)
  lcqc_db_certificate_withdraw(db, q$request_id, reason = "template changed")
  q2 <- lcqc_db_certificate_request(db, "C18-0001")
  a2 <- approve_as(db, q2$request_id)
  expect_true(a2$ok)
  ce <- cq(db, "SELECT c.tversion_id, c.payload_json, v.uid FROM certificate c
                JOIN cert_template_version v ON v.tversion_id = c.tversion_id WHERE c.document_id = ?", a2$document_id)
  expect_equal(ce$tversion_id, n2$tversion_id)
  expect_identical(jsonlite::fromJSON(ce$payload_json, simplifyVector = FALSE)$template$version_uid, ce$uid)
  check_ok(db)
})

test_that("the firm rule has one judge; an exclusive limit off the printed decimals is refused (review 1 of WP4, finding 3)", {
  # 150 under '< 150.4' with 0 decimals prints '150' beside '< 150': refused at the request (it was accepted, then
  # never approvable)
  r <- data.frame(pass = 1L, value = 150, value_printed = "150", decimals = 0L, lower = NA_real_, upper = 150.4,
                  lower_incl = 1L, upper_incl = 0L, limit_lower = NA_real_, limit_upper = 150.4, limit_rule = "fixed")
  expect_identical(lcqc:::.lcqc_cert_conform_bad(r), 1L)
  expect_false(lcqc:::.cert_inside_printed(list(printed = "150", value = 150, decimals = 0L, upper = 150.4,
                                                upper_incl = FALSE, rule = "fixed")))
  # the rows of the rules and the payload rows of the drawing code are judged alike
  set.seed(42)
  for (i in 1:60) {
    d <- sample(0:2, 1)
    lim <- round(stats::runif(1, 1, 200), sample(0:3, 1))
    v <- lim + round(stats::rnorm(1, 0, 0.6), 3)
    inc <- sample(0:1, 1)
    up <- stats::runif(1) < 0.5
    pr <- lcqc:::.lcqc_spec_printed(v, d)
    row <- data.frame(pass = 1L, value = v, value_printed = pr, decimals = d, lower = if (up) NA_real_ else lim,
                      upper = if (up) lim else NA_real_, lower_incl = inc, upper_incl = inc, limit_rule = "fixed")
    s <- list(printed = pr, value = v, decimals = d, lower = row$lower, upper = row$upper, lower_incl = inc == 1L,
              upper_incl = inc == 1L, rule = "fixed")
    expect_identical(!length(lcqc:::.lcqc_cert_conform_bad(row)), lcqc:::.cert_inside_printed(s), info = paste(v, lim, d, inc))
  }
  # such a limit cannot be saved (one-off specification and method editor)
  db <- local_test_db()
  x <- cert_fixture(db)
  sp <- lcqc_db_method_definition(db, x$fm$version)$specs
  sp <- sp[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl", "upper_incl",
               "decimals", "limit_rule", "rule_b", "severity")]
  k <- sp$metric == "bp"
  sp$upper[k] <- 150.4
  sp$upper_incl[k] <- 0L
  sp$decimals[k] <- 0L
  e <- expect_error(lcqc_db_spec_one_off(db, x$a[[1]]$analysis_id, sp, reason = "< 150.4 bar today"), class = "lcqc_db_rule")
  expect_match(conditionMessage(e), "exclusive upper limit 150.4", fixed = TRUE)
  sp$upper[k] <- 151
  expect_no_error(lcqc_db_spec_one_off(db, x$a[[1]]$analysis_id, sp, reason = "< 151 bar today"))
  expect_true(attr(lcqc_db_certificate_check(db, "C18-0001"), "ok"))
})

test_that("the approval rules are checked again when the certificate is written (review 1 of WP4, finding 4; doubt 3)", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002", "C18-0003"))
  side_effect <- NULL
  local_renderer(function(payload, file, lang, ...) {
    if (is.function(side_effect)) { f <- side_effect; side_effect <<- NULL; f() }
    fake_pdf(payload, file, lang)
  })
  lcqc_db_signatory_save(db, "TESTDOM\\qa2", "Q. A. Two", title = "QA Lead", reason = "second signatory")
  # the signatory retired while the renditions are drawn
  q1 <- lcqc_db_certificate_request(db, "C18-0001")
  side_effect <- function() lcqc_db_signatory_save(db, "TESTDOM\\qcm", "Q. C. Manager", status = "retired", reason = "left")
  expect_identical(approve_as(db, q1$request_id)$code, "not_signatory")
  expect_identical(cq(db, "SELECT status FROM cert_request WHERE request_id = ?", q1$request_id)$status, "pending")
  expect_identical(nrow(cq(db, "SELECT * FROM certificate")), 0L)
  # the printed name changed while drawing
  side_effect <- function() lcqc_db_signatory_save(db, "TESTDOM\\qa2", "Q. A. Two-Smith", title = "QA Lead", reason = "new name")
  expect_identical(approve_as(db, q1$request_id, "TESTDOM\\qa2")$code, "approval_changed")
  a1 <- approve_as(db, q1$request_id, "TESTDOM\\qa2")
  expect_true(a1$ok)
  expect_identical(cq(db, "SELECT approved_name FROM certificate WHERE document_id = ?", a1$document_id)$approved_name,
                   "Q. A. Two-Smith")
  # four-eyes switched on while a self-approval is drawn
  q2 <- as_login(db, "TESTDOM\\qa2", function(d) lcqc_db_certificate_request(d, "C18-0002"))
  side_effect <- function() lcqc_db_cert_settings(db, list(four_eyes = TRUE), reason = "audit finding")
  expect_identical(approve_as(db, q2$request_id, "TESTDOM\\qa2")$code, "four_eyes")
  expect_identical(nrow(cq(db, "SELECT * FROM certificate WHERE self_approved = 1")), 0L)
  # self-approval: the approver saved the test, though another person asked (four-eyes off)
  lcqc_db_cert_settings(db, list(four_eyes = FALSE), reason = "back to the default")
  lcqc_db_signatory_save(db, "TESTDOM\\tester", "Test User", title = "Analyst", reason = "may approve")
  q3 <- as_login(db, "TESTDOM\\qa2", function(d) lcqc_db_certificate_request(d, "C18-0003"))
  a3 <- approve_as(db, q3$request_id, "TESTDOM\\tester")
  expect_true(a3$ok)
  expect_identical(cq(db, "SELECT self_approved FROM certificate WHERE document_id = ?", a3$document_id)$self_approved, 1L)
  expect_true(approve_as(db, q2$request_id, "TESTDOM\\qcm")$code %in% "not_signatory")
})

test_that("a certificate goes to review when its evaluation is replaced after issue (review 1 of WP4, finding 5)", {
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002"))
  local_renderer()
  for (s in c("C18-0001", "C18-0002")) approve_as(db, lcqc_db_certificate_request(db, s)$request_id)
  issued_of <- function(s) { d <- cert_of(db, s); d[d$status == "issued", , drop = FALSE] }
  expect_false(issued_of("C18-0001")$needs_review)
  lcqc_db_amend_run_values(db, x$a[["C18-0001"]]$analysis_id, list(bp = 175), reason = "gauge read again")
  expect_true(issued_of("C18-0001")$needs_review)
  expect_identical(cq(db, "SELECT n_evaluations_changed AS n FROM v_certificate_basis WHERE number = ?",
                      issued_of("C18-0001")$number)$n, 1L)
  expect_identical(lcqc_db_ship(db, "C18-0001", "O-5")$problem, "certificate_review")
  ck <- lcqc_db_check(db, "full")
  expect_identical(sum(ck$problems$check == "certificates" & ck$problems$severity == "warning"), 1L)
  # reissued from the current evaluation, it ships; the untouched one ships as it is
  r <- lcqc_db_certificate_reissue(db, issued_of("C18-0001")$number, reason = "back pressure corrected")
  expect_true(approve_as(db, r$request_id)$ok)
  expect_false(issued_of("C18-0001")$needs_review)
  expect_true(lcqc_db_ship(db, "C18-0001", "O-5")$ok)
  expect_true(lcqc_db_ship(db, "C18-0002", "O-6")$ok)
})

test_that("rule rows: repeats dropped, rows with other parameters kept (review 1 of WP4, doubt 1)", {
  f <- lcqc:::.lcqc_cert_rule_rows
  rows <- rbind(f("basis", "basis_reprocessed", "refuse", list(list(analysis = "A-000001"))),
                f("basis", "basis_reprocessed", "refuse", list(list(analysis = "A-000002"))),
                f("materials", "test_mix_expired", "refuse", list(list(expires_on = "2020-01-01"))),
                f("materials", "test_mix_expired", "refuse", list(list(expires_on = "2020-01-01"))))
  u <- lcqc:::.lcqc_cert_rows_unique(rows)
  expect_identical(nrow(u), 3L)
  expect_identical(vapply(u$params[1:2], function(p) p$analysis, ""), c("A-000001", "A-000002"))
})

test_that("verification tells superseded and void certificates from valid ones (review 1 of WP4, doubt 5)", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  q <- lcqc_db_certificate_request(db, "C18-0001")
  a0 <- approve_as(db, q$request_id)
  f0 <- lcqc_db_certificate_file(db, a0$document_id)
  r1 <- lcqc_db_certificate_reissue(db, q$number, reason = "typo in the storage solvent")
  a1 <- approve_as(db, r1$request_id)
  v <- lcqc_db_certificate_verify(db, q$number)
  expect_identical(v$result, c("superseded", "genuine"))
  expect_match(v$message[1], "^Superseded")
  expect_identical(lcqc_db_certificate_verify(db, a0$verify_code)$result, "superseded")
  expect_identical(lcqc_db_certificate_verify(db, file = f0)$result, "superseded")
  lcqc_db_certificate_void(db, q$number, reason = "wrong column")
  v <- lcqc_db_certificate_verify(db, a1$verify_code)
  expect_identical(v$result, "void")
  expect_match(v$message, "^Void")
  for (l in c("en", "ru", "tr")) expect_true(all(c("void", "superseded") %in% names(lcqc_labels(l, "cert_verify"))))
})

test_that("column and lot certificates never share a number (review 1 of WP4, doubt 6)", {
  db <- local_test_db()
  x <- cert_fixture(db)
  e <- expect_error(lcqc_db_cert_settings(db, list(format_lot = "cc-{YYYY}-{#####}"), reason = "x"), class = "lcqc_cert_number")
  expect_identical(e$code, "number_formats_same")
  # a number taken by the other kind is never given again
  nx <- lcqc:::.lcqc_cert_number_format("CC-{YYYY}-{#####}", 1L, lcqc:::.lcqc_cert_now(), "Europe/Istanbul")
  lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO cert_number (kind, period, seq, number, reserved_at, reserved_by) VALUES
                         ('lot_certificate', ?, 1, ?, ?, ?)", params = list(nx$period, nx$number, ctx$at, ctx$login))
  })
  e <- expect_error(lcqc_db_certificate_request(db, "C18-0001"), class = "lcqc_cert_number")
  expect_identical(e$code, "number_used")
})

test_that("a lookup URL too long for the QR code is refused at the request (review 2 of WP4, finding 2)", {
  db <- local_test_db()
  x <- cert_fixture(db)
  l <- lcqc_template_layout("compact")
  l$lookup$url <- paste0("https://verify.example.com/", strrep("a", 170), "?sn={serial}&code={verify}")
  expect_true("url_long" %in% lcqc_template_validate(l)$problems$code)
  n2 <- lcqc_db_template_save(db, list(layout = l, change_note = "long URL"), id = x$fm$tversion)
  lcqc_db_template_status(db, n2$tversion_id, "approved", confirm = "placeholder")
  ck <- lcqc_db_certificate_check(db, "C18-0001")
  expect_identical(ck$code[ck$state == "refuse"], "lookup_too_long")
  expect_gt(ck$params[[which(ck$code == "lookup_too_long")]]$bytes, 213)
  l$lookup$url <- "https://verify.example.com/c?sn={serial}&code={verify}"
  n3 <- lcqc_db_template_save(db, list(layout = l, change_note = "short URL"), id = n2$tversion_id)
  lcqc_db_template_status(db, n3$tversion_id, "approved", confirm = "placeholder")
  expect_true(attr(lcqc_db_certificate_check(db, "C18-0001"), "ok"))
})

test_that("the deep check finds an archived rendition that does not match a fresh drawing (review 1 of WP4, doubt 4)", {
  db <- local_test_db()
  x <- cert_fixture(db)
  local_renderer()
  approve_as(db, lcqc_db_certificate_request(db, "C18-0001")$request_id)
  # (the renditions here are fake_pdf()'s one page: the drawing is stood in for by a one-page dump; the real drawing is
  # checked in test-cert-pdf.R)
  testthat::local_mocked_bindings(.cert_draw = function(payload, lang, ...) {
    data.frame(page = 1L, block = "f", text = c(payload$number, payload$verify_code))
  }, .package = "lcqc")
  ck <- lcqc_db_check(db, "deep")
  expect_false(any(ck$problems$check == "certificates" & ck$problems$severity == "error"),
               info = paste(ck$problems$detail, collapse = "; "))
  testthat::local_mocked_bindings(.cert_draw = function(payload, lang, ...) data.frame(page = 1L, block = "x", text = "x"),
                                  .package = "lcqc")
  ck <- lcqc_db_check(db, "deep")
  expect_true(any(ck$problems$check == "certificates" & ck$problems$severity == "error" &
                    grepl("number and verification code", ck$problems$detail)))
})

test_that("two processes request at once: the same column once (no number consumed), two columns get consecutive numbers", {
  skip_on_cran()
  skip_if(identical(Sys.getenv("LCQC_TEST_NO_CHILDREN"), "true"), "no child R processes wanted")
  skip_if_no_db()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = FALSE)
  if (!file.exists(file.path(root, "DESCRIPTION"))) skip("package sources not available")
  db <- local_test_db()
  x <- cert_fixture(db, c("C18-0001", "C18-0002", "C18-0003", "C18-0004", "C18-0005"))
  work <- withr::local_tempdir()
  child <- function(root, path, work, who, serials) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE, export_all = TRUE))
    db <- lcqc_db_open(path, actor = lcqc_db_actor(login = paste0("TEST\\", who)))
    writeLines("ready", file.path(work, paste0("ready-", who)))
    t0 <- Sys.time()
    while (!file.exists(file.path(work, "go")) && Sys.time() - t0 < 300) Sys.sleep(0.02)
    out <- lapply(serials, function(s) tryCatch(lcqc_db_certificate_request(db, s)$number,
                                                lcqc_cert_rules = function(e) paste0("refused:", e$code)))
    saveRDS(unlist(out), file.path(work, paste0("out-", who, ".rds")))
  }
  pa <- callr::r_bg(child, list(root, db$path, work, "A", c("C18-0001", "C18-0002", "C18-0004")))
  pb <- callr::r_bg(child, list(root, db$path, work, "B", c("C18-0001", "C18-0003", "C18-0005")))
  withr::defer({ if (pa$is_alive()) pa$kill(); if (pb$is_alive()) pb$kill() })
  t0 <- Sys.time()
  while (!all(file.exists(file.path(work, c("ready-A", "ready-B")))) && Sys.time() - t0 < 300 && pa$is_alive() && pb$is_alive()) Sys.sleep(0.1)
  expect_true(all(file.exists(file.path(work, c("ready-A", "ready-B")))))
  writeLines("go", file.path(work, "go"))
  pa$wait(300000)
  pb$wait(300000)
  oa <- readRDS(file.path(work, "out-A.rds"))
  ob <- readRDS(file.path(work, "out-B.rds"))
  got <- c(oa[1], ob[1])
  expect_identical(sum(grepl("^CC-", got)), 1L)
  expect_identical(sum(got == "refused:already_requested"), 1L)
  nums <- sort(c(oa, ob)[grepl("^CC-", c(oa, ob))])
  expect_identical(length(nums), 5L)
  n <- cq(db, "SELECT number, seq FROM cert_number ORDER BY seq")
  expect_identical(n$number, nums)
  expect_identical(n$seq, 1:5)                          # no gap, no duplicate
  expect_identical(nrow(cq(db, "SELECT * FROM cert_request WHERE status = 'pending'")), 5L)
  check_ok(db)
})
