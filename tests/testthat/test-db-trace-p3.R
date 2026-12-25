#Phase 3 parts of the trace (design/phase3_certificates_spec.md 6.10, 7.1; plan gap G13, WP5 unit U-CERT):
#lcqc_db_trace() returns every evaluation with its cause and flag detail, the certificates with who requested and
#approved them, and the requests; the trace report (CSV and PDF tables) lists requests and evaluations.

trace_p3_fixture <- function(db) {
  x <- p3_app_fixture(db, n = 3)
  p3_saved_pass(db, "TM-0001", x$version)
  p3_saved_pass(db, "TM-0002", x$version)
  x
}

test_that("a backward trace lists the evaluations with cause and flag detail, the certificates and every request", {
  db <- local_test_db()
  x <- trace_p3_fixture(db)
  p3_fake_renderer()
  q <- lcqc_db_certificate_request(db, column = "TM-0001")
  ap <- lcqc_db_certificate_approve(db, q$request_id)
  expect_true(ap$ok)
  rq <- lcqc_db_certificate_reissue(db, q$number, reason = "template corrected")
  t <- lcqc_db_trace(db, serial = "TM-0001")
  ev <- t$evaluations
  expect_s3_class(ev, "data.frame")
  expect_identical(nrow(ev), 1L)
  expect_identical(ev$test, t$analyses$a_number)
  expect_identical(ev$cause, "record")
  expect_true(ev$current)
  expect_identical(ev$auto_verdict, "pass")
  expect_identical(ev$spec_source, "version")
  expect_identical(ev$serial, "TM-0001")
  for (k in c("flags", "acks", "flag_detail", "spec_json", "run_values", "evaluated_by", "evaluated_at", "method_name",
              "version_no", "reason", "eval_no")) expect_true(k %in% names(ev), info = k)
  ce <- t$certificates
  expect_identical(ce$number, q$number)
  expect_identical(ce$requested_by, db$actor$login)
  expect_identical(ce$approved_by, db$actor$login)
  expect_false(is.na(ce$approved_at))
  expect_true(ce$self_approved)
  expect_identical(t$requests$status, c("approved", "pending"))
  expect_identical(t$requests$revision, c(0L, 1L))
  expect_equal(t$requests$supersedes_id[2], ap$document_id)
  #another column's evaluations are not in this trace; a forward trace of the lot has both
  f <- lcqc_db_trace(db, lot = "L-TM1")
  expect_setequal(f$evaluations$serial, c("TM-0001", "TM-0002"))
  expect_identical(f$requests$number, rep(q$number, 2))
})

test_that("evaluations of a later cause are listed with their reason; a one-off specification is marked", {
  db <- local_test_db()
  x <- trace_p3_fixture(db)
  a <- lcqc_db_trace(db, serial = "TM-0002")$analyses$a_number
  d <- lcqc_db_method_definition(db, x$version)$specs
  sp <- d[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl", "upper_incl",
              "decimals", "limit_rule", "rule_b", "severity")]
  sp$upper[sp$metric == "bp"] <- 250
  lcqc_db_spec_one_off(db, a, sp, reason = "customer accepts 250 bar")
  t <- lcqc_db_trace(db, serial = "TM-0002")
  ev <- t$evaluations
  expect_identical(ev$cause, c("record", "one_off"))
  expect_identical(ev$spec_source, c("version", "one_off"))
  expect_false(is.na(ev$spec_json[2]))
  expect_identical(ev$reason[2], "customer accepts 250 bar")
  expect_identical(ev$current, c(FALSE, TRUE))
  expect_identical(ev$eval_no, c(1L, 2L))
  s <- lcqc:::.lcqc_trace_tables(t, lcqc:::.lcqc_trace_labels("en"))
  expect_match(s$evaluations$body[2, 5], "one-off specification", fixed = TRUE)
  expect_identical(unname(s$evaluations$body[2, 10]), "customer accepts 250 bar")
  expect_match(s$evaluations$body[2, 4], "(current)", fixed = TRUE)
})

test_that("the trace report prints requests and evaluations: CSV sections, PDF tables in EN/RU/TR", {
  db <- local_test_db()
  x <- trace_p3_fixture(db)
  p3_fake_renderer()
  q <- lcqc_db_certificate_request(db, column = "TM-0001")
  lcqc_db_certificate_approve(db, q$request_id)
  lcqc_db_certificate_request(db, column = "TM-0002")
  t <- lcqc_db_trace(db, lot = "L-TM1")
  csv <- tempfile(fileext = ".csv")
  lcqc_trace_report(t, csv, format = "csv")
  d <- utils::read.csv(csv, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  expect_true(all(c("evaluations", "requests", "certificates") %in% d$section))
  expect_identical(sum(d$section == "evaluations"), 2L)
  expect_identical(sum(d$section == "requests"), 2L)
  for (lang in c("en", "ru", "tr")) {
    lab <- lcqc:::.lcqc_trace_labels(lang)
    s <- lcqc:::.lcqc_trace_tables(t, lab)
    expect_true(all(c("evaluations", "requests", "certificates") %in% names(s)), info = lang)
    expect_identical(s$evaluations$title, lab[["evaluations"]])
    expect_identical(s$requests$title, lcqc_labels(lang, "cert_section")[["requests"]])
    expect_identical(nrow(s$evaluations$body), 2L)
    #codes are labelled in the report's language
    expect_true(all(s$evaluations$body[, 4] == lcqc_labels(lang, "eval_cause")[["record"]] |
                      startsWith(s$evaluations$body[, 4], lcqc_labels(lang, "eval_cause")[["record"]])), info = lang)
    expect_true(lcqc_labels(lang, "request_status")[["pending"]] %in% s$requests$body[, 4], info = lang)
    expect_true(lcqc_labels(lang, "auto_verdict")[["pass"]] %in% s$evaluations$body[, 6], info = lang)
    expect_identical(ncol(s$certificates$body), length(s$certificates$head))
    pdf <- tempfile(fileext = ".pdf")
    expect_identical(lcqc_trace_report(t, pdf, lang = lang), pdf)
    expect_gt(file.size(pdf), 1000)
  }
  #a backward trace keeps the order: evaluations after the analyses, requests after the certificates
  b <- lcqc:::.lcqc_trace_tables(lcqc_db_trace(db, serial = "TM-0001"), lcqc:::.lcqc_trace_labels("en"))
  n <- names(b)
  expect_true(match("evaluations", n) == match("analyses", n) + 1L)
  expect_true(match("requests", n) == match("certificates", n) + 1L)
  #superseded and void certificates are marked in the printed status
  lcqc_db_certificate_void(db, q$number, reason = "wrong column")
  v <- lcqc:::.lcqc_trace_tables(lcqc_db_trace(db, serial = "TM-0001"), lcqc:::.lcqc_trace_labels("en"))
  expect_identical(unname(v$certificates$body[1, 4]), "[void]")
})
