# The batch report PDF, WP3 (design/phase3_certificates_spec.md 4.4, 4.5): from a batch run and not saved (a review
# copy) and from a saved batch, in English, Russian and Turkish with the number format of the language; fonts embedded;
# no logo or company details. Uses the synthetic test mixes of helper-p3.R and the batch helpers of test-db-batch.R
# (repeated here, so that this file runs on its own).

br_settings <- function() list(lcqc_version = "1.3.0", pdet = list(rej = list(sn = list(value = 10))))
br_method <- function() {
  sp <- fake_method_specs()
  sp$lower[sp$metric == "N_USP"] <- 9000
  list(version_uid = "MV-REPORT", settings = br_settings(), peaks = fake_method_peaks(), specs = sp,
       cert = list(unassigned_max_pct = 0.5), conditions = list(bp_unit = "bar", wl = "UV 254 nm"),
       replicate_stat = "mean")
}
br_text <- function(f) paste(pdftools::pdf_text(f), collapse = "\n")

test_that("batch report of a batch not saved: en, ru, tr; values in the number format of the language; fonts embedded", {
  skip_if_not_installed("pdftools")
  d <- withr::local_tempdir()
  for (i in 1:3) fake_testmix("x", shift = i / 1000, file = file.path(d, sprintf("p%d.csv", i)))
  fake_testmix("x", shift = 0.10, file = file.path(d, "p4.csv"))
  writeLines(c("a b", "1 2", "3 4", "5 6"), file.path(d, "p5.csv"))   # (the reader refuses it when the batch runs)
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C-001", "C-001", "C-002", "C-003", "C-004"), run_values = rep(150, 5))
  b <- lcqc_batch_run(p, br_method(), wd)
  f <- withr::local_tempfile(fileext = ".pdf")
  expect_identical(lcqc_batch_report(b, f), f)
  txt <- br_text(f)
  expect_match(txt, "Batch report", fixed = TRUE)
  expect_match(txt, "Not saved (review copy)", fixed = TRUE)
  expect_match(txt, "Results per column", fixed = TRUE)
  expect_match(txt, "C-002", fixed = TRUE)
  expect_match(txt, "p5.csv", fixed = TRUE)
  expect_match(txt, "(^|\\s)1\\.[0-9]{2}(\\s|$)")        # (Tf with two decimals)
  expect_match(txt, "Peak missing: uracil", fixed = TRUE)   # (C-003: every peak 10 % late)
  expect_match(txt, "Plates", fixed = TRUE)                 # (the headings of the specifications, wrapped)
  expect_match(txt, "not acknowledged", fixed = TRUE)
  expect_false(grepl("LCQC default", txt, fixed = TRUE)) # (no template, logo or company block)
  fo <- pdftools::pdf_fonts(f)
  expect_true(all(fo$embedded))
  # Russian and Turkish: their words and the decimal comma
  lcqc_batch_report(b, f, lang = "ru")
  ru <- br_text(f)
  expect_match(ru, "Отчёт о пакетной обработке", fixed = TRUE)
  expect_match(ru, "Результаты по колонкам", fixed = TRUE)
  expect_match(ru, "(^|\\s)1,[0-9]{2}(\\s|$)")
  expect_false(grepl("(^|\\s)1\\.[0-9]{2}(\\s|$)", ru))
  lcqc_batch_report(b, f, lang = "tr")
  tr <- br_text(f)
  expect_match(tr, "Toplu iş raporu", fixed = TRUE)
  expect_match(tr, "(^|\\s)1,[0-9]{2}(\\s|$)")
  expect_true(all(pdftools::pdf_fonts(f)$embedded))
  expect_error(lcqc_batch_report(b, f, lang = "de"), "lang")
  expect_error(lcqc_batch_report(list(), f), "batch")
})

test_that("batch report of a saved batch: the batch number, the analyses and groups, the verdicts; filed with the batch", {
  skip_if_not_installed("pdftools")
  db <- local_test_db()
  db_registry_fixture(db)
  fm <- fake_method(db)
  v <- lcqc_db_method_version_new(db, fm$method, br_settings(), change_note = "batch settings", copy_from = fm$version)
  dd <- lcqc_db_method_definition(db, v)
  sp <- dd$specs[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl",
                     "upper_incl", "decimals", "limit_rule", "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  sp$lower[sp$metric == "N_USP"] <- 9000
  lcqc_db_method_definition_save(db, v, specs = sp, row_version = dd$version$row_version)
  lcqc_db_method_version_status(db, v, "approved")
  def <- lcqc_db_method_definition(db, v)
  d <- withr::local_tempdir()
  for (i in 1:3) fake_testmix("x", shift = i / 1000, file = file.path(d, sprintf("q%d.csv", i)))
  wd <- withr::local_tempdir()
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0001", "C18-0002"), run_values = rep(150, 3), db = db, version = v)
  b <- lcqc_batch_run(p, def, wd)
  s <- lcqc_db_batch_save(db, b, langs = "ru")
  x <- lcqc_db_batch(db, s$batch_id)
  f <- withr::local_tempfile(fileext = ".pdf")
  lcqc_batch_report(x, f)
  txt <- br_text(f)
  expect_match(txt, "Batch B-000001", fixed = TRUE)
  expect_match(txt, "G-000001 (A-000001, A-000002)", fixed = TRUE)
  expect_match(txt, "A-000003", fixed = TRUE)
  expect_match(txt, "Test mix method, version 2", fixed = TRUE)
  expect_match(txt, "Pass", fixed = TRUE)
  expect_false(grepl("Not saved", txt, fixed = TRUE))
  # the copy filed with the batch is the language asked for (langs)
  doc <- x$documents[x$documents$document_id == x$run$report_document_id, ]
  filed <- lcqc_archive_get(db, doc$file_sha256)
  expect_match(br_text(filed), "Пакет B-000001", fixed = TRUE)
})

test_that("the filed report says the batch is saved; in Russian and Turkish no heading breaks inside a word and no limit, reason or file name is cut", {
  skip_if_not_installed("pdftools")
  db <- local_test_db()
  db_registry_fixture(db)
  fm <- fake_method(db)
  v <- lcqc_db_method_version_new(db, fm$method, br_settings(), change_note = "batch settings", copy_from = fm$version)
  lcqc_db_method_version_status(db, v, "approved")
  def <- lcqc_db_method_definition(db, v)
  d <- withr::local_tempdir()
  long <- "a_rather_long_injection_file_name_from_the_sequence_table_0001"
  for (i in 1:3) fake_testmix("x", shift = i / 1000, file = file.path(d, sprintf("%s_%d.csv", long, i)))
  p <- lcqc_batch_plan(d, serials = c("C18-0001", "C18-0002", "C18-0003"), run_values = rep(150, 3), db = db, version = v)
  b <- lcqc_batch_run(p, def, withr::local_tempdir())
  reason <- "the vial cap was found loose after the sequence and the sample may have evaporated overnight"
  ack <- "the test-mix method is the agreed method for this product until the product card is updated"
  for (lang in c("ru", "tr")) {
    s <- lcqc_db_batch_save(db, b, langs = lang, decisions = list(list(seq = 3, exclude = TRUE, reason = reason)),
                            acks = list("C18-0001" = list(method_not_linked = ack)),
                            retest_reasons = if (lang == "tr") "equilibration")
    x <- lcqc_db_batch(db, s$batch_id)
    doc <- x$documents[x$documents$document_id == x$run$report_document_id, ]
    txt <- br_text(lcqc_archive_get(db, doc$file_sha256))
    L <- lcqc_labels(lang, c("batch_report", "batch_status"))
    expect_match(txt, L$batch_status[["saved"]], fixed = TRUE)
    expect_false(grepl(L$batch_status[["saving"]], txt, fixed = TRUE))
    expect_false(grepl("...", txt, fixed = TRUE))
    expect_false(grepl("…", txt, fixed = TRUE))
    expect_match(txt, L$batch_report[["row"]], fixed = TRUE)   # (the row heading whole, not a letter per line)
    words <- unlist(strsplit(txt, "[[:space:]]+"))
    for (w in c(unlist(strsplit(reason, " ")), unlist(strsplit(ack, " ")))) expect_true(w %in% words, info = paste(lang, w))
    # the next language: the batch run again into a new folder
    b <- lcqc_batch_run(p, def, withr::local_tempdir())
  }
})
