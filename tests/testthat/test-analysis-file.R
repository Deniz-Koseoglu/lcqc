#R/analysis_file.R: the .lcqc format layer, moved out of inst/shiny-app/utils/session_state.R (same bytes). The app's
#upgrades of old files stay in the app (test-session-state.R).

#The functions as the app had them before the move (reference for the byte-identity test).
old_md5_raw <- function(x) {
  tmp <- tempfile()
  on.exit(unlink(tmp))
  writeBin(x, tmp)
  unname(tools::md5sum(tmp))
}
old_write <- function(snapshot, file) {
  payload <- serialize(snapshot$content, connection = NULL, xdr = TRUE)
  obj <- list(header = snapshot$header, payload = payload, md5 = old_md5_raw(payload))
  saveRDS(obj, file, compress = "xz")
  invisible(file)
}
old_read_core <- function(file) {
  obj <- tryCatch(readRDS(file), error = function(e) NULL)
  if (!is.list(obj) || !identical(obj$header$format, "lcqc-analysis") || !is.raw(obj$payload))
    stop("This is not an LCQC analysis file.", call. = FALSE)
  if (!identical(old_md5_raw(obj$payload), obj$md5))
    stop("The analysis file is damaged (its checksum does not match).", call. = FALSE)
  if (isTRUE(obj$header$format_version > 1L))
    stop("This analysis was saved by a later version of LCQC. Update LCQC to open it.", call. = FALSE)
  content <- unserialize(obj$payload)
  if (!is.list(content) || !is.list(content$state)) stop("The analysis file holds no analysis.", call. = FALSE)
  list(header = obj$header, content = content)
}

test_snapshot <- function() {
  list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.3.0", r_version = R.version.string,
                     saved_at = "2026-12-20T10:41:00+0300", saved_by = "tester", computer = "PC1",
                     files = list(list(name = "run 1.txt", md5 = "0123456789abcdef0123456789abcdef"))),
       content = list(settings = list(bline = list(method = list(selected = "als"))),
                      inputs = list(`baseline-als_lambda` = 1e5, `rep-tpars_oper` = "A. Analyst \u0130\u015f"),
                      state = list(`baseline.data` = data.frame(Time = 1:3, Corrected_Signal = c(0.1, 2, 0.3))),
                      sync = list(baseline = list(completed = TRUE)), main_tab = "pdet"))
}

test_that("lcqc_analysis_file_write writes the same bytes as the app's former writer, and so does the app wrapper", {
  snap <- test_snapshot()
  f_old <- withr::local_tempfile(fileext = ".lcqc")
  f_new <- withr::local_tempfile(fileext = ".lcqc")
  old_write(snap, f_old)
  expect_identical(lcqc_analysis_file_write(snap, f_new), f_new)
  expect_identical(readBin(f_new, "raw", 1e6), readBin(f_old, "raw", 1e6))
  expect_identical(.lcqc_md5_raw(as.raw(0:255)), old_md5_raw(as.raw(0:255)))
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- new.env()
  source(file.path(shiny_app_dir, "utils/session_state.R"), local = env)
  f_app <- withr::local_tempfile(fileext = ".lcqc")
  env$lcqc_analysis_write(snap, f_app)
  expect_identical(readBin(f_app, "raw", 1e6), readBin(f_old, "raw", 1e6))
  #the app's reader = package reader + its upgrades (detection mode filled in)
  back <- env$lcqc_analysis_read(f_app)
  expect_identical(back$content$state, snap$content$state)
  expect_identical(back$content$inputs[["peak_detect-pdet_mode"]], "manual")
})

test_that("lcqc_analysis_file_read returns header and content as saved, without the app's upgrades", {
  snap <- test_snapshot()
  snap$header$lcqc_version <- "1.1.0"
  f <- withr::local_tempfile(fileext = ".lcqc")
  lcqc_analysis_file_write(snap, f)
  a <- lcqc_analysis_file_read(f)
  expect_identical(a$header, snap$header)
  expect_identical(a$content, snap$content)
  expect_null(a$header$results_outdated)                         #no upgrade applied here
  expect_null(a$content$inputs[["peak_detect-pdet_mode"]])
})

test_that("header$registry and content$results_bundle round trip; an older reader ignores both", {
  snap <- test_snapshot()
  snap$header$registry <- list(db_uid = strrep("a", 32), analysis_uid = strrep("b", 32), serial = "C18-2026000123",
                               part_number = "50015-150", lot_number = "L2612", method = "RP standard v3",
                               analyst = "A. Analyst", registered_by = "DOM\\user", registered_at = "2026-12-20T07:41:00.000Z")
  snap$content$results_bundle <- list(bundle_version = 1L, peaks = data.frame(peak_no = 1:2, rt = c(1.5, 2.5)))
  f <- withr::local_tempfile(fileext = ".lcqc")
  lcqc_analysis_file_write(snap, f)
  a <- lcqc_analysis_file_read(f)
  expect_identical(a$header$registry, snap$header$registry)
  expect_identical(a$content$results_bundle, snap$content$results_bundle)
  old <- old_read_core(f)
  expect_identical(old$content$state, snap$content$state)
  expect_identical(old$content$settings, snap$content$settings)
  #the header is outside the payload checksum: adding a registry does not change the content's MD5
  plain <- test_snapshot()
  plain$content$results_bundle <- snap$content$results_bundle
  f2 <- withr::local_tempfile(fileext = ".lcqc")
  lcqc_analysis_file_write(plain, f2)
  expect_identical(readRDS(f2)$md5, readRDS(f)$md5)
  expect_identical(.lcqc_analysis_header(f)$registry$serial, "C18-2026000123")
  expect_null(.lcqc_analysis_header(withr::local_tempfile(fileext = ".txt", lines = "x")))
})

test_that("damaged, foreign and later-version files are refused with classed conditions and the app's messages", {
  f <- withr::local_tempfile(fileext = ".lcqc")
  writeLines('{"bline": {}}', f)
  e <- expect_error(lcqc_analysis_file_read(f), class = "lcqc_analysis_not_lcqc")
  expect_identical(conditionMessage(e), "This is not an LCQC analysis file.")
  expect_s3_class(e, "lcqc_error")

  snap <- list(header = list(format = "lcqc-analysis", format_version = 1L), content = list(state = list(a = 1:10)))
  lcqc_analysis_file_write(snap, f)
  obj <- readRDS(f)
  obj$payload[length(obj$payload)] <- as.raw(255L - as.integer(obj$payload[length(obj$payload)]))
  saveRDS(obj, f)
  e <- expect_error(lcqc_analysis_file_read(f), class = "lcqc_analysis_damaged")
  expect_identical(conditionMessage(e), "The analysis file is damaged (its checksum does not match).")

  snap$header$format_version <- 99L
  lcqc_analysis_file_write(snap, f)
  e <- expect_error(lcqc_analysis_file_read(f), class = "lcqc_analysis_newer")
  expect_identical(conditionMessage(e), "This analysis was saved by a later version of LCQC. Update LCQC to open it.")

  lcqc_analysis_file_write(list(header = list(format = "lcqc-analysis", format_version = 1L), content = list(x = 1)), f)
  expect_error(lcqc_analysis_file_read(f), class = "lcqc_analysis_empty")
})

test_that("the example fixtures are complete analyses: 1.3.0 with a results bundle, 1.2.0 without", {
  new <- lcqc_analysis_file_read(db_fixture("example-1.3.0.lcqc"))
  old <- lcqc_analysis_file_read(db_fixture("example-1.2.0.lcqc"))
  expect_identical(new$header$lcqc_version, "1.3.0")
  expect_identical(old$header$lcqc_version, "1.2.0")
  expect_type(new$content$results_bundle, "list")
  expect_null(old$content$results_bundle)
  expect_true(all(c("settings", "inputs", "state", "sync") %in% names(old$content)))
})

#The state layout the frozen reader (lcqc_results_bundle_legacy) relies on must still be what the app writes: each
#source is looked up in the app code. A failure means: the state layout changed, so regenerate the fixtures with
#tests/testthat/fixtures/db/make_example.R and extend lcqc_results_bundle_legacy() if old files are affected.
test_that("the app still writes the state layout that lcqc_results_bundle_legacy() reads", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  code <- paste(unlist(lapply(list.files(file.path(shiny_app_dir, c("server_modules", "utils")), pattern = "\\.R$",
                                          full.names = TRUE), readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  app <- paste(readLines(file.path(shiny_app_dir, "app.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  writes <- c("sync$infile$chromatogram <-", "sync$baseline$corrected_data <-", "sync$peak_detection$outputs <-",
              "sync$peak_detection$excluded_peaks <-", "sync$integration$outputs <-", "sync$symmetry$outputs <-",
              "sync$metrics$tplate_outputs <-", "sync$metrics$res_outputs <-", "sync$metrics$pv_outputs <-",
              "sync$metrics$retf_outputs <-", "sync$metrics$sepf_outputs <-", "sync$metrics$addmets_outputs <-",
              'lcqc_state_register("infile.files"', 'lcqc_state_register("peak_detect.blank"',
              "integ_res", "Corrected_Signal")
  for (w in writes) {
    expect_true(grepl(w, code, fixed = TRUE),
                info = paste0("the state layout changed (", w, "): regenerate the fixture with make_example.R and ",
                              "extend lcqc_results_bundle_legacy() if old files are affected"))
  }
  for (id in c("tplate_len", "tplate_dp", "addmets_id", "addmets_flow", "tpars_temp", "tpars_bp", "tpars_mp")) {
    expect_true(grepl(id, code, fixed = TRUE), info = id)
  }
  expect_true(grepl("performance_metrics_server(\"performance\"", app, fixed = TRUE) ||
                grepl("\"performance\"", app, fixed = TRUE), info = "tab 8 module id")
})

test_that("a batch-made analysis (format 2): the 1.3.0 reader refuses it as later, the app does not open it yet, and the app still writes format 1", {
  run <- lcqc_process(fake_testmix("C-030"), list(), steps = c("detect", "integ"))
  f <- withr::local_tempfile(fileext = ".lcqc")
  lcqc_run_write(run, f)
  #the reader of LCQC 1.3.0, frozen above (Open, "Load only its settings" and the database import all go through it)
  expect_error(old_read_core(f), "This analysis was saved by a later version of LCQC. Update LCQC to open it.", fixed = TRUE)
  expect_identical(lcqc_analysis_file_read(f)$content$kind, "engine")
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- new.env()
  source(file.path(shiny_app_dir, "utils/session_state.R"), local = env)
  expect_identical(env$LCQC_ANALYSIS_FORMAT_VERSION, 1L)
  msg <- "This analysis was made by a batch. It cannot be opened in the app yet."
  expect_error(env$lcqc_analysis_read(f), msg, fixed = TRUE)
  tr <- jsonlite::read_json(file.path(shiny_app_dir, "www", "i18n", "translation.json"))$translation
  hit <- Filter(function(x) identical(x$en, msg), tr)
  expect_length(hit, 1L)
  expect_true(nzchar(hit[[1]]$ru) && nzchar(hit[[1]]$tr))
  #an analysis of the app is written as format 1 and still opens
  snap <- test_snapshot()
  f1 <- withr::local_tempfile(fileext = ".lcqc")
  env$lcqc_analysis_write(snap, f1)
  expect_identical(readRDS(f1)$header$format_version, 1L)
  expect_identical(env$lcqc_analysis_read(f1)$content$state, snap$content$state)
})
