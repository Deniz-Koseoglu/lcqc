# test-session-state.R
# Complete analyses (*.lcqc): the file format and the restore helpers of
# inst/shiny-app/utils/session_state.R. (The whole round trip through the app,
# from a full analysis to a restored one, is checked in a browser: it needs the
# page to apply the restored inputs.)

session_state_env <- function() {
  env <- new.env()
  source(file.path(shiny_app_dir, "utils/session_state.R"), local = env)
  env
}

test_that("an analysis file is written and read back unchanged", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- session_state_env()
  snap <- list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "9.9.9"),
               content = list(settings = list(bline = list(method = list(selected = "als"))),
                              inputs = list(`baseline-als_lambda` = 1e5, `rep-tpars_oper` = "A. Analyst",
                                            `peak_detect-pdet_mode` = "target", `peak_detect-target_npeaks` = 7L,
                                            `peak_detect-target_by` = "height"),
                              state = list(`baseline.data` = data.frame(Time = 1:3, Corrected_Signal = c(0.1, 2, 0.3))),
                              sync = list(baseline = list(completed = TRUE)), main_tab = "pdet"))
  f <- tempfile(fileext = ".lcqc")
  on.exit(unlink(f))
  env$lcqc_analysis_write(snap, f)
  expect_true(env$lcqc_is_analysis_file(f))
  back <- env$lcqc_analysis_read(f)
  expect_identical(back$content, snap$content)
  expect_identical(back$header$lcqc_version, "9.9.9")
})

test_that("an analysis saved before the detection mode existed is restored in Manual mode (target 5, by area)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- session_state_env()
  f <- tempfile(fileext = ".lcqc")
  on.exit(unlink(f))
  for (v in c("1.2.0", "1.1.1")) {
    snap <- list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = v),
                 content = list(inputs = list(`peak_detect-sens_fd` = 2), state = list(), sync = list()))
    env$lcqc_analysis_write(snap, f)
    inp <- env$lcqc_analysis_read(f)$content$inputs
    expect_identical(inp[["peak_detect-pdet_mode"]], "manual", info = v)
    expect_equal(inp[["peak_detect-target_npeaks"]], 5, info = v)
    expect_identical(inp[["peak_detect-target_by"]], "area", info = v)
    expect_equal(inp[["peak_detect-sens_fd"]], 2, info = v)
    # so the restore sets the mode (whatever the open session had chosen before)
    sent <- character(0)
    env$lcqc_input_restore(list(sendInputMessage = function(id, msg) sent <<- c(sent, id)), inp)
    expect_true("peak_detect-pdet_mode" %in% sent, info = v)
  }
  # a saved mode is kept
  snap$content$inputs[["peak_detect-pdet_mode"]] <- "target"
  snap$content$inputs[["peak_detect-target_npeaks"]] <- 3L
  env$lcqc_analysis_write(snap, f)
  inp <- env$lcqc_analysis_read(f)$content$inputs
  expect_identical(inp[["peak_detect-pdet_mode"]], "target")
  expect_identical(inp[["peak_detect-target_npeaks"]], 3L)
  expect_identical(inp[["peak_detect-target_by"]], "area")
})

test_that("damaged, foreign and later-version files are refused with a message", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- session_state_env()
  f <- tempfile(fileext = ".lcqc")
  on.exit(unlink(f))

  # a method file (JSON) is not an analysis
  writeLines('{"bline": {}}', f)
  expect_false(env$lcqc_is_analysis_file(f))
  expect_error(env$lcqc_analysis_read(f), "not an LCQC analysis file")

  # a changed payload no longer matches its checksum
  snap <- list(header = list(format = "lcqc-analysis", format_version = 1L),
               content = list(state = list(a = 1:10)))
  env$lcqc_analysis_write(snap, f)
  obj <- readRDS(f)
  obj$payload[length(obj$payload)] <- as.raw(255L - as.integer(obj$payload[length(obj$payload)]))
  saveRDS(obj, f)
  expect_error(env$lcqc_analysis_read(f), "damaged")

  # a file of a later format
  snap$header$format_version <- 99L
  env$lcqc_analysis_write(snap, f)
  expect_error(env$lcqc_analysis_read(f), "later version of LCQC")
})

test_that("the chromatogram file is kept with its bytes and staged again", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- session_state_env()
  src <- tempfile(fileext = ".txt")
  on.exit(unlink(src))
  writeBin(as.raw(c(0:255, 10L)), src)
  e <- env$lcqc_file_entry(list(name = "run 1.txt", type = "text/plain", datapath = src), "upload")
  expect_identical(e$md5, unname(tools::md5sum(src)))
  st <- env$lcqc_file_staged(e)
  expect_identical(st$name, "run 1.txt")
  expect_identical(tools::file_ext(st$datapath), "txt")
  expect_identical(readBin(st$datapath, "raw", 1000), readBin(src, "raw", 1000))
  expect_null(env$lcqc_file_entry(NULL, "upload"))
})

test_that("buttons, uploads, dialogs and table state are not saved as inputs", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- session_state_env()
  btn <- structure(2L, class = c("integer", "shinyActionButtonValue"))
  expect_false(env$lcqc_input_saved("peak_detect-apply_peak_detection", btn))
  expect_false(env$lcqc_input_saved("infile-file1", data.frame(name = "a")))
  expect_false(env$lcqc_input_saved("settings-export_filename", "x.json"))
  expect_false(env$lcqc_input_saved("selected_language", "en"))
  expect_false(env$lcqc_input_saved("symmetry-asym_results_table_rows_selected", 1L))
  expect_false(env$lcqc_input_saved("symmetry-asym_results_table_state", "x"))
  expect_true(env$lcqc_input_saved("baseline-als_lambda", 1e5))
  expect_true(env$lcqc_input_saved("rep-tpars_oper", "A. Analyst"))
  expect_true(env$lcqc_input_saved("peak_detect-rej_sn", NA_real_))
  # the detection mode and the target number of peaks are kept with an analysis
  expect_true(env$lcqc_input_saved("peak_detect-pdet_mode", "target"))
  expect_true(env$lcqc_input_saved("peak_detect-target_npeaks", 5L))
  expect_true(env$lcqc_input_saved("peak_detect-target_by", "height"))
})

test_that("a restored result takes the place of the calculation until the next click", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shiny")
  env <- session_state_env()
  runs <- 0L
  mod <- function(id) shiny::moduleServer(id, function(input, output, session) {
    rst <- env$lcqc_event_restore("t.result", function() input$go, session = session)
    res <- shiny::eventReactive(rst$event(), {
      if (rst$hit()) return(rst$value())
      runs <<- runs + 1L
      paste("calculated", input$go)
    })
    rst$register(res)
    output$res <- shiny::renderText(res())
  })
  shiny::testServer(mod, {
    reg <- session$userData$lcqc_state
    expect_null(reg[["t.result"]]$get())          # nothing calculated yet
    session$setInputs(go = 1)
    expect_identical(res(), "calculated 1")
    expect_identical(reg[["t.result"]]$get(), "calculated 1")
    reg[["t.result"]]$set("restored")             # an analysis is opened
    session$flushReact()
    expect_identical(res(), "restored")
    expect_identical(runs, 1L)                     # not calculated again
    session$setInputs(go = 2)                       # the next click calculates
    expect_identical(res(), "calculated 2")
    expect_identical(runs, 2L)
  })
})

test_that("tab 8: the peak-to-valley results, the relative retention and their inputs are kept by an analysis and restored", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "ggplot2")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(ggplot2) }))
  env <- session_state_env()
  # the new inputs of tab 8 are saved with an analysis
  for (id in c("performance-pv_peaks1_manual", "performance-pv_peaks2_manual", "performance-retf_ref"))
    expect_true(env$lcqc_input_saved(id, "3"), info = id)
  expect_true(env$lcqc_input_saved("performance-auto_crit_width_pv", TRUE))
  expect_true(env$lcqc_input_saved("performance-pv_crit_w", 5))
  # the tab 8 module with the app's utilities (their source() lines left out)
  e <- new.env(parent = globalenv())
  for (f in c("server_modules/tab8_performance_metrics_server.R", "utils/lcqc_adapter.R", "utils/messages.R", "utils/helper.R",
              "utils/session_state.R", "utils/info_translator.R", "utils/tag_utils.R", "utils/range_badges.R", "utils/peak_picker_modal.R",
              "utils/peak_indices_badge.R", "utils/empty_state.R", "utils/input_help.R", "utils/help_buttons.R")) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$showNotification <- function(...) invisible("id")
  q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
  g <- function(t, tr, s, H) H * exp(-(t - tr)^2 / (2 * s^2))
  set.seed(3); tt <- seq(0, 10, 0.004)
  df <- data.frame(Time = tt, Signal = g(tt, 1, .04, 60) + g(tt, 4, .06, 100) + g(tt, 7, .08, 200) + g(tt, 7.3, .04, 15) + rnorm(length(tt), 0, .003))
  det <- q(lcqc::chrom_detect(df, plotset = "none"))
  skip_if(nrow(det$results$Peak_Extents) != 4, "unexpected peaks")
  args <- function() {
    rv <- shiny::reactiveValues
    list(sync = rv(infile = rv(completed = TRUE), peak_detection = rv(outputs = NULL, completed = FALSE, excluded_peaks = integer(0)),
                   integration = rv(outputs = NULL, completed = FALSE), deconvolution = rv(completed = FALSE),
                   symmetry = rv(completed = FALSE), metrics = rv(completed = FALSE)),
         config = jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json")), i18n = list(t = function(x, ...) x))
  }
  a1 <- args(); saved <- NULL
  q(shiny::testServer(e$performance_metrics_server, args = a1, {
    session$setInputs(auto_crit_width_pv = TRUE, retf_t0_mode = "peak", retf_t0_peak_index = 1, auto_crit_width_retf = TRUE)
    a1$sync$peak_detection$outputs <- det; session$flushReact()
    session$setInputs(pv_peaks1_manual = "3", pv_peaks2_manual = "4", apply_pv = 1)
    session$setInputs(retf_peaks_manual = "2,3,4", retf_ref = "3", apply_retention_factor = 1)
    reg <- session$userData$lcqc_state
    saved <<- list(pv = reg[["metrics.pv"]]$get(), retf = reg[["metrics.retf"]]$get(), flags = reg[["metrics.flags"]]$get())
  }))
  expect_equal(nrow(saved$pv$results), 1)
  expect_true(is.finite(saved$pv$results$pv))
  expect_true(all(c("r", "rG") %in% colnames(saved$retf$results)))
  expect_true(saved$flags$pv_calculated)
  # a new session: the analysis is opened (the results come back without calculating)
  a2 <- args()
  e$chrom_pv <- function(...) stop("calculated again")
  q(shiny::testServer(e$performance_metrics_server, args = a2, {
    session$userData$lcqc_restoring <- TRUE
    a2$sync$peak_detection$outputs <- det; session$flushReact()
    reg <- session$userData$lcqc_state
    reg[["metrics.pv"]]$set(saved$pv); reg[["metrics.retf"]]$set(saved$retf); reg[["metrics.flags"]]$set(saved$flags)
    a2$sync$metrics$pv_outputs <- saved$pv; a2$sync$metrics$retf_outputs <- saved$retf
    session$flushReact()
    session$userData$lcqc_restoring <- FALSE
    session$flushReact()
    expect_identical(pv_results(), saved$pv)
    expect_identical(retf_results(), saved$retf)
    expect_true(rv$pv_calculated)
    expect_match(output$pv_results_table, "p/v", fixed = TRUE)
    expect_match(output$retf_results_table, "Unadj. Rel. Retention (rG)", fixed = TRUE)
    expect_identical(a2$sync$metrics$pv_outputs, saved$pv)
  }))
})

test_that("a batch-made analysis (format 2): refused by the plain read, returned as saved with engine = TRUE; app files unchanged; Load only its settings reads its settings as a method file", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  env <- session_state_env()
  s <- list(lcqc_version = "1.3.0", pdet = list(rej = list(sn = list(value = 10))))
  run <- suppressWarnings(suppressMessages(lcqc_process(fake_testmix("C-005"), s, steps = c("detect", "integ"))))
  f <- withr::local_tempfile(fileext = ".lcqc")
  lcqc_run_write(run, f)
  expect_error(env$lcqc_analysis_read(f), "made by a batch", fixed = TRUE)
  a <- env$lcqc_analysis_read(f, engine = TRUE)
  expect_identical(a$content$kind, "engine")
  expect_identical(a$content$settings, s)
  expect_null(a$content$inputs)
  # an app file reads the same with engine = TRUE (upgraded and filled as before)
  f1 <- withr::local_tempfile(fileext = ".lcqc")
  env$lcqc_analysis_write(list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.4.0"),
                               content = list(inputs = list(`baseline-als_lambda` = 1e5), state = list(a = 1:3))), f1)
  expect_identical(env$lcqc_analysis_read(f1, engine = TRUE), env$lcqc_analysis_read(f1))
  expect_identical(env$lcqc_analysis_read(f1)$content$inputs[["peak_detect-pdet_mode"]], "manual")
  # Load only its settings (settings_server.R): read with engine = TRUE and loaded as a method file (legacy upgrade)
  code <- paste(readLines(file.path(shiny_app_dir, "server_modules", "settings_server.R"), warn = FALSE), collapse = "\n")
  expect_match(code, "lcqc_analysis_read(filepath, engine = TRUE)", fixed = TRUE)
  expect_match(code, "legacy = !is_analysis || engine_file", fixed = TRUE)
})
