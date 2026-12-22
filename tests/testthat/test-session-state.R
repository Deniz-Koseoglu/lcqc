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
