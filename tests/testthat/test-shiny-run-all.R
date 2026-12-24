#Run all steps (design/phase3_certificates_spec.md 3.3; design/peak_editor_spec.md 5.5, 5.7): inst/shiny-app/utils/db_engine_run.R
#and its tab 4 seams. Part 1 drives the state machine against stand-in tabs (fast); part 2 runs the real tabs 1-8 through the
#app harness (helper-app-harness.R) on a synthetic test mix: Run all steps gives the digest of the buttons, with and without
#manual peak edits (keep, discard, a log that does not replay), and Recompute now runs from tab 5. No browser; no database.

ra_skip <- function() {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "htmltools")) skip_if_not_installed(p)
}
ra_q <- function(x) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- x)); o }))

# ---- part 1: the state machine against stand-in tabs -------------------------------------------------------------------------

ra_env <- function() {
  suppressPackageStartupMessages({ library(shiny); library(shinyjs) })
  e <- new.env(parent = globalenv())
  code <- readLines(file.path(shiny_app_dir, "utils", "db_engine_run.R"), warn = FALSE, encoding = "UTF-8")
  eval(parse(text = code, encoding = "UTF-8"), envir = e)
  e$notes <- character(0); e$modals <- list(); e$clicks <- list(); e$pressed <- character(0)
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " "))); invisible("id")
  }
  e$showModal <- function(ui, ...) { e$modals <- c(e$modals, list(ui)); invisible() }
  e$removeModal <- function(...) invisible()
  e
}
#A stand-in of tab 4's seams: 'log' the edits held, 'replay_ok' what replay() answers; calls recorded in e$pe_calls
ra_pe <- function(e, log = NULL, replay_ok = TRUE) {
  e$pe_calls <- list()
  rec <- function(name, arg = NULL) e$pe_calls[[length(e$pe_calls) + 1]] <- list(name = name, arg = arg)
  list(log = function() log, pending = function() NULL,
       run_start = function() { rec("run_start"); log },
       replay = function(lg) { rec("replay", lg); replay_ok },
       run_end = function(lg = NULL) rec("run_end", lg))
}
#Runs the module with stand-in tabs: a press sets the step's result unless the step is in 'fail' (the deconvolution only when
#'dconv_sync'); 'drop': buttons whose press never arrives (a locked button). expr_fun(session, input, output, e, pump, sync).
ra_run <- function(expr_fun, fail = character(0), pe = NULL, armed = NULL, dconv_sync = TRUE, drop = character(0),
                   chrom = data.frame(Time = 1:3, Signal = 1:3), e = ra_env(), timeout = 30) {
  rv <- shiny::reactiveValues
  server <- function(input, output, session) {
    sync <- rv(infile = rv(chromatogram = chrom), baseline = rv(completed = FALSE), smoothing = rv(completed = FALSE),
               peak_detection = rv(completed = FALSE, outputs = NULL, excluded_peaks = integer(0)),
               integration = rv(completed = FALSE, outputs = NULL), deconvolution = rv(completed = FALSE, outputs = NULL),
               symmetry = rv(completed = FALSE, outputs = NULL), metrics = rv(completed = FALSE))
    session$userData$ra_sync <- sync
    if (!is.null(pe)) session$userData$lcqc_pe <- pe
    if (!is.null(armed)) session$userData$lcqc_db_link <- rv(armed = list(steps = armed))
    for (s0 in names(e$db_run_step_table)) local({
      s <- s0
      observeEvent(input[[e$db_run_step_table[[s]]$button]], {
        e$pressed <- c(e$pressed, s)
        ok <- !s %in% fail
        if (s == "baseline") sync$baseline$completed <- ok
        else if (s == "smooth") sync$smoothing$completed <- ok
        else if (s == "detect") {
          sync$peak_detection$outputs <- if (ok) list(results = list(Peak_Extents = data.frame(peak = 1:4)))
          sync$peak_detection$completed <- ok
        } else if (s == "integ") sync$integration$completed <- ok
        else if (s == "dconv") { if (dconv_sync) sync$deconvolution$completed <- ok }
        else if (s == "psym") sync$symmetry$completed <- ok
        else if (s != "visc") sync$metrics[[paste0(s, "_outputs")]] <- if (ok) list(x = 1)
      }, ignoreInit = TRUE)
    })
    e$run_all_steps_server(input, output, session, sync, list(t = function(x) x), timeout = timeout,
                           click = function(id) if (!id %in% drop) e$clicks[[length(e$clicks) + 1]] <- id)
  }
  ra_q(shiny::testServer(server, {
    pump <- function() {
      for (k in 1:200) {
        session$flushReact()
        if (!length(e$clicks)) break
        id <- e$clicks[[1]]; e$clicks <- e$clicks[-1]
        v <- input[[id]]
        do.call(session$setInputs, stats::setNames(list(if (is.null(v)) 1 else v + 1), id))
      }
    }
    expr_fun(session, input, output, e, pump, session$userData$ra_sync)
  }))
  e
}
ra_html <- function(x) paste(as.character(x), collapse = " ")

test_that("Run all steps presses the steps in order, each after the one before it finished, and says so", {
  ra_skip()
  ra_run(function(session, input, output, e, pump, sync) {
    st <- session$userData$lcqc_run_all_state
    expect_false(isolate(st())$running)
    expect_true(session$userData$lcqc_run_all_steps(confirm = FALSE))
    expect_true(isolate(st())$running)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ", "tplate"))
    s <- isolate(st())
    expect_false(s$running); expect_null(s$failed_step); expect_false(s$review)
    expect_identical(s$done_steps, c("baseline", "smooth", "detect", "integ", "tplate"))
    expect_true(any(grepl("Run all steps finished. Steps run: 5.", e$notes, fixed = TRUE)))
    #(no confirmation: nothing is lost)
    expect_length(e$modals, 0)
  })
})

test_that("a step that does not complete stops the chain and is named", {
  ra_skip()
  ra_run(function(session, input, output, e, pump, sync) {
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ"))
    s <- isolate(session$userData$lcqc_run_all_state())
    expect_false(s$running); expect_identical(s$failed_step, "integ")
    expect_identical(s$done_steps, c("baseline", "smooth", "detect"))
    expect_true(any(grepl("[error] Run all steps stopped at Integration: the step did not complete", e$notes, fixed = TRUE)))
  }, fail = "integ")
})

test_that("a press that never arrives (a locked button) stops the chain after the timeout: the step did not start", {
  ra_skip()
  ra_run(function(session, input, output, e, pump, sync) {
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_true(isolate(session$userData$lcqc_run_all_state())$running)
    session$elapse(3000)
    pump()
    s <- isolate(session$userData$lcqc_run_all_state())
    expect_false(s$running); expect_identical(s$failed_step, "integ")
    expect_true(any(grepl("stopped at Integration: the step did not start", e$notes, fixed = TRUE)))
  }, drop = "integration-apply_integration", timeout = 1)
})

test_that("the steps: those done on this chromatogram run again; an armed version's steps; from = 'integ'", {
  ra_skip()
  ra_run(function(session, input, output, e, pump, sync) {
    #(peak symmetry and resolution were done by hand earlier: they run again)
    sync$symmetry$completed <- TRUE
    sync$metrics$res_outputs <- list(x = 1)
    session$flushReact()
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ", "psym", "tplate", "res"))
    #Recompute now: from tab 5 on, the detection kept
    e$pressed <- character(0)
    session$userData$lcqc_run_all_steps(from = "integ", confirm = FALSE)
    pump()
    expect_identical(e$pressed, c("integ", "psym", "tplate", "res"))
    #a new chromatogram forgets them
    sync$infile$chromatogram <- data.frame(Time = 1:4, Signal = 4:1)
    session$flushReact()
    sync$symmetry$completed <- FALSE; sync$metrics$res_outputs <- NULL
    session$flushReact()
    e$pressed <- character(0)
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ", "tplate"))
  })
  ra_run(function(session, input, output, e, pump, sync) {
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ", "res", "sepf"))
  }, armed = c("baseline", "detect", "integ", "res", "sepf"))
})

test_that("the confirmation lists the exclusions, the hand-picked pairs and the manual edits; keep (default) replays the edits after the detection", {
  ra_skip()
  e <- ra_env()
  lg <- data.frame(action = c("delete", "delete"), rt_apex = c(1, 2))
  ra_run(function(session, input, output, e, pump, sync) {
    sync$peak_detection$outputs <- list(results = list(Peak_Extents = data.frame(peak = 1:4)))
    sync$peak_detection$completed <- TRUE
    sync$peak_detection$excluded_peaks <- 2L
    session$setInputs(`performance-res_peaks1_manual` = "1", `performance-res_peaks2_manual` = "3,4",
                      `performance-sepf_peaks1_manual` = "1,3", `performance-sepf_peaks2_manual` = "3,4")
    session$setInputs(lcqc_run_all_btn = 1)
    expect_identical(session$userData$lcqc_run_all_modal, "confirm")
    expect_length(e$modals, 1)
    h <- ra_html(e$modals[[1]])
    expect_match(h, "These steps are run again, in order: Baseline Correction, Smoothing, Peak Detection, Integration, Theoretical Plates.", fixed = TRUE)
    expect_match(h, "Peaks excluded by hand (Manual Peak Filtering): 2", fixed = TRUE)
    #(resolution differs from the pairs a detection fills in; the separation factors are those pairs)
    expect_match(h, "Peak pairs or peak lists chosen by hand in tab 8: Resolution<", fixed = TRUE)
    expect_match(h, "Manual peak edits: 2", fixed = TRUE)
    expect_match(h, "Keep the edits: apply them again to the new peaks", fixed = TRUE)
    expect_false(isolate(session$userData$lcqc_run_all_state())$running)
    session$setInputs(lcqc_run_all_go = 1)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ", "tplate"))
    nm <- vapply(e$pe_calls, `[[`, "", "name")
    expect_identical(nm, c("run_start", "replay", "run_end"))
    expect_identical(e$pe_calls[[2]]$arg, lg)
    expect_null(e$pe_calls[[3]]$arg)
  }, pe = ra_pe(e, lg), e = e)
})

test_that("discard: the edits are not replayed; a log that does not replay stops the chain after tab 4 for review", {
  ra_skip()
  lg <- data.frame(action = "delete", rt_apex = 1)
  e <- ra_env()
  ra_run(function(session, input, output, e, pump, sync) {
    session$setInputs(lcqc_run_all_btn = 1)
    session$setInputs(lcqc_run_all_edits = "discard", lcqc_run_all_go = 1)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect", "integ", "tplate"))
    expect_identical(vapply(e$pe_calls, `[[`, "", "name"), c("run_start", "run_end"))
  }, pe = ra_pe(e, lg), e = e)
  e <- ra_env()
  ra_run(function(session, input, output, e, pump, sync) {
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_identical(e$pressed, c("baseline", "smooth", "detect"))
    s <- isolate(session$userData$lcqc_run_all_state())
    expect_false(s$running); expect_true(s$review); expect_null(s$failed_step); expect_identical(s$step, "detect")
    expect_true(any(grepl("Run all steps stopped after peak detection", e$notes, fixed = TRUE)))
    expect_identical(vapply(e$pe_calls, `[[`, "", "name"), c("run_start", "replay", "run_end"))
  }, pe = ra_pe(e, lg, replay_ok = FALSE), e = e)
  #(a chain that stops before the detection gives the kept edits back to tab 4)
  e <- ra_env()
  ra_run(function(session, input, output, e, pump, sync) {
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    pump()
    expect_identical(isolate(session$userData$lcqc_run_all_state())$failed_step, "baseline")
    expect_identical(e$pe_calls[[2]]$name, "run_end")
    expect_identical(e$pe_calls[[2]]$arg, lg)
  }, pe = ra_pe(e, lg), fail = "baseline", e = e)
})

test_that("the deconvolution: the confirmation says it can take minutes; the chain waits for its job; Stop ends the chain", {
  ra_skip()
  ra_run(function(session, input, output, e, pump, sync) {
    session$userData$lcqc_run_all_steps(steps = c("detect", "integ", "dconv", "psym"))
    expect_match(ra_html(e$modals[[1]]), "Deconvolution is one of the steps; it can take several minutes.", fixed = TRUE)
    session$setInputs(lcqc_run_all_go = 1)
    pump()
    s <- isolate(session$userData$lcqc_run_all_state())
    expect_true(s$running); expect_identical(s$step, "dconv")
    expect_match(ra_html(output$lcqc_run_all$html), "Running: Deconvolution (5 of 6)", fixed = TRUE)
    #(the job ends)
    sync$deconvolution$completed <- TRUE
    pump()
    s <- isolate(session$userData$lcqc_run_all_state())
    expect_false(s$running); expect_identical(s$done_steps, c("baseline", "smooth", "detect", "integ", "dconv", "psym"))
    #Stop
    session$userData$lcqc_run_all_steps(steps = c("detect", "integ", "dconv"), confirm = FALSE)
    pump()
    expect_true(isolate(session$userData$lcqc_run_all_state())$running)
    session$setInputs(lcqc_run_all_stop = 1)
    s <- isolate(session$userData$lcqc_run_all_state())
    expect_false(s$running); expect_true(s$stopped)
    expect_true(any(grepl("Run all steps was stopped.", e$notes, fixed = TRUE)))
  }, dconv_sync = FALSE)
})

test_that("the button: disabled without a chromatogram, refused while running; works without a database", {
  ra_skip()
  ra_run(function(session, input, output, e, pump, sync) {
    expect_match(ra_html(output$lcqc_run_all$html), "disabled", fixed = TRUE)
    expect_false(session$userData$lcqc_run_all_steps(confirm = FALSE))
    expect_true(any(grepl("Please load a file first.", e$notes, fixed = TRUE)))
    sync$infile$chromatogram <- data.frame(Time = 1:3, Signal = 1:3)
    session$flushReact()
    expect_false(grepl("disabled", ra_html(output$lcqc_run_all$html), fixed = TRUE))
    expect_match(ra_html(output$lcqc_run_all$html), "Run all steps", fixed = TRUE)
    session$userData$lcqc_run_all_steps(confirm = FALSE)
    expect_false(session$userData$lcqc_run_all_steps(confirm = FALSE))
    expect_true(any(grepl("Run all steps is already running.", e$notes, fixed = TRUE)))
    pump()
    expect_null(session$userData$lcqc_db)
    expect_null(isolate(session$userData$lcqc_run_all_state())$failed_step)
  }, chrom = NULL)
})

test_that("the status bar shows Run all steps and the jobs badge; status_bar_server() starts the module", {
  ra_skip()
  sb <- paste(readLines(file.path(shiny_app_dir, "ui_modules", "status_bar_ui.R"), warn = FALSE), collapse = "\n")
  expect_match(sb, 'uiOutput("lcqc_run_all", inline = TRUE)', fixed = TRUE)
  expect_match(sb, 'uiOutput("db_job_badge", inline = TRUE)', fixed = TRUE)
  srv <- paste(readLines(file.path(shiny_app_dir, "server_modules", "status_bar_server.R"), warn = FALSE), collapse = "\n")
  expect_match(srv, "run_all_steps_server(input, output, session, sync, i18n, click = click)", fixed = TRUE)
  #every word the module translates has EN/RU/TR in a translation file of the app
  code <- paste(readLines(file.path(shiny_app_dir, "utils", "db_engine_run.R"), warn = FALSE), collapse = "\n")
  lit <- regmatches(code, gregexpr("\\btr\\(\"[^\"]+\"\\)", code))[[1]]
  lit <- c(substr(lit, 5, nchar(lit) - 2), vapply(ra_env()$db_run_step_table, `[[`, "", "label"))
  fs <- setdiff(list.files(file.path(shiny_app_dir, "www", "i18n"), "[.]json$", full.names = TRUE),
                file.path(shiny_app_dir, "www", "i18n", "translation.json"))
  tr <- unlist(lapply(fs, function(f) jsonlite::read_json(f)$translation), recursive = FALSE)
  en <- vapply(tr, function(x) as.character(x$en), "")
  expect_identical(setdiff(lit, en), character(0))
  mine <- jsonlite::read_json(file.path(shiny_app_dir, "www", "i18n", "zz_p3_run.json"))$translation
  for (x in mine) {
    expect_true(nzchar(x$ru) && nzchar(x$tr), info = x$en)
    n <- function(s) lengths(regmatches(s, gregexpr("%[sd]", s)))
    expect_identical(n(x$ru), n(x$en), info = x$en); expect_identical(n(x$tr), n(x$en), info = x$en)
  }
  #(the keys of zz_p3_run.json are in no other file)
  expect_identical(sum(en %in% vapply(mine, `[[`, "", "en")), length(mine))
})

# ---- part 2: the real tabs through the app harness ---------------------------------------------------------------------------

ra_harness_skip <- function() {
  ra_skip()
  skip_on_cran()
}
#(the steps every case presses; the viscosity needs no chromatogram and has no result in 'sync')
ra_steps <- c("detect", "integ", "psym", "tplate", "res", "pv", "retf", "sepf")
ra_cache <- new.env()
ra_file <- function() {
  if (is.null(ra_cache$f)) ra_cache$f <- fake_testmix(serial = "C-001")
  ra_cache$f
}
ra_plain <- function() {
  if (is.null(ra_cache$plain)) ra_cache$plain <- ra_q(app_harness_run(ra_file(), app_harness_settings(ra_file()), steps = ra_steps))
  ra_cache$plain
}
#An edit that replays: the last peak deleted
ra_log <- function() {
  pe <- ra_plain()$outputs$detect$results$Peak_Extents
  lcqc_peak_edits(data.frame(action = "delete", rt_apex = pe$rt_finmax[nrow(pe)]))
}

test_that("Run all steps after loading a file gives the results digest of the buttons, without a database", {
  ra_harness_skip()
  f <- ra_file(); s <- app_harness_settings(f)
  a <- ra_plain()
  b <- ra_q(app_harness_run(f, s, steps = ra_steps, run_all = TRUE))
  expect_false(is.na(a$digest))
  expect_identical(b$digest, a$digest)
  expect_identical(b$run_all$done_steps, c("baseline", "smooth", ra_steps))
  expect_null(b$run_all$failed_step)
  expect_identical(b$run_all_done$done_steps, b$run_all$done_steps)
  expect_false(b$db)
})

test_that("manual edits: keep replays them exactly (= Apply + buttons), discard drops them, Recompute now runs from tab 5", {
  ra_harness_skip()
  f <- ra_file(); s <- app_harness_settings(f); lg <- ra_log()
  a <- ra_q(app_harness_run(f, s, steps = ra_steps, peak_edits = lg))
  expect_false(identical(a$digest, ra_plain()$digest))
  expect_equal(NROW(a$log), 1L)
  #(the notice after Apply offers Recompute now)
  expect_true(any(grepl("Recompute integration and the later steps now", a$notes, fixed = TRUE)))
  keep <- ra_q(app_harness_run(f, s, steps = ra_steps, peak_edits = lg, run_all = TRUE))
  expect_identical(keep$digest, a$digest)
  expect_equal(NROW(keep$log), 1L)
  expect_identical(keep$run_all$done_steps, c("baseline", "smooth", ra_steps))
  drop <- ra_q(app_harness_run(f, s, steps = ra_steps, peak_edits = lg, run_all = TRUE, keep_edits = FALSE))
  expect_identical(drop$digest, ra_plain()$digest)
  expect_equal(NROW(drop$log), 0L); expect_null(drop$pending)
  now <- ra_q(app_harness_run(f, s, steps = ra_steps, peak_edits = lg, run_all = TRUE, run_all_from = "integ"))
  expect_identical(now$digest, a$digest)
  expect_identical(now$run_all$done_steps, setdiff(ra_steps, "detect"))
})

test_that("keep with a log that does not replay exactly: the chain stops after tab 4 with the editor open for review", {
  ra_harness_skip()
  f <- ra_file(); s <- app_harness_settings(f); lg <- ra_log()
  #(the exact replay refuses, as for peaks that moved; the review's match by extent works)
  no_exact <- function(session, input, sync, e) {
    e$lcqc_peak_edit <- function(det, edits, match = "exact", ...) {
      if (identical(match, "exact")) stop("The edit does not match a peak.") else lcqc::lcqc_peak_edit(det, edits, match = match, ...)
    }
  }
  r <- ra_q(app_harness_run(f, s, steps = ra_steps, peak_edits = lg, run_all = TRUE, before_run_all = no_exact,
                            extra_files = "utils/peak_editor.R"))
  expect_true(r$run_all$review)
  expect_identical(r$run_all$done_steps, c("baseline", "smooth", "detect"))
  expect_true(r$review_open)
  expect_null(r$outputs$integ)
  expect_equal(NROW(r$log), 0L)
  expect_true(any(grepl("Run all steps stopped after peak detection", r$notes, fixed = TRUE)))
})

test_that("Run all steps = buttons on every reference chromatogram (LCQC_FULL_TESTS)", {
  ra_harness_skip()
  skip_unless_full_tests()
  ext <- function(f) system.file("extdata", f, package = "lcqc")
  refs <- c("example.csv", sprintf("exlc%d.csv", 1:11), sprintf("simlc%d.csv", 1:7), sprintf("exlc_shim%d.txt", 1:4),
            "exgc_shim1.txt", sprintf("exgcms_shim%d.txt", 1:4), "synthetic_andi.cdf", "synthetic_fid.gcd", "synthetic_ms.qgd",
            "synthetic_pda.lcd")
  for (ref in refs) {
    f <- ext(ref)
    if (!nzchar(f)) next
    s <- app_harness_settings(f)
    a <- ra_q(app_harness_run(f, s, steps = ra_steps))
    b <- ra_q(app_harness_run(f, s, steps = ra_steps, run_all = TRUE))
    #(a step the buttons leave without a result stops the chain there: the digests agree up to it)
    if (is.null(b$run_all$failed_step)) expect_identical(b$digest, a$digest, label = ref)
    else expect_null(a$outputs[[b$run_all$failed_step]], label = paste(ref, b$run_all$failed_step))
  }
})
