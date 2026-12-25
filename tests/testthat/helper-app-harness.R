#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#THE APP HARNESS (design/phase3_certificates_spec.md 3.3 and 9, F12; WP2 stage C): the tabs 1-8 of the app driven
#through their buttons without a browser, so that their results can be compared with those of the headless engine
#(lcqc_process()). One shiny::testServer() over a wrapper server that calls the tab 1-8 module servers with one
#shared 'sync', as app.R wires them (the same wiring as the argument capture of
#tests/testthat/fixtures/engine/make_engine_fixtures.R). Each run is a fresh app session:
#  1. the default settings are loaded with the app's own update_selected_inputs() (the capture's "fresh session"),
#     then the method with the app's real lcqc_apply_method() (as the Save/load dialog loads a method file:
#     skip_per_run = FALSE, legacy = TRUE), before the file;
#  2. every update*Input() the modules send is applied back to the input (the echo loop: what the browser does);
#  3. the file is uploaded (and the blank injection in tab 4), then the Apply / Calculate button of each step is
#     pressed once, in order, each after the inputs it needs have settled;
#  4. the analysis the app would save (lcqc_analysis_snapshot()) gives the results bundle, the summary and the results
#     digest exactly as the app's Save does (lcqc_results_bundle_legacy() over the snapshot content).
#The deconvolution job, a background process in the app, runs in this process (synchronously), with the same
#arguments and the same treatment of its result. The harness sources the app files it needs itself.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The app folder (the source tree when the tests run from it, else the installed app)
app_harness_dir <- function() {
  d <- testthat::test_path("..", "..", "inst", "shiny-app")
  if (dir.exists(d)) return(normalizePath(d))
  system.file("shiny-app", package = "lcqc")
}

#The app files the tabs 1-8 need (no app.R, no database pages), with the status bar and its Run all steps (Phase 3 3.3)
app_harness_files <- c(
  paste0("server_modules/tab", 1:8, c("_infile_read", "_baseline_correction", "_smoothing", "_peak_detect", "_integration",
                                      "_deconvolution", "_peak_symmetry", "_performance_metrics"), "_server.R"),
  "server_modules/settings_server.R",
  "utils/lcqc_adapter.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/info_translator.R",
  "utils/tag_utils.R", "utils/range_badges.R", "utils/peak_picker_modal.R", "utils/peak_indices_badge.R",
  "utils/empty_state.R", "utils/input_help.R", "utils/help_buttons.R", "utils/data_loading.R", "utils/decon_time.R",
  "utils/db_method.R", "utils/db_engine_run.R", "server_modules/status_bar_server.R")

#The steps the harness can press, in their order (read, baseline and smooth are always done)
app_harness_steps <- c("detect", "integ", "dconv", "psym", "tplate", "res", "pv", "retf", "sepf", "addmets", "visc")

#The app's code evaluated into one environment (without its source() lines), with the stand-ins of a session without
#a browser: notifications recorded, no sleeping, update*Input() messages queued for the echo loop, the deconvolution
#job run here. 'extra_files': more app files (e.g. "utils/peak_editor.R", "server_modules/tab9_report_server.R").
#Buttons pressed by the app itself (Run all steps: shinyjs::click) are queued in e$clicks for the echo loop; modal dialogs
#are recorded in e$modals.
app_harness_env <- function(app_dir = app_harness_dir(), extra_files = character()) {
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "ggplot2")) {
    suppressWarnings(suppressPackageStartupMessages(library(p, character.only = TRUE)))
  }
  e <- new.env(parent = globalenv())
  for (f in unique(c(app_harness_files, extra_files))) {
    code <- readLines(file.path(app_dir, f), warn = FALSE, encoding = "UTF-8")
    code <- gsub("job$proc <- start_icf_job(args, excl_peaks)", "job$proc <- harness_icf_job(args, excl_peaks)", code, fixed = TRUE)
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0)
  e$queue <- list()
  e$icf_runs <- 0L
  e$visc <- NULL
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$shinyalert <- function(...) invisible()
  e$clicks <- list()
  e$harness_click <- function(id) e$clicks[[length(e$clicks) + 1]] <- id
  e$modals <- list()
  e$showModal <- function(ui, ...) { e$modals <- c(e$modals, list(ui)); invisible() }
  e$removeModal <- function(...) invisible()
  e$Sys.sleep <- function(...) invisible()
  #(module sessions namespace their ids; the root session of testServer() would add its own prefix)
  full_id <- function(session, id) {
    if (!is.null(session) && !inherits(session, "MockShinySession") && is.function(session$ns)) session$ns(id) else id
  }
  push <- function(id, value) e$queue[[length(e$queue) + 1]] <- list(id = id, value = value)
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (is.null(value)) return(invisible())
    v <- unlist(value)
    if (!length(v) || (is.character(v) && !nzchar(v[1]))) v <- NA_real_ else if (is.character(v)) v <- suppressWarnings(as.numeric(v[1]))
    push(full_id(session, inputId), v)
    invisible()
  }
  e$updateCheckboxInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (!is.null(value)) push(full_id(session, inputId), unlist(value))
    invisible()
  }
  e$updateTextInput <- e$updateTextAreaInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (!is.null(value)) push(full_id(session, inputId), unlist(value))
    invisible()
  }
  #A select takes the value sent when it is one of the choices (or no choices are sent), else its first choice
  e$updateSelectInput <- e$updateSelectizeInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
    ch <- unname(unlist(choices))
    sel <- unlist(selected)
    val <- if (!is.null(selected)) { if (is.null(choices) || all(sel %in% ch)) sel else if (length(ch)) ch[1] else NULL }
           else if (!is.null(choices)) list(keep = ch) else NULL
    if (!is.null(val)) push(full_id(session, inputId), val)
    invisible()
  }
  #The deconvolution job of tab 6 (start_icf_job(): callr::r_bg()), run here with the same arguments and the same
  #treatment of the result; the 'Modeled Peaks' plot is not drawn
  e$harness_icf_job <- function(args, excl = integer(0)) {
    e$icf_runs <- e$icf_runs + 1L
    args$plotset <- "none"
    res <- tryCatch(withCallingHandlers(do.call(lcqc::chrom_icf, args), warning = function(w) invokeRestart("muffleWarning")),
                    error = function(err) err)
    if (!inherits(res, "error") && is.data.frame(res$main_data)) {
      res$main_data <- res$main_data[, !grepl("^peak_", colnames(res$main_data)), drop = FALSE]
    }
    list(is_alive = function() FALSE, read_output = function() "", read_all_output = function() "",
         get_result = function() if (inherits(res, "error")) stop(res) else res, kill = function() invisible())
  }
  #(viscosity writes nothing to 'sync': its result is kept here)
  e$chrom_visc <- function(...) {
    r <- lcqc::chrom_visc(...)
    e$visc <- r
    r
  }
  e
}

#Runs the app on one file: returns list(digest, summary, bundle, content, chrom, outputs = <the 'sync' results by
#step name>, notes = <the notifications shown>, seconds, run_all = <the state of Run all steps>, run_all_done = <what
#its on_done got>, review_open, pending = <edits kept for the next detection>, db). 'settings': a method (list) or the
#path of a method file; 'blank': the path of a blank injection; 'steps': the steps whose buttons are pressed
#(app_harness_steps).
#'peak_edits': an edit log applied after the detection through tab 4's Apply (session$userData$lcqc_pe$apply).
#'run_all': TRUE presses Run all steps (session$userData$lcqc_run_all_steps(steps = c("baseline", "smooth", steps),
#confirm = FALSE, keep_edits =, from = run_all_from)) instead of the buttons; with 'peak_edits' the buttons up to the
#detection are pressed and the edits applied first. 'before_run_all': function(session, input, sync, e) called just
#before. 'extra_files' / 'extra_server': more app files, and function(input, output, session, sync, e) called in the
#server after the tabs.
#'workbench' (WP5 U-F2): the path of a batch-made analysis (format 2) opened with Open in workbench
#(session$userData$lcqc_open_workbench of utils/session_state.R, with 'workbench_batch' as its batch row) instead of the
#method and the file ('file' and 'settings' are then not used); the stages are answered as the page does
#(lcqc_restore_pong) and Run all steps presses the buttons. The result adds f2_replay (session$userData$lcqc_f2_replay)
#and alerts (the texts of the alerts shown).
app_harness_run <- function(file, settings, blank = NULL, steps = setdiff(app_harness_steps, "dconv"),
                            app_dir = app_harness_dir(), run_all = FALSE, run_all_from = NULL, keep_edits = NULL,
                            peak_edits = NULL, before_run_all = NULL, extra_files = character(), extra_server = NULL,
                            workbench = NULL, workbench_batch = NULL) {
  t0 <- proc.time()[["elapsed"]]
  if (!is.null(workbench)) {
    extra_files <- unique(c(extra_files, "utils/db_replay.R"))
    file <- workbench
    settings <- list()
  }
  if (is.character(settings)) settings <- jsonlite::read_json(settings)
  e <- app_harness_env(app_dir, extra_files)
  e$alerts <- character(0)
  defaults <- jsonlite::read_json(file.path(app_dir, "config", "default_settings.json"))
  csv <- is.null(workbench) && identical(lcqc:::.lcqc_args_read(lcqc:::.lcqc_engine_settings(settings), list(file = file))$format, "csv")
  upload_id <- if (csv) "infile-csvFile" else "infile-file1"
  i18n <- list(t = function(x, ...) x)
  server <- function(input, output, session) {
    #(namespaced: under testthat the helpers' environment does not reach the attached packages; the app's code in 'e'
    #does, its parent is the global environment)
    reactiveValues <- shiny::reactiveValues
    sync <- reactiveValues(
      infile = reactiveValues(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
      baseline = reactiveValues(chromatogram = NULL, method = NULL, settings = list(), completed = FALSE),
      smoothing = reactiveValues(smoothing_data = NULL, completed = FALSE),
      peak_detection = reactiveValues(peak_data = NULL, completed = FALSE),
      integration = reactiveValues(completed = FALSE), deconvolution = reactiveValues(completed = FALSE),
      symmetry = reactiveValues(completed = FALSE), metrics = reactiveValues(completed = FALSE),
      reporting = reactiveValues(completed = FALSE), status_bar = reactiveValues(file_name = "-"),
      settings = reactiveValues(name = "-"))
    session$userData$harness_sync <- sync
    e$infile_read_server("infile", sync, defaults, i18n = i18n)
    e$baseline_correction_server("baseline", sync, defaults, i18n = i18n)
    e$smoothing_server("smoothing", sync, defaults, i18n = i18n)
    e$peak_detect_server("peak_detect", sync, input, defaults, i18n = i18n)
    e$integration_server("integration", sync, defaults, i18n = i18n)
    e$deconvolution_server("deconvolution", sync, defaults, i18n = i18n)
    e$peak_symmetry_server("symmetry", sync, defaults, i18n = i18n)
    e$performance_metrics_server("performance", sync, defaults, i18n = i18n)
    e$status_bar_server("status_bar", input, output, session, sync, i18n = i18n, click = e$harness_click)
    if (!is.null(workbench)) {
      session$userData$lcqc_db_alert_hook <- function(title, text, type) e$alerts <- c(e$alerts, text)
      e$lcqc_analysis_server(input, session, sync, i18n)
    }
    if (is.function(extra_server)) extra_server(input, output, session, sync, e)
  }
  #The browser's part: every queued update applied to its input, then each button the app pressed (one at a time, by
  #'clicker'), until nothing changes
  echo <- function(session, input, clicker = NULL) {
    for (k in 1:400) {
      session$flushReact()
      if (!length(e$queue)) {
        if (!length(e$clicks) || !is.function(clicker)) break
        id <- e$clicks[[1]]
        e$clicks <- e$clicks[-1]
        clicker(id)
        next
      }
      its <- e$queue
      e$queue <- list()
      vals <- list()
      for (it in its) {
        v <- it$value
        if (is.list(v) && !is.null(v$keep)) {
          cur <- input[[it$id]]
          v <- if (!is.null(cur) && length(cur) && all(cur %in% v$keep)) NULL else if (length(v$keep)) v$keep[1] else NULL
        }
        if (!is.null(v)) vals[[it$id]] <- v
      }
      vals <- vals[vapply(names(vals), function(n) !identical(input[[n]], vals[[n]]), logical(1))]
      if (length(vals)) do.call(session$setInputs, vals)
    }
    session$flushReact()
  }
  upload <- function(path) {
    d <- tempfile("upl")
    dir.create(d)
    dp <- file.path(d, paste0("0.", tools::file_ext(path)))
    file.copy(path, dp)
    data.frame(name = basename(path), size = file.size(dp), type = "", datapath = dp, stringsAsFactors = FALSE)
  }
  out <- NULL
  mods <- setdiff(names(e$get_module_names()), "rpr")
  suppressWarnings(suppressMessages(invisible(utils::capture.output(shiny::testServer(server, {
    sync <- session$userData$harness_sync
    #(the browser's parts of some steps: the reference-peak select is rendered with the wanted peak selected once it is
    #offered, and the browser sends it; the viscosity fractions are typed in)
    pick_retf_ref <- function() {
      ref_ui <- tryCatch(paste(as.character(output[["performance-retf_ref_ui"]]$html), collapse = ""), error = function(err) "")
      ref_sel <- regmatches(ref_ui, regexpr("<option value=\"[^\"]*\" selected>", ref_ui))
      if (length(ref_sel)) {
        session$setInputs(`performance-retf_ref` = sub("^<option value=\"([^\"]*)\".*$", "\\1", ref_sel))
        echo(session, input)
      }
    }
    set_visc_fracs <- function() {
      n <- length(input[["performance-visc_which_solv"]])
      if (n) {
        do.call(session$setInputs, stats::setNames(as.list(rep(round(1 / n, 5), n)), paste0("performance-frac_", seq_len(n))))
        echo(session, input)
      }
    }
    #(a button press: its value goes up by one)
    bump <- function(id) {
      v <- input[[id]]
      do.call(session$setInputs, stats::setNames(list(if (is.null(v)) 1 else as.numeric(v) + 1), id))
    }
    clicker <- function(id) {
      if (identical(id, "performance-apply_retention_factor")) pick_retf_ref()
      if (identical(id, "performance-visc_calc")) set_visc_fracs()
      bump(id)
    }
    press <- function(id) { bump(id); echo(session, input, clicker) }
    echo(session, input)
    #a fresh session (the defaults), then the method as the Save/load dialog loads a method file
    e$update_selected_inputs(session, defaults, mods, i18n)
    echo(session, input)
    ud <- session$userData
    if (!is.null(workbench)) {
      #Open in workbench: the stages answered as the page does, each after the browser's part
      ud$lcqc_open_workbench(workbench, basename(workbench), origin = NULL, batch = workbench_batch)
      job <- ud$lcqc_restore_job
      for (k in 1:10) {
        echo(session, input, clicker)
        if (is.null(job$stage)) break
        session$setInputs(lcqc_restore_pong = job$stage)
      }
      echo(session, input, clicker)
      steps <- character(0)
      run_all <- FALSE
    } else {
    e$lcqc_apply_method(settings, "method", session = session, i18n = i18n, sync = NULL, modules = mods,
                        skip_per_run = FALSE, legacy = TRUE, notify = FALSE, origin = "file")
    echo(session, input)
    do.call(session$setInputs, stats::setNames(list(upload(file)), upload_id))
    echo(session, input)
    if (!is.null(blank)) {
      session$setInputs(`peak_detect-blank_file` = upload(blank))
      echo(session, input)
    }
    }
    if (!is.null(workbench)) {
      #(nothing more is pressed)
    } else if (!isFALSE(run_all) && is.null(peak_edits)) {
      #Run all steps instead of the buttons
    } else {
      press("baseline-calculate_baseline")
      press("smoothing-apply_smoothing")
      if ("detect" %in% steps) press("peak_detect-apply_peak_detection")
      if (!is.null(peak_edits)) {
        e$applied <- ud$lcqc_pe$apply(peak_edits, integer(0))
        echo(session, input, clicker)
      }
    }
    if (!isFALSE(run_all)) {
      if (is.function(before_run_all)) { before_run_all(session, input, sync, e); echo(session, input, clicker) }
      e$run_all_done <- NULL
      ud$lcqc_run_all_steps(from = run_all_from, keep_edits = keep_edits, confirm = FALSE, steps = c("baseline", "smooth", steps),
                            on_done = function(r) e$run_all_done <- r)
      echo(session, input, clicker)
      #(while it waits, e.g. for the fields an armed method version fills, the browser's time passes)
      for (k in 1:30) {
        if (!isTRUE(shiny::isolate(ud$lcqc_run_all_state())$running)) break
        session$elapse(1000)
        echo(session, input, clicker)
      }
    } else {
      if ("integ" %in% steps) press("integration-apply_integration")
      if ("dconv" %in% steps) {
        press("deconvolution-apply_deconvolution")
        if (!e$icf_runs) press("deconvolution-decon_run_anyway")
      }
      if ("psym" %in% steps) press("symmetry-apply_symmetry")
      if ("retf" %in% steps) pick_retf_ref()
      buttons <- c(tplate = "apply_tplate", res = "apply_resolution", pv = "apply_pv", retf = "apply_retention_factor",
                   sepf = "apply_separation_factor", addmets = "apply_addmets")
      for (b in intersect(names(buttons), steps)) press(paste0("performance-", buttons[[b]]))
      if ("visc" %in% steps) {
        set_visc_fracs()
        press("performance-visc_calc")
      }
    }
    pe <- ud$lcqc_pe
    e$harness_state <- list(run_all = shiny::isolate(ud$lcqc_run_all_state()), run_all_done = e$run_all_done,
                            review_open = is.list(pe) && isTRUE(pe$review_open()),
                            pending = if (is.list(pe)) shiny::isolate(pe$pending()) else NULL,
                            log = if (is.list(pe)) shiny::isolate(pe$log()) else NULL, db = !is.null(ud$lcqc_db),
                            f2_replay = ud$lcqc_f2_replay, alerts = e$alerts)
    current <- tryCatch(e$get_current_settings(input, i18n, rt_user = sync$infile$rt_user), error = function(err) NULL)
    snap <- e$lcqc_analysis_snapshot(session, input, sync, settings = if (is.list(current)) current else settings)
    m <- sync$metrics
    out <<- list(content = snap$content, header = snap$header, chrom = sync$infile$chromatogram,
                 outputs = list(baseline = sync$baseline$corrected_data, smooth = sync$smoothing$smoothed_data,
                                detect = sync$peak_detection$outputs, integ = sync$integration$outputs,
                                dconv = sync$deconvolution$outputs, psym = sync$symmetry$outputs,
                                tplate = m$tplate_outputs, res = m$res_outputs, pv = m$pv_outputs, retf = m$retf_outputs,
                                sepf = m$sepf_outputs, addmets = m$addmets_outputs, visc = e$visc))
  })))))
  bundle <- lcqc::lcqc_results_bundle_legacy(out$content)
  summary <- lcqc::lcqc_analysis_summary(bundle, out$header)
  out$bundle <- bundle
  out$summary <- summary
  out$digest <- lcqc::lcqc_results_digest(summary$peaks, summary$results)
  out$notes <- e$notes
  out[names(e$harness_state)] <- e$harness_state
  out$seconds <- proc.time()[["elapsed"]] - t0
  out
}

#The settings of a reference case: 'base' (the default settings when NULL) with the data source the app needs for the
#file (the user chooses it in tab 1; the engine reads the file's own format)
app_harness_settings <- function(file, base = NULL) {
  if (is.null(base)) base <- jsonlite::read_json(file.path(app_harness_dir(), "config", "default_settings.json"))
  if (is.character(base)) base <- jsonlite::read_json(base)
  #(a method file saved by this LCQC holds its version; without one it would be read as a file of LCQC 1.0.0)
  if (is.null(base$lcqc_version)) base <- c(list(lcqc_version = "1.3.0"), base)
  fmt <- tryCatch(lcqc::chrom_format(file), error = function(e) NA_character_)
  base$dimp$dataSource <- list(selected = if (isTRUE(fmt %in% c("shimadzu_ascii", "shimadzu_bin", "andi"))) "Shimadzu TXT" else "CSV File")
  base
}
