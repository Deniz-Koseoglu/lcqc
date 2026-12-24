#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ARGUMENT FIXTURES OF THE HEADLESS ENGINE (design/phase3_certificates_spec.md 3.1, WP2; inventory
#design/phase3_engine_inventory.md, decisions in its section 15). Hand-run script, not part of the test suite:
#
#  Rscript tests/testthat/fixtures/engine/make_engine_fixtures.R upgrade   # BEFORE the settings upgrade moved
#  Rscript tests/testthat/fixtures/engine/make_engine_fixtures.R steps     # the step arguments, any time
#
#(from the package root; the package is loaded from source with pkgload::load_all()).
#
#upgrade: upgrade_<version>.rds for the method files method_<version>.json of LCQC 1.0.0 (no version), 1.1.1 and 1.2.0:
#  what the app's own legacy_method_fix() and plate_keys_fix() (settings_server.R as it was before WP2 moved them into
#  lcqc_settings_upgrade()) made of them, with legacy = TRUE (method files, database versions) and FALSE (the settings
#  of an analysis), and the input values the app sets when the file is loaded into a fresh session
#  (update_selected_inputs() over the default settings). The app's files are read as they were at commit 9365608
#  (git show), before the move: after it the app calls the package, and the comparison would compare the package with
#  itself.
#
#steps: steps_<case>.rds for the reference cases below. Each case is a fresh app session: the tab servers 1-8 of the
#  app run together under shiny::testServer() with one 'sync', as app.R wires them; the default settings and then the
#  case's method file are loaded with the app's own update_selected_inputs() (each update*Input() is sent back as the
#  browser would send it); the raw file is uploaded; every Apply / Calculate is pressed once, in order. The arguments
#  each tab passes to its chrom_* (and baseline / reader) call are recorded by stand-ins that record and then call the
#  real function. A step's input that is the result of an earlier step is stored as the token "<prev:step>" (the
#  detection result for 'input', for example), so the fixtures stay small; the chromatogram passed on by tab 1 is
#  stored in full ('chrom'), since it is what the read step has to give.
#
#  The 'fresh session' of the capture is the default settings loaded with update_selected_inputs(); in a real session
#  the inputs start from their renderUI defaults (the same values, except the two widths that WP2 fixed, F1, and the
#  viscosity temperature, 25 in both). The viscosity fractions are set as their renderUI sets them (round(1/n, 5)).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

args <- commandArgs(TRUE)
what <- if (length(args)) args[1] else "steps"
root <- normalizePath(".")
stopifnot(file.exists(file.path(root, "DESCRIPTION")))
fx_dir <- file.path(root, "tests", "testthat", "fixtures", "engine")
app_dir <- file.path(root, "inst", "shiny-app")
suppressPackageStartupMessages(pkgload::load_all(root, quiet = TRUE))

#The app's files evaluated into one environment without their source() lines (as the app tests do)
#('rev': read the files as they were at that git revision)
app_env <- function(files, rev = NULL) {
  e <- new.env(parent = globalenv())
  for (f in files) {
    code <- if (is.null(rev)) readLines(file.path(app_dir, f), warn = FALSE, encoding = "UTF-8") else
      enc2utf8(system2("git", c("-C", shQuote(root), "show", paste0(rev, ":inst/shiny-app/", f)), stdout = TRUE))
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e
}

#update*Input() stand-ins that record what the app sends to the browser: id -> value (NULL = no change)
record_updates <- function(e) {
  e$upd <- list()
  rec <- function(session, inputId, label = NULL, value = NULL, selected = NULL, choices = NULL, ...) {
    v <- if (!is.null(selected)) selected else value
    if (!is.null(v)) e$upd[inputId] <- list(unlist(v))
    invisible()
  }
  for (fn in c("updateCheckboxInput", "updateTextInput", "updateTextAreaInput", "updateSelectInput", "updateSelectizeInput",
               "updateNumericInput", "updateSliderInput")) assign(fn, rec, envir = e)
  e
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#upgrade
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
if (what == "upgrade") {
  suppressPackageStartupMessages(library(shiny))
  e <- record_updates(app_env(c("utils/lcqc_adapter.R", "server_modules/settings_server.R", "utils/db_method.R"), rev = "9365608"))
  if (any(grepl("lcqc:::", deparse(e$legacy_method_fix), fixed = TRUE))) stop("the app's own loader is needed (the version before the move)")
  e$lcqc_home <- function() path.expand("~")   # (helper.R, for the report folder of rpr)
  defaults <- jsonlite::read_json(file.path(app_dir, "config", "default_settings.json"))
  mods <- names(e$get_module_names())
  for (v in c("1.0.0", "1.1.1", "1.2.0")) {
    m <- jsonlite::read_json(file.path(fx_dir, paste0("method_", v, ".json")))
    e$upd <- list()
    e$update_selected_inputs(NULL, defaults, mods, NULL)
    fresh <- e$upd
    cfg <- e$plate_keys_fix(e$legacy_method_fix(m))
    e$upd <- list()
    e$update_selected_inputs(NULL, cfg, mods, NULL)
    inputs <- fresh
    inputs[names(e$upd)] <- e$upd
    out <- list(version = v, method = m,
                legacy = cfg,
                analysis = e$plate_keys_fix(m),
                inputs = inputs[order(names(inputs))])
    saveRDS(out, file.path(fx_dir, paste0("upgrade_", v, ".rds")), version = 2)
    cat("upgrade_", v, ".rds: ", length(inputs), " inputs\n", sep = "")
  }
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#steps
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
if (what == "steps") {
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "ggplot2")) suppressPackageStartupMessages(library(p, character.only = TRUE))
  ext <- function(f) file.path(root, "inst", "extdata", f)
  defaults <- jsonlite::read_json(file.path(app_dir, "config", "default_settings.json"))
  setp <- function(x, path, value) lcqc:::.lcqc_path_set(x, strsplit(path, "$", fixed = TRUE)[[1]], value)
  mod <- function(base, ...) { m <- list(...); for (k in names(m)) base <- setp(base, k, m[[k]]); base }

  #The CSV sample in seconds and its blank of case 3 (two peaks and a fused pair; the blank is noise only)
  t_s <- seq(0, 600, by = 0.5)
  g <- function(t, tr, sd, h) h * exp(-(t - tr)^2 / (2 * sd^2))
  set.seed(42)
  smp <- data.frame(`Time (s)` = t_s, Absorbance = g(t_s, 120, 4, 50) + g(t_s, 300, 6, 80) + g(t_s, 318, 6, 60) + g(t_s, 450, 8, 30) +
                      2 + rnorm(length(t_s), 0, 0.05), Flag = 1L, check.names = FALSE)
  blk <- data.frame(`Time (s)` = t_s, Absorbance = 2 + rnorm(length(t_s), 0, 0.08), Flag = 1L, check.names = FALSE)
  utils::write.csv(smp, file.path(fx_dir, "case_seconds_sample.csv"), row.names = FALSE)
  utils::write.csv(blk, file.path(fx_dir, "case_seconds_blank.csv"), row.names = FALSE)

  m100 <- jsonlite::read_json(file.path(fx_dir, "method_1.0.0.json"))
  cases <- list(
    #exlc1.csv with the defaults of 1.3.0 and a few choices: ALS baseline, tangent skim, widths of symmetry, AH plates,
    #a reference peak, a methanol-water viscosity
    csv_default = list(file = ext("exlc1.csv"), input = "infile-csvFile", settings = mod(
      c(list(lcqc_version = "1.3.0"), defaults),
      "bline$method$selected" = "als", "integ$method$selected" = "tskim", "psym$show_widths$value" = TRUE,
      "perf$tplate$method$selected" = list("USP", "TAN", "AH", "S5"), "perf$retf$ref$selected" = "2",
      "perf$visc$which_solv$selected" = list("meoh", "h2o"))),
    #A Shimadzu ASCII export (two channels) with an RT window that cuts it, the wrong mode in the method (the file's
    #own is used), Chang baseline (character baseline parameters), manual smoothing, z-score + quantile thresholds, a
    #S/N filter, FastChrom with a width, manual critical widths of tabs 5-7, modelled single peaks, manual dead times
    shim_window = list(file = ext("exlc_shim1.txt"), input = "infile-file1", settings = mod(
      c(list(lcqc_version = "1.3.0"), defaults),
      "dimp$dataSource$selected" = "Shimadzu TXT", "dimp$mode$selected" = "fid",
      "dimp$shim_trange_lower$value" = 1, "dimp$shim_trange_upper$value" = 30,
      "bline$method$selected" = "chang",
      "smooth$signal_method" = "rect", "smooth$autosmooth" = FALSE, "smooth$smoothing_pts$value" = 5, "smooth$smoothing_passes$value" = 2,
      "pdet$amp_thres_method$selected" = list("zscore", "quant"), "pdet$ampfrac$value" = 4, "pdet$rej$sn$value" = 3,
      "pdet$enable_fast_chrom$value" = TRUE, "pdet$fast_chrom_auto$value" = FALSE, "pdet$fast_chrom_critical_width$value" = 2,
      "pdet$sn_win$value" = 4,
      "integ$manual_crit$value" = FALSE, "integ$crit_w$value" = 5,
      "dconv$modres$value" = TRUE, "dconv$method$selected" = list("gs", "emg"), "dconv$optmet$selected" = list("Nelder-Mead"),
      "dconv$manual_crit_d$value" = FALSE, "dconv$crit_w_d$value" = 6, "dconv$reprs_emg$value" = "approx",
      "psym$manual_crit_s$value" = FALSE, "psym$crit_w_s$value" = 4, "psym$method$selected" = list("all", "As"),
      "perf$tplate$t0_mode$selected" = "manual", "perf$tplate$t0_manual$value" = 0.5,
      "perf$tplate$imped_met$selected" = list("indiv", "univ"),
      "perf$res$t0_mode$selected" = "manual", "perf$res$ks_manual$value" = 0.6, "perf$res$method$selected" = list("W0", "Wtan"),
      "perf$retf$t0_mode$selected" = "manual", "perf$retf$t0_manual$value" = 0.6,
      "perf$sepf$ks_peak_index$value" = 2)),
    #A CSV file in seconds (the column name gives the unit; the method says minutes), with an RT window in minutes, a
    #blank injection, Target mode, ISREA baseline, signal smoothing None, a blank manual dead time of k (refused), the
    #linear velocity only
    csv_seconds_target = list(file = file.path(fx_dir, "case_seconds_sample.csv"), input = "infile-csvFile",
                              blank = file.path(fx_dir, "case_seconds_blank.csv"), settings = mod(
      c(list(lcqc_version = "1.3.0"), defaults),
      "dimp$csv_trange_lower$value" = 1, "dimp$csv_trange_upper$value" = 9,
      "bline$method$selected" = "isrea",
      "smooth$signal_method" = "None", "smooth$deriv_method" = "rect",
      "pdet$mode$selected" = "target", "pdet$target_n$value" = 3, "pdet$target_by$selected" = "height",
      "perf$retf$t0_mode$selected" = "manual", "perf$retf$t0_manual$value" = NULL,
      "perf$addmets$which_mets$selected" = list("linvel"))),
    #A Shimadzu PDA binary file with the method file of LCQC 1.0.0 (FastChrom on, smoothing None, EP plates: loaded as
    #that version used them)
    lcd_legacy = list(file = ext("synthetic_pda.lcd"), input = "infile-file1", settings = mod(
      m100, "dimp$dataSource$selected" = "Shimadzu TXT"))
  )

  files <- c(paste0("server_modules/tab", 1:8, c("_infile_read", "_baseline_correction", "_smoothing", "_peak_detect", "_integration",
                                                   "_deconvolution", "_peak_symmetry", "_performance_metrics"), "_server.R"),
             "server_modules/settings_server.R",
             "utils/lcqc_adapter.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/info_translator.R",
             "utils/tag_utils.R", "utils/range_badges.R", "utils/peak_picker_modal.R", "utils/peak_indices_badge.R",
             "utils/empty_state.R", "utils/input_help.R", "utils/help_buttons.R", "utils/data_loading.R", "utils/decon_time.R")

  run_case <- function(name, case) {
    e <- new.env(parent = globalenv())
    for (f in files) {
      code <- readLines(file.path(app_dir, f), warn = FALSE, encoding = "UTF-8")
      code <- gsub("lcqc::bline_chang(", "bline_chang(", code, fixed = TRUE)
      code <- gsub("job$proc <- start_icf_job(args, excl_peaks)", "job$proc <- capture_icf_job(args, excl_peaks)", code, fixed = TRUE)
      suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
    }
    e$notes <- character(0); e$queue <- list(); e$calls <- list()
    e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " "))); invisible("id") }
    e$Sys.sleep <- function(...) invisible()
    #(module sessions namespace their ids; the root session of testServer() would add its own prefix)
    full_id <- function(session, id) if (!is.null(session) && !inherits(session, "MockShinySession") && is.function(session$ns)) session$ns(id) else id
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
             else if (!is.null(choices)) "<keep-or-first>" else NULL
      if (identical(val, "<keep-or-first>")) val <- list(keep = ch)
      if (!is.null(val)) push(full_id(session, inputId), val)
      invisible()
    }
    #Recorders: the arguments of each call, then the real function
    rec <- function(name, real) {
      force(name); force(real)
      function(...) {
        a <- list(...)
        e$calls[[length(e$calls) + 1]] <- list(fun = name, args = a)
        real(...)
      }
    }
    for (fn in c("chrom_width", "chrom_smooth", "chrom_skim", "chrom_asym", "chrom_tplate", "chrom_res", "chrom_pv", "chrom_retf",
                 "chrom_sepf", "chrom_addmets", "chrom_visc", "bline_als", "bline_chang", "bline_isrea", "bline_poly",
                 "read_shim", "read_andi", "read_shim_bin")) assign(fn, rec(fn, getExportedValue("lcqc", fn)), envir = e)
    read_data0 <- e$read_data
    e$read_data <- function(file_path, header, sep, dec, session, name = basename(file_path), tr = function(x) x) {
      e$calls[[length(e$calls) + 1]] <- list(fun = "read_data", args = list(file_path = file_path, header = header, sep = sep, dec = dec,
                                                                            name = name))
      read_data0(file_path, header, sep, dec, session, name = name, tr = tr)
    }
    e$chrom_detect_call <- function(params) {
      e$calls[[length(e$calls) + 1]] <- list(fun = "chrom_detect", args = params)
      do.call(lcqc::chrom_detect, params)
    }
    #(tab 6 runs chrom_icf() in a background job: its arguments are recorded with the job's plotset, nothing is run)
    e$capture_icf_job <- function(args, excl = integer(0)) {
      args$plotset <- "none"
      e$calls[[length(e$calls) + 1]] <- list(fun = "chrom_icf", args = args)
      list(is_alive = function() FALSE, read_all_output = function() "", get_result = function() stop("not run (argument capture)"))
    }
    i18n <- list(t = function(x, ...) x)
    config <- defaults
    server <- function(input, output, session) {
      sync <- reactiveValues(
        infile = reactiveValues(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
        baseline = reactiveValues(chromatogram = NULL, method = NULL, settings = list(), completed = FALSE),
        smoothing = reactiveValues(smoothing_data = NULL, completed = FALSE),
        peak_detection = reactiveValues(peak_data = NULL, completed = FALSE),
        integration = reactiveValues(completed = FALSE), deconvolution = reactiveValues(completed = FALSE),
        symmetry = reactiveValues(completed = FALSE), metrics = reactiveValues(completed = FALSE),
        reporting = reactiveValues(completed = FALSE), status_bar = reactiveValues(file_name = "-"),
        settings = reactiveValues(name = "-"))
      e$infile_read_server("infile", sync, config, i18n = i18n)
      e$baseline_correction_server("baseline", sync, config, i18n = i18n)
      e$smoothing_server("smoothing", sync, config, i18n = i18n)
      e$peak_detect_server("peak_detect", sync, input, config, i18n = i18n)
      e$integration_server("integration", sync, config, i18n = i18n)
      e$deconvolution_server("deconvolution", sync, config, i18n = i18n)
      e$peak_symmetry_server("symmetry", sync, config, i18n = i18n)
      e$performance_metrics_server("performance", sync, config, i18n = i18n)
    }
    echo <- function(session, input) {
      for (k in 1:30) {
        session$flushReact()
        if (!length(e$queue)) break
        its <- e$queue; e$queue <- list(); vals <- list()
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
      d <- tempfile("upl"); dir.create(d)
      dp <- file.path(d, paste0("0.", tools::file_ext(path)))
      file.copy(path, dp)
      data.frame(name = basename(path), size = file.size(dp), type = "", datapath = dp, stringsAsFactors = FALSE)
    }
    out <- NULL
    mods <- setdiff(names(e$get_module_names()), "rpr")
    suppressWarnings(suppressMessages(invisible(utils::capture.output(shiny::testServer(server, {
      press <- function(id) { do.call(session$setInputs, stats::setNames(list(1), id)); echo(session, input) }
      echo(session, input)
      #a fresh session (the defaults), then the method (as the Save/load dialog loads a method file)
      e$update_selected_inputs(session, defaults, mods, i18n); echo(session, input)
      cfg <- e$plate_keys_fix(e$legacy_method_fix(case$settings))
      e$update_selected_inputs(session, cfg, mods, i18n); echo(session, input)
      e$calls <- list()
      do.call(session$setInputs, stats::setNames(list(upload(case$file)), case$input)); echo(session, input)
      if (!is.null(case$blank)) {
        session$setInputs(`peak_detect-blank_file` = upload(case$blank)); echo(session, input)
      }
      press("baseline-calculate_baseline")
      press("smoothing-apply_smoothing")
      press("peak_detect-apply_peak_detection")
      press("integration-apply_integration")
      press("deconvolution-apply_deconvolution")
      if (!any(vapply(e$calls, function(x) identical(x$fun, "chrom_icf"), logical(1)))) press("deconvolution-decon_run_anyway")
      press("symmetry-apply_symmetry")
      #(the reference-peak select is rendered with the wanted peak selected once it is offered: the browser then sends it)
      ref_ui <- tryCatch(paste(as.character(output[["performance-retf_ref_ui"]]$html), collapse = ""), error = function(err) "")
      ref_sel <- regmatches(ref_ui, regexpr("<option value=\"[^\"]*\" selected>", ref_ui))
      if (length(ref_sel)) {
        session$setInputs(`performance-retf_ref` = sub("^<option value=\"([^\"]*)\".*$", "\\1", ref_sel))
        echo(session, input)
      }
      for (b in c("apply_tplate", "apply_resolution", "apply_pv", "apply_retention_factor", "apply_separation_factor", "apply_addmets")) {
        press(paste0("performance-", b))
      }
      n <- length(input[["performance-visc_which_solv"]])
      if (n) {
        do.call(session$setInputs, stats::setNames(as.list(rep(round(1 / n, 5), n)), paste0("performance-frac_", seq_len(n))))
        echo(session, input)
      }
      press("performance-visc_calc")
      det <- sync$peak_detection$outputs
      out <<- list(case = name, file = basename(case$file), blank = if (!is.null(case$blank)) basename(case$blank),
                   settings = case$settings, calls = e$calls, chrom = sync$infile$chromatogram,
                   corrected = sync$baseline$corrected_data, smoothing_params = sync$smoothing$params,
                   baseline_applied = sync$baseline$applied,
                   detect = if (!is.null(det)) list(results = list(Peak_Extents = det$results$Peak_Extents,
                                                                   Chromatogram = det$results$Chromatogram)),
                   integ_res = sync$integration$outputs$integ_res, notes = e$notes)
    })))))
    #A step's input that is an earlier step's result is stored as a token; the detection's data frames are kept
    for (i in seq_along(out$calls)) {
      a <- out$calls[[i]]$args
      if (!is.null(a$input) && is.list(a$input) && !is.null(a$input$results$Peak_Extents)) a$input <- "<prev:detect>"
      if (!is.null(a$file)) a$file <- "<file>"
      if (!is.null(a$file_path)) a$file_path <- "<file>"
      out$calls[[i]]$args <- a
    }
    out
  }

  for (nm in names(cases)) {
    t0 <- proc.time()[["elapsed"]]
    out <- run_case(nm, cases[[nm]])
    jsonlite::write_json(cases[[nm]]$settings, file.path(fx_dir, paste0("case_", nm, ".json")), auto_unbox = TRUE, null = "null",
                         digits = NA, pretty = TRUE)
    out$settings <- NULL
    saveRDS(out, file.path(fx_dir, paste0("steps_", nm, ".rds")), version = 2, compress = "xz")
    cat(sprintf("steps_%s.rds: %s (%.0f s)\n", nm, paste(vapply(out$calls, `[[`, "", "fun"), collapse = " "),
                proc.time()[["elapsed"]] - t0))
  }
}
