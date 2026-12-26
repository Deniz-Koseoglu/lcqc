# LCQC 1.5.0: the plate number from statistical moments (MOM), the plate numbers corrected for the instrument (Nc) and
# the gradient peak capacity in the tab-9 report, and the instrument's extra-column values in the database (schema 3):
# - lcqc_render() reports "MOM", "NC_USP", "NC_MOM" (whole numbers, with limits) and "Peak Capacity" (column metrics,
#   no 'ext' needed), and leaves them out when chrom_tplate() did not calculate them;
# - the settings hash leaves the new report choices out while they are off or blank (stored hashes stay valid);
# - tab 9 offers them as optional boxes (off by default), names a ticked one that was not calculated and leaves it out
#   of the report with a message;
# - tab 8 takes the extra-column values of an instrument from the database and saves measured ones to one.
# Bundled data and a temporary database only.

p7_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))
p7_flat <- function(f) gsub("[[:space:]  ]+", " ", paste(pdftools::pdf_text(f), collapse = " "))

#Detection, integration and plate numbers (USP, MOM; corrected for an instrument; with a gradient time) of simlc1
p7_inputs <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      d <- lcqc::simlc1
      det <- p7_q(chrom_detect(d, vars = colnames(d)[1:2]))
      pe <- det$results$Peak_Extents; tb <- table(pe$group)
      resolved <- pe$peak[pe$group %in% names(tb)[tb == 1]]
      ints <- p7_q(chrom_skim(det))
      cache <<- list(det = det, resolved = resolved, plot = ints$plot,
        tpl = p7_q(chrom_tplate(det, method = c("USP", "MOM"), len = 250, dp = 5, t0 = 1, t0_mode = "manual",
                                ec_vol = 10, ec_var = 4, flow = 1, tg = 20)),
        tpl_plain = p7_q(chrom_tplate(det, method = "USP", len = 250, dp = 5, t0 = 1, t0_mode = "manual")))
    }
    cache
  }
})

test_that("lcqc_render reports MOM, Nc (USP), Nc (MOM) and the peak capacity, and leaves them out when not calculated", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- p7_inputs(); skip_if(length(I$resolved) < 3, "too few resolved peaks")
  pk <- utils::head(I$resolved, 3)
  expect_true(all(c("N_MOM", "Nc_USP", "Nc_MOM") %in% colnames(I$tpl$results)))
  expect_true(is.data.frame(I$tpl$pcap))
  d <- withr::local_tempdir()
  f <- p7_q(lcqc_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = c("USP", "MOM", "NC_USP", "NC_MOM"),
                        spec = list(NC_USP = ">1000", MOM = ">= 500"), exmets = "Peak Capacity", expath = d))
  expect_true(file.exists(f))
  #(the unknown metric names are refused as before)
  expect_error(p7_q(lcqc_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = "NC_XYZ", expath = d)), "must be one or more of")
  #without them in 'tpl' they are left out like the other metrics; only they: no metrics
  #(another folder: a report is named by the second it was made in)
  d2 <- withr::local_tempdir()
  f2 <- p7_q(lcqc_render(tpl = I$tpl_plain, cplot = I$plot, which_pks = pk, mets = c("USP", "MOM", "NC_USP"),
                         exmets = "Peak Capacity", expath = d2))
  expect_true(file.exists(f2))
  expect_error(p7_q(lcqc_render(tpl = I$tpl_plain, cplot = I$plot, which_pks = pk, mets = c("MOM", "NC_MOM"), expath = d)),
               class = "lcqc_report_no_metrics")
  skip_if_not_installed("pdftools")
  tx <- p7_flat(f)
  r <- I$tpl$results[match(pk, I$tpl$results$peak), ]
  #whole numbers with a thousands separator, as the other plate numbers
  for (v in c(r$N_MOM, r$Nc_USP, r$Nc_MOM)) if (is.finite(v)) expect_match(tx, format(round(v), big.mark = ",", trim = TRUE), fixed = TRUE)
  expect_match(tx, "(MOM)", fixed = TRUE)
  expect_match(tx, "> 1,000", fixed = TRUE)
  expect_match(tx, "≥ 500", fixed = TRUE)
  #the peak capacity with the column metrics, as a whole number
  expect_match(tx, "Column-Specific Metrics", fixed = TRUE)
  expect_match(tx, "Peak Capacity", fixed = TRUE)
  expect_match(tx, format(round(I$tpl$pcap$pcap), trim = TRUE), fixed = TRUE)
  tx2 <- p7_flat(f2)
  expect_false(grepl("MOM", tx2, fixed = TRUE)); expect_false(grepl("Peak Capacity", tx2, fixed = TRUE))
  expect_false(grepl("Column-Specific Metrics", tx2, fixed = TRUE))
  #the column heading N with a subscript c (tangent translated like the other plate numbers)
  expect_identical(deparse(.rpt_met_head("NC_USP", .rpt_labels("en"))), deparse(quote(italic(N)[c] ~ "(" * "USP" * ")")))
  expect_identical(deparse(.rpt_met_head("NC_TAN", .rpt_labels("tr"))), deparse(quote(italic(N)[c] ~ "(" * "teğet" * ")")))
})

test_that("the Quarto engine heads the corrected plate numbers Nc (USP), Nc (MOM) and prints the peak capacity", {
  skip_on_cran(); skip_unless_full_tests()
  for (p in c("quarto", "flextable", "tibble", "knitr", "glue", "ggpubr", "fs", "magick", "pdftools")) skip_if_not_installed(p)
  skip_if(is.null(tryCatch(quarto::quarto_path(), error = function(e) NULL)), "Quarto is not installed")
  I <- p7_inputs(); skip_if(length(I$resolved) < 3, "too few resolved peaks")
  d <- withr::local_tempdir()
  f <- p7_q(lcqc_render(tpl = I$tpl, cplot = I$plot, which_pks = utils::head(I$resolved, 3), engine = "quarto",
                        mets = c("USP", "MOM", "NC_USP", "NC_MOM"), exmets = "Peak Capacity", spec = list(NC_USP = ">5000"),
                        expath = d))
  tx <- p7_flat(f)
  # (1.5.0 printed the column names: "N (NC_USP)")
  expect_false(grepl("NC_", tx, fixed = TRUE))
  expect_match(tx, "N (MOM)", fixed = TRUE)
  expect_match(tx, "N c (USP)", fixed = TRUE)
  expect_match(tx, "N c (MOM)", fixed = TRUE)
  expect_match(tx, paste("Peak Capacity", round(I$tpl$pcap$pcap)), fixed = TRUE)
})

test_that("the settings hash leaves the new report choices out while they are off or blank", {
  cfg <- jsonlite::read_json(system.file("shiny-app", "config", "default_settings.json", package = "lcqc"))
  skip_if(is.null(cfg$rpr), "app settings not found")
  old <- cfg
  for (f in c("metric_MOM", "spec_MOM", "metric_NC_USP", "spec_NC_USP", "metric_NC_MOM", "spec_NC_MOM", "add_pcap")) {
    expect_true(f %in% names(cfg$rpr), info = f)
    old$rpr[[f]] <- NULL
  }
  expect_identical(lcqc_settings_hash(cfg), lcqc_settings_hash(old))
  on <- cfg; on$rpr$metric_NC_USP <- TRUE
  expect_false(identical(lcqc_settings_hash(on), lcqc_settings_hash(old)))
  pc <- cfg; pc$rpr$add_pcap <- TRUE
  expect_false(identical(lcqc_settings_hash(pc), lcqc_settings_hash(old)))
  #(a specification text counts in the full hash, and is left out of the named method match like the others)
  sp <- cfg; sp$rpr$spec_MOM <- ">5000"
  expect_false(identical(lcqc_settings_hash(sp), lcqc_settings_hash(old)))
  expect_identical(.lcqc_settings_hash_core(sp), .lcqc_settings_hash_core(old))
  #(NULL, as a box not drawn yet saves it, is off too)
  nl <- cfg; nl$rpr["metric_MOM"] <- list(NULL)
  expect_identical(lcqc_settings_hash(nl), lcqc_settings_hash(old))
})

#The Report tab's server, as test-report.R builds it
p7_rep_env <- function() {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "ggplot2", "shinyFiles", "jsonlite", "pdftools")) skip_if_not_installed(p)
  dir <- system.file("shiny-app", package = "lcqc"); skip_if(!nzchar(dir), "Shiny app files not found")
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(shinyFiles) }))
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R", "utils/help_buttons.R",
              "utils/empty_state.R", "utils/info_translator.R", "utils/peak_indices_badge.R", "utils/peak_picker_modal.R",
              "server_modules/tab9_report_server.R")) {
    code <- readLines(file.path(dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$dir <- dir; e$notes <- character(0)
  e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$updateTextInput <- function(...) invisible()
  e$updateSelectInput <- function(...) invisible()
  e$shinyDirChoose <- function(...) invisible()
  e
}

test_that("tab 9: MOM, Nc (USP), Nc (MOM) and the peak capacity are optional boxes; one not calculated is named and left out (app)", {
  e <- p7_rep_env()
  I <- p7_inputs(); det <- I$det
  skip_if(length(I$resolved) < 3, "too few resolved peaks"); pk <- utils::head(I$resolved, 3)
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE, metadata = list()),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = FALSE, outputs = NULL),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl))
  cfg <- jsonlite::read_json(file.path(e$dir, "config", "default_settings.json"))
  d <- withr::local_tempdir()
  args <- list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x))
  p7_q(shiny::testServer(e$report_server, args = args, {
    session$flushReact()
    #off by default, with their descriptions
    for (m in c("MOM", "NC_USP", "NC_MOM")) {
      h <- paste(as.character(output[[paste0("metric_", m, "_ui")]]$html), collapse = "")
      expect_false(grepl("checked", h, fixed = TRUE), info = m)
    }
    expect_match(paste(as.character(output$metric_MOM_ui$html), collapse = ""), "N = M1² / M2", fixed = TRUE)
    expect_match(paste(as.character(output$metric_NC_USP_ui$html), collapse = ""), "column alone", fixed = TRUE)
    expect_false(grepl("checked", paste(as.character(output$add_pcap_ui$html), collapse = ""), fixed = TRUE))
    l <- list(which_chart = "Peak Integration", peak_indices = paste(pk, collapse = ","), pnms = "", pconcs = "", tpars_unitc = "ppm",
              add_addmets = FALSE, add_tpa = FALSE, asprat = 0.4, asprat_tpa = 0.55, fontsize = 10, expath = d)
    for (t in c("dnum", "oper", "sn", "pn", "desc", "bn", "mp", "sp", "bp", "flow", "temp", "inj")) l[[paste0("tpars_", t)]] <- ""
    for (m in c("USP", "TAN", "AH", "S5", "EMG", "As", "Tf", "SN", "NM", "RRT", "K", "RS")) { l[[paste0("metric_", m)]] <- m == "USP"; l[[paste0("spec_", m)]] <- "" }
    l$metric_MOM <- l$metric_NC_USP <- l$metric_NC_MOM <- TRUE
    l$spec_MOM <- ""; l$spec_NC_USP <- ">1000"; l$spec_NC_MOM <- ""
    l$add_pcap <- TRUE
    do.call(session$setInputs, l)
    #in the order of the table: the plate numbers, then the new ones
    expect_identical(selected_metrics(), c("USP", "MOM", "NC_USP", "NC_MOM"))
    expect_identical(metrics_spec()$NC_USP, rep(">1000", 3))
    expect_identical(selected_additional_metrics(), "Peak Capacity")
    expect_null(output$new_plate_note_ui$html)
    session$setInputs(generate_report = 1L)
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- p7_flat(f[1])
    for (s in c("(MOM)", "(USP)", "> 1,000", "Peak Capacity")) expect_match(tx, s, fixed = TRUE)
    unlink(f)
    #results without them: named under the boxes, left out of the report with a message (USP stays)
    sync$metrics$tplate_outputs <- I$tpl_plain
    session$flushReact()
    note <- paste(as.character(output$new_plate_note_ui$html), collapse = "")
    expect_match(note, "MOM, Nc (USP), Nc (MOM)", fixed = TRUE)
    expect_match(paste(as.character(output$pcap_note_ui$html), collapse = ""), "Gradient Time", fixed = TRUE)
    e$notes <- character(0)
    session$setInputs(generate_report = 2L)
    expect_true(any(grepl("left out of the report: MOM, Nc (USP), Nc (MOM)", e$notes, fixed = TRUE)))
    expect_true(any(grepl("peak capacity was not calculated", e$notes, fixed = TRUE)))
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- p7_flat(f[1])
    expect_false(grepl("MOM", tx, fixed = TRUE)); expect_false(grepl("Peak Capacity", tx, fixed = TRUE))
    expect_match(tx, "N (USP)", fixed = TRUE)
  }))
})

test_that("tab 8: extra-column values are taken from an instrument of the database and saved to one (schema 3)", {
  e <- db_app_test_env()
  db_test_local()
  for (p in c("shinyhelper", "plotly", "DT", "ggplot2")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shinyhelper); library(plotly); library(DT) }))
  for (f in c("utils/messages.R", "utils/range_badges.R", "utils/help_buttons.R", "utils/empty_state.R", "utils/info_translator.R",
              "utils/peak_indices_badge.R", "utils/peak_picker_modal.R", "utils/lcqc_adapter.R", "utils/decon_time.R",
              "server_modules/tab8_performance_metrics_server.R")) {
    p <- file.path(shiny_app_dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  db <- local_test_db()
  ins1 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1", match_text = "Nexera", ec_volume_ul = 12, ec_variance_ul2 = 4.5,
                                                        ec_flow_ml_min = 1, ec_measured_on = "2026-12-20"))
  ins2 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-2"))
  notes <- character(0); modals <- list(); upd <- list()
  e$showNotification <- function(ui, ...) { notes <<- c(notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$showModal <- function(ui, ...) { modals[[length(modals) + 1L]] <<- ui; invisible() }
  e$removeModal <- function(...) invisible()
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) { upd[[inputId]] <<- value; invisible() }
  sync <- create_mock_sync()
  shiny::isolate(sync$infile$metadata <- list(instrument_name = "Nexera LC-40"))
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  shiny::testServer(e$performance_metrics_server, args = list(sync = sync, config = cfg, i18n = db_test_tr), {
    #without a database: no buttons (the app makes the database state before the outputs are drawn)
    e$db_app_init(session, i18n = db_test_tr)
    session$flushReact()
    expect_false(grepl("tplate_ec_from_db", paste(as.character(output$tplate_ec_db_ui$html), collapse = ""), fixed = TRUE))
    p3_open(e, session, db)
    expect_match(paste(as.character(output$tplate_ec_db_ui$html), collapse = ""), "tplate_ec_from_db", fixed = TRUE)
    #from an instrument: only those with values are offered, the file's instrument preselected
    session$setInputs(tplate_ec_from_db = 1)
    m <- paste(as.character(modals[[length(modals)]]), collapse = "")
    expect_match(m, "HPLC-1", fixed = TRUE)
    expect_false(grepl("HPLC-2", m, fixed = TRUE))
    expect_match(m, paste0('value="', ins1, '" selected'), fixed = TRUE)
    session$setInputs(tplate_ec_ins = as.character(ins1), tplate_ec_use = 1)
    expect_identical(c(upd$tplate_ec_vol, upd$tplate_ec_var), c(12, 4.5))
    expect_true(any(grepl("Extra-column values of HPLC-1 entered", notes, fixed = TRUE)))
    #saving needs a variance
    notes <<- character(0)
    session$setInputs(tplate_ec_vol = 8, tplate_ec_var = NA, addmets_flow = 0.5, tplate_ec_to_db = 1)
    expect_true(any(grepl("Enter the extra-column variance first", notes, fixed = TRUE)))
    #saved to another instrument, with the flow rate and the date
    session$setInputs(tplate_ec_var = 2.5, tplate_ec_to_db = 2)
    m <- paste(as.character(modals[[length(modals)]]), collapse = "")
    expect_match(m, "HPLC-2", fixed = TRUE)
    expect_match(m, "Extra-column volume 8 µL, variance 2.5 µL².", fixed = TRUE)
    session$setInputs(tplate_ec_save_ins = as.character(ins2), tplate_ec_save_flow = 0.5, tplate_ec_save_on = as.Date("2026-12-25"),
                      tplate_ec_save = 1)
    v <- lcqc_db_instrument_dispersion(db, ins2)
    expect_identical(c(v$ec_vol, v$ec_var, v$flow), c(8, 2.5, 0.5))
    expect_identical(v$measured_on, "2026-12-25")
    #(the values it replaces are shown when the instrument already has some)
    session$setInputs(tplate_ec_save_ins = as.character(ins1))
    expect_match(paste(as.character(output$tplate_ec_save_old$html), collapse = ""), "Replaces the values saved for it", fixed = TRUE)
  })
})
