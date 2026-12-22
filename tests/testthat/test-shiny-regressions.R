# Regression tests for the Shiny app fixes of fix round 2 (APP lane): reading files in tab 1, the reading
# adapter (inst/shiny-app/utils/lcqc_adapter.R and data_loading.R) and the tab-4 detection messages.
# The tab-1 module runs under shiny::testServer (no browser). A stand-in for the browser sends the values of
# update*Input() back to the server as input changes, as a browser does. Only synthetic data are used: the
# example files in inst/extdata and files made by the test helpers.

skip_unless_full_tests()

# --- harness ------------------------------------------------------------------------------------------

fix2_app_dir <- function() {
  d <- system.file("shiny-app", package = "lcqc")
  if (!nzchar(d) || !dir.exists(d)) skip("Shiny app files not found")
  d
}

# Evaluate quietly (the readers print progress; no warnings)
fix2_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

# The app's utilities and the tab-1 module, evaluated in their own environment (their source() lines are
# left out; everything they source is loaded here), with stand-ins for the browser and the notifications.
fix2_app_env <- function() {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT")) skip_if_not_installed(p)
  suppressPackageStartupMessages({ library(shiny); library(shinyhelper); library(plotly); library(DT) })
  dir <- fix2_app_dir()
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/empty_state.R", "utils/data_loading.R", "utils/lcqc_adapter.R",
              "server_modules/tab1_infile_read_server.R")) {
    p <- file.path(dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list(); e$updates <- list()
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value)
    invisible()
  }
  # A select takes the 'selected' value when it is one of the choices, else its first choice
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
    e$updates[[length(e$updates) + 1]] <- list(id = inputId, choices = choices, selected = selected)
    ch <- unname(choices)
    val <- if (!is.null(selected) && (is.null(choices) || selected %in% ch)) selected else if (length(ch)) ch[1] else NULL
    if (!is.null(val)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = val)
    invisible()
  }
  e
}

# Module arguments; 'i18n' may be replaced to check that messages are translated
fix2_args <- function(i18n = list(t = function(x) x)) {
  sync <- shiny::reactiveValues(
    infile = shiny::reactiveValues(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
    baseline = shiny::reactiveValues(completed = FALSE), smoothing = shiny::reactiveValues(completed = FALSE),
    peak_detection = shiny::reactiveValues(completed = FALSE), status_bar = shiny::reactiveValues(file_name = "-"))
  config <- jsonlite::read_json(file.path(fix2_app_dir(), "config", "default_settings.json"))
  list(sync = sync, config = config, i18n = i18n)
}

# Browser stand-in: apply the values sent by update*Input() (only those that change the input), until quiet
fix2_echo <- function(e, session, input) {
  for (k in 1:20) {
    session$flushReact()
    if (!length(e$queue)) break
    its <- e$queue; e$queue <- list(); vals <- list()
    for (it in its) vals[[it$id]] <- it$value
    vals <- vals[vapply(names(vals), function(n) !identical(input[[n]], vals[[n]]), logical(1))]
    if (length(vals)) do.call(session$setInputs, vals)
  }
  session$flushReact()
}

# The settings of a fresh session (defaults of the app's config, Instrument File data source)
fix2_init <- function(e, session, input, source = "Shimadzu TXT", mode = "lc") {
  session$setInputs(dataSource = source, mode = mode, ptable = TRUE, simtable = TRUE, pnames = TRUE, pcas = TRUE,
                    metadata = TRUE, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                    pda_wavelengths = "", ms_mz = "", showAnnotations = TRUE,
                    shim_trange_lower = NA, shim_trange_upper = NA,
                    csvHeader = TRUE, csvSep = ",", csvDecsep = ".", csv_trange_lower = NA, csv_trange_upper = NA)
  fix2_echo(e, session, input)
  e$notes <- character(0)
}

# A fileInput value, as Shiny gives it: the file is copied to a new temporary folder as "0.<ext>"
fix2_upload <- function(path, name = basename(path)) {
  d <- tempfile("upl"); dir.create(d)
  dp <- file.path(d, paste0("0.", tools::file_ext(path)))
  file.copy(path, dp)
  data.frame(name = name, size = file.size(dp), type = "", datapath = dp, stringsAsFactors = FALSE)
}

fix2_csv <- function(t, y = sin(t) + 2, sep = ",", dec = ".") {
  f <- tempfile(fileext = ".csv")
  utils::write.table(data.frame(Time = t, Signal = y), f, sep = sep, dec = dec, row.names = FALSE, quote = FALSE)
  f
}

ex_file <- function(name) {
  f <- system.file("extdata", name, package = "lcqc")
  if (!nzchar(f)) skip(paste("example file", name, "not installed"))
  f
}

# --- V08 / V10 / V42: chromatogram and peak-table choice ------------------------------------------

test_that("A new file opens on its first chromatogram and that chromatogram's peak table; same-file edits keep the choice (V08, V10, V42)", {
  e <- fix2_app_env()
  f <- ex_file("synthetic_pda.lcd")
  ref <- fix2_q(read_shim_bin(f))
  chn <- names(ref$chromatogram); ptn <- names(ref$ptable)
  skip_if(length(chn) < 2 || length(ptn) < 2)
  rt <- ref$chromatogram[[1]][[1]]
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input)
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    expect_equal(input$chromatogramChoice, chn[1])
    expect_equal(input$peakTableChoice, ptn[1])
    # the user picks the second chromatogram and table; an RT-window and a wavelength edit keep them
    session$setInputs(chromatogramChoice = chn[2], peakTableChoice = ptn[2]); fix2_echo(e, session, input)
    session$setInputs(shim_trange_upper = round(stats::median(rt), 3)); fix2_echo(e, session, input)
    expect_equal(input$chromatogramChoice, chn[2])
    expect_equal(shim_chrom_sel(), chn[2])
    expect_equal(input$peakTableChoice, ptn[2])
    # another upload (here the same file again): its first chromatogram with its own table
    session$setInputs(shim_trange_upper = NA); fix2_echo(e, session, input)
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    expect_equal(input$chromatogramChoice, chn[1])
    expect_equal(shim_chrom_sel(), chn[1])
    expect_equal(input$peakTableChoice, ptn[1])
    expect_identical(sync$infile$chromatogram, shim_data()$chromatogram[[chn[1]]])

    # pairing rules for a chromatogram and its peak table
    pt <- c("Peak Table(Detector A Channel 1)", "Peak Table(PDA-Ch1): 254 nm", "Peak Table(PDA-Ch2): 280 nm",
            "Peak Table(PDA-Ch3): 250 nm", "Peak Table(PDA-Ch4): 250 nm (processed: i-DReC/i-PDeA II)")
    expect_equal(shim_ptable_for("280", pt), pt[3])
    expect_equal(shim_ptable_for("254", rev(pt)), pt[2])
    expect_equal(shim_ptable_for("Detector A Channel 1", rev(pt)), pt[1])
    expect_equal(shim_ptable_for("250 (PDA-Ch4)", pt), pt[5])
    expect_equal(shim_ptable_for("250 (PDA-Ch3)", pt), pt[4])
    expect_equal(shim_ptable_for("254 (Detector A-Ch1)", c("Peak Table(PDA-Ch1): 254 nm", "Peak Table(Detector A): 254 nm")),
                 "Peak Table(Detector A): 254 nm")
    # a chromatogram without a peak table of its own gets none (fix round 4, E05)
    expect_equal(shim_ptable_for("Max Plot", pt), shim_no_ptable)
    expect_equal(shim_ptable_for("Chromatogram", "Peak Table(Ch1)"), "Peak Table(Ch1)")
  }))
})

# --- V59 / V60: the chromatogram passed to the other tabs -----------------------------------------

test_that("The other tabs get the chromatogram tab 1 shows, without any plot being drawn, and nothing after a failed read (V59, V60)", {
  e <- fix2_app_env()
  f <- ex_file("synthetic_pda.lcd")
  ref <- fix2_q(read_shim_bin(f))
  chn <- names(ref$chromatogram)
  rt <- ref$chromatogram[[1]][[1]]
  win <- round(stats::quantile(rt, c(0.25, 0.75), names = FALSE), 3)
  csvf <- fix2_csv(seq(0, 10, by = 0.01))
  d <- tempfile("dmg"); dir.create(d)
  bad <- file.path(d, "damaged.lcd")
  writeBin(readBin(f, "raw", n = floor(file.size(f) * 0.6)), bad)
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input)
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    expect_true(isTRUE(sync$infile$completed))
    expect_identical(sync$infile$chromatogram, ref$chromatogram[[chn[1]]])
    # the RT window (set while no plot is shown) reaches the other tabs at once
    session$setInputs(shim_trange_lower = win[1], shim_trange_upper = win[2]); fix2_echo(e, session, input)
    expect_identical(sync$infile$chromatogram, fix2_q(read_shim_bin(f, trange = win))$chromatogram[[chn[1]]])
    session$setInputs(chromatogramChoice = chn[2]); fix2_echo(e, session, input)
    expect_identical(sync$infile$chromatogram, fix2_q(read_shim_bin(f, trange = win))$chromatogram[[chn[2]]])
    # a later step's result no longer applies to a changed chromatogram
    sync$peak_detection$completed <- TRUE
    session$setInputs(chromatogramChoice = chn[1]); fix2_echo(e, session, input)
    expect_false(isTRUE(sync$peak_detection$completed))
    # data source without a file: nothing to analyse
    session$setInputs(dataSource = "CSV File"); fix2_echo(e, session, input)
    expect_null(sync$infile$chromatogram)
    expect_false(isTRUE(sync$infile$completed))
    session$setInputs(csvFile = fix2_upload(csvf)); fix2_echo(e, session, input)
    expect_equal(names(sync$infile$chromatogram), c("Time", "Signal"))
    expect_equal(nrow(sync$infile$chromatogram), 1001)
    session$setInputs(dataSource = "Shimadzu TXT"); fix2_echo(e, session, input)
    expect_identical(sync$infile$chromatogram, fix2_q(read_shim_bin(f, trange = win))$chromatogram[[chn[1]]])
    # a damaged file: an error is shown and the previous file's data are no longer passed on
    e$notes <- character(0)
    session$setInputs(file1 = fix2_upload(bad)); fix2_echo(e, session, input)
    expect_null(sync$infile$chromatogram)
    expect_false(isTRUE(sync$infile$completed))
    expect_match(e$notes, "[error] 'damaged.lcd' is truncated or damaged", fixed = TRUE, all = FALSE)
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    expect_true(isTRUE(sync$infile$completed))
    expect_false(is.null(sync$infile$chromatogram))
  }))
})

test_that("The CSV time and intensity columns chosen are passed on first, and a failed CSV read passes nothing on (V59, V60)", {
  e <- fix2_app_env()
  f <- fix2_csv(seq(0, 5, by = 0.01))
  bad <- tempfile(fileext = ".csv"); writeLines(c("a;b", "x;y", "1;2"), bad)
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix2_upload(f)); fix2_echo(e, session, input)
    expect_equal(names(sync$infile$chromatogram), c("Time", "Signal"))
    session$setInputs(timeColumn = "Signal", intensityColumn = "Time"); fix2_echo(e, session, input)
    expect_equal(names(sync$infile$chromatogram), c("Signal", "Time"))
    session$setInputs(csvFile = fix2_upload(bad)); fix2_echo(e, session, input)
    expect_null(sync$infile$chromatogram)
    expect_false(isTRUE(sync$infile$completed))
  }))
})

# --- V29: CSV column selects after a language switch ------------------------------------------------

test_that("The CSV Time / Intensity selects keep their columns and choice after a language switch (V29)", {
  e <- fix2_app_env()
  f <- fix2_csv(seq(0, 5, by = 0.01))
  lang <- shiny::reactiveVal("en")
  i18n <- list(t = function(x) {
    l <- tryCatch(lang(), error = function(err) shiny::isolate(lang()))
    if (identical(l, "en")) x else paste0("[", l, "] ", x)
  })
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(i18n), {
    fix2_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix2_upload(f)); fix2_echo(e, session, input)
    session$setInputs(timeColumn = "Signal", intensityColumn = "Time"); fix2_echo(e, session, input)
    lang("tr"); fix2_echo(e, session, input)
    html_t <- as.character(output$timeColumn_ui$html)
    html_i <- as.character(output$intensityColumn_ui$html)
    expect_match(html_t, "[tr] Time Column", fixed = TRUE)
    expect_match(html_t, '<option value="Signal" selected>', fixed = TRUE)
    expect_match(html_t, '<option value="Time">', fixed = TRUE)
    expect_match(html_i, '<option value="Time" selected>', fixed = TRUE)
    expect_equal(nrow(sync$infile$chromatogram), 501)
  }))
})

# --- V30 / V31 / V32 / V35: RT windows -----------------------------------------------------------------

test_that("A typed RT limit is kept across files even when it equals a later file's start or end (V30, V31)", {
  e <- fix2_app_env()
  a <- fix2_csv(seq(0, 25, by = 0.01)); b <- fix2_csv(seq(2.5, 90, by = 0.01))
  c10 <- fix2_csv(seq(0, 10, by = 0.01)); c20 <- fix2_csv(seq(2.5, 20, by = 0.01)); c30 <- fix2_csv(seq(0, 30, by = 0.01))
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input, source = "CSV File")
    # V30: typed 2.5 / 20, a file starting at 2.5, then only the upper box edited
    session$setInputs(csvFile = fix2_upload(a)); fix2_echo(e, session, input)
    session$setInputs(csv_trange_lower = 2.5, csv_trange_upper = 20); fix2_echo(e, session, input)
    session$setInputs(csvFile = fix2_upload(b)); fix2_echo(e, session, input)
    session$setInputs(csv_trange_upper = 30); fix2_echo(e, session, input)
    expect_equal(csv_rt_user(), c(2.5, 30))
    session$setInputs(csvFile = fix2_upload(a)); fix2_echo(e, session, input)
    expect_equal(range(sync$infile$chromatogram$Time), c(2.5, 25))
    expect_equal(input$csv_trange_lower, 2.5)
    # V31: typed lower 2.5; a file starting at 2.5 whose upper end is filled in; then a file from 0
    session$setInputs(csv_trange_lower = NA, csv_trange_upper = NA); fix2_echo(e, session, input)
    session$setInputs(csvFile = fix2_upload(c10)); fix2_echo(e, session, input)
    session$setInputs(csv_trange_lower = 2.5); fix2_echo(e, session, input)
    session$setInputs(csvFile = fix2_upload(c20)); fix2_echo(e, session, input)
    expect_equal(csv_rt_user(), c(2.5, NA))
    e$notes <- character(0)
    session$setInputs(csvFile = fix2_upload(c30)); fix2_echo(e, session, input)
    expect_equal(range(sync$infile$chromatogram$Time), c(2.5, 30))
    expect_match(e$notes, "limits are applied to this file", fixed = TRUE, all = FALSE)
  }))
})

test_that("The 'limits are applied' notice is given when a file is loaded, not on later re-reads of it (V32)", {
  e <- fix2_app_env()
  f <- ex_file("synthetic_pda.lcd")
  rt <- fix2_q(read_shim_bin(f))$chromatogram[[1]][[1]]
  up <- round(stats::median(rt), 3)
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input)
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    session$setInputs(shim_trange_upper = up); fix2_echo(e, session, input)
    session$setInputs(pda_wavelengths = "260"); fix2_echo(e, session, input)
    session$setInputs(ptable = FALSE); fix2_echo(e, session, input)
    expect_false(any(grepl("limits are applied", e$notes, fixed = TRUE)))
    expect_true(max(sync$infile$chromatogram[[1]]) <= up)
    # a new file with the window in force: told once
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    expect_equal(sum(grepl("limits are applied", e$notes, fixed = TRUE)), 1)
  }))
})

test_that("An RT limit sent in the same message as a read-option change is applied (V35)", {
  e <- fix2_app_env()
  f <- ex_file("synthetic_fid.gcd")
  rt <- fix2_q(read_shim_bin(f))$chromatogram[[1]][[1]]
  lo <- round(stats::median(rt), 3)
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input, mode = "fid")
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    session$setInputs(ptable = FALSE); fix2_echo(e, session, input)
    session$setInputs(ptable = TRUE, shim_trange_lower = lo); fix2_echo(e, session, input)
    expect_equal(rt_user(), c(lo, NA))
    expect_equal(input$shim_trange_lower, lo)
    expect_identical(sync$infile$chromatogram, fix2_q(read_shim_bin(f, trange = c(lo, Inf)))$chromatogram[[1]])
  }))
})

# --- V33 / V67: Shimadzu ASCII exports -----------------------------------------------------------------

test_that("A UTF-16 (Unicode) ASCII export is recognised and read in its mode (V33)", {
  e <- fix2_app_env()
  src <- ex_file("exlc_shim1.txt")
  u16 <- tempfile(fileext = ".txt")
  txt <- readLines(src, warn = FALSE)
  con <- file(u16, "wb")
  writeBin(as.raw(c(0xFF, 0xFE)), con)
  writeBin(iconv(paste0(paste(txt, collapse = "\r\n"), "\r\n"), "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]], con)
  close(con)
  expect_equal(e$detect_shimadzu_mode(u16), "lc")
  expect_equal(e$detect_shimadzu_mode(src), "lc")
  ref <- fix2_q(read_shim(src, mode = "lc"))
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input, mode = "fid")
    session$setInputs(file1 = fix2_upload(u16)); fix2_echo(e, session, input)
    expect_equal(input$mode, "lc")
    expect_equal(names(shim_data()$chromatogram), names(ref$chromatogram))
    expect_equal(nrow(sync$infile$chromatogram), nrow(ref$chromatogram[[1]]))
  }))
})

test_that("An ASCII export is read once on upload, in the mode detected from it (V67)", {
  e <- fix2_app_env()
  src <- ex_file("exlc_shim1.txt")
  e$n_read <- 0
  e$read_shim <- function(...) { e$n_read <- e$n_read + 1; lcqc::read_shim(...) }
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input, mode = "fid")
    session$setInputs(file1 = fix2_upload(src)); fix2_echo(e, session, input)
    expect_equal(e$n_read, 1)
    expect_equal(input$mode, "lc")
    expect_true(length(shim_data()$chromatogram) >= 1)
    # a mode the user then chooses is used
    session$setInputs(mode = "fid"); fix2_echo(e, session, input)
    expect_equal(shim_read_mode(), "fid")
  }))
})

# --- V34 / V68: placeholders ------------------------------------------------------------------------

test_that("The peak-table placeholder says why there is no table, also after a re-render (V34)", {
  e <- fix2_app_env()
  f <- ex_file("synthetic_pda.lcd")
  q <- ex_file("synthetic_ms.qgd")
  last_pt <- function() {
    u <- Filter(function(x) identical(x$id, "peakTableChoice"), e$updates)
    names(u[[length(u)]]$choices)
  }
  lang <- shiny::reactiveVal("en")
  i18n <- list(t = function(x) {
    l <- tryCatch(lang(), error = function(err) shiny::isolate(lang()))
    if (identical(l, "en")) x else paste0("[", l, "] ", x)
  })
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(i18n), {
    fix2_init(e, session, input)
    invisible(output$peakTableChoice_ui)  # rendered once, as at startup
    session$setInputs(file1 = fix2_upload(f)); fix2_echo(e, session, input)
    session$setInputs(ptable = FALSE); fix2_echo(e, session, input)
    expect_equal(last_pt(), "Peak tables not retrieved (Extract Peak Table is off)")
    # a language switch re-renders the select: it keeps the (translated) placeholder
    lang("tr"); fix2_echo(e, session, input)
    expect_match(as.character(output$peakTableChoice_ui$html), "[tr] Peak tables not retrieved (Extract Peak Table is off)", fixed = TRUE)
    expect_equal(last_pt(), "[tr] Peak tables not retrieved (Extract Peak Table is off)")
    session$setInputs(ptable = TRUE, file1 = fix2_upload(q)); fix2_echo(e, session, input)
    expect_equal(last_pt(), "[tr] No peak table in this file")
    lang("ru"); fix2_echo(e, session, input)
    expect_match(as.character(output$peakTableChoice_ui$html), "[ru] No peak table in this file", fixed = TRUE)
  }))
})

test_that("Texts the readers return in place of data are not listed as peak names or similarity entries (V68)", {
  e <- fix2_app_env()
  q <- ex_file("synthetic_ms.qgd")
  expect_true(e$is_reader_placeholder("No peak table was found."))
  expect_false(e$is_reader_placeholder("Limonene"))
  expect_false(e$is_reader_placeholder(c("No peak table was found.", "Limonene")))
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input, mode = "gcms")
    session$setInputs(file1 = fix2_upload(q)); fix2_echo(e, session, input)
    pn <- as.character(output$infile_pnames$html)
    st <- as.character(output$infile_simtable$html)
    expect_match(pn, "No peak names data available.", fixed = TRUE)
    expect_match(st, "No similarity table data available.", fixed = TRUE)
    expect_false(grepl("<li>", pn, fixed = TRUE) || grepl("<li>", st, fixed = TRUE))
  }))
})

# --- V63 / V64 / V79: messages for files that cannot be read -----------------------------------------

test_that("A plain table chosen as instrument file, and errors while reading, give translatable messages (V63, V79)", {
  e <- fix2_app_env()
  tab <- tempfile(fileext = ".txt")
  writeLines(c("Time\tSignal", paste(seq(0, 1, 0.1), round(sin(seq(0, 1, 0.1)), 4), sep = "\t")), tab)
  expect_equal(chrom_format(tab), "delim")
  i18n <- list(t = function(x) paste0("<", x, ">"))
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(i18n), {
    fix2_init(e, session, input)
    session$setInputs(file1 = fix2_upload(tab, name = "table.txt")); fix2_echo(e, session, input)
    expect_match(e$notes, "[error] <'table.txt' is not a supported instrument file.", fixed = TRUE, all = FALSE)
    expect_match(e$notes, "choose the 'CSV File' data source.>", fixed = TRUE, all = FALSE)
    expect_null(sync$infile$chromatogram)
  }))
  # other read errors: translated prefix, then the reader's message with the user's file name
  e$notes <- character(0)
  r <- e$ad_read_shim(file = file.path(tempdir(), "missing.lcd"), ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE,
                      metadata = TRUE, mode = "lc", sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                      trange = NA, session = NULL, name = "My run.lcd", tr = function(x) paste0("<", x, ">"))
  expect_null(r)
  expect_match(e$notes, "[error] <Error reading instrument file:> ", fixed = TRUE, all = FALSE)
})

test_that("CSV files: clear messages for instrument files and unreadable tables; Tab separator works (V64)", {
  e <- fix2_app_env()
  shown <- character(0)
  e$show_error <- function(session, message) shown <<- c(shown, message)
  # a Shimadzu export picked in the CSV box
  expect_null(e$read_data(ex_file("exlc_shim1.txt"), TRUE, ",", ".", NULL, name = "export.txt"))
  expect_match(shown[length(shown)], "'export.txt' is an instrument file", fixed = TRUE)
  expect_match(shown[length(shown)], "'Instrument File' data source", fixed = TRUE)
  # semicolon-separated with decimal commas, read with ','
  semi <- fix2_csv(seq(0, 1, 0.1), sep = ";", dec = ",")
  expect_null(e$read_data(semi, TRUE, ",", ".", NULL, name = "semi.csv"))
  expect_match(shown[length(shown)], "'semi.csv'", fixed = TRUE)
  expect_match(shown[length(shown)], "Column Separator", fixed = TRUE)
  # ... and with the right settings it is read
  x <- e$read_data(semi, TRUE, ";", ",", NULL)
  expect_equal(dim(x), c(11L, 2L))
  # the Tab choice (stored as the two characters "\t")
  tabf <- fix2_csv(seq(0, 1, 0.1), sep = "\t")
  x <- e$read_data(tabf, TRUE, "\\t", ".", NULL)
  expect_equal(names(x), c("Time", "Signal"))
  # one text column is not a chromatogram table
  one <- tempfile(fileext = ".csv"); writeLines(c("name", "a", "b"), one)
  expect_null(e$read_data(one, TRUE, ",", ".", NULL, name = "one.csv"))
  expect_match(shown[length(shown)], "does not look like a CSV table", fixed = TRUE)
})

# --- V65 / V16 / V66: m/z for ANDI-MS, lists that do not apply, ANDI warnings -------------------------

test_that("Typed m/z values are used for ANDI-MS files, and lists that do not apply to a file are reported (V65)", {
  skip_if_not(exists("make_andi_ms", mode = "function"), "helper-netcdf.R not loaded")
  e <- fix2_app_env()
  ms <- tempfile(fileext = ".cdf"); make_andi_ms(ms)
  ref <- fix2_q(read_andi(ms, mz = 91))
  lc <- ex_file("exlc_shim1.txt")
  fix2_q(shiny::testServer(e$infile_read_server, args = fix2_args(), {
    fix2_init(e, session, input)
    session$setInputs(file1 = fix2_upload(ms)); fix2_echo(e, session, input)
    session$setInputs(ms_mz = "91"); fix2_echo(e, session, input)
    expect_equal(names(shim_data()$chromatogram), names(ref$chromatogram))
    expect_identical(shim_data()$chromatogram[[2]], ref$chromatogram[[2]])
    expect_false(any(grepl("are not used for this file", e$notes, fixed = TRUE)))
    # an ASCII export: wavelengths and m/z do not apply (told once per list)
    session$setInputs(file1 = fix2_upload(lc)); fix2_echo(e, session, input)
    expect_match(e$notes, "The m/z values you entered are not used for this file", fixed = TRUE, all = FALSE)
    session$setInputs(pda_wavelengths = "300"); fix2_echo(e, session, input)
    expect_match(e$notes, "The PDA wavelengths you entered are not used for this file", fixed = TRUE, all = FALSE)
    session$setInputs(ptable = FALSE); fix2_echo(e, session, input)
    expect_equal(sum(grepl("are not used for this file", e$notes, fixed = TRUE)), 2)
  }))
})

test_that("Warnings of the ANDI reader become notifications with the user's file name (V16, V66)", {
  e <- fix2_app_env()
  skip_if_not(exists("make_andi", mode = "function"), "helper-netcdf.R not loaded")
  d <- tempfile("andi"); dir.create(d)
  f <- file.path(d, "0.cdf"); make_andi(f)
  shown <- character(0)
  e$show_warning <- function(session, message) shown <<- c(shown, message)
  real <- read_andi
  e$read_andi <- function(file, ...) { warning("Something about '", basename(file), "' to report."); real(file, ...) }
  args <- list(ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE, metadata = TRUE, mode = "lc", sep = "auto",
               decsep = "auto", fix_names = TRUE, fil_cols = TRUE, trange = NA, session = NULL, name = "Run 7.cdf")
  r <- fix2_q(do.call(e$ad_read_shim, c(list(file = f), args)))
  expect_true(is.list(r$chromatogram))
  expect_true("Something about 'Run 7.cdf' to report." %in% shown)
  shown <- character(0)
  r <- fix2_q(do.call(e$ad_read_shim, c(list(file = f, notify_warnings = FALSE), args)))
  expect_length(shown, 0)
})

# --- V36 / V37: binary-file cache -----------------------------------------------------------------------

test_that("Cached PDA wavelength views equal read_shim_bin(), also with a fractional PDA delay or a detector named like a wavelength (V36, V37)", {
  skip_if_not(exists("make_sz_lcd", mode = "function"), "helper-shimadzu.R not loaded")
  e <- fix2_app_env()
  extract <- function(pda, wl) extract_pda_chroms(pda, wl, bw = 4, maxplot = TRUE, fix_names = TRUE)
  view <- function(path, meta, wls) {
    n_dec <- 0
    decode <- function(wl) { n_dec <<- n_dec + 1; fix2_q(read_shim_bin(path, wavelengths = if (length(wl)) wl else "method", pda = TRUE, metadata = meta)) }
    cache <- e$bin_cache_new()
    e$bin_cache_store(cache, e$bin_cache_key(path, list(metadata = meta)), decode(NULL), wavelengths = NULL)
    for (wl in wls) {
      expect_identical(e$bin_pda_view(cache, wl, decode, extract),
                       fix2_q(read_shim_bin(path, wavelengths = wl, metadata = meta)), info = paste(basename(path), meta, paste(wl, collapse = ",")))
    }
    n_dec
  }
  # V36: PDA start delays that are not whole milliseconds (times and metadata as read_shim_bin gives them)
  for (dl in c(100.5, 33.333)) {
    l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE, dlt3d = dl)
    for (meta in c(TRUE, FALSE)) expect_equal(view(l$path, meta, list(c(222, 260), 254)), 1)
  }
  # V37: a 2D detector named '254' on the PDA time axis is not taken for a PDA channel
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = TRUE, det_name = "254", n2d = 400L, int2d = 640L, dlt2d = -640)
  expect_equal(e$bin_2d_count(l$path), 1)
  view(l$path, FALSE, list(300, c(222, 260)))
  # an ordinary file with a 2D detector still uses the cache (one decode only)
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = TRUE, n2d = 2000L)
  expect_equal(view(l$path, FALSE, list(c(222, 260), 254)), 1)
  # PDA channels named '<wl> (PDA-Ch<k>)' (two channels at one wavelength) are PDA chromatograms
  tt <- seq(0, 1, by = 0.1)
  mk <- function(y) data.frame(R_Time = tt, Intensity = y)
  res <- list(metadata = "Metadata was not retrieved.",
              chromatogram = list(`250 (PDA-Ch1)` = mk(1), `250 (PDA-Ch2)` = mk(2), `Max Plot` = mk(3)))
  new <- list(`300` = mk(4), `Max Plot` = mk(3))
  v <- e$bin_pda_rebuild(res, matrix(0, 1, 1), 300, function(pda, wl) new)
  expect_equal(names(v$chromatogram), c("300", "Max Plot"))
  expect_null(e$bin_pda_rebuild(res, matrix(0, 1, 1), 300, function(pda, wl) new, n2d = 1L))
})

# --- V61 / V62: Peak Detection tab ------------------------------------------------------------------------

test_that("Blank or zero filter boxes are sent as 'not filtered' (V61)", {
  e <- fix2_app_env()
  expect_identical(e$detect_rej_param(NA, NA, NA, NA), c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_))
  expect_identical(e$detect_rej_param(0, NULL, "", 0), c(wd = NA_real_, pa = NA_real_, sn = NA_real_, ht = NA_real_))
  expect_identical(e$detect_rej_param(5, 100, 3, 2000), c(wd = 5, pa = 100, sn = 3, ht = 2000))
  # the tab-4 server builds 'rej' with this function (no 'auto' for a blank Peak Width)
  code <- readLines(file.path(fix2_app_dir(), "server_modules", "tab4_peak_detect_server.R"), warn = FALSE, encoding = "UTF-8")
  expect_true(any(grepl("rej_param <- detect_rej_param(", code, fixed = TRUE)))
  # with chrom_detect, NA filters nothing: a Gaussian peak on a slightly noisy baseline is kept
  tt <- seq(0, 10, by = 0.01)
  ch <- data.frame(Time = tt, Signal = 1000 * exp(-((tt - 5) / 0.15)^2) + 2 * sin(tt * 377) + cos(tt * 911))
  r <- fix2_q(chrom_detect(ch, vars = c("Time", "Signal"), rej = e$detect_rej_param(), plotset = "none"))
  expect_true(any(abs(r$results$Peak_Extents$rt_finmax - 5) < 0.05))
})

test_that("Detection stops with a plain-language, translatable message; other errors keep a translated prefix (V62, V79)", {
  e <- fix2_app_env()
  tr <- function(x) paste0("<", x, ">")
  cond <- structure(class = c("lcqc_detect_error", "error", "condition"), list(message = "No peaks were found.", call = NULL))
  expect_equal(e$lcqc_error_text(cond, tr), "<No peaks were found.>")
  expect_equal(e$lcqc_error_text(simpleError("subscript out of bounds"), tr),
               "<Peak detection stopped because of an unexpected error. Details:> subscript out of bounds")
  # chrom_detect() on a constant signal gives such a condition
  ch <- data.frame(Time = seq(0, 5, by = 0.01), Signal = 0)
  err <- tryCatch(fix2_q(chrom_detect(ch, vars = c("Time", "Signal"), plotset = "none")), error = function(x) x)
  expect_s3_class(err, "lcqc_detect_error")
  expect_false(grepl("Error in", e$lcqc_error_text(err), fixed = TRUE))
  # the tab-4 server shows its errors through lcqc_error_text()
  code <- readLines(file.path(fix2_app_dir(), "server_modules", "tab4_peak_detect_server.R"), warn = FALSE, encoding = "UTF-8")
  expect_true(any(grepl("showNotification(lcqc_error_text(e,", code, fixed = TRUE)))
})
# Regression tests for the Shiny app fixes of fix round 3 (APP lane): results of the later steps when the
# chromatogram changes (E01), tab gating, status bar (A23/E05), empty RT window notice (A25/A28), CSV
# columns by name (A26), PDA-3D-only exports (A27), the peak table following the chromatogram (A16/E07),
# RT boxes after a failed read (E06), duplicate HTML ids and JS conditions (E08), plain wording and reader
# warnings shown once (E09), settings with a blank or old Peak Width (S01).
# The tab-1 module runs under shiny::testServer (no browser). A stand-in for the browser sends the values
# of update*Input() back to the server as input changes. Only synthetic data are used: the example files
# in inst/extdata and files made here.

# --- harness ------------------------------------------------------------------------------------------

fix3a_dir <- function() {
  d <- system.file("shiny-app", package = "lcqc")
  if (!nzchar(d) || !dir.exists(d)) skip("Shiny app files not found")
  d
}

fix3a_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

# The app's utilities and the given server files in their own environment (source() lines left out), with
# stand-ins for the browser and the notifications
fix3a_env <- function(files = "server_modules/tab1_infile_read_server.R") {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyhelper); library(plotly); library(DT) }))
  dir <- fix3a_dir()
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/empty_state.R", "utils/data_loading.R", "utils/lcqc_adapter.R", files)) {
    p <- file.path(dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list(); e$updates <- list()
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    e$updates[[length(e$updates) + 1]] <- list(id = inputId, value = value)
    if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value)
    invisible()
  }
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
    e$updates[[length(e$updates) + 1]] <- list(id = inputId, choices = choices, selected = selected)
    ch <- unname(choices)
    val <- if (!is.null(selected) && (is.null(choices) || selected %in% ch)) selected else if (length(ch)) ch[1] else NULL
    if (!is.null(val)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = val)
    invisible()
  }
  e
}

# Every step of the app, as in app.R
fix3a_args <- function(i18n = list(t = function(x) x)) {
  rv <- shiny::reactiveValues
  sync <- rv(
    infile = rv(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
    baseline = rv(completed = FALSE, corrected_data = NULL),
    smoothing = rv(completed = FALSE, smoothed_data = NULL, params = NULL),
    peak_detection = rv(completed = FALSE, outputs = NULL),
    integration = rv(completed = FALSE, outputs = NULL), deconvolution = rv(completed = FALSE, outputs = NULL),
    symmetry = rv(completed = FALSE, outputs = NULL),
    metrics = rv(completed = FALSE, tplate_outputs = NULL, addmets_outputs = NULL),
    status_bar = rv(file_name = "-"))
  config <- jsonlite::read_json(file.path(fix3a_dir(), "config", "default_settings.json"))
  list(sync = sync, config = config, i18n = i18n)
}

fix3a_echo <- function(e, session, input) {
  for (k in 1:20) {
    session$flushReact()
    if (!length(e$queue)) break
    its <- e$queue; e$queue <- list(); vals <- list()
    for (it in its) vals[[it$id]] <- it$value
    vals <- vals[vapply(names(vals), function(n) !identical(input[[n]], vals[[n]]), logical(1))]
    if (length(vals)) do.call(session$setInputs, vals)
  }
  session$flushReact()
}

fix3a_init <- function(e, session, input, source = "Shimadzu TXT") {
  session$setInputs(dataSource = source, mode = "lc", ptable = TRUE, simtable = TRUE, pnames = TRUE, pcas = TRUE,
                    metadata = TRUE, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                    pda_wavelengths = "", ms_mz = "", showAnnotations = TRUE,
                    shim_trange_lower = NA, shim_trange_upper = NA,
                    csvHeader = TRUE, csvSep = ",", csvDecsep = ".", csv_trange_lower = NA, csv_trange_upper = NA)
  fix3a_echo(e, session, input)
  e$notes <- character(0)
}

fix3a_upload <- function(path, name = basename(path)) {
  d <- tempfile("upl"); dir.create(d)
  dp <- file.path(d, paste0("0.", tools::file_ext(path)))
  file.copy(path, dp)
  data.frame(name = name, size = file.size(dp), type = "", datapath = dp, stringsAsFactors = FALSE)
}

fix3a_csv <- function(t, cols = c("Time", "Signal")) {
  f <- tempfile(fileext = ".csv")
  d <- data.frame(Time = t, Signal = 100 * exp(-((t - mean(t))^2) / 0.5) + 1)
  utils::write.csv(d[, cols], f, row.names = FALSE)
  f
}

fix3a_ex <- function(name) {
  f <- system.file("extdata", name, package = "lcqc")
  if (!nzchar(f)) skip(paste("example file", name, "not installed"))
  f
}

# Results of every later step, as if the user had run them all
fix3a_all_done <- function(sync) {
  for (s in c("baseline", "smoothing", "peak_detection", "integration", "deconvolution", "symmetry", "metrics")) sync[[s]]$completed <- TRUE
  sync$baseline$corrected_data <- data.frame(Time = 1)
  sync$smoothing$smoothed_data <- data.frame(Time = 1)
  sync$smoothing$params <- list(signal_method = "None")
  sync$peak_detection$outputs <- list(results = list())
  sync$integration$outputs <- list(a = 1); sync$deconvolution$outputs <- list(a = 1); sync$symmetry$outputs <- list(a = 1)
  sync$metrics$tplate_outputs <- list(a = 1); sync$metrics$addmets_outputs <- list(a = 1)
}
fix3a_cleared <- function(sync) {
  steps <- c("baseline", "smoothing", "peak_detection", "integration", "deconvolution", "symmetry", "metrics")
  all(!vapply(steps, function(s) isTRUE(sync[[s]]$completed), logical(1))) &&
    is.null(sync$baseline$corrected_data) && is.null(sync$smoothing$smoothed_data) &&
    is.null(sync$peak_detection$outputs) && is.null(sync$integration$outputs) && is.null(sync$deconvolution$outputs) &&
    is.null(sync$symmetry$outputs) && is.null(sync$metrics$tplate_outputs)
}

# --- E01 / C03: results of the later steps follow the chromatogram ---------------------------------------

test_that("A new chromatogram clears the results of every later step; the same data keep them (E01, C03)", {
  e <- fix3a_env()
  f1 <- fix3a_csv(seq(0, 10, by = 0.01)); f2 <- fix3a_csv(seq(0, 5, by = 0.01))
  lang <- shiny::reactiveVal("en")
  i18n <- list(t = function(x) { l <- tryCatch(lang(), error = function(err) shiny::isolate(lang())); if (identical(l, "en")) x else paste0("[", l, "] ", x) })
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(i18n), {
    fix3a_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix3a_upload(f1)); fix3a_echo(e, session, input)
    expect_true(isTRUE(sync$infile$completed))
    # the same data again (a language switch re-renders the selects; the same column sent again): kept
    fix3a_all_done(sync); session$flushReact()
    lang("tr"); fix3a_echo(e, session, input)
    session$setInputs(timeColumn = "Time"); fix3a_echo(e, session, input)
    expect_true(isTRUE(sync$integration$completed))
    expect_false(is.null(sync$peak_detection$outputs))
    # another RT window: every later result is cleared, the step settings and the column metrics stay
    session$setInputs(csv_trange_lower = 2); fix3a_echo(e, session, input)
    expect_true(fix3a_cleared(sync))
    expect_equal(sync$smoothing$params, list(signal_method = "None"))
    expect_false(is.null(sync$metrics$addmets_outputs))
    # another file
    fix3a_all_done(sync); session$flushReact()
    session$setInputs(csv_trange_lower = NA); fix3a_echo(e, session, input)
    fix3a_all_done(sync); session$flushReact()
    session$setInputs(csvFile = fix3a_upload(f2)); fix3a_echo(e, session, input)
    expect_true(fix3a_cleared(sync))
    expect_equal(nrow(sync$infile$chromatogram), 501)
    # another data source without a file
    fix3a_all_done(sync); session$flushReact()
    session$setInputs(dataSource = "Shimadzu TXT"); fix3a_echo(e, session, input)
    expect_null(sync$infile$chromatogram)
    expect_true(fix3a_cleared(sync))
  }))
})

test_that("A later tab is open only while its step is done for the chromatogram in use (E01)", {
  e <- fix3a_env(character(0))
  none <- list(infile = FALSE)
  expect_false(any(e$lcqc_open_tabs(none)))
  open <- e$lcqc_open_tabs(list(infile = TRUE))
  expect_equal(names(open), c("bline", "smooth", "pdet", "integ", "dconv", "psym", "perf", "rpr"))
  expect_equal(unname(open), c(TRUE, rep(FALSE, 7)))
  all_done <- list(infile = TRUE, baseline = TRUE, smoothing = TRUE, peak_detection = TRUE, integration = TRUE, metrics = TRUE)
  expect_true(all(e$lcqc_open_tabs(all_done)))
  # the input chromatogram changed: tab 1 marked the later steps as not done
  after <- list(infile = TRUE, baseline = FALSE, smoothing = FALSE, peak_detection = FALSE, integration = FALSE, metrics = FALSE)
  expect_equal(unname(e$lcqc_open_tabs(after)), c(TRUE, rep(FALSE, 7)))
  # no readable file: everything locked, whatever the flags say
  expect_false(any(e$lcqc_open_tabs(modifyList(all_done, list(infile = FALSE)))))
  # a detection run on the current chromatogram opens Integration, even with tabs 2-3 not re-run
  expect_equal(unname(e$lcqc_open_tabs(list(infile = TRUE, peak_detection = TRUE))[c("pdet", "integ")]), c(FALSE, TRUE))
  # app.R uses it, and no longer keeps tabs unlocked from earlier files
  app <- readLines(file.path(fix3a_dir(), "app.R"), warn = FALSE)
  expect_true(any(grepl("lcqc_open_tabs(", app, fixed = TRUE)))
  expect_false(any(grepl("unlocked_tabs", app, fixed = TRUE)))
})

# --- A23 / E05: status bar ---------------------------------------------------------------------------------

test_that("The status bar names the file of the data source in use, '-' when it has none (A23, E05)", {
  e <- fix3a_env()
  f <- fix3a_ex("synthetic_fid.gcd")
  csvf <- fix3a_csv(seq(0, 10, by = 0.01))
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input)
    expect_equal(sync$status_bar$file_name, "-")
    session$setInputs(file1 = fix3a_upload(f, name = "run A.gcd")); fix3a_echo(e, session, input)
    expect_equal(sync$status_bar$file_name, "run A.gcd")
    session$setInputs(dataSource = "CSV File"); fix3a_echo(e, session, input)
    expect_equal(sync$status_bar$file_name, "-")
    session$setInputs(csvFile = fix3a_upload(csvf, name = "trace B.csv")); fix3a_echo(e, session, input)
    expect_equal(sync$status_bar$file_name, "trace B.csv")
    session$setInputs(dataSource = "Shimadzu TXT"); fix3a_echo(e, session, input)
    expect_equal(sync$status_bar$file_name, "run A.gcd")
    session$setInputs(example_select = "exlc_shim1.txt", load_example = 1); fix3a_echo(e, session, input)
    expect_equal(sync$status_bar$file_name, "exlc_shim1.txt (example)")
  }))
})

# --- A25 / A28: an RT window without data ------------------------------------------------------------------

test_that("An RT window that leaves no data point gives one notice, not while a value is still being typed (A25, A28)", {
  e <- fix3a_env()
  csvf <- fix3a_csv(seq(0, 10, by = 0.01))
  f <- fix3a_ex("synthetic_pda.lcd")
  msg <- "No data points lie between RT Lower and RT Upper"
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix3a_upload(csvf)); fix3a_echo(e, session, input)
    # Upper '2' on the way to '9': no notice
    session$setInputs(csv_trange_lower = 5, csv_trange_upper = 2); fix3a_echo(e, session, input)
    session$elapse(300)
    session$setInputs(csv_trange_upper = 9); fix3a_echo(e, session, input)
    session$elapse(2000); fix3a_echo(e, session, input)
    expect_false(any(grepl(msg, e$notes, fixed = TRUE)))
    expect_false(is.null(sync$infile$chromatogram))
    # Lower above Upper: nothing is passed on, and the user is told why (once)
    session$setInputs(csv_trange_lower = 8, csv_trange_upper = 2); fix3a_echo(e, session, input)
    session$elapse(2000); fix3a_echo(e, session, input)
    session$elapse(2000); fix3a_echo(e, session, input)
    expect_null(sync$infile$chromatogram)
    expect_equal(sum(grepl(msg, e$notes, fixed = TRUE)), 1)
    # an instrument file and a window between two of its data points
    rt <- fix3a_q(read_shim_bin(f))$chromatogram[[1]][[1]]
    session$setInputs(csv_trange_lower = NA, csv_trange_upper = NA, dataSource = "Shimadzu TXT"); fix3a_echo(e, session, input)
    session$setInputs(file1 = fix3a_upload(f)); fix3a_echo(e, session, input)
    e$notes <- character(0)
    mid <- (rt[10] + rt[11]) / 2
    session$setInputs(shim_trange_lower = mid - 1e-6, shim_trange_upper = mid + 1e-6); fix3a_echo(e, session, input)
    session$elapse(2000); fix3a_echo(e, session, input)
    expect_null(sync$infile$chromatogram)
    expect_equal(sum(grepl(msg, e$notes, fixed = TRUE)), 1)
  }))
})

# --- A26: CSV columns ----------------------------------------------------------------------------------------

test_that("Each new CSV file gets its time and signal columns by name; a choice is kept for the same file (A26)", {
  e <- fix3a_env()
  t <- seq(0, 10, by = 0.01)
  sig_first <- fix3a_csv(t, cols = c("Signal", "Time"))
  time_first <- fix3a_csv(t)
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix3a_upload(sig_first)); fix3a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Time", "Signal"))
    expect_equal(names(sync$infile$chromatogram)[1:2], c("Time", "Signal"))
    expect_equal(range(sync$infile$chromatogram[[1]]), c(0, 10))
    session$setInputs(csvFile = fix3a_upload(time_first)); fix3a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Time", "Signal"))
    expect_equal(range(sync$infile$chromatogram[[1]]), c(0, 10))
    # a choice made for this file survives a separator change and back
    session$setInputs(timeColumn = "Signal", intensityColumn = "Time"); fix3a_echo(e, session, input)
    session$setInputs(csvSep = ";"); fix3a_echo(e, session, input)
    session$setInputs(csvSep = ","); fix3a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Signal", "Time"))
    # ... but not into the next file (another file: the same file chosen again keeps the choice, fix round 4, A33)
    session$setInputs(csvFile = fix3a_upload(fix3a_csv(t))); fix3a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Time", "Signal"))
    expect_equal(names(sync$infile$chromatogram)[1:2], c("Time", "Signal"))
  }))
})

# --- A16 / E07: the peak table follows the chromatogram ----------------------------------------------------

fix3a_fid2 <- function() {
  hdr <- readLines(fix3a_ex("exgc_shim1.txt"), n = 78)
  tt <- round(seq(0.001, 10, length.out = 600), 5)
  tr <- function(c) as.integer(100 + 5e4 * exp(-((tt - c)^2) / 0.01))
  pt <- function(ch, rts) c(sprintf("[Peak Table(%s)]", ch), sprintf("# of Peaks\t%d", length(rts)),
    "Peak#\tR.Time\tI.Time\tF.Time\tArea\tHeight\tA/H\tConc.\tMark\tID#\tName",
    sprintf("%d\t%.3f\t%.3f\t%.3f\t1000\t500\t2.000\t0.000\t   \t\t", seq_along(rts), rts, rts - 0.1, rts + 0.1), "")
  chrom <- function(ch, y) c(sprintf("[Chromatogram (%s)]", ch), "Interval(msec)\t1000", sprintf("# of Points\t%d", length(tt)),
    "Start Time(min)\t0.001", "End Time(min)\t10.000", "R.Time (min)\tIntensity", sprintf("%.5f\t%d", tt, y), "")
  f <- tempfile(fileext = ".txt")
  writeLines(c(hdr, pt("Ch1", c(3, 5, 7)), pt("Ch2", c(4, 6)), chrom("Ch1", tr(3)), chrom("Ch2", tr(4))), f)
  f
}

test_that("The peak table of the second channel of a GC export, and of a detector channel, is found (A16)", {
  e <- fix3a_env()
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    expect_equal(shim_ptable_for("Chromatogram (Ch2)", c("Peak Table(Ch1)", "Peak Table(Ch2)")), "Peak Table(Ch2)")
    expect_equal(shim_ptable_for("Chromatogram (Ch2)", c("Peak Table(Ch2)", "Peak Table(Ch1)")), "Peak Table(Ch2)")
    expect_equal(shim_ptable_for("Chromatogram (Ch1)", c("Peak Table(Ch2)", "Peak Table(Ch1)")), "Peak Table(Ch1)")
    expect_equal(shim_ptable_for("Detector A-Ch1", c("Peak Table(PDA-Ch1): 254 nm", "Peak Table(Detector A)")), "Peak Table(Detector A)")
    # earlier rules unchanged
    pt <- c("Peak Table(Detector A Channel 1)", "Peak Table(PDA-Ch1): 254 nm", "Peak Table(PDA-Ch2): 280 nm")
    expect_equal(shim_ptable_for("280", pt), pt[3])
    expect_equal(shim_ptable_for("250 (PDA-Ch1)", c("Peak Table(PDA-Ch1): 250 nm", "Peak Table(PDA-Ch2): 250 nm")), "Peak Table(PDA-Ch1): 250 nm")
    # ... except that a chromatogram without a peak table of its own gets none (fix round 4, E05)
    expect_equal(shim_ptable_for("Max Plot", pt), shim_no_ptable)
  }))
  f <- fix3a_fid2()
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input)
    session$setInputs(file1 = fix3a_upload(f)); fix3a_echo(e, session, input)
    skip_if_not(identical(names(shim_data()$chromatogram), c("Chromatogram (Ch1)", "Chromatogram (Ch2)")))
    expect_equal(input$peakTableChoice, "Peak Table(Ch1)")
    session$setInputs(chromatogramChoice = "Chromatogram (Ch2)"); fix3a_echo(e, session, input)
    expect_equal(input$peakTableChoice, "Peak Table(Ch2)")
    session$setInputs(ptable = FALSE); fix3a_echo(e, session, input)
    session$setInputs(ptable = TRUE); fix3a_echo(e, session, input)
    expect_equal(input$chromatogramChoice, "Chromatogram (Ch2)")
    expect_equal(input$peakTableChoice, "Peak Table(Ch2)")
  }))
})

test_that("Another chromatogram of the same file gets its own peak table unless the user picked one for it (E07)", {
  e <- fix3a_env()
  f <- fix3a_ex("synthetic_pda.lcd")
  ref <- fix3a_q(read_shim_bin(f))
  chn <- names(ref$chromatogram); ptn <- names(ref$ptable)
  skip_if(length(chn) < 2 || length(ptn) < 2)
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    own <- function(ch) shim_ptable_for(ch, ptn)
    fix3a_init(e, session, input)
    session$setInputs(file1 = fix3a_upload(f)); fix3a_echo(e, session, input)
    expect_equal(input$peakTableChoice, own(chn[1]))
    for (ch in chn[-1]) {
      session$setInputs(chromatogramChoice = ch); fix3a_echo(e, session, input)
      expect_equal(input$peakTableChoice, own(ch))
    }
    # the user picks a table for the last chromatogram: kept for it, not for the others
    last <- chn[length(chn)]
    pick <- setdiff(ptn, own(last))[1]
    session$setInputs(peakTableChoice = pick); fix3a_echo(e, session, input)
    session$setInputs(chromatogramChoice = chn[1]); fix3a_echo(e, session, input)
    expect_equal(input$peakTableChoice, own(chn[1]))
    session$setInputs(chromatogramChoice = last); fix3a_echo(e, session, input)
    expect_equal(input$peakTableChoice, pick)
    # ... also after an RT-window edit of the same file
    rt <- ref$chromatogram[[1]][[1]]
    session$setInputs(shim_trange_upper = round(stats::median(rt), 3)); fix3a_echo(e, session, input)
    expect_equal(input$chromatogramChoice, last)
    expect_equal(input$peakTableChoice, pick)
    # a new file starts again from each chromatogram's own table
    session$setInputs(shim_trange_upper = NA); fix3a_echo(e, session, input)
    session$setInputs(file1 = fix3a_upload(f)); fix3a_echo(e, session, input)
    session$setInputs(chromatogramChoice = last); fix3a_echo(e, session, input)
    expect_equal(input$peakTableChoice, own(last))
  }))
})

# --- E06: RT boxes after a failed read ---------------------------------------------------------------------

test_that("A file that cannot be read empties the RT boxes filled in for the previous file, not the user's limits (E06)", {
  e <- fix3a_env()
  f <- fix3a_ex("synthetic_pda.lcd")
  d <- tempfile("dmg"); dir.create(d)
  bad <- file.path(d, "damaged.lcd")
  writeBin(readBin(f, "raw", n = floor(file.size(f) * 0.6)), bad)
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input)
    session$setInputs(file1 = fix3a_upload(f)); fix3a_echo(e, session, input)
    expect_false(is.na(input$shim_trange_lower))
    expect_false(is.na(input$shim_trange_upper))
    session$setInputs(file1 = fix3a_upload(bad)); fix3a_echo(e, session, input)
    expect_true(is.na(input$shim_trange_lower))
    expect_true(is.na(input$shim_trange_upper))
    # a limit the user typed stays
    session$setInputs(file1 = fix3a_upload(f)); fix3a_echo(e, session, input)
    lo <- round(input$shim_trange_lower + 0.05, 3)
    session$setInputs(shim_trange_lower = lo); fix3a_echo(e, session, input)
    session$setInputs(file1 = fix3a_upload(bad)); fix3a_echo(e, session, input)
    expect_equal(input$shim_trange_lower, lo)
    expect_true(is.na(input$shim_trange_upper))
  }))
  # the same for a CSV file that cannot be read
  good <- fix3a_csv(seq(0, 10, by = 0.01))
  badc <- tempfile(fileext = ".csv"); writeLines(c("a;b", "x;y", "1;2"), badc)
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix3a_upload(good)); fix3a_echo(e, session, input)
    expect_equal(c(input$csv_trange_lower, input$csv_trange_upper), c(0, 10))
    session$setInputs(csvFile = fix3a_upload(badc)); fix3a_echo(e, session, input)
    expect_true(is.na(input$csv_trange_lower))
    expect_true(is.na(input$csv_trange_upper))
  }))
})

# --- A27: export without a chromatogram ----------------------------------------------------------------------

test_that("An LC export that holds no chromatogram does not blame the Chromatogram Mode; a wrong mode still does (A27)", {
  e <- fix3a_env()
  lc <- readLines(fix3a_ex("exlc_shim1.txt"), warn = FALSE)
  first_chrom <- grep("^\\[(PDA Multi Chromatogram|LC Chromatogram)", lc)[1]
  skip_if(is.na(first_chrom))
  f <- tempfile(fileext = ".txt"); writeLines(lc[seq_len(first_chrom - 1)], f)
  skip_if_not(identical(e$detect_shimadzu_mode(f), "lc"))
  rd <- function(mode) {
    e$notes <- character(0)
    fix3a_q(e$ad_read_shim(file = f, ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE, metadata = TRUE,
                           mode = mode, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                           trange = NA, session = NULL, name = "standard.txt"))
    e$notes
  }
  n_lc <- rd("lc")
  expect_match(n_lc, "'standard.txt' contains no chromatogram", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("Chromatogram Mode", n_lc, fixed = TRUE)))
  n_fid <- rd("fid")
  expect_match(n_fid, "Check that the Chromatogram Mode", fixed = TRUE, all = FALSE)
})

# --- E09: plain wording; reader warnings once per file and list --------------------------------------------

test_that("Tab 4 shows plain progress wording, and a reader warning is shown once per file and list (E09)", {
  e <- fix3a_env(character(0))
  t4 <- readLines(file.path(fix3a_dir(), "server_modules", "tab4_peak_detect_server.R"), warn = FALSE)
  expect_false(any(grepl("Running chrom_detect", t4, fixed = TRUE)))
  expect_true(any(grepl("t(\"Detecting peaks...\")", t4, fixed = TRUE)))
  seen <- new.env(parent = emptyenv())
  e$ad_warn_once(NULL, "No ion signal at m/z 600.", seen, "fileA 600")
  e$ad_warn_once(NULL, "No ion signal at m/z 600.", seen, "fileA 600")
  e$ad_warn_once(NULL, "No ion signal at m/z 600.", seen, "fileA 600,93")
  e$ad_warn_once(NULL, "No ion signal at m/z 600.", seen, "fileB 600")
  expect_equal(length(e$notes), 3)
  # through the reader: a second read of the same file with the same lists shows nothing new
  q <- fix3a_ex("synthetic_ms.qgd")
  rd <- function(mz, opts_ptable) fix3a_q(e$ad_read_shim(file = q, ptable = opts_ptable, simtable = NULL, pnames = TRUE, pcas = NULL,
                                                          metadata = TRUE, mode = NULL, sep = NULL, decsep = NULL, fix_names = TRUE,
                                                          fil_cols = NULL, trange = NA, session = NULL, mz = mz, pda = TRUE, seen = seen))
  e$notes <- character(0)
  rd(5000, TRUE)
  n1 <- length(e$notes)
  skip_if(n1 == 0, "the synthetic .qgd gives no warning for this m/z")
  rd(5000, FALSE)
  expect_equal(length(e$notes), n1)
  rd(c(5000, 5001), TRUE)
  expect_gt(length(e$notes), n1)
})

# --- E08: HTML ids and JS conditions ---------------------------------------------------------------------------

test_that("UI conditions do not fail on an empty multiple select, and ids are unique (E08)", {
  dir <- fix3a_dir()
  ui_files <- list.files(file.path(dir, "ui_modules"), "\\.R$", full.names = TRUE)
  ui <- unlist(lapply(ui_files, readLines, warn = FALSE))
  # input['x'].includes(...) fails while the input is undefined or empty
  expect_false(any(grepl("input\\['[^']+'\\]\\.includes\\(", ui)))
  # one action button per id in each tab
  for (f in ui_files) {
    ids <- regmatches(readLines(f, warn = FALSE), regexpr("actionButton\\(ns\\(\"[^\"]+\"\\)", readLines(f, warn = FALSE)))
    expect_false(anyDuplicated(ids) > 0, info = basename(f))
  }
  # server-rendered inputs: the output container has its own id (tabs 1-4, 9, settings)
  for (f in c("tab1_infile_read_server.R", "tab2_baseline_correction_server.R", "tab3_smoothing_server.R",
              "tab4_peak_detect_server.R", "tab9_report_server.R", "settings_server.R")) {
    code <- paste(readLines(file.path(dir, "server_modules", f), warn = FALSE), collapse = "\n")
    outs <- sub("output\\$", "", regmatches(code, gregexpr("output\\$[A-Za-z0-9_]+(?=\\s*<-\\s*render)", code, perl = TRUE))[[1]])
    ins <- sub(".*ns\\(\"([^\"]+)\"\\).*", "\\1", regmatches(code, gregexpr(
      "(selectInput|selectizeInput|textInput|numericInput|checkboxInput|fileInput|actionButton)\\(\\s*(inputId\\s*=\\s*)?ns\\(\"[^\"]+\"\\)", code))[[1]])
    divs <- sub(".*ns\\(\"([^\"]+)\"\\).*", "\\1", regmatches(code, gregexpr("div\\(\\s*id\\s*=\\s*ns\\(\"[^\"]+\"\\)", code))[[1]])
    expect_equal(intersect(outs, c(ins, divs)), character(0), info = f)
  }
  # the status bar values: the outputs carry the ids
  sb <- readLines(file.path(dir, "ui_modules", "status_bar_ui.R"), warn = FALSE)
  expect_false(any(grepl("tags\\$span\\(id = ns\\(\"current_", sb)))
})

# --- S01: settings with a blank or old Peak Width -----------------------------------------------------------

test_that("Settings with a blank Peak Width, and files of older versions ('auto', a number), load without error (S01)", {
  e <- fix3a_env("server_modules/settings_server.R")
  got <- list()
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) { got[[inputId]] <<- list(value = value); invisible() }
  e$updateSelectInput <- function(...) invisible()
  e$updateCheckboxInput <- function(...) invisible()
  # saving: a blank box is null in the file
  inp <- list(`peak_detect-rej_wd` = NA, `peak_detect-rej_sn` = 3, `peak_detect-rej_pa` = NA_real_, `peak_detect-rej_ht` = "")
  cfg <- e$get_current_settings(inp, NULL, rt_user = list(shim = c(NA_real_, NA_real_), csv = c(NA_real_, NA_real_)))
  js <- tempfile(fileext = ".json"); jsonlite::write_json(cfg, js, pretty = TRUE, auto_unbox = TRUE)
  back <- jsonlite::read_json(js)
  expect_null(back$pdet$rej$wd$value)
  expect_equal(back$pdet$rej$sn$value, 3)
  expect_null(back$pdet$rej$pa$value)
  # loading: a blank (null, "NA", {}, NA) or 'auto' Peak Width empties the box; a number is kept
  load_wd <- function(wd) {
    c2 <- back; c2$pdet$rej$wd <- wd
    got <<- list()
    expect_no_warning(e$update_pdet_inputs(NULL, c2, NULL))
    got[["peak_detect-rej_wd"]]
  }
  for (wd in list(list(value = NULL), list(value = "NA"), list(value = list()), list(value = "auto"), "auto", list(value = NA))) {
    r <- load_wd(wd)
    expect_false(is.null(r), info = deparse(wd))
    expect_true(is.na(r$value), info = deparse(wd))
  }
  expect_equal(load_wd(list(value = 5))$value, 5)
  expect_equal(load_wd(list(value = "5"))$value, 5)
  expect_equal(load_wd(5)$value, 5)
  # the defaults file (all filters blank) empties boxes the user had filled
  got <- list()
  e$update_pdet_inputs(NULL, jsonlite::read_json(file.path(fix3a_dir(), "config", "default_settings.json")), NULL)
  for (id in c("rej_wd", "rej_pa", "rej_sn", "rej_ht")) expect_true(is.na(got[[paste0("peak_detect-", id)]]$value), info = id)
  # the detection mode and target number of peaks are saved; a file of an earlier version, without them,
  # loads with the target box at its default (5), without warnings
  expect_identical(c(back$pdet$mode$selected, back$pdet$target_by$selected), c("manual", "area"))
  old <- back; old$pdet$mode <- NULL; old$pdet$target_n <- NULL; old$pdet$target_by <- NULL
  got <- list()
  expect_no_warning(e$update_pdet_inputs(NULL, old, NULL))
  expect_equal(got[["peak_detect-target_npeaks"]]$value, 5)
  # and the box values are sent to detection as 'not filtered'
  expect_true(all(is.na(e$detect_rej_param(wd = NA, pa = "NA", sn = NULL, ht = "auto"))))
})
# Regression tests for the Shiny app fixes of fix round 4 (APP lane): no peak-table markers for a chromatogram
# without a table of its own (A32/E05), the same CSV file chosen again (A33), the Chromatogram Mode hint at
# every wrong-mode read (A34), settings files without peak-filter entries (A35), translated notes in peak-table
# names (E06), the tab-3 progress text (E07), CSV files with lines above the column names (E08) and the
# language-switch console error (E09).
# The tab-1 module runs under shiny::testServer (no browser). A stand-in for the browser sends the values
# of update*Input() back to the server as input changes. Only synthetic data are used: the example files
# in inst/extdata and files made here.

# --- harness ------------------------------------------------------------------------------------------

fix4a_dir <- function() {
  d <- system.file("shiny-app", package = "lcqc")
  if (!nzchar(d) || !dir.exists(d)) skip("Shiny app files not found")
  d
}

fix4a_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

# The app's utilities and the given server files in their own environment (source() lines left out), with
# stand-ins for the browser and the notifications
fix4a_env <- function(files = "server_modules/tab1_infile_read_server.R") {
  for (p in c("shiny", "shinyjs", "jsonlite", "shinyhelper", "plotly", "DT")) skip_if_not_installed(p)
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyhelper); library(plotly); library(DT) }))
  dir <- fix4a_dir()
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/empty_state.R", "utils/data_loading.R", "utils/lcqc_adapter.R", files)) {
    p <- file.path(dir, f)
    if (!file.exists(p)) next
    code <- readLines(p, warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list(); e$updates <- list()
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " ")))
    invisible("id")
  }
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) {
    e$updates[[length(e$updates) + 1]] <- list(id = inputId, value = value)
    if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value)
    invisible()
  }
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
    e$updates[[length(e$updates) + 1]] <- list(id = inputId, choices = choices, selected = selected)
    ch <- unname(choices)
    val <- if (!is.null(selected) && (is.null(choices) || selected %in% ch)) selected else if (length(ch)) ch[1] else NULL
    if (!is.null(val)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = val)
    invisible()
  }
  e
}

fix4a_args <- function(i18n = list(t = function(x) x)) {
  rv <- shiny::reactiveValues
  sync <- rv(
    infile = rv(chromatogram = NULL, metadata = NULL, peak_table = NULL, completed = FALSE),
    baseline = rv(completed = FALSE, corrected_data = NULL),
    smoothing = rv(completed = FALSE, smoothed_data = NULL, params = NULL),
    peak_detection = rv(completed = FALSE, outputs = NULL),
    integration = rv(completed = FALSE, outputs = NULL), deconvolution = rv(completed = FALSE, outputs = NULL),
    symmetry = rv(completed = FALSE, outputs = NULL),
    metrics = rv(completed = FALSE, tplate_outputs = NULL, addmets_outputs = NULL),
    status_bar = rv(file_name = "-"))
  config <- jsonlite::read_json(file.path(fix4a_dir(), "config", "default_settings.json"))
  list(sync = sync, config = config, i18n = i18n)
}

fix4a_echo <- function(e, session, input) {
  for (k in 1:20) {
    session$flushReact()
    if (!length(e$queue)) break
    its <- e$queue; e$queue <- list(); vals <- list()
    for (it in its) vals[[it$id]] <- it$value
    vals <- vals[vapply(names(vals), function(n) !identical(input[[n]], vals[[n]]), logical(1))]
    if (length(vals)) do.call(session$setInputs, vals)
  }
  session$flushReact()
}

fix4a_init <- function(e, session, input, source = "Shimadzu TXT") {
  session$setInputs(dataSource = source, mode = "lc", ptable = TRUE, simtable = TRUE, pnames = TRUE, pcas = TRUE,
                    metadata = TRUE, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                    pda_wavelengths = "", ms_mz = "", showAnnotations = TRUE,
                    shim_trange_lower = NA, shim_trange_upper = NA,
                    csvHeader = TRUE, csvSep = ",", csvDecsep = ".", csv_trange_lower = NA, csv_trange_upper = NA)
  fix4a_echo(e, session, input)
  e$notes <- character(0)
}

# A fileInput value, as Shiny gives it: every upload is copied to a new temporary folder as "0.<ext>"
fix4a_upload <- function(path, name = basename(path)) {
  d <- tempfile("upl"); dir.create(d)
  dp <- file.path(d, paste0("0.", tools::file_ext(path)))
  file.copy(path, dp)
  data.frame(name = name, size = file.size(dp), type = "", datapath = dp, stringsAsFactors = FALSE)
}

fix4a_ex <- function(name) {
  f <- system.file("extdata", name, package = "lcqc")
  if (!nzchar(f)) skip(paste("example file", name, "not installed"))
  f
}

# --- A32 / E05: no peak table for a chromatogram without one of its own ---------------------------------------

test_that("A chromatogram without a peak table of its own gets no table unless the user picks one (A32, E05)", {
  e <- fix4a_env()
  fix4a_q(shiny::testServer(e$infile_read_server, args = fix4a_args(), {
    none <- shim_no_ptable
    pt <- c("Peak Table(Detector A Channel 1)", "Peak Table(PDA-Ch1): 254 nm", "Peak Table(PDA-Ch2): 280 nm")
    # Max Plot and a typed wavelength without a table of its own: no table
    expect_equal(shim_ptable_for("Max Plot", pt), none)
    expect_equal(shim_ptable_for("230", pt), none)
    expect_equal(shim_ptable_for("280", c("Peak Table(PDA-Ch1): 288 nm")), none)
    expect_equal(shim_ptable_for("Detector B Channel 1", pt), none)
    expect_equal(shim_ptable_for("Chromatogram (Ch2)", "Peak Table(Ch1)"), none)
    # chromatograms with a table of their own keep it
    expect_equal(shim_ptable_for("280", pt), pt[3])
    expect_equal(shim_ptable_for("254", rev(pt)), pt[2])
    expect_equal(shim_ptable_for("Detector A Channel 1", rev(pt)), pt[1])
    expect_equal(shim_ptable_for("Chromatogram", "Peak Table(Ch1)"), "Peak Table(Ch1)")
    expect_equal(shim_ptable_for("Chromatogram (Ch2)", c("Peak Table(Ch1)", "Peak Table(Ch2)")), "Peak Table(Ch2)")
    expect_equal(shim_ptable_for("Detector A-Ch1", c("Peak Table(PDA-Ch1): 254 nm", "Peak Table(Detector A)")), "Peak Table(Detector A)")
    expect_equal(shim_ptable_for("TIC", "MC Peak Table"), "MC Peak Table")
    expect_equal(shim_ptable_for("TIC", "MC Peak Table: TIC m/z"), "MC Peak Table: TIC m/z")
    expect_equal(shim_ptable_for("93.00", "MC Peak Table"), none)
    expect_equal(shim_ptable_for("93.00", c("MC Peak Table: TIC m/z", "MC Peak Table: 93.00 m/z")), "MC Peak Table: 93.00 m/z")
    expect_equal(shim_ptable_for("UV 254 nm", "Peak Table"), "Peak Table")
    expect_equal(shim_ptable_for("254", c("Peak Table(PDA-Ch1): 254 nm, 1st derivative x1", "Peak Table(PDA-Ch2): 280 nm")),
                 "Peak Table(PDA-Ch1): 254 nm, 1st derivative x1")
    expect_equal(shim_ptable_for("250 (PDA-Ch2)", c("Peak Table(PDA-Ch1): 250 nm", "Peak Table(PDA-Ch2): 250 nm (processed: i-DReC/i-PDeA II)")),
                 "Peak Table(PDA-Ch2): 250 nm (processed: i-DReC/i-PDeA II)")
  }))

  f <- fix4a_ex("synthetic_pda.lcd")
  ref <- fix4a_q(read_shim_bin(f))
  chn <- names(ref$chromatogram); ptn <- names(ref$ptable)
  skip_if_not("Max Plot" %in% chn && length(ptn) >= 2)
  # a language that can be switched (re-renders the dropdown)
  lang <- shiny::reactiveVal("en")
  i18n <- list(t = function(x) {
    l <- tryCatch(lang(), error = function(err) shiny::isolate(lang()))
    if (identical(l, "en")) x else paste0("[", l, "] ", x)
  })
  fix4a_q(shiny::testServer(e$infile_read_server, args = fix4a_args(i18n), {
    none <- shim_no_ptable
    fix4a_init(e, session, input)
    invisible(output$peakTableChoice_ui)  # rendered once, as at startup
    session$setInputs(file1 = fix4a_upload(f)); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, ptn[1])
    # the dropdown offers 'no peak table' and every table (the values are the table names)
    u <- Filter(function(x) identical(x$id, "peakTableChoice") && length(x$choices) > 1, e$updates)
    ch <- u[[length(u)]]$choices
    expect_equal(unname(ch), c(none, ptn))
    expect_equal(names(ch)[1], "No peak table")
    expect_false(none %in% ptn)
    # Max Plot: no table, so no markers on the plot and nothing in the Peak Table tab
    session$setInputs(chromatogramChoice = "Max Plot"); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, none)
    expect_null(selected_peak_table_data())
    # the user picks a table for the Max Plot: kept for it when coming back, and after an RT edit
    session$setInputs(peakTableChoice = ptn[2]); fix4a_echo(e, session, input)
    expect_equal(nrow(selected_peak_table_data()), nrow(shim_data()$ptable[[ptn[2]]]))
    session$setInputs(chromatogramChoice = chn[1]); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, ptn[1])
    session$setInputs(chromatogramChoice = "Max Plot"); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, ptn[2])
    rt <- ref$chromatogram[[1]][[1]]
    session$setInputs(shim_trange_upper = round(stats::median(rt), 3)); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, ptn[2])
    session$setInputs(shim_trange_upper = NA); fix4a_echo(e, session, input)
    # 'no peak table' picked for a chromatogram that has a table is kept for it too
    session$setInputs(chromatogramChoice = chn[1]); fix4a_echo(e, session, input)
    session$setInputs(peakTableChoice = none); fix4a_echo(e, session, input)
    expect_null(selected_peak_table_data())
    session$setInputs(chromatogramChoice = chn[2]); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, ptn[2])
    session$setInputs(chromatogramChoice = chn[1]); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, none)
    # a new upload starts again from each chromatogram's own table (or none)
    session$setInputs(file1 = fix4a_upload(f)); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, ptn[1])
    session$setInputs(chromatogramChoice = "Max Plot"); fix4a_echo(e, session, input)
    expect_equal(input$peakTableChoice, none)
    # the dropdown re-rendered by a language switch keeps 'no peak table' selected, with its label translated
    lang("ru"); fix4a_echo(e, session, input)
    html <- as.character(output$peakTableChoice_ui$html)
    expect_match(html, "<option value=\"(none)\" selected>[ru] No peak table</option>", fixed = TRUE)
    expect_equal(input$peakTableChoice, none)
  }))
})

# --- E06: notes in peak-table names are shown translated --------------------------------------------------------

test_that("Notes the reader adds to peak-table names are translated where they are shown, the names are kept (E06)", {
  e <- fix4a_env()
  tr <- function(x) paste0("<", x, ">")
  nm <- c("Peak Table(PDA-Ch1): 250 nm", "Peak Table(PDA-Ch2): 250 nm (processed: i-DReC/i-PDeA II)",
          "Peak Table(PDA-Ch3): 254 nm (i-PDeA II deconvolution)")
  expect_equal(e$tr_ptable_label(nm, tr),
               c(nm[1], "Peak Table(PDA-Ch2): 250 nm (<processed: i-DReC/i-PDeA II>)", "Peak Table(PDA-Ch3): 254 nm (<i-PDeA II deconvolution>)"))
  expect_equal(e$tr_ptable_label(nm), nm)
  # inside a translated reader warning
  w <- paste0("In 'run.lcd', LabSolutions integrated '", nm[2], "' on spectrally processed chromatograms (i-DReC range extension or ",
              "i-PDeA II deconvolution). The extracted chromatograms are plain absorbance, so the heights and areas in these tables may not match them.")
  out <- e$tr_reader_msg(w, tr)
  expect_match(out, "(<processed: i-DReC/i-PDeA II>)", fixed = TRUE)
  expect_false(grepl("(processed: i-DReC", out, fixed = TRUE))
  # the dropdown: translated labels, unchanged values
  fix4a_q(shiny::testServer(e$infile_read_server, args = fix4a_args(), {
    ch <- shim_ptable_choices(nm, tr)
    expect_equal(unname(ch), c(shim_no_ptable, nm))
    expect_equal(names(ch), c("<No peak table>", e$tr_ptable_label(nm, tr)))
  }))
})

# --- E07: tab-3 progress text -----------------------------------------------------------------------------------

test_that("The smoothing progress detail goes through the translation (E07)", {
  src <- readLines(file.path(fix4a_dir(), "server_modules", "tab3_smoothing_server.R"), warn = FALSE)
  expect_false(any(grepl("incProgress_styling(\"Processing data\")", src, fixed = TRUE)))
  expect_true(any(grepl("incProgress_styling(i18n_r()$t(\"Processing data\"))", src, fixed = TRUE)))
})

# --- A33: the same CSV file chosen again --------------------------------------------------------------------------

test_that("Choosing the same CSV file again keeps the column choice and the later results; another file does not (A33)", {
  e <- fix4a_env()
  t <- seq(0, 10, by = 0.01)
  mk <- function(k) {
    f <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(Time = t, SignalA = k * exp(-((t - 5)^2) / 0.5), SignalB = 100 * exp(-((t - 5)^2) / 0.5) + 1), f, row.names = FALSE)
    f
  }
  f1 <- mk(0.5); f2 <- mk(0.25)
  fix4a_q(shiny::testServer(e$infile_read_server, args = fix4a_args(), {
    fix4a_init(e, session, input, source = "CSV File")
    session$setInputs(csvFile = fix4a_upload(f1, "three.csv")); fix4a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Time", "SignalA"))
    session$setInputs(intensityColumn = "SignalB"); fix4a_echo(e, session, input)
    expect_equal(names(sync$infile$chromatogram)[2], "SignalB")
    sync$baseline$completed <- TRUE  # a later step done on this chromatogram
    # the same file chosen again (Shiny stores it under a new path)
    session$setInputs(csvFile = fix4a_upload(f1, "three.csv")); fix4a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Time", "SignalB"))
    expect_equal(names(sync$infile$chromatogram)[2], "SignalB")
    expect_true(sync$baseline$completed)
    # a file of the same name with other contents is another file
    session$setInputs(csvFile = fix4a_upload(f2, "three.csv")); fix4a_echo(e, session, input)
    expect_equal(c(input$timeColumn, input$intensityColumn), c("Time", "SignalA"))
    expect_false(sync$baseline$completed)
  }))
})

# --- A34: the Chromatogram Mode hint at every wrong-mode read -----------------------------------------------------

test_that("The 'check the Chromatogram Mode' hint is shown each time a file is read in a wrong mode (A34)", {
  e <- fix4a_env()
  f <- fix4a_ex("exlc_shim1.txt")
  seen <- new.env(parent = emptyenv())
  rd <- function(mode) fix4a_q(e$ad_read_shim(file = f, ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE, metadata = TRUE,
                                              mode = mode, sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE,
                                              trange = NA, session = NULL, name = "run.txt", seen = seen))
  e$notes <- character(0)
  rd("fid"); rd("lc"); rd("fid")
  expect_equal(sum(grepl("Check that the Chromatogram Mode", e$notes, fixed = TRUE)), 2)
  # in the app: GC-FID chosen again later for the same file
  fix4a_q(shiny::testServer(e$infile_read_server, args = fix4a_args(), {
    fix4a_init(e, session, input)
    session$setInputs(file1 = fix4a_upload(f)); fix4a_echo(e, session, input)
    n <- function() sum(grepl("Check that the Chromatogram Mode", e$notes, fixed = TRUE))
    e$notes <- character(0)
    session$setInputs(mode = "fid"); fix4a_echo(e, session, input)
    expect_equal(n(), 1)
    session$setInputs(mode = "lc"); fix4a_echo(e, session, input)
    expect_false(is.null(sync$infile$chromatogram))
    session$setInputs(mode = "fid"); fix4a_echo(e, session, input)
    expect_equal(n(), 2)
    expect_null(sync$infile$chromatogram)
  }))
})

# --- A35: settings files without peak-filter entries ----------------------------------------------------------------

test_that("A settings file without peak-filter entries leaves the filter boxes as they are (A35)", {
  e <- fix4a_env("server_modules/settings_server.R")
  cfg <- function(rej) { x <- list(pdet = list(sens_fd = list(value = 1))); if (!missing(rej)) x$pdet$rej <- rej; x }
  # entry missing: NULL (box left as typed)
  expect_null(e$rej_box_value(cfg(), "wd"))
  expect_null(e$rej_box_value(cfg(list(sn = list(value = 3))), "wd"))
  expect_null(e$rej_box_value(list(), "wd"))
  # saved forms keep their meaning: blank or 'auto' empties the box, a number is kept
  expect_equal(e$rej_box_value(cfg(list(sn = list(value = 3))), "sn"), 3)
  js <- function(txt) { f <- tempfile(fileext = ".json"); writeLines(txt, f); jsonlite::read_json(f) }
  for (wd in c('{"value":null}', '{"value":{}}', '{"value":"NA"}', '{"value":"auto"}', '"auto"', 'null', '{}')) {
    v <- e$rej_box_value(js(paste0('{"pdet":{"rej":{"wd":', wd, '}}}')), "wd")
    expect_false(is.null(v), info = wd)
    expect_true(is.na(v), info = wd)
  }
  expect_equal(e$rej_box_value(js('{"pdet":{"rej":{"wd":{"value":"5"}}}}'), "wd"), 5)
  # loading such a file sends no value to the four boxes
  got <- list()
  e$updateNumericInput <- function(session, inputId, label = NULL, value = NULL, ...) { got[[inputId]] <<- list(value = value); invisible() }
  e$updateSelectInput <- function(...) invisible()
  e$updateCheckboxInput <- function(...) invisible()
  def <- jsonlite::read_json(file.path(fix4a_dir(), "config", "default_settings.json"))
  def$pdet$rej <- NULL
  e$update_pdet_inputs(NULL, def, NULL)
  for (id in c("rej_wd", "rej_pa", "rej_sn", "rej_ht")) expect_null(got[[paste0("peak_detect-", id)]]$value, info = id)
})

# --- E08: CSV files with lines above the column names -----------------------------------------------------------------

test_that("A CSV file with lines above its column names is read; messages carry no R error text (E08)", {
  e <- fix4a_env(character(0))
  shown <- character(0)
  e$show_error <- function(session, message) shown <<- c(shown, message)
  f <- fix4a_ex("synthetic_delim.csv")
  # with its separators: read from the column-name line, and the user is told
  e$notes <- character(0)
  x <- fix4a_q(e$read_data(f, TRUE, ";", ",", NULL, name = "delim.csv"))
  expect_true(is.data.frame(x))
  expect_equal(sum(vapply(x, is.numeric, logical(1))), 2)
  expect_match(names(x)[1], "^Time")
  expect_equal(x[[1]][1:2], c(0, 0.0167))
  expect_match(e$notes, "'delim.csv': the table was read from line 4 of the file; the lines above it were skipped.", fixed = TRUE, all = FALSE)
  # Header Row off: the column-name line is skipped too
  x2 <- fix4a_q(e$read_data(f, FALSE, ";", ",", NULL, name = "delim.csv"))
  expect_equal(unname(as.matrix(x2)), unname(as.matrix(x)))
  # with the wrong separators: a plain message naming the separators the file uses, no R text, no Instrument File suggestion
  expect_null(fix4a_q(e$read_data(f, TRUE, ",", ".", NULL, name = "delim.csv")))
  last <- shown[length(shown)]
  expect_match(last, "'delim.csv' could not be read with the settings chosen. It seems to use 'Semicolon' as the Column Separator", fixed = TRUE)
  expect_false(grepl("more columns|Instrument File|\\(", last))
  one <- tempfile(fileext = ".csv"); writeLines(c("name", "a", "b"), one)
  expect_null(fix4a_q(e$read_data(one, TRUE, ",", ".", NULL, name = "one.csv")))
  expect_match(shown[length(shown)], "does not look like a CSV table", fixed = TRUE)
  expect_false(grepl("Instrument File", shown[length(shown)], fixed = TRUE))
  # other layouts: comment lines without separators, and a line of the same width above the names
  t <- seq(0, 2, by = 0.25); y <- sin(t) + 2
  m1 <- tempfile(fileext = ".csv"); writeLines(c("Sample: mix", "Operator: A", "Time,Signal", paste(t, y, sep = ",")), m1)
  m2 <- tempfile(fileext = ".csv"); writeLines(c("Sample,mix", "Time,Signal", paste(t, y, sep = ",")), m2)
  for (m in c(m1, m2)) {
    r <- fix4a_q(e$read_data(m, TRUE, ",", ".", NULL))
    expect_equal(names(r), c("Time", "Signal"))
    expect_equal(r$Time, t)
  }
  # every bundled CSV reads exactly as a plain read.csv() with the default settings
  for (ex in list.files(system.file("extdata", package = "lcqc"), "\\.csv$", full.names = TRUE)) {
    if (identical(basename(ex), "synthetic_delim.csv")) next
    expect_identical(fix4a_q(e$read_data(ex, TRUE, ",", ".", NULL)), utils::read.csv(ex), info = basename(ex))
  }
})

# --- E09: console error at start and on a language switch ---------------------------------------------------------

test_that("The language input reports its changes as ordinary updates (E09)", {
  src <- readLines(file.path(fix4a_dir(), "app.R"), warn = FALSE)
  i <- grep("usei18n(i18n)", src, fixed = TRUE)[1]
  j <- grep("shinyi18n.subscribe", src, fixed = TRUE)[1]
  expect_false(is.na(j))
  expect_true(j > i)
  expect_match(src[j], "callback(false)", fixed = TRUE)
})

# --- fix round 7 (misc): peak boxes, 1.0.0 method files, CSV Time Unit -------------------------------------------

test_that("The peak boxes have one parser, whose errors are translated (X4)", {
  e <- fix3a_env()
  tr <- function(x) paste0("{", x, "}")
  expect_error(e$parse_peak_indices("9", 5, tr = tr), "{Peak indices out of range (}9{). Valid range: 1-}5", fixed = TRUE)
  expect_error(e$parse_peak_indices("2,x", 5, tr = tr), "{Invalid format: '}x{'. Use numbers", fixed = TRUE)
  expect_identical(e$parse_peak_indices("5,4,4", 5, keep_order = TRUE), c(5L, 4L, 4L))
  src <- list.files(file.path(fix3a_dir(), c("server_modules", "utils")), "\\.R$", full.names = TRUE)
  defs <- unlist(lapply(src, function(f) grep("parse_peak_indices\\s*<-\\s*function", readLines(f, warn = FALSE), value = TRUE)))
  expect_length(defs, 1)
})

test_that("The note for a method file of LCQC 1.0.0 names only the changes made in the modules loaded (X6)", {
  e <- fix3a_env("server_modules/settings_server.R")
  fx <- e$legacy_method_fix(list(smooth = list(signal_method = "None"), pdet = list(enable_fast_chrom = list(value = TRUE))))
  expect_match(e$legacy_method_note(fx, c("smooth", "pdet")), "it. FastChrom is off. Signal smoothing 'None' is loaded", fixed = TRUE)
  expect_false(grepl("smoothing", e$legacy_method_note(fx, "pdet")))
  expect_false(grepl("FastChrom", e$legacy_method_note(fx, "smooth")))
  expect_null(e$legacy_method_note(fx, "bline"))
  rect <- e$legacy_method_fix(list(smooth = list(signal_method = "rect"), pdet = list(enable_fast_chrom = list(value = TRUE))))
  expect_false(grepl("smoothing", e$legacy_method_note(rect, c("smooth", "pdet"))))
  off <- e$legacy_method_fix(list(smooth = list(signal_method = "rect"), pdet = list(enable_fast_chrom = list(value = FALSE))))
  expect_null(e$legacy_method_note(off, c("smooth", "pdet")))
  expect_identical(e$legacy_method_note(fx, "pdet", function(x) paste0("<", x, ">")),
                   "<This method file was saved with LCQC 1.0.0 or earlier and is loaded as that version used it.> <FastChrom is off.>")
})

test_that("Time Unit is suggested again for another time column of the same file; a unit set by hand is kept (X9)", {
  e <- fix3a_env()
  t <- seq(0, 10, by = 0.01)
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Time = t, `RT (s)` = t * 60, `RT [min]` = t, Index = seq_along(t), Signal = 100 * exp(-((t - 5)^2) / 0.5) + 1,
                              check.names = FALSE), f, row.names = FALSE)
  has <- function(txt) any(grepl(txt, e$notes, fixed = TRUE))
  fix3a_q(shiny::testServer(e$infile_read_server, args = fix3a_args(), {
    fix3a_init(e, session, input, source = "CSV File")
    session$setInputs(csvTimeUnit = "min")                                  #(the first value the browser sends)
    session$setInputs(csvFile = fix3a_upload(f)); fix3a_echo(e, session, input)
    expect_identical(c(input$timeColumn, input$csvTimeUnit), c("Time", "min"))
    e$notes <- character(0)
    session$setInputs(timeColumn = "RT..s."); fix3a_echo(e, session, input)
    expect_identical(input$csvTimeUnit, "s"); expect_true(has("appears to be in seconds: Time Unit was set to Seconds"))
    expect_equal(max(sync$infile$chromatogram[[1]]), 10)
    e$notes <- character(0)
    session$setInputs(timeColumn = "Index"); fix3a_echo(e, session, input)  #no unit in the name: back to Minutes; past 200
    expect_identical(input$csvTimeUnit, "min"); expect_true(has("set back to Minutes")); expect_true(has("go up to 1001"))
    e$notes <- character(0)
    session$setInputs(csvTimeUnit = "s"); fix3a_echo(e, session, input)     #set by hand for this file: kept
    session$setInputs(timeColumn = "RT..min."); fix3a_echo(e, session, input)
    expect_identical(input$csvTimeUnit, "s")
    expect_true(any(startsWith(e$notes, "[warning]") & grepl("appears to be in minutes, but Time Unit is Seconds, as you set it", e$notes, fixed = TRUE)))
    e$notes <- character(0)
    session$setInputs(csvFile = fix3a_upload(f, "other.csv")); fix3a_echo(e, session, input)  #a new file starts afresh
    expect_identical(input$timeColumn, "Time"); expect_false(has("as you set it"))
  }))
})
