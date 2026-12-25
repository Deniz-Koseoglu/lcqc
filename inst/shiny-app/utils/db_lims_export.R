# utils/db_lims_export.R
#
# Exports for a LIMS (design/phase6_trending_exports_testmixes_spec.md 3.4, 11; Phase 6 unit E2). Self-contained
# pieces that the pages call:
#
#   db_lims_button(id, tr)                 the "Export for LIMS..." button (a read: also on a read-only database)
#   db_lims_scope(key, label, ids, filter, n, ask_current)
#                                          one choice of "which analyses" in the dialog: explicit analysis ids (the
#                                          selection, or every row of the page's current filter: exported as listed,
#                                          current_only = FALSE, so invalidated rows the page shows are exported too)
#                                          or a filter of lcqc_db_export() (batch =, lot =, product =, serial =, from =,
#                                          to =) with the "Only analyses that count" box (ask_current; default on)
#   db_lims_scopes_rows(sel, all, tr)      the two scopes of a table page: the selection and every row of the filter
#   db_lims_scope_lot(lot_id, tr, n)       every analysis of a lot (its child lots included)
#   db_lims_export_server(input, output, session, scopes, stem, tr, prefix = "lims", i18n = NULL)
#                                          the dialog: opens on input[[prefix]]; CSV / JSON (lcqc-results v1, the
#                                          package's own writers) or ANDI .cdf files in a zip (lcqc_db_export_andi());
#                                          download output <prefix>_dl. The last export is kept in
#                                          session$userData$lcqc_lims_last (tests).
#   db_lims_ids(db, scope, current_only)   the analysis ids of a scope
#   db_lims_write(db, ids, format, file, sep, bom, signal, tr)
#                                          writes one export file; list(format, n, n_total, problems)
#   db_lims_settings_card(input, output, session, tr, notify)
#                                          Database > Settings, card "LIMS export" (output$lims): default format,
#                                          separator and byte order mark of this computer (lcqc_prefs_lims())
#   db_lims_tab9_server(input, output, session, sync, tr)
#                                          tab 9: "Save chromatogram as ANDI (.cdf)" (output$andi_ui, output$andi_dl)
#                                          for the open chromatogram; works without a database
#   db_lims_tab9_write(file, sync, input, session)
#
# Nothing is exported automatically (decision D6: no export folder).

# The CSV separators offered (preference value -> character).
DB_LIMS_SEPS <- c(comma = ",", semicolon = ";", tab = "\t")
DB_LIMS_FORMATS <- c("csv", "json", "andi")

db_lims_button <- function(id, tr = function(x) x, class = "btn-default btn-sm") {
  actionButton(id, tr("Export for LIMS..."), icon = icon("file-export"), class = class)
}

db_lims_scope <- function(key, label, ids = NULL, filter = NULL, n = NA_integer_, ask_current = FALSE) {
  if (!is.null(ids)) {
    ids <- unique(suppressWarnings(as.numeric(ids)))
    ids <- ids[!is.na(ids)]
    n <- length(ids)
  }
  list(key = key, label = label, ids = ids, filter = filter, n = n, ask_current = isTRUE(ask_current))
}

# The selection and every row of the current filter of a table page (Analyses). 'sel', 'all': analysis ids.
db_lims_scopes_rows <- function(sel, all, tr = function(x) x) {
  sel <- unique(stats::na.omit(suppressWarnings(as.numeric(sel))))
  all <- unique(stats::na.omit(suppressWarnings(as.numeric(all))))
  out <- list()
  if (length(sel)) out$selection <- db_lims_scope("selection", sprintf(tr("The selected analyses (%d)"), length(sel)), ids = sel)
  out$filter <- db_lims_scope("filter", sprintf(tr("Every analysis of the current filter (%d)"), length(all)), ids = all)
  out
}

# Every analysis of a lot and its child lots ('n': the number when known).
db_lims_scope_lot <- function(lot_id, tr = function(x) x, n = NA_integer_) {
  list(lot = db_lims_scope("lot", tr("Every analysis of this lot and its child lots"), filter = list(lot = as.numeric(lot_id)),
                           n = n, ask_current = TRUE))
}

# The analysis ids of a scope (ordered by the time saved).
db_lims_ids <- function(db, scope, current_only = TRUE) {
  if (!is.null(scope$ids)) return(scope$ids)
  f <- scope$filter %||% list()
  as.numeric(lcqc::lcqc_db_read(db, function(con) {
    v2 <- isTRUE(lcqc:::.lcqc_con_schema(con) >= 2L)
    do.call(lcqc:::.lcqc_export_select, c(list(con, v2), f, list(current_only = isTRUE(current_only))))
  }))
}

# Writes the export of the analyses 'ids' to 'file'. CSV and JSON come from one export object (the same values as
# lcqc_db_export(ids = ids, current_only = FALSE)); ANDI writes one .cdf per analysis into the zip 'file'.
db_lims_write <- function(db, ids, format = c("csv", "json", "andi"), file, sep = ",", bom = FALSE, signal = "raw",
                          tr = function(x) x) {
  format <- match.arg(format)
  ids <- unique(as.numeric(ids))
  if (!length(ids)) stop(tr("No analyses to export."), call. = FALSE)
  if (format == "andi") {
    tmp <- tempfile(fileext = ".zip")
    on.exit(unlink(tmp), add = TRUE)
    idx <- lcqc::lcqc_db_export_andi(db, ids, zip = tmp, signal = if (identical(signal, "processed")) "processed" else "raw")
    ok <- !is.na(idx$file)
    probs <- idx[!ok, c("a_number", "problem"), drop = FALSE]
    if (!any(ok) || !file.exists(tmp)) {
      stop(paste(c(tr("No chromatogram could be written."), paste0(probs$a_number, ": ", probs$problem)), collapse = "\n"),
           call. = FALSE)
    }
    file.copy(tmp, file, overwrite = TRUE)
    return(list(format = format, n = sum(ok), n_total = nrow(idx), problems = probs, index = idx))
  }
  x <- lcqc:::.lcqc_db_export_object(db, ids = ids, current_only = FALSE)
  bytes <- if (format == "csv") lcqc:::.lcqc_export_csv(x, sep = sep, bom = isTRUE(bom)) else lcqc:::.lcqc_export_json(x)
  writeBin(bytes, file)
  list(format = format, n = length(x$analyses), n_total = length(ids), problems = NULL)
}

# A file-name part: letters, digits, '.', '_' and '-' only.
db_lims_stem <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]+", "_", paste(as.character(x), collapse = "_"))
  if (!nzchar(gsub("_", "", x, fixed = TRUE))) "export" else x
}

# The dialog. 'scopes': a function (called isolated when the button is pressed) giving a named list of
# db_lims_scope(); 'stem': a function giving the file-name part (e.g. the batch number).
db_lims_export_server <- function(input, output, session, scopes, stem = function() "", tr = function(x) x,
                                  prefix = "lims", i18n = NULL) {
  ns <- session$ns
  ud <- session$userData
  id <- function(s) paste0(prefix, "_", s)
  trp <- db_tr(session)
  cur <- new.env(parent = emptyenv())
  observeEvent(input[[prefix]], {
    sc <- tryCatch(isolate(scopes()), error = function(e) NULL)
    sc <- Filter(function(s) is.na(s$n) || s$n > 0, sc %||% list())
    if (!length(sc)) return(db_alert(session, trp("Export for LIMS"), trp("No analyses to export."), "info"))
    cur$scopes <- sc
    cur$stem <- tryCatch(db_lims_stem(isolate(stem())), error = function(e) "export")
    p <- lcqc_prefs_lims()
    keys <- names(sc)
    ask <- keys[vapply(sc, function(s) isTRUE(s$ask_current), logical(1))]
    js_in <- function(k) sprintf("input['%s'] == '%s'", ns(id("format")), k)
    db_modal(session, modalDialog(
      title = tagList(tr("Export for LIMS"), if (!is.null(i18n)) db_help_icon("db_export_help", i18n)),
      easyClose = TRUE,
      radioButtons(ns(id("format")), tr("Format"), choiceValues = DB_LIMS_FORMATS, selected = p$format,
                   choiceNames = list(tr("CSV (one row per value)"), tr("JSON (one object per analysis)"),
                                      tr("ANDI chromatograms (.cdf files in a zip file)"))),
      radioButtons(ns(id("scope")), tr("Analyses"), choiceValues = keys, selected = keys[1],
                   choiceNames = unname(lapply(sc, function(s) s$label))),
      if (length(ask)) conditionalPanel(
        sprintf("[%s].indexOf(input['%s']) >= 0", paste0("'", ask, "'", collapse = ","), ns(id("scope"))),
        checkboxInput(ns(id("current")), tr("Only analyses that count (not invalidated, superseded or retested)"), TRUE)),
      conditionalPanel(js_in("csv"), div(class = "lcqc-db-filters",
        selectInput(ns(id("sep")), tr("Separator"), selected = p$sep, width = "200px",
                    choices = stats::setNames(names(DB_LIMS_SEPS), c(tr("Comma (,)"), tr("Semicolon (;)"), tr("Tab")))),
        checkboxInput(ns(id("bom")), tr("Byte order mark (for spreadsheet programs)"), p$bom))),
      conditionalPanel(js_in("andi"),
        radioButtons(ns(id("signal")), tr("Signal"), choiceValues = c("raw", "processed"), selected = "raw",
                     choiceNames = list(tr("As acquired (the channel used, before baseline correction)"),
                                        tr("Processed (baseline-corrected and smoothed)")))),
      tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
             tr("The CSV and JSON layouts are fixed and versioned (lcqc-results, version 1), so a LIMS import keeps working. Nothing is exported automatically.")),
      footer = tagList(modalButton(tr("Close")), downloadButton(ns(id("dl")), tr("Download"), class = "btn-primary"))
    ), "lims_export")
  })
  # the dialog's choices (the preferences of this computer for a choice not made)
  opts <- function() {
    p <- lcqc_prefs_lims()
    fmt <- input[[id("format")]] %||% p$format
    if (!fmt %in% DB_LIMS_FORMATS) fmt <- "csv"
    sk <- input[[id("sep")]] %||% p$sep
    sep <- if (isTRUE(sk %in% names(DB_LIMS_SEPS))) DB_LIMS_SEPS[[sk]] else ","
    list(format = fmt, scope = input[[id("scope")]] %||% names(cur$scopes)[1], current = !isFALSE(input[[id("current")]]),
         sep = sep, bom = isTRUE(input[[id("bom")]] %||% p$bom), signal = input[[id("signal")]] %||% "raw")
  }
  output[[id("dl")]] <- downloadHandler(
    filename = function() {
      o <- isolate(opts())
      paste0(if (o$format == "andi") "lcqc-chromatograms_" else "lcqc-results_", cur$stem %||% "export",
             c(csv = ".csv", json = ".json", andi = ".zip")[[o$format]])
    },
    content = function(file) {
      o <- isolate(opts())
      db <- isolate(ud$lcqc_db())
      sc <- cur$scopes[[o$scope]]
      r <- tryCatch({
        if (is.null(db)) stop(trp("No database is open."), call. = FALSE)
        if (is.null(sc)) stop(trp("No analyses to export."), call. = FALSE)
        ids <- db_lims_ids(db, sc, current_only = if (sc$ask_current) o$current else FALSE)
        if (!length(ids)) stop(trp("No analyses to export."), call. = FALSE)
        db_lims_write(db, ids, o$format, file, sep = o$sep, bom = o$bom, signal = o$signal, tr = trp)
      }, error = function(e) e)
      if (inherits(r, "condition")) {
        ud$lcqc_lims_last <- list(error = conditionMessage(r))
        db_alert(session, trp("Export for LIMS"), conditionMessage(r), "error")
        stop(r)
      }
      ud$lcqc_lims_last <- c(r, list(scope = o$scope, sep = o$sep, bom = o$bom))
      if (NROW(r$problems)) {
        db_alert(session, trp("Export for LIMS"),
                 paste(c(sprintf(trp("%d of %d chromatograms were written. Not written:"), as.integer(r$n), as.integer(r$n_total)),
                         paste0(r$problems$a_number, ": ", r$problems$problem)), collapse = "\n"), "warning")
      } else {
        tryCatch(showNotification(sprintf(trp("%d analyses exported."), as.integer(r$n)), duration = 6, session = session),
                 error = function(e) NULL)
      }
    })
  invisible(NULL)
}

# ---- Database > Settings: the card "LIMS export" (preferences of this computer) ------------------------------------
db_lims_settings_card <- function(input, output, session, tr = function(x) x, notify = NULL) {
  ns <- session$ns
  trp <- db_tr(session)
  output$lims <- renderUI({
    p <- lcqc_prefs_lims()
    tagList(
      tags$h4(icon("file-export"), " ", tr("LIMS export")),
      div(class = "lcqc-db-filters",
          selectInput(ns("lims_pref_format"), tr("Default format"), selected = p$format, width = "260px",
                      choices = stats::setNames(DB_LIMS_FORMATS, c(tr("CSV (one row per value)"), tr("JSON (one object per analysis)"),
                                                                   tr("ANDI chromatograms (.cdf files in a zip file)")))),
          selectInput(ns("lims_pref_sep"), tr("Separator"), selected = p$sep, width = "200px",
                      choices = stats::setNames(names(DB_LIMS_SEPS), c(tr("Comma (,)"), tr("Semicolon (;)"), tr("Tab")))),
          checkboxInput(ns("lims_pref_bom"), tr("Byte order mark (for spreadsheet programs)"), p$bom),
          actionButton(ns("lims_pref_save"), tr("Save"), icon = icon("floppy-disk"), class = "btn-default btn-sm")),
      tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
             tr("The defaults of the Export for LIMS... dialog on this computer. Nothing is exported automatically: export from the Analyses, Batches or Lots page, or with lcqc_db_export() in a script."))
    )
  })
  observeEvent(input$lims_pref_save, {
    lcqc_prefs_lims_set(format = input$lims_pref_format, sep = input$lims_pref_sep, bom = isTRUE(input$lims_pref_bom))
    txt <- trp("Saved on this computer.")
    if (is.function(notify)) notify(txt) else tryCatch(showNotification(txt, duration = 6, session = session), error = function(e) NULL)
  })
  invisible(NULL)
}

# ---- Tab 9: the open chromatogram as an ANDI file (no database needed) ----------------------------------------------

# The file name of the open chromatogram's ANDI file.
db_lims_tab9_name <- function(md) {
  f <- if (is.list(md)) md$file_name else NULL
  base <- if (length(f) && !is.na(f[1]) && nzchar(f[1])) tools::file_path_sans_ext(basename(f[1])) else "chromatogram"
  paste0(db_lims_stem(base), ".cdf")
}

# Writes the open chromatogram (as read, in the RT window of tab 1: the channel used, before baseline correction) with
# the final peak table (the integration, else the detection, without the excluded peaks; names of the armed method's
# identification, else the file's) and the metadata of the file and tab 9. Returns the file path, invisibly.
db_lims_tab9_write <- function(file, sync, input, session) {
  ch <- shiny::isolate(sync$infile$chromatogram)
  if (!is.data.frame(ch) || !nrow(ch)) stop("No chromatogram is loaded.", call. = FALSE)
  md <- shiny::isolate(sync$infile$metadata)
  if (!is.list(md)) md <- list()
  txt <- function(v) {
    v <- if (is.null(v) || !length(v)) NA_character_ else trimws(as.character(v[1]))
    if (is.na(v) || !nzchar(v)) NA_character_ else v
  }
  ud <- session$userData
  link <- ud$lcqc_db_link
  link_get <- function(k) if (shiny::is.reactivevalues(link)) shiny::isolate(link[[k]]) else NULL
  live <- tryCatch(db_arm_live(sync), error = function(e) NULL)
  pk <- if (is.list(live) && is.data.frame(live$peaks) && nrow(live$peaks)) live$peaks else NULL
  if (!is.null(pk)) {
    pk$name <- as.character(pk$peak_name)
    idn <- link_get("ident")
    id <- if (is.list(idn) && is.data.frame(idn$ident)) idn$ident else NULL
    if (!is.null(id) && all(c("peak_no", "name") %in% names(id))) {
      id <- id[!is.na(id$peak_no), , drop = FALSE]
      k <- match(pk$peak_no, id$peak_no)
      pk$name[!is.na(k)] <- as.character(id$name[k[!is.na(k)]])
    }
  }
  inj <- txt(md$acquired_raw)
  if (!is.na(inj)) {
    u <- tryCatch(lcqc::lcqc_acquired_utc(md$acquired_raw, md$acquired_source), error = function(e) NULL)
    if (is.list(u) && !is.na(txt(u$at))) inj <- u$at
  }
  armed <- link_get("armed")
  serial <- txt(link_get("serial")) %|na|% txt(input$tpars_sn)
  meta <- list(sample_name = txt(md$sample_name), sample_id = txt(md$sample_id), operator_name = txt(input$tpars_oper),
               injection_date_time_stamp = inj,
               experiment_title = txt(paste(stats::na.omit(c(serial, txt(md$sample_name))), collapse = " ")),
               company_method_name = if (is.list(armed)) txt(armed$label) else NA_character_,
               detector_name = txt(input$tpars_detect), detector_unit = txt(md$signal_unit),
               source_file_reference = txt(md$file_name))
  meta <- meta[!vapply(meta, function(v) is.null(v) || is.na(v), logical(1))]
  lcqc::lcqc_write_andi(ch, file, peaks = pk, meta = meta)
  ud$lcqc_lims_tab9_last <- list(file = file, n_points = nrow(ch), n_peaks = NROW(pk), meta = meta)
  invisible(file)
}

db_lims_tab9_server <- function(input, output, session, sync, tr = function(x) x) {
  ns <- session$ns
  output$andi_ui <- renderUI({
    if (!is.data.frame(sync$infile$chromatogram)) return(NULL)
    div(style = "margin-top: 8px;",
        downloadButton(ns("andi_dl"), tr("Save chromatogram as ANDI (.cdf)"), class = "btn-default", style = "width: 100%;",
                       title = tr("The chromatogram as read (before baseline correction) with the final peak table, as an ANDI netCDF file that other chromatography software and LIMS read.")))
  })
  output$andi_dl <- downloadHandler(
    filename = function() db_lims_tab9_name(shiny::isolate(sync$infile$metadata)),
    content = function(file) {
      r <- tryCatch(db_lims_tab9_write(file, sync, input, session), error = function(e) e)
      if (inherits(r, "condition")) {
        msg <- sprintf(tr("The chromatogram could not be written: %s"), conditionMessage(r))
        tryCatch(showNotification(msg, type = "error", duration = 10, session = session), error = function(e) NULL)
        stop(r)
      }
    })
  invisible(NULL)
}
