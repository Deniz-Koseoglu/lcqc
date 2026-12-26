# server_modules/db_registers_server.R
#
# Database > Registers (design/phase2_database_spec.md 1.3, 4.3, 4.7):
#   Instruments: name, model, serial number, location, match text (one name per line: each is looked for, letter case
#                ignored, in the instrument / system name of a chromatogram file, then in its file name) with a test
#                against the file loaded in tab 1; Retire / Reactivate (reason); History; Import. With LCQC 1.4.0
#                (schema 2) also the optional qualification (Q10): qualified until (marked when past), reference. With
#                LCQC 1.5.0 (schema 3) also the instrument's extra-column volume and variance (the corrected plate
#                numbers Nc), the flow rate they were measured at and the date.
#   Test mixes:  name, lot number, expiry date (expired ones are marked; LCQC still offers them with a warning),
#                composition; Retire / Reactivate; History; Import.
# Navigation: kind 'test_mix_lot' with the test mix id shows that test mix.

# The match text as shown and edited: the text "NA" that LCQC 1.4.0 and 1.5.0 stored for an empty match text is shown
# empty, so that saving the instrument again stores it empty (detection ignores it already).
db_match_text_shown <- function(x) {
  x <- db_txt(x)
  ifelse(x == "NA", "", x)
}

# The match-text lines that are found in the texts of a file (letter case ignored): a data.frame(line, found_in).
db_match_text_test <- function(match_text, texts) {
  l <- trimws(unlist(strsplit(as.character(match_text %||% ""), "[\r\n]+")))
  l <- l[nzchar(l)]
  texts <- texts[!is.na(texts) & nzchar(texts)]
  if (!length(l)) return(data.frame(line = character(), found_in = character(), stringsAsFactors = FALSE))
  found <- vapply(l, function(x) {
    hit <- names(texts)[vapply(texts, function(t) grepl(tolower(x), tolower(t), fixed = TRUE), logical(1))]
    if (length(hit)) hit[1] else NA_character_
  }, "")
  data.frame(line = l, found_in = found, stringsAsFactors = FALSE)
}

db_registers_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    has_db <- reactive(!is.null(ud$lcqc_db()))
    rev <- reactive(ud$lcqc_db_rev())
    wb <- function(id, label, icon_name, cls = "btn-default btn-sm") db_write_button(ns(id), label, icon_name, session, tr, class = cls)
    output$help <- renderUI(db_help_icon("db_registry_help", i18n))
    output$ro_note <- renderUI(db_readonly_note(session, tr))
    reads <- function(entity) {
      req(active(), has_db())
      rev()
      x <- db_call(lcqc::lcqc_db_list, entity, include_inactive = TRUE, limit = 100000L, session = session, alert = FALSE)
      if (!is.null(x) && !isTRUE(input$retired)) x <- x[x$status != "retired", , drop = FALSE]
      x
    }
    instruments <- reactive(reads("instrument"))
    mixes <- reactive(reads("test_mix"))
    status_btn <- function(id, status) if (identical(status, "retired")) wb(id, tr("Reactivate"), "rotate-left") else
      wb(id, tr("Retire"), "box-archive")
    record_status <- function(entity, row, label) {
      to <- if (identical(row$status, "retired")) "active" else "retired"
      ud$lcqc_db_status_req <- list(entity = entity, id = row[[if (entity == "instrument") "instrument_id" else "test_mix_id"]],
                                    to = to, row_version = row$row_version)
      db_reason_modal(session, ns, "record_status", paste(trp(if (to == "retired") "Retire" else "Reactivate"), label),
                      if (to == "retired") trp("A retired record is kept with its history but is no longer offered for new work.") else NULL,
                      "rs_ok", trp(if (to == "retired") "Retire" else "Reactivate"), tr = trp)
    }
    observeEvent(input$rs_ok, {
      r <- ud$lcqc_db_status_req
      db_call(lcqc::lcqc_db_set_status, r$entity, r$id, r$to, reason = db_val(input$reason), row_version = r$row_version,
              write = TRUE, session = session, success = function(v) db_modal_close(session))
    })
    history_modal <- function(entity, id, label) {
      ev <- db_call(lcqc::lcqc_db_history, entity, id, session = session)
      db_modal(session, modalDialog(title = paste(trp("History of"), label), size = "l", easyClose = TRUE,
                                    db_history_table(ev, trp), footer = modalButton(trp("Close"))), "history")
    }

    # ==== instruments ====
    output$i_table <- DT::renderDataTable({
      x <- instruments()
      req(!is.null(x))
      df <- data.frame(x$name, db_txt(x$model), db_txt(x$serial_no), db_txt(x$location),
                       gsub("\n", " | ", db_match_text_shown(x$match_text), fixed = TRUE),
                       vapply(x$status, function(s) as.character(db_badge("record", s, tr)), ""), stringsAsFactors = FALSE)
      names(df) <- c(tr("Name"), tr("Model"), tr("Instrument serial number"), tr("Location"), tr("Match text"), tr("Status"))
      # (LCQC 1.4.0: the qualification, optional; a date in the past is marked)
      if (!is.null(x$qualified_until)) {
        qu <- as.character(x$qualified_until)
        past <- !is.na(qu) & qu < format(Sys.Date())
        df[[tr("Qualified until")]] <- paste0(db_fmt_date(qu), ifelse(past, paste0(" ", intToUtf8(0x26a0), " ", tr("expired")), ""))
        df[[tr("Qualification reference")]] <- db_txt(x$qualification_ref %||% rep(NA_character_, nrow(x)))
      }
      # (LCQC 1.5.0: the extra-column values, optional)
      if (!is.null(x$ec_variance_ul2)) {
        f <- function(v) ifelse(is.na(v), "", format(signif(as.numeric(v), 4), trim = TRUE))
        df[[tr("Extra-Column Volume (µL)")]] <- f(x$ec_volume_ul)
        df[[tr("Extra-Column Variance (µL²)")]] <- f(x$ec_variance_ul2)
      }
      db_dt(df, escape = setdiff(seq_along(df), 6))
    })
    i_sel <- reactive({
      x <- instruments()
      i <- input$i_table_rows_selected
      if (is.null(x) || !length(i) || i[1] > nrow(x)) NULL else x[i[1], , drop = FALSE]
    })
    output$i_toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      s <- i_sel()
      tagList(wb("i_new", tr("New instrument"), "plus", "btn-success btn-sm"),
              if (!is.null(s)) tagList(wb("i_edit", tr("Edit"), "pen"), status_btn("i_status", s$status),
                                       actionButton(ns("i_hist"), tr("History"), icon = icon("clock-rotate-left"), class = "btn-default btn-sm")),
              wb("i_import", tr("Import..."), "file-import"))
    })
    instrument_form <- function(r = NULL) {
      ud$lcqc_db_instr_edit <- r
      test_res(NULL)
      v <- function(f) if (is.null(r)) "" else db_txt(r[[f]])
      num <- function(f) if (is.null(r) || is.null(r[[f]]) || is.na(r[[f]])) NA else as.numeric(r[[f]])
      db_modal(session, modalDialog(
        title = if (is.null(r)) trp("New instrument") else paste(trp("Edit instrument"), r$name), easyClose = FALSE,
        textInput(ns("if_name"), paste(trp("Name"), "*"), value = v("name"), width = "100%"),
        fluidRow(column(4, textInput(ns("if_model"), trp("Model"), value = v("model"))),
                 column(4, textInput(ns("if_sn"), trp("Instrument serial number"), value = v("serial_no"))),
                 column(4, textInput(ns("if_loc"), trp("Location"), value = v("location")))),
        textAreaInput(ns("if_match"), trp("Match text: one name per line, as the files name this instrument"),
                      value = if (is.null(r)) "" else db_match_text_shown(r$match_text),
                      width = "100%", rows = 3),
        actionButton(ns("if_test"), trp("Test with the loaded file"), icon = icon("vial"), class = "btn-default btn-sm"),
        uiOutput(ns("if_test_res")),
        # (LCQC 1.4.0, Q10: optional; checked only when Settings > Certificates requires a qualified instrument)
        if (db_cols_schema2(session)) fluidRow(
          column(4, db_date_input(ns("if_qual_until"), trp("Qualified until"),
                                  value = if (is.null(r) || is.null(r$qualified_until) || is.na(r$qualified_until)) NA
                                          else as.Date(r$qualified_until))),
          column(8, textInput(ns("if_qual_ref"), trp("Qualification reference"), value = v("qualification_ref"),
                              width = "100%", placeholder = trp("For example the OQ/PQ report number")))),
        # (LCQC 1.5.0, schema 3: optional; batches run on the instrument use them for the corrected plate numbers)
        if (db_cols_schema3(session)) tagList(
          tags$label(trp("Extra-column band broadening"), style = "margin-top: 6px;"),
          tags$p(class = "lcqc-db-muted", style = "font-size: 12px; margin-bottom: 4px;",
                 trp("Measured with a zero-dead-volume union in place of the column (Performance Metrics, Theoretical Plates: Measure from this chromatogram). Batches run on this instrument use these values for the plate numbers corrected for the instrument (Nc).")),
          fluidRow(
            column(3, numericInput(ns("if_ec_vol"), trp("Extra-Column Volume (µL)"), value = num("ec_volume_ul"), min = 0, step = 0.1)),
            column(3, numericInput(ns("if_ec_var"), trp("Extra-Column Variance (µL²)"), value = num("ec_variance_ul2"), min = 0, step = 0.1)),
            column(3, numericInput(ns("if_ec_flow"), trp("Measured at flow rate (mL/min)"), value = num("ec_flow_ml_min"), min = 0, step = 0.01)),
            column(3, db_date_input(ns("if_ec_on"), trp("Measured on"),
                                    value = if (is.null(r) || is.null(r$ec_measured_on) || is.na(r$ec_measured_on)) NA
                                            else as.Date(r$ec_measured_on))))),
        textAreaInput(ns("if_notes"), trp("Notes"), value = v("notes"), width = "100%", rows = 2),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("if_save"), trp("Save"), class = "btn-primary"))
      ), if (is.null(r)) "instrument_new" else "instrument_edit")
    }
    observeEvent(input$i_new, instrument_form())
    observeEvent(input$i_edit, instrument_form(isolate(i_sel())))
    test_res <- reactiveVal(NULL)
    observeEvent(input$if_test, {
      md <- tryCatch(isolate(sync$infile$metadata), error = function(e) NULL)
      fname <- tryCatch(isolate(sync$status_bar$file_name), error = function(e) NULL)
      one <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_character_ else as.character(x[1])
      texts <- c(instrument_name = one(if (is.list(md)) md$instrument_name %||% md$system_name else NULL),
                 file_name = one(if (!is.null(fname) && !identical(fname, "-")) fname else if (is.list(md)) md$file_name))
      test_res(list(texts = texts, res = db_match_text_test(input$if_match, texts)))
    })
    output$if_test_res <- renderUI({
      r <- test_res()
      if (is.null(r)) return(NULL)
      t <- r$texts
      if (all(is.na(t))) return(tags$p(class = "lcqc-db-warn", tr("No chromatogram file is loaded (tab 1).")))
      res <- r$res
      div(style = "margin: 6px 0; font-size: 12.5px;",
          div(class = "lcqc-db-muted", tr("Instrument name in the file:"), " ", tags$code(db_txt(t[["instrument_name"]])), " \u00b7 ",
              tr("File name:"), " ", tags$code(db_txt(t[["file_name"]]))),
          if (!nrow(res)) div(class = "lcqc-db-warn", tr("No match text yet."))
          else lapply(seq_len(nrow(res)), function(i) div(
            if (!is.na(res$found_in[i])) tags$span(class = "lcqc-db-ok", "\u2713") else tags$span(class = "lcqc-db-err", "\u2717"),
            " ", tags$code(res$line[i]), " ",
            if (!is.na(res$found_in[i])) tr(if (res$found_in[i] == "instrument_name") "found in the instrument name" else "found in the file name")
            else tr("not found"))))
    })
    observeEvent(input$if_save, {
      r <- ud$lcqc_db_instr_edit
      vals <- list(name = db_val(input$if_name), model = db_val(input$if_model), serial_no = db_val(input$if_sn),
                   location = db_val(input$if_loc), match_text = db_val(input$if_match), notes = db_val(input$if_notes))
      if (db_cols_schema2(session)) {
        vals$qualified_until <- db_date_val(input$if_qual_until)
        vals$qualification_ref <- db_val(input$if_qual_ref)
      }
      if (db_cols_schema3(session)) {
        n <- function(x) { x <- suppressWarnings(as.numeric(x)); if (!length(x) || is.na(x[1])) NA else x[1] }
        vals$ec_volume_ul <- n(input$if_ec_vol)
        vals$ec_variance_ul2 <- n(input$if_ec_var)
        vals$ec_flow_ml_min <- n(input$if_ec_flow)
        vals$ec_measured_on <- db_date_val(input$if_ec_on)
      }
      db_call(lcqc::lcqc_db_register_save, "instrument", vals, id = r$instrument_id, row_version = r$row_version,
              write = TRUE, session = session, success = function(id) {
                test_res(NULL)
                db_modal_close(session)
              })
    })
    observeEvent(input$i_status, {
      s <- isolate(i_sel())
      record_status("instrument", s, s$name)
    })
    observeEvent(input$i_hist, {
      s <- isolate(i_sel())
      history_modal("instrument", s$instrument_id, s$name)
    })

    # ==== test mixes ====
    found <- reactiveVal(NULL)
    output$t_table <- DT::renderDataTable({
      x <- mixes()
      req(!is.null(x))
      exp <- !is.na(x$expires_on) & as.logical(x$expired %||% FALSE)
      df <- data.frame(x$name, x$lot_number, paste0(db_fmt_date(x$expires_on), ifelse(exp, paste0(" \u26a0 ", tr("expired")), "")),
                       db_txt(x$composition), vapply(x$status, function(s) as.character(db_badge("record", s, tr)), ""),
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Name"), tr("Lot number"), tr("Expires on"), tr("Composition"), tr("Status"))
      f <- found()
      sel <- if (!is.null(f)) which(x$test_mix_id == f) else NULL
      DT::datatable(df, rownames = FALSE, escape = setdiff(seq_along(df), 5),
                    selection = list(mode = "single", selected = if (length(sel)) sel else NULL),
                    options = list(pageLength = 25, dom = "ftip", scrollX = TRUE))
    })
    t_sel <- reactive({
      x <- mixes()
      i <- input$t_table_rows_selected
      if (is.null(x) || !length(i) || i[1] > nrow(x)) NULL else x[i[1], , drop = FALSE]
    })
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (identical(nav$page, "registers") && identical(nav$kind, "test_mix_lot") && !is.null(nav$id)) {
        updateTabsetPanel(session, "tab", selected = "test_mixes")
        found(as.numeric(nav$id))
      }
    }, ignoreInit = TRUE)
    output$t_found <- renderUI({
      f <- found()
      x <- mixes()
      if (is.null(f) || is.null(x)) return(NULL)
      r <- x[x$test_mix_id == f, , drop = FALSE]
      if (!nrow(r)) return(NULL)
      div(class = "lcqc-db-banner lcqc-db-banner-info", icon("magnifying-glass"), " ", tr("Test mix"), " ", tags$strong(r$name),
          " \u00b7 ", tr("Lot number"), " ", tags$strong(r$lot_number), " \u00b7 ", tr("Expires on"), " ", db_fmt_date(r$expires_on),
          actionButton(ns("t_found_close"), "\u2715", class = "btn-default btn-sm"))
    })
    observeEvent(input$t_found_close, found(NULL))
    output$t_toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      s <- t_sel()
      tagList(wb("t_new", tr("New test mix"), "plus", "btn-success btn-sm"),
              if (!is.null(s)) tagList(wb("t_edit", tr("Edit"), "pen"), status_btn("t_status", s$status),
                                       actionButton(ns("t_hist"), tr("History"), icon = icon("clock-rotate-left"), class = "btn-default btn-sm")),
              wb("t_import", tr("Import..."), "file-import"))
    })
    mix_form <- function(r = NULL) {
      ud$lcqc_db_mix_edit <- r
      v <- function(f) if (is.null(r)) "" else db_txt(r[[f]])
      db_modal(session, modalDialog(
        title = if (is.null(r)) trp("New test mix") else paste(trp("Edit test mix"), r$name, r$lot_number), easyClose = FALSE,
        fluidRow(column(6, textInput(ns("tf_name"), paste(trp("Name"), "*"), value = v("name"), width = "100%")),
                 column(6, textInput(ns("tf_lot"), paste(trp("Lot number"), "*"), value = v("lot_number"), width = "100%"))),
        db_date_input(ns("tf_exp"), trp("Expires on"), value = if (is.null(r) || is.na(r$expires_on)) NA else as.Date(r$expires_on)),
        textAreaInput(ns("tf_comp"), trp("Composition"), value = v("composition"), width = "100%", rows = 2),
        textAreaInput(ns("tf_notes"), trp("Notes"), value = v("notes"), width = "100%", rows = 2),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("tf_save"), trp("Save"), class = "btn-primary"))
      ), if (is.null(r)) "test_mix_new" else "test_mix_edit")
    }
    observeEvent(input$t_new, mix_form())
    observeEvent(input$t_edit, mix_form(isolate(t_sel())))
    observeEvent(input$tf_save, {
      r <- ud$lcqc_db_mix_edit
      vals <- list(name = db_val(input$tf_name), lot_number = db_val(input$tf_lot), expires_on = db_date_val(input$tf_exp),
                   composition = db_val(input$tf_comp), notes = db_val(input$tf_notes))
      db_call(lcqc::lcqc_db_register_save, "test_mix", vals, id = r$test_mix_id, row_version = r$row_version,
              write = TRUE, session = session, success = function(id) db_modal_close(session))
    })
    observeEvent(input$t_status, {
      s <- isolate(t_sel())
      record_status("test_mix", s, paste(s$name, s$lot_number))
    })
    observeEvent(input$t_hist, {
      s <- isolate(t_sel())
      history_modal("test_mix", s$test_mix_id, paste(s$name, s$lot_number))
    })

    imp <- db_import_server("import", i18n)
    observeEvent(input$i_import, imp$open("instruments"))
    observeEvent(input$t_import, imp$open("test_mixes"))
    invisible(NULL)
  })
}
