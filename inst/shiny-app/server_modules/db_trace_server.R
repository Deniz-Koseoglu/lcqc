# server_modules/db_trace_server.R
#
# Database > Trace (design/phase2_database_spec.md 4.8): resolves what was typed or scanned (lcqc::lcqc_db_search()),
# runs lcqc::lcqc_db_trace() from that root (forward from a lot, hardware lot, test-mix lot, instrument + dates or
# packing station + dates; backward from a serial, order or return reference) and shows its sections; exports the
# report as CSV or PDF (lcqc::lcqc_trace_report(), in the language of the app) and files the PDF in the database as a
# 'trace_report' document. Other pages open it with db_navigate("trace", kind, id, label): kinds serial, lot,
# order_ref, return_ref, hardware_lot, test_mix_lot (as the search gives them) and "serials" (a list to choose from).
#
#   db_trace_root(kind, id, label, db)   the argument of lcqc::lcqc_db_trace() for a search hit: list(<arg> = value)

# Search kinds that start a trace, and the argument of lcqc::lcqc_db_trace() each one gives.
DB_TRACE_KINDS <- c(serial = "serial", lot = "lot", order_ref = "order_ref", return_ref = "return_ref",
                    hardware_lot = "hardware_lot", test_mix_lot = "test_mix_lot")

db_trace_root <- function(kind, id, label, db = NULL) {
  if (!kind %in% names(DB_TRACE_KINDS)) return(NULL)
  val <- switch(kind,
    serial = if (!is.null(id) && !is.na(id)) as.numeric(id) else label,
    lot = if (!is.null(id) && !is.na(id)) as.numeric(id) else label,
    test_mix_lot = if (!is.null(db) && !is.null(id) && !is.na(id)) lcqc::lcqc_db_get(db, "test_mix", id = id)$lot_number else label,
    label)
  stats::setNames(list(val), DB_TRACE_KINDS[[kind]])
}

db_trace_server <- function(id, i18n, sync, config, main_input, main_session, active, ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    ud <- session$userData
    db_app_init(root)
    tr <- function(x) i18n$t(x)
    trs <- db_tr(root)
    res <- reactiveVal(NULL)
    cands <- reactiveVal(NULL)

    output$help <- renderUI(if (exists("db_help_icon", mode = "function")) db_help_icon("db_history_help", i18n))

    output$pick_value_ui <- renderUI({
      ud$lcqc_db_rev()
      if (identical(input$pick_kind, "instrument")) {
        ins <- if (!is.null(ud$lcqc_db())) db_call(lcqc::lcqc_db_list, "instrument", include_inactive = TRUE, alert = FALSE, session = root)
        selectInput(ns("pick_value"), tr("Instrument"), width = "100%",
                    choices = if (NROW(ins)) stats::setNames(as.character(ins$instrument_id), ins$name) else character(0))
      } else {
        textInput(ns("pick_value"), tr("Packing station"), width = "100%")
      }
    })

    run <- function(args, label = NULL) {
      cands(NULL)
      t <- db_call(function(db, a) do.call(lcqc::lcqc_db_trace, c(list(db), a)), args, session = root)
      if (is.null(t)) return(invisible(NULL))
      t$label <- label %||% as.character(unlist(args)[1])
      res(t)
      invisible(t)
    }
    ud$lcqc_db_trace_run <- function(args, label = NULL) run(args, label)

    resolve <- function(text) {
      text <- trimws(as.character(text %||% ""))
      if (!nzchar(text)) return(invisible(NULL))
      hits <- db_call(lcqc::lcqc_db_search, text, session = root)
      if (is.null(hits)) return(invisible(NULL))
      hits <- hits[hits$kind %in% names(DB_TRACE_KINDS), , drop = FALSE]
      if (!nrow(hits)) {
        res(NULL)
        cands(list(text = text, rows = hits))
        return(invisible(NULL))
      }
      if (nrow(hits) == 1L) {
        run(db_trace_root(hits$kind[1], hits$id[1], hits$label[1], ud$lcqc_db()), hits$label[1])
      } else {
        res(NULL)
        cands(list(text = text, rows = hits))
      }
    }
    observeEvent(input$go, resolve(input$root_text))
    observeEvent(input$root_submit, resolve(input$root_submit))
    observeEvent(input$go_pick, {
      v <- input$pick_value %||% ""
      if (!nzchar(v)) return()
      d <- input$pick_dates
      args <- if (identical(input$pick_kind, "instrument")) list(instrument = as.numeric(v)) else list(station = v)
      args$from <- if (length(d) && !is.na(d[1])) format(d[1])
      args$to <- if (length(d) > 1 && !is.na(d[2])) format(d[2])
      run(args, v)
    })

    output$candidates <- renderUI({
      c1 <- cands()
      if (is.null(c1)) return(NULL)
      if (!nrow(c1$rows)) return(tags$p(style = "color: #777;", tr("Nothing found for"), " ", tags$strong(c1$text)))
      div(style = "margin: 6px 0;", tags$span(style = "color: #555;", tr("Choose what to trace:")), " ",
          lapply(seq_len(nrow(c1$rows)), function(i) {
            tags$button(type = "button", class = "btn btn-default btn-xs", style = "margin: 2px;",
                        onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'});", ns("cand"), i),
                        tags$span(style = "color: #777;", tr(db_kind_label(c1$rows$kind[i]))), " ", c1$rows$label[i])
          }))
    })
    observeEvent(input$cand, {
      c1 <- cands()
      i <- as.integer(input$cand)
      if (is.null(c1) || is.na(i) || i > nrow(c1$rows)) return()
      r <- c1$rows[i, ]
      run(db_trace_root(r$kind, r$id, r$label, ud$lcqc_db()), r$label)
    })

    # navigation from other pages (column card Trace report, Analyses > Trace report, search)
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (!identical(nav$page, "trace")) return()
      if (identical(nav$kind, "serials")) {
        s <- as.character(unlist(nav$id))
        if (length(s) == 1L) return(run(list(serial = s), s))
        cands(list(text = nav$label %||% "", rows = data.frame(kind = "serial", id = NA_real_, label = s, stringsAsFactors = FALSE)))
        res(NULL)
      } else if (!is.null(nav$kind) && nav$kind %in% names(DB_TRACE_KINDS)) {
        run(db_trace_root(nav$kind, nav$id %||% NA, nav$label, ud$lcqc_db()), nav$label)
      }
    }, ignoreInit = TRUE)

    output$header <- renderUI({
      t <- res()
      if (is.null(t)) return(NULL)
      dir <- if (identical(t$direction, "forward")) tr("Forward trace") else tr("Backward trace")
      n_att <- NROW(t$attention)
      div(class = "lcqc-db-card", style = "padding: 8px 12px;",
          tags$h4(style = "margin: 0 0 6px 0;", icon("route"), " ", dir, ": ", tags$code(t$label %||% "")),
          tags$p(style = "margin: 0 0 6px 0;",
                 sprintf(tr("%d columns, %d shipments, %d analyses, %d documents."), NROW(t$columns), NROW(t$shipments),
                         NROW(t$analyses), NROW(t$documents)),
                 if (n_att) tags$span(style = "color: #c62828; margin-left: 8px;", icon("triangle-exclamation"), " ",
                                      sprintf(tr("%d columns need attention."), n_att))),
          div(style = "display: flex; gap: 6px; flex-wrap: wrap;",
              downloadButton(ns("csv"), tr("Export CSV"), class = "btn-sm"),
              downloadButton(ns("pdf"), tr("Export PDF"), class = "btn-sm"),
              db_write_button(ns("file_pdf"), tr("File the PDF in the database"), "box-archive", session = root, tr = trs,
                              class = "btn-default btn-sm")))
    })

    section <- function(title, d, cols = NULL, labels = NULL) {
      if (!NROW(d)) return(NULL)
      if (!is.null(cols)) d <- d[, intersect(cols, names(d)), drop = FALSE]
      tagList(tags$h5(tags$strong(title), tags$span(style = "color: #777;", paste0(" (", nrow(d), ")"))),
              DT::datatable(d, rownames = FALSE, options = list(dom = "tp", pageLength = 15, scrollX = TRUE)))
    }
    output$sections <- renderUI({
      t <- res()
      if (is.null(t)) return(NULL)
      sh <- t$shipments
      if (NROW(sh)) sh$undone <- ifelse(sh$undone, tr("undone"), "")
      tagList(
        section(tr("Recall list (every order these columns were shipped against)"), t$recall),
        section(tr("Attention"), t$attention),
        section(tr("Columns"), t$columns, c("serial", "status", "attention", "part_number", "lot_number", "packed_on",
                                            "packing_station", "hardware_lot", "latest_verdict", "tested_on", "n_analyses",
                                            "n_retests", "order_ref", "shipped_on")),
        section(tr("Shipments"), sh, c("serial", "order_ref", "shipped_on", "shipped_by", "returned_on", "return_ref",
                                       "return_reason", "undone", "undo_reason")),
        section(tr("Analyses"), t$analyses, c("a_number", "serial", "saved_at", "injected_at", "verdict", "relation",
                                              "method", "method_version_no", "method_match", "instrument", "instrument_source",
                                              "test_mix", "test_mix_lot", "analyst", "lcqc_version", "N_USP_min", "Tf_max",
                                              "Rs_USP_min", "file_sha256")),
        section(tr("Documents"), t$documents, c("document_id", "kind", "title", "issued_at", "issued_by", "file_sha256")),
        section(tr("Lots"), t$lots),
        section(tr("Products"), t$products),
        section(tr("History"), t$events, c("event_id", "at", "by_login", "entity", "entity_id", "action", "from_status",
                                           "to_status", "reason")))
    })

    lang <- function() {
      l <- main_input$selected_language %||% "en"
      if (l %in% c("en", "ru", "tr")) l else "en"
    }
    fname <- function(ext) paste0("lcqc-trace-", gsub("[^A-Za-z0-9._-]", "_", res()$label %||% "report"), "-", format(Sys.Date()), ".", ext)
    output$csv <- downloadHandler(filename = function() fname("csv"),
                                  content = function(file) lcqc::lcqc_trace_report(res(), file, format = "csv"))
    output$pdf <- downloadHandler(filename = function() fname("pdf"),
                                  content = function(file) lcqc::lcqc_trace_report(res(), file, format = "pdf", lang = isolate(lang())))
    observeEvent(input$file_pdf, {
      t <- res()
      if (is.null(t)) return()
      f <- file.path(tempdir(), fname("pdf"))
      ok <- tryCatch({ lcqc::lcqc_trace_report(t, f, format = "pdf", lang = lang()); TRUE }, error = function(e) {
        db_alert(root, trs("Trace"), conditionMessage(e), "error")
        FALSE
      })
      if (!ok) return()
      cols <- t$columns$column_id
      lot <- if (identical(t$root$kind, "lot")) t$root$value else NULL
      links <- if (length(cols)) data.frame(entity = "column", entity_id = cols, role = "subject") else NULL
      if (is.null(lot) && !length(cols)) {
        db_alert(root, trs("Trace"), trs("The trace has no column or lot to file the report with."), "info")
        return()
      }
      # (archived in the I/O process, with a time limit: 3.3)
      if (!db_write_check(root)) return()
      (ud$lcqc_db_io_fun %||% db_io_job)(
        function(db, file, lot, column, title, links) {
          lcqc::lcqc_db_add_document(db, file, "trace_report", lot = lot, column = column, title = title, links = links)
        },
        args = list(db = isolate(ud$lcqc_db()), file = f, lot = lot, column = if (is.null(lot)) cols[1],
                    title = paste(trs("Trace report"), t$label), links = links),
        timeout = getOption("lcqc.db_io_get_s", 30) + 30, label = "file trace report", session = root,
        on_done = function(r) {
          db_after_write(root)
          showNotification(trs("The trace report was filed in the database."), type = "message", session = root)
        },
        on_timeout = function(cnd) db_handle_condition(cnd, root, state_change = FALSE),
        on_error = function(cnd) db_handle_condition(cnd, root))
    })
    invisible(NULL)
  })
}
