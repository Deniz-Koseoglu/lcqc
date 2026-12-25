# server_modules/db_trace_server.R
#
# Database > Trace (design/phase2_database_spec.md 4.8): resolves what was typed or scanned (lcqc::lcqc_db_search()),
# runs lcqc::lcqc_db_trace() from that root (forward from a lot, hardware lot, test-mix lot, instrument + dates or
# packing station + dates; backward from a serial, order or return reference) and shows its sections; exports the
# report as CSV or PDF (lcqc::lcqc_trace_report(), in the language of the app) and files the PDF in the database as a
# 'trace_report' document. Other pages open it with db_navigate("trace", kind, id, label): kinds serial, lot,
# order_ref, return_ref, hardware_lot, test_mix_lot (as the search gives them) and "serials" (a list to choose from).
#
#   db_trace_root(kind, id, label, db)   the argument of lcqc::lcqc_db_trace() for a search hit: list(<arg> = value);
#                                        list(.serials = <serials>) when the hit has several columns to choose from
#
# Phase 3 (WP5 unit U-PAGESB; design/phase3_certificates_spec.md 6.2 Trace, 6.10): Verify a certificate PDF (the
# certificate dialogs' cert_verify_file action); the batches, certificates (superseded and void ones struck through),
# certificate requests and evaluations (with their cause) of lcqc::lcqc_db_trace(); search hits of kind certificate /
# verify_code (the certificate's column, backward; a lot certificate's lot, forward) and batch (its lot, forward, else
# its columns to choose from) start a trace (critique G15).
#
#   db_trace_cert_rows(certs, lang, tr)   the certificates as shown (number struck through when superseded or void)
#   db_trace_eval_rows(evals, lang, tr)   the evaluations as shown (codes labelled in the language)

# Search kinds that start a trace, and the argument of lcqc::lcqc_db_trace() each one gives.
DB_TRACE_KINDS <- c(serial = "serial", lot = "lot", order_ref = "order_ref", return_ref = "return_ref",
                    hardware_lot = "hardware_lot", test_mix_lot = "test_mix_lot",
                    certificate = "serial", certificate_number = "serial", verify_code = "serial",
                    batch = "lot", batch_number = "lot")

# The column (or lot) of a certificate document, or the lot (else the columns) of a batch.
db_trace_root_p3 <- function(kind, id, db) {
  id <- suppressWarnings(as.numeric(id))
  if (is.null(db) || !length(id) || is.na(id[1])) return(NULL)
  lcqc::lcqc_db_read(db, function(con) {
    if (kind %in% c("batch", "batch_number")) {
      b <- DBI::dbGetQuery(con, "SELECT lot_id FROM batch_run WHERE batch_id = ?", params = list(id[1]))
      if (nrow(b) && !is.na(b$lot_id[1])) return(list(lot = as.numeric(b$lot_id[1])))
      s <- DBI::dbGetQuery(con, "SELECT DISTINCT c.serial FROM batch_item bi JOIN lc_column c ON c.column_id = bi.column_id
                                  WHERE bi.batch_id = ? ORDER BY c.serial", params = list(id[1]))$serial
      return(if (length(s) == 1L) list(serial = s) else if (length(s)) list(.serials = s) else NULL)
    }
    d <- DBI::dbGetQuery(con, "SELECT column_id, lot_id FROM document WHERE document_id = ?", params = list(id[1]))
    if (!nrow(d)) NULL else if (!is.na(d$column_id[1])) list(serial = as.numeric(d$column_id[1]))
    else if (!is.na(d$lot_id[1])) list(lot = as.numeric(d$lot_id[1])) else NULL
  })
}

db_trace_cert_rows <- function(certs, lang = "en", tr = function(x) x) {
  if (!NROW(certs)) return(NULL)
  esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x)))
  gone <- certs$status %in% c("superseded", "void")
  num <- paste0(esc(certs$number), " ", tr("rev."), " ", esc(certs$revision))
  d <- data.frame(number = ifelse(gone, paste0('<s class="lcqc-db-cert-gone">', num, "</s>"), num),
                  status = esc(db_lbl(lang, "document_status", certs$status)), serial = esc(certs$serial),
                  langs = esc(certs$langs), issued_at = esc(substr(certs$issued_at, 1, 16)), issued_by = esc(certs$issued_by),
                  requested_by = esc(certs$requested_by), approved_by = esc(certs$approved_by),
                  approved_at = esc(substr(certs$approved_at, 1, 16)), verify_code = esc(certs$verify_code),
                  supersedes = ifelse(is.na(certs$supersedes_number), "",
                                      paste0(esc(certs$supersedes_number), " ", tr("rev."), " ", esc(certs$supersedes_revision))),
                  void_reason = esc(certs$void_reason), stringsAsFactors = FALSE)
  d
}

db_trace_eval_rows <- function(evals, lang = "en", tr = function(x) x) {
  if (!NROW(evals)) return(NULL)
  fl <- vapply(evals$flags, function(f) {
    v <- tryCatch(as.character(unlist(jsonlite::fromJSON(f))), error = function(e) character(0))
    if (is.na(f) || !length(v)) "" else paste(db_flag_text(v, lang), collapse = "; ")
  }, "")
  data.frame(test = evals$test, serial = ifelse(is.na(evals$serial), "", evals$serial), eval_no = evals$eval_no,
             cause = paste0(db_lbl(lang, "eval_cause", evals$cause), ifelse(evals$current %in% TRUE, paste0(" (", tr("current"), ")"), "")),
             method = paste0(evals$method_name, " v", evals$version_no,
                             ifelse(evals$spec_source %in% "one_off", paste0(" \u00b7 ", tr("One-off spec")), "")),
             auto_verdict = db_lbl(lang, "auto_verdict", evals$auto_verdict), flags = unname(fl),
             evaluated_at = substr(evals$evaluated_at, 1, 16), evaluated_by = ifelse(is.na(evals$evaluated_by), "", evals$evaluated_by),
             reason = ifelse(is.na(evals$reason), "", evals$reason), stringsAsFactors = FALSE)
}

db_trace_root <- function(kind, id, label, db = NULL) {
  if (!kind %in% names(DB_TRACE_KINDS)) return(NULL)
  if (kind %in% c("certificate", "certificate_number", "verify_code", "batch", "batch_number")) {
    return(db_trace_root_p3(kind, id, db))
  }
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
    # Verify a certificate PDF (5.6; the dialog is the certificate dialogs' action): only a database of LCQC 1.4.0
    # (schema 2) has certificates; a read-only one is checked too, an older one gets the upgrade note
    verify_ok <- reactive({
      db <- ud$lcqc_db()
      !is.null(db) && isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)
    })
    observe(shinyjs::toggle("verify", condition = verify_ok()))
    observeEvent(input$verify, {
      if (!isTRUE(verify_ok())) {
        r <- db_p3_ready(root, trs)
        return(db_alert(root, trs("Verify a certificate PDF"), as.character(r), type = "info"))
      }
      ud$lcqc_db_actions$cert_verify_file()
    })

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
      # (a certificate or batch hit that leads nowhere, or a batch of several columns without a lot: choose one)
      if (is.null(args)) {
        res(NULL)
        cands(list(text = label %||% "", rows = data.frame(kind = character(0), id = numeric(0), label = character(0))))
        return(invisible(NULL))
      }
      if (!is.null(args$.serials)) {
        res(NULL)
        cands(list(text = label %||% "", rows = data.frame(kind = "serial", id = NA_real_, label = args$.serials,
                                                           stringsAsFactors = FALSE)))
        return(invisible(NULL))
      }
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
          if (!is.null(t$certificates) || !is.null(t$evaluations))
            tags$p(style = "margin: 0 0 6px 0;",
                   sprintf(tr("%d batches, %d certificates, %d certificate requests, %d evaluations."), NROW(t$batches),
                           NROW(t$certificates), NROW(t$requests), NROW(t$evaluations))),
          div(style = "display: flex; gap: 6px; flex-wrap: wrap;",
              downloadButton(ns("csv"), tr("Export CSV"), class = "btn-sm"),
              downloadButton(ns("pdf"), tr("Export PDF"), class = "btn-sm"),
              db_write_button(ns("file_pdf"), tr("File the PDF in the database"), "box-archive", session = root, tr = trs,
                              class = "btn-default btn-sm")))
    })

    section <- function(title, d, cols = NULL, labels = NULL, escape = TRUE) {
      if (!NROW(d)) return(NULL)
      if (!is.null(cols)) d <- d[, intersect(cols, names(d)), drop = FALSE]
      tagList(tags$h5(tags$strong(title), tags$span(style = "color: #777;", paste0(" (", nrow(d), ")"))),
              DT::datatable(d, rownames = FALSE, escape = escape, options = list(dom = "tp", pageLength = 15, scrollX = TRUE)))
    }
    output$sections <- renderUI({
      t <- res()
      if (is.null(t)) return(NULL)
      l <- lang()
      sh <- t$shipments
      if (NROW(sh)) sh$undone <- ifelse(sh$undone, tr("undone"), "")
      rq <- t$requests
      if (NROW(rq)) {
        rq$status <- db_lbl(l, "request_status", rq$status)
        rq$requested_at <- substr(rq$requested_at, 1, 16)
        rq$decided_at <- substr(rq$decided_at, 1, 16)
      }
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
        # (Phase 3, 6.10)
        section(tr("Batches"), t$batches, c("number", "status", "started_at", "lot_number", "analyst", "n_files", "n_columns",
                                            "n_pass", "n_fail", "n_incomplete", "n_excluded", "not_saved")),
        section(tr("Certificates"), db_trace_cert_rows(t$certificates, l, tr), escape = FALSE),
        section(tr("Certificate requests"), rq, c("number", "revision", "status", "serial", "kind", "langs", "requested_at",
                                                  "requested_by", "reason", "deviation_ref", "decided_at", "decided_by",
                                                  "decision_reason")),
        section(tr("Evaluations"), db_trace_eval_rows(t$evaluations, l, tr)),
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
