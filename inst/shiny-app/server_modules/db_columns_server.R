# server_modules/db_columns_server.R
#
# Database > Columns (design/phase2_database_spec.md 1.3, 4.5): the columns of the filters as a tile board (one lot)
# or a table; New columns (first serial + count, or a pasted / scanned list, with a live check of every serial:
# ok / pattern / exists); Ship (order reference, scanned serials or all passed columns of a lot, each with the
# reason it cannot ship); Return (date, RMA / complaint reference, reason); the column card (header, attention with
# Resolve, shipments, analyses with Open / Download / Invalidate, documents, timeline; Change status, Edit, Ship,
# Return, Undo shipping, Repack, Test this column, Trace report, Overlay with lot / with the product reference).
# Open, Overlay and Test this column go through session$userData$lcqc_db_actions (WP4).
#
# Navigation (db_navigate()): kind 'serial' or 'column' opens the card of column 'id'; 'order_ref', 'return_ref',
# 'hardware_lot' and 'attention' list those columns; 'lot' shows the lot's board.

db_columns_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    has_db <- reactive(!is.null(ud$lcqc_db()))
    rev <- reactive(ud$lcqc_db_rev())
    notify <- function(text, type = "message") {
      tryCatch(showNotification(text, type = type, duration = 6, session = session), error = function(e) NULL)
      ud$lcqc_db_last_note <- text
    }

    output$help <- renderUI(db_help_icon("db_registry_help", i18n))
    output$ro_note <- renderUI(db_readonly_note(session, tr))

    # ---- registry lists for the choices ----
    products <- reactive({
      req(active(), has_db())
      rev()
      db_call(lcqc::lcqc_db_list, "product", include_inactive = TRUE, session = session, alert = FALSE)
    })
    lots <- reactive({
      req(active(), has_db())
      rev()
      db_call(lcqc::lcqc_db_list, "lot", include_inactive = TRUE, limit = 100000L, session = session, alert = FALSE)
    })
    lines <- reactive({
      req(active(), has_db())
      rev()
      db_call(lcqc::lcqc_db_list, "product_line", include_inactive = TRUE, session = session, alert = FALSE)
    })
    observe({
      p <- products()
      req(!is.null(p))
      updateSelectizeInput(session, "f_product", choices = stats::setNames(as.character(p$product_id),
                                                                         paste(p$part_number, p$name, sep = " \u2014 ")),
                           selected = isolate(input$f_product))
    })
    observe({
      l <- lots()
      req(!is.null(l))
      updateSelectizeInput(session, "f_lot", choices = c(stats::setNames("", trp("All lots")),
                                                         stats::setNames(as.character(l$lot_id), l$lot_number)),
                           selected = isolate(input$f_lot) %||% "")
    })

    # ---- what is listed: the filters, or a navigation request (order / return reference, hardware lot, a lot) ----
    restrict_rv <- reactiveVal(NULL)   # list(label, filters, ids, snap)
    restrict <- function(x) {
      if (missing(x)) return(restrict_rv())
      if (!is.null(x)) x$snap <- isolate(filter_inputs())
      restrict_rv(x)
    }
    # the filter inputs (NULL, "" and NA alike), to see whether the user changed one
    filter_inputs <- function() {
      v <- lapply(c("f_product", "f_lot", "f_status", "f_attention", "f_mismatch", "f_from", "f_to", "f_station",
                    "f_hw", "f_order"), function(k) {
        x <- input[[k]]
        if (is.null(x) || !length(x) || identical(x, "") || isFALSE(x) || (length(x) == 1L && is.na(x))) NULL else x
      })
      v
    }
    filters <- reactive({
      r <- restrict()
      if (!is.null(r)) return(r$filters)
      f <- list()
      if (length(input$f_product)) f$product <- as.numeric(input$f_product)
      if (nzchar(input$f_lot %||% "")) f$lot <- as.numeric(input$f_lot)
      if (length(input$f_status)) f$status <- input$f_status
      if (isTRUE(input$f_attention)) f$attention <- TRUE
      if (isTRUE(input$f_mismatch)) f$pattern_mismatch <- TRUE
      if (length(input$f_from) && !is.na(input$f_from)) f$packed_from <- format(as.Date(input$f_from))
      if (length(input$f_to) && !is.na(input$f_to)) f$packed_to <- format(as.Date(input$f_to))
      txt <- c(f_station = "station", f_hw = "hardware_lot", f_order = "order_ref")
      for (k in names(txt)) {
        v <- db_val(input[[k]])
        if (!is.na(v)) f[[txt[[k]]]] <- v
      }
      f
    })
    cols <- reactive({
      req(active(), has_db())
      rev()
      f <- filters()
      x <- db_call(lcqc::lcqc_db_list, "column", filters = f, include_inactive = FALSE, session = session, alert = FALSE)
      r <- restrict()
      if (!is.null(x) && !is.null(r$ids)) x <- x[x$column_id %in% r$ids, , drop = FALSE]
      x
    })
    # one lot in effect: its board
    one_lot <- reactive({
      f <- filters()
      if (length(f$lot) != 1L) return(NULL)
      l <- lots()
      row <- l[l$lot_id == f$lot, , drop = FALSE]
      if (!nrow(row)) return(NULL)
      row
    })
    n_attention <- reactive({
      req(active(), has_db())
      rev()
      x <- db_call(lcqc::lcqc_db_list, "column", filters = list(attention = TRUE), include_inactive = TRUE,
                   session = session, alert = FALSE)
      if (is.null(x)) 0L else nrow(x)
    })

    output$toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      na <- n_attention()
      tagList(
        db_write_button(ns("new"), tr("New columns"), "plus", session, tr, class = "btn-success btn-sm"),
        db_write_button(ns("ship"), tr("Ship"), "truck", session, tr, class = "btn-primary btn-sm"),
        db_write_button(ns("ret"), tr("Return"), "rotate-left", session, tr),
        actionButton(ns("attention"), paste0(tr("Attention"), " (", na, ")"), icon = icon("triangle-exclamation"),
                     class = if (na > 0) "btn-warning btn-sm" else "btn-default btn-sm"),
        db_write_button(ns("import"), tr("Import..."), "file-import", session, tr)
      )
    })

    output$restrict_note <- renderUI({
      r <- restrict()
      if (is.null(r)) return(NULL)
      div(class = "lcqc-db-banner lcqc-db-banner-info", icon("filter"), " ", tr("Showing:"), " ", tags$strong(r$label),
          actionButton(ns("show_all"), tr("Show the filters again"), icon = icon("xmark"), class = "btn-default btn-sm"))
    })
    observeEvent(input$show_all, restrict(NULL))
    observeEvent(input$attention, restrict(list(label = trp("Attention"), filters = list(attention = TRUE))))

    # any change of a filter ends a navigation request
    observe({
      now <- filter_inputs()
      r <- isolate(restrict_rv())
      if (!is.null(r) && !identical(now, r$snap)) restrict(NULL)
    })

    output$summary <- renderUI({
      x <- cols()
      req(!is.null(x))
      l <- one_lot()
      if (!is.null(l)) {
        return(div(style = "margin: 6px 0; font-weight: 500;", db_lot_summary(x, l$lot_number, tr), " ",
                   if (!identical(l$status, "open")) db_badge("lot", l$status, tr)))
      }
      n <- db_status_counts(x)
      n <- n[n > 0]
      div(style = "margin: 6px 0; color: #555;", sprintf(tr("%d columns:"), nrow(x)), " ",
          paste(vapply(names(n), function(s) paste(n[[s]], db_code_text("column", s, tr)), ""), collapse = " \u00b7 "))
    })
    show_board <- reactive(!identical(input$view, "table") && !is.null(one_lot()))
    output$board <- renderUI({
      x <- cols()
      req(!is.null(x))
      if (!show_board()) {
        if (!identical(input$view, "table") && nrow(x)) {
          return(tags$p(class = "lcqc-db-muted", icon("circle-info"), " ",
                        tr("Choose one lot to see its columns as tiles.")))
        }
        return(NULL)
      }
      db_tile_board(x, ns("tile"), tr)
    })
    # key metrics of the deciding analysis of each column (when one lot is shown)
    key_metrics <- reactive({
      l <- one_lot()
      if (is.null(l)) return(NULL)
      rev()
      km <- list(list(metric = "N_USP", peak = list(by = "min")), list(metric = "Tf", peak = list(by = "max")))
      db_call(lcqc::lcqc_db_analyses, lot = l$lot_id, key_metrics = km, current_only = TRUE, session = session,
              alert = FALSE)
    })
    table_df <- reactive({
      x <- cols()
      req(!is.null(x))
      if (show_board()) return(NULL)
      st <- vapply(x$status, function(s) as.character(db_badge("column", s, tr)), "")
      df <- data.frame(x$serial, db_txt(x$part_number), db_txt(x$lot_number), st,
                       vapply(x$latest_verdict, function(v) db_code_text("verdict", if (is.na(v)) NA else v, tr), ""),
                       db_fmt_date(x$tested_at), db_txt(x$order_ref), db_fmt_date(x$packed_on),
                       ifelse(is.na(x$attention), "", "\u26a0"), stringsAsFactors = FALSE)
      names(df) <- c(tr("Serial number"), tr("Product"), tr("Lot"), tr("Status"), tr("Latest verdict"), tr("Tested on"),
                     tr("Order reference"), tr("Packed on"), tr("Attention"))
      km <- key_metrics()
      if (!is.null(km) && nrow(km)) {
        for (k in c("N_USP [min]", "Tf [max]")) {
          if (k %in% names(km)) df[[k]] <- db_num(km[[k]][match(x$deciding_analysis_id, km$analysis_id)])
        }
      }
      df
    })
    output$table <- DT::renderDataTable({
      df <- table_df()
      req(!is.null(df))
      db_dt(df, escape = setdiff(seq_along(df), 4))
    })
    observeEvent(input$table_rows_selected, {
      x <- isolate(cols())
      i <- input$table_rows_selected
      if (is.null(x) || !length(i) || i[1] > nrow(x)) return()
      open_card(x$column_id[i[1]])
      # (the row is unselected again, so that a second click on it opens the card again)
      tryCatch(DT::selectRows(DT::dataTableProxy("table", session = session), NULL), error = function(e) NULL)
    })
    observeEvent(input$tile, open_card(input$tile))

    # ---- navigation ----
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (!identical(nav$page, "columns") || is.null(nav$kind)) return()
      lab <- nav$label %||% ""
      switch(nav$kind,
        serial = , column = if (!is.null(nav$id) && !is.na(nav$id)) open_card(nav$id),
        order_ref = restrict(list(label = paste(trp("Order reference"), lab), filters = list(order_ref = lab))),
        hardware_lot = restrict(list(label = paste(trp("Hardware lot"), lab), filters = list(hardware_lot = lab))),
        attention = restrict(list(label = trp("Attention"), filters = list(attention = TRUE))),
        lot = restrict(list(label = paste(trp("Lot"), lab), filters = list(lot = as.numeric(nav$id)))),
        return_ref = {
          tc <- db_call(lcqc::lcqc_db_trace, return_ref = lab, session = session)
          ids <- if (is.null(tc)) numeric(0) else tc$columns$column_id
          restrict(list(label = paste(trp("Return reference"), lab), filters = list(), ids = ids))
          if (length(ids) == 1L) open_card(ids)
        },
        NULL)
    }, ignoreInit = TRUE)

    # ==== the column card ====
    card_id <- reactiveVal(NULL)
    card <- reactive({
      id <- card_id()
      req(!is.null(id), has_db())
      rev()
      db_call(lcqc::lcqc_db_column, as.numeric(id), session = session)
    })
    open_card <- function(id) {
      card_id(as.numeric(id))
      db_modal(session, modalDialog(uiOutput(ns("card")), size = "l", easyClose = TRUE,
                                    footer = modalButton(tr("Close"))), "column_card")
    }
    db_columns_card_outputs(input, output, session, card, card_id, open_card, i18n, products, lots, notify)

    # ==== New columns ====
    db_columns_new_outputs(input, output, session, products, lots, lines, restrict, i18n, notify, main_input)

    # ==== Ship, Return ====
    ship <- db_columns_ship_outputs(input, output, session, lots, i18n, notify, open_card, card_id)
    ship_list <- ship$ship_list

    # ==== Import ====
    imp <- db_import_server("import", i18n)
    observeEvent(input$import, imp$open("columns"))

    invisible(NULL)
  })
}

# Dimensions of a product: "150 x 4.6 mm, 5 \u00b5m, 100 \u00c5".
db_product_dims <- function(p) {
  if (is.null(p) || !nrow(p)) return("")
  num <- function(x) if (is.null(x) || is.na(x)) NULL else format(x, trim = TRUE)
  a <- c(if (!is.null(num(p$length_mm[1])) || !is.null(num(p$id_mm[1])))
           paste0(num(p$length_mm[1]) %||% "?", " x ", num(p$id_mm[1]) %||% "?", " mm"),
         if (!is.null(num(p$particle_um[1]))) paste0(num(p$particle_um[1]), " \u00b5m"),
         if (!is.null(num(p$pore_A[1]))) paste0(num(p$pore_A[1]), " \u00c5"))
  paste(a, collapse = ", ")
}

# ---- the column card ---------------------------------------------------------------------------------------------------

db_columns_card_outputs <- function(input, output, session, card, card_id, open_card, i18n, products, lots, notify) {
  ns <- session$ns
  ud <- session$userData
  tr <- function(x) i18n$t(x)
  trp <- db_tr(session)

  output$card <- renderUI({
    cd <- card()
    if (is.null(cd)) return(tags$p(tr("The record was not found in the database.")))
    ud$lcqc_db()
    co <- cd$column
    p <- cd$product
    st <- co$status
    wb <- function(id, label, icon_name, cls = "btn-default btn-sm") db_write_button(ns(id), label, icon_name, session, tr, class = cls)
    allowed <- cd$allowed_status
    manual <- allowed[allowed$mode == "manual", , drop = FALSE]
    has_att <- !is.na(co$attention)
    nre <- suppressWarnings(as.numeric(co$n_retests))
    an <- cd$analyses
    # analyses with their actions
    an_tab <- if (nrow(an)) {
      df <- data.frame(
        A = sprintf("A-%06d", as.integer(an$analysis_id)),
        a = db_fmt_time(an$saved_at),
        b = vapply(seq_len(nrow(an)), function(i) as.character(db_badge("verdict", if (is.na(an$verdict[i])) "none" else an$verdict[i], tr)), ""),
        c = paste0(db_txt(an$method_name), ifelse(is.na(an$version_no), "", paste0(" v", an$version_no)),
                   ifelse(is.na(an$method_match), "", ifelse(an$method_match == 1, " \u2713", " \u26a0"))),
        d = paste0(db_txt(an$instrument_name), ifelse(is.na(an$instrument_source), "",
                   paste0(" (", vapply(an$instrument_source, function(s) db_code_text("instrument_source", s, tr), ""), ")"))),
        e = db_txt(an$analyst),
        f = paste0(ifelse(!is.na(an$retest_of), paste0("\u21bb ", tr("Retest")), ""),
                   ifelse(!is.na(an$reprocess_of), paste0("\u27f2 ", tr("Re-processing")), ""),
                   ifelse(an$deciding, paste0(" \u2605 ", tr("Deciding")), "")),
        g = vapply(seq_len(nrow(an)), function(i) {
          id <- format(an$analysis_id[i], scientific = FALSE)
          act <- function(input_id, label) sprintf(
            "<a href='#' onclick=\"Shiny.setInputValue('%s', %s, {priority: 'event'}); return false;\">%s</a>",
            ns(input_id), id, htmltools::htmlEscape(label))
          dl <- sprintf(
            "<a href='#' onclick=\"Shiny.setInputValue('%s', %s, {priority: 'event'}); return false;\">%s</a>",
            ns("an_dl_id"), id, htmltools::htmlEscape(tr("Download .lcqc")))
          paste(c(act("an_open", tr("Open")), dl,
                  if (is.na(an$invalidated_at[i]) && db_writable(session)) act("an_invalidate", tr("Invalidate"))),
                collapse = " \u00b7 ")
        }, ""),
        stringsAsFactors = FALSE)
      names(df) <- c("", tr("Saved on"), tr("Verdict"), tr("Method version"), tr("Instrument"), tr("Analyst"), "", "")
      inval <- !is.na(an$invalidated_at) | !an$current
      tags$table(class = "table table-condensed lcqc-db-table",
                 tags$thead(tags$tr(lapply(names(df), tags$th))),
                 tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(
                   class = if (inval[i]) "lcqc-db-struck",
                   title = if (!is.na(an$invalid_reason[i])) an$invalid_reason[i],
                   lapply(seq_along(df), function(j) tags$td(HTML(if (j %in% c(3, 8)) df[i, j] else htmltools::htmlEscape(df[i, j]))))))))
    } else tags$p(class = "lcqc-db-muted", tr("No analyses yet."))
    sh <- cd$shipments
    sh_tab <- if (nrow(sh)) {
      df <- data.frame(db_txt(sh$order_ref), db_fmt_date(sh$shipped_on), db_txt(sh$shipped_by), db_fmt_date(sh$returned_on),
                       db_txt(sh$return_ref), db_txt(sh$return_reason),
                       ifelse(is.na(sh$undone_at), "", paste(trp("Undone:"), db_txt(sh$undo_reason))),
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Order reference"), tr("Shipped on"), tr("Shipped by"), tr("Returned on"), tr("Return reference"),
                     tr("Return reason"), "")
      db_html_table(df, row_style = ifelse(is.na(sh$undone_at), "", "text-decoration: line-through; color: #999;"))
    } else tags$p(class = "lcqc-db-muted", tr("Never shipped."))
    docs <- cd$documents
    doc_tab <- if (nrow(docs)) {
      df <- data.frame(db_txt(docs$title), vapply(docs$kind, function(k) db_code_text("document_kind", k, tr), ""),
                       db_fmt_time(docs$issued_at), db_txt(docs$issued_by), stringsAsFactors = FALSE)
      names(df) <- c(tr("Title"), tr("Kind"), tr("Issued"), tr("By"))
      db_html_table(df)
    } else tags$p(class = "lcqc-db-muted", tr("No documents."))
    tagList(
      tags$h4(style = "margin-top: 0;", icon("vial"), " ", co$serial, " ", db_badge("column", st, tr),
              if (!is.na(nre) && nre > 0) tags$span(class = "lcqc-db-muted", paste0(" \u21bb ", tr("retest"), " x ", nre)),
              if (isTRUE(co$pattern_ok == 0)) tags$span(class = "lcqc-db-warn", title = tr("Does not match the serial pattern"), " \u26a0")),
      if (has_att) div(class = "lcqc-db-att-banner", icon("triangle-exclamation"), " ",
                       tags$strong(db_code_text("attention", co$attention, tr)), " (", db_fmt_time(co$attention_at), "). ",
                       tr("This column was shipped and its passing test changed afterwards. Check with the customer as your procedure says, then close the attention with a reason."),
                       " ", wb("card_resolve", tr("Resolve"), "check", "btn-warning btn-sm")),
      div(class = "lcqc-db-kv",
          tags$span(tr("Product")), tags$span(paste0(p$part_number, " \u2014 ", db_txt(p$name)),
                                              if (nzchar(db_product_dims(p))) paste0(" (", db_product_dims(p), ")")),
          tags$span(tr("Lot")), tags$span(if (!is.na(co$lot_id)) tagList(
            actionLink(ns("card_lot"), co$lot_number), " ",
            if (nrow(cd$lot) && !identical(cd$lot$status, "open")) db_badge("lot", cd$lot$status, tr)) else
              tags$span(class = "lcqc-db-warn", tr("No lot"))),
          tags$span(tr("Packed on")), tags$span(db_fmt_date(co$packed_on)),
          tags$span(tr("Packing station")), tags$span(db_txt(co$packing_station)),
          tags$span(tr("Hardware lot")), tags$span(db_txt(co$hardware_lot)),
          tags$span(tr("Packed by")), tags$span(db_txt(co$packed_by)),
          tags$span(tr("Order reference")), tags$span(db_txt(co$order_ref)),
          if (!is.na(co$notes)) tagList(tags$span(tr("Notes")), tags$span(co$notes))),
      div(class = "lcqc-db-toolbar",
          if (nrow(manual)) wb("card_status", tr("Change status"), "arrows-rotate"),
          wb("card_edit", tr("Edit"), "pen"),
          if (st %in% c("passed", "returned")) wb("card_ship", tr("Ship"), "truck", "btn-primary btn-sm"),
          if (identical(st, "shipped")) wb("card_return", tr("Return"), "rotate-left"),
          if (identical(st, "shipped")) wb("card_unship", tr("Undo shipping"), "rotate-left"),
          if (st %in% c("failed", "returned")) wb("card_repack", tr("Repack"), "box-open"),
          actionButton(ns("card_test"), tr("Test this column"), icon = icon("vial-circle-check"), class = "btn-default btn-sm"),
          actionButton(ns("card_trace"), tr("Trace report"), icon = icon("route"), class = "btn-default btn-sm"),
          if (!is.na(co$lot_id)) actionButton(ns("card_overlay_lot"), tr("Overlay with lot"), icon = icon("chart-line"),
                                              class = "btn-default btn-sm"),
          if (nrow(p) && !is.na(p$reference_analysis_id)) actionButton(ns("card_overlay_ref"), tr("Overlay with product reference"),
                                                                       icon = icon("chart-line"), class = "btn-default btn-sm")),
      div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Shipments"))), sh_tab),
      div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Analyses"))), an_tab,
          div(style = "display: none;", downloadButton(ns("an_download"), "download"))),
      div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Documents"))), doc_tab),
      div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Timeline"))), db_history_table(cd$events, tr))
    )
  })

  cur <- function() shiny::isolate(card())
  back <- function() {
    id <- shiny::isolate(card_id())
    if (!is.null(id)) open_card(id)
  }

  observeEvent(input$card_lot, {
    co <- cur()$column
    db_navigate("lots", kind = "lot", id = co$lot_id, label = co$lot_number, session = session)
    db_modal_close(session)
  })
  observeEvent(input$an_open, {
    db_modal_close(session)
    ud$lcqc_db_actions$open(as.numeric(input$an_open))
  })
  # Download .lcqc: the archived file is fetched in the I/O process and given the registry as the database says now
  # (2.6, db_lcqc_prepare()); then the hidden download button serves the local copy.
  an_dl <- reactiveVal(NULL)
  observeEvent(input$an_dl_id, {
    id <- as.numeric(input$an_dl_id)
    db_lcqc_prepare(session, id, function(path) {
      an_dl(list(id = id, path = path))
      shinyjs::click(ns("an_download"), asis = TRUE)
    })
  })
  output$an_download <- downloadHandler(
    filename = function() sprintf("A-%06d.lcqc", as.integer(isolate(an_dl())$id %||% 0)),
    content = function(file) {
      p <- isolate(an_dl())$path
      if (is.null(p) || !file.exists(p)) stop("The analysis file is not ready.")
      file.copy(p, file, overwrite = TRUE)
    })
  observeEvent(input$card_test, {
    co <- cur()$column
    db_modal_close(session)
    ud$lcqc_db_actions$link(co$column_id, armed = TRUE, serial = co$serial)
  })
  observeEvent(input$card_trace, {
    co <- cur()$column
    db_modal_close(session)
    db_navigate("trace", kind = "serial", id = co$column_id, label = co$serial, session = session)
  })
  observeEvent(input$card_overlay_lot, {
    co <- cur()$column
    a <- db_call(lcqc::lcqc_db_analyses, lot = co$lot_id, current_only = TRUE, limit = 50L, session = session)
    if (is.null(a)) return()
    db_modal_close(session)
    ud$lcqc_db_actions$overlay(a$analysis_id)
  })
  observeEvent(input$card_overlay_ref, {
    cd <- cur()
    ids <- c(cd$analyses$analysis_id[cd$analyses$current], cd$product$reference_analysis_id)
    db_modal_close(session)
    ud$lcqc_db_actions$overlay(unique(stats::na.omit(ids)))
  })

  # ---- status changes with a reason ----
  observeEvent(input$card_status, {
    cd <- cur()
    m <- cd$allowed_status[cd$allowed_status$mode == "manual", , drop = FALSE]
    ch <- stats::setNames(m$to_status, vapply(m$to_status, function(s) db_code_text("column", s, trp), ""))
    db_reason_modal(session, ns, "column_status", paste(trp("Change status of"), cd$column$serial),
                    trp("Only the changes the database allows from this status are offered."), "card_status_ok",
                    trp("Change status"), tr = trp,
                    extra = selectInput(ns("card_status_to"), trp("New status"), choices = ch))
  })
  observeEvent(input$card_status_ok, {
    cd <- cur()
    db_call(lcqc::lcqc_db_set_status, "column", cd$column$column_id, input$card_status_to,
            reason = db_val(input$reason), row_version = cd$column$row_version, write = TRUE, session = session,
            success = function(v) back())
  })
  reason_action <- function(btn, name, title, text, ok, ok_label, fun, ...) {
    observeEvent(input[[btn]], {
      co <- cur()$column
      db_reason_modal(session, ns, name, paste(trp(title), co$serial), if (!is.null(text)) trp(text), ok, trp(ok_label),
                      tr = trp)
    })
    observeEvent(input[[ok]], {
      co <- cur()$column
      db_call(fun, co$serial, reason = db_val(input$reason), write = TRUE, session = session,
              success = function(v) {
                notify(paste(co$serial, "\u2014", trp(ok_label)))
                back()
              })
    })
  }
  reason_action("card_resolve", "attention_resolve", "Resolve the attention of",
                "Say what was done (for example: customer informed, column recalled).", "card_resolve_ok", "Resolve",
                lcqc::lcqc_db_attention_resolve)
  reason_action("card_unship", "unship", "Undo the shipping of",
                "The shipment stays in the history, struck through.", "card_unship_ok", "Undo shipping",
                lcqc::lcqc_db_unship)
  observeEvent(input$card_repack, {
    co <- cur()$column
    l <- lots()
    l <- l[l$status != "closed", , drop = FALSE]
    db_reason_modal(session, ns, "repack", paste(trp("Repack"), co$serial),
                    trp("The column keeps its serial number and goes back to 'packed'."), "card_repack_ok", trp("Repack"),
                    tr = trp, extra = tagList(
                      selectizeInput(ns("repack_lot"), trp("Lot of the repacking"),
                                     choices = c(stats::setNames("", trp("Same lot")), stats::setNames(as.character(l$lot_id), l$lot_number))),
                      textInput(ns("repack_station"), trp("Packing station"), value = db_txt(co$packing_station)),
                      db_date_input(ns("repack_on"), trp("Packed on"), value = Sys.Date())))
  })
  observeEvent(input$card_repack_ok, {
    co <- cur()$column
    lot <- if (nzchar(input$repack_lot %||% "")) as.numeric(input$repack_lot) else NULL
    db_call(lcqc::lcqc_db_repack, co$serial, reason = db_val(input$reason), lot = lot,
            packed_on = db_date_val(input$repack_on) %|na|% format(Sys.Date()), station = db_val(input$repack_station),
            write = TRUE, session = session, success = function(v) back())
  })
  observeEvent(input$an_invalidate, {
    id <- as.numeric(input$an_invalidate)
    db_reason_modal(session, ns, "invalidate", sprintf("%s A-%06d", trp("Invalidate"), as.integer(id)),
                    trp("The analysis stays visible, struck through, and no longer counts for the column's status."),
                    "an_invalidate_ok", trp("Invalidate"), tr = trp, ok_class = "btn-danger")
    session$userData$lcqc_db_inval_id <- id
  })
  observeEvent(input$an_invalidate_ok, {
    cd <- cur()
    id <- session$userData$lcqc_db_inval_id
    rv <- cd$analyses$row_version[cd$analyses$analysis_id == id]
    db_call(lcqc::lcqc_db_invalidate, id, reason = db_val(input$reason), row_version = rv[1], write = TRUE,
            session = session, success = function(v) back())
  })

  # ---- edit ----
  observeEvent(input$card_edit, {
    co <- cur()$column
    p <- products()
    l <- lots()
    db_modal(session, modalDialog(
      title = paste(trp("Edit column"), co$serial), easyClose = FALSE,
      textInput(ns("ed_serial"), trp("Serial number"), value = co$serial),
      selectizeInput(ns("ed_product"), trp("Product"), choices = stats::setNames(as.character(p$product_id), p$part_number),
                     selected = as.character(co$product_id)),
      selectizeInput(ns("ed_lot"), trp("Lot"), choices = c(stats::setNames("", trp("No lot")),
                                                         stats::setNames(as.character(l$lot_id), l$lot_number)),
                     selected = if (is.na(co$lot_id)) "" else as.character(co$lot_id)),
      db_date_input(ns("ed_packed_on"), trp("Packed on"), value = if (is.na(co$packed_on)) NA else as.Date(co$packed_on)),
      textInput(ns("ed_station"), trp("Packing station"), value = db_txt(co$packing_station)),
      textInput(ns("ed_hw"), trp("Hardware lot"), value = db_txt(co$hardware_lot)),
      textInput(ns("ed_by"), trp("Packed by"), value = db_txt(co$packed_by)),
      textAreaInput(ns("ed_notes"), trp("Notes"), value = db_txt(co$notes), width = "100%"),
      if (isTRUE(as.numeric(co$n_analyses) > 0) || nrow(cur()$analyses)) db_reason_ui(ns, "reason", "Reason", tr = trp),
      footer = tagList(modalButton(trp("Cancel")), actionButton(ns("card_edit_ok"), trp("Save"), class = "btn-primary"))
    ), "column_edit")
  })
  observeEvent(input$card_edit_ok, {
    co <- cur()$column
    vals <- list(serial = db_val(input$ed_serial), product = as.numeric(input$ed_product),
                 lot = if (nzchar(input$ed_lot %||% "")) as.numeric(input$ed_lot) else NA,
                 packed_on = db_date_val(input$ed_packed_on), packing_station = db_val(input$ed_station),
                 hardware_lot = db_val(input$ed_hw), packed_by = db_val(input$ed_by), notes = db_val(input$ed_notes))
    db_call(lcqc::lcqc_db_column_save, vals, co$column_id, row_version = co$row_version, reason = db_val(input$reason),
            write = TRUE, session = session, success = function(v) back(),
            error = function(cnd) {
              if (inherits(cnd, "lcqc_db_conflict")) back()
              FALSE
            })
  })
}

# ---- New columns -----------------------------------------------------------------------------------------------------------

# The highest serial of a set (by its last run of digits) and the next one after it.
db_next_serial <- function(serials) {
  serials <- serials[!is.na(serials) & grepl("[0-9]", serials)]
  if (!length(serials)) return(NA_character_)
  run <- regmatches(serials, regexpr("[0-9]+(?=[^0-9]*$)", serials, perl = TRUE))
  v <- suppressWarnings(as.numeric(run))
  best <- serials[order(v, nchar(serials), serials, decreasing = TRUE)][1]
  tryCatch(lcqc::lcqc_serial_range(best, 2L)[2], error = function(e) NA_character_)
}

db_columns_new_outputs <- function(input, output, session, products, lots, lines, restrict, i18n, notify, main_input) {
  ns <- session$ns
  ud <- session$userData
  tr <- function(x) i18n$t(x)
  trp <- db_tr(session)
  result <- reactiveVal(NULL)

  observeEvent(input$new, {
    p <- products()
    p <- p[p$status == "active", , drop = FALSE]
    l <- lots()
    l <- l[l$status != "closed", , drop = FALSE]
    result(NULL)
    me <- unlist(lcqc_prefs_get("display_name"))
    db_modal(session, modalDialog(
      title = trp("New columns"), size = "l", easyClose = FALSE,
      fluidRow(
        column(6,
               selectizeInput(ns("nc_product"), paste(trp("Product (SKU)"), "*"),
                              choices = c(stats::setNames("", ""), stats::setNames(as.character(p$product_id),
                                                                                  paste(p$part_number, p$name, sep = " \u2014 "))),
                              options = list(placeholder = trp("Type or scan the part number"))),
               uiOutput(ns("nc_product_info")),
               selectizeInput(ns("nc_lot"), paste(trp("Lot"), "*"),
                              choices = c(stats::setNames("", ""), stats::setNames(as.character(l$lot_id), l$lot_number)),
                              options = list(create = TRUE, placeholder = trp("Type a lot number (a new one is created)"))),
               uiOutput(ns("nc_lot_info")),
               db_date_input(ns("nc_packed_on"), trp("Packed on"), value = Sys.Date()),
               textInput(ns("nc_station"), trp("Packing station")),
               textInput(ns("nc_hw"), trp("Hardware lot")),
               textInput(ns("nc_by"), trp("Packed by"), value = if (length(me)) as.character(me[1]) else "")),
        column(6,
               radioButtons(ns("nc_mode"), trp("Serial numbers"), inline = TRUE, choiceValues = c("range", "list"),
                            choiceNames = list(trp("First serial + count"), trp("List (paste or scan)"))),
               conditionalPanel(sprintf("input['%s'] != 'list'", ns("nc_mode")),
                                textInput(ns("nc_first"), trp("First serial number")),
                                numericInput(ns("nc_count"), trp("Number of columns"), value = 1, min = 1, max = 1000)),
               conditionalPanel(sprintf("input['%s'] == 'list'", ns("nc_mode")),
                                textAreaInput(ns("nc_list"), trp("One serial number per line"), rows = 8, width = "100%")),
               uiOutput(ns("nc_preview")))),
      uiOutput(ns("nc_extra")),
      uiOutput(ns("nc_result")),
      footer = tagList(modalButton(trp("Cancel")), uiOutput(ns("nc_go_ui"), inline = TRUE))
    ), "new_columns")
  })

  nc_product <- reactive({
    id <- suppressWarnings(as.numeric(input$nc_product))
    if (!length(id) || is.na(id)) return(NULL)
    p <- products()
    p[p$product_id == id, , drop = FALSE]
  })
  nc_line <- reactive({
    p <- nc_product()
    if (is.null(p) || !nrow(p) || is.na(p$line_id)) return(NULL)
    l <- lines()
    l[l$line_id == p$line_id, , drop = FALSE]
  })
  nc_suggest <- reactive({
    p <- nc_product()
    if (is.null(p) || !nrow(p)) return(NA_character_)
    pr <- products()
    ids <- if (is.na(p$line_id)) p$product_id else pr$product_id[!is.na(pr$line_id) & pr$line_id == p$line_id]
    x <- db_call(lcqc::lcqc_db_list, "column", filters = list(product = ids), include_inactive = TRUE, limit = 1e6L,
                 session = session, alert = FALSE)
    if (is.null(x) || !nrow(x)) return(NA_character_)
    db_next_serial(x$serial)
  })
  observeEvent(nc_suggest(), {
    s <- nc_suggest()
    if (!is.na(s) && !nzchar(trimws(isolate(input$nc_first) %||% ""))) updateTextInput(session, "nc_first", value = s)
  })
  output$nc_product_info <- renderUI({
    p <- nc_product()
    if (is.null(p) || !nrow(p)) return(NULL)
    ln <- nc_line()
    s <- nc_suggest()
    div(class = "lcqc-db-muted", style = "margin: -8px 0 8px 0; font-size: 12px;",
        db_product_dims(p),
        if (!is.null(ln) && nrow(ln)) tagList(tags$br(), tr("Product line"), ": ", ln$name,
                                              if (!is.na(ln$serial_pattern)) tagList(" \u00b7 ", tr("Serial pattern"), ": ", tags$code(ln$serial_pattern))),
        if (!is.na(s)) tagList(tags$br(), tr("Next free serial:"), " ", tags$code(s)))
  })
  nc_lot_row <- reactive({
    v <- input$nc_lot %||% ""
    l <- lots()
    if (!nzchar(v) || is.null(l)) return(NULL)
    id <- suppressWarnings(as.numeric(v))
    if (!is.na(id) && id %in% l$lot_id) return(l[l$lot_id == id, , drop = FALSE])
    k <- lcqc::lcqc_key(v)
    hit <- l[lcqc::lcqc_key(l$lot_number) %in% k, , drop = FALSE]
    if (!nrow(hit)) return(data.frame(lot_id = NA_real_, lot_number = v, status = "new", parent_status = NA_character_,
                                      stringsAsFactors = FALSE))
    hit <- hit[1, , drop = FALSE]
    pid <- hit$parent_lot_id
    hit$parent_status <- if (!is.na(pid) && pid %in% l$lot_id) l$status[l$lot_id == pid] else NA_character_
    hit
  })
  output$nc_lot_info <- renderUI({
    l <- nc_lot_row()
    if (is.null(l)) return(NULL)
    msg <- if (identical(l$status, "new")) tagList(icon("plus"), " ", tr("A new lot is created with this number."))
      else if (identical(l$status, "blocked")) tags$span(class = "lcqc-db-warn", icon("triangle-exclamation"), " ",
                                                          tr("This lot is blocked: a reason is needed."))
      else if (identical(l$status, "closed")) tags$span(class = "lcqc-db-err", tr("This lot is closed: reopen it first."))
    if (is.null(msg)) return(NULL)
    div(style = "margin: -8px 0 8px 0; font-size: 12px;", msg)
  })
  nc_serials <- reactive({
    if (identical(input$nc_mode, "list")) return(db_lines(input$nc_list))
    first <- db_val(input$nc_first)
    n <- suppressWarnings(as.integer(input$nc_count))
    if (is.na(first) || is.na(n) || n < 1) return(character(0))
    tryCatch(lcqc::lcqc_serial_range(first, min(n, 1000L)), error = function(e) structure(character(0), error = TRUE))
  })
  nc_check <- reactive({
    s <- nc_serials()
    if (!length(s)) return(NULL)
    ex <- db_call(lcqc::lcqc_db_list, "column", filters = list(serial = s), include_inactive = TRUE, limit = 1e6L,
                  session = session, alert = FALSE)
    keys <- lcqc::lcqc_key(s)
    ln <- nc_line()
    pat <- if (!is.null(ln) && nrow(ln)) ln$serial_pattern else NA_character_
    policy <- if (!is.null(ln) && nrow(ln)) ln$pattern_policy else "warn"
    pok <- tryCatch(lcqc::lcqc_pattern_check(s, pat), error = function(e) rep(TRUE, length(s)))
    ex_keys <- lcqc::lcqc_key(ex$serial %||% character(0))
    state <- ifelse(keys %in% ex_keys, "exists",
                    ifelse(duplicated(keys), "duplicate_input",
                           ifelse(pok, "ok", if (identical(policy, "refuse")) "pattern_refused" else "pattern")))
    # serial numbers are unique across the company (spec 9, Q1): an existing one names the product that has it
    owner <- if (length(ex_keys) && !is.null(ex$part_number)) ex$part_number[match(keys, ex_keys)] else rep(NA_character_, length(s))
    data.frame(serial = s, state = state, owner = ifelse(state == "exists", owner, NA_character_), stringsAsFactors = FALSE)
  })
  output$nc_preview <- renderUI({
    s <- nc_serials()
    if (isTRUE(attr(s, "error"))) return(tags$p(class = "lcqc-db-err", tr("The first serial number needs digits to count up.")))
    ch <- nc_check()
    if (is.null(ch)) return(NULL)
    n_ok <- sum(ch$state == "ok")
    n_pat <- sum(ch$state == "pattern")
    icon_of <- function(s) switch(s, ok = tags$span(class = "lcqc-db-ok", "\u2713"),
                                  pattern = tags$span(class = "lcqc-db-warn", "\u26a0"), tags$span(class = "lcqc-db-err", "\u2717"))
    div(tags$p(tags$strong(sprintf(tr("%d serial numbers:"), nrow(ch))), " ", n_ok, " ", tr("new"),
               if (n_pat) paste0(" \u00b7 ", n_pat, " ", tr("not matching the pattern")),
               if (nrow(ch) - n_ok - n_pat) paste0(" \u00b7 ", nrow(ch) - n_ok - n_pat, " ", tr("refused"))),
        div(style = "max-height: 220px; overflow-y: auto; font-size: 12.5px;",
            lapply(seq_len(nrow(ch)), function(i) div(icon_of(ch$state[i]), " ", ch$serial[i],
                                                      if (ch$state[i] != "ok") tags$span(class = "lcqc-db-muted",
                                                        paste0(" (", db_code_text("add_problem", ch$state[i], tr),
                                                               if (!is.na(ch$owner[i])) paste0(": ", ch$owner[i]), ")"))))))
  })
  output$nc_extra <- renderUI({
    ch <- nc_check()
    l <- nc_lot_row()
    tagList(
      if (!is.null(ch) && any(ch$state == "pattern"))
        checkboxInput(ns("nc_accept"), tr("Register the serial numbers that do not match the pattern (recorded as exceptions)")),
      if (!is.null(l) && (identical(l$status, "blocked") || identical(l$parent_status %||% NA_character_, "blocked")))
        db_reason_ui(ns, "nc_reason", "Reason (the lot is blocked)", tr = tr))
  })
  output$nc_go_ui <- renderUI({
    ch <- nc_check()
    n <- if (is.null(ch)) 0L else sum(ch$state == "ok" | (ch$state == "pattern" & isTRUE(input$nc_accept)))
    db_write_button(ns("nc_go"), sprintf(tr("Create %d columns"), n), "check", session, tr, class = "btn-success")
  })
  output$nc_result <- renderUI({
    r <- result()
    if (is.null(r)) return(NULL)
    bad <- r[!r$ok, , drop = FALSE]
    div(class = "lcqc-db-banner lcqc-db-banner-amber",
        sprintf(tr("%d columns created."), sum(r$ok)), " ",
        if (nrow(bad)) tagList(tr("Not created:"), " ",
                               paste(paste0(bad$serial, " (", vapply(bad$problem, function(p) db_code_text("add_problem", p, tr), ""), ")"),
                                     collapse = ", ")))
  })

  observeEvent(input$nc_go, {
    p <- nc_product()
    if (is.null(p) || !nrow(p)) return(db_alert(session, trp("Database"), trp("Choose the product."), "warning"))
    l <- nc_lot_row()
    if (is.null(l)) return(db_alert(session, trp("Database"), trp("Choose or type the lot."), "warning"))
    s <- nc_serials()
    if (!length(s)) return(db_alert(session, trp("Database"), trp("Give the serial numbers."), "warning"))
    lot_id <- l$lot_id
    if (is.na(lot_id)) {
      lot_id <- db_call(lcqc::lcqc_db_lot_save, list(lot_number = l$lot_number, line = p$line_id),
                        accept_pattern = isTRUE(input$nc_accept), write = TRUE, session = session)
      if (is.null(lot_id)) return()
    }
    res <- db_call(lcqc::lcqc_db_columns_add, s, product = p$product_id, lot = lot_id,
                   packed_on = db_date_val(input$nc_packed_on) %|na|% format(Sys.Date()),
                   station = db_val(input$nc_station), hardware_lot = db_val(input$nc_hw),
                   packed_by = db_val(input$nc_by), accept_pattern = isTRUE(input$nc_accept),
                   reason = db_val(input$nc_reason), write = TRUE, session = session)
    if (is.null(res)) return()
    if (all(res$ok)) {
      db_modal_close(session)
      notify(sprintf(trp("%d columns created."), sum(res$ok)))
      lab <- if (!is.na(l$lot_id)) l$lot_number else l$lot_number
      restrict(list(label = paste(trp("Lot"), lab), filters = list(lot = as.numeric(lot_id))))
    } else {
      result(res)
    }
  })
}

# ---- Ship and Return -----------------------------------------------------------------------------------------------------

db_columns_ship_outputs <- function(input, output, session, lots, i18n, notify, open_card, card_id) {
  ns <- session$ns
  ud <- session$userData
  tr <- function(x) i18n$t(x)
  trp <- db_tr(session)
  ship_list <- reactiveVal(character(0))
  ship_result <- reactiveVal(NULL)

  ship_modal <- function(serials = character(0)) {
    ship_list(serials)
    ship_result(NULL)
    l <- lots()
    l <- l[l$status == "open", , drop = FALSE]
    db_modal(session, modalDialog(
      title = trp("Ship columns"), size = "l", easyClose = FALSE,
      fluidRow(
        column(6, textInput(ns("ship_order"), paste(trp("Order reference"), "*"), width = "100%")),
        column(6, db_date_input(ns("ship_on"), trp("Shipped on"), value = Sys.Date()))),
      fluidRow(
        column(6, textInput(ns("ship_scan"), trp("Scan or type a serial number, then Enter"), width = "100%"),
               actionButton(ns("ship_scan_add"), trp("Add"), icon = icon("plus"), class = "btn-default btn-sm")),
        column(6, selectizeInput(ns("ship_lot"), trp("Add all passed columns of lot"),
                                 choices = c(stats::setNames("", ""), stats::setNames(as.character(l$lot_id), l$lot_number))),
               actionButton(ns("ship_lot_add"), trp("Add the lot's passed columns"), icon = icon("plus"),
                            class = "btn-default btn-sm"))),
      uiOutput(ns("ship_preview")),
      uiOutput(ns("ship_extra")),
      uiOutput(ns("ship_result_ui")),
      footer = tagList(modalButton(trp("Close")), uiOutput(ns("ship_go_ui"), inline = TRUE))
    ), "ship")
  }
  observeEvent(input$ship, ship_modal())
  observeEvent(input$card_ship, {
    id <- shiny::isolate(card_id())
    cd <- if (!is.null(id)) db_call(lcqc::lcqc_db_column, as.numeric(id), session = session)
    ship_modal(if (is.null(cd)) character(0) else cd$column$serial)
  })
  add_serials <- function(s) {
    s <- trimws(s)
    s <- s[nzchar(s)]
    if (!length(s)) return()
    cur <- ship_list()
    ship_list(c(cur, s[!lcqc::lcqc_key(s) %in% lcqc::lcqc_key(cur)]))
  }
  observeEvent(input$ship_scan_enter, add_serials(input$ship_scan_enter))
  observeEvent(input$ship_scan_add, {
    add_serials(input$ship_scan)
    updateTextInput(session, "ship_scan", value = "")
  })
  observeEvent(input$ship_lot_add, {
    id <- suppressWarnings(as.numeric(input$ship_lot))
    if (is.na(id)) return()
    x <- db_call(lcqc::lcqc_db_list, "column", filters = list(lot = id, status = "passed"), session = session)
    if (!is.null(x)) add_serials(x$serial)
  })
  observeEvent(input$ship_remove, {
    s <- ship_list()
    ship_list(s[lcqc::lcqc_key(s) != lcqc::lcqc_key(input$ship_remove)])
  })
  ship_check <- reactive({
    s <- ship_list()
    if (!length(s)) return(NULL)
    x <- db_call(lcqc::lcqc_db_list, "column", filters = list(serial = s), include_inactive = TRUE, limit = 1e6L,
                 session = session, alert = FALSE)
    l <- lots()
    keys <- lcqc::lcqc_key(s)
    out <- lapply(seq_along(s), function(i) {
      r <- x[lcqc::lcqc_key(x$serial) == keys[i], , drop = FALSE]
      if (!nrow(r)) return(data.frame(serial = s[i], state = "not_found", returned = FALSE, stringsAsFactors = FALSE))
      lot <- l[l$lot_id %in% r$lot_id, , drop = FALSE]
      parent <- if (nrow(lot) && !is.na(lot$parent_lot_id)) l[l$lot_id == lot$parent_lot_id, , drop = FALSE] else lot[0, ]
      legacy <- identical(r$status, "passed") && (is.na(r$n_analyses) || r$n_analyses == 0)
      state <- if (identical(r$status, "shipped")) "already_shipped"
        else if (!(r$status %in% c("passed", "returned"))) "not_passed"
        else if (!legacy && !identical(r$latest_verdict, "pass")) "not_passed"
        else if (!is.na(r$attention)) "attention"
        else if (identical(lot$status, "blocked") || identical(parent$status, "blocked")) "lot_blocked"
        else "ok"
      data.frame(serial = r$serial, state = state, returned = identical(r$status, "returned"), stringsAsFactors = FALSE)
    })
    do.call(rbind, out)
  })
  output$ship_preview <- renderUI({
    ch <- ship_check()
    if (is.null(ch)) return(tags$p(class = "lcqc-db-muted", tr("No serial numbers yet.")))
    rm_link <- function(s) tags$a(href = "#", title = tr("Remove"), style = "margin-left: 8px; color: #999;",
                                  onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
                                                    ns("ship_remove"), gsub("'", "\\\\'", s)), "\u2715")
    div(style = "max-height: 260px; overflow-y: auto; margin-top: 6px;",
        lapply(seq_len(nrow(ch)), function(i) {
          ok <- ch$state[i] == "ok"
          div(if (ok) tags$span(class = "lcqc-db-ok", "\u2713") else tags$span(class = "lcqc-db-err", "\u2717"), " ",
              ch$serial[i],
              if (ok && ch$returned[i]) tags$span(class = "lcqc-db-warn", paste0(" (", tr("returned before: a reason is needed"), ")")),
              if (!ok) tags$span(class = "lcqc-db-muted", paste0(" (", db_code_text("ship_problem", ch$state[i], tr), ")")),
              rm_link(ch$serial[i]))
        }))
  })
  output$ship_extra <- renderUI({
    ch <- ship_check()
    if (is.null(ch) || !any(ch$state == "ok" & ch$returned)) return(NULL)
    db_reason_ui(ns, "ship_reason", "Reason (shipping a returned column again)", tr = tr)
  })
  output$ship_go_ui <- renderUI({
    ch <- ship_check()
    n <- if (is.null(ch)) 0L else sum(ch$state == "ok")
    db_write_button(ns("ship_go"), sprintf(tr("Ship %d columns"), n), "truck", session, tr, class = "btn-primary")
  })
  output$ship_result_ui <- renderUI({
    r <- ship_result()
    if (is.null(r)) return(NULL)
    div(class = "lcqc-db-banner lcqc-db-banner-info", r)
  })
  observeEvent(input$ship_go, {
    order <- db_val(input$ship_order)
    if (is.na(order)) return(db_alert(session, trp("Database"), trp("Enter the order reference."), "warning"))
    ch <- ship_check()
    if (is.null(ch)) return()
    s <- ch$serial[ch$state == "ok"]
    if (!length(s)) return(db_alert(session, trp("Database"), trp("No column of the list can be shipped."), "warning"))
    res <- db_call(lcqc::lcqc_db_ship, s, order, shipped_on = db_date_val(input$ship_on) %|na|% format(Sys.Date()),
                   reason = db_val(input$ship_reason), write = TRUE, session = session)
    if (is.null(res)) return()
    done <- res$serial[res$ok]
    ship_list(setdiff(ship_list(), ship_list()[lcqc::lcqc_key(ship_list()) %in% lcqc::lcqc_key(done)]))
    msg <- sprintf(trp("%d columns shipped against order %s."), length(done), order)
    notify(msg)
    if (!length(ship_list())) db_modal_close(session) else ship_result(msg)
  })

  # ---- Return (from the toolbar by scanning, or from the card) ----
  ret_modal <- function(serial = "") {
    db_modal(session, modalDialog(
      title = trp("Return of a column"), easyClose = FALSE,
      textInput(ns("ret_serial"), paste(trp("Serial number"), "*"), value = serial),
      uiOutput(ns("ret_info")),
      db_date_input(ns("ret_on"), trp("Returned on"), value = Sys.Date()),
      textInput(ns("ret_ref"), trp("RMA or complaint reference")),
      db_reason_ui(ns, "ret_reason", "Reason of the return", tr = trp),
      footer = tagList(modalButton(trp("Cancel")), db_write_button(ns("ret_go"), trp("Record the return"), "check",
                                                                   session, trp, class = "btn-primary"))
    ), "return")
  }
  observeEvent(input$ret, ret_modal())
  observeEvent(input$card_return, {
    cd <- db_call(lcqc::lcqc_db_column, as.numeric(shiny::isolate(card_id())), session = session)
    if (!is.null(cd)) ret_modal(cd$column$serial)
  })
  output$ret_info <- renderUI({
    s <- db_val(input$ret_serial)
    if (is.na(s)) return(NULL)
    x <- db_call(lcqc::lcqc_db_list, "column", filters = list(serial = s), include_inactive = TRUE, session = session,
                 alert = FALSE)
    if (is.null(x) || !nrow(x)) return(tags$p(class = "lcqc-db-err", tr("Serial not in the database")))
    div(class = "lcqc-db-muted", style = "margin: -8px 0 8px 0;", x$part_number, " \u00b7 ", db_badge("column", x$status, tr),
        if (!is.na(x$order_ref)) paste0(" \u00b7 ", tr("Order reference"), " ", x$order_ref))
  })
  observeEvent(input$ret_go, {
    s <- db_val(input$ret_serial)
    if (is.na(s)) return(db_alert(session, trp("Database"), trp("Enter the serial number."), "warning"))
    db_call(lcqc::lcqc_db_return, s, returned_on = db_date_val(input$ret_on) %|na|% format(Sys.Date()),
            return_ref = db_val(input$ret_ref), reason = db_val(input$ret_reason), write = TRUE, session = session,
            success = function(id) {
              notify(paste(s, "\u2014", trp("Column returned")))
              if (!is.null(shiny::isolate(card_id())) && identical(as.numeric(shiny::isolate(card_id())), as.numeric(id))) open_card(id)
              else db_modal_close(session)
            })
  })
  list(ship_list = ship_list)
}
