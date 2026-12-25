# server_modules/db_lots_server.R
#
# Database > Lots (design/phase2_database_spec.md 1.3, 4.1, 4.7): list and filters; New lot / Edit (lot number
# checked live against the lot pattern of its line, properties grid with canonical names offered and free names
# allowed); Change status (open / blocked / closed, reason where the transition table needs one); Attach CoA (the
# file is archived in the background I/O process, kind 'media_coa'); the lot page: header, properties, documents,
# the columns as tiles (a click opens the column card on the Columns page), Results (the current result of every
# column: key metrics with a peak selector, stats row, trend, CSV) and Forward trace (Trace page). With LCQC 1.4.0
# (schema 2) the header has Test columns of this lot... (ud$lcqc_db_actions$batch_wizard(lot = <lot_id>)). Phase 6: In
# product trend (the Trends page with the lot highlighted) and, in Results, the named peak of the method (one point per
# column, lcqc_db_trend(per = "column")).
#
# Navigation: kind 'lot' with the lot id shows that lot.

# Canonical names offered for lot properties (free names are allowed).
DB_LOT_PROPERTIES <- c("Particle size d50 (\u00b5m)", "Particle size d90/d10", "Pore size (\u00c5)", "Surface area (m\u00b2/g)",
                       "Pore volume (mL/g)", "Carbon load (%)", "Surface coverage (\u00b5mol/m\u00b2)", "End-capping",
                       "Metal content (ppm)", "pH of slurry", "Bulk density (g/mL)")

# The help text of the peak selector (4.6, critique 15).
DB_PEAK_SELECTOR_HELP <- "A key metric is taken from one peak of each analysis. Lowest or highest value: over the peaks with a retention factor k of at least 1, so the void marker never decides. Retention time window: the one peak within plus or minus 3 % of the time given; an analysis with no peak or with two peaks in the window is left empty with a note, never filled from the wrong peak. Peak number: simple, but numbers shift when one run has an extra peak."

# Metrics offered as key metrics: those of the package's map (lcqc::lcqc_metric_map()), peak and pair metrics first.
db_metric_choices <- function(tr = function(x) x) {
  m <- tryCatch(lcqc::lcqc_metric_map(), error = function(e) NULL)
  if (is.null(m) || !nrow(m)) return(c(`N (USP)` = "N_USP", `Tailing factor (Tf)` = "Tf"))
  m <- m[!duplicated(m$metric), , drop = FALSE]
  m <- m[order(match(m$scope, c("peak", "pair", "column"))), , drop = FALSE]
  stats::setNames(m$metric, vapply(seq_len(nrow(m)), function(i) {
    paste0(tr(m$label[i]), if (!is.na(m$unit[i]) && nzchar(m$unit[i])) paste0(", ", m$unit[i]))
  }, ""))
}

# A peak selector from the inputs of a results panel (4.6): min / max over peaks with k >= 1, a retention time
# window (+/- 3 %), or a peak number.
db_peak_selector <- function(by, rt = NULL, no = NULL) {
  by <- by %||% "min"
  if (identical(by, "rt") && !is.null(rt) && !is.na(rt)) return(list(by = "rt", rt = as.numeric(rt), tol = 0.03, rel = TRUE))
  if (identical(by, "no") && !is.null(no) && !is.na(no)) return(list(by = "no", no = as.integer(no)))
  list(by = if (by %in% c("min", "max")) by else "min")
}

db_lots_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    has_db <- reactive(!is.null(ud$lcqc_db()))
    rev <- reactive(ud$lcqc_db_rev())
    notify <- function(text) {
      tryCatch(showNotification(text, duration = 6, session = session), error = function(e) NULL)
      ud$lcqc_db_last_note <- text
    }

    output$help <- renderUI(db_help_icon("db_registry_help", i18n))
    output$ro_note <- renderUI(db_readonly_note(session, tr))
    output$toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      tagList(db_write_button(ns("new"), tr("New lot"), "plus", session, tr, class = "btn-success btn-sm"),
              db_write_button(ns("import"), tr("Import..."), "file-import", session, tr))
    })

    lines <- reactive({
      req(active(), has_db())
      rev()
      db_call(lcqc::lcqc_db_list, "product_line", include_inactive = TRUE, session = session, alert = FALSE)
    })
    all_lots <- reactive({
      req(active(), has_db())
      rev()
      db_call(lcqc::lcqc_db_list, "lot", include_inactive = TRUE, limit = 100000L, session = session, alert = FALSE)
    })
    # One lot level, the media lot (spec 9, Q2, decided 2026-12-23). Kind and parent lot are shown only when the
    # database already holds packing lots or lots under a parent lot (imported, or made before the decision).
    two_levels <- reactive({
      x <- all_lots()
      !is.null(x) && nrow(x) > 0 && (any(x$kind %in% "packing") || any(!is.na(x$parent_lot_id)))
    })
    observe({
      l <- lines()
      req(!is.null(l))
      updateSelectizeInput(session, "f_line", choices = stats::setNames(as.character(l$line_id), l$name),
                           selected = isolate(input$f_line))
    })
    lots <- reactive({
      x <- all_lots()
      req(!is.null(x))
      st <- input$f_status %||% c("open", "blocked")
      x <- x[x$status %in% st | !(x$status %in% names(DB_CODE_LABELS$lot)), , drop = FALSE]
      if (length(input$f_line)) x <- x[!is.na(x$line_id) & x$line_id %in% as.numeric(input$f_line), , drop = FALSE]
      d <- suppressWarnings(as.Date(x$manufactured_on))
      if (length(input$f_from) && !is.na(input$f_from)) x <- x[!is.na(d) & d >= as.Date(input$f_from), , drop = FALSE]
      d <- suppressWarnings(as.Date(x$manufactured_on))
      if (length(input$f_to) && !is.na(input$f_to)) x <- x[!is.na(d) & d <= as.Date(input$f_to), , drop = FALSE]
      x
    })
    output$table <- DT::renderDataTable({
      x <- lots()
      lv <- isTRUE(two_levels())
      df <- data.frame(x$lot_number, vapply(x$kind, function(k) db_code_text("lot_kind", k, tr), ""), db_txt(x$line_name),
                       db_txt(x$material), db_fmt_date(x$manufactured_on), db_txt(x$supplier_lot),
                       db_txt(x$parent_lot_number), vapply(x$status, function(s) as.character(db_badge("lot", s, tr)), ""),
                       x$n_columns, stringsAsFactors = FALSE)
      names(df) <- c(tr("Lot number"), tr("Kind"), tr("Product line"), tr("Material"), tr("Made on"), tr("Supplier lot"),
                     tr("Parent lot"), tr("Status"), tr("Columns"))
      if (!lv) df <- df[, -c(2, 7), drop = FALSE]   # (one lot level: no Kind, no Parent lot)
      db_dt(df, escape = setdiff(seq_along(df), if (lv) 8 else 6))
    })
    sel <- reactiveVal(NULL)
    observeEvent(input$table_rows_selected, {
      x <- isolate(lots())
      i <- input$table_rows_selected
      if (length(i) && i[1] <= nrow(x)) sel(x$lot_id[i[1]])
    })
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (identical(nav$page, "lots") && identical(nav$kind, "lot") && !is.null(nav$id) && !is.na(nav$id)) sel(as.numeric(nav$id))
    }, ignoreInit = TRUE)

    lot <- reactive({
      id <- sel()
      req(!is.null(id), has_db())
      rev()
      db_call(lcqc::lcqc_db_lot, as.numeric(id), session = session, alert = FALSE)
    })

    output$detail <- renderUI({
      x <- lot()
      req(!is.null(x))
      ud$lcqc_db()
      l <- x$lot
      wb <- function(id, label, icon_name, cls = "btn-default btn-sm") db_write_button(ns(id), label, icon_name, session, tr, class = cls)
      pr <- x$properties
      props <- if (nrow(pr)) {
        df <- data.frame(pr$name, ifelse(is.na(pr$value_num), db_txt(pr$value_text), db_num(pr$value_num, 6)),
                         db_txt(pr$unit), db_txt(pr$method), stringsAsFactors = FALSE)
        names(df) <- c(tr("Property"), tr("Value"), tr("Unit"), tr("Method"))
        db_html_table(df)
      } else tags$p(class = "lcqc-db-muted", tr("No properties recorded."))
      docs <- x$documents
      doc_tab <- if (nrow(docs)) {
        df <- data.frame(db_txt(docs$title), vapply(docs$kind, function(k) db_code_text("document_kind", k, tr), ""),
                         db_fmt_time(docs$issued_at), db_txt(docs$issued_by), substr(docs$file_sha256, 1, 12),
                         stringsAsFactors = FALSE)
        names(df) <- c(tr("Title"), tr("Kind"), tr("Issued"), tr("By"), "SHA-256")
        db_html_table(df)
      } else tags$p(class = "lcqc-db-muted", tr("No documents."))
      prods <- x$products
      div(class = "lcqc-db-section",
          tags$h4(icon("boxes-stacked"), " ", tr("Lot"), " ", l$lot_number, " ", db_badge("lot", l$status, tr),
                  if (isTRUE(l$pattern_ok == 0)) tags$span(class = "lcqc-db-warn", title = tr("Does not match the lot pattern"), " \u26a0")),
          div(class = "lcqc-db-kv",
              if (isTRUE(two_levels()) || !identical(l$kind, "media")) tagList(tags$span(tr("Kind")),
                                                                                tags$span(db_code_text("lot_kind", l$kind, tr))),
              tags$span(tr("Product line")), tags$span(db_txt(l$line_name)),
              tags$span(tr("Material")), tags$span(db_txt(l$material)),
              tags$span(tr("Made on")), tags$span(db_fmt_date(l$manufactured_on)),
              tags$span(tr("Supplier")), tags$span(db_txt(l$supplier)),
              tags$span(tr("Supplier lot")), tags$span(db_txt(l$supplier_lot)),
              if (!is.na(l$parent_lot_number)) tagList(tags$span(tr("Parent lot")), tags$span(l$parent_lot_number, " ",
                                                                                               db_badge("lot", l$parent_status, tr))),
              if (nrow(x$children)) tagList(tags$span(tr("Child lots")), tags$span(paste(x$children$lot_number, collapse = ", "))),
              tags$span(tr("Products")), tags$span(if (nrow(prods)) paste(paste0(prods$part_number, " (", prods$n_columns, ")"), collapse = ", ") else "\u2014"),
              if (!is.na(l$notes)) tagList(tags$span(tr("Notes")), tags$span(l$notes))),
          div(class = "lcqc-db-toolbar",
              wb("status", tr("Change status"), "arrows-rotate"), wb("edit", tr("Edit"), "pen"),
              wb("attach", tr("Attach CoA"), "paperclip"),
              # (Phase 3, 6.1 "Test the 20 columns of lot L": the batch wizard with this lot)
              if (db_cols_schema2(session)) wb("test_lot", tr("Test columns of this lot..."), "layer-group", "btn-primary btn-sm"),
              # (Phase 6: the control chart of each product of the lot, the lot highlighted)
              lapply(seq_len(nrow(prods)), function(i) {
                tags$button(type = "button", class = "btn btn-default btn-sm lcqc-db-lot-trend",
                            `data-product` = prods$product_id[i],
                            onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns("in_trend"),
                                              as.numeric(prods$product_id[i])),
                            icon("chart-area"), " ", tr("In product trend"),
                            if (nrow(prods) > 1L) paste0(" (", prods$part_number[i], ")"))
              }),
              actionButton(ns("trace"), tr("Forward trace"), icon = icon("route"), class = "btn-default btn-sm"),
              actionButton(ns("history"), tr("History"), icon = icon("clock-rotate-left"), class = "btn-default btn-sm"),
              db_lims_button(ns("lims"), tr)),
          div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Properties"))), props),
          div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Documents"))), doc_tab),
          div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Columns"))), tags$p(db_lot_summary(x$columns, l$lot_number, tr)),
              db_tile_board(x$columns, ns("tile"), tr)),
          div(class = "lcqc-db-section", tags$h5(tags$strong(tr("Results"))), uiOutput(ns("res_controls")),
              uiOutput(ns("res_table")), plotly::plotlyOutput(ns("res_plot"), height = "300px"),
              downloadLink(ns("res_csv"), tagList(icon("download"), " ", tr("Results as CSV")))))
    })
    observeEvent(input$tile, {
      db_navigate("columns", kind = "column", id = as.numeric(input$tile), session = session)
    })
    observeEvent(input$test_lot, {
      l <- isolate(lot())$lot
      ud$lcqc_db_actions$batch_wizard(lot = as.numeric(l$lot_id))
    })
    # Phase 6: LIMS export of the lot's analyses (utils/db_lims_export.R)
    db_lims_export_server(input, output, session, tr = tr, i18n = i18n,
                          scopes = function() db_lims_scope_lot(lot()$lot$lot_id, tr),
                          stem = function() lot()$lot$lot_number)
    observeEvent(input$in_trend, {
      l <- isolate(lot())$lot
      ud$lcqc_db_trend_open <- list(lot = as.numeric(l$lot_id))
      db_navigate("trends", kind = "product", id = as.numeric(input$in_trend), session = session)
    })
    observeEvent(input$trace, {
      l <- isolate(lot())$lot
      db_navigate("trace", kind = "lot", id = l$lot_id, label = l$lot_number, session = session)
    })
    observeEvent(input$history, {
      l <- isolate(lot())$lot
      ev <- db_call(lcqc::lcqc_db_history, "lot", l$lot_id, session = session)
      db_modal(session, modalDialog(title = paste(trp("History of lot"), l$lot_number), size = "l", easyClose = TRUE,
                                    db_history_table(ev, trp), footer = modalButton(trp("Close"))), "history")
    })

    # ---- results of the lot's columns (lot review, 4.1) ----
    # (Phase 6: the named peaks of the lot's products' test methods, followed across method versions)
    lot_peaks <- reactive({
      x <- lot()
      req(!is.null(x))
      db_trend_named_peaks(x$products$product_id, db_lang(session), session)
    })
    output$res_controls <- renderUI({
      req(!is.null(sel()))
      pk <- lot_peaks()
      pch <- if (nrow(pk)) stats::setNames(pk$lineage, pk$name) else character(0)
      mch <- db_metric_choices(tr)
      if (!"k_ratio" %in% mch) mch <- c(mch, stats::setNames("k_ratio", db_metric_label("k_ratio", tr)))
      div(class = "lcqc-db-filters",
          selectInput(ns("res_metric"), tr("Metric"), choices = mch, selected = "N_USP", width = "260px"),
          selectInput(ns("res_by"), tagList(tr("Peak"), " ", input_help(content = tr(DB_PEAK_SELECTOR_HELP), title = tr("Peak"))),
                      width = "250px", choices = stats::setNames(
            c("min", "max", "rt", "no", if (length(pch)) "named"),
            c(tr("Lowest value (peaks with k \u2265 1)"), tr("Highest value (peaks with k \u2265 1)"),
              tr("Retention time window (\u00b1 3 %)"), tr("Peak number"), if (length(pch)) tr("Named peak of the method")))),
          conditionalPanel(sprintf("input['%s'] == 'rt'", ns("res_by")),
                           numericInput(ns("res_rt"), tr("Retention time (min)"), value = NA, width = "150px")),
          conditionalPanel(sprintf("input['%s'] == 'no'", ns("res_by")),
                           numericInput(ns("res_no"), tr("Peak number"), value = 1, min = 1, width = "120px")),
          if (length(pch)) conditionalPanel(sprintf("input['%s'] == 'named'", ns("res_by")),
                           selectInput(ns("res_named"), tr("Named peak"), choices = pch, width = "180px"),
                           selectInput(ns("res_named2"), tr("Second peak"), choices = c(stats::setNames("", tr("(none)")), pch),
                                       width = "180px")))
    })
    results <- reactive({
      x <- lot()
      req(!is.null(x))
      cols <- x$columns
      ids <- stats::na.omit(cols$deciding_analysis_id)
      metric <- input$res_metric %||% "N_USP"
      named <- identical(input$res_by, "named") && nzchar(input$res_named %||% "")
      peak <- if (named) {
        pk <- lot_peaks()
        p2 <- input$res_named2 %||% ""
        c(list(by = "named", lineage = input$res_named), if (nzchar(p2)) list(lineage2 = p2),
          list(label = paste(pk$name[match(c(input$res_named, if (nzchar(p2)) p2), pk$lineage)], collapse = "/")))
      } else db_peak_selector(input$res_by, input$res_rt, input$res_no)
      km <- list(list(metric = "N_USP", peak = list(by = "min")), list(metric = "Tf", peak = list(by = "max")),
                 list(metric = "Rs_USP", peak = list(by = "min")))
      if (!(metric %in% c("N_USP", "Tf", "Rs_USP")) || !identical(peak$by, switch(metric, Tf = "max", "min")))
        km[[length(km) + 1L]] <- list(metric = metric, peak = peak)
      a <- if (length(ids)) db_call(lcqc::lcqc_db_analyses, lot = x$lot$lot_id, key_metrics = km, current_only = TRUE,
                                    limit = 100000L, session = session, alert = FALSE) else NULL
      if (!is.null(a)) a <- a[a$analysis_id %in% ids, , drop = FALSE]
      # (a named peak: one point per column of the lot, the deciding test or the mean of its replicate group)
      tc <- if (length(ids)) {
        if (named) db_call(lcqc::lcqc_db_trend, metric, peak, lot = x$lot$lot_id, per = "column", session = session, alert = FALSE)
        else db_call(lcqc::lcqc_db_trend, metric, peak, ids = ids, session = session, alert = FALSE)
      }
      list(columns = cols, analyses = a, km = km, trend = tc, metric = metric)
    })
    res_df <- reactive({
      r <- results()
      a <- r$analyses
      if (is.null(a) || !nrow(a)) return(NULL)
      kmc <- vapply(r$km, function(k) paste0(k$metric, " [", lcqc:::.lcqc_selector_label(k$peak), "]"), "")
      kmc <- kmc[kmc %in% names(a)]
      df <- data.frame(serial = a$serial, analysis = a$a_number, saved = db_fmt_date(a$saved_at),
                       verdict = a$verdict, stringsAsFactors = FALSE)
      for (k in kmc) {
        df[[k]] <- a[[k]]
        fl <- a[[paste0(k, " flag")]]
        df[[paste0(k, " flag")]] <- fl
      }
      df[order(df$serial), , drop = FALSE]
    })
    output$res_table <- renderUI({
      df <- res_df()
      if (is.null(df)) return(tags$p(class = "lcqc-db-muted", tr("No column of this lot has a current test yet.")))
      kmc <- grep(" flag$", names(df)[-(1:4)], value = TRUE, invert = TRUE)
      show <- data.frame(df$serial, df$analysis, df$saved,
                         vapply(df$verdict, function(v) db_code_text("verdict", if (is.na(v)) "none" else v, tr), ""),
                         stringsAsFactors = FALSE)
      names(show) <- c(tr("Serial number"), tr("Analysis"), tr("Saved on"), tr("Verdict"))
      for (k in kmc) {
        fl <- df[[paste0(k, " flag")]]
        show[[k]] <- ifelse(is.na(fl), db_num(df[[k]], 5), paste0("(", fl, ")"))
      }
      st <- function(f) vapply(kmc, function(k) {
        v <- df[[k]][!is.na(df[[k]])]
        if (!length(v)) "" else db_num(f(v), 5)
      }, "")
      rsd <- function(v) if (length(v) > 1 && mean(v) != 0) 100 * stats::sd(v) / mean(v) else NA
      stat_rows <- list(c(tr("n"), vapply(kmc, function(k) as.character(sum(!is.na(df[[k]]))), "")),
                        c(tr("Mean"), st(mean)), c(tr("SD"), st(function(v) if (length(v) > 1) stats::sd(v) else NA)),
                        c(tr("RSD %"), st(rsd)), c(tr("Min"), st(min)), c(tr("Max"), st(max)))
      tags$table(class = "table table-condensed lcqc-db-table",
                 tags$thead(tags$tr(lapply(names(show), tags$th))),
                 tags$tbody(lapply(seq_len(nrow(show)), function(i) tags$tr(lapply(show[i, ], tags$td))),
                            lapply(stat_rows, function(s) tags$tr(style = "background: #f6f7f9; font-weight: 500;",
                                                                  tags$td(colspan = 4, s[1]), lapply(s[-1], tags$td)))))
    })
    output$res_plot <- plotly::renderPlotly({
      r <- results()
      tc <- r$trend
      req(!is.null(tc), nrow(tc$points) > 0)
      p <- tc$points
      p <- p[order(p$serial), , drop = FALSE]
      col <- ifelse(is.na(p$verdict), "#9e9e9e", ifelse(p$verdict == "pass", "#2e7d32", "#c62828"))
      fig <- plotly::plot_ly(p, x = ~serial, y = ~value, type = "scatter", mode = "markers",
                             marker = list(color = col, size = 9), text = ~a_number, hoverinfo = "text+x+y")
      s <- tc$stats
      if (!is.null(s$mean) && !is.na(s$mean)) {
        lines <- list(list(y = s$mean, dash = "solid"))
        if (!is.na(s$sd)) lines <- c(lines, list(list(y = s$mean + 3 * s$sd, dash = "dot"), list(y = s$mean - 3 * s$sd, dash = "dot")))
        fig <- plotly::layout(fig, shapes = lapply(lines, function(l) list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                                                                          y0 = l$y, y1 = l$y, line = list(color = "#888", dash = l$dash))))
      }
      plotly::layout(fig, xaxis = list(title = trp("Serial number"), type = "category"),
                     yaxis = list(title = r$metric), showlegend = FALSE)
    })
    output$res_csv <- downloadHandler(
      filename = function() paste0("lot-", gsub("[^A-Za-z0-9_.-]", "_", isolate(lot())$lot$lot_number), "-results.csv"),
      content = function(file) {
        df <- res_df()
        con <- file(file, open = "w", encoding = "UTF-8")
        on.exit(close(con))
        cat(intToUtf8(0xfeff), file = con)
        utils::write.csv(if (is.null(df)) data.frame() else df, con, row.names = FALSE, na = "")
      })

    # ---- New lot / Edit ----
    n_props <- function() nrow(prop_rows())
    edit_row <- reactiveVal(NULL)
    # the rows of the properties grid (name, value, unit, method); a new list each time a form opens or a row is
    # added, so the grid is drawn again from these values and never shows the inputs of an earlier form
    prop_rows <- reactiveVal(data.frame(name = character(), value = character(), unit = character(), method = character()))
    prop_grid <- function(props, n_min = 3L) {
      df <- if (!is.null(props) && nrow(props)) data.frame(
        name = props$name, value = ifelse(is.na(props$value_num), db_txt(props$value_text),
                                         vapply(props$value_num, function(v) if (is.na(v)) "" else format(v), "")),
        unit = db_txt(props$unit), method = db_txt(props$method), stringsAsFactors = FALSE) else
        data.frame(name = character(), value = character(), unit = character(), method = character())
      add <- max(n_min - nrow(df), 1L)
      df <- rbind(df, data.frame(name = rep("", add), value = "", unit = "", method = "", stringsAsFactors = FALSE))
      attr(df, "nonce") <- stats::runif(1)
      df
    }
    lot_form <- function(l = NULL, props = NULL) {
      ln <- lines()
      al <- all_lots()
      if (!is.null(l)) al <- al[al$lot_id != l$lot_id, , drop = FALSE]
      # kind and parent lot only with two-level data (two_levels()) or for a lot that has them
      lv <- isTRUE(two_levels()) || (!is.null(l) && (!identical(l$kind, "media") || !is.na(l$parent_lot_id)))
      prop_rows(prop_grid(props))
      v <- function(f) if (is.null(l)) "" else db_txt(l[[f]])
      db_modal(session, modalDialog(
        title = if (is.null(l)) trp("New lot") else paste(trp("Edit lot"), l$lot_number), size = "l", easyClose = FALSE,
        fluidRow(
          column(6,
                 textInput(ns("lf_number"), paste(trp("Lot number"), "*"), value = v("lot_number")),
                 uiOutput(ns("lf_pattern")),
                 selectInput(ns("lf_line"), trp("Product line"), choices = c(stats::setNames("", trp("No line")),
                                                                            stats::setNames(as.character(ln$line_id), ln$name)),
                             selected = if (is.null(l) || is.na(l$line_id)) "" else as.character(l$line_id)),
                 if (lv) radioButtons(ns("lf_kind"), trp("Kind"), inline = TRUE, choiceValues = c("media", "packing"),
                                      choiceNames = list(trp("Media lot"), trp("Packing lot")),
                                      selected = if (is.null(l)) "media" else l$kind),
                 if (lv) selectizeInput(ns("lf_parent"), trp("Parent lot"), choices = c(stats::setNames("", trp("None")),
                                                                              stats::setNames(as.character(al$lot_id), al$lot_number)),
                                selected = if (is.null(l) || is.na(l$parent_lot_id)) "" else as.character(l$parent_lot_id))),
          column(6,
                 textInput(ns("lf_material"), trp("Material"), value = v("material")),
                 db_date_input(ns("lf_made"), trp("Made on"), value = if (is.null(l) || is.na(l$manufactured_on)) NA else as.Date(l$manufactured_on)),
                 textInput(ns("lf_supplier"), trp("Supplier"), value = v("supplier")),
                 textInput(ns("lf_supplier_lot"), trp("Supplier lot"), value = v("supplier_lot")),
                 textAreaInput(ns("lf_notes"), trp("Notes"), value = v("notes"), rows = 2, width = "100%"))),
        tags$h5(tags$strong(trp("Properties (from the certificate of the media)"))),
        tags$datalist(id = ns("lf_prop_names"), lapply(DB_LOT_PROPERTIES, function(x) tags$option(value = x))),
        uiOutput(ns("lf_props")),
        actionButton(ns("lf_more"), trp("Add a property"), icon = icon("plus"), class = "btn-default btn-sm"),
        uiOutput(ns("lf_extra")),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("lf_save"), trp("Save"), class = "btn-primary"))
      ), if (is.null(l)) "lot_new" else "lot_edit")
      edit_row(list(lot = l, props = props, levels = lv))
    }
    observeEvent(input$new, lot_form())
    observeEvent(input$edit, {
      x <- isolate(lot())
      lot_form(x$lot, x$properties)
    })
    observeEvent(input$lf_more, {
      cur <- prop_rows()
      for (k in c("name", "value", "unit", "method")) {
        for (i in seq_len(nrow(cur))) {
          v <- input[[paste0("lp_", k, "_", i)]]
          if (!is.null(v)) cur[[k]][i] <- v
        }
      }
      new <- rbind(cur, data.frame(name = "", value = "", unit = "", method = "", stringsAsFactors = FALSE))
      attr(new, "nonce") <- stats::runif(1)
      prop_rows(new)
    })
    output$lf_props <- renderUI({
      pr <- prop_rows()
      n <- nrow(pr)
      cell <- function(k, i, w, list = NULL) {
        t <- textInput(ns(paste0("lp_", k, "_", i)), NULL, value = pr[[k]][i], width = w)
        if (!is.null(list)) t <- htmltools::tagQuery(t)$find("input")$addAttrs(list = list)$allTags()
        t
      }
      div(lapply(seq_len(n), function(i) div(style = "display: flex; gap: 6px;",
                                            cell("name", i, "260px", list = ns("lf_prop_names")), cell("value", i, "120px"),
                                            cell("unit", i, "90px"), cell("method", i, "180px"))),
          tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
                 trp("Name, value, unit, method. A property whose value is emptied is removed.")))
    })
    output$lf_pattern <- renderUI({
      num <- db_val(input$lf_number)
      ln <- lines()
      lid <- suppressWarnings(as.numeric(input$lf_line))
      if (is.na(num) || is.null(ln) || is.na(lid)) return(NULL)
      pat <- ln$lot_pattern[ln$line_id == lid]
      if (!length(pat) || is.na(pat)) return(NULL)
      ok <- tryCatch(lcqc::lcqc_pattern_check(num, pat), error = function(e) TRUE)
      div(style = "margin: -8px 0 8px 0; font-size: 12px;",
          if (isTRUE(ok)) tags$span(class = "lcqc-db-ok", "\u2713 ", tr("Matches the lot pattern"), " ", tags$code(pat))
          else tags$span(class = "lcqc-db-warn", "\u26a0 ", tr("Does not match the lot pattern"), " ", tags$code(pat)))
    })
    output$lf_extra <- renderUI({
      num <- db_val(input$lf_number)
      ln <- lines()
      lid <- suppressWarnings(as.numeric(input$lf_line))
      e <- edit_row()
      mism <- FALSE
      if (!is.na(num) && !is.null(ln) && !is.na(lid)) {
        pat <- ln$lot_pattern[ln$line_id == lid]
        mism <- length(pat) && !is.na(pat) && !isTRUE(tryCatch(lcqc::lcqc_pattern_check(num, pat), error = function(e) TRUE))
      }
      tagList(
        if (mism) checkboxInput(ns("lf_accept"), tr("Store the lot number although it does not match the pattern (recorded as an exception)")),
        if (!is.null(e$lot) && isTRUE(e$lot$n_columns > 0)) db_reason_ui(ns, "lf_reason", "Reason for the change", tr = tr, required = FALSE))
    })
    observeEvent(input$lf_save, {
      e <- edit_row()
      n <- n_props()
      props <- do.call(rbind, lapply(seq_len(n), function(i) {
        nm <- db_val(input[[paste0("lp_name_", i)]])
        if (is.na(nm)) return(NULL)
        val <- db_val(input[[paste0("lp_value_", i)]])
        num <- suppressWarnings(as.numeric(sub(",", ".", val, fixed = TRUE)))
        data.frame(name = nm, value_num = if (!is.na(num)) num else NA_real_,
                   value_text = if (is.na(num)) val else NA_character_,
                   unit = db_val(input[[paste0("lp_unit_", i)]]), method = db_val(input[[paste0("lp_method_", i)]]),
                   stringsAsFactors = FALSE)
      }))
      # properties that were there and are gone from the form are removed (no value)
      if (!is.null(e$props) && nrow(e$props)) {
        gone <- setdiff(e$props$name, props$name %||% character(0))
        if (length(gone)) props <- rbind(props, data.frame(name = gone, value_num = NA_real_, value_text = NA_character_,
                                                           unit = NA_character_, method = NA_character_, stringsAsFactors = FALSE))
      }
      # (without the kind and parent fields in the form: a new lot is a media lot, an edited lot keeps both)
      lv <- isTRUE(e$levels)
      vals <- list(lot_number = db_val(input$lf_number),
                   kind = if (lv) input$lf_kind %||% "media" else if (is.null(e$lot)) "media" else e$lot$kind,
                   line = if (nzchar(input$lf_line %||% "")) as.numeric(input$lf_line) else NA,
                   parent_lot = if (!lv) { if (is.null(e$lot)) NA else e$lot$parent_lot_id }
                                else if (nzchar(input$lf_parent %||% "")) as.numeric(input$lf_parent) else NA,
                   material = db_val(input$lf_material), manufactured_on = db_date_val(input$lf_made),
                   supplier = db_val(input$lf_supplier), supplier_lot = db_val(input$lf_supplier_lot),
                   notes = db_val(input$lf_notes))
      if (is.na(vals$lot_number)) return(db_alert(session, trp("Database"), trp("Enter the lot number."), "warning"))
      db_call(lcqc::lcqc_db_lot_save, vals, id = e$lot$lot_id, row_version = e$lot$row_version, properties = props,
              accept_pattern = isTRUE(input$lf_accept), reason = db_val(input$lf_reason), write = TRUE,
              session = session, success = function(id) {
                db_modal_close(session)
                sel(as.numeric(id))
                notify(paste(trp("Lot saved:"), vals$lot_number))
              })
    })

    # ---- status ----
    observeEvent(input$status, {
      l <- isolate(lot())$lot
      al <- db_call(lcqc::lcqc_db_allowed_status, "lot", l$status, session = session)
      if (is.null(al) || !nrow(al)) return(db_alert(session, trp("Database"), trp("This status change is not allowed."), "info"))
      ch <- stats::setNames(al$to_status, vapply(al$to_status, function(s) db_code_text("lot", s, trp), ""))
      db_reason_modal(session, ns, "lot_status", paste(trp("Change status of lot"), l$lot_number),
                      trp("Columns cannot be added to a closed lot; new columns from a blocked lot need a reason, and blocked lots cannot ship."),
                      "status_ok", trp("Change status"), tr = trp,
                      extra = selectInput(ns("status_to"), trp("New status"), choices = ch))
    })
    observeEvent(input$status_ok, {
      l <- isolate(lot())$lot
      db_call(lcqc::lcqc_db_set_status, "lot", l$lot_id, input$status_to, reason = db_val(input$reason),
              row_version = l$row_version, write = TRUE, session = session, success = function(v) db_modal_close(session))
    })

    # ---- Attach CoA (archived in the background I/O process) ----
    observeEvent(input$attach, {
      l <- isolate(lot())$lot
      db_modal(session, modalDialog(
        title = paste(trp("Attach a certificate to lot"), l$lot_number), easyClose = FALSE,
        fileInput(ns("coa_file"), trp("File (PDF or image)"), width = "100%"),
        textInput(ns("coa_title"), trp("Title"), value = paste("CoA", l$lot_number), width = "100%"),
        radioButtons(ns("coa_kind"), trp("Kind"), choiceValues = c("media_coa", "lot_coa", "other"),
                     choiceNames = list(trp("Media certificate (CoA)"), trp("Lot certificate (CoA)"), trp("Other document"))),
        footer = tagList(modalButton(trp("Cancel")), db_write_button(ns("coa_go"), trp("Attach"), "paperclip", session, trp,
                                                                     class = "btn-primary"))
      ), "attach_coa")
    })
    observeEvent(input$coa_go, {
      f <- input$coa_file
      if (is.null(f) || !nrow(f)) return(db_alert(session, trp("Database"), trp("Choose the file."), "warning"))
      l <- isolate(lot())$lot
      db <- isolate(ud$lcqc_db())
      if (!db_write_check(session)) return()
      d <- tempfile("lcqccoa")
      dir.create(d)
      file <- file.path(d, basename(f$name[1]))
      file.copy(f$datapath[1], file)
      db_io_job(function(db, file, lot, title, kind) lcqc::lcqc_db_add_document(db, file, kind = kind, lot = lot, title = title),
                list(db = db, file = file, lot = l$lot_id, title = db_val(input$coa_title), kind = input$coa_kind %||% "media_coa"),
                timeout = 60, label = "attach", session = session,
                on_done = function(id) {
                  db_after_write(session)
                  db_modal_close(session)
                  notify(trp("The certificate was attached and archived."))
                },
                on_timeout = function(cnd) db_handle_condition(cnd, session, state_change = FALSE),
                on_error = function(cnd) db_handle_condition(cnd, session))
    })

    imp <- db_import_server("import", i18n)
    observeEvent(input$import, imp$open("lots"))
    invisible(NULL)
  })
}
