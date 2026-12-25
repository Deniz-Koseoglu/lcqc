# server_modules/db_products_server.R
#
# Database > Products & methods (design/phase2_database_spec.md 1.3-1.5, 4.7):
#   Product lines: name, serial and lot patterns (template or re:<regex>) with a live "type a number to test" box,
#                  policy warn / refuse; Retire / Reactivate (reason); History.
#   Products:      part number, name, line, phase, L, i.d., dp, pore, hardware, default test method; the lots used
#                  for the product with their column counts ("every lot of every SKU"); Retire / Reactivate; History;
#                  Import. Editing a product that has columns needs a reason. Trends (Phase 6): the product's
#                  control charts on the Trends page.
#   Test methods:  methods -> versions (draft / approved / retired). New version from current settings (the app's
#                  settings as the Save/load dialog saves them, per-run fields blanked by the package, plus the tab-9
#                  test conditions; a change note is required), Approve (retires the approved one before it),
#                  Retire (reason), Load into the app (session$userData$lcqc_db_actions$apply_method). Phase 3 (WP5
#                  U-METHOD): the version detail holds the method editor (db_method_editor_server.R: Peaks,
#                  Specifications, Certificate); Approve lists the problems that can be confirmed and records the
#                  confirmations; a new version copies the definition of the newest earlier version. Approve says
#                  when the version has information specifications only (a test-mix method before its limits are
#                  known: evaluated, never a pass).
#   Phase 3 also: the product line form assigns the column certificate template (lcqc_db_template_assign()), the
#                  product form has the storage solvent and the USP class, and the sub-tab Certificate templates
#                  hosts db_templates_ui/server (U-TPL) when they exist. Schema-1 databases show none of these.
# Extra arguments (tests): settings_fun = function() <the current settings list>; current_fun (to the method editor:
# the analysis loaded in the workbench).

# The help text of the number patterns (1.4).
DB_PATTERN_HELP <- "Pattern: # digit, @ letter, ? letter or digit, YYYY year, YY two digits, MM month, WW week, * any run of letters, digits, - or _; \\x the character x; anything else as written (letter case ignored). Or re: followed by a regular expression. Example: C18-YYYY######"

db_products_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE),
                               settings_fun = NULL, current_fun = NULL, ...) {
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
    if (is.null(settings_fun)) {
      settings_fun <- function() {
        s <- get_current_settings(main_input, i18n, rt_user = list(shim = isolate(sync$infile$rt_user),
                                                                   csv = isolate(sync$infile$csv_rt_user)))
        root <- if (!is.null(main_session)) main_session$userData else ud
        if (is.function(root$perf_get_retf_ref)) s$perf$retf$ref$selected <- root$perf_get_retf_ref()
        s
      }
    }
    wb <- function(id, label, icon_name, cls = "btn-default btn-sm") db_write_button(ns(id), label, icon_name, session, tr, class = cls)
    output$help <- renderUI(db_help_icon("db_registry_help", i18n))
    output$ro_note <- renderUI(db_readonly_note(session, tr))
    reads <- function(fun, ...) {
      req(active(), has_db())
      rev()
      db_call(fun, ..., session = session, alert = FALSE)
    }
    # Phase 3 fields (schema 2, LCQC 1.4.0): certificate templates of lines, storage solvent and USP class of products
    p3 <- reactive({
      db <- ud$lcqc_db()
      !is.null(db) && isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)
    })
    col_templates <- reactive({
      if (!p3()) return(NULL)
      rev()
      db_call(lcqc::lcqc_db_templates, kind = "column", session = session, alert = FALSE)
    })
    template_choices <- function(current = NA) {
      tv <- isolate(col_templates())
      ok <- if (NROW(tv)) tv[tv$status == "approved" | tv$template_id %in% current, , drop = FALSE] else tv
      ok <- if (NROW(ok)) ok[!duplicated(ok$template_id), , drop = FALSE] else ok
      c(stats::setNames("", trp("Default template")),
        if (NROW(ok)) stats::setNames(as.character(ok$template_id), ok$name))
    }
    lines <- reactive(reads(lcqc::lcqc_db_list, "product_line", include_inactive = TRUE))
    products <- reactive(reads(lcqc::lcqc_db_list, "product", include_inactive = TRUE))
    methods <- reactive(reads(lcqc::lcqc_db_list, "method", include_inactive = TRUE))
    status_btn <- function(id, status) {
      if (identical(status, "retired")) wb(id, tr("Reactivate"), "rotate-left") else wb(id, tr("Retire"), "box-archive")
    }
    history_modal <- function(entity, id, title) {
      ev <- db_call(lcqc::lcqc_db_history, entity, id, session = session)
      db_modal(session, modalDialog(title = title, size = "l", easyClose = TRUE, db_history_table(ev, trp),
                                    footer = modalButton(trp("Close"))), "history")
    }
    record_status <- function(entity, id, cur, label, row_version = NULL) {
      to <- if (identical(cur, "retired")) "active" else "retired"
      ud$lcqc_db_status_req <- list(entity = entity, id = id, to = to, row_version = row_version)
      db_reason_modal(session, ns, "record_status", paste(trp(if (to == "retired") "Retire" else "Reactivate"), label),
                      if (to == "retired") trp("A retired record is kept with its history but is no longer offered for new work.") else NULL,
                      "rs_ok", trp(if (to == "retired") "Retire" else "Reactivate"), tr = trp)
    }
    observeEvent(input$rs_ok, {
      r <- ud$lcqc_db_status_req
      db_call(lcqc::lcqc_db_set_status, r$entity, r$id, r$to, reason = db_val(input$reason), row_version = r$row_version,
              write = TRUE, session = session, success = function(v) db_modal_close(session))
    })

    # ==== product lines ====
    output$l_table <- DT::renderDataTable({
      x <- lines()
      req(!is.null(x))
      df <- data.frame(x$name, db_txt(x$serial_pattern), db_txt(x$lot_pattern),
                       vapply(x$pattern_policy, function(p) db_code_text("policy", p, tr), ""),
                       vapply(x$status, function(s) as.character(db_badge("record", s, tr)), ""), db_txt(x$notes),
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Name"), tr("Serial pattern"), tr("Lot pattern"), tr("Policy"), tr("Status"), tr("Notes"))
      if (p3() && "cert_template_id" %in% names(x)) {
        tv <- col_templates()
        df[[tr("Certificate template")]] <- if (NROW(tv)) {
          n <- tv$name[match(x$cert_template_id, tv$template_id)]
          ifelse(is.na(n), "", n)
        } else ""
      }
      db_dt(df, escape = setdiff(seq_along(df), 5))
    })
    l_sel <- reactive({
      x <- lines()
      i <- input$l_table_rows_selected
      if (is.null(x) || !length(i) || i[1] > nrow(x)) NULL else x[i[1], , drop = FALSE]
    })
    output$l_toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      s <- l_sel()
      tagList(wb("l_new", tr("New product line"), "plus", "btn-success btn-sm"),
              if (!is.null(s)) tagList(wb("l_edit", tr("Edit"), "pen"), status_btn("l_status", s$status),
                                       actionButton(ns("l_hist"), tr("History"), icon = icon("clock-rotate-left"),
                                                    class = "btn-default btn-sm")),
              wb("l_import", tr("Import..."), "file-import"))
    })
    line_form <- function(l = NULL) {
      v <- function(f) if (is.null(l)) "" else db_txt(l[[f]])
      ud$lcqc_db_line_edit <- l
      db_modal(session, modalDialog(
        title = if (is.null(l)) trp("New product line") else paste(trp("Edit product line"), l$name), easyClose = FALSE,
        textInput(ns("ln_name"), paste(trp("Name"), "*"), value = v("name"), width = "100%"),
        fluidRow(column(6, textInput(ns("ln_serial"), tagList(trp("Serial pattern"), " ", input_help(content = trp(DB_PATTERN_HELP), title = trp("Serial pattern"))), value = v("serial_pattern"), width = "100%")),
                 column(6, textInput(ns("ln_serial_test"), trp("Type a number to test"), width = "100%"))),
        uiOutput(ns("ln_serial_res")),
        fluidRow(column(6, textInput(ns("ln_lot"), trp("Lot pattern"), value = v("lot_pattern"), width = "100%")),
                 column(6, textInput(ns("ln_lot_test"), trp("Type a number to test"), width = "100%"))),
        uiOutput(ns("ln_lot_res")),
        tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
               trp(DB_PATTERN_HELP)),
        radioButtons(ns("ln_policy"), trp("When a number does not match"), choiceValues = c("warn", "refuse"),
                     choiceNames = list(trp("Warn and ask to confirm (recorded as an exception)"), trp("Refuse it")),
                     selected = if (is.null(l)) "warn" else l$pattern_policy),
        textAreaInput(ns("ln_notes"), trp("Notes"), value = v("notes"), width = "100%", rows = 2),
        if (isolate(p3())) {
          cur <- if (is.null(l) || is.null(l$cert_template_id) || is.na(l$cert_template_id)) "" else as.character(l$cert_template_id)
          selectInput(ns("ln_template"), trp("Column certificate template"), choices = template_choices(cur),
                      selected = cur, width = "100%")
        },
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("ln_save"), trp("Save"), class = "btn-primary"))
      ), if (is.null(l)) "line_new" else "line_edit")
    }
    pattern_result <- function(pattern, test) {
      pattern <- db_val(pattern)
      if (is.na(pattern)) return(NULL)
      rx <- tryCatch(lcqc::lcqc_pattern_regex(pattern), error = function(e) e)
      if (inherits(rx, "condition")) return(div(class = "lcqc-db-err", style = "margin: -8px 0 8px 0; font-size: 12px;",
                                               "\u2717 ", tr("The pattern is not valid."), " ", conditionMessage(rx)))
      t <- db_val(test)
      div(style = "margin: -8px 0 8px 0; font-size: 12px;",
          tags$span(class = "lcqc-db-muted", tr("Regular expression:"), " ", tags$code(rx)),
          if (!is.na(t)) {
            if (isTRUE(lcqc::lcqc_pattern_check(t, pattern))) tags$span(class = "lcqc-db-ok", " \u2713 ", tr("matches"))
            else tags$span(class = "lcqc-db-err", " \u2717 ", tr("does not match"))
          })
    }
    output$ln_serial_res <- renderUI(pattern_result(input$ln_serial, input$ln_serial_test))
    output$ln_lot_res <- renderUI(pattern_result(input$ln_lot, input$ln_lot_test))
    observeEvent(input$l_new, line_form())
    observeEvent(input$l_edit, line_form(isolate(l_sel())))
    observeEvent(input$ln_save, {
      l <- ud$lcqc_db_line_edit
      vals <- list(name = db_val(input$ln_name), serial_pattern = db_val(input$ln_serial), lot_pattern = db_val(input$ln_lot),
                   pattern_policy = input$ln_policy %||% "warn", notes = db_val(input$ln_notes))
      db_call(lcqc::lcqc_db_line_save, vals, id = l$line_id, row_version = l$row_version, write = TRUE, session = session,
              success = function(id) {
                # the column certificate template of the line (its own write, logged on the line)
                tpl <- input$ln_template
                old <- if (is.null(l$cert_template_id) || is.na(l$cert_template_id)) "" else as.character(l$cert_template_id)
                if (isolate(p3()) && !is.null(tpl) && !identical(tpl, old)) {
                  if (is.null(db_call(lcqc::lcqc_db_template_assign, id, if (nzchar(tpl)) as.numeric(tpl) else NULL,
                                      kind = "column", write = TRUE, session = session))) return(invisible(NULL))
                }
                db_modal_close(session)
                notify(paste(trp("Product line saved:"), vals$name))
              })
    })
    observeEvent(input$l_status, {
      s <- isolate(l_sel())
      record_status("product_line", s$line_id, s$status, s$name, s$row_version)
    })
    observeEvent(input$l_hist, {
      s <- isolate(l_sel())
      history_modal("product_line", s$line_id, paste(trp("History of"), s$name))
    })

    # ==== products ====
    p_rows <- reactive({
      x <- products()
      req(!is.null(x))
      if (!isTRUE(input$p_retired)) x <- x[x$status != "retired", , drop = FALSE]
      x
    })
    output$p_table <- DT::renderDataTable({
      x <- p_rows()
      df <- data.frame(x$part_number, x$name, db_txt(x$line_name), db_txt(x$phase), db_num(x$length_mm), db_num(x$id_mm),
                       db_num(x$particle_um), db_num(x$pore_A), db_txt(x$hardware), db_txt(x$default_method_name),
                       vapply(x$status, function(s) as.character(db_badge("record", s, tr)), ""), x$n_columns,
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Part number"), tr("Name"), tr("Product line"), tr("Stationary phase"), tr("Length (mm)"),
                     tr("I.D. (mm)"), tr("Particle size (\u00b5m)"), tr("Pore size (\u00c5)"), tr("Hardware"),
                     tr("Default test method"), tr("Status"), tr("Columns"))
      db_dt(df, escape = setdiff(seq_along(df), 11))
    })
    p_sel_id <- reactiveVal(NULL)
    observeEvent(input$p_table_rows_selected, {
      x <- isolate(p_rows())
      i <- input$p_table_rows_selected
      p_sel_id(if (length(i) && i[1] <= nrow(x)) x$product_id[i[1]] else NULL)
    }, ignoreNULL = FALSE)
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (identical(nav$page, "products") && identical(nav$kind, "part_number") && !is.null(nav$id)) {
        updateTabsetPanel(session, "tab", selected = "products")
        p_sel_id(as.numeric(nav$id))
      }
    }, ignoreInit = TRUE)
    p_sel <- reactive({
      id <- p_sel_id()
      x <- products()
      if (is.null(id) || is.null(x)) return(NULL)
      r <- x[x$product_id == id, , drop = FALSE]
      if (nrow(r)) r else NULL
    })
    output$p_toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      s <- p_sel()
      tagList(wb("p_new", tr("New product"), "plus", "btn-success btn-sm"),
              if (!is.null(s)) tagList(wb("p_edit", tr("Edit"), "pen"), status_btn("p_status", s$status),
                                       actionButton(ns("p_hist"), tr("History"), icon = icon("clock-rotate-left"),
                                                    class = "btn-default btn-sm")),
              wb("p_import", tr("Import..."), "file-import"))
    })
    output$p_detail <- renderUI({
      s <- p_sel()
      if (is.null(s)) return(NULL)
      rev()
      cols <- db_call(lcqc::lcqc_db_list, "column", filters = list(product = s$product_id), include_inactive = TRUE,
                      limit = 1e6L, session = session, alert = FALSE)
      mv <- db_call(lcqc::lcqc_db_method_for, s$product_id, session = session, alert = FALSE)
      lots_used <- if (!is.null(cols) && nrow(cols)) {
        key <- ifelse(is.na(cols$lot_number), tr("No lot"), cols$lot_number)
        u <- unique(key)
        df <- data.frame(u, vapply(u, function(k) sum(key == k), 0L), vapply(u, function(k) {
          n <- db_status_counts(cols[key == k, , drop = FALSE])
          n <- n[n > 0]
          paste(paste(n, vapply(names(n), function(st) db_code_text("column", st, tr), "")), collapse = ", ")
        }, ""), stringsAsFactors = FALSE)
        names(df) <- c(tr("Lot"), tr("Columns"), tr("Status"))
        db_html_table(df)
      } else tags$p(class = "lcqc-db-muted", tr("No columns yet."))
      div(class = "lcqc-db-section",
          tags$h4(s$part_number, " \u2014 ", s$name, " ", db_badge("record", s$status, tr),
                  # (Phase 6: the product's control charts on the Trends page)
                  actionButton(ns("p_trends"), tr("Trends"), icon = icon("chart-area"), class = "btn-default btn-sm",
                               style = "margin-left: 8px;")),
          div(class = "lcqc-db-kv",
              tags$span(tr("Dimensions")), tags$span(db_product_dims(s)),
              if (p3() && "usp_class" %in% names(s)) tagList(
                tags$span(tr("USP class (e.g. L1)")), tags$span(db_txt(s$usp_class)),
                tags$span(tr("Storage solvent")), tags$span(db_txt(s$storage_solvent))),
              tags$span(tr("Default test method")), tags$span(
                if (!is.null(mv) && nrow(mv)) paste0(mv$name[1] %||% mv$method_name[1], " v", mv$version_no[1], " (",
                                                     db_code_text("method_version", "approved", tr), ")")
                else if (!is.na(s$default_method_name)) paste(s$default_method_name, "\u2014", tr("no approved version"))
                else "\u2014"),
              tags$span(tr("Reference analysis")), tags$span(if (is.na(s$reference_analysis_id)) "\u2014" else
                sprintf("A-%06d", as.integer(s$reference_analysis_id)))),
          tags$h5(tags$strong(tr("Lots used for this product"))), lots_used)
    })
    product_form <- function(p = NULL) {
      ln <- lines()
      ln <- ln[ln$status == "active" | (!is.null(p) && ln$line_id %in% p$line_id), , drop = FALSE]
      m <- methods()
      ud$lcqc_db_product_edit <- p
      v <- function(f) if (is.null(p)) "" else db_txt(p[[f]])
      n <- function(f) if (is.null(p) || is.na(p[[f]])) NA else p[[f]]
      db_modal(session, modalDialog(
        title = if (is.null(p)) trp("New product") else paste(trp("Edit product"), p$part_number), size = "l", easyClose = FALSE,
        fluidRow(
          column(6,
                 textInput(ns("pf_pn"), paste(trp("Part number"), "*"), value = v("part_number")),
                 textInput(ns("pf_name"), trp("Name"), value = v("name"), width = "100%"),
                 selectInput(ns("pf_line"), trp("Product line"), choices = c(stats::setNames("", trp("No line")),
                                                                            stats::setNames(as.character(ln$line_id), ln$name)),
                             selected = if (is.null(p) || is.na(p$line_id)) "" else as.character(p$line_id)),
                 textInput(ns("pf_phase"), trp("Stationary phase"), value = v("phase")),
                 textInput(ns("pf_hw"), trp("Hardware"), value = v("hardware")),
                 if (isolate(p3())) tagList(
                   textInput(ns("pf_usp"), trp("USP class (e.g. L1)"), value = v("usp_class")),
                   textInput(ns("pf_solvent"), trp("Storage solvent"), value = v("storage_solvent"), width = "100%"))),
          column(6,
                 numericInput(ns("pf_len"), trp("Length (mm)"), value = n("length_mm"), min = 0),
                 numericInput(ns("pf_id"), trp("I.D. (mm)"), value = n("id_mm"), min = 0),
                 numericInput(ns("pf_dp"), trp("Particle size (\u00b5m)"), value = n("particle_um"), min = 0),
                 numericInput(ns("pf_pore"), trp("Pore size (\u00c5)"), value = n("pore_A"), min = 0),
                 selectInput(ns("pf_method"), trp("Default test method"),
                             choices = c(stats::setNames("", trp("None")), stats::setNames(as.character(m$method_id), m$name)),
                             selected = if (is.null(p) || is.na(p$default_method_id)) "" else as.character(p$default_method_id)))),
        textAreaInput(ns("pf_notes"), trp("Notes"), value = v("notes"), width = "100%", rows = 2),
        if (!is.null(p) && isTRUE(p$n_columns > 0)) db_reason_ui(ns, "pf_reason", "Reason (the product has columns)", tr = trp),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("pf_save"), trp("Save"), class = "btn-primary"))
      ), if (is.null(p)) "product_new" else "product_edit")
    }
    observeEvent(input$p_trends, {
      id <- isolate(p_sel_id())
      if (!is.null(id)) db_navigate("trends", kind = "product", id = as.numeric(id), session = session)
    })
    observeEvent(input$p_new, product_form())
    observeEvent(input$p_edit, product_form(isolate(p_sel())))
    observeEvent(input$pf_save, {
      p <- ud$lcqc_db_product_edit
      num <- function(x) if (is.null(x) || is.na(x)) NA else as.numeric(x)
      vals <- list(part_number = db_val(input$pf_pn), name = db_val(input$pf_name),
                   line = if (nzchar(input$pf_line %||% "")) as.numeric(input$pf_line) else NA,
                   phase = db_val(input$pf_phase), hardware = db_val(input$pf_hw), length_mm = num(input$pf_len),
                   id_mm = num(input$pf_id), particle_um = num(input$pf_dp), pore_A = num(input$pf_pore),
                   default_method = if (nzchar(input$pf_method %||% "")) as.numeric(input$pf_method) else NA,
                   notes = db_val(input$pf_notes))
      if (isolate(p3())) {
        vals$usp_class <- db_val(input$pf_usp)
        vals$storage_solvent <- db_val(input$pf_solvent)
      }
      if (is.na(vals$part_number)) return(db_alert(session, trp("Database"), trp("Enter the part number."), "warning"))
      if (is.na(vals$name) && is.null(p)) vals$name <- NULL
      db_call(lcqc::lcqc_db_product_save, vals, id = p$product_id, row_version = p$row_version,
              reason = db_val(input$pf_reason), write = TRUE, session = session,
              success = function(id) {
                db_modal_close(session)
                p_sel_id(as.numeric(id))
                notify(paste(trp("Product saved:"), vals$part_number))
              })
    })
    observeEvent(input$p_status, {
      s <- isolate(p_sel())
      record_status("product", s$product_id, s$status, s$part_number, s$row_version)
    })
    observeEvent(input$p_hist, {
      s <- isolate(p_sel())
      history_modal("product", s$product_id, paste(trp("History of"), s$part_number))
    })

    # ==== test methods and versions ====
    output$m_table <- DT::renderDataTable({
      x <- methods()
      req(!is.null(x))
      v <- reads(lcqc::lcqc_db_list, "method_version", include_inactive = TRUE, limit = 100000L)
      appr <- vapply(x$method_id, function(m) {
        r <- v[v$method_id == m & v$status == "approved", , drop = FALSE]
        if (nrow(r)) paste0("v", r$version_no[1]) else "\u2014"
      }, "")
      df <- data.frame(x$name, db_txt(x$description), ifelse(is.na(x$latest_version), "\u2014", paste0("v", x$latest_version)),
                       appr, stringsAsFactors = FALSE)
      names(df) <- c(tr("Name"), tr("Description"), tr("Latest version"), tr("Approved version"))
      db_dt(df)
    })
    m_sel <- reactive({
      x <- methods()
      i <- input$m_table_rows_selected
      if (is.null(x) || !length(i) || i[1] > nrow(x)) NULL else x[i[1], , drop = FALSE]
    })
    versions <- reactive({
      m <- m_sel()
      if (is.null(m)) return(NULL)
      reads(lcqc::lcqc_db_list, "method_version", filters = list(method_id = m$method_id), include_inactive = TRUE)
    })
    output$m_toolbar <- renderUI({
      req(has_db())
      ud$lcqc_db()
      m <- m_sel()
      tagList(wb("m_new", tr("New test method"), "plus", "btn-success btn-sm"),
              db_testmix_method_button(ns, session, tr),
              if (!is.null(m)) tagList(wb("m_edit", tr("Edit"), "pen"),
                                       wb("v_new", tr("New version from current settings"), "file-circle-plus", "btn-primary btn-sm")))
    })
    output$v_head <- renderUI({
      m <- m_sel()
      if (is.null(m)) return(tags$p(class = "lcqc-db-muted", style = "margin-top: 8px;", tr("Choose a test method to see its versions.")))
      tags$h5(style = "margin-top: 12px;", tags$strong(tr("Versions of"), " ", m$name))
    })
    output$v_table <- DT::renderDataTable({
      v <- versions()
      req(!is.null(v))
      v <- v[order(v$version_no, decreasing = TRUE), , drop = FALSE]
      df <- data.frame(paste0("v", v$version_no), vapply(v$status, function(s) as.character(db_badge("method_version", s, tr)), ""),
                       db_fmt_time(v$created_at), db_txt(v$created_by), db_txt(v$change_note), substr(v$settings_sha256, 1, 12),
                       db_txt(v$lcqc_version), paste(db_fmt_time(v$approved_at), db_txt(v$approved_by)), stringsAsFactors = FALSE)
      names(df) <- c(tr("Version"), tr("Status"), tr("Created"), tr("By"), tr("Change note"), tr("Settings fingerprint"),
                     tr("LCQC version"), tr("Approved"))
      db_dt(df, escape = setdiff(seq_along(df), 2), dom = "tp")
    })
    v_sel <- reactive({
      v <- versions()
      if (is.null(v)) return(NULL)
      v <- v[order(v$version_no, decreasing = TRUE), , drop = FALSE]
      i <- input$v_table_rows_selected
      if (!length(i) || i[1] > nrow(v)) NULL else v[i[1], , drop = FALSE]
    })
    output$v_detail <- renderUI({
      v <- v_sel()
      if (is.null(v)) return(NULL)
      ud$lcqc_db()
      cond <- tryCatch(jsonlite::fromJSON(v$conditions_json, simplifyVector = FALSE), error = function(e) list())
      labs <- c(mp = "Mobile phase", flow = "Flow rate", temp = "Temperature", inj = "Injection volume", sp = "Shipment phase")
      div(class = "lcqc-db-section",
          tags$h5(tags$strong(paste0(v$method_name, " v", v$version_no)), " ", db_badge("method_version", v$status, tr)),
          if (length(cond)) div(class = "lcqc-db-kv", lapply(names(cond), function(k)
            tagList(tags$span(if (k %in% names(labs)) tr(labs[[k]]) else k), tags$span(paste(unlist(cond[[k]]), collapse = " "))))),
          if (identical(v$status, "approved")) tags$p(class = "lcqc-db-muted", icon("lock"), " ",
                                                      tr("An approved version cannot be changed: make a new version.")),
          div(class = "lcqc-db-toolbar",
              if (identical(v$status, "draft")) wb("v_approve", tr("Approve"), "check", "btn-success btn-sm"),
              if (v$status %in% c("draft", "approved")) wb("v_retire", tr("Retire"), "box-archive"),
              actionButton(ns("v_load"), tr("Load into the app"), icon = icon("upload"), class = "btn-primary btn-sm")))
    })
    observeEvent(input$m_new, {
      ud$lcqc_db_method_edit <- NULL
      db_modal(session, modalDialog(title = trp("New test method"), easyClose = FALSE,
                                    textInput(ns("mf_name"), paste(trp("Name"), "*"), width = "100%"),
                                    textAreaInput(ns("mf_desc"), trp("Description"), width = "100%", rows = 3),
                                    footer = tagList(modalButton(trp("Cancel")), actionButton(ns("mf_save"), trp("Save"), class = "btn-primary"))),
               "method_new")
    })
    observeEvent(input$m_edit, {
      m <- isolate(m_sel())
      ud$lcqc_db_method_edit <- m
      db_modal(session, modalDialog(title = paste(trp("Edit test method"), m$name), easyClose = FALSE,
                                    textInput(ns("mf_name"), paste(trp("Name"), "*"), value = m$name, width = "100%"),
                                    textAreaInput(ns("mf_desc"), trp("Description"), value = db_txt(m$description), width = "100%", rows = 3),
                                    footer = tagList(modalButton(trp("Cancel")), actionButton(ns("mf_save"), trp("Save"), class = "btn-primary"))),
               "method_edit")
    })
    observeEvent(input$mf_save, {
      m <- ud$lcqc_db_method_edit
      db_call(lcqc::lcqc_db_method_save, db_val(input$mf_name), description = db_val(input$mf_desc), id = m$method_id,
              row_version = m$row_version, write = TRUE, session = session, success = function(id) db_modal_close(session))
    })
    observeEvent(input$v_new, {
      m <- isolate(m_sel())
      ri <- function(k) {
        v <- tryCatch(isolate(main_input[[paste0("rep-tpars_", k)]]), error = function(e) NULL)
        if (is.null(v)) "" else as.character(v)
      }
      db_modal(session, modalDialog(
        title = paste(trp("New version of"), m$name), size = "l", easyClose = FALSE,
        tags$p(trp("The version takes the settings LCQC uses now (all modules, as Save/load saves a method). Serial, part and batch numbers, description, operator, document number, back pressure and the column dimensions are never stored in a method version.")),
        if (isolate(p3()) && NROW(isolate(versions()))) {
          tags$p(class = "lcqc-db-muted", icon("copy"), " ",
                 sprintf(trp("The named peaks, specifications and certificate choices of v%s are copied into the new version."),
                         max(isolate(versions())$version_no)))
        },
        tags$h5(tags$strong(trp("Test conditions printed on reports (from tab 9)"))),
        fluidRow(column(6, textInput(ns("vf_mp"), trp("Mobile phase"), value = ri("mp"), width = "100%"),
                        textInput(ns("vf_flow"), trp("Flow rate"), value = ri("flow"), width = "100%"),
                        textInput(ns("vf_temp"), trp("Temperature"), value = ri("temp"), width = "100%")),
                 column(6, textInput(ns("vf_inj"), trp("Injection volume"), value = ri("inj"), width = "100%"),
                        textInput(ns("vf_sp"), trp("Shipment phase"), value = ri("sp"), width = "100%"))),
        db_reason_ui(ns, "vf_note", "Change note (what is new in this version)", tr = trp),
        footer = tagList(modalButton(trp("Cancel")), db_write_button(ns("vf_save"), trp("Save as draft"), "floppy-disk",
                                                                     session, trp, class = "btn-primary"))
      ), "version_new")
    })
    observeEvent(input$vf_save, {
      m <- isolate(m_sel())
      settings <- tryCatch(settings_fun(), error = function(e) e)
      if (inherits(settings, "condition") || !is.list(settings)) {
        return(db_alert(session, trp("Database"), paste(trp("The current settings cannot be read:"),
                                                        if (inherits(settings, "condition")) conditionMessage(settings)), "error"))
      }
      cond <- list(mp = db_val(input$vf_mp), flow = db_val(input$vf_flow), temp = db_val(input$vf_temp),
                   inj = db_val(input$vf_inj), sp = db_val(input$vf_sp))
      cond <- cond[!vapply(cond, is.na, logical(1))]
      db_call(lcqc::lcqc_db_method_version_new, m$method_id, settings, conditions = cond, change_note = db_val(input$vf_note),
              write = TRUE, session = session, success = function(id) {
                db_modal_close(session)
                notify(trp("New method version saved as a draft."))
              })
    })
    observeEvent(input$v_approve, {
      v <- isolate(v_sel())
      if (isTRUE(isolate(meth$dirty()))) {
        return(db_alert(session, trp("Database"), trp("Save or undo the changes of the method definition first."), "warning"))
      }
      vs <- isolate(versions())
      prev <- vs[vs$status == "approved", , drop = FALSE]
      # (LCQC 1.4.0) a version whose specifications are all information ones (a method from a test-mix preset before
      # its limits are known) evaluates its tests but never passes them: said before it is approved
      sp <- if (isTRUE(isolate(p3()))) {
        db_call(lcqc::lcqc_db_method_definition, v$version_id, session = session, alert = FALSE)$specs
      }
      info_only <- NROW(sp) > 0L && !any(sp$severity %in% "release")
      db_reason_modal(session, ns, "version_approve", paste0(trp("Approve"), " ", v$method_name, " v", v$version_no),
                      paste(trp("An approved version cannot be changed."),
                            if (nrow(prev)) sprintf(trp("The approved version v%s is retired at the same time."), prev$version_no[1])),
                      "v_approve_ok", trp("Approve"), tr = trp, reason = FALSE, ok_class = "btn-success",
                      extra = if (info_only) tags$p(class = "lcqc-db-warn", icon("circle-info"), " ",
                                                    trp("This version has information specifications only: its tests are evaluated (values stored and trended) but get no automatic verdict, so no column passes and no certificate can be issued from them. Set release limits from measured data later (Database > Trends, Propose specification limits).")))
    })
    # Approve: the approval checks of spec 2.1. Problems that can be confirmed (overlapping windows, a release peak
    # picked automatically, Target Peaks, %RSD on height, a draft older than the approved version) are listed with a
    # box each; the confirmed codes are recorded in the status event. Other problems are refused with their list.
    approve <- function(confirm = NULL) {
      v <- isolate(v_sel())
      db_call(lcqc::lcqc_db_method_version_status, v$version_id, "approved", confirm = confirm, write = TRUE,
              session = session, success = function(x) {
                ud$lcqc_db_meth_confirmed <- NULL
                db_modal_close(session)
              },
              error = function(cnd) {
                cf <- as.character(unlist(cnd$confirm))
                pr <- cnd$problems
                ok <- inherits(cnd, "lcqc_db_rule") && length(cf) &&
                  (is.null(pr) || !NROW(pr) || all(pr$confirm %in% TRUE))
                if (!ok) return(FALSE)
                ud$lcqc_db_meth_confirmed <- unique(c(confirm, ud$lcqc_db_meth_confirmed))
                L <- db_lang(main_session %||% session)
                det <- if (NROW(pr)) pr$detail else rep(conditionMessage(cnd), length(cf))
                codes <- if (NROW(pr)) pr$code else cf
                names_ <- lapply(seq_along(codes), function(i) {
                  lab <- db_lbl(L, "method_check", codes[i])
                  tagList(tags$strong(if (identical(lab, codes[i])) trp("Confirm") else lab), tags$br(),
                          tags$span(class = "lcqc-db-muted", det[i]))
                })
                db_modal(session, modalDialog(
                  title = paste0(trp("Approve"), " ", v$method_name, " v", v$version_no), easyClose = FALSE,
                  tags$p(trp("The version can be approved when you confirm each point below. The confirmations are recorded with the approval.")),
                  checkboxGroupInput(ns("v_confirm"), NULL, choiceNames = names_, choiceValues = codes, width = "100%"),
                  footer = tagList(modalButton(trp("Cancel")),
                                   actionButton(ns("v_confirm_ok"), trp("Approve"), class = "btn-success"))),
                  "version_confirm")
                TRUE
              })
    }
    observeEvent(input$v_approve_ok, approve())
    observeEvent(input$v_confirm_ok, {
      sel <- as.character(unlist(input$v_confirm))
      if (!length(sel)) return(db_alert(session, trp("Database"), trp("Tick each point to confirm it."), "warning"))
      approve(unique(c(ud$lcqc_db_meth_confirmed, sel)))
    })
    observeEvent(input$v_retire, {
      v <- isolate(v_sel())
      db_reason_modal(session, ns, "version_retire", paste0(trp("Retire"), " ", v$method_name, " v", v$version_no), NULL,
                      "v_retire_ok", trp("Retire"), tr = trp)
    })
    observeEvent(input$v_retire_ok, {
      v <- isolate(v_sel())
      db_call(lcqc::lcqc_db_method_version_status, v$version_id, "retired", reason = db_val(input$reason), write = TRUE,
              session = session, success = function(x) db_modal_close(session))
    })
    observeEvent(input$v_load, {
      v <- isolate(v_sel())
      ud$lcqc_db_actions$apply_method(v$version_id)
    })

    # The method editor of the chosen version (Peaks, Specifications, Certificate; U-METHOD).
    meth <- db_method_editor_server("meth", i18n, version = reactive({
      v <- v_sel()
      if (is.null(v)) NULL else v$version_id
    }), active = active, main_input = main_input, main_session = main_session, sync = sync, current_fun = current_fun)
    # Phase 6: New method from a test mix... (utils/db_testmix.R); the new draft opens in the editor
    db_testmix_method_server(input, output, session, i18n, settings_fun = settings_fun, editor = meth,
                             current_fun = current_fun,
                             on_created = db_testmix_select_new(session, methods, m_sel, versions))
    # The certificate templates (WP5 U-TPL) as a sub-tab.
    db_templates_server("templates", i18n = i18n, sync = sync, config = config, main_input = main_input,
                        main_session = main_session, active = reactive(isTRUE(active()) && identical(input$tab, "templates")))

    imp <- db_import_server("import", i18n)
    observeEvent(input$p_import, imp$open("products"))
    observeEvent(input$l_import, imp$open("lines"))
    invisible(NULL)
  })
}
