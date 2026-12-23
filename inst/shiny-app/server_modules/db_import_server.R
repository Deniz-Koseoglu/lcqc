# server_modules/db_import_server.R
#
# The import wizard for registry tables (design/phase2_database_spec.md 4.9): product lines, products, lots, columns,
# instruments and test mixes from a CSV / text / Excel file. Old analyses (.lcqc files) are imported elsewhere (2.7).
#
#   1. Choose what and the file (Excel: the sheet and the header row); Download template.
#   2. Column mapping: every field with the column of the file matched automatically (EN/RU/TR synonyms,
#      lcqc::lcqc_import_mapping()), each changeable; options: existing records skip / fill empty fields, create the
#      missing lots (columns). Dates (YYYY-MM-DD, dd.mm.yyyy, dd/mm/yyyy, Excel day numbers), the delimiter, decimal
#      mark and encoding are recognised by the package.
#   3. Check: every row OK / warning / error with its message (a dry run, nothing written).
#   4. Import valid rows (500 per transaction; the source file is archived; one 'import' event); the rows not imported
#      can be downloaded as CSV with the reason.
#
# Used by a page module:  imp <- db_import_server("import", i18n);  observeEvent(input$import, imp$open("columns"))

DB_IMPORT_WHAT <- c(lines = "Product lines", products = "Products", lots = "Lots", columns = "Columns",
                    instruments = "Instruments", test_mixes = "Test mixes")

# English labels of the import fields (the field code is shown when a newer package has more fields).
DB_IMPORT_FIELDS <- c(name = "Name", serial_pattern = "Serial pattern", lot_pattern = "Lot pattern",
                      pattern_policy = "Pattern policy", notes = "Notes", part_number = "Part number",
                      line = "Product line", phase = "Stationary phase", length_mm = "Length (mm)", id_mm = "I.D. (mm)",
                      particle_um = "Particle size (\u00b5m)", pore_A = "Pore size (\u00c5)", hardware = "Hardware",
                      default_method = "Default test method", lot_number = "Lot number", kind = "Lot kind",
                      parent_lot = "Parent lot", material = "Material", manufactured_on = "Made on",
                      supplier = "Supplier", supplier_lot = "Supplier lot", status = "Status",
                      serial = "Serial number", product = "Product", lot = "Lot", packed_on = "Packed on",
                      packing_station = "Packing station", packed_by = "Packed by", hardware_lot = "Hardware lot",
                      order_ref = "Order reference", shipped_on = "Shipped on", model = "Model",
                      serial_no = "Instrument serial number", location = "Location", match_text = "Match text",
                      expires_on = "Expires on", composition = "Composition")

db_import_server <- function(id, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    st <- reactiveValues(step = 1L, what = "columns", data = NULL, file = NULL, name = NULL, check = NULL,
                         result = NULL, error = NULL)

    open <- function(what = "columns") {
      st$step <- 1L
      st$what <- what
      st$data <- NULL
      st$file <- NULL
      st$check <- NULL
      st$result <- NULL
      st$error <- NULL
      db_modal(session, modalDialog(
        title = trp("Import from a CSV or Excel file"), size = "l", easyClose = FALSE,
        uiOutput(ns("body")),
        footer = uiOutput(ns("footer"))
      ), "import")
    }

    what_choices <- function() stats::setNames(names(DB_IMPORT_WHAT), vapply(DB_IMPORT_WHAT, tr, ""))

    output$body <- renderUI({
      step <- st$step
      if (step == 1L) {
        xl <- !is.null(st$name) && grepl("[.]xlsx?$", tolower(st$name))
        return(tagList(
          selectInput(ns("what"), tr("What is imported"), choices = what_choices(), selected = st$what),
          fileInput(ns("file"), tr("File (.csv, .txt, .xlsx, .xls)"), accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"),
                    width = "100%"),
          if (xl) fluidRow(column(6, uiOutput(ns("sheet_ui"))),
                           column(6, numericInput(ns("header_row"), tr("Header row"), value = 1, min = 1, max = 100))),
          if (!is.null(st$error)) tags$p(class = "lcqc-db-err", st$error),
          if (!is.null(st$data)) tags$p(class = "lcqc-db-ok", icon("check"), " ",
                                        sprintf(tr("%d rows and %d columns read from %s."), nrow(st$data), ncol(st$data), st$name)),
          tags$p(class = "lcqc-db-muted", tr("The first row holds the column names. Commas or semicolons, decimal commas and UTF-8 or Windows text are recognised. Dates: YYYY-MM-DD, dd.mm.yyyy, dd/mm/yyyy or Excel dates.")),
          downloadLink(ns("template"), tagList(icon("download"), " ", tr("Download the template for this table")))
        ))
      }
      if (step == 2L) {
        d <- st$data
        map <- tryCatch(lcqc::lcqc_import_mapping(names(d), st$what), error = function(e) character(0))
        opts <- c(stats::setNames("", tr("(not in the file)")), stats::setNames(names(d), names(d)))
        rows <- lapply(names(map), function(f) {
          lab <- if (f %in% names(DB_IMPORT_FIELDS)) tr(DB_IMPORT_FIELDS[[f]]) else f
          div(style = "display: inline-block; width: 32%; vertical-align: top; padding-right: 8px;",
              selectInput(ns(paste0("map_", f)), lab, choices = opts, selected = if (is.na(map[[f]])) "" else map[[f]]))
        })
        return(tagList(
          tags$p(tags$strong(tr(DB_IMPORT_WHAT[[st$what]])), " \u00b7 ", st$name, " \u00b7 ",
                 sprintf(tr("%d rows"), nrow(d))),
          tags$h5(tags$strong(tr("Columns of the file"))),
          div(rows),
          tags$h5(tags$strong(tr("Options"))),
          radioButtons(ns("existing"), tr("Records that exist already"), inline = TRUE, choiceValues = c("skip", "fill_empty"),
                       choiceNames = list(tr("Skip them"), tr("Fill their empty fields"))),
          if (identical(st$what, "columns")) checkboxInput(ns("create_lots"), tr("Create the lots that do not exist yet (number only)")),
          if (!is.null(st$error)) tags$p(class = "lcqc-db-err", st$error)
        ))
      }
      # steps 3 (check) and 4 (done)
      ch <- if (step == 4L) st$result else st$check
      if (is.null(ch)) return(NULL)
      n <- table(factor(ch$action, levels = c("create", "update", "skip", "error")))
      warn <- ch$action != "error" & !is.na(ch$problem)
      cls <- ifelse(ch$action == "error", "lcqc-db-err", ifelse(warn, "lcqc-db-warn", "lcqc-db-ok"))
      df <- data.frame(ch$row, db_txt(ch$key), vapply(ch$action, function(a) db_code_text("import_action", a, tr), ""),
                       db_txt(ch$problem), stringsAsFactors = FALSE)
      names(df) <- c(tr("Row"), tr("Key"), tr("Action"), tr("Problem or warning"))
      tagList(
        if (step == 4L) div(class = "lcqc-db-banner lcqc-db-banner-info", icon("check"), " ",
                            sprintf(tr("Imported: %d new, %d updated; %d skipped, %d with errors."),
                                    n[["create"]], n[["update"]], n[["skip"]], n[["error"]]))
        else tags$p(sprintf(tr("Check: %d new, %d to fill, %d skipped, %d with errors, %d with warnings. Nothing is written yet."),
                            n[["create"]], n[["update"]], n[["skip"]], n[["error"]], sum(warn))),
        div(style = "max-height: 360px; overflow-y: auto;",
            tags$table(class = "table table-condensed lcqc-db-table",
                       tags$thead(tags$tr(lapply(names(df), tags$th))),
                       tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(class = cls[i], lapply(df[i, ], tags$td)))))),
        if (step == 4L && any(ch$action %in% c("skip", "error")))
          downloadLink(ns("skipped"), tagList(icon("download"), " ", tr("Download the rows not imported (CSV)")))
      )
    })
    output$footer <- renderUI({
      step <- st$step
      tagList(
        modalButton(tr(if (step == 4L) "Close" else "Cancel")),
        if (step %in% 2:3) actionButton(ns("back"), tr("Previous step"), icon = icon("arrow-left")),
        if (step == 1L && !is.null(st$data)) actionButton(ns("next1"), tr("Next step"), icon = icon("arrow-right"), class = "btn-primary"),
        if (step == 2L) actionButton(ns("check"), tr("Check the rows"), icon = icon("list-check"), class = "btn-primary"),
        if (step == 3L) db_write_button(ns("go"), sprintf(tr("Import %d valid rows"), sum(st$check$action %in% c("create", "update"))),
                                        "file-import", session, tr, class = "btn-success")
      )
    })
    output$sheet_ui <- renderUI({
      req(st$file)
      sh <- tryCatch(readxl::excel_sheets(st$file), error = function(e) character(0))
      if (!length(sh)) return(NULL)
      selectInput(ns("sheet"), tr("Sheet"), choices = sh)
    })
    output$template <- downloadHandler(
      filename = function() paste0("lcqc-import-", input$what %||% st$what, ".csv"),
      content = function(file) lcqc::lcqc_import_template(input$what %||% st$what, file))

    read_file <- function() {
      st$error <- NULL
      st$data <- NULL
      if (is.null(st$file)) return()
      sheet <- if (!is.null(input$sheet) && nzchar(input$sheet)) input$sheet else 1
      hr <- suppressWarnings(as.integer(input$header_row %||% 1))
      d <- tryCatch(lcqc::lcqc_read_table(st$file, sheet = sheet, header_row = if (is.na(hr)) 1L else hr),
                    error = function(e) e)
      if (inherits(d, "condition")) {
        st$error <- paste(trp("The file cannot be read:"), conditionMessage(d))
        return()
      }
      if (!nrow(d)) {
        st$error <- trp("The file has no rows.")
        return()
      }
      st$data <- d
    }
    observeEvent(input$what, st$what <- input$what)
    observeEvent(input$file, {
      f <- input$file
      if (is.null(f) || !nrow(f)) return()
      # (a copy under its own name: the archived source file keeps the name the user knows)
      d <- tempfile("lcqcimport")
      dir.create(d)
      st$file <- file.path(d, basename(f$name[1]))
      file.copy(f$datapath[1], st$file)
      st$name <- f$name[1]
      read_file()
    })
    observeEvent(list(input$sheet, input$header_row), if (!is.null(st$file)) read_file(), ignoreInit = TRUE)
    observeEvent(input$next1, st$step <- 2L)
    observeEvent(input$back, {
      st$step <- if (st$step == 3L) 2L else 1L
      st$error <- NULL
    })

    mapping <- function() {
      map <- tryCatch(lcqc::lcqc_import_mapping(names(st$data), st$what), error = function(e) character(0))
      for (f in names(map)) {
        v <- input[[paste0("map_", f)]]
        if (!is.null(v)) map[[f]] <- if (nzchar(v)) v else NA_character_
      }
      map
    }
    run <- function(dry) {
      db_call(lcqc::lcqc_db_import, st$data, what = st$what, mapping = mapping(),
              existing = input$existing %||% "skip", create_lots = isTRUE(input$create_lots), source_file = st$file,
              dry_run = dry, write = !dry, session = session,
              error = function(cnd) {
                st$error <- db_condition_text(cnd, trp)$text
                FALSE
              })
    }
    observeEvent(input$check, {
      st$error <- NULL
      res <- run(TRUE)
      if (is.null(res)) return()
      st$check <- res
      st$step <- 3L
    })
    observeEvent(input$go, {
      res <- run(FALSE)
      if (is.null(res)) return()
      st$result <- res
      st$step <- 4L
    })
    output$skipped <- downloadHandler(
      filename = function() paste0("lcqc-import-not-imported-", format(Sys.Date()), ".csv"),
      content = function(file) {
        r <- st$result
        bad <- r[r$action %in% c("skip", "error"), , drop = FALSE]
        rows <- st$data[bad$row, , drop = FALSE]
        out <- cbind(data.frame(row = bad$row, action = bad$action, reason = db_txt(bad$problem),
                                stringsAsFactors = FALSE), rows)
        con <- file(file, open = "w", encoding = "UTF-8")
        on.exit(close(con))
        cat(intToUtf8(0xfeff), file = con)   # (a byte-order mark: Excel then reads the UTF-8 text correctly)
        utils::write.csv(out, con, row.names = FALSE, na = "")
      })

    list(open = open, state = st)
  })
}
