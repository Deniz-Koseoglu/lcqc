# server_modules/data_import_server.R
library(shinyjs)
source(system.file("shiny-app", "utils", "data_loading.R", package = "lcqc"))
source(system.file("shiny-app", "utils", "lcqc_adapter.R", package = "lcqc"))
source(system.file("shiny-app", "utils", "messages.R", package = "lcqc"))
source(system.file("shiny-app", "utils", "helper.R", package = "lcqc"))
source(system.file("shiny-app", "intro", "tab1_intro.R", package = "lcqc"))

infile_read_server <- function(id, sync, config, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #Reactive version of i18n
    i18n_r <- reactive({i18n})
    # Translation for messages built while a file is read: isolate()d, so
    # that a language switch does not read the file again (texts that are
    # not in the translation file yet are shown in English, without warning)
    tr_now <- function(x) isolate(suppressWarnings(i18n_r()$t(x)))

    # Task 4: at module startup no file is loaded, so the entire dependent
    # input group must start disabled with a placeholder visible. The
    # observe() blocks further below will enable/repopulate them once
    # csv_data() or shim_data() produces a non-NULL value, and disable
    # them again if a file is later cleared.
    #
    # IMPORTANT: this initialiser MUST run inside a reactive context
    # because shiny.i18n's Translator$t() internally reads a reactiveVal
    # for the current language and errors with "Operation not allowed
    # without an active reactive context" if called from a non-reactive
    # callback (e.g. session$onFlushed). observeEvent(TRUE, ..., once = TRUE)
    # gives us a one-shot reactive consumer that fires exactly once on the
    # first flush.
    observeEvent(TRUE, {
      gated_ids <- c(
        # Shimadzu dependent inputs
        "chromatogramChoice", "peakTableChoice",
        "shim_trange_lower", "shim_trange_upper",
        "shimTimeColumn", "shimIntensityColumn",
        # CSV dependent inputs (csv_trange_lower/upper not listed:
        # their disabled state is baked into their renderUI blocks)
        "timeColumn", "intensityColumn"
      )
      for (id in gated_ids) shinyjs::disable(id)

      # Place "Load a file first" placeholder inside each of the select
      # widgets so users immediately see why they are greyed out.
      placeholder <- setNames("", i18n_r()$t("Load a file first"))
      updateSelectInput(session, "chromatogramChoice", choices = placeholder, selected = "")
      updateSelectInput(session, "peakTableChoice",   choices = placeholder, selected = "")
      updateSelectInput(session, "shimTimeColumn",    choices = placeholder, selected = "")
      updateSelectInput(session, "shimIntensityColumn", choices = placeholder, selected = "")
      updateSelectInput(session, "timeColumn",        choices = placeholder, selected = "")
      updateSelectInput(session, "intensityColumn",   choices = placeholder, selected = "")
    }, once = TRUE, ignoreInit = FALSE)

    #Observers that dynamically hide output tabs
    # Metadata tab
    tabvec <- setNames(c("metadata_tab", "similaritytable_tab", "peaktable_tab", "peaknames_tab"),
                       c("metadata", "simtable", "ptable", "pnames"))

    lapply(names(tabvec), function(input_name) {
      observeEvent(input[[input_name]], {
        toggle_tab_enabled(
          session      = session,
          tabset_id    = "shimadzuMainTabs",
          tab_value    = ns(tabvec[[input_name]]),
          enabled      = isTRUE(input[[input_name]]),
          fallback_tab = ns("chromatogram_tab")
        )
      }, ignoreInit = TRUE)
    })

    #Help buttons render (consolidated)
    observe_helpers(withMathJax = TRUE)
    register_help_buttons(output, i18n_r, list(tab1_HELP = "tab1_help_en"))

    #Render UI elements
    #CSV upload
    # (The output container itself has the id csvFile_div / file1_div, which
    # the guided tour points at; the div inside has none.)
    output$csvFile_div <- renderUI({
      div(
        fileInput(ns("csvFile"),
          label = i18n_r()$t("Choose CSV File"),
          accept = c(".csv"),
          buttonLabel = i18n$t("Browse"),
          placeholder = i18n_r()$t("No file selected"))
      )
    })

    #TXT upload
    output$file1_div <- renderUI({
      div(
        fileInput(ns("file1"),
          label = i18n_r()$t("Choose Instrument File"),
          accept = c(".txt", ".lcd", ".gcd", ".qgd", ".cdf"),
          buttonLabel = i18n$t("Browse"),
          placeholder = i18n_r()$t("No file selected"))
      )
    })

    # CSV RT range inputs.
    # The disabled state is baked INTO the renderUI rather than set
    # via a separate shinyjs::disable() call, because the inputs are
    # rebuilt on every renderUI re-fire (e.g. language switch) and a
    # disable() targeting an input that doesn't currently exist in
    # the DOM has no effect — the new instance would render enabled.
    #
    # We depend on input$csvFile DIRECTLY (not on csv_data()) because
    # csv_data() does `req(input$csvFile)` at its top, which silently
    # short-circuits any consumer when no file is loaded — including
    # this renderUI. Reading the input value directly lets the renderUI
    # run unconditionally: rendering a disabled input when no file is
    # loaded and an enabled one once a file is uploaded.
    output$csv_trange_lower_div <- renderUI({
      # Consider EITHER a real upload OR the example override as
      # "file loaded". The example override (example_csv_file) is
      # populated by the Load Example button — we read current_csv_file
      # here, NOT input$csvFile, so the example path properly enables
      # the inputs.
      no_data <- is.null(current_csv_file())
      current <- isolate(input$csv_trange_lower)
      val <- if (!is.null(current)) {
        current
      } else if (!is.null(config$dimp$csv_trange_lower$value) &&
                 is.numeric(config$dimp$csv_trange_lower$value)) {
        round(config$dimp$csv_trange_lower$value, 3)
      } else {
        config$dimp$csv_trange_lower$value
      }
      range_badge_input(
        ns, "csv_trange_lower", i18n_r()$t("RT Lower"),
        value = val,
        step = 0.001,
        tooltip = i18n_r()$t("Retention Time Lower Limit — only points with time at or above this value are kept"),
        disabled = no_data,
        help = input_help(i18n_r()$t("Lower retention time bound for analysis. Points with time below this value are discarded. Leave empty to use the full chromatogram."), title = i18n_r()$t("RT Lower"))
      )
    })

    output$csv_trange_upper_div <- renderUI({
      no_data <- is.null(current_csv_file())
      current <- isolate(input$csv_trange_upper)
      val <- if (!is.null(current)) {
        current
      } else if (!is.null(config$dimp$csv_trange_upper$value) &&
                 is.numeric(config$dimp$csv_trange_upper$value)) {
        round(config$dimp$csv_trange_upper$value, 3)
      } else {
        config$dimp$csv_trange_upper$value
      }
      range_badge_input(
        ns, "csv_trange_upper", i18n_r()$t("RT Upper"),
        value = val,
        step = 0.001,
        tooltip = i18n_r()$t("Retention Time Upper Limit — only points with time at or below this value are kept"),
        disabled = no_data,
        help = input_help(i18n_r()$t("Upper retention time bound for analysis. Points with time above this value are discarded. Leave empty to use the full chromatogram."), title = i18n_r()$t("RT Upper"))
      )
    })

    #For table translation
    tablang <- reactive({
      list(
        sDecimal = i18n$t("."),
        sInfoThousands = i18n$t(","),
        sProcessing = i18n$t("Processing..."),
        sSearch = i18n$t("Search:"),
        sLengthMenu = i18n$t("Show _MENU_ entries"),
        sInfo = i18n$t("Showing _START_ to _END_ of _TOTAL_ entries"),
        sInfoEmpty = i18n$t("Showing 0 to 0 of 0 entries"),
        sInfoFiltered = i18n$t("(filtered from _MAX_ total entries)"),
        sInfoPostFix = "",
        sLoadingRecords = i18n$t("Loading..."),
        sZeroRecords = i18n$t("No matching records found"),
        sEmptyTable = i18n$t("No data available in table"),
        oPaginate = list(
          sFirst = i18n$t("First"), sPrevious = i18n$t("Previous"),
          sNext = i18n$t("Next"), sLast = i18n$t("Last")
        ),
        oAria = list(
          sSortAscending = i18n$t(": activate to sort column ascending"),
          sSortDescending = i18n$t(": activate to sort column descending")
        ))
    })

    #Update Dropdown lists
    # The dataSource selector now sits in a flex row alongside a
    # vertical divider and a "Load Example" action button. The label
    # is rendered OUTSIDE the flex row so all three items in the row
    # (select widget, divider, button) align on the same baseline —
    # otherwise the label-bearing select column is taller than the
    # button and the button sits below the select. Setting
    # label = NULL on the selectInput keeps it labelless inside the
    # row, while a sibling <label> renders the text above with the
    # standard Bootstrap control-label styling.
    # (Containers of server-rendered inputs are named '<input id>_ui': an
    # output and an input must not share an HTML id.)
    output$dataSource_ui <- renderUI({
      tagList(
        # Labels row - both labels aligned at top
        tags$div(
          style = "display: flex; gap: 10px; margin-bottom: 4px;",
          tags$div(
            style = "flex: 1; min-width: 0;",
            tags$label(
              class = "control-label",
              style = "margin-bottom: 0;",
              label_with_tooltip(
                i18n$t("Data Source"),
                i18n_r()$t("Choose the source of your chromatogram file. Select Instrument File for Shimadzu data (.lcd, .gcd, .qgd binary files or .txt ASCII exports, with peak tables and metadata) or ANDI/AIA (.cdf) exports from any vendor, or CSV File for a simple two-column data file.")
              )
            )
          ),
          tags$div(style = "width: 1px;"), # spacer for divider
          tags$div(
            style = "min-width: 220px; text-align: left;",
            tags$label(
              class = "control-label",
              style = "margin-bottom: 0;",
              i18n$t("Load Example Data")
            )
          )
        ),
        # Inputs row - selector, divider, example dropdown + button
        tags$div(
          class = "lcqc-datasource-row",
          style = "display: flex; align-items: stretch; gap: 10px; margin-bottom: 15px;",
          tags$style(HTML(
            ".lcqc-datasource-row .form-group { margin-bottom: 0 !important; }"
          )),
          # Data Source selector
          tags$div(
            style = "flex: 1; min-width: 0;",
            selectInput(
              ns("dataSource"),
              label = NULL,
              # Value "Shimadzu TXT" is kept for compatibility with saved
              # settings; it now covers all instrument files.
              choices = setNames(
                c("Shimadzu TXT", "CSV File"),
                i18n_r()$t(c("Instrument File", "CSV File"))
              ),
              # Keep the current choice when this re-renders (language
              # switch); the config default applies only at startup.
              selected = isolate(input$dataSource) %||% config$dimp$dataSource$selected,
              width = "100%"
            )
          ),
          # Vertical divider
          tags$div(
            style = "width: 1px; background-color: #ced4da;"
          ),
          # Load Example dropdown and button
          tags$div(
            style = "display: flex; align-items: center; gap: 6px;",
            tags$div(
              class = "example-select-wrapper",
              uiOutput(ns("example_select_ui"))
            ),
            actionButton(
              ns("load_example"),
              i18n$t("Load"),
              class = "btn-primary",
              icon = icon("vial")
            )
          )
        )
      )
    })

    # Reactive example dropdown based on data source
    output$example_select_ui <- renderUI({
      data_source <- input$dataSource
      if (is.null(data_source)) data_source <- config$dimp$dataSource$selected

      if (data_source == "Shimadzu TXT") {
        choices <- c(
          "GC-FID 1" = "exgc_shim1.txt",
          "GC-MS 1" = "exgcms_shim1.txt",
          "GC-MS 2" = "exgcms_shim2.txt",
          "GC-MS 3" = "exgcms_shim3.txt",
          "GC-MS 4" = "exgcms_shim4.txt",
          "HPLC 1" = "exlc_shim1.txt",
          "HPLC 2" = "exlc_shim2.txt",
          "HPLC 3" = "exlc_shim3.txt",
          "HPLC 4" = "exlc_shim4.txt",
          # (the example sets of inst/examples, ANDI files of the demo database; lcqc::lcqc_examples())
          "SRM 870 (ANDI)" = "examples/srm870-lot-A/DC18-0101.cdf",
          "SRM 870 tailing (ANDI)" = "examples/srm870-lot-A/DC18-0107.cdf",
          "Tanaka 1 (ANDI)" = "examples/tanaka/DC18-0004-tanaka-run1.cdf"
        )
        selected <- "exlc_shim1.txt"
      } else {
        choices <- c(
          "Simulated 1" = "simlc1.csv",
          "Simulated 2" = "simlc2.csv",
          "Simulated 3" = "simlc3.csv",
          "Simulated 4" = "simlc4.csv",
          "Simulated 5" = "simlc5.csv",
          "Simulated 6" = "simlc6.csv",
          "Simulated 7" = "simlc7.csv",
          "Real LC 1" = "exlc1.csv",
          "Real LC 2" = "exlc2.csv",
          "Real LC 3" = "exlc3.csv",
          "Real LC 4" = "exlc4.csv",
          "Real LC 5" = "exlc5.csv",
          "Real LC 6" = "exlc6.csv",
          "Real LC 7" = "exlc7.csv",
          "Real LC 8" = "exlc8.csv",
          "Real LC 9" = "exlc9.csv",
          "Real LC 10" = "exlc10.csv",
          "Real LC 11" = "exlc11.csv"
        )
        selected <- "simlc1.csv"
      }

      selectInput(
        ns("example_select"),
        label = NULL,
        choices = choices,
        selected = selected,
        width = "140px"
      )
    })

    output$mode_ui <- renderUI({
      current <- isolate(input$mode)
      sel <- if (!is.null(current)) current else config$dimp$mode$selected
      selectInput(ns("mode"),
                  label = label_tooltip_help(
                    i18n_r()$t("Chromatogram Mode"),
                    i18n_r()$t("Acquisition mode (GC-FID, GC-MS, HPLC)"),
                    i18n_r()$t("Select the type of chromatogram acquisition mode (GC-FID, GC-MS, or HPLC). This helps the application correctly parse your data."),
                    i18n_r()$t("Chromatogram Mode")),
                  choices = setNames(c("fid", "gcms", "lc"), i18n_r()$t(c("GC-FID","GC-MS","HPLC"))),
                  selected = sel)
    })

    # --- Task 1 & 2: separator selectInputs rendered server-side so labels
    # translate reactively. Choice VALUES are preserved exactly as the
    # original code had them (notably "\\t" is a TWO-CHARACTER literal,
    # NOT a real tab — this preserves the original behaviour even if it
    # looks unusual). Only display LABELS are translated. ---
    output$sep_select <- renderUI({
      current <- isolate(input$sep)
      sel <- if (!is.null(current)) current else config$dimp$sep$selected
      selectInput(
        ns("sep"),
        label = label_tooltip_help(
          i18n_r()$t("Column Separator"),
          i18n_r()$t("Character separating columns"),
          i18n_r()$t("Character used to separate columns in the Shimadzu file. Auto-detect works for the standard layouts; pick a specific one to override."),
          i18n_r()$t("Column Separator")),
        choices = setNames(
          c("auto", ",", ";", "\\t"),
          i18n_r()$t(c("Auto-detect", "Comma", "Semicolon", "Tab"))
        ),
        selected = sel
      )
    })

    output$decsep_select <- renderUI({
      current <- isolate(input$decsep)
      sel <- if (!is.null(current)) current else config$dimp$decsep$selected
      selectInput(
        ns("decsep"),
        label = label_tooltip_help(
          i18n_r()$t("Decimal Separator"),
          i18n_r()$t("Character for decimal point"),
          i18n_r()$t("Character used as the decimal point in the Shimadzu file. Auto-detect works in most cases; pick a specific one to override."),
          i18n_r()$t("Decimal Separator")),
        choices = setNames(
          c("auto", ".", ","),
          i18n_r()$t(c("Auto-detect", "Full stop", "Comma"))
        ),
        selected = sel
      )
    })

    output$csvSep_select <- renderUI({
      current <- isolate(input$csvSep)
      sel <- if (!is.null(current)) current else config$dimp$csvSep$selected
      selectInput(
        ns("csvSep"),
        label = label_tooltip_help(
          i18n_r()$t("Column Separator"),
          i18n_r()$t("Character separating columns"),
          i18n_r()$t("Character used to separate columns in your CSV file (comma, semicolon, or tab)."),
          i18n_r()$t("Column Separator")),
        choices = setNames(
          c(",", ";", "\\t"),
          i18n_r()$t(c("Comma", "Semicolon", "Tab"))
        ),
        selected = sel
      )
    })

    output$csvDecsep_select <- renderUI({
      current <- isolate(input$csvDecsep)
      sel <- if (!is.null(current)) current else config$dimp$csvDecsep$selected
      selectInput(
        ns("csvDecsep"),
        label = label_tooltip_help(
          i18n_r()$t("Decimal Separator"),
          i18n_r()$t("Character for decimal point"),
          i18n_r()$t("Character used as the decimal point in your CSV file (period or comma)."),
          i18n_r()$t("Decimal Separator")),
        choices = setNames(
          c(".", ","),
          i18n_r()$t(c("Full stop", "Comma"))
        ),
        selected = sel
      )
    })

    # --- Shimadzu panel: server-rendered inputs for dynamic i18n ---
    # These selects re-render on every language switch. They are rebuilt
    # with the choices and selection they currently have (read through
    # isolate(), so the data and selections are not dependencies): built
    # with choices = NULL they came back empty, and the observers that fill
    # them only re-run when the data change, so the plot disappeared.
    # Without a file they render disabled with the "Load a file first"
    # placeholder, as at startup.
    # 'current' gives the selection to keep (default: the input's value);
    # 'empty_text' the placeholder shown when the data give no choices.
    shim_select_ui <- function(id, label, choices_fun, current = function() input[[id]], empty_text = NULL) {
      d <- tryCatch(isolate(shim_data()), error = function(e) NULL)
      if (is.null(d)) {
        return(shinyjs::disabled(selectInput(
          ns(id), label = label,
          choices = setNames("", i18n_r()$t("Load a file first")), selected = "")))
      }
      ch <- tryCatch(choices_fun(d), error = function(e) NULL)
      if (!length(ch) && is.function(empty_text)) {
        return(selectInput(ns(id), label = label, choices = setNames("", empty_text()), selected = ""))
      }
      cur <- isolate(current())
      selectInput(ns(id), label = label, choices = ch,
                  selected = if (length(cur) == 1 && isTRUE(cur %in% ch)) cur else if (length(ch)) ch[1] else NULL)
    }
    # Columns of the chromatogram currently chosen in chromatogramChoice
    shim_selected_cols <- function(d) {
      ch <- isolate(shim_chrom_sel())
      if (length(ch) == 1 && is.list(d$chromatogram) && isTRUE(ch %in% names(d$chromatogram))) names(d$chromatogram[[ch]]) else NULL
    }

    output$chromatogramChoice_ui <- renderUI({
      shim_select_ui(
        "chromatogramChoice",
        label = label_tooltip_help(
          i18n_r()$t("Choose Chromatogram"),
          i18n_r()$t("Select the chromatogram to analyze from your uploaded file"),
          i18n_r()$t("After uploading your file, select the specific chromatogram you wish to analyze. For GC-MS data, this may list TIC or SIM chromatograms."),
          i18n_r()$t("Choose Chromatogram")),
        choices_fun = function(d) if (is.list(d$chromatogram)) names(d$chromatogram) else NULL,
        current = shim_chrom_sel
      )
    })

    output$peakTableChoice_ui <- renderUI({
      shim_select_ui(
        "peakTableChoice",
        label = label_tooltip_help(
          i18n_r()$t("Choose Peak Table"),
          i18n_r()$t("Select one of the peak tables stored in the file"),
          i18n_r()$t("Peak tables stored in the loaded file (the integration results of the instrument software) are listed here for selection, e.g. one per detector channel or PDA wavelength."),
          i18n_r()$t("Choose Peak Table")),
        choices_fun = function(d) {
          if (is.list(d$ptable) && length(d$ptable)) {
            shim_ptable_choices(names(d$ptable), function(x) suppressWarnings(i18n_r()$t(x)))
          } else NULL
        },
        empty_text = shim_no_ptable_text
      )
    })

    output$shim_trange_lower_ui <- renderUI({
      no_data <- is.null(current_shim_file())
      current <- isolate(input$shim_trange_lower)
      val <- if (!is.null(current)) {
        current
      } else if (!is.null(config$dimp$shim_trange_lower$value) &&
                 is.numeric(config$dimp$shim_trange_lower$value)) {
        round(config$dimp$shim_trange_lower$value, 3)
      } else {
        config$dimp$shim_trange_lower$value
      }
      range_badge_input(
        ns, "shim_trange_lower", i18n_r()$t("RT Lower"),
        value = val,
        step = 0.001,
        tooltip = i18n_r()$t("Retention Time Lower Limit — only points with time at or above this value are kept"),
        disabled = no_data,
        help = input_help(i18n_r()$t("Lower retention time bound for analysis. Points with time below this value are discarded. Leave empty to use the full chromatogram."), title = i18n_r()$t("RT Lower"))
      )
    })

    output$shim_trange_upper_ui <- renderUI({
      no_data <- is.null(current_shim_file())
      current <- isolate(input$shim_trange_upper)
      val <- if (!is.null(current)) {
        current
      } else if (!is.null(config$dimp$shim_trange_upper$value) &&
                 is.numeric(config$dimp$shim_trange_upper$value)) {
        round(config$dimp$shim_trange_upper$value, 3)
      } else {
        config$dimp$shim_trange_upper$value
      }
      range_badge_input(
        ns, "shim_trange_upper", i18n_r()$t("RT Upper"),
        value = val,
        step = 0.001,
        tooltip = i18n_r()$t("Retention Time Upper Limit — only points with time at or below this value are kept"),
        disabled = no_data,
        help = input_help(i18n_r()$t("Upper retention time bound for analysis. Points with time above this value are discarded. Leave empty to use the full chromatogram."), title = i18n_r()$t("RT Upper"))
      )
    })

    output$shimTimeColumn_ui <- renderUI({
      shim_select_ui(
        "shimTimeColumn",
        label = label_tooltip_help(
          i18n_r()$t("Time Column"),
          i18n_r()$t("Column containing retention time values"),
          i18n_r()$t("Select the column from the imported file that holds retention time values."),
          i18n_r()$t("Time Column")),
        choices_fun = shim_selected_cols
      )
    })

    output$shimIntensityColumn_ui <- renderUI({
      shim_select_ui(
        "shimIntensityColumn",
        label = label_tooltip_help(
          i18n_r()$t("Intensity Column"),
          i18n_r()$t("Column containing signal intensity values"),
          i18n_r()$t("Select the column that holds intensity (signal abundance) values."),
          i18n_r()$t("Intensity Column")),
        choices_fun = function(d) setdiff(shim_selected_cols(d), isolate(input$shimTimeColumn))
      )
    })

    # --- Shimadzu Advanced tab checkboxes ---
    output$showAnnotations_ui <- renderUI({
      current <- isolate(input$showAnnotations)
      val <- if (!is.null(current)) current else TRUE
      checkboxInput(
        ns("showAnnotations"),
        label = label_with_tooltip(
          i18n_r()$t("Show Peak Markers and Names"),
          i18n_r()$t("Toggle whether peak markers and names appear on the chromatogram plot.")),
        value = val
      )
    })

    output$simtable_ui <- renderUI({
      current <- isolate(input$simtable)
      val <- if (!is.null(current)) current else config$dimp$simtable$value
      checkboxInput(
        ns("simtable"),
        label = label_with_tooltip(
          i18n_r()$t("Extract Similarity Table (GC-MS only)"),
          i18n_r()$t("Check this box to extract the Similarity Table, relevant for GC-MS data. It provides information on compound identification based on spectral similarity.")),
        value = val
      )
    })

    output$ptable_ui <- renderUI({
      current <- isolate(input$ptable)
      val <- if (!is.null(current)) current else config$dimp$ptable$value
      checkboxInput(
        ns("ptable"),
        label = label_with_tooltip(
          i18n_r()$t("Extract Peak Table"),
          i18n_r()$t("Enable this option to extract the peak table from your Shimadzu file. The peak table contains details about detected peaks like retention time, area, and height.")),
        value = val
      )
    })

    output$pnames_ui <- renderUI({
      current <- isolate(input$pnames)
      val <- if (!is.null(current)) current else config$dimp$pnames$value
      checkboxInput(
        ns("pnames"),
        label = label_with_tooltip(
          i18n_r()$t("Retrieve Peak Names"),
          i18n_r()$t("Choose whether to retrieve and list the peak names stored in the file's peak table (GC and LC data).")),
        value = val
      )
    })

    output$pcas_ui <- renderUI({
      current <- isolate(input$pcas)
      val <- if (!is.null(current)) current else config$dimp$pcas$value
      checkboxInput(
        ns("pcas"),
        label = label_with_tooltip(
          i18n_r()$t("Retrieve CAS Numbers (GC-MS only)"),
          i18n_r()$t("Choose whether to retrieve CAS numbers for identified peaks. GC-MS only.")),
        value = val
      )
    })

    output$metadata_ui <- renderUI({
      current <- isolate(input$metadata)
      val <- if (!is.null(current)) current else config$dimp$metadata$value
      checkboxInput(
        ns("metadata"),
        label = label_with_tooltip(
          i18n_r()$t("Retrieve Metadata"),
          i18n_r()$t("Select this to retrieve additional experimental metadata embedded in your Shimadzu file, such as sample names, injection volume, or acquisition parameters.")),
        value = val
      )
    })

    output$fix_names_ui <- renderUI({
      current <- isolate(input$fix_names)
      val <- if (!is.null(current)) current else config$dimp$fix_names$value
      checkboxInput(
        ns("fix_names"),
        label = label_with_tooltip(
          i18n_r()$t("Fix Column Names"),
          i18n_r()$t("Activate this checkbox to make all column names syntactically correct for easier plotting and further processing outside of LCQC.")),
        value = val
      )
    })

    output$fil_cols_ui <- renderUI({
      current <- isolate(input$fil_cols)
      val <- if (!is.null(current)) current else config$dimp$fil_cols$value
      checkboxInput(
        ns("fil_cols"),
        label = label_with_tooltip(
          i18n_r()$t("Filter Columns"),
          i18n_r()$t("Removes all analytically unimportant columns from the input. Use with caution as the definition of 'unimportant' is subjective.")),
        value = val
      )
    })

    # --- Binary file options: PDA wavelengths and GC-MS ions ---
    # updateOn = "blur": the value is sent when the user presses Enter or
    # leaves the field, not on every keystroke. Partial entries ("2", "28"
    # on the way to "280") would otherwise each re-read the file and raise
    # out-of-range warnings.
    output$pda_wavelengths_ui <- renderUI({
      current <- isolate(input$pda_wavelengths)
      val <- if (!is.null(current)) current else (config$dimp$pda_wavelengths$value %||% "")
      textInput(
        ns("pda_wavelengths"),
        label = label_tooltip_help(
          i18n_r()$t("PDA Wavelengths (nm)"),
          i18n_r()$t("Wavelengths to extract from PDA (3D) data, e.g. 254, 280"),
          i18n_r()$t("For Shimadzu HPLC binary files (.lcd) containing photodiode-array (PDA) data, chromatograms are extracted at these wavelengths (comma-separated, 4 nm bandwidth). Leave empty to use the channels set up in the LabSolutions method. A 'Max Plot' chromatogram is always added."),
          i18n_r()$t("PDA Wavelengths (nm)")),
        value = val,
        placeholder = i18n_r()$t("Method channels"),
        updateOn = "blur"
      )
    })

    output$ms_mz_ui <- renderUI({
      current <- isolate(input$ms_mz)
      val <- if (!is.null(current)) current else (config$dimp$ms_mz$value %||% "")
      textInput(
        ns("ms_mz"),
        label = label_tooltip_help(
          i18n_r()$t("GC-MS Ions (m/z)"),
          i18n_r()$t("Ions for extracted-ion chromatograms, e.g. 93, 136"),
          i18n_r()$t("For Shimadzu GC-MS binary files (.qgd) and ANDI-MS (.cdf) files, an extracted-ion chromatogram (EIC, ±0.5 m/z) is built for each value (comma-separated), in addition to the Total Ion Current (TIC). Leave empty to read the TIC only."),
          i18n_r()$t("GC-MS Ions (m/z)")),
        value = val,
        placeholder = i18n_r()$t("TIC only"),
        updateOn = "blur"
      )
    })

    # Tell the user about entries that are not numbers (e.g. "250-260",
    # "abc"); they are left out of the wavelength / m/z list.
    num_list_labels <- c(pda_wavelengths = "PDA Wavelengths (nm)", ms_mz = "GC-MS Ions (m/z)")
    lapply(names(num_list_labels), function(id) {
      observeEvent(input[[id]], {
        bad <- invalid_num_tokens(input[[id]])
        if (length(bad)) {
          show_warning(session, paste0(i18n_r()$t(num_list_labels[[id]]), ": ",
                                       i18n_r()$t("Ignored invalid entries:"), " ",
                                       paste(bad, collapse = ", ")))
        }
      }, ignoreInit = TRUE)
    })

    # --- CSV panel: server-rendered inputs for dynamic i18n ---
    # Like the Shimadzu selects above, these re-render on a language switch
    # with the columns of the loaded file and the current selection (read
    # through isolate()); built with choices = NULL they came back empty and
    # nothing refilled them.
    # Default time and intensity columns of a CSV file with columns 'cols':
    # the first column named like a time ('Time', 'R_Time', 'Retention',
    # 'RT', ...) or else the first column, and the first other column named
    # like a signal ('Signal', 'Intensity', ...) or else the first other one.
    # 'time' gives the time column when it is already chosen.
    # With the data 'df', a column named like a signal must hold numbers, and
    # otherwise the first column of numbers that are not all the same (e.g.
    # not a constant step or flag column) is preferred.
    csv_default_cols <- function(cols, time = NULL, df = NULL) {
      if (!length(cols)) return(c(time = "", intensity = ""))
      if (is.null(time)) {
        t_hit <- grep("time|retention|^rt$", cols, ignore.case = TRUE)
        time <- if (length(t_hit)) cols[t_hit[1]] else cols[1]
      }
      others <- setdiff(cols, time)
      if (is.data.frame(df)) {
        num <- others[vapply(others, function(k) is.numeric(df[[k]]), logical(1))]
        varies <- num[vapply(num, function(k) length(unique(stats::na.omit(df[[k]]))) > 1, logical(1))]
        s_hit <- grep("signal|intens|absorb|abund|response|mau|\\bmv\\b|\\buv\\b|counts", num, ignore.case = TRUE, perl = TRUE)
        pick <- if (length(s_hit)) num[s_hit[1]] else if (length(varies)) varies[1] else if (length(num)) num[1] else NULL
        if (!is.null(pick)) return(c(time = time, intensity = pick))
      }
      s_hit <- grep("signal|intens", others, ignore.case = TRUE)
      c(time = time, intensity = if (length(s_hit)) others[s_hit[1]] else if (length(others)) others[1] else time)
    }

    # Unit suggested by the name of a time column ('Time (s)', 'RT_sec',
    # 'Time [min]', 'Zaman (sn)', Russian 'Vremya (s)' / '(min)', ...): "s",
    # "min", or NULL when the name gives none. The name is split into words
    # of letters, so 's' inside a word does not count.
    csv_time_unit_hint <- function(nm) {
      if (!is.character(nm) || length(nm) != 1 || is.na(nm) || !nzchar(nm)) return(NULL)
      words <- tolower(strsplit(enc2utf8(nm), "[^\\p{L}]+", perl = TRUE)[[1]])
      s_words <- c("s", "sec", "secs", "second", "seconds", "sn", "saniye",
                   "\u0441", "\u0441\u0435\u043a", "\u0441\u0435\u043a\u0443\u043d\u0434",
                   "\u0441\u0435\u043a\u0443\u043d\u0434\u044b", "\u0441\u0435\u043a\u0443\u043d\u0434\u0430")
      min_words <- c("min", "mins", "minute", "minutes", "dk", "dakika",
                     "\u043c\u0438\u043d", "\u043c\u0438\u043d\u0443\u0442",
                     "\u043c\u0438\u043d\u0443\u0442\u044b", "\u043c\u0438\u043d\u0443\u0442\u0430")
      if (any(words %in% s_words)) return("s")
      if (any(words %in% min_words)) return("min")
      NULL
    }

    # Time Unit for a newly loaded CSV file. When the name of its time
    # column gives the unit, Time Unit is set to it. When it gives none, a
    # Seconds that the app chose for an earlier file is set back to Minutes,
    # and a Seconds chosen by the user is kept with a warning (shown until
    # closed). Times that go
    # past 200 read as minutes (longer than any usual run) suggest seconds.
    # The same is done when another time column of the same file is chosen
    # (new_file = FALSE), except that a Time Unit the user set for this file
    # is kept: a column name that gives another unit is then only reported.
    # csv_unit_auto() holds the unit the app chose, until the user changes it;
    # csv_unit_hand() whether the user set Time Unit since the file was
    # loaded; csv_unit_col() the file and time column last checked.
    csv_unit_auto <- reactiveVal(NULL)
    csv_unit_hand <- reactiveVal(FALSE)
    csv_unit_col <- reactiveVal(NULL)
    csv_unit_prev <- NULL
    observeEvent(input$csvTimeUnit, {
      v <- input$csvTimeUnit
      if (!identical(v, isolate(csv_unit_auto()))) {
        csv_unit_auto(NULL)
        # (a change of the list, not its first value or a value the app set)
        if (!is.null(csv_unit_prev) && !identical(v, csv_unit_prev)) csv_unit_hand(TRUE)
      }
      csv_unit_prev <<- v
    }, ignoreInit = TRUE)
    csv_unit_new_file <- function(tcol, raw, new_file = TRUE) {
      csv_unit_col(paste(isolate(csv_cols_file()), tcol))
      hand <- !new_file && isTRUE(isolate(csv_unit_hand()))
      if (new_file) csv_unit_hand(FALSE)
      cur <- isolate(input$csvTimeUnit) %||% "min"
      hint <- csv_time_unit_hint(tcol)
      unit <- cur
      msg <- character(0)
      kept_s <- FALSE
      if (!is.null(hint)) {
        if (!identical(hint, cur) && hand) {
          # (shown until closed, as times read in the wrong unit are 60 times off)
          kept_s <- TRUE
          msg <- tr_sprintf(tr_now, if (identical(hint, "s"))
            "The time column '%s' appears to be in seconds, but Time Unit is Minutes, as you set it. If the times are in seconds, set Time Unit to Seconds."
            else "The time column '%s' appears to be in minutes, but Time Unit is Seconds, as you set it: the times are divided by 60. If they are in minutes, set Time Unit to Minutes.", tcol)
        } else if (!identical(hint, cur)) {
          unit <- hint
          msg <- tr_sprintf(tr_now, if (identical(hint, "s"))
            "The time column '%s' appears to be in seconds: Time Unit was set to Seconds, and the times are converted to minutes."
            else "The time column '%s' appears to be in minutes: Time Unit was set to Minutes.", tcol)
        }
      } else if (identical(cur, "s") && !hand) {
        if (identical(isolate(csv_unit_auto()), "s")) {
          unit <- "min"
          msg <- tr_sprintf(tr_now, "The name of the time column '%s' does not give its unit: Time Unit was set back to Minutes. If the times are in seconds, set Time Unit to Seconds.", tcol)
        } else {
          # (a warning that stays until closed: times in minutes divided by 60
          # would make the dead time, k and the flow results 60 times too small)
          kept_s <- TRUE
          msg <- tr_sprintf(tr_now, "Time Unit is Seconds: the times in the time column '%s' are divided by 60. If they are in minutes, set Time Unit to Minutes.", tcol)
        }
      }
      if (!identical(unit, cur)) {
        csv_unit_auto(unit)
        updateSelectInput(session, "csvTimeUnit", selected = unit)
      }
      tv <- if (is.data.frame(raw) && length(tcol) == 1 && isTRUE(tcol %in% names(raw)) && is.numeric(raw[[tcol]]))
        suppressWarnings(max(raw[[tcol]], na.rm = TRUE)) else NA_real_
      if (is.null(hint) && identical(unit, "min") && is.finite(tv) && tv > 200) {
        msg <- c(msg, tr_sprintf(tr_now, "The times in the time column '%s' go up to %s. LCQC works in minutes: if these times are in seconds, set Time Unit to Seconds.",
                                 tcol, format(signif(tv, 4), scientific = FALSE)))
      }
      if (length(msg)) showNotification(paste(msg, collapse = " "), type = if (kept_s) "warning" else "message",
                                        duration = if (kept_s) NULL else 10)
    }
    # Another time column chosen for the same file (not the column a new file
    # starts with, and not the same column again after a language switch)
    observeEvent(input$timeColumn, {
      v <- input$timeColumn
      fid <- isolate(csv_cols_file())
      if (is.null(v) || !nzchar(v) || is.null(fid) || identical(paste(fid, v), isolate(csv_unit_col()))) return()
      raw <- tryCatch(isolate(csv_raw()), error = function(e) NULL)
      if (is.data.frame(raw) && v %in% names(raw)) csv_unit_new_file(v, raw, new_file = FALSE)
    }, ignoreInit = TRUE)

    csv_select_ui <- function(id, label, last, default_pos) {
      d <- if (is.null(isolate(current_csv_file()))) NULL else tryCatch(isolate(csv_raw()), error = function(e) NULL)
      if (is.null(d) || !ncol(d)) {
        return(shinyjs::disabled(selectInput(
          ns(id), label = label,
          choices = setNames("", i18n_r()$t("Load a file first")), selected = "")))
      }
      cols <- names(d)
      cur <- isolate(input[[id]])
      prev <- isolate(last())
      sel <- if (length(cur) == 1 && isTRUE(cur %in% cols)) cur
             else if (length(prev) == 1 && isTRUE(prev %in% cols)) prev
             else csv_default_cols(cols, df = d)[[default_pos]]
      selectInput(ns(id), label = label, choices = cols, selected = sel)
    }

    output$timeColumn_ui <- renderUI({
      csv_select_ui(
        "timeColumn",
        label = label_tooltip_help(
          i18n_r()$t("Time Column"),
          i18n_r()$t("Column containing retention time values"),
          i18n_r()$t("Select the column from your CSV file that represents the time (or retention time) values for the chromatogram."),
          i18n_r()$t("Time Column")),
        last = last_time_col, default_pos = 1
      )
    })

    output$intensityColumn_ui <- renderUI({
      csv_select_ui(
        "intensityColumn",
        label = label_tooltip_help(
          i18n_r()$t("Intensity Column"),
          i18n_r()$t("Column containing signal intensity values"),
          i18n_r()$t("Choose the column from your CSV file that contains the intensity (or abundance) values corresponding to the chromatogram signal."),
          i18n_r()$t("Intensity Column")),
        last = last_intensity_col, default_pos = 2
      )
    })

    # Unit of the CSV time column. LCQC works in minutes (dead time, column
    # metrics): times in seconds are divided by 60 (csv_in_minutes()).
    output$csvTimeUnit_ui <- renderUI({
      current <- isolate(input$csvTimeUnit)
      sel <- if (!is.null(current)) current else (config$dimp$csvTimeUnit$selected %||% "min")
      selectInput(
        ns("csvTimeUnit"),
        label = label_tooltip_help(
          i18n_r()$t("Time Unit"),
          i18n_r()$t("Unit of the times in the time column"),
          i18n_r()$t("Unit of the times in the Time Column of your file. LCQC works in minutes: times in seconds are divided by 60 when the file is read. When the column name gives the unit (e.g. 'Time (s)' or 'Time [min]'), it is chosen for you when the file is loaded or another time column is chosen (a Time Unit you set yourself for the file is kept)."),
          i18n_r()$t("Time Unit")),
        choices = setNames(c("min", "s"), i18n_r()$t(c("Minutes", "Seconds"))),
        selected = sel
      )
    })

    output$csvHeader_ui <- renderUI({
      current <- isolate(input$csvHeader)
      val <- if (!is.null(current)) current else config$dimp$csvHeader$value
      checkboxInput(
        ns("csvHeader"),
        label = label_with_tooltip(
          i18n_r()$t("Header Row"),
          i18n_r()$t("Check this box if the first row of your CSV file contains column headers. This helps the application correctly identify your data.")),
        value = val
      )
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab1_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "csvFile_div", suspendWhenHidden = FALSE)
    outputOptions(output, "file1_div", suspendWhenHidden = FALSE)
    outputOptions(output, "csv_trange_lower_div", suspendWhenHidden = FALSE)
    outputOptions(output, "csv_trange_upper_div", suspendWhenHidden = FALSE)
    outputOptions(output, "dataSource_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "mode_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sep_select", suspendWhenHidden = FALSE)
    outputOptions(output, "decsep_select", suspendWhenHidden = FALSE)
    outputOptions(output, "csvSep_select", suspendWhenHidden = FALSE)
    outputOptions(output, "csvDecsep_select", suspendWhenHidden = FALSE)
    # Shimadzu panel inputs
    outputOptions(output, "chromatogramChoice_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "peakTableChoice_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "shim_trange_lower_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "shim_trange_upper_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "shimTimeColumn_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "shimIntensityColumn_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "showAnnotations_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "simtable_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "ptable_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pnames_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pcas_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "metadata_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "fix_names_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "fil_cols_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pda_wavelengths_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "ms_mz_ui", suspendWhenHidden = FALSE)
    # CSV panel inputs
    outputOptions(output, "timeColumn_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "intensityColumn_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "csvHeader_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "csvTimeUnit_ui", suspendWhenHidden = FALSE)

    # Empty-state gating: TRUE once a file is staged on EITHER
    # data-source path. We deliberately do NOT use
    # sync$infile$completed here: that flag is FALSE while a file that
    # could not be read is selected, and the tabs must still show it
    # (a long time ago it was flipped inside the chromatogram-plot
    # render, which made gating on it a chicken-and-egg deadlock).
    #
    # Using current_shim_file() / current_csv_file() (plain reactives
    # that depend on input$file1 / input$csvFile + the example-load
    # override) sidesteps the deadlock — these become non-NULL
    # as soon as the user picks a file, BEFORE the chromatogram
    # plot renders.
    output$tab1_ready <- reactive({
      !is.null(current_shim_file()) || !is.null(current_csv_file())
    })
    outputOptions(output, "tab1_ready", suspendWhenHidden = FALSE)

    # Retention-time windows (both data sources).
    # The window the user chose is kept on the server as c(lower, upper);
    # NA means that side is not limited (an empty box = from the start / to
    # the end). For each newly loaded file the app writes the file's full
    # range into the boxes it is allowed to fill ("pushed" values). Those
    # are not a user choice, so one file's range is never applied to the
    # next file; a limit the user typed or loaded from saved settings stays
    # in force for later files.
    # 'pushed' holds the values the app wrote into the boxes (NA for a side
    # it did not write); 'prev' is the window so far: a side the user set
    # stays set while its box still shows that value, even if the value
    # happens to equal the range of a file loaded later.
    user_rt_window <- function(lo, hi, pushed, prev = c(NA_real_, NA_real_)) {
      vals <- list(lo, hi)
      vapply(1:2, function(i) {
        v <- vals[[i]]
        if (!is.numeric(v) || length(v) != 1 || is.na(v)) return(NA_real_)
        if (!is.na(prev[i]) && abs(v - prev[i]) < 1e-6) return(prev[i])
        if (!is.na(pushed[i]) && abs(v - pushed[i]) < 1e-6) return(NA_real_)
        as.numeric(v)
      }, numeric(1))
    }
    # Fill the boxes the user has not set with the file's full range 'rng'.
    # If a limit the user set cuts this file, say so once per file: the file
    # is marked at its first valid read, so later re-reads of the same file
    # (other wavelengths, m/z, read options or separators) do not notify.
    push_rt_range <- function(rng, win, ids, path, notified) {
      if (any(is.na(rng))) return(invisible())
      if (is.na(win[1])) updateNumericInput(session, ids[1], value = rng[1])
      if (is.na(win[2])) updateNumericInput(session, ids[2], value = rng[2])
      if (!is.null(path) && !identical(path, notified())) {
        notified(path)
        if ((!is.na(win[1]) && win[1] > rng[1]) || (!is.na(win[2]) && win[2] < rng[2])) {
          showNotification(
            i18n_r()$t("Your RT Lower / RT Upper limits are applied to this file. Clear them to use the full chromatogram."),
            type = "message", duration = 8
          )
        }
      }
    }
    # Values the app writes into the boxes: the file's range on the sides
    # the user has not set (see push_rt_range())
    rt_push_values <- function(rng, win) ifelse(is.na(win), rng, NA_real_)
    # No file data (the file could not be read): empty the boxes that still
    # show the range the app filled in for an earlier file. Limits the user
    # set stay.
    clear_pushed_rt <- function(pushed, win, ids) {
      p <- isolate(pushed())
      for (i in 1:2) if (!is.na(p[i]) && is.na(win[i])) updateNumericInput(session, ids[i], value = NA)
      pushed(c(NA_real_, NA_real_))
    }

    # CSV File Logic
    # csv_raw(): the whole file. csv_data(): csv_raw() cut to the user's RT
    # window (csv_rt_user()), so the range auto-filled for one file never
    # cuts the next one.
    csv_raw <- reactive({
      # Read from current_csv_file (user upload OR example override)
      # rather than input$csvFile directly, so the Load Example button
      # works without requiring an actual file upload.
      inFile <- current_csv_file()
      req(inFile)
      read_data(inFile$datapath, input$csvHeader, input$csvSep, input$csvDecsep, session,
                name = inFile$name, tr = tr_now)
    })

    # High priority: a typed limit is recorded before the auto-fill of a file
    # or option change that arrives in the same message runs.
    csv_rt_user   <- reactiveVal(c(NA_real_, NA_real_))
    csv_rt_pushed <- reactiveVal(c(NA_real_, NA_real_))
    observeEvent(list(input$csv_trange_lower, input$csv_trange_upper), {
      csv_rt_user(user_rt_window(input$csv_trange_lower, input$csv_trange_upper, csv_rt_pushed(), csv_rt_user()))
    }, ignoreInit = TRUE, priority = 200)

    # The CSV data with the times of the time column in minutes: with Time
    # Unit 'Seconds' they are divided by 60 (dead time and column metrics
    # assume minutes). While the time column select is re-rendered (a
    # language switch empties it for a moment) the last column chosen is
    # used, so that the data passed on do not change.
    csv_in_minutes <- function(df) {
      if (!identical(input$csvTimeUnit, "s") || !is.data.frame(df)) return(df)
      tcol <- input$timeColumn
      if (is.null(tcol) || !nzchar(tcol)) tcol <- isolate(last_time_col())
      if (length(tcol) == 1 && isTRUE(tcol %in% names(df)) && is.numeric(df[[tcol]])) df[[tcol]] <- df[[tcol]] / 60
      df
    }

    csv_data <- reactive({
      inFile <- current_csv_file()
      req(inFile)

      # (The status bar is set by the observer next to the one that passes
      # the chromatogram on.)
      # Bounds stay in position, so one empty box gives a one-sided window
      win <- csv_rt_user()
      csv_trange <- c(if (is.na(win[1])) -Inf else win[1], if (is.na(win[2])) Inf else win[2])

      df <- csv_in_minutes(csv_raw())

      if (!is.null(df) && !all(is.na(win))) {
        time_col <- input$timeColumn
        # `time_col` is empty ("" / NULL) whenever no column is selected
        # yet OR transiently while timeColumn_ui re-renders. The
        # timeColumn_ui renderUI depends on i18n_r(), so EVERY language
        # switch rebuilds the selectInput with choices = NULL, which
        # momentarily clears input$timeColumn and re-runs this reactive.
        # We must NOT treat that empty transient as a missing column —
        # doing so fired the "Time range cannot be constrained" error on
        # every language change. Only constrain when a real column is
        # selected, and only surface the error when a genuinely non-empty
        # selection is absent from the data (which, since the choices are
        # always drawn from names(df), should effectively never happen).
        has_selection <- !is.null(time_col) && nzchar(time_col)
        if (has_selection && time_col %in% names(df)) {
          df <- df[df[[time_col]] >= csv_trange[1] & df[[time_col]] <= csv_trange[2], ]
        } else if (has_selection) {
          # isolate() the i18n lookup so this data reactive does not take
          # a reactive dependency on the language (belt-and-braces against
          # re-firing on language switches).
          show_error(session, isolate(i18n_r())$t("Time range cannot be constrainted since the corresponding column was not found in the data."))
        }
      }
      return(df)
    })

    # Remember the user's most recent NON-EMPTY column selections so they
    # can be restored after timeColumn_ui / intensityColumn_ui re-render.
    # Those renderUIs depend on i18n_r(), so a language switch rebuilds the
    # selectInputs with choices = NULL and momentarily clears the selection
    # BEFORE the populate observer below runs — meaning input$timeColumn is
    # already "" by then and cannot be read back. We capture the last good
    # value here (ignoring empty transients) and reapply it when
    # repopulating, instead of always defaulting to the first/second column.
    last_time_col <- reactiveVal(NULL)
    last_intensity_col <- reactiveVal(NULL)
    observeEvent(input$timeColumn, {
      v <- input$timeColumn
      if (!is.null(v) && nzchar(v)) last_time_col(v)
    })
    observeEvent(input$intensityColumn, {
      v <- input$intensityColumn
      if (!is.null(v) && nzchar(v)) last_intensity_col(v)
    })

    # File whose columns the Time / Intensity selects were last filled for.
    # A file is recognised by its name and contents: Shiny stores every upload
    # in a new folder, so the same file chosen again has a new path.
    csv_cols_file <- reactiveVal(NULL)
    csv_file_id <- reactive({
      f <- current_csv_file()
      if (is.null(f) || is.null(f$datapath)) return(NULL)
      paste(f$name, unname(tools::md5sum(f$datapath)))
    })
    observe({
      df <- csv_data()
      # Task 4: gate dependent inputs on whether a CSV file is loaded.
      # NB: csv_trange_lower/upper are NOT in this list — their disabled
      # state is baked into their renderUI blocks above so it persists
      # across re-renders. (shinyjs::disable() targeting an input that
      # doesn't currently exist in the DOM is a no-op, which made this
      # observer's previous attempt to disable them silently fail.)
      gated_csv_ids <- c("timeColumn", "intensityColumn")
      if (!is.null(df)) {
        cols <- names(df)
        # Keep the user's selections while the file is the same (e.g. after
        # a separator change or a language switch, or when the same file is
        # chosen again). A new file starts from its own columns, chosen by
        # name (csv_default_cols()): a choice made for another file could
        # swap time and signal. isolate() so this observer does not take a
        # reactive dependency on the tracked values.
        fp <- isolate(csv_file_id())
        same_file <- identical(fp, isolate(csv_cols_file()))
        csv_cols_file(fp)
        def <- csv_default_cols(cols, df = df)
        kept <- function(id, last) {
          if (!same_file) return(NULL)
          cur <- isolate(input[[id]])
          if (length(cur) == 1 && nzchar(cur) && cur %in% cols) cur else isolate(last())
        }
        prev_time <- kept("timeColumn", last_time_col)
        prev_int  <- kept("intensityColumn", last_intensity_col)
        sel_time <- if (length(prev_time) == 1 && prev_time %in% cols) prev_time else def[["time"]]
        sel_int  <- if (length(prev_int) == 1 && prev_int %in% setdiff(cols, sel_time)) prev_int
                    else if (identical(sel_time, def[["time"]])) def[["intensity"]]
                    else csv_default_cols(cols, time = sel_time, df = df)[["intensity"]]
        if (!same_file) {
          last_time_col(sel_time); last_intensity_col(sel_int)
          # Time Unit for the new file (from its time column; the user is
          # told when it changes or when Seconds is kept)
          csv_unit_new_file(sel_time, isolate(csv_raw()))
        }
        updateSelectInput(session, "timeColumn", choices = cols, selected = sel_time)
        updateSelectInput(session, "intensityColumn", choices = cols, selected = sel_int)
        for (id in gated_csv_ids) shinyjs::enable(id)
      } else {
        # No data: show "Load a file first" placeholder inside the select
        # widgets and disable everything in the dependent group.
        placeholder <- setNames("", i18n_r()$t("Load a file first"))
        updateSelectInput(session, "timeColumn", choices = placeholder, selected = "")
        updateSelectInput(session, "intensityColumn", choices = placeholder, selected = "")
        for (id in gated_csv_ids) shinyjs::disable(id)
      }
    })


    csv_chromatogram_data <- reactive({
      csv_data()
    })


    output$csvChromatogramPlot <- renderPlotly({
      chromatogram_data <- csv_chromatogram_data()


      time_col <- input$timeColumn
      intensity_col <- input$intensityColumn

      req(nrow(chromatogram_data) > 0 & all(c(time_col, intensity_col) %in% colnames(chromatogram_data)))
      # (a column of text is refused with a message where the data are passed on)
      req(is.numeric(chromatogram_data[[time_col]]), is.numeric(chromatogram_data[[intensity_col]]))


      if(!all(c(time_col,intensity_col) %in% colnames(chromatogram_data))) {
        show_error(session, "Selected time or intensity columns not found in the data.")
        return(NULL)
      }

      # (The data passed to the other tabs are set by the observer on
      # all_chromatogram_data() below, whether or not this plot is shown.)
      tryCatch(
        {
          p <- plot_ly(data = chromatogram_data, x = as.formula(paste0("~", time_col)), y = as.formula(paste0("~", intensity_col)), type = "scatter", mode = "lines") %>%
            layout(
              title = i18n_r()$t("Chromatogram"),
              xaxis = list(title = i18n_r()$t("Retention Time (min)")),
              yaxis = list(title = i18n_r()$t("Signal Intensity"))
            )
          return(p)
        },
        error = function(e) {
          show_error(session, paste(i18n_r()$t("Error creating plot:"), e$message))
          return(NULL)
        }
      )

    })

    # Mode detection: runs on either a real upload or an example load.
    # Watches current_shim_file() rather than input$file1 so the example
    # button gets the same auto-mode-selection behaviour.
    shim_detected_mode <- reactive({
      inFile <- current_shim_file()
      if (is.null(inFile) || is.null(inFile$datapath)) return(NULL)
      # "lc", "gcms", "fid", or NULL (not recognised: keep the current mode)
      detect_shimadzu_mode(inFile$datapath)
    })
    observeEvent(current_shim_file(),
                 {
                   inFile <- current_shim_file()
                   if (!is.null(inFile) && !is.null(inFile$datapath)) {
                     detected_mode <- shim_detected_mode()
                     if (!is.null(detected_mode)) {

                       # Use updateSelectInput with the namespaced input ID
                       updateSelectInput(session, "mode", selected = detected_mode)
                     }
                   }
                 },
                 ignoreInit = TRUE,
                 ignoreNULL = TRUE
    ) # ignoreInit = TRUE, prevents it from running on app start

    # Chromatogram Mode used to read a Shimadzu ASCII export. A new file is
    # read with the mode detected from it straight away; reading it with the
    # mode still selected and again when the browser returns the updated
    # select read it twice. A mode chosen for the file after that is used.
    # (Kept in a reactiveVal, which signals only real changes.)
    mode_set_for <- reactiveVal(NULL)  # file for which input$mode was last set
    observeEvent(input$mode, mode_set_for(current_shim_file()$datapath), ignoreInit = TRUE, priority = 160)
    shim_read_mode <- reactiveVal(NULL)
    observe({
      det <- shim_detected_mode()
      use_det <- !is.null(det) && !identical(mode_set_for(), current_shim_file()$datapath)
      shim_read_mode(if (use_det) det else input$mode)
    }, priority = 150)



    # Reactive override for the Shimadzu file uploader. Stays NULL
    # unless the "Load Example" button has been clicked. When set, it
    # contains a faked fileInput payload (list(name, datapath, ...))
    # pointing at the bundled example file. shim_data() consumes
    # current_shim_file() rather than input$file1 directly so the
    # example path goes through the same parsing pipeline as a real
    # upload.
    example_shim_file <- reactiveVal(NULL)

    # Effective Shimadzu file: whichever of the user upload and the example
    # was chosen last. A fileInput never returns to NULL, so letting the
    # upload always win made "Load Example" do nothing after any upload.
    # shim_src() records the newest source ("upload" or "example").
    shim_src <- reactiveVal("upload")
    observeEvent(input$file1, shim_src("upload"))
    # ("restored": the file of an analysis that was opened, utils/session_state.R)
    current_shim_file <- reactive({
      if (shim_src() %in% c("example", "restored")) example_shim_file() else input$file1
    })

    # Load Example button handler: copies the chosen bundled example
    # (Shimadzu .txt or .csv) into a session-tempfile (so the path lives
    # long enough for the downstream parser) and writes a fileInput-shaped
    # payload into example_shim_file / example_csv_file. Also flips Data
    # Source so the example actually displays.
    example_csv_file <- reactiveVal(NULL)

    # Effective CSV file: the upload or the example, whichever came last.
    csv_src <- reactiveVal("upload")
    observeEvent(input$csvFile, csv_src("upload"))
    current_csv_file <- reactive({
      if (csv_src() %in% c("example", "restored")) example_csv_file() else input$csvFile
    })

    # The files of a saved analysis (utils/session_state.R): saved with their
    # bytes; opening the analysis gives them to this tab as a new file each.
    lcqc_state_register("infile.files",
      get = function() isolate(list(shim = lcqc_file_entry(current_shim_file(), shim_src()),
                                    csv = lcqc_file_entry(current_csv_file(), csv_src()))),
      set = function(st) {
        if (!is.null(st$shim)) {
          example_shim_file(lcqc_file_staged(st$shim))
          shim_src(if (identical(st$shim$src, "example")) "example" else "restored")
        }
        if (!is.null(st$csv)) {
          example_csv_file(lcqc_file_staged(st$csv))
          csv_src(if (identical(st$csv$src, "example")) "example" else "restored")
        }
      })

    # Name shown in the status bar: the file name, marked when it is an example.
    status_file_name <- function(inFile, src) {
      if (identical(src, "example")) paste0(inFile$name, " (example)") else inFile$name
    }

    observeEvent(input$load_example, {
      selected_example <- input$example_select
      if (is.null(selected_example) || !nzchar(selected_example)) {
        showNotification(
          i18n_r()$t("Please select an example file."),
          type = "warning", duration = 3
        )
        return()
      }
      # (an example set file is "examples/<set>/<file>.cdf"; the others are in extdata)
      src <- if (startsWith(selected_example, "examples/")) system.file(selected_example, package = "lcqc") else
        system.file("extdata", selected_example, package = "lcqc")
      if (!nzchar(src) || !file.exists(src)) {
        showNotification(
          i18n_r()$t("Example file is not available in this installation."),
          type = "error", duration = 4
        )
        return()
      }

      # Determine file type based on extension (an ANDI .cdf file is an instrument file too)
      is_shimadzu <- grepl("\\.(txt|cdf)$", selected_example, ignore.case = TRUE)

      # Stage a copy in a tempfile (with the example's own extension)
      file_ext <- paste0(".", tolower(tools::file_ext(selected_example)))
      tmp <- tempfile(pattern = "lcqc_example_", fileext = file_ext)
      ok <- tryCatch({ file.copy(src, tmp, overwrite = TRUE); TRUE },
                     error = function(e) FALSE)
      if (!isTRUE(ok)) {
        showNotification(
          i18n_r()$t("Could not stage example file. See R console."),
          type = "error", duration = 4
        )
        return()
      }

      if (is_shimadzu) {
        # Load as Shimadzu TXT
        example_shim_file(list(
          name = basename(selected_example),
          size = file.info(src)$size,
          type = if (identical(file_ext, ".cdf")) "application/x-netcdf" else "text/plain",
          datapath = tmp
        ))
        shim_src("example")
        updateSelectInput(session, "dataSource", selected = "Shimadzu TXT")
      } else {
        # Load as CSV
        example_csv_file(list(
          name = selected_example,
          size = file.info(src)$size,
          type = "text/csv",
          datapath = tmp
        ))
        csv_src("example")
        updateSelectInput(session, "dataSource", selected = "CSV File")
      }
      # (The status bar follows the data source and its file; an example is
      # shown as '<name> (example)', see status_file_name().)
    })

    # Shimadzu TXT file logic
    #
    # Reading is split in two:
    #   shim_raw()  - the whole file, read with no retention-time limits. It
    #                 depends only on the file and the read options, never on
    #                 the RT Lower/Upper boxes, and gives the file's full time
    #                 range (RT box auto-fill and range badges).
    #   shim_data() - what the app works with: shim_raw() cut to the RT
    #                 window the user chose (rt_user() below).
    # Text and ANDI files are read by read_shim_file(). Its read options are
    # passed on unevaluated, so inputs a reader does not use do not trigger
    # re-reads (the m/z list, for example, is only used for ANDI-MS files).
    # Reader warnings already shown (ad_read_shim(seen = ...)): each is shown
    # once per file and wavelength / m/z list, not again after every re-read
    # of the file (e.g. when a read option is changed).
    reader_seen <- new.env(parent = emptyenv())
    read_shim_file <- function(inFile, trange, notify_warnings = TRUE) {
      ad_read_shim(
        seen = reader_seen,
        file = inFile$datapath,
        name = inFile$name,
        ptable = input$ptable,
        simtable = input$simtable,
        pnames = input$pnames,
        pcas = input$pcas,
        metadata = input$metadata,
        mode = shim_read_mode(),
        sep = input$sep,
        decsep = input$decsep,
        fix_names = input$fix_names,
        fil_cols = input$fil_cols,
        trange = trange,
        session = session,
        mz = ms_mz_v(),
        notify_warnings = notify_warnings,
        tr = tr_now
      )
    }

    # Shimadzu binary files (.lcd/.gcd/.qgd) are decoded ONCE per file and
    # kept in bin_cache (one file per session; see the binary-file cache in
    # utils/lcqc_adapter.R). Changing the PDA wavelengths re-extracts them
    # from the kept PDA matrix, new m/z values only add their extracted-ion
    # chromatograms, and the RT window is applied to the decoded data, so
    # none of these decodes the file again. Results are the same as a fresh
    # read_shim_bin() with the same settings.
    bin_cache <- bin_cache_new()
    shim_is_bin <- reactive({
      inFile <- current_shim_file()
      !is.null(inFile) && is_shim_binary(inFile$datapath)
    })

    # Parsed PDA wavelength / m/z lists. Kept in reactiveVals, which only
    # signal a change when the parsed list changes: an edit such as "93" ->
    # "93," or "254,280" -> "254, 280" does no work at all. (The text inputs
    # also send their value only on Enter or when the field loses focus.)
    # High priority, so the lists are current before the file is read.
    pda_wl  <- reactiveVal(NULL)
    ms_mz_v <- reactiveVal(NULL)
    observe(pda_wl(parse_num_list(input$pda_wavelengths)), priority = 100)
    observe(ms_mz_v(parse_num_list(input$ms_mz)), priority = 100)

    # Read a binary file with the read options 'opts' (the PDA matrix is kept
    # for later wavelength changes).
    bin_decode <- function(inFile, opts, wavelengths = NULL, mz = NULL) {
      ad_read_shim(
        file = inFile$datapath, name = inFile$name,
        ptable = opts$ptable, simtable = NULL, pnames = opts$pnames, pcas = NULL,
        metadata = opts$metadata, mode = NULL, sep = NULL, decsep = NULL,
        fix_names = opts$fix_names, fil_cols = NULL, trange = NA, session = session,
        wavelengths = wavelengths, mz = mz, pda = TRUE, tr = tr_now, seen = reader_seen
      )
    }

    # Decodes the current binary file when the file or a read option that
    # changes the decoded result changes (nothing else). The wavelength / m/z
    # lists in force are read without taking a dependency on them.
    bin_state <- reactive({
      inFile <- current_shim_file()
      if (is.null(inFile) || !shim_is_bin()) {
        if (!is.null(bin_cache$key)) bin_cache_clear(bin_cache)
        return(NULL)
      }
      opts <- list(ptable = input$ptable, pnames = input$pnames,
                   metadata = input$metadata, fix_names = input$fix_names)
      key <- bin_cache_key(inFile$datapath, opts)
      if (!identical(bin_cache$key, key)) {
        bin_cache_clear(bin_cache)  # free the previous file before decoding the next
        wl <- isolate(pda_wl())
        mz <- isolate(ms_mz_v())
        bin_cache_store(bin_cache, key, bin_decode(inFile, opts, wl, mz), wavelengths = wl, mz = mz)
      }
      bin_cache$stamp
    })

    shim_raw <- reactive({
      bin_state()  # decodes a new binary file; frees the cache for other files
      inFile <- current_shim_file()
      if (is.null(inFile)) return(NULL)
      if (!shim_is_bin()) return(read_shim_file(inFile, trange = NA))
      if (is.null(bin_cache$res)) return(NULL)  # the decode failed (error shown)
      opts <- bin_cache$key$opts
      # Only the list that applies to this kind of file is a dependency
      switch(bin_cache$kind %||% "other",
             pda = bin_pda_view(
               bin_cache, pda_wl(),
               decode = function(wl) bin_decode(inFile, opts, wavelengths = wl),
               extract = function(pda, wl) ad_extract_pda(pda, wl, opts$fix_names, session, tr = tr_now,
                                                          seen = reader_seen, seen_key = inFile$datapath)),
             gcms = bin_gcms_view(
               bin_cache, ms_mz_v(),
               decode = function(mz) bin_decode(inFile, opts, mz = mz)),
             bin_cache$res)
    })

    # Full retention-time range over all chromatograms of the file, widened
    # to 3 decimals (floor/ceiling) so that no edge point falls outside it.
    shim_full_range <- reactive({
      d <- shim_raw()
      if (is.null(d) || !is.list(d$chromatogram)) return(c(NA_real_, NA_real_))
      tv <- unlist(lapply(d$chromatogram, function(x) {
        if (!is.data.frame(x) || !nrow(x)) return(NULL)
        tc <- grep("time", colnames(x), ignore.case = TRUE)[1]
        suppressWarnings(as.numeric(x[[if (is.na(tc)) 1 else tc]]))
      }))
      tv <- tv[is.finite(tv)]
      if (!length(tv)) return(c(NA_real_, NA_real_))
      c(floor(min(tv) * 1000) / 1000, ceiling(max(tv) * 1000) / 1000)
    })

    # RT window chosen by the user (rules: see user_rt_window() above).
    # High priority: a typed limit is recorded before the auto-fill of a file
    # or option change that arrives in the same message runs.
    rt_user   <- reactiveVal(c(NA_real_, NA_real_))
    rt_pushed <- reactiveVal(c(NA_real_, NA_real_))
    observeEvent(list(input$shim_trange_lower, input$shim_trange_upper), {
      rt_user(user_rt_window(input$shim_trange_lower, input$shim_trange_upper, rt_pushed(), rt_user()))
    }, ignoreInit = TRUE, priority = 200)

    # A new file (or new read options): fill the RT boxes the user has not
    # set with the file's full range (see push_rt_range() above).
    # A file that could not be read clears the range auto-filled for the
    # previous file (see clear_pushed_rt()).
    rt_notified_file <- reactiveVal(NULL)
    observeEvent(shim_raw(), {
      rng <- shim_full_range()
      if (anyNA(rng)) {
        clear_pushed_rt(rt_pushed, rt_user(), c("shim_trange_lower", "shim_trange_upper"))
        return()
      }
      rt_pushed(rt_push_values(rng, rt_user()))
      push_rt_range(rng, rt_user(), c("shim_trange_lower", "shim_trange_upper"),
                    current_shim_file()$datapath, rt_notified_file)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Typed PDA wavelengths apply only to .lcd files with PDA (3D) data, and
    # m/z values only to .qgd and ANDI-MS (.cdf) files with mass spectra. When
    # the file loaded is not one of them, say (once per list) that the list is
    # not used, instead of ignoring it silently.
    list_notices <- character(0)
    observe({
      d <- shim_raw()
      lists <- list(wl = pda_wl(), mz = ms_mz_v())
      if (is.null(d) || !any(lengths(lists))) return()
      kind <- if (isolate(shim_is_bin())) {
        bin_cache$kind %||% "other"
      } else if (is.list(d$chromatogram) && identical(names(d$chromatogram)[1], "TIC") &&
                 identical(tryCatch(chrom_format(isolate(current_shim_file())$datapath), error = function(e) NA), "andi")) {
        "gcms"
      } else "other"
      texts <- c(wl = "The PDA wavelengths you entered are not used for this file: they apply only to Shimadzu .lcd files with PDA (3D) data.",
                 mz = "The m/z values you entered are not used for this file: they apply only to Shimadzu .qgd files and ANDI-MS (.cdf) files with mass spectra.")
      for (f in names(lists)) {
        key <- paste(f, paste(lists[[f]], collapse = ","))
        if (length(lists[[f]]) && kind != c(wl = "pda", mz = "gcms")[[f]] && !key %in% list_notices) {
          list_notices <<- c(list_notices, key)
          show_warning(session, tr_now(texts[[f]]))
        }
      }
    })

    # Share the user-set RT windows (NA = not set) with the settings export,
    # which saves auto-filled ranges as empty (see get_current_settings()).
    observe({
      sync$infile$rt_user <- rt_user()
      sync$infile$csv_rt_user <- csv_rt_user()
    })

    # (The completed flags of the other tabs are reset by the observer that
    # passes the chromatogram on, when that chromatogram changes.)
    shim_data <- reactive({
      raw <- shim_raw()
      if (is.null(raw)) {
        return(NULL)
      }

      # Bounds are kept in position: an empty RT Lower with RT Upper = 10
      # means 'up to 10 min' (readers treat a single value as a lower bound).
      win <- rt_user()
      lo <- if (is.na(win[1])) -Inf else win[1]
      hi <- if (is.na(win[2])) Inf else win[2]
      full <- shim_full_range()
      if (all(is.na(win)) || (!anyNA(full) && lo <= full[1] && hi >= full[2])) {
        return(raw)  # nothing to cut
      }
      # Binary files: the window is applied to the decoded data, exactly as
      # read_shim_bin(trange = ...) applies it (no new decode).
      if (shim_is_bin()) {
        return(bin_apply_trange(raw, c(lo, hi), pnames = isTRUE(bin_cache$key$opts$pnames)))
      }
      # Text/ANDI files: the reader applies the window (chromatograms and peak
      # tables, with the same conventions as read_shim()). Its warnings were
      # already shown for shim_raw().
      read_shim_file(current_shim_file(), trange = c(lo, hi), notify_warnings = FALSE)
    })

    # Chromatogram chosen in the Choose Chromatogram dropdown, kept on the
    # server: it is set by the observer that fills the dropdown (below) and
    # by the user's choices. The chromatogram passed to the other tabs follows
    # it, so it never depends on a value still on its way to or from the
    # browser (e.g. the previous file's choice before the dropdown is
    # updated). shim_sel_file() is the file the dropdown choices belong to.
    shim_chrom_sel <- reactiveVal(NULL)
    shim_sel_file  <- reactiveVal(NULL)
    # The peak table follows the chromatogram (shim_ptable_for() below),
    # except where the user picked a table for a chromatogram of this file:
    # 'picks' holds those (chromatogram name -> table), 'app_sel' the table
    # the app selected last (its echo from the browser is not a pick).
    pt_state <- new.env(parent = emptyenv())
    pt_state$picks <- list()
    pt_state$app_sel <- NULL
    # Higher priority than the peak-table observer below, so a table chosen
    # in the same message as the chromatogram is taken for that chromatogram.
    observeEvent(input$chromatogramChoice, {
      v <- input$chromatogramChoice
      d <- shim_data()
      if (!(length(v) == 1 && !is.null(d) && is.list(d$chromatogram) && v %in% names(d$chromatogram))) return()
      old <- shim_chrom_sel()
      if (identical(v, old)) return()
      shim_chrom_sel(v)
      ptn <- if (is.list(d$ptable)) names(d$ptable) else NULL
      if (!length(ptn)) return()
      cur_pt <- input$peakTableChoice
      old_pick <- if (length(old) == 1) pt_state$picks[[old]] else NULL
      if (shim_pt_valid(cur_pt, ptn) && !identical(cur_pt, pt_state$app_sel) && !identical(cur_pt, old_pick)) {
        pt_state$picks[[v]] <- cur_pt  # chosen together with this chromatogram
        return()
      }
      pick <- pt_state$picks[[v]]
      pt <- if (shim_pt_valid(pick, ptn)) pick else shim_ptable_for(v, ptn)
      pt_state$app_sel <- pt
      if (!identical(pt, cur_pt)) updateSelectInput(session, "peakTableChoice", selected = pt)
    }, ignoreInit = TRUE, priority = 1)
    # (A pick of 'no peak table' is kept too: the user may switch the
    # markers off for a chromatogram that has a table.)
    observeEvent(input$peakTableChoice, {
      v <- input$peakTableChoice
      d <- shim_data()
      ch <- shim_chrom_sel()
      if (length(ch) == 1 && !identical(v, pt_state$app_sel) && !is.null(d) && is.list(d$ptable) &&
          shim_pt_valid(v, names(d$ptable))) {
        pt_state$picks[[ch]] <- v
      }
    }, ignoreInit = TRUE)

    # Peak table of chromatogram 'chrom' among the table names 'ptn': by
    # detector name ("Detector A Channel 1" -> "Peak Table(Detector A
    # Channel 1)", "Chromatogram (Ch2)" -> "Peak Table(Ch2)", "Detector
    # A-Ch1" -> "Peak Table(Detector A)"), wavelength ("254" or "254
    # (PDA-Ch1)" -> "Peak Table(PDA-Ch1): 254 nm", possibly with a
    # processing note) or m/z ("93.00" -> "MC Peak Table: 93.00 m/z"); the
    # only chromatogram of a GC-FID file ("Chromatogram") gets its channel's
    # table ("Peak Table(Ch1)"), a GC-MS TIC the 'MC Peak Table' and the
    # chromatogram of an ANDI file its 'Peak Table'.
    # A chromatogram without a table of its own (the Max Plot, a typed PDA
    # wavelength, an m/z without a table, a channel whose table was not
    # exported) gets shim_no_ptable: no table and no peak markers, unless
    # the user picks a table for it.
    shim_no_ptable <- "(none)"
    shim_ptable_for <- function(chrom, ptn) {
      if (!length(ptn)) return(NULL)
      if (length(chrom) != 1 || is.na(chrom) || !nzchar(chrom)) return(ptn[1])
      hit <- ptn[ptn == paste0("Peak Table(", chrom, ")")]
      if (length(hit)) return(hit[1])
      # '<name> (<label>)', e.g. the second channel of a GC-FID export
      lab <- sub("^.* \\(([^()]+)\\)$", "\\1", chrom)
      if (!identical(lab, chrom)) {
        hit <- ptn[ptn == paste0("Peak Table(", lab, ")")]
        if (length(hit)) return(hit[1])
      }
      m <- regmatches(chrom, regexec("^([0-9]+(\\.[0-9]+)?)( \\((.+)\\))?$", chrom))[[1]]
      if (length(m)) {
        # ': 254 nm' at the end or followed by a note (' (processed: ...)',
        # ', 1st derivative x1')
        wl_at <- paste0(": ", m[2], " nm")
        wl_tabs <- ptn[endsWith(ptn, wl_at) | grepl(paste0(wl_at, " ("), ptn, fixed = TRUE) |
                         grepl(paste0(wl_at, ","), ptn, fixed = TRUE)]
        det <- m[5]
        if (nzchar(det)) {
          own <- wl_tabs[startsWith(wl_tabs, paste0("Peak Table(", det, ")")) |
                           startsWith(wl_tabs, paste0("Peak Table(", sub("-Ch[0-9]+$", "", det), ")"))]
          if (length(own)) return(own[1])
        }
        if (length(wl_tabs)) return(wl_tabs[1])
        # an extracted-ion chromatogram of a GC-MS file
        mz_tabs <- ptn[endsWith(ptn, paste0(": ", m[2], " m/z"))]
        if (length(mz_tabs)) return(mz_tabs[1])
      }
      # A channel of a detector without a wavelength ("Detector A-Ch1")
      det <- sub("-Ch[0-9]+$", "", chrom)
      if (!identical(det, chrom)) {
        hit <- ptn[ptn == paste0("Peak Table(", det, ")")]
        if (length(hit)) return(hit[1])
      }
      # The only chromatogram of a GC-FID file
      if (identical(chrom, "Chromatogram")) {
        hit <- ptn[grepl("^Peak Table\\(Ch[0-9]+\\)$", ptn)]
        if (length(hit)) return(hit[1])
      }
      # The TIC of a GC-MS file
      if (identical(chrom, "TIC")) {
        hit <- ptn[ptn %in% c("MC Peak Table", "MC Peak Table: TIC m/z")]
        if (length(hit)) return(hit[1])
      }
      # ANDI files hold one chromatogram and its table
      if (identical(ptn, "Peak Table") && !identical(chrom, "Max Plot")) return(ptn)
      shim_no_ptable
    }

    # Choices of the Choose Peak Table dropdown for the table names 'ptn':
    # 'no peak table' and the tables. The values are the table names; the
    # notes the readers add to some names are shown translated
    # (tr_ptable_label()). 'tr' translates.
    shim_ptable_choices <- function(ptn, tr) {
      c(setNames(shim_no_ptable, tr("No peak table")), setNames(ptn, tr_ptable_label(ptn, tr)))
    }
    # A table the user can pick: one of the tables, or no table
    shim_pt_valid <- function(v, ptn) length(v) == 1 && !is.na(v) && v %in% c(shim_no_ptable, ptn)

    # Placeholder of the peak-table dropdown when the data have no table
    shim_no_ptable_text <- function() {
      i18n_r()$t(if (isFALSE(isolate(input$ptable))) "Peak tables not retrieved (Extract Peak Table is off)" else "No peak table in this file")
    }

    # Same selection-preservation tracking as the CSV panel: shimTimeColumn
    # / shimIntensityColumn live in renderUIs that depend on i18n_r(), so a
    # language switch clears them before the populate observer runs. Track
    # the last non-empty selections and restore them below.
    last_shim_time_col <- reactiveVal(NULL)
    last_shim_intensity_col <- reactiveVal(NULL)
    observeEvent(input$shimTimeColumn, {
      v <- input$shimTimeColumn
      if (!is.null(v) && nzchar(v)) last_shim_time_col(v)
    })
    observeEvent(input$shimIntensityColumn, {
      v <- input$shimIntensityColumn
      if (!is.null(v) && nzchar(v)) last_shim_intensity_col(v)
    })

    observe({
      data <- shim_data()
      chromatogram_name <- shim_chrom_sel()

      if (!is.null(data) && !is.null(data$chromatogram) && !is.null(chromatogram_name) && chromatogram_name %in% names(data$chromatogram)) {
        selected_chromatogram <- data$chromatogram[[chromatogram_name]]
        all_chromatogram_names <- names(selected_chromatogram)

        # Effective time column for excluding it from the intensity choices:
        # the live selection when present (keeps the dependency so a user
        # change re-runs this and refreshes the intensity options), else the
        # last good value (covers the language-switch transient where the
        # input was cleared by the renderUI rebuild), else the first column
        # whose name contains "time". A selection is only kept if it is a
        # column of this chromatogram: GC-MS files name the time column
        # 'Ret_Time', LC/GC-FID files 'R_Time', and a stale name cannot be
        # shown by the browser select (it goes blank but the server keeps it).
        cur_time_in <- input$shimTimeColumn
        prev_time   <- isolate(last_shim_time_col())
        time_guess  <- grep("time", all_chromatogram_names, ignore.case = TRUE, value = TRUE)[1]
        eff_time <- if (length(cur_time_in) == 1 && cur_time_in %in% all_chromatogram_names) {
          cur_time_in
        } else if (length(prev_time) == 1 && prev_time %in% all_chromatogram_names) {
          prev_time
        } else if (!is.na(time_guess)) {
          time_guess
        } else if (length(all_chromatogram_names) >= 1) {
          all_chromatogram_names[1]
        } else ""

        available_intensity_columns <- setdiff(all_chromatogram_names, eff_time)

        prev_int  <- isolate(last_shim_intensity_col())
        int_guess <- grep("intensity", available_intensity_columns, ignore.case = TRUE, value = TRUE)[1]
        sel_int <- if (length(prev_int) == 1 && prev_int %in% available_intensity_columns) {
          prev_int
        } else if (!is.na(int_guess)) {
          int_guess
        } else if (length(available_intensity_columns) >= 1) {
          available_intensity_columns[1]
        } else ""

        updateSelectInput(session, "shimTimeColumn", choices = all_chromatogram_names, selected = eff_time)
        updateSelectInput(session, "shimIntensityColumn", choices = available_intensity_columns, selected = sel_int)
      } else {
        # Task 4: show "Load a file first" placeholder (the broader observe
        # block below also disables these widgets, but we set the visible
        # text here so the placeholder is in sync.)
        placeholder <- setNames("", i18n_r()$t("Load a file first"))
        updateSelectInput(session, "shimTimeColumn", choices = placeholder, selected = "")
        updateSelectInput(session, "shimIntensityColumn", choices = placeholder, selected = "")
      }
    })


    observe({
      data <- shim_data()
      # Task 4: gate dependent Shimadzu inputs on whether a file is loaded.
      gated_shim_ids <- c("chromatogramChoice", "peakTableChoice",
                          "shim_trange_lower", "shim_trange_upper",
                          "shimTimeColumn", "shimIntensityColumn")
      if (!is.null(data)) {
        # Keep the user's chromatogram / peak table while the file is the
        # same and the new data still contain it (e.g. after an RT-window,
        # wavelength or read-option edit). A new file opens on its first
        # chromatogram with that chromatogram's own peak table.
        fp <- isolate(current_shim_file())$datapath
        same_file <- identical(fp, isolate(shim_sel_file()))
        shim_sel_file(fp)
        if (!same_file) pt_state$picks <- list()
        keep_sel <- function(cur, choices) {
          same_file && length(cur) == 1 && !is.na(cur) && cur %in% choices
        }
        chromatogram_names <- if (is.list(data$chromatogram)) names(data$chromatogram) else character(0)
        cur <- isolate(shim_chrom_sel())
        sel <- if (keep_sel(cur, chromatogram_names)) cur else if (length(chromatogram_names)) chromatogram_names[1] else NULL
        shim_chrom_sel(sel)
        updateSelectInput(session, "chromatogramChoice", choices = chromatogram_names, selected = sel)

        # A file without peak tables (e.g. a .qgd) must not keep the previous
        # file's table names in the list. The table is the one the user
        # picked for this chromatogram, else the chromatogram's own table
        # (or none, see shim_ptable_for()).
        peak_table_names <- if (is.list(data$ptable)) names(data$ptable) else NULL
        if (length(peak_table_names)) {
          pick <- if (length(sel) == 1) pt_state$picks[[sel]] else NULL
          pt <- if (shim_pt_valid(pick, peak_table_names)) pick else shim_ptable_for(sel, peak_table_names)
          pt_state$app_sel <- pt
          updateSelectInput(session, "peakTableChoice", choices = shim_ptable_choices(peak_table_names, tr_now), selected = pt)
        } else {
          pt_state$app_sel <- ""
          updateSelectInput(session, "peakTableChoice",
                            choices = setNames("", shim_no_ptable_text()), selected = "")
        }
        for (id in gated_shim_ids) shinyjs::enable(id)
      } else {
        # Show "Load a file first" placeholder inside the dropdowns and
        # disable the entire dependent input group.
        shim_sel_file(NULL)
        shim_chrom_sel(NULL)
        placeholder <- setNames("", i18n_r()$t("Load a file first"))
        updateSelectInput(session, "chromatogramChoice", choices = placeholder, selected = "")
        updateSelectInput(session, "peakTableChoice",   choices = placeholder, selected = "")
        for (id in gated_shim_ids) shinyjs::disable(id)
      }
    }, priority = 10)

    # (The RT boxes are filled from the whole file by the observeEvent on
    # shim_raw() above, not from the already-cut selected chromatogram.)

    selected_chromatogram_data <- reactive({
      data <- shim_data()
      chromatogram_name <- shim_chrom_sel()

      if (is.null(data) || is.null(chromatogram_name) || !is.list(data$chromatogram) ||
          !chromatogram_name %in% names(data$chromatogram)) {
        return(NULL)
      }

      data$chromatogram[[chromatogram_name]]
    })

    # -----------------------------------------------------------------
    # RT range reactives + range-check registrations.
    #
    # Both the Shimadzu and CSV data source paths now have range badges
    # on their RT Lower / RT Upper inputs. The badge bounds are
    # reactive on the loaded file's full time range (before any RT
    # window is applied) — NA before anything is loaded (badge shows
    # "?–?"), updating to the file's min/max RT once data is in.
    # -----------------------------------------------------------------

    # Time bounds for the Shimadzu-side inputs: the full time range of the
    # loaded file (shim_full_range(), from the untrimmed read, lower bound
    # floored and upper bound ceiled to 3 decimals), so the badges show the
    # range the user can choose from, not the range already cut away by the
    # current RT window. These are also the values auto-filled into the boxes.
    shim_time_bounds <- reactive({
      shim_full_range()
    })

    # Time bounds for the CSV-side inputs (uses the user-selected
    # timeColumn). Wrapped in reactive() rather than computed inline
    # so each register_range_check call gets a stable zero-arg accessor.
    # Same rounding logic as shim_time_bounds: floor lower, ceil upper.
    # Taken from the whole file (csv_raw()), not the part already cut by
    # the current RT window.
    csv_time_bounds <- reactive({
      d <- csv_in_minutes(csv_raw())
      tcol <- input$timeColumn
      if (is.null(d) || nrow(d) == 0 || is.null(tcol) ||
          !nzchar(tcol) || !(tcol %in% colnames(d))) {
        return(c(NA_real_, NA_real_))
      }
      tvec <- suppressWarnings(as.numeric(d[[tcol]]))
      tvec <- tvec[is.finite(tvec)]
      if (length(tvec) == 0) return(c(NA_real_, NA_real_))
      rng <- range(tvec)
      # Floor the lower bound, ceil the upper bound (to 3 decimals)
      c(floor(rng[1] * 1000) / 1000, ceiling(rng[2] * 1000) / 1000)
    })

    # Per-bound accessors (zero-arg) so register_range_check can refresh
    # the badge whenever the underlying chromatogram changes.
    shim_lo <- function() shim_time_bounds()[1]
    shim_hi <- function() shim_time_bounds()[2]
    csv_lo  <- function() csv_time_bounds()[1]
    csv_hi  <- function() csv_time_bounds()[2]

    # Shimadzu RT range checks (badge shows "<max min" format).
    # allow_na = TRUE so the field can sit empty (== full-range, no trimming).
    register_range_check(
      input, output, session,
      input_id = "shim_trange_lower",
      min_val = shim_lo, max_val = shim_hi,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("RT Lower"),
      allow_na = TRUE,
      badge_format = "upper_only",
      badge_unit = "min"
    )
    register_range_check(
      input, output, session,
      input_id = "shim_trange_upper",
      min_val = shim_lo, max_val = shim_hi,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("RT Upper"),
      allow_na = TRUE,
      badge_format = "upper_only",
      badge_unit = "min"
    )

    # CSV RT range checks (badge shows "<max min" format).
    register_range_check(
      input, output, session,
      input_id = "csv_trange_lower",
      min_val = csv_lo, max_val = csv_hi,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("RT Lower"),
      allow_na = TRUE,
      badge_format = "upper_only",
      badge_unit = "min"
    )
    register_range_check(
      input, output, session,
      input_id = "csv_trange_upper",
      min_val = csv_lo, max_val = csv_hi,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("RT Upper"),
      allow_na = TRUE,
      badge_format = "upper_only",
      badge_unit = "min"
    )

    # Auto-populate the CSV RT inputs with the loaded file's full time
    # range, mirroring the Shimadzu auto-fill (observeEvent on shim_raw()).
    # Only the sides the user has not set are filled — once they put a
    # number in, we respect their choice (see user_rt_window()).
    csv_rt_notified_file <- reactiveVal(NULL)
    observeEvent(csv_time_bounds(), {
      rng <- csv_time_bounds()
      # No readable data for the current file: empty the auto-filled boxes
      if (anyNA(rng) && is.null(tryCatch(csv_raw(), error = function(e) NULL))) {
        clear_pushed_rt(csv_rt_pushed, csv_rt_user(), c("csv_trange_lower", "csv_trange_upper"))
        return()
      }
      csv_rt_pushed(rt_push_values(rng, csv_rt_user()))
      push_rt_range(rng, csv_rt_user(), c("csv_trange_lower", "csv_trange_upper"),
                    current_csv_file()$datapath, csv_rt_notified_file)
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # The chromatogram tab 1 shows for the data source in use: the chosen
    # chromatogram cut to the RT window, with the chosen time and intensity
    # columns first (the other tabs use the first two columns). NULL when
    # there is no data (no file, or the file could not be read).
    all_chromatogram_data <- reactive({
      data_source <- input$dataSource %||% config$dimp$dataSource$selected

      if (identical(data_source, "Shimadzu TXT")) {
        d <- selected_chromatogram_data()
        cols <- c(input$shimTimeColumn, input$shimIntensityColumn)
      } else if (identical(data_source, "CSV File")) {
        if (is.null(current_csv_file())) return(NULL)
        d <- csv_chromatogram_data()
        cols <- c(input$timeColumn, input$intensityColumn)
        # A column of text (e.g. sample names or flags) cannot be the time or
        # the signal: nothing is passed on (the later tabs stay locked), and
        # the user is told
        if (is.data.frame(d)) {
          txt <- cols[nzchar(cols) & cols %in% names(d)]
          txt <- txt[!vapply(txt, function(k) is.numeric(d[[k]]), logical(1))]
          if (length(txt)) {
            show_error(session, tr_sprintf(tr_now, "The column '%s' does not hold numbers, so it cannot be the time or the intensity. Choose another Time Column or Intensity Column.", txt[1]))
            return(NULL)
          }
        }
      } else {
        return(NULL)
      }
      if (!is.data.frame(d) || !nrow(d) || ncol(d) < 2) return(NULL)
      # Selections that do not (yet) fit these data keep the column order
      if (length(cols) == 2 && all(cols %in% names(d)) && cols[1] != cols[2] && !identical(cols, names(d)[1:2])) {
        d <- d[, c(cols, setdiff(names(d), cols)), drop = FALSE]
      }
      d
    })

    # Results of the later steps, cleared when the chromatogram passed on
    # changes: list(step = list(field = value)). The Integration, Deconvolution,
    # Peak Symmetry and Performance Metrics tabs also clear their own results
    # when the peak detection result goes (sync$peak_detection$outputs NULL).
    # Column-specific metrics and viscosity do not depend on the chromatogram
    # and are kept by the Performance Metrics tab.
    later_step_results <- list(
      baseline       = list(completed = FALSE, corrected_data = NULL),
      smoothing      = list(completed = FALSE, smoothed_data = NULL),
      peak_detection = list(completed = FALSE, outputs = NULL),
      integration    = list(completed = FALSE, outputs = NULL),
      deconvolution  = list(completed = FALSE, outputs = NULL),
      symmetry       = list(completed = FALSE, outputs = NULL),
      metrics        = list(completed = FALSE, tplate_outputs = NULL, res_outputs = NULL,
                            retf_outputs = NULL, sepf_outputs = NULL,
                            # (p/v too: no stale result survives a new chromatogram, inventory A1)
                            pv_outputs = NULL)
    )
    reset_later_steps <- function() {
      for (step in names(later_step_results)) {
        rv <- sync[[step]]
        if (!shiny::is.reactivevalues(rv)) next  # a step this app does not have
        vals <- later_step_results[[step]]
        for (f in names(vals)) rv[[f]] <- vals[[f]]
      }
    }

    # Pass the chromatogram on to the other tabs. This observer (not the
    # plot, which is not redrawn while hidden) keeps sync$infile in step with
    # the data source, chromatogram, RT window and columns. When the
    # chromatogram changes, the results of the later steps no longer apply:
    # they are cleared and their steps marked as not done, so the later tabs
    # (and the report) never show or reuse another chromatogram's results.
    # The settings of the steps (e.g. the smoothing parameters) are kept.
    # Data identical to what was passed on before (a re-render, a re-read of
    # the same file) change nothing.
    observe({
      d <- all_chromatogram_data()
      if (!identical(d, isolate(sync$infile$chromatogram))) {
        sync$infile$chromatogram <- d
        isolate(reset_later_steps())
      }
      sync$infile$completed <- !is.null(d)
    })

    # Status bar: the file of the data source in use ('-' when that source
    # has no file), also after a switch of the data source.
    observe({
      csv <- identical(input$dataSource %||% config$dimp$dataSource$selected, "CSV File")
      f <- if (csv) current_csv_file() else current_shim_file()
      sync$status_bar$file_name <- if (is.null(f) || is.null(f$name)) "-" else status_file_name(f, if (csv) csv_src() else shim_src())
    })

    # The file in use and what it says about itself, for the database link
    # (design/phase2_database_spec.md 4.3): sync$infile$file_id identifies the
    # chromatogram file (name and MD5: the same file chosen again keeps it) and
    # sync$infile$metadata holds its Sample Name, Sample ID, acquisition time
    # and instrument name when the reader gives them (the metadata option of
    # this tab). The metadata are set before the id, so a new id always comes
    # with its own metadata. Nothing else uses them.
    file_md5 <- reactive({
      csv <- identical(input$dataSource %||% config$dimp$dataSource$selected, "CSV File")
      f <- if (csv) current_csv_file() else current_shim_file()
      if (is.null(f) || is.null(f$datapath) || !file.exists(f$datapath)) return(NULL)
      list(name = as.character(f$name), md5 = unname(tools::md5sum(f$datapath)), csv = csv)
    })
    observe({
      fm <- file_md5()
      id <- if (is.null(fm)) NULL else paste(fm$name, fm$md5)
      md <- NULL
      if (!is.null(fm)) {
        raw_md <- if (!fm$csv) tryCatch(shim_data()$metadata, error = function(e) NULL)
        g <- function(...) {
          for (k in c(...)) {
            v <- raw_md[[k]]
            if (!is.null(v) && length(v) && !is.na(v[1]) && nzchar(trimws(as.character(v[1])))) return(trimws(as.character(v[1])))
          }
          NA_character_
        }
        ext <- tolower(tools::file_ext(fm$name))
        src <- switch(ext, txt = "ascii", lcd = "lcd", gcd = "lcd", qgd = "qgd", cdf = "cdf", csv = "csv", NA_character_)
        app <- g("Application Name")
        if (ext %in% c("lcd", "gcd") && !is.na(app) && grepl("LCsolution", app, ignore.case = TRUE)) src <- "qgd"
        md <- list(file_name = fm$name, sample_name = g("Sample Name"), sample_id = g("Sample ID"),
                   acquired_raw = g("Acquired"), acquired_source = src,
                   instrument_name = g("Instrument Name", "System Name", "Instrument"),
                   signal_unit = g("Intensity Units", "Detector Unit"))
      }
      if (!identical(md, isolate(sync$infile$metadata))) sync$infile$metadata <- md
      if (!identical(id, isolate(sync$infile$file_id))) sync$infile$file_id <- id
    })

    # An RT window that leaves no data point of the file (RT Lower above RT
    # Upper, outside the file, or between two data points): nothing is
    # passed on and the later tabs are locked. Say why, once for each file
    # and window. Debounced, so a value still being typed (Upper '2' on the
    # way to '20') gives no notice.
    rt_window_empty <- debounce(reactive({
      csv <- identical(input$dataSource %||% config$dimp$dataSource$selected, "CSV File")
      win <- if (csv) csv_rt_user() else rt_user()
      if (all(is.na(win))) return(NULL)
      f <- if (csv) current_csv_file() else current_shim_file()
      if (is.null(f)) return(NULL)
      if (csv) {
        full <- tryCatch(csv_raw(), error = function(e) NULL)
        cut <- tryCatch(csv_data(), error = function(e) NULL)
      } else {
        raw <- shim_raw()
        chs <- if (is.list(raw) && is.list(raw$chromatogram)) raw$chromatogram else list()
        sel <- shim_chrom_sel()
        full <- if (length(sel) == 1 && sel %in% names(chs)) chs[[sel]] else Find(is.data.frame, chs)
        cut <- selected_chromatogram_data()
      }
      # A file that could not be read has its own message
      if (!is.data.frame(full) || !nrow(full) || (is.data.frame(cut) && nrow(cut) > 0)) return(NULL)
      paste(if (csv) "csv" else "shim", f$datapath, paste(win, collapse = ","), sep = "|")
    }), 1000)
    rt_empty_shown <- NULL
    observe({
      key <- rt_window_empty()
      if (!is.null(key) && !identical(key, rt_empty_shown)) {
        showNotification(tr_now("No data points lie between RT Lower and RT Upper, so the later tabs are not available. Change or clear RT Lower / RT Upper."),
                         type = "warning", duration = 10)
      }
      rt_empty_shown <<- key
    })

    #Chromatogram table
    #Monitor selected language

    output$infile_chromatogram_data <- renderDataTable({

      #Set translation language
      #langs <- c("en" = "English", "ru" = "Russian", "tr" = "Turkish")
      #langstring <- langs[names(langs) %in% i18n$get_translation_language()]
      #tablang_new <- tablang()
      #print(tablang_new)
      chrom <- selected_chromatogram_data()

      if (!is.null(chrom)) {
        page_length <- 100
        istenen_satir <- as.numeric(input$satirNumarasi)

        istenen_sayfa <- ceiling(istenen_satir / page_length) - 1

        chrom |>
          DT::datatable(rownames = FALSE,
                        extensions = "Buttons",
                        options = list(
                          dom = "Bfrtip",
                          pageLength = page_length,
                          searching = FALSE,
                          start = istenen_sayfa * page_length,
                          language = tablang(), #paste0("DT_", langstring,".json"

                        buttons = list(
                          list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                               action = copy_button_no_popup(
                                 copy_label = i18n_r()$t("Copy"),
                                 copied_label = i18n_r()$t("Copied!")
                               )),
                          list(extend = "csv", filename = generate_filename_with_timestamp("chromatogram")),
                          list(extend = "excel", filename = generate_filename_with_timestamp("chromatogram")),
                          list(extend = "pdf", filename = generate_filename_with_timestamp("chromatogram"))
                        )),
          )
      } else {
        NULL
      }
    })
    #})
    selected_peak_table_data <- reactive({
      data <- shim_data()
      peak_table_name <- input$peakTableChoice

      if (is.null(data) || is.null(peak_table_name) ||
          !peak_table_name %in% names(data$ptable)) {
        return(NULL)
      }

      data$ptable[[peak_table_name]]
    })

    #Metadata table
    output$infile_metadataTable <- renderDataTable(
      {
        data <- shim_data()
        if (!is.null(data)) {
          metadata_df <- data.frame(
            Property = names(data$metadata),
            Value = unlist(data$metadata),
            stringsAsFactors = FALSE
          )

          metadata_df$Property <- make.names(metadata_df$Property, unique = TRUE)

          metadata_df |>
            DT::datatable(
              extensions = "Buttons",
              rownames = FALSE,
              options = list(
                dom = "Bfrtip",
                pageLength = min(nrow(metadata_df), 100),
                searching = FALSE,
                language = tablang(), #paste0("DT_", langstring,".json"

              buttons = list(
                list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                     action = copy_button_no_popup(
                       copy_label = i18n_r()$t("Copy"),
                       copied_label = i18n_r()$t("Copied!")
                     )),
                list(extend = "csv", filename = generate_filename_with_timestamp("metadata")),
                list(extend = "excel", filename = generate_filename_with_timestamp("metadata")),
                list(extend = "pdf", filename = generate_filename_with_timestamp("metadata"))
              )))
        } else {
          NULL
        }
      },
      options = list(pageLength = 20, searching = FALSE, language = tablang)
    )

    output$data_preview_title <- renderUI({
      req(input[[ns("dataSource")]])
      if (input[[ns("dataSource")]] %in% c("Shimadzu TXT", "CSV File")) {
        h4(paste(i18n_r()$t("Data Preview for: "), input[[ns("dataSource")]]))
      } else {
        h4(i18n_r()$t("Select a Data Source"))
      }
    })


    output$infile_chromatogramPlot <- renderPlotly({
      chromatogram_data <- selected_chromatogram_data()
      peak_table_data <- selected_peak_table_data()

      req(chromatogram_data)
      req(input$shimTimeColumn)
      req(input$shimIntensityColumn)
      # Selections left over from a file with other column names wait for
      # the column observer to replace them instead of failing in plot_ly.
      req(all(c(input$shimTimeColumn, input$shimIntensityColumn) %in% colnames(chromatogram_data)))

      if (is.null(chromatogram_data) || !is.data.frame(chromatogram_data) || ncol(chromatogram_data) < 2) {
        return(NULL)
      }

      time_col <- colnames(chromatogram_data)[grep("time", colnames(chromatogram_data), ignore.case = TRUE)[1]]
      intensity_col <- colnames(chromatogram_data)[grep("intensity", colnames(chromatogram_data), ignore.case = TRUE)[1]]

      if (is.na(time_col)) {
        return(NULL)
      }

      time_col <- input$shimTimeColumn
      intensity_col <- input$shimIntensityColumn


      if (is.na(intensity_col)) {
        return(NULL)
      }
      # (The data passed to the other tabs are set by the observer on
      # all_chromatogram_data() above, whether or not this plot is shown.)


      if (!is.null(peak_table_data) && is.data.frame(peak_table_data)) {
        rtime_col <- colnames(peak_table_data)[grep("time", colnames(peak_table_data), ignore.case = TRUE)[1]]
        name_col <- colnames(peak_table_data)[grep("name", colnames(peak_table_data), ignore.case = TRUE)[1]]

        if (is.na(rtime_col)) {
          peak_table_data <- NULL
        } else {
          peak_table_data[[rtime_col]] <- as.numeric(peak_table_data[[rtime_col]]) # Use dynamic column name

          if (anyNA(peak_table_data[[rtime_col]])) {
            peak_table_data <- peak_table_data[!is.na(peak_table_data[[rtime_col]]), ]
          }
        }
      } else {
        peak_table_data <- NULL
      }


      p <- plot_ly(data = chromatogram_data, x = as.formula(paste0("~`", time_col, "`")), y = as.formula(paste0("~`", intensity_col, "`")), type = "scatter", mode = "lines", name = i18n_r()$t("Signal")) %>% layout(
        title = i18n_r()$t("Chromatogram"),
        xaxis = list(title = i18n_r()$t("Retention Time (min)")),
        yaxis = list(title = i18n_r()$t("Signal Intensity"), autorange = "max"),
        legend = list(
          x = 1, # X position (0: left, 1: right)
          y = 1, # Y position (0: bottom, 1: top)
          xanchor = "right", # X-axis reference (right edge of legend aligns with x=1)
          yanchor = "top" # Y-axis reference (top edge of legend aligns with y=1)
        )
      )


      p <- add_annotations_from_table(
        p,
        input$showAnnotations,
        peak_table_data,
        chromatogram_data,
        rtime_col,
        name_col,
        time_col,
        intensity_col,
        tolerance = 0.01,
        custom_peakname = i18n_r()$t("Peaks")
      )
      return(p)
    })

    #Peak Table
    output$infile_peak_table <- renderDataTable({
      peak_table_data <- selected_peak_table_data()
      if (!is.null(peak_table_data)) {
        peak_table_data |>
          DT::datatable(rownames = FALSE,
                        extensions = "Buttons",
                        options = list(
                          dom = "Bfrtip",
                          pageLength = min(nrow(peak_table_data), 100),
                          searching = FALSE,
                          language = tablang(), #paste0("DT_", langstring,".json"

                        buttons = list(
                          list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                               action = copy_button_no_popup(
                                 copy_label = i18n_r()$t("Copy"),
                                 copied_label = i18n_r()$t("Copied!")
                               )),
                          list(extend = "csv", filename = generate_filename_with_timestamp("peaktable")),
                          list(extend = "excel", filename = generate_filename_with_timestamp("peaktable")),
                          list(extend = "pdf", filename = generate_filename_with_timestamp("peaktable"))
                        ))
          ) %>%
          formatRound(columns = "Area_Percent", digits = 2)
      } else {
        NULL
      }
    })

    #SIM table
    # (A text the reader returns in place of a table, e.g. "MS Similarity
    # Table was not retrieved.", is not data: the 'not available' text is shown.)
    output$infile_simtable <- renderUI({
      data <- safe_return(shim_data(), "simtable")
      if (!is.null(data) && !is_reader_placeholder(data)) {
        if (is.list(data) || is.vector(data)) {
          items <- paste("<li>", data, "</li>", collapse = "")
          HTML(paste0("<h4>", i18n_r()$t("Similarity Table"), "</h4><ul>", items, "</ul>"))
        } else {
          HTML(paste0("<p>", i18n_r()$t("No similarity table data available."), "</p>"))
        }
      } else {
        HTML(paste0("<p>", i18n_r()$t("No similarity table data available."), "</p>"))
      }
    })

    #Peak names
    output$infile_pnames <- renderUI({
      data <- safe_return(shim_data(), "pnames")
      if (!is.null(data) && !is_reader_placeholder(data)) {
        if (is.list(data) || is.vector(data)) {
          items <- paste("<li>", data, "</li>", collapse = "")
          HTML(paste0("<h4>", i18n_r()$t("Peak Names"), "</h4><ul>", items, "</ul>"))
        } else {
          HTML(paste0("<p>", i18n_r()$t("No peak names data available."), "</p>"))
        }
      } else {
        HTML(paste0("<p>", i18n_r()$t("No peak names data available."), "</p>"))
      }
    })

    #CAS numbers
    output$infile_pcas <- renderPrint({
      safe_return(shim_data(), "pcas")
    })

    #INTRO POP-UP PANELS
})
}
