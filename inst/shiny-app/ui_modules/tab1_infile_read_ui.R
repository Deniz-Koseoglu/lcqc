library(shiny)
library(plotly)
library(DT)
library(tibble)
library(shinyjs)


shimadzuInputPanelUI <- function(id, ns, config, i18n) {

  tagList(
    # includeCSS hoisted out of tabsetPanel() so bslib's stricter
    # nav-container check no longer complains about a non-tabPanel child.
    # It still injects the CSS the same way — HTML dependencies just need
    # to exist somewhere in the tag tree.
    includeCSS("www/fileInput.css"),
    tabsetPanel(
      id = ns("shimadzuOptionsTabs"),
      tabPanel(
        value = "tab1_panel_basic",
        title = i18n$t("Basic"),
        # NOTE: 'Choose TXT File' (file1_div) moved out of Basic tab into the
        # Data Source section above the conditional panels. See infile_read_ui().
        div(
          id = ns("mode_div"),
          uiOutput(ns("mode_ui"))
        ),
        div(
          id = ns("chromatogramChoice_div"),
          uiOutput(ns("chromatogramChoice_ui"))
        ),
        div(
          id = ns("peakTableChoice_div"),
          uiOutput(ns("peakTableChoice_ui"))
        ),
        div(
          id = ns("shim_trange_div"),
          fluidRow(
            column(6, uiOutput(ns("shim_trange_lower_ui"))),
            column(6, uiOutput(ns("shim_trange_upper_ui")))
          )
        ),
        div(
          id = ns("shim_column_div"),
          uiOutput(ns("shimTimeColumn_ui")),
          uiOutput(ns("shimIntensityColumn_ui"))
        )
      ),
      tabPanel(
        value = "tab1_panel_advanced",
        title = i18n$t("Advanced"),
        br(),
        # --- Separators section (Task 6: hoisted to top of Advanced tab) ---
        tags$h4(i18n$t("Separators")),
        div(id = ns("separators_div"),
            uiOutput(ns("sep_select")),
            uiOutput(ns("decsep_select"))
        ),
        hr(),
        # --- Additional Options section (Task 6: all checkboxes grouped) ---
        tags$h4(i18n$t("Additional Options")),
        # Task 5: 'Show Peak Markers and Names' moved here from main panel
        div(id = ns("showAnnotations_div"), uiOutput(ns("showAnnotations_ui"))),
        div(id = ns("simtable_div"), uiOutput(ns("simtable_ui"))),
        div(id = ns("ptable_div"), uiOutput(ns("ptable_ui"))),
        div(id = ns("pnames_div"), uiOutput(ns("pnames_ui"))),
        div(id = ns("pcas_div"), uiOutput(ns("pcas_ui"))),
        div(id = ns("metadata_div"), uiOutput(ns("metadata_ui"))),
        div(id = ns("fix_names_div"), uiOutput(ns("fix_names_ui"))),
        div(id = ns("fil_cols_div"), uiOutput(ns("fil_cols_ui"))),
        hr(),
        # --- Options for binary instrument files (.lcd PDA data, .qgd GC-MS) ---
        tags$h4(i18n$t("Binary File Options")),
        div(id = ns("pda_wavelengths_div"), uiOutput(ns("pda_wavelengths_ui"))),
        div(id = ns("ms_mz_div"), uiOutput(ns("ms_mz_ui")))
      )
    )
  )
}


csvInputPanelUI <- function(ns, config, i18n) {
  tagList(
    tabsetPanel(
      id = ns("csvOptionsTabs"),
      tabPanel(
        i18n$t("Basic"),
        # NOTE: 'Choose CSV File' (csvFile_div) moved out of Basic tab into the
        # Data Source section above the conditional panels. See infile_read_ui().
        div(
          id = ns("csv_trange_div"),
          fluidRow(
            column(
              6,
              uiOutput(ns("csv_trange_lower_div"))
            ),
            column(
              6,
              uiOutput(ns("csv_trange_upper_div"))
            )
          )
        ),
        div(
          id = ns("timeColumn_div"),
          uiOutput(ns("timeColumn_ui"))
        ),
        div(
          id = ns("csvTimeUnit_div"),
          uiOutput(ns("csvTimeUnit_ui"))
        ),
        div(
          id = ns("intensityColumn_div"),
          uiOutput(ns("intensityColumn_ui"))
        ),
      ),
      tabPanel(
        title = i18n$t("Advanced"),
        br(),
        # --- Separators section (Task 6: hoisted to top of Advanced tab) ---
        tags$h4(i18n$t("Separators")),
        div(
          id = ns("csvSep_div"),
          uiOutput(ns("csvSep_select"))
        ),
        div(
          id = ns("csvDecsep_div"),
          uiOutput(ns("csvDecsep_select"))
        ),
        hr(),
        # --- Additional Options section (Task 6) ---
        tags$h4(i18n$t("Additional Options")),
        div(
          id = ns("csvHeader_div"),
          uiOutput(ns("csvHeader_ui"))
        ),
      )
    )
  )
}


shimadzuMainPanelContentUI <- function(ns, i18n) {
  # NOTE: 'Show Peak Markers and Names' checkbox was previously here in a
  # fluidRow under the chromatogram. Moved to the Advanced sidebar tab
  # (Task 5).
  tagList(
    tabsetPanel(
      id = ns("shimadzuMainTabs"),
      tabPanel(
        i18n$t("Chromatogram"), plotlyOutput(ns("infile_chromatogramPlot"))
      ),
      tabPanel(i18n$t("Chromatogram Data"), value = ns("chromatogram_tab"), dataTableOutput(ns("infile_chromatogram_data"))),
      tabPanel(i18n$t("Peak Table"), value = ns("peaktable_tab"), dataTableOutput(ns("infile_peak_table"))),
      tabPanel(i18n$t("Similarity Table"), value = ns("similaritytable_tab"), htmlOutput(ns("infile_simtable"))),
      tabPanel(i18n$t("Peak Names"), value = ns("peaknames_tab"), htmlOutput(ns("infile_pnames"))),
      tabPanel(i18n$t("Metadata"), value = ns("metadata_tab"), dataTableOutput(ns("infile_metadataTable")))
    )
  )
}

csvMainPanelContentUI <- function(ns,i18n) {
  tagList(

    tabsetPanel(
      id = ns("csvMainTabs"),
      tabPanel(i18n$t("Chromatogram"),

               plotlyOutput(ns("csvChromatogramPlot"))
      )
    )
  )
}
# Main UI function for the module
infile_read_ui <- function(id, config, i18n) {

  ns <- NS(id)

  # Update condition to only show panels when a data source is selected
  shimadzu_condition <- paste0("input['", ns("dataSource"), "'] == 'Shimadzu TXT'")
  csv_condition <- paste0("input['", ns("dataSource"), "'] == 'CSV File'")

  fluidPage(
    sidebarLayout(
      sidebarPanel(
        width = 3,
        # Wrapped in a single reveal container so the many uiOutput-backed
        # inputs below appear together once Shiny finishes the initial render
        # burst, instead of popping in one-by-one on load. See
        # .lcqc-reveal-onload in style.css + the shiny:idle handler in
        # lcqc-core.js.
        div(
          class = "lcqc-reveal-onload",
        # Add a default "Choose Data" option and make it selected
        # Display the tab title and HELP icon
        div(id = "tab1_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("File Data Import"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab1_HELP"), inline = TRUE)),
        uiOutput(ns("dataSource_ui")),

        # Task 3: file upload widgets moved here from the Basic tab. They live
        # in the shared Data Source section so they appear immediately under
        # the dataSource selector.
        conditionalPanel(
          condition = shimadzu_condition,
          uiOutput(ns("file1_div"))
        ),
        conditionalPanel(
          condition = csv_condition,
          uiOutput(ns("csvFile_div"))
        ),

        # Wrap input panels in conditionalPanel using the namespaced condition string
        conditionalPanel(
          condition = shimadzu_condition,
          shimadzuInputPanelUI(id, ns, config, i18n)
        ),
        conditionalPanel(
          condition = csv_condition,
          csvInputPanelUI(ns, config, i18n)
        )
        ) # close .lcqc-reveal-onload wrapper
      ),
      mainPanel(
        width = 9, # Adjust width as needed for the main panel
        # uiOutput if the title is dynamic based on selection
        uiOutput(ns("data_preview_title")),

        # Empty-state placeholder shown until the user has picked a
        # file. Once current_shim_file() or current_csv_file() return
        # non-NULL (i.e. the moment a file is selected, BEFORE the
        # chromatogram plot renders), the empty-state hides and the
        # Shimadzu / CSV tabsetPanels below take over. This avoids
        # the chicken-and-egg deadlock that bit me earlier: gating
        # the tabsets on sync$infile$completed would suspend the
        # very renders that flip that flag.
        conditionalPanel(
          condition = "!output.tab1_ready", ns = ns,
          empty_state_div("file-upload",
            i18n$t("Output data will appear here"),
            i18n$t("Select a data source and upload a file to begin."))
        ),

        # Shimadzu / CSV preview tabsetPanels — visible only once a
        # file is picked AND the corresponding data source is
        # selected. Both conditionals must hold so we don't show an
        # empty Shimadzu tabset while a CSV file is loaded or vice
        # versa.
        conditionalPanel(
          condition = paste0("(", shimadzu_condition, ") && output['", ns("tab1_ready"), "']"),
          shimadzuMainPanelContentUI(ns, i18n)
        ),
        conditionalPanel(
          condition = paste0("(", csv_condition, ") && output['", ns("tab1_ready"), "']"),
          csvMainPanelContentUI(ns, i18n)
        )
      )
    )
  )
}
