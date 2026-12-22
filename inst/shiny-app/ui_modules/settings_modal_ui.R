# inst/shiny-app/ui_modules/settings_modal_ui.R
settings_modal_ui <- function(id, i18n) {
  ns <- NS(id)
  modalDialog(
    title = i18n$t("Manage Settings"),
    size = "m",
    easyClose = TRUE,
    fluidPage(
      tabsetPanel(
        id = ns("settings_tabs"),
        #tabPanel(i18n$t("Save"),
        #         wellPanel(
        #           tags$h4(i18n$t("Save Current Settings")),
        #           textInput(ns("save_settings_name"), i18n$t("Settings Name"), placeholder = i18n$t("e.g., my_hplc_method")),
        #           actionButton(ns("confirm_save"), i18n$t("Save"), class = "btn-primary", icon = icon("save"))
        #         )
        #),
        #tabPanel(i18n$t("Load"),
        #         wellPanel(
        #           tags$h4(i18n$t("Load Saved Settings")),
        #           uiOutput(ns("load_settings_selection_ui")), # Dynamic UI for dropdown
        #           actionButton(ns("confirm_load"), i18n$t("Load"), class = "btn-primary", icon = icon("folder-open"))
        #         )
        #),
        tabPanel(i18n$t("Open"), value = "import",
                 wellPanel(
                   tags$h4(i18n$t("Open an analysis or import settings")),
                   uiOutput(ns("import_file_ui")), # For dynamic translation of button labels
                   # For an analysis file (*.lcqc): open the whole analysis,
                   # or load only its settings for the modules chosen below
                   uiOutput(ns("import_kind_ui")),
                   conditionalPanel(
                     condition = "input.import_kind != 'open'", ns = ns,
                     tags$h4(i18n$t("Select Modules to Import or Load Defaults")),
                     # Select All / Deselect All — quick toggles that update
                     # the checkbox group below. The state and the visible
                     # checkboxes are kept in sync by paired observers in
                     # settings_server.R.
                     tags$div(
                       style = "display: flex; gap: 8px; margin-bottom: 8px;",
                       actionButton(ns("select_all_modules"),
                                    i18n$t("Select All"),
                                    class = "btn-default btn-sm",
                                    icon = icon("check-double")),
                       actionButton(ns("deselect_all_modules"),
                                    i18n$t("Deselect All"),
                                    class = "btn-default btn-sm",
                                    icon = icon("xmark"))
                     ),
                     uiOutput(ns("module_checkboxes")) # Dynamic checkboxes for module selection
                   ),
                   uiOutput(ns("import_buttons")) # Dynamic buttons for language reactivity
                 )
        ),
        tabPanel(i18n$t("Save"), value = "export",
                 wellPanel(
                   tags$h4(i18n$t("Save the method or the complete analysis")),
                   radioButtons(ns("save_what"), label = NULL,
                                choices = setNames(c("method", "analysis"),
                                                   c(i18n$t("Method: the settings only (*.json)"),
                                                     i18n$t("Complete analysis: settings, chromatogram data and all results (*.lcqc)"))),
                                selected = "method"),
                   uiOutput(ns("save_what_info")),
                   textInput(ns("export_filename"), i18n$t("Filename"), value = "lcqc_settings.json"),
                   downloadButton(ns("confirm_export"), i18n$t("Export"), class = "btn-primary", icon = icon("file-export"))
                 )
        )
      )
    ),
    footer = tagList(
      modalButton(i18n$t("Cancel"))
    )
  )
}
