# inst/shiny-app/ui_modules/export_modal_ui.R
export_modal_ui <- function(id,i18n) {
  ns <- NS(id)
  modalDialog(
    title = i18n$t("Export LCQC Data and Visualizations"),
    size = "l",
    easyClose = TRUE,
    fluidPage(
      fluidRow(
        column(
          width = 6,
          wellPanel(
            tags$h4(i18n$t("Select Data to Export")),
            # Select All / Deselect All buttons
            tags$div(
              style = "display: flex; gap: 8px; margin-bottom: 8px;",
              actionButton(ns("select_all_export"),
                           i18n$t("Select All"),
                           class = "btn-default btn-sm",
                           icon = icon("check-double")),
              actionButton(ns("deselect_all_export"),
                           i18n$t("Deselect All"),
                           class = "btn-default btn-sm",
                           icon = icon("xmark"))
            ),
            uiOutput(ns("export_data_selection_ui")) # Dynamic UI for checkboxes
          )
        ),
        column(
          width = 6,
          wellPanel(
            tags$h4(i18n$t("Output Settings")),
            radioButtons(
              ns("plot_format"),
              i18n$t("Plot Format:"),
              choices = c("PNG" = "png", "PDF" = "pdf"),
              selected = "png"
            ),
            textInput(ns("export_path"), i18n$t("Export Directory"), value = as.vector(lcqc_home())),
            tags$div(
              style = "display: flex; gap: 8px; align-items: center;",
              shinyDirButton(
                ns("browse_export_path"), i18n$t("Browse"),
                i18n$t("Select export directory")
              ),
              actionButton(
                ns("reset_export_path"),
                i18n$t("Reset"),
                class = "btn-default",
                icon = icon("rotate-left"),
                title = i18n$t("Reset to home folder")
              )
            ),
            # Where the results go and how to open them
            helpText(style = "margin-top: 10px;",
                     i18n$t("The results are saved in a new folder named with the date and time: the numbers in the tab-separated text file LCQC_Results.tab (with a point '.' as the decimal separator), the plots as PNG or PDF files."),
                     i18n$t("To open LCQC_Results.tab in Excel: File > Open, show 'All Files', choose the file, then in the Text Import Wizard choose 'Delimited' and 'Tab'; under 'Advanced...' set the decimal separator to '.' so that numbers are not read as dates or text."))
          )
        )
      )
    ),
    footer = tagList(
      modalButton(i18n$t("Cancel")),
      actionButton(ns("confirm_export"), i18n$t("Export"), class = "btn-primary")
    )
  )
}
