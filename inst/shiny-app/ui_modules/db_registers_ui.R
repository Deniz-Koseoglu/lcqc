# ui_modules/db_registers_ui.R
#
# Database > Registers (design/phase2_database_spec.md 4.3, 4.7): instruments (with the match text that finds them
# from a chromatogram file, and a test with the loaded file) and test mixes (lot, expiry), simple editable tables
# with Retire.

db_registers_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(
    db_pages_css(),
    div(class = "lcqc-db-toolbar", uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    checkboxInput(ns("retired"), i18n$t("Show retired records")),
    tabsetPanel(
      id = ns("tab"), type = "tabs", selected = "instruments",
      tabPanel(i18n$t("Instruments"), value = "instruments",
               div(class = "lcqc-db-toolbar", uiOutput(ns("i_toolbar"), inline = TRUE)),
               DT::dataTableOutput(ns("i_table"))),
      tabPanel(i18n$t("Test mixes"), value = "test_mixes",
               div(class = "lcqc-db-toolbar", uiOutput(ns("t_toolbar"), inline = TRUE)),
               uiOutput(ns("t_found")),
               DT::dataTableOutput(ns("t_table")))
    )
  )
}
