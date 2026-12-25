# ui_modules/db_lots_ui.R
#
# Database > Lots (design/phase2_database_spec.md 4.7): the list of lots (status, product line, dates), New lot,
# Import; the lot page below the list: header with Change status / Edit / Attach CoA / Forward trace / History,
# properties, documents, the columns as tiles, and the results of every column (key metrics, stats, trend, CSV).
# The header's Test columns of this lot... (LCQC 1.4.0) is built by the server with the other header buttons.

db_lots_ui <- function(id, i18n) {
  ns <- NS(id)
  st <- names(DB_CODE_LABELS$lot)
  tagList(
    db_pages_css(),
    div(class = "lcqc-db-toolbar", uiOutput(ns("toolbar"), inline = TRUE), uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    div(class = "lcqc-db-filters",
        checkboxGroupInput(ns("f_status"), i18n$t("Status"), inline = TRUE, choiceValues = st, selected = c("open", "blocked"),
                           choiceNames = lapply(st, function(s) i18n$t(DB_CODE_LABELS$lot[[s]]))),
        selectizeInput(ns("f_line"), i18n$t("Product line"), choices = NULL, multiple = TRUE, width = "220px"),
        db_date_input(ns("f_from"), i18n$t("Made from"), value = NA, width = "130px"),
        db_date_input(ns("f_to"), i18n$t("Made to"), value = NA, width = "130px")),
    DT::dataTableOutput(ns("table")),
    uiOutput(ns("detail"))
  )
}
