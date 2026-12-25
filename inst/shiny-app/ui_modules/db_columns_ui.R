# ui_modules/db_columns_ui.R
#
# Database > Columns (design/phase2_database_spec.md 4.5): filters, the tile board of one lot (colour = status),
# the table view, and the buttons New columns, Ship, Return, Attention and Import (and, with LCQC 1.4.0, Test a
# batch... and Request certificates... and the certificate chips). The dialogs (New columns, Ship, Return, column card,
# status changes) are built by server_modules/db_columns_server.R.

db_columns_ui <- function(id, i18n) {
  ns <- NS(id)
  st <- names(DB_CODE_LABELS$column)
  tagList(
    db_pages_css(),
    # Enter in a scan box adds the scanned serial at once (keyboard-wedge barcode scanners end with Enter)
    tags$script(HTML(sprintf(
      "$(document).on('keydown', '#%s', function(e) { if (e.key === 'Enter') { e.preventDefault(); Shiny.setInputValue(this.id + '_enter', $(this).val(), {priority: 'event'}); $(this).val(''); } });",
      ns("ship_scan")))),
    div(class = "lcqc-db-toolbar",
        uiOutput(ns("toolbar"), inline = TRUE),
        uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    div(class = "lcqc-db-filters",
        selectizeInput(ns("f_product"), i18n$t("Product"), choices = NULL, multiple = TRUE, width = "230px"),
        selectizeInput(ns("f_lot"), i18n$t("Lot"), choices = NULL, multiple = FALSE, width = "180px"),
        db_date_input(ns("f_from"), i18n$t("Packed from"), value = NA, width = "130px"),
        db_date_input(ns("f_to"), i18n$t("Packed to"), value = NA, width = "130px"),
        textInput(ns("f_station"), i18n$t("Packing station"), width = "130px"),
        textInput(ns("f_hw"), i18n$t("Hardware lot"), width = "130px"),
        textInput(ns("f_order"), i18n$t("Order reference"), width = "150px")),
    div(class = "lcqc-db-filters",
        checkboxGroupInput(ns("f_status"), i18n$t("Status"), inline = TRUE, choiceValues = st,
                           choiceNames = lapply(st, function(s) i18n$t(DB_CODE_LABELS$column[[s]]))),
        checkboxInput(ns("f_attention"), i18n$t("Attention only")),
        checkboxInput(ns("f_mismatch"), i18n$t("Serials not matching their pattern")),
        # (Phase 3 chips Passed, no certificate / Pending approval / Certificate to review / One-off spec: built by
        # the server, only on a database with the LCQC 1.4.0 upgrade)
        uiOutput(ns("cert_chips"), inline = TRUE),
        radioButtons(ns("view"), i18n$t("View"), inline = TRUE, choiceValues = c("board", "table"),
                     choiceNames = list(i18n$t("Tiles"), i18n$t("Table")))),
    uiOutput(ns("restrict_note")),
    uiOutput(ns("summary")),
    uiOutput(ns("board")),
    DT::dataTableOutput(ns("table"))
  )
}
