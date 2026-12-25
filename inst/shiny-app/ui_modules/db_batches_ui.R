# ui_modules/db_batches_ui.R
#
# Database > Batches (design/phase3_certificates_spec.md 6.2, 6.6; WP5 unit U-BATCH): New batch..., the saved batches
# with filters (lot, product, status, dates), the unsaved batches of this computer (working folders), and the detail
# of the chosen batch (items, groups, flags and acknowledgements, certificate requests, the batch report; Resume and
# Abandon for a batch left in "saving"). The wizard is utils/db_batch_wizard.R.

db_batches_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(
    db_pages_css(),
    db_batw_css(),
    div(class = "lcqc-db-toolbar", uiOutput(ns("toolbar"), inline = TRUE), uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    uiOutput(ns("filters")),
    DT::dataTableOutput(ns("table")),
    uiOutput(ns("folders")),
    uiOutput(ns("detail"))
  )
}
