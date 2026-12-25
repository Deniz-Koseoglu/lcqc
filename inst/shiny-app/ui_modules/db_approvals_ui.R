# ui_modules/db_approvals_ui.R
#
# Database > Approvals (design/phase3_certificates_spec.md 6.2, 6.7; WP5 unit U-CERT): the pending certificate requests
# with verdict, flags and acknowledgements, deviation, requester and age; filters by batch, lot and product; Preview,
# Approve (one or many), Reject, Withdraw. Server: server_modules/db_approvals_server.R; the dialogs are the shared
# certificate dialogs (server_modules/db_cert_server.R).

db_approvals_ui <- function(id, i18n) {
  ns <- NS(id)
  tr <- function(x) i18n$t(x)
  tagList(
    db_pages_css(),
    uiOutput(ns("note")),
    div(style = "display: flex; gap: 10px; align-items: flex-end; flex-wrap: wrap;",
        div(style = "flex: 0 0 200px;", textInput(ns("f_batch"), tr("Batch"), placeholder = "B-000012", width = "100%")),
        div(style = "flex: 0 0 200px;", selectizeInput(ns("f_lot"), tr("Lot"), choices = NULL, width = "100%",
                                                       options = list(placeholder = "\u2014"))),
        div(style = "flex: 0 0 240px;", selectizeInput(ns("f_product"), tr("Product"), choices = NULL, width = "100%",
                                                       options = list(placeholder = "\u2014"))),
        actionButton(ns("f_clear"), tr("Clear the filters"), icon = icon("filter-circle-xmark"), style = "margin-bottom: 15px;"),
        div(style = "margin-bottom: 15px;", uiOutput(ns("help"), inline = TRUE))),
    uiOutput(ns("actions")),
    uiOutput(ns("count")),
    DT::DTOutput(ns("list"))
  )
}
