# ui_modules/db_trace_ui.R
#
# Database > Trace (design/phase2_database_spec.md 4.8; critique 13): one scanner-friendly input (a lot, serial, order
# or return reference, hardware lot or test-mix lot; Enter = trace), or an instrument / packing station with a date
# range; the forward or backward trace as tables (columns with every shipment, the recall list, Attention, analyses,
# documents, lots, history); exports as CSV and PDF, and filing the report in the database. Phase 3: certificate numbers,
# verification codes and batch numbers start a trace too; Verify a certificate PDF; batches, certificates, requests and
# evaluations in the trace.
# Server: server_modules/db_trace_server.R.

db_trace_ui <- function(id, i18n) {
  ns <- NS(id)
  tr <- function(x) i18n$t(x)
  tagList(
    tags$script(HTML(sprintf(
      "$(document).on('keydown', '#%s', function(e) { if (e.key === 'Enter') { e.preventDefault(); Shiny.setInputValue('%s', $(this).val(), {priority: 'event'}); } });",
      ns("root_text"), ns("root_submit")))),
    div(style = "display: flex; gap: 10px; align-items: flex-end; flex-wrap: wrap;",
        div(style = "flex: 0 0 360px;",
            textInput(ns("root_text"), tr("Lot, serial, order or return reference, hardware lot, test-mix lot, certificate number, verification code or batch number"),
                      width = "100%")),
        actionButton(ns("go"), tr("Trace"), icon = icon("route"), class = "btn-primary", style = "margin-bottom: 15px;"),
        div(style = "flex: 0 0 auto; margin-bottom: 15px; color: #777;", tr("or")),
        div(style = "flex: 0 0 200px;", radioButtons(ns("pick_kind"), tr("Starting point"), inline = TRUE,
            choiceValues = c("instrument", "station"), choiceNames = list(tr("Instrument"), tr("Packing station")))),
        div(style = "flex: 0 0 200px;", uiOutput(ns("pick_value_ui"))),
        div(style = "flex: 0 0 240px;", dateRangeInput(ns("pick_dates"), tr("Dates"), start = Sys.Date() - 365, end = Sys.Date())),
        actionButton(ns("go_pick"), tr("Trace"), icon = icon("route"), style = "margin-bottom: 15px;"),
        # (Phase 3, 5.6: a certificate a customer sent, checked against the database)
        actionButton(ns("verify"), tr("Verify a certificate PDF"), icon = icon("certificate"), style = "margin-bottom: 15px;"),
        uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("candidates")),
    uiOutput(ns("header")),
    uiOutput(ns("sections"))
  )
}
