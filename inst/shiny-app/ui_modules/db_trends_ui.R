# ui_modules/db_trends_ui.R
#
# Database > Trends (design/phase6_trending_exports_testmixes_spec.md 2.5; LCQC 1.4.0): control charts of a product.
# Left: the product, its charts (saved on the database or new in this session), Add chart and Charts from the
# specifications. Right: the chart's controls (one point per column or per lot, order, dates, failed columns, run
# rules), the head (specification, limits, notes), the I chart and MR chart (plotly), the capability, the lot table,
# the run-rule signals, and the actions (Save chart, Set limits, Clear limits, Remove chart, CSV, PDF report).
# Everything is drawn by server_modules/db_trends_server.R.

db_trends_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(
    db_pages_css(),
    tags$style(HTML(paste0(
      ".lcqc-trend-list .lcqc-trend-item { display: block; width: 100%; text-align: left; margin-bottom: 4px; white-space: normal; }",
      ".lcqc-trend-list .lcqc-trend-item.active { background: #e8f0fb; border-color: #7aa7e0; }",
      ".lcqc-trend-hit { cursor: pointer; } .lcqc-trend-hit:hover { background: #f3f6fa; }",
      ".lcqc-trend-note { font-size: 12px; color: #8a5a00; margin: 2px 0; }"
    ))),
    div(class = "lcqc-db-toolbar", uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    fluidRow(
      column(3,
             selectizeInput(ns("product"), i18n$t("Product"), choices = NULL, width = "100%"),
             uiOutput(ns("left_buttons")),
             div(class = "lcqc-trend-list", uiOutput(ns("charts")))),
      column(9,
             uiOutput(ns("controls")),
             uiOutput(ns("head")),
             plotly::plotlyOutput(ns("i_plot"), height = "380px"),
             plotly::plotlyOutput(ns("mr_plot"), height = "200px"),
             uiOutput(ns("actions")),
             fluidRow(column(5, uiOutput(ns("cap"))), column(7, uiOutput(ns("hits")))),
             uiOutput(ns("lots"))))
  )
}
