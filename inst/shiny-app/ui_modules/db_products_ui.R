# ui_modules/db_products_ui.R
#
# Database > Products & methods (design/phase2_database_spec.md 1.4, 1.5, 4.7): product lines with their serial and
# lot patterns (with a "type a number to test" box), products (SKUs) with the lots used for each, and test methods
# with their versions (New version from current settings, Approve, Retire, Load into the app). Phase 3: the method
# editor below the version detail (db_method_editor_ui.R) and the sub-tab Certificate templates (U-TPL's module).

db_products_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(
    db_pages_css(),
    div(class = "lcqc-db-toolbar", uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    tabsetPanel(
      id = ns("tab"), type = "tabs", selected = "products",
      tabPanel(i18n$t("Products"), value = "products",
               div(class = "lcqc-db-toolbar", uiOutput(ns("p_toolbar"), inline = TRUE)),
               checkboxInput(ns("p_retired"), i18n$t("Show retired records")),
               DT::dataTableOutput(ns("p_table")),
               uiOutput(ns("p_detail"))),
      tabPanel(i18n$t("Product lines"), value = "lines",
               div(class = "lcqc-db-toolbar", uiOutput(ns("l_toolbar"), inline = TRUE)),
               DT::dataTableOutput(ns("l_table"))),
      tabPanel(i18n$t("Test methods"), value = "methods",
               div(class = "lcqc-db-toolbar", uiOutput(ns("m_toolbar"), inline = TRUE)),
               DT::dataTableOutput(ns("m_table")),
               uiOutput(ns("v_head")),
               DT::dataTableOutput(ns("v_table")),
               uiOutput(ns("v_detail")),
               db_method_editor_ui(ns("meth"), i18n)),
      # Phase 3: the certificate templates (WP5 U-TPL)
      tabPanel(i18n$t("Certificate templates"), value = "templates", db_templates_ui(ns("templates"), i18n))
    )
  )
}
