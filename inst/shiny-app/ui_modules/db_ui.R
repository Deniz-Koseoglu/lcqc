# ui_modules/db_ui.R
#
# The Database tab (design/phase2_database_spec.md 4.2): a search box (serial, lot, order or return reference, part
# number, hardware lot, test-mix lot; Enter = go, so keyboard-wedge barcode scanners work) and the pages as pills.
# With no database (or one that cannot be opened) only the setup / problem card is shown (server_modules/db_server.R).
#
# Pages: each page is a module pair in files of its own, found by name, so that a page is added without editing this
# file or app.R (app.R sources every utils/db_*.R, ui_modules/db_*_ui.R and server_modules/db_*_server.R):
#   db_<page>_ui(id, i18n)
#   db_<page>_server(id, i18n, sync, config, main_input, main_session, active, ...)
# 'active' is a reactive: TRUE while the Database tab and this page are shown. A page whose functions do not exist
# yet shows a placeholder. Input ids of every database control start with 'db-' (this module) or 'db_' (elsewhere):
# such inputs are never saved with an analysis (lcqc_input_saved() in utils/session_state.R).

LCQC_DB_PAGES <- list(
  list(value = "columns", label = "Columns", icon = "table-cells"),
  list(value = "batches", label = "Batches", icon = "layer-group"),
  list(value = "analyses", label = "Analyses", icon = "chart-line"),
  list(value = "approvals", label = "Approvals", icon = "stamp", badge = TRUE),
  list(value = "lots", label = "Lots", icon = "boxes-stacked"),
  list(value = "trends", label = "Trends", icon = "chart-area"),
  list(value = "products", label = "Products & methods", icon = "flask"),
  list(value = "registers", label = "Registers", icon = "list-check"),
  list(value = "trace", label = "Trace", icon = "route"),
  list(value = "settings", label = "Settings", icon = "gear")
)
# A page with badge = TRUE shows a count in its title: its server returns list(badge = reactive(<integer or NULL>))
# and db_server() renders it into output "<page>_badge" (nothing when NULL or 0).

# Shared modules of the Database tab (not pages): db_<name>_ui(id, i18n) is placed below the pages (for its modals and
# hidden outputs) and db_<name>_server(id, i18n, sync, config, main_input, main_session) is called by db_server(), each
# only when defined (Phase 3: the certificate dialogs and the stored-results view).
LCQC_DB_SHARED <- c("cert_dialogs", "stored")

# The module function of a page ('kind': "ui" or "server"), or NULL when it does not exist (yet).
db_page_fun <- function(page, kind) {
  get0(paste0("db_", page, "_", kind), envir = environment(db_page_fun), mode = "function", inherits = TRUE)
}

db_page_placeholder <- function(i18n) {
  div(style = "padding: 30px 10px; color: #888;", icon("hourglass-half"), " ",
      i18n$t("This page is not available in this version yet."))
}

# A text box whose placeholder follows the language (the hidden source span is read by www/js/lcqc-core.js).
db_text_with_placeholder <- function(id, placeholder, value = "", width = "100%") {
  ti <- textInput(id, label = NULL, value = value, width = width)
  ti <- htmltools::tagQuery(ti)$find("input")$addAttrs(placeholder = safe_tag_text(placeholder),
                                                         `data-has-placeholder-i18n` = "true",
                                                         autocomplete = "off")$allTags()
  htmltools::tagAppendChild(ti, tags$span(class = "lcqc-placeholder-source", style = "display: none;", placeholder))
}

db_ui <- function(id, i18n) {
  ns <- NS(id)
  pages <- lapply(LCQC_DB_PAGES, function(p) {
    ui <- db_page_fun(p$value, "ui")
    title <- if (isTRUE(p$badge)) tagList(i18n$t(p$label), uiOutput(ns(paste0(p$value, "_badge")), inline = TRUE)) else
      i18n$t(p$label)
    tabPanel(title = title, value = p$value, icon = icon(p$icon),
             div(style = "padding-top: 10px;", if (is.function(ui)) ui(ns(p$value), i18n = i18n) else db_page_placeholder(i18n)))
  })
  div(
    class = "lcqc-db",
    style = "padding: 8px 4px;",
    tags$style(HTML(paste0(
      ".lcqc-db-card { border: 1px solid #dee2e6; border-radius: 6px; padding: 14px 18px; margin-bottom: 12px; background: #fff; }",
      ".lcqc-db-card h4 { margin-top: 0; }",
      ".lcqc-db-banner { border-radius: 6px; padding: 8px 12px; margin-bottom: 8px; }",
      ".lcqc-db-banner .btn { margin-left: 8px; }",
      ".lcqc-db-banner-red { background: #fdecea; border: 1px solid #f5c2c0; }",
      ".lcqc-db-banner-amber { background: #fff8e1; border: 1px solid #ffe08a; }",
      ".lcqc-db-banner-grey { background: #f4f5f7; border: 1px solid #dee2e6; }",
      ".lcqc-db-banner-info { background: #e8f4fd; border: 1px solid #b6dcf7; }",
      ".lcqc-db-search .form-group { margin-bottom: 0; }",
      ".lcqc-db-hit { margin: 2px 4px 2px 0; }",
      ".lcqc-db-raw { color: #999; }",
      ".lcqc-db-pill-badge { background: #c62828; color: #fff; margin-left: 5px; }"
    ))),
    # Enter in the search box searches at once with the text as typed or scanned (no wait for the text input's
    # rate limit)
    tags$script(HTML(sprintf(
      "$(document).on('keydown', '#%s', function(e) { if (e.key === 'Enter') { e.preventDefault(); Shiny.setInputValue('%s', $(this).val(), {priority: 'event'}); } });",
      ns("search"), ns("search_submit")))),
    uiOutput(ns("banner")),
    div(id = ns("setup_area"), uiOutput(ns("setup_card"))),
    shinyjs::hidden(div(
      id = ns("main_area"),
      div(class = "lcqc-db-search",
          style = "display: flex; gap: 8px; align-items: center; max-width: 720px; margin-bottom: 6px;",
          div(style = "flex: 1;",
              db_text_with_placeholder(ns("search"), i18n$t("Serial, lot, order or return reference, part number..."))),
          actionButton(ns("search_go"), i18n$t("Find"), icon = icon("magnifying-glass"))),
      uiOutput(ns("search_hits")),
      do.call(tabsetPanel, c(list(id = ns("page"), type = "pills", selected = "columns"), pages)),
      lapply(LCQC_DB_SHARED, function(s) {
        ui <- db_page_fun(s, "ui")
        if (is.function(ui)) ui(ns(s), i18n = i18n)
      })
    ))
  )
}
