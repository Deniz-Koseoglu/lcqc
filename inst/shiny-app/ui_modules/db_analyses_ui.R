# ui_modules/db_analyses_ui.R
#
# Database > Analyses, the history viewer (design/phase2_database_spec.md 4.6): filters, the key metrics (metric x peak
# selector), the table of analyses and the actions on the selection (Open, Overlay, Compare, Trend, Set verdict,
# Invalidate, Link to column, Correct relation, Set as product reference, Download .lcqc, exports, Trace report).
# Server: server_modules/db_analyses_server.R. Input ids are namespaced "db-analyses-..." (never saved with an
# analysis).

# Text of a translated label for places that take text only (select options): at UI build time i18n$t() gives a
# <span> that the page translates; select options are updated by the server, which gets plain translated text.
db_ui_text <- function(x) if (inherits(x, "shiny.tag")) flatten_tag_text(x) else as.character(x)

db_analyses_ui <- function(id, i18n) {
  ns <- NS(id)
  tr <- function(x) i18n$t(x)
  all <- stats::setNames("", db_ui_text(tr("(all)")))
  btn <- function(bid, label, icon_name, cls = "btn-default btn-sm") actionButton(ns(bid), tr(label), icon = icon(icon_name), class = cls)
  tagList(
    tags$style(HTML(paste0(
      ".lcqc-db-hist-filters .form-group { margin-bottom: 6px; }",
      ".lcqc-db-hist-actions .btn { margin: 0 4px 4px 0; }",
      ".lcqc-db-badge { display: inline-block; border-radius: 8px; padding: 0 6px; font-size: 11px; }",
      ".lcqc-db-badge-pass { background: #e3f4e4; color: #2e7d32; }",
      ".lcqc-db-badge-fail { background: #fdecea; color: #c62828; }",
      ".lcqc-db-badge-none { background: #f0f0f0; color: #666; }",
      "tr.lcqc-db-not-current td { color: #999; }",
      ".lcqc-db-hist-mark { color: #8a6d00; margin-left: 2px; }",
      ".lcqc-db-hist-sub { color: #777; font-size: 11px; margin-left: 4px; }",
      ".lcqc-db-ev-link { margin-left: 4px; color: #555; }"))),
    div(class = "lcqc-db-hist-filters",
        fluidRow(
          column(3, textInput(ns("text"), tr("Search (serial, lot, order reference, part number, sample)"), value = "")),
          column(2, selectInput(ns("product"), tr("Product"), choices = all)),
          column(2, textInput(ns("lot"), tr("Lot number"), value = "")),
          column(3, dateRangeInput(ns("dates"), tr("Dates"), start = Sys.Date() - 30, end = Sys.Date())),
          column(2, radioButtons(ns("date_field"), tr("Date of"), inline = TRUE, choiceValues = c("saved", "injected"),
                                 choiceNames = list(tr("saving"), tr("injection"))))),
        fluidRow(
          column(3, checkboxGroupInput(ns("verdict"), tr("Verdict"), inline = TRUE, choiceValues = c("pass", "fail", "none"),
                                       choiceNames = list(tr("PASS"), tr("FAIL"), tr("undecided")))),
          column(2, selectizeInput(ns("analyst"), tr("Analyst"), choices = all, options = list(create = TRUE))),
          column(2, selectInput(ns("instrument"), tr("Instrument"), choices = all)),
          column(2, selectInput(ns("test_mix"), tr("Test mix"), choices = all)),
          column(3, selectInput(ns("method_version"), tr("Method version"), choices = all))),
        fluidRow(
          column(12,
                 div(style = "display: flex; gap: 18px; align-items: center; flex-wrap: wrap;",
                     checkboxInput(ns("current_only"), tr("Current analyses only"), value = TRUE),
                     checkboxInput(ns("unlinked"), tr("Not linked only"), value = FALSE),
                     checkboxInput(ns("one_off"), tr("One-off specification only"), value = FALSE),
                     btn("key_metrics", "Key metrics...", "sliders"),
                     uiOutput(ns("key_metrics_label"), inline = TRUE),
                     uiOutput(ns("help"), inline = TRUE))))),
    uiOutput(ns("ro_note")),
    div(class = "lcqc-db-hist-actions", style = "margin: 6px 0;",
        btn("open", "Open", "folder-open", "btn-primary btn-sm"),
        btn("overlay", "Overlay", "layer-group"),
        btn("compare", "Compare", "table-columns"),
        btn("trend", "Trend", "chart-line"),
        btn("tm_params", "Test-mix parameters", "flask"),
        # (the edit buttons are drawn by the server: greyed out with the reason on a read-only database)
        uiOutput(ns("write_buttons"), inline = TRUE),
        btn("download_lcqc_prep", "Download .lcqc", "download"),
        div(style = "display: none;", downloadButton(ns("download_lcqc"), "download")),
        downloadButton(ns("export_table"), tr("Export table (CSV)"), class = "btn-default btn-sm"),
        downloadButton(ns("export_results"), tr("Export results (CSV)"), class = "btn-default btn-sm"),
        db_lims_button(ns("lims"), tr),
        btn("trace_report", "Trace report", "route"),
        btn("import_old", "Import older analyses...", "file-import")),
    # (Phase 3: replicate statistics, evaluations, flags, specification, certificates; drawn by the server, greyed out
    # with the reason on a read-only database, the upgrade note on a database of LCQC 1.3)
    div(class = "lcqc-db-hist-actions", style = "margin: 0 0 6px 0;", uiOutput(ns("p3_buttons"), inline = TRUE)),
    uiOutput(ns("summary")),
    DT::DTOutput(ns("table"))
  )
}
