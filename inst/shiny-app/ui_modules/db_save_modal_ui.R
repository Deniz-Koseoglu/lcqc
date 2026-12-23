# ui_modules/db_save_modal_ui.R
#
# The "Save to database" dialog (design/phase2_database_spec.md 4.4): column, relation, method, instrument, test mix,
# analyst, key results with the tab-9 specification texts, verdict, attachment, purpose, comment, warnings. The parts
# that depend on the database's answer (column facts, a new column's fields, relation, method, warnings) are outputs of
# server_modules/db_save_server.R; the rest are plain inputs, so a new answer never clears what the user chose.
#
#   db_save_modal(ns, tr, x)   x: list(serial, verdict, purpose, comment, analyst, analysts, instruments (named
#                              choices), instrument, test_mixes, test_mix, report (list(path, at)), attach, results
#                              (data.frame), specs (named character), outbox_only, outbox_reason, no_outbox, entry)
#   db_save_results_table(summary)   the key results per peak: tR, N (USP), Tf, Rs (USP)

db_save_results_table <- function(summary) {
  pk <- summary$peaks
  if (!NROW(pk)) return(NULL)
  rs <- summary$results
  val <- function(metric, p, pair = FALSE) {
    r <- rs[rs$metric == metric & (if (pair) rs$peak2_no == p else rs$peak_no == p & rs$peak2_no == 0L), , drop = FALSE]
    if (!NROW(r) || is.na(r$value[1])) NA_real_ else r$value[1]
  }
  out <- data.frame(
    peak = ifelse(is.na(pk$peak_name) | !nzchar(pk$peak_name), as.character(pk$peak_no), paste0(pk$peak_no, " ", pk$peak_name)),
    rt = round(pk$rt, 3),
    N_USP = vapply(pk$peak_no, function(p) val("N_USP", p), numeric(1)),
    Tf = vapply(pk$peak_no, function(p) val("Tf", p), numeric(1)),
    Rs_USP = vapply(pk$peak_no, function(p) val("Rs_USP", p, pair = TRUE), numeric(1)),
    stringsAsFactors = FALSE)
  out
}

.db_fmt <- function(x, digits = 3) {
  ifelse(is.na(x), "\u2014", formatC(signif(x, digits + 2), format = "fg", digits = digits + 2, big.mark = " "))
}

db_save_modal <- function(ns, tr, x) {
  res <- x$results
  results_ui <- if (NROW(res)) {
    tags$table(class = "table table-condensed", style = "font-size: 12px; margin-bottom: 4px;",
      tags$thead(tags$tr(tags$th(tr("Peak")), tags$th("tR"), tags$th("N (USP)"), tags$th("Tf"), tags$th("Rs (USP)"))),
      tags$tbody(lapply(seq_len(nrow(res)), function(i) tags$tr(
        tags$td(res$peak[i]), tags$td(.db_fmt(res$rt[i])), tags$td(.db_fmt(round(res$N_USP[i]), 0)),
        tags$td(.db_fmt(res$Tf[i], 2)), tags$td(.db_fmt(res$Rs_USP[i], 2))))))
  } else tags$p(style = "color: #777;", tr("No results: the performance metrics (tab 8) were not calculated."))
  specs <- x$specs
  specs_ui <- if (length(specs)) tags$p(style = "font-size: 12px; color: #555;", tags$strong(tr("Specification (tab 9):")), " ",
                                        paste(paste0(names(specs), ": ", specs), collapse = "; "))
  rep <- x$report
  form_rows <- list(
    div(class = "lcqc-db-save-row",
        tags$label(tr("Column")),
        div(style = "display: flex; gap: 6px; align-items: center;",
            div(style = "flex: 0 0 240px;", textInput(ns("serial"), NULL, value = x$serial %||% "", width = "100%",
                                                      placeholder = tr("Serial number"))),
            div(style = "flex: 1;", uiOutput(ns("column_facts")))),
        uiOutput(ns("new_column"))),
    if (!isTRUE(x$outbox_only)) div(class = "lcqc-db-save-row", tags$label(tr("Relation")), uiOutput(ns("relation"))),
    if (!isTRUE(x$outbox_only)) div(class = "lcqc-db-save-row", tags$label(tr("Method")), uiOutput(ns("method"))),
    div(class = "lcqc-db-save-row",
        div(style = "display: flex; gap: 10px; flex-wrap: wrap;",
            div(style = "flex: 1 1 200px;",
                selectInput(ns("instrument"), tr("Instrument"), choices = c(stats::setNames("", tr("(none)")), x$instruments),
                            selected = x$instrument %||% "", width = "100%"),
                uiOutput(ns("instrument_mark"))),
            div(style = "flex: 1 1 240px;",
                selectInput(ns("test_mix"), tr("Test mix"), choices = c(stats::setNames("", tr("(none)")), x$test_mixes),
                            selected = x$test_mix %||% "", width = "100%")),
            div(style = "flex: 1 1 200px;",
                selectizeInput(ns("analyst"), tr("Analyst"), choices = x$analysts, selected = x$analyst,
                               options = list(create = TRUE), width = "100%"),
                if (!is.null(x$oper_note)) tags$div(style = "font-size: 11px; color: #8a6d00;", x$oper_note)))),
    div(class = "lcqc-db-save-row", tags$label(tr("Results")), results_ui, specs_ui),
    div(class = "lcqc-db-save-row",
        radioButtons(ns("verdict"), tr("Verdict"), inline = TRUE,
                     choices = stats::setNames(c("pass", "fail", "later"), c(tr("PASS"), tr("FAIL"), tr("Decide later"))),
                     selected = x$verdict %||% "later")),
    if (!is.null(rep)) div(class = "lcqc-db-save-row",
        checkboxInput(ns("attach"), sprintf(tr("Attach the PDF report made in tab 9 at %s"), format(rep$at, "%H:%M")),
                      value = !isFALSE(x$attach))),
    div(class = "lcqc-db-save-row",
        div(style = "display: flex; gap: 10px; flex-wrap: wrap;",
            div(style = "flex: 0 0 220px;",
                selectInput(ns("purpose"), tr("Purpose"), selected = x$purpose %||% "column_test",
                            choices = stats::setNames(c("column_test", "reference", "system_check", "other"),
                                                      c(tr("Column test"), tr("Reference analysis"), tr("System check"), tr("Other purpose"))))),
            div(style = "flex: 1 1 300px;", textAreaInput(ns("comment"), tr("Comment"), value = x$comment %||% "", rows = 2, width = "100%")))),
    div(class = "lcqc-db-save-row", uiOutput(ns("warnings"))),
    uiOutput(ns("status")))
  footer <- tagList(
    modalButton(tr("Cancel")),
    if (!isTRUE(x$no_outbox)) actionButton(ns("to_outbox"), tr("Keep it and save later"), icon = icon("inbox"),
                                           class = if (isTRUE(x$outbox_only)) "btn-primary" else "btn-default"),
    if (isTRUE(x$no_outbox)) downloadButton(ns("download_lcqc"), tr("Download the .lcqc")),
    if (!isTRUE(x$outbox_only)) actionButton(ns("save"), tr("Save"), icon = icon("floppy-disk"), class = "btn-success"))
  modalDialog(
    title = tagList(icon("database"), " ", tr("Save to database"), x$help, if (!is.null(x$entry)) tags$small(style = "color: #777;", " \u00b7 ", tr("from the outbox"))),
    tags$style(HTML(".lcqc-db-save-row { margin-bottom: 8px; } .lcqc-db-save-row > label { display: block; font-weight: bold; }
                     .lcqc-db-warn { padding: 4px 8px; border-radius: 4px; margin-bottom: 4px; }
                     .lcqc-db-warn-red { background: #fdecea; border: 1px solid #f5c2c0; }
                     .lcqc-db-warn-amber { background: #fff8e1; border: 1px solid #ffe08a; }
                     .lcqc-db-warn-info { background: #e8f4fd; border: 1px solid #b6dcf7; }")),
    if (isTRUE(x$outbox_only)) div(class = "lcqc-db-warn lcqc-db-warn-amber", icon("triangle-exclamation"), " ", x$outbox_reason),
    if (isTRUE(x$no_outbox)) div(class = "lcqc-db-warn lcqc-db-warn-info", tr("This computer has no LCQC data folder, so there is no outbox: download the analysis file and save it later.")),
    form_rows,
    footer = footer, size = "l", easyClose = FALSE)
}

# The progress dialog while the analysis is copied into the archive and recorded.
db_save_progress_modal <- function(tr, text) {
  modalDialog(title = tagList(icon("database"), " ", tr("Save to database")),
              tags$p(icon("spinner", class = "fa-spin"), " ", text), footer = NULL, easyClose = FALSE)
}
