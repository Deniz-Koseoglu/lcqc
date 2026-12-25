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
#   db_save_results_ui(tr, x)  those results with the tab-9 specification texts (the dialog of LCQC 1.3.0)
#   db_save_spec_ui(ns, tr, ev, lang, edit_button)   the specification table of a test with specifications (Phase 3,
#                              6.5), with the automatic verdict, the flags and their detail (db_flag_detail_text())
#   db_save_spec_edit_ui(ns, tr, base, vals, lang, error)   the editable table of "Change specification..." (Q11)
# The results area, the edited-peaks line, the retest reason, back pressure, acknowledgements, the verdict note and
# "Request a certificate after saving" are outputs of the server (they follow lcqc_db_record_check()).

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

# The key results as in LCQC 1.3.0 (no specifications): the per-peak table and the tab-9 specification texts.
db_save_results_ui <- function(tr, x) {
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
  tagList(results_ui, specs_ui)
}

# The specification table of the Save dialog (Phase 3, 6.5): one row per specification applied (analyte, parameter,
# specification, value as printed, result, problem), the automatic verdict above it and the flags with their detail
# below. ev: lcqc_db_record_check()$evaluation; lang: "en", "ru" or "tr"; edit_button: show "Change specification...".
db_save_spec_ui <- function(ns, tr, ev, lang = "en", edit_button = TRUE) {
  sp <- ev$applied
  res <- ev$results
  if (!is.data.frame(sp)) sp <- data.frame()
  rows <- lapply(seq_len(NROW(res)), function(i) {
    s <- sp[match(res$spec_uid[i], sp$uid), , drop = FALSE]
    metric <- s$metric %||% NA_character_
    analyte <- if (identical(s$scope, "pair") && !is.na(s$peak2_name %||% NA)) paste0(s$peak_name, " / ", s$peak2_name)
               else if (!is.na(s$peak_name %||% NA)) s$peak_name else tr("Column")
    par <- if (!is.na(s$label %||% NA) && nzchar(s$label)) s$label else db_lbl(lang, "metric", metric)
    spec_txt <- if (NROW(s)) tryCatch(lcqc::lcqc_spec_format(s, lang = lang), error = function(e) "") else ""
    unit <- if (!is.na(s$unit %||% NA)) paste0(" ", db_lbl(lang, "unit", s$unit)) else ""
    pass <- res$pass[i]
    info <- identical(s$severity, "info")
    result <- if (is.na(pass)) "\u2014" else db_lbl(lang, "auto_verdict", if (isTRUE(pass == 1)) "pass" else "fail")
    if (info) result <- paste0(result, " (", tr("information only"), ")")
    prob <- if (!is.na(res$problem[i])) db_lbl(lang, "spec_problem", res$problem[i]) else ""
    tags$tr(`data-uid` = res$spec_uid[i], `data-pass` = if (is.na(pass)) "NA" else as.character(pass),
            style = if (info) "color: #777;" else if (isTRUE(pass == 0)) "color: #b71c1c;" else NULL,
            tags$td(analyte), tags$td(par), tags$td(spec_txt),
            tags$td(if (is.na(res$value_printed[i])) "\u2014" else paste0(res$value_printed[i], unit)),
            tags$td(result), tags$td(prob))
  })
  av <- ev$auto_verdict %||% NA_character_
  col <- switch(av, pass = "#2e7d32", fail = "#b71c1c", "#8a6d00")
  flags <- as.character(unlist(ev$flags))
  flags_ui <- if (length(flags)) {
    blocking <- db_flag_blocking(flags)
    tags$ul(class = "lcqc-db-save-flags", style = "font-size: 12px; margin: 4px 0; padding-left: 18px;",
            lapply(seq_along(flags), function(i) {
              base <- sub(":.*$", "", flags[i])
              det <- db_flag_detail_text(base, ev$flag_detail, lang)
              tags$li(`data-flag` = flags[i], title = db_lbl(lang, "flag_help", base),
                      if (blocking[i]) icon("triangle-exclamation", style = "color: #8a6d00;") else icon("circle-info", style = "color: #777;"),
                      " ", db_flag_text(flags[i], lang),
                      if (length(det)) tags$div(class = "lcqc-db-save-flag-detail", style = "color: #555; white-space: pre-line;",
                                                paste(det, collapse = "\n")))
            }))
  }
  tagList(
    tags$div(class = "lcqc-db-save-auto", `data-verdict` = av, style = "font-size: 12px; margin-bottom: 4px;",
             tags$strong(tr("Automatic verdict:")), " ",
             tags$span(style = paste0("font-weight: bold; color: ", col, ";"), db_lbl(lang, "auto_verdict", av)),
             if (identical(ev$spec_source, "one_off")) tags$span(style = "color: #8a6d00;", " \u00b7 ", tr("changed specification")),
             if (isTRUE(edit_button)) actionButton(ns("spec_change"), tr("Change specification\u2026"), class = "btn-xs",
                                                   style = "margin-left: 8px;")),
    tags$table(class = "table table-condensed lcqc-db-save-specs", style = "font-size: 12px; margin-bottom: 4px;",
               tags$thead(tags$tr(tags$th(tr("Analyte")), tags$th(tr("Parameter")), tags$th(tr("Specification")),
                                  tags$th(tr("Value")), tags$th(tr("Result")), tags$th(tr("Problem")))),
               tags$tbody(rows)),
    flags_ui)
}

# The editable specification table of "Change specification..." (Q11): limits, decimals and use (release,
# information only, off) per row of the version's set; ids spec_<lo|hi|dec|use>_<gen>_<i> (gen: the dialog).
# base: the version's specifications (evaluation$applied of the version); vals: the values to show (list by id).
db_save_spec_edit_ui <- function(ns, tr, base, vals = list(), lang = "en", error = NULL, gen = 1L) {
  use_ch <- stats::setNames(c("release", "info", "off"), c(tr("Release"), tr("Information only"), tr("Off")))
  v <- function(id, default) { x <- vals[[id]]; if (is.null(x)) default else x }
  sid <- function(kind, i) paste0("spec_", kind, "_", gen, "_", i)
  tagList(
    tags$p(style = "font-size: 12px; margin: 6px 0 2px;", tags$strong(tr("Change specification")), " \u00b7 ",
           tr("The test is evaluated again at once against the changed specification.")),
    tags$table(class = "table table-condensed lcqc-db-save-spec-edit", `data-gen` = gen, style = "font-size: 12px; margin-bottom: 4px;",
               tags$thead(tags$tr(tags$th(tr("Analyte")), tags$th(tr("Parameter")), tags$th(tr("Lower limit")),
                                  tags$th(tr("Upper limit")), tags$th(tr("Decimals")), tags$th(tr("Use")))),
               tags$tbody(lapply(seq_len(NROW(base)), function(i) {
                 s <- base[i, , drop = FALSE]
                 analyte <- if (!is.na(s$peak2_name %||% NA)) paste0(s$peak_name, " / ", s$peak2_name)
                            else if (!is.na(s$peak_name %||% NA)) s$peak_name else tr("Column")
                 tags$tr(`data-uid` = s$uid,
                         tags$td(analyte), tags$td(db_lbl(lang, "metric", s$metric)),
                         tags$td(numericInput(ns(sid("lo", i)), NULL, value = v(sid("lo", i), s$lower), width = "100px")),
                         tags$td(numericInput(ns(sid("hi", i)), NULL, value = v(sid("hi", i), s$upper), width = "100px")),
                         tags$td(numericInput(ns(sid("dec", i)), NULL, value = v(sid("dec", i), s$decimals),
                                              min = 0, max = 6, step = 1, width = "70px")),
                         tags$td(selectInput(ns(sid("use", i)), NULL, choices = use_ch,
                                             selected = v(sid("use", i), if (identical(s$severity, "info")) "info" else "release"),
                                             width = "150px")))
               }))),
    if (!is.null(error)) div(class = "lcqc-db-warn lcqc-db-warn-red", icon("circle-xmark"), " ", error),
    radioButtons(ns("spec_save"), NULL, inline = TRUE, selected = v("spec_save", "one_off"),
                 choices = stats::setNames(c("one_off", "version"), c(tr("Use for this column only"), tr("Save as new specification")))),
    textInput(ns("spec_reason"), tr("Reason (one-off specification) or change note (new specification)"),
              value = v("spec_reason", ""), width = "100%"),
    actionButton(ns("spec_cancel"), tr("Back to the method's specification"), class = "btn-xs"))
}

db_save_modal <- function(ns, tr, x) {
  rep <- x$report
  form_rows <- list(
    div(class = "lcqc-db-save-row",
        tags$label(tr("Column")),
        div(style = "display: flex; gap: 6px; align-items: center;",
            div(style = "flex: 0 0 240px;", textInput(ns("serial"), NULL, value = x$serial %||% "", width = "100%",
                                                      placeholder = tr("Serial number"))),
            div(style = "flex: 1;", uiOutput(ns("column_facts")))),
        uiOutput(ns("new_column"))),
    if (!isTRUE(x$outbox_only)) div(class = "lcqc-db-save-row", tags$label(tr("Relation")), uiOutput(ns("relation")),
                                    uiOutput(ns("retest"))),
    if (!isTRUE(x$outbox_only)) div(class = "lcqc-db-save-row", tags$label(tr("Method")), uiOutput(ns("method"))),
    div(class = "lcqc-db-save-row", uiOutput(ns("edits"))),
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
    div(class = "lcqc-db-save-row", tags$label(tr("Results")), uiOutput(ns("results")), uiOutput(ns("spec_edit")),
        uiOutput(ns("bp")), uiOutput(ns("acks"))),
    div(class = "lcqc-db-save-row",
        radioButtons(ns("verdict"), tr("Verdict"), inline = TRUE,
                     choices = stats::setNames(c("pass", "fail", "later"), c(tr("PASS"), tr("FAIL"), tr("Decide later"))),
                     selected = x$verdict %||% "later"),
        uiOutput(ns("verdict_note"))),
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
    if (!isTRUE(x$outbox_only)) div(class = "lcqc-db-save-row", uiOutput(ns("request"))),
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
