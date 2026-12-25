# ui_modules/db_method_editor_ui.R
#
# The method editor (design/phase3_certificates_spec.md 6.3; WP5 unit U-METHOD): the Peaks, Specifications and
# Certificate sections of the method version chosen on Database > Products & methods > Test methods. The server
# (server_modules/db_method_editor_server.R) renders everything into ns("body"): nothing is shown until a version is
# chosen.

db_method_editor_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(db_meth_css(), uiOutput(ns("body")), uiOutput(ns("marks")))
}

# The editor's own styles (each unit ships its CSS inside its UI; nothing is added to style.css).
db_meth_css <- function() {
  tags$style(HTML(paste(
    ".lcqc-meth { margin-top: 10px; border-top: 1px solid #ddd; padding-top: 8px; }",
    ".lcqc-meth-scroll { overflow-x: auto; max-width: 100%; }",
    ".lcqc-meth-grid { border-collapse: collapse; font-size: 12px; }",
    ".lcqc-meth-grid th { font-weight: 600; padding: 2px 4px; white-space: nowrap; border-bottom: 1px solid #ccc; }",
    ".lcqc-meth-grid td { padding: 1px 2px; vertical-align: middle; }",
    ".lcqc-meth-grid .form-group { margin: 0; }",
    ".lcqc-meth-grid .checkbox { margin: 0; text-align: center; }",
    ".lcqc-meth-grid input.form-control, .lcqc-meth-grid select.form-control { height: 26px; padding: 2px 4px; font-size: 12px; }",
    ".lcqc-meth-grid .lcqc-meth-num input { width: 72px; }",
    ".lcqc-meth-grid .lcqc-meth-seq input { width: 50px; }",
    ".lcqc-meth-grid .lcqc-meth-txt input { min-width: 110px; }",
    ".lcqc-meth-del { color: #a94442; background: none; border: none; padding: 0 4px; }",
    ".lcqc-meth-problems { font-size: 12px; margin: 6px 0; }",
    ".lcqc-meth-problems .lcqc-meth-err { color: #a94442; }",
    ".lcqc-meth-problems .lcqc-meth-warn { color: #8a6d3b; }",
    ".lcqc-meth-note { font-size: 12px; color: #666; margin: 4px 0; }",
    ".lcqc-meth-pass { color: #3c763d; font-weight: 600; }",
    ".lcqc-meth-fail { color: #a94442; font-weight: 600; }",
    sep = "\n")))
}
