# ui_modules/db_stored_ui.R
#
# The stored-results page of a batch-made analysis (format 2; design/phase3_certificates_spec.md 3.4) is a dialog
# shown by server_modules/db_stored_server.R from anywhere (Database > Analyses, the batch review, Save/load). This
# shared-module slot (LCQC_DB_SHARED, contract C5) only brings its styles.

db_stored_ui <- function(id, i18n) {
  tags$style(HTML(paste0(
    ".lcqc-f2 .lcqc-f2-head { display: grid; grid-template-columns: repeat(auto-fill, minmax(260px, 1fr)); gap: 2px 16px; margin: 6px 0 8px; }",
    ".lcqc-f2 .lcqc-f2-k { color: #666; }",
    ".lcqc-f2 .lcqc-f2-flags { margin-bottom: 6px; }",
    ".lcqc-f2 details { margin-top: 6px; }"
  )))
}
