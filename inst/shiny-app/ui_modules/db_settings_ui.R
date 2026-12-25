# ui_modules/db_settings_ui.R
#
# Database > Settings (design/phase2_database_spec.md 3.3-3.7, 4.10): where the database is and its state, sizes and
# counts, snapshots and their lock time, checks, the lock probe; Change, Create, Upgrade, Copy and use the copy,
# backups (second target, interval, "IT backs up this folder", Back up now, Restore), integrity checks, the outbox,
# this computer's settings (your name in records, "used from this PC only", Continue anyway) and Disconnect.
# Phase 3 (WP5 unit U-TPL): the Certificates card (number formats with the next number, company time zone, "always a
# second person", "instrument qualification required", default template, signatory register, lapsed and open numbers)
# and the batch preferences of this computer (working folder, workers).
# Phase 6 (unit E2): the LIMS export card (default format, separator, byte order mark of this computer;
# utils/db_lims_export.R).

db_settings_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(
    db_pages_css(),
    div(class = "lcqc-db-toolbar", uiOutput(ns("help"), inline = TRUE)),
    uiOutput(ns("ro_note")),
    div(class = "lcqc-db-card", uiOutput(ns("info"))),
    div(class = "lcqc-db-card", uiOutput(ns("backup"))),
    div(class = "lcqc-db-card", uiOutput(ns("check"))),
    div(class = "lcqc-db-card", uiOutput(ns("outbox"))),
    div(class = "lcqc-db-card", uiOutput(ns("cert"))),
    div(class = "lcqc-db-card", uiOutput(ns("batch_prefs"))),
    div(class = "lcqc-db-card", uiOutput(ns("lims"))),
    div(class = "lcqc-db-card", uiOutput(ns("pc")))
  )
}
