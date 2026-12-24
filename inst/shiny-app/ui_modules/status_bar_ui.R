# ui_modules/status_bar_ui.R
status_bar_ui <- function(id,i18n) {
  ns <- NS(id) # Create a namespace function

  div(
    id = "status_bar_div", # ID for intro.js targeting (not namespaced)
    class = "status-bar", # Add a CSS class for styling
    fluidRow(align = "left",
      column(12,
             div(class = "status-item",
                 icon("file-alt"), # Icon
                 tags$span(style="margin-left:5px", class = "status-subtitle", i18n$t("Current File:")), # Subtitle
                 # (the output inside carries the id; the span has none)
                 tags$span(class = "status-value",style="font-weight: bold;color:#2c8a4a", uiOutput(ns("current_file_name"), inline = TRUE)), # Value
                 # Database (Phase 2): the column chip (rendered by the link module) and the database dot
                 # (db_status_dot_server() in server_modules/db_server.R). Root-level ids, not namespaced:
                 # rendered with the app's own output. Empty when no database is configured.
                 uiOutput("db_chip", inline = TRUE),
                 uiOutput("db_dot", inline = TRUE),
                 # Phase 3: Run all steps (utils/db_engine_run.R) and the background jobs badge (utils/db_jobs.R).
                 # Root-level ids, as the chip and the dot.
                 uiOutput("lcqc_run_all", inline = TRUE),
                 uiOutput("db_job_badge", inline = TRUE)
             )
      ),
      column(12,
             div(class = "status-item",
                 icon("cogs"), # Icon
                 tags$span(style="margin-left:5px", class = "status-subtitle", i18n$t("Loaded Settings:")), # Subtitle
                 tags$span(style="font-weight: bold;color:#2c8a4a", class = "status-value", uiOutput(ns("current_settings_name"), inline = TRUE)) # Value
             )
      )
    )
  )
}
