# server_modules/status_bar_server.R
status_bar_server <- function(id, input, output, session, sync, i18n, click = NULL) {

  # Phase 3 (root input/output/session): Run all steps (utils/db_engine_run.R; 'click' presses a button, for tests) and
  # the badge of the background jobs (utils/db_jobs.R), when their files are loaded
  if (exists("run_all_steps_server", mode = "function")) run_all_steps_server(input, output, session, sync, i18n, click = click)
  if (exists("db_job_badge_server", mode = "function")) db_job_badge_server(input, output, session, i18n = i18n)

  moduleServer(
    id,
    function(input, output, session) {
      output$current_file_name <- renderText({
        req(sync$status_bar$file_name) # Ensure reactive value is available
        sync$status_bar$file_name
      })

      output$current_settings_name <- renderText({
        req(sync$settings$name) # Ensure reactive value is available
        sync$settings$name
      })
    }
  )
}
