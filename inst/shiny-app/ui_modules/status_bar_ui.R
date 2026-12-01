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
                 tags$span(class = "status-value",style="font-weight: bold;color:#2c8a4a", uiOutput(ns("current_file_name"), inline = TRUE)) # Value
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
