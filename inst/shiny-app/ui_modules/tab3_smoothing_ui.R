# ui/tab3_smoothing_ui.R
smoothing_ui <- function(id, config, i18n) {
  ns <- NS(id)
  fluidPage(
    sidebarPanel(
      width = 3,

      # Display the tab title and HELP icon
      div(id = "tab3_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Smoothing"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab3_HELP"), inline = TRUE)),

      tabsetPanel(
        id = "smooting_options",
        tabPanel(
          value = "tab3_panel_basic",
          title = i18n$t("Basic"),
          div(
            id = ns("signal_smoothing_method_div"),
            uiOutput(ns("signal_smoothing_method_ui"))
          ),
          div(
            id = ns("deriv_smoothing_method_div"),
            uiOutput(ns("deriv_smoothing_method_ui"))
          ),
          div(
            id = ns("apply_smoothing_div"),
            # Button for "None" method. This 'Skip' button is the only
            # element with the input's id (it is never disabled); the
            # 'Apply Smoothing' buttons and the Advanced tab's copies click
            # it (two buttons with one id clashed).
            conditionalPanel(
              condition = "input['smoothing-signal_smoothing_method'] == 'None'",
              actionButton(ns("apply_smoothing"), i18n$t("Skip"))
            ),
            # Button for other methods — wrapped in a div with a stable ID
            # so the server can toggle its disabled state independently
            # of the Skip button (Task 7: disable Apply when range checks
            # fail, but always allow Skip).
            conditionalPanel(
              condition = "input['smoothing-signal_smoothing_method'] != 'None'",
              div(
                id = ns("apply_smoothing_basic_wrapper"),
                lcqc_click_copy(ns("apply_smoothing"), i18n$t("Apply Smoothing"), icon = icon("play"), class = "btn-primary")
              )
            )
          )
        ),
        tabPanel(
          value = "tab3_panel_advanced",
          title = i18n$t("Advanced"),
          div(
            id = ns("selected_smoothing_method_div"),
            fluidRow(
              column(width = 12, tags$b(i18n$t("Current Signal Smoothing Method:"))),
              column(width = 12, textOutput(ns("selected_signal_smoothing_method")))
            ),
            fluidRow(
              column(width = 12, tags$b(i18n$t("Current Derivative Smoothing Method:"))),
              column(width = 12, textOutput(ns("selected_deriv_smoothing_method")))
            )
          ),
          div(id = ns("basic_auto_smoothing_div"), uiOutput(ns("basic_auto_smoothing_ui"))),
          conditionalPanel(
            condition = "!input['smoothing-basic_auto_smoothing']",
            div(
              id = ns("manual_smoothing_div"),
              # Task 7: range-checked points + passes (manual mode).
              # Static bounds are baked into the HTML constraints; the
              # server module passes a reactive max for smoothing_pts so
              # the upper bound tracks chromatogram length.
              uiOutput(ns("smoothing_pts_ui")),
              uiOutput(ns("smoothing_passes_ui"))
            )
          ),
          conditionalPanel(
            condition = "input['smoothing-basic_auto_smoothing']",
            div(
              id = ns("auto_smoothing_div"),
              # Task 7: range-checked starting points + passes (auto mode).
              uiOutput(ns("start_smooth_pts_ui")),
              uiOutput(ns("start_smooth_passes_ui"))
            )
          ),
          div(
            id = ns("apply_smoothing_advanced_div"),
            # Button for "None" method
            conditionalPanel(
              condition = "input['smoothing-signal_smoothing_method'] == 'None'",
              lcqc_click_copy(ns("apply_smoothing"), i18n$t("Skip"))
            ),
            # Button for other methods — wrapped for selective disable
            # (Task 7: see basic-tab comment).
            conditionalPanel(
              condition = "input['smoothing-signal_smoothing_method'] != 'None'",
              div(
                id = ns("apply_smoothing_advanced_wrapper"),
                lcqc_click_copy(ns("apply_smoothing"), i18n$t("Apply Smoothing"), icon = icon("play"), class = "btn-primary")
              )
            )
          )
        )
      )
    ),
    mainPanel(
      width = 9,
      # Output area. Empty-state placeholder is shown until the user
      # has clicked Apply Smoothing (or Skip — both flip
      # sync$smoothing$completed). Flag is flipped in the click
      # path, not inside renderPlotly — see tab2 for the rationale.
      conditionalPanel(condition = "!output.tab3_ready", ns = ns,
        empty_state_div("chart-area",
          i18n$t("Output data will appear here"),
          i18n$t("Click \"Apply Smoothing\" to generate output."))),
      conditionalPanel(condition = "output.tab3_ready", ns = ns,
        plotlyOutput(ns("smoothing_plot")))
    )
  )
}
