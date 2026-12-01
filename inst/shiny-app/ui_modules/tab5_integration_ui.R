# ui_modules/tab5_integration_ui.R
integration_ui <- function(id, config, i18n) {
  ns <- NS(id)
  fluidPage(
    shinyjs::useShinyjs(),
    sidebarPanel(
      width = 3,

      # Display the tab title and HELP icon
      div(id = "tab5_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Integration"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab5_HELP"), inline = TRUE)),

      tabsetPanel(
        id = ns("integration_options"),
        tabPanel(
          value = "tab5_panel_basic",
          title = i18n$t("Basic"),
          div(
            id = ns("integration_method_div"),
            uiOutput(ns("integration_method_ui"))
          ),
          div(
            id = ns("auto_crit_width_div"),
            uiOutput(ns("auto_crit_width_int_ui"))
          ),
          conditionalPanel(
            condition = "!input['integration-auto_crit_width_int']",
            div(
              id = ns("manual_width_int_div"),
              # Task 18b: converted from textInput to range_badge_input.
              # The previous textInput accepted either a number or the
              # literal string "auto" — but "auto" is already covered
              # by the auto_crit_width_int checkbox above, so accepting
              # the string here was redundant. Upper bound is reactive
              # (floor(N/5) where N = chromatogram length). allow_na is
              # FALSE: the user explicitly opted out of auto, so they
              # need to enter a number.
              uiOutput(ns("manual_width_int_ui"))
            )
          ),
          div(
            id = ns("apply_integration_basic_div"),
            # Task 18: wrapped in a stable-ID div so the server can
            # toggle the button's disabled state when range checks fail.
            div(
              id = ns("apply_integration_basic_wrapper"),
              actionButton(ns("apply_integration"), i18n$t("Apply Integration"), icon = icon("play"), class = "btn-primary")
            )
          )
        ),
        tabPanel(
          value = "tab5_panel_advanced",
          title = i18n$t("Advanced"),
          div(
            id = ns("selected_integration_method_div"),
            fluidRow(
              column(width = 12, tags$b(i18n$t("Current Method:"))),
              column(width = 12, textOutput(ns("selected_integration_method")))
            )
          ),
          hr(),
          div(
            id = ns("integration_skim_div"),
            # Task 18: range badge + tooltip. allow_na = TRUE since the
            # value is irrelevant for pdrop integration; only used by
            # tskim/exskim/gskim methods. Step set fine enough to allow
            # sub-integer thresholds, since the bound is 0.001.
            uiOutput(ns("integration_skim_ui"))
          ),
          div(
            id = ns("integration_dyson_div"),
            # Task 18: range badge + tooltip. allow_na = TRUE — same
            # rationale as skim.
            uiOutput(ns("integration_dyson_ui"))
          ),
          div(
            id = ns("apply_integration_advanced_div"),
            # Task 18: wrapped in a stable-ID div so the server can
            # toggle the button's disabled state when range checks fail.
            # A second copy of the Basic tab's button: it clicks that button
            # (one input per id; two buttons with one id clashed).
            div(
              id = ns("apply_integration_advanced_wrapper"),
              lcqc_click_copy(ns("apply_integration"), i18n$t("Apply Integration"), icon = icon("play"), class = "btn-primary")
            )
          )
        )
      )
    ),
    mainPanel(
      width = 9,
      # Output sub-tab area gated by sync$integration$completed via the
      # output flag tab5_ready. See the tab4 module for the rationale.
      tabsetPanel(
        id = ns("integration_output_display"),
        tabPanel(i18n$t("Integration Plot"),
          conditionalPanel(condition = "!output.tab5_ready", ns = ns,
            empty_state_div("chart-area",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Integration\" to generate output."))),
          conditionalPanel(condition = "output.tab5_ready", ns = ns,
            plotlyOutput(ns("integration_plot")))
        ),
        tabPanel(i18n$t("Results Table"),
          conditionalPanel(condition = "!output.tab5_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Integration\" to generate output."))),
          conditionalPanel(condition = "output.tab5_ready", ns = ns,
            DT::dataTableOutput(ns("integration_results_table")))
        ),
        tabPanel(i18n$t("Summary"),
          conditionalPanel(condition = "!output.tab5_ready", ns = ns,
            empty_state_div("file-alt",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Integration\" to generate output."))),
          conditionalPanel(condition = "output.tab5_ready", ns = ns,
            htmlOutput(ns("integration_information_text")))
        )
      )
    )
  )
}
