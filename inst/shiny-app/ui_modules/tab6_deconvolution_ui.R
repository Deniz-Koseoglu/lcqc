# ui_modules/tab6_deconvolution_ui.R

deconvolution_ui <- function(id, config,i18n) {
  ns <- NS(id)
  fluidPage(
    sidebarPanel(
      width = 3,

      # Display the tab title and HELP icon
      div(id = "tab6_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Deconvolution"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab6_HELP"), inline = TRUE)),

      tabsetPanel(
        id = ns("deconvolution_options"),
        tabPanel(
          value = "tab6_panel_basic",
          title = i18n$t("Basics"),
          div(
            id = ns("deconvolution_method_div"),
            uiOutput(ns("deconvolution_method_ui"))
          ),
          div(
            id = ns("auto_crit_width2_div"),
            uiOutput(ns("auto_crit_width_decon_ui"))
          ),
          conditionalPanel(
            condition = "!input['deconvolution-auto_crit_width_decon']",
            div(
              id = ns("manual_width_decon_div"),
              # Task 19 prep: same refactor as Integration Critical Width.
              # textInput -> range_badge_input. The "auto" string is
              # redundant since the auto_crit_width_decon checkbox above
              # already covers that case.
              uiOutput(ns("manual_width_decon_ui"))
            )
          ),
          div(
            id = ns("deconvolution_modres_div"),
            uiOutput(ns("deconvolution_modres_ui"))
          ),
          # Peaks to deconvolve: the same read-only box and buttons as the
          # Peaks of Peak Symmetry (tab 7); the server fills the box.
          div(
            id = ns("deconvolution_peaks_div"),
            uiOutput(ns("deconvolution_peaks_ui"))
          ),
          div(
            id = ns("deconvolution_peaks_btn_div"),
            div(
              style = "display: flex; gap: 6px; margin-bottom: 10px;",
              actionButton(ns("deconvolution_peaks_modal_btn"),
                           i18n$t("Visual Select"),
                           icon = icon("list-ul"),
                           class = "btn-sm btn-success",
                           style = "flex: 1;"),
              actionButton(ns("deconvolution_peaks_all_btn"),
                           i18n$t("Include all peaks"),
                           icon = icon("check-double"),
                           class = "btn-sm btn-success",
                           style = "flex: 1;")
            )
          ),
          div(
            id = ns("apply_deconvolution_basic_div"),
            # Wrapped in a stable-ID div so the server can toggle the
            # button's disabled state when range checks fail.
            div(
              id = ns("apply_deconvolution_basic_wrapper"),
              actionButton(ns("apply_deconvolution"), i18n$t("Apply Deconvolution"), icon = icon("play"), class = "btn-primary")
            ),
            # (estimated run time of the chosen peaks, models and methods)
            uiOutput(ns("deconvolution_time_estimate")),
            uiOutput(ns("deconvolution_no_peaks_info"))
          )
        ),
        tabPanel(
          value = "tab6_panel_advanced",
          title = i18n$t("Advanced"),
          div(
            id = ns("selected_deconvolution_method_display_div"),
            fluidRow(
              column(width = 12, tags$b(i18n$t("Selected Method:"))),
              column(width = 12, textOutput(ns("selected_deconvolution_method_display")))
            )
          ),
          hr(),
          div(
            id = ns("deconvolution_optmet_div"),
            uiOutput(ns("deconvolution_optmet_ui"))
          ),
          div(
            id = ns("deconvolution_reprs_emg_div"),
            uiOutput(ns("deconvolution_reprs_emg_ui"))
          ),
          div(
            id = ns("apply_deconvolution_advanced_div"),
            # Wrapped in a stable-ID div so the server can toggle the
            # button's disabled state when range checks fail.
            # A second copy of the Basic tab's button: it clicks that button
            # (one input per id; two buttons with one id clashed).
            div(
              id = ns("apply_deconvolution_advanced_wrapper"),
              lcqc_click_copy(ns("apply_deconvolution"), i18n$t("Apply Deconvolution"), icon = icon("play"), class = "btn-primary")
            ),
            uiOutput(ns("deconvolution_time_estimate_adv"))
          )
        )
      )
    ),
    mainPanel(
      width = 9,
      # Output sub-tab area gated by sync$deconvolution$completed via
      # the output flag tab6_ready. See tab4 module for the rationale.
      tabsetPanel(
        id = ns("deconvolution_output_display"),
        tabPanel(i18n$t("Plots"),
          conditionalPanel(condition = "!output.tab6_ready", ns = ns,
            empty_state_div("chart-area",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Deconvolution\" to generate output."))),
          conditionalPanel(condition = "output.tab6_ready", ns = ns,
            # Modeled Groups plot
            plotlyOutput(ns("deconvolution_plot1")),
            # Spacing between plots
            div(style = "margin-top: 20px;"),
            # Modeled Peaks plot
            plotlyOutput(ns("deconvolution_plot2")))
        ),
        tabPanel(i18n$t("Results Table"),
          conditionalPanel(condition = "!output.tab6_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Deconvolution\" to generate output."))),
          conditionalPanel(condition = "output.tab6_ready", ns = ns,
            DT::dataTableOutput(ns("deconvolution_results_table")))
        ),
        tabPanel(i18n$t("Summary"),
          conditionalPanel(condition = "!output.tab6_ready", ns = ns,
            empty_state_div("file-alt",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Deconvolution\" to generate output."))),
          conditionalPanel(condition = "output.tab6_ready", ns = ns,
            htmlOutput(ns("deconvolution_information_text")))
        )
      )
    )
  )
}
