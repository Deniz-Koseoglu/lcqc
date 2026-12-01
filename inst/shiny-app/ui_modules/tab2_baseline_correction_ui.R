baseline_correction_ui <- function(id, config, i18n) {
  ns <- NS(id)
  fluidPage(
    sidebarPanel(
      width = 3,

      # Display the tab title and HELP icon
      div(id = "tab2_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Baseline Correction"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab2_HELP"), inline = TRUE)),

      tabsetPanel(
        id = "baseline_options",
        tabPanel(
          value = "tab1_panel_basic",
          title = i18n$t("Basics"),
          div(
            id = ns("baseline_method_div"),
            uiOutput(ns("baseline_method_ui"))
          ),
          div(
            id = ns("calculate_baseline_div"),
            # Button for "None" method. The 'Calculate Baseline' button below
            # is the only element with the input's id; 'Skip' and the copies
            # in the Advanced tab click it (two buttons with one id clashed).
            conditionalPanel(
              condition = "input['baseline-baseline_method'] == 'None'",
              lcqc_click_copy(ns("calculate_baseline"), i18n$t("Skip"))
            ),
            # Button for other methods
            conditionalPanel(
              condition = "input['baseline-baseline_method'] != 'None'",
              actionButton(ns("calculate_baseline"), i18n$t("Calculate Baseline"), icon = icon("play"), class = "btn-primary")
            )
          )
        ),
        tabPanel(
          id = "tab_panel_advanced",
          title = i18n$t("Advanced"),
          div(
            id = ns("selected_baseline_method_div"),
            fluidRow(
              column(width = 12, tags$b(i18n$t("Current Method:"))),
              column(width = 12, textOutput(ns("selected_baseline_method")))
            )
          ),
          hr(),
          div(
            id = ns("als_params_div"),
            conditionalPanel(
              # condition = "input.baseline_method == 'als'",
              condition = "input['baseline-baseline_method'] == 'als'",
              # ALS parameters with range badges:
              #   lambda: [0, 12] — exponent in 10^lambda smoothing weight
              #   p:      [0.001, 0.999] — function rejects p<=0 || p>=1
              #   prec:   [1e-12, 1] — convergence tolerance
              #   maxit:  [1, 10000] — iteration cap
              div(id = ns("als_lambda_div"), uiOutput(ns("als_lambda_ui"))),
              div(id = ns("als_p_div"), uiOutput(ns("als_p_ui"))),
              div(id = ns("als_prec_div"), uiOutput(ns("als_prec_ui"))),
              div(id = ns("als_maxit_div"), uiOutput(ns("als_maxit_ui"))),
              div(id = ns("als_rm_neg_div"), uiOutput(ns("als_rm_neg_ui")))
            )
          ),
          div(
            id = ns("chang_params_div"),
            conditionalPanel(
              condition = "input['baseline-baseline_method'] == 'chang'",
              # Chang's-method parameters with range badges:
              #   threshold: [0, 1]            — function rejects threshold<0 || >1
              #   alpha:     [0, 1]            — high-pass filter coefficient
              #   bfrac:     [0.01, 1]         — function rejects bfrac<0 || >1, and
              #                                  bfrac=0 makes the algorithm fail
              #   segments:  [2, floor(N/10)]  — dynamic upper bound on chrom length
              #   sig_window: [1, floor(N/10)] — dynamic upper bound on chrom length
              div(id = ns("chang_threshold_div"), uiOutput(ns("chang_threshold_ui"))),
              div(id = ns("chang_alpha_div"), uiOutput(ns("chang_alpha_ui"))),
              div(id = ns("chang_bfrac_div"), uiOutput(ns("chang_bfrac_ui"))),
              div(id = ns("chang_segments_div"), uiOutput(ns("chang_segments_ui"))),
              div(id = ns("chang_sig_window_div"), uiOutput(ns("chang_sig_window_ui"))),
              div(id = ns("chang_fit_div"), uiOutput(ns("chang_fit_ui"))),
              div(id = ns("chang_rm_neg_div"), uiOutput(ns("chang_rm_neg_ui")))
            )
          ),
          div(
            id = ns("isrea_params_div"),
            conditionalPanel(
              condition = "input['baseline-baseline_method'] == 'isrea'",
              # ISREA parameters with range badges:
              #   eta:    [0.1, 10]   — function rejects eta>10 || eta<0.1
              #                          (the source has `eta<000.1` which parses
              #                          as 0.1, matching the Xu et al. 2021
              #                          recommended range despite the docstring
              #                          mentioning 0.0001 as the lower limit)
              #   maxit:  [1, 10000]  — iteration cap
              div(id = ns("isrea_eta_div"), uiOutput(ns("isrea_eta_ui"))),
              div(id = ns("isrea_maxit_div"), uiOutput(ns("isrea_maxit_ui"))),
              div(id = ns("isrea_rm_neg_div"), uiOutput(ns("isrea_rm_neg_ui")))
            )
          ),
          div(
            id = ns("poly_params_div"),
            conditionalPanel(
              condition = "input['baseline-baseline_method'] == 'poly'",
              # Polynomial-fit parameters with range badges:
              #   deg:    [1, 12]    — polynomial degree; deg > 12 is numerically
              #                        unstable for typical chromatograms
              #   prec:   [1e-8, 1]  — convergence tolerance
              #   maxit:  [1, 10000] — iteration cap
              div(id = ns("poly_deg_div"), uiOutput(ns("poly_deg_ui"))),
              div(id = ns("poly_prec_div"), uiOutput(ns("poly_prec_ui"))),
              div(id = ns("poly_maxit_div"), uiOutput(ns("poly_maxit_ui"))),
              div(id = ns("poly_rm_neg_div"), uiOutput(ns("poly_rm_neg_ui")))
            )
          ),
          div(
            id = ns("calculate_baseline_advanced_div"),
            # Button for "None" method (copies of the Basic tab's button)
            conditionalPanel(
              condition = "input['baseline-baseline_method'] == 'None'",
              lcqc_click_copy(ns("calculate_baseline"), i18n$t("Skip"))
            ),
            # Button for other methods (the wrapper is disabled with the
            # Basic tab's button when a parameter is out of range)
            conditionalPanel(
              condition = "input['baseline-baseline_method'] != 'None'",
              div(
                id = ns("calculate_baseline_advanced_wrapper"),
                lcqc_click_copy(ns("calculate_baseline"), i18n$t("Calculate Baseline"), icon = icon("play"), class = "btn-primary")
              )
            )
          )
        )
      )
    ),
    mainPanel(
      width = 9,
      # Output area. Empty-state placeholder is shown until the user
      # has clicked Calculate Baseline (or Skip — both flip
      # sync$baseline$completed). The flag is set in the click path,
      # not inside the renderPlotly, to avoid the conditionalPanel
      # suspending the render and creating a deadlock.
      conditionalPanel(condition = "!output.tab2_ready", ns = ns,
        empty_state_div("chart-area",
          i18n$t("Output data will appear here"),
          i18n$t("Click \"Calculate Baseline\" to generate output."))),
      conditionalPanel(condition = "output.tab2_ready", ns = ns,
        plotlyOutput(ns("baseline_plot")))
    )
  )
}
