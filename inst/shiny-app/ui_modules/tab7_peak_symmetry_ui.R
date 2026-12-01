peak_symmetry_ui <- function(id, config,i18n) {
  ns <- NS(id)
  fluidPage(
    sidebarPanel(
      width = 3,

      # Display the tab title and HELP icon
      div(id = "tab7_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Peak Symmetry"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab7_HELP"), inline = TRUE)),

      tabsetPanel(
        id = ns("peak_symmetry_options"),
        tabPanel(
          value="tab7_panel_basic",
          title=i18n$t("Basic"),
          div(
            id = ns("symmetry_method_div"),
            uiOutput(ns("symmetry_method_ui"))
          ),
          # Optimization Method MOVED from Advanced -> Basic, placed
          # directly under the Modelling Method selector.
          div(
            id = ns("symmetry_optmet_div"),
            uiOutput(ns("symmetry_optmet_ui"))
          ),
          div(
            id = ns("peaks_to_model_div"),
            fluidRow(
              # Default value left EMPTY — server observer auto-populates
              # with baseline-resolved peak IDs once peak detection has
              # completed. The "Include all resolved peaks" button below
              # restores this state on demand.
              # NOTE: This input is READ-ONLY. Users must use Visual Select
              # or Include all resolved peaks buttons to change the value.
              column(12, uiOutput(ns("symmetry_peaks_manual_ui")))
            )
          ),
          div(
            id = ns("symmetry_peaks_modal_btn_div"),
            # Flex layout so both buttons share width evenly with a
            # small gap, and the matching btn-sm + btn-info class on
            # both keeps the heights identical.
            div(
              style = "display: flex; gap: 6px;",
              actionButton(ns("symmetry_peaks_modal_btn"),
                           i18n$t("Visual Select"),
                           icon = icon("list-ul"),
                           class = "btn-sm btn-success",
                           style = "flex: 1;"),
              actionButton(ns("symmetry_peaks_resolved_btn"),
                           i18n$t("Include all resolved peaks"),
                           icon = icon("check-double"),
                           class = "btn-sm btn-success",
                           style = "flex: 1;")
            )
          ),
          div(
            id = ns("apply_symmetry_basic_div"),
            style = "margin-top: 15px;",
            # Wrapped in a stable-ID div so the server can toggle the
            # button's disabled state when range checks fail.
            div(
              id = ns("apply_symmetry_basic_wrapper"),
              actionButton(ns("apply_symmetry"), i18n$t("Apply Modelling"), icon = icon("play"), class = "btn-primary")
            )
          )
        ),
        tabPanel(
          value="tab7_panel_advanced",
          title=i18n$t("Advanced"),
          tags$br(),
          # Auto-crit-width checkbox + conditional Critical Width input
          # MOVED from Basic -> Advanced.
          div(
            id = ns("auto_crit_width3_div"),
            uiOutput(ns("auto_crit_width_symm_ui"))
          ),
          conditionalPanel(
            condition = "!input['symmetry-auto_crit_width_symm']",
            div(
              id = ns("symmetry_crit_w_div"),
              uiOutput(ns("symmetry_crit_w_ui"))
            )
          ),
          # Show widths checkbox MOVED from Basic -> Advanced.
          div(
            id = ns("show_widths_div"),
            uiOutput(ns("show_widths_ui"))
          ),
          div(
            id = ns("apply_symmetry_advanced_div"),
            style = "margin-top: 15px;",
            # Wrapped in a stable-ID div so the server can toggle the
            # button's disabled state when range checks fail.
            # A second copy of the Basic tab's button: it clicks that button
            # (one input per id; two buttons with one id clashed).
            div(
              id = ns("apply_symmetry_advanced_wrapper"),
              lcqc_click_copy(ns("apply_symmetry"), i18n$t("Apply Modelling"), icon = icon("play"), class = "btn-primary")
            )
          )
        )
      )
    ),
    mainPanel(
      width = 9,
      # Output sub-tab area gated by sync$symmetry$completed via the
      # output flag tab7_ready. See tab4 module for the rationale.
      tabsetPanel(
        id = ns("deconvolution_asym_output_display"),
        tabPanel(i18n$t("Results Table"),
          conditionalPanel(condition = "!output.tab7_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Modelling\" to generate output."))),
          conditionalPanel(condition = "output.tab7_ready", ns = ns,
            DT::dataTableOutput(ns("asym_results_table")))
        ),
        tabPanel(i18n$t("Summary"),
          conditionalPanel(condition = "!output.tab7_ready", ns = ns,
            empty_state_div("file-alt",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Modelling\" to generate output."))),
          conditionalPanel(condition = "output.tab7_ready", ns = ns,
            htmlOutput(ns("asym_information_text")))
        ),
        tabPanel(i18n$t("Modelled Peaks Plot"),
                 value = "modelled_peaks_plot",  # stable id for hideTab/showTab
          conditionalPanel(condition = "!output.tab7_ready", ns = ns,
            empty_state_div("chart-area",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Modelling\" to generate output."))),
          conditionalPanel(condition = "output.tab7_ready", ns = ns,
            uiOutput(ns("plot_slider")),
            plotlyOutput(ns("asym_modelled_peaks_plot"), height = "auto"))
        )
      )
    )
  )
}
