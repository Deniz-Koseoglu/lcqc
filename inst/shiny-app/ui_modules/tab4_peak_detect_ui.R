peak_detect_ui <- function(id, config,i18n) {
  ns <- NS(id)

  fluidPage(
    sidebarPanel(
      width = 3,

      # Display the tab title and HELP icon
      div(id = "tab4_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Peak Detection"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab4_HELP"), inline = TRUE)),

      tabsetPanel(
        id = "peak_detect_parameters",
        tabPanel(
          value="tab4_panel_basic",
          title=i18n$t("Basic"),
          br(),
          # Detection mode: Manual (the settings below) or a target number of
          # peaks (the detection settings are set automatically and the largest
          # peaks are kept)
          div(
            id = ns("pdet_mode_div"),
            uiOutput(ns("pdet_mode_ui"))
          ),
          hr(style = "border-top:1px solid #000000;"),
          conditionalPanel(
            condition = "input['peak_detect-pdet_mode'] == 'target'",
            div(
              id = ns("target_npeaks_div"),
              uiOutput(ns("target_npeaks_ui"))
            ),
            div(
              id = ns("target_by_div"),
              uiOutput(ns("target_by_ui"))
            ),
            p(style = "font-size: 12px; color: #666;",
              i18n$t("Count every compound of the test mixture, including the void marker if it should be reported.")),
            hr(style = "border-top:1px solid #000000;")
          ),
          # The settings of the Manual mode: hidden (but kept) in Target mode;
          # shown while the mode input is not rendered yet
          conditionalPanel(
            condition = "input['peak_detect-pdet_mode'] != 'target'",
            div(
              id = ns("amp_thres_selection_div"),
              uiOutput(ns("use_manual_amp_thres_ui"))
            ),
            conditionalPanel(
              condition = "!input['peak_detect-use_manual_amp_thres']",
              div(
                id = ns("amp_thres_method_div"),
                uiOutput(ns("amp_thres_method_ui"))
              )
            ),
            conditionalPanel(
              condition = "input['peak_detect-use_manual_amp_thres']",
              div(
                id = ns("manual_amp_thres_div"),
                # Range check: 0 to maximum signal intensity in the
                # loaded chromatogram. The upper bound is reactive
                # (resolved server-side from sync$infile$chromatogram).
                # Badge turns green when value is in range, red when
                # out of range. When no chromatogram is loaded the
                # bound is NA — register_range_check treats that as
                # "no constraint to check" and the badge shows a
                # placeholder.
                uiOutput(ns("manual_amp_thres_ui"))
              )
            ),
            div(
              id = ns("ampfrac_advanced_div"),
              conditionalPanel(
                # (the method list is empty or not rendered yet at times: '|| []')
                condition = "(input['peak_detect-amp_thres_method'] || []).includes('quant') || (input['peak_detect-amp_thres_method'] || []).includes('diff')",
                # Task 11: label no longer carries "(0.001-50%)" — the
                # range badge to its right shows it instead. Range check is
                # live: badge turns red and Apply is disabled if user
                # enters a value outside 0.001-50.
                uiOutput(ns("ampfrac_advanced_ui"))
              )
            ),
            hr(style = "border-top:1px solid #000000;"),
            div(
              id = ns("det_bunch_div"),
              uiOutput(ns("det_bunch_ui"))
            ),
            div(
              id = ns("der_thres_method1_div"),
              uiOutput(ns("der_thres_method1_ui"))
            ),
            div(
              id = ns("der_thres_method2_div"),
              uiOutput(ns("der_thres_method2_ui"))
            ),

            hr(style = "border-top:1px solid #000000;"),
            div(
              id = ns("peak_rejection_filters_div"),
              # Title row with Reset button aligned right
              div(
                style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 10px;",
                h4(i18n$t("Peak Rejection Filters"), style = "margin: 0;"),
                actionButton(ns("reset_peak_filters"), i18n$t("Reset Filters"), icon = icon("refresh"), style = "white-space: nowrap;")
              ),
              fluidRow(
                column(
                  6,
                  # Task 17: range bounds reactive on peak table S/N column.
                  # NA until peak detection has run at least once. Server
                  # registers register_range_check with min/max sourced
                  # from sync$peak_detection$outputs$results$Peak_Extents.
                  uiOutput(ns("rej_sn_ui"))
                ),
                column(
                  6,
                  # Task 17: range bounds reactive on peak table pk_ht col
                  # (the heights the Minimum Height filter uses).
                  uiOutput(ns("rej_ht_ui"))
                ),
                column(
                  6,
                  # Task 17: range bounds reactive on peak table inf_wd col.
                  uiOutput(ns("rej_wd_ui"))
                ),
                column(
                  6,
                  # Task 17: range bounds reactive on peak table top_pa col.
                  uiOutput(ns("rej_pa_ui"))
                )
              )
            ),
            div(
              id = ns("peak_rejection_logic_div"),
              fluidRow(
                column(
                  6,
                  uiOutput(ns("rej_logic_pre_ui"))
                ),
                column(
                  6,
                  uiOutput(ns("rej_logic_post_ui"))
                )
              )
            )
          ),
          # The noise h of the S/N ratios: the noise window (in widths at half
          # height) and an optional blank injection (USP <621>, Ph. Eur. 2.2.46)
          div(
            id = ns("sn_noise_div"),
            h5(i18n$t("Signal-to-Noise: Noise"), style = "font-weight: bold;"),
            fluidRow(
              column(6, uiOutput(ns("sn_win_ui"))),
              column(6, uiOutput(ns("blank_file_ui")))
            ),
            uiOutput(ns("blank_status_ui"))
          ),
          hr(style = "border-top:1px solid #000000;"),
          div(
            id = ns("manual_peak_filtering_div"),
            style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap; margin-bottom: 15px;",
            actionButton(
              ns("open_peak_filter_modal"),
              i18n$t("Manual Peak Filtering"),
              icon = icon("filter"),
              class = "btn-primary"
            ),
            uiOutput(ns("excluded_peaks_badge"), inline = TRUE),
            # The peak editor (design/peak_editor_spec.md 5.1): enabled while a detection result is published
            actionButton(
              ns("open_peak_editor"),
              i18n$t("Edit peaks…"),
              icon = icon("pen"),
              class = "btn-default"
            ),
            uiOutput(ns("edited_peaks_badge"), inline = TRUE)
          ),

          div(
            id = ns("apply_peak_detection_basic_div"),
            # Task 16: wrapped in a stable-ID div so the server can
            # toggle the button's disabled state when range checks fail.
            div(
              id = ns("apply_peak_detection_basic_wrapper"),
              actionButton(ns("apply_peak_detection"), i18n$t("Apply Peak Detection"), icon = icon("play"), class = "btn-primary")
            )
          )
        ),
        tabPanel(
          value="tab4_panel_advanced",
          title=i18n$t("Advanced"),
          fluidRow(
            # Task 13: htmlOutput so the leading label ("Amplitude
            # Threshold Method:") can be rendered with <strong>.
            column(width = 12, htmlOutput(ns("amp_thres_method_text")))
          ),



          fluidRow(
            column(width = 12, htmlOutput(ns("ampfrac_text")))
          ),
          # fluidRow(
          #   column(width = 12, textOutput(ns("sens_text")))
          # ),
          fluidRow(
            # Task 13: htmlOutput so "Detect and mitigate peak bunching:"
            # renders bold.
            column(width = 12, htmlOutput(ns("det_bunch_text")))
          ),
          fluidRow(
            # Task 13: htmlOutput so "Methods for derivative threshold:"
            # renders bold.
            column(width = 12, htmlOutput(ns("der_thres_text")))
          ),
          hr(style = "border-top:1px solid #000000;"),
          # Sensitivity and z-score settings of the Manual mode (set
          # automatically in Target mode)
          conditionalPanel(
            condition = "input['peak_detect-pdet_mode'] != 'target'",
            div(
              id = ns("sensitivity_parameters_div"),
              fluidRow(
                column(12, h4(i18n$t("Sensitivity Parameters"))),
                column(6, uiOutput(ns("sens_fd_ui"))),
                column(6, uiOutput(ns("sens_sd_ui")))
              ),
              fluidRow(
                column(
                  12,
                  conditionalPanel(
                    condition = "(input['peak_detect-amp_thres_method'] || []).includes('zscore')",
                    uiOutput(ns("sens_amp_ui"))
                  )
                )
              )
            ),
            hr(style = "border-top:1px solid #000000;"),
            div(
              id = ns("zscore_parameters_div"),
              conditionalPanel(
                condition = "(input['peak_detect-amp_thres_method'] || []).includes('zscore')",
                h4(i18n$t("Z-score Parameters")),
                # Task 16l: lag, range 1 to floor(N/5) where N = chromatogram
                # length. Upper bound is REACTIVE — see server's max_zscore_lag.
                uiOutput(ns("amp_thres_pars_zscore_lag_ui")),
                uiOutput(ns("amp_thres_pars_zscore_thres_ui")),
                uiOutput(ns("amp_thres_pars_zscore_sens_ui"))
              )
            )
          ),
          conditionalPanel(
            condition = "input['peak_detect-pdet_mode'] == 'target'",
            p(style = "font-size: 12px; color: #666;",
              i18n$t("In Target mode the detection sensitivity is set automatically (defaults, repeated with higher sensitivity if fewer peaks than the target are found)."))
          ),

          div(
            id = ns("enable_fast_chrom_div"),
            uiOutput(ns("enable_fast_chrom_ui"))
          ),
          conditionalPanel(
            condition = "input['peak_detect-enable_fast_chrom'] == true",
            div(
              id = ns("auto_crit_width_fastchrom_div"),
              uiOutput(ns("auto_crit_width_fastchrom_ui"))
            ),
            conditionalPanel(
              condition = "input['peak_detect-auto_crit_width_fastchrom'] == false",
              div(
                id = ns("fast_chrom_critical_width_div"),
                # Range check: 0 (disabled) to floor(N/5) of the loaded
                # chromatogram length. Same upper bound used by the
                # Critical Width inputs on the Peak Symmetry tab. Value 0
                # is a sentinel meaning "don't apply FastChrom correction"
                # — the consumer in chrom_detect treats `!=0` as the gate.
                uiOutput(ns("fast_chrom_critical_width_ui"))
              )
            )
          ),
          hr(style = "border-top:1px solid #000000;"),
            div(
            id = ns("Boundary_verification_parameters_div"),
            fluidRow(
              column(12, h4(i18n$t("Boundary Verification Parameters"))),
              column(6, uiOutput(ns("mpts_signal_ui"))),
              column(6, uiOutput(ns("mpts_deriv_ui")))
          ), # This closes the fluidRow for Boundary Verification Parameters
          fluidRow(
            column(12, h4(i18n$t("ApexTrack Baseline Expansion Parameters"))),
            column(6, uiOutput(ns("apex_pars_liftoff_ui"))),
            column(6, uiOutput(ns("apex_pars_touchdown_ui")))
          ),
          fluidRow(
            column(12, h4(i18n$t("Zero Crossing Parameters"))),
            column(6, uiOutput(ns("crosspts_signal_ui"))),
            column(6, uiOutput(ns("crosspts_deriv_ui")))
          ) # This closes the fluidRow for Zero Crossing Parameters
          ), # This closes the div for Boundary_verification_parameters_div
          div(
            id = ns("apply_peak_detection_advanced_div"),
            # Task 16: wrapped in a stable-ID div for selective disable.
            # A second copy of the Basic tab's button: it clicks that button
            # (one input per id; two buttons with one id clashed).
            div(
              id = ns("apply_peak_detection_advanced_wrapper"),
              lcqc_click_copy(ns("apply_peak_detection"), i18n$t("Apply Peak Detection"), icon = icon("play"), class = "btn-primary")
            )
          )
        )
      )
    ),
    mainPanel(
      width = 9,
      # Output sub-tab area. Each tabPanel body is wrapped in a pair of
      # conditionalPanels driven by the output flag "tab4_ready" set
      # server-side from sync$peak_detection$completed. When the flag
      # is FALSE all tabs show the same empty-state placeholder; when
      # TRUE each tab shows its real output. The wrapper <div> for the
      # tabsetPanel also gets the .lcqc-output-disabled CSS class
      # toggled via shinyjs from the server, which greys out the tab
      # links and disables clicks while the flag is FALSE.
      tabsetPanel(
        id = "peak_detection_tabs",
        tabPanel(i18n$t("Chromatogram Plot"),
          conditionalPanel(condition = "!output.tab4_ready", ns = ns,
            empty_state_div("chart-area",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Peak Detection\" to generate output."))),
          conditionalPanel(condition = "output.tab4_ready", ns = ns,
            plotlyOutput(ns("peak_plot")),
            hr(style = "margin: 20px 0;"),
            h4(i18n$t("Filtered Chromatogram (Included Peaks Only)")),
            plotlyOutput(ns("filtered_peak_plot")))
        ),
        tabPanel(i18n$t("Noise Plots"),
          conditionalPanel(condition = "!output.tab4_ready", ns = ns,
            empty_state_div("chart-area",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Peak Detection\" to generate output."))),
          conditionalPanel(condition = "output.tab4_ready", ns = ns,
            h4(i18n$t("First Derivative Noise")),
            plotlyOutput(ns("fd_noise_plot")),
            hr(style = "margin: 20px 0;"),
            h4(i18n$t("Second Derivative Noise")),
            plotlyOutput(ns("sd_noise_plot")))
        ),
        tabPanel(i18n$t("Peak Table"),
          conditionalPanel(condition = "!output.tab4_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Peak Detection\" to generate output."))),
          conditionalPanel(condition = "output.tab4_ready", ns = ns,
            DTOutput(ns("peak_extents_table")))
        ),
        tabPanel(i18n$t("Information"),
          conditionalPanel(condition = "!output.tab4_ready", ns = ns,
            empty_state_div("file-alt",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Peak Detection\" to generate output."))),
          conditionalPanel(condition = "output.tab4_ready", ns = ns,
            htmlOutput(ns("peak_info_text")),
            # Target mode: the candidate peaks and what became of each
            conditionalPanel(condition = "output.tab4_target", ns = ns,
              hr(),
              h4(i18n$t("Target Number of Peaks: Candidate Peaks")),
              DTOutput(ns("target_table"))))
        ),
        tabPanel(i18n$t("Detection Thresholds"),
          conditionalPanel(condition = "!output.tab4_ready", ns = ns,
            empty_state_div("file-alt",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Apply Peak Detection\" to generate output."))),
          conditionalPanel(condition = "output.tab4_ready", ns = ns,
            htmlOutput(ns("peak_summary")))
        )
      )
    )
  )
}
