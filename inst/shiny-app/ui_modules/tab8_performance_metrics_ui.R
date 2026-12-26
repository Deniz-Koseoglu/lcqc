# ui_modules/tab8_performance_metrics_ui.R
performance_metrics_ui <- function(id, config, i18n) {
  ns <- NS(id)

  fluidPage(
    # Dead Time Peak rows: the "t0 = X min" badge sits in a flex row
    # beside the peak-index numericInput, bottom-aligned to the flex
    # line. The input's form-group carries the framework's default
    # bottom margin, which pushes the input's bottom edge above the
    # flex line and leaves the badge sitting below it. Zero that margin
    # so the input's bottom rests on the flex line (the 15px row
    # spacing is restored on the flex container below). Injected here
    # rather than in style.css so it always reloads (no browser cache)
    # and !important so it beats the framework rule.
    tags$style(HTML(paste0(
      "#", ns("tplate_t0_peak_index_div"), " .form-group, ",
      "#", ns("res_ks_peak_index_div"), " .form-group, ",
      "#", ns("retf_t0_peak_index_div"), " .form-group, ",
      "#", ns("sepf_ks_peak_index_div"), " .form-group ",
      "{ margin-bottom: 0 !important; }"
    ))),
    sidebarPanel(
      width = 3,

      # input for chrom_tplate
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'tplate'"),

        # Display the tab title and HELP icon
        div(id = "tab8_title_tplate_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Theoretical Plates"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_tplate_HELP"), inline = TRUE)),
        h4(""),
        div(
          id = ns("tplate_method_div"),
          uiOutput(ns("tplate_method_ui"))
        ),
        div(
          id = ns("tplate_len_div"),
          uiOutput(ns("tplate_len_ui"))
        ),
        div(
          id = ns("tplate_dp_div"),
          uiOutput(ns("tplate_dp_ui"))
        ),
        div(
          id = ns("tplate_show_widths_div"),
          uiOutput(ns("tplate_show_widths_ui"))
        ),

        div(
          id = ns("auto_crit_width4_div"),
          uiOutput(ns("auto_crit_width_tplate_ui"))
        ),
        conditionalPanel(
          condition = "!input['performance-auto_crit_width_tplate']",
          div(
            id = ns("tplate_crit_w_div"),
            uiOutput(ns("tplate_crit_w_ui"))
          )
        ),
        div(
          id = ns("tplate_deltap_div"),
          uiOutput(ns("tplate_deltap_ui"))
        ),
        div(
          id = ns("tplate_visc_div"),
          # Inline button to the right of the viscosity input. The
          # whole row is a horizontal flex container: the
          # range_badge_input (label + badge + input) fills the
          # available width; the button sits OUTSIDE the input
          # field, vertically aligned to the input's baseline via
          # align-items: flex-end. Clicking it switches the navlist
          # to the "Viscosity Calculation" panel. Styled btn-primary
          # to match the Generate Report button on the Reporting
          # tab.
          #
          # The scoped CSS kills the standard Bootstrap form-group
          # margin-bottom (15px) on the input's own wrapper —
          # otherwise align-items: flex-end aligns to the BOTTOM of
          # that margin space, pushing the button 15px BELOW the
          # input. We then add the same 15px gap back to the WHOLE
          # row so spacing before the next sibling (Dead Time Mode)
          # is preserved.
          style = "display: flex; align-items: flex-end; gap: 6px; margin-bottom: 15px;",
          tags$style(htmltools::HTML(sprintf(
            "#%s_div .form-group { margin-bottom: 0 !important; }",
            ns("tplate_visc")
          ))),
          div(
            style = "flex: 1; min-width: 0;",
            uiOutput(ns("tplate_visc_ui"))
          ),
          # Fixed-width column on the right holding ONLY the button.
          # The button matches a Bootstrap input's height (34px) so
          # its baseline aligns with the input's baseline once the
          # parent flex container does its align-items: flex-end
          # work.
          div(
            style = "flex: 0 0 auto;",
            actionButton(
              inputId = ns("open_visc_calc_tplate"),
              label = NULL,
              icon = icon("wand-magic-sparkles"),
              class = "btn-sm btn-primary",
              style = "height: 34px; padding: 0 12px; display: inline-flex; align-items: center; justify-content: center;",
              title = i18n$t("Open Viscosity Calculation panel")
            )
          )
        ),
        div(
          id = ns("tplate_t0_mode_div"),
          uiOutput(ns("tplate_t0_mode_ui"))
        ),
        div(
          id = ns("tplate_t0_manual_div"),
          conditionalPanel(
            condition = paste0("input['", ns("tplate_t0_mode"), "'] == 'manual'"),
            uiOutput(ns("tplate_t0_manual_ui"))
          )
        ),
        div(
          id = ns("tplate_t0_peak_index_div"),
          conditionalPanel(
            condition = paste0("input['", ns("tplate_t0_mode"), "'] == 'peak'"),
            div(
              style = "display: flex; align-items: flex-end; gap: 10px; margin-bottom: 15px;",
              div(style = "flex: 1;",
                uiOutput(ns("tplate_t0_peak_index_ui"))
              ),
              div(style = "flex-shrink: 0; display: flex; align-items: flex-end;",
                uiOutput(ns("tplate_t0_peak_display"), inline = TRUE)
              )
            )
          )
        ),
        div(
          id = ns("tplate_imped_met_div"),
          uiOutput(ns("tplate_imped_met_ui"))
        ),
        # Gradient peak capacity and the instrument's band broadening (LCQC 1.5.0)
        div(
          id = ns("tplate_tg_div"),
          uiOutput(ns("tplate_tg_ui"))
        ),
        div(
          id = ns("tplate_ec_div"),
          uiOutput(ns("tplate_ec_vol_ui")),
          uiOutput(ns("tplate_ec_var_ui")),
          div(style = "margin: -6px 0 15px 0;",
              actionButton(ns("tplate_ec_measure"), i18n$t("Measure from this chromatogram"), icon = icon("ruler-horizontal"),
                           class = "btn-sm btn-default",
                           title = i18n$t("Load the run made with a zero-dead-volume union in place of the column, detect its peak, enter its flow rate under Additional Performance Metrics, then click here."))),
          # (with a database of schema 3: the values of an instrument, or saved to one)
          uiOutput(ns("tplate_ec_db_ui"))
        ),
        div(
          id = ns("apply_tplate_div"),
          actionButton(ns("apply_tplate"), i18n$t("Calculate"), icon = icon("play"), class = "btn-primary")
        )
      ),

      # Inputs for chrom_res
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'res'"),

        # Display the tab title and HELP icon
        div(id = "tab8_title_res_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Resolution"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_res_HELP"), inline = TRUE)),
        h4(""),
        div(
          id = ns("res_peaks1_manual_div"),
          fluidRow(
            # Empty default — server observer auto-populates with sequential
            # pairs of baseline-resolved peaks once detection completes.
            column(12, uiOutput(ns("res_peaks1_manual_ui")))
          )
        ),
        div(
          id = ns("res_peaks2_manual_div"),
          fluidRow(
            column(12, uiOutput(ns("res_peaks2_manual_ui")))
          )
        ),
        div(
          id = ns("res_peaks_modal_btn_div"),
          # Flex layout for matching heights and tight spacing.
          div(
            style = "display: flex; gap: 6px;",
            actionButton(ns("res_peaks_modal_btn"),
                         i18n$t("Visual Select"),
                         icon = icon("list-ul"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;"),
            actionButton(ns("res_auto_pairs_btn"),
                         i18n$t("Auto-generate pairs"),
                         icon = icon("magic"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;")
          )
        ),
        hr(),
        div(
          id = ns("res_method_div"),
          uiOutput(ns("res_method_ui"))
        ),
        div(
          id = ns("res_t0_mode_div"),
          uiOutput(ns("res_t0_mode_ui"))
        ),
        div(
          id = ns("res_ks_manual_div"),
          conditionalPanel(
            condition = paste0("input['", ns("res_t0_mode"), "'] == 'manual'"),
            uiOutput(ns("res_ks_manual_ui"))
          )
        ),
        div(
          id = ns("res_ks_peak_index_div"),
          conditionalPanel(
            condition = paste0("input['", ns("res_t0_mode"), "'] == 'peak'"),
            div(
              style = "display: flex; align-items: flex-end; gap: 10px; margin-bottom: 15px;",
              div(style = "flex: 1;",
                uiOutput(ns("res_ks_peak_index_ui"))
              ),
              div(style = "flex-shrink: 0; display: flex; align-items: flex-end;",
                uiOutput(ns("res_ks_peak_display"), inline = TRUE)
              )
            )
          )
        ),
        div(
          id = ns("auto_crit_width5_div"),
          uiOutput(ns("auto_crit_width_res_ui"))
        ),
        conditionalPanel(
          condition = "!input['performance-auto_crit_width_res']",
          div(
            id = ns("res_crit_w_div"),
            uiOutput(ns("res_crit_w_ui"))
          )
        ),
        div(
          id = ns("apply_resolution_div"),
          actionButton(ns("apply_resolution"), i18n$t("Calculate"), icon = icon("play"), class = "btn-primary")
        )
      ),

      # Inputs for chrom_pv (peak-to-valley ratio; the same pairs of peaks
      # as Resolution, without a dead time)
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'pv'"),

        # Display the tab title and HELP icon
        div(id = "tab8_title_pv_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Peak-to-Valley Ratio"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_pv_HELP"), inline = TRUE)),
        h4(""),
        div(
          id = ns("pv_peaks1_manual_div"),
          fluidRow(
            # Empty default — server observer auto-populates with sequential
            # pairs of peaks once detection completes.
            column(12, uiOutput(ns("pv_peaks1_manual_ui")))
          )
        ),
        div(
          id = ns("pv_peaks2_manual_div"),
          fluidRow(
            column(12, uiOutput(ns("pv_peaks2_manual_ui")))
          )
        ),
        div(
          id = ns("pv_peaks_modal_btn_div"),
          div(
            style = "display: flex; gap: 6px;",
            actionButton(ns("pv_peaks_modal_btn"),
                         i18n$t("Visual Select"),
                         icon = icon("list-ul"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;"),
            actionButton(ns("pv_auto_pairs_btn"),
                         i18n$t("Auto-generate pairs"),
                         icon = icon("magic"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;")
          )
        ),
        hr(),
        div(
          id = ns("auto_crit_width_pv_div"),
          uiOutput(ns("auto_crit_width_pv_ui"))
        ),
        conditionalPanel(
          condition = "!input['performance-auto_crit_width_pv']",
          div(
            id = ns("pv_crit_w_div"),
            uiOutput(ns("pv_crit_w_ui"))
          )
        ),
        div(
          id = ns("apply_pv_div"),
          actionButton(ns("apply_pv"), i18n$t("Calculate"), icon = icon("play"), class = "btn-primary")
        )
      ),

      # Inputs for chrom_retf
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'retf'"),
        div(

          div(id = "tab8_title_retf_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Retention Factor (k)"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_retf_HELP"), inline = TRUE)),

        ),
        h4(""),
        div(
          id = ns("retf_t0_mode_div"),
          uiOutput(ns("retf_t0_mode_ui"))
        ),
        div(
          id = ns("retf_t0_manual_div"),
          conditionalPanel(
            condition = paste0("input['", ns("retf_t0_mode"), "'] == 'manual'"),
            uiOutput(ns("retf_t0_manual_ui"))
          )
        ),
        div(
          id = ns("retf_t0_peak_index_div"),
          conditionalPanel(
            condition = paste0("input['", ns("retf_t0_mode"), "'] == 'peak'"),
            div(
              style = "display: flex; align-items: flex-end; gap: 10px; margin-bottom: 15px;",
              div(style = "flex: 1;",
                uiOutput(ns("retf_t0_peak_index_ui"))
              ),
              div(style = "flex-shrink: 0; display: flex; align-items: flex-end;",
                uiOutput(ns("retf_t0_peak_display"), inline = TRUE)
              )
            )
          )
        ),
        div(
          id = ns("retf_peaks_manual_div"),
          fluidRow(
            # Empty default — auto-populated with baseline-resolved peak IDs.
            column(12, uiOutput(ns("retf_peaks_manual_ui")))
          )
        ),
        div(
          id = ns("retf_peaks_modal_btn_div"),
          div(
            style = "display: flex; gap: 6px;",
            actionButton(ns("retf_peaks_modal_btn"),
                         i18n$t("Visual Select"),
                         icon = icon("list-ul"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;"),
            actionButton(ns("retf_peaks_all_btn"),
                         i18n$t("Include all peaks"),
                         icon = icon("check-double"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;")
          )
        ),
        div(
          id = ns("retf_ref_div"),
          style = "margin-top: 15px;",
          uiOutput(ns("retf_ref_ui"))
        ),
        hr(),
        div(
          id = ns("auto_crit_width6_div"),
          uiOutput(ns("auto_crit_width_retf_ui"))
        ),
        conditionalPanel(
          condition = "!input['performance-auto_crit_width_retf']",
          div(
            id = ns("retf_crit_w_div"),
            uiOutput(ns("retf_crit_w_ui"))
          )
        ),
        div(
          id = ns("apply_retention_factor_div"),
          actionButton(ns("apply_retention_factor"), i18n$t("Calculate"), icon = icon("play"), class = "btn-primary")
        )
      ),

      # Inputs for chrom_sepf
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'sepf'"),
        div(

          div(id = "tab8_title_sepf_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Separation Factor"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_sepf_HELP"), inline = TRUE)),

        ),
        h4(""),
        div(
          id = ns("sepf_peaks1_manual_div"),
          fluidRow(
            # Empty default — auto-populated with sequential pairs of resolved peaks.
            column(12, uiOutput(ns("sepf_peaks1_manual_ui")))
          )
        ),
        div(
          id = ns("sepf_peaks2_manual_div"),
          fluidRow(
            column(12, uiOutput(ns("sepf_peaks2_manual_ui")))
          )
        ),
        div(
          id = ns("sepf_peaks_modal_btn_div"),
          div(
            style = "display: flex; gap: 6px;",
            actionButton(ns("sepf_peaks_modal_btn"),
                         i18n$t("Visual Select"),
                         icon = icon("list-ul"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;"),
            actionButton(ns("sepf_auto_pairs_btn"),
                         i18n$t("Auto-generate pairs"),
                         icon = icon("magic"),
                         class = "btn-sm btn-success",
                         style = "flex: 1;")
          )
        ),
        hr(),
        div(
          id = ns("sepf_t0_mode_div"),
          uiOutput(ns("sepf_t0_mode_ui"))
        ),
        div(
          id = ns("sepf_ks_manual_div"),
          conditionalPanel(
            condition = paste0("input['", ns("sepf_t0_mode"), "'] == 'manual'"),
            uiOutput(ns("sepf_ks_manual_ui"))
          )
        ),
        div(
          id = ns("sepf_ks_peak_index_div"),
          conditionalPanel(
            condition = paste0("input['", ns("sepf_t0_mode"), "'] == 'peak'"),
            div(
              style = "display: flex; align-items: flex-end; gap: 10px; margin-bottom: 15px;",
              div(style = "flex: 1;",
                uiOutput(ns("sepf_ks_peak_index_ui"))
              ),
              div(style = "flex-shrink: 0; display: flex; align-items: flex-end;",
                uiOutput(ns("sepf_ks_peak_display"), inline = TRUE)
              )
            )
          )
        ),
        div(
          id = ns("auto_crit_width7_div"),
          uiOutput(ns("auto_crit_width_sepf_ui"))
        ),
        conditionalPanel(
          condition = "!input['performance-auto_crit_width_sepf']",
          div(
            id = ns("sepf_crit_w_div"),
            uiOutput(ns("sepf_crit_w_ui"))
          )
        ),
        div(
          id = ns("apply_separation_factor_div"),
          actionButton(ns("apply_separation_factor"), i18n$t("Calculate"), icon = icon("play"), class = "btn-primary")
        )
      ),

      # input for chrom_addmets
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'addmets'"),
        div(

          div(id = "tab8_title_addmets_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Column-Specific Metrics"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_addmets_HELP"), inline = TRUE)),

        ),
        h4(""),
        div(
          id = ns("addmets_which_mets_div"),
          uiOutput(ns("addmets_which_mets_ui"))
        ),
        div(
          id = ns("addmets_t0_div"),
          uiOutput(ns("addmets_t0_ui"))
        ),
        div(
          id = ns("addmets_len_div"),
          uiOutput(ns("addmets_len_ui"))
        ),
        div(
          id = ns("addmets_flow_div"),
          uiOutput(ns("addmets_flow_ui"))
        ),
        div(
          id = ns("addmets_id_div"),
          uiOutput(ns("addmets_id_ui"))
        ),
        div(
          id = ns("addmets_deltap_div"),
          uiOutput(ns("addmets_deltap_ui"))
        ),
        div(
          id = ns("addmets_visc_div"),
          # Same pattern as the tplate viscosity field above:
          # horizontal flex row, range_badge_input fills the width,
          # button sits outside the input on the right. The scoped
          # CSS + restored margin-bottom keep the button's baseline
          # flush with the input's baseline (see tplate_visc_div
          # above for the full rationale).
          style = "display: flex; align-items: flex-end; gap: 6px; margin-bottom: 15px;",
          tags$style(htmltools::HTML(sprintf(
            "#%s_div .form-group { margin-bottom: 0 !important; }",
            ns("addmets_visc")
          ))),
          div(
            style = "flex: 1; min-width: 0;",
            uiOutput(ns("addmets_visc_ui"))
          ),
          div(
            style = "flex: 0 0 auto;",
            actionButton(
              inputId = ns("open_visc_calc_addmets"),
              label = NULL,
              icon = icon("wand-magic-sparkles"),
              class = "btn-sm btn-primary",
              style = "height: 34px; padding: 0 12px; display: inline-flex; align-items: center; justify-content: center;",
              title = i18n$t("Open Viscosity Calculation panel")
            )
          )
        ),
        div(
          id = ns("addmets_dp_div"),
          uiOutput(ns("addmets_dp_ui"))
        ),
        div(
          id = ns("apply_addmets_div"),
          actionButton(ns("apply_addmets"), i18n$t("Calculate"), icon = icon("play"), class = "btn-primary")
        )
      ),

      #Viscosity Panel
      conditionalPanel(
        condition = paste0("input['", ns("navlist"), "'] == 'visc'"),
        div(

          div(id = "tab8_title_visc_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Viscosity Calculation"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab8_visc_HELP"), inline = TRUE)),

        ),
        h4(""),
        div(
          id = ns("visc_which_solv_div"),
          uiOutput(ns("visc_which_solv_ui"))
        ),
        div(id = ns("viscfrac_inputs_div"),
            uiOutput(ns("viscfrac_inputs"))),
        # Total fraction indicator + Equalize button, sitting underneath
        # the dynamic fraction inputs.
        # - Total badge: bold white text on a green background when the
        #   sum is at or below 1 (with small tolerance), red when it
        #   exceeds 1.
        # - Equalize button: sets each fraction to 1/n. The Calculate
        #   pipeline already tolerates the rounding error introduced
        #   when n=3 (1/3 × 3 ≠ exactly 1).
        # NOTE on label construction: i18n$t() in this codebase returns
        # a shiny.tag (<span class="i18n" data-key="..."> ... </span>)
        # so it can be re-translated at runtime by use_js(). DO NOT
        # paste0() it — that coerces the tag to its raw HTML string.
        # Build the label as a tagList instead so the tag stays intact.
        div(
          id = ns("visc_total_row_div"),
          style = "display: flex; align-items: center; gap: 10px; margin-top: 6px; margin-bottom: 6px;",
          tags$strong(tagList(i18n$t("Total Fraction"), ":")),
          uiOutput(ns("visc_total_badge"), inline = TRUE),
          actionButton(
            ns("visc_equalize"),
            i18n$t("Equalize"),
            icon = icon("scale-balanced"),
            class = "btn-sm btn-primary",
            style = "margin-left: auto; padding: 4px 12px; font-size: 14px;"
          )
        ),
        # Horizontal divider separating the per-component inputs from
        # the global Fraction Type + Temperature.
        tags$hr(style = "margin-top: 10px; margin-bottom: 10px;"),
        div(
          id = ns("visc_fractype_div"),
          uiOutput(ns("visc_fractype_ui"))
        ),
        div(id = ns("visc_temp_div"),
          uiOutput(ns("visc_temp_ui"))
        ),
        div(
          id = ns("visc_calc_div"),
          actionButton(ns("visc_calc"), i18n$t("Calculate Viscosity"), icon = icon("play"), class = "btn-primary")
          )
      )
    ), # End sidebarPanel

    mainPanel(
      width = 9,
      navlistPanel(
        id = ns("navlist"),
        widths = c(2, 10),
        # `header` arg removed — was a static "Performance Metrics"
        # label that duplicated the main navbar tab name and only
        # pushed the real content (or its placeholder) down.
        # Each navlist tabPanel below wraps its information_text +
        # results_table outputs in a pair of conditionalPanels driven
        # by per-metric output flags (tplate_ready, res_ready, ...).
        # When the flag is FALSE the user sees the empty-state
        # placeholder; when TRUE the real output content shows. The
        # flags are flipped in each metric's apply-click path
        # server-side.
        # NOTE: Explicit `value` parameters enable programmatic tab
        # selection via updateNavlistPanel() regardless of i18n state.
        tabPanel(
          i18n$t("Theoretical Plates"),
          value = "tplate",
          conditionalPanel(condition = "!output.tplate_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate\" to generate output."))),
          conditionalPanel(condition = "output.tplate_ready", ns = ns,
            htmlOutput(ns("tplate_information_text")),
            dataTableOutput(ns("tplate_results_table")))
        ),
        tabPanel(
          i18n$t("Resolution"),
          value = "res",
          conditionalPanel(condition = "!output.res_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate\" to generate output."))),
          conditionalPanel(condition = "output.res_ready", ns = ns,
            htmlOutput(ns("res_information_text")),
            dataTableOutput(ns("res_results_table")))
        ),
        tabPanel(
          i18n$t("Peak-to-Valley Ratio"),
          value = "pv",
          conditionalPanel(condition = "!output.pv_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate\" to generate output."))),
          conditionalPanel(condition = "output.pv_ready", ns = ns,
            htmlOutput(ns("pv_information_text")),
            dataTableOutput(ns("pv_results_table")))
        ),
        tabPanel(
          i18n$t("Retention Factor (k)"),
          value = "retf",
          conditionalPanel(condition = "!output.retf_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate\" to generate output."))),
          conditionalPanel(condition = "output.retf_ready", ns = ns,
            htmlOutput(ns("retf_information_text")),
            dataTableOutput(ns("retf_results_table")))
        ),
        tabPanel(
          i18n$t("Separation Factor"),
          value = "sepf",
          conditionalPanel(condition = "!output.sepf_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate\" to generate output."))),
          conditionalPanel(condition = "output.sepf_ready", ns = ns,
            htmlOutput(ns("sepf_information_text")),
            dataTableOutput(ns("sepf_results_table")))
        ),
        tabPanel(
          i18n$t("Column-Specific Metrics"),
          value = "addmets",
          conditionalPanel(condition = "!output.addmets_ready", ns = ns,
            empty_state_div("table",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate\" to generate output."))),
          conditionalPanel(condition = "output.addmets_ready", ns = ns,
            htmlOutput(ns("addmets_information_text")),
            dataTableOutput(ns("addmets_results_table")))
        ),
        tabPanel(
          i18n$t("Viscosity Calculation"),
          value = "visc",
          conditionalPanel(condition = "!output.visc_ready", ns = ns,
            empty_state_div("calculator",
              i18n$t("Output data will appear here"),
              i18n$t("Click \"Calculate Viscosity\" to generate output."))),
          conditionalPanel(condition = "output.visc_ready", ns = ns,
            htmlOutput(ns("visc_information_text")),
            dataTableOutput(ns("visc_results_table")))
        )
      ) # End navlistPanel
    ) # End mainPanel
  ) # End fluidPage
} # End performance_metrics_ui
