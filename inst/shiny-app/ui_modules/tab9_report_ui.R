report_ui <- function(id, config, i18n) {
  ns <- NS(id)

  # Helper: render a Specification textInput whose initial value
  # AND disabled state reflect its paired metric checkbox's config
  # default.
  #
  # QUADRUPLE-REDUNDANT DISABLE APPROACH:
  # Something in this app's specific render pipeline (modules +
  # tabPanel + shiny.i18n DOM rewriter) was undoing single-mechanism
  # disable approaches at initial-render time. The fix uses four
  # parallel mechanisms, any one of which is sufficient on its own
  # but together guarantee the field starts disabled:
  #
  #   1. Native HTML `disabled` attribute on <input>.
  #   2. shinyjs-disabled CSS class on <input>.
  #   3. Inline style="background-color:#e9ecef; pointer-events:none;
  #      opacity:0.65; cursor:not-allowed" — cannot be overridden
  #      by framework code short of explicitly removing the inline
  #      style attribute.
  #   4. Inline <script> that re-applies all of the above at four
  #      escalating timeouts (0/50/200/500 ms) to catch any post-
  #      render strip of the attributes.
  #
  # When the user ticks the checkbox, the server observer:
  #   - calls shinyjs::enable() to remove disabled attr + class
  #   - also runs JS via shinyjs::runjs() to clear the inline style
  spec_input <- function(sid, metric_on, value, placeholder) {
    init_val <- if (isTRUE(metric_on)) value else ""
    ti <- textInput(ns(sid), label = "", value = init_val, placeholder = placeholder)
    if (!isTRUE(metric_on)) {
      ti$children <- lapply(ti$children, function(node) {
        if (inherits(node, "shiny.tag") && identical(node$name, "input")) {
          node <- htmltools::tagAppendAttributes(
            node,
            disabled = "disabled",
            class    = "shinyjs-disabled",
            style    = "background-color: #e9ecef; pointer-events: none; opacity: 0.65; cursor: not-allowed;"
          )
        }
        node
      })
      target_id <- ns(sid)
      ti <- htmltools::tagList(
        ti,
        tags$script(htmltools::HTML(sprintf(
          paste0(
            "(function(){",
            "  var id='%s';",
            "  function apply(){",
            "    var el=document.getElementById(id);",
            "    if(el){",
            "      el.disabled=true;",
            "      el.classList.add('shinyjs-disabled');",
            "      el.style.backgroundColor='#e9ecef';",
            "      el.style.pointerEvents='none';",
            "      el.style.opacity='0.65';",
            "      el.style.cursor='not-allowed';",
            "    }",
            "  }",
            "  apply();",
            "  setTimeout(apply,50);",
            "  setTimeout(apply,200);",
            "  setTimeout(apply,500);",
            "})();"
          ),
          target_id
        )))
      )
    }
    ti
  }
  `%||%` <- function(a, b) if (is.null(a)) b else a

  # Helper: render the Peak Names / Peak Concentrations textInput
  # with a small tracker badge slot next to the label (Task 34).
  # The badge is rendered by the server (`output[[paste0(sid, "_tracker_badge")]]`)
  # and shows the count of peaks still needing a value.
  tracker_input <- function(sid, label_text, value, placeholder, help_text = NULL) {
    label_children <- list(label_text)
    if (!is.null(help_text)) label_children <- c(label_children, list(input_help(help_text, title = label_text)))
    tagList(
      tags$label(
        class = "control-label",
        style = "display: flex; align-items: center; justify-content: space-between; gap: 8px;",
        do.call(tags$span, label_children),
        tags$span(
          style = "margin-left: auto;",
          uiOutput(ns(paste0(sid, "_tracker_badge")), inline = TRUE)
        )
      ),
      textInput(ns(sid), label = NULL, value = value, placeholder = placeholder)
    )
  }

  # Helper: render a Metric checkbox with a tooltip-on-hover. Uses
  # the same `data-has-tooltip="true"` + hidden lcqc-tooltip-source
  # span pattern as range_badge_input, so shiny.i18n's JS sync keeps
  # the tooltip text in step with the user's selected language.
  metric_checkbox <- function(cid, label_text, value, tooltip_text) {
    cb <- checkboxInput(ns(cid), label_text, value = value)
    # Zero out the outer form-group's margins so the .checkbox div
    # below can sit at its natural height without external offset.
    cb$attribs$style <- paste(cb$attribs$style %||% "", "margin: 0;")
    # Walk the tag tree to find the <label> and stamp the tooltip
    # plumbing onto it. checkboxInput produces:
    #   div.form-group → div.checkbox → label → (input, span(label))
    cb$children <- lapply(cb$children, function(outer) {
      if (inherits(outer, "shiny.tag") && identical(outer$attribs$class, "checkbox")) {
        # Zero margins on the .checkbox div itself.
        outer$attribs$style <- paste(outer$attribs$style %||% "", "margin: 0;")
        outer$children <- lapply(outer$children, function(node) {
          if (inherits(node, "shiny.tag") && identical(node$name, "label")) {
            node$attribs$`data-has-tooltip` <- "true"
            # Defensive initial title=, in case JS hasn't sync'd yet.
            initial_text <- tryCatch({
              flatten <- function(n) {
                if (inherits(n, "shiny.tag")) paste(unlist(lapply(n$children, flatten)), collapse = "")
                else if (is.list(n)) paste(unlist(lapply(n, flatten)), collapse = "")
                else as.character(n)
              }
              tt <- if (inherits(tooltip_text, "shiny.tag")) flatten(tooltip_text) else as.character(tooltip_text)
              tt <- trimws(tt)
              if (length(tt) != 1 || !nzchar(tt)) "" else tt
            }, error = function(e) "")
            node$attribs$title <- initial_text
            node$attribs$style <- paste(node$attribs$style %||% "", "cursor: help; margin: 0; display: flex; align-items: center; gap: 4px;")
            # Inject the hidden source span at end of label's children
            tooltip_node <- tags$span(
              class = "lcqc-tooltip-source",
              style = "display: none;",
              tooltip_text
            )
            node$children <- c(node$children, list(tooltip_node))
          }
          node
        })
      }
      outer
    })
    cb
  }

  # Helper: 2-column "Metric / Specification" header row for the
  # metric sections (Task 37). Uses inline flexbox to match the
  # rendering pattern of the data rows below.
  metric_header_row <- function() {
    div(
      style = "display: flex; align-items: center; gap: 10px; margin-bottom: 4px;",
      div(style = "width: 60px; flex-shrink: 0;", tags$strong(i18n$t("Metric"))),
      div(style = "flex: 1;", tags$strong(i18n$t("Specification")))
    )
  }

  # Helper: a single Metric/Specification ROW using inline flexbox.
  # Bypasses the Bootstrap column system entirely so the alignment
  # is driven by flexbox `align-items: center` only — no Bootstrap
  # column padding-top, no .form-group margins, no .checkbox margins
  # in the way. Robust against any external CSS interference.
  metric_row <- function(checkbox_tag, spec_tag) {
    div(
      style = "display: flex; align-items: center; gap: 10px; margin-bottom: 6px;",
      div(
        style = "width: 60px; flex-shrink: 0; display: flex; align-items: center;",
        checkbox_tag
      ),
      div(
        style = "flex: 1;",
        spec_tag
      )
    )
  }


  fluidPage(includeCSS("www/fileInput.css"),
    shinyjs::useShinyjs(),
    # Task 32 — alignment fixes for the metric rows and Report Content
    # field rows. We use a tag$style block here so we don't need to
    # modify the wider stylesheet or touch every fluidRow call.
    #
    #   .lcqc-tab9-metric-row : applied at row level via the parent
    #       div IDs (tplate_inputs_div / asymmetry_inputs_div). Each
    #       row's .row becomes flex with items vertically centered,
    #       and the form-group margin is zeroed so spec textInputs
    #       sit at the same baseline as their checkbox counterparts.
    #
    #   #rep-report_content_div .form-group : Report Content fields
    #       are tightened with reduced vertical spacing between rows.
    tags$style(htmltools::HTML("
      /* Report Content rows: vertically centre the labels with their
         textAreaInputs, and tighten the inter-row spacing so the
         section reads more compactly. */
      #rep-report_content_section_div .row {
        display: flex;
        align-items: center;
      }
      #rep-report_content_section_div .row .form-group {
        margin-bottom: 4px;
      }
      /* Metric rows now use inline flexbox (see metric_row helper).
         No CSS rules needed for the metric/spec alignment — the
         inline styles handle it. */
    ")),
    fluidRow(
      column(
        width = 3, # First Column

        shiny::wellPanel(

          # Display the tab title and HELP icon
          div(id = "tab9_title_div",
             style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
             h3(i18n$t("Reporting"), style = "margin:0; line-height:1;"),
             uiOutput(ns("tab9_HELP"), inline = TRUE)),
          tags$h3(i18n$t("Report Options")),
          div(
            id = ns("which_chart_div"),
            uiOutput(ns("which_chart_ui"))
          ),
          div(
            id = ns("peak_indices_div"),
            uiOutput(ns("peak_indices_ui")),
            actionButton(ns("visual_select_peaks"), i18n$t("Visual Select"), icon = icon("list-ul"), class = "btn-sm btn-success")
          ),
          hr(),
          div(
            id = ns("pnms_div"),
            uiOutput(ns("pnms_ui"))
          ),
          div(
            id = ns("pconcs_div"),
            uiOutput(ns("pconcs_ui"))
          ),
          div(
            id = ns("unitconc_div"),
            uiOutput(ns("tpars_unitc_ui"))
          )
        )
      ),
      column(
        width = 3, # Second Column
        shiny::wellPanel(
          # margin-top:0 aligns this title with the "Reporting" h3 in column 1
          # (which sits flush at the top of its wellPanel); default h3 top margin
          # would otherwise push it ~20px lower.
          tags$h3(i18n$t("Theoretical Plates"), style = "margin-top: 0;"),
          # (how many metrics are ticked, of the most the results table of the report has room for)
          uiOutput(ns("metric_limit_ui")),
          # (Phase 3: the specifications of an armed method version, design/phase3_certificates_spec.md 6.5)
          uiOutput(ns("arm_spec_note")),
          div(
            id = ns("tplate_inputs_div"),
            uiOutput(ns("metric_header_row_tplate_ui")),
            metric_row(
              uiOutput(ns("metric_USP_ui")),
              spec_input("spec_USP", !isFALSE(config$rpr$metric_USP), config$rpr$spec_USP %||% "", ">10000")
            ),
            metric_row(
              uiOutput(ns("metric_TAN_ui")),
              spec_input("spec_TAN", config$rpr$metric_TAN, config$rpr$spec_TAN, ">10000")
            ),
            metric_row(
              uiOutput(ns("metric_AH_ui")),
              spec_input("spec_AH", config$rpr$metric_AH, config$rpr$spec_AH, ">10000")
            ),
            metric_row(
              uiOutput(ns("metric_S5_ui")),
              spec_input("spec_S5", config$rpr$metric_S5, config$rpr$spec_S5, ">10000")
            ),
            metric_row(
              uiOutput(ns("metric_EMG_ui")),
              spec_input("spec_EMG", config$rpr$metric_EMG, config$rpr$spec_EMG, ">10000")
            ),
            # (LCQC 1.5.0: the plate number from statistical moments and the plate numbers corrected for the instrument)
            metric_row(
              uiOutput(ns("metric_MOM_ui")),
              spec_input("spec_MOM", isTRUE(config$rpr$metric_MOM), config$rpr$spec_MOM %||% "", ">10000")
            ),
            metric_row(
              uiOutput(ns("metric_NC_USP_ui")),
              spec_input("spec_NC_USP", isTRUE(config$rpr$metric_NC_USP), config$rpr$spec_NC_USP %||% "", ">10000")
            ),
            metric_row(
              uiOutput(ns("metric_NC_MOM_ui")),
              spec_input("spec_NC_MOM", isTRUE(config$rpr$metric_NC_MOM), config$rpr$spec_NC_MOM %||% "", ">10000")
            ),
            uiOutput(ns("new_plate_note_ui"))
          ),
          hr(),
          tags$h3(i18n$t("Asymmetry Metrics")),
          div(
            id = ns("asymmetry_inputs_div"),
            uiOutput(ns("metric_header_row_asym_ui")),
            metric_row(
              uiOutput(ns("metric_As_ui")),
              spec_input("spec_As", config$rpr$metric_As, config$rpr$spec_As, "0.8-1.2")
            ),
            metric_row(
              uiOutput(ns("metric_Tf_ui")),
              spec_input("spec_Tf", config$rpr$metric_Tf, config$rpr$spec_Tf, "0.8-1.2")
            ),
            div(
              id = ns("add_tpa_div"),
              uiOutput(ns("add_tpa_ui"))
            )
          ),
          hr(),
          # Signal-to-noise ratio, plates per metre and relative retention
          tags$h3(i18n$t("Other Metrics")),
          div(
            id = ns("other_metrics_inputs_div"),
            uiOutput(ns("metric_header_row_other_ui")),
            metric_row(
              uiOutput(ns("metric_SN_ui")),
              spec_input("spec_SN", config$rpr$metric_SN, config$rpr$spec_SN %||% "", ">10")
            ),
            metric_row(
              uiOutput(ns("metric_NM_ui")),
              spec_input("spec_NM", config$rpr$metric_NM, config$rpr$spec_NM %||% "", ">50000")
            ),
            metric_row(
              uiOutput(ns("metric_RRT_ui")),
              spec_input("spec_RRT", config$rpr$metric_RRT, config$rpr$spec_RRT %||% "", "0.9-1.1")
            ),
            metric_row(
              uiOutput(ns("metric_K_ui")),
              spec_input("spec_K", config$rpr$metric_K, config$rpr$spec_K %||% "", "2-10")
            ),
            metric_row(
              uiOutput(ns("metric_RS_ui")),
              spec_input("spec_RS", config$rpr$metric_RS, config$rpr$spec_RS %||% "", ">2.0")
            ),
            uiOutput(ns("rrt_note_ui"))
          ),
          hr(),
          div(
            tags$h3(i18n$t("Column-Specific Metrics")),
            div(
              id = ns("add_addmets_div"),
              uiOutput(ns("add_addmets_ui"))
            ),
            div(
              id = ns("add_pcap_div"),
              uiOutput(ns("add_pcap_ui"))
            ),
            uiOutput(ns("pcap_note_ui"))
          )
        )
      ),
      column(
        width = 4, # Third Column
        shiny::wellPanel(
          tags$h3(i18n$t("Report Content"), style = "margin-top: 0;"),
          div(
            id = ns("report_content_section_div"),
            div(
            id = ns("document_number_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Document Number"))),
              column(8, textAreaInput(ns("tpars_dnum"), NULL, rows = 1, value = config$rpr$tpars_dnum, placeholder = "LC-C18-2024-0001"))
            )
          ),
          div(
            id = ns("operator_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Operator"))),
              column(8, textAreaInput(ns("tpars_oper"), NULL, rows = 1, value = config$rpr$tpars_oper))
            )
          ),
          tags$h4(i18n$t("Product Information")),
          div(
            id = ns("column_serial_number_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Column Serial Number"))),
              column(8, textAreaInput(ns("tpars_sn"), NULL, rows = 1, value = config$rpr$tpars_sn, placeholder = "C18-2024000001"))
            ),
            # Database (Phase 2): with a database open, Enter in this field links
            # the analysis to the column of that serial number (the server says
            # when a database is open; without one, Enter works as before)
            tags$script(HTML(sprintf(paste0(
              "if (!window.lcqcDbOnHandler) { window.lcqcDbOnHandler = true; ",
              "try { Shiny.addCustomMessageHandler('lcqc_db_on', function(m) { window.lcqcDbOn = !!m.on; }); } catch (err) {} }",
              "$(document).on('keydown', '#%s', function(e) { if (e.key === 'Enter' && window.lcqcDbOn) { e.preventDefault(); ",
              "Shiny.setInputValue('db_serial_enter', {value: $(this).val(), n: Date.now()}, {priority: 'event'}); } });"),
              ns("tpars_sn"))))
          ),
          div(
            id = ns("column_part_number_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Column Part Number"))),
              column(8, textAreaInput(ns("tpars_pn"), NULL, rows = 1, value = config$rpr$tpars_pn, placeholder = "L-C182546510"))
            )
          ),
          div(
            id = ns("column_description_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Column Description"))),
              column(8, textAreaInput(ns("tpars_desc"), NULL, rows = 3, value = config$rpr$tpars_desc, placeholder = "C18 (250 x 4.6 mm, 5 µm, 10 nm)"))
            )
          ),
          div(
            id = ns("batch_number_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Batch Number"))),
              column(8, textAreaInput(ns("tpars_bn"), NULL, rows = 1, value = config$rpr$tpars_bn, placeholder = "20240000001"))
            )
          ),
          tags$h4(i18n$t("Analytical Method")),
          div(
            id = ns("mobile_phase_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Mobile Phase"))),
              column(8, textAreaInput(ns("tpars_mp"), NULL, rows = 1, value = config$rpr$tpars_mp, placeholder = "70:30 MeOH:H2O"))
            )
          ),
          div(
            id = ns("shipment_phase_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Shipment Phase"))),
              column(8, textAreaInput(ns("tpars_sp"), NULL, rows = 3, value = config$rpr$tpars_sp, placeholder = "80:20 IPA:H2O"))
            )
          ),
          div(
            id = ns("back_pressure_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Back Pressure (bar)"))),
              column(8, textAreaInput(ns("tpars_bp"), NULL, rows = 1, value = config$rpr$tpars_bp, placeholder = "126"))
            )
          ),
          div(
            id = ns("flow_rate_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Flow Rate (mL/min)"))),
              column(8, textAreaInput(ns("tpars_flow"), NULL, rows = 1, value = config$rpr$tpars_flow, placeholder = "1.0"))
            )
          ),
          div(
            id = ns("column_temperature_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Column Temperature (°C)"))),
              column(8, textAreaInput(ns("tpars_temp"), NULL, rows = 1, value = config$rpr$tpars_temp, placeholder = "30"))
            )
          ),
          div(
            id = ns("injection_volume_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Injection Volume (µL)"))),
              column(8, textAreaInput(ns("tpars_inj"), NULL, rows = 1, value = config$rpr$tpars_inj, placeholder = "20"))
            )
          ),
          # (optional: printed in the method block of the report only when given)
          div(
            id = ns("detection_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Detection"))),
              column(8, textAreaInput(ns("tpars_detect"), NULL, rows = 1, value = config$rpr$tpars_detect %||% "", placeholder = "UV 254 nm"))
            )
          ),
          div(
            id = ns("instrument_div"),
            fluidRow(
              column(4, tags$label(i18n$t("Instrument"))),
              column(8, textAreaInput(ns("tpars_instr"), NULL, rows = 1, value = config$rpr$tpars_instr %||% "", placeholder = "HPLC-01"))
            )
          )
          )   # close report_content_section_div
        )
      ),
      column(
        width = 2, # Fourth Column
        shiny::wellPanel(
          tags$h3(i18n$t("Output Settings"), style = "margin-top: 0;"),
          div(
            id = ns("asprat_div"),
            uiOutput(ns("asprat_ui"))
          ),
          div(id = ns("asprat_tpa_div"),
              uiOutput(ns("asprat_tpa_ui"))
          ),
          div(
            id = ns("fontsize_div"),
            uiOutput(ns("fontsize_ui"))
          ),
          uiOutput(ns("clogo_div")),
          tags$h3(i18n$t("Report Generation"), style = "margin-top: 10px;"),
          div(
            id = ns("expath_div"),
            uiOutput(ns("expath_ui"))
          ),
          uiOutput(ns("browse_expath_div")),
          div(
            id = ns("generate_report_div"),
            style = "margin-top: 12px;",
            actionButton(ns("generate_report"), i18n$t("Generate Report"), class = "btn-primary btn-lg", style = "width: 100%;")
          ),
          # (Phase 3: Preview certificate, shown when the linked column's method version has named peaks, specifications
          # and a certificate template; design/phase3_certificates_spec.md 6.2)
          uiOutput(ns("arm_preview_ui")),
          # (Phase 6: Save chromatogram as ANDI (.cdf); utils/db_lims_export.R)
          uiOutput(ns("andi_ui")),
          div(
            id = ns("render_log_div"),
            htmlOutput(ns("render_log"))
          )
        )
      )
    )
  )
}
