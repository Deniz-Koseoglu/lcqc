# server_modules/tab5_integration_server.R
library(shinyjs)
source(system.file("shiny-app", "utils", "data_loading.R", package = "lcqc"))
source(system.file("shiny-app", "intro", "tab5_intro.R", package = "lcqc"))

integration_server <- function(id, sync, config, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #Reactive version of i18n
    i18n_r <- reactive({i18n})

    # Text shown when a step stops with an error: lcqc's plain-language
    # messages (class 'lcqc_detect_error') are shown on their own,
    # translated; any other error after the translated 'prefix'.
    error_text <- function(e, prefix) {
      tr <- function(x) suppressWarnings(i18n_r()$t(x))
      if (inherits(e, c("lcqc_detect_error", "lcqc_damaged_file"))) tr(conditionMessage(e)) else paste(tr(prefix), conditionMessage(e))
    }

    #Help buttons render (consolidated)
    observe_helpers(withMathJax = TRUE)
    register_help_buttons(output, i18n_r, list(tab5_HELP = "tab5_help_en"))

    #For table translation
    tablang <- reactive({
      list(
        sDecimal = i18n$t("."),
        sInfoThousands = i18n$t(","),
        sProcessing = i18n$t("Processing..."),
        sSearch = i18n$t("Search:"),
        sLengthMenu = i18n$t("Show _MENU_ entries"),
        sInfo = i18n$t("Showing _START_ to _END_ of _TOTAL_ entries"),
        sInfoEmpty = i18n$t("Showing 0 to 0 of 0 entries"),
        sInfoFiltered = i18n$t("(filtered from _MAX_ total entries)"),
        sInfoPostFix = "",
        sLoadingRecords = i18n$t("Loading..."),
        sZeroRecords = i18n$t("No matching records found"),
        sEmptyTable = i18n$t("No data available in table"),
        oPaginate = list(
          sFirst = i18n$t("First"), sPrevious = i18n$t("Previous"),
          sNext = i18n$t("Next"), sLast = i18n$t("Last")
        ),
        oAria = list(
          sSortAscending = i18n$t(": activate to sort column ascending"),
          sSortDescending = i18n$t(": activate to sort column descending")
        ))
    })

    #Update Dropdown lists
    integ_choices <- reactive({
      setNames(c("pdrop", "tskim", "exskim", "gskim"),
               i18n_r()$t(c("Perpendicular Drop",
                            "Tangent Skim",
                            "Exponential Skim",
                            "Gaussian Skim")))
    })

    output$integration_method_ui <- renderUI({
      current <- isolate(input$integration_method)
      sel <- if (!is.null(current)) current else config$integ$method$selected
      selectInput(ns("integration_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Integration Method"),
                    i18n_r()$t("Peak area calculation algorithm"),
                    i18n_r()$t("Select the desired integration method. Options include Gaussian skim, perpendicular drop, tangent skim, and exponential skim."),
                    i18n_r()$t("Integration Method")),
                  choices = integ_choices(), selected = sel)
    })

    # --- Server-rendered inputs for dynamic i18n ---
    output$auto_crit_width_int_ui <- renderUI({
      current <- isolate(input$auto_crit_width_int)
      val <- if (!is.null(current)) current else config$integ$manual_crit$value
      checkboxInput(ns("auto_crit_width_int"),
        label = label_with_tooltip(i18n_r()$t("Determine critical width automatically"), i18n_r()$t("Choose whether the critical width should be determined automatically or specified manually.")),
        value = val)
    })

    output$manual_width_int_ui <- renderUI({
      current <- isolate(input$manual_width_int)
      val <- if (!is.null(current)) current else config$integ$crit_w$value
      range_badge_input(
        ns, "manual_width_int", i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1, max_val = NA, step = 1,
        tooltip = i18n_r()$t("Critical Width — minimum number of consecutive points where the signal lies below the FastChrom baseline that makes the baseline be fitted again (larger values give a less strict baseline correction)"),
        help = input_help(i18n_r()$t("Manual value for the critical width of the FastChrom baselines used during integration (whole number of data points). When it is determined automatically, the smallest inflection-point width of the detected peaks is used."), title = i18n_r()$t("Critical Width")))
    })

    output$integration_skim_ui <- renderUI({
      current <- isolate(input$integration_skim)
      val <- if (!is.null(current)) current else config$integ$skim$value
      range_badge_input(
        ns, "integration_skim", i18n_r()$t("Skim Ratio"),
        value = val,
        min_val = 0.001, max_val = 50, step = 0.001,
        tooltip = i18n_r()$t("Skim Ratio — child-peak-to-valley height ratio threshold; skimming proceeds only when the observed ratio is below this value"),
        help = input_help(i18n_r()$t("Skim Ratio criterion controlling how aggressively parent-child peak pairs are skimmed."), title = i18n_r()$t("Skim Ratio")))
    })

    output$integration_dyson_ui <- renderUI({
      current <- isolate(input$integration_dyson)
      val <- if (!is.null(current)) current else config$integ$dyson$value
      range_badge_input(
        ns, "integration_dyson", i18n_r()$t("Dyson Criterion"),
        value = val,
        min_val = 0.001, max_val = 100, step = 0.001,
        tooltip = i18n_r()$t("Dyson Criterion — parent-to-child peak height ratio threshold; skimming proceeds only when the observed ratio exceeds this value"),
        help = input_help(i18n_r()$t("Dyson Criterion used to resolve overlapping peaks during integration."), title = i18n_r()$t("Dyson Criterion")))
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab5_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "integration_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_int_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "manual_width_int_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "integration_skim_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "integration_dyson_ui", suspendWhenHidden = FALSE)

    # ------------------------------------------------------------
    # Output-area gating: see tab4 server for the rationale.
    # ------------------------------------------------------------
    output$tab5_ready <- reactive({
      isTRUE(sync$integration$completed)
    })
    outputOptions(output, "tab5_ready", suspendWhenHidden = FALSE)

    observe({
      # See tab4 server for the rationale on the dual approach.
      disabled <- !isTRUE(sync$integration$completed)
      if (disabled) {
        shinyjs::addCssClass(id = "integration_output_display",
                             class = "lcqc-output-disabled",
                             asis = FALSE)
      } else {
        shinyjs::removeCssClass(id = "integration_output_display",
                                class = "lcqc-output-disabled",
                                asis = FALSE)
      }
      session$sendCustomMessage("lcqc_toggle_tabset_disabled", list(
        id = ns("integration_output_display"),
        disabled = disabled
      ))
    })

    process_integration <- function(data, method, skim, dyson, crit_w) {
      if (is.null(data)) {
        showNotification(i18n_r()$t("No peak detection data available. Please perform peak detection first."), type = "warning")
        return(NULL)
      }

      tryCatch(
        {
          integration_results <- chrom_skim(
            input = data, # prepared_data
            method = method,
            skim = skim,
            dyson = dyson,
            crit_w = crit_w,
            asprat = 0.75,
            plotset = "make" # Always make the plot for display in Shiny
          )


          return(integration_results)
        },
        error = function(e) {
          showNotification(error_text(e, "Error in integration:"), type = "error")
          return(NULL)
        }
      )
    }

    # Function for styling progress messages
    incProgress_styling <- function(stage) {
      stage
    }

    # -----------------------------------------------------------------
    # Task 18: range checks for Skim Ratio + Dyson Criterion.
    #
    # allow_na = TRUE so the inputs can legitimately sit empty (== the
    # user is using a method like 'pdrop' that doesn't need them, or
    # is otherwise opting out of skim/dyson gating).
    # -----------------------------------------------------------------
    is_integration_skim_valid <- register_range_check(
      input, output, session,
      input_id = "integration_skim",
      min_val = 0.001, max_val = 50,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Skim Ratio"),
      allow_na = TRUE
    )
    is_integration_dyson_valid <- register_range_check(
      input, output, session,
      input_id = "integration_dyson",
      min_val = 0.001, max_val = 100,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Dyson Criterion"),
      allow_na = TRUE
    )

    # Task 18b: Critical Width range check (only when auto checkbox is
    # OFF — the conditionalPanel hides the input otherwise). Max bound
    # reactive on chromatogram length: floor(N/5) where N is the number
    # of points in the most recent peak detection's chromatogram block.
    # NA until peak detection has run.
    crit_w_int_max <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Chromatogram)) return(NA_real_)
      floor(nrow(outs$results$Chromatogram) / 5)
    }
    is_manual_width_int_valid <- register_range_check(
      input, output, session,
      input_id = "manual_width_int",
      min_val = 1, max_val = crit_w_int_max,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Critical Width"),
      allow_na = FALSE  # checkbox handles the "auto" case; numeric must be supplied
    )

    integration_inputs_valid <- reactive({
      crit_w_ok <- if (isTRUE(input$auto_crit_width_int)) TRUE else is_manual_width_int_valid()
      is_integration_skim_valid() && is_integration_dyson_valid() && crit_w_ok
    })

    # Visually toggle both Apply Integration buttons (Basic + Advanced
    # tabs) on validity. Mirrors the pattern used in Smoothing and
    # Peak Detection tabs.
    observe({
      if (isTRUE(integration_inputs_valid())) {
        shinyjs::enable(id = "apply_integration_basic_wrapper")
        shinyjs::enable(id = "apply_integration_advanced_wrapper")
      } else {
        shinyjs::disable(id = "apply_integration_basic_wrapper")
        shinyjs::disable(id = "apply_integration_advanced_wrapper")
      }
    })

    # The integration shown in this tab is sync$integration$outputs: it is
    # cleared (NULL) whenever the peak detection it was made from changes,
    # so the tab never shows the integration of an older chromatogram.
    integrated_data <- reactive({ sync$integration$outputs })

    # New peak detection results (or none, e.g. after another file was
    # loaded): the integration of the earlier peaks no longer applies.
    observeEvent(sync$peak_detection$outputs, {
      sync$integration$outputs <- NULL
      sync$integration$completed <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Manual Peak Filtering changed (another set of excluded peaks): the
    # integration was made for other peaks, so it no longer applies (the
    # later tabs then ask for the integration to be applied again).
    .last_excl_set <- integer(0)
    observeEvent(sync$peak_detection$excluded_peaks, {
      new_set <- sort(unique(as.integer(sync$peak_detection$excluded_peaks)))
      if (identical(new_set, .last_excl_set)) return()
      .last_excl_set <<- new_set
      sync$integration$outputs <- NULL
      sync$integration$completed <- FALSE
    }, ignoreNULL = FALSE)

    # Apply Integration: an error never ends the session; it is shown as a
    # notification and the tab is left without results.
    observeEvent(input$apply_integration, {
      result <- tryCatch(apply_integration_now(), error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        showNotification(error_text(e, "Error in integration:"), type = "error")
        NULL
      })
      sync$integration$outputs <- result
      sync$integration$completed <- !is.null(result) && !is.null(result$plot)
    })

    apply_integration_now <- function() {
      # Task 18: defensive guard. The wrapper-div disable above should
      # already prevent the click, but a savvy user could re-enable in
      # DevTools or fire programmatically. Refuse outright if any
      # configured range check is failing.
      if (!isTRUE(integration_inputs_valid())) {
        showNotification(
          i18n_r()$t("Cannot apply integration: one or more parameters are out of range."),
          type = "error", duration = 5
        )
        return(NULL)
      }

      detected_peaks <- sync$peak_detection$outputs

      # Filter out excluded peaks from peak detection outputs
      excl_peaks <- sync$peak_detection$excluded_peaks
      original_peak_ids <- NULL
      if (!is.null(excl_peaks) && length(excl_peaks) > 0 && !is.null(detected_peaks)) {
        # Create a copy of the outputs with filtered Peak_Extents
        detected_peaks <- detected_peaks
        if (!is.null(detected_peaks$results$Peak_Extents)) {
          pe <- detected_peaks$results$Peak_Extents
          # Filter to only include non-excluded peaks
          detected_peaks$results$Peak_Extents <- pe[!pe$peak %in% excl_peaks, ]
          # Store original peak IDs for mapping back after integration
          original_peak_ids <- detected_peaks$results$Peak_Extents$peak

          # Also filter and re-index the Peaks list if it exists
          if (!is.null(detected_peaks$results$Peaks)) {
            peaks_list <- detected_peaks$results$Peaks
            # Keep only peaks that were not excluded (names like "peak_1", "peak_3", etc.)
            kept_peak_names <- paste0("peak_", original_peak_ids)
            filtered_peaks <- peaks_list[names(peaks_list) %in% kept_peak_names]
            # Rename to sequential peak IDs (peak_1, peak_2, peak_3, ...)
            if (length(filtered_peaks) > 0) {
              names(filtered_peaks) <- paste0("peak_", seq_along(filtered_peaks))
            }
            detected_peaks$results$Peaks <- filtered_peaks
          }

          # Re-index peaks to be sequential (required for chrom_skim)
          if (nrow(detected_peaks$results$Peak_Extents) > 0) {
            detected_peaks$results$Peak_Extents$peak <- seq_len(nrow(detected_peaks$results$Peak_Extents))
          }

          # Also re-index the group column to be sequential (in case entire groups were removed),
          # and split a fused group where excluded peaks sat between kept peaks: the kept peaks
          # on either side no longer share a boundary, so they cannot stay in one group
          if ("group" %in% colnames(detected_peaks$results$Peak_Extents) && length(original_peak_ids) > 0) {
            old_groups <- pe$group[!pe$peak %in% excl_peaks]
            detected_peaks$results$Peak_Extents$group <- cumsum(c(TRUE, diff(old_groups) != 0 | diff(original_peak_ids) != 1))
          }
        }
      }

      withProgress(message = incProgress_styling(i18n_r()$t("Applying Integration")), value = 0, {
        incProgress(0.2, detail = incProgress_styling(i18n_r()$t("Preparing data")))
        # The textual "auto" check is no longer needed — manual_width_int
        # is now a numericInput so the auto_crit_width_int checkbox is
        # the sole source of "auto" mode.
        crit_w_val <- if (isTRUE(input$auto_crit_width_int)) "auto" else as.numeric(input$manual_width_int)
        incProgress(0.4, detail = incProgress_styling(i18n_r()$t("Performing integration")))
        result <- process_integration(
          data = detected_peaks,
          method = input$integration_method,
          skim = input$integration_skim,
          dyson = input$integration_dyson,
          crit_w = crit_w_val
        )
        incProgress(0.8, detail = incProgress_styling(i18n_r()$t("Generating outputs")))
        Sys.sleep(1)

        # Map sequential peak IDs back to original peak IDs if we filtered
        if (!is.null(result) && !is.null(original_peak_ids)) {
          # Map integ_res peak IDs with bounds checking
          if (!is.null(result$integ_res) && "peak" %in% colnames(result$integ_res)) {
            peak_indices <- result$integ_res$peak
            if (all(peak_indices >= 1 & peak_indices <= length(original_peak_ids))) {
              result$integ_res$peak <- original_peak_ids[peak_indices]
            }
          }
          # Map max_marks peak IDs (used for plot labels) with bounds checking
          if (!is.null(result$max_marks) && "peak" %in% colnames(result$max_marks)) {
            peak_indices <- result$max_marks$peak
            if (all(peak_indices >= 1 & peak_indices <= length(original_peak_ids))) {
              result$max_marks$peak <- original_peak_ids[peak_indices]
            }
          }
          # Update plot layer data to use original peak IDs for text labels
          if (!is.null(result$plot)) {
            for (i in seq_along(result$plot$layers)) {
              if (inherits(result$plot$layers[[i]]$geom, "GeomText")) {
                layer_data <- result$plot$layers[[i]]$data
                if (!is.null(layer_data) && "peak" %in% colnames(layer_data)) {
                  result$plot$layers[[i]]$data$peak <- original_peak_ids[layer_data$peak]
                }
                # Also update the static label if present
                if (!is.null(result$plot$layers[[i]]$aes_params$label)) {
                  result$plot$layers[[i]]$aes_params$label <- original_peak_ids
                }
              }
            }
          }
        }

        # The completion flag is flipped in the click path (the Apply
        # observer above), not in output$integration_plot's renderPlotly,
        # which is suspended while hidden by the conditionalPanel until
        # ready is TRUE (a chicken-and-egg deadlock).
        result
      })
    }


    # Render the integration plot
    output$integration_plot <- renderPlotly({
      req(integrated_data())
      if (!is.null(integrated_data()$plot)) {
        plot_object <- integrated_data()$plot
        # Marker layer'ını bul ve güncelle (sabit değerler)
        for (i in seq_along(plot_object$layers)) {
          if (inherits(plot_object$layers[[i]]$geom, "GeomPoint")) {
            # Marker boyutunu küçült ve rengini değiştir
            plot_object$layers[[i]]$aes_params$colour <- "#51cd3b"
            plot_object$layers[[i]]$aes_params$size <- 1.5
          }
        }

        # Remove x-axis trimming from integ_plot to show full chromatogram
        # The original plot uses coord_cartesian(xlim=...) to trim to peak regions
        # We replace with unrestricted coordinates to show the full chromatogram
        plot_object <- plot_object + coord_cartesian(xlim = NULL, ylim = NULL)

        p <- ggplotly(plot_object)

        # Update peak ID labels in text traces to use original peak IDs
        # The max_marks contains the correct (original) peak IDs
        max_marks <- integrated_data()$max_marks
        if (!is.null(max_marks) && "peak" %in% colnames(max_marks)) {
          original_ids <- as.character(max_marks$peak)
          for (i in seq_along(p$x$data)) {
            trace <- p$x$data[[i]]
            # Text traces from geom_text have mode "text" or contain text data
            if (!is.null(trace$mode) && grepl("text", trace$mode)) {
              # Update the text labels if they exist and match the count
              if (!is.null(trace$text) && length(trace$text) == length(original_ids)) {
                p$x$data[[i]]$text <- original_ids
              }
            }
          }
        }

        # Translation mapping for integration methods
        legend_translations <- list(
          "PD" = i18n_r()$t("Perpendicular Drop"),
          "TF" = i18n_r()$t("Tangent Skim"),
          "EF" = i18n_r()$t("Exponential Skim"),
          "GF" = i18n_r()$t("Gaussian Skim"),
          "TT" = i18n_r()$t("Tangent Skim"),
          "ET" = i18n_r()$t("Exponential Skim"),
          "GT" = i18n_r()$t("Gaussian Skim")
        )

        # Update trace names for legend
        for (i in seq_along(p$x$data)) {
          trace_name <- p$x$data[[i]]$name
          if (!is.null(trace_name) && trace_name %in% names(legend_translations)) {
            p$x$data[[i]]$name <- legend_translations[[trace_name]]
          }
        }

        p %>%
          layout(
            title = list(text = i18n_r()$t("Chromatogram with integration baselines")),
            xaxis = list(title = i18n_r()$t("Time (min)")),
            yaxis = list(title = i18n_r()$t("Signal (pre-processed)")),
            legend = list(x = 1, y = 1, xanchor = "right", yanchor = "top", title = list(text = ""))
          )
      } else {
        showNotification(i18n_r()$t("Integration plot could not be generated."), type = "warning")
        return(NULL)
      }
    })


    # Render the results table
    #Table colnames
    integ_prettynames <- reactive({c(
      i18n_r()$t("Group ID"),
      i18n_r()$t("Peak ID"),
      i18n_r()$t("Left Boundary Retention Time"),
      i18n_r()$t("Initial Peak Apex Retention Time"),
      i18n_r()$t("Accurate Peak Apex Retention Time"),
      i18n_r()$t("Right Boundary Retention Time"),
      i18n_r()$t("Left Boundary Integration Type"),
      i18n_r()$t("Right Boundary Integration Type"),
      i18n_r()$t("Peak Integration Type"),
      i18n_r()$t("Peak Area")
    )
    })

    #Render table
      output$integration_results_table <- DT::renderDataTable({
      req(integrated_data())
      if (!is.null(integrated_data()$integ_res)) {
        tabdata <- integrated_data()$integ_res
        tabdata <- tabdata[,!colnames(tabdata) %in% c("true_conds", "failed_conds")]
        dt <- DT::datatable(tabdata, extensions = "Buttons", rownames = FALSE, colnames = integ_prettynames(),
                            options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                           buttons = list(
                                             list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                                                  action = copy_button_no_popup(
                                                    copy_label = i18n_r()$t("Copy"),
                                                    copied_label = i18n_r()$t("Copied!")
                                                  )),
                                             list(extend = "csv", filename = generate_filename_with_timestamp("integration")),
                                             list(extend = "excel", filename = generate_filename_with_timestamp("integration")),
                                             list(extend = "pdf", filename = generate_filename_with_timestamp("integration"))
                                           )))
        dt %>%
          formatRound(columns = c("start_rt", "end_rt", "apex_rt", "acc_apex_rt", "pa"), digits = 3)
      } else {
        return(NULL)
      }
    })

    # Render the summary information text
    output$integration_information_text <- renderUI({
      req(integrated_data())
      if (!is.null(integrated_data()$information)) {

        # Get selected skim method name
        selected_skim_names <- get_selected_names(input$skim_method, skim_choices())

        html_content <- translate_info(
          integrated_data()$information,
          i18n_r(),
          methods = list(skim = selected_skim_names)
        )

        # Add excluded peaks statement if any are excluded
        excl <- sync$peak_detection$excluded_peaks
        excluded_statement <- ""
        if (!is.null(excl) && length(excl) > 0) {
          pe <- sync$peak_detection$outputs$results$Peak_Extents
          n_total <- if (!is.null(pe)) nrow(pe) else 0
          n_excl <- length(excl)
          excluded_statement <- sprintf(
            "<p style='color: #856404; background: #fff3cd; padding: 8px; border-radius: 4px; margin-top: 10px;'><strong>%s:</strong> %s</p>",
            i18n_r()$t("Manual Peak Filtering"),
            sprintf(i18n_r()$t("%d of %d peaks were excluded prior to integration (Peak IDs: %s)."),
                    n_excl, n_total, paste(excl, collapse = ", "))
          )
        }

        HTML(paste0("<h4>", i18n_r()$t("Integration Summary Information"), "</h4><hr>", html_content, excluded_statement))
      } else {
        HTML(paste0("<p>", i18n_r()$t("Integration was not yet run. No summary information available."), "</p>"))
      }
    })

    # Display the selected integration method in the Advanced tab
    output$selected_integration_method <- reactive({
      #Output the value for use in UI (include the NAME of the choice in selectInput or other module, rather than the value)
      integnms <- integ_choices()
      names(integnms)[integnms %in% input$integration_method]
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "selected_integration_method", suspendWhenHidden = FALSE)

})
}
