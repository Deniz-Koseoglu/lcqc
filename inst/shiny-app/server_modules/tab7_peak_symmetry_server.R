# server_modules/tab7_peak_symmetry_server.R
library(shinyjs)
source(system.file("shiny-app", "intro", "tab7_intro.R", package = "lcqc"))
source(system.file("shiny-app", "utils", "helper.R", package = "lcqc"))

peak_symmetry_server <- function(id, sync, config, i18n) {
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
    register_help_buttons(output, i18n_r, list(tab7_HELP = "tab7_help_en"))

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
    symm_choices <- reactive({
      setNames(c("all", "Tf", "As", "tpa"),
               i18n_r()$t(c("All Available",
               "USP Tailing Factor (Tf)",
               "Asymmetry Factor (As)",
               "Total Peak Analysis (TPA)")))
    })

    # ---------------------------------------------------------------
    # Critical Width range check. Only meaningful when the auto
    # checkbox is OFF — conditionalPanel hides the input otherwise.
    # Max bound reactive on chromatogram length (floor(N/5)).
    # ---------------------------------------------------------------
    crit_w_psym_max <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Chromatogram)) return(NA_real_)
      floor(nrow(outs$results$Chromatogram) / 5)
    }
    is_symmetry_crit_w_valid <- register_range_check(
      input, output, session,
      input_id = "symmetry_crit_w",
      min_val = 1, max_val = crit_w_psym_max,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Critical Width"),
      allow_na = FALSE
    )

    symmetry_inputs_valid <- reactive({
      if (isTRUE(input$auto_crit_width_symm)) TRUE else is_symmetry_crit_w_valid()
    })

    # Number of detected peaks (from Peak_Extents). Used by the
    # peak-indices badge below to show "1–N (X left)" countdown
    # next to the "Peaks" textInput's label. When peaks are excluded,
    # shows "X peaks left" instead.
    n_peaks_psym <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NA_real_)
      nrow(outs$results$Peak_Extents)
    }

    # Reactive for count of available (non-excluded) peaks
    n_available_psym <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NA_integer_)
      n_total <- nrow(outs$results$Peak_Extents)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0) {
        return(as.integer(n_total - length(excl)))
      }
      as.integer(n_total)
    }

    # Register the badge for the "Peaks" textInput. The returned
    # reactives are not currently wired into Apply-button logic
    # because the field is optional (server observer auto-populates
    # it with resolved peak IDs) — but the badge still gives the
    # user feedback on what's valid.
    register_peak_indices_badge(
      input, output, session,
      input_id    = "symmetry_peaks_manual",
      n_peaks     = n_peaks_psym,
      i18n_r      = i18n_r,
      n_available = n_available_psym
    )

    # Disable the Peaks text input - users must use Visual Select or
    # Include all resolved peaks buttons to change the value.
    observe({
      shinyjs::disable(id = "symmetry_peaks_manual")
    })

    # Visually toggle both Apply Modelling buttons (Basic + Advanced)
    # in sync with the range check.
    observe({
      if (isTRUE(symmetry_inputs_valid())) {
        shinyjs::enable(id = "apply_symmetry_basic_wrapper")
        shinyjs::enable(id = "apply_symmetry_advanced_wrapper")
      } else {
        shinyjs::disable(id = "apply_symmetry_basic_wrapper")
        shinyjs::disable(id = "apply_symmetry_advanced_wrapper")
      }
    })

    # ---------------------------------------------------------------
    # Modelled Peaks Plot tab is only meaningful when TPA is selected
    # (chrom_asym only generates plots for tpa method, see chrom_asym
    # line ~143). Hide the tab when TPA isn't among selected methods.
    #
    # IMPORTANT: input$symmetry_method is built via renderUI() below, so
    # it's NULL on first server startup. We guard the observer with
    # req() so it only fires once the input exists. We also use
    # session$ns() explicitly when calling hideTab/showTab — the
    # automatic namespacing inside modules has caused issues for some
    # users, so we resolve the ID at the call site to be safe.
    # ---------------------------------------------------------------
    tpa_selected <- reactive({
      m <- input$symmetry_method
      if (is.null(m)) return(NULL)  # signal "unknown" — observer won't fire
      isTRUE(any("tpa" %in% m)) || isTRUE(any("all" %in% m))
    })

    observe({
      sel <- tpa_selected()
      req(!is.null(sel))  # wait until symmetry_method has rendered
      # Use the namespaced inputId directly. The session= argument
      # to hideTab/showTab is what handles ns resolution.
      if (isTRUE(sel)) {
        showTab(inputId = "deconvolution_asym_output_display",
                target = "modelled_peaks_plot",
                session = session)
      } else {
        hideTab(inputId = "deconvolution_asym_output_display",
                target = "modelled_peaks_plot",
                session = session)
      }
    })

    output$symmetry_method_ui <- renderUI({
      current <- isolate(input$symmetry_method)
      sel <- if (!is.null(current)) current else config$psym$method$selected
      selectInput(ns("symmetry_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Modelling Method"),
                    i18n_r()$t("Peak asymmetry calculation method"),
                    i18n_r()$t("Select the method(s) for calculating peak asymmetry, such as USP Tailing Factor (Tf), Asymmetry Factor (As), or Total Peak Analysis (TPA)."),
                    i18n_r()$t("Modelling Method")),
                  choices = symm_choices(), selected = sel, multiple = TRUE)
    })

    symmopt_choices <- reactive({
      setNames(c("nlp", "optim"),
               i18n_r()$t(c("Non-Linear Programming",
                            "Nelder-Mead")))
    })

    output$symmetry_optmet_ui <- renderUI({
      current <- isolate(input$symmetry_optmet)
      sel <- if (!is.null(current)) current else config$psym$optmet$selected
      selectInput(ns("symmetry_optmet"),
                  label = label_tooltip_help(
                    i18n_r()$t("Optimization Method"),
                    i18n_r()$t("Algorithm for Gaussian fitting"),
                    i18n_r()$t("Select the optimization method used for iterative Gaussian fitting, particularly relevant for Total Peak Analysis (TPA)."),
                    i18n_r()$t("Optimization Method")),
                  choices = symmopt_choices(),
                  selected = sel)
    })

    # --- Inputs converted to server-rendered for i18n support ---

    output$symmetry_peaks_manual_ui <- renderUI({
      current <- isolate(input$symmetry_peaks_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns,
        input_id = "symmetry_peaks_manual",
        label_text = i18n_r()$t("Peaks"),
        value = val,
        tooltip = i18n_r()$t("Peak indices to model. Use Visual Select or Include all resolved peaks buttons to choose peaks.")
      )
    })

    output$auto_crit_width_symm_ui <- renderUI({
      current <- isolate(input$auto_crit_width_symm)
      val <- if (!is.null(current)) current else config$psym$manual_crit_s$value
      checkboxInput(ns("auto_crit_width_symm"),
                    label = label_with_tooltip(
                      i18n_r()$t("Determine critical width automatically"),
                      i18n_r()$t("Use the smallest inflection-point width of the detected peaks as the critical width of the FastChrom baselines; untick to enter it manually.")
                    ),
                    value = val)
    })

    output$symmetry_crit_w_ui <- renderUI({
      current <- isolate(input$symmetry_crit_w)
      val <- if (!is.null(current)) current else config$psym$crit_w$value
      range_badge_input(
        ns = ns,
        input_id = "symmetry_crit_w",
        label_text = i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1,
        max_val = crit_w_psym_max(),
        step = 1,
        tooltip = i18n_r()$t("Manual critical width for peak symmetry analysis. Must be within the valid range.")
      )
    })

    output$show_widths_ui <- renderUI({
      current <- isolate(input$show_widths)
      val <- if (!is.null(current)) current else config$psym$show_widths$value
      checkboxInput(ns("show_widths"),
                    label = label_with_tooltip(
                      i18n_r()$t("Show widths"),
                      i18n_r()$t("Display peak width measurements (A and B values) at different height percentages in the results table.")
                    ),
                    value = val)
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab7_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "symmetry_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "symmetry_optmet_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "symmetry_peaks_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_symm_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "symmetry_crit_w_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "show_widths_ui", suspendWhenHidden = FALSE)

    # ------------------------------------------------------------
    # Output-area gating: see tab4 server for the rationale.
    # ------------------------------------------------------------
    output$tab7_ready <- reactive({
      isTRUE(sync$symmetry$completed)
    })
    outputOptions(output, "tab7_ready", suspendWhenHidden = FALSE)

    observe({
      # Belt-and-suspenders: addCssClass (works when id maps to a
      # single element) PLUS sendCustomMessage with the
      # lcqc_toggle_tabset_disabled handler, which sets inline
      # styles directly on every <a> inside the tabset's
      # <ul class='nav-tabs'>. Inline styles are immune to CSS
      # specificity issues from Bootstrap themes.
      disabled <- !isTRUE(sync$symmetry$completed)
      if (disabled) {
        shinyjs::addCssClass(id = "deconvolution_asym_output_display",
                             class = "lcqc-output-disabled",
                             asis = FALSE)
      } else {
        shinyjs::removeCssClass(id = "deconvolution_asym_output_display",
                                class = "lcqc-output-disabled",
                                asis = FALSE)
      }
      session$sendCustomMessage("lcqc_toggle_tabset_disabled", list(
        id = ns("deconvolution_asym_output_display"),
        disabled = disabled
      ))
    })

    # Auto-populate symmetry_peaks_manual with baseline-resolved peak
    # IDs whenever peak detection completes. The "all" sentinel from
    # legacy configs is treated as a request to refresh too.
    # NOTE: Excluded peaks are filtered out from the results.
    .resolved_peak_ids <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(integer(0))
      pe <- outs$results$Peak_Extents
      # Get baseline-resolved peak IDs (or all if no ptype column)
      if (!"ptype" %in% colnames(pe)) {
        ids <- pe$peak
      } else {
        ids <- pe$peak[pe$ptype == "B"]
      }
      # Exclude any manually excluded peaks
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0) {
        ids <- ids[!ids %in% excl]
      }
      ids
    }

    observe({
      req(sync$peak_detection$outputs)
      # Also take reactive dependency on excluded_peaks so we update when peaks are excluded
      excl <- sync$peak_detection$excluded_peaks
      cur <- input$symmetry_peaks_manual
      ids <- .resolved_peak_ids()
      # Only auto-populate if the field is empty, "all", or stale (legacy).
      if (is.null(cur) || !nzchar(cur) || identical(trimws(cur), "all")) {
        updateTextInput(session, "symmetry_peaks_manual",
                        value = paste(ids, collapse = ","))
      }
    })

    # Manual Peak Filtering changed (another set of excluded peaks): the
    # symmetry results may hold peaks that are now excluded, so they are
    # cleared, and the peak selection is rebuilt from the current peak
    # detection (resolved peaks minus the excluded ones; re-included peaks
    # come back). (clear_symmetry is defined below; it runs later.)
    .last_excl_set <- integer(0)
    observeEvent(sync$peak_detection$excluded_peaks, {
      new_set <- sort(unique(as.integer(sync$peak_detection$excluded_peaks)))
      if (identical(new_set, .last_excl_set)) return()
      .last_excl_set <<- new_set
      clear_symmetry()
      req(sync$peak_detection$outputs)
      updateTextInput(session, "symmetry_peaks_manual",
                      value = paste(.resolved_peak_ids(), collapse = ","))
    }, ignoreInit = FALSE, ignoreNULL = FALSE, priority = -1)

    # "Include all resolved peaks" button: restores the auto-populated
    # state on demand (e.g. after the user has edited the field manually
    # and wants to revert).
    observeEvent(input$symmetry_peaks_resolved_btn, {
      req(sync$peak_detection$outputs)
      ids <- .resolved_peak_ids()
      if (length(ids) == 0) {
        showNotification(i18n_r()$t("No baseline-resolved peaks available."),
                         type = "warning", duration = 4)
        return()
      }
      updateTextInput(session, "symmetry_peaks_manual",
                      value = paste(ids, collapse = ","))
      showNotification(
        sprintf(i18n_r()$t("Included %d baseline-resolved peak(s)."), length(ids)),
        type = "message", duration = 3
      )
    })

    # Parser Function (Secure Implementation)
    parse_peak_indices <- function(text, max_peaks) {
      if (is.null(text) || trimws(text) == "") {
        return(integer(0))
      }

      text <- tolower(gsub("\\s+", "", text)) # Remove whitespace and convert to lowercase

      if (text == "all") {
        return("all") # Return "all" string directly
      }

      parts <- unlist(strsplit(text, ","))

      indices <- integer(0)
      for (part in parts) {
        if (grepl("^\\d+:\\d+$", part)) { # Range validation
          range_parts <- as.integer(strsplit(part, ":")[[1]])
          if (length(range_parts) == 2 && !anyNA(range_parts)) {
            indices <- c(indices, seq(range_parts[1], range_parts[2]))
          } else {
            stop(i18n_r()$t("Invalid range format: "), part)
          }
        } else if (grepl("^\\d+$", part)) { # Single number
          idx <- as.integer(part)
          if (!is.na(idx)) indices <- c(indices, idx)
        } else {
          stop(i18n_r()$t("Invalid format: '"), part, i18n_r()$t("'. Use numbers and ranges (e.g., 1,2,5:7) or 'all'"))
        }
      }

      indices <- sort(unique(indices))

      # Bounds validation
      if (any(indices < 1 | indices > max_peaks)) {
        invalid <- indices[indices < 1 | indices > max_peaks]
        stop(
          i18n_r()$t("Peak indices out of range ("), paste(invalid, collapse = ", "),
          i18n_r()$t("). Valid range: 1-"), max_peaks
        )
      }

      indices
    }

    # Reactive value to store the results from chrom_asym
    symmetry_results <- reactiveVal(NULL)
    plotly_plots_list <- reactiveVal(list())

    # Results of an earlier peak detection no longer apply.
    clear_symmetry <- function() {
      symmetry_results(NULL)
      plotly_plots_list(list())
      sync$symmetry$completed <- FALSE
      for (symet in c("As", "Tf", "tpa", "all")) sync$symmetry[[paste0("is_", symet)]] <- NULL
    }

    # Every NEW peak detection result (or none, e.g. after another file was
    # loaded) refills the peak selection with its baseline-resolved peaks and
    # clears the symmetry results of the earlier peaks. Low priority: it runs
    # after Peak Detection has reset its excluded peaks for the new result.
    observeEvent(sync$peak_detection$outputs, {
      clear_symmetry()
      ids <- .resolved_peak_ids()
      updateTextInput(session, "symmetry_peaks_manual", value = paste(ids, collapse = ","))
    }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = -1)

    # Symmetry results cleared elsewhere (e.g. when another file is loaded)
    observeEvent(sync$symmetry$outputs, {
      if (is.null(sync$symmetry$outputs) && !is.null(isolate(symmetry_results()))) clear_symmetry()
    }, ignoreNULL = FALSE, ignoreInit = TRUE)


    # Logic to handle "all" selection exclusivity for Modelling Method
    observe({
      current_selection <- input$symmetry_method

      if ("all" %in% current_selection && length(current_selection) > 1) {
        # If "all" is selected along with other methods, deselect others
        updateSelectizeInput(session, "symmetry_method", selected = "all")
      }
      # } else if (!("all" %in% current_selection) && length(current_selection) == 0) {
      #   # If nothing is selected, default to "all"
      #   updateSelectizeInput(session, "symmetry_method", selected = "all")
      # }
    })


    # Event to trigger the chrom_asym calculation. An error never ends the
    # session: it is shown as a notification and the tab is left without
    # results.
    observeEvent(input$apply_symmetry, {
      tryCatch(apply_symmetry_now(), error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        showNotification(error_text(e, "Error calculating peak symmetry:"), type = "error")
        symmetry_results(NULL)
        plotly_plots_list(list())
        sync$symmetry$completed <- FALSE
      })
    })

    apply_symmetry_now <- function() {
      # Defensive guard. The wrapper-div disable above should prevent
      # the click, but a savvy user could re-enable in DevTools or
      # fire programmatically. Refuse outright if validity fails.
      if (!isTRUE(symmetry_inputs_valid())) {
        showNotification(
          i18n_r()$t("Cannot apply peak symmetry: one or more parameters are out of range."),
          type = "error", duration = 5
        )
        return()
      }

      if (is.null(sync$peak_detection$outputs)) {
        showNotification(i18n_r()$t("No peak detection data available. Please perform peak detection first."), type = "warning")
        return()
      }

      input_data <- sync$peak_detection$outputs

      # Use the current state of input$symmetry_method after exclusivity logic has run
      selected_methods <- input$symmetry_method
      # The exclusivity logic is now handled by the observe block above, so no need to re-check here.
      # Just ensure that if "all" is selected, it's passed as a single string "all" to chrom_asym
      if ("all" %in% selected_methods) {
        selected_methods <- "all"
      }

      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- nrow(peak_data)

      selected_peaks <- tryCatch(
        parse_peak_indices(input$symmetry_peaks_manual, max_peaks),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks error:"), e$message), type = "error")
          req(FALSE)
        }
      )

      # Convert "all" to numeric indices
      if (identical(selected_peaks, "all")) {
        selected_peaks <- seq_len(max_peaks)
      }
      if (length(selected_peaks) == 0) {
        showNotification(
          if (length(.resolved_peak_ids()) == 0) i18n_r()$t("No baseline-resolved peaks available.") else i18n_r()$t("Select at least one peak."),
          type = "warning", duration = 5)
        return()
      }

      # The textual "auto" check is no longer needed — symmetry_crit_w
      # is now a numericInput so the auto_crit_width_symm checkbox is
      # the sole source of "auto" mode.
      critical_width <- if (isTRUE(input$auto_crit_width_symm)) "auto" else as.numeric(input$symmetry_crit_w)
      show_widths <- input$show_widths
      optimization_method <- input$symmetry_optmet



      withProgress(message = incProgress_styling(i18n_r()$t("Calculating Peak Symmetry")), value = 0, {
        incProgress(0.2, detail = incProgress_styling(i18n_r()$t("Processing data")))


        tryCatch(
          {
            print(selected_peaks)
            no_tpa <- character()
            results <- withCallingHandlers(
              chrom_asym(
                input = input_data,
                method = selected_methods,
                which_peaks = selected_peaks,
                crit_w = critical_width,
                show_widths = show_widths,
                optmet = optimization_method,
                plotset = "make"
              ),
              warning = function(w) {
                m <- conditionMessage(w)
                if (startsWith(m, "Total Peak Analysis was not possible for peak ")) {
                  no_tpa <<- c(no_tpa, sub("^Total Peak Analysis was not possible for peak ([^:]+):.*$", "\\1", m))
                  invokeRestart("muffleWarning")
                }
              }
            )
            if (length(no_tpa)) {
              showNotification(paste(i18n_r()$t("Total Peak Analysis (TPA) was not possible for these peaks (no Gaussian model could be fitted):"),
                                     paste(no_tpa, collapse = ", ")), type = "warning", duration = 8)
            }
            incProgress(0.8, detail = incProgress_styling(i18n_r()$t("Creating output")))
            Sys.sleep(1)
            symmetry_results(results)
            sync$symmetry$completed <- TRUE
          },
          error = function(e) {
            showNotification(error_text(e, "Error calculating peak symmetry:"), type = "error")
            symmetry_results(NULL)
            plotly_plots_list(list())
            sync$symmetry$completed <- FALSE
          }
        )
      })
    }

    #Add flag for each symmetry method
    observe({
      for(symet in c("As", "Tf", "tpa", "all")) {
        if(symet %in% input$symmetry_method & sync$symmetry$completed) {
          sync$symmetry[[paste0("is_",symet)]] <- TRUE
        }
      }
    })

    # Store results in the sync object
    observe({
      sync$symmetry$outputs <- symmetry_results()
    })


    observeEvent(symmetry_results(), {
      results <- symmetry_results()
      if (!is.null(results$plots) && length(results$plots) > 0) {
        # A plot that cannot be converted leaves the plot list empty (the
        # tab says so) instead of ending the session.
        plotly_list <- tryCatch(lapply(results$plots, function(p) {
          # Access the data used by the layers
          plot_data <- tryCatch(
            {
              ggplot_build(p)$data[[1]] # Try to access the data from the first layer
            },
            error = function(e) {
              NULL # Return NULL if data access fails
            }
          )

          if (!is.null(plot_data)) {
            # Find the column names likely representing time and intensity
            time_col <- names(plot_data)[grep("time|Time|scan", names(plot_data), ignore.case = TRUE)][1]
            intensity_col <- names(plot_data)[grep("intensity|Intensity|absorbance", names(plot_data), ignore.case = TRUE)][1]

            if (!is.na(time_col) && !is.na(intensity_col)) {
              # Create the tooltip string using the found column names
              tooltip_text <- paste(
                paste0(time_col, ":"), plot_data[[time_col]], "<br>",
                paste0(intensity_col, ":"), plot_data[[intensity_col]]
                # Add other relevant information here if available in plot_data
              )

              # Add the tooltip aesthetic if it's not already present
              if (!("tooltip" %in% names(p$mapping))) {
                p <- p + aes(tooltip = tooltip_text)
              } else {
                # If tooltip is already mapped, update its value
                p$mapping$tooltip <- tooltip_text
              }
            } else {
              # Default tooltip or no tooltip if columns not found
              tooltip_text <- NULL
            }
          } else {
            tooltip_text <- NULL
          }



          if (!is.null(tooltip_text)) {
            ggplotly(p, tooltip = "tooltip")
          } else {
            ggplotly(p, tooltip = NULL) # Plot without specific tooltip if data missing
          }
        }), error = function(e) list())
        test_plot <- ggplot(data.frame(x = 1:10, y = 1:10), aes(x, y)) +
          geom_point()
        test_plotly <- ggplotly(test_plot)
        if (length(plotly_list) > 0 && all(sapply(plotly_list, inherits, "plotly"))) {
          plotly_plots_list(plotly_list)
        } else {
          plotly_plots_list(list())
        }
      } else {
        plotly_plots_list(list())
      }
    })


    output$plot_slider <- renderUI({
      total_plots <- length(plotly_plots_list())
      if (total_plots > 0) {
        sliderInput(
          session$ns("plot_index"),
          i18n_r()$t("Choose Plots:"),
          min = 1,
          max = total_plots,
          value = 1,
          step = 1,
          ticks = FALSE
        )
      } else {
        NULL
      }
    })

    #Render peaks plot
    # Direct access to the element created within renderUI
    output$asym_modelled_peaks_plot <- renderPlotly({
      plots <- plotly_plots_list()
      index <- input$plot_index

      if (is.null(index) || length(plots) == 0) {
        if (length(plots) == 0) {
        } else {
        }
        plot_ly(type = "scatter", mode = "lines") %>%
          layout(title = i18n_r()$t("No TPA plots generated (check peak suitability)"), showlegend = FALSE)
      } else if (index > length(plots)) {
        plot_ly(type = "scatter", mode = "lines") %>%
          layout(title = i18n_r()$t("Invalid plot index selected."), showlegend = FALSE)
      } else {
        selected_plot <- plots[[index]]

        if (!is.null(selected_plot) && inherits(selected_plot, "plotly")) {
          original_ggplot <- symmetry_results()$plots[[index]]

          # Get the original subtitle text
          original_subtitle <- if (!is.null(original_ggplot) && !is.null(original_ggplot$labels$subtitle)) {
            original_ggplot$labels$subtitle
          } else {
            ""
          }

          # Translate the subtitle dynamically
          # Extract numeric values using regex
          resid_sum <- sub(".*Absolute Residual Sum: ([0-9.]+).*", "\\1", original_subtitle)
          fronting <- sub(".*Fronting: ([0-9.]+).*", "\\1", original_subtitle)
          tailing <- sub(".*Tailing: ([0-9.]+).*", "\\1", original_subtitle)

          # Build translated subtitle with dynamic values
          translated_subtitle <- paste0(
            i18n_r()$t("Absolute Residual Sum"), ": ", resid_sum, "; ",
            i18n_r()$t("Fronting"), ": ", fronting, " %; ",
            i18n_r()$t("Tailing"), ": ", tailing, " %"
          )

          # Get and translate the title
          title_text <- if (!is.null(original_ggplot) && !is.null(original_ggplot$labels$title)) {
            gsub("Peak", i18n_r()$t("Peak"), original_ggplot$labels$title)
          } else {
            ""
          }

          # Combine title and subtitle using HTML line break
          combined_title <- paste0(
            title_text,
            "<br><span style='font-size:12px; color:gray;'>",
            translated_subtitle,
            "</span>"
          )

          plotly_plot <- selected_plot %>%
            layout(
              title = list(
                text = combined_title,
                y = 0.95
              ),
              yaxis = list(title = i18n_r()$t("Signal")),
              xaxis = list(title = i18n_r()$t("Time (min)"))
            )

          # Update the legend names and modes for each trace
          for (i in seq_along(plotly_plot$x$data)) {
            plotly_plot$x$data[[i]]$name <- i18n_r()$t(c(
              "Gaussian Model",
              "Baseline-Adjusted Peak",
              "Absolute Residuals"
            ))[i]
            plotly_plot$x$data[[i]]$mode <- "lines"
          }
          plotly_plot
        } else {
          plot_ly(type = "scatter", mode = "lines") %>%
            layout(title = i18n_r()$t("Error displaying plot."), showlegend = FALSE)
        }
      }
    })

    # Populate the Results Table tab
    #Create pretty column names
    asym_prettynames <- reactive({
      c(i18n_r()$t("Group ID"),
        i18n_r()$t("Peak ID"),
        i18n_r()$t("Width A at 5%"),
        i18n_r()$t("Width B at 5%"),
        i18n_r()$t("Width A at 10%"),
        i18n_r()$t("Width B at 10%"),
        i18n_r()$t("Width A at 85%"),
        i18n_r()$t("Width B at 85%"),
        i18n_r()$t("USP Tailing Factor"),
        i18n_r()$t("Asymmetry Factor"),
        i18n_r()$t("Full Width at 85%"),
        i18n_r()$t("Sigma (Width at 10%)"),
        i18n_r()$t("TPA Residual Sum (Total)"),
        i18n_r()$t("TPA Residual Sum (Front)"),
        i18n_r()$t("TPA Residual Sum (Back)"),
        i18n_r()$t("Percent Fronting"),
        i18n_r()$t("Percent Tailing"),
        i18n_r()$t("TPA Suitability"))
    })

    #Render table
    output$asym_results_table <- DT::renderDataTable({
      results <- symmetry_results()
      req(results)

      cols_to_exclude <- c("group", "peak", "tpa_suitability")

      # Get the names of the columns we DO want to check for data
      cols_to_check <- setdiff(names(results$results), cols_to_exclude)

      # Apply the condition ONLY to the 'cols_to_check' subset of the data frame
      rows_to_keep <- apply(results$results[, cols_to_check, drop = FALSE], 1, function(row_vals) any(!is.na(row_vals)))

      # Filter the original data frame using this logical vector
      cleaned_results <- results$results[rows_to_keep, ]
      cols_all <- c("group", "peak", "A05", "B05", "A10", "B10", "A85", "B85", "Tf", "As", "W85", "sigma", "resid_sum", "resid_front", "resid_back", "percent_fronting", "percent_tailing", "tpa_suitability")
      names(cols_all) <- asym_prettynames()
      cols_present <- cols_all[which(cols_all %in% colnames(cleaned_results))]
      # Drop TPA-specific width columns (A85/B85) when TPA isn't selected
      # — chrom_asym always emits them as NA when method doesn't include
      # tpa, which is misleading in the UI.
      if (!isTRUE(tpa_selected())) {
        cols_present <- cols_present[!cols_present %in% c("A85", "B85", "W85", "sigma",
                                                          "resid_sum", "resid_front", "resid_back",
                                                          "percent_fronting", "percent_tailing",
                                                          "tpa_suitability")]
        # Also subset the data frame to match
        keep_cols <- intersect(colnames(cleaned_results), c(cols_present, "group", "peak"))
        cleaned_results <- cleaned_results[, keep_cols, drop = FALSE]
      }
      new_colnames <- names(cols_present)
      # Return the cleaned data frame for DT::renderDataTable
      dt <- DT::datatable(cleaned_results, extensions = "Buttons",
                          options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                         buttons = list(
                                           list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"),
                                                action = copy_button_no_popup(
                                                  copy_label = i18n_r()$t("Copy"),
                                                  copied_label = i18n_r()$t("Copied!")
                                                )),
                                           list(extend = "csv", filename = generate_filename_with_timestamp("symmetry")),
                                           list(extend = "excel", filename = generate_filename_with_timestamp("symmetry")),
                                           list(extend = "pdf", filename = generate_filename_with_timestamp("symmetry"))
                                         )),
                          colnames = new_colnames, rownames = FALSE
                          )
      dt %>% formatRound(columns = cols_present[!cols_present %in% cols_to_exclude], digits = 2)
    })

    # Populate the Summary Information tab
    output$asym_information_text <- renderUI({
      results <- symmetry_results()
      req(results)

      # Get the display names of selected methods from the selectInput
      selected_method_names <- get_selected_names(input$symmetry_method, symm_choices())

      # Pass methods to translate_info
      html_content <- translate_info(
        results$information,
        i18n_r(),
        methods = list(symmetry = selected_method_names)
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
          sprintf(i18n_r()$t("%d of %d peaks were excluded prior to peak symmetry analysis (Peak IDs: %s)."),
                  n_excl, n_total, paste(excl, collapse = ", "))
        )
      }

      HTML(paste0("<h4>", i18n_r()$t("Peak Symmetry Summary Information"), "</h4><hr>", html_content, excluded_statement))
    })


    # Peak Symmetry Modal Observer — delegates to the shared
    # peak_picker_modal() helper in utils/peak_picker_modal.R.
    observeEvent(input$symmetry_peaks_modal_btn, {
      req(sync$peak_detection$outputs)
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      # Snapshot the chromatogram data here, eagerly, so the value
      # captured by the helper's renderPlotly closure is a stable
      # data.frame — not a deferred promise that could be re-evaluated
      # in a different reactive context.
      chrom_data <- sync$peak_detection$outputs$results$Chromatogram
      max_peaks <- if (is.null(peak_data)) 0 else nrow(peak_data)

      current_sel <- tryCatch(
        parse_peak_indices(input$symmetry_peaks_manual, max_peaks),
        error = function(e) integer(0)
      )

      # Peak Symmetry-specific: grey out peaks that aren't baseline-resolved
      # (ptype != "B") AND excluded peaks. chrom_asym still computes Tf/As
      # for these peaks but TPA-related metrics (A85/B85/sigma/...) only
      # populate for "B" peaks, and the user explicitly wants the modal to
      # communicate ineligibility. Excluded peaks should not be selectable.
      # Separate disabled_rows (non-baseline-resolved) from excluded_rows
      # (manually excluded) so the modal can show the correct tooltip.
      disabled_rows <- integer(0)
      excluded_rows <- integer(0)
      if (!is.null(peak_data)) {
        # Disable non-baseline-resolved peaks
        if ("ptype" %in% colnames(peak_data)) {
          disabled_rows <- which(peak_data$ptype != "B")
        }
        # Separately track excluded peaks
        excl <- sync$peak_detection$excluded_peaks
        if (!is.null(excl) && length(excl) > 0) {
          excluded_rows <- which(peak_data$peak %in% excl)
        }
      }

      peak_picker_modal(
        session = session, input = input, output = output,
        i18n_r = i18n_r, tablang = tablang,
        ns = ns,
        title = i18n_r()$t("Select Peaks for Peak Symmetry"),
        peak_data = peak_data,
        chromatogram_data = chrom_data,
        mode = "single",
        current = list(selection = current_sel),
        disabled_rows = disabled_rows,
        excluded_rows = excluded_rows,
        on_apply = function(selection) {
          updateTextInput(session, "symmetry_peaks_manual",
                          value = paste(selection, collapse = ","))
        },
        picker_id_suffix = "symmetry"
      )
    })

    # Disable both visual-select buttons when no peaks are detected.
    observe({
      if (is.null(sync$peak_detection$outputs) || nrow(sync$peak_detection$outputs$results$Peak_Extents) == 0) {
        disable("symmetry_peaks_modal_btn")
        disable("symmetry_peaks_resolved_btn")
      } else {
        enable("symmetry_peaks_modal_btn")
        enable("symmetry_peaks_resolved_btn")
      }
    })

    incProgress_styling <- function(stage) {
      stage
    }

})
}
