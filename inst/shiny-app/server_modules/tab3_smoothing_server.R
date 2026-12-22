# server_modules/tab3_smoothing_server.R
library(shinyjs)
source(system.file("shiny-app", "utils", "data_loading.R", package = "lcqc"))
source(system.file("shiny-app", "intro", "tab3_intro.R", package = "lcqc"))

smoothing_server <- function(id, sync, config, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #Reactive version of i18n
    i18n_r <- reactive({i18n})

    #Help buttons render (consolidated)
    observe_helpers(withMathJax = TRUE)
    register_help_buttons(output, i18n_r, list(tab3_HELP = "tab3_help_en"))

    #Update Dropdown lists
    sigsmooth_choices <- reactive({
      setNames(c("None", "rect", "tri", "sg_quad", "sg_quart"),
               i18n_r()$t(c("None",
                            "Rectangular",
                            "Triangular",
                            "Savitzky-Golay (Quadratic)",
                            "Savitzky-Golay (Quartic)")))
    })

    # (Containers of server-rendered inputs are named '<input id>_ui': an
    # output and an input must not share an HTML id.)
    output$signal_smoothing_method_ui <- renderUI({
      current <- isolate(input$signal_smoothing_method)
      sel <- if (!is.null(current)) current else config$smooth$signal_method
      selectInput(ns("signal_smoothing_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Signal Smoothing Method"),
                    i18n_r()$t("Choose signal smoothing algorithm"),
                    i18n_r()$t("Select a signal smoothing method (default: Triangular). Options include None, Rectangular, Triangular, and two Savitzky-Golay filters. With None, peaks are detected on the unsmoothed signal, while the derivatives are still smoothed with the derivative smoothing method."),
                    i18n_r()$t("Signal Smoothing Method")),
                  choices = sigsmooth_choices(), selected = sel)
    })

    dersmooth_choices <- reactive({
      setNames(c("None", "rect", "tri"), i18n_r()$t(c("None", "Rectangular", "Triangular")))
    })

    output$deriv_smoothing_method_ui <- renderUI({
      current <- isolate(input$deriv_smoothing_method)
      sel <- if (!is.null(current)) current else config$smooth$deriv_method
      selectInput(ns("deriv_smoothing_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Derivative Smoothing Method"),
                    i18n_r()$t("Choose derivative smoothing algorithm"),
                    i18n_r()$t("Select a derivative smoothing method (default: Triangular). Options include None, Rectangular, or Triangular. Your selection determines the smoothing algorithm applied to the first and second derivatives used in peak detection, also when the signal itself is not smoothed."),
                    i18n_r()$t("Derivative Smoothing Method")),
                  choices = dersmooth_choices(), selected = sel)
    })

    # --- Server-rendered inputs for dynamic i18n ---
    output$basic_auto_smoothing_ui <- renderUI({
      current <- isolate(input$basic_auto_smoothing)
      val <- if (!is.null(current)) current else config$smooth$autosmooth
      checkboxInput(ns("basic_auto_smoothing"),
        label = label_with_tooltip(
          i18n_r()$t("Automatically Estimate Smoothing Points and Passes"),
          i18n_r()$t("Toggle this on to automatically estimate the optimal number of smoothing points and passes based on average peak width and other factors.")),
        value = val)
    })

    output$smoothing_pts_ui <- renderUI({
      current <- isolate(input$smoothing_pts)
      val <- if (!is.null(current)) current else config$smooth$smoothing_pts$value
      range_badge_input(
        ns, "smoothing_pts", i18n_r()$t("Points"),
        value = val,
        min_val = 3, max_val = NA, step = 1,
        tooltip = i18n_r()$t("Smoothing window width in data points"),
        help = input_help(i18n_r()$t("Manually set the number of smoothing points (window width)."), title = i18n_r()$t("Points")))
    })

    output$smoothing_passes_ui <- renderUI({
      current <- isolate(input$smoothing_passes)
      val <- if (!is.null(current)) current else config$smooth$smoothing_passes$value
      range_badge_input(
        ns, "smoothing_passes", i18n_r()$t("Passes"),
        value = val,
        min_val = 1, max_val = 10, step = 1,
        tooltip = i18n_r()$t("Number of times the smoothing filter is applied"),
        help = input_help(i18n_r()$t("Manually set the number of smoothing passes (how many times the filter is applied)."), title = i18n_r()$t("Passes")))
    })

    output$start_smooth_pts_ui <- renderUI({
      current <- isolate(input$start_smooth_pts)
      val <- if (!is.null(current)) current else config$smooth$start_smooth$pts
      range_badge_input(
        ns, "start_smooth_pts", i18n_r()$t("Starting Points for Auto-Smoothing"),
        value = val,
        min_val = 3, max_val = NA, step = 1,
        tooltip = i18n_r()$t("Initial window width for auto-smoothing estimation"),
        help = input_help(i18n_r()$t("Starting number of smoothing points for auto-smoothing estimation."), title = i18n_r()$t("Starting Points for Auto-Smoothing")))
    })

    output$start_smooth_passes_ui <- renderUI({
      current <- isolate(input$start_smooth_passes)
      val <- if (!is.null(current)) current else config$smooth$start_smooth$passes
      range_badge_input(
        ns, "start_smooth_passes", i18n_r()$t("Starting Passes for Auto-Smoothing"),
        value = val,
        min_val = 1, max_val = 10, step = 1,
        tooltip = i18n_r()$t("Initial number of filter passes for auto-smoothing estimation"),
        help = input_help(i18n_r()$t("Starting number of smoothing passes for auto-smoothing estimation."), title = i18n_r()$t("Starting Passes for Auto-Smoothing")))
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab3_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "signal_smoothing_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "deriv_smoothing_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "basic_auto_smoothing_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "smoothing_pts_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "smoothing_passes_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "start_smooth_pts_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "start_smooth_passes_ui", suspendWhenHidden = FALSE)

    # Output-area gating: empty-state placeholder until the user
    # clicks Apply Smoothing (or Skip). Flag is flipped in the
    # smoothed_data eventReactive, not in renderPlotly — see tab2
    # for the rationale.
    output$tab3_ready <- reactive({
      isTRUE(sync$smoothing$completed)
    })
    outputOptions(output, "tab3_ready", suspendWhenHidden = FALSE)

    # ---------------------------------------------------------------------
    # Task 7: live range checks with green/red badges + debounced
    # notifications + Apply-button gating.
    #
    # max_smooth_pts is reactive on chromatogram length: half of the
    # number of points in the baseline-corrected data. While no data is
    # loaded yet, we return NA which makes the badge show "?" and the
    # validity reactive permits any positive value (the real check fires
    # the moment data arrives).
    # ---------------------------------------------------------------------
    max_smooth_pts <- reactive({
      d <- sync$baseline$corrected_data
      if (is.null(d) || nrow(d) == 0) NA_integer_ else as.integer(floor(nrow(d) / 2))
    })

    is_smoothing_pts_valid <- register_range_check(
      input, output, session,
      input_id = "smoothing_pts",
      min_val = 3, max_val = max_smooth_pts,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Points")
    )
    is_smoothing_passes_valid <- register_range_check(
      input, output, session,
      input_id = "smoothing_passes",
      min_val = 1, max_val = 10,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Passes")
    )
    is_start_smooth_pts_valid <- register_range_check(
      input, output, session,
      input_id = "start_smooth_pts",
      min_val = 3, max_val = max_smooth_pts,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Starting Points for Auto-Smoothing")
    )
    is_start_smooth_passes_valid <- register_range_check(
      input, output, session,
      input_id = "start_smooth_passes",
      min_val = 1, max_val = 10,
      i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Starting Passes for Auto-Smoothing")
    )

    # Combined validity: depends on which mode is currently active so
    # we only block Apply when the RELEVANT inputs are out of range.
    smoothing_inputs_valid <- reactive({
      if (isTruthy(input$basic_auto_smoothing)) {
        is_start_smooth_pts_valid() && is_start_smooth_passes_valid()
      } else {
        is_smoothing_pts_valid() && is_smoothing_passes_valid()
      }
    })

    # Task 7: visually disable the "Apply Smoothing" button when any
    # active-mode range check fails. Two wrapper divs (one per tab) are
    # toggled — the "Skip" button is left alone because it doesn't use
    # any of the numeric inputs. The button is also re-enabled the
    # moment all inputs return to a valid state.
    observe({
      if (isTRUE(smoothing_inputs_valid())) {
        shinyjs::enable(id = "apply_smoothing_basic_wrapper")
        shinyjs::enable(id = "apply_smoothing_advanced_wrapper")
      } else {
        shinyjs::disable(id = "apply_smoothing_basic_wrapper")
        shinyjs::disable(id = "apply_smoothing_advanced_wrapper")
      }
    })


    process_smoothing <- function(data, signal_method, deriv_method, pts, passes, start_smooth_pts, start_smooth_passes, baseline_params, basic_auto = FALSE, basic_start_pts = 7, basic_start_passes = 1) {
      if (is.null(data)) {
        showNotification(i18n_r()$t("No baseline corrected data available. Please perform baseline correction first."), type = "warning")
        return(NULL)
      }

      if (signal_method == "None") {
        no_smoothing <- data.frame(
          Time = data$Time,
          Original_Signal = data$Original_Signal,
          Corrected_Signal = data$Corrected_Signal,
          Smoothed_Signal = data$Corrected_Signal
        )
        return(no_smoothing)
      }

      auto_determine_pts <- FALSE
      auto_determine_passes <- FALSE

      if (basic_auto) {
        auto_determine_pts <- TRUE
        auto_determine_passes <- TRUE
        start_smooth_pts <- basic_start_pts
        start_smooth_passes <- basic_start_passes
      }

      # Convert "None" to "none" for chrom_width compatibility
      signal_method_for_chrom_width <- if(signal_method == "None") "none" else signal_method
      deriv_method_for_chrom_width <- if(deriv_method == "None") "none" else deriv_method

      # Validate derivative smoothing method
      if (deriv_method %in% c("sg_quad", "sg_quart")) {
        showNotification(i18n_r()$t("Savitzky-Golay smoothing is not supported for derivatives! Use methods 'Triangular' or 'Rectangular' instead."), type = "error")
        return(NULL)
      }

      # Automatic determination of smoothing points and passes. When it
      # fails, nothing is smoothed (the hidden manual values are not used
      # instead): the user is told to enter the points and passes.
      if (auto_determine_pts || auto_determine_passes) {
        auto_ok <- tryCatch(
          {
            # Prepare baseline correction parameters for chrom_width
            bcorr_method_selected <- if (!is.null(baseline_params) && !is.null(baseline_params$method) && !is.null(baseline_params$method$selected)) {
              baseline_params$method$selected
            } else {
              "None" # Default to "None" if not found
            }
            bcorr_method <- if (bcorr_method_selected == "None") "none" else as.character(bcorr_method_selected)

            bpars <- if (bcorr_method == "none") {
              "default"
            } else {
              switch(bcorr_method,
                "als" = {
                  if (!is.null(baseline_params$als)) {
                    list(lambda = baseline_params$als$lambda, p = baseline_params$als$p, prec = baseline_params$als$prec, maxit = baseline_params$als$maxit, rm_neg = baseline_params$als$rm_neg)
                  } else {
                    NULL
                  }
                },
                "chang" = {
                  if (!is.null(baseline_params$chang)) {
                    list(threshold = baseline_params$chang$threshold, alpha = baseline_params$chang$alpha, bfrac = baseline_params$chang$bfrac, segments = baseline_params$chang$segments, sig_window = baseline_params$chang$sig_window, fit = baseline_params$chang$fit, rm_neg = baseline_params$chang$rm_neg)
                  } else {
                    NULL
                  }
                },
                "isrea" = {
                  if (!is.null(baseline_params$isrea)) {
                    list(eta = baseline_params$isrea$eta, maxit = baseline_params$isrea$maxit, rm_neg = baseline_params$isrea$rm_neg)
                  } else {
                    NULL
                  }
                },
                "poly" = {
                  if (!is.null(baseline_params$poly)) {
                    list(deg = baseline_params$poly$deg, prec = baseline_params$poly$prec, maxit = baseline_params$poly$maxit, rm_neg = baseline_params$poly$rm_neg)
                  } else {
                    NULL
                  }
                },
                NULL
              )
            }

            auto_params <- chrom_width(
              rtime = data$Time,
              sig = data$Corrected_Signal,
              start_smooth = c(start_smooth_pts, start_smooth_passes),
              bcorr = bcorr_method,
              bpars = bpars,
              ampfrac = 0.05, # Default ampfrac
              smooth_method = c(signal_method_for_chrom_width, deriv_method_for_chrom_width)
            )

            if (auto_determine_pts) pts <- as.numeric(auto_params["points"])
            if (auto_determine_passes) passes <- as.numeric(auto_params["passes"])
            TRUE
          },
          error = function(e) {
            showNotification(i18n_r()$t("The smoothing points and passes could not be estimated automatically: no clear, well-shaped peak was found in the data. Untick the automatic estimate and enter the points and passes yourself."),
                             type = "error", duration = 10)
            FALSE
          }
        )
        if (!isTRUE(auto_ok)) return(NULL)
      }


      tryCatch(
        {
          smoothed_signal <- if (signal_method == "None") {
            data$Corrected_Signal
          } else {
            chrom_smooth(
              x = data$Corrected_Signal,
              method = signal_method,
              pts = pts,
              passes = passes
            )
          }

          data.frame(
            Time = data$Time,
            Original_Signal = data$Original_Signal,
            Corrected_Signal = data$Corrected_Signal,
            Smoothed_Signal = smoothed_signal
          )
        },
        error = function(e) {
          # (a plain-language message from lcqc, e.g. too few points for the
          # smoothing, is shown translated; anything else after the prefix)
          showNotification(lcqc_error_text(e, tr = function(x) suppressWarnings(i18n_r()$t(x)), prefix = "Error in smoothing:"),
                           type = "error", duration = 10)
          return(NULL)
        }
      )
    }

    incProgress_styling <- function(stage) {

      stage
    }

    # (a saved analysis that is opened puts its result back: utils/session_state.R)
    smoothing_rst <- lcqc_event_restore("smoothing.data", function() input$apply_smoothing)
    smoothed_data <- eventReactive(smoothing_rst$event(), {
      if (smoothing_rst$hit()) return(smoothing_rst$value())
      # Task 7: block calculation when any active-mode range check fails.
      # 'None' smoothing skips the numeric inputs entirely so we don't
      # gate it. For all other methods, abort with a notification if any
      # input is out of range.
      if (!identical(input$signal_smoothing_method, "None") && !smoothing_inputs_valid()) {
        showNotification(
          i18n_r()$t("Cannot apply smoothing: one or more parameters are out of range."),
          type = "error", duration = 4
        )
        return(isolate(sync$smoothing$smoothed_data))  # nothing is changed
      }

      corrected_data <- sync$baseline$corrected_data
      baseline_params <- sync$config$bline # Access baseline parameters from sync

      # The settings applied here, which Peak Detection uses (not what is
      # selected in this tab later)
      is_auto <- isTruthy(input$basic_auto_smoothing)
      params <- list(
        signal_method = input$signal_smoothing_method,
        deriv_method = input$deriv_smoothing_method,
        is_auto = is_auto,
        ma_pts = if (is_auto) input$start_smooth_pts %||% 7 else input$smoothing_pts,
        ma_passes = if (is_auto) input$start_smooth_passes %||% 1 else input$smoothing_passes
      )

      withProgress(message = incProgress_styling(i18n_r()$t("Applying Smoothing")), value = 0, {

        incProgress(0.2, detail = incProgress_styling(i18n_r()$t("Processing data")))
        result <- process_smoothing(
          data = corrected_data,
          signal_method = input$signal_smoothing_method,
          deriv_method = input$deriv_smoothing_method,
          pts = input$smoothing_pts,
          passes = input$smoothing_passes,
          start_smooth_pts = input$start_smooth_pts,
          start_smooth_passes = input$start_smooth_passes,
          baseline_params = baseline_params,
          basic_auto = is_auto,
          basic_start_pts = input$start_smooth_pts %||% 7,
          basic_start_passes = input$start_smooth_passes %||% 1
        )
        incProgress(0.8, detail = incProgress_styling(i18n_r()$t("Creating output")))
        ok <- !is.null(result)
        # New smoothing (or none, after a failure) makes the results of peak
        # detection and the later steps out of date: clear them and say so.
        # The same smoothing applied again keeps them.
        if (!ok || !identical(result, isolate(sync$smoothing$smoothed_data)) ||
            !identical(params, isolate(sync$smoothing$params))) {
          if (lcqc_clear_later_steps(sync, "smoothing")) {
            showNotification(i18n_r()$t("The smoothing changed, so the results of peak detection and the later steps were cleared. Run these steps again."),
                             type = "warning", duration = 8)
          }
        }
        sync$smoothing$smoothed_data <- result
        if (ok) sync$smoothing$params <- params
        Sys.sleep(1)
        # Flip the completion flag here, in the click path, BEFORE
        # render. Previously this lived inside output$smoothing_plot's
        # renderPlotly — but the plot IS hidden by the new
        # conditionalPanel until ready is TRUE, making this a
        # chicken-and-egg deadlock. A failed smoothing leaves the step
        # not done.
        sync$smoothing$completed <- ok
        result
      })
    })

    # Always-active observer that makes the eventReactive above run on each
    # click, also while its plot is hidden (see tab 2)
    observe({
      smoothed_data()
    })
    smoothing_rst$register(smoothed_data)

    output$smoothing_plot <- renderPlotly({
      req(smoothed_data())

      smoothed_data <- smoothed_data()

      p <- plot_ly(data = smoothed_data, x = ~Time, y = ~Original_Signal, type = "scatter", mode = "lines", name = i18n_r()$t("Original Signal")) %>%
        add_trace(y = ~Corrected_Signal, name = i18n_r()$t("Corrected Signal")) %>%
        add_trace(y = ~Smoothed_Signal, name = i18n_r()$t("Smoothed Signal")) %>%
        layout(
          title = i18n_r()$t("Smoothing"),
          xaxis = list(title = i18n_r()$t("Time (min)")),
          yaxis = list(title = i18n_r()$t("Intensity"), autorange = TRUE),
          legend = list(
            x = 1, # X position (0: left, 1: right)
            y = 1, # Y position (0: bottom, 1: top)
            xanchor = "right", # X-axis reference (right edge of legend aligns with x=1)
            yanchor = "top" # Y-axis reference (top edge of legend aligns with y=1)
          )
        )
      return(p)
    })

    #Output the values for use in UI (include the NAME of the choice in selectInput or other module, rather than the value)
    output$selected_signal_smoothing_method <- renderText({
      ssmooth_ref <- sigsmooth_choices()
      cur_smet <- input$signal_smoothing_method
      cur_smet <- names(ssmooth_ref)[which(ssmooth_ref %in% cur_smet)]
      cur_smet
    })

    output$selected_deriv_smoothing_method <- renderText({
      dsmooth_ref <- dersmooth_choices()
      cur_dmet <- input$deriv_smoothing_method
      cur_dmet <- names(dsmooth_ref)[which(dsmooth_ref %in% cur_dmet)]
      cur_dmet
    })

    outputOptions(output, "selected_signal_smoothing_method", suspendWhenHidden = FALSE)
    outputOptions(output, "selected_deriv_smoothing_method", suspendWhenHidden = FALSE)

})
}
