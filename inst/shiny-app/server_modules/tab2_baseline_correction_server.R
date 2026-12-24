# server_modules/tab2_baseline_correction_server.R
library(shinyjs)
source(system.file("shiny-app", "utils", "data_loading.R", package = "lcqc"))
source(system.file("shiny-app", "intro", "tab2_intro.R", package = "lcqc"))

# Results of the steps after baseline correction: list(step = list(field = value)).
# When baseline correction or smoothing is run again, the results of the later
# steps no longer apply. lcqc_clear_later_steps() clears them and marks those
# steps as not done, as the Data Import tab does for a new chromatogram, so the
# later tabs lock again until their steps are run. 'after' is "baseline" (all
# of them) or "smoothing" (peak detection onwards). Column-specific metrics and
# viscosity do not depend on the chromatogram and are kept. Returns TRUE when a
# later step had a result (i.e. something was cleared).
lcqc_later_steps <- list(
  smoothing      = list(completed = FALSE, smoothed_data = NULL),
  peak_detection = list(completed = FALSE, outputs = NULL),
  integration    = list(completed = FALSE, outputs = NULL),
  deconvolution  = list(completed = FALSE, outputs = NULL),
  symmetry       = list(completed = FALSE, outputs = NULL),
  metrics        = list(completed = FALSE, tplate_outputs = NULL, res_outputs = NULL,
                        retf_outputs = NULL, sepf_outputs = NULL,
                        # (p/v too: no stale result survives a new chromatogram, inventory A1)
                        pv_outputs = NULL)
)
lcqc_clear_later_steps <- function(sync, after = c("baseline", "smoothing")) {
  after <- match.arg(after)
  steps <- names(lcqc_later_steps)
  if (after == "smoothing") steps <- setdiff(steps, "smoothing")
  shiny::isolate({
    had <- FALSE
    for (step in steps) {
      rv <- sync[[step]]
      if (!shiny::is.reactivevalues(rv)) next  # a step this app does not have
      vals <- lcqc_later_steps[[step]]
      if (isTRUE(rv$completed) || any(!vapply(names(vals)[-1], function(f) is.null(rv[[f]]), logical(1)))) had <- TRUE
      for (f in names(vals)) rv[[f]] <- vals[[f]]
    }
    had
  })
}

baseline_correction_server <- function(id, sync, config, i18n) { #config
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #Reactive version of i18n
    i18n_r <- reactive({i18n})

    #Help buttons render (consolidated)
    observe_helpers(withMathJax = TRUE)
    register_help_buttons(output, i18n_r, list(tab2_HELP = "tab2_help_en"))

    #Update Dropdown lists
    bline_choices <- reactive({
      setNames(c("None", "als", "chang", "isrea", "poly"),
               i18n_r()$t(c("None",
                            "Iterative Asymmetric Least Squares (ALS)",
                            "Chang's method",
                            "Iterative Smoothing-Splines with Root Error Adjustment (ISREA)",
                            "Modified Polynomial Fit (ModPolyFit)")))
    })

    # (Containers of server-rendered inputs are named '<input id>_ui': an
    # output and an input must not share an HTML id.)
    output$baseline_method_ui <- renderUI({
      current <- isolate(input$baseline_method)
      sel <- if (!is.null(current)) current else config$bline$method$selected
      selectInput(ns("baseline_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Baseline Correction Method"),
                    i18n_r()$t("Select baseline correction algorithm"),
                    i18n_r()$t("Select the desired baseline correction method from the dropdown. Choose None to skip baseline correction."),
                    i18n_r()$t("Baseline Correction Method")),
                  choices = bline_choices(), selected = sel)
    })

    chang_choices <- reactive({
      setNames(c("linear", "cubic"), i18n_r()$t(c("Linear", "Cubic")))
    })

    output$chang_fit_ui <- renderUI({
      current <- isolate(input$chang_fit)
      sel <- if (!is.null(current)) current else config$bline$chang$fit
      selectInput(ns("chang_fit"),
                  label = label_tooltip_help(
                    i18n_r()$t("Fit Method"),
                    i18n_r()$t("Linear or cubic baseline fitting"),
                    i18n_r()$t("Fitting method for the baseline: 'linear' for faster computation or 'cubic' for a more flexible fit."),
                    i18n_r()$t("Fit Method")),
                  choices = chang_choices(), selected = sel)
    })

    # --- ALS parameter renderUI blocks ---
    output$als_lambda_ui <- renderUI({
      current <- isolate(input$als_lambda)
      val <- if (!is.null(current)) current else config$bline$als$lambda
      range_badge_input(ns, "als_lambda", i18n_r()$t("Lambda"),
        value = val,
        min_val = 0, max_val = 12, step = 0.1,
        tooltip = i18n_r()$t("Lambda \u2014 ALS smoothing exponent (applied as 10^lambda). Higher values give smoother baselines. Valid range: 0-12."),
        help = input_help(i18n_r()$t("Smoothing strength of the ALS algorithm. Higher values produce a smoother, more rigid baseline; lower values let the baseline follow the signal more closely. Typical settings sit around 4-9 for chromatograms. If the baseline starts absorbing real peaks, reduce this value; if it wiggles inside resolved peaks instead of staying straight, increase it."), title = i18n_r()$t("Lambda")))
    })

    output$als_p_ui <- renderUI({
      current <- isolate(input$als_p)
      val <- if (!is.null(current)) current else config$bline$als$p
      range_badge_input(ns, "als_p", i18n_r()$t("p"),
        value = val,
        min_val = 0.001, max_val = 0.999, step = 0.001,
        tooltip = i18n_r()$t("p \u2014 ALS asymmetry weight (positive). Smaller values pull the baseline below the signal more aggressively. Valid range: 0.001-0.999."),
        help = input_help(i18n_r()$t("Asymmetric weighting of the ALS fit, which decides whether the baseline is pulled toward peaks above or below it. For normal positive peaks (signal above baseline), use a small value (around 0.001-0.01) so the baseline ignores the peak regions and stays low. For inverted peaks (signal dipping below the baseline), use a value near the upper end (around 0.99-0.999). A middle value gives an ordinary symmetric fit and is rarely useful for chromatograms."), title = i18n_r()$t("p")))
    })

    output$als_prec_ui <- renderUI({
      current <- isolate(input$als_prec)
      val <- if (!is.null(current)) current else config$bline$als$prec
      range_badge_input(ns, "als_prec", i18n_r()$t("Precision"),
        value = val,
        min_val = 1e-12, max_val = 1, step = 0.00000001,
        tooltip = i18n_r()$t("Precision \u2014 ALS convergence tolerance. Smaller values require tighter convergence. Valid range: 1e-12 to 1."),
        help = input_help(i18n_r()$t("Set the Precision (error tolerance) required for the baseline correction algorithm to converge. Smaller values give higher precision but longer computation times."), title = i18n_r()$t("Precision")))
    })

    output$als_maxit_ui <- renderUI({
      current <- isolate(input$als_maxit)
      val <- if (!is.null(current)) current else config$bline$als$maxit
      range_badge_input(ns, "als_maxit", i18n_r()$t("Max Iterations"),
        value = val,
        min_val = 1, max_val = 10000, step = 10,
        tooltip = i18n_r()$t("Max Iterations \u2014 maximum number of ALS iterations before giving up if convergence is not reached. Valid range: 1-10000."),
        help = input_help(i18n_r()$t("Set the maximum number of iterations. Increase this if the baseline does not converge properly."), title = i18n_r()$t("Max Iterations")))
    })

    output$als_rm_neg_ui <- renderUI({
      current <- isolate(input$als_rm_neg)
      val <- if (!is.null(current)) current else config$bline$als$rm_neg
      checkboxInput(ns("als_rm_neg"),
        label = label_with_tooltip(i18n_r()$t("Remove Negatives"), i18n_r()$t("Remove negative values from the corrected signal so the baseline does not sit above the original signal.")),
        value = val)
    })

    # --- Chang parameter renderUI blocks ---
    output$chang_threshold_ui <- renderUI({
      current <- isolate(input$chang_threshold)
      val <- if (!is.null(current)) current else config$bline$chang$threshold
      range_badge_input(ns, "chang_threshold", i18n_r()$t("Threshold"),
        value = val,
        min_val = 0, max_val = 1, step = 0.05,
        tooltip = i18n_r()$t("Threshold \u2014 baseline position relative to the noise component. 0 = noise floor, 1 = noise ceiling. Valid range: 0-1."),
        help = input_help(i18n_r()$t("Where the Chang algorithm places the baseline within each segment's noise band. Values near 0 put the baseline at the bottom of the noise band (more conservative correction — removes less from the signal). Values near 1 put it at the top (more aggressive — removes more of the low-amplitude signal). A value of 0.5 centres the baseline in the noise. Valid range: 0-1."), title = i18n_r()$t("Threshold")))
    })

    output$chang_alpha_ui <- renderUI({
      current <- isolate(input$chang_alpha)
      val <- if (!is.null(current)) current else config$bline$chang$alpha
      range_badge_input(ns, "chang_alpha", i18n_r()$t("Alpha"),
        value = val,
        min_val = 0, max_val = 1, step = 0.05,
        tooltip = i18n_r()$t("Alpha \u2014 high-pass filter coefficient. Values closer to 1 retain more low-frequency signal. Valid range: 0-1."),
        help = input_help(i18n_r()$t("How aggressively the Chang algorithm separates slow baseline drift from peak content. Values near 1 keep more of the low-frequency content — the baseline follows slow drift closely. Values closer to 0 strip more low-frequency content, producing a flatter baseline at the risk of distorting broad peaks. A value near 0.95 works well for most chromatograms."), title = i18n_r()$t("Alpha")))
    })

    output$chang_bfrac_ui <- renderUI({
      current <- isolate(input$chang_bfrac)
      val <- if (!is.null(current)) current else config$bline$chang$bfrac
      range_badge_input(ns, "chang_bfrac", i18n_r()$t("Baseline Fraction"),
        value = val,
        min_val = 0.01, max_val = 1, step = 0.05,
        tooltip = i18n_r()$t("Baseline Fraction \u2014 fraction of low-intensity segments assumed to be baseline. Valid range: 0.01-1."),
        help = input_help(i18n_r()$t("Fraction of low-intensity segments assumed to be part of the baseline."), title = i18n_r()$t("Baseline Fraction")))
    })

    output$chang_segments_ui <- renderUI({
      current <- isolate(input$chang_segments)
      val <- if (!is.null(current)) current else config$bline$chang$segments
      range_badge_input(ns, "chang_segments", i18n_r()$t("Segments"),
        value = val,
        min_val = 2, step = 10,
        tooltip = i18n_r()$t("Segments \u2014 number of segments to divide the filtered signal into. Upper bound = one tenth of the chromatogram length, so each segment is wide enough for a meaningful standard deviation. Valid range: 2 to N/10."),
        help = input_help(i18n_r()$t("Number of segments to divide the filtered signal into for baseline calculation."), title = i18n_r()$t("Segments")))
    })

    output$chang_sig_window_ui <- renderUI({
      current <- isolate(input$chang_sig_window)
      val <- if (!is.null(current)) current else config$bline$chang$sig_window
      range_badge_input(ns, "chang_sig_window", i18n_r()$t("Signal Window"),
        value = val,
        min_val = 1, step = 1,
        tooltip = i18n_r()$t("Signal Window \u2014 width (in points) of the window placed around detected signal points. Upper bound = one tenth of the chromatogram length. Valid range: 1 to N/10."),
        help = input_help(i18n_r()$t("Signal window size in data points, influencing how local features are considered."), title = i18n_r()$t("Signal Window")))
    })

    output$chang_rm_neg_ui <- renderUI({
      current <- isolate(input$chang_rm_neg)
      val <- if (!is.null(current)) current else config$bline$chang$rm_neg
      checkboxInput(ns("chang_rm_neg"),
        label = label_with_tooltip(i18n_r()$t("Remove Negatives"), i18n_r()$t("Remove negative values from the corrected signal so the baseline does not sit above the original signal.")),
        value = val)
    })

    # --- ISREA parameter renderUI blocks ---
    output$isrea_eta_ui <- renderUI({
      current <- isolate(input$isrea_eta)
      val <- if (!is.null(current)) current else config$bline$isrea$eta
      range_badge_input(ns, "isrea_eta", i18n_r()$t("Eta"),
        value = val,
        min_val = 0.1, max_val = 10, step = 1,
        tooltip = i18n_r()$t("Eta \u2014 ISREA convergence criterion. Lower values mean tighter convergence and more iterations. Valid range: 0.1-10."),
        help = input_help(i18n_r()$t("Convergence tolerance for the ISREA algorithm. Smaller values make the algorithm work harder for a more precise baseline at the cost of more iterations. Larger values let it converge faster but with looser results. The default at the upper end of the range works for most chromatograms; only reduce it if the baseline appears under-converged."), title = i18n_r()$t("Eta")))
    })

    output$isrea_maxit_ui <- renderUI({
      current <- isolate(input$isrea_maxit)
      val <- if (!is.null(current)) current else config$bline$isrea$maxit
      range_badge_input(ns, "isrea_maxit", i18n_r()$t("Max Iterations"),
        value = val,
        min_val = 1, max_val = 10000, step = 10,
        tooltip = i18n_r()$t("Max Iterations \u2014 maximum number of ISREA iterations before giving up if convergence is not reached. Valid range: 1-10000."),
        help = input_help(i18n_r()$t("Set the maximum number of iterations. Increase this if the baseline does not converge properly."), title = i18n_r()$t("Max Iterations")))
    })

    output$isrea_rm_neg_ui <- renderUI({
      current <- isolate(input$isrea_rm_neg)
      val <- if (!is.null(current)) current else config$bline$isrea$rm_neg
      checkboxInput(ns("isrea_rm_neg"),
        label = label_with_tooltip(i18n_r()$t("Remove Negatives"), i18n_r()$t("Remove negative values from the corrected signal so the baseline does not sit above the original signal.")),
        value = val)
    })

    # --- Polynomial parameter renderUI blocks ---
    output$poly_deg_ui <- renderUI({
      current <- isolate(input$poly_deg)
      val <- if (!is.null(current)) current else config$bline$poly$deg
      range_badge_input(ns, "poly_deg", i18n_r()$t("Degree"),
        value = val,
        min_val = 1, max_val = 12, step = 1,
        tooltip = i18n_r()$t("Degree \u2014 polynomial fit degree. Higher degrees fit more complex baselines but can become numerically unstable. Valid range: 1-12."),
        help = input_help(i18n_r()$t("Degree of the polynomial used to model the baseline. Higher degrees fit more curvature — useful when the chromatogram has strong solvent gradient drift. Lower degrees fit simpler shapes and are more robust. Around 3-6 is typical for isocratic runs; 5-9 works better for gradient runs. Values above 12 risk numerical instability."), title = i18n_r()$t("Degree")))
    })

    output$poly_prec_ui <- renderUI({
      current <- isolate(input$poly_prec)
      val <- if (!is.null(current)) current else config$bline$poly$prec
      range_badge_input(ns, "poly_prec", i18n_r()$t("Precision"),
        value = val,
        min_val = 1e-8, max_val = 1, step = 0.0001,
        tooltip = i18n_r()$t("Precision \u2014 polynomial-fit convergence tolerance. Smaller values require tighter convergence. Valid range: 1e-8 to 1."),
        help = input_help(i18n_r()$t("Set the Precision (error tolerance) required for the baseline correction algorithm to converge. Smaller values give higher precision but longer computation times."), title = i18n_r()$t("Precision")))
    })

    output$poly_maxit_ui <- renderUI({
      current <- isolate(input$poly_maxit)
      val <- if (!is.null(current)) current else config$bline$poly$maxit
      range_badge_input(ns, "poly_maxit", i18n_r()$t("Max Iterations"),
        value = val,
        min_val = 1, max_val = 10000, step = 10,
        tooltip = i18n_r()$t("Max Iterations \u2014 maximum number of polynomial-fit iterations before giving up if convergence is not reached. Valid range: 1-10000."),
        help = input_help(i18n_r()$t("Set the maximum number of iterations. Increase this if the baseline does not converge properly."), title = i18n_r()$t("Max Iterations")))
    })

    output$poly_rm_neg_ui <- renderUI({
      current <- isolate(input$poly_rm_neg)
      val <- if (!is.null(current)) current else config$bline$poly$rm_neg
      checkboxInput(ns("poly_rm_neg"),
        label = label_with_tooltip(i18n_r()$t("Remove Negatives"), i18n_r()$t("Remove negative values from the corrected signal so the baseline does not sit above the original signal.")),
        value = val)
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab2_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "baseline_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "chang_fit_ui", suspendWhenHidden = FALSE)
    # ALS params
    outputOptions(output, "als_lambda_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "als_p_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "als_prec_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "als_maxit_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "als_rm_neg_ui", suspendWhenHidden = FALSE)
    # Chang params
    outputOptions(output, "chang_threshold_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "chang_alpha_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "chang_bfrac_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "chang_segments_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "chang_sig_window_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "chang_rm_neg_ui", suspendWhenHidden = FALSE)
    # ISREA params
    outputOptions(output, "isrea_eta_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "isrea_maxit_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "isrea_rm_neg_ui", suspendWhenHidden = FALSE)
    # Polynomial params
    outputOptions(output, "poly_deg_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "poly_prec_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "poly_maxit_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "poly_rm_neg_ui", suspendWhenHidden = FALSE)

    # Output-area gating: empty-state placeholder until the user
    # clicks Calculate Baseline. The flag itself is flipped in
    # baseline_data() below — NOT inside output$baseline_plot, since
    # the plot is hidden by the conditionalPanel while ready=FALSE,
    # which would suspend renderPlotly and create a chicken-and-egg
    # deadlock.
    output$tab2_ready <- reactive({
      isTRUE(sync$baseline$completed)
    })
    outputOptions(output, "tab2_ready", suspendWhenHidden = FALSE)

    # -----------------------------------------------------------------
    # Range checks for all Advanced parameters across the 4 baseline
    # correction methods. Bounds are documented inline in the UI module.
    # Two of the Chang parameters have DYNAMIC upper bounds tied to the
    # loaded chromatogram length: chang_segments and chang_sig_window
    # both cap at floor(N/10) so segments stay wide enough for sensible
    # standard-deviation estimates and signal windows are not the size
    # of the entire chromatogram.
    # -----------------------------------------------------------------
    chrom_len_div10 <- reactive({
      d <- sync$infile$chromatogram
      if (is.null(d) || nrow(d) == 0) return(NA_real_)
      as.integer(floor(nrow(d) / 10))
    })

    # --- ALS ---
    is_als_lambda_valid <- register_range_check(input, output, session,
      "als_lambda", min_val = 0, max_val = 12, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Lambda"))
    is_als_p_valid <- register_range_check(input, output, session,
      "als_p", min_val = 0.001, max_val = 0.999, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("p"))
    is_als_prec_valid <- register_range_check(input, output, session,
      "als_prec", min_val = 1e-12, max_val = 1, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Precision"))
    is_als_maxit_valid <- register_range_check(input, output, session,
      "als_maxit", min_val = 1, max_val = 10000, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Max Iterations"))

    # --- Chang ---
    is_chang_threshold_valid <- register_range_check(input, output, session,
      "chang_threshold", min_val = 0, max_val = 1, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Threshold"))
    is_chang_alpha_valid <- register_range_check(input, output, session,
      "chang_alpha", min_val = 0, max_val = 1, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Alpha"))
    is_chang_bfrac_valid <- register_range_check(input, output, session,
      "chang_bfrac", min_val = 0.01, max_val = 1, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Baseline Fraction"))
    # (a blank box is not valid: both are needed by the method)
    is_chang_segments_valid <- register_range_check(input, output, session,
      "chang_segments", min_val = 2, max_val = chrom_len_div10, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Segments"))
    is_chang_sig_window_valid <- register_range_check(input, output, session,
      "chang_sig_window", min_val = 1, max_val = chrom_len_div10, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Signal Window"))

    # --- ISREA ---
    is_isrea_eta_valid <- register_range_check(input, output, session,
      "isrea_eta", min_val = 0.1, max_val = 10, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Eta"))
    is_isrea_maxit_valid <- register_range_check(input, output, session,
      "isrea_maxit", min_val = 1, max_val = 10000, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Max Iterations"))

    # --- Polynomial ---
    is_poly_deg_valid <- register_range_check(input, output, session,
      "poly_deg", min_val = 1, max_val = 12, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Degree"))
    is_poly_prec_valid <- register_range_check(input, output, session,
      "poly_prec", min_val = 1e-8, max_val = 1, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Precision"))
    is_poly_maxit_valid <- register_range_check(input, output, session,
      "poly_maxit", min_val = 1, max_val = 10000, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Max Iterations"))

    # Aggregate validity per method. The "None" method has no
    # parameters so it's always OK. Other methods are gated only by
    # the parameters relevant to them, so editing ALS values doesn't
    # block the Calculate button when Chang is the active method.
    bline_inputs_valid <- reactive({
      m <- input$baseline_method
      if (is.null(m) || m == "None") return(TRUE)
      if (m == "als") {
        return(is_als_lambda_valid() && is_als_p_valid() &&
               is_als_prec_valid()  && is_als_maxit_valid())
      }
      if (m == "chang") {
        return(is_chang_threshold_valid()  && is_chang_alpha_valid() &&
               is_chang_bfrac_valid()      && is_chang_segments_valid() &&
               is_chang_sig_window_valid())
      }
      if (m == "isrea") {
        return(is_isrea_eta_valid() && is_isrea_maxit_valid())
      }
      if (m == "poly") {
        return(is_poly_deg_valid()  && is_poly_prec_valid() &&
               is_poly_maxit_valid())
      }
      TRUE
    })

    # Visually toggle the Calculate Baseline button in sync with the
    # range checks. The Basic tab holds the button itself; the Advanced tab
    # a copy that clicks it, in the wrapper toggled here. (The Skip buttons
    # are shown only for 'None', which has no parameters to check.)
    observe({
      if (isTRUE(bline_inputs_valid())) {
        shinyjs::enable("calculate_baseline")
        shinyjs::enable("calculate_baseline_advanced_wrapper")
      } else {
        shinyjs::disable("calculate_baseline")
        shinyjs::disable("calculate_baseline_advanced_wrapper")
      }
    })

    process_baseline_correction <- function(data, method, params) {
      if (is.null(data)) {
        return(NULL)
      }

      intensity_values <- data[[2]]

      if (method == "None") {
        corrected_data <- data.frame(
          Time = data[[1]],
          Original_Signal = intensity_values,
          Corrected_Signal = intensity_values,
          Baseline = rep(0, length(intensity_values)) # Baseline is zero
        )
        return(corrected_data)
      }


      tryCatch(
        {
          res <- switch(method,
                        "als" = bline_als(input = intensity_values, lambda = params$lambda, p = params$p, prec = params$prec, maxit = params$maxit, rm_neg = params$rm_neg),
                        "chang" = lcqc::bline_chang(input = intensity_values, threshold = params$threshold, alpha = params$alpha, bfrac = params$bfrac, segments = params$segments, sig_window = params$sig_window, fit = params$fit, rm_neg = params$rm_neg),
                        "isrea" = bline_isrea(input = intensity_values, eta = params$eta, maxit = params$maxit, rm_neg = params$rm_neg),
                        "poly" = bline_poly(input = intensity_values, deg = params$deg, prec = params$prec, maxit = params$maxit, rm_neg = params$rm_neg),
                        stop(i18n_r()$t("Invalid baseline correction method"))
          )

          corrected_data <- data.frame(
            Time = data[[1]],
            Original_Signal = res$Original_Signal,
            Corrected_Signal = res$Corrected_Signal,
            Baseline = res$Baseline
          )
          return(corrected_data)
        },
        error = function(e) {
          showNotification(lcqc_error_text(e, tr = function(x) suppressWarnings(i18n_r()$t(x)),
                                           prefix = "The baseline could not be calculated with these settings. Try other settings or another method. Details:"),
                           type = "error", duration = 10)
          return(NULL)
        }
      )
    }

    incProgress_styling <- function(stage) {
      stage
    }

    # (a saved analysis that is opened puts its result back: utils/session_state.R)
    baseline_rst <- lcqc_event_restore("baseline.data", function() input$calculate_baseline)
    baseline_data <- eventReactive(baseline_rst$event(), {
      if (baseline_rst$hit()) return(baseline_rst$value())
      chromatogram_data <- sync$infile$chromatogram
      if (is.null(chromatogram_data)) {
        showNotification(i18n_r()$t("No chromatogram data loaded. Please load a file first."), type = "warning")
        return(NULL)
      }
      # The button is disabled while a setting is out of range or blank;
      # check again here (nothing is changed)
      if (!isTRUE(bline_inputs_valid())) {
        showNotification(i18n_r()$t("Cannot calculate the baseline: one or more parameters are out of range or empty."),
                         type = "error", duration = 5)
        return(isolate(sync$baseline$corrected_data))
      }

      method <- input$baseline_method
      params <- switch(method,
                       "als" = list(
                         lambda = input$als_lambda, p = input$als_p, prec = input$als_prec,
                         maxit = input$als_maxit, rm_neg = input$als_rm_neg
                       ),
                       "chang" = list(
                         threshold = input$chang_threshold, alpha = input$chang_alpha, bfrac = input$chang_bfrac,
                         segments = input$chang_segments, sig_window = input$chang_sig_window, fit = input$chang_fit,
                         rm_neg = input$chang_rm_neg
                       ),
                       "isrea" = list(eta = input$isrea_eta, maxit = input$isrea_maxit, rm_neg = input$isrea_rm_neg),
                       "poly" = list(deg = input$poly_deg, prec = input$poly_prec, maxit = input$poly_maxit, rm_neg = input$poly_rm_neg),
                       NULL
      )

      withProgress(message = incProgress_styling(i18n_r()$t("Applying Baseline Correction")), value = 0, {

        incProgress(0.2, detail = incProgress_styling(i18n_r()$t("Processing data")))
        result <- process_baseline_correction(
          data = chromatogram_data,
          method = method,
          params = params
        )
        incProgress(0.8, detail = incProgress_styling(i18n_r()$t("Creating output")))
        ok <- !is.null(result) && is.data.frame(result) && "Time" %in% colnames(result)
        # The settings applied (used by Peak Detection), none after a failure
        applied <- if (ok) list(method = method, params = params) else NULL
        # A new baseline (or none, after a failure) makes the results of the
        # later steps out of date: clear them and say so. The same baseline
        # calculated again keeps them.
        if (!ok || !identical(result, isolate(sync$baseline$corrected_data)) ||
            !identical(applied, isolate(sync$baseline$applied))) {
          if (lcqc_clear_later_steps(sync, "baseline")) {
            showNotification(i18n_r()$t("The baseline correction changed, so the results of smoothing, peak detection and the later steps were cleared. Run these steps again."),
                             type = "warning", duration = 8)
          }
        }
        sync$baseline$corrected_data <- if (ok) result else NULL
        sync$baseline$applied <- applied
        Sys.sleep(1)
        # Flip the completion flag here, in the click path, BEFORE
        # render. Previously this lived inside output$baseline_plot's
        # renderPlotly — but the plot IS hidden by the new
        # conditionalPanel until ready is TRUE, making this a
        # chicken-and-egg deadlock. A failed calculation leaves the
        # step not done.
        sync$baseline$completed <- ok
        result
      })
    })

    # Always-active observer that "tickles" baseline_data so the
    # eventReactive above actually executes on click. Without this,
    # the conditionalPanel hides output$baseline_plot (the only
    # downstream consumer) and Shiny never evaluates the
    # eventReactive — meaning the click fires but the computation
    # never runs. Reading the value here makes the eventReactive
    # active independently of the plot's visibility.
    observe({
      baseline_data()
    })
    baseline_rst$register(baseline_data)


    output$baseline_plot <- renderPlotly({
      req(baseline_data())
      baseline_data <- baseline_data()

      if (is.null(baseline_data)) {
        return(NULL)
      }

      if (!("Time" %in% colnames(baseline_data))) {
        return(NULL)
      }

      original_signal <- as.numeric(baseline_data[, "Original_Signal"])
      corrected_signal <- as.numeric(baseline_data[, "Corrected_Signal"])
      baseline_signal <- as.numeric(baseline_data[, "Baseline"])


      p <- plot_ly(data = baseline_data, x = ~Time, y = ~Original_Signal, type = "scatter", mode = "lines", name = i18n_r()$t("Original Signal")) %>%
        add_trace(y = ~Corrected_Signal, name = i18n_r()$t("Corrected Signal")) %>%
        add_trace(y = ~Baseline, name = i18n_r()$t("Baseline")) %>%
        layout(
          title = i18n_r()$t("Baseline Correction"),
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

    #Output the value for use in UI (include the NAME of the choice in selectInput or other module, rather than the value)
    output$selected_baseline_method <- renderText({
      bline_ref <- bline_choices()
      cur_bline <- input$baseline_method
      cur_bline <- names(bline_ref)[which(bline_ref %in% cur_bline)]
      cur_bline
    })

})
}
