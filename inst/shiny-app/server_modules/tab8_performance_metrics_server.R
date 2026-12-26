library(shinyjs)
source(system.file("shiny-app", "intro", "tab8_intro.R", package = "lcqc"))

# (The peak boxes are read with parse_peak_indices() of utils/helper.R.)

#Main Server Function
performance_metrics_server <- function(id, sync, config, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Helper to check if any peak IDs are excluded and warn user
    .validate_peaks_not_excluded <- function(peak_ids, i18n_r) {
      excl <- sync$peak_detection$excluded_peaks
      if (is.null(excl) || length(excl) == 0) return(peak_ids)

      excluded_in_input <- peak_ids[peak_ids %in% excl]
      if (length(excluded_in_input) > 0) {
        showNotification(
          sprintf(i18n_r()$t("Warning: Peak(s) %s are excluded and will not be used in calculations."),
                  paste(excluded_in_input, collapse = ", ")),
          type = "warning", duration = 5
        )
        # Remove excluded peaks from input
        peak_ids <- peak_ids[!peak_ids %in% excl]
      }
      peak_ids
    }

    #Reactive version of i18n
    i18n_r <- reactive({i18n})

    # Text shown when a calculation stops with an error: lcqc's plain-language
    # messages (class 'lcqc_detect_error') are shown on their own,
    # translated; any other error after the translated 'prefix'.
    error_text <- function(e, prefix) {
      tr <- function(x) suppressWarnings(i18n_r()$t(x))
      if (inherits(e, c("lcqc_detect_error", "lcqc_damaged_file"))) tr(conditionMessage(e)) else paste(tr(prefix), conditionMessage(e))
    }

    # Buttons of a results table. Copy, CSV and Excel take the full values
    # ('export' data), not the rounded values shown in the table; the PDF
    # takes the values as shown.
    .dt_buttons <- function(fname) {
      full <- list(orthogonal = "export")
      list(
        list(extend = "copy", text = i18n_r()$t("Copy"), titleAttr = i18n_r()$t("Copy"), exportOptions = full,
             action = copy_button_no_popup(copy_label = i18n_r()$t("Copy"), copied_label = i18n_r()$t("Copied!"))),
        list(extend = "csv", filename = generate_filename_with_timestamp(fname), exportOptions = full),
        list(extend = "excel", filename = generate_filename_with_timestamp(fname), exportOptions = full),
        list(extend = "pdf", filename = generate_filename_with_timestamp(fname))
      )
    }

    # Runs the calculation of a Calculate button. An error never ends the
    # session: it is shown as a notification, 'on_error' resets the
    # metric's results and NULL is returned. (Shiny's own silent stops,
    # e.g. req(), are passed on unchanged, after 'on_error': a Calculate
    # that stopped never leaves the results of earlier settings shown.)
    run_safely <- function(fun, prefix, on_error = NULL) {
      tryCatch(fun(), error = function(e) {
        if (inherits(e, "shiny.silent.error")) {
          if (is.function(on_error)) on_error()
          stop(e)
        }
        showNotification(error_text(e, prefix), type = "error", duration = 10)
        if (is.function(on_error)) on_error()
        NULL
      })
    }

    # A numeric input that is empty (NULL) or blank (NA)
    .is_missing_num <- function(x) is.null(x) || length(x) != 1 || is.na(x)

    # Plain messages for resolution / separation / retention factor
    # calculations with too few peaks (the dead-time peak is not counted;
    # one pair of peaks after the dead time is enough in either mode).
    .peak_count_msgs <- list(
      res_manual = "Resolution needs at least two peaks that elute after the dead time.",
      sepf_manual = "Separation factors need at least two peaks that elute after the dead time.",
      retf_peak = "Retention factors need at least two peaks when the dead time is taken from a peak. Enter the dead time in minutes instead."
    )

    # Before a calculation: are there enough peaks, counted as the
    # calculation counts them? If not, shows one plain message and returns
    # it (NULL when there are enough peaks).
    .too_few_peaks <- function(metric, p1, p2, t0_mode, t0) {
      pe <- sync$peak_detection$outputs$results$Peak_Extents
      if (is.null(pe) || identical(p1, "all") || identical(p2, "all")) return(NULL)
      mode <- if (identical(t0_mode, "manual")) "manual" else "peak"
      t0 <- suppressWarnings(as.numeric(t0))
      key <- NULL
      if (metric == "retf") {
        if (mode == "peak" && nrow(pe) < 2) key <- "retf_peak"
      } else {
        if (length(t0) != 1 || is.na(t0) || length(p1) != length(p2)) return(NULL)
        if (mode == "peak" && (t0 < 1 || t0 > nrow(pe))) return(NULL)   # (the calculation names that problem itself)
        p1 <- as.integer(p1); p2 <- as.integer(p2)
        rt <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax
        # (pairs with a peak at or before the dead time, or with the dead-time peak, are dropped)
        keep <- if (mode == "peak") p1 > t0 & p2 > t0 else rt[match(p1, pe$peak)] > t0 & rt[match(p2, pe$peak)] > t0
        keep[is.na(keep)] <- TRUE
        n_left <- length(unique(c(p1[keep], p2[keep])))
        if (n_left < 2) key <- paste0(metric, "_manual")
      }
      if (is.null(key)) return(NULL)
      msg <- i18n_r()$t(.peak_count_msgs[[key]])
      showNotification(msg, type = "warning", duration = 10)
      msg
    }

    # The same plain message if the calculation itself stops for too few
    # peaks (e.g. peaks that elute just before a manual dead time).
    .plain_peak_count_error <- function(metric, t0_mode, expr) {
      withCallingHandlers(expr, error = function(e) {
        m <- conditionMessage(e)
        key <- if (grepl("^At least two peaks must be provided to calculate|^No pair of peaks is left after the dead time", m)) paste0(metric, "_manual") else
          if (grepl("^Dead time t0 must be provided explicitly when only one peak", m)) "retf_peak" else NULL
        if (!is.null(key) && !is.null(.peak_count_msgs[[key]])) {
          stop(structure(class = c("lcqc_detect_error", "error", "condition"),
                         list(message = .peak_count_msgs[[key]], call = NULL)))
        }
      })
    }

    #Help buttons render (consolidated)
    observe_helpers(withMathJax = TRUE)
    register_help_buttons(output, i18n_r, list(
      tab8_tplate_HELP  = "tab8_help_tplate_en",
      tab8_res_HELP     = "tab8_help_res_en",
      tab8_pv_HELP      = "tab8_help_pv_en",
      tab8_retf_HELP    = "tab8_help_retf_en",
      tab8_sepf_HELP    = "tab8_help_sepf_en",
      tab8_addmets_HELP = "tab8_help_addmets_en",
      tab8_visc_HELP    = "tab8_help_visc_en"
    ))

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

    # ---------------------------------------------------------------
    # RANGE CHECKS for all numeric inputs in this tab.
    #
    # The pattern (introduced earlier on Peak Symmetry) is:
    #   1. Define dynamic-bound helpers where the valid range depends
    #      on the loaded chromatogram (e.g. max RT, peak count).
    #   2. For each numericInput-turned-range_badge_input call
    #      `register_range_check()` to wire up the badge + invalid
    #      notification. Captured return value is a TRUE/FALSE
    #      reactive ("inputs in range?").
    #   3. Aggregate per-metric-group validity reactives.
    #   4. Toggle the corresponding "Calculate" button enabled state.
    # ---------------------------------------------------------------

    # Consolidated peak bounds reactive - extracts all peak-related bounds
    # in a single pass through Peak_Extents data. Returns a list with:
    #   - n: total peak count
    #   - n_minus_1: n-1 (for dead-time peak index upper bound)
    #   - penultimate_rt: RT of penultimate peak (for dead-time minutes upper bound)
    #   - max_width: maximum peak width (for critical width upper bound)
    peak_bounds <- reactive({
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) {
        return(list(n = NA_real_, n_minus_1 = NA_real_, penultimate_rt = NA_real_, max_width = NA_real_))
      }
      pe <- outs$results$Peak_Extents
      np <- nrow(pe)
      if (is.null(np) || np == 0) {
        return(list(n = NA_real_, n_minus_1 = NA_real_, penultimate_rt = NA_real_, max_width = NA_real_))
      }

      # n_minus_1: valid only if we have at least 2 peaks
      n_minus_1 <- if (np > 1) np - 1 else NA_real_

      # penultimate_rt: RT of the (n-1)th peak
      penultimate_rt <- NA_real_
      if (np >= 2) {
        rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else if ("rt_sigmax" %in% colnames(pe)) pe$rt_sigmax else NULL
        if (!is.null(rt_col)) {
          val <- rt_col[np - 1]
          if (!is.null(val) && is.finite(val)) penultimate_rt <- val
        }
      }

      # max_width: maximum peak width from inf_wd column
      max_width <- NA_real_
      if ("inf_wd" %in% colnames(pe) && nrow(pe) > 0) {
        mx <- suppressWarnings(max(pe$inf_wd, na.rm = TRUE))
        if (is.finite(mx)) max_width <- mx
      }

      list(n = np, n_minus_1 = n_minus_1, penultimate_rt = penultimate_rt, max_width = max_width)
    })

    # Accessor functions for backwards compatibility with register_range_check()
    penultimate_peak_rt <- function() peak_bounds()$penultimate_rt
    n_peaks <- function() peak_bounds()$n
    n_peaks_minus_1 <- function() peak_bounds()$n_minus_1
    crit_w_perf_max <- function() peak_bounds()$max_width

    # ---------------------------------------------------------------
    # CONSOLIDATED RANGE CHECK REGISTRATION
    #
    # Configuration-driven approach to reduce repetition. Each entry
    # specifies: input_id, min, max, and i18n label key.
    # Dynamic bounds (functions) are passed directly.
    # ---------------------------------------------------------------
    range_check_config <- list(
      # --- Theoretical Plates inputs ---
      list(id = "tplate_len",          min = 5,     max = 300,                 label = "Column Length (mm)"),
      list(id = "tplate_dp",           min = 1,     max = 10,                  label = "Particle Size (µm)"),
      list(id = "tplate_deltap",       min = 1,     max = 1500,                label = "Back Pressure (bar)"),
      list(id = "tplate_visc",         min = 0.1,   max = 10,                  label = "Mobile Phase Viscosity (mPas)"),
      list(id = "tplate_t0_manual",    min = 0.001, max = penultimate_peak_rt, label = "Dead Time (minutes)"),
      list(id = "tplate_t0_peak_index",min = 1,     max = n_peaks_minus_1,     label = "Dead Time Peak"),
      list(id = "tplate_crit_w",       min = 1,     max = crit_w_perf_max,     label = "Critical Width"),
      # --- Resolution inputs ---
      list(id = "res_ks_manual",       min = 0.001, max = penultimate_peak_rt, label = "Dead Time (minutes)"),
      list(id = "res_ks_peak_index",   min = 1,     max = n_peaks_minus_1,     label = "Dead Time Peak"),
      list(id = "res_crit_w",          min = 1,     max = crit_w_perf_max,     label = "Critical Width"),
      # --- Peak-to-Valley Ratio inputs ---
      list(id = "pv_crit_w",           min = 1,     max = crit_w_perf_max,     label = "Critical Width"),
      # --- Retention Factor inputs ---
      list(id = "retf_t0_manual",      min = 0.001, max = penultimate_peak_rt, label = "Dead Time (minutes)"),
      list(id = "retf_t0_peak_index",  min = 1,     max = n_peaks_minus_1,     label = "Dead Time Peak"),
      list(id = "retf_crit_w",         min = 1,     max = crit_w_perf_max,     label = "Critical Width"),
      # --- Separation Factor inputs ---
      list(id = "sepf_ks_manual",      min = 0.001, max = penultimate_peak_rt, label = "Dead Time (minutes)"),
      list(id = "sepf_ks_peak_index",  min = 1,     max = n_peaks_minus_1,     label = "Dead Time Peak"),
      list(id = "sepf_crit_w",         min = 1,     max = crit_w_perf_max,     label = "Critical Width"),
      # --- Additional Metrics inputs ---
      list(id = "addmets_t0",          min = 0.001, max = penultimate_peak_rt, label = "Dead Time (minutes)"),
      list(id = "addmets_len",         min = 5,     max = 300,                 label = "Column Length (mm)"),
      list(id = "addmets_flow",        min = 0.02,  max = 100,                 label = "Flow Rate (mL/min)"),
      list(id = "addmets_id",          min = 0.075, max = 50,                  label = "Column Internal Diameter (mm)"),
      list(id = "addmets_deltap",      min = 1,     max = 1500,                label = "Back Pressure (bar)"),
      list(id = "addmets_visc",        min = 0.1,   max = 10,                  label = "Mobile Phase Viscosity (mPas)"),
      list(id = "addmets_dp",          min = 1,     max = 10,                  label = "Particle Size (µm)")
    )

    # Register all range checks and store validity reactives in a named list
    range_validity <- lapply(range_check_config, function(cfg) {
      register_range_check(
        input, output, session, cfg$id,
        min_val = cfg$min,
        max_val = cfg$max,
        i18n_r = i18n_r,
        label_text = function() i18n_r()$t(cfg$label)
      )
    })
    names(range_validity) <- paste0("is_", sapply(range_check_config, `[[`, "id"), "_valid")
    # (optional inputs: blank is valid)
    opt_range <- function(id, lo, hi, label) register_range_check(input, output, session, id, min_val = lo, max_val = hi,
                                                                  i18n_r = i18n_r, label_text = function() i18n_r()$t(label), allow_na = TRUE)
    is_tplate_tg_valid <- opt_range("tplate_tg", 0.1, 600, "Gradient Time (min)")
    is_tplate_ec_vol_valid <- opt_range("tplate_ec_vol", 0, 1000, "Extra-Column Volume (µL)")
    is_tplate_ec_var_valid <- opt_range("tplate_ec_var", 0, 2000, "Extra-Column Variance (µL²)")

    # Create individual validity accessors for backwards compatibility
    is_tplate_len_valid         <- range_validity$is_tplate_len_valid
    is_tplate_dp_valid          <- range_validity$is_tplate_dp_valid
    is_tplate_deltap_valid      <- range_validity$is_tplate_deltap_valid
    is_tplate_visc_valid        <- range_validity$is_tplate_visc_valid
    is_tplate_t0_manual_valid   <- range_validity$is_tplate_t0_manual_valid
    is_tplate_t0_peak_idx_valid <- range_validity$is_tplate_t0_peak_index_valid
    is_tplate_crit_w_valid      <- range_validity$is_tplate_crit_w_valid
    is_res_ks_manual_valid      <- range_validity$is_res_ks_manual_valid
    is_res_ks_peak_idx_valid    <- range_validity$is_res_ks_peak_index_valid
    is_res_crit_w_valid         <- range_validity$is_res_crit_w_valid
    is_pv_crit_w_valid          <- range_validity$is_pv_crit_w_valid
    is_retf_t0_manual_valid     <- range_validity$is_retf_t0_manual_valid
    is_retf_t0_peak_idx_valid   <- range_validity$is_retf_t0_peak_index_valid
    is_retf_crit_w_valid        <- range_validity$is_retf_crit_w_valid
    is_sepf_ks_manual_valid     <- range_validity$is_sepf_ks_manual_valid
    is_sepf_ks_peak_idx_valid   <- range_validity$is_sepf_ks_peak_index_valid
    is_sepf_crit_w_valid        <- range_validity$is_sepf_crit_w_valid
    is_addmets_t0_valid         <- range_validity$is_addmets_t0_valid
    is_addmets_len_valid        <- range_validity$is_addmets_len_valid
    is_addmets_flow_valid       <- range_validity$is_addmets_flow_valid
    is_addmets_id_valid         <- range_validity$is_addmets_id_valid
    is_addmets_deltap_valid     <- range_validity$is_addmets_deltap_valid
    is_addmets_visc_valid       <- range_validity$is_addmets_visc_valid
    is_addmets_dp_valid         <- range_validity$is_addmets_dp_valid

    # --- Peak-indices badges for the comma-separated peak-list
    # textInputs (Resolution, Retention Factor, Separation Factor).
    # Each badge shows "1–N (X left)" where N = n_peaks and X =
    # remaining unclaimed peaks. When peaks are excluded, shows
    # "X peaks left" instead (without the ID range).
    # Validity reactives are returned but not wired into Apply-button
    # gating: these inputs are auto-populated by the module and the
    # user typically only edits them to narrow the selection, so a
    # parse miss shouldn't block the whole panel. Badge colour still
    # surfaces parse problems clearly.

    # Reactive for count of available (non-excluded) peaks
    n_available <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NA_integer_)
      n_total <- nrow(outs$results$Peak_Extents)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0) {
        return(as.integer(n_total - length(excl)))
      }
      as.integer(n_total)
    }

    register_peak_indices_badge(input, output, session,
      "res_peaks1_manual",  n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)
    register_peak_indices_badge(input, output, session,
      "res_peaks2_manual",  n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)
    register_peak_indices_badge(input, output, session,
      "pv_peaks1_manual",   n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)
    register_peak_indices_badge(input, output, session,
      "pv_peaks2_manual",   n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)
    register_peak_indices_badge(input, output, session,
      "retf_peaks_manual",  n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)
    register_peak_indices_badge(input, output, session,
      "sepf_peaks1_manual", n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)
    register_peak_indices_badge(input, output, session,
      "sepf_peaks2_manual", n_peaks = n_peaks, i18n_r = i18n_r, n_available = n_available)

    # Make peak-indices inputs read-only - users must use Visual Select or auto-generate
    # This prevents fragile manual entry and ensures excluded peaks are properly handled.
    observe({
      shinyjs::disable("res_peaks1_manual")
      shinyjs::disable("res_peaks2_manual")
      shinyjs::disable("pv_peaks1_manual")
      shinyjs::disable("pv_peaks2_manual")
      shinyjs::disable("retf_peaks_manual")
      shinyjs::disable("sepf_peaks1_manual")
      shinyjs::disable("sepf_peaks2_manual")
    })

    # --- Viscosity panel ---
    # Temperature bounds depend on the currently-selected mobile-phase
    # components.
    #   - For an aqueous binary mixture of MeOH + H2O OR MeCN + H2O,
    #     the experimental interpolation table (visc_meoh_h2o /
    #     visc_mecn_h2o) defines the valid T range.
    #   - Otherwise the valid T range is the INTERSECTION of the Vogel
    #     and DIPPR105 ranges for ALL selected components — i.e. the
    #     highest T_min across all picks (most restrictive lower bound)
    #     and the lowest T_max across all picks (most restrictive upper
    #     bound).
    # This mirrors the temperature check inside chrom_visc() itself.
    visc_temp_bounds <- reactive({
      solvs <- input$visc_which_solv
      if (is.null(solvs) || length(solvs) == 0) {
        return(list(min = NA_real_, max = NA_real_))
      }
      # These tables live in lcqc/R/sysdata.rda (internal data). They
      # are accessed via lcqc::: so the lookup works from this Shiny
      # module's source-file scope (which is the global env, not the
      # package namespace).
      vt_vogel    <- lcqc:::visc_vogel
      vt_dippr105 <- lcqc:::visc_dippr105
      vt_meoh_h2o <- lcqc:::visc_meoh_h2o
      vt_mecn_h2o <- lcqc:::visc_mecn_h2o
      # Aqueous binary special case
      if (length(solvs) == 2 && "h2o" %in% solvs &&
          (any(c("meoh", "mecn") %in% solvs))) {
        aqmix_df <- if ("meoh" %in% solvs) vt_meoh_h2o else vt_mecn_h2o
        trange <- range(aqmix_df[, "T_degC"], na.rm = TRUE)
        return(list(min = trange[1], max = trange[2]))
      }
      # General case: intersection of Vogel + DIPPR105 ranges
      id_list <- vt_vogel[, "Short_Name"]
      t_min_vec <- c(); t_max_vec <- c()
      for (s in solvs) {
        rownum <- which(id_list == s)
        if (length(rownum) == 0) next
        t_min_vec <- c(t_min_vec,
                       vt_vogel[rownum,    "T_min"],
                       vt_dippr105[rownum, "T_min"])
        t_max_vec <- c(t_max_vec,
                       vt_vogel[rownum,    "T_max"],
                       vt_dippr105[rownum, "T_max"])
      }
      if (length(t_min_vec) == 0) {
        return(list(min = NA_real_, max = NA_real_))
      }
      list(min = max(t_min_vec, na.rm = TRUE),
           max = min(t_max_vec, na.rm = TRUE))
    })
    visc_temp_min <- function() visc_temp_bounds()$min
    visc_temp_max <- function() visc_temp_bounds()$max

    is_visc_temp_valid <- register_range_check(input, output, session, "visc_temp",
      min_val = visc_temp_min, max_val = visc_temp_max, i18n_r = i18n_r,
      label_text = function() i18n_r()$t("Temperature (°C)"))

    # ---- Per-group validity ----
    # Each Apply (Calculate) button is enabled only when its group's
    # inputs are all in range. The dead-time inputs are conditionally
    # displayed (manual vs peak-index), so we use the mode flag to
    # only enforce the active input.
    tplate_inputs_valid <- reactive({
      base <- isTRUE(is_tplate_len_valid()) &&
              isTRUE(is_tplate_dp_valid()) &&
              isTRUE(is_tplate_deltap_valid()) &&
              isTRUE(is_tplate_visc_valid()) &&
              isTRUE(is_tplate_tg_valid()) && isTRUE(is_tplate_ec_vol_valid()) && isTRUE(is_tplate_ec_var_valid())
      mode <- input$tplate_t0_mode
      t0_ok <- if (identical(mode, "manual")) isTRUE(is_tplate_t0_manual_valid()) else
               if (identical(mode, "peak"))   isTRUE(is_tplate_t0_peak_idx_valid()) else TRUE
      # Critical Width is only enforced when the auto-mode checkbox is unchecked.
      crit_ok <- if (isTRUE(input$auto_crit_width_tplate)) TRUE else isTRUE(is_tplate_crit_w_valid())
      base && t0_ok && crit_ok
    })
    res_inputs_valid <- reactive({
      mode <- input$res_t0_mode
      t0_ok <- if (identical(mode, "manual")) isTRUE(is_res_ks_manual_valid()) else
               if (identical(mode, "peak"))   isTRUE(is_res_ks_peak_idx_valid()) else TRUE
      crit_ok <- if (isTRUE(input$auto_crit_width_res)) TRUE else isTRUE(is_res_crit_w_valid())
      t0_ok && crit_ok
    })
    # (the peak-to-valley ratio needs no dead time)
    pv_inputs_valid <- reactive({
      if (isTRUE(input$auto_crit_width_pv)) TRUE else isTRUE(is_pv_crit_w_valid())
    })
    retf_inputs_valid <- reactive({
      mode <- input$retf_t0_mode
      t0_ok <- if (identical(mode, "manual")) isTRUE(is_retf_t0_manual_valid()) else
               if (identical(mode, "peak"))   isTRUE(is_retf_t0_peak_idx_valid()) else TRUE
      crit_ok <- if (isTRUE(input$auto_crit_width_retf)) TRUE else isTRUE(is_retf_crit_w_valid())
      t0_ok && crit_ok
    })
    sepf_inputs_valid <- reactive({
      mode <- input$sepf_t0_mode
      t0_ok <- if (identical(mode, "manual")) isTRUE(is_sepf_ks_manual_valid()) else
               if (identical(mode, "peak"))   isTRUE(is_sepf_ks_peak_idx_valid()) else TRUE
      crit_ok <- if (isTRUE(input$auto_crit_width_sepf)) TRUE else isTRUE(is_sepf_crit_w_valid())
      t0_ok && crit_ok
    })
    addmets_inputs_valid <- reactive({
      isTRUE(is_addmets_t0_valid()) &&
      isTRUE(is_addmets_len_valid()) &&
      isTRUE(is_addmets_flow_valid()) &&
      isTRUE(is_addmets_id_valid()) &&
      isTRUE(is_addmets_deltap_valid()) &&
      isTRUE(is_addmets_visc_valid()) &&
      isTRUE(is_addmets_dp_valid())
    })

    # Toggle the five Calculate buttons + the Viscosity Calculate.
    observe({
      shinyjs::toggleState("apply_tplate",            condition = isTRUE(tplate_inputs_valid()))
      shinyjs::toggleState("apply_resolution",        condition = isTRUE(res_inputs_valid()))
      shinyjs::toggleState("apply_pv",                condition = isTRUE(pv_inputs_valid()))
      shinyjs::toggleState("apply_retention_factor",  condition = isTRUE(retf_inputs_valid()))
      shinyjs::toggleState("apply_separation_factor", condition = isTRUE(sepf_inputs_valid()))
      shinyjs::toggleState("apply_addmets",           condition = isTRUE(addmets_inputs_valid()))
      shinyjs::toggleState("visc_calc",               condition = isTRUE(visc_inputs_valid()))
    })

    #Update Dropdown lists
    #Theoretical plate method
    tplate_choices <- reactive({
      setNames(c("all", "USP", "TAN", "FW", "S5", "inf", "AH", "EMG", "MOM"),
               i18n_r()$t(c("All",
                            "Half-Height Width, USP/EP/JP (USP)",
                            "Tangent Width, USP before 2022 (TAN)",
                            "Full Width (FW)",
                            "5-Sigma (S5)",
                            "Inflection Point Width (inf)",
                            "Area-Height (AH)",
                            "Exponentially-Modified Gaussian",
                            "Statistical Moments (MOM)")))
    })

    output$tplate_method_ui <- renderUI({
      current <- isolate(input$tplate_method)
      sel <- if (!is.null(current)) current else config$perf$tplate$method$selected
      selectInput(ns("tplate_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Calculation Method"),
                    i18n_r()$t("Theoretical plates calculation algorithm"),
                    i18n_r()$t("Select the method(s) for calculating theoretical plates: the half-height width of the harmonized USP/EP/JP (USP), the tangent width of the USP before 2022 (TAN), full peak width, 5-sigma, inflection point, area-height, EMG-based, or statistical moments (MOM, which can be added to All)."),
                    i18n_r()$t("Calculation Method")),
                  choices = tplate_choices(), selected = sel, multiple = TRUE)
    })

    #Impedance method
    imped_choices <- reactive({
      setNames(c("all", "indiv", "univ"),
               i18n_r()$t(c("All",
                            "Individual",
                            "Universal")))
    })

    output$tplate_imped_met_ui <- renderUI({
      current <- isolate(input$tplate_imped_met)
      sel <- if (!is.null(current)) current else config$perf$tplate$imped_met$selected
      selectInput(ns("tplate_imped_met"),
                  label = label_tooltip_help(
                    i18n_r()$t("Impedance Calculation Method"),
                    i18n_r()$t("Column impedance calculation algorithm"),
                    i18n_r()$t("Select the column impedance calculation method: individual, universal, or all."),
                    i18n_r()$t("Impedance Calculation Method")),
                  choices = imped_choices(), selected = sel, multiple = TRUE)
    })

    #Resolution method
    res_choices <- reactive({
      setNames(c("all", "W0", "Wtan", "W50_1", "W50_2", "sepret"),
               i18n_r()$t(c("All",
                            "Full Width",
                            "Tangent Width, USP before 2022",
                            "Half-Height Width, USP/EP/JP",
                            "Half-Width (variant 2)",
                            "Fundamental Resolution Equation")))
    })

    output$res_method_ui <- renderUI({
      current <- isolate(input$res_method)
      sel <- if (!is.null(current)) current else config$perf$res$method$selected
      selectInput(ns("res_method"),
                  label = label_tooltip_help(
                    i18n_r()$t("Calculation Method"),
                    i18n_r()$t("Resolution calculation algorithm"),
                    i18n_r()$t("Select the method(s) for calculating resolution: full width, the half-height width of the harmonized USP/EP/JP, the tangent width of the USP before 2022, a second half-width variant, or the fundamental resolution equation."),
                    i18n_r()$t("Calculation Method")),
                  choices = res_choices(), selected = sel, multiple = TRUE)
    })

    #Additional metrics selection
    addmet_choices <- reactive({
      setNames(c("all", "linvel", "porosity", "flowres", "pabil", "spabil"),
               i18n_r()$t(c("All",
                            "Linear Velocity",
                            "Packing Porosity",
                            "Flow Resistance",
                            "Permeability",
                            "Specific Permeability")))
    })

    output$addmets_which_mets_ui <- renderUI({
      current <- isolate(input$addmets_which_mets)
      sel <- if (!is.null(current)) current else config$perf$addmets$which_mets$selected
      selectInput(ns("addmets_which_mets"),
                  label = label_tooltip_help(
                    i18n_r()$t("Metrics to Calculate"),
                    i18n_r()$t("Select column-specific metrics"),
                    i18n_r()$t("Select which column-specific metrics to calculate: linear velocity, packing porosity, flow resistance, permeability, or specific permeability."),
                    i18n_r()$t("Metrics to Calculate")),
                  choices = addmet_choices(), selected = sel, multiple = TRUE)
    })

    #Viscosity solvents selection
    visc_choices <- reactive({
      setNames(c("meoh", "mecn", "h2o", "etoh", "ipa", "acet", "etac", "thf", "chcl3", "benz", "chex", "dee", "buoh"),
               i18n_r()$t(c("Methanol",
                            "Acetonitrile",
                            "Water",
                            "Ethanol",
                            "Isopropanol",
                            "Acetone",
                            "Ethyl Acetate",
                            "Tetrahydrofuran",
                            "Chloroform",
                            "Benzene",
                            "Cyclohexane",
                            "Diethyl Ether",
                            "Butanol")))
    })

    output$visc_which_solv_ui <- renderUI({
      current <- isolate(input$visc_which_solv)
      sel <- if (!is.null(current)) current else config$perf$visc$which_solv$selected
      selectInput(ns("visc_which_solv"),
                  label = label_tooltip_help(
                    i18n_r()$t("Mobile phase components"),
                    i18n_r()$t("Select solvents in mobile phase"),
                    i18n_r()$t("Choose the components present in the mobile phase. Their fractions are entered below and combined into a viscosity estimate using Vogel/DIPPR105 models (or experimental tables for binary aqueous mixtures)."),
                    i18n_r()$t("Mobile phase components")),
                  choices = visc_choices(), selected = sel, multiple = TRUE)
    })

    #Fraction type selection
    frac_choices <- reactive({
      setNames(c("vol", "mass", "mol"),
               i18n_r()$t(c("Volume fraction",
                            "Mass fraction",
                            "Mole fraction")))
    })

    output$visc_fractype_ui <- renderUI({
      current <- isolate(input$visc_fractype)
      sel <- if (!is.null(current)) current else config$perf$visc$fractype$selected
      selectInput(ns("visc_fractype"),
                  label = label_tooltip_help(
                    i18n_r()$t("Fraction Type"),
                    i18n_r()$t("Type of fraction for composition"),
                    i18n_r()$t("Type of fraction used to specify mobile-phase composition: volume, mass, or mole fraction."),
                    i18n_r()$t("Fraction Type")),
                  choices = frac_choices(), selected = sel, multiple = FALSE)
    })

    #Dead time mode selection
    dtmode_choices <- reactive({
      setNames(c("manual", "peak"),
               i18n_r()$t(c("Manual",
                            "Based on Peak")))
    })

    output$tplate_t0_mode_ui <- renderUI({
      current <- isolate(input$tplate_t0_mode)
      sel <- if (!is.null(current)) current else config$perf$tplate$t0_mode$selected
      selectInput(ns("tplate_t0_mode"),
        label = label_tooltip_help(
          i18n_r()$t("Dead Time (t0) Mode"),
          i18n_r()$t("Manual entry or peak-based t0"),
          i18n_r()$t("How to specify the dead time (t0): enter it manually, or pick a detected peak whose retention time is t0."),
          i18n_r()$t("Dead Time (t0) Mode")),
        choices = dtmode_choices(), selected = sel)
    })
    output$res_t0_mode_ui <- renderUI({
      current <- isolate(input$res_t0_mode)
      sel <- if (!is.null(current)) current else config$perf$res$t0_mode$selected
      selectInput(ns("res_t0_mode"),
        label = label_tooltip_help(
          i18n_r()$t("Dead Time (t0) Mode"),
          i18n_r()$t("Manual entry or peak-based t0"),
          i18n_r()$t("How to specify the dead time (t0): enter it manually, or pick a detected peak whose retention time is t0."),
          i18n_r()$t("Dead Time (t0) Mode")),
        choices = dtmode_choices(), selected = sel)
    })
    output$retf_t0_mode_ui <- renderUI({
      current <- isolate(input$retf_t0_mode)
      sel <- if (!is.null(current)) current else config$perf$retf$t0_mode$selected
      selectInput(ns("retf_t0_mode"),
        label = label_tooltip_help(
          i18n_r()$t("Dead Time (t0) Mode"),
          i18n_r()$t("Manual entry or peak-based t0"),
          i18n_r()$t("How to specify the dead time (t0): enter it manually, or pick a detected peak whose retention time is t0."),
          i18n_r()$t("Dead Time (t0) Mode")),
        choices = dtmode_choices(), selected = sel)
    })
    output$sepf_t0_mode_ui <- renderUI({
      current <- isolate(input$sepf_t0_mode)
      sel <- if (!is.null(current)) current else config$perf$sepf$t0_mode$selected
      selectInput(ns("sepf_t0_mode"),
        label = label_tooltip_help(
          i18n_r()$t("Dead Time (t0) Mode"),
          i18n_r()$t("Manual entry or peak-based t0"),
          i18n_r()$t("How to specify the dead time (t0): enter it manually, or pick a detected peak whose retention time is t0."),
          i18n_r()$t("Dead Time (t0) Mode")),
        choices = dtmode_choices(), selected = sel)
    })

    # --- Server-rendered inputs for i18n support (Theoretical Plates) ---

    output$tplate_len_ui <- renderUI({
      current <- isolate(input$tplate_len)
      val <- if (!is.null(current)) current else config$perf$tplate$len$value
      range_badge_input(
        ns = ns, input_id = "tplate_len",
        label_text = i18n_r()$t("Column Length (mm)"),
        value = val,
        min_val = 5, max_val = 300, step = 1,
        tooltip = i18n_r()$t("Column Length (mm) — physical length of the HPLC column. Valid range: 5-300 mm."),
        help = input_help(i18n_r()$t("Physical length of the HPLC column. Valid range: 5-300 mm."), title = i18n_r()$t("Column Length (mm)"))
      )
    })

    output$tplate_dp_ui <- renderUI({
      current <- isolate(input$tplate_dp)
      val <- if (!is.null(current)) current else config$perf$tplate$dp$value
      range_badge_input(
        ns = ns, input_id = "tplate_dp",
        label_text = i18n_r()$t("Particle Size (µm)"),
        value = val,
        min_val = 1, max_val = 10, step = 0.1,
        tooltip = i18n_r()$t("Particle Size (µm) — stationary-phase particle diameter. Valid range: 1-10 µm."),
        help = input_help(i18n_r()$t("Stationary-phase particle diameter. Valid range: 1-10 µm."), title = i18n_r()$t("Particle Size (µm)"))
      )
    })

    # Gradient time (peak capacity) and the instrument's extra-column volume and variance (LCQC 1.5.0); all optional
    output$tplate_tg_ui <- renderUI({
      current <- isolate(input$tplate_tg)
      val <- if (!is.null(current)) current else config$perf$tplate$tg$value
      range_badge_input(
        ns = ns, input_id = "tplate_tg",
        label_text = i18n_r()$t("Gradient Time (min)"),
        value = if (is.null(val)) NA else val,
        min_val = 0.1, max_val = 600, step = 0.1,
        tooltip = i18n_r()$t("Gradient Time (min): for a gradient test, the peak capacity is calculated from it. Leave blank for an isocratic test."),
        help = input_help(i18n_r()$t("Duration of the gradient. The peak capacity is 1 + gradient time / mean peak width (4 sigma, from the width at half height). Leave blank for an isocratic test."),
                          title = i18n_r()$t("Gradient Time (min)"))
      )
    })
    output$tplate_ec_vol_ui <- renderUI({
      current <- isolate(input$tplate_ec_vol)
      val <- if (!is.null(current)) current else config$perf$tplate$ec_vol$value
      range_badge_input(
        ns = ns, input_id = "tplate_ec_vol",
        label_text = i18n_r()$t("Extra-Column Volume (µL)"),
        value = if (is.null(val)) NA else val,
        min_val = 0, max_val = 1000, step = 0.1,
        tooltip = i18n_r()$t("Extra-Column Volume (µL): the instrument's volume from the injector to the detector, measured with a union in place of the column. Optional."),
        help = input_help(i18n_r()$t("The instrument's own volume from the injector to the detector cell. Measure it with a zero-dead-volume union in place of the column (Measure from this chromatogram). It is subtracted from the retention times for the corrected plate numbers. Belongs to the instrument: it is not stored in a method version."),
                          title = i18n_r()$t("Extra-Column Volume (µL)"))
      )
    })
    output$tplate_ec_var_ui <- renderUI({
      current <- isolate(input$tplate_ec_var)
      val <- if (!is.null(current)) current else config$perf$tplate$ec_var$value
      range_badge_input(
        ns = ns, input_id = "tplate_ec_var",
        label_text = i18n_r()$t("Extra-Column Variance (µL²)"),
        value = if (is.null(val)) NA else val,
        min_val = 0, max_val = 2000, step = 0.1,
        tooltip = i18n_r()$t("Extra-Column Variance (µL²): the instrument's own band broadening. When given, plate numbers corrected for it (Nc) are added. Optional."),
        help = input_help(i18n_r()$t("The instrument's own band broadening (injector, tubing, detector cell), measured with a zero-dead-volume union in place of the column. Variances add, so it is subtracted from each peak's variance: the corrected plate numbers (Nc) are those of the column alone. Needs the flow rate (Additional Performance Metrics). Belongs to the instrument: it is not stored in a method version."),
                          title = i18n_r()$t("Extra-Column Variance (µL²)"))
      )
    })
    # Measure the instrument from the loaded chromatogram (a run with a union in place of the column)
    observeEvent(input$tplate_ec_measure, {
      det <- sync$peak_detection$outputs
      if (is.null(det)) {
        showNotification(i18n_r()$t("No peak detection data available. Please perform peak detection first."), type = "warning")
        return()
      }
      flow <- input$addmets_flow
      if (.is_missing_num(flow) || !isTRUE(flow > 0)) {
        showNotification(i18n_r()$t("Enter the flow rate of the union run under Additional Performance Metrics first."), type = "warning")
        return()
      }
      m <- tryCatch(lcqc::lcqc_system_dispersion(det, flow = flow), error = function(e) e)
      if (inherits(m, "error")) {
        showNotification(paste(i18n_r()$t("The union run could not be measured:"), conditionMessage(m)), type = "error")
        return()
      }
      updateNumericInput(session, "tplate_ec_vol", value = round(m$ec_vol, 2))
      updateNumericInput(session, "tplate_ec_var", value = round(m$ec_var, 2))
      showNotification(sprintf(i18n_r()$t("Instrument measured at %s mL/min: extra-column volume %s µL, variance %s µL² (sigma %s µL). Load a column run to use them."),
                               flow, signif(m$ec_vol, 4), signif(m$ec_var, 4), signif(m$sigma, 3)), type = "message", duration = 12)
    }, ignoreInit = TRUE)

    # The instrument's extra-column values in the database (LCQC 1.5.0, database schema 3): taken from an instrument,
    # or saved to one (the Registers page shows and edits them too; batches run on an instrument use its values).
    # Shown only when a database of schema 3 or later is open.
    ec_db <- function() {
      get <- session$userData$lcqc_db
      db <- if (is.function(get)) get() else NULL
      if (!is.null(db) && isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 3L)) db else NULL
    }
    output$tplate_ec_db_ui <- renderUI({
      if (is.null(ec_db())) return(NULL)
      div(style = "margin: -8px 0 15px 0; display: flex; gap: 6px; flex-wrap: wrap;",
          actionButton(ns("tplate_ec_from_db"), i18n_r()$t("From an instrument..."), icon = icon("database"), class = "btn-sm btn-default",
                       title = i18n_r()$t("Take the extra-column values saved for an instrument in the database.")),
          actionButton(ns("tplate_ec_to_db"), i18n_r()$t("Save to an instrument..."), icon = icon("floppy-disk"), class = "btn-sm btn-default",
                       title = i18n_r()$t("Save these extra-column values for an instrument in the database: batches run on it use them for the corrected plate numbers (Nc).")))
    })
    # The instrument of the loaded file (its match text), else the only one registered; NULL when neither
    ec_file_instrument <- function() {
      md <- tryCatch(isolate(sync$infile$metadata), error = function(e) NULL)
      fname <- tryCatch(isolate(sync$status_bar$file_name), error = function(e) NULL)
      one <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_character_ else as.character(x[1])
      texts <- c(instrument_name = one(if (is.list(md)) (if (!is.null(md$instrument_name)) md$instrument_name else md$system_name)),
                 file_name = one(if (!is.null(fname) && !identical(fname, "-")) fname else if (is.list(md)) md$file_name))
      hit <- db_call(lcqc::lcqc_db_find_instrument, texts, alert = FALSE, session = session)
      if (NROW(hit) == 1L) return(as.character(hit$instrument_id[1]))
      d <- db_call(lcqc::lcqc_db_default_instrument, alert = FALSE, session = session)
      if (NROW(d)) as.character(d$instrument_id[1]) else NULL
    }
    ec_fmt <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) "\u2014" else format(signif(as.numeric(x[1]), 4), trim = TRUE)
    observeEvent(input$tplate_ec_from_db, {
      ins <- db_call(lcqc::lcqc_db_list, "instrument", alert = FALSE, session = session)
      ins <- if (NROW(ins) && "ec_variance_ul2" %in% names(ins)) ins[!is.na(ins$ec_variance_ul2) & ins$status != "retired", , drop = FALSE] else NULL
      if (!NROW(ins)) {
        showNotification(i18n_r()$t("No instrument in the database has extra-column values yet. Measure them here with a union run and save them to an instrument, or enter them on the Registers page."),
                         type = "warning", duration = 12)
        return()
      }
      lab <- paste0(ins$name, " \u2014 ", vapply(ins$ec_volume_ul, ec_fmt, ""), " \u00b5L, ", vapply(ins$ec_variance_ul2, ec_fmt, ""), " \u00b5L\u00b2",
                    ifelse(is.na(ins$ec_measured_on), "", paste0(" (", ins$ec_measured_on, ")")))
      sel <- ec_file_instrument()
      showModal(modalDialog(
        title = i18n_r()$t("Extra-column values of an instrument"), easyClose = TRUE,
        selectInput(ns("tplate_ec_ins"), i18n_r()$t("Instrument"), choices = stats::setNames(as.character(ins$instrument_id), lab),
                    selected = if (!is.null(sel) && sel %in% as.character(ins$instrument_id)) sel else NULL, width = "100%"),
        footer = tagList(modalButton(i18n_r()$t("Cancel")),
                         actionButton(ns("tplate_ec_use"), i18n_r()$t("Use these values"), class = "btn-primary"))))
    }, ignoreInit = TRUE)
    observeEvent(input$tplate_ec_use, {
      v <- db_call(lcqc::lcqc_db_instrument_dispersion, as.numeric(input$tplate_ec_ins), session = session)
      removeModal()
      if (is.null(v)) return()
      updateNumericInput(session, "tplate_ec_vol", value = if (is.na(v$ec_vol)) NA else v$ec_vol)
      updateNumericInput(session, "tplate_ec_var", value = v$ec_var)
      showNotification(sprintf(i18n_r()$t("Extra-column values of %s entered: volume %s µL, variance %s µL². Click Calculate."),
                               v$name, ec_fmt(v$ec_vol), ec_fmt(v$ec_var)), type = "message", duration = 10)
    }, ignoreInit = TRUE)
    observeEvent(input$tplate_ec_to_db, {
      vv <- input$tplate_ec_var
      if (.is_missing_num(vv) || !isTRUE(vv >= 0)) {
        showNotification(i18n_r()$t("Enter the extra-column variance first, or measure it from a union run."), type = "warning")
        return()
      }
      ins <- db_call(lcqc::lcqc_db_list, "instrument", alert = FALSE, session = session)
      ins <- if (NROW(ins)) ins[ins$status != "retired", , drop = FALSE] else NULL
      if (!NROW(ins)) {
        showNotification(i18n_r()$t("No instrument is registered: add it on the Registers page of the database first."), type = "warning", duration = 10)
        return()
      }
      sel <- ec_file_instrument()
      flow <- input$addmets_flow
      showModal(modalDialog(
        title = i18n_r()$t("Save the extra-column values to an instrument"), easyClose = FALSE,
        selectInput(ns("tplate_ec_save_ins"), i18n_r()$t("Instrument"), choices = stats::setNames(as.character(ins$instrument_id), ins$name),
                    selected = if (!is.null(sel) && sel %in% as.character(ins$instrument_id)) sel else NULL, width = "100%"),
        tags$p(sprintf(i18n_r()$t("Extra-column volume %s µL, variance %s µL²."), ec_fmt(input$tplate_ec_vol), ec_fmt(vv))),
        fluidRow(column(6, numericInput(ns("tplate_ec_save_flow"), i18n_r()$t("Measured at flow rate (mL/min)"),
                                        value = if (.is_missing_num(flow)) NA else flow, min = 0, step = 0.01)),
                 column(6, suppressWarnings(dateInput(ns("tplate_ec_save_on"), i18n_r()$t("Measured on"), value = Sys.Date())))),
        uiOutput(ns("tplate_ec_save_old")),
        tags$p(class = "text-muted", style = "font-size: 12px;",
               i18n_r()$t("Batches run on this instrument use these values for the corrected plate numbers (Nc). The change is kept in the instrument's history.")),
        footer = tagList(modalButton(i18n_r()$t("Cancel")),
                         actionButton(ns("tplate_ec_save"), i18n_r()$t("Save"), class = "btn-primary"))))
    }, ignoreInit = TRUE)
    output$tplate_ec_save_old <- renderUI({
      id <- input$tplate_ec_save_ins
      req(id)
      v <- db_call(lcqc::lcqc_db_instrument_dispersion, as.numeric(id), alert = FALSE, session = session)
      if (is.null(v)) return(NULL)
      tags$p(class = "text-warning", style = "font-size: 12px;",
             sprintf(i18n_r()$t("Replaces the values saved for it: volume %s µL, variance %s µL² (%s)."),
                     ec_fmt(v$ec_vol), ec_fmt(v$ec_var), if (is.na(v$measured_on)) "\u2014" else v$measured_on))
    })
    observeEvent(input$tplate_ec_save, {
      ev <- input$tplate_ec_vol
      fl <- input$tplate_ec_save_flow
      on <- input$tplate_ec_save_on
      vals <- list(ec_volume_ul = if (.is_missing_num(ev)) NA else ev, ec_variance_ul2 = input$tplate_ec_var,
                   ec_flow_ml_min = if (.is_missing_num(fl)) NA else fl,
                   ec_measured_on = if (is.null(on) || !length(on) || is.na(on[1])) NA else format(as.Date(on[1])))
      db_call(lcqc::lcqc_db_register_save, "instrument", vals, id = as.numeric(input$tplate_ec_save_ins), write = TRUE,
              session = session, success = function(x) {
                removeModal()
                showNotification(i18n_r()$t("The extra-column values were saved for the instrument."), type = "message")
              })
    }, ignoreInit = TRUE)

    output$tplate_show_widths_ui <- renderUI({
      current <- isolate(input$tplate_show_widths)
      val <- if (!is.null(current)) current else config$perf$tplate$show_widths$value
      checkboxInput(ns("tplate_show_widths"),
                    label = label_with_tooltip(
                      i18n_r()$t("Show widths"),
                      i18n_r()$t("Include peak half-widths and related measurements in the Theoretical Plates results table.")
                    ),
                    value = val)
    })

    output$auto_crit_width_tplate_ui <- renderUI({
      current <- isolate(input$auto_crit_width_tplate)
      val <- if (!is.null(current)) current else config$perf$tplate$manual_crit_tplate$value
      checkboxInput(ns("auto_crit_width_tplate"),
                    label = label_with_tooltip(
                      i18n_r()$t("Determine critical width automatically"),
                      i18n_r()$t("Choose whether the critical width used for Theoretical Plates should be determined automatically or entered manually.")
                    ),
                    value = val)
    })

    output$tplate_crit_w_ui <- renderUI({
      current <- isolate(input$tplate_crit_w)
      val <- if (!is.null(current)) current else config$perf$tplate$crit_w_tplate$value
      range_badge_input(
        ns = ns, input_id = "tplate_crit_w",
        label_text = i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1, max_val = crit_w_perf_max(),
        step = 1,
        tooltip = i18n_r()$t("Critical Width — minimum number of consecutive points where the signal lies below the FastChrom baseline that makes the baseline be fitted again. Valid range: 1 to the largest inflection-point width in the Peak Table."),
        help = input_help(i18n_r()$t("Manual value for the critical width of the FastChrom baselines (whole number of data points). When it is determined automatically, the smallest inflection-point width of the detected peaks is used."), title = i18n_r()$t("Critical Width"))
      )
    })

    output$tplate_deltap_ui <- renderUI({
      current <- isolate(input$tplate_deltap)
      val <- if (!is.null(current)) current else config$perf$tplate$deltap$value
      range_badge_input(
        ns = ns, input_id = "tplate_deltap",
        label_text = i18n_r()$t("Back Pressure (bar)"),
        value = val,
        min_val = 1, max_val = 1500, step = 1,
        tooltip = i18n_r()$t("Back Pressure (bar) — operating pressure of the column. Conventional HPLC: 50-400 bar; UHPLC may exceed 1000 bar"),
        help = input_help(i18n_r()$t("Operating pressure of the column. Conventional HPLC: 50-400 bar; UHPLC may exceed 1000 bar."), title = i18n_r()$t("Back Pressure (bar)"))
      )
    })

    output$tplate_visc_ui <- renderUI({
      current <- isolate(input$tplate_visc)
      val <- if (!is.null(current)) current else config$perf$tplate$visc$value
      range_badge_input(
        ns = ns, input_id = "tplate_visc",
        label_text = i18n_r()$t("Mobile Phase Viscosity (mPas)"),
        value = val,
        min_val = 0.1, max_val = 10, step = 0.1,
        tooltip = i18n_r()$t("Mobile Phase Viscosity (mPa·s) — viscosity of the mobile phase. Valid range: 0.1-10 mPa·s."),
        help = input_help(i18n_r()$t("Viscosity of the mobile phase. Valid range: 0.1-10 mPa·s. Use the calculator button to compute this from a solvent blend."), title = i18n_r()$t("Mobile Phase Viscosity (mPas)"))
      )
    })

    output$tplate_t0_manual_ui <- renderUI({
      current <- isolate(input$tplate_t0_manual)
      val <- if (!is.null(current)) current else config$perf$tplate$t0_manual$value
      range_badge_input(
        ns = ns, input_id = "tplate_t0_manual",
        label_text = i18n_r()$t("Dead Time (minutes)"),
        value = val,
        min_val = 0.001, max_val = penultimate_peak_rt(),
        step = 0.01,
        tooltip = i18n_r()$t("Dead Time (minutes) — retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."),
        help = input_help(i18n_r()$t("Retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."), title = i18n_r()$t("Dead Time (minutes)"))
      )
    })

    output$tplate_t0_peak_index_ui <- renderUI({
      current <- isolate(input$tplate_t0_peak_index)
      val <- if (!is.null(current)) current else config$perf$tplate$t0_peak_index$value
      range_badge_input(
        ns = ns, input_id = "tplate_t0_peak_index",
        label_text = i18n_r()$t("Dead Time Peak"),
        value = val,
        min_val = 1, max_val = n_peaks_minus_1(),
        step = 1,
        tooltip = i18n_r()$t("Dead Time Peak — index of the detected peak treated as the t0 marker. Must be in 1..(n_peaks − 1) so at least one real peak elutes after t0."),
        help = input_help(i18n_r()$t("Index of the detected peak treated as the t0 marker. Must leave at least one real peak after t0."), title = i18n_r()$t("Dead Time Peak"))
      )
    })

    # --- Server-rendered inputs for i18n support (Resolution) ---

    output$res_peaks1_manual_ui <- renderUI({
      current <- isolate(input$res_peaks1_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "res_peaks1_manual",
        label_text = i18n_r()$t("Peaks 1"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select or Auto-generate"),
        tooltip = i18n_r()$t("First peak in each resolution pair. Use Visual Select or Auto-generate pairs to choose peaks."),
        help = input_help(i18n_r()$t("First peak in each resolution pair. Use Visual Select or Auto-generate pairs buttons to choose peaks."), title = i18n_r()$t("Peaks 1"))
      )
    })

    output$res_peaks2_manual_ui <- renderUI({
      current <- isolate(input$res_peaks2_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "res_peaks2_manual",
        label_text = i18n_r()$t("Peaks 2"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select or Auto-generate"),
        tooltip = i18n_r()$t("Second peak in each resolution pair. Use Visual Select or Auto-generate pairs to choose peaks."),
        help = input_help(i18n_r()$t("Second peak in each resolution pair. Use Visual Select or Auto-generate pairs buttons to choose peaks."), title = i18n_r()$t("Peaks 2"))
      )
    })

    output$res_ks_manual_ui <- renderUI({
      current <- isolate(input$res_ks_manual)
      val <- if (!is.null(current)) current else config$perf$res$ks_manual$value
      range_badge_input(
        ns = ns, input_id = "res_ks_manual",
        label_text = i18n_r()$t("Dead Time (minutes)"),
        value = val,
        min_val = 0.001, max_val = penultimate_peak_rt(),
        step = 0.01,
        tooltip = i18n_r()$t("Dead Time (minutes) — retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."),
        help = input_help(i18n_r()$t("Retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."), title = i18n_r()$t("Dead Time (minutes)"))
      )
    })

    output$res_ks_peak_index_ui <- renderUI({
      current <- isolate(input$res_ks_peak_index)
      val <- if (!is.null(current)) current else config$perf$res$ks_peak_index$value
      range_badge_input(
        ns = ns, input_id = "res_ks_peak_index",
        label_text = i18n_r()$t("Dead Time Peak"),
        value = val,
        min_val = 1, max_val = n_peaks_minus_1(),
        step = 1,
        tooltip = i18n_r()$t("Dead Time Peak — index of the detected peak treated as the t0 marker. Must be in 1..(n_peaks − 1) so at least one real peak elutes after t0."),
        help = input_help(i18n_r()$t("Index of the detected peak treated as the t0 marker. Must leave at least one real peak after t0."), title = i18n_r()$t("Dead Time Peak"))
      )
    })

    output$auto_crit_width_res_ui <- renderUI({
      current <- isolate(input$auto_crit_width_res)
      val <- if (!is.null(current)) current else config$perf$res$manual_crit_res$value
      checkboxInput(ns("auto_crit_width_res"),
                    label = label_with_tooltip(
                      i18n_r()$t("Determine critical width automatically"),
                      i18n_r()$t("Choose whether the critical width used for Resolution should be determined automatically or entered manually.")
                    ),
                    value = val)
    })

    output$res_crit_w_ui <- renderUI({
      current <- isolate(input$res_crit_w)
      val <- if (!is.null(current)) current else config$perf$res$crit_w_res$value
      range_badge_input(
        ns = ns, input_id = "res_crit_w",
        label_text = i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1, max_val = crit_w_perf_max(),
        step = 1,
        tooltip = i18n_r()$t("Critical Width — minimum number of consecutive points where the signal lies below the FastChrom baseline that makes the baseline be fitted again. Valid range: 1 to the largest inflection-point width in the Peak Table."),
        help = input_help(i18n_r()$t("Manual value for the critical width of the FastChrom baselines (whole number of data points). When it is determined automatically, the smallest inflection-point width of the detected peaks is used."), title = i18n_r()$t("Critical Width"))
      )
    })

    # --- Server-rendered inputs for i18n support (Peak-to-Valley Ratio) ---

    output$pv_peaks1_manual_ui <- renderUI({
      current <- isolate(input$pv_peaks1_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "pv_peaks1_manual",
        label_text = i18n_r()$t("Peaks 1"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select or Auto-generate"),
        tooltip = i18n_r()$t("First peak in each peak-to-valley pair. Use Visual Select or Auto-generate pairs to choose peaks."),
        help = input_help(i18n_r()$t("First peak in each peak-to-valley pair. Use Visual Select or Auto-generate pairs buttons to choose peaks."), title = i18n_r()$t("Peaks 1"))
      )
    })

    output$pv_peaks2_manual_ui <- renderUI({
      current <- isolate(input$pv_peaks2_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "pv_peaks2_manual",
        label_text = i18n_r()$t("Peaks 2"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select or Auto-generate"),
        tooltip = i18n_r()$t("Second peak in each peak-to-valley pair. Use Visual Select or Auto-generate pairs to choose peaks."),
        help = input_help(i18n_r()$t("Second peak in each peak-to-valley pair. Use Visual Select or Auto-generate pairs buttons to choose peaks."), title = i18n_r()$t("Peaks 2"))
      )
    })

    output$auto_crit_width_pv_ui <- renderUI({
      current <- isolate(input$auto_crit_width_pv)
      val <- if (!is.null(current)) current else !isFALSE(config$perf$pv$manual_crit_pv$value)
      checkboxInput(ns("auto_crit_width_pv"),
                    label = label_with_tooltip(
                      i18n_r()$t("Determine critical width automatically"),
                      i18n_r()$t("Choose whether the critical width used for the Peak-to-Valley Ratio should be determined automatically or entered manually.")
                    ),
                    value = val)
    })

    output$pv_crit_w_ui <- renderUI({
      current <- isolate(input$pv_crit_w)
      val <- if (!is.null(current)) current else (config$perf$pv$crit_w_pv$value %||% 5)
      range_badge_input(
        ns = ns, input_id = "pv_crit_w",
        label_text = i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1, max_val = crit_w_perf_max(),
        step = 1,
        tooltip = i18n_r()$t("Critical Width — minimum number of consecutive points where the signal lies below the FastChrom baseline that makes the baseline be fitted again. Valid range: 1 to the largest inflection-point width in the Peak Table."),
        help = input_help(i18n_r()$t("Manual value for the critical width of the FastChrom baselines (whole number of data points). When it is determined automatically, the smallest inflection-point width of the detected peaks is used."), title = i18n_r()$t("Critical Width"))
      )
    })

    # --- Server-rendered inputs for i18n support (Retention Factor) ---

    # Reference peak of the relative retention: "none" (no relative
    # retention) or one of the available peaks. Its choices follow the
    # peaks; the peak wanted (chosen here, or loaded from a method file
    # before the peaks were detected) is selected again whenever it is
    # one of them.
    retf_ref_wanted <- reactiveVal({
      v <- as.character(unlist(config$perf$retf$ref$selected))
      if (length(v) == 1 && nzchar(v)) v else "none"
    })
    # (only a value that is one of the choices is taken: the select sends ""
    # when it is asked to select a peak it does not offer, so a peak that
    # is not offered yet, e.g. from a method file loaded before the peaks
    # are detected, is shown as "none" and kept for the next choices; the
    # "none" that the select then sends is not taken as a choice)
    retf_ref_hold <- FALSE
    observeEvent(input$retf_ref, {
      v <- input$retf_ref
      hold <- retf_ref_hold
      retf_ref_hold <<- FALSE
      if (hold && identical(v, "none")) return()
      if (length(v) == 1 && nzchar(v) && v %in% isolate(retf_ref_choices())) retf_ref_wanted(v)
    }, ignoreInit = TRUE)
    session$userData$perf_set_retf_ref <- function(v) {
      v <- as.character(unlist(v))
      v <- if (length(v) == 1 && !is.na(v) && nzchar(v)) v else "none"
      retf_ref_wanted(v)
      offered <- v %in% isolate(retf_ref_choices())
      retf_ref_hold <<- !offered
      updateSelectInput(session, "retf_ref", selected = if (offered) v else "none")
    }
    # (the method file saves the peak wanted, also before the peaks are detected)
    session$userData$perf_get_retf_ref <- function() isolate(retf_ref_wanted())
    retf_ref_choices <- reactive({
      ids <- .all_peak_ids()
      c(setNames("none", i18n_r()$t("None")), setNames(as.character(ids), as.character(ids)))
    })
    output$retf_ref_ui <- renderUI({
      ch <- retf_ref_choices()
      want <- isolate(retf_ref_wanted())
      selectInput(ns("retf_ref"),
        label = label_tooltip_help(
          i18n_r()$t("Reference Peak (Relative Retention)"),
          i18n_r()$t("Peak to which the relative retention is calculated"),
          i18n_r()$t("Optional. The reference (standard) peak of the relative retention. When a peak is chosen, the results also give the relative retention r = (tR - tM) / (tRst - tM) and the unadjusted relative retention rG = tR / tRst of each peak (USP <621>, Ph. Eur. 2.2.46). The reference peak must elute after the dead time."),
          i18n_r()$t("Reference Peak (Relative Retention)")),
        choices = ch, selected = if (want %in% ch) want else "none")
    })


    output$retf_t0_manual_ui <- renderUI({
      current <- isolate(input$retf_t0_manual)
      val <- if (!is.null(current)) current else config$perf$retf$t0_manual$value
      range_badge_input(
        ns = ns, input_id = "retf_t0_manual",
        label_text = i18n_r()$t("Dead Time (minutes)"),
        value = val,
        min_val = 0.001, max_val = penultimate_peak_rt(),
        step = 0.01,
        tooltip = i18n_r()$t("Dead Time (minutes) — retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."),
        help = input_help(i18n_r()$t("Retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."), title = i18n_r()$t("Dead Time (minutes)"))
      )
    })

    output$retf_t0_peak_index_ui <- renderUI({
      current <- isolate(input$retf_t0_peak_index)
      val <- if (!is.null(current)) current else config$perf$retf$t0_peak_index$value
      range_badge_input(
        ns = ns, input_id = "retf_t0_peak_index",
        label_text = i18n_r()$t("Dead Time Peak"),
        value = val,
        min_val = 1, max_val = n_peaks_minus_1(),
        step = 1,
        tooltip = i18n_r()$t("Dead Time Peak — index of the detected peak treated as the t0 marker. Must be in 1..(n_peaks − 1) so at least one real peak elutes after t0."),
        help = input_help(i18n_r()$t("Index of the detected peak treated as the t0 marker. Must leave at least one real peak after t0."), title = i18n_r()$t("Dead Time Peak"))
      )
    })

    output$retf_peaks_manual_ui <- renderUI({
      current <- isolate(input$retf_peaks_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "retf_peaks_manual",
        label_text = i18n_r()$t("Peaks"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select to choose peaks"),
        tooltip = i18n_r()$t("Peak indices for which to compute Retention Factor (k'). Use Visual Select or Include all peaks buttons to choose peaks."),
        help = input_help(i18n_r()$t("Peak indices for which to compute Retention Factor (k'). Use Visual Select or Include all peaks buttons to choose peaks."), title = i18n_r()$t("Peaks"))
      )
    })

    output$auto_crit_width_retf_ui <- renderUI({
      current <- isolate(input$auto_crit_width_retf)
      val <- if (!is.null(current)) current else config$perf$retf$manual_crit_retf$value
      checkboxInput(ns("auto_crit_width_retf"),
                    label = label_with_tooltip(
                      i18n_r()$t("Determine critical width automatically"),
                      i18n_r()$t("Choose whether the critical width used for Retention Factor should be determined automatically or entered manually.")
                    ),
                    value = val)
    })

    output$retf_crit_w_ui <- renderUI({
      current <- isolate(input$retf_crit_w)
      val <- if (!is.null(current)) current else config$perf$retf$crit_w_retf$value
      range_badge_input(
        ns = ns, input_id = "retf_crit_w",
        label_text = i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1, max_val = crit_w_perf_max(),
        step = 1,
        tooltip = i18n_r()$t("Critical Width — minimum number of consecutive points where the signal lies below the FastChrom baseline that makes the baseline be fitted again. Valid range: 1 to the largest inflection-point width in the Peak Table."),
        help = input_help(i18n_r()$t("Manual value for the critical width of the FastChrom baselines (whole number of data points). When it is determined automatically, the smallest inflection-point width of the detected peaks is used."), title = i18n_r()$t("Critical Width"))
      )
    })

    # --- Server-rendered inputs for i18n support (Separation Factor) ---

    output$sepf_peaks1_manual_ui <- renderUI({
      current <- isolate(input$sepf_peaks1_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "sepf_peaks1_manual",
        label_text = i18n_r()$t("Peaks 1"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select or Auto-generate"),
        tooltip = i18n_r()$t("First peak in each separation pair. Use Visual Select or Auto-generate pairs to choose peaks."),
        help = input_help(i18n_r()$t("First peak in each separation pair. Use Visual Select or Auto-generate pairs buttons to choose peaks."), title = i18n_r()$t("Peaks 1"))
      )
    })

    output$sepf_peaks2_manual_ui <- renderUI({
      current <- isolate(input$sepf_peaks2_manual)
      val <- if (!is.null(current)) current else ""
      peak_indices_input(
        ns = ns, input_id = "sepf_peaks2_manual",
        label_text = i18n_r()$t("Peaks 2"),
        value = val,
        placeholder = i18n_r()$t("Use Visual Select or Auto-generate"),
        tooltip = i18n_r()$t("Second peak in each separation pair. Use Visual Select or Auto-generate pairs to choose peaks."),
        help = input_help(i18n_r()$t("Second peak in each separation pair. Use Visual Select or Auto-generate pairs buttons to choose peaks."), title = i18n_r()$t("Peaks 2"))
      )
    })

    output$sepf_ks_manual_ui <- renderUI({
      current <- isolate(input$sepf_ks_manual)
      val <- if (!is.null(current)) current else config$perf$sepf$ks_manual$value
      range_badge_input(
        ns = ns, input_id = "sepf_ks_manual",
        label_text = i18n_r()$t("Dead Time (minutes)"),
        value = val,
        min_val = 0.001, max_val = penultimate_peak_rt(),
        step = 0.01,
        tooltip = i18n_r()$t("Dead Time (minutes) — retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."),
        help = input_help(i18n_r()$t("Retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."), title = i18n_r()$t("Dead Time (minutes)"))
      )
    })

    output$sepf_ks_peak_index_ui <- renderUI({
      current <- isolate(input$sepf_ks_peak_index)
      val <- if (!is.null(current)) current else config$perf$sepf$ks_peak_index$value
      range_badge_input(
        ns = ns, input_id = "sepf_ks_peak_index",
        label_text = i18n_r()$t("Dead Time Peak"),
        value = val,
        min_val = 1, max_val = n_peaks_minus_1(),
        step = 1,
        tooltip = i18n_r()$t("Dead Time Peak — index of the detected peak treated as the t0 marker. Must be in 1..(n_peaks − 1) so at least one real peak elutes after t0."),
        help = input_help(i18n_r()$t("Index of the detected peak treated as the t0 marker. Must leave at least one real peak after t0."), title = i18n_r()$t("Dead Time Peak"))
      )
    })

    output$auto_crit_width_sepf_ui <- renderUI({
      current <- isolate(input$auto_crit_width_sepf)
      val <- if (!is.null(current)) current else config$perf$sepf$manual_crit_sepf$value
      checkboxInput(ns("auto_crit_width_sepf"),
                    label = label_with_tooltip(
                      i18n_r()$t("Determine critical width automatically"),
                      i18n_r()$t("Choose whether the critical width used for Separation Factor should be determined automatically or entered manually.")
                    ),
                    value = val)
    })

    output$sepf_crit_w_ui <- renderUI({
      current <- isolate(input$sepf_crit_w)
      val <- if (!is.null(current)) current else config$perf$sepf$crit_w_sepf$value
      range_badge_input(
        ns = ns, input_id = "sepf_crit_w",
        label_text = i18n_r()$t("Critical Width"),
        value = val,
        min_val = 1, max_val = crit_w_perf_max(),
        step = 1,
        tooltip = i18n_r()$t("Critical Width — minimum number of consecutive points where the signal lies below the FastChrom baseline that makes the baseline be fitted again. Valid range: 1 to the largest inflection-point width in the Peak Table."),
        help = input_help(i18n_r()$t("Manual value for the critical width of the FastChrom baselines (whole number of data points). When it is determined automatically, the smallest inflection-point width of the detected peaks is used."), title = i18n_r()$t("Critical Width"))
      )
    })

    # --- Server-rendered inputs for i18n support (Additional Performance Metrics) ---

    output$addmets_t0_ui <- renderUI({
      current <- isolate(input$addmets_t0)
      val <- if (!is.null(current)) current else config$perf$addmets$t0$value
      range_badge_input(
        ns = ns, input_id = "addmets_t0",
        label_text = i18n_r()$t("Dead Time (minutes)"),
        value = val,
        min_val = 0.001, max_val = penultimate_peak_rt(),
        step = 0.01,
        tooltip = i18n_r()$t("Dead Time (minutes) — retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."),
        help = input_help(i18n_r()$t("Retention time of an unretained marker (t0). Bounded above by the retention time of the penultimate detected peak."), title = i18n_r()$t("Dead Time (minutes)"))
      )
    })

    output$addmets_len_ui <- renderUI({
      current <- isolate(input$addmets_len)
      val <- if (!is.null(current)) current else config$perf$addmets$len$value
      range_badge_input(
        ns = ns, input_id = "addmets_len",
        label_text = i18n_r()$t("Column Length (mm)"),
        value = val,
        min_val = 5, max_val = 300, step = 1,
        tooltip = i18n_r()$t("Column Length (mm) — physical length of the HPLC column. Valid range: 5-300 mm."),
        help = input_help(i18n_r()$t("Physical length of the HPLC column. Valid range: 5-300 mm."), title = i18n_r()$t("Column Length (mm)"))
      )
    })

    output$addmets_flow_ui <- renderUI({
      current <- isolate(input$addmets_flow)
      val <- if (!is.null(current)) current else config$perf$addmets$flow$value
      range_badge_input(
        ns = ns, input_id = "addmets_flow",
        label_text = i18n_r()$t("Flow Rate (mL/min)"),
        value = val,
        min_val = 0.02, max_val = 100, step = 0.01,
        tooltip = i18n_r()$t("Flow Rate (mL/min) — mobile-phase flow rate. Valid range: 0.02-100 mL/min."),
        help = input_help(i18n_r()$t("Mobile-phase flow rate. Valid range: 0.02-100 mL/min."), title = i18n_r()$t("Flow Rate (mL/min)"))
      )
    })

    output$addmets_id_ui <- renderUI({
      current <- isolate(input$addmets_id)
      val <- if (!is.null(current)) current else config$perf$addmets$id$value
      range_badge_input(
        ns = ns, input_id = "addmets_id",
        label_text = i18n_r()$t("Column Internal Diameter (mm)"),
        value = val,
        min_val = 0.075, max_val = 50, step = 0.025,
        tooltip = i18n_r()$t("Column Internal Diameter (mm) — inner bore of the column. Valid range: 0.075-50 mm."),
        help = input_help(i18n_r()$t("Inner bore of the column. Valid range: 0.075-50 mm."), title = i18n_r()$t("Column Internal Diameter (mm)"))
      )
    })

    output$addmets_deltap_ui <- renderUI({
      current <- isolate(input$addmets_deltap)
      val <- if (!is.null(current)) current else config$perf$addmets$deltap$value
      range_badge_input(
        ns = ns, input_id = "addmets_deltap",
        label_text = i18n_r()$t("Back Pressure (bar)"),
        value = val,
        min_val = 1, max_val = 1500, step = 1,
        tooltip = i18n_r()$t("Back Pressure (bar) — operating pressure of the column. Conventional HPLC: 50-400 bar; UHPLC may exceed 1000 bar"),
        help = input_help(i18n_r()$t("Operating pressure of the column. Conventional HPLC: 50-400 bar; UHPLC may exceed 1000 bar."), title = i18n_r()$t("Back Pressure (bar)"))
      )
    })

    output$addmets_visc_ui <- renderUI({
      current <- isolate(input$addmets_visc)
      val <- if (!is.null(current)) current else config$perf$addmets$visc$value
      range_badge_input(
        ns = ns, input_id = "addmets_visc",
        label_text = i18n_r()$t("Mobile Phase Viscosity (mPas)"),
        value = val,
        min_val = 0.1, max_val = 10, step = 0.1,
        tooltip = i18n_r()$t("Mobile Phase Viscosity (mPa·s) — viscosity of the mobile phase. Valid range: 0.1-10 mPa·s."),
        help = input_help(i18n_r()$t("Viscosity of the mobile phase. Valid range: 0.1-10 mPa·s. Use the calculator button to compute this from a solvent blend."), title = i18n_r()$t("Mobile Phase Viscosity (mPas)"))
      )
    })

    output$addmets_dp_ui <- renderUI({
      current <- isolate(input$addmets_dp)
      val <- if (!is.null(current)) current else config$perf$addmets$dp$value
      range_badge_input(
        ns = ns, input_id = "addmets_dp",
        label_text = i18n_r()$t("Particle Size (µm)"),
        value = val,
        min_val = 1, max_val = 10, step = 0.1,
        tooltip = i18n_r()$t("Particle Size (µm) — stationary-phase particle diameter. Valid range: 1-10 µm."),
        help = input_help(i18n_r()$t("Stationary-phase particle diameter. Valid range: 1-10 µm."), title = i18n_r()$t("Particle Size (µm)"))
      )
    })

    # --- Server-rendered inputs for i18n support (Viscosity) ---

    output$visc_temp_ui <- renderUI({
      current <- isolate(input$visc_temp)
      val <- if (!is.null(current)) current else 25
      range_badge_input(
        ns = ns, input_id = "visc_temp",
        label_text = i18n_r()$t("Temperature (°C)"),
        value = val,
        min_val = visc_temp_min(), max_val = visc_temp_max(),
        step = 1,
        tooltip = i18n_r()$t("Temperature (°C) — mobile-phase temperature for viscosity calculation. The valid range is determined dynamically from the selected mobile-phase components (most restrictive intersection of their Vogel + DIPPR105 temperature ranges; for aqueous binary mixtures, the experimental interpolation table's range applies)."),
        help = input_help(i18n_r()$t("Mobile-phase temperature for viscosity calculation. The valid range is determined dynamically from the selected mobile-phase components."), title = i18n_r()$t("Temperature (°C)"))
      )
    })

    #Prevent Lazy-Loading (needed for saved settings to load correctly)
    outputOptions(output, "tab8_tplate_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "tab8_res_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "tab8_pv_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "tab8_retf_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "tab8_sepf_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "tab8_addmets_HELP", suspendWhenHidden = FALSE)
    outputOptions(output, "tab8_visc_HELP", suspendWhenHidden = FALSE)

    outputOptions(output, "tplate_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_imped_met_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_method_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_which_mets_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "visc_which_solv_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "visc_fractype_ui", suspendWhenHidden = FALSE)

    outputOptions(output, "tplate_t0_mode_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_t0_mode_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_t0_mode_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_t0_mode_ui", suspendWhenHidden = FALSE)

    # New server-rendered inputs outputOptions
    outputOptions(output, "tplate_len_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_dp_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_tg_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_ec_vol_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_ec_var_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_show_widths_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_tplate_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_crit_w_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_deltap_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_visc_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_t0_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "tplate_t0_peak_index_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_peaks1_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_peaks2_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_ks_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_ks_peak_index_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_res_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "res_crit_w_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pv_peaks1_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pv_peaks2_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_pv_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "pv_crit_w_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_ref_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_t0_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_t0_peak_index_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_peaks_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_retf_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_crit_w_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_peaks1_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_peaks2_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_ks_manual_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_ks_peak_index_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "auto_crit_width_sepf_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_crit_w_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_t0_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_len_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_flow_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_id_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_deltap_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_visc_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_dp_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "visc_temp_ui", suspendWhenHidden = FALSE)

    # -------------------------------------------------------------------
    # Dead Time Peak Display Renderers
    #
    # When the user selects a peak index for the dead time (t0), show the
    # actual retention time inline next to the input. Uses ORIGINAL peak
    # data (ALL detected peaks, not filtered by exclusions) because the
    # dead time peak index refers to the overall peak table.
    # -------------------------------------------------------------------
    .get_original_peak_rt <- function(peak_index, fitted = NULL) {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(NA_real_)
      pe <- outs$results$Peak_Extents
      if (is.null(pe) || nrow(pe) == 0) return(NA_real_)
      if (is.na(peak_index) || peak_index < 1 || peak_index > nrow(pe)) return(NA_real_)
      # The calculations use the accurate (fitted) apex of the peak: show that
      if (length(fitted) == nrow(pe) && !is.na(fitted[peak_index])) return(fitted[peak_index])
      rt_col <- if ("rt_finmax" %in% colnames(pe)) pe$rt_finmax else pe$rt_sigmax
      rt_col[peak_index]
    }

    # Accurate (fitted) apex retention times of the peaks of a peak
    # detection, exactly as the calculations get them (lcqc::dtprep, which
    # keeps its recent results, so a later Calculate reuses this work).
    .fitted_rt <- function(det, crit_w = "auto") {
      if (is.null(det) || is.null(det$results)) return(NULL)
      tryCatch({
        rt <- NULL
        utils::capture.output(rt <- suppressWarnings(lcqc::dtprep(det, crit_w = crit_w))$acc_tops[, "rt_max"])
        rt
      }, error = function(e) NULL)
    }
    .crit_w_of <- function(auto_flag, value) if (isTRUE(auto_flag)) "auto" else as.numeric(value)

    # Dead time (minutes) that Theoretical Plates use for 'Dead Time Peak'
    # = idx: the fitted apex of that peak in the full peak list (the plates
    # are calculated on all detected peaks; excluded peaks are only left
    # out of the results, so an excluded dead-time peak still gives t0).
    .tplate_dead_time <- function(idx) {
      outs <- sync$peak_detection$outputs
      pe <- outs$results$Peak_Extents
      if (is.null(pe) || is.null(idx) || is.na(idx) || idx < 1 || idx > nrow(pe)) return(NA_real_)
      rt <- .fitted_rt(outs, .crit_w_of(input$auto_crit_width_tplate, input$tplate_crit_w))[idx]
      if (length(rt) == 1 && !is.na(rt)) rt else .get_original_peak_rt(idx)
    }

    # Badge style for the "t0 = X min" display next to the Dead Time Peak
    # input. Sized to the Bootstrap 3 .form-control height (34px) and the
    # text vertically centred, so that when bottom-aligned to the input
    # in its flex row the badge spans the SAME vertical band as the input
    # field (matching top and bottom edges) rather than sitting shorter
    # and appearing offset.
    .dead_time_badge_style <- "font-size: 13px; padding: 0 10px; white-space: nowrap; height: 34px; display: inline-flex; align-items: center; line-height: 1; box-sizing: border-box;"

    # Each badge shows the dead time exactly as its calculation will use it
    # (the accurate, fitted apex; 3 decimals as in the summary text).
    output$tplate_t0_peak_display <- renderUI({
      idx <- input$tplate_t0_peak_index
      if (is.null(idx) || is.na(idx) || idx < 1) return(NULL)
      rt <- .tplate_dead_time(idx)
      if (is.na(rt)) return(NULL)
      tags$span(
        class = "badge badge-success",
        style = .dead_time_badge_style,
        sprintf("t\u2080 = %.3f %s", rt, i18n_r()$t("min"))
      )
    })

    output$retf_t0_peak_display <- renderUI({
      idx <- input$retf_t0_peak_index
      if (is.null(idx) || is.na(idx) || idx < 1) return(NULL)
      rt <- .get_original_peak_rt(idx, .fitted_rt(sync$peak_detection$outputs, .crit_w_of(input$auto_crit_width_retf, input$retf_crit_w)))
      if (is.na(rt)) return(NULL)
      tags$span(
        class = "badge badge-success",
        style = .dead_time_badge_style,
        sprintf("t\u2080 = %.3f %s", rt, i18n_r()$t("min"))
      )
    })

    # (Resolution and separation factors take the dead time from the
    # retention-factor step, which always uses the automatic critical width.)
    output$res_ks_peak_display <- renderUI({
      idx <- input$res_ks_peak_index
      if (is.null(idx) || is.na(idx) || idx < 1) return(NULL)
      rt <- .get_original_peak_rt(idx, .fitted_rt(sync$peak_detection$outputs, "auto"))
      if (is.na(rt)) return(NULL)
      tags$span(
        class = "badge badge-success",
        style = .dead_time_badge_style,
        sprintf("t\u2080 = %.3f %s", rt, i18n_r()$t("min"))
      )
    })

    output$sepf_ks_peak_display <- renderUI({
      idx <- input$sepf_ks_peak_index
      if (is.null(idx) || is.na(idx) || idx < 1) return(NULL)
      rt <- .get_original_peak_rt(idx, .fitted_rt(sync$peak_detection$outputs, "auto"))
      if (is.na(rt)) return(NULL)
      tags$span(
        class = "badge badge-success",
        style = .dead_time_badge_style,
        sprintf("t\u2080 = %.3f %s", rt, i18n_r()$t("min"))
      )
    })

    # Prevent lazy-loading for dead time displays
    outputOptions(output, "tplate_t0_peak_display", suspendWhenHidden = FALSE)
    outputOptions(output, "retf_t0_peak_display", suspendWhenHidden = FALSE)
    outputOptions(output, "res_ks_peak_display", suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_ks_peak_display", suspendWhenHidden = FALSE)

    # Helper: vector of ALL peak IDs (1..N). Performance metrics
    # (Resolution, Separation Factor, Retention Factor) are valid for
    # ANY peak, not just baseline-resolved ones — unlike Peak Symmetry
    # which requires baseline resolution for TPA modelling. Peaks
    # eluting before the dead-time t0 are filtered out internally by
    # the underlying R functions (chrom_res, chrom_sepf, chrom_retf);
    # see the capture.output wrappers around those calls for the user
    # notification when filtering occurs.
    .all_peak_ids <- function() {
      outs <- sync$peak_detection$outputs
      if (is.null(outs) || is.null(outs$results$Peak_Extents)) return(integer(0))
      # Return actual peak IDs from the peak column, filtered to exclude excluded peaks
      pe <- outs$results$Peak_Extents
      excl <- sync$peak_detection$excluded_peaks
      ids <- pe$peak
      if (!is.null(excl) && length(excl) > 0) {
        ids <- ids[!ids %in% excl]
      }
      ids
    }

    # Auto-populate peaks fields with all peak IDs once peak detection
    # has completed. For single-list fields (retf), this is the full
    # list. For paired-list fields (res_peaks1/2 + sepf_peaks1/2),
    # this is sequential adjacent pairs: peaks1 = ids[1:(n-1)],
    # peaks2 = ids[2:n].
    # Only fires when the field is empty or contains the legacy "all"
    # sentinel — won't overwrite explicit user edits.
    observe({
      req(sync$peak_detection$outputs)
      # Also take reactive dependency on excluded_peaks so we update when peaks are excluded
      excl <- sync$peak_detection$excluded_peaks
      ids <- .all_peak_ids()
      if (length(ids) == 0) return()

      # Single-list field (Retention Factor).
      cur <- input$retf_peaks_manual
      if (is.null(cur) || !nzchar(cur) || identical(trimws(cur), "all")) {
        updateTextInput(session, "retf_peaks_manual",
                        value = paste(ids, collapse = ","))
      }

      # Paired-list fields. Sequential adjacent pairs of all peaks.
      if (length(ids) >= 2) {
        p1 <- paste(ids[-length(ids)], collapse = ",")
        p2 <- paste(ids[-1],           collapse = ",")
        for (id_pair in list(c("res_peaks1_manual", "res_peaks2_manual"),
                             c("pv_peaks1_manual", "pv_peaks2_manual"),
                             c("sepf_peaks1_manual", "sepf_peaks2_manual"))) {
          cur1 <- input[[id_pair[1]]]; cur2 <- input[[id_pair[2]]]
          stale1 <- is.null(cur1) || !nzchar(cur1) || identical(trimws(cur1), "all")
          stale2 <- is.null(cur2) || !nzchar(cur2) || identical(trimws(cur2), "all")
          if (stale1) updateTextInput(session, id_pair[1], value = p1)
          if (stale2) updateTextInput(session, id_pair[2], value = p2)
        }
      }
    })

    # Manual Peak Filtering changed (another set of excluded peaks): the
    # plate, resolution, retention and separation results were made for
    # other peaks, so they are cleared, and every peak list is rebuilt from
    # the current peak detection minus the excluded peaks (re-included peaks
    # come back). Res/sepf get sequential pairs of the available peaks.
    .last_excl_set <- integer(0)
    observeEvent(sync$peak_detection$excluded_peaks, {
      new_set <- sort(unique(as.integer(sync$peak_detection$excluded_peaks)))
      if (identical(new_set, .last_excl_set)) return()
      .last_excl_set <<- new_set
      if (lcqc_restoring()) return()  # an analysis being opened brings its own results
      # (the exclusions renumbered by Apply in the peak editor: the peak lists were carried over with them, see t8_pe_remap())
      pe_excl <- pe_renum$excl
      pe_renum$excl <- NULL
      if (!is.null(pe_excl) && identical(new_set, pe_excl)) return()
      clear_peak_metrics()
      req(sync$peak_detection$outputs)

      # Get available (non-excluded) peak IDs
      ids <- .all_peak_ids()
      updateTextInput(session, "retf_peaks_manual", value = paste(ids, collapse = ","))

      # Regenerate sequential pairs for paired-list fields
      # This maintains the proper pair relationship: peaks1[i] pairs with peaks2[i]
      p1 <- if (length(ids) >= 2) paste(ids[-length(ids)], collapse = ",") else ""
      p2 <- if (length(ids) >= 2) paste(ids[-1],           collapse = ",") else ""
      for (fid in c("res_peaks1_manual", "pv_peaks1_manual", "sepf_peaks1_manual")) updateTextInput(session, fid, value = p1)
      for (fid in c("res_peaks2_manual", "pv_peaks2_manual", "sepf_peaks2_manual")) updateTextInput(session, fid, value = p2)
    }, ignoreInit = FALSE, ignoreNULL = FALSE, priority = -1)

    # Run a function that may emit a "peaks removed due to eluting earlier
    # than t0" message to stdout. Capture the message, and if found,
    # surface as a Shiny notification. Returns the function's value.
    #
    # The underlying R functions (chrom_res, chrom_sepf, chrom_retf) use
    # cat() to print this notice — captured here so the user sees it in
    # the UI rather than only in the R console. Errors propagate normally.
    .with_t0_filter_notice <- function(fn) {
      out_lines <- character(0)
      val <- withCallingHandlers(
        {
          # (a local assignment: this block runs in this function's frame)
          cap <- utils::capture.output(res <- fn(), type = "output")
          out_lines <- c(out_lines, cap)
          res
        },
        # If the underlying function uses message() instead of cat(), also
        # capture that. Most use cat() but we want to be thorough.
        message = function(m) {
          out_lines <<- c(out_lines, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
      # (chrom_res / chrom_sepf count the peak pairs left out; the pair with the dead-time peak itself is not counted)
      pat <- "([0-9]+)\\s+peak\\s+pairs?\\s+were\\s+removed\\s+due\\s+to\\s+a\\s+peak\\s+eluting\\s+earlier\\s+than\\s+t0"
      hit <- grep(pat, out_lines, value = TRUE, ignore.case = TRUE)
      if (length(hit) > 0) {
        # Pull the integer count from the first match.
        m <- regmatches(hit[1], regexec(pat, hit[1], ignore.case = TRUE))[[1]]
        n_removed <- if (length(m) >= 2) suppressWarnings(as.integer(m[2])) else NA
        msg <- if (!is.na(n_removed)) {
          sprintf(i18n_r()$t("%d peak pair(s) were left out because a peak elutes before the dead time (t0)."),
                  n_removed)
        } else {
          i18n_r()$t("Some peaks were excluded because they elute before the dead time (t0).")
        }
        showNotification(msg, type = "warning", duration = 6)
      }
      val
    }

    # Restores the full list of peak IDs on demand.
    observeEvent(input$retf_peaks_all_btn, {
      req(sync$peak_detection$outputs)
      ids <- .all_peak_ids()
      if (length(ids) == 0) {
        showNotification(i18n_r()$t("No peaks available."),
                         type = "warning", duration = 4)
        return()
      }
      updateTextInput(session, "retf_peaks_manual",
                      value = paste(ids, collapse = ","))
      showNotification(
        sprintf(i18n_r()$t("Included %d peak(s)."), length(ids)),
        type = "message", duration = 3
      )
    })

      # observe({
      #   req(sync$peak_detection$outputs)
      #   for(i in c("retf_peaks_manual", "sepf_peaks1_manual", "sepf_peaks2_manual", "res_peaks1_manual", "res_peaks2_manual")) {
      #     which_metric <- if(grepl("sepf|res",i) & grepl("sepf",i)) "sepf" else "res"
      #     if(length(input[[paste(which_metric, "_t0_mode")]]) > 0) {
      #       evaluated_inds <- eval(parse(text = input[[i]]))
      #       mode_chk <- input[[paste(which_metric, "_t0_mode")]]=="peak"
      #       comp_ind <- if(mode_chk) input[[paste0(which_metric, "_ks_peak_index")]] else input[[paste0(which_metric, "_ks_manual")]]
      #       cur_inds <- if(mode_chk) evaluated_inds else peak_rts[evaluated_inds]
      #       incorrect_peak_chk <- which(cur_inds <= comp_ind)
      #       if(length(incorrect_peak_chk) > 0) {
      #         new_inds <- evaluated_inds[-incorrect_peak_chk]
      #         updateTextInput(session, i, value = paste0(min(new_inds), ":", max(new_inds)))
      #       }
      #     }
      #   }
      # })

    #SELECT INPUT CONTEXTUAL "ALL" OPTION REMOVER(S)
    #Theoretical Plate method ("all" stands for every width- and area-based method; the statistical moments (MOM, LCQC
    #1.5.0) are not part of it and may be chosen with it)
    observe({
      if(!any(input$tplate_method %in% "all") & length(input$tplate_method) >= 1) {
        observe({
          if("all" %in% input$tplate_method) updateSelectizeInput(session, "tplate_method", selected = c("all", intersect(input$tplate_method, "MOM")))
        })
      }
    })

    observe({
      if("all" %in% input$tplate_method & length(setdiff(input$tplate_method, "MOM")) == 1) {
        observe({
          if(length(setdiff(input$tplate_method, c("all", "MOM"))) > 0) updateSelectizeInput(session, "tplate_method",
                                                                          selected = input$tplate_method[!input$tplate_method %in% "all"])
        })
      }
    })

    #Impedance method
    observe({
      if(!any(input$tplate_imped_met %in% "all") & length(input$tplate_imped_met) >= 1) {
        observe({
          if("all" %in% input$tplate_imped_met) updateSelectizeInput(session, "tplate_imped_met", selected = "all")
        })
      }
    })

    observe({
      if("all" %in% input$tplate_imped_met & length(input$tplate_imped_met) == 1) {
        observe({
          if(length(input$tplate_imped_met) > 1) updateSelectizeInput(session, "tplate_imped_met",
                                                                   selected = input$tplate_imped_met[!input$tplate_imped_met %in% "all"])
        })
      }
    })

    #Resolution method
    observe({
      if(!any(input$res_method %in% "all") & length(input$res_method) >= 1) {
        observe({
          if("all" %in% input$res_method) updateSelectizeInput(session, "res_method", selected = "all")
        })
      }
    })

    observe({
      if("all" %in% input$res_method & length(input$res_method) == 1) {
        observe({
          if(length(input$res_method) > 1) updateSelectizeInput(session, "res_method",
                                                                      selected = input$res_method[!input$res_method %in% "all"])
        })
      }
    })

    #Additional metrics selection
    observe({
      if(!any(input$addmets_which_mets %in% "all") & length(input$addmets_which_mets) >= 1) {
        observe({
          if("all" %in% input$addmets_which_mets) updateSelectizeInput(session, "addmets_which_mets", selected = "all")
        })
      }
    })

    observe({
      if("all" %in% input$addmets_which_mets & length(input$addmets_which_mets) == 1) {
        observe({
          if(length(input$addmets_which_mets) > 1) updateSelectizeInput(session, "addmets_which_mets",
                                                                selected = input$addmets_which_mets[!input$addmets_which_mets %in% "all"])
        })
      }
    })

    #Contextual remover for viscosity
    observe({
      notechk <- FALSE
      if(!any(input$visc_which_solv %in% "h2o") & length(input$visc_which_solv) >= 1) {

          if("h2o" %in% input$visc_which_solv) {
            if(!(length(input$visc_which_solv) == 2 && (all(c("h2o","meoh") %in% input$visc_which_solv) || all(c("h2o","mecn") %in% input$visc_which_solv)))) {
              notechk <- TRUE
              updateSelectizeInput(session, "visc_which_solv", selected = "h2o")
              #renderText("❌ Water mixtures currently supported only for methanol and acetonitrile!")
            }
          }
          if(notechk) showNotification(i18n_r()$t("Only MeOH-H2O and MeCN-H2O aqueous mixtures are presently allowed!"), type = "warning", duration = 4)

      }
    })

    observe({
      notechk <- FALSE
      if("h2o" %in% input$visc_which_solv & length(input$visc_which_solv) >= 1) {

          if(length(input$visc_which_solv) > 1 & "h2o" %in% input$visc_which_solv) {
            if(!(length(input$visc_which_solv) == 2 && (all(c("h2o","meoh") %in% input$visc_which_solv) || all(c("h2o","mecn") %in% input$visc_which_solv)))) {
              notechk <- TRUE
              updateSelectizeInput(session, "visc_which_solv", selected = "h2o")
              #renderText("❌ Water mixtures currently supported only for methanol and acetonitrile!")
            }
          }
          if(notechk) showNotification(i18n_r()$t("Only MeOH-H2O and MeCN-H2O aqueous mixtures are presently allowed!"), type = "warning", duration = 4)

      }
    })

    #Begin main processing
    rv <- reactiveValues(
      tplate_calculated = FALSE,
      addmets_calculated = FALSE,
      # New per-metric completion flags introduced for the empty-state
      # gating (Task 4). Set to TRUE inside each metric's apply-click
      # path (NOT inside the render bodies — those get suspended by
      # the conditionalPanel and would deadlock the flag-flip).
      res_calculated = FALSE,
      pv_calculated = FALSE,
      retf_calculated = FALSE,
      sepf_calculated = FALSE,
      visc_calculated = FALSE
    )

    # ----------------------------------------------------------------
    # Empty-state gating: per-metric *_ready output flags feed the
    # conditionalPanels that switch each metric panel between its
    # empty-state placeholder and its real outputs (information +
    # results table). The flags reflect the rv$<metric>_calculated
    # boolean which is flipped in each metric's apply-click path
    # (see the eventReactives / observeEvents below).
    # ----------------------------------------------------------------
    output$tplate_ready  <- reactive({ isTRUE(rv$tplate_calculated)  })
    output$res_ready     <- reactive({ isTRUE(rv$res_calculated)     })
    output$pv_ready      <- reactive({ isTRUE(rv$pv_calculated)      })
    output$retf_ready    <- reactive({ isTRUE(rv$retf_calculated)    })
    output$sepf_ready    <- reactive({ isTRUE(rv$sepf_calculated)    })
    output$addmets_ready <- reactive({ isTRUE(rv$addmets_calculated) })
    output$visc_ready    <- reactive({ isTRUE(rv$visc_calculated)    })
    outputOptions(output, "tplate_ready",  suspendWhenHidden = FALSE)
    outputOptions(output, "res_ready",     suspendWhenHidden = FALSE)
    outputOptions(output, "pv_ready",      suspendWhenHidden = FALSE)
    outputOptions(output, "retf_ready",    suspendWhenHidden = FALSE)
    outputOptions(output, "sepf_ready",    suspendWhenHidden = FALSE)
    outputOptions(output, "addmets_ready", suspendWhenHidden = FALSE)
    outputOptions(output, "visc_ready",    suspendWhenHidden = FALSE)

    # Every NEW peak detection result (or none, e.g. after another file was
    # loaded): the plate, resolution, retention and separation results of
    # the earlier peaks no longer apply, and the peak lists are refilled
    # from the new peaks. Low priority: it runs after Peak Detection has
    # reset its excluded peaks for the new result. (Column-specific metrics
    # and viscosity do not depend on the peaks and are kept.)
    clear_peak_metrics <- function() {
      rv$tplate_calculated <- FALSE
      rv$res_calculated <- FALSE
      rv$pv_calculated <- FALSE
      rv$retf_calculated <- FALSE
      rv$sepf_calculated <- FALSE
      for (nm in c("tplate_outputs", "res_outputs", "pv_outputs", "retf_outputs", "sepf_outputs")) sync$metrics[[nm]] <- NULL
      # (the report flags is_<method> follow the results: see the flag observers below)
    }
    # After Apply in the peak editor of tab 4 (design/peak_editor_spec.md 5.5) the peaks are not detected again but renumbered
    # (session$userData$lcqc_pe_renumber: list(seq, map, excluded)). The results are cleared as after a detection, but instead of
    # refilling the peak lists, every peak-number field keeps its peaks under their new numbers: a pair with a peak that is gone (or
    # now excluded) is dropped, a single field whose peak is gone is cleared, with a notice naming it. High priority: the fields are
    # set before the inputs that depend on the peaks are drawn again. (Not reactive: pe_renum$seq = the last Apply carried over,
    # pe_renum$refill = FALSE to skip the refill below once, pe_renum$excl = the exclusions of that Apply, which the observer of the
    # excluded peaks then leaves alone once.)
    pe_renum <- new.env(parent = emptyenv())
    pe_renum$refill <- TRUE
    observeEvent(sync$peak_detection$outputs, {
      if (lcqc_restoring() || is.null(sync$peak_detection$outputs)) return()
      rn <- session$userData$lcqc_pe_renumber
      if (!is.list(rn) || is.null(rn$map) || identical(rn$seq, pe_renum$seq)) return()
      pe_renum$seq <- rn$seq
      pe_renum$refill <- FALSE
      pe_renum$excl <- sort(unique(as.integer(rn$excluded)))
      old_excl <- if (!is.null(rn$excluded_before)) as.integer(rn$excluded_before) else .last_excl_set
      t8_pe_remap(as.integer(rn$map), pe_renum$excl, old_excl)
    }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = 100)
    # (a peak list the app filled itself - every peak kept, or the neighbouring pairs of every peak kept, as after a
    # detection - is filled again from the peaks kept now, as the engine pairs them (lcqc_process(peak_edits =)): a merge
    # then pairs the merged peak with its new neighbour instead of dropping both of its pairs. Lists the user chose are
    # carried over as below.)
    t8_pe_chain <- function(ids) {
      if (length(ids) < 2) return(c("", ""))
      c(paste(ids[-length(ids)], collapse = ","), paste(ids[-1], collapse = ","))
    }
    t8_pe_txt <- function(x) if (is.null(x)) "" else gsub("\\s+", "", paste(x, collapse = ","))
    t8_pe_remap <- function(map, excl, old_excl = integer(0)) {
      tr <- function(x) as.character(i18n_r()$t(x))
      cleared <- character(0); dropped <- character(0)
      # (single peak numbers: the dead-time peaks of the four metrics)
      singles <- list(tplate_t0_peak_index = "Theoretical Plates", retf_t0_peak_index = "Retention Factors",
                      res_ks_peak_index = "Resolution", sepf_ks_peak_index = "Separation Factors")
      for (id in names(singles)) {
        v <- isolate(input[[id]])
        nv <- lcqc_pe_remap_one(v, map)
        if (is.null(nv)) next
        lab <- paste0(tr("Dead Time Peak"), " (", tr(singles[[id]]), ")")
        if (is.na(nv)) {
          updateNumericInput(session, id, value = NA)
          cleared <- c(cleared, sprintf(tr("Peak %s was deleted or merged by the manual peak edits, so the field %s was cleared: choose another peak."), v, lab))
        } else if (nv != v) updateNumericInput(session, id, value = nv)
      }
      # (the reference peak of the relative retention: the peak wanted, which the select shows when it is drawn again)
      ref <- isolate(retf_ref_wanted())
      nv <- lcqc_pe_remap_one(ref, map)
      if (!is.null(nv)) {
        if (is.na(nv)) {
          retf_ref_wanted("none")
          updateSelectInput(session, "retf_ref", selected = "none")
          cleared <- c(cleared, sprintf(tr("Peak %s was deleted or merged by the manual peak edits, so the field %s was cleared: choose another peak."),
                                        ref, tr("Reference Peak (Relative Retention)")))
        } else if (!identical(as.character(nv), ref)) {
          retf_ref_wanted(as.character(nv))
          updateSelectInput(session, "retf_ref", selected = as.character(nv))
        }
      }
      # (peak lists: the retention factors, and the pairs of resolution, peak-to-valley ratio and separation factor)
      old_kept <- setdiff(seq_along(map), old_excl)
      new_pk <- isolate(sync$peak_detection$outputs$results$Peak_Extents$peak)
      new_kept <- if (is.null(new_pk)) integer(0) else setdiff(as.integer(new_pk), excl)
      auto <- length(old_kept) >= 2 && length(new_kept) >= 2
      old_chain <- t8_pe_chain(old_kept)
      new_chain <- t8_pe_chain(new_kept)
      if (auto && identical(t8_pe_txt(isolate(input$retf_peaks_manual)), paste(old_kept, collapse = ","))) {
        updateTextInput(session, "retf_peaks_manual", value = paste(new_kept, collapse = ","))
      } else {
        r <- lcqc_pe_remap_list(isolate(input$retf_peaks_manual), map, excl)
        if (!is.null(r)) {
          updateTextInput(session, "retf_peaks_manual", value = r$text)
          if (length(r$gone)) dropped <- c(dropped, sprintf("%s (%s)", tr("Retention Factors"), paste(r$gone, collapse = ", ")))
        }
      }
      for (m in list(c("res", "Resolution"), c("pv", "Peak-to-Valley Ratio"), c("sepf", "Separation Factors"))) {
        ids2 <- paste0(m[1], c("_peaks1_manual", "_peaks2_manual"))
        if (auto && identical(t8_pe_txt(isolate(input[[ids2[1]]])), old_chain[1]) &&
            identical(t8_pe_txt(isolate(input[[ids2[2]]])), old_chain[2])) {
          updateTextInput(session, ids2[1], value = new_chain[1])
          updateTextInput(session, ids2[2], value = new_chain[2])
          next
        }
        pr <- lcqc_pe_remap_pairs(isolate(input[[ids2[1]]]), isolate(input[[ids2[2]]]), map, excl)
        if (!is.null(pr$a)) updateTextInput(session, ids2[1], value = pr$a$text)
        if (!is.null(pr$b)) updateTextInput(session, ids2[2], value = pr$b$text)
        g <- sort(unique(c(pr$a$gone, pr$b$gone)))
        if (length(g)) dropped <- c(dropped, sprintf("%s (%s)", tr(m[2]), paste(g, collapse = ", ")))
      }
      if (length(dropped)) cleared <- c(cleared, sprintf(tr("Peaks deleted or merged by the manual peak edits were taken out of the peak lists: %s."),
                                                       paste(dropped, collapse = "; ")))
      if (length(cleared)) showNotification(paste(cleared, collapse = " "), type = "warning", duration = 15)
      invisible(cleared)
    }
    observeEvent(sync$peak_detection$outputs, {
      if (lcqc_restoring()) return()  # an analysis being opened brings its own results
      clear_peak_metrics()
      # (after Apply in the peak editor the fields were carried over to the new peak numbers above: no refill)
      if (!isTRUE(pe_renum$refill)) { pe_renum$refill <- TRUE; return() }
      ids <- .all_peak_ids()
      updateTextInput(session, "retf_peaks_manual", value = paste(ids, collapse = ","))
      p1 <- if (length(ids) >= 2) paste(ids[-length(ids)], collapse = ",") else ""
      p2 <- if (length(ids) >= 2) paste(ids[-1], collapse = ",") else ""
      for (fid in c("res_peaks1_manual", "pv_peaks1_manual", "sepf_peaks1_manual")) updateTextInput(session, fid, value = p1)
      for (fid in c("res_peaks2_manual", "pv_peaks2_manual", "sepf_peaks2_manual")) updateTextInput(session, fid, value = p2)
    }, ignoreNULL = FALSE, ignoreInit = TRUE, priority = -1)

    # Results cleared elsewhere (e.g. when another file is loaded): hide them
    observeEvent(sync$metrics$tplate_outputs, {
      if (is.null(sync$metrics$tplate_outputs)) rv$tplate_calculated <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    observeEvent(sync$metrics$completed, {
      if (lcqc_restoring()) return()  # an analysis being opened brings its own results
      if (isFALSE(sync$metrics$completed) && isTRUE(rv$tplate_calculated)) {
        rv$tplate_calculated <- FALSE
        sync$metrics$tplate_outputs <- NULL
      }
    }, ignoreInit = TRUE)
    observeEvent(sync$metrics$res_outputs, {
      if (is.null(sync$metrics$res_outputs)) rv$res_calculated <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    observeEvent(sync$metrics$pv_outputs, {
      if (is.null(sync$metrics$pv_outputs)) rv$pv_calculated <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    observeEvent(sync$metrics$retf_outputs, {
      if (is.null(sync$metrics$retf_outputs)) rv$retf_calculated <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    observeEvent(sync$metrics$sepf_outputs, {
      if (is.null(sync$metrics$sepf_outputs)) rv$sepf_calculated <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    observeEvent(sync$metrics$addmets_outputs, {
      if (is.null(sync$metrics$addmets_outputs)) rv$addmets_calculated <- FALSE
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Tickler observers: force each metric's eventReactive to
    # actually execute on click. Without these, the only consumers
    # of e.g. res_results() are the gated information_text / results_table
    # renders, which become SUSPENDED-WHILE-HIDDEN by the
    # conditionalPanel — and a suspended consumer never reads the
    # eventReactive, so its body never runs, so rv$res_calculated
    # never flips, so the placeholder never hides. Chicken-and-egg.
    # Reading the result here (no-op assignment) keeps the
    # eventReactive active independently of render visibility.
    observe({ invisible(res_results())     })
    observe({ invisible(pv_results())      })
    observe({ invisible(retf_results())    })
    observe({ invisible(sepf_results())    })
    observe({ invisible(addmets_results()) })
    observe({ invisible(visc_res())        })
    # tplate uses observeEvent (not eventReactive) so the click body
    # always fires regardless of consumer state. No tickler needed.

    res_rst <- lcqc_event_restore("metrics.res", function() input$apply_resolution)
    res_results <- eventReactive(res_rst$event(), if (res_rst$hit()) res_rst$value() else run_safely(function() {
      req(sync$peak_detection$outputs)

      input_data <- sync$peak_detection$outputs
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- nrow(peak_data)

      # Prepare peaks1 input
      res_peaks1_val <- tryCatch(
        parse_peak_indices(input$res_peaks1_manual, max_peaks, keep_order = TRUE, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks 1 error:"), e$message), type = "error")
          req(FALSE)
        }
      )

      # Prepare peaks2 input
      res_peaks2_val <- tryCatch(
        parse_peak_indices(input$res_peaks2_manual, max_peaks, keep_order = TRUE, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks 2 error:"), e$message), type = "error")
          req(FALSE)
        }
      )

      # Validate equal lengths
      if (length(res_peaks1_val) != length(res_peaks2_val)) {
        showNotification(i18n_r()$t("Peaks 1 and Peaks 2 must have equal length!"), type = "error")
        req(FALSE)
      }

      # Prepare ks input
      res_ks_val <- if (input$res_t0_mode == "manual") {
        req(input$res_ks_manual)
        c(input$res_ks_manual, "manual")
      } else {
        req(input$res_ks_peak_index)
        c(input$res_ks_peak_index, "peak") # Format as c(1, "peak") for Peak mode
      }

      # Prepare crit_w input: the checkbox is now the single source of
      # truth for auto-mode (the textInput → range_badge_input change
      # means the input value is always numeric).
      res_crit_w_val <- if (isTRUE(input$auto_crit_width_res)) "auto" else as.numeric(input$res_crit_w)

      # Too few peaks: one plain message instead of the calculation's own
      if (!is.null(.too_few_peaks("res", res_peaks1_val, res_peaks2_val, input$res_t0_mode, res_ks_val[1]))) {
        rv$res_calculated <- FALSE
        sync$metrics$res_outputs <- NULL
        return(NULL)
      }

      # (an error reaches run_safely below, which shows it and clears the old results)
      withProgress(message = i18n_r()$t("Calculating Resolution"), value = 0, {
        incProgress(0.2, detail = i18n_r()$t("Preparing inputs"))
        incProgress(0.5, detail = i18n_r()$t("Performing calculation"))
        result <- .with_t0_filter_notice(function() .plain_peak_count_error("res", input$res_t0_mode, chrom_res(
          input = input_data,
          peaks1 = res_peaks1_val,
          peaks2 = res_peaks2_val,
          method = input$res_method,
          ks = res_ks_val,
          crit_w = res_crit_w_val,
          verbose_res = FALSE
        )))
        incProgress(0.8, detail = i18n_r()$t("Formatting results"))
        sync$metrics$res_outputs <- result
        # Flip the completion flag here so the conditionalPanel
        # gating output$res_information_text / output$res_results_table
        # can reveal them. Lives in the click path (eventReactive
        # body) so it fires when the user actually clicks Apply.
        if (!is.null(result)) rv$res_calculated <- TRUE
        result
      })
    }, "Error calculating resolution:", on_error = function() {
      rv$res_calculated <- FALSE
      sync$metrics$res_outputs <- NULL
    }))

    output$res_information_text <- renderUI({
      req(res_results())
      selected_res_names <- get_selected_names(input$res_method, res_choices())

      html_content <- translate_info(
        res_results()$information,
        i18n_r(),
        methods = list(resolution = selected_res_names)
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
          sprintf(i18n_r()$t("%d of %d peaks were excluded (Peak IDs: %s)."),
                  n_excl, n_total, paste(excl, collapse = ", "))
        )
      }

      HTML(paste0("<h4>", i18n_r()$t("Resolution Summary Information"), "</h4><hr>", html_content, excluded_statement))
    })

    #Output results table for Resolution
    #Create pretty column names
    res_prettynames <- reactive({
      c(i18n_r()$t("Peak ID 1"),
        i18n_r()$t("Peak ID 2"),
        i18n_r()$t("Peak Type 1"),
        i18n_r()$t("Peak Type 2"),
        i18n_r()$t("Ret. Time 1 (min)"),
        i18n_r()$t("Ret. Time 2 (min)"),
        i18n_r()$t("Full Width (FW)"),
        i18n_r()$t("USP Tangent Width (USP)"),
        i18n_r()$t("Half Width 1 (HW1)"),
        i18n_r()$t("Half Width 2 (HW2)"),
        i18n_r()$t("Fundamental Resolution (FRE)"))
    })


    output$res_results_table <- DT::renderDataTable({
      req(res_results())
      dt_data <- res_results()$results

      cols_to_round <- c("id1", "id2")
      cols_to_exclude <- c(cols_to_round, "type1", "type2")
      cols_all <- c("id1", "id2", "type1", "type2", "rt1", "rt2", "res_W0", "res_Wtan", "res_W50_1", "res_W50_2", "res_seprt")
      names(cols_all) <- res_prettynames()
      cols_present <- cols_all[which(cols_all %in% colnames(dt_data))]
      new_colnames <- names(cols_present)
      # Return the cleaned data frame for DT::renderDataTable
      dt <- DT::datatable(dt_data, extensions = "Buttons",
                          options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                         buttons = .dt_buttons("resolution")),
                          colnames = new_colnames, rownames = FALSE
                          ) %>%
      formatRound(columns = intersect(c("rt1", "rt2"), colnames(dt_data)), digits = 3) %>%
      formatSignif(columns = intersect(c("res_W0", "res_Wtan", "res_W50_1", "res_W50_2"), colnames(dt_data)), digits = 4) %>%
      formatRound(columns = intersect("res_seprt", colnames(dt_data)), digits = 2) %>%
      formatRound(columns = cols_to_round, digits = 0)
    })

    # Peak-to-valley ratio p/v = Hp / Hv (USP <621>, Ph. Eur. 2.2.46) of
    # pairs of peaks, chosen as for Resolution (no dead time is needed).
    pv_rst <- lcqc_event_restore("metrics.pv", function() input$apply_pv)
    pv_results <- eventReactive(pv_rst$event(), if (pv_rst$hit()) pv_rst$value() else run_safely(function() {
      req(sync$peak_detection$outputs)

      input_data <- sync$peak_detection$outputs
      max_peaks <- nrow(sync$peak_detection$outputs$results$Peak_Extents)

      pv_peaks1_val <- tryCatch(
        parse_peak_indices(input$pv_peaks1_manual, max_peaks, keep_order = TRUE, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks 1 error:"), e$message), type = "error")
          req(FALSE)
        }
      )
      pv_peaks2_val <- tryCatch(
        parse_peak_indices(input$pv_peaks2_manual, max_peaks, keep_order = TRUE, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks 2 error:"), e$message), type = "error")
          req(FALSE)
        }
      )
      if (length(pv_peaks1_val) != length(pv_peaks2_val)) {
        showNotification(i18n_r()$t("Peaks 1 and Peaks 2 must have equal length!"), type = "error")
        req(FALSE)
      }
      pv_crit_w_val <- if (isTRUE(input$auto_crit_width_pv)) "auto" else as.numeric(input$pv_crit_w)

      # (an error reaches run_safely below, which shows it and clears the old results)
      withProgress(message = i18n_r()$t("Calculating Peak-to-Valley Ratios"), value = 0, {
        incProgress(0.2, detail = i18n_r()$t("Preparing inputs"))
        incProgress(0.5, detail = i18n_r()$t("Performing calculation"))
        result <- NULL
        utils::capture.output(result <- chrom_pv(
          input = input_data,
          peaks1 = pv_peaks1_val,
          peaks2 = pv_peaks2_val,
          crit_w = pv_crit_w_val
        ))
        incProgress(0.8, detail = i18n_r()$t("Formatting results"))
        sync$metrics$pv_outputs <- result
        if (!is.null(result)) rv$pv_calculated <- TRUE
        result
      })
    }, "Error calculating peak-to-valley ratios:", on_error = function() {
      rv$pv_calculated <- FALSE
      sync$metrics$pv_outputs <- NULL
    }))

    output$pv_information_text <- renderUI({
      req(pv_results())
      html_content <- translate_info(pv_results()$information, i18n_r())

      # Add excluded peaks statement if any are excluded
      excl <- sync$peak_detection$excluded_peaks
      excluded_statement <- ""
      if (!is.null(excl) && length(excl) > 0) {
        pe <- sync$peak_detection$outputs$results$Peak_Extents
        n_total <- if (!is.null(pe)) nrow(pe) else 0
        excluded_statement <- sprintf(
          "<p style='color: #856404; background: #fff3cd; padding: 8px; border-radius: 4px; margin-top: 10px;'><strong>%s:</strong> %s</p>",
          i18n_r()$t("Manual Peak Filtering"),
          sprintf(i18n_r()$t("%d of %d peaks were excluded (Peak IDs: %s)."),
                  length(excl), n_total, paste(excl, collapse = ", "))
        )
      }

      HTML(paste0("<h4>", i18n_r()$t("Peak-to-Valley Ratio Summary Information"), "</h4><hr>", html_content, excluded_statement))
    })

    # Column headings of the peak-to-valley table, by result column
    pv_prettynames <- reactive({
      c(Compound1 = i18n_r()$t("Compound 1"),
        Compound2 = i18n_r()$t("Compound 2"),
        peak1 = i18n_r()$t("Peak ID 1"),
        peak2 = i18n_r()$t("Peak ID 2"),
        minor = i18n_r()$t("Minor Peak"),
        rt1 = i18n_r()$t("Ret. Time 1 (min)"),
        rt2 = i18n_r()$t("Ret. Time 2 (min)"),
        Hp = i18n_r()$t("Hp (minor peak height)"),
        Hv = i18n_r()$t("Hv (valley height)"),
        pv = i18n_r()$t("p/v"))
    })

    output$pv_results_table <- DT::renderDataTable({
      req(pv_results())
      dt_data <- pv_results()$results
      pn <- pv_prettynames()
      cn <- colnames(dt_data)
      new_colnames <- ifelse(cn %in% names(pn), pn[cn], cn)
      DT::datatable(dt_data, extensions = "Buttons",
                    options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                   buttons = .dt_buttons("peak-to-valley")),
                    colnames = unname(new_colnames), rownames = FALSE
                    ) %>%
        formatRound(columns = intersect(c("rt1", "rt2"), cn), digits = 3) %>%
        formatSignif(columns = intersect(c("Hp", "Hv"), cn), digits = 4) %>%
        formatRound(columns = intersect("pv", cn), digits = 2) %>%
        formatRound(columns = intersect(c("peak1", "peak2", "minor"), cn), digits = 0)
    })


    retf_rst <- lcqc_event_restore("metrics.retf", function() input$apply_retention_factor)
    retf_results <- eventReactive(retf_rst$event(), if (retf_rst$hit()) retf_rst$value() else run_safely(function() {
      req(sync$peak_detection$outputs)

      input_data <- sync$peak_detection$outputs
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- nrow(peak_data)

      # Prepare t0 input
      retf_t0_val <- if (input$retf_t0_mode == "manual") {
        req(input$retf_t0_manual)
        input$retf_t0_manual
      } else {
        req(input$retf_t0_peak_index)
        input$retf_t0_peak_index # Pass peak index directly for peak mode
      }


      # Prepare peaks input
      retf_peaks_val <- tryCatch(
        parse_peak_indices(input$retf_peaks_manual, max_peaks, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks error:"), e$message), type = "error")
          req(FALSE)
        }
      )

      # Prepare crit_w input
      retf_crit_w_val <- if (isTRUE(input$auto_crit_width_retf)) "auto" else as.numeric(input$retf_crit_w)

      # Reference peak of the relative retention (none: no relative retention)
      retf_ref_val <- suppressWarnings(as.integer(input$retf_ref))
      if (length(retf_ref_val) != 1 || is.na(retf_ref_val)) retf_ref_val <- NULL

      # Too few peaks: one plain message instead of the calculation's own
      if (!is.null(.too_few_peaks("retf", retf_peaks_val, NULL, input$retf_t0_mode, retf_t0_val))) {
        rv$retf_calculated <- FALSE
        sync$metrics$retf_outputs <- NULL
        return(NULL)
      }

      # (an error reaches run_safely below, which shows it and clears the old results)
      withProgress(message = i18n_r()$t("Calculating Retention Factors"), value = 0, {
        incProgress(0.2, detail = i18n_r()$t("Preparing inputs"))
        incProgress(0.5, detail = i18n_r()$t("Performing calculation"))
        result <- .with_t0_filter_notice(function() .plain_peak_count_error("retf", input$retf_t0_mode, chrom_retf(
          input = input_data,
          t0_mode = input$retf_t0_mode,
          t0 = retf_t0_val,
          peaks = retf_peaks_val,
          crit_w = retf_crit_w_val,
          ref = retf_ref_val
        )))
        incProgress(0.8, detail = i18n_r()$t("Formatting results"))
        sync$metrics$retf_outputs <- result
        if (!is.null(result)) rv$retf_calculated <- TRUE
        result
      })
    }, "Error calculating retention factors:", on_error = function() {
      rv$retf_calculated <- FALSE
      sync$metrics$retf_outputs <- NULL
    }))

    output$retf_information_text <- renderUI({
      req(retf_results())
      html_content <- translate_info(retf_results()$information, i18n_r())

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
          sprintf(i18n_r()$t("%d of %d peaks were excluded (Peak IDs: %s)."),
                  n_excl, n_total, paste(excl, collapse = ", "))
        )
      }

      HTML(paste0("<h4>", i18n_r()$t("Retention Factor Summary Information"), "</h4><hr>", html_content, excluded_statement))
    })

    #Output results table for Retention Factors
    #Create pretty column names
    retf_prettynames <- reactive({
      c(i18n_r()$t("Peak ID"),
        i18n_r()$t("Peak Type"),
        i18n_r()$t("Ret. Time (min)"),
        i18n_r()$t("Dead Time t0 (min)"),
        i18n_r()$t("Ret. Factor (k)"),
        i18n_r()$t("Rel. Retention (r)"),
        i18n_r()$t("Unadj. Rel. Retention (rG)"))
    })

    #Render table
    output$retf_results_table <- DT::renderDataTable({
      req(retf_results())
      dt_data <- retf_results()$results

      cols_to_round <- c("id")
      cols_to_exclude <- c(cols_to_round, "type")
      cols_all <- c("id", "type", "rt", "t0", "k", "r", "rG")
      names(cols_all) <- retf_prettynames()
      cols_present <- cols_all[which(cols_all %in% colnames(dt_data))]
      new_colnames <- names(cols_present)
      # Return the cleaned data frame for DT::renderDataTable
      dt <- DT::datatable(dt_data, extensions = "Buttons",
                          options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                         buttons = .dt_buttons("retention-factors")),
                          colnames = new_colnames, rownames = FALSE
                          ) %>%
        formatRound(columns = cols_present[!cols_present %in% cols_to_exclude], digits = 3) %>%
        formatRound(columns = cols_to_round, digits = 0)
    })


    sepf_rst <- lcqc_event_restore("metrics.sepf", function() input$apply_separation_factor)
    sepf_results <- eventReactive(sepf_rst$event(), if (sepf_rst$hit()) sepf_rst$value() else run_safely(function() {
      req(sync$peak_detection$outputs)

      input_data <- sync$peak_detection$outputs
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- nrow(peak_data)

      # Prepare peaks1 input
      sepf_peaks1_val <- tryCatch(
        parse_peak_indices(input$sepf_peaks1_manual, max_peaks, keep_order = TRUE, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks 1 error:"), e$message), type = "error")
          req(FALSE)
        }
      )

      # Prepare peaks2 input
      sepf_peaks2_val <- tryCatch(
        parse_peak_indices(input$sepf_peaks2_manual, max_peaks, keep_order = TRUE, tr = function(x) i18n_r()$t(x)),
        error = function(e) {
          showNotification(paste(i18n_r()$t("Peaks 2 error:"), e$message), type = "error")
          req(FALSE)
        }
      )

      # Validate equal lengths
      if (length(sepf_peaks1_val) != length(sepf_peaks2_val)) {
        showNotification(i18n_r()$t("Peaks 1 and Peaks 2 must have equal length!"), type = "error")
        req(FALSE)
      }

      # Prepare ks input
      sepf_ks_val <- if (input$sepf_t0_mode == "manual") {
        req(input$sepf_ks_manual)
        c(input$sepf_ks_manual, "manual")
      } else {
        req(input$sepf_ks_peak_index)
        c(input$sepf_ks_peak_index, "peak") # Format as c(1, peak_index) for Peak mode
      }

      # Prepare crit_w input
      sepf_crit_w_val <- if (isTRUE(input$auto_crit_width_sepf)) "auto" else as.numeric(input$sepf_crit_w)

      # Too few peaks: one plain message instead of the calculation's own
      if (!is.null(.too_few_peaks("sepf", sepf_peaks1_val, sepf_peaks2_val, input$sepf_t0_mode, sepf_ks_val[1]))) {
        rv$sepf_calculated <- FALSE
        sync$metrics$sepf_outputs <- NULL
        return(NULL)
      }

      # (an error reaches run_safely below, which shows it and clears the old results)
      withProgress(message = i18n_r()$t("Calculating Separation Factors"), value = 0, {
        incProgress(0.2, detail = i18n_r()$t("Preparing inputs"))
        incProgress(0.5, detail = i18n_r()$t("Performing calculation"))
        result <- .with_t0_filter_notice(function() .plain_peak_count_error("sepf", input$sepf_t0_mode, chrom_sepf(
          input = input_data,
          peaks1 = sepf_peaks1_val,
          peaks2 = sepf_peaks2_val,
          ks = sepf_ks_val,
          crit_w = sepf_crit_w_val
        )))
        incProgress(0.8, detail = i18n_r()$t("Formatting results"))
        sync$metrics$sepf_outputs <- result
        if (!is.null(result)) rv$sepf_calculated <- TRUE
        result
      })
    }, "Error calculating separation factors:", on_error = function() {
      rv$sepf_calculated <- FALSE
      sync$metrics$sepf_outputs <- NULL
    }))

    output$sepf_information_text <- renderUI({
      req(sepf_results())
      html_content <- translate_info(sepf_results()$information, i18n_r())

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
          sprintf(i18n_r()$t("%d of %d peaks were excluded (Peak IDs: %s)."),
                  n_excl, n_total, paste(excl, collapse = ", "))
        )
      }

      HTML(paste0("<h4>", i18n_r()$t("Separation Factor Summary Information"), "</h4><hr>", html_content, excluded_statement))
    })

    #Output results table for Separation Factors
    #Create pretty column names
    sepf_prettynames <- reactive({
      c(i18n_r()$t("Peak ID 1"),
        i18n_r()$t("Peak ID 2"),
        i18n_r()$t("Peak Type 1"),
        i18n_r()$t("Peak Type 2"),
        i18n_r()$t("Ret. Factor k (Peak 1)"),
        i18n_r()$t("Ret. Factor k (Peak 2)"),
        i18n_r()$t("Separation Factor"))
    })


    output$sepf_results_table <- DT::renderDataTable({
      req(sepf_results())
      dt_data <- sepf_results()$results

      cols_to_round <- c("id1", "id2")
      cols_to_exclude <- c(cols_to_round, "type1", "type2")
      cols_all <- c("id1", "id2", "type1", "type2", "k1", "k2", "sep_factor")
      names(cols_all) <- sepf_prettynames()
      cols_present <- cols_all[which(cols_all %in% colnames(dt_data))]
      new_colnames <- names(cols_present)
      # Return the cleaned data frame for DT::renderDataTable
      dt <- DT::datatable(dt_data, extensions = "Buttons",
                          options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                         buttons = .dt_buttons("separation-factors")),
                          colnames = new_colnames, rownames = FALSE
                          ) %>%
        formatRound(columns = cols_present[!cols_present %in% cols_to_exclude], digits = 2) %>%
        formatRound(columns = cols_to_round, digits = 0)
    })


    # Theoretical Plates 'Calculate'. An error never ends the session: it is
    # shown as a notification and the panel is left without results.
    # A Calculate that cannot run (a message says why) or fails leaves no
    # results of earlier settings behind.
    clear_tplate <- function() {
      tplate_shown(NULL)
      rv$tplate_calculated <- FALSE
      sync$metrics$tplate_outputs <- NULL
    }
    observeEvent(input$apply_tplate, {
      done <- run_safely(apply_tplate_now, "Error calculating theoretical plates:", on_error = clear_tplate)
      if (is.null(done)) clear_tplate()
    })

    # A new integration (e.g. another method), or none: plate numbers made
    # from the peak areas of the earlier one (Area-Height) no longer apply.
    observeEvent(sync$integration$outputs, {
      if (lcqc_restoring()) return()  # an analysis being opened brings its own results
      if ("N_AH" %in% colnames(sync$metrics$tplate_outputs$results)) clear_tplate()
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    apply_tplate_now <- function() {
      if (is.null(sync$peak_detection$outputs)) {
        showNotification(i18n_r()$t("No peak detection data available. Please perform peak detection first."), type = "warning")
        return(NULL)
      }
      if (is.null(sync$integration$outputs)) {
        showNotification(i18n_r()$t("No integration data available. Please perform integration first."), type = "warning")
        return(NULL)
      }

      current_peak_data <- sync$peak_detection$outputs
      current_peak_areas <- sync$integration$outputs

      # The plates are calculated on ALL detected peaks, so that every kept
      # peak keeps the boundaries and baseline of the full peak detection (an
      # excluded neighbour must not change its widths), and the manually
      # excluded peaks are then left out of the results ('which_peaks').
      pe_all <- current_peak_data$results$Peak_Extents
      excl <- sync$peak_detection$excluded_peaks
      kept_pos <- which(!pe_all$peak %in% excl)
      if (length(kept_pos) == 0) {
        showNotification(i18n_r()$t("No peak detection data available. Please perform peak detection first."), type = "warning")
        return(NULL)
      }
      which_peaks_arg <- if (length(kept_pos) < nrow(pe_all)) kept_pos else "all"

      # Prepare pa argument, required if 'AH' method is selected: the areas of
      # the Integration tab, by peak ID (NA for the excluded peaks)
      pa_arg <- ph_arg <- prt_arg <- NA
      if ("AH" %in% input$tplate_method || "all" %in% input$tplate_method) {
        # The integration must cover the same peaks, by peak ID (e.g. not made
        # before other peaks were excluded or included again)
        ids_now <- pe_all$peak[kept_pos]
        if (length(current_peak_areas$integ_res$pa) != length(ids_now) ||
            !identical(as.integer(current_peak_areas$integ_res$peak), as.integer(ids_now))) {
          showNotification(i18n_r()$t("The peak areas from the Integration tab no longer match the peaks. Please apply the integration again."),
                           type = "warning", duration = 8)
          return(NULL)
        }
        pa_arg <- rep(NA_real_, nrow(pe_all))
        pa_arg[kept_pos] <- current_peak_areas$integ_res$pa
        # (with their heights and retention times, which for a skimmed child peak are measured above its skim, like its area)
        ph_arg <- prt_arg <- rep(NA_real_, nrow(pe_all))
        if (!is.null(current_peak_areas$integ_res$pk_ht)) ph_arg[kept_pos] <- current_peak_areas$integ_res$pk_ht
        if (!is.null(current_peak_areas$integ_res$acc_apex_rt)) prt_arg[kept_pos] <- current_peak_areas$integ_res$acc_apex_rt
      }


      # Prepare t0 argument
      # Dead Time Peak Index refers to ALL detected peaks; it is passed to chrom_tplate in
      # 'peak' mode, so that t0 and the retention times of the peaks come from the same
      # (fitted) apex: the dead-time peak can never 'elute before t0' itself. An excluded
      # dead-time peak still gives t0 (only its row is left out of the results).
      t0_arg <- NA
      t0_mode_arg <- input$tplate_t0_mode
      dead_peak_id <- NULL
      if (input$tplate_t0_mode == "manual") {
        t0_arg <- input$tplate_t0_manual
      } else { # t0_mode == "peak"
        t0_peak_index <- input$tplate_t0_peak_index
        if (is.null(t0_peak_index) || is.na(t0_peak_index) || t0_peak_index > nrow(pe_all) || t0_peak_index < 1) {
          showNotification(i18n_r()$t("Invalid dead time peak index for Theoretical Plates."), type = "error")
          return(NULL)
        }
        dead_peak_id <- pe_all$peak[t0_peak_index]
        t0_arg <- t0_peak_index
      }


      # Check for required inputs for impedance calculation if 'indiv' or 'univ' is selected
      # (explicit checks, so that a blank field gives its message instead of a silent stop)
      imped_met_selected <- input$tplate_imped_met
      calculate_impedance <- "all" %in% imped_met_selected || "indiv" %in% imped_met_selected || "univ" %in% imped_met_selected

      if (calculate_impedance) {
        if (.is_missing_num(input$tplate_deltap) || .is_missing_num(input$tplate_visc)) {
          showNotification(i18n_r()$t("Back pressure and mobile phase viscosity are required for Separation Impedance calculation."), type = "warning")
          return(NULL)
        }
        if (input$tplate_t0_mode == "manual") {
          if (.is_missing_num(input$tplate_t0_manual)) {
            showNotification(i18n_r()$t("Dead time (t0) is required for Separation Impedance calculation when in manual mode."), type = "warning")
            return(NULL)
          }
        } else { # t0_mode == "peak"
          if (.is_missing_num(input$tplate_t0_peak_index)) {
            showNotification(i18n_r()$t("Dead time (t0) peak index is required for Separation Impedance calculation when in peak mode."), type = "warning")
            return(NULL)
          }
        }
      }


      # Check for required inputs for HETP and h calculation if len or dp are provided
      calculate_h_h <- !.is_missing_num(input$tplate_len) || !.is_missing_num(input$tplate_dp)
      if (calculate_h_h) {
        if (.is_missing_num(input$tplate_len)) {
          showNotification(i18n_r()$t("Column length is required for HETP and h calculation."), type = "warning")
          return(NULL)
        }
        if (.is_missing_num(input$tplate_dp)) {
          showNotification(i18n_r()$t("Particle diameter is required for the reduced plate height (h) calculation."), type = "warning")
          return(NULL)
        }
      }


      # The instrument correction needs the flow rate (Additional Performance Metrics); the engine gives the same arguments
      # (.lcqc_args_tplate)
      ec_var_arg <- if (.is_missing_num(input$tplate_ec_var)) NA else input$tplate_ec_var
      flow_arg <- if (.is_missing_num(input$addmets_flow) || !isTRUE(input$addmets_flow > 0)) NA else input$addmets_flow
      if (!is.na(ec_var_arg) && is.na(flow_arg)) {
        showNotification(i18n_r()$t("The extra-column correction needs the flow rate: enter it under Additional Performance Metrics."), type = "warning")
        return(NULL)
      }
      ec_vol_arg <- if (is.na(ec_var_arg) || .is_missing_num(input$tplate_ec_vol)) NA else input$tplate_ec_vol

      tp_args <- list(
        input = current_peak_data,
        method = input$tplate_method,
        pa = pa_arg,
        ph = ph_arg,
        prt = prt_arg,
        len = if (.is_missing_num(input$tplate_len)) NA else input$tplate_len,
        dp = if (.is_missing_num(input$tplate_dp)) NA else input$tplate_dp,
        show_widths = input$tplate_show_widths,
        crit_w = if (isTRUE(input$auto_crit_width_tplate)) "auto" else as.numeric(input$tplate_crit_w),
        which_peaks = which_peaks_arg, # (the peaks that are not excluded)
        deltap = if (.is_missing_num(input$tplate_deltap)) NA else input$tplate_deltap,
        visc = if (.is_missing_num(input$tplate_visc)) NA else input$tplate_visc,
        t0 = t0_arg,
        t0_mode = t0_mode_arg,
        imped_met = input$tplate_imped_met)
      # (the instrument correction and the gradient time only when they are set)
      if (!is.na(ec_var_arg)) tp_args <- c(tp_args, list(ec_vol = ec_vol_arg, ec_var = ec_var_arg, flow = flow_arg))
      if (!.is_missing_num(input$tplate_tg)) tp_args$tg <- input$tplate_tg
      tplate_results <- withCallingHandlers(do.call(chrom_tplate, tp_args), error = function(e) {
        # A peak that elutes before the dead time: a plain message instead of the function's own
        if (identical(conditionMessage(e), "At least one of the peaks elutes before t0!")) {
          stop(structure(class = c("lcqc_detect_error", "error", "condition"), list(
            message = "At least one peak elutes before the dead time (t0). Choose a dead time before all peaks, or exclude the earlier peaks with Manual Peak Filtering in the Peak Detection tab.",
            call = NULL)))
        }
      })

      # The information names the dead-time peak by its position in the list given
      # to chrom_tplate; name it by its peak ID as in the rest of the app.
      if (!is.null(dead_peak_id) && identical(t0_mode_arg, "peak") && !is.null(tplate_results$information)) {
        tplate_results$information <- sub("retention time of peak [0-9.]+ \\(", paste0("retention time of peak ", dead_peak_id, " ("),
                                          tplate_results$information)
      }
      if (!is.null(tplate_results$results)) rownames(tplate_results$results) <- NULL

      # Flip the completion flag here, in the click path. Previously
      # this lived inside output$tplate_information_text's renderUI —
      # but once we gate that output behind a conditionalPanel for
      # the empty-state placeholder, the render is suspended-while-
      # hidden and the flag never flips. Chicken-and-egg deadlock.
      if (!is.null(tplate_results)) {
        rv$tplate_calculated <- TRUE
        sync$metrics$tplate_outputs <- tplate_results
      }

      # (the methods of this calculation, not those selected in the box later)
      used_tplate_methods <- input$tplate_method
      tplate_shown(list(results = tplate_results, methods = used_tplate_methods))
      render_tplate_outputs(tplate_results, used_tplate_methods)
      TRUE # (calculated; NULL above means 'could not calculate')
    }

    # The outputs of a plate calculation: its results and the methods it used.
    # Kept by a saved analysis, whose opening draws them again
    # (utils/session_state.R).
    tplate_shown <- reactiveVal(NULL)
    lcqc_state_register("metrics.tplate_shown",
      get = function() isolate(tplate_shown()),
      set = function(v) {
        tplate_shown(v)
        if (!is.null(v)) render_tplate_outputs(v$results, v$methods)
      })
    render_tplate_outputs <- function(tplate_results, used_tplate_methods) {
      output$tplate_information_text <- renderUI({
        req(tplate_results)

        selected_tplate_names <- get_selected_names(used_tplate_methods, tplate_choices())

        html_content <- translate_info(
          tplate_results$information,
          i18n_r(),
          methods = list(tplate = selected_tplate_names)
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
            sprintf(i18n_r()$t("%d of %d peaks were excluded (Peak IDs: %s). They are left out of the results; the other peaks keep the boundaries found with all peaks."),
                    n_excl, n_total, paste(excl, collapse = ", "))
          )
        }

        HTML(paste0("<h4>", i18n_r()$t("Theoretical Plates Summary Information"), "</h4><hr>", html_content, excluded_statement))
      })

      #Output results table for Theoretical Plates
      #Create pretty column names
      tplate_prettynames <- reactive({
        c(i18n_r()$t("Group ID"),
          i18n_r()$t("Peak ID"),
          i18n_r()$t("W (4.4%)"),
          i18n_r()$t("W (10%)"),
          i18n_r()$t("W (13%)"),
          i18n_r()$t("W (50%)"),
          i18n_r()$t("W (60%)"),
          i18n_r()$t("W (tangent)"),
          i18n_r()$t("A (4.4%)"),
          i18n_r()$t("B (4.4%)"),
          i18n_r()$t("A (10%)"),
          i18n_r()$t("B (10%)"),
          i18n_r()$t("A (13%)"),
          i18n_r()$t("B (13%)"),
          i18n_r()$t("A (50%)"),
          i18n_r()$t("B (50%)"),
          i18n_r()$t("A (60%)"),
          i18n_r()$t("B (60%)"),
          i18n_r()$t("N (USP)"),
          i18n_r()$t("N (tangent)"),
          i18n_r()$t("N (FW)"),
          i18n_r()$t("N (S5)"),
          i18n_r()$t("N (EP)"),
          i18n_r()$t("N (Inf.)"),
          i18n_r()$t("N (AH)"),
          i18n_r()$t("N (EMG)"),
          i18n_r()$t("N (MOM)"),
          i18n_r()$t("HETP (USP)"),
          i18n_r()$t("HETP (tangent)"),
          i18n_r()$t("HETP (FW)"),
          i18n_r()$t("HETP (S5)"),
          i18n_r()$t("HETP (EP)"),
          i18n_r()$t("HETP (Inf.)"),
          i18n_r()$t("HETP (AH)"),
          i18n_r()$t("HETP (EMG)"),
          i18n_r()$t("HETP (MOM)"),
          i18n_r()$t("h (USP)"),
          i18n_r()$t("h (tangent)"),
          i18n_r()$t("h (FW)"),
          i18n_r()$t("h (S5)"),
          i18n_r()$t("h (EP)"),
          i18n_r()$t("h (Inf.)"),
          i18n_r()$t("h (AH)"),
          i18n_r()$t("h (EMG)"),
          i18n_r()$t("h (MOM)"),
          i18n_r()$t("E (USP)"),
          i18n_r()$t("E (tangent)"),
          i18n_r()$t("E (FW)"),
          i18n_r()$t("E (S5)"),
          i18n_r()$t("E (EP)"),
          i18n_r()$t("E (Inf.)"),
          i18n_r()$t("E (AH)"),
          i18n_r()$t("E (EMG)"),
          i18n_r()$t("E (MOM)"),
          i18n_r()$t("E (Universal)"),
          i18n_r()$t("Nc (USP)"),
          i18n_r()$t("Nc (tangent)"),
          i18n_r()$t("Nc (FW)"),
          i18n_r()$t("Nc (S5)"),
          i18n_r()$t("Nc (EP)"),
          i18n_r()$t("Nc (Inf.)"),
          i18n_r()$t("Nc (AH)"),
          i18n_r()$t("Nc (EMG)"),
          i18n_r()$t("Nc (MOM)"))
      })

      output$tplate_results_table <- renderDataTable({
        dt_data <- tplate_results$results

        # Shown rounded by column type (the buttons export the full values):
        # widths (min) to 4 significant digits, HETP (mm, often below 0.01)
        # and h to 3 significant digits, plate numbers, impedances E (in the
        # thousands) and IDs as whole numbers
        cn <- colnames(dt_data)
        cols_width <- grep("^[WAB][0-9]+$|^Wtan$", cn, value = TRUE)
        cols_hetp <- grep("^(HETP|h)_", cn, value = TRUE)
        cols_imped <- grep("^E(_|$)", cn, value = TRUE)
        cols_whole <- grep("^Nc?_|^group$|^peak$", cn, value = TRUE)
        cols_all <- c("group", "peak", "W044", "W10", "W13", "W50", "W60", "Wtan", "A044", "B044", "A10", "B10", "A13", "B13", "A50", "B50", "A60", "B60",
                      "N_USP", "N_TAN", "N_FW", "N_S5", "N_EP", "N_inf", "N_AH", "N_EMG", "N_MOM",
                      "HETP_USP", "HETP_TAN", "HETP_FW", "HETP_S5", "HETP_EP", "HETP_inf", "HETP_AH", "HETP_EMG", "HETP_MOM",
                      "h_USP", "h_TAN", "h_FW", "h_S5", "h_EP", "h_inf", "h_AH", "h_EMG", "h_MOM",
                      "E_USP", "E_TAN", "E_FW", "E_S5", "E_EP", "E_inf", "E_AH", "E_EMG", "E_MOM", "E",
                      "Nc_USP", "Nc_TAN", "Nc_FW", "Nc_S5", "Nc_EP", "Nc_inf", "Nc_AH", "Nc_EMG", "Nc_MOM")
        names(cols_all) <- tplate_prettynames()
        cols_present <- cols_all[which(cols_all %in% colnames(dt_data))]
        # (chrom_tplate gives HETP_<method>, h_<method> per method in the order
        # chosen: the columns are put in the order of the headers, so each
        # header sits over its own values, on screen and in Copy/CSV/Excel;
        # any other column, e.g. Compound, comes first under its own name)
        cols_extra <- setdiff(cn, cols_all)
        dt_data <- dt_data[, c(cols_extra, cols_present), drop = FALSE]
        new_colnames <- c(cols_extra, names(cols_present))

        # DT::datatable'ı oluştur ve formatla
        DT::datatable(dt_data, extensions = "Buttons",
                      options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                     buttons = .dt_buttons("theoretical-plates")),
                      colnames = new_colnames, rownames = FALSE
                      ) %>%
          formatSignif(columns = cols_width, digits = 4) %>%
          formatSignif(columns = cols_hetp, digits = 3) %>%
          formatRound(columns = c(cols_whole, cols_imped), digits = 0)
      })
      invisible(NULL)
    }

    addmets_rst <- lcqc_event_restore("metrics.addmets", function() input$apply_addmets)
    addmets_results <- eventReactive(addmets_rst$event(), if (addmets_rst$hit()) addmets_rst$value() else run_safely(function() {
      req(sync$peak_detection$outputs)

      input_data <- sync$peak_detection$outputs

      # Validate required inputs based on selected metrics
      selected_metrics <- input$addmets_which_mets

      # Check for inputs required by any selected metric (excluding 'all')
      calculate_any <- "all" %in% selected_metrics || any(selected_metrics %in% c("linvel", "porosity", "flowres", "pabil", "spabil"))

      # (a missing value gives its message; the earlier results are cleared)
      if (calculate_any) {
        if (.is_missing_num(input$addmets_t0) || .is_missing_num(input$addmets_len)) {
          showNotification(i18n_r()$t("Dead time and Column length are required."), type = "warning")
          rv$addmets_calculated <- FALSE
          sync$metrics$addmets_outputs <- NULL
          return(NULL)
        }

        if ("porosity" %in% selected_metrics || "flowres" %in% selected_metrics || "pabil" %in% selected_metrics || "spabil" %in% selected_metrics || "all" %in% selected_metrics) {
          if (any(vapply(list(input$addmets_flow, input$addmets_id, input$addmets_deltap, input$addmets_visc, input$addmets_dp), .is_missing_num, logical(1)))) {
            showNotification(i18n_r()$t("Flow rate, Column Internal Diameter, Back Pressure, Mobile Phase Viscosity, and Particle Size are required for the selected metrics."), type = "warning")
            rv$addmets_calculated <- FALSE
            sync$metrics$addmets_outputs <- NULL
            return(NULL)
          }
        }
      }


      # (an error reaches run_safely below, which shows it and clears the old results)
      withProgress(message = i18n_r()$t("Calculating Additional Metrics"), value = 0, {
        incProgress(0.2, detail = i18n_r()$t("Preparing inputs"))
        incProgress(0.5, detail = i18n_r()$t("Performing calculation"))
        result <- chrom_addmets(
          which_mets = selected_metrics,
          t0 = input$addmets_t0,
          len = input$addmets_len,
          flow = input$addmets_flow,
          id = input$addmets_id,
          deltap = input$addmets_deltap,
          visc = input$addmets_visc,
          dp = input$addmets_dp
        )
        incProgress(0.8, detail = i18n_r()$t("Formatting results"))
        addmets_used(selected_metrics)
        rv$addmets_calculated <- TRUE
        sync$metrics$addmets_outputs <- result

        result
      })
    }, "Error calculating additional metrics:", on_error = function() {
      rv$addmets_calculated <- FALSE
      sync$metrics$addmets_outputs <- NULL
    }))

    output$addmets_information_text <- renderUI({
      req(addmets_results())
      selected_addmet_names <- get_selected_names(input$addmets_which_mets, addmet_choices())

      html_content <- translate_info(
        addmets_results()$information,
        i18n_r(),
        methods = list(addmets = selected_addmet_names)
      )

      HTML(paste0("<h4>", i18n_r()$t("Additional Metrics Summary Information"), "</h4><hr>", html_content))
    })

    #Output results table for Additional Metrics
    add_prettynames <- reactive({
      c(i18n_r()$t("Metric"),
        i18n_r()$t("Value"),
        i18n_r()$t("Units"))
    })

    add_values_to_change <- reactive({
      c("Linear Velocity" = i18n_r()$t("Linear Velocity"),
        "Packing Porosity" = i18n_r()$t("Packing Porosity"),
        "Flow Resistance" = i18n_r()$t("Flow Resistance"),
        "Permeability" = i18n_r()$t("Permeability"),
        "Specific Permeability" = i18n_r()$t("Specific Permeability"),
        "mmsec^-1" = i18n_r()$t("mm sec<sup>-1</sup>"),
        "mm^2s^-1bar^-1" = i18n_r()$t("mm<sup>2</sup> sec<sup>-1</sup> bar<sup>-1</sup>"),
        "mm^2" = i18n_r()$t("mm<sup>2</sup>"),
        "dimensionless" = i18n_r()$t("dimensionless")
        )
    })

    output$addmets_results_table <- DT::renderDataTable({
      req(addmets_results())
      dt_data <- addmets_results()$results
      # (the values stay numbers: shown to 4 significant digits, e.g. a specific
      # permeability of 1.340e-8 mm2, and exported in full)
      vals <- if ("value" %in% names(dt_data)) as.numeric(dt_data$"value") else NULL
      new_vals <- add_values_to_change()
      # (lcqc::: since my_mapvalues is an internal helper of the package; each
      # column holds only some of the labels, so no message about the others)
      dt_data <- as.data.frame(apply(dt_data, 2, lcqc:::my_mapvalues, names(new_vals), new_vals, warn_missing = FALSE))
      if (!is.null(vals)) dt_data$"value" <- vals
      dt <- DT::datatable(dt_data, extensions = "Buttons",
                    options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                   buttons = .dt_buttons("column-metrics")),
                    colnames = add_prettynames(), rownames = FALSE, escape = FALSE
                    )
      if (!is.null(vals)) dt <- formatSignif(dt, columns = "value", digits = 4)
      dt
    })

    # DYNAMIC VISCOSITY
    ## Dynamically create fraction inputs using range_badge_input so
    ## each one gets an inline 0..1 badge. Per Task 30 each fraction
    ## must be > 0 and ≤ 1; the badge enforces ≤ 1, and the aggregate
    ## visc_fractions_all_positive() reactive below enforces > 0.
    output$viscfrac_inputs <- renderUI({
      req(input$visc_which_solv)
      solvs <- visc_choices()
      solvnames <- names(solvs)
      n <- length(input$visc_which_solv)
      # Round the initial value to 3 d.p. so the number rendered in
      # the input field is clean (e.g. "0.333" rather than R's full
      # double-precision representation "0.333333333333333"). The 3
      # d.p. precision is enough for the downstream calculations and
      # matches the user's expectation. The total sum check tolerates
      # the small deviation introduced (1/3 × 3 = 0.999 ≠ 1.000) — see
      # visc_total_tolerance() for the 3+-component case.
      init_val <- round(1 / n, 5)
      lapply(seq_len(n), function(i) {
        range_badge_input(
          ns,
          input_id = paste0("frac_", i),
          label_text = paste0(i18n_r()$t("Fraction"), " (",
                              solvnames[solvs %in% input$visc_which_solv[i]], ")"),
          value = init_val,
          min_val = 0, max_val = 1, step = 0.01,
          tooltip = i18n_r()$t("Fraction — proportion of this component in the mobile phase. Must be greater than 0 and ≤ 1. All fractions across components must sum to 1 (small rounding tolerated for 3+ components).")
        )
      })
    })

    # Register range checks for each fraction input as the input set
    # changes. The set of frac_<i> IDs is dynamic, so we track which
    # IDs have already been registered (in a reactiveVal) to avoid
    # double-registration. Validity reactives are stored in a list
    # so the aggregate validity reactive can iterate over them.
    visc_frac_validity <- reactiveValues()
    visc_registered_fracs <- reactiveVal(integer(0))
    observe({
      req(input$visc_which_solv)
      n <- length(input$visc_which_solv)
      already <- visc_registered_fracs()
      need <- setdiff(seq_len(n), already)
      for (i in need) {
        local({
          idx <- i
          fid <- paste0("frac_", idx)
          visc_frac_validity[[fid]] <- register_range_check(
            input, output, session,
            input_id = fid,
            min_val = 0, max_val = 1,
            i18n_r = i18n_r,
            label_text = function() i18n_r()$t("Fraction")
          )
        })
      }
      if (length(need) > 0) visc_registered_fracs(union(already, need))
    })

    # Live sum of the currently-active fraction inputs.
    visc_total_sum <- reactive({
      solvs <- input$visc_which_solv
      if (is.null(solvs) || length(solvs) == 0) return(NA_real_)
      n <- length(solvs)
      vals <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("frac_", i)]]
        if (is.null(v) || !is.finite(suppressWarnings(as.numeric(v)))) NA_real_ else as.numeric(v)
      }, numeric(1))
      if (any(is.na(vals))) return(NA_real_)
      sum(vals)
    })

    # Helper to mimic rlang::`%||%` without adding a dependency.
    `%||%` <- function(a, b) if (is.null(a)) b else a

    # Tolerance for the sum-equals-1 check. For 3+ components we
    # accept slightly larger error because 1/3 × 3 rounds.
    visc_total_tolerance <- reactive({
      n <- length(input$visc_which_solv %||% character(0))
      if (n >= 3) 0.01 else 1e-6
    })

    # Render the "Total" badge. Green when the sum is 1 (with tolerance),
    # red otherwise (with a message: Calculate stays off until it is 1).
    output$visc_total_badge <- renderUI({
      total <- visc_total_sum()
      if (is.na(total)) {
        return(tags$span(
          "—",
          style = paste0(
            "display: inline-block; min-width: 44px; padding: 3px 10px; ",
            "border-radius: 12px; background: #999; color: white; ",
            "font-weight: bold; text-align: center;"
          )
        ))
      }
      ok <- abs(total - 1) <= visc_total_tolerance()
      bg <- if (ok) "#5cb85c" else "#d9534f"  # green / red
      tagList(
        tags$span(
          sprintf("%.3f", total),
          style = paste0(
            "display: inline-block; min-width: 44px; padding: 3px 10px; ",
            "border-radius: 12px; background: ", bg, "; color: white; ",
            "font-weight: bold; text-align: center; font-family: monospace;"
          )
        ),
        if (!ok) tags$span(i18n_r()$t("Fractions must sum to 1."),
                           style = "margin-left: 8px; color: #d9534f; font-size: 12px;")
      )
    })

    # Equalize button: distribute fractions evenly to 1/n. The
    # downstream Calculate path tolerates the rounding error for n≥3
    # (see visc_res's `shiny::validate` block).
    observeEvent(input$visc_equalize, {
      req(input$visc_which_solv)
      n <- length(input$visc_which_solv)
      if (n < 1) return()
      eq_val <- round(1 / n, 5)
      for (i in seq_len(n)) {
        updateNumericInput(session, paste0("frac_", i), value = eq_val)
      }
    })

    # Aggregate validity: ALL fractions must be > 0 and ≤ 1 (the
    # range-check badge catches ≤ 1; this enforces strict > 0), AND
    # the total must be 1 (with tolerance), AND visc_temp
    # must be in its dynamic range.
    visc_fractions_all_positive <- reactive({
      solvs <- input$visc_which_solv
      if (is.null(solvs) || length(solvs) == 0) return(FALSE)
      n <- length(solvs)
      vals <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("frac_", i)]]
        if (is.null(v)) NA_real_ else suppressWarnings(as.numeric(v))
      }, numeric(1))
      all(!is.na(vals) & vals > 0 & vals <= 1)
    })
    visc_total_ok <- reactive({
      total <- visc_total_sum()
      if (is.na(total)) return(FALSE)
      abs(total - 1) <= visc_total_tolerance()
    })
    visc_inputs_valid <- reactive({
      isTRUE(is_visc_temp_valid()) &&
      isTRUE(visc_fractions_all_positive()) &&
      isTRUE(visc_total_ok())
    })

    ## Perform calculation
    visc_rst <- lcqc_event_restore("metrics.visc", function() input$visc_calc)
    visc_res <- eventReactive(visc_rst$event(), if (visc_rst$hit()) visc_rst$value() else run_safely(function() {
      req(input$visc_temp)
      req(input$visc_which_solv)
      req(input$frac_1)
      #req(output$viscfrac_inputs)

      # Collect fractions
      fracs <- sapply(seq_along(input$visc_which_solv), function(x) input[[paste0("frac_", x)]])

      shiny::validate(
        need(length(fracs) == length(input$visc_which_solv),
             i18n_r()$t("Each component must have a fraction."))
      )

      # chrom_visc() does a STRICT equality check (sum(fracs) != 1) which
      # is brittle against floating-point: 0.33333 × 3 = 0.99999, never
      # exactly 1. To avoid the gating error the user already enforces
      # (badge tolerance, Calculate-button gate, etc.), we normalize the
      # fractions here so they sum to exactly 1 by dividing each by the
      # current sum — but ONLY when the existing sum is already close
      # to 1 (within visc_total_tolerance()). Outside the tolerance we
      # let chrom_visc throw, since the user's input is genuinely off.
      tot <- sum(fracs)
      tol <- visc_total_tolerance()
      # (a message, not a silent stop: Calculate is off in this case anyway)
      if (!(is.finite(tot) && abs(tot - 1) <= tol)) {
        showNotification(i18n_r()$t("Fractions must sum to 1."), type = "warning")
        rv$visc_calculated <- FALSE
        return(NULL)
      }
      # Snap to exact 1 by uniform scaling. Preserves the relative
      # ratios the user typed.
      if (tot != 1) fracs <- fracs / tot

      res <- chrom_visc(
        ids       = input$visc_which_solv,
        fracs     = fracs,
        frac_type = input$visc_fractype,
        temp      = input$visc_temp
      )
      if (!is.null(res)) rv$visc_calculated <- TRUE
      res
    }, "Error calculating viscosity:", on_error = function() rv$visc_calculated <- FALSE))

    # Viscosity Results table
    visc_prettynames <- reactive({
      i18n_r()$t(c("Parameter", "Value"))
    })

    visc_values_to_change <- reactive({
      solv_list <- browse_visc()$vogel_viscosity[,"Short_Name"]
      frac_list <- c("_volfrac", "_massfrac", "_molfrac", "visc_mPas", "temp_degC")
      setNames(i18n_r()$t(
        c("Butanol",
          "Isopropanol",
          "Acetone",
          "Acetonitrile",
          "Benzene",
          "Chloroform",
          "Cyclohexane",
          "Diethyl Ether",
          "Ethanol",
          "Ethyl Acetate",
          "Methanol",
          "Tetrahydrofuran",
          "Water",
          " (vol)",
          " (mass)",
          " (mol)",
          "Dynamic Viscosity (mPas)",
          "Temperature (&deg;C)")), c(solv_list, frac_list))
    })

    output$visc_results_table <- DT::renderDataTable({
       req(visc_res()$results[[1]])
       dt_data <- visc_res()$results[[1]]
       dt_data <- data.frame(
         Parameter = names(dt_data),
         Value     = as.numeric(dt_data),
         row.names = NULL
       )

       newvals <- visc_values_to_change()

       dt_data[,1] <- stringr::str_replace_all(dt_data[,1], newvals)
       DT::datatable(dt_data, extensions = "Buttons",
                     options = list(dom = "Bfrtip", scrollX = TRUE, language = tablang(),
                                    buttons = .dt_buttons("viscosity")),
                     colnames = visc_prettynames(), rownames = FALSE, escape = FALSE
                     ) %>%
         formatRound(columns = "Value", digits = 3)
     })

    #Viscosity info text
    output$visc_information_text <- renderUI({
      req(visc_res()$information)
      selected_solvent_names <- get_selected_names(input$visc_which_solv, visc_choices())
      selected_frac_name <- get_selected_names(input$visc_fractype, frac_choices())

      html_content <- translate_info(
        visc_res()$information,
        i18n_r(),
        methods = list(
          visc_solvents = selected_solvent_names,
          visc_frac = selected_frac_name
        )
      )

      HTML(paste0("<h4>", i18n_r()$t("Viscosity Summary Information"), "</h4><hr>", html_content))
    })

    #Prepare column names for modal data tables
    modal_prettynames <- reactive({
      c(i18n_r()$t("Peak"),
        i18n_r()$t("RT (min)"),
        i18n_r()$t("Area"),
        i18n_r()$t("Signal/Noise"),
        i18n_r()$t("Width"))
    })

    # Resolution Modal Observer — delegates to the shared
    # peak_picker_modal() helper.
    observeEvent(input$res_peaks_modal_btn, {
      req(sync$peak_detection$outputs)
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- if (is.null(peak_data)) 0 else nrow(peak_data)

      current_p1 <- tryCatch(parse_peak_indices(input$res_peaks1_manual, max_peaks, keep_order = TRUE),
                              error = function(e) integer(0))
      current_p2 <- tryCatch(parse_peak_indices(input$res_peaks2_manual, max_peaks, keep_order = TRUE),
                              error = function(e) integer(0))

      # Get excluded peak row indices
      excluded_rows <- integer(0)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0 && !is.null(peak_data)) {
        excluded_rows <- which(peak_data$peak %in% excl)
      }

      peak_picker_modal(
        session = session, input = input, output = output,
        i18n_r = i18n_r, tablang = tablang,
        ns = ns,
        title = i18n_r()$t("Select Peaks for Resolution"),
        peak_data = peak_data,
        chromatogram_data = sync$peak_detection$outputs$results$Chromatogram,
        mode = "paired",
        current = list(peaks1 = current_p1, peaks2 = current_p2),
        excluded_rows = excluded_rows,
        on_apply = function(peaks1, peaks2) {
          updateTextInput(session, "res_peaks1_manual",
                          value = paste(peaks1, collapse = ","))
          updateTextInput(session, "res_peaks2_manual",
                          value = paste(peaks2, collapse = ","))
        },
        picker_id_suffix = "resolution"
      )
    })


    # Peak-to-Valley Ratio Modal Observer — delegates to the shared helper.
    observeEvent(input$pv_peaks_modal_btn, {
      req(sync$peak_detection$outputs)
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- if (is.null(peak_data)) 0 else nrow(peak_data)

      current_p1 <- tryCatch(parse_peak_indices(input$pv_peaks1_manual, max_peaks, keep_order = TRUE),
                              error = function(e) integer(0))
      current_p2 <- tryCatch(parse_peak_indices(input$pv_peaks2_manual, max_peaks, keep_order = TRUE),
                              error = function(e) integer(0))

      excluded_rows <- integer(0)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0 && !is.null(peak_data)) {
        excluded_rows <- which(peak_data$peak %in% excl)
      }

      peak_picker_modal(
        session = session, input = input, output = output,
        i18n_r = i18n_r, tablang = tablang,
        ns = ns,
        title = i18n_r()$t("Select Peaks for Peak-to-Valley Ratio"),
        peak_data = peak_data,
        chromatogram_data = sync$peak_detection$outputs$results$Chromatogram,
        mode = "paired",
        current = list(peaks1 = current_p1, peaks2 = current_p2),
        excluded_rows = excluded_rows,
        on_apply = function(peaks1, peaks2) {
          updateTextInput(session, "pv_peaks1_manual",
                          value = paste(peaks1, collapse = ","))
          updateTextInput(session, "pv_peaks2_manual",
                          value = paste(peaks2, collapse = ","))
        },
        picker_id_suffix = "pvratio"
      )
    })


    # Separation Factor Modal Observer — delegates to the shared helper.
    observeEvent(input$sepf_peaks_modal_btn, {
      req(sync$peak_detection$outputs)
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- if (is.null(peak_data)) 0 else nrow(peak_data)

      current_p1 <- tryCatch(parse_peak_indices(input$sepf_peaks1_manual, max_peaks, keep_order = TRUE),
                              error = function(e) integer(0))
      current_p2 <- tryCatch(parse_peak_indices(input$sepf_peaks2_manual, max_peaks, keep_order = TRUE),
                              error = function(e) integer(0))

      # Get excluded peak row indices
      excluded_rows <- integer(0)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0 && !is.null(peak_data)) {
        excluded_rows <- which(peak_data$peak %in% excl)
      }

      peak_picker_modal(
        session = session, input = input, output = output,
        i18n_r = i18n_r, tablang = tablang,
        ns = ns,
        title = i18n_r()$t("Select Peaks for Separation Factor"),
        peak_data = peak_data,
        chromatogram_data = sync$peak_detection$outputs$results$Chromatogram,
        mode = "paired",
        current = list(peaks1 = current_p1, peaks2 = current_p2),
        excluded_rows = excluded_rows,
        on_apply = function(peaks1, peaks2) {
          updateTextInput(session, "sepf_peaks1_manual",
                          value = paste(peaks1, collapse = ","))
          updateTextInput(session, "sepf_peaks2_manual",
                          value = paste(peaks2, collapse = ","))
        },
        picker_id_suffix = "sepfactor"
      )
    })


    # Retention Factor Modal Observers
    # Retention Factor Modal Observer — delegates to the shared helper.
    # Single-selector mode.
    observeEvent(input$retf_peaks_modal_btn, {
      req(sync$peak_detection$outputs)
      peak_data <- sync$peak_detection$outputs$results$Peak_Extents
      max_peaks <- if (is.null(peak_data)) 0 else nrow(peak_data)

      current_sel <- tryCatch(
        parse_peak_indices(input$retf_peaks_manual, max_peaks, tr = function(x) i18n_r()$t(x)),
        error = function(e) integer(0)
      )

      # Get excluded peak row indices
      excluded_rows <- integer(0)
      excl <- sync$peak_detection$excluded_peaks
      if (!is.null(excl) && length(excl) > 0 && !is.null(peak_data)) {
        excluded_rows <- which(peak_data$peak %in% excl)
      }

      peak_picker_modal(
        session = session, input = input, output = output,
        i18n_r = i18n_r, tablang = tablang,
        ns = ns,
        title = i18n_r()$t("Select Peaks for Retention Factor"),
        peak_data = peak_data,
        chromatogram_data = sync$peak_detection$outputs$results$Chromatogram,
        mode = "single",
        current = list(selection = current_sel),
        excluded_rows = excluded_rows,
        on_apply = function(selection) {
          updateTextInput(session, "retf_peaks_manual",
                          value = paste(selection, collapse = ","))
        },
        picker_id_suffix = "retfactor"
      )
    })


    # Auto-generate pairs handlers (Resolution + Separation Factor).
    # Generates sequential adjacent pairs: peaks1 = ids[1:(n-1)], peaks2 = ids[2:n].
    # E.g. for 5 non-excluded peaks with IDs 1,2,4,5,6: pairs (1,2), (2,4), (4,5), (5,6).
    # Uses .all_peak_ids() to exclude any manually filtered peaks.
    observeEvent(input$res_auto_pairs_btn, {
      req(sync$peak_detection$outputs)
      ids <- .all_peak_ids()
      n <- length(ids)
      if (n < 2) {
        showNotification(
          i18n_r()$t("Need at least two peaks to auto-generate pairs."),
          type = "warning"
        )
        return()
      }
      updateTextInput(session, "res_peaks1_manual",
                      value = paste(ids[-length(ids)], collapse = ","))
      updateTextInput(session, "res_peaks2_manual",
                      value = paste(ids[-1], collapse = ","))
      showNotification(
        sprintf(i18n_r()$t("Auto-generated %d sequential peak pairs."), n - 1),
        type = "message", duration = 3
      )
    })

    observeEvent(input$pv_auto_pairs_btn, {
      req(sync$peak_detection$outputs)
      ids <- .all_peak_ids()
      n <- length(ids)
      if (n < 2) {
        showNotification(
          i18n_r()$t("Need at least two peaks to auto-generate pairs."),
          type = "warning"
        )
        return()
      }
      updateTextInput(session, "pv_peaks1_manual",
                      value = paste(ids[-length(ids)], collapse = ","))
      updateTextInput(session, "pv_peaks2_manual",
                      value = paste(ids[-1], collapse = ","))
      showNotification(
        sprintf(i18n_r()$t("Auto-generated %d sequential peak pairs."), n - 1),
        type = "message", duration = 3
      )
    })

    observeEvent(input$sepf_auto_pairs_btn, {
      req(sync$peak_detection$outputs)
      ids <- .all_peak_ids()
      n <- length(ids)
      if (n < 2) {
        showNotification(
          i18n_r()$t("Need at least two peaks to auto-generate pairs."),
          type = "warning"
        )
        return()
      }
      updateTextInput(session, "sepf_peaks1_manual",
                      value = paste(ids[-length(ids)], collapse = ","))
      updateTextInput(session, "sepf_peaks2_manual",
                      value = paste(ids[-1], collapse = ","))
      showNotification(
        sprintf(i18n_r()$t("Auto-generated %d sequential peak pairs."), n - 1),
        type = "message", duration = 3
      )
    })

    # Edge case: No peaks detected
    observe({
      if (is.null(sync$peak_detection$outputs) || nrow(sync$peak_detection$outputs$results$Peak_Extents) == 0) {
        # Disable modal buttons if no peaks are detected
        disable("res_peaks_modal_btn")
        disable("retf_peaks_modal_btn")
        disable("sepf_peaks_modal_btn")
        disable("res_auto_pairs_btn")
        disable("sepf_auto_pairs_btn")
        disable("pv_peaks_modal_btn"); disable("pv_auto_pairs_btn")
        disable("retf_peaks_resolved_btn"); disable("retf_peaks_all_btn")
      } else {
        enable("res_peaks_modal_btn")
        enable("retf_peaks_modal_btn")
        enable("sepf_peaks_modal_btn")
        enable("res_auto_pairs_btn")
        enable("sepf_auto_pairs_btn")
        enable("pv_peaks_modal_btn"); enable("pv_auto_pairs_btn")
        enable("retf_peaks_resolved_btn"); enable("retf_peaks_all_btn")
      }
    })

    observe({
      selected_tplate_methods <- input$tplate_method
      # (MOM may stay with "all": it is not part of it)
      if ("all" %in% selected_tplate_methods && length(setdiff(selected_tplate_methods, c("all", "MOM"))) > 0) {
        updateSelectizeInput(session, "tplate_method", selected = c("all", intersect(selected_tplate_methods, "MOM")))
      }
    })

    observe({
      if (rv$tplate_calculated) { #&& rv$addmets_calculated
        sync$metrics$completed <- TRUE
      } else {
        sync$metrics$completed <- FALSE # Reset if one becomes uncalculated
      }
    })

    # Flags for the Report tab: is_<method> is TRUE for each plate-number
    # method and each column metric of the results shown now, NULL
    # otherwise. They follow the results (set again by every calculation,
    # removed when the results are cleared), not the selections in the boxes.
    observe({
      res <- if (isTRUE(rv$tplate_calculated)) sync$metrics$tplate_outputs$results else NULL
      used <- sub("^N_", "", grep("^N_", colnames(res), value = TRUE))
      for (tpmet in c("USP", "TAN", "FW", "S5", "EP", "inf", "AH", "EMG")) sync$metrics[[paste0("is_", tpmet)]] <- if (tpmet %in% used) TRUE else NULL
    })
    addmets_used <- reactiveVal(character(0))   # metrics of the column-metric results shown now
    observe({
      used <- if (isTRUE(rv$addmets_calculated) && !is.null(sync$metrics$addmets_outputs)) addmets_used() else character(0)
      if ("all" %in% used) used <- c("linvel", "porosity", "flowres", "pabil", "spabil")
      for (addmet in c("linvel", "porosity", "flowres", "pabil", "spabil")) sync$metrics[[paste0("is_", addmet)]] <- if (addmet %in% used) TRUE else NULL
      # ('is_all' is no longer used: every method has its own flag)
      sync$metrics$is_all <- NULL
    })

    # Calculator buttons next to the Mobile Phase Viscosity inputs
    # (Theoretical Plates panel and Column-Specific Metrics panel).
    # Navigate to Viscosity Calculation tab using updateNavlistPanel
    # with the explicit "visc" value defined in the UI tabPanels.
    observeEvent(input$open_visc_calc_tplate, {
      updateNavlistPanel(session, "navlist", selected = "visc")
    })
    observeEvent(input$open_visc_calc_addmets, {
      updateNavlistPanel(session, "navlist", selected = "visc")
    })

    # A saved analysis keeps these results (utils/session_state.R)
    res_rst$register(res_results)
    pv_rst$register(pv_results)
    retf_rst$register(retf_results)
    sepf_rst$register(sepf_results)
    addmets_rst$register(addmets_results)
    visc_rst$register(visc_res)
    lcqc_state_rv("metrics.flags", rv)
    lcqc_state_vals("metrics.state", list(addmets_used = addmets_used))

  }) # End moduleServer
}
