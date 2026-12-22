# inst/shiny-app/server_modules/settings_server.R

# Define module names mapping (internal key -> pretty display name translation key)
get_module_names <- function() {
  list(
    dimp = "Data Import",
    bline = "Baseline Correction",
    smooth = "Smoothing",
    pdet = "Peak Detection",
    integ = "Integration",
    dconv = "Deconvolution",
    psym = "Peak Symmetry",
    perf = "Performance Metrics",
    rpr = "Reporting"
  )
}

# Coerce a saved value to numeric for updateNumericInput. Legacy
# saved-method JSONs (pre-refactor) may carry literal text strings
# like "auto" for Critical Width fields that used to be textInputs
# but are now numeric range_badge_inputs. Anything that fails to
# parse as numeric becomes NA, which updateNumericInput accepts as
# "blank field" — matching the UX of the new range_badge widget when
# the auto checkbox is ticked.
coerce_num <- function(x) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) return(NA_real_)
  if (is.numeric(x)) return(as.numeric(x))
  # Try to parse string -> number. suppressWarnings because as.numeric
  # warns on non-parseable strings (e.g. "auto") before returning NA.
  suppressWarnings(as.numeric(x))
}

# Saved value of a peak filter box of the Peak Detection tab (Signal/Noise,
# Minimum Height, Peak Width, Peak Area; config$pdet$rej$<key>), for
# updateNumericInput(). A blank box is saved as null (or "NA" / {} by some
# versions) and means 'not filtered', like the 'auto' Peak Width that older
# versions saved: all of these give NA, which empties the box (a NULL value
# would leave the box as it is). A number is kept. Older files may hold the
# value directly instead of in 'value'. A file without the entry (no 'rej'
# block, or no entry for this box: a partial or hand-edited file) gives NULL,
# which leaves the box as it is, like other settings missing from a file.
rej_box_value <- function(config, key) {
  if (!key %in% names(config$pdet$rej)) return(NULL)
  x <- config$pdet$rej[[key]]
  if (is.list(x)) x <- x$value
  v <- suppressWarnings(as.numeric(unlist(x)))
  if (length(v) == 1 && is.finite(v)) v else NA_real_
}

# Method files saved before LCQC 1.0.1 carry no version and no 'fast_chrom_auto'
# entry in their Peak Detection block. In those versions the FastChrom switch had
# no effect, and signal smoothing 'None' was not passed on to peak detection,
# which then smoothed with its own defaults (Triangular, points and passes
# estimated automatically from 7 points and 1 pass). Such a file is loaded as it
# worked then: FastChrom off, and 'None' as those defaults. Returns the config,
# with the attribute 'legacy' TRUE when it is such a file, and 'legacy_changed'
# naming the modules whose settings were changed ('pdet' only when the file had
# FastChrom on).
legacy_method_fix <- function(config) {
  legacy <- is.list(config) && is.null(config$lcqc_version) && is.list(config$pdet) &&
    !"fast_chrom_auto" %in% names(config$pdet)
  if (!legacy) return(config)
  fc <- config$pdet$enable_fast_chrom
  changed <- if (isFALSE(as.logical(unlist(if (is.list(fc)) fc$value else fc))[1])) character(0) else "pdet"
  config$pdet$enable_fast_chrom <- list(value = FALSE)
  if (is.list(config$smooth) && identical(config$smooth$signal_method, "None")) {
    config$smooth$signal_method <- "tri"
    config$smooth$deriv_method <- "tri"
    config$smooth$autosmooth <- TRUE
    config$smooth$start_smooth <- list(pts = 7, passes = 1)
    changed <- c(changed, "smooth")
  }
  attr(config, "legacy") <- TRUE
  attr(config, "legacy_changed") <- changed  # the modules whose settings were changed
  config
}

# The note shown when such a file is loaded: one sentence for each change made
# to the modules loaded ('loaded_modules'); NULL when none of them was changed.
# tr(text) translates.
legacy_method_note <- function(config, loaded_modules, tr = function(x) x) {
  changed <- intersect(attr(config, "legacy_changed"), loaded_modules)
  if (!isTRUE(attr(config, "legacy")) || !length(changed)) return(NULL)
  paste(c(tr("This method file was saved with LCQC 1.0.0 or earlier and is loaded as that version used it."),
          if ("pdet" %in% changed) tr("FastChrom is off."),
          if ("smooth" %in% changed) tr("Signal smoothing 'None' is loaded as Triangular with automatically estimated points and passes.")),
        collapse = " ")
}

# Plate numbers in method files saved before LCQC 1.2.0 (and files without a
# version): there 'USP' was the tangent-width plate number, which is now 'TAN',
# and 'EP' the half-height plate number, which is now 'USP' (the harmonized
# USP <621> / Ph. Eur. 2.2.46 / JP definition, which 'EP' still gives too).
# Such a file is loaded as it worked then: in the Theoretical Plates methods and
# in the metrics of the report, 'USP' becomes 'TAN' and 'EP' becomes 'USP'
# (with their specifications). Returns the config with the attribute
# 'plates_changed' naming the modules changed ('perf', 'rpr'), if any.
plate_keys_fix <- function(config) {
  if (!is.list(config)) return(config)
  current <- tryCatch(isTRUE(numeric_version(as.character(unlist(config$lcqc_version))[1]) >= "1.2.0"), error = function(e) FALSE)
  if (current) return(config)
  changed <- character(0)
  m <- unlist(config$perf$tplate$method$selected)
  if (length(m) && any(m %in% c("USP", "EP"))) {
    m <- unique(ifelse(m == "USP", "TAN", ifelse(m == "EP", "USP", m)))
    config$perf$tplate$method$selected <- as.list(m)
    changed <- c(changed, "perf")
  }
  r <- config$rpr
  if (is.list(r) && any(c("metric_USP", "metric_EP", "spec_USP", "spec_EP") %in% names(r))) {
    old <- r[c("metric_USP", "spec_USP", "metric_EP", "spec_EP")]
    r[c("metric_USP", "spec_USP", "metric_EP", "spec_EP")] <- list(NULL)
    r$metric_TAN <- old$metric_USP %||% FALSE
    r$spec_TAN <- old$spec_USP %||% ""
    r$metric_USP <- old$metric_EP %||% FALSE
    r$spec_USP <- old$spec_EP %||% ""
    config$rpr <- r
    if (isTRUE(as.logical(unlist(old$metric_USP))[1]) || isTRUE(as.logical(unlist(old$metric_EP))[1])) changed <- c(changed, "rpr")
  }
  attr(config, "plates_changed") <- changed
  config
}

# The note shown when plate methods of such a file were renamed in the modules
# loaded; NULL when none was. tr(text) translates.
plate_keys_note <- function(config, loaded_modules, tr = function(x) x) {
  if (!length(intersect(attr(config, "plates_changed"), loaded_modules))) return(NULL)
  tr("This file was saved with LCQC 1.1 or earlier, where the plate number 'USP' was the tangent method: it is loaded as 'Tangent (USP before 2022)', and the file's 'EP' as 'USP' (the harmonized half-height plate number), so the results stay as they were.")
}

# The app's default settings (config/default_settings.json); NULL when they cannot be read
app_default_settings <- function() {
  tryCatch(jsonlite::read_json(system.file("shiny-app", "config", "default_settings.json", package = "lcqc")),
           error = function(e) NULL)
}

# A setting of a loaded file ('path': the names leading to it, e.g. c("rpr", "metric_USP")), or
# its default when the file does not hold it. Used for settings that files saved before they
# existed cannot hold (the USP plate number and the other metrics of the Report tab, the methods
# of the Theoretical Plates in tab 8): such a file is loaded with the default, as a new session
# starts. A value the file holds is kept (e.g. a method list without USP, or USP unticked).
setting_or_default <- function(config, path, defaults = app_default_settings()) {
  get <- function(x) tryCatch(x[[path]], error = function(e) NULL)
  v <- if (is.list(config)) get(config) else NULL
  if (is.null(v) && is.list(defaults)) v <- get(defaults)
  v
}

# The modules of 'selected' that 'config' (a loaded settings file) holds settings for
modules_in_file <- function(config, selected) {
  if (!is.list(config)) return(character(0))
  selected[vapply(selected, function(m) is.list(config[[m]]) && length(config[[m]]) > 0, logical(1))]
}

# Helper function to collect current settings from the UI.
# 'rt_user' (optional): the RT windows the user actually set, as kept by the
# Data Import module (list(shim = c(lower, upper), csv = c(lower, upper)),
# NA = not set). When given, only those limits are saved and the range the
# app auto-filled for the loaded file is saved as "" (= full chromatogram),
# so importing the settings later never cuts a different file to that range.
get_current_settings <- function(main_input, i18n, rt_user = NULL) {
  # The LCQC version the method file is saved with, so that a later version
  # can load an older file as that version used it (see legacy_method_fix())
  config <- list(lcqc_version = as.character(utils::packageVersion("lcqc")))

  rt_value <- function(input_id, which, side) {
    win <- rt_user[[which]]
    if (is.numeric(win) && length(win) == 2) return(if (is.na(win[side])) "" else win[side])
    main_input[[input_id]]
  }

  # dimp
  config$dimp <- list(
    dataSource = list(selected = main_input[['infile-dataSource']]),
    mode = list(selected = main_input[['infile-mode']]),
    shim_trange_lower = list(value = rt_value('infile-shim_trange_lower', "shim", 1)),
    shim_trange_upper = list(value = rt_value('infile-shim_trange_upper', "shim", 2)),
    simtable = list(value = main_input[['infile-simtable']]),
    ptable = list(value = main_input[['infile-ptable']]),
    pnames = list(value = main_input[['infile-pnames']]),
    pcas = list(value = main_input[['infile-pcas']]),
    metadata = list(value = main_input[['infile-metadata']]),
    sep = list(selected = main_input[['infile-sep']]),
    decsep = list(selected = main_input[['infile-decsep']]),
    fix_names = list(value = main_input[['infile-fix_names']]),
    fil_cols = list(value = main_input[['infile-fil_cols']]),
    pda_wavelengths = list(value = main_input[['infile-pda_wavelengths']] %||% ""),
    ms_mz = list(value = main_input[['infile-ms_mz']] %||% ""),
    csv_trange_lower = list(value = rt_value('infile-csv_trange_lower', "csv", 1)),
    csv_trange_upper = list(value = rt_value('infile-csv_trange_upper', "csv", 2)),
    csvSep = list(selected = main_input[['infile-csvSep']]),
    csvDecsep = list(selected = main_input[['infile-csvDecsep']]),
    csvHeader = list(value = main_input[['infile-csvHeader']]),
    csvTimeUnit = list(selected = main_input[['infile-csvTimeUnit']] %||% "min")
  )

  # bline
  config$bline <- list(
    method = list(selected = main_input[['baseline-baseline_method']]),
    als = list(
      lambda = main_input[['baseline-als_lambda']],
      p = main_input[['baseline-als_p']],
      prec = main_input[['baseline-als_prec']],
      maxit = main_input[['baseline-als_maxit']],
      rm_neg = main_input[['baseline-als_rm_neg']]
    ),
    chang = list(
      threshold = main_input[['baseline-chang_threshold']],
      alpha = main_input[['baseline-chang_alpha']],
      bfrac = main_input[['baseline-chang_bfrac']],
      segments = main_input[['baseline-chang_segments']],
      sig_window = main_input[['baseline-chang_sig_window']],
      fit = main_input[['baseline-chang_fit']],
      rm_neg = main_input[['baseline-chang_rm_neg']]
    ),
    isrea = list(
      eta = main_input[['baseline-isrea_eta']],
      maxit = main_input[['baseline-isrea_maxit']],
      rm_neg = main_input[['baseline-isrea_rm_neg']]
    ),
    poly = list(
      deg = main_input[['baseline-poly_deg']],
      prec = main_input[['baseline-poly_prec']],
      maxit = main_input[['baseline-poly_maxit']],
      rm_neg = main_input[['baseline-poly_rm_neg']]
    )
  )

  # smooth
  config$smooth <- list(
    signal_method = main_input[['smoothing-signal_smoothing_method']],
    deriv_method = main_input[['smoothing-deriv_smoothing_method']],
    autosmooth = main_input[['smoothing-basic_auto_smoothing']],
    smoothing_pts = list(value = main_input[['smoothing-smoothing_pts']]),
    smoothing_passes = list(value = main_input[['smoothing-smoothing_passes']]),
    start_smooth = list(pts = main_input[['smoothing-start_smooth_pts']], passes = main_input[['smoothing-start_smooth_passes']])
  )

  # pdet
  config$pdet <- list(
    amp_thres_method = list(selected = main_input[['peak_detect-amp_thres_method']]),
    amp_thres_manual = list(value = main_input[['peak_detect-use_manual_amp_thres']]),
    amp_manual = list(value = main_input[['peak_detect-manual_amp_thres']]),
    ampfrac = list(value = main_input[['peak_detect-ampfrac_advanced']]),
    amp_thres_pars = list(
      quant = list(value = main_input[['peak_detect-amp_thres_pars_quant']]),
      diff = list(value = main_input[['peak_detect-amp_thres_pars_diff']]),
      zscore = list(
        lag = list(value = main_input[['peak_detect-amp_thres_pars_zscore_lag']]),
        thres = list(value = main_input[['peak_detect-amp_thres_pars_zscore_thres']]),
        sens = list(value = main_input[['peak_detect-amp_thres_pars_zscore_sens']])
      )
    ),
    sens_fd = list(value = main_input[['peak_detect-sens_fd']]),
    sens_sd = list(value = main_input[['peak_detect-sens_sd']]),
    sens_amp = list(value = main_input[['peak_detect-sens_amp']]),
    det_bunch = list(value = main_input[['peak_detect-det_bunch']]),
    der_thres_method1 = list(selected = main_input[['peak_detect-der_thres_method1']]),
    der_thres_method2 = list(selected = main_input[['peak_detect-der_thres_method2']]),
    fast_chrom_critical_width = list(value = main_input[['peak_detect-fast_chrom_critical_width']]),
    enable_fast_chrom = list(value = main_input[['peak_detect-enable_fast_chrom']]),
    fast_chrom_auto = list(value = main_input[['peak_detect-auto_crit_width_fastchrom']]),
    # a blank filter box (not filtered) is saved as null
    rej = lapply(c(sn = "rej_sn", ht = "rej_ht", wd = "rej_wd", pa = "rej_pa"), function(id) {
      v <- suppressWarnings(as.numeric(unlist(main_input[[paste0("peak_detect-", id)]])))
      list(value = if (length(v) == 1 && is.finite(v)) v else NA)
    }),
    ma = list(
      pts_first = list(selected = main_input[['peak_detect-ma_pts_first']]),
      pts_second = list(value = main_input[['peak_detect-ma_pts_second']]),
      passes_first = list(selected = main_input[['peak_detect-ma_passes_first']]),
      passes_second = list(value = main_input[['peak_detect-ma_passes_second']])
    ),
    mpts = list(
      signal = list(value = main_input[['peak_detect-mpts_signal']]),
      deriv = list(value = main_input[['peak_detect-mpts_deriv']])
    ),
    crosspts = list(
      signal = list(value = main_input[['peak_detect-crosspts_signal']]),
      deriv = list(value = main_input[['peak_detect-crosspts_deriv']])
    ),
    rej_logic = list(pre = list(selected = main_input[['peak_detect-rej_logic_pre']]),
                     post = list(selected = main_input[['peak_detect-rej_logic_post']])),
    apex_pars = list(liftoff = list(value = main_input[['peak_detect-apex_pars_liftoff']]),
                     touchdown = list(value = main_input[['peak_detect-apex_pars_touchdown']])),
    sn_win = list(value = main_input[['peak_detect-sn_win']] %||% 5),
    # detection mode: manual settings, or a target number of peaks ranked by area or height
    mode = list(selected = main_input[['peak_detect-pdet_mode']] %||% "manual"),
    target_n = list(value = main_input[['peak_detect-target_npeaks']] %||% 5),
    target_by = list(selected = main_input[['peak_detect-target_by']] %||% "area")
  )

  # integ
  config$integ <- list(
    method = list(selected = main_input[['integration-integration_method']]),
    skim = list(value = main_input[['integration-integration_skim']]),
    dyson = list(value = main_input[['integration-integration_dyson']]),
    crit_w = list(value = main_input[['integration-manual_width_int']]),
    manual_crit = list(value = main_input[['integration-auto_crit_width_int']])
  )

  # dconv
  config$dconv <- list(
    method = list(selected = main_input[['deconvolution-deconvolution_method']]),
    manual_crit_d = list(value = main_input[['deconvolution-auto_crit_width_decon']]),
    crit_w_d = list(value = main_input[['deconvolution-manual_width_decon']]),
    modres = list(value = main_input[['deconvolution-deconvolution_modres']]),
    optmet = list(selected = main_input[['deconvolution-deconvolution_optmet']]),
    reprs_emg = list(value = main_input[['deconvolution-deconvolution_reprs_emg']])
  )

  # psym
  config$psym <- list(
    method = list(selected = main_input[['symmetry-symmetry_method']]),
    start_peak = list(value = main_input[['symmetry-symmetry_start_peak']]),
    end_peak = list(value = main_input[['symmetry-symmetry_end_peak']]),
    manual_crit_s = list(value = main_input[['symmetry-auto_crit_width_symm']]),
    crit_w_s = list(value = main_input[['symmetry-symmetry_crit_w']]),
    show_widths = list(value = main_input[['symmetry-show_widths']]),
    optmet = list(selected = main_input[['symmetry-symmetry_optmet']]),
    reprs = list(value = main_input[['symmetry-symmetry_reprs']])
  )

  # perf
  config$perf <- list(
    res = list(
      peaks1_manual = list(value = main_input[['performance-res_peaks1_manual']]),
      peaks2_manual = list(value = main_input[['performance-res_peaks2_manual']]),
      method = list(selected = main_input[['performance-res_method']]),
      t0_mode = list(selected = main_input[['performance-res_t0_mode']]),
      ks_manual = list(value = main_input[['performance-res_ks_manual']]),
      ks_peak_index = list(value = main_input[['performance-res_ks_peak_index']]),
      manual_crit_res = list(value = main_input[['performance-auto_crit_width_res']]),
      crit_w_res = list(value = main_input[['performance-res_crit_w']])
    ),
    pv = list(
      peaks1_manual = list(value = main_input[['performance-pv_peaks1_manual']]),
      peaks2_manual = list(value = main_input[['performance-pv_peaks2_manual']]),
      manual_crit_pv = list(value = main_input[['performance-auto_crit_width_pv']]),
      crit_w_pv = list(value = main_input[['performance-pv_crit_w']])
    ),
    retf = list(
      t0_mode = list(selected = main_input[['performance-retf_t0_mode']]),
      t0_manual = list(value = main_input[['performance-retf_t0_manual']]),
      t0_peak_index = list(value = main_input[['performance-retf_t0_peak_index']]),
      peaks_manual = list(value = main_input[['performance-retf_peaks_manual']]),
      manual_crit_retf = list(value = main_input[['performance-auto_crit_width_retf']]),
      crit_w_retf = list(value = main_input[['performance-retf_crit_w']]),
      ref = list(selected = main_input[['performance-retf_ref']])
    ),
    sepf = list(
      peaks1_manual = list(value = main_input[['performance-sepf_peaks1_manual']]),
      peaks2_manual = list(value = main_input[['performance-sepf_peaks2_manual']]),
      t0_mode = list(selected = main_input[['performance-sepf_t0_mode']]),
      ks_manual = list(value = main_input[['performance-sepf_ks_manual']]),
      ks_peak_index = list(value = main_input[['performance-sepf_ks_peak_index']]),
      manual_crit_sepf = list(value = main_input[['performance-auto_crit_width_sepf']]),
      crit_w_sepf = list(value = main_input[['performance-sepf_crit_w']])
    ),
    tplate = list(
      method = list(selected = main_input[['performance-tplate_method']]),
      len = list(value = main_input[['performance-tplate_len']]),
      dp = list(value = main_input[['performance-tplate_dp']]),
      show_widths = list(value = main_input[['performance-tplate_show_widths']]),
      manual_crit_tplate = list(value = main_input[['performance-auto_crit_width_tplate']]),
      crit_w_tplate = list(value = main_input[['performance-tplate_crit_w']]),
      deltap = list(value = main_input[['performance-tplate_deltap']]),
      visc = list(value = main_input[['performance-tplate_visc']]),
      t0_mode = list(selected = main_input[['performance-tplate_t0_mode']]),
      t0_manual = list(value = main_input[['performance-tplate_t0_manual']]),
      t0_peak_index = list(value = main_input[['performance-tplate_t0_peak_index']]),
      imped_met = list(selected = main_input[['performance-tplate_imped_met']])
    ),
    addmets = list(
      which_mets = list(selected = main_input[['performance-addmets_which_mets']]),
      t0 = list(value = main_input[['performance-addmets_t0']]),
      len = list(value = main_input[['performance-addmets_len']]),
      flow = list(value = main_input[['performance-addmets_flow']]),
      id = list(value = main_input[['performance-addmets_id']]),
      deltap = list(value = main_input[['performance-addmets_deltap']]),
      visc = list(value = main_input[['performance-addmets_visc']]),
      dp = list(value = main_input[['performance-addmets_dp']])
    ),
    visc = list(
      which_solv = list(selected = main_input[['performance-visc_which_solv']]),
      fractype = list(selected = main_input[['performance-visc_fractype']]),
      #frac_1 = list(value = main_input[['performance-frac_1']]),
      #frac_2 = list(value = main_input[['performance-frac_2']]),
      #frac_3 = list(value = main_input[['performance-frac_3']]),
      #frac_4 = list(value = main_input[['performance-frac_4']]),
      #frac_5 = list(value = main_input[['performance-frac_5']]),
      temp = list(value = main_input[['performance-visc_temp']])
    )
  )

  # rpr
  config$rpr <- list(
    which_chart = list(selected = main_input[['rep-which_chart']]),
    # Note: which_pks is derived from peak_indices, not a direct input
    which_pks = main_input[['rep-peak_indices']],
    pnms = main_input[['rep-pnms']],
    pcons = main_input[['rep-pconcs']],
    add_tpa = main_input[['rep-add_tpa']],
    add_addmets = main_input[['rep-add_addmets']],
    add_asym = main_input[['rep-add_asym']],
    metric_USP = main_input[['rep-metric_USP']],
    metric_TAN = main_input[['rep-metric_TAN']],
    metric_AH = main_input[['rep-metric_AH']],
    metric_S5 = main_input[['rep-metric_S5']],
    metric_EMG = main_input[['rep-metric_EMG']],
    metric_As = main_input[['rep-metric_As']],
    metric_Tf = main_input[['rep-metric_Tf']],
    metric_SN = main_input[['rep-metric_SN']],
    metric_NM = main_input[['rep-metric_NM']],
    metric_RRT = main_input[['rep-metric_RRT']],
    spec_USP = main_input[['rep-spec_USP']],
    spec_TAN = main_input[['rep-spec_TAN']],
    spec_AH = main_input[['rep-spec_AH']],
    spec_S5 = main_input[['rep-spec_S5']],
    spec_EMG = main_input[['rep-spec_EMG']],
    spec_As = main_input[['rep-spec_As']],
    spec_Tf = main_input[['rep-spec_Tf']],
    spec_SN = main_input[['rep-spec_SN']],
    spec_NM = main_input[['rep-spec_NM']],
    spec_RRT = main_input[['rep-spec_RRT']],
    peak_indices = main_input[['rep-peak_indices']],

    tpars_dnum = main_input[['rep-tpars_dnum']],
    tpars_oper = main_input[['rep-tpars_oper']],
    tpars_sn = main_input[['rep-tpars_sn']],
    tpars_pn = main_input[['rep-tpars_pn']],
    tpars_desc = main_input[['rep-tpars_desc']],
    tpars_bn = main_input[['rep-tpars_bn']],
    tpars_mp = main_input[['rep-tpars_mp']],
    tpars_sp = main_input[['rep-tpars_sp']],
    tpars_bp = main_input[['rep-tpars_bp']],
    tpars_flow = main_input[['rep-tpars_flow']],
    tpars_temp = main_input[['rep-tpars_temp']],
    tpars_inj = main_input[['rep-tpars_inj']],
    tpars_unitc = main_input[['rep-tpars_unitc']],
    asprat = main_input[['rep-asprat']],
    asprat_tpa = main_input[['rep-asprat_tpa']],
    fontsize = main_input[['rep-fontsize']],
    expath = main_input[['rep-expath']]
  )
  return(config)
}

# Helper function to update inputs for dimp module
update_dimp_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "infile-dataSource", selected = config$dimp$dataSource$selected)
    updateSelectInput(session, "infile-mode", selected = config$dimp$mode$selected)
    updateNumericInput(session, "infile-shim_trange_lower", value = config$dimp$shim_trange_lower$value)
    updateNumericInput(session, "infile-shim_trange_upper", value = config$dimp$shim_trange_upper$value)
    updateCheckboxInput(session, "infile-simtable", value = config$dimp$simtable$value)
    updateCheckboxInput(session, "infile-ptable", value = config$dimp$ptable$value)
    updateCheckboxInput(session, "infile-pnames", value = config$dimp$pnames$value)
    updateCheckboxInput(session, "infile-pcas", value = config$dimp$pcas$value)
    updateCheckboxInput(session, "infile-metadata", value = config$dimp$metadata$value)
    updateSelectInput(session, "infile-sep", selected = config$dimp$sep$selected)
    updateSelectInput(session, "infile-decsep", selected = config$dimp$decsep$selected)
    updateCheckboxInput(session, "infile-fix_names", value = config$dimp$fix_names$value)
    updateCheckboxInput(session, "infile-fil_cols", value = config$dimp$fil_cols$value)
    updateTextInput(session, "infile-pda_wavelengths", value = config$dimp$pda_wavelengths$value %||% "")
    updateTextInput(session, "infile-ms_mz", value = config$dimp$ms_mz$value %||% "")
    updateNumericInput(session, "infile-csv_trange_lower", value = config$dimp$csv_trange_lower$value)
    updateNumericInput(session, "infile-csv_trange_upper", value = config$dimp$csv_trange_upper$value)
    updateSelectInput(session, "infile-csvSep", selected = config$dimp$csvSep$selected)
    updateSelectInput(session, "infile-csvDecsep", selected = config$dimp$csvDecsep$selected)
    updateCheckboxInput(session, "infile-csvHeader", value = config$dimp$csvHeader$value)
    updateSelectInput(session, "infile-csvTimeUnit", selected = config$dimp$csvTimeUnit$selected %||% "min")
  }, error = function(e) {
    warning(paste("Error updating dimp inputs:", e$message))
  })
}

# Helper function to update inputs for bline module
update_bline_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "baseline-baseline_method", selected = config$bline$method$selected)
    updateNumericInput(session, "baseline-als_lambda", value = config$bline$als$lambda)
    updateNumericInput(session, "baseline-als_p", value = config$bline$als$p)
    updateNumericInput(session, "baseline-als_prec", value = config$bline$als$prec)
    updateNumericInput(session, "baseline-als_maxit", value = config$bline$als$maxit)
    updateCheckboxInput(session, "baseline-als_rm_neg", value = config$bline$als$rm_neg)
    updateNumericInput(session, "baseline-chang_threshold", value = config$bline$chang$threshold)
    updateNumericInput(session, "baseline-chang_alpha", value = config$bline$chang$alpha)
    updateNumericInput(session, "baseline-chang_bfrac", value = config$bline$chang$bfrac)
    updateNumericInput(session, "baseline-chang_segments", value = config$bline$chang$segments)
    updateNumericInput(session, "baseline-chang_sig_window", value = config$bline$chang$sig_window)
    updateSelectInput(session, "baseline-chang_fit", selected = config$bline$chang$fit)
    updateCheckboxInput(session, "baseline-chang_rm_neg", value = config$bline$chang$rm_neg)
    updateNumericInput(session, "baseline-isrea_eta", value = config$bline$isrea$eta)
    updateNumericInput(session, "baseline-isrea_maxit", value = config$bline$isrea$maxit)
    updateCheckboxInput(session, "baseline-isrea_rm_neg", value = config$bline$isrea$rm_neg)
    updateNumericInput(session, "baseline-poly_deg", value = config$bline$poly$deg)
    updateNumericInput(session, "baseline-poly_prec", value = config$bline$poly$prec)
    updateNumericInput(session, "baseline-poly_maxit", value = config$bline$poly$maxit)
    updateCheckboxInput(session, "baseline-poly_rm_neg", value = config$bline$poly$rm_neg)
  }, error = function(e) {
    warning(paste("Error updating bline inputs:", e$message))
  })
}

# Helper function to update inputs for smooth module
update_smooth_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "smoothing-signal_smoothing_method", selected = config$smooth$signal_method)
    updateSelectInput(session, "smoothing-deriv_smoothing_method", selected = config$smooth$deriv_method)
    updateCheckboxInput(session, "smoothing-basic_auto_smoothing", value = config$smooth$autosmooth)
    updateNumericInput(session, "smoothing-smoothing_pts", value = config$smooth$smoothing_pts$value)
    updateNumericInput(session, "smoothing-smoothing_passes", value = config$smooth$smoothing_passes$value)
    updateNumericInput(session, "smoothing-start_smooth_pts", value = config$smooth$start_smooth$pts)
    updateNumericInput(session, "smoothing-start_smooth_passes", value = config$smooth$start_smooth$passes)
  }, error = function(e) {
    warning(paste("Error updating smooth inputs:", e$message))
  })
}

# Helper function to update inputs for pdet module
update_pdet_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "peak_detect-amp_thres_method", selected = config$pdet$amp_thres_method$selected)
    updateCheckboxInput(session, "peak_detect-use_manual_amp_thres", value = config$pdet$amp_thres_manual$value)
    updateNumericInput(session, "peak_detect-manual_amp_thres", value = config$pdet$amp_manual$value)
    updateNumericInput(session, "peak_detect-ampfrac_advanced", value = config$pdet$ampfrac$value)
    updateNumericInput(session, "peak_detect-amp_thres_pars_quant", value = config$pdet$amp_thres_pars$quant$value)
    updateNumericInput(session, "peak_detect-amp_thres_pars_diff", value = config$pdet$amp_thres_pars$diff$value)
    updateNumericInput(session, "peak_detect-amp_thres_pars_zscore_lag", value = config$pdet$amp_thres_pars$zscore$lag$value)
    updateNumericInput(session, "peak_detect-amp_thres_pars_zscore_thres", value = config$pdet$amp_thres_pars$zscore$thres$value)
    updateNumericInput(session, "peak_detect-amp_thres_pars_zscore_sens", value = config$pdet$amp_thres_pars$zscore$sens$value)
    updateNumericInput(session, "peak_detect-sens_fd", value = config$pdet$sens_fd$value)
    updateNumericInput(session, "peak_detect-sens_sd", value = config$pdet$sens_sd$value)
    updateNumericInput(session, "peak_detect-sens_amp", value = config$pdet$sens_amp$value)
    updateCheckboxInput(session, "peak_detect-det_bunch", value = config$pdet$det_bunch$value)
    updateSelectInput(session, "peak_detect-der_thres_method1", selected = config$pdet$der_thres_method1$selected)
    updateSelectInput(session, "peak_detect-der_thres_method2", selected = config$pdet$der_thres_method2$selected)
    updateNumericInput(session, "peak_detect-fast_chrom_critical_width", value = coerce_num(config$pdet$fast_chrom_critical_width$value))
    updateNumericInput(session, "peak_detect-rej_sn", value = rej_box_value(config, "sn"))
    updateNumericInput(session, "peak_detect-rej_ht", value = rej_box_value(config, "ht"))
    updateNumericInput(session, "peak_detect-rej_wd", value = rej_box_value(config, "wd"))
    updateNumericInput(session, "peak_detect-rej_pa", value = rej_box_value(config, "pa"))
    updateSelectInput(session, "peak_detect-ma_pts_first", selected = config$pdet$ma$pts_first$selected)
    updateNumericInput(session, "peak_detect-ma_pts_second", value = config$pdet$ma$pts_second$value)
    updateSelectInput(session, "peak_detect-ma_passes_first", selected = config$pdet$ma$passes_first$selected)
    updateNumericInput(session, "peak_detect-ma_passes_second", value = config$pdet$ma$passes_second$value)
    updateNumericInput(session, "peak_detect-mpts_signal", value = config$pdet$mpts$signal$value)
    updateNumericInput(session, "peak_detect-mpts_deriv", value = config$pdet$mpts$deriv$value)
    updateNumericInput(session, "peak_detect-crosspts_signal", value = config$pdet$crosspts$signal$value)
    updateNumericInput(session, "peak_detect-crosspts_deriv", value = config$pdet$crosspts$deriv$value)
    updateCheckboxInput(session, "peak_detect-enable_fast_chrom", value = config$pdet$enable_fast_chrom$value)
    if (!is.null(config$pdet$fast_chrom_auto$value)) updateCheckboxInput(session, "peak_detect-auto_crit_width_fastchrom", value = isTRUE(config$pdet$fast_chrom_auto$value))
    updateSelectInput(session, "peak_detect-rej_logic_pre", selected = config$pdet$rej_logic$pre$selected)
    updateSelectInput(session, "peak_detect-rej_logic_post", selected = config$pdet$rej_logic$post$selected)
    updateNumericInput(session, "peak_detect-apex_pars_liftoff", value = config$pdet$apex_pars$liftoff$value)
    updateNumericInput(session, "peak_detect-apex_pars_touchdown", value = config$pdet$apex_pars$touchdown$value)
    # (files saved before LCQC 1.2.0 have no noise window: the default, 5)
    updateNumericInput(session, "peak_detect-sn_win", value = coerce_num(setting_or_default(config, c("pdet", "sn_win", "value"))) %||% 5)
    # (files saved before LCQC 1.2.0 have no detection mode: the defaults, Manual
    # settings, a target of 5 peaks ranked by area, so they give their old results)
    mode <- unlist(setting_or_default(config, c("pdet", "mode", "selected")))
    updateSelectInput(session, "peak_detect-pdet_mode",
                      selected = if (length(mode) == 1 && mode %in% c("manual", "target")) mode else "manual")
    target_n <- coerce_num(unlist(setting_or_default(config, c("pdet", "target_n", "value"))))
    updateNumericInput(session, "peak_detect-target_npeaks",
                       value = if (length(target_n) == 1 && is.finite(target_n)) target_n else 5)
    target_by <- unlist(setting_or_default(config, c("pdet", "target_by", "selected")))
    updateSelectInput(session, "peak_detect-target_by",
                      selected = if (length(target_by) == 1 && target_by %in% c("area", "height")) target_by else "area")
  }, error = function(e) {
    warning(paste("Error updating pdet inputs:", e$message))
  })
}

# Helper function to update inputs for integ module
update_integ_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "integration-integration_method", selected = config$integ$method$selected)
    updateNumericInput(session, "integration-integration_skim", value = config$integ$skim$value)
    updateNumericInput(session, "integration-integration_dyson", value = config$integ$dyson$value)
    updateNumericInput(session, "integration-manual_width_int", value = coerce_num(config$integ$crit_w$value))
    updateCheckboxInput(session, "integration-auto_crit_width_int", value = config$integ$manual_crit$value)
  }, error = function(e) {
    warning(paste("Error updating integ inputs:", e$message))
  })
}

# Helper function to update inputs for dconv module
update_dconv_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "deconvolution-deconvolution_method", selected = config$dconv$method$selected)
    updateNumericInput(session, "deconvolution-manual_width_decon", value = coerce_num(config$dconv$crit_w_d$value))
    updateCheckboxInput(session, "deconvolution-auto_crit_width_decon", value = config$dconv$manual_crit_d$value)
    updateCheckboxInput(session, "deconvolution-deconvolution_modres", value = config$dconv$modres$value)
    updateCheckboxInput(session, "deconvolution-deconvolution_optmet", value = config$dconv$optmet$selected)
    updateSelectInput(session, "deconvolution-deconvolution_reprs_emg",
                      selected = switch(as.character(config$dconv$reprs_emg$value %||% "emg1"), exact = "emg1", approx = "emg2", emg2 = "emg2", "emg1"))
  }, error = function(e) {
    warning(paste("Error updating dconv inputs:", e$message))
  })
}

# Helper function to update inputs for psym module
update_psym_inputs <- function(session, config, i18n) {
  tryCatch({
    updateSelectInput(session, "symmetry-symmetry_method", selected = config$psym$method$selected)
    updateNumericInput(session, "symmetry-symmetry_start_peak", value = config$psym$start_peak$value)
    updateNumericInput(session, "symmetry-symmetry_end_peak", value = config$psym$end_peak$value)
    updateNumericInput(session, "symmetry-symmetry_crit_w", value = coerce_num(config$psym$crit_w_s$value))
    updateCheckboxInput(session, "symmetry-auto_crit_width_symm", value = config$psym$manual_crit_s$value)
    updateCheckboxInput(session, "symmetry-show_widths", value = config$psym$show_widths$value)
    updateSelectInput(session, "symmetry-symmetry_optmet", selected = config$psym$optmet$selected)
    updateNumericInput(session, "symmetry-symmetry_reprs", value = config$psym$reprs$value)
  }, error = function(e) {
    warning(paste("Error updating psym inputs:", e$message))
  })
}

# Helper function to update inputs for perf module
update_perf_inputs <- function(session, config, i18n) {
  tryCatch({
    updateTextInput(session, "performance-res_peaks1_manual", value = config$perf$res$peaks1_manual$value)
    updateTextInput(session, "performance-res_peaks2_manual", value = config$perf$res$peaks2_manual$value)
    updateSelectInput(session, "performance-res_method", selected = config$perf$res$method$selected)
    updateSelectInput(session, "performance-res_t0_mode", selected = config$perf$res$t0_mode$selected)
    updateNumericInput(session, "performance-res_ks_manual", value = coerce_num(config$perf$res$ks_manual$value))
    updateNumericInput(session, "performance-res_ks_peak_index", value = config$perf$res$ks_peak_index$value)
    updateNumericInput(session, "performance-res_crit_w", value = coerce_num(config$perf$res$crit_w_res$value))
    updateCheckboxInput(session, "performance-auto_crit_width_res", value = config$perf$res$manual_crit_res$value)
    # (peak-to-valley ratio and reference peak: files saved before they
    # existed get the defaults)
    defs <- app_default_settings()
    updateTextInput(session, "performance-pv_peaks1_manual", value = setting_or_default(config, c("perf", "pv", "peaks1_manual", "value"), defs))
    updateTextInput(session, "performance-pv_peaks2_manual", value = setting_or_default(config, c("perf", "pv", "peaks2_manual", "value"), defs))
    updateNumericInput(session, "performance-pv_crit_w", value = coerce_num(setting_or_default(config, c("perf", "pv", "crit_w_pv", "value"), defs)))
    updateCheckboxInput(session, "performance-auto_crit_width_pv", value = !isFALSE(setting_or_default(config, c("perf", "pv", "manual_crit_pv", "value"), defs)))

    updateSelectInput(session, "performance-retf_t0_mode", selected = config$perf$retf$t0_mode$selected)
    updateNumericInput(session, "performance-retf_t0_manual", value = coerce_num(config$perf$retf$t0_manual$value))
    updateNumericInput(session, "performance-retf_t0_peak_index", value = config$perf$retf$t0_peak_index$value)
    updateTextInput(session, "performance-retf_peaks_manual", value = config$perf$retf$peaks_manual$value)
    updateNumericInput(session, "performance-retf_crit_w", value = coerce_num(config$perf$retf$crit_w_retf$value))
    updateCheckboxInput(session, "performance-auto_crit_width_retf", value = config$perf$retf$manual_crit_retf$value)
    # (the reference peak is selected once it is one of the peaks: see tab 8)
    ref <- setting_or_default(config, c("perf", "retf", "ref", "selected"), defs) %||% "none"
    ud <- tryCatch(session$userData, error = function(e) NULL)
    if (is.environment(ud) && is.function(ud$perf_set_retf_ref)) ud$perf_set_retf_ref(ref) else
      updateSelectInput(session, "performance-retf_ref", selected = ref)

    updateTextInput(session, "performance-sepf_peaks1_manual", value = config$perf$sepf$peaks1_manual$value)
    updateTextInput(session, "performance-sepf_peaks2_manual", value = config$perf$sepf$peaks2_manual$value)
    updateSelectInput(session, "performance-sepf_t0_mode", selected = config$perf$sepf$t0_mode$selected)
    updateNumericInput(session, "performance-sepf_ks_manual", value = coerce_num(config$perf$sepf$ks_manual$value))
    updateNumericInput(session, "performance-sepf_ks_peak_index", value = config$perf$sepf$ks_peak_index$value)
    updateNumericInput(session, "performance-sepf_crit_w", value = coerce_num(config$perf$sepf$crit_w_sepf$value))
    updateCheckboxInput(session, "performance-auto_crit_width_sepf", value = config$perf$sepf$manual_crit_sepf$value)

    updateSelectInput(session, "performance-tplate_method", selected = setting_or_default(config, c("perf", "tplate", "method", "selected")))
    updateNumericInput(session, "performance-tplate_len", value = config$perf$tplate$len$value)
    updateNumericInput(session, "performance-tplate_dp", value = config$perf$tplate$dp$value)
    updateCheckboxInput(session, "performance-tplate_show_widths", value = config$perf$tplate$show_widths$value)
    updateNumericInput(session, "performance-tplate_crit_w", value = coerce_num(config$perf$tplate$crit_w_tplate$value))
    updateCheckboxInput(session, "performance-auto_crit_width_tplate", value = config$perf$tplate$manual_crit_tplate$value)
    updateNumericInput(session, "performance-tplate_deltap", value = config$perf$tplate$deltap$value)
    updateNumericInput(session, "performance-tplate_visc", value = config$perf$tplate$visc$value)
    updateSelectInput(session, "performance-tplate_t0_mode", selected = config$perf$tplate$t0_mode$selected)
    updateNumericInput(session, "performance-tplate_t0_manual", value = coerce_num(config$perf$tplate$t0_manual$value))
    updateNumericInput(session, "performance-tplate_t0_peak_index", value = config$perf$tplate$t0_peak_index$value)
    updateSelectInput(session, "performance-tplate_imped_met", selected = config$perf$tplate$imped_met$selected)

    updateSelectInput(session, "performance-addmets_which_mets", selected = config$perf$addmets$which_mets$selected)
    updateNumericInput(session, "performance-addmets_t0", value = config$perf$addmets$t0$value)
    updateNumericInput(session, "performance-addmets_len", value = config$perf$addmets$len$value)
    updateNumericInput(session, "performance-addmets_flow", value = config$perf$addmets$flow$value)
    updateNumericInput(session, "performance-addmets_id", value = config$perf$addmets$id$value)
    updateNumericInput(session, "performance-addmets_deltap", value = config$perf$addmets$deltap$value)
    updateNumericInput(session, "performance-addmets_visc", value = config$perf$addmets$visc$value)
    updateNumericInput(session, "performance-addmets_dp", value = config$perf$addmets$dp$value)

    updateSelectInput(session, "performance-visc_which_solv", selected = config$perf$visc$which_solv$selected)
    updateSelectInput(session, "performance-visc_fractype", selected = config$perf$visc$fractype$selected)
    updateNumericInput(session, "performance-visc_temp", value = config$perf$visc$temp$value)
  }, error = function(e) {
    warning(paste("Error updating perf inputs:", e$message))
  })
}

# Helper function to update inputs for rpr module
update_rpr_inputs <- function(session, config, i18n) {
  tryCatch({
    # Note: which_pks is not a direct UI input - it's derived from peak_indices
    updateSelectInput(session, "rep-which_chart", selected = config$rpr$which_chart$selected)
    updateTextInput(session, "rep-pnms", value = config$rpr$pnms)
    updateTextInput(session, "rep-pconcs", value = config$rpr$pcons)
    updateCheckboxInput(session, "rep-add_tpa", value = config$rpr$add_tpa)
    updateCheckboxInput(session, "rep-add_addmets", value = config$rpr$add_addmets)
    updateCheckboxInput(session, "rep-add_asym", value = config$rpr$add_asym)
    # The metrics and their specifications: a value the file holds is kept; a
    # setting the file does not hold gets its default (settings saved before
    # the USP metric existed have no value for it: USP is then ticked, as in a
    # new session, with no specification)
    defs <- app_default_settings()
    specs <- list()
    for (m in c("USP", "TAN", "AH", "S5", "EMG", "As", "Tf", "SN", "NM", "RRT")) {
      specs[[m]] <- as.character(setting_or_default(config, c("rpr", paste0("spec_", m)), defs) %||% "")
      updateCheckboxInput(session, paste0("rep-metric_", m), value = isTRUE(setting_or_default(config, c("rpr", paste0("metric_", m)), defs)))
      updateTextInput(session, paste0("rep-spec_", m), value = specs[[m]])
    }
    # (the Report tab restores a specification typed earlier in the session
    # when its metric is ticked again; the loaded ones replace those)
    ud <- tryCatch(session$userData, error = function(e) NULL)
    if (is.environment(ud) && is.function(ud$rpr_set_spec_stash)) ud$rpr_set_spec_stash(specs)
    updateTextInput(session, "rep-peak_indices", value = config$rpr$peak_indices)
    updateTextAreaInput(session, "rep-tpars_dnum", value = config$rpr$tpars_dnum)
    updateTextAreaInput(session, "rep-tpars_oper", value = config$rpr$tpars_oper)
    updateTextAreaInput(session, "rep-tpars_sn", value = config$rpr$tpars_sn)
    updateTextAreaInput(session, "rep-tpars_pn", value = config$rpr$tpars_pn)
    updateTextAreaInput(session, "rep-tpars_desc", value = config$rpr$tpars_desc)
    updateTextAreaInput(session, "rep-tpars_bn", value = config$rpr$tpars_bn)
    updateTextAreaInput(session, "rep-tpars_mp", value = config$rpr$tpars_mp)
    updateTextAreaInput(session, "rep-tpars_sp", value = config$rpr$tpars_sp)
    updateTextAreaInput(session, "rep-tpars_bp", value = config$rpr$tpars_bp)
    updateTextAreaInput(session, "rep-tpars_flow", value = config$rpr$tpars_flow)
    updateTextAreaInput(session, "rep-tpars_temp", value = config$rpr$tpars_temp)
    updateTextAreaInput(session, "rep-tpars_inj", value = config$rpr$tpars_inj)
    updateTextInput(session, "rep-tpars_unitc", value = config$rpr$tpars_unitc)
    updateSliderInput(session, "rep-asprat", value = config$rpr$asprat)
    updateSliderInput(session, "rep-asprat_tpa", value = config$rpr$asprat_tpa)
    updateNumericInput(session, "rep-fontsize", value = config$rpr$fontsize)
    # an empty report folder (as in the defaults) is the home folder, as at
    # start-up (a file without the entry leaves the folder as it is)
    expath <- config$rpr$expath
    if (!is.null(expath) && (!is.character(expath) || length(expath) != 1 || !nzchar(trimws(expath)))) expath <- as.vector(lcqc_home())
    updateTextInput(session, "rep-expath", value = expath)
  }, error = function(e) {
    warning(paste("Error updating rpr inputs:", e$message))
  })
}

# Helper function to update selected module inputs from a loaded config object
update_selected_inputs <- function(session, config, selected_modules, i18n) {
  tryCatch({
    # Update only the selected modules
    if ("dimp" %in% selected_modules && !is.null(config$dimp)) {
      update_dimp_inputs(session, config, i18n)
    }

    if ("bline" %in% selected_modules && !is.null(config$bline)) {
      update_bline_inputs(session, config, i18n)
    }

    if ("smooth" %in% selected_modules && !is.null(config$smooth)) {
      update_smooth_inputs(session, config, i18n)
    }

    if ("pdet" %in% selected_modules && !is.null(config$pdet)) {
      update_pdet_inputs(session, config, i18n)
    }

    if ("integ" %in% selected_modules && !is.null(config$integ)) {
      update_integ_inputs(session, config, i18n)
    }

    if ("dconv" %in% selected_modules && !is.null(config$dconv)) {
      update_dconv_inputs(session, config, i18n)
    }

    if ("psym" %in% selected_modules && !is.null(config$psym)) {
      update_psym_inputs(session, config, i18n)
    }

    if ("perf" %in% selected_modules && !is.null(config$perf)) {
      update_perf_inputs(session, config, i18n)
    }

    if ("rpr" %in% selected_modules && !is.null(config$rpr)) {
      update_rpr_inputs(session, config, i18n)
    }

  }, error = function(e) {
    shinyalert(i18n$t("Warning"), paste(i18n$t("Could not update all settings. The settings file might be outdated or corrupted. Error:"), e$message), type = "warning")
  })
}

# Legacy function for backward compatibility - updates all inputs
update_all_inputs <- function(session, config, i18n) {
  all_modules <- names(get_module_names())
  update_selected_inputs(session, config, all_modules, i18n)
}


settings_server <- function(id, sync, config, main_input, main_session, i18n) { # Added main_session
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive version of i18n
    i18n_r <- reactive({i18n})

    # Get module names with translations
    module_names <- get_module_names()

    # Store selected modules state (initialize with all selected)
    selected_modules_state <- reactiveVal(names(get_module_names()))

    # Store the last selected import file info to persist across modal opens
    # (fileInput cannot be set programmatically due to browser security)
    stored_import_file <- reactiveVal(NULL)

    # Observe checkbox changes and save state (only when not NULL)
    observeEvent(input$import_modules, {
      selected_modules_state(input$import_modules)
    }, ignoreNULL = TRUE, ignoreInit = TRUE)

    # Select All / Deselect All — bound to the actionButtons in
    # settings_modal_ui.R. Each handler does two things:
    #   1. Update selected_modules_state() so subsequent re-renders
    #      of module_checkboxes (e.g. on language switch) come up
    #      with the correct selection.
    #   2. Call updateCheckboxGroupInput() so the currently visible
    #      checkboxes immediately reflect the change without waiting
    #      for the user to interact.
    # ignoreInit = TRUE prevents firing on first render.
    observeEvent(input$select_all_modules, {
      all_modules <- names(get_module_names())
      selected_modules_state(all_modules)
      updateCheckboxGroupInput(session, "import_modules",
                               selected = all_modules)
    }, ignoreInit = TRUE)

    observeEvent(input$deselect_all_modules, {
      selected_modules_state(character(0))
      updateCheckboxGroupInput(session, "import_modules",
                               selected = character(0))
    }, ignoreInit = TRUE)

    # Store the import file when selected
    observeEvent(input$import_file, {
      if (!is.null(input$import_file)) {
        stored_import_file(input$import_file)
      }
    })

    # Render UI elements
    # JSON upload with stored file indicator ('_ui': an output and an input
    # must not share an HTML id)
    output$import_file_ui <- renderUI({
      stored <- stored_import_file()
      tagList(
        fileInput(ns("import_file"), i18n_r()$t("Choose a method (*.json) or analysis (*.lcqc) file"),
                  multiple = FALSE,
                  accept = c("application/json", ".json", ".lcqc"),
                  buttonLabel = i18n_r()$t("Browse"),
                  placeholder = i18n_r()$t("No file selected")),
        # Show previously selected file if available
        if (!is.null(stored)) {
          tags$div(
            style = "margin-top: -10px; margin-bottom: 10px; padding: 8px; background-color: #e8f5e9; border-radius: 4px; font-size: 13px;",
            icon("file-code", style = "color: #2e7d32; margin-right: 6px;"),
            tags$span(i18n_r()$t("Previously selected: "), style = "color: #555;"),
            tags$strong(stored$name, style = "color: #2e7d32;")
          )
        }
      )
    })

    # The chosen file when it is an analysis (*.lcqc): its header (who saved
    # it, when, which files and steps); NULL for a method file
    import_analysis <- reactive({
      f <- if (!is.null(input$import_file)) input$import_file else stored_import_file()
      if (is.null(f) || !lcqc_is_analysis_file(f$datapath)) return(NULL)
      tryCatch(readRDS(f$datapath)$header, error = function(e) NULL)
    })

    # For an analysis: open it whole, or load only its settings (by module)
    output$import_kind_ui <- renderUI({
      h <- import_analysis()
      if (is.null(h)) return(NULL)
      tr <- function(x) i18n_r()$t(x)
      files <- vapply(h$files, function(f) f$name %||% "?", character(1))
      tagList(
        tags$div(
          style = "padding: 8px; background-color: #e3f2fd; border-radius: 4px; font-size: 13px; margin-bottom: 10px;",
          icon("box-archive", style = "color: #1565c0; margin-right: 6px;"),
          tags$strong(tr("Complete analysis")), tags$br(),
          paste0(tr("Saved"), ": ", h$saved_at %||% "?", " (", h$saved_by %||% "?", ", LCQC ", h$lcqc_version %||% "?", ")"), tags$br(),
          paste0(tr("Chromatogram file"), ": ", if (length(files)) paste(files, collapse = ", ") else "-")
        ),
        radioButtons(ns("import_kind"), label = NULL,
                     choices = setNames(c("open", "settings"),
                                        c(tr("Open the complete analysis (replaces the analysis open now)"),
                                          tr("Load only its settings, for the modules selected below"))),
                     selected = isolate(input$import_kind) %||% "open")
      )
    })

    # Render module checkboxes with translated labels in two columns
    output$module_checkboxes <- renderUI({
      # Create choices with translated pretty names
      choices <- setNames(
        names(module_names),
        sapply(module_names, function(name) i18n_r()$t(name))
      )

      tagList(
        tags$style(HTML(paste0(
          "#", ns("import_modules"), " { column-count: 2; column-gap: 20px; }"
        ))),
        checkboxGroupInput(
          ns("import_modules"),
          label = NULL,
          choices = choices,
          selected = selected_modules_state() # Use stored state
        )
      )
    })

    # Render import buttons with dynamic translation
    output$import_buttons <- renderUI({
      open_analysis <- !is.null(import_analysis()) && !identical(input$import_kind, "settings")
      tags$div(
        style = "display: flex; gap: 10px;",
        if (open_analysis) {
          actionButton(ns("confirm_import"), i18n_r()$t("Open analysis"), class = "btn-primary", icon = icon("folder-open"))
        } else {
          tagList(
            actionButton(ns("confirm_import"), i18n_r()$t("Import"), class = "btn-primary", icon = icon("upload")),
            actionButton(ns("load_defaults"), i18n_r()$t("Load Defaults"), class = "btn-secondary", icon = icon("rotate-left"))
          )
        }
      )
    })

    # Save: the file name follows the choice (method *.json, analysis *.lcqc)
    observeEvent(input$save_what, {
      ext <- if (identical(input$save_what, "analysis")) ".lcqc" else ".json"
      cur <- trimws(input$export_filename %||% "")
      base <- tools::file_path_sans_ext(cur)
      if (!nzchar(base) || base %in% c("lcqc_settings", "lcqc_analysis")) {
        base <- if (identical(input$save_what, "analysis")) "lcqc_analysis" else "lcqc_settings"
      }
      updateTextInput(session, "export_filename", value = paste0(base, ext))
    }, ignoreInit = TRUE)

    output$save_what_info <- renderUI({
      txt <- if (identical(input$save_what, "analysis")) {
        "Everything is saved: the chromatogram file(s), every setting and the results of every step. Opening the file later restores the app exactly as it is now, without the original files."
      } else {
        "Only the settings are saved, to apply them to other chromatograms. Choose the modules when importing."
      }
      tags$p(style = "font-size: 13px; color: #555;", i18n_r()$t(txt))
    })

    # observeEvent(input$confirm_save, {
    #   req(input$save_settings_name)
    #   settings_name <- trimws(input$save_settings_name)
    #   if (settings_name == "") {
    #     shinyalert(i18n$t("Error", "Please provide a name for the settings."), type = "error")
    #     return()
    #   }
    #   filename <- paste0(gsub("[^a-zA-Z0-9_\\-]", "_", settings_name), ".json")
    #   filepath <- file.path(user_settings_dir, filename)
    #   current_settings <- get_current_settings(main_input)
    #
    #   tryCatch({
    #     jsonlite::write_json(current_settings, filepath, pretty = TRUE, auto_unbox = TRUE)
    #     shinyalert(i18n$t("Success!"), paste(i18n$t("Settings saved as"), filename), type = "success")
    #     removeModal()
    #   }, error = function(e) {
    #     shinyalert("Error", paste(i18n$t("Failed to save settings:"), e$message), type = "error")
    #   })
    # })
    #
    # saved_settings_files <- reactive({
    #   list.files(path = user_settings_dir, pattern = "\\.json$", full.names = FALSE)
    # })
    #
    # output$load_settings_selection_ui <- renderUI({
    #   files <- saved_settings_files()
    #   if (length(files) > 0) {
    #     selectInput(session$ns("load_settings_file"), i18n$t("Select Settings"), choices = files)
    #   } else {
    #     p(i18n$t("No saved settings found."))
    #   }
    # })
    #
    # observeEvent(input$confirm_load, {
    #   req(input$load_settings_file)
    #   filepath <- file.path(user_settings_dir, input$load_settings_file)
    #   tryCatch({
    #     loaded_config <- jsonlite::read_json(filepath)
    #     update_all_inputs(main_session, loaded_config) # Use main_session here
    #
    #     # Update status bar
    #     settings_name <- tools::file_path_sans_ext(input$load_settings_file)
    #     sync$settings$name <- settings_name
    #
    #     shinyalert(i18n$t("Success!"), i18n$t("Settings loaded successfully."), type = "success")
    #     removeModal()
    #   }, error = function(e) {
    #     shinyalert("Error", paste(i18n$t("Failed to load settings:"), e$message), type = "error")
    #   })
    # })

    observeEvent(input$confirm_import, {
      # Use current input file if available, otherwise fall back to stored file
      import_file <- if (!is.null(input$import_file)) input$import_file else stored_import_file()

      # Check if a JSON file is selected (current or stored)
      if (is.null(import_file)) {
        shinyalert(
          i18n$t("Warning"),
          i18n$t("Please select a JSON file to import."),
          type = "warning"
        )
        return()
      }

      filepath <- import_file$datapath
      is_analysis <- !is.null(import_analysis())

      # An analysis opened whole: the module choices do not apply
      if (is_analysis && !identical(input$import_kind, "settings")) {
        main_session$userData$lcqc_open_analysis(filepath, import_file$name)
        return()
      }

      # Check if at least one module is selected
      selected_modules <- input$import_modules
      if (is.null(selected_modules) || length(selected_modules) == 0) {
        shinyalert(
          i18n$t("Warning"),
          i18n$t("Please select at least one module to import settings for."),
          type = "warning"
        )
        return()
      }

      tryCatch({
        # (a file of LCQC 1.0.0 or earlier is loaded as it worked then; an
        # analysis holds the method it was made with)
        imported_config <- if (is_analysis) {
          plate_keys_fix(lcqc_analysis_read(filepath)$content$settings)
        } else {
          plate_keys_fix(legacy_method_fix(jsonlite::read_json(filepath)))
        }

        # Only the selected modules the file holds settings for are loaded
        loaded_modules <- modules_in_file(imported_config, selected_modules)
        if (length(loaded_modules) == 0) {
          shinyalert(i18n$t("Error"),
                     i18n$t("The file holds no LCQC settings for the selected modules (it may not be an LCQC method file). Nothing was loaded."),
                     type = "error")
          return()
        }

        # Update only selected modules using main_session
        update_selected_inputs(main_session, imported_config, loaded_modules, i18n)

        # Update status bar
        settings_name <- tools::file_path_sans_ext(basename(import_file$name))
        sync$settings$name <- settings_name

        # Create message showing which modules were imported (and which
        # selected ones the file does not hold)
        mod_names <- function(ms) paste(vapply(ms, function(m) as.character(i18n$t(module_names[[m]])), character(1)), collapse = ", ")
        import_message <- paste(i18n$t("Settings imported successfully for:"), mod_names(loaded_modules))
        missing_modules <- setdiff(selected_modules, loaded_modules)
        if (length(missing_modules)) {
          import_message <- paste0(import_message, ". ", i18n$t("Not in the file (left as they were):"), " ", mod_names(missing_modules))
        }
        # (said only when a module whose settings were changed is loaded, and
        # only for the changes in the modules loaded)
        legacy_note <- legacy_method_note(imported_config, loaded_modules, function(x) as.character(i18n$t(x)))
        plates_note <- plate_keys_note(imported_config, loaded_modules, function(x) as.character(i18n$t(x)))
        if (!is.null(plates_note)) legacy_note <- paste(c(legacy_note, plates_note), collapse = " ")
        legacy <- !is.null(legacy_note)
        if (legacy) import_message <- paste0(import_message, ". ", legacy_note)

        if (legacy || length(missing_modules)) {
          shinyalert(i18n$t("Success!"), import_message, type = "success")
        } else {
          shinyalert(i18n$t("Success!"), import_message, type = "success",
                     timer = 3000, showConfirmButton = FALSE)
        }
        removeModal()
      }, error = function(e) {
        shinyalert(i18n$t("Error"), paste(i18n$t("Failed to import file:"), e$message), type = "error")
      })
    })

    # Load Defaults button observer
    observeEvent(input$load_defaults, {
      # Check if at least one module is selected
      selected_modules <- input$import_modules
      if (is.null(selected_modules) || length(selected_modules) == 0) {
        shinyalert(
          i18n$t("Warning"),
          i18n$t("Please select at least one module to load defaults for."),
          type = "warning"
        )
        return()
      }

      # Path to default settings file
      defaults_filepath <- file.path(system.file("shiny-app", "config", package = "lcqc"), "default_settings.json")

      # Check if defaults file exists
      if (!file.exists(defaults_filepath)) {
        shinyalert(
          i18n$t("Error"),
          i18n$t("Default settings file not found."),
          type = "error"
        )
        return()
      }

      tryCatch({
        default_config <- jsonlite::read_json(defaults_filepath)

        # Update only selected modules using main_session
        update_selected_inputs(main_session, default_config, selected_modules, i18n)

        # Update status bar
        sync$settings$name <- i18n$t("Defaults")

        # Create message showing which modules were reset
        reset_module_names <- sapply(selected_modules, function(m) {
          i18n$t(module_names[[m]])
        })
        reset_message <- paste(
          i18n$t("Default settings loaded for:"),
          paste(reset_module_names, collapse = ", ")
        )

        shinyalert(i18n$t("Success!"), reset_message, type = "success",
                   timer = 3000, showConfirmButton = FALSE)
        removeModal()
      }, error = function(e) {
        shinyalert(i18n$t("Error"), paste(i18n$t("Failed to load default settings:"), e$message), type = "error")
      })
    })

    output$confirm_export <- downloadHandler(
      filename = function() {
        req(input$export_filename)
        ext <- if (identical(input$save_what, "analysis")) "lcqc" else "json"
        paste0(tools::file_path_sans_ext(trimws(input$export_filename)), ".", ext)
      },
      content = function(file) {
        current_settings <- get_current_settings(
          main_input, i18n,
          rt_user = list(shim = isolate(sync$infile$rt_user), csv = isolate(sync$infile$csv_rt_user))
        )
        # the reference peak wanted in tab 8 (kept also before the peaks are detected)
        ud <- tryCatch(main_session$userData, error = function(e) NULL)
        if (is.environment(ud) && is.function(ud$perf_get_retf_ref)) current_settings$perf$retf$ref$selected <- ud$perf_get_retf_ref()
        if (identical(input$save_what, "analysis")) {
          # the complete analysis (utils/session_state.R)
          lcqc_analysis_write(lcqc_analysis_snapshot(main_session, main_input, sync, current_settings), file)
        } else {
          # digits = NA: numbers are saved in full (the default 4 decimals
          # turned e.g. a Peak Area filter of 0.00004 into 0)
          jsonlite::write_json(current_settings, file, pretty = TRUE, auto_unbox = TRUE, digits = NA)
        }
        # Show success notification
        showNotification(
          paste0(if (identical(input$save_what, "analysis")) i18n$t("Analysis saved as ") else i18n$t("Settings exported successfully as "),
                 trimws(input$export_filename)),
          type = "message",
          duration = 5
        )
      }
    )

  })
}
