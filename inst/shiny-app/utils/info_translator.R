#' @title Translate information strings dynamically
#' @description Helper function to translate information strings from lcqc functions
#' while preserving dynamic numeric values. Method names are passed directly from
#' Shiny input objects rather than being extracted from text.
#' @param info_text The original information text string
#' @param i18n The i18n translation object
#' @param methods Named list of method selections from Shiny inputs (optional)
#'        Example: list(symmetry = c("USP Tailing Factor (Tf)", "Asymmetry Factor (As)"),
#'                      tplate = c("Full Width (FW)", "European Pharmacopoeia (EP)"))
#' @return Translated HTML content
#' @keywords internal

translate_info <- function(info_text, i18n, methods = NULL) {

  if (is.null(info_text) || info_text == "") return("")


  # Split into lines
  lines <- strsplit(info_text, "\n")[[1]]
  
  translated_lines <- sapply(lines, function(line) {
    translate_info_line(line, i18n, methods)
  }, USE.NAMES = FALSE)
  
  # Return as HTML paragraphs
  paste0("<p>", translated_lines, "</p>", collapse = "")
}

#' @title Translate a single information line
#' @description Translates individual lines from information strings
#' @param line Single line of text
#' @param i18n The i18n translation object
#' @param methods Named list of method selections from Shiny inputs
#' @return Translated line
#' @keywords internal

translate_info_line <- function(line, i18n, methods = NULL) {
  if (is.null(line) || trimws(line) == "") return("")
 
  # ============================================================
  # CHROM_DETECT / PEAKFIND patterns
  # ============================================================

  # "Target peaks: ..." (detection with a target number of peaks)
  if (startsWith(line, "Target peaks: ")) {
    tl <- translate_target_line(line, i18n)
    if (!is.null(tl)) return(tl)
  }

  # The lines of manual peak edits (lcqc_peak_edit; design/peak_editor_spec.md 4.7)
  if (grepl(peak_edit_info_start, line)) {
    el <- translate_peak_edit_line(line, i18n)
    if (!is.null(el)) return(el)
  }
  
  # "N data points with a missing or infinite time or signal value were removed."
  if (grepl("^[0-9]+ data points with a missing or infinite time or signal value were removed\\.$", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s data points with a missing or infinite time or signal value were removed."), nums[1]))
  }

  # "The detected peak regions covered (almost) the whole chromatogram, so derivative noise was estimated from all data points."
  if (grepl("^The detected peak regions covered \\(almost\\) the whole chromatogram", line)) {
    return(i18n$t("The detected peak regions covered (almost) the whole chromatogram, so derivative noise was estimated from all data points."))
  }

  # "N additional peak region(s) were recovered for derivative threshold calculation."
  if (grepl("^[0-9]+ additional peak region\\(s\\) were recovered", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s additional peak region(s) were recovered for derivative threshold calculation."), nums[1]))
  }

  # "The chromatogram was truncated between RT thresholds: X, Y."
  if (grepl("^The chromatogram was truncated between RT thresholds:", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("The chromatogram was truncated between RT thresholds: %s, %s."), nums[1], nums[2]))
  }
  
  # "Half the minimum inflection point width, X points, was calculated..."
  if (grepl("^Half the minimum inflection point width,", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("Half the minimum inflection point width, %s points, was calculated and later used for width-based peak filtering."), nums[1]))
  }

  # "A second amplitude threshold of X above the local baseline (a running median over Y points) was determined..."
  if (grepl("^A second amplitude threshold of .* above the local baseline", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("A second amplitude threshold of %s above the local baseline (a running median over %s points) was determined in the same way; peak apices above either threshold were accepted."), nums[1], nums[2]))
  }

  # "X peak marker(s) without inflection points of their own were dropped: ..."
  if (grepl("^[0-9]+ peak marker[(]s[)] without inflection points of their own were dropped", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s peak marker(s) without inflection points of their own were dropped: each lies on another peak or does not rise clearly above the noise."), nums[1]))
  }
  
  # "Initial background correction was done via method: X ('Y')."
  if (grepl("^Initial background correction was done via method:", line)) {
    method_name <- info_codes_text(line, "baseline", i18n)
    if (is.null(method_name)) {
      method_name <- if (!is.null(methods$baseline) && length(methods$baseline) > 0) get_method_display_string(methods$baseline, i18n)
                     else i18n$t(extract_method_name_before_paren(line))
    }
    return(sprintf(i18n$t("Initial background correction was done via method: %s."), method_name))
  }
  
  # "No initial baseline correction was applied."
  if (grepl("^No initial baseline correction was applied", line)) {
    return(i18n$t("No initial baseline correction was applied."))
  }
  
  # "The chromatogram signal was smoothed using method: X ('Y') with Z points and W passes (auto-estimated)."
  if (grepl("^The chromatogram signal was smoothed using method:", line)) {
    nums <- extract_numbers(line)
    method_name <- info_codes_text(line, "smooth", i18n)
    if (is.null(method_name)) {
      method_name <- if (!is.null(methods$smooth_signal) && length(methods$smooth_signal) > 0) get_method_display_string(methods$smooth_signal, i18n)
                     else i18n$t(extract_method_name_before_paren(line))
    }
    return(sprintf(i18n$t("The chromatogram signal was smoothed using method: %s with %s points and %s passes."),
                   method_name, nums[1], nums[2]))
  }
  
  # "The chromatogram signal was not smoothed."
  if (grepl("^The chromatogram signal was not smoothed", line)) {
    return(i18n$t("The chromatogram signal was not smoothed."))
  }
  
  # "First and second derivative signals were smoothed using method: X ('Y') with Z points and W passes"
  if (grepl("^First and second derivative signals were smoothed using method:", line)) {
    nums <- extract_numbers(line)
    method_name <- info_codes_text(line, "smooth", i18n)
    if (is.null(method_name)) {
      method_name <- if (!is.null(methods$smooth_deriv) && length(methods$smooth_deriv) > 0) get_method_display_string(methods$smooth_deriv, i18n)
                     else i18n$t(extract_method_name_before_paren(line))
    }
    return(sprintf(i18n$t("First and second derivative signals were smoothed using method: %s with %s points and %s passes."),
                   method_name, nums[1], nums[2]))
  }
  
  # "First and second derivatives were not smoothed."
  if (grepl("^First and second derivatives were not smoothed", line)) {
    return(i18n$t("First and second derivatives were not smoothed."))
  }
  
  # "A signal amplitude threshold was set at X manually."
  if (grepl("^A signal amplitude threshold was set at .* manually", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("A signal amplitude threshold was set at %s manually."), nums[1]))
  }
  
  # "A signal amplitude threshold of X was determined using Y ('Z')."
  if (grepl("^A signal amplitude threshold of .* was determined using", line)) {
    nums <- extract_numbers(line)
    methods_str <- info_codes_text(line, "amp", i18n)
    if (is.null(methods_str)) {
      methods_str <- if (!is.null(methods$amp_thres) && length(methods$amp_thres) > 0) get_method_display_string(methods$amp_thres, i18n)
                     else paste(extract_all_method_codes(line), collapse = ", ")
    }
    return(sprintf(i18n$t("A signal amplitude threshold of %s was determined using %s."), nums[1], methods_str))
  }

  # "Inferior and superior first- (X, Y) and second- (Z, W) derivative thresholds were determined via..."
  if (grepl("^Inferior and superior first-", line)) {
    nums <- extract_numbers(line)
    method_name <- info_codes_text(line, "der", i18n)
    if (is.null(method_name)) {
      method_name <- if (!is.null(methods$der_thres) && length(methods$der_thres) > 0) get_method_display_string(methods$der_thres, i18n)
                     else i18n$t(extract_method_name_via(line))
    }
    return(sprintf(i18n$t("Inferior and superior first- (%s, %s) and second- (%s, %s) derivative thresholds were determined via the %s method."),
                   nums[1], nums[2], nums[3], nums[4], method_name))
  }

  # "Outliers for this procedure were handled via X ('Y') method(s)."
  if (grepl("^Outliers for this procedure were handled via", line)) {
    method_name <- info_codes_text(line, "outlier", i18n)
    if (is.null(method_name)) {
      method_name <- if (!is.null(methods$outlier) && length(methods$outlier) > 0) get_method_display_string(methods$outlier, i18n)
                     else i18n$t(extract_method_name_via(line))
    }
    return(sprintf(i18n$t("Outliers for this procedure were handled via %s method(s)."), method_name))
  }
  
  # "Outlier handling for this procedure was not carried out."
  if (grepl("^Outlier handling for this procedure was not carried out", line)) {
    return(i18n$t("Outlier handling for this procedure was not carried out."))
  }
  
  # "FastChrom baseline correction was carried out with a critical width of X."
  if (grepl("^FastChrom baseline correction was carried out", line)) {
    nums <- extract_numbers(line)
    # Remove any trailing periods from the number (in case of "1." being extracted)
    crit_width <- sub("\\.$", "", nums[1])
    return(sprintf(i18n$t("FastChrom baseline correction was carried out with a critical width of %s."), crit_width))
  }
  
  # "Following peak picking and removal, a total of X peaks were detected:"
  if (grepl("^Following peak picking and removal", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("Following peak picking and removal, a total of %s peaks were detected:"), nums[1]))
  }

  # "Peak heights, S/N ratios and areas used by the filters were measured from the peak's own baseline (...)."
  if (grepl("^Peak heights, S/N ratios and areas used by the filters were measured", line)) {
    return(i18n$t("Peak heights, S/N ratios and areas used by the filters were measured from the baseline of the peak's group of fused peaks (for a baseline-resolved peak, its own baseline)."))
  }

  # "The height (and S/N ratio) of X peaks and the area of Y peaks are not above the baseline they are measured from, ..."
  if (grepl("^The height \\(and S/N ratio\\) of [0-9]+ peaks and the area of [0-9]+ peaks", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("The height (and S/N ratio) of %s peaks and the area of %s peaks are not above the baseline they are measured from, so they could not be measured and are left empty (NA); the height, S/N and area filters never remove a peak for such a value."), nums[1], nums[2]))
  }

  # "S/N ratios were calculated as 2H/h (...). The noise h of X is ... over stretches of Y points without peaks (number of stretches: Z)."
  if (grepl("^S/N ratios were calculated as 2H/h", line)) {
    # (with a blank injection: "..., with h the peak-to-peak range of the blank injection over X widths at half height centred on each peak (USP <621>, Ph. Eur. 2.2.46).")
    if (grepl("range of the blank injection over", line, fixed = TRUE)) {
      win <- sub("^.*range of the blank injection over ([0-9.]+) widths.*$", "\\1", line)
      if (grepl("does not cover the peaks", line, fixed = TRUE))
        return(sprintf(i18n$t("S/N ratios were calculated as 2H/h (H: peak height; h: noise), with h the peak-to-peak range of the blank injection over %s widths at half height centred on each peak (USP <621>, Ph. Eur. 2.2.46); the blank does not cover the peaks (or is flat there), so the S/N ratios are left empty (NA) and the S/N filter is not applied."), win))
      return(sprintf(i18n$t("S/N ratios were calculated as 2H/h (H: peak height; h: noise), with h the peak-to-peak range of the blank injection over %s widths at half height centred on each peak (USP <621>, Ph. Eur. 2.2.46)."), win))
    }
    nums <- extract_numbers(sub("^S/N ratios were calculated as 2H/h", "", line))
    if (grepl(" is one recording step of the unsmoothed signal", line, fixed = TRUE))
      return(sprintf(i18n$t("S/N ratios were calculated as 2H/h (H: peak height; h: noise). The noise h of %s is one recording step of the unsmoothed signal, which is flat over most stretches of %s points without peaks (number of stretches: %s)."), nums[1], nums[2], nums[3]))
    return(sprintf(i18n$t("S/N ratios were calculated as 2H/h (H: peak height; h: noise). The noise h of %s is the median peak-to-peak range of the unsmoothed signal around a straight line, over stretches of %s points without peaks (number of stretches: %s)."), nums[1], nums[2], nums[3]))
  }

  # "The noise h rests on only N stretch(es) of signal without peaks, so the S/N ratios are uncertain."
  if (grepl("^The noise h rests on only [0-9]+ stretch", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("The noise h rests on only %s stretch(es) of signal without peaks, so the S/N ratios are uncertain."), nums[1]))
  }

  # "N peak candidates whose top does not rise above the straight line between their own start and end (...) were merged ... or removed."
  if (grepl("^[0-9]+ peak candidates whose top does not rise above the straight line", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s peak candidates whose top does not rise above the straight line between their own start and end (no real peaks: e.g. a bump without a dent between it and its neighbouring peak, or noise on the flank of a peak) were merged into their neighbouring peak or removed."), nums[1]))
  }

  # "Peaks removed because their top lies below zero signal and their height is not above the noise: N (at retention times a, b). If the baseline lies below zero, apply a baseline correction."
  m <- regmatches(line, regexec("^Peaks removed because their top lies below zero signal and their height is not above the noise: ([0-9]+) \\(at retention times (.*)\\)\\. If the baseline", line))[[1]]
  if (length(m) == 3) {
    return(sprintf(i18n$t("Peaks removed because their top lies below zero signal and their height is not above the noise: %s (at retention times %s). If the baseline lies below zero, apply a baseline correction."), m[2], m[3]))
  }

  # "The noise of the chromatogram could not be estimated (...), so the S/N ratios are left empty (NA) and the S/N filter is not applied."
  if (grepl("^The noise of the chromatogram could not be estimated", line)) {
    return(i18n$t("The noise of the chromatogram could not be estimated (no stretch of at least 10 points without peaks, or no noise there), so the S/N ratios are left empty (NA) and the S/N filter is not applied."))
  }

  # "The inflection points of X round peaks were not found, so their width and area could not be measured ..."
  if (grepl("^The inflection points of [0-9]+ round peaks were not found", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("The inflection points of %s round peaks were not found, so their width and area could not be measured and are left empty (NA); the width and area filters never remove such a peak."), nums[1]))
  }

  # "Peaks removed because their start or end could not be found: N (at retention times a, b)."
  m <- regmatches(line, regexec("^Peaks removed because their start or end could not be found: ([0-9]+) \\(at retention times (.*)\\)\\.$", line))[[1]]
  if (length(m) == 3) {
    return(sprintf(i18n$t("Peaks removed because their start or end could not be found: %s (at retention times %s)."), m[2], m[3]))
  }
  
  # "X baseline-resolved peaks."
  if (grepl("baseline-resolved peaks\\.$", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s baseline-resolved peaks."), nums[1]))
  }
  
  # "X fused peaks."
  if (grepl("fused peaks\\.$", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s fused peaks."), nums[1]))
  }
  
  # "X shoulder peaks."
  if (grepl("shoulder peaks\\.$", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s shoulder peaks."), nums[1]))
  }
  
  # "X round peaks."
  if (grepl("round peaks\\.$", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("%s round peaks."), nums[1]))
  }
  
  # ============================================================
  # CHROM_ASYM patterns
  # ============================================================
  
  # "Asymmetry metric calculation was attempted for X out of Y peaks."
  if (grepl("^Asymmetry metric calculation was attempted for", line)) {
    nums <- extract_numbers(line)
    if (grepl("all of", line)) {
      return(sprintf(i18n$t("Asymmetry metric calculation was attempted for all of %s peaks."), nums[1]))
    } else {
      return(sprintf(i18n$t("Asymmetry metric calculation was attempted for %s out of %s peaks."), nums[1], nums[2]))
    }
  }
  
  # The plate numbers corrected for the instrument, and the gradient peak capacity (chrom_tplate, LCQC 1.5.0)
  if (startsWith(line, "Plate numbers were corrected for the instrument's band broadening (Nc):")) {
    m <- regmatches(line, regexec("extra-column variance ([^ ]+) uL\\^2(, extra-column volume ([^ ]+) uL)?, flow rate ([^ ]+) mL/min\\.$", line))[[1]]
    if (length(m) == 5) {
      if (nzchar(m[3])) {
        return(sprintf(i18n$t("Plate numbers were corrected for the instrument's band broadening (Nc): extra-column variance %s µL², extra-column volume %s µL, flow rate %s mL/min."),
                       m[2], m[4], m[5]))
      }
      return(sprintf(i18n$t("Plate numbers were corrected for the instrument's band broadening (Nc): extra-column variance %s µL², flow rate %s mL/min."),
                     m[2], m[5]))
    }
  }
  if (startsWith(line, "Gradient peak capacity: ")) {
    m <- regmatches(line, regexec("^Gradient peak capacity: (.+) \\(gradient time ([^ ]+) min, ([0-9]+) peaks, mean 4-sigma width ([^ ]+) min\\)\\.$", line))[[1]]
    if (length(m) == 5) {
      pc <- if (identical(m[2], "not available")) i18n$t("not available") else m[2]
      return(sprintf(i18n$t("Gradient peak capacity: %s (gradient time %s min, %s peaks, mean 4-sigma width %s min)."), pc, m[3], m[4], m[5]))
    }
  }

  # "The following methods were used: X ('Y'), Z ('W')."
  if (grepl("^The following methods were used:", line)) {
    # Determine which method type based on available methods
    if (!is.null(methods$symmetry) && length(methods$symmetry) > 0) {
      methods_str <- get_method_display_string(methods$symmetry, i18n, for_sentence = "methods_used")
    } else if (!is.null(methods$tplate) && length(methods$tplate) > 0) {
      methods_str <- get_method_display_string(methods$tplate, i18n, for_sentence = "methods_used")
    } else if (!is.null(methods$resolution) && length(methods$resolution) > 0) {
      methods_str <- get_method_display_string(methods$resolution, i18n, for_sentence = "methods_used")
    } else if (!is.null(methods$icf) && length(methods$icf) > 0) {
      methods_str <- get_method_display_string(methods$icf, i18n, for_sentence = "methods_used")
    } else {
      # Fallback: just extract codes
      codes <- extract_all_method_codes(line)
      methods_str <- paste(codes, collapse = ", ")
    }
    return(sprintf(i18n$t("The following methods were used: %s."), methods_str))
  }
  
  # "Total Peak Analysis (TPA) was carried out on X baseline-resolved peaks out of Y total peaks (or Z baseline-resolved peaks)."
  if (grepl("^Total Peak Analysis \\(TPA\\) was carried out on", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("Total Peak Analysis (TPA) was carried out on %s baseline-resolved peaks out of %s total peaks (or %s baseline-resolved peaks)."),
                   nums[1], nums[2], nums[3]))
  }
  
  # ============================================================
  # CHROM_SKIM / CHROM_ICF patterns
  # ============================================================
  
  # "Baselines for X resolved and Y fused peaks spread across Z groups were determined via the FastChrom algorithm."
  if (grepl("^Baselines for .* resolved and .* fused peaks spread across", line)) {
    nums <- extract_numbers(line)
    return(sprintf(i18n$t("Baselines for %s resolved and %s fused peaks spread across %s groups were determined via the FastChrom algorithm."),
                   nums[1], nums[2], nums[3]))
  }
  
  # "X was selected as the peak skimming method." (for chrom_skim)
  if (grepl("was selected as the peak skimming method\\.$", line)) {
    if (!is.null(methods$skim) && length(methods$skim) > 0) {
      method_name <- get_method_display_string(methods$skim, i18n)
    } else {
      method_name <- sub(" was selected as the peak skimming method\\.$", "", line)
    }
    return(sprintf(i18n$t("%s was selected as the peak skimming method."), i18n$t(method_name)))
  }

  # "X could not be fitted for N peak pair(s) (apex retention times a/b; c/d); a Perpendicular Drop was used for these pairs instead." (chrom_skim)
  skim_fail_rx <- "^(.+) could not be fitted for ([0-9]+) peak pair\\(s\\) \\(apex retention times (.+)\\); a Perpendicular Drop was used for these pairs instead\\.$"
  if (grepl(skim_fail_rx, line)) {
    return(sprintf(i18n$t("%s could not be fitted for %s peak pair(s) (apex retention times %s); a Perpendicular Drop was used for these pairs instead."),
                   i18n$t(sub(skim_fail_rx, "\\1", line)), sub(skim_fail_rx, "\\2", line), sub(skim_fail_rx, "\\3", line)))
  }

  # "N group(s) of more than 5 fused peaks could not be deconvolved (...): 6 peaks at retention times a-b; ..." (chrom_icf)
  icf_limit_rx <- "^([0-9]+) group\\(s\\) of more than 5 fused peaks could not be deconvolved \\(the limit is 5 peaks per group\\) and were integrated without models: (.+)\\.$"
  if (grepl(icf_limit_rx, line)) {
    item_rx <- "^([0-9]+) peaks at retention times (.+)-([^-]+)$"
    items <- strsplit(sub(icf_limit_rx, "\\2", line), "; ", fixed = TRUE)[[1]]
    items <- vapply(items, function(it) if (grepl(item_rx, it)) sprintf(i18n$t("%1$s peaks at retention times %2$s-%3$s"), sub(item_rx, "\\1", it),
                                                                       sub(item_rx, "\\2", it), sub(item_rx, "\\3", it)) else it, character(1), USE.NAMES = FALSE)
    return(sprintf(i18n$t("%s group(s) of more than 5 fused peaks could not be deconvolved (the limit is 5 peaks per group) and were integrated without models: %s."),
                   sub(icf_limit_rx, "\\1", line), paste(items, collapse = "; ")))
  }

  # "N peak group(s) had no plausible model fit (...) and were integrated by Perpendicular Drop: 2 peaks at retention times a-b; 1 peak at ..." (chrom_icf)
  icf_nofit_rx <- "^([0-9]+) peak group\\(s\\) had no plausible model fit \\(a modelled peak had its maximum outside the peak or less than a tenth of its area\\) and were integrated by Perpendicular Drop: (.+)\\.$"
  if (grepl(icf_nofit_rx, line)) {
    item_rx <- "^([0-9]+) peaks at retention times (.+)-([^-]+)$"
    item1_rx <- "^(1) peak at retention times (.+)-([^-]+)$"
    items <- strsplit(sub(icf_nofit_rx, "\\2", line), "; ", fixed = TRUE)[[1]]
    items <- vapply(items, function(it) {
      if (grepl(item_rx, it)) sprintf(i18n$t("%1$s peaks at retention times %2$s-%3$s"), sub(item_rx, "\\1", it), sub(item_rx, "\\2", it), sub(item_rx, "\\3", it))
      else if (grepl(item1_rx, it)) sprintf(i18n$t("%1$s peak at retention times %2$s-%3$s"), sub(item1_rx, "\\1", it), sub(item1_rx, "\\2", it), sub(item1_rx, "\\3", it))
      else it
    }, character(1), USE.NAMES = FALSE)
    return(sprintf(i18n$t("%s peak group(s) had no plausible model fit (a modelled peak had its maximum outside the peak or less than a tenth of its area) and were integrated by Perpendicular Drop: %s."),
                   sub(icf_nofit_rx, "\\1", line), paste(items, collapse = "; ")))
  }

  # "N peak group(s) were not selected for deconvolution and were integrated without models: 2 peaks at retention times a-b; ..." (chrom_icf(peaks = ))
  icf_unsel_rx <- "^([0-9]+) peak group\\(s\\) were not selected for deconvolution and were integrated without models: (.+)\\.$"
  if (grepl(icf_unsel_rx, line)) {
    item_rx <- "^([0-9]+) peaks at retention times (.+)-([^-]+)$"
    item1_rx <- "^(1) peak at retention times (.+)-([^-]+)$"
    items <- strsplit(sub(icf_unsel_rx, "\\2", line), "; ", fixed = TRUE)[[1]]
    items <- vapply(items, function(it) {
      if (grepl(item_rx, it)) sprintf(i18n$t("%1$s peaks at retention times %2$s-%3$s"), sub(item_rx, "\\1", it), sub(item_rx, "\\2", it), sub(item_rx, "\\3", it))
      else if (grepl(item1_rx, it)) sprintf(i18n$t("%1$s peak at retention times %2$s-%3$s"), sub(item1_rx, "\\1", it), sub(item1_rx, "\\2", it), sub(item1_rx, "\\3", it))
      else it
    }, character(1), USE.NAMES = FALSE)
    return(sprintf(i18n$t("%s peak group(s) were not selected for deconvolution and were integrated without models: %s."),
                   sub(icf_unsel_rx, "\\1", line), paste(items, collapse = "; ")))
  }

  # "The following Non-Linear Least-Squares Curve Fitting model(s) was/were applied: X ('Y')."
  if (grepl("^The following Non-Linear Least-Squares Curve Fitting model", line)) {
    if (!is.null(methods$icf) && length(methods$icf) > 0) {
      methods_str <- get_method_display_string(methods$icf, i18n, for_sentence = "models_applied")
    } else {
      codes <- extract_all_method_codes(line)
      methods_str <- paste(codes, collapse = ", ")
    }
    return(sprintf(i18n$t("The following Non-Linear Least-Squares Curve Fitting model(s) was/were applied: %s."), methods_str))
  }
  
  # "Baseline-resolved peak modeling was carried out." / "Baseline-resolved peak modeling was NOT carried out."
  if (grepl("^Baseline-resolved peak modeling was", line)) {
    if (grepl("NOT", line)) {
      return(i18n$t("Baseline-resolved peak modeling was NOT carried out."))
    } else {
      return(i18n$t("Baseline-resolved peak modeling was carried out."))
    }
  }
  
  # "A critical width equal to X was used for baseline adjustment in the peak regions."
  if (grepl("^A critical width equal to", line)) {
    if (grepl("smallest inflection point distance", line)) {
      return(i18n$t("A critical width equal to the smallest inflection point distance was used for baseline adjustment in the peak regions."))
    } else {
      nums <- extract_numbers(line)
      return(sprintf(i18n$t("A critical width equal to %s was used for baseline adjustment in the peak regions."), nums[1]))
    }
  }
  
  # "The Skim-Valley Ratio ('skim') and Dyson (Parent-to-Child Peak Ratio; 'dyson') criteria were set at X and Y, respectively."
  if (grepl("^The Skim-Valley Ratio", line)) {
    nums <- extract_numbers(line)
    # (an empty criterion is written as NA; keep the two values in their places)
    vals <- regmatches(line, regexec("were set at (.+) and (.+), respectively\\.$", line))[[1]]
    if (length(vals) == 3) nums <- vals[2:3]
    # Remove code references in parentheses for cleaner output
    return(sprintf(i18n$t("The Skim-Valley Ratio and Dyson (Parent-to-Child Peak Ratio) criteria were set at %s and %s, respectively."),
                   nums[1], nums[2]))
  }

  # "An empty (NA) skim criterion was not applied." (chrom_skim)
  if (line == "An empty (NA) skim criterion was not applied.") return(i18n$t(line))
  
  # "Peaks were integrated using the Trapezoidal Rule."
  if (grepl("^Peaks were integrated using the Trapezoidal Rule", line)) {
    return(i18n$t("Peaks were integrated using the Trapezoidal Rule."))
  }
  
  # ============================================================
  # CHROM_TPLATE patterns
  # ============================================================
  
  # "Theoretical Plate number calculation was attempted for X out of Y peaks."
  if (grepl("^Theoretical Plate number calculation was attempted for", line)) {
    nums <- extract_numbers(line)
    if (grepl("all of", line)) {
      return(sprintf(i18n$t("Theoretical Plate number calculation was attempted for all of %s peaks."), nums[1]))
    } else {
      return(sprintf(i18n$t("Theoretical Plate number calculation was attempted for %s out of %s peaks."), nums[1], nums[2]))
    }
  }
  
  # "Dead time was not determined/provided." (checked first: it does not
  # start like the lines below)
  if (grepl("^Dead time was not determined", line)) {
    return(i18n$t("Dead time was not determined/provided."))
  }

  # "Dead time was equal to the retention time of peak X (Y min)." / "Dead time was equal to X min."
  if (grepl("^Dead time was equal to", line)) {
    if (grepl("retention time of peak", line)) {
      nums <- extract_numbers(line)
      return(sprintf(i18n$t("Dead time was equal to the retention time of peak %s (%s %s)."), 
                     nums[1], nums[2], i18n$t("min")))
    } else if (grepl("not determined", line)) {
      return(i18n$t("Dead time was not determined/provided."))
    } else {
      nums <- extract_numbers(line)
      return(sprintf(i18n$t("Dead time was equal to %s %s."), nums[1], i18n$t("min")))
    }
  }
  
  # "The following additional parameters were provided: X (Y unit), Z (W unit)."
  # May also have " Peak areas were also provided." appended
  if (grepl("^The following additional parameters were provided:", line)) {
    # Check if "Peak areas were also provided" is appended
    has_peak_areas <- grepl("Peak areas were also provided", line)
    
    # Extract just the parameters part
    params_line <- line
    if (has_peak_areas) {
      params_line <- sub("\\.?\\s*Peak areas were also provided\\.?", "", line)
    }
    
    params_str <- sub("^The following additional parameters were provided: ", "", params_line)
    params_str <- sub("\\.$", "", params_str)
    params <- strsplit(params_str, ", ")[[1]]
    
    translated_params <- sapply(params, function(p) {
      match <- regmatches(p, regexec("^([^(]+) \\(([0-9.]+) ([^)]+)\\)$", p))[[1]]
      if (length(match) == 4) {
        # Translate both parameter name and unit
        sprintf("%s (%s %s)", i18n$t(trimws(match[2])), match[3], i18n$t(trimws(match[4])))
      } else {
        # Try simpler pattern without value
        match2 <- regmatches(p, regexec("^([^(]+) \\(([^)]+)\\)$", p))[[1]]
        if (length(match2) == 3) {
          sprintf("%s (%s)", i18n$t(trimws(match2[2])), i18n$t(trimws(match2[3])))
        } else {
          p
        }
      }
    })
    
    result <- sprintf(i18n$t("The following additional parameters were provided: %s."),
                   paste(translated_params, collapse = ", "))
    
    # Append translated "Peak areas were also provided" if it was in original
    if (has_peak_areas) {
      result <- paste(result, i18n$t("Peak areas were also provided."))
    }
    
    return(result)
  }
  
  # "Peak areas were also provided." - can appear alone or appended to parameter line
  if (grepl("Peak areas were also provided", line)) {
    # Check if this is standalone or part of a larger line
    if (trimws(line) == "Peak areas were also provided.") {
      return(i18n$t("Peak areas were also provided."))
    }
    # If it's part of another line (e.g., after parameters), it will be handled
    # by the parameter parsing below
  }
  
  # "Height Equivalents to a Theoretical Plate (HETP) and reduced plate heights (h) were calculated."
  if (grepl("^Height Equivalents to a Theoretical Plate", line)) {
    return(i18n$t("Height Equivalents to a Theoretical Plate (HETP) and reduced plate heights (h) were calculated."))
  }
  
  # "Separation Impedance (E) was calculated."
  if (grepl("^Separation Impedance \\(E\\) was calculated", line)) {
    return(i18n$t("Separation Impedance (E) was calculated."))
  }
  
  # ============================================================
  # CHROM_RES patterns
  # ============================================================
  
  # "No tangent width (NA) for peak(s) 3, 5 (no inflection point on one side); 7 (tangents that do not meet the baseline)." (chrom_tplate, chrom_res)
  line <- sub("^No USP tangent width", "No tangent width", line)  # (the wording of LCQC 1.1 and earlier)
  tan_na_rx <- "^No tangent width \\(NA\\) for peak\\(s\\) (.+)\\.$"
  if (grepl(tan_na_rx, line)) {
    item_rx <- "^(.+) \\((no inflection point on one side|tangents that do not meet the baseline)\\)$"
    items <- strsplit(sub(tan_na_rx, "\\1", line), "; ", fixed = TRUE)[[1]]
    items <- vapply(items, function(it) if (grepl(item_rx, it)) paste0(sub(item_rx, "\\1", it), " (", i18n$t(sub(item_rx, "\\2", it)), ")") else it,
                    character(1), USE.NAMES = FALSE)
    return(sprintf(i18n$t("No tangent width (NA) for peak(s) %s."), paste(items, collapse = "; ")))
  }

  # "Resolution was calculated via the X ('Y') methods."
  if (grepl("^Resolution was calculated via the", line)) {
    if (!is.null(methods$resolution) && length(methods$resolution) > 0) {
      # Check if "All" is selected
      all_patterns <- c("All", "All Available", "all", "all available")
      has_all <- any(tolower(methods$resolution) %in% tolower(all_patterns))
      
      if (has_all) {
        # Use sentence without "the" for grammatical correctness
        return(i18n$t("Resolution was calculated via all available methods."))
      } else {
        methods_str <- get_method_display_string(methods$resolution, i18n)
        return(sprintf(i18n$t("Resolution was calculated via the %s methods."), methods_str))
      }
    } else {
      codes <- extract_all_method_codes(line)
      methods_str <- paste(codes, collapse = ", ")
      return(sprintf(i18n$t("Resolution was calculated via the %s methods."), methods_str))
    }
  }
  
  # ============================================================
  # CHROM_RETF patterns
  # ============================================================
  
  # "Retention factors (k) were calculated for X out of Y peaks (1 peak used for t0 estimation)."
  if (grepl("^Retention factors \\(k\\) were calculated for", line)) {
    nums <- extract_numbers(line)
    if (grepl("1 peak used for t0 estimation", line)) {
      return(sprintf(i18n$t("Retention factors (k) were calculated for %s out of %s peaks (1 peak used for t0 estimation)."),
                     nums[1], nums[2]))
    } else {
      return(sprintf(i18n$t("Retention factors (k) were calculated for %s out of %s peaks."), nums[1], nums[2]))
    }
  }

  # "Relative retention was calculated against the reference peak X[ (Name)] (Y min): r = ... (USP <621>, Ph. Eur. 2.2.46, JP 2.00)."
  # (the first value is the peak number with its name, if the peak has one)
  rel_rx <- "^Relative retention was calculated against the reference peak ([0-9]+)(.*) \\(([-0-9.eE]+) min\\): r = \\(tR - tM\\)/\\(tRst - tM\\) and the unadjusted rG = tR/tRst \\(USP <621>, Ph\\. Eur\\. 2\\.2\\.46, JP 2\\.00\\)\\.$"
  if (grepl(rel_rx, line)) {
    return(sprintf(i18n$t("Relative retention was calculated against the reference peak %s (%s min): r = (tR - tM)/(tRst - tM) and the unadjusted rG = tR/tRst (USP <621>, Ph. Eur. 2.2.46, JP 2.00)."),
                   paste0(sub(rel_rx, "\\1", line), sub(rel_rx, "\\2", line)), sub(rel_rx, "\\3", line)))
  }

  # ============================================================
  # CHROM_PV patterns
  # ============================================================

  # "Peak-to-valley ratios (p/v = Hp/Hv; ...) were calculated for X out of Y peak pair(s). Hp is ..."
  pv_rx <- "^Peak-to-valley ratios \\(p/v = Hp/Hv; USP <621>, Ph\\. Eur\\. 2\\.2\\.46, JP 2\\.00\\) were calculated for ([0-9]+) out of ([0-9]+) peak pair\\(s\\)\\. Hp is the height of the minor \\(smaller\\) peak of the pair and Hv the height of the lowest point of the signal between the two apices, both above the baseline of the peaks' group\\.$"
  if (grepl(pv_rx, line)) {
    return(sprintf(i18n$t("Peak-to-valley ratios (p/v = Hp/Hv; USP <621>, Ph. Eur. 2.2.46, JP 2.00) were calculated for %s out of %s peak pair(s). Hp is the height of the minor (smaller) peak of the pair and Hv the height of the lowest point of the signal between the two apices, both above the baseline of the peaks' group."),
                   sub(pv_rx, "\\1", line), sub(pv_rx, "\\2", line)))
  }
  # "The following peak pair(s) are baseline-resolved, so the peak-to-valley ratio does not apply (NA): 1-2, 3-4."
  pv_res_rx <- "^The following peak pair\\(s\\) are baseline-resolved, so the peak-to-valley ratio does not apply \\(NA\\): (.+)\\.$"
  if (grepl(pv_res_rx, line)) {
    return(sprintf(i18n$t("The following peak pair(s) are baseline-resolved, so the peak-to-valley ratio does not apply (NA): %s."),
                   sub(pv_res_rx, "\\1", line)))
  }
  # "The following peak pair(s) are in separate peak groups whose baselines meet at the valley between them, so they count as ... (NA): 2-3."
  pv_split_rx <- "^The following peak pair\\(s\\) are in separate peak groups whose baselines meet at the valley between them, so they count as baseline-separated and the peak-to-valley ratio does not apply \\(NA\\): (.+)\\.$"
  if (grepl(pv_split_rx, line)) {
    return(sprintf(i18n$t("The following peak pair(s) are in separate peak groups whose baselines meet at the valley between them, so they count as baseline-separated and the peak-to-valley ratio does not apply (NA): %s."),
                   sub(pv_split_rx, "\\1", line)))
  }
  # "The minor peak of the following peak pair(s) has no height above the baseline, so the ratio is left empty (NA): 1-2."
  pv_noht_rx <- "^The minor peak of the following peak pair\\(s\\) has no height above the baseline, so the ratio is left empty \\(NA\\): (.+)\\.$"
  if (grepl(pv_noht_rx, line)) {
    return(sprintf(i18n$t("The minor peak of the following peak pair(s) has no height above the baseline, so the ratio is left empty (NA): %s."),
                   sub(pv_noht_rx, "\\1", line)))
  }
  
  # ============================================================
  # CHROM_ADDMETS patterns
  # ============================================================
  
  # "The following parameters were provided for column performance calculations: X (Y unit), Z (W unit)."
  if (grepl("^The following parameters were provided for column performance calculations:", line)) {
    params_str <- sub("^The following parameters were provided for column performance calculations: ", "", line)
    params_str <- sub("\\.$", "", params_str)
    params <- strsplit(params_str, ", ")[[1]]
    
    translated_params <- sapply(params, function(p) {
      # Pattern: "Parameter Name (value unit)"
      match <- regmatches(p, regexec("^([^(]+) \\(([0-9.]+) ([^)]+)\\)$", p))[[1]]
      if (length(match) == 4) {
        sprintf("%s (%s %s)", i18n$t(trimws(match[2])), match[3], i18n$t(trimws(match[4])))
      } else {
        # Try pattern without numeric value
        match2 <- regmatches(p, regexec("^([^(]+) \\(([^)]+)\\)$", p))[[1]]
        if (length(match2) == 3) {
          sprintf("%s (%s)", i18n$t(trimws(match2[2])), i18n$t(trimws(match2[3])))
        } else {
          p
        }
      }
    })
    
    return(sprintf(i18n$t("The following parameters were provided for column performance calculations: %s."),
                   paste(translated_params, collapse = ", ")))
  }
  
  # ============================================================
  # CHROM_VISC patterns
  # ============================================================
  
  # "Dynamic viscosity was calculated for the single component/mixture: X ('Y'), Z ('W') at T degC."
  if (grepl("^Dynamic viscosity was calculated for the", line)) {
    temp <- extract_numbers(line)
    temp <- temp[length(temp)] # Last number is temperature
    
    if (grepl("single component", line)) {
      if (!is.null(methods$visc_solvents) && length(methods$visc_solvents) > 0) {
        comp_name <- translate_once(methods$visc_solvents[1], i18n)
      } else {
        comp_name <- extract_component_name(line)
      }
      return(sprintf(i18n$t("Dynamic viscosity was calculated for the single component: %s at %s degC."),
                     comp_name, temp))
    } else {
      if (!is.null(methods$visc_solvents) && length(methods$visc_solvents) > 0) {
        comp_translated <- paste(translate_once(methods$visc_solvents, i18n), collapse = ", ")
      } else {
        codes <- extract_all_method_codes(line)
        comp_translated <- paste(codes, collapse = ", ")
      }
      return(sprintf(i18n$t("Dynamic viscosity was calculated for the mixture: %s at %s degC."),
                     comp_translated, temp))
    }
  }
  
  # "Viscosities of pure components were calculated via the Vogel equation."
  if (grepl("^Viscosities of pure components were calculated via the Vogel equation", line)) {
    return(i18n$t("Viscosities of pure components were calculated via the Vogel equation."))
  }
  
  # "Densities were similarly calculated via the DIPPR105 equation."
  if (grepl("^Densities were similarly calculated via the DIPPR105 equation", line)) {
    return(i18n$t("Densities were similarly calculated via the DIPPR105 equation."))
  }
  
  # "Finally, the Linear Blend Rule was used to obtain mixture viscosity."
  if (grepl("^Finally, the Linear Blend Rule was used to obtain mixture viscosity", line)) {
    return(i18n$t("Finally, the Linear Blend Rule was used to obtain mixture viscosity."))
  }
  
  # "Volume/Mass/Mol fraction(s) of X, Y was/were specified for Z (respectively)."
  if (grepl("fraction\\(s\\) of .* was/were specified for", line)) {
    frac_type <- if (grepl("^Volume", line)) "Volume" else if (grepl("^Mass", line)) "Mass" else "Mol"
    
    # Extract fractions (numbers between "of" and "was/were")
    frac_part <- sub(".*fraction\\(s\\) of\\s+", "", line)
    frac_part <- sub("\\s+was/were.*", "", frac_part)
    fracs <- strsplit(frac_part, ",\\s*")[[1]]
    # Round each parsed fraction to 5 d.p. so the summary text shows
    # "0.33333" rather than R's full double-precision representation
    # ("0.333333333333333"). Strip trailing zeros for clean display.
    fracs <- vapply(fracs, function(v) {
      x <- suppressWarnings(as.numeric(v))
      if (is.na(x)) return(v)
      out <- formatC(round(x, 5), format = "f", digits = 5)
      sub("\\.?0+$", "", out)  # strip trailing zeros after the decimal
    }, character(1))
    
    # Get component names from input or extract from line
    if (!is.null(methods$visc_solvents) && length(methods$visc_solvents) > 0) {
      comp_names <- paste(translate_once(methods$visc_solvents, i18n), collapse = ", ")
      num_components <- length(methods$visc_solvents)
    } else {
      comp_part <- sub(".*specified for\\s+", "", line)
      comp_part <- sub("\\s*\\(respectively\\).*", "", comp_part)
      comp_part <- sub("\\.$", "", comp_part)
      comp_names <- comp_part
      num_components <- length(strsplit(comp_names, ",\\s*")[[1]])
    }
    
    # Only add "respectively" if more than one component
    if (num_components > 1) {
      return(sprintf(i18n$t("%s fraction(s) of %s was/were specified for %s, respectively."),
                     i18n$t(frac_type), paste(fracs, collapse = ", "), comp_names))
    } else {
      return(sprintf(i18n$t("%s fraction of %s was specified for %s."),
                     i18n$t(frac_type), paste(fracs, collapse = ", "), comp_names))
    }
  }
  
  # ============================================================
  # Fallback: return original line if no pattern matches
  # ============================================================
  return(line)
}

# ============================================================
# Detection with a target number of peaks (chrom_detect(npeaks = ))
# ============================================================

# The sentences of the information text about the target number of peaks: a
# pattern for each (its groups are the values) and the translation key (the
# English sentence with %s for the values, in the same order)
target_info_patterns <- list(
  list(rx = "^Target peaks: the ([^ ]+) largest of ([^ ]+) candidate peaks, ranked by their area above the straight line between their own start and end, were kept \\(at retention times (.*)\\); ([^ ]+) were merged into a neighbouring peak and ([^ ]+) were returned to the baseline\\.$",
       key = "Target peaks: the %s largest of %s candidate peaks, ranked by their area above the straight line between their own start and end, were kept (at retention times %s); %s were merged into a neighbouring peak and %s were returned to the baseline."),
  list(rx = "^Target peaks: the ([^ ]+) largest of ([^ ]+) candidate peaks, ranked by their height above the straight line between their own start and end, were kept \\(at retention times (.*)\\); ([^ ]+) were merged into a neighbouring peak and ([^ ]+) were returned to the baseline\\.$",
       key = "Target peaks: the %s largest of %s candidate peaks, ranked by their height above the straight line between their own start and end, were kept (at retention times %s); %s were merged into a neighbouring peak and %s were returned to the baseline."),
  list(rx = "^Target peaks: the kept peaks at retention times (.+) are fused with peaks of similar height, so their ranking area was measured above the straight line under these peaks together, divided at the valleys between them\\.$",
       key = "Target peaks: the kept peaks at retention times %s are fused with peaks of similar height, so their ranking area was measured above the straight line under these peaks together, divided at the valleys between them."),
  list(rx = "^Target peaks: the kept peaks at retention times (.+) ride on the tail or front of a larger peak, so their ranking area was measured above an exponential skim of that peak's flank\\.$",
       key = "Target peaks: the kept peaks at retention times %s ride on the tail or front of a larger peak, so their ranking area was measured above an exponential skim of that peak's flank."),
  list(rx = "^Target peaks: the heights, areas and S/N ratios in the peak table are measured again from the baseline of each peak's group, so their order can differ from the ranking order\\.$",
       key = "Target peaks: the heights, areas and S/N ratios in the peak table are measured again from the baseline of each peak's group, so their order can differ from the ranking order."),
  list(rx = "^Target peaks: only ([^ ]+) candidate peaks were found, fewer than the target of ([^ ,]+), so all of them were kept\\.$",
       key = "Target peaks: only %s candidate peaks were found, fewer than the target of %s, so all of them were kept."),
  list(rx = "^Target peaks: the smallest kept peak \\(at ([^)]+)\\) and the largest removed candidate \\(at ([^)]+)\\) are of similar size \\(ratio ([^)]+)\\); check the result, or use Manual Peak Filtering\\.$",
       key = "Target peaks: the smallest kept peak (at %s) and the largest removed candidate (at %s) are of similar size (ratio %s); check the result, or use Manual Peak Filtering."),
  list(rx = "^Target peaks: no candidate reached an S/N ratio of ([^ ]+) above the straight line between its own start and end, so the largest candidates were kept regardless\\.$",
       key = "Target peaks: no candidate reached an S/N ratio of %s above the straight line between its own start and end, so the largest candidates were kept regardless."),
  list(rx = "^Target peaks: the candidates fall into ([^ ]+) clearly larger peaks and smaller ones; check the target number of peaks \\(([^)]+)\\)\\.$",
       key = "Target peaks: the candidates fall into %s clearly larger peaks and smaller ones; check the target number of peaks (%s)."),
  list(rx = "^Target peaks: all ([^ ]+) candidate peaks are of similar size, with no clear drop between them; check the target number of peaks \\(([^)]+)\\)\\.$",
       key = "Target peaks: all %s candidate peaks are of similar size, with no clear drop between them; check the target number of peaks (%s)."),
  list(rx = "^Target peaks: ranking by the other measure \\(height instead of area, or area instead of height\\) would have kept the peaks at retention times (.+) instead of those at (.+)\\.$",
       key = "Target peaks: ranking by the other measure (height instead of area, or area instead of height) would have kept the peaks at retention times %s instead of those at %s."),
  list(rx = "^Target peaks: the kept peak at (.+) starts or ends at the edge of the selected time range; widen the time range if it is cut off\\.$",
       key = "Target peaks: the kept peak at %s starts or ends at the edge of the selected time range; widen the time range if it is cut off."),
  list(rx = "^Target peaks: the kept peak at (.+) has a dip below the baseline next to it, as a solvent front or system peak has; if it is not a compound of the mixture, start the time range after it or remove it with Manual Peak Filtering\\.$",
       key = "Target peaks: the kept peak at %s has a dip below the baseline next to it, as a solvent front or system peak has; if it is not a compound of the mixture, start the time range after it or remove it with Manual Peak Filtering."),
  list(rx = "^Target peaks: ([^ ]+) removed candidate peaks could not be merged into a neighbouring peak \\(at retention times (.*)\\), so their group was split there\\.$",
       key = "Target peaks: %s removed candidate peaks could not be merged into a neighbouring peak (at retention times %s), so their group was split there."),
  list(rx = "^Target peaks: the detection found only ([^ ]+) candidate peaks above the detection floor, fewer than the target of ([^ ,]+), so detection was repeated with peak bunching switched off\\.$",
       key = "Target peaks: the detection found only %s candidate peaks above the detection floor, fewer than the target of %s, so detection was repeated with peak bunching switched off."),
  list(rx = "^Target peaks: the detection found only ([^ ]+) candidate peaks above the detection floor, fewer than the target of ([^ ,]+), so detection was repeated with peak bunching switched off and sensitivity values of ([^ ,]+), ([^ ]+) and ([^ ]+)\\.$",
       key = "Target peaks: the detection found only %s candidate peaks above the detection floor, fewer than the target of %s, so detection was repeated with peak bunching switched off and sensitivity values of %s, %s and %s."),
  list(rx = "^Target peaks: the repeated detection, with ([^ ]+) candidate peaks above the detection floor, was used\\.$",
       key = "Target peaks: the repeated detection, with %s candidate peaks above the detection floor, was used."),
  list(rx = "^Target peaks: the repeated detection found ([^ ]+) candidate peaks above the detection floor, no more than the first, so the first detection was used\\.$",
       key = "Target peaks: the repeated detection found %s candidate peaks above the detection floor, no more than the first, so the first detection was used."),
  list(rx = "^Target peaks: no candidate peak could be ranked \\(none has a measurable area above the straight line between its own start and end\\), so no peaks were removed for the target\\.$",
       key = "Target peaks: no candidate peak could be ranked (none has a measurable area above the straight line between its own start and end), so no peaks were removed for the target."),
  list(rx = "^Target peaks: ([^ ]+) peak names were given but ([^ ]+) peaks were kept, so the names were not added\\.$",
       key = "Target peaks: %s peak names were given but %s peaks were kept, so the names were not added."),
  list(rx = "^Target peaks: the peak table holds ([^ ]+) peaks, but ([^ ]+) were selected; check the result\\.$",
       key = "Target peaks: the peak table holds %s peaks, but %s were selected; check the result.")
)

#' @title Translate a sentence about the target number of peaks
#' @description The sentences chrom_detect() writes when it keeps a target
#'   number of peaks ("Target peaks: ..."), translated with their values.
#' @param line Single line of text
#' @param i18n The i18n translation object
#' @return The translated line, or NULL when the line is not one of them
#' @keywords internal
translate_target_line <- function(line, i18n) {
  for (p in target_info_patterns) {
    m <- regmatches(line, regexec(p$rx, line))[[1]]
    if (length(m)) return(do.call(sprintf, c(list(as.character(i18n$t(p$key))), as.list(m[-1]))))
  }
  NULL
}

# ============================================================
# Manual peak edits (lcqc_peak_edit(), R/peak_edit.R; design/peak_editor_spec.md 4.7)
# ============================================================

# The sentences lcqc_peak_edit() adds to the information of an edited result (and lcqc_peak_edit_text() returns, one per edit): a
# pattern for each (its groups are the values: times in minutes, counts, a peak type, an S/N ratio) and the translation key (the
# English sentence with %s for the values, in the same order). The values are kept as they are written.
peak_edit_info_start <- "^(Manual peak edits: |After manual edits: |Peak at |Peaks at |Peak added by hand at |Boundary between the peaks at |Groups joined: |The S/N ratio of |Deleting or merging peaks )"
peak_edit_info_patterns <- list(
  list(rx = "^Manual peak edits: ([^ ]+)\\. They were applied after the detection; the peak filters and the target number of peaks were not applied again\\.$",
       key = "Manual peak edits: %s. They were applied after the detection; the peak filters and the target number of peaks were not applied again."),
  list(rx = "^After manual edits: ([^ ]+) peaks \\(B: ([^ ,]+), F: ([^ ,]+), S: ([^ ,]+), R: ([^ )]+)\\)\\.$",
       key = "After manual edits: %s peaks (B: %s, F: %s, S: %s, R: %s)."),
  list(rx = "^Peak at ([^ ]+) min: start moved from ([^ ]+) to ([^ ]+) min\\.$",
       key = "Peak at %s min: start moved from %s to %s min."),
  list(rx = "^Peak at ([^ ]+) min: end moved from ([^ ]+) to ([^ ]+) min\\.$",
       key = "Peak at %s min: end moved from %s to %s min."),
  list(rx = "^Boundary between the peaks at ([^ ]+) and ([^ ]+) min moved from ([^ ]+) to ([^ ]+) min\\.$",
       key = "Boundary between the peaks at %s and %s min moved from %s to %s min."),
  list(rx = "^Peaks at ([^ ]+) and ([^ ]+) min given separate baselines at ([^ ]+) min\\.$",
       key = "Peaks at %s and %s min given separate baselines at %s min."),
  list(rx = "^Groups joined: the peaks at ([^ ]+) and ([^ ]+) min now share a baseline from ([^ ]+) min\\.$",
       key = "Groups joined: the peaks at %s and %s min now share a baseline from %s min."),
  list(rx = "^Peak at ([^ ]+) min merged into the peak at ([^ ]+) min\\.$",
       key = "Peak at %s min merged into the peak at %s min."),
  list(rx = "^Peak at ([^ ]+) min deleted; its range is now baseline\\.$",
       key = "Peak at %s min deleted; its range is now baseline."),
  list(rx = "^Peak at ([^ ]+) min split at ([^ ]+) min; the new peak has its top at ([^ ]+) min \\(type ([^ )]+)\\)\\.$",
       key = "Peak at %s min split at %s min; the new peak has its top at %s min (type %s)."),
  list(rx = "^Peak added by hand at ([^ ]+) min \\(from ([^ ]+) to ([^ ]+) min, type ([^ ,]+), S/N ([^ )]+)\\)\\.$",
       key = "Peak added by hand at %s min (from %s to %s min, type %s, S/N %s)."),
  list(rx = "^The S/N ratio of ([^ ]+) edited peaks could not be measured \\(the noise of the detection is not known\\)\\.$",
       key = "The S/N ratio of %s edited peaks could not be measured (the noise of the detection is not known)."),
  list(rx = "^Deleting or merging peaks can change the automatic critical width of the integration \\(the smallest inflection-point width\\)\\.$",
       key = "Deleting or merging peaks can change the automatic critical width of the integration (the smallest inflection-point width).")
)

# Translates a sentence about manual peak edits (the sentences of lcqc_peak_edit(): the information of an edited result, one per
# edit, and the counts) with its values. 'line': one line of text; 'i18n': the translator. Returns the translated line, or NULL
# when the line is not one of them.
translate_peak_edit_line <- function(line, i18n) {
  n_s <- function(s) sum(gregexpr("%s", s, fixed = TRUE)[[1]] > 0)
  for (p in peak_edit_info_patterns) {
    m <- regmatches(line, regexec(p$rx, line))[[1]]
    if (length(m)) {
      key <- as.character(i18n$t(p$key))
      # (a translation that lost a value falls back to the English sentence)
      if (length(key) != 1 || is.na(key) || n_s(key) != length(m) - 1L) key <- p$key
      if (length(m) == 1L) return(key)
      return(do.call(sprintf, c(list(gsub("%(?!s)", "%%", key, perl = TRUE)), as.list(m[-1]))))
    }
  }
  NULL
}

# ============================================================
# Helper extraction functions (simplified - just extract codes/numbers)
# ============================================================

#' Extract all numbers from a string (a number in e-notation, e.g. 1e+05, is
#' kept whole and written out in full: 100000)
extract_numbers <- function(text) {
  nums <- regmatches(text, gregexpr("-?[0-9]+\\.?[0-9]*([eE][-+]?[0-9]+)?", text))[[1]]
  # e-notation is kept whole; it is written out in full (1e+05 -> 100000)
  # unless that would give a long run of zeros (tiny or huge numbers)
  sci <- which(grepl("[eE]", nums))
  for (i in sci) {
    x <- as.numeric(nums[i])
    if (is.finite(x) && (x == 0 || (abs(x) >= 1e-6 && abs(x) < 1e15))) {
      nums[i] <- format(x, scientific = FALSE, digits = 15, trim = TRUE)
    }
  }
  return(nums)
}

# Names of the methods lcqc writes in its information text as ('code'), by
# kind of method; the names are translation keys (those of the dropdowns of
# the tabs, or of the sentence where a dropdown name would not read well)
info_method_names <- list(
  baseline = c(als = "Iterative Asymmetric Least Squares (ALS)", chang = "Chang's method",
               isrea = "Iterative Smoothing-Splines with Root Error Adjustment (ISREA)",
               poly = "Modified Polynomial Fit (ModPolyFit)"),
  smooth = c(rect = "Rectangular", tri = "Triangular", sg_quad = "Savitzky-Golay (Quadratic)",
             sg_quart = "Savitzky-Golay (Quartic)"),
  amp = c(quant = "Simple Quantiles", diff = "Relative Differences", zscore = "Z-scores"),
  der = c(ncore = "noise-core", zscore = "z-score", vaz = "Vaz et al. (2016)"),
  outlier = c(all = "inter-quartile range, quantile, and standard deviation", iqr = "inter-quartile range",
              quant = "quantile", sd = "standard deviation")
)

# The translated names of the methods coded in 'line' as ('code'), joined by
# ', '; NULL when the line holds no code or one that is not known
info_codes_text <- function(line, kind, i18n) {
  codes <- extract_all_method_codes(line)
  nm <- unname(info_method_names[[kind]][codes])
  if (!length(codes) || anyNA(nm)) return(NULL)
  paste(vapply(nm, function(x) as.character(i18n$t(x)), character(1)), collapse = ", ")
}

#' Extract method code from parentheses like ('code')
extract_method_code <- function(text) {
  match <- regmatches(text, regexec("\\('([^']+)'\\)", text))[[1]]
  if (length(match) >= 2) {
    return(match[2])
  }
  return("")
}

#' Extract all method codes from a line (for lines with multiple methods)
extract_all_method_codes <- function(text) {
  matches <- gregexpr("\\('([^']+)'\\)", text)
  matched_strings <- regmatches(text, matches)[[1]]
  
  sapply(matched_strings, function(m) {
    code <- sub("\\('", "", m)
    code <- sub("'\\)", "", code)
    code
  }, USE.NAMES = FALSE)
}

#' Extract method name that appears before ('code') pattern after "method:"
extract_method_name_before_paren <- function(text) {
  # Match text between "method: " and " ('"
  match <- regmatches(text, regexec("method:\\s*([^(]+)\\s*\\('", text))[[1]]
  if (length(match) >= 2) {
    return(trimws(match[2]))
  }
  return("")
}

#' Extract method name that appears after "via" or "via the"
extract_method_name_via <- function(text) {
  match <- regmatches(text, regexec("via\\s+(?:the\\s+)?([^(]+)\\s*\\('", text))[[1]]
  if (length(match) >= 2) {
    return(trimws(match[2]))
  }
  return("")
}

#' Extract component name for viscosity (single component)
extract_component_name <- function(text) {
  match <- regmatches(text, regexec("component:\\s*([^(]+)\\s*\\('", text))[[1]]
  if (length(match) >= 2) {
    return(trimws(match[2]))
  }
  return("")
}

# ============================================================
# Helper function to get method display names from Shiny selectInput
# ============================================================

#' Get selected method names from a selectInput choices reactive
#' @param input_value The current value(s) from input$selectInput (the codes)
#' @param choices_reactive The reactive that returns the named choices vector
#' @return Character vector of display names for the selected values
#' @examples
#' # In server:
#' # selected_names <- get_selected_names(input$symmetry_method, symm_choices())
get_selected_names <- function(input_value, choices_reactive) {
  if (is.null(input_value) || length(input_value) == 0) return(character(0))
  
  # choices_reactive is a named vector where names = display names, values = codes
  # We need to reverse lookup: find names where values match input_value
  selected_names <- names(choices_reactive)[choices_reactive %in% input_value]
  return(selected_names)
}

#' Format method names for display in sentences
#' @param method_names Character vector of method display names
#' @param i18n The i18n translation object
#' @param for_sentence Type of sentence context for handling "All" cases
#' @return Formatted string for insertion into translated sentence
get_method_display_string <- function(method_names, i18n, for_sentence = NULL) {
  if (is.null(method_names) || length(method_names) == 0) return("")
  
  # Check for "All" or "All Available" selections
  all_patterns <- c("All", "All Available", "all", "all available",
                    i18n$t("All"), i18n$t("All Available"))
  
  has_all <- any(tolower(method_names) %in% tolower(all_patterns))
  
  if (has_all) {
    # Return appropriate phrase based on context
    if (!is.null(for_sentence)) {
      if (for_sentence == "methods_used") {
        return(i18n$t("all available methods"))
      } else if (for_sentence == "models_applied") {
        return(i18n$t("all available models"))
      } else if (for_sentence == "resolution") {
        return(i18n$t("all available"))
      }
    }
    return(i18n$t("all available methods"))
  }
  
  # Translate each method name and join with comma (names that are already
  # translated, e.g. 'Avrupa Farmakopesi (EP)', are kept as they are)
  paste(translate_once(method_names, i18n), collapse = ", ")
}

#' @title Translate names only once
#' @description Names taken from the app's (already translated) choices, e.g.
#' the solvents of tab 8 or the selected methods, are kept as they are; only
#' English keys of the dictionary are translated. Translating a translated
#' name again would give a "translation does not exist" warning.
#' @param x Character vector of names.
#' @param i18n Translator object.
#' @return Character vector of names in the current language.
translate_once <- function(x, i18n) {
  keys <- tryCatch(rownames(i18n$get_translations()), error = function(e) NULL)
  vapply(as.character(x), function(m) {
    if (is.null(keys) || m %in% keys) i18n$t(m) else m
  }, character(1), USE.NAMES = FALSE)
}

#' @title Information line about manually excluded peaks
#' @description The line added to the 'information' of an integration or
#' deconvolution whose results leave out the peaks excluded with Manual Peak
#' Filtering. It is written to the export (in English, like the rest of the
#' information); the app's Summary shows its own, translated note instead (see
#' strip_excluded_info).
#' @param excl The IDs of the excluded peaks
#' @return A character string
#' @keywords internal
excluded_info_line <- function(excl) {
  paste0("Peaks excluded manually (included in the counts above, left out of the results): ",
         paste(sort(unique(excl)), collapse = ", "), ".")
}

#' @title Remove the excluded-peaks line from an information text
#' @param info_text An information text that may end with excluded_info_line()
#' @return The text without that line
#' @keywords internal
strip_excluded_info <- function(info_text) {
  if (is.null(info_text)) return(info_text)
  gsub("\n?Peaks excluded manually \\(included in the counts above, left out of the results\\): [0-9, ]+\\.", "", info_text)
}
