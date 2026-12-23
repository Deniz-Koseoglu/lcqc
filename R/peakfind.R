#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: A single workflow to identify peak maxima, valleys, and shoulders
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title A workflow to identify baseline-resolved, fused, shoulder, and round chromatographic peaks
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' This function forms a complete workflow for peak identification and uses various component functions (consult the \strong{See Also} section).
#'
#' @param marks Initial peak markers from \strong{original unsmoothed} data output from function \code{\link{markmerge}}.
#' @param smooth_marks (\strong{Optional}) initial peak markers from \strong{smoothed} data output from function \code{\link{markmerge}}.
#' @param rtime A \code{numeric} vector of retention time data.
#' @param sig A \code{numeric} vector of chromatographic signal data.
#' @param fder,sder First and second derivative data as \code{numeric} vectors. Must be of equal length to \code{rtime} and \code{sig}.
#' @param max_w The maximum smooth width (in point indices). Set to 10 where a lower value is given.
#' @param liftoff,touchdown Single \code{numeric} parameters (between 0 and 100) required by the ApexTrack algorithm (see \code{\link{apexbnds}}).
#' @param sig_thres Signal amplitude limit (threshold) for peak detection (see \code{chrom_amplim}).
#' @param fd_thres,sd_thres Both are \code{numeric} vectors of length 2 containing the first and second derivative peak detection thresholds
#' (see \code{\link{chrom_derlims}}).
#' @param min_ht Minimum peak height (\code{numeric}; column \code{pk_ht} of the results). Peaks of lower height are removed. Defaults to \code{NA} (no filter applied).
#' Heights are measured as in Empower and the pharmacopoeias: from the baseline of the peak's group (cluster) of fused peaks, whatever the
#' peak type (a baseline-resolved peak is a group of its own), not from zero signal and not from the valley next to a fused peak. That baseline
#' is the straight line from the group's start to its end, drawn under the (smoothed) signal \code{sig}: where the signal dips below that line,
#' e.g. on a drifting signal, it runs through those lowest points instead. The height is the value of \code{ht_sig} (unsmoothed) at the top
#' minus that baseline. A shoulder or round peak whose top does not rise above it gets an \code{NA} height (and S/N ratio) and is never removed
#' by the height or S/N filter. A baseline-resolved or fused candidate whose top does not rise above the straight line between its own start
#' and end is no real peak (a bump without a dent between it and its neighbour: a candidate without a top of its own that shows such a dent is typed a shoulder, "S", instead; noise on the flank of a peak; a sag on a drifting signal): it is always merged into
#' the neighbouring peak it shares a boundary with, or else removed, also when no filter is set (the \code{information} says how many). Peaks whose top lies below zero signal and whose height is not above the
#' noise h (S/N not above 2) are removed too (the \code{information} lists them); a real peak is kept whatever the signal level. The filters use the values (and the peak types and groups) found before the later clean-up of the detection
#' (the take-over of a removed neighbour's boundary and the removal of peaks whose start or end could not be found); the heights, S/N ratios
#' and areas in the results are measured again once the boundaries and groups are final.
#' @param w_rej Inflection point width peak \strong{post}-filtering criterion (\code{numeric}). Defaults to \code{NA}. As for \code{pa_rej},
#' a peak without both inflection points fails it, unless it is a round peak.
#' @param pa_rej Peak \strong{post}-filtering criterion for inflection point peak area (\code{numeric}; column \code{top_pa}: the area between
#' the inflection points only, above the group baseline (see \code{min_ht}), in units of \code{ht_sig} times \code{rtime}). Defaults to \code{NA}. An area that is not above that baseline (e.g.
#' inflection points far out on a drifting signal) is \code{NA} and never removes the peak; a peak whose two inflection points could not both
#' be found (also \code{NA}) counts as failing the filter, unless it is a round peak (type R, before the filters): round peaks mostly have
#' no inflection points, so their width and area cannot be measured, and the width and area filters never remove them.
#' @param sn_rej Minimum signal-to-noise ratio (S/N, column \code{sn_ratio}), calculated as in the European Pharmacopoeia and the USP:
#' S/N = 2H/h, with H the peak height above the baseline of its group (see \code{min_ht}) and h the peak-to-peak noise of \code{noise_sig} outside the peaks
#' (see \code{\link{noise_calc}}). Defaults to \code{NA}. When the noise cannot be estimated, the S/N ratios are \code{NA} and this
#' filter is not applied (the \code{information} says so).
#' @param rej_logic Logic (a vector of length 2: for \code{min_ht} and \code{sn_rej}, and for \code{w_rej} and \code{pa_rej}) to use for peak filtering via \code{w_rej}, \code{pa_rej}, \code{min_ht}, and/or \code{sn_rej}. One of \code{"OR"} or \code{"AND"}. See \code{\link{rej_filter}} for more information.
#' @param bnch A \code{logical} indicating whether peak bunching should be detected and mitigated (see \code{\link{detect_bunch}}).
#' @param fchrom Either \code{NA} (default) or a \code{numeric} value of critical width to use for FastChrom baseline correction.
#' Applies to resolved peaks only. See \code{\link{fastchrom_bline}} for details.
#' @param noise_sig The \strong{unsmoothed} signal from which the noise of the S/N ratio is estimated (\code{numeric}, of equal
#' length to \code{sig}; defaults to \code{sig}). \code{\link{chrom_detect}} passes the signal before baseline correction and smoothing:
#' baseline correction can set the signal under the baseline to zero, which would cut the noise.
#' @param fd_noise Noise level of \code{fder} (its median absolute deviation over the trace): the lowest ApexTrack Liftoff/Touchdown
#' slope-difference threshold, at most 1 % of a peak's own slope difference at the inflection point (see \code{\link{apexbnds}}).
#' Defaults to 0 (no floor).
#' @param ht_sig The \strong{unsmoothed} signal after baseline correction from which peak heights and areas are measured (\code{numeric},
#' of equal length to \code{sig}; defaults to \code{sig}). Smoothing lowers the tops of narrow peaks.
#' @param blank,sn_win The blank injection (a \code{data.frame} of time and signal, or \code{NULL}) and the noise window in widths at
#' half height for the S/N ratios, as in \code{\link{chrom_detect}}.
#' @param refine_infs A \code{logical} indicating whether detected inflection points should be refined to be as close as possible to their Gaussian theoretical values
#' (see \code{\link{inf_refine}}).
#' @param npeaks Target number of peaks (Target Peaks mode): \code{NA} (default; no target) or a whole number. Of the candidates that
#' survive the filters, the \code{npeaks} largest are kept, ranked by their area (or height, see \code{npeaks_by}) above the straight
#' line between their own start and end on \code{sig} (fused candidates next to one of similar own height, with a clear valley
#' between them: the area above the line under them together, divided at the valleys, when larger). Only candidates with a start and an end, a measurable area of their own, at
#' least 5 points and an S/N ratio of their own height of at least \code{tp_minsn} are ranked (without a noise estimate: at least 1 %
#' of the tallest own height; when no candidate reaches the floor, all measurable ones are ranked). The others are removed: a shoulder,
#' fused or round one is merged into the kept peak it shares a boundary with when it is minor and its outer boundary lies lower (as
#' for the filters), a baseline-resolved one is returned to the baseline. When no candidate can be ranked, none is removed for the
#' target. The \code{information} explains the selection (lines starting with "Target peaks:").
#' @param npeaks_by The ranking measure of \code{npeaks}: \code{"area"} (default) or \code{"height"}.
#' @param tp_minsn The S/N floor of \code{npeaks} (S/N = 2H/h of a candidate's own height H above the straight line between its own
#' start and end, with the noise h of the S/N ratios). Defaults to 3 (detection limit); \code{NA} switches the floor off.
#'
#' @return A list of length 3 containing the following elements:
#' \describe{
#' \item{results}{A \code{data.frame} of peak groups, peak types (\code{ptype}), peak boundary types (\code{lb_type}, and \code{rb_type}),
#' and extent markers (as data indices) with their corresponding retention times. Markers include second derivative-based maxima (\code{_dermax}),
#' signal maxima (\code{_sigmax}), final maxima (\code{_finmax}), start and end boundaries (\code{_starts} and \code{_ends}),
#' inflection points (\code{_linf} and \code{_rinf}), and upslope points (\code{_lups} and \code{_rups}).
#' Various peak metrics used for filtering (e.g. via \code{\link{rej_filter}}) are also included, such as the peak area (\code{"top_pa"}),
#' peak height (\code{"pk_ht"}), inflection point width (\code{"inf_wd"}), and S/N ratio (\code{"sn_ratio"}), measured once the peak boundaries are final
#' (see \code{min_ht} and \code{pa_rej}; \code{NA} where a value could not be measured).}
#' \item{information}{A \code{character} string summarising information about the number and type(s) of detected peaks.}
#' \item{target}{\code{NULL} when \code{npeaks} is \code{NA}; otherwise a \code{list} with the \code{summary} of the
#' Target Peaks selection and the \code{candidates} table (see \code{Target_Peaks} in \code{\link{chrom_detect}}).}
#' }
#' @seealso \code{\link{chrom_detect}}, \code{\link{markmerge}}, \code{\link{sdmin_infchk}}, \code{\link{detect_bunch}}, \code{\link{noise_calc}},
#' \code{\link{rej_filter}}, \code{\link{det_infs}}, \code{\link{base_raw}}, \code{\link{find_fused}}, \code{\link{base_fused}}, \code{\link{find_shld}},
#' \code{\link{ptype_class}}, \code{\link{corresp}}, \code{\link{grp_pks}}, \code{\link{inf_refine}}, \code{\link{find_ups}}, \code{\link{fastchrom_bline}}
#'
#' @keywords internal
#'
#' @importFrom stats na.omit
peakfind <- function(marks, smooth_marks = NA, rtime, sig, fder, sder, max_w = NA, liftoff = 0, touchdown = 0.1, sig_thres, fd_thres, sd_thres,
                     min_ht = NA, w_rej = NA, pa_rej = NA, sn_rej = NA, rej_logic = rep("OR",2), bnch = TRUE, refine_infs = TRUE, fchrom = NA, noise_sig = sig, fd_noise = 0, ht_sig = sig,
                     blank = NULL, sn_win = 5, npeaks = NA, npeaks_by = "area", tp_minsn = 3) { #fder and sder denote SMOOTHED first and second derivatives

  #Preliminary checks
  if(length(fchrom) != 1 || is.na(fchrom)) fchrom <- 0
  if(!identical(fchrom, "auto") && is.na(suppressWarnings(as.numeric(fchrom)))) stop("Argument 'fchrom' must be NA, 'auto' or a number!")

  #Merge original and smoothed peak markers (when both are available)
  fin <- markmerge(marks = marks, smooth_marks = smooth_marks, max_w = max_w, minsim = 3)

  #Extract peak marker variables (COMPLIANT)
  sdmin <- fin[["SD_minima"]]
  sdmax <- fin[["SD_maxima"]]
  sdcross <- fin[["SD_downcr"]]
  sdupcross <- fin[["SD_upcr"]]
  fdmin <- fin[["FD_minima"]]
  fdmax <- fin[["FD_maxima"]]
  fdcross <- fin[["FD_downcr"]]
  fdupcross <- fin[["FD_upcr"]]
  sigmin <- fin[["sig_minima"]]
  sigmax <- fin[["sig_maxima"]]

  #Extract peak marker variables (NON-COMPLIANT) - no further filtering operations are carried out on these
  #These markers are to be used only in a select few scenarios where standard operations fail
  sdmin_nc <- fin[["SD_minima_nc"]]
  sdmax_nc <- fin[["SD_maxima_nc"]]
  sdcross_nc <- fin[["SD_downcr_nc"]]
  sdupcross_nc <- fin[["SD_upcr_nc"]]
  fdmin_nc <- fin[["FD_minima_nc"]]
  fdmax_nc <- fin[["FD_maxima_nc"]]
  fdcross_nc <- fin[["FD_downcr_nc"]]
  fdupcross_nc <- fin[["FD_upcr_nc"]]
  sigmin_nc <- fin[["sig_minima_nc"]]
  sigmax_nc <- fin[["sig_maxima_nc"]]

  #Create vector to store information about function output
  information <- c()

  #Detect matching points that reinforce a specific conclusion
  #Carry out starting checks on SD minima (peak markers)
  #Reject sdmin which don't have at least one inflection point as their top 1 closest peak marker on either side AND don't have a corresponding sigmax (sometimes occurs with round peaks)
  sdmin <- sdmin_infchk(sdmin, sigmax, fin, sig = sig)
  if(!is.null(attr(sdmin, "dropped"))) {
    information <- paste0(information, "\n", attr(sdmin, "dropped"), " peak marker(s) without inflection points of their own were dropped: each lies on another peak or does not rise clearly above the noise.")
    attr(sdmin, "dropped") <- NULL
  }

  #Detect sdmin 'bunching': candidates closer than a limit ('max_w'-based, at least 10 points) are merged into the tallest
  #one, unless they each have their own signal maximum with a real valley between them
  if(bnch) sdmin <- detect_bunch(sdmin, sigmax, max_w, sig = sig)

  #No candidate peak apices at all: say so plainly (the filters below would otherwise blame the height/S/N criteria)
  if(length(sdmin)==0) .detect_stop(paste0("No peaks were found above the detection thresholds in the selected data. ",
                                            "Try a wider retention time range or lower peak detection sensitivity values."))

  #(The noise of the S/N ratio is estimated, and the height and S/N filters are applied, further below, once the peak boundaries are known: both are measured from
  #the baseline of the peak's group, not from zero signal, so that a signal offset does not inflate them)

  #Retrieve inflection points of the remaining peaks
  pinfs <- det_infs(sig, sdmin, sdcross, sdupcross, sdcross_nc, sdupcross_nc)
  linfs <- pinfs[["left"]]
  rinfs <- pinfs[["right"]]

  #Merge adjacent SD minima with complementary inflection points (one has left NA, other has right NA)
  #This handles broad peaks with multiple SD minima that represent a single peak
  merged <- merge_compl_infs(sdmin, linfs, rinfs, sig)
  sdmin <- merged[["sdmin"]]
  linfs <- merged[["linfs"]]
  rinfs <- merged[["rinfs"]]
  pinfs[["left"]] <- linfs
  pinfs[["right"]] <- rinfs

  #Derive raw first estimates of baseline-resolved peak boundary locations (via ApexTrack). Markers with a top and both inflection
  #points of their own get them (base_raw); a shoulder or round marker merged into its neighbour below may become one of them,
  #and ApexTrack is then run again (at most twice), so that it is not left without a start or an end
  bf_set <- function() sdmin[!is.na(linfs) & !is.na(rinfs) & !is.na(.own_max(sdmin, sigmax, linfs, rinfs, sig))]
  for(pass in 1:3) {
    #Every peak's start and end come from the Liftoff % and Touchdown % set by the user (ApexTrack preliminary baselines)
    apex_raw <- base_raw(rtime, sig, fder, sder, pinfs, sdmin, sigmax, fdcross, fdcross_nc, liftoff = liftoff, touchdown = touchdown,
                        noise = fd_noise)
    if(length(sdmin)>1) {
      #Find fused boundaries by detecting intersecting ApexTrack baselines
      fused_res <- find_fused(apex_raw, rtime, sdmax, sigmin)

      if(!any(is.na(fused_res[["bounds"]]))) {
        fused_bnds <- fused_res[["bounds"]]
        fused_inds <- fused_res[["peak_inds"]]
        #Fuse the crossing lines and expand via ApexTrack (group thresholds from the inflection points of its first and last peak)
        bline_bnds <- base_fused(fused_bnds, fused_inds, apex_raw[["starts"]], apex_raw[["ends"]], rtime, sig, fder, sder, liftoff, touchdown,
                                 thr = apex_raw[["thr"]])
        base_str <- bline_bnds[["starts"]]
        base_end <- bline_bnds[["ends"]]
        #Valley drop lines at the lowest point above the final group baseline (not where the preliminary baselines cross)
        fused_bnds <- .valley_drop(fused_bnds, apex_raw[["initial"]][fused_inds, "str_r"], apex_raw[["initial"]][fused_inds, "end_r"], base_str, base_end, sig)
      } else {
        fused_bnds <- NA
        base_str <- apex_raw[["starts"]]
        base_end <- apex_raw[["ends"]]
        names(base_str) <- names(base_end) <- rep("B", length(base_str))
      }

      #A shoulder or round peak is only split off its neighbour when the signal between them shows a real dent (.weak_shld):
      #markers without one (e.g. derivative wiggles on the front of a large fronting peak) are merged into their neighbour, which
      #then spans the inflection points of both (so that its top is found between them)
      bf_old <- bf_set()
      repeat {
        mrg <- .weak_shld(na.omit(c(base_str, base_end, fused_bnds)), sdmin, sder, sig, .own_max(sdmin, sigmax, linfs, rinfs, sig))
        if(length(mrg) == 0) break
        drop <- mrg[1]; keep <- mrg[2]
        linfs[keep] <- suppressWarnings(min(linfs[c(drop, keep)], na.rm = TRUE)); rinfs[keep] <- suppressWarnings(max(rinfs[c(drop, keep)], na.rm = TRUE))
        linfs[!is.finite(linfs)] <- NA; rinfs[!is.finite(rinfs)] <- NA
        sdmin <- sdmin[-drop]; linfs <- linfs[-drop]; rinfs <- rinfs[-drop]
      }

      #A merged marker that now has a top and inflection points of its own was not given ApexTrack boundaries above: run it again
      if(pass < 3 && !identical(bf_set(), bf_old)) { pinfs <- list(left = linfs, right = rinfs); next }

      #Detect shoulder and round boundaries
      sr_bnds <- find_shld(na.omit(c(base_str,base_end, fused_bnds)), c(linfs, rinfs), sdmin, sdmax, fder, sder, fd_thres, sd_thres)
    } else {
      cat("\nNo fused or shoulder/round peak detection was attempted since only one peak is present!")
      base_str <- apex_raw[["starts"]]
      base_end <- apex_raw[["ends"]]
      names(base_str) <- names(base_end) <- rep("B", length(base_str))
      fused_bnds <- sr_bnds <- NA
    }
    break
  }

  #Optionally carry out additional baseline correction using FastChrom to adjust baseline-resolved peak boundaries.
  # 'auto': the narrowest inflection-point width of the detected peaks (as in dtprep()), at least 1 point
  if(identical(fchrom, "auto")) {
    infw <- rinfs - linfs
    infw <- infw[is.finite(infw) & infw > 0]
    fchrom <- if(length(infw)) max(1, round(min(infw))) else 1
  }
  fchrom <- as.numeric(fchrom)
  if(fchrom>0) {
    information <- paste0(information, "\nFastChrom baseline correction was carried out with a critical width of ", fchrom, ".")

    #The FastChrom baselines are forced through points that lie below the straight start-end baselines; a peak (group)
    #then starts and ends where its signal rises above that baseline, so its outer boundaries move inwards accordingly
    fchrom_res <- tryCatch(fastchrom_bline(sig = sig, starts = base_str, ends = base_end,
                                           crit_w = fchrom, for_plot = FALSE)[["peaklims"]], error = function(e) NULL)
    if(!is.null(fchrom_res) && length(fchrom_res[["starts"]]) == length(base_str) && length(fchrom_res[["ends"]]) == length(base_end) &&
       all(is.finite(c(fchrom_res[["starts"]], fchrom_res[["ends"]])))) {
      #A boundary only ever moves inwards, and never onto or past the outermost inflection point (or, without one, the
      #apex) of its region: a boundary inside a peak's inflection points would leave the peak without a valid type
      new_str <- pmax(base_str, fchrom_res[["starts"]])
      new_end <- pmin(base_end, fchrom_res[["ends"]])
      all_marks_fc <- unique(na.omit(c(base_str, base_end, fused_bnds, sr_bnds)))
      for(r in seq_along(base_str)) {
        inr <- which(sdmin > base_str[r] & sdmin < base_end[r])
        if(length(inr) == 0) { new_str[r] <- base_str[r]; new_end[r] <- base_end[r]; next }
        lim_l <- suppressWarnings(min(c(linfs[inr], sdmin[inr]), na.rm = TRUE))
        lim_r <- suppressWarnings(max(c(rinfs[inr], sdmin[inr]), na.rm = TRUE))
        if(new_str[r] >= lim_l) new_str[r] <- base_str[r]
        if(new_end[r] <= lim_r) new_end[r] <- base_end[r]
        #A boundary that is also the nearest boundary of a peak OUTSIDE the region (touching or overlapping regions, or a
        #shared fused/shoulder boundary) is left as it is: moving it would hand that peak another, more distant boundary,
        #so that peak would get wider instead
        if(new_end[r] != base_end[r]) {
          nxt <- suppressWarnings(min(all_marks_fc[all_marks_fc > base_end[r]]))
          if(any(sdmin > base_end[r] & sdmin < nxt)) new_end[r] <- base_end[r]
        }
        if(new_str[r] != base_str[r]) {
          prv <- suppressWarnings(max(all_marks_fc[all_marks_fc < base_str[r]]))
          if(any(sdmin < base_str[r] & sdmin > prv)) new_str[r] <- base_str[r]
        }
      }
      base_str <- setNames(new_str, names(base_str))
      base_end <- setNames(new_end, names(base_end))
    }
  }

  #Combine all peaks boundaries into one vector
  all_bnds <- c(base_str, base_end, fused_bnds, sr_bnds)
  all_bnds <- sort(all_bnds[!is.na(all_bnds) & !duplicated(all_bnds)])
  #Signal maximum (top) of each peak: the tallest one between its inflection points (NA for shoulder and round peaks)
  sig_pind <- .own_max(sdmin, sigmax, linfs, rinfs, sig)
  #A first (last) peak that lies before the first (after the last) boundary, e.g. one cut off by the start or end of the data, or
  #one without a top or an inflection point of its own (for which ApexTrack is not run), starts (ends) where the signal before (after)
  #it stops falling (or, where it rises towards the start (end) of the data, at the first (last) data point): such peaks used to be
  #removed. When it is the only peak there, its end (start) is found in the same way, if it lies before (after) the next boundary:
  #it then does not share that boundary with the neighbouring peak, which would otherwise be extended over the baseline between
  #them (.base_sep)
  okp <- which(!is.na(sig))
  foot <- function(j, dir, stop_at) {
    while(j + dir >= okp[1] && j + dir <= okp[length(okp)] && j + dir != stop_at && !is.na(sig[j + dir]) && sig[j + dir] <= sig[j]) j <- j + dir
    j
  }
  n_sd <- length(sdmin)
  if(n_sd && length(all_bnds) && sdmin[1] < min(all_bnds)) {
    lim <- min(c(sdmin[1], linfs[1], sig_pind[1]), na.rm = TRUE)
    nb <- foot(lim, -1, 0); if(nb >= lim) nb <- okp[1]
    nb_r <- foot(max(c(sdmin[1], rinfs[1], sig_pind[1]), na.rm = TRUE), 1, min(all_bnds))
    if(nb < lim) all_bnds <- c(setNames(nb, "B"), if((n_sd == 1 || sdmin[2] > min(all_bnds)) && nb_r < min(all_bnds)) setNames(nb_r, "B"), all_bnds)
  }
  if(n_sd && length(all_bnds) && sdmin[n_sd] > max(all_bnds)) {
    lim <- max(c(sdmin[n_sd], rinfs[n_sd], sig_pind[n_sd]), na.rm = TRUE)
    nb <- foot(lim, 1, length(sig) + 1); if(nb <= lim) nb <- okp[length(okp)]
    nb_l <- foot(min(c(sdmin[n_sd], linfs[n_sd], sig_pind[n_sd]), na.rm = TRUE), -1, max(all_bnds))
    if(nb > lim) all_bnds <- c(all_bnds, if((n_sd == 1 || sdmin[n_sd - 1] < max(all_bnds)) && nb_l > max(all_bnds)) setNames(nb_l, "B"), setNames(nb, "B"))
  }

  #Classify peak apices
  type_peak <- ptype_class(all_bnds, c(linfs, rinfs), sdmin, sigmax, fdcross, fdcross_nc, own_max = sig_pind)

  #Create and populate results data.frame
  #Derive information for data.frame
  true_pind <- sapply(seq_along(sdmin), function(x) if(is.na(sig_pind[x])) sdmin[x] else sig_pind[x]) #Final maximum
  bds_l <- sapply(sdmin, function(x) sort(all_bnds[which(all_bnds < x)], decreasing = TRUE)[1]) #Left boundaries
  bds_r <- sapply(sdmin, function(x) sort(all_bnds[which(all_bnds > x)], decreasing = FALSE)[1]) #Right boundaries
  type_lb <- names(bds_l) #Left boundary types
  type_rb <- names(bds_r) #Right boundary types
  #A top of its own that lies beyond the boundaries of its peak (a fused boundary between the peak's marker and that top) is not
  #used: the maximum is then the highest point between the boundaries (.base_sep would otherwise end the peak before its start)
  for(x in which(!is.na(bds_l) & !is.na(bds_r) & (true_pind < bds_l | true_pind > bds_r))) true_pind[x] <- bds_l[x] + which.max(sig[bds_l[x]:bds_r[x]]) - 1
  #Neighbouring peaks that share a boundary are baseline-resolved ("B") when the signal between them comes back to the baseline
  #(.base_sep), whatever the shape of the derivatives there: the first peak ends where its signal comes back to the baseline, the next
  #one starts where the signal leaves it, and each peak gets its own boundary. (ApexTrack expands a peak up to its neighbour, so on GC data almost no peak used to be typed "B")
  #(the baseline level includes the peak-to-peak noise h of the signal outside the peaks, see noise_calc)
  bsep <- .base_sep(sig, true_pind, bds_l, bds_r, noise_sig, h = noise_calc(noise_sig, bds_l, bds_r, rinfs - linfs), linf = linfs, rinf = rinfs)
  if(any(bsep[["sep"]])) {
    k <- which(bsep[["sep"]])
    bds_l <- bsep[["bds_l"]]; bds_r <- bsep[["bds_r"]]
    type_rb[k] <- "B"; type_lb[k+1] <- "B"
    type_peak[type_lb %in% "B" & type_rb %in% "B"] <- "B"
  }
  #Height of each candidate's top above the straight line between its own start and end (on the smoothed signal), see 'no_pk' below
  own_ht_f <- function() vapply(seq_along(sdmin), function(x) {
    s <- bds_l[x]; e <- bds_r[x]; a <- true_pind[x]
    if(any(is.na(c(s, e, a))) || e <= s) NA_real_ else sig[a] - (sig[s] + (sig[e] - sig[s])*(a - s)/(e - s))
  }, numeric(1))
  own_ht <- own_ht_f()
  #A baseline-resolved or fused candidate without a top of its own whose top does not rise above that line, but which shares a boundary
  #with its neighbour (e.g. a shoulder on the tail of the last peak of a run, or on the front of the first one: the neighbour's
  #ApexTrack boundary then falls on the shoulder's inflection point), is a shoulder when the signal between the two second derivative
  #minima shows a real dent (.weak_shld: 1% of the height of the pair). It is typed "S" and the boundary between the two is placed as
  #for other shoulders (find_shld), so that it is listed like them instead of being merged into its neighbour
  for(x in which(type_peak %in% c("B", "F") & is.na(sig_pind) & !is.na(own_ht) & own_ht <= 0)) {
    nb <- if(x > 1 && isTRUE(bds_r[x-1] == bds_l[x])) x - 1 else if(x < length(sdmin) && isTRUE(bds_l[x+1] == bds_r[x])) x + 1 else next
    p <- min(x, nb); q <- max(x, nb)
    if(anyNA(c(bds_l[p], bds_r[q])) || length(.weak_shld(c(bds_l[p], bds_r[q]), sdmin[c(p, q)], sder, sig, c(NA, NA))) ||
       sdmin[q] - sdmin[p] < 2) next
    ii <- c(linfs, rinfs); ii <- ii[!is.na(ii) & ii > sdmin[p] & ii < sdmin[q]]
    if(length(ii) > 1) bds_r[p] <- bds_l[q] <- round(mean(range(ii)))
    type_rb[p] <- type_lb[q] <- "S"
    type_peak[x] <- "S"
    if(type_peak[nb] %in% "B") type_peak[nb] <- "F"
  }
  own_ht <- own_ht_f()
  #NA_real_ (not NA): when no peak has an inflection point on a side, the result must still be numeric for 'inf_refine'
  inf_l <- sapply(seq_along(sdmin), function(x) {
    res <- linfs[which(linfs < sdmin[x] & linfs > bds_l[x])]
    if(length(res)>0) min(res) else NA_real_
  }) #Left inflection points
  inf_r <- sapply(seq_along(sdmin), function(x) {
    res <-  rinfs[which(rinfs > sdmin[x] & rinfs < bds_r[x])]
    if(length(res)>0) min(res) else NA_real_
  }) #Right inflection points

  #Get groups
  grp_vec <- grp_pks(bds_l, bds_r, NA)[["group"]] #Peak groups

  #OPTIONALLY refine inflection points to be as close as possible to their Gaussian theoretical values (0.606 peak height)
  if(refine_infs) {
    new_infs <- inf_refine(sig, sdmin, true_pind, c(sdcross, sdcross_nc), c(sdupcross, sdupcross_nc), inf_l, inf_r, bds_l, bds_r)
    inf_l <- new_infs[["left"]]
    inf_r <- new_infs[["right"]]
  }

  #Attempt to detect upslope points (NOT FOR "S" or "R" peaks) as close as possible to Gaussian theoretical values (0.130 peak height)
  fin_ups <- find_ups(bds_l, bds_r, inf_l, inf_r, sdmin, c(sdmax, sdmax_nc), sder)
  ups_l <- fin_ups[["left"]]
  ups_r <- fin_ups[["right"]]

  #Continue deriving values for the data.frame
  inf_width <- abs(inf_r - inf_l)
  #Peak heights, S/N ratios and areas are measured from the baseline of the peak's group (cluster) of fused peaks, whatever the
  #peak type, as Empower and the pharmacopoeias do (the height of a fused peak reaches down to the baseline under its cluster, not
  #to its valley; a baseline-resolved peak is a group of its own), not from zero signal, so that a signal offset does not inflate
  #them. That baseline is the straight line from the group's start to its end drawn under the (smoothed) signal (.grp_base). The
  #height is the unsmoothed signal 'ht_sig' (after baseline correction) at the top minus that baseline (smoothing lowers the tops of
  #narrow peaks), and the area between the inflection points is measured on the same signal
  pk_meas <- function(grp, bl, br, il, ir, apex) {
    gb <- list(); ht <- pa <- rep(NA_real_, length(apex))
    for(x in seq_along(apex)) {
      if(anyNA(c(bl[x], br[x], apex[x])) || br[x] <= bl[x]) next
      ing <- if(is.na(grp[x])) x else which(grp == grp[x])
      gs <- min(bl[ing], na.rm = TRUE); ge <- max(br[ing], na.rm = TRUE)
      key <- paste(gs, ge)
      if(is.null(gb[[key]])) gb[[key]] <- .grp_base(sig, gs, ge)
      ht[x] <- ht_sig[apex[x]] - gb[[key]](apex[x])
      if(!anyNA(c(il[x], ir[x]))) pa[x] <- integ(cbind.data.frame(x = rtime[il[x]:ir[x]], y = ht_sig[il[x]:ir[x]] - gb[[key]](il[x]:ir[x])), slnt = TRUE)
    }
    list(ht = ht, pa = pa)
  }
  pkm <- pk_meas(grp_vec, bds_l, bds_r, inf_l, inf_r, true_pind)
  pk_ht <- pkm[["ht"]]; top_pa <- pkm[["pa"]]
  #A baseline-resolved or fused candidate whose top does not rise above the straight line between its own start and end (on the
  #smoothed signal, 'own_ht' above) is no real peak (a bump without a dent between it and its neighbour; a noise blip on the flank of
  #a peak; a sag on a drifting signal): it is always removed, whether or not a filter is set
  no_pk <- type_peak %in% c("B", "F") & !is.na(own_ht) & own_ht <= 0
  #A height or area that is not above the baseline it is measured from is a measurement artefact, not a property of the peak
  #(the top of a shoulder or round peak on the lowest points of its group; an area between inflection points that lie far out on
  #a drifting signal): it is reported as NA, and the peak is never removed by the height, S/N or area filters for it.
  #(A group baseline that cannot be built, e.g. on a signal of missing values, leaves the height NA: also exempt.)
  #The peak type is the one found here, before the filters
  ht_free <- type_peak %in% c("S", "R") & (is.na(pk_ht) | pk_ht <= 0)
  pa_free <- !is.na(top_pa) & top_pa <= 0
  pk_ht[ht_free] <- NA_real_
  top_pa[pa_free] <- NA_real_
  #S/N = 2H/h (European Pharmacopoeia, USP): h is the peak-to-peak noise of the unsmoothed signal outside the peaks (noise_calc).
  #When it cannot be estimated, the S/N ratios are NA and the S/N filter is not applied
  #(the typical peak width is taken from the tallest quarter of the peaks, so that small noise peaks do not shorten the stretches)
  tall <- !is.na(pk_ht) & pk_ht >= suppressWarnings(quantile(pk_ht, 0.75, na.rm = TRUE, names = FALSE))
  snoise <- noise_calc(noise_sig, bds_l, bds_r, if(any(tall & !is.na(inf_width))) inf_width[tall] else inf_width, nwd = sn_win)
  #With a blank injection, h is the peak-to-peak range of the blank over 'sn_win' widths at half height centred on each peak (the
  #harmonized USP/EP/JP definition; blank_noise): one h per peak. The width at half height is 1.18 times the inflection point width
  #(exact for a Gaussian peak), or 0.43 times the extent of a peak without both inflection points. The noise of the sample itself
  #(snoise) is still used for the detection (which peaks lie below the noise)
  whalf_t <- function(il, ir, bl, br) {
    w <- 1.18*abs(rtime[ir] - rtime[il])
    fb <- 0.43*abs(rtime[br] - rtime[bl])
    ifelse(is.finite(w) & w > 0, w, fb)
  }
  use_blank <- is.data.frame(blank)
  sn_h <- if(use_blank) blank_noise(blank, rtime[true_pind], whalf_t(inf_l, inf_r, bds_l, bds_r), nwd = sn_win) else as.numeric(snoise)
  sn_ratio <- 2*pk_ht/sn_h
  information <- paste0(information, if(use_blank) paste0("\nS/N ratios were calculated as 2H/h (H: peak height; h: noise), with h the peak-to-peak range of the blank injection over ",
                                                           .info_num(sn_win), " widths at half height centred on each peak (USP <621>, Ph. Eur. 2.2.46)",
                                                           if(all(is.na(sn_h))) "; the blank does not cover the peaks (or is flat there), so the S/N ratios are left empty (NA) and the S/N filter is not applied." else ".") else
                        if(is.na(snoise)) paste0("\nThe noise of the chromatogram could not be estimated (no stretch of at least 10 points without peaks, ",
                                                               "or no noise there), so the S/N ratios are left empty (NA) and the S/N filter is not applied.") else
    paste0("\nS/N ratios were calculated as 2H/h (H: peak height; h: noise). The noise h of ", .info_num(snoise),
           if(identical(attr(snoise, "stat"), "step")) " is one recording step of the unsmoothed signal, which is flat over most stretches of " else
             " is the median peak-to-peak range of the unsmoothed signal around a straight line, over stretches of ",
           attr(snoise, "window"), " points without peaks (number of stretches: ", attr(snoise, "nwin"), ").",
           if(attr(snoise, "nwin") <= 2) paste0("\nThe noise h rests on only ", attr(snoise, "nwin"), " stretch(es) of signal without peaks, so the S/N ratios are uncertain.")))
  #Round peaks mostly have no inflection points: their width and area cannot be measured, and the width and area filters never
  #remove them (other peaks without both inflection points still fail these filters)
  inf_free <- type_peak %in% "R" & (is.na(inf_l) | is.na(inf_r))

  #Create and populate data.frame
  peak_idres <- data.frame("group" = grp_vec, "peak" = seq_along(sdmin),
                           "inf_wd" = inf_width, "top_pa" = top_pa, "pk_ht" = pk_ht, "sn_ratio" = sn_ratio,
                           "ptype" = type_peak,"lb_type" = type_lb, "rb_type" = type_rb,
                           "ind_dermax" = sdmin, "ind_sigmax" = sig_pind, "ind_finmax" = true_pind,
                           "ind_starts" = bds_l, "ind_ends" = bds_r,
                           "ind_lups" = ups_l, "ind_rups" = ups_r,
                           "ind_linf" = inf_l, "ind_rinf" = inf_r, ".inf_free" = inf_free, row.names = NULL)
  #Peaks whose top lies below zero signal and whose height above their group baseline is not above the noise h (S/N not above 2)
  #are removed, regardless of 'sn_rej' (on such a baseline, apply a baseline correction); the information says how many, and where.
  #A real peak is kept whatever the signal level (detection does not depend on a signal offset: a peak whose top lies below zero
  #used to be removed, e.g. every peak on a signal that drifts below zero)
  sn_neg <- sig[true_pind] < 0 & !is.na(sig[true_pind]) & !(!is.na(pk_ht) & !is.na(snoise) & pk_ht > snoise)

  #Filter out peaks (ROUND 2 of 2) based on peak area ('pa') and width ('wd')
  cat("\nPost-filtering peaks based on peak inflection point area and width...")
  #(an area that could not be measured ('pa_free') passes the area filter: Inf is never below the limit)
  #(when no peak has inflection points, e.g. only round peaks are left, every peak is exempt and the filter is not run)
  rej_vec2 <- if(all(is.na(c(inf_l, inf_r)))) list(results = rep(FALSE, length(sdmin))) else
    rej_filter(rtime, sig, sdmin, inf_l, inf_r, crit = c(ht = NA, wd = w_rej, pa = pa_rej, sn = NA), noise = NA, logic = rej_logic[2],
               pa_vals = replace(top_pa, pa_free, Inf))
  rej_vec2[["results"]][inf_free] <- FALSE
  #information <- append(information, rej_vec2[["info"]])
  # 'rej_vec2' holds one flag per candidate peak ('sdmin'): drop the flags of the peaks removed above, so the flags match the rows
  #Height and S/N filters (combined with the first logic), measured from the baseline of the peak's group; a height that could not be
  #measured ('ht_free') passes both
  hs_chk <- list(ht = if(!is.na(min_ht)) pk_ht < as.numeric(min_ht), sn = if(!is.na(sn_rej) && any(!is.na(sn_h))) sn_ratio < as.numeric(sn_rej))
  hs_chk <- Filter(Negate(is.null), hs_chk)
  rej_hs <- if(length(hs_chk)) {
    cat("\nFiltering peaks based on height and S/N ratio (measured from the peak baseline)...")
    Reduce(if(rej_logic[1] == "AND") `&` else `|`, lapply(hs_chk, function(x) { x[is.na(x)] <- TRUE; x[ht_free] <- FALSE; x }))
  } else rep(FALSE, length(sdmin))
  if(any(!is.na(c(min_ht, sn_rej, pa_rej)))) {
    information <- paste0(information, "\nPeak heights, S/N ratios and areas used by the filters were measured from the baseline of the peak's group ",
                          "of fused peaks (for a baseline-resolved peak, its own baseline).")
  }
  if(any(no_pk)) information <- paste0(information, "\n", sum(no_pk), " peak candidates whose top does not rise above the straight line between their own ",
                                       "start and end (no real peaks: e.g. a bump without a dent between it and its neighbouring peak, or noise on the flank of a ",
                                       "peak) were merged into their neighbouring peak or removed.")
  if(any(sn_neg)) information <- paste0(information, "\nPeaks removed because their top lies below zero signal and their height is not above the noise: ", sum(sn_neg), " (at retention times ",
                                        paste(.info_num(rtime[true_pind[sn_neg]]), collapse = ", "), "). If the baseline lies below zero, apply a baseline correction.")
  #Target number of peaks ('npeaks', Target Peaks mode): of the candidates that survive the filters above, the 'npeaks' largest are
  #kept, ranked by their area (or height) above the straight line between their own start and end (.tp_measure), not by the values
  #measured from the group baseline (a bump on the flank of a large peak would inherit that peak's tail). The own chord of a fused
  #candidate runs up to its valley, so fused candidates next to one of similar height (e.g. a critical pair) are ranked by their area
  #above the straight line under them together, divided at the valleys (.tp_fused_area), when that is larger; and a small fused
  #candidate on the tail or front of a peak more than twice its own height (a rider, whose own chord starts high on that peak's flank)
  #is ranked by its area above an exponential skim of that flank (.tp_skim_area), when that is larger. The skim is not used next to a
  #solvent front (the baseline line under the pair starting or ending at the bottom of a dip) or for a rider whose own S/N ratio is
  #below 6 (it then keeps its own area). Only candidates with a start
  #and an end, a measurable area of their own, at least 5 points and (when the noise h is known) an S/N ratio of their own height of at
  #least 'tp_minsn' are ranked (without a noise estimate: at least 1 % of the tallest own height); when none reaches that floor, all
  #measurable candidates are ranked. The others ('tp_rej') are removed like the filtered peaks: a shoulder, fused or round one is merged
  #into the kept peak next to it by the take-over below, a baseline-resolved one is returned to the baseline. A candidate without a start
  #or an end is left to the removal of such peaks further below. When no candidate can be ranked, none is removed for the target
  tp_rej <- rep(FALSE, length(sdmin)); tp_sel <- NULL; tp_taken <- rep(NA_integer_, length(sdmin))
  if(!is.na(npeaks)) {
    tp_s0 <- peak_idres[,"ind_starts"]; tp_e0 <- peak_idres[,"ind_ends"] #(the candidates' own start and end, before the take-over)
    tpm <- .tp_measure(sig, rtime, tp_s0, tp_e0, snoise)
    tp_alive <- !(rej_vec2[["results"]] | rej_hs | no_pk | sn_neg)
    tp_bnd <- !is.na(peak_idres[,"ind_starts"]) & !is.na(peak_idres[,"ind_ends"])
    tp_rankable <- tp_alive & tp_bnd & is.finite(tpm[["own_pa"]]) & tpm[["own_pa"]] > 0 & !is.na(tpm[["npts"]]) & tpm[["npts"]] >= 5
    tp_h <- suppressWarnings(as.numeric(snoise))
    tp_lod <- if(length(tp_h) == 1 && is.finite(tp_h) && tp_h > 0) !is.na(tpm[["own_sn"]]) & tpm[["own_sn"]] >= tp_minsn else
      if(any(tp_rankable)) tpm[["own_prom"]] >= 0.01*max(tpm[["own_prom"]][tp_rankable]) else rep(FALSE, length(sdmin))
    tp_lod[is.na(tp_lod)] <- FALSE
    tp_pool <- tp_rankable & (is.na(tp_minsn) | tp_lod)
    tp_relaxed <- !any(tp_pool) && any(tp_rankable)
    if(tp_relaxed) tp_pool <- tp_rankable
    tp_by <- if(identical(npeaks_by, "height")) "height" else "area"
    #(the ranking area: the largest of the own area, the area divided at the valleys for fused candidates of similar size, and the
    #area above a skim of the larger neighbour's flank for a rider; 'tp_skim' marks the candidates ranked by the skim area)
    tp_fa <- .tp_fused_area(sig, rtime, tp_s0, tp_e0, type_peak, tpm[["own_prom"]])
    tp_sk <- .tp_skim_area(sig, rtime, tp_s0, tp_e0, type_peak, tpm[["own_prom"]], apex = peak_idres[,"ind_finmax"],
                           linf = peak_idres[,"ind_linf"], rinf = peak_idres[,"ind_rinf"], own_sn = tpm[["own_sn"]])
    tp_skim <- tp_rankable & is.finite(tp_sk) & tp_sk > tpm[["own_pa"]] & !(is.finite(tp_fa) & tp_fa >= tp_sk)
    tp_fa[tp_skim] <- tp_sk[tp_skim]
    tp_fused <- tp_rankable & is.finite(tp_fa) & tp_fa > tpm[["own_pa"]]
    tp_area <- ifelse(tp_fused, tp_fa, tpm[["own_pa"]])
    tp_score <- if(tp_by == "area") tp_area else tpm[["own_prom"]]
    tp_tie <- if(tp_by == "area") tpm[["own_prom"]] else tp_area
    tp_rt <- rtime[true_pind]
    if(any(tp_pool)) {
      tp_sel <- .tp_select(tp_score, tp_tie, tp_rt, tp_pool, npeaks)
      tp_rej <- tp_alive & tp_bnd & !tp_sel[["keep"]]
    }
  }
  rej_keep <- !(rej_vec2[["results"]] | rej_hs | no_pk | sn_neg | tp_rej)
  #A kept peak takes over the outer boundary of a rejected shoulder or fused peak that shared a boundary with it, when
  #that boundary lies lower on the signal: the kept peak then does not start (or end) on its own flank.
  #Only a minor neighbour is taken over: its top is lower than the kept peak's top and it is not wider than the kept
  #peak, and it was rejected by the filters themselves (not merely because an inflection point is missing), so a
  #small peak never swallows a large region. A fused candidate that is no real peak ('no_pk': its top does not rise above the line
  #between its own start and end, e.g. a bump without a dent between it and its neighbour) is always merged into its neighbour in
  #this way, so that no part of the signal is lost (Empower combines two peaks when the boundary between them is dropped).
  #A candidate removed for the target number of peaks ('tp_rej') is taken over in the same way, also without its inflection points
  #and also when it is a round peak; a minor candidate is merged, so the kept peak and its group keep the extent of the whole cluster
  if(any(!rej_keep) && any(rej_keep)) {
    todo <- which(!rej_keep & (peak_idres[,"ptype"] %in% c("S", "F") | no_pk | (tp_rej & peak_idres[,"ptype"] %in% "R")) &
                    !is.na(peak_idres[,"ind_starts"]) & !is.na(peak_idres[,"ind_ends"]) &
                    ((!is.na(peak_idres[,"ind_linf"]) & !is.na(peak_idres[,"ind_rinf"])) | no_pk | tp_rej))
    minor <- function(r, k) {
      no_pk[r] || isTRUE(sig[peak_idres[r,"ind_finmax"]] < sig[peak_idres[k,"ind_finmax"]]) &&
        isTRUE(peak_idres[r,"ind_ends"] - peak_idres[r,"ind_starts"] <= peak_idres[k,"ind_ends"] - peak_idres[k,"ind_starts"])
    }
    repeat {
      changed <- FALSE
      for(r in todo) {
        s <- peak_idres[r,"ind_starts"]; e <- peak_idres[r,"ind_ends"]
        nx <- which(rej_keep & peak_idres[,"ind_starts"] %in% e)   #kept peak that starts where the rejected one ends
        pv <- which(rej_keep & peak_idres[,"ind_ends"] %in% s)     #kept peak that ends where the rejected one starts
        if(length(nx) == 1 && isTRUE(sig[s] < sig[e]) && minor(r, nx)) {
          peak_idres[nx,"ind_starts"] <- s; tp_taken[r] <- peak_idres[nx,"peak"]
        } else if(length(pv) == 1 && isTRUE(sig[e] < sig[s]) && minor(r, pv)) {
          peak_idres[pv,"ind_ends"] <- e; tp_taken[r] <- peak_idres[pv,"peak"]
        } else next
        todo <- setdiff(todo, r); changed <- TRUE
      }
      if(!changed || !length(todo)) break
    }
  }
  #(Target peaks: removed candidates that were not merged but share a boundary with a kept peak; their group is split there)
  tp_gap <- if(is.null(tp_sel)) rep(FALSE, length(sdmin)) else tp_rej & is.na(tp_taken) &
    (peak_idres[,"ind_starts"] %in% peak_idres[rej_keep,"ind_ends"] | peak_idres[,"ind_ends"] %in% peak_idres[rej_keep,"ind_starts"])
  peak_idres <- peak_idres[rej_keep,]
  if(nrow(peak_idres)==0) .detect_stop(if(all(sn_neg)) paste0("The tops of all peaks found lie below zero signal (the signal in the selected range is negative), ",
                                                         "so no peak could be kept. Apply a baseline correction to bring the baseline to zero, then run peak detection again.") else
                                         if(!any(rej_vec2[["results"]] | rej_hs)) paste0("No peak was found whose top rises above the straight line between its ",
                                                                                        "own start and end. Try a different smoothing setting or lower peak detection sensitivity values.") else
                                         if(any(sn_neg)) paste0("The peak filters (height, S/N, width and area) removed the peaks that were left after the peaks whose tops lie below zero ",
                                                                "signal were dropped. If the baseline is below zero, apply a baseline correction; otherwise lower the filter ",
                                                                "thresholds (or switch them off). Then run peak detection again.") else
                                         "The peak filters (height, S/N, width and area) removed all peaks. Lower these thresholds (or switch them off) and run peak detection again.")

  #Remove peaks without a start or an end (every peak has a type, see ptype_class), and say which in the information
  no_bnd <- is.na(peak_idres[,"ind_starts"]) | is.na(peak_idres[,"ind_ends"])
  if(any(no_bnd)) {
    information <- paste0(information, "\nPeaks removed because their start or end could not be found: ", sum(no_bnd), " (at retention times ",
                          paste(.info_num(rtime[peak_idres[no_bnd,"ind_finmax"]]), collapse = ", "), ").")
    peak_idres <- peak_idres[!no_bnd,]
  }
  if(nrow(peak_idres)==0) {
    .detect_stop(paste0("No peak with a complete start and end could be found in the selected data. ",
                        "Try a wider retention time range, a different smoothing setting, or lower peak detection sensitivity values."))
  }

  #Add retention times to the output data.frame
  rt_colsub <- grep("^ind_", colnames(peak_idres))
  for(i in rt_colsub) {
    #as.integer(): an all-NA (logical) index column would otherwise select the whole 'rtime' vector
    peak_idres[,paste0("rt_", gsub("^ind_","", colnames(peak_idres)[i]))] <- rtime[as.integer(peak_idres[,i])]
  }

  ##Check that the left boundary of the first peak and the right boundary of the last peak is "B" and fix if not
  #peak_idres[1,"lb_type"] <- peak_idres[nrow(peak_idres),"rb_type"] <- "B"
  #if(all(unlist(peak_idres[1,c("lb_type","rb_type")])=="B")) peak_idres[1,"ptype"] <- "B"
  #if(all(unlist(peak_idres[nrow(peak_idres),c("lb_type","rb_type")])=="B")) peak_idres[nrow(peak_idres),"ptype"] <- "B"

  #Also re-group peaks
  regrp <- grp_pks(peak_idres[,"ind_starts"], peak_idres[,"ind_ends"], reclass = peak_idres[,c("ptype","lb_type","rb_type")])
  peak_idres[,"group"] <- regrp[["group"]]
  peak_idres[,c("ptype","lb_type", "rb_type")] <- regrp[["pclass"]]
  tp_orig <- peak_idres[,"peak"] #(the candidate number of each final peak)
  peak_idres[,"peak"] <- seq(nrow(peak_idres))

  #Heights, S/N ratios and areas of the final peaks, measured again now that their boundaries and groups are final (a peak may have
  #taken over the boundary of a removed neighbour, or its group may have changed); the filters above used the values before this
  #clean-up. A value that is not above the group baseline is NA (see above), and the information says how many
  pkm <- pk_meas(peak_idres[,"group"], peak_idres[,"ind_starts"], peak_idres[,"ind_ends"], peak_idres[,"ind_linf"], peak_idres[,"ind_rinf"],
                 peak_idres[,"ind_finmax"])
  n_free <- c(ht = sum(is.na(pkm[["ht"]]) | pkm[["ht"]] <= 0), pa = sum(!is.na(pkm[["pa"]]) & pkm[["pa"]] <= 0))
  pkm <- lapply(pkm, function(v) replace(v, !is.na(v) & v <= 0, NA_real_))
  sn_h_fin <- if(use_blank) blank_noise(blank, rtime[peak_idres[,"ind_finmax"]],
                                         whalf_t(peak_idres[,"ind_linf"], peak_idres[,"ind_rinf"], peak_idres[,"ind_starts"], peak_idres[,"ind_ends"]), nwd = sn_win) else as.numeric(snoise)
  peak_idres[,"pk_ht"] <- pkm[["ht"]]; peak_idres[,"top_pa"] <- pkm[["pa"]]; peak_idres[,"sn_ratio"] <- 2*pkm[["ht"]]/sn_h_fin
  n_inf <- sum(peak_idres[,".inf_free"])
  if(any(n_free > 0)) information <- paste0(information, "\nThe height (and S/N ratio) of ", n_free["ht"], " peaks and the area of ", n_free["pa"],
                                            " peaks are not above the baseline they are measured from, so they could not be measured and are left empty (NA); ",
                                            "the height, S/N and area filters never remove a peak for such a value.")
  if(n_inf > 0) information <- paste0(information, "\nThe inflection points of ", n_inf, " round peaks were not found, so their width and area could not be measured ",
                                     "and are left empty (NA); the width and area filters never remove such a peak.")
  peak_idres <- peak_idres[, !colnames(peak_idres) %in% c(".ht_free", ".pa_free", ".inf_free")]

  #Target peaks: the fate of every candidate (kept; merged into a kept peak; returned to the baseline; not eligible for the ranking;
  #removed by the filters; no start or end), the information lines and a check of the number of peaks kept
  tp_out <- NULL
  if(!is.na(npeaks)) {
    n_c <- length(sdmin); nfin <- nrow(peak_idres)
    status <- reason <- rep(NA_character_, n_c)
    status[!tp_alive] <- "filtered"
    status[tp_alive & !tp_bnd] <- "no_bounds"
    ne <- tp_alive & tp_bnd & !tp_pool
    reason[ne] <- ifelse(!is.finite(tpm[["own_pa"]][ne]) | tpm[["own_pa"]][ne] <= 0, "no own area",
                         ifelse(is.na(tpm[["npts"]][ne]) | tpm[["npts"]][ne] < 5, "< 5 points", "below S/N floor"))
    #(with no candidate to rank, nothing is removed for the target: every candidate with a start and an end is kept)
    status[ne] <- if(is.null(tp_sel)) "kept" else "not_eligible"
    rank <- rep(NA_integer_, n_c)
    if(!is.null(tp_sel)) {
      status[tp_pool & tp_sel[["keep"]]] <- "kept"
      out_r <- which(tp_pool & !tp_sel[["keep"]])
      status[out_r] <- ifelse(is.na(tp_taken[out_r]), "baseline", "merged")
      rank[tp_sel[["ord"]]] <- seq_along(tp_sel[["ord"]])
    }
    merged_into <- match(tp_taken, tp_orig)
    best <- if(any(tp_pool)) max(tp_score[tp_pool]) else NA_real_
    #Final boundaries of the kept peaks (for the edge check) and of their groups (for the dip check: a fused peak's own boundaries lie
    #high on its cluster), by candidate number
    fin_s <- fin_e <- grp_s <- grp_e <- rep(NA_real_, n_c)
    kidx <- which(status == "kept" & tp_alive & tp_bnd)
    fr <- match(kidx, tp_orig)
    fin_s[kidx] <- peak_idres[fr, "ind_starts"]; fin_e[kidx] <- peak_idres[fr, "ind_ends"]
    for(i in seq_along(kidx)) {
      ing <- peak_idres[,"group"] == peak_idres[fr[i], "group"]
      grp_s[kidx[i]] <- min(peak_idres[ing, "ind_starts"]); grp_e[kidx[i]] <- max(peak_idres[ing, "ind_ends"])
    }
    tp_fl <- .tp_flags(sig, fin_s, fin_e, tpm[["own_prom"]], snoise, kidx, gs = grp_s, ge = grp_e)
    fl_edge <- tp_fl[["edge"]]; fl_sys <- tp_fl[["sys"]]
    alt <- if(!is.null(tp_sel)) .tp_select(tp_tie, tp_score, tp_rt, tp_pool, npeaks)[["keep"]]
    information <- paste0(information, .tp_info(tp_sel, tp_rt, tp_by, npeaks, n_merged = sum(tp_rej & !is.na(tp_taken)),
                                                n_base = sum(tp_rej & is.na(tp_taken)), alt_keep = alt, lod_relaxed = tp_relaxed, minsn = tp_minsn,
                                                edge_rt = tp_rt[kidx[fl_edge]], sys_rt = tp_rt[kidx[fl_sys]], gap_rt = tp_rt[tp_gap],
                                                fused_rt = if(tp_by == "area" && !is.null(tp_sel)) tp_rt[tp_fused & !tp_skim & tp_sel[["keep"]]] else numeric(0),
                                                skim_rt = if(tp_by == "area" && !is.null(tp_sel)) tp_rt[tp_skim & tp_sel[["keep"]]] else numeric(0)))
    if(!is.null(tp_sel) && nfin != tp_sel[["n_kept"]]) {
      information <- paste0(information, "\nTarget peaks: the peak table holds ", nfin, " peaks, but ", tp_sel[["n_kept"]], " were selected; check the result.")
    }
    tp_out <- list(summary = list(npeaks = as.integer(npeaks), npeaks_by = tp_by, tp_minsn = tp_minsn,
                                  n_pool = if(is.null(tp_sel)) 0L else tp_sel[["n_pool"]], n_kept = if(is.null(tp_sel)) nfin else tp_sel[["n_kept"]],
                                  gap = if(is.null(tp_sel)) NA_real_ else tp_sel[["gap"]], kstar = if(is.null(tp_sel)) NA_integer_ else tp_sel[["kstar"]],
                                  kstar_level = !is.null(tp_sel) && isTRUE(tp_sel[["kstar_level"]]), lod_relaxed = tp_relaxed),
                   candidates = data.frame(cand = seq_len(n_c), rt = tp_rt, ptype = type_peak, own_area = tp_area, own_height = tpm[["own_prom"]],
                                           own_sn = tpm[["own_sn"]], score_pct = round(100*tp_score/best, 2), rank = rank, status = status,
                                           reason = reason, merged_into = merged_into, stringsAsFactors = FALSE))
  }

  #Add information about the total number of peaks finally detected
  ptype_tbl <- table(peak_idres[,"ptype"])
  ptype_nms <- c("B" = "baseline-resolved", "F" = "fused", "S" = "shoulder", "R" = "round")
  information <- paste0(information,"\nFollowing peak picking and removal, a total of ", nrow(peak_idres), " peaks were detected:",
                        paste0(sapply(names(ptype_nms), function(x) if(any(names(ptype_tbl)==names(ptype_nms[x]))) paste0("\n", ptype_tbl[x], " ", ptype_nms[x], " peaks.") else ""), collapse = ""), collapse = "")
  cat(information)
  return(list(results = peak_idres, information = information, target = tp_out))
}
