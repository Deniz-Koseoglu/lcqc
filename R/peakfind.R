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
#' @param min_ht Minimum peak height (\code{numeric}), measured from the peak's own baseline (the straight line between its start and end). Peaks of lower height are removed. Defaults to \code{NA} (no filter applied).
#' @param w_rej Inflection point width peak \strong{post}-filtering criterion (\code{numeric}). Defaults to \code{NA}.
#' @param pa_rej Peak \strong{post}-filtering criterion for inflection point peak area (\code{numeric}). Defaults to \code{NA}.
#' @param sn_rej Minimum signal-to-noise ratio (S/N); the signal is the peak height above the peak's own baseline. Defaults to \code{NA}.
#' @param rej_logic Logic (a vector of length 2: for \code{min_ht} and \code{sn_rej}, and for \code{w_rej} and \code{pa_rej}) to use for peak filtering via \code{w_rej}, \code{pa_rej}, \code{min_ht}, and/or \code{sn_rej}. One of \code{"OR"} or \code{"AND"}. See \code{\link{rej_filter}} for more information.
#' @param bnch A \code{logical} indicating whether peak bunching should be detected and mitigated (see \code{\link{detect_bunch}}).
#' @param fchrom Either \code{NA} (default) or a \code{numeric} value of critical width to use for FastChrom baseline correction.
#' Applies to resolved peaks only. See \code{\link{fastchrom_bline}} for details.
#' @param refine_infs A \code{logical} indicating whether detected inflection points should be refined to be as close as possible to their Gaussian theoretical values
#' (see \code{\link{inf_refine}}).
#'
#' @return A list of length 2 containing the following elements:
#' \describe{
#' \item{results}{A \code{data.frame} of peak groups, peak types (\code{ptype}), peak boundary types (\code{lb_type}, and \code{rb_type}),
#' and extent markers (as data indices) with their corresponding retention times. Markers include second derivative-based maxima (\code{_dermax}),
#' signal maxima (\code{_sigmax}), final maxima (\code{_finmax}), start and end boundaries (\code{_starts} and \code{_ends}),
#' inflection points (\code{_linf} and \code{_rinf}), and upslope points (\code{_lups} and \code{_rups}).
#' Various peak metrics used for filtering (e.g. via \code{\link{rej_filter}}) are also included, such as the peak area (\code{"top_pa"}),
#' inflection point width (\code{"inf_wd"}), and S/N ratio (\code{"sn_ratio"}).}
#' \item{information}{A \code{character} string summarising information about the number and type(s) of detected peaks.}
#' }
#' @seealso \code{\link{chrom_detect}}, \code{\link{markmerge}}, \code{\link{sdmin_infchk}}, \code{\link{detect_bunch}}, \code{\link{noise_calc}},
#' \code{\link{rej_filter}}, \code{\link{det_infs}}, \code{\link{base_raw}}, \code{\link{find_fused}}, \code{\link{base_fused}}, \code{\link{find_shld}},
#' \code{\link{ptype_class}}, \code{\link{corresp}}, \code{\link{grp_pks}}, \code{\link{inf_refine}}, \code{\link{find_ups}}, \code{\link{fastchrom_bline}}
#'
#' @keywords internal
#'
#' @importFrom stats na.omit
peakfind <- function(marks, smooth_marks = NA, rtime, sig, fder, sder, max_w = NA, liftoff = 0, touchdown = 0.5, sig_thres, fd_thres, sd_thres,
                     min_ht = NA, w_rej = NA, pa_rej = NA, sn_rej = NA, rej_logic = rep("OR",2), bnch = TRUE, refine_infs = TRUE, fchrom = NA) { #fder and sder denote SMOOTHED first and second derivatives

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
  sdmin <- sdmin_infchk(sdmin, sigmax, fin) #, minsim = 3

  #Detect sdmin 'bunching' and leave either only the closest rounded mean value (to an integer) or the one with a corresponding sigmax
  #Function 'max_w' used to identify bunching
  if(bnch) sdmin <- detect_bunch(sdmin, sigmax, max_w)

  #No candidate peak apices at all: say so plainly (the filters below would otherwise blame the height/S/N criteria)
  if(length(sdmin)==0) .detect_stop(paste0("No peaks were found above the detection thresholds in the selected data. ",
                                            "Try a wider retention time range or lower peak detection sensitivity values."))

  #Prepare for calculation of SN ratio for all peaks (calculate the NOISE component)
  snoise <- noise_calc(sig, sder, sig_thres, sd_thres)

  #(The height and S/N filters are applied further below, once the peak boundaries are known: both are measured from
  #the peak's own baseline, not from zero signal, so that a signal offset does not inflate them)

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

  #Derive raw first estimates of baseline-resolved peak boundary locations (via ApexTrack)
  apex_raw <- base_raw(rtime, sig, fder, sder, pinfs, sdmin, sigmax, fdcross, fdcross_nc)
  #return(apex_raw)
  if(length(sdmin)>1) {
    #Find fused boundaries by detecting intersecting ApexTrack baselines
    fused_res <- find_fused(apex_raw, rtime, sdmax, sigmin)

    if(!any(is.na(fused_res[["bounds"]]))) {
      fused_bnds <- fused_res[["bounds"]]
      fused_inds <- fused_res[["peak_inds"]]
      #Fuse the crossing lines and expand via ApexTrack
      bline_bnds <- base_fused(fused_bnds, fused_inds, apex_raw[["starts"]], apex_raw[["ends"]], rtime, sig, fder, sder, liftoff, touchdown)
      base_str <- bline_bnds[["starts"]]
      base_end <- bline_bnds[["ends"]]
    } else {
      fused_bnds <- NA
      base_str <- apex_raw[["starts"]]
      base_end <- apex_raw[["ends"]]
      names(base_str) <- names(base_end) <- rep("B", length(base_str))
    }

    #Detect shoulder and round boundaries
    sr_bnds <- find_shld(na.omit(c(base_str,base_end, fused_bnds)), c(linfs, rinfs), sdmin, sdmax, fder, sder, fd_thres, sd_thres)
  } else {
    cat("\nNo fused or shoulder/round peak detection was attempted since only one peak is present!")
    base_str <- apex_raw[["starts"]]
    base_end <- apex_raw[["ends"]]
    names(base_str) <- names(base_end) <- rep("B", length(base_str))
    fused_bnds <- sr_bnds <- NA
  }

  #Optionally carry out additional baseline correction using FastChrom to adjust baseline-resolved peak boundaries.
  #'auto': the narrowest inflection-point width of the detected peaks (as in dtprep()), at least 1 point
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

  #Classify peak apices
  type_peak <- ptype_class(all_bnds, c(linfs, rinfs), sdmin, sigmax, fdcross, fdcross_nc)

  #Create and populate results data.frame
  #Derive information for data.frame
  sig_pind <- corresp(sdmin, sigmax, minsim = 3) #Signal maximum
  true_pind <- sapply(seq_along(sdmin), function(x) if(is.na(sig_pind[x])) sdmin[x] else sig_pind[x]) #Final maximum
  bds_l <- sapply(sdmin, function(x) sort(all_bnds[which(all_bnds < x)], decreasing = TRUE)[1]) #Left boundaries
  bds_r <- sapply(sdmin, function(x) sort(all_bnds[which(all_bnds > x)], decreasing = FALSE)[1]) #Right boundaries
  type_lb <- names(bds_l) #Left boundary types
  type_rb <- names(bds_r) #Right boundary types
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
  top_pa <-  sapply(seq_along(sdmin), function(x) {
    str <- inf_l[x]
    end <- inf_r[x]
    res <- if(!any(is.na(c(str,end)))) integ(cbind.data.frame(x = rtime[str:end], y = sig[str:end]), slnt = TRUE) else NA
  })
  #Peak height above the peak's own baseline (the straight line between its start and end), and the S/N ratio from it
  pk_ht <- vapply(seq_along(sdmin), function(x) {
    s <- bds_l[x]; e <- bds_r[x]; a <- true_pind[x]
    if(any(is.na(c(s, e, a))) || e <= s) NA_real_ else sig[a] - (sig[s] + (sig[e] - sig[s])*(a - s)/(e - s))
  }, numeric(1))
  sn_ratio <- pk_ht/snoise

  #Create and populate data.frame
  peak_idres <- data.frame("group" = grp_vec, "peak" = seq_along(sdmin),
                           "inf_wd" = inf_width, "top_pa" = top_pa, "sn_ratio" = sn_ratio,
                           "ptype" = type_peak,"lb_type" = type_lb, "rb_type" = type_rb,
                           "ind_dermax" = sdmin, "ind_sigmax" = sig_pind, "ind_finmax" = true_pind,
                           "ind_starts" = bds_l, "ind_ends" = bds_r,
                           "ind_lups" = ups_l, "ind_rups" = ups_r,
                           "ind_linf" = inf_l, "ind_rinf" = inf_r, row.names = NULL)

  #Filter out peaks whose top lies below zero signal, regardless of 'sn_rej'
  sn_neg <- which(sig[true_pind]<0)
  if(length(sn_neg)>0) {
    peak_idres <- peak_idres[-sn_neg,]
    cat("\n", length(sn_neg), " peaks were removed because their top lies below zero signal.")
    if(nrow(peak_idres)==0) .detect_stop(paste0("The tops of all peaks found lie below zero signal (the signal in the selected range is negative), ",
                                                "so no peak could be kept. Apply a baseline correction to bring the baseline to zero, then run peak detection again."))
  }

  #Filter out peaks (ROUND 2 of 2) based on peak area ('pa') and width ('wd')
  cat("\nPost-filtering peaks based on peak inflection point area and width...")
  rej_vec2 <- rej_filter(rtime, sig, sdmin, inf_l, inf_r, crit = c(ht = NA, wd = w_rej, pa = pa_rej, sn = NA), noise = NA, logic = rej_logic[2])
  #information <- append(information, rej_vec2[["info"]])
  # 'rej_vec2' holds one flag per candidate peak ('sdmin'): drop the flags of the peaks removed above, so the flags match the rows
  #Height and S/N filters (combined with the first logic), measured from the peak's own baseline
  hs_chk <- list(ht = if(!is.na(min_ht)) pk_ht < as.numeric(min_ht), sn = if(!is.na(sn_rej)) sn_ratio < as.numeric(sn_rej))
  hs_chk <- Filter(Negate(is.null), hs_chk)
  rej_hs <- if(length(hs_chk)) {
    cat("\nFiltering peaks based on height and S/N ratio (measured from the peak baseline)...")
    Reduce(if(rej_logic[1] == "AND") `&` else `|`, lapply(hs_chk, function(x) { x[is.na(x)] <- TRUE; x }))
  } else rep(FALSE, length(sdmin))
  rej_keep <- !(rej_vec2[["results"]] | rej_hs)
  if(length(sn_neg)>0) rej_keep <- rej_keep[-sn_neg]
  #A kept peak takes over the outer boundary of a rejected shoulder or fused peak that shared a boundary with it, when
  #that boundary lies lower on the signal: the kept peak then does not start (or end) on its own flank.
  #Only a minor neighbour is taken over: its top is lower than the kept peak's top and it is not wider than the kept
  #peak, and it was rejected by the filters themselves (not merely because an inflection point is missing), so a
  #small peak never swallows a large region
  if(any(!rej_keep) && any(rej_keep)) {
    todo <- which(!rej_keep & peak_idres[,"ptype"] %in% c("S", "F") & !is.na(peak_idres[,"ind_starts"]) & !is.na(peak_idres[,"ind_ends"]) &
                    !is.na(peak_idres[,"ind_linf"]) & !is.na(peak_idres[,"ind_rinf"]))
    minor <- function(r, k) {
      isTRUE(sig[peak_idres[r,"ind_finmax"]] < sig[peak_idres[k,"ind_finmax"]]) &&
        isTRUE(peak_idres[r,"ind_ends"] - peak_idres[r,"ind_starts"] <= peak_idres[k,"ind_ends"] - peak_idres[k,"ind_starts"])
    }
    repeat {
      changed <- FALSE
      for(r in todo) {
        s <- peak_idres[r,"ind_starts"]; e <- peak_idres[r,"ind_ends"]
        nx <- which(rej_keep & peak_idres[,"ind_starts"] %in% e)   #kept peak that starts where the rejected one ends
        pv <- which(rej_keep & peak_idres[,"ind_ends"] %in% s)     #kept peak that ends where the rejected one starts
        if(length(nx) == 1 && isTRUE(sig[s] < sig[e]) && minor(r, nx)) {
          peak_idres[nx,"ind_starts"] <- s
        } else if(length(pv) == 1 && isTRUE(sig[e] < sig[s]) && minor(r, pv)) {
          peak_idres[pv,"ind_ends"] <- e
        } else next
        todo <- setdiff(todo, r); changed <- TRUE
      }
      if(!changed || !length(todo)) break
    }
  }
  peak_idres <- peak_idres[rej_keep,]
  #(when peaks with a top below zero were dropped above, a baseline below zero is the likely cause)
  if(nrow(peak_idres)==0) .detect_stop(if(length(sn_neg)>0) paste0("The peak filters (height, S/N, width and area) removed the peaks that were left after the peaks whose tops lie below zero ",
                                                                   "signal were dropped. If the baseline is below zero, apply a baseline correction; otherwise lower the filter ",
                                                                   "thresholds (or switch them off). Then run peak detection again.") else
                                         "The peak filters (height, S/N, width and area) removed all peaks. Lower these thresholds (or switch them off) and run peak detection again.")

  #Remove peaks which do not have either the left or right boundary (NA) or whose peak type could not be identified (not sure about this second one)
  if(any(is.na(peak_idres[,c("ind_starts", "ind_ends", "ptype")]))) {
    peak_idres <- peak_idres[!with(peak_idres,is.na(ind_starts)|is.na(ind_ends)|is.na(ptype)),]
    cat("\nA total of ", length(sdmin)-nrow(peak_idres), " peaks were removed due to unidentified peak type and/or absence of peak starts/ends!")
  }
  if(nrow(peak_idres)==0) {
    #(when peaks with a top below zero were dropped above, a baseline below zero is the likely cause)
    .detect_stop(if(length(sn_neg)>0) paste0("No peak with a complete start and end could be found in the selected data, and the peaks whose tops lie below zero ",
                                             "signal were not kept. If the baseline is below zero, apply a baseline correction, then run peak detection again.") else
                   paste0("No peak with a complete start and end could be found in the selected data. ",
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
  peak_idres[,"peak"] <- seq(nrow(peak_idres))

  #Add information about the total number of peaks finally detected
  ptype_tbl <- table(peak_idres[,"ptype"])
  ptype_nms <- c("B" = "baseline-resolved", "F" = "fused", "S" = "shoulder", "R" = "round")
  information <- paste0(information,"\nFollowing peak picking and removal, a total of ", nrow(peak_idres), " peaks were detected:",
                        paste0(sapply(names(ptype_nms), function(x) if(any(names(ptype_tbl)==names(ptype_nms[x]))) paste0("\n", ptype_tbl[x], " ", ptype_nms[x], " peaks.") else ""), collapse = ""), collapse = "")
  cat(information)
  return(list(results = peak_idres, information = information))
}
