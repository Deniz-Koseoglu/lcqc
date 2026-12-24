#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Add peak names to a chromo_detect output
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Add peak names to \code{\link{chrom_detect}} output
#'
#' @description A helper function that adds peak names to existing output of \code{\link{chrom_detect}}.
#'
#' @param x The output of \code{\link{chrom_detect}} to add peak names to.
#' @param nms A \code{character} vector of peak names. Must correspond to peak indices given in \code{whichpks} (if provided).
#' @param whichpks An \strong{optional} \code{numeric} vector of peak indices to include names for. Must be within the range
#' of indices included in \code{x}. Defaults to \code{NA}, in which case \code{nms} must be provided for all peaks.
#'
#' @return A list of the same structure as that output by \code{\link{chrom_detect}} but including peak names.
#' @export
#'
#' @examples
#' \dontrun{
#' dt <- lcqc:::wf_detpeaks
#' pnms <- paste0("Ex",seq(7))
#' res <- addnms(dt,pnms)
#' }
addnms <- function(x, nms, whichpks = NA) {
  chkdt(x)
  pt <- x[["results"]][["Peak_Extents"]]
  if(any(colnames(pt) %in% "Compound")) cat("\nThe input data already includes peak names! These will be updated...")
  if(all(is.na(whichpks))) whichpks <- seq(nrow(pt))
  if(max(whichpks)>nrow(pt)|min(whichpks)<1) stop("Peak indices provided in 'whichpks' must be within the input data range!")
  if(!is.character(nms)|(length(nms)!=length(whichpks))) {
    stop("The length of peak names vector 'nms' must be equal to the number of input peaks or 'whichpks' (if provided)!")
  }
  #Begin processing
  mischk <- which(!whichpks %in% seq(nrow(pt))) #Check which peak indices are missing from 'whichpks'
  if(length(mischk)>0) nms[mischk] <- "Unknown"
  x[["results"]][["Peak_Extents"]] <- cbind.data.frame(Compound = nms, pt[,!colnames(pt) %in% "Compound"])
  return(x)
}
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: Stop peak detection with a plain-language message
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Signals a condition of class 'lcqc_detect_error' (also 'error'), so callers such as the Shiny app can show the
# message as is instead of an internal R error. Not exported.
.detect_stop <- function(msg) {
  stop(structure(class = c("lcqc_detect_error", "error", "condition"), list(message = msg, call = NULL)))
}
#INTERNAL: numbers for the 'information' text, written out in full (never as e.g. '1e+05', which reads as 1):
#values of 1 or more are rounded to 2 decimals, smaller ones to 3 significant digits; values below 1e-6 are
#written as e.g. '6.82e-12' (in full they would be a long run of zeros)
.info_num <- function(x) {
  vapply(x, function(v) if(!is.finite(v)) as.character(v) else if(v != 0 && abs(v) < 1e-6) format(signif(v, 3), scientific = TRUE) else
    format(if(v == 0 || abs(v) >= 1) round(v, 2) else signif(v, 3), scientific = FALSE, digits = 15, trim = TRUE), character(1))
}
#INTERNAL: the blank injection 'blank' as chrom_detect() uses it: the columns named in 'vars' (time, signal) when it has both, else
#its first two columns, without the rows whose time or signal is not a finite number. Stops when 'blank' is not a data.frame of at
#least two columns or keeps fewer than 10 rows. chrom_detect() prepares its blank with it before the S/N ratios are measured
#(blank_noise reads the first column as time and the second as signal), and the peak editor (lcqc_peak_edit) prepares the blank it
#is given in the same way, with 'vars' = the first two column names of the result's 'Chromatogram', so that the S/N ratios of the
#peaks it changes are measured as the detection measured them.
.blank_prep <- function(blank, vars) {
  if(!is.data.frame(blank) || ncol(blank) < 2) stop("Argument 'blank' must be a data.frame holding the time and the signal of the blank injection!")
  blank <- if(all(vars %in% colnames(blank))) blank[, vars] else blank[, 1:2]
  blank <- blank[is.finite(suppressWarnings(as.numeric(blank[[1]]))) & is.finite(suppressWarnings(as.numeric(blank[[2]]))), , drop = FALSE]
  if(nrow(blank) < 10) stop("The blank injection holds fewer than 10 data points!")
  blank
}
#INTERNAL: one setting 'nm' (an argument name of chrom_detect, e.g. "asprat", "sn_win", "mpts") of the detection that made the
#result 'res' (the 'results' element of a chrom_detect() result), for the peak editor and .detect_plot(), which must work as that
#detection did. In this order: the value the detection used, kept in 'res$Detect_args' (every result made since the peak editor
#was added; the value as evaluated, so a setting passed in a variable is found too, and a NULL is returned as NULL); else, for an
#older result, the value written out in its call ('call', by default 'res$call': a constant, or c(), list(), rep() or a sign on
#constants; a variable or another expression in the call cannot be looked up); else the default of chrom_detect() (formals).
.detect_setting <- function(res, nm, call = res[["call"]]) {
  da <- res[["Detect_args"]]
  if(is.list(da) && nm %in% names(da)) return(da[[nm]])
  if((is.call(call) || is.list(call)) && nm %in% names(call)) {
    v <- call[[nm]]
    if(!is.language(v)) return(v)
    if(is.call(v) && all(all.names(v) %in% c("c", "list", "rep", "-", "+"))) {
      v <- tryCatch(eval(v, baseenv()), error = function(e) e)
      if(!inherits(v, "error")) return(v)
    }
  }
  eval(formals(chrom_detect)[[nm]], baseenv())
}
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: Tables and plot of a detection result (chrom_detect; reused by the peak editor)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the peak assignment of every data point and the data of every peak, from the chromatogram table 'data' (time, signal,
#corrected and smoothed signal, derivatives; without the Peak_ID columns) and the peak table 'peak_idres' (Peak_Extents: one row
#per peak, in retention order, with 'peak', 'ind_starts' and 'ind_ends'). 'Peak_ID' holds the number of the peak each point
#belongs to (0 outside the peaks); where two peaks share a boundary point (fused, shoulder or round peaks), that point belongs to
#the first one and 'Peak_IDsec' holds the number of the second (0 elsewhere). 'Peaks' is a list of the rows of 'data' from each
#peak's start to its end, named peak_1, peak_2, ... Returns list(Peak_ID, Peak_IDsec, Peaks, Chromatogram), the last being 'data'
#with both Peak_ID columns added (the 'Chromatogram' of the result). chrom_detect() builds its result with it, and the peak editor
#(lcqc_peak_edit) rebuilds these tables of an edited result with it, so both are built in the same way. 'data' may also be
#the 'Chromatogram' of a result: its old Peak_ID and Peak_IDsec columns are then dropped first (neither the new table nor the
#peaks keep them twice or carry the old numbers).
.detect_tables <- function(data, peak_idres) {
  if(any(colnames(data) %in% c("Peak_ID", "Peak_IDsec"))) data <- data[, !colnames(data) %in% c("Peak_ID", "Peak_IDsec"), drop = FALSE]
  #Add peak IDs to the main data, subset the columns to keep: RT, Signal, Smoothed Signal, Peak IDs, and append data to results list
  peak_idseq <- valley_idseq <- rep(0, nrow(data))
  #Also compile peak list
  peak_list <- list()

  for(i in seq(nrow(peak_idres))) {
    peak_idseq[peak_idres[i,"ind_starts"]:peak_idres[i,"ind_ends"]] <- peak_idres[i,"peak"]
    peak_list[[paste0("peak_",i)]] <- data[peak_idres[i,"ind_starts"]:peak_idres[i,"ind_ends"],]

    #Check if peaks are adjacent to each other (if affirmative, also add the appropriate flag to peak_idres)
    cond <- peak_idres[i-1,"ind_ends"]==peak_idres[i, "ind_starts"]
    if(length(cond)==0) cond <- FALSE else if(is.na(cond)) cond <- FALSE

    if(cond) {
      peak_idseq[peak_idres[i-1,"ind_ends"]] <- peak_idres[i-1,"peak"]
      valley_idseq[peak_idres[i-1,"ind_ends"]] <- peak_idres[i,"peak"]
    }
  }

  #Compile peak data.frame
  list(Peak_ID = peak_idseq, Peak_IDsec = valley_idseq, Peaks = peak_list,
       Chromatogram = cbind.data.frame(data, Peak_ID = peak_idseq, Peak_IDsec = valley_idseq))
}

#INTERNAL: the plot of the peak markers of a detection result ('Chromatogram' of the plots of chrom_detect): the chromatogram with
#the apex, inflection, upslope and boundary markers of every peak of 'res$Peak_Extents' and the amplitude limit
#('res$Amplitude_Limit'). 'res' is the 'results' element of a chrom_detect() result. A setting given here is used as it is (as
#chrom_detect() passes its own: a NULL 'asprat' is a free aspect ratio, and a 'plot_corr' that is not TRUE or FALSE stops as it
#did before). A setting not given is taken from the result: the time and signal names are the first two columns of its
#Chromatogram ('res$Chromatogram'), the baseline method follows the signal name in its third column, and 'plot_corr' and 'asprat'
#are those the detection used (.detect_setting: 'res$Detect_args', else the values written out in the call 'call', else the defaults of
#chrom_detect). 'plot_corr = TRUE' plots the baseline-corrected signal. Used by chrom_detect() and by the peak editor
#(lcqc_peak_edit), which redraws the plot of an edited result in the same way.
.detect_plot <- function(res, call = res[["call"]], vars, bline_method, plot_corr, asprat) {
  chr <- res[["Chromatogram"]]
  if(missing(vars)) {
    vars <- if(is.data.frame(chr) && ncol(chr) >= 2) colnames(chr)[1:2] else .detect_setting(res, "vars", call)
    if(is.null(vars) || any(vars %in% "auto")) vars <- eval(formals(chrom_detect)[["vars"]], baseenv())
  }
  if(missing(bline_method)) {
    bc <- if(is.data.frame(chr) && ncol(chr) >= 3) colnames(chr)[3] else ""
    pre <- paste0(vars[2], "_")
    bline_method <- if(startsWith(bc, pre)) substring(bc, nchar(pre) + 1) else .detect_setting(res, "bline_method", call)
  }
  if(missing(plot_corr)) plot_corr <- .detect_setting(res, "plot_corr", call)
  if(missing(asprat)) asprat <- .detect_setting(res, "asprat", call)

  #Determine plotting variables
  plot_vars <- if(plot_corr) c(vars[1], paste0(colnames(chr)[2], "_", bline_method)) else vars
  chrom_plot(chrom_df = chr, ptab = res[["Peak_Extents"]], chrom_vars = plot_vars, norm_chrom = FALSE, asprat = asprat,
             id = "peak", apex = "ind_finmax", inf = c("ind_linf", "ind_rinf"),
             ups = c("ind_lups", "ind_rups"), bound = c("ind_starts","ind_ends"),
             amp_line = res[["Amplitude_Limit"]], lablim = NA, plot_title = "Chromatogram with Peak Markers", draw = FALSE,
             lab = .detect_plot_lab(res[["Peak_Extents"]]))
}

#INTERNAL: the apex labels of the plot of the peak markers: NULL (the peak numbers) for a detection result, or, for a result edited
#by hand (lcqc_peak_edit, its 'edit' column), the peak numbers with "*" on the peaks an edit changed ("4*"; not on peaks that were
#only re-measured). Inside LCQC only: this plot is not part of the PDF report or a certificate (design/peak_editor_spec.md 5.6).
.detect_plot_lab <- function(pt) {
  ed <- if(is.data.frame(pt)) pt[["edit"]] else NULL
  if(!is.character(ed)) return(NULL)
  mark <- !is.na(ed) & ed != "recomputed"
  if(!any(mark)) return(NULL)
  paste0(pt[["peak"]], ifelse(mark, "*", ""))
}
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Detect, filter, and classify peaks automatically
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Automatic detection and classification of chromatographic peaks
#'
#' @description This function uses a combination of various custom and industry-standard algorithms to automatically detect, filter, and classify
#' chromatographic peaks using 1-dimensional data (only retention time and signal). This is the most complex function in \pkg{lcqc}.
#'
#' @param chrom A \code{data.frame} containing the chromatogram (e.g. an element of \code{$chromatogram} returned by
#' \code{\link{read_chrom}}), or the path to a .csv file. Must include x- and y-axis data variables as listed in \code{vars}.
#' @param vars Variable names of \code{chrom} corresponding to the retention time (x-axis) and signal (y-axis), in that order.
#' Defaults to \code{c("Time","Signal")}. When \code{"auto"}, the first two columns of \code{chrom} are used.
#' @param trange A \code{numeric} vector containing the retention time range of \code{chrom} to apply the workflow to. By default, the entire
#' chromatogram is processed. A missing (\code{NA}) or infinite end stands for the start or the end of the data.
#' @param det_bunch A \code{logical} switch. Should peak bunching be detected and mitigated? Defaults to \code{TRUE}.
#' Peak candidates closer together than a minimum distance are then merged into the tallest of them (the distance is the larger of
#' 10 data points and a quarter of \code{width_5_mean} from \code{\link{chrom_width}}, i.e. about 2.4 standard deviations of a
#' Gaussian peak, when the smoothing is estimated automatically; otherwise 10 data points),
#' unless they each have their own signal maximum with a real valley between them (see \code{\link{detect_bunch}}).
#' @param pnms \strong{Optional} \code{character} vector of peak names. Defaults to \code{NA}.
#' The number of peaks detected by the algorithm must be known before providing this parameter.
#' Thus, a "practice run" is recommended before any names are set. Names may also be added to existing \code{chrom_detect} output
#' via the helper function \code{\link{addnms}}.
#' @param bline_method Baseline correction method to use (if any). Defaults to \code{"none"}. Possible methods are:
#' \code{"als"}, \code{"chang"}, \code{"poly"}, or \code{"isrea"}. See \code{\link{chrom_bline}} for details.
#' @param bline_pars Parameters of the baseline correction. Set to \code{"default"} (sensible defaults). Otherwise, a \strong{named} \code{numeric}
#' vector of parameters unique to the chosen baseline correction method (\code{bline_method}). See \code{\link{chrom_bline}} for further details.
#' @param rm_neg A \code{logical} switch passed to \code{\link{chrom_bline}} (also in \code{\link{chrom_width}}): should baseline points
#' lying above the signal be lowered to the signal, so that the corrected signal does not go below zero? Defaults to \code{TRUE}.
#' Has no effect when \code{bline_method} is \code{"none"}.
#' @param smooth A \code{character} vector of length 2 specifying the smoothing method to use for signal and first/second derivatives, respectively.
#' Defaults to \code{rep("tri",2)} (triangular smoothing for both). A single \code{character} value may also be provided and the same method is then
#' applied to both signal and derivatives. Possible methods are \code{"rect"}, \code{"tri"}, \code{"sg_quad"}, \code{"sg_quart"}
#' (Savitzky-Golay; signal only, and only for regularly-spaced data) and \code{"none"}. For further details, see \code{\link{chrom_smooth}}.
#' @param mpts A \code{numeric} vector of length 2 specifying the number of points to survey on either side to confirm (or reject) detected
#' signal (\strong{first element}) and derivative (\strong{second element}) extremes (i.e. maxima and minima). A single \code{numeric} value
#' may also be provided and will then be used for both data types. Defaults to \code{c(3,3)}.
#' @param crosspts A \code{numeric} vector of length 2 specifying the number of points to survey on either side to confirm (or reject) detected
#' zero crossings (downcrosses and upcrosses) for signal (\strong{first element}) and derivatives (\strong{second element}).
#' Defaults to \code{c(2,2)}.
#' @param ma_pts,ma_passes The number of smoothing \strong{points} (\code{ma_pts}; a \code{numeric} vector of length 2, for the signal
#' and the derivatives) and \strong{passes} (\code{ma_passes}; a \code{numeric} vector of length 3, for the signal, the first and the
#' second derivative) to use to calculate smoothed signal and derivatives using the method(s) given in \code{smooth}.
#' The first element may also be set to \code{"auto"}, in which case \code{ma_pts} and/or \code{ma_passes} will be \strong{automatically} determined
#' via \code{\link{chrom_width}}. The second element must then be a \strong{number} specifying the starting points/passes to use in
#' \code{\link{chrom_width}}. The defaults for \code{ma_pts} and \code{ma_passes} are \code{c("auto",7)} and \code{c("auto",1)}, respectively.
#' Even numbers of points are increased by 1 (as in \code{\link{chrom_smooth}}).
#' @param sens A \code{numeric} vector of sensitivity parameters used for fine-tuning the first and second derivative peak detection thresholds
#' via function \code{\link{chrom_derlims}} (first two elements, respectively), and the amplitude limit obtained via \code{\link{chrom_amplim}}
#' (when \code{amp_thres} includes \code{"zscore"}). Defaults to \code{c(2,1,3)}.
#' @param amp_thres A \code{character} value/vector specifying method(s) to use for determination of the amplitude limit for peak detection.
#' \strong{One or more} of: \code{"quant"}, \code{"diff"}, or \code{"zscore"} (default; see \code{\link{chrom_amplim}} for details).
#' A \code{numeric} value is used directly as the amplitude limit. Without a baseline correction (\code{bline_method = "none"}), the
#' method(s) also give a second limit for the smoothed signal minus its local baseline (a running median over about three times
#' \code{width_5_mean} from \code{\link{chrom_width}}, at least 51 points), and a peak apex passes when it exceeds either limit, so
#' that small peaks on the low part of a falling baseline are not lost (the \code{information} gives both limits; the amplitude limit
#' drawn in the plots is the first one).
#' @param ampfrac A parameter for \code{\link{chrom_amplim}} that helps determine the amplitude threshold via method(s) specified in \code{amp_thres}.
#' @param der_thres A \code{character} vector of length 2 specifying the methods to use for determination of derivative-based peak detection thresholds
#' via \code{\link{chrom_derlims}}. The \strong{first} element must be one of \code{"vaz"}, \code{"zscore"}, or \code{"ncore"}, while possible values
#' for the \strong{second} element are \code{"none"}, \code{"all"}, \code{"iqr"}, \code{"quant"}, or \code{"sd"}.
#' @param apex_pars The \strong{liftoff} and \strong{touchdown} parameters (percentages, 0 to 100) of ApexTrack baseline expansion
#' (Waters Corporation, 2017; see \strong{References} and \code{\link{apexbnds}}). The baseline of every peak is expanded outwards from its
#' inflection points until the difference between the slope of the signal at the start (end) and the slope of the baseline falls to
#' \code{apex_pars[1]} (\code{apex_pars[2]}) percent of that difference at the left (right) inflection point. This is the only stop
#' criterion, so the boundary search itself does not depend on a linear drift of the signal (the automatic smoothing width still can).
#' The thresholds are never lower than the noise level of the smoothed first derivative (its median absolute deviation over the whole
#' trace, which crowded peaks and a curved baseline raise), or 1 % of the peak's own slope difference at the inflection point where that is
#' lower: at 0, the expansion ends where the slope difference merges with the baseline noise (for a small peak, where it falls to 1 %
#' of its value at the inflection point). On a curved baseline that was not
#' corrected (e.g. a broad hump), the boundaries can still lie further out than on a flat one. Where the baselines of neighbouring peaks found in this way
#' overlap, the peaks are fused: their common baseline runs from the start of the first to the end of the last peak and is expanded further
#' with the liftoff threshold of the first and the touchdown threshold of the last peak, and the valley drop line between two fused peaks is
#' placed at the lowest point of the (smoothed) signal above that common baseline. Larger values give narrower peaks; at 0, the end of a
#' tailing peak can lie far out in its tail. Defaults to \code{c(0, 0.1)}, as in the app (chosen by comparison with LabSolutions peak
#' tables and synthetic peaks of known area).
#' @param rej A \strong{named} \code{numeric} vector specifying peak filters to apply for selective peak removal (carried out after boundary detection and classification, in two groups).
#' Possible names are:
#' \enumerate{
#' \item Group 1: minimum height (\code{"ht"}) and S/N ratio (\code{"sn"}), both measured from the baseline of the peak's group (below), not from zero signal, so that a signal offset does not inflate them.
#' \item Group 2: inflection point width (\code{"wd"}, in data points) and peak area (\code{"pa"}; between the inflection points only, above the baseline of the peak's group, in signal units times the time unit).
#'}
#' The S/N ratio is calculated as in the European Pharmacopoeia and the USP: S/N = 2H/h, with H the peak height above the baseline of
#' its peak group (below) and h the peak-to-peak noise of the signal (before baseline correction and smoothing) outside the peaks: every
#' part of the signal outside the peaks (of at least 10 points) is taken around a straight line through it, in pieces of at most 5 times
#' the typical peak width at half height (that of the tallest quarter of the peaks); the pieces are joined and cut into stretches of that
#' length, and h is the median range over these stretches (the smaller of the medians with and without a margin of one typical width at half
#' height next to each peak, where its tail still runs; one recording step when the signal is recorded in steps coarser than its noise;
#' see \code{\link{noise_calc}}). The \code{information} gives h, the stretch length and the number of stretches (and warns when there are
#' only one or two).
#' When the noise cannot be estimated (no part of the signal outside the peaks is at least 10 points long, or it has no noise),
#' the S/N ratios are \code{NA} and the S/N filter is not applied; the \code{information} says so.
#' The stretch length is \code{sn_win} (5 by default) widths at half height. With a \code{blank} injection, h is instead measured as
#' the harmonized USP <621> / Ph. Eur. 2.2.46 / JP 2.00 chapters define it: the peak-to-peak range of the blank signal over \code{sn_win}
#' widths at half height of each peak, centred on its retention time (see \code{\link{blank_noise}}); each peak then has its own h, and
#' a peak whose window the blank does not cover gets \code{NA}. The S/N filter uses these values.
#' Round peaks (type R) mostly have no inflection points: their width and area cannot be measured (\code{NA}), and the width and
#' area filters never remove them. Other peaks without both inflection points fail these filters.
#' Heights, S/N ratios and areas are measured as in Empower and the pharmacopoeias: from the baseline of the peak's group (cluster) of
#' fused peaks, whatever the peak type (a baseline-resolved peak is a group of its own), so the height of a fused, shoulder or round peak
#' reaches down to the baseline under its group, not to the valley next to it. That baseline is the straight line from the group's start
#' to its end, drawn under the smoothed signal (where the signal dips below that line, e.g. on a drifting signal that was not
#' baseline-corrected, it runs through those lowest points instead). The height is the signal after baseline correction but before
#' smoothing (smoothing lowers the tops of narrow peaks) at the top, minus that baseline; the area (between the inflection points only,
#' in signal units times the time unit of the data) is measured on the same signal. The heights, S/N ratios and areas are the columns
#' \code{pk_ht}, \code{sn_ratio} and \code{top_pa} of \code{Peak_Extents}. A value that is not above the baseline it is measured from cannot
#' be measured: it is \code{NA}, and the peak is never removed by the filter for it (the \code{information} says how many).
#' A baseline-resolved or fused candidate whose top does not rise above the straight line between its own start and end is no real peak
#' (a bump without a dent between it and its neighbour: a candidate without a top of its own that shows such a dent is typed a shoulder, "S", instead; noise on the flank of a peak; a sag on a drifting signal): it is always merged into the neighbouring peak it shares a boundary with, or else removed, also when no
#' filter is set, and so are peaks whose top lies below zero signal and whose height is not above the noise h (S/N not above 2; the \code{information}
#' says how many): a real peak is kept whatever the signal level, so that detection does not depend on a signal offset.
#' The filters use the values (and peak types and groups) found before the clean-up of the detection (a kept peak taking over the boundary
#' of a removed neighbour; the removal of peaks whose start or end could not be found); the values in \code{Peak_Extents} are measured again
#' once the boundaries and groups are final, so they can differ from those the filters used where a peak group changed.
#' Negative peaks (dips below the baseline) and crossover (X) boundaries are not detected.
#' Filters set to \code{NA} are not applied. By default, all filters are \code{NA}, as in the app (Empower has no minimum-width
#' filter either); filters that are not named keep these defaults. \code{"wd"} may also be \code{"auto"}: half the minimum inflection
#' point width estimated by \code{\link{chrom_width}} (the full width, estimated at a different smoothing, removed the narrowest real
#' peak itself when it came out a point narrower at the detection smoothing).
#' @param npeaks Target number of peaks (Target Peaks mode, as the Max. Peaks filter of Shimadzu LabSolutions): \code{NA} (default;
#' the peaks are kept or removed by \code{rej} only) or a whole number from 1 to 100. After the filters of \code{rej}, the \code{npeaks}
#' largest candidate peaks are kept, ranked by their area (or height, see \code{npeaks_by}) above the straight line between their own
#' start and end on the smoothed signal (not from the group baseline, so that a bump on the flank of a large peak does not inherit that
#' peak's tail; a front shoulder whose boundary lies above its neighbour's inflection point keeps a little of that flank, so its area is
#' somewhat too large). That line runs up to the valley of a fused peak and would cut off much of the area of fused peaks of similar
#' size (e.g. a critical pair): fused peaks next to one whose own height differs by less than a factor of 2, with a clear valley
#' between them (at most 0.7 times the lower top), are ranked by their area above the straight line under these peaks together,
#' divided at the valleys between them, when that is larger (\code{own_area} of
#' the candidates). A small fused peak on the tail or front of a peak more than twice its own height (a rider) is ranked by its area
#' above an exponential skim of that peak's flank (as an exponential skim in Empower or LabSolutions would integrate it), when that is
#' larger: the straight line between its own start and end starts high on that flank and cuts off much of it, so that a smaller
#' isolated impurity could outrank it. The
#' skim is not used when the straight line under the pair starts or ends at the bottom of a dip, as next to a solvent front, or when
#' the rider's own S/N ratio is below 6; the rider is then ranked by its own area. Only candidates with a start and an end, a measurable area of their own, at least 5 points and an S/N ratio of
#' their own height of at least \code{tp_minsn} are ranked (when the noise cannot be estimated: at least 1 % of the tallest own height;
#' when no candidate reaches the floor, all measurable ones are ranked). An exact tie goes to the earlier peak, so, within the same
#' detection run, the peaks kept for \code{npeaks} are always among those kept for \code{npeaks + 1} (a larger target can make the
#' detection be repeated with more permissive settings, see \code{tp_escalate}, whose candidates can differ). The other candidates are removed: a shoulder, fused or round
#' candidate is merged into the kept peak it shares a boundary with (whose start or end then extends over it) when it is lower and not
#' wider than that peak and its outer boundary lies lower on the signal, as for the filters; a baseline-resolved one is returned to the
#' baseline; one that cannot be merged leaves a gap, and its group is split there. The heights, areas and S/N ratios of
#' \code{Peak_Extents} are then measured as usual (from the group baseline), so their order can differ from the ranking. Count every
#' compound of the mixture, including the void marker (e.g. uracil) if it should be reported, and start \code{trange} after the solvent
#' front or injection disturbance. When fewer candidates than \code{npeaks} are found, all of them are kept (see \code{tp_escalate}).
#' The \code{information} explains the selection (lines starting with "Target peaks:"), and \code{Target_Peaks} in the results holds
#' the details.
#' @param npeaks_by The ranking measure of \code{npeaks}: \code{"area"} (default, as in most chromatography data systems; keeps late,
#' broad and tailing peaks) or \code{"height"}.
#' @param tp_minsn The S/N floor of the candidates ranked for \code{npeaks}: the S/N ratio (2H/h) of a candidate's own height H above the
#' straight line between its own start and end, with the noise h of the chromatogram (also when a \code{blank} is given). Defaults to
#' 3 (detection limit); \code{NA} switches the floor off.
#' @param tp_escalate A \code{logical} switch (default \code{TRUE}). With \code{npeaks}: when fewer candidates than \code{npeaks}
#' reach the S/N floor, the detection is repeated once with more permissive settings: without peak bunching and with \code{sens} of
#' \code{c(max(1, sens[1]/2), min(10, 2*sens[2]), min(10, 2*sens[3]))} (never less sensitive than \code{sens}; level \code{"L2"}),
#' or, when \code{sens} cannot be made more sensitive, only without peak bunching (level \code{"L1"}; not repeated when
#' \code{det_bunch} is already \code{FALSE}). The amplitude threshold is not changed. The repeated run is used when it has more
#' candidates above the S/N floor than the first, else the first; the
#' \code{information} says so. A run that stops with an error of class \code{"lcqc_detect_error"} counts as no candidates; when both
#' stop, the last error is given.
#' @param asprat Aspect ratio of plots (defaults to \code{0.71}).
#' @param rej_logic A \code{character} vector of length 2 specifying the logic used to combine the filters within each of the two groups of \code{rej} (a peak rejected by either group is removed).
#' Possible values are \code{"OR"} or \code{"AND"}. Defaults to \code{rep("OR",2)}. A single value may also be provided, in which case the same logic will
#' be applied to both groups.
#' When the filters reject a shoulder or fused peak, the kept peak next to it takes over the outer boundary of the
#' rejected peak if that boundary lies lower on the signal, so that the kept peak does not start or end on its own flank.
#' @param zscore_pars Either \code{"default"} or a \code{list} providing the parameters to use for \code{\link{z_optim}}: the lag range (as fractions of the number of data points), the threshold range, the peak and noise thresholds (fractions), and optionally, as a fourth element, the influence (0 to 1; default 0).
#' \code{"default"} stands for \code{list(seq(0.01, 0.05, 0.005), seq(1, 6, 0.5), c(0.02, 0.005))}: 99 runs, with lags of 1 to 5% of
#' the data points and thresholds of 1 to 6 (the Shiny app uses 9 runs around the lag and threshold set in it).
#' @param fchrom Either \code{NA} (default; no FastChrom correction), \code{"auto"} (the critical width is the narrowest inflection-point width of the detected peaks), or a \code{numeric} critical width (in data points) to use for FastChrom baseline correction of the peak boundaries. Boundaries only move inwards, never past a peak apex.
#' Applies to resolved peaks only. See \code{\link{fastchrom_bline}} for details.
#' @param blank \strong{Optional} chromatogram of a blank injection (a \code{data.frame}; the columns named in \code{vars}, or else its
#' first two columns, are taken as time and signal, in the time unit of \code{chrom}). When given, the noise h of the S/N ratios is
#' measured on it (see \code{rej}). Defaults to \code{NULL} (the noise of \code{chrom} itself).
#' @param sn_win The length of the noise window of the S/N ratios, in peak widths at half height (at least 5 in the pharmacopoeias).
#' Defaults to 5.
#' @param plot_corr A \code{logical} switch. Should the baseline-corrected signal be plotted?
#' When \code{FALSE} (default), the original signal is plotted instead.
#' @param plotset A \code{character} string specifying whether data is visualized/shown.
#' One of \code{"make"} (generates plots without printing; default), \code{"print"} (generates and prints plots), or \code{"none"}.
#'
#' @return A \strong{list of lists} containing named elements \code{results} and \code{plots}.
#' The latter includes 3 \code{ggplot}-class plot objects: the chromatogram with detected peak markers (\code{Chromatogram}) as well as
#' both first and second derivative-based noise plots (\code{FD_noise} and \code{SD_noise}), plus the baseline correction plot
#' (\code{Baseline_Plot}) when \code{bline_method} is not \code{"none"}. With \code{plotset = "none"}, it is a message instead.
#' Element \code{results} contains the following elements in a \code{list}:
#' \describe{
#'  \item{Chromatogram}{The chromatogram \code{data.frame} containing retention times, signal, baseline-corrected signal (column named after the
#'  signal and \code{bline_method}, e.g. \code{Signal_none}), smoothed signal (\code{Smooth_} and the method, e.g. \code{Smooth_tri}; a copy of the
#'  baseline-corrected signal when the method is \code{"none"}), original (\code{FDs}, \code{SDs}) and smoothed (\code{FDs_smooth}, \code{SDs_smooth};
#'  copies of the original ones when \code{smooth[2]} is \code{"none"}) first/second derivatives, and peak ID assignments.}
#'  \item{Derivative_Noise}{A 2-column \code{data.frame} containing the first and second derivative noise from \code{\link{chrom_derlims}}.}
#'  \item{Peaks}{A \code{list} of \code{data.frame} objects, each containing data for an individual detected peak. This includes retention time, original and (if any) smoothed signals, and associated first/second derivatives.}
#'  \item{Peak_Extents}{A \code{data.frame} containing key information about the detected peaks as detailed in \code{\link{peakfind}} (such as peak types, boundary types, inflection and upslope points etc.).
#'  Peak types (\code{ptype}) and left/right boundary types (\code{lb_type}, \code{rb_type}) are \code{"B"} (baseline-resolved),
#'  \code{"F"} (fused), \code{"S"} (shoulder) or \code{"R"} (round). Peaks are divided into baseline-resolved \code{group}s: a boundary
#'  shared by neighbouring peaks is never a baseline (\code{"B"}) boundary, and a peak is of type \code{"B"} only if both its boundaries are.
#'  Neighbouring peaks between which the signal comes back to the baseline (to within 5% of the lower of the two peaks, 3 noise
#'  standard deviations, or a peak-to-peak noise h estimated as for the S/N ratio, above the baseline of their group) are baseline-resolved: the first one ends where its
#'  signal comes back to that baseline and the next one starts where the signal leaves it again (the baseline between them belongs to
#'  neither; never inside their inflection points). A shoulder or round peak is only split off its neighbour when the signal between their second derivative minima
#'  sinks below the straight line between them by at least 1% of the height of their peak group. Every peak found gets a type. A
#'  first or last peak outside all peak boundaries (e.g. one cut off by the start or end of the data) starts or ends where the signal
#'  before or after it stops falling (or at the first or last data point, where the signal rises towards it). A peak whose start or end still cannot be found
#'  is removed, and the \code{information} lists the retention times of such peaks.
#'  The peak area \code{top_pa}, height \code{pk_ht} and S/N ratio \code{sn_ratio} are those the filters of \code{rej} use (see there).}
#'  \item{Amplitude_Limit}{The \code{numeric} peak detection amplitude limit.}
#'  \item{Derivative_Limits}{A \code{list} with lower and upper peak detection thresholds derived from first and second derivatives (elements \code{FD} and \code{SD}, respectively).}
#'  \item{Zscore_Limits}{A \code{numeric} vector of starting and ending retention times of peak regions derived from \code{\link{z_optim}}.}
#'  \item{information}{A \code{character} string containing summary information about the results.}
#'  \item{call}{The function call.}
#'  \item{Noise_h}{The noise h of the S/N ratios (a single \code{numeric}, see \code{rej}): \code{NA} with a \code{blank} (each
#'  peak then has its own h) or when the noise could not be estimated. Kept so that the S/N ratios of manually edited peaks are
#'  measured with the same h.}
#'  \item{Marker_w}{The width (in data points) passed to the merging of the peak markers and to the detection of peak bunching
#'  (\code{\link{markmerge}}, \code{\link{detect_bunch}}; a single \code{numeric}), or \code{NA} when none was passed and their
#'  default applies. Kept so that the markers of manually split or added peaks are found in the same way.}
#'  \item{Detect_args}{A \code{list} of the settings the detection used, as evaluated: \code{plot_corr}, \code{asprat},
#'  \code{sn_win}, \code{mpts}, \code{crosspts} and \code{smooth} (as used, e.g. after a Savitzky-Golay smoothing was replaced).
#'  Kept so that manually edited peaks are measured and plotted with the same settings, also when they were passed in variables.}
#'  \item{Target_Peaks}{Only with \code{npeaks}: a \code{list} of \code{summary} (\code{npeaks}, \code{npeaks_by}, \code{tp_minsn},
#'  \code{n_pool}: the number of candidates ranked, \code{n_kept}, \code{gap}: the size of the largest removed candidate over that of
#'  the smallest kept one, \code{kstar}: the number of clearly larger candidates when that casts doubt on \code{npeaks} (a clear drop
#'  in size after more candidates than \code{npeaks}, or after fewer while the cut at \code{npeaks} is no clear drop), or the number
#'  of candidates when all are of similar size (then \code{kstar_level} is \code{TRUE}), \code{lod_relaxed}:
#'  whether the S/N floor had to be relaxed, \code{level}: the run used, \code{sens} and \code{det_bunch} of that run),
#'  \code{candidates} (a \code{data.frame} with one row per candidate peak: \code{cand}, \code{rt}, \code{ptype} (before the
#'  filters), \code{own_area}, \code{own_height} and \code{own_sn} above the straight line between its own start and end (the
#'  ranking area of fused peaks of similar size: above the line under them together, divided at the valleys; see \code{npeaks}),
#'  \code{score_pct} (the ranking measure in % of the largest), \code{rank}, \code{status} (\code{"kept"}, \code{"merged"} into the
#'  peak number \code{merged_into} of \code{Peak_Extents}, \code{"baseline"}, \code{"not_eligible"} with a \code{reason},
#'  \code{"filtered"} by \code{rej} or as no real peak, or \code{"no_bounds"}), \code{reason} and \code{merged_into}) and
#'  \code{runs} (a \code{data.frame} of the detection runs: \code{level}, \code{det_bunch}, \code{sens}, \code{n_pool}: the candidates
#'  above the S/N floor (0 when the floor had to be relaxed), \code{n_ranked}: the candidates ranked, \code{n_kept} and \code{error}).}
#' }
#' When no peak can be detected in the (selected range of the) data, e.g. because the signal is constant, or the filters
#' removed every peak, the function stops with a plain-language message in an error condition of class
#' \code{"lcqc_detect_error"}. Points with a missing or infinite time or signal value are removed before processing.
#' The same kind of message is given when the time or signal column does not contain numbers, when no usable point is left,
#' or when the retention times decrease anywhere (repeated values are accepted).
#' @export
#'
#' @references
#' Pirttilä, K., Balgoma, D., Rainer, J., Pettersson, C., Hedeland, M., Brunius, C. (2022), 'Comprehensive Peak Characterisation (CPC) in Untargeted LC-MS Analysis', \emph{Metabolites} \strong{12} (2), article 137, DOI: \url{https://www.doi.org/10.3390/metabo12020137}.
#'
#' Waters Corporation (2017), 'Empower Software Data Acquisition and Processing Theory Guide', document 715005481 (Rev. A), available at: \url{https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data (accessed 19.04.2024)}.
#'
#' @seealso This workflow uses a multitude of exported and \strong{un}exported functions:
#'\describe{
#' \item{Exported}{\code{\link{chrom_width}}, \code{\link{chrom_smooth}}, \code{\link{chrom_bline}}, \code{\link{chrom_deriv}}, \code{\link{z_optim}},
#' \code{\link{chrom_amplim}}, \code{\link{chrom_derlims}}, \code{\link{fastchrom_bline}}}
#' \item{Unexported}{\code{\link{peakmark}}, \code{\link{peakfind}} and its constituent functions}
#'}
#'
#' @examples
#' #LC chromatogram (with FastChrom baseline correction)
#' reslc1 <- chrom_detect(lcqc::simlc1, vars = c("Time","Signal"), fchrom = 1)
#'
#' #GC chromatogram
#' resgc <- chrom_detect(lcqc::exgc2, vars = c("Time","Signal"), det_bunch = FALSE)
#'
#' #GC chromatogram with baseline correction
#' resgc2 <- chrom_detect(lcqc::exgc1, vars = c("Time","Signal"),
#' bline_method = "als", det_bunch = FALSE)
#'
#' #Target number of peaks: keep the 3 largest peaks (by area)
#' res3 <- chrom_detect(lcqc::exlc1, npeaks = 3)
#' res3$results$Target_Peaks$candidates
#'
#' @importFrom data.table fread
chrom_detect <- function(chrom, vars = c("Time", "Signal"), trange = range(chrom[,vars[1]]), det_bunch = TRUE, pnms = NA,
                         bline_method = "none", bline_pars = "default", smooth = rep("tri",2), mpts = c(3,3), crosspts = c(2,2),
                         ma_pts = c("auto",7), ma_passes = c("auto",1), sens = c(2,1,3), amp_thres = "zscore", ampfrac = 0.05,
                         der_thres = c("ncore", "iqr"), apex_pars = c(0,0.1), rej = c(wd = NA, pa = NA, sn = NA, ht = NA),
                         asprat = 0.71, rej_logic = rep("OR",2), zscore_pars = "default", plot_corr = FALSE, plotset = "make",
                         fchrom = NA, rm_neg = TRUE, blank = NULL, sn_win = 5, npeaks = NA, npeaks_by = c("area", "height"),
                         tp_minsn = 3, tp_escalate = TRUE) {

  #Generate function call
  cl_rec <- match.call()

  #Target number of peaks: check the arguments; with escalation, the detection is run (and repeated if needed) by .tp_escalate
  #(with the evaluated arguments the user gave, before any of them is changed below)
  .tp_check_args(npeaks, tp_minsn, tp_escalate, pnms)
  npeaks_by <- match.arg(npeaks_by)
  if(!is.na(npeaks) && isTRUE(tp_escalate)) {
    args <- mget(names(as.list(cl_rec))[-1], envir = environment())
    return(.tp_escalate(args, cl_rec))
  }

  #Load data
  if(!is.object(chrom) & is.character(chrom)) {
    if(file.exists(chrom) & grepl("\\.csv$", chrom)) chrom <- fread(chrom, data.table = FALSE)
  }
  #A data.table or tibble returns a one-column table (not a vector) for chrom[,name]: use a plain data.frame
  if(is.data.frame(chrom)) chrom <- as.data.frame(chrom)

  #Preliminary checks
  if(any(zscore_pars %in% "default")) zscore_pars <- list(seq(0.01, 0.05, 0.005), seq(1, 6, 0.5), c(0.02, 0.005))

  if(!is.character(rej_logic)|!all(rej_logic %in% c("OR", "AND"))){
    stop("Argument 'rej_logic' must be a character vector of length 2 with possible values: 'AND', 'OR'!")
  } else if(length(rej_logic)!=2) {
    cat("Argument 'rej_logic' must be a character vector of length 2 but instead is of length ", length(rej_logic), "! Duplicating first element...")
    rej_logic <- rep(rej_logic[1],2)
  }

  if(!isTRUE(plot_corr) && !isFALSE(plot_corr)) stop("Argument 'plot_corr' must be logical!")
  if(!isTRUE(is.numeric(sn_win) && length(sn_win) == 1 && is.finite(sn_win) && sn_win > 0)) stop("Argument 'sn_win' must be a positive number!")
  #(.blank_prep: the time and signal columns of the blank, finite rows only; shared with the peak editor)
  if(!is.null(blank)) blank <- .blank_prep(blank, vars)
  if(!is.logical(rm_neg) || length(rm_neg)!=1 || is.na(rm_neg)) stop("Argument 'rm_neg' must be TRUE or FALSE!")

  if((!length(zscore_pars) %in% 3:4 & is.list(zscore_pars)) | (length(zscore_pars)!=2 & is.atomic(zscore_pars)) | (!is.atomic(zscore_pars) & !is.list(zscore_pars))) {
    stop("Z-score algorithm parameters ('zscore_pars') must be either a numeric list of length 3 (or 4, with the influence) or numeric vector of length 2!")
  }

  if(!all(bline_method %in% c("als", "chang", "poly", "isrea", "none"))) {
    stop("Baseline correction method not recognised! Available options are: 'als', 'chang', 'poly', 'isrea', 'none'!")
  }

  if(!all(smooth %in% c("rect", "tri", "sg_quad", "sg_quart", "none"))) {
    stop("The type of smoothing to be used for the signal is not provided in the correct format! Allowed values: 'rect', 'tri', 'sg_quad', 'sg_quart', 'none'...")
  }

  if(any(smooth[2] %in% c("sg_quad", "sg_quart"))) {
    stop("Savitzky-Golay smoothing ('sg_quad' or 'sg_quart') is not supported for derivatives! Use 'tri' or 'rect' instead!")
  }

  if(!any(c("quant", "diff", "zscore") %in% amp_thres) & !is.numeric(amp_thres)) {
    stop("Amplitude threshold method not recognised! Possible character values: 'diff', 'zscore', and/or 'quant'!")
  } else if(is.numeric(amp_thres)) {
    cat("\nA numeric value of 'amp_thres' was entered! Treating as a manual threshold...")
  } else if(any(amp_thres %in% c("diff","quant")) & !is.numeric(ampfrac)) stop("Argument 'ampfrac' must be a numeric value when 'amp_thres' includes 'diff' or 'quant'!")

  if(!any(c("vaz", "zscore", "ncore") %in% der_thres[1])) {
    stop("Derivative threshold calculation method not recognized! Available methods: 'vaz', 'zscore', 'ncore'.")
  }

  if(is.character(der_thres) & length(der_thres)==1) {
    cat("\nDerivative threshold refinement method not provided! Using the default value: 'iqr'.")
    der_thres[2] <- "iqr"
  }

  if(!any(c("all", "iqr", "quant", "sd", "none") %in% der_thres[2])) {
    stop("Derivative threshold refinement method not recognized! Available methods: 'all', 'none', 'iqr', 'quant', 'sd'.")
  }

  if(!any(vars %in% "auto") & length(vars)<2) {
    stop("Time and signal variable names are not provided in the correct format!")
  } else if(any(vars %in% "auto")) {
    vars <- colnames(chrom)[1:2]
  }
  data <- cbind.data.frame(chrom[,vars[1]], chrom[,vars[2]])
  colnames(data) <- vars
  #A column with no values at all is read as logical NA: treat it as numeric (it is then reported as having no usable points)
  for(j in 1:2) if(is.logical(data[,j]) && all(is.na(data[,j]))) data[,j] <- as.numeric(data[,j])
  if(!is.numeric(data[,1]) || !is.numeric(data[,2])) {
    .detect_stop("The time and signal columns must contain numbers. Check which columns were chosen as time and signal.")
  }

  if(!is.numeric(ma_pts) & !any(ma_pts %in% "auto")) {
    stop("Argument 'ma_pts' must be a numeric vector of length 2 or set to 'auto'!")
  } else if(is.numeric(ma_pts)) {
    if(any(is.even(ma_pts))) {
      cat("\nThe number of moving average or Savitzky-Golay smoothing points must be an odd integer! Adjusting...")
      ma_pts[which(is.even(ma_pts))] <- ma_pts[which(is.even(ma_pts))]+1
      cat("\nNumbers of points for smoothing adjusted to: ", paste0(ma_pts, collapse = ", "), "...", sep = "")
    }
  } else if(is.numeric(ma_pts) & length(ma_pts)!=2) {
    cat("\nParameter 'ma_pts' is of incorrect length. Duplicating the first element...")
    ma_pts <- rep(ma_pts[1], 2)
  } else if(any(ma_pts %in% "auto") & length(ma_pts)!=2) stop("When 'ma_pts' is set to 'auto', the second element must be a numeric start point!")

  if(!is.numeric(mpts) | length(mpts)!=2) stop("The consecutive points required to define maxima/minima peak markers ('mpts') must be a numeric vector of length 2!")
  if(!is.numeric(crosspts) | length(crosspts)!=2) stop("The consecutive points required to define derivative up-/down-crosses ('crosspts') must be a numeric vector of length 2!")

  if(!is.numeric(ma_passes) & !any(ma_passes %in% "auto")) {
    stop("The number of passes for smoothing should either be a numeric vector of length 3, or set to 'auto'!")
  } else if(is.numeric(ma_passes) & length(ma_passes)!=3) {
    cat("\nNumeric parameter 'ma_passes' is of incorrect length (must be of length 3). Duplicating the first element...")
    ma_passes <- rep(ma_passes[1], 3)
  } else if(any(ma_passes %in% "auto") & length(ma_passes)!=2) stop("When 'ma_passes' is set to 'auto', the second element must be a numeric start point!")

  if(!is.numeric(sens)) {
    stop("The sensitivity parameter 'sens' must be a numeric vector of length 3!")
  } else if(length(sens)!=3) {
    cat("\nThe senstivity parameter 'sens' is of incorrect length (must be of length 3). Duplicating the first element...")
    sens <- rep(sens[1], 3)
  }

  if(length(unique(round(diff(data[,1])),2))>2 & any(c("sg_quad", "sg_quart") %in% smooth[1])) {
    cat("\nSavitzky-Golay (SG) smoothing only possible for regularly-spaced data! Switching to Rectangular ('rect')...")
    smooth <- rep("rect", 2)
  }

  if(!is.atomic(rej) | length(rej)>4 | length(rej)<1 | !all(names(rej) %in% c("wd", "pa", "sn", "ht"))) {
    stop("List of rejection thresholds ('rej') must be a NAMED vector of length 1-4! Possible names are: 'wd', 'pa', 'sn', 'ht'.")
  } else {
    def_rej <- c(wd = NA, pa = NA, sn = NA, ht = NA)
    #(filters that are not named keep their defaults; rej[...] by position picked the wrong or no element)
    rej <- c(as.list(rej), as.list(def_rej[!names(def_rej) %in% names(rej)]))
    w_rej <- if(!any(is.na(rej[["wd"]])) & rej[["wd"]]!="auto") as.numeric(rej[["wd"]]) else rej[["wd"]]
    pa_rej <- as.numeric(rej[["pa"]])
    sn_rej <- as.numeric(rej[["sn"]])
    ht_rej <- as.numeric(rej[["ht"]])
  }

  #Create a vector to store information
  information <- c()

  #Drop points with a missing or infinite time or signal value (these made the marker searches fail with internal errors)
  fin_chk <- is.finite(data[,1]) & is.finite(data[,2])
  if(!all(fin_chk)) {
    cat("\n", sum(!fin_chk), " data points with a missing or infinite time or signal value were removed!", sep = "")
    information <- paste0(information, sum(!fin_chk), " data points with a missing or infinite time or signal value were removed.")
    data <- data[fin_chk,]
  }
  if(nrow(data)==0) .detect_stop(paste0("The chromatogram has no usable data points: every point has a missing or invalid time or signal value. ",
                                        "Check the file and the columns chosen as time and signal."))

  #A missing (or infinite) end of the time range means 'up to the end of the data'
  if(is.numeric(trange) && length(trange)==2) trange[!is.finite(trange)] <- range(data[,1])[!is.finite(trange)]

  #The retention times must not decrease (repeated values, e.g. from rounded exports, are accepted)
  if(is.unsorted(data[,1]) || (nrow(data)>1 && length(unique(data[,1]))<2)) {
    .detect_stop(paste0("The retention time values must increase from one data point to the next (they are unsorted, reversed or all the same). ",
                        "Check the time column."))
  }

  #Time range setting
  if(is.numeric(trange) & length(trange)==2) {
    information <- paste0(information, if(length(information)) "\n", "The chromatogram was truncated between RT thresholds: ", paste0(round(trange,3), collapse = ", "), ".")
    data <- data[data[,1]>=trange[1] & data[,1]<=trange[2],]
    if(nrow(data)==0) .detect_stop("No data points lie inside the selected retention time range. Please adjust the range.")
    rownames(data) <- NULL
  }

  #Preparing RT and signal data
  sig <- data[,2]
  rtime <- data[,1]

  #Inputs that cannot contain peaks: stop with a plain-language message (these used to fail with internal errors)
  if(length(unique(sig[is.finite(sig)]))<2) {
    .detect_stop(paste0("The signal is constant (for example all zero) in the selected retention time range, so there are no peaks to detect. ",
                        "Check that the right chromatogram (wavelength, m/z or channel) was chosen, or widen the retention time range."))
  }

  #Automatic determination of smoothing windows and passes
  #When no clear peak is available for this estimate, stop with a plain-language message if the estimate is needed
  #(automatic smoothing or automatic width filter); otherwise carry on without it
  autowd_needed <- (any(c(ma_pts, ma_passes) %in% "auto") & !all(smooth %in% "none")) | (!is.na(w_rej) & w_rej=="auto")
  autowd <- tryCatch(chrom_width(rtime = rtime, sig = sig, bcorr = bline_method, bpars = bline_pars, smooth_method = if(all(smooth %in% "none")) c("tri","tri") else smooth,
                                 start_smooth = c(as.numeric(ma_pts[2]), as.numeric(ma_passes[2])), ampfrac = 0.05, rm_neg = rm_neg),
                     error = function(e) {
                       if(autowd_needed) .detect_stop(paste0("Peak width and smoothing settings could not be estimated automatically: no clear, ",
                                                             "well-shaped peak was found in the selected data (the signal may be only noise, a drift, ",
                                                             "a step, or too short). Check the chromatogram and its retention time range, or set the ",
                                                             "smoothing points/passes and the peak width filter manually."))
                       setNames(rep(NA_real_, 5), c("points", "passes", "width_5_mean", "width_5_min", "width_inf"))
                     })

  #Retrieving the inflection point width in case the peak rejection width criterion is set to "auto": half the narrowest inflection
  #point width (the full width, found at another smoothing, removed the narrowest real peak on a difference of a point or two)
  if(!is.na(w_rej) & w_rej=="auto") {
    w_rej <- max(1, floor(autowd[["width_inf"]]/2))
    information <- paste0(information, paste0("\nHalf the minimum inflection point width, ", w_rej, " points, was calculated and later used for width-based peak filtering."))
  }

  if(any(c(ma_pts, ma_passes) %in% "auto") & !all(smooth %in% "none")) {
    cat("\nAuto-estimating smoothing window width and/or number of smoothing passes...")
    if(any(ma_pts %in% "auto")) {
      ma_pts <- rep(autowd["points"], 2)
      pt_text <- unique(ma_pts)
    } else pt_text <- "No calculation carried out for "

    if(any(ma_passes %in% "auto")) {
      ma_passes <- rep(autowd["passes"], 3)
      pass_text <- unique(ma_passes)
    } else pass_text <- "No calculation carried out for "

    cat("\nCalculated values were: ", pt_text, " points and ", pass_text, " passes!", sep = "")
    autoest_suffix <- "(estimated automatically via 'chrom_width')."
  } else autoest_suffix <- "(set manually)."

  #Create plot output list
  plot_list <- list()

  #Baseline Correction
  if(bline_method!="none") {

    #Information about background correction
    bgtxt <- c(poly = "Modified Polynomial Fit", chang = "Chang", als = "Asymmetric Least Squares", isrea = "Iterative Smoothing-splines with Root Error Adjustment")
    information <- paste0(information, "\nInitial background correction was done via method: ", bgtxt[bline_method], " ('", bline_method, "').")

    cat("\nThe following baseline correction method was applied: '", bline_method, "'!\n", sep = "")
    bline_res <- chrom_bline(sig, method = bline_method, pars = bline_pars, asprat = asprat, rm_neg = rm_neg) #plotres = "none"
    data[,paste0(colnames(data)[2], "_", bline_method)] <- csig <- bline_res[["Corrected_Signal"]]
    if(plotset!="none") plot_list[["Baseline_Plot"]] <- bline_res[["Bline_Plot"]]
  } else {
    information <- paste0(information, "\nNo initial baseline correction was applied.")
    cat("\nNo background correction was applied to the signal!")
    data[,paste0(colnames(data)[2], "_", bline_method)] <- csig <- sig
  }

  #Chromatogram smoothing
  if(smooth[1]!="none") {

    #Information about smoothing parameters
    smetxt <- c(rect = "Rectangular", tri = "Triangular", sg_quad = "Savitzky-Golay (quadratic)", sg_quart = "Savitzky-Golay (quartic)")
    information <- paste0(information, "\nThe chromatogram signal was smoothed using method: ", smetxt[smooth[1]], " ('", smooth[1], "') with ", ma_pts[1], " points and ", ma_passes[1], " passes ", autoest_suffix)

    cat("\nSmoothing the chromatogram! Method: ", smooth[1], "...", sep = "")
    ssig <- chrom_smooth(csig, method = smooth[1], pts = ma_pts[1], passes = ma_passes[1])
    data[, paste0("Smooth_", smooth[1])] <- ssig
    cat("\nChromatogram smoothing complete!")

  } else if(smooth[1]=="none") {
    information <- paste0(information, "\nThe chromatogram signal was not smoothed.")
    cat("\nNo smoothing was applied to the raw signal.")
    data[, paste0("Smooth_", smooth[1])] <- ssig <- csig
  }

  #Calculating FD and SD
  cat("\nCalculating first and second derivatives...")
  der_out <- chrom_deriv(rtime, ssig)
  fder <- der_out[[1]]
  sder <- der_out[[2]]
  data[,c("FDs", "SDs")] <- cbind.data.frame(fder, sder)

  #Smoothing derivatives
  if(smooth[2]!="none") {

    #Information about smoothing parameters
    smetxt <- c(rect = "Rectangular", tri = "Triangular")
    information <- paste0(information, "\nFirst and second derivative signals were smoothed using method: ", smetxt[smooth[2]], " ('", smooth[2], "') with ", ma_pts[2], " points and ", ma_passes[2], " passes ", autoest_suffix)

    cat("\nSmoothing first and second derivatives...")
    fder_smooth <- chrom_smooth(fder, method = smooth[2], pts = ma_pts[2], passes = ma_passes[2])
    sder_smooth <- chrom_smooth(sder, method = smooth[2], pts = ma_pts[2], passes = ma_passes[3])
    data[,c("FDs_smooth", "SDs_smooth")] <- cbind.data.frame(fder_smooth, sder_smooth)
  } else if(smooth[2]=="none") {

    information <- paste0(information, "\nFirst and second derivatives were not smoothed.")

    cat("\nNo smoothing was carried out on first or second derivatives since 'smooth[2]' is 'none'...")
    fder_smooth <- fder
    sder_smooth <- sder
    #(the columns are written in any case, so that the chromatogram table always has the same columns)
    data[,c("FDs_smooth", "SDs_smooth")] <- cbind.data.frame(fder_smooth, sder_smooth)
  }

  #Peak Detection
  #Carry out z-score peak detection runs and save optimal run results for later
  cat("\nCarrying out z-score analysis to approximate signal/peak regions...")
  if(is.list(zscore_pars) & length(zscore_pars) %in% 3:4) {
    z_reslist <- z_optim(ssig, lag_rng = zscore_pars[[1]], thres_rng = zscore_pars[[2]],
                         peak_thres = zscore_pars[[3]][1], noise_thres = zscore_pars[[3]][2], mode = "percent",
                         influence = if(length(zscore_pars) == 4) as.numeric(zscore_pars[[4]][1]) else 0)
    zrle_df <- z_reslist[[1]]
    opt_run <- z_reslist[[2]]
  }

  #Define the amplitude threshold (to avoid detecting false/tiny peaks)
  if(is.numeric(amp_thres)) {
    amplim <- amp_thres
    rel_sig <- NULL
    rel_thres <- NA
    #Information about the amplitude threshold
    information <- paste0(information, "\nA signal amplitude threshold was set at ", .info_num(amplim), " manually.")
  } else {
    cat("\nDetermining amplitude threshold using method(s): '", paste0(amp_thres, collapse = ", "), "'...", sep = "")
    amp_est <- function(x) {
      res <- c()
      if(any(amp_thres %in% "quant")) res <- c(res, chrom_amplim(x, method = "quant", pars = ampfrac))
      if(any(amp_thres %in% "diff")) res <- c(res, chrom_amplim(x, method = "diff", pars = ampfrac))
      if(any(amp_thres %in% "zscore")) res <- c(res, chrom_amplim(x, method = "zscore", pars = c(opt_run[["params"]][1:2], sens[3])))
      mean(res, na.rm = TRUE)
    }
    if(length(which(c("quant","diff", "zscore") %in% amp_thres))>1) {
      cat("\n", paste0("'", amp_thres, "'", collapse = ", "), " methods selected for amplitude threshold determination! Using the mean of the results as the final threshold...", sep = "")
    }
    amplim <- amp_est(ssig)

    #The same limit relative to the local baseline (the signal minus a running median over about three times 'width_5_mean'):
    #a peak apex also passes when it lies above this one, so that on a falling baseline (e.g. a gradient) small peaks on the low
    #part are not lost below a limit set by the high part (detection should not depend on the baseline level). After a baseline
    #correction the signal is already relative to its baseline (and, with 'Remove Negatives', partly clipped to zero, which set
    #this limit near zero and let noise through), so the second limit is not used then
    rel_win <- if(is.finite(autowd[["width_5_mean"]])) 3*autowd[["width_5_mean"]] else length(ssig)/20
    rel_win <- min(max(51, 2*floor(rel_win/2)+1), length(ssig) - (1 - length(ssig) %% 2))
    if(rel_win >= 3 && bline_method=="none") {
      rel_sig <- ssig - stats::runmed(ssig, rel_win, endrule = "median")
      rel_thres <- amp_est(rel_sig[is.finite(rel_sig)])
    } else {
      rel_sig <- NULL
      rel_thres <- NA
    }

    #Information about the amplitude threshold
    amptxt <- c(quant = "quantile", diff = "differences between quantiles", zscore = "z-scores")
    information <- paste0(information, "\nA signal amplitude threshold of ", .info_num(amplim), " was determined using ", paste0(amptxt[amp_thres], " ('", amp_thres, "')", collapse = ", and "),".")
    if(is.finite(rel_thres)) information <- paste0(information, "\nA second amplitude threshold of ", .info_num(rel_thres), " above the local baseline (a running median over ", rel_win,
                                                   " points) was determined in the same way; peak apices above either threshold were accepted.")
  }

  #Recover any obvious peaks missed by z-score detection
  #This prevents large isolated peaks from corrupting derivative threshold calculations
  zrle_df_orig <- zrle_df
  zrle_df <- recover_missed_peaks(sig = ssig, zrle_df = zrle_df, amp_thres = amplim, region_width = 50)
  if (nrow(zrle_df) > nrow(zrle_df_orig)) {
    n_recovered <- nrow(zrle_df) - nrow(zrle_df_orig)
    cat("\nRecovered ", n_recovered, " peak region(s) missed by z-score detection.", sep = "")
    information <- paste0(information, "\n", n_recovered, " additional peak region(s) were recovered for derivative threshold calculation.")
  }

  #Define First and second derivative peak detection thresholds
  #Using methods of: Vaz, ZScore, or NCore
  cat("\nDetermining first and second ORIGINAL derivative thresholds for peak detection using method: '", der_thres[1], "'...", sep = "")
  der_threslist <- chrom_derlims(x = zrle_df, fder = fder, sder = sder, zeros = !(bline_method!="none" && rm_neg),
                                 method = der_thres[1], outs = der_thres[2], sens = sens[1:2])
  #When the peak regions cover (almost) every point, no baseline points are left to estimate the derivative noise from and
  #the thresholds come out as NaN (which made 'peakmark' fail). Estimate the noise from all points instead.
  #(Both threshold pairs are replaced: a pair that rests on the few baseline points left between the peak regions
  #is far too lax and lets noise on the baseline through as peaks.)
  if(!all(is.finite(c(der_threslist[["FD"]], der_threslist[["SD"]])))) {
    cat("\nPeak regions cover (almost) the whole chromatogram! Estimating derivative noise from all data points instead...")
    der_threslist <- chrom_derlims(x = zrle_df[0, , drop = FALSE], fder = fder, sder = sder, zeros = !(bline_method!="none" && rm_neg),
                                   method = der_thres[1], outs = der_thres[2], sens = sens[1:2])
    information <- paste0(information, "\nThe detected peak regions covered (almost) the whole chromatogram, so derivative noise was estimated from all data points.")
    if(!all(is.finite(c(der_threslist[["FD"]], der_threslist[["SD"]])))) {
      .detect_stop(paste0("Peak detection thresholds could not be estimated from this signal (too few usable data points). ",
                          "Widen the retention time range or check that the chromatogram contains a normal signal."))
    }
  }
  TFD <- der_threslist[["FD"]]
  TSD <- der_threslist[["SD"]]
  dist_list <- der_threslist[["noise"]]

  #The tallest apex of the data is never rejected by the curvature threshold alone: when the 'noise' left by the z-score step is
  #all peak-flank curvature (short, crowded traces), the zero-centred lower threshold of 'ncore' can lie below the curvature of
  #the tallest peak. It is then raised to just above that curvature, but not past the threshold centred on the noise mean.
  tp <- which.max(ssig)
  if(der_thres[1]=="ncore" && length(tp)==1 && tp > mpts[2] && tp <= length(ssig) - mpts[2] && isTRUE(ssig[tp] > amplim)) {
    curv <- suppressWarnings(min(sder_smooth[(tp - mpts[2]):(tp + mpts[2])], na.rm = TRUE))
    nz2 <- dist_list[[2]][!is.na(dist_list[[2]])]
    if(bline_method!="none" && rm_neg) nz2 <- nz2[nz2!=0]
    ti_mean <- if(length(nz2) > 1) mean(nz2) - sens[1]*stats::sd(nz2)/sens[2] else NA
    if(is.finite(curv) && is.finite(ti_mean) && curv >= TSD[1] && curv < ti_mean) TSD[1] <- min(ti_mean, 0.95*curv)
  }

  #Noise level of the smoothed first derivative: its median absolute deviation about the median over the whole trace (crowded peaks
  #and a curved baseline raise it; apexbnds caps the floor at 1 % of each peak's own slope difference). A steady drift shifts the first derivative by a constant and does not change it
  #(estimated on the peak-free stretches instead, it moved with the drift, which changes them). The lowest ApexTrack
  #Liftoff/Touchdown slope-difference threshold (see apexbnds)
  #(exact zeros left by Remove Negatives after a baseline correction stay in: without them, the noise was mostly the peaks, the floor
  #came out far too high and the peaks too narrow)
  fdz <- fder_smooth[is.finite(fder_smooth)]
  fd_noise <- if(length(fdz) > 1) stats::mad(fdz) else 0

  #Information about derivative peak thresholds
  dthtxt <- c(vaz = "Vaz et al. (2016)", ncore = "noise-core", zscore = "z-score")
  outxt <- c(all = "inter-quartile range, quantile, and standard deviation",
             iqr = "inter-quartile range", quant = "quantile", sd = "standard deviation")
  information <- paste0(information, "\nInferior and superior first- (", paste0(.info_num(TFD), collapse = ", "),
                        ") and second- (", paste0(.info_num(TSD), collapse = ", "),
                        ") derivative thresholds were determined via the ", dthtxt[der_thres[1]], " ('", der_thres[1], "') method.",
                        if(der_thres[2]!="none") paste0("\nOutliers for this procedure were handled via ", outxt[der_thres[2]], " ('", der_thres[2], "') method(s).") else
                          "\nOutlier handling for this procedure was not carried out.")

  #Begin Positive Peak Detection (negative peak detection not currently implemented)
  #METHOD: GLOBAL NON-SEQUENTIAL
  #Identify various shifts in data characteristic of a peak maximum, and split peaks where necessary
  cat("\nDetecting peak maxima, inflection points, upslopes, round boundaries, shoulders, and valleys...")

  #Getting general peak markers (minima, maxima, up- and down-crosses of signal and derivatives for BOTH ORIGINAL AND SMOOTHED DATA)
  orig_df <- peakmark(sig = csig, fder = fder, sder = sder, sig_thres = amplim, FD_thres = TFD, SD_thres = TSD, mpts = mpts[1], crosspts = crosspts[1], rel_sig = rel_sig, rel_thres = rel_thres)
  smooth_df <- if(all(smooth %in% "none")) NA else peakmark(sig = ssig, fder = fder_smooth, sder = sder_smooth, sig_thres = amplim, FD_thres = TFD, SD_thres = TSD, mpts = mpts[2], crosspts = crosspts[2], rel_sig = rel_sig, rel_thres = rel_thres)

  #Obtaining final peak start, end, maximum, and inflection point indices alongside peak and peak boundary classification (baseline-resolved, valley/fused, shoulder, or round)
  #(the marker merge width 'max_w' of markmerge and detect_bunch is kept in the result as 'Marker_w', for the peak editor, which
  #finds the markers of a split or added peak in the same way; NA when none was passed)
  marker_w <- if(any(c(ma_pts, ma_passes) %in% "auto")) autowd[3] else NA
  peak_idres <- peakfind(marks = orig_df, smooth_marks = smooth_df, rtime = rtime, sig = ssig, fder = fder_smooth, sder = sder_smooth,
                         sig_thres = amplim, fd_thres = TFD, sd_thres = TSD, max_w = marker_w, liftoff = apex_pars[1],
                         touchdown = apex_pars[2], min_ht = ht_rej, w_rej = w_rej, pa_rej = pa_rej, sn_rej = sn_rej, rej_logic = rej_logic,
                         bnch = det_bunch, fchrom = fchrom, refine_infs = TRUE, noise_sig = sig, fd_noise = fd_noise, ht_sig = csig,
                         blank = blank, sn_win = sn_win, npeaks = npeaks, npeaks_by = npeaks_by, tp_minsn = tp_minsn)

  #Information about the peak detection
  information <- paste0(information, peak_idres[["information"]])
  tp_res <- peak_idres[["target"]]
  noise_h <- peak_idres[["noise_h"]]
  peak_idres <- peak_idres[["results"]]
  if(!all(is.na(pnms))) {
    #(with a target number of peaks, fewer peaks than names can be kept: the names are then not added)
    if(!is.na(npeaks) && length(pnms) != nrow(peak_idres)) {
      warning("Target peaks: ", length(pnms), " peak names were given but ", nrow(peak_idres), " peaks were kept, so the names were not added.", call. = FALSE)
      information <- paste0(information, .tp_names_info(length(pnms), nrow(peak_idres)))
    } else peak_idres <- cbind.data.frame(Compound = pnms, peak_idres)
  }
  if(!is.null(tp_res)) {
    tp_res[["summary"]] <- c(tp_res[["summary"]], list(level = "L0", sens = sens, det_bunch = det_bunch))
    tp_res[["runs"]] <- data.frame(level = "L0", det_bunch = isTRUE(det_bunch), sens = paste(.info_num(sens), collapse = ", "),
                                   n_pool = if(isTRUE(tp_res[["summary"]][["lod_relaxed"]])) 0L else as.integer(tp_res[["summary"]][["n_pool"]]),
                                   n_ranked = as.integer(tp_res[["summary"]][["n_pool"]]), n_kept = as.integer(nrow(peak_idres)),
                                   error = NA_character_, stringsAsFactors = FALSE)
  }

  #Add peak IDs to the main data (Peak_ID, Peak_IDsec) and compile the peak list (.detect_tables, shared with the peak editor)
  tabs <- .detect_tables(data, peak_idres)

  #Combine the peak data.frame, peak start-maxima-end table, and the amplitude threshold
  #(Noise_h: the noise h of the S/N ratios, NA with a blank or when unknown; Marker_w: the marker merge width passed to peakfind,
  #NA when none; Detect_args: the settings as used (evaluated, so a setting passed in a variable is kept too; smooth after any
  #change above). All three are kept for the peak editor, which measures, finds the markers of and plots the peaks it changes in
  #the same way; .detect_setting reads Detect_args)
  res_total <- list(Chromatogram = tabs[["Chromatogram"]], Derivative_Noise = do.call(cbind.data.frame, dist_list),
                    Peaks = tabs[["Peaks"]], Peak_Extents = peak_idres, Amplitude_Limit = amplim,
                    Derivative_Limits = list(FD = c(TS_FD = max(TFD), TI_FD = min(TFD)), SD = c(TS_SD = max(TSD), TI_SD = min(TSD))),
                    Zscore_Limits = rtime[sort(unlist(zrle_df))], information = information, call = cl_rec,
                    Noise_h = as.numeric(noise_h)[1], Marker_w = unname(as.numeric(marker_w))[1],
                    Detect_args = list(plot_corr = plot_corr, asprat = asprat, sn_win = sn_win, mpts = mpts, crosspts = crosspts,
                                       smooth = smooth))
  if(!is.null(tp_res)) res_total[["Target_Peaks"]] <- tp_res

  if(plotset!="none") {
    #Construct plots
    plot_list[["Chromatogram"]] <- .detect_plot(res_total, vars = vars, bline_method = bline_method, plot_corr = plot_corr, asprat = asprat)

    plot_list[["FD_noise"]] <- noise_plot(noise = dist_list[["FD_noise"]], thres = TFD, plot_title = "First Derivative Peak Detection Thresholds", y_lab = "First Derivative (noise)", asprat = asprat)
    plot_list[["SD_noise"]] <- noise_plot(noise = dist_list[["SD_noise"]], thres = TSD, plot_title = "Second Derivative Peak Detection Thresholds", y_lab = "Second Derivative (noise)", asprat = asprat)
    if(plotset=="print") print(plot_list)
  } else if(length(plot_list)==0) plot_list <- "No plots were generated since 'plotset' was set to 'none'."

  #Return results
  return(list(results = res_total, plots = plot_list))
}
