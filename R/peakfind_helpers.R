#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#This section contains all functions necessary to execute the chrom_detect workflow
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculate peak markers (minima, maxima, up- and down-crosses)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Locate initial peak markers
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Estimates peak markers from a combination of signal data as well as first and second derivatives.
#' Estimated markers include minima and maxima for signal and all derivatives. For first and second derivatives only, zero upcrosses and downcrosses are also found.
#' Both \strong{compliant} and \strong{non-compliant} markers are estimated.
#'
#' @param sig A \code{numeric} vector of signal data.
#' @param fder First derivatives corresponding to \code{sig}.
#' @param sder Second derivatives corresponding tp \code{sig}.
#' @param FD_thres A \code{numeric} vector of length 2 containing minimum and maximum \strong{first} derivative noise ranges (see \code{\link{chrom_derlims}}).
#' @param SD_thres A \code{numeric} vector of length 2 containing minimum and maximum \strong{second} derivative noise ranges (see \code{\link{chrom_derlims}}).
#' @param sig_thres A single \code{numeric} value of the signal amplitude limit used for peak detection (see \code{\link{chrom_amplim}}).
#' @param rel_sig,rel_thres \strong{Optional}: the signal minus its local baseline (a wide running median) and the amplitude limit
#' for it. When given, a marker passes the amplitude test when the signal exceeds \code{sig_thres} \strong{or} \code{rel_sig}
#' exceeds \code{rel_thres}, so that small peaks on the low part of a falling baseline are not lost. Defaults: \code{NULL} and \code{NA}.
#' @param mpts Number of points surveyed on either side to confirm potential maxima and minima.
#' @param crosspts Number of points surveyed on either side to confirm zero-crossings (upcrosses and downcrosses).
#' @param sens A \code{numeric} vector of length 3 containing various sensitivity factors for fine-tuning (\code{c(0.1,1,1)} by default. Also see \strong{Details}).
#'
#' @return A \code{data.frame} containing indices of detected compliant and non-compliant (suffix \code{"_nc"}) peak markers.
#'
#' @details
#' Initially, maxima/minima and up/downcrosses are calculated taking \code{mpts} and \code{crosspts} into account, respectively.
#' From these total markers, compliant ones are extracted using several criteria. First, \strong{second derivative minima} (representing peak apices)
#' are filtered such that they are above the signal amplitude limit and below the minimum second derivative threshold multiplied by a sensitivity factor
#' (i.e. \code{> sig_thres & < sens[2]*min(SD_thres)}). Thus, a higher value of \code{sens[2]} leads to a more selective filter and decreases the number of compliant minima.
#' For detecting compliant \strong{signal} minima, only the amplitude limit is considered and \code{sens[1]} is used as the sensitivity factor.
#'
#' For maxima, a similar procedure is followed. Signal maxima are considered compliant if \code{> sig_thres & < min(SD_thres)}.
#' For first and second derivatives, this condition is revised to \code{> sens[2]*max(FD_thres) | < sens[2]*min(FD_thres)} and
#' \code{> sens[3]*max(SD_thres) | < sens[3]*min(SD_thres)}, respectively.
#'
#' For zero downcrosses and upcrosses alike, final indices are chosen such that all values within \code{±crosspts} do not constitute additional crosses,
#' while the final chosen value is closest to zero among those surveyed.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{chrom_deriv}}, \code{\link{chrom_derlims}}, \code{\link{chrom_amplim}}
#'
#' @keywords internal
peakmark <- function(sig, fder, sder, FD_thres, SD_thres, sig_thres, mpts = 3, crosspts = 2, sens = c(0.1,1,1), rel_sig = NULL, rel_thres = NA) {
  #Preliminary checks
  if(length(sig_thres)!=1 | !is.numeric(sig_thres)) {
    stop("The 'sig_thres' (the signal amplitude threshold) argument must be a numeric value of length 1!")
  }

  if(!all(lengths(list(FD_thres, SD_thres))==2) | !all(is.numeric(c(FD_thres, SD_thres)))) {
    stop("Both the derivative threshold arguments ('FD_thres' and 'SD_thres') must be numeric vector of length 2!")
  }

  if(!all(sapply(list(sig, fder, sder), is.numeric)) | !all(sapply(list(sig, fder, sder), is.atomic))) {
    stop("All input data vectors ('sig', 'fder', and 'sder') must be numeric!")
  }

  if(any(c(mpts, crosspts)<=0)) stop("Arguments 'mpts' and 'crosspts' must both be integers above 0!")
  if(length(sens)<3) {
    cat("\nArgument 'sens' must be a numeric vector of length 3! Duplicating the first element...")
    if(!is.numeric(sens)) stop("Argument 'sens' is not numeric! Aborting...")
    sens <- rep(sens[1],3)
  }

  #Compile necessary data
  pdata <- list(sig = sig, FD = fder, SD = sder)
  rowinds <- seq_along(sig)

  #Create output list
  reslist <- list()

  #Replace NA values
  pdata <- lapply(pdata, function(x) { x[1:min(which(!is.na(x)))-1] <- x[min(which(!is.na(x)))];
  x[max(which(!is.na(x))):length(x)] <- x[max(which(!is.na(x)))]
  return(x)})

  #Amplitude test: above the absolute limit or, when given, above the limit relative to the local baseline
  above <- sig > sig_thres
  if(!is.null(rel_sig) && length(rel_sig)==length(sig) && is.finite(rel_thres)) above <- above | (!is.na(rel_sig) & rel_sig > rel_thres)

  #Detect SD minima (those adhering to the thresholds/conditions).
  sdres <- find_peaks(-pdata[["SD"]], m = mpts)
  if(length(sdres)==0 | is.null(sdres)) {
    sdout <- NA
  } else {
    sdout <- sdres[which(above[sdres] & pdata[["SD"]][sdres]<sens[2]*min(SD_thres))]
  }
  sdout <- sdout[!is.na(sdout)]

  #Calculate various maxima, minima, down- and up-crosses
  for(i in seq_along(pdata)) {

    pref <- names(pdata)[i]

    #Set up outer and inner thresholds for derivatives
    thres <- if(pref=="FD") FD_thres else if(pref=="SD") SD_thres

    #Calculate local maxima and minima
    #Minima (if SD minima, re-use previously calculated values directly)
    if(pref=="SD") {
      reslist[[paste0(pref, "_minima")]] <- sdout
    } else {
      res <- find_peaks(-pdata[[i]], m = mpts) #NOTE: An alternative to find_peaks exists in package "ggpmisc"
      if(length(res)==0 | is.null(res)) {
        reslist[[paste0(pref, "_minima")]] <- NA
      } else {
        reslist[[paste0(pref, "_minima")]] <- if(pref=="sig") res[which(pdata[[i]][res]>sens[1]*sig_thres)] else res[which(above[res] & pdata[[i]][res]<sens[2]*min(thres))] #Threshold for signal minima is relaxed to 0.1*sig_thres
      }
    }

    #Maxima
    res <- find_peaks(pdata[[i]], m = mpts)
    if(length(res)==0 | is.null(res)) {
      reslist[[paste0(pref, "_maxima")]] <- NA
    } else {
      reslist[[paste0(pref, "_maxima")]] <- if(pref=="sig") res[which(above[res] & sder[res]<min(SD_thres))] else if(pref=="FD") res[which((pdata[[i]][res]>sens[2]*max(thres) | pdata[[i]][res]<sens[2]*min(thres)))] else if(pref=="SD") res[which((pdata[[i]][res]>sens[3]*max(thres) | pdata[[i]][res]<sens[3]*min(thres)))] #sig[res]>sig_thres &
    }

    #Calculate local upcrosses and downcrosses with reference to pre-calculated SD minima (ONLY FOR DERIVATIVES, NOT SIGNAL!)
    if(pref!="sig") {
      res <- c(0, diff(sign(pdata[[i]])))

      cr_pref <- c("_downcr", "_upcr")
      cr_nums <- c(-2, 2)

      for(j in seq_along(cr_pref)) {

        if(all(res==0)) {
          reslist[[paste0(pref, cr_pref[j])]] <- NA
        } else {
          crosses <- which(res==cr_nums[j])
          #Guard against empty inputs (sapply() over nothing returns list(), which broke which() and the final data.frame)
          #(the windows of 'crosspts' points on either side are clipped to the data: near the ends they used to reach
          #outside it, which stopped the detection for larger 'crosspts')
          nres <- length(res)
          compchk <- if(length(crosses)==0) integer(0) else which(sapply(crosses, function(x) all(res[setdiff(max(1, x-crosspts):min(nres, x+crosspts), x)]==0)))
          compres <- crosses[compchk]
          compres <- if(length(compres)==0) integer(0) else sapply(compres, function(x)  { evalvec <- max(1, x-crosspts):min(nres, x+crosspts)
          out <- which.min(abs(pdata[[i]][evalvec])) #Which is closest to zero
          out <- evalvec[out]
          return(out)})
          reslist[[paste0(pref, cr_pref[j])]] <- if(length(sdout)==0 | length(compres)==0) NA else unique(sapply(sdout, function(x) compres[which.min(abs(x-compres))]))
        }
      }
    }
  }

  #Add non-compliant markers as well (with a static 'mpts' and 'crosspts' values of 1 and 0 respectively)
  for(pref in c("FD", "SD")) {
    #Minima and Maxima
    nc_min <- find_peaks(-pdata[[pref]], m = 1)
    nc_max <- find_peaks(pdata[[pref]], m = 1)
    #find_peaks() returns NULL when nothing is found; NULL would delete the list element below
    if(is.null(nc_min)) nc_min <- numeric(0)
    if(is.null(nc_max)) nc_max <- numeric(0)
    reslist[[paste0(pref, "_minima_nc")]] <- nc_min[!nc_min %in% reslist[[paste0(pref, "_minima")]]]
    reslist[[paste0(pref, "_maxima_nc")]] <- nc_max[!nc_max %in% reslist[[paste0(pref, "_maxima")]]]

    #Upcrosses and downcrosses
    ncross <- c(0, diff(sign(pdata[[pref]])))
    nc_upcr <- which(ncross==2)
    nc_downcr <- which(ncross==-2)
    reslist[[paste0(pref, "_upcr_nc")]] <- nc_upcr[!nc_upcr %in% reslist[[paste0(pref, "_upcr")]]]
    reslist[[paste0(pref, "_downcr_nc")]] <- nc_downcr[!nc_downcr %in% reslist[[paste0(pref, "_downcr")]]]
  }

  #Finally, convert data to a data.frame
  for(i in seq_along(reslist)) {
    length(reslist[[i]]) <- max(lengths(reslist))
  }
  resdf <- as.data.frame(reslist)
  return(resdf)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Identify peak boundaries via ApexTrack (Empower 3 software by Waters)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Expand baseline outward using the ApexTrack algorithm
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Implements the Water Corporation ApexTrack baseline expansion algorithm to determine start and end boundaries of chromatographic peaks.
#' See \strong{Details} and \strong{References} for detailed information.
#'
#' @param end_l,end_r Vectors of \code{numeric} indices with maximum leftmost (\code{_l}) and rightmost (\code{_r}) expansion limits (as data indices).
#' @param str_l,str_r Vectors of \code{numeric} indices with leftward (\code{_l}) and rightward (\code{_r}) expansion start indices (usually peak inflection points).
#' @param rtime A \code{numeric} vector of retention time data (x-axis).
#' @param sig A \code{numeric} vector of signal data (y-axis) corresponding to \code{rtime}.
#' @param fder,sder Both \code{numeric} vectors of first (\code{fder}) and second (\code{sder}) derivatives of \code{sig}.
#' @param liftoff,touchdown Single percentages (0 to 100) used as criteria to terminate leftward (\code{liftoff}) or rightward (\code{touchdown}) baseline expansion.
#' The cornerstone of the ApexTrack algorithm. Consult \strong{References} for further details.
#' @param confirm Positive \code{integer} denoting the number of consecutive points surveyed to confirm baseline expansion termination
#' after \code{liftoff} and \code{touchdown} criteria are satisfied.
#' @param noise The noise level of \code{fder} (e.g. its median absolute deviation). The slope-difference thresholds
#' are never set below it, nor above 1 % of the peak's own slope difference at the inflection point: a \code{liftoff} or
#' \code{touchdown} of 0 ends where the slope difference merges with the baseline noise (for a small peak, where it falls to 1 % of its
#' value at the inflection point). Defaults to 0.
#' @param thr Optional two-column \code{matrix} of fixed slope-difference thresholds (start, end) per peak, e.g. the \code{thr} element of an earlier
#' result. When given, \code{liftoff} and \code{touchdown} are not used and the expansion starts at \code{str_l} and \code{str_r} themselves
#' (used by \code{\link{base_fused}} for groups of fused peaks).
#'
#' @details
#' The ApexTrack algorithm published by Waters Corporation (updated in 2017) performs a geometric search for a baseline that best characterizes peak
#' starting and ending points. First, the inflection points of a peak apex are detected, an initial baseline is drawn between them and characterized by
#' a slope. Slope differences between this value and slopes of inflection point tangent lines are then calculated. Percentages of this difference,
#' determined by arguments \code{liftoff} and \code{touchdown} for the left and right peak boundaries, respectively, are set as the thresholds.
#' The baseline is then expanded point by point, outwards from the inflection points, until the difference between the signal slope at the start
#' (end) and the slope of the baseline from start to end falls to the start (end) threshold, or until the outer limit is reached. This is the only
#' stop criterion: a linear drift of the signal changes the signal slope and the baseline slope by the same amount, so the boundaries do not depend on it.
#' The thresholds are never set below the noise level of the first derivative (\code{noise}): a liftoff or touchdown of 0 expands the
#' baseline until the slope difference merges with the baseline noise (without this floor, the expansion ran far out along a curved, e.g.
#' humped, baseline, where the slope difference stays positive). For a peak whose own slope difference at the inflection point is small (low
#' S/N, or a noise level raised by crowded peaks or a curved baseline), the floor is at most 1 % of that slope difference, so that
#' such peaks keep their tails. Larger values give narrower peaks.
#' Once the baseline is expanded, the final slope and intercept are recorded to use for subsequent detection of crossing
#' baselines characteristic of \strong{fused peaks} (see \code{\link{find_fused}} and \code{\link{base_fused}}).
#'
#' @references Waters Corporation (2017), 'Empower Software Data Acquisition and Processing Theory Guide', document 715005481 (Rev. A), available at: \url{https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data (accessed 19.04.2024)}.
#'
#' @return A list of length 6 with the following elements:
#' \describe{
#'  \item{initial}{A \code{data.frame} containing the starting points and maximum expansion limits as given in \code{end_l}, \code{str_l}, \code{str_r}, and \code{end_r}.}
#'  \item{starts}{A \code{numeric} vector of peak \strong{start} indices determined by ApexTrak expansion.}
#'  \item{ends}{A \code{numeric} vector of peak \strong{end} indices determined by ApexTrak expansion.}
#'  \item{slopes}{A \code{numeric} vector of final baseline slopes obtained after expansion.}
#'  \item{intercepts}{A \code{numeric} vector of y-intercepts corresponding to \code{$slopes}.}
#'  \item{thr}{A two-column \code{matrix} (\code{fthr}, \code{tthr}) of the start and end slope-difference thresholds used (\code{NA} where the peak was not expanded).}
#' }
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{base_raw}}, \code{\link{find_fused}}, \code{\link{base_fused}}
#'
#' @keywords internal
apexbnds <- function(end_l, str_l, str_r, end_r, rtime, sig, fder, sder, liftoff = 0, touchdown = 0.1, confirm = 0, thr = NULL, noise = 0) {

  #Preliminary checks
  if(!is.numeric(confirm)|length(confirm)!=1|confirm<0) stop("Argument 'confirm' must be a single numeric value above or equal to zero!")
  bnds <- list(end_l = end_l, str_l = str_l, str_r = str_r, end_r = end_r)
  if(length(unique(lengths(bnds)))!=1 | any(sapply(bnds, function(x) any(is.na(x)|!is.numeric(x))))) stop("Arguments 'end_l', 'str_l', 'str_r', and 'end_r' must be numeric vectors of equal length! NA's not allowed.")
  if(!all(is.numeric(c(liftoff, touchdown))) | length(c(liftoff, touchdown)) != 2 | any(c(liftoff, touchdown) > 100) | any(c(liftoff, touchdown) < 0)) {
    stop("Parameters 'liftoff' and 'touchdown' must both be numeric values between 0 and 100!")
  }
  ulen <- unique(lengths(list(rtime, sig, fder, sder)))
  if(length(ulen)!=1) {
    stop("All input vectors ('rtime', 'sig', 'fder', 'sder') must be of equal length!")
  }

  #Obtain accurate inflection point xs and ys and save original inflection point indices
  orind_l <- str_l
  orind_r <- str_r
  infs <- acc_inf(xvals = rtime, yvals = sig, sd = sder, linfs = orind_l, rinfs = orind_r)
  rys <- infs[["right"]][,"acc_y"]
  rxs <- infs[["right"]][,"acc_x"]
  lys <- infs[["left"]][,"acc_y"]
  lxs <- infs[["left"]][,"acc_x"]

  #Obtain points that enclose the inflection points
  inf_enc <- lapply(infs, function(x) x[,c("low","high")])
  lenc <- inf_enc[["left"]]
  renc <- inf_enc[["right"]]

  #Obtain accurate first derivatives (i.e. slopes) at inflection point times
  #Guard against insufficient points for interpolation (approx requires at least 2 non-NA pairs)
  inf_d1 <- lapply(seq_along(str_l), function(x) {
    lsub <- unlist(lenc[x,])
    rsub <- unlist(renc[x,])
    xout_l <- lxs[x]
    xout_r <- rxs[x]
    # Check for valid indices before interpolation
    lsub_valid <- lsub[!is.na(lsub)]
    rsub_valid <- rsub[!is.na(rsub)]
    lfd <- if (length(lsub_valid) >= 2 && sum(!is.na(rtime[lsub_valid]) & !is.na(fder[lsub_valid])) >= 2) {
      approx(rtime[lsub_valid], fder[lsub_valid], xout = xout_l)[["y"]]
    } else NA
    rfd <- if (length(rsub_valid) >= 2 && sum(!is.na(rtime[rsub_valid]) & !is.na(fder[rsub_valid])) >= 2) {
      approx(rtime[rsub_valid], fder[rsub_valid], xout = xout_r)[["y"]]
    } else NA
    return(c(lfd, rfd))
  })
  inf_d1 <- setNames(Reduce(rbind.data.frame, inf_d1), c("lfd", "rfd"))
  ld1 <- inf_d1[["lfd"]] #This subsetting works with both vectors AND data.frames (retrieving elements from the former and columns from the latter)
  rd1 <- inf_d1[["rfd"]]

  #Find the slopes of baselines between inflection points
  bslopes <- (rys-lys)/(rxs-lxs)

  #Calculate expansion slope difference thresholds: Liftoff % (Touchdown %) of the slope difference between the tangent at the left
  #(right) inflection point and the baseline between the inflection points. A side whose slope could not be measured (too few points
  #to interpolate) or whose slope difference is not positive is not expandable and takes the threshold of the other side. The
  #slope differences, not the signs of the slopes, decide, so that a drift of the signal does not change them
  dml <- ld1 - bslopes
  dmr <- bslopes - rd1
  okl <- !is.na(dml) & dml > 0
  okr <- !is.na(dmr) & dmr > 0
  fthr <- ifelse(okl, dml * (liftoff/100), ifelse(okr, dmr * (touchdown/100), NA))
  tthr <- ifelse(okr, dmr * (touchdown/100), ifelse(okl, dml * (liftoff/100), NA))
  #A Liftoff (Touchdown) of 0 % ends where the slope difference merges with the baseline noise: the thresholds are never below the
  #first-derivative noise level. Without this floor, the expansion ran far out along a curved (e.g. humped) baseline, where the slope
  #difference stays positive (the floor does not depend on a steady drift either). For a peak whose own slope difference is small
  #(low S/N, or a noise level raised by crowded peaks or a curved baseline), the floor is at most 1 % of that slope difference:
  #without this cap, such peaks lost their tails (the area of small peaks within 1 % of the truth fell by half)
  fthr <- pmax(fthr, pmin(noise, 0.01*ifelse(okl, dml, dmr)))
  tthr <- pmax(tthr, pmin(noise, 0.01*ifelse(okr, dmr, dml)))
  loop_seq <- seq_along(bslopes)
  #Fixed thresholds (e.g. those of the first and last peak of a fused group, see base_fused): the expansion then starts at
  #'str_l'/'str_r' themselves, which need not be inflection points
  if(!is.null(thr)) {
    fthr <- thr[,1]; tthr <- thr[,2]
    lxs <- rtime[str_l]; rxs <- rtime[str_r]; lys <- sig[str_l]; rys <- sig[str_r]
  }

  #Carry out baseline expansion for each SUITABLE pair of inflection points
  starts <- ends <- slopes <- intercepts <- c()
  for(i in loop_seq) {
    #Retrieve the starting and ending points
    bex_str <- orind_l[i]
    bex_end <- orind_r[i]
    bex_lx <- lxs[i]
    bex_rx <- rxs[i]
    bex_ly <- lys[i]
    bex_ry <- rys[i]

    #Retrieve slope at starting and ending points
    bex_lfd <- fder[bex_str]
    bex_rfd <- fder[bex_end]

    #Calculate baseline slope
    bslope <- (bex_ry - bex_ly)/(bex_rx - bex_lx)
    bintcpt <- bex_ly-(bslope*bex_lx)

    #Calculate slope differences
    front_diff <- bex_lfd - bslope
    tail_diff <- bslope - bex_rfd

    #Retrieve outer limits of baseline expansion
    #IF slope (first derivative) is NA at either outer limit (due to loss of data after smoothing and other operations),
    #Select the FIRST NON-NA POINT as the new maximum expansion limit and re-assign
    fder_nachk <- which(!is.na(fder))
    bex_llim <- if(is.na(fder[end_l[i]])) min(fder_nachk) else end_l[i]
    bex_rlim <- if(is.na(fder[end_r[i]])) max(fder_nachk) else end_r[i]

    #Iteratively expand the baseline while the front (tail) slope difference is above its threshold AND the baseline has not
    #expanded past the outer limit. The slope difference is the only stop criterion (as in ApexTrack): a linear drift adds the
    #same constant to the signal slope and to the baseline slope, so the boundaries do not depend on it
    go_l <- function() isTRUE(any(front_diff > fthr[i], na.rm = TRUE)) && bex_str > bex_llim
    go_r <- function() isTRUE(any(tail_diff > tthr[i], na.rm = TRUE)) && bex_end < bex_rlim
    if(!any(is.na(c(fthr[i], tthr[i]))) && confirm == 0) {
      #(Same steps, evaluated in blocks: while the sides that move stay the same, the states along that direction are tested
      #at once and the expansion jumps to the first state at which a side starts or stops moving. On smooth, low-noise signals the
      #expansion can run over thousands of points)
      gl <- go_l(); gr <- go_r()
      while(gl || gr) {
        k <- seq_len(min(256, if(gl) bex_str - bex_llim else Inf, if(gr) bex_rlim - bex_end else Inf))
        ss <- bex_str - gl*k; ee <- bex_end + gr*k
        bsk <- (sig[ee] - sig[ss])/(rtime[ee] - rtime[ss])
        fdk <- fder[ss] - bsk; tdk <- bsk - fder[ee]
        glk <- ss > bex_llim & !is.na(fdk) & fdk > fthr[i]
        grk <- ee < bex_rlim & !is.na(tdk) & tdk > tthr[i]
        j <- which(glk != gl | grk != gr)[1]
        if(is.na(j)) j <- length(k)
        bex_str <- ss[j]; bex_end <- ee[j]; gl <- glk[j]; gr <- grk[j]
        bslope <- bsk[j]; bintcpt <- sig[bex_str] - bslope*rtime[bex_str]
      }
    } else if(!any(is.na(c(fthr[i], tthr[i])))) {
      while(go_l() || go_r()) {

        #Expand front and tail
        exp_l <- go_l(); exp_r <- go_r()
        if(exp_l) bex_str <- bex_str - 1
        if(exp_r) bex_end <- bex_end + 1

        #Prepare variables for updating slopes (VALUES ALSO CALCULATED FOR NEXT POINT TO AVOID SPURIOUS RESULTS)
        bex_strvec <- unique(c(bex_str, bex_str-confirm))
        bex_endvec <- unique(c(bex_end, bex_end+confirm))
        bex_lfd <- fder[bex_strvec]
        bex_rfd <- fder[bex_endvec]
        bex_ly <- sig[bex_strvec]
        bex_ry <- sig[bex_endvec]
        bex_lx <- rtime[bex_strvec]
        bex_rx <- rtime[bex_endvec]

        #Update the baseline slope
        bslope <- (bex_ry - bex_ly)/(bex_rx - bex_lx)
        bintcpt <- bex_ly-(bslope*bex_lx)

        #Update slope differences
        front_diff <- bex_lfd - bslope
        tail_diff <- bslope - bex_rfd
      }
    }

    #Add final peak start/end points and slope/intercept to results
    starts[i] <- bex_str
    ends[i] <- bex_end
    slopes[i] <- bslope
    intercepts[i] <- bintcpt
  }
  return(list(initial = as.data.frame(bnds), starts = starts, ends = ends, slopes = slopes, intercepts = intercepts, thr = cbind(fthr = fthr, tthr = tthr)))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Derive initial estimates of baseline-resolved peak boundary locations (ApexTrack)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Derive initial expanded baselines for a series of peaks via ApexTrack
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' The function first filters all second derivative minima (\code{sdmin}) which are likely to represent shoulder or round peaks.
#' These include peaks which have less than 2 proximal inflection points \strong{and} do not have corresponding signal maxima.
#' ApexTrack baseline expansion (see \code{\link{apexbnds}}) is then carried out on the remaining peaks to derive initial estimates of start and end
#' indices for baseline-resolved peaks.
#'
#' @param rtime A \code{numeric} vector of retention time (x-axis) data.
#' @param sig Signal (y-axis) data corresponding to \code{rtime}.
#' @param fder,sder First and second derivatives of \code{sig}, e.g. obtained via \code{\link{chrom_deriv}}.
#' @param infs A \code{list} of length 2 containing \strong{left} and \strong{right} inflection points as separate elements.
#' @param sdmin Indices of second derivative minima along \code{sig}.
#' @param sigmax Indices of signal maxima along \code{sig}.
#' @param fdcross,fdcross_nc Indices of compliant and non-compliant (\code{_nc}) first derivative downcrosses.
#' @param liftoff,touchdown Single percentages (0 to 100) of ApexTrack expansion (see \code{\link{apexbnds}}).
#' @param noise First-derivative noise level, the lowest slope-difference threshold of the expansion (see \code{\link{apexbnds}}).
#'
#' @return Baseline-resolved peak start and end indices alongside other data structured identically to the usual output of \code{\link{apexbnds}}.
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{apexbnds}}, \code{\link{find_fused}}, \code{\link{base_fused}}
#'
#' @keywords internal
#'
#' @importFrom stats na.omit
base_raw <- function(rtime, sig, fder, sder, infs, sdmin, sigmax, fdcross, fdcross_nc, liftoff = 0, touchdown = 0.1, noise = 0) {
  #Preliminary checks
  if(length(unique(lengths(list(rtime, sig, fder, sder))))!=1) stop("Vectors 'rtime', 'sig', 'fder', and 'sder' must be of equal length!")
  if(!is.list(infs)|length(unique(lengths(infs)))!=1|!all(sapply(infs, function(x) is.numeric(x)|is.na(x)))) stop("Argument 'infs' must be a list with numeric elements of equal length!")
  if(any(c(na.omit(unlist(infs)), sdmin, sigmax, fdcross, fdcross_nc) > length(rtime))) stop("Some peak markers are out of the data range!")

  #Mark pairs where either inflection point is NOT present
  inf_chk <- Reduce('|', lapply(infs, is.na))

  #Separate inflection points for the peaks
  #Use the named elements (or the documented left/right order): choosing by index sums swapped left and right
  #whenever NAs made sum(left) > sum(right)
  linfs <- if(!is.null(infs[["left"]])) infs[["left"]] else infs[[1]]
  rinfs <- if(!is.null(infs[["right"]])) infs[["right"]] else infs[[2]]

  #Detect peaks which are likely shoulders or round peaks: SD minima without a signal maximum of their own (.own_max)
  max_chk <- is.na(.own_max(sdmin, sigmax, linfs, rinfs, sig))

  #Finally, filter all inflection points and peak apices that do not fit at least one of the criteria (likely baseline-resolved and fused peaks)
  bf <- which(!(inf_chk|max_chk))
  if(length(bf)==0) .detect_stop(paste0("No peak with a clear start and end could be found in the selected data (every candidate peak lacks a ",
                                        "signal maximum or an inflection point on one side). Try a wider retention time range, a different ",
                                        "smoothing setting, or lower peak detection sensitivity values."))

  #Carry out ApexTrack expansion on all 'bf' peaks with the given liftoff and touchdown (preliminary baselines: where those of
  #neighbouring peaks overlap, the peaks are fused, see find_fused)
  #Compile expansion limits
  #The outer limits come from the neighbouring peaks' inflection points; when the neighbour has none (NA), use the nearest
  #available one further out (or the data limit) instead of passing NA to apexbnds()
  prev_r <- rinfs[seq_len(min(bf)-1)]
  prev_r <- prev_r[!is.na(prev_r)]
  next_l <- linfs[seq_along(linfs) > max(bf)]
  next_l <- next_l[!is.na(next_l)]
  end_l <- c(if(length(prev_r)==0) 1 else prev_r[length(prev_r)], rinfs[bf][-length(rinfs[bf])])
  str_l <- linfs[bf]
  str_r <- rinfs[bf]
  end_r <- c(linfs[bf][-1], if(length(next_l)==0) length(sig) else next_l[1])

  #Run ApexTrack (retrieves expanded peak boundaries but also slopes and intercepts of the corresponding linear baselines)
  res <- apexbnds(end_l, str_l, str_r, end_r, rtime, sig, fder, sder, liftoff = liftoff, touchdown = touchdown, confirm = 0, noise = noise)
  return(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Detect fused boundaries from initial ApexTrack expansion results
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Detect fused boundaries from initial ApexTrack expansion results
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' This function is intended to be used after \code{base_raw} to detect expanded baseline intersections and find fused peak boundaries
#' (only those characterised by a valley/signal minimum, not shoulder or round peaks).
#'
#' @param input The output of \code{\link{apexbnds}} containing estimates of baseline-resolved boundaries (preferably originating from \code{\link{base_raw}}).
#' @param rtime A \code{numeric} vector of retention time (x-axis) data.
#' @param sdmax Indices of second derivative maxima along \code{rtime}.
#' @param sigmin Indices of signal minima along \code{rtime}.
#'
#' @return A \code{list} of length 2 containing:
#' \describe{
#' \item{bounds}{Named \code{numeric} vector of fused peak indices.}
#' \item{peak_inds}{Peak numbers corresponding to indices in list element \code{bounds}.}
#'}
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{base_raw}}, \code{\link{apexbnds}}
#'
#' @keywords internal
find_fused <- function(input, rtime, sdmax, sigmin) {
  #Preliminary checks
  if(!is.list(input)|!all(c("initial", "starts", "ends", "slopes", "intercepts") %in% names(input))) stop("The 'input' data must originate from ApexTrack ('apexbnds' or 'base_raw' functions)!")

  #Determine which consecutive lines cross, and at which x-coordinate (retention time)
  raw_str <- input[["starts"]]
  raw_end <- input[["ends"]]
  slps <- input[["slopes"]]
  ints <- input[["intercepts"]]
  str_r <- input[["initial"]][,"str_r"]
  end_r <- input[["initial"]][,"end_r"]

  #Loop through lines to check for intersections (make sure the y-value of intersections is above zero)
  trng <- range(rtime, na.rm = TRUE)
  #seq_along(): with a single baseline, seq(raw_str) would give 1:raw_str[1] and compare non-existent lines
  linecross <- sapply(seq_along(raw_str)[-length(raw_str)], function(x) {
    comp <- c(raw_str[x+1], raw_end[x])
    if(comp[1]<=comp[2]) {
      l1 <- c(ints[x], slps[x])
      l2 <- c(ints[x+1], slps[x+1])
      res <- insect(l1, l2)[1]
      if(res>=trng[1] & res<=trng[2] & !is.na(res)) {
        res <- which.min(abs(rtime-res))
        res <- if(res>=str_r[x] & res<=end_r[x]) res else NA
      } else res <- NA
      #} else if(abs(diff(comp))<=1) {
      ##Check if there is a signal minimum nearby
      #near_chk <- median(corresp(comp, sigmin, minsim = 1), na.rm = TRUE)
      #if(is.na(near_chk)) {
      #  #Check if there is an SD maximum instead
      #  near_chk <- median(corresp(comp, sdmax, minsim = 1), na.rm = TRUE)
      #}
      ##If still not, take the rounded median as the boundary
      #res <- if(!is.na(near_chk)) round(near_chk, 0) else round(median(comp),0)
    } else res <- NA
    names(res) <- x
    return(res)
  })
  fused_bnds <- linecross[!is.na(linecross)]
  if(length(fused_bnds)>0) {
    inds <- as.numeric(names(fused_bnds))
    names(fused_bnds) <- rep("F", length(fused_bnds))
  } else fused_bnds <- inds <- NA
  return(list(bounds = fused_bnds, peak_inds = inds))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Fuse intersecting initial ApexTrack lines to finalize baseline-resolved peak boundaries
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Fuse and expand intersecting baselines via ApexTrack
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' This function is designed to be applied after \code{\link{base_raw}} and \code{\link{find_fused}} to fuse intersecting initial ApexTrack
#' baselines and carry out secondary expansion (where appropriate) and derive final start/end indices of baseline-resolved peak/peak groups.
#'
#' @param fused \strong{Data} indices of fused peak boundaries
#' @param inds_fused \strong{Peak} indices of fused peaks corresponding to \code{fused} (determined by \code{\link{find_fused}}).
#' @param base_str,base_end Indices of baseline-resolved peak starts and ends as determined by \code{\link{base_raw}} or another ApexTrack-based workflow.
#' @param rtime A \code{numeric} vector of retention time (x-axis) data.
#' @param sig A \code{numeric} vector of signal (y-axis) data.
#' @param fder,sder Both \code{numeric} vectors of first (\code{fder}) and second (\code{sder}) derivatives of \code{sig}.
#' @param liftoff,touchdown Single \code{numeric} parameters of ApexTrack expansion (see \code{\link{apexbnds}}).
#' @param thr Optional two-column \code{matrix} of the slope-difference thresholds of the peaks (element \code{thr} of the \code{\link{base_raw}} result).
#' When given, a group of fused peaks is tested and expanded with the start threshold of its first and the end threshold of its last peak,
#' i.e. Liftoff % and Touchdown % of the slope differences at their inflection points; otherwise \code{liftoff} and \code{touchdown} are applied
#' to the slopes at the group's preliminary start and end.
#'
#' @return A \code{list} with 2 elements containing the final start (element \code{starts}) and end (element \code{ends})
#' indices of baseline-resolved peaks along \code{sig}.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{apexbnds}}, \code{\link{base_raw}}, \code{\link{find_fused}}
#'
#' @keywords internal
base_fused <- function(fused, inds_fused, base_str, base_end, rtime, sig, fder, sder, liftoff, touchdown, thr = NULL) {
  #Preliminary checks
  if(length(fused)!=length(inds_fused)|!is.numeric(inds_fused)) stop("Fused peak indices 'inds_fused' must be a numeric vector equal in length to 'fused'!")
  if(length(unique(lengths(list(rtime, sig, fder, sder))))!=1) stop("Vectors 'rtime', 'sig', 'fder', and 'sder' must be of equal length!")

  #Create copy of baseline starts and ends
  str_bkp <- cur_str <- base_str
  end_bkp <- cur_end <- base_end

  #Split into continuous chunks
  new_inds <- split(inds_fused, cumsum(c(1, diff(inds_fused) != 1))) #split(inds_fused, cummax(c(1,diff(inds_fused))))

  #Loop through the baseline groups and run ApexTrack
  endl_new <- strl_new <- strr_new <- endr_new <- c()
  for(i in seq_along(new_inds)) {
    crng <- range(new_inds[[i]], na.rm = TRUE)
    cur_str[seq(crng[1], crng[2]+1, by = 1)] <- NA #cur_str[-seq(crng[1], crng[2]+1, by = 1)]
    cur_end[seq(crng[1], crng[2]+1, by = 1)] <- NA #cur_end[-seq(crng[1], crng[2]+1, by = 1)]
    endl_new[i] <- if(crng[1]==1) 1 else end_bkp[crng[1]-1]
    strl_new[i] <- str_bkp[crng[1]]
    strr_new[i] <- end_bkp[crng[2]+1]
    endr_new[i] <- if(crng[2]==length(str_bkp)-1) length(rtime) else str_bkp[crng[2]+2]
    #Check if rightmost expansion boundaries of this peak group equal the leftmost expansion boundaries of the last peak group
    #If so, adjust the expansion limits to avoid overlapping/fusing again
    if(identical(c(endl_new[i], strl_new[i]), c(strr_new[i-1], endr_new[i-1]))) {
      closechk <- abs(strl_new[i]-endl_new[i])==1
      endr_new[i-1] <- if(closechk) strr_new[i-1] else round(median(c(strr_new[i-1], endr_new[i-1])),0)-1
      endl_new[i] <- if(closechk) strl_new[i] else round(median(c(endl_new[i], strl_new[i])),0)
    }
  }
  cur_str <- cur_str[!is.na(cur_str)]
  cur_end <- cur_end[!is.na(cur_end)]
  #The group baseline runs from the start of its first to the end of its last preliminary baseline. It is tested there against the
  #thresholds of the first peak's start and the last peak's end (Liftoff % and Touchdown % of the slope differences at their inflection
  #points) and expanded further only where these are not met
  gthr <- if(!is.null(thr)) cbind(sapply(new_inds, function(x) thr[min(x), 1]), sapply(new_inds, function(x) thr[max(x)+1, 2]))
  apex_fin <- apexbnds(endl_new, strl_new, strr_new, endr_new, rtime, sig, fder, sder, liftoff, touchdown, confirm = 0, thr = gthr)
  cur_str <- sort(c(cur_str, apex_fin[["starts"]]))
  cur_end <- sort(c(cur_end, apex_fin[["ends"]]))
  names(cur_str) <- names(cur_end) <- rep("B", unique(length(cur_str),length(cur_end)))
  return(list(starts = cur_str, ends = cur_end))
}

#Valley drop lines of fused peaks (ApexTrack): each fused boundary is moved to the point of minimum height above the final baseline of
#its group (the straight line from the group's start to its end), searched between the right inflection point of the peak before
#and the left inflection point of the peak after it ('lo', 'hi'). Boundaries outside every group are left as they are
.valley_drop <- function(fused, lo, hi, starts, ends, sig) {
  for(k in seq_along(fused)) {
    s <- suppressWarnings(max(starts[starts <= fused[k]])); e <- suppressWarnings(min(ends[ends >= fused[k]]))
    if(!is.finite(s) || !is.finite(e) || e <= s || is.na(lo[k]) || is.na(hi[k]) || hi[k] < lo[k]) next
    idx <- seq(max(lo[k], s + 1), min(hi[k], e - 1))
    if(length(idx) == 0 || idx[1] > idx[length(idx)] || anyNA(sig[c(s, e, idx)])) next
    h <- sig[idx] - (sig[s] + (sig[e] - sig[s]) * (idx - s) / (e - s))
    fused[k] <- idx[which.min(h)]
  }
  fused
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Find shoulder and round peak boundaries (when all others are available)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Detect shoulder and round peak boundaries (when all others are available)
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' The function is designed to be applied after all of \code{\link{base_raw}}, \code{\link{find_fused}}, and \code{\link{base_fused}} and
#' detects shoulder and round peak boundaries. A shoulder boundary (two or more inflection points between the apices) is placed
#' midway between the first and the last of these inflection points, a round-peak boundary midway between the two apices.
#'
#' @param bnds \strong{Final} start and end \code{numeric} indices of baseline-resolved peaks.
#' @param infs A \code{numeric} vector of all inflection point indices.
#' @param sdmin A \code{numeric} vector of second derivative minima (representing peaks).
#' @param sdmax A \code{numeric} vector of second derivative maxima indices.
#' @param fder,sder Both \code{numeric} vectors of first (\code{fder}) and second (\code{sder}) derivatives.
#' @param fd_thres A \code{numeric} vector of first derivative peak detection thresholds (e.g. obtained via \code{\link{chrom_derlims}}).
#' @param sd_thres Second derivative thresholds similar to \code{fd_thres}.
#'
#' @return A \code{named} \code{numeric} vector of shoulder and round peak indices, named \code{"S"} and \code{"R"}, respectively.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{chrom_derlims}}
#'
#' @keywords internal
find_shld <- function(bnds, infs, sdmin, sdmax, fder, sder, fd_thres, sd_thres) {
  #Preliminary checks
  if(!all(sapply(list(bnds, infs, sdmin, sdmax, sder, fd_thres, sd_thres), is.numeric))) stop("All input data must be numeric vectors!")

  #Loop through consecutive peak pairs
  sr_bnds <- sr_nms <- c()
  for(i in seq_along(sdmin[-length(sdmin)])) {
    apex1 <- sdmin[i]
    apex2 <- sdmin[i+1]
    wrk_rng <- (apex1+1):(apex2-1)
    #Check whether there is at least 1 boundary between consecutive peaks
    if(any(bnds %in% wrk_rng)) next else {

      #Check if there are at least two inflection points
      inf_chk <- which(infs %in% wrk_rng)
      if(length(inf_chk)>1) {
        sr_nms <- append(sr_nms, "S")
        #The boundary is the midpoint between the earliest and the latest of these inflection points
        #(this was the intent of a former search that compared data indices with derivative thresholds, so that it
        #depended on the signal scale; the point of largest second derivative or of the flattest first derivative
        #was tried instead, but gave less accurate shoulder areas on synthetic peaks and against LabSolutions)
        sr_bnds <- append(sr_bnds, round(mean(range(infs[inf_chk])),0))
      } else {
        sr_nms <- append(sr_nms, "R")
        #Round peaks: the midpoint between the two apices
        sr_bnds <- append(sr_bnds, round(median(wrk_rng, na.rm = TRUE),0))
      }
    }
  }
  if(length(sr_bnds)==0) sr_bnds <- NA else names(sr_bnds) <- sr_nms
  return(sr_bnds[!duplicated(sr_bnds)])
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Merge data from original and smoothed derivatives and determine matches between them to remove spurious/irreproducible values
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Merge peak markers from original and smoothed derivatives
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Merges the results of \code{\link{peakmark}} into a final list of peak markers based on their similarity.
#'
#' @param marks The \code{\link{peakmark}} output (i.e. compliant and non-compliant peak markers) derived from original (unsmoothed) derivatives.
#' @param smooth_marks Either \code{NA} or a \code{data.frame} output from \code{\link{peakmark}} using smoothed derivatives. When \code{NA},
#' \code{marks} are returned as a \code{list} (see \strong{Value}).
#' @param minsim The distance (in point indices) within which to look for matching markers between \code{marks} and \code{smooth_marks}.
#' Defaults to ±3 points.
#' @param max_w Additional maximum width parameter (in point indices) to use for second derivative maxima/minima when \code{minsim} fails.
#' Defaults to \code{NA}. See \strong{Details}.
#'
#' @details
#' The function tests whether a peak marker of a given type in \code{marks} has an equivalent in \code{smooth_marks} that is within ±\code{minsim}.
#' Where this is true, the rounded \code{mean} value of both markers is taken as the final value.
#' Where \code{minsim} criterion fails and the marker type is a second derivative extreme (minimum or maximum), 1/4 of \code{max_w}
#' (representing the maximum smooth width - a product of smoothing points and passes) is applied as an additional criterion.
#' If \code{max_w} is \code{NA} or <10, it is set to 10 points. Else, the presence of \strong{signal} maximum or minimum within ±\code{max_w} is checked
#' when the marker in question is a second derivative minimum or maximum, respectively.
#'
#' @return A named \code{list} where each element contains a specific type of peak marker (name suffixes \code{_minima}, \code{_maxima}, \code{_downcr},
#' \code{_upcr}) for signal, first derivatives, or second derivatives (prefixes \code{sig}, \code{FD}, or \code{SD}).
#' Non-compliant markers are additionally suffixed with \code{_nc}.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{chrom_smooth}}, \code{\link{peakmark}}, \code{\link{peakfind}}
#'
#' @keywords internal
markmerge <- function(marks, smooth_marks = NA, max_w = NA, minsim = 3) {

  #Preliminary checks
  chklist <- if(is.data.frame(smooth_marks)) list(marks, smooth_marks) else list(marks)
  if(!all(lapply(chklist, ncol)==18) | !all(sapply(chklist, function(x) colnames(x) %in% c("sig_minima", "sig_maxima", "FD_minima", "FD_maxima", "FD_downcr", "FD_upcr", "SD_minima", "SD_maxima", "SD_downcr", "SD_upcr", "FD_minima_nc", "FD_maxima_nc", "FD_upcr_nc", "FD_downcr_nc", "SD_minima_nc", "SD_maxima_nc", "SD_upcr_nc", "SD_downcr_nc")))) {
    stop("Peak marker arguments 'marks' and 'smooth_marks' must be output from function 'peakmark'!")
  }
  if(!is.data.frame(smooth_marks)) cat("\nFinal peak markers were retrieved from the 'marks' input argument alone since 'smooth_marks' was not provided!")
  if(!is.numeric(minsim) | length(minsim)!=1) stop("The minimum similary 'minsim' must be a single numeric value!")
  if(!is.na(max_w) & !is.numeric(max_w)) stop("Argument 'max_w' must either be a numeric value or NA!")

  res <- list()

  if(!is.data.frame(smooth_marks)) {
    res <- lapply(as.list(marks), function(x) x[!is.na(x)])
  } else {
    for(i in colnames(smooth_marks)) {
      res[[i]] <- sapply(seq_along(smooth_marks[,i]), function(x) { res <- abs(smooth_marks[x,i]-marks[,i])
      if(!all(is.na(res))) {
        minres <- min(res, na.rm = TRUE)
        chk <- which(res == minres)[1]
        if(minres<=minsim) {
          finres <- round(mean(c(marks[chk,i], smooth_marks[x,i]), na.rm = TRUE),0)
        } else if(any(c("SD_minima", "SD_maxima") %in% i)) {
          wd <- if(is.na(max_w) | max_w/4 <= 4) 10 else round(max_w/4,0)

          if(i == "SD_minima") {
            sdres <- abs(smooth_marks[x,i]-smooth_marks[,"sig_maxima"])
          } else if(i == "SD_maxima") {
            sdres <- abs(smooth_marks[x,i]-smooth_marks[,"sig_minima"])
          }
          if(!all(is.na(sdres))) {
            sdchk <- any(sdres < wd, na.rm = TRUE)
            if(sdchk & minres<=wd) {
              finres <- round(mean(c(marks[chk,i], smooth_marks[x,i]), na.rm = TRUE),0)
            } else return(NA)
          } else return(NA)
        } else return(NA)
      } else return(NA)
      })
      res <- lapply(res, function(x) x[!is.na(x)])
    }
  }
  #A marker type with no values ends up as logical(0) (from an all-NA column), which later numeric checks reject: use numeric(0)
  res <- lapply(res, function(x) if(is.logical(x)) as.numeric(x) else x)
  return(res)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Reject SD minima which don't have at least one nearby inflection point AND don't have a corresponding signal maximum (sigmax)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Reject those SD minima without proximal inflection points
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Removes SD minima which do not have any proximal inflection points, prior to peak detection.
#'
#' @param sdmin A \code{numeric} vector of SD minima indices.
#' @param sigmax A \code{numeric} vector of signal maxima indices.
#' @param input The output of \code{\link{markmerge}} containing all peak markers.
#' @param sig An \strong{optional} \code{numeric} vector of the (smoothed) signal. When given, a marker that fails the check is kept
#' when it is the nearest marker of a signal maximum that no kept marker covers (a kept marker covers it when no valley deeper than
#' 10 times the noise of \code{sig} lies between them) and that rises more than 10 times the noise above the lowest signal towards
#' the nearest kept marker on either side, so that no clear apex is lost. Defaults to \code{NULL}.
#'
#' @return A numeric vector of filtered \code{sdmin} values. When markers were removed, their number is given in its attribute
#' \code{"dropped"}.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
sdmin_infchk <- function(sdmin, sigmax, input, sig = NULL) {

  #Preliminary checks
  chkvec <- c(sdmin, sigmax)
  if(!is.numeric(chkvec) | any(is.na(chkvec))) stop("Input signal maxima 'sigmax' and SD minima 'sdmin' must be numeric vectors without NAs!")
  if(!is.list(input) | !all(c("sig_minima", "sig_maxima", "FD_minima", "FD_maxima", "FD_downcr", "FD_upcr", "SD_minima", "SD_maxima",
                              "SD_downcr", "SD_upcr", "FD_minima_nc", "FD_maxima_nc", "FD_upcr_nc", "FD_downcr_nc", "SD_minima_nc",
                              "SD_maxima_nc", "SD_upcr_nc", "SD_downcr_nc") %in% names(input))) stop("The 'input' data must be from function 'markmerge'!")
  input <- unlist(input)
  input <- input[-grep("^sig_maxima|^sig_minima|^FD_downcr|^SD_minima|^FD_minima|^FD_maxima|SD_maxima_nc", names(input))]
  if(!is.numeric(input) | !is.atomic(input) | any(is.na(input))) stop("All input data must be numeric without NAs!")
  #if(!is.numeric(minsim) | length(minsim)!=1) stop("The minimum similarity 'minsim' must be a single numeric value!")

  #Processing
  rmvec <- c()
  infchk_lax <- infchk_rigid <- smaxchk <- c()
  for(i in seq_along(sdmin)) {

    #Get right-side and left-side subsets of input data
    subs <- list(input[input<sdmin[i]], input[input>sdmin[i]])
    inf_nms <- c("SD_downcr", "SD_upcr")

    #Check for proximity of inflection points
    infchk <- sapply(seq_along(subs), function(x) {
      res <- names(subs[[x]])[which.min(abs(subs[[x]]-sdmin[i]))]
      res <- length(grep(inf_nms[x], res))>0
      return(res)
    })

    infchk_rigid <- any(infchk)
    infchk_lax <- all(infchk)

    if(!infchk_rigid) rmvec <- append(rmvec, i)

    #Check for corresponding sigmax
    #diffres <- abs(sdmin[i]-sigmax)
    #minres <- unique(min(diffres, na.rm = TRUE))
    #smaxchk <- minres<=minsim

    #if(!infchk_rigid|!any(c(infchk_lax, smaxchk))) rmvec <- append(rmvec, i)
  }

  #A real apex is never lost here: the inflection points of the merged markers can be missing (a crossing of the smoothed second
  #derivative without a match in the unsmoothed one is dropped by markmerge), which removed big, isolated peaks. A signal maximum
  #whose nearest marker was removed is covered when a kept marker on either side lies on the same peak (no valley deeper than
  #10 times the noise of 'sig' between them). Otherwise, when it rises more than 10 times the noise above the lowest signal
  #towards the nearest kept marker (or the end of the data) on either side, the removed marker nearest to it is kept (tallest
  #maxima first, so that a broad noisy top gets one marker only)
  if(length(rmvec)>0 && is.numeric(sig) && length(sig) >= max(c(sdmin, sigmax, 1)) && length(sigmax)>0) {
    sok <- sig[is.finite(sig)]
    k <- min(21, length(sok) - (1 - length(sok) %% 2))
    nz <- if(k >= 3) { r <- sok - stats::runmed(sok, k, endrule = "median"); r <- r[r!=0]; if(length(r)>=3) stats::mad(r) else 0 } else 0
    kept <- sdmin[-rmvec]
    gone <- sdmin[rmvec]
    for(m in sigmax[order(-sig[sigmax])]) {
      if(length(gone)==0) break
      if(!is.finite(sig[m])) next
      #only maxima whose nearest marker was removed
      if(min(abs(gone-m)) >= min(c(Inf, abs(kept-m)))) next
      kl <- kept[kept < m]
      kr <- kept[kept > m]
      vl <- min(sig[(if(length(kl)>0) max(kl) else 1):m], na.rm = TRUE)
      vr <- min(sig[m:(if(length(kr)>0) min(kr) else length(sig))], na.rm = TRUE)
      if(length(kl)>0 && !isTRUE(vl < min(sig[max(kl)], sig[m]) - 10*nz)) next
      if(length(kr)>0 && !isTRUE(vr < min(sig[min(kr)], sig[m]) - 10*nz)) next
      prom <- sig[m] - max(vl, vr)
      if(is.finite(prom) && prom > 10*nz && prom > 0) {
        back <- gone[which.min(abs(gone-m))]
        kept <- sort(c(kept, back))
        gone <- gone[gone!=back]
      }
    }
    if(length(gone) < length(rmvec)) cat("\n", length(rmvec)-length(gone), " SD minima peak markers without proximal inflection points were kept: each is the only marker of a clear signal maximum.", sep = "")
    rmvec <- which(sdmin %in% gone)
  }

  if(length(rmvec)>0) {
    cat("\nA total of ", length(rmvec), " SD minima peak markers were removed based on absence of proximal inflection points.")
    sdmin <- sdmin[-rmvec]
    attr(sdmin, "dropped") <- length(rmvec)
  }
  return(sdmin)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Detect SD minima bunching and remove spurious SD minima
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Detect and mitigate bunching within second derivative minima
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Removes bunched second derivative minima prior to attempting peak detection.
#'
#' @param sdmin A \code{numeric} vector containing data indices of second derivative minima.
#' @param sigmax A \code{numeric} vector containing data indices of signal maxima.
#' @param max_w The average peak width (in point indices, e.g. the width at 5% height estimated by \code{\link{chrom_width}});
#' 1/4th of this value (at least 10 points) is used as the distance limit for bunching (see \strong{Details}). When \code{NA} (default), the limit is 10 points.
#' @param sig An \strong{optional} \code{numeric} vector of the (smoothed) signal, used to recognise real valleys between
#' bunched peaks and to keep the tallest candidate. Defaults to \code{NULL} (no signal: the former rules are used).
#'
#' @details The function detects groups of 2 or more second derivative (SD) minima (\code{sdmin}) which are less than the
#' distance limit apart. Each SD minimum within these groups is tested for a proximal signal maximum (within 3 points).
#' Candidates that each have their own signal maximum, with a real valley between the two maxima, are real neighbouring
#' peaks and are kept apart: the valley must be deeper than 5 times the noise of \code{sig} (the median absolute deviation
#' of \code{sig} from its running median) and than 5% of the lower maximum's height above the median signal.
#' Of the candidates that remain bunched together, only the tallest (the highest signal at its own maximum or, without one,
#' at the SD minimum) is kept. Without \code{sig}, a candidate with the only proximal maximum of its group is kept,
#' otherwise the one closest to the median of the group.
#'
#' @return A numeric vector of filtered \code{sdmin} values.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
detect_bunch <- function(sdmin, sigmax, max_w = NA, sig = NULL) {

  #Preliminary checks
  chkvec <- c(sdmin, sigmax)
  if(!is.numeric(chkvec) | any(is.na(chkvec))) stop("Input signal maxima 'sigmax' and SD minima 'sdmin' must be numeric vectors without NAs!")

  #Processing
  rmvec <- c()
  #The limit is the larger of 10 points and a quarter of 'max_w' (about 2.4 standard deviations of a Gaussian peak when 'max_w'
  #is chrom_width's 'width_5_mean'). (A limit below 10 points for narrow peaks mostly added noise peaks on GC-MS traces;
  #candidates with their own maxima are kept apart by the valley test below.)
  wd <- if(length(max_w)!=1 || is.na(max_w) || max_w/4 <= 10) 10 else round(max_w/4,0)
  sdmin_diffs <- diff(sdmin)
  which_prox <- which(sdmin_diffs < wd)
  use_sig <- is.numeric(sig) && length(sig) >= max(c(sdmin, sigmax, 1)) && sum(is.finite(sig)) >= 3
  nz <- NULL

  if(length(which_prox)>0) {
    prox_grp <- split(which_prox, cumsum(c(1, diff(which_prox) != 1)))
    prox_grp <- lapply(prox_grp, function(x) append(x, max(x)+1))

    #Loop through the bunched groups
    for(i in seq_along(prox_grp)) {
      cur_bnch <- sdmin[prox_grp[[i]]]

      #Check which of the bunched sdmins have a corresponding sigmax
      bnch_sigmax <- sapply(cur_bnch, function(z) {
        if(length(sigmax)==0) return(NA)
        diffres <- abs(z-sigmax)
        minres <- unique(min(diffres, na.rm = TRUE))
        corres <- which(diffres == minres & diffres <= 3)
        if(length(corres)>=1) round(mean(sigmax[corres], na.rm = TRUE),0) else NA
      })
      bnchcond_1 <- which(!is.na(bnch_sigmax))

      if(use_sig) {
        #Noise of the signal (computed once): median absolute deviation from a running median
        if(is.null(nz)) {
          sok <- sig[is.finite(sig)]
          k <- min(2*wd+1, length(sok) - (1 - length(sok) %% 2))
          nz <- if(k >= 3) stats::mad(sok - stats::runmed(sok, k, endrule = "median")) else 0
          med <- stats::median(sok)
        }
        #Split the group at real valleys between candidates that each have their own signal maximum
        cuts <- c()
        own <- bnchcond_1[!duplicated(bnch_sigmax[bnchcond_1])]
        for(j in seq_along(own)[-1]) {
          a <- bnch_sigmax[own[j-1]]; b <- bnch_sigmax[own[j]]
          if(b <= a + 1) next
          seg <- sig[a:b]
          if(any(!is.finite(seg))) next
          lowmax <- min(sig[a], sig[b])
          depth <- lowmax - min(seg)
          if(depth > 5*nz && depth > 0.05*(lowmax - med)) cuts <- c(cuts, a - 1 + which.min(seg))
        }
        sub <- findInterval(cur_bnch, sort(cuts)) #candidates on either side of a valley belong to different sub-groups
        #Keep the tallest candidate of each sub-group
        tall <- sig[ifelse(is.na(bnch_sigmax), cur_bnch, bnch_sigmax)]
        tall[!is.finite(tall)] <- -Inf
        keep <- unlist(lapply(split(seq_along(cur_bnch), sub), function(x) x[which.max(tall[x])]))
        bnch_rmark <- prox_grp[[i]][-keep]
      } else if(length(bnchcond_1)==0 | length(bnchcond_1)>1) {
        #If there is either A) No corresponding sigmax or B) More than one sigmax corresponding to the points,
        #take the median and mark the rest of the sdmins for removal.
        bnch_rmark <- prox_grp[[i]][!prox_grp[[i]] %in% round(median(prox_grp[[i]], na.rm = TRUE),0)]
      } else {
        #Otherwise, simply select the matching sdmin and mark others for removal.
        bnch_rmark <- prox_grp[[i]][!prox_grp[[i]] %in% prox_grp[[i]][bnchcond_1]]
      }
      rmvec <- append(rmvec, bnch_rmark)
    }
  }
  if(length(rmvec)>0) {
    cat("\nA total of ", length(rmvec), " SD minima peak markers were removed due to bunching.")
    sdmin <- sdmin[-rmvec]
  } else cat("\nNo bunching was detected among SD minima.")
  return(sdmin)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Merge adjacent SD minima with complementary inflection points (for broad peaks with multiple markers)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Merge adjacent SD minima with complementary inflection points
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{peakfind}} workflow, not intended for standalone use.
#'
#' Detects and merges adjacent second derivative (SD) minima that have complementary inflection points, where one has only a left
#' inflection point and the adjacent one has only a right inflection point. This pattern occurs in broad peaks where multiple SD minima
#' are detected but together represent a single underlying peak.
#'
#' @param sdmin A \code{numeric} vector of SD minima indices (peak markers).
#' @param linfs A \code{numeric} vector of left inflection point indices corresponding to each SD minimum. May contain \code{NA} values.
#' @param rinfs A \code{numeric} vector of right inflection point indices corresponding to each SD minimum. May contain \code{NA} values.
#' @param sig A \code{numeric} vector of signal values used to determine which SD minimum is closer to the true peak apex.
#'
#' @details
#' The function iterates through adjacent pairs of SD minima and checks for the complementary pattern: the first has a left inflection
#' point but no right (\code{NA}), while the second has a right inflection point but no left (\code{NA}). When this pattern is found,
#' the two are merged by keeping the SD minimum closer to the signal maximum within the region and inheriting both inflection points.
#'
#' This addresses a limitation of \code{\link{detect_bunch}}, which only considers index proximity. Broad peaks may have SD minima
#' spaced far apart (beyond the bunching threshold) but still represent a single peak due to their complementary inflection point pattern.
#'
#' @return A \code{list} with three components:
#' \describe{
#'   \item{sdmin}{The filtered \code{numeric} vector of SD minima indices after merging.}
#'   \item{linfs}{The corresponding left inflection point indices.}
#'   \item{rinfs}{The corresponding right inflection point indices.}
#' }
#'
#' @seealso \code{\link{peakfind}}, \code{\link{detect_bunch}}, \code{\link{det_infs}}
#'
#' @keywords internal
merge_compl_infs <- function(sdmin, linfs, rinfs, sig) {

  #Return early if fewer than 2 SD minima
  if (length(sdmin) < 2) {
    return(list(sdmin = sdmin, linfs = linfs, rinfs = rinfs))
  }

  #Validate input lengths
  if (length(unique(lengths(list(sdmin, linfs, rinfs)))) != 1) {
    stop("Lengths of 'sdmin', 'linfs', and 'rinfs' must be equal!")
  }

  merge_idx <- c()  # Indices to remove after merging

  for (i in 1:(length(sdmin) - 1)) {
    # Check if current has left but no right, and next has right but no left
    if (!is.na(linfs[i]) && is.na(rinfs[i]) && is.na(linfs[i + 1]) && !is.na(rinfs[i + 1])) {
      # These are likely parts of the same peak - keep the one closer to signal max
      peak_region <- sdmin[i]:sdmin[i + 1]
      sig_max_idx <- peak_region[which.max(sig[peak_region])]

      if (abs(sdmin[i] - sig_max_idx) <= abs(sdmin[i + 1] - sig_max_idx)) {
        # Keep i, merge right inf from i+1
        rinfs[i] <- rinfs[i + 1]
        merge_idx <- c(merge_idx, i + 1)
      } else {
        # Keep i+1, merge left inf from i
        linfs[i + 1] <- linfs[i]
        merge_idx <- c(merge_idx, i)
      }
    }
  }

  if (length(merge_idx) > 0) {
    sdmin <- sdmin[-merge_idx]
    linfs <- linfs[-merge_idx]
    rinfs <- rinfs[-merge_idx]
    cat("\nMerged ", length(merge_idx), " SD minima with complementary inflection points.", sep = "")
  }

  return(list(sdmin = sdmin, linfs = linfs, rinfs = rinfs))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Filter peaks based on peak area, S/N ratio, inflection point width, and/or simple height criteria
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Filter peaks based on various chromatography-relevant criteria
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Filters detected peaks based on any combination of signal-to-noise ratio (S/N), height, as well as inflection point peak area and/or width.
#'
#' @param rtime Retention time \code{numeric} vector.
#' @param sig Signal \code{numeric} vector.
#' @param apices Indices of peak apices along \code{rtime} and \code{sig}.
#' @param linfs,rinfs Indices of left and right inflection points.
#' @param crit A \strong{named} \code{numeric} vector of criteria to filter by, including: height (\code{ht}), inflection point width (\code{wd}),
#' inflection point area (\code{pa}), and/or S/N ratio (\code{sn}).
#' @param noise The noise component of the S/N ratio, calculated by the \code{\link{noise_calc}} function.
#' @param logic The logic used to combine different criteria. One of: \code{"OR"} or \code{"AND"}.
#' @param pa_vals An \strong{optional} \code{numeric} vector of peak areas (one per apex) to test against \code{crit["pa"]}, e.g. the areas
#' above the peaks' baselines (\code{top_pa} of \code{\link{peakfind}}). When \code{NULL} (default), the area between the
#' inflection points is integrated down to zero signal. As for all criteria, an \code{NA} value counts as failing; \code{\link{peakfind}}
#' passes \code{Inf} for an area that could not be measured (not above the baseline it is measured from), so that such a peak passes.
#' (In \code{\link{peakfind}}, the height and S/N criteria are tested there, from the baseline of the peak's group, not by this function.)
#'
#' @return A list of length 2:
#' \describe{
#' \item{results}{Vector of \code{logical} values equal in length to \code{apices}. \code{TRUE} marks peaks for removal.}
#' \item{info}{Information about the distribution of filtered peaks based on all relevant criteria.}
#' }
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
rej_filter <- function(rtime = NA, sig, apices, linfs = NA, rinfs = NA, crit = c(ht = NA, wd = NA, pa = NA, sn = NA), noise = NA, logic = "OR", pa_vals = NULL) {

  #Preliminary checks
  if(!any(c("OR","AND") %in% logic)) stop("Argument 'logic' must be one of: 'AND', 'OR'!")
  if(all(is.na(crit))) {
    info <- c("\nNo peaks were marked for removal since no rejection criteria were provided.")
    cat(info)
    return(list(results = rep(FALSE, length(apices)), info = info))
  }
  if(all(is.na(c(linfs,rinfs))) & any(!is.na(crit[c("pa","wd")]))) stop("When peak top area 'pa' or peak inflection point width 'wd' are provided as criteria, inflection points must be included!")
  if(!is.numeric(sig) | !is.atomic(sig)) stop("The 'sig' input must be a numeric vector!")
  marklst <- Filter(Negate(anyNA), list(apices, linfs, rinfs))
  if(any(sapply(marklst, function(x) !all(is.numeric(x) & !is.na(x) & x>0 & max(x, na.rm = TRUE) <= length(sig))))) stop("Indices of peak apices and inflection points must be within the range of input 'sig' data!")
  if(length(unique(lengths(marklst)))!=1) stop("Peak marker vectors 'apices', 'linfs', and 'rinfs' must be of equal length!")
  #if(!all(sapply(seq_along(apices), function(x) linfs[x]<apices[x] & rinfs[x]>apices[x]))) stop("Left and right inflection points must occur prior to and after corresponding peak apices, respectively!")
  if(!any(c("AND", "OR") %in% logic)) stop("Argument 'logic' must be one of: 'AND', 'OR'!")

  critnm <- c("ht" = NA, "wd" = NA, "pa" = NA, "sn" = NA)
  if(all(is.na(crit))) {
    return("No peaks were marked for removal because no rejection criteria were provided.")
  } else if(!all(names(crit) %in% c("ht", "wd", "pa", "sn"))) {
    stop(paste0("Names of the rejection criteria vector must be one or more of: ", paste0("'", critnm, "'", collapse = ", "), "!"))
  } else {
    misnm <- critnm[-which(critnm %in% names(crit))]
    crit <- c(crit, misnm)
  }
  if(!is.na(crit["sn"]) & (is.na(noise) | !is.numeric(noise))) stop("A numeric 'noise' value must be provided when a S/N criterion is given!")
  if(!is.na(crit["pa"]) & (any(is.na(rtime)) | length(rtime)!=length(sig))) stop("Retention time 'rtime' must be provided when PA criterion is given!")

  #Begin processing
  #Check S/N ratio
  snchk <- if(any(names(crit) %in% "sn")) sig[apices]/noise < as.numeric(crit["sn"]) else rep(NA, length(apices))

  #Check PA (between inflection points)
  pachk <- if(any(names(crit) %in% "pa") && !is.null(pa_vals)) pa_vals < as.numeric(crit["pa"]) else if(any(names(crit) %in% "pa")) sapply(seq_along(apices), function(x) if(!any(is.na(c(linfs[x],rinfs[x])))) integ(cbind.data.frame(x = rtime[linfs[x]:rinfs[x]], y = sig[linfs[x]:rinfs[x]]), slnt = TRUE) < as.numeric(crit["pa"]) else NA) else rep(NA, length(apices))

  #Check peak width (between inflection points)
  wdchk <- if(any(names(crit) %in% "wd")) abs(rinfs-linfs) < as.numeric(crit["wd"]) else rep(NA, length(apices))

  #Check peak height (from 'apices')
  htchk <- if(any(names(crit) %in% "ht")) sig[apices] < as.numeric(crit["ht"]) else rep(NA, length(apices))

  #Compile info on rejected peaks
  chklist <- list(sn = snchk, pa = pachk, wd = wdchk, ht = htchk)

  #Check if there are any undue NAs and remove associated peaks
  chklist <- lapply(chklist, function(x) {
    if(!all(is.na(x)) & any(is.na(x))) x[is.na(x)] <- TRUE
    return(x)
  })

  labs_crit <- c(sn = "S/N ratio", pa = "apex peak area", wd = "inflection point width", ht = "peak height")
  info <- paste0("\nThe following peaks were rejected based on provided criteria and '", logic, "' logic:",
                 paste0(sapply(seq_along(chklist), function(x) {
                   if(all(is.na(chklist[[x]]))) "" #paste0("No peaks based on the ", labs_crit[x], " criterion (", ifelse(is.na(crit[names(chklist)[x]]), "no criterion provided", "all values NA"), ").\n")
                   else if(all(!chklist[[x]])) paste0("\nNo peaks based on the ", labs_crit[x], " criterion of ", crit[names(chklist)[x]], " (all values FALSE).")
                   else if(any(chklist[[x]])) paste0("\n", length(which(chklist[[x]])), " peaks based on ", labs_crit[x], " of ", crit[names(chklist)[x]], if(any(is.na(chklist[[x]]))) paste0(" (", length(which(is.na(chklist[[x]]))), " peaks could not be tested)") else "", ".") else ""
                 }), collapse = ""), collapse = "")
  cat(info)

  #Compile results based on 'AND', 'OR' logic
  chklist <- lapply(chklist, function(x) { x[is.na(x)] <- FALSE
  return(x)})
  #Only the criteria that were given take part: with 'AND' logic, a criterion that is not set must not count as FALSE
  active <- names(chklist)[!is.na(crit[names(chklist)])]
  rejres <- Reduce(ifelse(logic == "OR", '|', '&'), chklist[active])

  return(list(results = rejres, info = info))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculating the noise component of the S/N ratio
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Get noise value from chromatographic signal
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Calculates the noise component of the S/N ratio as in the European Pharmacopoeia and the USP (S/N = 2H/h): the peak-to-peak
#' noise \code{h} of the signal outside the peaks.
#'
#' Every part of the signal outside all peaks (outside every start-end range) of at least \code{min_pts} points is taken around the
#' straight line fitted to it (so that a drift does not count as noise), in pieces of at most 5 times the typical peak width at half
#' height (1.18 times the median inflection point width; from the peak extents when no inflection points are known). The pieces are
#' joined and cut into stretches of that length, and the median peak-to-peak range over these stretches is taken (the current
#' European Pharmacopoeia asks for stretches of at least 5 widths at half height). Joining the pieces lets the short parts between
#' the peaks of a crowded chromatogram count too: the few long parts there often hold a small peak that was not detected, which used
#' to double \code{h}. The same median is taken once more with a margin of one typical width at half height left out next to each
#' peak (the tail of a peak runs on past its end and, in the short parts, raised \code{h} several-fold); \code{h} is the smaller of
#' the two, since peak tails and missed peaks can only raise it. When no part of the signal outside the peaks is 5 widths long, the longest part (at least \code{min_pts}
#' points) gives the stretch length. A signal recorded in steps coarser than its noise (most neighbouring points outside the peaks are
#' equal, and the changes are whole multiples of the smallest one) is flat over most stretches: \code{h} is then one recording step (the smallest change between neighbouring points outside
#' the peaks), the smallest noise such a signal can show (the mean over the stretches, used before, gave an arbitrary value). A
#' stretch length does not depend on the sampling rate in time,
#' so neither does the noise. The value should be computed from the unsmoothed signal (smoothing removes noise).
#'
#' @param sig Signal \code{numeric} vector (unsmoothed).
#' @param starts,ends Indices of the start and end of every peak.
#' @param inf_wd Inflection point widths (in points; \code{NA} where unknown) of the peaks that give the typical peak width
#' (\code{\link{peakfind}} passes those of the tallest quarter of the peaks, so that small noise peaks do not shorten the stretches).
#' @param nwd Stretch length in peak widths at half height. Defaults to 5 (the current European Pharmacopoeia asks for at least 5).
#' @param min_pts Minimum stretch length in points. Defaults to 10.
#'
#' @return A single \code{numeric} noise value \code{h} for \code{sig}, with attributes \code{window} (stretch length in points),
#' \code{nwin} (number of stretches) and \code{stat} (\code{"median"}, or \code{"step"} when most stretches are flat). \code{NA} when the noise cannot be estimated: no stretch of \code{min_pts} points
#' outside the peaks, or a signal without any noise there (e.g. exactly constant).
#'
#' @keywords internal
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{rej_filter}}
noise_calc <- function(sig, starts, ends, inf_wd, nwd = 5, min_pts = 10) {
  if(!isTRUE(is.finite(nwd) && nwd > 0)) nwd <- 5

  #Points outside all peaks
  outp <- !is.na(sig)
  ok <- which(!is.na(starts) & !is.na(ends))
  for(i in ok) outp[starts[i]:ends[i]] <- FALSE

  #Stretch length: 'nwd' times the typical width at half height (1.18 times the inflection point width of a Gaussian peak,
  #or 0.43 times the extent of a peak)
  whalf <- if(any(!is.na(inf_wd))) 1.18*median(inf_wd, na.rm = TRUE) else if(length(ok)) 0.43*median(ends[ok] - starts[ok]) else NA
  runs <- rle(outp)
  run_end <- cumsum(runs$lengths)
  run_start <- run_end - runs$lengths + 1
  usable <- which(runs$values & runs$lengths >= min_pts)
  if(length(usable)==0) return(structure(NA_real_, window = NA_real_, nwin = 0, stat = "median"))
  wlen <- round(nwd*whalf)
  if(!is.finite(wlen) || wlen > max(runs$lengths[usable])) wlen <- max(runs$lengths[usable])
  wlen <- max(wlen, min_pts)

  #Every part of the signal outside the peaks of at least 'min_pts' points, in pieces of at most 'wlen' points, around the straight
  #line fitted to each piece (so that a drift does not count as noise); the pieces are joined and cut into stretches of 'wlen'
  #points, so that the short parts between the peaks of a crowded chromatogram count too (the few long parts there often hold a small
  #peak that was not detected). The same once more with a margin of one width at half height left out next to each peak (the tail of
  #a peak runs on past its end: in the short parts, the tails raised h several-fold); h is the smaller of the two medians, since
  #peak tails or a missed peak can only raise it
  pieces <- function(mg) unlist(lapply(usable, function(k) {
    a0 <- run_start[k] + (if(run_start[k] > 1) mg else 0)
    b0 <- run_end[k] - (if(run_end[k] < length(sig)) mg else 0)
    if(b0 - a0 + 1 < min_pts) return(NULL)
    unlist(lapply(seq(a0, b0, by = wlen), function(s) {
      n <- min(wlen, b0 - s + 1)
      if(n >= min_pts) {
        y <- sig[s:(s + n - 1)]; ix <- seq_len(n) - (n + 1)/2
        y - mean(y) - sum(ix*y)/sum(ix^2)*ix
      }
    }))
  }))
  #Peak-to-peak noise of each stretch; h is the median over all stretches
  hset <- function(res) vapply(seq_len(max(1, floor(length(res)/wlen))), function(j) {
    r <- res[((j - 1)*wlen + 1):min(length(res), j*wlen)]
    max(r) - min(r)
  }, numeric(1))
  hs <- hset(pieces(0))
  res <- if(is.finite(whalf) && round(whalf) > 0) pieces(round(whalf)) else NULL
  if(length(res)) { hm <- hset(res); if(median(hm) < median(hs)) hs <- hm }
  snoise <- median(hs); stat <- "median"
  #A signal recorded in steps coarser than its noise (most neighbouring points outside the peaks are equal, and the changes are whole
  #multiples of the smallest one) is flat over most stretches: h is then one recording step (that smallest change), the smallest
  #noise such a signal can show. A smooth signal without noise (e.g. a drift or a peak tail alone) is not recorded in steps and keeps
  #its median
  dif <- abs(diff(sig[outp]))
  dif <- dif[is.finite(dif)]
  flat <- dif <= 1e-9*max(abs(sig), na.rm = TRUE)
  stp <- dif[!flat]
  quant <- length(stp) && mean(flat) >= 0.5 && stats::median(abs(stp/min(stp) - round(stp/min(stp)))) < 0.1
  if(quant && is.finite(snoise) && snoise < min(stp)) { snoise <- min(stp); stat <- "step" }
  #(a noise below the same tolerance, e.g. of a computed signal without noise, is no noise: NA)
  return(structure(if(is.finite(snoise) && snoise > 1e-9*max(abs(sig), na.rm = TRUE)) snoise else NA_real_, window = wlen, nwin = length(hs), stat = stat))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Detect the inflection points of a peak
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Detect closest inflection point either side of a peak
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Detects a single closest inflection point either side of a peak apex.
#'
#' @param peak_val The \code{numeric} index of a peak apex.
#' @param outlim The limiting index for detection. Inflection points are detected within \code{sort(peak_val:outlim)}.
#' @param sdcrosses,sdcrosses_nc Compliant and (optionally) non-compliant \code{numeric} indices of second derivative upcrosses and downcrosses.
#' @param which_side Which side of the peak to use for inflection point search? One of: \code{"left"} or \code{"right"}.
#'
#' @return A single \code{numeric} inflection point or \code{NA} if such a point is not found.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{det_infs}}
#'
#' @keywords internal
raw_infs <- function(peak_val, outlim = NA, sdcrosses, sdcrosses_nc, which_side) {

  #Preliminary checks
  if(!is.numeric(peak_val) | length(peak_val)!=1) stop("The peak marker 'peak_val' must be a single numeric value!")

  if(!is.na(outlim)) {
    if(!is.numeric(outlim) | length(outlim)!=1) {
      stop("The search limit 'outlim' must be a single numeric value or NA!")
    } else if(outlim < peak_val & which_side=="right") {
      stop("Where provided, 'outlim' must occur later than 'peak_val' if 'which_side'=='right'!")
    } else if(outlim > peak_val & which_side=="left") stop("Where provided, 'outlim' must occur earlier than 'peak_val' if 'which_side'=='left'!")
  }

  chkvec <- c(peak_val, sdcrosses)
  if(any(is.na(chkvec)) | !is.numeric(chkvec)) stop("All input data must be numeric and without NAs!")
  if(!any(c("left","right") %in% which_side)) stop("Argument 'which_side' must be one of: 'left', 'right'!")

  #Detect left (or right) inflection point
  #If a COMPLIANT inflection point isn't found, try the NON-COMPLIANTS
  op <- if(which_side=="left") c("<",">") else c(">","<")
  inf <- if(!any(is.na(outlim))) sdcrosses[get(op[1])(sdcrosses, peak_val) & get(op[2])(sdcrosses, outlim)] else sdcrosses[get(op[1])(sdcrosses, peak_val)]
  if(length(inf)==0) inf <- if(!any(is.na(outlim))) sdcrosses_nc[get(op[1])(sdcrosses_nc, peak_val) & get(op[2])(sdcrosses_nc, outlim)] else sdcrosses_nc[get(op[1])(sdcrosses_nc, peak_val)]
  inf <- if(length(inf)==0) NA else inf[which.min(abs(peak_val-inf))]
  return(inf)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Detect inflection points and check for crosses for a series of SD minima
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Detect closest inflection points for one or more peak apices
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' An extension of \code{\link{raw_infs}} used to detect both left and right inflection points for one or more peaks.
#'
#' @param sig Signal \code{numeric} vector.
#' @param sdmin Indices of second derivative minima along \code{sig}.
#' @param cross,upcross Indices of second derivative downcrosses and upcrosses along \code{sig}.
#' @param cross_nc,upcross_nc \strong{Non-compliant} equivalents to \code{cross} and \code{upcross}.
#'
#' @return A named \code{list} containing \code{left} and \code{right} inflection points for each \code{sdmin}.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{raw_infs}}, \code{\link{markcross_chk}}
#'
#' @keywords internal
det_infs <- function(sig, sdmin, cross, upcross, cross_nc = NA, upcross_nc = NA) {
  linfs <- rinfs <- c()
  for(i in seq_along(sdmin)) {
    llim <- if(i==1) 1 else sdmin[i-1]
    rlim <- if(i==length(sdmin)) length(sig) else sdmin[i+1]
    linfs[i] <- raw_infs(sdmin[i], llim, cross, cross_nc, "left")
    rinfs[i] <- raw_infs(sdmin[i], rlim, upcross, upcross_nc, "right")
    #Check for crosses
    if(i>1 & !any(is.na(c(rinfs[i-1], linfs[i])))) {
      infcross <- markcross_chk(rinfs[i-1], linfs[i], sdmin[i-1], sdmin[i])
      rinfs[i-1] <- infcross[1]
      linfs[i] <- infcross[2]
    }
  }
  #linfs <- linfs[!is.na(linfs)]
  #rinfs <- rinfs[!is.na(rinfs)]
  return(list(left = linfs, right = rinfs))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: For a peak marker (SD minimum), find corresponding signal maximum, first derivative (FD) cross etc.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Detect peak markers corresponding to another single peak marker
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' The function detects a sufficiently similar peak index among \code{compvec} (if any) to a reference value (\code{peak_val}).
#' The similarity is determined by difference in index given in \code{minsim}.
#'
#' @param peak_val A single \code{numeric} index of a peak apex.
#' @param compvec A \code{numeric} vector of indices to compare \code{peak_val} to.
#' @param minsim The difference in indices between \code{peak_val} and \code{compvec} to test for. Defaults to \code{3}.
#'
#' @return A single \code{numeric} value of a \code{compvec} index matching \code{peak_val}, or \code{NA} if no match is found.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
corresp <- function(peak_val, compvec, minsim = 3) {

  #Preliminary checks
  if(!is.atomic(peak_val) | !is.numeric(peak_val)) stop("The peak marker 'peak_val' must be a numeric vector!")
  if(!is.numeric(minsim) | length(minsim)!=1) stop("The proximity threshold 'minsim' must be a single numeric value!")
  if(any(is.na(compvec)) | !is.numeric(compvec)) stop("All input data must be numeric and without NAs!")

  #Remove NAs
  if(any(is.na(peak_val))) peak_val <- peak_val[!is.na(peak_val)]

  #Processing
  finres <- sapply(peak_val, function(x) {
    diffres <- abs(x-compvec)
    minres <- unique(min(diffres, na.rm = TRUE))
    corres <- which(diffres == minres & diffres <= minsim)
    finres <- if(length(corres)>=1) round(mean(compvec[corres], na.rm = TRUE),0) else NA
  })
  return(finres)
}

#INTERNAL: the signal maximum (top) of each peak marker (second derivative minimum, 'sdmin'), or NA where the peak has no top of its
#own (a shoulder or round peak): the tallest of the signal maxima that lie between the peak's inflection points (where one is missing,
#within 'minsim' points on that side, as do all within 'minsim' points) and are not nearer to another peak marker. A fixed distance of
#a few points missed the tops of wide, tailing, fronting or flat-topped peaks, whose second derivative minimum lies further from
#their top: such peaks used to get no type, or no boundaries, and were dropped.
.own_max <- function(sdmin, sigmax, linfs, rinfs, sig, minsim = 3) {
  res <- rep(NA_real_, length(sdmin))
  sigmax <- sigmax[!is.na(sigmax)]
  if(length(sdmin) == 0 || length(sigmax) == 0) return(res)
  near <- vapply(sigmax, function(m) which.min(abs(sdmin - m)), integer(1))
  for(k in seq_along(sdmin)) {
    lo <- sdmin[k] - max(minsim, sdmin[k] - linfs[k], na.rm = TRUE)
    hi <- sdmin[k] + max(minsim, rinfs[k] - sdmin[k], na.rm = TRUE)
    cand <- sigmax[near == k & sigmax >= lo & sigmax <= hi]
    if(length(cand)) res[k] <- cand[which.max(sig[cand])]
  }
  res
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Check whether peak markers cross when they are not supposed to (e.g. inflection points, upslope points)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Check whether peak markers cross (when they are not supposed to)
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' The function checks whether peak markers cross each other when they are not supposed to. For example, if an inflection point \code{this_mark}
#' is farther away from its corresponding peak apex \code{this_lim} and closer to the adjacent peak \code{next_lim}, there is incorrect crossing
#' and inflection point detection should be revised (or removed).
#'
#' @param this_mark An \code{numeric} peak marker index to check against \code{next_mark} for crossing.
#' @param next_mark A \code{numeric} peak marker index to compare to \code{this_mark}.
#' @param this_lim The peak apex or another peak marker corresponding to \code{this_mark}. Thus, \code{this_mark} should be closer to \code{this_lim}
#' than \code{next_lim}.
#' @param next_lim Similarly to \code{this_lim}, represents a peak marker corresponding to \code{next_mark}.
#'
#' @return A \code{numeric} vector of \code{c(this_mark, next_mark)} where wrong markers (if any) are replaced with \code{NA}.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}, \code{\link{det_infs}}
#'
#' @keywords internal
markcross_chk <- function(this_mark, next_mark, this_lim, next_lim) {

  chklst <- list(this_mark, next_mark, this_lim, next_lim)
  if(any(lengths(chklst)!=1) | any(sapply(chklst, function(x) !is.na(x) & !is.numeric(x)))) stop("All input data must be single numeric values!")

  if(!is.na(this_mark) & !is.na(next_mark) & next_mark < this_mark) {
    #Determine which marker to delete
    #Check which marker is closer to the other peak rather than to its "proper" (assumed) peak
    closechk <- c(abs(this_mark-this_lim) > abs(this_mark-next_lim),
                  abs(next_mark-next_lim) > abs(next_mark-this_lim))
    if(closechk[1] & !closechk[2]) this_mark <- NA else if((!closechk[1] & closechk[2]) | all(closechk)) next_mark <- NA
  }
  return(c(this_mark, next_mark))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Classify peak type based on boundary classification and peak markers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Classify peak apices based on various peak markers and boundary types
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Classifies peak apices into one of four categories (see \strong{Arguments} and \strong{Value}).
#'
#' @param bnds A \strong{named} \code{numeric} vector of \strong{all} peak boundary indices. Possible types are: \code{"B"} (baseline-resolved),
#' \code{"F"} (fused), \code{"S"} (shoulder), or \code{"R"} (round).
#' @param infs A \code{numeric} vector of inflection point indices.
#' @param sdmin Indices of second derivative minima (\code{numeric}).
#' @param sigmax Indices of signal maxima (\code{numeric}).
#' @param fdcross Indices of \strong{compliant} first derivative downcrosses (\code{numeric}).
#' @param fdcross_nc \strong{Non-compliant} equivalent of \code{fdcross}.
#' @param own_max (\strong{Optional}) the signal maximum of each peak (a \code{numeric} vector as long as \code{sdmin}), \code{NA} for
#' a peak without a top of its own. When \code{NULL} (default), a signal maximum within 3 points of \code{sdmin} counts.
#'
#' @details Every peak gets a type: \code{"B"} when the nearest boundaries on both sides are baseline boundaries, otherwise \code{"F"}
#' when it has a top of its own, \code{"S"} when it has none but is flanked by inflection points, and \code{"R"} otherwise.
#'
#' @return A \code{character} vector of peak apex types including any of: \code{"B"}, \code{"F"}, \code{"S"}, and/or \code{"R"}.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
ptype_class <- function(bnds, infs, sdmin, sigmax, fdcross, fdcross_nc, own_max = NULL) {
  #Preliminary checks
  master_list <- list(bnds, infs, sdmin, sigmax, fdcross, fdcross_nc)
  if(!all(sapply(master_list, is.atomic))) stop("All input arguments must be atomic vectors!")
  if(!all(unlist(sapply(master_list, function(x) is.numeric(x)|is.na(x))))) stop("Input arguments must either be numeric or NA!")
  if(!all(names(bnds) %in% c("B", "F", "S", "R"))) stop("Peak boundaries must all be named with one of: 'B', 'F', 'S', or 'R'!")

  bnds <- sort(bnds[!is.na(bnds)|!duplicated(bnds)])
  names(infs) <- rep("I", length(infs))

  #Check for corresponding sigmax and/or fdcross(_nc)
  #First, detect and omit peaks which are likely shoulders or round peaks (SD minima do not have a corresponding sigmax or fdcross)
  #Mark peaks where a corresponding (own) signal maximum IS present
  fmax_chk <- !is.na(if(is.null(own_max)) corresp(sdmin, sigmax, minsim = 3) else own_max)

  #Is the closest boundary on both sides "B"?
  base_chk <- sapply(sdmin, function(x) {
    lbchk <- which(bnds < x)
    rbchk <- which(bnds > x)
    if(any(lengths(list(lbchk,rbchk))==0)) FALSE else {
      all(names(c(sort(bnds[lbchk], decreasing = TRUE)[1],
                  sort(bnds[rbchk], decreasing = FALSE)[1]))=="B")
    }
  })

  #Determine whether the closest point on both sides is an inflection point
  all_marks <- sort(c(bnds, infs))
  inf_chk <- sapply(seq_along(sdmin), function(x) if(base_chk[x]) TRUE else {
    linfchk <- which(all_marks < sdmin[x])
    rinfchk <- which(all_marks > sdmin[x])
    if(any(lengths(list(linfchk, rinfchk))==0)) FALSE else {
      all(names(c(sort(all_marks[linfchk], decreasing = TRUE)[1],
                  sort(all_marks[rinfchk], decreasing = FALSE)[1]))=="I")}
  })

  #Finally assign classes to peaks. Every peak gets a type: a peak without one (formerly NA: a peak between two baseline boundaries
  #without a signal maximum found near its marker, or a peak with its own top but a boundary as nearest marker on one side) was
  #dropped from the results, even the tallest peak of a chromatogram
  type_peak <- ifelse(base_chk, "B", ifelse(fmax_chk, "F", ifelse(inf_chk, "S", "R")))
  return(as.character(type_peak))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Group peaks based on whether they are baseline-resolved or not
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Divide peaks into baseline-resolved groups
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Assigns each pair of left and right peak boundaries a group number such that peaks are divided into baseline-resolved groups.
#'
#' @param lbt A \code{character} vector of \strong{left} peak boundary types. Possible values are: \code{"B"} (baseline-resolved), \code{"F"} (fused),
#' \code{"S"} (shoulder), or \code{"R"} (round).
#' @param rbt A \code{character} vector of \strong{right} peak boundary types. Must be of equal length to \code{lbt}.
#' @param reclass A \code{data.frame} An \strong{optional} \code{data.frame} containing three columns with types of peak apices (\code{"ptype"}),
#' as well as those of left (\code{"lb_type"}) and right (\code{"rb_type"}) boundaries. \strong{When provided}, the peak types are re-classified
#' and peak boundary types replaced based on \code{lbt} and \code{rbt}. Defaults to \code{NA}.
#'
#' @return A \code{list} of length 2 containing:
#' \describe{
#'  \item{group}{A \code{numeric} vector of group numbers equal in length to \code{lbt} and \code{rbt}.}
#'  \item{pclass}{The re-classified peak types (only if \code{reclass} is provided, otherwise \code{NA}).}
#' }
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
grp_pks <- function(lbt, rbt, reclass = NA) {
  class_cond <- if(all(is.na(reclass))|!is.data.frame(reclass)) FALSE else TRUE
  if(class_cond & (!all(unlist(reclass) %in% c("B","F","S","R", NA))|!all(colnames(reclass) %in% c("ptype", "lb_type", "rb_type")))) stop("When peak re-classification is required, a data.frame containing peak apex and boundary classes from 'ptype_class' must be provided!")
  if(length(lbt)!=length(rbt)|!all(is.numeric(c(lbt,rbt)))) stop("Both left and round boundaries 'lbt' and 'rbt' must be numeric vectors of equal length!")
  #The left boundary of the first peak and the right boundary of the last peak are not shared with any other peak: they are
  #baseline ("B") boundaries, and a peak whose boundaries are both "B" is of type "B" (e.g. a fused or shoulder peak whose
  #neighbour was removed by the filters is then a baseline-resolved peak, so that its symmetry can be calculated)
  if(class_cond && nrow(reclass)==length(lbt) && length(lbt)>0) {
    reclass[1,"lb_type"] <- "B"
    reclass[nrow(reclass),"rb_type"] <- "B"
    for(k in unique(c(1, nrow(reclass)))) if(all(reclass[k,c("lb_type", "rb_type")] %in% "B")) reclass[k,"ptype"] <- "B"
  }
  if(length(lbt)==1) return(list(group = 1, pclass = reclass)) else { #return() takes one value: a single peak used to fail here
    grp_vec <- cur_grp <- 1
    for(i in seq(length(rbt)-1)) {
      if(rbt[i]!=lbt[i+1]) {
        cur_grp <- cur_grp+1
        #Optionally re-classify peak apices and boundaries
        if(class_cond) {
          reclass[i,"rb_type"] <- reclass[i+1,"lb_type"] <- "B"
          if(all(reclass[i,c("lb_type", "rb_type")] %in% "B")) reclass[i,"ptype"] <- "B"
          if(i==length(rbt)-1 & all(reclass[i+1,c("lb_type", "rb_type")] %in% "B")) reclass[i+1, "ptype"] <- "B"
        }
      } else if(class_cond) {
        #A boundary shared by two neighbouring peaks is never a baseline boundary: the signal does not return to the
        #baseline there (e.g. a peak whose ApexTrack end is the start of a shoulder or round peak found later)
        if(isTRUE(reclass[i,"rb_type"] == "B")) reclass[i,"rb_type"] <- "F"
        if(isTRUE(reclass[i+1,"lb_type"] == "B")) reclass[i+1,"lb_type"] <- "F"
      }
      grp_vec <- append(grp_vec, ifelse(i==length(rbt)-1, rep(cur_grp,2), cur_grp))
    }
    #A peak with a fused boundary is not baseline-resolved
    if(class_cond) {
      demote <- which(reclass[,"ptype"] %in% "B" & !(reclass[,"lb_type"] %in% "B" & reclass[,"rb_type"] %in% "B"))
      if(length(demote)) reclass[demote,"ptype"] <- "F"
    }
    return(list(group = grp_vec, pclass = reclass))
  }
}

#INTERNAL: the baseline of a peak (start 's', end 'e', apex 'a') as a function of the data index: the straight line between
#its start and end, or, when the apex does not rise above that line (e.g. a shoulder on the flank of a larger peak), the
#level of the lower of the two boundaries. Heights and areas measured from it do not depend on a signal offset.
.pk_base <- function(sig, s, e, a) {
  if(anyNA(c(s, e, a)) || e <= s || anyNA(sig[c(s, e, a)])) return(function(x) rep(0, length(x)))
  line <- function(x) sig[s] + (sig[e] - sig[s])*(x - s)/(e - s)
  if(sig[a] > line(a)) line else { b <- min(sig[s], sig[e]); function(x) rep(b, length(x)) }
}

#INTERNAL: the baseline of a group of fused peaks (start 's', end 'e') as a function of the data index, from which the height,
#S/N ratio and area of its shoulder and round peaks are measured: the straight line from the group's start to its end, drawn
#under the signal. Where the signal dips below that line (e.g. on a drifting signal that was not baseline-corrected), the
#baseline runs through those lowest points instead (the lower convex hull of the signal, like a string stretched under it),
#so it never lies above the signal and heights and areas measured from it are not negative.
.grp_base <- function(sig, s, e) {
  none <- function(x) rep(NA_real_, length(x))
  if(anyNA(c(s, e)) || e <= s) return(none)
  y <- sig[s:e]
  pts <- which(is.finite(y))
  if(length(pts) < 2) return(none)
  h <- integer(length(pts)); k <- 0L
  for(j in pts) {
    while(k >= 2L && (h[k] - h[k-1L])*(y[j] - y[h[k-1L]]) - (y[h[k]] - y[h[k-1L]])*(j - h[k-1L]) <= 0) k <- k - 1L
    k <- k + 1L; h[k] <- j
  }
  h <- h[seq_len(k)]
  function(x) approx(h + s - 1, y[h], xout = x, rule = 2)$y
}

#INTERNAL: real shoulder evidence. A shoulder or round peak (a second derivative minimum 'sdmin' without a boundary between it and
#its neighbour) is only split off that neighbour when the signal between the two minima shows a dent: it sinks below the straight
#line between them by at least 'frac' (1%) of the height of their peak group (between the baseline-resolved or fused boundaries
#boundaries 'bnds' around them). Smaller wiggles of the derivatives, e.g. on the front of a large fronting (overloaded) peak, used to split such
#a peak into many 'shoulder' peaks. Returns the marker to drop (of the pair with the smallest dent below 'frac': the one without a top
#of its own ('own', see .own_max), else the one with the weaker second derivative minimum) followed by the one it is merged into,
#or integer(0) when there is none.
.weak_shld <- function(bnds, sdmin, sder, sig, own, frac = 0.01) {
  n <- length(sdmin)
  if(n < 2) return(integer(0))
  bnds <- sort(unique(bnds[!is.na(bnds)]))
  best <- NA_integer_; best_r <- Inf
  for(i in seq_len(n - 1)) {
    a1 <- sdmin[i]; a2 <- sdmin[i+1]
    if(a2 - a1 < 2 || any(bnds > a1 & bnds < a2) || (!is.na(own[i]) && !is.na(own[i+1]))) next
    lo <- bnds[bnds < a1]; lo <- if(length(lo)) lo[length(lo)] else 1
    hi <- bnds[bnds > a2]; hi <- if(length(hi)) hi[1] else length(sig)
    hg <- suppressWarnings(max(sig[lo:hi], na.rm = TRUE) - min(sig[c(lo, hi)], na.rm = TRUE))
    k <- a1:a2
    dent <- suppressWarnings(max(sig[a1] + (sig[a2] - sig[a1])*(k - a1)/(a2 - a1) - sig[k], na.rm = TRUE))
    if(!is.finite(hg) || hg <= 0 || !is.finite(dent)) next
    if(dent/hg < frac && dent/hg < best_r) { best <- i; best_r <- dent/hg }
  }
  if(is.na(best)) return(integer(0))
  i <- best
  d <- if(is.na(own[i]) != is.na(own[i+1])) { if(is.na(own[i])) i else i + 1 } else if(isTRUE(sder[sdmin[i]] > sder[sdmin[i+1]])) i else i + 1
  c(d, if(d == i) i + 1 else i)
}

#INTERNAL: neighbouring peaks (tops 'apex') that share a boundary are baseline-resolved when the signal between them comes back to
#the baseline of their group (.grp_base): the lowest point between their tops lies within 'frac' (5%) of the lower of the two peak
#heights, within 'nsd' noise standard deviations of the unsmoothed 'noise_sig', or within its peak-to-peak noise 'h' (see noise_calc:
#on GC data the noise is mostly slower than the sampling, so that the point-to-point differences underestimate it many times),
#above that baseline. The first peak then ends where its signal first comes back to that level (past its right inflection
#point, 'rinf', and on while the signal still falls), and the next one starts where the signal last leaves it (before its left
#inflection point, 'linf'); when they meet, at the lowest point (the next one starts one point later).
#Returns the new starts and ends, and which pairs (first peak of the pair) were separated.
.base_sep <- function(sig, apex, bds_l, bds_r, noise_sig = sig, frac = 0.05, nsd = 3, h = NA_real_, linf = NULL, rinf = NULL) {
  n <- length(apex)
  res <- list(bds_l = bds_l, bds_r = bds_r, sep = rep(FALSE, n))
  if(n < 2) return(res)
  shared <- !is.na(bds_r[-n]) & !is.na(bds_l[-1]) & bds_r[-n] == bds_l[-1]
  if(!any(shared)) return(res)
  #(the median absolute deviation of the point-to-point differences: robust to the slopes of the peaks, which on most
  #chromatograms cover fewer than half of the points; ApexTrack boundaries mostly leave no points outside the peaks)
  nz <- suppressWarnings(max(nsd*stats::mad(diff(noise_sig), na.rm = TRUE)/sqrt(2), as.numeric(h), na.rm = TRUE))
  if(!is.finite(nz)) nz <- 0
  chain <- cumsum(c(TRUE, !shared)) #peaks joined by shared boundaries
  for(g in unique(chain[c(shared, FALSE)])) {
    k <- which(chain == g)
    gs <- bds_l[k[1]]; ge <- bds_r[k[length(k)]]
    if(anyNA(c(gs, ge)) || ge <= gs) next
    base <- .grp_base(sig, gs, ge)
    ht <- sig[apex[k]] - base(apex[k])
    for(j in seq_len(length(k) - 1)) {
      a1 <- apex[k[j]]; a2 <- apex[k[j+1]]
      if(anyNA(c(a1, a2, ht[j], ht[j+1])) || a2 - a1 < 3) next
      m <- a1 + which.min(sig[a1:a2]) - 1
      if(length(m) == 0 || m <= a1 || m + 1 >= a2) next
      v <- sig[m] - base(m)
      thr <- max(frac*min(ht[j], ht[j+1]), nz)
      if(is.na(v) || v > thr) next
      #The first peak ends where its signal first comes back to the baseline (and stops falling), the next one starts where the
      #signal last leaves it: a long stretch of baseline between them belongs to neither peak (at its lowest point, a noise dip
      #far from both peaks would set their baselines and inflate their areas)
      #(never inside the inflection points of the peaks, which would lose them)
      e1 <- m; s2 <- m + 1
      lo <- if(length(rinf) && isTRUE(rinf[k[j]] > a1 && rinf[k[j]] < m)) rinf[k[j]] + 1 else a1 + 1
      hi <- if(length(linf) && isTRUE(linf[k[j+1]] > m && linf[k[j+1]] < a2)) linf[k[j+1]] - 1 else a2 - 1
      w <- if(ht[j] > thr) which(sig[lo:m] - base(lo:m) <= thr) else integer(0)
      if(length(w)) { e1 <- lo + w[1] - 1; while(e1 < m && isTRUE(sig[e1+1] < sig[e1])) e1 <- e1 + 1 }
      w <- if(ht[j+1] > thr) which(sig[m:hi] - base(m:hi) <= thr) else integer(0)
      if(length(w)) { s2 <- m + w[length(w)] - 1; while(s2 > m && isTRUE(sig[s2-1] < sig[s2])) s2 <- s2 - 1 }
      if(s2 <= e1) s2 <- e1 + 1
      res$bds_r[k[j]] <- e1; res$bds_l[k[j+1]] <- s2; res$sep[k[j]] <- TRUE
    }
  }
  res
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Refine inflection points to see if alternatives closer to the Gaussian theoretical value are available
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Refine inflection points of peaks
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Refines inflection points of peaks to be as close as possible to their Gaussian theoretical values: of the candidate
#' points, the one closest to 60.6% of the peak height is chosen, with heights measured above the peak's own baseline
#' (the straight line between its start and end, or the level of its lower boundary when the apex does not rise above that line).
#'
#' @param sig Signal data (\code{numeric}).
#' @param sdmin Indices of second derivative minima (\code{numeric}).
#' @param apex Indices of peak maxima (\code{numeric}).
#' @param linfmrk,rinfmrk Indices of \strong{all} second derivative downcrosses (\code{numeric}, \code{linfmrk}) and upcrosses (\code{numeric}, \code{rinfmrk}) marking inflection points.
#' @param orig_l,orig_r Indices of \strong{current} left and right inflection points. Must each be equal in length to that of \code{apex}.
#' @param bds_l,bds_r Indices of peak start (\code{bds_l}) and end (\code{bds_r}) boundaries.
#'
#' @return A \code{list} with refined \code{$left} and \code{$right} inflection points.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
#'
#' @importFrom stats na.omit
inf_refine <- function(sig, sdmin, apex, linfmrk, rinfmrk, orig_l, orig_r, bds_l, bds_r) {

  if(any(sapply(list(sig, sdmin, apex, linfmrk, rinfmrk, orig_l, orig_r), function(x) !is.numeric(x)|!is.atomic(x)))) stop("All input arguments must be atomic numeric vectors!")

  res_l <- res_r <- ind_l <- ind_r <- c()
  for(i in seq_along(sdmin)) {
    linf_test <- na.omit(linfmrk[linfmrk > bds_l[i] & linfmrk < sdmin[i]])
    rinf_test <- na.omit(rinfmrk[rinfmrk > sdmin[i] & rinfmrk < bds_r[i]])
    #Heights are measured above the peak's own baseline (see .pk_base), so that a signal
    #offset does not change the choice (with the absolute signal, 0.606 x apex lay below the whole peak on an offset baseline)
    s <- bds_l[i]; e <- bds_r[i]
    bl <- .pk_base(sig, s, e, apex[i])
    if(length(linf_test)>0 & !all(is.na(linf_test))) {
      res_l <- append(res_l, linf_test[which.min(abs(sig[linf_test]-bl(linf_test)-(sig[apex[i]]-bl(apex[i]))*0.606))])
      ind_l <- append(ind_l, i)
    }
    if(length(rinf_test)>0 & !all(is.na(rinf_test))) {
      res_r <- append(res_r, rinf_test[which.min(abs(sig[rinf_test]-bl(rinf_test)-(sig[apex[i]]-bl(apex[i]))*0.606))])
      ind_r <- append(ind_r, i)
    }
  }
  if(length(res_l)>0) orig_l[ind_l] <- res_l
  res_l <- orig_l
  if(length(res_r)>0) orig_r[ind_r] <- res_r
  res_r <- orig_r
  return(list(left = res_l, right = res_r))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Attempt to find upslope points provided left/right inflection points and peak boundaries
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Find upslope points for one or more peaks
#'
#' @description \strong{This function is not exported}. Part of the \code{\link{chrom_detect}} workflow, not intended for standalone use.
#'
#' Finds upslope points characterised by second derivative maxima, provided peak apices, inflection points, and start/end indices (boundaries).
#'
#' @param lbds,rbds Indices of peak start (\code{lbds}) and end (\code{rbds}) boundaries.
#' @param linfs,rinfs Indices of left and right inflection points. Must each be equal in length to that of \code{sdmin}.
#' @param sdmin Indices of second derivative minima (\code{numeric}).
#' @param upsmrk Indices of second derivative maxima (\code{numeric}) characteristic of upslope points.
#' @param sder Second derivative data of the signal (\code{numeric}).
#'
#' @return A \code{list} with \code{$left} and \code{$right} upslope points.
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{peakfind}}
#'
#' @keywords internal
#'
#' @importFrom stats na.omit
find_ups <- function(lbds, rbds, linfs, rinfs, sdmin, upsmrk, sder) {
  #Preliminary checks
  if(any(sapply(list(lbds, rbds, linfs, rinfs, sdmin, upsmrk), function(x) !is.numeric(x)|!is.atomic(x)))) stop("All input arguments must be atomic numeric vectors!")

  #Only if inflection point is present
  ups <- sapply(seq_along(sdmin), function(x) {
    res_l <- na.omit(upsmrk[upsmrk < linfs[x] & upsmrk > lbds[x]])
    res_r <- na.omit(upsmrk[upsmrk > rinfs[x] & upsmrk < rbds[x]])
    #(no second derivative near the ends of the data: a peak that starts or ends there has no upslope point there)
    res_l <- res_l[!is.na(sder[res_l])]; res_r <- res_r[!is.na(sder[res_r])]
    res_l <- if(length(res_l)>0) res_l[which.max(sder[res_l])] else NA #res_l[which.min(abs(sig[res_l]-(sig[true_pind[x]]*0.130)))]
    res_r <- if(length(res_r)>0) res_r[which.max(sder[res_r])] else NA #res_r[which.min(abs(sig[res_r]-(sig[true_pind[x]]*0.130)))]
    return(c(res_l, res_r))
  })
  ups <- setNames(split(ups, row(ups)), c("left","right"))
  return(ups)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#HELPER: Noise of each peak from a blank injection
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Noise h of each peak from a blank injection
#'
#' @description The noise \code{h} of the signal-to-noise ratio as the harmonized chromatography chapters define it (USP <621>,
#' Ph. Eur. 2.2.46, JP 2.00): the range (peak-to-peak) of the background noise in a chromatogram of a blank injection, over a window of
#' at least 5 times the peak width at half height, centred where the peak elutes. Used by \code{\link{peakfind}} when
#' \code{\link{chrom_detect}} is given a \code{blank}.
#'
#' @param blank A \code{data.frame} whose first two columns are the time and the signal of the blank injection (in the time unit of
#' the sample, usually minutes).
#' @param apex The retention times of the peaks.
#' @param whalf The widths at half height of the peaks (in time units).
#' @param nwd The window length in widths at half height. Defaults to 5.
#' @param min_pts The fewest points of the blank a window must hold. Defaults to 10.
#'
#' @return A \code{numeric} vector of \code{h}, one per peak: the range of the blank signal over the window. \code{NA} for a peak
#' whose window holds fewer than \code{min_pts} points of the blank (e.g. it lies outside the time range of the blank) or whose width
#' is unknown, or when the blank is flat there.
#'
#' @keywords internal
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{noise_calc}}
blank_noise <- function(blank, apex, whalf, nwd = 5, min_pts = 10) {
  bt <- suppressWarnings(as.numeric(blank[[1]]))
  bs <- suppressWarnings(as.numeric(blank[[2]]))
  ok <- is.finite(bt) & is.finite(bs)
  bt <- bt[ok]; bs <- bs[ok]
  vapply(seq_along(apex), function(i) {
    if(!isTRUE(is.finite(apex[i]) && is.finite(whalf[i]) && whalf[i] > 0)) return(NA_real_)
    w <- which(bt >= apex[i] - nwd*whalf[i]/2 & bt <= apex[i] + nwd*whalf[i]/2)
    if(length(w) < min_pts) return(NA_real_)
    r <- max(bs[w]) - min(bs[w])
    if(r > 0) r else NA_real_
  }, numeric(1))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: Height, area and S/N measurement of detected peaks (peakfind; reused by the peak editor)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the heights and inflection-point areas of peaks, measured from the baseline of each peak's group (cluster) of fused
#peaks, whatever the peak type, as Empower and the pharmacopoeias do (the height of a fused peak reaches down to the baseline under
#its cluster, not to its valley; a baseline-resolved peak is a group of its own), not from zero signal, so that a signal offset does
#not inflate them. That baseline is the straight line from the group's start to its end drawn under the (smoothed) signal 'sig'
#(.grp_base). The height is the unsmoothed signal 'ht_sig' (after baseline correction) at the top 'apex' minus that baseline
#(smoothing lowers the tops of narrow peaks), and the area between the inflection points 'il' and 'ir' is measured on the same
#signal over the retention times 'rtime' (trapezoidal rule, integ). 'grp' is the group of each peak (a peak whose group is NA is
#a group of its own), 'bl' and 'br' its start and end (data indices). A peak without a start, an end or a top, or whose end is not
#after its start, gets NA for both; a peak without both inflection points gets an NA area. The group baseline is built once per
#group. peakfind() measures every candidate with it before the filters and the final peaks again once their boundaries are final;
#the peak editor (lcqc_peak_edit) measures the peaks of the groups it changed with it, so that an edited peak is measured exactly as
#the detection measures it.
#With 'final = TRUE' (the final peaks of peakfind and the peak editor), a height or area that is not above the baseline it is
#measured from is set to NA (a measurement artefact, not a property of the peak), and 'n_free' counts them: c(ht = the heights
#that are NA or not above 0, pa = the areas not above 0), for the 'information'. Returns list(ht, pa) (plus n_free when final).
#The final values of a detection result (pk_ht, top_pa) are those of 'final = TRUE': a caller that measures peaks for a result
#(the peak editor) must pass it, or a rare height or area not above the baseline stays in instead of becoming NA.
.pk_meas <- function(sig, ht_sig, rtime, grp, bl, br, il, ir, apex, final = FALSE) {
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
  pkm <- list(ht = ht, pa = pa)
  if(!final) return(pkm)
  n_free <- c(ht = sum(is.na(pkm[["ht"]]) | pkm[["ht"]] <= 0), pa = sum(!is.na(pkm[["pa"]]) & pkm[["pa"]] <= 0))
  pkm <- lapply(pkm, function(v) replace(v, !is.na(v) & v <= 0, NA_real_))
  c(pkm, list(n_free = n_free))
}

#INTERNAL: the width at half height of peaks in time units, for the noise window of the S/N ratio with a blank injection
#(blank_noise): 1.18 times the inflection point width (exact for a Gaussian peak; inflection points 'il', 'ir' as data indices
#into 'rtime'), or, where that is missing or not positive, 0.43 times the extent of the peak from its start 'bl' to its end 'br'.
.pk_whalf <- function(rtime, il, ir, bl, br) {
  w <- 1.18*abs(rtime[ir] - rtime[il])
  fb <- 0.43*abs(rtime[br] - rtime[bl])
  ifelse(is.finite(w) & w > 0, w, fb)
}

#INTERNAL: the noise h of the S/N ratio (S/N = 2H/h, European Pharmacopoeia, USP) of each peak. Without a blank injection it is
#the noise 'h' of the chromatogram itself (one number for every peak: noise_calc, the peak-to-peak noise of the unsmoothed signal
#outside the peaks), as a plain number. With a blank ('blank', a data.frame of time and signal), it is the peak-to-peak range of
#the blank over 'sn_win' widths at half height (.pk_whalf) centred on each peak's top 'apex' (the harmonized USP/EP/JP
#definition; blank_noise): one h per peak, NA where the blank does not cover the window. 'il', 'ir', 'bl' and 'br' are the
#inflection points, starts and ends of the peaks (data indices into 'rtime').
#The blank must be prepared as chrom_detect() prepares it (.blank_prep: time and signal as its first two columns, finite rows only):
#blank_noise() reads its first column as time and its second as signal, so a blank with other columns first would give other values.
.pk_sn_h <- function(rtime, apex, il, ir, bl, br, h, blank = NULL, sn_win = 5) {
  if(is.data.frame(blank)) blank_noise(blank, rtime[apex], .pk_whalf(rtime, il, ir, bl, br), nwd = sn_win) else as.numeric(h)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: Target number of peaks ('npeaks' of chrom_detect and peakfind)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#INTERNAL: the size of each candidate peak measured on its own, for ranking (Target Peaks mode). For each candidate with a start
# 'starts' and an end 'ends' (data indices), on the (smoothed) signal 'sig': the area ('own_pa', trapezoidal rule over 'rtime') and the
#largest height ('own_prom', the local prominence) of the signal above the straight line between its own start and end (the same line
#as the 'own_ht' of peakfind; parts of the signal below that line count as zero), the number of points ('npts') from start to end, and
#the S/N ratio of 'own_prom' (2H/h with the noise 'snoise', as the pharmacopoeias; NA when the noise is NA). A candidate without a start
#or an end, or whose end is not after its start, gets NA for all of them. Unlike the group-based height and area (.pk_meas), a bump on
#the flank of a large peak does not inherit that peak's tail: a trailing tail beyond its inflection point is convex, lies under its own
#chord and scores about 0 (a front shoulder whose boundary lies above its parent's inflection point keeps a little of the parent's
#concave flank above its chord, so its area is somewhat too large). Returns a data.frame with one row per candidate.
.tp_measure <- function(sig, rtime, starts, ends, snoise = NA) {
  n <- length(starts)
  own_pa <- own_prom <- npts <- rep(NA_real_, n)
  for(x in seq_len(n)) {
    s <- starts[x]; e <- ends[x]
    if(is.na(s) || is.na(e) || e <= s) next
    idx <- s:e
    chord <- sig[s] + (sig[e] - sig[s])*(idx - s)/(e - s)
    exc <- pmax(sig[idx] - chord, 0)
    tt <- rtime[idx]
    own_pa[x] <- sum(diff(tt)*(exc[-1] + exc[-length(exc)])/2, na.rm = TRUE)
    own_prom[x] <- suppressWarnings(max(exc, na.rm = TRUE))
    if(!is.finite(own_prom[x])) own_pa[x] <- own_prom[x] <- NA_real_
    npts[x] <- e - s + 1
  }
  h <- suppressWarnings(as.numeric(snoise))
  own_sn <- if(length(h) == 1 && is.finite(h) && h > 0) 2*own_prom/h else rep(NA_real_, n)
  data.frame(own_pa = own_pa, own_prom = own_prom, npts = npts, own_sn = own_sn)
}

#INTERNAL: the ranking area of fused candidates of similar size (Target Peaks mode). The own chord of a fused candidate runs up to the
#valley next to it, so for two fused compounds of similar size (a critical pair) it cuts off a large part of each (30-45 % at a
#resolution of about 1), and a smaller isolated impurity could outrank one of them. Neighbouring fused candidates ('ptype' "F"; one
#ends where the other starts) are linked when their own heights ('own_prom') differ by less than a factor of 2 and the valley between
#them is clear: above the straight line from the start of the first to the end of the second, the valley lies at most 0.7 times as
#high as the lower of their tops (two halves of one compound split at a shallow dip on its noisy top are not linked: each would get
#about half of the compound's area and could take a place of a smaller compound). A run of linked candidates
#is measured above the straight line from the start of its first to the end of its last candidate (the baseline under the run),
#divided at the valleys between them (drop lines): for each candidate in such a run, the area of the signal above that line between
#its own start and end (parts below the line count as zero). A small fused bump on the flank or tail of a much larger peak is not
#linked to it (it would otherwise inherit the larger peak's tail; see .tp_skim_area for such a peak). A run whose start or end is not shared with
#another candidate (a baseline boundary) but lies at the bottom of a dip (the median signal over the run's width outside it is higher
#by more than 0.2 times the largest own height in the run; .tp_dip), as next to a solvent front, is not measured so: that line would lie
#below the baseline. Returns one value per candidate: that area, NA for a candidate in no such run. (The caller ranks a fused candidate
#by the largest of its own area, this area and its skim area from .tp_skim_area.)
.tp_fused_area <- function(sig, rtime, starts, ends, ptype, own_prom) {
  n <- length(starts)
  out <- rep(NA_real_, n)
  ok <- ptype %in% "F" & !is.na(starts) & !is.na(ends) & ends > starts & is.finite(own_prom) & own_prom > 0
  idx <- which(ok)
  if(length(idx) < 2) return(out)
  #(the fused candidate that starts where each one ends)
  nxt <- vapply(idx, function(x) { y <- idx[starts[idx] == ends[x] & idx != x]; if(length(y) == 1) y else NA_integer_ }, integer(1))
  a <- own_prom[idx]; b <- own_prom[ifelse(is.na(nxt), idx, nxt)]
  link <- !is.na(nxt) & pmin(a, b)/pmax(a, b) >= 0.5
  for(k in which(link)) {
    s <- starts[idx[k]]; v <- ends[idx[k]]; e <- ends[nxt[k]]
    i <- s:e; above <- sig[i] - (sig[s] + (sig[e] - sig[s])*(i - s)/(e - s))
    hv <- above[v - s + 1]; hx <- max(above[i <= v], na.rm = TRUE); hy <- max(above[i >= v], na.rm = TRUE)
    link[k] <- isTRUE(hv <= 0.7*min(hx, hy))
  }
  nxt[!link] <- NA_integer_
  has_prev <- idx %in% nxt
  for(x0 in idx[!has_prev & !is.na(nxt)]) {
    run <- x0
    repeat { y <- nxt[match(run[length(run)], idx)]; if(is.na(y) || y %in% run) break; run <- c(run, y) }
    s <- starts[run[1]]; e <- ends[run[length(run)]]
    if(.tp_dip(sig, s, e, starts, ends, 0.2*max(own_prom[run]))) next
    for(x in run) {
      i <- starts[x]:ends[x]
      exc <- pmax(sig[i] - (sig[s] + (sig[e] - sig[s])*(i - s)/(e - s)), 0)
      out[x] <- sum(diff(rtime[i])*(exc[-1] + exc[-length(exc)])/2, na.rm = TRUE)
    }
  }
  out
}

#INTERNAL: the ranking area of a small fused candidate (a rider; Target Peaks mode) measured above a skim of the flank of a larger
#fused neighbour, as an exponential skim (Empower, LabSolutions; see exskim of chrom_skim) would integrate it. Its own chord runs from
#the valley, high on the neighbour's tail or front, to its far end and cuts off much of its area, so a smaller isolated impurity could
#outrank it; the caller (peakfind) ranks a candidate by the largest of its own area, this skim area and its .tp_fused_area (a rider is
#never linked to its larger neighbour there), and says so in the information (.tp_info). A candidate ('ptype' "F")
#is a tail rider of the fused candidate that ends where it starts, and a front rider of the one that starts where it ends, when that
#neighbour's own height ('own_prom') is more than twice its own. For each such side: the signal is taken above the straight line from
#the start of the first to the end of the second candidate of the pair (the baseline under the pair); an exponential curve through the
#valley between them, y = y_v*exp(B*(t - t_v)), is fitted to the logarithm of that signal (least squares through the valley point) over
#the neighbour's flank, from its inflection point on the valley side (when that lies between its apex and the valley; else from halfway
#between its apex and the valley) to the valley; and the curve, extrapolated under the small candidate, models the neighbour's tail
#(or front) there. The skim area is the area of the signal above the higher of the curve and the baseline line (parts below count as
#zero), from the valley to the small candidate's far end. The fit is not used (the straight tangent skim from the valley to the small
#candidate's end, i.e. its own chord, is left to stand: NA here) when the small candidate is no peak above its own chord (its own
#height is below 3 times the noise h, i.e. its own S/N ratio 'own_sn' from .tp_measure is below 6; not checked when the noise is
#unknown: a run of flat baseline after a large peak would otherwise count as a rider), when the start or end of the baseline line under
#the pair is not shared with another candidate and lies at the bottom of a dip (the median signal over the pair's width outside it is
#higher by more than 0.2 times the neighbour's own height; .tp_dip, the same test as for a run of .tp_fused_area), as next to a solvent
#front (that line would lie below the baseline, and the whole gap between it and the baseline would count as rider area), when the
#neighbour's apex is unknown or does not lie on its own side of the valley, when the valley does not lie above the baseline line, when
#fewer than 5 points of the fit region lie above it, or when the curve does not decay away from the neighbour (B not negative for a tail
#rider, not positive for a front rider) or is not finite; the candidate is then ranked by its own area, as without the skim. A
#candidate between two larger neighbours keeps the larger of its two skim areas. Returns one value per candidate: that area, NA for a
#candidate that is no rider or whose fit was not used.
.tp_skim_area <- function(sig, rtime, starts, ends, ptype, own_prom, apex, linf, rinf, own_sn = NULL) {
  n <- length(starts)
  out <- rep(NA_real_, n)
  ok <- ptype %in% "F" & !is.na(starts) & !is.na(ends) & ends > starts & is.finite(own_prom) & own_prom > 0
  idx <- which(ok)
  if(length(idx) < 2 || is.null(apex)) return(out)
  if(is.null(linf)) linf <- rep(NA_real_, n)
  if(is.null(rinf)) rinf <- rep(NA_real_, n)
  for(x in idx) {
    #(a rider must be a peak above its own chord: own height at least 3 h, i.e. own S/N 2H/h at least 6, when the noise is known)
    if(isTRUE(own_sn[x] < 6)) next
    for(tail in c(TRUE, FALSE)) {
      #(the larger neighbour: it ends where a tail rider starts, or starts where a front rider ends)
      p <- if(tail) idx[ends[idx] == starts[x] & idx != x] else idx[starts[idx] == ends[x] & idx != x]
      if(length(p) != 1 || !isTRUE(own_prom[p] > 2*own_prom[x])) next
      v <- if(tail) starts[x] else ends[x]
      s <- if(tail) starts[p] else starts[x]; e <- if(tail) ends[x] else ends[p]
      #(no skim from the bottom of a dip, as next to a solvent front; the neighbour has the larger own height of the pair)
      if(.tp_dip(sig, s, e, starts, ends, 0.2*own_prom[p])) next
      i <- s:e
      y <- sig[i] - (sig[s] + (sig[e] - sig[s])*(i - s)/(e - s))
      yv <- y[v - s + 1]
      if(!isTRUE(yv > 0)) next
      #(the fit region on the neighbour's flank: from its inflection point on the valley side to the valley)
      #(no fit when the neighbour's apex is unknown or not on its own side of the valley; the region is kept inside the pair)
      ap <- apex[p]; f0 <- if(tail) rinf[p] else linf[p]
      if(!isTRUE(if(tail) ap < v else ap > v)) next
      if(!isTRUE(if(tail) f0 > ap && f0 < v else f0 < ap && f0 > v)) f0 <- round((ap + v)/2)
      f0 <- if(tail) max(f0, s) else min(f0, e)
      fi <- if(tail) f0:v else v:f0
      yf <- y[fi - s + 1]; dx <- rtime[fi] - rtime[v]
      use <- is.finite(yf) & yf > 0
      if(sum(use) < 5) next
      use <- use & dx != 0
      B <- sum(dx[use]*log(yf[use]/yv))/sum(dx[use]^2)
      if(!is.finite(B) || (tail && B >= 0) || (!tail && B <= 0)) next
      #(the skim under the small candidate, and the signal above the higher of it and the baseline line)
      ci <- if(tail) v:e else s:v
      exc <- pmax(y[ci - s + 1] - pmax(yv*exp(B*(rtime[ci] - rtime[v])), 0), 0)
      ar <- sum(diff(rtime[ci])*(exc[-1] + exc[-length(exc)])/2, na.rm = TRUE)
      if(is.finite(ar)) out[x] <- max(out[x], ar, na.rm = TRUE)
    }
  }
  out
}

#INTERNAL: does the straight baseline line from data index 's' to 'e' under a run or pair of fused candidates (Target Peaks mode:
#.tp_fused_area, .tp_skim_area) start or end at the bottom of a dip? TRUE when 's' is not the end of another candidate ('ends') and the
#median signal 'sig' over the e - s points before it lies higher than the signal at 's' by more than 'lim', or when 'e' is not the
#start of another candidate ('starts') and the median over the e - s points after it does so, as next to a solvent front: that line
#would lie below the baseline. A boundary shared with another candidate is a valley inside a cluster, not a baseline boundary.
.tp_dip <- function(sig, s, e, starts, ends, lim) {
  w <- e - s; ns <- length(sig)
  dip_s <- s > 1 && !(s %in% ends) && isTRUE(stats::median(sig[max(1, s - w):(s - 1)], na.rm = TRUE) - sig[s] > lim)
  dip_e <- e < ns && !(e %in% starts) && isTRUE(stats::median(sig[(e + 1):min(ns, e + w)], na.rm = TRUE) - sig[e] > lim)
  dip_s || dip_e
}

#INTERNAL: keep the 'n' largest candidates of the pool (Target Peaks mode). 'score' is the ranking measure (own area or own height),
# 'tie' the other one (it decides between equal scores), 'rt' the retention times (an exact tie goes to the earlier peak) and 'pool' a
#logical vector of the candidates that may be ranked. The order is fully specified, so with a fixed pool the peaks kept for n are
#always among those kept for n + 1. Returns a list: 'keep' (logical, one per candidate), 'ord' (the pool in ranking order), 'n_pool'
#(the size of the pool), 'n_kept' (min(n, n_pool)), 'gap' (the score of the largest removed candidate over that of the smallest kept
#one; NA when nothing is removed), 'kstar' (the number of candidates above the largest drop in score over the first 2n + 2 of the
#pool, when that drop falls below 0.2 and casts doubt on n: it lies after n (candidates above a clear break were removed), or before n
#while the cut at n itself is no clear drop (the candidate after the cut is at least 0.2 times the last one kept). A largest drop at
#n, a clear drop at n, or a pool that is kept whole is no reason for doubt; one large peak above smaller ones is the normal case of a
#test mixture. When the whole pool is in view, holds more than n candidates and each is at least half the size of the one before it,
#there is no break at all: 'kstar' is the size of the pool and 'kstar_level' TRUE; else NA and FALSE), 'last_kept' and
# 'first_dropped' (candidate indices; NA when none).
.tp_select <- function(score, tie, rt, pool, n) {
  pool <- as.logical(pool); pool[is.na(pool)] <- FALSE
  ord <- order(-score, -tie, rt)
  ord <- ord[pool[ord]]
  m <- length(ord); k <- min(n, m)
  keep <- seq_along(score) %in% ord[seq_len(k)]
  gap <- if(m > n) score[ord[n + 1]]/score[ord[n]] else NA_real_
  kstar <- NA_integer_; kstar_level <- FALSE
  if(m >= 2) {
    s <- score[ord[seq_len(min(m, 2*n + 2))]]
    r <- s[-1]/s[-length(s)]
    j <- if(any(is.finite(r))) which.min(r) else integer(0)
    if(length(j) && r[j] < 0.2) {
      if(j > n || (j < n && m > n && isTRUE(r[n] >= 0.2))) kstar <- as.integer(j)
    } else if(m <= 2*n + 2 && m > n && all(r >= 0.5, na.rm = TRUE)) {
      kstar <- as.integer(m); kstar_level <- TRUE
    }
  }
  list(keep = keep, ord = ord, n_pool = m, n_kept = k, gap = gap, kstar = kstar, kstar_level = kstar_level,
       last_kept = if(k > 0) ord[k] else NA_integer_, first_dropped = if(m > n) ord[n + 1] else NA_integer_)
}

#INTERNAL: information-only checks of the kept peaks (Target Peaks mode), for the candidates 'idx'. 'edge': the peak starts or ends at
#(or within 2 points of) the first or last point of the selected data, so it may be cut off; or within a tenth of its own extent of it
#(noise stops the search for the foot of a cut-off peak a few points early) while the signal there still lies above the level at its
#other end by more than 1.5 times the noise h and 0.05 times its own height (a peak that has returned to its baseline before the edge
#is not cut off; signal levels as the median of 5 points). 'sys': the signal next to the peak dips below its
#baseline, as next to a solvent front or system peak: at the start or end of its group ('gs', 'ge'; the peak's own start and end when
#not given: a fused peak's own boundaries lie high on its cluster), or within the peak's own width ('ends' - 'starts') before or after
#them, the signal lies more than 0.2 times its own height ('own_prom') and 1.5 times the noise h ('snoise', when known) below the higher
#of the two group boundaries (a peak that starts in the dip next to it has one low boundary), and below the low baseline level of the
#whole trace (its 2 % quantile, less 1.5 h), so that a drifting or curved baseline is not taken for a dip. Returns a list of two
#logical vectors along 'idx'.
.tp_flags <- function(sig, starts, ends, own_prom, snoise, idx, gs = starts, ge = ends) {
  n <- length(sig)
  h <- suppressWarnings(as.numeric(snoise))
  edge <- sys <- rep(FALSE, length(idx))
  hh <- if(length(h) == 1 && is.finite(h)) 1.5*h else 0
  low <- suppressWarnings(stats::quantile(sig, 0.02, na.rm = TRUE, names = FALSE)) - hh
  for(i in seq_along(idx)) {
    x <- idx[i]; s <- starts[x]; e <- ends[x]
    if(is.na(s) || is.na(e) || e <= s) next
    k <- max(2, ceiling(0.1*(e - s)))
    lv <- function(j) suppressWarnings(stats::median(sig[max(1, j - 2):min(n, j + 2)], na.rm = TRUE))
    thr <- max(hh, 0.05*own_prom[x], na.rm = TRUE)
    edge[i] <- s <= 3 || e >= n - 2 || (s <= 1 + k && isTRUE(lv(s) - lv(e) > thr)) || (e >= n - k && isTRUE(lv(e) - lv(s) > thr))
    w <- e - s; g1 <- gs[x]; g2 <- ge[x]
    if(is.na(g1) || is.na(g2)) next
    win <- c(max(1, g1 - w):g1, g2:min(n, g2 + w))
    lo <- suppressWarnings(min(sig[win], na.rm = TRUE))
    lim <- max(0.2*own_prom[x], hh, na.rm = TRUE)
    sys[i] <- isTRUE(max(sig[g1], sig[g2]) - lo > lim && lo < low)
  }
  list(edge = edge, sys = sys)
}

#INTERNAL: the information lines of the Target Peaks mode (each starts with "\n"). 'tp' is the result of .tp_select (NULL when no
#candidate could be ranked), 'rt' the retention times of the candidates, 'by' "area" or "height", 'npeaks' the target, 'n_merged' and
# 'n_base' the numbers of removed candidates merged into a neighbouring peak or returned to the baseline, 'alt_keep' the peaks the
#other measure would have kept (logical, or NULL), 'lod_relaxed' and 'minsn' the S/N floor, 'edge_rt' and 'sys_rt' the retention
#times of the kept peaks flagged by .tp_flags, 'gap_rt' those of the removed candidates that could not be merged, 'fused_rt' those
#of the kept fused peaks whose ranking area was measured with their neighbours of similar size (.tp_fused_area), and 'skim_rt' those
#of the kept fused peaks on the tail or front of a larger peak whose ranking area was measured above a skim of its flank (.tp_skim_area).
.tp_info <- function(tp, rt, by, npeaks, n_merged = 0, n_base = 0, alt_keep = NULL, lod_relaxed = FALSE, minsn = 3,
                     edge_rt = numeric(0), sys_rt = numeric(0), gap_rt = numeric(0), fused_rt = numeric(0), skim_rt = numeric(0)) {
  if(is.null(tp)) return(paste0("\nTarget peaks: no candidate peak could be ranked (none has a measurable area above the straight line between ",
                                "its own start and end), so no peaks were removed for the target."))
  num <- function(v) paste(.info_num(sort(v)), collapse = ", ")
  out <- paste0("\nTarget peaks: the ", tp$n_kept, " largest of ", tp$n_pool, " candidate peaks, ranked by their ", by,
                " above the straight line between their own start and end, were kept (at retention times ", num(rt[tp$keep]), "); ",
                n_merged, " were merged into a neighbouring peak and ", n_base, " were returned to the baseline.")
  if(length(fused_rt)) out <- paste0(out, "\nTarget peaks: the kept peaks at retention times ", num(fused_rt), " are fused with peaks of similar ",
                                     "height, so their ranking area was measured above the straight line under these peaks together, divided at ",
                                     "the valleys between them.")
  if(length(skim_rt)) out <- paste0(out, "\nTarget peaks: the kept peaks at retention times ", num(skim_rt), " ride on the tail or front of ",
                                    "a larger peak, so their ranking area was measured above an exponential skim of that peak's flank.")
  out <- paste0(out, "\nTarget peaks: the heights, areas and S/N ratios in the peak table are measured again from the baseline of each ",
                "peak's group, so their order can differ from the ranking order.")
  if(tp$n_pool < npeaks) out <- paste0(out, "\nTarget peaks: only ", tp$n_pool, " candidate peaks were found, fewer than the target of ",
                                       npeaks, ", so all of them were kept.")
  if(isTRUE(tp$gap >= 0.5)) out <- paste0(out, "\nTarget peaks: the smallest kept peak (at ", .info_num(rt[tp$last_kept]),
                                          ") and the largest removed candidate (at ", .info_num(rt[tp$first_dropped]),
                                          ") are of similar size (ratio ", .info_num(tp$gap), "); check the result, or use Manual Peak Filtering.")
  if(isTRUE(lod_relaxed)) out <- paste0(out, "\nTarget peaks: no candidate reached an S/N ratio of ", .info_num(minsn),
                                        " above the straight line between its own start and end, so the largest candidates were kept regardless.")
  if(!is.na(tp$kstar) && tp$n_pool >= npeaks) {
    out <- paste0(out, if(isTRUE(tp$kstar_level)) paste0("\nTarget peaks: all ", tp$kstar, " candidate peaks are of similar size, with no clear ",
                                                         "drop between them; check the target number of peaks (", npeaks, ").") else
      paste0("\nTarget peaks: the candidates fall into ", tp$kstar, " clearly larger peaks and smaller ones; check the target number of peaks (",
             npeaks, ")."))
  }
  if(!is.null(alt_keep) && !identical(as.logical(alt_keep), as.logical(tp$keep))) {
    out <- paste0(out, "\nTarget peaks: ranking by the other measure (height instead of area, or area instead of height) would have kept the peaks at retention times ",
                  num(rt[alt_keep & !tp$keep]), " instead of those at ", num(rt[tp$keep & !alt_keep]), ".")
  }
  for(v in sort(edge_rt)) out <- paste0(out, "\nTarget peaks: the kept peak at ", .info_num(v), " starts or ends at the edge of the selected time range; ",
                                        "widen the time range if it is cut off.")
  for(v in sort(sys_rt)) out <- paste0(out, "\nTarget peaks: the kept peak at ", .info_num(v), " has a dip below the baseline next to it, as a solvent ",
                                       "front or system peak has; if it is not a compound of the mixture, start the time range after it or remove it ",
                                       "with Manual Peak Filtering.")
  if(length(gap_rt)) out <- paste0(out, "\nTarget peaks: ", length(gap_rt), " removed candidate peaks could not be merged into a neighbouring peak ",
                                   "(at retention times ", num(gap_rt), "), so their group was split there.")
  out
}
