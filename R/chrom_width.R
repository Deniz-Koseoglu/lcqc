#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Estimate smoothing window width, number of smoothing passes, average and minimum peak width at 5% height, minimum width at inflection points
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Auto-estimate smoothing width and number of smoothing passes
#'
#' @description Part of the \code{\link{chrom_detect}} workflow. Estimates smoothing window width, number of smoothing passes, average and minimum peak width at 5% height, minimum width at inflection points.
#'
#' @details The peak widths at 5% height, and so the smoothing, are estimated from the maxima of real peaks only: maxima whose
#' prominence (height above the higher of the lowest points within two inflection-point widths on either side) exceeds 10 times
#' the noise of the signal and 1% of the largest prominence. When none does (e.g. wide peaks whose noisy tops consist of small
#' maxima only), the signal is smoothed more strongly for this step (windows of about 2, 4 and 8 times \code{start_smooth[1]},
#' up to a twentieth of the data points) until one does; failing that, all maxima are used. Noise wiggles therefore no longer
#' set the smoothing to about 3 points whatever the width of the peaks. The combined smoothing window (about a tenth of
#' \code{width_5_mean}) is split into \code{passes} passes of \code{points} points, so that \code{passes*points-passes+1}
#' comes closest to it. The minimum inflection point width is taken over all maxima.
#'
#' Note on the "width at 5% height": for each peak, the inflection point width (2 standard deviations of a Gaussian peak) is
#' multiplied by 4.89549/2 and used as a half-width on either side of the top, so \code{width_5_mean} and \code{width_5_min}
#' count the points within about \eqn{\pm 4.9} standard deviations: about twice the true width at 5% height (4.9 standard
#' deviations; Waters' Table 2-2). The names are kept for compatibility; the smoothing (a tenth of \code{width_5_mean}, about one
#' standard deviation) and the bunching distance (a quarter, about 2.4 standard deviations) are tuned to these values.
#'
#' @param rtime A \code{numeric} vector of retention time (x-axis) values.
#' @param sig A \code{numeric} vector of signal (y-axis) values.
#' @param start_smooth A \code{numeric} vector of length 2 containing, in that order, the \strong{odd} number of smoothing points and passes to use for \strong{initial smoothing}. Defaults to \code{c(7,1)}.
#' @param bcorr Method to use for baseline correction (defaults to \code{"none"}), see \code{\link{chrom_bline}} for available options.
#' @param bpars Parameters to use for baseline correction when \code{bcorr!="none"}.
#' @param rm_neg A \code{logical} passed to \code{\link{chrom_bline}} when \code{bcorr!="none"}: should baseline points lying above
#' the signal be lowered to the signal? Defaults to \code{TRUE}.
#' @param ampfrac The \code{numeric} quantile percentage value (from 0.001 to 50) to use for amplitude limit estimation via function \code{\link{chrom_amplim}}.
#' @param smooth_method A \code{character} vector of length 2 providing smoothing methods for signal and derivatives (in that order).
#' If a vector of length 1 is given, the same method is applied to both types of data. See \code{\link{chrom_smooth}} for available methods.
#'
#' @return A named \code{numeric} vector of length 5 containing the following elements:
#' \describe{
#' \item{"points"}{Number of auto-estimated smoothing points (smooth width).}
#' \item{"passes"}{Number of auto-estimated smoothing passes.}
#' \item{"width_5_mean"}{\strong{Average} peak span of about \eqn{\pm 4.9} standard deviations, about twice the width at 5% of peak height (in number of points/indices; see \strong{Details}).}
#' \item{"width_5_min"}{\strong{Minimum} peak span of about \eqn{\pm 4.9} standard deviations, about twice the width at 5% of peak height (in number of points/indices; see \strong{Details}).}
#' \item{"width_inf"}{Minimum inflection point width (in number of points/indices).}
#' }
#' @export
#'
#' @examples
#' dt <- lcqc::simlc1
#' chrom_width(dt[,"Time"], dt[,"Signal"], ampfrac = 0.05)
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{acc_inf}}
#'
#' @importFrom stats optim
chrom_width <- function(rtime, sig, start_smooth = c(7,1), bcorr = "none", bpars = "default",
                        ampfrac = 1, smooth_method = rep("tri",2), rm_neg = TRUE) {

  #Preliminary checks
  if(!is.numeric(start_smooth) | length(start_smooth)!=2) stop("Argument 'start_smooth' must be a numeric vector of length 2!")
  if(!all(sapply(list(rtime,sig), is.numeric)) | length(rtime)!=length(sig)) stop("Arguments 'rtime' and 'sig' must be numeric vectors of equal length!")
  if(!all(smooth_method %in% c("rect", "tri", "sg_quad", "sg_quart", "none"))) {
    stop("The type of smoothing to be used for the signal is not provided in the correct format! Allowed values: 'rect', 'tri', 'sg_quad', 'sg_quart', 'none'...")
  }
  if(length(smooth_method)==1) {
    cat("\nThe smoothing method must be a character vector of length 2! Copying the first element...")
    smooth_method <- rep(smooth_method,2)
  }

  if(any(smooth_method[2] %in% c("sg_quad", "sg_quart"))) {
    stop("Savitzky-Golay smoothing ('sg_quad' or 'sg_quart') is not supported for derivatives! Use 'tri' or 'rect' instead!")
  }

  #Apply baseline correction, if any
  #Baseline Correction
  if(bcorr!="none") {
    #cat("\nThe following baseline correction method was applied: '", bcorr, "'!", sep = "")
    csig <- chrom_bline(sig, method = bcorr, pars = bpars, plotres = "none", rm_neg = rm_neg)[["Corrected_Signal"]]
  } else {
    #cat("\nNo background correction was applied to the signal!")
    csig <- sig
  }

  #Smoothing, derivatives, and the signal maxima with an inflection point on either side, for a given starting smoothing
  #(the smoothing specified in 'start_smooth', or a stronger one when no maximum of a real peak is found; see below)
  cw_peaks <- function(pts, passes) {
    ssig <- if(smooth_method[1]=="none") csig else chrom_smooth(csig, method = smooth_method[1], pts = pts, passes = passes)

    #Calculate first and second derivatives
    der_out <- chrom_deriv(rtime, ssig)
    fder <- der_out[[1]]
    sder <- der_out[[2]]

    #Smoothing derivatives
    fder_smooth <- if(smooth_method[2]=="none") fder else chrom_smooth(fder, method = smooth_method[2], pts = pts, passes = passes)
    sder_smooth <- if(smooth_method[2]=="none") sder else chrom_smooth(sder, method = smooth_method[2], pts = pts, passes = passes)

    #Subset signal and sd data
    total_df <- Reduce(cbind.data.frame, list(seq_along(ssig), rtime, ssig, fder_smooth, sder_smooth))
    colnames(total_df) <- c("ind", "x", "y", "fd", "sd")

    #Remove NAs
    min_nacol <- names(which.min(apply(total_df, 2, function(x) length(which(!is.na(x))))))[1]
    na_rng <- which(is.na(total_df[,min_nacol]))
    if(length(na_rng)>0) total_df <- total_df[-na_rng,]

    #Determine signal maxima, FD downcrosses, SD minima, and SD (up)crosses
    allmax <- find_peaks(total_df[,"y"], 5)
    allsdmin <- find_peaks(-total_df[,"sd"], 5)
    allfdcross <- which(c(0,diff(sign(total_df[,"fd"])))==-2)
    allsdcross <- which(c(0,diff(sign(total_df[,"sd"])))==-2)
    allsdupcross <- which(c(0,diff(sign(total_df[,"sd"])))==2)

    #Filter maxes, only leaving those which have a corresponding fdcross AND sd minimum
    truemax <- sapply(allmax, function(x) {
      chk <- !any(is.na(c(corresp(x, allfdcross, minsim = 3), corresp(x, allsdmin, minsim = 3))))
      if(chk) x else NA
    })
    truepeak <- truemax[!is.na(truemax)]

    truepeak <- as.data.frame(t(sapply(truepeak, function(x) {
      failres <- setNames(rep(NA,3), c("max", "linf", "rinf"))

      #Find inflection points for the signal maximum
      linf_res <- raw_infs(x, NA, allsdcross, NA, "left")
      rinf_res <- raw_infs(x, NA, allsdupcross, NA, "right")

      finres <- c("max" = x, "linf" = linf_res, "rinf" = rinf_res)
      if(length(finres)!=3 | any(is.na(finres))) finres <- failres
      return(finres)
    })))
    truepeak <- truepeak[complete.cases(truepeak),]

    #Prominence of each maximum: its height above the higher of the lowest points within two inflection-point widths on either side
    y <- total_df[,"y"]
    prom <- if(nrow(truepeak)>0 & ncol(truepeak)==3) apply(as.matrix(truepeak), 1, function(z) {
      hw <- max(z[3]-z[2], 1)
      y[z[1]] - max(min(y[max(1, z[2]-2*hw):z[1]]), min(y[z[1]:min(length(y), z[3]+2*hw)]))
    }) else numeric(0)
    return(list(ssig = ssig, sder_smooth = sder_smooth, total_df = total_df, truepeak = truepeak, prom = prom))
  }
  cw <- cw_peaks(start_smooth[1], start_smooth[2])

  #Signal
  #Define the amplitude threshold (to avoid detecting false/tiny peaks)
  amplim <- chrom_amplim(cw$ssig, method = "quant", pars = ampfrac)

  #The minimum inflection point width is taken over all maxima at the starting smoothing, as before (the automatic width filter
  #of chrom_detect uses it: taken over the real peaks only, it removed narrow real peaks and shoulders)
  inf_W <- if(nrow(cw$truepeak)>0 & ncol(cw$truepeak)==3) min(cw$truepeak[,"rinf"]-cw$truepeak[,"linf"]) else NA

  #Keep only the maxima of real peaks: with any noise, most maxima are noise wiggles, and their widths set the smoothing
  #to about 3 points whatever the width of the real peaks. A maximum is kept when its prominence exceeds 10 times the noise
  #of the signal (the median absolute deviation from a 21-point running median, at the starting smoothing) and 1% of the
  #largest prominence. When none passes (e.g. wide peaks with noisy tops, which consist of small maxima only), the chromatogram
  #is smoothed more strongly (windows of about 2, 4 and 8 times the starting one, up to a twentieth of the data points)
  #until one does. Failing that, all maxima at the starting smoothing are used.
  #(Only the widths at 5% height and so the smoothing are estimated from them.)
  y <- cw$total_df[,"y"]
  if(length(y)>=5) {
    res <- y - stats::runmed(y, min(21, length(y) - (1 - length(y) %% 2)), endrule = "median")
    res <- res[res!=0]
    nz <- if(length(res)>=3) stats::mad(res) else 0
    #The widths found at the first smoothing with real peaks are compared with those at the next, twice wider smoothing (both
    #corrected for the broadening by the smoothing): when they grow to more than 2.5 times, they were set by noise wiggles on the
    #peaks (wide or well-sampled peaks), not by the peaks, and the stronger smoothing is taken, and so on (at most 5 levels)
    pts <- start_smooth[1]
    found <- NULL
    for(lev in 0:5) {
      if(lev>0) {
        pts <- 2*pts+1
        if(smooth_method[1]=="none" || pts > length(y)/20) break
      }
      cwl <- if(lev==0) cw else cw_peaks(pts, start_smooth[2])
      real <- if(length(cwl$prom)>0) cwl$prom > max(10*nz, 0.01*max(cwl$prom)) else FALSE
      if(!any(real)) {
        if(is.null(found)) next else break
      }
      cur <- list(cw = cwl, real = which(real), pts = pts)
      if(!is.null(found) && !isTRUE(.cw_growth(found, cur, start_smooth[2]) > 2.5)) break
      found <- cur
    }
    if(!is.null(found)) {
      cw <- found$cw
      cw$truepeak <- found$cw$truepeak[found$real, , drop = FALSE]
    }
  }
  ssig <- cw$ssig
  sder_smooth <- cw$sder_smooth
  total_df <- cw$total_df
  truepeak <- cw$truepeak

  if(nrow(truepeak)>0 & ncol(truepeak)==3) {
    #(positions in 'total_df' are converted to indices of the full signal, from which leading missing values were removed)
    maxes <- total_df[truepeak[,"max"], "ind"]
    linfs <- total_df[truepeak[,"linf"], "ind"]
    rinfs <- total_df[truepeak[,"rinf"], "ind"]

    #Interpolate accurate inflection points
    acc_infs <- acc_inf(xvals = rtime, yvals = ssig, sd = sder_smooth, linfs = linfs, rinfs = rinfs)
    acc_linfs <- acc_infs[["left"]][,"acc_x"]
    acc_rinfs <- acc_infs[["right"]][,"acc_x"]

    #Calculate the approximate half-width at 5% peak height in terms of retention time (assuming a Gaussian peak shape)
    hws_5 <- abs(acc_rinfs-acc_linfs)*4.89549/2 #(the full Gaussian 5% width (4.9 SD), used below as a HALF-width: see Details)

    #Calculate the retention time ranges using fdcross as the peak maximum
    max_rts <- rtime[maxes]
    rt_rngs <- cbind.data.frame(min_rt = max_rts-hws_5, max_rt = max_rts+hws_5)

    #Determine the number of data points within the peak width intervals (at 5% peak height) and calculate the global mean
    W2 <- sapply(1:nrow(rt_rngs), function(x) {
      length(which(rtime>=rt_rngs[x,"min_rt"] & rtime<=rt_rngs[x,"max_rt"]))
    })
    mean_W <- round(mean(W2, na.rm = TRUE),0)

    #Also calculate the width of the narrowest peak
    min_W <- round(min(W2, na.rm = TRUE),0)

    #Calculate the ODD NUMBER CLOSEST TO 1/10th OF THE DATA POINT WIDTH as the combined moving average window W
    tempW <- round(mean_W/10,0)
    W <- if(is.even(tempW)) tempW+1 else tempW

    #Solve the simultaneous equation W = n*d-n+1 to obtain n (number of smoothing passes) and d (number of points to use for each pass)
    #See this link: https://stackoverflow.com/questions/56195594/how-to-solve-set-of-equations-for-two-unknowns-using-r

    #Define loss function
    loss <- function(X, totalW = W) {
      d <- X[1] #Width of window
      n <- X[2] #Number of passes

      return(sum(c(n*d-n+1-totalW,
                   (d-1)*n-(totalW-1),
                   -d*n+n+(totalW-1),
                   (d-1)*n+1-totalW))^2)
    }

    #Run optimization problem for an initial rough solution
    #(a window of 3 points or less is a single 3-point pass: the bounds below would be infeasible)
    optres <- if(W <= 3) c(3,1) else optim(par = c(3,1),
                    fn = loss,
                    method = "L-BFGS-B",
                    lower = c(3,1),
                    upper = c(max(3, W/1.5),5))[["par"]]

    #Round each estimate both up and down to the corresponding integer and determine which solution is the closest match for W
    #(the odd numbers next to the estimate are candidates, so that one is left when the estimate is an even whole number)
    optd <- unique(c(floor(optres[1])-1, floor(optres[1]), ceiling(optres[1]), ceiling(optres[1])+1))
    optn <- unique(pmax(1, c(ceiling(optres[2]), floor(optres[2]))))
    optd <- optd[!is.even(optd) & optd >= 3] #Removes even smoothing windows, leaving only odd numbers
    optnd <- setNames(expand.grid(optd, optn), c("d","n"))

    #Combined width of n passes of d points: W = n*d-n+1
    fin_nd <- apply(optnd, 1, function(x) diff(c(W, as.numeric(x[1]*x[2]-x[2]+1))))
    fin_nd <- as.numeric(optnd[which.min(abs(fin_nd)),])
    finres <- c(fin_nd, mean_W, min_W, inf_W)
    names(finres) <- c("points", "passes", "width_5_mean", "width_5_min", "width_inf")
  } else stop("Automatic smoothing parameter determination failed! Enter smoothing parameters manually...")
  return(finres)
}

#INTERNAL (chrom_width): median growth of the peak widths from one smoothing level ('a') to the next ('b'). Each real peak of 'a'
#is matched to the real peak of 'b' whose top lies nearest to its own, within its inflection points widened by their distance on
#either side. Widths are half the distances between the inflection points (one standard deviation of a Gaussian peak), with the
#variance added by the triangular smoothing of the signal and of the derivatives (2 x passes x (m^2-1)/6, m = (points+1)/2) taken
#off. Returns NA when no peak can be matched.
.cw_growth <- function(a, b, passes) {
  sdv <- function(lv) {
    tp <- lv$cw$truepeak[lv$real, , drop = FALSE]
    ind <- lv$cw$total_df[, "ind"]
    m <- (lv$pts+1)/2
    v <- 2*passes*(m^2-1)/6
    s2 <- ((ind[tp[, "rinf"]] - ind[tp[, "linf"]])/2)^2
    list(mx = ind[tp[, "max"]], l = ind[tp[, "linf"]], r = ind[tp[, "rinf"]], s = sqrt(pmax(s2 - v, s2/16, 0.25)))
  }
  pa <- sdv(a)
  pb <- sdv(b)
  g <- vapply(seq_along(pa$mx), function(k) {
    w <- pa$r[k] - pa$l[k]
    j <- which(pb$mx >= pa$l[k] - w & pb$mx <= pa$r[k] + w)
    if(length(j)==0) return(NA_real_)
    j <- j[which.min(abs(pb$mx[j] - pa$mx[k]))]
    pb$s[j]/pa$s[k]
  }, numeric(1))
  if(all(is.na(g))) NA_real_ else stats::median(g, na.rm = TRUE)
}
