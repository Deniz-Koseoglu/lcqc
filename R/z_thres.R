#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Thresholding algorithm based on z-scores
#(see: https://stackoverflow.com/questions/22583391/peak-signal-detection-in-realtime-timeseries-data/22640362#22640362)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Thresholding based on z-scores
#'
#' @description Simple, robust peak picking algorithm based on calculating and thresholding z-scores.
#'
#' @importFrom stats sd
#'
#' @param y Numeric vector of equi-spaced y-values. Length needs to be \code{>=lag+2}.
#' @param lag Number of observations to base average and standard deviation on (e.g. 5).
#' @param threshold The z-score (factor to multiply standard deviation of the moving average by) at which the algorithm signals the presence of positive or negative peaks (e.g. 3.5).
#' @param influence Factor between 0 and 1 denoting the relative influence/weight that new data points have on the calculation of moving average and moving standard deviation (e.g. 0.5).
#'
#' @return A list of 4 elements:
#' \describe{
#'  \item{\code{signals}}{Vector of length equal to \code{y} denoting presence or absence of peaks with three possible values: \code{0} (no peak), \code{1} (positive peak), \code{-1} (negative peak).}
#'  \item{\code{avgFilter}}{Vector of length equal to \code{y} containing moving averages.}
#'  \item{\code{stdFilter}}{Vector of length equal to \code{y} containing moving standard deviations.}
#'  \item{\code{params}}{A vector of length 3 containing the used \code{lag}, \code{threshold}, and \code{influence} parameters passed to the function.}
#' }
#' @export
#'
#' @references Brakel, J.P.G. van (2014). "Robust peak detection algorithm using z-scores". Stack Overflow. Available at: \url{https://stackoverflow.com/questions/22583391/peak-signal-detection-in-realtime-timeseries-data/22640362#22640362} (version: 2020-11-08).
#'
#' @examples
#' z_thres(lcqc::exlc1[,"Signal"], lag = 13, threshold = 4, influence = 0)
#'
#' @seealso \code{\link{z_optim}}
z_thres <- function(y,lag,threshold,influence) {

  #The moving mean and standard deviation are updated with running sums instead of being recomputed from all 'lag'
  #points at every step (which took seconds to minutes on long runs). Whenever a point lies so close to the threshold
  #that the rounding of the running sums could matter, the mean and standard deviation are recomputed exactly as before,
  #so the signals are identical to those of the original point-by-point calculation. The moving averages and standard
  #deviations returned typically agree with it to about 12 significant digits, less closely where the spread of a window
  #approaches the rounding of the data themselves (about 5 digits for a noise of 1e-3 on an offset of 1e9; about 1% for a
  #standard deviation of 1e-15 in a flat stretch around 5, where both values are rounding noise). Windows that contain missing
  #values (e.g. the edges of a smoothed signal) or values too small for the running sums are always computed exactly.
  #Inputs the fast version does not cover (e.g. infinite values) use the original loop.
  n <- length(y)
  if(!is.numeric(y) || !is.numeric(lag) || length(lag)!=1 || !is.finite(lag) || lag < 1 || lag != round(lag) || n < lag+1 ||
     any(is.infinite(y)) || !is.numeric(threshold) || length(threshold)!=1 || !is.finite(threshold) ||
     !is.numeric(influence) || length(influence)!=1 || !is.finite(influence)) {
    return(.z_thres_loop(y, lag, threshold, influence))
  }

  signals <- rep(0,n)
  filteredY <- numeric(n)
  filteredY[1:lag] <- y[1:lag]
  avgFilter <- stdFilter <- rep(NA_real_, n)
  avgFilter[lag] <- mean(y[1:lag], na.rm=TRUE)
  stdFilter[lag] <- sd(y[1:lag], na.rm=TRUE)

  m <- lag+1                  #points in the moving window (i-lag):i
  K <- max(256, m)            #steps between exact re-computations of the running sums
  eps <- .Machine$double.eps
  errc <- (3*K + m + 4)*eps   #bound on the relative rounding error of the running sums (with a safety margin below)
  tiny <- 1e-150              #deviations this small would lose precision when squared: such windows are computed exactly
  ref <- s1 <- s2 <- smax <- 0
  ntiny <- 0                  #deviations from 'ref' in the window that are not zero but smaller than 'tiny'
  nna <- sum(is.na(filteredY[1:lag])) #missing values in the moving window
  since <- K
  fromsums <- FALSE           #whether the mean and standard deviation of the previous step came from the running sums

  for (i in (lag+1):n) {
    a <- avgFilter[i-1]
    s <- stdFilter[i-1]
    yi <- y[i]
    flag <- FALSE
    if (!is.na(yi) && !is.na(a) && !is.na(s)) {
      d <- abs(yi-a)
      ts <- threshold*s
      if (fromsums) {
        #Values from the running sums: re-compute exactly when the point is within their error of the threshold
        ev <- errc*smax/(m-1)
        es <- if (s > 0) min(sqrt(ev), ev/s) else sqrt(ev)
        ea <- errc*sqrt(m*smax)/m + 2*eps*(abs(ref)+abs(a))
        if (abs(d-ts) <= 4*(ea + abs(threshold)*es + 4*eps*(d+abs(ts)))) {
          w <- filteredY[(i-1-lag):(i-1)]
          a <- avgFilter[i-1] <- mean(w, na.rm=TRUE)
          s <- stdFilter[i-1] <- sd(w, na.rm=TRUE)
          d <- abs(yi-a)
          ts <- threshold*s
        }
      }
      flag <- d > ts
    }
    if (flag) {
      signals[i] <- if (yi > a) 1 else -1
      filteredY[i] <- influence*yi+(1-influence)*filteredY[i-1]
    } else {
      filteredY[i] <- yi
    }
    nna <- nna + is.na(filteredY[i]) - (i > m && is.na(filteredY[i-m]))

    fromsums <- FALSE
    if (since < K && nna == 0) {
      new <- filteredY[i]-ref
      old <- filteredY[i-m]-ref
      s1 <- s1+new-old
      s2 <- s2+new*new-old*old
      ntiny <- ntiny + (new != 0 && abs(new) < tiny) - (old != 0 && abs(old) < tiny)
      if (s2 > smax) smax <- s2
      v <- (s2-s1*s1/m)/(m-1)
      #(a window much flatter than earlier ones, e.g. once a peak has left it, is re-computed exactly below)
      if (ntiny == 0 && v >= 0 && (smax == 0 || v > 1e6*errc*smax/(m-1))) {
        avgFilter[i] <- ref+s1/m
        stdFilter[i] <- sqrt(v)
        since <- since+1
        fromsums <- TRUE
      } else since <- K
    } else since <- K
    if (!fromsums) {
      #Exact mean and standard deviation, and (for a window without missing values) fresh running sums around the mean
      w <- filteredY[(i-lag):i]
      avgFilter[i] <- mean(w, na.rm=TRUE)
      stdFilter[i] <- sd(w, na.rm=TRUE)
      if (nna == 0) {
        ref <- avgFilter[i]
        w <- w-ref
        s1 <- sum(w)
        s2 <- smax <- sum(w*w)
        ntiny <- sum(w != 0 & abs(w) < tiny)
        since <- 0
      }
    }
  }
  return(list("signals"=signals,"avgFilter"=avgFilter,"stdFilter"=stdFilter, params = c(lag = lag, threshold = threshold, influence = influence)))
}

#INTERNAL: the original point-by-point z-score loop (used by z_thres() for inputs its fast version does not cover,
#e.g. infinite values)
.z_thres_loop <- function(y,lag,threshold,influence) {

  signals <- rep(0,length(y))
  filteredY <- y[0:lag]
  avgFilter <- NULL
  stdFilter <- NULL
  avgFilter[lag] <- mean(y[0:lag], na.rm=TRUE)
  stdFilter[lag] <- sd(y[0:lag], na.rm=TRUE)
  for (i in (lag+1):length(y)){

    if (!is.na(y[i]) & !is.na(avgFilter[i-1]) & !is.na(stdFilter[i-1]) & abs(y[i]-avgFilter[i-1]) > threshold*stdFilter[i-1]) {
      if (y[i] > avgFilter[i-1]) {
        signals[i] <- 1;
      } else {
        signals[i] <- -1;
      }
      filteredY[i] <- influence*y[i]+(1-influence)*filteredY[i-1]
    } else {
      signals[i] <- 0
      filteredY[i] <- y[i]
    }
    avgFilter[i] <- mean(filteredY[(i-lag):i], na.rm=TRUE)
    stdFilter[i] <- sd(filteredY[(i-lag):i], na.rm=TRUE)
  }
  return(list("signals"=signals,"avgFilter"=avgFilter,"stdFilter"=stdFilter, params = c(lag = lag, threshold = threshold, influence = influence)))
}
