#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculate accurate peak retention times and apices from 'chrom_detect' approximation
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Obtain accurate peak apex data via spline interpolation of the peak top
#'
#' @description Evaluates the shape of peak tops and, if appropriate, interpolates a cubic spline through the highest points of the peak
#' to derive accurate retention time (and signal) data.
#'
#' @param inds Optional \code{numeric} vector of data indices (by default, the sequence along retention time data is used, i.e. \code{seq_along(xvals)}).
#' @param xvals Retention time (x-axis) data as a \code{numeric} vector.
#' @param yvals Signal (y-axis) data as a \code{numeric} vector.
#' @param maxes Indices of peak maxima (apices) as a \code{numeric} vector.
#' @param linfs,rinfs Indices of \strong{left} (\code{linfs}) and \strong{right} (\code{rinfs}) inflection points (e.g. approximated by \code{\link{chrom_detect}}).
#' @param ptypes A \code{character} vector of peak apex types. There are 4 possible values: baseline-resolved (\code{"B"}), fused (\code{"F"}),
#' shoulder (\code{"S"}), and round (\code{"R"}) peaks.
#'
#' @return A 3-column \code{data.frame} containing the accurate xy-coordinates and the utilized method for each peak (one of \code{"5_point"},
#' \code{"3_point"}, \code{"3_point_gauss"}, or \code{"no_fit"}).
#' @export
#'
#' @details
#' The function tests various conditions to pick the appropriate method of estimating accurate peak retention time (and signal) among a
#' 5-point or a 3-point fit. Each fit is an interpolating cubic spline (\code{\link[stats]{spline}}, method \code{"fmm"}, 100 points)
#' through the highest points of the peak, whose maximum is taken as the apex. No fit is carried out for shoulder and round peaks, or
#' those where at least one inflection point is above the maximum in terms of signal. For others, provided the inflection points are at
#' least 5 points apart, a spline through the 5 highest points is used. If the maximum of that spline lies outside the retention times of
#' those 5 points, a spline through the 3 highest of them is tried instead; if its maximum again lies outside them, no fit is carried out.
#' Narrow peaks, whose inflection points are fewer than 5 points apart, get a 3-point Gaussian fit (\code{"3_point_gauss"}; Empower
#' also uses a 3-point fit there): a parabola through the logarithms of the highest point between the inflection points and its two
#' neighbours, which is exact on a Gaussian top. It is used when the three values are positive and the middle one is the highest, and
#' when the fitted apex is at most 10 percent above it; otherwise the detected apex is kept.
#' Only the points of the peak itself (between its inflection points) are used for the fit. A peak whose apex or inflection point
#' index is missing (\code{NA}) or not found in \code{inds} is not fitted.
#' The fit is also not used (\code{"no_fit"}, i.e. the detected apex is kept) when the fitted apex lies more than 5 percent above
#' the highest point used for the fit or more than one sampling interval away from it.
#'
#' @examples
#' #Get retention time and signal data
#' rtvec <- lcqc::simlc1[,"Time"]
#' sigvec <- lcqc::simlc1[,"Signal"]
#'
#' #Set locations of left and right inflection points as well as apices
#' lvec <- c(527,601,621,810,974,1822,2483)
#' rvec <- c(546,611,638,828,994,1850,2522)
#' mvec <- c(536,608,628,819,983,1834,2499)
#' ptype <- c("F","S","F","B","B","B","B")
#'
#' #Get accurate maxima
#' res <- acc_max(xvals = rtvec, yvals = sigvec, maxes = mvec,
#' linfs = lvec, rinfs = rvec, ptypes = ptype)
#'
#' @seealso \code{\link{dtprep}}, \code{\link{acc_inf}}
#'
#' @importFrom stats spline
acc_max <- function(inds = seq_along(xvals), xvals, yvals, maxes, linfs, rinfs, ptypes) {

  if(length(linfs) != length(rinfs)) {
    stop("Left and right inflection point index vectors must be of equal length!")
  }

  if(length(unique(lengths(list(maxes, linfs, rinfs, ptypes))))!=1) {
    stop("Lengths of 'maxes', 'linfs', 'rinfs', and 'ptypes' must be equal!")
  }

  #Create output data.frame
  acc_out <- data.frame(matrix(NA, ncol = 3, nrow = length(maxes)))
  colnames(acc_out) <- c("acc_x", "acc_y", "maxfit")

  #Match indices (element by element, so that a missing or shared inflection point does not shift the other peaks)
  matchind <- lapply(list(maxes, linfs, rinfs), function(x) match(x, inds))
  maxes <- matchind[[1]]
  linfs <- matchind[[2]]
  rinfs <- matchind[[3]]

  for(i in seq_along(maxes)) {

    #Is either boundary of the peak(s) "Round"?
    cond1 <- ptypes[i] %in% c("R","S")

    #Are any inflection points above the corresponding apex?
    cond2 <-  if(!cond1 & !any(is.na(c(linfs[i],rinfs[i],maxes[i])))) any(yvals[c(linfs[i], rinfs[i])] > yvals[maxes[i]]) else TRUE

    #Based on cond1 and cond2, select appropriate apex estimation procedure
    if(any(c(cond1,cond2))) {

      #If the peak is either a "Round" or "Shoulder", or an inflection point signal is higher than the preliminary apex signal
      #Assign the SD minimum (or Signal Maximum) as the true peak apex
      acc_out[i,c("acc_x","acc_y")] <- c(xvals[maxes[i]], yvals[maxes[i]])
      acc_out[i,"maxfit"] <- "no_fit"

    } else if(!any(c(cond1,cond2))) {

      #Else, interpolate a cubic spline through the top 5 (or 3) points by signal/height
      #Check that the inflection point width is >=5 points
      cond3 <- abs(linfs[i] - rinfs[i]) >= 5

      #If cond3 is TRUE, retrieve top 5 points by baseline-corrected signal
      if(cond3) {

        top_pts <- sort(yvals[linfs[i]:rinfs[i]], decreasing = TRUE)[1:5]
        #Only points of this peak (between its inflection points); equal values elsewhere in the data are not used
        pk_inds <- sort(linfs[i]:rinfs[i])
        top_inds <- pk_inds[yvals[pk_inds] %in% top_pts]
        cond4 <- any(top_inds %in% maxes[i])

        top_pts <- cbind.data.frame(x = xvals[top_inds], y = yvals[top_inds])

        # Remove NA values and check we have enough points for spline
        top_pts <- top_pts[complete.cases(top_pts), ]

        if(nrow(top_pts) < 2) {
          # Not enough points for spline fitting
          acc_out[i,c("acc_x","acc_y")] <- c(xvals[maxes[i]], yvals[maxes[i]])
          acc_out[i,"maxfit"] <- "no_fit"
          next
        }

        #Fit 5-point spline (with error handling)
        spline_5 <- tryCatch(
          spline(top_pts, method = "fmm", n = 100),
          error = function(e) NULL
        )

        if(is.null(spline_5)) {
          acc_out[i,c("acc_x","acc_y")] <- c(xvals[maxes[i]], yvals[maxes[i]])
          acc_out[i,"maxfit"] <- "no_fit"
          next
        }

        maxind_5 <- which.max(spline_5[["y"]])
        true_top <- sapply(spline_5, function(x) x[maxind_5])

        #Check that the x-value of the spline maximum lies within the limits of the top 5 points
        cond5a <- true_top["x"] >= min(top_pts[,"x"], na.rm = TRUE) & true_top["x"] <= max(top_pts[,"x"], na.rm = TRUE)

        #If cond5a is FALSE, attempt to fit a 3-point spline and re-assess
        if(!cond5a) {

          #Find top 3 points
          top_3 <- top_pts[order(top_pts[,"y"], decreasing = TRUE),][1:min(3, nrow(top_pts)),]
          top_3 <- top_3[order(top_3[,"x"]),]

          #Fit 3-point spline (with error handling)
          spline_3 <- tryCatch(
            spline(top_3, method = "fmm", n = 100),
            error = function(e) NULL
          )

          if(is.null(spline_3)) {
            cond5b <- FALSE
          } else {
            maxind_3 <- which.max(spline_3[["y"]])
            true_top <- sapply(spline_3, function(x) x[maxind_3])

            #Check that the x-value of the spline maximum lies within the limits of the top 3 points
            cond5b <- true_top["x"] >= min(top_3[,"x"], na.rm = TRUE) & true_top["x"] <= max(top_3[,"x"], na.rm = TRUE)
          }

        } else cond5b <- FALSE

        #The fitted apex must stay at the data: at most 5% above the highest point used for the fit and at most
        #one sampling interval away from it (the interpolating spline can overshoot); otherwise the detected apex is used
        hp <- which.max(top_pts[,"y"])
        dx_pk <- stats::median(diff(xvals[pk_inds]), na.rm = TRUE)
        cond6 <- isTRUE(true_top["y"] - top_pts[hp,"y"] <= 0.05*abs(top_pts[hp,"y"])) &&
          isTRUE(abs(true_top["x"] - top_pts[hp,"x"]) <= dx_pk*(1 + 1e-8))

        #Finally, assign the true maximum to each peak
        if(cond4 & (cond5a | cond5b) & cond6) {

          acc_out[i,c("acc_x", "acc_y")] <- true_top
          acc_out[i,"maxfit"] <- if(cond5a) "5_point" else if(cond5b) "3_point"

        } else {
          acc_out[i,c("acc_x","acc_y")] <- c(xvals[maxes[i]], yvals[maxes[i]])
          acc_out[i,"maxfit"] <- "no_fit"
        }

      } else {
        #Narrow peak (inflection points fewer than 5 points apart): a Gaussian through the highest point of the peak and its two
        #neighbours (a parabola through the logarithms of the three signal values), which is exact on a Gaussian top. It is used when
        #all three values are positive, the middle one is the highest and the fitted apex is at most 10% above it (within half a
        #sampling interval of it by construction); otherwise the detected apex is kept
        acc_out[i,c("acc_x", "acc_y")] <- c(xvals[maxes[i]], yvals[maxes[i]])
        acc_out[i,"maxfit"] <- "no_fit"
        pk_inds <- sort(linfs[i]:rinfs[i])
        m <- pk_inds[which.max(yvals[pk_inds])]
        if(length(m) == 1 && m > 1 && m < length(yvals)) {
          x3 <- xvals[(m - 1):(m + 1)]; y3 <- yvals[(m - 1):(m + 1)]
          if(all(is.finite(c(x3, y3))) && all(y3 > 0) && y3[2] >= max(y3[c(1, 3)]) && all(diff(x3) > 0) && all(diff(inds[(m - 1):(m + 1)]) == 1)) {
            l3 <- log(y3)
            dnm <- (x3[1] - x3[2])*(x3[1] - x3[3])*(x3[2] - x3[3])
            qa <- (x3[3]*(l3[2] - l3[1]) + x3[2]*(l3[1] - l3[3]) + x3[1]*(l3[3] - l3[2]))/dnm
            qb <- (x3[3]^2*(l3[1] - l3[2]) + x3[2]^2*(l3[3] - l3[1]) + x3[1]^2*(l3[2] - l3[3]))/dnm
            qc <- (x3[2]*x3[3]*(x3[2] - x3[3])*l3[1] + x3[3]*x3[1]*(x3[3] - x3[1])*l3[2] + x3[1]*x3[2]*(x3[1] - x3[2])*l3[3])/dnm
            if(is.finite(qa) && qa < 0) {
              xv <- -qb/(2*qa); yv <- exp(qc - qb^2/(4*qa))
              if(is.finite(yv) && xv >= x3[1] && xv <= x3[3] && yv <= 1.1*y3[2]) {
                acc_out[i,c("acc_x", "acc_y")] <- c(xv, yv)
                acc_out[i,"maxfit"] <- "3_point_gauss"
              }
            }
          }
        }
      }
    }
  }
  return(acc_out)
}
