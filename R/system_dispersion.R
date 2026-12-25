#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Extra-column (system) volume and variance of an instrument, from a run with a union in place of the column
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Extra-column volume and variance of an HPLC instrument
#'
#' @description Measures the instrument's own band broadening from a chromatogram run with a zero-dead-volume union in
#' place of the column: the first moment of the peak gives the extra-column volume (the delay from the injector to the
#' detector) and its second central moment the extra-column variance. Give both to \code{\link{chrom_tplate}}
#' (\code{ec_vol}, \code{ec_var}) to obtain plate numbers corrected for the instrument (\code{Nc_<method>}).
#'
#' @param input The output of \code{\link{chrom_detect}} for the union run.
#' @param flow The flow rate of the union run (mL/min, greater than zero).
#' @param peak The peak to use: \code{"largest"} (default, the highest peak) or its index in \code{input}.
#' @param crit_w The critical width for the peak baseline, as for \code{\link{chrom_tplate}} (default \code{"auto"}).
#'
#' @return A one-row \code{data.frame}: \code{peak} (index), \code{flow} (mL/min), \code{ec_vol} (extra-column volume, µL),
#' \code{ec_var} (extra-column variance, µL^2, from the second moment), \code{sigma} (its square root, µL) and
#' \code{ec_var_w50} (the variance a Gaussian peak of the same width at half height would have, µL^2, for comparison: a
#' union peak tails, so its moment variance is larger).
#'
#' @details Measure at the flow rate of the column test, with the injection volume, tubing, detector cell and detector
#' settings (time constant, sampling rate) of the column test, and a small unretained probe (e.g. uracil or thiourea in
#' the mobile phase). Inject a few times and use the mean. The variance depends somewhat on the flow rate: measure again
#' for another flow rate. Variances add, so the column's own variance is the peak's minus the instrument's
#' (see \code{\link{chrom_tplate}}).
#'
#' @references
#' Gritti, F., Guiochon, G. (2011), 'Accurate measurements of peak variances: importance of this accuracy in the
#' determination of the true corrected plate heights of chromatographic columns', \emph{Journal of Chromatography A}
#' \strong{1218}, pp. 4452-4461.
#'
#' @seealso \code{\link{chrom_tplate}}
#' @export
#'
#' @examples
#' \dontrun{
#' det <- chrom_detect(union_run)
#' sd <- lcqc_system_dispersion(det, flow = 0.4)
#' chrom_tplate(det_column, method = c("USP", "MOM"), ec_vol = sd$ec_vol, ec_var = sd$ec_var, flow = 0.4)
#' }
lcqc_system_dispersion <- function(input, flow, peak = "largest", crit_w = "auto") {
  input <- chkdt(input)
  if (missing(flow) || length(flow) != 1 || !isTRUE(flow > 0)) stop("'flow' must be the flow rate of the union run (mL/min, greater than zero)!")
  d <- dtprep(input, crit_w = crit_w)
  acc <- d[["acc_tops"]]
  pklst <- d[["peak_list"]]
  if (!length(pklst)) stop("No peak was found in the union run!")
  i <- if (identical(peak, "largest")) which.max(acc[, "sig_max"]) else as.integer(peak)
  if (length(i) != 1 || is.na(i) || i < 1 || i > length(pklst)) stop("'peak' must be \"largest\" or the index of a peak in 'input'!")
  mom <- .peak_moments(pklst[[i]])
  if (anyNA(mom)) stop("The union peak has no usable area or width.")
  f <- flow * 1000 #(uL/min)
  hw <- peak_hw(pklst[[i]], accmax = c(acc[i, "rt_max"], acc[i, "sig_max"]), frac = 0.5, resolved = TRUE, slnt = TRUE)
  w50 <- hw[1, "W"]
  data.frame(peak = i, flow = flow, ec_vol = mom[1] * f, ec_var = mom[2] * f^2, sigma = sqrt(mom[2]) * f,
             ec_var_w50 = if (isTRUE(w50 > 0)) (w50 / sqrt(8 * log(2)) * f)^2 else NA_real_)
}
