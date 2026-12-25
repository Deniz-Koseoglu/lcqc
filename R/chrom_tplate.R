#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculate Theoretical Plate Number, Height Equivalent to a Theoretical Plate (HETP), Reduced Plate Height h, and/or Separation Impedance E
#USP/EP/JP half-height (harmonized), tangent (pre-2022 USP), Area Height, and EMG (Exponentially-Modified Gaussian) methods included
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Number of Theoretical Plates and related metrics for LC columns
#'
#' @description Calculates the theoretical plate number \emph{N}, Height Equivalent to a Theoretical Plate (HETP),
#' reduced plate height \emph{h}, and separation impedance \emph{E} using various methods such as the harmonized pharmacopoeial
#' half-height width (USP, the same as EP and JP), the tangent width of the USP before 2022 (TAN), 5-sigma (S5), Area-Height (AH),
#' and Exponentially-Modified Gaussian (EMG). See \strong{Details} for further information.
#'
#' @param input The output of function \code{\link{chrom_detect}}.
#' @param method The method(s) to use for the calculation of \emph{N}. One or more of: the harmonized USP/EP/JP half-height width
#' (\code{"USP"}), the tangent width of the USP before 2022 (\code{"TAN"}), full-width (\code{"FW"}), 5-sigma (\code{"S5"}),
#' inflection point width (\code{"inf"}), Area-Height (\code{"AH"}), Exponentially-Modified Gaussian (\code{"EMG"}), or \code{"all"}
#' (default: all of these). \code{"EP"} is also accepted: it is the same half-height equation as \code{"USP"} (column \code{N_EP}),
#' and is not part of \code{"all"}. \code{"MOM"} (statistical moments of the peak) is chosen by name: it is not part of \code{"all"}. Up to \pkg{lcqc} 1.1, \code{"USP"} was the tangent width method now called \code{"TAN"}.
#' @param pa \strong{Optional} \code{numeric} vector of peak areas of length equal to the examined number of peaks. Required if \code{method}
#' includes \code{"AH"}. A peak whose area is missing (\code{NA}), not finite, zero or negative gets \code{NA} for the AH values.
#' @param ph,prt \strong{Optional} \code{numeric} vectors of peak heights and retention times for the AH method, given like \code{pa}
#' (e.g. columns \code{"pk_ht"} and \code{"acc_apex_rt"} of the \code{integ_res} output of \code{\link{chrom_skim}}, which for a skimmed
#' child peak are measured above its skim, like its area). Missing values (\code{NA}, the default) use the height and retention time
#' above the group baseline. A peak whose height is zero or negative gets \code{NA} for the AH values.
#' @param len \strong{Optional} \code{numeric} column length (in mm). Defaults to \code{NA}. Required for calculation of HETP.
#' @param dp \strong{Optional} \code{numeric} column stationary phase particle diameter (in µm). Required alongside \code{len} for
#' calculation of reduced plate height \emph{h}.
#' @param show_widths A \code{logical} specifying whether the various peak half-widths at specific heights required for the
#' calculations are included in the results (\code{TRUE} by default).
#' @param crit_w The critical width parameter to use for baseline calculation via FastChrom (\code{\link{fastchrom_bline}}).
#' Defaults to \code{"auto"} or can be set manually as a \code{numeric} (usually equal to the minimum peak width at half height).
#' @param which_peaks Selects specific peaks from \code{input} to process. Either \code{"all"} (default) or a \code{numeric} vector
#' of peak indices included in \code{input}. All peaks are used for the peak baselines; only the chosen peaks are reported (and must elute after \code{t0}).
#' The areas in \code{pa} are given for all peaks (\code{NA} for peaks that are not chosen).
#' @param deltap \strong{Optional} back pressure observed for the column with a specific mobile phase (in \strong{bar}). Required for calculation of
#' separation impedance \emph{E} (see \strong{Details}).
#' @param visc \strong{Optional} dynamic viscosity of the mobile phase (in \strong{mPas}). May be calculated by \code{\link{chrom_visc}}.
#' Required for calculation of separation impedance \emph{E} (see \strong{Details}).
#' @param t0 \strong{Optional} dead time of the column, i.e. breakthrough time (greater than zero). Either given in \strong{minutes} if \code{t0_mode} is \code{"manual"},
#' or given as the index of a peak in \code{input} if \code{t0_mode} is \code{"peak"} (default). Required for calculation of separation
#' impedance \emph{E} (see \strong{Details}).
#' @param t0_mode The mode to use for calculation of dead time. One of: \code{"peak"} or \code{"manual"}, where \emph{t0} is taken
#' directly as the time of specified peak maximum or given manually in minutes, respectively. The calculation stops if any peak
#' elutes before \emph{t0}. Peak retention times are the accurate (fitted) apex times of \code{\link{dtprep}}; in \code{"peak"} mode
#' \emph{t0} is taken on the same basis, so the dead-time peak itself never counts as eluting before \emph{t0}. A manual \emph{t0}
#' equal to the raw apex time of a peak may lie slightly after that peak's accurate apex.
#' @param imped_met A \code{character} vector specifying which method(s) to use for calculation of Separation Impedance \emph{E}.
#' One \strong{or more} of: \code{"all"} (default), \code{"indiv"} and/or \code{"univ"}. See \strong{Details}.
#' @param ec_vol,ec_var \strong{Optional} extra-column (system) volume (in µL) and extra-column variance (in µL^2) of the instrument,
#' as \code{\link{lcqc_system_dispersion}} measures them with a zero-dead-volume union in place of the column. With \code{ec_var}
#' (and \code{flow}), the plate numbers corrected for the instrument's band broadening are added as \code{Nc_<method>}
#' (see \strong{Details}); \code{ec_vol} (default \code{NA}: none) is the delay the instrument adds to every retention time.
#' @param flow The flow rate (mL/min) at which the peaks were measured. Required with \code{ec_var} or \code{ec_vol}.
#' @param tg \strong{Optional} gradient time (in minutes): the gradient peak capacity of the reported peaks is then calculated
#' (element \code{pcap} of the output; see \strong{Details}), and their width at half height \code{W50} is kept in the results
#' even when \code{show_widths} is \code{FALSE}.
#'
#' @return A named \code{list} containing the \code{data.frame} of results for each examined peak (\code{results}),
#' a \code{character} string of various information about the results (\code{information}), and the function call (\code{call});
#' with \code{tg}, also the peak capacity \code{pcap} (a one-row \code{data.frame}: \code{tg}, the mean peak width \code{w}
#' (\eqn{4\sigma}, min), the number of peaks \code{n} and the peak capacity \code{pcap}).
#' The results hold the group and peak numbers, the peak widths (\code{W044}, \code{W10}, \code{W13}, \code{W50}, \code{W60}, at
#' 4.4, 10, 13.4, 50 and 60.7% of peak height, and the tangent width \code{Wtan}) and leading/trailing half-widths (\code{A...}, \code{B...}) when \code{show_widths}
#' is \code{TRUE}, the plate numbers \code{N_<method>}, and, when the required inputs are given, \code{HETP_<method>} (in the units
#' of \code{len}), \code{h_<method>}, \code{E_<method>} (\code{"indiv"}) and \code{E} (\code{"univ"}). A degenerate peak (zero height
#' or width, or no usable area for \code{"AH"}) gets \code{NA} instead of a plate number, as does a peak without a tangent width
#' for \code{"TAN"} (the \code{information} names these peaks and the reason). With \code{ec_var}, the corrected plate numbers
#' \code{Nc_<method>}: \code{NA} for a peak when the instrument makes up 90% or more of its variance (the difference is then
#' mostly noise).
#'
#' @export
#'
#' @details
#' The number of theoretical plates \eqn{N} is a widely-used column performance index where a higher number of theoretical plates
#' represents better column efficiency. Several methods of calculation are implemented in \pkg{lcqc}.
#' The \strong{USP} method is the plate number of the harmonized chromatography chapters of the United States, European and Japanese
#' Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46 and JP 2.00, official since December 2022): the peak width at half height
#' \eqn{W_{50}} with retention time \eqn{t_R}, and the coefficient 5.54 as the pharmacopoeias give it (the exact Gaussian value
#' is \eqn{8\ln 2 = 5.545}{8 ln 2 = 5.545}). The \strong{EP} method is the same equation and gives the same values.
#' \deqn{N_{USP} = N_{EP} = 5.54(t_R/W_{50})^2}
#' The \strong{tangent} (TAN) method is the plate number of the USP before harmonization (the 'USP plate count' of older
#' chromatography data systems, and the \code{"USP"} method of \pkg{lcqc} up to version 1.1). It uses the tangent width \eqn{W_{tan}}:
#' the distance between the points where the tangents drawn through the two inflection points of the peak meet its baseline.
#' Each inflection point is found on the baseline-corrected signal as the steepest point of its side of the peak (between the apex
#' and 5% of peak height, or the end of a fused peak), and the tangent's position and slope come from a local cubic fit there; the
#' baseline is the one under the peak (the straight start-end line of a baseline-resolved peak, the common baseline of a group of
#' fused peaks). A peak without an inflection point on a side (e.g. a shoulder riding on the flank of another peak), or whose
#' tangents do not slope down to the baseline, gets \code{NA} (method \code{"TAN"}).
#' \deqn{N_{TAN} = 16(t_R/W_{tan})^2}
#' The \strong{full-width} (FW) method uses the same equation with the width \eqn{W_b} at \strong{13.4% peak height}, where a
#' Gaussian peak is \eqn{4\sigma} wide, as wide as its tangent width. This holds only for Gaussian peaks: a tailing peak is wider
#' at 13.4% height than its tangent width, so \eqn{N_{FW}} is lower than \eqn{N_{TAN}} (for an exponentially-modified Gaussian
#' peak by about 10% when the exponential time constant equals \eqn{\sigma}, and by about 27% when it is \eqn{2\sigma}).
#' \deqn{N_{FW} = 16(t_R/W_b)^2}
#' The \strong{5-sigma} method utilises the fact that a perfectly Gaussian peak is exactly 5-sigma (i.e. 5 standard deviations)
#' wide at a 4.4% height (Bidlingmeyer & Warren Jr., 1984; Villalon, 2023) and uses the 5-sigma measure to determine width.
#' This helps cope with tailing often encountered in chromatography, which distorts the peak from its Gaussian shape.
#' \deqn{N_{5\sigma} = 25(t_R/W_{5\sigma})^2}
#' An alternative equation uses the theoretical Gaussian inflection point width (\eqn{2\sigma}) at ca. 60.7% peak height.
#' \deqn{N_{inf} = 4(t_R/w_{60.7})^2}
#' True to its name, the Area-Height (AH) method utilizes peak area \eqn{A} and height \eqn{H} to calculate \eqn{N}.
#' \deqn{N_{AH} = 2\pi(t_RH/A)^2}
#' \eqn{A}, \eqn{H} and \eqn{t_R} should come from the same baseline: for a child peak skimmed off its parent by \code{\link{chrom_skim}},
#' pass the heights and retention times measured above the skim in \code{ph} and \code{prt} together with its areas in \code{pa}.
#' All of the above methods are based on a true Gaussian peak shape, which is almost never encountered in practical chromatography.
#' Tailing and (less prevalent) fronting phenomena distort the peak shape and cause errors in calculation. A simple equation that
#' results in "approximately accurate" (Meyer, 2010) values of \eqn{N} and based on the Exponentially-Modified Gaussian (EMG) model
#' was proposed by Foley & Dorsey (1983). The equation uses the peak width (\eqn{W_{10}}) and half-widths at 10% height
#' (\eqn{b} and \eqn{a} for trailing and leading width, respectively). The number of theoretical plates obtained via this equation
#' is usually lower than that from other methods.
#' \deqn{N_{EMG} = (41.7(t_R/W_{10})^2)/(b/a + 1.25)}
#' The \strong{moments} (MOM) method needs no assumption about the peak shape: it uses the first moment (the centroid \eqn{M_1})
#' and the second central moment (the variance \eqn{M_2}) of the baseline-corrected peak between its start and end (for fused peaks,
#' between its drop lines), so a tailing peak gets its true, lower plate number. Moments are sensitive to noise and to where a peak
#' is cut off: use them on well-resolved peaks with a good signal-to-noise ratio.
#' \deqn{N_{MOM} = M_1^2/M_2}
#' \strong{Extra-column band broadening.} The injector, tubing and detector cell broaden every peak. Variances add, so the column's
#' own plate number is obtained by subtracting the instrument's variance \eqn{\sigma^2_{ec}} (measured with a zero-dead-volume
#' union in place of the column, \code{\link{lcqc_system_dispersion}}; in µL^2, converted to min^2 with the flow rate \eqn{F}) and
#' its delay \eqn{t_{ec} = V_{ec}/F}:
#' \deqn{N_c = (t_R - t_{ec})^2/(t_R^2/N - \sigma^2_{ec})}
#' where \eqn{t_R^2/N} is the peak's variance as each method measures it (for MOM: \eqn{N_c = (M_1 - t_{ec})^2/(M_2 - \sigma^2_{ec})}). The
#' subtraction is exact for moments and an approximation (a Gaussian-equivalent variance) for the width-based methods. It matters
#' most for short, narrow-bore columns packed with small particles, whose peaks are only a few µL wide.
#' \strong{Peak capacity.} For a gradient run (gradient time \eqn{t_g}), the peak capacity is the number of peaks that fit into
#' the gradient side by side at unit resolution: \deqn{n_c = 1 + t_g/\bar{w}} where \eqn{\bar{w}} is the mean \eqn{4\sigma} width
#' of the reported peaks, from their width at half height (\eqn{4\sigma = 1.699 W_{50}}, Neue 2005).#' Also calculated is the plate height, also known as Height Equivalent to a Theoretical Plate (HETP): the distance (in mm, the unit
#' of \code{len}) over which chromatographic equilibrium is achieved. This is simply related to \eqn{N} and column length \eqn{L} by:
#' \deqn{HETP = L/N}
#' From HETP, the reduced plate height \eqn{h} may also be calculated provided the average particle size of the stationary phase
#' \eqn{d_p} (in µm) is known; \eqn{h} is a dimensionless parameter and may be used to compare columns of different length
#' and particle size more easily. Values of \eqn{h} should be in range of \strong{2 to 5 (lower is better)}. For example, at a value
#' of 3, complete chromatographic equilibrium is obtained over 3 layers of stationary phase (Meyer, 2010).
#' \deqn{h = HETP/d_p}
#' (with HETP and \eqn{d_p} in the same unit; \pkg{lcqc} converts \eqn{d_p} from µm to mm).
#' Finally, Separation Impedance \eqn{E} is a measure of column "quality" (efficiency) that incorporates back pressure (\eqn{\Delta p}),
#' number of theoretical plates, dynamic viscosity of the mobile phase (\eqn{\eta}, in mPas), and breakthrough time.
#' \eqn{E} is dimensionless and \strong{lower values are better}: about 2000 is reached by very well-packed columns, while values
#' far above 10000 indicate a poor column.
#' In \pkg{lcqc}, \eqn{E} may either be calculated separately for each individual value of \eqn{N} (much like \eqn{HETP} and \eqn{h})
#' when \code{imped_met} includes \code{"indiv"}. In this case, the following equation is used:
#' \deqn{E = (\Delta p t_0)/(N^2\eta)}
#' Additionally, a universal equation based on the half-height width (the equation above with \eqn{N = 5.54(t_R/W_{50})^2}) is used
#' when \code{imped_met} includes \code{"univ"}:
#' \deqn{E = (10^8/5.54^2)\times(\Delta p t_0/\eta)\times(W_{50}/t_R)^4}
#' Here \eqn{\Delta p} is in bar, \eqn{t_0} in seconds and \eqn{\eta} in mPas; the factor \eqn{10^8} converts mPas to bar s.
#' \code{imped_met = "all"} (default) calculates both.
#'
#' @references
#' Bidlingmeyer, B.A., Warren, F.V.Jr. (1984), 'Column Efficiency Measurement', \emph{Analytical Chemistry} \strong{56} (14), pp. 1583A-1596A, DOI: \url{https://www.doi.org/10.1021/ac00278a002}.
#'
#' Foley, J.P., Dorsey, J.G. (1983), 'Equations for calculation of chromatographic figures of merit for ideal and skewed peaks', \emph{Analytical Chemistry} \strong{55} (4), pp. 730-737, DOI: \url{https://www.doi.org/10.1021/ac00255a033}.
#'
#' Ishizuka, N., Kobayashi, H., Minakuchi, H., Nakahishi, K., Hirao, K., Hosoya, K., Ikegami, T., Tanaka, N. (2002), 'Monolithic silica columns for high-efficiency separations by high-performance liquid chromatography', \emph{Journal of Chromatography A} \strong{960}, pp. 85-96, DOI: \url{https://doi.org/10.1016/S0021-9673(01)01580-1}.
#'
#' Jarmalavičienė, R., Kornyšova, O., Westerlund, D., Maruška, A. (2003), 'Non-particulate (continuous bed or monolithic) restricted-access reversed-phase media for sample clean-up and separation by capillary-format liquid chromatography', \emph{Analytical and Bioanalytical Chemistry} \strong{377} (5), pp. 902-908, DOI: \url{https://www.doi.org/10.1007/s00216-003-2244-z}.
#'
#' Meyer, V.R. (2010), \emph{Practical High-Performance Liquid Chromatography}, John Wiley & Sons, Chichester, United Kingdom.

#' Neue, U.D. (2005), 'Theory of peak capacity in gradient elution', \emph{Journal of Chromatography A} \strong{1079}, pp. 153-161, DOI: \url{https://doi.org/10.1016/j.chroma.2005.03.008}.

#' The United States Pharmacopeial Convention (2022), \emph{<621> Chromatography} (harmonized text, official 1 December 2022), available at:
#' \url{https://www.usp.org/harmonization-standards/pdg/excipients/chromatography} (accessed 24.04.2024).
#'
#' European Directorate for the Quality of Medicines & HealthCare (2023), \emph{European Pharmacopoeia 11.0, 2.2.46 Chromatographic separation techniques}.
#'
#' Villalon, G.C. (2023), 'Characterization of Chromatographic Peaks with Excel', \emph{Journal of Chemical Education} \strong{100}, pp. 928-932, DOI: \url{https://doi.org/10.1021/acs.jchemed.2c00588}.
#'
#' @examples
#' \dontrun{
#' #Get main data and peak areas
#' dt <- lcqc:::wf_detpeaks
#' pas <- lcqc:::wf_ints$integ_res$pa
#' phs <- lcqc:::wf_ints$integ_res$pk_ht
#' prts <- lcqc:::wf_ints$integ_res$acc_apex_rt
#'
#' #Theoretical plates only
#' res <- chrom_tplate(dt, method = c("S5","EP", "EMG"))
#'
#' #With AH method (heights and apex times as integrated), HETP, and h
#' res2 <- chrom_tplate(dt, method = "AH", pa = pas, ph = phs, prt = prts, len = 150, dp = 5)
#'
#' #With Separation Impedance E
#' res3 <- chrom_tplate(dt, method = "AH", pa = pas, ph = phs, prt = prts,
#'                      len = 150, dp = 5, visc = 0.5264825, t0 = 0.25,
#'                      t0_mode = "manual", deltap = 85, imped_met = "all")
#' }
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{chrom_visc}}
chrom_tplate <- function(input, method = "all", pa = NA, len = NA, dp = NA, show_widths = TRUE, crit_w = "auto", which_peaks = "all",
                         deltap = NA, visc = NA, t0 = NA, t0_mode = "peak", imped_met = "all", ph = NA, prt = NA,
                         ec_vol = NA, ec_var = NA, flow = NA, tg = NA) {
  #Perform checks
  input <- chkdt(input)

  if(!any(c("all", "indiv","univ") %in% imped_met)) stop("Argument 'imped_met' must be one of: 'all', 'indiv' or 'univ'!")
  if(any(imped_met %in% "all")) imped_met <- c("indiv","univ")
  metacc <- c("all", "USP", "TAN", "FW", "S5", "EP", "inf", "AH", "EMG", "MOM")
  if(!any(metacc %in% method)) stop(paste0("Method must be one or more of: ", paste0("'", metacc, "'", collapse = ", "), "!"))
  #('EP' is the same equation as 'USP', 'MOM' is chosen by name: neither is part of 'all')
  if(any(method %in% "all")) method <- unique(c(metacc[!metacc %in% c("all", "EP", "MOM")], method[method %in% c("EP", "MOM")]))
  #(the extra-column correction and the peak capacity)
  num1 <- function(x) length(x) == 1 && !is.na(x)
  if((num1(ec_var) || num1(ec_vol)) && !isTRUE(flow > 0)) stop("The extra-column correction ('ec_var', 'ec_vol') needs the flow rate ('flow', mL/min, greater than zero)!")
  if(num1(ec_var) && !isTRUE(ec_var >= 0)) stop("The extra-column variance ('ec_var', uL^2) must not be negative!")
  if(num1(ec_vol) && !isTRUE(ec_vol >= 0)) stop("The extra-column volume ('ec_vol', uL) must not be negative!")
  if(num1(tg) && !isTRUE(tg > 0)) stop("The gradient time ('tg', min) must be greater than zero!")
  ec_on <- num1(ec_var)
  s2ec <- if(ec_on) ec_var/(flow*1000)^2 else NA #(uL^2 -> min^2 at the flow rate in uL/min)
  tec <- if(ec_on && num1(ec_vol)) ec_vol/(flow*1000) else 0 #(uL -> min)
  if(any(method %in% "AH") & all(is.na(pa))) stop("Peak Areas ('pa') must be provided if method 'AH' is selected!")
  if(!all(is.na(pa)) & length(pa)!=nrow(input[["Peak_Extents"]])) stop("If a vector of peak areas ('pa') is provided, its length must equal the number of peaks!")
  if((!all(is.na(ph)) & length(ph)!=nrow(input[["Peak_Extents"]])) | (!all(is.na(prt)) & length(prt)!=nrow(input[["Peak_Extents"]]))) stop("If peak heights ('ph') or retention times ('prt') are provided, their length must equal the number of peaks!")
  if(is.numeric(which_peaks)) {
    if(max(which_peaks)>nrow(input[["Peak_Extents"]])) stop("At least one of the chosen peak indices exceeds the number of peaks in the input data!")
  }

  #Generate function call
  cl_rec <- match.call()

  #Retrieve data for calculation of Theoretical Plate Number
  #Pre-process input data
  input <- dtprep(input, crit_w = crit_w)

  #Unpack input data
  acc <- input[["acc_tops"]]
  ptypes <- input[["type_df"]][["maxes"]][,"ptype"] #Peak types
  pklst <- input[["peak_list"]]

  #Additional checks
  if(!is.na(t0)) {
    if(!all(t0_mode %in% c("peak", "manual"))) stop("Argument 't0_mode' must be one of 'peak' or 'manual'!")
    if(t0%%1!=0 & t0_mode=="peak") stop("When 't0_mode' is set to 'peak', 't0' must be an integer!")
    else if(t0_mode=="peak" & (t0 > nrow(acc) | t0 < 1)) stop("The peak ID identifying t0 is outside of the input data range!")
    t_bckp <- t0
    if(t0_mode == "peak") t0 <- acc[t0,"rt_max"]
    if(!isTRUE(t0 > 0)) .detect_stop("The dead time (t0) must be greater than zero.")
    #(only the peaks chosen in 'which_peaks' must elute after t0)
    if(any(acc[if(is.numeric(which_peaks)) which_peaks else seq_len(nrow(acc)),"rt_max"] < t0, na.rm = TRUE)) stop("At least one of the peaks elutes before t0!")

    #Convert t0 to seconds
    t0 <- t0*60
  }

  #Output list
  output <- list()
  tan_na <- list(noinf = c(), tangent = c()) #Peaks without a tangent width, by reason
  #outdf <- as.data.frame(matrix(NA, nrow = length(ptypes), ncol = 2))
  #outdf[,c("group","peak")] <- acc[,c("group","peak")]

  for(i in seq_along(pklst)) {

    #Retrieve accurate peak maximum and corresponding retention time
    tr <- acc[i,"rt_max"]
    H <- acc[i,"sig_max"]
    #(the AH method uses the height and retention time given with the areas, e.g. above the skim of a skimmed child peak)
    H_ah <- if(isTRUE(is.finite(ph[i]))) ph[i] else H
    tr_ah <- if(isTRUE(is.finite(prt[i]))) prt[i] else tr

    #Calculate peak half-widths
    hws <- peak_hw(pklst[[i]], accmax = c(tr, H), frac = c(0.044, 0.10, 0.134, 0.50, 0.607), resolved = if(!is.na(ptypes[i]) & ptypes[i]=="B") TRUE else FALSE, slnt = TRUE)

    #Retrieve peak widths and half-widths
    W044 <- hws[1,"W"]
    W10 <- hws[2,"W"]
    W13 <- hws[3,"W"]
    W50 <- hws[4,"W"]
    W60 <- hws[5,"W"]
    #Tangent width: between the baseline intercepts of the tangents through the inflection points
    Wtan <- .tan_width(pklst[[i]], tr, H, acc[i,"rt_linf"], acc[i,"rt_rinf"])
    if(!is.null(attr(Wtan, "reason"))) tan_na[[attr(Wtan, "reason")]] <- c(tan_na[[attr(Wtan, "reason")]], i)
    A044 <- hws[1,"A"]
    B044 <- hws[1,"B"]
    A10 <- hws[2,"A"]
    B10 <- hws[2,"B"]
    A13 <- hws[3,"A"]
    B13 <- hws[3,"B"]
    A50 <- hws[4,"A"]
    B50 <- hws[4,"B"]
    A60 <- hws[5,"A"]
    B60 <- hws[5,"B"]

    #Output vector for peak i
    ns <- c()

    #Add calculated widths if show_widths == TRUE
    if(show_widths) ns[c("W044", "W10", "W13", "W50", "W60", "Wtan", "A044", "B044", "A10", "B10", "A13", "B13", "A50", "B50", "A60", "B60")] <-
      c(W044, W10, W13, W50, W60, as.numeric(Wtan), A044, B044, A10, B10, A13, B13, A50, B50, A60, B60)

    #Statistical moments of the baseline-corrected peak (centroid and variance, in min and min^2)
    mom <- if("MOM" %in% method) .peak_moments(pklst[[i]]) else c(NA, NA)

    for(j in method) {
      #Calculate N values
      ns[paste0("N_",j)] <- n_temp <-
        if(j %in% c("USP", "EP")) 5.54*(tr/W50)^2 #(harmonized USP <621> / Ph. Eur. 2.2.46 / JP 2.00, with their coefficient)
        else if(j=="TAN") 16*(tr/as.numeric(Wtan))^2
        else if(j=="FW") 16*(tr/W13)^2
        else if(j=="S5") 25*(tr/W044)^2
      else if(j=="inf") 4*(tr/W60)^2
      else if(j=="AH") { if(isTRUE(is.finite(pa[i]) && pa[i] > 0 && H_ah > 0)) 2*pi*((tr_ah*H_ah/pa[i]))^2 else NA } #(no usable area or height: NA, not Inf)
      else if(j=="EMG") 41.7*((tr/W10)^2/((B10/A10)+1.25))
      else if(j=="MOM") mom[1]^2/mom[2]
      #A degenerate peak (zero height or width) has no usable plate number: NA, not 0 or Inf
      if(!isTRUE(is.finite(n_temp) && n_temp > 0)) ns[paste0("N_",j)] <- NA
    }

    #Plate numbers corrected for the instrument's band broadening (variances add: the peak's variance minus the instrument's)
    if(ec_on) for(j in method) {
      nj <- ns[paste0("N_",j)]
      num <- if(j=="MOM") mom[1] - tec else tr - tec
      vj <- if(j=="MOM") mom[2] else tr^2/nj
      den <- vj - s2ec
      #(NA when the instrument makes up 90% or more of the peak's variance: the difference is then mostly noise)
      ns[paste0("Nc_",j)] <- if(isTRUE(is.finite(nj) && is.finite(den) && den >= 0.1*vj && num > 0)) num^2/den else NA
    }
    #(the peak capacity needs the width at half height)
    if(num1(tg) && !show_widths) ns["W50"] <- W50

    #If requisite values are provided, calculate HETP and reduced plate height
    for(j in method) {
      if(!is.na(len)) ns[paste0("HETP_",j)] <- h_temp <- len/ns[paste0("N_",j)] #USP RECOMMENDS 'len' in MICROMETERS HERE!
      if(!any(is.na(c(len, dp)))) ns[paste0("h_",j)] <- h_temp/(dp/1000)
    }

    #If requisite variables are provided, calculate Separation Impedance E
    if(!any(is.na(c(deltap, visc, t0)))) {
      if(any(imped_met %in% "indiv")) {
        #deltap_E <- deltap*1.01971621 #Convert from bar to kg/cm^2
        #visc_E <- visc/1000000*10.1971621 #Convert from mPas to kg/cm^2s
        visc_E <- visc/10^8 #Convert from mPa-s to bar-s
        for(j in method) {
          ns[paste0("E_",j)] <- (deltap*t0)/((ns[paste0("N_",j)]^2)*visc_E) #Pressure in kg cm^-2, t0 in seconds, visc in kg cm^-2 s
        }
      }
      if(any(imped_met %in% "univ")) {
        ns["E"] <- (10^8/5.54^2)*((deltap*t0)/visc)*(W50/tr)^4
      }
    }
    output[[paste0("peak_",i)]] <- c(acc[i,c("group","peak")], ns)
  }

  #output data.frame
  output <- Reduce(rbind.data.frame, output)
  if(is.list(output)) output <- as.data.frame(output) #For cases where only one peak is present!

  #Compile information about function
  metnms <- c(USP = "USP/EP/JP Half-Height Width", TAN = "Tangent Width (USP before 2022)", FW = "Full Width", S5 = "5-sigma", EP = "European Pharmacopoeia Half-Height Width", inf = "Inflection Point", AH = "Area-Height", EMG = "Exponentially-Modified Gaussian", MOM = "Statistical Moments")
  parnms <- c(len = "Column Length", dp = "Particle Size", deltap = "Back Pressure", visc = "Dynamic Viscosity")
  parlst <- setNames(c(len, dp, deltap, round(visc,3)), names(parnms))
  parunits <- setNames(c("mm", "microns", "bar", "mPas"), names(parnms))
  parlst <- parlst[!is.na(parlst)]
  t0_state <- if(!is.na(t0)) paste0("\nDead time was equal to ", ifelse(t0_mode=="peak", paste0("the retention time of peak ", round(t_bckp,3), " (", round(t0/60,3), " min)"), paste0(round(t0/60,3), " min")),".") else "\nDead time was not determined/provided."
  add_state <- if(length(parlst)>0) paste0("\nThe following additional parameters were provided: ", paste0(parnms[names(parlst)], " (", parlst, " ", parunits[names(parlst)], ")", collapse = ", "), ".") else ""
  information <- paste0("Theoretical Plate number calculation was attempted for ", ifelse(is.numeric(which_peaks), paste0(length(which_peaks), " out of "), "all of "), length(pklst), " peaks.",
                        "\nThe following methods were used: ", paste0(metnms[method], " (", method, ")", collapse = ", "),".",
                        t0_state,
                        add_state,
                        ifelse(is.numeric(pa), " Peak areas were also provided.", ""),
                        ifelse(!any(is.na(c(len,dp))), "\nHeight Equivalents to a Theoretical Plate (HETP) and reduced plate heights (h) were calculated.", ""),
                        ifelse(!any(is.na(c(deltap, visc, t0))), "\nSeparation Impedance (E) was calculated.", ""),
                        .tan_info(tan_na, if(is.numeric(which_peaks)) which_peaks else seq_along(pklst), "TAN" %in% method),
                        if(ec_on) paste0("\nPlate numbers were corrected for the instrument's band broadening (Nc): extra-column variance ", signif(ec_var, 4),
                                         " uL^2", if(tec > 0) paste0(", extra-column volume ", signif(ec_vol, 4), " uL") else "", ", flow rate ", flow, " mL/min.") else "")

  #Add compound names (optional)
  if(any(colnames(acc) %in% "Compound")) output <- cbind.data.frame(Compound = acc[,"Compound"], output)

  #Filter unwanted peaks
  if(is.numeric(which_peaks)) output <- output[which_peaks,]
  out <- list(results = output, information = information, call = cl_rec)
  if(num1(tg)) {
    pc <- .lcqc_pcap(output[["W50"]], tg)
    out$pcap <- pc
    out$information <- paste0(out$information, "\nGradient peak capacity: ", if(is.na(pc$pcap)) "not available" else round(pc$pcap, 1),
                              " (gradient time ", tg, " min, ", pc$n, " peaks, mean 4-sigma width ", signif(pc$w, 3), " min).")
  }
  return(out)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#HELPERS: statistical moments of a peak, gradient peak capacity
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The centroid M1 (min) and the variance M2 (min^2) of a peak (a data.frame with the time 'x' and the baseline-corrected
#signal 'y', as the peak list of dtprep holds it), by the trapezoidal rule; negative signal (noise below the baseline)
#counts as zero. NA for fewer than 3 points or no area.
.peak_moments <- function(pk, vars = c("x", "y")) {
  x <- as.numeric(pk[[vars[1]]]); y <- pmax(as.numeric(pk[[vars[2]]]), 0)
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  n <- length(x)
  if(n < 3) return(c(NA_real_, NA_real_))
  dx <- diff(x)
  trap <- function(f) sum(dx*(f[-1] + f[-n])/2)
  m0 <- trap(y)
  if(!isTRUE(m0 > 0)) return(c(NA_real_, NA_real_))
  m1 <- trap(x*y)/m0
  m2 <- trap((x - m1)^2*y)/m0
  if(!isTRUE(m2 > 0)) return(c(m1, NA_real_))
  c(m1, m2)
}

#Gradient peak capacity n_c = 1 + tg/w from the widths at half height of the peaks (min): w is their mean 4-sigma width,
#1.699 x W50 (4/sqrt(8 ln 2)). A one-row data.frame(tg, w, n, pcap); pcap NA without a usable width.
.lcqc_pcap <- function(w50, tg) {
  w50 <- suppressWarnings(as.numeric(w50)); w50 <- w50[is.finite(w50) & w50 > 0]
  w <- if(length(w50)) 4/sqrt(8*log(2))*mean(w50) else NA_real_
  data.frame(tg = as.numeric(tg), w = w, n = length(w50), pcap = if(is.finite(w) && isTRUE(tg > 0)) 1 + tg/w else NA_real_)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#HELPER: Tangent width of a peak (USP plate number before 2022)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The distance between the points where the tangents through the peak's two inflection points meet the peak's baseline, where
#the baseline-corrected signal is zero (the straight start-end line of a baseline-resolved peak, the group baseline under fused
#peaks). The inflection point of each side is the steepest point of the signal on that side: between the apex and where the
#signal first falls below 5% of the peak height (or the end of the peak), with the slope of a moving straight-line fit over
#half the half-width at 60.7% height (one standard deviation of a Gaussian peak; the distance of the detected inflection point
#when that width is not available), at least 1 sampling interval, each way. The steepest point is refined by a cubic fit to the
#points around it (at least 2 sampling intervals each way; the cubic's own inflection point, when it lies within the slope window);
#the tangent runs through the fitted signal there with the fitted slope.
#A side whose steepest point lies at the end of that range has no inflection point (e.g. a peak riding on the flank of another).
#Argument pk is a peak of dtprep's 'peak_list'; 'apex' and 'H' its accurate apex time and height, and 'linf', 'rinf' the accurate
#inflection-point times of 'acc_tops'. Returns the width, or NA with attribute 'reason': "noinf" (no inflection point on a
#side) or "tangent" (a tangent does not slope down to the baseline).
.tan_width <- function(pk, apex, H, linf = NA, rinf = NA) {
  na_res <- function(reason) structure(NA_real_, reason = reason)
  ok <- is.finite(pk[,"x"]) & is.finite(pk[,"y"])
  pk <- pk[ok,]
  x <- pk[,"x"]
  y <- pk[,"y"]
  if(length(x) < 5 || !isTRUE(is.finite(apex) && is.finite(H) && H > 0)) return(na_res("tangent"))
  dx <- stats::median(diff(x))
  hw60 <- unlist(peak_hw(pk, accmax = c(apex, H), frac = 0.607, slnt = TRUE)[1, c("A","B")])
  #Baseline intercept of the tangent on one side ('dir' 1 on the left, -1 on the right: the signal rises towards the apex),
  #or the reason why there is none
  icpt <- function(dir) {
    sc <- hw60[if(dir == 1) 1 else 2]
    if(!isTRUE(sc > 0)) sc <- abs((if(dir == 1) linf else rinf) - apex)
    if(!isTRUE(sc > 0)) return("noinf")
    hw <- max(sc/2, dx)
    m <- max(1, round(hw/dx))
    if(length(y) <= 2*m) return("noinf")
    slp <- as.numeric(stats::filter(y, rev(-m:m)/(sum((-m:m)^2)*dx), sides = 2))
    #(the side, ordered from the apex outwards, up to the first point below 5% of the peak height)
    side <- if(dir == 1) rev(which(x <= apex)) else which(x >= apex)
    low <- which(y[side] < 0.05*H)
    if(length(low) > 0) side <- side[seq_len(low[1])]
    cand <- side[is.finite(slp[side])]
    j <- if(length(cand) >= 3) which.max(dir*slp[cand]) else 1
    if(j == 1 || j == length(cand)) return("noinf")
    x0 <- x[cand[j]]
    w <- which(abs(x - x0) <= max(hw, 2*dx))
    d <- x[w] - x0
    cf <- tryCatch(stats::lm.fit(cbind(1, d, d^2, d^3), y[w])[["coefficients"]], error = function(e) rep(NA_real_, 4))
    if(all(is.finite(cf)) && dir*cf[[4]] < 0 && abs(cf[[3]]/(3*cf[[4]])) <= hw) {
      di <- -cf[[3]]/(3*cf[[4]])
      cf <- c(cf[[1]] + cf[[2]]*di + cf[[3]]*di^2 + cf[[4]]*di^3, cf[[2]] + 2*cf[[3]]*di + 3*cf[[4]]*di^2)
      x0 <- x0 + di
    }
    if(!isTRUE(is.finite(cf[1]) && is.finite(cf[2]) && cf[1] > 0 && dir*cf[2] > 0)) return("tangent")
    x0 - cf[[1]]/cf[[2]]
  }
  xl <- icpt(1)
  xr <- icpt(-1)
  if(is.character(xl) || is.character(xr)) return(na_res(if("noinf" %in% c(xl, xr)) "noinf" else "tangent"))
  wtan <- xr - xl
  if(!isTRUE(is.finite(wtan) && wtan > 0)) return(na_res("tangent"))
  wtan
}

#Information line naming the reported peaks without a tangent width (empty when there are none or 'used' is FALSE)
.tan_info <- function(tan_na, pks, used = TRUE) {
  tan_na <- lapply(tan_na, function(p) p[p %in% pks])
  if(!used || length(unlist(tan_na)) == 0) return("")
  why <- c(noinf = "no inflection point on one side", tangent = "tangents that do not meet the baseline")
  paste0("\nNo tangent width (NA) for peak(s) ", paste0(sapply(names(why)[lengths(tan_na[names(why)]) > 0], function(r)
    paste0(paste0(tan_na[[r]], collapse = ", "), " (", why[[r]], ")")), collapse = "; "), ".")
}
