#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculation of Retention Factors
#Can be relative to one or multiple reference peaks
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculation of Retention Factors for HPLC analytes
#'
#' @description Calculates retention factors for chromatographic peaks based on column dead time.
#' See \strong{Details} for further information.
#'
#' @param input The output \code{list} from \code{\link{chrom_detect}}.
#' @param t0_mode The mode to use for calculation of dead time. One of: \code{"peak"} or \code{"manual"}, where \emph{t0} is taken
#' directly as the time of specified peak maximum or given manually in minutes, respectively.
#' @param t0 Dead time of the column, i.e. breakthrough time (greater than zero). Either given in \strong{minutes} if \code{t0_mode} is \code{"manual"},
#' or given as the index of a peak in \code{input} if \code{t0_mode} is \code{"peak"} (default).
#' @param peaks Either \code{"all"} (default) or a \code{numeric} vector of peak indices to calculate retention factors for.
#' The dead-time peak and peaks eluting before \emph{t0} are left out (the latter with a warning).
#' @param crit_w The critical width parameter to use for baseline calculation via FastChrom (\code{\link{fastchrom_bline}}).
#' Defaults to \code{"auto"} or can be set manually as a \code{numeric} (usually equal to the minimum peak width at half height).
#' @param ref \strong{Optional} index of the reference (standard) peak for the relative retention (see \strong{Details}).
#' \code{NULL} (default) calculates no relative retention. The reference peak must be a detected peak eluting after \emph{t0}.
#'
#' @return A named \code{list} of length 4 containing a \code{data.frame} of \code{results}, which includes the peak \code{id},
#' peak \code{type} (see \code{\link{chrom_detect}} for descriptions of available peak types), retention time \code{rt}, the
#' dead time \code{t0}, and the calculated retention factors \code{k}. \strong{If} the input data (from \code{\link{chrom_detect}})
#' also includes the \code{Compound} names for each peak, these are included as the first column.
#' Also included is the dead time \code{t0}, a \code{character} string of various \code{information} about the results,
#' and the function \code{call} as separate list elements.
#' When \code{ref} is given, the results also hold the relative retention \code{r} and the unadjusted relative retention
#' \code{rG} of each peak (both 1 for the reference peak itself), and the list also holds the index of the reference
#' peak (\code{ref}) and its retention time (\code{ref_rt}); the list then has 6 elements.
#'
#' @details
#' The retention factor \eqn{k} is used to gauge the relative retention of an analyte compared to that of an unretained solute (such as uracil
#' for reversed-phase separations). It is calculated from dead time \eqn{t_0}, a.k.a. breakthrough time, using the following simple equation:
#' \eqn{k = (t_R-t_0)/t_0}
#' Typical RP separations include compounds with \eqn{k} ranging between 1 and 10 (up to 20 for difficult separations). In addition to providing
#' a retention time manually, it is possible to set the dead time as the retention time of one of the peaks in \code{input} when \code{t0_mode} is
#' set to \code{"peak"}.
#'
#' With a reference (standard) peak \code{ref}, the \strong{relative retention} of each peak \eqn{i} is also calculated as the harmonized
#' chromatography chapters of the United States, European and Japanese Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46, JP 2.00) define it.
#' The relative retention \eqn{r} is adjusted for the dead time \eqn{t_M} (\eqn{t_0}), and equals the ratio of the retention factors:
#' \deqn{r = (t_{Ri}-t_M)/(t_{Rst}-t_M) = k_i/k_{st}}
#' The unadjusted relative retention \eqn{r_G} (the 'relative retention time', RRT, of many monographs) uses the retention times alone:
#' \deqn{r_G = t_{Ri}/t_{Rst}}
#' where \eqn{t_{Ri}} is the retention time of peak \eqn{i} and \eqn{t_{Rst}} that of the reference peak. Retention times are the
#' accurate (fitted) apex times of \code{\link{dtprep}}, as for \eqn{k}.
#'
#' @references
#' Meyer, V.R. (2010), \emph{Practical High-Performance Liquid Chromatography}, John Wiley & Sons, Chichester, United Kingdom.
#'
#' The United States Pharmacopeial Convention (2022), \emph{<621> Chromatography} (harmonized text, official 1 December 2022), available at:
#' \url{https://www.usp.org/harmonization-standards/pdg/excipients/chromatography} (accessed 24.04.2024).
#'
#' European Directorate for the Quality of Medicines & HealthCare (2023), \emph{European Pharmacopoeia 11.0, 2.2.46 Chromatographic separation techniques}.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' #Get data and run
#' dt <- lcqc:::wf_detpeaks
#' res <- chrom_retf(input = dt, t0_mode = "peak", t0 = 1)
#' #Relative retention to peak 3
#' res <- chrom_retf(input = dt, t0_mode = "peak", t0 = 1, ref = 3)
#' }
#'
#' @seealso \code{\link{chrom_detect}}, \code{\link{fastchrom_bline}}
chrom_retf <- function(input, t0_mode = "peak", t0, peaks = "all", crit_w = "auto", ref = NULL) {

  #Perform checks
  input <- chkdt(input)

  #Generate function call
  cl_rec <- match.call()

  #Process data
  #Retrieve data for calculation of Theoretical Plate Number
  #Pre-process input data
  input <- dtprep(input, crit_w = crit_w)

  #Unpack input data
  ptypes <- input[["type_df"]][["maxes"]][,"ptype"] #Peak types
  acc <- input[["acc_tops"]]
  pids <- acc[,"peak"]
  rts <- acc[,"rt_max"]

  #Additional checks
  if(!all(t0_mode %in% c("peak", "manual"))) stop("Argument 't0_mode' must be one of 'peak' or 'manual'!")
  if(t0_mode=="manual" && !isTRUE(t0 > 0)) .detect_stop("The dead time (t0) must be greater than zero.")
  if(length(pids)<2 & t0_mode=="peak") stop("Dead time t0 must be provided explicitly when only one peak is present!")
  if(t0%%1!=0 & t0_mode=="peak") stop("When 't0_mode' is set to 'peak', 't0' must be an integer!")
  else if(t0_mode=="peak" & (t0 > nrow(acc))) stop("The peak ID identifying t0 is outside of the input data range!")
  if(any(peaks %in% "all")) {
    peaks <- if(any(pids %in% t0) & t0_mode=="peak") pids[-which(pids %in% t0)] else pids[rts>t0]
  }
  if(!all(peaks %in% pids)) stop("At least one peak id ('peaks') was not found in the input data!")
  if(t0_mode=="peak" & any(peaks %in% t0)) {
    cat("\nt0 peak included in the list of 'peaks' for calculation! Removing...")
    peaks <- peaks[-which(peaks %in% t0)]
  }
  t_bckp <- t0
  if(t0_mode == "peak") t0 <- rts[t0]
  if(!isTRUE(t0 > 0)) .detect_stop("The dead time (t0) must be greater than zero.")
  if(any(rts[peaks] < t0)) {
    early_chk <- peaks[rts[peaks]<t0]
    warning(paste0("The following peaks selected for retention factor calculation elute before t0: ",
                   paste0(early_chk, collapse = ", "), "! These were removed."))
    peaks <- peaks[!peaks %in% early_chk]
  }

  #The reference (standard) peak of the relative retention: a detected peak eluting after t0
  if(!is.null(ref)) {
    ref_num <- suppressWarnings(as.numeric(ref))
    if(length(ref_num)!=1 || is.na(ref_num) || ref_num%%1!=0 || !ref_num %in% pids) stop("Argument 'ref' must be the index of a single detected peak!")
    if(!isTRUE(rts[ref_num] > t0)) stop("Argument 'ref' must be a peak eluting after the dead time (t0)!")
    ref <- ref_num
  }

  #Calculate retention factors
  reslst <- list(pids[peaks], ptypes[peaks], rts[peaks], rep(t0,length(peaks)), (rts[peaks]-t0)/t0)
  res <- Reduce(cbind.data.frame, reslst)
  colnames(res) <- c("id", "type", "rt", "t0", "k")

  #Relative retention (USP <621>, Ph. Eur. 2.2.46, JP 2.00): r = (tRi - tM)/(tRst - tM) and the unadjusted rG = tRi/tRst
  #(the reference peak itself gets exactly 1)
  if(!is.null(ref)) {
    ref_rt <- rts[ref]
    res[,"r"] <- (res[,"rt"]-t0)/(ref_rt-t0)
    res[,"rG"] <- res[,"rt"]/ref_rt
    res[res[,"id"] %in% ref, c("r", "rG")] <- 1
  }

  #Add compound names (optional)
  if(any(colnames(acc) %in% "Compound")) res <- cbind.data.frame(Compound = acc[as.numeric(res[,"id"]),"Compound"], res)

  #Compile information about function
  information <- paste0("Retention factors (k) were calculated for ", nrow(res), " out of ", length(pids)," peaks", ifelse(t0_mode=="peak", " (1 peak used for t0 estimation).", "."),
                        "\nDead time was equal to ", ifelse(t0_mode=="peak", paste0("the retention time of peak ", t_bckp, " (", round(t0,3), " min)"), paste0(round(t0,3), " minute(s)")),".")
  if(is.null(ref)) return(list(results = res, t0 = t0, information = information, call = cl_rec))
  ref_nm <- if(any(colnames(acc) %in% "Compound") && !is.na(acc[ref,"Compound"]) && nzchar(trimws(as.character(acc[ref,"Compound"])))) paste0(" (", trimws(as.character(acc[ref,"Compound"])), ")") else ""
  information <- paste0(information, "\nRelative retention was calculated against the reference peak ", ref, ref_nm, " (", round(ref_rt,3), " min): ",
                        "r = (tR - tM)/(tRst - tM) and the unadjusted rG = tR/tRst (USP <621>, Ph. Eur. 2.2.46, JP 2.00).")
  return(list(results = res, t0 = t0, ref = ref, ref_rt = ref_rt, information = information, call = cl_rec))
}
