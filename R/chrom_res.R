#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculation of Resolution between adjacent peaks only
#Five different methods are included:
#Full Peak Width Method: (tr2-tr1)/(0.5*(W1+W2))
#Tangent Width Method (USP before 2022): 2*(tr2-tr1)/(Wtan1+Wtan2)
#Half Peak Width Method #1 (harmonized USP/EP/JP): 1.18*((tr2-tr1)/(W50_1+W50_2))
#Half Peak Width Method #2: (tr2-tr1)/(1.7*0.5*(W50_1+W50_2))
#Theoretical Plate, Separation & Retention Factor Method: 0.25*sqrt(N)*((a-1)/a)*(k/(1+k))
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate HPLC chromatographic resolution using various methods
#'
#' @description Calculates chromatographic resolution using the full width, width at 50% (the harmonized USP/EP/JP method), tangent width (USP before 2022), and separation factor methods (see \strong{Details}).
#'
#' @param input The output \code{list} from \code{\link{chrom_detect}}.
#' @param peaks1,peaks2 Either \code{"all"} (default) or \code{numeric} vectors of \strong{start} and \strong{end} peaks for which to calculate
#' resolution. Each element of \code{peaks1} therefore corresponds to the same element of \code{peaks2}. When set to \code{"all"},
#' resolution is calculated for pairs of successive peaks (e.g. 1:2, 2:3 etc.). Pairs with a peak that elutes at or before the
#' dead time (or that is the dead-time peak itself) are left out; with the dead time taken from a peak, a single pair of later peaks is enough.
#' A pair given in reverse order (\code{peaks2} eluting before \code{peaks1}) is swapped, as in \code{\link{chrom_sepf}}.
#' Each pair gives one row of results, in the order given (a pair given twice, also once reversed, gives two rows).
#' @param method A \code{character} vector specifying the method(s) to use for the calculations. One or more of: \code{"all"} (default),
#' \code{"W0"} (full width), \code{"Wtan"} (tangent width, USP before 2022), \code{"W50_1"} (50% width, variant 1: the harmonized
#' USP/EP/JP resolution), \code{"W50_2"} (50% width, variant 2),
#' and/or \code{"sepret"} (separation factor and theoretical plate method).
#' @param ks Used to configure retention factor calculations, as in \code{\link{chrom_sepf}}: a \code{vector} of length 2 giving
#' a value and the mode \code{"peak"} or \code{"manual"}. In \code{"peak"} mode (default, \code{c(1, "peak")}) the value is the index of
#' a peak in \code{input} whose retention time is used as the dead time; in \code{"manual"} mode it is the dead time itself
#' (in minutes, greater than zero), e.g. \code{c(0.25, "manual")}. Alternatively, a \code{numeric} vector of retention factors (see \code{\link{chrom_sepf}}).
#' @param crit_w The critical width parameter to use for baseline calculation via FastChrom (\code{\link{fastchrom_bline}}).
#' Defaults to \code{"auto"} or can be set manually as a \code{numeric} (usually equal to the minimum peak width at half height).
#' @param verbose_res A \code{logical} switch specifying whether to include intermediate results (peak widths, and for
#' \code{"sepret"} the retention factors, separation factors and plate numbers) into the results. Defaults to \code{FALSE}.
#'
#' @return A named \code{list} of length 4 containing a \code{data.frame} of \code{results}, which includes the peak IDs
#' (\code{id1} and \code{id2}), peak types (\code{type1} and \code{type2}), retention times (\code{rt1} and \code{rt2}) and
#' resolution values calculated via one or more methods specified in \code{method} and prefixed with \code{res_}
#' (\code{res_W0}, \code{res_Wtan}, \code{res_W50_1}, \code{res_W50_2}, \code{res_seprt}). If \code{verbose_res} is \code{TRUE}, the peak widths
#' at the base, the tangent widths and the widths at half height (\code{W0_1}, \code{W0_2}, \code{Wtan_1}, \code{Wtan_2}, \code{W50_1}, \code{W50_2}) and, for \code{"sepret"}, the retention
#' factors (\code{k1}, \code{k2}; see \code{\link{chrom_retf}}), the separation factor (\code{sep_factor}; see \code{\link{chrom_sepf}})
#' and the plate numbers of the two peaks (\code{N1}, \code{N2}) are also included. Peak names (\code{Compound1}, \code{Compound2})
#' are added as the first columns when \code{input} contains them.
#' Also included is the dead time \code{t0}, a \code{character} string of various \code{information} about the results,
#' and the function \code{call} as separate list elements.
#'
#' @details
#' Chromatographic resolution \eqn{R} may be calculated between two neighbouring peaks using various approaches which incorporate, in one
#' form or another, information about both peak apices and widths. At \eqn{R = 1} (apices 4 standard deviations apart), two Gaussian
#' peaks of equal size still overlap by about 2%, while baseline resolution of similarly-sized peaks is achieved at \eqn{R \geq 1.5}{R >= 1.5}.
#' For peaks \eqn{1} and a \strong{later-eluting} \eqn{2}, the simpler
#' and more widespread calculation methods involve the use of retention times \eqn{t_{R1}} and \eqn{t_{R2}}, and corresponding peak widths
#' at either the base (\eqn{W_1} and \eqn{W_2}) or 50% peak height (\eqn{W_{0.5h1}} and \eqn{W_{0.5h2}}). Three different equations commonly
#' utilized with these parameters are presented below. The first of these uses the full peak width at the base and is therefore the most
#' conservative measure that is relatively more affected by non-Gaussian peak shapes, often resulting in lower values than those obtained
#' by other methods. Note that \pkg{lcqc} measures the base width \eqn{W} at 0.1% of peak height, which for a Gaussian peak is about
#' \eqn{7.4\sigma} rather than the tangent base width of \eqn{4\sigma} for which the equation was derived; \code{res_W0} values are
#' therefore lower than those from the half-height methods (about 0.54 times for a Gaussian peak, and less for tailing peaks).
#' \deqn{R = (t_{R2}-t_{R1})/(0.5\times(W_1+W_2))}
#' The \strong{tangent} resolution (\code{"Wtan"}; the USP resolution before harmonization, the 'USP resolution' of older chromatography
#' data systems) uses the same equation with the tangent widths \eqn{W_{tan}} of the two peaks: the distance between the points where the tangents drawn
#' through the inflection points of a peak meet its baseline (see \code{\link{chrom_tplate}}, method \code{"TAN"}). A pair with a
#' peak without an inflection point on a side, or whose tangents do not slope down to the baseline, gets \code{NA} (method \code{"Wtan"}).
#' \deqn{R = 2(t_{R2}-t_{R1})/(W_{tan1}+W_{tan2})}
#' The first of the two half-height equations (\code{"W50_1"}) is the resolution of the harmonized chromatography chapters of the
#' United States, European and Japanese Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46, JP 2.00, official since December 2022), with the
#' coefficient 1.18 as the pharmacopoeias give it (the exact Gaussian value is \eqn{\sqrt{2\ln 2} = 1.177}{sqrt(2 ln 2) = 1.177}).
#' \deqn{R = 1.18\times[(t_{R2}-t_{R1})/(W_{0.5h1}+W_{0.5h2})]}
#' \deqn{R = (t_{R2}-t_{R1})/[1.7\times 0.5\times(W_{0.5h1}+W_{0.5h2})]}
#' \strong{For isocratic separations}, where the number of theoretical plates between adjacent peaks should largely be the same, the value
#' of \eqn{R} may also be related to peak retention factors (\eqn{k_1} and \eqn{k_2}), separation factor \eqn{\alpha}, and average number of
#' theoretical plates \eqn{\overline{N}} by the following equation (sometimes referred to as the fundamental resolution equation):
#' \deqn{R = (\sqrt{\overline{N}}/4)\times[(\alpha-1)/\alpha]\times[k_2/(1+k_2)]}
#' In \code{method} \code{"sepret"}, \eqn{\overline{N}} is the mean of the plate numbers (USP/EP/JP, half-height width, see \code{\link{chrom_tplate}})
#' of the two peaks of each pair (Meyer, 2010). When one of the two plate numbers is unavailable, the other is used.
#'
#' @references
#' Meyer, V.R. (2010), \emph{Practical High-Performance Liquid Chromatography}, John Wiley & Sons, Chichester, United Kingdom.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' #Get data and run
#' dt <- lcqc:::wf_detpeaks
#' res <- chrom_res(input = dt, ks = c(1,"peak"))
#' }
#'
#' @seealso \code{\link{chrom_sepf}}, \code{\link{chrom_retf}}, \code{\link{chrom_detect}}, \code{\link{fastchrom_bline}}
chrom_res <- function(input, peaks1 = "all", peaks2 = "all", method = "all", ks = c(1,"peak"),
                      crit_w = "auto", verbose_res = FALSE) {

  #Perform checks
  input <- chkdt(input)

  if(!all(method %in% c("all", "W0", "Wtan", "W50_1", "W50_2", "sepret"))) stop("Argument 'method' must be one or more of: 'all', 'W0', 'Wtan', 'W50_1', 'W50_2', and/or 'sepret'!")
  if(any(method %in% "all")) method <- c("W0", "Wtan", "W50_1", "W50_2", "sepret")

  #Generate function call
  cl_rec <- match.call()

  #Retrieve data for calculation of Theoretical Plate Number
  #Pre-process input data
  input_bckp <- input
  input <- dtprep(input, crit_w = crit_w)

  #Unpack input data
  acc <- input[["acc_tops"]]
  ptypes <- input[["type_df"]][["maxes"]][,"ptype"] #Peak types
  pids <- acc[,"peak"]
  rts <- acc[,"rt_max"]
  sigmax <- acc[,"sig_max"]
  pklst <- input[["peak_list"]]

  #Create peak list
  #Check the retention factor argument 'ks'
  ks_num <- as.numeric(ks[!is.na(suppressWarnings(as.numeric(ks)))])
  if(any(ks %in% "peak") & any(ks_num>max(pids)|ks_num<1)) stop("When a peak index is used to derive dead time, it must be within the range of the input data!")
  if(any(ks %in% "manual") && any(ks_num <= 0)) .detect_stop("The dead time (t0) must be greater than zero.")

  #Combine peaks1 and peaks2, remove all peaks eluting earlier than t0, and check for duplicates
  if(any(c(peaks1, peaks2) %in% "all")) {
    if(any(peaks1 %in% "all")) peaks1 <- pids[-length(pids)]
    if(any(peaks2 %in% "all")) peaks2 <- pids[-1]
  }
  n_drop <- 0
  if(any(c("peak","manual") %in% ks)) {
    #(a pair is left out when either of its peaks elutes at or before t0, or is the dead-time peak itself; as in chrom_sepf,
    #only pairs with a peak eluting before t0 are reported)
    t0_chk <- function(p) if(any(ks %in% "peak")) p > ks_num else rts[match(p, pids)] > ks_num
    t0_early <- function(p) if(any(ks %in% "peak")) p < ks_num else rts[match(p, pids)] <= ks_num
    peaks_sub <- t0_chk(peaks1) & t0_chk(peaks2)
    peaks_sub[is.na(peaks_sub)] <- TRUE
    n_drop <- sum(!peaks_sub)
    n_early <- sum((t0_early(peaks1) | t0_early(peaks2)) %in% TRUE)
    if(n_early>0) cat("\nA total of ", n_early, " peak pairs were removed due to a peak eluting earlier than t0!", sep = "")
    peaks1 <- peaks1[peaks_sub]
    peaks2 <- peaks2[peaks_sub]
  }

  dupchk <- c()
  for(i in seq_along(peaks1)) {
    dupchk[i] <- peaks2[i]==peaks1[i]
  }
  if(any(dupchk)) stop(paste0("The following ids in 'peaks1' are duplicated in 'peaks2': ", paste0(peaks1[which(dupchk)], collapse = ", "),"!"))
  upeaks <- unique(c(peaks1,peaks2))

  #Additional checks
  #(with t0 taken from a peak, one pair of peaks after the dead-time peak is enough)
  #(when every pair was left out because of the dead time, the message says so: a run of two peaks with the default dead time,
  #peak 1, has no pair left)
  if(length(upeaks)<=1 && any(c("peak","manual") %in% ks) && n_drop>0) .detect_stop(paste0("No pair of peaks is left after the dead time (t0): ",
    if(any(ks %in% "peak")) paste0("peak ", ks_num, " is used as the dead-time marker") else paste0("t0 is ", ks_num), ", and pairs with a peak at or before t0 ",
    "are left out. Choose another dead time (e.g. enter t0 manually) to calculate resolution."))
  if(length(upeaks)<=1) stop("At least two peaks must be provided to calculate resolution!")
  #if(any(upeaks %in% as.numeric(ks[1]))) stop("The peak used to determine t0 for retention factor calculation must not be included in 'peaks1' or 'peaks2'!")
  if(length(peaks1)!=length(peaks2)) stop("Peak id vectors 'peaks1' and 'peaks2' must be equal in length!")
  if(!all(upeaks %in% pids)) stop(paste0("The following peak ids were not found in the input data: ", paste0(upeaks[!upeaks %in% pids], collapse = ", "), "!"))

  #A reversed pair (peaks2 eluting before peaks1) is swapped, as in chrom_sepf, so that each row starts with the earlier peak
  #(chrom_sepf gets the pairs as given, so that numeric 'ks' keep the order of unique(c(peaks1, peaks2)))
  peaks1_in <- peaks1
  peaks2_in <- peaks2
  rev_pr <- peaks2 < peaks1
  peaks1 <- ifelse(rev_pr, peaks2_in, peaks1_in)
  peaks2 <- ifelse(rev_pr, peaks1_in, peaks2_in)

  #Calculate resolution and all other required variables
  #(one row per pair, in the order given: a pair given twice, also once reversed, gives two rows, as in chrom_sepf)
  output <- list()
  tan_na <- list(noinf = c(), tangent = c()) #Peaks without a USP tangent width, by reason

  for(i in seq_along(peaks1)) {
    #Calculate peak widths at base and half-height
    ind1 <- peaks1[i]
    ind2 <- peaks2[i]
    hws <- lapply(c(ind1,ind2), function(x) peak_hw(input = pklst[[x]], accmax = c(rts[x], sigmax[x]), frac = c(0.001,0.5), resolved = if(!is.na(ptypes[x]) & ptypes[x]=="B") TRUE else FALSE, slnt = TRUE)[,c("frac","W")])
    #USP tangent widths (between the baseline intercepts of the tangents through the inflection points)
    wtans <- lapply(c(ind1,ind2), function(x) .tan_width(pklst[[x]], rts[x], sigmax[x], acc[x,"rt_linf"], acc[x,"rt_rinf"]))
    for(k in 1:2) if(!is.null(attr(wtans[[k]], "reason"))) tan_na[[attr(wtans[[k]], "reason")]] <- unique(c(tan_na[[attr(wtans[[k]], "reason")]], c(ind1,ind2)[k]))
    resvec <- c("id1" = ind1, "id2" = ind2,
                "type1" = ptypes[ind1], "type2" = ptypes[ind2],
                "rt1" = rts[ind1], "rt2" = rts[ind2],
                "W0_1" = hws[[1]][1,"W"], "W0_2" = hws[[2]][1,"W"],
                "Wtan_1" = as.numeric(wtans[[1]]), "Wtan_2" = as.numeric(wtans[[2]]),
                "W50_1" = hws[[1]][2,"W"], "W50_2" = hws[[2]][2,"W"])
    output[[i]] <- resvec
  }
  cnms <- names(output[[1]])
  output <- if(length(output)>1) Reduce(rbind.data.frame, output) else data.frame(t(output[[1]])) #Different approach for when only 2 peaks are present
  colnames(output) <- cnms
  output[,!colnames(output) %in% c("type1","type2")] <- apply(output[,!colnames(output) %in% c("type1","type2")], 2, as.numeric)

  #Calculate separation and retention factors
  sepres <- chrom_sepf(input_bckp, peaks1 = peaks1_in, peaks2 = peaks2_in, ks = ks)
  if(any(method %in% "sepret")) {
    seps <- sepres[["results"]]
    output <- cbind.data.frame(output, seps[,c("k1", "k2", "sep_factor")])
  }

  #Calculate resolution
  #pnms <- c("rt1", "rt2", "W0_1", "W0_2", "W50_1", "W50_2")
  #if(any(method %in% "sepret")) pnms <- c(pnms, "k1", "k2", "sep_factor")
  #p <- lapply(pnms, function(x) output[,x])
  tr1 <- output[,"rt1"]
  tr2 <- output[,"rt2"]
  w1 <- output[,"W0_1"]
  w2 <- output[,"W0_2"]
  wh1 <- output[,"W50_1"]
  wh2 <- output[,"W50_2"]
  if(any(method %in% "sepret")) {
    k1 <- output[,"k1"]
    k2 <- output[,"k2"]
    sf <- output[,"sep_factor"]
  }

  for(i in method) {
    if(i=="W0") {
      output[,"res_W0"] <- (tr2-tr1)/(0.5*(w1+w2))
    } else if(i=="Wtan") {
      output[,"res_Wtan"] <- 2*(tr2-tr1)/(output[,"Wtan_1"]+output[,"Wtan_2"])
    } else if(i=="W50_1") {
      output[,"res_W50_1"] <- 1.18*((tr2-tr1)/(wh1+wh2)) #(harmonized USP <621> / Ph. Eur. 2.2.46 / JP 2.00, with their coefficient)
    } else if(i=="W50_2") {
      output[,"res_W50_2"] <- (tr2-tr1)/((1.7*0.5*(wh1+wh2)))
    } else if(i=="sepret") {
      n1 <- 5.54*(tr1/wh1)^2
      n2 <- 5.54*(tr2/wh2)^2
      #(a zero or missing half-height width gives no usable plate number: NA, not Inf)
      n1[!is.finite(n1) | n1 <= 0] <- NA
      n2[!is.finite(n2) | n2 <= 0] <- NA
      output[,"N1"] <- n1
      output[,"N2"] <- n2
      nmean <- rowMeans(cbind(n1, n2), na.rm = TRUE)
      nmean[is.nan(nmean)] <- NA
      output[,"res_seprt"] <- 0.25*sqrt(nmean)*((sf-1)/sf)*(k2/(1+k2))
    }
  }

  #OPTIONALLY remove extra columns
  if(!verbose_res) output <- output[,-grep("^W|k1|k2|sep_factor|^N", colnames(output))]

  #Add compound names (optional)
  if(any(colnames(acc) %in% "Compound")) output <- do.call(cbind.data.frame, list(Compound1 = acc[as.numeric(output[,"id1"]),"Compound"],
                                                                                  Compound2 = acc[as.numeric(output[,"id2"]), "Compound"],
                                                                                  output))

  #Compile information about function
  metnms <- c(W0 = "Full-Width", Wtan = "Tangent Width (USP before 2022)", W50_1 = "Half-Height Width (USP/EP/JP)", W50_2 = "Half-Width (variant 2)", sepret = "Separation/Retention Factor")
  information <- paste0("Resolution was calculated via the ", paste0(metnms[method], " ('", method, "')", collapse = ", "), " methods.",
                        .tan_info(tan_na, unique(c(peaks1, peaks2)), "Wtan" %in% method),
                        "\n", sepres[["information"]])
  return(list(results = output, t0 = sepres[["t0"]], information = information, call = cl_rec))
}
