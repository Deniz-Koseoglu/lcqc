#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculation of the Peak-to-Valley ratio between pairs of peaks
#Harmonized USP <621> / Ph. Eur. 2.2.46 / JP 2.00: p/v = Hp/Hv
#Hp: height of the minor peak above the extrapolated baseline
#Hv: height above the same baseline of the lowest point of the curve between the minor and major peaks
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate the peak-to-valley ratio of HPLC peak pairs
#'
#' @description Calculates the peak-to-valley ratio \emph{p/v} of pairs of peaks that are not baseline-separated, as the
#' harmonized pharmacopoeia chapters (USP <621>, Ph. Eur. 2.2.46, JP 2.00) define it (see \strong{Details}).
#'
#' @param input The output \code{list} from \code{\link{chrom_detect}}.
#' @param peaks1,peaks2 Either \code{"all"} (default) or \code{numeric} vectors of \strong{start} and \strong{end} peaks for which to calculate
#' the peak-to-valley ratio. Each element of \code{peaks1} therefore corresponds to the same element of \code{peaks2}. When set to \code{"all"},
#' the ratio is calculated for pairs of successive peaks (e.g. 1:2, 2:3 etc.).
#' A pair given in reverse order (\code{peaks2} eluting before \code{peaks1}) is swapped, as in \code{\link{chrom_res}}.
#' Each pair gives one row of results, in the order given.
#' @param crit_w The critical width parameter to use for baseline calculation via FastChrom (\code{\link{fastchrom_bline}}).
#' Defaults to \code{"auto"} or can be set manually as a \code{numeric} (usually equal to the minimum peak width at half height).
#'
#' @return A named \code{list} of length 3 containing a \code{data.frame} of \code{results}, a \code{character} string of
#' various \code{information} about the results, and the function \code{call}. The results hold one row per pair: the peak
#' indices (\code{peak1}, \code{peak2}), the index of the minor (smaller) peak of the pair (\code{minor}), the retention times
#' (\code{rt1}, \code{rt2}), the height of the minor peak \code{Hp}, the height of the valley \code{Hv} and the peak-to-valley
#' ratio \code{pv}. Peak names (\code{Compound1}, \code{Compound2}) are added as the first columns when \code{input} contains them.
#' A pair that is baseline-resolved gets \code{Hv = 0} and \code{pv = NA} (the \code{information} names these pairs).
#'
#' @details
#' The peak-to-valley ratio is a system suitability criterion of the harmonized chromatography chapters of the United States,
#' European and Japanese Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46, JP 2.00), used instead of the resolution when two peaks
#' are not baseline-separated (e.g. an impurity on the flank of the main peak):
#' \deqn{p/v = H_p/H_v}
#' where \eqn{H_p} is the height of the \strong{minor} peak of the pair above the extrapolated baseline, and \eqn{H_v} the height
#' above the same baseline of the lowest point of the curve separating the minor and major peaks. Higher values mean better
#' separation; a value close to 1 means there is hardly a valley (e.g. a shoulder).
#'
#' In \pkg{lcqc}, both heights are measured as for the other performance metrics (\code{\link{chrom_res}}, \code{\link{chrom_tplate}}):
#' on the baseline-corrected (unsmoothed) signal prepared by \code{\link{dtprep}}, above the straight common baseline of the
#' peaks' group drawn by \code{\link{chrom_detect}} (\code{\link{fastchrom_bline}}), which is the extrapolated baseline under the pair.
#' \eqn{H_p} is the apex height of the minor peak (the smaller of the two by height above that baseline; the apex is refined
#' between data points as in \code{\link{acc_max}}). \eqn{H_v} is the lowest point of the signal between the two apices, above
#' the same baseline (for a pair with peaks in between, the lowest point between the two apices), and never above \eqn{H_p}: a pair
#' without a valley (a shoulder on the flank of the major peak) gets \emph{p/v} = 1. The unsmoothed signal keeps the
#' heights equal to those of the other metrics, but on a noisy chromatogram the lowest point of the valley also holds the noise, so
#' \eqn{H_v} is then a little lower than on a smooth curve (and \emph{p/v} a little higher).
#' Two peaks in different groups count as baseline-resolved, as \code{\link{chrom_detect}} drew their baselines. Such pairs, and pairs
#' whose valley reaches the baseline (\eqn{H_v \le 0}{Hv <= 0}), get \eqn{H_v = 0} and no ratio (\code{NA}), since the peak-to-valley
#' ratio does not apply to them (use the resolution, \code{\link{chrom_res}}). A minor peak without height (\eqn{H_p \le 0}{Hp <= 0})
#' also gets no ratio.
#' Groups usually end where the signal returns to the baseline. However, \code{\link{chrom_detect}} also starts a new group at the
#' valley between two close peaks once they are about baseline-separated (a resolution of about 1.5), even when that valley still
#' lies a little above the baseline (a few percent of the minor peak). The baselines of the two groups then meet at the valley, so
#' the valley has no height above them. \pkg{lcqc} follows these baselines and treats such a pair as baseline-separated (no ratio),
#' and the \code{information} lists these pairs separately. Their resolution (\code{\link{chrom_res}}) is then usually 1.5 or more.
#'
#' @references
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
#' pv <- chrom_pv(input = dt)
#' pv <- chrom_pv(input = dt, peaks1 = 2, peaks2 = 3)
#' }
#'
#' @seealso \code{\link{chrom_res}}, \code{\link{chrom_detect}}, \code{\link{dtprep}}, \code{\link{fastchrom_bline}}
chrom_pv <- function(input, peaks1 = "all", peaks2 = "all", crit_w = "auto") {

  #Perform checks
  input <- chkdt(input)

  #Generate function call
  cl_rec <- match.call()

  #Peak table (index extents of the peaks and their groups)
  pe <- input[["Peak_Extents"]]

  #Pre-process input data (the signal and baselines of the other performance metrics)
  input <- dtprep(input, crit_w = crit_w)

  #Unpack input data
  acc <- input[["acc_tops"]]
  pids <- acc[,"peak"]
  grps <- acc[,"group"]
  rts <- acc[,"rt_max"]
  sigmax <- acc[,"sig_max"]
  blines <- input[["grp_blines"]]

  #Peak pairs ('all': pairs of successive peaks)
  if(any(c(peaks1, peaks2) %in% "all")) {
    if(any(peaks1 %in% "all")) peaks1 <- pids[-length(pids)]
    if(any(peaks2 %in% "all")) peaks2 <- pids[-1]
  }
  peaks1 <- suppressWarnings(as.numeric(peaks1))
  peaks2 <- suppressWarnings(as.numeric(peaks2))
  if(length(peaks1)!=length(peaks2)) stop("Peak id vectors 'peaks1' and 'peaks2' must be equal in length!")
  dupchk <- peaks1 == peaks2
  if(any(dupchk %in% TRUE)) stop(paste0("The following ids in 'peaks1' are duplicated in 'peaks2': ", paste0(peaks1[which(dupchk)], collapse = ", "),"!"))
  upeaks <- unique(c(peaks1, peaks2))
  if(length(upeaks)<=1) stop("At least two peaks must be provided to calculate the peak-to-valley ratio!")
  if(!all(upeaks %in% pids)) stop(paste0("The following peak ids were not found in the input data: ", paste0(upeaks[!upeaks %in% pids], collapse = ", "), "!"))

  #A reversed pair (peaks2 eluting before peaks1) is swapped, so that each row starts with the earlier peak
  rev_pr <- peaks2 < peaks1
  p1 <- ifelse(rev_pr, peaks2, peaks1)
  p2 <- ifelse(rev_pr, peaks1, peaks2)

  #Heights above the baseline of the peaks' group: Hp of the minor peak, Hv of the lowest point between the two apices
  #(peaks of different groups count as baseline-resolved, Hv = 0: the baselines chrom_detect drew separate them)
  output <- lapply(seq_along(p1), function(i) {
    i1 <- match(p1[i], pids); i2 <- match(p2[i], pids)
    minor <- if(isTRUE(sigmax[i2] < sigmax[i1])) p2[i] else p1[i]
    hp <- sigmax[match(minor, pids)]
    hv <- 0
    if(isTRUE(grps[i1]==grps[i2])) {
      lo <- min(rts[i1], rts[i2]); hi <- max(rts[i1], rts[i2])
      sel <- blines[,"group"]==grps[i1] & blines[,"x"] >= lo & blines[,"x"] <= hi & !is.na(blines[,"y"])
      if(any(sel)) hv <- min(blines[sel,"y"])
      #(no valley, e.g. a shoulder: the lowest point is at the minor peak itself, p/v = 1)
      if(isTRUE(hv > hp)) hv <- hp
    }
    data.frame(peak1 = p1[i], peak2 = p2[i], minor = minor, rt1 = rts[i1], rt2 = rts[i2], Hp = hp, Hv = hv)
  })
  output <- do.call(rbind.data.frame, output)
  rownames(output) <- NULL

  #Peak-to-valley ratio; not applicable to baseline-resolved pairs (Hv <= 0) or a minor peak without height
  resolved <- !is.finite(output[,"Hv"]) | output[,"Hv"] <= 0
  output[resolved, "Hv"] <- 0
  output[,"pv"] <- ifelse(resolved | !is.finite(output[,"Hp"]) | output[,"Hp"] <= 0, NA_real_, output[,"Hp"]/output[,"Hv"])

  #Add compound names (optional)
  if(any(colnames(acc) %in% "Compound")) output <- do.call(cbind.data.frame, list(Compound1 = acc[match(output[,"peak1"], pids),"Compound"],
                                                                                  Compound2 = acc[match(output[,"peak2"], pids),"Compound"],
                                                                                  output))

  #Pairs in different groups that touch (each group ends where the next one starts): chrom_detect started a new group at
  #the valley between them, which may lie a little above the baseline; the baselines of the groups meet at that valley
  gids <- unique(grps)
  gstart <- vapply(gids, function(g) min(pe[grps==g,"ind_starts"]), numeric(1))
  gend <- vapply(gids, function(g) max(pe[grps==g,"ind_ends"]), numeric(1))
  gord <- order(gstart); gids <- gids[gord]; gstart <- gstart[gord]; gend <- gend[gord]
  split <- resolved & vapply(seq_len(nrow(output)), function(i) {
    k <- sort(match(grps[match(c(output[i,"peak1"], output[i,"peak2"]), pids)], gids))
    length(k)==2 && !anyNA(k) && k[1]!=k[2] && all(gstart[(k[1]+1):k[2]] <= gend[k[1]:(k[2]-1)] + 1)
  }, logical(1))

  #Compile information about function
  prs <- function(k) paste0(output[k,"peak1"], "-", output[k,"peak2"], collapse = ", ")
  noht <- !resolved & (!is.finite(output[,"Hp"]) | output[,"Hp"] <= 0)
  information <- paste0("Peak-to-valley ratios (p/v = Hp/Hv; USP <621>, Ph. Eur. 2.2.46, JP 2.00) were calculated for ", sum(!is.na(output[,"pv"])),
                        " out of ", nrow(output), " peak pair(s). Hp is the height of the minor (smaller) peak of the pair and Hv the height of the ",
                        "lowest point of the signal between the two apices, both above the baseline of the peaks' group.",
                        if(any(resolved & !split)) paste0("\nThe following peak pair(s) are baseline-resolved, so the peak-to-valley ratio does not apply (NA): ", prs(which(resolved & !split)), "."),
                        if(any(split)) paste0("\nThe following peak pair(s) are in separate peak groups whose baselines meet at the valley between them, so they count as baseline-separated and the peak-to-valley ratio does not apply (NA): ", prs(which(split)), "."),
                        if(any(noht)) paste0("\nThe minor peak of the following peak pair(s) has no height above the baseline, so the ratio is left empty (NA): ", prs(which(noht)), "."))
  return(list(results = output, information = information, call = cl_rec))
}
