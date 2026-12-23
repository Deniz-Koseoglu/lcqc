#Benchmark of the Target Peaks mode of chrom_detect() ('npeaks'): synthetic QC test mixtures with a known number of compounds
#(spec section 6.1), the acceptance metrics of section 6.2 and the real-data checks of section 6.3.
#Not part of the package (bench/ is in .Rbuildignore). Run from anywhere; the package is loaded with devtools::load_all().
#
#  Rscript bench/target_peaks_bench.R run <outdir> [families=F1,F2,F3,F4,F5,F6] [seeds=1:100] [workers=3]
#  Rscript bench/target_peaks_bench.R summary <outdir>
#  Rscript bench/target_peaks_bench.R real <outdir>
#
#'run' writes <outdir>/trials/<family>_<seed>.rds (one per trial: per-variant metrics and per-compound matches) and, for every trial
#that fails a check, <outdir>/fail/<family>_<seed>.rds (the chromatogram, the truth and the results, for regression tests).
#'summary' combines them into <outdir>/trials.csv, <outdir>/compounds.csv and <outdir>/summary.csv (every metric with its target),
#and writes <outdir>/options.csv (the ranking-area options for unequal fused pairs compared, see below).
#'real' runs the LabSolutions examples (inst/extdata/exlc_shim1-4.txt) and the test chromatograms in ../HELPER FILES (when present;
#another folder can be given in the environment variable LCQC_HELPER_DIR)
#with npeaks = the vendor's number of peaks, once per ranking-area option (column 'option'), and writes <outdir>/real.csv.
#
#Each synthetic trial runs chrom_detect five times (plotset = "none"):
#  manual            default settings (Manual mode; the run time reference)
#  area              npeaks = n_true, ranked by area (the default; a small fused rider is ranked by its area above an exponential
#                    skim of its larger neighbour's flank, see .tp_skim_area)
#  height            npeaks = n_true, ranked by height
#  n2                npeaks = n_true + 2, ranked by area ("too many requested")
#  oracle            default settings plus the height filter rej = c(ht = ) at the geometric mean of the smallest compound height and
#                    the largest impurity height (half the smallest compound height without impurities)
#(Until the benchmark of 2026-12-23 an internal option, lcqc.tp_unequal, chose how unequal fused pairs were ranked, and the variants
#area_link ("link": linked when the valley is <= 0.5 x the lower top), area_link_strict ("link_strict": <= 0.3 x and the smaller one's
#own S/N >= 10) and area_skim ("skim") ran as well; "skim", with its two guards, then became the behaviour of 'area' and the option
#was removed from the package.)
#
#--- The generator (spec 6.1) -----------------------------------------------------------------------------------------------------
#All families: 0-20 min; 10 Hz (10 % of runs 2 Hz, 10 % 40 Hz); 1-10 compounds (n_true, uniform; it includes the void marker);
#void marker (uracil) in 80 % of runs at 0.8-1.5 min, height 5-30 % of the largest compound; column plates 2,000-20,000
#(log-uniform), sd = tR/sqrt(N); EMG tailing tau/sd 0-2, one compound up to 3; compound heights 5-100 % (log-uniform, one at 100);
#the smallest compound has S/N = 2H/h of 10-1000 (log-uniform; h = peak-to-peak noise, taken as 6 noise sd), which sets the
#noise sd; offset +-5 % of the largest compound. Spacing: resolution between neighbours (Rs = dt/(2(w1 + w2)), w = sqrt(sd^2 + tau^2))
#log-uniform; when the 20 min do not hold the compounds, the Rs values are shrunk (not below the lower limit) and, if needed,
#the plates raised. Impurities: 0.1-3 % of the largest compound's area (log-uniform), capped at 80 % of the smallest compound's
#area and height (so that every compound is larger than every impurity: the true answer is unambiguous); half are isolated
#(Rs >= 1.5 from everything), half sit on a compound's tail or front (fused or shoulder, 1.5-4 w from its apex).
#  F1 clean          Rs 1.5-15; no impurities, drift, hump or front; white noise
#  F2 impurities     as F1 with 1-6 impurities; 15 % of runs one critical pair (Rs 0.8-1.2); 30 % of runs one isolated "near-tie"
#                    impurity at 50-80 % of the smallest compound's area
#  F3 critical pair  n_true >= 2; Rs 0.8-15 and always one critical pair (Rs 0.8-1.2); 1-4 impurities, all fused or shoulders
#  and shoulders
#  F4 drift, hump    as F2 without the near-tie impurity and with 0-6 impurities; linear drift 0-5 %/min (either sign); 50 % a broad
#  and front         hump (sd 0.5-1 min, 2-10 % height); 80 % a solvent front (derivative of a Gaussian, sd 0.015-0.05 min, at the
#                    void time - 0.1 min, either polarity, 10-60 % of the largest compound); 20 % 1/f noise added
#  F5 low S/N        as F2 (0-6 impurities, no near-tie impurity), smallest compound S/N 10-30; 20 % 1/f noise added
#  F6 unequal fused  n_true >= 2; always one unequal critical pair: one compound ('ucrit') at 5-40 % of its neighbour's height
#     pair           (log-uniform), Rs 0.8-1.5 (log-uniform) from it, after it in 70 % of runs, before it in 30 % (never the void
#                    marker); other spacing as F2 (Rs 1.5-15); 1-5 impurities as F2; 50 % of runs one isolated near-tie impurity at
#                    50-80 % of the smallest compound's area (widened when needed so that its height stays below 80 % of the
#                    smallest compound height). The truth marks 'ucrit': the F6 partner, and in the other families the smaller one of a
#                    critical pair whose heights differ by more than a factor 2. The design Rs uses the widths with tailing (as F3);
#                    the trial description also records u_rs_hh (Rs from the half-height widths, about 0.9-2.3) and u_valley (the
#                    noise-free valley over the partner's top; >= 1: a shoulder without a valley).
#
#--- The metrics (spec 6.2) -------------------------------------------------------------------------------------------------------
#A compound is matched when a kept peak's apex lies within max(0.02 min, 0.5 sd) of its true apex (one-to-one, nearest first).
#Areas are full peak areas above the straight line between the signal at the start and the end of the peak's group (each end the
#mean of 5 points), i.e. the perpendicular-drop areas of the detection's boundaries; true areas are the noise-free compound areas.

`%||%` <- function(a, b) if(is.null(a)) b else a
#rbind of data.frames whose columns differ (missing columns as NA; e.g. trial files written before a column was added)
rbind_fill <- function(l) {
  nms <- unique(unlist(lapply(l, names)))
  do.call(rbind, lapply(l, function(d) { for(n in setdiff(nms, names(d))) d[[n]] <- NA; d[nms] }))
}
#The ranking-area options compared in options.csv and real.csv: only the package's own ranking is left ("skim", see the note on the
#removed option lcqc.tp_unequal above), so these tables now hold one ranking-area option and height
TP_OPTIONS <- c(area = "skim")
OPT_VARIANTS <- c(names(TP_OPTIONS), "height")

#Repository root: the parent of the folder of this script
bench_repo <- function() {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if(length(f)) return(normalizePath(file.path(dirname(normalizePath(f[1])), "..")))
  if(nzchar(Sys.getenv("LCQC_REPO"))) return(Sys.getenv("LCQC_REPO"))
  normalizePath(".")
}

#Exponentially modified Gaussian of height h (Gaussian when tau = 0)
emg_curve <- function(t, mu, s, tau, h = 1) {
  if(tau <= 1e-6*s) return(h*exp(-0.5*((t - mu)/s)^2))
  z <- (t - mu)/s - s/tau
  y <- exp(s^2/(2*tau^2) - (t - mu)/tau + stats::pnorm(z, log.p = TRUE))
  y[!is.finite(y)] <- 0
  h*y/max(y)
}
lunif <- function(n, a, b) exp(stats::runif(n, log(a), log(b)))
pick <- function(x) x[sample.int(length(x), 1)]   #(sample() of one number n would draw from 1:n)
#Pink (1/f) noise of unit sd
pink <- function(n) {
  m <- 2^ceiling(log2(n)); f <- c(0, seq_len(m/2), rev(seq_len(m/2 - 1)))
  sp <- stats::fft(stats::rnorm(m)); sp <- sp/sqrt(pmax(f, 1)); sp[1] <- 0
  y <- Re(stats::fft(sp, inverse = TRUE))[seq_len(n)]
  (y - mean(y))/stats::sd(y)
}

FAMILIES <- c("F1", "F2", "F3", "F4", "F5", "F6")

qc_mix <- function(seed, family = "F1") {
  stopifnot(family %in% FAMILIES)
  set.seed(1e5*match(family, FAMILIES) + seed)
  tmax <- 20; hmax <- 100
  hz <- sample(c(10, 2, 40), 1, prob = c(0.8, 0.1, 0.1))
  dt <- 1/(60*hz)
  t <- seq(0, tmax, by = dt)
  n_true <- if(family %in% c("F3", "F6")) sample(2:10, 1) else sample(1:10, 1)
  void <- n_true >= 2 && stats::runif(1) < 0.8
  if(family == "F6" && n_true == 2) void <- FALSE   #(the unequal pair never includes the void marker)
  t0 <- stats::runif(1, 0.8, 1.5)
  plates <- lunif(1, 2000, 20000)
  #tailing (tau/sd), one compound up to 3
  rtau <- stats::runif(n_true, 0, 2)
  rtau[pick(seq_len(n_true))] <- stats::runif(1, 0, 3)
  if(void) rtau[1] <- stats::runif(1, 0, 0.5)
  rs_lo <- if(family == "F3") 0.8 else 1.5
  rs <- lunif(max(n_true - 1, 0), rs_lo, 15)
  crit <- NA_integer_
  pcrit <- switch(family, F1 = 0, F3 = 1, F6 = 1, 0.15)
  u_after <- NA; u_ratio <- NA_real_
  if(n_true >= 2 && stats::runif(1) < pcrit) {
    crit <- pick(seq(if(void && n_true > 2) 2 else 1, n_true - 1))
    rs[crit] <- if(family == "F6") lunif(1, 0.8, 1.5) else stats::runif(1, 0.8, 1.2)
    if(family == "F6") { u_after <- stats::runif(1) < 0.7; u_ratio <- lunif(1, 0.05, 0.4) }
  }
  rs_min <- rep(rs_lo, length(rs)); if(!is.na(crit)) rs_min[crit] <- rs[crit]   #(the floor when shrinking the spacing)
  weff <- function(tr, k) sqrt(1 + rtau[k]^2)*tr/sqrt(plates)
  place <- function(rs) {
    tr <- numeric(n_true)
    tr[1] <- if(void) t0 else t0*k1
    for(k in seq_len(n_true)[-1]) {
      g <- tr[k - 1] + max(2*rs[k - 1]*(2*weff(tr[k - 1], k - 1)), if(k == 2 && void) 0.5*t0 else 0)
      for(it in 1:4) g <- tr[k - 1] + max(2*rs[k - 1]*(weff(tr[k - 1], k - 1) + weff(g, k)), if(k == 2 && void) 0.5*t0 else 0)
      tr[k] <- g
    }
    tr
  }
  k1 <- stats::runif(1, 1.5, 3)   #(first compound at k' 0.5-2 when there is no void marker)
  for(it in 1:200) {
    tr <- place(rs)
    last_end <- tr[n_true] + 6*weff(tr[n_true], n_true)
    if(last_end <= 19.5) break
    if(all(rs <= rs_min*1.0001)) plates <- plates*1.15 else rs <- pmax(rs*0.9, rs_min)
  }
  set.seed(1e5*match(family, FAMILIES) + seed + 3e6)
  sd_c <- tr/sqrt(plates); tau_c <- rtau*sd_c
  h <- hmax*lunif(n_true, 0.05, 1); h[if(void) pick(seq_len(n_true)[-1]) else pick(seq_len(n_true))] <- hmax
  if(void) h[1] <- hmax*stats::runif(1, 0.05, 0.3)
  #(F6: the designed unequal partner 'ucrit' at u_ratio times its big neighbour's height; one compound stays at 100. Elsewhere the
  #smaller one of a critical pair whose heights differ by more than a factor 2, when there is one)
  ucrit <- NA_integer_
  if(family == "F6" && !is.na(crit)) {
    big <- if(u_after) crit else crit + 1; ucrit <- if(u_after) crit + 1 else crit
    if(h[ucrit] >= max(h)) h[big] <- hmax
    h[ucrit] <- u_ratio*h[big]
  } else if(!is.na(crit) && min(h[crit + 0:1]) < 0.5*max(h[crit + 0:1])) ucrit <- crit - 1L + which.min(h[crit + 0:1])
  comp <- lapply(seq_len(n_true), function(k) emg_curve(t, tr[k], sd_c[k], tau_c[k], h[k]))
  area_c <- sapply(comp, function(y) sum(y)*dt)
  apex_c <- sapply(comp, function(y) t[which.max(y)])
  y0 <- Reduce(`+`, comp)
  #(F6: the pair as seen by a user: the resolution from the half-height widths of the noise-free compounds (EP/USP; the design Rs
  #above uses the widths with tailing and is lower for tailing peaks), and the valley between them over the smaller top (>= 1: no
  #valley, a shoulder))
  u_rs_hh <- u_valley <- NA_real_
  if(family == "F6" && !is.na(crit)) {
    hw <- sapply(comp[crit + 0:1], function(y) { w <- which(y >= max(y)/2); t[max(w)] - t[min(w)] })
    u_rs_hh <- 1.18*abs(apex_c[crit + 1] - apex_c[crit])/sum(hw)
    pr <- comp[[crit]] + comp[[crit + 1]]; ia <- which(t >= apex_c[crit] & t <= apex_c[crit + 1])
    u_valley <- min(pr[ia])/h[ucrit]
  }
  #unit EMG area for a width (to set impurity heights from areas)
  unit_area <- function(s, ta) { tt <- seq(-8*s, 8*s + 12*ta, length.out = 4001); sum(emg_curve(tt, 0, s, ta, 1))*(tt[2] - tt[1]) }
  #Impurities
  n_imp <- switch(family, F1 = 0L, F2 = sample(1:6, 1), F3 = sample(1:4, 1), F4 = sample(0:6, 1), F5 = sample(0:6, 1), F6 = sample(1:5, 1))
  imp <- data.frame(rt = numeric(0), apex = numeric(0), sd = numeric(0), tau = numeric(0), height = numeric(0), area = numeric(0),
                    kind = character(0), host = integer(0), stringsAsFactors = FALSE)
  near_tie <- switch(family, F2 = stats::runif(1) < 0.3, F6 = stats::runif(1) < 0.5, FALSE)
  amax <- max(area_c); amin <- min(area_c); hmin <- min(h)
  occupied <- cbind(tr - 4*sqrt(sd_c^2 + tau_c^2), tr + 6*sqrt(sd_c^2 + tau_c^2))
  for(k in seq_len(n_imp + near_tie)) {
    is_nt <- near_tie && k == n_imp + 1
    kind <- if(is_nt) "isolated" else if(family == "F3") sample(c("tail", "front"), 1, prob = c(0.65, 0.35)) else
      sample(c("isolated", "tail", "front"), 1, prob = c(0.5, 0.35, 0.15))
    a <- if(is_nt) stats::runif(1, 0.5, 0.8)*amin else min(amax*lunif(1, 0.001, 0.03), 0.8*amin)
    host <- NA_integer_; r <- NA_real_
    if(kind == "isolated") {
      for(tr_i in 1:300) {
        rr <- stats::runif(1, t0*1.2, 19); s <- rr/sqrt(plates)
        if(!any(rr + 6*s > occupied[,1] & rr - 4*s < occupied[,2])) { r <- rr; break }
      }
      if(is.na(r)) kind <- "tail"
    }
    if(kind != "isolated") {
      host <- if(void) pick(seq_len(n_true)[-1]) else pick(seq_len(n_true))
      w <- sqrt(sd_c[host]^2 + tau_c[host]^2)
      r <- if(kind == "tail") apex_c[host] + stats::runif(1, 1.5, 4)*w + tau_c[host] else apex_c[host] - stats::runif(1, 1.5, 4)*w
    }
    s <- r/sqrt(plates)*stats::runif(1, 0.8, 1.2); ta <- 0.3*s
    #(a near-tie impurity has the width of the smallest compound, so that it is a near tie by height as well as by area)
    if(is_nt) { s <- sd_c[which.min(area_c)]; ta <- 0.3*s }
    hh <- a/unit_area(s, ta)
    #(F6: a near-tie impurity too tall for the cap is widened, keeping its area; the unit area grows in proportion to the width)
    if(is_nt && family == "F6" && hh > 0.8*hmin) { s <- s*hh/(0.8*hmin); ta <- 0.3*s; hh <- a/unit_area(s, ta) }
    if(!is_nt && hh > 0.8*hmin) { hh <- 0.8*hmin; a <- hh*unit_area(s, ta) }
    yi <- emg_curve(t, r, s, ta, hh)
    y0 <- y0 + yi
    imp <- rbind(imp, data.frame(rt = r, apex = t[which.max(yi)], sd = s, tau = ta, height = hh, area = sum(yi)*dt, kind = kind,
                                 host = host, stringsAsFactors = FALSE))
    if(kind == "isolated") occupied <- rbind(occupied, c(r - 4*s, r + 6*s))
  }
  #Baseline: offset, drift, hump; solvent front
  base <- rep(stats::runif(1, -5, 5), length(t))
  drift <- hump <- front <- NA_real_
  if(family == "F4") {
    drift <- stats::runif(1, 0, 5)*sample(c(-1, 1), 1); base <- base + drift*t
    if(stats::runif(1) < 0.5) {
      hump <- c(mu = stats::runif(1, 2, 18), sd = stats::runif(1, 0.5, 1), h = stats::runif(1, 2, 10))
      base <- base + hump[["h"]]*exp(-0.5*((t - hump[["mu"]])/hump[["sd"]])^2)
    }
    if(stats::runif(1) < 0.8) {
      front <- c(mu = t0 - 0.1, sd = stats::runif(1, 0.015, 0.05), a = stats::runif(1, 10, 60)*sample(c(-1, 1), 1))
      z <- (t - front[["mu"]])/front[["sd"]]
      base <- base + front[["a"]]*(-z)*exp(0.5 - 0.5*z^2)   #(the lobes reach +-a)
    }
  }
  #Noise from the smallest compound's S/N (2H/h, h = 6 sd: lcqc's noise h is 5-6.5 sd of white noise at 10 Hz)
  sn_min <- if(family == "F5") lunif(1, 10, 30) else lunif(1, 10, 1000)
  nsd <- 2*hmin/(6*sn_min)
  noise <- stats::rnorm(length(t), 0, nsd)
  one_f <- family %in% c("F4", "F5") && stats::runif(1) < 0.2
  if(one_f) noise <- noise + stats::runif(1, 0.5, 1)*nsd*pink(length(t))
  y <- y0 + base + noise
  truth <- data.frame(rt = tr, apex = apex_c, sd = sd_c, tau = tau_c, height = h, area = area_c, void = c(void, rep(FALSE, n_true - 1)),
                      crit = seq_len(n_true) %in% c(crit, crit + 1), ucrit = seq_len(n_true) %in% ucrit)
  list(data = data.frame(Time = t, Signal = y), truth = truth, impurities = imp,
       meta = list(seed = seed, family = family, n_true = n_true, hz = hz, dt = dt, plates = plates, t0 = t0, void = void,
                   crit = crit, rs = rs, noise_sd = nsd, sn_min = sn_min, one_f = one_f, drift = drift, hump = hump, front = front,
                   near_tie = near_tie, undersampled = min(sd_c)/dt < 2, ucrit = ucrit, u_after = u_after, u_ratio = u_ratio,
                   u_rs = if(family == "F6" && !is.na(crit)) rs[crit] else NA_real_, u_rs_hh = u_rs_hh, u_valley = u_valley))
}

#--- Matching and measuring -------------------------------------------------------------------------------------------------------
#One-to-one matching of kept apexes to the true compound apexes (nearest pairs first); returns the kept-peak row of each compound
match_apex <- function(apex_kept, truth, tol = pmax(0.02, 0.5*truth$sd)) {
  m <- rep(NA_integer_, nrow(truth))
  if(!length(apex_kept)) return(m)
  d <- abs(outer(truth$apex, apex_kept, "-"))
  d[d > tol] <- Inf
  while(any(is.finite(d))) {
    ij <- which(d == min(d), arr.ind = TRUE)[1,]
    m[ij[1]] <- ij[2]; d[ij[1],] <- Inf; d[,ij[2]] <- Inf
  }
  m
}
#Full peak areas above the straight line between the signal at the start and end of each peak's group (5-point means)
pk_areas <- function(pe, tt, y) {
  if(is.null(pe) || !nrow(pe)) return(numeric(0))
  n <- length(y); avg <- function(i) mean(y[max(1, i - 2):min(n, i + 2)])
  sapply(seq_len(nrow(pe)), function(k) {
    g <- pe$group == pe$group[k]; gs <- min(pe$ind_starts[g]); ge <- max(pe$ind_ends[g])
    s <- pe$ind_starts[k]; e <- pe$ind_ends[k]; ii <- s:e
    bl <- avg(gs) + (avg(ge) - avg(gs))*(tt[ii] - tt[gs])/(tt[ge] - tt[gs])
    v <- y[ii] - bl
    sum((v[-1] + v[-length(v)])/2*diff(tt[ii]))
  })
}
INFO_PAT <- c(S3 = "^Target peaks: only ", S4 = "smallest kept peak .* are of similar size", S5 = "no candidate reached an S/N ratio",
              S6 = "clearly larger peaks|candidate peaks are of similar size, with no clear drop",
              S7 = "ranking by the other measure", S8 = "edge of the selected time range", S9 = "has a dip below the baseline",
              S10 = "could not be merged", S11 = "detection was repeated", S12 = "no candidate peak could be ranked",
              CNT = "the peak table holds")
info_flags <- function(info) {
  l <- strsplit(info %||% "", "\n")[[1]]
  sapply(INFO_PAT, function(p) any(grepl(p, l)))
}

quiet <- function(e) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o }))
run_det <- function(d, ...) {
  gc(FALSE)
  t1 <- proc.time()[["elapsed"]]
  r <- tryCatch(quiet(chrom_detect(d, plotset = "none", ...)), error = function(e) e)
  el <- proc.time()[["elapsed"]] - t1
  list(res = if(inherits(r, "error")) NULL else r$results, err = if(inherits(r, "error")) conditionMessage(r) else NA_character_, secs = el)
}

#--- One trial --------------------------------------------------------------------------------------------------------------------
bench_trial <- function(family, seed, outdir) {
  g <- qc_mix(seed, family)
  d <- g$data; tr <- g$truth; im <- g$impurities; n <- nrow(tr)
  thr <- if(nrow(im)) sqrt(min(tr$height)*max(im$height)) else min(tr$height)/2
  runs <- list(manual = run_det(d),
               area = run_det(d, npeaks = n, npeaks_by = "area"),
               height = run_det(d, npeaks = n, npeaks_by = "height"),
               n2 = run_det(d, npeaks = min(n + 2, 100), npeaks_by = "area"),
               oracle = run_det(d, rej = c(wd = NA, pa = NA, sn = NA, ht = thr)))
  rows <- list(); comp <- list()
  for(v in names(runs)) {
    r <- runs[[v]]; pe <- r$res$Peak_Extents; tp <- r$res$Target_Peaks
    apex <- if(is.null(pe)) numeric(0) else pe$rt_finmax
    m <- match_apex(apex, tr)
    ar <- pk_areas(pe, d$Time, d$Signal)
    #impurities matched to kept peaks (with the same tolerance)
    un <- which(!seq_along(apex) %in% m)   #(kept peaks that are no compound)
    mi <- if(nrow(im)) match_apex(apex[un], data.frame(apex = im$apex, sd = im$sd)) else integer(0)
    un_imp <- un[stats::na.omit(mi)]
    n_fimp <- if(nrow(im)) sum(im$kind[!is.na(mi)] != "isolated") else 0L   #(kept tail/front impurities; 'mi' is per impurity)
    un_rest <- setdiff(un, un_imp)
    fr <- g$meta$front
    is_front <- if(all(is.na(fr))) rep(FALSE, length(un_rest)) else abs(apex[un_rest] - fr[['mu']]) <= 4*fr[['sd']] + 0.05
    w_c <- sqrt(tr$sd^2 + tr$tau^2)
    near_c <- vapply(apex[un_rest], function(a) any(a > tr$apex - 4*w_c & a < tr$apex + 4*w_c + 3*tr$tau), logical(1))
    #candidate fate of each compound (Target variants): the nearest candidate within the matching tolerance
    cst <- crk <- crs <- rep(NA, n)
    if(!is.null(tp$candidates)) {
      cm <- match_apex(tp$candidates$rt, tr)
      cst <- tp$candidates$status[cm]; crk <- tp$candidates$rank[cm]; crs <- tp$candidates$reason[cm]
    }
    fl <- info_flags(r$res$information)
    cand <- tp$candidates
    #merged impurities per kept peak (by matching merged candidates' apexes to impurity apexes)
    merged_imp_area <- rep(0, length(apex))
    if(!is.null(cand) && nrow(im)) {
      mc <- cand[cand$status %in% c("merged", "not_eligible", "filtered") & !is.na(cand$merged_into),]
      if(nrow(mc)) {
        mm <- match_apex(mc$rt, data.frame(apex = im$apex, sd = im$sd))
        for(i in which(!is.na(mm))) merged_imp_area[mc$merged_into[mm[i]]] <- merged_imp_area[mc$merged_into[mm[i]]] + im$area[i]
      }
    }
    rows[[v]] <- data.frame(variant = v, ok = !is.null(pe), err = r$err, secs = r$secs, n_rows = length(apex),
                            n_found = sum(!is.na(m)), n_false = length(apex) - sum(!is.na(m)), n_imp_kept = length(un_imp),
                            n_fimp_kept = n_fimp,
                            n_false_front = sum(is_front), n_false_near = sum(near_c & !is_front), n_false_other = sum(!near_c & !is_front),
                            n_pool = tp$summary$n_pool %||% NA_integer_, n_kept_sel = tp$summary$n_kept %||% NA_integer_,
                            level = tp$summary$level %||% NA_character_, lod_relaxed = tp$summary$lod_relaxed %||% NA,
                            gap = tp$summary$gap %||% NA_real_, n_merged = if(is.null(cand)) NA else sum(cand$status == "merged"),
                            n_baseline = if(is.null(cand)) NA else sum(cand$status == "baseline"),
                            n_runs = if(is.null(tp$runs)) NA else nrow(tp$runs), t(fl), stringsAsFactors = FALSE)
    comp[[v]] <- data.frame(variant = v, cmp = seq_len(n), apex = tr$apex, height = tr$height, area_true = tr$area, void = tr$void,
                            crit = tr$crit, ucrit = tr$ucrit, found = !is.na(m), row = m,
                            ptype = if(is.null(pe)) NA else pe$ptype[m], start = if(is.null(pe)) NA else pe$ind_starts[m],
                            end = if(is.null(pe)) NA else pe$ind_ends[m], area_meas = if(length(ar)) ar[m] else NA_real_,
                            merged_imp_area = if(length(ar)) merged_imp_area[m] else NA_real_, cand_status = cst, cand_rank = crk,
                            cand_reason = crs, stringsAsFactors = FALSE)
  }
  rows <- do.call(rbind, rows); rownames(rows) <- NULL
  comp <- do.call(rbind, comp); rownames(comp) <- NULL
  #design descriptors
  amin <- min(tr$area); hmin <- min(tr$height)
  iso <- im[im$kind == "isolated",]
  desc <- data.frame(family = family, seed = seed, n_true = n, hz = g$meta$hz, plates = g$meta$plates, void = g$meta$void,
                     crit = !is.na(g$meta$crit), n_imp = nrow(im), n_imp_fused = sum(im$kind != "isolated"),
                     sn_min = g$meta$sn_min, one_f = g$meta$one_f, drift = g$meta$drift, hump = !all(is.na(g$meta$hump)),
                     front = !all(is.na(g$meta$front)), front_amp = if(all(is.na(g$meta$front))) NA else g$meta$front[["a"]],
                     undersampled = g$meta$undersampled, near_tie_design = g$meta$near_tie,
                     imp_area_ratio = if(nrow(im)) max(im$area)/amin else 0, iso_area_ratio = if(nrow(iso)) max(iso$area)/amin else 0,
                     iso_height_ratio = if(nrow(iso)) max(iso$height)/hmin else 0, oracle_thr = thr,
                     ucrit = !is.na(g$meta$ucrit), u_ratio = g$meta$u_ratio, u_rs = g$meta$u_rs, u_after = g$meta$u_after,
                     u_rs_hh = g$meta$u_rs_hh %||% NA_real_, u_valley = g$meta$u_valley %||% NA_real_,
                     stringsAsFactors = FALSE)
  trial <- list(desc = desc, rows = rows, comp = comp)
  #failure checks (area variant and invariants)
  ra <- rows[rows$variant == "area",]; r2 <- rows[rows$variant == "n2",]
  fails <- c(error = any(!rows$ok[rows$variant != "oracle"]),
             recall = isTRUE(ra$n_found < n), false_sel = isTRUE(ra$n_false > 0),
             count = isTRUE(ra$ok && ra$n_rows != min(n, ra$n_pool)),
             n2 = isTRUE(r2$ok && (r2$n_rows != n || !r2$S3)), height_recall = isTRUE(rows$n_found[rows$variant == "height"] < n))
  trial$fails <- fails
  dir.create(file.path(outdir, "trials"), FALSE, TRUE)
  saveRDS(trial, file.path(outdir, "trials", sprintf("%s_%03d.rds", family, seed)))
  if(any(fails)) {
    dir.create(file.path(outdir, "fail"), FALSE, TRUE)
    saveRDS(list(gen = g, trial = trial, results = lapply(runs, function(r) r$res[c("Peak_Extents", "Target_Peaks", "information", "call")])),
            file.path(outdir, "fail", sprintf("%s_%03d.rds", family, seed)))
  }
  invisible(trial)
}

#--- Running in parallel ----------------------------------------------------------------------------------------------------------
bench_run <- function(outdir, families = FAMILIES, seeds = 1:100, workers = 3) {
  repo <- bench_repo(); script <- file.path(repo, "bench", "target_peaks_bench.R")
  dir.create(outdir, FALSE, TRUE)
  jobs <- expand.grid(seed = seeds, family = families, stringsAsFactors = FALSE)
  done <- file.exists(file.path(outdir, "trials", sprintf("%s_%03d.rds", jobs$family, jobs$seed)))
  jobs <- jobs[!done,]
  #(longest jobs first: 40 Hz and many compounds)
  cat(nrow(jobs), "trials to run with", workers, "workers\n")
  if(!nrow(jobs)) return(invisible())
  workers <- min(workers, 4L)   # keep the machine usable: at most 4 R workers
  cl <- parallel::makePSOCKcluster(workers)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterCall(cl, function(repo, script) {
    Sys.setenv(LCQC_REPO = repo)
    suppressMessages(devtools::load_all(repo, quiet = TRUE, export_all = TRUE))
    sys.source(script, envir = globalenv())
    TRUE
  }, repo, script)
  t1 <- Sys.time()
  out <- parallel::clusterApplyLB(cl, split(jobs, seq_len(nrow(jobs))), function(j, outdir) {
    tryCatch({ bench_trial(j$family, j$seed, outdir); "ok" }, error = function(e) paste("ERROR", j$family, j$seed, conditionMessage(e)))
  }, outdir)
  cat("done in", format(Sys.time() - t1), "\n")
  print(table(unlist(out) == "ok"))
  bad <- unlist(out)[unlist(out) != "ok"]; if(length(bad)) print(bad)
  invisible(out)
}

#--- Summary: every metric against its acceptance target ---------------------------------------------------------------------------
bench_summary <- function(outdir) {
  fs <- list.files(file.path(outdir, "trials"), "\\.rds$", full.names = TRUE)
  tl <- lapply(fs, readRDS)
  desc <- rbind_fill(lapply(tl, `[[`, "desc"))
  rows <- rbind_fill(lapply(tl, function(x) cbind(x$desc[c("family", "seed", "n_true")], x$rows)))
  comp <- rbind_fill(lapply(tl, function(x) cbind(x$desc[c("family", "seed")], x$comp)))
  wide <- merge(desc, reshape(rows[, c("family", "seed", "variant", "ok", "secs", "n_rows", "n_found", "n_false", "n_imp_kept", "n_fimp_kept",
                                       "n_false_front", "n_false_near", "n_false_other", "n_pool",
                                       "level", "lod_relaxed", "gap", "n_merged", "n_baseline", "n_runs", names(INFO_PAT))],
                              idvar = c("family", "seed"), timevar = "variant", direction = "wide"), by = c("family", "seed"))
  utils::write.csv(wide, file.path(outdir, "trials.csv"), row.names = FALSE)
  utils::write.csv(comp, file.path(outdir, "compounds.csv"), row.names = FALSE)
  M <- list()
  add <- function(fam, variant, metric, value, target, pass) M[[length(M) + 1]] <<- data.frame(family = fam, variant = variant, metric = metric,
                                                                                               value = value, target = target, pass = pass)
  sub <- function(v, f = NULL) { r <- rows[rows$variant == v,]; if(!is.null(f)) r <- r[r$family %in% f,]; r }
  rec <- function(v, f = NULL) { r <- sub(v, f); sum(r$n_found)/sum(r$n_true) }
  fsel <- function(v, f = NULL) { r <- sub(v, f); sum(r$n_false)/max(1, sum(r$n_rows)) }
  #Recall (top-N, area): overall >= 0.98; F1-F2 >= 0.995; F5 >= 0.95; per family both rankings
  add("all", "area", "recall", rec("area"), ">= 0.98", rec("area") >= 0.98)
  add("F1+F2", "area", "recall", rec("area", c("F1", "F2")), ">= 0.995", rec("area", c("F1", "F2")) >= 0.995)
  add("F5", "area", "recall", rec("area", "F5"), ">= 0.95", rec("area", "F5") >= 0.95)
  for(f in FAMILIES) {
    add(f, "area", "recall", rec("area", f), "report", NA)
    add(f, "height", "recall", rec("height", f), "report", NA)
    add(f, "area-height", "recall difference", rec("area", f) - rec("height", f), ">= 0 (area not worse)", rec("area", f) >= rec("height", f))
  }
  add("all", "height", "recall", rec("height"), "report", NA)
  #The same with a wider matching tolerance, max(0.02 min, w) with w = sqrt(sd^2 + tau^2): the apex of a broad tailing compound is flat,
  #so noise moves the detected apex by more than 0.5 sd although the right peak is kept (re-matched from the failing-trial files)
  relax <- function(v) {
    r <- rows[rows$variant == v,]; fnd <- r$n_found; fls <- r$n_false
    for(i in which(r$n_found < r$n_true | r$n_false > 0)) {
      f <- file.path(outdir, "fail", sprintf("%s_%03d.rds", r$family[i], r$seed[i]))
      if(!file.exists(f)) next
      x <- readRDS(f); pe <- x$results[[v]]$Peak_Extents; tr <- x$gen$truth
      if(is.null(pe)) next
      m <- match_apex(pe$rt_finmax, tr, tol = pmax(0.02, sqrt(tr$sd^2 + tr$tau^2)))
      fnd[i] <- sum(!is.na(m)); fls[i] <- nrow(pe) - sum(!is.na(m))
    }
    c(recall = sum(fnd)/sum(r$n_true), false = sum(fls)/sum(r$n_rows))
  }
  for(v in c("area", "height")) {
    rl <- relax(v)
    add("all", v, "recall, tolerance max(0.02 min, sqrt(sd^2 + tau^2))", rl[["recall"]], "report (>= 0.98 for area)", if(v == "area") rl[["recall"]] >= 0.98 else NA)
    add("all", v, "false selections, tolerance max(0.02 min, sqrt(sd^2 + tau^2))", rl[["false"]], "report (<= 0.01 for area)", if(v == "area") rl[["false"]] <= 0.01 else NA)
  }
  #False selections
  add("all", "area", "false selections", fsel("area"), "<= 0.01", fsel("area") <= 0.01)
  add("F4", "area", "false selections", fsel("area", "F4"), "<= 0.03", fsel("area", "F4") <= 0.03)
  for(f in FAMILIES) add(f, "area", "false selections", fsel("area", f), "report", NA)
  for(f in FAMILIES) add(f, "height", "false selections", fsel("height", f), "report", NA)
  #Errors
  for(v in c("manual", "area", "height", "n2", "oracle")) add("all", v, "runs with an error", sum(!sub(v)$ok), "0 (report)", sum(!sub(v)$ok) == 0)
  #Exact count when n_pool >= N (all three target variants)
  for(v in c("area", "height", "n2")) {
    r <- sub(v); r <- r[r$ok,]; np <- if(v == "n2") pmin(r$n_true + 2, 100) else r$n_true
    e <- r$n_pool >= np
    add("all", v, "exact count when n_pool >= N", mean(r$n_rows[e] == np[e]), "= 1", all(r$n_rows[e] == np[e]))
    add("all", v, "rows = min(N, n_pool)", mean(r$n_rows == pmin(np, r$n_pool)), "= 1", all(r$n_rows == pmin(np, r$n_pool)))
  }
  #N + 2: >= 95 % return n_true with S3 present
  r <- sub("n2"); r <- r[r$ok,]
  add("all", "n2", "returns n_true with S3", mean(r$n_rows == r$n_true & r$S3), ">= 0.95", mean(r$n_rows == r$n_true & r$S3) >= 0.95)
  add("all", "n2", "returns n_true", mean(r$n_rows == r$n_true), "report", NA)
  add("all", "n2", "S3 present", mean(r$S3), "report", NA)
  add("all", "n2", "returns more than n_true", mean(r$n_rows > r$n_true), "report", NA)
  add("all", "n2", "recall", sum(r$n_found)/sum(r$n_true), "report", NA)
  for(f in FAMILIES) { rf <- r[r$family == f,]; add(f, "n2", "returns n_true with S3", mean(rf$n_rows == rf$n_true & rf$S3), "report", NA) }
  #Boundary agreement vs the oracle (B compounds found by both)
  ca <- comp[comp$variant == "area",]; co <- comp[comp$variant == "oracle",]
  key <- paste(ca$family, ca$seed, ca$cmp); ko <- paste(co$family, co$seed, co$cmp)
  co <- co[match(key, ko),]
  b <- ca$found & co$found & ca$ptype %in% "B" & co$ptype %in% "B"
  agree <- abs(ca$start - co$start) <= 2 & abs(ca$end - co$end) <= 2 & abs(ca$area_meas/co$area_meas - 1) <= 0.01
  add("all", "area vs oracle", "B compounds: bounds within 2 pts and area within 1 %", mean(agree[b]), ">= 0.95", mean(agree[b]) >= 0.95)
  add("all", "area vs oracle", "B compounds compared", sum(b), "report", NA)
  add("all", "area vs oracle", "B compounds: bounds within 2 pts", mean((abs(ca$start - co$start) <= 2 & abs(ca$end - co$end) <= 2)[b]), "report", NA)
  #Area vs truth: compounds that merged an impurity (fused/shoulder take-over)
  mi <- ca$found & ca$merged_imp_area > 0
  err <- abs(ca$area_meas - (ca$area_true + ca$merged_imp_area))/ca$area_true
  add("all", "area", "median |area - (true + merged impurity)| / true, compounds with a merged impurity", stats::median(err[mi]), "<= 0.02",
      isTRUE(stats::median(err[mi]) <= 0.02))
  add("all", "area", "compounds with a merged impurity", sum(mi), "report", NA)
  add("all", "area", "median |area - true| / true, all found B compounds (F1-F2)", stats::median((abs(ca$area_meas - ca$area_true)/ca$area_true)[ca$found & ca$ptype %in% "B" & ca$family %in% c("F1", "F2")]), "report", NA)
  ra <- sub("area")
  add("all", "area", "trials with S10 (group split)", mean(ra$S10), "report", NA)
  #Warnings: S4 in designed near-ties (isolated impurity >= 50 % of the smallest compound's area); spurious S4
  ra <- merge(ra, desc[c("family", "seed", "iso_area_ratio", "imp_area_ratio", "iso_height_ratio")], by = c("family", "seed"))
  nt <- ra$iso_area_ratio >= 0.5
  non <- ra$imp_area_ratio < 0.5
  add("all", "area", "S4 in designed near-ties", mean(ra$S4[nt]), ">= 0.90", mean(ra$S4[nt]) >= 0.9)
  add("all", "area", "designed near-ties", sum(nt), "report", NA)
  add("all", "area", "spurious S4 (no impurity >= 50 % of the smallest compound)", mean(ra$S4[non]), "<= 0.05", mean(ra$S4[non]) <= 0.05)
  for(s in c("S5", "S6", "S7", "S8", "S9", "S10", "S11", "S12", "CNT")) add("all", "area", paste("trials with", s), mean(ra[[s]]), "report", NA)
  #Run time vs one Manual run
  rm_ <- sub("manual"); for(v in c("area", "height", "n2")) {
    rv <- sub(v); ratio <- rv$secs/rm_$secs[match(paste(rv$family, rv$seed), paste(rm_$family, rm_$seed))]
    add("all", v, "run time / Manual: median", stats::median(ratio), "<= 1.2", stats::median(ratio) <= 1.2)
    add("all", v, "run time / Manual: 95th percentile", stats::quantile(ratio, 0.95), "<= 3.2", stats::quantile(ratio, 0.95) <= 3.2)
  }
  add("all", "manual", "median run time (s)", stats::median(rm_$secs), "report", NA)
  M <- do.call(rbind, M)
  utils::write.csv(M, file.path(outdir, "summary.csv"), row.names = FALSE)
  print(M, right = FALSE, row.names = FALSE)
  O <- bench_options(rows, comp, desc)
  utils::write.csv(O, file.path(outdir, "options.csv"), row.names = FALSE)
  cat("\n--- Ranking-area options for unequal fused pairs (options.csv) ---\n")
  print(O, right = FALSE, row.names = FALSE)
  invisible(list(summary = M, options = O, trials = wide, rows = rows, comp = comp, desc = desc))
}

#The ranking-area options compared (options.csv), for the variants area and height: recall and false selections (overall and per
#family), recall of the designed unequal partner ('ucrit': F6, and F3 critical
#pairs with a height ratio below 0.5), the fraction of runs with a tail/front impurity in which one was kept, the trials whose recall
#is better, worse or the same as with area, and the run time relative to Manual
bench_options <- function(rows, comp, desc) {
  O <- list()
  addo <- function(fam, variant, metric, value) O[[length(O) + 1]] <<- data.frame(family = fam, variant = variant, metric = metric, value = value)
  fams <- intersect(FAMILIES, unique(rows$family))
  key <- function(d) paste(d$family, d$seed)
  ra0 <- rows[rows$variant == "area",]; rm0 <- rows[rows$variant == "manual",]
  for(v in intersect(OPT_VARIANTS, unique(rows$variant))) {
    for(f in c("all", fams)) {
      r <- rows[rows$variant == v & (f == "all" | rows$family == f),]
      addo(f, v, "trials", nrow(r))
      addo(f, v, "recall", sum(r$n_found)/sum(r$n_true))
      addo(f, v, "false selections", sum(r$n_false)/max(1, sum(r$n_rows)))
      addo(f, v, "runs with an error", sum(!r$ok))
      nf <- desc$n_imp_fused[match(key(r), key(desc))]
      addo(f, v, "runs with a tail/front impurity kept (of runs that have one)", mean(r$n_fimp_kept[nf > 0] > 0))
      addo(f, v, "runs with a tail/front impurity", sum(nf > 0))
      a0 <- ra0$n_found[match(key(r), key(ra0))]
      addo(f, v, "trials with better recall than area", sum(r$n_found > a0, na.rm = TRUE))
      addo(f, v, "trials with worse recall than area", sum(r$n_found < a0, na.rm = TRUE))
      addo(f, v, "trials with the same recall as area", sum(r$n_found == a0, na.rm = TRUE))
    }
    for(f in list("F3+F6" = c("F3", "F6"), F3 = "F3", F6 = "F6")) {
      cu <- comp[comp$variant == v & comp$ucrit %in% TRUE & comp$family %in% f,]
      nm <- paste(f, collapse = "+")
      addo(nm, v, "recall of the unequal partner (ucrit)", if(nrow(cu)) mean(cu$found) else NA_real_)
      addo(nm, v, "unequal partners", nrow(cu))
    }
    r <- rows[rows$variant == v,]
    ratio <- r$secs/rm0$secs[match(key(r), key(rm0))]
    addo("all", v, "run time / Manual: median", stats::median(ratio, na.rm = TRUE))
    addo("all", v, "run time / Manual: 95th percentile", stats::quantile(ratio, 0.95, na.rm = TRUE, names = FALSE))
  }
  do.call(rbind, O)
}

#--- Real data (spec 6.3) ---------------------------------------------------------------------------------------------------------
bench_real <- function(outdir) {
  repo <- bench_repo(); dir.create(outdir, FALSE, TRUE)
  out <- list()
  one <- function(src, ch_name, ch, pt) {
    ch <- as.data.frame(ch)[,1:2]; colnames(ch) <- c("Time", "Signal")
    ch <- ch[is.finite(ch$Time) & is.finite(ch$Signal),]
    nv <- nrow(pt); np <- min(nv, 100)
    man <- run_det(ch)
    rtc <- intersect(c("RTime", "RetTime", "R.Time", "Ret.Time"), names(pt))[1]   #(LabSolutions LC/GC: RTime; GCMSsolution: RetTime)
    vrt <- suppressWarnings(as.numeric(pt[[rtc]])); varea <- suppressWarnings(as.numeric(pt$Area))
    #(one row per ranking-area option for unequal fused pairs)
    rbind_fill(lapply(unname(TP_OPTIONS), function(o) {
      tgt <- run_det(ch, npeaks = np)
      pe <- tgt$res$Peak_Extents; sm <- tgt$res$Target_Peaks$summary
      m <- if(is.null(pe)) rep(NA, nv) else match_apex(pe$rt_finmax, data.frame(apex = vrt, sd = 0), tol = rep(0.02, nv))
      ar <- pk_areas(pe, ch$Time, ch$Signal)
      #area agreement: area percent of the matched peaks among the matched set, lcqc vs vendor
      ok <- !is.na(m)
      ap_err <- if(sum(ok) >= 2) {
        a1 <- ar[m[ok]]/sum(ar[m[ok]]); a2 <- varea[ok]/sum(varea[ok]); stats::median(abs(a1 - a2)/a2)
      } else NA
      fl <- info_flags(tgt$res$information)
      #the vendor's np largest peaks by area, and the kept peaks that are in the vendor table
      top <- order(-varea)[seq_len(np)]
      kept_in_vendor <- if(is.null(pe)) NA else mean(seq_len(nrow(pe)) %in% m)
      data.frame(source = src, channel = ch_name, option = o, n_vendor = nv, npeaks = np, ok = !is.null(pe), err = tgt$err, n_rows = if(is.null(pe)) NA else nrow(pe),
                 n_pool = sm$n_pool %||% NA, level = sm$level %||% NA, exact = !is.null(pe) && nrow(pe) == np,
                 rows_eq_min = !is.null(pe) && nrow(pe) == min(np, sm$n_pool %||% NA),
                 vendor_rt_matched = sum(ok), frac_vendor_matched = mean(ok), frac_vendor_topN_matched = mean(ok[top]),
                 frac_kept_in_vendor = kept_in_vendor, median_area_pct_relerr = ap_err,
                 secs_manual = man$secs, n_manual = if(is.null(man$res)) NA else nrow(man$res$Peak_Extents), secs_target = tgt$secs,
                 time_ratio = tgt$secs/man$secs, S3 = fl[["S3"]], S4 = fl[["S4"]], S9 = fl[["S9"]], S10 = fl[["S10"]], S11 = fl[["S11"]],
                 stringsAsFactors = FALSE)
    }))
  }
  for(f in 1:4) {
    x <- quiet(read_shim(file.path(repo, "inst", "extdata", paste0("exlc_shim", f, ".txt")), mode = "lc"))
    for(k in seq_along(x$ptable)) out[[length(out) + 1]] <- one(paste0("exlc_shim", f), names(x$ptable)[k], x$chromatogram[[k]], x$ptable[[k]])
  }
  #HELPER FILES test chromatograms: their LabSolutions/GCMSsolution ASCII exports (same runs) carry both the chromatogram and the
  #vendor peak table
  #(LCQC_HELPER_DIR: the HELPER FILES folder, for runs from a copy of the repo elsewhere; the exports are then looked for in
  #<LCQC_HELPER_DIR>/../../../Reports, the same place as from the repo)
  hdir <- Sys.getenv("LCQC_HELPER_DIR", file.path(repo, "..", "HELPER FILES"))
  tdir <- file.path(hdir, "Test chromatograms")
  rdir <- file.path(hdir, "..", "..", "..", "Reports")
  if(dir.exists(tdir) && dir.exists(rdir)) {
    idx <- list.files(rdir, "\\.txt$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    for(b in list.files(tdir, recursive = TRUE, full.names = TRUE)) {
      kind <- basename(dirname(b))
      hit <- idx[tolower(tools::file_path_sans_ext(basename(idx))) == tolower(tools::file_path_sans_ext(basename(b)))]
      #(the export whose header names this very data file)
      hit <- Filter(function(h) any(grepl(basename(b), readLines(h, n = 25, warn = FALSE, encoding = "latin1"), fixed = TRUE)), hit)
      #(an export with another name whose header names this data file, e.g. '<name>_FID_<date>.txt')
      if(!length(hit)) {
        stem <- sub("_[^_]*$", "", tools::file_path_sans_ext(basename(b)))
        cand <- idx[startsWith(tolower(basename(idx)), tolower(stem))]
        hit <- Filter(function(h) { l <- readLines(h, n = 25, warn = FALSE, encoding = "latin1"); any(startsWith(l, "Data File Name") & grepl(basename(b), l, fixed = TRUE)) }, cand)
      }
      if(!length(hit)) { out[[length(out) + 1]] <- data.frame(source = basename(b), channel = "(no export found)", stringsAsFactors = FALSE); next }
      mode <- switch(kind, "GC-FID" = "fid", "GC-MS" = "gcms", "LC" = "lc")
      x <- tryCatch(quiet(read_shim(hit[1], mode = mode)), error = function(e) e)
      if(inherits(x, "error") || !is.list(x$ptable)) {
        out[[length(out) + 1]] <- data.frame(source = basename(b), channel = paste("(export not read)", if(inherits(x, "error")) conditionMessage(x)), stringsAsFactors = FALSE); next
      }
      for(k in seq_along(x$ptable)) {
        pt <- x$ptable[[k]]
        if(!is.data.frame(pt) || !nrow(pt) || k > length(x$chromatogram)) next
        out[[length(out) + 1]] <- tryCatch(one(basename(b), names(x$ptable)[k], x$chromatogram[[k]], pt),
                                           error = function(e) data.frame(source = basename(b), channel = names(x$ptable)[k], err = conditionMessage(e)))
      }
    }
  }
  res <- rbind_fill(out)
  utils::write.csv(res, file.path(outdir, "real.csv"), row.names = FALSE)
  print(res)
  #(per option: the means over the channels of the vendor's top-N peaks matched and of the kept peaks that are in the vendor table)
  if("option" %in% names(res)) {
    ok <- !is.na(res$option)
    cat("\nPer option (means over", length(unique(paste(res$source, res$channel)[ok])), "channels):\n")
    print(stats::aggregate(cbind(frac_vendor_topN_matched, frac_kept_in_vendor) ~ option, data = res[ok,], FUN = function(x) mean(x, na.rm = TRUE), na.action = stats::na.pass))
  }
  invisible(res)
}

#--- Command line -----------------------------------------------------------------------------------------------------------------
bench_main <- function(a = commandArgs(TRUE)) {
  repo <- bench_repo()
  if(!length(a)) stop("Usage: Rscript bench/target_peaks_bench.R run|summary|real <outdir> [families] [seeds a:b] [workers]")
  outdir <- if(length(a) >= 2) a[2] else file.path(tempdir(), "tp_bench")
  suppressMessages(devtools::load_all(repo, quiet = TRUE, export_all = TRUE))
  switch(a[1],
         run = bench_run(outdir, families = if(length(a) >= 3) strsplit(a[3], ",")[[1]] else FAMILIES,
                         seeds = if(length(a) >= 4) eval(parse(text = a[4])) else 1:100, workers = if(length(a) >= 5) as.integer(a[5]) else 3),
         summary = bench_summary(outdir),
         real = bench_real(outdir),
         stop("Unknown command: ", a[1]))
}
if(sys.nframe() == 0L) bench_main()
