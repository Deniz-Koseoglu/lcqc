test_that("chrom_skim() works", {
  skim_input <- wf_detpeaks
  sink(nullfile())
  res <- chrom_skim(skim_input)
  sink()
  expect_true(all(c("orig_data","indiv_bln","grp_bln","integ_res","max_marks","information", "call") %in% names(res)))
})

test_that("chrom_skim() integrates a pair whose skim cannot be fitted by Perpendicular Drop, and says so", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  pd <- q(chrom_skim(wf_detpeaks, method = "pdrop", plotset = "none"))
  local_mocked_bindings(exskim = function(...) stop("L-BFGS-B needs finite values of 'fn'"))
  ex <- q(chrom_skim(wf_detpeaks, method = "exskim", dyson = 1.5, skim = NA, plotset = "none"))
  expect_equal(ex$integ_res$pa, pd$integ_res$pa)
  expect_match(ex$information, "Exponential Skim (ES) could not be fitted for ", fixed = TRUE)
  expect_match(ex$information, "peak pair(s) (apex retention times ", fixed = TRUE)
  expect_match(ex$information, "spread across 5 groups")
})

test_that("a Gaussian skim on the tail mirrors the one on the front, and the areas of a skimmed group add up", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  g <- function(t, tr, s, H) H*exp(-(t - tr)^2/(2*s^2))
  truth <- c(parent = 150*0.08, rider = 8*0.025)*sqrt(2*pi)
  for (tl in c(TRUE, FALSE)) {
    set.seed(11); tt <- seq(0, 8, by = 0.004)
    y <- g(tt, 4, 0.08, 150) + g(tt, if (tl) 4.27 else 3.73, 0.025, 8) + g(tt, 1.5, 0.05, 60) + rnorm(length(tt), 0, 0.002)
    det <- q(chrom_detect(data.frame(Time = tt, Signal = y), plotset = "none"))
    pd <- q(chrom_skim(det, method = "pdrop", plotset = "none"))$integ_res
    for (m in c("tskim", "exskim", "gskim")) {
      ir <- q(chrom_skim(det, method = m, plotset = "none"))$integ_res
      i <- which(ir$group %in% ir$group[duplicated(ir$group)])
      expect_equal(sum(ir$pa[i]), sum(pd$pa[i]), tolerance = 1e-8, info = m)
    }
    #(before, the tail skim started at the rider's apex: parent +2.1%, rider -71%, group 0.9% too large)
    expect_equal(ir$integ_rb[i[1]], if (tl) "GT" else "GF")
    pr <- ir$pa[if (tl) i else rev(i)]
    expect_equal(pr[1], truth[["parent"]], tolerance = 0.01)
    expect_equal(pr[2], truth[["rider"]], tolerance = 0.01)
  }
})

#Synthetic chromatograms for the skim tests below (5 Hz, offset 500, noise 0.2; EMG parents normalised to their height)
skim_chrom <- function(h, mu, s, tau = NA, drift = 0, seed = 11) {
  tt <- seq(0, 6, by = 1/300)
  pk <- function(i) {
    if (is.na(tau[i])) return(h[i]*exp(-(tt - mu[i])^2/(2*s[i]^2)))
    f <- exp((s[i]/tau[i])^2/2 - (tt - mu[i])/tau[i])*pnorm((tt - mu[i])/s[i] - s[i]/tau[i])
    h[i]*f/max(f)
  }
  set.seed(seed)
  y <- Reduce(`+`, lapply(seq_along(h), pk)) + rnorm(length(tt), 0, 0.2) + drift*tt + 500
  sink(nullfile()); on.exit(sink())
  chrom_detect(data.frame(Time = tt, Signal = y), plotset = "none")
}

test_that("a 1:5 rider: Dyson ratio from the baseline, empty criteria, Gaussian fit to the parent only, height and AH above the skim", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  det <- skim_chrom(h = c(1000, 200), mu = c(3, 3.15), s = c(0.05, 0.033))
  pd <- q(chrom_skim(det, method = "pdrop", plotset = "none"))$integ_res
  expect_equal(nrow(pd), 2)
  #(the Dyson ratio was measured above the valley: 28.9 instead of 4.7, and the rider was skimmed at the default criteria)
  for (m in c("tskim", "exskim", "gskim")) {
    ir <- q(chrom_skim(det, method = m, plotset = "none"))$integ_res
    expect_equal(ir$integ_rb[1], "PD", info = m)
    expect_match(ir$failed_conds[1], "6", info = m)
  }
  #(an empty Dyson criterion switched every skim off)
  gs <- q(chrom_skim(det, method = "gskim", dyson = NA, plotset = "none"))
  ir <- gs$integ_res
  expect_equal(ir$integ_rb[1], "GT")
  expect_match(gs$information, "An empty (NA) skim criterion was not applied.", fixed = TRUE)
  expect_equal(sum(ir$pa), sum(pd$pa), tolerance = 1e-8)
  #(the Gaussian was fitted up to the valley, over the rider's leading edge: rider -7.2%)
  expect_equal(ir$pa[2], 200*0.033*sqrt(2*pi), tolerance = 0.03)
  #(the rider's height came from the group baseline, 212.8, and the AH plate number was 31% too high)
  expect_equal(ir$pk_ht, c(1000, 200), tolerance = 0.03)
  expect_equal(ir$acc_apex_rt[2], 3.15, tolerance = 0.002)
  expect_equal(ir$pk_ht[1], q(chrom_skim(det, method = "pdrop", plotset = "none"))$integ_res$pk_ht[1])
  tp <- q(chrom_tplate(det, method = "AH", pa = ir$pa, ph = ir$pk_ht, prt = ir$acc_apex_rt))$results
  expect_equal(tp$N_AH[2], (3.15/0.033)^2, tolerance = 0.05)
  expect_error(chrom_tplate(det, method = "AH", pa = ir$pa, ph = 1), "their length must equal")
})

test_that("tangent tail skim on a tailing parent is kept, chained skims add up, and the integration type keeps both boundaries", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  #(the 40% test ran over the whole rider region along the parent's tail and rejected the tangent: rider +35% by drop line)
  det <- skim_chrom(h = c(1000, 100), mu = c(3, 3.4), s = c(0.05, 0.033), tau = c(0.075, NA))
  ir <- q(chrom_skim(det, method = "tskim", dyson = 1, plotset = "none"))$integ_res
  expect_equal(ir$integ_rb[1], "TT")
  expect_lt(abs(ir$pa[2]/(100*0.033*sqrt(2*pi)) - 1), 0.354)
  #(small rider on the front of a medium one on the front of the main peak: the tangent skims lost 0.006% of the group)
  det <- skim_chrom(h = c(15, 150, 1000), mu = c(2.66, 2.8, 3), s = c(0.025, 0.033, 0.05))
  pd <- q(chrom_skim(det, method = "pdrop", plotset = "none"))$integ_res
  ir <- q(chrom_skim(det, method = "tskim", dyson = 2, plotset = "none"))$integ_res
  expect_equal(ir$integ_rb[1:2], c("TF", "TF"))
  expect_equal(sum(ir$pa), sum(pd$pa), tolerance = 1e-10)
  #(two tail riders: the first rider's type was overwritten by the drop line to the second)
  det <- skim_chrom(h = c(1000, 100, 50), mu = c(3, 3.2, 3.35), s = c(0.05, 0.033, 0.033))
  ir <- q(chrom_skim(det, method = "tskim", dyson = 5, plotset = "none"))$integ_res
  expect_equal(ir$integ_rb, c("TT", "PD", "B"))
  expect_equal(ir$integ_type, c("TS", "TS", "PD"))
})

test_that("Gaussian skim on the slow side of a tailing parent, and a skimmed child's apex searched between its inflection points", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  #(the Gaussian fitted to the top of the tailing parent fell off too fast under the rider: +146% without the guard, +59% with it;
  #the rider sits where it has a top of its own: at +4 sd it has none and detection merges it into the parent)
  det <- skim_chrom(h = c(1000, 200), mu = c(3, 3.22), s = c(0.05, 0.03), tau = c(0.08, NA), seed = 3)
  ir <- q(chrom_skim(det, method = "gskim", dyson = 1, plotset = "none"))$integ_res
  expect_equal(ir$integ_lb[2], "GT")
  expect_lt(abs(ir$pa[2]/(200*0.03*sqrt(2*pi)) - 1), 0.75)
  #(the apex above the skim was taken anywhere in the child's span, here next to its start, outside its inflection points)
  d <- read.csv(system.file("extdata", "exlc9.csv", package = "lcqc"))
  det <- q(chrom_detect(d, plotset = "none"))
  ir <- q(chrom_skim(det, method = "gskim", dyson = 1, plotset = "none"))$integ_res
  pe <- det$results$Peak_Extents
  ch <- which(ir$integ_lb %in% "GT")
  expect_true(length(ch) > 0)
  expect_true(all(ir$acc_apex_rt[ch] >= pe$rt_linf[ch] & ir$acc_apex_rt[ch] <= pe$rt_rinf[ch]))
  expect_true(all(ir$pk_ht[ch] > 0 & ir$pk_ht[ch] <= 1.01*pe$pk_ht[ch]))
})
