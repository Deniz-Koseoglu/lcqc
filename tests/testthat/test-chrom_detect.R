test_that("chrom_detect() works", {
  sink(nullfile())
  res <- chrom_detect(simlc1)
  sink()
  expect_equal(names(res), c("results","plots"))
})

test_that("a peak that shares a boundary with its neighbour is never typed baseline-resolved", {
  for(d in list(lcqc::exlc1, lcqc::exlc3, lcqc::exlc11)) {
    det <- suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))); out }))
    pe <- det$results$Peak_Extents; n <- nrow(pe)
    shared_l <- c(FALSE, pe$ind_starts[-1] == pe$ind_ends[-n])
    shared_r <- c(pe$ind_ends[-n] == pe$ind_starts[-1], FALSE)
    expect_false(any(pe$ptype == "B" & (shared_l | shared_r)))
    expect_false(any(shared_l & pe$lb_type == "B"))
    expect_false(any(shared_r & pe$rb_type == "B"))
  }
})

test_that("S/N and minimum height are measured from the peak's own baseline, so a signal offset does not change them", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  d <- lcqc::simlc1
  off <- d; off[[2]] <- off[[2]] + 1e5
  a <- q(chrom_detect(d, vars = colnames(d)[1:2], plotset = "none"))$results$Peak_Extents
  b <- q(chrom_detect(off, vars = colnames(off)[1:2], plotset = "none"))$results$Peak_Extents
  expect_equal(nrow(a), nrow(b))
  expect_equal(a$sn_ratio, b$sn_ratio, tolerance = 1e-6)
  #a S/N filter removes the same peaks with and without the offset
  ra <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(sn = 50), plotset = "none"))$results$Peak_Extents
  rb <- q(chrom_detect(off, vars = colnames(off)[1:2], rej = c(sn = 50), plotset = "none"))$results$Peak_Extents
  expect_equal(ra$ind_finmax, rb$ind_finmax)
})

test_that("FastChrom ('auto' or a number) only moves peak boundaries inwards and never past the apex", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  for(d in list(lcqc::exlc1, lcqc::exlc3)) {
    a <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), plotset = "none"))$results$Peak_Extents
    for(fc in list("auto", 1)) {
      b <- q(chrom_detect(d, vars = colnames(d)[1:2], rej = c(wd = NA), fchrom = fc, plotset = "none"))$results$Peak_Extents
      expect_true(all(b$ind_starts < b$ind_finmax & b$ind_finmax < b$ind_ends))
      #no peak is lost, and no peak gets wider
      expect_equal(b$ind_finmax, a$ind_finmax)
      expect_true(all(b$ind_starts >= a$ind_starts & b$ind_ends <= a$ind_ends))
      #a boundary never moves inside the peak's inflection points
      expect_true(all(is.na(b$ind_linf) | b$ind_starts < b$ind_linf))
      expect_true(all(is.na(b$ind_rinf) | b$ind_ends > b$ind_rinf))
    }
  }
  expect_error(chrom_detect(lcqc::exlc1, vars = colnames(lcqc::exlc1)[1:2], fchrom = "wide", plotset = "none"))
})
