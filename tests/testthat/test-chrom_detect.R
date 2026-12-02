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
