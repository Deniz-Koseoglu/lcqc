test_that("dtprep() works", {
  res <- dtprep(wf_detpeaks)
  expect_equal(sort(names(res)), sort(c("main_df", "type_df", "grp_df", "grp_blines", "acc_tops", "peak_list")))
})

test_that("integration works with smoothing 'none' for the signal and/or the derivatives (columns are found by name)", {
  q <- function(e) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- e)); out }))
  for(s in list(c("tri", "none"), c("none", "tri"), c("none", "none"))) {
    det <- q(chrom_detect(lcqc::exlc1, vars = c("Time", "Signal"), smooth = s, rej = c(wd = NA), plotset = "none"))
    chrom <- det$results$Chromatogram
    expect_equal(colnames(chrom)[4:8], c(paste0("Smooth_", s[1]), "FDs", "SDs", "FDs_smooth", "SDs_smooth"))
    prep <- q(dtprep(det))
    expect_equal(prep$grp_blines$sd, chrom[prep$grp_blines$ind, "SDs_smooth"])
    expect_true(is.data.frame(q(chrom_skim(det, plotset = "none"))$integ_res))
  }
})
