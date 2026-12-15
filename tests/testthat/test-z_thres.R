test_that("z_thres() works", {
  expect_equal(names(z_thres(lcqc::exlc1[,"Signal"], lag = 13, threshold = 4, influence = 0)), c("signals", "avgFilter", "stdFilter", "params"))
})

test_that("the fast z_thres() gives the same peak signals as the point-by-point calculation", {
  loop <- getFromNamespace(".z_thres_loop", "lcqc")
  set.seed(1)
  ys <- list(lcqc::exlc1[,"Signal"], c(rep(5, 300), rep(7, 300), 5 + rnorm(300), 1e7 + cumsum(rnorm(600, 0, 1e-3))),
             #missing values at the edges (a smoothed signal) and inside, and values too small for running sums
             c(NA, NA, NA, lcqc::exlc1[,"Signal"][-(1:3)], NA, NA), replace(rnorm(400), c(150, 151, 300), NA), 1e-164*c(rnorm(200), rnorm(200, 5)))
  for(y in ys) for(lag in c(1, 13, 60)) for(inf in c(0, 0.4)) {
    a <- z_thres(y, lag, 3, inf)
    b <- loop(y, lag, 3, inf)
    expect_identical(is.na(a$stdFilter), is.na(b$stdFilter))
    expect_identical(a$signals, b$signals)
    expect_equal(a$avgFilter, b$avgFilter, tolerance = 1e-9)
    expect_equal(a$stdFilter, b$stdFilter, tolerance = 1e-6)
  }
})
