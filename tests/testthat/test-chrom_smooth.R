test_that("chrom_smooth() works", {
  input <- simlc5[,"Signal"]
  res_tri <- chrom_smooth(input, method = "tri")
  res_sg <- chrom_smooth(input, method = "sg_quad")
  expect_vector(c(res_tri, res_sg))
  expect_equal(length(c(res_tri, res_sg)), length(input)*2)
})

test_that("Savitzky-Golay smoothing leaves out the incomplete ends instead of pulling them towards zero", {
  y <- 1000 + sin(seq_len(60))
  s <- chrom_smooth(y, method = "sg_quad", pts = 7, passes = 1)
  expect_true(all(is.na(s[c(1:3, 58:60)])))
  expect_true(all(abs(s[4:57] - 1000) < 2))
  #too few points for the window and passes: a plain message (for every method)
  for(m in c("sg_quad", "tri")) expect_error(chrom_smooth(1:5, method = m, pts = 7, passes = 2), class = "lcqc_detect_error")
})

test_that("rectangular and triangular smoothing give the point-by-point moving averages (missing values counted as 0)", {
  #(the moving averages are computed for all points at once; this is the former point-by-point calculation)
  ref <- function(x, method, pts, passes) {
    ssig <- rep(NA, length(x)); h <- (pts-1)/2; ps <- seq(-h, h); cs <- c(seq_len(h+1), rev(seq_len(h)))
    for(i in seq_len(passes)) {
      a <- min(which(!is.na(if(i==1) x else ssig))) + h; b <- max(which(!is.na(if(i==1) x else ssig))) - h
      inp <- if(i==1) x else ssig
      ssig[c(1:a, b:length(ssig))] <- NA
      for(j in a:b) ssig[j] <- if(method=="rect") sum(inp[j+ps], na.rm = TRUE)/(2*h+1) else sum(cs*inp[j+ps], na.rm = TRUE)/sum(cs)
    }
    ssig
  }
  set.seed(1); y <- c(NA, NA, cumsum(rnorm(300)) * 1e3 + 5e5, NA); y[150] <- NA
  for(m in c("rect", "tri")) for(p in list(c(3, 1), c(7, 3), c(11, 2))) {
    expect_identical(chrom_smooth(y, method = m, pts = p[1], passes = p[2]), ref(y, m, p[1], p[2]))
  }
  expect_identical(chrom_smooth(1:40, method = "rect", pts = 5, passes = 2), ref(1:40, "rect", 5, 2))
})
