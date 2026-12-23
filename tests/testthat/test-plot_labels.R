#Peak number labels of the chromatogram plots (R/plot_labels.R): placed when the plot is drawn

test_that("labels sit at a fixed gap above their markers, whatever the panel size", {
  place <- lcqc:::.lcqc_place_labels
  #Two isolated apices on panels of different sizes: the gap (points) is the same
  for(s in c(1, 3)) {
    p <- place(ax = c(100, 300)*s, ay = c(50, 120)*s, w = c(6, 6), h = c(8, 8), W = 400*s, H = 200*s, r = 2.4, g = 2)
    expect_equal(p$x, c(100, 300)*s)
    expect_equal(p$y - c(50, 120)*s, c(4.4, 4.4))
    expect_false(any(p$leader))
  }
  #Without a marker, the label clears the trace line (half its width) by the gap
  p <- place(ax = 100, ay = 50, w = 6, h = 8, W = 400, H = 200, cx = c(90, 100, 110), cy = c(0, 50, 0), lw = 1, g = 2)
  expect_equal(p$y, 53)
})

test_that("labels of neighbouring peaks do not overlap, stay in the panel and none is dropped", {
  place <- lcqc:::.lcqc_place_labels
  boxes_overlap <- function(p, w, h) {
    n <- length(p$x)
    any(vapply(seq_len(n), function(i) any(vapply(setdiff(seq_len(n), i), function(j)
      abs(p$x[i] - p$x[j]) < (w[i] + w[j])/2 && abs(p$y[i] - p$y[j]) < (h[i] + h[j])/2, logical(1))), logical(1)))
  }
  #A cluster of 8 apices 3 points apart (labels 12 points wide)
  ax <- 200 + 3*(0:7); ay <- c(60, 80, 70, 90, 65, 85, 75, 95)
  w <- rep(12, 8); h <- rep(8, 8)
  p <- place(ax, ay, w, h, W = 400, H = 200, r = 2, g = 2)
  expect_length(p$x, 8)
  expect_false(boxes_overlap(p, w, h))
  expect_true(all(p$y >= 0 & p$y + h <= 200 & p$x - w/2 >= 0 & p$x + w/2 <= 400))
  #(deterministic)
  expect_identical(place(ax, ay, w, h, W = 400, H = 200, r = 2, g = 2), p)
  #A label displaced from its apex gets a leader line
  expect_true(any(p$leader))
  #The tallest peak at the top edge of a low panel: its label stays inside (beside the marker)
  p <- place(ax = 100, ay = 195, w = 6, h = 8, W = 400, H = 200, r = 2, g = 2)
  expect_lte(p$y + 8, 200)
  #A label at the left edge is moved inside
  p <- place(ax = 1, ay = 50, w = 10, h = 8, W = 400, H = 200, r = 2, g = 2)
  expect_equal(p$x, 5)
})

test_that("the label of a fused peak stays above the trace of its taller neighbour", {
  place <- lcqc:::.lcqc_place_labels
  cx <- seq(0, 400, by = 0.5)
  cy <- 150*exp(-((cx - 200)/6)^2/2) + 30*exp(-((cx - 212)/5)^2/2) #(a shoulder at 212 on the flank of the peak at 200)
  ay <- cy[cx %in% c(200, 212)]
  p <- place(ax = c(200, 212), ay = ay, w = c(6, 6), h = c(8, 8), W = 400, H = 200, cx = cx, cy = cy, r = 2, g = 2)
  for(i in 1:2) {
    k <- cx >= p$x[i] - 4 & cx <= p$x[i] + 4
    expect_gte(p$y[i], max(cy[k]) + 2 - 1e-9)
  }
  #(and the trace does not pass between the shoulder's label and its apex without a leader line)
  expect_true(p$y[2] >= ay[2])
})

test_that("integ_plot, chrom_plot and icf_plot label every peak with the shared label layer and make room for the labels", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  ints <- lcqc:::wf_ints
  p <- q(integ_plot(ints, plot_max = TRUE, txt_max = TRUE))
  lab <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  expect_length(lab, 1)
  expect_s3_class(lab[[1]]$geom, "GeomLcqcPeakLabel")
  expect_equal(lab[[1]]$aes_params$label, ints$max_marks$peak) #(all peaks, none dropped)
  expect_gt(lab[[1]]$geom_params$marker_r, 0)
  #The y range reaches above the tallest apex by the labels' headroom (and the scale keeps its expansion)
  b <- ggplot2::ggplot_build(p)
  yr <- b$layout$panel_params[[1]]$y.range
  expect_gt(yr[2], max(ints$max_marks$orig_y, ints$orig_data$y) + 0.05*diff(range(ints$orig_data$y)))
  #Drawn: the labels are placed when the plot is drawn (all of them, on any device size)
  for(sz in c(4, 9)) {
    grDevices::pdf(NULL, width = sz, height = sz*0.6)
    grid::grid.newpage(); grid::grid.draw(ggplot2::ggplotGrob(p)); grid::grid.force()
    tg <- grid::grid.get("labels", grep = TRUE, global = TRUE)
    grDevices::dev.off()
    tg <- if(inherits(tg, "text")) tg else tg[[1]]
    expect_equal(tg$label, as.character(ints$max_marks$peak))
  }
  #chrom_plot: the apex labels only (other markers have none); lablim still blanks small peaks
  dt <- wf_detpeaks[["results"]]
  pc <- q(chrom_plot(dt[["Chromatogram"]], ptab = dt[["Peak_Extents"]], chrom_vars = c("Time", "Signal"), id = "peak", apex = "ind_finmax",
                     bound = c("ind_starts", "ind_ends"), draw = FALSE))
  lc <- Filter(function(l) inherits(l$geom, "GeomLcqcPeakLabel"), pc$layers)[[1]]
  expect_equal(sort(as.numeric(lc$aes_params$label)), sort(as.numeric(dt[["Peak_Extents"]][, "peak"])))
  pc2 <- q(chrom_plot(dt[["Chromatogram"]], ptab = dt[["Peak_Extents"]], chrom_vars = c("Time", "Signal"), id = "peak", apex = "ind_finmax",
                      lablim = 50, draw = FALSE))
  lc2 <- Filter(function(l) inherits(l$geom, "GeomLcqcPeakLabel"), pc2$layers)
  expect_lt(if(length(lc2)) length(lc2[[1]]$aes_params$label) else 0, length(lc$aes_params$label))
})

test_that("ggplotly draws the peak labels as text above the apex points", {
  skip_if_not_installed("plotly")
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  ints <- lcqc:::wf_ints
  p <- q(integ_plot(ints, plot_max = TRUE, txt_max = TRUE))
  #(no warning other than plotly's own about the aspect ratio, e.g. not "geom_...() has yet to be implemented in plotly")
  w <- character(0)
  pl <- withCallingHandlers(plotly::plotly_build(plotly::ggplotly(p)),
                            warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  expect_false(any(!grepl("Aspect ratio", w)))
  tr <- Filter(function(t) identical(t$mode, "text"), pl$x$data)
  expect_length(tr, 1)
  expect_equal(as.character(tr[[1]]$text), as.character(ints$max_marks$peak))
  expect_equal(tr[[1]]$textposition, "top center")
  expect_equal(as.numeric(tr[[1]]$y), as.numeric(ints$max_marks$orig_y))
})

test_that("a leader line does not run through another label when the labels can be placed otherwise", {
  place <- lcqc:::.lcqc_place_labels
  #Two close apices with wide labels (peak names), the right one taller, and a tall peak on the left that blocks
  #moving the left label to the left: the labels go side by side rather than one above the other
  cx <- seq(0, 400, by = 0.5)
  cy <- 150*exp(-((cx - 60)/2)^2/2) + 50*exp(-((cx - 100)/2)^2/2) + 60*exp(-((cx - 115)/2)^2/2)
  ax <- c(100, 115); ay <- c(50, 60); w <- c(40, 40); h <- c(8, 8)
  p <- place(ax, ay, w, h, W = 400, H = 200, cx = cx, cy = cy, r = 2, g = 2)
  for(i in which(p$leader)) {
    ex <- min(max(ax[i], p$x[i] - w[i]/2), p$x[i] + w[i]/2); ey <- p$y[i]
    s <- seq(0.05, 0.95, length.out = 50); sx <- ax[i] + s*(ex - ax[i]); sy <- ay[i] + s*(ey - ay[i])
    j <- 3 - i
    expect_false(any(sx > p$x[j] - w[j]/2 & sx < p$x[j] + w[j]/2 & sy > p$y[j] & sy < p$y[j] + h[j]))
  }
  #(and the labels do not overlap; side by side they are kept apart by more than a gap)
  expect_true(abs(p$x[1] - p$x[2]) >= 40 + 2 || abs(p$y[1] - p$y[2]) >= 8)
})

test_that("labels are drawn on zoomed plots (some peaks outside the panel) and their descenders keep the gap", {
  q <- function(x) { sink(nullfile()); on.exit(sink()); x }
  ints <- lcqc:::wf_ints
  ints$max_marks$peak <- c("Biphenyl", rep("ppp", nrow(ints$max_marks) - 1))[seq_len(nrow(ints$max_marks))]
  p <- q(integ_plot(ints, plot_max = TRUE, txt_max = TRUE))
  #Zoom in on the first peak only: the labels outside the panel are left out, the others keep their font size
  xr <- range(ints$max_marks$x); x1 <- sort(ints$max_marks$x)[1:2]
  pz <- suppressMessages(p + ggplot2::coord_cartesian(xlim = c(x1[1] - 0.01*diff(xr), mean(x1))))
  grDevices::pdf(NULL, width = 7, height = 4)
  grid::grid.newpage(); expect_no_error(grid::grid.draw(ggplot2::ggplotGrob(pz))); grid::grid.force()
  tg <- grid::grid.get("labels", grep = TRUE, global = TRUE)
  grDevices::dev.off()
  tg <- if(inherits(tg, "text")) tg else tg[[1]]
  expect_equal(length(tg$label), sum(ints$max_marks$x <= mean(x1) & ints$max_marks$x >= x1[1] - 0.01*diff(xr)))
  expect_true(all(is.finite(tg$gp$fontsize)) && length(unique(tg$gp$fontsize)) == 1)
  #A label with descenders ('p', 'y') is drawn above the bottom of its box by its descent, so that the descenders keep
  #the gap to the marker as well
  lab_y <- function(lab) {
    gt <- grid::gTree(lab = lab, x = 0.5, y = 0.3, col = "black", fontsize = 11, fontface = 1, family = "", cx = NULL, cy = NULL,
                      r = 2, lw = 0, gap = 0.25, cl = "lcqc_peaklab")
    grDevices::pdf(NULL, width = 4, height = 3); on.exit(grDevices::dev.off())
    grid::grid.newpage()
    out <- grid::makeContent(gt)
    dsc <- grid::convertHeight(grid::grobDescent(grid::textGrob(lab, gp = grid::gpar(fontsize = 11))), "points", valueOnly = TRUE)
    c(y = grid::convertY(grid::getGrob(out, "labels")$y, "points", valueOnly = TRUE), dsc = dsc)
  }
  a <- lab_y("1"); b <- lab_y("Biphenyl")
  expect_gt(b[["dsc"]], 0.5)
  expect_equal(b[["y"]] - a[["y"]], b[["dsc"]] - a[["dsc"]], tolerance = 1e-6)
})
