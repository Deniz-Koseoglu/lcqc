#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# INTERNAL: peak number labels placed above the peak apices of a chromatogram plot (chrom_plot, integ_plot, icf_plot)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The labels are placed when the plot is drawn, in points on the device, so that:
# - the gap between a label and its apex marker is the same at any data range, plot size and aspect ratio
#   (the marker radius plus a gap proportional to the text size);
# - a label never covers the chromatogram trace, the apex markers or another label: it is moved sideways (by about half
#   its width, then a whole width) or raised, whichever moves it least; a label that ends up away from its apex is
#   joined to it by a thin leader line (no label is dropped);
# - labels stay inside the panel (the y axis gets only the headroom that the labels above the tallest peaks need,
#   estimated for a panel 6.5 in wide and at most 0.4 times as high, as in the report; on a smaller or flatter panel a
#   label that would leave the panel is put beside its apex or kept at the top edge).
#plotly (ggplotly in the app) draws the labels as text above the apex points ("top center").

#Radius (points) of a ggplot2 point marker of size 'size', shape 'shape' and stroke 'stroke' (as drawn by GeomPoint)
.lcqc_marker_radius <- function(size, shape = 19, stroke = 0.5) {
  if(!length(size) || !is.finite(size) || size <= 0) return(0)
  fs <- size*ggplot2::.pt + stroke*ggplot2::.stroke/2
  fs*(if(shape %in% 20) 0.25 else 0.375) #(pch 20 is 2/3 the size of pch 19)
}

#Upper envelope of a trace (the highest point in each of 'nbin' bins of x): a compact copy of the trace for label placement
.lcqc_trace_envelope <- function(x, y, nbin = 4000) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  if(!length(x)) return(NULL)
  if(length(x) > nbin) {
    bin <- findInterval(x, seq(min(x), max(x), length.out = nbin + 1), rightmost.closed = TRUE)
    hi <- tapply(seq_along(y), bin, function(r) r[which.max(y[r])])
    x <- x[hi]; y <- y[hi]
  }
  o <- order(x)
  data.frame(x = x[o], y = y[o])
}

#Places labels (all coordinates in points from the lower left corner of the panel). ax, ay: apex positions; w, h: label
#widths and heights; W, H: panel size; cx, cy: trace (sorted by cx); r: marker radius; lw: half the line width of the
#trace; g: gap between a label and what it must not touch. Labels are placed one by one; each takes the candidate
#position that moves it least from its natural place (centred above its apex), costed as the vertical shift plus 1.2
#times the sideways shift, with large penalties for leaving the panel, for a position from which the trace passes
#between the label and its apex, and for a leader line that would cross another label (or a label that would cover the
#leader line of another; half as much for a leader line that would cross another). Candidates: above the apex
#(centred, shifted by about half and a whole label width, or just clear of a label already placed nearby), or beside
#the marker; each is raised until it clears the trace, the markers (within a gap of the label) and the labels already
#placed. The labels are placed in a few orders (the tallest peaks first, from the left, from
#the right; only the first when 'multi' is FALSE or there are many labels) and the layout with the lowest total cost
#is kept. Returns the label centres (x), bottoms (y) and whether a leader line is drawn.
.lcqc_place_labels <- function(ax, ay, w, h, W, H, cx = NULL, cy = NULL, r = 0, lw = 0, g = 2, multi = TRUE) {
  n <- length(ax)
  if(!n) return(list(x = ax, y = ay + max(r, lw) + g, leader = logical(0)))
  pad <- g/2; padh <- 1.5*g #(labels side by side are kept 3 gaps (about a space) apart, so that two numbers or names do not read as one)
  rr <- max(r, lw)
  has_tr <- length(cx) > 1
  #Highest point of the trace between L and R (interpolated at both ends)
  trace_max <- function(L, R) {
    if(!has_tr || R < cx[1] || L > cx[length(cx)]) return(-Inf)
    k <- cx > L & cx < R
    max(c(cy[k], stats::approx(cx, cy, xout = c(L, R), rule = 2, ties = max)$y))
  }
  #Does the trace pass between apex i and the nearest point of a label box (l, r, b, t)?
  separated <- function(i, l, R, b, t) {
    if(!has_tr) return(FALSE)
    ex <- min(max(ax[i], l), R); ey <- min(max(ay[i], b), t)
    if(abs(ex - ax[i]) < 1e-6) return(FALSE)
    k <- cx > min(ax[i], ex) & cx < max(ax[i], ex) & abs(cx - ax[i]) > rr
    any(cy[k] - lw > ay[i] + (ey - ay[i])*(cx[k] - ax[i])/(ex - ax[i]) + 0.5)
  }
  #The leader line of label i with box (l, R, b, t): from the marker edge to the nearest point of the box (as drawn)
  leader_seg <- function(i, l, R, b, t) {
    ex <- min(max(ax[i], l), R); ey <- if(b > ay[i]) b else min(max(ay[i], b), t)
    a <- atan2(ey - ay[i], ex - ax[i])
    c(ax[i] + (rr + 0.5)*cos(a), ay[i] + (rr + 0.5)*sin(a), ex - 0.8*cos(a), ey - 0.8*sin(a))
  }
  #Number of boxes (rows of bx: left, right, bottom, top) that a segment (x1, y1, x2, y2) passes through
  sfr <- seq(0, 1, length.out = 24)
  seg_hits <- function(s, bx) {
    bx <- bx[bx[, 1] < max(s[1], s[3]) & bx[, 2] > min(s[1], s[3]) & bx[, 3] < max(s[2], s[4]) & bx[, 4] > min(s[2], s[4]), , drop = FALSE]
    if(!nrow(bx)) return(0)
    px <- s[1] + sfr*(s[3] - s[1]); py <- s[2] + sfr*(s[4] - s[2])
    sum(colSums(outer(px, bx[, 1], ">") & outer(px, bx[, 2], "<") & outer(py, bx[, 3], ">") & outer(py, bx[, 4], "<")) > 0)
  }
  #Number of segments (rows of sg: x1, y1, x2, y2) that segment s crosses
  seg_cross <- function(s, sg) {
    if(!nrow(sg)) return(0)
    sg <- sg[pmax(sg[, 1], sg[, 3]) > min(s[1], s[3]) & pmin(sg[, 1], sg[, 3]) < max(s[1], s[3]) &
               pmax(sg[, 2], sg[, 4]) > min(s[2], s[4]) & pmin(sg[, 2], sg[, 4]) < max(s[2], s[4]), , drop = FALSE]
    if(!nrow(sg)) return(0)
    orient <- function(ax_, ay_, bx_, by_, cx_, cy_) sign((bx_ - ax_)*(cy_ - ay_) - (by_ - ay_)*(cx_ - ax_))
    d1 <- orient(s[1], s[2], s[3], s[4], sg[, 1], sg[, 2]); d2 <- orient(s[1], s[2], s[3], s[4], sg[, 3], sg[, 4])
    d3 <- orient(sg[, 1], sg[, 2], sg[, 3], sg[, 4], s[1], s[2]); d4 <- orient(sg[, 1], sg[, 2], sg[, 3], sg[, 4], s[3], s[4])
    sum(d1*d2 < 0 & d3*d4 < 0)
  }
  #Is a leader line drawn for label i with box (l, R, b, t)? (when it is not next to its marker, another apex is as
  #near to it as its own, or the trace lies in between)
  needs_leader <- function(i, l, R, b, t) {
    dst <- sqrt(pmax(l - ax, 0, ax - R)^2 + pmax(b - ay, 0, ay - t)^2)
    dst[i] - rr > g + 0.6*h[i] || (dst[i] > 0 && any(dst[-i] <= dst[i])) || separated(i, l, R, b, t)
  }
  place <- function(ord) {
    bx <- ax; by <- ay + rr + g; lead <- logical(n); total <- 0
    box <- matrix(NA_real_, n, 4) #left, right, bottom, top of the placed labels
    segs <- matrix(NA_real_, 0, 4) #the leader lines of the placed labels
    for(i in ord) {
      nat <- ay[i] + rr + g
      dxs <- c(0, -1, 1, -2, 2)*0.55*w[i]
      pl <- which(!is.na(box[, 1]))
      if(length(pl)) {
        clr <- c(box[pl, 1] - padh - w[i]/2, box[pl, 2] + padh + w[i]/2) - ax[i]
        dxs <- c(dxs, clr[abs(clr) <= 1.6*w[i] + r] + sign(clr[abs(clr) <= 1.6*w[i] + r])*0.01)
      }
      cand <- rbind(cbind(dxs, nat), cbind(c(-1, 1)*(rr + g + w[i]/2), ay[i] - h[i]/2))
      beside <- seq_len(nrow(cand)) > length(dxs)
      best <- c(NA, NA, Inf)
      for(k in seq_len(nrow(cand))) {
        x0 <- if(W > w[i]) min(max(ax[i] + cand[k, 1], w[i]/2), W - w[i]/2) else W/2
        L <- x0 - w[i]/2; R <- x0 + w[i]/2
        b <- max(cand[k, 2], trace_max(L - g, R + g) + lw + g)
        mk <- ax + r > L - g & ax - r < R + g #apex markers under (or within a gap beside) the label
        if(any(mk)) b <- max(b, ay[mk] + r + g)
        repeat {
          ov <- which(box[, 1] < R + padh & box[, 2] > L - padh & box[, 3] < b + h[i] + pad & box[, 4] > b - pad)
          if(!length(ov)) break
          b <- max(box[ov, 4]) + g
        }
        if(beside[k] && b > ay[i]) next #(a label beside its marker only where it can stay next to it)
        bt <- min(b, H - h[i]) #(as it would be kept inside the panel)
        cross <- 0
        if(length(pl) && needs_leader(i, L, R, bt, bt + h[i])) {
          ls <- leader_seg(i, L, R, bt, bt + h[i])
          cross <- seg_hits(ls, box[pl, , drop = FALSE]) + 0.5*seg_cross(ls, segs) #(crossing another leader line costs half as much)
        }
        if(nrow(segs)) {
          cb <- matrix(c(L - pad, R + pad, bt - pad, bt + h[i] + pad), 1)
          ns <- which(pmax(segs[, 1], segs[, 3]) > cb[1] & pmin(segs[, 1], segs[, 3]) < cb[2] & pmax(segs[, 2], segs[, 4]) > cb[3] & pmin(segs[, 2], segs[, 4]) < cb[4])
          for(j in ns) cross <- cross + (seg_hits(segs[j, ], cb) > 0)
        }
        cost <- abs(b - nat) + 1.2*abs(x0 - ax[i]) + 100*max(0, b + h[i] - H) + 20*h[i]*separated(i, L, R, b, b + h[i]) + 20*h[i]*cross
        if(cost < best[3] - 1e-9) best <- c(x0, b, cost)
      }
      total <- total + best[3]
      bx[i] <- best[1]
      by[i] <- max(0, min(best[2], H - h[i]))
      box[i, ] <- c(bx[i] - w[i]/2, bx[i] + w[i]/2, by[i], by[i] + h[i])
      lead[i] <- needs_leader(i, box[i, 1], box[i, 2], box[i, 3], box[i, 4])
      if(lead[i]) segs <- rbind(segs, leader_seg(i, box[i, 1], box[i, 2], box[i, 3], box[i, 4]))
    }
    list(x = bx, y = by, leader = lead, cost = total)
  }
  ords <- list(order(-ay, ax))
  if(multi && n > 1 && n <= 60) ords <- c(ords, list(order(ax, -ay), order(-ax, -ay)))
  res <- NULL
  for(o in ords) {
    p <- place(o)
    if(is.null(res) || p$cost < res$cost - 1e-6) res <- p
  }
  res[c("x", "y", "leader")]
}

#Draws the labels: the placement is made at drawing time, when the panel size is known
#' @exportS3Method grid::makeContent
makeContent.lcqc_peaklab <- function(x) {
  W <- grid::convertWidth(grid::unit(1, "npc"), "points", valueOnly = TRUE)
  H <- grid::convertHeight(grid::unit(1, "npc"), "points", valueOnly = TRUE)
  lab <- x$lab
  keep <- which(is.finite(x$x) & is.finite(x$y) & x$x >= 0 & x$x <= 1 & !is.na(lab) & nzchar(lab))
  if(!length(keep) || !is.finite(W) || !is.finite(H) || W <= 0 || H <= 0) return(grid::setChildren(x, grid::gList()))
  n0 <- length(lab) #(the per-label values are recycled to all labels before the ones outside the panel are dropped)
  rep_n <- function(v) rep_len(v, n0)[keep]
  lab <- lab[keep]; col <- rep_n(x$col); fs <- rep_n(x$fontsize); ff <- rep_n(x$fontface); fam <- rep_n(x$family)
  gps <- lapply(seq_along(lab), function(i) grid::gpar(fontsize = fs[i], fontface = ff[i], fontfamily = fam[i]))
  tgs <- lapply(seq_along(lab), function(i) grid::textGrob(lab[i], gp = gps[[i]]))
  w <- vapply(tgs, function(t) grid::convertWidth(grid::grobWidth(t), "points", valueOnly = TRUE), numeric(1))
  #(the height of a label includes the descenders of its letters, e.g. of 'p' and 'y' in a peak name: the text is drawn
  #that much above the bottom of its box, so that the descenders keep the gap to the marker too)
  dsc <- vapply(tgs, function(t) grid::convertHeight(grid::grobDescent(t), "points", valueOnly = TRUE), numeric(1))
  h <- vapply(tgs, function(t) grid::convertHeight(grid::grobHeight(t), "points", valueOnly = TRUE), numeric(1)) + dsc
  g <- x$gap*stats::median(fs)
  ax <- x$x[keep]*W; ay <- x$y[keep]*H
  #(only the part of the trace within reach of the labels)
  cx <- x$cx*W; cy <- x$cy*H
  if(length(cx)) {
    near <- which(cx >= -max(w) - g & cx <= W + max(w) + g)
    near <- sort(unique(c(near, near - 1, near + 1)))
    near <- near[near >= 1 & near <= length(cx)]
    cx <- cx[near]; cy <- cy[near]
  }
  p <- .lcqc_place_labels(ax, ay, w, h, W, H, cx = cx, cy = cy, r = x$r, lw = x$lw, g = g)
  txt <- grid::textGrob(lab, x = grid::unit(p$x, "points"), y = grid::unit(p$y + dsc, "points"), hjust = 0.5, vjust = 0,
                        gp = grid::gpar(col = col, fontsize = fs, fontface = ff, fontfamily = fam), name = "labels")
  kids <- grid::gList(txt)
  if(any(p$leader)) {
    l <- which(p$leader)
    #From the edge of the marker to the nearest point of the label's lower edge (or side)
    ex <- pmin(pmax(ax[l], p$x[l] - w[l]/2), p$x[l] + w[l]/2)
    ey <- ifelse(p$y[l] > ay[l], p$y[l], pmin(pmax(ay[l], p$y[l]), p$y[l] + h[l]))
    ang <- atan2(ey - ay[l], ex - ax[l])
    sx <- ax[l] + (max(x$r, x$lw) + 0.5)*cos(ang); sy <- ay[l] + (max(x$r, x$lw) + 0.5)*sin(ang)
    ex <- ex - 0.8*cos(ang); ey <- ey - 0.8*sin(ang)
    seg <- grid::segmentsGrob(grid::unit(sx, "points"), grid::unit(sy, "points"), grid::unit(ex, "points"), grid::unit(ey, "points"),
                              gp = grid::gpar(col = col[l], lwd = 0.6), name = "leaders")
    kids <- grid::gList(seg, txt)
  }
  grid::setChildren(x, kids)
}

#The geom: text, drawn by makeContent.lcqc_peaklab
GeomLcqcPeakLabel <- ggplot2::ggproto("GeomLcqcPeakLabel", ggplot2::GeomText,
  optional_aes = "ymax", #(the label headroom, so that the y scale makes room for the labels)
  draw_panel = function(data, panel_params, coord, trace = NULL, marker_r = 0, trace_lw = 0, gap = 0.25, na.rm = FALSE) {
    d <- coord$transform(data, panel_params)
    tr <- if(length(trace) && nrow(trace)) coord$transform(trace, panel_params) else NULL
    grid::gTree(lab = as.character(data$label), x = d$x, y = d$y,
                col = scales::alpha(d$colour, d$alpha), fontsize = d$size*ggplot2::.pt,
                fontface = d$fontface, family = if(is.null(d$family)) "" else d$family,
                cx = tr$x, cy = tr$y, r = marker_r, lw = trace_lw, gap = gap,
                name = grid::grobName(prefix = "lcqc_peaklab"), cl = "lcqc_peaklab")
  }
)

#plotly (ggplotly): the labels are drawn as text above the apex points
#' @exportS3Method plotly::geom2trace
geom2trace.GeomLcqcPeakLabel <- function(data, params, p) {
  class(data) <- c("GeomText", setdiff(class(data), "GeomLcqcPeakLabel"))
  tr <- plotly::geom2trace(data, params, p)
  tr$textposition <- "top center"
  tr
}

#The y value up to which the plot must reach so that the labels fit above the peaks: the labels are placed as at drawing
#time on a panel of 'W' x 'H' points (6.5 in wide and at most 0.4 times as high, the report's chromatogram) with
#estimated text sizes, and the top of the y range is raised until the highest label fits (the y scale keeps its default
#expansion of 5 % on both sides). Returns the highest apex when no more room is needed.
.lcqc_label_headroom <- function(x, y, label, fs, trace = NULL, r = 0, lw = 0, gap = 0.25, xlim = NULL, asprat = NULL) {
  W <- 6.5*72.27
  H <- W*min(if(is.numeric(asprat) && length(asprat) == 1 && is.finite(asprat) && asprat > 0) asprat else 0.4, 0.4)
  w <- nchar(as.character(label))*0.56*fs; h <- (0.72 + 0.22*grepl("[gjpqy,;()]", as.character(label)))*fs; g <- gap*stats::median(fs)
  ty <- if(length(trace)) trace$y else numeric(0)
  lo <- min(c(y, ty), na.rm = TRUE); top <- max(c(y, ty), na.rm = TRUE)
  xr <- if(is.numeric(xlim) && length(xlim) == 2 && all(is.finite(xlim))) xlim else range(c(x, if(length(trace)) trace$x), na.rm = TRUE)
  xr <- xr + c(-1, 1)*0.05*diff(xr)
  if(!is.finite(lo) || !is.finite(top) || top <= lo || !all(is.finite(xr)) || diff(xr) <= 0) return(top)
  ytop <- top
  for(it in 1:30) {
    yr <- c(lo, ytop) + c(-1, 1)*0.05*(ytop - lo)
    px <- function(v) (v - xr[1])/diff(xr)*W
    py <- function(v) (v - yr[1])/diff(yr)*H
    p <- .lcqc_place_labels(px(x), py(y), w, h, W, Inf, cx = if(length(trace)) px(trace$x), cy = if(length(trace)) py(trace$y), r = r, lw = lw, g = g, multi = FALSE)
    inx <- x >= xr[1] & x <= xr[2]
    over <- if(any(inx)) max(p$y[inx] + h[inx]) + g - H else -Inf
    if(over <= 0.25) break
    ytop <- ytop + over/H*diff(yr)
  }
  ytop
}

#The peak label layer of a chromatogram plot. x, y: apex positions (data units); label: the labels (peaks with an
#empty or missing label are not labelled); colour: one colour or one per peak; size: text size (mm; NULL for the
#ggplot2 default); trace_x, trace_y: the chromatogram (or the upper envelope of all drawn traces), which the labels
#must not cover; trace_linewidth: its line width (ggplot2 linewidth, mm); marker_size, marker_shape: the apex markers
#drawn with geom_point (marker_size 0 for none); xlim: the
#displayed x range (NULL for the whole trace); asprat: aspect ratio of the panel. Returns NULL when there is nothing to label.
.lcqc_peak_label_layer <- function(x, y, label, colour = "black", size = NULL, trace_x = NULL, trace_y = NULL,
                                   trace_linewidth = 0.5, marker_size = 0, marker_shape = 19, xlim = NULL, asprat = NULL) {
  keep <- is.finite(x) & is.finite(y) & !is.na(label) & nzchar(as.character(label))
  if(!any(keep)) return(NULL)
  if(length(colour) > 1) colour <- colour[keep]
  label <- label[keep]
  trace <- if(length(trace_x) && length(trace_y)) .lcqc_trace_envelope(trace_x, trace_y) else NULL
  r <- .lcqc_marker_radius(marker_size, marker_shape)
  lw <- trace_linewidth*ggplot2::.pt*72.27/96/2 #(half the line width in points)
  fs <- (if(is.null(size)) 3.87 else size)*ggplot2::.pt
  d <- data.frame(x = x[keep], y = y[keep])
  ytop <- .lcqc_label_headroom(d$x, d$y, label, fs, trace = trace, r = r, lw = lw, xlim = xlim, asprat = asprat)
  d$lab_top <- if(is.finite(ytop) && ytop > max(c(d$y, trace$y), na.rm = TRUE)) ytop else d$y
  params <- list(label = label, colour = colour, na.rm = TRUE, trace = trace, marker_r = r, trace_lw = lw)
  if(!is.null(size)) params$size <- size
  aes_x <- "x"; aes_y <- "y"; aes_top <- "lab_top"
  ggplot2::layer(geom = GeomLcqcPeakLabel, stat = "identity", position = "identity", data = d,
                 mapping = ggplot2::aes(x = .data[[aes_x]], y = .data[[aes_y]], ymax = .data[[aes_top]]),
                 inherit.aes = FALSE, show.legend = FALSE, params = params)
}
