#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Pure-R engine of the column performance report (see 'lcqc_render'): the report is drawn with 'grid' on a cairo PDF
#device, so neither Quarto nor LaTeX is needed. A small flow layout stacks blocks (headings, 'label: value' columns,
#plots, tables) on A4 pages, continues long tables on the following pages and draws the header and footer on each page.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Texts of the report in the three languages of the templates (ASCII-only source: non-ASCII letters are escaped)
.rpt_labels <- function(lang = "en") {
  L <- list(
    en = c(title1 = "LC Column", title2 = "Performance Report", oper = "Operator:",
           shipped = "This column is shipped in:", docnum = "Document Number:", prod = "Product Information",
           method = "Analytical Method", sn = "Serial Number:", pn = "Part Number:", desc = "Description:",
           bn = "Batch Number:", mp = "Mobile Phase:", bp = "Back Pressure:", flow = "Flow Rate:",
           temp = "Temperature:", inj = "Injection Volume:", tmix = "Test Mix:", obs = "Observed Values",
           spec = "Specification", colmets = "Column-Specific Metrics", tpa = "Total Peak Analysis (TPA)",
           page = "Page %d of %d", cont = "continued", peak = "Peak", gen = "Generated with LCQC %s"),
    ru = c(
           title1 = "\u041e\u0442\u0447\u0451\u0442 \u043e \u043f\u0440\u043e\u0438\u0437\u0432\u043e\u0434\u0438\u0442\u0435\u043b\u044c\u043d\u043e\u0441\u0442\u0438",
           title2 = "\u0416\u0425-\u043a\u043e\u043b\u043e\u043d\u043a\u0438",
           oper = "\u041e\u043f\u0435\u0440\u0430\u0442\u043e\u0440:",
           shipped = "\u041a\u043e\u043b\u043e\u043d\u043a\u0430 \u043f\u043e\u0441\u0442\u0430\u0432\u043b\u044f\u0435\u0442\u0441\u044f \u0432:",
           docnum = "\u041d\u043e\u043c\u0435\u0440 \u0434\u043e\u043a\u0443\u043c\u0435\u043d\u0442\u0430:",
           prod = "\u0418\u043d\u0444\u043e\u0440\u043c\u0430\u0446\u0438\u044f \u043e \u043f\u0440\u043e\u0434\u0443\u043a\u0442\u0435",
           method = "\u0410\u043d\u0430\u043b\u0438\u0442\u0438\u0447\u0435\u0441\u043a\u0438\u0439 \u043c\u0435\u0442\u043e\u0434",
           sn = "\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440:",
           pn = "\u041d\u043e\u043c\u0435\u0440 \u0434\u0435\u0442\u0430\u043b\u0438:",
           desc = "\u041e\u043f\u0438\u0441\u0430\u043d\u0438\u0435:",
           bn = "\u041d\u043e\u043c\u0435\u0440 \u043f\u0430\u0440\u0442\u0438\u0438:",
           mp = "\u041f\u043e\u0434\u0432\u0438\u0436\u043d\u0430\u044f \u0444\u0430\u0437\u0430:",
           bp = "\u041e\u0431\u0440\u0430\u0442\u043d\u043e\u0435 \u0434\u0430\u0432\u043b\u0435\u043d\u0438\u0435:",
           flow = "\u0421\u043a\u043e\u0440\u043e\u0441\u0442\u044c \u043f\u043e\u0442\u043e\u043a\u0430:",
           temp = "\u0422\u0435\u043c\u043f\u0435\u0440\u0430\u0442\u0443\u0440\u0430:",
           inj = "\u041e\u0431\u044a\u0451\u043c \u0438\u043d\u0436\u0435\u043a\u0446\u0438\u0438:",
           tmix = "\u0422\u0435\u0441\u0442\u043e\u0432\u0430\u044f \u0441\u043c\u0435\u0441\u044c:",
           obs = "\u041d\u0430\u0431\u043b\u044e\u0434\u0430\u0435\u043c\u044b\u0435 \u0437\u043d\u0430\u0447\u0435\u043d\u0438\u044f",
           spec = "\u0421\u043f\u0435\u0446\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u044f",
           colmets = "\u0421\u043f\u0435\u0446\u0438\u0444\u0438\u0447\u0435\u0441\u043a\u0438\u0435 \u043c\u0435\u0442\u0440\u0438\u043a\u0438 \u043a\u043e\u043b\u043e\u043d\u043a\u0438",
           tpa = "\u041f\u043e\u043b\u043d\u044b\u0439 \u0430\u043d\u0430\u043b\u0438\u0437 \u043f\u0438\u043a\u043e\u0432 (TPA)",
           page = "\u0421\u0442\u0440\u0430\u043d\u0438\u0446\u0430 %d \u0438\u0437 %d",
           cont = "\u043f\u0440\u043e\u0434\u043e\u043b\u0436\u0435\u043d\u0438\u0435", peak = "\u041f\u0438\u043a",
           gen = "\u0421\u043e\u0437\u0434\u0430\u043d\u043e \u0432 LCQC %s"),
    tr = c(title1 = "LC Kolon", title2 = "Performans Raporu", oper = "Operat\u00f6r:",
           shipped = "Bu kolon \u015fu ortamda g\u00f6nderilmektedir:", docnum = "Belge Numaras\u0131:",
           prod = "\u00dcr\u00fcn Bilgileri", method = "Analitik Y\u00f6ntem", sn = "Seri Numaras\u0131:",
           pn = "Par\u00e7a Numaras\u0131:", desc = "A\u00e7\u0131klama:", bn = "Parti Numaras\u0131:",
           mp = "Mobil Faz:", bp = "Geri Bas\u0131n\u00e7:", flow = "Ak\u0131\u015f H\u0131z\u0131:",
           temp = "S\u0131cakl\u0131k:", inj = "Enjeksiyon Hacmi:", tmix = "Test Kar\u0131\u015f\u0131m\u0131:",
           obs = "G\u00f6zlemlenen De\u011ferler", spec = "Spesifikasyon",
           colmets = "Kolona \u00d6zg\u00fc Metrikler", tpa = "Toplam Pik Analizi (TPA)", page = "Sayfa %d / %d",
           cont = "devam", peak = "Pik", gen = "LCQC %s ile olu\u015fturulmu\u015ftur"))
  if(!lang %in% names(L)) lang <- "en"
  L[[lang]]
}

#Page geometry in inches (A4 portrait, the margins of the report template). Heights are measured from the page bottom.
.rpt_geom <- function() {
  pw <- 8.27; ph <- 11.69; mx <- 12/25.4
  list(pw = pw, ph = ph, x = mx, w = pw - 2*mx, top = ph - 30/25.4, bot = 30/25.4,
       head_rule = ph - 0.93, foot_rule = 1.09, gap = 0.10)
}

#Text helpers --------------------------------------------------------------------------------------------------
.rpt_gp <- function(size = 10, face = "plain", family = "sans", col = "black") {
  grid::gpar(fontsize = size, fontface = face, fontfamily = family, col = col, lineheight = 1)
}

#Width of a label (character or plotmath expression) in inches on the open device
.rpt_tw <- function(lab, gp) {
  if(is.character(lab) && (is.na(lab) || !nzchar(lab))) return(0)
  grid::convertWidth(grid::grobWidth(grid::textGrob(lab, gp = gp)), "in", valueOnly = TRUE)
}

#Word wrap of a text to a width in inches; line breaks in the text are kept. Returns the lines
.rpt_wrap <- function(txt, width, gp) {
  txt <- as.character(txt)
  if(length(txt) != 1 || is.na(txt)) txt <- ""
  sp <- .rpt_tw("a a", gp) - .rpt_tw("aa", gp)
  out <- character()
  paras <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  if(!length(paras)) paras <- ""
  for(para in paras) {
    words <- strsplit(para, " +")[[1]]
    words <- words[nzchar(words)]
    if(!length(words)) { out <- c(out, ""); next }
    ww <- vapply(words, .rpt_tw, numeric(1), gp = gp, USE.NAMES = FALSE)
    line <- words[1]; lw <- ww[1]
    for(k in seq_along(words)[-1]) {
      if(lw + sp + ww[k] <= width) {
        line <- paste(line, words[k]); lw <- lw + sp + ww[k]
      } else {
        out <- c(out, line); line <- words[k]; lw <- ww[k]
      }
    }
    out <- c(out, line)
  }
  out
}

#A viewport given in inches (x from the left, 'top' from the page bottom)
.rpt_vp <- function(x, top, w, h) {
  grid::viewport(x = grid::unit(x, "in"), y = grid::unit(top - h, "in"), width = grid::unit(w, "in"),
                 height = grid::unit(h, "in"), just = c("left", "bottom"))
}

.rpt_text <- function(lab, x, y, gp, just = c("left", "bottom")) {
  grid::grid.text(lab, x = grid::unit(x, "in"), y = grid::unit(y, "in"), just = just, gp = gp)
}

.rpt_line <- function(x0, x1, y, lwd = 1, col = "black") {
  grid::grid.lines(x = grid::unit(c(x0, x1), "in"), y = grid::unit(c(y, y), "in"), gp = grid::gpar(lwd = lwd, col = col, lineend = "butt"))
}

#Blocks --------------------------------------------------------------------------------------------------------
#Every block is a list with its height 'h' (inches) and a function draw(x, top, w) that draws it with its top edge at 'top'.

.rpt_spacer <- function(h = 0.1) list(type = "spacer", h = h, draw = function(x, top, w) invisible())

.rpt_pagebreak <- function() list(type = "pagebreak", h = 0, draw = function(x, top, w) invisible())

#Section heading (kept together with the block that follows it)
.rpt_heading <- function(txt, size = 11.5) {
  list(type = "heading", h = size/72*1.7, keep_next = TRUE,
       draw = function(x, top, w) .rpt_text(txt, x, top - size/72*1.25, .rpt_gp(size, "bold")))
}

#A full-width rule
.rpt_rule <- function(lwd = 1.3, h = 0.12) {
  list(type = "rule", h = h, draw = function(x, top, w) .rpt_line(x, x + w, top - h/2, lwd = lwd))
}

#One column of 'label: value' rows under a heading. 'tails' is an optional list (named by row number) of text pieces
#list(c(text, fontface), ...) that follow the value of that row (used for the italic 'v/v').
.rpt_kv_col <- function(heading, labs, vals, w, size = 10, tails = list()) {
  gp <- .rpt_gp(size); lh <- size/72*1.22; rgap <- size/72*0.42
  hh <- 11.5/72*1.7 + 0.16
  labw <- max(vapply(labs, .rpt_tw, numeric(1), gp = gp)) + 0.22
  valw <- max(w - labw, 1)
  rows <- lapply(seq_along(labs), function(i) {
    lines <- .rpt_wrap(vals[i], valw, gp)
    tl <- tails[[as.character(i)]]
    tail_newline <- FALSE
    if(!is.null(tl)) {
      tlw <- sum(vapply(tl, function(p) .rpt_tw(p[1], .rpt_gp(size, p[2])), numeric(1)))
      if(.rpt_tw(lines[length(lines)], gp) + tlw > valw) tail_newline <- TRUE
    }
    list(lines = lines, tail = tl, tail_newline = tail_newline, n = length(lines) + tail_newline)
  })
  h <- hh + sum(vapply(rows, function(r) r$n*lh + rgap, numeric(1)))
  draw <- function(x, top) {
    .rpt_text(heading, x, top - 11.5/72*1.25, .rpt_gp(11.5, "bold"))
    y <- top - hh
    for(i in seq_along(rows)) {
      r <- rows[[i]]
      .rpt_text(labs[i], x, y - lh*0.82, gp)
      for(k in seq_along(r$lines)) .rpt_text(r$lines[k], x + labw, y - lh*(k - 1) - lh*0.82, gp)
      if(!is.null(r$tail)) {
        kx <- if(r$tail_newline) 0 else .rpt_tw(r$lines[length(r$lines)], gp)
        ky <- y - lh*(length(r$lines) - 1 + r$tail_newline) - lh*0.82
        for(p in r$tail) {
          gpp <- .rpt_gp(size, p[2]); .rpt_text(p[1], x + labw + kx, ky, gpp); kx <- kx + .rpt_tw(p[1], gpp)
        }
      }
      y <- y - r$n*lh - rgap
    }
  }
  list(h = h, draw = draw)
}

#Two 'label: value' columns side by side (product information and analytical method)
.rpt_kv_pair <- function(left, right, w) {
  list(type = "kv", h = max(left$h, right$h),
       draw = function(x, top, w) { left$draw(x, top); right$draw(x + w/2, top) })
}

#A paragraph with a bold lead-in label, wrapped to the full width (the test mix of a report with many peaks).
#It is paginated line by line like the rows of a table, so a very long paragraph continues on the next page.
.rpt_paragraph <- function(label, txt, w, size = 10) {
  gp <- .rpt_gp(size); lh <- size/72*1.25
  labw <- .rpt_tw(label, .rpt_gp(size, "bold")) + 0.1
  lines <- .rpt_wrap(txt, w - labw, gp)
  list(type = "table", split = TRUE, n = length(lines), row_h = rep(lh, length(lines)), head_h = 0,
       h = length(lines)*lh + 0.05,
       draw_rows = function(i, j, x, top, w, first = TRUE) {
         if(first) .rpt_text(label, x, top - lh*0.82, .rpt_gp(size, "bold"))
         for(k in i:j) .rpt_text(lines[k], x + labw, top - lh*(k - i) - lh*0.82, gp)
       })
}

#Height (inches) that a ggplot grob needs at a given width when its panel has the aspect ratio 'asp'
.rpt_plot_height <- function(g, width, asp) {
  fixed <- function(u) {
    ut <- grid::unitType(u)
    sum(vapply(which(ut != "null"), function(i) grid::convertUnit(u[i], "in", valueOnly = TRUE), numeric(1)))
  }
  pw <- max(width - fixed(g$widths), 0.5)
  fixed(g$heights) + pw*asp
}

#A plot (ggplot object) drawn at the full width; 'asp' is the aspect ratio of its panel. A plot that would be
#taller than a page is drawn narrower (centred) so that it fits.
.rpt_plot <- function(plot, w, asp) {
  g <- ggplot2::ggplotGrob(plot)
  G <- .rpt_geom(); avail <- G$top - G$bot
  pw <- w; h <- .rpt_plot_height(g, pw, asp)
  while(h > avail && pw > 1) { pw <- pw*0.95; h <- .rpt_plot_height(g, pw, asp) }
  list(type = "plot", h = h, draw = function(x, top, w) {
    grid::pushViewport(.rpt_vp(x + (w - pw)/2, top, pw, h)); grid::grid.draw(g); grid::popViewport()
  })
}

#A row of plots side by side (the TPA plots, two per row)
.rpt_plot_row <- function(plots, w, asp, ncol = 2, gap = 0.25) {
  cw <- (w - gap*(ncol - 1))/ncol
  gs <- lapply(plots, ggplot2::ggplotGrob)
  hs <- vapply(gs, .rpt_plot_height, numeric(1), width = cw, asp = asp)
  h <- max(hs)
  list(type = "plotrow", h = h + 0.12, draw = function(x, top, w) {
    for(i in seq_along(gs)) {
      grid::pushViewport(.rpt_vp(x + (i - 1)*(cw + gap), top, cw, hs[i])); grid::grid.draw(gs[[i]]); grid::popViewport()
    }
  })
}

#The legend of the TPA plots: line samples with their labels in one centred row (one below the other when the row
#would be wider than the page). It is kept with the block that follows it.
.rpt_legend <- function(labs, cols, ltys = rep("solid", length(labs)), w, size = 10) {
  gp <- .rpt_gp(size); lh <- size/72*1.7
  tws <- vapply(labs, .rpt_tw, numeric(1), gp = gp)
  ew <- 0.4 + 0.12 + tws                       #width of one entry: line sample, gap, label
  horiz <- sum(ew) + 0.4*(length(labs) - 1) <= w
  sample_line <- function(x0, y, i) grid::grid.lines(x = grid::unit(c(x0, x0 + 0.4), "in"), y = grid::unit(c(y, y), "in"),
                                                     gp = grid::gpar(col = cols[i], lwd = 2, lty = ltys[i]))
  list(type = "legend", h = if(horiz) lh + 0.08 else length(labs)*lh + 0.08, keep_next = TRUE,
       draw = function(x, top, w) {
         if(horiz) {
           x0 <- x + (w - (sum(ew) + 0.4*(length(labs) - 1)))/2; y <- top - 0.04 - lh/2
           for(i in seq_along(labs)) {
             sample_line(x0, y, i); .rpt_text(labs[i], x0 + 0.52, y, gp, just = c("left", "centre"))
             x0 <- x0 + ew[i] + 0.4
           }
         } else {
           x0 <- x + (w - max(ew))/2
           for(i in seq_along(labs)) {
             y <- top - 0.04 - lh*(i - 0.5)
             sample_line(x0, y, i); .rpt_text(labs[i], x0 + 0.52, y, gp, just = c("left", "centre"))
           }
         }
       })
}

#A table that can continue on the following pages (its heading(s) and column header are repeated).
#body: character matrix; head: list of column labels (character or plotmath expression); widths: column widths (inches);
#groups: optional list of list(label =, col =) headings drawn above the table at the left edge of column 'col';
#rules: draw the top, header and bottom rules; bold_head: bold column labels; wrap_col: column whose text is wrapped.
.rpt_table <- function(body, head, widths, size = 10, groups = NULL, rules = TRUE, bold_head = FALSE, wrap_col = 1L,
                       cont = NULL) {
  body <- as.matrix(body); storage.mode(body) <- "character"
  body[is.na(body)] <- ""
  gp <- .rpt_gp(size); lh <- size/72*1.15; padv <- size/72*0.25; padx <- 0.06
  cells <- lapply(seq_len(nrow(body)), function(i) {
    ln <- if(is.na(wrap_col)) "" else .rpt_wrap(body[i, wrap_col], widths[wrap_col] - 2*padx, gp)
    list(lines = ln, h = length(ln)*lh + padv)
  })
  gh <- if(length(groups)) 11.5/72*1.7 + 0.03 else 0
  hh <- lh + padv + 0.03
  list(type = "table", split = TRUE, n = nrow(body), row_h = vapply(cells, function(c) c$h, numeric(1)),
       head_h = gh + hh + 0.05, h = gh + hh + 0.05 + sum(vapply(cells, function(c) c$h, numeric(1))) + 0.05,
       #Draws rows i..j with the heading(s) and the column header; returns nothing
       draw_rows = function(i, j, x, top, w, first = TRUE) {
         xs <- x + c(0, cumsum(widths)); tw <- sum(widths)
         y <- top
         if(length(groups)) {
           for(g in groups) {
             lab <- if(!first && !is.null(cont)) paste0(g$label, " (", cont, ")") else g$label
             ggp <- .rpt_gp(11.5, "bold")
             #Kept inside the table width (a heading over the last columns would otherwise run off the page)
             xl <- max(x, min(xs[g$col], x + tw - .rpt_tw(lab, ggp)))
             .rpt_text(lab, xl, y - 11.5/72*1.25, ggp)
           }
           y <- y - gh
         }
         if(rules) .rpt_line(x, x + tw, y - 0.01, lwd = 1.3)
         for(k in seq_along(head)) {
           grid::grid.text(head[[k]], x = grid::unit((xs[k] + xs[k + 1])/2, "in"), y = grid::unit(y - 0.02 - hh/2, "in"),
                           gp = .rpt_gp(size, if(bold_head) "bold" else "plain"))
         }
         y <- y - hh - 0.02
         if(rules) .rpt_line(x, x + tw, y, lwd = 0.7)
         y <- y - 0.03
         for(r in i:j) {
           cl <- cells[[r]]
           for(k in seq_len(ncol(body))) {
             cx <- (xs[k] + xs[k + 1])/2
             if(!is.na(wrap_col) && k == wrap_col) {
               n <- length(cl$lines)
               for(m in seq_len(n)) grid::grid.text(cl$lines[m], x = grid::unit(cx, "in"),
                                                    y = grid::unit(y - padv/2 - lh*(m - 0.5), "in"), gp = gp)
             } else if(nzchar(body[r, k])) {
               grid::grid.text(body[r, k], x = grid::unit(cx, "in"), y = grid::unit(y - cl$h/2, "in"), gp = gp)
             }
           }
           y <- y - cl$h
         }
         if(rules) .rpt_line(x, x + tw, y - 0.02, lwd = 1.3)
       })
}

#Page frame ----------------------------------------------------------------------------------------------------
#Reads a logo (.png or .jpg) as a raster; NULL when it cannot be read
.rpt_logo <- function(path) {
  if(is.null(path) || is.na(path) || !file.exists(path)) return(NULL)
  tryCatch(grDevices::as.raster(magick::image_read(path)), error = function(e) NULL)
}

.rpt_frame <- function(page, total, lab, tpars, logo) {
  G <- .rpt_geom()
  gps <- .rpt_gp(10, family = "serif")
  #Header: title (left), logo (centre), time stamp and operator (right), and a rule
  .rpt_text(lab[["title1"]], G$x, G$ph - 0.57, gps)
  .rpt_text(lab[["title2"]], G$x, G$ph - 0.76, gps)
  .rpt_text(tpars[["tform"]], G$x + G$w, G$ph - 0.57, gps, just = c("right", "bottom"))
  .rpt_text(paste(lab[["oper"]], tpars[["oper"]]), G$x + G$w, G$ph - 0.76, gps, just = c("right", "bottom"))
  if(!is.null(logo)) {
    ar <- ncol(logo)/nrow(logo)
    lw <- 6/2.54; lhh <- lw/ar
    if(lhh > 0.62) { lhh <- 0.62; lw <- lhh*ar }
    grid::grid.raster(logo, x = grid::unit(G$pw/2, "in"), y = grid::unit(G$ph - 0.52, "in"),
                      width = grid::unit(lw, "in"), height = grid::unit(lhh, "in"), just = "centre")
  }
  .rpt_line(G$x, G$x + G$w, G$head_rule, lwd = 0.6)
  #Footer: a rule, the shipment phase (left), the document number (right) and the page number (centre, from two pages on)
  .rpt_line(G$x, G$x + G$w, G$foot_rule, lwd = 0.6)
  .rpt_text(lab[["shipped"]], G$x, G$foot_rule - 0.21, gps)
  .rpt_text(paste0(tpars[["sp"]], "."), G$x, G$foot_rule - 0.40, gps)
  .rpt_text(lab[["docnum"]], G$x + G$w, G$foot_rule - 0.21, gps, just = c("right", "bottom"))
  .rpt_text(tpars[["dnum"]], G$x + G$w, G$foot_rule - 0.40, gps, just = c("right", "bottom"))
  if(total > 1) grid::grid.text(sprintf(lab[["page"]], page, total), x = grid::unit(G$pw/2, "in"),
                                y = grid::unit(G$foot_rule - 0.40, "in"), just = c("centre", "bottom"), gp = gps)
  #A discreet note of the software (and its version) that made the report, below the footer
  ver <- tryCatch(as.character(utils::packageVersion("lcqc")), error = function(e) "")
  grid::grid.text(trimws(sprintf(lab[["gen"]], ver)), x = grid::unit(G$pw/2, "in"), y = grid::unit(G$foot_rule - 0.66, "in"),
                  just = c("centre", "bottom"), gp = .rpt_gp(7, col = "grey55"))
}

#Pagination ----------------------------------------------------------------------------------------------------
#Distributes the blocks over pages. Returns a list of pages; a page is a list of items list(h =, draw = function(x, top, w)).
.rpt_paginate <- function(blocks) {
  G <- .rpt_geom(); avail <- G$top - G$bot
  pages <- list(); cur <- list(); used <- 0
  newpage <- function() { pages[[length(pages) + 1]] <<- cur; cur <<- list(); used <<- 0 }
  add <- function(h, draw) {
    if(used + h > avail + 1e-6 && length(cur) > 0) newpage()
    cur[[length(cur) + 1]] <<- list(h = h, draw = draw); used <<- used + h + G$gap
  }
  start_h <- function(b) if(identical(b$type, "table")) b$head_h + sum(utils::head(b$row_h, 2)) else min(b$h, avail)
  n <- length(blocks)
  for(bi in seq_len(n)) {
    b <- blocks[[bi]]
    if(identical(b$type, "pagebreak")) { if(length(cur)) newpage(); next }
    #A heading is not left at the foot of a page without the start of the block that follows it
    if(isTRUE(b$keep_next) && bi < n && length(cur) > 0 && used + b$h + G$gap + start_h(blocks[[bi + 1]]) > avail + 1e-6) newpage()
    if(identical(b$type, "table")) {
      i <- 1; first <- TRUE
      while(i <= b$n) {
        remain <- avail - used - b$head_h - 0.05
        #(at least two rows, or the last one, must fit for the table to go on with the current page)
        if(remain < sum(b$row_h[i:min(i + 1, b$n)]) && length(cur) > 0) { newpage(); remain <- avail - b$head_h - 0.05 }
        cs <- cumsum(b$row_h[i:b$n])
        nfit <- max(1, sum(cs <= remain + 1e-6))
        j <- i + nfit - 1
        local({
          i0 <- i; j0 <- j; f0 <- first; b0 <- b
          add(b0$head_h + sum(b0$row_h[i0:j0]) + 0.05, function(x, top, w) b0$draw_rows(i0, j0, x, top, w, first = f0))
        })
        i <- j + 1; first <- FALSE
      }
    } else {
      #A legend or note stays with the block before it when both fit on a fresh page
      if(isTRUE(b$keep_prev) && length(cur) >= 2 && used + b$h > avail + 1e-6) {
        last <- cur[[length(cur)]]
        if(last$h + G$gap + b$h <= avail) {
          cur[[length(cur)]] <- NULL; used <- used - last$h - G$gap
          newpage(); add(last$h, last$draw)
        }
      }
      add(b$h, b$draw)
    }
  }
  if(length(cur)) newpage()
  pages
}

#Report --------------------------------------------------------------------------------------------------------
#Builds and writes the report. All texts arrive ready to print; see lcqc_render() for the meaning of the arguments.
#res: list(names =, obs = named list of character vectors (one per metric), spec = named list of character vectors)
#ext: NULL or list(head = list of column labels, values = character vector) of the column-specific metrics
#tpa: NULL or list(plots = list of ggplot objects, legend = labels, cols = colours, ltys = line types, asp = aspect ratio)
.rpt_render <- function(file, lang, tpars, logo, cplot, asprat, res, ext = NULL, tpa = NULL, fontsize = 10,
                        nametag = NULL, tmix = NULL) {
  lab <- .rpt_labels(lang)
  G <- .rpt_geom()
  dev_ok <- FALSE
  #The cairo device prints all letters and symbols of the three languages; the plain PDF device is the fallback
  n_dev <- length(grDevices::dev.list())
  tryCatch(grDevices::cairo_pdf(filename = file, width = G$pw, height = G$ph, onefile = TRUE),
           error = function(e) NULL, warning = function(w) NULL)
  if(length(grDevices::dev.list()) == n_dev) grDevices::pdf(file = file, width = G$pw, height = G$ph, onefile = TRUE)
  on.exit({
    grDevices::dev.off()
    if(!dev_ok && file.exists(file)) unlink(file)   #no half-written report is left behind
  }, add = TRUE)
  blocks <- list()
  push <- function(b) blocks[[length(blocks) + 1]] <<- b
  npk <- length(res$names)

  #Product information and analytical method. The test mix is listed in the method column when it is short,
  #and as a paragraph of its own (wrapped to the page width) when there are many peaks.
  tmix_inline <- !is.null(tmix) && length(tmix) <= 8
  left <- .rpt_kv_col(lab[["prod"]], lab[c("sn", "pn", "desc", "bn")], unlist(tpars[c("sn", "pn", "desc", "bn")]), G$w/2 - 0.2)
  mlabs <- lab[c("mp", "bp", "flow", "temp", "inj")]; mvals <- unlist(tpars[c("mp", "bp", "flow", "temp", "inj")])
  if(tmix_inline) { mlabs <- c(mlabs, lab[["tmix"]]); mvals <- c(mvals, paste(tmix, collapse = "\n")) }
  right <- .rpt_kv_col(lab[["method"]], mlabs, mvals, G$w/2,
                       tails = list("1" = list(c(" (", "plain"), c("v/v", "italic"), c(")", "plain"))))
  push(.rpt_kv_pair(left, right, G$w))
  if(!is.null(tmix) && !tmix_inline) push(.rpt_paragraph(lab[["tmix"]], paste(tmix, collapse = "; "), G$w))

  #Chromatogram
  push(.rpt_rule())
  push(.rpt_plot(cplot, G$w, asprat))
  push(.rpt_spacer(0.05))

  #Observed values next to their specification, one row per peak
  obs <- res$obs; spec <- res$spec
  hd <- function(m) if(m %in% c("EP", "AH", "S5", "EMG")) bquote(italic(N)~"("*.(m)*")") else bquote(italic(.(m)))
  head <- c(list(if(is.null(nametag) || nametag %in% c("Peak", "Name")) lab[["peak"]] else nametag),
            lapply(names(obs), hd), lapply(names(spec), hd))
  body <- cbind(res$names, do.call(cbind, obs), if(length(spec)) do.call(cbind, spec))
  ncols <- ncol(body)
  #Column widths: the metric columns share the width equally; the name column gets what its longest name needs
  #(between one share and 35 percent of the width). The font shrinks (down to 6.5 pt) until every cell fits.
  size <- fontsize
  repeat {
    gp <- .rpt_gp(size)
    need <- vapply(seq_len(ncols), function(k) max(c(vapply(body[, k], .rpt_tw, numeric(1), gp = gp), .rpt_tw(head[[k]], gp))), numeric(1)) + 0.12
    share <- G$w/ncols
    w1 <- min(max(need[1], share), 0.35*G$w)
    wk <- (G$w - w1)/max(ncols - 1, 1)
    if(ncols == 1 || all(need[-1] <= wk) || size <= 6.5) break
    size <- size - 0.5
  }
  widths <- if(ncols == 1) G$w else c(w1, rep(wk, ncols - 1))
  groups <- list(list(label = lab[["obs"]], col = 1))
  if(length(spec)) groups[[2]] <- list(label = lab[["spec"]], col = 2 + length(obs))
  push(.rpt_table(body, head, widths, size = size, groups = groups, cont = lab[["cont"]]))

  #Column-specific metrics
  if(!is.null(ext) && length(ext$values)) {
    push(.rpt_spacer(0.12))
    push(.rpt_heading(lab[["colmets"]]))
    push(.rpt_table(matrix(unname(ext$values), nrow = 1), ext$head, rep(G$w/length(ext$values), length(ext$values)), size = fontsize,
                    rules = FALSE, bold_head = TRUE, wrap_col = NA))
  }

  #Total Peak Analysis: starts on a new page with the legend, then two plots per row
  if(!is.null(tpa) && length(tpa$plots)) {
    push(.rpt_pagebreak())
    push(.rpt_heading(lab[["tpa"]]))
    rows <- split(tpa$plots, ceiling(seq_along(tpa$plots)/2))
    push(.rpt_legend(tpa$legend, tpa$cols, tpa$ltys, G$w))
    for(r in rows) push(.rpt_plot_row(r, G$w, tpa$asp))
  }

  pages <- .rpt_paginate(blocks)
  total <- max(1, length(pages))
  for(p in seq_len(total)) {
    if(p > 1) grid::grid.newpage()
    .rpt_frame(p, total, lab, tpars, logo)
    top <- G$top
    for(it in pages[[p]]) { it$draw(G$x, top, G$w); top <- top - it$h - G$gap }
  }
  dev_ok <- TRUE
  invisible(file)
}
