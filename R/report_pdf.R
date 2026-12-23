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
           page = "Page %d of %d", cont = "continued", peak = "Peak", gen = "Generated with LCQC %s", tan = "tangent",
           sn_blank = "S/N = 2H/h; h measured on the blank injection over %s \u00d7 W\u00bd",
           sn_sample = "S/N = 2H/h; h measured on the sample, outside the peaks (no blank injection)",
           nm_nolen = "N/m (USP) not calculated: it needs the column length and the USP plate number.",
           rrt_ref = "RRT = tR/tR(st); reference peak: %s"),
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
           gen = "\u0421\u043e\u0437\u0434\u0430\u043d\u043e \u0432 LCQC %s",
           tan = "\u043a\u0430\u0441\u0430\u0442.",
           sn_blank = "S/N = 2H/h; h \u0438\u0437\u043c\u0435\u0440\u0435\u043d \u043d\u0430 \u0445\u043e\u043b\u043e\u0441\u0442\u043e\u0439 \u0438\u043d\u0436\u0435\u043a\u0446\u0438\u0438 \u0432 \u043e\u043a\u043d\u0435 %s \u00d7 W\u00bd",
           sn_sample = "S/N = 2H/h; h \u0438\u0437\u043c\u0435\u0440\u0435\u043d \u043d\u0430 \u043e\u0431\u0440\u0430\u0437\u0446\u0435 \u0432\u043d\u0435 \u043f\u0438\u043a\u043e\u0432 (\u0431\u0435\u0437 \u0445\u043e\u043b\u043e\u0441\u0442\u043e\u0439 \u0438\u043d\u0436\u0435\u043a\u0446\u0438\u0438)",
           nm_nolen = "N/m (USP) \u043d\u0435 \u0440\u0430\u0441\u0441\u0447\u0438\u0442\u0430\u043d\u043e: \u043d\u0443\u0436\u043d\u044b \u0434\u043b\u0438\u043d\u0430 \u043a\u043e\u043b\u043e\u043d\u043a\u0438 \u0438 \u0447\u0438\u0441\u043b\u043e \u0442\u0430\u0440\u0435\u043b\u043e\u043a USP.",
           rrt_ref = "RRT = tR/tR(st); \u043f\u0438\u043a \u0441\u0440\u0430\u0432\u043d\u0435\u043d\u0438\u044f: %s"),
    tr = c(title1 = "LC Kolon", title2 = "Performans Raporu", oper = "Operat\u00f6r:",
           shipped = "Bu kolon \u015fu ortamda g\u00f6nderilmektedir:", docnum = "Belge Numaras\u0131:",
           prod = "\u00dcr\u00fcn Bilgileri", method = "Analitik Y\u00f6ntem", sn = "Seri Numaras\u0131:",
           pn = "Par\u00e7a Numaras\u0131:", desc = "A\u00e7\u0131klama:", bn = "Parti Numaras\u0131:",
           mp = "Mobil Faz:", bp = "Geri Bas\u0131n\u00e7:", flow = "Ak\u0131\u015f H\u0131z\u0131:",
           temp = "S\u0131cakl\u0131k:", inj = "Enjeksiyon Hacmi:", tmix = "Test Kar\u0131\u015f\u0131m\u0131:",
           obs = "G\u00f6zlemlenen De\u011ferler", spec = "Spesifikasyon",
           colmets = "Kolona \u00d6zg\u00fc Metrikler", tpa = "Toplam Pik Analizi (TPA)", page = "Sayfa %d / %d",
           cont = "devam", peak = "Pik", gen = "LCQC %s ile olu\u015fturulmu\u015ftur", tan = "te\u011fet",
           sn_blank = "S/N = 2H/h; h, k\u00f6r enjeksiyonda %s \u00d7 W\u00bd aral\u0131\u011f\u0131nda \u00f6l\u00e7\u00fcld\u00fc",
           sn_sample = "S/N = 2H/h; h, numunede, piklerin d\u0131\u015f\u0131nda \u00f6l\u00e7\u00fcld\u00fc (k\u00f6r enjeksiyon yok)",
           nm_nolen = "N/m (USP) hesaplanmad\u0131: kolon uzunlu\u011fu ve USP plaka say\u0131s\u0131 gerekir.",
           rrt_ref = "RRT = tR/tR(st); referans pik: %s"))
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

#A text value that was not given (NULL, NA or only spaces)
.rpt_blank <- function(x) is.null(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(as.character(x)))

#Splits a word that is wider than 'width' into pieces that fit, preferably after a hyphen, comma, bracket etc.
.rpt_break_word <- function(word, width, gp) {
  out <- character(); rest <- word
  while(nzchar(rest) && .rpt_tw(rest, gp) > width) {
    ch <- strsplit(rest, "")[[1]]
    cw <- cumsum(vapply(ch, .rpt_tw, numeric(1), gp = gp, USE.NAMES = FALSE))
    n <- max(1, sum(cw <= width))
    if(n >= length(ch)) break
    brk <- which(ch[seq_len(n)] %in% c("-", ",", "/", ")", "]", ";", "_", ".", ":"))
    brk <- brk[brk >= n/3]
    if(length(brk)) n <- max(brk)
    out <- c(out, paste(ch[seq_len(n)], collapse = "")); rest <- paste(ch[-seq_len(n)], collapse = "")
  }
  c(out, rest)
}

#Word wrap of a text to a width in inches; line breaks in the text are kept, and a word that is wider than the
#width on its own (a long chemical name or serial number) is split over lines. Returns the lines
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
    line <- ""; lw <- 0
    for(k in seq_along(words)) {
      if(ww[k] > width) {
        pcs <- .rpt_break_word(words[k], width, gp)
        if(nzchar(line)) out <- c(out, line)
        out <- c(out, utils::head(pcs, -1)); line <- pcs[length(pcs)]; lw <- .rpt_tw(line, gp)
      } else if(!nzchar(line)) {
        line <- words[k]; lw <- ww[k]
      } else if(lw + sp + ww[k] <= width) {
        line <- paste(line, words[k]); lw <- lw + sp + ww[k]
      } else {
        out <- c(out, line); line <- words[k]; lw <- ww[k]
      }
    }
    out <- c(out, line)
  }
  out
}

#A line of the page header or footer that must stay within 'maxw' inches: drawn at its size when it fits, else in a
#smaller font (down to 'min_size'), else on two lines of that size in the height of one line (the second line ends
#with an ellipsis when even two lines are not enough). 'y' is the baseline of the (lower) line.
.rpt_text_fit <- function(txt, x, y, maxw, just = c("left", "bottom"), size = 10, family = "serif", min_size = 6) {
  if(.rpt_blank(txt)) return(invisible())
  txt <- gsub("[[:space:]]+", " ", trimws(as.character(txt)))
  gp <- .rpt_gp(size, family = family); w <- .rpt_tw(txt, gp)
  if(w <= maxw) return(.rpt_text(txt, x, y, gp, just = just))
  s <- max(min_size, floor(size*maxw/w*2)/2)
  gp <- .rpt_gp(s, family = family)
  while(s > min_size && .rpt_tw(txt, gp) > maxw) { s <- s - 0.5; gp <- .rpt_gp(s, family = family) }
  if(.rpt_tw(txt, gp) <= maxw) return(.rpt_text(txt, x, y, gp, just = just))
  lines <- .rpt_wrap(txt, maxw, gp)
  if(length(lines) > 2) {
    l2 <- paste(lines[-1], collapse = " ")
    while(nchar(l2) > 1 && .rpt_tw(paste0(l2, "\u2026"), gp) > maxw) l2 <- substr(l2, 1, nchar(l2) - 1)
    lines <- c(lines[1], paste0(trimws(l2), "\u2026"))
  }
  for(k in seq_along(lines)) .rpt_text(lines[k], x, y + (length(lines) - k)*s/72*1.05, gp, just = just)
  invisible()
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
    #(a value that was not given is shown as a dash, without its tail)
    blank <- .rpt_blank(vals[i])
    lines <- if(blank) "\u2013" else .rpt_wrap(vals[i], valw, gp)
    tl <- if(blank) NULL else tails[[as.character(i)]]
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

#A short note of one or more lines (e.g. how the noise of the S/N ratios was measured), wrapped to the full width and
#kept with the block before it (the results table)
.rpt_note <- function(txt, w, size = 9) {
  gp <- .rpt_gp(size); lh <- size/72*1.25
  lines <- unlist(lapply(txt, .rpt_wrap, width = w, gp = gp))
  list(type = "note", h = length(lines)*lh + 0.02, keep_prev = TRUE,
       draw = function(x, top, w) for(k in seq_along(lines)) .rpt_text(lines[k], x, top - lh*(k - 1) - lh*0.82, gp))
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

#The title (e.g. a long peak name) and the subtitle ('part; part; part', e.g. the TPA results) of a plot wrapped into
#lines that fit between the left edge of the panel and the right edge of the plot, give or take 'over' inches (less than
#the gap between two plots); the subtitle is broken at its semicolons. 'sub_size' is the font size of the subtitle in
#points (the title is 1.2 times larger). The plot is returned unchanged when both fit.
.rpt_fit_subtitle <- function(plot, width, sub_size = 9, over = 0.2) {
  lab_of <- function(k) { v <- tryCatch(plot$labels[[k]], error = function(e) NULL); if(is.character(v) && length(v) == 1 && !is.na(v)) v else NULL }
  st <- lab_of("subtitle"); ti <- lab_of("title")
  if(is.null(st) && is.null(ti)) return(plot)
  g <- ggplot2::ggplotGrob(plot)
  pl <- min(g$layout$l[grepl("^panel", g$layout$name)])
  ut <- grid::unitType(g$widths)
  avail <- width + over - sum(vapply(which(ut != "null" & seq_along(ut) < pl), function(i) grid::convertUnit(g$widths[i], "in", valueOnly = TRUE), numeric(1)))
  gp <- .rpt_gp(sub_size); gpt <- .rpt_gp(sub_size*1.2)
  new <- list()
  if(!is.null(ti) && .rpt_tw(ti, gpt) > avail) new$title <- paste(.rpt_wrap(ti, avail, gpt), collapse = "\n")
  if(!is.null(st) && .rpt_tw(st, gp) > avail) {
    parts <- strsplit(st, "; ", fixed = TRUE)[[1]]
    lines <- parts[1]
    for(p in parts[-1]) {
      cand <- paste0(lines[length(lines)], "; ", p)
      if(.rpt_tw(cand, gp) <= avail) lines[length(lines)] <- cand else { lines[length(lines)] <- paste0(lines[length(lines)], ";"); lines <- c(lines, p) }
    }
    new$subtitle <- paste(unlist(lapply(lines, .rpt_wrap, width = avail, gp = gp)), collapse = "\n")
  }
  if(length(new)) plot + do.call(ggplot2::labs, new) else plot
}

#A row of plots side by side (the TPA plots, two per row)
.rpt_plot_row <- function(plots, w, asp, ncol = 2, gap = 0.25, sub_size = 9) {
  cw <- (w - gap*(ncol - 1))/ncol
  plots <- lapply(plots, .rpt_fit_subtitle, width = cw, sub_size = sub_size)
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
#body: character matrix; head: list of column labels (character or plotmath expression, or a list of these for a label
#of several lines); widths: column widths (inches);
#groups: optional list of list(label =, col =) headings drawn above the table at the left edge of column 'col';
#rules: draw the top, header and bottom rules; bold_head: bold column labels; wrap_col: column whose text is wrapped;
#foot: optional character matrix of rows (with the columns of 'body') drawn after the last row, below a thin rule and with
#the text of their 'wrap_col' cell in bold (the specification of all peaks); they are kept with the last row of 'body'.
.rpt_table <- function(body, head, widths, size = 10, groups = NULL, rules = TRUE, bold_head = FALSE, wrap_col = 1L,
                       cont = NULL, foot = NULL) {
  body <- as.matrix(body); storage.mode(body) <- "character"
  nb <- nrow(body); n_foot <- if(is.null(foot)) 0L else nrow(as.matrix(foot))
  if(n_foot) body <- rbind(body, matrix(as.character(as.matrix(foot)), nrow = n_foot))
  body[is.na(body)] <- ""
  gp <- .rpt_gp(size); lh <- size/72*1.15; padv <- size/72*0.25; padx <- 0.06
  gpb <- .rpt_gp(size, "bold"); frule <- 0.05     #(the rule above the first foot row takes 'frule' inches)
  cells <- lapply(seq_len(nrow(body)), function(i) {
    ln <- if(is.na(wrap_col)) "" else .rpt_wrap(body[i, wrap_col], widths[wrap_col] - 2*padx, if(i > nb) gpb else gp)
    list(lines = ln, h = length(ln)*lh + padv + if(i == nb + 1) frule else 0)
  })
  gh <- if(length(groups)) 11.5/72*1.7 + 0.03 else 0
  hlines <- function(h) if(is.list(h)) h else list(h)
  nh <- max(1L, vapply(head, function(h) length(hlines(h)), integer(1)))
  #(the lines of a label on several lines are spaced more widely: a unit with superscripts, e.g. s^-1, needs the room)
  hlh <- if(nh > 1) lh*1.3 else lh
  hh <- nh*hlh + padv + 0.03
  list(type = "table", split = TRUE, n = nrow(body), n_foot = n_foot, row_h = vapply(cells, function(c) c$h, numeric(1)),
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
           hl <- hlines(head[[k]]); n <- length(hl)
           for(m in seq_len(n)) {
             grid::grid.text(hl[[m]], x = grid::unit((xs[k] + xs[k + 1])/2, "in"), y = grid::unit(y - 0.02 - hh/2 + hlh*((n + 1)/2 - m), "in"),
                             gp = .rpt_gp(size, if(bold_head) "bold" else "plain"))
           }
         }
         y <- y - hh - 0.02
         if(rules) .rpt_line(x, x + tw, y, lwd = 0.7)
         y <- y - 0.03
         for(r in i:j) {
           cl <- cells[[r]]; ch <- cl$h
           if(r == nb + 1) {
             if(r > i) .rpt_line(x, x + tw, y - frule*0.4, lwd = 0.7)
             y <- y - frule; ch <- ch - frule
           }
           for(k in seq_len(ncol(body))) {
             cx <- (xs[k] + xs[k + 1])/2
             if(!is.na(wrap_col) && k == wrap_col) {
               n <- length(cl$lines)
               for(m in seq_len(n)) grid::grid.text(cl$lines[m], x = grid::unit(cx, "in"),
                                                    y = grid::unit(y - padv/2 - lh*(m - 0.5), "in"), gp = if(r > nb) gpb else gp)
             } else if(nzchar(body[r, k])) {
               grid::grid.text(body[r, k], x = grid::unit(cx, "in"), y = grid::unit(y - ch/2, "in"), gp = gp)
             }
           }
           y <- y - ch
         }
         if(rules) .rpt_line(x, x + tw, y - 0.02, lwd = 1.3)
       })
}

#Column widths of a results table (body: character matrix, its first column the peak names; head: column labels) and
#the font size at which its cells fit: the metric columns share the width equally; the name column gets what its longest
#name needs (between one share and 35 percent of the width; longer names are wrapped). The font shrinks in steps of 0.5 pt
#from 'fontsize' (down to 6.5 pt) until every metric cell fits; 'fits' is FALSE when they do not fit even then.
#bold_name: optional text printed in bold in the name column (the label of a foot row), which the column also fits.
.rpt_fit_cols <- function(body, head, width, fontsize = 10, bold_name = NULL) {
  ncols <- ncol(body); size <- fontsize
  repeat {
    gp <- .rpt_gp(size)
    need <- vapply(seq_len(ncols), function(k) max(c(vapply(body[, k], .rpt_tw, numeric(1), gp = gp), .rpt_tw(head[[k]], gp))), numeric(1)) + 0.12
    if(!is.null(bold_name)) need[1] <- max(need[1], .rpt_tw(bold_name, .rpt_gp(size, "bold")) + 0.12)
    w1 <- min(max(need[1], width/ncols), 0.35*width)
    wk <- (width - w1)/max(ncols - 1, 1)
    fits <- ncols == 1 || all(need[-1] <= wk)
    if(fits || size <= 6.5) break
    size <- size - 0.5
  }
  list(size = size, fits = fits, widths = if(ncols == 1) width else c(w1, rep(wk, ncols - 1)))
}

#Layout of the results: the specification of the metrics in further columns next to the observed values ('side'), as long
#as all columns fit side by side at a good size ('good' points, or the body font size when that is smaller). Otherwise
#(many metrics with a specification) the specification goes below the observed values, in the same columns ('spec_all':
#one column per observed metric, a dash for a metric without a specification), so that the font stays readable: as a last
#row labelled 'spec_label' when every peak has the same specification ('foot'; side by side is kept only when it is at
#least as large as that), or else as a table of its own with one row per peak ('below'; side by side is kept down to the
#readable size). Side by side never goes below 'readable' points (or the body font size when that is smaller).
#Returns list(mode =, size =, widths =) with the body and head of the side-by-side table, the foot row ('foot') or the
#body of the specification table ('body_spec').
.rpt_results_layout <- function(obs_body, obs_head, spec_body = NULL, spec_head = list(), spec_all = NULL, width, fontsize = 10,
                                readable = 8, good = 10, spec_label = "Specification") {
  if(is.null(spec_body) || !length(spec_head)) {
    f <- .rpt_fit_cols(obs_body, obs_head, width, fontsize)
    return(list(mode = "side", body = obs_body, head = obs_head, size = f$size, widths = f$widths))
  }
  body <- cbind(obs_body, spec_body); head <- c(obs_head, spec_head)
  f <- .rpt_fit_cols(body, head, width, fontsize)
  side <- list(mode = "side", body = body, head = head, size = f$size, widths = f$widths)
  side_ok <- f$fits && f$size >= min(fontsize, readable)
  if(side_ok && f$size >= min(fontsize, good)) return(side)
  spec_all <- as.matrix(spec_all)
  #(the columns are fitted to the observed values and the specification together, so that they line up)
  if(all(apply(spec_all, 2, function(x) length(unique(x)) == 1))) {
    foot <- matrix(c(spec_label, spec_all[1, ]), nrow = 1)
    ff <- .rpt_fit_cols(rbind(obs_body, cbind("", foot[, -1, drop = FALSE])), obs_head, width, fontsize, bold_name = spec_label)
    if(side_ok && f$size >= ff$size) return(side)
    return(list(mode = "foot", foot = foot, size = ff$size, widths = ff$widths))
  }
  if(side_ok) return(side)
  body_spec <- cbind(obs_body[, 1], spec_all)
  f <- .rpt_fit_cols(rbind(obs_body, body_spec), obs_head, width, fontsize)
  list(mode = "below", body_spec = body_spec, size = f$size, widths = f$widths)
}

#Page frame ----------------------------------------------------------------------------------------------------
#Reads a logo (.png or .jpg) as a raster; NULL when it cannot be read. A large picture (e.g. a photo) is scaled down
#to at most 'max_px' pixels on its longer side first, so that it does not make the report file very large.
.rpt_logo <- function(path, max_px = 800) {
  if(is.null(path) || is.na(path) || !file.exists(path)) return(NULL)
  tryCatch({
    img <- magick::image_read(path)
    if(length(img) > 1) img <- img[1]
    inf <- magick::image_info(img)
    if(max(inf$width, inf$height) > max_px) img <- magick::image_scale(img, paste0(max_px, "x", max_px, ">"))
    grDevices::as.raster(img)
  }, error = function(e) NULL)
}

#footer_note: NULL or a short text printed on every page below the footer, e.g. the database identity of the analysis
#("A-000124", or "Modified from A-000124 (not saved to the database)")
.rpt_frame <- function(page, total, lab, tpars, logo, footer_note = NULL) {
  G <- .rpt_geom()
  gps <- .rpt_gp(10, family = "serif")
  #Header: title (left), logo (centre), time stamp and operator (right), and a rule. Texts that would run into the
  #logo are drawn smaller or on two lines; the operator is left out when no name was given.
  lw <- 0
  if(!is.null(logo)) {
    ar <- ncol(logo)/nrow(logo)
    lw <- 6/2.54; lhh <- lw/ar
    if(lhh > 0.62) { lhh <- 0.62; lw <- lhh*ar }
    grid::grid.raster(logo, x = grid::unit(G$pw/2, "in"), y = grid::unit(G$ph - 0.52, "in"),
                      width = grid::unit(lw, "in"), height = grid::unit(lhh, "in"), just = "centre")
  }
  hw <- G$w/2 - lw/2 - 0.12
  .rpt_text_fit(lab[["title1"]], G$x, G$ph - 0.57, hw)
  .rpt_text_fit(lab[["title2"]], G$x, G$ph - 0.76, hw)
  .rpt_text_fit(tpars[["tform"]], G$x + G$w, G$ph - 0.57, hw, just = c("right", "bottom"))
  if(!.rpt_blank(tpars[["oper"]])) .rpt_text_fit(paste(lab[["oper"]], tpars[["oper"]]), G$x + G$w, G$ph - 0.76, hw, just = c("right", "bottom"))
  .rpt_line(G$x, G$x + G$w, G$head_rule, lwd = 0.6)
  #Footer: a rule, the shipment phase (left), the document number (right) and the page number (centre, from two pages on);
  #the shipment phase and the document number are left out when they were not given
  .rpt_line(G$x, G$x + G$w, G$foot_rule, lwd = 0.6)
  pg <- if(total > 1) sprintf(lab[["page"]], page, total) else ""
  fw <- (G$w - .rpt_tw(pg, gps))/2 - 0.12
  if(!.rpt_blank(tpars[["sp"]])) {
    .rpt_text_fit(lab[["shipped"]], G$x, G$foot_rule - 0.21, fw)
    .rpt_text_fit(sub("([^.])$", "\\1.", trimws(tpars[["sp"]])), G$x, G$foot_rule - 0.40, fw)
  }
  if(!.rpt_blank(tpars[["dnum"]])) {
    .rpt_text_fit(lab[["docnum"]], G$x + G$w, G$foot_rule - 0.21, fw, just = c("right", "bottom"))
    .rpt_text_fit(tpars[["dnum"]], G$x + G$w, G$foot_rule - 0.40, fw, just = c("right", "bottom"))
  }
  if(total > 1) grid::grid.text(pg, x = grid::unit(G$pw/2, "in"),
                                y = grid::unit(G$foot_rule - 0.40, "in"), just = c("centre", "bottom"), gp = gps)
  #A discreet note of the software (and its version) that made the report, below the footer
  ver <- tryCatch(as.character(utils::packageVersion("lcqc")), error = function(e) "")
  grid::grid.text(trimws(sprintf(lab[["gen"]], ver)), x = grid::unit(G$pw/2, "in"), y = grid::unit(G$foot_rule - 0.66, "in"),
                  just = c("centre", "bottom"), gp = .rpt_gp(7, col = "grey55"))
  if(!.rpt_blank(footer_note)) {
    .rpt_text_fit(as.character(footer_note), G$pw/2, G$foot_rule - 0.84, G$w, just = c("centre", "bottom"), size = 8,
                  family = "sans")
  }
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
        #(the foot rows of a table go on with its last row: when not all of them fit, that row goes on with them)
        nb <- b$n - (if(is.null(b$n_foot)) 0L else b$n_foot)
        if(nb < b$n && j >= nb && j < b$n && nb - 1 >= i) j <- nb - 1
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
#ext: NULL or list(labels = column labels, units = list of plotmath units (NULL for none), values = character vector)
#of the column-specific metrics
#tpa: NULL or list(plots = list of ggplot objects, legend = labels, cols = colours, ltys = line types, asp = aspect ratio)
#The metrics of res$obs and res$spec are named by their keys: the plate numbers ("USP", "TAN", "EP", "AH", "S5", "EMG"),
#"Tf", "As", and the signal-to-noise ratio "SN", the plates per metre "NM" and the relative retention "RRT".
#sn_note: NULL or the (translated) line printed under the results table that says how the noise h of the S/N ratios was
#measured (see the labels 'sn_blank' and 'sn_sample'); notes: NULL or further (translated) lines printed after it
.rpt_render <- function(file, lang, tpars, logo, cplot, asprat, res, ext = NULL, tpa = NULL, fontsize = 10,
                        nametag = NULL, tmix = NULL, sn_note = NULL, notes = NULL, footer_note = NULL) {
  lab <- .rpt_labels(lang)
  G <- .rpt_geom()
  #The report is drawn into a temporary file and then copied to its folder: the PDF devices cannot write to a path
  #that contains '%' (e.g. a folder 'QC 100% reports'), and no half-written report is left in the folder
  tmp <- tempfile("lcqc_report_", fileext = ".pdf")
  #The cairo device prints all letters and symbols of the three languages; the plain PDF device is the fallback
  n_dev <- length(grDevices::dev.list())
  tryCatch(grDevices::cairo_pdf(filename = tmp, width = G$pw, height = G$ph, onefile = TRUE),
           error = function(e) NULL, warning = function(w) NULL)
  if(length(grDevices::dev.list()) == n_dev) grDevices::pdf(file = tmp, width = G$pw, height = G$ph, onefile = TRUE)
  dev <- grDevices::dev.cur()
  on.exit({
    if(dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
    unlink(tmp)
  }, add = TRUE)
  blocks <- list()
  push <- function(b) blocks[[length(blocks) + 1]] <<- b
  npk <- length(res$names)
  tval <- function(k) vapply(k, function(x) { v <- tpars[[x]]; if(.rpt_blank(v)) "" else as.character(v) }, character(1), USE.NAMES = FALSE)

  #Product information and analytical method. The test mix is listed in the method column when it is short,
  #and as a paragraph of its own (wrapped to the page width) when there are many peaks.
  tmix_inline <- !is.null(tmix) && length(tmix) <= 8
  left <- .rpt_kv_col(lab[["prod"]], lab[c("sn", "pn", "desc", "bn")], tval(c("sn", "pn", "desc", "bn")), G$w/2 - 0.2)
  mlabs <- lab[c("mp", "bp", "flow", "temp", "inj")]; mvals <- tval(c("mp", "bp", "flow", "temp", "inj"))
  if(tmix_inline) { mlabs <- c(mlabs, lab[["tmix"]]); mvals <- c(mvals, paste(tmix, collapse = "\n")) }
  right <- .rpt_kv_col(lab[["method"]], mlabs, mvals, G$w/2,
                       tails = list("1" = list(c(" (", "plain"), c("v/v", "italic"), c(")", "plain"))))
  push(.rpt_kv_pair(left, right, G$w))
  if(!is.null(tmix) && !tmix_inline) push(.rpt_paragraph(lab[["tmix"]], paste(tmix, collapse = "; "), G$w))

  #Chromatogram
  push(.rpt_rule())
  push(.rpt_plot(cplot, G$w, asprat))
  push(.rpt_spacer(0.05))

  #Observed values, one row per peak, and their specification
  obs <- res$obs; spec <- res$spec
  #(the tangent plate number is named so; the asymmetry metrics with the peak height they are measured at)
  #(the signal-to-noise ratio, plates per metre and relative retention time as 'S/N', 'N/m (USP)' and 'RRT')
  hd <- function(m) if(m == "TAN") bquote(italic(N)~"("*.(lab[["tan"]])*")") else if(m %in% c("USP", "EP", "AH", "S5", "EMG")) bquote(italic(N)~"("*.(m)*")")
    else if(m == "Tf") bquote(italic(T)[f]~"(5%)") else if(m == "As") bquote(italic(A)[s]~"(10%)")
    else if(m == "SN") "S/N" else if(m == "NM") quote(italic(N)*"/m (USP)") else if(m == "RRT") "RRT" else bquote(italic(.(m)))
  obs_head <- c(list(if(is.null(nametag) || nametag %in% c("Peak", "Name")) lab[["peak"]] else nametag), lapply(names(obs), hd))
  obs_body <- cbind(res$names, do.call(cbind, obs))
  tab <- .rpt_results_layout(obs_body, obs_head, if(length(spec)) do.call(cbind, spec), lapply(names(spec), hd),
                             spec_all = if(length(spec)) do.call(cbind, lapply(names(obs), function(m) if(m %in% names(spec)) spec[[m]] else rep("\u2013", npk))),
                             width = G$w, fontsize = fontsize, spec_label = lab[["spec"]])
  obs_group <- list(list(label = lab[["obs"]], col = 1))
  if(tab$mode == "foot") {
    push(.rpt_table(obs_body, obs_head, tab$widths, size = tab$size, groups = obs_group, cont = lab[["cont"]], foot = tab$foot))
  } else if(tab$mode == "below") {
    push(.rpt_table(obs_body, obs_head, tab$widths, size = tab$size, groups = obs_group, cont = lab[["cont"]]))
    push(.rpt_table(tab$body_spec, obs_head, tab$widths, size = tab$size, groups = list(list(label = lab[["spec"]], col = 1)), cont = lab[["cont"]]))
  } else {
    groups <- list(list(label = lab[["obs"]], col = 1))
    if(length(spec)) groups[[2]] <- list(label = lab[["spec"]], col = 2 + length(obs))
    push(.rpt_table(tab$body, tab$head, tab$widths, size = tab$size, groups = groups, cont = lab[["cont"]]))
  }
  #Notes under the results table: how the noise of the S/N ratios was measured, then any further notes
  note_txt <- c(if(!.rpt_blank(sn_note)) as.character(sn_note), as.character(notes[!is.na(notes) & nzchar(trimws(notes))]))
  if(length(note_txt)) push(.rpt_note(note_txt, G$w, size = max(6.5, min(tab$size, fontsize) - 1)))

  #Column-specific metrics
  #(a label that is wider than its column, e.g. in Russian, is wrapped, with its unit on a line of its own)
  if(!is.null(ext) && length(ext$values)) {
    push(.rpt_spacer(0.12))
    push(.rpt_heading(lab[["colmets"]]))
    ne <- length(ext$values); cw <- G$w/ne; egp <- .rpt_gp(fontsize, "bold")
    ext_head <- lapply(seq_len(ne), function(k) {
      lb <- ext$labels[k]; un <- ext$units[[k]]
      one <- if(is.null(un)) bquote(bold(.(lb))) else bquote(bold(.(lb)~.(un)))
      if(.rpt_tw(one, egp) <= cw - 0.06) return(one)
      c(as.list(.rpt_wrap(lb, cw - 0.06, egp)), if(!is.null(un)) list(bquote(bold(.(un)))))
    })
    push(.rpt_table(matrix(unname(ext$values), nrow = 1), ext_head, rep(cw, ne), size = fontsize,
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
    .rpt_frame(p, total, lab, tpars, logo, footer_note = footer_note)
    top <- G$top
    for(it in pages[[p]]) { it$draw(G$x, top, G$w); top <- top - it$h - G$gap }
  }
  grDevices::dev.off(dev)
  if(!isTRUE(file.copy(tmp, file, overwrite = TRUE))) {
    stop("The report could not be saved in the folder '", dirname(file), "'. Choose another folder.", call. = FALSE)
  }
  invisible(file)
}
