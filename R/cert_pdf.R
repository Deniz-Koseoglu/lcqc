#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CERTIFICATE DRAWING (Phase 3 WP4, design/phase3_certificates_spec.md 5.1, 5.3, 5.6, 5.7 and 5.10; decisions Q3-Q6):
# the block layout engine of a certificate template and its renditions.
#
# A template's layout (R/cert_template.R) is an ordered flow of blocks, full or half width (two consecutive half
# blocks share a row). Each block is turned into "items" measured on the open device: an atomic item (drawn whole) or
# a table item (rows that can be split over pages, its heading and column header repeated on the next page). The
# items are distributed over A4 pages (a block that does not fit moves to the next page, keep_with_next keeps a block
# with the start of the next one, a page_break block starts a new page, the header block is repeated on every page
# when page.header_repeat is on) and drawn with grid. The same code draws the PDF of a certificate
# (lcqc_certificate_pdf(), cairo PDF), the in-app preview of the template editor (lcqc_cert_preview(), a PNG at
# screen resolution) and the text dump of the deep database check (.cert_draw(dump = TRUE): the strings placed, page
# by page and block by block).
#
# The visual style is that of the PDF report of tab 9 (R/report_pdf.R): Arial ("sans" on the cairo device), limits in
# the muted blue #4A6A8A, failed values in dark red #8B0000, numbers in the format of the language (decimal comma in
# Russian and Turkish, thousands grouped by a thin space), an adaptive table layout (the font shrinks in steps of
# 0.5 pt down to 6.5 pt before texts wrap; long Russian and Turkish words are wrapped over lines, never cut).
#
# What is never printed: the hand edits of peaks (the payload is built from database rows only and the chromatogram
# is drawn from the signal alone, without edit marks), the evaluation's cause or reason (a one-off specification is a
# mark inside LCQC only, Q4), release$self_approved (Q2), and a pass word beside a value outside its printed limit
# (the firm rule of Q4, judged as printed: refused with class lcqc_cert_render, code conform_mismatch).
#
# Seams for LCQC 1.4.1: the Letter page size (.cert_page_sizes), the reference overlay of the chromatogram (5.8:
# 'ref_chrom' is accepted and not drawn) and the lot certificate (5.2: kind lot_certificate is refused with code
# lot_certificate; the lot, lot_stats and lot_columns blocks draw nothing yet).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Page sizes in mm (portrait). Letter (215.9 x 279.4 mm) comes with LCQC 1.4.1 (F28): add it here; the template
# validation refuses any other size until then.
.cert_page_sizes <- list(A4 = c(w = 210, h = 297))

.cert_page_mm <- function(size = "A4") {
  s <- .cert_page_sizes[[toupper(as.character(size)[1])]]
  if (is.null(s)) stop("Page size ", size, " is not available yet: LCQC 1.4.0 prints on A4 (Letter comes with 1.4.1).",
                       call. = FALSE)
  s
}
.cert_in <- function(mm) mm / 25.4
# Whether R's cairo graphics are available (a function, so that tests can pretend they are not).
.cert_cairo_ok <- function() isTRUE(capabilities("cairo"))
# Space between blocks and between the two halves of a row (inches).
.cert_gap <- 0.09
.cert_half_gap <- 0.24
.cert_dash <- "\u2013"
# The smallest QR module drawn (mm): phone cameras read 0.33 mm modules reliably at arm's length.
.cert_qr_module_mm <- 0.33

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Context, labels, numbers and dates
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.cert_t1 <- function(x) {
  x <- unlist(x)
  if (!length(x) || is.na(x[1])) return(NA_character_)
  v <- trimws(enc2utf8(as.character(x[1])))
  if (nzchar(v)) v else NA_character_
}
.cert_n1 <- function(x) {
  x <- suppressWarnings(as.numeric(unlist(x)))
  if (length(x) && is.finite(x[1])) x[1] else NA_real_
}

# The drawing context of one rendition: the payload, its validated layout, the languages, the colours, the assets,
# and what was drawn (the text dump, the boxes of the blocks, the QR codes).
.cert_ctx <- function(payload, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
  err <- function(code, msg, ...) .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"), msg, code = code, ...)
  if (!is.list(payload)) stop("'payload' must be a certificate payload (a list).", call. = FALSE)
  kind <- .cert_t1(payload$kind) %|na|% "column_certificate"
  if (kind == "lot_certificate") err("lot_certificate", "Lot certificates come with LCQC 1.4.1.")
  if (kind != "column_certificate") err("render_failed", paste0("Unknown certificate kind '", kind, "'."))
  lang <- tolower(.cert_t1(lang) %|na|% "")
  if (!lang %in% lcqc_db_codes()$cert_lang) {
    err("lang_unknown", paste0("Unknown language '", lang, "': use one of ", paste(lcqc_db_codes()$cert_lang, collapse = ", "), "."))
  }
  v <- lcqc_template_validate(payload$template$layout, kind = "column")
  if (!v$ok) {
    err("template_invalid", paste0("The certificate template cannot be drawn: ",
                                   paste(v$problems$message[v$problems$severity == "error"], collapse = " ")), problems = v$problems)
  }
  # the lookup URL: as filled in for an issued certificate; else from its template and values (a preview never
  # shows a verification code)
  if (!is.null(payload$lookup) && (isTRUE(preview) || is.null(payload$lookup$url))) {
    payload$lookup$url <- .lcqc_cert_lookup_url(payload, if (isTRUE(preview)) NA else .cert_t1(payload$verify_code))
  }
  ctx <- new.env(parent = emptyenv())
  ctx$p <- payload
  ctx$lay <- v$layout
  ctx$lang <- lang
  ctx$langs <- strsplit(lang, "+", fixed = TRUE)[[1]]
  ctx$lang1 <- ctx$langs[1]
  ctx$fs <- as.numeric(ctx$lay$page$font_size)
  ctx$accent <- ctx$lay$page$accent
  ctx$fail <- ctx$lay$page$fail_col
  ctx$limcol <- ctx$lay$page$limit_col
  ctx$preview <- isTRUE(preview)
  ctx$test <- if (length(payload$tests)) payload$tests[[1]] else list()
  ctx$chrom <- chrom
  ctx$logo <- if (!is.null(logo)) .rpt_logo(logo) else NULL
  ctx$images <- images %||% list()
  ctx$lab_cache <- list()
  ctx$dump <- list()
  ctx$boxes <- list()
  ctx$qr <- list()
  ctx$page <- 1L
  ctx$block <- ""
  ctx
}

# A label in one language: the payload's (with the template's overrides), else the current lcqc_labels(), else
# the code.
.cert_lab1 <- function(ctx, l, group, key) {
  v <- ctx$p$labels[[l]][[group]][[key]]
  if (is.null(v) || !length(v) || is.na(unlist(v)[1])) {
    ck <- paste(l, group)
    tab <- ctx$lab_cache[[ck]]
    if (is.null(tab)) {
      tab <- tryCatch(lcqc_labels(l, group), error = function(e) character())
      ctx$lab_cache[[ck]] <- tab
    }
    v <- if (key %in% names(tab)) tab[[key]] else key
  }
  enc2utf8(as.character(unlist(v)[1]))
}
# Fill the {tokens} of a text.
.cert_fill <- function(s, ...) {
  vals <- list(...)
  for (k in names(vals)) {
    v <- vals[[k]]
    v <- if (is.null(v) || !length(v) || is.na(unlist(v)[1])) "" else as.character(unlist(v)[1])
    s <- gsub(paste0("{", k, "}"), v, s, fixed = TRUE)
  }
  s
}
# A label in every language of the rendition (one string per language).
.cert_lab <- function(ctx, group, key, ...) {
  vapply(ctx$langs, function(l) .cert_fill(.cert_lab1(ctx, l, group, key), ...), "", USE.NAMES = FALSE)
}
# Texts of the languages of a rendition joined: "Serial number / ..." ('sep' "\n" puts each on a line of its own).
.cert_join <- function(v, sep = " / ") {
  v <- as.character(v)
  v <- unique(v[!is.na(v) & nzchar(v)])
  paste(v, collapse = sep)
}
.cert_lines <- function(v) .cert_join(v, "\n")
# A text given per language ({en, ru, tr}, English the fallback) in the rendition's languages.
.cert_langtext <- function(ctx, x) {
  vapply(ctx$langs, function(l) {
    s <- x[[l]] %||% x$en
    .cert_t1(s) %|na|% ""
  }, "", USE.NAMES = FALSE)
}

# A number as printed in the rendition's (first) language (5.10, R19): a printed string with a decimal point, or a
# value list(value, printed); its decimals are those of the printed string. NULL/NA -> a dash.
.cert_num <- function(ctx, x) {
  if (is.list(x)) x <- x$printed
  p <- .cert_t1(x)
  if (is.na(p)) return(.cert_dash)
  num <- suppressWarnings(as.numeric(p))
  if (is.na(num)) return(p)
  d <- if (grepl(".", p, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", p)) else 0L
  .lcqc_format_number(num, d, ctx$lang1)
}
# A number with all its digits in the rendition's format (dimensions and the like).
.cert_numx <- function(ctx, x) {
  v <- .cert_n1(x)
  if (is.na(v)) NA_character_ else .lcqc_format_number(v, NA, ctx$lang1)
}
# A date (YYYY-MM-DD) as printed: ISO in English, DD.MM.YYYY in Russian and Turkish.
.cert_date <- function(ctx, d) {
  d <- .cert_t1(d)
  if (is.na(d)) return(.cert_dash)
  s <- substr(d, 1, 10)
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s)) return(d)
  if (ctx$lang1 %in% c("ru", "tr")) paste(substr(s, 9, 10), substr(s, 6, 7), substr(s, 1, 4), sep = ".") else s
}
# A UTC time stamp ("2027-01-14T07:32:00Z") in the company time zone: list(day, time, offset), or NULL.
.cert_local <- function(ctx, utc) {
  u <- .cert_t1(utc)
  if (is.na(u)) return(NULL)
  s <- sub("Z$", "", sub("T", " ", u))
  t <- as.POSIXct(s, tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
  if (is.na(t)) t <- as.POSIXct(s, tz = "UTC", format = "%Y-%m-%d %H:%M")
  if (is.na(t)) return(NULL)
  tz <- .cert_t1(ctx$p$company_tz) %|na|% "UTC"
  if (!tz %in% OlsonNames()) tz <- "UTC"
  z <- format(t, "%z", tz = tz)
  list(day = format(t, "%Y-%m-%d", tz = tz), time = format(t, "%H:%M", tz = tz),
       offset = paste0("UTC", substr(z, 1, 3), ":", substr(z, 4, 5)))
}
.cert_datetime <- function(ctx, utc) {
  x <- .cert_local(ctx, utc)
  if (is.null(x)) return(.cert_dash)
  paste(.cert_date(ctx, x$day), x$time, paste0("(", x$offset, ")"))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Drawing primitives (positions in inches from the page's bottom left; every text placed is recorded)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.cert_gp <- function(ctx, rel = 0, face = "plain", col = "black", size = NULL) {
  grid::gpar(fontsize = size %||% (ctx$fs + rel), fontface = face, fontfamily = "sans", col = col, lineheight = 1)
}
.cert_lh <- function(gp) gp$fontsize / 72 * 1.22
.cert_tw <- function(s, gp) {
  if (!length(s)) return(0)
  max(0, vapply(as.character(s), function(x) if (is.na(x) || !nzchar(x)) 0 else .rpt_tw(x, gp), 0))
}
.cert_wrap <- function(txt, width, gp) .rpt_wrap(txt, max(width, 0.15), gp)

.cert_text <- function(ctx, lab, x, y, gp, just = c("left", "centre"), rot = 0) {
  if (is.null(lab) || !length(lab) || is.na(lab[1]) || !nzchar(lab[1])) return(invisible())
  ux <- if (grid::is.unit(x)) x else grid::unit(x, "in")
  uy <- if (grid::is.unit(y)) y else grid::unit(y, "in")
  grid::grid.text(lab[1], x = ux, y = uy, just = just, rot = rot, gp = gp)
  ctx$dump[[length(ctx$dump) + 1L]] <- c(as.character(ctx$page), ctx$block, lab[1])
  invisible()
}
.cert_box <- function(x, top, w, h, col = "grey60", fill = NA, lwd = 0.6, lty = 1) {
  grid::grid.rect(x = grid::unit(x, "in"), y = grid::unit(top, "in"), width = grid::unit(w, "in"), height = grid::unit(h, "in"),
                  just = c("left", "top"), gp = grid::gpar(col = col, fill = fill, lwd = lwd, lty = lty))
}
# A placeholder: a dashed box with a centred grey text (logo, image, QR code, chromatogram).
.cert_placeholder <- function(ctx, x, top, w, h, txt) {
  .cert_box(x, top, w, h, col = "grey55", lwd = 0.7, lty = "22")
  gp <- .cert_gp(ctx, -1, col = "grey45")
  lines <- .cert_wrap(txt, w - 0.1, gp)
  lh <- .cert_lh(gp)
  y0 <- top - h / 2 + lh * (length(lines) - 1) / 2
  for (m in seq_along(lines)) .cert_text(ctx, lines[m], x + w / 2, y0 - lh * (m - 1), gp, just = c("centre", "centre"))
}

# A block heading (per language, joined) wrapped to the width, with a rule in the accent colour under it.
.cert_heading <- function(ctx, v, w, cont = FALSE) {
  if (is.null(v) || !any(nzchar(v))) return(NULL)
  gp <- .cert_gp(ctx, 0.5, "bold", ctx$accent)
  lh <- .cert_lh(gp)
  txt <- .cert_join(v)
  if (cont) txt <- paste0(txt, " (", .cert_join(.cert_lab(ctx, "cert_term", "continued")), ")")
  lines <- .cert_wrap(txt, w, gp)
  h <- length(lines) * lh + 0.07
  list(h = h, draw = function(x, top, w) {
    for (m in seq_along(lines)) .cert_text(ctx, lines[m], x, top - lh * (m - 0.5), gp)
    .rpt_line(x, x + w, top - h + 0.04, lwd = 0.6, col = ctx$accent)
  })
}
# The heading of a block: the template's (per language), else the default section title 'key' (NULL: none).
.cert_block_heading <- function(ctx, b, key = NULL) {
  if (!is.null(b$heading) && length(b$heading)) return(.cert_langtext(ctx, b$heading))
  if (is.null(key)) return(NULL)
  .cert_lab(ctx, "cert_section", key)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Items: atomic (h, draw(x, top, w)) and tables (rows that split over pages)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.cert_atomic <- function(id, h, draw, keep_next = FALSE, keep_prev = FALSE) {
  list(kind = "atomic", id = id, h = h, draw = draw, keep_next = keep_next, keep_prev = keep_prev)
}

# A table: 'body' a character matrix (cells may hold "\n" for lines of their own), 'head' the column labels or NULL,
# 'widths' in inches, 'size' the font size, 'align' per column, 'cell_col' and 'cell_face' matrices (NA: black,
# "plain"). Every cell is wrapped to its column (a word wider than the column is broken over lines, never cut). The
# heading and the column header are repeated, "(continued)", on the next page.
.cert_table <- function(ctx, id, heading, body, head = NULL, widths, size, align = "left", cell_col = NULL,
                        cell_face = NULL, rules = TRUE, valign = c("centre", "top"), row_gap = 0, head_col = "grey15",
                        pad = 0.18) {
  valign <- match.arg(valign)
  body <- as.matrix(body)
  storage.mode(body) <- "character"
  body[is.na(body)] <- ""
  nr <- nrow(body)
  nc <- ncol(body)
  align <- rep_len(align, nc)
  if (is.null(cell_col)) cell_col <- matrix(NA_character_, nr, nc)
  if (is.null(cell_face)) cell_face <- matrix("plain", nr, nc)
  padx <- 0.05
  padv <- size / 72 * pad
  lh <- size / 72 * 1.22
  w <- sum(widths)
  gpc <- function(face = "plain", col = NA) {
    grid::gpar(fontsize = size, fontface = face, fontfamily = "sans", col = if (is.na(col)) "black" else col, lineheight = 1)
  }
  cells <- vector("list", nr)
  row_h <- numeric(nr)
  for (i in seq_len(nr)) {
    cells[[i]] <- lapply(seq_len(nc), function(k) {
      if (!nzchar(body[i, k])) character() else .cert_wrap(body[i, k], widths[k] - 2 * padx, gpc(cell_face[i, k]))
    })
    row_h[i] <- max(1L, lengths(cells[[i]])) * lh + 2 * padv + row_gap
  }
  gph <- gpc("bold", head_col)
  head_lines <- NULL
  hrow <- 0
  if (!is.null(head)) {
    head_lines <- lapply(seq_len(nc), function(k) .cert_wrap(head[k], widths[k] - 2 * padx, gph))
    hrow <- max(lengths(head_lines)) * lh + 2 * padv
  }
  H1 <- .cert_heading(ctx, heading, w)
  H2 <- .cert_heading(ctx, heading, w, cont = TRUE)
  head_h <- function(first) (if (is.null(H1)) 0 else if (first) H1$h else H2$h) + hrow
  xs <- c(0, cumsum(widths))
  draw_cell <- function(lines, k, x, ytop, h, gp) {
    nl <- length(lines)
    if (!nl) return(invisible())
    off <- if (valign == "centre") (h - row_gap - 2 * padv - nl * lh) / 2 else 0
    hx <- switch(align[k], right = x + xs[k + 1] - padx, centre = x + (xs[k] + xs[k + 1]) / 2, x + xs[k] + padx)
    for (m in seq_len(nl)) .cert_text(ctx, lines[m], hx, ytop - padv - off - lh * (m - 0.5), gp, just = c(align[k], "centre"))
  }
  draw_rows <- function(i, j, x, top, w, first = TRUE) {
    ctx$block <- id
    y <- top
    Hh <- if (first) H1 else H2
    if (!is.null(Hh)) {
      Hh$draw(x, y, sum(widths))
      y <- y - Hh$h
    }
    if (!is.null(head)) {
      .rpt_line(x, x + sum(widths), y, lwd = 0.9, col = "grey20")
      for (k in seq_len(nc)) draw_cell(head_lines[[k]], k, x, y, hrow, gph)
      y <- y - hrow
      .rpt_line(x, x + sum(widths), y, lwd = 0.5, col = "grey20")
    }
    for (r in seq.int(i, j)) {
      for (k in seq_len(nc)) draw_cell(cells[[r]][[k]], k, x, y, row_h[r], gpc(cell_face[r, k], cell_col[r, k]))
      y <- y - row_h[r]
      if (rules && r < j) .rpt_line(x, x + sum(widths), y, lwd = 0.3, col = "grey80")
    }
    if (!is.null(head)) .rpt_line(x, x + sum(widths), y, lwd = 0.9, col = "grey20")
  }
  list(kind = "table", id = id, n = nr, row_h = row_h, head_h = head_h(TRUE), cont_head_h = head_h(FALSE),
       h = head_h(TRUE) + sum(row_h), draw_rows = draw_rows, keep_next = FALSE, keep_prev = FALSE)
}

# Column widths of a data table and the font size at which it fits (the adaptive layout of the PDF report): every
# column gets at least what its longest word needs (numbers: their whole text; values in bold, as a failed value is
# bold); the font shrinks in steps of 0.5 pt (down to 6.5 pt) until that fits; the width left goes first to letting
# cells and labels stand on one line, then to every column alike. Columns 'flex' (names, texts) may wrap between
# words. When even 6.5 pt is too wide, every column is narrowed alike and the words are broken over lines.
.cert_fit <- function(ctx, body, head, W, flex = integer(), min_size = 6.5) {
  body <- as.matrix(body)
  nc <- ncol(body)
  size <- ctx$fs
  words <- function(s) {
    s <- s[!is.na(s) & nzchar(s)]
    if (!length(s)) return(character())
    unlist(strsplit(gsub("\n", " ", s, fixed = TRUE), " +"))
  }
  linesof <- function(s) {
    s <- s[!is.na(s) & nzchar(s)]
    if (!length(s)) character() else unlist(strsplit(s, "\n", fixed = TRUE))
  }
  pad <- 0.12
  repeat {
    gpb <- grid::gpar(fontsize = size, fontface = "bold", fontfamily = "sans")
    need_full <- need_min <- numeric(nc)
    for (k in seq_len(nc)) {
      bl <- .cert_tw(linesof(body[, k]), gpb)
      hl <- .cert_tw(linesof(head[k]), gpb)
      bw <- .cert_tw(words(body[, k]), gpb)
      hw <- .cert_tw(words(head[k]), gpb)
      need_full[k] <- max(bl, hl) + pad
      need_min[k] <- (if (k %in% flex) max(bw, hw) else max(bl, hw)) + pad
    }
    if (sum(need_min) <= W + 1e-9 || size <= min_size) break
    size <- size - 0.5
  }
  w <- need_min
  extra <- W - sum(w)
  if (extra < 0) {
    w <- w * W / sum(w)
  } else {
    grow <- pmax(need_full - w, 0)
    if (sum(grow) > 0) {
      add <- grow * min(1, extra / sum(grow))
      w <- w + add
      extra <- extra - sum(add)
    }
    if (extra > 1e-9) w <- w + extra / nc
  }
  list(size = size, widths = w)
}

# Label/value rows (the column, conditions, field and release blocks): labels per language ("Serial number / ..."
# on one line, or a line per language when that does not fit), values wrapped.
.cert_kv <- function(ctx, id, heading, labels, values, w) {
  n <- length(labels)
  gpl <- .cert_gp(ctx, -0.5, col = "grey30")
  cap <- 0.42 * w
  labs <- vapply(labels, function(v) {
    j <- .cert_join(v)
    if (.cert_tw(j, gpl) <= cap - 0.1) j else .cert_join(v, "\n")
  }, "")
  lw <- 0.12 + max(vapply(labs, function(s) .cert_tw(unlist(lapply(strsplit(s, "\n", fixed = TRUE)[[1]], .cert_wrap,
                                                                     width = cap - 0.1, gp = gpl)), gpl), 0))
  lw <- max(min(lw, cap), min(0.6, w / 3))
  vals <- vapply(values, function(v) .cert_t1(v) %|na|% .cert_dash, "")
  cc <- matrix(c(rep("grey30", n), rep(NA_character_, n)), n, 2)
  .cert_table(ctx, id, heading, cbind(labs, vals), NULL, c(lw, w - lw), ctx$fs - 0.5, c("left", "left"), cell_col = cc,
              rules = FALSE, valign = "top", pad = 0.08)
}

# A note under a block (footnotes): small grey text, kept with the block before it.
.cert_note <- function(ctx, id, texts, w, rel = -1.5, face = "plain") {
  texts <- texts[!is.na(texts) & nzchar(texts)]
  if (!length(texts)) return(NULL)
  gp <- .cert_gp(ctx, rel, face, "grey25")
  lh <- .cert_lh(gp)
  lines <- unlist(lapply(texts, .cert_wrap, width = w, gp = gp))
  .cert_atomic(id, length(lines) * lh + 0.03, function(x, top, w) {
    ctx$block <- id
    for (m in seq_along(lines)) .cert_text(ctx, lines[m], x, top - lh * (m - 0.5), gp)
  }, keep_prev = TRUE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Blocks
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# header: logo (or the placeholder box, up to 45 x 18 mm) and the company block on the other side; the title, and
# the certificate number, revision (supersedes ...) and date of issue.
.cert_header_items <- function(ctx, b, w) {
  p <- ctx$p
  co <- ctx$lay$company
  l1 <- ctx$lang1
  logo_pos <- .cert_t1(b$logo) %|na|% "left"
  LW <- .cert_in(45)
  LH <- .cert_in(18)
  has_logo <- logo_pos != "none"
  cw <- if (has_logo) w - LW - 0.25 else w
  gpn <- .cert_gp(ctx, 2.5, "bold")
  gpa <- .cert_gp(ctx, -0.5, col = "grey20")
  comp <- list()
  if (isTRUE(b$show_company)) {
    nm <- .cert_t1(co$name[[l1]] %||% co$name$en)
    ad <- as.character(unlist(co$address[[l1]] %||% co$address$en))
    contact <- c(co$phone, co$web, co$email)
    contact <- paste(contact[!is.na(contact) & nzchar(contact)], collapse = "  \u00b7  ")
    if (!is.na(nm)) comp[[length(comp) + 1L]] <- list(lines = .cert_wrap(nm, cw, gpn), gp = gpn)
    for (a in ad[nzchar(ad)]) comp[[length(comp) + 1L]] <- list(lines = .cert_wrap(a, cw, gpa), gp = gpa)
    if (nzchar(contact)) comp[[length(comp) + 1L]] <- list(lines = .cert_wrap(contact, cw, gpa), gp = gpa)
  }
  comp_h <- sum(vapply(comp, function(cp) length(cp$lines) * .cert_lh(cp$gp), 0))
  row1 <- max(if (has_logo) LH else 0, comp_h)
  # title (first language large; the second one under it) and the number block
  ttl <- if (!is.null(b$title)) .cert_langtext(ctx, b$title) else .cert_lab(ctx, "cert_term", "title_column")
  ttl <- unique(ttl)
  tw_av <- 0.58 * w
  gpt1 <- .cert_gp(ctx, 7, "bold", ctx$accent)
  gpt2 <- .cert_gp(ctx, 3, "bold", ctx$accent)
  tl <- list(list(lines = .cert_wrap(ttl[1], tw_av, gpt1), gp = gpt1))
  if (length(ttl) > 1L) tl[[2]] <- list(lines = .cert_wrap(ttl[2], tw_av, gpt2), gp = gpt2)
  title_h <- sum(vapply(tl, function(t) length(t$lines) * .cert_lh(t$gp), 0))
  nw <- w - tw_av - 0.15
  gpN <- .cert_gp(ctx, 1.5, "bold")
  gpr <- .cert_gp(ctx, -0.5, col = "grey20")
  number <- if (ctx$preview) NA_character_ else .cert_t1(p$number)
  rev <- as.integer(.cert_n1(p$revision) %|na|% 0)
  nb <- list()
  nb[[1]] <- list(lines = .cert_wrap(paste(.cert_join(.cert_lab(ctx, "cert_term", "certificate_no")), number %|na|% .cert_dash),
                                     nw, gpN), gp = gpN)
  rv <- .cert_join(.cert_lab(ctx, "cert_term", "revision", revision = rev))
  sup <- p$supersedes
  if (!is.null(sup) && !ctx$preview && !is.na(.cert_t1(sup$number))) {
    rv <- paste0(rv, ", ", .cert_join(.cert_lab(ctx, "cert_term", "supersedes", number = .cert_t1(sup$number),
                                                revision = as.integer(.cert_n1(sup$revision)))))
  }
  nb[[2]] <- list(lines = .cert_wrap(rv, nw, gpr), gp = gpr)
  loc <- if (ctx$preview) NULL else .cert_local(ctx, p$issued_at)
  nb[[3]] <- list(lines = .cert_wrap(paste0(.cert_join(.cert_lab(ctx, "cert_term", "issue_date")), ": ",
                                            if (is.null(loc)) .cert_dash else .cert_date(ctx, loc$day)), nw, gpr), gp = gpr)
  if (isTRUE(p$retest_after_return) && isTRUE(ctx$lay$retest_after_return_print)) {
    nb[[4]] <- list(lines = .cert_wrap(.cert_join(.cert_lab(ctx, "cert_term", "retest_after_return")), nw,
                                       .cert_gp(ctx, -0.5, "bold", ctx$accent)), gp = .cert_gp(ctx, -0.5, "bold", ctx$accent))
  }
  nb_h <- sum(vapply(nb, function(t) length(t$lines) * .cert_lh(t$gp), 0))
  row2 <- max(title_h, nb_h)
  h <- row1 + 0.06 + 0.06 + row2 + 0.07
  draw_stack <- function(st, x, top, just) {
    y <- top
    for (t in st) {
      lh <- .cert_lh(t$gp)
      for (m in seq_along(t$lines)) .cert_text(ctx, t$lines[m], x, y - lh * (m - 0.5), t$gp, just = c(just, "centre"))
      y <- y - lh * length(t$lines)
    }
  }
  draw <- function(x, top, w) {
    ctx$block <- b$id
    if (has_logo) {
      lx <- if (logo_pos == "left") x else x + w - LW
      if (!is.null(ctx$logo)) {
        ar <- ncol(ctx$logo) / nrow(ctx$logo)
        iw <- LW
        ih <- iw / ar
        if (ih > LH) { ih <- LH; iw <- ih * ar }
        ix <- if (logo_pos == "left") lx else x + w - iw
        grid::grid.raster(ctx$logo, x = grid::unit(ix, "in"), y = grid::unit(top, "in"), width = grid::unit(iw, "in"),
                          height = grid::unit(ih, "in"), just = c("left", "top"))
      } else {
        .cert_placeholder(ctx, lx, top, LW, LH, .cert_join(.cert_lab(ctx, "cert_term", "logo_placeholder")))
      }
    }
    if (length(comp)) {
      if (!has_logo || logo_pos == "left") draw_stack(comp, x + w, top, "right") else draw_stack(comp, x, top, "left")
    }
    y <- top - row1 - 0.06
    .rpt_line(x, x + w, y, lwd = 1.4, col = ctx$accent)
    y <- y - 0.06
    draw_stack(tl, x, y, "left")
    draw_stack(nb, x + w, y, "right")
    .rpt_line(x, x + w, top - h + 0.03, lwd = 0.5, col = "grey60")
  }
  list(.cert_atomic(b$id, h, draw))
}

# The label/value rows of the column block.
.cert_column_items <- function(ctx, b, w) {
  cl <- ctx$p$column
  l1 <- ctx$lang1
  unit <- function(u) .cert_lab1(ctx, l1, "unit", u)
  dims <- if (!is.na(.cert_n1(cl$length_mm)) && !is.na(.cert_n1(cl$id_mm))) {
    paste0(.cert_numx(ctx, cl$length_mm), " \u00d7 ", .cert_numx(ctx, cl$id_mm), " ", unit("mm"))
  } else NA_character_
  val <- function(f) switch(f,
    product = .cert_t1(cl$product_name), part_number = .cert_t1(cl$part_number), serial = .cert_t1(cl$serial),
    lot = .cert_t1(cl$lot_number), dimensions = dims,
    particle_size = if (!is.na(.cert_n1(cl$particle_um))) paste(.cert_numx(ctx, cl$particle_um), unit("um")) else NA_character_,
    pore_size = if (!is.na(.cert_n1(cl$pore_A))) paste(.cert_numx(ctx, cl$pore_A), "\u00c5") else NA_character_,
    phase = .cert_t1(cl$phase), usp_class = .cert_t1(cl$usp_class),
    packing_date = if (is.na(.cert_t1(cl$packed_on))) NA_character_ else .cert_date(ctx, cl$packed_on),
    storage_solvent = .cert_t1(cl$storage_solvent), line = .cert_t1(cl$line), NA_character_)
  f <- as.character(unlist(b$fields))
  if (!length(f)) return(list())
  list(.cert_kv(ctx, b$id, .cert_block_heading(ctx, b, "column"), lapply(f, function(x) .cert_lab(ctx, "cert_field", x)),
                vapply(f, val, "", USE.NAMES = FALSE), w))
}

# The label/value rows of the test conditions.
.cert_conditions_items <- function(ctx, b, w) {
  t <- ctx$test
  cd <- t$conditions %||% list()
  l1 <- ctx$lang1
  term <- function(k, ...) .cert_fill(.cert_lab1(ctx, l1, "cert_term", k), ...)
  mix <- function() {
    tm <- t$test_mix
    if (is.null(tm) || is.na(.cert_t1(tm$name))) return(.cert_t1(cd$test_mix_text))
    s <- .cert_t1(tm$name)
    if (!is.na(.cert_t1(tm$lot_number))) s <- paste0(s, ", ", term("test_mix_lot", lot = .cert_t1(tm$lot_number)))
    if (!is.na(.cert_t1(tm$expires_on))) s <- paste0(s, ", ", term("expires", date = .cert_date(ctx, tm$expires_on)))
    s
  }
  instr <- function() {
    ins <- t$instrument
    if (is.null(ins) || is.na(.cert_t1(ins$name))) return(NA_character_)
    s <- .cert_t1(ins$name)
    if (!is.na(.cert_t1(ins$model))) s <- paste0(s, " (", .cert_t1(ins$model), ")")
    if (!is.na(.cert_t1(ins$serial_no))) s <- paste0(s, ", ", term("serial_no", serial = .cert_t1(ins$serial_no)))
    if (!is.na(.cert_t1(ins$qualification_ref))) s <- paste0(s, ", ", .cert_t1(ins$qualification_ref))
    if (!is.na(.cert_t1(ins$qualified_until))) s <- paste0(s, ", ", term("qualified_until", date = .cert_date(ctx, ins$qualified_until)))
    s
  }
  bp <- function() {
    x <- t$bp
    if (is.null(x) || is.na(.cert_t1(x$printed))) return(NA_character_)
    u <- .cert_t1(x$unit) %|na|% "bar"
    s <- paste(.cert_num(ctx, x$printed), .cert_lab1(ctx, l1, "unit", u))
    if (isTRUE(as.logical(unlist(x$corrected)[1]))) s <- paste0(s, " (", term("system_pressure"), ")")
    s
  }
  method <- function() {
    m <- t$method
    if (is.null(m) || is.na(.cert_t1(m$name))) return(NA_character_)
    term("method_version", name = .cert_t1(m$name), version = .cert_t1(m$version_no))
  }
  val <- function(f) switch(f,
    mobile_phase = .cert_t1(cd$mobile_phase), flow = .cert_t1(cd$flow), temperature = .cert_t1(cd$temperature),
    detection = .cert_t1(cd$detection), injection_volume = .cert_t1(cd$injection_volume), test_mix = mix(),
    instrument = instr(), test_date = .cert_date(ctx, t$test_date), back_pressure = bp(), method = method(),
    injections = .cert_t1(t$injections), NA_character_)
  f <- as.character(unlist(b$fields))
  if (!length(f)) return(list())
  list(.cert_kv(ctx, b$id, .cert_block_heading(ctx, b, "conditions"), lapply(f, function(x) .cert_lab(ctx, "cert_field", x)),
                vapply(f, val, "", USE.NAMES = FALSE), w))
}

# field: one labelled value of a stored attribute (payload$fields, by the block's source).
.cert_field_items <- function(ctx, b, w) {
  v <- ctx$p$fields[[b$source %||% ""]]
  list(.cert_kv(ctx, b$id, .cert_block_heading(ctx, b, NULL), list(.cert_langtext(ctx, b$label)), .cert_t1(v), w))
}

# The peak's name in the rendition's languages (a line per language).
.cert_peak_name <- function(ctx, nm) {
  if (is.null(nm)) return(.cert_dash)
  .cert_lines(vapply(ctx$langs, function(l) .cert_t1(nm[[l]] %||% nm$en) %|na|% "", "", USE.NAMES = FALSE))
}

# The column label of the peak table: the template's (per language), else the default (k names the t0 marker, N the
# plate method, the asymmetry the measure and its height, never a bare As or Tf: R6).
.cert_peak_head <- function(ctx, b, cl) {
  ov <- b$labels[[cl]]
  if (!is.null(ov) && length(ov)) return(.cert_langtext(ctx, ov))
  m <- ctx$test$metrics %||% list()
  switch(cl,
    k = {
      t0 <- ctx$test$t0_marker
      if (is.null(t0)) .cert_lab(ctx, "cert_col", "k") else
        vapply(ctx$langs, function(l) .cert_fill(.cert_lab1(ctx, l, "cert_term", "k_t0"), marker = .cert_t1(t0[[l]] %||% t0$en)), "",
               USE.NAMES = FALSE)
    },
    N = , N_per_m = {
      key <- sub("^N_", "", .cert_t1(m$plate) %|na|% "N_USP")
      vapply(ctx$langs, function(l) sub("^N", paste0("N (", key, ")"), .cert_lab1(ctx, l, "cert_col", cl)), "", USE.NAMES = FALSE)
    },
    asym = .cert_lab(ctx, "cert_term", if (identical(.cert_t1(m$asym), "As")) "asym_As" else "asym_Tf"),
    Rs = .cert_lab(ctx, "metric", .cert_t1(m$res) %|na|% "Rs_USP"),
    .cert_lab(ctx, "cert_col", cl))
}

# peaks: the named peaks of the test (values with the spec's or the template's decimals, in the language's number
# format), the footnotes of the asymmetry formula and of Rs from an unnamed peak, and for a replicate group the
# repeatability of tR and area.
.cert_peaks_items <- function(ctx, b, w) {
  t <- ctx$test
  pk <- t$peaks %||% list()
  cols <- as.character(unlist(b$columns))
  if (!length(cols)) cols <- "name"
  heading <- .cert_block_heading(ctx, b, "peaks")
  head <- vapply(cols, function(cl) .cert_lines(.cert_peak_head(ctx, b, cl)), "", USE.NAMES = FALSE)
  dagger <- FALSE
  body <- matrix(.cert_dash, max(1L, length(pk)), length(cols))
  for (i in seq_along(pk)) {
    p <- pk[[i]]
    for (k in seq_along(cols)) {
      cl <- cols[k]
      body[i, k] <- switch(cl,
        no = .cert_t1(p$seq) %|na|% .cert_dash, name = .cert_peak_name(ctx, p$name),
        rt = .cert_num(ctx, p$rt), k = .cert_num(ctx, p$k), N = .cert_num(ctx, p$N), N_per_m = .cert_num(ctx, p$Nm),
        asym = .cert_num(ctx, p$asym),
        Rs = {
          s <- .cert_num(ctx, p$Rs)
          if (!is.null(p$Rs) && !is.na(.cert_t1(p$Rs$printed)) && !isTRUE(as.logical(unlist(p$Rs_adjacent_named)[1]))) {
            dagger <- TRUE
            paste0(s, "\u2020")
          } else s
        },
        alpha = .cert_num(ctx, p$alpha), conc = .cert_t1(p$conc) %|na|% .cert_dash, area = .cert_num(ctx, p$area),
        area_pct = .cert_num(ctx, p$area_pct), height = .cert_num(ctx, p$height), .cert_dash)
    }
  }
  # (a column with no value for any peak is left out: "concentration when given", 5.1; review 2 of WP4, finding 4)
  if (length(pk)) {
    empty <- vapply(seq_along(cols), function(k) !(cols[k] %in% c("no", "name")) && all(body[, k] == .cert_dash), logical(1))
    if (any(empty) && !all(empty)) {
      cols <- cols[!empty]
      head <- head[!empty]
      body <- body[, !empty, drop = FALSE]
    }
  }
  flex <- which(cols %in% c("name", "conc"))
  fit <- .cert_fit(ctx, body, head, w, flex = flex)
  al <- ifelse(cols %in% c("name", "conc"), "left", "centre")
  out <- list(.cert_table(ctx, b$id, heading, body, head, fit$widths, fit$size, al))
  notes <- character()
  if ("asym" %in% cols && is.null(b$labels$asym)) {
    key <- if (identical(.cert_t1(t$metrics$asym), "As")) "asym_As_formula" else "asym_Tf_formula"
    notes <- c(notes, .cert_lab(ctx, "cert_term", key))
  }
  if (dagger) notes <- c(notes, .cert_lab(ctx, "cert_term", "rs_unnamed"))
  nt <- .cert_note(ctx, b$id, unique(notes), w)
  if (!is.null(nt)) out[[length(out) + 1L]] <- nt
  # repeatability of a replicate group
  g <- t$group
  has_rsd <- any(vapply(pk, function(p) !is.null(p$rsd_rt) || !is.null(p$rsd_area), TRUE))
  if (isTRUE(b$rsd_block) && !is.null(g) && has_rsd) {
    n <- as.integer(.cert_n1(g$n))
    short <- function(q) vapply(ctx$langs, function(l) paste(.cert_lab1(ctx, l, "cert_term", "rsd"), .lcqc_rsd_short[[l]][[q]]), "",
                                USE.NAMES = FALSE)
    head2 <- c(.cert_lines(.cert_lab(ctx, "cert_col", "name")), .cert_lines(short("rsd_rt")), .cert_lines(short("rsd_area")))
    body2 <- t(vapply(pk, function(p) c(.cert_peak_name(ctx, p$name), .cert_num(ctx, p$rsd_rt), .cert_num(ctx, p$rsd_area)),
                      character(3)))
    fit2 <- .cert_fit(ctx, body2, head2, min(w, 4.2), flex = 1L)
    out[[length(out) + 1L]] <- .cert_table(ctx, b$id, .cert_lab(ctx, "cert_term", "rsd_block", n = n), body2, head2,
                                           fit2$widths, fit2$size, c("left", "centre", "centre"))
  }
  out
}

# The firm rule (Q4), judged as printed: the one judge shared with the request and approval rules
# (.lcqc_cert_inside_printed in R/db_cert_payload.R).
.cert_inside_printed <- function(s) .lcqc_cert_inside_printed(s)

# The rows of the specification table as drawn: list per row of parameter, peak, spec, result, the word and its
# state ("pass", "fail", "info", "none"). A pass whose printed value is outside its printed limit is refused
# (conform_mismatch); in a preview it is shown as not conforming.
.cert_spec_rows <- function(ctx, basis = FALSE) {
  sp <- ctx$test$specs %||% list()
  lapply(sp, function(s) {
    met <- .cert_t1(s$metric) %|na|% ""
    par <- if (!is.null(s$label)) .cert_langtext(ctx, s$label) else .cert_lab(ctx, "metric", met)
    nm <- function(x) if (is.null(x)) NULL else x$name
    peak <- if (!is.null(s$peak)) {
      n1 <- nm(s$peak)
      n2 <- nm(s$peak2)
      .cert_lines(vapply(ctx$langs, function(l) {
        a <- .cert_t1(n1[[l]] %||% n1$en) %|na|% ""
        if (is.null(n2)) a else paste(a, "\u2013", .cert_t1(n2[[l]] %||% n2$en) %|na|% "")
      }, "", USE.NAMES = FALSE))
    } else .cert_dash
    spec <- lcqc_spec_format(list(lower = .cert_n1(s$lower), upper = .cert_n1(s$upper),
                                  lower_incl = !isFALSE(as.logical(unlist(s$lower_incl)[1])),
                                  upper_incl = !isFALSE(as.logical(unlist(s$upper_incl)[1])),
                                  decimals = .cert_n1(s$decimals), metric = met, scope = .cert_t1(s$scope),
                                  unit = .cert_t1(s$unit), limit_rule = .cert_t1(s$rule) %|na|% "fixed",
                                  rule_b = .cert_n1(s$rule_b), limit_upper = .cert_n1(s$limit_upper), n = .cert_n1(s$n)),
                             lang = ctx$lang1, basis = basis)
    pass <- if (is.null(s$pass) || is.na(unlist(s$pass)[1])) NA else isTRUE(as.logical(unlist(s$pass)[1]))
    sev <- .cert_t1(s$severity) %|na|% "release"
    state <- if (sev == "info") "info" else if (is.na(pass)) "none" else if (pass) "pass" else "fail"
    if (state == "pass" && !.cert_inside_printed(s)) {
      if (!ctx$preview) {
        .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"),
                    paste0("The result of ", .cert_join(par), " (", .cert_t1(s$printed) %|na|% "?", ") is outside its printed limit (",
                           spec %|na|% "?", "): it cannot be printed as conforming."),
                    code = "conform_mismatch", spec = .cert_t1(s$uid) %|na|% met)
      }
      state <- "fail"
    }
    word <- switch(state, pass = .cert_lab(ctx, "cert_term", "conforms"), fail = .cert_lab(ctx, "cert_term", "not_conform"),
                   info = .cert_lab(ctx, "cert_term", "for_information"), .cert_lab(ctx, "cert_term", "not_evaluated"))
    list(parameter = .cert_lines(par), peak = peak, spec = spec %|na|% .cert_dash, result = .cert_num(ctx, s$printed),
         conforms = .cert_lines(word), state = state)
  })
}

# specs: parameter, analyte, specification (the limits applied, in the limit colour), result as printed and the
# conformity per row; failed rows in dark red and bold.
.cert_specs_items <- function(ctx, b, w) {
  cols <- as.character(unlist(b$columns))
  if (!length(cols)) cols <- .lcqc_cert_spec_cols
  rows <- .cert_spec_rows(ctx, basis = isTRUE(b$print_rule_basis))
  head <- vapply(cols, function(cl) {
    ov <- b$labels[[cl]]
    .cert_lines(if (!is.null(ov) && length(ov)) .cert_langtext(ctx, ov) else .cert_lab(ctx, "cert_col", cl))
  }, "", USE.NAMES = FALSE)
  n <- max(1L, length(rows))
  body <- matrix(.cert_dash, n, length(cols))
  ccol <- matrix(NA_character_, n, length(cols))
  cface <- matrix("plain", n, length(cols))
  for (i in seq_along(rows)) {
    r <- rows[[i]]
    for (k in seq_along(cols)) {
      body[i, k] <- r[[cols[k]]]
      if (cols[k] == "spec") ccol[i, k] <- ctx$limcol
      if (r$state == "fail" && cols[k] %in% c("result", "conforms")) { ccol[i, k] <- ctx$fail; cface[i, k] <- "bold" }
      if (r$state %in% c("info", "none") && cols[k] == "conforms") ccol[i, k] <- "grey40"
    }
  }
  flex <- which(cols %in% c("parameter", "peak", "conforms"))
  fit <- .cert_fit(ctx, body, head, w, flex = flex)
  al <- ifelse(cols %in% c("spec", "result"), "centre", "left")
  list(.cert_table(ctx, b$id, .cert_block_heading(ctx, b, "specs"), body, head, fit$widths, fit$size, al,
                   cell_col = ccol, cell_face = cface))
}

# result: the overall result in a box.
.cert_result_items <- function(ctx, b, w) {
  pass <- identical(.cert_t1(ctx$p$verdict), "pass")
  txt <- unique(.cert_lab(ctx, "cert_term", if (pass) "result_conforms" else "result_not_conform"))
  gp <- .cert_gp(ctx, 2, "bold", if (pass) "black" else ctx$fail)
  lh <- .cert_lh(gp)
  lines <- unlist(lapply(txt, .cert_wrap, width = w - 0.3, gp = gp))
  H <- .cert_heading(ctx, .cert_block_heading(ctx, b, NULL), w)
  hb <- length(lines) * lh + 0.20
  h <- (if (is.null(H)) 0 else H$h) + hb
  list(.cert_atomic(b$id, h, function(x, top, w) {
    ctx$block <- b$id
    if (!is.null(H)) { H$draw(x, top, w); top <- top - H$h }
    .cert_box(x, top, w, hb, col = if (pass) ctx$accent else ctx$fail, lwd = 1.3)
    y0 <- top - 0.10
    for (m in seq_along(lines)) .cert_text(ctx, lines[m], x + w / 2, y0 - lh * (m - 0.5), gp, just = c("centre", "centre"))
  }))
}

# The values of the tokens of a text block.
.cert_tokens <- function(ctx) {
  p <- ctx$p
  cl <- p$column %||% list()
  list(serial = .cert_t1(cl$serial), part_number = .cert_t1(cl$part_number), lot = .cert_t1(cl$lot_number),
       number = if (ctx$preview) .cert_dash else .cert_t1(p$number) %|na|% .cert_dash,
       revision = .cert_t1(p$revision) %|na|% "0", test_date = .cert_date(ctx, ctx$test$test_date),
       product = .cert_t1(cl$product_name), verify = if (ctx$preview) .cert_dash else .cert_t1(p$verify_code) %|na|% .cert_dash)
}

# text: the standard statements chosen (terms) and the template's free text, per language (a bilingual rendition
# prints the second language in italics under the first); tokens filled in. Splits over pages by paragraph.
.cert_text_items <- function(ctx, b, w) {
  paras <- list()
  for (tm in as.character(unlist(b$terms))) paras[[length(paras) + 1L]] <- .cert_lab(ctx, "cert_term", tm)
  if (!is.null(b$text)) {
    tx <- lapply(ctx$langs, function(l) as.character(unlist(b$text[[l]] %||% b$text$en)))
    n <- max(lengths(tx))
    for (i in seq_len(n)) paras[[length(paras) + 1L]] <- vapply(tx, function(v) if (i <= length(v)) v[i] else "", "")
  }
  if (!length(paras)) return(list())
  tok <- .cert_tokens(ctx)
  rows <- character()
  face <- character()
  for (pv in paras) {
    pv <- vapply(pv, function(s) do.call(.cert_fill, c(list(s), tok)), "", USE.NAMES = FALSE)
    u <- unique(pv[nzchar(pv)])
    if (!length(u)) next
    rows <- c(rows, u)
    face <- c(face, "plain", rep("italic", length(u) - 1L))
  }
  if (!length(rows)) return(list())
  list(.cert_table(ctx, b$id, .cert_block_heading(ctx, b, NULL), matrix(rows, ncol = 1), NULL, w, ctx$fs - 1, "left",
                   cell_face = matrix(face, ncol = 1), rules = FALSE, valign = "top", row_gap = 0.02, pad = 0.08))
}

# image: an archived PNG/JPEG (e.g. an accreditation mark) in its box, or a placeholder.
.cert_image_items <- function(ctx, b, w) {
  sha <- .cert_t1(b$sha256)
  path <- if (!is.na(sha)) ctx$images[[sha]] else NULL
  path <- path %||% .cert_t1(b$file)
  ras <- if (!is.null(path) && !is.na(path)) .rpt_logo(path) else NULL
  bw <- min(.cert_in(as.numeric(b$width_mm %||% 30)), w)
  bh <- .cert_in(as.numeric(b$height_mm %||% 15))
  H <- .cert_heading(ctx, .cert_block_heading(ctx, b, NULL), w)
  h <- (if (is.null(H)) 0 else H$h) + bh
  al <- .cert_t1(b$align) %|na|% "left"
  list(.cert_atomic(b$id, h, function(x, top, w) {
    ctx$block <- b$id
    if (!is.null(H)) { H$draw(x, top, w); top <- top - H$h }
    bx <- switch(al, center = x + (w - bw) / 2, right = x + w - bw, x)
    if (is.null(ras)) {
      .cert_placeholder(ctx, bx, top, bw, bh, .cert_join(.cert_lab(ctx, "cert_term", "image_placeholder")))
    } else {
      ar <- ncol(ras) / nrow(ras)
      iw <- bw
      ih <- iw / ar
      if (ih > bh) { ih <- bh; iw <- ih * ar }
      ix <- switch(al, center = x + (w - iw) / 2, right = x + w - iw, x)
      grid::grid.raster(ras, x = grid::unit(ix, "in"), y = grid::unit(top, "in"), width = grid::unit(iw, "in"),
                        height = grid::unit(ih, "in"), just = c("left", "top"))
    }
  }))
}

# release: tested by (analyst, test date) and approved by (the signatory's registered name and title, approval date
# and time in the company time zone); optional lines for a handwritten signature. Self-approval is printed nowhere.
.cert_release_items <- function(ctx, b, w) {
  p <- ctx$p
  r <- p$release %||% list()
  t <- ctx$test
  lab <- function(g, k) .cert_lab(ctx, g, k)
  sig <- strrep("_", 26)
  labels <- list()
  values <- character()
  add <- function(l, v) { labels[[length(labels) + 1L]] <<- l; values <<- c(values, v) }
  if (isTRUE(b$show_analyst)) {
    an <- .cert_t1(r$analyst) %|na|% (.cert_t1(t$analyst) %|na|% .cert_dash)
    add(lab("cert_release", "tested_by"), paste0(an, "\n", .cert_date(ctx, t$test_date)))
    if (isTRUE(b$signature_lines)) add(lab("cert_release", "signature"), sig)
  }
  nm <- if (ctx$preview) NA_character_ else .cert_t1(r$approved_name)
  ttl <- if (ctx$preview || is.null(r$approved_title)) "" else .cert_join(.cert_langtext(ctx, r$approved_title))
  when <- if (ctx$preview) .cert_dash else .cert_datetime(ctx, r$approved_at %||% p$issued_at)
  add(lab("cert_release", "approved_by"),
      paste0(if (is.na(nm)) .cert_dash else if (nzchar(ttl)) paste0(nm, ", ", ttl) else nm, "\n", when))
  if (isTRUE(b$signature_lines)) add(lab("cert_release", "signature"), sig)
  list(.cert_kv(ctx, b$id, .cert_block_heading(ctx, b, "release"), labels, values, w))
}

# qr: the QR code of the lookup URL (byte mode, level M) with the URL as text beside it or under it; without a URL
# nothing is drawn (a placeholder in a preview).
.cert_qr_items <- function(ctx, b, w) {
  url <- .cert_t1(ctx$p$lookup$url)
  on <- !isFALSE(as.logical(unlist(ctx$p$lookup$qr %||% ctx$lay$lookup$qr)[1]))
  size <- min(.cert_in(as.numeric(b$size_mm %||% 22)), w)
  H <- .cert_heading(ctx, .cert_block_heading(ctx, b, "qr"), w)
  hh <- if (is.null(H)) 0 else H$h
  gp <- .cert_gp(ctx, -1.5, col = "grey20")
  lh <- .cert_lh(gp)
  if (is.na(url) || !on) {
    if (!ctx$preview) return(list())
    txt <- .cert_join(.cert_lab(ctx, "cert_term", "qr_placeholder"))
    return(list(.cert_atomic(b$id, hh + size, function(x, top, w) {
      ctx$block <- b$id
      if (!is.null(H)) { H$draw(x, top, w); top <- top - H$h }
      .cert_placeholder(ctx, x, top, size, size, "QR")
      lines <- .cert_wrap(txt, max(w - size - 0.12, 0.5), gp)
      for (m in seq_along(lines)) .cert_text(ctx, lines[m], x + size + 0.12, top - lh * (m - 0.5), gp)
    })))
  }
  m <- .lcqc_qr(url, level = "M")
  # (at most version 10-M, 213 bytes (5.7): the request rules refuse a longer URL (lookup_too_long); a preview still
  # draws it. The symbol grows from the block's size to keep its modules at least 0.33 mm wide, within the block's
  # width; review 2 of WP4, finding 2, review 3, doubt 2)
  if (attr(m, "version") > 10L && !ctx$preview) {
    .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"),
                paste0("The lookup URL is ", nchar(url, type = "bytes"), " bytes long; the QR code holds at most ",
                       .lcqc_cert_qr_max_bytes, ": shorten the URL of the template."),
                code = "lookup_too_long", bytes = nchar(url, type = "bytes"))
  }
  size <- min(w, max(size, nrow(m) * .cert_in(.cert_qr_module_mm)))
  side <- w - size - 0.12
  beside <- side >= 1.2
  ulines <- if (isTRUE(b$with_url)) .cert_wrap(url, if (beside) side else w, gp) else character()
  code <- if (!ctx$preview && !is.na(.cert_t1(ctx$p$verify_code))) {
    paste0(.cert_join(.cert_lab(ctx, "cert_term", "verify_code")), ": ", .cert_t1(ctx$p$verify_code))
  }
  clines <- if (!is.null(code)) .cert_wrap(code, if (beside) side else w, gp) else character()
  tl <- c(ulines, clines)
  h <- hh + if (beside) max(size, length(tl) * lh) else size + 0.05 + length(tl) * lh
  list(.cert_atomic(b$id, h, function(x, top, w) {
    ctx$block <- b$id
    if (!is.null(H)) { H$draw(x, top, w); top <- top - H$h }
    grid::grid.draw(.lcqc_qr_grob(m, x = grid::unit(x, "in"), y = grid::unit(top, "in"), size = grid::unit(size, "in"),
                                  just = c("left", "top"), name = paste0("qr_", b$id)))
    ctx$qr[[length(ctx$qr) + 1L]] <- list(page = ctx$page, block = b$id, x_in = x, top_in = top, size_in = size, url = url,
                                          modules = nrow(m))
    tx <- if (beside) x + size + 0.12 else x
    ty <- if (beside) top else top - size - 0.05
    for (k in seq_along(tl)) .cert_text(ctx, tl[k], tx, ty - lh * (k - 0.5), gp)
  }))
}

# spacer: empty space of its height.
.cert_spacer_items <- function(ctx, b, w) {
  list(.cert_atomic(b$id, .cert_in(as.numeric(b$height_mm %||% 5)), function(x, top, w) invisible()))
}

# chromatogram: the column's chromatogram (the signal given, at full resolution), the named peaks labelled by name or
# number at their retention times. Nothing of the peak editor is drawn: no edit marks, no edited peak bounds.
.cert_chrom_items <- function(ctx, b, w) {
  H <- .cert_heading(ctx, .cert_block_heading(ctx, b, "chromatogram"), w)
  hh <- if (is.null(H)) 0 else H$h
  hp <- .cert_in(as.numeric(b$height_mm %||% 70))
  g <- ctx$test$group
  cap <- character()
  if (isTRUE(b$caption) && !is.null(g)) cap <- .cert_lab(ctx, "cert_term", "group_caption", n = as.integer(.cert_n1(g$n)))
  gpc <- .cert_gp(ctx, -1.5, "italic", "grey25")
  lhc <- .cert_lh(gpc)
  clines <- unlist(lapply(unique(cap), .cert_wrap, width = w, gp = gpc))
  h <- hh + hp + if (length(clines)) 0.04 + length(clines) * lhc else 0
  ch <- ctx$chrom
  ok <- is.data.frame(ch) && all(c("time", "signal") %in% names(ch)) && sum(is.finite(ch$time) & is.finite(ch$signal)) >= 2L
  list(.cert_atomic(b$id, h, function(x, top, w) {
    ctx$block <- b$id
    if (!is.null(H)) { H$draw(x, top, w); top <- top - H$h }
    if (ok) .cert_chrom_draw(ctx, b, ch, x, top, w, hp) else
      .cert_placeholder(ctx, x, top, w, hp, .cert_join(.cert_lab(ctx, "cert_term", "no_chromatogram")))
    y <- top - hp - 0.04
    for (m in seq_along(clines)) .cert_text(ctx, clines[m], x, y - lhc * (m - 0.5), gpc)
  }))
}

# Decimals that print every value of 'a' exactly (axis ticks).
.cert_tick_dec <- function(a) {
  d <- 0L
  while (d < 6L && any(abs(a * 10^d - round(a * 10^d)) > 1e-7 * pmax(1, abs(a * 10^d)))) d <- d + 1L
  d
}

.cert_chrom_draw <- function(ctx, b, ch, x, top, w, hp) {
  keep <- is.finite(ch$time) & is.finite(ch$signal)
  tm <- as.numeric(ch$time[keep])
  sg <- as.numeric(ch$signal[keep])
  o <- order(tm)
  tm <- tm[o]
  sg <- sg[o]
  xr <- range(tm)
  if (diff(xr) <= 0) xr <- xr + c(-0.5, 0.5)
  y0 <- min(sg)
  ym <- max(sg)
  if (ym <= y0) ym <- y0 + 1
  span <- ym - y0
  gpt <- .cert_gp(ctx, -1.5, col = "grey20")
  lht <- .cert_lh(gpt)
  gpl <- .cert_gp(ctx, -1.5, col = ctx$accent)
  lhl <- .cert_lh(gpl)
  l1 <- ctx$lang1
  # the margins: y tick labels and title at the left, x tick labels and title at the bottom
  ylab_guess <- pretty(c(y0, ym + 0.25 * span), 5)
  ylw <- .cert_tw(.lcqc_format_number(ylab_guess, .cert_tick_dec(ylab_guess), l1), gpt)
  ml <- ylw + 0.07 + lht + 0.06
  mb <- 0.06 + lht + 0.03 + lht + 0.02
  mt <- 0.04
  mr <- 0.08
  pw <- max(w - ml - mr, 0.5)
  ph <- max(hp - mb - mt, 0.3)
  # peak labels, stacked in levels where they would overlap
  mode <- .cert_t1(b$label_peaks) %|na|% "name"
  pk <- Filter(function(p) !is.na(.cert_n1(p$rt$value)), ctx$test$peaks %||% list())
  labs <- list()
  if (mode != "none" && length(pk)) {
    dt <- stats::median(diff(tm))
    if (!is.finite(dt) || dt <= 0) dt <- diff(xr) / 1000
    for (p in pk) {
      rt <- .cert_n1(p$rt$value)
      if (rt < xr[1] || rt > xr[2]) next
      win <- abs(tm - rt) <= max(3 * dt, 0.004 * diff(xr))
      apex <- if (any(win)) max(sg[win]) else stats::approx(tm, sg, rt)$y
      txt <- if (mode == "number") .cert_t1(p$seq) %|na|% "" else .cert_t1(p$name[[l1]] %||% p$name$en) %|na|% ""
      # (a name too long for the figure is replaced by the peak's number of the table)
      if (mode == "name" && .cert_tw(txt, gpl) > 0.3 * pw) txt <- .cert_t1(p$seq) %|na|% ""
      if (!nzchar(txt)) next
      num <- .cert_t1(p$seq) %|na|% ""
      labs[[length(labs) + 1L]] <- list(rt = rt, apex = apex, txt = txt, xi = (rt - xr[1]) / diff(xr) * pw, lw = .cert_tw(txt, gpl),
                                        num = num, nw = .cert_tw(num, gpl))
    }
    labs <- labs[order(vapply(labs, `[[`, 0, "rt"))]
  }
  # the labels placed, and the top of the y range raised to leave room for them
  yb <- y0 - 0.03 * span
  pl <- .cert_chrom_labels(labs, tm, sg, xr, pw, ph, yb, ym + 0.04 * span, lhl)
  labs <- pl$labs
  ytop <- pl$ytop
  yr <- c(yb, ytop)
  xat <- pretty(xr, 8)
  xat <- xat[xat >= xr[1] - 1e-9 & xat <= xr[2] + 1e-9]
  yat <- pretty(yr, 5)
  yat <- yat[yat >= yr[1] & yat <= yr[2]]
  xl <- .lcqc_format_number(xat, .cert_tick_dec(xat), l1)
  yl <- .lcqc_format_number(yat, .cert_tick_dec(yat), l1)
  grid::pushViewport(grid::viewport(x = grid::unit(x + ml, "in"), y = grid::unit(top - mt - ph, "in"), width = grid::unit(pw, "in"),
                                    height = grid::unit(ph, "in"), just = c("left", "bottom"), xscale = xr, yscale = yr))
  on.exit(grid::popViewport(), add = TRUE)
  grid::pushViewport(grid::viewport(xscale = xr, yscale = yr, clip = "on"))
  grid::grid.lines(x = grid::unit(tm, "native"), y = grid::unit(sg, "native"), gp = grid::gpar(col = "grey10", lwd = 0.7))
  grid::popViewport()
  grid::grid.rect(gp = grid::gpar(col = "grey40", fill = NA, lwd = 0.5))
  tick <- grid::unit(0.05, "in")
  if (length(xat)) {
    grid::grid.segments(grid::unit(xat, "native"), grid::unit(0, "npc"), grid::unit(xat, "native"), -tick,
                        gp = grid::gpar(col = "grey40", lwd = 0.5))
    for (k in seq_along(xat)) .cert_text(ctx, xl[k], grid::unit(xat[k], "native"), grid::unit(-0.07, "in"), gpt, just = c("centre", "top"))
  }
  if (length(yat)) {
    grid::grid.segments(grid::unit(0, "npc"), grid::unit(yat, "native"), -tick, grid::unit(yat, "native"),
                        gp = grid::gpar(col = "grey40", lwd = 0.5))
    for (k in seq_along(yat)) .cert_text(ctx, yl[k], grid::unit(-0.07, "in"), grid::unit(yat[k], "native"), gpt, just = c("right", "centre"))
  }
  .cert_text(ctx, .cert_join(.cert_lab(ctx, "cert_term", "axis_time")), grid::unit(0.5, "npc"),
             grid::unit(-(0.07 + lht + 0.03), "in"), gpt, just = c("centre", "top"))
  .cert_text(ctx, .cert_join(.cert_lab(ctx, "cert_term", "axis_signal")), grid::unit(-(ml - 0.02), "in"), grid::unit(0.5, "npc"),
             gpt, just = c("centre", "top"), rot = 90)
  for (a in labs) {
    .cert_text(ctx, a$txt, grid::unit(a$x, "in"), grid::unit(a$y, "in"), gpl, just = c("centre", "bottom"))
  }
  invisible()
}

# Place the peak labels of the chromatogram, in inches inside the plot (origin at its bottom left; pw x ph). Each
# label is centred on its peak but kept inside the frame, sits above the trace under its whole width and above every
# label placed before it that it would touch; at most 'max_depth' labels stack (a deeper one takes the peak's number,
# else it is left out). The top of the y range (ytop, from the bottom yb) rises until the labels fit under the frame,
# while the trace keeps at least half the plot's height; a label still too high is left out (review 2 of WP4,
# finding 1: labels of different levels collided, and stacked through the blocks above the figure).
#   labs  list of list(rt, apex, txt, xi (the peak's x in inches), lw (its width), num, nw (the number and its width))
# Returns list(labs = list of list(txt, x (centre), x1, x2, y (bottom), h, depth), ytop).
.cert_chrom_labels <- function(labs, tm, sg, xr, pw, ph, yb, ytop, lh, max_depth = 3L, gap = 0.03) {
  if (!length(labs)) return(list(labs = list(), ytop = ytop))
  ym <- max(sg)
  try_one <- function(a, txt, lw, placed, sc) {
    if (is.na(txt) || !nzchar(txt) || lw > pw) return(NULL)
    cx <- min(max(a$xi, lw / 2), pw - lw / 2)
    x1 <- cx - lw / 2
    x2 <- cx + lw / 2
    t1 <- xr[1] + x1 / pw * diff(xr)
    t2 <- xr[1] + x2 / pw * diff(xr)
    under <- sg[tm >= t1 & tm <= t2]
    y <- (max(c(under, a$apex), na.rm = TRUE) - yb) * sc + gap
    depth <- 1L
    repeat {
      hit <- FALSE
      for (p in placed) {
        if (p$x1 < x2 + 0.03 && p$x2 > x1 - 0.03 && p$y < y + lh && p$y + lh > y) {
          y <- p$y + lh + 0.01
          depth <- max(depth, p$depth + 1L)
          hit <- TRUE
        }
      }
      if (!hit) break
    }
    if (depth > max_depth) return(NULL)
    list(txt = txt, x = cx, x1 = x1, x2 = x2, y = y, h = lh, depth = depth)
  }
  place <- function(yt) {
    sc <- ph / (yt - yb)
    placed <- list()
    for (a in labs) {
      r <- try_one(a, a$txt, a$lw, placed, sc)
      if (is.null(r) && !identical(a$num, a$txt)) r <- try_one(a, a$num, a$nw, placed, sc)
      if (!is.null(r)) placed[[length(placed) + 1L]] <- r
    }
    placed
  }
  top_of <- function(pl) if (length(pl)) max(vapply(pl, function(p) p$y + p$h, 0)) else 0
  limit <- ph - 0.02
  for (it in 1:20) {
    pl <- place(ytop)
    tp <- top_of(pl)
    if (tp <= limit || (ym - yb) / (ytop - yb) <= 0.5 + 1e-9) break
    ytop <- min(yb + 2 * (ym - yb), yb + (ytop - yb) * min(1.6, max(1.03, tp / limit)))
  }
  pl <- Filter(function(p) p$y + p$h <= limit + 1e-9, place(ytop))
  list(labs = pl, ytop = ytop)
}

# The items of one block at width w (inches).
.cert_block_items <- function(ctx, b, w) {
  f <- switch(b$type,
    header = .cert_header_items, column = .cert_column_items, conditions = .cert_conditions_items,
    chromatogram = .cert_chrom_items, peaks = .cert_peaks_items, specs = .cert_specs_items, result = .cert_result_items,
    text = .cert_text_items, field = .cert_field_items, image = .cert_image_items, release = .cert_release_items,
    qr = .cert_qr_items, spacer = .cert_spacer_items,
    # (lot, lot_stats and lot_columns: lot certificates, LCQC 1.4.1, 5.2)
    NULL)
  if (is.null(f)) return(list())
  its <- Filter(Negate(is.null), f(ctx, b, w))
  for (k in seq_along(its)) its[[k]]$id <- its[[k]]$id %||% b$id
  if (length(its) && isTRUE(b$keep_with_next)) its[[length(its)]]$keep_next <- TRUE
  its
}

# Items drawn as one (a half-width block): their heights and gaps added.
.cert_atomic_of <- function(its, id) {
  if (!length(its)) return(.cert_atomic(id, 0, function(x, top, w) invisible()))
  hs <- vapply(its, function(it) it$h, 0)
  h <- sum(hs) + .cert_gap * (length(its) - 1L)
  .cert_atomic(id, h, function(x, top, w) {
    y <- top
    for (k in seq_along(its)) {
      it <- its[[k]]
      if (identical(it$kind, "table")) it$draw_rows(1L, it$n, x, y, w, TRUE) else it$draw(x, y, w)
      y <- y - hs[k] - .cert_gap
    }
  }, keep_next = isTRUE(its[[length(its)]]$keep_next))
}

# The flow of items of the layout at the content width W: half blocks paired in rows; a row of halves taller than a
# page is drawn as two full-width blocks instead. Returns list(items, header (the header block's item, for its
# repetition on the following pages)).
.cert_flow <- function(ctx, W) {
  bl <- ctx$lay$blocks
  items <- list()
  header <- NULL
  hw <- (W - .cert_half_gap) / 2
  i <- 1L
  while (i <= length(bl)) {
    b <- bl[[i]]
    if (identical(b$type, "page_break")) {
      items[[length(items) + 1L]] <- list(kind = "pagebreak", id = b$id, h = 0)
      i <- i + 1L
      next
    }
    if (identical(b$width, "half")) {
      b2 <- if (i < length(bl) && identical(bl[[i + 1L]]$width, "half") && !identical(bl[[i + 1L]]$type, "page_break")) bl[[i + 1L]]
      L <- .cert_atomic_of(.cert_block_items(ctx, b, hw), b$id)
      R <- if (!is.null(b2)) .cert_atomic_of(.cert_block_items(ctx, b2, hw), b2$id)
      hp <- max(L$h, if (!is.null(R)) R$h else 0)
      if (hp > ctx$avail) {
        for (bb in Filter(Negate(is.null), list(b, b2))) items <- c(items, .cert_block_items(ctx, bb, W))
      } else if (hp > 0) {
        boxes <- list(list(id = L$id, dx = 0, w = hw, h = L$h))
        if (!is.null(R)) boxes[[2]] <- list(id = R$id, dx = hw + .cert_half_gap, w = hw, h = R$h)
        boxes <- Filter(function(bx) bx$h > 0, boxes)
        items[[length(items) + 1L]] <- list(kind = "atomic", id = b$id, h = hp, boxes = boxes,
                                            keep_next = isTRUE((R %||% L)$keep_next), keep_prev = FALSE,
                                            draw = local({ L0 <- L; R0 <- R; function(x, top, w) {
                                              L0$draw(x, top, hw)
                                              if (!is.null(R0)) R0$draw(x + hw + .cert_half_gap, top, hw)
                                            } }))
      }
      i <- i + if (is.null(b2)) 1L else 2L
      next
    }
    its <- .cert_block_items(ctx, b, W)
    if (identical(b$type, "header")) header <- .cert_atomic_of(its, b$id)
    items <- c(items, its)
    i <- i + 1L
  }
  list(items = items, header = header)
}

# Distribute the items over pages of 'avail' inches. A page is a list of entries list(h, draw(x, top, w), boxes).
# Tables split between rows (at least two rows, or the last one, go with the heading; a last row is not left alone);
# keep_next keeps an item with the start of the next one; keep_prev (a note) moves with the item before it; the
# header item starts every following page when given.
.cert_paginate <- function(items, avail, header = NULL) {
  gap <- .cert_gap
  pages <- list()
  cur <- list()
  used <- 0
  base <- 0L
  entry <- function(it, h = it$h, draw = it$draw) {
    list(h = h, draw = draw, boxes = it$boxes %||% list(list(id = it$id, dx = 0, w = NA_real_, h = h)))
  }
  add <- function(e) { cur[[length(cur) + 1L]] <<- e; used <<- used + e$h + gap }
  # the rows i..j of table 'it' as one entry (remembered, so that a note kept with the table can take its last rows
  # along to the next page)
  chunk <- function(it, i, j, first) {
    hh <- if (first) it$head_h else it$cont_head_h
    e <- entry(it, hh + sum(it$row_h[i:j]), function(x, top, w) it$draw_rows(i, j, x, top, w, first = first))
    e$tab <- list(it = it, i = i, j = j, first = first)
    e
  }
  newpage <- function() {
    pages[[length(pages) + 1L]] <<- cur
    cur <<- list()
    used <<- 0
    base <<- 0L
    if (!is.null(header) && header$h > 0) { add(entry(header)); base <<- 1L }
  }
  has <- function() length(cur) > base
  fits <- function(h) used + h <= avail + 1e-6
  n <- length(items)
  start_h <- function(it) if (identical(it$kind, "table")) it$head_h + sum(utils::head(it$row_h, 2L)) else it$h
  chain_h <- function(k) {
    it <- items[[k]]
    if (isTRUE(it$keep_next) && k < n && !identical(items[[k + 1L]]$kind, "pagebreak")) {
      min(avail, it$h + gap + chain_h(k + 1L))
    } else start_h(it)
  }
  for (k in seq_len(n)) {
    it <- items[[k]]
    if (identical(it$kind, "pagebreak")) { if (has()) newpage(); next }
    if (isTRUE(it$keep_next) && has() && !fits(chain_h(k))) newpage()
    if (identical(it$kind, "table")) {
      i <- 1L
      first <- TRUE
      while (i <= it$n) {
        hh <- if (first) it$head_h else it$cont_head_h
        remain <- avail - used - hh
        need <- sum(it$row_h[i:min(i + 1L, it$n)])
        if (remain < need - 1e-6 && has()) { newpage(); remain <- avail - used - hh }
        cs <- cumsum(it$row_h[i:it$n])
        nfit <- max(1L, sum(cs <= remain + 1e-6))
        j <- i + nfit - 1L
        if (j == it$n - 1L && nfit >= 3L) j <- j - 1L
        add(chunk(it, i, j, first))
        i <- j + 1L
        first <- FALSE
      }
    } else {
      if (isTRUE(it$keep_prev) && !fits(it$h) && length(cur) > base) {
        last <- cur[[length(cur)]]
        tb <- last$tab
        room <- avail - (if (!is.null(header)) header$h + gap else 0)
        # (a table with four rows or more here: its last two rows go to the next page with the note, two or more stay
        # with the heading, instead of the whole table moving and leaving the page's foot empty; review 2 of WP4,
        # finding 5)
        if (!is.null(tb) && tb$j - tb$i + 1L >= 4L) {
          k2 <- tb$j - 1L
          tail_e <- chunk(tb$it, k2, tb$j, FALSE)
          if (tail_e$h + gap + it$h <= room) {
            used <- used - last$h - gap
            cur[[length(cur)]] <- NULL
            add(chunk(tb$it, tb$i, k2 - 1L, tb$first))
            newpage()
            add(tail_e)
            last <- NULL
          }
        }
        if (!is.null(last) && length(cur) > base + 1L && last$h + gap + it$h <= room) {
          cur[[length(cur)]] <- NULL
          used <- used - last$h - gap
          newpage()
          add(last)
        }
      }
      if (!fits(it$h) && has()) newpage()
      add(entry(it))
    }
  }
  if (length(cur)) pages[[length(pages) + 1L]] <- cur
  if (!length(pages)) pages <- list(list())
  pages
}

# Fit one line of the footer into maxw: the font shrinks down to 5 pt.
.cert_fit_line <- function(ctx, txt, x, y, maxw, gp, just = "left") {
  if (is.na(txt) || !nzchar(txt)) return(invisible())
  s <- gp$fontsize
  while (s > 5 && .cert_tw(txt, gp) > maxw) { s <- s - 0.5; gp$fontsize <- s }
  .cert_text(ctx, txt, x, y, gp, just = c(just, "centre"))
}

# The footer on every page (5.1 item 10): certificate number and revision, page x of y, form number and template
# version, the verification line (code), a deviation reference when the template prints it, the lookup URL as text,
# and the software, analysis and record line. Returns list(h, draw(page, total, x, bottom, w)).
.cert_footer <- function(ctx, W) {
  p <- ctx$p
  ft <- ctx$lay$page$footer
  gp <- .cert_gp(ctx, size = 7, col = "grey25")
  lh <- 7 / 72 * 1.28
  rev <- as.integer(.cert_n1(p$revision) %|na|% 0)
  left1 <- if (ctx$preview) .cert_join(.cert_lab(ctx, "cert_term", "preview")) else
    paste0(.cert_t1(p$number) %|na|% .cert_dash, "  \u00b7  ", .cert_join(.cert_lab(ctx, "cert_term", "revision", revision = rev)))
  right2 <- character()
  form <- .cert_t1(ft$form_number)
  if (!is.na(form)) right2 <- c(right2, .cert_join(.cert_lab(ctx, "cert_term", "form", form = form)))
  if (isTRUE(ft$template_version) && !is.na(.cert_t1(p$template$version_no))) {
    right2 <- c(right2, .cert_join(.cert_lab(ctx, "cert_term", "template_version", version = .cert_t1(p$template$version_no))))
  }
  right2 <- paste(right2, collapse = "  \u00b7  ")
  verify <- if (ctx$preview) "" else .cert_join(.cert_lab(ctx, "cert_term", "verify_line", code = .cert_t1(p$verify_code) %|na|% .cert_dash))
  dev <- ""
  if (!is.null(p$deviation) && !is.na(.cert_t1(p$deviation$ref)) && identical(ctx$lay$deviation_print, "ref")) {
    dev <- .cert_join(.cert_lab(ctx, "cert_term", "deviation_ref", ref = .cert_t1(p$deviation$ref)))
  }
  url <- .cert_t1(p$lookup$url)
  url_on <- isTRUE(ft$url) && !isFALSE(as.logical(unlist(p$lookup$print_url %||% ctx$lay$lookup$print_url)[1])) && !is.na(url)
  ulines <- if (url_on) .cert_wrap(.cert_fill(.cert_lab1(ctx, ctx$lang1, "cert_term", "lookup"), url = url), W, gp) else character()
  soft <- ""
  if (isTRUE(ft$software)) {
    t <- ctx$test
    a1 <- if (length(t$analyses)) t$analyses[[1]] else list()
    an <- if (!is.null(t$group)) .cert_t1(t$group$number) %|na|% .cert_t1(a1$number) else .cert_t1(a1$number)
    rec <- if (!is.null(t$group)) .cert_t1(t$group$record_sha256) %|na|% .cert_t1(a1$record_sha256) else .cert_t1(a1$record_sha256)
    soft <- .cert_fill(.cert_lab1(ctx, ctx$lang1, "cert_term", "software"), version = .cert_t1(p$software$lcqc_version) %|na|% "",
                       analysis = an %|na|% .cert_dash, record = if (is.na(rec)) .cert_dash else paste0(substr(rec, 1, 8), "\u2026"))
  }
  # (the form number and template version sit on the first line, before "page x of y", so that the verification line
  # has the whole width at 7 pt and wraps rather than shrinks; review 2 of WP4, finding 3)
  # (the verification line keeps its line in a preview too, so that a preview paginates as the certificate does)
  vlines <- if (nzchar(verify)) .cert_wrap(verify, W, gp) else character()
  pg_long <- .cert_join(.cert_lab(ctx, "cert_term", "page_of", page = 99L, pages = 99L))
  r2_first <- nzchar(right2) && .cert_tw(paste0(right2, "  \u00b7  ", pg_long), gp) <= 0.6 * W
  r2_own <- nzchar(right2) && !r2_first
  n_lines <- 1L + max(1L, length(vlines)) + r2_own + (nzchar(dev)) + length(ulines) + nzchar(soft)
  h <- n_lines * lh + 0.08
  draw <- function(page, total, x, bottom, w) {
    ctx$block <- "footer"
    top <- bottom + h
    .rpt_line(x, x + w, top - 0.02, lwd = 0.6, col = "grey50")
    y <- top - 0.065 - lh / 2
    pg <- .cert_join(.cert_lab(ctx, "cert_term", "page_of", page = page, pages = total))
    right1 <- if (r2_first) paste0(right2, "  \u00b7  ", pg) else pg
    .cert_fit_line(ctx, left1, x, y, w - .cert_tw(right1, gp) - 0.2, gp)
    .cert_text(ctx, right1, x + w, y, gp, just = c("right", "centre"))
    y <- y - lh
    for (v in vlines) { .cert_text(ctx, v, x, y, gp); y <- y - lh }
    if (!length(vlines)) y <- y - lh
    if (r2_own) { .cert_fit_line(ctx, right2, x, y, w, gp); y <- y - lh }
    if (nzchar(dev)) { .cert_fit_line(ctx, dev, x, y, w, gp); y <- y - lh }
    for (u in ulines) { .cert_text(ctx, u, x, y, gp); y <- y - lh }
    if (nzchar(soft)) .cert_fit_line(ctx, soft, x, y, w, .cert_gp(ctx, size = 6.5, col = "grey45"))
  }
  list(h = h, draw = draw)
}

# The preview watermark (5.3): "PREVIEW - NOT A CERTIFICATE" across the page, under the content.
.cert_watermark <- function(ctx, PW, PH) {
  ctx$block <- "watermark"
  txt <- unique(.cert_lab(ctx, "cert_term", "preview"))
  ang <- atan(PH / PW) * 180 / pi
  maxw <- sqrt(PW^2 + PH^2) * 0.72
  col <- grDevices::rgb(0.55, 0.10, 0.10, alpha = 0.14)
  for (k in seq_along(txt)) {
    s <- 34
    gp <- grid::gpar(fontsize = s, fontface = "bold", fontfamily = "sans", col = col)
    while (s > 12 && .cert_tw(txt[k], gp) > maxw) { s <- s - 1; gp$fontsize <- s }
    off <- (k - (length(txt) + 1) / 2) * s / 72 * 1.5
    dx <- off * sin(ang * pi / 180)
    dy <- -off * cos(ang * pi / 180)
    .cert_text(ctx, txt[k], PW / 2 + dx, PH / 2 + dy, gp, just = c("centre", "centre"), rot = ang)
  }
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Drawing a rendition
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Draw a rendition of a payload: the one drawing code of the PDF, the preview image and the text dump.
#   payload   the parsed payload (with verify_code, payload_sha256 and lookup$url filled in for an issued one)
#   lang      en, ru, tr or a pair (en+ru, ...)
#   device    "pdf" (cairo PDF, every page) or "png" (one page, 'page', at 'dpi')
#   dump      TRUE: return only the text dump, data.frame(page, block, text) of every string placed, in order
# Returns list(file, pages, page_mm, dump, boxes (page, id, x_mm, y_mm, w_mm, h_mm from the top left), qr).
.cert_draw <- function(payload, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE, file = NULL,
                       device = c("pdf", "png"), page = NULL, dpi = 150, dump = FALSE, ref_chrom = NULL) {
  device <- match.arg(device)
  if (isTRUE(payload$sample) && is.null(chrom)) chrom <- .cert_sample_chrom(payload)
  ctx <- .cert_ctx(payload, lang, chrom = chrom, logo = logo, images = images, preview = preview)
  pg <- .cert_page_mm(ctx$lay$page$size)
  PW <- .cert_in(pg[["w"]])
  PH <- .cert_in(pg[["h"]])
  mar <- .cert_in(as.numeric(unlist(ctx$lay$page$margins_mm)))
  out <- file %||% tempfile("lcqc_cert_", fileext = if (device == "png") ".png" else ".pdf")
  n_dev <- length(grDevices::dev.list())
  if (device == "pdf") {
    # (cairo only: the pdf() device's Type 1 fonts have no Cyrillic and no Turkish letters, so a certificate drawn
    # with it would lose them; review 2 of WP4, doubt on the fallback)
    if (.cert_cairo_ok()) {
      tryCatch(grDevices::cairo_pdf(filename = out, width = PW, height = PH, onefile = TRUE),
               error = function(e) NULL, warning = function(w) NULL)
    }
    if (length(grDevices::dev.list()) == n_dev) {
      .lcqc_abort(c("lcqc_cert_render", "lcqc_cert_error"),
                  "The certificate could not be drawn: R's cairo graphics are not available on this computer.",
                  code = "render_failed")
    }
  } else {
    type <- if (isTRUE(capabilities("cairo"))) "cairo" else getOption("bitmapType")
    grDevices::png(out, width = PW, height = PH, units = "in", res = dpi, bg = "white", type = type)
  }
  dev <- grDevices::dev.cur()
  done <- FALSE
  on.exit({
    if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
    if (!done && is.null(file)) unlink(out)
  }, add = TRUE)
  W <- PW - mar[2] - mar[4]
  x0 <- mar[4]
  footer <- .cert_footer(ctx, W)
  top0 <- PH - mar[1]
  bottom0 <- mar[3] + footer$h + 0.05
  ctx$avail <- top0 - bottom0
  fl <- .cert_flow(ctx, W)
  pages <- .cert_paginate(fl$items, ctx$avail, if (isTRUE(ctx$lay$page$header_repeat)) fl$header)
  total <- length(pages)
  todo <- if (device == "png" || !is.null(page)) min(max(1L, as.integer(page %||% 1L)), total) else seq_len(total)
  ctx$dump <- list()
  for (k in seq_along(todo)) {
    p <- todo[k]
    if (k > 1L) grid::grid.newpage()
    ctx$page <- p
    if (ctx$preview) .cert_watermark(ctx, PW, PH)
    footer$draw(p, total, x0, mar[3], W)
    top <- top0
    for (e in pages[[p]]) {
      e$draw(x0, top, W)
      for (bx in e$boxes) {
        ctx$boxes[[length(ctx$boxes) + 1L]] <- data.frame(page = p, id = bx$id, x_mm = (x0 + bx$dx) * 25.4,
                                                          y_mm = (PH - top) * 25.4, w_mm = (if (is.na(bx$w)) W else bx$w) * 25.4,
                                                          h_mm = bx$h * 25.4, stringsAsFactors = FALSE)
      }
      top <- top - e$h - .cert_gap
    }
  }
  grDevices::dev.off(dev)
  done <- TRUE
  d <- if (length(ctx$dump)) do.call(rbind, ctx$dump) else matrix(character(), 0, 3)
  dump_df <- data.frame(page = as.integer(d[, 1]), block = d[, 2], text = d[, 3], stringsAsFactors = FALSE)
  if (dump) {
    if (is.null(file)) unlink(out)
    return(dump_df)
  }
  boxes <- if (length(ctx$boxes)) do.call(rbind, ctx$boxes) else
    data.frame(page = integer(), id = character(), x_mm = numeric(), y_mm = numeric(), w_mm = numeric(), h_mm = numeric())
  list(file = out, pages = total, page_mm = pg, dump = dump_df, boxes = boxes, qr = ctx$qr)
}

#' @title Draw a column test certificate as a PDF
#'
#' @description Draws one rendition (language) of a certificate from its payload, with the block layout of its
#' template (design/phase3_certificates_spec.md 5.3 and 5.10): an A4 PDF with the header (logo or a placeholder box,
#' the company block, the title, the number, revision and date of issue), the column and the test conditions, the
#' chromatogram, the peak and specification tables (split over pages with their headings repeated), the overall
#' result, the statements, the release and the QR code of the lookup URL, and on every page the footer with the
#' number, "page x of y" and the verification code. The certificate records call it when a certificate is approved
#' or a language is added (\code{\link{lcqc_db_certificate_approve}}, \code{\link{lcqc_db_certificate_render}}).
#'
#' @param payload The certificate payload: the parsed stored payload with \code{verify_code}, \code{payload_sha256}
#' and \code{lookup$url} filled in, a payload of \code{\link{lcqc_db_certificate_payload}} (a preview) or
#' \code{\link{lcqc_cert_sample_payload}}.
#' @param file The PDF file to write.
#' @param lang \code{"en"}, \code{"ru"}, \code{"tr"}, or a pair printed side by side in the labels
#' (\code{"en+ru"}, \code{"en+tr"}, \code{"ru+en"}, \code{"tr+en"}; numbers in the format of the first language).
#' @param chrom The chromatogram: a \code{data.frame} with \code{time} (min) and \code{signal}, or \code{NULL} (the
#' figure then says that the chromatogram is not available).
#' @param ref_chrom The reference chromatogram of the overlay (LCQC 1.4.1); accepted and not drawn in 1.4.0.
#' @param logo A PNG or JPEG file of the logo, or \code{NULL} (a placeholder box is drawn).
#' @param preview \code{TRUE} draws "PREVIEW - NOT A CERTIFICATE" across every page and no number, approver or
#' verification code.
#' @param images The files of the image blocks: a \code{list} of PNG or JPEG paths named by their SHA-256.
#'
#' @return \code{file}, invisibly, with the attribute \code{pages}.
#'
#' @details The certificate never prints a pass word ("Conforms") beside a value outside the printed limit, judged
#' as printed (the value and the limits rounded half up to the specification's decimals): such a payload is refused
#' with an error of class \code{lcqc_cert_render} and code \code{"conform_mismatch"} (in a preview the row is shown as
#' not conforming). Nothing of the peak editor is printed: the payload holds no edit log and the chromatogram is drawn
#' from the signal alone. Lot certificates (LCQC 1.4.1) are refused with code \code{"lot_certificate"}.
#'
#' @seealso \code{\link{lcqc_cert_preview}}, \code{\link{lcqc_template_layout}}, \code{\link{lcqc_cert_sample_payload}}
#' @export
#'
#' @examples
#' \donttest{
#' f <- tempfile(fileext = ".pdf")
#' lcqc_certificate_pdf(lcqc_cert_sample_payload(), f, lang = "en", preview = TRUE)
#' }
lcqc_certificate_pdf <- function(payload, file, lang, chrom = NULL, ref_chrom = NULL, logo = NULL, preview = FALSE,
                                 images = NULL) {
  if (is.character(payload) && length(payload) == 1L) payload <- jsonlite::fromJSON(payload, simplifyVector = FALSE)
  if (missing(file) || !is.character(file) || length(file) != 1L || is.na(file)) stop("Give the PDF file to write.", call. = FALSE)
  r <- .cert_draw(payload, lang, chrom = chrom, logo = logo, images = images, preview = preview, device = "pdf",
                  ref_chrom = ref_chrom)
  on.exit(unlink(r$file), add = TRUE)
  # (drawn to a temporary file and copied: the PDF devices cannot write to a path holding '%')
  if (!isTRUE(file.copy(r$file, file, overwrite = TRUE))) {
    stop("The certificate could not be saved as '", file, "'. Choose another folder.", call. = FALSE)
  }
  invisible(structure(file, pages = r$pages))
}

#' @title Preview a certificate template
#'
#' @description Draws one page of a certificate template as an image, with the same drawing code as the PDF (what
#' the preview shows is what prints), for the template editor's live preview: from a sample analysis (a payload of
#' \code{\link{lcqc_db_certificate_payload}}) or from the built-in synthetic payload
#' (\code{\link{lcqc_cert_sample_payload}}). Every page carries the watermark "PREVIEW - NOT A CERTIFICATE".
#'
#' @param template The layout (a \code{list} or its JSON, checked with \code{\link{lcqc_template_validate}}; a layout
#' with errors is refused with class \code{lcqc_template_invalid}) or a template read by
#' \code{\link{lcqc_template_read}} (its logo and images are used).
#' @param payload A payload to fill the template with, or \code{NULL} for the synthetic one. Its template layout and
#' labels are replaced by \code{template}'s.
#' @param lang The language (default: the template's default language).
#' @param page The page to draw.
#' @param file The PNG file to write (default: a temporary file).
#' @param dpi The resolution.
#' @param chrom,logo,images As in \code{\link{lcqc_certificate_pdf}} (the template's logo and images by default).
#' @param as \code{"png"} (the file's path) or \code{"raster"} (a raster image).
#'
#' @return The PNG file's path (or the raster) with the attributes \code{pages} (the number of pages), \code{page},
#' \code{boxes} (the blocks drawn on that page: \code{id}, \code{x_mm}, \code{y_mm} (from the page's top left),
#' \code{w_mm}, \code{h_mm}, so that a click on the preview can select a block) and \code{page_mm} (the page size).
#'
#' @seealso \code{\link{lcqc_certificate_pdf}}, \code{\link{lcqc_template_layout}}
#' @export
#'
#' @examples
#' \donttest{
#' png <- lcqc_cert_preview(lcqc_template_layout("compact"), lang = "ru")
#' attr(png, "pages")
#' }
lcqc_cert_preview <- function(template, payload = NULL, lang = NULL, page = 1L, file = NULL, dpi = 96, chrom = NULL,
                              logo = NULL, images = NULL, as = c("png", "raster")) {
  as <- match.arg(as)
  logo_t <- NULL
  imgs_t <- NULL
  layout <- template
  if (is.list(template) && !is.null(template$layout) && is.null(template$blocks)) {
    layout <- template$layout
    logo_t <- template$logo$path
    if (length(template$images)) {
      imgs_t <- stats::setNames(lapply(template$images, `[[`, "path"), vapply(template$images, `[[`, "", "sha256"))
    }
  }
  lay <- .lcqc_cert_layout(layout, kind = "column")$layout
  if (is.null(payload)) {
    payload <- lcqc_cert_sample_payload(lay)
  } else {
    payload$template$layout <- lay
    payload$labels <- .lcqc_cert_payload_labels(lay)
    payload$lookup$url_template <- if (nzchar(lay$lookup$url)) lay$lookup$url else NULL
    payload$lookup$qr <- isTRUE(lay$lookup$qr)
    payload$lookup$print_url <- isTRUE(lay$lookup$print_url)
    payload$lookup$url <- .lcqc_cert_lookup_url(payload, NA)
  }
  lang <- lang %||% lay$languages$default
  r <- .cert_draw(payload, lang, chrom = chrom, logo = logo %||% logo_t, images = images %||% imgs_t, preview = TRUE,
                  file = file, device = "png", page = page, dpi = dpi)
  pg <- min(max(1L, as.integer(page)), r$pages)
  boxes <- r$boxes[r$boxes$page == pg, , drop = FALSE]
  rownames(boxes) <- NULL
  out <- if (as == "raster") grDevices::as.raster(magick::image_read(r$file)) else r$file
  if (as == "raster" && is.null(file)) unlink(r$file)
  attr(out, "pages") <- r$pages
  attr(out, "page") <- pg
  attr(out, "boxes") <- boxes
  attr(out, "page_mm") <- r$page_mm
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The built-in synthetic payload (previews without a saved analysis, tests, reviewers' samples)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title A synthetic certificate payload
#'
#' @description A payload with made-up data (a reversed-phase test mix of uracil, acetophenone, toluene and
#' naphthalene; placeholder serial, part and lot numbers and names), shaped as the payload of an issued certificate,
#' for the template editor's preview when no analysis is chosen, for tests and for sample certificates. It names no
#' company and no real column.
#'
#' @param layout The template layout (default: the compact starting layout).
#' @param verdict \code{"pass"} or \code{"fail"} (the symmetry factor of naphthalene out of its limit).
#' @param group \code{TRUE}: the values are means of a replicate group of three injections, with %RSD.
#'
#' @return A payload (a \code{list}) with \code{sample = TRUE}, without number, issue time or verification code (set
#' \code{number}, \code{issued_at}, \code{verify_code} and \code{lookup$url} to draw it as an issued certificate).
#'
#' @seealso \code{\link{lcqc_cert_preview}}, \code{\link{lcqc_certificate_pdf}}
#' @export
lcqc_cert_sample_payload <- function(layout = NULL, verdict = c("pass", "fail"), group = FALSE) {
  verdict <- match.arg(verdict)
  lay <- if (is.null(layout)) lcqc_template_layout("compact") else .lcqc_cert_layout(layout, kind = "column")$layout
  dd <- lay$decimals
  nm <- function(en, ru, tr) list(en = en, ru = ru, tr = tr)
  val <- function(v, d) if (is.na(v)) NULL else list(value = v, printed = .lcqc_spec_printed(v, d))
  fail <- verdict == "fail"
  P <- data.frame(seq = 1:4, lineage = paste0("sample-peak-", 1:4), role = c("void", "analyte", "analyte", "analyte"),
                  rt = c(1.102, 2.618, 4.734, 6.151), k = c(NA, 1.376, 3.296, 4.582), N = c(NA, 11873, 13205, 13452),
                  asym = c(NA, 1.12, 1.06, if (fail) 1.42 else 1.08), Rs = c(NA, 12.41, 14.02, 7.35),
                  alpha = c(NA, NA, 2.395, 1.390), area = c(612.4, 1580.2, 2210.7, 2702.3), height = c(85.1, 210.4, 262.9, 301.7),
                  named = c(TRUE, TRUE, TRUE, TRUE), stringsAsFactors = FALSE)
  P$area_pct <- P$area / sum(P$area) * 100
  names_ <- list(nm("Uracil", "\u0423\u0440\u0430\u0446\u0438\u043b", "Urasil"),
                 nm("Acetophenone", "\u0410\u0446\u0435\u0442\u043e\u0444\u0435\u043d\u043e\u043d", "Asetofenon"),
                 nm("Toluene", "\u0422\u043e\u043b\u0443\u043e\u043b", "Toluen"),
                 nm("Naphthalene", "\u041d\u0430\u0444\u0442\u0430\u043b\u0438\u043d", "Naftalin"))
  rsd_rt <- c(0.04, 0.03, 0.03, 0.02)
  rsd_area <- c(0.41, 0.28, 0.25, 0.31)
  # (the decimals of a peak-table value are the specification's where one exists for it, else the template's, as in
  # a real payload (R20); review 2 of WP4, finding 6)
  sdec <- list(k = c(NA, NA, 2L, NA), N = c(NA, NA, 0L, 0L), asym = c(NA, NA, NA, 2L), Rs = c(NA, NA, 1L, NA))
  dec <- function(f, i, d) if (!is.null(sdec[[f]]) && !is.na(sdec[[f]][i])) sdec[[f]][i] else d
  peaks <- lapply(seq_len(nrow(P)), function(i) {
    list(seq = P$seq[i], lineage = P$lineage[i], role = P$role[i], found = TRUE, peak_no = i, name = names_[[i]], conc = NULL,
         rt = val(P$rt[i], dd$rt), k = val(P$k[i], dec("k", i, dd$k)), N = val(P$N[i], dec("N", i, dd$N)),
         Nm = val(P$N[i] / 0.15, dec("N", i, dd$N)), asym = val(P$asym[i], dec("asym", i, dd$asym)),
         Rs = val(P$Rs[i], dec("Rs", i, dd$Rs)), Rs_adjacent_named = P$named[i],
         alpha = val(P$alpha[i], dd$alpha), area = val(P$area[i], 2L), area_pct = val(P$area_pct[i], 2L),
         height = val(P$height[i], 2L),
         rsd_rt = if (group) val(rsd_rt[i], 2L), rsd_area = if (group) val(rsd_area[i], 2L))
  })
  pk <- function(i) list(lineage = P$lineage[i], name = names_[[i]])
  spec <- function(seq, metric, scope, peak, peak2 = NULL, lower = NA, upper = NA, decimals, value, pass = TRUE,
                   severity = "release", unit = NULL) {
    lim_lo <- if (is.na(lower)) NULL else lower
    lim_hi <- if (is.na(upper)) NULL else upper
    list(seq = seq, uid = paste0("sample-spec-", seq), metric = metric, scope = scope, label = NULL,
         peak = if (!is.null(peak)) pk(peak), peak2 = if (!is.null(peak2)) pk(peak2), lower = lim_lo, upper = lim_hi,
         lower_incl = TRUE, upper_incl = TRUE, limit_lower = lim_lo, limit_upper = lim_hi, decimals = as.integer(decimals),
         unit = unit, rule = "fixed", rule_b = NULL, n = NULL, value = value,
         printed = .lcqc_spec_printed(value, decimals), pass = pass, severity = severity, problem = NULL, detail = NULL)
  }
  specs <- list(spec(1L, "k", "peak", 3L, lower = 3.0, upper = 3.6, decimals = 2, value = P$k[3]),
                spec(2L, "N_USP", "peak", 4L, lower = 10000, decimals = 0, value = P$N[4]),
                spec(3L, "Tf", "peak", 4L, lower = 0.9, upper = 1.3, decimals = 2, value = P$asym[4], pass = !fail),
                spec(4L, "Rs_USP", "pair", 2L, 3L, lower = 2.0, decimals = 1, value = P$Rs[3]),
                spec(5L, "bp", "column", NULL, upper = 200, decimals = 0, value = 142.3),
                spec(6L, "N_USP", "peak", 3L, lower = 8000, decimals = 0, value = P$N[3], severity = "info"))
  if (group) specs[[length(specs) + 1L]] <- spec(7L, "rsd_area", "replicate", 4L, upper = 0.85, decimals = 2, value = 0.31)
  n <- if (group) 3L else 1L
  analyses <- lapply(seq_len(n), function(i) {
    list(uid = paste0("sample-analysis-", i), number = sprintf("A-%06d", i), record_sha256 = strrep("0", 64),
         file_sha256 = strrep("0", 64), injection_no = if (group) i)
  })
  test <- list(
    seq = 1L, method = list(name = "Column test method (sample)", version_no = 1L, uid = "sample-method", settings_sha256 = NULL,
                            match = TRUE),
    metrics = list(plate = "N_USP", plates_per = "column", asym = "Tf", res = "Rs_USP"),
    t0_marker = names_[[1]],
    analyses = analyses,
    group = if (group) list(uid = "sample-group", number = "G-000001", n = n, record_sha256 = strrep("0", 64)),
    evaluation = list(uid = "sample-evaluation", no = 1L, results_sha256 = strrep("0", 64)),
    flags_acknowledged = list(), test_date = "2027-01-13", analyst = "J. Doe",
    instrument = list(name = "HPLC 01", model = NULL, serial_no = NULL, qualification_ref = NULL, qualified_until = NULL),
    test_mix = list(name = "Reversed-phase test mix (sample)", lot_number = "TM-0000", expires_on = "2027-06-30"),
    conditions = list(mobile_phase = "Acetonitrile/water 60:40 (v/v)", flow = "1.0 mL/min", temperature = "30 \u00b0C",
                      detection = "UV 254 nm", injection_volume = "5 \u00b5L"),
    injections = n,
    bp = list(value = 142.3, printed = "142", unit = "bar", corrected = FALSE),
    peaks = peaks, specs = specs)
  col <- list(uid = "sample-column", serial = "SN-0000001", part_number = "PN-0000-000", product_name = "C18 column (sample)",
              line = NULL, phase = "C18", usp_class = "L1", length_mm = 150, id_mm = 4.6, particle_um = 5, pore_A = 100,
              lot_number = "LOT-0000", packed_on = "2027-01-10", storage_solvent = "Acetonitrile/water 65:35", lot_block = NULL)
  lk <- list(url_template = if (nzchar(lay$lookup$url)) lay$lookup$url else NULL, qr = isTRUE(lay$lookup$qr),
             print_url = isTRUE(lay$lookup$print_url),
             values = list(serial = col$serial, part_number = col$part_number, lot = col$lot_number, number = NULL,
                           revision = 0L, uid = col$uid))
  pl <- list(
    payload_version = 1L, kind = "column_certificate", sample = TRUE, number = NULL, revision = 0L, supersedes = NULL,
    issued_at = NULL, company_tz = "UTC",
    template = list(uid = "sample-template", name = "Sample", version_uid = "sample-template-version", version_no = 1L,
                    logo_sha256 = NULL, layout = lay),
    labels = .lcqc_cert_payload_labels(lay),
    column = col, tests = list(test), verdict = verdict,
    figure = list(analysis_file_sha256 = NULL, reference = NULL),
    release = list(analyst = "J. Doe", requested_by = NULL, approved_by = NULL, approved_name = "R. Roe",
                   approved_title = nm("Head of Quality Control",
                                       paste0("\u041d\u0430\u0447\u0430\u043b\u044c\u043d\u0438\u043a \u043e\u0442\u0434\u0435\u043b\u0430 ",
                                              "\u043a\u043e\u043d\u0442\u0440\u043e\u043b\u044f \u043a\u0430\u0447\u0435\u0441\u0442\u0432\u0430"),
                                       "Kalite Kontrol M\u00fcd\u00fcr\u00fc"),
                   approved_at = NULL, self_approved = FALSE),
    deviation = NULL, retest_after_return = FALSE, order_ref = NULL, lookup = lk, fields = list(),
    software = list(lcqc_version = .lcqc_version(), r_version = R.version.string, db_uid = NULL, db_name = NULL),
    verify_code = NA_character_, payload_sha256 = NA_character_)
  for (b in lay$blocks) if (identical(b$type, "field") && !is.null(b$source)) pl$fields[[b$source]] <- "(sample value)"
  pl$lookup$url <- .lcqc_cert_lookup_url(pl, NA)
  pl
}

# The chromatogram of a synthetic payload: Gaussian peaks (with a slight tail) at the peaks' retention times, widths
# from their plate numbers, on a gently drifting baseline, at 10 points per second. Deterministic (no random numbers).
.cert_sample_chrom <- function(payload) {
  pk <- payload$tests[[1]]$peaks %||% list()
  rts <- vapply(pk, function(p) .cert_n1(p$rt$value), 0)
  if (!length(rts) || all(is.na(rts))) return(NULL)
  tmax <- max(rts, na.rm = TRUE) * 1.25 + 0.5
  t <- seq(0, tmax, by = 1 / 600)
  # (a smooth drift only: a fast ripple looked like a dashed line on screen; review 2 of WP4, finding 8)
  y <- 0.6 + 0.25 * t / tmax + 0.05 * sin(t * 1.7 + 1)
  for (p in pk) {
    rt <- .cert_n1(p$rt$value)
    if (is.na(rt)) next
    N <- .cert_n1(p$N$value)
    if (is.na(N)) N <- 2500
    h <- .cert_n1(p$height$value)
    if (is.na(h)) h <- 100
    s <- rt / sqrt(N)
    y <- y + h * exp(-0.5 * ((t - rt) / s)^2) + 0.12 * h * exp(-0.5 * ((t - rt - 1.5 * s) / (1.6 * s))^2)
  }
  data.frame(time = t, signal = y)
}
