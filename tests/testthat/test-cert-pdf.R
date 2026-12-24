# Certificate drawing (Phase 3 WP4, design/phase3_certificates_spec.md 5.1, 5.3, 5.6, 5.7, 5.10): the block layout
# engine (every block type, half-width rows, page breaks, tables split over pages with their headings repeated,
# keep_with_next), the renditions in English, Russian, Turkish and pairs (labels and number formats, long words
# wrapped and never cut), the firm rule (never "Conforms" beside a value outside its printed limit), no peak-editor
# marks, no company names (placeholders only), the QR code of the lookup URL, the preview image for the template
# editor, the text dump of the deep check, and a certificate issued through the records with the real drawing code.

skip_if_not_installed("jsonlite")
skip_if_not_installed("magick")

# A payload drawn as an issued certificate (number, issue time, code, lookup URL filled in).
issued <- function(layout = NULL, verdict = "pass", group = FALSE, url = "https://www.example.com/coa?pn={part_number}&sn={serial}&v={verify}") {
  l <- layout %||% lcqc_template_layout("compact")
  if (!is.null(url)) l$lookup$url <- url
  p <- lcqc_cert_sample_payload(l, verdict = verdict, group = group)
  p$number <- "CC-2027-00012"
  p$issued_at <- "2027-01-14T07:32:00Z"
  p$release$approved_at <- p$issued_at
  p$verify_code <- "3FA2-91C0-7B"
  p$lookup$values$number <- p$number
  p$lookup$url <- lcqc:::.lcqc_cert_lookup_url(p, p$verify_code)
  p
}
draw <- function(p, lang = "en", ...) lcqc:::.cert_draw(p, lang, ...)
# Every string placed, as one text (thin and narrow spaces as plain spaces).
flat <- function(d) gsub("[\u2009\u202f\u00a0]", " ", paste(d$text, collapse = "\n"))
# A layout with every block type of a column certificate.
all_blocks <- function() {
  l <- lcqc_template_layout("compact")
  l$blocks <- list(
    list(type = "header", id = "hdr"), list(type = "column", width = "half", id = "col"),
    list(type = "conditions", width = "half", id = "cond"), list(type = "chromatogram", id = "chr", height_mm = 35),
    list(type = "peaks", id = "pks", columns = c("no", "name", "rt", "k", "N", "N_per_m", "asym", "Rs", "alpha", "area_pct")),
    list(type = "specs", id = "spc"), list(type = "result", id = "res"),
    list(type = "text", id = "txt", terms = c("decision_rule", "relates_only"), text = list(en = "Serial {serial}, lot {lot}.",
                                                                                       ru = "\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 {serial}.")),
    list(type = "field", id = "fld", width = "half", source = "product.storage_solvent",
         label = list(en = "Shipping solvent", ru = "\u0420\u0430\u0441\u0442\u0432\u043e\u0440\u0438\u0442\u0435\u043b\u044c", tr = "Sevkiyat \u00e7\u00f6z\u00fcc\u00fcs\u00fc")),
    list(type = "image", id = "img", width = "half", sha256 = strrep("a", 64), width_mm = 30, height_mm = 12),
    list(type = "spacer", id = "spa", height_mm = 4), list(type = "page_break", id = "brk"),
    list(type = "release", id = "rel", width = "half", signature_lines = TRUE), list(type = "qr", id = "qrb", width = "half"))
  l
}

test_that("every block type is drawn; half blocks share a row; a page break starts a new page", {
  p <- issued(all_blocks())
  r <- draw(p, "en")
  on.exit(unlink(r$file))
  expect_true(file.exists(r$file) && file.size(r$file) > 1000)
  expect_identical(r$pages, 2L)
  b <- r$boxes
  for (id in c("hdr", "col", "cond", "chr", "pks", "spc", "res", "txt", "fld", "img", "spa", "rel", "qrb")) {
    expect_true(id %in% b$id, info = id)
  }
  # text placed by every block with text
  for (id in c("hdr", "col", "cond", "chr", "pks", "spc", "res", "txt", "fld", "img", "rel", "qrb")) {
    expect_true(id %in% r$dump$block, info = id)
  }
  # half blocks: same top, the right one to the right of the left one
  hb <- b[b$id %in% c("col", "cond"), ]
  expect_equal(hb$y_mm[1], hb$y_mm[2])
  expect_true(hb$x_mm[hb$id == "cond"] > hb$x_mm[hb$id == "col"] + hb$w_mm[hb$id == "col"])
  expect_equal(b$x_mm[b$id == "fld"] < b$x_mm[b$id == "img"], TRUE)
  # the page break: release and QR code on page 2, with the header repeated there
  expect_identical(unique(b$page[b$id %in% c("rel", "qrb")]), 2L)
  expect_true(all(c(1L, 2L) %in% b$page[b$id == "hdr"]))
  # the field's value, the text tokens filled, the image placeholder, the signature lines
  txt <- flat(r$dump)
  expect_match(txt, "Shipping solvent")
  expect_match(txt, "Serial SN-0000001, lot LOT-0000.", fixed = TRUE)
  expect_match(txt, "Image")
  expect_true(any(grepl("^_+$", r$dump$text[r$dump$block == "rel"])))
  # no header repeat: page 2 starts with the release
  l <- all_blocks()
  l$page$header_repeat <- FALSE
  r2 <- draw(issued(l), "en")
  on.exit(unlink(r2$file), add = TRUE)
  expect_false(2L %in% r2$boxes$page[r2$boxes$id == "hdr"])
})

test_that("the header: placeholder logo box and company data, title, number, revision, supersedes, issue date", {
  p <- issued()
  p$revision <- 1L
  p$supersedes <- list(number = "CC-2027-00012", revision = 0L, reason = "template corrected")
  p$company_tz <- "Europe/Istanbul"
  d <- draw(p, "en", dump = TRUE)
  txt <- flat(d)
  expect_match(txt, "Logo")
  expect_match(txt, "Company name")
  expect_match(txt, "Street and number")
  expect_match(txt, "Column Test Certificate")
  expect_match(txt, "Certificate No. CC-2027-00012")
  expect_match(txt, "Rev. 1, supersedes CC-2027-00012 rev. 0", fixed = TRUE)
  expect_match(txt, "Date of issue: 2027-01-14")
  # approval time in the company time zone (UTC+3)
  expect_match(txt, "2027-01-14 10:32 (UTC+03:00)", fixed = TRUE)
  # never printed: self-approval, the evaluation's cause and reason
  p$release$self_approved <- TRUE
  p$tests[[1]]$evaluation$cause <- "one_off"
  p$tests[[1]]$evaluation$reason <- "SECRET-REASON"
  d2 <- draw(p, "en", dump = TRUE)
  expect_identical(d2$text, d$text)
  expect_false(grepl("SECRET-REASON|one_off|self", flat(d2)))
  # a logo file is drawn instead of the placeholder
  f <- tempfile(fileext = ".png")
  grDevices::png(f, 200, 80)
  grid::grid.rect(gp = grid::gpar(fill = "navy"))
  grDevices::dev.off()
  on.exit(unlink(f))
  d3 <- draw(p, "en", logo = f, dump = TRUE)
  expect_false("Logo" %in% d3$text)
})

test_that("the footer on every page: number and revision, page x of y, template version, verification code, URL, software", {
  l <- lcqc_template_layout("compact")
  l$page$footer$form_number <- "QA-F-000"
  p <- issued(l)
  p$template$version_no <- 3L
  p$deviation <- list(ref = "DV-0042", reason = "column oven replaced")
  # many peaks: two pages
  pk <- p$tests[[1]]$peaks
  p$tests[[1]]$peaks <- c(pk, lapply(5:60, function(i) { x <- pk[[4]]; x$seq <- i; x$name <- list(en = paste("Peak", i), ru = paste("\u041f\u0438\u043a", i), tr = paste("Pik", i)); x }))
  r <- draw(p, "en")
  on.exit(unlink(r$file))
  expect_gte(r$pages, 2L)
  f <- r$dump[r$dump$block == "footer", ]
  for (pg in seq_len(r$pages)) {
    ft <- flat(f[f$page == pg, ])
    expect_match(ft, "CC-2027-00012  \u00b7  Rev. 0", fixed = TRUE)
    expect_match(ft, sprintf("Page %d of %d", pg, r$pages), fixed = TRUE)
    expect_match(ft, "Form QA-F-000  \u00b7  template v3", fixed = TRUE)
    expect_match(ft, "verify with code 3FA2-91C0-7B", fixed = TRUE)
    expect_match(ft, "Deviation ref. DV-0042", fixed = TRUE)
    expect_match(ft, "Online: https://www.example.com/coa?pn=PN-0000-000&sn=SN-0000001&v=3FA2-91C0-7B", fixed = TRUE)
    expect_match(ft, "LCQC .* A-000001 .* record 00000000\u2026")
  }
  # the deviation reference is not printed when the template says so
  p$template$layout$deviation_print <- "none"
  expect_false(grepl("DV-0042", flat(draw(p, "en", dump = TRUE))))
})

test_that("tables split over pages with the heading and column header repeated; no row is left alone", {
  p <- issued()
  pk <- p$tests[[1]]$peaks
  p$tests[[1]]$peaks <- c(pk, lapply(5:70, function(i) { x <- pk[[4]]; x$seq <- i; x$name <- list(en = paste("Peak", i), ru = paste("\u041f\u0438\u043a", i), tr = paste("Pik", i)); x }))
  r <- draw(p, "en")
  on.exit(unlink(r$file))
  pk_pages <- unique(r$boxes$page[r$boxes$id == "b5"])
  expect_gte(length(pk_pages), 2L)
  for (pg in pk_pages) {
    t <- r$dump$text[r$dump$page == pg & r$dump$block == "b5"]
    expect_true("tR (min)" %in% t, info = pg)
  }
  expect_true(any(grepl("Peaks (continued)", r$dump$text, fixed = TRUE)))
  # every peak once, in order
  nm <- r$dump$text[r$dump$block == "b5" & grepl("^(Peak [0-9]+|Uracil|Acetophenone|Toluene|Naphthalene)$", r$dump$text)]
  expect_identical(nm, c("Uracil", "Acetophenone", "Toluene", "Naphthalene", paste("Peak", 5:70)))
  # the last chunk holds at least two rows
  last <- max(pk_pages)
  expect_gte(sum(grepl("^Peak [0-9]+$", r$dump$text[r$dump$page == last & r$dump$block == "b5"])), 2L)
  # pagination: a chunk never runs below the footer
  for (pg in unique(r$boxes$page)) {
    bb <- r$boxes[r$boxes$page == pg, ]
    expect_true(all(bb$y_mm + bb$h_mm <= 297 - 10 - 13), info = pg)
  }
})

test_that("keep_with_next keeps a block with the start of the next one", {
  l <- lcqc_template_layout("compact")
  sp <- function(h) list(type = "spacer", height_mm = h)
  # the result fits at the foot of page 1, the start of the specifications does not
  l$blocks <- list(list(type = "header"), sp(100), sp(100), sp(5), list(type = "result", keep_with_next = TRUE, id = "r1"),
                   list(type = "specs", id = "s1"), list(type = "release"))
  r <- draw(issued(l, url = NULL), "en")
  on.exit(unlink(r$file))
  expect_identical(r$boxes$page[r$boxes$id == "r1"], 2L)
  expect_identical(r$boxes$page[r$boxes$id == "s1"][1], 2L)
  l$blocks[[5]]$keep_with_next <- FALSE
  r2 <- draw(issued(l, url = NULL), "en")
  on.exit(unlink(r2$file), add = TRUE)
  expect_identical(r2$boxes$page[r2$boxes$id == "r1"], 1L)
  expect_identical(r2$boxes$page[r2$boxes$id == "s1"][1], 2L)
})

test_that("the compact starting layout prints a four-peak test on one page in English, Russian and Turkish", {
  p <- issued()
  for (lg in c("en", "ru", "tr")) {
    d <- draw(p, lg, dump = TRUE)
    expect_identical(max(d$page), 1L, info = lg)
    expect_true(all(c("b9", "b10") %in% d$block), info = lg)
  }
})

test_that("labels and number formats in English, Russian, Turkish and pairs", {
  p <- issued()
  en <- flat(draw(p, "en", dump = TRUE))
  ru <- flat(draw(p, "ru", dump = TRUE))
  tr <- flat(draw(p, "tr", dump = TRUE))
  bi <- flat(draw(p, "en+ru", dump = TRUE))
  expect_match(en, "Column Test Certificate")
  expect_match(ru, "\u041f\u0430\u0441\u043f\u043e\u0440\u0442 \u0445\u0440\u043e\u043c\u0430\u0442\u043e\u0433\u0440\u0430\u0444\u0438\u0447\u0435\u0441\u043a\u043e\u0439 \u043a\u043e\u043b\u043e\u043d\u043a\u0438")
  expect_match(tr, "Kolon Test Sertifikas\u0131")
  # decimal point in English, decimal comma in Russian and Turkish; thousands grouped by a thin space
  expect_match(en, "\n1.08\n", fixed = TRUE)
  expect_match(ru, "\n1,08\n", fixed = TRUE)
  expect_match(tr, "\n1,08\n", fixed = TRUE)
  expect_match(en, "\n13 452\n", fixed = TRUE)
  expect_match(ru, "\n13 452\n", fixed = TRUE)
  expect_match(ru, "\u2265 10 000", fixed = TRUE)
  expect_match(ru, "0,90\u20131,30", fixed = TRUE)
  expect_match(ru, "\u0421\u043e\u043e\u0442\u0432\u0435\u0442\u0441\u0442\u0432\u0443\u0435\u0442")
  expect_match(tr, "Uygun")
  expect_match(ru, "14.01.2027", fixed = TRUE)
  expect_match(en, "2027-01-14", fixed = TRUE)
  # peak names in the language
  expect_match(ru, "\u041d\u0430\u0444\u0442\u0430\u043b\u0438\u043d")
  expect_match(tr, "Naftalin")
  # the pair: both titles, "Serial number / ..." labels, both names, the numbers of the first language
  expect_match(bi, "Column Test Certificate")
  expect_match(bi, "\u041f\u0430\u0441\u043f\u043e\u0440\u0442 \u0445\u0440\u043e\u043c\u0430\u0442\u043e\u0433\u0440\u0430\u0444\u0438\u0447\u0435\u0441\u043a\u043e\u0439")
  expect_match(bi, "Product / \u041f\u0440\u043e\u0434\u0443\u043a\u0442", fixed = TRUE)
  # (a label too long for one line: a line per language)
  expect_match(bi, "Serial number\n\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440", fixed = TRUE)
  expect_match(bi, "Naphthalene\n\u041d\u0430\u0444\u0442\u0430\u043b\u0438\u043d", fixed = TRUE)
  expect_match(bi, "\n1.08\n", fixed = TRUE)
  expect_false(grepl("\n1,08\n", bi, fixed = TRUE))
  # never a bare As or Tf: the asymmetry column names the measure and its height, with the formula under the table
  expect_match(en, "Symmetry factor, 5 % height", fixed = TRUE)
  expect_match(en, "Symmetry factor T = W0.05 / (2 f)", fixed = TRUE)
  expect_match(ru, "\u0424\u0430\u043a\u0442\u043e\u0440 \u0441\u0438\u043c\u043c\u0435\u0442\u0440\u0438\u0438")
  # k names the t0 marker; Rs from an unnamed peak is marked with a dagger and explained
  expect_match(en, "k (t0: Uracil)", fixed = TRUE)
  # (the sample names every peak's neighbour: an unnamed one is made here)
  pu <- p
  pu$tests[[1]]$peaks[[3]]$Rs_adjacent_named <- FALSE
  enu <- flat(draw(pu, "en", dump = TRUE))
  expect_match(enu, "14.0\u2020", fixed = TRUE)
  expect_match(enu, "\u2020 resolution from an unnamed peak", fixed = TRUE)
  # template terms override the fixed words per language
  l <- lcqc_template_layout("compact")
  l$terms <- list(en = list(title_column = "Certificate of Analysis"))
  expect_match(flat(draw(issued(l), "en", dump = TRUE)), "Certificate of Analysis")
  # an unknown language is refused
  expect_identical(expect_error(draw(p, "de"), class = "lcqc_cert_render")$code, "lang_unknown")
})

test_that("long Russian and Turkish words are wrapped over lines, never cut", {
  p <- issued()
  # (a single word wider than the whole table: it must be broken over lines)
  long_ru <- paste(rep("\u0442\u0435\u0442\u0440\u0430\u0433\u0438\u0434\u0440\u043e\u043d\u0430\u0444\u0442\u0430\u043b\u0438\u043d", 12), collapse = "")
  long_tr <- paste(rep("tetrahidronaftalin\u0131n", 12), collapse = "")
  p$tests[[1]]$peaks[[2]]$name <- list(en = "Acetophenone", ru = long_ru, tr = long_tr)
  for (lg in c("ru", "tr")) {
    d <- draw(p, lg, dump = TRUE)
    word <- if (lg == "ru") long_ru else long_tr
    t <- d$text[d$block == "b5"]
    # the pieces in the table, in order, give the whole word back
    i <- which(startsWith(word, t) & nchar(t) > 3)[1]
    expect_false(is.na(i), info = lg)
    acc <- ""
    j <- i
    while (nchar(acc) < nchar(word) && j <= length(t)) { acc <- paste0(acc, t[j]); j <- j + 1L }
    expect_identical(acc, word, info = lg)
    expect_gte(j - i, 2L)
    # in the chromatogram, a name too long for the figure is replaced by the peak's number
    expect_true("2" %in% d$text[d$block == "b4"])
  }
  # a long label in a half-width block wraps within the block
  l <- lcqc_template_layout("compact")
  r <- draw(issued(l), "ru")
  on.exit(unlink(r$file))
  b <- r$boxes[r$boxes$id %in% c("b2", "b3"), ]
  expect_true(all(b$x_mm + b$w_mm <= 210 - 12 + 1e-6))
})

test_that("the firm rule: never a pass word beside a value outside its printed limit (judged as printed)", {
  p <- issued()
  s <- p$tests[[1]]$specs[[3]]   # Tf of naphthalene, 0.90-1.30, 2 decimals
  setv <- function(p, v, pass = TRUE, upper_incl = TRUE) {
    s <- p$tests[[1]]$specs[[3]]
    s$value <- v
    s$printed <- lcqc:::.lcqc_spec_printed(v, 2)
    s$pass <- pass
    s$upper_incl <- upper_incl
    p$tests[[1]]$specs[[3]] <- s
    p
  }
  # 1.304 prints 1.30: inside the inclusive limit
  expect_silent(d <- draw(setv(p, 1.304), "en", dump = TRUE))
  # 1.305 prints 1.31 (half up): outside, refused whatever the stored pass says
  e <- expect_error(draw(setv(p, 1.305), "en"), class = "lcqc_cert_render")
  expect_identical(e$code, "conform_mismatch")
  # 1.30 against an exclusive limit (< 1.30): refused
  expect_identical(expect_error(draw(setv(p, 1.30, upper_incl = FALSE), "en"), class = "lcqc_cert_render")$code, "conform_mismatch")
  # a printed value that is not the value rounded: refused
  q <- p
  q$tests[[1]]$specs[[3]]$printed <- "1.20"
  expect_identical(expect_error(draw(q, "ru"), class = "lcqc_cert_render")$code, "conform_mismatch")
  # lcqc_certificate_pdf refuses too and writes nothing
  f <- tempfile(fileext = ".pdf")
  expect_error(lcqc_certificate_pdf(setv(p, 1.305), f, "en"), class = "lcqc_cert_render")
  expect_false(file.exists(f))
  # a preview shows the row as not conforming, never as conforming
  ctx <- lcqc:::.cert_ctx(setv(p, 1.305), "en", preview = TRUE)
  rows <- lcqc:::.cert_spec_rows(ctx)
  expect_identical(rows[[3]]$state, "fail")
  expect_identical(rows[[3]]$conforms, "Does not conform")
  # every row of a drawn certificate: a pass word only where the printed value is inside the printed limit
  for (lg in c("en", "ru", "tr")) {
    ctx <- lcqc:::.cert_ctx(issued(), lg)
    for (r in seq_along(rows <- lcqc:::.cert_spec_rows(ctx))) {
      sp <- ctx$test$specs[[r]]
      if (rows[[r]]$state == "pass") expect_true(lcqc:::.cert_inside_printed(sp))
      if (rows[[r]]$state == "fail") expect_false(grepl("^(Conforms|\u0421\u043e\u043e\u0442\u0432\u0435\u0442\u0441\u0442\u0432\u0443\u0435\u0442|Uygun)$", rows[[r]]$conforms))
    }
  }
  # a failing test: the row and the result in dark red, "Does not conform"
  d <- draw(issued(verdict = "fail"), "en", dump = TRUE)
  expect_match(flat(d), "The column does not conform to the specification.", fixed = TRUE)
  expect_true("Does not conform" %in% d$text)
  # information rows say so
  expect_true("For information" %in% draw(p, "en", dump = TRUE)$text)
})

test_that("nothing of the peak editor is printed; the chromatogram is drawn from the signal alone", {
  p <- issued()
  ch <- lcqc:::.cert_sample_chrom(p)
  attr(ch, "Peak_Edits") <- data.frame(op = "move", peak = 2)
  ch$edit <- "moved"
  d <- draw(p, "en", chrom = ch, dump = TRUE)
  expect_false(any(grepl("edit|moved|\\*$|\u270e", d$text, ignore.case = TRUE)))
  chr <- d$text[d$block == "b4"]
  expect_true(all(c("Uracil", "Acetophenone", "Toluene", "Naphthalene", "Time (min)", "Signal") %in% chr))
  # label by number: the peak numbers of the table, without marks
  l <- lcqc_template_layout("compact")
  l$blocks[[4]]$label_peaks <- "number"
  d2 <- draw(issued(l), "en", dump = TRUE)
  expect_true(all(as.character(1:4) %in% d2$text[d2$block == "b4"]))
  # no chromatogram: a note instead
  p$sample <- NULL
  expect_true("Chromatogram not available" %in% draw(p, "en", dump = TRUE)$text)
  # the drawing functions take no edit log
  expect_false(any(grepl("edit", names(formals(lcqc_certificate_pdf)))))
})

test_that("no company names, logos or branding: placeholders only in the layouts LCQC ships", {
  ph <- lcqc:::.lcqc_cert_placeholder_company()
  files <- list.files(system.file("templates", package = "lcqc"), pattern = "[.]lcqctemplate$", full.names = TRUE)
  if (!length(files)) files <- list.files(testthat::test_path("..", "..", "inst", "templates"), pattern = "[.]lcqctemplate$", full.names = TRUE)
  expect_length(files, 3L)
  corp <- "\\b(Ltd|GmbH|Inc|LLC|Corp|S\\.A\\.|A\\.\u015e|\u041e\u041e\u041e|AG|BV|Co\\.)\\b"
  for (f in files) {
    x <- lcqc_template_read(f)
    expect_null(x$logo)
    expect_identical(x$layout$company$name, ph$name)
    expect_identical(x$layout$company$address, ph$address)
    expect_identical(x$layout$company$web, "www.example.com")
    expect_true("placeholder" %in% x$problems$code)
    for (lg in x$layout$languages$allowed) {
      d <- draw(lcqc_cert_sample_payload(x$layout), lg, dump = TRUE, preview = TRUE)
      expect_false(any(grepl(corp, d$text, perl = TRUE)), info = paste(basename(f), lg))
      hdr <- d$text[d$block == d$block[d$block != "watermark" & d$block != "footer"][1]]
      expect_true(any(hdr %in% unlist(ph$name)), info = paste(basename(f), lg))
    }
  }
  # the sample payload names no company: its texts are placeholders and made-up data
  s <- jsonlite::toJSON(lcqc_cert_sample_payload()[c("column", "tests", "release")], auto_unbox = TRUE)
  expect_false(grepl(corp, s, perl = TRUE))
})

test_that("the QR code: present, the lookup URL, its modules as encoded; none without a URL", {
  skip_if_not_installed("pdftools")
  p <- issued()
  r <- draw(p, "en")
  on.exit(unlink(r$file))
  expect_length(r$qr, 1L)
  q <- r$qr[[1]]
  expect_identical(q$url, "https://www.example.com/coa?pn=PN-0000-000&sn=SN-0000001&v=3FA2-91C0-7B")
  # the URL as text beside the code (wrapped over lines where it is long)
  expect_true(grepl(q$url, paste(r$dump$text[r$dump$block == q$block], collapse = ""), fixed = TRUE))
  # the drawn modules (rendered at 600 dpi and sampled at each module's centre) are those of the URL's QR code
  m <- lcqc:::.lcqc_qr(q$url, level = "M")
  bm <- pdftools::pdf_render_page(r$file, page = q$page, dpi = 600, numeric = TRUE)
  g <- if (length(dim(bm)) == 3L) bm[, , 1] else bm
  n <- nrow(m)
  ms <- q$size_in / n
  ph_in <- dim(g)[1] / 600
  cx <- q$x_in + (seq_len(n) - 0.5) * ms
  cy <- ph_in - (q$top_in - (seq_len(n) - 0.5) * ms)
  dark <- outer(seq_len(n), seq_len(n), Vectorize(function(i, j) g[round(cy[i] * 600), round(cx[j] * 600)] < 0.5))
  m0 <- m
  attributes(m0) <- list(dim = dim(m))
  expect_identical(dark, m0)
  # no URL: no QR code on a certificate, a placeholder in a preview
  p2 <- issued(url = NULL)
  r2 <- draw(p2, "en")
  on.exit(unlink(r2$file), add = TRUE)
  expect_length(r2$qr, 0L)
  expect_false("b10" %in% r2$boxes$id)
  d3 <- draw(p2, "en", preview = TRUE, dump = TRUE)
  expect_true("QR" %in% d3$text)
})

test_that("the PDF: fonts embedded, text extracted in English, Russian and Turkish, the number on every page", {
  skip_if_not_installed("pdftools")
  p <- issued()
  pk <- p$tests[[1]]$peaks
  p$tests[[1]]$peaks <- c(pk, lapply(5:45, function(i) { x <- pk[[4]]; x$seq <- i; x$name <- list(en = paste("Peak", i), ru = paste("\u041f\u0438\u043a", i), tr = paste("Pik", i)); x }))
  want <- list(en = c("Column Test Certificate", "Conforms", "Serial number"),
               ru = c("\u041f\u0430\u0441\u043f\u043e\u0440\u0442", "\u0421\u043e\u043e\u0442\u0432\u0435\u0442\u0441\u0442\u0432\u0443\u0435\u0442",
                      "\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440", "\u041d\u0430\u0444\u0442\u0430\u043b\u0438\u043d"),
               tr = c("Kolon Test Sertifikas\u0131", "Uygun", "Seri numaras\u0131", "Naftalin"))
  for (lg in names(want)) {
    f <- tempfile(fileext = ".pdf")
    res <- lcqc_certificate_pdf(p, f, lang = lg)
    on.exit(unlink(f), add = TRUE)
    expect_identical(as.character(res), f)
    tx <- pdftools::pdf_text(f)
    expect_identical(length(tx), attr(res, "pages"))
    expect_gte(length(tx), 2L)
    for (w in want[[lg]]) expect_true(grepl(w, paste(tx, collapse = "\n"), fixed = TRUE), info = paste(lg, w))
    for (k in seq_along(tx)) expect_true(grepl("CC-2027-00012", tx[k], fixed = TRUE), info = paste(lg, k))
    expect_true(grepl("3FA2-91C0-7B", tx[1], fixed = TRUE))
    fo <- pdftools::pdf_fonts(f)
    expect_true(nrow(fo) > 0 && all(fo$embedded), info = lg)
    if (lg != "en") expect_true(grepl("1,08", tx[length(tx)], fixed = TRUE) || grepl("1,08", paste(tx, collapse = ""), fixed = TRUE))
  }
  # a path with '%' (drawn to a temporary file and copied)
  d <- withr::local_tempdir(pattern = "100% certs")
  f2 <- file.path(d, "c.pdf")
  lcqc_certificate_pdf(issued(), f2, "en")
  expect_true(file.exists(f2))
})

test_that("preview: a PNG of one page with the watermark, no number, and the boxes of the blocks", {
  l <- lcqc_template_layout("detailed")
  png <- lcqc_cert_preview(l, lang = "en", page = 1L, dpi = 50)
  on.exit(unlink(png))
  expect_true(file.exists(png))
  expect_gte(attr(png, "pages"), 2L)
  info <- magick::image_info(magick::image_read(png))
  expect_true(all(abs(c(info$width, info$height) - c(210, 297) / 25.4 * 50) <= 1))
  bx <- attr(png, "boxes")
  expect_true(all(c("b1", "b2", "b3") %in% bx$id))
  expect_true(all(bx$page == 1L))
  png2 <- lcqc_cert_preview(l, lang = "ru", page = 2L, dpi = 50)
  on.exit(unlink(png2), add = TRUE)
  expect_identical(attr(png2, "page"), 2L)
  ras <- lcqc_cert_preview(l, lang = "tr", as = "raster", dpi = 30)
  expect_s3_class(ras, "raster")
  # the same drawing as the PDF preview: the watermark, no number, no approver, no verification code
  p <- issued(l)
  d <- draw(p, "en", preview = TRUE, dump = TRUE)
  expect_true("PREVIEW \u2013 NOT A CERTIFICATE" %in% d$text)
  expect_false(any(grepl("CC-2027-00012|3FA2-91C0-7B|R. Roe", d$text)))
  # a preview of a template with errors is refused with the reason
  bad <- l
  bad$blocks <- bad$blocks[-1]
  expect_error(lcqc_cert_preview(bad), class = "lcqc_template_invalid")
  # a preview from a template file (its logo is used)
  lf <- tempfile(fileext = ".png")
  grDevices::png(lf, 300, 120)
  grid::grid.rect(gp = grid::gpar(fill = "navy"))
  grDevices::dev.off()
  tf <- tempfile(fileext = ".lcqctemplate")
  lcqc_template_write(lcqc_template_layout("compact"), tf, name = "t", logo = lf)
  on.exit(unlink(c(lf, tf)), add = TRUE)
  png3 <- lcqc_cert_preview(lcqc_template_read(tf), dpi = 40)
  on.exit(unlink(png3), add = TRUE)
  expect_true(file.exists(png3))
})

test_that("the text dump is reproducible from the payload; lot certificates and other page sizes wait for 1.4.1", {
  p <- issued(group = TRUE)
  j <- lcqc:::.lcqc_canonical_json(p)
  d1 <- draw(p, "en+tr", dump = TRUE)
  d2 <- draw(jsonlite::fromJSON(j, simplifyVector = FALSE), "en+tr", dump = TRUE)
  expect_identical(d1, d2)
  expect_true(all(c("page", "block", "text") %in% names(d1)))
  # the group: means, the caption and the repeatability block
  t <- flat(d1)
  expect_match(t, "Injection 1 of 3; the values are means of 3 injections", fixed = TRUE)
  expect_match(t, "Repeatability of 3 injections", fixed = TRUE)
  expect_match(t, "LCQC .* G-000001")
  # lot certificates: 1.4.1
  q <- p
  q$kind <- "lot_certificate"
  expect_identical(expect_error(draw(q, "en"), class = "lcqc_cert_render")$code, "lot_certificate")
  expect_error(lcqc:::.cert_page_mm("Letter"), "1.4.1")
  expect_identical(lcqc:::.cert_page_mm("A4")[["w"]], 210)
})

test_that("a certificate issued through the records is drawn by the real code; another language; the deep check redraws it", {
  skip_if_no_db()
  skip_if_not_installed("pdftools")
  db <- local_test_db()
  db_registry_fixture(db)
  fm <- fake_method(db)
  lcqc_db_cert_settings(db, list(default_template = fm$template, company_tz = "Europe/Istanbul"), reason = "set up")
  rec_testmix(db, "C18-0001", method_version = fm$version, run_values = list(bp = 150))
  q <- lcqc_db_certificate_request(db, "C18-0001", langs = c("en", "ru"))
  res <- as_login(db, "TESTDOM\\qcm", function(d) lcqc_db_certificate_approve(d, q$request_id))
  expect_true(res$ok, info = res$error)
  f <- lcqc_db_certificate_file(db, q$number, lang = "ru")
  on.exit(unlink(f))
  tx <- paste(pdftools::pdf_text(f), collapse = "\n")
  expect_true(grepl(q$number, tx, fixed = TRUE))
  expect_true(grepl(res$verify_code, tx, fixed = TRUE))
  expect_true(grepl("\u041f\u0430\u0441\u043f\u043e\u0440\u0442", tx, fixed = TRUE))
  expect_true(grepl("Q. C. Manager", tx, fixed = TRUE))
  r2 <- lcqc_db_certificate_render(db, q$number, "en+ru")
  f2 <- lcqc_db_certificate_file(db, q$number, lang = "en+ru")
  on.exit(unlink(f2), add = TRUE)
  expect_true(grepl("Serial number", paste(pdftools::pdf_text(f2), collapse = ""), fixed = TRUE))
  # verification by file: the issued rendition is genuine
  v <- lcqc_db_certificate_verify(db, file = f)
  expect_identical(v$result[1], "genuine")
  expect_identical(v$lang[1], "ru")
  ck <- lcqc_db_check(db, "deep")
  bad <- ck$problems[ck$problems$check == "certificates" & ck$problems$severity == "error", , drop = FALSE]
  expect_identical(nrow(bad), 0L, info = paste(bad$object, bad$detail, collapse = "; "))
  expect_false(any(grepl("not re-drawn", ck$problems$detail)))
  # the deep check compares the archived renditions with a fresh drawing (review 1 of WP4, doubt 4)
  expect_identical(lcqc:::.lcqc_pdf_pages(f), as.integer(pdftools::pdf_info(f)$pages))
  real <- lcqc:::.cert_draw
  testthat::local_mocked_bindings(.cert_draw = function(payload, lang, ...) {
    d <- real(payload, lang, ...)
    rbind(d, data.frame(page = max(d$page) + 1L, block = "x", text = "x"))
  }, .package = "lcqc")
  ck <- lcqc_db_check(db, "deep")
  expect_true(any(ck$problems$check == "certificates" & ck$problems$severity == "error" &
                    grepl("page", ck$problems$detail)))
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Reviews of WP4 (drawing)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Peak labels as .cert_chrom_draw() makes them, for 'rt' and 'h' (heights) on a synthetic trace; placed in a plot of
# pw x ph inches.
label_case <- function(rt, h, names, pw = 6.5, ph = 1.2, width = 0.02) {
  tm <- seq(0, max(rt) + 0.6, by = 1 / 600)
  sg <- 1 + Reduce(`+`, lapply(seq_along(rt), function(i) h[i] * exp(-0.5 * ((tm - rt[i]) / width)^2)))
  xr <- range(tm)
  gp <- grid::gpar(fontsize = 6.5, fontfamily = "sans")
  lh <- 6.5 / 72 * 1.22
  tw <- function(s) lcqc:::.cert_tw(s, gp)
  labs <- lapply(seq_along(rt), function(i) {
    list(rt = rt[i], apex = 1 + h[i], txt = names[i], xi = (rt[i] - xr[1]) / diff(xr) * pw, lw = tw(names[i]),
         num = as.character(i), nw = tw(as.character(i)))
  })
  yb <- min(sg) - 0.03 * diff(range(sg))
  pl <- lcqc:::.cert_chrom_labels(labs, tm, sg, xr, pw, ph, yb, max(sg) + 0.04 * diff(range(sg)), lh)
  list(pl = pl, tm = tm, sg = sg, xr = xr, pw = pw, ph = ph, yb = yb)
}
# No two labels overlap, every one inside the frame and above the trace under it.
labels_ok <- function(x) {
  L <- x$pl$labs
  sc <- x$ph / (x$pl$ytop - x$yb)
  for (a in L) {
    expect_true(a$x1 >= -1e-9 && a$x2 <= x$pw + 1e-9, info = a$txt)
    expect_true(a$y >= 0 && a$y + a$h <= x$ph + 1e-9, info = a$txt)
    t1 <- x$xr[1] + a$x1 / x$pw * diff(x$xr)
    t2 <- x$xr[1] + a$x2 / x$pw * diff(x$xr)
    under <- x$sg[x$tm >= t1 & x$tm <= t2]
    expect_true(a$y >= (max(under) - x$yb) * sc - 1e-9, info = a$txt)
  }
  for (i in seq_along(L)) for (j in seq_along(L)) if (i < j) {
    a <- L[[i]]
    b <- L[[j]]
    overlap <- a$x1 < b$x2 && b$x1 < a$x2 && a$y < b$y + b$h && b$y < a$y + a$h
    expect_false(overlap, info = paste(a$txt, "/", b$txt))
  }
  invisible(L)
}

test_that("peak labels never overlap, stay inside the frame and above the trace (review 2 of WP4, finding 1)", {
  # ten components 0.25 min apart with different heights (the review's case: Phenol over Methylparaben)
  nm <- c("Uracil", "Phenol", "Methylparaben", "Acetophenone", "Toluene", "Ethylbenzene", "Naphthalene", "Propylbenzene",
          "Butylbenzene", "Anthracene")
  x <- label_case(rt = 1 + 0.25 * (0:9), h = c(30, 90, 20, 70, 15, 100, 40, 60, 25, 80), names = nm)
  L <- labels_ok(x)
  expect_gte(length(L), 7L)
  expect_true(all(vapply(L, function(a) a$depth, 1L) <= 3L))
  # a peak at the very end of the trace: its label stays inside the right frame
  x <- label_case(rt = c(1, 2, 2.59), h = c(50, 50, 80), names = c("Uracil", "Toluene", "Naphthalene"))
  L <- labels_ok(x)
  expect_identical(length(L), 3L)
  # 44 peaks (the long-table sample): never above the frame; crowded labels become numbers or are left out
  x <- label_case(rt = 1 + 0.12 * (0:43), h = 20 + (0:43 %% 7) * 12, names = paste("Peak", 1:44))
  L <- labels_ok(x)
  expect_lt(length(L), 44L)
  expect_true(any(grepl("^[0-9]+$", vapply(L, function(a) a$txt, ""))))
  # the trace keeps at least half of the plot height
  expect_lte(x$pl$ytop - x$yb, 2 * (max(x$sg) - x$yb) + 1e-9)
  # and the long-table certificate in Russian stays on its pages with the labels inside the figure
  p <- issued()
  pk <- p$tests[[1]]$peaks
  p$tests[[1]]$peaks <- c(pk, lapply(5:44, function(i) {
    y <- pk[[4]]; y$seq <- i; y$rt$value <- 6.3 + 0.12 * (i - 4)
    y$name <- list(en = paste("Peak", i), ru = paste("\u041f\u0438\u043a", i), tr = paste("Pik", i)); y
  }))
  d <- draw(p, "ru", dump = TRUE)
  expect_true("b4" %in% d$block)
})

test_that("the QR code keeps its modules at least 0.33 mm; a URL over 213 bytes is refused (review 2 of WP4, finding 2)", {
  # 206 bytes filled: version 10 in the compact layout's 18 mm block, grown to keep the modules at 0.33 mm
  url <- paste0("https://www.example.com/", strrep("c", 150), "?sn={serial}&v={verify}")
  p <- issued(url = url)
  expect_lte(nchar(p$lookup$url, type = "bytes"), 213L)
  r <- draw(p, "en")
  on.exit(unlink(r$file))
  q <- r$qr[[1]]
  expect_gte(q$size_in * 25.4 / q$modules, 0.33 - 1e-9)
  expect_lte(attr(lcqc:::.lcqc_qr(q$url), "version"), 10L)
  # a short URL keeps the block's size
  r2 <- draw(issued(), "en")
  on.exit(unlink(r2$file), add = TRUE)
  expect_equal(r2$qr[[1]]$size_in * 25.4, 18, tolerance = 1e-6)
  # over 213 bytes: refused on a certificate, drawn in a preview
  p3 <- issued(url = paste0("https://www.example.com/", strrep("c", 220), "?sn={serial}"))
  e <- expect_error(draw(p3, "en"), class = "lcqc_cert_render")
  expect_identical(e$code, "lookup_too_long")
  d3 <- draw(p3, "en", preview = TRUE)
  on.exit(unlink(d3$file), add = TRUE)
  expect_length(d3$qr, 1L)
  # the template check estimates the URL with its values filled in
  l <- lcqc_template_layout("compact")
  l$lookup$url <- "https://www.example.com/coa?sn={serial}&pn={part_number}&lot={lot}&n={number}&v={verify}&u={uid}&x=0123456789012345678901234567890123456789"
  expect_true("url_long" %in% lcqc_template_validate(l)$problems$code)
})

test_that("the footer's verification line keeps 7 pt: the form and template version share the first line (review 2 of WP4, finding 3)", {
  skip_if_not_installed("pdftools")
  l <- lcqc_template_layout("bilingual")
  l$page$footer$form_number <- "QA-F-012"
  p <- issued(l)
  p$template$version_no <- 3L
  r <- draw(p, "tr+en")
  on.exit(unlink(r$file))
  d <- pdftools::pdf_data(r$file)[[1]]
  # the footer: from its first line (the number) down
  num <- d[grepl("CC-2027-00012", d$text, fixed = TRUE) & d$y > 421, ]
  expect_gte(nrow(num), 1L)
  ft <- d[d$y >= min(num$y) - 1, ]
  code <- ft[grepl("3FA2-91C0-7B", ft$text, fixed = TRUE), ]
  form <- ft[grepl("QA-F-012", ft$text, fixed = TRUE), ]
  expect_gte(nrow(code), 1L)
  expect_gte(nrow(form), 1L)
  # the code is as tall as the number (both 7 pt), below it; the form number is on the number's line
  expect_true(all(abs(code$height - num$height[1]) < 0.5))
  expect_true(all(code$y > num$y[1]))
  expect_true(all(abs(form$y - num$y[1]) < 1))
})

test_that("a peak-table column with no value for any peak is left out (review 2 of WP4, finding 4)", {
  r <- draw(issued(lcqc_template_layout("detailed")), "en", dump = TRUE)
  pk <- r$text[r$block == "b5"]
  expect_false("Concentration" %in% pk)
  expect_true(any(grepl("Uracil", pk, fixed = TRUE)))
  # with a concentration given, the column is printed
  p <- issued(lcqc_template_layout("detailed"))
  p$tests[[1]]$peaks[[2]]$conc <- "0.1 mg/mL"
  pk2 <- draw(p, "en", dump = TRUE)
  expect_true("Concentration" %in% pk2$text[pk2$block == "b5"])
})

test_that("a note kept with its table takes the table's last two rows to the next page, not the whole table (review 2 of WP4, finding 5)", {
  drawn <- function(x, top, w) invisible()
  tab <- list(kind = "table", id = "t", n = 4L, head_h = 0.4, cont_head_h = 0.3, row_h = rep(0.2, 4),
              draw_rows = function(i, j, x, top, w, first = TRUE) invisible(), h = 0.4 + 0.8)
  filler <- list(kind = "atomic", id = "f", h = 8.6, draw = drawn)
  note <- list(kind = "atomic", id = "n", h = 0.5, keep_prev = TRUE, draw = drawn)
  pages <- lcqc:::.cert_paginate(list(filler, tab, note), avail = 10)
  expect_identical(length(pages), 2L)
  p1 <- pages[[1]]
  expect_identical(c(p1[[length(p1)]]$tab$i, p1[[length(p1)]]$tab$j), c(1L, 2L))
  expect_identical(c(pages[[2]][[1]]$tab$i, pages[[2]][[1]]$tab$j), c(3L, 4L))
  expect_false(pages[[2]][[1]]$tab$first)
  expect_identical(pages[[2]][[2]]$boxes[[1]]$id, "n")
  # the detailed group certificate: the peak table no longer leaves the foot of page 1 empty
  r <- draw(issued(lcqc_template_layout("detailed"), group = TRUE), "en")
  on.exit(unlink(r$file))
  b1 <- r$boxes[r$boxes$page == 1, ]
  expect_true("b5" %in% b1$id)
})

test_that("the sample payload is consistent: named neighbours, the specification's decimals in the peak table (review 2 of WP4, finding 6)", {
  p <- lcqc_cert_sample_payload()
  t <- p$tests[[1]]
  tol <- t$peaks[[3]]
  expect_true(tol$Rs_adjacent_named)
  rs <- Filter(function(s) s$metric == "Rs_USP", t$specs)[[1]]
  expect_identical(tol$Rs$printed, rs$printed)
  expect_identical(tol$Rs$printed, "14.0")
  d <- draw(issued(), "en", dump = TRUE)
  expect_false(any(grepl("\u2020", d$text)))
})

test_that("without cairo graphics a certificate is refused, never drawn with fonts that lose letters", {
  testthat::local_mocked_bindings(.cert_cairo_ok = function() FALSE, .package = "lcqc")
  e <- expect_error(lcqc_certificate_pdf(issued(), tempfile(fileext = ".pdf"), "ru"), class = "lcqc_cert_render")
  expect_identical(e$code, "render_failed")
})
