# The column performance report (lcqc_render, default engine: drawn directly in R):
# - renders with few and with many peaks (the results table continues on the following pages);
# - renders when peaks have no plate number or no symmetry result (missing values);
# - adds the TPA plots when they exist and warns (without failing) when they do not; a page that continues them starts
#   with the heading (continued) and the legend, and their subtitles stay inside the page;
# - writes nothing into the package folder and leaves no half-written file behind;
# - prints empty text fields and unnamed peaks cleanly, and fits Russian labels on the page;
# - in the app, Visual Select always rewrites the names/concentrations and names may contain commas;
# - shows the observed values and their specification in one table, the limits in their own colour: side by side with
#   the values ('Value'/'Limit' columns under each metric) when all columns fit at the font size, else each limit under
#   its value with a tag ('limit') under the peak name; a value outside it in dark red and bold, no specification table,
#   no pass/fail column and no notes under the table;
# - prints numbers in the number format of the report language (results, limits, column metrics, method block);
# - holds at most seven metrics (the app unticks an eighth with a message; lcqc_render gives a classed error);
# - can report the retention factor k and the resolution Rs to the previous peak;
# - in the app, USP alone is ticked by default; a specification may contain a thousands separator, and a loaded
#   specification is kept;
# - reads limits and concentrations in the number format of the report language (Turkish thousands dot, Russian and
#   Turkish decimal comma), splits limits per peak as meant (empty slots kept) and enables Rs only with the
#   half-height resolution.
# Bundled data only.

rep_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

#Number of pages of a PDF file; needs 'pdftools' (NA without it, and the page checks are then left out)
rep_has_pdftools <- function() requireNamespace("pdftools", quietly = TRUE)
rep_pages <- function(f) if (rep_has_pdftools()) pdftools::pdf_info(f)$pages else NA_integer_

#Text of a PDF file (one string per page); needs 'pdftools'
rep_text <- function(f) pdftools::pdf_text(f)
#The same with every run of spaces (also no-break and narrow no-break spaces) as one space
rep_flat <- function(f) gsub("[[:space:]\u00a0\u202f]+", " ", paste(rep_text(f), collapse = " "))

rep_tpars <- c(sn = "SN-0001", pn = "PN-0001", desc = "Test column\n(250x4.6 mm)", bn = "B-0001", dnum = "DOC-0001", oper = "A. Tester",
               mp = "70:30 MeOH:Water", sp = "80:20 IPA:Water", bp = "126 bar", flow = "1.0 mL/min", temp = "30 C", inj = "20 uL",
               unitc = "ppm", tform = "default")

#Fresh results of the whole workflow for a bundled chromatogram (made once per test run)
rep_inputs <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      d <- lcqc::simlc1
      det <- rep_q(chrom_detect(d, vars = colnames(d)[1:2]))
      pe <- det$results$Peak_Extents; tb <- table(pe$group)
      resolved <- pe$peak[pe$group %in% names(tb)[tb == 1]]
      ints <- rep_q(chrom_skim(det))
      cache <<- list(
        resolved = resolved, plot = ints$plot, det = det,
        tpl = rep_q(chrom_tplate(det, method = c("USP", "TAN", "EP", "AH", "S5", "EMG"), pa = ints$integ_res$pa, len = 250, dp = 5, t0 = 1, t0_mode = "manual")),
        asym = rep_q(chrom_asym(det, method = c("As", "Tf", "tpa"), which_peaks = resolved)),
        asym_notpa = rep_q(chrom_asym(det, method = c("As", "Tf"), which_peaks = resolved)),
        perf = rep_q(chrom_addmets(t0 = 1, len = 250, flow = 1, id = 4.6, deltap = 126, visc = 0.9, dp = 5)))
    }
    cache
  }
})

rep_render <- function(..., expath = NULL) {
  if (is.null(expath)) { expath <- tempfile("rep_"); dir.create(expath) }
  rep_q(lcqc_render(..., tpars = rep_tpars, expath = expath))
}

#Words of a PDF page (pdftools::pdf_data) that overlap another word on the same line
rep_overlaps <- function(p) {
  ov <- 0
  for (i in seq_len(nrow(p))) {
    k <- which(seq_len(nrow(p)) > i & abs(p$y - p$y[i]) < 3 & p$x < p$x[i] + p$width[i] - 1 & p$x[i] < p$x + p$width - 1)
    ov <- ov + length(k)
  }
  ov
}

#Share of the pixels of a word of a PDF page (a row of pdftools::pdf_data) that are dark red (#8B0000 and its
#anti-aliased shades), rendered at 'dpi'
rep_dark_red <- function(f, w, page = 1, dpi = 216) {
  bm <- pdftools::pdf_render_page(f, page = page, dpi = dpi, numeric = TRUE)
  s <- dpi/72
  rows <- max(1, floor(w$y*s)):min(dim(bm)[1], ceiling((w$y + w$height)*s))
  cols <- max(1, floor(w$x*s)):min(dim(bm)[2], ceiling((w$x + w$width)*s))
  r <- bm[rows, cols, 1]; g <- bm[rows, cols, 2]; b <- bm[rows, cols, 3]
  ink <- (r + g + b) < 2.4                                        #not white
  red <- r > 0.3 & r < 0.75 & g < 0.25 & b < 0.25 & r - g > 0.25
  if (!any(ink)) return(0)
  sum(red & ink)/sum(ink)
}

#The same for the muted blue of the limits (#4A6A8A and its anti-aliased shades): bluer than red and green, unlike
#black, grey and dark red
rep_lim_blue <- function(f, w, page = 1, dpi = 216) {
  bm <- pdftools::pdf_render_page(f, page = page, dpi = dpi, numeric = TRUE)
  s <- dpi/72
  rows <- max(1, floor(w$y*s)):min(dim(bm)[1], ceiling((w$y + w$height)*s))
  cols <- max(1, floor(w$x*s)):min(dim(bm)[2], ceiling((w$x + w$width)*s))
  r <- bm[rows, cols, 1]; g <- bm[rows, cols, 2]; b <- bm[rows, cols, 3]
  ink <- (r + g + b) < 2.4
  blue <- b - r > 0.12 & b - g > 0.05
  if (!any(ink)) return(0)
  sum(blue & ink)/sum(ink)
}

rep_all7 <- c("USP", "EP", "AH", "S5", "EMG", "As", "Tf")
rep_spec7 <- list(USP = ">10000", EP = ">10000", AH = ">10000", S5 = ">10000", EMG = ">10000", As = "0.8-1.2", Tf = "0.8-1.2")
rep_spec_app7 <- c(rep_spec7, list(TAN = ">10000"))
rep_app7 <- c("USP", "TAN", "AH", "S5", "EMG", "As", "Tf")   #the metrics of the app's Report tab (EP is the same equation as USP since LCQC 1.2.0)
rep_long <- c("1,2-Dichlorobenzene-d4 (internal standard)", "2,4,6-Trichlorophenol methyl ether", "Benzo[a]pyrene-d12 surrogate standard",
              "Dibenz[a,h]anthracene", "4-Hydroxy-3-methoxybenzaldehyde", "Ethyl 4-hydroxybenzoate", "N,N-Dimethylformamide")

test_that("the report renders with a few named peaks, TPA plots and column metrics, and writes only the report", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs()
  skip_if(length(I$resolved) < 2 || !length(I$asym$plots), "the example gave no resolved peaks or TPA plots")
  pk <- utils::head(I$resolved, 4); nm <- c("Naphthalene", "Anthracene", "Caffeine", "Benzene")[seq_along(pk)]
  img <- system.file("qmd_temp", "img", package = "lcqc"); before <- list.files(img)
  d <- tempfile("rep_"); dir.create(d)
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, ext = I$perf, which_pks = pk, pnms = nm, pconcs = seq_along(pk) * 100,
                  mets = c("EP", "AH", "Tf", "As"), add_tpa = TRUE, spec = list(EP = ">4000", Tf = "0.8-1.2"), expath = d)
  expect_true(file.exists(f)); expect_gt(file.info(f)$size, 5000)
  expect_identical(list.files(d), basename(f))                 #nothing else in the export folder
  expect_identical(list.files(img), before)                    #nothing written into the package folder
  skip_if_not_installed("pdftools")
  expect_equal(rep_pages(f), 2)                                #results page + one TPA page
  tx <- rep_text(f)
  expect_match(tx[1], "Product Information", fixed = TRUE); expect_match(tx[1], "Analytical Method", fixed = TRUE)
  expect_match(tx[1], "Observed Values", fixed = TRUE)
  #(the column metrics follow the table, here on the second page, before the TPA plots on the same page)
  expect_match(paste(tx, collapse = " "), "Column-Specific Metrics[^\f]*Total Peak Analysis")
  expect_match(tx[1], "SN-0001", fixed = TRUE)
  for (n in nm) expect_match(tx[1], paste0(pk[match(n, nm)], ": ", n), fixed = TRUE)   #'4: Naphthalene', not '4 : Naphthalene'
  #the limits in the table (no specification table): '> 4,000' and '0.8-1.2' with an en dash
  expect_match(tx[1], "> 4,000", fixed = TRUE); expect_match(tx[1], "0.8\u20131.2", fixed = TRUE)
  expect_false(grepl("Specification", tx[1], fixed = TRUE))
  expect_match(tx[1], "Page 1 of 2", fixed = TRUE)
  expect_match(tx[2], "Total Peak Analysis (TPA)", fixed = TRUE); expect_match(tx[2], "Gaussian Model", fixed = TRUE)
  #the header and footer are in the font of the body (Arial), not a serif font
  fn <- pdftools::pdf_fonts(f)$name
  expect_false(any(grepl("Times|Serif", fn, ignore.case = TRUE)))
})

test_that("the default report (all peaks, some without a plate number or symmetry result) renders", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs()
  expect_true(anyNA(I$tpl$results$N_EP) || nrow(I$asym$results) < nrow(I$tpl$results))   #the case that used to fail
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, mets = c("EP", "AH", "Tf", "As"))
  expect_true(file.exists(f)); if (rep_has_pdftools()) expect_equal(rep_pages(f), 1)
  #peak names without their numbers, and no specification at all
  f2 <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = utils::head(I$resolved, 2), pnms = c("A", "B"), add_pnums = FALSE,
                   add_tpa = TRUE)
  expect_true(file.exists(f2))
})

test_that("missing TPA plots give a classed warning and the report is still made", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs()
  d <- tempfile("rep_"); dir.create(d)
  w <- NULL
  f <- withCallingHandlers(
    suppressMessages({ invisible(utils::capture.output(
      out <- lcqc_render(tpl = I$tpl, cplot = I$plot, sym = I$asym_notpa, which_pks = I$resolved, add_tpa = TRUE, tpars = rep_tpars, expath = d))); out }),
    lcqc_report_no_tpa = function(c) { w <<- c; invokeRestart("muffleWarning") })
  expect_s3_class(w, "lcqc_report_no_tpa")
  expect_true(file.exists(f)); if (rep_has_pdftools()) expect_equal(rep_pages(f), 1)
})

test_that("a report with many peaks continues on further pages and keeps its layout", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs()
  n <- 130
  tpl <- I$tpl; r <- tpl$results; r <- r[rep(seq_len(nrow(r)), length.out = n), ]; r$peak <- seq_len(n); rownames(r) <- NULL; tpl$results <- r
  nm <- paste("Compound with a rather long name", seq_len(n))
  f <- rep_render(tpl = tpl, cplot = I$plot, pnms = nm, pconcs = rep(10, n), add_pnums = FALSE, mets = c("EP", "AH", "S5", "EMG"),
                  spec = list(EP = ">4000", AH = ">4000", S5 = ">4000", EMG = ">4000"))
  expect_true(file.exists(f))
  skip_if_not_installed("pdftools")
  np <- rep_pages(f)
  expect_gt(np, 3)
  tx <- rep_text(f)
  expect_match(tx[1], "Test Mix:", fixed = TRUE)
  expect_match(paste(tx, collapse = " "), "Observed Values (continued)", fixed = TRUE)
  expect_match(tx[np], sprintf("Page %d of %d", np, np), fixed = TRUE)
  #every peak is in the results table
  all_tx <- paste(tx, collapse = " ")
  expect_true(all(vapply(c(1, 57, n), function(k) grepl(paste("Compound with a rather long name", k), gsub("[[:space:]]+", " ", all_tx), fixed = TRUE), logical(1))))
})

test_that("the report language follows the template label, and wrong input gives clear errors", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs()
  ru <- lcqc:::.rpt_labels("ru"); expect_equal(utf8ToInt(substr(ru[["obs"]], 1, 1)), 0x420)   #Cyrillic text (first letter U+0420)
  expect_identical(lcqc:::.rpt_labels("xx"), lcqc:::.rpt_labels("en"))
  expect_setequal(names(lcqc:::.rpt_labels("tr")), names(lcqc:::.rpt_labels("en")))
  expect_setequal(names(lcqc:::.rpt_labels("ru")), names(lcqc:::.rpt_labels("en")))
  #the Russian wording of a column test certificate: a test report, the article number, the pressure, the column
  #characteristics; units in Cyrillic
  expect_identical(ru[["title1"]], "\u041f\u0440\u043e\u0442\u043e\u043a\u043e\u043b \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u044f")
  expect_identical(ru[["pn"]], "\u0410\u0440\u0442\u0438\u043a\u0443\u043b:"); expect_identical(ru[["bp"]], "\u0414\u0430\u0432\u043b\u0435\u043d\u0438\u0435:")
  expect_identical(ru[["colmets"]], "\u0425\u0430\u0440\u0430\u043a\u0442\u0435\u0440\u0438\u0441\u0442\u0438\u043a\u0438 \u043a\u043e\u043b\u043e\u043d\u043a\u0438")
  expect_identical(unname(ru[c("vv", "u_mm", "u_s")]), c("\u043e\u0431./\u043e\u0431.", "\u043c\u043c", "\u0441"))
  expect_identical(lcqc:::.rpt_labels("tr")[["vv"]], "h/h")
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, addpars = list(replabel = "HPLC_QC_REPORT_1_tr", nametag = "Peak"))
  expect_true(file.exists(f))
  if (requireNamespace("pdftools", quietly = TRUE)) expect_match(rep_text(f)[1], "Performans Raporu", fixed = TRUE)
  d <- tempfile("rep_"); dir.create(d)
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = 999, expath = d), "within the data range")
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = I$resolved, pnms = "only one", expath = d), "number of peak names")
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, expath = d, rs = 1), "output of 'chrom_res'")
  expect_error(rep_render(tpl = I$tpl, cplot = 1, expath = d), "ggplot2")
  expect_error(rep_q(lcqc_render(tpl = I$tpl, cplot = I$plot, tpars = rep_tpars, expath = file.path(d, "no_such_folder"))), "does not exist")
  expect_length(list.files(d), 0)                              #no half-written report is left behind
})

test_that("empty text fields, unnamed peaks and missing concentrations print cleanly, also in a folder with '%'", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs(); skip_if(length(I$resolved) < 3, "too few resolved peaks")
  pk <- utils::head(I$resolved, 3)
  d <- file.path(tempfile("rep_"), "QC 100% reports"); dir.create(d, recursive = TRUE)
  f <- rep_q(lcqc_render(tpl = I$tpl, cplot = I$plot, mets = c("EP", "AH"), which_pks = pk, expath = d, add_pnums = FALSE,
                         pnms = c("1,2-Dichlorobenzene", "", NA), pconcs = c(250, NA, ""), tpars = list(unitc = "ppm")))
  expect_true(file.exists(f)); expect_identical(list.files(d), basename(f))
  skip_if_not_installed("pdftools")
  tx <- gsub("[[:space:]]+", " ", rep_text(f)[1])
  expect_match(tx, "1,2-Dichlorobenzene", fixed = TRUE); expect_match(tx, "250 ppm", fixed = TRUE)
  expect_match(tx, paste("Peak", pk[2]), fixed = TRUE); expect_match(tx, paste("Peak", pk[3]), fixed = TRUE)
  expect_false(any(vapply(c("NA ppm", "?", "Operator:", "shipped in", "Document Number", "Detection:", "Instrument:"), grepl, logical(1), x = tx, fixed = TRUE)))
  expect_match(tx, "Serial Number: \u2013", fixed = TRUE)
  #no usable metric: a classed error; a damaged logo: a classed warning and a report without it
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = character(0)), class = "lcqc_report_no_metrics")
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = "Tf"), class = "lcqc_report_no_metrics")
  bad <- tempfile(fileext = ".png"); writeBin(as.raw(1:200), bad); w <- NULL
  f2 <- withCallingHandlers(suppressMessages({ invisible(utils::capture.output(out <- lcqc_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, expath = d, clogo = bad))); out }),
                            lcqc_report_bad_logo = function(c) { w <<- c; invokeRestart("muffleWarning") })
  expect_s3_class(w, "lcqc_report_bad_logo"); expect_true(file.exists(f2))
})

test_that("the Quarto engine renders without a specification, and shows fields not given as a dash", {
  skip_on_cran(); skip_unless_full_tests()
  for (p in c("quarto", "flextable", "tibble", "knitr", "glue", "ggpubr", "fs", "magick", "pdftools")) skip_if_not_installed(p)
  skip_if(is.null(tryCatch(quarto::quarto_path(), error = function(e) NULL)), "Quarto is not installed")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  d <- tempfile("rep_"); dir.create(d)
  f <- rep_q(lcqc_render(tpl = I$tpl, cplot = I$plot, mets = c("EP", "AH"), which_pks = utils::head(I$resolved, 2), expath = d,
                         engine = "quarto", spec = list(), tpars = list(sn = "SN-0001", oper = "", dnum = NA, tform = "default")))
  expect_true(file.exists(f))
  tx <- gsub("[[:space:]]+", " ", paste(rep_text(f), collapse = " "))
  expect_match(tx, "Serial Number: SN-0001", fixed = TRUE); expect_match(tx, "Part Number: \u2013", fixed = TRUE)
  expect_false(any(vapply(c("Specification", "Operator:", "shipped in", "Document Number", "(v/v)"), grepl, logical(1), x = tx, fixed = TRUE)))
})

test_that("the Quarto engine puts the specification of all seven metrics below the observed values, and keeps two metrics side by side", {
  skip_on_cran(); skip_unless_full_tests()
  for (p in c("quarto", "flextable", "tibble", "knitr", "glue", "ggpubr", "fs", "magick", "pdftools")) skip_if_not_installed(p)
  skip_if(is.null(tryCatch(quarto::quarto_path(), error = function(e) NULL)), "Quarto is not installed")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  pk <- utils::head(I$resolved, 4)
  spec7 <- list(USP = ">10000", EP = ">10000", AH = ">10000", S5 = ">10000", EMG = ">10000", As = "0.8-1.2", Tf = "0.8-1.2")
  qr <- function(mets, spec) {
    d <- tempfile("rep_"); dir.create(d)
    f <- rep_q(lcqc_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, mets = mets, which_pks = pk, expath = d, engine = "quarto",
                           spec = spec, tpars = list(sn = "SN-0001", tform = "default"), addpars = list(replabel = "HPLC_QC_REPORT_1_en", nametag = "Peak")))
    expect_true(file.exists(f)); expect_equal(pdftools::pdf_info(f)$pages, 1)
    pdftools::pdf_data(f)[[1]]
  }
  p <- qr(names(spec7), lapply(spec7, rep, length(pk)))
  y <- p$y[p$text == "Specification"]; expect_length(y, 1)                     #a last row, not a heading over a second table
  expect_equal(sum(abs(p$y - y) < 3 & p$text == ">10000"), 5); expect_equal(sum(abs(p$y - y) < 3 & p$text == "0.8-1.2"), 2)
  p <- qr(c("EP", "AH"), lapply(spec7[c("EP", "AH")], rep, length(pk)))
  y <- p$y[p$text == "Specification"]; expect_length(y, 1)                     #the heading of the table next to the observed values
  expect_equal(sum(abs(p$y - y) < 3 & p$text == ">10000"), 0)
})

test_that("Russian labels fit the page: TPA subtitles stay inside it and the column-metric headings do not overlap", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(!length(I$asym$plots), "no TPA plots")
  tail_ru <- "\u0425\u0432\u043e\u0441\u0442\u043e\u0432\u0430\u043d\u0438\u0435"
  ap <- list(replabel = "HPLC_QC_REPORT_1_ru", nametag = "Peak",
             tpa_labs = c(resid = "\u0421\u0443\u043c\u043c\u0430 \u0430\u0431\u0441\u043e\u043b\u044e\u0442\u043d\u044b\u0445 \u043e\u0441\u0442\u0430\u0442\u043a\u043e\u0432",
                          front = "\u0424\u0440\u043e\u043d\u0442\u0438\u0440\u043e\u0432\u0430\u043d\u0438\u0435", tail = tail_ru,
                          gauss = "G", abs_resid = "R", peak = "P", x = "t", y = "S"),
             extmets_labels = list(`Linear Velocity` = "\u041b\u0438\u043d\u0435\u0439\u043d\u0430\u044f \u0441\u043a\u043e\u0440\u043e\u0441\u0442\u044c",
                                   `Packing Porosity` = "\u041f\u043e\u0440\u0438\u0441\u0442\u043e\u0441\u0442\u044c \u043d\u0430\u0441\u0430\u0434\u043a\u0438",
                                   `Flow Resistance` = "\u0421\u043e\u043f\u0440\u043e\u0442\u0438\u0432\u043b\u0435\u043d\u0438\u0435 \u043f\u043e\u0442\u043e\u043a\u0443",
                                   Permeability = "\u041f\u0440\u043e\u043d\u0438\u0446\u0430\u0435\u043c\u043e\u0441\u0442\u044c"))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, ext = I$perf, which_pks = I$resolved, mets = c("EP", "AH"), add_tpa = TRUE, addpars = ap)
  pd <- pdftools::pdf_data(f); pw <- pdftools::pdf_pagesize(f)$width[1]
  for (p in pd) expect_true(all(p$x + p$width <= pw - 33))          #nothing runs past the right margin (12 mm = 34 pt)
  #every TPA subtitle ends with its tailing value, a percentage written '86 %' (decimal comma, a space before %)
  tx <- gsub("[[:space:]\u00a0\u202f]+", " ", paste(rep_text(f)[-1], collapse = " "))
  n_all <- lengths(regmatches(tx, gregexpr(tail_ru, tx, fixed = TRUE)))
  expect_gt(n_all, 0); expect_equal(lengths(regmatches(tx, gregexpr(paste0(tail_ru, ": [0-9]+ %"), tx))), n_all)
  expect_false(grepl("[0-9]\\.[0-9]", gsub("LCQC [0-9.]+|[0-9]+-[0-9]+-[0-9]+", "", tx)))   #no decimal point in the TPA pages
  #no two words on the same line of the first page overlap
  expect_equal(rep_overlaps(pd[[1]]), 0)
})

test_that("TPA subtitles are laid out alike in every plot, and a page that continues the plots starts with the heading and the legend", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(length(I$asym$plots) < 2, "too few TPA plots")
  #the subtitle layout: one line when every subtitle fits, else the residual sum on its own line in every plot
  grDevices::pdf(NULL); dv <- grDevices::dev.cur(); on.exit(grDevices::dev.off(dv), add = TRUE)
  g <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_line()
  short <- list(c("A: 1.00", "B: 2%", "C: 3%"), c("A: 1.10", "B: 4%", "C: 5%"))
  long <- list(c("Absolute Residual Sum: 10.08", "Fronting: 43%", "Tailing: 57%"), c("A: 1", "B: 2%", "C: 3%"))
  out <- lcqc:::.rpt_tpa_subtitles(list(g, g), short, 3.5)
  expect_identical(vapply(out, function(p) p$labels$subtitle, ""), c("A: 1.00; B: 2%; C: 3%", "A: 1.10; B: 4%; C: 5%"))
  out <- lcqc:::.rpt_tpa_subtitles(list(g, g), long, 2.6)
  expect_identical(lengths(strsplit(vapply(out, function(p) p$labels$subtitle, ""), "\n")), c(2L, 2L))   #the same number of lines
  expect_identical(out[[2]]$labels$subtitle, "A: 1;\nB: 2%; C: 3%")
  #many TPA plots: every page after the first TPA page starts with the heading '(continued)' and the legend
  n <- 12
  tpl <- I$tpl; r <- tpl$results; r <- r[rep(seq_len(nrow(r)), length.out = n), ]; r$peak <- seq_len(n); rownames(r) <- NULL; tpl$results <- r
  sym <- I$asym; pl <- rep(sym$plots, length.out = n); names(pl) <- paste("Peak", seq_len(n)); sym$plots <- pl
  sr <- sym$results; sr <- sr[rep(seq_len(nrow(sr)), length.out = n), ]; sr$peak <- seq_len(n); rownames(sr) <- NULL; sym$results <- sr
  f <- rep_render(tpl = tpl, cplot = I$plot, sym = sym, mets = c("USP", "Tf"), add_tpa = TRUE)
  tx <- rep_text(f); tp <- which(grepl("Total Peak Analysis (TPA)", tx, fixed = TRUE))
  expect_gt(length(tp), 1)
  for (k in tp[-1]) { expect_match(tx[k], "Total Peak Analysis (TPA) (continued)", fixed = TRUE); expect_match(tx[k], "Gaussian Model", fixed = TRUE) }
  pw <- pdftools::pdf_pagesize(f)$width[1]
  for (p in pdftools::pdf_data(f)) expect_true(all(p$x + p$width <= pw - 33))
})

test_that("limits are read and printed in the number format of the language, and values are compared as the pharmacopoeias do", {
  sp <- lcqc:::.rpt_spec
  expect_identical(sp(">3000", "en")$text, "> 3,000"); expect_identical(sp(">3000", "ru")$text, "> 3\u202f000")
  expect_identical(sp(">3000", "tr")$text, "> 3.000"); expect_identical(sp(">10,000", "tr", int = TRUE)$text, "> 10.000")
  expect_identical(sp(">=10,000", "en")$text, "\u2265 10,000"); expect_identical(sp("NMT 1.5", "tr")$text, "\u2264 1,5")
  expect_identical(sp("\u22641.20", "en")$text, "\u2264 1.20"); expect_identical(sp("\u2264 1.20", "en")$type, "le")
  expect_identical(sp("0.80-1.50", "ru")$text, "0,80\u20131,50"); expect_identical(sp("0.8 \u2013 1.2", "en")$text, "0.8\u20131.2")
  expect_identical(sp("2-10", "tr")$type, "range")
  expect_identical(sp("about 5", "en")$text, "about 5"); expect_identical(sp("about 5", "en")$type, "text")
  expect_identical(sp("\u2013")$text, "")                                                     #a dash: no specification
  fl <- function(x, s) lcqc:::.rpt_spec_fail(x, sp(s))
  expect_true(fl(1.25, "<= 1.20")); expect_false(fl(1.204, "<= 1.20"))                      #rounded to the decimals of the limit
  expect_false(fl(1.24, "<= 1.2")); expect_true(fl(1.25, "<= 1.2"))                         #halves away from zero
  expect_true(fl(2999.4, ">= 3000")); expect_false(fl(2999.5, ">= 3000"))
  expect_true(fl(3000, "> 3000")); expect_false(fl(0.8, "0.8-1.2")); expect_true(fl(1.3, "0.8-1.2")); expect_true(fl(0.7, "0.8-1.2"))
  expect_true(is.na(fl(NA, ">3000"))); expect_true(is.na(fl(5, "about 5")))
  #a value is judged as printed: with its printed decimals when the limit has fewer ('1.60' is below '< 2', '2.03' is
  #above '<= 2'), and a value printed equal to an inclusive limit passes
  fp <- function(x, s, d) lcqc:::.rpt_spec_fail(x, sp(s), d)
  expect_false(fp(1.6, "< 2", 2)); expect_true(fp(2.03, "<= 2", 2)); expect_false(fp(2.004, "<= 2", 2))
  expect_false(fp(4999.6, ">= 5000", 0)); expect_true(fp(4999.6, "> 5000", 0)); expect_false(fp(1.2049, "<= 1.205", 2))
  #'0,800' (a lone 0 before the comma) is a decimal, not 800; a decimal comma is read as a decimal point
  expect_equal(lcqc:::.rpt_read_num("0,800")$value, 0.8); expect_equal(sp("<=1,5", "en")$hi, 1.5); expect_equal(sp("0,8-1,2", "ru")$lo, 0.8)
  nf <- lcqc:::.rpt_num
  expect_identical(nf(c(1234567.891, 0.5), 2, "en"), c("1,234,567.89", "0.50"))
  expect_identical(nf(1234.5, 1, "ru"), "1\u202f234,5"); expect_identical(nf(1234.5, 1, "tr"), "1.234,5")
  expect_identical(nf(2.675, 2), "2.68"); expect_identical(nf(-0.001, 2), "0.00"); expect_true(is.na(nf(NA, 1)))
})

test_that("limits are read in the number format of the report language: Turkish thousands dots, Russian/Turkish decimal commas, whole-number metrics", {
  sp <- lcqc:::.rpt_spec; rn <- lcqc:::.rpt_read_num; fl <- lcqc:::.rpt_spec_fail
  #Turkish: a dot before exactly three digits is a thousands separator ('> 10.000' is ten thousand, not 10 with 3 decimals)
  s <- sp("> 10.000", "tr"); expect_equal(s$lo, 10000); expect_identical(s$digits, 0L); expect_identical(s$text, "> 10.000")
  expect_equal(sp(">= 5.000", "tr")$lo, 5000); expect_identical(sp(">= 5.000", "tr")$text, "≥ 5.000")
  expect_true(fl(2446.809, sp("> 10.000", "tr"), 0))                                             #N = 2,447 fails '> 10 000'
  expect_equal(rn("0.125", "tr")$value, 0.125); expect_equal(rn("12.5", "tr")$value, 12.5); expect_equal(rn("1.250", "tr")$value, 1250)
  #Russian and Turkish: one comma is a decimal comma, also before exactly three digits
  s <- sp("0,950-1,050", "ru"); expect_equal(c(s$lo, s$hi), c(0.95, 1.05)); expect_identical(s$digits, 3L); expect_identical(s$text, "0,950–1,050")
  expect_true(fl(2.660, s, 3)); expect_false(fl(1.000, s, 3))
  s <- sp("<= 1,250", "ru"); expect_equal(s$hi, 1.25); expect_identical(s$text, "≤ 1,250"); expect_true(fl(1.30, s, 2)); expect_false(fl(1.25, s, 2))
  expect_equal(sp("<= 1,250", "tr")$hi, 1.25); expect_equal(rn("10,000,000", "ru")$value, 1e7); expect_equal(rn("1.234,5", "tr")$value, 1234.5)
  #English as before: a comma before three digits is a thousands separator, a dot a decimal point
  expect_equal(sp(">10,000", "en")$lo, 10000); expect_equal(rn("10.000", "en")$value, 10); expect_equal(rn("0,800", "en")$value, 0.8)
  #whole-number metrics (plate numbers): one comma or dot before three digits is a thousands separator in every language
  for (l in c("en", "ru", "tr")) for (t in c("> 10.000", "> 10,000")) expect_equal(sp(t, l, int = TRUE)$lo, 10000, info = paste(l, t))
  expect_equal(sp("<= 1,5", "ru", int = TRUE)$hi, 1.5)
  #(numbers written by R, as in the TPA subtitles, are read with a decimal point: the default)
  expect_equal(rn("12.345")$value, 12.345); expect_null(rn("1,2,3", "ru")); expect_null(rn("1.234.5", "en"))
})

test_that("limits per peak: commas between digits, empty slots and semicolons are split as meant", {
  ss <- function(x, n = 3, lang = "en", m = "USP") lcqc:::.rpt_split_spec(x, n, lang, m)
  #limits without signs, per peak and without spaces, are still one limit per peak (as before LCQC 1.3.0)
  expect_identical(ss("5000,6000", 2)$limits, c("5000", "6000")); expect_identical(ss("8000,12000", 2)$limits, c("8000", "12000"))
  expect_identical(ss("2-10,3-12", 2, m = "K")$limits, c("2-10", "3-12")); expect_identical(ss("1.5,1.8", 2, m = "As")$limits, c("1.5", "1.8"))
  #... and a wrong number of them is reported (count), not joined into one limit for every peak
  r <- ss("5000,6000", 3); expect_null(r$limits); expect_identical(r$count, 2L)
  #a comma between digits that belongs to the number does not split
  expect_identical(ss(">10,000", 2)$limits, rep(">10,000", 2)); expect_identical(ss("<=1,5", 2, m = "As")$limits, rep("<=1,5", 2))
  expect_identical(ss("0,8-1,2", 3, m = "As")$limits, rep("0,8-1,2", 3)); expect_identical(ss("<=1,250", 2, "ru", "Tf")$limits, rep("<=1,250", 2))
  expect_identical(ss("<=1,5, <=1,8", 2, m = "As")$limits, c("<=1,5", "<=1,8")); expect_identical(ss(">5000,>8000", 2)$limits, c(">5000", ">8000"))
  expect_identical(ss("<=1,5; <=1,8", 2, m = "As")$limits, c("<=1,5", "<=1,8"))
  #an empty slot is a peak without a limit (also for the void marker); one empty slot at the end is dropped
  expect_identical(ss(",>3000,>5000")$limits, c("", ">3000", ">5000")); expect_identical(ss(">2.0,,>2.0", m = "RS")$limits, c(">2.0", "", ">2.0"))
  expect_identical(ss(";>2;>2", m = "RS")$limits, c("", ">2", ">2")); expect_identical(ss(">2;>3;>4;", m = "RS")$limits, c(">2", ">3", ">4"))
  expect_identical(ss(">2, >3, >4, ", m = "RS")$limits, c(">2", ">3", ">4"))
  r <- ss(""); expect_null(r$limits); expect_identical(r$count, 0L); expect_null(ss(" ; ")$limits); expect_identical(ss(" ; ")$count, 0L)
  expect_identical(lcqc:::.rpt_spec("")$type, "none")
})

test_that("a Turkish thousands dot and a Russian decimal comma in limits and concentrations are judged and printed as typed", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  pk <- utils::head(I$resolved, 2)
  usp <- I$tpl$results$N_USP[match(pk, I$tpl$results$peak)]; tf <- I$asym$results$Tf[match(pk, I$asym$results$peak)]
  skip_if(any(!is.finite(c(usp, tf))) || max(usp) >= 9e5, "unexpected results")
  #Turkish: a limit one thousand above the larger plate number, typed with a thousands dot; every value fails it
  lim <- (floor(max(usp)/1000) + 1)*1000
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = pk, pnms = c("A", "B"), pconcs = c("1.250", "0,5"), mets = c("USP", "Tf"),
                  spec = list(USP = paste0("> ", lcqc:::.rpt_num(lim, 0, "tr"))), addpars = list(replabel = "HPLC_QC_REPORT_1_tr", nametag = "Peak"))
  p <- pdftools::pdf_data(f, font_info = TRUE)[[1]]; tx <- rep_flat(f)
  expect_match(tx, paste(">", lcqc:::.rpt_num(lim, 0, "tr")), fixed = TRUE)
  for (v in usp) {
    w <- p[p$text == lcqc:::.rpt_num(v, 0, "tr"), ]; expect_equal(nrow(w), 1); expect_gt(rep_dark_red(f, w), 0.5)
  }
  expect_false(grepl(lcqc:::.rpt_num(usp[1], 3, "tr"), tx, fixed = TRUE))                          #not printed with 3 decimals
  expect_match(tx, "A (1250 ppm)", fixed = TRUE); expect_match(tx, "B (0,5 ppm)", fixed = TRUE)
  #Russian: '<= x,xx0' with a decimal comma before three digits; the first peak fails (limit just below it), the second passes
  sp <- c(paste0("<=", sub(".", ",", formatC(tf[1] - 0.02, format = "f", digits = 3), fixed = TRUE)),
          paste0("<=", sub(".", ",", formatC(tf[2] + 0.02, format = "f", digits = 3), fixed = TRUE)))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = pk, mets = c("USP", "Tf"), spec = list(Tf = sp),
                  addpars = list(replabel = "HPLC_QC_REPORT_1_ru", nametag = "Peak"))
  p <- pdftools::pdf_data(f, font_info = TRUE)[[1]]
  w1 <- p[p$text == lcqc:::.rpt_num(tf[1], 3, "ru"), ]; w2 <- p[p$text == lcqc:::.rpt_num(tf[2], 3, "ru"), ]
  expect_equal(nrow(w1), 1); expect_equal(nrow(w2), 1)
  expect_gt(rep_dark_red(f, w1), 0.5); expect_lt(rep_dark_red(f, w2), 0.05)
  expect_match(rep_flat(f), sub("<=", "≤ ", sp[1], fixed = TRUE), fixed = TRUE)
})

test_that("a heading is kept with the legend and the first plot row after it; a note stays with the block before it", {
  G <- lcqc:::.rpt_geom(); avail <- G$top - G$bot
  blk <- function(h, ...) c(list(type = "plot", h = h, draw = function(x, top, w) invisible()), list(...))
  #a filler that leaves 1.5 in: the heading and the legend fit there, the plot row (2.5 in) does not; all three go on page 2
  pg <- lcqc:::.rpt_paginate(list(blk(avail - 1.5), blk(0.27, keep_next = TRUE), blk(0.3, keep_next = TRUE), blk(2.5)))
  expect_length(pg, 2); expect_length(pg[[1]], 1); expect_length(pg[[2]], 3)
  #the note of the database trace report (R/db_trace.R): kept with the heading before it on the next page
  nt <- lcqc:::.rpt_note("none", G$w)
  expect_true(isTRUE(nt$keep_prev))
  pg <- lcqc:::.rpt_paginate(list(blk(avail - 0.5), blk(0.25), nt))
  expect_length(pg, 2); expect_length(pg[[2]], 2)
})

test_that("seven metrics with their specifications make one readable table: each limit under its value, no specification table, in EN/RU/TR", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2 || length(I$resolved) > length(rep_long), "unexpected number of resolved peaks")
  skip_if_not_installed("pdftools")
  big <- c(en = ",", ru = " ", tr = ".")
  for (lang in c("en", "ru", "tr")) {
    f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = I$resolved, pnms = rep_long[seq_along(I$resolved)], mets = rep_all7,
                    spec = rep_spec7, addpars = list(replabel = paste0("HPLC_QC_REPORT_1_", lang), nametag = "Peak"))
    expect_equal(rep_pages(f), 1, info = lang)
    p <- pdftools::pdf_data(f, font_info = TRUE)[[1]]; pw <- pdftools::pdf_pagesize(f)$width[1]
    expect_true(all(p$x + p$width <= pw - 33), info = lang); expect_equal(rep_overlaps(p), 0, info = lang)
    expect_false(any(grepl("Specification|\u0421\u043f\u0435\u0446\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u044f|Spesifikasyon|PASS|FAIL", p$text)), info = lang)
    #one limit '> 10,000' (in the number format of the language) under each plate number of each peak, in a smaller font
    gt <- which(p$text == ">")
    expect_equal(length(gt), 5 * length(I$resolved), info = lang)
    expect_true(all(p$font_size[gt] < 9), info = lang)
    vals <- p$font_size[grepl("^[0-9]", p$text) & p$y > min(p$y[gt]) - 20 & !seq_len(nrow(p)) %in% (gt + 1)]
    expect_gte(stats::median(vals), 9.5)                                                       #the values are not shrunk (10 pt)
    if (lang != "ru") expect_true(any(p$text == paste0("10", big[[lang]], "000")), info = lang)
    #each limit is in the column of a value, on the line below it (less than two lines lower)
    below <- vapply(gt, function(i) any(abs(p$x + p$width/2 - (p$x[i] + 10)) < 25 & p$y[i] - p$y > 0 & p$y[i] - p$y < 16 & p$font_size > 9.5), logical(1))
    expect_true(all(below), info = lang)
  }
})

test_that("a value outside its specification is printed in dark red and bold, the others in black", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  pk <- utils::head(I$resolved, 2)
  tf <- I$asym$results$Tf[match(pk, I$asym$results$peak)]
  #the first peak fails its limit (just below its value), the second passes (just above)
  spec <- list(Tf = c(paste0("<= ", formatC(tf[1] - 0.02, format = "f", digits = 2)), paste0("<= ", formatC(tf[2] + 0.02, format = "f", digits = 2))))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = pk, mets = c("USP", "Tf"), spec = spec)
  p <- pdftools::pdf_data(f, font_info = TRUE)[[1]]
  w1 <- p[p$text == formatC(tf[1], format = "f", digits = 2), ]; w2 <- p[p$text == formatC(tf[2], format = "f", digits = 2), ]
  expect_equal(nrow(w1), 1); expect_equal(nrow(w2), 1)
  expect_gt(rep_dark_red(f, w1), 0.5); expect_lt(rep_dark_red(f, w2), 0.05)
  expect_match(w1$font_name, "Bold", fixed = TRUE); expect_false(grepl("Bold", w2$font_name, fixed = TRUE))
  #the limits are in the limit colour (also the limit of the failed value), not red, and there is no pass/fail column
  lim <- p[p$text == formatC(tf[1] - 0.02, format = "f", digits = 2), ]
  expect_equal(nrow(lim), 1); expect_lt(rep_dark_red(f, lim), 0.05); expect_gt(rep_lim_blue(f, lim), 0.5)
  expect_lt(rep_lim_blue(f, w2), 0.05)
  expect_false(any(grepl("^(Pass|Fail|PASS|FAIL)$", p$text)))
})

test_that("limits side by side: a metric with limits has a value and a limit column under its label, the limits in their colour (EN/RU)", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  pk <- utils::head(I$resolved, 4); n <- length(pk)
  tf <- I$asym$results$Tf[match(pk, I$asym$results$peak)]
  skip_if(any(!is.finite(tf)) || max(tf) > 9, "unexpected results")
  hd <- list(en = c("Value", "Limit"), ru = c("Результат", "Норма"))
  for (lang in c("en", "ru")) {
    #three metrics, two with limits: Tf fails its limit for the first peak (just below its value), passes the others
    sp <- c(paste0("<=", formatC(tf[1] - 0.02, format = "f", digits = 2)), rep("<=9.00", n - 1))
    f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = pk, mets = c("USP", "As", "Tf"),
                    spec = list(USP = ">1000", Tf = sp),
                    addpars = list(replabel = paste0("HPLC_QC_REPORT_1_", lang), nametag = "Peak"))
    expect_equal(rep_pages(f), 1, info = lang)
    p <- pdftools::pdf_data(f, font_info = TRUE)[[1]]; pw <- pdftools::pdf_pagesize(f)$width[1]
    expect_true(all(p$x + p$width <= pw - 33), info = lang); expect_equal(rep_overlaps(p), 0, info = lang)
    #'Value' and 'Limit' under N (USP) and Tf (none under As, which has no limits), and no tag under the names
    expect_equal(sum(p$text == hd[[lang]][1]), 2, info = lang); expect_equal(sum(p$text == hd[[lang]][2]), 2, info = lang)
    expect_false(any(p$text %in% c("limit", "норма")), info = lang)
    #each Tf limit on the line of its value, right of it, at the size of the values, in the limit colour
    le <- which(p$text == "≤"); expect_equal(length(le), n, info = lang)
    expect_true(all(p$font_size[le] > 9.5), info = lang)
    for (j in seq_len(n)) {
      i <- le[order(p$y[le])][j]
      same <- p[abs(p$y - p$y[i]) < 1.5 & p$x < p$x[i], ]
      expect_true(lcqc:::.rpt_num(tf[j], 2, lang) %in% same$text, info = paste(lang, j))
      expect_gt(rep_lim_blue(f, p[i + 1, ]), 0.5)
    }
    #the failed value: dark red and bold; the others black; its limit in the limit colour
    w1 <- p[p$text == lcqc:::.rpt_num(tf[1], 2, lang) & abs(p$y - min(p$y[le])) < 1.5, ]
    expect_equal(nrow(w1), 1, info = lang); expect_gt(rep_dark_red(f, w1), 0.5); expect_match(w1$font_name, "Bold", fixed = TRUE)
    l1 <- p[p$text == lcqc:::.rpt_num(tf[1] - 0.02, 2, lang) & abs(p$y - min(p$y[le])) < 1.5, ]
    expect_equal(nrow(l1), 1, info = lang); expect_gt(rep_lim_blue(f, l1), 0.5); expect_lt(rep_dark_red(f, l1), 0.05)
    #the 'Limit' labels are in the limit colour, the 'Value' labels black
    expect_gt(rep_lim_blue(f, p[which(p$text == hd[[lang]][2])[1], ]), 0.5)
    expect_lt(rep_lim_blue(f, p[which(p$text == hd[[lang]][1])[1], ]), 0.05)
  }
})

test_that("limits under the values: a tag in the limit colour under the names of the rows with limits, on the line of the limits (EN/RU)", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); n <- length(I$resolved)
  skip_if(n < 3 || n > length(rep_long), "unexpected number of resolved peaks")
  tag <- c(en = "limit", ru = "норма")
  #seven metrics with limits, except for the first peak (a row without limits); long names that wrap
  sp <- lapply(rep_spec7, function(x) c("-", rep(x, n - 1)))
  for (lang in c("en", "ru")) {
    f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = I$resolved, pnms = rep_long[seq_len(n)], mets = rep_all7,
                    spec = sp, addpars = list(replabel = paste0("HPLC_QC_REPORT_1_", lang), nametag = "Peak"))
    p <- pdftools::pdf_data(f, font_info = TRUE)[[1]]; pw <- pdftools::pdf_pagesize(f)$width[1]
    expect_true(all(p$x + p$width <= pw - 33), info = lang); expect_equal(rep_overlaps(p), 0, info = lang)
    expect_false(any(p$text %in% c("Value", "Limit", "Норма")), info = lang)
    #one tag per row with limits, in the smaller font and the limit colour, on the line of the limits of its row and
    #left of them (in the name column)
    tg <- which(p$text == tag[[lang]]); gt <- which(p$text == ">")
    expect_equal(length(tg), n - 1, info = lang); expect_equal(length(gt), 5 * (n - 1), info = lang)
    expect_true(all(p$font_size[tg] < 9), info = lang)
    for (i in tg) {
      same <- gt[abs(p$y[gt] - p$y[i]) < 1.5]
      expect_equal(length(same), 5, info = lang); expect_true(all(p$x[same] > p$x[i] + p$width[i]), info = lang)
    }
    expect_gt(rep_lim_blue(f, p[tg[1], ]), 0.5); expect_gt(rep_lim_blue(f, p[gt[1] + 1, ]), 0.5)
  }
})

test_that("the layout switches from side by side to under the values when the columns no longer fit at the font size (EN/RU)", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  tmp <- tempfile(fileext = ".pdf"); grDevices::cairo_pdf(tmp); dv <- grDevices::dev.cur(); on.exit({ grDevices::dev.off(dv); unlink(tmp) }, add = TRUE)
  G <- lcqc:::.rpt_geom()
  #The results of the sample report (simlc4: void marker and five test peaks); the metrics are added in this order,
  #each with its limits but the last (RRT); with Arial (Windows) up to four fit side by side in each language
  ord <- c("USP", "As", "Tf", "SN", "K", "RS", "RRT")
  nm <- c("1: Uracil", "2: Acetophenone", "3: Benzene", "4: Toluene", "5: Naphthalene", "6: Biphenyl")
  vals <- list(USP = c(2447, 4273, 7009, 8241, 11663, 13448), As = c(1.53, 1.27, 1.05, 1.09, 1.45, 1.07),
               Tf = c(1.30, 1.15, 1.03, 1.05, 1.25, 1.03), SN = c(1654.2, 5578.2, 2332.6, 2625.1, 1379.9, 354.1),
               K = c(NA, 0.41, 1.02, 1.44, 5.49, 9.22), RS = c(NA, NA, 6.68, 4.09, 23.35, 12.62),
               RRT = c(NA, 0.579, 0.829, 1, 2.66, 4.189))
  dig <- c(USP = 0, As = 2, Tf = 2, SN = 1, K = 2, RS = 2, RRT = 3)
  lims <- list(USP = c("", ">3000", ">5000", ">7000", ">10000", ">12000"), As = c("", rep("0.80-1.50", 5)),
               Tf = c("", rep("<=1.20", 5)), SN = c("", rep(">100", 5)), K = c("", rep("1-20", 5)), RS = c("", "", rep(">2.0", 4)),
               RRT = rep("", 6))
  sw <- c(en = NA, ru = NA)
  for (lang in c("en", "ru")) {
    lab <- lcqc:::.rpt_labels(lang)
    res_n <- function(n, sc = 1) {
      m <- ord[seq_len(n)]
      list(names = nm,
           obs = stats::setNames(lapply(m, function(k) { v <- lcqc:::.rpt_num(vals[[k]] * (if (k %in% c("USP", "SN")) sc else 1), dig[[k]], lang); v[is.na(v)] <- "–"; v }), m),
           lim = stats::setNames(lapply(m, function(k) vapply(lims[[k]], function(s) lcqc:::.rpt_spec(s, lang, k == "USP")$text, "", USE.NAMES = FALSE)), m),
           fail = stats::setNames(lapply(m, function(k) rep(FALSE, 6)), m))
    }
    b <- lapply(1:7, function(n) lcqc:::.rpt_results_block(res_n(n), lab, lang, G$w, 10))
    lay <- vapply(b, function(x) x$layout, "")
    ns <- sum(lay == "side")
    #side by side up to a number of metrics, under the values from the next one on; never smaller than 10 pt side by side
    expect_true(ns >= 2 && ns <= 6, info = lang)
    expect_true(all(lay[seq_len(ns)] == "side") && all(lay[-seq_len(ns)] == "under"), info = lang)
    for (x in b[seq_len(ns)]) { expect_equal(x$size, 10); expect_equal(sum(x$widths), G$w, tolerance = 1e-9) }
    #side by side: two columns for each metric with limits; under: one per metric
    expect_equal(length(b[[ns]]$widths), 1 + 2 * ns, info = lang); expect_equal(length(b[[ns + 1]]$widths), 1 + ns + 1, info = lang)
    #the layout depends on the metrics and their limits, not on the size of the results of a column (a lot with five
    #times the plate numbers and S/N, or a fifth of them, keeps the layout of the same metrics)
    for (sc in c(5, 0.2)) {
      lay_sc <- vapply(1:7, function(n) lcqc:::.rpt_results_block(res_n(n, sc), lab, lang, G$w, 10)$layout, "")
      expect_identical(lay_sc, lay, info = paste(lang, sc))
    }
    sw[[lang]] <- ns
  }
  #Russian labels and number formats are the widest: never more metrics side by side than in English
  expect_lte(sw[["ru"]], sw[["en"]])
  #no limits at all: one column per metric, as before
  lab <- lcqc:::.rpt_labels("en")
  b0 <- lcqc:::.rpt_results_block(list(names = nm[1:2], obs = list(USP = c("1,000", "2,000")), lim = list(USP = c("", "")),
                                       fail = list(USP = c(FALSE, FALSE))), lab, "en", G$w, 10)
  expect_identical(b0$layout, "none"); expect_length(b0$widths, 2)
})

test_that("numbers follow the report language: results, limits, column metrics (with their decimals), method block and test mix", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  pk <- utils::head(I$resolved, 2)
  usp <- I$tpl$results$N_USP[match(pk, I$tpl$results$peak)]; as <- I$asym$results$As[match(pk, I$asym$results$peak)]
  ex <- stats::setNames(I$perf$results$value, I$perf$results$metric)
  for (lang in c("en", "ru", "tr")) {
    f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, ext = I$perf, which_pks = pk, pnms = c("A", "B"), pconcs = c(0.5, 1250),
                    mets = c("USP", "As"), spec = list(USP = ">1000", As = "0.8-1.5"),
                    exmets = c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability", "Specific Permeability"),
                    addpars = list(replabel = paste0("HPLC_QC_REPORT_1_", lang), nametag = "Peak"))
    tx <- rep_flat(f)
    num <- function(x, d) gsub("\u202f", " ", lcqc:::.rpt_num(x, d, lang))
    for (v in c(num(usp, 0), num(as, 2))) expect_match(tx, v, fixed = TRUE, info = lang)
    expect_match(tx, paste(">", num(1000, 0)), fixed = TRUE, info = lang)
    expect_match(tx, paste0(num(0.8, 1), "\u2013", num(1.5, 1)), fixed = TRUE, info = lang)
    #column metrics: linear velocity, packing porosity and permeability with 2 decimals, flow resistance a whole number,
    #specific permeability in units of 1e-8 mm2 with 2 decimals
    for (v in c(num(ex[["Linear Velocity"]], 2), num(ex[["Packing Porosity"]], 2), num(ex[["Flow Resistance"]], 0),
                num(ex[["Permeability"]], 2), num(ex[["Specific Permeability"]]/1e-8, 2))) expect_match(tx, v, fixed = TRUE, info = lang)
    expect_false(grepl(format(round(ex[["Flow Resistance"]], 3), nsmall = 3), tx, fixed = TRUE))
    #the flow rate typed '1.0 mL/min' and the concentrations
    expect_match(tx, if (lang == "en") "1.0 mL/min" else "1,0 mL/min", fixed = TRUE, info = lang)
    expect_match(tx, paste0(pk[1], ": A (", num(0.5, 1), " ppm)"), fixed = TRUE, info = lang)
    if (lang != "en") expect_false(grepl("[0-9]\\.[0-9]{2}\\b", gsub("[0-9]{1,3}(\\.[0-9]{3})+", "", tx)), info = lang)   #no decimal point
  }
  #the percent sign of the asymmetry headings: 10% (English), 10 % (Russian), %10 (Turkish)
  lab <- function(l) paste(deparse(lcqc:::.rpt_met_head("As", lcqc:::.rpt_labels(l), l)), collapse = "")
  expect_match(lab("en"), "(10%)", fixed = TRUE); expect_match(lab("tr"), "(%10)", fixed = TRUE); expect_match(lab("ru"), "10\u00a0%", fixed = TRUE)
})

test_that("at most seven metrics: the table fits the page at 10 pt with room for the names, and more give a classed error", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  expect_identical(lcqc:::.rpt_max_mets, 7L)
  #The geometry: the seven widest metric columns (in each language, with a bold six-digit value and its limit) fit the
  #text width at 10 pt and leave the name column room for '2: Acetophenone'; an eighth column would not
  tmp <- tempfile(fileext = ".pdf"); grDevices::cairo_pdf(tmp); dv <- grDevices::dev.cur(); on.exit({ grDevices::dev.off(dv); unlink(tmp) }, add = TRUE)
  G <- lcqc:::.rpt_geom(); nm <- "2: Acetophenone"
  for (lang in c("en", "ru", "tr")) {
    lab <- lcqc:::.rpt_labels(lang)
    all_m <- c("USP", "TAN", "AH", "S5", "EMG", "As", "Tf", "SN", "NM", "RRT", "K", "RS")
    heads <- lapply(all_m, lcqc:::.rpt_met_head, lab = lab, lang = lang)
    hw <- vapply(heads, lcqc:::.rpt_tw, numeric(1), gp = lcqc:::.rpt_gp(10))
    tab <- function(n) {
      k <- order(hw, decreasing = TRUE)[seq_len(n)]
      body <- matrix(c(nm, rep(lcqc:::.rpt_num(888888, 0, lang), n)), nrow = 1)
      sub <- matrix(c("", rep(lcqc:::.rpt_spec(">=100000", lang)$text, n)), nrow = 1)
      lcqc:::.rpt_fit_cols(body, c(list("Peak"), heads[k]), G$w, 10, sub = sub)
    }
    need_nm <- lcqc:::.rpt_tw(nm, lcqc:::.rpt_gp(10)) + 0.12
    t7 <- tab(7); expect_true(t7$fits, info = lang); expect_equal(t7$size, 10, info = lang)
    expect_gte(t7$widths[1], need_nm)                                                             #room for the names
    t8 <- tab(8); expect_true(!t8$fits || t8$size < 10, info = lang)                              #eight do not fit at 10 pt
  }
  #lcqc_render: more than seven metrics with results give a classed error; 'all' (without EP) is seven
  I <- rep_inputs()
  e <- tryCatch(rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, mets = c("USP", "TAN", "EP", "AH", "S5", "EMG", "Tf", "As")), error = function(e) e)
  expect_s3_class(e, "lcqc_report_too_many_metrics"); expect_match(conditionMessage(e), "At most 7 metrics", fixed = TRUE)
  expect_true(file.exists(rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, mets = "all")))
  #(a metric without results does not count)
  expect_true(file.exists(rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, mets = c("USP", "TAN", "AH", "S5", "EMG", "Tf", "As", "SN"))))
})

test_that("the retention factor k and the resolution Rs to the previous peak can be reported, with their specifications", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs(); skip_if(length(I$resolved) < 3, "too few resolved peaks")
  pk <- utils::head(I$resolved, 3)
  retf <- rep_q(chrom_retf(I$det, t0_mode = "manual", t0 = 1))
  rs <- rep_q(chrom_res(I$det))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, rrt = retf, rs = rs, which_pks = pk, mets = c("USP", "K", "RS"), spec = list(K = "1-10", RS = ">2.0"))
  expect_true(file.exists(f))
  #(without 'rrt' or 'rs' they are left out like the other metrics)
  f2 <- rep_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = c("USP", "K", "RS"))
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = c("K", "RS")), class = "lcqc_report_no_metrics")
  skip_if_not_installed("pdftools")
  tx <- rep_flat(f)
  k <- retf$results$k[match(pk, retf$results$id)]
  for (v in formatC(k, format = "f", digits = 2)) expect_match(tx, v, fixed = TRUE)
  #Rs of each peak: the pair that ends with it and starts with the nearest earlier peak (harmonized half-height Rs)
  r <- rs$results
  rs_pk <- vapply(pk, function(p) { j <- which(r$id2 == p & r$id1 < p); if (length(j)) r$res_W50_1[j[which.max(r$id1[j])]] else NA_real_ }, numeric(1))
  for (v in rs_pk[!is.na(rs_pk)]) expect_match(tx, formatC(v, format = "f", digits = 2), fixed = TRUE)
  expect_match(tx, "1\u201310", fixed = TRUE); expect_match(tx, "> 2.0", fixed = TRUE)
  p <- pdftools::pdf_data(f)[[1]]
  expect_true(any(p$text == "k")); expect_true(any(p$text %in% c("R", "Rs")))
  expect_false(grepl("> 2.0", rep_flat(f2), fixed = TRUE)); expect_false(any(pdftools::pdf_data(f2)[[1]]$text == "k"))
})

test_that("the optional detection and instrument are listed in the method block; the y axis title can name the detector unit", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); pk <- utils::head(I$resolved, 2)
  d <- tempfile("rep_"); dir.create(d)
  f <- rep_q(lcqc_render(tpl = I$tpl, cplot = I$plot, which_pks = pk, mets = "USP", expath = d,
                         tpars = c(rep_tpars, detect = "UV 254 nm", instr = "HPLC-01"),
                         addpars = list(nametag = "Peak", chrom_labs = c(title = "", x = "Time (min)", y = "Signal (mAU)"))))
  tx <- rep_flat(f)
  expect_match(tx, "Detection: UV 254 nm", fixed = TRUE); expect_match(tx, "Instrument: HPLC-01", fixed = TRUE)
  expect_true(any(pdftools::pdf_data(f)[[1]]$text == "(mAU)"))
  expect_true(all(c("detect", "instr") %in% render_defs()$Parameter))
})

#The Report tab module with its utilities (without their source() lines), recording notifications and text updates
rep_app_env <- function() {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "ggplot2", "shinyFiles", "jsonlite", "pdftools")) skip_if_not_installed(p)
  dir <- system.file("shiny-app", package = "lcqc"); skip_if(!nzchar(dir), "Shiny app files not found")
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(shinyFiles) }))
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R", "utils/help_buttons.R",
              "utils/empty_state.R", "utils/info_translator.R", "utils/peak_indices_badge.R", "utils/peak_picker_modal.R",
              "server_modules/tab9_report_server.R")) {
    code <- readLines(file.path(dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$dir <- dir; e$notes <- character(0); e$upd <- list(); e$sel <- list()
  e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$updateTextInput <- function(session, inputId, label = NULL, value = NULL, ...) { if (!is.null(value)) e$upd[[inputId]] <- value; invisible() }
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { e$sel[[length(e$sel) + 1]] <- list(id = inputId, choices = choices); invisible() }
  e$shinyDirChoose <- function(...) invisible()
  e
}

test_that("Visual Select always rewrites the peak names and concentrations, and names may contain commas (app)", {
  e <- rep_app_env(); dir <- e$dir
  I <- rep_inputs(); det <- I$det
  skip_if(length(I$resolved) < 3, "too few resolved peaks"); pk <- utils::head(I$resolved, 3)
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = FALSE),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl))
  d <- tempfile("rep_"); dir.create(d)
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  expect_identical(cfg$rpr$tpars_oper, ""); expect_identical(cfg$rpr$tpars_sn, "")     #no example values printed as data
  rep_q(shiny::testServer(e$report_server, args = list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x)), {
    l <- list(which_chart = "Peak Integration", peak_indices = "", pnms = "", pconcs = "", tpars_unitc = "ppm", add_addmets = FALSE,
              add_tpa = FALSE, asprat = 0.4, asprat_tpa = 0.55, fontsize = 10, expath = d)
    for (m in c("TAN", "AH", "S5", "EMG", "As", "Tf")) { l[[paste0("metric_", m)]] <- m %in% c("TAN", "AH"); l[[paste0("spec_", m)]] <- "" }
    for (t in c("dnum", "oper", "sn", "pn", "desc", "bn", "mp", "sp", "bp", "flow", "temp", "inj")) l[[paste0("tpars_", t)]] <- ""
    do.call(session$setInputs, l)
    echo <- function() for (k in 1:5) { session$flushReact(); if (!length(e$upd)) break; u <- e$upd; e$upd <- list(); do.call(session$setInputs, u) }
    n <- 0L
    pick <- function(sel, nm, cc) {          #the picker dialog's values as its browser part sends them, then Apply
      n <<- n + 1L; session$setInputs(visual_select_peaks = n)
      v <- list(paste(sel, collapse = ","), paste(sprintf("%d=%s", sel, vapply(nm, utils::URLencode, "", reserved = TRUE)), collapse = ";"),
                paste(sprintf("%d=%s", sel, cc), collapse = ";"), n)
      names(v) <- c("picker_sel_report", "picker_names_report", "picker_concs_report", "picker_apply_report")
      do.call(session$setInputs, v); echo()
    }
    pick(pk, c("Uracil", "1,2-Dichlorobenzene", ""), c("250", "", ""))
    expect_identical(input$pnms, "Uracil; 1,2-Dichlorobenzene; "); expect_identical(input$pconcs, "250,,")
    session$setInputs(generate_report = 1L); echo()
    tx <- gsub("[[:space:]]+", " ", pdftools::pdf_text(list.files(d, full.names = TRUE)[1])[1])
    expect_match(tx, "1,2-Dichlorobenzene", fixed = TRUE); expect_match(tx, paste("Peak", pk[3]), fixed = TRUE)
    expect_false(any(grepl("does not match", e$notes)))
    pick(rev(pk), c("", "", ""), c("", "", ""))                     #other peaks without names: the old ones are gone
    expect_identical(input$pnms, ""); expect_identical(input$pconcs, "")
    session$setInputs(pnms = "Uracil; Toluene; Anisole;", generate_report = 2L); echo()   #a separator after the last name
    expect_false(any(grepl("does not match", e$notes)))
    expect_identical(split_peak_names("Uracil, ", 1), "Uracil")                          #one peak: a comma typed after its name
    expect_identical(split_peak_names("1,2-Dichlorobenzene,", 1), "1,2-Dichlorobenzene")
    session$setInputs(which_chart = "Peak Deconvolution", generate_report = 3L)           #the right message for this chart
    expect_match(utils::tail(e$notes, 1), "Deconvolution results are missing", fixed = TRUE)
    sync$deconvolution$outputs <- list(modplot = list())
    session$setInputs(generate_report = 4L)
    expect_match(utils::tail(e$notes, 1), "chart is not available", fixed = TRUE)
  }))
})

test_that("The chart choices keep English values in every language; text in the concentrations box does not end the session (app)", {
  e <- rep_app_env()
  I <- rep_inputs(); det <- I$det
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = FALSE),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl))
  cfg <- jsonlite::read_json(file.path(e$dir, "config", "default_settings.json"))
  tr <- list(t = function(x, ...) paste0("~", x))      #a stand-in for Russian or Turkish labels
  rep_q(shiny::testServer(e$report_server, args = list(sync = sync, config = cfg, i18n = tr), {
    session$setInputs(which_chart = "Peak Integration", peak_indices = "", pnms = "", pconcs = "")
    sync$deconvolution$completed <- TRUE; session$flushReact()
    ui <- paste(as.character(output$which_chart_ui$html), collapse = "")
    expect_match(ui, "<option value=\"Peak Deconvolution\">~Peak Deconvolution</option>", fixed = TRUE)
    expect_false(any(vapply(e$sel, function(u) identical(u$id, "which_chart"), TRUE)))   #no translated values put in
    for (i in 1:2) {
      session$setInputs(pconcs = c("250 ppm, 500 ppm", "0,5; 0,25")[i], visual_select_peaks = i)
      expect_false(session$isClosed())
      expect_match(utils::tail(e$notes, 1), "Error parsing peak concentrations", fixed = TRUE)
    }
    p1 <- as.character(det$results$Peak_Extents$peak[1]); e$upd <- list()
    session$setInputs(picker_sel_report = p1, picker_names_report = "", picker_concs_report = "", picker_apply_report = 1L)
    expect_null(e$upd$pconcs)                                    #Apply without concentrations keeps the unread text
    session$setInputs(picker_concs_report = paste0(p1, "=5"), picker_apply_report = 2L)
    expect_identical(e$upd$pconcs, "5")
  }))
})

test_that("Defaults: tab 8 calculates all five plate numbers, the report ticks USP alone; files without a setting get its default (settings)", {
  skip_on_cran()
  for (p in c("shiny", "jsonlite")) skip_if_not_installed(p)
  dir <- system.file("shiny-app", package = "lcqc"); skip_if(!nzchar(dir), "Shiny app files not found")
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  expect_setequal(unlist(cfg$perf$tplate$method$selected), c("USP", "TAN", "S5", "AH", "EMG"))
  ticked <- vapply(c(rep_app7, "SN", "NM", "RRT", "K", "RS"), function(m) isTRUE(cfg$rpr[[paste0("metric_", m)]]), logical(1))
  expect_identical(names(ticked)[ticked], "USP")
  expect_true(all(vapply(c(rep_app7, "K", "RS"), function(m) identical(cfg$rpr[[paste0("spec_", m)]], ""), logical(1))))   #no specification
  expect_identical(c(cfg$rpr$tpars_detect, cfg$rpr$tpars_instr), c("", ""))
  #The settings loader, with the updates of the inputs recorded
  suppressPackageStartupMessages(library(shiny))
  e <- new.env(parent = globalenv())
  code <- readLines(file.path(dir, "server_modules", "settings_server.R"), warn = FALSE, encoding = "UTF-8")
  eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e)
  e$upd <- list()
  rec <- function(session, inputId, label = NULL, value = NULL, selected = NULL, ...) { e$upd[inputId] <- list(if (is.null(selected)) value else selected); invisible() }
  for (fn in c("updateCheckboxInput", "updateTextInput", "updateTextAreaInput", "updateSelectInput", "updateNumericInput", "updateSliderInput")) assign(fn, rec, envir = e)
  #A file of LCQC 1.1 or earlier (no version), saved before USP existed (EP and AH ticked with a specification; tab 8 without USP):
  #its EP is the half-height plate number, now 'USP'; the tangent metric 'TAN' is unticked, the rest is kept
  old <- list(rpr = list(metric_EP = TRUE, metric_AH = TRUE, metric_S5 = FALSE, metric_EMG = FALSE, metric_As = FALSE, metric_Tf = FALSE,
                         spec_EP = ">5000", spec_AH = ">5000", spec_S5 = "", spec_EMG = "", spec_As = "", spec_Tf = ""),
              perf = list(tplate = list(method = list(selected = list("EP", "S5", "AH", "EMG")))))
  old <- e$plate_keys_fix(old)
  expect_setequal(attr(old, "plates_changed"), c("perf", "rpr"))
  expect_no_warning(e$update_rpr_inputs(NULL, old, NULL))
  expect_true(e$upd[["rep-metric_USP"]]); expect_identical(e$upd[["rep-spec_USP"]], ">5000")
  expect_false(e$upd[["rep-metric_TAN"]]); expect_true(e$upd[["rep-metric_AH"]]); expect_false(e$upd[["rep-metric_S5"]])
  expect_identical(e$upd[["rep-spec_TAN"]], "")
  expect_false(e$upd[["rep-metric_K"]]); expect_false(e$upd[["rep-metric_RS"]]); expect_identical(e$upd[["rep-tpars_detect"]], "")
  expect_no_warning(e$update_perf_inputs(NULL, old, NULL))
  expect_identical(unlist(e$upd[["performance-tplate_method"]]), c("USP", "S5", "AH", "EMG"))
  #A file of LCQC 1.1 with the old defaults (USP ticked, tab 8 USP and EP): loaded as it worked, USP as the tangent metric
  e$upd <- list()
  old11 <- e$plate_keys_fix(list(lcqc_version = "1.1.1", rpr = list(metric_USP = TRUE, spec_USP = ">9000", metric_EP = FALSE, spec_EP = ""),
                                 perf = list(tplate = list(method = list(selected = list("USP", "EP", "S5", "AH", "EMG"))))))
  e$update_rpr_inputs(NULL, old11, NULL); e$update_perf_inputs(NULL, old11, NULL)
  expect_true(e$upd[["rep-metric_TAN"]]); expect_identical(e$upd[["rep-spec_TAN"]], ">9000"); expect_false(e$upd[["rep-metric_USP"]])
  expect_identical(unlist(e$upd[["performance-tplate_method"]]), c("TAN", "USP", "S5", "AH", "EMG"))
  expect_match(e$plate_keys_note(old11, c("perf", "rpr")), "Tangent", fixed = TRUE)
  expect_null(e$plate_keys_note(old11, "bline"))
  #A file of LCQC 1.2.0 or later is not changed
  new <- list(lcqc_version = "1.2.0", rpr = list(metric_USP = TRUE, metric_TAN = FALSE), perf = list(tplate = list(method = list(selected = list("USP")))))
  expect_identical(e$plate_keys_fix(new)[c("rpr", "perf")], new[c("rpr", "perf")])
  #A file with USP unticked keeps it unticked; a metric or a method list the file does not hold gets its default
  e$upd <- list()
  e$update_rpr_inputs(NULL, list(lcqc_version = "1.2.0", rpr = list(metric_USP = FALSE, metric_TAN = TRUE, metric_K = TRUE, spec_RS = ">2",
                                                                    tpars_instr = "HPLC-01")), NULL)
  expect_false(e$upd[["rep-metric_USP"]]); expect_true(e$upd[["rep-metric_TAN"]]); expect_false(e$upd[["rep-metric_AH"]])
  expect_true(e$upd[["rep-metric_K"]]); expect_identical(e$upd[["rep-spec_RS"]], ">2"); expect_identical(e$upd[["rep-tpars_instr"]], "HPLC-01")
  e$update_perf_inputs(NULL, list(perf = list(tplate = list(len = list(value = 100)))), NULL)
  expect_setequal(unlist(e$upd[["performance-tplate_method"]]), c("USP", "TAN", "S5", "AH", "EMG"))
})

test_that("At most seven metrics can be ticked: an eighth is unticked again with a message, and the report shows the seven (app)", {
  e <- rep_app_env(); dir <- e$dir
  I <- rep_inputs(); det <- I$det
  skip_if(length(I$resolved) < 2, "too few resolved peaks"); pk <- utils::head(I$resolved, 4)
  e$unticked <- character(0)
  e$updateCheckboxInput <- function(session, inputId, label = NULL, value = NULL, ...) { if (isFALSE(value)) e$unticked <- c(e$unticked, inputId); invisible() }
  retf <- rep_q(chrom_retf(det, t0_mode = "manual", t0 = 1))
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = TRUE, outputs = I$asym),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl, retf_outputs = retf))
  d <- tempfile("rep_"); dir.create(d)
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  rep_q(shiny::testServer(e$report_server, args = list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x)), {
    #the boxes start as the defaults: USP alone
    session$flushReact()
    expect_match(paste(as.character(output$metric_USP_ui$html), collapse = ""), "checked", fixed = TRUE)
    for (m in c("TAN", "AH", "S5", "EMG", "K", "RS")) expect_false(grepl("checked", paste(as.character(output[[paste0("metric_", m, "_ui")]]$html), collapse = ""), fixed = TRUE))
    expect_match(paste(as.character(output$metric_K_ui$html), collapse = ""), "(tR \u2212 t0) / t0", fixed = TRUE)
    expect_match(paste(as.character(output$metric_RS_ui$html), collapse = ""), "previous peak", fixed = TRUE)
    l <- list(which_chart = "Peak Integration", peak_indices = paste(pk, collapse = ","), pnms = "", pconcs = "", tpars_unitc = "ppm",
              add_addmets = FALSE, add_tpa = FALSE, asprat = 0.4, asprat_tpa = 0.55, fontsize = 10, expath = d)
    for (t in c("dnum", "oper", "sn", "pn", "desc", "bn", "mp", "sp", "bp", "flow", "temp", "inj")) l[[paste0("tpars_", t)]] <- ""
    for (m in c(rep_app7, "K")) { l[[paste0("metric_", m)]] <- FALSE; l[[paste0("spec_", m)]] <- "" }
    do.call(session$setInputs, l)
    #tick the plate metrics one after the other, and the symmetry metrics, each with a specification: seven fit
    for (m in rep_app7) {
      do.call(session$setInputs, setNames(list(TRUE), paste0("metric_", m)))
      do.call(session$setInputs, setNames(list(rep_spec_app7[[m]]), paste0("spec_", m)))
    }
    session$flushReact()
    expect_identical(e$unticked[grepl("^metric_", e$unticked)], character(0))
    expect_false(any(grepl("At most", e$notes)))
    expect_identical(selected_metrics(), rep_app7)
    expect_identical(names(metrics_spec()), rep_app7)
    expect_match(paste(as.character(output$metric_limit_ui$html), collapse = ""), "7 of at most 7 metrics ticked", fixed = TRUE)
    #an eighth: unticked again, with a message; the seven are kept
    session$setInputs(metric_K = TRUE); session$flushReact()
    expect_identical(e$unticked, "metric_K")
    expect_match(utils::tail(e$notes, 1), "At most 7 metrics fit in the results table of the report", fixed = TRUE)
    #(the report is not made with eight, e.g. when the box was not unticked yet)
    session$setInputs(generate_report = 1L)
    expect_length(list.files(d), 0)
    session$setInputs(metric_K = FALSE, generate_report = 2L)
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- gsub("[[:space:]]+", " ", paste(pdftools::pdf_text(f[1]), collapse = " "))
    for (m in c("(USP)", "(tangent)", "(AH)", "(S5)", "(EMG)", "> 10,000", "0.8\u20131.2")) expect_match(tx, m, fixed = TRUE)
    expect_false(grepl("Specification", tx, fixed = TRUE))
    #several boxes ticked at once (a settings or analysis file saved before the limit): unticked with a message naming them
    e$unticked <- character(0)
    session$setInputs(metric_K = TRUE, metric_SN = TRUE); session$flushReact()
    expect_setequal(e$unticked, c("metric_K", "metric_SN"))
    expect_match(utils::tail(e$notes, 1), "The loaded settings tick more metrics than the results table of the report holds (at most 7). Unticked: SN, K.", fixed = TRUE)
  }))
})

test_that("Specifications: a thousands separator and spaces are read as typed, and a loaded specification is not replaced by an older one (app)", {
  e <- rep_app_env(); dir <- e$dir
  I <- rep_inputs(); det <- I$det
  skip_if(length(I$resolved) < 2, "too few resolved peaks"); pk <- utils::head(I$resolved, 2)
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = TRUE, outputs = I$asym),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl))
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  rep_q(shiny::testServer(e$report_server, args = list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$flushReact()
    l <- list(peak_indices = paste(pk, collapse = ","))
    for (m in rep_app7) { l[[paste0("metric_", m)]] <- TRUE; l[[paste0("spec_", m)]] <- "" }
    l$spec_USP <- ">10,000"; l$spec_TAN <- "5000, 6000"; l$spec_AH <- " >5000 "; l$spec_S5 <- "10,000, 12,000"; l$spec_EMG <- ">1,000,000"
    l$spec_As <- "0.8-1.2,0.9-1.5"
    e$notes <- character(0)
    do.call(session$setInputs, l)
    s <- metrics_spec()
    expect_identical(s$USP, c(">10,000", ">10,000")); expect_identical(s$TAN, c("5000", "6000")); expect_identical(s$AH, c(">5000", ">5000"))
    expect_identical(s$S5, c("10,000", "12,000")); expect_identical(s$EMG, c(">1,000,000", ">1,000,000")); expect_identical(s$As, c("0.8-1.2", "0.9-1.5"))
    expect_null(s$Tf)
    expect_false(any(grepl("does not match", e$notes, fixed = TRUE)))
    #decimal commas (Russian, Turkish) do not split a limit; limits per peak are separated by semicolons or by ', '
    session$setInputs(spec_Tf = "0,8-1,2", spec_As = "<=1,5; <=1,8", spec_EMG = "<=1,5, <=1,8")
    s <- metrics_spec()
    expect_identical(s$Tf, c("0,8-1,2", "0,8-1,2")); expect_identical(s$As, c("<=1,5", "<=1,8")); expect_identical(s$EMG, c("<=1,5", "<=1,8"))
    expect_false(any(grepl("does not match", e$notes, fixed = TRUE)))
    #limits per peak without a space are not joined into one; an empty slot is a peak without a limit (not dropped)
    session$setInputs(spec_TAN = "5000,6000", spec_EMG = "2-10,3-12", spec_As = ",0.8-1.5", spec_Tf = ";<=2")
    s <- metrics_spec()
    expect_identical(s$TAN, c("5000", "6000")); expect_identical(s$EMG, c("2-10", "3-12"))
    expect_identical(s$As, c("", "0.8-1.5")); expect_identical(s$Tf, c("", "<=2"))
    expect_false(any(grepl("does not match", e$notes, fixed = TRUE)))
    #... and a wrong number of them gives the warning
    session$setInputs(spec_TAN = "5000,6000,7000"); s <- metrics_spec()
    expect_null(s$TAN); expect_match(utils::tail(e$notes, 1), "Number of specifications (3) for this metric does not match the number of selected peaks (2)", fixed = TRUE)
    session$setInputs(spec_TAN = "5000, 6000", spec_EMG = ">1,000,000", spec_As = "0.8-1.2,0.9-1.5", spec_Tf = "")
    #A specification typed and unticked is stashed, and comes back when the box is ticked again (the field was cleared)
    session$setInputs(metric_TAN = TRUE, spec_TAN = ">2000"); session$setInputs(metric_TAN = FALSE)
    expect_identical(e$upd[["spec_TAN"]], ""); session$setInputs(spec_TAN = "")
    session$setInputs(metric_TAN = TRUE); expect_identical(e$upd[["spec_TAN"]], ">2000")
    #A loaded settings file ticks the box with its own specification: that is kept
    session$setInputs(metric_TAN = FALSE); session$setInputs(spec_TAN = ""); e$upd[["spec_TAN"]] <- NULL
    session$setInputs(metric_TAN = TRUE, spec_TAN = ">5000"); expect_null(e$upd[["spec_TAN"]])
    #... also when the file has no specification: the loader replaces the stash (update_rpr_inputs in settings_server.R)
    session$setInputs(spec_TAN = ">2000"); session$setInputs(metric_TAN = FALSE); session$setInputs(spec_TAN = ""); e$upd[["spec_TAN"]] <- NULL
    expect_true(is.function(session$userData$rpr_set_spec_stash))
    session$userData$rpr_set_spec_stash(list(TAN = ""))
    session$setInputs(metric_TAN = TRUE, spec_TAN = ""); expect_null(e$upd[["spec_TAN"]])
  }))
})

test_that("the S/N, N/m (USP) and RRT metrics are reported only when chosen and calculated, without notes under the table", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs(); skip_if(length(I$resolved) < 3, "too few resolved peaks")
  pk <- utils::head(I$resolved, 3)
  rrt <- rep_q(chrom_retf(I$det, t0_mode = "manual", t0 = 1, ref = pk[2]))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, det = I$det, rrt = rrt, which_pks = pk, mets = c("USP", "SN", "NM", "RRT"),
                  spec = list(SN = ">10", RRT = "0.9-1.1"), addpars = list(nametag = "Peak", sn_note = "S/N note from the caller"))
  expect_true(file.exists(f))
  #(without a column length the plates per metre, and without 'det' or 'rrt' S/N and RRT, are left out)
  tpl0 <- rep_q(chrom_tplate(I$det, method = "USP"))
  f2 <- rep_render(tpl = tpl0, cplot = I$plot, which_pks = pk, mets = c("USP", "SN", "NM", "RRT"), addpars = list(nametag = "Peak"))
  expect_true(file.exists(f2))
  expect_error(rep_render(tpl = tpl0, cplot = I$plot, which_pks = pk, mets = "NM"), class = "lcqc_report_no_metrics")
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, det = 1, which_pks = pk, mets = "SN"), "output of 'chrom_detect'")
  skip_if_not_installed("pdftools")
  tx <- rep_flat(f)
  for (s in c("S/N", "/m (USP)", "RRT", "> 10", "0.9\u20131.1", "1.000")) expect_match(tx, s, fixed = TRUE)
  #no notes under the table (how the noise was measured, the reference peak), also when the caller gives one
  for (s in c("2H/h", "measured on", "reference peak", "S/N note from the caller", "not calculated")) expect_false(grepl(s, tx, fixed = TRUE))
  nm <- 1000/I$tpl$results$HETP_USP[match(pk, I$tpl$results$peak)]
  expect_match(tx, format(round(nm[1]), big.mark = ",", trim = TRUE), fixed = TRUE)
  sn <- I$det$results$Peak_Extents$sn_ratio[pk]
  expect_match(tx, formatC(sn[1], format = "f", digits = 1, big.mark = ","), fixed = TRUE)
  tx2 <- rep_flat(f2)
  expect_false(any(vapply(c("S/N", "RRT", "/m (USP)", "not calculated"), grepl, logical(1), x = tx2, fixed = TRUE)))
  ru <- lcqc:::.rpt_labels("ru")
  expect_false(any(c("sn_blank", "sn_sample", "nm_nolen", "rrt_ref", "spec") %in% names(ru)))
})

test_that("Rs can be ticked only when the half-height resolution was calculated, k when the retention factors were (app)", {
  e <- rep_app_env()
  I <- rep_inputs(); det <- I$det
  has <- e$report_metric_has_results
  expect_true(is.function(has))
  rs_tan <- rep_q(chrom_res(det, method = "Wtan")); rs_all <- rep_q(chrom_res(det))
  expect_false("res_W50_1" %in% colnames(rs_tan$results))
  expect_false(has("RS", list(res_outputs = rs_tan))); expect_true(has("RS", list(res_outputs = rs_all)))
  expect_false(has("RS", list())); expect_false(has("K", list())); expect_true(has("K", list(retf_outputs = list(results = data.frame()))))
  #the box follows it in the module
  src <- paste(readLines(file.path(e$dir, "server_modules", "tab9_report_server.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(src, "no_results <- !report_metric_has_results(m, sync$metrics)", fixed = TRUE)
})

test_that("S/N, N/m, RRT, k and Rs in the app: the report shows them; without a reference peak the RRT is left out with a message (app)", {
  e <- rep_app_env(); dir <- e$dir
  I <- rep_inputs(); det <- I$det
  skip_if(length(I$resolved) < 3, "too few resolved peaks"); pk <- utils::head(I$resolved, 3)
  retf <- rep_q(chrom_retf(det, t0_mode = "manual", t0 = 1, ref = pk[2]))
  rs <- rep_q(chrom_res(det))
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE, metadata = list(signal_unit = "mAU")),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = TRUE, outputs = I$asym),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl, retf_outputs = retf, res_outputs = rs))
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  d <- tempfile("rep_"); dir.create(d)
  args <- list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x))
  rep_q(shiny::testServer(e$report_server, args = args, {
    session$flushReact()
    # off by default, with their descriptions (the S/N one without the note of earlier versions)
    for (m in c("SN", "NM", "RRT", "K", "RS")) expect_false(grepl("checked", paste(as.character(output[[paste0("metric_", m, "_ui")]]$html), collapse = ""), fixed = TRUE))
    expect_match(paste(as.character(output$metric_SN_ui$html), collapse = ""), "S/N = 2H/h", fixed = TRUE)
    expect_false(grepl("A note under the results table", paste(as.character(output$metric_SN_ui$html), collapse = ""), fixed = TRUE))
    expect_match(paste(as.character(output$metric_NM_ui$html), collapse = ""), "1000 / HETP", fixed = TRUE)
    expect_match(paste(as.character(output$metric_RRT_ui$html), collapse = ""), "rG = tR / tRst", fixed = TRUE)
    l <- list(which_chart = "Peak Integration", peak_indices = paste(pk, collapse = ","), pnms = "", pconcs = "", tpars_unitc = "ppm",
              add_addmets = FALSE, add_tpa = FALSE, asprat = 0.4, asprat_tpa = 0.55, fontsize = 10, expath = d,
              tpars_detect = "UV 254 nm", tpars_instr = "HPLC-01")
    for (t in c("dnum", "oper", "sn", "pn", "desc", "bn", "mp", "sp", "bp", "flow", "temp", "inj")) l[[paste0("tpars_", t)]] <- ""
    for (m in rep_app7) { l[[paste0("metric_", m)]] <- m == "USP"; l[[paste0("spec_", m)]] <- "" }
    l$metric_SN <- l$metric_NM <- l$metric_RRT <- l$metric_K <- l$metric_RS <- TRUE
    l$spec_SN <- ">10"; l$spec_NM <- ">50000"; l$spec_RRT <- "0.9-1.1"; l$spec_K <- "1-10"; l$spec_RS <- ">1.5"
    do.call(session$setInputs, l)
    expect_identical(selected_metrics(), c("USP", "SN", "NM", "RRT", "K", "RS"))
    expect_identical(metrics_spec()$RRT, rep("0.9-1.1", 3)); expect_identical(metrics_spec()$RS, rep(">1.5", 3))
    expect_match(paste(as.character(output$rrt_note_ui$html), collapse = ""), paste("peak", pk[2]), fixed = TRUE)
    expect_identical(text_parameters()[c("detect", "instr")], list(detect = "UV 254 nm", instr = "HPLC-01"))
    session$setInputs(generate_report = 1L)
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- rep_flat(f[1])
    for (s in c("S/N", "(USP)", "RRT", "> 50,000", "0.9\u20131.1", "1.000", "1\u201310", "> 1.5", "Detection: UV 254 nm", "Instrument: HPLC-01"))
      expect_match(tx, s, fixed = TRUE)
    expect_false(grepl("measured on", tx, fixed = TRUE)); expect_false(grepl("reference peak", tx, fixed = TRUE))
    expect_true(any(pdftools::pdf_data(f[1])[[1]]$text == "(mAU)"))                            #the detector unit on the y axis
    #the values: S/N of the peak table, plates per metre = 1000/HETP of the USP plates, k of the retention factors
    sn <- det$results$Peak_Extents$sn_ratio[match(pk, det$results$Peak_Extents$peak)]
    expect_match(tx, formatC(sn[1], format = "f", digits = 1, big.mark = ","), fixed = TRUE)
    nm <- 1000 / I$tpl$results$HETP_USP[match(pk, I$tpl$results$peak)]
    expect_match(tx, format(round(nm[1]), big.mark = ",", trim = TRUE), fixed = TRUE)
    expect_match(tx, formatC(retf$results$k[match(pk[3], retf$results$id)], format = "f", digits = 2), fixed = TRUE)
    unlink(f)
    #without a reference peak, the RRT is left out with a message saying where to choose it (k stays)
    sync$metrics$retf_outputs <- rep_q(chrom_retf(det, t0_mode = "manual", t0 = 1))
    session$flushReact()
    expect_match(paste(as.character(output$rrt_note_ui$html), collapse = ""), "needs a reference peak", fixed = TRUE)
    e$notes <- character(0)
    session$setInputs(generate_report = 2L)
    expect_true(any(grepl("The RRT needs a reference peak", e$notes, fixed = TRUE)))
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- rep_flat(f[1])
    expect_false(grepl("RRT", tx, fixed = TRUE)); expect_match(tx, "S/N", fixed = TRUE); expect_match(tx, "1\u201310", fixed = TRUE)
  }))
})
