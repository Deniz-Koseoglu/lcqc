# The column performance report (lcqc_render, default engine: drawn directly in R):
# - renders with few and with many peaks (the results table continues on the following pages);
# - renders when peaks have no plate number or no symmetry result (missing values);
# - adds the TPA plots when they exist and warns (without failing) when they do not;
# - writes nothing into the package folder and leaves no half-written file behind;
# - prints empty text fields and unnamed peaks cleanly, and fits Russian labels on the page;
# - in the app, Visual Select always rewrites the names/concentrations and names may contain commas;
# - stays readable with all seven metrics and their specifications (the specification then goes below the observed values);
# - in the app, USP alone is ticked by default and any number of plate metrics can be ticked;
# - in the app, a specification may contain a thousands separator, and a loaded specification is kept.
# Bundled data only.

rep_q <- function(expr) suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out }))

#Number of pages of a PDF file; needs 'pdftools' (NA without it, and the page checks are then left out)
rep_has_pdftools <- function() requireNamespace("pdftools", quietly = TRUE)
rep_pages <- function(f) if (rep_has_pdftools()) pdftools::pdf_info(f)$pages else NA_integer_

#Text of a PDF file (one string per page); needs 'pdftools'
rep_text <- function(f) pdftools::pdf_text(f)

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
  expect_match(tx[1], "Observed Values", fixed = TRUE); expect_match(tx[1], "Specification", fixed = TRUE)
  expect_match(tx[1], "Column-Specific Metrics", fixed = TRUE); expect_match(tx[1], "SN-0001", fixed = TRUE)
  for (n in nm) expect_match(tx[1], n, fixed = TRUE)
  expect_match(tx[1], "Page 1 of 2", fixed = TRUE)
  expect_match(tx[2], "Total Peak Analysis (TPA)", fixed = TRUE); expect_match(tx[2], "Gaussian Model", fixed = TRUE)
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
  ru <- lcqc:::.rpt_labels("ru"); expect_equal(utf8ToInt(substr(ru[["obs"]], 1, 1)), 0x41D)   #Cyrillic text (first letter U+041D)
  expect_identical(lcqc:::.rpt_labels("xx"), lcqc:::.rpt_labels("en"))
  expect_setequal(names(lcqc:::.rpt_labels("tr")), names(lcqc:::.rpt_labels("en")))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, addpars = list(replabel = "HPLC_QC_REPORT_1_tr", nametag = "Peak"))
  expect_true(file.exists(f))
  if (requireNamespace("pdftools", quietly = TRUE)) expect_match(rep_text(f)[1], "Performans Raporu", fixed = TRUE)
  d <- tempfile("rep_"); dir.create(d)
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = 999, expath = d), "within the data range")
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, which_pks = I$resolved, pnms = "only one", expath = d), "number of peak names")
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
  expect_false(any(vapply(c("NA ppm", "?", "Operator:", "shipped in", "Document Number"), grepl, logical(1), x = tx, fixed = TRUE)))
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

test_that("Russian labels fit the page: TPA subtitles wrap and the column-metric headings do not overlap", {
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
  for (p in pd) expect_true(all(p$x + p$width <= pw - 20))         #nothing runs off the page
  #every TPA subtitle ends with its tailing value
  tx <- paste(rep_text(f)[-1], collapse = " ")
  n_all <- lengths(regmatches(tx, gregexpr(tail_ru, tx, fixed = TRUE)))
  expect_gt(n_all, 0); expect_equal(lengths(regmatches(tx, gregexpr(paste0(tail_ru, ": [0-9.]+ %"), tx))), n_all)
  #no two words on the same line of the first page overlap
  p1 <- pd[[1]]; ov <- 0
  for (i in seq_len(nrow(p1))) {
    k <- which(seq_len(nrow(p1)) > i & abs(p1$y - p1$y[i]) < 3 & p1$x < p1$x[i] + p1$width[i] - 1 & p1$x[i] < p1$x + p1$width - 1)
    ov <- ov + length(k)
  }
  expect_equal(ov, 0)
})

#Words of a PDF page (pdftools::pdf_data) that overlap another word on the same line
rep_overlaps <- function(p) {
  ov <- 0
  for (i in seq_len(nrow(p))) {
    k <- which(seq_len(nrow(p)) > i & abs(p$y - p$y[i]) < 3 & p$x < p$x[i] + p$width[i] - 1 & p$x[i] < p$x + p$width - 1)
    ov <- ov + length(k)
  }
  ov
}

rep_all7 <- c("USP", "EP", "AH", "S5", "EMG", "As", "Tf")
rep_spec7 <- list(USP = ">10000", EP = ">10000", AH = ">10000", S5 = ">10000", EMG = ">10000", As = "0.8-1.2", Tf = "0.8-1.2")
rep_spec_app7 <- c(rep_spec7, list(TAN = ">10000"))
rep_app7 <- c("USP", "TAN", "AH", "S5", "EMG", "As", "Tf")   #the metrics of the app's Report tab (EP is the same equation as USP since LCQC 1.2.0)
rep_long <- c("1,2-Dichlorobenzene-d4 (internal standard)", "2,4,6-Trichlorophenol methyl ether", "Benzo[a]pyrene-d12 surrogate standard",
              "Dibenz[a,h]anthracene", "4-Hydroxy-3-methoxybenzaldehyde", "Ethyl 4-hydroxybenzoate", "N,N-Dimethylformamide")

test_that("all seven metrics with their specifications stay readable: the specification goes below the observed values, in EN/RU/TR", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2 || length(I$resolved) > length(rep_long), "unexpected number of resolved peaks")
  #The layout decision: side by side while every column fits at a readable size, else below (a last row when every
  #peak has the same specification, else a table of its own)
  grDevices::pdf(NULL); dv <- grDevices::dev.cur(); on.exit(grDevices::dev.off(dv), add = TRUE)
  hd <- function(m) if (m %in% c("USP", "EP", "AH", "S5", "EMG")) bquote(italic(N)~"("*.(m)*")") else bquote(italic(.(m)))
  lay <- function(mets, spec, nm = c("4 : Uracil", "5 : Toluene"), fs = 10) {
    obs <- cbind(nm, matrix("11,177", length(nm), length(mets)))
    sp <- if (length(spec)) do.call(cbind, lapply(spec, rep_len, length(nm)))
    all <- if (length(spec)) do.call(cbind, lapply(mets, function(m) if (m %in% names(spec)) rep_len(spec[[m]], length(nm)) else rep("\u2013", length(nm))))
    lcqc:::.rpt_results_layout(obs, c(list("Peak"), lapply(mets, hd)), sp, lapply(names(spec), hd), spec_all = all, width = 7.325, fontsize = fs)
  }
  l <- lay(c("EP", "AH"), rep_spec7[c("EP", "AH")]); expect_identical(l$mode, "side"); expect_equal(l$size, 10)        #as before
  l <- lay(c("EP", "AH", "Tf", "As"), rep_spec7[c("EP", "AH", "Tf", "As")]); expect_identical(l$mode, "side"); expect_equal(l$size, 10)
  l <- lay("USP", list()); expect_identical(l$mode, "side"); expect_equal(l$size, 10)                                    #the default report
  l <- lay(rep_all7, rep_spec7); expect_identical(l$mode, "foot"); expect_equal(l$size, 10)
  expect_identical(l$foot[1, ], c("Specification", unlist(rep_spec7, use.names = FALSE)))
  l <- lay(rep_all7, rep_spec7[c("USP", "EP", "AH", "S5", "Tf")], nm = rep_long[1:2]); expect_identical(l$mode, "foot")
  expect_identical(l$foot[1, ], c("Specification", rep(">10000", 4), rep("\u2013", 2), "0.8-1.2"))                         #a dash: no specification
  l <- lay(rep_all7, c(list(USP = c(">9000", ">10000")), rep_spec7[-1])); expect_identical(l$mode, "below"); expect_equal(nrow(l$body_spec), 2)
  l <- lay(rep_all7, rep_spec7, fs = 36); expect_identical(l$mode, "foot"); expect_gte(l$size, 8)
  #fewer specifications never give a smaller table: side by side only while it is as large as with the last row
  l <- lay(rep_all7, rep_spec7[c("USP", "As")], nm = rep_long[1:4]); expect_identical(l$mode, "foot"); expect_equal(l$size, 10)
  l <- lay(c("EP", "AH"), rep_spec7[c("EP", "AH")], fs = 36); expect_identical(l$mode, "side")                         #large fonts as before
  #a space typed after a comma does not make a specification differ by peak
  sp <- c(list(USP = c(">10000", rep(" >10000 ", length(I$resolved) - 1))), rep_spec7[-1])
  f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = I$resolved, mets = rep_all7, spec = sp)
  skip_if_not_installed("pdftools")
  p <- pdftools::pdf_data(f)[[1]]; y <- p$y[p$text == "Specification"]; expect_length(y, 1)
  expect_equal(sum(abs(p$y - y) < 3 & p$text == ">10000"), 5)
  #The reports: one page with every value; the specification is the last row, on the line of its label
  lab <- list(en = "Specification", ru = "\u0421\u043f\u0435\u0446\u0438\u0444\u0438\u043a\u0430\u0446\u0438\u044f", tr = "Spesifikasyon")
  for (lang in names(lab)) {
    f <- rep_render(tpl = I$tpl, cplot = I$plot, sym = I$asym, which_pks = I$resolved, pnms = rep_long[seq_along(I$resolved)], mets = rep_all7,
                    spec = rep_spec7, addpars = list(replabel = paste0("HPLC_QC_REPORT_1_", lang), nametag = "Peak"))
    expect_true(file.exists(f))
    skip_if_not_installed("pdftools")
    expect_equal(rep_pages(f), 1)
    p <- pdftools::pdf_data(f)[[1]]; pw <- pdftools::pdf_pagesize(f)$width[1]
    expect_true(all(p$x + p$width <= pw - 20)); expect_equal(rep_overlaps(p), 0)
    for (m in c("(USP)", "(EP)", "(AH)", "(S5)", "(EMG)")) expect_true(any(grepl(m, p$text, fixed = TRUE)), info = paste(lang, m))
    y <- p$y[p$text == lab[[lang]]]; expect_length(y, 1)
    expect_equal(sum(abs(p$y - y) < 3 & p$text == ">10000"), 5, info = lang); expect_equal(sum(abs(p$y - y) < 3 & p$text == "0.8-1.2"), 2, info = lang)
    expect_gte(min(p$height[p$text == ">10000"]), 7)                                                                     #not shrunk (about 7 pt high at 10 pt)
  }
  #Many peaks: the specification row stays with the last peaks, on the last page
  n <- 40; tpl <- I$tpl; r <- tpl$results; r <- r[rep(seq_len(nrow(r)), length.out = n), ]; r$peak <- seq_len(n); rownames(r) <- NULL; tpl$results <- r
  f <- rep_render(tpl = tpl, cplot = I$plot, pnms = paste0(rep_len(rep_long, n), " #", seq_len(n)), add_pnums = FALSE, mets = rep_all7[1:5],
                  spec = rep_spec7[1:5])
  skip_if_not_installed("pdftools")
  tx <- rep_text(f); np <- length(tx)
  expect_gt(np, 1); expect_match(tx[np], "Specification", fixed = TRUE); expect_match(tx[np], paste0("#", n), fixed = TRUE)
  expect_false(any(grepl("Specification", tx[-np], fixed = TRUE)))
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
  ticked <- vapply(rep_app7, function(m) isTRUE(cfg$rpr[[paste0("metric_", m)]]), logical(1))
  expect_identical(names(ticked)[ticked], "USP")
  expect_true(all(vapply(rep_app7, function(m) identical(cfg$rpr[[paste0("spec_", m)]], ""), logical(1))))   #no specification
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
  e$update_rpr_inputs(NULL, list(lcqc_version = "1.2.0", rpr = list(metric_USP = FALSE, metric_TAN = TRUE)), NULL)
  expect_false(e$upd[["rep-metric_USP"]]); expect_true(e$upd[["rep-metric_TAN"]]); expect_false(e$upd[["rep-metric_AH"]])
  e$update_perf_inputs(NULL, list(perf = list(tplate = list(len = list(value = 100)))), NULL)
  expect_setequal(unlist(e$upd[["performance-tplate_method"]]), c("USP", "TAN", "S5", "AH", "EMG"))
})

test_that("Any number of plate metrics can be ticked: none is unticked, no warning, and the report shows them all (app)", {
  e <- rep_app_env(); dir <- e$dir
  I <- rep_inputs(); det <- I$det
  skip_if(length(I$resolved) < 2, "too few resolved peaks"); pk <- utils::head(I$resolved, 4)
  e$unticked <- character(0)
  e$updateCheckboxInput <- function(session, inputId, label = NULL, value = NULL, ...) { if (isFALSE(value)) e$unticked <- c(e$unticked, inputId); invisible() }
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = TRUE, outputs = I$asym),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl))
  d <- tempfile("rep_"); dir.create(d)
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  rep_q(shiny::testServer(e$report_server, args = list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x)), {
    #the boxes start as the defaults: USP alone
    session$flushReact()
    expect_match(paste(as.character(output$metric_USP_ui$html), collapse = ""), "checked", fixed = TRUE)
    for (m in c("TAN", "AH", "S5", "EMG")) expect_false(grepl("checked", paste(as.character(output[[paste0("metric_", m, "_ui")]]$html), collapse = ""), fixed = TRUE))
    l <- list(which_chart = "Peak Integration", peak_indices = paste(pk, collapse = ","), pnms = "", pconcs = "", tpars_unitc = "ppm",
              add_addmets = FALSE, add_tpa = FALSE, asprat = 0.4, asprat_tpa = 0.55, fontsize = 10, expath = d)
    for (t in c("dnum", "oper", "sn", "pn", "desc", "bn", "mp", "sp", "bp", "flow", "temp", "inj")) l[[paste0("tpars_", t)]] <- ""
    for (m in rep_app7) { l[[paste0("metric_", m)]] <- FALSE; l[[paste0("spec_", m)]] <- "" }
    do.call(session$setInputs, l)
    #tick the plate metrics one after the other, and the symmetry metrics, each with a specification
    for (m in rep_app7) {
      do.call(session$setInputs, setNames(list(TRUE), paste0("metric_", m)))
      do.call(session$setInputs, setNames(list(rep_spec_app7[[m]]), paste0("spec_", m)))
    }
    session$flushReact()
    expect_identical(e$unticked[grepl("^metric_", e$unticked)], character(0))
    expect_false(any(grepl("Maximum|at most", e$notes)))
    expect_identical(selected_metrics(), rep_app7)
    expect_identical(names(metrics_spec()), rep_app7)
    session$setInputs(generate_report = 1L)
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- gsub("[[:space:]]+", " ", paste(pdftools::pdf_text(f[1]), collapse = " "))
    for (m in c("(USP)", "(tangent)", "(AH)", "(S5)", "(EMG)", "Specification")) expect_match(tx, m, fixed = TRUE)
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

test_that("the S/N, N/m (USP) and RRT metrics are reported with their notes, and only when chosen", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device")
  I <- rep_inputs(); skip_if(length(I$resolved) < 3, "too few resolved peaks")
  pk <- utils::head(I$resolved, 3)
  rrt <- rep_q(chrom_retf(I$det, t0_mode = "manual", t0 = 1, ref = pk[2]))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, det = I$det, rrt = rrt, which_pks = pk, mets = c("USP", "SN", "NM", "RRT"),
                  spec = list(SN = ">10", RRT = "0.9-1.1"))
  expect_true(file.exists(f))
  #(without a column length the plates per metre are empty, with a note; without 'det' or 'rrt' S/N and RRT are left out)
  tpl0 <- rep_q(chrom_tplate(I$det, method = "USP"))
  f2 <- rep_render(tpl = tpl0, cplot = I$plot, which_pks = pk, mets = c("USP", "SN", "NM", "RRT"), addpars = list(nametag = "Peak"))
  expect_true(file.exists(f2))
  expect_error(rep_render(tpl = tpl0, cplot = I$plot, which_pks = pk, mets = "NM"), class = "lcqc_report_no_metrics")
  expect_error(rep_render(tpl = I$tpl, cplot = I$plot, det = 1, which_pks = pk, mets = "SN"), "output of 'chrom_detect'")
  skip_if_not_installed("pdftools")
  tx <- gsub("[[:space:]]+", " ", rep_text(f)[1])
  for (s in c("S/N", "/m (USP)", "RRT", "S/N = 2H/h; h measured on the sample, outside the peaks (no blank injection)",
              paste0("RRT = tR/tR(st); reference peak: Peak ", pk[2]), ">10", "0.9-1.1", "1.000"))
    expect_match(tx, s, fixed = TRUE)
  nm <- 1000/I$tpl$results$HETP_USP[match(pk, I$tpl$results$peak)]
  expect_match(tx, format(round(nm[1]), big.mark = ",", trim = TRUE), fixed = TRUE)
  sn <- I$det$results$Peak_Extents$sn_ratio[pk]
  expect_match(tx, formatC(sn[1], format = "f", digits = 1), fixed = TRUE)
  tx2 <- gsub("[[:space:]]+", " ", rep_text(f2)[1])
  expect_match(tx2, "N/m (USP) not calculated: it needs the column length and the USP plate number.", fixed = TRUE)
  expect_false(any(vapply(c("S/N", "RRT"), grepl, logical(1), x = tx2, fixed = TRUE)))
  #a note given by the caller replaces the automatic one
  f3 <- rep_render(tpl = I$tpl, cplot = I$plot, det = I$det, which_pks = pk, mets = c("USP", "SN"),
                   addpars = list(nametag = "Peak", sn_note = "S/N note from the caller"))
  expect_match(gsub("[[:space:]]+", " ", rep_text(f3)[1]), "S/N note from the caller", fixed = TRUE)
})

test_that("the S/N note names the noise window of a blank injection", {
  skip_on_cran(); skip_if_not(capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  I <- rep_inputs(); skip_if(length(I$resolved) < 2, "too few resolved peaks")
  d <- lcqc::simlc1
  set.seed(3); bl <- data.frame(d[[1]], stats::rnorm(nrow(d), 0, 0.05)); colnames(bl) <- colnames(d)[1:2]
  det_b <- rep_q(chrom_detect(d, vars = colnames(d)[1:2], blank = bl, sn_win = 6))
  f <- rep_render(tpl = I$tpl, cplot = I$plot, det = det_b, which_pks = utils::head(I$resolved, 2), mets = c("USP", "SN"))
  expect_match(gsub("[[:space:]]+", " ", rep_text(f)[1]), "h measured on the blank injection over 6 \u00d7 W\u00bd", fixed = TRUE)
  ru <- lcqc:::.rpt_labels("ru"); tr <- lcqc:::.rpt_labels("tr")
  for (k in c("sn_blank", "sn_sample", "nm_nolen", "rrt_ref")) { expect_true(nzchar(ru[[k]])); expect_true(nzchar(tr[[k]])) }
  expect_match(sprintf(ru[["sn_blank"]], "5"), "5 \u00d7 W\u00bd", fixed = TRUE)
})

test_that("S/N, N/m and RRT: the report shows them with their notes; without a reference peak the RRT is left out with a message (app)", {
  e <- rep_app_env(); dir <- e$dir
  I <- rep_inputs(); det <- I$det
  skip_if(length(I$resolved) < 3, "too few resolved peaks"); pk <- utils::head(I$resolved, 3)
  retf <- rep_q(chrom_retf(det, t0_mode = "manual", t0 = 1, ref = pk[2]))
  sync <- shiny::reactiveValues(infile = shiny::reactiveValues(completed = TRUE),
    peak_detection = shiny::reactiveValues(outputs = det, completed = TRUE, excluded_peaks = integer(0)),
    integration = shiny::reactiveValues(outputs = list(plot = I$plot, integ_res = data.frame(peak = det$results$Peak_Extents$peak)), completed = TRUE),
    deconvolution = shiny::reactiveValues(completed = FALSE), symmetry = shiny::reactiveValues(completed = TRUE, outputs = I$asym),
    metrics = shiny::reactiveValues(completed = TRUE, tplate_outputs = I$tpl, retf_outputs = retf))
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  d <- tempfile("rep_"); dir.create(d)
  args <- list(sync = sync, config = cfg, i18n = list(t = function(x, ...) x))
  rep_q(shiny::testServer(e$report_server, args = args, {
    session$flushReact()
    # off by default, with their descriptions
    for (m in c("SN", "NM", "RRT")) expect_false(grepl("checked", paste(as.character(output[[paste0("metric_", m, "_ui")]]$html), collapse = ""), fixed = TRUE))
    expect_match(paste(as.character(output$metric_SN_ui$html), collapse = ""), "S/N = 2H/h", fixed = TRUE)
    expect_match(paste(as.character(output$metric_NM_ui$html), collapse = ""), "1000 / HETP", fixed = TRUE)
    expect_match(paste(as.character(output$metric_RRT_ui$html), collapse = ""), "rG = tR / tRst", fixed = TRUE)
    l <- list(which_chart = "Peak Integration", peak_indices = paste(pk, collapse = ","), pnms = "", pconcs = "", tpars_unitc = "ppm",
              add_addmets = FALSE, add_tpa = FALSE, asprat = 0.4, asprat_tpa = 0.55, fontsize = 10, expath = d)
    for (t in c("dnum", "oper", "sn", "pn", "desc", "bn", "mp", "sp", "bp", "flow", "temp", "inj")) l[[paste0("tpars_", t)]] <- ""
    for (m in rep_app7) { l[[paste0("metric_", m)]] <- m == "USP"; l[[paste0("spec_", m)]] <- "" }
    l$metric_SN <- l$metric_NM <- l$metric_RRT <- TRUE
    l$spec_SN <- ">10"; l$spec_NM <- ">50000"; l$spec_RRT <- "0.9-1.1"
    do.call(session$setInputs, l)
    expect_identical(selected_metrics(), c("USP", "SN", "NM", "RRT"))
    expect_identical(metrics_spec()$RRT, rep("0.9-1.1", 3))
    expect_match(paste(as.character(output$rrt_note_ui$html), collapse = ""), paste("peak", pk[2]), fixed = TRUE)
    expect_identical(sn_note_text(), "S/N = 2H/h; h measured on the sample, outside the peaks (no blank injection)")
    session$setInputs(generate_report = 1L)
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- gsub("[[:space:]]+", " ", paste(pdftools::pdf_text(f[1]), collapse = " "))
    for (s in c("S/N", "(USP)", "RRT", "h measured on the sample", "reference peak", ">50000", "0.9-1.1", "1.000")) expect_match(tx, s, fixed = TRUE)
    #the values: S/N of the peak table, plates per metre = 1000/HETP of the USP plates, rG of the retention factors
    sn <- det$results$Peak_Extents$sn_ratio[match(pk, det$results$Peak_Extents$peak)]
    expect_match(tx, formatC(sn[1], format = "f", digits = 1), fixed = TRUE)
    nm <- 1000 / I$tpl$results$HETP_USP[match(pk, I$tpl$results$peak)]
    expect_match(tx, format(round(nm[1]), big.mark = ",", trim = TRUE), fixed = TRUE)
    unlink(f)
    #without a reference peak, the RRT is left out with a message saying where to choose it
    sync$metrics$retf_outputs <- rep_q(chrom_retf(det, t0_mode = "manual", t0 = 1))
    session$flushReact()
    expect_match(paste(as.character(output$rrt_note_ui$html), collapse = ""), "needs a reference peak", fixed = TRUE)
    e$notes <- character(0)
    session$setInputs(generate_report = 2L)
    expect_true(any(grepl("The RRT needs a reference peak", e$notes, fixed = TRUE)))
    f <- list.files(d, full.names = TRUE); expect_length(f, 1)
    tx <- gsub("[[:space:]]+", " ", paste(pdftools::pdf_text(f[1]), collapse = " "))
    expect_false(grepl("RRT", tx, fixed = TRUE)); expect_match(tx, "S/N", fixed = TRUE)
  }))
  #the note on a blank injection names the noise window
  det_b <- det; det_b$results$information <- paste(det$results$information, "S/N ratios were calculated as 2H/h (H: peak height; h: noise), with h the peak-to-peak range of the blank injection over 5 widths at half height centred on each peak (USP <621>, Ph. Eur. 2.2.46).", sep = "\n")
  shiny::isolate(sync$peak_detection$outputs <- det_b)
  rep_q(shiny::testServer(e$report_server, args = args, {
    expect_identical(sn_note_text(), "S/N = 2H/h; h measured on the blank injection over 5 × W½")
  }))
})
