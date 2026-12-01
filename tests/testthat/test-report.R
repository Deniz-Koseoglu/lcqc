# The column performance report (lcqc_render, default engine: drawn directly in R):
# - renders with few and with many peaks (the results table continues on the following pages);
# - renders when peaks have no plate number or no symmetry result (missing values);
# - adds the TPA plots when they exist and warns (without failing) when they do not;
# - writes nothing into the package folder and leaves no half-written file behind.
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
        resolved = resolved, plot = ints$plot,
        tpl = rep_q(chrom_tplate(det, method = c("EP", "AH", "S5", "EMG"), pa = ints$integ_res$pa, len = 250, dp = 5, t0 = 1, t0_mode = "manual")),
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
