#Generator of the analysis fixtures of the database tests (design/phase2_database_spec.md, section 7, critique 23).
#Run by hand from the package root, never by the test suite:
#
#  Rscript tests/testthat/fixtures/db/make_example.R            # without a browser (what made the shipped fixtures)
#  Rscript tests/testthat/fixtures/db/make_example.R --browser  # through the real app (needs Chrome and shinytest2)
#
#Outputs (names carry the LCQC version whose layout they hold):
#  example-1.3.0.lcqc  an analysis of the bundled example chromatogram (simlc1.csv, the app's default example) with
#                      content$results_bundle (files saved from LCQC 1.3.0)
#  example-1.2.0.lcqc  the same analysis in the layout of LCQC 1.2.x (no results bundle: the database reads it with
#                      lcqc_results_bundle_legacy())
#
#The fixtures shipped with the tests were made WITHOUT a browser: the steps are run with the chrom_* functions and the
#content is assembled in the state layout the app writes (fake_content() in tests/testthat/helper-db.R, which mirrors
#utils/session_state.R and the tabs' lcqc_state_register() / sync keys), then written with lcqc_analysis_file_write().
#test-analysis-file.R checks that the app still writes that layout. The --browser variant drives the app through tabs
#1-9 with shinytest2 and downloads the analysis through Save/load; use it to confirm the layout against the real app
#when the state layout changes (then extend lcqc_results_bundle_legacy() if old files are affected).

args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(".", winslash = "/")
if (!file.exists(file.path(root, "DESCRIPTION"))) stop("Run this script from the package root.")
out_dir <- file.path(root, "tests", "testthat", "fixtures", "db")
suppressMessages(pkgload::load_all(root, quiet = TRUE))

make_without_browser <- function() {
  library(testthat)
  source(file.path(root, "tests", "testthat", "helper-db.R"), local = TRUE)
  raw <- readBin(system.file("extdata", "simlc1.csv", package = "lcqc"), "raw", 1e7)
  when <- as.POSIXct("2026-12-20 10:41:00", tz = "Europe/Istanbul")
  for (v in c("1.3.0", "1.2.0")) {
    f <- file.path(out_dir, paste0("example-", v, ".lcqc"))
    fake_lcqc(raw = raw, version = v, bundle = (v == "1.3.0"), file = f, saved_at = when, file_name = "simlc1.csv")
    cat("written:", f, "(", file.size(f), "bytes )\n")
  }
}

make_with_browser <- function() {
  if (!requireNamespace("shinytest2", quietly = TRUE)) stop("This needs shinytest2 (and Chrome).")
  app <- shinytest2::AppDriver$new(file.path(root, "inst", "shiny-app"), name = "make-example", height = 1000,
                                   width = 1400, load_timeout = 60000, timeout = 60000)
  on.exit(app$stop(), add = TRUE)
  step <- function(tab, ...) {
    app$set_inputs(main_tabs = tab, wait_ = FALSE)
    if (length(list(...))) app$set_inputs(...)
    app$wait_for_idle(2000)
  }
  #1. the default example (CSV File, simlc1.csv)
  step("dimp")
  app$click("infile-load_example")
  app$wait_for_idle(3000)
  #2.-5. baseline, smoothing, peak detection, integration with the default settings
  step("bline"); app$click("baseline-calculate_baseline"); app$wait_for_idle(3000)
  step("smooth"); app$click("smoothing-apply_smoothing"); app$wait_for_idle(3000)
  step("pdet"); app$click("peak_detect-apply_peak_detection"); app$wait_for_idle(5000)
  step("integ"); app$wait_for_idle(5000)
  #7. symmetry, 8. metrics (column 150 x 4.6 mm, 5 um, 1 mL/min, dead time 1 min)
  step("psym"); app$click("symmetry-calculate_symmetry"); app$wait_for_idle(5000)
  step("perf", `performance-tplate_len` = 150, `performance-tplate_dp` = 5, `performance-addmets_len` = 150,
       `performance-addmets_id` = 4.6, `performance-addmets_flow` = 1)
  for (b in c("apply_tplate", "apply_resolution", "apply_separation_factor", "apply_pv", "apply_retention_factor",
              "apply_addmets")) {
    try(app$click(paste0("performance-", b)), silent = TRUE)
    app$wait_for_idle(3000)
  }
  #9. report fields
  step("rpr", `rep-tpars_temp` = "30", `rep-tpars_bp` = "126", `rep-tpars_mp` = "Methanol/water 70:30")
  #Save/load: download the complete analysis
  f <- app$get_download("settings-download_analysis")
  v <- lcqc_analysis_file_read(f)$header$lcqc_version
  dest <- file.path(out_dir, paste0("example-", v, ".lcqc"))
  file.copy(f, dest, overwrite = TRUE)
  cat("written:", dest, "\n")
}

if ("--browser" %in% args) make_with_browser() else make_without_browser()
