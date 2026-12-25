#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#EQUIVALENCE OF THE HEADLESS ENGINE AND THE APP (design/phase3_certificates_spec.md 3.3, WP2 acceptance). For every
#reference chromatogram (the examples of inst/extdata, the binary and netCDF synthetic files, the Phase 2 example
#analysis, the Phase 3 synthetic test mixes and the four argument-fixture cases of stage B) the tabs 1-8 of the app,
#driven through their buttons by the app harness (helper-app-harness.R), and lcqc_process() on the same settings
#must give the same results: the same lcqc_results_digest(), the same peak table and results within 1e-12, the same
#chromatogram and the same result table of every step. A step the app cannot do (a file it cannot read with the
#settings, a refusal) must be one the engine cannot do either. Any later change to a tab or a builder that breaks
#this fails the suite.
#
#About 10 s per file for the app and 0.3-3 s for the engine (the long GC run exgc_shim1.txt: about 80 s together), so
#the file runs with LCQC_FULL_TESTS=true only. LCQC_EQUIV_FILES (a regular expression) runs only the cases whose name
#matches it.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

skip_on_cran()
skip_unless_full_tests()
skip_if_not_installed("shinyhelper")
skip_if_not_installed("plotly")

equiv_selected <- function(name) {
  pat <- Sys.getenv("LCQC_EQUIV_FILES")
  !nzchar(pat) || grepl(pat, name)
}

#The steps of the comparison: every step but deconvolution (minutes per file, and not in the results bundle); one case
#below adds it
equiv_steps <- setdiff(app_harness_steps, "dconv")

#The results table of a step's output, as the bundle reads it (the deconvolution's integration table)
equiv_table <- function(step, x) {
  if (is.null(x)) return(NULL)
  if (step == "detect") return(x$results$Peak_Extents)
  if (step == "integ" || step == "dconv") return(x$integ_res)
  if (step %in% c("baseline", "smooth")) return(x)
  lcqc:::.lcqc_results_df(x)
}

#Runs the app and the engine on one case and compares them
expect_engine_equals_app <- function(file, settings, blank = NULL, steps = equiv_steps, label = basename(file)) {
  app <- app_harness_run(file, settings, blank = blank, steps = steps)
  eng <- lcqc_process(file, settings, blank = blank, steps = steps)
  fatal <- intersect(paste0("error:", c("read", "baseline", "smooth", "detect", "integ")), eng$flags)
  if (length(fatal)) {
    #(the app has no result from that step on either)
    step <- sub("^error:", "", fatal[1])
    app_out <- if (step == "read") app$chrom else app$outputs[[step]]
    expect_null(app_out, label = paste(label, "- app result of the step the engine failed at:", step))
    return(invisible(list(app = app, engine = eng, equal = paste("both failed at", step))))
  }
  expect_identical(eng$results_digest, app$digest, label = paste(label, "- results digest"))
  expect_equal(eng$summary$peaks, app$summary$peaks, tolerance = 1e-12, label = paste(label, "- peak table"))
  expect_equal(eng$summary$results, app$summary$results, tolerance = 1e-12, label = paste(label, "- results"))
  expect_equal(eng$chrom, app$chrom, tolerance = 1e-12, label = paste(label, "- chromatogram"))
  for (st in c("baseline", "smooth", steps)) {
    a <- equiv_table(st, app$outputs[[st]])
    b <- equiv_table(st, eng$outputs[[st]])
    if (is.data.frame(a)) rownames(a) <- NULL
    if (is.data.frame(b)) rownames(b) <- NULL
    expect_equal(b, a, tolerance = 1e-12, label = paste(label, "- result of step", st))
  }
  invisible(list(app = app, engine = eng, equal = identical(eng$results_digest, app$digest)))
}

ext <- function(f) system.file("extdata", f, package = "lcqc")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The bundled examples (default settings), the binary and netCDF synthetic files
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

refs <- c("example.csv", sprintf("exlc%d.csv", 1:11), sprintf("simlc%d.csv", 1:7),
          sprintf("exlc_shim%d.txt", 1:4), "exgc_shim1.txt", sprintf("exgcms_shim%d.txt", 1:4),
          "synthetic_andi.cdf", "synthetic_fid.gcd", "synthetic_ms.qgd", "synthetic_pda.lcd", "synthetic_delim.csv")

for (ref in refs) {
  if (!equiv_selected(ref)) next
  local({
    f <- ext(ref)
    test_that(paste("engine == app on", ref, "(default settings)"), {
      skip_if(!nzchar(f), "example file missing")
      s <- app_harness_settings(f)
      if (ref == "synthetic_delim.csv") {
        #(semicolons and decimal commas: the settings the app's read error asks for)
        s$dimp$csvSep$selected <- ";"
        s$dimp$csvDecsep$selected <- ","
      }
      expect_engine_equals_app(f, s, label = ref)
    })
  })
}

test_that("a file the settings cannot read fails at the same step in the app and the engine", {
  skip_if(!equiv_selected("synthetic_delim.csv"), "not selected")
  f <- ext("synthetic_delim.csv")
  r <- expect_engine_equals_app(f, app_harness_settings(f), label = "synthetic_delim.csv (comma settings)")
  expect_true("error:read" %in% r$engine$flags)
  expect_true(any(grepl("could not be read", r$app$notes)))
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The four cases of the argument fixtures (stage B): settings away from the defaults, a blank, Target mode, a method
#file of LCQC 1.0.0
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

fx <- function(f) test_path("fixtures", "engine", f)
cases <- list(
  csv_default = list(file = ext("exlc1.csv")),
  shim_window = list(file = ext("exlc_shim1.txt")),
  csv_seconds_target = list(file = fx("case_seconds_sample.csv"), blank = fx("case_seconds_blank.csv")),
  lcd_legacy = list(file = ext("synthetic_pda.lcd"))
)
for (nm in names(cases)) {
  if (!equiv_selected(nm)) next
  local({
    cs <- cases[[nm]]
    name <- nm
    test_that(paste("engine == app on the fixture case", name), {
      s <- jsonlite::read_json(fx(paste0("case_", name, ".json")))
      expect_engine_equals_app(cs$file, s, blank = cs$blank, label = name)
    })
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The Phase 2 example analysis (its own file and settings) and the Phase 3 synthetic test mixes
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

test_that("engine == app on the chromatogram and settings of the Phase 2 example analysis", {
  skip_if(!equiv_selected("example-1.3.0"), "not selected")
  a <- lcqc_analysis_file_read(test_path("fixtures", "db", "example-1.3.0.lcqc"))
  files <- Filter(function(x) is.list(x) && is.raw(x$bytes), a$content$state[["infile.files"]])
  expect_gte(length(files), 1L)
  d <- withr::local_tempdir()
  f <- file.path(d, files[[1]]$name)
  writeBin(files[[1]]$bytes, f)
  expect_engine_equals_app(f, app_harness_settings(f, a$content$settings), label = "example-1.3.0.lcqc")
})

test_that("engine == app on the Phase 3 synthetic test mixes (plain, impurity, split peak)", {
  skip_if(!equiv_selected("testmix"), "not selected")
  for (v in list(list(), list(impurity = TRUE, shift = 0.01), list(split = TRUE))) {
    f <- do.call(fake_testmix, c(list(serial = "C-001"), v))
    expect_engine_equals_app(f, app_harness_settings(f), label = paste("test mix", paste(names(v), collapse = "+")))
  }
})

test_that("engine == app on an edited file: the same edit log in tab 4 and in lcqc_process(peak_edits =)", {
  skip_if(!equiv_selected("edited"), "not selected")
  f <- fake_testmix(serial = "C-001", split = TRUE)
  s <- app_harness_settings(f)
  pe <- lcqc_process(f, s, steps = "detect")$outputs$detect$results$Peak_Extents
  expect_gte(nrow(pe), 2L)
  #(the last peak deleted and the split naphthalene merged back into one peak)
  nap <- which(abs(pe$rt_finmax - 6) < 0.2)
  ed <- data.frame(action = "delete", rt_apex = pe$rt_finmax[nrow(pe)], how = NA_character_)
  if (length(nap) >= 2L && pe$pk_ht[nap[2]] < pe$pk_ht[nap[1]]) {
    ed <- rbind(ed, data.frame(action = "merge", rt_apex = pe$rt_finmax[nap[2]], how = "left"))
  }
  lg <- lcqc_peak_edits(ed)
  #(Apply in tab 4 then the buttons; tab 8's lists of every peak and of neighbouring pairs are filled again from the
  #edited peaks, as the engine pairs them: the merged peak with its new neighbour)
  app <- app_harness_run(f, s, steps = equiv_steps, peak_edits = lg)
  eng <- lcqc_process(f, s, steps = equiv_steps, peak_edits = lg)
  expect_identical(eng$results_digest, app$digest)
  expect_equal(eng$summary$peaks, app$summary$peaks, tolerance = 1e-12)
  expect_equal(eng$summary$results, app$summary$results, tolerance = 1e-12)
  for (st in c("baseline", "smooth", equiv_steps)) {
    a <- equiv_table(st, app$outputs[[st]])
    b <- equiv_table(st, eng$outputs[[st]])
    if (is.data.frame(a)) rownames(a) <- NULL
    if (is.data.frame(b)) rownames(b) <- NULL
    expect_equal(b, a, tolerance = 1e-12, label = paste("edited test mix - result of step", st))
  }
  plain <- lcqc_process(f, s, steps = equiv_steps)
  expect_false(identical(eng$results_digest, plain$results_digest))
  expect_lt(nrow(eng$summary$peaks), nrow(plain$summary$peaks))
})

test_that("engine == app with deconvolution (a fused pair)", {
  skip_if(!equiv_selected("dconv"), "not selected")
  f <- fx("case_seconds_sample.csv")
  r <- expect_engine_equals_app(f, app_harness_settings(f), steps = c("detect", "integ", "dconv", "psym", "tplate"),
                                label = "deconvolution")
  expect_false(is.null(r$engine$outputs$dconv))
})
