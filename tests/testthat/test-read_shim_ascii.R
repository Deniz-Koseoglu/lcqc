#Shimadzu ASCII exports read by read_shim(): number of data points, 2D detector channels, trange, decimal commas,
#empty peak tables, ANSI text, padded exports, chromatogram names, and the bundled datasets made from the
#exports in inst/extdata. All exports below are synthetic; every value in them is made up.

skip_unless_full_tests()

quiet_rs <- function(...) {
  r <- NULL
  invisible(utils::capture.output(r <- suppressWarnings(read_shim(...))))
  r
}
write_export <- function(lines, sep = "\t", eol = "\n") {
  f <- tempfile(fileext = ".txt")
  con <- file(f, "wb")
  writeBin(charToRaw(paste0(paste(gsub("\t", sep, lines, fixed = TRUE), collapse = eol), eol)), con)
  close(con)
  f
}
data_lines <- function(t, y) paste(sprintf("%.5f", t), y, sep = "\t")
chrom_section <- function(head, pts_first = TRUE, t, y, extra = character()) {
  pts <- paste0("# of Points\t", length(t))
  c(head, if(pts_first) c(pts, "Interval(msec)\t600") else c("Interval(msec)\t600", pts),
    sprintf("Start Time(min)\t%.3f", min(t)), sprintf("End Time(min)\t%.3f", max(t)), extra,
    "R.Time (min)\tIntensity", data_lines(t, y), "")
}
lc_header <- c("[Header]", "Application Name\tLabSolutions", "Version\t9.99", "Data File Name\tC:\\Data\\synthetic_lc.lcd",
               "Output Date\t01/01/2001", "Output Time\t00:00:00", "", "[File Information]", "Type\tData File", "",
               "[Sample Information]", "Sample Name\tsynthetic", "Sample ID\tS-0", "", "[Configuration]",
               "Instrument Name\tSynthetic", "# of Detectors\t2", "")
ptab_head <- "Peak#\tR.Time\tI.Time\tF.Time\tArea\tHeight\tA/H\tConc.\tMark\tID#\tName"
t5 <- seq(0, 0.04, by = 0.01)

#LC export: a 2D detector channel (first point at 0 min repeats the first acquired value) and a PDA channel, both
#at 254 nm; the PDA peak table has no peaks, the PDA-Ch2 channel is at 280 nm
lc_lines <- c(lc_header,
              "[Peak Table(Detector A)]", "# of Peaks\t1", ptab_head, "1\t0.020\t0.010\t0.030\t100\t50\t2.000\t0.000\t   \t\t", "",
              "[Peak Table(PDA-Ch1)]", "# of Peaks\t0", "",
              "[Peak Table(PDA-Ch2)]", "# of Peaks\t2", ptab_head, "1\t0.010\t0.005\t0.015\t30\t10\t3.000\t0.000\t   \t\t",
              "2\t0.030\t0.025\t0.035\t70\t20\t3.500\t0.000\t   \t\t", "",
              chrom_section("[LC Chromatogram(Detector A-Ch1)]", FALSE, t5, c(7, 7, 50, 9, 8),
                            c("Intensity Units\tuV", "Intensity Multiplier\t1", "Wavelength(nm)\t254")),
              chrom_section("[PDA Multi Chromatogram(Ch1)]", TRUE, t5, c(1, 2, 30, 4, 5),
                            c("Intensity Units\tmAU", "Wavelength(nm)\t254", "Bandwidth(nm)\t4")),
              chrom_section("[PDA Multi Chromatogram(Ch2)]", TRUE, t5, c(3, 6, 60, 8, 10),
                            c("Intensity Units\tmAU", "Wavelength(nm)\t280", "Bandwidth(nm)\t4")))

fid_lines <- c(sub("synthetic_lc.lcd", "synthetic_fid.gcd", lc_header, fixed = TRUE),
               "[Peak Table(Ch1)]", "# of Peaks\t1", ptab_head, "1\t0.002\t0.001\t0.003\t100\t50\t2.000\t0.000\t   \t\t", "",
               chrom_section("[Chromatogram (Ch1)]", FALSE, c(0.0005, 0.0012, 0.0018, 0.0025, 0.0032), c(6, 6, 9, 7, 6)),
               "[Fraction Collection Report]", "# of Fractions\t0", "")

ms_section <- function(ion, y) {
  t <- seq(2.5, 2.54, by = 0.01)
  c("[MS Chromatogram]", paste0("m/z\t1-1 ", ion), "Event Time(msec)\t300", "# of Points\t5", "Start Time(min)\t2.500",
    "End Time(min)\t2.540", "Ret.Time\tAbsolute Intensity\tRelative Intensity",
    paste(sprintf("%.3f", t), y, sprintf("%.2f", 100 * y / max(y)), sep = "\t"), "")
}
ms_header <- c("[Header]", "Data File Name\tC:\\Data\\synthetic_ms.qgd", "Output Date\t01/01/2001", "Output Time\t00:00:00", "",
               "[File Information]", "Type\tData File", "")
ms_ptab <- c("[MC Peak Table]", "# of Peaks\t2", "Mass\tTIC",
             "Peak#\tRet.Time\tProc.From\tProc.To\tMass\tArea\tHeight\tA/H\tConc.\tMark\tName\tRet. Index\tArea%\tHeight%\tSI\tCAS #",
             "1\t2.510\t2.505\t2.515\tTIC\t1000\t500\t2.00\t50.00\t   \tCompound A\t\t50.00\t50.00\t90\t1-11-1",
             "2\t2.530\t2.525\t2.535\tTIC\t1000\t500\t2.00\t50.00\t   \t\t\t50.00\t50.00\t0\t0-00-0", "")
ms_simtab <- c("[MS Similarity Search Results for Spectrum Process Table]", "# of Spectrum\t1",
               "Spectrum#\tHit #\tSI\tCAS #\tName\tMol.Weight\tMol.Form\tRetention Index",
               "1\t1\t90\t1 - 11 - 1\tCompound A $$ Synonym A\t100\tC1 H2\t", "")
tic_y <- c(100, 120, 400, 130, 110)
ms_lines <- c(ms_header, ms_ptab, ms_simtab, ms_section("TIC", tic_y), ms_section("TIC", tic_y), ms_section("93.00", c(5, 6, 40, 7, 5)))

#Data lines of every chromatogram section of an export, parsed independently of read_shim()
text_chroms <- function(lines, rx) {
  lapply(grep(rx, lines), function(i) {
    j <- i + 1
    while(!grepl("^(R\\.Time|Ret\\.Time)", lines[j])) j <- j + 1
    pts <- as.numeric(sub("^# of Points\t *", "", grep("^# of Points", lines[i:j], value = TRUE)))
    k <- seq(j + 1, length.out = pts)
    unname(do.call(rbind, lapply(strsplit(lines[k], "\t", fixed = TRUE), as.numeric)))
  })
}
same_values <- function(df, m) is.data.frame(df) && identical(dim(unname(as.matrix(df))), dim(m)) && all(unname(as.matrix(df)) == m)

test_that("Every chromatogram section gives exactly its '# of Points' data points, first point included (V51)", {
  for(k in list(list(lc_lines, "lc", "\\[LC Chromatogram|\\[PDA Multi"), list(fid_lines, "fid", "\\[Chromatogram"),
                list(ms_lines, "gcms", "\\[MS Chromatogram"))) {
    r <- quiet_rs(write_export(k[[1]]), mode = k[[2]])
    ref <- text_chroms(k[[1]], k[[3]])
    expect_true(length(r$chromatogram) >= 1)
    for(d in r$chromatogram) {
      expect_true(any(vapply(ref, function(m) same_values(d, m), logical(1))), info = k[[2]])
      expect_identical(rownames(d), as.character(seq_len(nrow(d))))
    }
  }
  #Bundled exports: rows = '# of Points' of each section, the first data line included
  for(k in list(c("exgc_shim1.txt", "fid", "\\[Chromatogram"), c("exlc_shim1.txt", "lc", "\\[PDA Multi"),
                c("exgcms_shim1.txt", "gcms", "\\[MS Chromatogram"))) {
    f <- system.file("extdata", k[1], package = "lcqc")
    skip_if(!nzchar(f), "Bundled example exports not installed.")
    L <- readLines(f, warn = FALSE)
    r <- quiet_rs(f, mode = k[2], ptable = FALSE, simtable = FALSE, metadata = FALSE)
    i <- grep(k[3], L)[1]
    j <- i + 1
    while(!grepl("^(R\\.Time|Ret\\.Time)", L[j])) j <- j + 1
    pts <- as.numeric(sub("^# of Points\t *", "", grep("^# of Points", L[i:j], value = TRUE)))
    d <- r$chromatogram[[1]]
    expect_equal(nrow(d), pts, info = k[1])
    expect_equal(unname(unlist(d[1, ])), as.numeric(strsplit(L[j + 1], "\t", fixed = TRUE)[[1]]), info = k[1])
  }
})

test_that("2D detector channels keep the export's first point at 0 min; same-name chromatograms stay apart (V53, V57)", {
  r <- quiet_rs(write_export(lc_lines), mode = "lc")
  expect_named(r$chromatogram, c("254 (Detector A-Ch1)", "254 (PDA-Ch1)", "280"))
  det <- r$chromatogram[["254 (Detector A-Ch1)"]]
  expect_equal(nrow(det), 5)
  expect_equal(det[[1]][1:2], c(0, 0.01))
  expect_equal(det[[2]][1:2], c(7, 7))
  expect_equal(r$chromatogram[["254 (PDA-Ch1)"]][[2]], c(1, 2, 30, 4, 5))
  #GC-MS: the repeated TIC section is dropped, the SIM channel kept
  r <- quiet_rs(write_export(ms_lines), mode = "gcms")
  expect_named(r$chromatogram, c("TIC", "93.00"))
  #GC-MS: two different TIC sections (e.g. two events) are both kept
  r <- quiet_rs(write_export(c(ms_header, ms_section("TIC", tic_y), sub("1-1 TIC", "2-1 TIC", ms_section("TIC", tic_y + 1)))),
                mode = "gcms", ptable = FALSE, simtable = FALSE)
  expect_named(r$chromatogram, c("TIC (1-1)", "TIC (2-1)"))
  #GC-FID: two channels
  fid2 <- c(fid_lines[seq_len(grep("^\\[Fraction", fid_lines) - 1)],
            chrom_section("[Chromatogram (Ch2)]", FALSE, c(0.0005, 0.0012, 0.0018, 0.0025, 0.0032), c(1, 1, 3, 1, 1)))
  r <- quiet_rs(write_export(fid2), mode = "fid")
  expect_named(r$chromatogram, c("Chromatogram (Ch1)", "Chromatogram (Ch2)"))
  expect_equal(r$chromatogram[[2]][[2]], c(1, 1, 3, 1, 1))
})

test_that("Chromatograms cut with trange are numbered from 1 (V54)", {
  f <- write_export(lc_lines)
  full <- quiet_rs(f, mode = "lc")
  cut <- quiet_rs(f, mode = "lc", trange = c(0.005, 0.035))
  for(k in names(full$chromatogram)) {
    d <- full$chromatogram[[k]][2:4, ]
    rownames(d) <- NULL
    expect_identical(cut$chromatogram[[k]], d)
  }
  expect_equal(nrow(quiet_rs(f, mode = "lc", trange = c(0, 0.02))$chromatogram[[1]]), 3)
})

test_that("Decimal-comma exports are read in every mode, with decsep = 'auto' or ',' (V55)", {
  comma <- function(l) gsub("([0-9])\\.([0-9])", "\\1,\\2", l)
  for(k in list(list(lc_lines, "lc"), list(fid_lines, "fid"), list(ms_lines, "gcms"))) {
    ref <- quiet_rs(write_export(k[[1]]), mode = k[[2]])
    for(ds in c("auto", ",")) {
      r <- quiet_rs(write_export(comma(k[[1]])), mode = k[[2]], decsep = ds)
      expect_identical(r$chromatogram, ref$chromatogram)
      expect_identical(r$ptable, ref$ptable)
      if(k[[2]] == "gcms") expect_identical(r$simtable, ref$simtable)
    }
  }
  #Comma-separated exports keep '.' as decimal separator with decsep = "auto"
  ref <- quiet_rs(write_export(lc_lines), mode = "lc")
  r <- quiet_rs(write_export(lc_lines, sep = ","), mode = "lc")
  expect_identical(r$chromatogram, ref$chromatogram)
  expect_identical(r$ptable, ref$ptable)
})

test_that("Exports that stopped read_shim() after the chromatogram step are read (V56)", {
  #Peak tables without peaks are left out; the others keep their wavelength in the name
  r <- quiet_rs(write_export(lc_lines), mode = "lc")
  expect_named(r$ptable, c("Peak Table(Detector A): 254 nm", "Peak Table(PDA-Ch2): 280 nm"))
  expect_equal(r$ptable[[2]]$Area_Percent, c(30, 70))
  #No peak table with peaks (LC), and an empty GC-MS peak table section
  nopk <- lc_lines[-c(grep("^\\[Peak Table\\(Detector", lc_lines) + 0:4, grep("^\\[Peak Table\\(PDA-Ch2", lc_lines) + 0:5)]
  r <- quiet_rs(write_export(nopk), mode = "lc")
  expect_identical(r$ptable, "No peak table was found.")
  expect_identical(r$pnames, "No peak table was found.")
  expect_length(r$chromatogram, 3)
  #(its only metadata section is [Header], whose lines are all kept)
  r <- quiet_rs(write_export(c(ms_header[1:5], "[MC Peak Table]", ms_section("TIC", tic_y))), mode = "gcms")
  expect_identical(r$ptable, "No peak table was found.")
  expect_named(r$chromatogram, "TIC")
  expect_identical(r$metadata[["Output Date"]], "01/01/2001")

  #ANSI text that is not valid UTF-8 (a byte 0xB1 in a compound name)
  b1 <- rawToChar(as.raw(0xB1))
  ansi <- gsub("Compound A", paste0("Compound A (", b1, ")"), ms_lines, fixed = TRUE, useBytes = TRUE)
  f <- tempfile(fileext = ".txt")
  writeLines(ansi, f, useBytes = TRUE)
  r <- NULL
  expect_no_error(invisible(utils::capture.output(r <- suppressWarnings(read_shim(f, mode = "gcms")))))
  if(isTRUE(l10n_info()[["UTF-8"]])) {
    nm <- paste0("Compound A (", iconv(b1, lcqc:::.ansi_encoding(), "UTF-8"), ")")
    expect_identical(enc2utf8(r$ptable[[1]]$Name[1]), enc2utf8(nm))
    expect_identical(enc2utf8(r$simtable$Name), enc2utf8(nm))
    expect_true(all(validUTF8(r$pnames)))
  }

  #Export re-saved by a spreadsheet program: every line padded with tabs to the same width, CRLF line ends
  nf <- lengths(regmatches(lc_lines, gregexpr("\t", lc_lines))) + 1
  padded <- paste0(lc_lines, strrep("\t", max(nf) + 3 - nf))
  expect_identical(quiet_rs(write_export(padded, eol = "\r\n"), mode = "lc"), quiet_rs(write_export(lc_lines), mode = "lc"))
})

test_that("Bundled datasets exgc1, exgc2 and exlc11 equal fresh read_shim() output of their source exports (V52)", {
  src <- list(exgc1 = c("exgcms_shim3.txt", "gcms", "TIC"), exgc2 = c("exgcms_shim1.txt", "gcms", "TIC"),
              exlc11 = c("exlc_shim1.txt", "lc", "254"))
  for(nm in names(src)) {
    f <- system.file("extdata", src[[nm]][1], package = "lcqc")
    skip_if(!nzchar(f), "Bundled example exports not installed.")
    d <- quiet_rs(f, mode = src[[nm]][2], ptable = FALSE, simtable = FALSE, metadata = FALSE)$chromatogram[[src[[nm]][3]]]
    expect_identical(getExportedValue("lcqc", nm), data.frame(Time = d[[1]], Signal = d[[2]]), info = nm)
  }
})

test_that("Real exports: every chromatogram has its '# of Points' rows (skipped without the data)", {
  d <- Sys.getenv("LCQC_TEST_EXPORTS", unset = file.path("..", "..", "..", "..", "..", "Reports"))
  d <- trimws(strsplit(d, ";", fixed = TRUE)[[1]])
  d <- d[nzchar(d) & dir.exists(d)]
  skip_if(!length(d), "No folder of Shimadzu ASCII exports (set LCQC_TEST_EXPORTS).")
  #(normalised: on Windows a long relative path can exceed the path length limit)
  fs <- list.files(normalizePath(d, winslash = "/"), pattern = "\\.txt$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  #(a file that cannot be opened, e.g. a path over the Windows limit of 260 characters, gives "" without a warning)
  first <- function(f) tryCatch(suppressWarnings(readLines(f, n = 1, warn = FALSE))[1], error = function(e) "")
  fs <- fs[vapply(fs, function(f) isTRUE(grepl("[Header]", first(f), fixed = TRUE, useBytes = TRUE)), logical(1))]
  skip_if(!length(fs), "No Shimadzu ASCII exports found.")
  fs <- fs[unique(round(seq(1, length(fs), length.out = min(40, length(fs)))))]
  for(f in fs) {
    mode <- lcqc:::.shim_ascii_mode(f)
    L <- readLines(f, warn = FALSE)
    rx <- c(gcms = "\\[MS Chromatogram\\]", fid = "\\[Chromatogram", lc = "\\[LC Chromatogram|\\[PDA Multi Chromatogram")[[mode]]
    pts <- vapply(grep(rx, L, useBytes = TRUE), function(i) {
      as.numeric(sub("^# of Points[\t,] *([0-9]+).*$", "\\1", grep("^# of Points", L[i + 1:3], value = TRUE, useBytes = TRUE)[1]))
    }, numeric(1))
    if(!length(pts)) next  #e.g. an export with only a 3D PDA section
    r <- quiet_rs(f, mode = mode, ptable = FALSE, simtable = FALSE, metadata = FALSE)
    expect_true(is.list(r$chromatogram), info = basename(f))
    for(x in r$chromatogram) expect_true(nrow(x) %in% pts, info = basename(f))
  }
})
#Regression tests for fix round 3, lane ASCII (R/readers_parsers.R, inst/extdata/exlc11.csv): roxygen comments
#inside read_shim(), the app's CSV copy of exlc11, LC detector channels without a wavelength, and truncated
#(cut short) Shimadzu ASCII exports. All exports are synthetic or are the example exports in inst/extdata.

a3_quiet <- function(...) {
  r <- NULL
  invisible(utils::capture.output(r <- suppressWarnings(read_shim(...))))
  r
}
a3_write <- function(lines, eol = "\n") {
  f <- tempfile(fileext = ".txt")
  con <- file(f, "wb")
  writeBin(charToRaw(paste0(paste(lines, collapse = eol), eol)), con)
  close(con)
  f
}
#A copy of 'f' that holds only its first 'n' bytes (an interrupted copy)
a3_cut <- function(f, n) {
  b <- readBin(f, "raw", file.size(f))
  out <- tempfile(fileext = ".txt")
  con <- file(out, "wb")
  writeBin(b[seq_len(n)], con)
  close(con)
  out
}
a3_extdata <- function(name) {
  f <- system.file("extdata", name, package = "lcqc")
  if(!nzchar(f)) skip(paste(name, "is not installed"))
  f
}
a3_header <- c("[Header]", "Application Name\tLabSolutions", "Version\t9.99", "Data File Name\tC:\\Data\\synthetic.lcd",
               "Output Date\t01/01/2001", "Output Time\t00:00:00", "", "[File Information]", "Type\tData File", "",
               "[Sample Information]", "Sample Name\tsynthetic", "Sample ID\tS-0", "", "[Configuration]",
               "Instrument Name\tSynthetic", "")
a3_ptab <- function(lab) c(paste0("[Peak Table(", lab, ")]"), "# of Peaks\t1",
                           "Peak#\tR.Time\tI.Time\tF.Time\tArea\tHeight\tA/H\tConc.\tMark\tID#\tName",
                           "1\t0.020\t0.010\t0.030\t100\t50\t2.000\t0.000\t   \t\tPeak 1", "")
a3_t <- seq(0, 0.04, by = 0.01)
a3_sec <- function(head, y, extra = character(), pts = length(y)) {
  c(head, paste0("# of Points\t", pts), "Interval(msec)\t600", "Start Time(min)\t0.000", "End Time(min)\t0.040", extra,
    "R.Time (min)\tIntensity", paste(sprintf("%.5f", a3_t[seq_along(y)]), y, sep = "\t"), "")
}
a3_uv <- function(w) c("Intensity Units\tmAU", paste0("Wavelength(nm)\t", w))
a3_ri <- c("Intensity Units\tnRIU", "Intensity Multiplier\t1")

test_that("read_shim() has no roxygen lines inside its body; R/readers_parsers.R is ASCII (A01, A07)", {
  f <- file.path(test_path("..", ".."), "R", "readers_parsers.R")
  skip_if(!file.exists(f), "package source files are not available")
  expect_length(suppressMessages(tools::showNonASCIIfile(f)), 0)
  ex <- parse(f, keep.source = TRUE)
  src <- readLines(f, warn = FALSE)
  for(i in seq_along(ex)) {
    sr <- attr(ex, "srcref")[[i]]
    if(sr[3] > sr[1]) expect_false(any(grepl("^\\s*#'", src[(sr[1] + 1):sr[3]])), info = as.character(sr[1]))
  }
  #The roxygen block of read_shim() ends with its @importFrom tag, without comment text from the body
  blk <- src[seq_len(attr(ex, "srcref")[[1]][1] - 1)]
  expect_identical(tail(grep("^#' @importFrom", blk, value = TRUE), 1), "#' @importFrom utils read.csv")
})

test_that("The app example 'Real LC 11' (exlc11.csv) equals the exlc11 dataset; exlc1..exlc10.csv equal theirs (A12, A13, A14)", {
  f <- a3_extdata("exlc11.csv")
  csv <- utils::read.csv(f)
  expect_identical(nrow(csv), nrow(exlc11))
  expect_identical(data.frame(Time = as.numeric(csv$Time), Signal = as.numeric(csv$Signal)), exlc11)
  expect_identical(unlist(csv[1, ], use.names = FALSE), c(0, 0))
  for(k in 1:10) {
    nm <- paste0("exlc", k)
    d <- utils::read.csv(a3_extdata(paste0(nm, ".csv")))
    expect_equal(unname(as.matrix(d)), unname(as.matrix(getExportedValue("lcqc", nm))), tolerance = 1e-12, info = nm)
  }
  #The CSV keeps the CRLF line endings of the other example CSV files
  b <- readBin(f, "raw", file.size(f))
  expect_identical(sum(b == as.raw(10)), sum(b == as.raw(13)))
})

test_that("An LC detector channel without a wavelength is named by its section (A15)", {
  #one such channel (e.g. a refractive index detector); before: an empty or unnamed list
  r <- a3_quiet(a3_write(c(a3_header, a3_ptab("Detector A"), a3_sec("[LC Chromatogram(Detector A-Ch1)]", c(1, 2, 30, 4, 5), a3_ri))),
                mode = "lc")
  expect_identical(names(r$chromatogram), "Detector A-Ch1")
  expect_identical(colnames(r$chromatogram[[1]]), c("R_Time", "Intensity_Detector_A_Ch1"))
  expect_identical(r$chromatogram[[1]][[2]], c(1, 2, 30, 4, 5))
  expect_identical(names(r$ptable), "Peak Table(Detector A)")
  #two such channels
  r <- a3_quiet(a3_write(c(a3_header, a3_sec("[LC Chromatogram(Detector A-Ch1)]", c(1, 2, 30, 4, 5), a3_ri),
                           a3_sec("[LC Chromatogram(Detector B-Ch1)]", c(3, 6, 60, 8, 10), a3_ri))), mode = "lc")
  expect_identical(names(r$chromatogram), c("Detector A-Ch1", "Detector B-Ch1"))
  #with a UV channel, in either order (before: an error, or a chromatogram named NA)
  uv <- a3_sec("[LC Chromatogram(Detector A-Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254))
  ri <- a3_sec("[LC Chromatogram(Detector B-Ch1)]", c(3, 6, 60, 8, 10), a3_ri)
  r <- a3_quiet(a3_write(c(a3_header, a3_ptab("Detector A"), a3_ptab("Detector B"), uv, ri)), mode = "lc")
  expect_identical(names(r$chromatogram), c("254", "Detector B-Ch1"))
  expect_identical(names(r$ptable), c("Peak Table(Detector A): 254 nm", "Peak Table(Detector B)"))
  r <- a3_quiet(a3_write(c(a3_header, ri, uv)), mode = "lc")
  expect_identical(names(r$chromatogram), c("Detector B-Ch1", "254"))
  #channels with a wavelength are named as before
  r <- a3_quiet(a3_write(c(a3_header, a3_ptab("PDA-Ch1"), a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254)))),
                mode = "lc")
  expect_identical(names(r$chromatogram), "254")
  expect_identical(names(r$ptable), "Peak Table(PDA-Ch1): 254 nm")
})

test_that("Shimadzu ASCII exports cut short stop with 'lcqc_damaged_file'; complete exports load (A34)", {
  ex <- list(c("exgc_shim1.txt", "fid"), c("exlc_shim1.txt", "lc"), c("exgcms_shim1.txt", "gcms"))
  for(e in ex) {
    f <- a3_extdata(e[1])
    full <- a3_quiet(f, mode = e[2])
    expect_true(is.list(full$chromatogram), info = e[1])
    n <- file.size(f)
    b <- readBin(f, "raw", n)
    nl <- which(b == as.raw(10))
    #cuts inside a line and just after a line break: in the header, a peak table and the chromatograms
    cuts <- c(floor(n * c(0.003, 0.3, 0.6, 0.99)), nl[floor(length(nl) * c(0.3, 0.6, 0.99))], nl[5])
    for(k in cuts) {
      cf <- a3_cut(f, k)
      err <- tryCatch({ a3_quiet(cf, mode = e[2]); NULL }, error = function(x) x)
      expect_s3_class(err, "lcqc_damaged_file")
      expect_match(conditionMessage(err), paste0("^'", basename(cf), "' is truncated or damaged \\(.+\\)\\. It may be an incomplete copy: please copy the original file again\\.$"),
                   info = paste(e[1], k))
      unlink(cf)
    }
  }
  #the 60 % cut of the GC-MS export that stopped with "duplicate 'row.names' are not allowed"
  f <- a3_extdata("exgcms_shim1.txt")
  expect_error(a3_quiet(a3_cut(f, floor(file.size(f) * 0.6)), mode = "gcms"), class = "lcqc_damaged_file")
  #a cut that only removes the end of a section the reader does not use leaves the data complete
  f <- a3_extdata("exgc_shim1.txt")
  expect_identical(a3_quiet(a3_cut(f, file.size(f) - 20), mode = "fid"), a3_quiet(f, mode = "fid"))
})

test_that("A section with fewer data lines than its '# of Points' line is damaged; extra data lines are not read (A34)", {
  more <- a3_write(c(a3_header, a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254), pts = 7),
                     a3_sec("[PDA Multi Chromatogram(Ch2)]", c(3, 6, 60, 8, 10), a3_uv(280))))
  expect_error(a3_quiet(more, mode = "lc"), class = "lcqc_damaged_file")
  more_eof <- a3_write(c(a3_header, a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254), pts = 7)))
  expect_error(a3_quiet(more_eof, mode = "lc"), class = "lcqc_damaged_file")
  #a last data line cut inside its first value (the file ends without a line break)
  cut_last <- tempfile(fileext = ".txt")
  writeBin(charToRaw(paste(c(a3_header, head(a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254)), -2), "0.04"),
                           collapse = "\n")), cut_last)
  expect_error(a3_quiet(cut_last, mode = "lc"), class = "lcqc_damaged_file")
  #fewer points stated than data lines: the stated number is read, as before
  less <- a3_write(c(a3_header, a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254), pts = 3)))
  expect_identical(a3_quiet(less, mode = "lc")$chromatogram[["254"]][[2]], c(1, 2, 30))
  #a complete export whose last data line has no line break is complete
  noeol <- tempfile(fileext = ".txt")
  writeBin(charToRaw(paste(c(a3_header, head(a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254)), -1)),
                           collapse = "\n")), noeol)
  expect_identical(a3_quiet(noeol, mode = "lc")$chromatogram[["254"]][[2]], c(1, 2, 30, 4, 5))
  #a peak table that ends before its '# of Peaks' rows, and an export that ends in its header
  pt <- a3_write(c(a3_header, "[Peak Table(PDA-Ch1)]", "# of Peaks\t3", "Peak#\tR.Time\tI.Time\tF.Time\tArea\tHeight\tA/H\tConc.\tMark\tID#\tName",
                   "1\t0.020\t0.010\t0.030\t100\t50\t2.000\t0.000\t   \t\tPeak 1"))
  expect_error(a3_quiet(pt, mode = "lc"), class = "lcqc_damaged_file")
  expect_error(a3_quiet(a3_write(a3_header[1:12]), mode = "lc"), class = "lcqc_damaged_file")
  expect_error(a3_quiet(a3_write(c(a3_header[1:14], "[Option Information]", "Option\t1")), mode = "lc"), class = "lcqc_damaged_file")
  #a file that ends in a chromatogram section header (before: 'incorrect number of dimensions' and similar errors)
  pt1 <- a3_ptab("PDA-Ch1")
  for(end in list("[PDA Multi Chromatogram", c("[PDA Multi Chromatogram(Ch1)]", "# of Point"),
                  c("[PDA Multi Chromatogram(Ch1)]", "# of Points\t5"), c("[PDA Multi Chromatogram(Ch1)]", "# of Points\t5", "Interval(msec)\t600"))) {
    expect_error(a3_quiet(a3_write(c(a3_header, pt1, end)), mode = "lc"), class = "lcqc_damaged_file", info = paste(end, collapse = "|"))
  }
  #a last data line cut after the minus sign of a negative value (before: "scan() expected 'a real', got '-'")
  neg <- tempfile(fileext = ".txt")
  writeBin(charToRaw(paste(c(a3_header, head(a3_sec("[PDA Multi Chromatogram(Ch1)]", c(1, 2, 30, 4, 5), a3_uv(254)), -2), "0.04000\t-"),
                           collapse = "\n")), neg)
  expect_error(a3_quiet(neg, mode = "lc"), class = "lcqc_damaged_file")
})

test_that("A GC-MS export cut in a section after the chromatograms gives the tables of the complete export", {
  ms <- c("[Header]", "Data File Name\tC:\\Data\\synthetic_ms.qgd", "Output Date\t01/01/2001", "Output Time\t00:00:00", "",
          "[File Information]", "Type\tData File", "",
          "[MC Peak Table]", "# of Peaks\t1", "Mass\tTIC",
          "Peak#\tRet.Time\tProc.From\tProc.To\tMass\tArea\tHeight\tA/H\tConc.\tMark\tName\tRet. Index\tArea%\tHeight%\tSI\tCAS #",
          "1\t2.510\t2.505\t2.515\tTIC\t1000\t500\t2.00\t50.00\t   \tCompound A\t\t50.00\t50.00\t90\t1-11-1", "",
          "[MS Similarity Search Results for Spectrum Process Table]", "# of Spectrum\t1",
          "Spectrum#\tHit #\tSI\tCAS #\tName\tMol.Weight\tMol.Form\tRetention Index",
          "1\t1\t90\t1 - 11 - 1\tCompound A $$ Synonym A\t100\tC1 H2\t", "",
          "[MS Chromatogram]", "m/z\t1-1 TIC", "Event Time(msec)\t300", "# of Points\t5", "Start Time(min)\t2.500",
          "End Time(min)\t2.540", "Ret.Time\tAbsolute Intensity\tRelative Intensity",
          paste(sprintf("%.3f", seq(2.5, 2.54, by = 0.01)), c(100, 120, 400, 130, 110), c(25, 30, 100, 32.5, 27.5), sep = "\t"), "",
          "[MS Spectrum]", "# of Peaks\t3", "Raw Spectrum\t2.520 -> 2.520", "Event#\t1", "m/z\tAbsolute Intensity\tRelative Intensity",
          "41.00\t10\t25.00", "93.10\t40\t100.00", "136.10\t20\t50.00")
  full <- a3_quiet(a3_write(ms), mode = "gcms")
  #cut inside the last spectrum line, leaving "1" (a number that a table row could start with)
  cf <- tempfile(fileext = ".txt")
  writeBin(charToRaw(paste(c(head(ms, -1), "1"), collapse = "\n")), cf)
  cut <- a3_quiet(cf, mode = "gcms")
  expect_identical(cut, full)
  expect_identical(nrow(full$simtable), 1L)
})

test_that("A GC-MS export without chromatogram sections gives its tables and a warning, not an error", {
  ms <- c("[Header]", "Data File Name\tC:\\Data\\synthetic_ms.qgd", "Output Date\t01/01/2001", "Output Time\t00:00:00", "",
          "[File Information]", "Type\tData File", "",
          "[MC Peak Table]", "# of Peaks\t1", "Mass\tTIC",
          "Peak#\tRet.Time\tProc.From\tProc.To\tMass\tArea\tHeight\tA/H\tConc.\tMark\tName\tRet. Index\tArea%\tHeight%\tSI\tCAS #",
          "1\t2.510\t2.505\t2.515\tTIC\t1000\t500\t2.00\t50.00\t   \tCompound A\t\t50.00\t50.00\t90\t1-11-1", "",
          "[MS Similarity Search Results for Spectrum Process Table]", "# of Spectrum\t1",
          "Spectrum#\tHit #\tSI\tCAS #\tName\tMol.Weight\tMol.Form\tRetention Index",
          "1\t1\t90\t1 - 11 - 1\tCompound A $$ Synonym A\t100\tC1 H2\t", "")
  f <- a3_write(ms)
  w <- character(0)
  invisible(utils::capture.output(r <- withCallingHandlers(read_shim(f, mode = "gcms"),
                                                           warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })))
  expect_identical(r$chromatogram, "No chromatogram was found.")
  expect_true("Chromatogram not found!" %in% w)
  expect_true(is.data.frame(r$simtable))
  #the same export cut in the middle of its similarity table (it ends in the middle of a line) is damaged
  cf <- tempfile(fileext = ".txt")
  writeBin(charToRaw(paste(c(head(ms, -2), "1\t1\t90\t1 - 11 - 1\tCompou"), collapse = "\n")), cf)
  expect_error(a3_quiet(cf, mode = "gcms"), class = "lcqc_damaged_file")
  #a complete GC-MS export without a final line break, read with the wrong mode, has no chromatogram (not damaged)
  ms_full <- tempfile(fileext = ".txt")
  writeBin(charToRaw(paste(c(ms, "[MS Chromatogram]", "m/z\t1-1 TIC", "Event Time(msec)\t300", "# of Points\t2", "Start Time(min)\t2.500",
                             "End Time(min)\t2.510", "Ret.Time\tAbsolute Intensity\tRelative Intensity", "2.500\t100\t50.00", "2.510\t200\t100.00"),
                           collapse = "\n")), ms_full)
  expect_identical(nrow(a3_quiet(ms_full, mode = "gcms")$chromatogram$TIC), 2L)
  expect_identical(a3_quiet(ms_full, mode = "lc")$chromatogram, "No chromatogram was found.")
})

test_that("The app shows its 'truncated or damaged' message for a cut ASCII export (A34)", {
  for(p in c("shiny", "jsonlite")) skip_if_not_installed(p)
  app <- system.file("shiny-app", package = "lcqc")
  skip_if(!nzchar(app), "Shiny app files not found")
  e <- new.env(parent = globalenv())
  for(f in c("utils/messages.R", "utils/data_loading.R", "utils/lcqc_adapter.R")) {
    code <- readLines(file.path(app, f), warn = FALSE, encoding = "UTF-8")
    eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e)
  }
  e$notes <- character(0)
  e$show_error <- function(session, message) e$notes <- c(e$notes, message)
  e$show_warning <- function(session, message) e$notes <- c(e$notes, message)
  f <- a3_extdata("exlc_shim1.txt")
  cf <- a3_cut(f, floor(file.size(f) * 0.5))
  r <- suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(
    out <- e$ad_read_shim(file = cf, ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE, metadata = TRUE,
                          mode = "lc", sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE, trange = NA,
                          session = NULL, name = "My run.txt"))); out }))
  expect_null(r)
  expect_identical(e$notes, sprintf(e$ad_msg_damaged, "My run.txt"))
})

test_that("Real exports: complete exports load and copies cut short are damaged (skipped without the data)", {
  d <- Sys.getenv("LCQC_TEST_EXPORTS")
  d <- trimws(strsplit(d, ";", fixed = TRUE)[[1]])
  d <- d[nzchar(d) & dir.exists(d)]
  skip_if(!length(d), "No folder of Shimadzu ASCII exports (set LCQC_TEST_EXPORTS).")
  fs <- list.files(normalizePath(d, winslash = "/"), pattern = "\\.txt$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  #(a file that cannot be opened, e.g. a path over the Windows limit of 260 characters, gives "" without a warning)
  first <- function(f) tryCatch(suppressWarnings(readLines(f, n = 1, warn = FALSE))[1], error = function(e) "")
  fs <- fs[vapply(fs, function(f) isTRUE(grepl("[Header]", first(f), fixed = TRUE, useBytes = TRUE)), logical(1))]
  skip_if(!length(fs), "No Shimadzu ASCII exports found.")
  fs <- fs[unique(round(seq(1, length(fs), length.out = min(15, length(fs)))))]
  for(f in fs) {
    mode <- lcqc:::.shim_ascii_mode(f)
    full <- tryCatch(a3_quiet(f, mode = mode), error = function(x) x)
    expect_false(inherits(full, "lcqc_damaged_file"), info = basename(f))
    if(!is.list(full) || !is.list(full$chromatogram) || is.data.frame(full$chromatogram)) next
    #(a cut in a section the reader does not use, e.g. 3D PDA data after the chromatograms, leaves the data complete)
    cf <- a3_cut(f, floor(file.size(f) * 0.6))
    cut <- tryCatch(a3_quiet(cf, mode = mode), error = function(x) x)
    expect_true(inherits(cut, "lcqc_damaged_file") || identical(cut, full), info = basename(f))
    unlink(cf)
  }
})
#Regression tests for fix round 4, lane ASCII (R/readers_parsers.R, read_shim()): Shimadzu ASCII exports cut short
#in the MS similarity table, inside a section heading, inside a chromatogram section header or inside the last value
#of a repeated section stop with 'lcqc_damaged_file'; complete exports that hold only tables (or tables and PDA 3D
#data) and end without a final line break are read. All exports are synthetic or the example exports in
#inst/extdata.

a4_quiet <- function(...) {
  r <- NULL
  invisible(utils::capture.output(r <- suppressWarnings(read_shim(...))))
  r
}
a4_read <- function(...) tryCatch(a4_quiet(...), error = function(e) e)
a4_bytes <- function(f) readBin(f, "raw", file.size(f))
#A copy that holds only the first 'n' bytes of 'b' (an interrupted copy)
a4_cutb <- function(b, n) {
  out <- tempfile(fileext = ".txt")
  con <- file(out, "wb")
  writeBin(b[seq_len(n)], con)
  close(con)
  out
}
a4_writeb <- function(txt) {
  out <- tempfile(fileext = ".txt")
  con <- file(out, "wb")
  writeBin(charToRaw(txt), con)
  close(con)
  out
}
a4_extdata <- function(name) {
  f <- system.file("extdata", name, package = "lcqc")
  if(!nzchar(f)) skip(paste(name, "is not installed"))
  f
}
#Byte index of the '[' of every line that starts with 'heading'
a4_heads <- function(b, heading) {
  st <- c(1L, which(b == as.raw(10)) + 1L)
  st <- st[st + nchar(heading) - 1L <= length(b)]
  st[vapply(st, function(s) identical(rawToChar(b[s:(s + nchar(heading) - 1L)]), heading), logical(1))]
}
a4_damaged <- function(r) inherits(r, "lcqc_damaged_file")

test_that("A GC-MS export cut right after its similarity table heading or '# of Spectrum' line is damaged (A11)", {
  for(nm in c("exgcms_shim1.txt", "exgcms_shim2.txt")) {
    f <- a4_extdata(nm)
    b <- a4_bytes(f)
    s <- a4_heads(b, "[MS Similarity Search Results for Spectrum Process Table]")
    expect_length(s, 1)
    lf <- which(b == as.raw(10))
    n1 <- lf[lf > s][1]
    n2 <- lf[lf > n1][1]
    expect_match(rawToChar(b[(n1 + 1L):n2]), "^# of Spectrum")
    #at the line break after the heading and after the '# of Spectrum' line (before: "no lines available in input")
    for(n in c(n1, n2)) {
      r <- a4_read(a4_cutb(b, n), mode = "gcms")
      expect_true(a4_damaged(r), info = paste(nm, n))
      expect_match(conditionMessage(r), "before its column names", fixed = TRUE, info = paste(nm, n))
    }
    #the complete export still has its similarity table
    expect_true(is.data.frame(a4_quiet(f, mode = "gcms")$simtable), info = nm)
  }
})

test_that("An export that ends inside the heading of a later chromatogram is damaged; one cut between chromatograms is not (A11, A41)", {
  f <- a4_extdata("exlc_shim1.txt")
  b <- a4_bytes(f)
  full <- a4_quiet(f, mode = "lc")
  expect_identical(names(full$chromatogram), c("254", "190"))
  s <- a4_heads(b, "[PDA Multi Chromatogram(Ch2)]")
  expect_length(s, 1)
  #'[', '[PDA Multi', '[PDA Multi Chromatogra', '[PDA Multi Chromatogram(Ch2' (before: only '254' was loaded, no message)
  for(n in s + c(0L, 9L, 21L, 26L)) expect_true(a4_damaged(a4_read(a4_cutb(b, n), mode = "lc")), info = n)
  #a cut exactly at the end of the first chromatogram (in the blank line before the heading) cannot be told apart
  #from a complete export with one chromatogram: it is read without the later chromatogram
  r <- a4_read(a4_cutb(b, s - 1L), mode = "lc")
  expect_identical(names(r$chromatogram), "254")
  expect_identical(r$chromatogram[["254"]], full$chromatogram[["254"]])
  #GC-MS: inside the heading of the 3rd chromatogram section ('[MS C', '[MS Chromatogram' without ']')
  g <- a4_extdata("exgcms_shim1.txt")
  bg <- a4_bytes(g)
  sg <- a4_heads(bg, "[MS Chromatogram]")
  expect_gte(length(sg), 3)
  for(n in sg[3] + c(0L, 4L, 15L)) expect_true(a4_damaged(a4_read(a4_cutb(bg, n), mode = "gcms")), info = n)
  #a cut inside the heading of a section that is not read leaves the data complete (here '[Fraction Coll')
  gf <- a4_extdata("exgc_shim1.txt")
  bf <- a4_bytes(gf)
  sf <- a4_heads(bf, "[Fraction Collection Report]")
  expect_length(sf, 1)
  expect_identical(a4_quiet(a4_cutb(bf, sf + 13L), mode = "fid"), a4_quiet(gf, mode = "fid"))
})

test_that("A cut of a chromatogram section header is always damaged, never a technical error (A41 case b)", {
  for(e in list(c("exgc_shim1.txt", "fid", "[Chromatogram (Ch1)]"), c("exlc_shim1.txt", "lc", "[PDA Multi Chromatogram(Ch2)]"))) {
    f <- a4_extdata(e[1])
    b <- a4_bytes(f)
    s <- a4_heads(b, e[3])
    expect_length(s, 1)
    #first data line of the section: the first line after the heading that starts with a digit
    st <- c(1L, which(b == as.raw(10)) + 1L)
    d <- st[st > s & b[st] >= as.raw(0x30) & b[st] <= as.raw(0x39)][1]
    #every cut from the end of the heading up to the first data point (before: e.g. "argument is of length zero")
    cls <- vapply((s + nchar(e[3])):(d + 3L), function(n) {
      r <- a4_read(a4_cutb(b, n), mode = e[2])
      if(a4_damaged(r)) "damaged" else if(inherits(r, "error")) conditionMessage(r) else "loaded"
    }, "")
    expect_true(all(cls == "damaged"), info = paste(e[1], paste(unique(cls), collapse = " | ")))
  }
  #a synthetic section whose '# of Points' line is missing (not at the end of the file)
  sec <- c("[Header]", "Application Name\tLabSolutions", "Version\t9.99", "", "[PDA Multi Chromatogram(Ch1)]",
           "Interval(msec)\t600", "Start Time(min)\t0.000", "Wavelength(nm)\t254", "R.Time (min)\tIntensity",
           "0.00000\t1", "0.01000\t2", "0.02000\t3", "")
  r <- a4_read(a4_writeb(paste0(paste(sec, collapse = "\n"), "\n")), mode = "lc")
  expect_true(a4_damaged(r))
  expect_match(conditionMessage(r), "has no valid '# of Points' line", fixed = TRUE)
})

test_that("A repeated GC-MS TIC cut inside its last number is damaged, not a second 'TIC' (A11)", {
  f <- a4_extdata("exgcms_shim1.txt")
  b <- a4_bytes(f)
  full <- a4_quiet(f, mode = "gcms")
  s <- a4_heads(b, "[MS Chromatogram]")
  expect_gte(length(s), 3)
  #the 2nd section repeats the TIC; find the last character of its last data line (before the 3rd heading)
  p <- s[3] - 1L
  while(b[p] %in% as.raw(c(10, 13))) p <- p - 1L
  #inside its last number (before: chromatograms 'TIC (1-1)' and 'TIC (1-1) 1')
  for(n in p - c(1L, 3L)) expect_true(a4_damaged(a4_read(a4_cutb(b, n), mode = "gcms")), info = n)
  #with its last number complete it is an exact repeat: the export is read up to the cut (the TIC only)
  r <- a4_read(a4_cutb(b, p), mode = "gcms")
  expect_identical(names(r$chromatogram), "TIC")
  expect_identical(r$chromatogram$TIC, full$chromatogram$TIC)
})

test_that("Complete table-only exports (and tables with PDA 3D data) without a final line break are read (A12)", {
  hdr <- c("[Header]", "Application Name\tLabSolutions", "Version\t9.99", "Data File Name\tC:\\Data\\synthetic.lcd", "",
           "[File Information]", "Type\tData File", "", "[Peak Table(PDA-Ch1)]", "# of Peaks\t1",
           "Peak#\tR.Time\tI.Time\tF.Time\tArea\tHeight\tA/H\tConc.\tMark\tID#\tName",
           "1\t0.020\t0.010\t0.030\t100\t50\t2.000\t0.000\t   \t\tPeak 1", "", "[Compound Results(PDA)]", "# of IDs\t0")
  d3 <- c("", "[PDA 3D]", "Interval(msec)\t640", "Start Time(min)\t0.000", "End Time(min)\t0.021", "Start Wavelength(nm)\t190",
          "End Wavelength(nm)\t192", "# of Wavelength Axis Points\t3", "# of Time Axis Points\t3", "R.Time (min)",
          "     \t19000\t20000\t21000", "0.00000\t1\t2\t3", "0.01067\t4\t5\t6", "0.02133\t7\t8\t9")
  fr <- c("", "[Fraction Collection Report]", "# of Fractions\t0")
  for(eol in c("\n", "\r\n")) {
    for(lines in list(hdr, c(hdr, d3), c(hdr, d3, fr))) {
      with_eol <- a4_writeb(paste0(paste(lines, collapse = eol), eol))
      no_eol <- a4_writeb(paste(lines, collapse = eol))
      w <- character(0)
      invisible(utils::capture.output(r <- withCallingHandlers(read_shim(no_eol, mode = "lc"),
        warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })))
      expect_identical(r$chromatogram, "No chromatogram was found.")
      expect_true("Chromatogram not found!" %in% w)
      expect_identical(r$ptable, a4_quiet(with_eol, mode = "lc")$ptable)
      expect_identical(nrow(r$ptable[[1]]), 1L)
    }
  }
  #still damaged: a table-only export cut inside its last peak table row, or inside a section before the chromatograms
  expect_true(a4_damaged(a4_read(a4_writeb(paste(c(hdr[1:11], "1\t0.020\t0.010\t0.03"), collapse = "\n")), mode = "lc")))
  expect_true(a4_damaged(a4_read(a4_writeb(paste(c(hdr[1:13], "[Compound Res"), collapse = "\n")), mode = "lc")))
  expect_true(a4_damaged(a4_read(a4_writeb(paste(c(hdr, "", "[Slice Data(PDA-Ch1)]", "# of Sl"), collapse = "\n")), mode = "lc")))
})

test_that("Complete bundled exports read the same as UTF-16, padded and no-final-line-break copies", {
  for(e in list(c("exlc_shim1.txt", "lc"), c("exgcms_shim1.txt", "gcms"), c("exgc_shim1.txt", "fid"))) {
    f <- a4_extdata(e[1])
    full <- a4_quiet(f, mode = e[2])
    b <- a4_bytes(f)
    txt <- rawToChar(b)
    lines <- strsplit(txt, "\r?\n")[[1]]
    #no final line break (all trailing line breaks removed)
    nb <- b
    while(nb[length(nb)] %in% as.raw(c(10, 13))) nb <- nb[-length(nb)]
    expect_identical(a4_quiet(a4_cutb(nb, length(nb)), mode = e[2]), full, info = paste(e[1], "noeol"))
    #UTF-16LE with byte order mark
    u <- tempfile(fileext = ".txt")
    con <- file(u, "wb")
    writeBin(c(as.raw(c(0xff, 0xfe)), iconv(paste0(paste(lines, collapse = "\r\n"), "\r\n"), "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]), con)
    close(con)
    expect_identical(a4_quiet(u, mode = e[2]), full, info = paste(e[1], "utf16"))
    #padded with tabs (spreadsheet re-save)
    nf <- lengths(regmatches(lines, gregexpr("\t", lines, fixed = TRUE)))
    expect_identical(a4_quiet(a4_writeb(paste0(paste0(lines, strrep("\t", max(nf) + 2L - nf), collapse = "\n"), "\n")), mode = e[2]),
                     full, info = paste(e[1], "padded"))
  }
})

test_that("A decimal-comma re-save whose first time is written as 0 is read (decimal separator from the first data lines)", {
  f <- a4_extdata("exlc_shim1.txt")
  full <- a4_quiet(f, mode = "lc")
  lines <- strsplit(rawToChar(a4_bytes(f)), "\r?\n")[[1]]
  #decimal comma in every plain decimal number, and the first time of each chromatogram written as "0" (as a spreadsheet
  #program saves 0.00000); before: "scan() expected 'a real', got '0,01067'"
  dc <- vapply(strsplit(lines, "\t", fixed = TRUE), function(fl) paste(sub("^(-?[0-9]+)\\.([0-9]+)$", "\\1,\\2", fl), collapse = "\t"), "")
  dc <- sub("^0,00000\t", "0\t", dc)
  r <- a4_read(a4_writeb(paste0(paste(dc, collapse = "\n"), "\n")), mode = "lc")
  expect_false(inherits(r, "error"))
  expect_identical(names(r$chromatogram), names(full$chromatogram))
  for(k in names(full$chromatogram)) expect_equal(r$chromatogram[[k]], full$chromatogram[[k]], info = k)
})

test_that("The app shows its 'truncated or damaged' message for an export cut inside a chromatogram heading", {
  for(p in c("shiny", "jsonlite")) skip_if_not_installed(p)
  app <- system.file("shiny-app", package = "lcqc")
  skip_if(!nzchar(app), "Shiny app files not found")
  e <- new.env(parent = globalenv())
  for(f in c("utils/messages.R", "utils/data_loading.R", "utils/lcqc_adapter.R")) {
    code <- readLines(file.path(app, f), warn = FALSE, encoding = "UTF-8")
    eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e)
  }
  e$notes <- character(0)
  e$show_error <- function(session, message) e$notes <- c(e$notes, message)
  e$show_warning <- function(session, message) e$notes <- c(e$notes, message)
  f <- a4_extdata("exlc_shim1.txt")
  b <- a4_bytes(f)
  cf <- a4_cutb(b, a4_heads(b, "[PDA Multi Chromatogram(Ch2)]") + 9L)
  r <- suppressWarnings(suppressMessages({ out <- NULL; invisible(utils::capture.output(
    out <- e$ad_read_shim(file = cf, ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE, metadata = TRUE,
                          mode = "lc", sep = "auto", decsep = "auto", fix_names = TRUE, fil_cols = TRUE, trange = NA,
                          session = NULL, name = "My run.txt"))); out }))
  expect_null(r)
  expect_identical(e$notes, sprintf(e$ad_msg_damaged, "My run.txt"))
})

#--- ANSI text, quotes, repeated times, brackets and separators (review of 1.0.2: M16, T1-T5, T9, T10, T12) ---------

test_that("ANSI exports with non-ASCII names, quotes, repeated times and brackets are read; wrong separators are named", {
  ex <- system.file("extdata", "exlc_shim1.txt", package = "lcqc")
  x <- readLines(ex, warn = FALSE)
  hdr <- grep("^\\[Peak Table\\(PDA-Ch2\\)\\]", x) + 2
  nm <- which(strsplit(x[hdr], "\t", fixed = TRUE)[[1]] == "Name")
  set_name <- function(x, i, v) { f <- strsplit(x[hdr + i], "\t", fixed = TRUE)[[1]]; f[nm] <- v; x[hdr + i] <- paste(f, collapse = "\t"); x }
  x <- set_name(x, 1, "\u00c4pfels\u00e4ure")                        #starts with a non-ASCII letter
  x <- set_name(x, 2, "Quercetin 3-O-(6\"-malonyl)glucoside")          #a double quote in a name
  x[grep("^Sample Name\t", x)[1]] <- "Sample Name\tExtrakt [\u00d6l 2]"  #brackets and a non-ASCII letter
  d <- grep("^R.Time \\(min\\)", x)[1]
  x[d + 3] <- sub("^[^\t]*", sub("\t.*$", "", x[d + 2]), x[d + 3])      #two equal retention times
  x[grep("^Wavelength\\(nm\\)", x)[1]] <- "Ex. Wavelength(nm)\t254\nEm. Wavelength(nm)\t330"  #two wavelength lines
  f <- tempfile(fileext = ".txt")
  writeBin(iconv(paste0(paste(x, collapse = "\r\n"), "\r\n"), "UTF-8", "latin1", toRaw = TRUE)[[1]], f)  #ANSI (Windows-1252)
  utils::capture.output(r <- read_shim(f, mode = "lc", trange = c(NA, 30)))
  p <- r$ptable[["Peak Table(PDA-Ch2): 190 nm"]]
  expect_true(all(validUTF8(p$Name)) && all(validUTF8(unlist(r$metadata))))
  expect_equal(p$Name[2], "Quercetin 3-O-(6\"-malonyl)glucoside")
  if(lcqc:::.ansi_encoding() %in% c("CP1252", "CP1254")) {
    expect_equal(p$Name[1], "\u00c4pfels\u00e4ure")
    expect_equal(r$metadata[["Sample Name"]], "Extrakt [\u00d6l 2]")
  }
  expect_equal(names(r$chromatogram), c("254", "190"))
  expect_equal(r$chromatogram[[1]][[1]][2], r$chromatogram[[1]][[1]][3])
  expect_true(all(p$RTime <= 30))
  expect_equal(r$pnames, p$Name)
  #Tab given as "\\t"; a separator or decimal mark that does not fit the file is named
  utils::capture.output(expect_equal(names(read_shim(ex, mode = "lc", sep = "\\t")$chromatogram), c("254", "190")))
  expect_error(utils::capture.output(read_shim(ex, mode = "lc", sep = ",")), class = "lcqc_read_settings")
  expect_error(utils::capture.output(read_shim(ex, mode = "lc", decsep = ",")), class = "lcqc_read_settings")
  #Filter Columns off: no repeated column names, Area_Percent from the areas (not the export's Area Ratio)
  utils::capture.output(q <- read_shim(ex, mode = "lc", fil_cols = FALSE)$ptable[[2]])
  expect_false(anyDuplicated(names(q)) > 0)
  expect_equal(q$Area_Percent, q$Area / sum(q$Area) * 100)
  expect_true(all(c("AreaRatio", "Conc_Percent") %in% names(q)))
})
