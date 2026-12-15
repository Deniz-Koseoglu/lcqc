#Regression tests for fix round 2, lane RC (R/read_chrom.R): delimited text, ANDI/AIA netCDF and documentation.
#All files are synthetic and written to temporary files here (helpers in helper-netcdf.R).

#--- Helpers -----------------------------------------------------------------------------------------

#Run 'expr' and return its value or error, plus every warning it gave (warnings are muffled)
rc_capture <- function(expr) {
  w <- character(0)
  v <- withCallingHandlers(tryCatch(expr, error = function(e) e),
                           warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  list(value = v, warnings = w)
}

rc_write <- function(lines, ext = ".csv") {
  f <- tempfile(fileext = ext)
  writeLines(lines, f)
  f
}

#Source file of this package (only when the tests are run from the source tree, e.g. by devtools::test())
rc_src_file <- function(...) {
  f <- file.path(test_path("..", ".."), ...)
  if(!file.exists(f)) skip("package source files are not available")
  f
}

#An ANDI chromatography file whose 'ordinate_values' is a record (UNLIMITED) variable with length(y) records
rc_make_rec_andi <- function(path, y, dt = 0.5) {
  write_nc_classic(path, dims = list(point_number = 0),
                   vars = list(actual_sampling_interval = list(dims = character(0), type = "float", data = dt),
                               ordinate_values = list(dims = "point_number", type = "float", data = y)))
  r <- readBin(path, "raw", file.size(path))
  r[5:8] <- writeBin(as.integer(length(y)), raw(), size = 4, endian = "big")   #numrecs
  writeBin(r, path)
  invisible(path)
}

rc_cut <- function(f, n) {
  r <- readBin(f, "raw", file.size(f))
  o <- tempfile(fileext = ".cdf")
  writeBin(r[seq_len(n)], o)
  o
}

rc_t <- round(seq(0, 10, by = 0.05), 2)
rc_y <- round(1000 * exp(-((rc_t - 5) / 0.3)^2) + 1, 3)

#--- Delimited text ----------------------------------------------------------------------------------

test_that("A text footer neither aborts read_chrom() nor leaves fread() in a bad state (V21, V26)", {
  t <- rc_t; y <- rc_y
  eu <- function(x) format(x, decimal.mark = ",", trim = TRUE)
  footers <- list(
    one = c("Time,Signal", paste(t, y, sep = ","), "End of data"),
    two = c("Time,Signal", paste(t, y, sep = ","), "", "End of data", "Exported by a data system"),
    three_fields = c("Time,Signal", paste(t, y, sep = ","), "Total area,12345.6,mAU*s"),
    semicolon = c("Zeit;Signal", paste(eu(t), eu(y), sep = ";"), "Ende"),
    tab = c("Time\tSignal", paste(t, y, sep = "\t"), "End of data"),
    space = c("Time Signal", paste(t, y), "End of data"),
    meta = c("Sample:,Synthetic", "", "Time,Signal", paste(t, y, sep = ","), "End of data"))
  clean <- rc_write(c("Time,Signal", paste(t, y, sep = ",")))
  for(nm in names(footers)) {
    f <- rc_write(footers[[nm]], if(nm %in% c("tab", "space")) ".txt" else ".csv")
    r <- rc_capture(read_chrom(f))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)   #fread's own warnings are not passed on
    ch <- r$value$chromatogram[[1]]
    expect_equal(nrow(ch), length(t), info = nm)
    expect_equal(ch[[2]], y, info = nm)
    #A clean file read right after a footer file, and fread() itself, still work without warnings
    r2 <- rc_capture(read_chrom(clean))
    expect_length(r2$warnings, 0)
    expect_equal(r2$value$chromatogram[[1]][[2]], y)
    expect_length(rc_capture(data.table::fread(text = c("1,2", "3,4")))$warnings, 0)
  }
})

test_that("A text footer is caught by tryCatch() in a plain R session without condition handlers (V21, V26)", {
  skip_on_cran()
  skip_if_not_installed("callr")
  root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  src <- file.exists(file.path(root, "DESCRIPTION")) && file.exists(file.path(root, "R", "read_chrom.R"))
  if(src) skip_if_not_installed("pkgload")
  ft <- rc_write(c("Time,Signal", paste(rc_t, rc_y, sep = ","), "End of data"))
  cl <- rc_write(c("Time,Signal", paste(rc_t, rc_y, sep = ",")))
  q <- function(p) deparse(normalizePath(p, winslash = "/"))
  scr <- tempfile(fileext = ".R")
  writeLines(c(if(src) sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE, helpers = FALSE))", deparse(root)) else "library(lcqc)",
               sprintf("r1 <- tryCatch(nrow(read_chrom(%s)$chromatogram[[1]]), error = function(e) 'caught')", q(ft)),
               sprintf("r2 <- tryCatch(nrow(read_chrom(%s)$chromatogram[[1]]), error = function(e) 'caught')", q(cl)),
               "w <- 0",
               "invisible(withCallingHandlers(data.table::fread(text = c('1,2', '3,4')), warning = function(x) { w <<- w + 1; invokeRestart('muffleWarning') }))",
               "cat('RESULT', r1, r2, w, '\\n')"), scr)
  out <- callr::rscript(scr, libpath = .libPaths(), show = FALSE, fail_on_status = FALSE)
  expect_equal(out$status, 0)
  expect_match(out$stdout, "RESULT 201 201 0", fixed = TRUE)
})

test_that("Missing values early in a delimited file keep all rows and the header (V22, V25)", {
  t <- rc_t; y <- rc_y; n <- length(t)
  eu <- function(x) format(x, decimal.mark = ",", trim = TRUE)
  sig <- function(rows, tok = "NA") { z <- as.character(y); z[rows] <- tok; z }
  cases <- list(
    na_row5 = list(c("Time,Signal", paste(t, sig(5), sep = ",")), 5),
    empty_row5 = list(c("Time,Signal", paste(t, sig(5, ""), sep = ",")), 5),
    dash_row5 = list(c("Time,Signal", paste(t, sig(5, "-"), sep = ",")), 5),
    na_row1 = list(c("Time,Signal", paste(t, sig(1), sep = ",")), 1),
    na_rows10_12 = list(c("Time,Signal", paste(t, sig(10:12), sep = ",")), 10:12),
    na_row80 = list(c("Time,Signal", paste(t, sig(80), sep = ",")), 80),
    eu_empty = list(c("Time;Signal", paste(eu(t), ifelse(seq_len(n) == 5, "", eu(y)), sep = ";")), 5),
    tab_na = list(c("Time\tSignal", paste(t, sig(5), sep = "\t")), 5),
    space_na = list(c("Time Signal", paste(t, sig(50))), 50),
    meta_empty = list(c("Sample:,Synthetic", "Detector:,UV", "", "Time,Signal", paste(t, sig(20, ""), sep = ",")), 20),
    na_late_footer = list(c("Time,Signal", paste(t, sig(150), sep = ","), "End of data"), 150))
  for(nm in names(cases)) {
    f <- rc_write(cases[[nm]][[1]], if(grepl("tab|space", nm)) ".txt" else ".csv")
    r <- rc_capture(read_chrom(f))
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(nrow(ch), n, info = nm)
    expect_equal(colnames(ch), c("Time", "Signal"), info = nm)
    expect_equal(ch$Time, t, info = nm)
    expect_equal(which(is.na(ch$Signal)), cases[[nm]][[2]], info = nm)
    expect_equal(ch$Signal[-cases[[nm]][[2]]], y[-cases[[nm]][[2]]], info = nm)
  }
  #Without a header line, and with a missing retention time
  f <- rc_write(paste(t, sig(5), sep = ","))
  ch <- read_chrom(f)$chromatogram[[1]]
  expect_equal(nrow(ch), n)
  expect_equal(colnames(ch), c("R_Time", "Intensity"))
  f <- rc_write(c("Time,Signal", paste(ifelse(seq_len(n) == 20, "", t), y, sep = ",")))
  ch <- read_chrom(f)$chromatogram[[1]]
  expect_equal(nrow(ch), n)
  expect_equal(which(is.na(ch$Time)), 20)
  expect_equal(nrow(read_chrom(f, trange = c(0, 1))$chromatogram[[1]]), 20)   #the row without a time is not kept
})

test_that("Only a line with text is taken as the header; rows of numbers before the data are reported (V22, V25)", {
  t <- rc_t; y <- rc_y
  #A line of numbers and missing-value tokens before the data is not a header
  f <- rc_write(c("NA,NA", paste(t, y, sep = ",")))
  ch <- read_chrom(f)$chromatogram[[1]]
  expect_equal(colnames(ch), c("R_Time", "Intensity"))
  expect_equal(nrow(ch), length(t))
  #Numeric rows before the block that is read are no longer dropped silently
  f <- rc_write(c("1,2,3", "4,5,6", "", "Time,Signal", paste(t, y, sep = ",")))
  expect_warning(x <- read_chrom(f), "2 row\\(s\\) of numbers before line 5")
  expect_equal(nrow(x$chromatogram[[1]]), length(t))
  expect_equal(colnames(x$chromatogram[[1]]), c("Time", "Signal"))
  #Header names that are numbers (e.g. wavelengths) are kept
  f <- rc_write(c("Time,254,280", paste(t, y, y / 2, sep = ",")))
  expect_equal(colnames(read_chrom(f)$chromatogram[[1]]), c("Time", "X254", "X280"))
})

test_that("Columns of text (flags, labels) are dropped and all rows are read (V23)", {
  t <- rc_t; y <- rc_y; n <- length(t)
  eu <- function(x) format(x, decimal.mark = ",", trim = TRUE)
  cases <- list(
    flag_all = c("Time,Signal,Flag", paste(t, y, "BB", sep = ",")),
    flag_sparse = c("Time,Signal,Flag", paste(t, y, ifelse(seq_len(n) %% 50 == 0, "event", ""), sep = ",")),
    label_first = c("Sample,Time,Signal", paste("S1", t, y, sep = ",")),
    quoted = c("\"Time\",\"Signal\",\"Flag\"", paste0(t, ",", y, ",\"BB\"")),
    eu = c("Time;Signal;Flag", paste(eu(t), eu(y), "BB", sep = ";")),
    space = c("Time Signal Flag", paste(t, y, "BB")),
    tab_noheader = paste(t, y, "BB", sep = "\t"))
  for(nm in names(cases)) {
    f <- rc_write(cases[[nm]], if(grepl("tab|space", nm)) ".txt" else ".csv")
    r <- rc_capture(read_chrom(f))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(dim(ch), c(n, 2), info = nm)
    expect_equal(colnames(ch), if(nm == "tab_noheader") c("R_Time", "Intensity") else c("Time", "Signal"), info = nm)
    expect_equal(ch[[1]], t, info = nm)
    expect_equal(ch[[2]], y, info = nm)
  }
  #Space-separated decimal-comma data are not mistaken for comma-separated data with a text column
  f <- rc_write(c("Zeit Signal", paste(eu(t), eu(y))), ".txt")
  expect_equal(read_chrom(f)$chromatogram[[1]][[2]], y)
  #... also with a text column, and with a footer that has a text field in a third column
  f <- rc_write(c("Zeit Signal Flag", paste(eu(t), eu(y), ifelse(seq_len(n) %% 2 == 0, "ok", "BB")), "", "End of data"), ".txt")
  r <- rc_capture(read_chrom(f))
  expect_length(r$warnings, 0)
  expect_equal(colnames(r$value$chromatogram[[1]]), c("Zeit", "Signal"))
  expect_equal(r$value$chromatogram[[1]][[2]], y)
})

test_that("Rows that are entirely empty or missing do not split the data (V22, V25)", {
  t <- rc_t; y <- rc_y; n <- length(t)
  for(foot in list(NULL, "End of data")) {   #without a footer (fread) and with one (line parser)
    b <- paste(t, y, sep = ";"); b[c(30, 31)] <- c(";", "NA;NA")
    f <- rc_write(c("Time;Signal", b, foot))
    r <- rc_capture(read_chrom(f))
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(nrow(ch), n)
    expect_equal(colnames(ch), c("Time", "Signal"))
    expect_equal(which(is.na(ch$Time)), c(30, 31))
    #Empty rows before the data (e.g. empty spreadsheet cells) and after it are not data; the header is still found
    f <- rc_write(c("Sample;Synthetic", ";", "Time;Signal", ";", paste(t, y, sep = ";"), ";", foot))
    ch <- read_chrom(f)$chromatogram[[1]]
    expect_equal(colnames(ch), c("Time", "Signal"))
    expect_equal(ch$Time, t)
    expect_equal(ch$Signal, y)
  }
  #'NaN' tokens are read as NA by both readers
  b <- paste(t, y, sep = ","); b[7] <- paste0(t[7], ",NaN")
  fast <- read_chrom(rc_write(c("Time,Signal", b)))$chromatogram
  slow <- read_chrom(rc_write(c("Time,Signal", b, "End of data")))$chromatogram
  expect_identical(fast, slow)
  expect_false(is.nan(fast[[1]]$Signal[7]))
})

test_that("Rows with trailing separators belong to the data block (V25)", {
  t <- rc_t; y <- rc_y; n <- length(t)
  for(every in c(7, 1)) {   #some rows (the first at row 5), or all rows
    f <- rc_write(c("Time,Signal", paste0(t, ",", y, ifelse(seq_len(n) %% every == 5 %% every, ",", ""))))
    r <- rc_capture(read_chrom(f))
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), c("Time", "Signal"))
    expect_equal(ch[[1]], t)
    expect_equal(ch[[2]], y)
  }
})

test_that("The fread() fast path (now also for blank-separated files) and the line parser agree (V27)", {
  t <- rc_t; y <- rc_y
  eu <- function(x) format(x, decimal.mark = ",", trim = TRUE)
  for(s in list(c(",", "."), c(";", ","), c("\t", "."), c(" ", "."), c(" ", ","))) {
    body <- if(s[2] == ",") paste(eu(t), eu(y), sep = s[1]) else paste(t, y, sep = s[1])
    body[c(3, 40)] <- paste0(if(s[2] == ",") eu(t[c(3, 40)]) else t[c(3, 40)], s[1], "NA")
    fast <- read_chrom(rc_write(c(paste("Time", "Signal", sep = s[1]), body)))
    slow <- read_chrom(rc_write(c(paste("Time", "Signal", sep = s[1]), body, "End of data")))   #footer: line parser
    expect_identical(fast$chromatogram, slow$chromatogram)
    expect_equal(fast$chromatogram[[1]][[1]], t)
  }
  #Aligned blank-separated columns
  f <- rc_write(c("   R.Time    Intensity", sprintf("%10.2f %12.3f", t, y)), ".txt")
  expect_equal(read_chrom(f)$chromatogram[[1]][[2]], y)
})

test_that("R code of read_chrom.R is ASCII and has no roxygen lines inside function bodies (V24, V28, V69, V70)", {
  f <- rc_src_file("R", "read_chrom.R")
  expect_length(suppressMessages(tools::showNonASCIIfile(f)), 0)
  ex <- parse(f, keep.source = TRUE)
  src <- readLines(f, warn = FALSE)
  for(i in seq_along(ex)) {
    sr <- attr(ex, "srcref")[[i]]
    if(sr[3] > sr[1]) expect_false(any(grepl("^\\s*#'", src[(sr[1] + 1):sr[3]])), info = as.character(sr[1]))
  }
  #The UTF-8 byte-order mark is still removed
  b <- tempfile(fileext = ".csv")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw("Time,Signal\n0,1\n1,2\n")), b)
  expect_equal(lcqc:::.read_text_lines(b)[1], "Time,Signal")
  expect_equal(colnames(read_chrom(b)$chromatogram[[1]]), c("Time", "Signal"))
})

#--- ANDI/AIA netCDF ---------------------------------------------------------------------------------

test_that("ANDI-MS metadata Type follows test_separation_type, testing for gas first (V15)", {
  base <- tempfile(fileext = ".cdf")
  make_andi_ms(base)
  types <- c("Gas-Liquid Chromatography" = "GC-MS", "Gas-Solid Chromatography" = "GC-MS",
             "Liquid-Solid Chromatography" = "LC-MS", "Liquid-Liquid Chromatography" = "LC-MS", "HPLC" = "LC-MS")
  for(st in names(types)) {
    f <- tempfile(fileext = ".cdf")
    write_nc_classic(f, dims = list(scan_number = 3, point_number = 3),
                     vars = list(scan_acquisition_time = list(dims = "scan_number", type = "double", data = c(60, 61, 62)),
                                 total_intensity = list(dims = "scan_number", type = "double", data = c(10, 20, 15)),
                                 scan_index = list(dims = "scan_number", type = "int", data = 0:2),
                                 point_count = list(dims = "scan_number", type = "int", data = c(1, 1, 1)),
                                 mass_values = list(dims = "point_number", type = "float", data = c(41, 43, 55)),
                                 intensity_values = list(dims = "point_number", type = "float", data = c(10, 20, 15))),
                     gatts = list(test_separation_type = st))
    x <- read_andi(f)
    expect_equal(x$metadata$Type, unname(types[st]), info = st)
    expect_equal(x$metadata$Separation, st)
  }
  expect_equal(read_andi(base)$metadata$Type, "GC-MS")
})

test_that("ANDI files without data points or usable scan times give an error (V17)", {
  f <- tempfile(fileext = ".cdf")
  rc_make_rec_andi(f, numeric(0))
  expect_error(read_andi(f), "no chromatogram data points")
  expect_error(read_chrom(f), "no chromatogram data points")
  g <- tempfile(fileext = ".cdf")
  rc_make_rec_andi(g, c(1, 5, 2, 0, 3))   #the same layout with data is read
  expect_equal(read_andi(g)$chromatogram[[1]]$Intensity, c(1, 5, 2, 0, 3))
  m <- tempfile(fileext = ".cdf")
  write_nc_classic(m, dims = list(scan_number = 3, point_number = 3),
                   vars = list(scan_acquisition_time = list(dims = "scan_number", type = "double", data = rep(9.969209968386869e36, 3)),
                               total_intensity = list(dims = "scan_number", type = "double", data = c(10, 20, 15)),
                               scan_index = list(dims = "scan_number", type = "int", data = 0:2),
                               point_count = list(dims = "scan_number", type = "int", data = c(1, 1, 1)),
                               mass_values = list(dims = "point_number", type = "float", data = c(41, 43, 55)),
                               intensity_values = list(dims = "point_number", type = "float", data = c(10, 20, 15))))
  r <- rc_capture(read_andi(m))
  expect_match(conditionMessage(r$value), "no usable scan times")
  expect_length(r$warnings, 0)
})

test_that("_FillValue masking also works with a text 'missing_value' attribute (V18)", {
  for(tp in c("float", "short")) {
    f <- tempfile(fileext = ".cdf")
    write_nc_classic(f, dims = list(point_number = 5),
                     vars = list(ordinate_values = list(dims = "point_number", type = tp, data = c(1, -1, 3, -1, 5),
                                                        atts = list(`_FillValue` = -1, missing_value = "N/A")),
                                 actual_sampling_interval = list(dims = character(0), type = "float", data = 1)))
    expect_equal(lcqc:::.nc_read(f)$get("ordinate_values"), c(1, NA, 3, NA, 5), info = tp)
    expect_equal(read_andi(f)$chromatogram[[1]]$Intensity, c(1, NA, 3, NA, 5), info = tp)
  }
  #Without _FillValue, the default fill is still masked when 'missing_value' is text
  f <- tempfile(fileext = ".cdf")
  write_nc_classic(f, dims = list(point_number = 3),
                   vars = list(ordinate_values = list(dims = "point_number", type = "float", data = c(1, 9.969209968386869e36, 3),
                                                      atts = list(missing_value = "none"))))
  expect_equal(lcqc:::.nc_read(f)$get("ordinate_values"), c(1, NA, 3))
})

test_that("ANDI-MS: an m/z that matches no recorded ion gives a warning (V19)", {
  f <- tempfile(fileext = ".cdf")
  ref <- make_andi_ms(f)
  expect_warning(x <- read_andi(f, mz = 5000), "No ion signal was found at m/z 5000.00 .*recorded m/z range 41.00-120.00")
  expect_true(all(x$chromatogram[["5000.00"]][[2]] == 0))
  expect_warning(x <- read_andi(f, mz = c(41, 5000, 1)), "m/z 5000.00, 1.00 .*chromatograms are all zero")
  expect_equal(x$chromatogram[["41.00"]][[2]], ref$eic(41))
  expect_length(rc_capture(read_andi(f, mz = c(55, 91)))$warnings, 0)
})

test_that("Truncated ANDI and ANDI-MS files give one 'lcqc_damaged_file' error and no warning (V40, V41)", {
  check_cuts <- function(f, mz = NULL, cuts) {
    ref <- read_andi(f, mz = mz)
    for(k in cuts) {
      r <- rc_capture(read_andi(rc_cut(f, k), mz = mz))
      if(inherits(r$value, "error")) {
        expect_s3_class(r$value, "lcqc_damaged_file")
        expect_match(conditionMessage(r$value), "is truncated or damaged .*copy the original file again")
        expect_length(r$warnings, 0)
      } else {
        #only cuts that leave every value the reader needs intact may load, and then exactly as the intact file
        expect_length(r$warnings, 0)
        expect_identical(r$value$chromatogram, ref$chromatogram)
        expect_identical(r$value$ptable, ref$ptable)
      }
    }
  }
  #Fixed-size chromatography file: cuts in the data, in the peak table and in the header
  a <- tempfile(fileext = ".cdf"); make_andi(a)
  n <- file.size(a)
  check_cuts(a, cuts = c(100, 600, round(n * c(0.3, 0.6, 0.9, 0.97)), n - 4, n - 1))
  expect_error(read_andi(rc_cut(a, n - 20)), class = "lcqc_damaged_file")   #inside the peak names
  expect_error(read_andi(rc_cut(a, 100)), class = "lcqc_damaged_file")      #inside the header
  expect_error(read_chrom(rc_cut(a, round(n * 0.6))), class = "lcqc_damaged_file")
  #ANDI-MS file (TIC and extracted-ion chromatograms)
  m <- tempfile(fileext = ".cdf"); make_andi_ms(m)
  check_cuts(m, mz = c(55, 91), cuts = round(file.size(m) * c(0.2, 0.5, 0.8, 0.95, 0.999)))
  r <- rc_capture(read_andi(rc_cut(m, round(file.size(m) * 0.2))))   #inside the scan times
  expect_s3_class(r$value, "lcqc_damaged_file")
  expect_length(r$warnings, 0)
  #Record (UNLIMITED) layout: missing records are an error, not a shorter chromatogram with a warning
  g <- tempfile(fileext = ".cdf"); rc_make_rec_andi(g, sin(1:301))
  r <- rc_capture(read_andi(rc_cut(g, file.size(g) - 200)))
  expect_s3_class(r$value, "lcqc_damaged_file")
  expect_match(conditionMessage(r$value), "only 251 of 301 data records are present")
  expect_length(r$warnings, 0)
  check_cuts(g, cuts = c(file.size(g) - 1, round(file.size(g) * c(0.5, 0.9))))
})

test_that("Truncated netCDF record layouts written by ncdf4 give one 'lcqc_damaged_file' error (V41)", {
  skip_if_not_installed("ncdf4")
  #Fixed 'ordinate_values' and an UNLIMITED peak table
  f <- tempfile(fileext = ".cdf")
  dpk <- ncdf4::ncdim_def("peak_number", "", 1:3, unlim = TRUE, create_dimvar = FALSE)
  dst <- ncdf4::ncdim_def("_31_byte_string", "", 1:31, create_dimvar = FALSE)
  dpt <- ncdf4::ncdim_def("point_number", "", 1:101, create_dimvar = FALSE)
  vv <- list(ncdf4::ncvar_def("ordinate_values", "", dpt, prec = "float"),
             ncdf4::ncvar_def("actual_sampling_interval", "", list(), prec = "float"),
             ncdf4::ncvar_def("peak_retention_time", "", dpk, prec = "float"),
             ncdf4::ncvar_def("peak_name", "", list(dst, dpk), prec = "char"),
             ncdf4::ncvar_def("peak_area", "", dpk, prec = "double"))
  nc <- ncdf4::nc_create(f, vv)
  ncdf4::ncvar_put(nc, vv[[1]], round(100 * sin(seq(0, 10, length.out = 101)), 2))
  ncdf4::ncvar_put(nc, vv[[2]], 0.5)
  ncdf4::ncvar_put(nc, vv[[3]], c(10, 20, 30), start = 1, count = 3)
  ncdf4::ncvar_put(nc, vv[[4]], c("Alpha", "Beta", "Gamma"), start = c(1, 1), count = c(31, 3))
  ncdf4::ncvar_put(nc, vv[[5]], c(1, 2, 3), start = 1, count = 3)
  ncdf4::nc_close(nc)
  n <- file.size(f)
  for(k in c(round(n * c(0.5, 0.75, 0.95)), n - 30, n - 1)) {
    r <- rc_capture(read_andi(rc_cut(f, k)))
    expect_s3_class(r$value, "lcqc_damaged_file")
    expect_length(r$warnings, 0)
  }
  #Two record variables: only the padding of the last one may be missing
  f2 <- tempfile(fileext = ".cdf")
  dpt <- ncdf4::ncdim_def("point_number", "", 1:51, unlim = TRUE, create_dimvar = FALSE)
  vv <- list(ncdf4::ncvar_def("ordinate_values", "", dpt, prec = "float"),
             ncdf4::ncvar_def("raw_data_retention", "", dpt, prec = "short"))
  nc <- ncdf4::nc_create(f2, vv)
  ncdf4::ncvar_put(nc, vv[[1]], sin(1:51), start = 1, count = 51)
  ncdf4::ncvar_put(nc, vv[[2]], 0:50, start = 1, count = 51)
  ncdf4::nc_close(nc)
  ref <- read_andi(f2)
  expect_identical(read_andi(rc_cut(f2, file.size(f2) - 2))$chromatogram, ref$chromatogram)
  expect_error(read_andi(rc_cut(f2, file.size(f2) - 3)), class = "lcqc_damaged_file")
})

#--- Format detection, documentation and examples ----------------------------------------------------

test_that("chrom_format() reports CDF-5 (any extension) and netCDF-4 files with netCDF extensions as 'andi' (V20, V73)", {
  for(ext in c(".bin", ".dat", ".cdf", "")) {
    f <- tempfile(fileext = ext)
    writeBin(c(charToRaw("CDF"), as.raw(5), raw(60)), f)
    expect_equal(chrom_format(f), "andi", info = ext)
  }
  h5 <- c(as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0D, 0x0A, 0x1A, 0x0A)), raw(200))
  for(ext in c(".cdf", ".nc", ".netcdf", ".nc4", ".cdf4")) {
    f <- tempfile(fileext = ext); writeBin(h5, f)
    expect_equal(chrom_format(f), "andi", info = ext)
  }
  f <- tempfile(fileext = ".h5"); writeBin(h5, f)
  expect_true(is.na(chrom_format(f)))
  for(ext in c(".dat", ".asc", ".xy", ".tsv")) {
    f <- rc_write(c("Time\tSignal", paste(rc_t, rc_y, sep = "\t")), ext)
    expect_equal(chrom_format(f), "delim", info = ext)
    expect_equal(nrow(read_chrom(f)$chromatogram[[1]]), length(rc_t))
  }
})

test_that("The synthetic example files of the documentation are read (V72)", {
  a <- system.file("extdata", "synthetic_andi.cdf", package = "lcqc")
  d <- system.file("extdata", "synthetic_delim.csv", package = "lcqc")
  expect_true(file.exists(a) && file.exists(d))
  expect_equal(chrom_format(a), "andi")
  expect_equal(chrom_format(d), "delim")
  x <- read_andi(a)
  expect_named(x$chromatogram, "UV 254 nm")
  expect_equal(nrow(x$chromatogram[[1]]), 601)
  expect_equal(x$ptable[["Peak Table"]]$RTime, c(1.5, 3.2, 3.6, 6))
  expect_equal(nrow(read_andi(a, trange = c(3, 4))$ptable[["Peak Table"]]), 2)
  r <- rc_capture(read_chrom(d))
  expect_length(r$warnings, 0)
  ch <- r$value$chromatogram[[1]]
  expect_equal(colnames(ch), c("Time_min", "Signal_mAU"))
  expect_equal(nrow(ch), 601)
  expect_equal(ch[[2]], x$chromatogram[[1]]$Intensity, tolerance = 1e-4)
})
#Regression tests for fix round 3, lane RC (R/read_chrom.R): delimited text with columns of text, empty named
#columns, and metadata or footer lines. All files are synthetic and written to temporary files here.

rc3_capture <- function(expr) {
  w <- character(0)
  v <- withCallingHandlers(tryCatch(expr, error = function(e) e),
                           warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  list(value = v, warnings = w)
}
rc3_write <- function(lines, ext = ".txt") {
  f <- tempfile(fileext = ext)
  writeLines(lines, f)
  f
}
rc3_t <- seq(0, 10, by = 0.5)
rc3_y <- round(1000 + 100 * sin(rc3_t), 3)
rc3_eu <- function(x) sub(".", ",", format(x, trim = TRUE), fixed = TRUE)

test_that("Tab-separated files with an empty or sparse named column keep their header names (A08, A10)", {
  t <- rc3_t; y <- rc3_y; n <- length(t)
  cases <- list(
    empty_mid = list(c("Time (min)\tStep (s)\tValue (mAU)", paste(t, "", y, sep = "\t")), c("Time_min", "Value_mAU")),
    empty_mid_plain = list(c("Time\tStep\tValue", paste(t, "", y, sep = "\t")), c("Time", "Value")),
    empty_last = list(c("Time (min)\tSignal (mAU)\tRemark", paste0(t, "\t", y, "\t")), c("Time_min", "Signal_mAU")),
    empty_last_comment = list(c("Time\tSignal\tComment", paste0(t, "\t", y, "\t")), c("Time", "Signal")),
    empty_mid_eu = list(c("Time (min)\tStep (s)\tValue (mAU)", paste(rc3_eu(t), "", rc3_eu(y), sep = "\t")), c("Time_min", "Value_mAU")),
    sparse_flag = list(c("Time\tSignal\tFlag", paste(t, y, ifelse(seq_len(n) %% 5 == 0, "BB", ""), sep = "\t")), c("Time", "Signal")),
    empty_numcol = list(c("Time\tSig1\tSig2", paste(t, "", y, sep = "\t")), c("Time", "Sig2")))
  for(nm in names(cases)) {
    r <- rc3_capture(read_chrom(rc3_write(cases[[nm]][[1]])))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), cases[[nm]][[2]], info = nm)
    expect_equal(ch[[1]], t, info = nm)
    expect_equal(ch[[2]], y, info = nm)
  }
  #Two signals with an empty column between them
  f <- rc3_write(c("Time\tA\tStep\tB", paste(t, y, "", y / 2, sep = "\t")))
  ch <- read_chrom(f)$chromatogram[[1]]
  expect_equal(colnames(ch), c("Time", "A", "B"))
  expect_equal(ch$B, y / 2)
  #Blanks still win when they give more numeric columns (tab and blanks mixed in the data rows)
  f <- rc3_write(paste0(t, "\t", y, " ", y / 2, "\t", y / 4))
  ch <- read_chrom(f)$chromatogram[[1]]
  expect_equal(ncol(ch), 4)
  expect_equal(ch[[4]], y / 4)
})

test_that("A tab file whose text column first holds text after line 1000 is read in full (A06, A08)", {
  n <- 1500
  t <- round(seq(0, by = 0.01, length.out = n), 2); y <- round(1000 + 100 * sin(t), 3)
  fl <- ifelse(seq_len(n) > 1100 & seq_len(n) %% 7 == 0, "late", "")
  for(pos in c("mid", "last")) {
    body <- if(pos == "mid") paste(t, fl, y, sep = "\t") else paste(t, y, fl, sep = "\t")
    h <- if(pos == "mid") "Time\tFlag\tSignal" else "Time\tSignal\tFlag"
    r <- rc3_capture(read_chrom(rc3_write(c(h, body))))
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(dim(ch), c(n, 2), info = pos)
    expect_equal(colnames(ch), c("Time", "Signal"), info = pos)
    expect_equal(ch$Signal, y, info = pos)
  }
})

test_that("Decimal-comma files with a text column never give numbers split at their decimal commas (A09)", {
  t <- rc3_t; y <- rc3_y; n <- length(t)
  et <- rc3_eu(t); ey <- rc3_eu(y)
  #A metadata line with a number in the text column's place; tab, ';' and blanks as separator
  for(s in c("\t", ";", " ")) {
    hdr <- if(s == " ") "Time Flag Signal" else paste("Time (min)", "Flag", "Signal (mAU)", sep = s)
    f <- rc3_write(c(paste("Injection Volume", "10", "uL", sep = s), hdr, paste(et, "BB", ey, sep = s)))
    r <- rc3_capture(read_chrom(f))
    if(inherits(r$value, "error")) {
      expect_match(conditionMessage(r$value), "Could not find", info = s)
    } else {
      ch <- r$value$chromatogram[[1]]
      expect_equal(ch[[1]], t, info = s)
      expect_equal(ch[[2]], y, info = s)
      expect_length(r$warnings, 0)
    }
  }
  #These files are now read correctly, with their header names (tab and ';')
  for(s in c("\t", ";")) {
    f <- rc3_write(c(paste("Injection Volume", "10", "uL", sep = s), paste("Time (min)", "Flag", "Signal (mAU)", sep = s),
                     paste(et, "BB", ey, sep = s)))
    ch <- read_chrom(f)$chromatogram[[1]]
    expect_equal(colnames(ch), c("Time_min", "Signal_mAU"), info = s)
    expect_equal(ch$Signal_mAU, y, info = s)
  }
  #A label column that mixes peak numbers and codes: never the integer and decimal parts of the numbers
  lab <- rep("", n); lab[c(5, 6, 7)] <- c("1", "BB", "BB"); lab[c(12, 13)] <- c("2", "BV")
  f <- rc3_write(c("Zeit (min);Peak;Signal (mAU)", paste(et, lab, ey, sep = ";")), ".csv")
  r <- rc3_capture(read_chrom(f))
  if(!inherits(r$value, "error")) {
    ch <- r$value$chromatogram[[1]]
    expect_true(all(ch[[1]] %in% t))
    expect_equal(ch[[2]], y[match(ch[[1]], t)])
    if(nrow(ch) < n) expect_true(length(r$warnings) > 0)   #rows that were not read are reported
  }
  #A genuine comma-separated file whose comment column holds a text like '2 of 3' is still read in full
  com <- rep("", n); com[4] <- "2 of 3"; com[9] <- "baseline"
  f <- rc3_write(c("Time,Signal,Comment", paste(t, y, com, sep = ",")), ".csv")
  r <- rc3_capture(read_chrom(f))
  expect_length(r$warnings, 0)
  expect_equal(r$value$chromatogram[[1]]$Signal, y)
  expect_equal(colnames(r$value$chromatogram[[1]]), c("Time", "Signal"))
})

test_that("A number in a metadata or footer line does not hide a column of text (A06)", {
  t <- rc3_t; y <- rc3_y
  cases <- list(
    meta_csv = c("Injection Volume,10,uL", "Time,Flag,Signal", paste(t, "BB", y, sep = ",")),
    meta_points = c("Points,21", "Time,Flag,Signal", paste(t, "BB", y, sep = ",")),
    footer_semi = c("Time;Flag;Signal", paste(t, "BB", y, sep = ";"), "Total area;12345.6;mAU*s"),
    meta_last = c("Detector,nm,254", "Time,Signal,Flag", paste(t, y, "BB", sep = ",")))
  for(nm in names(cases)) {
    r <- rc3_capture(read_chrom(rc3_write(cases[[nm]], ".csv")))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), c("Time", "Signal"), info = nm)
    expect_equal(ch$Time, t, info = nm)
    expect_equal(ch$Signal, y, info = nm)
  }
})

test_that("No 'rows of numbers before line' warning for metadata lines when a text column is ignored (A11)", {
  t <- rc3_t; y <- rc3_y
  for(s in c(",", "\t")) {
    f <- rc3_write(c(paste("Points", "21", sep = s), paste("Flag", "Time", "Signal", sep = s), paste("BB", t, y, sep = s)))
    r <- rc3_capture(read_chrom(f))
    expect_length(r$warnings, 0)
    expect_equal(colnames(r$value$chromatogram[[1]]), c("Time", "Signal"))
    expect_equal(r$value$chromatogram[[1]]$Signal, y)
  }
  f <- rc3_write(c("Sampling Rate,10", "Points,21", "Detector,FID", "Flag,Time,Signal", paste("BB", t, y, sep = ",")), ".csv")
  expect_length(rc3_capture(read_chrom(f))$warnings, 0)
  #Real rows of numbers before the data block are still reported
  f <- rc3_write(c("x,1,2", "x,2,3", "Flag,Time,Signal", paste("BB", t, y, sep = ",")), ".csv")
  expect_warning(x <- read_chrom(f), "2 row\\(s\\) of numbers before line")
  expect_equal(x$chromatogram[[1]]$Signal, y)
})
#Regression tests for fix round 4, lane RC (R/read_chrom.R): UTF-16 (Unicode) Shimadzu ASCII exports read through
#read_chrom() (complete, cut short, long file names), and delimited text with a column of text (dates, comments,
#labels) next to a metadata line. All files are synthetic or bundled examples, written to temporary files here.

rc4_capture <- function(expr) {
  w <- character(0)
  v <- withCallingHandlers(tryCatch(suppressMessages(expr), error = function(e) e),
                           warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  if(!inherits(v, "error")) attr(v, "format") <- NULL
  list(value = v, warnings = w)
}
rc4_write <- function(lines, ext = ".txt") {
  f <- tempfile(fileext = ext)
  writeLines(lines, f)
  f
}
#Text as UTF-16 (little- or big-endian, with a byte-order mark), optionally cut after a fraction of its bytes
rc4_utf16 <- function(text, path, enc = "UTF-16LE", cut = NULL) {
  b <- c(if(enc == "UTF-16LE") as.raw(c(0xFF, 0xFE)) else as.raw(c(0xFE, 0xFF)), iconv(text, "UTF-8", enc, toRaw = TRUE)[[1]])
  if(!is.null(cut)) b <- b[seq_len(cut)]
  con <- file(path, "wb"); on.exit(close(con))
  writeBin(b, con)
  path
}
rc4_example <- function(name) {
  f <- system.file("extdata", name, package = "lcqc")
  skip_if(!nzchar(f), paste("bundled example", name, "not found"))
  f
}
rc4_crlf <- function(lines) paste0(paste(lines, collapse = "\r\n"), "\r\n")
rc4_t <- seq(0, 10, by = 0.5)
rc4_y <- round(1000 + 100 * sin(rc4_t), 3)
rc4_eu <- function(x) sub(".", ",", format(x, trim = TRUE), fixed = TRUE)

test_that("Complete UTF-16 Shimadzu exports read through read_chrom() like the original file (A04, A09)", {
  for(nm in c("exlc_shim1.txt", "exgcms_shim1.txt")) {
    f <- rc4_example(nm)
    ref <- rc4_capture(read_chrom(f))
    expect_false(inherits(ref$value, "error"), info = nm)
    for(enc in c("UTF-16LE", "UTF-16BE")) {
      d <- tempfile("rc4_"); dir.create(d)
      g <- rc4_utf16(rc4_crlf(readLines(f, warn = FALSE)), file.path(d, paste0("Unicode copy ", nm)), enc)
      expect_identical(lcqc:::.shim_ascii_mode(g), lcqc:::.shim_ascii_mode(f), info = paste(nm, enc))
      r <- rc4_capture(read_chrom(g))
      #(warnings may differ: some bundled examples lack a final line break, which the copies have)
      expect_identical(r$value, ref$value, info = paste(nm, enc))
      unlink(d, recursive = TRUE)
    }
  }
  expect_identical(lcqc:::.shim_ascii_mode(rc4_example("exgcms_shim1.txt")), "gcms")
  expect_identical(lcqc:::.shim_ascii_mode(rc4_example("exlc_shim1.txt")), "lc")
})

test_that("A UTF-16 export cut short is reported as damaged by read_chrom(), naming the user's file (A04, A09)", {
  lc <- readLines(rc4_example("exlc_shim1.txt"), warn = FALSE)
  gm <- readLines(rc4_example("exgcms_shim1.txt"), warn = FALSE)
  #(a) cut inside the chromatogram data
  d <- tempfile("rc4_"); dir.create(d)
  txt <- rc4_crlf(lc)
  g <- rc4_utf16(txt, file.path(d, "My Export (cut).txt"), cut = 2L * floor(nchar(txt) * 0.7))
  r <- rc4_capture(read_chrom(g))
  expect_s3_class(r$value, "lcqc_damaged_file")
  expect_match(conditionMessage(r$value), "'My Export (cut).txt'", fixed = TRUE)
  #(b) cut in the middle of a line before the chromatograms: in the last peak-table row of an LC export, and in the
  #similarity table of a GC-MS export. read_chrom() gives the same damaged-file message as read_shim() and as for the
  #same cut in an ANSI file
  first_chrom <- function(x) grep("^\\[(MS Chromatogram|Chromatogram|LC Chromatogram|PDA Multi Chromatogram)", x)[1]
  cases <- list(lc = list(lc, "lc"), gcms = list(gm, "gcms"))
  for(cs in names(cases)) {
    x <- cases[[cs]][[1]]
    k <- max(which(nchar(x[seq_len(first_chrom(x) - 1)]) > 20 & grepl("\t", x[seq_len(first_chrom(x) - 1)])))
    if(cs == "gcms") k <- grep("^\\[MS Similarity Search Results", x)[1] + 2   #the similarity table's column names
    part <- paste0(paste(x[seq_len(k - 1)], collapse = "\r\n"), "\r\n", substr(x[k], 1, floor(nchar(x[k]) / 2)))
    ga <- file.path(d, paste0("ansi_", cs, ".txt")); writeBin(charToRaw(part), ga)
    ra <- rc4_capture(read_chrom(ga))
    expect_s3_class(ra$value, "lcqc_damaged_file")
    for(enc in c("UTF-16LE", "UTF-16BE")) {
      nm <- paste0("Unicode ", cs, " ", enc, ".txt")
      g <- rc4_utf16(part, file.path(d, nm), enc)
      r <- rc4_capture(read_chrom(g))
      rs <- rc4_capture(read_shim(g, mode = cases[[cs]][[2]]))
      expect_s3_class(r$value, "lcqc_damaged_file")
      expect_match(conditionMessage(r$value), paste0("'", nm, "'"), fixed = TRUE)
      expect_identical(conditionMessage(r$value), conditionMessage(rs$value), info = paste(cs, enc))
      expect_identical(sub(nm, "<file>", conditionMessage(r$value), fixed = TRUE),
                       sub(basename(ga), "<file>", conditionMessage(ra$value), fixed = TRUE), info = paste(cs, enc))
    }
  }
  unlink(d, recursive = TRUE)
  expect_length(list.files(tempdir(), pattern = "^lcqc_utf16_"), 0)
})

test_that("A UTF-16 export with a long file name is read by read_chrom() (A06, A10, A14)", {
  f <- rc4_example("exlc_shim1.txt")
  d <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  #a name that fits the 260-character path limit of Windows, but not inside a temporary folder of the same length
  n <- min(240L, 250L - nchar(d))
  skip_if(n < 60L, "temporary folder path too long for this test")
  nm <- paste0(substr(strrep("Sample_", 40), 1, n - 4), ".txt")
  g <- rc4_utf16(rc4_crlf(readLines(f, warn = FALSE)), file.path(d, nm))
  on.exit(unlink(g), add = TRUE)
  skip_if(!file.exists(g), "could not create a file with a long name here")
  r <- rc4_capture(read_chrom(g))
  expect_false(inherits(r$value, "error"))
  expect_identical(r$value, rc4_capture(read_chrom(f))$value)
  #the same name cut short: damaged, naming the file
  b <- readBin(g, "raw", file.size(g)); writeBin(b[seq_len(2L * floor(length(b) * 0.35))], g)
  r <- rc4_capture(read_chrom(g))
  expect_s3_class(r$value, "lcqc_damaged_file")
  expect_match(conditionMessage(r$value), nm, fixed = TRUE)
})

test_that("A metadata line that puts a number in a column of text is not taken as column names (A05)", {
  t <- rc4_t; y <- rc4_y
  cases <- list(
    tab = c("Injection Volume\t10\tuL", paste(t, "ok", y, sep = "\t")),
    tab_two_meta = c("Sample\tabc", "Injection Volume\t10\tuL", paste(t, "ok", y, sep = "\t")),
    tab_eu = c("Injection Volume\t10\tuL", paste(rc4_eu(t), "ok", rc4_eu(y), sep = "\t")),
    semicolon = c("Injection Volume;10;uL", paste(t, "ok", y, sep = ";")),
    comma = c("Injection Volume,10,uL", paste(t, "ok", y, sep = ",")))
  for(nm in names(cases)) {
    r <- rc4_capture(read_chrom(rc4_write(cases[[nm]])))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), c("R_Time", "Intensity"), info = nm)
    expect_equal(ch[[1]], t, info = nm)
    expect_equal(ch[[2]], y, info = nm)
  }
  #Real headers with wavelengths as names are kept
  hdrs <- list(
    wl = list(c("Time\t254\t280", paste(t, y, 2 * y, sep = "\t")), c("Time", "X254", "X280")),
    wl_after_meta = list(c("Injection Volume\t10\tuL", "Time\t254\t280", paste(t, y, 2 * y, sep = "\t")), c("Time", "X254", "X280")),
    wl_flag = list(c("Time\t254\tFlag\t280", paste(t, y, "BB", 2 * y, sep = "\t")), c("Time", "X254", "X280")),
    wl_csv = list(c("Time,254", paste(t, y, sep = ",")), c("Time", "X254")),
    named_flag = list(c("Injection Volume\t10\tuL", "Time\tFlag\tSignal", paste(t, "ok", y, sep = "\t")), c("Time", "Signal")))
  for(nm in names(hdrs)) {
    ch <- read_chrom(rc4_write(hdrs[[nm]][[1]]))$chromatogram[[1]]
    expect_equal(colnames(ch), hdrs[[nm]][[2]], info = nm)
    expect_equal(ch[[2]], y, info = nm)
  }
})

test_that("Comma-separated files with a text column such as '01 Mar 2024' or '2 of 3' are read (A07)", {
  t <- rc4_t; y <- rc4_y
  one <- rep("", length(t)); one[4] <- "2 of 3"
  two <- one; two[9] <- "1 h 5"
  cases <- list(
    date_mid = c("Time,Date,Signal", paste(t, "01 Mar 2024", y, sep = ",")),
    date_first = c("Date,Time,Signal", paste("01 Mar 2024", t, y, sep = ",")),
    x_of_y = c("Time,Vial,Signal", paste(t, "2 of 3", y, sep = ",")),
    position = c("Time,Position,Signal", paste(t, "12 A 1", y, sep = ",")),
    date_time = c("Time,Acquired,Signal", paste(t, sprintf("01 Mar 2024 10:15:%02d", seq_along(t)), y, sep = ",")),
    quoted = c("\"Time\",\"Date\",\"Signal\"", paste0("\"", t, "\",\"01 Mar 2024\",\"", y, "\"")),
    one_comment = c("Time,Signal,Comment", paste(t, y, one, sep = ",")),
    two_comments = c("Time,Signal,Comment", paste(t, y, two, sep = ",")),
    metadata = c("Wavelength,254,nm", "Date,Time,Signal", paste("01 Mar 2024", t, y, sep = ",")))
  for(nm in names(cases)) {
    r <- rc4_capture(read_chrom(rc4_write(cases[[nm]], ".csv")))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), c("Time", "Signal"), info = nm)
    expect_equal(ch$Time, t, info = nm)
    expect_equal(ch$Signal, y, info = nm)
  }
  #Decimal-comma files with a text column are still not split at their decimal commas
  fl <- ifelse(seq_along(t) %% 5 == 0, "BB", "VV")
  for(s in c("\t", ";")) {
    f <- rc4_write(c(paste("Injection Volume", "10", "uL", sep = s), paste("Time (min)", "Flag", "Signal (mAU)", sep = s),
                     paste(rc4_eu(t), fl, rc4_eu(y), sep = s)))
    r <- rc4_capture(read_chrom(f))
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), c("Time_min", "Signal_mAU"), info = s)
    expect_equal(ch[[1]], t, info = s)
    expect_equal(ch[[2]], y, info = s)
  }
})

test_that("Tab-separated files with a per-row text column such as '01 Mar 2024' give the right values (A08)", {
  t <- rc4_t; y <- rc4_y
  days <- sprintf("%02d Mar 2024", (seq_along(t) * 11) %% 28 + 1)   #day numbers that go up and down
  cases <- list(
    date_meta = list(c("Wavelength\t254\tnm", "Date\tTime\tSignal", paste("01 Mar 2024", t, y, sep = "\t")), c("Time", "Signal")),
    date_meta_days = list(c("Wavelength\t254\tnm", "Date\tTime\tSignal", paste(days, t, y, sep = "\t")), c("Time", "Signal")),
    date_no_meta = list(c("Date\tTime\tSignal", paste("01 Mar 2024", t, y, sep = "\t")), c("Time", "Signal")),
    date_mid = list(c("Wavelength\t254\tnm", "Time\tDate\tSignal", paste(t, "01 Mar 2024", y, sep = "\t")), c("Time", "Signal")),
    date_last = list(c("Wavelength\t254\tnm", "Time\tSignal\tDate", paste(t, y, "01 Mar 2024", sep = "\t")), c("Time", "Signal")),
    label = list(c("Label\tTime\tSignal", paste("Peak 1", t, y, sep = "\t")), c("Time", "Signal")))
  for(nm in names(cases)) {
    r <- rc4_capture(read_chrom(rc4_write(cases[[nm]][[1]])))
    expect_false(inherits(r$value, "error"), info = nm)
    expect_length(r$warnings, 0)
    ch <- r$value$chromatogram[[1]]
    expect_equal(colnames(ch), cases[[nm]][[2]], info = nm)
    expect_equal(ch[[1]], t, info = nm)
    expect_equal(ch[[2]], y, info = nm)
  }
  #Blanks still win when they give more numeric columns (tab and blanks mixed in the data rows)
  ch <- read_chrom(rc4_write(paste0(t, "\t", y, " ", y / 2, "\t", y / 4)))$chromatogram[[1]]
  expect_equal(ncol(ch), 4)
  expect_equal(ch[[4]], y / 4)
})

#--- The app's CSV File source (review of 1.0.2: M15, T6-T8) ---------------------------------------------------------

test_that("The app's CSV reader takes ANSI and UTF-16 text, missing-value marks and the largest table, and names unfit separators", {
  app <- system.file("shiny-app", "utils", package = "lcqc")
  skip_if(!nzchar(app), "Shiny app files not found")
  e <- new.env()
  for (f in c("lcqc_adapter.R", "data_loading.R")) {
    code <- readLines(file.path(app, f), warn = FALSE, encoding = "UTF-8")
    eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e)
  }
  msgs <- character(0)
  e$show_error <- e$show_warning <- function(session, message) msgs <<- c(msgs, message)
  e$showNotification <- function(ui, ...) msgs <<- c(msgs, ui)
  rd <- function(lines, sep = ",", dec = ".", header = TRUE, enc = "latin1", bom = raw(0)) {
    f <- tempfile(fileext = ".csv")
    writeBin(c(bom, iconv(paste0(paste(lines, collapse = "\r\n"), "\r\n"), "UTF-8", enc, toRaw = TRUE)[[1]]), f)
    msgs <<- character(0)
    suppressMessages(e$read_data(f, header, sep, dec, NULL, name = "f.csv"))
  }
  t <- seq(0, 2, by = 0.01)
  num <- function(x, dec = ".") sub(".", dec, sprintf("%.3f", x), fixed = TRUE)
  #ANSI text with a non-ASCII letter in the column names (semicolons, decimal commas), and UTF-16 text
  x <- rd(c("Zeit [min];Signal [\u00b5V]", paste(num(t, ","), num(sin(t) + 2, ","), sep = ";")), ";", ",")
  expect_equal(dim(x), c(length(t), 2L))
  expect_match(msgs, "was read as", all = FALSE)
  x <- rd(c("Time,Signal", paste(num(t), num(sin(t) + 2), sep = ",")), enc = "UTF-16LE", bom = as.raw(c(0xFF, 0xFE)))
  expect_equal(x$Signal, as.numeric(num(sin(t) + 2)))
  #Turkish and Cyrillic ANSI text is recognised on a computer with a Western European, Turkish or Cyrillic code page
  if(lcqc:::.ansi_encoding() %in% c("CP1252", "CP1254", "CP1251")) {
    x <- rd(c("Zaman (dk);Yo\u011funluk \u015fiddeti", paste(num(t, ","), num(sin(t) + 2, ","), sep = ";")), ";", ",", enc = "CP1254")
    expect_match(names(x)[2], "\u015fiddeti", fixed = TRUE)
    x <- rd(c("\u0412\u0440\u0435\u043c\u044f (\u043c\u0438\u043d);\u0421\u0438\u0433\u043d\u0430\u043b", paste(num(t, ","), num(sin(t) + 2, ","), sep = ";")),
            ";", ",", enc = "CP1251")
    expect_match(names(x)[1], "\u0412\u0440\u0435\u043c\u044f", fixed = TRUE)
    expect_equal(lcqc:::.ansi_guess(iconv("Probe \u00e4\u00f6\u00fc", "UTF-8", "latin1")), lcqc:::.ansi_encoding())
  }
  #a small table after the chromatogram, and 'n.a.' in the first data row
  x <- rd(c("Time,Signal", paste(num(t), num(sin(t) + 2), sep = ","), "", "RT,Area", "1.0,88.6", "1.5,12"))
  expect_equal(nrow(x), length(t))
  x <- rd(c("Time\tStep\tValue", paste(num(t), c("n.a.", rep("0.1", length(t) - 1)), num(sin(t) + 2), sep = "\t")), "\\t")
  expect_true(all(vapply(x, is.numeric, logical(1))))
  #a long file of plain ASCII text is read from the file itself: the same table as from its lines (here with a byte-order mark)
  t2 <- seq(0, 60, length.out = 6000)
  long <- c("Time,Signal", paste(num(t2), num(sin(t2) + 2), sep = ","), "", "RT,Area", "1.0,88.6", "1.5,12")
  x <- rd(long)
  expect_equal(nrow(x), length(t2))
  expect_match(msgs, "the lines of numbers after it were skipped", fixed = TRUE, all = FALSE)
  expect_identical(x, rd(long, bom = as.raw(c(0xEF, 0xBB, 0xBF))))
  x <- rd(c("n.a.,1", long[2:6001]), header = FALSE)
  expect_true(is.numeric(x[[1]]) && is.na(x[1, 1]) && nrow(x) == 6001)
  #separators that do not fit the file: the ones it seems to use are named
  x <- rd(paste(num(t, ","), num(sin(t) + 2, ","), sep = ";"), ",", ".")
  expect_match(msgs, "'Semicolon' as the Column Separator and 'Comma' as the Decimal Separator", fixed = TRUE, all = FALSE)
  x <- rd(paste(num(t), num(sin(t) + 2), sep = ","), ",", ".", header = TRUE)
  expect_match(msgs, "Untick Header Row", fixed = TRUE, all = FALSE)
})
