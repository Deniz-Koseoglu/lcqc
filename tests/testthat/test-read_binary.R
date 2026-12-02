#Tests for native instrument-file import: Shimadzu binary (.lcd/.gcd/.qgd), ANDI/AIA netCDF, delimited text,
#format detection and dispatch.
#
#Sections 1-7 are self-contained: synthetic Shimadzu files are written at test time by helper-cfb.R and
#helper-shimadzu.R, netCDF files by helper-netcdf.R, so the whole binary stack (OLE2 container, decoders,
#format readers, peak tables, metadata) runs on CI and in R CMD check. Sections 8-9 use real instrument files
#and the vendor's ASCII exports of the same runs when they are available (see helper-groundtruth.R for the
#environment variables) and are skipped otherwise. Finding numbers (Fnn) refer to the review of the readers.

skip_unless_full_tests()

quiet <- function(expr) { utils::capture.output(res <- suppressWarnings(expr)); res }  #no printing, no warnings
quiet_out <- function(expr) { utils::capture.output(res <- expr); res }                 #no printing, warnings kept
local_tz <- function(tz, envir = parent.frame()) withr::local_envvar(TZ = tz, .local_envir = envir)
#Result of read_shim_bin() with 'Data File Name' blanked (to compare copies of a file under other names)
same_name <- function(x) { if(is.list(x$metadata)) x$metadata[["Data File Name"]] <- "-"; x }

#--- 1. Low-level decoders --------------------------------------------------------------

test_that("RC delta-compressed blocks decode to the expected values", {
  #Tokens: +5, -13 (0x13), 0, +256 (0x2100), -3840 (0x3100), pad (0x82), +256 (0x400100)
  payload <- as.raw(c(0x05, 0x13, 0x00, 0x21, 0x00, 0x31, 0x00, 0x82, 0x40, 0x01, 0x00))
  u16 <- function(x) writeBin(as.integer(x), raw(), size = 2, endian = "little")
  seg <- c(u16(length(payload)), payload, u16(length(payload)))
  L <- 24 + length(seg)
  block <- c(charToRaw("RC"), raw(2), u16(1), raw(2), u16(6), raw(2), u16(L), raw(10), seg)
  m <- lcqc:::.sz_decode_rc(c(block, block))
  expect_equal(dim(m), c(2L, 6L))
  expect_equal(m[1, ], c(5, -8, -8, 248, -3592, -3336))
  expect_equal(m[2, ], m[1, ])
  if(requireNamespace("chromConverter", quietly = TRUE)) {
    tf <- tempfile(); writeBin(block, tf); con <- file(tf, "rb"); on.exit(close(con))
    ref <- get("decode_sz_block", asNamespace("chromConverter"))(con)
    expect_equal(m[1, 1:5], ref[1:5])
  }
  #The test encoder (helper-cfb.R) round-trips 1- to 4-byte tokens
  v <- c(5, -8, 300, 70000, -2e6, 2e8, 0, 0, 1)
  expect_equal(as.vector(lcqc:::.sz_decode_rc(rc_block(v, segmax = 4))), v)
})

test_that("RC blocks longer than 65,535 bytes and values are decoded completely (F04)", {
  #One 2D detector block: value count and block length are 32-bit header fields
  v <- round(20000 * sin(seq_len(70000) / 900))
  b <- rc_block(v, hdr4 = 10L, segmax = 256L)
  expect_gt(readBin(b[13:16], "integer", size = 4, endian = "little"), 65535)
  m <- lcqc:::.sz_decode_rc(b, keep_nvals = TRUE)
  expect_equal(attr(m, "nvals"), 70000)
  expect_identical(lcqc:::.sz_rc_concat(m), v)
  #A block whose length modulo 65,536 is below the 24-byte header (a 16-bit length field reads as 'no block')
  n <- 65258; v2 <- as.numeric(seq_len(n) %% 10)
  b2 <- rc_block(v2, segmax = 1000L)
  expect_lt(readBin(b2[13:16], "integer", size = 4, endian = "little") %% 65536, 24)
  expect_identical(lcqc:::.sz_rc_concat(lcqc:::.sz_decode_rc(b2, keep_nvals = TRUE)), v2)
  #A block cut short by the end of the stream is decoded as far as it goes
  r <- lcqc:::.sz_rc_concat(lcqc:::.sz_decode_rc(b[1:(length(b) - 1000)], keep_nvals = TRUE))
  expect_gt(length(r), 60000); expect_lt(length(r), 70000)
  expect_identical(r, v[seq_along(r)])
  #A damaged value count cannot request a huge matrix
  bad <- b; bad[9:12] <- cfbw_u32(2e9)
  expect_lte(ncol(lcqc:::.sz_decode_rc(bad)), length(bad))
})

test_that("RC streams of many blocks: chunked decoding, zeroing and column limits (F03, F16)", {
  i <- seq_len(1000); j <- seq_len(61)
  cube <- round(outer(2000 + i, 7 * j) / 50 + 3e4 * outer(exp(-((i - 400) / 30)^2), exp(-((j - 20) / 8)^2)))
  s <- rc_stream(cube, segmax = 32L)  #two segments per spectrum
  expect_gt(length(s), 2 * 65536)  #at least three chunks of the smallest chunk size (64 KB)
  m <- lcqc:::.sz_decode_rc(s)
  expect_identical(unname(m), cube)
  #Decoding in small chunks gives the same result
  expect_identical(lcqc:::.sz_decode_rc(s, chunk_bytes = 1), m)
  #Zeroing against the first spectrum is done while decoding
  expect_identical(unname(lcqc:::.sz_decode_rc(s, zero_row = 1L)), sweep(cube, 2, cube[1, ]))
  expect_identical(unname(lcqc:::.sz_decode_rc(s, zero_row = 500L)), sweep(cube, 2, cube[500, ]))
  expect_equal(dim(lcqc:::.sz_decode_rc(s, max_cols = 40)), c(1000L, 40L))
  dn <- lcqc:::.sz_decode_rc(s, dimnames_fun = function(nr, nc) list(as.character(seq_len(nr)), as.character(seq_len(nc))))
  expect_equal(dimnames(dn), list(as.character(i), as.character(j)))
})

test_that("Shimadzu XML string/float/double encodings are decoded (F06, F40)", {
  expect_equal(lcqc:::.sz_stox("@StoX@5465737420736F6C7574696F6E"), "Test solution")
  expect_equal(lcqc:::.sz_stox(sz_stox("\u015eeker \u00d6rnek I\u015f\u0131k", "CP1254"), "CP1254"), "\u015eeker \u00d6rnek I\u015f\u0131k")
  expect_equal(lcqc:::.sz_stox("@StoX@"), "")
  expect_equal(lcqc:::.sz_ftox("@FtoX@41200000"), "10")
  #LabSolutions writes 1.0 as a plain decimal; payloads that are 8 hex digits are floats
  expect_equal(lcqc:::.sz_ftox("@FtoX@1"), "1")
  expect_equal(lcqc:::.sz_ftox("@FtoX@40000000"), "2")
  expect_equal(lcqc:::.sz_ftox("@FtoX@3F000000"), "0.5")
  expect_equal(lcqc:::.sz_ftox("@FtoX@0.5"), "0.5")
  expect_true(is.na(lcqc:::.sz_ftox("@FtoX@abc")))
  expect_true(is.na(lcqc:::.sz_ftox(NULL)))
  expect_true(is.na(lcqc:::.sz_ftox(NA)))
  expect_equal(lcqc:::.sz_hexdbl("000000000000F03F"), 1)
  #dash-separated form of escaped (older) data items
  expect_equal(lcqc:::.sz_hexdbl("00-00-00-00-00-00-F0-3F"), 1)
  expect_equal(lcqc:::.sz_hexdbl(sz_hexdbl(1 / 210)), 1 / 210)
  expect_true(is.na(lcqc:::.sz_hexdbl("not hex")))
})

test_that("Windows code pages and UTC offsets of Shimadzu files are interpreted (F19, F20, F42, F45)", {
  expect_equal(lcqc:::.sz_enc(1251), "CP1251")
  expect_equal(lcqc:::.sz_enc(65001), "UTF-8")
  expect_equal(lcqc:::.sz_enc(0), "latin1")
  expect_equal(lcqc:::.sz_enc(NA), "latin1")
  expect_equal(lcqc:::.sz_enc(99999), "latin1")
  if(!is.na(iconv("a", "UTF-8", "CP932"))) {
    expect_equal(lcqc:::.sz_stox(sz_stox("\u30ab\u30d5\u30a7\u30a4\u30f3", "CP932"), "CP932"), "\u30ab\u30d5\u30a7\u30a4\u30f3")
  }
  #Offsets with minutes
  expect_equal(lcqc:::.sz_gmt_secs("+03'00'"), 10800)
  expect_equal(lcqc:::.sz_gmt_secs("+05'30'"), 19800)
  expect_equal(lcqc:::.sz_gmt_secs("-03'30'"), -12600)
  expect_equal(lcqc:::.sz_gmt_secs("+0545"), 20700)
  expect_equal(lcqc:::.sz_gmt_secs("+09"), 32400)
  expect_true(is.na(lcqc:::.sz_gmt_secs("abc")))
  expect_true(is.na(lcqc:::.sz_gmt_secs(NA)))
  ft <- sz_filetime(as.POSIXct("2003-06-07 08:09:10", tz = "UTC"))
  expect_equal(lcqc:::.sz_filetime(ft[["low"]], ft[["high"]], "+05'30'"), "07.06.2003 13:39:10 (UTC+05:30)")
  expect_equal(lcqc:::.sz_filetime(ft[["low"]], ft[["high"]], "-03'30'"), "07.06.2003 04:39:10 (UTC-03:30)")
  #the low half may be stored as a signed 32-bit value
  lo <- if(ft[["low"]] >= 2^31) ft[["low"]] - 2^32 else ft[["low"]]
  expect_equal(lcqc:::.sz_filetime(lo, ft[["high"]], "+03'00'"), "07.06.2003 11:09:10 (UTC+03:00)")
  #No recorded offset: the time zone of the computer reading the file, daylight saving included
  local_tz("Asia/Kolkata")
  expect_equal(lcqc:::.sz_filetime(ft[["low"]], ft[["high"]]), "07.06.2003 13:39:10 (UTC+05:30)")
  local_tz("America/New_York")
  expect_equal(lcqc:::.sz_filetime(ft[["low"]], ft[["high"]]), "07.06.2003 04:09:10 (UTC-04:00)")
  local_tz("Europe/Berlin")
  w <- sz_filetime(as.POSIXct("2024-01-15 12:00:00", tz = "UTC"))
  expect_equal(lcqc:::.sz_filetime(w[["low"]], w[["high"]]), "15.01.2024 13:00:00 (UTC+01:00)")
  #Empty or implausible time stamps
  expect_true(is.na(lcqc:::.sz_filetime(0, 0)))
  expect_true(is.na(lcqc:::.sz_filetime(NA, 1)))
})

test_that("PDA band extraction is the mean of the interpolated spectrum over w +/- bw (F17)", {
  lam <- c(200, 201.3, 202.5, 204, 205.2, 206.9, 208)  #uneven diode spacing
  for(p in list(c(203, 2), c(203.1, 0.4), c(201, 0), c(201.3, 0), c(207.5, 4), c(199, 4), c(204, 10))) {
    w <- lcqc:::.sz_band_weights(lam, p[1], p[2])
    expect_equal(w, ref_band_weights(lam, p[1], p[2]), tolerance = 1e-6, info = paste(p, collapse = "/"))
    expect_equal(sum(w), 1)
  }
  #bw = 0 at a diode is that diode; unsorted wavelengths give the same weights per diode
  expect_equal(lcqc:::.sz_band_weights(lam, 204, 0), c(0, 0, 0, 1, 0, 0, 0))
  expect_equal(lcqc:::.sz_band_weights(rev(lam), 203, 2), rev(lcqc:::.sz_band_weights(lam, 203, 2)))
})

test_that("PDA channel table: bandwidth, derivative and processing flags; table names (F05, F21, F22)", {
  mct <- sz_mct(wl = c(254, 280, 300, 250, 0), bw = c(4, 4, 8, 4, 4), dorder = c(0, 0, 1, 2, 0), dcoef = c(0, 0, 11.1, 21.63, 0),
                flag = c(0, 1, 0, 0, 2), flag2 = c(0, 0xA0, 0, 0, 0xA0))
  mock <- function(root) list(file = "x.lcd", streams = data.frame(path = paste0(root, "/Multi Chromato Table"), size = length(mct)),
                              read = function(p, n = Inf) if(identical(p, paste0(root, "/Multi Chromato Table"))) mct else NULL)
  for(root in c("LSS Data Processing", "LC Data Processing")) {
    ch <- lcqc:::.sz_pda_channels(mock(root))
    expect_equal(ch$wl, c(254, 280, 300, 250, 0))
    expect_equal(ch$bw, c(4, 4, 8, 4, 4))  #flag bytes 14-15 are not part of the bandwidth
    expect_equal(ch$dorder, c(0, 0, 1, 2, 0))
    expect_equal(ch$dcoef, c(0, 0, 11.1, 21.63, 0))
    expect_equal(ch$pflag, c(0, 1, 0, 0, 2))
  }
  ch <- lcqc:::.sz_pda_channels(mock("LSS Data Processing"))
  expect_equal(lcqc:::.sz_pda_ptname(1, ch[1, ]), "Peak Table(PDA-Ch1): 254 nm")
  expect_equal(lcqc:::.sz_pda_ptname(2, ch[2, ]), "Peak Table(PDA-Ch2): 280 nm (processed: i-DReC/i-PDeA II)")
  expect_equal(lcqc:::.sz_pda_ptname(3, ch[3, ]), "Peak Table(PDA-Ch3): 300 nm, 1st derivative x11.1")
  expect_equal(lcqc:::.sz_pda_ptname(4, ch[4, ]), "Peak Table(PDA-Ch4): 250 nm, 2nd derivative x21.63")
  expect_equal(lcqc:::.sz_pda_ptname(5, ch[5, ]), "Peak Table(PDA-Ch5)")
  expect_equal(lcqc:::.sz_pda_ptname(6), "Peak Table(PDA-Ch6)")
  suf <- c("1" = "st", "2" = "nd", "3" = "rd", "4" = "th", "11" = "th", "12" = "th", "13" = "th", "22" = "nd", "101" = "st", "111" = "th")
  for(o in names(suf)) {
    nm <- lcqc:::.sz_pda_ptname(1, data.frame(wl = 254, dorder = as.integer(o), dcoef = 1, pflag = 0L))
    expect_equal(nm, paste0("Peak Table(PDA-Ch1): 254 nm, ", o, suf[[o]], " derivative x1"))
  }
  expect_equal(nrow(lcqc:::.sz_pda_channels(mock("Other"))), 0)
})

#--- 2. OLE2 / Compound File Binary container (F02, F14, F28) -----------------------------

cfb_test_streams <- function() {
  withr::with_seed(7, list(
    "Small A" = as.raw(1:100), "Dir1/Mini B" = as.raw(sample(0:255, 4000, TRUE)), "Dir1/Empty" = raw(0),
    "Dir1/Sub/Big C" = as.raw(sample(0:255, 50000, TRUE)), "Frag D" = as.raw(sample(0:255, 70001, TRUE)),
    "Exactly 4096" = as.raw(sample(0:255, 4096, TRUE)), "\u00c7al\u0131\u015fma" = as.raw(9:1)))
}

test_that("OLE2 containers are read in every layout: v3/v4, mini stream, DIFAT, fragmented streams", {
  st <- cfb_test_streams()
  py <- olefile_python()
  for(v in 3:4) for(mf in c(0L, 115L)) for(ff in c(FALSE, TRUE)) {
    f <- tempfile(fileext = ".cfb")
    lay <- cfb_write(f, st, version = v, min_fat = mf, frag = "Frag D", fat_first = ff)
    what <- paste0("v", v, " min_fat ", mf, " fat_first ", ff)
    if(mf > 109) expect_gt(lay$n_difat, 0)
    cfb <- lcqc:::.cfb_open(f)
    expect_setequal(cfb$streams$path, names(st))
    expect_equal(cfb$streams$size[match(names(st), cfb$streams$path)], unname(lengths(st)), info = what)
    for(p in names(st)) expect_identical(cfb$read(p), st[[p]], info = paste(what, p))
    #only the first n bytes
    expect_identical(cfb$read("Frag D", n = 10), st[["Frag D"]][1:10])
    expect_identical(cfb$read("Dir1/Mini B", n = 130), st[["Dir1/Mini B"]][1:130])
    expect_null(cfb$read("No such stream"))
    expect_null(cfb$read("Dir1"))  #a storage, not a stream
    #Independent reader (Python 'olefile'), where available
    if(nzchar(py)) {
      o <- olefile_streams(py, f)
      expect_setequal(o$path, names(st))
      expect_equal(o$md5, vapply(o$path, function(p) raw_md5(cfb$read(p)), ""), ignore_attr = TRUE, info = what)
    }
  }
})

test_that("Degenerate (list-like) directory trees with thousands of entries are walked (F02)", {
  many <- stats::setNames(lapply(1:3000, function(i) as.raw(i %% 256)), sprintf("S%04d", 1:3000))
  f <- tempfile(fileext = ".cfb")
  cfb_write(f, many, version = 3L, tree = "chain")
  cfb <- lcqc:::.cfb_open(f)
  expect_equal(nrow(cfb$streams), 3000)
  expect_identical(cfb$read("S2999"), as.raw(2999 %% 256))
})

test_that("Truncated or damaged containers raise 'lcqc_damaged_file', never zero-filled data (F14)", {
  st <- cfb_test_streams()
  f <- tempfile(fileext = ".cfb")
  lay <- cfb_write(f, st, version = 3L, fat_first = TRUE)
  expect_error(lcqc:::.cfb_open(cfb_truncate(f, 300)), class = "lcqc_damaged_file")
  expect_error(lcqc:::.cfb_open(cfb_truncate(f, 4)), "Not a Shimadzu binary")
  #Stream data cut off: the stream cannot be read, the others still can
  cut <- cfb_truncate(f, lay$size - 30000)
  cfb <- lcqc:::.cfb_open(cut)
  expect_identical(cfb$read("Small A"), st[["Small A"]])
  expect_error(cfb$read("Frag D"), class = "lcqc_damaged_file")
  expect_error(cfb$read("Frag D"), "truncated or damaged")
  #...but its first bytes can (only the bytes needed must be present)
  expect_identical(cfb$read("Frag D", n = 100), st[["Frag D"]][1:100])
  #Broken sector chains: ended early, looping, or leaving the table
  s0 <- lay$start[["Dir1/Sub/Big C"]]
  for(val in list(-2L, s0, 10^6)) {
    bad <- cfb_patch_fat(f, lay, s0, val)
    expect_error(lcqc:::.cfb_open(bad)$read("Dir1/Sub/Big C"), class = "lcqc_damaged_file")
  }
  #A truncated Shimadzu file is reported as damaged, not as 'no data'
  g <- make_sz_gcd(tempfile(fileext = ".gcd"), version = 4L)
  expect_error(quiet(read_shim_bin(cfb_truncate(g$path, 3000))), class = "lcqc_damaged_file")
})

test_that("Truncated copies of Shimadzu files either fail as damaged or read exactly like the intact file (F14)", {
  files <- list(make_sz_gcd(tempfile(fileext = ".gcd"), version = 3L, fat_first = TRUE)$path,
                make_sz_lcd(tempfile(fileext = ".lcd"), n2d = 3000L, version = 3L, fat_first = TRUE)$path,
                make_sz_qgd(tempfile(fileext = ".qgd"), version = 3L, fat_first = TRUE)$path)
  for(f in files) {
    ok <- same_name(quiet(read_shim_bin(f, mz = c(93, 136))))
    n_damaged <- 0
    for(frac in c(0.2, 0.4, 0.6, 0.8, 0.9, 0.97, 0.995)) {
      tf <- cfb_truncate(f, floor(file.size(f) * frac))
      r <- tryCatch(quiet(read_shim_bin(tf, mz = c(93, 136))), lcqc_damaged_file = function(e) "damaged")
      if(identical(r, "damaged")) n_damaged <- n_damaged + 1 else expect_identical(same_name(r), ok, info = paste(basename(f), frac))
    }
    expect_gt(n_damaged, 0)
  }
})

test_that("A compound file without Shimadzu data is reported as such", {
  f <- tempfile(fileext = ".lcd")
  cfb_write(f, list("Something/Else" = as.raw(1:10)))
  expect_equal(chrom_format(f), "shimadzu_bin")
  expect_error(quiet(read_shim_bin(f)), "No supported chromatographic data")
})

#--- 3. Synthetic GC (.gcd) files --------------------------------------------------------

test_that("Synthetic .gcd: chromatogram, time axis, peak table and metadata are decoded exactly (F20, F23, F40, F42, F43, F45)", {
  g <- make_sz_gcd(tempfile(fileext = ".gcd"), t1 = 150020)  #first point 20 ms after the 2.5 min delay
  expect_equal(chrom_format(g$path), "shimadzu_bin")
  expect_equal(lcqc:::.sz_detect_mode(lcqc:::.cfb_open(g$path)), "fid")
  x <- quiet(read_shim(g$path))  #read_shim() dispatches binary files to read_shim_bin()
  expect_named(x, c("metadata", "chromatogram", "ptable", "simtable", "pnames", "pcas"))
  expect_named(x$chromatogram, "Chromatogram")
  ch <- x$chromatogram[[1]]
  expect_named(ch, c("R_Time", "Intensity"))
  expect_identical(ch$Intensity, g$y[[1]])
  expect_equal(ch$R_Time, g$rt)
  expect_equal(ch$R_Time[1], 150020 / 60000)
  expect_named(x$ptable, "Peak Table(Ch1)")  #the 'Original' copy of the table is not read
  expect_equal(x$ptable[[1]], g$ptable[[1]])
  expect_equal(x$pnames, rep(NA_character_, 3))
  m <- x$metadata
  expect_equal(m[["Version"]], "5.110")  #software version (DataFileProperty), not the format version 5.01
  expect_equal(m[["Sample Name"]], g$sample_name)  #CP1254
  expect_equal(m[["Vial#"]], "6")
  expect_equal(m[["Injection Volume"]], "1")  #'@FtoX@1'
  expect_equal(m[["Sample Amount"]], "2")
  expect_equal(m[["Dilution Factor"]], "0.5")
  expect_equal(m[["Generated"]], "07.06.2003 13:39:10 (UTC+05:30)")
  expect_equal(m[["Modified"]], "07.06.2003 06:09:10 (UTC-03:30)")  #modification offset
  expect_equal(m[["Acquired"]], "07.06.2003 13:39:28 (UTC+05:30)")  #generation offset
  expect_equal(m[["Method File"]], "C:\\LabSolutions\\Methods\\fid.gcm")
  expect_equal(m[["Type"]], "GC")
  expect_equal(m[["Interval(msec)"]], "40")
  expect_equal(m[["# of Points"]], "3000")
  expect_equal(m[["Intensity Units"]], "uV")
  expect_true(all(validUTF8(unlist(m))))
  #trange: chromatogram and table cut, Area_Percent over the peaks kept (F18)
  for(tr in list(c(3.3, 4.6), 3.3)) {
    y <- quiet(read_shim_bin(g$path, trange = tr))
    expect_true(all(y$chromatogram[[1]]$R_Time >= 3.3))
    expect_equal(nrow(y$ptable[[1]]), 2)
    expect_equal(sum(y$ptable[[1]]$Area_Percent), 100)
  }
  #ptable/metadata switched off
  z <- quiet(read_shim_bin(g$path, ptable = FALSE, metadata = FALSE, fix_names = FALSE))
  expect_equal(z$ptable, "The peak table was not retrieved.")
  expect_equal(z$metadata, "Metadata was not retrieved.")
  expect_named(z$chromatogram[[1]], c("R.Time", "Intensity"))
})

test_that("GC time axis falls back to the start delay when the stored first-point time is inconsistent or missing (F23)", {
  g <- make_sz_gcd(tempfile(fileext = ".gcd"), n = 500L, t1 = 150000 + 5 * 40)
  x <- quiet(read_shim_bin(g$path))
  expect_equal(x$chromatogram[[1]]$R_Time[1], 2.5)
  expect_equal(x$chromatogram[[1]]$R_Time, g$rt)
  g2 <- make_sz_gcd(tempfile(fileext = ".gcd"), n = 500L, status = FALSE, delay = 0)
  expect_equal(quiet(read_shim_bin(g2$path))$chromatogram[[1]]$R_Time[1], 0)
})

test_that("Multi-channel .gcd files keep one chromatogram and peak table per channel", {
  g <- make_sz_gcd(tempfile(fileext = ".gcd"), channels = 2L, version = 3L, min_fat = 115L, frag = "LSS Raw Data/Chromatogram Ch1")
  x <- quiet(read_shim_bin(g$path))
  expect_named(x$chromatogram, c("Ch1", "Ch2"))
  expect_identical(x$chromatogram$Ch1$Intensity, g$y[[1]])
  expect_identical(x$chromatogram$Ch2$Intensity, g$y[[2]])
  expect_named(x$ptable, c("Peak Table(Ch1)", "Peak Table(Ch2)"))
  expect_equal(x$ptable[[2]], g$ptable[[2]])
})

#--- 4. Synthetic HPLC (.lcd) files ------------------------------------------------------

test_that("Synthetic .lcd: PDA data are zeroed against the first spectrum; Max Plot equals the stored one (F03, F55)", {
  l <- make_sz_lcd(tempfile(fileext = ".lcd"))
  x <- quiet(read_shim_bin(l$path, pda = TRUE))
  expect_equal(x$metadata$Type, "HPLC")
  expect_identical(structure(unname(x$pda), rt = NULL, band_rule = NULL), l$zero)
  expect_equal(attr(x$pda, "rt"), l$rt)  #exact times (V36)
  expect_equal(attr(x$pda, "band_rule"), "interp")
  expect_true(all(x$pda[1, ] == 0))
  expect_equal(as.numeric(colnames(x$pda)), l$lam)
  expect_equal(as.numeric(rownames(x$pda)), round(l$rt, 5))
  #The Max Plot equals the Max Plot LabSolutions stored in the file, not merely apply(pda, 1, max)
  stored <- lcqc:::.sz_rc_concat(lcqc:::.sz_decode_rc(lcqc:::.cfb_open(l$path)$read("PDA 3D Raw Data/Max Plot"), keep_nvals = TRUE))
  expect_identical(stored, l$maxplot)
  expect_identical(x$chromatogram[["Max Plot"]][, 2], stored)
  expect_named(x$chromatogram[["Max Plot"]], c("R_Time", "Intensity_Max_Plot"))
})

test_that("Synthetic .lcd: method channels are band means at the stored wavelengths and bandwidths (F17, F21)", {
  l <- make_sz_lcd(tempfile(fileext = ".lcd"))
  x <- quiet(read_shim_bin(l$path))
  #2D detector first; then the integrated PDA channel (254 nm, 4 nm), the other method channel (300 nm,
  #8 nm, flag bytes 02 A0, band clipped at the end of the recorded range) and the Max Plot
  expect_named(x$chromatogram, c("Detector A Channel 1", "254", "300", "Max Plot"))
  expect_equal(x$chromatogram[["254"]][, 2], drop(l$zero %*% ref_band_weights(l$lam, 254, 4)), tolerance = 1e-9)
  expect_equal(x$chromatogram[["300"]][, 2], drop(l$zero %*% ref_band_weights(l$lam, 300, 8)), tolerance = 1e-9)
  expect_equal(x$chromatogram[["254"]]$R_Time, l$rt)
  #User wavelengths and bandwidths (0 = interpolated single wavelength)
  y <- quiet(read_shim_bin(l$path, wavelengths = c(222.2, 260), bw = c(0, 2), maxplot = FALSE, pda = TRUE))
  expect_named(y$chromatogram, c("Detector A Channel 1", "222.2", "260"))
  expect_named(y$chromatogram[["222.2"]], c("R_Time", "Intensity_222_2"))
  expect_equal(y$chromatogram[["222.2"]][, 2], drop(l$zero %*% ref_band_weights(l$lam, 222.2, 0)), tolerance = 1e-9)
  expect_equal(y$chromatogram[["260"]][, 2], drop(l$zero %*% ref_band_weights(l$lam, 260, 2)), tolerance = 1e-9)
  #...and the same from the returned PDA matrix, without decoding the file again
  expect_identical(extract_pda_chroms(y$pda, c(222.2, 260), bw = c(0, 2), maxplot = FALSE), y$chromatogram[-1])
  z <- quiet(read_shim_bin(l$path, wavelengths = c(254, 280)))
  expect_identical(extract_pda_chroms(y$pda, c(254, 280)), z$chromatogram[-1])
  #A wavelength outside the recorded range is skipped with a warning
  expect_warning(w <- quiet_out(read_shim_bin(l$path, wavelengths = c(180, 254))), "outside the recorded PDA range")
  expect_named(w$chromatogram, c("Detector A Channel 1", "254", "Max Plot"))
})

test_that("Synthetic .lcd: 2D detector channel with CF scaling, base unit, time axis and named peak table (F04, F06, F23, F38, F39)", {
  l <- make_sz_lcd(tempfile(fileext = ".lcd"))
  x <- quiet(read_shim_bin(l$path))
  d <- x$chromatogram[["Detector A Channel 1"]]
  expect_named(d, c("R_Time", "Intensity_Detector_A_Channel_1"))
  expect_equal(nrow(d), 70000)  #one RC block of more than 65,535 values and bytes
  expect_equal(d[, 2], l$sig2d * l$cf2d)  #stored values x CF = base unit (uV)
  expect_equal(d$R_Time, l$rt2d)  #first point one interval after the start delay
  expect_equal(d$R_Time[1], (30000 + 4) / 60000)
  expect_equal(x$metadata[["Intensity Units"]], "uV")  #base unit, although the method displays mV
  expect_equal(x$metadata[["Interval(msec)"]], "4")
  #Peak tables in chromatogram order, the 2D table named after its detector
  expect_named(x$ptable, c("Peak Table(Detector A Channel 1)", "Peak Table(PDA-Ch1): 254 nm"))
  expect_equal(x$ptable[[1]]$RTime, round(l$rt2d[which.max(l$sig2d)], 4))
  #File metadata: acquisition code page from 'File Property Original', 'Modified by' in the current one
  expect_equal(x$metadata[["Sample Name"]], "\u041e\u0431\u0440\u0430\u0437\u0435\u0446 \u2116 5")
  expect_equal(x$metadata[["Modified by"]], "M\u00fcller")
  expect_equal(x$metadata[["Version"]], "5.117")
  expect_equal(x$metadata[["Injection Volume"]], "10")
  expect_equal(x$metadata[["Modified"]], "07.06.2003 11:39:10 (UTC+02:00)")
})

test_that("Synthetic .lcd: Japanese (CP932) sample and detector names are decoded (F20)", {
  skip_if(is.na(iconv("a", "UTF-8", "CP932")), "CP932 is not available in this iconv")
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), n2d = 2000L, acq_enc = "CP932", cp_org = 932L,
                   smpl = "\u30a2\u30eb\u30b3\u30fc\u30eb\u6df7\u5408\u8a66\u6599", det_name = "\u691c\u51fa\u5668A Ch1")
  x <- quiet(read_shim_bin(l$path, fix_names = FALSE))
  expect_equal(names(x$chromatogram)[1], "\u691c\u51fa\u5668A Ch1")
  expect_equal(x$metadata[["Sample Name"]], "\u30a2\u30eb\u30b3\u30fc\u30eb\u6df7\u5408\u8a66\u6599")
  expect_equal(names(x$ptable)[1], "Peak Table(\u691c\u51fa\u5668A Ch1)")
})

test_that("Synthetic .lcd: PDA time axis starts at the 3D data item's delay (F37)", {
  for(form in c("plain", "escaped", "none")) {
    l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE, dlt3d = 90000, d3 = form)
    x <- quiet(read_shim_bin(l$path, pda = TRUE))
    expect_equal(x$chromatogram[["254"]]$R_Time[1], 1.5, info = form)
    expect_equal(x$chromatogram[["Max Plot"]]$R_Time, l$rt, info = form)
    expect_equal(as.numeric(rownames(x$pda))[1], 1.5, info = form)
    expect_equal(x$metadata[["Start Time(min)"]], "1.5", info = form)
    expect_identical(extract_pda_chroms(x$pda, 254, bw = 4)[["254"]], x$chromatogram[["254"]])
  }
  #A stored end time that does not fit the axis gives a warning
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE, dlt3d = 60000, at3d = 1000)
  expect_warning(quiet_out(read_shim_bin(l$path)), "does not end at the stored end time")
  #A non-zero zero-adjustment time is reported
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE, zdt = 500)
  expect_warning(quiet_out(read_shim_bin(l$path)), "zero-adjustment time")
})

test_that("Synthetic .lcd: derivative and spectrally processed channels are labelled and reported; LabSolutions channel order (F05, F21, F39, V09, V77)", {
  mct <- list(wl = c(190, 280, 300, 280), bw = 4, dorder = c(0, 0, 1, 0), dcoef = c(0, 0, 11.1, 0),
              flag = c(0, 1, 0, 0), flag2 = c(0, 0xA0, 0, 0))
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE, mct = mct, pt_channels = c(1L, 2L), sd_channels = 0:3)
  w <- capture_warnings(x <- quiet_out(read_shim_bin(l$path)))
  expect_length(w, 1)
  expect_match(w, "derivative chromatograms (i-PDeA)", fixed = TRUE)
  expect_match(w, "spectrally processed chromatograms (i-DReC range extension or i-PDeA II deconvolution)", fixed = TRUE)
  #Channels 1-3 in channel order; the two 280 nm channels (processed differently) named as read_shim() names them
  expect_named(x$chromatogram, c("280 (PDA-Ch1)", "300", "280 (PDA-Ch3)", "Max Plot"))
  expect_named(x$ptable, c("Peak Table(PDA-Ch1): 280 nm (processed: i-DReC/i-PDeA II)", "Peak Table(PDA-Ch2): 300 nm, 1st derivative x11.1"))
  #Bandwidth 4 nm although the record's bytes 12-15 are 04 00 01 A0 (read as int32: -1610547196)
  expect_equal(x$metadata[["Wavelength(nm)"]], "280")
  expect_equal(x$metadata[["Bandwidth(nm)"]], "4")
  expect_equal(x$chromatogram[["280 (PDA-Ch1)"]][, 2], drop(l$zero %*% ref_band_weights(l$lam, 280, 4)), tolerance = 1e-9)
})

test_that("Synthetic LCsolution .lcd: channel table under 'LC Data Processing', fixed-layout File Property (F22, F44)", {
  local_tz("UTC")
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), fp = "lcsolution", mct_root = "LC Data Processing", det2d = FALSE)
  x <- quiet(read_shim_bin(l$path))
  expect_named(x$chromatogram, c("190", "254", "300", "Max Plot"))
  m <- x$metadata
  expect_equal(m[["Application Name"]], "LCsolution")
  expect_equal(m[["Version"]], "1.23")
  expect_equal(m[["Sample Name"]], "LC-Sample-1")
  expect_equal(m[["Vial#"]], "3")
  expect_equal(m[["Injection Volume"]], "15")
  expect_equal(m[["Method File"]], "C:\\LCsolution\\Method\\m.lcm")
  expect_equal(m[["Batch File"]], "C:\\LCsolution\\Batch\\b.lcb")
  expect_equal(m[["Generated"]], "07.06.2003 08:09:10 (UTC+00:00)")
  #No channel table at all: 254 nm is extracted, with a warning
  l2 <- make_sz_lcd(tempfile(fileext = ".lcd"), mct_root = NA, det2d = FALSE)
  w <- capture_warnings(y <- quiet_out(read_shim_bin(l2$path)))
  expect_match(w, "No PDA channel (wavelength) table", fixed = TRUE, all = FALSE)
  expect_named(y$chromatogram, c("254", "Max Plot"))
})

test_that("Synthetic .lcd: trange cuts all chromatograms and recalculates Area_Percent (F18)", {
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE, pt_channels = 1L)
  x <- quiet(read_shim_bin(l$path, trange = c(2, 4)))
  expect_true(all(vapply(x$chromatogram, function(d) all(d$R_Time >= 2 & d$R_Time <= 4), logical(1))))
  expect_equal(nrow(x$ptable[[1]]), 1)
  expect_equal(x$ptable[[1]]$Area_Percent, 100)
})

#--- 5. Synthetic GC-MS (.qgd) files -----------------------------------------------------

test_that("Synthetic .qgd: TIC and EICs are corrected for the detector base level like GCMSsolution (F07, F24, F41)", {
  q <- make_sz_qgd(tempfile(fileext = ".qgd"))
  expect_equal(chrom_format(q$path), "shimadzu_bin")
  expect_equal(lcqc:::.sz_detect_mode(lcqc:::.cfb_open(q$path)), "gcms")
  w <- capture_warnings(x <- quiet_out(read_shim_bin(q$path, mz = c(93, 136, 1000))))
  expect_match(w, "No ion signal was found at m/z 1000.00", fixed = TRUE, all = FALSE)
  expect_named(x$chromatogram, c("TIC", "93.00", "136.00", "1000.00"))
  tic <- x$chromatogram$TIC
  expect_named(tic, c("Ret_Time", "Absolute_Intensity_TIC", "Relative_Intensity_TIC"))
  expect_equal(tic$Ret_Time, q$rt)
  expect_equal(tic$Absolute_Intensity_TIC, q$tic)  #stored TIC minus (centroids x base level)
  expect_equal(max(tic$Relative_Intensity_TIC), 100)
  expect_equal(x$chromatogram[["93.00"]][, 2], q$eic(93))  #93 and 93.4 within +/- 0.5
  expect_equal(x$chromatogram[["136.00"]][, 2], q$eic(136))  #includes 3-byte intensities
  expect_true(any(vapply(q$scans, `[[`, integer(1), "nb") == 3L))
  #An m/z without any ion: all zero, relative intensity 0 (not NaN)
  e <- x$chromatogram[["1000.00"]]
  expect_true(all(e[, 2] == 0) && all(e[, 3] == 0))
  #EIC over the whole mass range is the TIC; fractional m/z and tolerance
  all_ions <- quiet(read_shim_bin(q$path, mz = 300, mz_tol = 1e4))
  expect_equal(all_ions$chromatogram[[2]][, 2], tic$Absolute_Intensity_TIC)
  expect_equal(quiet(read_shim_bin(q$path, mz = 93.3, mz_tol = 0.25))$chromatogram[[2]][, 2], q$eic(93.3, 0.25))
  expect_equal(x$ptable, "No peak table was found.")
  expect_equal(x$metadata$Type, "GC-MS")
})

test_that("Synthetic .qgd: extracted-ion chromatograms are the same for any chunk size (F15)", {
  q <- make_sz_qgd(tempfile(fileext = ".qgd"), nscan = 2500L)
  cfb <- lcqc:::.cfb_open(q$path)
  expect_gt(lcqc:::.cfb_size(cfb, "GCMS Raw Data/MS Raw Data"), 3 * 65536)
  a <- lcqc:::.sz_qgd_eic(cfb, 2500, c(93, 136, 41), chunk_bytes = 1)
  b <- lcqc:::.sz_qgd_eic(cfb, 2500, c(93, 136, 41))
  expect_identical(a, b)
  expect_equal(a[, 2], q$eic(136), ignore_attr = TRUE)
  expect_equal(attr(b, "nhit")[2], sum(vapply(q$scans, function(s) sum(abs(s$mz - 136) <= 0.5), numeric(1))))
  sc <- lcqc:::.sz_qgd_scans(cfb$read("GCMS Raw Data/MS Raw Data"), 2500, chunk_bytes = 1)
  expect_equal(sc$n, 2500)
  expect_equal(sc$rt / 60000, q$rt)
  expect_true(all(sc$base == 470))
})

test_that("Synthetic .qgd: raw scans that do not line up with the TIC give the stored TIC with a warning (F07)", {
  q <- make_sz_qgd(tempfile(fileext = ".qgd"), shift_rt = TRUE)
  expect_warning(x <- quiet_out(read_shim_bin(q$path)), "do not line up")
  expect_equal(x$chromatogram$TIC[, 2], q$tic_raw)
  q2 <- make_sz_qgd(tempfile(fileext = ".qgd"), cut_scans = 20L)
  expect_warning(y <- quiet_out(read_shim_bin(q2$path)), "Only 280 of the 300 scans")
  expect_equal(y$chromatogram$TIC[1:280, 2], q2$tic[1:280])
  expect_equal(y$chromatogram$TIC[281:300, 2], q2$tic_raw[281:300])
})

test_that("Synthetic .qgd: fixed-layout metadata, code page and local time zone label (F19, F20, F43, F44)", {
  local_tz("America/New_York")
  q <- make_sz_qgd(tempfile(fileext = ".qgd"), cp = 1254L, enc = "CP1254", name = "Deneme ya\u011f\u0131 \u00e7\u00f6zeltisi")
  m <- quiet(read_shim_bin(q$path))$metadata
  expect_equal(m[["Application Name"]], "GCMSsolution")
  expect_equal(m[["Version"]], "4.53")  #software version (byte 148), not the format version 4.00
  expect_equal(m[["Sample Name"]], "Deneme ya\u011f\u0131 \u00e7\u00f6zeltisi")
  expect_equal(m[["Sample ID"]], "SID-7")
  expect_equal(m[["Vial#"]], "9")
  expect_equal(m[["Injection Volume"]], "1")
  expect_equal(m[["Tuning File"]], "C:\\GCMSsolution\\t.qgt")
  #no offset stored: shown in this computer's time zone (EST in early March), labelled
  expect_equal(m[["Generated"]], "04.03.2002 10:06:07 (UTC-05:00)")
  expect_equal(m[["Acquired"]], "04.03.2002 10:10:17 (UTC-05:00)")
})

#--- 6. App: binary-file cache and reader messages (F25, F51, F52) ---------------------------

adapter_env <- function() {
  app <- system.file("shiny-app", package = "lcqc")
  src <- file.path(app, "utils", "lcqc_adapter.R")
  skip_if(!nzchar(app) || !file.exists(src), "Shiny app files not found")
  code <- readLines(src, warn = FALSE, encoding = "UTF-8")
  env <- new.env()
  eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = env)
  env$msgs <- character(0)
  env$show_warning <- function(session, message) env$msgs <- c(env$msgs, paste("warning:", message))
  env$show_error <- function(session, message) env$msgs <- c(env$msgs, paste("error:", message))
  env
}

test_that("App: typed wavelength and m/z lists are parsed and invalid entries reported (F52)", {
  a <- adapter_env()
  expect_equal(a$parse_num_list("254nm, 280 nm"), c(254, 280))
  expect_equal(a$parse_num_list("254 nm; 280 nm"), c(254, 280))
  expect_equal(a$parse_num_list("m/z 93; 136"), c(93, 136))
  expect_equal(a$parse_num_list("254, 250-260, 254"), 254)
  expect_null(a$parse_num_list(""))
  expect_null(a$parse_num_list(NULL))
  expect_equal(a$invalid_num_tokens("254, 250-260, abc, 280"), c("250-260", "abc"))
  expect_equal(a$invalid_num_tokens("93, 136"), character(0))
})

test_that("App: the binary-file cache returns exactly what read_shim_bin() returns (F25)", {
  a <- adapter_env()
  g <- make_sz_gcd(tempfile(fileext = ".gcd"), n = 1500L)
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE)
  #RT window applied to a decoded file
  for(f in c(g$path, l$path)) {
    full <- quiet(read_shim_bin(f))
    for(tr in list(c(3, 3.4), 3.1, c(-Inf, 3.2), c(2.6, Inf), c(0.5, 2))) {
      expect_identical(a$bin_apply_trange(full, tr), quiet(read_shim_bin(f, trange = tr)), info = paste(basename(f), paste(tr, collapse = ",")))
    }
  }
  #PDA wavelengths extracted from the kept matrix (PDA-only file and file with a 2D detector)
  extract <- function(pda, wl) extract_pda_chroms(pda, wl, bw = 4, maxplot = TRUE, fix_names = TRUE)
  for(det in c(FALSE, TRUE)) {
    l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = det, n2d = 2000L)
    n_dec <- 0
    decode <- function(wl) { n_dec <<- n_dec + 1; quiet(read_shim_bin(l$path, wavelengths = if(length(wl)) wl else "method", pda = TRUE)) }
    cache <- a$bin_cache_new()
    a$bin_cache_store(cache, a$bin_cache_key(l$path, list()), decode(NULL), wavelengths = NULL)
    for(wl in list(c(222, 260), 254, c(200.5, 254, 300))) {
      expect_identical(a$bin_pda_view(cache, wl, decode, extract), quiet(read_shim_bin(l$path, wavelengths = wl)),
                       info = paste(det, paste(wl, collapse = ",")))
    }
    expect_equal(n_dec, 1)
  }
  #GC-MS: only m/z values not seen before are read again
  q <- make_sz_qgd(tempfile(fileext = ".qgd"))
  asked <- list()
  decode <- function(mz) { asked[[length(asked) + 1]] <<- mz; quiet(read_shim_bin(q$path, mz = mz, pda = TRUE)) }
  cache <- a$bin_cache_new()
  a$bin_cache_store(cache, a$bin_cache_key(q$path, list()), decode(93), mz = 93)
  expect_identical(a$bin_gcms_view(cache, c(93, 136), decode), quiet(read_shim_bin(q$path, mz = c(93, 136))))
  expect_identical(a$bin_gcms_view(cache, c(136, 93), decode), quiet(read_shim_bin(q$path, mz = c(136, 93))))
  expect_equal(asked, list(93, 136))
})

test_that("App: binary-file metadata and messages use the name of the uploaded file (F51)", {
  a <- adapter_env()
  d <- tempfile(); dir.create(d)
  g <- make_sz_gcd(file.path(d, "0.gcd"), n = 500L)
  args <- list(ptable = TRUE, simtable = FALSE, pnames = TRUE, pcas = FALSE, metadata = TRUE, mode = "fid", sep = "auto",
               decsep = "auto", fix_names = TRUE, fil_cols = TRUE, trange = NA, session = NULL, name = "My run.gcd")
  r <- quiet_out(do.call(a$ad_read_shim, c(list(file = g$path), args)))
  expect_equal(r$metadata[["Data File Name"]], "My run.gcd")
  bad <- cfb_truncate(g$path, 3000, out = file.path(d, "1.gcd"))
  expect_null(quiet_out(do.call(a$ad_read_shim, c(list(file = bad), args))))
  expect_match(a$msgs, "'My run.gcd' is truncated or damaged", fixed = TRUE, all = FALSE)
})

#--- 7. ANDI/AIA netCDF, delimited text and read_chrom() dispatch --------------------------

test_that("ANDI/AIA netCDF files are read (CDF-1 and CDF-2)", {
  for(v in 1:2) {
    f <- tempfile(fileext = ".cdf")
    ref <- make_andi(f, version = v)
    expect_equal(chrom_format(f), "andi")
    expect_equal(lcqc:::.andi_kind(f), "chrom")
    x <- read_chrom(f)
    expect_equal(attr(x, "format"), "andi")
    expect_named(x, c("metadata", "chromatogram", "ptable", "simtable", "pnames", "pcas"))
    expect_named(x$chromatogram, "UV 254")
    ch <- x$chromatogram[[1]]
    expect_named(ch, c("R_Time", "Intensity"))
    expect_equal(ch$R_Time, ref$t, tolerance = 1e-6)
    expect_equal(ch$Intensity, ref$y, tolerance = 1e-4)
    pt <- x$ptable[[1]]
    expect_equal(pt$RTime, c(1, 2.5), tolerance = 1e-6)
    expect_equal(pt$Name, c("Uracil", "Toluene"))
    expect_equal(sum(pt$Area_Percent), 100)
    expect_equal(x$metadata[["Sample Name"]], "Test mix")
    #trange in minutes; Area_Percent over the peaks kept (F18)
    y <- read_andi(f, trange = c(0.5, 2))
    expect_true(all(y$chromatogram[[1]]$R_Time >= 0.5 & y$chromatogram[[1]]$R_Time <= 2))
    expect_equal(nrow(y$ptable[[1]]), 1)
    expect_equal(y$ptable[[1]]$Area_Percent, 100)
  }
})

test_that("ANDI text in a legacy code page is decoded with 'encoding' and never breaks reading (F09)", {
  f <- tempfile(fileext = ".cdf")
  ru <- c("\u041a\u043e\u0444\u0435\u0438\u043d", "\u0413\u0430\u043b\u043b\u043e\u0432\u0430\u044f \u043a\u0438\u0441\u043b\u043e\u0442\u0430")
  make_andi(f, peak_names = lapply(ru, sz_bytes, enc = "CP1251"))
  expect_equal(read_andi(f, encoding = "CP1251")$ptable[[1]]$Name, ru)
  y <- read_andi(f)  #default: this computer's code page; must still give valid UTF-8
  expect_true(all(validUTF8(y$ptable[[1]]$Name)))
  expect_error(read_andi(f, encoding = "no-such-encoding"))
})

test_that("ANDI retention axis: default fill values and missing timing information (F32)", {
  f <- tempfile(fileext = ".cdf")
  ref <- make_andi(f, retention = rep(9.969209968386869e36, 501))  #netCDF default fill for floats
  expect_equal(read_andi(f)$chromatogram[[1]]$R_Time, ref$t, tolerance = 1e-6)
  f2 <- tempfile(fileext = ".cdf")
  write_nc_classic(f2, dims = list(point_number = 5), vars = list(ordinate_values = list(dims = "point_number", type = "float", data = 1:5)))
  expect_warning(y <- read_andi(f2), "1 second")
  expect_equal(y$chromatogram[[1]]$R_Time, (0:4) / 60)
})

test_that("ANDI-MS files give the TIC and extracted-ion chromatograms (F34)", {
  f <- tempfile(fileext = ".cdf")
  ref <- make_andi_ms(f)
  expect_equal(chrom_format(f), "andi")
  expect_equal(lcqc:::.andi_kind(f), "ms")
  x <- read_andi(f, mz = c(55, 91))
  expect_named(x$chromatogram, c("TIC", "55.00", "91.00"))
  expect_named(x$chromatogram$TIC, c("Ret_Time", "Absolute_Intensity_TIC", "Relative_Intensity_TIC"))
  expect_equal(x$chromatogram$TIC[[1]], ref$rt)
  expect_equal(x$chromatogram$TIC[[2]], ref$tic)
  expect_equal(x$chromatogram[["55.00"]][[2]], ref$eic(55))  #55 and 55.3
  expect_equal(x$chromatogram[["91.00"]][[2]], ref$eic(91))
  expect_equal(x$metadata$Type, "GC-MS")
  #TIC rebuilt from the spectra when 'total_intensity' holds only fill values
  f2 <- tempfile(fileext = ".cdf")
  make_andi_ms(f2, total = FALSE)
  expect_equal(read_andi(f2)$chromatogram$TIC[[2]], ref$tic)
  expect_named(read_chrom(f, mz = 91)$chromatogram, c("TIC", "91.00"))
})

test_that("netCDF record (UNLIMITED) variables are read as ncdf4 reads them (F10, F30)", {
  skip_if_not_installed("ncdf4")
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
  y <- round(100 * sin(seq(0, 10, length.out = 101)), 2)
  ncdf4::ncvar_put(nc, vv[[1]], y)
  ncdf4::ncvar_put(nc, vv[[2]], 0.5)
  ncdf4::ncvar_put(nc, vv[[3]], c(10, 20, 30), start = 1, count = 3)
  ncdf4::ncvar_put(nc, vv[[4]], c("Uracil", "Toluene", "Naphthalene"), start = c(1, 1), count = c(31, 3))
  ncdf4::ncvar_put(nc, vv[[5]], c(1, 2, 3), start = 1, count = 3)
  ncdf4::nc_close(nc)
  x <- read_andi(f)
  expect_equal(x$ptable[[1]]$Name, c("Uracil", "Toluene", "Naphthalene"))
  expect_equal(x$ptable[[1]]$RTime, c(10, 20, 30) / 60, tolerance = 1e-6)
  expect_equal(x$ptable[[1]]$Area, c(1, 2, 3))
  expect_equal(x$chromatogram[[1]][[2]], y, tolerance = 1e-6)
  #A single (short) record variable is stored without padding between records
  f2 <- tempfile(fileext = ".nc")
  dt <- ncdf4::ncdim_def("time", "", 1:9, unlim = TRUE, create_dimvar = FALSE)
  vs <- ncdf4::ncvar_def("signal", "", dt, prec = "short")
  nc <- ncdf4::nc_create(f2, list(vs))
  ncdf4::ncvar_put(nc, vs, c(0, 10, 50, 200, 900, 200, 50, 10, 0), start = 1, count = 9)
  ncdf4::nc_close(nc)
  nc <- ncdf4::nc_open(f2); ref <- as.vector(ncdf4::ncvar_get(nc, "signal")); ncdf4::nc_close(nc)
  expect_equal(as.vector(lcqc:::.nc_read(f2)$get("signal")), ref)
  expect_equal(ref, c(0, 10, 50, 200, 900, 200, 50, 10, 0))
})

test_that("netCDF-4/HDF5, CDF-5 and truncated ANDI files give clear errors (F31)", {
  f <- tempfile(fileext = ".cdf")
  writeBin(c(as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0D, 0x0A, 0x1A, 0x0A)), raw(200)), f)
  expect_equal(chrom_format(f), "andi")
  expect_error(read_chrom(f), "netCDF-4/HDF5")
  f5 <- tempfile(fileext = ".nc")
  writeBin(c(charToRaw("CDF"), as.raw(5), raw(60)), f5)
  expect_equal(chrom_format(f5), "andi")
  expect_error(read_chrom(f5), "CDF-5")
  ft <- tempfile(fileext = ".cdf"); make_andi(ft)
  r <- readBin(ft, "raw", n = file.size(ft))
  cut <- tempfile(fileext = ".cdf"); writeBin(r[seq_len(length(r) - 1500)], cut)
  expect_error(suppressWarnings(read_andi(cut)), "truncated or damaged")
})

test_that("Delimited text: separators, decimal commas, headers and metadata lines are recognised (F11)", {
  t <- round(seq(0, 5, by = 0.01), 2); y <- round(1000 * exp(-((t - 2) / 0.1)^2) + 3.25, 3)
  eu <- function(x) format(x, decimal.mark = ",", trim = TRUE)
  cases <- list(
    semicolon = c("Time;Signal", paste(eu(t), eu(y), sep = ";")),
    noheader = paste(eu(t), eu(y), sep = ";"),
    tab = c("Time\tSignal", paste(eu(t), eu(y), sep = "\t")),
    quoted = c("\"Time\";\"Signal\"", paste0("\"", eu(t), "\";\"", eu(y), "\"")),
    us = c("Time,Signal", paste(t, y, sep = ",")),
    meta = c("Sample Name:;Test", "Injection Time:;01.02.2025 10:00", "", "Time;Signal", paste(eu(t), eu(y), sep = ";")))
  for(nm in names(cases)) {
    f <- tempfile(fileext = ".csv"); writeLines(cases[[nm]], f)
    expect_equal(chrom_format(f), "delim", info = nm)
    x <- read_chrom(f)
    ch <- x$chromatogram[[1]]
    expect_equal(nrow(ch), length(t), info = nm)
    expect_equal(ch[[1]], t, info = nm)
    expect_equal(ch[[2]], y, info = nm)
    if(nm != "noheader") expect_equal(colnames(ch), c("Time", "Signal"), info = nm)
  }
  #Separator and decimal mark given explicitly ('dec' matches 'decsep')
  f <- tempfile(fileext = ".csv"); writeLines(cases$noheader, f)
  expect_equal(read_chrom(f, sep = ";", dec = ",")$chromatogram[[1]][[2]], y)
})

test_that("Delimited text in legacy code pages and UTF-16 is read (F29, F33)", {
  t <- round(seq(0, 5, by = 0.01), 2); y <- round(1000 * exp(-((t - 2) / 0.1)^2), 3)
  body <- paste(format(t, decimal.mark = ",", trim = TRUE), format(y, decimal.mark = ",", trim = TRUE), sep = ";")
  f <- tempfile(fileext = ".csv")
  writeBin(c(sz_bytes("S\u00fcre;\u015eiddet\n", "CP1254"), charToRaw(paste(body, collapse = "\n"))), f)
  x <- read_chrom(f, encoding = "CP1254")
  expect_equal(colnames(x$chromatogram[[1]]), c("S\u00fcre", "\u015eiddet"))
  expect_equal(x$chromatogram[[1]][[2]], y)
  z <- read_chrom(f)  #default encoding: data still read, names valid UTF-8
  expect_equal(z$chromatogram[[1]][[2]], y)
  expect_true(all(validUTF8(colnames(z$chromatogram[[1]]))))
  #UTF-16LE with byte order mark
  f16 <- tempfile(fileext = ".csv")
  con <- file(f16, "wb")
  writeBin(as.raw(c(0xFF, 0xFE)), con)
  writeBin(iconv(paste(c("Time,Signal", paste(t, y, sep = ",")), collapse = "\r\n"), "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]], con)
  close(con)
  expect_equal(chrom_format(f16), "delim")
  u <- read_chrom(f16)
  expect_equal(u$chromatogram[[1]][[2]], y)
  #UTF-16 Shimadzu ASCII export: recognised and read like the original
  src <- system.file("extdata", "exlc_shim1.txt", package = "lcqc")
  s16 <- tempfile(fileext = ".txt")
  con <- file(s16, "wb")
  writeBin(as.raw(c(0xFF, 0xFE)), con)
  writeBin(iconv(paste(readLines(src, warn = FALSE), collapse = "\r\n"), "latin1", "UTF-16LE", toRaw = TRUE)[[1]], con)
  close(con)
  expect_equal(chrom_format(s16), "shimadzu_ascii")
  expect_equal(quiet(read_chrom(s16))$chromatogram, quiet(read_chrom(src))$chromatogram)
})

test_that("read_chrom() checks and routes its '...' arguments (F35)", {
  l <- make_sz_lcd(tempfile(fileext = ".lcd"), det2d = FALSE)
  expect_named(quiet(read_chrom(l$path, wavelength = 280))$chromatogram, c("280", "Max Plot"))  #partial name
  expect_error(read_chrom(l$path, "auto", FALSE), "must be named")
  expect_warning(quiet_out(read_chrom(l$path, trnage = c(1, 2))), "not recognised")
  txt <- system.file("extdata", "exlc_shim1.txt", package = "lcqc")
  expect_error(quiet(read_shim(txt, mode = "lc", trnage = c(1, 2))), "unused argument")
  expect_warning(quiet_out(read_shim(txt, mode = "lc", wavelengths = 280)), "apply only to Shimadzu binary files")
  expect_error(read_chrom(txt, format = "no_such_format"), "Unknown format")
})

test_that("chromConverter is used only through its R-native parsers (F01, F12, F36)", {
  tf <- tempfile(fileext = ".sms"); writeBin(as.raw(1:10), tf)
  expect_error(read_chrom(tf, format = "thermoraw"), "Python, Java")
  skip_if_not_installed("chromConverter")
  fmt2d <- get("format_2d_chromatogram", asNamespace("chromConverter"))
  rt <- seq(1, 10, by = 0.01); int <- 1e4 * exp(-((rt - 5) / 0.1)^2) + 100
  res <- list(sample = list(TIC = fmt2d(rt = rt, int = int, data_format = "long", format_out = "matrix"),
                            BPC = fmt2d(rt = rt, int = int / 2, data_format = "long", format_out = "matrix")))
  args <- NULL
  local_mocked_bindings(read_chroms = function(...) { args <<- list(...); res }, .package = "chromConverter")
  x <- read_chrom(tf)
  expect_equal(args$parser, "chromconverter")
  expect_equal(args$format_in, "varian_sms")
  expect_named(x$chromatogram, c("TIC", "BPC"))
  expect_equal(x$chromatogram$TIC[[1]], rt)
  expect_equal(x$chromatogram$TIC[[2]], int)
  local_mocked_bindings(read_chroms = function(...) list(), .package = "chromConverter")
  expect_error(read_chrom(tf), "No chromatograms could be read")
})

test_that("Format detection and read_chrom() dispatch work for bundled files", {
  dtp <- system.file("extdata", package = "lcqc")
  expect_equal(chrom_format(file.path(dtp, "exlc_shim1.txt")), "shimadzu_ascii")
  expect_equal(chrom_format(file.path(dtp, "simlc1.csv")), "delim")
  lc <- quiet(read_chrom(file.path(dtp, "exlc_shim1.txt")))
  expect_true(all(c("254", "190") %in% names(lc$chromatogram)))
  gcms <- quiet(read_chrom(file.path(dtp, "exgcms_shim1.txt")))
  expect_true("TIC" %in% names(gcms$chromatogram))
  csv <- read_chrom(file.path(dtp, "simlc1.csv"))
  expect_equal(ncol(csv$chromatogram[[1]]), 2)
  expect_error(read_shim_bin(file.path(dtp, "simlc1.csv")), "not a Shimadzu binary")
})

#--- 8. Real Shimadzu files (skipped if absent): properties of the format, not of one data set (F28, F55) ---

test_that("Real .gcd files: channels, time axis and peak tables are consistent", {
  for(f in test_chrom_files("GC-FID", "gcd")) {
    expect_equal(chrom_format(f), "shimadzu_bin")
    x <- quiet(read_shim(f))
    expect_true(all(grepl("^(Chromatogram|Ch\\d+)$", names(x$chromatogram))), info = basename(f))
    ddi <- lcqc:::.sz_2ddi(lcqc:::.cfb_open(f))
    for(nm in names(x$chromatogram)) {
      ch <- x$chromatogram[[nm]]
      expect_named(ch, c("R_Time", "Intensity"))
      expect_true(all(diff(ch$R_Time) > 0))
      #The first point lies at the acquisition delay or at most one interval after it (LabSolutions' first-point time)
      h <- lcqc:::.sz_ddi_for_channel(ddi, if(nm == "Chromatogram") 1L else as.integer(sub("Ch", "", nm)))
      if(!is.null(h) && is.finite(h$delay)) {
        t1 <- ch$R_Time[1] * 60000; dt <- diff(ch$R_Time[1:2]) * 60000
        expect_true(t1 >= h$delay - 1e-6 && t1 <= h$delay + dt + 1e-6, info = basename(f))
      }
    }
    if(is.list(x$ptable)) {
      pt <- x$ptable[[1]]; ch <- x$chromatogram[[1]]
      expect_gte(nrow(pt), 1)
      expect_true(all(pt$RTime >= pt$ITime & pt$RTime <= pt$FTime))
      expect_equal(pt$AH, pt$Area / pt$Height, tolerance = 1e-3)
      expect_equal(sum(pt$Area_Percent), 100)
      #Peak-table retention times line up with the apexes: the median offset within one sampling interval (a
      #shift of the time axis by 2 or more samples fails); single peaks within a few samples, or within 0.5 % of
      #their width for broad peaks (e.g. a flat-topped solvent peak over thousands of samples)
      dt <- diff(ch$R_Time[1:2])
      top <- pt[order(-pt$Height), ][seq_len(min(10, nrow(pt))), ]
      off <- vapply(top$RTime, function(t) { w <- which(abs(ch$R_Time - t) < 10 * dt); (ch$R_Time[w[which.max(ch$Intensity[w])]] - t) / dt }, numeric(1))
      expect_lte(abs(stats::median(off)), 1)
      expect_true(all(abs(off) <= pmax(4, 0.005 * (top$FTime - top$ITime) / dt)), info = basename(f))
    }
    if(!is.null(x$metadata[["Sample Name"]])) expect_true(nzchar(x$metadata[["Sample Name"]]))
    expect_true(all(validUTF8(unlist(x$metadata))))
  }
})

test_that("Real .gcd files: intensities agree with chromConverter's reader (needs Python with olefile)", {
  #(opt-in: chromConverter and reticulate may set up or start a Python interpreter)
  skip_if_not(olefile_opt_in(), "Python cross-checks are off (set LCQC_TEST_OLEFILE=true to run them).")
  skip_if_not_installed("chromConverter")
  skip_if_not_installed("reticulate")
  fs <- test_chrom_files("GC-FID", "gcd")
  if(!reticulate::py_available(initialize = FALSE)) {
    py <- olefile_python()
    skip_if(!nzchar(py), "No Python with 'olefile' found")
    withr::local_envvar(RETICULATE_PYTHON = py)  #use that interpreter; never let reticulate install one
  }
  skip_if_not(isTRUE(tryCatch(reticulate::py_module_available("olefile"), error = function(e) FALSE)), "olefile not available")
  n <- 0
  for(f in fs) {
    #chromConverter cannot read every valid .gcd: it needs the processing data items of an integrated run
    #(never-processed files lack them) and fails on some multi-channel files; such files are not compared
    if(!"LSS Data Processing/2D Data Item" %in% lcqc:::.cfb_open(f)$streams$path) next
    ref <- tryCatch(chromConverter::read_shimadzu_gcd(f, format_out = "data.frame", read_metadata = FALSE), error = function(e) NULL)
    if(is.null(ref)) next
    n <- n + 1
    ch <- quiet(read_shim_bin(f))$chromatogram[[1]]
    expect_identical(ch$Intensity, as.numeric(if(is.data.frame(ref) || is.matrix(ref)) ref[, ncol(ref)] else ref), info = basename(f))
  }
  if(!n) skip("chromConverter could not read any of the .gcd test files.")
})

test_that("Real .lcd files: PDA matrix, Max Plot and channels follow the file's own tables", {
  fs <- test_chrom_files("LC", "lcd")
  for(f in fs) {
    x <- quiet(read_shim_bin(f, pda = TRUE))
    cfb <- lcqc:::.cfb_open(f)
    expect_equal(x$metadata$Type, "HPLC")
    pda <- x$pda
    if(is.null(pda)) next
    expect_equal(ncol(pda), lcqc:::.le_i32(cfb$read("PDA 3D Raw Data/Wavelength Table"), 0))
    expect_false(anyNA(pda))
    expect_true(all(pda[1, ] == 0))  #zeroed against the first spectrum, as LabSolutions shows it
    #Max Plot identical to the one LabSolutions stored in the file
    mp <- cfb$read("PDA 3D Raw Data/Max Plot")
    if(length(mp)) {
      expect_identical(x$chromatogram[["Max Plot"]][, 2], lcqc:::.sz_rc_concat(lcqc:::.sz_decode_rc(mp, keep_nvals = TRUE)), info = basename(f))
    }
    #2D detector chromatograms first, then the PDA channels (named by wavelength, "<wavelength> (PDA-Ch<k>)" when
    #two channels share one) and the Max Plot
    nms <- names(x$chromatogram)
    is_pda <- grepl("^[0-9.]+( \\(PDA-Ch\\d+\\))?$", nms) | nms == "Max Plot"
    n2d <- sum(!is_pda)
    expect_true(all(!is_pda[seq_len(n2d)]))
    chan <- lcqc:::.sz_pda_channels(cfb)
    pwl <- as.numeric(sub(" \\(PDA-Ch\\d+\\)$", "", setdiff(nms[is_pda], "Max Plot")))
    #wavelengths of the file's channel table (254 nm when no channel has one, with a warning)
    expect_true(all(pwl %in% c(round(chan$wl, 2), 254)), info = basename(f))
    #The first PDA peak table: its channel's chromatogram is returned, with the channel's wavelength and bandwidth.
    #LabSolutions numbers PDA channels from 0 (channel k is row k + 1 of the channel table).
    pdat <- if(is.list(x$ptable)) grep("^Peak Table\\(PDA-Ch\\d+\\)", names(x$ptable), value = TRUE) else character(0)
    if(length(pdat)) {
      kc <- as.integer(sub("^Peak Table\\(PDA-Ch(\\d+)\\).*$", "\\1", pdat[1]))
      k <- kc + 1L
      wn <- as.character(round(chan$wl[k], 2))
      cn <- intersect(c(paste0(wn, " (PDA-Ch", kc, ")"), wn), nms)[1]
      expect_false(is.na(cn), info = paste(basename(f), pdat[1]))
      if(is.na(cn)) next
      if(n2d == 0 && identical(cn, nms[1])) {
        expect_equal(as.numeric(x$metadata[["Wavelength(nm)"]]), chan$wl[k])
        expect_equal(as.numeric(x$metadata[["Bandwidth(nm)"]]), if(chan$bw[k] > 100) 4 else chan$bw[k])
      }
      pt <- x$ptable[[pdat[1]]]; ch <- x$chromatogram[[cn]]
      expect_true(all(pt$RTime >= pt$ITime & pt$RTime <= pt$FTime))
      #Height of the tallest peak agrees with LabSolutions' within 3 % (a wrong wavelength or channel moves it
      #further; the exact check against the vendor's export is in the ground-truth block). The baseline here is a
      #straight line between the peak's start and end, which is LabSolutions' baseline only when no comparable
      #peak shares the peak's window: in a cluster the check is left out, and so it is for processed channels and
      #for bands cut off by the end of the recorded wavelength range.
      j <- which.max(pt$Height)
      nb <- which(seq_len(nrow(pt)) != j & pt$FTime >= pt$ITime[j] & pt$ITime <= pt$FTime[j])
      plain <- isTRUE(chan$dorder[k] == 0) && isTRUE(bitwAnd(chan$pflag[k], 1L) == 0L) &&
        !grepl("(processed|deconvolution)", pdat[1])
      lam0 <- as.numeric(colnames(pda))
      inrange <- isTRUE(chan$wl[k] - chan$bw[k] >= min(lam0) && chan$wl[k] + chan$bw[k] <= max(lam0))
      if(plain && inrange && all(pt$Height[nb] < 0.05 * pt$Height[j])) {
        seg <- ch[ch$R_Time >= pt$ITime[j] & ch$R_Time <= pt$FTime[j], 2]
        base <- stats::approx(c(1, length(seg)), seg[c(1, length(seg))], seq_along(seg))$y
        expect_lt(abs(max(seg - base) / pt$Height[j] - 1), 0.03, label = paste("height ratio -1,", basename(f)))
      }
      #Apexes of the largest peaks line up with their retention times: the median offset within one sampling
      #interval (a shift of the time axis by 2 or more samples fails). Single peaks are not bounded: noise-level,
      #shoulder and saturated (flat-topped) peaks have no sharp apex.
      dt <- diff(ch$R_Time[1:2])
      top <- pt[order(-pt$Height), ][seq_len(min(5, nrow(pt))), ]
      off <- vapply(top$RTime, function(t) { w <- which(abs(ch$R_Time - t) < 10 * dt); (ch$R_Time[w[which.max(ch[w, 2])]] - t) / dt }, numeric(1))
      expect_lte(abs(stats::median(off)), 1)
    }
    #Custom wavelengths inside the recorded range, and the same from the PDA matrix
    lam <- as.numeric(colnames(pda))
    w2 <- unname(round(stats::quantile(lam, c(0.3, 0.6))))
    y <- quiet(read_shim_bin(f, wavelengths = w2, maxplot = FALSE))
    expect_equal(names(y$chromatogram), c(nms[seq_len(n2d)], as.character(w2)))
    expect_named(y$chromatogram[[n2d + 1]], c("R_Time", paste0("Intensity_", w2[1])))
    expect_identical(extract_pda_chroms(pda, w2, maxplot = FALSE), y$chromatogram[n2d + seq_along(w2)])
  }
  #chromConverter's decoder (pure R) agrees on the raw spectra of the first file with PDA data
  has3d <- vapply(fs, function(f) lcqc:::.cfb_size(lcqc:::.cfb_open(f), "PDA 3D Raw Data/3D Raw Data") > 1200, logical(1))
  if(requireNamespace("chromConverter", quietly = TRUE) && any(has3d)) {
    cfb <- lcqc:::.cfb_open(fs[has3d][1])
    nl <- lcqc:::.le_i32(cfb$read("PDA 3D Raw Data/Wavelength Table"), 0)
    r <- cfb$read("PDA 3D Raw Data/3D Raw Data")
    tf <- tempfile(); writeBin(r, tf); con <- file(tf, "rb"); on.exit(close(con))
    dsb <- get("decode_sz_block", asNamespace("chromConverter"))
    ref <- t(vapply(1:50, function(i) dsb(con)[seq_len(nl)], numeric(nl)))
    expect_equal(lcqc:::.sz_decode_rc(r)[1:50, 1:(nl - 1)], ref[, 1:(nl - 1)], ignore_attr = TRUE)
  }
})

test_that("Real .qgd files: TIC equals the stored TIC minus the detector base level of every scan", {
  fs <- test_chrom_files("GC-MS", "qgd")
  f <- fs[which.min(file.size(fs))]
  x <- quiet(read_shim_bin(f, mz = c(93, 136)))
  expect_named(x$chromatogram, c("TIC", "93.00", "136.00"))
  tic <- x$chromatogram$TIC
  expect_named(tic, c("Ret_Time", "Absolute_Intensity_TIC", "Relative_Intensity_TIC"))
  expect_equal(max(tic$Relative_Intensity_TIC), 100)
  expect_equal(x$metadata$Type, "GC-MS")
  #EIC over the whole mass range reproduces the TIC exactly
  all_ions <- quiet(read_shim_bin(f, mz = 300, mz_tol = 1e4))
  expect_equal(all_ions$chromatogram[[2]][, 2], tic$Absolute_Intensity_TIC)
  #Independent walk over the scan headers of the raw data
  cfb <- lcqc:::.cfb_open(f)
  stored <- lcqc:::.le_u64(cfb$read("GCMS Raw Data/TIC Data"))
  r <- cfb$read("GCMS Raw Data/MS Raw Data")
  u16 <- function(p) as.integer(r[p + 1]) + 256L * as.integer(r[p + 2])
  corr <- numeric(length(stored)); o <- 0
  for(i in seq_along(stored)) {
    nb <- u16(o + 20); nv <- u16(o + 22)
    corr[i] <- nv * u16(o + 10)
    o <- o + 32 + nv * (2 + nb)
  }
  expect_equal(tic$Absolute_Intensity_TIC, stored - corr)
})

#--- 9. Ground truth: the vendor's ASCII export of the same run (skipped if absent) ---------------

test_that("Ground truth: .gcd files reproduce LabSolutions' ASCII export of the same run", {
  n <- 0
  for(f in test_chrom_files("GC-FID", "gcd")) {
    e <- find_export(f)
    if(is.na(e)) next
    n <- n + 1
    L <- gt_lines(e)
    x <- quiet(read_shim(f))
    g <- gt_chrom(L, "[Chromatogram (Ch1)]")
    ch <- x$chromatogram[[1]]
    expect_equal(length(g$y), nrow(ch), info = basename(f))
    expect_lte(max(abs(g$y - ch$Intensity)), 0.5 + 1e-9)  #the export holds integers
    expect_lte(max(abs(g$t - ch$R_Time)), 5e-6 + 1e-12)   #...and times to 5 decimals
    gt_check_ptable(L, "[Peak Table(Ch1)]", x$ptable[[1]], basename(f))
    gt_check_meta(L, x$metadata, basename(f))
  }
  if(!n) skip("No ASCII exports of the .gcd test files found (set LCQC_TEST_EXPORTS).")
})

test_that("Ground truth: .lcd files reproduce LabSolutions' ASCII export (PDA 3D data, multi-chromatograms, peak tables)", {
  n <- 0
  for(f in test_chrom_files("LC", "lcd")) {
    e <- find_export(f)
    if(is.na(e)) next
    n <- n + 1
    L <- gt_lines(e)
    x <- quiet(read_shim_bin(f, pda = TRUE))
    p3 <- gt_pda3d(L)
    if(!is.null(p3)) {
      expect_equal(dim(p3$m), dim(x$pda))
      expect_equal(max(abs(p3$m - unname(x$pda))), 0)  #zeroed PDA data, identical
      expect_equal(p3$lam, as.numeric(colnames(x$pda)))
      expect_equal(p3$t, as.numeric(rownames(x$pda)))
    }
    for(h in grep("^\\[PDA Multi Chromatogram\\(Ch\\d+\\)\\]$", L, value = TRUE)) {
      g <- gt_chrom(L, h)
      wl <- gt_num(g$info[["Wavelength(nm)"]]); bw <- gt_num(g$info[["Bandwidth(nm)"]])
      y <- quiet(read_shim_bin(f, wavelengths = wl, bw = bw, maxplot = FALSE))$chromatogram[[as.character(round(wl, 2))]]
      expect_equal(length(g$y), nrow(y))
      expect_lte(max(abs(g$y - y[, 2])), 0.51)  #mean over wl +/- bw, interpolated; the export rounds to integers
      expect_lte(max(abs(g$t - y[, 1])), 5e-6 + 1e-12)
      #lcqc numbers PDA channels as LabSolutions does, so the export's "[Peak Table(PDA-Ch<k>)]" is lcqc's
      #"Peak Table(PDA-Ch<k>): <wavelength> nm" (V77)
      ph <- sub("PDA Multi Chromatogram", "Peak Table(PDA-", sub("\\(Ch", "Ch", h), fixed = TRUE)
      if(ph %in% L && is.list(x$ptable)) {
        nm <- names(x$ptable)[startsWith(names(x$ptable), paste0(sub("^\\[(.*)\\]$", "\\1", ph), ": ", round(wl, 2), " nm"))]
        expect_length(nm, 1)
        if(length(nm) == 1) gt_check_ptable(L, ph, x$ptable[[nm]], basename(f))
      }
    }
    gt_check_meta(L, x$metadata, basename(f))
  }
  if(!n) skip("No ASCII exports of the .lcd test files found (set LCQC_TEST_EXPORTS).")
})

test_that("Ground truth: .qgd files reproduce GCMSsolution's TIC export (base level subtracted)", {
  #.qgd files record no UTC offset: times are compared in the time zone of the instrument PC
  local_tz(Sys.getenv("LCQC_TEST_TZ", "Europe/Istanbul"))
  n <- 0
  for(f in test_chrom_files("GC-MS", "qgd")) {
    e <- find_export(f)
    if(is.na(e)) next
    L <- gt_lines(e)
    g <- gt_chrom(L, "[MS Chromatogram]", hdr = "^Ret\\.Time")
    if(is.null(g) || !grepl("TIC", g$info[["m/z"]])) next
    n <- n + 1
    tic <- quiet(read_shim_bin(f))$chromatogram$TIC
    m <- match(round(g$t, 3), round(tic$Ret_Time, 3))
    expect_true(all(!is.na(m)), info = basename(f))
    expect_lte(max(abs(g$y - tic[m, 2])), 5e-4 * max(abs(g$y)))
    expect_lte(max(abs(g$rel - tic[m, 3])), 0.05)
    gt_check_meta(L, quiet(read_shim_bin(f))$metadata, basename(f))
  }
  if(!n) skip("No ASCII exports of the .qgd test files found (set LCQC_TEST_EXPORTS).")
})

test_that("Ground truth: 2D detector files of Shimadzu's LabSolutions sample data (CF scaling, time axis) (F06, F23, F38)", {
  d <- .env_dirs("LCQC_TEST_VENDOR_LC", "")
  skip_if(!length(d), "Shimadzu LabSolutions LC sample data not available (set LCQC_TEST_VENDOR_LC).")
  n <- 0
  for(f in list.files(d[1], pattern = "\\.lcd$", full.names = TRUE, ignore.case = TRUE)) {
    e <- find_export(f)
    if(is.na(e)) next
    L <- gt_lines(e)
    hs <- grep("^\\[LC Chromatogram\\(", L, value = TRUE)
    if(!length(hs)) next
    n <- n + 1
    x <- quiet(read_shim_bin(f))
    g <- gt_chrom(L, hs[1])
    det <- names(x$chromatogram)[1]; ch <- x$chromatogram[[1]]
    #The export repeats the first point at t = 0: binary point k is export row k + 1
    k <- seq_len(min(nrow(ch), length(g$y) - 1))
    expect_lte(max(abs(g$y[k + 1] - ch[k, 2])), 0.5 + 1e-9)
    expect_lte(max(abs(g$t[k + 1] - ch$R_Time[k])), 5e-6 + 1e-12)
    expect_equal(x$metadata[["Intensity Units"]], "uV")
    expect_true(paste0("Peak Table(", det, ")") %in% names(x$ptable), info = basename(f))
  }
  if(!n) skip("No ASCII exports of the vendor sample files found (set LCQC_TEST_EXPORTS).")
})
