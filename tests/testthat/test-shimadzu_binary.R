#Regression tests for the Shimadzu binary reader (R/read_shim_bin.R), fix round 2: PDA channel numbering and
#listing as in LabSolutions, band rule per PDA method generation, exact PDA times, duplicated wavelengths,
#data-item matching for several 2D detectors, GC peak-table naming, damaged optional streams, m/z validation,
#metadata number format and the shipped synthetic example files.
#All files are synthetic and written at test time (helper-cfb.R primitives); every value is made up here.
#Real-file checks are skipped when the developer's data are not available.

skip_unless_full_tests()

quiet2 <- function(expr) suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out })
warns2 <- function(expr) {
  w <- character(0)
  val <- withCallingHandlers(quiet2(expr), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  list(value = val, warnings = w)
}
t_hexdbl <- function(x) paste(sprintf("%02X", as.integer(writeBin(as.numeric(x), raw(), size = 8, endian = "little"))), collapse = "")
t_gauss <- function(x, mu, sd) exp(-0.5 * ((x - mu) / sd)^2)

#--- Synthetic stream builders ------------------------------------------------------------------
#One data item (<DII>) of a "2D Data Item" stream; 'rdc' NA leaves the RDC element out
t_dii <- function(dsid, name, cn = 1L, rdc = NA, dk = 0L, rate = 40, delay = 0, end = 0, cf = 1, unit = "uV", atn = "") {
  paste0('<DII Rev="0" RevSrc="0"><DT>18</DT><DK>', dk, '</DK><LN>1</LN><CN>', cn, '</CN><CCID>1</CCID>',
         '<DDI><Axis ID="0" DUS="1"><US ID="1"><VF>', t_hexdbl(1), '</VF><Unit>', unit, '</Unit><UT>0</UT></US></Axis></DDI>',
         '<CF>', t_hexdbl(cf), '</CF><GF>', t_hexdbl(1), '</GF><Rate>', rate, '</Rate><AT>', t_hexdbl(end), '</AT><DLT>',
         t_hexdbl(delay), '</DLT><DSID>', dsid, '</DSID><DN>', name, '</DN>', if(!is.na(rdc)) paste0('<RDC>', rdc, '</RDC>'),
         '<ATN>', atn, '</ATN><SPR/></DII>')
}
t_ddi_stream <- function(diis) charToRaw(paste0('<GUD Type="2DDataItem" Rev="0" RevSrc="0">', paste(diis, collapse = ""), '<SPR/></GUD>'))
#Minimal XML File Property (equipment 1 = LC, 2 = GC)
t_fp <- function(equipment) c(as.raw(c(31, 0, 0, 4)), charToRaw(paste0('<?xml version="1.0"?>\n<FileProperty><dwCodePage>1252</dwCodePage></FileProperty>\n',
                                                                     '<?xml version="1.0"?>\n<DataFileProperty><equipment>', equipment,
                                                                     '</equipment></DataFileProperty>\n')))
#"VER1" peak table (times in ms)
t_ptable <- function(rt = numeric(0), area = numeric(0), height = numeric(0), bl = 1056L) {
  n <- length(rt)
  r <- raw(20 + n * bl)
  r[1:4] <- charToRaw("VER1"); r[5:8] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 20 + (i - 1) * bl
    r[o + 1:8] <- cfbw_le32(c(i, rt[i])); r[o + 9:16] <- cfbw_f64(area[i]); r[o + 25:32] <- cfbw_f64(height[i])
    r[o + 57:64] <- cfbw_le32(c(rt[i] - 3000, rt[i] + 3000)); r[o + 65:72] <- cfbw_f64(area[i] / height[i])
  }
  r
}
#PDA "Multi Chromato Table": 16-byte header (record count), 32-byte records
t_mct <- function(wl, bw = 4, dorder = 0L, dcoef = 0, flag = 0L) {
  n <- length(wl)
  bw <- rep_len(bw, n); dorder <- rep_len(dorder, n); dcoef <- rep_len(dcoef, n); flag <- rep_len(flag, n)
  r <- raw(16 + 32 * n)
  r[1:4] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 16 + (i - 1) * 32
    r[o + 1:12] <- cfbw_le32(c(round(wl[i] * 100), round(dcoef[i] * 100), dorder[i]))
    r[o + 13:14] <- cfbw_le16(bw[i]); r[o + 15] <- as.raw(flag[i])
  }
  r
}

#HPLC file with PDA data. 'mct' the channel-table wavelengths (record 1 = LabSolutions channel 0); 'sd' the
#channels with a per-channel processing result ("SD-PDA..."; under root "LC" the LCsolution "Slice Data-1<kk>");
#'pt' channel -> number of peaks of its table (0 = empty table); 'rev' the PDA method revision (NA: no method).
t_lcd_pda <- function(path, mct = c(190, 254, 300, rep(254, 14)), bw = 4, dorder = 0L, dcoef = 0, flag = 0L,
                      sd = 0:2, pt = c("0" = 1, "1" = 2, "2" = 2), pdvr = integer(0), root = c("LSS", "LC"), rev = 19L,
                      dlt = 0, nt = 150L, interval = 640L, lam = round(190 + (0:60) * 2.37, 2), streams = list()) {
  root <- match.arg(root)
  t_ms <- dlt + (seq_len(nt) - 1) * interval
  rt <- t_ms / 60000
  cube <- round(outer(rep(1, nt), 1500 + 5 * seq_along(lam)) + 3e5 * outer(t_gauss(rt, rt[1] + 0.4, 0.03), t_gauss(lam, 260, 20)) +
                  2e5 * outer(t_gauss(rt, rt[1] + 0.9, 0.04), t_gauss(lam, 310, 15)) + outer(seq_len(nt) %% 3, seq_along(lam) %% 4))
  zero <- sweep(cube, 2, cube[1, ])
  st <- list("File Property" = t_fp(1L),
             "PDA 3D Raw Data/3D Raw Data" = rc_stream(cube),
             "PDA 3D Raw Data/Wavelength Table" = cfbw_le32(c(length(lam), round(lam * 100))),
             "PDA 3D Raw Data/Max Plot" = rc_block(apply(zero, 1, max), hdr4 = interval),
             "PDA 3D Raw Data/3D Data Item" = t_ddi_stream(t_dii("PDA.1.1.PDA.1.3D", "PDA", cn = 100L, rate = interval, delay = dlt,
                                                                 end = t_ms[nt], unit = "uAU")))
  dp <- if(root == "LSS") "LSS Data Processing" else "LC Data Processing"
  if(length(mct)) st[[paste0(dp, "/Multi Chromato Table")]] <- t_mct(mct, bw, dorder, dcoef, flag)
  for(k in sd) st[[if(root == "LSS") paste0(dp, "/SD-PDA.1.1.PDA.1.", k) else paste0(dp, "/Slice Data-", 100 + k)]] <- raw(32)
  if(root == "LSS") for(k in names(pt)) {
    n <- pt[[k]]
    st[[paste0(dp, "/PT-PDA.1.1.PDA.1.", k)]] <- t_ptable(t_ms[round(nt * seq_len(n) / (n + 1))], area = 1e5 * seq_len(n) + as.numeric(k),
                                                         height = 1e4 * seq_len(n))
  }
  for(k in pdvr) st[[paste0(dp, "/PDVR-PDA.1.1.PDA.1.", k)]] <- raw(16)
  if(!is.na(rev)) st[["GUMM_Information/ShimadzuPDA.1/PDA.1.METHOD"]] <- charToRaw(sprintf('<GUD Type="SystemParameter" Rev="%d" RevSrc="%d"><SN></SN></GUD>', rev, rev))
  st[names(streams)] <- streams
  cfb_write(path, st)
  list(path = path, zero = zero, lam = lam, rt = rt)
}
#Independent references for the two band rules
ref_interp <- function(lam, w, bw, n = 20001) {
  vapply(seq_along(lam), function(j) {
    e <- numeric(length(lam)); e[j] <- 1
    lo <- max(w - bw, min(lam)); hi <- min(w + bw, max(lam))
    x <- seq(lo, hi, length.out = n); v <- stats::approx(lam, e, xout = x)$y
    sum((v[-1] + v[-n]) / 2 * diff(x)) / (hi - lo)
  }, numeric(1))
}
ref_diode <- function(lam, w, bw) { j <- abs(lam - w) <= bw + 1e-9; as.numeric(j) / sum(j) }

#--- PDA channels as LabSolutions lists them (V77, V07) ------------------------------------------

test_that("PDA channels: channel 0 is not listed; channels 1..N come from the per-channel processing results (V77)", {
  #Record 1 = channel 0 (190 nm, integrated), channels 1-2 listed, channel 3 (327 nm) has a stale table only
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(190, 254, 300, 327, rep(254, 13)), sd = 0:2, pt = c("0" = 3, "1" = 2, "2" = 1, "3" = 4))
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$chromatogram, c("254", "300", "Max Plot"))
  expect_named(x$ptable, c("Peak Table(PDA-Ch1): 254 nm", "Peak Table(PDA-Ch2): 300 nm"))
  expect_equal(nrow(x$ptable[[1]]), 2); expect_equal(nrow(x$ptable[[2]]), 1)
  expect_equal(x$metadata[["Wavelength(nm)"]], "254")
  #the channel table's record count is not the channel count
  expect_equal(nrow(lcqc:::.sz_pda_channels(lcqc:::.cfb_open(l$path))), 17)
  expect_equal(as.vector(lcqc:::.sz_pda_listed(lcqc:::.cfb_open(l$path), 17L)), 1:2)
  #user wavelengths: the same peak tables (of the listed channels)
  y <- quiet2(read_shim_bin(l$path, wavelengths = c(280, 330)))
  expect_named(y$chromatogram, c("280", "330", "Max Plot"))
  expect_named(y$ptable, names(x$ptable))
  #an empty table of a listed channel is not returned (no peaks)
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), sd = 0:2, pt = c("0" = 0, "1" = 0, "2" = 2))
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$chromatogram, c("254", "300", "Max Plot"))
  expect_named(x$ptable, "Peak Table(PDA-Ch2): 300 nm")
})

test_that("PDA channels without processing results: channels with peaks, else every configured channel (V77)", {
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(190, 254, 300, 327, rep(254, 13)), sd = integer(0), pt = c("0" = 2, "1" = 0, "2" = 0, "3" = 3))
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$chromatogram, c("327", "Max Plot"))
  expect_named(x$ptable, "Peak Table(PDA-Ch3): 327 nm")
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(190, 254, 300, 327, 0, rep(254, 12)), sd = integer(0), pt = c("0" = 0))
  w <- warns2(read_shim_bin(l$path))
  x <- w$value
  #every channel 1-16 as configured; the rows repeating channel 1's settings (unused rows) add nothing, and a row
  #without a wavelength is simply not set up (no warning)
  expect_named(x$chromatogram, c("254", "300", "327", "Max Plot"))
  expect_equal(x$ptable, "No peak table was found.")
  expect_length(w$warnings, 0)
})

test_that("PDA channels of the same wavelength are told apart as read_shim() does; exact repeats kept once (V77)", {
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(190, 250, 250, 250, rep(254, 13)), flag = c(0, 2, 1, 2, rep(0, 13)),
                 sd = 0:3, pt = c("1" = 1, "2" = 2, "3" = 1))
  w <- warns2(read_shim_bin(l$path))
  x <- w$value
  #channel 3 repeats channel 1 exactly (same trace), channel 2 is processed differently
  expect_named(x$chromatogram, c("250 (PDA-Ch1)", "250 (PDA-Ch2)", "Max Plot"))
  expect_identical(x$chromatogram[[1]][[2]], x$chromatogram[[2]][[2]])  #lcqc extracts plain absorbance for both
  expect_named(x$ptable, c("Peak Table(PDA-Ch1): 250 nm", "Peak Table(PDA-Ch2): 250 nm (processed: i-DReC/i-PDeA II)",
                           "Peak Table(PDA-Ch3): 250 nm"))
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "spectrally processed chromatograms (i-DReC range extension or i-PDeA II deconvolution)", fixed = TRUE)
  expect_match(w$warnings, "may not match them", fixed = TRUE)
})

test_that("Processed PDA channels: deconvolution and derivative labels and warning wording (V09)", {
  ch <- data.frame(wl = c(242, 210, 300), dorder = c(0L, 0L, 1L), dcoef = c(0, 0, 11.1), pflag = c(1L, 1L, 0L))
  expect_equal(lcqc:::.sz_pda_ptname(2, ch[1, ], deconv = TRUE), "Peak Table(PDA-Ch2): 242 nm (i-PDeA II deconvolution)")
  expect_equal(lcqc:::.sz_pda_ptname(3, ch[2, ]), "Peak Table(PDA-Ch3): 210 nm (processed: i-DReC/i-PDeA II)")
  expect_equal(lcqc:::.sz_pda_ptname(4, ch[3, ]), "Peak Table(PDA-Ch4): 300 nm, 1st derivative x11.1")
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(190, 254, 242, 300, rep(254, 13)), flag = c(0, 0, 1, 0, rep(0, 13)),
                 dorder = c(0, 0, 0, 1, rep(0, 13)), dcoef = c(0, 0, 0, 11.1, rep(0, 13)), sd = 0:3,
                 pt = c("1" = 1, "2" = 1, "3" = 1), pdvr = 2L)
  w <- warns2(read_shim_bin(l$path))
  expect_named(w$value$ptable, c("Peak Table(PDA-Ch1): 254 nm", "Peak Table(PDA-Ch2): 242 nm (i-PDeA II deconvolution)",
                                 "Peak Table(PDA-Ch3): 300 nm, 1st derivative x11.1"))
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "on derivative chromatograms (i-PDeA) and", fixed = TRUE)
  #derivative tables only: they do not match a plain-absorbance trace
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(190, 300, rep(254, 15)), dorder = c(0, 1, rep(0, 15)), dcoef = c(0, 2, rep(0, 15)),
                 sd = 0:1, pt = c("1" = 1))
  w <- warns2(read_shim_bin(l$path))
  expect_match(w$warnings, "will not match them", fixed = TRUE)
  expect_false(any(grepl("i-DReC", w$warnings)))
})

test_that("A listed PDA channel without a wavelength is reported, not dropped silently (V07)", {
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(0, 0, 254, rep(254, 14)), sd = 0:2, pt = c("2" = 1))
  w <- warns2(read_shim_bin(l$path))
  expect_named(w$value$chromatogram, c("254", "Max Plot"))
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "PDA channel 1 of '.*' has no wavelength \\(0 nm\\)")
  #channel 0 at 0 nm (LCsolution files before a wavelength was picked) is not a listed channel: no warning
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(0, 220, 245, rep(254, 14)), sd = 0:1, pt = c("1" = 1))
  w <- warns2(read_shim_bin(l$path))
  expect_named(w$value$chromatogram, c("220", "Max Plot"))
  expect_length(w$warnings, 0)
})

test_that("LCsolution layout: every wavelength set up under 'LC Data Processing' is extracted (V77, V07, C04)", {
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(0, 220, 245, 260, 270, rep(254, 12)), root = "LC", sd = 0:2, pt = c(), rev = NA)
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$chromatogram, c("220", "245", "260", "270", "254", "Max Plot"))
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), mct = c(200, 220, 245, 260, 270, rep(254, 12)), root = "LC", sd = 0:1, pt = c(), rev = NA)
  expect_named(quiet2(read_shim_bin(l$path))$chromatogram, c("200", "220", "245", "260", "270", "254", "Max Plot"))
})

#--- Band rule per PDA method generation (V03, V04) and repeated wavelengths (V06) --------------

test_that("Band weights: plain diode mean for older PDA methods, interpolated mean otherwise (V03, V04)", {
  lam <- c(240.3, 241.6, 242.9, 244.2, 245.5, 246.8, 248.1)
  expect_equal(lcqc:::.sz_band_weights(lam, 244, 2, interp = FALSE), ref_diode(lam, 244, 2))
  expect_equal(sum(lcqc:::.sz_band_weights(lam, 244, 2, interp = FALSE)), 1)
  expect_equal(lcqc:::.sz_band_weights(lam, 244, 2), ref_interp(lam, 244, 2), tolerance = 1e-6)
  #bw 0 and a band holding no diode: interpolation in both rules
  expect_equal(lcqc:::.sz_band_weights(lam, 244, 0, interp = FALSE), lcqc:::.sz_band_weights(lam, 244, 0))
  expect_equal(lcqc:::.sz_band_weights(lam, 244.8, 0.1, interp = FALSE), lcqc:::.sz_band_weights(lam, 244.8, 0.1))
  #rule from the revision of the PDA method stream
  mk <- function(txt) {
    p <- if(is.null(txt)) character(0) else "GUMM_Information/ShimadzuPDA.1/PDA.1.METHOD"
    list(file = "x.lcd", streams = data.frame(path = p, size = rep(1, length(p))),
         read = function(path, n = Inf) if(is.null(txt)) NULL else charToRaw(txt))
  }
  expect_true(lcqc:::.sz_pda_band_interp(mk('<GUD Type="SystemParameter" Rev="19" RevSrc="19"><SN></SN>')))
  expect_true(lcqc:::.sz_pda_band_interp(mk('<GUD Type="SystemParameter" Rev="21" RevSrc="2">')))
  expect_false(lcqc:::.sz_pda_band_interp(mk('<GUD Type="SystemParameter" Rev="10" RevSrc="19">')))
  expect_false(lcqc:::.sz_pda_band_interp(mk('<GUD Type="SystemParameter" Rev="0" RevSrc="0">')))
  expect_true(lcqc:::.sz_pda_band_interp(mk(NULL)))  #no method stream (LCsolution): interpolated
  expect_true(lcqc:::.sz_pda_band_interp(mk("<GUD>")))  #no revision
})

test_that("Older PDA method: chromatograms are diode means, and extract_pda_chroms() follows the file's rule (V03, V04)", {
  for(rev in c(10L, 19L)) {
    l <- t_lcd_pda(tempfile(fileext = ".lcd"), rev = rev)
    x <- quiet2(read_shim_bin(l$path, pda = TRUE))
    ref <- if(rev < 19) ref_diode(l$lam, 254, 4) else ref_interp(l$lam, 254, 4)
    expect_equal(x$chromatogram[["254"]][[2]], drop(l$zero %*% ref), tolerance = 1e-7, info = rev)
    expect_equal(attr(x$pda, "band_rule"), if(rev < 19) "diode" else "interp")
    e <- extract_pda_chroms(x$pda, c(254, 300), bw = 4)
    y <- quiet2(read_shim_bin(l$path, wavelengths = c(254, 300), metadata = FALSE))$chromatogram
    expect_identical(e, y, info = rev)
  }
  #a matrix without the attribute (e.g. subsetted) is extracted with the interpolated rule
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), rev = 10L)
  x <- quiet2(read_shim_bin(l$path, pda = TRUE))
  p <- x$pda[, seq_len(ncol(x$pda))]
  expect_null(attr(p, "band_rule"))
  expect_equal(extract_pda_chroms(p, 254, maxplot = FALSE)[[1]][[2]], drop(l$zero %*% ref_interp(l$lam, 254, 4)), tolerance = 1e-7)
})

test_that("Repeated wavelengths: weights stay finite and sum to 1 (V06)", {
  w <- lcqc:::.sz_band_weights(c(200, 201, 201, 202), 201, 1)
  expect_false(anyNA(w)); expect_equal(sum(w), 1)
  expect_equal(lcqc:::.sz_band_weights(c(200, 201, 202, 202), 202, 0), c(0, 0, 0, 1))
  #unchanged for distinct wavelengths
  lam <- c(200, 201.2, 202.5, 203.7, 205)
  expect_equal(lcqc:::.sz_band_weights(lam, 202.6, 1.5), ref_interp(lam, 202.6, 1.5), tolerance = 1e-6)
  #a matrix whose rounded column names repeat: no silent down-scaling
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), lam = round(250 + (0:40) * 0.52, 2), mct = c(255, 260, 265, rep(260, 14)))
  x <- quiet2(read_shim_bin(l$path, pda = TRUE))
  p <- x$pda
  colnames(p) <- round(as.numeric(colnames(p)))
  expect_true(anyDuplicated(colnames(p)) > 0)
  true <- extract_pda_chroms(x$pda, 260, maxplot = FALSE)[[1]][[2]]
  dup <- extract_pda_chroms(p, 260, maxplot = FALSE)[[1]][[2]]
  expect_false(anyNA(dup))
  expect_lt(abs(max(dup) / max(true) - 1), 0.02)
})

#--- Exact PDA times (V36) ------------------------------------------------------------------------

test_that("The PDA matrix carries its exact times: extract_pda_chroms() is identical to read_shim_bin() for any delay (V36)", {
  for(d in c(0, 100.5, 0.25, 1e-7)) {
    l <- t_lcd_pda(tempfile(fileext = ".lcd"), dlt = d)
    x <- quiet2(read_shim_bin(l$path, pda = TRUE))
    expect_equal(attr(x$pda, "rt"), l$rt, tolerance = 0, info = d)
    expect_equal(as.numeric(rownames(x$pda)), round(l$rt, 5), info = d)
    for(wl in list(c(222, 260), 254)) {
      y <- quiet2(read_shim_bin(l$path, wavelengths = wl, metadata = FALSE))$chromatogram
      expect_identical(extract_pda_chroms(x$pda, wl), y, info = paste(d, paste(wl, collapse = ",")))
    }
    expect_identical(extract_pda_chroms(x$pda, NULL)[["Max Plot"]], x$chromatogram[["Max Plot"]], info = d)
  }
  #a stale attribute (rows changed) is not used: times come from the row names
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), dlt = 100.5)
  x <- quiet2(read_shim_bin(l$path, pda = TRUE))
  p <- x$pda; rownames(p) <- seq(0, by = 0.01, length.out = nrow(p))
  expect_equal(extract_pda_chroms(p, 254)[[1]][[1]], seq(0, by = 0.01, length.out = nrow(p)))
})

#--- Several 2D detectors (V78) -------------------------------------------------------------------

#LC file with 2D detector channels only. 'items' the detector data items; 'ks' the raw-data channels written.
t_lcd_2d <- function(path, items, ks = c(1L, 2L), n = c(600L, 300L), interval = c(200L, 500L), pts = character(0)) {
  vals <- lapply(seq_along(ks), function(i) round(21000 * (i + 1) + 4e5 * t_gauss(seq_len(n[i]), n[i] / 2, 15)))
  st <- list("File Property" = t_fp(1L),
             "LSS Raw Data/2D Data Item" = t_ddi_stream(c(t_dii("LC.1.1.PUMP.1.ST#1", "Pump A Pressure", dk = 2L, rate = 1000, unit = "bar"), items)))
  for(i in seq_along(ks)) st[[paste0("LSS Raw Data/Chromatogram Ch", ks[i])]] <- rc_block(vals[[i]], hdr4 = interval[i])
  for(id in pts) st[[paste0("LSS Data Processing/PT-", id)]] <- t_ptable(60000, 5e5, 4e4)
  cfb_write(path, st)
  list(path = path, vals = vals, n = n, interval = interval)
}
itemA <- function(cn = 1L, rdc = NA, dsid = "LC.1.1.DET.1.CH#1") t_dii(dsid, "Detector A Ch1", cn = cn, rdc = rdc, rate = 200, delay = 0, cf = 1 / 210, unit = "uV",
                                                                     atn = "[LC Chromatogram(Detector A-Ch1)]")
itemB <- function(cn = 2L, rdc = NA, dsid = "LC.1.1.DET.2.CH#1") t_dii(dsid, "Detector B Ch1", cn = cn, rdc = rdc, rate = 500, delay = 30000, cf = 1 / 310,
                                                                     unit = "nRIU", atn = "[LC Chromatogram(Detector B-Ch1)]")
#Expected traces: A in stream Ch1 (CF 1/210, 200 ms, no delay), B in stream Ch2 (CF 1/310, 500 ms, 0.5 min delay)
check_dual <- function(x, l, info) {
  expect_named(x$chromatogram, c("Detector A Ch1", "Detector B Ch1"))
  a <- x$chromatogram[["Detector A Ch1"]]; b <- x$chromatogram[["Detector B Ch1"]]
  expect_equal(a[[2]], l$vals[[1]] / 210, info = info)
  expect_equal(b[[2]], l$vals[[2]] / 310, info = info)
  expect_equal(a[[1]], seq_len(l$n[1]) * 200 / 60000, info = info)
  expect_equal(b[[1]], (30000 + seq_len(l$n[2]) * 500) / 60000, info = info)
}

test_that("Two 2D detectors: each channel gets its own data item (CF, delay, unit, name) in every layout (V78)", {
  #distinct channel numbers, in either order in the XML
  for(ord in 1:2) {
    items <- list(itemA(cn = 1L), itemB(cn = 2L))[if(ord == 1) 1:2 else 2:1]
    l <- t_lcd_2d(tempfile(fileext = ".lcd"), unlist(items), pts = c("LC.1.1.DET.1.CH#1", "LC.1.1.DET.2.CH#1"))
    w <- warns2(read_shim_bin(l$path, metadata = TRUE))
    expect_length(w$warnings, 0)
    check_dual(w$value, l, paste("order", ord))
    expect_named(w$value$ptable, c("Peak Table(Detector A Ch1)", "Peak Table(Detector B Ch1)"))
    expect_equal(w$value$metadata[["Intensity Units"]], "uV")
  }
  #both detectors number their channel 1; the RDC values tell the raw-data channels apart
  l <- t_lcd_2d(tempfile(fileext = ".lcd"), c(itemB(cn = 1L, rdc = 2L), itemA(cn = 1L, rdc = 1L)), pts = "LC.1.1.DET.2.CH#1")
  w <- warns2(read_shim_bin(l$path, metadata = FALSE))
  expect_length(w$warnings, 0)
  check_dual(w$value, l, "rdc")
  #only detector B integrated: its table pairs with its own trace
  expect_named(w$value$ptable, "Peak Table(Detector B Ch1)")
  #both channel 1 and no RDC: matched in detector order (DET.1, DET.2), with a warning
  l <- t_lcd_2d(tempfile(fileext = ".lcd"), c(itemB(cn = 1L), itemA(cn = 1L)), pts = "LC.1.1.DET.2.CH#1")
  w <- warns2(read_shim_bin(l$path, metadata = FALSE))
  check_dual(w$value, l, "order")
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "matched in detector order (Ch1 = Detector A Ch1, Ch2 = Detector B Ch1)", fixed = TRUE)
  expect_named(w$value$ptable, "Peak Table(Detector B Ch1)")
})

test_that("Two 2D detectors: conflicting identifiers and channels without a data item are reported (V78)", {
  #channel numbers and RDC values disagree: channel numbers are used, with a warning
  l <- t_lcd_2d(tempfile(fileext = ".lcd"), c(itemA(cn = 1L, rdc = 2L), itemB(cn = 2L, rdc = 1L)))
  w <- warns2(read_shim_bin(l$path, metadata = FALSE))
  check_dual(w$value, l, "conflict")
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "differently by channel number and by other identifiers", fixed = TRUE)
  #a stream that no data item describes: values as stored, times from 0, and a warning
  l <- t_lcd_2d(tempfile(fileext = ".lcd"), itemA(cn = 1L), ks = c(1L, 3L))
  w <- warns2(read_shim_bin(l$path, metadata = FALSE))
  expect_named(w$value$chromatogram, c("Detector A Ch1", "Ch3"))
  expect_equal(w$value$chromatogram[["Ch3"]][[2]], l$vals[[2]])
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "No data item describes detector channel 'Chromatogram Ch3'", fixed = TRUE)
  #one detector item and one stream of another number: unambiguous, no warning
  l <- t_lcd_2d(tempfile(fileext = ".lcd"), itemB(cn = 1L), ks = 2L, n = 300L, interval = 500L)
  w <- warns2(read_shim_bin(l$path, metadata = FALSE))
  expect_length(w$warnings, 0)
  expect_named(w$value$chromatogram, "Detector B Ch1")
  expect_equal(w$value$chromatogram[[1]][[2]], l$vals[[1]] / 310)
})

#--- GC files: Status stream (V01), table names (V80), metadata format (V11) ---------------------

#GC file: FID channels 'ks' (40 ms; detector k delayed by 'delay'), data items, optional Status stream with
#first-point time 't1' (ms), and peak tables under the given stream IDs
t_gcd <- function(path, ks = 1L, n = 900L, delay = 0, t1 = NA, pts = character(0), items = TRUE) {
  ys <- lapply(ks, function(k) 1000 * k + 5e4 * t_gauss(seq_len(n), n * (0.2 + 0.2 * k), 6) + (seq_len(n) %% 7) / 8)
  st <- list("File Property" = t_fp(2L))
  if(items) st[["LSS Raw Data/2D Data Item"]] <- t_ddi_stream(vapply(ks, function(k) t_dii(paste0("GC.1.1.DET.", k, ".DetCh"), paste0("FID", k), cn = k,
                                                                                            rdc = k, delay = delay, end = delay + n * 40,
                                                                                            atn = paste0("[Chromatogram (Ch", k, ")]")), ""))
  for(i in seq_along(ks)) st[[paste0("LSS Raw Data/Chromatogram Ch", ks[i])]] <- c(cfbw_le32(c(17234L, 40L, n, 24 + 8 * n, 0L, 0L)), cfbw_f64(ys[[i]]))
  if(!is.na(t1)) st[["LSS Raw Data/Chromatogram Status"]] <- cfbw_le32(c(1L, 0L, n * 40L, t1, rep(0L, 12)))
  for(i in seq_along(pts)) st[[paste0("LSS Data Processing/PT-", pts[i])]] <- t_ptable(60000 + 1000 * i, 1e5 * i, 1e4 * i, bl = 792L)
  cfb_write(path, st)
  list(path = path, ys = ys)
}

test_that("GC peak tables are named after the channel of their data source, not their position (V80)", {
  #channel 1 not integrated: channel 2's table keeps its channel number
  l <- t_gcd(tempfile(fileext = ".gcd"), ks = 1:2, pts = "GC.1.1.DET.2.DetCh")
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$chromatogram, c("Ch1", "Ch2"))
  expect_named(x$ptable, "Peak Table(Ch2)")
  #both integrated (stream order reversed): channel order
  l <- t_gcd(tempfile(fileext = ".gcd"), ks = 1:2, pts = c("GC.1.1.DET.2.DetCh", "GC.1.1.DET.1.DetCh"))
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$ptable, c("Peak Table(Ch1)", "Peak Table(Ch2)"))
  expect_equal(x$ptable[["Peak Table(Ch2)"]]$Area, 1e5)
  #table stream IDs cut short ('DataSourceID_'): matched by detector number
  l <- t_gcd(tempfile(fileext = ".gcd"), ks = 1:2, pts = "GC.1.1.DET.2.DataSourceID_")
  expect_named(quiet2(read_shim_bin(l$path))$ptable, "Peak Table(Ch2)")
  #a table that no channel can be told for is named after its data source
  l <- t_gcd(tempfile(fileext = ".gcd"), ks = 1:2, pts = "GC.1.1.OTHER.7")
  expect_named(quiet2(read_shim_bin(l$path))$ptable, "Peak Table(GC.1.1.OTHER.7)")
  #a single channel keeps the usual names
  l <- t_gcd(tempfile(fileext = ".gcd"), ks = 1L, pts = "GC.1.1.DET.1.DataSourceID_")
  x <- quiet2(read_shim_bin(l$path))
  expect_named(x$chromatogram, "Chromatogram"); expect_named(x$ptable, "Peak Table(Ch1)")
})

test_that("Metadata numbers are written out in full, not in scientific notation (V11)", {
  l <- t_gcd(tempfile(fileext = ".gcd"), t1 = 10L)
  x <- quiet2(read_shim_bin(l$path))
  expect_equal(x$chromatogram[[1]][1, 1], 10 / 60000)
  expect_equal(x$metadata[["Start Time(min)"]], "0.0002")
  expect_false(any(grepl("e-0", unlist(x$metadata), fixed = TRUE)))
  l <- t_gcd(tempfile(fileext = ".gcd"), delay = 90000, t1 = 90000L)
  expect_equal(quiet2(read_shim_bin(l$path))$metadata[["Start Time(min)"]], "1.5")
})

test_that("A damaged optional stream stops with 'lcqc_damaged_file'; a missing one falls back (V01)", {
  #reader copies whose read() treats one stream as damaged, or as absent
  damage <- function(cfb, which) {
    rd <- cfb$read
    cfb$read <- function(path, n = Inf) {
      if(identical(path, which)) lcqc:::.cfb_damaged(cfb$file, paste0("stream '", path, "' extends beyond the end of the file"))
      rd(path, n)
    }
    cfb
  }
  drop_stream <- function(cfb, which) {
    rd <- cfb$read
    cfb$read <- function(path, n = Inf) if(identical(path, which)) NULL else rd(path, n)
    cfb$streams <- cfb$streams[cfb$streams$path != which, ]
    cfb
  }
  #GC: 'Chromatogram Status' damaged -> error; missing -> times from the delay
  l <- t_gcd(tempfile(fileext = ".gcd"), t1 = 10L)
  cfb <- lcqc:::.cfb_open(l$path)
  expect_error(lcqc:::.sz_read_gcd(damage(cfb, "LSS Raw Data/Chromatogram Status")), class = "lcqc_damaged_file")
  r <- lcqc:::.sz_read_gcd(drop_stream(cfb, "LSS Raw Data/Chromatogram Status"))
  expect_equal(r$chroms[[1]]$R.Time[1], 0)
  expect_equal(lcqc:::.sz_read_gcd(cfb)$chroms[[1]]$R.Time[1], 10 / 60000)
  #'File Property Original' damaged -> error; missing -> the code page of 'File Property'
  expect_error(lcqc:::.sz_file_enc(damage(cfb, "File Property Original")), class = "lcqc_damaged_file")
  expect_equal(lcqc:::.sz_file_enc(cfb)$acq, "CP1252")
  #PDA: 3D Data Item or Max Plot damaged -> error; missing -> next source
  l <- t_lcd_pda(tempfile(fileext = ".lcd"), dlt = 6000)
  cfb <- lcqc:::.cfb_open(l$path)
  for(s in c("PDA 3D Raw Data/3D Data Item", "PDA 3D Raw Data/Max Plot")) {
    expect_error(lcqc:::.sz_read_lcd(damage(cfb, s)), class = "lcqc_damaged_file", info = s)
  }
  r <- lcqc:::.sz_read_lcd(drop_stream(cfb, "PDA 3D Raw Data/Max Plot"))  #interval from the data item
  expect_equal(r$chroms[["254"]]$R.Time, l$rt)
})

#--- GC-MS m/z arguments (V13) --------------------------------------------------------------------

test_that("Invalid m/z or tolerance stop with an error instead of an 'NA' trace (V13)", {
  q <- system.file("extdata", "synthetic_ms.qgd", package = "lcqc")
  skip_if(!nzchar(q), "synthetic .qgd example not installed")
  msg <- "Arguments 'mz' (numeric m/z values) and 'mz_tol' (a single non-negative number) are invalid."
  for(a in list(list(mz = NA), list(mz = "abc"), list(mz = c(93, NA)), list(mz = 93, mz_tol = NA), list(mz = 93, mz_tol = -1),
                list(mz = 93, mz_tol = "x"), list(mz = 93, mz_tol = c(0.5, 1)))) {
    expect_error(quiet2(do.call(read_shim_bin, c(list(q), a))), msg, fixed = TRUE, info = paste(names(a), a, collapse = " "))
  }
  x <- quiet2(read_shim_bin(q, mz = c("93", 136), mz_tol = 0))
  expect_named(x$chromatogram, c("TIC", "93.00", "136.00"))
})

#--- Shipped synthetic example files (V72) --------------------------------------------------------

test_that("The synthetic example files read as documented in the examples (V72)", {
  lcd <- system.file("extdata", "synthetic_pda.lcd", package = "lcqc")
  gcd <- system.file("extdata", "synthetic_fid.gcd", package = "lcqc")
  qgd <- system.file("extdata", "synthetic_ms.qgd", package = "lcqc")
  skip_if(!all(nzchar(c(lcd, gcd, qgd))), "synthetic example files not installed")
  expect_lt(sum(file.size(c(lcd, gcd, qgd))), 200 * 1024)
  w <- warns2(read_shim_bin(lcd, pda = TRUE))
  expect_length(w$warnings, 0)
  lc <- w$value
  expect_named(lc$chromatogram, c("254", "280", "Max Plot"))
  expect_named(lc$ptable, c("Peak Table(PDA-Ch1): 254 nm", "Peak Table(PDA-Ch2): 280 nm"))
  expect_equal(dim(lc$pda), c(240L, 91L))
  expect_equal(attr(lc$pda, "band_rule"), "interp")
  #the stored peak tables were computed from the same traces
  pt <- lc$ptable[[1]]; ch <- lc$chromatogram[["254"]]
  expect_equal(pt$RTime, ch$R_Time[vapply(pt$RTime, function(t) which.min(abs(ch$R_Time - t)), 1L)], tolerance = 1e-4)
  expect_identical(extract_pda_chroms(lc$pda, c(254, 280), bw = 4), quiet2(read_shim_bin(lcd, wavelengths = c(254, 280), bw = 4, metadata = FALSE))$chromatogram)
  gc <- quiet2(read_shim_bin(gcd))
  expect_named(gc$chromatogram, "Chromatogram"); expect_named(gc$ptable, "Peak Table(Ch1)")
  expect_equal(nrow(gc$ptable[[1]]), 5)
  ms <- quiet2(read_shim_bin(qgd, mz = c(93, 136)))
  expect_named(ms$chromatogram, c("TIC", "93.00", "136.00"))
  expect_true(all(vapply(ms$chromatogram, function(z) max(z[[2]]) > 0, logical(1))))
  #no private metadata: the made-up sample names
  expect_equal(c(lc$metadata[["Sample Name"]], gc$metadata[["Sample Name"]], ms$metadata[["Sample Name"]]),
               c("Synthetic standard mix", "Synthetic alkane mix", "Synthetic terpene mix"))
})

#--- Roxygen hygiene (V69) ------------------------------------------------------------------------

test_that("No roxygen-style comment lines inside function bodies of the binary reader (V69)", {
  src <- test_path("..", "..", "R", "read_shim_bin.R")
  skip_if(!file.exists(src), "package sources not available")
  L <- readLines(src, warn = FALSE)
  expect_equal(grep("^[[:space:]]+#'", L, value = TRUE), character(0))
  skip_if_not_installed("roxygen2")
  blocks <- roxygen2::parse_file(src, env = NULL)
  documented <- vapply(blocks, function(b) !any(vapply(b$tags, function(t) t$tag == "noRd", logical(1))), logical(1))
  obj <- vapply(blocks[documented], function(b) sub("^`?([^ `]+)`? <-.*$", "\\1", paste(deparse(b$call), collapse = " ")), "")
  expect_setequal(obj, c("read_shim_bin", "extract_pda_chroms"))
})

#--- Real files (developer data; skipped elsewhere) ------------------------------------------------

test_that("Real .lcd files: method channels and peak tables named as read_shim() names those of the export (V77)", {
  n <- 0
  for(f in test_chrom_files("LC", "lcd")) {
    e <- find_export(f)
    if(is.na(e)) next
    a <- quiet2(suppressWarnings(read_shim(e, mode = "lc")))
    b <- quiet2(suppressWarnings(read_shim_bin(f, metadata = FALSE)))
    L <- gt_lines(e)
    if(any(grepl("^\\[LC Chromatogram", L))) next  #2D detector exports name those channels by wavelength (see read_shim_bin docs)
    n <- n + 1
    expect_identical(names(b$chromatogram), c(names(a$chromatogram), "Max Plot"), info = basename(f))
    expect_identical(names(b$ptable), names(a$ptable)[!vapply(a$ptable, function(p) identical(p, NA), logical(1))], info = basename(f))
    #the export's channel count
    nch <- gt_num(gt_kv(gt_block(L, "[Configuration]"))[["# of Channels"]])
    expect_equal(length(b$chromatogram) - 1, nch, info = basename(f))
    #the first method channel reproduces the export's trace (both band rules are exact to integer rounding)
    g <- gt_chrom(L, grep("^\\[PDA Multi Chromatogram\\(Ch1\\)\\]$", L, value = TRUE)[1])
    y <- b$chromatogram[[1]]
    m <- match(round(g$t, 4), round(y[[1]], 4))
    expect_lte(max(abs(g$y[!is.na(m)] - y[[2]][m[!is.na(m)]])), 0.51)
  }
  if(!n) skip("No ASCII exports of the PDA test files found (set LCQC_TEST_EXPORTS).")
})
#Regression tests for the Shimadzu binary reader (R/read_shim_bin.R), fix round 3: data items of 2D detector
#channels that share a channel number (A03) or have no data kind (A05), the peak table of a detector channel
#whose trace is missing (A04), the wording of the help on PDA channel listing and the GC-MS TIC (A02, A29/A36), and
#the default PDA channels of LCsolution files: every wavelength set up in the channel table (C04).
#All files are synthetic and written at test time (helper-cfb.R primitives); every value is made up here.

t3_quiet <- function(expr) suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out })
t3_warns <- function(expr) {
  w <- character(0)
  val <- withCallingHandlers(t3_quiet(expr), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  list(value = val, warnings = w)
}
t3_hexdbl <- function(x) paste(sprintf("%02X", as.integer(writeBin(as.numeric(x), raw(), size = 8, endian = "little"))), collapse = "")
t3_gauss <- function(x, mu, sd) exp(-0.5 * ((x - mu) / sd)^2)

#One data item (<DII>) of a "2D Data Item" stream; 'dk' or 'rdc' NA leave that element out
t3_dii <- function(dsid, name, cn = 1L, rdc = NA, dk = 0L, rate = 200, delay = 0, cf = 1, unit = "uV", atn = "") {
  paste0('<DII Rev="0" RevSrc="0"><DT>18</DT>', if(!is.na(dk)) paste0('<DK>', dk, '</DK>'), '<LN>1</LN><CN>', cn, '</CN><CCID>1</CCID>',
         '<DDI><Axis ID="0" DUS="1"><US ID="1"><VF>', t3_hexdbl(1), '</VF><Unit>', unit, '</Unit><UT>0</UT></US></Axis></DDI>',
         '<CF>', t3_hexdbl(cf), '</CF><GF>', t3_hexdbl(1), '</GF><Rate>', rate, '</Rate><AT>', t3_hexdbl(0), '</AT><DLT>',
         t3_hexdbl(delay), '</DLT><DSID>', dsid, '</DSID><DN>', name, '</DN>', if(!is.na(rdc)) paste0('<RDC>', rdc, '</RDC>'),
         '<ATN>', atn, '</ATN><SPR/></DII>')
}
t3_ddi_stream <- function(diis) charToRaw(paste0('<GUD Type="2DDataItem" Rev="0" RevSrc="0">', paste(diis, collapse = ""), '<SPR/></GUD>'))
#Minimal XML File Property (equipment 1 = LC, 2 = GC)
t3_fp <- function(equipment) c(as.raw(c(31, 0, 0, 4)), charToRaw(paste0('<?xml version="1.0"?>\n<FileProperty><dwCodePage>1252</dwCodePage></FileProperty>\n',
                                                                      '<?xml version="1.0"?>\n<DataFileProperty><equipment>', equipment,
                                                                      '</equipment></DataFileProperty>\n')))
#"VER1" peak table (retention times in ms)
t3_ptable <- function(rt, bl = 1056L) {
  n <- length(rt)
  r <- raw(20 + n * bl)
  r[1:4] <- charToRaw("VER1"); r[5:8] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 20 + (i - 1) * bl
    r[o + 1:8] <- cfbw_le32(c(i, rt[i])); r[o + 9:16] <- cfbw_f64(1e5 * i); r[o + 25:32] <- cfbw_f64(1e4 * i)
    r[o + 57:64] <- cfbw_le32(c(rt[i] - 3000, rt[i] + 3000)); r[o + 65:72] <- cfbw_f64(10)
  }
  r
}
#LC file with 2D detector channels: 'items' the data items (a pump status item is added), 'chans' the traces
#by raw-data channel number (200 ms), 'pts' the peak tables (stream ID -> retention times in ms), 'extra' more streams
t3_lcd <- function(items, chans, pts = list(), extra = list()) {
  path <- tempfile(fileext = ".lcd")
  st <- list("File Property" = t3_fp(1L),
             "LSS Raw Data/2D Data Item" = t3_ddi_stream(c(t3_dii("LC.1.1.PUMP.1.ST#1", "Pump A Pressure", dk = 2L, rate = 1000, unit = "bar"), items)))
  for(k in names(chans)) st[[paste0("LSS Raw Data/Chromatogram Ch", k)]] <- rc_block(chans[[k]], hdr4 = 200L)
  for(id in names(pts)) st[[paste0("LSS Data Processing/PT-", id)]] <- t3_ptable(pts[[id]])
  cfb_write(path, c(st, extra))
  path
}
#GC file with FID channels 'ks' (40 ms, 900 points), the given data items and peak tables
t3_gcd <- function(items, ks = 1L, pts = list()) {
  path <- tempfile(fileext = ".gcd")
  st <- list("File Property" = t3_fp(2L), "LSS Raw Data/2D Data Item" = t3_ddi_stream(items))
  for(k in ks) st[[paste0("LSS Raw Data/Chromatogram Ch", k)]] <- c(cfbw_le32(c(17234L, 40L, 900L, 24L + 8L * 900L, 0L, 0L)),
                                                                    cfbw_f64(1000 * k + 5e4 * t3_gauss(1:900, 300, 6)))
  for(id in names(pts)) st[[paste0("LSS Data Processing/PT-", id)]] <- t3_ptable(pts[[id]], bl = 792L)
  cfb_write(path, st)
  path
}
t3_vals <- round(21000 + 4e5 * t3_gauss(seq_len(600), 300, 15))
#Two detectors: A (200 ms, no delay, factor 1/210, uV) and B (500 ms, 0.5 min delay, factor 1/310, nRIU)
t3_A <- function(cn = 1L, rdc = NA, dsid = "LC.1.1.DET.1.CH#1", dk = 0L) t3_dii(dsid, "Detector A Ch1", cn = cn, rdc = rdc, dk = dk, rate = 200, cf = 1 / 210,
                                                                                atn = "[LC Chromatogram(Detector A-Ch1)]")
t3_B <- function(cn = 1L, rdc = NA, dsid = "LC.1.1.DET.2.CH#1") t3_dii(dsid, "Detector B Ch1", cn = cn, rdc = rdc, rate = 500, delay = 30000, cf = 1 / 310,
                                                                      unit = "nRIU", atn = "[LC Chromatogram(Detector B-Ch1)]")

#--- A03 -----------------------------------------------------------------------------------------

test_that("A channel whose number several detector data items share gets the item of its own detector, with a warning (A03)", {
  layouts <- list("A,B with RDC" = c(t3_A(rdc = 1L), t3_B(rdc = 1L)), "B,A with RDC" = c(t3_B(rdc = 1L), t3_A(rdc = 1L)),
                  "A,B without RDC" = c(t3_A(), t3_B()), "B,A without RDC" = c(t3_B(), t3_A()))
  for(lay in names(layouts)) {
    w <- t3_warns(read_shim_bin(t3_lcd(layouts[[lay]], list(`1` = t3_vals)), metadata = TRUE))
    x <- w$value
    expect_named(x$chromatogram, "Detector A Ch1")
    #converted with detector A's factor and time base (not given as stored, from 0)
    expect_equal(x$chromatogram[[1]][[2]], t3_vals / 210, info = lay)
    expect_equal(x$chromatogram[[1]][[1]], seq_len(600) * 200 / 60000, info = lay)
    expect_equal(x$metadata[["Intensity Units"]], "uV", info = lay)
    expect_length(w$warnings, 1)
    expect_match(w$warnings, "matched in detector order (Ch1 = Detector A Ch1)", fixed = TRUE)
    expect_false(any(grepl("No data item describes", w$warnings)))
  }
  #an empty second stream does not change this
  p <- t3_lcd(c(t3_B(rdc = 1L), t3_A(rdc = 1L)), list(`1` = t3_vals), extra = list("LSS Raw Data/Chromatogram Ch2" = raw(0)))
  x <- t3_quiet(suppressWarnings(read_shim_bin(p)))
  expect_named(x$chromatogram, "Detector A Ch1")
  expect_equal(x$chromatogram[[1]][[2]], t3_vals / 210)
  #no detector number equals the channel number: the first item in detector order (DET.2 before DET.3)
  p <- t3_lcd(c(t3_A(dsid = "LC.1.1.DET.3.CH#1"), t3_B(dsid = "LC.1.1.DET.2.CH#1")), list(`1` = t3_vals))
  w <- t3_warns(read_shim_bin(p))
  expect_named(w$value$chromatogram, "Detector B Ch1")
  expect_equal(w$value$chromatogram[[1]][[2]], t3_vals / 310)
  expect_match(w$warnings, "matched in detector order (Ch1 = Detector B Ch1)", fixed = TRUE)
  #a third item with its own channel number still describes the other stream
  C <- t3_dii("LC.1.1.DET.3.CH#1", "Detector C Ch1", cn = 2L, rate = 200, cf = 1 / 50, unit = "mV", atn = "[LC Chromatogram(Detector C-Ch1)]")
  w <- t3_warns(read_shim_bin(t3_lcd(c(t3_B(), t3_A(), C), list(`1` = t3_vals, `2` = t3_vals * 2))))
  expect_named(w$value$chromatogram, c("Detector A Ch1", "Detector C Ch1"))
  expect_equal(w$value$chromatogram[[2]][[2]], t3_vals * 2 / 50)
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "(Ch1 = Detector A Ch1)", fixed = TRUE)
  #a stream that no item's channel number names is still given as stored, with the usual warning
  w <- t3_warns(read_shim_bin(t3_lcd(c(t3_A(), t3_B()), list(`2` = t3_vals))))
  expect_named(w$value$chromatogram, "Ch2")
  expect_equal(w$value$chromatogram[[1]][[2]], t3_vals)
  expect_match(w$warnings, "No data item describes detector channel 'Chromatogram Ch2'", fixed = TRUE)
  #the usual layout (one item per detector) gives no warning
  w <- t3_warns(read_shim_bin(t3_lcd(t3_A(rdc = 1L), list(`1` = t3_vals))))
  expect_length(w$warnings, 0)
  expect_equal(w$value$chromatogram[[1]][[2]], t3_vals / 210)
})

#--- A04 -----------------------------------------------------------------------------------------

test_that("The peak table of a detector channel without a decoded trace keeps its own channel's name (A04, also GC)", {
  ch1 <- t3_dii("LC.1.1.DET.1.CH#1", "Detector A Channel 1", cn = 1L, rdc = 1L, cf = 1 / 210, atn = "[LC Chromatogram(Detector A-Ch1)]")
  ch2 <- t3_dii("LC.1.1.DET.1.CH#2", "Detector A Channel 2", cn = 2L, rdc = 2L, cf = 1 / 210, atn = "[LC Chromatogram(Detector A-Ch2)]")
  pts <- list("LC.1.1.DET.1.CH#1" = 60000, "LC.1.1.DET.1.CH#2" = c(120000, 180000))
  cases <- list(absent = list(), undecodable = list("LSS Raw Data/Chromatogram Ch2" = as.raw(rep(0xFF, 64))))
  for(cs in names(cases)) {
    x <- t3_quiet(suppressWarnings(read_shim_bin(t3_lcd(c(ch1, ch2), list(`1` = t3_vals), pts = pts, extra = cases[[cs]]))))
    expect_named(x$chromatogram, "Detector A Channel 1")
    expect_named(x$ptable, c("Peak Table(Detector A Channel 1)", "Peak Table(Detector A Channel 2)"))
    expect_equal(x$ptable[["Peak Table(Detector A Channel 1)"]]$RTime, 1, info = cs)
    expect_equal(x$ptable[["Peak Table(Detector A Channel 2)"]]$RTime, c(2, 3), info = cs)
  }
  #both traces present: unchanged
  x <- t3_quiet(read_shim_bin(t3_lcd(c(ch1, ch2), list(`1` = t3_vals, `2` = t3_vals * 2), pts = pts)))
  expect_named(x$chromatogram, c("Detector A Channel 1", "Detector A Channel 2"))
  expect_named(x$ptable, c("Peak Table(Detector A Channel 1)", "Peak Table(Detector A Channel 2)"))
  #GC table IDs cut short are still matched by detector number
  gi <- vapply(1:2, function(k) t3_dii(paste0("GC.1.1.DET.", k, ".DetCh"), paste0("FID", k), cn = k, rdc = k, rate = 40,
                                       atn = paste0("[Chromatogram (Ch", k, ")]")), "")
  expect_named(t3_quiet(read_shim_bin(t3_gcd(gi, ks = 1:2, pts = list("GC.1.1.DET.2.DataSourceID_" = 61000))))$ptable, "Peak Table(Ch2)")
  expect_named(t3_quiet(read_shim_bin(t3_gcd(gi[1], ks = 1L, pts = list("GC.1.1.DET.1.DataSourceID_" = 61000))))$ptable, "Peak Table(Ch1)")
  #GC: two detectors but only channel 1 recorded; detector 2's table keeps its channel
  x <- t3_quiet(suppressWarnings(read_shim_bin(t3_gcd(gi, ks = 1L, pts = list("GC.1.1.DET.2.DetCh" = c(120000, 180000), "GC.1.1.DET.1.DetCh" = 60000)))))
  expect_named(x$chromatogram, "Chromatogram")
  expect_named(x$ptable, c("Peak Table(Ch1)", "Peak Table(Ch2)"))
  expect_equal(x$ptable[["Peak Table(Ch2)"]]$RTime, c(2, 3))
  #a single channel still takes a table whose data source is not recognised
  expect_named(t3_quiet(read_shim_bin(t3_gcd(gi[1], ks = 1L, pts = list("GC.1.1.OTHER.7" = 61000))))$ptable, "Peak Table(Ch1)")
  #the matching rule itself
  it1 <- list(dsid = "LC.1.1.DET.1.CH#1"); it2 <- list(dsid = "LC.1.1.DET.1.CH#2")
  expect_identical(lcqc:::.sz_pt_owner("LC.1.1.DET.1.CH#2", list(it1), 1L, items = list(it1, it2)), NA_integer_)
  expect_identical(lcqc:::.sz_pt_owner("LC.1.1.DET.1.CH#", list(it1), 1L, items = list(it1, it2)), 1L)
  expect_identical(lcqc:::.sz_pt_owner("LC.1.1.DET.1.DataSourceID_", list(it1), 1L, items = list(it1, it2)), 1L)
})

#--- A05 -----------------------------------------------------------------------------------------

test_that("A detector data item without a data kind is used when its title is a chromatogram's (A05)", {
  nodk <- function(atn, unit = "mV") t3_dii("GC.1.1.DET.1.DetCh", "FID1", cn = 1L, dk = NA, rate = 40, delay = 150000, unit = unit, atn = atn)
  expect_false(grepl("<DK>", nodk("[Chromatogram (Ch1)]"), fixed = TRUE))
  w <- t3_warns(read_shim_bin(t3_gcd(nodk("[Chromatogram (Ch1)]")), metadata = TRUE))
  expect_length(w$warnings, 0)
  expect_equal(w$value$chromatogram[[1]][[1]][1], 2.5)
  expect_equal(w$value$metadata[["Start Time(min)"]], "2.5")
  expect_equal(w$value$metadata[["Intensity Units"]], "mV")
  #LC: the conversion factor is applied too
  w <- t3_warns(read_shim_bin(t3_lcd(t3_A(dk = NA), list(`1` = t3_vals))))
  expect_length(w$warnings, 0)
  expect_named(w$value$chromatogram, "Detector A Ch1")
  expect_equal(w$value$chromatogram[[1]][[2]], t3_vals / 210)
  #not used: no data kind and another title; a status trace (data kind 2) even with a channel-style title
  st2 <- t3_dii("GC.1.1.STATUS.1", "Column Temp", cn = 1L, dk = 2L, rate = 40, unit = "degC", atn = "[Status (Ch1)]")
  for(it in list(nodk("[Status]"), st2)) {
    w <- t3_warns(read_shim_bin(t3_gcd(it), metadata = TRUE))
    expect_equal(w$value$chromatogram[[1]][[1]][1], 0)
    expect_equal(w$value$metadata[["Intensity Units"]], "uV")
    expect_match(w$warnings, "No data item describes detector channel 'Chromatogram Ch1'", fixed = TRUE)
  }
})

#--- A02, A29/A36 ----------------------------------------------------------------------------------

test_that("The help does not overstate which PDA channels LabSolutions lists or how closely the GC-MS TIC matches (A02, A29, A36)", {
  f <- testthat::test_path("..", "..", "R", "read_shim_bin.R")
  skip_if_not(file.exists(f), "package sources not available")
  rox <- grep("^#'", readLines(f, warn = FALSE), value = TRUE)
  txt <- paste(sub("^#'\\s*", "", rox), collapse = " ")
  expect_false(any(grepl("older file", rox, fixed = TRUE)))
  expect_false(grepl("always 1 to N", txt, fixed = TRUE))
  expect_false(grepl("channels 1 to N are listed", txt, fixed = TRUE))
  expect_match(txt, "only Ch2", fixed = TRUE)
  expect_match(txt, "four of the five files", fixed = TRUE)
})

#--- C04: default PDA channels of LCsolution files -------------------------------------------------

#HPLC file with PDA data only: 'mct' the channel-table wavelengths (record 1 first) with bandwidths 'bw', the
#table under "LC Data Processing" (LCsolution) or "LSS Data Processing" (LabSolutions); 'sd' the channels with a
#per-channel processing result ("Slice Data-1<kk>" or "SD-PDA...<k>"); 'extra' more streams
t3c_lcd_pda <- function(mct, root = c("LC", "LSS"), bw = 4, sd = integer(0), extra = list(), nt = 120L, interval = 640L) {
  root <- match.arg(root)
  path <- tempfile(fileext = ".lcd")
  lam <- round(190 + (0:60) * 2.37, 2)
  rt <- (seq_len(nt) - 1) * interval / 60000
  cube <- round(outer(rep(1, nt), 1500 + 5 * seq_along(lam)) + 3e5 * outer(t3_gauss(rt, 0.4, 0.03), t3_gauss(lam, 260, 20)) +
                  2e5 * outer(t3_gauss(rt, 0.9, 0.04), t3_gauss(lam, 310, 15)))
  zero <- sweep(cube, 2, cube[1, ])
  n <- length(mct); bw <- rep_len(bw, n)
  tab <- raw(16 + 32 * n)
  tab[1:4] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 16 + (i - 1) * 32
    tab[o + 1:12] <- cfbw_le32(c(round(mct[i] * 100), 0L, 0L)); tab[o + 13:14] <- cfbw_le16(bw[i])
  }
  dp <- if(root == "LSS") "LSS Data Processing" else "LC Data Processing"
  st <- list("File Property" = t3_fp(1L),
             "PDA 3D Raw Data/3D Raw Data" = rc_stream(cube),
             "PDA 3D Raw Data/Wavelength Table" = cfbw_le32(c(length(lam), round(lam * 100))),
             "PDA 3D Raw Data/Max Plot" = rc_block(apply(zero, 1, max), hdr4 = interval))
  st[[paste0(dp, "/Multi Chromato Table")]] <- tab
  for(k in sd) st[[if(root == "LSS") paste0(dp, "/SD-PDA.1.1.PDA.1.", k) else paste0(dp, "/Slice Data-", 100 + k)]] <- raw(32)
  cfb_write(path, c(st, extra))
  path
}

test_that("LCsolution files offer every wavelength set up in the channel table, the first row included (C04)", {
  mct <- c(200, 220, 245, 260, 270, rep(254, 12))
  bw <- c(8, rep(4, 16))
  all_set <- c("200", "220", "245", "260", "270", "254", "Max Plot")
  #the same list whatever per-channel processing results the file holds
  for(sd in list(0:2, 0:1, integer(0))) {
    w <- t3_warns(read_shim_bin(t3c_lcd_pda(mct, "LC", bw = bw, sd = sd)))
    expect_named(w$value$chromatogram, all_set)
    expect_length(w$warnings, 0)
  }
  #each chromatogram is extracted with the bandwidth of its row (the first row's 8 nm here)
  p <- t3c_lcd_pda(mct, "LC", bw = bw, sd = 0:1)
  x <- t3_quiet(read_shim_bin(p))
  expect_identical(x$chromatogram[["200"]], t3_quiet(read_shim_bin(p, wavelengths = 200, bw = 8))$chromatogram[["200"]])
  expect_identical(x$chromatogram[["245"]], t3_quiet(read_shim_bin(p, wavelengths = 245, bw = 4))$chromatogram[["245"]])
  #a first row without a wavelength (0 nm) is not set up: skipped without a warning
  w <- t3_warns(read_shim_bin(t3c_lcd_pda(c(0, 220, 245, 260, 270, rep(254, 12)), "LC", sd = 0:1)))
  expect_named(w$value$chromatogram, c("220", "245", "260", "270", "254", "Max Plot"))
  expect_length(w$warnings, 0)
  #wavelengths given by the user are extracted as before
  expect_named(t3_quiet(read_shim_bin(p, wavelengths = c(280, 330)))$chromatogram, c("280", "330", "Max Plot"))
})

test_that("LCsolution rows with the same settings give one chromatogram; same wavelength, other bandwidth: both (C04)", {
  w <- t3_warns(read_shim_bin(t3c_lcd_pda(c(0, 250, 250, 300, 250, rep(254, 12)), "LC", bw = c(4, 4, 8, 4, 4, rep(4, 12)))))
  expect_named(w$value$chromatogram, c("250 (PDA-Ch1)", "250 (PDA-Ch2)", "300", "254", "Max Plot"))
  expect_length(w$warnings, 0)
  #no row with a wavelength: 254 nm, with a warning
  w <- t3_warns(read_shim_bin(t3c_lcd_pda(rep(0, 17), "LC")))
  expect_named(w$value$chromatogram, c("254", "Max Plot"))
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "No PDA channel with a wavelength is set up", fixed = TRUE)
})

test_that("LabSolutions files keep the LabSolutions channel listing, also when an LC channel table is present (C04)", {
  mct <- c(200, 220, 245, 260, 270, rep(254, 12))
  expect_named(t3_quiet(read_shim_bin(t3c_lcd_pda(mct, "LSS", sd = 0:1)))$chromatogram, c("220", "Max Plot"))
  expect_named(t3_quiet(read_shim_bin(t3c_lcd_pda(mct, "LSS", sd = 0:2)))$chromatogram, c("220", "245", "Max Plot"))
  #no processing results and no peak tables: every channel 1-16 as configured (record 1 = channel 0 not listed)
  expect_named(t3_quiet(read_shim_bin(t3c_lcd_pda(mct, "LSS")))$chromatogram, c("220", "245", "260", "270", "254", "Max Plot"))
  #a file with both tables is read with the LabSolutions one
  lc_tab <- c(cfbw_le32(c(2L, 0L, 0L, 0L)), cfbw_le32(c(30000L, 0L, 0L)), cfbw_le16(4L), raw(18), cfbw_le32(c(31000L, 0L, 0L)), cfbw_le16(4L), raw(18))
  x <- t3_quiet(read_shim_bin(t3c_lcd_pda(mct, "LSS", sd = 0:1, extra = list("LC Data Processing/Multi Chromato Table" = lc_tab))))
  expect_named(x$chromatogram, c("220", "Max Plot"))
})

test_that("The help says how the PDA channels of LCsolution files are chosen (C04)", {
  f <- testthat::test_path("..", "..", "R", "read_shim_bin.R")
  skip_if_not(file.exists(f), "package sources not available")
  rox <- grep("^#'", readLines(f, warn = FALSE), value = TRUE)
  txt <- paste(sub("^#'\\s*", "", rox), collapse = " ")
  expect_match(txt, "LCsolution files, which keep the channel table under \"LC Data Processing\", give a chromatogram for every wavelength set up in that table", fixed = TRUE)
  expect_match(txt, "or every wavelength set up in an LCsolution file", fixed = TRUE)
})
#Regression tests for the Shimadzu binary reader (R/read_shim_bin.R), fix round 4: the peak table of a GC detector
#whose trace is missing when the table ID is cut short (A01, A02), detector data items without a data kind next to
#data-kind-0 items (A03), and the naming of LCsolution PDA channels of the same wavelength (help text).
#All files are synthetic and written at test time (helper-cfb.R primitives); every value is made up here.

t4_quiet <- function(expr) suppressMessages({ out <- NULL; invisible(utils::capture.output(out <- expr)); out })
t4_warns <- function(expr) {
  w <- character(0)
  val <- withCallingHandlers(t4_quiet(expr), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  list(value = val, warnings = w)
}
t4_hexdbl <- function(x) paste(sprintf("%02X", as.integer(writeBin(as.numeric(x), raw(), size = 8, endian = "little"))), collapse = "")
t4_gauss <- function(x, mu, sd) exp(-0.5 * ((x - mu) / sd)^2)

#One data item (<DII>) of a "2D Data Item" stream; 'dk' or 'rdc' NA leave that element out
t4_dii <- function(dsid, name, cn = 1L, rdc = NA, dk = 0L, rate = 200, delay = 0, cf = 1, unit = "uV", atn = "") {
  paste0('<DII Rev="0" RevSrc="0"><DT>18</DT>', if(!is.na(dk)) paste0('<DK>', dk, '</DK>'), '<LN>1</LN><CN>', cn, '</CN><CCID>1</CCID>',
         '<DDI><Axis ID="0" DUS="1"><US ID="1"><VF>', t4_hexdbl(1), '</VF><Unit>', unit, '</Unit><UT>0</UT></US></Axis></DDI>',
         '<CF>', t4_hexdbl(cf), '</CF><GF>', t4_hexdbl(1), '</GF><Rate>', rate, '</Rate><AT>', t4_hexdbl(0), '</AT><DLT>',
         t4_hexdbl(delay), '</DLT><DSID>', dsid, '</DSID><DN>', name, '</DN>', if(!is.na(rdc)) paste0('<RDC>', rdc, '</RDC>'),
         '<ATN>', atn, '</ATN><SPR/></DII>')
}
t4_ddi_stream <- function(diis) charToRaw(paste0('<GUD Type="2DDataItem" Rev="0" RevSrc="0">', paste(diis, collapse = ""), '<SPR/></GUD>'))
#Minimal XML File Property (equipment 1 = LC, 2 = GC)
t4_fp <- function(equipment) c(as.raw(c(31, 0, 0, 4)), charToRaw(paste0('<?xml version="1.0"?>\n<FileProperty><dwCodePage>1252</dwCodePage></FileProperty>\n',
                                                                      '<?xml version="1.0"?>\n<DataFileProperty><equipment>', equipment,
                                                                      '</equipment></DataFileProperty>\n')))
#"VER1" peak table (retention times in ms)
t4_ptable <- function(rt, bl = 1056L) {
  n <- length(rt)
  r <- raw(20 + n * bl)
  r[1:4] <- charToRaw("VER1"); r[5:8] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 20 + (i - 1) * bl
    r[o + 1:8] <- cfbw_le32(c(i, rt[i])); r[o + 9:16] <- cfbw_f64(1e5 * i); r[o + 25:32] <- cfbw_f64(1e4 * i)
    r[o + 57:64] <- cfbw_le32(c(rt[i] - 3000, rt[i] + 3000)); r[o + 65:72] <- cfbw_f64(10)
  }
  r
}
#LC file with 2D detector channels: 'items' the data items (a pump status item is added), 'chans' the traces
#by raw-data channel number (200 ms)
t4_lcd <- function(items, chans) {
  path <- tempfile(fileext = ".lcd")
  st <- list("File Property" = t4_fp(1L),
             "LSS Raw Data/2D Data Item" = t4_ddi_stream(c(t4_dii("LC.1.1.PUMP.1.ST#1", "Pump A Pressure", dk = 2L, rate = 1000, unit = "bar"), items)))
  for(k in names(chans)) st[[paste0("LSS Raw Data/Chromatogram Ch", k)]] <- rc_block(chans[[k]], hdr4 = 200L)
  cfb_write(path, st)
  path
}
#GC file with FID channels 'ks' (40 ms, 900 points), the raw data items, peak tables (stream ID -> retention
#times in ms, in stream order) and, optionally, the processing data items ("LSS Data Processing/2D Data Item")
t4_gcd <- function(items, ks = 1L, pts = list(), dp = NULL) {
  path <- tempfile(fileext = ".gcd")
  st <- list("File Property" = t4_fp(2L), "LSS Raw Data/2D Data Item" = t4_ddi_stream(items))
  for(k in ks) st[[paste0("LSS Raw Data/Chromatogram Ch", k)]] <- c(cfbw_le32(c(17234L, 40L, 900L, 24L + 8L * 900L, 0L, 0L)),
                                                                    cfbw_f64(1000 * k + 5e4 * t4_gauss(1:900, 300, 6)))
  for(id in names(pts)) st[[paste0("LSS Data Processing/PT-", id)]] <- t4_ptable(pts[[id]], bl = 792L)
  if(!is.null(dp)) st[["LSS Data Processing/2D Data Item"]] <- t4_ddi_stream(dp)
  cfb_write(path, st)
  path
}
t4_vals <- round(21000 + 4e5 * t4_gauss(seq_len(600), 300, 15))
#Detector A (200 ms, no delay, factor 1/210, uV)
t4_A <- function(dsid = "LC.1.1.DET.1.CH#1", dk = 0L) t4_dii(dsid, "Detector A Ch1", cn = 1L, dk = dk, rate = 200, cf = 1 / 210,
                                                             atn = "[LC Chromatogram(Detector A-Ch1)]")
#Names and retention times of the peak tables of a file
t4_pts <- function(path) {
  x <- t4_quiet(suppressWarnings(read_shim_bin(path)))
  lapply(x$ptable, function(t) t$RTime)
}

#--- A01, A02 --------------------------------------------------------------------------------------

test_that("A GC detector's table with a cut-short ID keeps its own channel when its trace is missing (A01, A02)", {
  #raw data items "GC.1.1.DET.<k>.DetCh" and processing items "GC.1.1.DET.<k>.DataSourceID_Det", which the cut-short
  #table IDs "GC.1.1.DET.<k>.DataSourceID_" refer to
  gi <- vapply(1:3, function(k) t4_dii(paste0("GC.1.1.DET.", k, ".DetCh"), paste0("FID", k), cn = k, rdc = k, rate = 40,
                                       atn = paste0("[Chromatogram (Ch", k, ")]")), "")
  gp <- vapply(1:3, function(k) t4_dii(paste0("GC.1.1.DET.", k, ".DataSourceID_Det"), paste0("FID", k), cn = k, rate = 40,
                                       atn = paste0("[Chromatogram (Ch", k, ")]")), "")
  cut <- list("GC.1.1.DET.1.DataSourceID_" = 60000, "GC.1.1.DET.2.DataSourceID_" = c(120000, 180000))
  want <- list("Peak Table(Ch1)" = 1, "Peak Table(Ch2)" = c(2, 3))
  #only channel 1 recorded: detector 2's table is named and listed as channel 2's, whatever the stream order
  expect_equal(t4_pts(t4_gcd(gi[1:2], 1L, cut, gp[1:2])), want)
  expect_equal(t4_pts(t4_gcd(gi[1:2], 1L, rev(cut), gp[1:2])), want)
  expect_equal(t4_pts(t4_gcd(gi[1:2], 1L, cut[2], gp[1:2])), want[2])
  #only channel 2 recorded: detector 1's table keeps channel 1
  p <- t4_gcd(gi[1:2], 2L, cut, gp[1:2])
  expect_named(t4_quiet(suppressWarnings(read_shim_bin(p)))$chromatogram, "Chromatogram")
  expect_equal(t4_pts(p), want)
  #three detectors, channels 1 and 2 recorded: detector 3's table is channel 3's
  p <- t4_gcd(gi, 1:2, c(cut, list("GC.1.1.DET.3.DataSourceID_" = 240000)), gp)
  expect_equal(t4_pts(p), c(want, list("Peak Table(Ch3)" = 4)))
  #unchanged: both traces present, the single-detector layout, and a table whose source is not recognised
  expect_equal(t4_pts(t4_gcd(gi[1:2], 1:2, cut, gp[1:2])), want)
  expect_equal(t4_pts(t4_gcd(gi[1], 1L, cut[1], gp[1])), want[1])
  expect_named(t4_pts(t4_gcd(gi[1], 1L, list("GC.1.1.OTHER.7" = 61000), gp[1])), "Peak Table(Ch1)")
  #full (not cut-short) IDs, as before
  full <- list("GC.1.1.DET.2.DetCh" = c(120000, 180000), "GC.1.1.DET.1.DetCh" = 60000)
  expect_equal(t4_pts(t4_gcd(gi[1:2], 1L, full)), want)
  #processing items that name a recorded channel do not give a table they could not be matched to that channel's
  #name (it keeps its ID, as before)
  dup <- vapply(1:2, function(i) t4_dii(paste0("GC.1.1.DET.5.DataSourceID_Det", i), "FID5", cn = 1L, rate = 40,
                                        atn = "[Chromatogram (Ch1)]"), "")
  p <- t4_gcd(gi[1:2], 1:2, list("GC.1.1.DET.1.DataSourceID_" = 60000, "GC.1.1.DET.5.DataSourceID_" = 120000), c(gp[1:2], dup))
  expect_named(t4_pts(p), c("Peak Table(Ch1)", "Peak Table(GC.1.1.DET.5.DataSourceID_)"))
})

#--- A03 -------------------------------------------------------------------------------------------

test_that("A data item without a data kind does not compete with a data-kind-0 item of the same channel (A03)", {
  aux <- function(dsid) t4_dii(dsid, "Aux Ch1", cn = 1L, dk = NA, rate = 200, cf = 1 / 999, atn = "[LC Chromatogram(Aux-Ch1)]")
  expect_false(grepl("<DK>", aux("LC.1.1.DET.9.CH#1"), fixed = TRUE))
  layouts <- list("A first" = c(t4_A(), aux("LC.1.1.DET.9.CH#1")), "A last" = c(aux("LC.1.1.DET.9.CH#1"), t4_A()),
                  "same detector number" = c(aux("LC.1.1.DET.1.CH#1"), t4_A()),
                  "A on detector 2" = c(t4_A(dsid = "LC.1.1.DET.2.CH#1"), aux("LC.1.1.DET.1.CH#1")))
  for(lay in names(layouts)) {
    w <- t4_warns(read_shim_bin(t4_lcd(layouts[[lay]], list(`1` = t4_vals)), metadata = TRUE))
    expect_named(w$value$chromatogram, "Detector A Ch1")
    expect_equal(w$value$chromatogram[[1]][[2]], t4_vals / 210, info = lay)
    expect_equal(w$value$metadata[["Intensity Units"]], "uV", info = lay)
    expect_length(w$warnings, 0)
  }
  #still used when no item has data kind 0 (A05 of round 3), also next to a PDA 3D item
  for(items in list(t4_A(dk = NA), c(t4_A(dk = NA), t4_dii("LC.1.1.PDA.1.3D", "PDA", cn = 1L, dk = 0L)))) {
    w <- t4_warns(read_shim_bin(t4_lcd(items, list(`1` = t4_vals))))
    expect_named(w$value$chromatogram, "Detector A Ch1")
    expect_equal(w$value$chromatogram[[1]][[2]], t4_vals / 210)
    expect_length(w$warnings, 0)
  }
  #two data-kind-0 items sharing the channel number still give the detector-order warning (A03 of round 3)
  B <- t4_dii("LC.1.1.DET.2.CH#1", "Detector B Ch1", cn = 1L, rate = 500, delay = 30000, cf = 1 / 310, unit = "nRIU",
              atn = "[LC Chromatogram(Detector B-Ch1)]")
  w <- t4_warns(read_shim_bin(t4_lcd(c(t4_A(), B), list(`1` = t4_vals))))
  expect_equal(w$value$chromatogram[[1]][[2]], t4_vals / 210)
  expect_length(w$warnings, 1)
  expect_match(w$warnings, "matched in detector order (Ch1 = Detector A Ch1)", fixed = TRUE)
})

#--- LCsolution PDA channel names (help text) ------------------------------------------------------

#HPLC file with PDA data only and an LCsolution channel table ("LC Data Processing/Multi Chromato Table"):
#'mct' the wavelengths (first row first), 'bw' the bandwidths
t4_lcd_pda <- function(mct, bw = 4, nt = 120L, interval = 640L) {
  path <- tempfile(fileext = ".lcd")
  lam <- round(190 + (0:60) * 2.37, 2)
  rt <- (seq_len(nt) - 1) * interval / 60000
  cube <- round(outer(rep(1, nt), 1500 + 5 * seq_along(lam)) + 3e5 * outer(t4_gauss(rt, 0.4, 0.03), t4_gauss(lam, 260, 20)))
  zero <- sweep(cube, 2, cube[1, ])
  n <- length(mct); bw <- rep_len(bw, n)
  tab <- raw(16 + 32 * n)
  tab[1:4] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 16 + (i - 1) * 32
    tab[o + 1:12] <- cfbw_le32(c(round(mct[i] * 100), 0L, 0L)); tab[o + 13:14] <- cfbw_le16(bw[i])
  }
  st <- list("File Property" = t4_fp(1L),
             "PDA 3D Raw Data/3D Raw Data" = rc_stream(cube),
             "PDA 3D Raw Data/Wavelength Table" = cfbw_le32(c(length(lam), round(lam * 100))),
             "PDA 3D Raw Data/Max Plot" = rc_block(apply(zero, 1, max), hdr4 = interval),
             "LC Data Processing/Multi Chromato Table" = tab)
  cfb_write(path, st)
  path
}

test_that("LCsolution rows of the same wavelength are named from channel 0, as the help says", {
  w <- t4_warns(read_shim_bin(t4_lcd_pda(c(250, 250, 300, rep(254, 14)), bw = c(4, 8, 4, rep(4, 14)))))
  expect_named(w$value$chromatogram, c("250 (PDA-Ch0)", "250 (PDA-Ch1)", "300", "254", "Max Plot"))
  expect_length(w$warnings, 0)
  f <- testthat::test_path("..", "..", "R", "read_shim_bin.R")
  skip_if_not(file.exists(f), "package sources not available")
  rox <- grep("^#'", readLines(f, warn = FALSE), value = TRUE)
  txt <- paste(sub("^#'\\s*", "", rox), collapse = " ")
  expect_match(txt, "the first row is channel 0, so two rows of the same wavelength with different settings are named e.g. \"250 (PDA-Ch0)\" and \"250 (PDA-Ch1)\"", fixed = TRUE)
})

#--- Damage inside data streams (review of 1.0.2: M14, R1-R4, R6, R7) ----------------------------------------------

test_that("Damage inside a data stream, or an empty or zero-filled file, stops with the damaged-file error (M14, R1-R4)", {
  ext <- function(f) system.file("extdata", f, package = "lcqc")
  #a copy of 'src' with its streams changed by edit()
  edited <- function(src, edit) {
    cfb <- lcqc:::.cfb_open(src)
    st <- stats::setNames(lapply(cfb$streams$path, cfb$read), cfb$streams$path)
    out <- tempfile(fileext = paste0(".", tools::file_ext(src)))
    cfb_write(out, edit(st))
    out
  }
  damaged <- function(f) expect_error(suppressWarnings(utils::capture.output(read_shim_bin(f))), class = "lcqc_damaged_file")
  gch <- "LSS Raw Data/Chromatogram Ch1"; p3 <- "PDA 3D Raw Data/3D Raw Data"
  utils::capture.output(ok <- read_shim_bin(edited(ext("synthetic_fid.gcd"), identity)))
  expect_equal(nrow(ok$chromatogram[[1]]), 1800)
  #a GC stream shorter than the count in its header, and a value that is not a number
  damaged(edited(ext("synthetic_fid.gcd"), function(s) { s[[gch]] <- utils::head(s[[gch]], -800); s }))
  damaged(edited(ext("synthetic_fid.gcd"), function(s) { s[[gch]][24 + 8 * 500 + 1:8] <- as.raw(0xFF); s }))
  #a PDA spectrum whose block header is damaged (the spectra after it would be lost), and a wavelength count
  #that the table cannot hold (it asked for gigabytes)
  damaged(edited(ext("synthetic_pda.lcd"), function(s) {
    o <- sum(as.numeric(s[[p3]][13:16]) * 256^(0:3)); s[[p3]][o + 2] <- as.raw(0); s }))
  damaged(edited(ext("synthetic_pda.lcd"), function(s) { s[["PDA 3D Raw Data/Wavelength Table"]][1:4] <- as.raw(c(0, 0, 0, 0x10)); s }))
  #a .qgd file whose retention times are missing or shorter than the TIC
  damaged(edited(ext("synthetic_ms.qgd"), function(s) { s[["GCMS Raw Data/Retention Time"]] <- NULL; s }))
  damaged(edited(ext("synthetic_ms.qgd"), function(s) { s[["GCMS Raw Data/Retention Time"]] <- utils::head(s[["GCMS Raw Data/Retention Time"]], 400); s }))
  #empty and zero-filled files named like Shimadzu files
  z <- tempfile(fileext = ".lcd"); file.create(z); damaged(z)
  z <- tempfile(fileext = ".gcd"); writeBin(raw(4096), z); damaged(z)
})

test_that("A missing trange limit leaves that side open, and a 2D detector + PDA file describes the PDA time axis too (R6, R7)", {
  gcd <- system.file("extdata", "synthetic_fid.gcd", package = "lcqc")
  utils::capture.output(r <- read_shim_bin(gcd, trange = c(NA, 1.5)), w <- read_shim_bin(gcd))
  ch <- r$chromatogram[[1]]
  expect_false(anyNA(ch))
  expect_equal(ch, w$chromatogram[[1]][w$chromatogram[[1]][[1]] <= 1.5, ], ignore_attr = TRUE)
  f <- tempfile(fileext = ".lcd")
  m <- make_sz_lcd(f)
  utils::capture.output(md <- suppressWarnings(read_shim_bin(f))$metadata)
  expect_equal(md[["Interval(msec) (PDA)"]], as.character(m$interval))
  expect_equal(md[["# of Points (PDA)"]], as.character(length(m$rt)))
  expect_equal(md[["Intensity Units (PDA)"]], "uAU")
})
