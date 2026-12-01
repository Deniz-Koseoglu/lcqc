#Test helper: synthetic Shimadzu LabSolutions (.gcd, .lcd), LCsolution (.lcd) and GCMSsolution (.qgd) files.
#The streams follow the layouts the readers decode (stream names, XML data items, VER1 peak tables, RC-encoded
#PDA cubes, scan headers, fixed-layout File Property blocks), but all values are made up here. Each builder
#writes the file with cfb_write() (helper-cfb.R) and returns the values the readers should give, computed
#independently of the package code.

#--- Encodings used inside Shimadzu streams -----------------------------------------------
sz_hex <- function(r) paste(sprintf("%02X", as.integer(r)), collapse = "")
#UTF-8 text to bytes in encoding 'enc'
sz_bytes <- function(s, enc = "latin1") {
  if(identical(enc, "UTF-8")) return(charToRaw(enc2utf8(s)))
  r <- iconv(s, "UTF-8", enc, toRaw = TRUE)[[1]]
  if(is.null(r)) stop("cannot encode '", s, "' in ", enc)
  r
}
sz_stox <- function(s, enc = "latin1") paste0("@StoX@", if(is.null(s) || is.na(s) || !nzchar(s)) "" else sz_hex(sz_bytes(s, enc)))
#"@FtoX@" + big-endian float32 hex (as LabSolutions writes most floats)
sz_ftox <- function(x) paste0("@FtoX@", sz_hex(writeBin(as.numeric(x), raw(), size = 4, endian = "big")))
#Little-endian double as 16 hex digits (data items), optionally dash-separated (escaped 3D data items)
sz_hexdbl <- function(x, dash = FALSE) {
  paste(sprintf("%02X", as.integer(writeBin(as.numeric(x), raw(), size = 8, endian = "little"))), collapse = if(dash) "-" else "")
}
#POSIXct -> Windows FILETIME as two unsigned 32-bit halves
sz_filetime <- function(t) {
  ft <- (as.numeric(t) + 11644473600) * 1e7
  high <- floor(ft / 2^32)
  c(low = ft - high * 2^32, high = high)
}
sz_el <- function(tag, value) paste0("<", tag, ">", value, "</", tag, ">")
sz_u <- function(x) format(x, scientific = FALSE, trim = TRUE)

#--- Streams ---------------------------------------------------------------------------------

#XML "File Property" of a LabSolutions file. Text values are @StoX@-encoded in 'enc' (the code page 'cp');
#'mod_enc' is the encoding of "Modified by" (the code page of the last save).
sz_file_property <- function(cp = 1252L, enc = "latin1", equipment = 2L, fmt_version = "5.01", version = "5.110",
                             gen = as.POSIXct("2003-06-07 08:09:10", tz = "UTC"), gen_off = "+03'00'", gen_by = "Analyst",
                             mod = gen + 5400, mod_off = gen_off, mod_by = "Analyst", mod_enc = enc, acq = gen + 18,
                             sample = list(), files = list()) {
  g <- sz_filetime(gen); m <- sz_filetime(mod); a <- sz_filetime(acq)
  s <- function(x, e = enc) sz_stox(x, e)
  fp <- paste0('<FileProperty><dwFileType>67108975</dwFileType>', sz_el("szVersion", s(fmt_version)),
               sz_el("szGeneratedBy", s(gen_by)), sz_el("dwLowGeneratedDateTime", sz_u(g[["low"]])),
               sz_el("dwHighGeneratedDateTime", sz_u(g[["high"]])), sz_el("szLocGMTDiffGenDateTime", s(gen_off)),
               sz_el("szModifiedBy", s(mod_by, mod_enc)), sz_el("dwLowModifiedDateTime", sz_u(m[["low"]])),
               sz_el("dwHighModifiedDateTime", sz_u(m[["high"]])), sz_el("szLocGMTDiffModDateTime", s(mod_off)),
               '<nModifiedCount>1</nModifiedCount>', sz_el("dwCodePage", cp), '</FileProperty>')
  dfp <- paste0('<DataFileProperty>', sz_el("equipment", equipment), '<pda_data>0</pda_data>', sz_el("szVersion", s(version)),
                '<data_2d>1</data_2d></DataFileProperty>')
  sv <- function(k, f = s) if(is.null(sample[[k]])) "" else sz_el(k, f(sample[[k]]))
  si <- paste0('<SampleInfo>', sv("vial_num"), '<level>0</level>', sv("smpl_type"), sv("smpl_name"), sv("smpl_id"),
               sv("operator_name"), '<is_amount1>@FtoX@1</is_amount1>',
               sv("smpl_amount", identity), sv("dil_factor", identity), sv("inj_vol", identity),
               sz_el("dwLowDateTime", sz_u(a[["low"]])), sz_el("dwHighDateTime", sz_u(a[["high"]])), '</SampleInfo>')
  fv <- function(k) if(is.null(files[[k]])) "" else sz_el(k, s(files[[k]]))
  sif <- paste0('<SampleInfoFile>', fv("datafile"), fv("methodfile"), fv("batchfile"), '</SampleInfoFile>')
  xml <- paste0('<?xml version="1.0"?>\n', fp, '\n<?xml version="1.0"?>\n', dfp, '\n<?xml version="1.0"?>\n', si,
                '\n<?xml version="1.0"?>\n', sif, '\n')
  #(real streams start with 4 bytes before the XML)
  c(as.raw(c(31, 0, 0, 4)), charToRaw(xml))
}

#One data item (<DII>) of a "2D Data Item" stream. 'units': data.frame(unit, vf, ut) of axis 0 (the
#detector units and their factors to the base unit); 'dus' the displayed unit (1-based row of 'units').
sz_dii <- function(dsid, name, dk = 0L, cn = 1L, rate = 40, delay = 0, end = 0, cf = 1,
                   units = data.frame(unit = c("uV", "mV", "V"), vf = c(1, 1000, 1e6), ut = 0L), dus = 1L, atn = "") {
  us <- paste0(vapply(seq_len(nrow(units)), function(i)
    paste0('<US ID="', i, '">', sz_el("VF", sz_hexdbl(units$vf[i])), sz_el("Unit", units$unit[i]), sz_el("UT", units$ut[i]), '</US>'),
    character(1)), collapse = "")
  paste0('<DII Rev="0" RevSrc="0"><DT>18</DT>', sz_el("DK", dk), '<LN>1</LN>', sz_el("CN", cn), '<CCID>1</CCID>',
         '<DDI><Axis ID="0" DUS="', dus, '"><Rng><Min>', sz_hexdbl(-1e6), '</Min><Max>', sz_hexdbl(1e6), '</Max><Step>',
         sz_hexdbl(1), '</Step></Rng>', us, '</Axis><Axis ID="1" DUS="0"><Rng><Min>', sz_hexdbl(0), '</Min><Max>',
         sz_hexdbl(0), '</Max><Step>', sz_hexdbl(0), '</Step></Rng></Axis></DDI>',
         sz_el("CF", sz_hexdbl(cf)), sz_el("GF", sz_hexdbl(1)), sz_el("Rate", rate), sz_el("AT", sz_hexdbl(end)),
         sz_el("DLT", sz_hexdbl(delay)), sz_el("DSID", dsid), '<DSCN></DSCN>', sz_el("UDDSN", name), sz_el("DN", name),
         sz_el("ATN", atn), '<SPR/></DII>')
}
#A "2D Data Item" stream from data items (text in encoding 'enc')
sz_ddi_stream <- function(diis, enc = "latin1") {
  sz_bytes(paste0('<GUD Type="2DDataItem" Rev="0" RevSrc="0">', paste0(diis, collapse = ""), '<SPR/></GUD>'), enc)
}
#"PDA 3D Raw Data/3D Data Item": the PDA data item either as plain XML or only HTML-escaped with dash-separated
#hex (as in older files)
sz_3ddi_stream <- function(nt, nl, rate, delay, end, zdt = 0, form = c("plain", "escaped")) {
  form <- match.arg(form)
  d <- sz_dii("PDA.1.1.PDA.1.3D", "PDA", dk = 0L, cn = 100L, rate = rate, delay = delay, end = end,
              units = data.frame(unit = c("uAU", "mAU", "AU"), vf = c(1, 1000, 1e6), ut = 1L), dus = 2L)
  inner <- paste0('<GUD Type="2DDataItem" Rev="0" RevSrc="0">', d, '<SPR/></GUD>')
  if(form == "escaped") {
    inner <- gsub("([0-9A-F]{2})(?=[0-9A-F]{2})", "\\1-", inner, perl = TRUE)  #dash-separated hex
    inner <- gsub('"', "&quot;", gsub(">", "&gt;", gsub("<", "&lt;", inner, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    inner <- paste0("<DataItem>", inner, "</DataItem>")
  }
  charToRaw(paste0('<GUD Type="3DD" Rev="1" RevSrc="1"><SM>0</SM>', sz_el("CN", nt), sz_el("ZDT", sz_hexdbl(zdt)),
                   '<BK></BK>', sz_el("ECN", nl), inner, '</GUD>'))
}

#"VER1" peak table. Times in ms; 'bl' bytes per record (792 in LabSolutions GC files, 1056 in LC files).
sz_ptable <- function(rt = numeric(0), it = rt, ft = rt, area = numeric(0), height = numeric(0), ah = area / height, bl = 792L) {
  n <- length(rt)
  r <- raw(20 + n * bl)
  r[1:4] <- charToRaw("VER1"); r[5:8] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 20 + (i - 1) * bl
    r[o + 1:8] <- cfbw_le32(c(i, rt[i]))
    r[o + 9:16] <- cfbw_f64(area[i]); r[o + 25:32] <- cfbw_f64(height[i])
    r[o + 57:64] <- cfbw_le32(c(it[i], ft[i])); r[o + 65:72] <- cfbw_f64(ah[i])
  }
  r
}
#Expected lcqc peak table for sz_ptable() arguments
sz_ptable_df <- function(rt, it, ft, area, height, ah = area / height) {
  data.frame(Peak = seq_along(rt), RTime = round(rt / 60000, 4), ITime = round(it / 60000, 4), FTime = round(ft / 60000, 4),
             Area = area, Height = height, AH = round(ah, 4), Name = NA_character_,
             Area_Percent = area / sum(area) * 100, stringsAsFactors = FALSE)
}

#PDA "Multi Chromato Table": 16-byte header, then 32-byte records: wavelength x 100 (int32), derivative
#coefficient x 100 (int32), derivative order (int32), bandwidth (uint16 at byte 12), then two flag bytes
#(byte 14: processing flags, bit 0 = i-DReC; byte 15 another flag byte)
sz_mct <- function(wl, bw = 4, dorder = 0L, dcoef = 0, flag = 0L, flag2 = 0L) {
  n <- length(wl)
  bw <- rep_len(bw, n); dorder <- rep_len(dorder, n); dcoef <- rep_len(dcoef, n); flag <- rep_len(flag, n); flag2 <- rep_len(flag2, n)
  r <- raw(16 + 32 * n)
  r[1:4] <- cfbw_le32(n)
  for(i in seq_len(n)) {
    o <- 16 + (i - 1) * 32
    r[o + 1:12] <- cfbw_le32(c(round(wl[i] * 100), round(dcoef[i] * 100), dorder[i]))
    r[o + 13:14] <- cfbw_le16(bw[i]); r[o + 15] <- as.raw(flag[i]); r[o + 16] <- as.raw(flag2[i])
  }
  r
}

#Byte offsets of the fixed-layout File Property blocks, written out here (not taken from the reader) so that a
#wrong offset in the reader cannot slip into the test files. They were checked against GCMSsolution ASCII
#exports of real .qgd runs and against LCsolution 1.23 files. The common part: format version 4, generated
#by/at 20/52, modified by/at 60/92, code page (int32) 116.
sz_qgd_layout <- list(ver = 148, vial16 = 164, type = 172, name = 204, id = 268, oper = 300, amount = 460, dil = 464,
                      inj = 468, acq = 508, data = 580, tune = 1092, batch = 1604, method = 2116)
sz_lcsol_layout <- list(ver = 150, vial = 196, type = 210, name = 242, id = 306, oper = 338, amount = 500, dil = 504,
                        inj = 508, acq = 548, data = 652, method = 908, batch = 1676)

#Fixed-layout (binary) "File Property" block of GCMSsolution (.qgd) and LCsolution (.lcd) files.
#'lay' is one of the offset lists above; strings are NUL-terminated in 'enc'.
sz_fixed_fp <- function(lay, size = 3236L, cp = 1252L, enc = "latin1", fmt_version = "4.00", version = "4.53",
                        gen = as.POSIXct("2002-03-04 15:06:07", tz = "UTC"), gen_by = "Admin", mod = gen + 7200, mod_by = "Admin",
                        acq = gen + 250, vial = 2L, type = "Unknown", name = "Sample", id = "", oper = "Admin",
                        amount = 1, dil = 1, inj = 1, data = "", method = "", batch = "", tune = "") {
  r <- raw(size)
  put <- function(o, s, w = 256) {
    if(is.null(o) || is.na(s) || !nzchar(s)) return(invisible())
    b <- sz_bytes(s, enc); stopifnot(length(b) < w)
    r[o + seq_along(b)] <<- b
  }
  ft <- function(o, t) { v <- sz_filetime(t); r[o + 1:8] <<- c(cfbw_u32(v[["low"]]), cfbw_u32(v[["high"]])) }
  r[1:4] <- cfbw_le32(11L)
  put(4, fmt_version, 16); put(20, gen_by, 32); ft(52, gen); put(60, mod_by, 32); ft(92, mod)
  r[117:120] <- cfbw_le32(cp)
  put(lay$ver, version, 16)
  if(!is.null(lay$vial16)) r[lay$vial16 + 1:2] <- cfbw_le16(vial) else put(lay$vial, as.character(vial), 14)
  put(lay$type, type, 32); put(lay$name, name, 64); put(lay$id, id, 32); put(lay$oper, oper, 32)
  r[lay$amount + 1:4] <- writeBin(amount, raw(), size = 4, endian = "little")
  r[lay$dil + 1:4] <- writeBin(dil, raw(), size = 4, endian = "little")
  r[lay$inj + 1:4] <- writeBin(inj, raw(), size = 4, endian = "little")
  ft(lay$acq, acq)
  put(lay$data, data); put(lay$method, method); put(lay$batch, batch); put(lay$tune, tune)
  r
}

#--- Independent reference for PDA band extraction ---------------------------------------
#LabSolutions' rule: the mean of the linearly interpolated spectrum over [w - bw, w + bw], clipped to the
#recorded range (bw <= 0: the interpolated value at w). Computed numerically on a fine grid, so it does not
#share code with the reader. Returns the weights applied to the diodes.
ref_band_weights <- function(lam, w, bw, n = 40001) {
  vapply(seq_along(lam), function(j) {
    e <- numeric(length(lam)); e[j] <- 1
    lo <- max(w - bw, min(lam)); hi <- min(w + bw, max(lam))
    if(bw <= 0 || hi <= lo) return(stats::approx(lam, e, xout = min(max(w, min(lam)), max(lam)))$y)
    x <- seq(lo, hi, length.out = n); v <- stats::approx(lam, e, xout = x)$y
    sum((v[-1] + v[-n]) / 2 * diff(x)) / (hi - lo)
  }, numeric(1))
}

#--- Synthetic files ---------------------------------------------------------------------------

gauss <- function(x, mu, sd) exp(-0.5 * ((x - mu) / sd)^2)

#GC (.gcd) file: one or two FID channels (float64 values), a VER1 peak table per channel, XML File Property
#with code page 'cp' and UTC offsets, a 2D Data Item with the acquisition delay, and a Chromatogram Status
#stream whose first-point time is 't1' (LabSolutions' retention time origin).
make_sz_gcd <- function(path, n = 3000L, interval = 40L, delay = 150000, t1 = delay, channels = 1L, version = 4L,
                        cp = 1254L, enc = "CP1254", sample_name = "Deneme \u00d6rne\u011fi \u0130\u015f\u0131k",
                        gen_off = "+05'30'", mod_off = "-03'30'", status = TRUE, min_fat = 0L, frag = character(0),
                        fat_first = FALSE) {
  #LabSolutions' first-point time is used only when it lies within one interval after the delay
  t0 <- if(status && t1 >= delay && t1 - delay <= interval) t1 else delay
  rt <- (t0 + (seq_len(n) - 1) * interval) / 60000
  apex_i <- c(round(n * 0.25), round(n * 0.55), round(n * 0.8))
  sd_min <- 0.012
  mk <- function(h, base) {
    y <- base + 40 * sin(seq_len(n) / 97)
    for(k in seq_along(apex_i)) y <- y + h[k] * gauss(rt, rt[apex_i[k]], sd_min)
    y + (seq_len(n) %% 7) / 8  #fractional values: the stream holds doubles
  }
  ys <- list(mk(c(5e4, 2e4, 8e4), 1000), mk(c(1e4, 3e4, 6e3), 500))[seq_len(channels)]
  pt_ms <- function(y) {
    w <- round(5 * sd_min * 60000 / interval)
    list(rt = t0 + (apex_i - 1) * interval, it = t0 + (apex_i - 1 - w) * interval, ft = t0 + (apex_i - 1 + w) * interval,
         area = vapply(apex_i, function(i) sum(y[(i - w):(i + w)]) * interval / 60000, numeric(1)), height = y[apex_i])
  }
  pts <- lapply(ys, pt_ms)
  gen <- as.POSIXct("2003-06-07 08:09:10", tz = "UTC")
  fp <- sz_file_property(cp = cp, enc = enc, equipment = 2L, fmt_version = "5.01", version = "5.110", gen = gen,
                         gen_off = gen_off, mod_off = mod_off, gen_by = "System Administrator", mod_by = "System Administrator",
                         sample = list(vial_num = "6", smpl_type = "Unknown", smpl_name = sample_name, smpl_id = "",
                                       operator_name = "System Administrator", smpl_amount = sz_ftox(2), dil_factor = "@FtoX@3F000000",
                                       inj_vol = "@FtoX@1"),
                         files = list(datafile = "C:\\LabSolutions\\Data\\synthetic.gcd", methodfile = "C:\\LabSolutions\\Methods\\fid.gcm",
                                      batchfile = "C:\\LabSolutions\\Batches\\b.gcb"))
  diis <- c(lapply(seq_len(channels), function(k) sz_dii(paste0("GC.1.1.DET.", k, ".DetCh"), paste0("FID", k), dk = 0L, cn = k,
                                                       rate = interval, delay = delay, end = delay + n * interval,
                                                       atn = paste0("[Chromatogram (Ch", k, ")]"))),
            list(sz_dii("GC.1.1.OVEN.1.Temp", "Column Oven Temperature", dk = 2L, cn = 1L, rate = 1000, delay = 42,
                        units = data.frame(unit = "C", vf = 1, ut = 5L))))
  st <- list("File Property" = fp, "File Property Original" = fp,
             "LSS Raw Data/2D Data Item" = sz_ddi_stream(unlist(diis)),
             "PDA 3D Raw Data/3D Raw Data" = raw(0))
  for(k in 1:2) {
    st[[paste0("LSS Raw Data/Chromatogram Ch", k)]] <- if(k <= channels) {
      c(cfbw_le32(c(17234L, interval, n, 24 + 8 * n + 5, 0L, 0L)), cfbw_f64(ys[[k]]), as.raw(1:5))
    } else raw(0)
  }
  if(status) st[["LSS Raw Data/Chromatogram Status"]] <- cfbw_le32(c(1L, 0L, n * interval, t1, rep(0L, 12)))
  for(k in seq_len(channels)) {
    p <- pts[[k]]
    st[[paste0("LSS Data Processing/PT-GC.1.1.DET.", k, ".DetCh")]] <- sz_ptable(p$rt, p$it, p$ft, p$area, p$height)
  }
  #The "Original" copy (as integrated at acquisition) must not be read
  st[["LSS Data Processing Original/PT-GC.1.1.DET.1.DetCh"]] <- sz_ptable(60000, 59000, 61000, 1, 1)
  lay <- cfb_write(path, st, version = version, min_fat = min_fat, frag = frag, fat_first = fat_first)
  list(path = path, rt = rt, y = ys, interval = interval, delay = delay, t0 = t0,
       ptable = lapply(pts, function(p) sz_ptable_df(p$rt, p$it, p$ft, p$area, p$height)),
       gen = gen, sample_name = sample_name, layout = lay, streams = st)
}

#HPLC (.lcd) file with PDA 3D data (one RC block per spectrum, each of two segments), the stored Max Plot,
#Wavelength Table, 3D Data Item, Multi Chromato Table, VER1 peak tables and, optionally, a 2D detector channel
#(one RC block whose length and value count exceed 65,535) with its data item (CF factor and start delay).
#The cube values are raw detector values; LabSolutions shows them zeroed against the first spectrum.
make_sz_lcd <- function(path, nt = 400L, interval = 640L, lam = round(190 + (0:60) * 1.917, 2), dlt3d = 0, at3d = NULL,
                        d3 = c("plain", "escaped", "none"), zdt = 0, det2d = TRUE, n2d = 70000L, int2d = 4L, dlt2d = 30000,
                        cf2d = 1 / 210, det_name = "Detector A Channel 1", det_dsid = "LC.1.1.DET.1.Ch1",
                        mct = list(wl = c(190, 254, 300, 0), bw = c(4, 4, 8, 4), flag = c(0, 0, 2, 0), flag2 = c(0, 0, 0xA0, 0)),
                        mct_root = "LSS Data Processing", pt_channels = 1L, sd_channels = 0:2, pt_2d = TRUE, segmax = 32L, version = 4L,
                        fp = c("xml", "lcsolution"), cp = 1252L, cp_org = 1251L, acq_enc = "CP1251",
                        smpl = "\u041e\u0431\u0440\u0430\u0437\u0435\u0446 \u2116 5", max_plot = TRUE, min_fat = 0L,
                        fat_first = FALSE) {
  d3 <- match.arg(d3); fp <- match.arg(fp)
  nl <- length(lam)
  if(is.null(at3d)) at3d <- dlt3d + (nt - 1) * interval
  rt <- (dlt3d + (seq_len(nt) - 1) * interval) / 60000
  #Two compounds with Gaussian elution profiles and Gaussian spectra, on a non-zero, slowly drifting baseline
  elA <- gauss(rt, rt[1] + 1.2, 0.05); elB <- gauss(rt, rt[1] + 2.5, 0.07)
  spA <- gauss(lam, 254, 15); spB <- gauss(lam, 300, 20)
  cube <- round(outer(rep(1, nt), 2000 + 7 * seq_len(nl)) + outer(0.5 * seq_len(nt), rep(1, nl)) +
                  3e5 * outer(elA, spA) + 1.5e5 * outer(elB, spB) + outer(seq_len(nt) %% 5, seq_len(nl) %% 3))
  zero <- sweep(cube, 2, cube[1, ])
  maxplot <- apply(zero, 1, max)
  pda_rt_ms <- dlt3d + (seq_len(nt) - 1) * interval
  pk <- function(i, half = 12L) {
    list(rt = pda_rt_ms[i], it = pda_rt_ms[i - half], ft = pda_rt_ms[i + half])
  }
  iA <- which.max(elA); iB <- which.max(elB)
  st <- list(
    "PDA 3D Raw Data/3D Raw Data" = rc_stream(cube, hdr4 = 1L, segmax = segmax),
    "PDA 3D Raw Data/Wavelength Table" = cfbw_le32(c(nl, round(lam * 100))))
  if(max_plot) st[["PDA 3D Raw Data/Max Plot"]] <- rc_block(maxplot, hdr4 = interval, segmax = 256L)
  if(d3 != "none") st[["PDA 3D Raw Data/3D Data Item"]] <- sz_3ddi_stream(nt, nl, interval, dlt3d, at3d, zdt = zdt, form = d3)
  #PDA entry of the processing data items (a fallback source of the 3D start delay)
  pda_dii <- sz_dii("PDA.1.1.PDA.1.3D", "PDA", dk = 8L, cn = 100L, rate = interval, delay = dlt3d, end = at3d,
                    units = data.frame(unit = c("uAU", "mAU", "AU"), vf = c(1, 1000, 1e6), ut = 1L))
  st[["LSS Data Processing/2D Data Item"]] <- sz_ddi_stream(pda_dii)
  if(!is.null(mct) && !is.na(mct_root)) {
    st[[paste0(mct_root, "/Multi Chromato Table")]] <- do.call(sz_mct, mct)
  }
  #LabSolutions numbers the records of the channel table from 0: record 1 is channel 0 (the PDA view wavelength,
  #never listed), record k is channel k - 1. The channels in use (1..N) have a per-channel processing result
  #("SD-PDA...<k>"; LCsolution: "Slice Data-1<kk>"); PDA peak table "PT-PDA...<k>" belongs to channel k,
  #integrated for k in pt_channels, else empty
  for(k in sd_channels) {
    st[[if(identical(mct_root, "LC Data Processing")) paste0(mct_root, "/Slice Data-", 100 + k) else paste0("LSS Data Processing/SD-PDA.1.1.PDA.1.", k)]] <- raw(32)
  }
  nch <- if(is.null(mct)) 0L else length(mct$wl)
  for(k in seq_len(nch)) {
    st[[paste0("LSS Data Processing/PT-PDA.1.1.PDA.1.", k - 1)]] <- if((k - 1) %in% pt_channels) {
      a <- pk(iA); b <- pk(iB)
      sz_ptable(c(a$rt, b$rt), c(a$it, b$it), c(a$ft, b$ft), area = c(1.5e6, 8e5) * k, height = c(3e5, 1.4e5) * k, bl = 1056L)
    } else sz_ptable(bl = 1056L)
  }
  sig2d <- NULL
  if(det2d) {
    t2 <- (dlt2d + seq_len(n2d) * int2d) / 60000
    sig2d <- round(21000 + 2.1e5 * gauss(t2, 1.5, 0.04) + 5 * sin(seq_len(n2d) / 50))
    st[["LSS Raw Data/Chromatogram Ch1"]] <- rc_block(sig2d, hdr4 = int2d, segmax = 256L)
    st[["LSS Raw Data/Chromatogram Ch2"]] <- raw(0)
    st[["LSS Raw Data/2D Data Item"]] <- sz_ddi_stream(c(
      sz_dii("LC.1.1.PUMP.1.ST#1", "Pump A Pressure", dk = 2L, cn = 1L, rate = 1000, cf = 0.1,
             units = data.frame(unit = "bar", vf = 1, ut = 4L)),
      sz_dii(det_dsid, det_name, dk = 0L, cn = 1L, rate = int2d, delay = dlt2d, end = dlt2d + n2d * int2d, cf = cf2d, dus = 2L,
             atn = "[LC Chromatogram(Detector A-Ch1)]")), enc = acq_enc)
    if(pt_2d) {
      i2 <- which.max(sig2d); ms <- dlt2d + i2 * int2d
      st[[paste0("LSS Data Processing/PT-", det_dsid)]] <- sz_ptable(ms, ms - 2000, ms + 2000, 2.2e5, 1000, bl = 1056L)
    }
  }
  gen <- as.POSIXct("2003-06-07 08:09:10", tz = "UTC")
  if(fp == "xml") {
    #The current File Property says code page 'cp' (1252) while its acquisition text is in CP1251; the
    #acquisition-time copy ("File Property Original") records 1251, as in LabSolutions files re-saved on another PC.
    #"Modified by" was written at the last save, in the current code page.
    st[["File Property"]] <- sz_file_property(cp = cp, enc = acq_enc, equipment = 1L, fmt_version = "5.01", version = "5.117",
                                              gen = gen, gen_off = "+03'00'", mod_off = "+02'00'", mod_by = "M\u00fcller",
                                              mod_enc = "latin1",
                                              sample = list(vial_num = "10", smpl_type = "Unknown", smpl_name = smpl,
                                                            inj_vol = sz_ftox(10), smpl_amount = "@FtoX@1", dil_factor = "@FtoX@1"))
    st[["File Property Original"]] <- sz_file_property(cp = cp_org, enc = acq_enc, equipment = 1L, version = "5.117", gen = gen,
                                                       gen_off = "+03'00'", sample = list(smpl_name = smpl))
  } else {
    #LCsolution: fixed-layout File Property, no code page recorded
    st[["File Property"]] <- sz_fixed_fp(sz_lcsol_layout, size = 4996L, cp = 0L, fmt_version = "1.00", version = "1.23",
                                         gen = gen, vial = "3", name = "LC-Sample-1", type = "Unknown", oper = "Admin", inj = 15,
                                         data = "C:\\LCsolution\\Data\\LC-Sample-1.lcd", method = "C:\\LCsolution\\Method\\m.lcm",
                                         batch = "C:\\LCsolution\\Batch\\b.lcb")
  }
  lay <- cfb_write(path, st, version = version, min_fat = min_fat, fat_first = fat_first)
  list(path = path, cube = cube, zero = zero, maxplot = maxplot, lam = lam, rt = rt, interval = interval, dlt3d = dlt3d,
       sig2d = sig2d, rt2d = if(det2d) (dlt2d + seq_len(n2d) * int2d) / 60000 else NULL, cf2d = cf2d, det_name = det_name,
       iA = iA, iB = iB, layout = lay, streams = st)
}

#GC-MS (.qgd) file: TIC Data (uint64 sums of the raw centroid intensities), Retention Time (int32 ms) and
#MS Raw Data (per scan a 32-byte header with the retention time and detector base level, then centroids of a
#uint16 m/z x 20 and a 2- or 3-byte intensity), plus a fixed-layout File Property.
make_sz_qgd <- function(path, nscan = 300L, rt0 = 150000L, dt = 300L, base = 470L, version = 4L, shift_rt = FALSE,
                        cut_scans = 0L, cp = 1252L, enc = "latin1", name = "Test oil", vial = 9L, fat_first = FALSE) {
  rtms <- rt0 + (seq_len(nscan) - 1L) * dt
  mzs <- c(41, 43.05, 55.1, 67.4, 69, 77.15, 79, 91.1, 93, 93.4, 105, 121.05, 136, 150.25, 204, 272)
  big <- seq_len(nscan) %in% (round(nscan * 0.6) + -2:2)  #scans with 3-byte intensities (a large peak)
  scans <- lapply(seq_len(nscan), function(i) {
    keep <- (seq_along(mzs) + i) %% 4 != 0  #not every mass in every scan
    m <- mzs[keep]
    sig <- round(300 * gauss(i, nscan * 0.3, 4) * (m %% 7 + 1) + 40 * (m == 93) * gauss(i, nscan * 0.45, 3) * 50)
    if(big[i]) sig <- sig + round(1e5 * (m == 136) + 2e4)
    raw_int <- base + sig - 3L * ((seq_along(m) + i) %% 5 == 0)  #some centroids just below the base level
    list(mz = m, int = raw_int, nb = if(any(raw_int > 65535)) 3L else 2L)
  })
  enc_scan <- function(i) {
    s <- scans[[i]]; nv <- length(s$mz)
    h <- raw(32)
    h[1:8] <- cfbw_le32(c(i - 1L, rtms[i] + if(shift_rt && i > 10) 1L else 0L))
    h[11:12] <- cfbw_le16(base); h[21:24] <- cfbw_le16(c(s$nb, nv))
    cen <- unlist(lapply(seq_len(nv), function(k) c(cfbw_le16(round(s$mz[k] * 20)), cfbw_u32(s$int[k])[seq_len(s$nb)])))
    c(h, cen)
  }
  ms_raw <- unlist(lapply(seq_len(nscan - cut_scans), enc_scan), use.names = FALSE)
  tic_raw <- vapply(scans, function(s) sum(s$int), numeric(1))
  u64 <- function(x) unlist(lapply(x, function(v) c(cfbw_u32(v %% 2^32), cfbw_u32(v %/% 2^32))))
  gen <- as.POSIXct("2002-03-04 15:06:07", tz = "UTC")
  st <- list(
    "File Property" = sz_fixed_fp(sz_qgd_layout, size = 3236L, cp = cp, enc = enc, version = "4.53", gen = gen,
                                  vial = vial, name = name, id = "SID-7", type = "Unknown", oper = "Admin", inj = 1,
                                  data = "C:\\GCMSsolution\\Data\\synthetic.qgd", method = "C:\\GCMSsolution\\m.qgm",
                                  tune = "C:\\GCMSsolution\\t.qgt"),
    "GCMS Raw Data/TIC Data" = u64(tic_raw),
    "GCMS Raw Data/Retention Time" = cfbw_le32(rtms),
    "GCMS Raw Data/MS Raw Data" = ms_raw,
    "GCMS Raw Data/Spectrum Index" = cfbw_le32(seq_len(nscan)))
  lay <- cfb_write(path, st, version = version, fat_first = fat_first)
  #Expected base-level-corrected values (GCMSsolution's convention)
  eic <- function(mz, tol = 0.5) vapply(scans, function(s) { k <- abs(s$mz - mz) <= tol; sum(s$int[k] - base) }, numeric(1))
  list(path = path, rt = rtms / 60000, tic_raw = tic_raw,
       tic = vapply(scans, function(s) sum(s$int - base), numeric(1)), eic = eic, scans = scans, gen = gen,
       layout = lay, streams = st)
}
