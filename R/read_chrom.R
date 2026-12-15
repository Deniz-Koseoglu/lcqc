#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Universal chromatogram import
#   read_chrom() - detects the file format and dispatches to the right reader
#   read_andi()  - pure-R reader for ANDI/AIA chromatography (ASTM E1947) and
#                  ANDI-MS (ASTM E2077, TIC/EIC) netCDF files (.cdf), the
#                  vendor-neutral export formats of most data systems
# All readers return the read_shim() list contract:
#   list(metadata, chromatogram, ptable, simtable, pnames, pcas)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#--- Text encodings ---------------------------------------------------------------

#' The Windows ANSI code page of this computer (e.g. "CP1254" on a Turkish PC), else "CP1252"
#' (R >= 4.2 runs in UTF-8 on Windows, so l10n_info() reports 65001 and cannot be used)
#' @noRd
.ansi_encoding <- function() {
  acp <- NULL
  if(.Platform$OS.type == "windows") {
    rr <- get0("readRegistry", envir = asNamespace("utils"), mode = "function", inherits = FALSE)
    if(!is.null(rr)) acp <- tryCatch(rr("SYSTEM\\CurrentControlSet\\Control\\Nls\\CodePage", "HLM")$ACP,
                                     error = function(e) NULL)
  }
  enc <- if(length(acp) == 1 && grepl("^[0-9]+$", acp) && !acp %in% c("0", "65001")) paste0("CP", acp) else "CP1252"
  if(.enc_ok(enc)) enc else "latin1"
}

#' ANSI code page of text 'x' that is not valid UTF-8 (e.g. an export saved on an instrument computer with
#' another language setting): the code page of this computer, unless that is the Western European (CP1252),
#' Turkish (CP1254) or Cyrillic (CP1251) one and the text looks like one of the others. Cyrillic text is mostly words
#' written in letters from the upper half of the code page alone (at least two of them, one a vowel, with no Latin
#' letter next to them); in Western European or Turkish text such letters stand alone or inside words of Latin
#' letters (Cyrillic text in Latin letters, if any, has a few). Turkish text holds letters that only CP1254 has in
#' that position (s-cedilla, g-breve, dotless i and their capitals; thorn, eth and y-acute in CP1252, rare in the
#' languages written with it).
#' @noRd
.ansi_guess <- function(x) {
  pc <- .ansi_encoding()
  if(!pc %in% c("CP1252", "CP1254", "CP1251")) return(pc)
  x <- x[!is.na(x)]
  x <- x[!validUTF8(x)]
  b <- as.integer(unlist(lapply(x[seq_len(min(length(x), 2000L))], function(s) c(charToRaw(s), as.raw(10L))),
                         use.names = FALSE))
  if(!any(b >= 0x80)) return(pc)
  #Words of Cyrillic letters (CP1251: 0xC0-0xFF, and 0xA8/0xB8 for the letter 'yo')
  r <- rle(b >= 0xC0 | b == 0xA8 | b == 0xB8)
  end <- cumsum(r$lengths); start <- end - r$lengths + 1L
  latin <- function(i) { v <- c(0L, b, 0L)[i + 1L]; (v >= 0x41 & v <= 0x5A) | (v >= 0x61 & v <= 0x7A) }
  vowel <- c(0xC0, 0xC5, 0xC8, 0xCE, 0xD3, 0xDB, 0xDD, 0xDE, 0xDF, 0xA8,
             0xE0, 0xE5, 0xE8, 0xEE, 0xF3, 0xFB, 0xFD, 0xFE, 0xFF, 0xB8)
  k <- which(r$values)
  mixed <- latin(start[k] - 1L) | latin(end[k] + 1L)   #(inside words of Latin letters)
  n_mixed <- sum(r$lengths[k[mixed]])
  k <- k[!mixed & r$lengths[k] >= 2L]
  k <- k[vapply(k, function(j) any(b[start[j]:end[j]] %in% vowel), logical(1))]
  n_hi <- sum(b >= 0x80)
  if(sum(r$lengths[k]) >= 0.5 * n_hi && n_mixed <= 0.1 * n_hi) return("CP1251")
  if(pc != "CP1251" && any(b %in% c(0xD0, 0xDD, 0xDE, 0xF0, 0xFD, 0xFE))) return("CP1254")
  pc
}

#' @noRd
.enc_ok <- function(enc) {
  is.character(enc) && length(enc) == 1 && !is.na(enc) && nzchar(enc) &&
    !inherits(tryCatch(iconv("a", enc, "UTF-8"), error = function(e) e), "error")
}

#' Resolve an 'encoding' argument ("auto" = the ANSI code page of this computer)
#' @noRd
.resolve_encoding <- function(encoding) {
  if(is.null(encoding) || identical(encoding, "auto") || identical(encoding, "")) return(.ansi_encoding())
  if(!.enc_ok(encoding)) {
    stop("Unsupported encoding '", paste(encoding, collapse = ", "), "'. Use e.g. 'CP1252' (Western European), ",
         "'CP1254' (Turkish), 'CP1251' (Cyrillic), 'CP932' (Japanese) or 'UTF-8' (see iconvlist()).", call. = FALSE)
  }
  encoding
}

#' Convert strings that are not valid UTF-8 from 'encoding' to UTF-8 (valid UTF-8 is kept as is)
#' @noRd
.to_utf8 <- function(s, encoding) {
  if(!length(s)) return(s)
  s <- as.character(s)
  bad <- !is.na(s) & !validUTF8(s)
  if(any(bad)) {
    u <- iconv(s[bad], from = encoding, to = "UTF-8", sub = "byte")
    miss <- is.na(u)
    if(any(miss)) u[miss] <- iconv(s[bad][miss], from = "latin1", to = "UTF-8")
    s[bad] <- u
  }
  Encoding(s) <- "UTF-8"
  s
}

#' Lower and upper limit of a retention-time window 'trange' (minutes): a single value is a lower limit, and a
#' missing (NA) limit leaves that side open (-Inf / Inf)
#' @noRd
.tr_lim <- function(trange) {
  tr <- suppressWarnings(as.numeric(if(length(trange) == 1) c(trange, NA) else trange[1:2]))
  c(if(is.na(tr[1])) -Inf else tr[1], if(is.na(tr[2])) Inf else tr[2])
}

#' Byte-order mark or BOM-less UTF-16 detected from the first bytes of a file:
#' "UTF-16LE", "UTF-16BE", "UTF-8-BOM" or "" (none)
#' @noRd
.bom_encoding <- function(head) {
  n <- length(head)
  if(n >= 2 && head[1] == as.raw(0xFF) && head[2] == as.raw(0xFE)) return("UTF-16LE")
  if(n >= 2 && head[1] == as.raw(0xFE) && head[2] == as.raw(0xFF)) return("UTF-16BE")
  if(n >= 3 && identical(head[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) return("UTF-8-BOM")
  m <- n - n %% 2
  if(m >= 8) {
    z <- head[seq_len(m)] == as.raw(0)
    z1 <- z[c(TRUE, FALSE)]; z2 <- z[c(FALSE, TRUE)]
    if(mean(z2) > 0.5 && mean(z1) < 0.02) return("UTF-16LE")
    if(mean(z1) > 0.5 && mean(z2) < 0.02) return("UTF-16BE")
  }
  ""
}

#' Read a text file as lines of UTF-8 text. With encoding = "auto", a byte-order mark or UTF-16 content is
#' honoured, valid UTF-8 is read as UTF-8 and anything else is decoded from an ANSI code page (.ansi_guess(): that of
#' this computer, or the Turkish or Cyrillic one when the text looks so). The encoding used is returned in attribute "encoding".
#' @noRd
.read_text_lines <- function(file, encoding = "auto", n = -1L) {
  bom <- .bom_encoding(readBin(file, "raw", n = 4096))
  auto <- is.null(encoding) || identical(encoding, "auto") || identical(encoding, "")
  if(!auto && !.enc_ok(encoding)) .resolve_encoding(encoding)
  enc <- if(auto) bom else toupper(encoding)
  if(enc %in% c("UTF-16", "UTF16", "UCS-2")) enc <- if(bom == "UTF-16BE") "UTF-16BE" else "UTF-16LE"
  if(grepl("^UTF-?16|^UCS-?2", enc)) {
    con <- file(file, encoding = enc)
    on.exit(close(con), add = TRUE)
    l <- readLines(con, n = n, warn = FALSE)
    l <- .to_utf8(l, "UTF-8")
    used <- enc
  } else {
    l <- readLines(file, n = n, warn = FALSE, skipNul = TRUE, encoding = "UTF-8")   #(iconv() below ignores the mark)
    #Valid UTF-8 is always read as UTF-8 (ANSI text with non-ASCII characters is practically never valid UTF-8);
    #otherwise the text is decoded from 'encoding' (default: .ansi_guess())
    if(all(validUTF8(l))) {
      used <- "UTF-8"
    } else {
      used <- if(auto || enc %in% c("UTF-8", "UTF8", "UTF-8-BOM")) .ansi_guess(l) else encoding
      l <- iconv(l, used, "UTF-8", sub = "byte")
      Encoding(l) <- "UTF-8"
    }
  }
  if(length(l)) l[1] <- sub("^\ufeff", "", l[1])
  attr(l, "encoding") <- used
  l
}

#--- netCDF classic format (CDF-1 / CDF-2) ----------------------------------------

#' netCDF flavour of a file from its signature: "classic" (CDF-1/CDF-2), "cdf5", "hdf5" (netCDF-4) or NA
#' @noRd
.nc_signature <- function(file) {
  if(!file.exists(file) || dir.exists(file)) return(NA_character_)
  sig <- tryCatch(readBin(file, "raw", n = 2056), error = function(e) raw(0))
  if(length(sig) >= 4 && identical(sig[1:3], charToRaw("CDF"))) {
    v <- as.integer(sig[4])
    return(if(v %in% c(1L, 2L)) "classic" else if(v == 5L) "cdf5" else NA_character_)
  }
  h5 <- as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0d, 0x0a, 0x1a, 0x0a))
  for(o in c(0, 512, 1024, 2048)) {
    if(length(sig) >= o + 8 && identical(sig[o + 1:8], h5)) return("hdf5")
  }
  NA_character_
}

#' @noRd
.is_netcdf <- function(file) identical(.nc_signature(file), "classic")

#' Signal a truncated or damaged netCDF (ANDI) file: an error of class 'lcqc_damaged_file' (inheriting from
#' 'error'), with the same wording as for Shimadzu files, so callers can tell a damaged file apart
#' @noRd
.nc_damaged <- function(file, what) {
  msg <- paste0("'", basename(file), "' is truncated or damaged (", what,
                "). It may be an incomplete copy: please copy the original file again.")
  stop(structure(class = c("lcqc_damaged_file", "error", "condition"), list(message = msg, call = NULL)))
}

#' Parse a netCDF classic file into a list of dimensions, global attributes and variables
#'
#' Character data that are not valid UTF-8 are decoded from 'encoding'. Values equal to a variable's
#' numeric _FillValue/missing_value, or (without _FillValue) to the netCDF default fill of its type, are returned
#' as NA. With header_only = TRUE only the header is parsed (for format detection); get() is then unavailable.
#' A header, a variable or records that extend beyond the end of the file (a truncated copy) raise an
#' 'lcqc_damaged_file' error (from get() for data, so only data that are actually read are checked).
#' @noRd
.nc_read <- function(file, encoding = "auto", header_only = FALSE) {
  sz <- file.info(file)$size
  sig <- .nc_signature(file)
  if(identical(sig, "hdf5")) {
    stop("'", basename(file), "' is a netCDF-4/HDF5 file, which is not supported. Only netCDF classic files ",
         "(the format of ANDI/AIA exports) can be read: export the data from the instrument software as ANDI/AIA, ",
         "or re-save the file as netCDF classic (e.g. format 'NETCDF3_CLASSIC').", call. = FALSE)
  }
  if(identical(sig, "cdf5")) {
    stop("'", basename(file), "' is a 64-bit-data netCDF (CDF-5) file, which is not supported. Only netCDF classic ",
         "files (CDF-1/CDF-2, the format of ANDI/AIA exports) can be read: re-save the file as netCDF classic.", call. = FALSE)
  }
  if(!identical(sig, "classic")) stop("'", basename(file), "' is not a netCDF classic file.", call. = FALSE)
  #("auto": the code page is guessed for each text that is not UTF-8, see .ansi_guess())
  enc <- if(is.null(encoding) || identical(encoding, "auto") || identical(encoding, "")) NULL else .resolve_encoding(encoding)
  raw <- readBin(file, "raw", n = if(header_only) min(sz, 2^20) else sz)
  ver <- as.integer(raw[4])
  corrupt <- function() .nc_damaged(file, "its netCDF header is incomplete or invalid")
  pos <- 4
  need <- function(k) if(pos + k > length(raw)) corrupt()
  i32 <- function() { need(4); v <- readBin(raw[pos + 1:4], "integer", size = 4, endian = "big"); pos <<- pos + 4; v }
  off <- function() {
    if(ver == 1L) return(i32())
    need(8)
    hi <- readBin(raw[pos + 1:4], "integer", size = 4, endian = "big")
    lo <- readBin(raw[pos + 5:8], "integer", size = 4, endian = "big")
    pos <<- pos + 8
    (if(hi < 0) hi + 2^32 else hi) * 2^32 + (if(lo < 0) lo + 2^32 else lo)
  }
  pad4 <- function(n) (4 - n %% 4) %% 4
  #Character data -> UTF-8 text (cut at the first NUL, as C strings)
  dec <- function(b) {
    z <- which(b == as.raw(0))
    if(length(z)) b <- b[seq_len(z[1] - 1)]
    if(!length(b)) return("")
    s <- rawToChar(b)
    .to_utf8(s, if(is.null(enc) && !validUTF8(s)) .ansi_guess(s) else enc)
  }
  name <- function() {
    n <- i32()
    if(n < 0) corrupt()
    need(n)
    s <- dec(raw[pos + seq_len(n)])
    pos <<- pos + n + pad4(n)
    s
  }
  tsize <- c(1, 1, 2, 4, 4, 8)
  decode <- function(type, b) {
    n <- length(b) %/% tsize[type]
    switch(type,
           readBin(b, "integer", n = n, size = 1, signed = TRUE),
           NULL,
           readBin(b, "integer", n = n, size = 2, endian = "big"),
           readBin(b, "integer", n = n, size = 4, endian = "big"),
           readBin(b, "double", n = n, size = 4, endian = "big"),
           readBin(b, "double", n = n, size = 8, endian = "big"))
  }
  att_list <- function() {
    tag <- i32(); n <- i32()
    if(tag == 0L) return(list())
    out <- list()
    for(k in seq_len(n)) {
      nm <- name(); type <- i32(); nel <- i32()
      if(!type %in% 1:6 || nel < 0) corrupt()
      sz_a <- nel * tsize[type]
      need(sz_a)
      b <- raw[pos + seq_len(sz_a)]
      out[[nm]] <- if(type == 2) dec(b) else decode(type, b)
      pos <<- pos + sz_a + pad4(sz_a)
    }
    out
  }
  numrecs <- i32()
  #Dimensions
  tag <- i32(); n <- i32()
  dims <- list()
  if(tag != 0L) for(k in seq_len(n)) { nm <- name(); dims[[nm]] <- i32() }
  gatts <- att_list()
  #Variables
  tag <- i32(); n <- i32()
  vars <- list()
  if(tag != 0L) for(k in seq_len(n)) {
    nm <- name()
    nd <- i32()
    if(nd < 0 || nd > 1024) corrupt()
    dimids <- vapply(seq_len(nd), function(z) i32(), integer(1))
    if(any(dimids < 0 | dimids >= length(dims))) corrupt()
    atts <- att_list()
    type <- i32(); vsize <- i32(); begin <- off()
    if(!type %in% 1:6) corrupt()
    vars[[nm]] <- list(dimids = dimids, atts = atts, type = type, vsize = vsize, begin = begin)
  }
  dimlen <- unlist(dims)
  is_rec <- function(v) length(v$dimids) > 0 && dimlen[v$dimids[1] + 1] == 0
  #Record size (netCDF-C NC_computeshapes): with exactly one record variable, records are not padded
  recs <- Filter(is_rec, vars)
  per_rec <- function(v) prod(dimlen[v$dimids[-1] + 1]) * tsize[v$type]
  recsize <- if(length(recs) == 1) per_rec(recs[[1]]) else {
    sum(vapply(recs, function(v) { s <- per_rec(v); s + pad4(s) }, numeric(1)))
  }
  rec_begin <- if(length(recs)) min(vapply(recs, function(v) as.numeric(v$begin), numeric(1))) else 0
  out <- list(dims = dims, gatts = gatts, vars = names(vars), var_atts = lapply(vars, `[[`, "atts"),
              var_types = vapply(vars, `[[`, integer(1), "type"))
  if(header_only) return(out)

  #Number of records (STREAMING = -1: derive from the file size); tolerate a missing final pad (only the padding
  #bytes of the last record variable, never data). Records missing at the end of the file (a truncated copy) are
  #reported when record data are read
  if(numrecs < 0) numrecs <- if(recsize > 0) floor((length(raw) - rec_begin) / recsize) else 0
  rec_short <- NULL
  if(numrecs > 0 && recsize > 0) {
    short <- rec_begin + numrecs * recsize - length(raw)
    last_pad <- if(length(recs) > 1) pad4(per_rec(recs[[which.max(vapply(recs, function(v) as.numeric(v$begin), numeric(1)))]])) else 0
    if(short > 0 && short <= last_pad) {
      raw <- c(raw, raw(short))
    } else if(short > 0) {
      rec_short <- paste0("only ", max(0, floor((length(raw) - rec_begin) / recsize)), " of ", numrecs,
                          " data records are present")
    }
  }
  recblock <- NULL
  rec_bytes <- function(v, nb) {
    if(!is.null(rec_short)) .nc_damaged(file, rec_short)
    if(numrecs <= 0 || nb <= 0) return(raw(0))
    if(is.null(recblock)) recblock <<- matrix(raw[rec_begin + seq_len(numrecs * recsize)], nrow = recsize)
    as.vector(recblock[(v$begin - rec_begin) + seq_len(nb), , drop = FALSE])
  }
  #Default fill values of the netCDF user guide (byte: none, as recommended)
  dflt_fill <- list(NULL, NULL, -32767, -2147483647, 9.969209968386869e36, 9.969209968386869e36)

  get <- function(nm) {
    v <- vars[[nm]]
    if(is.null(v)) return(NULL)
    dl <- dimlen[v$dimids + 1]
    if(is_rec(v)) {
      nb <- prod(dl[-1]) * tsize[v$type]
      b <- rec_bytes(v, nb)
      dl[1] <- numrecs
    } else {
      nb <- prod(dl) * tsize[v$type]
      if(is.na(v$begin) || v$begin < 0 || v$begin + nb > length(raw)) {
        .nc_damaged(file, paste0("the data of variable '", nm, "' extend beyond the end of the file"))
      }
      b <- raw[v$begin + seq_len(nb)]
    }
    if(v$type == 2) {
      #Character arrays: one string per row of the last dimension (a 1-D array is a single string, as in ncdf4)
      w <- if(length(dl) > 1) dl[length(dl)] else length(b)
      if(!length(b) || w == 0) return(if(length(dl) > 1) character(0) else "")
      nstr <- length(b) %/% w
      return(vapply(seq_len(nstr) - 1, function(s) trimws(dec(b[s * w + seq_len(w)])), character(1)))
    }
    vals <- decode(v$type, b)
    fill <- v$atts[["_FillValue"]]
    if(is.null(fill) || !is.numeric(fill) || !length(fill)) fill <- dflt_fill[[v$type]]
    #Only numeric attributes are fill/missing values (a text 'missing_value', against the conventions, is ignored)
    mv <- v$atts[["missing_value"]]
    miss <- c(if(is.numeric(fill)) fill[1], if(is.numeric(mv)) mv)
    miss <- miss[!is.na(miss)]
    if(length(miss)) vals[!is.na(vals) & vals %in% miss] <- NA
    vals
  }
  c(out, list(get = get))
}

#' Kind of ANDI netCDF file: "chrom" (ASTM E1947 chromatography), "ms" (ASTM E2077 mass spectrometry) or NA
#' @noRd
.andi_kind <- function(file) {
  if(!.is_netcdf(file)) return(NA_character_)
  nc <- tryCatch(.nc_read(file, header_only = TRUE), error = function(e) NULL)
  if(is.null(nc)) nc <- tryCatch(.nc_read(file), error = function(e) NULL)
  if(is.null(nc)) return(NA_character_)
  if("ordinate_values" %in% nc$vars) return("chrom")
  if("scan_acquisition_time" %in% nc$vars && any(c("total_intensity", "intensity_values") %in% nc$vars)) return("ms")
  NA_character_
}

#--- ANDI/AIA readers -------------------------------------------------------------

#' @title Read ANDI/AIA chromatography and mass spectrometry files (netCDF, .cdf)
#'
#' @description Reads chromatograms and peak tables from files in the Analytical Data Interchange
#' (ANDI/AIA) chromatography format (ASTM E1947), a vendor-neutral netCDF export supported by most
#' chromatography data systems (e.g. Waters Empower, Agilent ChemStation and OpenLab, Thermo Chromeleon,
#' Shimadzu LabSolutions, PerkinElmer TotalChrom). ANDI mass spectrometry files (ANDI-MS, ASTM E2077; the
#' "AIA" export of GC-MS data systems such as Agilent MSD ChemStation, Thermo Xcalibur or Shimadzu GCMSsolution)
#' are also read: the Total Ion Current (TIC) is returned, plus optional extracted-ion chromatograms (\code{mz}).
#' The file is parsed in pure R; no netCDF library is needed. Only netCDF classic files (CDF-1/CDF-2, the
#' format of ANDI exports) are supported, not netCDF-4/HDF5 or CDF-5.
#'
#' @details Values equal to a variable's numeric \code{_FillValue} or \code{missing_value} attribute (or, without
#' \code{_FillValue}, to the netCDF default fill value) are read as \code{NA}. Retention times are taken from
#' \code{raw_data_retention} when it holds a usable time axis, else from the delay time and sampling interval (or the
#' run time); if neither is stored, a spacing of 1 second per point is assumed with a warning.
#'
#' A file that is truncated or damaged (for example an interrupted copy), so that data the reader needs extend beyond
#' the end of the file, stops with an error of class \code{lcqc_damaged_file} (inheriting from \code{error}) that
#' says so; data are never filled in for the missing part. A file without data points or scans also gives an error.
#'
#' @param file The \code{character} path to an ANDI chromatography or ANDI-MS (\code{.cdf}) file.
#' @param ptable A \code{logical}. Should the peak table (if present) be retrieved? Defaults to \code{TRUE}.
#' @param metadata A \code{logical}. Should metadata be retrieved? Defaults to \code{TRUE}.
#' @param fix_names,trange As in \code{\link{read_shim}}. With \code{trange}, \code{Area_Percent} of the peak table
#' is recalculated over the peaks that are kept (as \code{\link{read_shim}} does for LC/GC-FID ASCII files).
#' @param mz For ANDI-MS files, an optional \code{numeric} vector of m/z values for which extracted-ion
#' chromatograms are built from the mass spectra (in addition to the TIC). Ignored for chromatography files.
#' A requested m/z that matches no recorded ion gives a warning and an all-zero trace.
#' @param mz_tol The m/z tolerance (+/- Da) for extracted-ion chromatograms. Defaults to \code{0.5}.
#' @param encoding The character encoding of text stored in the file (sample, detector and peak names) when it
#' is not valid UTF-8. The default \code{"auto"} uses the ANSI code page of this computer (e.g. \code{"CP1254"} on a
#' Turkish Windows PC; \code{"CP1252"} elsewhere); on a computer with the Western European, Turkish or Cyrillic code
#' page, text that looks Turkish or Cyrillic is decoded from \code{"CP1254"} or \code{"CP1251"}. Give e.g.
#' \code{"CP1251"} (Cyrillic) or \code{"CP932"} (Japanese) for files exported on a computer with a different language
#' setting.
#'
#' @return A named \code{list} with the same structure as the output of \code{\link{read_shim}}.
#' Retention times are converted to minutes. For chromatography files the chromatogram is named after the detector
#' (\code{"Chromatogram"} if none is stored) and the peak table (if any) is element \code{"Peak Table"} of
#' \code{ptable}. For ANDI-MS files the chromatograms are named \code{"TIC"} and (with \code{mz}) by m/z value,
#' with columns named as for Shimadzu GC-MS files (see \code{\link{read_shim_bin}}); metadata \code{Type} is
#' \code{"LC-MS"} for a liquid-chromatography separation type and \code{"GC-MS"} otherwise.
#'
#' @references
#' ASTM E1947-98(2022), \emph{Standard Specification for Analytical Data Interchange Protocol for
#' Chromatographic Data}, ASTM International, West Conshohocken, PA.
#'
#' ASTM E2077-00(2016), \emph{Standard Specification for Analytical Data Interchange Protocol for
#' Mass Spectrometric Data}, ASTM International, West Conshohocken, PA.
#'
#' @seealso \code{\link{read_chrom}}
#'
#' @examples
#' #A small synthetic ANDI/AIA chromatography file (simulated data)
#' f <- system.file("extdata", "synthetic_andi.cdf", package = "lcqc")
#' x <- read_andi(f)
#' x$metadata[c("Sample Name", "Detector", "# of Points")]
#' head(x$chromatogram[["UV 254 nm"]])
#' x$ptable[["Peak Table"]]
#'
#' #Part of the run only (minutes): Area_Percent is recalculated over the peaks kept
#' read_andi(f, trange = c(3, 4))$ptable[["Peak Table"]]
#'
#' @export
read_andi <- function(file, ptable = TRUE, metadata = TRUE, fix_names = TRUE, trange = NA,
                      mz = NULL, mz_tol = 0.5, encoding = "auto") {
  if(length(file) != 1 || !file.exists(file)) stop("The specified file path does not exist... Check the 'file' argument!")
  if(!any(is.na(trange)) && length(trange) > 2) stop("The length of retention time range 'trange' must be no more than 2!")
  nc <- .nc_read(file, encoding = encoding)
  #Data that extend beyond the end of a truncated file stop here (and below) with an 'lcqc_damaged_file' error
  y <- nc$get("ordinate_values")
  if(is.null(y)) {
    if("scan_acquisition_time" %in% nc$vars && any(c("total_intensity", "intensity_values") %in% nc$vars)) {
      return(.read_andi_ms(nc, file, ptable = ptable, metadata = metadata, fix_names = fix_names, trange = trange,
                           mz = mz, mz_tol = mz_tol))
    }
    stop("'", basename(file), "' does not contain ANDI chromatography data ('ordinate_values') or ANDI-MS data ",
         "('scan_acquisition_time' with 'total_intensity').")
  }
  if(!length(y)) stop("'", basename(file), "' contains no chromatogram data points (empty 'ordinate_values').")
  ga <- nc$gatts
  num1 <- function(nm) { v <- nc$get(nm); if(length(v) && is.finite(v[1])) as.numeric(v[1]) else NA_real_ }

  #Time axis (ANDI stores seconds unless 'retention_unit' says otherwise). raw_data_retention is used only when
  #it holds a usable axis (finite, non-decreasing, not constant); otherwise delay + i * sampling interval.
  unit <- tolower(paste(c(ga$retention_unit, nc$var_atts$actual_sampling_interval$units), collapse = " "))
  tdiv <- if(grepl("min", unit)) 1 else if(grepl("ms|milli", unit)) 60000 else 60
  rt <- nc$get("raw_data_retention")
  rt_ok <- !is.null(rt) && length(rt) == length(y) && all(is.finite(rt)) &&
    (length(rt) == 1 || (all(diff(rt) >= 0) && diff(range(rt)) > 0))
  if(!rt_ok) {
    flag <- toupper(trimws(paste(nc$var_atts$ordinate_values$uniform_sampling_flag, collapse = "")))
    if(identical(flag, "N") && !is.null(rt)) {
      warning("'", basename(file), "': 'raw_data_retention' does not hold a usable time axis; retention times were ",
              "calculated from the sampling interval instead.", call. = FALSE)
    }
    dt <- num1("actual_sampling_interval")
    t0 <- num1("actual_delay_time")
    if(is.na(dt) || dt <= 0) {
      tot <- num1("actual_run_time_length")
      dt <- if(!is.na(tot) && tot > 0) tot / max(1, length(y) - 1) else NA_real_
    }
    if(is.na(dt)) {
      warning("'", basename(file), "' contains no usable sampling interval or run time; a spacing of 1 second ",
              "per point was assumed.", call. = FALSE)
      dt <- 1
    }
    if(is.na(t0)) t0 <- 0
    rt <- t0 + (seq_along(y) - 1) * dt
  }
  rt <- rt / tdiv

  det <- if(!is.null(ga$detector_name) && nzchar(ga$detector_name)) ga$detector_name else "Chromatogram"
  chrom <- data.frame(R.Time = rt, Intensity = as.numeric(y))
  if(!all(is.na(trange))) {
    tr <- .tr_lim(trange)  #(a missing limit leaves that side open)
    chrom <- chrom[chrom$R.Time >= tr[1] & chrom$R.Time <= tr[2], , drop = FALSE]
    rownames(chrom) <- NULL
  }
  if(fix_names) colnames(chrom) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(chrom))))
  chromlst <- stats::setNames(list(chrom), det)

  peak_tab <- peak_names <- if(ptable) "No peak table was found." else "The peak table was not retrieved."
  if(ptable && "peak_retention_time" %in% nc$vars) {
    #A damaged peak table must not prevent reading the chromatogram
    pt <- tryCatch({
      prt <- nc$get("peak_retention_time")
      npk <- length(prt)
      if(npk > 0 && !all(is.na(prt))) {
        g <- function(nm) { v <- nc$get(nm); if(length(v) == npk) as.numeric(v) else rep(NA_real_, npk) }
        area <- g("peak_area"); ht <- g("peak_height")
        pnm <- nc$get("peak_name")
        if(length(pnm) != npk) pnm <- rep(NA_character_, npk)
        pnm[!is.na(pnm) & !nzchar(pnm)] <- NA
        pt <- data.frame(Peak = seq_len(npk), RTime = prt / tdiv, ITime = g("peak_start_time") / tdiv,
                         FTime = g("peak_end_time") / tdiv, Area = area, Height = ht,
                         AH = area / ht, Name = pnm, Area_Percent = area / sum(area, na.rm = TRUE) * 100,
                         stringsAsFactors = FALSE)
        if(!all(is.na(trange))) {
          tr <- .tr_lim(trange)  #(a missing limit leaves that side open)
          pt <- pt[!is.na(pt$RTime) & pt$RTime >= tr[1] & pt$RTime <= tr[2], , drop = FALSE]
          #Percentages over the peaks that are kept, as for the ASCII LC/GC-FID path of read_shim()
          pt$Area_Percent <- pt$Area / sum(pt$Area, na.rm = TRUE) * 100
          rownames(pt) <- NULL
        }
        pt
      } else NULL
    }, error = function(e) {
      if(inherits(e, "lcqc_damaged_file")) stop(e)   #a truncated file is not loaded at all
      warning("The peak table of '", basename(file), "' could not be read (", conditionMessage(e), ").", call. = FALSE)
      NULL
    })
    if(!is.null(pt)) {
      peak_tab <- list("Peak Table" = pt)
      peak_names <- pt$Name
    }
  }

  meta <- if(metadata) {
    keys <- c("Sample Name" = "sample_name", "Sample ID" = "sample_id", "Operator Name" = "operator_name",
              "Acquired" = "injection_date_time_stamp", "Method Name" = "detection_method_name",
              "Detector" = "detector_name", "Detector Unit" = "detector_unit",
              "Origin" = "dataset_origin", "Company" = "company_method_name", "Column" = "column_type",
              "Injection Volume" = "sample_injection_volume", "Sample Type" = "sample_type")
    m <- list("Data File Name" = basename(file), "Application Name" = "ANDI/AIA (netCDF)")
    m <- .andi_meta(m, ga, keys)
    m[["# of Points"]] <- as.character(length(y))
    m[["Start Time(min)"]] <- as.character(round(min(rt, na.rm = TRUE), 4))
    m[["End Time(min)"]] <- as.character(round(max(rt, na.rm = TRUE), 4))
    m
  } else "Metadata was not retrieved."

  list(metadata = meta, chromatogram = chromlst, ptable = peak_tab,
       simtable = "MS Similarity Table was not retrieved.", pnames = peak_names,
       pcas = "Peak CAS numbers were not retrieved.")
}

#' Copy non-empty global attributes into a metadata list
#' @noRd
.andi_meta <- function(m, ga, keys) {
  for(k in names(keys)) {
    v <- ga[[keys[k]]]
    if(!is.null(v) && length(v) && !is.na(v[1]) && nzchar(as.character(v[1]))) m[[k]] <- as.character(v[1])
  }
  m
}

#' ANDI-MS (ASTM E2077): TIC and optional extracted-ion chromatograms
#' @noRd
.read_andi_ms <- function(nc, file, ptable = TRUE, metadata = TRUE, fix_names = TRUE, trange = NA,
                          mz = NULL, mz_tol = 0.5) {
  ga <- nc$gatts
  sc <- function(nm) {
    v <- nc$get(nm)
    if(is.null(v)) return(NULL)
    f <- nc$var_atts[[nm]]$scale_factor
    if(is.numeric(f) && length(f) == 1 && is.finite(f) && f != 0) v <- v * f
    as.numeric(v)
  }
  st <- sc("scan_acquisition_time")
  n <- length(st)
  if(!n) stop("'", basename(file), "' contains no mass spectra (empty 'scan_acquisition_time').")
  if(!any(is.finite(st))) stop("'", basename(file), "' contains no usable scan times ('scan_acquisition_time' holds only missing values).")
  u <- tolower(paste(nc$var_atts$scan_acquisition_time$units, collapse = " "))
  tdiv <- if(grepl("min", u)) 1 else if(grepl("ms|milli", u)) 60000 else if(grepl("hour", u)) 1 / 60 else 60
  mz <- if(length(mz)) as.numeric(mz) else numeric(0)
  if(length(mz) && (anyNA(mz) || !is.numeric(mz_tol) || length(mz_tol) != 1 || is.na(mz_tol) || mz_tol < 0)) {
    stop("Arguments 'mz' (numeric m/z values) and 'mz_tol' (a single non-negative number) are invalid.")
  }

  #Raw spectra (needed for EICs, or when total_intensity is missing or empty)
  tic <- sc("total_intensity")
  bad_tic <- is.null(tic) || length(tic) != n || all(is.na(tic) | tic == 0)
  spec <- NULL
  if(length(mz) || bad_tic) {
    si <- nc$get("scan_index"); pc <- nc$get("point_count"); iv <- sc("intensity_values")
    if(!is.null(iv) && length(si) == n && length(pc) == n) {
      si[is.na(si)] <- 0; pc[is.na(pc) | pc < 0] <- 0
      #The memory needed follows the point counts: a corrupt count must not ask for more than the file holds. A scan
      #cannot reach past the end of 'intensity_values', and counts that still add up to more values than it holds
      #mean a damaged file
      pc <- pmin(pc, pmax(0, length(iv) - si))
      if(sum(as.numeric(pc)) > length(iv)) .nc_damaged(file, "the point counts of the mass spectra do not fit 'intensity_values'")
      idx <- sequence(pc, from = si + 1)
      grp <- rep.int(seq_len(n), pc)
      keep <- idx <= length(iv)
      spec <- list(idx = idx[keep], grp = grp[keep], iv = iv)
    } else if(bad_tic) {
      stop("'", basename(file), "' contains neither a usable 'total_intensity' nor the mass spectra needed to calculate it.")
    }
  }
  sum_by_scan <- function(sel) {
    out <- numeric(n)
    if(any(sel)) {
      r <- rowsum(spec$iv[spec$idx[sel]], spec$grp[sel], na.rm = TRUE)
      out[as.integer(rownames(r))] <- r[, 1]
    }
    out
  }
  if(bad_tic) tic <- sum_by_scan(rep(TRUE, length(spec$idx)))
  eic <- NULL
  if(length(mz)) {
    if(is.null(spec)) {
      warning("'", basename(file), "' contains no mass spectra; extracted-ion chromatograms could not be built.", call. = FALSE)
    } else {
      mv <- sc("mass_values")
      if(is.null(mv)) {
        warning("'", basename(file), "' contains no 'mass_values'; extracted-ion chromatograms could not be built.", call. = FALSE)
      } else {
        mvi <- mv[spec$idx]
        eic <- matrix(0, n, length(mz))
        nhit <- integer(length(mz))
        for(j in seq_along(mz)) {
          s <- !is.na(mvi) & abs(mvi - mz[j]) <= mz_tol
          nhit[j] <- sum(s)
          eic[, j] <- sum_by_scan(s)
        }
        #As for Shimadzu .qgd files: an m/z that matches no recorded ion gives a warning (and an all-zero trace)
        empty <- which(nhit == 0)
        if(length(empty)) {
          rng <- suppressWarnings(range(mvi, na.rm = TRUE))
          warning("No ion signal was found at m/z ", paste(sprintf("%.2f", mz[empty]), collapse = ", "), " (+/- ", mz_tol,
                  ") in '", basename(file), "'",
                  if(all(is.finite(rng))) paste0(" (recorded m/z range ", sprintf("%.2f", rng[1]), "-", sprintf("%.2f", rng[2]), ")"),
                  "; the extracted-ion chromatogram", if(length(empty) > 1) "s are" else " is", " all zero.", call. = FALSE)
        }
      }
    }
  }

  rt <- st / tdiv
  ok <- !is.na(rt)
  ord <- order(rt[ok])
  sel <- which(ok)[ord]
  rt <- rt[sel]
  mk <- function(int, nm) {
    int <- as.numeric(int)[sel]
    mx <- suppressWarnings(max(int, na.rm = TRUE))
    rel <- if(is.finite(mx) && mx > 0) round(int / mx * 100, 2) else rep(0, length(int))
    stats::setNames(data.frame(rt, int, rel), c("Ret.Time", paste0(c("Absolute Intensity (", "Relative Intensity ("), nm, ")")))
  }
  chromlst <- list(TIC = mk(tic, "TIC"))
  if(!is.null(eic)) for(j in seq_along(mz)) {
    nm <- sprintf("%.2f", mz[j])
    chromlst[[nm]] <- mk(eic[, j], nm)
  }
  if(!all(is.na(trange))) {
    tr <- .tr_lim(trange)  #(a missing limit leaves that side open)
    chromlst <- lapply(chromlst, function(x) x[x[, 1] >= tr[1] & x[, 1] <= tr[2], , drop = FALSE])
  }
  chromlst <- lapply(chromlst, function(x) {
    rownames(x) <- NULL
    if(fix_names) colnames(x) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(x))))
    x
  })

  meta <- if(metadata) {
    keys <- c("Sample Name" = "sample_name", "Sample ID" = "sample_id", "Sample Internal ID" = "sample_internal_id",
              "Sample External ID" = "sample_external_id", "Operator Name" = "operator_name",
              "Acquired" = "experiment_date_time_stamp", "Experiment Title" = "experiment_title",
              "Experiment Type" = "experiment_type", "Origin" = "dataset_origin",
              "Source File" = "source_file_reference", "Inlet" = "test_ms_inlet",
              "Ionization Mode" = "test_ionization_mode", "Polarity" = "test_ionization_polarity",
              "Separation" = "test_separation_type")
    #"Gas-Liquid Chromatography" (ordinary capillary GC in ASTM E2077) is GC: test for gas first
    sep_type <- paste(ga$test_separation_type, collapse = " ")
    type <- if(grepl("gas", sep_type, ignore.case = TRUE)) "GC-MS" else
      if(grepl("liquid|\\bLC\\b|HPLC", sep_type, ignore.case = TRUE)) "LC-MS" else "GC-MS"
    m <- list("Data File Name" = basename(file), "Application Name" = "ANDI-MS (netCDF)", "Type" = type,
              "Detector" = "MS")
    m <- .andi_meta(m, ga, keys)
    m[["# of Points"]] <- as.character(length(rt))
    m[["Start Time(min)"]] <- as.character(round(min(rt), 4))
    m[["End Time(min)"]] <- as.character(round(max(rt), 4))
    if(length(mz)) m[["m/z tolerance"]] <- as.character(mz_tol)
    m
  } else "Metadata was not retrieved."

  pk <- if(ptable) "No peak table was found." else "The peak table was not retrieved."
  list(metadata = meta, chromatogram = chromlst, ptable = pk,
       simtable = "MS Similarity Table was not retrieved.", pnames = pk,
       pcas = "Peak CAS numbers were not retrieved.")
}

#--- Generic delimited text -------------------------------------------------------

#' Split lines into fields (quote-aware where quotes occur; sep = " " means runs of blanks)
#' @noRd
.delim_split <- function(x, sep) {
  if(sep == " ") return(strsplit(trimws(x), "[ \t]+"))
  #The appended separator keeps trailing empty fields ("1;2;" has 3 fields, like "1;2;3")
  out <- strsplit(paste0(x, sep), sep, fixed = TRUE)
  q <- grepl("\"", x, fixed = TRUE)
  if(any(q)) {
    out[q] <- lapply(x[q], function(s) {
      #(an unmatched quote gives an 'EOF within quoted string' warning per line, which is of no use to the user)
      tryCatch(suppressWarnings(scan(text = s, what = "", sep = sep, quote = "\"", quiet = TRUE, strip.white = TRUE,
                                     na.strings = character(0), blank.lines.skip = FALSE)),
               error = function(e) strsplit(s, sep, fixed = TRUE)[[1]])
    })
  }
  out
}

#' Tokens read as missing values in delimited text
#' @noRd
.delim_na <- c("", "NA", "NaN", "nan", "NAN", "N/A", "n/a", "n.a.", "n.a", "N.A.", "-", "--")

#' Classify lines of delimited text
#'
#' A row of numbers has two or more fields, at least one of them a number and all others empty or missing-value
#' tokens, so that a missing value does not split the data. Columns of text (e.g. flags or labels) are ignored:
#' those listed in 'txt' or, with txt = NULL (or auto_txt = TRUE, in addition to 'txt'), the columns of 'x' that
#' hold text but never a number (in all lines, or in the lines with two or more numbers). Returns 'nf' (number of
#' fields of rows of numbers, else 0), 'nfld' (number of fields of every line), 'ne' (number of trailing empty
#' fields), 'emp' (lines of two or more fields that are all empty or missing), 'nbad' (number of text fields; a
#' header has at least one), 'nnum' (number of numbers), 'txt', and the values 'v' with their line 'grp' and column
#' 'col'.
#' @noRd
.delim_parse <- function(x, sep, dec, txt = NULL, auto_txt = is.null(txt)) {
  fl <- .delim_split(x, sep)
  nf <- lengths(fl)
  f <- unlist(fl, use.names = FALSE)
  if(any(grepl("\"", x, fixed = TRUE))) f <- gsub("\"", "", f, fixed = TRUE)
  v <- suppressWarnings(as.numeric(if(dec == ",") sub(",", ".", f, fixed = TRUE) else f))   #as.numeric() ignores blanks
  n <- length(x)
  grp <- rep.int(seq_len(n), nf)
  col <- sequence(nf)
  isn <- !is.na(v)
  v[!isn] <- NA
  bad <- !isn
  if(any(bad)) bad[bad] <- !trimws(f[bad]) %in% .delim_na
  if(auto_txt && any(bad)) {
    #Columns that hold text but never a number, either in all lines or in the lines of data (two or more numbers),
    #so that a number in a metadata or footer line (e.g. 'Injection Volume;10;uL') does not hide a column of text
    dl <- (tabulate(grp[isn], n) >= 2L)[grp]
    tc <- union(setdiff(unique(col[bad]), unique(col[isn])), setdiff(unique(col[bad & dl]), unique(col[isn & dl])))
    #With sep = ",", decimal-comma numbers split at their commas leave "text" such as "5\tBB\t1047" or "00;;1"
    #(decimals, separator, ..., integer part of the next number): a column where most text in the lines of data
    #looks like this is not a column of text. A line whose numbers have a decimal point (e.g. '1.5,1099.749,2 of 3')
    #or that has quotes was not split at decimal commas: its text (e.g. '01 Mar 2024', '2 of 3') does not count
    k <- if(sep == "," && length(tc)) which(bad & dl & col %in% tc) else integer(0)
    if(length(k)) {
      pt <- tabulate(grp[isn & grepl(".", f, fixed = TRUE)], n) > 0
      fm <- tapply(grepl("^\\s*[0-9]+[\t; ].*[0-9]\\s*$", f[k]) & !pt[grp[k]] & !grepl("\"", x[grp[k]], fixed = TRUE),
                   col[k], mean)
      tc <- setdiff(tc, as.integer(names(fm)[fm > 0.5]))
    }
    txt <- union(txt, tc)
  }
  txt <- as.integer(txt)
  if(length(txt)) {
    it <- col %in% txt
    v[it] <- NA; isn[it] <- FALSE; bad[it] <- FALSE
  }
  nnum <- tabulate(grp[isn], n)
  nbad <- tabulate(grp[bad], n)
  last <- integer(n)
  k <- which(isn | bad)
  last[grp[k]] <- col[k]   #position of the last non-empty field (fields are in order, so the last assignment wins)
  list(nf = ifelse(nf >= 2 & nnum >= 1 & nbad == 0, nf, 0L), nfld = nf, ne = nf - last,
       emp = nf >= 2 & nnum == 0 & nbad == 0, nbad = nbad, nnum = nnum, txt = txt, v = v, grp = grp, col = col)
}

#' Rows of numbers that fit a block of k columns: k fields, or more fields of which those after the k-th are empty
#' (trailing separators)
#' @noRd
.delim_fits <- function(p, k) p$nf >= k & p$nf - p$ne <= k

#' Rows that do not end a block of k columns: rows of numbers that fit it, and rows of k or more fields that are all
#' empty or missing (a missing data point; such rows are kept only between rows of numbers)
#' @noRd
.delim_cont <- function(p, k) .delim_fits(p, k) | (p$emp & p$nfld >= k)

#' Longest block of rows of numbers that fit the same number of columns (ties: more columns). A block starts and
#' ends with a row of numbers; rows that are all empty or missing may lie between them
#' @noRd
.delim_run <- function(p) {
  best <- list(len = 0, start = NA_integer_, nf = 0)
  for(k in sort(unique(p$nf[p$nf > 0]), decreasing = TRUE)) {
    d <- which(.delim_fits(p, k))
    g <- cumsum(!.delim_cont(p, k))[d]   #rows of numbers with the same 'g' have no breaking row between them
    s <- d[!duplicated(g)]
    e <- d[!duplicated(g, fromLast = TRUE)]
    j <- which.max(e - s)
    if(e[j] - s[j] + 1 > best$len) best <- list(len = e[j] - s[j] + 1, start = s[j], nf = k)
  }
  best
}

#' Column separator and decimal mark of delimited text
#'
#' The pair giving the longest block of rows of numbers with a constant field count and at least two columns that are
#' not text, within the first 1000 non-blank lines of 'l'. Ties go to the pair with fewer text columns, then to the one
#' with more numeric columns, then to the earlier candidate (tab, ';', ',', blanks; '.' before ','). Blanks do not take
#' a tie from tab in lines with tabs if the blank split has columns of text itself (e.g. the date '01 Mar 2024' split
#' into three fields), or unless they give more columns that are not text (an empty or sparse column of a
#' tab-separated file would otherwise lose the header). 'sep' / 'dec' (NULL: all candidates) limit the candidates.
#' Returns the block (.delim_run()) with 'sep', 'dec', 'txt', 'ntxt', 'btxt' and the window 'win' (line numbers);
#' 'len' is 0 when no pair gives such a block.
#' @noRd
.delim_guess <- function(l, sep = NULL, dec = NULL) {
  nb <- which(nzchar(trimws(l)))
  win <- nb[seq_len(min(length(nb), 1000))]
  best <- list(len = 0, nf = 0, ntxt = 0)
  tabs <- any(grepl("\t", l[win], fixed = TRUE))
  for(s in if(!is.null(sep)) sep else c("\t", ";", ",", " ")) {
    for(d in if(!is.null(dec)) dec else c(".", ",")) {
      p <- .delim_parse(l[win], s, d)
      run <- .delim_run(p)
      #text columns within the data block: those with text in its rows (not, e.g., an empty column named in the header)
      bt <- if(run$len) .delim_parse(l[win[run$start + seq_len(run$len) - 1L]], s, d)$txt else integer(0)
      ntxt <- sum(bt <= run$nf)
      if(run$nf - ntxt < 2) next
      keep_tab <- s == " " && identical(best$sep, "\t") && tabs && (ntxt > 0 || run$nf - ntxt <= best$nf - best$ntxt)
      if(run$len > best$len || (run$len == best$len && !keep_tab && (ntxt < best$ntxt ||
                                                       (ntxt == best$ntxt && run$nf - ntxt > best$nf - best$ntxt)))) {
        best <- c(run, list(sep = s, dec = d, txt = p$txt, ntxt = ntxt, btxt = bt))
      }
    }
  }
  best$win <- win
  best
}

#' @noRd
.read_delim_chrom <- function(file, sep = "auto", decsep = "auto", encoding = "auto", ptable = TRUE, metadata = TRUE,
                              fix_names = TRUE, trange = NA) {
  if(!any(is.na(trange)) && length(trange) > 2) stop("The length of retention time range 'trange' must be no more than 2!")
  usr_sep <- !identical(sep, "auto")
  usr_dec <- !identical(decsep, "auto")
  if(usr_sep) {
    if(!is.character(sep) || length(sep) != 1 || !nzchar(sep)) stop("Argument 'sep' must be \"auto\" or a single column separator, e.g. \";\".")
    if(sep %in% c("\\t", "tab")) sep <- "\t"
    if(sep %in% c("\\s", "whitespace", "  ")) sep <- " "
  }
  if(usr_dec && !(is.character(decsep) && length(decsep) == 1 && decsep %in% c(".", ","))) {
    stop("Argument 'decsep' must be \"auto\", \".\" or \",\".")
  }
  l <- .read_text_lines(file, encoding = encoding)
  nb <- which(nzchar(trimws(l)))
  if(length(nb) < 2) stop("'", basename(file), "' does not contain enough lines of data.")

  best <- .delim_guess(l, if(usr_sep) sep, if(usr_dec) decsep)
  win <- best$win
  if(best$len < 2) {
    stop("Could not find a block of rows with two or more numeric columns (time and signal) in '", basename(file),
         "'. If this is a delimited text file, give its column separator and decimal mark, ",
         "e.g. read_chrom(file, sep = \";\", decsep = \",\").")
  }
  sep <- best$sep; dec <- best$dec
  #Rows of numbers outside the block, which are reported. With columns of text ignored, a metadata or footer line
  #such as 'Points,21' or 'Total area;12345.6;mAU*s' would look like one: then a row counts only if it has two or
  #more numbers or fits the data block
  numrow <- function(p) if(length(p$txt)) p$nf > 0 & (p$nnum >= 2L | .delim_fits(p, best$nf)) else p$nf > 0

  #Data block: from the start of the longest run to the first row that breaks the pattern.
  #Fast path: data.table::fread() when all remaining lines form one clean numeric block. Any fread() warning
  #(e.g. a text footer) is muffled and noted, so that fread() finishes and cleans up; the block is then read by the
  #line-based parser instead (so read_chrom() never stops with a warning turned into an error)
  rest <- nb[nb >= win[best$start]]
  df <- NULL
  if(sep != dec) {
    fw <- FALSE
    d <- tryCatch(withCallingHandlers(
      data.table::fread(text = l[rest], sep = sep, dec = dec, header = FALSE, skip = 0, quote = "\"", fill = FALSE,
                        na.strings = .delim_na, integer64 = "double", blank.lines.skip = TRUE, showProgress = FALSE,
                        data.table = FALSE),
      warning = function(w) { fw <<- TRUE; invokeRestart("muffleWarning") }), error = function(e) NULL)
    if(fw) d <- NULL
    if(!is.null(d) && nrow(d) == length(rest) && ncol(d) == best$nf &&
       all(vapply(d, function(z) is.numeric(z) || all(is.na(z)), logical(1)))) {
      df <- as.data.frame(lapply(d, function(z) { z <- as.numeric(z); z[is.nan(z)] <- NA; z }))   #"NaN": NA, as below
      if(length(best$txt)) df[intersect(best$txt, seq_along(df))] <- NA_real_
    }
  }
  if(is.null(df)) {
    p <- .delim_parse(l[rest], sep, dec, txt = best$txt, auto_txt = TRUE)
    brk <- which(!.delim_cont(p, best$nf))
    nrow_blk <- if(length(brk)) brk[1] - 1L else length(rest)
    nrow_blk <- max(which(.delim_fits(p, best$nf)[seq_len(nrow_blk)]))   #the block ends with a row of numbers
    if(nrow_blk < length(rest) && any(numrow(p)[(nrow_blk + 1):length(rest)])) {
      warning("Only the first block of numeric rows in '", basename(file), "' (", nrow_blk, " rows) was read; ",
              "rows after line ", rest[nrow_blk], " were ignored.", call. = FALSE)
    }
    v <- p$v[p$grp <= nrow_blk & p$col <= best$nf]   #fields after the last column are empty (trailing separators)
    df <- as.data.frame(matrix(v, ncol = best$nf, byrow = TRUE))
  }
  #Rows after the last row of numbers that are all empty or missing are not data
  nfull <- rowSums(!is.na(df))
  if(!nfull[nrow(df)]) df <- df[seq_len(max(which(nfull > 0))), , drop = FALSE]
  #Header: the last non-blank line before the data block that is not all empty, if it holds text (same number of
  #fields as the data rows, apart from trailing empty columns), else a metadata line. Rows of numbers before the
  #block are reported
  hdr <- NULL
  prev <- nb[nb < win[best$start]]
  if(length(prev)) {
    pp <- .delim_parse(l[prev], sep, dec, txt = best$txt)
    hl <- max(c(0L, which(!pp$emp)))
    h <- if(hl) trimws(gsub("\"", "", .delim_split(l[prev[hl]], sep)[[1]], fixed = TRUE)) else character(0)
    #A real header never names a column of text with a number, but a metadata line ('Injection Volume\t10\tuL')
    #may put its value there: such a line is not a header
    hnum <- !is.na(suppressWarnings(as.numeric(if(dec == ",") sub(",", ".", h, fixed = TRUE) else h)))
    hmeta <- any(hnum[intersect(best$txt, seq_along(h))])
    #header names past the data block: of trailing empty columns, or of columns of text in the data rows (e.g.
    #sparse flags in a blank-separated file)
    while(length(h) > ncol(df) && (!nzchar(h[length(h)]) || length(h) %in% best$btxt)) h <- h[-length(h)]
    fits <- length(h) == ncol(df) ||
      (length(h) >= 2 && length(h) < ncol(df) && all(is.na(as.matrix(df[, (length(h) + 1):ncol(df)]))))
    if(length(h) >= 2 && fits && pp$nbad[hl] > 0 && !hmeta) hdr <- h
    pre <- numrow(pp)
    if(any(pre)) {
      warning(sum(pre), " row(s) of numbers before line ", win[best$start], " of '", basename(file),
              "' were ignored: only the longest block of numeric rows was read.", call. = FALSE)
    }
  }
  if(!is.null(hdr)) {
    if(length(hdr) < ncol(df)) hdr <- c(hdr, paste0("V", (length(hdr) + 1):ncol(df)))
    colnames(df) <- hdr
  }
  df <- df[, vapply(df, function(x) !all(is.na(x)), logical(1)), drop = FALSE]
  if(ncol(df) < 2) stop("Could not find at least two numeric columns (time and signal) in '", basename(file), "'.")
  if(is.null(hdr)) colnames(df) <- c("R.Time", paste0("Intensity", if(ncol(df) > 2) seq_len(ncol(df) - 1)))
  if(any(diff(df[, 1]) < 0, na.rm = TRUE)) {
    warning("The first column of '", basename(file), "' (taken as the retention time) is not increasing. ",
            "Check the column separator and decimal mark (arguments 'sep' and 'decsep').", call. = FALSE)
  }
  if(!all(is.na(trange))) {
    tr <- .tr_lim(trange)  #(a missing limit leaves that side open)
    df <- df[!is.na(df[, 1]) & df[, 1] >= tr[1] & df[, 1] <= tr[2], , drop = FALSE]
  }
  rownames(df) <- NULL
  if(fix_names) colnames(df) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(df), unique = TRUE)))
  pk <- if(ptable) "No peak table was found." else "The peak table was not retrieved."
  list(metadata = if(metadata) list("Data File Name" = basename(file)) else "Metadata was not retrieved.",
       chromatogram = list(Chromatogram = df), ptable = pk, simtable = "MS Similarity Table was not retrieved.",
       pnames = pk, pcas = "Peak CAS numbers were not retrieved.")
}

#--- Format detection -------------------------------------------------------------

#' @title Detect the format of a chromatography data file
#'
#' @description Determines the format of a chromatography data file from its contents (and, where needed,
#' its extension). Used by \code{\link{read_chrom}}. Text files may be ANSI, UTF-8 or UTF-16 (Unicode) encoded.
#'
#' @details Shimadzu binary files (OLE2 compound files) and netCDF files are recognised from their contents,
#' whatever their extension; Shimadzu ASCII exports from their section headers (e.g. \code{[Header]}). Other text
#' files with a \code{.txt}, \code{.csv}, \code{.tsv}, \code{.dat}, \code{.asc} or \code{.xy} extension are
#' reported as \code{"delim"} (delimited text). Formats read through \pkg{chromConverter} are recognised by their
#' extension (\code{.ch}, \code{.uv}, \code{.ms}, \code{.dx}, \code{.mzml}, \code{.mzxml}, \code{.arw}, \code{.sms})
#' or, for folders, by \code{.D} / \code{.raw}.
#'
#' @param file The \code{character} path to a file (or an Agilent \code{.D} / Waters \code{.raw} folder).
#'
#' @return A \code{character} string: one of \code{"shimadzu_bin"}, \code{"shimadzu_ascii"}, \code{"andi"},
#' \code{"delim"}, a \pkg{chromConverter} format name (e.g. \code{"chemstation_ch"}, \code{"agilent_d"},
#' \code{"waters_arw"}, \code{"waters_raw"}, \code{"mzml"}), or \code{NA} if the format is not recognised.
#' CDF-5 (64-bit-data netCDF) files, whatever their extension, and netCDF-4/HDF5 files with a \code{.cdf},
#' \code{.nc}, \code{.netcdf}, \code{.nc4} or \code{.cdf4} extension are also reported as \code{"andi"}, so that
#' \code{\link{read_andi}} explains why they cannot be read.
#'
#' @seealso \code{\link{read_chrom}}
#'
#' @examples
#' chrom_format(system.file("extdata", "synthetic_andi.cdf", package = "lcqc"))   #"andi"
#' chrom_format(system.file("extdata", "synthetic_delim.csv", package = "lcqc"))  #"delim"
#' chrom_format(system.file("extdata", "exlc_shim1.txt", package = "lcqc"))       #"shimadzu_ascii"
#'
#' @export
chrom_format <- function(file) {
  if(length(file) != 1 || !file.exists(file)) stop("The specified file path does not exist... Check the 'file' argument!")
  ext <- tolower(tools::file_ext(sub("[/\\\\]+$", "", file)))
  if(dir.exists(file)) {
    return(switch(ext, d = "agilent_d", raw = "waters_raw", NA_character_))
  }
  if(.is_cfb(file)) return("shimadzu_bin")
  nc <- .nc_signature(file)
  if(!is.na(nc) && (nc %in% c("classic", "cdf5") || ext %in% c("cdf", "nc", "netcdf", "nc4", "cdf4"))) return("andi")
  head <- tryCatch(readBin(file, "raw", n = 4096), error = function(e) raw(0))
  if(!length(head)) return(NA_character_)
  #Binary formats recognised by extension (delegated to chromConverter)
  if(ext %in% c("ch", "uv", "ms", "dx", "mzml", "mzxml", "arw", "sms")) {
    return(switch(ext, ch = "chemstation_ch", uv = "chemstation_uv", ms = "chemstation_ms", dx = "agilent_dx",
                  mzml = "mzml", mzxml = "mzxml", arw = "waters_arw", sms = "varian_sms"))
  }
  #Text: decode UTF-16 (Unicode) text before looking at its contents
  enc <- .bom_encoding(head)
  if(enc %in% c("UTF-16LE", "UTF-16BE")) {
    h <- head
    if(identical(h[1:2], as.raw(c(0xFF, 0xFE))) || identical(h[1:2], as.raw(c(0xFE, 0xFF)))) h <- h[-(1:2)]
    if(length(h) %% 2) h <- h[-length(h)]
    txt <- iconv(list(h), enc, "UTF-8", sub = "?")
    if(is.na(txt) || grepl("[\001-\010\016-\037]", txt, useBytes = TRUE)) return(NA_character_)
  } else {
    if(any(head == as.raw(0))) return(NA_character_)
    txt <- rawToChar(head)
    Encoding(txt) <- "latin1"
  }
  if(grepl("\\[Header\\]|\\[MS Chromatogram\\]|\\[Chromatogram|\\[PDA Multi Chromatogram|\\[LC Chromatogram", txt, useBytes = TRUE)) {
    return("shimadzu_ascii")
  }
  if(ext %in% c("txt", "csv", "tsv", "dat", "asc", "xy")) return("delim")
  NA_character_
}

#' @noRd
.shim_ascii_mode <- function(file) {
  l <- .read_text_lines(file, n = 60L)   #(decodes UTF-16 exports)
  if(any(grepl("\\[MS Chromatogram\\]|\\[MC Peak Table\\]|\\.qgd", l, ignore.case = TRUE, useBytes = TRUE))) return("gcms")
  if(any(grepl("\\[PDA|\\[LC Chromatogram|\\.lcd", l, ignore.case = TRUE, useBytes = TRUE))) return("lc")
  "fid"
}

#--- Delegation to chromConverter (R-native parsers only) -------------------------

#' chromConverter formats that its R-native parsers read (no Python, Java or other external software).
#' Shimadzu and netCDF (ANDI) formats are read natively by lcqc instead (chromConverter needs Python for the
#' Shimadzu binary formats).
#' @noRd
.cc_native_formats <- c("agilent_d", "agilent_dx", "asm", "chemstation_csv", "chemstation_ch", "chemstation_fid",
                        "chemstation_uv", "chromeleon_uv", "chemstation_2", "chemstation_ms", "chemstation_30",
                        "chemstation_31", "chemstation_130", "chemstation_131", "openlab_131", "chemstation_179",
                        "chemstation_81", "chemstation_181", "mzml", "mzxml", "mdf", "varian_sms", "waters_arw",
                        "waters_raw")

#' chromConverter formats that need Python (aston, rainbow), OpenChrom (Java), ThermoRawFileParser or entab
#' @noRd
.cc_external_formats <- c("thermoraw", "masshunter_dad", "msd", "csd", "wsd", "other", "chemstation", "chemstation_mwd")

#' Peak table of an Agilent Report.TXT (as read by chromConverter) in the lcqc layout
#' @noRd
.cc_ptable <- function(x, trange = NA) {
  cn <- tolower(colnames(x))
  col <- function(nms) { j <- match(TRUE, cn %in% nms); if(is.na(j)) rep(NA_real_, nrow(x)) else suppressWarnings(as.numeric(x[[j]])) }
  rt <- col(c("rt", "retention_time", "ret.time", "rtime"))
  if(!nrow(x) || all(is.na(rt))) return(NULL)
  area <- col("area"); ht <- col("height")
  st <- col(c("start", "rt_start", "itime")); en <- col(c("end", "rt_end", "ftime"))
  j <- match(TRUE, cn %in% c("name", "compound", "peak_name"))
  nm <- if(is.na(j)) rep(NA_character_, nrow(x)) else as.character(x[[j]])
  pt <- data.frame(Peak = seq_len(nrow(x)), RTime = rt, ITime = st, FTime = en, Area = area, Height = ht,
                   AH = area / ht, Name = nm, Area_Percent = area / sum(area, na.rm = TRUE) * 100, stringsAsFactors = FALSE)
  if(!all(is.na(trange))) {
    tr <- .tr_lim(trange)  #(a missing limit leaves that side open)
    pt <- pt[!is.na(pt$RTime) & pt$RTime >= tr[1] & pt$RTime <= tr[2], , drop = FALSE]
    pt$Area_Percent <- pt$Area / sum(pt$Area, na.rm = TRUE) * 100
  }
  rownames(pt) <- NULL
  pt
}

#' @noRd
.read_chromconverter <- function(file, format, ptable = TRUE, metadata = TRUE, fix_names = TRUE, trange = NA) {
  if(format %in% .cc_external_formats || !format %in% .cc_native_formats) {
    stop("lcqc cannot read '", format, "' files: chromConverter reads this format only with Python, Java or other ",
         "external software, which lcqc does not use. Export the data from the instrument software as ANDI/AIA (.cdf) ",
         "or as delimited text (.csv/.txt) instead.", call. = FALSE)
  }
  if(!requireNamespace("chromConverter", quietly = TRUE)) {
    stop("Reading '", format, "' files requires the 'chromConverter' package. Install it with ",
         "install.packages('chromConverter'), or export the data from the instrument software as ",
         "ANDI/AIA (.cdf) or CSV.", call. = FALSE)
  }
  dep <- switch(format, mzml = , mzxml = "RaMS", NULL)
  if(!is.null(dep) && !requireNamespace(dep, quietly = TRUE)) {
    stop("Reading '", format, "' files requires the '", dep, "' package. Install it with install.packages('", dep, "').", call. = FALSE)
  }
  if(!any(is.na(trange)) && length(trange) > 2) stop("The length of retention time range 'trange' must be no more than 2!")
  #Agilent GC-MS .D folders hold DATA.MS and no .ch/.uv detector files: read the TIC from DATA.MS
  if(format == "agilent_d" && dir.exists(file) &&
     !length(list.files(file, pattern = "\\.(ch|uv)$", ignore.case = TRUE))) {
    ms <- list.files(file, pattern = "\\.ms$", ignore.case = TRUE, full.names = TRUE)
    if(length(ms)) {
      out <- .read_chromconverter(ms[1], "chemstation_ms", ptable = ptable, metadata = metadata,
                                  fix_names = fix_names, trange = trange)
      if(is.list(out$metadata)) out$metadata[["Data File Name"]] <- file.path(basename(sub("[/\\\\]+$", "", file)), basename(ms[1]))
      return(out)
    }
  }

  #parser = "chromconverter" selects the R-native parsers and stops chromConverter from probing for (and
  #provisioning) Python through reticulate
  args <- list(file, format_in = format, parser = "chromconverter", format_out = "matrix", data_format = "wide",
               read_metadata = TRUE, progress_bar = FALSE)
  if(format %in% c("mzml", "mzxml", "chemstation_ms", "varian_sms")) args$what <- c("TIC", "BPC")
  wmsg <- character(0)
  dat <- withCallingHandlers(
    do.call(chromConverter::read_chroms, args),
    warning = function(w) { wmsg <<- c(wmsg, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) if(grepl("could not be interpreted", conditionMessage(m), fixed = TRUE)) invokeRestart("muffleMessage"))
  fail <- function() {
    det <- trimws(gsub("\\s+", " ", sub("^Error in [^:]*: *", "", wmsg)))
    stop("No chromatograms could be read from '", basename(sub("[/\\\\]+$", "", file)), "' (format '", format, "') by chromConverter",
         if(length(det)) paste0(": ", paste(unique(det), collapse = "; ")) else
           ". The file may be empty, corrupt or of an unsupported version",
         if(format == "agilent_d") ". Agilent .D folders are read from their .ch/.uv detector files (or DATA.MS)" else "",
         ".", call. = FALSE)
  }
  if(!length(dat)) fail()

  #Collect every chromatogram (matrix/data.frame) in the nested result; route Report.TXT peak tables to 'ptable'
  leaves <- list(); praw <- list()
  walk <- function(x, nm) {
    if(is.matrix(x) || is.data.frame(x)) { leaves[[length(leaves) + 1]] <<- list(x = x, nm = nm); return(invisible()) }
    if(!is.list(x) || !length(x)) return(invisible())
    nms <- names(x)
    if(is.null(nms)) nms <- rep("", length(x))
    for(i in seq_along(x)) {
      ni <- nms[i]
      if(identical(ni, "peak_table")) {
        pk <- if(is.data.frame(x[[i]])) list(x[[i]]) else x[[i]]
        pn <- names(pk)
        if(is.null(pn)) pn <- paste0("Signal ", seq_along(pk))
        for(j in seq_along(pk)) if(is.data.frame(pk[[j]])) praw[[length(praw) + 1]] <<- list(x = pk[[j]], nm = pn[j])
        next
      }
      if(identical(ni, "metadata")) next
      lab <- if(nzchar(ni)) ni else if(length(x) > 1) paste0(nm, i) else nm
      if(identical(ni, "chroms") && is.matrix(x[[i]])) {
        sf <- attr(x[[i]], "source_file")
        if(length(sf) && !is.na(sf[1]) && nzchar(sf[1])) lab <- sub("\\.[^.]*$", "", basename(sf[1]))
      }
      walk(x[[i]], lab)
    }
  }
  top <- if(is.list(dat) && !is.data.frame(dat) && length(dat) == 1) dat[[1]] else dat
  topname <- "Detector1"
  if(format == "agilent_d" && is.matrix(top)) {
    #A .D folder with a single signal: name it after its detector file (e.g. 'DAD1A'), as for several signals
    sf <- attr(top, "source_file")
    if(length(sf) && !is.na(sf[1]) && nzchar(sf[1])) topname <- sub("\\.[^.]*$", "", basename(sf[1]))
  }
  walk(if(is.matrix(top) || is.data.frame(top)) list(top) else top, topname)

  skip_cols <- c("rt", "time", "retention_time", "retention time", "mz", "lambda", "wavelength", "premz", "fragmz",
                 "voltage", "scan", "scan_number", "ms_level", "mslevel", "polarity", "filename")
  chromlst <- list(); meta_src <- NULL
  for(lf in leaves) {
    m <- lf$x; nm <- lf$nm
    if(!NROW(m) || !NCOL(m)) next
    if(is.data.frame(m) && any(vapply(m, is.list, logical(1)))) next
    cn <- colnames(m)
    if(is.null(cn)) cn <- paste0("Ch", seq_len(ncol(m)))
    lc <- tolower(cn)
    col <- function(j) if(is.data.frame(m)) m[[j]] else m[, j]
    isnum <- vapply(seq_along(cn), function(j) is.numeric(col(j)), logical(1))
    rtc <- match(TRUE, lc %in% c("rt", "time", "retention_time", "retention time"))
    if(!is.na(rtc)) {
      #Long format: an 'rt' column (TIC/BPC of MS formats); repeated times mean spectra (MS1/DAD), not a chromatogram
      rt <- suppressWarnings(as.numeric(col(rtc)))
      if(all(is.na(rt)) || anyDuplicated(rt[!is.na(rt)])) next
      sig <- which(!lc %in% skip_cols & isnum)
    } else {
      #Wide format: retention times in the row names
      rn <- rownames(m)
      rt <- suppressWarnings(as.numeric(rn))
      if(is.null(rn) || all(is.na(rt))) next
      if(identical(rn, as.character(seq_len(nrow(m)))) && !identical(attr(m, "data_format"), "wide")) next
      sig <- which(isnum)
    }
    if(!length(sig)) next
    tu <- tolower(paste(attr(m, "time_unit"), collapse = " "))
    if(grepl("^ms$|milli", tu)) rt <- rt / 60000 else if(grepl("^s$|^sec", tu)) rt <- rt / 60
    if(is.null(meta_src)) meta_src <- m
    for(j in sig) {
      lab <- if(length(sig) == 1) nm else paste(nm, cn[j])
      df <- stats::setNames(data.frame(rt, as.numeric(col(j))), c("R.Time", paste0("Intensity (", cn[j], ")")))
      if(!all(is.na(trange))) {
        tr <- .tr_lim(trange)  #(a missing limit leaves that side open)
        df <- df[df[, 1] >= tr[1] & df[, 1] <= tr[2], , drop = FALSE]
      }
      rownames(df) <- NULL
      if(fix_names) colnames(df) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(df))))
      chromlst[[make.unique(c(names(chromlst), lab))[length(chromlst) + 1]]] <- df
    }
  }
  if(!length(chromlst)) fail()
  chromlst <- chromlst[order(!grepl("^TIC", names(chromlst)))]   #TIC first for MS formats (stable otherwise)
  for(w in unique(wmsg)) warning(w, call. = FALSE)

  meta <- if(metadata) {
    a <- attributes(meta_src)
    a <- a[!names(a) %in% c("dim", "dimnames", "names", "row.names", "class", ".internal.selfref", "index", "sorted")]
    a <- lapply(a, function(v) paste(format(v), collapse = ", "))
    c(list("Data File Name" = basename(sub("[/\\\\]+$", "", file))), a)
  } else "Metadata was not retrieved."
  peak_tab <- peak_names <- if(ptable) "No peak table was found." else "The peak table was not retrieved."
  if(ptable && length(praw)) {
    pts <- list()
    for(p in praw) {
      pt <- tryCatch(.cc_ptable(p$x, trange), error = function(e) NULL)
      if(!is.null(pt)) pts[[paste0("Peak Table(", p$nm, ")")]] <- pt
    }
    if(length(pts)) {
      peak_tab <- pts
      peak_names <- pts[[length(pts)]]$Name
    }
  }
  list(metadata = meta, chromatogram = chromlst, ptable = peak_tab,
       simtable = "MS Similarity Table was not retrieved.", pnames = peak_names,
       pcas = "Peak CAS numbers were not retrieved.")
}

#--- Universal reader ------------------------------------------------------------

#' @title Read a chromatogram file of any supported format
#'
#' @description Detects the format of a chromatography data file and reads it into the list structure used
#' throughout \pkg{lcqc} (see \code{\link{read_shim}}). Supported formats:
#' \itemize{
#'   \item \strong{Shimadzu binary} files (\code{.lcd}, \code{.gcd}, \code{.qgd}): read natively via
#'   \code{\link{read_shim_bin}}.
#'   \item \strong{Shimadzu ASCII} exports (\code{.txt}): read via \code{\link{read_shim}}; the mode (LC, GC, GC-MS)
#'   is detected automatically.
#'   \item \strong{ANDI/AIA netCDF} (\code{.cdf}): the vendor-neutral export format of most chromatography data
#'   systems; read natively via \code{\link{read_andi}}. ANDI-MS (mass spectrometry) exports of GC-MS data systems
#'   give the TIC (and, with \code{mz}, extracted-ion chromatograms).
#'   \item \strong{Delimited text} (\code{.csv}, \code{.txt}, \code{.tsv}, \code{.dat}, \code{.asc}, \code{.xy}): two or
#'   more numeric columns, the first being retention time (in minutes). The column separator (tab, \code{;}, \code{,}
#'   or blanks), the decimal mark (\code{.} or \code{,}), header and metadata lines and the text encoding (ANSI, UTF-8
#'   or UTF-16) are detected automatically; use \code{sep}, \code{decsep} and \code{encoding} to set them explicitly.
#'   The longest block of rows of numbers is read; empty cells and missing-value tokens (e.g. \code{NA}, \code{-}) are
#'   read as \code{NA}, columns of text (e.g. flags or labels) are dropped, and text after the data (a footer) is
#'   ignored. A column is taken as text when, in the first 1000 lines, it holds text but never a number in the rows
#'   of data (lines with two or more numbers; numbers in header, metadata or footer lines do not count). A column
#'   that mixes numbers and text in the rows of data (e.g. peak numbers and codes) is not, and its rows with text
#'   end the block that is read. In a comma-separated file, text that looks like pieces of numbers with decimal
#'   commas (e.g. \code{5;BB;1047}) is not taken as a column of text in rows without decimal points or quotes.
#'   A warning is given when other rows of numbers (before or after the block) are not read.
#'   \item \strong{Other vendor formats} (Agilent ChemStation/OpenLab \code{.ch}, \code{.uv}, \code{.MS}, \code{.D} folders,
#'   \code{.dx}; Waters \code{.arw} and \code{.raw}; mzML/mzXML; Varian \code{.sms}): read through the R-native parsers
#'   of the \pkg{chromConverter} package, if installed (mzML/mzXML also need \pkg{RaMS}). Python is never used:
#'   formats that \pkg{chromConverter} can only read with Python or other external software (e.g. Thermo
#'   \code{.raw}) give an error.
#' }
#'
#' @param file The \code{character} path to a chromatography data file (or an Agilent \code{.D} / Waters \code{.raw} folder).
#' @param format Either \code{"auto"} (default; see \code{\link{chrom_format}}) or a format name returned by
#' \code{\link{chrom_format}} (or another R-native \pkg{chromConverter} format name, e.g. \code{"chemstation_csv"}).
#' @param ... Further \strong{named} arguments passed to the format-specific reader: \code{\link{read_shim}}
#' (Shimadzu ASCII), \code{\link{read_shim_bin}} (Shimadzu binary, e.g. \code{wavelengths} or \code{mz}),
#' \code{\link{read_andi}} (e.g. \code{mz}, \code{encoding}), or, for delimited text, \code{sep} (column separator),
#' \code{decsep} (decimal mark, \code{"."} or \code{","}) and \code{encoding} (e.g. \code{"CP1254"}).
#' Arguments \code{ptable}, \code{metadata}, \code{fix_names} and \code{trange} are understood by all readers.
#' Names may be abbreviated as in a direct call to the reader (e.g. \code{dec} for \code{decsep}).
#' Arguments that apply only to other formats are ignored with a message, so that one call can be used for
#' files of different formats; arguments that no reader knows (e.g. misspelled names) are ignored with a warning.
#'
#' @return A named \code{list} with elements \code{metadata}, \code{chromatogram}, \code{ptable}, \code{simtable},
#' \code{pnames}, and \code{pcas}, as returned by \code{\link{read_shim}}. The detected format is stored in
#' attribute \code{"format"}.
#'
#' @seealso \code{\link{read_shim}}, \code{\link{read_shim_bin}}, \code{\link{read_andi}}, \code{\link{chrom_format}}
#'
#' @examples
#' #ANDI/AIA netCDF export (a small synthetic file)
#' x <- read_chrom(system.file("extdata", "synthetic_andi.cdf", package = "lcqc"))
#' attr(x, "format")
#' names(x$chromatogram)
#' x$ptable[[1]]
#'
#' #Delimited text: metadata lines, ';' separator, decimal comma and a footer
#' #are detected automatically
#' y <- read_chrom(system.file("extdata", "synthetic_delim.csv", package = "lcqc"))
#' head(y$chromatogram[[1]])
#'
#' #Shimadzu LabSolutions ASCII export (LC mode detected from the file)
#' z <- read_chrom(system.file("extdata", "exlc_shim1.txt", package = "lcqc"), ptable = FALSE)
#' names(z$chromatogram)
#'
#' \dontrun{
#' x <- read_chrom("sample.lcd")    #Shimadzu HPLC (binary)
#' #separator and decimal mark given explicitly
#' x <- read_chrom("sample.csv", sep = ";", decsep = ",")
#' }
#'
#' @export
read_chrom <- function(file, format = "auto", ...) {
  if(length(file) != 1 || !file.exists(file)) stop("The specified file path does not exist... Check the 'file' argument!")
  if(!is.character(format) || length(format) != 1) stop("Argument 'format' must be a single character string.")
  if(identical(format, "auto")) format <- chrom_format(file)
  if(is.na(format)) {
    stop("The format of '", basename(file), "' was not recognised. Supported: Shimadzu (.lcd, .gcd, .qgd, ASCII .txt), ",
         "ANDI/AIA netCDF classic (.cdf), delimited text files of numbers (.csv/.txt/.tsv/.dat/.asc/.xy), and (with package ",
         "'chromConverter') Agilent, Waters, mzML and Varian files. For a delimited text file with another extension, ",
         "use read_chrom(file, format = \"delim\").")
  }
  #Shimadzu and netCDF formats under their chromConverter names are read natively
  alias <- c(shimadzu_lcd = "shimadzu_bin", shimadzu_gcd = "shimadzu_bin", shimadzu_qgd = "shimadzu_bin",
             shimadzu_fid = "shimadzu_ascii", shimadzu_dad = "shimadzu_ascii", cdf = "andi")
  if(format %in% names(alias)) format <- unname(alias[format])
  lcqc_formats <- c("shimadzu_bin", "shimadzu_ascii", "andi", "delim")
  if(!format %in% c(lcqc_formats, .cc_native_formats, .cc_external_formats)) {
    stop("Unknown format '", format, "'. Use \"auto\" or one of: ", paste(c(lcqc_formats, .cc_native_formats), collapse = ", "), ".")
  }

  #Arguments: must be named; resolve abbreviations; warn about names no reader knows
  args <- list(...)
  if(length(args) && (is.null(names(args)) || any(is.na(names(args)) | !nzchar(names(args))))) {
    stop("All arguments passed to read_chrom() through '...' must be named (e.g. ptable = FALSE).", call. = FALSE)
  }
  fun <- switch(format, shimadzu_bin = read_shim_bin, shimadzu_ascii = read_shim, andi = read_andi,
                delim = .read_delim_chrom, .read_chromconverter)
  fnames <- function(f) setdiff(names(formals(f)), c("...", "file", "format"))
  own <- fnames(fun)
  known <- unique(unlist(lapply(list(read_shim_bin, read_shim, read_andi, .read_delim_chrom, .read_chromconverter), fnames)))
  if(length(args)) {
    res <- vapply(names(args), function(a) {
      if(a %in% known) return(a)
      p <- pmatch(a, own)
      if(!is.na(p)) return(own[p])
      p <- pmatch(a, known)
      if(!is.na(p)) known[p] else NA_character_
    }, character(1), USE.NAMES = FALSE)
    unknown <- names(args)[is.na(res)]
    if(length(unknown)) {
      warning("Argument(s) not recognised by any lcqc reader were ignored: ", paste0("'", unknown, "'", collapse = ", "),
              ". Check their spelling (see ?read_chrom).", call. = FALSE)
    }
    args <- args[!is.na(res)]
    names(args) <- res[!is.na(res)]
    if(anyDuplicated(names(args))) {
      stop("Argument(s) ", paste0("'", unique(names(args)[duplicated(names(args))]), "'", collapse = ", "),
           " were given more than once (possibly through abbreviated names).", call. = FALSE)
    }
    na <- setdiff(names(args), own)
    if(length(na)) message("Argument(s) ", paste0("'", na, "'", collapse = ", "), " do not apply to '", format,
                           "' files and were ignored.")
    args <- args[names(args) %in% own]
  }

  out <- switch(format,
                shimadzu_bin = do.call(read_shim_bin, c(list(file = file), args)),
                shimadzu_ascii = {
                  #read_shim() converts UTF-16 (Unicode) exports itself, checks the user's own file for damage and
                  #names it in its messages
                  if(is.null(args$mode)) args$mode <- .shim_ascii_mode(file)
                  do.call(read_shim, c(list(file = file), args))
                },
                andi = do.call(read_andi, c(list(file = file), args)),
                delim = do.call(.read_delim_chrom, c(list(file = file), args)),
                do.call(.read_chromconverter, c(list(file = file, format = format), args)))
  attr(out, "format") <- format
  out
}
