#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#NETCDF CLASSIC WRITER AND ANDI/AIA CHROMATOGRAPHY FILES (Phase 6 part 2,
#design/phase6_trending_exports_testmixes_spec.md 3.2): a pure-R writer of netCDF classic files (CDF-1, or CDF-2 with
#64-bit offsets; fixed-size variables only, no UNLIMITED dimension) and lcqc_write_andi(), which writes a chromatogram
#and its peak table as an ANDI chromatography file (ASTM E1947) that read_andi() and other data systems read.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The netCDF default fill value of a float (NC_FILL_FLOAT; read_andi() reads it as NA).
.nc_fill_float <- 9.969209968386869e36

#Write a netCDF classic file. dims: a named list of dimension sizes (a size of 0 declares the UNLIMITED dimension:
#the writer leaves the record count at 0 and writes no record layout, so callers use sizes >= 1). vars: a named list of list(dims = <dimension names, slowest first>,
#type = "char"/"short"/"int"/"float"/"double", data = values (char: a character vector, or a list of raw vectors
#already in the wanted encoding), width = the string length of char data, atts = named list of attributes). Numeric
#attributes are written as doubles, except '_FillValue'/'missing_value', which take the variable's type; text
#attributes are written as UTF-8 bytes. gatts: the global attributes. version: 1 (CDF-1, classic) or 2 (CDF-2,
#64-bit offsets). Returns the path, invisibly.
.nc_write_classic <- function(path, dims, vars, gatts = list(), version = 1L) {
  version <- as.integer(version)
  if (!version %in% c(1L, 2L)) stop("'version' must be 1 (CDF-1) or 2 (CDF-2).", call. = FALSE)
  if (length(dims) && any(unlist(dims) < 0)) stop("A dimension size cannot be negative.", call. = FALSE)
  be32 <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "big")
  pad <- function(r) c(r, raw((4 - length(r) %% 4) %% 4))
  utf8 <- function(s) charToRaw(enc2utf8(as.character(s)))
  nm <- function(s) { r <- utf8(s); c(be32(length(r)), pad(r)) }
  tcode <- c(char = 2, short = 3, int = 4, float = 5, double = 6)
  num <- function(x, type) switch(type,
                                  short = writeBin(as.integer(x), raw(), size = 2, endian = "big"),
                                  int = writeBin(as.integer(x), raw(), size = 4, endian = "big"),
                                  float = writeBin(as.numeric(x), raw(), size = 4, endian = "big"),
                                  double = writeBin(as.numeric(x), raw(), size = 8, endian = "big"))
  att <- function(a, vtype = "double") {
    if (!length(a)) return(be32(c(0, 0)))
    out <- c(be32(12), be32(length(a)))
    for (k in names(a)) {
      v <- a[[k]]
      t <- if (k %in% c("_FillValue", "missing_value") && vtype != "char") vtype else "double"
      out <- c(out, nm(k), if (is.character(v)) { r <- utf8(paste(v, collapse = "")); c(be32(2), be32(length(r)), pad(r)) }
               else c(be32(tcode[[t]]), be32(length(v)), pad(num(v, t))))
    }
    out
  }
  enc <- function(v) {
    if (v$type == "char") {
      d <- if (is.list(v$data)) v$data else lapply(as.character(v$data), utf8)
      if (any(lengths(d) > v$width)) stop("A text is longer than its string dimension (", v$width, " bytes).", call. = FALSE)
      return(pad(unlist(lapply(d, function(r) c(r, raw(v$width - length(r)))))))
    }
    pad(num(v$data, v$type))
  }
  payload <- lapply(vars, enc)
  hdr <- function(begins) {
    h <- c(charToRaw("CDF"), as.raw(version), be32(0),
           if (length(dims)) c(be32(10), be32(length(dims)),
                               unlist(lapply(names(dims), function(d) c(nm(d), be32(dims[[d]]))))) else be32(c(0, 0)),
           att(gatts), if (length(vars)) c(be32(11), be32(length(vars))) else be32(c(0, 0)))
    for (i in seq_along(vars)) {
      v <- vars[[i]]
      ids <- match(v$dims, names(dims)) - 1
      if (anyNA(ids)) stop("Variable '", names(vars)[i], "' uses a dimension that is not defined.", call. = FALSE)
      boff <- if (version == 1L) be32(begins[i]) else c(be32(0), be32(begins[i]))
      h <- c(h, nm(names(vars)[i]), be32(length(ids)), if (length(ids)) be32(ids), att(v$atts, v$type),
             be32(tcode[[v$type]]), be32(length(payload[[i]])), boff)
    }
    h
  }
  h0 <- hdr(rep(0, length(vars)))
  begins <- length(h0) + c(0, cumsum(vapply(payload, length, numeric(1))))[seq_along(vars)]
  if (version == 1L && length(begins) && max(c(begins, 0) + c(vapply(payload, length, numeric(1)), 0)) >= 2^31) {
    stop("The data are too large for a CDF-1 file (2 GiB).", call. = FALSE)
  }
  writeBin(c(hdr(begins), unlist(payload)), path)
  invisible(path)
}

#A UTF-8 text cut to at most 'bytes' bytes on a character boundary (never inside a multi-byte character), as raw.
.nc_utf8_cut <- function(x, bytes) {
  x <- .lcqc_txt1(x)
  if (is.na(x)) return(raw(0))
  r <- charToRaw(enc2utf8(x))
  if (length(r) <= bytes) return(r)
  r <- r[seq_len(bytes)]
  #drop a trailing incomplete character: continuation bytes are 10xxxxxx, a lead byte 11xxxxxx
  i <- length(r)
  while (i > 0 && bitwAnd(as.integer(r[i]), 0xC0) == 0x80) i <- i - 1
  if (i > 0 && as.integer(r[i]) >= 0xC0) {
    lead <- as.integer(r[i])
    need <- if (lead >= 0xF0) 4 else if (lead >= 0xE0) 3 else 2
    if (length(r) - i + 1 < need) r <- r[seq_len(i - 1)]
  }
  r
}

#An injection or export time as an ANDI date-time stamp "YYYYMMDDHHMMSS+ZZZZ" (E1947; read_andi() and
#lcqc_acquired_utc() parse it): a POSIXct, or a stored text "YYYY-MM-DDTHH:MM:SS[.sss]Z" (UTC, written with +0000) or
#without zone (local clock time of the instrument PC: written without a zone). A text already in the ANDI form is kept.
.nc_andi_stamp <- function(x) {
  if (is.null(x) || !length(x)) return("")
  if (inherits(x, "POSIXt")) return(format(as.POSIXct(x[1]), "%Y%m%d%H%M%S+0000", tz = "UTC"))
  s <- .lcqc_txt1(x)
  if (is.na(s)) return("")
  if (grepl("^\\d{14}([+-]\\d{4})?$", s)) return(s)
  m <- regmatches(s, regexec("^(\\d{4})-(\\d{2})-(\\d{2})[T ](\\d{2}):(\\d{2}):(\\d{2})(\\.\\d+)?(Z|[+-]\\d{2}:?\\d{2})?$", s))[[1]]
  if (!length(m)) return(s)
  zone <- if (!nzchar(m[9])) "" else if (m[9] == "Z") "+0000" else sub(":", "", m[9], fixed = TRUE)
  paste0(m[2], m[3], m[4], m[5], m[6], m[7], zone)
}

#The chromatogram given to lcqc_write_andi(): data.frame(time = minutes, signal).
.nc_andi_chrom <- function(chrom) {
  if (is.list(chrom) && !is.data.frame(chrom) && is.list(chrom$chromatogram)) {
    chrom <- if (is.data.frame(chrom$chromatogram)) chrom$chromatogram else chrom$chromatogram[[1]]
  }
  if (!is.data.frame(chrom) || ncol(chrom) < 2) {
    stop("'chrom' must be a data frame with the time (min) and the signal as its first two columns.", call. = FALSE)
  }
  t <- suppressWarnings(as.numeric(chrom[[1]]))
  y <- suppressWarnings(as.numeric(chrom[[2]]))
  ok <- is.finite(t)
  t <- t[ok]
  y <- y[ok]
  if (!length(t)) stop("'chrom' holds no data points.", call. = FALSE)
  if (is.unsorted(t)) {
    o <- order(t)
    t <- t[o]
    y <- y[o]
  }
  data.frame(time = t, signal = y)
}

#The peak table given to lcqc_write_andi(), in LCQC's names (analysis_peak, read_andi() and read_shim() names are
#accepted): data.frame(rt, rt_start, rt_end, height, area, area_pct, name); times in minutes.
.nc_andi_peaks <- function(peaks) {
  if (is.null(peaks)) return(NULL)
  if (is.list(peaks) && !is.data.frame(peaks)) peaks <- peaks[["Peak Table"]] %||% peaks[[1]]
  if (!is.data.frame(peaks)) stop("'peaks' must be a data frame (a peak table).", call. = FALSE)
  if (!nrow(peaks)) return(NULL)
  pick <- function(cands, num = TRUE) {
    k <- cands[cands %in% names(peaks)][1]
    if (is.na(k)) return(if (num) rep(NA_real_, nrow(peaks)) else rep(NA_character_, nrow(peaks)))
    if (num) suppressWarnings(as.numeric(peaks[[k]])) else as.character(peaks[[k]])
  }
  out <- data.frame(rt = pick(c("rt", "RTime", "R.Time", "R_Time", "Ret.Time")),
                    rt_start = pick(c("rt_start", "ITime", "I.Time", "I_Time")),
                    rt_end = pick(c("rt_end", "FTime", "F.Time", "F_Time")),
                    height = pick(c("height", "Height")),
                    area = pick(c("area", "Area")),
                    area_pct = pick(c("area_pct", "Area_Percent", "Area_pct", "Area.", "Area%")),
                    name = pick(c("name", "peak_name", "Name"), num = FALSE),
                    stringsAsFactors = FALSE)
  if (all(is.na(out$rt))) stop("'peaks' has no retention-time column ('rt').", call. = FALSE)
  if (all(is.na(out$area_pct)) && any(is.finite(out$area))) {
    out$area_pct <- 100 * out$area / sum(out$area, na.rm = TRUE)
  }
  out
}

#' @title Write a chromatogram as an ANDI/AIA chromatography file (netCDF, .cdf)
#'
#' @description Writes a chromatogram, and optionally its peak table, as an ANDI chromatography file (Analytical
#' Data Interchange, ASTM E1947): the vendor-neutral netCDF format that chromatography data systems, LIMS and
#' \code{\link{read_andi}} read. The file is netCDF classic (CDF-1), written in pure R (no netCDF library is needed).
#'
#' @details Times are written in seconds (\code{retention_unit = "Seconds"}). When the points are equally spaced
#' (every time within 5 % of a sampling step of the even grid, as for instrument files whose times are rounded) the
#' file gives the delay time (first time), the sampling interval and the run time (last time) and
#' \code{uniform_sampling_flag = "Y"}; otherwise every time is written in \code{raw_data_retention} with the flag
#' \code{"N"}. With a peak table, \code{dataset_completeness} is \code{"C1+C2"} and the peaks are written as
#' \code{peak_retention_time}, \code{peak_start_time}, \code{peak_end_time} (s), \code{peak_height}, \code{peak_area},
#' \code{peak_area_percent} and \code{peak_name} (\code{_32_byte_string}: UTF-8, cut on a character boundary to at
#' most 31 bytes, so that a terminating zero byte always follows). Missing values are written as the netCDF fill
#' value, which readers take as missing.
#'
#' Global attributes written: \code{dataset_completeness}, \code{aia_template_revision} (\code{"1.0"}),
#' \code{netcdf_revision} (\code{"2.3"}, the classic format), \code{languages} (\code{"English only"}),
#' \code{dataset_origin} ("LCQC" and the package version), \code{dataset_date_time_stamp} (the time of writing),
#' \code{injection_date_time_stamp}, \code{experiment_title}, \code{operator_name}, \code{separation_experiment_type}
#' (\code{"liquid chromatography"}), \code{company_method_name}, \code{sample_name}, \code{sample_id},
#' \code{sample_type}, \code{detector_name}, \code{detector_unit}, \code{retention_unit} and
#' \code{source_file_reference}, each from \code{meta} (empty when not given). Date-time stamps have the ANDI form
#' \code{YYYYMMDDHHMMSS+ZZZZ}.
#'
#' @param chrom The chromatogram: a \code{data.frame} whose first two columns are the time (minutes) and the signal
#' (as LCQC and \code{\link{read_chrom}} give them), or the result of \code{\link{read_chrom}} (its first
#' chromatogram).
#' @param file The path of the \code{.cdf} file to write.
#' @param peaks An optional peak table: a \code{data.frame} with LCQC's peak columns \code{rt}, \code{rt_start},
#' \code{rt_end} (minutes), \code{height}, \code{area}, \code{area_pct} and \code{name} (the names of
#' \code{\link{read_andi}} and \code{\link{read_shim}} peak tables, \code{RTime}, \code{ITime}, \code{FTime},
#' \code{Height}, \code{Area}, \code{Area_Percent}, \code{Name}, are accepted too). \code{NULL} or no rows: no peak
#' table.
#' @param meta A named \code{list} of global attributes (see Details): e.g. \code{sample_name}, \code{sample_id},
#' \code{operator_name}, \code{injection_date_time_stamp} (a \code{POSIXct}, a UTC text
#' \code{"2026-12-25T10:00:00Z"}, a local text without zone, or the ANDI form), \code{experiment_title},
#' \code{company_method_name}, \code{sample_type}, \code{detector_name}, \code{detector_unit},
#' \code{source_file_reference}. Other names are written as further text attributes.
#' @param precision \code{"float"} (default; 32-bit, the usual ANDI type) or \code{"double"} for the signal, times
#' and peak values.
#'
#' @return The path of the file, invisibly.
#'
#' @references
#' ASTM E1947-98(2022), \emph{Standard Specification for Analytical Data Interchange Protocol for
#' Chromatographic Data}, ASTM International, West Conshohocken, PA.
#'
#' @seealso \code{\link{read_andi}}, \code{\link{lcqc_db_export_andi}}
#' @export
#'
#' @examples
#' t <- seq(0, 5, by = 0.01)
#' chrom <- data.frame(time = t, signal = 100 * exp(-((t - 2) / 0.05)^2))
#' peaks <- data.frame(rt = 2, rt_start = 1.85, rt_end = 2.15, height = 100, area = 8.86, name = "toluene")
#' f <- tempfile(fileext = ".cdf")
#' lcqc_write_andi(chrom, f, peaks = peaks, meta = list(sample_name = "Test mix", detector_name = "UV 254 nm"))
#' x <- read_andi(f)
#' x$ptable[["Peak Table"]]
lcqc_write_andi <- function(chrom, file, peaks = NULL, meta = list(), precision = c("float", "double")) {
  precision <- match.arg(precision)
  if (!is.character(file) || length(file) != 1L || is.na(file)) stop("'file' must be one path.", call. = FALSE)
  if (is.null(meta)) meta <- list()
  if (!is.list(meta) || (length(meta) && is.null(names(meta)))) stop("'meta' must be a named list.", call. = FALSE)
  ch <- .nc_andi_chrom(chrom)
  pk <- .nc_andi_peaks(peaks)
  num <- function(x) { x <- as.numeric(x); x[!is.finite(x)] <- .nc_fill_float; x }
  ts <- ch$time * 60
  n <- length(ts)
  dt <- if (n > 1) (ts[n] - ts[1]) / (n - 1) else 0
  uniform <- n == 1L || (dt > 0 && max(abs(ts - (ts[1] + (seq_len(n) - 1) * dt))) <= 0.05 * dt)
  y <- ch$signal
  rng <- if (any(is.finite(y))) range(y[is.finite(y)]) else c(0, 0)
  scal <- function(x, type = precision) list(dims = character(0), type = type, data = num(x))
  vars <- list(
    detector_maximum_value = scal(rng[2]),
    detector_minimum_value = scal(rng[1]),
    actual_run_time_length = scal(ts[n]),
    actual_sampling_interval = scal(if (n > 1) dt else 0),
    actual_delay_time = scal(ts[1]),
    ordinate_values = list(dims = "point_number", type = precision, data = num(y),
                           atts = list(uniform_sampling_flag = if (uniform) "Y" else "N")))
  if (!uniform) vars$raw_data_retention <- list(dims = "point_number", type = precision, data = num(ts))
  dims <- list(point_number = n)
  if (!is.null(pk)) {
    np <- nrow(pk)
    dims <- c(dims, list(peak_number = np, `_32_byte_string` = 32L))
    vv <- function(x) list(dims = "peak_number", type = precision, data = num(x))
    vars <- c(vars, list(peak_retention_time = vv(pk$rt * 60), peak_start_time = vv(pk$rt_start * 60),
                         peak_end_time = vv(pk$rt_end * 60), peak_height = vv(pk$height), peak_area = vv(pk$area),
                         peak_area_percent = vv(pk$area_pct),
                         peak_name = list(dims = c("peak_number", "_32_byte_string"), type = "char", width = 32L,
                                          data = lapply(pk$name, .nc_utf8_cut, bytes = 31L))))
  }
  txt <- function(k, default = "") {
    v <- meta[[k]]
    if (is.null(v) || !length(v)) return(default)
    v <- .lcqc_txt1(v)
    if (is.na(v)) default else v
  }
  ga <- list(dataset_completeness = if (is.null(pk)) "C1" else "C1+C2",
             aia_template_revision = "1.0",
             netcdf_revision = "2.3",
             languages = "English only",
             dataset_origin = paste("LCQC", .lcqc_version() %|na|% ""),
             dataset_date_time_stamp = .nc_andi_stamp(meta[["dataset_date_time_stamp"]] %||% Sys.time()),
             injection_date_time_stamp = .nc_andi_stamp(meta[["injection_date_time_stamp"]]),
             experiment_title = txt("experiment_title", txt("sample_name")),
             operator_name = txt("operator_name"),
             separation_experiment_type = txt("separation_experiment_type", "liquid chromatography"),
             company_method_name = txt("company_method_name"),
             sample_name = txt("sample_name"),
             sample_id = txt("sample_id"),
             sample_type = txt("sample_type"),
             detector_name = txt("detector_name"),
             detector_unit = txt("detector_unit"),
             retention_unit = "Seconds",
             source_file_reference = txt("source_file_reference"))
  for (k in setdiff(names(meta), c(names(ga), ""))) {
    v <- txt(k, NA_character_)
    if (!is.na(v)) ga[[k]] <- v
  }
  .nc_write_classic(file, dims = dims, vars = vars, gatts = ga, version = 1L)
  invisible(file)
}
