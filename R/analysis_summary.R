#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ANALYSIS SUMMARIES for the database (section 2.5 of design/phase2_database_spec.md): the neutral results bundle and
#the frozen reader of the state layout of older .lcqc files, the metric mapping table, the summary stored in the
#database (peaks, results in long format, raw-file hashes, header fields, down-sampled trace), the .trace file format,
#the injection time per file format, the settings hash with its exclude lists, and the results digest.
#Pure functions: no database access, no Shiny.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Settings paths (1.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The tab-9 report text fields of the settings (rpr$tpars_*).
.lcqc_tpars_fields <- c("tpars_dnum", "tpars_oper", "tpars_sn", "tpars_pn", "tpars_desc", "tpars_bn", "tpars_mp",
                        "tpars_sp", "tpars_bp", "tpars_flow", "tpars_temp", "tpars_inj", "tpars_unitc")

#' @title Settings left out of the settings hash and out of method versions
#'
#' @description Two lists of paths into the LCQC settings (the method, as \code{get_current_settings()} of the app
#' returns it and as an analysis file stores it in \code{content$settings}). Each path is a \code{character} vector
#' of names, usable directly as \code{settings[[path]]}.
#'
#' \code{LCQC_SETTINGS_HASH_EXCLUDE}: what \code{\link{lcqc_settings_hash}} leaves out: the LCQC version
#' (\code{lcqc_version}), every tab-9 report text field (\code{rpr$tpars_*}), the report layout (\code{rpr$fontsize},
#' \code{asprat}, \code{asprat_tpa}, \code{expath}) and the tab-8 column dimensions (length, inner diameter and particle
#' size of \code{perf$tplate} and \code{perf$addmets}; the flow rate stays in: it is a condition of the method).
#'
#' \code{LCQC_METHOD_PER_RUN_FIELDS}: the per-run fields that never travel with a method version (blanked when a
#' version is made from the current settings, skipped when a method is applied): serial, part and batch numbers,
#' description, operator, document number and back pressure of tab 9, and the tab-8 column dimensions.
#'
#' @format A \code{list} of \code{character} vectors.
#'
#' @details The retention-time limits of the Data Import tab (\code{dimp$*_trange_*}) are stored by the app only when
#' the user set them (an automatically filled range is saved blank, \code{get_current_settings(..., rt_user)}), so
#' they are neither excluded nor blanked here: a range the user chose is part of the method.
#'
#' @seealso \code{\link{lcqc_settings_hash}}
#' @name lcqc_settings_paths
#' @export
LCQC_SETTINGS_HASH_EXCLUDE <- c(
  list("lcqc_version"),
  lapply(.lcqc_tpars_fields, function(f) c("rpr", f)),
  list(c("rpr", "fontsize"), c("rpr", "asprat"), c("rpr", "asprat_tpa"), c("rpr", "expath"),
       c("perf", "tplate", "len"), c("perf", "tplate", "dp"),
       c("perf", "addmets", "len"), c("perf", "addmets", "id"), c("perf", "addmets", "dp"),
       c("perf", "tplate", "ec_vol"), c("perf", "tplate", "ec_var"))
)

#' @rdname lcqc_settings_paths
#' @export
LCQC_METHOD_PER_RUN_FIELDS <- c(
  lapply(c("tpars_sn", "tpars_pn", "tpars_desc", "tpars_bn", "tpars_oper", "tpars_dnum", "tpars_bp"),
         function(f) c("rpr", f)),
  list(c("perf", "tplate", "len"), c("perf", "tplate", "dp"),
       c("perf", "addmets", "len"), c("perf", "addmets", "id"), c("perf", "addmets", "dp"),
       c("perf", "tplate", "ec_vol"), c("perf", "tplate", "ec_var"))
)

#Settings of LCQC 1.4.0 that pin the data a method processes (the chromatogram of the file and its time and signal
#columns; design/phase3_engine_inventory.md 15.4). Their default "" means the rule of earlier versions (the file's first
#chromatogram, the columns chosen by their names), so lcqc_settings_hash() leaves them out when they are "" or absent:
#no stored hash holds them, and every settings_sha256 stored before stays valid.
.lcqc_settings_hash_optional <- list(c("dimp", "chromatogram", "selected"), c("dimp", "time_col", "selected"),
                                     c("dimp", "signal_col", "selected"))
#Settings of LCQC 1.5.0 left out while they are blank (NA, "" or absent), so that every settings_sha256 stored before
#stays valid: the gradient time of the peak capacity.
.lcqc_settings_hash_optional_num <- list(c("perf", "tplate", "tg", "value"))
#Report choices of LCQC 1.5.0 left out while they are off or blank (FALSE, "", NA or absent), for the same reason: the
#plate number from statistical moments, the corrected plate numbers and the gradient peak capacity of the tab-9 report.
.lcqc_settings_hash_optional_rpr <- c("metric_MOM", "spec_MOM", "metric_NC_USP", "spec_NC_USP", "metric_NC_MOM",
                                      "spec_NC_MOM", "add_pcap")

#Remove one path from a nested list (nothing when any level is missing).
.lcqc_path_drop <- function(x, path) {
  if (!is.list(x) || !length(path) || is.null(names(x)) || !(path[1] %in% names(x))) return(x)
  if (length(path) == 1L) {
    x[[path[1]]] <- NULL
    return(x)
  }
  sub <- x[[path[1]]]
  if (is.list(sub)) x[[path[1]]] <- .lcqc_path_drop(sub, path[-1])
  x
}

#' @title SHA-256 of the method settings
#'
#' @description Computes the fingerprint of a set of LCQC settings (the method), used to tell whether an analysis was
#' processed with the settings of an approved method version.
#'
#' @param settings A \code{list} of settings: \code{content$settings} of an analysis file as stored, or the result of
#' the app's \code{get_current_settings(..., rt_user)}.
#'
#' @return A \code{character} string of 64 hexadecimal characters.
#'
#' @details The paths in \code{\link{LCQC_SETTINGS_HASH_EXCLUDE}} are removed (and any other \code{rpr$tpars_*}
#' field), list names are sorted recursively and the result is written as canonical JSON
#' (\code{jsonlite::toJSON(auto_unbox = TRUE, digits = NA, null = "null")}), whose UTF-8 bytes are hashed. The
#' chromatogram and column settings of LCQC 1.4.0 (\code{dimp$chromatogram}, \code{dimp$time_col},
#' \code{dimp$signal_col}) are left out while they are \code{""} (the rule of earlier versions) or absent, so the
#' settings of earlier versions hash as before. So are the settings of LCQC 1.5.0 while they are blank or off: the
#' gradient time of the peak capacity (\code{perf$tplate$tg}) and the tab-9 report choices of the plate number from
#' statistical moments, the corrected plate numbers and the peak capacity (\code{rpr$metric_MOM}, \code{spec_MOM},
#' \code{metric_NC_USP}, \code{spec_NC_USP}, \code{metric_NC_MOM}, \code{spec_NC_MOM}, \code{add_pcap}). An update of
#' LCQC, other report texts or other column dimensions therefore give the same hash; a changed integration or detection
#' setting gives another. \code{NULL} or an empty list hashes as \code{\{\}}.
#'
#' @export
#'
#' @examples
#' a <- list(lcqc_version = "1.3.0", integ = list(method = list(selected = "pd")))
#' b <- list(lcqc_version = "1.3.1", integ = list(method = list(selected = "pd")))
#' identical(lcqc_settings_hash(a), lcqc_settings_hash(b))   # TRUE
lcqc_settings_hash <- function(settings) {
  if (is.null(settings) || !length(settings)) settings <- structure(list(), names = character())
  if (!is.list(settings)) stop("'settings' must be a list.", call. = FALSE)
  attributes(settings) <- attributes(settings)[intersect(names(attributes(settings)), "names")]
  for (p in LCQC_SETTINGS_HASH_EXCLUDE) settings <- .lcqc_path_drop(settings, p)
  for (p in .lcqc_settings_hash_optional) {
    v <- unlist(.lcqc_path_get(settings, p))
    if (!length(v) || identical(as.character(v[1]), "")) settings <- .lcqc_path_drop(settings, p[-length(p)])
  }
  for (p in .lcqc_settings_hash_optional_num) {
    v <- unlist(.lcqc_path_get(settings, p))
    if (!length(v) || is.na(v[1]) || identical(as.character(v[1]), "")) settings <- .lcqc_path_drop(settings, p[-length(p)])
  }
  if (is.list(settings$rpr) && !is.null(names(settings$rpr))) {
    settings$rpr <- settings$rpr[!startsWith(names(settings$rpr), "tpars_")]
    off <- vapply(names(settings$rpr), function(f) {
      if (!(f %in% .lcqc_settings_hash_optional_rpr)) return(FALSE)
      v <- unlist(settings$rpr[[f]])
      !length(v) || is.na(v[1]) || identical(v[1], FALSE) || identical(as.character(v[1]), "")
    }, logical(1))
    settings$rpr <- settings$rpr[!off]
  }
  lcqc_sha256(text = .lcqc_canonical_json(settings))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Small helpers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#SHA-256 of a raw vector.
.lcqc_sha256_raw <- function(bytes) {
  if (.lcqc_sha256_tools()) return(unname(tools::sha256sum(bytes = bytes)))
  if (!requireNamespace("digest", quietly = TRUE)) {
    .lcqc_abort("lcqc_db_no_driver", "SHA-256 needs R 4.5 or later, or the R package digest: install.packages(\"digest\").")
  }
  digest::digest(bytes, algo = "sha256", serialize = FALSE)
}

#The first element as a single number (NA when not a finite number or not given).
.lcqc_num1 <- function(x) {
  if (is.null(x) || !length(x)) return(NA_real_)
  if (is.list(x)) x <- x[[1]]
  if (is.null(x) || !length(x)) return(NA_real_)
  v <- suppressWarnings(as.numeric(as.character(x[1])))
  if (length(v) != 1L || !is.finite(v)) NA_real_ else v
}
#The first element as a single text (NA when empty).
.lcqc_txt1 <- function(x) {
  if (is.null(x) || !length(x)) return(NA_character_)
  if (is.list(x)) x <- x[[1]]
  if (is.null(x) || !length(x) || is.na(x[1])) return(NA_character_)
  v <- trimws(enc2utf8(as.character(x[1])))
  if (!nzchar(v)) NA_character_ else v
}
#The value of a setting given as list(value = x) / list(selected = x) or plain.
.lcqc_setting_val <- function(x) {
  if (is.list(x) && !is.null(x$value)) return(x$value)
  if (is.list(x) && !is.null(x$selected)) return(x$selected)
  x
}
#The results data.frame of a chrom_* output (the output itself when it already is one); NULL when there is none.
.lcqc_results_df <- function(x) {
  if (is.data.frame(x)) return(x)
  if (is.list(x) && is.data.frame(x$results)) return(x$results)
  if (is.list(x) && is.list(x$results) && is.data.frame(x$results$Peak_Extents)) return(x$results$Peak_Extents)
  NULL
}
#UTC time text of the database from a header time "%Y-%m-%dT%H:%M:%S%z" (or one already in UTC with Z).
.lcqc_header_time_utc <- function(x) {
  x <- .lcqc_txt1(x)
  if (is.na(x)) return(NA_character_)
  t <- as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
  if (is.na(t)) t <- as.POSIXct(sub("Z$", "", x), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  if (is.na(t)) return(NA_character_)
  lcqc_now_utc(t)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The results bundle (2.5) and the frozen reader of older files
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Metadata of a chromatogram file kept in an analysis (its bytes): list(sample_name, sample_id, acquired_raw,
#acquired_source, instrument_name, signal_unit), with the reader's whole metadata list as attribute 'raw' (NULL when
#none was read). Read with the package's own readers; NA fields when unknown.
.lcqc_raw_file_metadata <- function(entry) {
  out <- list(sample_name = NA_character_, sample_id = NA_character_, acquired_raw = NA_character_,
              acquired_source = NA_character_, instrument_name = NA_character_, signal_unit = NA_character_)
  if (!is.list(entry) || is.null(entry$name)) return(out)
  ext <- tolower(tools::file_ext(as.character(entry$name)))
  out$acquired_source <- switch(ext, txt = "ascii", lcd = "lcd", gcd = "lcd", qgd = "qgd", cdf = "cdf", csv = "csv",
                                NA_character_)
  if (!is.raw(entry$bytes) || !(ext %in% c("txt", "lcd", "gcd", "qgd", "cdf"))) return(out)
  tmp <- tempfile(fileext = paste0(".", ext))
  on.exit(unlink(tmp), add = TRUE)
  writeBin(entry$bytes, tmp)
  read1 <- function(fun) {
    tryCatch({
      res <- NULL
      invisible(utils::capture.output(res <- suppressWarnings(suppressMessages(fun()))))
      if (is.list(res) && is.list(res$metadata)) res$metadata else NULL
    }, error = function(e) NULL)
  }
  meta <- NULL
  if (ext == "txt") {
    #(the reader needs the kind of chromatogram; the metadata are the same for each)
    for (mode in c("lc", "fid", "gcms")) {
      meta <- read1(function() read_shim(tmp, ptable = FALSE, simtable = FALSE, pnames = FALSE, pcas = FALSE,
                                         metadata = TRUE, mode = mode))
      if (!is.null(meta)) break
    }
  } else if (ext == "cdf") {
    meta <- read1(function() read_andi(tmp, ptable = FALSE, metadata = TRUE))
  } else {
    meta <- read1(function() read_shim_bin(tmp, ptable = FALSE, pnames = FALSE, metadata = TRUE))
  }
  if (is.null(meta)) return(out)
  g <- function(...) {
    for (k in c(...)) { v <- .lcqc_txt1(meta[[k]]); if (!is.na(v)) return(v) }
    NA_character_
  }
  out$sample_name <- g("Sample Name")
  out$sample_id <- g("Sample ID")
  out$acquired_raw <- g("Acquired")
  out$instrument_name <- g("Instrument Name", "System Name", "Instrument")
  out$signal_unit <- g("Intensity Units", "Detector Unit")
  app <- g("Application Name")
  if (ext %in% c("lcd", "gcd") && !is.na(app) && grepl("LCsolution", app, ignore.case = TRUE)) out$acquired_source <- "qgd"
  #(the reader's whole metadata list, for lcqc_file_meta(): method, vial, injection number)
  attr(out, "raw") <- meta
  out
}

#' @title Results bundle of a saved analysis (older file layout)
#'
#' @description Builds the neutral \emph{results bundle} of an analysis from the content of a \code{.lcqc} file, reading
#' the state layout that LCQC up to 1.3.0 writes (the shared results of the steps in \code{content$sync}, the files in
#' \code{content$state}). The bundle is the only input of \code{\link{lcqc_analysis_summary}}; files saved from LCQC
#' 1.3.0 on also carry it as \code{content$results_bundle}.
#'
#' @param content The \code{content} of an analysis file (\code{lcqc_analysis_file_read(file)$content}).
#'
#' @return A \code{list} with \code{bundle_version} (1), \code{chromatogram} (\code{data.frame(time, signal,
#' corrected)}, \code{corrected} \code{NA} without a baseline correction), \code{signal_unit}, \code{peaks}
#' (\code{data.frame(peak_no, peak_name, rt, rt_start, rt_end, height, area, area_pct)}: the final peak table after
#' the exclusions of the peak detection tab), the results tables of the steps \code{detect} (peak extents of
#' \code{\link{chrom_detect}}), \code{tplate}, \code{asym}, \code{res}, \code{sepf}, \code{pv}, \code{retf} and
#' \code{addmets} (each \code{NULL} when the step was not run), \code{column} (\code{len_mm}, \code{id_mm},
#' \code{dp_um}, \code{flow} of tab 8), \code{conditions} (\code{mp}, \code{flow}, \code{temp}, \code{inj}, \code{sp},
#' \code{bp} of tab 9), \code{metadata} (\code{sample_name}, \code{sample_id}, \code{acquired_raw},
#' \code{acquired_source}, \code{instrument_name}), \code{raw_files} (\code{data.frame(seq, role, file_name,
#' size_bytes, md5, sha256)}) and \code{settings}. Only when there are any: \code{peak_edits} (manual peak edits of
#' the peak detection tab: \code{list(log, map, counts)}, the log and map of \code{results$Peak_Edits} and
#' \code{\link{lcqc_peak_edit_summary}}), \code{peaks_excluded} (the number of peaks excluded by hand) and
#' \code{peaks_excluded_peaks} (\code{data.frame(peak_no, rt, area_pct)}: their area share among all detected peaks).
#'
#' @details This reader is frozen: the layout of files already written never changes, so the database can read old
#' files without the app. Missing pieces give \code{NULL} or \code{NA}, never an error. The final peak table comes from
#' the integration (tab 5) when it was run, else from the peak detection, without the excluded peaks; the retention
#' time is the apex of the fitted peak maximum (\code{acc_apex_rt}). The sample name, sample ID, acquisition time and
#' instrument name are read from the chromatogram file kept in the analysis (Shimadzu ASCII and binary files, ANDI
#' netCDF) when the analysis itself does not list them. The bytes of the files stay in the analysis; the bundle holds
#' their hashes only.
#'
#' @seealso \code{\link{lcqc_analysis_summary}}
#' @export
lcqc_results_bundle_legacy <- function(content) {
  if (!is.list(content)) stop("'content' must be the content of an LCQC analysis file.", call. = FALSE)
  sync <- if (is.list(content$sync)) content$sync else list()
  state <- if (is.list(content$state)) content$state else list()
  inputs <- if (is.list(content$inputs)) content$inputs else list()
  settings <- content$settings
  inp <- function(id) inputs[[id]]
  st <- function(...) { v <- settings; for (k in c(...)) { if (!is.list(v)) return(NULL); v <- v[[k]] }; .lcqc_setting_val(v) }

  #chromatogram (the data the steps used) and the baseline-corrected signal
  chrom <- sync$infile$chromatogram
  chromatogram <- NULL
  if (is.data.frame(chrom) && ncol(chrom) >= 2 && nrow(chrom)) {
    tm <- suppressWarnings(as.numeric(chrom[[1]]))
    sg <- suppressWarnings(as.numeric(chrom[[2]]))
    corr <- rep(NA_real_, length(tm))
    bl <- sync$baseline$corrected_data
    if (is.data.frame(bl) && "Corrected_Signal" %in% names(bl) && nrow(bl) == length(tm) &&
        !isFALSE(sync$baseline$completed)) corr <- suppressWarnings(as.numeric(bl$Corrected_Signal))
    chromatogram <- data.frame(time = tm, signal = sg, corrected = corr)
  }

  #the steps' results (NULL when not run)
  excluded <- suppressWarnings(as.numeric(unlist(sync$peak_detection$excluded_peaks)))
  excluded <- excluded[!is.na(excluded)]
  det <- sync$peak_detection$outputs
  detect <- if (is.list(det) && is.list(det$results)) det$results$Peak_Extents else NULL
  if (is.data.frame(detect) && length(excluded) && "peak" %in% names(detect)) {
    detect <- detect[!(suppressWarnings(as.numeric(detect$peak)) %in% excluded), , drop = FALSE]
  }
  if (!is.data.frame(detect)) detect <- NULL
  met <- if (is.list(sync$metrics)) sync$metrics else list()
  res_of <- function(x) { d <- .lcqc_results_df(x); if (is.data.frame(d)) { rownames(d) <- NULL; d } else NULL }

  #final peak table: the integration (excluded peaks already removed by tab 5), else the detection
  integ <- sync$integration$outputs
  ir <- if (is.list(integ) && is.data.frame(integ$integ_res)) integ$integ_res else NULL
  if (is.data.frame(ir) && length(excluded) && "peak" %in% names(ir)) {
    ir <- ir[!(suppressWarnings(as.numeric(ir$peak)) %in% excluded), , drop = FALSE]
  }
  col <- function(d, ...) { for (k in c(...)) if (k %in% names(d)) return(suppressWarnings(as.numeric(d[[k]]))); rep(NA_real_, nrow(d)) }
  peaks <- NULL
  src <- if (is.data.frame(ir) && nrow(ir)) "integ" else if (is.data.frame(detect) && nrow(detect)) "detect" else NA
  if (identical(src, "integ")) {
    peaks <- data.frame(peak_no = as.integer(col(ir, "peak")), rt = col(ir, "acc_apex_rt", "apex_rt"),
                        rt_start = col(ir, "start_rt"), rt_end = col(ir, "end_rt"), height = col(ir, "pk_ht"),
                        area = col(ir, "pa"))
  } else if (identical(src, "detect")) {
    peaks <- data.frame(peak_no = as.integer(col(detect, "peak")), rt = col(detect, "rt_finmax"),
                        rt_start = col(detect, "rt_starts"), rt_end = col(detect, "rt_ends"),
                        height = col(detect, "pk_ht"), area = col(detect, "top_pa"))
  }
  if (!is.null(peaks)) {
    nm <- rep(NA_character_, nrow(peaks))
    for (d in list(ir, detect)) {
      if (is.data.frame(d) && "peak" %in% names(d)) {
        k <- intersect(c("Compound", "compound", "Name", "peak_name"), names(d))
        if (length(k)) {
          v <- as.character(d[[k[1]]])[match(peaks$peak_no, suppressWarnings(as.numeric(d$peak)))]
          nm[is.na(nm)] <- v[is.na(nm)]
        }
      }
    }
    nm[!is.na(nm) & !nzchar(trimws(nm))] <- NA_character_
    peaks$peak_name <- nm
    tot <- sum(peaks$area, na.rm = TRUE)
    peaks$area_pct <- if (is.finite(tot) && tot > 0) 100 * peaks$area / tot else NA_real_
    peaks <- peaks[, c("peak_no", "peak_name", "rt", "rt_start", "rt_end", "height", "area", "area_pct")]
    rownames(peaks) <- NULL
  }

  #files: hashes only
  files <- state[["infile.files"]]
  source_in_use <- .lcqc_txt1(st("dimp", "dataSource"))
  raw <- data.frame(seq = integer(), role = character(), file_name = character(), size_bytes = numeric(),
                    md5 = character(), sha256 = character(), stringsAsFactors = FALSE)
  meta_entry <- NULL
  if (is.list(files)) {
    for (k in c("shim", "csv")) {
      e <- files[[k]]
      if (!is.list(e) || !is.raw(e$bytes)) next
      in_use <- is.na(source_in_use) || (k == "shim" && grepl("Shimadzu", source_in_use, ignore.case = TRUE)) ||
        (k == "csv" && grepl("CSV", source_in_use, ignore.case = TRUE))
      if (in_use && is.null(meta_entry)) meta_entry <- e
      md5 <- .lcqc_txt1(e$md5)
      if (is.na(md5)) md5 <- .lcqc_md5_raw(e$bytes)
      raw[nrow(raw) + 1L, ] <- list(nrow(raw) + 1L, if (in_use) "chromatogram" else "other", as.character(e$name),
                                    length(e$bytes), md5, .lcqc_sha256_raw(e$bytes))
    }
  }
  #the blank injection of tab 4: the app keeps it as a file entry (name, type, src, bytes, md5); a path is accepted too
  blank <- state[["peak_detect.blank"]]
  if (is.list(blank) && is.list(blank$file) && is.raw(blank$file$bytes)) {
    bb <- blank$file$bytes
    bname <- .lcqc_txt1(blank$name)
    if (is.na(bname)) bname <- .lcqc_txt1(blank$file$name)
    md5 <- .lcqc_txt1(blank$file$md5)
    if (is.na(md5)) md5 <- .lcqc_md5_raw(bb)
    raw[nrow(raw) + 1L, ] <- list(nrow(raw) + 1L, "blank", bname, length(bb), md5, .lcqc_sha256_raw(bb))
  } else if (is.list(blank) && is.character(blank$file) && length(blank$file) == 1L && file.exists(blank$file)) {
    bb <- readBin(blank$file, "raw", file.size(blank$file))
    bname <- .lcqc_txt1(blank$name)
    raw[nrow(raw) + 1L, ] <- list(nrow(raw) + 1L, "blank", if (is.na(bname)) basename(blank$file) else bname,
                                  length(bb), .lcqc_md5_raw(bb), .lcqc_sha256_raw(bb))
  }

  #metadata: as the app published it (from LCQC 1.3.0), else read from the chromatogram file
  md <- sync$infile$metadata
  fm <- .lcqc_raw_file_metadata(meta_entry)
  mget <- function(keys, fallback) {
    if (is.list(md)) for (k in keys) { v <- .lcqc_txt1(md[[k]]); if (!is.na(v)) return(v) }
    fallback
  }
  metadata <- list(sample_name = mget(c("sample_name", "Sample Name"), fm$sample_name),
                   sample_id = mget(c("sample_id", "Sample ID"), fm$sample_id),
                   acquired_raw = mget(c("acquired_raw", "Acquired"), fm$acquired_raw),
                   acquired_source = mget("acquired_source", fm$acquired_source),
                   instrument_name = mget(c("instrument_name", "Instrument Name", "System Name"), fm$instrument_name))

  #tab 8 column inputs and tab 9 conditions
  num_in <- function(ids, path) {
    for (id in ids) { v <- .lcqc_num1(inp(id)); if (!is.na(v)) return(v) }
    for (p in path) { v <- .lcqc_num1(st(p)); if (!is.na(v)) return(v) }
    NA_real_
  }
  column <- list(len_mm = num_in(c("performance-tplate_len", "performance-addmets_len"),
                                 list(c("perf", "tplate", "len"), c("perf", "addmets", "len"))),
                 id_mm = num_in("performance-addmets_id", list(c("perf", "addmets", "id"))),
                 dp_um = num_in(c("performance-tplate_dp", "performance-addmets_dp"),
                                list(c("perf", "tplate", "dp"), c("perf", "addmets", "dp"))),
                 flow = num_in("performance-addmets_flow", list(c("perf", "addmets", "flow"))))
  tp <- function(f) { v <- .lcqc_txt1(inp(paste0("rep-tpars_", f))); if (is.na(v)) .lcqc_txt1(st("rpr", paste0("tpars_", f))) else v }
  conditions <- lapply(stats::setNames(nm = c("mp", "flow", "temp", "inj", "sp", "bp")), tp)

  unit <- .lcqc_txt1(md$signal_unit %||% md[["Intensity Units"]])
  if (is.na(unit)) unit <- fm$signal_unit

  out <- list(bundle_version = 1L,
       chromatogram = chromatogram,
       signal_unit = unit,
       peaks = peaks,
       detect = detect,
       tplate = res_of(met$tplate_outputs),
       asym = res_of(sync$symmetry$outputs),
       res = res_of(met$res_outputs),
       sepf = res_of(met$sepf_outputs),
       pv = res_of(met$pv_outputs),
       retf = res_of(met$retf_outputs),
       addmets = res_of(met$addmets_outputs),
       column = column,
       conditions = conditions,
       metadata = metadata,
       raw_files = raw,
       settings = settings)
  #manual peak edits and the peaks excluded by hand (PE4, peak editor spec 6.2): each only when there are any
  pe <- .lcqc_bundle_peak_edits(det)
  if (!is.null(pe)) out$peak_edits <- pe
  if (length(excluded)) {
    out$peaks_excluded <- length(unique(excluded))
    xp <- .lcqc_bundle_excluded_peaks(det, excluded)
    if (!is.null(xp)) out$peaks_excluded_peaks <- xp
  }
  out
}

#The manual peak edits of a detection result for the results bundle (PE4): list(log, map, counts) from
#results$Peak_Edits (the log as lcqc_peak_edit() returned it, with status, peak and text; the map with area_share,
#ht_ratio, valley_ratio and sn_own; counts = lcqc_peak_edit_summary()), or NULL when the result holds no edits.
.lcqc_bundle_peak_edits <- function(det) {
  r <- if (is.list(det) && is.list(det$results)) det$results else NULL
  pe <- if (is.list(r)) r$Peak_Edits else NULL
  if (!is.list(pe) || !is.data.frame(pe$log) || !nrow(pe$log)) return(NULL)
  counts <- tryCatch(lcqc_peak_edit_summary(det), error = function(e) NULL)
  log <- pe$log
  rownames(log) <- NULL
  map <- if (is.data.frame(pe$map)) { m <- pe$map; rownames(m) <- NULL; m } else NULL
  list(log = log, map = map, counts = counts)
}

#The peaks excluded by hand with their area share among all detected peaks (PE4; the integration of tab 5 drops
#excluded peaks, so the shares come from the detection's own areas, top_pa): data.frame(peak_no, rt, area_pct), or NULL.
.lcqc_bundle_excluded_peaks <- function(det, excluded) {
  pe <- if (is.list(det) && is.list(det$results)) det$results$Peak_Extents else NULL
  if (!is.data.frame(pe) || !nrow(pe) || !all(c("peak", "top_pa") %in% names(pe))) return(NULL)
  no <- suppressWarnings(as.numeric(pe$peak))
  a <- suppressWarnings(as.numeric(pe$top_pa))
  tot <- sum(a, na.rm = TRUE)
  k <- which(no %in% excluded)
  if (!length(k)) return(NULL)
  rt <- if ("rt_finmax" %in% names(pe)) suppressWarnings(as.numeric(pe$rt_finmax[k])) else rep(NA_real_, length(k))
  data.frame(peak_no = as.integer(no[k]), rt = rt, area_pct = if (is.finite(tot) && tot > 0) 100 * a[k] / tot else NA_real_)
}

#The SHA-256 of the canonical JSON of the computing columns of an edit log (PE4, manifest v2 peak_edits_sha256): the
#record-only columns (rt_from, rt_apex_was, at, by, reason) and the columns lcqc_peak_edit() adds (status, peak, text)
#change nothing. NA for no log or an empty one.
.lcqc_peak_edits_cols <- c("action", "rt_apex", "limit", "rt_to", "how", "rt_lo", "rt_hi", "rt_new")
.lcqc_peak_edits_sha256 <- function(log) {
  if (is.list(log) && !is.data.frame(log)) log <- log$log
  if (!is.data.frame(log) || !nrow(log)) return(NA_character_)
  rows <- lapply(seq_len(nrow(log)), function(i) {
    v <- lapply(.lcqc_peak_edits_cols, function(k) {
      x <- if (k %in% names(log)) log[[k]][i] else NA
      if (is.null(x) || is.na(x)) NULL else if (is.numeric(x)) as.numeric(x) else enc2utf8(as.character(x))
    })
    names(v) <- .lcqc_peak_edits_cols
    v
  })
  lcqc_sha256(text = .lcqc_canonical_json(rows))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Metric map (2.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_plate_methods <- c("USP", "TAN", "EP", "AH", "S5", "EMG", "MOM")

#' @title Mapping of LCQC results to the metric codes of the database
#'
#' @description The single mapping table from the results of the LCQC steps (elements of the results bundle and
#' their columns) to the canonical metric codes stored in the database (table \code{analysis_result}).
#'
#' @return A \code{data.frame} with the columns \code{element} (bundle element: \code{retf}, \code{tplate},
#' \code{asym}, \code{detect}, \code{res}, \code{sepf}, \code{pv}, \code{addmets}, \code{column}, \code{conditions},
#' \code{derived}), \code{column} (column of that element's results; for \code{addmets} the value of its
#' \code{metric} column), \code{metric} (the code), \code{scope} (\code{"peak"}, \code{"pair"} or \code{"column"}),
#' \code{label} (English label, the translation key) and \code{unit}.
#'
#' @details Codes: retention factor \code{k}, relative retention \code{r} and \code{rG}; plate numbers
#' \code{N_<method>} (USP half height, TAN tangent, EP, AH area-height, S5 sigma-5, EMG), plate heights
#' \code{HETP_<method>} (mm) and reduced plate heights \code{h_<method>}, separation impedances \code{E_<method>},
#' plates per metre \code{Nm_<method>} (computed from the plate number and the column length), the width at half
#' height \code{W50}; tailing factor \code{Tf}, asymmetry factor \code{As} and Total Peak Analysis values
#' (\code{TPA_resid}, \code{TPA_front}, \code{TPA_tail}); signal-to-noise ratio \code{SN}; resolutions \code{Rs_USP}
#' (half height, harmonised pharmacopoeias), \code{Rs_W50_2}, \code{Rs_TAN} (tangent), \code{Rs_W0}, \code{Rs_seprt};
#' separation factor \code{alpha}; peak-to-valley ratio \code{pv} with \code{Hp} and \code{Hv}; dead time \code{t0},
#' linear velocity \code{linvel}, packing porosity \code{porosity}, flow resistance \code{flowres}, permeability
#' \code{permeability} and specific permeability \code{spermeability}; the column and conditions \code{len_mm},
#' \code{id_mm}, \code{dp_um}, \code{flow}, \code{temp}, \code{bp}, \code{inj}; the number of peaks \code{n_peaks}.
#' Pair metrics are stored under both peaks (\code{peak_no}, \code{peak2_no}); column metrics under peak 0.
#'
#' Every other numeric column of a results table is stored as \code{<element>.<column>}, so nothing is lost and a new
#' result needs no database change (except the \code{ind_*} columns of the detection, which are positions in the data
#' points, not results). Labels are translation keys of the app; they are not stored in the database.
#'
#' @seealso \code{\link{lcqc_analysis_summary}}
#' @export
#'
#' @examples
#' head(lcqc_metric_map())
lcqc_metric_map <- function() {
  row <- function(element, column, metric, scope, label, unit = "") {
    data.frame(element = element, column = column, metric = metric, scope = scope, label = label, unit = unit,
               stringsAsFactors = FALSE)
  }
  pm <- .lcqc_plate_methods
  pml <- c(USP = "USP", TAN = "tangent", EP = "EP", AH = "area-height", S5 = "sigma-5", EMG = "EMG", MOM = "moments")
  rbind(
    row("retf", c("k", "r", "rG"), c("k", "r", "rG"), "peak",
        c("Retention factor (k)", "Relative retention (r)", "Unadjusted relative retention (rG)")),
    row("retf", "t0", "t0", "column", "Dead time (t0)", "min"),
    row("tplate", paste0("N_", pm), paste0("N_", pm), "peak", paste0("N (", pml, ")")),
    row("tplate", paste0("HETP_", pm), paste0("HETP_", pm), "peak", paste0("HETP (", pml, ")"), "mm"),
    row("tplate", paste0("h_", pm), paste0("h_", pm), "peak", paste0("Reduced plate height (", pml, ")")),
    row("tplate", paste0("E_", pm), paste0("E_", pm), "peak", paste0("Separation impedance (", pml, ")")),
    row("tplate", paste0("Nc_", pm), paste0("Nc_", pm), "peak", paste0("N corrected for the instrument (", pml, ")")),
    row("tplate", "W50", "W50", "peak", "Width at half height", "min"),
    row("derived", paste0("N_", pm), paste0("Nm_", pm), "peak", paste0("N/m (", pml, ")"), "1/m"),
    row("asym", c("Tf", "As"), c("Tf", "As"), "peak", c("Tailing factor (Tf)", "Asymmetry factor (As)")),
    row("asym", c("resid_sum", "percent_fronting", "percent_tailing"), c("TPA_resid", "TPA_front", "TPA_tail"),
        "peak", c("TPA residual sum", "TPA fronting", "TPA tailing"), c("", "%", "%")),
    row("detect", "sn_ratio", "SN", "peak", "S/N"),
    row("res", c("res_W50_1", "res_W50_2", "res_Wtan", "res_W0", "res_seprt"),
        c("Rs_USP", "Rs_W50_2", "Rs_TAN", "Rs_W0", "Rs_seprt"), "pair",
        c("Resolution (USP)", "Resolution (half height, alternative)", "Resolution (tangent)",
          "Resolution (baseline width)", "Resolution (separation of retention)")),
    row("sepf", "sep_factor", "alpha", "pair", "Separation factor (alpha)"),
    row("pv", c("pv", "Hp", "Hv"), c("pv", "Hp", "Hv"), "pair",
        c("Peak-to-valley ratio (p/v)", "Peak height above the valley (Hp)", "Valley height (Hv)")),
    row("addmets", c("Linear Velocity", "Packing Porosity", "Flow Resistance", "Permeability", "Specific Permeability"),
        c("linvel", "porosity", "flowres", "permeability", "spermeability"), "column",
        c("Linear velocity", "Packing porosity", "Flow resistance", "Permeability", "Specific permeability"),
        c("mm/s", "", "", "mm2/(s bar)", "mm2")),
    row("column", c("len_mm", "id_mm", "dp_um", "flow"), c("len_mm", "id_mm", "dp_um", "flow"), "column",
        c("Column length", "Column inner diameter", "Particle size", "Flow rate"), c("mm", "mm", "um", "mL/min")),
    row("conditions", c("temp", "bp", "inj"), c("temp", "bp", "inj"), "column",
        c("Temperature", "Back pressure", "Injection volume"), c("C", "bar", "uL")),
    row("derived", "n_peaks", "n_peaks", "column", "Number of peaks"),
    row("derived", "pcap", "pcap", "column", "Peak capacity (gradient)")
  )
}

#The peak id columns of each results element (not stored as metrics).
.lcqc_id_cols <- c("peak", "group", "id", "id1", "id2", "peak1", "peak2")

#Long results of one element: data.frame(metric, peak_no, peak2_no, value, value_text).
.lcqc_element_results <- function(el, d, map) {
  out <- data.frame(metric = character(), peak_no = integer(), peak2_no = integer(), value = numeric(),
                    value_text = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(d) || !nrow(d)) return(out)
  m <- map[map$element == el, , drop = FALSE]
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  p1 <- if ("peak" %in% names(d)) num(d$peak) else if ("id" %in% names(d)) num(d$id) else
    if ("id1" %in% names(d)) num(d$id1) else if ("peak1" %in% names(d)) num(d$peak1) else rep(NA_real_, nrow(d))
  p2 <- if ("id2" %in% names(d)) num(d$id2) else if ("peak2" %in% names(d)) num(d$peak2) else rep(0, nrow(d))
  if (all(is.na(p1))) return(out)
  pieces <- list()
  cols <- setdiff(names(d), .lcqc_id_cols)
  #(positions of the peak landmarks in the data points of the detection are not results)
  if (el == "detect") cols <- cols[!startsWith(cols, "ind_")]
  for (cn in cols) {
    v <- d[[cn]]
    if (!(is.numeric(v) || is.logical(v) && !all(is.na(v)))) next
    v <- as.numeric(v)
    hit <- m$metric[m$column == cn]
    scope <- m$scope[m$column == cn]
    if (length(hit) && scope[1] == "column") {
      k <- which(!is.na(v))[1]
      if (!is.na(k)) pieces[[length(pieces) + 1L]] <- data.frame(metric = hit[1], peak_no = 0L, peak2_no = 0L,
                                                                  value = v[k], value_text = NA_character_)
      next
    }
    metric <- if (length(hit)) hit[1] else paste0(el, ".", cn)
    pieces[[length(pieces) + 1L]] <- data.frame(metric = metric, peak_no = as.integer(p1), peak2_no = as.integer(p2),
                                                value = v, value_text = NA_character_)
  }
  if (!length(pieces)) return(out)
  out <- do.call(rbind, pieces)
  out[!is.na(out$peak_no), , drop = FALSE]
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Injection time (2.5, critique 10)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Injection time of a chromatogram file
#'
#' @description Converts the acquisition time ("Acquired") that a chromatogram file states into the form stored in the
#' database: UTC when the file gives its time zone, otherwise the instrument PC's local time as written. Nothing is
#' guessed.
#'
#' @param x The acquisition time as the file gives it (a \code{character} string), or \code{NA}.
#' @param source The kind of file: \code{"lcd"} (Shimadzu LabSolutions binary \code{.lcd}/\code{.gcd}, e.g.
#' \code{"03.02.2001 04:05:06 (UTC+01:00)"}), \code{"qgd"} (GCMSsolution \code{.qgd} and LCsolution files: local time,
#' any offset label added by the reader is ignored), \code{"ascii"} (Shimadzu ASCII export, in the instrument PC's
#' date format), \code{"cdf"} (ANDI netCDF, \code{YYYYMMDDHHMMSS} with an optional \code{+ZZZZ} offset) or
#' \code{"csv"} (no time).
#'
#' @return A \code{list(at, tz_known, raw)}: \code{at} is \code{"YYYY-MM-DDTHH:MM:SS.000Z"} (UTC) when
#' \code{tz_known = 1}, \code{"YYYY-MM-DDTHH:MM:SS"} (local time of the instrument PC) when \code{tz_known = 0}, or
#' \code{NA}; \code{raw} is the text as given.
#'
#' @details ASCII exports carry the date in the instrument PC's regional format. These formats are tried: a
#' 12-hour clock with AM/PM is read as month/day/year (US); \code{dd.mm.yyyy} as day.month.year; \code{yyyy-mm-dd} and
#' \code{yyyy/mm/dd} as ISO dates; \code{a/b/yyyy} on a 24-hour clock as day/month when \code{a > 12}, month/day when
#' \code{b > 12}, and otherwise as ambiguous: \code{at = NA} with the raw text kept.
#'
#' @export
#'
#' @examples
#' lcqc_acquired_utc("03.02.2001 04:05:06 (UTC+01:00)", "lcd")$at   # "2001-02-03T03:05:06.000Z"
#' lcqc_acquired_utc("8/28/2023 11:01:08 PM", "ascii")$at           # "2023-08-28T23:01:08"
lcqc_acquired_utc <- function(x, source) {
  raw <- .lcqc_txt1(x)
  none <- list(at = NA_character_, tz_known = NA_integer_, raw = raw)
  source <- tolower(.lcqc_txt1(source) %||% NA_character_)
  if (is.na(raw) || is.na(source) || source %in% c("csv", "none")) return(none)
  source <- switch(source, shimadzu_bin = , gcd = , labsolutions = "lcd", lcsolution = , shimadzu_local = "qgd",
                   txt = , shimadzu_ascii = "ascii", andi = , netcdf = "cdf", source)
  local_out <- function(t) list(at = format(t, "%Y-%m-%dT%H:%M:%S", tz = "UTC"), tz_known = 0L, raw = raw)
  utc_out <- function(t) list(at = lcqc_now_utc(t), tz_known = 1L, raw = raw)
  #a time written as local clock time (parsed in UTC only to keep the clock value)
  dmy_hms <- function(s, fmt) as.POSIXct(s, format = fmt, tz = "UTC")
  if (source %in% c("lcd", "qgd")) {
    m <- regmatches(raw, regexec("^\\s*(\\d{1,2})\\.(\\d{1,2})\\.(\\d{4})\\s+(\\d{1,2}):(\\d{2}):(\\d{2})(\\s*\\(UTC([+-])(\\d{1,2}):?(\\d{2})\\))?", raw))[[1]]
    if (!length(m)) return(none)
    t <- dmy_hms(sprintf("%s-%s-%s %s:%s:%s", m[4], m[3], m[2], m[5], m[6], m[7]), "%Y-%m-%d %H:%M:%S")
    if (is.na(t)) return(none)
    if (source == "lcd" && nzchar(m[9])) {
      off <- (as.numeric(m[10]) * 3600 + as.numeric(m[11]) * 60) * if (m[9] == "-") -1 else 1
      return(utc_out(t - off))
    }
    return(local_out(t))
  }
  if (source == "cdf") {
    m <- regmatches(raw, regexec("^\\s*(\\d{14})(\\.\\d+)?\\s*(([+-])(\\d{2})(\\d{2}))?\\s*$", raw))[[1]]
    if (!length(m)) return(none)
    t <- dmy_hms(m[2], "%Y%m%d%H%M%S")
    if (is.na(t)) return(none)
    if (nzchar(m[4])) {
      off <- (as.numeric(m[6]) * 3600 + as.numeric(m[7]) * 60) * if (m[5] == "-") -1 else 1
      return(utc_out(t - off))
    }
    return(local_out(t))
  }
  if (source == "ascii") {
    s <- gsub("\\s+", " ", trimws(raw))
    ampm <- grepl("(AM|PM)$", s, ignore.case = TRUE)
    #the clock part is read by hand (strptime's %p depends on the locale)
    at_clock <- function(y, mo, d, tm) {
      k <- regmatches(tm, regexec("^(\\d{1,2}):(\\d{2})(:(\\d{2}))?( ?([AaPp][Mm]))?$", tm))[[1]]
      if (!length(k)) return(none)
      h <- as.integer(k[2]); mi <- as.integer(k[3]); se <- if (nzchar(k[5])) as.integer(k[5]) else 0L
      if (nzchar(k[7])) {
        if (h < 1L || h > 12L) return(none)
        h <- h %% 12L + if (toupper(k[7]) == "PM") 12L else 0L
      }
      if (h > 23L || mi > 59L || se > 59L) return(none)
      t <- dmy_hms(sprintf("%04d-%02d-%02d %02d:%02d:%02d", as.integer(y), as.integer(mo), as.integer(d), h, mi, se),
                   "%Y-%m-%d %H:%M:%S")
      if (is.na(t) || as.integer(format(t, "%d", tz = "UTC")) != as.integer(d)) none else local_out(t)
    }
    m <- regmatches(s, regexec("^(\\d{4})[-/.](\\d{1,2})[-/.](\\d{1,2})[ T](.*)$", s))[[1]]
    if (length(m)) return(at_clock(m[2], m[3], m[4], m[5]))
    m <- regmatches(s, regexec("^(\\d{1,2})([./-])(\\d{1,2})[./-](\\d{4}) (.*)$", s))[[1]]
    if (!length(m)) return(none)
    a <- as.integer(m[2]); b <- as.integer(m[4]); sep <- m[3]; tm <- m[6]
    if (ampm) {
      month <- a; day <- b
    } else if (sep == ".") {
      day <- a; month <- b
    } else if (a > 12 && b <= 12) {
      day <- a; month <- b
    } else if (b > 12 && a <= 12) {
      month <- a; day <- b
    } else if (a == b) {
      day <- a; month <- b
    } else {
      return(none)   #ambiguous day/month
    }
    return(at_clock(m[5], month, day, tm))
  }
  none
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Traces (1.2 analysis_trace, 2.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Down-sample a chromatogram for overlays
#'
#' @description Reduces a chromatogram to at most \code{n} points by keeping the minimum and the maximum of each of
#' \code{n / 2} equal time buckets, in time order, so that peak apexes (and valleys) keep their exact heights.
#'
#' @param x Times (\code{numeric}).
#' @param y Signals (\code{numeric}, the same length as \code{x}).
#' @param n The largest number of points returned (default 1,500; at least 4).
#'
#' @return A \code{data.frame(time_min, signal)} with at most \code{n} rows, ordered by time. Points with a missing time
#' or signal are dropped. A chromatogram that already has \code{n} points or fewer is returned unchanged.
#'
#' @export
#'
#' @examples
#' t <- seq(0, 10, length.out = 6000)
#' s <- exp(-(t - 5)^2 / 0.01)
#' d <- lcqc_trace_downsample(t, s)
#' c(nrow(d), max(d$signal) == max(s))
lcqc_trace_downsample <- function(x, y, n = 1500L) {
  x <- as.numeric(x); y <- as.numeric(y)
  if (length(x) != length(y)) stop("'x' and 'y' must have the same length.", call. = FALSE)
  n <- max(4L, as.integer(n))
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]; y <- y[ok]
  o <- order(x)
  x <- x[o]; y <- y[o]
  if (length(x) <= n) return(data.frame(time_min = x, signal = y))
  nb <- n %/% 2L
  b <- pmin(nb, floor((seq_along(x) - 1) * nb / length(x)) + 1)
  #index of the min and max within each bucket (ties: first)
  idx <- split(seq_along(x), b)
  keep <- unlist(lapply(idx, function(i) {
    lo <- i[which.min(y[i])]; hi <- i[which.max(y[i])]
    sort(unique(c(lo, hi)))
  }), use.names = FALSE)
  data.frame(time_min = x[keep], signal = y[keep])
}

.lcqc_trace_magic <- "LCQCTRC1"

#' @title Write and read trace files
#'
#' @description A trace file holds a down-sampled chromatogram for quick overlays: the magic text \code{LCQCTRC1}, the
#' number of points \code{n} (32-bit integer), then \code{n} times and \code{n} signals (32-bit floats), all
#' little-endian.
#'
#' @param trace A \code{list} or \code{data.frame} with \code{time_min} and \code{signal}.
#' @param file The path of the trace file.
#'
#' @return \code{lcqc_trace_write}: \code{file}, invisibly. \code{lcqc_trace_read}: a \code{data.frame(time_min,
#' signal)}.
#'
#' @details Values are stored as 32-bit floats (about 7 significant digits), plenty for an overlay. A file that does not
#' start with the magic text or is too short is an error of class \code{lcqc_trace_invalid}.
#'
#' @export
lcqc_trace_write <- function(trace, file) {
  tm <- as.numeric(trace$time_min %||% trace$time)
  sg <- as.numeric(trace$signal)
  if (length(tm) != length(sg)) stop("A trace needs as many signals as times.", call. = FALSE)
  con <- file(file, "wb")
  on.exit(close(con))
  writeBin(charToRaw(.lcqc_trace_magic), con)
  writeBin(length(tm), con, size = 4L, endian = "little")
  writeBin(tm, con, size = 4L, endian = "little")
  writeBin(sg, con, size = 4L, endian = "little")
  invisible(file)
}

#' @rdname lcqc_trace_write
#' @export
lcqc_trace_read <- function(file) {
  size <- file.size(file)
  if (is.na(size) || size < 12) .lcqc_abort("lcqc_trace_invalid", paste0("Not a trace file: ", file), path = file)
  con <- file(file, "rb")
  on.exit(close(con))
  magic <- readBin(con, "raw", 8L)
  if (!identical(rawToChar(magic), .lcqc_trace_magic)) .lcqc_abort("lcqc_trace_invalid", paste0("Not a trace file: ", file), path = file)
  n <- readBin(con, "integer", 1L, size = 4L, endian = "little")
  if (length(n) != 1L || n < 0 || size != 12 + 8 * n) .lcqc_abort("lcqc_trace_invalid", paste0("The trace file is incomplete: ", file), path = file)
  tm <- readBin(con, "numeric", n, size = 4L, endian = "little")
  sg <- readBin(con, "numeric", n, size = 4L, endian = "little")
  data.frame(time_min = tm, signal = sg)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The summary (2.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Whether an LCQC version is before 1.2.0 (the meaning of the plate numbers changed; results are outdated).
.lcqc_version_outdated <- function(v) {
  !isTRUE(tryCatch(numeric_version(as.character(v)[1]) >= "1.2.0", error = function(e) FALSE))
}

#' @title Summary of an analysis for the database
#'
#' @description Extracts from the results bundle of an analysis what the database stores: the header-level fields,
#' the final peak table, the results in long format with canonical metric codes, the raw-file hashes and a down-sampled
#' trace of the chromatogram. The same function serves a live save and the import of older files.
#'
#' @param bundle The results bundle (\code{content$results_bundle} of a file saved from LCQC 1.3.0, or
#' \code{\link{lcqc_results_bundle_legacy}(content)}); version 1 (the app) and version 2 (the headless engine,
#' \code{\link{lcqc_run_bundle}}, whose additional elements are not part of the summary) are read alike.
#' @param header The header of the analysis file (\code{lcqc_analysis_file_read(file)$header}).
#' @param trace_points The largest number of points of the trace (option \code{lcqc.db_trace_points}, default 1,500).
#'
#' @return A \code{list} with
#' \describe{
#'   \item{meta}{header-level fields: \code{analysis_uid} (from \code{header$registry}, or \code{NA}),
#'   \code{saved_at} (UTC), \code{saved_by}, \code{saved_on} (computer), \code{lcqc_version}, \code{r_version},
#'   \code{format_version}, \code{results_status} (\code{"current"}, \code{"outdated"} for files saved before LCQC 1.2.0,
#'   \code{"none"} when no metric of tab 8 was calculated), \code{report_fields} (JSON of the tab-9 report fields),
#'   \code{method_name}, \code{settings_sha256} (\code{\link{lcqc_settings_hash}}), \code{sample_name},
#'   \code{sample_id}, \code{injected_at}, \code{injected_tz_known}, \code{injected_at_raw}
#'   (\code{\link{lcqc_acquired_utc}}), \code{instrument_name}, \code{registry} (the header's registry list or
#'   \code{NULL}), \code{n_peaks_edited} and \code{n_peaks_excluded} (peaks edited by hand,
#'   \code{\link{lcqc_peak_edit_summary}}, and peaks excluded by hand; 0 for none) and \code{peak_edits_sha256} (the
#'   SHA-256 of the canonical JSON of the computing columns of the edit log, or \code{NA}).}
#'   \item{peak_edits}{only for an analysis with manual peak edits: the bundle's \code{list(log, map, counts)}.}
#'   \item{peaks_excluded}{only for an analysis with peaks excluded by hand: \code{data.frame(peak_no, rt, area_pct)}
#'   (the area share among all detected peaks).}
#'   \item{peaks}{\code{data.frame(peak_no, peak_name, rt, rt_start, rt_end, height, area, area_pct)}.}
#'   \item{results}{\code{data.frame(metric, peak_no, peak2_no, value, value_text)}, see \code{\link{lcqc_metric_map}};
#'   column-level values have \code{peak_no = 0}, single-peak values \code{peak2_no = 0}.}
#'   \item{raw_files}{\code{data.frame(seq, role, file_name, size_bytes, md5, sha256)}.}
#'   \item{trace}{\code{list(kind, n, time_min, signal, signal_unit)}: the baseline-corrected signal
#'   (\code{kind = "corrected"}) when there is one, else the signal (\code{"raw"}), down-sampled with
#'   \code{\link{lcqc_trace_downsample}}; \code{NULL} without a chromatogram.}
#' }
#'
#' @details Pure function: missing pieces are skipped, never an error. For a file saved before LCQC 1.2.0 the results
#' are not stored (their plate numbers had other names); its chromatogram, raw-file hashes, trace and header fields
#' are. Results are kept only for the peaks of the final table (after the exclusions); a pair metric needs both of its
#' peaks there. Plates per metre (\code{Nm_<method>}) are computed from each plate number and the column length.
#'
#' @seealso \code{\link{lcqc_results_bundle_legacy}}, \code{\link{lcqc_metric_map}}, \code{\link{lcqc_results_digest}}
#' @export
lcqc_analysis_summary <- function(bundle, header, trace_points = getOption("lcqc.db_trace_points", 1500L)) {
  if (!is.list(bundle)) stop("'bundle' must be a results bundle (a list).", call. = FALSE)
  if (!is.list(header)) header <- list()
  map <- lcqc_metric_map()
  reg <- if (is.list(header$registry)) header$registry else NULL
  version <- .lcqc_txt1(header$lcqc_version)
  outdated <- .lcqc_version_outdated(version)
  metric_elements <- c("tplate", "res", "sepf", "pv", "retf", "addmets")
  ran <- vapply(metric_elements, function(e) is.data.frame(bundle[[e]]) && nrow(bundle[[e]]) > 0, logical(1))
  status <- if (outdated) "outdated" else if (!any(ran)) "none" else "current"

  #peaks
  pk_cols <- c("peak_no", "peak_name", "rt", "rt_start", "rt_end", "height", "area", "area_pct")
  peaks <- data.frame(peak_no = integer(), peak_name = character(), rt = numeric(), rt_start = numeric(),
                      rt_end = numeric(), height = numeric(), area = numeric(), area_pct = numeric(),
                      stringsAsFactors = FALSE)
  bp <- bundle$peaks
  if (!outdated && is.data.frame(bp) && nrow(bp) && "peak_no" %in% names(bp)) {
    for (k in setdiff(pk_cols, names(bp))) bp[[k]] <- NA
    peaks <- data.frame(peak_no = as.integer(bp$peak_no), peak_name = as.character(bp$peak_name),
                        rt = as.numeric(bp$rt), rt_start = as.numeric(bp$rt_start), rt_end = as.numeric(bp$rt_end),
                        height = as.numeric(bp$height), area = as.numeric(bp$area), area_pct = as.numeric(bp$area_pct),
                        stringsAsFactors = FALSE)
    peaks <- peaks[!is.na(peaks$peak_no) & !duplicated(peaks$peak_no), , drop = FALSE]
    peaks <- peaks[order(peaks$peak_no), , drop = FALSE]
    rownames(peaks) <- NULL
  }

  #results
  results <- data.frame(metric = character(), peak_no = integer(), peak2_no = integer(), value = numeric(),
                        value_text = character(), stringsAsFactors = FALSE)
  if (!outdated) {
    pieces <- list()
    for (el in c("retf", "tplate", "asym", "detect", "res", "sepf", "pv")) {
      pieces[[el]] <- .lcqc_element_results(el, .lcqc_results_df(bundle[[el]]), map)
    }
    #plates per metre from each plate number and the column length
    len <- .lcqc_num1(bundle$column$len_mm)
    tp <- .lcqc_results_df(bundle$tplate)
    if (is.finite(len) && len > 0 && is.data.frame(tp) && "peak" %in% names(tp)) {
      for (m in .lcqc_plate_methods) {
        cn <- paste0("N_", m)
        if (!cn %in% names(tp)) next
        pieces[[paste0("nm_", m)]] <- data.frame(metric = paste0("Nm_", m), peak_no = as.integer(tp$peak),
                                                 peak2_no = 0L, value = as.numeric(tp[[cn]]) / (len / 1000),
                                                 value_text = NA_character_)
      }
    }
    #gradient peak capacity from the widths at half height of the plate step and the gradient time (chrom_tplate 'tg')
    tg <- .lcqc_num1(.lcqc_setting_val(.lcqc_path_get(bundle$settings, c("perf", "tplate", "tg"))))
    if (is.finite(tg) && tg > 0 && is.data.frame(tp) && "W50" %in% names(tp)) {
      pc <- .lcqc_pcap(tp$W50, tg)$pcap
      if (is.finite(pc)) pieces$pcap <- data.frame(metric = "pcap", peak_no = 0L, peak2_no = 0L, value = pc, value_text = NA_character_)
    }
    #additional column metrics (long table metric / value)
    am <- .lcqc_results_df(bundle$addmets)
    if (is.data.frame(am) && all(c("metric", "value") %in% names(am)) && nrow(am)) {
      mm <- map[map$element == "addmets", ]
      code <- mm$metric[match(as.character(am$metric), mm$column)]
      other <- is.na(code)
      code[other] <- paste0("addmets.", gsub("[^A-Za-z0-9]+", "_", tolower(as.character(am$metric[other]))))
      pieces$addmets <- data.frame(metric = code, peak_no = 0L, peak2_no = 0L,
                                   value = suppressWarnings(as.numeric(as.character(am$value))), value_text = NA_character_)
    }
    #column and conditions
    colv <- bundle$column
    cm <- map[map$element == "column", ]
    for (i in seq_len(nrow(cm))) {
      v <- .lcqc_num1(colv[[cm$column[i]]])
      if (!is.na(v)) pieces[[paste0("col_", cm$metric[i])]] <- data.frame(metric = cm$metric[i], peak_no = 0L,
                                                                          peak2_no = 0L, value = v, value_text = NA_character_)
    }
    cond <- bundle$conditions
    if (is.na(.lcqc_num1(colv$flow))) {
      v <- .lcqc_num1(cond$flow)
      if (!is.na(v)) pieces$cond_flow <- data.frame(metric = "flow", peak_no = 0L, peak2_no = 0L, value = v, value_text = NA_character_)
    }
    km <- map[map$element == "conditions", ]
    for (i in seq_len(nrow(km))) {
      txt <- .lcqc_txt1(cond[[km$column[i]]])
      if (is.na(txt)) next
      v <- .lcqc_num1(txt)
      pieces[[paste0("cond_", km$metric[i])]] <- data.frame(metric = km$metric[i], peak_no = 0L, peak2_no = 0L,
                                                            value = v, value_text = if (is.na(v)) txt else NA_character_)
    }
    pieces$n_peaks <- data.frame(metric = "n_peaks", peak_no = 0L, peak2_no = 0L, value = nrow(peaks), value_text = NA_character_)
    results <- do.call(rbind, c(list(results), unname(pieces)))
    #only the peaks of the final table (pairs: both peaks)
    if (nrow(peaks)) {
      keep <- results$peak_no == 0L | (results$peak_no %in% peaks$peak_no &
                                         (results$peak2_no == 0L | results$peak2_no %in% peaks$peak_no))
      results <- results[keep, , drop = FALSE]
    }
    results$value[!is.finite(results$value)] <- NA_real_
    results <- results[!duplicated(results[, c("metric", "peak_no", "peak2_no")]), , drop = FALSE]
    results <- results[order(results$metric, results$peak_no, results$peak2_no, method = "radix"), , drop = FALSE]
    rownames(results) <- NULL
  }

  #raw files
  raw <- bundle$raw_files
  raw_files <- data.frame(seq = integer(), role = character(), file_name = character(), size_bytes = numeric(),
                          md5 = character(), sha256 = character(), stringsAsFactors = FALSE)
  if (is.data.frame(raw) && nrow(raw)) {
    raw_files <- data.frame(seq = as.integer(raw$seq %||% seq_len(nrow(raw))), role = as.character(raw$role %||% "chromatogram"),
                            file_name = as.character(raw$file_name), size_bytes = as.numeric(raw$size_bytes),
                            md5 = as.character(raw$md5), sha256 = as.character(raw$sha256), stringsAsFactors = FALSE)
    raw_files <- raw_files[!is.na(raw_files$sha256) & nchar(raw_files$sha256) == 64, , drop = FALSE]
    rownames(raw_files) <- NULL
  }

  #trace
  trace <- NULL
  ch <- bundle$chromatogram
  if (is.data.frame(ch) && nrow(ch) && all(c("time", "signal") %in% names(ch))) {
    corr <- if ("corrected" %in% names(ch)) as.numeric(ch$corrected) else NA
    use_corr <- any(!is.na(corr))
    ds <- lcqc_trace_downsample(ch$time, if (use_corr) corr else ch$signal, n = trace_points)
    trace <- list(kind = if (use_corr) "corrected" else "raw", n = nrow(ds), time_min = ds$time_min,
                  signal = ds$signal, signal_unit = .lcqc_txt1(bundle$signal_unit))
  }

  #header-level fields
  md <- if (is.list(bundle$metadata)) bundle$metadata else list()
  inj <- lcqc_acquired_utc(md$acquired_raw, md$acquired_source)
  rpr <- if (is.list(bundle$settings) && is.list(bundle$settings$rpr)) bundle$settings$rpr else list()
  tp_fields <- rpr[intersect(.lcqc_tpars_fields, names(rpr))]
  tp_fields <- lapply(tp_fields, function(v) if (is.null(v) || !length(v)) NULL else v)
  names(tp_fields) <- sub("^tpars_", "", names(tp_fields))
  tp_fields <- Filter(Negate(is.null), tp_fields)
  meta <- list(
    analysis_uid = .lcqc_txt1(reg$analysis_uid),
    saved_at = .lcqc_header_time_utc(header$saved_at),
    saved_by = .lcqc_txt1(header$saved_by),
    saved_on = .lcqc_txt1(header$computer),
    lcqc_version = version,
    r_version = .lcqc_txt1(header$r_version),
    format_version = as.integer(.lcqc_num1(header$format_version) %||% NA),
    results_status = status,
    report_fields = if (length(tp_fields)) .lcqc_canonical_json(tp_fields) else NA_character_,
    method_name = .lcqc_txt1(reg$method),
    settings_sha256 = lcqc_settings_hash(bundle$settings),
    sample_name = .lcqc_txt1(md$sample_name),
    sample_id = .lcqc_txt1(md$sample_id),
    injected_at = inj$at,
    injected_tz_known = inj$tz_known,
    injected_at_raw = inj$raw,
    instrument_name = .lcqc_txt1(md$instrument_name),
    registry = reg)
  #manual peak edits and exclusions (PE4): counts (0 = none) and the hash of the log's computing columns
  pe <- if (is.list(bundle$peak_edits)) bundle$peak_edits else NULL
  n_ed <- if (is.list(pe$counts)) .lcqc_num1(pe$counts$n_peaks) else NA_real_
  if (!is.null(pe) && is.na(n_ed)) n_ed <- if (is.data.frame(pe$log)) nrow(pe$log) else 0
  meta$n_peaks_edited <- as.integer(if (is.null(pe)) 0L else n_ed)
  meta$n_peaks_excluded <- as.integer(.lcqc_num1(bundle$peaks_excluded) %|na|% 0L)
  meta$peak_edits_sha256 <- .lcqc_peak_edits_sha256(pe)
  out <- list(meta = meta, peaks = peaks, results = results, raw_files = raw_files, trace = trace)
  if (!is.null(pe)) out$peak_edits <- pe
  if (is.data.frame(bundle$peaks_excluded_peaks)) out$peaks_excluded <- bundle$peaks_excluded_peaks
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Results digest (4.6 modified detection)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Fingerprint of the results of an analysis
#'
#' @description Computes a SHA-256 over the peak table and the results of an analysis in canonical form, so that the
#' results of an analysis open in the app can be compared with those stored in the database.
#'
#' @param peaks The peak table (\code{lcqc_analysis_summary()$peaks}, or the rows of \code{analysis_peak}).
#' @param results The results (\code{lcqc_analysis_summary()$results}, or the rows of \code{analysis_result}).
#'
#' @return A \code{character} string of 64 hexadecimal characters.
#'
#' @details Peaks are sorted by \code{peak_no} and results by \code{metric}, \code{peak_no} and \code{peak2_no};
#' numbers are rounded to 10 significant digits (so a value that went through the database compares equal), missing
#' values written as \code{NA}. Extra columns (such as \code{analysis_id}) are ignored.
#'
#' @export
lcqc_results_digest <- function(peaks, results) {
  fmt <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    out <- sprintf("%.10g", signif(x, 10))
    out[is.na(x)] <- "NA"
    out
  }
  txt <- function(x) { x <- enc2utf8(as.character(x)); x[is.na(x)] <- "NA"; x }
  lines <- "P"
  if (is.data.frame(peaks) && nrow(peaks)) {
    p <- peaks[order(as.integer(peaks$peak_no)), , drop = FALSE]
    g <- function(k) if (k %in% names(p)) p[[k]] else rep(NA, nrow(p))
    lines <- c(lines, paste(as.integer(p$peak_no), txt(g("peak_name")), fmt(g("rt")), fmt(g("rt_start")),
                            fmt(g("rt_end")), fmt(g("height")), fmt(g("area")), fmt(g("area_pct")), sep = "\x1f"))
  }
  lines <- c(lines, "R")
  if (is.data.frame(results) && nrow(results)) {
    r <- results[order(as.character(results$metric), as.integer(results$peak_no), as.integer(results$peak2_no),
                       method = "radix"), , drop = FALSE]
    vt <- if ("value_text" %in% names(r)) r$value_text else rep(NA, nrow(r))
    lines <- c(lines, paste(txt(r$metric), as.integer(r$peak_no), as.integer(r$peak2_no), fmt(r$value), txt(vt),
                            sep = "\x1f"))
  }
  lcqc_sha256(text = paste(lines, collapse = "\n"))
}
