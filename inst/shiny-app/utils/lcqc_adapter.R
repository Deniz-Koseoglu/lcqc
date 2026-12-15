# utils/lcqc_adapter.R


source(system.file("shiny-app", "utils", "messages.R", package = "lcqc"))


# Split a list of numbers typed by the user ("254, 280 330", "254nm, 280 nm",
# "m/z 93; 136") into tokens. Commas, semicolons and spaces separate entries;
# the unit words "nm" and "m/z" are allowed and ignored.
.num_list_tokens <- function(txt) {
  if (is.null(txt) || length(txt) != 1 || is.na(txt) || !nzchar(trimws(txt))) return(character(0))
  s <- gsub("m\\s*/?\\s*z|nm|нм", " ", txt, ignore.case = TRUE)
  tok <- unlist(strsplit(trimws(s), "[,;[:space:]]+"))
  tok[nzchar(tok)]
}

# Parse a comma/space-separated list of numbers ("254, 280 330") -> numeric
# vector, or NULL when empty/invalid. Entries that are not numbers are left
# out; invalid_num_tokens() returns them so the app can tell the user.
parse_num_list <- function(txt) {
  v <- suppressWarnings(as.numeric(.num_list_tokens(txt)))
  v <- v[is.finite(v)]
  if (length(v)) unique(v) else NULL
}

# Entries of a typed number list that are not numbers (e.g. "250-260", "abc").
invalid_num_tokens <- function(txt) {
  tok <- .num_list_tokens(txt)
  tok[!is.finite(suppressWarnings(as.numeric(tok)))]
}

# Reads any instrument file chosen in the "Instrument File" data source:
# Shimadzu ASCII (.txt) and binary (.lcd/.gcd/.qgd) via read_shim(), and
# ANDI/AIA (.cdf) via read_andi(). For binary PDA/GC-MS files,
# 'wavelengths' / 'mz' (numeric vectors or NULL) select the extracted channels,
# and 'pda = TRUE' also returns the decoded PDA matrix (element 'pda'), from
# which other wavelengths can be extracted later without decoding the file
# again (see the binary-file cache below).
# 'name' is the file name the user chose (Shiny stores uploads as e.g.
# "<tmp>/0.lcd"); it replaces that temporary name in the 'Data File Name'
# metadata of binary/ANDI files and in reader messages. Warnings from the
# binary and ANDI readers (e.g. a wavelength outside the recorded PDA range,
# a missing time axis) are shown as notifications when 'notify_warnings' is
# TRUE, and muffled otherwise. 'mz' is also used for ANDI-MS (.cdf) files.
# tr(text) translates the app's own messages (identity by default): the
# 'Error reading instrument file:' prefix and the messages for damaged files
# and for files that are not instrument files.
# 'seen' (an environment, optional) records the reader warnings already
# shown: a warning is then shown once for a file read with the same
# wavelength / m/z lists and mode, not again when the file is read again
# (e.g. after a read option is changed). The 'no chromatogram' notice is not
# affected: it is shown at every read that finds no chromatogram.
ad_read_shim <- function(file, ptable, simtable, pnames, pcas, metadata, mode, sep, decsep, fix_names, fil_cols, trange, session,
                         wavelengths = NULL, mz = NULL, name = NULL, notify_warnings = TRUE, pda = FALSE,
                         tr = function(x) x, seen = NULL) {
  has_name <- !is.null(name) && length(name) == 1 && !is.na(name) && nzchar(name)
  shown <- if (has_name) name else basename(file)
  user_msg <- function(msg) {
    if (has_name) msg <- gsub(paste0("'", basename(file), "'"), paste0("'", name, "'"), msg, fixed = TRUE)
    msg
  }
  seen_key <- paste(file, paste(wavelengths, collapse = ","), paste(mz, collapse = ","), paste(mode, collapse = ","))
  warn <- function(msg) ad_warn_once(session, msg, seen, seen_key)
  notify <- function(w) {
    if (isTRUE(notify_warnings)) warn(tr_reader_msg(user_msg(conditionMessage(w)), tr))
    invokeRestart("muffleWarning")
  }
  tryCatch({
    fmt <- chrom_format(file)
    if (identical(fmt, "andi") || identical(fmt, "shimadzu_bin")) {
      res <- withCallingHandlers(
        if (identical(fmt, "andi")) {
          read_andi(file = file, ptable = ptable, metadata = metadata,
                    fix_names = fix_names, trange = trange, mz = mz)
        } else {
          read_shim_bin(file = file, ptable = ptable, pnames = pnames, metadata = metadata,
                        wavelengths = if (length(wavelengths)) wavelengths else "method",
                        mz = mz, fix_names = fix_names, trange = trange, pda = isTRUE(pda))
        },
        warning = notify)
      # The readers name binary/ANDI files by basename(file). Shimadzu ASCII
      # exports keep the instrument's original path from their header, so
      # the read_shim() branch below is left unchanged.
      if (has_name && is.list(res$metadata)) res$metadata[["Data File Name"]] <- name
      res
    } else if (!identical(fmt, "shimadzu_ascii")) {
      # A file named like a Shimadzu data file (.lcd/.gcd/.qgd) that does not
      # read as one is empty or overwritten (e.g. zero-filled): damaged, not
      # of another kind.
      ext <- tolower(tools::file_ext(if (has_name) name else file))
      if (ext %in% c("lcd", "gcd", "qgd")) {
        stop(structure(class = c("lcqc_damaged_file", "error", "condition"),
                       list(message = paste0("'", shown, "' is truncated or damaged (it is empty or does not start like a Shimadzu data file)."),
                            call = NULL)))
      }
      # Anything else (a plain text table, unknown binary, netCDF-4/HDF5,
      # other vendors' raw files) would only give a cryptic error from the
      # text reader.
      stop(structure(class = c("lcqc_unsupported_file", "error", "condition"),
                     list(message = sprintf(ad_msg_unsupported, shown), call = NULL)))
    } else {
      res <- read_shim(
        file = file,
        ptable = ptable,
        simtable = simtable,
        pnames = pnames,
        pcas = pcas,
        metadata = metadata,
        mode = mode,
        sep = sep,
        decsep = decsep,
        fix_names = fix_names,
        fil_cols = fil_cols,
        trange = trange
      )
      # No chromatogram: read with the wrong Chromatogram Mode, or an export
      # that holds none (only peak tables or PDA 3D data). The mode is named
      # as a possible cause only when the file looks like another mode.
      # Shown at every such read (not once per file like the reader
      # warnings): it explains the result of the user's current choice, e.g.
      # the same wrong mode chosen again later.
      if (isTRUE(notify_warnings) && is.list(res) && !is.list(res$chromatogram)) {
        det <- tryCatch(detect_shimadzu_mode(file), error = function(e) NULL)
        tpl <- if (!is.null(det) && identical(det, mode)) ad_msg_no_chrom_in_file else ad_msg_no_chrom
        show_warning(session, tr_sprintf(tr, tpl, shown))
      }
      res
    }
  }, error = function(e) {
    msg <- if (inherits(e, "lcqc_unsupported_file")) {
      tr_sprintf(tr, ad_msg_unsupported, shown)
    } else if (inherits(e, "lcqc_read_settings")) {
      # a Column / Decimal Separator chosen that does not fit the file
      message(user_msg(conditionMessage(e)))
      tr_sprintf(tr, if (identical(e$setting, "decsep")) ad_msg_wrong_decsep else ad_msg_wrong_sep, shown)
    } else if (inherits(e, "lcqc_damaged_file")) {
      message(user_msg(conditionMessage(e)))  # the technical detail goes to the console
      tr_sprintf(tr, ad_msg_damaged, shown)
    } else if (identical(conditionMessage(e), "Chromatogram not found!")) {
      # no chromatogram and no table requested: the same plain notice as when a table is read
      det <- tryCatch(detect_shimadzu_mode(file), error = function(e2) NULL)
      tr_sprintf(tr, if (!is.null(det) && identical(det, mode)) ad_msg_no_chrom_in_file else ad_msg_no_chrom, shown)
    } else {
      paste(tr("Error reading instrument file:"), tr_reader_msg(user_msg(conditionMessage(e)), tr))
    }
    show_error(session, msg)
    return(NULL)
  })
}

# Messages of ad_read_shim() (English source texts of the translations; '%s'
# is the file name).
ad_msg_unsupported <- paste(
  "'%s' is not a supported instrument file. Supported are Shimadzu .lcd, .gcd and .qgd files,",
  "Shimadzu ASCII (.txt) exports and ANDI/AIA (.cdf) exports. For a simple two-column table, choose the 'CSV File' data source.")
ad_msg_damaged <- "'%s' is truncated or damaged. It may be an incomplete copy: please copy the original file again."
ad_msg_wrong_sep <- "'%s' could not be read with the Column Separator chosen: the file uses another one. Set the Column Separator to Auto-detect and load the file again."
ad_msg_wrong_decsep <- "'%s' could not be read with the Decimal Separator chosen: the numbers in the file use another one. Set the Decimal Separator to Auto-detect and load the file again."
ad_msg_no_chrom <- "No chromatogram was found in '%s'. Check that the Chromatogram Mode (GC-FID, GC-MS or HPLC) matches the file."
ad_msg_no_chrom_in_file <- "'%s' contains no chromatogram: the export holds only tables (or PDA 3D data), or it is incomplete. Export the chromatogram again, or load the instrument's own data file (.lcd, .gcd or .qgd)."

# Show a warning, once per key when 'seen' (an environment) is given: a
# message already shown for 'key' (e.g. a file and its read lists) is not
# shown again.
ad_warn_once <- function(session, msg, seen = NULL, key = "") {
  if (is.environment(seen)) {
    k <- paste(key, msg, sep = "\r")
    if (isTRUE(seen[[k]])) return(invisible(FALSE))
    assign(k, TRUE, envir = seen)
  }
  show_warning(session, msg)
  invisible(TRUE)
}

# sprintf() on the translation of 'template'; the English template is used if
# the translation does not fit the arguments.
tr_sprintf <- function(tr, template, ...) {
  out <- tryCatch(suppressWarnings(sprintf(tr(template), ...)), error = function(e) NULL)
  if (is.character(out) && length(out) == 1 && !is.na(out)) out else sprintf(template, ...)
}

# English templates of the reader messages (warnings and errors of
# read_shim_bin(), read_andi() and extract_pda_chroms()) that have
# translations, from www/i18n/messages_readers.json; '%s' stands for any text.
reader_msg_templates <- local({
  f <- system.file("shiny-app", "www", "i18n", "messages_readers.json", package = "lcqc")
  tpl <- if (nzchar(f)) tryCatch(jsonlite::read_json(f)$translation, error = function(e) list()) else list()
  vapply(tpl, function(i) if (is.character(i$en)) i$en else NA_character_, "")
})

# Translation of a reader message: the template that matches the whole message
# (the one with the most fixed text if several do) is translated with tr() and
# filled with the parts of the message; any other message is returned as it is.
tr_reader_msg <- function(msg, tr = function(x) x, templates = reader_msg_templates) {
  if (!is.character(msg) || length(msg) != 1 || is.na(msg)) return(msg)
  best <- NULL
  for (tpl in templates[!is.na(templates)]) {
    rx <- paste0("^", gsub("%s", "(.*?)", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", tpl), fixed = TRUE), "$")
    m <- regmatches(msg, regexec(rx, msg, perl = TRUE))[[1]]
    fixed <- nchar(gsub("%s", "", tpl, fixed = TRUE))
    if (length(m) && (is.null(best) || fixed > best$fixed)) best <- list(tpl = tpl, parts = as.list(m[-1]), fixed = fixed)
  }
  if (is.null(best)) msg else do.call(tr_sprintf, c(list(tr, best$tpl), lapply(best$parts, tr_ptable_label, tr = tr)))
}

# Notes that read_shim_bin() adds to the names of peak tables LabSolutions
# integrated on spectrally processed PDA chromatograms (English source texts
# of their translations). The table names themselves stay as they are (they
# identify the tables); where a name is shown, tr_ptable_label() shows the
# note in the user's language.
ptable_name_notes <- c("processed: i-DReC/i-PDeA II", "i-PDeA II deconvolution")
tr_ptable_label <- function(x, tr = function(x) x) {
  if (!is.character(x) || !length(x)) return(x)
  for (n in ptable_name_notes) {
    has <- grepl(paste0("(", n, ")"), x, fixed = TRUE)
    if (any(has)) {
      t_n <- tryCatch(tr(n), error = function(e) n)
      if (!is.character(t_n) || length(t_n) != 1 || is.na(t_n)) t_n <- n
      x[has] <- gsub(paste0("(", n, ")"), paste0("(", t_n, ")"), x[has], fixed = TRUE)
    }
  }
  x
}

# Texts the readers return in place of a table or list that was not read or
# not found (e.g. 'pnames' of a .qgd file). They are not data.
reader_placeholders <- c("No chromatogram was found.", "No peak table was found.", "The peak table was not retrieved.",
                         "Peak names were not retrieved.", "Peak CAS numbers were not retrieved.",
                         "MS Similarity Table was not retrieved.", "Metadata was not retrieved.")
is_reader_placeholder <- function(x) is.character(x) && length(x) == 1 && x %in% reader_placeholders

# Text shown when peak detection (or another processing step) stops with an
# error. lcqc stops with a plain-language message of class
# 'lcqc_detect_error' when the data do not allow detection (e.g. a constant
# signal, or no data points in the RT window); such a message is shown on
# its own, translated. Any other error is unexpected: its message is shown
# after the translated 'prefix'.
lcqc_error_text <- function(e, tr = function(x) x,
                            prefix = "Peak detection stopped because of an unexpected error. Details:") {
  msg <- conditionMessage(e)
  if (inherits(e, c("lcqc_detect_error", "lcqc_damaged_file"))) tr(msg) else paste(tr(prefix), msg)
}

# PDA chromatograms at 'wavelengths' from a decoded PDA matrix (4 nm
# bandwidth and a Max Plot, as read_shim_bin() gives for user wavelengths).
# Warnings (a wavelength outside the recorded range) become notifications,
# once per 'seen_key' and wavelength list when 'seen' is given (see
# ad_read_shim()).
ad_extract_pda <- function(pda, wavelengths, fix_names, session, tr = function(x) x, seen = NULL, seen_key = "") {
  withCallingHandlers(
    extract_pda_chroms(pda, wavelengths = wavelengths, bw = 4, maxplot = TRUE, fix_names = fix_names),
    warning = function(w) {
      # same key as ad_read_shim() reading the file with these wavelengths
      ad_warn_once(session, tr_reader_msg(conditionMessage(w), tr), seen,
                   paste(seen_key, paste(wavelengths, collapse = ","), "", ""))
      invokeRestart("muffleWarning")
    })
}

# ---- Shimadzu binary files: decode once, serve later changes from memory ----
#
# Decoding a binary file takes seconds: above all the PDA spectra of an .lcd
# and the raw scans of a .qgd (extracted-ion chromatograms). The app decodes
# a file once and keeps the result in a cache made by bin_cache_new() (one per
# session, holding ONE file), so that later changes do not decode it again:
#   - PDA wavelengths: chromatograms at other wavelengths are extracted from
#     the kept PDA matrix (extract_pda_chroms()). Going back to the method
#     channels after other wavelengths needs one new decode.
#   - GC-MS ions: extracted-ion chromatograms are kept per m/z value, so a new
#     list only reads the m/z values not seen before for this file.
#   - RT window: applied to the decoded data (bin_apply_trange()).
# Every result is identical to what read_shim_bin() returns for the same
# settings. The cache is keyed by the file (path, size, modification time)
# and the read options that change the decoded result; another file or
# another option value clears it before the next decode, so at most one
# file's data are held. A PDA matrix larger than
# getOption("lcqc.app.max_pda_cache_mb", 1024) MB is not kept: wavelength
# changes on such a file decode it again.

# TRUE for a Shimadzu binary (.lcd/.gcd/.qgd) file.
is_shim_binary <- function(path) {
  identical(tryCatch(chrom_format(path), error = function(e) NA_character_), "shimadzu_bin")
}

bin_cache_new <- function() {
  cache <- new.env(parent = emptyenv())
  cache$stamp <- 0
  bin_cache_clear(cache)
}

# Forget the cached file (frees its PDA matrix).
bin_cache_clear <- function(cache) {
  had_pda <- is.matrix(cache$pda)
  cache$key <- NULL; cache$res <- NULL; cache$pda <- NULL
  cache$kind <- NULL; cache$spec <- NULL; cache$eic <- list()
  if (had_pda) invisible(gc(verbose = FALSE))
  invisible(cache)
}

# Identity of a file plus the read options that change the decoded result.
bin_cache_key <- function(path, opts) {
  fi <- file.info(path, extra_cols = FALSE)
  list(path = normalizePath(path, winslash = "/", mustWork = FALSE),
       size = fi$size, mtime = as.numeric(fi$mtime), opts = opts)
}

# Store a decode (read_shim_bin(..., pda = TRUE, trange = NA) result, or NULL
# if it failed) for 'key'. 'wavelengths' / 'mz' are the lists it was read
# with (NULL = method channels / TIC only).
bin_cache_store <- function(cache, key, res, wavelengths = NULL, mz = NULL) {
  same_file <- identical(cache$key, key)
  pda <- if (is.list(res)) res$pda else NULL
  if (is.list(res)) res$pda <- NULL
  kind <- if (!is.list(res) || !length(res$chromatogram)) {
    NULL
  } else if (is.matrix(pda)) {
    "pda"
  } else if (identical(names(res$chromatogram)[1], "TIC") &&
             isTRUE(names(res$chromatogram[[1]])[1] %in% c("Ret.Time", "Ret_Time"))) {
    "gcms"
  } else "other"
  max_mb <- suppressWarnings(as.numeric(getOption("lcqc.app.max_pda_cache_mb", 1024)))
  if (is.matrix(pda) && isTRUE(length(pda) * 8 / 1024^2 > max_mb)) pda <- NULL
  if (!same_file) cache$eic <- list()
  cache$key <- key; cache$res <- res; cache$pda <- pda; cache$kind <- kind
  # Number of 2D-detector chromatograms the file can give (see bin_pda_rebuild())
  cache$n2d <- if (identical(kind, "pda")) tryCatch(bin_2d_count(key$path), error = function(e) NA_integer_) else NULL
  cache$spec <- if (identical(kind, "pda")) wavelengths else if (identical(kind, "gcms")) mz else NULL
  if (identical(kind, "gcms")) bin_eic_store(cache, res, mz)
  cache$stamp <- cache$stamp + 1
  invisible(cache)
}

# Extracted-ion chromatograms are named sprintf("%.2f", mz) by the reader;
# they are cached under the exact m/z value.
bin_mz_key <- function(mz) sprintf("%.17g", mz)

# Keeps at most about 'max_mb' MB of them (the most recently added); a view
# that needs an evicted one reads the file again.
bin_eic_store <- function(cache, res, mz, max_mb = 64) {
  nm <- sprintf("%.2f", mz)
  if (!length(mz) || anyDuplicated(nm)) return(invisible(cache))
  for (i in seq_along(mz)) {
    x <- res$chromatogram[[nm[i]]]
    if (is.data.frame(x)) cache$eic[[bin_mz_key(mz[i])]] <- x
  }
  sz <- vapply(cache$eic, function(x) as.numeric(nrow(x)) * ncol(x) * 8, numeric(1))
  cache$eic <- cache$eic[rev(cumsum(rev(sz)) <= max_mb * 1024^2)]
  invisible(cache)
}

# Result for the PDA wavelengths 'wl' (NULL = method channels) of the cached
# .lcd file. decode(wl) reads the file again and returns read_shim_bin()'s
# list with 'pda' (or NULL); extract(pda, wl) returns extract_pda_chroms().
bin_pda_view <- function(cache, wl, decode, extract) {
  if (identical(wl, cache$spec)) return(cache$res)
  if (length(wl) && is.matrix(cache$pda)) {
    v <- tryCatch(bin_pda_rebuild(cache$res, cache$pda, wl, extract, n2d = cache$n2d), error = function(e) NULL)
    if (!is.null(v)) return(v)
  }
  # Method channels after other wavelengths (their table is read from the
  # file), or no PDA matrix kept: decode again, and keep that decode.
  res <- decode(wl)
  if (is.null(res)) return(NULL)
  bin_cache_store(cache, cache$key, res, wavelengths = wl)
  cache$res
}

# Replace the PDA chromatograms of 'res' (they follow those of the 2D
# detectors and end with the Max Plot) by those at 'wl'. When the file has
# no 2D detector, the first chromatogram also gives the last metadata
# entries (interval, points, times, wavelength, bandwidth); they are updated
# as read_shim_bin() sets them. Returns NULL if 'res' does not have the
# expected layout (the caller then decodes the file again).
# PDA chromatograms are recognised by their names (a wavelength, e.g. "254",
# "250 (PDA-Ch1)" for two channels at one wavelength, or "Max Plot") and
# their time axis (that of the Max Plot). 'n2d' is the number of 2D-detector
# chromatograms the file can give (bin_2d_count()); unless the names give the
# same number (a detector named like a wavelength, on the PDA time axis, does
# not), the layout is not trusted.
bin_pda_rebuild <- function(res, pda, wl, extract, n2d = NULL) {
  ch <- res$chromatogram
  mp <- ch[["Max Plot"]]
  if (!is.data.frame(mp) || !ncol(mp)) return(NULL)
  is_pda <- vapply(seq_along(ch), function(i) {
    nm <- names(ch)[i]
    identical(nm, "Max Plot") ||
      ((!is.na(suppressWarnings(as.numeric(nm))) || grepl("^[0-9.]+ \\(PDA-Ch[0-9]+\\)$", nm)) &&
         is.data.frame(ch[[i]]) && identical(ch[[i]][[1]], mp[[1]]))
  }, logical(1))
  n2d_names <- sum(!is_pda)
  if (!is.null(n2d) && !isTRUE(n2d_names == n2d)) return(NULL)
  n2d <- n2d_names
  if (!identical(is_pda, rep(c(FALSE, TRUE), c(n2d, length(ch) - n2d)))) return(NULL)
  new <- extract(pda, wl)
  if (!is.list(new) || !length(new)) return(NULL)
  res$chromatogram <- c(ch[seq_len(n2d)], new)
  if (n2d == 0 && is.list(res$metadata)) {
    md <- bin_pda_meta(res$metadata, names(ch)[1], new, wl, pda)
    if (is.null(md)) return(NULL)
    res$metadata <- md
  }
  res
}

# Metadata with the entries of the first chromatogram replaced (see
# bin_pda_rebuild()). 'old_first' is the name of the chromatogram they were
# taken from.
bin_pda_meta <- function(meta, old_first, new, wl, pda) {
  keys <- if (identical(old_first, "Max Plot")) {
    c("Interval(msec)", "# of Points", "Intensity Units", "Wavelength(nm)")
  } else {
    c("Interval(msec)", "# of Points", "Start Time(min)", "End Time(min)", "Intensity Units",
      "Wavelength(nm)", "Bandwidth(nm)")
  }
  k <- length(meta) - length(keys)
  if (k < 0 || !identical(names(meta)[k + seq_along(keys)], keys)) return(NULL)
  interval <- meta[[k + 1]]
  nm <- names(new)[1]
  x <- new[[1]]
  info <- if (identical(nm, "Max Plot")) {
    lam <- as.numeric(colnames(pda))
    list("Interval(msec)" = interval, "# of Points" = nrow(x), "Intensity Units" = "uAU",
         "Wavelength(nm)" = paste0(min(lam), "-", max(lam)))
  } else {
    # the reader names a chromatogram as.character(round(w, 2)); the last
    # wavelength of that name is the one it keeps
    w <- wl[as.character(round(wl, 2)) == nm]
    if (!length(w)) return(NULL)
    list("Interval(msec)" = interval, "# of Points" = nrow(x),
         "Start Time(min)" = round(min(x[[1]]), 4), "End Time(min)" = round(max(x[[1]]), 4),
         "Intensity Units" = "uAU", "Wavelength(nm)" = w[length(w)], "Bandwidth(nm)" = 4)
  }
  # numbers written out in full, as read_shim_bin() writes them ("0.0006", not "6e-04")
  c(meta[seq_len(k)], lapply(info, function(v) if (is.double(v)) format(v, digits = 15, scientific = FALSE, trim = TRUE) else as.character(v)))
}

# Number of 2D-detector chromatograms (UV-Vis, RID, ...) read_shim_bin() can
# give for a Shimadzu .lcd file: its 'Chromatogram Ch<k>' streams that hold
# data. (A channel the reader cannot decode is skipped with a warning, so the
# decoded file may have fewer; bin_pda_rebuild() then decodes again.)
bin_2d_count <- function(path) {
  cfb <- lcqc:::.cfb_open(path)
  s <- cfb$streams
  sum(grepl("^LSS Raw Data/Chromatogram Ch\\d+$", s$path) & s$size >= 48)
}

# Result for the m/z list 'mz' (NULL = TIC only) of the cached .qgd file:
# the TIC plus the extracted-ion chromatograms in the order of 'mz'.
# decode(mz) reads the file for those m/z values (read_shim_bin() list, or
# NULL); it is called only for values not cached yet.
bin_gcms_view <- function(cache, mz, decode) {
  if (identical(mz, cache$spec)) return(cache$res)
  res <- cache$res
  nm <- sprintf("%.2f", mz)
  ok <- identical(names(res$chromatogram)[1], "TIC") && !anyDuplicated(nm)
  if (ok) {
    miss <- mz[!bin_mz_key(mz) %in% names(cache$eic)]
    if (length(miss)) {
      r <- decode(miss)
      if (is.null(r)) return(NULL)
      bin_eic_store(cache, r, miss)
    }
    eic <- lapply(bin_mz_key(mz), function(k) cache$eic[[k]])
    ok <- all(vapply(eic, is.data.frame, logical(1)))
  }
  if (!ok) {
    # m/z values that share a name (e.g. 93.001 and 93.004): read them as the
    # reader does, and keep that decode
    r <- decode(mz)
    if (is.null(r)) return(NULL)
    bin_cache_store(cache, cache$key, r, mz = mz)
    return(cache$res)
  }
  chroms <- res$chromatogram[1]
  for (i in seq_along(mz)) chroms[[nm[i]]] <- eic[[i]]
  res$chromatogram <- chroms
  res
}

# Retention-time window 'trange' applied to a binary-file result read with
# trange = NA, exactly as read_shim_bin(trange = ...) applies it:
# chromatograms and peak tables are cut, Area_Percent is recalculated over
# the peaks kept, and the peak names follow the last peak table. 'pnames' is
# the pnames option the file was read with.
bin_apply_trange <- function(res, trange, pnames = TRUE) {
  if (is.null(res) || all(is.na(trange))) return(res)
  # (a missing limit leaves that side open, as in read_shim_bin())
  lim <- function(v) lcqc:::.tr_lim(trange)
  res$chromatogram <- lapply(res$chromatogram, function(x) {
    tr <- lim(x[, 1])
    x <- x[!is.na(x[, 1]) & x[, 1] >= tr[1] & x[, 1] <= tr[2], , drop = FALSE]
    rownames(x) <- NULL
    x
  })
  if (is.list(res$ptable)) {
    res$ptable <- lapply(res$ptable, function(x) {
      tr <- lim(x$RTime)
      x <- x[!is.na(x$RTime) & x$RTime >= tr[1] & x$RTime <= tr[2], , drop = FALSE]
      if (!is.null(x$Area_Percent)) x$Area_Percent <- x$Area / sum(x$Area, na.rm = TRUE) * 100
      x
    })
    if (isTRUE(pnames) && length(res$ptable)) res["pnames"] <- list(res$ptable[[length(res$ptable)]]$Name)
  }
  res
}

# Rejection thresholds for chrom_detect() ('rej') from the four filter boxes
# of the Peak Detection tab (Peak Width, Peak Area, S/N Ratio, Minimum
# Height). A box left blank or at 0 means 'not filtered' (NA), as the boxes'
# placeholder and help say.
detect_rej_param <- function(wd = NA, pa = NA, sn = NA, ht = NA) {
  val <- function(v) {
    v <- suppressWarnings(as.numeric(v))
    if (length(v) != 1 || !is.finite(v) || v <= 0) NA_real_ else v
  }
  c(wd = val(wd), pa = val(pa), sn = val(sn), ht = val(ht))
}

chrom_detect_call <- function(params) {
  # Directly call chrom_detect using do.call
  # This avoids issues with deparse/parse and ensures correct handling of complex R objects
  do.call(chrom_detect, params)
}
