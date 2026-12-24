#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ZIP FILES WITHOUT A DEPENDENCY (Phase 3 WP5, design/phase3_certificates_spec.md 6.7: "Download" of many
# certificate renditions as one zip). The entries are stored (not compressed: PDFs are compressed already), with
# UTF-8 names and their CRC-32, so that utils::unzip(), Windows Explorer and every zip reader open them.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The CRC-32 table (polynomial 0xEDB88320), built once.
.lcqc_crc_env <- new.env(parent = emptyenv())
.lcqc_crc_table <- function() {
  if (is.null(.lcqc_crc_env$t)) {
    t <- numeric(256)
    for (n in 0:255) {
      c <- n
      for (k in 1:8) c <- if (c %% 2 == 1) bitwXor(as.integer(c %/% 2), -306674912L) %% 4294967296 else c %/% 2
      t[n + 1L] <- c
    }
    .lcqc_crc_env$t <- t
  }
  .lcqc_crc_env$t
}

# The CRC-32 of a raw vector as a number (0 to 2^32 - 1): digest's C code when installed (a pure-R loop over 20 PDFs
# takes seconds), else the table loop.
.lcqc_crc32 <- function(bytes, use_digest = TRUE) {
  if (!length(bytes)) return(0)
  if (use_digest && requireNamespace("digest", quietly = TRUE)) {
    h <- tryCatch(digest::digest(bytes, algo = "crc32", serialize = FALSE), error = function(e) NA_character_)
    if (!is.na(h)) return(as.numeric(paste0("0x", h)))
  }
  tab <- .lcqc_crc_table()
  # (the register as two 16-bit halves, so that bitwXor() stays within R's 32-bit signed integers)
  hi <- 0xFFFF
  lo <- 0xFFFF
  b <- as.integer(bytes)
  for (x in b) {
    i <- bitwXor(lo %% 256, x)
    t <- tab[i + 1L]
    nlo <- bitwXor(as.integer((lo %/% 256) + (hi %% 256) * 256), as.integer(t %% 65536))
    nhi <- bitwXor(as.integer(hi %/% 256), as.integer(t %/% 65536))
    lo <- nlo
    hi <- nhi
  }
  (bitwXor(as.integer(hi), 0xFFFF)) * 65536 + bitwXor(as.integer(lo), 0xFFFF)
}

# Little-endian bytes of whole numbers (2 or 4 bytes each).
.lcqc_le <- function(x, size) {
  x <- as.numeric(x)
  as.raw(unlist(lapply(x, function(v) vapply(0:(size - 1L), function(k) (v %/% 256^k) %% 256, numeric(1)))))
}

# The MS-DOS time and date of a time stamp (local time, 2-second resolution): c(time, date).
.lcqc_dos_time <- function(t) {
  lt <- as.POSIXlt(t)
  yr <- max(1980L, lt$year + 1900L)
  c((lt$hour * 2048) + (lt$min * 32) + (lt$sec %/% 2), ((yr - 1980) * 512) + ((lt$mon + 1) * 32) + lt$mday)
}

# Write the files 'files' into the zip 'zip' (stored entries). names: the entry names (default: the base names; "/"
# separates folders). Returns the zip's path, invisibly. Refused: more than 65,535 entries or a file of 4 GB or more
# (the classic zip format; certificates are far smaller).
.lcqc_zip_store <- function(zip, files, names = basename(files)) {
  if (length(files) != length(names)) stop("Give one name per file.", call. = FALSE)
  if (length(files) > 65535L) stop("A zip holds at most 65,535 files.", call. = FALSE)
  miss <- files[!file.exists(files)]
  if (length(miss)) stop("Not found: ", paste(miss, collapse = ", "), call. = FALSE)
  if (anyDuplicated(names)) stop("Two files have the same name in the zip.", call. = FALSE)
  tmp <- tempfile(fileext = ".zip")
  con <- file(tmp, open = "wb")
  ok <- FALSE
  on.exit({ close(con); if (!ok) unlink(tmp) }, add = TRUE)
  central <- list()
  offset <- 0
  for (i in seq_along(files)) {
    sz <- file.size(files[i])
    if (is.na(sz) || sz >= 4294967295) stop("The file is too large for a zip: ", files[i], call. = FALSE)
    data <- readBin(files[i], "raw", sz)
    nm <- charToRaw(enc2utf8(gsub("\\\\", "/", names[i])))
    crc <- .lcqc_crc32(data)
    dt <- .lcqc_dos_time(file.mtime(files[i]))
    # version 2.0, flag bit 11 (UTF-8 names), method 0 (stored)
    common <- c(.lcqc_le(20, 2), .lcqc_le(0x0800, 2), .lcqc_le(0, 2), .lcqc_le(dt, 2), .lcqc_le(crc, 4),
                .lcqc_le(sz, 4), .lcqc_le(sz, 4), .lcqc_le(length(nm), 2), .lcqc_le(0, 2))
    local <- c(.lcqc_le(0x04034b50, 4), common, nm)
    writeBin(local, con)
    writeBin(data, con)
    central[[i]] <- c(.lcqc_le(0x02014b50, 4), .lcqc_le(20, 2), common, .lcqc_le(c(0, 0, 0), 2), .lcqc_le(0, 4),
                      .lcqc_le(offset, 4), nm)
    offset <- offset + length(local) + sz
    if (offset >= 4294967295) stop("The zip would be larger than 4 GB.", call. = FALSE)
  }
  cd <- unlist(central)
  if (is.null(cd)) cd <- raw()
  writeBin(cd, con)
  writeBin(c(.lcqc_le(0x06054b50, 4), .lcqc_le(c(0, 0, length(files), length(files)), 2), .lcqc_le(length(cd), 4),
             .lcqc_le(offset, 4), .lcqc_le(0, 2)), con)
  close(con)
  on.exit(NULL)
  dir.create(dirname(zip), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(zip)) unlink(zip)
  if (!isTRUE(file.copy(tmp, zip, overwrite = TRUE))) {
    unlink(tmp)
    stop("The zip could not be saved as '", zip, "'. Choose another folder.", call. = FALSE)
  }
  unlink(tmp)
  ok <- TRUE
  invisible(zip)
}
