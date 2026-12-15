#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Native (pure R) import of Shimadzu LabSolutions / GCMSsolution binary files
#   .lcd (HPLC, incl. PDA 3D data), .gcd (GC-FID and other GC detectors),
#   .qgd (GC-MS: TIC and extracted-ion chromatograms)
#
# The binary layouts were worked out in the chromConverter package by Ethan Bass
# (https://github.com/ethanbass/chromConverter, Zenodo 10.5281/zenodo.16595546),
# which reads the OLE2 container through Python 'olefile'. Here the OLE2 /
# Compound File Binary container is parsed directly in R, so no Python, Java,
# or compiled code is needed. Streams are read from the file run by run, and the
# delta-compression decoder and the extracted-ion code are vectorised over
# spectra/scans and work in chunks, so memory use stays close to the size of
# the decoded data.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#--- OLE2 / Compound File Binary (CFB) container ----------------------------------

#' @noRd
.cfb_magic <- as.raw(c(0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1))

#' @noRd
.is_cfb <- function(file) {
  if(!file.exists(file) || dir.exists(file)) return(FALSE)
  sig <- tryCatch(readBin(file, "raw", n = 8), error = function(e) raw(0))
  identical(sig, .cfb_magic)
}

#' @noRd
.le_i32 <- function(raw, off, n = 1) {
  readBin(raw[off + seq_len(4 * n)], "integer", n = n, size = 4, endian = "little")
}

#' Signal a truncated or damaged compound file
#' @description Raises an error of class \code{lcqc_damaged_file} (inheriting from \code{error}), so callers
#' can tell a damaged file apart from a file that simply holds no supported data.
#' @noRd
.cfb_damaged <- function(file, what) {
  msg <- paste0("'", basename(file), "' is truncated or damaged (", what,
                "). It may be an incomplete copy: please copy the original file again.")
  stop(structure(class = c("lcqc_damaged_file", "error", "condition"), list(message = msg, call = NULL)))
}

#' Open an OLE2 compound file and return a stream reader
#' @description Parses the header, sector allocation tables and directory of an OLE2 / Compound File
#' Binary file. Stream contents are not held in memory: \code{read} reads each contiguous run of sectors
#' straight from the file with \code{seek()}/\code{readBin()}, so reading a stream needs about its own size
#' in memory (twice that, briefly, for fragmented streams). Every structure and every stream byte that is
#' needed is checked against the file length: a truncated or damaged file raises an error of class
#' \code{lcqc_damaged_file} rather than returning zero-filled data. A partial final sector is accepted as
#' long as the bytes actually needed are present.
#' @return A list with \code{file}, \code{streams} (data.frame of stream paths and sizes) and
#' \code{read} (a function \code{read(path, n = Inf)} returning the stream, or only its first \code{n} bytes,
#' as a raw vector, or NULL if there is no such stream).
#' @noRd
.cfb_open <- function(file) {
  fsize <- file.info(file)$size
  if(is.na(fsize)) stop("Cannot open '", basename(file), "'.")
  hdr <- readBin(file, "raw", n = min(fsize, 512))
  if(length(hdr) < 8 || !identical(hdr[1:8], .cfb_magic)) {
    stop("Not a Shimadzu binary (OLE2 compound) file: '", basename(file), "'.")
  }
  bad <- function(what) .cfb_damaged(file, what)
  if(length(hdr) < 512) bad("the file header is incomplete")
  ss  <- 2^readBin(hdr[31:32], "integer", size = 2, endian = "little")
  mss <- 2^readBin(hdr[33:34], "integer", size = 2, endian = "little")
  if(ss < 128 || ss > 65536 || mss < 1 || mss > ss) bad("invalid sector size in the file header")
  n_fat <- .le_i32(hdr, 44)
  dir_start <- .le_i32(hdr, 48)
  cutoff <- .le_i32(hdr, 56)
  minifat_start <- .le_i32(hdr, 60)
  difat_start <- .le_i32(hdr, 68)
  n_difat <- .le_i32(hdr, 72)
  #(0x80000000 reads as NA in R)
  if(anyNA(c(n_fat, dir_start, cutoff, minifat_start, difat_start, n_difat))) bad("invalid file header")
  per_sec <- ss / 4
  max_sec <- fsize / ss  #upper bound on the number of sectors in the file

  #Read 'n' bytes at absolute offset 'o' (double, so files over 2 GB work) from an open connection
  read_at <- function(con, o, n, what) {
    if(o + n > fsize) bad(paste(what, "extends beyond the end of the file"))
    seek(con, o)
    v <- readBin(con, "raw", n = n)
    if(length(v) < n) bad(paste(what, "extends beyond the end of the file"))
    v
  }
  #First 'size' bytes of a sector chain. Contiguous runs of sectors are read in one go, so no
  #per-byte index is ever built.
  read_secs <- function(secs, size, what) {
    if(size <= 0) return(raw(0))
    need <- ceiling(size / ss)
    if(length(secs) < need) bad(paste(what, "is shorter than its declared size"))
    secs <- secs[seq_len(need)]
    brk <- c(0, which(diff(secs) != 1L), need)
    con <- file(file, open = "rb")
    on.exit(close(con))
    parts <- vector("list", length(brk) - 1L)
    pos <- 0
    for(j in seq_along(parts)) {
      n <- min((brk[j + 1L] - brk[j]) * ss, size - pos)
      parts[[j]] <- read_at(con, (secs[brk[j] + 1L] + 1) * ss, n, what)
      pos <- pos + n
    }
    if(length(parts) == 1L) parts[[1L]] else unlist(parts, use.names = FALSE)
  }
  #Sector chain from an allocation table (FAT or mini-FAT); a chain that leaves the table or loops is corrupt
  chain <- function(start, tab, what) {
    if(is.na(start)) bad(paste(what, "has a broken sector chain"))
    if(start < 0) return(integer(0))
    nt <- length(tab)
    buf <- integer(256); i <- 0L; s <- start
    while(s >= 0) {
      i <- i + 1L
      if(i > nt || s >= nt) bad(paste(what, "has a broken sector chain"))
      if(i > length(buf)) buf <- c(buf, integer(length(buf)))
      buf[i] <- s
      s <- tab[s + 1L]
      if(is.na(s)) bad(paste(what, "has a broken sector chain"))
    }
    buf[seq_len(i)]
  }
  le_i32s <- function(r) readBin(r, "integer", n = length(r) %/% 4, size = 4, endian = "little")

  #FAT sector list from the header DIFAT plus any DIFAT sectors
  if(n_fat < 1 || n_fat > max_sec) bad("invalid sector allocation table size in the file header")
  difat <- .le_i32(hdr, 76, 109)
  ok_sec <- function(v) !is.na(v) & v >= 0
  have <- sum(ok_sec(difat))
  if(difat_start >= 0 && n_difat > 0 && have < n_fat) {
    con <- file(file, open = "rb")
    on.exit(close(con), add = TRUE)
    parts <- list(difat); seen <- numeric(0); nxt <- difat_start
    #Stop once all FAT sectors are known; a DIFAT sector met twice means the chain loops
    while(!is.na(nxt) && nxt >= 0 && length(seen) < n_difat && have < n_fat) {
      if(nxt %in% seen) bad("the sector allocation table is corrupt")
      seen <- c(seen, nxt)
      v <- le_i32s(read_at(con, (nxt + 1) * ss, ss, "the sector allocation table"))
      parts[[length(parts) + 1L]] <- v[-per_sec]
      have <- have + sum(ok_sec(v[-per_sec]))
      nxt <- v[per_sec]
    }
    difat <- unlist(parts, use.names = FALSE)
  }
  difat <- difat[ok_sec(difat)]
  if(length(difat) < n_fat) bad("the sector allocation table is incomplete")
  fat <- le_i32s(read_secs(difat[seq_len(n_fat)], n_fat * ss, "the sector allocation table"))

  #Directory entries (128 bytes each)
  dsecs <- chain(dir_start, fat, "the directory")
  if(!length(dsecs)) bad("the directory is missing")
  dir_raw <- read_secs(dsecs, length(dsecs) * ss, "the directory")
  n_ent <- length(dir_raw) %/% 128
  ents <- lapply(seq_len(n_ent) - 1L, function(i) {
    e <- dir_raw[i * 128 + seq_len(128)]
    nl <- readBin(e[65:66], "integer", size = 2, endian = "little", signed = FALSE)
    nm <- if(nl > 2 && nl <= 64) {
      intToUtf8(readBin(e[seq_len(nl - 2)], "integer", n = (nl - 2) / 2, size = 2,
                        endian = "little", signed = FALSE))
    } else ""
    #(unsigned 32-bit: 0x80000000 would read as NA as a signed integer)
    sz <- sum(as.numeric(e[121:124]) * 256^(0:3))
    list(name = nm, type = as.integer(e[67]), left = .le_i32(e, 68), right = .le_i32(e, 72),
         child = .le_i32(e, 76), start = .le_i32(e, 116), size = sz)
  })
  root <- ents[[1]]

  #Mini stream (holds streams smaller than the cutoff, usually 4096 bytes). Its allocation table is
  #read now; the sector chain of the mini stream is built on first use, and only the mini sectors of
  #the streams actually read are taken from the file.
  minifat <- if(minifat_start >= 0) {
    msecs <- chain(minifat_start, fat, "the mini-stream allocation table")
    le_i32s(read_secs(msecs, length(msecs) * ss, "the mini-stream allocation table"))
  } else integer(0)
  mini_secs <- NULL
  read_mini <- function(ms, size, what) {
    if(is.null(mini_secs)) mini_secs <<- chain(root$start, fat, "the mini stream")
    need <- ceiling(size / mss)
    if(length(ms) < need) bad(paste(what, "is shorter than its declared size"))
    pos <- ms[seq_len(need)] * mss                        #offsets within the mini stream
    lens <- c(rep(mss, need - 1), size - (need - 1) * mss) #bytes needed from each mini sector
    if(any(pos + lens > root$size) || any(pos %/% ss >= length(mini_secs))) bad(paste(what, "lies outside the mini stream"))
    fo <- (mini_secs[pos %/% ss + 1] + 1) * ss + pos %% ss  #file offsets
    brk <- c(0, which(diff(fo) != mss), need)
    con <- file(file, open = "rb")
    on.exit(close(con))
    parts <- lapply(seq_len(length(brk) - 1L), function(j) {
      k <- (brk[j] + 1):brk[j + 1L]
      read_at(con, fo[k[1L]], sum(lens[k]), what)
    })
    if(length(parts) == 1L) parts[[1L]] else unlist(parts, use.names = FALSE)
  }

  #Full stream paths by walking the directory tree (depth-first, left, right, then child), iteratively
  #so that degenerate (list-like) trees cannot exhaust the R stack
  paths <- character(n_ent)
  visited <- logical(n_ent)
  #A tree that links to unused (e.g. zero-filled) entries, or a root entry that is not one, means a damaged directory
  dir_ok <- root$type == 5L
  st_i <- root$child; st_p <- ""
  while(length(st_i)) {
    k <- length(st_i)
    i <- st_i[k]; parent <- st_p[k]
    st_i <- st_i[-k]; st_p <- st_p[-k]
    if(is.na(i) || i < 0 || i >= n_ent || visited[i + 1]) next
    visited[i + 1] <- TRUE
    e <- ents[[i + 1]]
    if(!e$type %in% 1:2) dir_ok <- FALSE
    paths[i + 1] <- if(nzchar(parent)) paste(parent, e$name, sep = "/") else e$name
    #Pushed in reverse so that the left sibling is processed first
    if(e$type == 1L) { st_i <- c(st_i, e$child); st_p <- c(st_p, paths[i + 1]) }
    st_i <- c(st_i, e$right, e$left); st_p <- c(st_p, parent, parent)
  }
  types <- vapply(ents, `[[`, integer(1), "type")
  sizes <- vapply(ents, `[[`, numeric(1), "size")
  is_stream <- types == 2L & nzchar(paths)

  #Argument 'n' optionally limits the read to the first n bytes of the stream (only those are then required)
  read_stream <- function(path, n = Inf) {
    path <- paste(path, collapse = "/")
    i <- match(path, paths)
    if(is.na(i) || !is_stream[i]) return(NULL)
    e <- ents[[i]]
    size <- min(e$size, n)
    if(size <= 0) return(raw(0))
    what <- paste0("stream '", path, "'")
    if(e$size < cutoff) {
      read_mini(chain(e$start, minifat, what), size, what)
    } else read_secs(chain(e$start, fat, what), size, what)
  }
  list(file = file,
       streams = data.frame(path = paths[is_stream], size = sizes[is_stream], stringsAsFactors = FALSE),
       read = read_stream, dir_ok = dir_ok)
}

#--- Low-level Shimadzu decoders ---------------------------------------------------

#' Decode Shimadzu "RC" delta-compressed blocks (PDA spectra, Max Plot, LC channels)
#' @description A stream is a sequence of "RC" blocks. Each block has a 24-byte header holding the number
#' of values (unsigned 32-bit, byte 8) and the block length in bytes including the header (unsigned 32-bit,
#' byte 12), followed by segments of the form [uint16 n][n bytes of tokens][uint16 n]. A PDA stream holds
#' one short block per spectrum; a 2D detector channel or Max Plot is normally a single block for the whole
#' run, which can exceed 65,535 bytes and 65,535 values.
#'
#' The block headers are scanned first, then the blocks are decoded in chunks of about \code{chunk_bytes}
#' of stream (a single larger block forms its own chunk). Within a chunk all segments are decoded in parallel
#' and the values are written straight into the preallocated result, so only one copy of the result is ever
#' held. When the result is large (over 256 MB), the previous chunk's temporaries are dropped and a
#' young-generation garbage collection is run between chunks, which keeps the peak close to the result size
#' without the cost of full collections in a session with many objects.
#' @param r Raw vector holding the stream.
#' @param chunk_bytes Approximate number of stream bytes decoded at a time.
#' @param keep_nvals Logical: attach the value count stored in each block header as attribute
#' \code{"nvals"}? (Used for 2D streams. For a PDA cube it is left off: changing attributes of the returned
#' matrix later would make R wrap it, and the wrapper is copied in full the first time C code writes to it.)
#' @param zero_row Row (block) whose values are subtracted from every row, column by column (0, the default,
#' subtracts nothing). Used to zero a PDA cube against its first spectrum as LabSolutions does. That block is
#' decoded on its own first and the subtraction is done as values are written, so it costs no extra copy of
#' the result. \code{NA} values of the reference row count as 0.
#' @param max_cols Largest number of columns to keep (e.g. the number of wavelengths of a PDA cube).
#' @param dimnames_fun Optional \code{function(nrow, ncol)} returning the dimnames of the result. They are set
#' here, while the matrix is not yet shared: set later, R would wrap or duplicate the whole matrix.
#' @param attr_fun Optional \code{function(nrow, ncol)} returning a named list of further attributes of the
#' result (set here for the same reason).
#' @param on_damage Optional \code{function(what)} called (e.g. to stop with the damaged-file error) when the
#' stream is not made of whole blocks from start to end (a block header that is not one, a block running past
#' the end of the stream, or bytes left over after the last block), or when a block does not hold
#' \code{expect_vals} values. Without it, the blocks found before such a point are decoded.
#' @param expect_vals Optional number of values every block must hold (e.g. the number of PDA wavelengths).
#' @return A numeric matrix with one row per block (e.g. one PDA spectrum per row) and \code{max(nvals)}
#' columns (bounded by the largest block payload and \code{max_cols}), padded with \code{NA}.
#' @noRd
.sz_decode_rc <- function(r, chunk_bytes = 524288, keep_nvals = FALSE, zero_row = 0L, max_cols = Inf, dimnames_fun = NULL,
                          attr_fun = NULL, on_damage = NULL, expect_vals = NULL) {
  len <- length(r)
  W <- max(as.numeric(chunk_bytes), 65536)

  #1) Block headers (offset, length, value count), read through a sliding integer window of the stream
  cap <- 1024L
  rows_off <- numeric(cap); rows_len <- numeric(cap); nvals <- numeric(cap)
  nrow <- 0L; off <- 0; wlo <- 0; whi <- 0; b <- integer(0)
  while(off + 24 <= len) {
    if(off + 16 > whi) {
      wlo <- off; whi <- min(len, off + W)
      b <- as.integer(r[(wlo + 1):whi])
    }
    q <- off - wlo
    if(b[q + 1] != 0x52L || b[q + 2] != 0x43L) break
    L <- b[q + 13] + 256 * b[q + 14] + 65536 * b[q + 15] + 16777216 * b[q + 16]
    if(L < 24) break
    nrow <- nrow + 1L
    if(nrow > cap) {
      cap <- cap * 2L
      length(rows_off) <- length(rows_len) <- length(nvals) <- cap
    }
    rows_off[nrow] <- off
    rows_len[nrow] <- min(L, len - off)  #a block cut short by the end of the stream is decoded as far as it goes
    nvals[nrow] <- b[q + 9] + 256 * b[q + 10] + 65536 * b[q + 11] + 16777216 * b[q + 12]
    off <- off + L
  }
  if(!is.null(on_damage)) {
    if(nrow == 0L) on_damage("no data blocks were found")
    if(off != len) on_damage(paste0("the data end after block ", nrow, if(off > len) ", which is cut short" else
                                      ", before the end of the stream"))
  }
  if(nrow == 0L) stop("No compressed data blocks were found in the stream.")
  ix <- seq_len(nrow)
  rows_off <- rows_off[ix]; rows_len <- rows_len[ix]; nvals <- nvals[ix]
  if(!is.null(on_damage) && length(expect_vals) == 1 && any(nvals != expect_vals)) {
    on_damage(paste0("block ", which(nvals != expect_vals)[1], " holds ", nvals[which(nvals != expect_vals)[1]],
                     " values instead of ", expect_vals))
  }
  rm(b)

  #Every token takes at least one byte, so the largest payload also bounds the number of columns
  #(this keeps a damaged header from requesting a huge matrix)
  maxtok <- max(0, min(max(nvals), max(rows_len) - 24, max_cols))
  res <- matrix(NA_real_, nrow = nrow, ncol = maxtok)
  #For a large result, R's garbage collector lets the short-lived vectors of the decoding loop pile up
  #to a sizeable fraction of the live heap; collecting between chunks keeps the peak near the result size
  big <- 8 * as.numeric(nrow) * maxtok > 2^28

  #Optional zeroing: the reference row is decoded on its own first, so that every value can be zeroed as it is
  #written into the result (no second pass over, or temporary copy of, a large result)
  zr <- if(length(zero_row) == 1 && !is.na(zero_row) && zero_row >= 1 && zero_row <= nrow) as.integer(zero_row) else 0L
  ref <- NULL
  if(zr && maxtok > 0) {
    rr <- .sz_decode_rc(r[rows_off[zr] + seq_len(rows_len[zr])])
    v <- rr[1L, seq_len(min(ncol(rr), maxtok))]
    v[is.na(v)] <- 0
    ref <- numeric(maxtok)
    ref[seq_along(v)] <- v
    rm(rr, v)
  }

  #2) Decode chunks of consecutive blocks
  grp <- rows_off %/% W
  gs <- which(c(TRUE, diff(grp) != 0))
  ge <- c(gs[-1L] - 1L, nrow)
  #Temporaries of one chunk: for a large result they are dropped before the next chunk, so that a cheap
  #young-generation collection reclaims them (a full collection walks every object of the session)
  tmp <- c("b", "o", "e", "act", "s_row", "s_beg", "s_end", "oa", "n", "ok", "seg_row", "p", "seg_end", "ord", "seg_len",
           "bstart", "buf", "acc", "cnt", "pa", "byte", "hi", "nb", "pad", "x", "m", "vb", "val", "neg", "small", "keep", "a",
           "before", "first", "pos0", "nk", "si", "col")
  if(maxtok > 0) for(g in seq_along(gs)) {
    if(big && g > 1L) {
      rm(list = intersect(tmp, ls()))
      invisible(gc(verbose = FALSE, full = FALSE))
    }
    ib <- gs[g]:ge[g]
    lo <- rows_off[ib[1L]]
    up <- rows_off[ib[length(ib)]] + rows_len[ib[length(ib)]]
    b <- as.integer(r[(lo + 1):up])

    #2a) Segments [uint16 n][n bytes payload][uint16 n] of all blocks in the chunk, found rank by rank
    #(1st segment of every block, then the 2nd, ...). Offsets are local to the chunk.
    o <- rows_off[ib] - lo + 24
    e <- rows_off[ib] + rows_len[ib] - lo
    act <- seq_along(ib)
    s_row <- list(); s_beg <- list(); s_end <- list(); k <- 0L
    while(length(act)) {
      act <- act[o[act] + 2 <= e[act]]
      if(!length(act)) break
      oa <- o[act]
      n <- b[oa + 1] + 256L * b[oa + 2]
      ok <- n > 0L & oa + 2 + n <= e[act]
      act <- act[ok]; oa <- oa[ok]; n <- n[ok]
      if(!length(act)) break
      k <- k + 1L
      s_row[[k]] <- ib[act]; s_beg[[k]] <- oa + 2; s_end[[k]] <- oa + 2 + n
      o[act] <- oa + n + 4
    }
    if(!k) next
    seg_row <- unlist(s_row); p <- unlist(s_beg); seg_end <- unlist(s_end)
    ord <- order(seg_row, method = "radix")  #stable: segments of a row stay in order
    seg_row <- seg_row[ord]; p <- p[ord]; seg_end <- seg_end[ord]
    nseg <- length(p)

    #2b) Decode all segments in parallel, one token per iteration, into a flat buffer in which
    #each segment owns as many slots as it has payload bytes.
    #Token: high nibble h. 0x00 -> 0; h == 0 -> +byte; h == 1 -> byte - 16;
    #h >= 2 -> (1 + h %/% 2)-byte big-endian value with 4-bit header (odd h = negative).
    #0x82 is a padding byte. Values are running sums within each segment.
    seg_len <- seg_end - p
    bstart <- c(0, cumsum(seg_len))[seq_len(nseg)]
    buf <- numeric(sum(seg_len))
    acc <- numeric(nseg); cnt <- integer(nseg)
    act <- seq_len(nseg)
    while(length(act)) {
      pa <- p[act]
      byte <- b[pa + 1L]
      hi <- byte %/% 16L
      nb <- 1L + (hi >= 2L) * (hi %/% 2L)
      pad <- byte == 0x82L
      nb[pad] <- 1L
      x <- as.numeric(byte)
      for(kk in seq_len(max(nb) - 1L) + 1L) {
        m <- nb >= kk
        x[m] <- x[m] * 256 + b[pa[m] + kk]
      }
      vb <- 2^(8 * nb - 4)
      val <- x - hi * vb
      neg <- hi %% 2L == 1L
      val[neg] <- val[neg] - vb[neg]
      small <- hi == 0L
      val[small] <- byte[small]
      keep <- !pad
      a <- act[keep]
      acc[a] <- acc[a] + val[keep]
      cnt[a] <- cnt[a] + 1L
      buf[bstart[a] + cnt[a]] <- acc[a]
      p[act] <- pa + nb
      act <- act[p[act] < seg_end[act]]
    }

    #2c) Concatenate the segments of each block into its row of the result (at most maxtok values)
    before <- cumsum(cnt) - cnt
    first <- c(TRUE, seg_row[-1L] != seg_row[-nseg])
    pos0 <- before - before[first][cumsum(first)]  #values in the earlier segments of the same row
    nk <- pmin(cnt, pmax(maxtok - pos0, 0))
    if(sum(nk) > 0) {
      si <- rep.int(seq_len(nseg), nk)
      col <- pos0[si] + sequence(nk)  #column (value position within its row)
      val <- buf[bstart[si] + col - pos0[si]]
      res[(col - 1) * nrow + seg_row[si]] <- if(is.null(ref)) val else val - ref[col]
    }
  }
  if(!is.null(dimnames_fun)) dimnames(res) <- dimnames_fun(nrow, maxtok)
  if(keep_nvals) attr(res, "nvals") <- nvals
  if(!is.null(attr_fun)) {
    at <- attr_fun(nrow, maxtok)
    for(a in names(at)) attr(res, a) <- at[[a]]
  }
  res
}

#' Values of a decoded 2D "RC" stream (Max Plot or a detector channel) as one vector
#' @description Concatenates the rows of \code{.sz_decode_rc(r, keep_nvals = TRUE)} output row by row,
#' keeping the first \code{nvals} values of each block, and drops values at the end that could not be decoded.
#' @noRd
.sz_rc_concat <- function(m) {
  nv <- attr(m, "nvals")
  nv <- if(is.null(nv)) rep(ncol(m), nrow(m)) else pmin(nv, ncol(m))
  sig <- if(nrow(m) == 1L) m[1L, seq_len(nv)] else
    unlist(lapply(seq_len(nrow(m)), function(i) m[i, seq_len(nv[i])]), use.names = FALSE)
  k <- which(!is.na(sig))
  if(!length(k)) return(numeric(0))
  sig[seq_len(max(k))]
}

#' Little-endian unsigned 64-bit integers to double
#' @noRd
.le_u64 <- function(raw) {
  n <- length(raw) %/% 8
  if(n == 0) return(numeric(0))
  m <- matrix(as.integer(raw[seq_len(n * 8)]), nrow = 8)
  as.numeric(colSums(m * 256^(0:7)))
}

#' Little-endian double from a 16-character hex string (as stored in Shimadzu XML)
#' @description Also accepts the dash-separated form ("00-00-00-00-00-00-F0-3F") used in data items that are
#' stored HTML-escaped inside another XML element (older 3D Data Items).
#' @noRd
.sz_hexdbl <- function(x) {
  if(is.null(x) || length(x) != 1 || is.na(x)) return(NA_real_)
  x <- gsub("-", "", x, fixed = TRUE)
  if(!grepl("^[0-9A-Fa-f]{16}$", x)) return(NA_real_)
  readBin(as.raw(strtoi(substring(x, seq(1, 15, 2), seq(2, 16, 2)), 16L)), "double", size = 8, endian = "little")
}

#' Decode the "@FtoX@<value>" float encoding used in Shimadzu XML properties
#' @description The value is normally 8 hex digits of a big-endian float32 ("@FtoX@41200000" = 10), but
#' LabSolutions writes some values, seen for 1.0 (default injection volume, sample amount, dilution factor),
#' as a plain decimal literal ("@FtoX@1"). The hex form is tried first: payloads such as "41200000" are also
#' valid decimals.
#' @noRd
.sz_ftox <- function(x) {
  if(is.null(x) || length(x) != 1) return(NA_character_)
  h <- sub("^@FtoX@", "", x)
  if(is.na(h)) return(NA_character_)
  if(grepl("^[0-9A-Fa-f]{8}$", h)) {
    v <- readBin(as.raw(strtoi(substring(h, c(1, 3, 5, 7), c(2, 4, 6, 8)), 16L)), "double", size = 4, endian = "big")
    return(if(is.finite(v)) format(signif(v, 6)) else NA_character_)
  }
  if(grepl("^[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?$", h)) return(format(signif(as.numeric(h), 6)))
  NA_character_
}

#--- Text encoding ------------------------------------------------------------------
#Shimadzu software stores text (sample names, operators, paths, plain-text channel names) as bytes in the
#ANSI code page of the PC that wrote them, and records that code page (<dwCodePage> in the File Property XML,
#int32 at byte 116 of the fixed-layout File Property of .qgd files).

#' R/iconv encoding name for a Windows code page
#' @return "CP<n>" ("UTF-8" for 65001) if iconv supports it; "latin1" (as Windows-1252) when the code page is
#' missing, 0 or unsupported.
#' @noRd
.sz_enc <- function(cp) {
  cp <- suppressWarnings(as.integer(cp))
  if(length(cp) != 1 || is.na(cp) || cp <= 0) return("latin1")
  enc <- if(cp == 65001L) "UTF-8" else paste0("CP", cp)
  ok <- tryCatch(!is.na(iconv("a", enc, "UTF-8")), error = function(e) FALSE, warning = function(w) FALSE)
  if(isTRUE(ok)) enc else "latin1"
}

#' Bytes in a given encoding to a UTF-8 string (null bytes dropped; undecodable bytes become "?")
#' @noRd
.sz_decode_str <- function(r, enc = "latin1") {
  if(is.null(r) || !length(r)) return("")
  r <- r[r != as.raw(0)]  #no code page used here has 0x00 inside a character
  if(!length(r)) return("")
  s <- rawToChar(r)
  out <- if(!identical(enc, "latin1")) iconv(s, from = enc, to = "UTF-8", sub = "?") else NA_character_
  if(is.na(out)) {
    Encoding(s) <- "latin1"
    out <- enc2utf8(s)
  }
  out
}

#' The <dwCodePage> value of an XML File Property stream (read from the raw bytes)
#' @return An integer, or NA if there is none.
#' @noRd
.sz_xml_cp <- function(r) {
  if(is.null(r) || !length(r)) return(NA_integer_)
  m <- grepRaw("<dwCodePage>[0-9]+</dwCodePage>", r, value = TRUE)
  if(!length(m)) return(NA_integer_)
  suppressWarnings(as.integer(gsub("[^0-9]", "", rawToChar(m))))
}

#' Encodings of the text in a LabSolutions (.lcd/.gcd) file
#' @description \code{acq}: the code page of the acquisition PC, from "File Property Original" (the File
#' Property as written at acquisition) when it records one, else from "File Property". Sample information and
#' raw-data items keep the bytes written at acquisition when a file is later saved on a PC with another code
#' page (e.g. LabSolutions' i-DReC sample files: "File Property" says 1252, the Japanese text is CP932).
#' \code{cur}: the code page of the last save (for "Modified by"). Streams that are missing, or that record no
#' code page, fall back to "latin1"; a stream that is present but truncated or damaged raises the
#' \code{lcqc_damaged_file} error (text would otherwise be decoded with the wrong code page without notice).
#' @param fp The raw "File Property" stream, if already read.
#' @noRd
.sz_file_enc <- function(cfb, fp = NULL) {
  cur <- .sz_xml_cp(if(is.null(fp)) cfb$read("File Property") else fp)
  org <- .sz_xml_cp(cfb$read("File Property Original"))
  list(acq = .sz_enc(if(isTRUE(org > 0)) org else cur), cur = .sz_enc(cur))
}

#' Decode the "@StoX@<hex>" string encoding used in Shimadzu XML properties
#' @param enc Encoding of the bytes (see \code{.sz_enc}).
#' @noRd
.sz_stox <- function(x, enc = "latin1") {
  is_hex <- grepl("^@StoX@", x)
  x[is_hex] <- vapply(sub("^@StoX@", "", x[is_hex]), function(h) {
    if(!nzchar(h) || nchar(h) %% 2 != 0) return("")
    .sz_decode_str(as.raw(strtoi(substring(h, seq(1, nchar(h), 2), seq(2, nchar(h), 2)), 16L)), enc)
  }, character(1), USE.NAMES = FALSE)
  x
}

#' Text of an XML-bearing stream (null bytes removed), decoded from \code{enc} to UTF-8
#' @noRd
.sz_xml_text <- function(r, enc = "latin1") {
  .sz_decode_str(r, enc)
}

#' Values of all leaf XML elements named \code{tag}
#' @noRd
.xml_vals <- function(s, tag) {
  m <- regmatches(s, gregexpr(paste0("<", tag, ">([^<]*)</", tag, ">"), s))[[1]]
  sub(paste0("^<", tag, ">([^<]*)</", tag, ">$"), "\\1", m)
}

#' A LabSolutions UTC offset string ("+03'00'", "-03'30'", "+0530", "+09") in seconds
#' @return Seconds east of UTC, or NA if \code{x} is missing or not an offset.
#' @noRd
.sz_gmt_secs <- function(x) {
  if(is.null(x) || length(x) != 1 || is.na(x)) return(NA_real_)
  m <- regmatches(x, regexec("^[[:space:]]*([+-])([0-9]{2})'?([0-9]{2})?", x))[[1]]
  if(!length(m)) return(NA_real_)
  h <- as.integer(m[3]); mi <- if(nzchar(m[4])) as.integer(m[4]) else 0L
  if(h > 14L || mi > 59L) return(NA_real_)
  (if(m[2] == "-") -1 else 1) * (h * 3600 + mi * 60)
}

#' Windows FILETIME (two 32-bit halves, UTC) to a labelled local date-time string
#' @description The time is shown in the local time of the instrument PC when the file records its UTC
#' offset (\code{gmtdiff}, e.g. "+03'00'", minutes included), and otherwise (.qgd and LCsolution files, which
#' store none) in the time zone of the computer reading the file, as GCMSsolution/LCsolution display it. The
#' offset used is always appended, e.g. "03.02.2001 04:05:06 (UTC+01:00)", so the instant is unambiguous.
#' @return A character string, or NA for an empty or implausible (outside 1980-2200) time stamp.
#' @noRd
.sz_filetime <- function(low, high, gmtdiff = NA) {
  low <- suppressWarnings(as.numeric(low)); high <- suppressWarnings(as.numeric(high))
  if(length(low) != 1 || length(high) != 1 || is.na(low) || is.na(high) || high <= 0) return(NA_character_)
  if(low < 0) low <- low + 2^32
  secs <- floor((high * 2^32 + low) / 1e7 - 11644473600)
  if(secs < 315532800 || secs > 7258118400) return(NA_character_)
  off <- .sz_gmt_secs(gmtdiff)
  if(is.na(off)) {
    #Offset of this computer's time zone at that instant (daylight saving included)
    loc <- format(as.POSIXct(secs, origin = "1970-01-01", tz = "UTC"), tz = "", format = "%Y-%m-%d %H:%M:%S")
    off <- as.numeric(as.POSIXct(loc, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")) - secs
    if(!is.finite(off)) off <- 0
  }
  lab <- sprintf("UTC%s%02d:%02d", if(off < 0) "-" else "+", abs(off) %/% 3600, (abs(off) %% 3600) %/% 60)
  paste0(format(as.POSIXct(secs + off, origin = "1970-01-01", tz = "UTC"), tz = "UTC", format = "%d.%m.%Y %H:%M:%S"),
         " (", lab, ")")
}

#' Drop empty entries from a metadata list
#' @noRd
.sz_meta_clean <- function(meta) {
  meta[!vapply(meta, function(v) is.null(v) || length(v) != 1 || is.na(v) || !nzchar(v), logical(1))]
}

#' File/sample metadata of a LabSolutions (.lcd/.gcd) file
#' @description Reads the XML "File Property" stream. "Version" is the LabSolutions version that wrote the data
#' (\code{szVersion} of the \code{<DataFileProperty>} block, as in LabSolutions ASCII exports), not the
#' format version of the \code{<FileProperty>} block. Times are shown in the instrument PC's local time with
#' the UTC offset the file records (the generation offset for "Generated" and "Acquired", the modification
#' offset for "Modified"). Text is decoded from the file's Windows code page. LCsolution files, whose File
#' Property is a fixed-layout binary block, are passed to \code{.sz_meta_fixed()}.
#' @noRd
.sz_meta_xml <- function(cfb) {
  r <- cfb$read("File Property")
  if(is.null(r) || !length(r)) return(list())
  is_xml <- length(grepRaw("<?xml", r[seq_len(min(length(r), 64))], fixed = TRUE)) > 0 ||
    length(grepRaw("<FileProperty>", r, fixed = TRUE)) > 0
  if(!is_xml && length(r) >= 2200) {
    app <- if(any(grepl("^GC (Raw Data|Data Processing)/", cfb$streams$path))) "GCsolution" else "LCsolution"
    return(.sz_meta_fixed(cfb, r, app, .sz_lcsol_layout))
  }
  enc <- .sz_file_enc(cfb, fp = r)
  s <- .sz_xml_text(r, enc$acq)
  if(!nzchar(s)) return(list())
  g <- function(tag, e = enc$acq, x = s) { v <- .xml_vals(x, tag); if(length(v)) .sz_stox(v[1], e) else NA_character_ }
  gmt_gen <- g("szLocGMTDiffGenDateTime")
  gmt_mod <- g("szLocGMTDiffModDateTime")
  if(is.na(.sz_gmt_secs(gmt_mod))) gmt_mod <- gmt_gen
  dfp <- regmatches(s, regexpr("(?s)<DataFileProperty>.*?</DataFileProperty>", s, perl = TRUE))
  ver <- if(length(dfp)) trimws(g("szVersion", x = dfp)) else NA_character_
  if(is.na(ver) || !nzchar(ver)) ver <- g("szVersion")
  meta <- list(
    "Data File Name" = basename(cfb$file),
    "Application Name" = "LabSolutions",
    "Version" = ver,
    "Generated" = .sz_filetime(g("dwLowGeneratedDateTime"), g("dwHighGeneratedDateTime"), gmt_gen),
    "Generated by" = g("szGeneratedBy"),
    "Modified" = .sz_filetime(g("dwLowModifiedDateTime"), g("dwHighModifiedDateTime"), gmt_mod),
    "Modified by" = g("szModifiedBy", enc$cur),
    "Operator Name" = g("operator_name"),
    #The file has no offset of its own for the acquisition time; the generation offset is the acquisition
    #PC's (files are generated at acquisition), as in chromConverter
    "Acquired" = .sz_filetime(g("dwLowDateTime"), g("dwHighDateTime"), gmt_gen),
    "Sample Type" = g("smpl_type"),
    "Sample Name" = g("smpl_name"),
    "Sample ID" = g("smpl_id"),
    "Vial#" = g("vial_num"),
    "Injection Volume" = .sz_ftox(g("inj_vol")),
    "Sample Amount" = .sz_ftox(g("smpl_amount")),
    "Dilution Factor" = .sz_ftox(g("dil_factor")),
    #LabSolutions shows (and exports) the original method and batch files, not the copies stored with the data
    "Method File" = { v <- g("orgmethodfile"); if(is.na(v) || !nzchar(v)) g("methodfile") else v },
    "Batch File" = { v <- g("orgbatchfile"); if(is.na(v) || !nzchar(v)) g("batchfile") else v },
    "Data File" = g("datafile"))
  .sz_meta_clean(meta)
}

#' Byte offsets of the fixed-layout File Property blocks
#' @description GCMSsolution (.qgd) and LCsolution (.lcd) store the File Property as one C structure in the
#' order of the LabSolutions XML fields: format version at 4, generated by/time at 20/52, modified by/time at
#' 60/92, code page at 116 (0 = not recorded), then the application version, sample information (vial, type,
#' name, ID, operator, 32 ISTD amounts and the float32 sample amount, dilution factor and injection volume),
#' the acquisition FILETIME and 256-byte file paths. The .qgd offsets were checked against GCMSsolution ASCII
#' exports of the same runs, the LCsolution ones against 16 LCsolution 1.23 files (and chromConverter).
#' \code{vial16}: vial number as uint16 (.qgd); \code{vial}: as a string (LCsolution).
#' @noRd
.sz_qgd_layout <- list(ver = 148, vial16 = 164, type = 172, name = 204, id = 268, oper = 300,
                       amount = 460, dil = 464, inj = 468, acq = 508,
                       data = 580, tune = 1092, batch = 1604, method = 2116)
#' @noRd
.sz_lcsol_layout <- list(ver = 150, vial = 196, type = 210, name = 242, id = 306, oper = 338,
                         amount = 500, dil = 504, inj = 508, acq = 548,
                         data = 652, method = 908, batch = 1676)

#' File/sample metadata from a fixed-layout (non-XML) File Property block
#' @param r The raw "File Property" stream; \code{app} the application name; \code{lay} a layout list
#' (\code{.sz_qgd_layout} or \code{.sz_lcsol_layout}).
#' @noRd
.sz_meta_fixed <- function(cfb, r, app, lay) {
  L <- length(r)
  enc <- .sz_enc(if(L >= 120) .le_i32(r, 116) else NA)
  str_at <- function(o, w = 256) {
    if(is.null(o) || o >= L) return(NA_character_)
    seg <- r[(o + 1):min(L, o + w)]
    z <- which(seg == as.raw(0))[1]
    if(!is.na(z)) seg <- seg[seq_len(z - 1)]
    .sz_decode_str(seg, enc)
  }
  ft <- function(o) if(is.null(o) || o + 8 > L) NA_character_ else .sz_filetime(.le_i32(r, o), .le_i32(r, o + 4))
  f32 <- function(o) {
    if(is.null(o) || o + 4 > L) return(NA_character_)
    v <- readBin(r[o + 1:4], "double", size = 4, endian = "little")
    if(is.finite(v) && v > 0 && v < 1e6) format(signif(v, 6)) else NA_character_
  }
  ver <- trimws(str_at(lay$ver, 16))
  if(is.na(ver) || !nzchar(ver)) ver <- str_at(4, 16)
  vial <- if(!is.null(lay$vial16) && lay$vial16 + 2 <= L) {
    v <- readBin(r[lay$vial16 + 1:2], "integer", size = 2, signed = FALSE, endian = "little")
    if(v > 0) as.character(v) else NA_character_
  } else str_at(lay$vial, 14)
  meta <- list(
    "Data File Name" = basename(cfb$file),
    "Application Name" = app,
    "Version" = ver,
    "Generated" = ft(52),
    "Generated by" = str_at(20, 32),
    "Modified" = ft(92),
    "Modified by" = str_at(60, 32),
    "Operator Name" = str_at(lay$oper, 32),
    "Acquired" = ft(lay$acq),
    "Sample Type" = str_at(lay$type, 32),
    "Sample Name" = str_at(lay$name, 64),
    "Sample ID" = str_at(lay$id, 32),
    "Vial#" = vial,
    "Injection Volume" = f32(lay$inj),
    "Sample Amount" = f32(lay$amount),
    "Dilution Factor" = f32(lay$dil),
    "Method File" = str_at(lay$method),
    "Batch File" = str_at(lay$batch),
    "Data File" = str_at(lay$data),
    "Tuning File" = str_at(lay$tune))
  .sz_meta_clean(meta)
}

#' File/sample metadata of a GCMSsolution (.qgd) file (fixed-offset binary block)
#' @description "Version" is the GCMSsolution version (byte 148, e.g. "4.53"), not the format version at byte 4
#' ("4.00"). The file records no UTC offset: times are shown in this computer's time zone, labelled with the
#' offset used (see \code{.sz_filetime}).
#' @noRd
.sz_meta_qgd <- function(cfb) {
  r <- cfb$read("File Property")
  if(is.null(r) || length(r) < 2200) return(list("Data File Name" = basename(cfb$file), "Application Name" = "GCMSsolution"))
  .sz_meta_fixed(cfb, r, "GCMSsolution", .sz_qgd_layout)
}

#' Base intensity unit of a data item (DII) XML fragment
#' @description Axis 0 lists the units a detector signal can be shown in (\code{<US>}: unit name, conversion
#' factor \code{VF} to the base unit, unit type \code{UT}); \code{DUS} selects the displayed one. The base unit
#' is the unit with \code{VF = 1} of the same type as the displayed unit (e.g. "uV" for a UV-Vis detector
#' displayed in mV), or failing that the first unit with \code{VF = 1}.
#' @param enc Encoding of @StoX@-encoded unit names.
#' @return The unit name, or \code{NA} if the axis is not described.
#' @noRd
.sz_ddi_unit <- function(d, enc = "latin1") {
  ax <- regmatches(d, regexpr("<Axis ID=\"0\"[^>]*>.*?</Axis>", d))
  if(!length(ax)) return(NA_character_)
  dus <- if(grepl("^<Axis ID=\"0\"[^>]*DUS=\"\\d+\"", ax)) sub("^<Axis ID=\"0\"[^>]*DUS=\"(\\d+)\".*$", "\\1", ax) else NA_character_
  us <- regmatches(ax, gregexpr("<US ID=\"\\d+\">.*?</US>", ax))[[1]]
  if(!length(us)) return(NA_character_)
  first <- function(u, tag) { v <- .xml_vals(u, tag); if(length(v)) v[1] else NA_character_ }
  id <- sub("^<US ID=\"(\\d+)\">.*$", "\\1", us)
  vf <- vapply(us, function(u) .sz_hexdbl(first(u, "VF")), numeric(1), USE.NAMES = FALSE)
  ut <- vapply(us, first, character(1), tag = "UT", USE.NAMES = FALSE)
  unit <- vapply(us, first, character(1), tag = "Unit", USE.NAMES = FALSE)
  base <- which(!is.na(vf) & vf == 1)
  sel <- base[ut[base] %in% ut[id %in% dus]]
  k <- if(length(sel)) sel[1] else if(length(base)) base[1] else NA_integer_
  if(is.na(k) || is.na(unit[k]) || !nzchar(unit[k])) NA_character_ else .sz_stox(unit[k], enc)
}

#' Data items (acquisition parameters) of a "2D Data Item" or "3D Data Item" XML stream
#' @description Returns one list per data item (\code{<DII>}): its ID (\code{dsid}), display name, data kind
#' (\code{dk}: 0 = detector chromatogram, 2 = status trace), channel number (\code{cn}), the \code{RDC} value
#' (\code{rdc}; equal to \code{cn} in every file seen), sampling interval
#' (\code{rate}, ms), start delay (\code{delay}, ms), end time (\code{end}, ms), the factor converting stored
#' values to the base unit (\code{cf}), that base unit (\code{unit}) and the ASCII-export section title
#' (\code{atn}). Data items stored HTML-escaped inside another element (older 3D Data Items) are read too.
#' @param enc Encoding of the text (display names may be plain text in the acquisition PC's code page, e.g.
#' Japanese detector names); by default that of the file (\code{.sz_file_enc()}).
#' @noRd
.sz_2ddi <- function(cfb, stream = "LSS Raw Data/2D Data Item", enc = NULL) {
  r <- cfb$read(stream)
  if(is.null(r) || !length(r)) return(list())
  if(is.null(enc)) enc <- .sz_file_enc(cfb)$acq
  s <- .sz_xml_text(r, enc)
  dii <- regmatches(s, gregexpr("<DII[ >].*?</DII>", s))[[1]]
  if(!length(dii) && grepl("&lt;DII", s, fixed = TRUE)) {
    s <- gsub("&lt;", "<", s, fixed = TRUE)
    s <- gsub("&gt;", ">", s, fixed = TRUE)
    s <- gsub("&quot;", "\"", s, fixed = TRUE)
    s <- gsub("&amp;", "&", s, fixed = TRUE)
    dii <- regmatches(s, gregexpr("<DII[ >].*?</DII>", s))[[1]]
  }
  lapply(dii, function(d) {
    g <- function(tag) { v <- .xml_vals(d, tag); if(length(v)) v[1] else NA_character_ }
    list(dsid = g("DSID"), name = .sz_stox(g("DN"), enc),
         dk = suppressWarnings(as.integer(g("DK"))), cn = suppressWarnings(as.integer(g("CN"))),
         rdc = suppressWarnings(as.integer(g("RDC"))),
         rate = suppressWarnings(as.numeric(g("Rate"))),
         delay = .sz_hexdbl(g("DLT")), end = .sz_hexdbl(g("AT")), cf = .sz_hexdbl(g("CF")),
         unit = .sz_ddi_unit(d, enc), atn = g("ATN"))
  })
}

#' The data item describing raw-data stream "Chromatogram Ch<k>"
#' @description Detector chromatograms have data kind 0 and channel number \code{k}; failing that, the item
#' whose ASCII-export title ends in "Ch<k>)]" is used (as in older versions of this reader).
#' @return One element of \code{.sz_2ddi()} output, or NULL.
#' @noRd
.sz_ddi_for_channel <- function(ddi, k) {
  hit <- Filter(function(d) identical(d$dk, 0L) && identical(d$cn, as.integer(k)), ddi)
  if(!length(hit)) hit <- Filter(function(d) isTRUE(grepl(paste0("Ch", k, "\\)\\]$"), d$atn)), ddi)
  if(length(hit)) hit[[1]] else NULL
}

#' Data items of the raw-data streams "Chromatogram Ch<k>" of a file
#' @description Each detector channel (stream "LSS Raw Data/Chromatogram Ch<k>") has its own data item, with its
#' own conversion factor, start delay, unit and ID (which names its peak table). The detector items are those of
#' data kind 0, PDA 3D items excluded (when there is none, the items without a data kind whose ASCII-export title
#' ends in "Ch<k>)]"; they never compete with a data-kind-0 item).
#' Stream \code{k} is matched to an item by, in this order:
#' \itemize{
#'   \item the channel number \code{CN}, when it is unique among the detector items and covers every stream
#'   (every real file seen: one detector item with \code{CN} 1 and \code{RDC} 1);
#'   \item the \code{RDC} value under the same conditions (it may be the raw-data channel when two detectors
#'   both number their channel 1);
#'   \item the "Ch<k>)]" ending of the ASCII-export title (\code{ATN}) under the same conditions;
#'   \item when there are as many detector items as streams, the order of the items by detector number (from the
#'   ID, e.g. "LC.1.1.DET.2.CH#1"), channel number and position. With more than one stream this layout is
#'   ambiguous, and a warning names the assignment made.
#' }
#' Two complete assignments that disagree also give a warning (the \code{CN} one is used). Otherwise each
#' stream whose channel number identifies one item gets it; when several items share the stream's channel
#' number, the one whose detector number (\code{DET.<k>} in the ID) equals the stream number is used, else the
#' first in detector order, with the same warning as for the detector-order match. A stream that no
#' item describes gets \code{NULL} and a warning: its values are then given as stored (not converted to the
#' detector's unit) and its retention times start at 0.
#' @param ks Channel numbers \code{k} of the non-empty streams; \code{ddi} output of \code{.sz_2ddi()}.
#' @return A list of data items (or \code{NULL}) along \code{ks}.
#' @noRd
.sz_match_2d <- function(ks, ddi, file = "") {
  out <- vector("list", length(ks))
  if(!length(ks)) return(out)
  #(when no detector item has data kind 0, an item without a data kind counts when its ASCII-export title is that
  #of a chromatogram channel; it never competes with a data-kind-0 item)
  det <- Filter(function(d) identical(d$dk, 0L) && !isTRUE(grepl("\\.3D$", d$dsid)), ddi)
  if(!length(det)) det <- Filter(function(d) is.na(d$dk) && isTRUE(grepl("Ch\\d+\\)\\]$", d$atn)) &&
                                   !isTRUE(grepl("\\.3D$", d$dsid)), ddi)
  num <- function(f) vapply(det, function(d) {
    v <- d[[f]]
    if(length(v) == 1 && !is.na(v)) as.integer(v) else NA_integer_
  }, integer(1))
  atn <- vapply(det, function(d) {
    a <- d$atn
    if(isTRUE(grepl("Ch\\d+\\)\\]$", a))) as.integer(sub("^.*Ch(\\d+)\\)\\]$", "\\1", a)) else NA_integer_
  }, integer(1))
  by_key <- function(v) {
    if(!length(v) || anyNA(v) || anyDuplicated(v)) return(NULL)
    m <- match(ks, v)
    if(anyNA(m)) NULL else m
  }
  keys <- list(cn = by_key(num("cn")), rdc = by_key(num("rdc")), atn = by_key(atn))
  keys <- keys[!vapply(keys, is.null, logical(1))]
  lab <- function(m) paste0("Ch", ks, " = ", vapply(det[m], function(d) if(is.na(d$name)) d$dsid else d$name, ""), collapse = ", ")
  fn <- basename(file)
  if(length(keys)) {
    m <- keys[[1]]
    if(any(vapply(keys[-1], function(x) !identical(x, m), logical(1)))) {
      warning("The detector channels of '", fn, "' match their data items differently by channel number and by other ",
              "identifiers; they were matched by channel number (", lab(m), "). Check the detector names, units and ",
              "retention times.", call. = FALSE)
    }
    return(det[m])
  }
  if(length(det) && length(det) == length(ks)) {
    dn <- suppressWarnings(as.integer(sub("^.*\\.DET\\.(\\d+)\\..*$", "\\1", vapply(det, function(d) if(is.na(d$dsid)) "" else d$dsid, ""))))
    m <- integer(length(ks))
    m[order(ks)] <- order(dn, num("cn"), seq_along(det), na.last = TRUE)
    if(length(ks) > 1) {
      warning("The detector channels of '", fn, "' could not be matched to their data items by channel number; they ",
              "were matched in detector order (", lab(m), "). Check the detector names, units and retention times.",
              call. = FALSE)
    }
    return(det[m])
  }
  #Partial: streams whose channel number identifies one item; when several items share it, the one whose
  #detector number equals the stream number, else the first in detector order (with a warning)
  cn <- num("cn")
  dn <- suppressWarnings(as.integer(sub("^.*\\.DET\\.(\\d+)\\..*$", "\\1", vapply(det, function(d) if(is.na(d$dsid)) "" else d$dsid, ""))))
  amb <- integer(0); ambj <- integer(0)
  for(i in seq_along(ks)) {
    j <- which(!is.na(cn) & cn == ks[i])
    if(length(j) > 1) {
      jj <- j[!is.na(dn[j]) & dn[j] == ks[i]]
      j <- if(length(jj) == 1) jj else j[order(dn[j], seq_along(j), na.last = TRUE)][1]
      amb <- c(amb, i); ambj <- c(ambj, j)
    }
    if(length(j) == 1) out[i] <- list(det[[j]])
  }
  if(length(amb)) {
    warning("The detector channels of '", fn, "' could not be matched to their data items by channel number; they ",
            "were matched in detector order (", paste0("Ch", ks[amb], " = ", vapply(det[ambj], function(d) if(is.na(d$name)) d$dsid else d$name, ""),
                                                      collapse = ", "), "). Check the detector names, units and retention times.",
            call. = FALSE)
  }
  miss <- ks[vapply(out, is.null, logical(1))]
  if(length(miss)) {
    warning("No data item describes detector channel", if(length(miss) > 1) "s", " ", paste0("'Chromatogram Ch", miss, "'", collapse = ", "),
            " of '", fn, "': ", if(length(miss) > 1) "their" else "its", " values are given as stored (not converted to the ",
            "detector's unit) and ", if(length(miss) > 1) "their" else "its", " retention times start at 0.", call. = FALSE)
  }
  out
}

#' Detector number of a data item or peak-table ID ("LC.1.1.DET.2.CH#1" -> "LC.1.1.DET.2"), or NA
#' @noRd
.sz_det_prefix <- function(id) {
  ifelse(!is.na(id) & grepl("\\.DET\\.\\d+(\\.|$)", id), sub("^(.*\\.DET\\.\\d+)(\\..*)?$", "\\1", id), NA_character_)
}

#' Which of the data items \code{hits} a peak-table stream ID belongs to
#' @description The table stream is named "PT-<data item ID>", where long IDs are cut short (e.g.
#' "PT-GC.1.1.DET.1.DataSourceID_" for item "GC.1.1.DET.1.DataSourceID_Det" of "LSS Data Processing/2D Data Item",
#' while the raw-data item is "GC.1.1.DET.1.DetCh"). Matched, in this order, by equal ID, by ID prefix, by
#' detector number when that identifies a single item (not when the ID is, or begins, that of a raw data item
#' in \code{items} that no matched channel carries, e.g. channel 2 of the same detector with no decoded
#' stream), and through the processing data items (\code{ddi_dp}, equal ID or prefix): the "Ch<k>)]" ending
#' of their ASCII-export title, matched to \code{ks}.
#' @param items The raw data items ("LSS Raw Data/2D Data Item", \code{.sz_2ddi()} output).
#' @return The index into \code{hits}, or NA.
#' @noRd
.sz_pt_owner <- function(id, hits, ks, ddi_dp = list(), items = list()) {
  ds <- vapply(hits, function(h) if(is.null(h) || is.na(h$dsid)) NA_character_ else h$dsid, "")
  one <- function(j) if(length(j) == 1) j else NA_integer_
  j <- one(which(!is.na(ds) & ds == id))
  if(is.na(j)) j <- one(which(!is.na(ds) & startsWith(ds, id)))
  if(is.na(j)) {
    p <- .sz_det_prefix(id)
    #(not when the ID is itself another, unmatched raw data item, e.g. channel 2 of the same detector)
    other <- vapply(items, function(d) isTRUE(startsWith(d$dsid, id)) && !d$dsid %in% ds, logical(1))
    if(!is.na(p) && !any(other)) j <- one(which(.sz_det_prefix(ds) %in% p))
  }
  if(is.na(j) && length(ddi_dp)) {
    dp <- Filter(function(d) isTRUE(d$dsid == id), ddi_dp)
    if(!length(dp)) dp <- Filter(function(d) isTRUE(startsWith(d$dsid, id)), ddi_dp)
    a <- if(length(dp) == 1) dp[[1]]$atn else NA_character_
    if(isTRUE(grepl("Ch\\d+\\)\\]$", a))) j <- one(which(ks == as.integer(sub("^.*Ch(\\d+)\\)\\]$", "\\1", a))))
  }
  j
}

#' Peak table stream ("VER1" layout) to an lcqc-style peak table
#' @noRd
.sz_read_ptable <- function(r) {
  if(is.null(r) || length(r) < 20 || !identical(r[1:4], charToRaw("VER1"))) return(NULL)
  n <- .le_i32(r, 4)
  if(is.na(n) || n <= 0) return(NULL)
  bl <- (length(r) - 20) %/% n
  if(bl < 192) return(NULL)
  o <- 20 + (seq_len(n) - 1) * bl
  i32 <- function(k) vapply(o, function(oo) .le_i32(r, oo + k), integer(1))
  f64 <- function(k) vapply(o, function(oo) readBin(r[oo + k + 1:8], "double", size = 8, endian = "little"), numeric(1))
  area <- f64(8)
  data.frame(Peak = seq_len(n),
             RTime = round(i32(4) / 60000, 4),
             ITime = round(i32(56) / 60000, 4),
             FTime = round(i32(60) / 60000, 4),
             Area = area,
             Height = f64(24),
             AH = round(f64(64), 4),
             Name = NA_character_,
             Area_Percent = area / sum(area, na.rm = TRUE) * 100,
             stringsAsFactors = FALSE)
}

#' PDA multi-chromatogram channels set up in LabSolutions (the "Multi Chromato Table")
#' @description The table is a 16-byte header (int32 record count at byte 0, 17 in all files seen) followed by
#' one 32-byte record per channel: wavelength x 100 (int32, byte 0), derivative coefficient x 100 (int32, byte 4;
#' i-PDeA derivative chromatograms), derivative order (int32, byte 8; 0 = plain absorbance), bandwidth in nm
#' (uint16, byte 12) and a processing flag byte (byte 14; bit 0 is set on spectrally processed channels, seen
#' with i-DReC dynamic range extension and with i-PDeA II deconvolution). Bytes 14-15 are not part of the
#' bandwidth. Record 1 is LabSolutions' channel 0 (see \code{.sz_pda_listed()}), record \code{r} channel
#' \code{r - 1}. LabSolutions files keep the table under "LSS Data Processing", LCsolution files under
#' "LC Data Processing".
#' @return A data.frame with columns \code{ch} (record number), \code{wl} (nm), \code{bw} (nm), \code{dorder},
#' \code{dcoef} and \code{pflag} (zero rows if there is no table).
#' @noRd
.sz_pda_channels <- function(cfb) {
  empty <- data.frame(ch = integer(0), wl = numeric(0), bw = numeric(0), dorder = integer(0), dcoef = numeric(0),
                      pflag = integer(0))
  r <- cfb$read("LSS Data Processing/Multi Chromato Table")
  if(is.null(r)) r <- cfb$read("LC Data Processing/Multi Chromato Table")
  if(is.null(r) || length(r) < 48) return(empty)
  n <- .le_i32(r, 0)
  if(is.na(n) || n <= 0) return(empty)
  n <- min(n, (length(r) - 16) %/% 32)
  if(n <= 0) return(empty)
  o <- 16 + (seq_len(n) - 1) * 32
  i32 <- function(k) vapply(o, function(x) .le_i32(r, x + k), integer(1))
  bw <- vapply(o, function(x) readBin(r[x + 13:14], "integer", n = 1, size = 2, signed = FALSE, endian = "little"), integer(1))
  data.frame(ch = seq_len(n), wl = i32(0) / 100, bw = bw, dorder = i32(8), dcoef = i32(4) / 100,
             pflag = as.integer(r[o + 15]))
}

#' Name of the peak table of PDA channel \code{k} (LabSolutions numbering)
#' @description "Peak Table(PDA-Ch<k>): <wavelength> nm", as \code{read_shim()} names the table of the same
#' channel in a LabSolutions ASCII export, plus ", <n>th derivative x<coefficient>" for derivative (i-PDeA)
#' channels, " (i-PDeA II deconvolution)" for channels with a stored deconvolution result and
#' " (processed: i-DReC/i-PDeA II)" for other spectrally processed channels (flag bit 0), so that tables
#' LabSolutions integrated on processed chromatograms are not mistaken for plain-absorbance results.
#' @param ch One row of \code{.sz_pda_channels()} output, or NULL.
#' @param deconv \code{TRUE} if the file holds an i-PDeA II deconvolution result for the channel.
#' @noRd
.sz_pda_ptname <- function(k, ch = NULL, deconv = FALSE) {
  nm <- paste0("Peak Table(PDA-Ch", k, ")")
  if(is.null(ch) || !nrow(ch)) return(nm)
  if(isTRUE(ch$wl > 0)) nm <- paste0(nm, ": ", round(ch$wl, 2), " nm")
  if(isTRUE(ch$dorder > 0)) {
    ord <- ch$dorder
    suf <- if(ord %% 100 %in% 11:13) "th" else switch(as.character(ord %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
    nm <- paste0(nm, ", ", ord, suf, " derivative x", format(ch$dcoef))
  }
  if(isTRUE(deconv)) {
    nm <- paste0(nm, " (i-PDeA II deconvolution)")
  } else if(isTRUE(bitwAnd(ch$pflag, 1L) == 1L)) nm <- paste0(nm, " (processed: i-DReC/i-PDeA II)")
  nm
}

#' PDA channels that LabSolutions lists for a file
#' @description LabSolutions numbers the records of the Multi Chromato Table from 0. Channel 0 (record 1) is
#' the chromatogram at the wavelength last picked in the PDA data view (190 nm unless changed; LCsolution files
#' may store 0): LabSolutions does not list it in ASCII exports even when it is integrated. Channels 1-16 are
#' records 2-17, and records not in use keep a default wavelength (254 nm). LabSolutions lists the channels of
#' the data processing (usually 1 to N; a run may list e.g. only Ch2); the file records them through the
#' per-channel processing result it writes for each ("SD-PDA...<k>" streams; "Slice Data-1<kk>" in LCsolution
#' files), whereas the peak tables of channels removed later stay in the file. Checked against the LabSolutions
#' 5.117 ASCII exports of six runs (four LC-2050 runs, two Shimadzu sample files): the listed channels (count,
#' numbers and wavelengths) agree in all six, whereas listing every channel with a peak-table stream would have
#' added a stale, empty channel in two of them and 15 empty channels in one. In about 2,900 LabSolutions exports
#' the listed channels are 1 to N, except in one batch of 10 runs that lists only Ch2 ("# of Channels 1"; no
#' binary file of that batch was available to check).
#'
#' Files without such results: the channels with a non-empty peak table, else every channel 1-16 (the
#' rows of the table, as configured). For the chromatograms of LCsolution files (table under "LC Data
#' Processing") \code{.sz_read_lcd()} does not use this list: it takes every row set up in the table.
#' @param nrec Number of records of the Multi Chromato Table.
#' @return Channel numbers (LabSolutions numbering, so record \code{k + 1}), in increasing order, with attribute
#' \code{"src"}: \code{"slice"} (processing results), \code{"ptable"} (peak tables) or \code{"table"} (all rows).
#' @noRd
.sz_pda_listed <- function(cfb, nrec) {
  P <- cfb$streams$path
  sd <- c(suppressWarnings(as.integer(sub("^.*\\.(\\d+)$", "\\1", grep("^LSS Data Processing/SD-PDA\\..*\\.\\d+$", P, value = TRUE)))),
          suppressWarnings(as.integer(sub("^.*-", "", grep("^LC Data Processing/Slice Data-1\\d\\d$", P, value = TRUE)))) - 100L)
  ok <- function(k, src) structure(sort(unique(k[!is.na(k) & k >= 1 & k < nrec])), src = src)
  k <- ok(sd, "slice")
  if(length(k)) return(k)
  pts <- grep("^LSS Data Processing/PT-PDA\\..*\\.\\d+$", P, value = TRUE)
  has <- vapply(pts, function(p) { r <- cfb$read(p); length(r) >= 8 && isTRUE(.le_i32(r, 4) > 0) }, logical(1))
  k <- ok(suppressWarnings(as.integer(sub("^.*\\.(\\d+)$", "\\1", pts[has]))), "ptable")
  if(length(k)) return(k)
  structure(seq_len(max(0L, nrec - 1L)), src = "table")
}

#--- PDA chromatogram extraction (shared by read_shim_bin() and extract_pda_chroms()) ----

#' Weights that average a spectrum over a wavelength band, as LabSolutions does
#' @description LabSolutions builds a PDA multi-chromatogram at wavelength \code{w} with bandwidth \code{bw} in
#' one of two ways, depending on the generation of the PDA method stored with the data:
#' \itemize{
#'   \item \code{interp = TRUE} (current methods, \code{GUD} revision 19 or later): the mean of the linearly
#'   interpolated spectrum over \code{[w - bw, w + bw]} (checked against 652 multi-chromatograms of LabSolutions
#'   ASCII exports of LC-2050 data: within 1 uAU of the exported whole numbers, which differ from the rounded
#'   computed values by 1 uAU at about 0.6\% of the points, all within 0.005 uAU of a rounding boundary). The weights
#'   are the exact ones of that mean
#'   (trapezoid integral of the piecewise-linear interpolant). A band reaching past the recorded range is clipped
#'   to it and averaged over the part that was recorded (this reproduces LabSolutions' 190 nm peak heights on an
#'   LC-2050 PDA, whose first diode is at 188.97 nm). Zero-width intervals (repeated wavelengths) are skipped,
#'   so the weights stay finite and sum to 1.
#'   \item \code{interp = FALSE} (older method layouts, revision below 19): the plain mean of the diodes within
#'   \code{w +/- bw} (checked against the exports of Shimadzu's PDA demo and library-search samples: within 1 uAU
#'   of the exported whole numbers, and against stored i-PDeA sample peak areas). With no diode in the band, the interpolated
#'   rule is used.
#' }
#' The chromatogram is \code{cube \%*\% weights}. \code{bw <= 0} gives the interpolated value at \code{w}.
#' @param lam Wavelengths of the diodes (nm), \code{w} the wavelength and \code{bw} the bandwidth (nm).
#' @param interp Interpolated mean (\code{TRUE}) or plain diode mean (\code{FALSE}); see
#' \code{.sz_pda_band_interp()}.
#' @noRd
.sz_band_weights <- function(lam, w, bw, interp = TRUE) {
  n <- length(lam); wt <- numeric(n)
  if(n == 1L) { wt[1L] <- 1; return(wt) }
  bw <- suppressWarnings(as.numeric(bw))[1]
  if(!isTRUE(interp) && isTRUE(bw > 0)) {
    j <- which(abs(lam - w) <= bw + 1e-6)
    if(length(j)) { wt[j] <- 1 / length(j); return(wt) }
  }
  o <- order(lam); x <- lam[o]
  lo <- max(w - bw, x[1L]); hi <- min(w + bw, x[n])
  if(!isTRUE(bw > 0) || !isTRUE(hi > lo)) {
    #single wavelength: linear interpolation between the two neighbouring diodes
    v <- min(max(w, x[1L]), x[n])
    k <- findInterval(v, x, all.inside = TRUE)
    h <- x[k + 1L] - x[k]
    t <- if(h > 0) (v - x[k]) / h else 1
    wt[k] <- 1 - t; wt[k + 1L] <- wt[k + 1L] + t
  } else {
    k <- which(x[-n] < hi & x[-1L] > lo & x[-1L] > x[-n])  #diode intervals overlapping the band (zero-width ones skipped)
    h <- x[k + 1L] - x[k]
    ta <- (pmax(lo, x[k]) - x[k]) / h
    tb <- (pmin(hi, x[k + 1L]) - x[k]) / h
    wt[k] <- wt[k] + h * ((tb - tb^2 / 2) - (ta - ta^2 / 2))
    wt[k + 1L] <- wt[k + 1L] + h * (tb^2 / 2 - ta^2 / 2)
    wt <- wt / (hi - lo)
  }
  out <- numeric(n); out[o] <- wt
  out
}

#' Chromatograms at given wavelengths (and the Max Plot) from a zeroed PDA matrix
#' @param cube Numeric matrix, one row per spectrum and one column per wavelength (already zeroed).
#' @param rt Retention times (min) of the rows; \code{lam} wavelengths (nm) of the columns.
#' @param wls,bws Wavelengths and bandwidths (nm) of the chromatograms to extract.
#' @param interval Sampling interval (ms), for the info list only.
#' @param interp Band rule passed to \code{.sz_band_weights()}.
#' @param nms Optional names of the chromatograms (default: \code{as.character(round(w, 2))}).
#' @return \code{list(chroms, info)}: chromatograms named by wavelength (\code{as.character(round(w, 2))}, or
#' \code{nms}) with columns "R.Time" and "Intensity (<name>)", then "Max Plot" if requested; wavelengths outside
#' the recorded range are skipped with a warning.
#' @noRd
.sz_pda_extract <- function(cube, rt, lam, wls, bws, maxplot = TRUE, interval = NA_real_, interp = TRUE, nms = NULL) {
  chroms <- list(); info <- list()
  n <- nrow(cube)
  st <- if(n) round(min(rt), 4) else NA_real_
  en <- if(n) round(max(rt), 4) else NA_real_
  for(i in seq_along(wls)) {
    w <- wls[i]
    if(!is.finite(w) || w < min(lam) - 1 || w > max(lam) + 1) {
      warning("Wavelength ", w, " nm is outside the recorded PDA range (", min(lam), "-", max(lam), " nm) and was skipped.",
              call. = FALSE)
      next
    }
    wt <- .sz_band_weights(lam, w, bws[i], interp = interp)
    j <- which(wt != 0)
    sig <- as.vector(cube[, j, drop = FALSE] %*% wt[j])
    nm <- if(length(nms) >= i && !is.na(nms[i])) nms[i] else as.character(round(w, 2))
    chroms[[nm]] <- stats::setNames(data.frame(rt, sig), c("R.Time", paste0("Intensity (", nm, ")")))
    info[[nm]] <- list("Interval(msec)" = interval, "# of Points" = length(sig),
                       "Start Time(min)" = st, "End Time(min)" = en,
                       "Intensity Units" = "uAU", "Wavelength(nm)" = w, "Bandwidth(nm)" = bws[i])
  }
  if(maxplot && ncol(cube) && n) {
    #Maximum over wavelengths at each time point, found in C by max.col() ("first": exact comparisons;
    #NA for rows containing NA, as max() gives). It reads the matrix in place (a few MB extra even for a
    #400 MB matrix); apply() or row blocks would make copies of the whole cube.
    sig <- cube[cbind(seq_len(n), max.col(cube, ties.method = "first"))]
    chroms[["Max Plot"]] <- data.frame(R.Time = rt, "Intensity (Max Plot)" = sig, check.names = FALSE)
    info[["Max Plot"]] <- list("Interval(msec)" = interval, "# of Points" = length(sig), "Intensity Units" = "uAU",
                               "Wavelength(nm)" = paste0(min(lam), "-", max(lam)))
  }
  list(chroms = chroms, info = info)
}

#' Make chromatogram column names syntactic, as read_shim() does (e.g. "Intensity (254)" -> "Intensity_254")
#' @noRd
.sz_fix_names <- function(x) {
  colnames(x) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(x))))
  x
}

#' Band rule of the PDA data of a file: interpolated mean (\code{TRUE}) or plain diode mean (\code{FALSE})
#' @description LabSolutions chooses the rule by the generation of the PDA method saved with the data
#' ("GUMM_Information/ShimadzuPDA.1/PDA.1.METHOD", revision of its \code{<GUD>} element): revision 19 or later
#' (LC-2050/2060 and SPD-M40 data) uses the interpolated mean, older layouts the plain mean of the diodes in the
#' band. Checked: revision 19 against LC-2050 ASCII exports and SPD-M40 stored peak areas; revisions 0 and 2
#' against the ASCII exports of Shimadzu's PDA demo and library-search samples (within 1 uAU of the exported whole
#' numbers);
#' revision 10 against the stored peak areas of the i-PDeA samples (0.3 \% instead of 2 \% off). For revision 18
#' (i-DReC samples) the stored areas do not tell the two rules apart. Files without that stream (LCsolution files)
#' or without a revision get the interpolated rule, which is not verified for them.
#' @noRd
.sz_pda_band_interp <- function(cfb) {
  p <- grep("^GUMM_Information/ShimadzuPDA\\.\\d+/PDA\\.\\d+\\.METHOD$", cfb$streams$path, value = TRUE)[1]
  r <- if(is.na(p)) NULL else cfb$read(p, n = 512)
  if(!length(r)) return(TRUE)
  s <- rawToChar(r[r != as.raw(0)])
  rev <- regmatches(s, regexpr("<GUD[^>]*\\sRev=\"[0-9]+\"", s))
  rev <- if(length(rev)) suppressWarnings(as.integer(sub("^.*Rev=\"([0-9]+)\"$", "\\1", rev))) else NA_integer_
  !isTRUE(rev < 19)
}

#' Retention times (min) of a PDA matrix
#' @description \code{read_shim_bin()} attaches the exact times as attribute \code{"rt"} and labels the rows
#' with the times rounded to 5 decimals. The attribute is used when it is consistent with the row names (a
#' matrix whose rows were changed keeps no attribute or a stale one). Otherwise, when the labels fit a regular
#' axis with a whole-millisecond start and interval (as acquired), that exact axis is returned; else the labels
#' themselves are used.
#' @param rn Row names; \code{exact} the \code{"rt"} attribute (or NULL).
#' @return A numeric vector, or NULL if the row names are not all numbers.
#' @noRd
.sz_pda_times <- function(rn, exact = NULL) {
  if(is.null(rn)) return(NULL)
  rt <- suppressWarnings(as.numeric(rn))
  if(!length(rt) || anyNA(rt)) return(NULL)
  if(is.numeric(exact) && length(exact) == length(rt) && all(is.finite(exact)) &&
     all(abs(round(exact, 5) - rt) < 1e-8)) return(as.numeric(exact))
  n <- length(rt)
  if(n >= 2) {
    dt <- round((rt[n] - rt[1]) / (n - 1) * 60000)
    t0 <- round(rt[1] * 60000)
    if(dt > 0) {
      ex <- (t0 + (seq_len(n) - 1) * dt) / 60000
      if(all(abs(round(ex, 5) - rt) < 1e-8)) return(ex)
    }
  }
  rt
}

#--- Format-specific readers (return list(chroms, ptables, meta, extra)) ----------

#' @noRd
.sz_read_gcd <- function(cfb) {
  chs <- grep("^LSS Raw Data/Chromatogram Ch\\d+$", cfb$streams$path, value = TRUE)
  chs <- chs[order(as.integer(sub(".*Ch", "", chs)))]
  ddi <- .sz_2ddi(cfb)
  # 'Chromatogram Status' holds int32 values: [3] the acquired span (points x interval, ms) and [4] the time
  # of the first point (ms), which LabSolutions uses for retention times (e.g. 10-40 ms after a zero delay,
  # or the delay itself). It is only used when it is consistent with the channel and the delay. A missing
  # stream gives NULL (the delay is then used); a damaged one stops with the 'lcqc_damaged_file' error.
  st <- cfb$read("LSS Raw Data/Chromatogram Status", n = 16)
  st <- if(length(st) >= 16) .le_i32(st, 0, 4) else NULL
  chans <- list()
  for(p in chs) {
    r <- cfb$read(p)
    if(length(r) < 32) next
    interval <- .le_i32(r, 4)
    nval <- .le_i32(r, 8)
    #The stream holds a 24-byte header and the number of values (doubles) its header states, in some files followed
    #by a few (5) bytes that are not a value: any other size, or a value that cannot be read (NaN), means a damaged
    #file (the chromatogram would end early or have gaps)
    if(is.na(nval) || nval != (length(r) - 24) %/% 8) {
      .cfb_damaged(cfb$file, paste0("the data stream of channel ", sub(".*Ch", "Ch", p), " holds ", (length(r) - 24) %/% 8,
                                    " values instead of the ", nval, " its header states"))
    }
    if(nval <= 0) next
    sig <- readBin(r[24 + seq_len(8 * nval)], "double", n = nval, size = 8, endian = "little")
    if(!all(is.finite(sig))) .cfb_damaged(cfb$file, paste0("value ", which(!is.finite(sig))[1], " of channel ", sub(".*Ch", "Ch", p), " cannot be read"))
    chans[[length(chans) + 1L]] <- list(k = as.integer(sub(".*Ch", "", p)), interval = interval, nval = nval, sig = sig)
  }
  if(!length(chans)) stop("No chromatogram data found in '", basename(cfb$file), "'.")
  ks <- vapply(chans, function(x) x$k, integer(1))
  hits <- .sz_match_2d(ks, ddi, cfb$file)
  chroms <- list(); info <- list()
  for(i in seq_along(chans)) {
    k <- ks[i]; interval <- chans[[i]]$interval; nval <- chans[[i]]$nval; hit <- hits[[i]]
    delay <- if(!is.null(hit) && is.finite(hit$delay)) hit$delay else 0
    t0 <- delay
    if(length(st) == 4 && !anyNA(st) && st[3] == as.numeric(nval) * interval && st[4] >= delay && st[4] - delay <= interval) t0 <- st[4]
    rt <- (t0 + (seq_len(nval) - 1) * interval) / 60000
    nm <- paste0("Ch", k)
    chroms[[nm]] <- data.frame(R.Time = rt, Intensity = chans[[i]]$sig)
    info[[nm]] <- list("Interval(msec)" = interval, "# of Points" = nval,
                       "Start Time(min)" = round(min(rt), 4), "End Time(min)" = round(max(rt), 4),
                       "Intensity Units" = if(!is.null(hit) && !is.na(hit$unit)) hit$unit else "uV")
  }
  rm(chans)
  if(length(chroms) == 1) names(chroms) <- names(info) <- "Chromatogram"

  #Peak tables, named after the channel of their data source ("Peak Table(Ch<k>)", as in the ASCII export) and
  #listed in channel order; a table whose channel cannot be told is named after its data source ID
  pts <- grep("^LSS Data Processing/PT-", cfb$streams$path, value = TRUE)
  ptabs <- list(); pk <- numeric(0); ddi_dp <- NULL
  for(p in pts) {
    tb <- .sz_read_ptable(cfb$read(p))
    if(is.null(tb)) next
    id <- sub("^LSS Data Processing/PT-", "", p)
    j <- .sz_pt_owner(id, hits, ks, items = ddi)
    if(is.na(j)) {
      if(is.null(ddi_dp)) ddi_dp <- .sz_2ddi(cfb, "LSS Data Processing/2D Data Item")
      j <- .sz_pt_owner(id, hits, ks, ddi_dp, items = ddi)
    }
    #the table of another detector's data item whose trace is missing keeps that item's channel ("Ch<k>)]"
    #ending of its ASCII-export title), instead of being taken for the only channel's; the item is the raw one
    #or, for a cut-short ID, the processing one ("PT-GC.1.1.DET.2.DataSourceID_" -> "GC.1.1.DET.2.DataSourceID_Det"),
    #and its channel must be one that is not recorded
    oc <- NA_integer_
    if(is.na(j)) {
      ds <- vapply(hits, function(h) if(is.null(h) || is.na(h$dsid)) NA_character_ else h$dsid, "")
      own <- Filter(function(d) isTRUE(startsWith(d$dsid, id)) && !d$dsid %in% ds && isTRUE(grepl("Ch\\d+\\)\\]$", d$atn)),
                    c(ddi, ddi_dp))
      okc <- unique(as.integer(sub("^.*Ch(\\d+)\\)\\]$", "\\1", vapply(own, function(d) d$atn, ""))))
      if(length(okc) == 1 && !okc %in% ks) oc <- okc
    }
    if(is.na(j) && is.na(oc) && length(ks) == 1) j <- 1L
    nm <- if(!is.na(j)) paste0("Peak Table(Ch", ks[j], ")") else if(!is.na(oc)) paste0("Peak Table(Ch", oc, ")") else paste0("Peak Table(", id, ")")
    nm <- make.unique(c(names(ptabs), nm), sep = " ")[length(ptabs) + 1]
    ptabs[[nm]] <- tb
    pk <- c(pk, if(!is.na(j)) ks[j] else if(!is.na(oc)) oc else Inf)
  }
  ptabs <- ptabs[order(pk)]
  list(chroms = chroms, ptables = ptabs, info = info)
}

#' @noRd
.sz_read_lcd <- function(cfb, wavelengths = "method", bw = NA, maxplot = TRUE, pda = FALSE, ptable = TRUE) {
  has_pda <- .cfb_size(cfb, "PDA 3D Raw Data/3D Raw Data") > 1200
  chroms <- list(); info <- list(); cube <- NULL; lam <- NULL

  #2D detector channels (UV-Vis, RID, FLD, ELSD, ...)
  chs <- grep("^LSS Raw Data/Chromatogram Ch\\d+$", cfb$streams$path, value = TRUE)
  chs <- chs[order(as.integer(sub(".*Ch", "", chs)))]
  enc <- .sz_file_enc(cfb)$acq  #text encoding of the data items (e.g. Japanese detector names)
  ddi <- .sz_2ddi(cfb, enc = enc)
  chans <- list()
  for(p in chs) {
    r <- cfb$read(p)
    if(length(r) < 48) next
    #(a stream that does not end with its last block is noted, so that its readable start is not taken as the whole run)
    dmg <- NULL
    m <- tryCatch(.sz_decode_rc(r, keep_nvals = TRUE, on_damage = function(what) dmg <<- what), error = function(e) e)
    sig <- if(inherits(m, "error")) NULL else .sz_rc_concat(m)
    #A channel with values that cannot be decoded within it would leave gaps (NA) that no later step can handle
    if(!length(sig) || anyNA(sig)) {
      warning("Detector channel '", sub(".*/", "", p), "' in '", basename(cfb$file), "' could not be decoded and was skipped",
              if(inherits(m, "error")) paste0(" (", conditionMessage(m), ")"), ".", call. = FALSE)
      next
    }
    npt <- sum(attr(m, "nvals"))
    rm(m)
    if(length(sig) < npt) {
      warning("Detector channel '", sub(".*/", "", p), "' in '", basename(cfb$file), "': only ", length(sig), " of ", npt,
              " data points could be decoded.", call. = FALSE)
    } else if(!is.null(dmg)) {
      warning("Detector channel '", sub(".*/", "", p), "' in '", basename(cfb$file), "' is damaged: only its first ", length(sig),
              " data points could be read.", call. = FALSE)
    }
    chans[[length(chans) + 1L]] <- list(k = as.integer(sub(".*Ch", "", p)), interval = .le_i32(r, 4), sig = sig)
  }
  r <- sig <- NULL
  #Each channel with its own data item (conversion factor, delay, unit, ID): see .sz_match_2d()
  ks2d <- vapply(chans, function(x) x$k, integer(1))
  hits2d <- .sz_match_2d(ks2d, ddi, cfb$file)
  nm2d <- character(0)  #names of the 2D chromatograms, along ks2d (to name their peak tables)
  for(i in seq_along(chans)) {
    k <- ks2d[i]; interval <- chans[[i]]$interval; sig <- chans[[i]]$sig; hit <- hits2d[[i]]
    chans[i] <- list(NULL)
    delay <- if(!is.null(hit) && is.finite(hit$delay)) hit$delay else 0
    #Stored values are converted to the detector's base unit (e.g. uV) with the data item's factor CF, as
    #LabSolutions does (its peak tables and ASCII exports are in those units)
    cf <- if(!is.null(hit) && is.finite(hit$cf) && hit$cf > 0) hit$cf else 1
    sig <- sig * cf
    #The first point lies one interval after the start delay, the last at the end time (as in LabSolutions
    #ASCII exports and the stored peak tables)
    rt <- (delay + seq_along(sig) * interval) / 60000
    det <- if(!is.null(hit) && !is.na(hit$name) && nzchar(hit$name)) hit$name else paste0("Ch", k)
    nm <- make.unique(c(names(chroms), det))[length(chroms) + 1]
    nm2d[i] <- nm
    chroms[[nm]] <- stats::setNames(data.frame(rt, sig), c("R.Time", paste0("Intensity (", nm, ")")))
    info[[nm]] <- list("Interval(msec)" = interval, "# of Points" = length(sig),
                       "Start Time(min)" = round(min(rt), 4), "End Time(min)" = round(max(rt), 4),
                       "Intensity Units" = if(!is.null(hit) && !is.na(hit$unit)) hit$unit else "uV")
  }
  rm(chans)

  #PDA: extract chromatograms from the 3D data
  chan <- .sz_pda_channels(cfb)
  #The PDA channels LabSolutions lists (LabSolutions numbering: record k + 1 of the channel table)
  listed <- if(nrow(chan)) .sz_pda_listed(cfb, nrow(chan)) else integer(0)
  #LCsolution files (channel table under "LC Data Processing" only) offer every channel set up in the table
  lcsol <- nrow(chan) > 0 && !"LSS Data Processing/Multi Chromato Table" %in% cfb$streams$path
  if(has_pda) {
    #The wavelength table holds a count and that many wavelengths (x 100): a count the stream cannot hold (or a
    #table that is missing) means a damaged file, which would otherwise ask for a huge matrix
    wt <- cfb$read("PDA 3D Raw Data/Wavelength Table")
    nl <- if(length(wt) >= 8) .le_i32(wt, 0) else NA_integer_
    if(is.na(nl) || nl < 1 || nl > (length(wt) - 4) %/% 4) .cfb_damaged(cfb$file, "the PDA wavelength table is missing or damaged")
    lam <- .le_i32(wt, 4, nl) / 100
    #Start delay, rate and end time of the 3D data (3D Data Item, else the PDA entry of the processing
    #2D Data Item). A missing item gives way to the next source; a damaged one stops with 'lcqc_damaged_file'.
    s3 <- .sz_xml_text(cfb$read("PDA 3D Raw Data/3D Data Item"))
    d3 <- .sz_2ddi(cfb, "PDA 3D Raw Data/3D Data Item", enc = enc)
    if(!length(d3)) d3 <- Filter(function(d) isTRUE(grepl("\\.3D$", d$dsid)) || identical(d$name, "PDA"),
                                 .sz_2ddi(cfb, "LSS Data Processing/2D Data Item", enc = enc))
    d3 <- if(length(d3)) d3[[1]] else NULL
    #Sampling interval from the header of the stored Max Plot; if there is none, from the data item
    mp <- cfb$read("PDA 3D Raw Data/Max Plot", n = 24)
    interval <- if(!is.null(mp) && length(mp) >= 8) .le_i32(mp, 4) else NA
    if(is.na(interval) || interval <= 0) interval <- if(!is.null(d3) && isTRUE(d3$rate > 0)) d3$rate else 640
    dlt <- if(!is.null(d3) && is.finite(d3$delay)) d3$delay else 0
    tfun <- function(nr) (dlt + (seq_len(nr) - 1) * interval) / 60000
    interp <- .sz_pda_band_interp(cfb)
    #The cube is by far the largest object here and is never copied: the decoder keeps only the recorded
    #wavelengths, zeroes the spectra against the first one (LabSolutions shows PDA data that way: its ASCII
    #exports and the stored Max Plot are exactly cube - cube[1, ]) and, for the returned 'pda' matrix, sets
    #the dimnames and the attributes "rt" (exact times) and "band_rule" while the matrix is unshared (set later,
    #R would wrap or duplicate it).
    #A spectrum stream that is not made of whole spectra of 'nl' values, or a spectrum that cannot be decoded
    #(NA values), means a damaged file: its chromatograms would end early or have gaps
    cube <- .sz_decode_rc(cfb$read("PDA 3D Raw Data/3D Raw Data"), zero_row = 1L, max_cols = nl,
                          dimnames_fun = if(pda) function(nr, nc) list(round(tfun(nr), 5), lam[seq_len(nc)]),
                          attr_fun = if(pda) function(nr, nc) list(rt = tfun(nr), band_rule = if(interp) "interp" else "diode"),
                          on_damage = function(what) .cfb_damaged(cfb$file, paste("PDA spectra:", what)), expect_vals = nl)
    if(anyNA(cube)) .cfb_damaged(cfb$file, paste("PDA spectra: spectrum", which(rowSums(is.na(cube)) > 0)[1], "cannot be decoded"))
    lam <- lam[seq_len(min(nl, ncol(cube)))]
    rt <- tfun(nrow(cube))
    if(!is.null(d3) && is.finite(d3$end) && nrow(cube) > 1 && abs(dlt + (nrow(cube) - 1) * interval - d3$end) > interval) {
      warning("The PDA time axis of '", basename(cfb$file), "' (", nrow(cube), " spectra from ", round(dlt / 60000, 4),
              " min every ", interval, " ms) does not end at the stored end time (", round(d3$end / 60000, 4),
              " min); check the retention times.", call. = FALSE)
    }
    zdt <- .sz_hexdbl({ v <- .xml_vals(s3, "ZDT"); if(length(v)) v[1] else NA_character_ })
    if(is.finite(zdt) && zdt != 0) {
      warning("The PDA data of '", basename(cfb$file), "' declare a non-zero zero-adjustment time (ZDT = ", zdt,
              "); lcqc zeroes the spectra against the first spectrum, so absorbance values may be offset from LabSolutions.",
              call. = FALSE)
    }

    nms <- NULL
    if(identical(wavelengths, "method")) {
      #The channels LabSolutions lists, in channel order, named by wavelength as read_shim() names the
      #multi-chromatograms of the ASCII export of the same run. LCsolution files: every channel set up in the
      #table, in table order, record 1 included (which channels LCsolution lists has not been checked)
      cr <- if(lcsol) chan else chan[listed + 1L, , drop = FALSE]
      ok <- is.finite(cr$wl) & cr$wl > 0
      #(a channel without a wavelength is reported when the file says it is in use; rows taken as a fallback
      #that have none, and LCsolution rows without one, are simply not set up)
      if(any(!ok) && !lcsol && !identical(attr(listed, "src"), "table")) {
        z <- listed[!ok]
        warning("PDA channel", if(length(z) > 1) "s", " ", paste(z, collapse = ", "), " of '", basename(cfb$file), "' ",
                if(length(z) > 1) "have" else "has", " no wavelength (0 nm) in the channel table and ", if(length(z) > 1) "were" else "was",
                " not extracted. Specify the wavelengths to extract ", if(length(z) > 1) "them" else "it", ".", call. = FALSE)
      }
      cr <- cr[ok, , drop = FALSE]
      #A channel with exactly the settings of an earlier one gives the same trace, which read_shim() keeps once
      cr <- cr[!duplicated(cr[, c("wl", "bw", "dorder", "dcoef", "pflag")]), , drop = FALSE]
      wls <- cr$wl
      bws <- cr$bw
      #Implausible stored bandwidths fall back to the LabSolutions default of 4 nm
      bws[is.na(bws) | bws > 100] <- 4
      #Channels of the same wavelength are told apart as read_shim() does: "<wavelength> (PDA-Ch<k>)"
      nms <- as.character(round(wls, 2))
      clash <- nms %in% nms[duplicated(nms)]
      nms[clash] <- paste0(nms[clash], " (PDA-Ch", cr$ch[clash] - 1L, ")")
      if(!length(wls)) {
        warning(if(nrow(chan)) "No PDA channel with a wavelength is set up in '" else "No PDA channel (wavelength) table was found in '",
                basename(cfb$file), "'; a chromatogram is extracted at 254 nm. Specify the wavelengths to extract other channels.",
                call. = FALSE)
        wls <- 254; bws <- 4; nms <- NULL
      }
    } else {
      wls <- as.numeric(wavelengths)
      bws <- rep(4, length(wls))
    }
    if(!all(is.na(bw))) {
      ub <- rep_len(suppressWarnings(as.numeric(bw)), length(wls))
      bws[!is.na(ub)] <- ub[!is.na(ub)]
    }
    ex <- .sz_pda_extract(cube, rt, lam, wls, bws, maxplot = maxplot, interval = interval, interp = interp, nms = nms)
    chroms <- c(chroms, ex$chroms)
    info <- c(info, ex$info)
    rm(ex)
  }
  if(!length(chroms)) stop("No chromatogram or PDA data found in '", basename(cfb$file), "'.")

  #Peak tables. A 2D detector table ('PT-<data item ID>') is named after its chromatogram. 'PT-PDA...<k>' belongs
  #to PDA channel k (LabSolutions numbering); only the tables of the channels LabSolutions lists are returned,
  #named as read_shim() names them in the ASCII export ("Peak Table(PDA-Ch1): 343 nm"). Tables are listed in
  #the order of the chromatograms (2D detectors first, then PDA channels by number).
  pts <- grep("^LSS Data Processing/PT-", cfb$streams$path, value = TRUE)
  ptabs <- list(); pkey <- numeric(0); processed <- character(0)
  if(length(pts)) {
    id <- sub("^LSS Data Processing/PT-", "", pts)
    kp <- suppressWarnings(as.integer(sub(".*\\.(\\d+)$", "\\1", id)))
    is_pda <- grepl("^PDA\\.", id) & !is.na(kp)
    if(!nrow(chan) && any(is_pda)) listed <- .sz_pda_listed(cfb, max(kp[is_pda]) + 1L)
    ddi_dp <- NULL
    for(i in seq_along(pts)) {
      if(is_pda[i] && !kp[i] %in% listed) next
      tb <- .sz_read_ptable(cfb$read(pts[i]))
      if(is.null(tb)) next
      if(is_pda[i]) {
        k <- kp[i]
        ch <- if(k < nrow(chan)) chan[k + 1L, , drop = FALSE] else NULL
        dec <- paste0("LSS Data Processing/PDVR-", id[i]) %in% cfb$streams$path
        nm <- .sz_pda_ptname(k, ch, deconv = dec)
        if(!is.null(ch) && isTRUE(ch$dorder > 0)) processed <- c(processed, deriv = nm)
        if(!is.null(ch) && (dec || isTRUE(bitwAnd(ch$pflag, 1L) == 1L))) processed <- c(processed, spec = nm)
        key <- 2e6 + k
      } else {
        j <- .sz_pt_owner(id[i], hits2d, ks2d, items = ddi)
        if(is.na(j)) {
          if(is.null(ddi_dp)) ddi_dp <- .sz_2ddi(cfb, "LSS Data Processing/2D Data Item", enc = enc)
          j <- .sz_pt_owner(id[i], hits2d, ks2d, ddi_dp, items = ddi)
        }
        if(!is.na(j)) {
          det <- nm2d[j]
          key <- j
        } else {
          #no decoded chromatogram: name the table after its data item (stream names may be cut short)
          h <- Filter(function(d) isTRUE(d$dsid == id[i]) || isTRUE(startsWith(d$dsid, id[i])), c(ddi, ddi_dp))
          det <- if(length(h) && !is.na(h[[1]]$name) && nzchar(h[[1]]$name)) h[[1]]$name else id[i]
          key <- 1e6 + i
        }
        nm <- paste0("Peak Table(", det, ")")
      }
      nm <- make.unique(c(names(ptabs), nm))[length(ptabs) + 1]
      ptabs[[nm]] <- tb
      pkey <- c(pkey, key)
    }
    ptabs <- ptabs[order(pkey)]
  }
  if(length(processed) && isTRUE(ptable)) {
    q <- function(x) paste0("'", unique(x), "'", collapse = ", ")
    what <- c(if(any(names(processed) == "deriv")) paste(q(processed[names(processed) == "deriv"]), "on derivative chromatograms (i-PDeA)"),
              if(any(names(processed) == "spec")) paste(q(processed[names(processed) == "spec"]),
                                                       "on spectrally processed chromatograms (i-DReC range extension or i-PDeA II deconvolution)"))
    warning("In '", basename(cfb$file), "', LabSolutions integrated ", paste(what, collapse = " and "),
            ". The extracted chromatograms are plain absorbance, so the heights and areas in these tables ",
            if(any(names(processed) == "spec")) "may not match them." else "will not match them.", call. = FALSE)
  }
  list(chroms = chroms, ptables = ptabs, info = info,
       pda = if(pda && !is.null(cube)) cube else NULL)
}

#' TIC and extracted-ion chromatograms of a GCMSsolution (.qgd) file
#' @description The stored "TIC Data" is the plain sum of the raw centroid intensities of each scan, and every
#' centroid carries the detector base level recorded in its scan header (470 counts in all files seen).
#' GCMSsolution subtracts that level from each centroid (without clipping at 0) for its TIC, mass
#' chromatograms, peak tables and ASCII exports, so the TIC is returned as "TIC Data" minus (number of
#' centroids x base level) - matching the GCMSsolution TIC (exactly in four of the five files checked, all
#' written by GCMSsolution 4.53; the fifth differs by up to ~1.3% of its baseline level, i.e. 0.02% of its TIC
#' maximum, for a reason not known) - and EICs are sums of (intensity - base level).
#' If the raw scans are missing or do not line up with the TIC (checked through the retention time in each
#' scan header), the stored values are returned with a warning.
#' @noRd
.sz_read_qgd <- function(cfb, mz = NULL, mz_tol = 0.5) {
  #Invalid masses or tolerance stop here (as in read_andi()), instead of giving a trace named "NA" or a
  #misleading "no ion signal" warning
  if(length(mz)) {
    mzv0 <- suppressWarnings(as.numeric(mz))
    if(anyNA(mzv0) || !is.numeric(mz_tol) || length(mz_tol) != 1 || !is.finite(mz_tol) || mz_tol < 0)
      stop("Arguments 'mz' (numeric m/z values) and 'mz_tol' (a single non-negative number) are invalid.", call. = FALSE)
  }
  fn <- basename(cfb$file)
  ticr <- cfb$read("GCMS Raw Data/TIC Data")
  if(!length(ticr)) stop("No TIC data found in '", fn, "'.")
  rtr <- cfb$read("GCMS Raw Data/Retention Time")
  #One retention time (int32) per TIC value (uint64): streams of other sizes (or a missing time stream) mean a
  #damaged file, whose TIC would otherwise end early without notice
  if(length(ticr) %% 8 || length(rtr) %% 4 || length(rtr) %/% 4 != length(ticr) %/% 8) {
    .cfb_damaged(cfb$file, paste0("the TIC holds ", length(ticr) %/% 8, " values but the retention time stream holds ",
                                  length(rtr) %/% 4))
  }
  tic <- .le_u64(ticr)
  rtms <- readBin(rtr, "integer", n = length(rtr) %/% 4, size = 4, endian = "little")
  n <- length(tic)
  if(anyNA(rtms)) .cfb_damaged(cfb$file, "the retention time stream holds values that cannot be read")
  rt <- rtms / 60000

  #Detector base level: read once from the scan headers of the raw data, used for the TIC and the EICs
  r <- cfb$read("GCMS Raw Data/MS Raw Data")
  scans <- if(length(r)) .sz_qgd_scans(r, n) else NULL
  ns <- if(is.null(scans)) 0L else scans$n
  ix <- seq_len(ns)
  aligned <- ns > 0 && isTRUE(all(scans$rt[ix] == rtms[ix]))
  if(aligned) {
    tic[ix] <- tic[ix] - scans$nv[ix] * scans$base[ix]
    if(ns < n) {
      warning("Only ", ns, " of the ", n, " scans of '", fn, "' were found in its raw MS data; the remaining TIC points ",
              "still include the detector base level that GCMSsolution subtracts.", call. = FALSE)
    }
  } else {
    warning("The raw MS scans of '", fn, "' ", if(ns) "do not line up with its TIC" else "were not found",
            "; the TIC is returned as stored, including the detector base level that GCMSsolution subtracts",
            if(length(mz)) ", and extracted-ion chromatograms may be incomplete", ".", call. = FALSE)
  }

  #Relative intensity: 0 throughout for a trace without signal (no division by a zero maximum)
  mk <- function(int) {
    mx <- suppressWarnings(max(int, na.rm = TRUE))
    rel <- if(is.finite(mx) && mx > 0) round(int / mx * 100, 2) else rep(0, length(int))
    data.frame(Ret.Time = rt, Abs = int, Rel = rel)
  }
  chroms <- list(TIC = stats::setNames(mk(tic), c("Ret.Time", "Absolute Intensity (TIC)", "Relative Intensity (TIC)")))
  info <- list(TIC = list("# of Points" = n, "Start Time(min)" = round(min(rt), 4), "End Time(min)" = round(max(rt), 4)))

  if(length(mz)) {
    mzv <- suppressWarnings(as.numeric(mz))
    eic <- .sz_qgd_eic(cfb, n, mzv, mz_tol, r = r, scans = scans, subtract_base = aligned)
    #Requested masses that matched no centroid at all (not scanned, or absent): say so instead of returning
    #an unexplained flat trace
    nhit <- attr(eic, "nhit"); rng <- attr(eic, "mzrange")
    empty <- if(length(nhit) == length(mzv)) which(nhit == 0) else integer(0)
    if(length(empty)) {
      warning("No ion signal was found at m/z ", paste(sprintf("%.2f", mzv[empty]), collapse = ", "), " (+/- ", mz_tol, ") in '", fn, "'",
              if(length(rng) == 2 && all(is.finite(rng))) paste0(" (recorded m/z range ", sprintf("%.2f", rng[1]), "-", sprintf("%.2f", rng[2]), ")"),
              "; the extracted-ion chromatogram", if(length(empty) > 1) "s are" else " is", " all zero.", call. = FALSE)
    }
    for(i in seq_along(mz)) {
      nm <- sprintf("%.2f", mzv[i])
      chroms[[nm]] <- stats::setNames(mk(eic[, i]), c("Ret.Time", paste0(c("Absolute Intensity (", "Relative Intensity ("), nm, ")")))
      info[[nm]] <- list("m/z" = nm, "m/z tolerance" = mz_tol)
    }
  }
  list(chroms = chroms, ptables = list(), info = info)
}

#' Scan headers of the "MS Raw Data" stream of a .qgd file
#' @description Each scan is a 32-byte header followed by \code{nv} centroids of (2 + \code{nb}) bytes:
#' a uint16 m/z (x 20) and an \code{nb}-byte little-endian intensity. Header bytes (0-based) 0-3 hold the scan
#' number, 4-7 the retention time (ms, int32), 10-11 the detector base level, 20-21 \code{nb} and 22-23
#' \code{nv} (uint16). The walk stops at the first scan whose data would run past the end of the stream.
#' @param r Raw vector of the stream; \code{nscan} the number of scans expected (from the TIC).
#' @return A list with \code{n} (number of complete scans found) and, per expected scan, the byte offset
#' \code{off} and retention time \code{rt} (ms; doubles) and the integers \code{nb}, \code{nv} and \code{base}
#' (0 for scans not found).
#' @noRd
.sz_qgd_scans <- function(r, nscan, chunk_bytes = 4194304) {
  L <- length(r)
  W <- max(as.numeric(chunk_bytes), 65536)
  off <- numeric(nscan); rt <- numeric(nscan); nb <- integer(nscan); nv <- integer(nscan); base <- integer(nscan)
  n <- 0L; o <- 0; wlo <- 0; whi <- 0; b <- integer(0)
  for(i in seq_len(nscan)) {
    if(o + 32 > L) break
    if(o + 32 > whi) {
      wlo <- o; whi <- min(L, o + W)
      b <- as.integer(r[(wlo + 1):whi])
    }
    q <- o - wlo
    nbi <- b[q + 21L] + 256L * b[q + 22L]
    nvi <- b[q + 23L] + 256L * b[q + 24L]
    end <- o + 32 + nvi * (2 + nbi)
    if(end > L) break
    off[i] <- o; nb[i] <- nbi; nv[i] <- nvi; base[i] <- b[q + 11L] + 256L * b[q + 12L]
    rt[i] <- b[q + 5L] + 256 * b[q + 6L] + 65536 * b[q + 7L] + 16777216 * b[q + 8L]
    n <- i
    o <- end
  }
  list(n = n, off = off, rt = rt, nb = nb, nv = nv, base = base)
}

#' Extracted-ion chromatograms from the raw MS scans of a .qgd file
#' @description Sums, per scan, the centroid intensities (minus the scan's detector base level, as
#' GCMSsolution does; not clipped at 0) whose m/z lies within \code{tol} of each requested value. Scans with
#' no centroid in the window are 0. Scans are processed in chunks of about \code{chunk_bytes} of stream, and
#' intensities are decoded only for matching centroids, so memory use stays at the stream size plus a few
#' tens of MB.
#' @param cfb Reader from \code{.cfb_open()}; \code{nscan} number of scans (rows of the result).
#' @param r,scans Optional: the "MS Raw Data" stream and its \code{.sz_qgd_scans()} table, if already read.
#' @param subtract_base Subtract the per-scan base level (default \code{TRUE}).
#' @return A numeric matrix with \code{nscan} rows and one column per \code{mz} value, with attributes
#' \code{nhit} (number of centroids matched per \code{mz} value) and \code{mzrange} (lowest and highest m/z
#' of all centroids read; NA if none).
#' @noRd
.sz_qgd_eic <- function(cfb, nscan, mz, tol = 0.5, r = NULL, scans = NULL, chunk_bytes = 4194304, subtract_base = TRUE) {
  res <- matrix(0, nrow = nscan, ncol = length(mz))
  nhit <- numeric(length(mz)); mzr <- c(Inf, -Inf)
  done <- function() { attr(res, "nhit") <- nhit; attr(res, "mzrange") <- if(is.finite(mzr[1])) mzr else c(NA_real_, NA_real_); res }
  if(is.null(r)) r <- cfb$read("GCMS Raw Data/MS Raw Data")
  if(!length(r) || !nscan || !length(mz)) return(done())
  if(is.null(scans)) scans <- .sz_qgd_scans(r, nscan, chunk_bytes)
  n <- min(scans$n, nscan)
  if(!n) return(done())
  ix <- seq_len(n)
  off <- scans$off[ix]; nb <- scans$nb[ix]; nv <- scans$nv[ix]
  bl <- if(isTRUE(subtract_base) && length(scans$base) >= n) as.numeric(scans$base[ix]) else numeric(n)
  ends <- off + 32 + nv * (2 + nb)
  grp <- off %/% max(as.numeric(chunk_bytes), 65536)
  gs <- which(c(TRUE, diff(grp) != 0))
  ge <- c(gs[-1L] - 1L, n)
  for(g in seq_along(gs)) {
    sg <- gs[g]:ge[g]
    lo <- off[sg[1L]]; up <- ends[sg[length(sg)]]
    b <- as.integer(r[(lo + 1):up])
    for(w in setdiff(unique(nb[sg]), 0L)) {
      s <- sg[nb[sg] == w & nv[sg] > 0L]
      if(!length(s)) next
      #Byte offset (local to the chunk) and scan number of every centroid
      st <- rep.int(as.integer(off[s] - lo) + 32L, nv[s]) + (sequence(nv[s]) - 1L) * (2L + w)
      sc <- rep.int(s, nv[s])
      mzv <- (b[st + 1L] + 256 * b[st + 2L]) / 20
      mzr <- c(min(mzr[1], mzv), max(mzr[2], mzv))
      for(j in seq_along(mz)) {
        hit <- which(abs(mzv - mz[j]) <= tol)
        if(!length(hit)) next
        nhit[j] <- nhit[j] + length(hit)
        sh <- st[hit]
        iv <- 0
        for(q in seq_len(w)) iv <- iv + b[sh + 2L + q] * 256^(q - 1)
        agg <- rowsum(iv - bl[sc[hit]], sc[hit])
        rr <- as.integer(rownames(agg))
        res[rr, j] <- res[rr, j] + agg[, 1]
      }
    }
  }
  done()
}

#' Size (bytes) of a stream, 0 if absent
#' @noRd
.cfb_size <- function(cfb, path) {
  s <- cfb$streams$size[cfb$streams$path == path]
  if(length(s)) s[1] else 0
}

#' Determine the data type of a Shimadzu binary file: "gcms", "lc", "fid", or NA
#' @noRd
.sz_detect_mode <- function(cfb) {
  if(.cfb_size(cfb, "GCMS Raw Data/TIC Data") > 0) return("gcms")
  if(.cfb_size(cfb, "PDA 3D Raw Data/3D Raw Data") > 1200) return("lc")
  has_2d <- any(grepl("^LSS Raw Data/Chromatogram Ch\\d+$", cfb$streams$path) & cfb$streams$size > 24)
  if(!has_2d) return(NA_character_)
  #<equipment> in the DataFileProperty block: 1 = LC, 2 = GC
  eq <- .xml_vals(.sz_xml_text(cfb$read("File Property")), "equipment")
  if(length(eq) && eq[1] == "1") return("lc")
  if(length(eq) && eq[1] == "2") return("fid")
  switch(tolower(tools::file_ext(cfb$file)), lcd = "lc", "fid")
}

#--- Exported reader --------------------------------------------------------------

#' @title Read Shimadzu binary chromatography files (.lcd, .gcd, .qgd)
#'
#' @description Reads native Shimadzu LabSolutions (\code{.lcd} HPLC, \code{.gcd} GC) and GCMSsolution
#' (\code{.qgd} GC-MS) data files directly, without exporting to ASCII first and without Python or any
#' other external software. The output has the same structure as \code{\link{read_shim}}, so the result can be
#' passed on to the rest of the \pkg{lcqc} workflow unchanged. \code{\link{read_shim}} calls this function
#' automatically when it is given a binary file.
#'
#' @details
#' \itemize{
#'   \item \strong{.gcd} (GC-FID, TCD, ECD, ...): all detector channels are read, together with the peak tables
#'   integrated in LabSolutions, which are named after the channel of their data source ("Peak Table(Ch1)", as
#'   in the ASCII export). Retention times start at the time LabSolutions stores for the first data point.
#'   \item \strong{.lcd} (HPLC): 2D detector channels (UV-Vis, RID, FLD, ...) are read directly and converted to
#'   the detector's base unit (e.g. uV, recorded in the metadata as \code{Intensity Units}) with the conversion
#'   factor stored in the file, so they match LabSolutions peak tables and ASCII exports. For photodiode-array
#'   (PDA) data the full 3D spectrum matrix is decoded and zeroed against the first spectrum, as LabSolutions
#'   displays and exports it. With \code{wavelengths = "method"} the PDA chromatograms are those of the channels
#'   LabSolutions lists for the run (in its ASCII export and reports), in channel order, plus a "Max Plot" (the
#'   maximum absorbance at each time point). They are named by wavelength as \code{\link{read_shim}} names them
#'   for the export of the same run (e.g. "343"; two channels of the same wavelength become "250 (PDA-Ch1)" and
#'   "250 (PDA-Ch2)"). LabSolutions numbers the rows of its PDA channel table from 0: channel 0 (the chromatogram at
#'   the wavelength last picked in the PDA view, 190 nm by default) is never listed; the channels listed are those
#'   of the data processing (usually Ch1, Ch2, ... up to their number, but e.g. only Ch2 in some runs), which the file records through the
#'   processing results stored per channel (checked against the LabSolutions 5.117 exports of six runs).
#'   LCsolution files, which keep the channel table under "LC Data Processing", give a chromatogram for every
#'   wavelength set up in that table instead, in table order and with its first row included (e.g. "200", "220",
#'   "245", ...); the first row is channel 0, so two rows of the same wavelength with different settings are
#'   named e.g. "250 (PDA-Ch0)" and "250 (PDA-Ch1)". Rows without a wavelength (0 nm) are skipped without a
#'   warning, and rows with the same settings (such as unused rows left at 254 nm) give one chromatogram. Which
#'   channels LCsolution itself lists has not been checked, as no LCsolution export was available. Other
#'   wavelengths can be
#'   extracted with \code{wavelengths} or, later, with \code{\link{extract_pda_chroms}}.
#'
#'   Each PDA chromatogram is the mean absorbance over wavelength +/- bandwidth, computed as LabSolutions computes it
#'   for the data: for current PDA methods (LC-2050/2060 and SPD-M40 data; PDA method revision 19 or later) the mean
#'   of the linearly interpolated spectrum, for older method layouts (e.g. SPD-M10Avp and SPD-M30A data) the plain
#'   mean of the diodes in the band. Both rules reproduce the multi-chromatograms of LabSolutions ASCII exports
#'   (LC-2050 data and Shimadzu's PDA sample files) to within 1 uAU: the exports hold whole numbers, and at about
#'   0.6\% of the points (values within 0.005 uAU of a rounding boundary) the exported value differs by 1 uAU from
#'   the rounded value computed here. LCsolution files store no PDA method; the
#'   interpolated rule is used for them, which has not been checked against LCsolution. A band reaching past the recorded range is averaged over the recorded part. PDA intensities are in
#'   micro-absorbance units (uAU). If no channel table is found at all, 254 nm is extracted with a warning.
#'   \item \strong{.qgd} (GC-MS): the Total Ion Current (TIC) chromatogram is read, and extracted-ion
#'   chromatograms (EIC) are built for any requested \code{mz} values (the sum of the centroids within
#'   +/- \code{mz_tol} of each value; 0 in scans with no centroid in that window). As in GCMSsolution, the
#'   detector base level stored with each scan is subtracted from every centroid (values slightly below 0 are
#'   kept), so the TIC matches the GCMSsolution TIC and its ASCII export (exactly in four of the five files
#'   checked; in the fifth, written by the same GCMSsolution version, small differences of up to about 1.3% of the
#'   baseline level remain, for a reason not known). A requested m/z that matches no
#'   recorded ion gives a warning and an all-zero trace (relative intensity 0). Mass chromatograms exported from
#'   GCMSsolution may additionally be smoothed by its display settings. Peak tables and library search results
#'   are not decoded; export to ASCII from GCMSsolution if those are needed.
#' }
#' The metadata (sample and file information) match the fields of the vendor's ASCII exports. "Version" is the
#' version of the software that wrote the data (e.g. LabSolutions 5.117, GCMSsolution 4.53). "Generated",
#' "Modified" and "Acquired" are shown in the instrument PC's local time with the UTC offset used, e.g.
#' "03.02.2001 04:05:06 (UTC+01:00)": LabSolutions files record their offsets; .qgd and LCsolution files record
#' none, so the time zone of the computer reading the file is used (as GCMSsolution and LCsolution display
#' them). Text is decoded from the Windows code page recorded in the file (e.g. Cyrillic, Turkish or Japanese
#' sample names). The metadata of LCsolution .lcd files (fixed-layout File Property) are read as well.
#' Peak names are not stored with the binary peak tables, so the \code{Name} column is \code{NA}. The PDA peak tables
#' returned are those of the channels LabSolutions lists, named as \code{\link{read_shim}} names them for the ASCII
#' export, "Peak Table(PDA-Ch<n>): <wavelength> nm", and listed in channel order after those of 2D detectors (so the
#' first PDA table belongs to the first PDA chromatogram when that channel was integrated). Tables that LabSolutions
#' integrated on a derivative chromatogram (i-PDeA) or on a spectrally processed one (i-PDeA II deconvolution, i-DReC
#' range extension) are labelled accordingly (e.g. ", 1st derivative x11.1", " (i-PDeA II deconvolution)" or
#' " (processed: i-DReC/i-PDeA II)") and give a warning, because the extracted chromatograms are plain absorbance.
#' Peak tables of 2D detectors are named after their chromatogram, e.g. "Peak Table(Detector A Channel 1)" (an ASCII
#' export names these by wavelength instead, e.g. "Peak Table(Detector A): 254 nm"; the binary file stores the
#' detector's name, while not every detector has a wavelength). When a file holds several 2D detector channels,
#' each is converted with its own data item, matched by channel number (or, failing that, by the other identifiers
#' of the data items; an assignment that cannot be made unambiguously gives a warning). When \code{trange} is
#' given, \code{Area_Percent} is recalculated over the peaks kept, as \code{\link{read_shim}} does for ASCII exports.
#'
#' Chromatograms can be extracted again at other wavelengths from the returned \code{pda} matrix with
#' \code{\link{extract_pda_chroms}}, without decoding the file again.
#'
#' A file that is truncated or damaged (for example an interrupted copy) stops with an error saying so
#' (condition class \code{lcqc_damaged_file}); data are never filled in for the missing part. This holds for the
#' small optional streams too: a stream that is absent is replaced by the next source of the same information, but
#' a stream that is present and damaged stops the reading.
#'
#' The binary layouts were reverse-engineered by Ethan Bass in the \pkg{chromConverter} package.
#' This implementation reads the OLE2 container in pure R.
#'
#' @param file The \code{character} path to a \code{.lcd}, \code{.gcd}, or \code{.qgd} file.
#' @param mode Either \code{"auto"} (default; determined from the file contents), \code{"lc"}, \code{"fid"},
#' or \code{"gcms"}. A mode that contradicts the file contents is overridden with a warning (e.g. \code{"lc"} for
#' a GC file is read as \code{"fid"}).
#' @param ptable A \code{logical} specifying whether peak tables stored in the file are retrieved. Defaults to \code{TRUE}.
#' @param pnames A \code{logical} specifying whether peak names are returned (always \code{NA} for binary files).
#' @param metadata A \code{logical} specifying whether metadata is retrieved (defaults to \code{TRUE}).
#' @param wavelengths For PDA data, either \code{"method"} (default; the channels LabSolutions lists for the run,
#' or every wavelength set up in an LCsolution file; see Details) or a \code{numeric} vector of wavelengths (nm) at
#' which to extract chromatograms.
#' @param bw Bandwidth (nm) for PDA chromatogram extraction, in the LabSolutions sense: the chromatogram is the
#' mean absorbance over wavelength +/- \code{bw} nm (0 gives the single interpolated wavelength). \code{NA}
#' (default) uses the bandwidth stored in the method (4 nm for user-specified \code{wavelengths}).
#' @param maxplot A \code{logical}. Should a PDA "Max Plot" chromatogram also be returned? Defaults to \code{TRUE}.
#' @param mz For GC-MS data, an optional \code{numeric} vector of m/z values for which extracted-ion
#' chromatograms are built (in addition to the TIC). Values that are not numbers stop with an error.
#' @param mz_tol The m/z tolerance (+/- Da) for extracted-ion chromatograms: a single non-negative number.
#' Defaults to \code{0.5}.
#' @param pda A \code{logical}. If \code{TRUE}, the decoded PDA matrix (rows: retention times in minutes, as row
#' names rounded to 5 decimals; columns: wavelengths in nm), zeroed against the first spectrum, is returned as list
#' element \code{pda}. The matrix carries the exact retention times as attribute \code{"rt"} and the band rule of
#' the file (\code{"interp"} or \code{"diode"}, see Details) as attribute \code{"band_rule"}, which
#' \code{\link{extract_pda_chroms}} uses. It is not cut to \code{trange}. Defaults to \code{FALSE}.
#' @param fix_names A \code{logical} specifying whether column names should be made syntactically correct
#' (\code{TRUE} by default), as in \code{\link{read_shim}}.
#' @param unify_cols,trange As in \code{\link{read_shim}}.
#'
#' @return A named \code{list} with elements \code{metadata}, \code{chromatogram} (a named list of one or more
#' chromatograms), \code{ptable} (a named list of peak tables), \code{simtable}, \code{pnames}, and \code{pcas},
#' as returned by \code{\link{read_shim}}, plus \code{pda} when requested.
#'
#' @references
#' Bass, E. (2025), \emph{chromConverter: Chromatographic File Converter}, Zenodo, \doi{10.5281/zenodo.16595546}.
#'
#' @seealso \code{\link{read_shim}}, \code{\link{read_chrom}}, \code{\link{extract_pda_chroms}}
#'
#' @examples
#' #Small synthetic example files shipped with lcqc (simulated peaks, made-up sample information)
#' lcd <- system.file("extdata", "synthetic_pda.lcd", package = "lcqc")
#' gcd <- system.file("extdata", "synthetic_fid.gcd", package = "lcqc")
#' qgd <- system.file("extdata", "synthetic_ms.qgd", package = "lcqc")
#'
#' #HPLC-PDA file: the PDA channels listed by LabSolutions plus a Max Plot, with their peak tables
#' lc <- read_shim_bin(lcd)
#' names(lc$chromatogram)  #"254" "280" "Max Plot"
#' names(lc$ptable)        #"Peak Table(PDA-Ch1): 254 nm" "Peak Table(PDA-Ch2): 280 nm"
#'
#' #Other wavelengths, keeping the full PDA matrix...
#' lc <- read_shim_bin(lcd, wavelengths = c(230, 300), pda = TRUE)
#' #...and later more wavelengths from that matrix, without decoding the file again
#' more <- extract_pda_chroms(lc$pda, wavelengths = c(220, 330))
#' names(more)             #"220" "330" "Max Plot"
#'
#' #GC-FID file: one detector channel and its peak table
#' gc <- read_shim_bin(gcd)
#' head(gc$chromatogram$Chromatogram)
#' gc$ptable[["Peak Table(Ch1)"]]
#'
#' #GC-MS: TIC plus extracted-ion chromatograms
#' ms <- read_shim_bin(qgd, mz = c(93, 136))
#' names(ms$chromatogram)  #"TIC" "93.00" "136.00"
#'
#' @export
read_shim_bin <- function(file, mode = "auto", ptable = TRUE, pnames = TRUE, metadata = TRUE,
                          wavelengths = "method", bw = NA, maxplot = TRUE, mz = NULL, mz_tol = 0.5, pda = FALSE,
                          fix_names = TRUE, unify_cols = NA, trange = NA) {
  if(length(file) != 1 || !file.exists(file)) stop("The specified file path does not exist... Check the 'file' argument!")
  if(!.is_cfb(file)) {
    #A file named like a Shimadzu data file that does not start like one is empty or overwritten (e.g. zero-filled)
    if(tolower(tools::file_ext(file)) %in% c("lcd", "gcd", "qgd")) {
      .cfb_damaged(file, if(isTRUE(file.size(file) == 0)) "the file is empty" else "the file does not start like a Shimadzu data file")
    }
    stop("'", basename(file), "' is not a Shimadzu binary (.lcd/.gcd/.qgd) file.")
  }
  if(!any(is.na(unify_cols)) && length(unify_cols) != 8) stop("Argument 'unify_cols' must be an ordered character vector of length 8!")
  if(!any(is.na(trange)) && length(trange) > 2) stop("The length of retention time range 'trange' must be no more than 2!")
  if(!all(is.na(trange)) && !is.numeric(trange)) stop("Argument 'trange' must be numeric (retention times in minutes).")

  cfb <- .cfb_open(file)
  #A directory that links to unused (e.g. zero-filled) entries has lost streams: the file is damaged unless the
  #chromatograms can still be read, which are then returned with a warning (a channel or table may be missing)
  dir_bad <- !isTRUE(cfb$dir_ok)
  dir_damaged <- function(...) .cfb_damaged(file, "its directory of data streams is damaged")
  detected <- .sz_detect_mode(cfb)
  if(is.na(detected) && dir_bad) dir_damaged()
  if(is.na(detected)) stop("No supported chromatographic data were found in '", basename(file), "'.")
  if(identical(mode, "auto")) mode <- detected
  if(!mode %in% c("lc", "fid", "gcms")) stop("Argument 'mode' must be one of: 'auto', 'lc', 'fid', or 'gcms'!")
  if(mode != detected) {
    warning("The file contents look like '", detected, "' data; reading as '", detected, "' instead of '", mode, "'.")
    mode <- detected
  }

  cat("\nDecoding Shimadzu binary file (", mode, ")...", sep = "")
  decode <- function() switch(mode,
                              fid = .sz_read_gcd(cfb),
                              lc = .sz_read_lcd(cfb, wavelengths = wavelengths, bw = bw, maxplot = maxplot, pda = pda, ptable = ptable),
                              gcms = .sz_read_qgd(cfb, mz = mz, mz_tol = mz_tol))
  res <- if(!dir_bad) decode() else tryCatch(decode(), lcqc_damaged_file = function(e) stop(e), error = dir_damaged)
  if(dir_bad) {
    if(!length(res$chroms)) dir_damaged()
    warning("The directory of data streams of '", basename(file), "' is damaged: the chromatograms were read, but data ",
            "such as a detector channel or the peak table may be missing. Please copy the original file again.", call. = FALSE)
  }
  chromlst <- res$chroms
  ptabs <- res$ptables
  rtcol <- if(mode == "gcms") "Ret.Time" else "R.Time"

  #Truncate chromatograms and peak tables according to 'trange'; Area_Percent is recalculated over the peaks
  #kept, as read_shim() does for ASCII exports
  #(a missing limit, e.g. trange = c(NA, 5), leaves that side open)
  if(!all(is.na(trange))) {
    lim <- function(v) .tr_lim(trange)
    chromlst <- lapply(chromlst, function(x) { tr <- lim(x[, 1]); x[!is.na(x[, 1]) & x[, 1] >= tr[1] & x[, 1] <= tr[2], , drop = FALSE] })
    ptabs <- lapply(ptabs, function(x) {
      tr <- lim(x$RTime)
      x <- x[!is.na(x$RTime) & x$RTime >= tr[1] & x$RTime <= tr[2], , drop = FALSE]
      if(!is.null(x$Area_Percent)) x$Area_Percent <- x$Area / sum(x$Area, na.rm = TRUE) * 100
      x
    })
  }
  chromlst <- lapply(chromlst, function(x) { rownames(x) <- NULL; x })
  if(fix_names) chromlst <- lapply(chromlst, .sz_fix_names)

  if(!ptable) {
    peak_tab <- peak_names <- "The peak table was not retrieved."
  } else if(!length(ptabs)) {
    peak_tab <- peak_names <- "No peak table was found."
  } else {
    peak_tab <- ptabs
    peak_names <- if(pnames) ptabs[[length(ptabs)]]$Name else "Peak names were not retrieved."
  }

  if(!any(is.na(unify_cols))) {
    if(is.list(peak_tab)) peak_tab <- lapply(peak_tab, function(x) { colnames(x)[1:8] <- unify_cols; x })
    chromlst <- lapply(chromlst, function(x) { colnames(x)[1] <- unify_cols[2]; x })
  }

  meta <- if(metadata) {
    m <- if(mode == "gcms") .sz_meta_qgd(cfb) else .sz_meta_xml(cfb)
    m[["Type"]] <- switch(mode, lc = "HPLC", fid = "GC", gcms = "GC-MS")
    first <- res$info[[1]]
    if(length(first)) m <- c(m, first)
    #Chromatograms on another time axis or in other units than the first (e.g. the PDA chromatograms of a file that
    #also holds a 2D detector, or a second GC channel at another rate) are described as well, each group once, with
    #its name (or "PDA") after the entry names, e.g. "Interval(msec) (PDA)"
    ax <- c("Interval(msec)", "# of Points", "Intensity Units")
    is_pda <- function(x) identical(x[["Intensity Units"]], "uAU") && !is.null(x[["Wavelength(nm)"]])
    axk <- function(x) if(is_pda(x)) "PDA" else paste(unlist(x[c(ax, "Start Time(min)", "End Time(min)")]), collapse = "|")
    if(length(res$info) > 1 && all(ax %in% names(first))) {
      seen <- axk(first)
      for(i in 2:length(res$info)) {
        x <- res$info[[i]]
        if(!all(ax %in% names(x)) || axk(x) %in% seen) next
        seen <- c(seen, axk(x))
        pda_grp <- is_pda(x)
        x <- x[intersect(names(x), c(ax, "Start Time(min)", "End Time(min)", if(!pda_grp) c("Wavelength(nm)", "Bandwidth(nm)")))]
        m <- c(m, stats::setNames(x, paste0(names(x), " (", if(pda_grp) "PDA" else names(res$info)[i], ")")))
      }
    }
    #Numbers are written out in full ("0.0007", not "7e-04")
    lapply(m, function(v) if(is.double(v)) format(v, digits = 15, scientific = FALSE, trim = TRUE) else as.character(v))
  } else "Metadata was not retrieved."

  out <- list(metadata = meta, chromatogram = chromlst, ptable = peak_tab,
              simtable = "MS Similarity Table was not retrieved.", pnames = peak_names,
              pcas = "Peak CAS numbers were not retrieved.")
  if(pda) out$pda <- res$pda
  cat("\nDone.\n")
  out
}

#' @title Extract chromatograms from a decoded PDA matrix
#'
#' @description Builds PDA chromatograms at any wavelengths (and the Max Plot) from the matrix returned by
#' \code{read_shim_bin(..., pda = TRUE)}, without decoding the file again. For that matrix the result is identical
#' to the chromatograms \code{\link{read_shim_bin}} gives for the same \code{wavelengths}, \code{bw},
#' \code{maxplot} and \code{fix_names}: the same names, columns, values and retention times.
#'
#' @details Each chromatogram is the mean absorbance over wavelength +/- \code{bw} nm, computed with the rule
#' LabSolutions uses for the data (see \code{\link{read_shim_bin}}): the mean of the linearly interpolated spectrum
#' (attribute \code{"band_rule"} of the matrix \code{"interp"}, or no attribute) or the plain mean of the diodes in
#' the band (\code{"diode"}, older PDA method layouts). A band reaching past the recorded range is averaged over the
#' recorded part, and \code{bw = 0} gives the single interpolated wavelength. Repeated wavelengths (columns of the
#' same name) are each given their share of the band. Wavelengths outside the recorded range are skipped with a
#' warning. The matrix is used as it is (\code{read_shim_bin} returns it already zeroed against the first spectrum).
#'
#' Retention times are the exact times \code{read_shim_bin} attaches as attribute \code{"rt"}, as long as they agree
#' with the row names. A matrix without them (e.g. built by hand; subsetting a matrix also drops both attributes)
#' takes its times from the row names, restoring the exact acquisition times when the names describe a regular axis
#' in whole milliseconds, and is extracted with the interpolated rule.
#'
#' @param pda The \code{numeric} PDA matrix returned by \code{read_shim_bin(..., pda = TRUE)}: rows are retention
#' times (minutes, as row names) and columns are wavelengths (nm, as column names).
#' @param wavelengths A \code{numeric} vector of wavelengths (nm) at which to extract chromatograms (may be empty
#' if only the Max Plot is wanted).
#' @param bw Bandwidth (nm), recycled along \code{wavelengths}; \code{NA} means 4 nm. Defaults to \code{4}.
#' @param maxplot A \code{logical}. Should the "Max Plot" (maximum absorbance at each time point) be appended?
#' Defaults to \code{TRUE}.
#' @param fix_names A \code{logical} specifying whether column names are made syntactically correct
#' (e.g. "Intensity_254"), as in \code{\link{read_shim_bin}}. Defaults to \code{TRUE}.
#'
#' @return A named \code{list} of chromatograms (\code{data.frame}s with a retention time column and an intensity
#' column, in uAU), named by wavelength (e.g. "254") and "Max Plot".
#'
#' @seealso \code{\link{read_shim_bin}}
#'
#' @examples
#' #PDA matrix of the small synthetic example file shipped with lcqc
#' lc <- read_shim_bin(system.file("extdata", "synthetic_pda.lcd", package = "lcqc"), pda = TRUE)
#' dim(lc$pda)  #240 spectra x 91 wavelengths
#' chr <- extract_pda_chroms(lc$pda, wavelengths = c(254, 280), bw = 4)
#' names(chr)   #"254" "280" "Max Plot"
#' #the same as read_shim_bin() gives for these wavelengths
#' identical(chr, read_shim_bin(system.file("extdata", "synthetic_pda.lcd", package = "lcqc"),
#'                              wavelengths = c(254, 280), bw = 4, metadata = FALSE)$chromatogram)
#'
#' #A matrix built by hand: one peak at 0.5 min with an absorbance maximum at 260 nm
#' rt <- seq(0, 1, by = 0.01); wl <- 200:320
#' pda <- outer(rt, wl, function(t, w) 1e5 * exp(-((t - 0.5) / 0.05)^2) * exp(-((w - 260) / 25)^2))
#' dimnames(pda) <- list(rt, wl)
#' names(extract_pda_chroms(pda, wavelengths = c(254, 280)))
#'
#' @export
extract_pda_chroms <- function(pda, wavelengths, bw = 4, maxplot = TRUE, fix_names = TRUE) {
  bad <- "'pda' must be the PDA matrix returned by read_shim_bin(..., pda = TRUE), with retention times (min) as row names and wavelengths (nm) as column names."
  if(!is.matrix(pda) || !is.numeric(pda) || ncol(pda) < 1) stop(bad)
  lam <- suppressWarnings(as.numeric(colnames(pda)))
  rt <- .sz_pda_times(rownames(pda), attr(pda, "rt", exact = TRUE))
  if(!length(lam) || anyNA(lam) || (nrow(pda) && is.null(rt))) stop(bad)
  if(is.null(rt)) rt <- numeric(0)
  if(missing(wavelengths)) stop("Argument 'wavelengths' is missing: give the wavelengths (nm) to extract.")
  wls <- if(is.null(wavelengths)) numeric(0) else suppressWarnings(as.numeric(wavelengths))
  if(anyNA(wls)) stop("Argument 'wavelengths' must be numeric (nm).")
  bws <- if(length(wls)) rep_len(suppressWarnings(as.numeric(bw)), length(wls)) else numeric(0)
  bws[is.na(bws)] <- 4
  interval <- if(length(rt) > 1) round((rt[length(rt)] - rt[1]) / (length(rt) - 1) * 60000) else NA_real_
  #Band rule of the file the matrix was decoded from (attribute set by read_shim_bin(); default: interpolated)
  interp <- !identical(attr(pda, "band_rule", exact = TRUE), "diode")
  chroms <- .sz_pda_extract(pda, rt, lam, wls, bws, maxplot = maxplot, interval = interval, interp = interp)$chroms
  chroms <- lapply(chroms, function(x) { rownames(x) <- NULL; x })
  if(fix_names) chroms <- lapply(chroms, .sz_fix_names)
  chroms
}
