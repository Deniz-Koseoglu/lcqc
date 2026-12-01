#Test helper: a small writer for OLE2 / Compound File Binary (CFB) containers and for the Shimadzu "RC"
#delta encoding. Synthetic Shimadzu-like files are built from these at test time (see helper-shimadzu.R), so
#the binary readers are tested without any instrument data. Nothing here is copied from vendor or user files.

cfbw_le32 <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "little")
cfbw_le16 <- function(x) writeBin(as.integer(x), raw(), size = 2, endian = "little")
cfbw_f64 <- function(x) writeBin(as.numeric(x), raw(), size = 8, endian = "little")
#Unsigned 32-bit value (0 .. 2^32 - 1) as 4 little-endian bytes
cfbw_u32 <- function(x) {
  x <- as.numeric(x)
  as.raw(vapply(0:3, function(k) (x %/% 256^k) %% 256, numeric(1)))
}

#' Write a CFB (OLE2) file
#' @param path Output file.
#' @param streams Named list: stream path ("Storage/Sub/Stream") -> raw vector (raw(0) for an empty stream).
#'   Storages are created as needed.
#' @param version 3 (512-byte sectors) or 4 (4096-byte sectors).
#' @param min_fat Minimum number of FAT sectors. More than 109 FAT sectors need a DIFAT sector chain, so
#'   e.g. min_fat = 115 exercises the DIFAT path of a reader without writing megabytes of data.
#' @param frag Paths of streams (stored in regular sectors) whose sectors are allocated out of order, in
#'   interleaved runs, so that reading them needs several separate runs of sectors.
#' @param tree "balanced" (a balanced binary tree of siblings, as written by real software) or "chain"
#'   (each sibling is the right child of the previous one: a degenerate, list-like tree).
#' @param fat_first Place the FAT (and DIFAT) sectors before the data instead of at the end, so that a
#'   truncated copy loses stream data rather than the allocation table.
#' @return Invisibly, a list describing the layout: sector size, FAT entries per sector, the sector numbers
#'   of the FAT, numbers of FAT and DIFAT sectors, the file size and the first sector of every stream.
cfb_write <- function(path, streams, version = 4L, min_fat = 0L, frag = character(0), tree = c("balanced", "chain"),
                      fat_first = FALSE) {
  tree <- match.arg(tree)
  ss <- if(version == 3L) 512L else 4096L
  mss <- 64L; cutoff <- 4096L; per <- ss %/% 4L
  ENDC <- -2L; FREE <- -1L; FATSEC <- -3L; DIFSEC <- -4L; NOS <- -1L
  paths <- names(streams)
  stopifnot(length(paths) == length(streams), !anyDuplicated(paths), all(nzchar(paths)))
  sizes <- vapply(streams, length, numeric(1))

  #Directory entries: root, storages, streams
  parts <- strsplit(paths, "/", fixed = TRUE)
  stor <- unique(unlist(lapply(parts, function(p) if(length(p) > 1)
    vapply(seq_len(length(p) - 1), function(k) paste(p[1:k], collapse = "/"), "") else character(0))))
  ent_path <- c("", stor, paths)
  ent_type <- c(5L, rep(1L, length(stor)), rep(2L, length(paths)))
  n_ent <- length(ent_path)
  ent_name <- c("Root Entry", sub(".*/", "", ent_path[-1]))
  parent <- c(NA, ifelse(grepl("/", ent_path[-1]), sub("/[^/]*$", "", ent_path[-1]), ""))
  left <- right <- child <- rep(NOS, n_ent)
  build <- function(ids) {
    if(!length(ids)) return(NOS)
    m <- ceiling(length(ids) / 2)
    left[ids[m]] <<- build(ids[seq_len(m - 1)])
    right[ids[m]] <<- build(ids[-seq_len(m)])
    ids[m] - 1L
  }
  for(k in which(ent_type %in% c(1L, 5L))) {
    kids <- which(!is.na(parent) & parent == ent_path[k])
    if(!length(kids)) next
    #CFB sibling order: shorter names first, then by upper-case name
    kids <- kids[order(nchar(ent_name[kids]), toupper(ent_name[kids]), method = "radix")]
    if(tree == "chain") {
      child[k] <- kids[1] - 1L
      if(length(kids) > 1) right[kids[-length(kids)]] <- kids[-1] - 1L
    } else child[k] <- build(kids)
  }
  start <- rep(ENDC, n_ent); esize <- numeric(n_ent)

  #Sector allocation
  nsec <- 0L; chains <- list()
  alloc <- function(n) { s <- nsec + seq_len(n) - 1L; nsec <<- nsec + n; s }
  #Small streams go to the mini stream (64-byte mini sectors)
  small <- which(sizes > 0 & sizes < cutoff)
  mini <- list(); minifat <- integer(0)
  for(i in small) {
    nm <- ceiling(sizes[i] / mss)
    first <- length(minifat)
    minifat <- c(minifat, if(nm > 1) first + seq_len(nm - 1) else integer(0), ENDC)
    mini[[length(mini) + 1]] <- c(streams[[i]], raw(nm * mss - sizes[i]))
    e <- match(paths[i], ent_path); start[e] <- first; esize[e] <- sizes[i]
  }
  mini <- unlist(mini)
  mf_start <- ENDC; n_mf <- 0L
  if(length(mini)) {
    ms <- alloc(ceiling(length(mini) / ss))
    chains[["mini"]] <- list(secs = ms, data = mini)
    start[1] <- ms[1]; esize[1] <- length(mini)
    mf <- cfbw_le32(c(minifat, rep(FREE, (per - length(minifat) %% per) %% per)))
    mfs <- alloc(length(mf) / ss)
    chains[["minifat"]] <- list(secs = mfs, data = mf)
    mf_start <- mfs[1]; n_mf <- length(mfs)
  }
  #Larger streams in regular sectors
  for(i in which(sizes >= cutoff)) {
    n <- as.integer(ceiling(sizes[i] / ss))
    if(paths[i] %in% frag && n >= 4) {
      region <- alloc(n)
      ch <- split(seq_len(n), ceiling(seq_len(n) / max(1L, n %/% 5L)))
      ord <- c(seq(1, length(ch), 2), if(length(ch) > 1) seq(2, length(ch), 2))
      secs <- region[unlist(ch[ord], use.names = FALSE)]
    } else secs <- alloc(n)
    chains[[paths[i]]] <- list(secs = secs, data = streams[[i]])
    e <- match(paths[i], ent_path); start[e] <- secs[1]; esize[e] <- sizes[i]
  }
  #Directory (128-byte entries)
  dirent <- function(k) {
    nmr <- if(k <= n_ent) cfbw_le16(c(utf8ToInt(ent_name[k]), 0L)) else raw(0)
    e <- raw(128)
    if(k > n_ent) { e[69:80] <- cfbw_le32(c(NOS, NOS, NOS)); return(e) }
    e[seq_along(nmr)] <- nmr
    e[65:66] <- cfbw_le16(length(nmr))
    e[67] <- as.raw(ent_type[k]); e[68] <- as.raw(1)
    e[69:80] <- cfbw_le32(c(left[k], right[k], child[k]))
    e[117:120] <- cfbw_le32(if(ent_type[k] == 1L) 0L else start[k])
    e[121:124] <- cfbw_u32(esize[k])
    e
  }
  n_dir <- as.integer(ceiling(n_ent * 128 / ss))
  ds <- alloc(n_dir)
  chains[["dir"]] <- list(secs = ds, data = raw(0))  #entries written below, once all start sectors are final

  #FAT and DIFAT
  F <- max(1L, as.integer(min_fat)); X <- 0L
  repeat {
    F2 <- max(as.integer(ceiling((nsec + F + X) / per)), as.integer(min_fat), 1L)
    X2 <- as.integer(max(0, ceiling((F2 - 109) / (per - 1))))
    if(F2 == F && X2 == X) break
    F <- F2; X <- X2
  }
  if(fat_first) {
    #FAT, DIFAT and directory first, then every data sector
    sh <- F + X + n_dir
    for(nm in names(chains)) chains[[nm]]$secs <- if(nm == "dir") F + X + seq_len(n_dir) - 1L else chains[[nm]]$secs + sh
    reg <- c(1L, match(paths[sizes >= cutoff], ent_path))  #entries whose start is a regular sector
    reg <- reg[start[reg] >= 0]
    start[reg] <- start[reg] + sh
    ds <- chains[["dir"]]$secs
    if(n_mf) mf_start <- mf_start + sh
    fat_secs <- seq_len(F) - 1L
    dif_secs <- F + seq_len(X) - 1L
  } else {
    fat_secs <- nsec + seq_len(F) - 1L
    dif_secs <- nsec + F + seq_len(X) - 1L
  }
  chains[["dir"]]$data <- unlist(lapply(seq_len(n_dir * ss / 128), dirent))
  fat <- rep(FREE, F * per)
  for(cn in chains) { s <- cn$secs; fat[s + 1L] <- c(s[-1], ENDC) }
  fat[fat_secs + 1L] <- FATSEC
  fat[dif_secs + 1L] <- DIFSEC
  chains[["fat"]] <- list(secs = fat_secs, data = cfbw_le32(fat))
  if(X) {
    rest <- fat_secs[-(1:109)]
    for(j in seq_len(X)) {
      v <- rest[(j - 1) * (per - 1) + seq_len(per - 1)]; v[is.na(v)] <- FREE
      chains[[paste0("difat", j)]] <- list(secs = dif_secs[j], data = cfbw_le32(c(v, if(j < X) dif_secs[j + 1] else ENDC)))
    }
  }

  #Header (padded to one sector in version 4)
  h <- c(as.raw(c(0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1)), raw(16),
         cfbw_le16(c(0x3E, version)), as.raw(c(0xFE, 0xFF)), cfbw_le16(c(log2(ss), 6)), raw(6),
         cfbw_le32(c(if(version == 3L) 0L else n_dir, F, ds[1], 0L, cutoff, mf_start, n_mf,
                     if(X) dif_secs[1] else ENDC, X)),
         cfbw_le32(c(fat_secs, rep(FREE, 109))[1:109]))
  stopifnot(length(h) == 512)
  h <- c(h, raw(ss - 512))
  total <- nsec + F + X
  body <- raw(total * ss)
  for(cn in chains) {
    d <- c(cn$data, raw(length(cn$secs) * ss - length(cn$data)))
    body[rep(cn$secs * ss, each = ss) + rep(seq_len(ss), length(cn$secs))] <- d
  }
  writeBin(c(h, body), path)
  invisible(list(ss = ss, per = per, fat_secs = fat_secs, n_fat = F, n_difat = X, size = length(h) + length(body),
                 start = stats::setNames(start[match(paths, ent_path)], paths), dir_start = ds[1]))
}

#Copy of the first 'n' bytes of a file (a truncated, e.g. interrupted, copy)
cfb_truncate <- function(path, n, out = tempfile(fileext = paste0(".", tools::file_ext(path)))) {
  writeBin(readBin(path, "raw", n = n), out)
  out
}

#Copy of a file written by cfb_write() with the FAT entry of sector 'sector' set to 'value'
#(e.g. -2 to end a chain early, the sector itself to make it loop, a huge number to leave the table)
cfb_patch_fat <- function(path, layout, sector, value, out = tempfile(fileext = paste0(".", tools::file_ext(path)))) {
  r <- readBin(path, "raw", n = file.size(path))
  o <- (layout$fat_secs[sector %/% layout$per + 1] + 1) * layout$ss + 4 * (sector %% layout$per)
  r[o + 1:4] <- cfbw_le32(value)
  writeBin(r, out)
  out
}

#--- Shimadzu "RC" delta encoding ----------------------------------------------------
#A stream is a sequence of blocks: "RC", 2 bytes, uint32 at byte 4 (the sampling interval in ms for 2D
#channels and the Max Plot), uint32 value count at byte 8, uint32 block length (header included) at byte
#12, 8 reserved bytes, then segments [uint16 n][n bytes of tokens][uint16 n]. Each token is the difference
#to the previous value of the segment (the first one to 0): 1 byte for -16..15, 2 bytes (4-bit header) for
#-4096..4095, 3 bytes for -2^20..2^20-1 and 4 bytes for -2^28..2^28-1.

rc_payload <- function(v) {
  stopifnot(all(v == round(v)))
  d <- diff(c(0, v))
  stopifnot(all(abs(d) < 2^28))
  nb <- ifelse(d >= -16 & d <= 15, 1L, ifelse(d >= -4096 & d <= 4095, 2L, ifelse(d >= -2^20 & d < 2^20, 3L, 4L)))
  code <- ifelse(nb == 1L, ifelse(d >= 0, d, d + 32),
          ifelse(nb == 2L, ifelse(d >= 0, 0x2000 + d, 0x3000 + d + 4096),
          ifelse(nb == 3L, ifelse(d >= 0, 0x400000 + d, 0x500000 + d + 2^20),
                           ifelse(d >= 0, 0x60000000 + d, 0x70000000 + d + 2^28))))
  st <- c(0L, cumsum(nb)[-length(nb)])
  out <- raw(sum(nb))
  for(k in 1:4) {
    i <- which(nb >= k)
    out[st[i] + k] <- as.raw((code[i] %/% 256^(nb[i] - k)) %% 256)
  }
  out
}

#One RC block holding the values 'v', split into segments of at most 'segmax' values. 'hdr4' is the
#uint32 at byte 4; 'nvals' the value count written in the header (normally length(v)).
rc_block <- function(v, hdr4 = 1L, segmax = 256L, nvals = length(v)) {
  grp <- split(v, ceiling(seq_along(v) / segmax))
  segs <- unlist(lapply(grp, function(g) {
    p <- rc_payload(g)
    stopifnot(length(p) <= 65535)
    c(cfbw_le16(length(p)), p, cfbw_le16(length(p)))
  }), use.names = FALSE)
  c(charToRaw("RC"), raw(2), cfbw_u32(hdr4), cfbw_u32(nvals), cfbw_u32(24 + length(segs)), raw(8), segs)
}

#An RC stream with one block per row of matrix 'm' (e.g. one PDA spectrum per row)
rc_stream <- function(m, hdr4 = 1L, segmax = 256L) {
  unlist(lapply(seq_len(nrow(m)), function(i) rc_block(m[i, ], hdr4 = hdr4, segmax = segmax)), use.names = FALSE)
}

#--- Cross-check with Python 'olefile' (development machines only) ----------------------
#Path to a Python interpreter that has 'olefile', or "" (Python is never needed by lcqc itself; it is only
#used here, when present, as an independent reader of the synthetic containers the tests write). Python is
#run with -E (environment variables ignored) on scripts and files written by the test itself; the Microsoft
#Store placeholder ("WindowsApps", short name "WINDOW~1") is skipped. Python is only looked for when the developer
#opts in with LCQC_TEST_OLEFILE=true: a plain test run never starts an external interpreter.
olefile_opt_in <- function() isTRUE(as.logical(Sys.getenv("LCQC_TEST_OLEFILE", "false")))
olefile_python <- function() {
  if(!olefile_opt_in()) return("")
  for(py in unique(Sys.which(c("python", "python3", "py")))) {
    if(!nzchar(py) || grepl("WindowsApps|WINDOW~1", py, ignore.case = TRUE)) next
    ok <- tryCatch(suppressWarnings(system2(py, c("-E", "-c", shQuote("import olefile")), stdout = FALSE, stderr = FALSE)),
                   error = function(e) 1L)
    if(identical(as.integer(ok), 0L)) return(py)
  }
  ""
}

#Streams of a CFB file as olefile reads them: data.frame of path, size and MD5 of the contents
olefile_streams <- function(py, file) {
  scr <- tempfile(fileext = ".py")
  #(paths are printed as hex of their UTF-8 bytes: the console code page may not hold every character)
  writeLines(c("import sys, hashlib, olefile",
               "ole = olefile.OleFileIO(sys.argv[1])",
               "for e in ole.listdir(streams=True, storages=False):",
               "    d = ole.openstream(e).read()",
               "    print('/'.join(e).encode('utf-8').hex() + '\\t' + str(len(d)) + '\\t' + hashlib.md5(d).hexdigest())"), scr)
  on.exit(unlink(scr))
  out <- system2(py, c("-E", shQuote(scr), shQuote(normalizePath(file))), stdout = TRUE)
  x <- do.call(rbind, strsplit(out, "\t", fixed = TRUE))
  path <- vapply(x[, 1], function(h) {
    s <- rawToChar(as.raw(strtoi(substring(h, seq(1, nchar(h), 2), seq(2, nchar(h), 2)), 16L)))
    Encoding(s) <- "UTF-8"
    s
  }, character(1), USE.NAMES = FALSE)
  data.frame(path = path, size = as.numeric(x[, 2]), md5 = x[, 3], stringsAsFactors = FALSE)
}

#MD5 of a raw vector
raw_md5 <- function(r) {
  tf <- tempfile(); on.exit(unlink(tf))
  writeBin(r, tf)
  unname(tools::md5sum(tf))
}
