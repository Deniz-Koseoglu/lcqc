#Test helper: real instrument files and vendor ASCII exports of the same runs (ground truth). Neither is shipped
#with the package; tests that need them are skipped when they are absent (CI, R CMD check in a temporary
#folder, other checkouts).
#  LCQC_TEST_CHROMS   folder with GC-FID/*.gcd, GC-MS/*.qgd and LC/*.lcd
#                     (default: 'HELPER FILES/Test chromatograms' next to the package source folder)
#  LCQC_TEST_EXPORTS  one or more folders (separated by ';') searched recursively for the LabSolutions /
#                     GCMSsolution ASCII export '<name of the binary file>.txt' of the same run
#                     (default: the 'Reports' folder of the developer's document tree)
#  LCQC_TEST_VENDOR_LC   optional: folder with Shimadzu's LabSolutions LC sample data (2D UV detector files,
#                        e.g. Demo_Data-001.lcd); their exports are found through LCQC_TEST_EXPORTS

.env_dirs <- function(var, default) {
  d <- Sys.getenv(var, unset = default)
  d <- trimws(strsplit(d, ";", fixed = TRUE)[[1]])
  d[nzchar(d) & dir.exists(d)]
}

test_chrom_dir <- function() {
  d <- .env_dirs("LCQC_TEST_CHROMS", file.path("..", "..", "..", "HELPER FILES", "Test chromatograms"))
  if(!length(d)) testthat::skip("Shimadzu test chromatograms not available (set LCQC_TEST_CHROMS).")
  d[1]
}

#Real files of one kind ("GC-FID", "GC-MS", "LC"), skipping the test if there are none
test_chrom_files <- function(kind, ext) {
  fs <- list.files(file.path(test_chrom_dir(), kind), pattern = paste0("\\.", ext, "$"), full.names = TRUE, ignore.case = TRUE)
  if(!length(fs)) testthat::skip(paste0("No ", kind, " .", ext, " test files."))
  fs
}

.gt_cache <- new.env(parent = emptyenv())
test_export_index <- function() {
  if(is.null(.gt_cache$index)) {
    d <- .env_dirs("LCQC_TEST_EXPORTS", file.path("..", "..", "..", "..", "..", "Reports"))
    #(character(0), not NULL, when no export folder exists: find_export() then gives NA and the tests skip)
    .gt_cache$index <- as.character(unlist(lapply(d, list.files, pattern = "\\.txt$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)))
  }
  .gt_cache$index
}
#The ASCII export of the run stored in 'binary', or NA: a '.txt' file with the same base name whose [Header]
#names that very data file ("Data File Name", e.g. a .gcd and a .qgd of the same sample share a base name)
find_export <- function(binary) {
  idx <- test_export_index()
  hit <- idx[tolower(tools::file_path_sans_ext(basename(idx))) == tolower(tools::file_path_sans_ext(basename(binary)))]
  for(h in hit) {
    dfn <- gt_kv(gt_block(gt_lines(h, n = 20), "[Header]"))["Data File Name"]
    if(!is.na(dfn) && tolower(basename(gsub("\\\\", "/", dfn))) == tolower(basename(binary))) return(h)
  }
  NA_character_
}

#--- Minimal, independent parser of LabSolutions / GCMSsolution ASCII exports -----------------
#Lines of an export; comma-separated exports are turned into tab-separated ones
gt_lines <- function(path, n = -1L) {
  L <- sub("\r$", "", readLines(path, n = n, warn = FALSE, encoding = "latin1"))
  if(!any(grepl("\t", utils::head(L, 30), fixed = TRUE))) L <- gsub(",", "\t", L, fixed = TRUE)
  L
}
#Lines of the k-th section titled 'header' (up to the next blank line or section title)
gt_block <- function(L, header, k = 1) {
  i <- which(L == header)[k]
  if(is.na(i)) return(NULL)
  rest <- L[-seq_len(i)]
  e <- which(!nzchar(trimws(rest)) | startsWith(rest, "["))[1]
  if(is.na(e)) rest else rest[seq_len(e - 1)]
}
#Key/value lines of a block, as a named character vector (value = everything after the first tab)
gt_kv <- function(b) {
  kv <- b[grepl("\t", b, fixed = TRUE)]
  stats::setNames(trimws(sub("^[^\t]*\t", "", kv)), sub("\t.*$", "", kv))
}
#The table in a block that starts after the line matching 'hdr' (columns named from that line)
gt_table <- function(b, hdr) {
  j <- grep(hdr, b)[1]
  if(is.na(j) || j == length(b)) return(NULL)
  cn <- strsplit(b[j], "\t", fixed = TRUE)[[1]]
  rows <- strsplit(b[(j + 1):length(b)], "\t", fixed = TRUE)
  rows <- lapply(rows, function(r) c(r, rep("", max(0, length(cn) - length(r))))[seq_along(cn)])
  d <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(d) <- cn
  d
}
gt_num <- function(x) suppressWarnings(as.numeric(trimws(x)))
#A two-column chromatogram block (e.g. "[Chromatogram (Ch1)]", "[PDA Multi Chromatogram(Ch1)]") as
#list(info = key/values, t = times, y = intensities)
gt_chrom <- function(L, header, k = 1, hdr = "^(R\\.Time|Ret\\.Time)") {
  b <- gt_block(L, header, k)
  if(is.null(b)) return(NULL)
  j <- grep(hdr, b)[1]
  d <- utils::read.table(text = b[(j + 1):length(b)], sep = "\t", quote = "", comment.char = "", fill = TRUE)
  list(info = gt_kv(b[seq_len(j - 1)]), t = d[[1]], y = d[[2]], rel = if(ncol(d) >= 3) d[[3]] else NULL)
}
#Compare an exported peak table (times to 3 decimals, areas and heights as integers) with an lcqc peak table
gt_check_ptable <- function(L, header, pt, label = "") {
  pa <- gt_table(gt_block(L, header), "^Peak#")
  if(is.null(pa)) return(invisible())
  testthat::expect_equal(nrow(pa), nrow(pt), info = paste(label, header))
  if(nrow(pa) != nrow(pt)) return(invisible())
  cols <- c(R.Time = "RTime", I.Time = "ITime", F.Time = "FTime")
  for(k in names(cols)) testthat::expect_lte(max(abs(gt_num(pa[[k]]) - pt[[cols[[k]]]])), 5e-4 + 1e-9)
  for(k in c("Area", "Height")) testthat::expect_lte(max(abs(gt_num(pa[[k]]) - pt[[k]])), 0.5 + 1e-9)
}

#Compare the sample/file information of an export with lcqc metadata. Times: the export shows local time as
#dd/mm/yyyy HH:MM:SS; lcqc shows dd.mm.yyyy HH:MM:SS followed by the UTC offset used. Not compared: "Modified"
#(a file can be saved again after it was exported) and "Version" (the export's [Header] gives the version of the
#software that made the export, lcqc the version that wrote the data; they differ for files exported later).
gt_check_meta <- function(L, meta, label = "") {
  kv <- c(gt_kv(gt_block(L, "[Header]")), gt_kv(gt_block(L, "[File Information]")), gt_kv(gt_block(L, "[Sample Information]")))
  keys <- c("Sample Name", "Sample ID", "Vial#", "Injection Volume", "Sample Amount", "Dilution Factor",
            "Operator Name", "Generated by")
  for(k in intersect(keys, names(kv))) {
    if(nzchar(kv[[k]])) testthat::expect_equal(meta[[k]], kv[[k]], info = paste(label, k))
  }
  #...except when the export was made on the day the data were generated (same software)
  od <- if("Output Date" %in% names(kv)) as.Date(kv[["Output Date"]], format = "%d/%m/%Y") else NA
  gd <- if(!is.null(meta[["Generated"]])) as.Date(sub(" .*$", "", meta[["Generated"]]), format = "%d.%m.%Y") else NA
  if("Version" %in% names(kv) && isTRUE(od == gd)) testthat::expect_equal(meta[["Version"]], kv[["Version"]], info = paste(label, "Version"))
  for(k in intersect(c("Generated", "Acquired"), names(kv))) {
    t <- as.POSIXct(kv[[k]], format = "%d/%m/%Y %H:%M:%S", tz = "UTC")
    if(is.na(t)) next
    testthat::expect_equal(sub(" \\(UTC[^)]*\\)$", "", meta[[k]]), format(t, "%d.%m.%Y %H:%M:%S"), info = paste(label, k))
  }
}

#The [PDA 3D] block as a matrix (rows: times, columns: wavelengths)
gt_pda3d <- function(L) {
  b <- gt_block(L, "[PDA 3D]")
  if(is.null(b)) return(NULL)
  j <- grep("^R\\.Time", b)[1]
  lam <- gt_num(strsplit(b[j + 1], "\t", fixed = TRUE)[[1]][-1]) / 100
  lam <- lam[!is.na(lam)]
  d <- utils::read.table(text = b[(j + 2):length(b)], sep = "\t", quote = "", comment.char = "", fill = TRUE)
  m <- as.matrix(d[, 1 + seq_along(lam)])
  dimnames(m) <- NULL
  list(t = d[[1]], lam = lam, m = m)
}
