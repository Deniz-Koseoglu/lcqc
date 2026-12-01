#Regenerates the bundled example chromatograms exgc1, exgc2 and exlc11 (data/*.rda), and the app's CSV copy of
#exlc11 (inst/extdata/exlc11.csv), from the Shimadzu ASCII exports in inst/extdata, with read_shim().
#Run from the package root:  Rscript data-raw/bundled_chromatograms.R
#  exgc1  - TIC of inst/extdata/exgcms_shim3.txt (GC-MS): retention time and absolute intensity
#  exgc2  - TIC of inst/extdata/exgcms_shim1.txt (GC-MS): retention time and absolute intensity
#  exlc11 - 254 nm PDA chromatogram of inst/extdata/exlc_shim1.txt (HPLC)
#Each is a plain data.frame with the numeric columns Time and Signal, saved like usethis::use_data()
#(bzip2 compression, serialization format version 2).
pkgload::load_all(".", quiet = TRUE)

two_cols <- function(file, mode, chrom) {
  x <- read_shim(file.path("inst", "extdata", file), mode = mode, ptable = FALSE, simtable = FALSE, metadata = FALSE)
  x <- x$chromatogram[[chrom]][1:2]
  colnames(x) <- c("Time", "Signal")
  x
}

exgc1 <- two_cols("exgcms_shim3.txt", "gcms", "TIC")
exgc2 <- two_cols("exgcms_shim1.txt", "gcms", "TIC")
exlc11 <- two_cols("exlc_shim1.txt", "lc", "254")

for(nm in c("exgc1", "exgc2", "exlc11")) {
  save(list = nm, file = file.path("data", paste0(nm, ".rda")), compress = "bzip2", version = 2)
}

#The app's example CSV of exlc11 (inst/extdata/exlc11.csv), with CRLF line ends like the other example CSV files
#(written through a binary connection: a text-mode file would get CR CR LF on Windows)
con <- file(file.path("inst", "extdata", "exlc11.csv"), "wb")
write.csv(exlc11, con, row.names = FALSE, quote = FALSE, eol = "\r\n")
close(con)
