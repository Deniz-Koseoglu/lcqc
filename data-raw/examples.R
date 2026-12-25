#Makes the example data of LCQC (inst/examples, see inst/examples/README.md and ?lcqc_examples): synthetic,
#deterministic chromatograms of the NIST SRM 870 test mix and of the Tanaka test as ANDI netCDF files (.cdf), written
#by the same internal code (R/examples.R) that lcqc_db_demo() uses to make the history of the demo database, so the
#example files and the demo database always belong together. No customer data.
#Run from the package root:  Rscript data-raw/examples.R
#  srm870-lot-A       SRM 870 of the 10 columns of lot DEMO-A (DC18-0101 to DC18-0110); DC18-0107 fails on the
#                     tailing of amitriptyline
#  srm870-replicates  5 injections of column DC18-0025 (lot DEMO-3)
#  tanaka             the 4 Tanaka runs of columns DC18-0004, DC18-0012 and DC18-0020 (lots DEMO-1, DEMO-2, DEMO-3)
#The peaks are exponentially modified gaussians (retention from the lot's retention factors and t0 = 1.42 min, plate
#numbers, asymmetry at 10 % height), on a baseline with an offset, a slight drift and gaussian noise, sampled at 5 Hz.
#Change the design in .lcqc_ex_design() (R/examples.R), then run this script and the tests test-examples.R.
pkgload::load_all(".", quiet = TRUE)

root <- file.path("inst", "examples")
for (set in c("srm870-lot-A", "srm870-replicates", "tanaka")) {
  dir <- file.path(root, set)
  unlink(list.files(dir, pattern = "[.]cdf$", full.names = TRUE))
  f <- lcqc:::.lcqc_ex_write_set(set, dir)
  cat(sprintf("%-18s %2d files, %6.1f kB\n", set, length(f), sum(file.size(f)) / 1024))
}
cat(sprintf("inst/examples: %.1f kB\n", sum(file.size(list.files(root, recursive = TRUE, full.names = TRUE))) / 1024))
