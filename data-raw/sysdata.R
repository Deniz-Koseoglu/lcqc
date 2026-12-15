#Regenerates the saved example results lcqc:::wf_* in R/sysdata.rda from the bundled example chromatogram simlc1,
#with the current code of lcqc and the installed ggplot2. The help-page examples and the tests use these objects.
#The viscosity tables in R/sysdata.rda (visc_*) are kept as they are.
#Run from the package root:  Rscript data-raw/sysdata.R
#Run it again when the result structures change, when the results of the functions below change (e.g. the
#deconvolution of chrom_icf(), whose areas of the fused peaks 2 and 3 are saved in wf_icf), or when a new ggplot2 can
#no longer use the saved plots (the example of lcqc_render() then stops with "The chromatogram plot ('cplot') was made
#with another version of ggplot2").
#The package is installed into a temporary folder and used from there, not with pkgload::load_all(): load_all() keeps
#the source references of the functions, and the plots would then carry the folder of the package (a path of the
#PC it was made on) inside the saved objects.
lib <- tempfile("lcqc-lib-")
dir.create(lib)
utils::install.packages(".", lib = lib, repos = NULL, type = "source", quiet = TRUE,
                        INSTALL_opts = c("--no-docs", "--no-html", "--no-help", "--no-test-load", "--no-staged-install"))
library(lcqc, lib.loc = lib)
stopifnot(normalizePath(find.package("lcqc")) == normalizePath(file.path(lib, "lcqc")))

#(the functions report their progress on the console)
quietly <- function(expr) { sink(nullfile()); on.exit(sink()); suppressWarnings(suppressMessages(expr)) }

#Peak detection, with FastChrom baseline correction (critical width 1)
wf_detpeaks <- quietly(chrom_detect(chrom = lcqc::simlc1, vars = c("Time", "Signal"), fchrom = 1))
dt <- det_res <- det_peaks <- wf_detpeaks

#Integration (Perpendicular Drop), deconvolution of the fused peaks, peak symmetry
wf_ints <- quietly(chrom_skim(input = det_peaks, method = "pdrop"))
wf_icf <- quietly(chrom_icf(input = det_res, method = c("egh", "etg"), modres = FALSE))
wf_asyms <- quietly(chrom_asym(input = dt, which_peaks = 3:7, show_widths = FALSE))

#Performance metrics
pas <- wf_ints$integ_res$pa
wf_tplate <- quietly(chrom_tplate(input = dt, method = "AH", pa = pas, len = 150, dp = 5, deltap = 85, visc = 0.5264825,
                                  t0 = 0.25, t0_mode = "manual", imped_met = "all"))
wf_kfs <- quietly(chrom_retf(input = dt, t0_mode = "peak", t0 = 1))
wf_sfs <- quietly(chrom_sepf(input = dt, peaks1 = c(2:6), peaks2 = c(3:7), ks = c(1, "peak")))
wf_rs <- quietly(chrom_res(input = dt, ks = c(1, "peak")))
wf_perfmets <- quietly(chrom_addmets(t0 = 1, len = 250, flow = 1.6, id = 3.2, deltap = 70, visc = 0.33, dp = 5))
wf_viscs <- quietly(chrom_visc(ids = c("meoh", "h2o"), fracs = c(0.2, 0.8), frac_type = "vol", temp = 25))

#The viscosity tables already in R/sysdata.rda
old <- new.env()
load(file.path("R", "sysdata.rda"), envir = old)
visc <- grep("^visc_", ls(old), value = TRUE)
for(nm in visc) assign(nm, get(nm, envir = old))

save(list = c(visc, "wf_asyms", "wf_detpeaks", "wf_icf", "wf_ints", "wf_kfs", "wf_perfmets", "wf_rs", "wf_sfs",
              "wf_tplate", "wf_viscs"),
     file = file.path("R", "sysdata.rda"), compress = "xz", version = 2)
unlink(lib, recursive = TRUE)
