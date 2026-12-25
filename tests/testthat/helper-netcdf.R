#Test helper: synthetic ANDI/AIA chromatography (E1947) and ANDI-MS (E2077) files, written with the package's
#netCDF classic (CDF-1 / CDF-2) writer .nc_write_classic() (R/netcdf_write.R, moved there from this helper in
#Phase 6). Fixed-size variables only; record (UNLIMITED) layouts are written with ncdf4 in the tests when that package
#is installed.

#'vars': named list of list(dims = <dimension names>, type = "char"/"short"/"int"/"float"/"double",
#'data = values (char: a character vector, or a list of raw vectors already in the wanted encoding),
#'width = string length for char data, atts = named list of attributes). Numeric attributes are written as
#'doubles, except '_FillValue'/'missing_value', which take the variable's type.
write_nc_classic <- function(path, dims, vars, gatts = list(), version = 1L) {
  lcqc:::.nc_write_classic(path, dims = dims, vars = vars, gatts = gatts, version = version)
}

#ANDI chromatography file: 501 points every 0.5 s after a 6 s delay, two peaks with a peak table
#('peak_names' may be a list of raw vectors in a legacy code page)
make_andi <- function(path, version = 1L, peak_names = c("Uracil", "Toluene"), gatts = NULL, retention = NULL) {
  n <- 501; dt <- 0.5; t0 <- 6  #seconds
  tt <- t0 + (seq_len(n) - 1) * dt
  y <- round(1000 * exp(-((tt - 60) / 2)^2) + 400 * exp(-((tt - 150) / 3)^2), 3)
  vars <- list(
    ordinate_values = list(dims = "point_number", type = "float", data = y),
    actual_sampling_interval = list(dims = character(0), type = "float", data = dt),
    actual_delay_time = list(dims = character(0), type = "float", data = t0),
    peak_retention_time = list(dims = "peak_number", type = "float", data = c(60, 150)),
    peak_start_time = list(dims = "peak_number", type = "float", data = c(54, 141)),
    peak_end_time = list(dims = "peak_number", type = "float", data = c(66, 159)),
    peak_area = list(dims = "peak_number", type = "double", data = c(3544.9, 2126.9)),
    peak_height = list(dims = "peak_number", type = "double", data = c(1000, 400)),
    peak_name = list(dims = c("peak_number", "_31_byte_string"), type = "char", width = 31, data = peak_names))
  if(!is.null(retention)) vars$raw_data_retention <- list(dims = "point_number", type = "float", data = retention)
  if(is.null(gatts)) gatts <- list(sample_name = "Test mix", retention_unit = "Seconds", detector_name = "UV 254")
  write_nc_classic(path, dims = list(point_number = n, peak_number = 2, `_31_byte_string` = 31), vars = vars,
                   gatts = gatts, version = version)
  list(t = tt / 60, y = y)
}

#ANDI-MS (E2077) file: 'nscan' centroided scans, retention times in seconds
make_andi_ms <- function(path, nscan = 50L, total = TRUE) {
  pool <- c(41, 43, 55, 55.3, 67, 77, 91, 105, 120)
  mzs <- lapply(seq_len(nscan), function(i) sort(unique(pool[(seq_len(5 + i %% 4) * 2 + i) %% 9 + 1])))
  ints <- lapply(seq_len(nscan), function(i) round(100 + 1000 * exp(-((i - 25) / 4)^2) * seq_along(mzs[[i]])))
  pc <- lengths(mzs); si <- c(0L, cumsum(pc)[-nscan])
  st <- 120 + (seq_len(nscan) - 1) * 0.5  #s
  ti <- vapply(ints, sum, numeric(1))
  vars <- list(
    scan_acquisition_time = list(dims = "scan_number", type = "double", data = st, atts = list(units = "Seconds")),
    total_intensity = list(dims = "scan_number", type = "double", data = if(total) ti else rep(9.969209968386869e36, nscan),
                           atts = list(`_FillValue` = 9.969209968386869e36)),
    scan_index = list(dims = "scan_number", type = "int", data = si),
    point_count = list(dims = "scan_number", type = "int", data = pc),
    mass_values = list(dims = "point_number", type = "float", data = unlist(mzs)),
    intensity_values = list(dims = "point_number", type = "float", data = unlist(ints)))
  write_nc_classic(path, dims = list(scan_number = nscan, point_number = sum(pc)), vars = vars,
                   gatts = list(experiment_type = "Centroided Mass Spectrum", test_separation_type = "Gas Chromatography",
                                sample_name = "AIA test"))
  list(rt = st / 60, tic = ti,
       eic = function(mz, tol = 0.5) vapply(seq_len(nscan), function(i) sum(ints[[i]][abs(mzs[[i]] - mz) <= tol]), numeric(1)))
}
