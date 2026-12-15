test_that("chrom_visc() works", {
  visc1 <- chrom_visc(ids = "meoh", fracs = 1, frac_type = "vol", temp = 25)
  visc2 <- chrom_visc(ids = c("meoh", "etac"), fracs = c(0.3, 0.7), frac_type = "vol", temp = 25)
  visc3 <- chrom_visc(ids = c("meoh", "h2o"), fracs = c(0.2, 0.8), frac_type = "vol", temp = 25)
  expect_true(all(c("results", "information", "call") %in% unique(c(names(visc1), names(visc2), names(visc3)))))
})

test_that("chrom_visc() gives the same viscosity whatever the order of the components", {
  v <- function(ids, fr, type = "vol") chrom_visc(ids = ids, fracs = fr, frac_type = type, temp = 25)$results[[1]]
  #Organic mixtures: the same mixture listed in either order gives the same viscosity and fractions
  for (type in c("vol", "mass", "mol")) {
    a <- v(c("meoh", "etac"), c(0.3, 0.7), type)
    b <- v(c("etac", "meoh"), c(0.7, 0.3), type)
    expect_equal(a[sort(names(a))], b[sort(names(b))])
  }
  #Values of an independent calculation from the packaged tables (Vogel, DIPPR105, molar masses; Linear Blend Rule)
  expect_equal(v(c("meoh", "etac"), c(0.3, 0.7))[c("visc_mPas", "meoh_molfrac", "etac_molfrac")],
               c(visc_mPas = 0.47894, meoh_molfrac = 0.50931, etac_molfrac = 0.49069), tolerance = 1e-4)
  expect_equal(v(c("meoh", "ipa"), c(0.5, 0.5))[["visc_mPas"]], 1.05578, tolerance = 1e-5)
  expect_equal(v(c("ipa", "meoh"), c(0.5, 0.5))[["visc_mPas"]], 1.05578, tolerance = 1e-5)
  expect_equal(v(c("meoh", "etoh", "acet"), c(0.2, 0.3, 0.5))[["visc_mPas"]], 0.60105, tolerance = 1e-5)
  expect_equal(v(c("acet", "etoh", "meoh"), c(0.5, 0.3, 0.2))[["visc_mPas"]], 0.60105, tolerance = 1e-5)
  #Water mixtures: the fraction of the organic component is used, wherever water is listed
  expect_equal(v(c("meoh", "h2o"), c(0.2, 0.8))[["visc_mPas"]], 1.40)
  expect_equal(v(c("h2o", "meoh"), c(0.8, 0.2))[["visc_mPas"]], 1.40)
  expect_equal(v(c("h2o", "mecn"), c(0.8, 0.2))[["visc_mPas"]], 0.98)
})
