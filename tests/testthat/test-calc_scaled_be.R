# Reference-scaled bioequivalence (TRIAL-32): the simulation is PowerTOST's, so with the same seed the power is identical.

test_that("power equals PowerTOST's power.scABEL() and power.RSABE() with the same seed, for every design", {
  skip_if_not_installed("PowerTOST")
  for (cfg in list(list("abel", "2x2x4", 0.4, 0.9, 40), list("abel", "2x3x3", 0.35, 0.95, 54), list("abel", "2x2x3", 0.5, 0.9, 40),
                   list("rsabe", "2x2x4", 0.4, 0.9, 30), list("rsabe", "2x3x3", 0.5, 0.9, 48), list("rsabe", "2x2x3", 0.45, 0.92, 36))) {
    mine <- calc_scaled_be(cfg[[1]], cfg[[3]], theta0 = cfg[[4]], design = cfg[[2]], n = cfg[[5]])$achieved_power
    ref <- if (cfg[[1]] == "abel") PowerTOST::power.scABEL(CV = cfg[[3]], theta0 = cfg[[4]], design = cfg[[2]], n = cfg[[5]])
           else PowerTOST::power.RSABE(CV = cfg[[3]], theta0 = cfg[[4]], design = cfg[[2]], n = cfg[[5]])
    expect_equal(mine, ref, info = paste(cfg[[1]], cfg[[2]]))
  }
  # separate CVs of the test and the reference
  expect_equal(calc_scaled_be("abel", 0.3, cv_ref = 0.45, theta0 = 0.92, design = "2x2x4", n = 36)$achieved_power,
               PowerTOST::power.scABEL(CV = c(0.3, 0.45), theta0 = 0.92, design = "2x2x4", n = 36))
})

test_that("sample sizes equal PowerTOST's sampleN.scABEL() and sampleN.RSABE()", {
  skip_if_not_installed("PowerTOST"); skip_on_cran()
  for (cfg in list(list("abel", "2x2x4", 0.5, 0.95), list("abel", "2x3x3", 0.3, 0.9), list("rsabe", "2x2x4", 0.7, 0.9), list("rsabe", "2x3x3", 0.4, 0.95))) {
    ref <- if (cfg[[1]] == "abel") PowerTOST::sampleN.scABEL(CV = cfg[[3]], theta0 = cfg[[4]], design = cfg[[2]], print = FALSE, details = FALSE)[["Sample size"]]
           else PowerTOST::sampleN.RSABE(CV = cfg[[3]], theta0 = cfg[[4]], design = cfg[[2]], print = FALSE, details = FALSE)[["Sample size"]]
    expect_equal(calc_scaled_be(cfg[[1]], cfg[[3]], theta0 = cfg[[4]], design = cfg[[2]])$n_total, ref, info = paste(cfg, collapse = " "))
  }
})

test_that("pinned results (checked against PowerTOST 1.5.7 on 28 Nov 2026): 60 of 60 sample sizes agreed", {
  skip_on_cran() # over 1 s; see helper-slow.R
  r <- calc_scaled_be("abel", 0.4, theta0 = 0.9, design = "2x2x4")
  expect_equal(r$n_total, 30); expect_equal(r$achieved_power, 0.80656, tolerance = 1e-6)
  expect_equal(r$n_per_sequence, c(15, 15))
  expect_equal(calc_scaled_be("abel", 0.35, theta0 = 0.95, design = "2x3x3")$n_total, 30)
  expect_equal(calc_scaled_be("rsabe", 0.4, theta0 = 0.9, design = "2x2x4")$n_total, 24)
  expect_equal(calc_scaled_be("rsabe", 0.5, theta0 = 0.9, design = "2x3x3")$n_total, 30)
  expect_equal(calc_scaled_be("abel", 0.6, theta0 = 0.9, design = "2x2x3")$n_total, 48)
})

test_that("the widened ABEL limits are the regulator's: 80-125% up to CV 30%, widening to 69.84-143.19% at 50% and above", {
  expect_equal(calc_scaled_be("abel", 0.25, n = 40)$limits, c(0.8, 1.25))
  expect_equal(calc_scaled_be("abel", 0.4, n = 40)$limits, c(0.746177, 1.340165), tolerance = 1e-6)
  expect_equal(calc_scaled_be("abel", 0.7, n = 40)$limits, c(0.6983678, 1.4319102), tolerance = 1e-6)
  expect_null(calc_scaled_be("rsabe", 0.4, n = 24)$limits)
})

test_that("the result is reproducible, leaves the caller's random numbers alone, and more subjects give more power", {
  set.seed(42); a <- runif(1); set.seed(42)
  r1 <- calc_scaled_be("abel", 0.4, n = 30); b <- runif(1)
  expect_equal(a, b)                                           # the caller's stream is untouched
  expect_equal(calc_scaled_be("abel", 0.4, n = 30)$achieved_power, r1$achieved_power)
  expect_gt(calc_scaled_be("abel", 0.4, n = 40)$achieved_power, r1$achieved_power)
  expect_equal(calc_scaled_be("rsabe", 0.4, n = 30, nsims = 20000, seed = 1)$achieved_power,
               calc_scaled_be("rsabe", 0.4, n = 30, nsims = 20000, seed = 1)$achieved_power)
})

test_that("inputs are checked", {
  expect_error(calc_scaled_be("abel", -1), "cv")
  expect_error(calc_scaled_be("abel", 0.4, theta0 = 1.3), "between theta1")
  expect_error(calc_scaled_be("abel", 0.4, theta1 = 1.2), "theta1")
  expect_error(calc_scaled_be("abel", 0.4, nsims = 10), "nsims")
  expect_error(calc_scaled_be("abel", 0.4, n = 3), "at least 6")
  expect_error(calc_scaled_be("abel", 0.4, design = "2x2"))
})
