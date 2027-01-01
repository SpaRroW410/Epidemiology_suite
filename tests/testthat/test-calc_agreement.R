test_that("calc_icc matches Bonett (2002)'s own published worked example", {
  # Bonett (2002): 4 raters, ICC = 0.85, desired CI width 0.2 -> n = 19.2,
  # rounded up to 20 (also the presize::prec_icc() package's own doc example).
  res <- calc_icc(rho = 0.85, k = 4, conf_width = 0.2, conf_level = 0.95)
  expect_equal(res$n, 20)
})

test_that("calc_icc: 2-rater worked example from content_agreement.R", {
  res <- calc_icc(rho = 0.75, k = 2, conf_width = 0.2, conf_level = 0.95)
  expect_equal(res$n, 79)
})

test_that("calc_icc rejects invalid inputs", {
  expect_error(calc_icc(rho = 0, k = 2), "between 0 and 1")
  expect_error(calc_icc(rho = 1, k = 2), "between 0 and 1")
  expect_error(calc_icc(rho = 0.8, k = 1), ">= 2")
  expect_error(calc_icc(rho = 0.8, k = 2.5), ">= 2")
  expect_error(calc_icc(rho = 0.8, k = 2, conf_width = 0), "between 0 and 2")
})

test_that("calc_kappa sizes the two-sided 95% interval (presize's own example asks kappaSize for a 90% one)", {
  # presize's example: kappa = 0.5, CI width 0.15, 4 raters, 2 categories, props = (0.3, 0.7) -> n = 198, the size of a 90%
  # interval because prec_kappa() passes 2 * alpha to kappaSize.
  res <- calc_kappa(kappa = 0.5, n_category = 2, raters = 4,
                     props = c(0.3, 0.7), conf_width = 0.15, conf_level = 0.95)
  expect_equal(res$n, 268)
  expect_lte(res$upr - res$lwr, 0.15)
})

test_that("calc_kappa: 2-rater worked example from content_agreement.R", {
  res <- calc_kappa(kappa = 0.6, n_category = 2, raters = 2,
                     props = c(0.4, 0.6), conf_width = 0.2, conf_level = 0.95)
  expect_equal(res$n, 254)
  expect_equal(round(res$lwr, 2), 0.49)
  expect_equal(round(res$upr, 2), 0.69)
})

test_that("calc_kappa: the n is the smallest with the width asked for, and agrees with the Fleiss-Cohen-Everitt standard error", {
  for (a in list(list(0.6, c(0.5, 0.5), 2, 0.2), list(0.6, c(0.3, 0.3, 0.4), 2, 0.2), list(0.5, c(0.3, 0.7), 4, 0.2), list(0.6, c(0.2, 0.3, 0.5), 3, 0.2))) {
    r <- calc_kappa(a[[1]], length(a[[2]]), a[[3]], a[[2]], a[[4]])
    w <- function(n) diff(.kappa_expected_limits(n, a[[1]], a[[2]], a[[3]], 0.95))
    expect_lte(w(r$n), a[[4]])
    expect_gt(w(r$n - 1), a[[4]])
    if (a[[3]] == 2) {
      fce <- calc_kappa_weighted(a[[1]], a[[2]], weights = "unweighted", conf_width = a[[4]], n_sims = 0)$n
      expect_lt(abs(r$n / fce - 1), 0.03)
    }
  }
  # a wider confidence level needs more subjects; the former size was that of the 90% interval
  expect_gt(calc_kappa(0.6, props = c(0.5, 0.5), conf_width = 0.2)$n, calc_kappa(0.6, props = c(0.5, 0.5), conf_width = 0.2, conf_level = 0.9)$n)
})

test_that("calc_kappa: simulated two-rater studies of that size have a 95% interval of the width asked for", {
  skip_on_cran()
  set.seed(41)
  k <- 0.6; p <- 0.4
  n <- calc_kappa(k, props = c(p, 1 - p), conf_width = 0.2)$n
  q <- p * (1 - p)
  x <- stats::rmultinom(20000, n, c(p^2 + k * q, q * (1 - k), q * (1 - k), (1 - p)^2 + k * q)) / n
  po <- x[1, ] + x[4, ]; a <- x[1, ] + x[2, ]; b <- x[1, ] + x[3, ]
  pe <- a * b + (1 - a) * (1 - b)
  expect_equal(2 * stats::qnorm(0.975) * stats::sd((po - pe) / (1 - pe)), 0.2, tolerance = 0.03)
})

test_that("calc_kappa's >2-rater (Fleiss-generalization) support is genuine across all documented raters x n_category combinations", {
  # kappaSize::CIBinary/CI3Cats/CI4Cats/CI5Cats (this app's backend, via
  # presize::prec_kappa()) document raters = 2..6 as a real argument, not a
  # workaround (Rotondi & Donner 2012's multi-rater generalization) --
  # confirm every combination actually runs and returns a DECREASING n as
  # more raters are added (more raters per subject means more information
  # per subject about kappa, so fewer subjects are needed for the same CI
  # width -- confirmed empirically here, not assumed).
  for (n_category in 2:5) {
    props <- rep(1 / n_category, n_category)
    ns <- sapply(2:6, function(r) {
      calc_kappa(kappa = 0.6, n_category = n_category, raters = r,
                 props = props, conf_width = 0.2, conf_level = 0.95)$n
    })
    expect_length(ns, 5)
    expect_true(all(ns > 0))
    expect_true(all(diff(ns) <= 0),
                info = paste("n_category =", n_category, "-> n not monotonic across raters:", paste(ns, collapse = ",")))
  }
})

test_that("calc_kappa rejects invalid inputs", {
  expect_error(calc_kappa(kappa = 1, props = c(0.5, 0.5)), "between -1 and 1")
  expect_error(calc_kappa(kappa = 0.5, n_category = 1, props = c(1)), "between 2 and 5")
  expect_error(calc_kappa(kappa = 0.5, raters = 1, props = c(0.5, 0.5)), "between 2 and 6")
  expect_error(calc_kappa(kappa = 0.5, props = c(0.5, 0.6)), "sum to 1")
  expect_error(calc_kappa(kappa = 0.5, n_category = 3, props = c(0.5, 0.5)), "must have exactly 3")
})

test_that("calc_agreement_cronbach matches presize::prec_cronb()'s own documented example", {
  # k=5, calpha=0.7, conf.width=0.1, conf.level=0.95 -> presize's own n=349.
  res <- calc_agreement_cronbach(k = 5, calpha = 0.7, conf_width = 0.1, conf_level = 0.95)
  expect_equal(res$n, 349)
})

test_that("calc_agreement_cronbach rejects invalid inputs", {
  expect_error(calc_agreement_cronbach(k = 1, calpha = 0.7), ">= 2")
  expect_error(calc_agreement_cronbach(k = 5, calpha = 1.5), "between 0 and 1")
  expect_error(calc_agreement_cronbach(k = 5, calpha = 0.7, conf_width = -1), "positive")
})

test_that("calc_agreement_bland_altman: self-consistent against presize::prec_lim_agree()", {
  res <- calc_agreement_bland_altman(conf_width = 1, conf_level = 0.95)
  expect_equal(res$n, 47)
  # presize's own documented example (a much tighter width).
  res2 <- calc_agreement_bland_altman(conf_width = 0.1, conf_level = 0.95)
  expect_equal(res2$n, 4610)
})

test_that("calc_agreement_bland_altman rejects invalid inputs", {
  expect_error(calc_agreement_bland_altman(conf_width = -1), "positive")
  expect_error(calc_agreement_bland_altman(conf_width = 1, conf_level = 1), "between 0 and 1")
})
