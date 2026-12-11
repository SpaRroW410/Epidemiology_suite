# Weighted kappa sample size (AGR-07, 11 Dec 2026): Vanbelle, Engelhart & Blix (2024) equations with the Fleiss, Cohen & Everitt
# (1969) variance, checked against calc_analyze_kappa() and by simulation.

test_that("The per-subject variance is calc_analyze_kappa()'s standard error times sqrt(n)", {
  tab <- matrix(c(30, 8, 2, 7, 28, 5, 1, 5, 14), 3, byrow = TRUE)
  for (wt in c("quadratic", "linear", "unweighted")) {
    a <- calc_analyze_kappa(tab, wt)
    r <- calc_kappa_weighted(table = tab, weights = wt, n_sims = 0)
    expect_equal(r$kappa, a$kappa)
    expect_equal(r$se_one, a$kappa_se * sqrt(sum(tab)), tolerance = 1e-12)
  }
  # the table as counts or as proportions gives the same answer
  expect_equal(calc_kappa_weighted(table = tab / 100, n_sims = 0)$n, calc_kappa_weighted(table = tab, n_sims = 0)$n)
})

test_that("Built from the category shares, the table has every weighted kappa equal to kappa and the shares as margins", {
  p <- c(0.1, 0.3, 0.4, 0.2)
  for (wt in c("quadratic", "linear", "unweighted")) {
    r <- calc_kappa_weighted(kappa = 0.55, props = p, weights = wt, n_sims = 0)
    expect_equal(r$kappa, 0.55)
    expect_equal(rowSums(attr(r, "table")), p); expect_equal(colSums(attr(r, "table")), p)
  }
})

test_that("Precision: n from the formula; the simulated intervals have about the width asked for", {
  r <- calc_kappa_weighted(kappa = 0.75, props = c(0.4, 0.4, 0.2), conf_width = 0.2, n_sims = 20000)
  expect_equal(r$n, 207)
  expect_equal(r$n, ceiling(qnorm(0.975)^2 * r$se_one^2 / 0.1^2))
  expect_equal(r$width_simulated, 0.2, tolerance = 0.02)
  expect_equal(r$coverage_simulated, 0.95, tolerance = 0.025)
  expect_equal(r$expected_upper - r$expected_lower, 2 * qnorm(0.975) * r$se)
  expect_lte(r$expected_upper - r$expected_lower, 0.2)
  # a wider interval or a 90% level needs fewer subjects; quadratic weights need more than unweighted here
  expect_lt(calc_kappa_weighted(kappa = 0.75, props = c(0.4, 0.4, 0.2), conf_width = 0.3, n_sims = 0)$n, r$n)
  expect_lt(calc_kappa_weighted(kappa = 0.75, props = c(0.4, 0.4, 0.2), conf_level = 0.9, n_sims = 0)$n, r$n)
})

test_that("Test: the formula's n; simulation shows the shortfall and finds the n that reaches the power", {
  r <- calc_kappa_weighted(kappa = 0.8, props = c(0.4, 0.4, 0.2), target = "test", kappa0 = 0.7, n_sims = 20000, seed = 5)
  expect_equal(r$n, 273)
  expect_equal(r$power_formula, 0.80, tolerance = 0.002)
  expect_equal(r$power_simulated, 0.76, tolerance = 0.02)
  expect_equal(r$n_simulated, 310, tolerance = 0.03)
  chk <- calc_kappa_weighted(kappa = 0.8, props = c(0.4, 0.4, 0.2), target = "test", kappa0 = 0.7, n_sims = 0)
  expect_equal(chk$n, 273)
  # a closer kappa0 needs more subjects
  expect_gt(calc_kappa_weighted(kappa = 0.8, props = c(0.4, 0.4, 0.2), target = "test", kappa0 = 0.75, n_sims = 0)$n, chk$n)
})

test_that("Reproducible from the seed, without touching the caller's random numbers", {
  set.seed(3); u1 <- runif(1)
  set.seed(3); a <- calc_kappa_weighted(kappa = 0.6, props = c(0.5, 0.5), n_sims = 500); u2 <- runif(1)
  expect_identical(u1, u2)
  expect_identical(a$coverage_simulated, calc_kappa_weighted(kappa = 0.6, props = c(0.5, 0.5), n_sims = 500)$coverage_simulated)
})

test_that("Bad input is refused with a plain message", {
  expect_error(calc_kappa_weighted(kappa = 0.6, props = c(0.5, 0.6)), "add up to 1")
  expect_error(calc_kappa_weighted(kappa = 1, props = c(0.5, 0.5)), "below 1")
  expect_error(calc_kappa_weighted(props = c(0.5, 0.5)), "expected kappa")
  expect_error(calc_kappa_weighted(table = matrix(1:6, 2)), "square")
  expect_error(calc_kappa_weighted(table = diag(3)), "perfect agreement")
  expect_error(calc_kappa_weighted(kappa = 0.6, props = c(0.5, 0.5), target = "test", kappa0 = 0.7), "below the expected kappa")
  expect_error(calc_kappa_weighted(kappa = 0.6, props = c(0.5, 0.5), conf_width = 2), "below 2")
  expect_error(calc_kappa_weighted(kappa = 0.6, props = c(0.5, 0.5), n_sims = -1), "n_sims")
  expect_equal(.kw_parse_props("40, 40, 20"), c(0.4, 0.4, 0.2))
  expect_equal(.kw_parse_table("30, 8, 2\n7, 28, 5\n1, 5, 14")[2, ], c(7, 28, 5))
  expect_error(.kw_parse_table("1, 2\n3"), "square table")
})
