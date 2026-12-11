test_that("EVPPI of the effect and of the cost: exact one-dimensional integrals", {
  x <- calc_evppi_normal(0.05, 0.04, 1500, 800, 0.3, 30000)
  # E[INB | effect] is linear in the effect: integrate max(., 0) over the effect's normal distribution
  cond <- function(se, me, sc, mc, rho, wtp, given) {
    if (given == "effect") function(e) wtp * e - (mc + rho * sc / se * (e - me))
    else function(c) wtp * (me + rho * se / sc * (c - mc)) - c
  }
  ev <- function(given, m, s, ...) {
    f <- cond(..., given = given)
    integrate(function(t) pmax(f(t), 0) * dnorm(t, m, s), m - 12 * s, m + 12 * s, rel.tol = 1e-10)$value - max(0, 30000 * 0.05 - 1500)
  }
  expect_equal(x$evppi_effect, ev("effect", 0.05, 0.04, 0.04, 0.05, 800, 1500, 0.3, 30000), tolerance = 1e-7)
  expect_equal(x$evppi_cost, ev("cost", 1500, 800, 0.04, 0.05, 800, 1500, 0.3, 30000), tolerance = 1e-7)
  expect_equal(x$evpi, calc_evpi_normal(0, sqrt(30000^2 * 0.04^2 + 800^2 - 2 * 0.3 * 30000 * 0.04 * 800))$evpi_per_patient)
  expect_lte(max(x$evppi_effect, x$evppi_cost), x$evpi)
})

test_that("EVPPI agrees with voi::evppi() (recorded) and the population scaling", {
  # voi 1.0.3, 10 Dec 2026: 200,000 draws, EVPI 489.03, EVPPI(effect) 382.82, EVPPI(cost) 173.18 (GAM regression);
  # 300,000 draws of the second setting: EVPI 353.75, EVPPI 288.56 and 288.96
  x <- calc_evppi_normal(0.05, 0.04, 1500, 800, 0.3, 30000)
  expect_equal(c(x$evpi, x$evppi_effect, x$evppi_cost), c(489.03, 382.82, 173.18), tolerance = 0.02)
  y <- calc_evppi_normal(0.02, 0.03, 300, 600, -0.4, 20000, population = 1e4)
  expect_equal(c(y$evpi, y$evppi_effect), c(353.75, 288.56), tolerance = 0.01)
  expect_equal(y$evppi_effect_population, y$evppi_effect * 1e4)
  # independent parameters, with the effect alone uncertain in practice: EVPPI(effect) -> EVPI
  z <- calc_evppi_normal(0.02, 0.03, 300, 1e-6, 0, 20000)
  expect_equal(z$evppi_effect, z$evpi, tolerance = 1e-8)
  expect_lt(z$evppi_cost, 1e-6)
})

test_that("EVPPI: several correlated parameters (internal), and checks", {
  # three parameters, INB = a' theta: EVPPI of all three is EVPI; of a subset, the explained variance
  Sigma <- matrix(c(1, 0.5, 0.2, 0.5, 2, 0.3, 0.2, 0.3, 1.5), 3); a <- c(2, -1, 1); mu <- c(0.1, 0.3, 0)
  out <- .evppi_linear_normal(a, mu, Sigma, list(all = 1:3, one = 1, two = 2:3))
  expect_equal(out$sd[["all"]], sqrt(drop(t(a) %*% Sigma %*% a)))
  expect_equal(out$evppi[["all"]], calc_evpi_normal(sum(a * mu), out$sd[["all"]])$evpi_per_patient)
  expect_true(out$evppi[["one"]] < out$evppi[["all"]] && out$evppi[["two"]] < out$evppi[["all"]])
  expect_error(calc_evppi_normal(0.05, 0.04, 1500, 800, 1, 30000), "cor")
  expect_error(calc_evppi_normal(0.05, -1, 1500, 800, 0, 30000), "sd_effect")
  expect_error(calc_evppi_normal(0.05, 0.04, 1500, 800, 0, -1), "wtp")
})
