psa <- evppi_psa_example()
inp <- psa[1:4]
nb <- psa[5:6]

bb_exact <- function(n, a, b, k, cc) {
  X <- 0:n
  pm <- exp(lchoose(n, X) + lbeta(a + X, b + n - X) - lbeta(a, b))
  sum(pm * pmax(0, k * ((a + X) / (a + b + n) - cc))) - max(0, k * (a / (a + b) - cc))
}

test_that("One probability: EVSI is close to the exact beta-binomial value", {
  x <- .rand_with_seed(5, data.frame(p = rbeta(20000, 12, 28)))
  r <- calc_evsi_psa(x, cbind(old = 0, new = 20000 * (x$p - 0.32)), "binary", "p", n = c(5, 20, 100, 500))
  tb <- attr(r, "evsi")
  ex <- vapply(c(5, 20, 100, 500), bb_exact, 0, a = 12, b = 28, k = 20000, cc = 0.32)
  expect_equal(tb$evsi, ex, tolerance = 0.03)
  expect_equal(tb$evsi[3], 315.92, tolerance = 1e-4)  # recorded: the verification record
  expect_true(all(diff(tb$evsi) > 0))
  expect_lte(max(tb$evsi), r$evppi_pars * 1.01)
  # the exact EVPI (= EVPPI of p) by integration: 402.44
  expect_equal(r$evppi_pars, 402.44, tolerance = 0.01)
})

test_that("Normal mean with known SD: EVSI is close to the closed form", {
  y <- .rand_with_seed(6, data.frame(th = rnorm(20000, 0.1, 0.3)))
  r <- calc_evsi_psa(y, cbind(a = 0, b = 1000 * y$th), "normal_known", "th", n = c(10, 50, 200), sd = 2)
  ex <- vapply(c(10, 50, 200), function(m) calc_evsi_normal(100, 300, 2000, m)$evsi_per_patient, 0)
  expect_equal(attr(r, "evsi")$evsi, ex, tolerance = 0.05)
})

test_that("Two-arm trial agrees with voi::evsi() on the same simulated trials (recorded and live)", {
  P <- as.matrix(inp[c("p0", "log_or")])
  D <- as.matrix(nb)[, 2, drop = FALSE] - nb[[1]]
  Tm <- .rand_with_seed(1, .evsi_simulate("trial_binary_or", P, 25, NULL))
  ours <- .evppi_from_fitted(.evsi_fit(Tm, D))
  r <- calc_evsi_psa(inp, nb, "trial_binary_or", c("p0", "log_or"), n = 25)
  expect_equal(attr(r, "evsi")$evsi, ours)
  # voi 1.0.3, 11 Dec 2026, a datagen_fn returning these trials: 331.4463 (25 per arm)
  expect_equal(ours, 331.4463, tolerance = 0.015)
  expect_equal(ours, 334.97, tolerance = 1e-4)
  skip_if_not_installed("voi")
  live <- voi::evsi(as.matrix(nb), inp, datagen_fn = function(inputs, n = 100) as.data.frame(Tm), n = 25)$evsi
  expect_equal(ours, live, tolerance = 0.015)
})

test_that("The two trial forms agree, and ENBS picks the best size tried", {
  inp2 <- cbind(inp, p1 = plogis(qlogis(inp$p0) + inp$log_or))
  a <- calc_evsi_psa(inp, nb, "trial_binary_or", c("p0", "log_or"), n = c(50, 400))
  b <- calc_evsi_psa(inp2, nb, "trial_binary", c("p0", "p1"), n = c(50, 400))
  expect_equal(attr(a, "evsi")$evsi, attr(b, "evsi")$evsi, tolerance = 1e-12)  # the same simulated trials
  r <- calc_evsi_psa(inp, nb, "trial_binary_or", c("p0", "log_or"), population = 10000, cost_fixed = 2e5, cost_per_patient = 1500)
  tb <- attr(r, "evsi")
  expect_equal(tb$n, c(25, 50, 100, 200, 400, 800))
  expect_equal(tb$patients, 2 * tb$n)
  expect_equal(tb$enbs, 10000 * tb$evsi - 2e5 - 1500 * tb$patients)
  expect_equal(r$n_best, 400)
  expect_equal(r$enbs_best, max(tb$enbs))
  expect_equal(r$evppi_pars, 681.5381, tolerance = 1e-6)
  expect_equal(r$evpi, 764.7293, tolerance = 1e-6)
  # too dear: no size is worth it
  z <- calc_evsi_psa(inp, nb, "trial_binary_or", c("p0", "log_or"), n = c(25, 100), population = 10, cost_fixed = 1e5)
  expect_true(is.na(z$n_best))
  expect_true(all(attr(z, "evsi")$enbs < 0))
  # no cost given: no best size
  expect_true(is.na(calc_evsi_psa(inp, nb, "binary", "p0", n = 50)$n_best))
})

test_that("Reproducible, and does not disturb the caller's random numbers", {
  set.seed(99); u1 <- runif(1)
  set.seed(99); r1 <- calc_evsi_psa(inp, nb, "binary", "p0", n = c(30, 60)); u2 <- runif(1)
  expect_identical(u1, u2)
  expect_identical(attr(r1, "evsi"), attr(calc_evsi_psa(inp, nb, "binary", "p0", n = c(30, 60)), "evsi"))
  expect_false(identical(attr(r1, "evsi")$evsi, attr(calc_evsi_psa(inp, nb, "binary", "p0", n = c(30, 60), seed = 2), "evsi")$evsi))
})

test_that("Bad input is refused with a plain message", {
  expect_error(calc_evsi_psa(inp, nb, "trial_binary_or", "p0"), "informs 2 parameters: give their column names")
  expect_error(calc_evsi_psa(inp, nb, "binary", "nope"), "No column named nope")
  expect_error(calc_evsi_psa(inp, nb, "binary", "cost"), "between 0 and 1")
  expect_error(calc_evsi_psa(inp, nb, "normal_known", "qaly"), "SD of one person")
  expect_error(calc_evsi_psa(inp, nb, "binary", "p0", n = c(10, 2.5)), "whole numbers")
  expect_error(calc_evsi_psa(inp, nb, "binary", "p0", cost_fixed = -1), "cost_fixed")
  expect_error(calc_evsi_psa(inp[1:100, ], nb[1:100, ], "binary", "p0"), "at least 200")
})
