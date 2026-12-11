# HE-06 (11 Dec 2026): the study types beyond voi's three built-in ones, checked against an exact value (two-arm normal trial) and
# against voi::evsi() with a custom data-generating function on the same draws (voi 1.0.3).

test_that("Two-arm trial, known SD: close to the exact preposterior value (linear net benefit, normal priors)", {
  K <- 1000
  x <- .rand_with_seed(4, data.frame(m1 = rnorm(20000, 1, 0.5), m2 = rnorm(20000, 1.2, 0.4)))
  nb <- cbind(a = 0, b = K * (x$m2 - x$m1))
  exact <- function(n, s = 2) {
    sd <- K * sqrt(0.5^4 / (0.25 + s^2 / n) + 0.4^4 / (0.16 + s^2 / n)); mu <- K * 0.2
    sd * dnorm(mu / sd) + mu * pnorm(mu / sd) - max(0, mu)
  }
  r <- calc_evsi_psa(x, nb, "trial_normal", c("m1", "m2"), n = c(10, 50, 200), sd = 2)
  ev <- attr(r, "evsi")$evsi
  expect_equal(ev, vapply(c(10, 50, 200), exact, 0), tolerance = 0.07)   # 67.05, 128.04, 153.66 vs 70.96, 131.57, 156.82
  expect_equal(ev, c(67.05, 128.04, 153.66), tolerance = 1e-3)
  expect_equal(attr(r, "evsi")$patients, 2 * c(10, 50, 200))
  expect_true(all(diff(ev) > 0) && ev[3] < r$evppi_pars)
  # voi 1.0.3 on the same draws, with its own simulated trials: 67.55, 127.90, 153.11
  skip_if_not_installed("voi")
  set.seed(1)
  v <- voi::evsi(as.data.frame(nb), x, n = c(10, 50, 200), pars = c("m1", "m2"),
                 datagen_fn = function(inputs, n = 100) data.frame(X1 = rnorm(nrow(inputs), inputs$m1, 2 / sqrt(n)),
                                                                  X2 = rnorm(nrow(inputs), inputs$m2, 2 / sqrt(n))))
  expect_equal(ev, v$evsi, tolerance = 0.02)
})

test_that("One group, SD not known: agrees with voi::evsi() and a custom data-generating function", {
  x <- .rand_with_seed(5, data.frame(mu = rnorm(20000, 0.1, 0.3), sig = runif(20000, 0.5, 2)))
  nb <- cbind(a = 0, b = 500 * x$mu - 30 * x$sig)
  r <- calc_evsi_psa(x, nb, "normal_unknown", c("mu", "sig"), n = c(10, 50, 200))
  expect_equal(attr(r, "evsi")$evsi, c(32.42, 46.63, 52.27), tolerance = 1e-3)  # voi 1.0.3: 32.90, 46.22, 52.13
  expect_equal(attr(r, "evsi")$evsi, c(32.90, 46.22, 52.13), tolerance = 0.02)
  # the simulated SD has the chi-square distribution: mean of s^2 is sigma^2
  s <- .rand_with_seed(1, .evsi_simulate("normal_unknown", cbind(0, rep(2, 20000)), 8, NULL))
  expect_equal(mean(s[, 2]^2), 4, tolerance = 0.02)
  expect_equal(stats::sd(s[, 1]), 2 / sqrt(8), tolerance = 0.02)
  expect_error(calc_evsi_psa(x, nb, "normal_unknown", c("mu", "sig"), n = 1), "at least 2 people")
})

test_that("Exponential survival with a fixed follow-up: the fast simulation matches patient-level simulation", {
  e <- .rand_with_seed(2, .evsi_exp_followup(rep(0.3, 20000), 30, 2))
  ind <- .rand_with_seed(3, t(replicate(20000, { t <- rexp(30, 0.3); c(sum(t < 2), sum(pmin(t, 2))) })))
  expect_equal(unname(colMeans(e)), colMeans(ind), tolerance = 0.005)
  expect_equal(unname(apply(e, 2, stats::sd)), apply(ind, 2, stats::sd), tolerance = 0.02)
  expect_equal(mean(e[, 1]), 30 * (1 - exp(-0.6)), tolerance = 0.005)                 # expected events
  expect_equal(mean(e[, 2]), 30 * (1 - exp(-0.6)) / 0.3, tolerance = 0.005)           # expected time at risk
  # one group: more patients, more information, up to the EVPPI of the rate
  x <- .rand_with_seed(8, data.frame(lam = rgamma(10000, 20, 100)))
  nb <- cbind(a = 0, b = 50000 * (0.2 - x$lam))
  r <- calc_evsi_psa(x, nb, "survival_exp", "lam", n = c(10, 100, 1000), followup = 3)
  ev <- attr(r, "evsi")$evsi
  expect_true(all(diff(ev) > 0) && ev[3] <= r$evppi_pars * 1.02)
  expect_error(calc_evsi_psa(x, nb, "survival_exp", "lam"), "follow-up")
})

test_that("Two-arm survival trial and gamma costs: agree with voi::evsi() on the same draws", {
  x <- .rand_with_seed(6, data.frame(lam = rgamma(20000, 30, 100), lhr = rnorm(20000, -0.2, 0.2)))
  nb <- cbind(a = 0, b = 20000 * (x$lam - x$lam * exp(x$lhr)) - 1500)
  r <- calc_evsi_psa(x, nb, "trial_survival_exp", c("lam", "lhr"), n = c(50, 200), followup = 2)
  expect_equal(attr(r, "evsi")$evsi, c(40.87, 110.58), tolerance = 1e-3)  # voi 1.0.3 (patient-level trials): 41.35, 110.66
  expect_equal(attr(r, "evsi")$evsi, c(41.35, 110.66), tolerance = 0.02)
  expect_equal(attr(r, "evsi")$patients, c(100, 400))
  x5 <- .rand_with_seed(7, data.frame(mc = rgamma(5000, 25, 25 / 1000), sc = runif(5000, 300, 900)))
  nb5 <- cbind(a = 0, b = 1100 - x5$mc)
  r5 <- calc_evsi_psa(x5, nb5, "costs_gamma", c("mc", "sc"), n = c(10, 50, 200))
  expect_equal(attr(r5, "evsi")$evsi, c(25.99, 36.64, 39.68), tolerance = 1e-3)  # voi 1.0.3: 25.99, 36.20, 39.57
  expect_equal(attr(r5, "evsi")$evsi, c(25.99, 36.20, 39.57), tolerance = 0.02)
  # the simulated costs have the draw's mean and SD
  s <- .rand_with_seed(1, .evsi_simulate("costs_gamma", cbind(rep(1000, 4000), 500), 50, NULL))
  expect_equal(mean(s[, 1]), 1000, tolerance = 0.005)
  expect_equal(mean(s[, 2]^2), 500^2, tolerance = 0.03)
  expect_error(calc_evsi_psa(x5, cbind(a = 0, b = -x5$sc), "costs_gamma", c("sc", "mc"), n = 10000), "20 million")
  expect_error(calc_evsi_psa(transform(x5, sc = -1), nb5, "costs_gamma", c("mc", "sc")), "SD column must be positive")
})
