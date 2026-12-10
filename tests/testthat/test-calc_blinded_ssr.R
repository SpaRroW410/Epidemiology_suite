# Blinded sample-size re-estimation (TRIAL-29): Kieser & Friede (2003). Reference values from the R package blindrecalc 1.1.1
# (setupStudent(alpha = 0.025, beta = 0.2, delta = 5), pow() / toer() / n_dist() with 100,000 iterations), run 11 Dec 2026.

test_that("the planned size and the exact distribution of the final size", {
  x <- calc_blinded_ssr(delta = 5, sd_plan = 10, sigma_true = 10, n1 = 30, iters = 2e4)
  expect_equal(x$n_planned, ceiling(4 * (qnorm(0.975) + qnorm(0.8))^2 * 100 / 25))   # 126
  expect_equal(x$n_fixed_true, x$n_planned)
  # blindrecalc::n_dist(): mean 134.31, median 131 (simulated)
  expect_lt(abs(x$n_expected - 134.31), 0.6)
  expect_equal(unname(x$n_quantiles["50%"]), 131)
  # the noncentral chi-square claim, against raw data: the pooled one-sample variance of n1 patients, half in each arm
  set.seed(5)
  v <- replicate(20000, { y <- c(rnorm(15, 0, 10), rnorm(15, 5, 10)); var(y) })
  m <- .bssr_n_of_var(v, 5, 0.025, 0.2, 1, 30, Inf)
  expect_lt(abs(mean(m) - x$n_expected), 1)   # SE of mean(m) is 0.25
  expect_lt(abs(mean(m <= 140) - stats::pchisq(29 * 140 * 0.25 * 25 / (qnorm(0.975) + qnorm(0.8))^2 / 100, 29,
                                                ncp = 30 * 0.25 * 0.25)), 0.01)
})

test_that("power, type I error and the size distribution agree with blindrecalc", {
  ref <- list(
    list(args = list(5, 10, 10, 30), power = 0.7892, toer = 0.02514, en = 134.31, p_max = 0),
    list(args = list(5, 10, 14, 30), power = 0.7851, toer = 0.02508, en = 254.97, p_max = 0),
    list(args = list(5, 10, 7, 60), power = 0.8224, toer = 0.02481, en = 71.41, p_max = 0),
    list(args = list(5, 10, 12, 40, r = 2, n_max = 400), power = 0.7909, toer = 0.02556, en = 212.14, p_max = 0.0007),
    list(args = list(5, 10, 16, 20, n_max = 250), power = 0.6676, toer = 0.02489, en = 239.02, p_max = 0.7625))
  for (rf in ref) {
    a <- rf$args
    x <- calc_blinded_ssr(delta = a[[1]], sd_plan = a[[2]], sigma_true = a[[3]], n1 = a[[4]], r = if (is.null(a$r)) 1 else a$r,
                          n_max = if (is.null(a$n_max)) Inf else a$n_max, iters = 2e5)
    info <- paste("sd", a[[3]], "n1", a[[4]])
    expect_lt(abs(x$power_recalc - rf$power), 0.006, label = info)   # simulation SEs 0.0013 (blindrecalc) and 0.0009
    expect_lt(abs(x$type1_recalc - rf$toer), 0.0025, label = info)
    expect_lt(abs(x$n_expected - rf$en), 0.8, label = info)
    expect_lt(abs(x$p_n_max - rf$p_max), 0.005, label = info)
  }
})

test_that("the whole procedure simulated from raw data with t.test()", {
  skip_on_cran()
  set.seed(11)
  n1 <- 40
  one <- function(delta_true) {
    y1 <- c(rnorm(n1 / 2, 0, 13), rnorm(n1 / 2, delta_true, 13))
    n <- .bssr_n_of_var(var(y1), 5, 0.025, 0.2, 1, n1, Inf)
    n <- n + n %% 2
    m <- (n - n1) / 2
    yc <- c(y1[seq_len(n1 / 2)], rnorm(m, 0, 13)); ye <- c(y1[n1 / 2 + seq_len(n1 / 2)], rnorm(m, delta_true, 13))
    stats::t.test(ye, yc, var.equal = TRUE, alternative = "greater")$p.value < 0.025
  }
  pw <- mean(replicate(4000, one(5)))
  x <- calc_blinded_ssr(5, 10, 13, n1, iters = 2e5)
  expect_lt(abs(pw - x$power_recalc), 0.025)   # raw-data simulation SE 0.0065 (and rounding the total up to even here)
  t1 <- mean(replicate(4000, one(0)))
  expect_lt(abs(t1 - 0.025), 0.008)
})

test_that("re-estimation restores the power a fixed design loses when the SD was underestimated", {
  x <- calc_blinded_ssr(delta = 5, sd_plan = 10, sigma_true = 12, n1 = 60)
  expect_lt(x$power_fixed_planned, 0.7)
  expect_gt(x$power_recalc, 0.77)
  expect_gt(x$n_expected, x$n_planned)
  expect_true(all(diff(x$n_quantiles) >= 0))
  # the final size never falls below the pilot or above the cap
  y <- calc_blinded_ssr(delta = 5, sd_plan = 10, sigma_true = 3, n1 = 50, n_max = 60, iters = 5000)
  expect_equal(unname(y$n_quantiles["5%"]), 50)
  z <- calc_blinded_ssr(delta = 5, sd_plan = 10, sigma_true = 20, n1 = 50, n_max = 200, iters = 5000)
  expect_equal(unname(z$n_quantiles["95%"]), 200)
  expect_gt(z$p_n_max, 0.5)
})

test_that("blinded re-estimation: input checks", {
  expect_error(calc_blinded_ssr(0, 10, n1 = 30), "delta")
  expect_error(calc_blinded_ssr(5, 10, n1 = 3), "n1")
  expect_error(calc_blinded_ssr(5, 10, n1 = 30, alpha = 0.6), "alpha")
  expect_error(calc_blinded_ssr(5, 10, n1 = 30, n_max = 20), "n_max")
  expect_error(calc_blinded_ssr(5, 10, n1 = 30, iters = 10), "iters")
})
