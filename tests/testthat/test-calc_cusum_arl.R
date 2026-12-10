# WB-04: CUSUM run lengths (calc_cusum_arl) and the two-sided CUSUM chart (calc_surveillance_cusum(sided = "two")).

# run lengths of a CUSUM simulated in parallel; inc(n) draws n increments of the upper and lower statistics
sim_run_length <- function(nrun, draw, k_up, k_low, h, two) {
  up <- low <- numeric(nrun); rl <- rep(NA_real_, nrun); t <- 0
  while (anyNA(rl)) {
    t <- t + 1
    open <- which(is.na(rl))
    x <- draw(length(open))
    up[open] <- pmax(0, up[open] + x - k_up)
    sig <- up[open] > h
    if (two) { low[open] <- pmax(0, low[open] + k_low - x); sig <- sig | low[open] > h }
    rl[open[sig]] <- t
  }
  rl
}

test_that("normal CUSUM ARL equals spc::xcusum.arl() (one and two sided) and h equals spc::xcusum.crit()", {
  skip_if_not_installed("spc")
  for (x in list(c(0.5, 4, 0), c(0.5, 5, 1), c(0.25, 8, 0.5), c(1, 2.5, 2), c(0.5, 4, -0.5))) {
    expect_equal(.cusum_arl_normal(x[1], x[2], x[3]), spc::xcusum.arl(x[1], x[2], x[3], r = 60), tolerance = 1e-8)
    r2 <- calc_cusum_arl("normal", k = x[1], h = x[2], shift = x[3], sided = "two")
    expect_equal(r2$arl1, spc::xcusum.arl(x[1], x[2], x[3], sided = "two", r = 60), tolerance = 1e-6)
  }
  r <- calc_cusum_arl("normal", k = 0.5, target_arl0 = 365)
  expect_equal(r$h, unname(spc::xcusum.crit(0.5, 365)), tolerance = 1e-5)
  expect_equal(r$arl0, 365, tolerance = 1e-6)
  expect_equal(r$false_alarms_per_365, 1, tolerance = 1e-6)
  # the familiar textbook values
  expect_equal(round(calc_cusum_arl("normal", k = 0.5, h = 4, shift = 1)$arl0), 335)
  expect_equal(round(calc_cusum_arl("normal", k = 0.5, h = 5, sided = "two")$arl0), 465)
})

test_that("Poisson CUSUM ARL equals surveillance::arlCusum() (its signal rule is >= h, so h + 0.01 here)", {
  skip_if_not_installed("surveillance")
  for (x in list(c(3, 10, 2.4), c(2.5, 4, 2), c(1.44, 3, 1), c(5.77, 6.23, 8))) {
    expect_equal(.cusum_arl_poisson(x[1], x[2], x[3]),
                 surveillance::arlCusum(h = x[2] + 0.01, k = x[1], theta = x[3], digits = 2)$ARL, tolerance = 1e-8)
  }
  r <- calc_cusum_arl("poisson", lambda0 = 4, shift_ratio = 2, target_arl0 = 365)
  expect_equal(r$reference_value, 5.77)
  expect_gte(r$arl0, 365)
  expect_lt(.cusum_arl_poisson(5.77, r$h - 0.01, 4), 365)   # the smallest h on the grid
})

test_that("lower Poisson chain and the two-sided combinations agree with simulation", {
  skip_on_cran()
  set.seed(21)
  # Poisson two-sided, lambda0 = 4, r = 2, h = 5: in control and after a rise
  k_up <- 5.77; k_low <- round(4 * 0.5 / log(2), 2)
  for (lam in c(4, 8)) {
    rl <- sim_run_length(4000, function(n) stats::rpois(n, lam), k_up, k_low, 5, TRUE)
    a <- calc_cusum_arl("poisson", lambda0 = 4, shift_ratio = 2, h = 5, sided = "two")
    expect_equal(mean(rl), if (lam == 4) a$arl0 else a$arl1, tolerance = 4 * sd(rl) / sqrt(4000) / mean(rl))
  }
  rl <- sim_run_length(4000, function(n) stats::rpois(n, 2), 1e9, k_low, 5, TRUE)   # lower scheme alone, after a fall
  expect_equal(mean(rl), .cusum_arl_poisson(k_low, 5, 2, lower = TRUE), tolerance = 4 * sd(rl) / sqrt(4000) / mean(rl))
  # normal two-sided in control (k = 0.25, h = 6: both statistics are often positive together)
  rl <- sim_run_length(3000, function(n) stats::rnorm(n), 0.25, -0.25, 6, TRUE)   # lower: L - x - k
  a <- calc_cusum_arl("normal", k = 0.25, h = 6, sided = "two")
  expect_equal(mean(rl), a$arl0, tolerance = 4 * sd(rl) / sqrt(3000) / mean(rl))
})

test_that("two-sided CUSUM chart: the lower statistic by hand; the upper one is unchanged", {
  x <- c(5, 6, 4, 5, 5, 4, 6, 5, 1, 0, 1, 2, 9, 10)
  one <- calc_surveillance_cusum(x, "normal", baseline = 8, k = 0.5, h = 3)
  two <- calc_surveillance_cusum(x, "normal", baseline = 8, k = 0.5, h = 3, sided = "two")
  expect_equal(attr(two, "series")$statistic, attr(one, "series")$statistic)
  mu <- mean(x[1:8]); s <- max(stats::sd(x[1:8]), 0.5)
  L <- 0; low <- numeric(0)
  for (t in 9:14) { L <- max(0, L - (x[t] - mu) / s - 0.5); low <- c(low, L); if (L > 3) L <- 0 }
  expect_equal(attr(two, "series")$statistic_lower[9:14], low)
  expect_gt(two$n_alarms_lower, 0)
  expect_equal(two$n_alarms, sum(attr(two, "series")$alarm))
  p2 <- calc_surveillance_cusum(c(rep(6, 14), 0, 0, 1, 0), "poisson", baseline = 14, sided = "two")
  expect_equal(p2$reference_value_lower, 6 * 0.5 / log(2))
  expect_gt(p2$n_alarms_lower, 0)
  expect_true(is.na(one$reference_value_lower))
})

test_that("calc_cusum_arl rejects bad inputs", {
  expect_error(calc_cusum_arl("normal", k = -1), "reference value")
  expect_error(calc_cusum_arl("normal", h = 0), "threshold")
  expect_error(calc_cusum_arl("poisson", lambda0 = 0), "lambda0")
  expect_error(calc_cusum_arl("poisson", lambda0 = 3, shift_ratio = 1), "shift ratio")
  expect_error(calc_cusum_arl("normal", target_arl0 = 0.5), "target")
})
