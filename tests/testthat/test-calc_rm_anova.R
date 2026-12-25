test_that("calc_rm_anova (between) matches WebPower::wp.rmanova()'s own documented example", {
  # ng = 3, nm = 4, f = 0.36, nscor = 0.7, power = 0.8 -> n = 110 (WebPower's
  # own table shows n = 110 gives power = 0.8029337, the first rung >= 0.80).
  res <- calc_rm_anova(ng = 3, nm = 4, f = 0.36, nscor = 0.7, alpha = 0.05,
                        power = 0.8, type = "between")
  expect_equal(res$n, 110)
  expect_equal(res$achieved_power, 0.8029337, tolerance = 1e-6)
})

test_that("calc_rm_anova (within) matches a direct run of WebPower::wp.rmanova()'s extracted algorithm", {
  # ng = 2, nm = 3, f = 0.25, nscor = 0.8, power = 0.8 -> n = 182 (root of the
  # identical noncentral-F equation, verified independently, since this
  # combination isn't in WebPower's own published \\examples{}).
  res <- calc_rm_anova(ng = 2, nm = 3, f = 0.25, nscor = 0.8, alpha = 0.05,
                        power = 0.8, type = "within")
  expect_equal(res$n, 182)
  expect_equal(res$achieved_power, 0.80018, tolerance = 1e-4)
})

test_that("calc_rm_anova (interaction) matches a direct run of WebPower::wp.rmanova()'s extracted algorithm", {
  # ng = 3, nm = 3, f = 0.25, nscor = 0.8, power = 0.8 -> n = 226.
  res <- calc_rm_anova(ng = 3, nm = 3, f = 0.25, nscor = 0.8, alpha = 0.05,
                        power = 0.8, type = "interaction")
  expect_equal(res$n, 226)
  expect_equal(res$achieved_power, 0.8018846, tolerance = 1e-6)
})

test_that("calc_rm_anova rejects invalid inputs", {
  expect_error(calc_rm_anova(ng = 1, nm = 4, f = 0.36, type = "between"), "at least 2")
  expect_error(calc_rm_anova(ng = 1, nm = 4, f = 0.36, type = "interaction"), "at least 2")
  expect_error(calc_rm_anova(ng = 3, nm = 1, f = 0.36, type = "between"), ">= 2")
  expect_error(calc_rm_anova(ng = 3, nm = 4, f = -0.1, type = "between"), "positive")
  expect_error(calc_rm_anova(ng = 3, nm = 4, f = 0.36, nscor = 1.5, type = "between"), "\\(0, 1\\]")
  expect_error(calc_rm_anova(ng = 3, nm = 4, f = 0.36, power = 0), "between 0 and 1")
})

test_that("calc_rm_anova allows a single group for a within-subjects-only design", {
  res <- calc_rm_anova(ng = 1, nm = 4, f = 0.4, nscor = 1, alpha = 0.05,
                        power = 0.8, type = "within")
  expect_true(res$n >= 2)
  expect_gte(res$achieved_power, 0.8)
})

test_that("calc_rm_anova with the correlation between measurements gives G*Power's sizes for Cohen's f", {
  # f = 0.25, correlation 0.5, alpha 0.05, power 0.80: 24 (one group, 4 measurements, within factors)
  expect_equal(calc_rm_anova(ng = 1, nm = 4, f = 0.25, type = "within", corr = 0.5)$n, 24)
  r <- calc_rm_anova(ng = 2, nm = 3, f = 0.25, type = "between", corr = 0.5)
  expect_equal(r$f_used, 0.25 * sqrt(3 / 2))
  # corr = NULL leaves f as it is (WebPower's convention)
  expect_equal(calc_rm_anova(ng = 1, nm = 4, f = 0.25 * sqrt(8), type = "within")$n, 24)
  expect_error(calc_rm_anova(ng = 1, nm = 4, f = 0.25, type = "within", corr = 1), "below 1")
})

test_that("calc_rm_anova with the correlation reaches its power in simulated studies (within-subjects effect)", {
  skip_on_cran()
  set.seed(20261226)
  mu <- c(-1, -0.3, 0.3, 1); mu <- 0.25 * mu / sqrt(mean(mu^2)); n <- 24
  id <- factor(rep(seq_len(n), 4)); time <- factor(rep(1:4, each = n))
  hit <- replicate(1500, {
    y <- as.vector(sqrt(0.5) * stats::rnorm(n) + sqrt(0.5) * matrix(stats::rnorm(4 * n), n) + rep(mu, each = n))
    stats::anova(stats::lm(y ~ id + time))["time", "Pr(>F)"] < 0.05
  })
  expect_equal(mean(hit), 0.80, tolerance = 0.05)
})
