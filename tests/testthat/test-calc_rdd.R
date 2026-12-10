# Regression discontinuity (OBS-14): Pennell, Hade, Murray & Rhoda (2011), Stat Med 30:1865, doi:10.1002/sim.4237 (PMC3127461).

test_that("the correlation between score and treatment: 2/pi and 3/4 at the median, and the randomization band", {
  expect_equal(.rdd_r2("normal", 0.5), 2 / pi)
  expect_equal(.rdd_r2("uniform", 0.5), 0.75)
  expect_equal(1 / (1 - .rdd_r2("normal", 0.5)), pi / (pi - 2))          # "approximately 2.75 times more groups"
  expect_equal(.rdd_r2("normal", 0.5, band = 0.5), 4 * dnorm(qnorm(0.25))^2)
  expect_equal(.rdd_r2("normal", 0.5, band = 1e-12), 2 / pi, tolerance = 1e-9)
  expect_equal(.rdd_r2("uniform", 0.5, band = 1e-12), 0.75, tolerance = 1e-9)
  # numerical check of the closed forms against the point-biserial correlation of a large sample
  set.seed(1)
  x <- rnorm(4e5); u <- runif(4e5)
  expect_equal(cor(x, x < qnorm(0.3))^2, .rdd_r2("normal", 0.3), tolerance = 0.01)
  expect_equal(cor(u, u < 0.3)^2, .rdd_r2("uniform", 0.3), tolerance = 0.01)
  z <- ifelse(u < 0.2, 1, ifelse(u > 0.8, 0, rbinom(4e5, 1, 0.5)))
  expect_equal(cor(u, z)^2, .rdd_r2("uniform", 0.5, band = 0.6), tolerance = 0.01)
})

test_that("groups assigned by pretest mean: the group counts of Pennell et al. (2011), section 5", {
  # nested cross-sectional, sd 1, delta 0.25, r_yy(g) = 0.76, alpha 0.05, 80% power
  cs <- function(m, band, ...) calc_rdd_cluster(delta = 0.25, m = m, icc = 0.05, group_stability = 0.76, random_band = band, ...)
  expect_equal(cs(50, 0.8)$groups_grt, 14)        # "the GRT requires 14 groups per arm ... "
  expect_equal(cs(50, 0.8)$groups_per_arm, 15)    # "... while the CO-GRT with 80% randomization requires 15"
  expect_equal(cs(200, 0.6)$groups_per_arm, 12)   # "12 groups per arm are required ..."
  expect_equal(cs(200, 0.6)$groups_grt, 9)        # "... compared to 9 groups per arm for the GRT"
  # g = 18, m = 200: "the RDD has less than 80% power while the GRT has 99% power ... 92% compared to 99%"
  expect_lt(cs(200, 0, groups = 18)$achieved_power, 0.8)
  expect_equal(round(cs(200, 0.5, groups = 18)$achieved_power, 2), 0.92)
  # nested cohort, r_yy(g) = 0.23, r_yy(m) = 0.26
  co <- function(band) calc_rdd_cluster(delta = 0.25, m = 200, icc = 0.05, group_stability = 0.23, member_stability = 0.26,
                                       random_band = band)
  expect_equal(co(0.5)$groups_per_arm, 23)        # "the CO-GRT with q = 0.5 would require 23 groups per treatment arm"
  expect_equal(co(0.6)$groups_per_arm, 20)        # "20 groups per arm are required ..."
  # "... compared to only 14 groups per arm for the GRT": 14 groups give 79.8%, just short, so 15 by the formula (the paper reads
  # its figure)
  expect_equal(co(0.6)$groups_grt, 15)
  p14 <- calc_rdd_cluster(0.25, m = 200, icc = 0.05, group_stability = 0.23, member_stability = 0.26, random_band = 0.999999,
                          groups = 14)$achieved_power
  expect_true(p14 > 0.79 && p14 < 0.8)
})

test_that("groups: the noncentrality equals equations 10 and 18 written out", {
  g <- 10; m <- 40; rho <- 0.03; ryy <- 0.5
  sgc <- ryy * rho
  lam_grt <- sqrt(g * m * 0.3^2 * (1 + (m - 1) * rho) / (2 * ((1 + (m - 1) * rho)^2 - m^2 * sgc^2)))
  lam_rdd <- sqrt(g * m * 0.3^2 * (1 - 2 / pi) * (1 + (m - 1) * rho) / (2 * ((1 + (m - 1) * rho)^2 - m^2 * sgc^2)))
  df <- 2 * g - 3; tc <- qt(0.975, df)
  pw <- function(l) pt(tc, df, l, lower.tail = FALSE) + pt(-tc, df, l)
  expect_equal(calc_rdd_cluster(0.3, m = m, icc = rho, group_stability = ryy, groups = g)$achieved_power, pw(lam_rdd))
  expect_equal(calc_rdd_cluster(0.3, m = m, icc = rho, group_stability = ryy, random_band = 0.9999999, groups = g)$achieved_power,
               pw(lam_grt), tolerance = 1e-6)
})

test_that("people assigned by a score: equation 16, the design effect and a simulation", {
  x <- calc_rdd(delta = 0.3, sd = 1, r2_score = 0.25)
  expect_equal(x$design_effect, pi / (pi - 2))
  expect_gte(x$achieved_power, 0.8)
  expect_lt(calc_rdd(0.3, 1, 0.25, n_total = x$n_total - 1)$achieved_power, 0.8)
  # about 2.75 times the randomized trial analyzed the same way
  expect_equal(x$n_total / x$n_rct, pi / (pi - 2), tolerance = 0.02)
  # the randomized ANCOVA reduces to a t test on sd * sqrt(1 - R^2)
  r <- calc_rdd(0.3, 1, 0.25)$n_rct
  ptt <- power.t.test(delta = 0.3, sd = sqrt(0.75), power = 0.8)$n
  expect_lte(abs(r / 2 - ptt), 1.5)
  # uniform score: 4 times
  u <- calc_rdd(0.3, 1, 0.25, score = "uniform")
  expect_equal(u$design_effect, 4)
  expect_equal(u$n_total / u$n_rct, 4, tolerance = 0.02)
  # a randomization band helps
  expect_lt(calc_rdd(0.3, 1, 0.25, random_band = 0.5)$n_total, x$n_total)
  # simulation: the regression of y on z and x, with x normal cut at its 40th centile
  skip_on_cran()
  set.seed(2)
  n <- 400; delta <- 0.3; R2 <- 0.3
  est <- replicate(20000, {
    s <- rnorm(n); z <- as.numeric(s < qnorm(0.4))
    y <- delta * z + sqrt(R2) * s + rnorm(n, sd = sqrt(1 - R2))
    X <- cbind(1, z, s); f <- lm.fit(X, y)
    f$coefficients[2] / sqrt(sum(f$residuals^2) / (n - 3) * solve(crossprod(X))[2, 2]) > qt(0.975, n - 3)
  })
  # the score explains R2 of the outcome's variance within an arm, so r2_score = R2 and sd = 1 (here y has unit variance given z)
  p <- calc_rdd(delta, sd = 1, r2_score = R2, treated = 0.4, n_total = n)$achieved_power
  expect_lt(abs(mean(est) - p), 0.012)   # 0.578 simulated, 0.577 by the formula; simulation SE 0.0035
})

test_that("regression discontinuity: input checks", {
  expect_error(calc_rdd(0, 1, 0.2), "delta")
  expect_error(calc_rdd(0.3, 1, 1), "r2_score")
  expect_error(calc_rdd(0.3, 1, 0.2, treated = 0.4, random_band = 0.5), "0.5")
  expect_error(calc_rdd(0.3, 1, 0.2, random_band = 1), "random_band")
  expect_error(calc_rdd(0.3, 1, 0.2, n_total = 3), "n_total")
  expect_error(calc_rdd_cluster(0.3, m = 0, icc = 0.05, group_stability = 0.5), "m must")
  expect_error(calc_rdd_cluster(0.3, m = 10, icc = 1, group_stability = 0.5), "icc")
  expect_error(calc_rdd_cluster(0.3, m = 10, icc = 0.05, group_stability = 1.5), "group_stability")
  expect_error(calc_rdd_cluster(0.3, m = 1, icc = 0, group_stability = 1, member_stability = 0.999), NA)
  expect_error(calc_rdd_cluster(0.3, m = 10, icc = 0.05, group_stability = 0.5, groups = 1), "groups")
})
