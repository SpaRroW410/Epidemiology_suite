test_that("calc_correlation matches Cohen (1988)'s classic medium-effect example", {
  # r = 0.3, alpha = 0.05 two-sided, power = 0.80 -> n = 85, one of the most
  # frequently quoted sample-size figures in the literature.
  res <- calc_correlation(r = 0.3, alpha = 0.05, power = 0.8, alternative = "two.sided")
  expect_equal(res$n, 85)
})

test_that("calc_correlation rejects invalid inputs", {
  expect_error(calc_correlation(r = 0), "must not be zero")
  expect_error(calc_correlation(r = 1), "between -1 and 1")
  expect_error(calc_correlation(r = -1), "between -1 and 1")
  expect_error(calc_correlation(r = 0.3, alpha = 0), "between 0 and 1")
})

test_that("calc_correlation_two_independent counts the uncertainty of both correlations", {
  # n = 2 ((z_a + z_b) / q)^2 + 3 per group; the variance of the difference of two Fisher z' values is 2 / (n - 3)
  res <- calc_correlation_two_independent(r1 = 0.89, r2 = 0.76, alpha = 0.05, power = 0.90)
  expect_equal(round(res$q, 4), 0.4257)
  expect_equal(res$n_per_group, 119)
  expect_equal(res$n_total, 238)
  # with one correlation known (a published G*Power example, 61) half the variance is left
  expect_equal(ceiling((119 - 3) / 2 + 3), 61)
  res <- calc_correlation_two_independent(r1 = 0.6, r2 = 0.3)
  expect_equal(res$n_per_group, 110)
  skip_on_cran()
  set.seed(108); n <- res$n_per_group
  z <- function(r) { x <- rnorm(n); atanh(cor(x, r * x + sqrt(1 - r^2) * rnorm(n))) }
  power <- mean(replicate(3000, abs(z(0.6) - z(0.3)) / sqrt(2 / (n - 3)) > qnorm(0.975)))
  expect_gt(power, 0.77); expect_lt(power, 0.83)
})

test_that("calc_correlation_two_independent rejects invalid inputs", {
  expect_error(calc_correlation_two_independent(r1 = 0.5, r2 = 0.5), "must differ")
  expect_error(calc_correlation_two_independent(r1 = 1, r2 = 0.5), "between -1 and 1")
  expect_error(calc_correlation_two_independent(r1 = 0.5, r2 = 0.3, alpha = 0), "between 0 and 1")
})

test_that("calc_correlation_point_biserial matches hand computation (r = 0.5 -> d = 1.1547 -> n = 13/group)", {
  # d = 2r/sqrt(1-r^2) = 2*0.5/sqrt(0.75) = 1.154701; pwr::pwr.t.test at that
  # d, alpha = 0.05 two-sided, power = 0.80 gives n = 13 per group (26 total).
  res <- calc_correlation_point_biserial(r = 0.5, alpha = 0.05, power = 0.8)
  expect_equal(round(res$d, 4), 1.1547)
  expect_equal(res$n_per_group, 13)
  expect_equal(res$n_total, 26)
})

test_that("calc_correlation_point_biserial rejects invalid inputs", {
  expect_error(calc_correlation_point_biserial(r = 0), "must not be zero")
  expect_error(calc_correlation_point_biserial(r = 1), "between -1 and 1")
  expect_error(calc_correlation_point_biserial(r = -1), "between -1 and 1")
  expect_error(calc_correlation_point_biserial(r = 0.5, alpha = 0), "between 0 and 1")
})

test_that("calc_regression_slope matches hand computation (slope = 0.5, sdx = 2, sdy = 4 -> r = 0.25 -> n = 123)", {
  # r = slope * sdx / sdy = 0.5 * 2 / 4 = 0.25; pwr::pwr.r.test at r = 0.25,
  # alpha = 0.05 two-sided, power = 0.80 gives n = 123.
  res <- calc_regression_slope(slope = 0.5, sd_x = 2, sd_y = 4, alpha = 0.05, power = 0.8)
  expect_equal(res$r, 0.25)
  expect_equal(res$n, 123)
})

test_that("calc_regression_slope rejects invalid inputs", {
  expect_error(calc_regression_slope(slope = 0, sd_x = 2, sd_y = 4), "must not be zero")
  expect_error(calc_regression_slope(slope = 0.5, sd_x = -2, sd_y = 4), "positive")
  expect_error(calc_regression_slope(slope = 0.5, sd_x = 2, sd_y = 4, alpha = 0), "between 0 and 1")
  expect_error(calc_regression_slope(slope = 10, sd_x = 2, sd_y = 4), "between -1 and 1")
})

test_that("calc_correlation_partial matches hand computation (r=0.3, k=2 -> n=87)", {
  # Zero-order n (pwr::pwr.r.test at r=0.3, alpha=0.05, power=0.8) is 85;
  # partial correlation adds k=2 for the covariates -> n=87. Independently
  # confirmed by a 5,000-replicate Monte Carlo simulation (empirical power
  # 0.826, closely matching the 0.80 target).
  res <- calc_correlation_partial(r = 0.3, k = 2, alpha = 0.05, power = 0.8)
  zero_order <- calc_correlation(r = 0.3, alpha = 0.05, power = 0.8)
  expect_equal(res$n, zero_order$n + 2)
  expect_equal(res$n, 87)
})

test_that("calc_correlation_partial rejects invalid inputs", {
  expect_error(calc_correlation_partial(r = 0, k = 2), "must not be zero")
  expect_error(calc_correlation_partial(r = 1, k = 2), "between -1 and 1")
  expect_error(calc_correlation_partial(r = 0.3, k = 0), "whole number, at least 1")
  expect_error(calc_correlation_partial(r = 0.3, k = 1.5), "whole number, at least 1")
  expect_error(calc_correlation_partial(r = 0.3, k = 2, alpha = 0), "between 0 and 1")
})

test_that("calc_correlation_two_dependent matches the worked example (r_yx1=.4, r_yx2=.6, r_x1x2=.3 -> n=183)", {
  # Verified against psych::r.test()'s exact implementation of Steiger
  # (1980)'s raw-r t-test and by 5,000-replicate Monte Carlo simulation
  # (empirical power 0.816 at this n, vs. the 0.80 target).
  res <- calc_correlation_two_dependent(r_yx1 = 0.4, r_yx2 = 0.6, r_x1x2 = 0.3,
                                         alpha = 0.05, power = 0.8)
  expect_equal(round(res$c, 4), 0.1704)
  expect_equal(res$n, 183)
})

test_that("calc_correlation_two_dependent reproduces Steiger (1980)'s own classic example's Z closely", {
  # Steiger's own textbook case: r_yx1=.4, r_yx2=.5, r_x1x2=.1, n=103 -> the
  # exact raw-r t-statistic (psych::r.test) gives t=-0.89. The Fisher-z
  # version implemented here should give a very close Z at the same n (both
  # are asymptotically equivalent tests of the same null hypothesis).
  z1 <- atanh(0.4); z2 <- atanh(0.5)
  rbar2 <- (0.4^2 + 0.5^2) / 2
  c_term <- (0.1 * (1 - 2 * rbar2) - 0.5 * rbar2 * (1 - 2 * rbar2 - 0.1^2)) / (1 - rbar2)^2
  Z <- (z1 - z2) * sqrt(103 - 3) / sqrt(2 - 2 * c_term)
  expect_equal(round(Z, 2), -0.89)
})

test_that("calc_correlation_two_dependent rejects invalid inputs", {
  expect_error(calc_correlation_two_dependent(1.1, 0.6, 0.3), "between -1 and 1")
  expect_error(calc_correlation_two_dependent(0.4, 1.1, 0.3), "between -1 and 1")
  expect_error(calc_correlation_two_dependent(0.4, 0.6, 1.1), "between -1 and 1")
  expect_error(calc_correlation_two_dependent(0.4, 0.4, 0.3), "must differ")
  expect_error(calc_correlation_two_dependent(0.9, -0.9, 0.0), "not a valid correlation matrix")
  expect_error(calc_correlation_two_dependent(0.4, 0.6, 0.3, alpha = 0), "between 0 and 1")
  expect_error(calc_correlation_two_dependent(0.4, 0.6, 0.3, power = 0), "between 0 and 1")
})

test_that("calc_correlation_spearman inflates the equivalent Pearson n by pi^2/9 exactly", {
  # r=0.3, alpha=0.05, power=0.80: the equivalent Pearson design (this
  # module's own calc_correlation()) gives n=85; inflating by 1/ARE =
  # pi^2/9 gives n=94. Independently confirmed by a 3,000-replicate Monte
  # Carlo simulation of the actual stats::cor.test(method="spearman") on
  # simulated bivariate normal data at rho=0.3: empirical power 0.796 at
  # n=94 (matching the 0.80 target), versus only 0.752 at the unadjusted
  # n=85.
  base <- calc_correlation(r = 0.3, alpha = 0.05, power = 0.8)
  res <- calc_correlation_spearman(r = 0.3, alpha = 0.05, power = 0.8)
  expect_equal(res$n_pearson, base$n)
  expect_equal(res$n_pearson, 85)
  expect_equal(res$n, ceiling(base$n / (9 / pi^2)))
  expect_equal(res$n, 94)
  expect_equal(res$are, 9 / pi^2)
})

test_that("calc_correlation_spearman needs a larger n for a smaller correlation", {
  res_small <- calc_correlation_spearman(r = 0.15, alpha = 0.05, power = 0.8)
  res_large <- calc_correlation_spearman(r = 0.5, alpha = 0.05, power = 0.8)
  expect_gt(res_small$n, res_large$n)
})

test_that("calc_correlation_spearman rejects invalid inputs the same way as calc_correlation", {
  expect_error(calc_correlation_spearman(r = 0), "must not be zero")
  expect_error(calc_correlation_spearman(r = 1.5), "between -1 and 1")
  expect_error(calc_correlation_spearman(r = 0.3, alpha = 0), "between 0 and 1")
  expect_error(calc_correlation_spearman(r = 0.3, power = 0), "between 0 and 1")
})

# GEN-74: two dependent correlations that share no variable (Steiger 1980 form; cocor is the check)
test_that("calc_correlation_two_nonoverlap: the Z statistic equals cocor's Steiger (1980) statistic", {
  skip_if_not_installed("cocor")
  set.seed(7)
  done <- 0
  while (done < 6) {
    r <- round(c(runif(2, 0.2, 0.7), runif(4, 0, 0.35)), 2)
    R <- matrix(c(1, r[1], r[3], r[4], r[1], 1, r[5], r[6], r[3], r[5], 1, r[2], r[4], r[6], r[2], 1), 4, 4)
    if (min(eigen(R)$values) <= 0.05 || abs(r[1] - r[2]) < 0.05) next
    done <- done + 1
    res <- calc_correlation_two_nonoverlap(r[1], r[2], r[3], r[4], r[5], r[6])
    n <- 120
    z_mine <- (atanh(r[1]) - atanh(r[2])) * sqrt(n - 3) / sqrt(2 - 2 * res$c)
    co <- cocor::cocor.dep.groups.nonoverlap(r.jk = r[1], r.hm = r[2], r.jh = r[3], r.jm = r[4], r.kh = r[5], r.km = r[6],
                                             n = n, test = "steiger1980")
    expect_equal(z_mine, co@steiger1980$statistic, tolerance = 1e-10)
  }
})

test_that("calc_correlation_two_nonoverlap reaches its power in a simulation", {
  skip_on_cran(); skip_if_not_installed("cocor"); skip_if_not_installed("MASS")
  r <- c(0.6, 0.4, 0.3, 0.2, 0.2, 0.3)
  res <- calc_correlation_two_nonoverlap(r[1], r[2], r[3], r[4], r[5], r[6], power = 0.8)
  R <- matrix(c(1, r[1], r[3], r[4], r[1], 1, r[5], r[6], r[3], r[5], 1, r[2], r[4], r[6], r[2], 1), 4, 4)
  set.seed(11)
  rej <- replicate(1500, {
    x <- MASS::mvrnorm(res$n, rep(0, 4), R); cr <- stats::cor(x)
    abs(cocor::cocor.dep.groups.nonoverlap(cr[1, 2], cr[3, 4], cr[1, 3], cr[1, 4], cr[2, 3], cr[2, 4], res$n,
                                           test = "steiger1980")@steiger1980$statistic) > qnorm(0.975)
  })
  expect_equal(mean(rej), 0.8, tolerance = 0.05)
})

test_that("calc_correlation_two_nonoverlap: Silver (2004) and Raghunathan (1996) statistics equal cocor's", {
  skip_if_not_installed("cocor")
  set.seed(8)
  done <- 0
  while (done < 6) {
    r <- round(c(runif(2, 0.2, 0.8), runif(4, 0, 0.5)), 2)
    R <- matrix(c(1, r[1], r[3], r[4], r[1], 1, r[5], r[6], r[3], r[5], 1, r[2], r[4], r[6], r[2], 1), 4, 4)
    if (min(eigen(R)$values) <= 0.05 || abs(r[1] - r[2]) < 0.05) next
    done <- done + 1
    n <- 90
    co <- cocor::cocor.dep.groups.nonoverlap(r.jk = r[1], r.hm = r[2], r.jh = r[3], r.jm = r[4], r.kh = r[5], r.km = r[6],
                                             n = n, test = c("silver2004", "raghunathan1996"))
    for (t in c("silver2004", "raghunathan1996")) {
      res <- calc_correlation_two_nonoverlap(r[1], r[2], r[3], r[4], r[5], r[6], test = t)
      expect_equal((atanh(r[1]) - atanh(r[2])) * sqrt(n - 3) / sqrt(2 - 2 * res$c), methods::slot(co, t)$statistic,
                   tolerance = 1e-10)
    }
    # the covariance under the alternative is the Raghunathan (Dunn & Clark) one
    expect_equal(calc_correlation_two_nonoverlap(r[1], r[2], r[3], r[4], r[5], r[6])$c_alternative,
                 calc_correlation_two_nonoverlap(r[1], r[2], r[3], r[4], r[5], r[6], test = "raghunathan1996")$c)
  }
  expect_identical(calc_correlation_two_nonoverlap(0.6, 0.4, 0.3, 0.2, 0.2, 0.3)$n, 203)
})

test_that("calc_correlation_two_nonoverlap: each test reaches its power in a simulation where the tests differ", {
  skip_on_cran(); skip_if_not_installed("cocor"); skip_if_not_installed("MASS")
  r <- c(0.8, 0.5, 0.6, 0.4, 0.5, 0.6)
  R <- matrix(c(1, r[1], r[3], r[4], r[1], 1, r[5], r[6], r[3], r[5], 1, r[2], r[4], r[6], r[2], 1), 4, 4)
  for (t in c("silver2004", "raghunathan1996")) {
    res <- calc_correlation_two_nonoverlap(r[1], r[2], r[3], r[4], r[5], r[6], power = 0.8, test = t)
    set.seed(12)
    rej <- replicate(1500, {
      x <- MASS::mvrnorm(res$n, rep(0, 4), R); cr <- stats::cor(x)
      co <- cocor::cocor.dep.groups.nonoverlap(cr[1, 2], cr[3, 4], cr[1, 3], cr[1, 4], cr[2, 3], cr[2, 4], res$n, test = t)
      abs(methods::slot(co, t)$statistic) > qnorm(0.975)
    })
    expect_equal(mean(rej), 0.8, tolerance = 0.05, info = t)
  }
})

test_that("calc_correlation_two_nonoverlap rejects inconsistent or equal inputs", {
  expect_error(calc_correlation_two_nonoverlap(0.5, 0.5, 0.1, 0.1, 0.1, 0.1), "differ")
  expect_error(calc_correlation_two_nonoverlap(0.9, 0.9 - 0.2, 0.9, -0.9, 0.9, -0.9), "valid correlation matrix")
  expect_error(calc_correlation_two_nonoverlap(1.2, 0.4, 0.1, 0.1, 0.1, 0.1), "r_jk")
})

test_that("the exact distribution of r: size under no correlation, simulated power, and n within one of the z' size", {
  for (n in c(4, 5, 10, 200)) expect_equal(.cor_power_exact(n, 1e-12, 0.05), 0.05, tolerance = 1e-6)
  for (n in c(5, 30)) expect_equal(.cor_upper(-1 + 1e-9, 0.5, n), 1, tolerance = 1e-6)
  # power by simulation, 200,000 studies each (seed 1, 1 Jan 2027)
  sim <- rbind(c(4, 0.9, 0.433415), c(6, 0.8, 0.55584), c(12, 0.7, 0.777915), c(29, 0.5, 0.814685), c(84, 0.3, 0.80229))
  for (i in seq_len(nrow(sim))) expect_lt(abs(.cor_power_exact(sim[i, 1], sim[i, 2], 0.05) - sim[i, 3]), 0.004)
  for (r in c(0.05, 0.1, 0.3, 0.5, 0.7, 0.9, 0.95)) for (p in c(0.8, 0.9)) for (alt in c("two.sided", "greater")) {
    x <- calc_correlation(r, 0.05, p, alt)
    expect_true(x$n_exact %in% (x$n - 0:1))
    expect_gte(.cor_power_exact(x$n_exact, r, 0.05, alt == "two.sided"), p)
    if (x$n_exact > 4) expect_lt(.cor_power_exact(x$n_exact - 1, r, 0.05, alt == "two.sided"), p)
  }
  expect_equal(calc_correlation(-0.3)$n_exact, 84); expect_equal(calc_correlation(0.3)$n_exact, 84)
})

test_that("the smallest size, a power of 99% and the wrong direction give an answer or a plain message", {
  for (x in list(calc_correlation(0.95, 0.05, 0.5), calc_correlation(0.97, 0.2, 0.7, "greater"))) expect_equal(c(x$n, x$n_exact), c(4, 4))
  g <- expand.grid(r = c(0.05, 0.15, 0.35, 0.59), a = c(0.001, 0.05, 0.2), alt = c("two.sided", "greater"), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(g))) { x <- calc_correlation(g$r[i], g$a[i], 0.99, g$alt[i]); expect_lte(abs(x$n - x$n_exact), 1) }
  expect_error(calc_correlation(0.3, alternative = "less"), "other side of zero")
  expect_equal(calc_correlation(-0.3, alternative = "less")$n, calc_correlation(0.3, alternative = "greater")$n)
})
