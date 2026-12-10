holm_power_at <- function(d, rho, n, alpha, target, method = "holm", nsim = 20000, seed = 1) {
  draws <- .holm_draws(length(d), rho, nsim, seed)
  ts <- .holm_t_stats(draws, n, d, rho)
  .holm_power(.holm_reject(2 * stats::pt(-abs(ts$t), ts$df), alpha, method), target)
}
t_power <- function(d, n, alpha) pwr::pwr.t.test(n = n, d = d, sig.level = alpha)$power

test_that("Holm with one endpoint is the two-sample t-test", {
  expect_lt(abs(holm_power_at(0.5, 0, 64, 0.05, "all") - t_power(0.5, 64, 0.05)), 0.01)
  r <- calc_multiplicity_holm(0.5, m = 1)
  expect_lte(abs(r$n_per_group - calc_means_2s_indep(mu1 = 0, mu2 = 0.5, sd = 1)$n_per_group), 1)
})

test_that("Holm powers equal their closed forms for uncorrelated endpoints", {
  pa <- t_power(0.4, 80, 0.05)
  pa2 <- t_power(0.4, 80, 0.025)
  # at least one: the smaller p-value passes alpha / 2
  expect_lt(abs(holm_power_at(c(0.4, 0.4), 0, 80, 0.05, "any") - (1 - (1 - pa2)^2)), 0.01)
  # both: both pass alpha, and not both fall between alpha / 2 and alpha
  expect_lt(abs(holm_power_at(c(0.4, 0.4), 0, 80, 0.05, "all") - (pa^2 - (pa - pa2)^2)), 0.01)
})

test_that("Holm's power to reject both correlated endpoints matches the bivariate normal", {
  n <- 400; d <- c(0.2, 0.25); rho <- 0.5
  mu <- d * sqrt(n / 2)
  S <- matrix(c(1, rho, rho, 1), 2)
  c1 <- stats::qnorm(0.975); c2 <- stats::qnorm(1 - 0.025 / 2)
  both_beyond <- function(lo, hi) {
    s <- 0
    for (s1 in c(-1, 1)) for (s2 in c(-1, 1)) {
      l <- c(if (s1 > 0) lo[1] else -hi[1], if (s2 > 0) lo[2] else -hi[2])
      u <- c(if (s1 > 0) hi[1] else -lo[1], if (s2 > 0) hi[2] else -lo[2])
      s <- s + mvtnorm::pmvnorm(l, u, mean = mu, sigma = S)[1]
    }
    s
  }
  exact <- both_beyond(c(c1, c1), c(Inf, Inf)) - both_beyond(c(c1, c1), c(c2, c2))
  expect_lt(abs(holm_power_at(d, rho, n, 0.05, "all") - exact), 0.01)
})

test_that("Holm keeps the family-wise error rate with no true effects", {
  fwer <- holm_power_at(rep(0, 3), 0.5, 50, 0.05, "any", nsim = 20000)
  expect_lt(fwer, 0.05 + 0.005)
})

test_that("calc_multiplicity_holm: Holm never needs more than Bonferroni, and the same for 'any'", {
  all <- calc_multiplicity_holm(c(0.4, 0.5, 0.5), rho = 0.3, target = "all")
  each <- calc_multiplicity_holm(c(0.4, 0.5, 0.5), rho = 0.3, target = "each")
  any <- calc_multiplicity_holm(c(0.4, 0.5, 0.5), rho = 0.3, target = "any")
  expect_equal(c(all$n_per_group, all$n_bonferroni), c(113, 143))
  expect_equal(c(each$n_per_group, each$n_bonferroni), c(104, 132))
  expect_equal(any$n_per_group, any$n_bonferroni)
  expect_gte(all$achieved_power, 0.8)
  expect_gte(min(each$marginal_power), 0.8)
  expect_equal(all$n_total, 2 * all$n_per_group)
  expect_length(all$marginal_power, 3)
})

test_that("calc_multiplicity_holm rejects invalid inputs", {
  expect_error(calc_multiplicity_holm(0), "positive")
  expect_error(calc_multiplicity_holm(c(0.3, 0.4), m = 3), "one value or m values")
  expect_error(calc_multiplicity_holm(0.3, m = 11), "1 to 10")
  expect_error(calc_multiplicity_holm(0.3, m = 3, rho = -0.6), "rho")
  expect_error(calc_multiplicity_holm(0.3, m = 2, rho = 1), "rho")
  expect_error(calc_multiplicity_holm(0.3, m = 2, nsim = 10), "nsim")
})
