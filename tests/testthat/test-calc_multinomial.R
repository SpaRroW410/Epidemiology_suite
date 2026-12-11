test_that("binary predictor: the noncentrality is the G-squared of the expected 2 x K table", {
  x <- calc_multinomial_logistic(c(0.5, 0.3, 0.2), c(1.5, 2), "binary")
  expect_equal(x$n, 484)
  expect_equal(c(x$n_group_1, x$n_group_2), c(242, 242))
  expect_equal(x$ncp_per_subject, 0.0199685747, tolerance = 1e-8)   # nnet::multinom() on the expected counts, 10 Dec 2026
  expect_equal(x$p_second, c(0.5, 0.45, 0.4) / 1.35)
  # the same from a Poisson log-linear model (equivalent to the multinomial logit) fitted to expected counts
  n <- 1000; tab <- rbind(0.5 * c(0.5, 0.3, 0.2), 0.5 * x$p_second) * n
  d <- data.frame(y = c(tab), g = factor(rep(1:2, 3)), cat = factor(rep(1:3, each = 2)))
  g2 <- suppressWarnings(deviance(glm(y ~ g + cat, poisson, d)) - deviance(glm(y ~ g * cat, poisson, d)))
  expect_equal(g2 / n, x$ncp_per_subject, tolerance = 1e-8)
  # the Pearson chi-square test of the same table needs about the same (pwr::pwr.chisq.test: 484.82)
  E <- outer(rowSums(tab), colSums(tab)) / n
  w <- sqrt(sum((tab - E)^2 / E) / n)
  expect_equal(pwr::pwr.chisq.test(w = w, df = 2, power = 0.8)$N, 484.82, tolerance = 1e-4)
  expect_gte(x$achieved_power, 0.8)
})

test_that("unequal groups and four categories", {
  x <- calc_multinomial_logistic(c(0.4, 0.3, 0.2, 0.1), c(1, 1.4, 2.5), "binary", fraction = 0.3)
  pc <- c(0.4, 0.3 * 1, 0.2 * 1.4, 0.1 * 2.5); pc <- pc / sum(pc)
  P <- rbind(c(0.4, 0.3, 0.2, 0.1), pc); w <- c(0.7, 0.3); pbar <- colSums(P * w)
  lam <- 2 * sum(w * rowSums(P * log(sweep(P, 2, pbar, "/"))))
  expect_equal(x$ncp_per_subject, lam)
  expect_equal(x$df, 3)
  crit <- qchisq(0.95, 3)
  n0 <- uniroot(function(n) pchisq(crit, 3, n * lam, lower.tail = FALSE) - 0.8, c(10, 1e5), tol = 1e-10)$root
  expect_equal(c(x$n_group_1, x$n_group_2), c(ceiling(0.7 * ceiling(n0)), ceiling(0.3 * ceiling(n0))))
})

test_that("continuous predictor: quadrature, and a fine grid of the normal distribution", {
  y <- calc_multinomial_logistic(c(0.5, 0.3, 0.2), c(1.3, 0.7), "continuous")
  expect_equal(y$n, 218)
  # an exemplary data set on 20,000 normal quantiles: within the grid's error
  xs <- qnorm(ppoints(20000)); P <- .mnl_probs(c(0.5, 0.3, 0.2), c(1.3, 0.7), xs); pbar <- colMeans(P)
  lam <- 2 * mean(rowSums(P * log(sweep(P, 2, pbar, "/"))))
  expect_equal(y$ncp_per_subject, lam, tolerance = 1e-4)
  # the Poisson log-linear fit at the quadrature nodes gives the same noncentrality (the MLE of the null model is the mix)
  gh <- .gh_normal(); Pq <- .mnl_probs(c(0.5, 0.3, 0.2), c(1.3, 0.7), gh$x)
  d <- data.frame(y = c(Pq * gh$w) * 1e4, node = factor(rep(seq_along(gh$x), 3)), x = rep(gh$x, 3), cat = factor(rep(1:3, each = length(gh$x))))
  g2 <- suppressWarnings(deviance(glm(y ~ node + cat, poisson, d)) - deviance(glm(y ~ node + cat + cat:x, poisson, d)))
  expect_equal(g2 / 1e4, y$ncp_per_subject, tolerance = 1e-6)
  # the marginal mix
  expect_equal(sum(y$p_marginal), 1)
  # equal odds ratios for all categories still change the mix (category 1 against the rest)
  expect_gt(calc_multinomial_logistic(c(0.4, 0.3, 0.3), c(2, 2), "continuous")$ncp_per_subject, 0)
})

test_that("Gauss-Hermite rule integrates normal moments", {
  gh <- .gh_normal()
  expect_equal(sum(gh$w), 1)
  expect_equal(sum(gh$w * gh$x^2), 1)
  expect_equal(sum(gh$w * gh$x^4), 3)
  expect_equal(sum(gh$w * exp(gh$x)), exp(0.5))
})

test_that("simulation of nnet::multinom() (recorded) and input checks", {
  # 3,000 simulated studies per setting, likelihood-ratio test of multinom(y ~ x) against multinom(y ~ 1), 10 Dec 2026:
  # binary, K = 3, n = 484: power 0.818 (SE 0.007), type I 0.053; continuous, K = 3, n = 218: power 0.813, type I 0.046;
  # binary, K = 4, 30% in group 2, n = 493: 0.792, type I 0.050; continuous, K = 4, n = 216: 0.807, type I 0.049
  expect_error(calc_multinomial_logistic(c(0.5, 0.5), 2), "at least 3")
  expect_error(calc_multinomial_logistic(c(0.5, 0.3, 0.3), c(1, 2)), "add up")
  expect_error(calc_multinomial_logistic(c(0.5, 0.3, 0.2), 2), "odds ratio")
  expect_error(calc_multinomial_logistic(c(0.5, 0.3, 0.2), c(1, 1)), "differ")
  expect_error(calc_multinomial_logistic(c(0.5, 0.3, 0.2), c(1, -1)), "positive")
})
