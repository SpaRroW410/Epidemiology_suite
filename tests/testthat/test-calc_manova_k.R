# One-way MANOVA, k groups (GEN-73): the O'Brien-Shieh noncentral F approximation, checked on its exact special cases and by
# simulation of the MANOVA test.

ex_means <- rbind(c(0, 0, 0), c(0.3, 0.2, 0.1), c(0.5, 0.1, 0.4), c(0.1, 0.4, 0.2))

test_that("one outcome: the one-way ANOVA F test exactly", {
  mm <- matrix(c(0, 0.3, 0.5, 0.2), ncol = 1)
  f <- sqrt(mean((mm - mean(mm))^2))
  for (t in c("pillai", "wilks", "hotelling_lawley")) {
    x <- calc_manova_k_groups(mm, sd = 1, test = t)
    expect_equal(x$n_per_group, ceiling(pwr::pwr.anova.test(k = 4, f = f, power = 0.8)$n), info = t)
    expect_equal(x$achieved_power, pwr::pwr.anova.test(k = 4, f = f, n = x$n_per_group)$power, tolerance = 1e-10, info = t)
  }
})

test_that("two groups: Hotelling's T-squared exactly, for all three statistics", {
  m2 <- ex_means[1:2, ]
  s <- matrix(0.4, 3, 3); diag(s) <- 1
  d2 <- drop(t(m2[2, ]) %*% solve(s) %*% m2[2, ])
  h <- calc_manova_hotelling(3, d2)
  for (t in c("pillai", "wilks", "hotelling_lawley")) {
    x <- calc_manova_k_groups(m2, sd = 1, rho = 0.4, test = t)
    expect_equal(x$n_per_group, h$n_per_group, info = t)
    expect_equal(x$achieved_power, h$achieved_power, tolerance = 1e-10, info = t)
  }
})

test_that("sd and rho build the same covariance as sigma, and the result does not depend on the units", {
  s <- matrix(0.4, 3, 3); diag(s) <- 1
  s2 <- s * outer(c(1, 2, 3), c(1, 2, 3))
  a <- calc_manova_k_groups(ex_means, sd = 1, rho = 0.4)
  b <- calc_manova_k_groups(ex_means, sigma = s)
  c2 <- calc_manova_k_groups(sweep(ex_means, 2, c(1, 2, 3), `*`), sd = c(1, 2, 3), rho = 0.4)
  expect_equal(a$n_per_group, b$n_per_group)
  expect_equal(a$achieved_power, c2$achieved_power, tolerance = 1e-10)
  expect_equal(a$n_per_group, 48)
  expect_equal(length(a$eigenvalues), 3)
  # the minimum n meets the target and one fewer does not
  expect_gte(a$achieved_power, 0.8)
  expect_lt(.manova_k_power(a$eigenvalues, 3, 4, 47, "pillai", 0.05)$power, 0.8)
})

test_that("k groups: the power agrees with simulations of the MANOVA test", {
  skip_on_cran()
  set.seed(20261211)
  # Pillai's trace from the hypothesis and error matrices of each simulated data set, and its F approximation
  sim <- function(m, s, n, reps = 3000) {
    k <- nrow(m); p <- ncol(m); l <- chol(s); g <- rep(seq_len(k), each = n); N <- n * k; q <- k - 1; sm <- min(p, q)
    res <- replicate(reps, {
      y <- m[g, , drop = FALSE] + matrix(rnorm(N * p), ncol = p) %*% l
      gm <- rowsum(y, g) / n
      e <- crossprod(y - gm[g, , drop = FALSE])
      h <- n * crossprod(sweep(gm, 2, colMeans(y)))
      ev <- Re(eigen(solve(e, h), only.values = TRUE)$values)[seq_len(sm)]
      v <- sum(ev / (1 + ev))
      fp <-(v / (sm - v)) * (sm * (N - k - p + sm)) / (p * q)
      fp > qf(0.95, p * q, sm * (N - k - p + sm))
    })
    mean(res)
  }
  s <- matrix(0.4, 3, 3); diag(s) <- 1
  x <- calc_manova_k_groups(ex_means, sd = 1, rho = 0.4)
  expect_lt(abs(sim(ex_means, s, x$n_per_group) - x$achieved_power), 0.03)
  m5 <- rbind(c(0, 0, 0, 0, 0), c(0.4, 0.3, 0, 0, 0.2), c(0.1, 0, 0.5, 0.3, 0))
  for (n in c(20, 40)) {
    expect_lt(abs(sim(m5, diag(5), n) - .manova_k_power(calc_manova_k_groups(m5)$eigenvalues, 5, 3, n, "pillai", 0.05)$power), 0.03,
              label = paste("five outcomes, n =", n))
  }
})

test_that("k groups: input checks", {
  expect_error(calc_manova_k_groups(matrix(1:3, 1)), "two rows")
  expect_error(calc_manova_k_groups(ex_means, sd = c(1, 2)), "sd must")
  expect_error(calc_manova_k_groups(ex_means, rho = -0.6), "rho")
  expect_error(calc_manova_k_groups(matrix(0, 3, 2)), "all equal")
  expect_error(calc_manova_k_groups(ex_means, sigma = diag(2)), "3 x 3")
  expect_error(calc_manova_k_groups(ex_means, sigma = matrix(1, 3, 3)), "positive definite")
})

test_that("unequal group sizes: exact for one outcome (ANOVA) and two groups (Hotelling's T-squared)", {
  mu <- c(0, 0.3, 0.6)
  x <- calc_manova_k_groups(matrix(mu), sd = 1, allocation = c(1, 2, 3))
  ni <- x$n_per_group; N <- sum(ni)
  expect_equal(ni, c(33, 65, 97))
  ncp <- sum(ni * (mu - sum(ni * mu) / N)^2)
  expect_equal(x$achieved_power, pf(qf(0.95, 2, N - 3), 2, N - 3, ncp, lower.tail = FALSE), tolerance = 1e-10)
  # the achieved power is just above the target
  expect_lt(calc_manova_k_groups(matrix(mu), sd = 1, allocation = c(1, 2, 3), power = 0.8)$achieved_power - 0.8, 0.01)
  S <- matrix(c(1, 0.5, 0.5, 1), 2); d <- c(0.4, 0.2)
  y <- calc_manova_k_groups(rbind(c(0, 0), d), sigma = S, allocation = c(1, 3))
  n1 <- y$n_per_group[1]; n2 <- y$n_per_group[2]; N <- n1 + n2
  expect_equal(c(n1, n2), c(82, 244))
  ncp <- n1 * n2 / N * drop(t(d) %*% solve(S, d))
  expect_equal(y$achieved_power, pf(qf(0.95, 2, N - 3), 2, N - 3, ncp, lower.tail = FALSE), tolerance = 1e-10)
  for (test in c("wilks", "hotelling_lawley"))   # all three statistics are exact with two groups
    expect_equal(calc_manova_k_groups(rbind(c(0, 0), d), sigma = S, allocation = c(1, 3), test = test)$n_per_group, c(82, 244))
})

test_that("unequal group sizes: equal allocation is the usual design, and checks", {
  m <- rbind(c(0, 0, 0), c(0.3, 0.2, 0.1), c(0.5, 0.1, 0.4), c(0.1, 0.4, 0.2))
  expect_equal(calc_manova_k_groups(m, rho = 0.4, allocation = c(2, 2, 2, 2))$n_per_group, calc_manova_k_groups(m, rho = 0.4)$n_per_group)
  x <- calc_manova_k_groups(m, rho = 0.4, allocation = c(2, 1, 1, 1))
  expect_equal(x$n_per_group, c(81, 41, 41, 41))
  expect_gte(x$achieved_power, 0.8)
  expect_error(calc_manova_k_groups(m, allocation = c(1, 2)), "allocation")
  expect_error(calc_manova_k_groups(m, allocation = c(1, 2, 0, 1)), "allocation")
})
