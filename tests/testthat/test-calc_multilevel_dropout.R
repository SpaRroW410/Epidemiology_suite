# Multilevel models with dropout (GEN-70). References from powerlmm 0.4.0 (get_power(), matrix calculation), run 10 Dec 2026.

dm <- c(0, 0.05, 0.1, 0.15, 0.2, 0.2, 0.25, 0.3, 0.3, 0.35, 0.4)
se_two_level <- function(n2, times, dropout, dropout_b, icc, cor, var_ratio, sigma) {
  u1 <- sqrt(var_ratio * sigma^2); u0sq <- sigma^2 * icc / (1 - icc)
  G <- matrix(c(u0sq, cor * sqrt(u0sq) * u1, cor * sqrt(u0sq) * u1, u1^2), 2)
  sqrt(sum(vapply(list(dropout, dropout_b), function(d) solve(.ml_info_per_subject(times, 1 - d, G, sigma^2))[2, 2], 0)) / n2)
}

test_that("two levels: the standard error equals powerlmm's matrix calculation", {
  tt <- seq(0, 10, length.out = 11)
  ref <- list(c(0.5, 0, 0.2797300187), c(0.3, -0.5, 0.2744327680), c(0.7, 0.4, 0.2788042785))
  for (rf in ref) expect_equal(se_two_level(100, tt, dm, dm, rf[1], rf[2], 0.02, 10), rf[3], tolerance = 1e-9)
  # a different dropout in each arm (powerlmm per_treatment()): 0.6943284979
  expect_equal(se_two_level(60, seq(0, 5, length.out = 6), c(0, .1, .2, .3, .4, .5), c(0, 0, .1, .1, .2, .2), 0.4, 0, 0.05, 10),
               0.6943284979, tolerance = 1e-9)
})

test_that("two levels: sizes, and no dropout gives the closed form", {
  base <- calc_multilevel_two_level(11, 10, 0.02, -0.9, 10)
  none <- calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = rep(0, 11), icc_pre_subject = 0.2, cor_subject = 0.5)
  expect_equal(none$n_per_arm, base$n_per_arm)
  expect_equal(none$n_per_arm_no_dropout, base$n_per_arm)
  x <- calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = multilevel_dropout_weibull(11, 0.3, 2))
  expect_equal(x$n_per_arm, 6579)          # powerlmm get_power() at 6,579 per arm: 0.800028
  expect_equal(x$n_per_arm_no_dropout, 5639)
  expect_gte(x$achieved_power, 0.8)
  # more dropout, more subjects; the baseline ICC matters once subjects drop out
  y <- calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = multilevel_dropout_weibull(11, 0.5, 2))
  expect_gt(y$n_per_arm, x$n_per_arm)
  z <- calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = multilevel_dropout_weibull(11, 0.3, 2), icc_pre_subject = 0.8)
  expect_false(z$n_per_arm == x$n_per_arm)
})

test_that("the Weibull dropout curve equals powerlmm's dropout_weibull()", {
  expect_equal(multilevel_dropout_weibull(11, 0.3, 0.5),
               c(0, 0.1066622, 0.1474385, 0.1774606, 0.2019476, 0.2229163, 0.2413989, 0.2580071, 0.2731388, 0.2870697, 0.3),
               tolerance = 1e-6)
  expect_equal(multilevel_dropout_weibull(11, 0.3, 2)[c(5, 9)], c(0.055470152, 0.204092228), tolerance = 1e-8)
})

test_that("three levels: no dropout gives the closed form; with dropout, close below powerlmm's randomly spread clusters", {
  base <- calc_multilevel_three_level(11, 10, 10, 0.02, 0.1, -0.9, 10)
  none <- calc_multilevel_three_level(11, 10, 10, 0.02, 0.1, -0.9, 10, dropout = rep(0, 11))
  expect_equal(none$n_clusters_per_arm, base$n_clusters_per_arm)
  x <- calc_multilevel_three_level(11, 10, 10, 0.02, 0.1, -0.9, 10, dropout = multilevel_dropout_weibull(11, 0.3, 2))
  expect_equal(x$n_clusters_per_arm, 1004)   # powerlmm at 1,004 clusters per arm: power 0.799
  expect_equal(x$n_clusters_per_arm_no_dropout, 914)
  # standard error at n2 = 10, n3 = 10 (icc_pre_subject 0.5, icc_pre_cluster 0.1, icc_slope 0.1): powerlmm over 8 random
  # assignments of the dropouts 0.336781 to 0.337536 (mean 0.337118)
  u1 <- sqrt(2 * 0.9); v1sq <- 2 * 0.1; u0sq <- 100 / 0.5 * 0.4
  M <- .ml_info_per_subject(seq(0, 10, length.out = 11), 1 - dm, diag(c(u0sq, u1^2)), 100)
  se <- sqrt(2 * (solve(10 * M)[2, 2] + v1sq) / 10)
  expect_equal(se, 0.336317, tolerance = 2e-6)
  expect_lt(abs(se / 0.337118 - 1), 0.01)
})

test_that("two levels: simulated with lme4::lmer(), the standard error and the estimate", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  times <- seq(0, 5, length.out = 6); d <- multilevel_dropout_weibull(6, 0.35, 0.8); ret <- 1 - d
  G <- matrix(c(100, -0.3 * 10 * sqrt(5), -0.3 * 10 * sqrt(5), 5), 2); L <- chol(G)
  n <- 120; plast <- ret - c(ret[-1], 0)
  set.seed(9)
  r <- t(replicate(150, {
    N <- 2 * n; arm <- rep(0:1, each = n); b <- matrix(rnorm(N * 2), N) %*% L; last <- sample(6, N, TRUE, plast)
    dd <- data.frame(id = rep(seq_len(N), each = 6), t = rep(times, N), arm = rep(arm, each = 6))
    dd$y <- b[dd$id, 1] + (b[dd$id, 2] - 1.2 * dd$arm) * dd$t + rnorm(nrow(dd), 0, 10)
    dd <- dd[dd$t <= times[last[dd$id]], ]
    f <- suppressMessages(suppressWarnings(lme4::lmer(y ~ t * arm + (t | id), data = dd)))
    coef(summary(f))["t:arm", 1:2]
  }))
  pred <- sqrt(2 * solve(.ml_info_per_subject(times, ret, G, 100))[2, 2] / n)
  expect_lt(abs(mean(r[, 2]) / pred - 1), 0.02)     # lmer's own standard error
  expect_lt(abs(sd(r[, 1]) / pred - 1), 0.15)       # SE of an SD from 150 fits: about 6%
  expect_lt(abs(mean(r[, 1]) + 1.2), 3 * pred / sqrt(150))
})

test_that("multilevel dropout: input checks", {
  expect_error(calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = c(0.1, rep(0.2, 10))), "0 at the first")
  expect_error(calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = rep(0, 10)), "11 occasions")
  expect_error(calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = c(0, 0.3, 0.2, rep(0.3, 8))), "cumulative")
  expect_error(calc_multilevel_two_level(11, 10, 0.02, -0.9, 10, dropout = rep(0, 11), icc_pre_subject = 1), "icc_pre_subject")
  expect_error(calc_multilevel_three_level(11, 10, 10, 0.02, 0.1, -0.9, 10, dropout = rep(0, 11), icc_pre_subject = 0.2,
                                           icc_pre_cluster = 0.3), "icc_pre_cluster")
  expect_error(multilevel_dropout_weibull(11, 1, 2), "proportion")
})

test_that("three-level, unequal cluster sizes: equals powerlmm's unequal_clusters()", {
  # powerlmm 0.4.0 get_power(study_parameters(n1 = 11, n2 = unequal_clusters(rep(sizes, length.out = n3)), T_end = 10,
  # icc_pre_subject = 0.5, var_ratio = 0.02, effect_size = -2.7, sigma_error = 10, ...))$power, 10 Dec 2026
  x <- calc_multilevel_three_level(11, c(5, 10, 15, 20, 30), 10, 0.02, 0.1, delta = -2.7, icc_pre_cluster = 0.1)
  expect_equal(x$n_clusters_per_arm, 88)              # powerlmm: 87 clusters give 0.79781000
  expect_equal(x$achieved_power, 0.80258835, tolerance = 1e-7)
  expect_equal(x$n_total_subjects, 2780)
  expect_equal(x$n_clusters_per_arm_equal, calc_multilevel_three_level(11, 16, 10, 0.02, 0.1, delta = -2.7)$n_clusters_per_arm)
  y <- calc_multilevel_three_level(11, c(2, 40), 10, 0.02, 0.2, delta = -2.7, icc_pre_cluster = 0.2, cor_cluster = 0.5,
                                   cor_subject = -0.3)
  expect_equal(y$n_clusters_per_arm, 146)
  expect_equal(y$achieved_power, 0.80043050, tolerance = 1e-7)
  # the same sizes given twice are equal clusters
  expect_equal(calc_multilevel_three_level(11, c(10, 10), 10, 0.02, 0.1, delta = -2.7)$n_clusters_per_arm,
               calc_multilevel_three_level(11, 10, 10, 0.02, 0.1, delta = -2.7)$n_clusters_per_arm)
  # dropout and unequal sizes together: more clusters than either alone
  z <- calc_multilevel_three_level(11, c(5, 10, 15, 20, 30), 10, 0.02, 0.1, delta = -2.7, icc_pre_cluster = 0.1,
                                   dropout = multilevel_dropout_weibull(11, 0.3, 1))
  expect_equal(z$n_clusters_per_arm_no_dropout, 88)
  expect_gt(z$n_clusters_per_arm, 88)
  expect_gt(z$achieved_power, 0.8)
  expect_error(calc_multilevel_three_level(11, c(5, -1), 10, 0.02, 0.1, delta = -2.7), "n2")
  expect_error(calc_multilevel_three_level(11, c(5, 10), 10, 0.02, 0.1, delta = -2.7, cor_cluster = 2), "cor_cluster")
})

test_that("three-level, unequal cluster sizes: the per-cluster information matches the full model covariance", {
  # one cluster of size m, no dropout: the GLS information on (intercept, slope) from the full covariance of its m * n1 values
  times <- seq(0, 10, length.out = 5); m <- 3
  G <- diag(c(80, 1.5)); G3 <- matrix(c(20, 1, 1, 0.3), 2); s2 <- 100
  X <- cbind(1, times); Xc <- do.call(rbind, rep(list(X), m))
  V <- kronecker(diag(m), X %*% G %*% t(X) + diag(s2, 5)) + Xc %*% G3 %*% t(Xc)
  full <- crossprod(Xc, solve(V, Xc))
  M <- .ml_info_per_subject(times, rep(1, 5), G, s2)
  expect_equal(solve(solve(m * M) + G3), unname(full), tolerance = 1e-10)
})
