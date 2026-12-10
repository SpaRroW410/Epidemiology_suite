# MMRM with any correlation and missing-data pattern (GEN-71). References from longpower::power.mmrm() 1.0.27, run 10 Dec 2026.

ra <- c(1, 0.76, 0.63, 0.52); rb <- c(1, 0.87, 0.81, 0.78)

test_that("monotone dropout reproduces longpower::power.mmrm() for any correlation", {
  Rk <- matrix(c(1, .5, .3, .2, .5, 1, .55, .35, .3, .55, 1, .6, .2, .35, .6, 1), 4)
  ref <- list(list(R = toeplitz(c(1, 0.6, 0.5, 0.4)), n = c(35.487952, 41.989911)),
              list(R = 0.6^abs(outer(1:4, 1:4, "-")), n = c(36.923068, 43.687964)),
              list(R = matrix(0.3, 4, 4) + diag(0.7, 4), n = c(37.576847, 44.461525)),
              list(R = Rk, n = c(36.986557, 43.763084)))
  for (rf in ref) {
    x <- calc_mmrm_patterns(0.9, rf$R, 1, ra = ra, rb = rb, lambda = sqrt(1.25 / 1.75), power = 0.904)
    expect_equal(c(x$n1, x$n2), ceiling(rf$n))
    # the unrounded sizes, from the inflation factors
    zz <- (qnorm(0.975) + qnorm(0.904))^2 / 0.81
    expect_equal((x$inflation_1 + sqrt(1.25 / 1.75) * x$inflation_2) * zz, rf$n[1], tolerance = 1e-7)
  }
  # one-sided, sigma 2, lambda 2, retention in arm 1 only: 126.453315 and 63.226658
  x <- calc_mmrm_patterns(1, Rk, 2, ra = c(1, .9, .8, .7), lambda = 2, alpha = 0.025, alternative = "one.sided")
  expect_equal(c(x$n1, x$n2), c(127, 64))
})

test_that("AR(1) equals the closed form of calc_mmrm_ar1(), and the same data given as patterns give the same answer", {
  a <- calc_mmrm_ar1(rho = 0.6, ra = ra, rb = rb, sigma = 1, lambda = sqrt(1.25 / 1.75), delta = 0.9, power = 0.904)
  b <- calc_mmrm_patterns(0.9, mmrm_correlation(4, "ar1", 0.6), 1, ra = ra, rb = rb, lambda = sqrt(1.25 / 1.75), power = 0.904)
  expect_equal(c(a$n1, a$n2), c(b$n1, b$n2))
  pat <- rbind(c(1, 0, 0, 0), c(1, 1, 0, 0), c(1, 1, 1, 0), c(1, 1, 1, 1))
  pa <- ra - c(ra[-1], 0); pb <- rb - c(rb[-1], 0)
  d <- calc_mmrm_patterns(0.9, mmrm_correlation(4, "ar1", 0.6), 1, patterns = pat, pa = pa, pb = pb, lambda = sqrt(1.25 / 1.75), power = 0.904)
  expect_equal(c(d$inflation_1, d$inflation_2), c(b$inflation_1, b$inflation_2), tolerance = 1e-12)
})

test_that("complete data: no inflation, and the two-sample formula", {
  x <- calc_mmrm_patterns(0.5, mmrm_correlation(3, "cs", 0.4), 1, ra = c(1, 1, 1))
  expect_equal(c(x$inflation_1, x$inflation_2), c(1, 1))
  expect_equal(x$n1, ceiling(2 * (qnorm(0.975) + qnorm(0.8))^2 / 0.25))
  expect_equal(x$n_total, x$n_total_complete)
  # SD per visit: only the last visit's SD matters for the last-visit contrast with complete data
  y <- calc_mmrm_patterns(0.5, mmrm_correlation(3, "cs", 0.4), c(3, 2, 1), ra = c(1, 1, 1))
  expect_equal(y$n1, x$n1)
  # never-measured subjects count fully against the size
  z <- calc_mmrm_patterns(0.5, mmrm_correlation(3, "cs", 0.4), 1, patterns = rbind(c(1, 1, 1), c(0, 0, 0)), pa = c(0.9, 0.1))
  expect_equal(z$inflation_1, 1 / 0.9, tolerance = 1e-12)
})

test_that("intermittent patterns: the variance matches a simulation of the GLS estimate", {
  R <- toeplitz(c(1, 0.6, 0.5, 0.4)); sds <- c(1, 1.1, 1.2, 1.3); S <- outer(sds, sds) * R
  pat <- rbind(c(1, 1, 1, 1), c(1, 1, 0, 1), c(1, 1, 1, 0), c(1, 0, 1, 1))
  pa <- c(0.65, 0.10, 0.15, 0.10)
  x <- calc_mmrm_patterns(0.6, R, sds, patterns = pat, pa = pa)
  n <- 200
  A <- lapply(seq_len(nrow(pat)), function(i) { o <- pat[i, ] == 1; m <- matrix(0, 4, 4); m[o, o] <- solve(S[o, o]); m })
  L <- chol(S)
  set.seed(4)
  est <- replicate(4000, {
    k <- sample(nrow(pat), n, TRUE, pa)
    y <- matrix(rnorm(n * 4), n) %*% L
    info <- Reduce(`+`, Map(function(a, cnt) cnt * a, A, tabulate(k, nrow(pat))))
    score <- Reduce(`+`, lapply(seq_len(nrow(pat)), function(i) A[[i]] %*% colSums(y[k == i, , drop = FALSE])))
    solve(info, score)[4]
  })
  expect_lt(abs(var(est) / (x$inflation_1 * 1.3^2 / n) - 1), 0.06)   # SE of a variance ratio from 4,000 draws: 0.022
})

test_that("the correlation helper", {
  expect_equal(mmrm_correlation(3, "ar1", 0.5), 0.5^abs(outer(1:3, 1:3, "-")))
  expect_equal(mmrm_correlation(3, "ar1", 0.5, times = c(0, 1, 3))[1, 3], 0.125)
  expect_equal(mmrm_correlation(4, "toeplitz", c(0.6, 0.5, 0.4)), toeplitz(c(1, 0.6, 0.5, 0.4)))
  expect_equal(mmrm_correlation(3, "cs", 0.3)[2, 3], 0.3)
  expect_error(mmrm_correlation(3, "toeplitz", 0.5), "distance")
})

test_that("MMRM patterns: input checks", {
  R <- toeplitz(c(1, 0.6, 0.5))
  expect_error(calc_mmrm_patterns(0, R, ra = c(1, .9, .8)), "delta")
  expect_error(calc_mmrm_patterns(1, matrix(c(1, .9, .1, .9, 1, .9, .1, .9, 1), 3), ra = c(1, .9, .8)), "positive definite")
  expect_error(calc_mmrm_patterns(1, R, ra = c(1, .9, .95)), "rise")
  expect_error(calc_mmrm_patterns(1, R, ra = c(1, .9)), "share observed")
  expect_error(calc_mmrm_patterns(1, R, patterns = rbind(c(1, 1, 1), c(1, 0, 1)), pa = c(0.5, 0.4)), "add up to 1")
  expect_error(calc_mmrm_patterns(1, R, patterns = rbind(c(1, 1, 0), c(1, 0, 0)), pa = c(0.5, 0.5)), "visit 3 is never observed")
  expect_error(calc_mmrm_patterns(1, R, ra = c(1, .9, .8), patterns = diag(3), pa = rep(1 / 3, 3)), "not both")
  expect_error(calc_mmrm_patterns(1, R, sigma = c(1, 2), ra = c(1, .9, .8)), "sigma")
})

test_that("small-sample t option: equals power.t.test() and pwr.t2n.test() for complete data", {
  R <- mmrm_correlation(4, "cs", 0.5)
  x <- calc_mmrm_patterns(0.5, R, ra = rep(1, 4), test = "t")
  expect_equal(x$n1, ceiling(stats::power.t.test(delta = 0.5, power = 0.8)$n))
  expect_equal(x$achieved_power, stats::power.t.test(n = x$n1, delta = 0.5, strict = TRUE)$power, tolerance = 1e-8)
  y <- calc_mmrm_patterns(0.5, R, ra = rep(1, 4), test = "t", alternative = "one.sided", alpha = 0.025, lambda = 2)
  expect_equal(c(y$n1, y$n2), c(96, 48))
  # pwr::pwr.t2n.test(n1 = 96, n2 = 48, d = 0.5, sig.level = 0.025, alternative = "greater")$power
  expect_equal(y$achieved_power, 0.8021386, tolerance = 1e-6)
  # with missing data: never fewer than the normal approximation, and only a little more
  R2 <- matrix(c(1, .6, .5, .4, .6, 1, .6, .5, .5, .6, 1, .6, .4, .5, .6, 1), 4)
  pat <- rbind(c(1, 1, 1, 1), c(1, 1, 0, 1), c(1, 1, 1, 0))
  z <- calc_mmrm_patterns(0.5, R2, patterns = pat, pa = c(0.75, 0.10, 0.15))
  t <- calc_mmrm_patterns(0.5, R2, patterns = pat, pa = c(0.75, 0.10, 0.15), test = "t")
  expect_equal(c(z$n_total, t$n_total), c(140, 142))
  expect_gte(t$achieved_power, 0.8)
  expect_error(calc_mmrm_patterns(0.5, R, ra = rep(1, 4), test = "f"))
})
