test_that("calc_lqas reproduces the classic n=19 LQAS rule exactly", {
  # p_upper=0.80, p_lower=0.50, alpha=beta=0.10 is the widely-used LQAS
  # "n=19" rule (30-percentage-point threshold gap). Verified against a
  # real published worked example: the achieved risks (~6.8%, ~8.4%,
  # total ~15%, "below 20%") match the figures reported in the LQAS
  # field literature for this exact rule, including an independent
  # mirror-image check (counting the complementary "untreated" outcome
  # with the opposite decision direction gives the identical d=6,
  # alpha=6.8%, beta=8.4% by binomial symmetry).
  res <- calc_lqas(p_upper = 0.80, p_lower = 0.50, alpha = 0.10, beta = 0.10)
  expect_equal(res$n, 19)
  expect_equal(res$d, 13)
  expect_equal(round(res$alpha_achieved, 4), 0.0676)
  expect_equal(round(res$beta_achieved, 4), 0.0835)
})

test_that("calc_lqas is self-consistent: achieved risks always satisfy the targets", {
  res <- calc_lqas(p_upper = 0.80, p_lower = 0.50, alpha = 0.10, beta = 0.10)
  expect_true(res$alpha_achieved <= 0.10)
  expect_true(res$beta_achieved <= 0.10)
  # And re-checking directly via pbinom (not just trusting the function's
  # own internal computation) confirms the returned (n, d) pair actually
  # satisfies both constraints by definition.
  alpha_check <- pbinom(res$d - 1, res$n, 0.80)
  beta_check <- 1 - pbinom(res$d - 1, res$n, 0.50)
  expect_equal(alpha_check, res$alpha_achieved)
  expect_equal(beta_check, res$beta_achieved)
})

test_that("calc_lqas requires a larger sample size for tighter risk targets", {
  loose <- calc_lqas(p_upper = 0.80, p_lower = 0.50, alpha = 0.10, beta = 0.10)
  tight <- calc_lqas(p_upper = 0.80, p_lower = 0.50, alpha = 0.05, beta = 0.05)
  expect_true(tight$n > loose$n)
})

test_that("calc_lqas requires a much larger sample size for a narrower threshold gap", {
  wide_gap <- calc_lqas(p_upper = 0.80, p_lower = 0.50, alpha = 0.10, beta = 0.10)
  narrow_gap <- calc_lqas(p_upper = 0.70, p_lower = 0.60, alpha = 0.10, beta = 0.10)
  expect_true(narrow_gap$n > wide_gap$n)
})

test_that("calc_lqas rejects invalid inputs", {
  expect_error(calc_lqas(p_upper = 0.5, p_lower = 0.8), "strictly greater")
  expect_error(calc_lqas(p_upper = 0.5, p_lower = 0.5), "strictly greater")
  expect_error(calc_lqas(p_upper = 1.5, p_lower = 0.5), "between 0 and 1")
  expect_error(calc_lqas(p_upper = 0.8, p_lower = 0.5, alpha = 1.5), "between 0 and 1")
  expect_error(calc_lqas(p_upper = 0.8, p_lower = 0.5, beta = -0.1), "between 0 and 1")
})

test_that("calc_lqas errors gracefully when no feasible n exists within n_max", {
  expect_error(
    calc_lqas(p_upper = 0.51, p_lower = 0.50, alpha = 0.05, beta = 0.05, n_max = 20),
    "No feasible sample size"
  )
})

test_that("calc_lqas_cluster reproduces Table 1 of Hedt-Gauthier et al. (2013)", {
  # p_u = 0.25, p_l = 0.05, alpha = beta = 0.10; columns m = 2..20.
  tab <- list(
    "0.01" = list(k = c(13, 7, 5, 4, 5, 3, 4, 3, 2, 2, 3, 2, 2, 2, 2, 2, 2, 2, 1),
                  d = c(4, 3, 3, 3, 4, 3, 5, 4, 3, 3, 5, 4, 4, 4, 5, 5, 5, 5, 3),
                  a = c(.093, .081, .096, .095, .040, .077, .073, .069, .092, .062,
                        .036, .081, .056, .038, .071, .050, .035, .024, .091),
                  b = c(.048, .091, .079, .078, .065, .087, .022, .045, .076, .096,
                        .034, .040, .050, .062, .021, .027, .033, .041, .075)),
    "0.1" = list(k = c(68, 15, 9, 6, 5, 4, 4, 3, 3, 3, 3, 2, 2, 2, 2, 2, 2, 2, 1),
                 d = c(17, 6, 5, 4, 4, 4, 5, 4, 4, 5, 5, 4, 4, 4, 5, 5, 5, 5, 3),
                 a = c(.096, .092, .090, .075, .067, .082, .099, .086, .052, .077,
                       .048, .091, .064, .045, .080, .058, .041, .029, .091),
                 b = c(.099, .093, .082, .099, .093, .073, .038, .060, .078, .036,
                       .047, .047, .058, .070, .026, .033, .040, .048, .075))
  )
  for (icc in names(tab)) {
    t1 <- tab[[icc]]
    for (i in seq_along(t1$k)) {
      m <- i + 1
      r <- calc_lqas_cluster(0.25, 0.05, icc = as.numeric(icc), clusters = m)
      expect_equal(r$k, t1$k[i], info = paste(icc, m))
      expect_equal(r$n, m * t1$k[i])
      expect_equal(r$d, t1$d[i], info = paste(icc, m))
      expect_equal(round(r$alpha_achieved, 3), t1$a[i], info = paste(icc, m))
      expect_equal(round(r$beta_achieved, 3), t1$b[i], info = paste(icc, m))
    }
  }
  # ICC = 0.2, m = 4..6: {40, 20}, {12, 8}, {9, 7}; m = 2 and 3 cannot be done.
  expect_equal(calc_lqas_cluster(0.25, 0.05, 0.2, 4)[c("k", "d")], list(k = 40, d = 20))
  expect_equal(calc_lqas_cluster(0.25, 0.05, 0.2, 5)[c("k", "d")], list(k = 12, d = 8))
  expect_equal(calc_lqas_cluster(0.25, 0.05, 0.2, 6)[c("k", "d")], list(k = 9, d = 7))
  expect_error(calc_lqas_cluster(0.25, 0.05, 0.2, 2), "sample more clusters")
  expect_error(calc_lqas_cluster(0.25, 0.05, 0.2, 3), "sample more clusters")
})

test_that("calc_lqas_cluster without clustering is the binomial LQAS rule", {
  srs <- calc_lqas(0.8, 0.5)
  one <- calc_lqas_cluster(0.8, 0.5, icc = 0, clusters = 1)
  expect_equal(c(one$n, one$d), c(srs$n, srs$d))
  expect_equal(one$alpha_achieved, srs$alpha_achieved, tolerance = 1e-10)
  # With k = 1 the ICC has no effect: 19 clusters of one person.
  r <- calc_lqas_cluster(0.8, 0.5, icc = 0.3, clusters = 19)
  expect_equal(c(r$n, r$k, r$d), c(19, 1, 13))
  expect_equal(c(r$n_srs, r$d_srs), c(19, 13))
})

test_that("calc_lqas_cluster needs more people as the ICC grows", {
  ns <- vapply(c(0, 0.05, 0.1, 0.2), function(icc) calc_lqas_cluster(0.8, 0.5, icc, 6)$n, numeric(1))
  expect_true(all(diff(ns) >= 0))
  expect_gt(ns[4], ns[1])
})

test_that("calc_lqas_cluster risks hold in a simulation of clustered samples", {
  skip_on_cran()
  set.seed(20131026)
  r <- calc_lqas_cluster(0.25, 0.05, icc = 0.1, clusters = 4)
  sim <- function(p) {
    a <- p * 0.9 / 0.1; b <- (1 - p) * 0.9 / 0.1
    replicate(20000, sum(stats::rbinom(4, r$k, stats::rbeta(4, a, b))))
  }
  expect_lt(abs(mean(sim(0.25) < r$d) - r$alpha_achieved), 0.01)
  expect_lt(abs(mean(sim(0.05) >= r$d) - r$beta_achieved), 0.01)
})

test_that("calc_lqas_cluster rejects invalid inputs", {
  expect_error(calc_lqas_cluster(0.5, 0.8, 0.1, 5), "strictly greater")
  expect_error(calc_lqas_cluster(0.8, 0.5, 1, 5), "icc")
  expect_error(calc_lqas_cluster(0.8, 0.5, -0.1, 5), "icc")
  expect_error(calc_lqas_cluster(0.8, 0.5, 0.1, 2.5), "clusters")
  expect_error(calc_lqas_cluster(0.8, 0.5, 0.1, 0), "clusters")
})
