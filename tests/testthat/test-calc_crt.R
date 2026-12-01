# Two-arm cluster randomised trial (TRIAL-33): Rutterford, Copas & Eldridge 2015 (PMC4521133), equations 3, 5, 7, 8, 14, 17.

test_that("the ICC route is the individual sample size times the design effect, divided by the cluster size", {
  z <- (qnorm(0.975) + qnorm(0.8))^2
  a <- calc_crt("binary", "icc", cluster_size = 20, icc = 0.05, p1 = 0.3, p2 = 0.2, add_one = FALSE)
  m_ind <- z * (0.3 * 0.7 + 0.2 * 0.8) / 0.1^2                              # eq. 5
  expect_equal(a$design_effect, 1 + 19 * 0.05)
  expect_equal(a$individual_per_arm, ceiling(m_ind))
  expect_equal(a$clusters_per_arm, ceiling(m_ind * 1.95 / 20))
  b <- calc_crt("continuous", "icc", cluster_size = 10, icc = 0.02, delta = 0.3, sd = 1, cv_size = 0.5, add_one = FALSE)
  de <- 1 + ((0.5^2 + 1) * 10 - 1) * 0.02                                     # eq. 17
  expect_equal(b$design_effect, de)
  expect_equal(b$clusters_per_arm, ceiling(z * 2 / 0.09 * de / 10))          # eq. 3
  # one extra cluster per arm when there are few, by default
  expect_equal(calc_crt("binary", "icc", cluster_size = 20, icc = 0.05, p1 = 0.3, p2 = 0.2)$clusters_per_arm, a$clusters_per_arm + 1)
})

test_that("the k route follows Hayes and Bennett as given in the review (one cluster already added)", {
  z <- (qnorm(0.975) + qnorm(0.8))^2
  r <- calc_crt("rate", "k", k = 0.25, r1 = 0.01, r2 = 0.005, person_time = 1000)
  expect_equal(r$clusters_unrounded, 1 + z * ((0.015) / 1000 + 0.0625 * (1e-4 + 2.5e-5)) / 0.005^2)   # eq. 14
  expect_equal(r$clusters_per_arm, 9); expect_equal(r$person_time_per_arm, 9000)
  b <- calc_crt("binary", "k", cluster_size = 50, k = 0.2, p1 = 0.4, p2 = 0.25)
  expect_equal(b$clusters_unrounded, 1 + z * (0.24 / 50 + 0.1875 / 50 + 0.04 * (0.16 + 0.0625)) / 0.15^2)  # eq. 8
  c <- calc_crt("continuous", "k", cluster_size = 30, k = 0.1, mu1 = 10, mu2 = 9, sd1 = 3, sd2 = 3)
  expect_equal(c$clusters_unrounded, 1 + z * (18 / 30 + 0.01 * 181) / 1)                                    # eq. 7
})

test_that("a simulation of the cluster-level analysis reaches the target power at the computed number of clusters", {
  skip_on_cran(); set.seed(2026); R <- 2000
  a <- calc_crt("binary", "icc", cluster_size = 20, icc = 0.05, p1 = 0.3, p2 = 0.2)
  f <- function(p, c) { s <- 1 / 0.05 - 1; stats::rbinom(c, 20, stats::rbeta(c, p * s, (1 - p) * s)) / 20 }
  pw <- mean(replicate(R, stats::t.test(f(0.3, a$clusters_per_arm), f(0.2, a$clusters_per_arm), var.equal = TRUE)$p.value < 0.05))
  expect_lt(abs(pw - 0.8), 0.035)                                           # 4,000 studies gave 0.807
  r <- calc_crt("rate", "k", k = 0.25, r1 = 0.01, r2 = 0.005, person_time = 1000)
  g <- function(rate, c) stats::rpois(c, stats::rgamma(c, shape = 16, rate = 16 / rate) * 1000) / 1000
  pr <- mean(replicate(R, stats::t.test(g(0.01, 9), g(0.005, 9), var.equal = TRUE)$p.value < 0.05))
  expect_gt(pr, 0.77)                                                      # Hayes's formula is slightly conservative (0.857)
})

test_that("inputs are checked", {
  expect_error(calc_crt("rate", "icc", icc = 0.05, r1 = 0.01, r2 = 0.005, person_time = 100), "give k")
  expect_error(calc_crt("binary", "icc", cluster_size = 20, icc = 1, p1 = 0.3, p2 = 0.2), "icc")
  expect_error(calc_crt("binary", "icc", cluster_size = 20, icc = 0.05, p1 = 0.3, p2 = 0.3), "differ")
  expect_error(calc_crt("continuous", "k", cluster_size = 20, k = 0.1, mu1 = 1, mu2 = 1, sd1 = 1, sd2 = 1), "differ")
  expect_error(calc_crt("binary", "icc", cluster_size = 0, icc = 0.05, p1 = 0.3, p2 = 0.2))
})
