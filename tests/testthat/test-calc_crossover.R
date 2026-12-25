test_that("calc_crossover_2x2 with the SD of the differences matches TrialSize::TwoSampleCrossOver.Equality() exactly", {
  # alpha=0.05, power=0.8, sigma=0.4, delta=0.2 -> n per sequence = 15.698,
  # ceiling 16, total 32 (TrialSize's own formula, Chow/Shao/Wang 2003).
  res <- calc_crossover_2x2(delta = 0.2, sigma = 0.4, alpha = 0.05, power = 0.8, sd_type = "difference")
  expect_equal(res$n_per_sequence, 16)
  expect_equal(res$n_total, 32)
})

test_that("calc_crossover_2x2 with a within-subject SD uses sqrt(2) times it, and reaches the power in simulated trials", {
  res <- calc_crossover_2x2(delta = 0.2, sigma = 0.4)
  expect_equal(res$n_per_sequence, 32)
  expect_equal(res$sd_difference, 0.4 * sqrt(2))
  expect_equal(res$n_total, calc_crossover_2x2(0.2, 0.4 * sqrt(2), sd_type = "difference")$n_total)
  skip_on_cran()
  set.seed(20261226)
  power <- function(n) mean(replicate(4000, {
    subject <- stats::rnorm(n)
    stats::t.test(subject + 0.2 + stats::rnorm(n, 0, 0.4), subject + stats::rnorm(n, 0, 0.4), paired = TRUE)$p.value < 0.05
  }))
  expect_equal(power(res$n_total), 0.80, tolerance = 0.04)
  expect_lt(power(32), 0.60)   # the size the page gave for a within-subject SD before
})

test_that("calc_crossover_2x2 rejects invalid inputs", {
  expect_error(calc_crossover_2x2(delta = 0, sigma = 0.4), "must differ")
  expect_error(calc_crossover_2x2(delta = 0.2, sigma = -1), "positive")
  expect_error(calc_crossover_2x2(delta = 0.2, sigma = 0.4, alpha = 1.5), "between 0 and 1")
})

# calc_nof1_program(): Cheung & Mitsumoto (2022), Harv Data Sci Rev, doi:10.1162/99608f92.e11adff0 (PMC10813653)
test_that("N-of-1 programme: section 5.2 sample sizes (sigma_A = 4.8, sigma = 1.6, T = 18, one-sided 5%, power 80%)", {
  f <- function(sB, m, ...) calc_nof1_program(sd_effect = sB, sd_between = 4.8, sd_within = 1.6, periods = 18,
                                             experiment_periods = m, ...)
  expect_equal(f(4.8, 4)$n_per_arm, 34)
  expect_equal(f(3.2, 6)$n_per_arm, 60)
  # (n, m) = (210, 12) for sigma_B = 1.6 is read off a grid in Figure 3; the formula's smallest n is 208
  expect_equal(f(1.6, 12)$n_per_arm, 208)
  expect_gte(f(1.6, 12, power = 0.8)$achieved_power, 0.8)
  # quality improvement Delta = 1.2, 2.5, 3.8 for sigma_B = 1.6, 3.2, 4.8 (at the designs above)
  expect_equal(round(f(1.6, 12)$delta, 1), 1.2)
  expect_equal(round(f(3.2, 6)$delta, 1), 2.5)
  expect_equal(round(f(4.8, 4)$delta, 1), 3.8)
})

test_that("N-of-1 programme: power of (210, 6) is 78% and Table 1 (fully informed SOC)", {
  pw <- function(n, m, sB, mu = 0, p = 0.5) {
    r <- calc_nof1_program(sd_effect = sB, sd_between = 4.8, sd_within = 1.6, periods = 18, experiment_periods = m,
                           mean_effect = mu, p_soc_b = p)
    c(delta = r$delta, power = stats::pnorm(sqrt(n) * r$delta / sqrt(r$var_nof1 + r$var_soc) - stats::qnorm(0.95)))
  }
  expect_equal(round(pw(210, 6, 1.6)[["power"]], 2), 0.78)
  tab <- data.frame(mu = c(0, 1.2, 1.6, 2.4, 4.8), delta = c(3.8, 3.7, 3.6, 3.3, 2.3), power = c(80, 77, 75, 68, 39))
  for (i in seq_len(nrow(tab))) {
    got <- pw(34, 4, 4.8, mu = tab$mu[i], p = stats::pnorm(tab$mu[i] / 4.8))
    expect_equal(round(got[["delta"]], 1), tab$delta[i], info = tab$mu[i])
    expect_equal(round(100 * got[["power"]]), tab$power[i], info = tab$mu[i])
  }
})

test_that("N-of-1 programme: patient-optimal experimentation length (equation 4.2) is at most about T / 3", {
  r <- calc_nof1_program(sd_effect = 1.6, sd_between = 4.8, sd_within = 1.6, periods = 18, experiment_periods = 4)
  expect_equal(r$m_patient_optimal, 36 / (sqrt(9 + 8 * 18) + 3))
  small <- calc_nof1_program(sd_effect = 0.01, sd_between = 1, sd_within = 1, periods = 18, experiment_periods = 4)
  expect_lt(small$m_patient_optimal, 18 / 3 + 1e-9)
  expect_true(is.na(calc_nof1_program(4.8, 4.8, 1.6, 18, 4, mean_effect = 1)$m_patient_optimal))
  # with no average effect the power does not depend on the SOC probability
  expect_equal(calc_nof1_program(4.8, 4.8, 1.6, 18, 4, p_soc_b = 0.9)$n_per_arm, 34)
  # correlation shrinks tau^2 by (1 - rho)
  expect_equal(calc_nof1_program(4.8, 4.8, 1.6, 18, 4, rho = 0.5)$delta,
               2 * 4.8^2 / sqrt(4.8^2 + 0.5 * 1.6^2 / 4) * dnorm(0))
})

test_that("N-of-1 programme: input checks", {
  expect_error(calc_nof1_program(4.8, 4.8, 1.6, 18, 3), "even")
  expect_error(calc_nof1_program(4.8, 4.8, 1.6, 18, 18), "even")
  expect_error(calc_nof1_program(4.8, 4.8, 1.6, 2.5, 2), "periods")
  expect_error(calc_nof1_program(4.8, 4.8, 1.6, 18, 4, rho = 1), "rho")
  expect_error(calc_nof1_program(0.01, 1, 100, 18, 2, mean_effect = 5, p_soc_b = 0.99), "not improve")
})
