# calc_survival_one_sample(): Wu (2017), Stat Biopharm Res 9:25-34, doi:10.1080/19466315.2016.1174147.
# The paper rounds n to the nearest whole number, so round(n_exact) is compared with its tables.

test_that("Table 2: events and n for hazard ratios 1/1.2 and 1/2 (median 1, accrual 3, follow-up 1)", {
  one <- function(hr_inv, shape, power) {
    calc_survival_one_sample(s0 = 0.5, s1 = 0.5^(1 / hr_inv), landmark = 1, accrual = 3, follow_up = 1,
                             shape = shape, power = power)
  }
  # power 90%, delta^-1 = 1.2: d = 258; n = 415, 338, 285 for shape 0.5, 1, 2
  expect_equal(one(1.2, 0.5, 0.9)$events, 258)
  expect_equal(round(one(1.2, 0.5, 0.9)$n_exact), 415)
  expect_equal(round(one(1.2, 1, 0.9)$n_exact), 338)
  expect_equal(round(one(1.2, 2, 0.9)$n_exact), 285)
  # power 80%, delta^-1 = 2: d = 13; n = 24, 19, 15
  expect_equal(one(2, 1, 0.8)$events, 13)
  expect_equal(round(one(2, 0.5, 0.8)$n_exact), 24)
  expect_equal(round(one(2, 1, 0.8)$n_exact), 19)
  expect_equal(round(one(2, 2, 0.8)$n_exact), 15)
  # power 85%, delta^-1 = 1.5, shape 1: d = 44, n = 60
  expect_equal(one(1.5, 1, 0.85)$events, 44)
  expect_equal(round(one(1.5, 1, 0.85)$n_exact), 60)
})

test_that("Table 3: other accrual, follow-up and landmark settings, power 80%", {
  t3 <- function(ta, tf, x, s0, s1, shape) {
    round(calc_survival_one_sample(s0, s1, landmark = x, accrual = ta, follow_up = tf, shape = shape)$n_exact)
  }
  expect_equal(t3(1, 1, 1, 0.2, 0.3, 0.5), 90)
  expect_equal(t3(1, 1, 1, 0.2, 0.3, 1), 85)
  expect_equal(t3(1, 1, 1, 0.2, 0.3, 2), 79)
  expect_equal(t3(3, 2, 1, 0.4, 0.5, 1), 86)
  expect_equal(t3(3, 2, 2, 0.4, 0.5, 1), 108)
  expect_equal(t3(3, 3, 2, 0.5, 0.6, 2), 72)
  expect_equal(t3(3, 2, 1, 0.7, 0.8, 0.5), 69)
})

test_that("Table 4: Weibull, S0(2) = 0.7 vs. S1(2) = 0.8, accrual 3, follow-up 1", {
  t4 <- function(shape) round(calc_survival_one_sample(0.7, 0.8, landmark = 2, accrual = 3, follow_up = 1, shape = shape)$n_exact)
  expect_equal(t4(0.5), 104)
  expect_equal(t4(1), 95)
  expect_equal(t4(2), 77)
})

test_that("Section 6 example: 5-year survival 71% vs. 82%, hazard ratio 0.58", {
  r80 <- calc_survival_one_sample(0.71, 0.82, landmark = 5, accrual = 8, follow_up = 3, shape = 1.22)
  r90 <- calc_survival_one_sample(0.71, 0.82, landmark = 5, accrual = 8, follow_up = 3, shape = 1.22, power = 0.9)
  expect_equal(round(r80$hr, 2), 0.58)
  # the paper's 63 and 88 come from the Weibull fitted to the whole PBC curve; set by s0 alone it is 63.7 and 88.2
  expect_equal(r80$n, 64)
  expect_equal(r90$n, 89)
  expect_equal(round(r90$n_exact), 88)
})

test_that("exponential survival with immediate full follow-up reduces to n = d / mean event probability", {
  r <- calc_survival_one_sample(0.5, 0.6, landmark = 1, accrual = 2, follow_up = 0)
  lam <- log(2); delta <- log(0.6) / log(0.5)
  pe <- function(h) 1 - (1 - exp(-h * lam * 2)) / (h * lam * 2)
  d <- (qnorm(0.95) + qnorm(0.8))^2 / log(delta)^2
  expect_equal(r$n_exact, d / ((pe(1) + pe(delta)) / 2), tolerance = 1e-8)
  expect_s3_class(r, "ss_result")
})

test_that("input checks", {
  expect_error(calc_survival_one_sample(0.6, 0.5, 1, 3, 1), "must be above s0")
  expect_error(calc_survival_one_sample(0.5, 0.6, 1, 3, -1), "follow_up")
  expect_error(calc_survival_one_sample(0.5, 0.6, 1, 0, 1), "accrual")
  expect_error(calc_survival_one_sample(0.5, 1.2, 1, 3, 1), "s1")
})
