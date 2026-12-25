test_that("calc_noninferiority_means matches Chow/Shao/Wang (2008, p.61-62) exactly", {
  res <- calc_noninferiority_means(mean_new = 0.20, mean_standard = 0.20, sd = 0.10,
                                    margin = 0.05, alpha = 0.05, power = 0.80, ratio = 1)
  expect_equal(res$n_total, 100)
  expect_equal(res$n_new, 50)
  expect_equal(res$n_standard, 50)
})

test_that("calc_noninferiority_means rejects invalid inputs", {
  expect_error(calc_noninferiority_means(mean_new = 1, mean_standard = 1, sd = -1, margin = 0.1), "positive")
  expect_error(calc_noninferiority_means(mean_new = 1, mean_standard = 1, sd = 1, margin = -0.1), "positive")
})

test_that("calc_noninferiority_proportions matches Chow/Shao/Wang (2008, p.90) exactly", {
  res <- calc_noninferiority_proportions(p_new = 0.85, p_standard = 0.65, margin = 0.10,
                                          alpha = 0.05, power = 0.80, ratio = 1)
  expect_equal(res$n_total, 50)
  expect_equal(res$n_new, 25)
  expect_equal(res$n_standard, 25)
})

test_that("calc_noninferiority_proportions: power computed from a fixed n reproduces 0.73", {
  # Chow/Shao/Wang's own follow-on example (n=40, 20/20) -> power = 0.73.
  # Power for 20 per group from the same normal-approximation formula the sample-size function inverts
  # (written out here, so the check does not depend on epiR): z = (pA - pB + delta) / se; power = pnorm(z - z_alpha).
  pA <- 0.85; pB <- 0.65; delta <- 0.10
  z <- (pA - pB + delta) / sqrt(pA * (1 - pA) / 20 + pB * (1 - pB) / 20)
  expect_equal(round(pnorm(z - qnorm(0.95)), 2), 0.73)
})

test_that("calc_noninferiority_proportions rejects invalid inputs", {
  expect_error(calc_noninferiority_proportions(p_new = 1.5, p_standard = 0.5, margin = 0.1), "between 0 and 1")
  expect_error(calc_noninferiority_proportions(p_new = 0.5, p_standard = 0.5, margin = 0.1, ratio = -1), "positive")
})

test_that("calc_noninferiority_or: cure 60% in both arms, margin -0.5; the formula is that of Chow, Shao & Wang (2003), section 4.6", {
  res <- calc_noninferiority_or(pt = 0.6, pc = 0.6, margin = -0.5, alpha = 0.025, power = 0.80)
  expect_equal(res$n_control, ceiling((qnorm(0.975) + qnorm(0.8))^2 / 0.25 * (2 / 0.24)))
  expect_equal(res$n_total, 524)
  expect_equal(res$or, 1)
  # Example 4.6.4 (OR 2, margin +0.2) is superiority by a margin: same formula, 241.5
  expect_equal(ceiling(.cf_ts_rr_nis(0.05, 0.2, or = 2, k = 1, pt = 0.4, pc = 0.25, margin = 0.2)), 242)
})

test_that("non-inferiority margins on the wrong side of the expected effect are refused (odds ratio, hazard ratio)", {
  expect_error(calc_noninferiority_or(pt = 0.4, pc = 0.25, margin = 0.2), "margin is negative")
  expect_error(calc_noninferiority_or(pt = 0.3, pc = 0.6, margin = -0.5), "must be above the margin")
  expect_error(calc_noninferiority_hr(hr = 2, margin = 0.5), "must be below the margin")
  # an unfavourable outcome (relapse): a positive margin
  expect_equal(calc_noninferiority_or(pt = 0.4, pc = 0.4, margin = 0.5, alpha = 0.025)$n_total, 524)
  # a better expected odds ratio needs fewer patients
  expect_lt(calc_noninferiority_or(pt = 0.65, pc = 0.6, margin = -0.5)$n_total, calc_noninferiority_or(pt = 0.6, pc = 0.6, margin = -0.5)$n_total)
})

test_that("calc_noninferiority_or rejects invalid inputs", {
  expect_error(calc_noninferiority_or(pt = 0.5, pc = 0.5, margin = 0), "no effect to detect")
  expect_error(calc_noninferiority_or(pt = 1.5, pc = 0.5, margin = 0.1), "between 0 and 1")
  expect_error(calc_noninferiority_or(pt = 0.4, pc = 0.25, margin = 0.2, k = -1), "positive")
})

test_that("calc_noninferiority_hr: equal hazards, margin 1.30; the formula is that of Chow, Shao & Wang (2003), section 7.3", {
  res <- calc_noninferiority_hr(hr = 1, margin = 0.26, p1 = 0.5, d = 0.6, alpha = 0.025, power = 0.80)
  expect_equal(res$n, ceiling((qnorm(0.975) + qnorm(0.8))^2 / (0.26^2 * 0.25 * 0.6)))
  expect_equal(res$n, 775)
  # Example 7.3.4 (HR 2, margin 0.5) is superiority by a margin: same formula, 828.6
  expect_equal(ceiling(.cf_ts_cox_nis(0.05, 0.2, loghr = log(2), p1 = 0.5, d = 0.8, delta = 0.5)), 829)
})

test_that("calc_noninferiority_hr rejects invalid inputs", {
  expect_error(calc_noninferiority_hr(hr = 1, margin = 0), "no effect to detect")
  expect_error(calc_noninferiority_hr(hr = -1, margin = 0.5), "positive")
  expect_error(calc_noninferiority_hr(hr = 2, margin = 0.5, p1 = 1.5), "between 0 and 1")
})

test_that("non-inferiority on a relative-risk margin equals gsDesign::nBinomial(scale = 'RR') (Farrington & Manning 1990)", {
  skip_if_not_installed("gsDesign")
  cfgs <- list(c(.85, .85, .9, .025, .8, 1), c(.1, .1, 1.5, .025, .9, 1), c(.7, .75, .85, .05, .8, 2), c(.2, .15, 2, .025, .8, 0.5),
               c(.9, .88, .92, .025, .9, 1))
  for (cf in cfgs) {
    r <- calc_noninferiority_rr(cf[1], cf[2], cf[3], cf[4], cf[5], cf[6])
    g <- gsDesign::nBinomial(p1 = cf[1], p2 = cf[2], delta0 = log(cf[3]), scale = "RR", alpha = cf[4], beta = 1 - cf[5],
                             ratio = 1 / cf[6], outtype = 3)
    expect_equal(r$n_new, ceiling(g$n1 - 1e-8), info = paste(cf, collapse = " "))
    expect_equal(r$n_standard, ceiling(g$n2 - 1e-8), info = paste(cf, collapse = " "))
    expect_equal(r$p_new_null, g$p10, tolerance = 1e-10)
  }
})

test_that("non-inferiority on a relative-risk margin: worked values, direction and input checks", {
  r <- calc_noninferiority_rr(p_new = 0.85, p_standard = 0.85, rr_margin = 0.9, alpha = 0.025, power = 0.8)
  expect_equal(c(r$n_new, r$n_standard, r$n_total), c(264, 264, 528)); expect_equal(r$direction, "favourable")
  # the restricted estimates lie on the null: p_new_null = margin x p_standard_null
  expect_equal(r$p_new_null, 0.9 * r$p_standard_null)
  h <- calc_noninferiority_rr(p_new = 0.1, p_standard = 0.1, rr_margin = 1.5, alpha = 0.025, power = 0.9)
  expect_equal(h$n_new, 1173); expect_equal(h$direction, "unfavourable")
  # a better new treatment needs fewer
  expect_lt(calc_noninferiority_rr(0.88, 0.85, 0.9, 0.025, 0.8)$n_new, r$n_new)
  expect_error(calc_noninferiority_rr(0.75, 0.85, 0.9), "above the margin")
  expect_error(calc_noninferiority_rr(0.2, 0.1, 1.5), "below the margin")
  expect_error(calc_noninferiority_rr(0.5, 0.5, 1), "differ from 1")
})
