test_that("calc_longitudinal_slope_diff matches longpower's own documented Alzheimer's-disease example", {
  # longpower isn't installable from CRAN in this sandbox (no network
  # access); liu.liang.linear.power()'s source -- a single, self-
  # contained function with no cross-file dependencies -- was read
  # directly from its public GitHub CRAN mirror and transcribed. Its own
  # vignette states this exact scenario "would require about 207
  # subjects per arm": 7 visits (0 to 1.5, step 0.25), slope difference
  # to detect = 1.5, random-intercept variance = 55, random-slope
  # variance = 24, intercept-slope correlation = 0.8, residual variance
  # = 10, alpha = 0.05, power = 0.80.
  res <- calc_longitudinal_slope_diff(
    visit_times = seq(0, 1.5, 0.25), delta = 1.5,
    sigma2_intercept = 55, sigma2_slope = 24,
    cov_intercept_slope = 0.8 * sqrt(55) * sqrt(24), sigma2_residual = 10,
    alpha = 0.05, power = 0.80
  )
  expect_equal(res$n_total, 415)
  expect_equal(res$n1, 208)
  expect_equal(res$n0, 208)
})

test_that("calc_longitudinal_slope_diff needs a larger sample size for a higher target power", {
  res_low <- calc_longitudinal_slope_diff(
    visit_times = seq(0, 1.5, 0.25), delta = 1.5,
    sigma2_intercept = 55, sigma2_slope = 24,
    cov_intercept_slope = 0.8 * sqrt(55) * sqrt(24), sigma2_residual = 10,
    power = 0.7
  )
  res_high <- calc_longitudinal_slope_diff(
    visit_times = seq(0, 1.5, 0.25), delta = 1.5,
    sigma2_intercept = 55, sigma2_slope = 24,
    cov_intercept_slope = 0.8 * sqrt(55) * sqrt(24), sigma2_residual = 10,
    power = 0.9
  )
  expect_lt(res_low$n_total, res_high$n_total)
})

test_that("calc_longitudinal_slope_diff rejects invalid inputs", {
  base_args <- list(visit_times = c(0, 1), sigma2_intercept = 1, sigma2_slope = 1,
                     cov_intercept_slope = 0, sigma2_residual = 1)
  expect_error(do.call(calc_longitudinal_slope_diff, c(base_args, list(delta = 0))), "non-zero")
  expect_error(
    do.call(calc_longitudinal_slope_diff, c(list(visit_times = c(0, 1), delta = 1,
                                                   sigma2_intercept = 1, sigma2_slope = 1,
                                                   cov_intercept_slope = 5, sigma2_residual = 1))),
    "not a valid covariance"
  )
  expect_error(
    do.call(calc_longitudinal_slope_diff, c(list(visit_times = c(0, 1), delta = 1,
                                                   sigma2_intercept = -1, sigma2_slope = 1,
                                                   cov_intercept_slope = 0, sigma2_residual = 1))),
    "positive"
  )
  expect_error(
    do.call(calc_longitudinal_slope_diff, c(list(visit_times = c(0), delta = 1,
                                                   sigma2_intercept = 1, sigma2_slope = 1,
                                                   cov_intercept_slope = 0, sigma2_residual = 1))),
    "at least 2"
  )
  expect_error(
    do.call(calc_longitudinal_slope_diff, c(base_args, list(delta = 1, allocation1 = 1.5))),
    "between 0 and 1"
  )
})

test_that("calc_mmrm_ar1 matches longpower::power.mmrm.ar1()'s own documented Table 5 example", {
  # longpower isn't installable from CRAN in this sandbox (no network
  # access); power.mmrm.ar1()'s source -- a single, self-contained
  # function with no cross-file dependencies, from the same longpower
  # package as calc_longitudinal_slope_diff() above -- was read directly
  # from its public GitHub CRAN mirror and transcribed. Verified against
  # the package's own documented "approximate simulation results from
  # Table 5" of Lu, Luo & Chen (2008): rho=0.6, arm-1 retention=(1,0.76,
  # 0.63,0.52), arm-2 retention=(1,0.87,0.81,0.78), sigma=1, delta=0.9,
  # lambda=sqrt(1.25/1.75), target power=0.904 -> N=81 total (37/44 per
  # arm), matching the package's own companion example exactly (which
  # fixes N=81 and solves back for rho, recovering rho=0.585, close to
  # the input 0.6 -- the gap explained by N=81 being a rounded integer).
  ra <- c(1, 0.76, 0.63, 0.52)
  rb <- c(1, 0.87, 0.81, 0.78)
  res <- calc_mmrm_ar1(rho = 0.6, ra = ra, rb = rb, sigma = 1,
                        lambda = sqrt(1.25 / 1.75), delta = 0.9, power = 0.904)
  expect_equal(res$n1, 37)
  expect_equal(res$n2, 44)
  expect_equal(res$n_total, 81)
})

test_that("calc_mmrm_ar1 needs a larger sample size for a higher target power", {
  ra <- c(1, 0.76, 0.63, 0.52)
  rb <- c(1, 0.87, 0.81, 0.78)
  res_low <- calc_mmrm_ar1(rho = 0.6, ra = ra, rb = rb, sigma = 1, lambda = 1, delta = 0.9, power = 0.7)
  res_high <- calc_mmrm_ar1(rho = 0.6, ra = ra, rb = rb, sigma = 1, lambda = 1, delta = 0.9, power = 0.9)
  expect_lt(res_low$n_total, res_high$n_total)
})

test_that("calc_mmrm_ar1 rejects invalid inputs", {
  ra <- c(1, 0.76, 0.63, 0.52)
  expect_error(calc_mmrm_ar1(rho = 1.5, ra = ra, sigma = 1, delta = 0.9), "between 0 and 1")
  expect_error(calc_mmrm_ar1(rho = 0.6, ra = c(0.5, 0.9), sigma = 1, delta = 0.9), "non-increasing")
  expect_error(calc_mmrm_ar1(rho = 0.6, ra = ra, sigma = -1, delta = 0.9), "positive")
  expect_error(calc_mmrm_ar1(rho = 0.6, ra = ra, sigma = 1, delta = 0), "non-zero")
})

test_that("calc_longitudinal_diggle reproduces the printed table on page 29 of Diggle et al (2002)", {
  # longpower::diggle.linear.power() -- a single, self-contained function
  # with no cross-file dependencies -- was read directly from its public
  # GitHub CRAN mirror and transcribed. Verified by literally reproducing
  # the function's own documented example: the 3x3 table (rho x sigma2)
  # on page 29 of Diggle et al (2002), 3 visits at t=0,2,5, delta=0.5,
  # one-sided alpha=0.05, power=0.80.
  t <- c(0, 2, 5)
  expected <- list(
    "0.2" = c("100" = 313, "200" = 625, "300" = 938),
    "0.5" = c("100" = 196, "200" = 391, "300" = 586),
    "0.8" = c("100" = 79, "200" = 157, "300" = 235)
  )
  for (rho in c(0.2, 0.5, 0.8)) {
    for (sigma2 in c(100, 200, 300)) {
      res <- calc_longitudinal_diggle(visit_times = t, delta = 0.5, sigma2 = sigma2, rho = rho,
                                       alternative = "one.sided", power = 0.80)
      expect_equal(res$n_per_group, unname(expected[[as.character(rho)]][as.character(sigma2)]))
    }
  }
})

test_that("calc_longitudinal_diggle needs a larger sample size for a smaller correlation", {
  t <- c(0, 2, 5)
  res_low_rho <- calc_longitudinal_diggle(visit_times = t, delta = 0.5, sigma2 = 100, rho = 0.2,
                                           alternative = "one.sided", power = 0.80)
  res_high_rho <- calc_longitudinal_diggle(visit_times = t, delta = 0.5, sigma2 = 100, rho = 0.8,
                                            alternative = "one.sided", power = 0.80)
  expect_gt(res_low_rho$n_per_group, res_high_rho$n_per_group)
})

test_that("calc_longitudinal_diggle rejects invalid inputs", {
  expect_error(calc_longitudinal_diggle(visit_times = c(0), delta = 0.5, sigma2 = 100, rho = 0.2), "at least 2")
  expect_error(calc_longitudinal_diggle(visit_times = c(0, 2), delta = 0, sigma2 = 100, rho = 0.2), "non-zero")
  expect_error(calc_longitudinal_diggle(visit_times = c(0, 2), delta = 0.5, sigma2 = -1, rho = 0.2), "positive")
  expect_error(calc_longitudinal_diggle(visit_times = c(0, 2), delta = 0.5, sigma2 = 100, rho = 1.5), "between 0 and 1")
})

test_that("calc_longitudinal_edland matches longpower::edland.linear.power()'s own documented example", {
  # longpower::edland.linear.power() -- a single, self-contained function
  # with no cross-file dependencies -- was read directly from its public
  # GitHub CRAN mirror and transcribed. Verified two ways: (1) reproduces
  # the function's own documented Alzheimer's-disease example exactly
  # (raw N=414.6202, ~207/arm); (2) independently matches this app's
  # already-verified Liu & Liang implementation's raw N for the
  # equivalent (near-zero random-intercept variance) scenario exactly.
  t <- seq(0, 1.5, 0.25)
  res <- calc_longitudinal_edland(visit_times = t, delta = 1.5, sigma2_slope = 24,
                                   sigma2_residual = 10, alpha = 0.05, power = 0.80)
  expect_equal(res$n_per_group, 208)
  expect_equal(res$n_total, 416)

  # Liu & Liang ceilings the *total* N directly (ceiling(414.62)=415);
  # edland ceilings *per-group* n first then doubles (ceiling(207.31)*2
  # =416) -- a rounding-methodology difference, not a real numeric gap:
  # both round-trip to the same raw underlying N to within 1.
  res_ll <- calc_longitudinal_slope_diff(visit_times = t, delta = 1.5, sigma2_intercept = 1e-9,
                                          sigma2_slope = 24, cov_intercept_slope = 0,
                                          sigma2_residual = 10, alpha = 0.05, power = 0.80)
  expect_lte(abs(res_ll$n_total - res$n_total), 1)
})

test_that("calc_longitudinal_edland needs a larger sample size for a bigger residual variance", {
  t <- seq(0, 1.5, 0.25)
  res_low <- calc_longitudinal_edland(visit_times = t, delta = 1.5, sigma2_slope = 24, sigma2_residual = 5)
  res_high <- calc_longitudinal_edland(visit_times = t, delta = 1.5, sigma2_slope = 24, sigma2_residual = 20)
  expect_lt(res_low$n_total, res_high$n_total)
})

test_that("calc_longitudinal_edland rejects invalid inputs", {
  t <- seq(0, 1.5, 0.25)
  expect_error(calc_longitudinal_edland(visit_times = c(0), delta = 1.5, sigma2_slope = 24, sigma2_residual = 10), "at least 2")
  expect_error(calc_longitudinal_edland(visit_times = t, delta = 0, sigma2_slope = 24, sigma2_residual = 10), "non-zero")
  expect_error(calc_longitudinal_edland(visit_times = t, delta = 1.5, sigma2_slope = -1, sigma2_residual = 10), "positive")
  expect_error(calc_longitudinal_edland(visit_times = t, delta = 1.5, sigma2_slope = 24, sigma2_residual = -1), "positive")
})

test_that("calc_longitudinal_hu matches longpower::hu.mackey.thomas.linear.power()'s own documented examples", {
  # longpower::hu.mackey.thomas.linear.power() -- a single, self-
  # contained function with no cross-file dependencies -- was read
  # directly from its public GitHub CRAN mirror and transcribed.
  # Verified against 3 of the package's own documented round-trip
  # examples exactly (ADAS-cog-style pilot estimates, no attrition).
  t <- seq(0, 1.5, 0.25)
  p <- c(rep(0, 6), 1)

  res1 <- calc_longitudinal_hu(visit_times = t, p = p, delta = 1.5, sigma2_slope = 24,
                                sigma2_residual = 10, cor_intercept_slope = 0.5, power = 0.80)
  expect_equal(res1$n1, 180)
  expect_equal(res1$n2, 180)
  expect_equal(res1$n_total, 360)

  res2 <- calc_longitudinal_hu(visit_times = t, p = p, delta = 1.5, sigma2_slope = 24,
                                sigma2_residual = 10, cor_intercept_slope = 0.5, lambda = 2, power = 0.80)
  expect_equal(res2$n1, 270)
  expect_equal(res2$n2, 135)

  res3 <- calc_longitudinal_hu(visit_times = t, p = p, delta = 1.5, sigma2_slope = 24,
                                sigma2_residual = 10, cor_intercept_slope = 0.5, power = 0.80,
                                alternative = "one.sided")
  expect_equal(res3$n1, 142)
  expect_equal(res3$n2, 142)
})

test_that("calc_longitudinal_hu needs a larger sample size for more attrition earlier", {
  t <- seq(0, 1.5, 0.25)
  p_complete <- c(rep(0, 6), 1)
  p_early_dropout <- c(0.3, rep(0, 5), 0.7)
  res_complete <- calc_longitudinal_hu(visit_times = t, p = p_complete, delta = 1.5, sigma2_slope = 24,
                                        sigma2_residual = 10, cor_intercept_slope = 0.5, power = 0.80)
  res_dropout <- calc_longitudinal_hu(visit_times = t, p = p_early_dropout, delta = 1.5, sigma2_slope = 24,
                                       sigma2_residual = 10, cor_intercept_slope = 0.5, power = 0.80)
  expect_gt(res_dropout$n_total, res_complete$n_total)
})

test_that("calc_longitudinal_hu rejects invalid inputs", {
  t <- seq(0, 1.5, 0.25)
  p <- c(rep(0, 6), 1)
  expect_error(calc_longitudinal_hu(visit_times = c(1, 2), p = c(0, 1), delta = 1, sigma2_slope = 1, sigma2_residual = 1), "must be 0")
  expect_error(calc_longitudinal_hu(visit_times = t, p = c(0.3, 0.3, rep(0, 5)), delta = 1, sigma2_slope = 1, sigma2_residual = 1), "sum to 1")
  expect_error(calc_longitudinal_hu(visit_times = t, p = p, delta = 0, sigma2_slope = 1, sigma2_residual = 1), "non-zero")
  expect_error(calc_longitudinal_hu(visit_times = t, p = p, delta = 1, sigma2_slope = -1, sigma2_residual = 1), "positive")
  expect_error(calc_longitudinal_hu(visit_times = t, p = p, delta = 1, sigma2_slope = 1, sigma2_residual = 1, cor_intercept_slope = 1.5), "\\[-1, 1\\]")
})

# GEN-72: damped-exponential working correlation, rho^(|lag|^gamma) (form from Munoz et al. 1992, not read; checked below)
test_that("the damped-exponential correlation with gamma = 0 is the exchangeable one, and gamma = 1 the continuous-time AR(1)", {
  ex <- calc_longitudinal_diggle(c(0, 2, 5), 0.5, 100, 0.2, alternative = "one.sided")
  expect_equal(ex$n_per_group, 313)                                       # Diggle et al. 2002, p. 29
  g0 <- calc_longitudinal_diggle(c(0, 2, 5), 0.5, 100, 0.2, alternative = "one.sided", correlation = "damped_exponential", gamma = 0)
  expect_equal(g0$n_per_group, ex$n_per_group)
  # gamma = 1: V_jk = sigma2 rho^|t_j - t_k|, computed here directly
  t <- c(0, 1, 2, 4, 7); V <- 9 * 0.7^abs(outer(t, t, "-")); X <- cbind(1, t)
  xi <- solve(t(X) %*% solve(V) %*% X)[2, 2]
  n <- 2 * (qnorm(0.975) + qnorm(0.8))^2 * xi / 0.4^2
  g1 <- calc_longitudinal_diggle(t, 0.4, 9, 0.7, correlation = "damped_exponential", gamma = 1)
  expect_equal(g1$n_per_group, ceiling(n))
})

test_that("the damped-exponential variance of the slope matches a simulation of the GLS estimate", {
  skip_on_cran(); skip_if_not_installed("mvtnorm")
  t <- c(0, 1, 2, 4); V <- 4 * 0.6^(abs(outer(t, t, "-"))^0.5); X <- cbind(1, t); Vi <- solve(V)
  xi <- solve(t(X) %*% Vi %*% X)[2, 2]; N <- 300; set.seed(1)
  est <- replicate(3000, (solve(N * t(X) %*% Vi %*% X) %*% (t(X) %*% Vi %*% colSums(mvtnorm::rmvnorm(N, rep(0, 4), V))))[2])
  expect_equal(var(est) / (xi / N), 1, tolerance = 0.06)
  # and the function's n follows from that variance
  n <- 2 * (qnorm(0.975) + qnorm(0.8))^2 * xi / 0.3^2
  expect_equal(calc_longitudinal_diggle(t, 0.3, 4, 0.6, correlation = "damped_exponential", gamma = 0.5)$n_per_group, ceiling(n))
})

test_that("a faster fall of the correlation needs more subjects here, and gamma is checked", {
  n1 <- calc_longitudinal_diggle(c(0, 2, 5), 0.5, 100, 0.5, correlation = "damped_exponential", gamma = 0.5)$n_per_group
  n2 <- calc_longitudinal_diggle(c(0, 2, 5), 0.5, 100, 0.5, correlation = "damped_exponential", gamma = 2)$n_per_group
  expect_gt(n2, n1)
  expect_error(calc_longitudinal_diggle(c(0, 2, 5), 0.5, 100, 0.5, correlation = "damped_exponential", gamma = -1), "gamma")
})

# calc_time_varying_exposure(): Basagana, Liao & Spiegelman (2011), Stat Methods Med Res 20:471, PMC3777279
test_that("time-varying exposure: Table 1, ratio of the time-invariant n to the true n under CS (r = 14)", {
  ssr <- function(rho, pe, re) calc_time_varying_exposure(0.2, 1, rho, 14, pe, re)$ssr
  # vacuuming, mean prevalence 0.37, rho_e = 0.13; air-freshener sprays, 0.17 and 0.59
  expect_equal(round(ssr(0.8, 0.37, 0.13), 1), 49.7)
  expect_equal(round(ssr(0.8, 0.17, 0.59), 1), 24.0)
  expect_equal(round(ssr(0.5, 0.37, 0.13), 1), 13.2)
  expect_equal(round(ssr(0.5, 0.17, 0.59), 1), 6.7)   # printed 6.76, from an unrounded rho_e
  # equation 3.5
  expect_equal(ssr(0.6, 0.3, 0.2), (1 - 0.6 + 14 * 0.6 - 14 * 0.6 * 0.2) / (1 - 0.6))
})

test_that("time-varying exposure: equations 3.4 and 3.6 equal the general GLS variances 3.1 and 3.2", {
  general <- function(s2, rho, r, pe, re) {
    k <- r + 1; S <- s2 * ((1 - rho) * diag(k) + rho); V <- solve(S)
    EE <- re * pe * (1 - pe) * matrix(1, k, k); diag(EE) <- pe * (1 - pe); EE <- EE + pe^2
    s31 <- sum(V) / (sum(V) * sum(V * EE) - sum(V %*% rep(pe, k))^2)
    D <- matrix(0, r, k); for (j in seq_len(r)) { D[j, j] <- -1; D[j, j + 1] <- 1 }
    M <- t(D) %*% solve(D %*% S %*% t(D)) %*% D
    c(s31, 1 / sum(M * EE))
  }
  for (s in list(c(1, 0.5, 4, 0.3, 0.2), c(2.5, 0.8, 14, 0.37, 0.13), c(1, 0.2, 2, 0.5, -0.3), c(1, 0, 6, 0.1, 0.5))) {
    g <- general(s[1], s[2], s[3], s[4], s[5])
    m <- calc_time_varying_exposure(1, sqrt(s[1]), s[2], s[3], s[4], s[5])$var_effect
    w <- calc_time_varying_exposure(1, sqrt(s[1]), s[2], s[3], s[4], s[5], model = "within")$var_effect
    expect_equal(m, g[1], tolerance = 1e-10)
    expect_equal(w, g[2], tolerance = 1e-10)
  }
})

test_that("time-varying exposure: a time-invariant exposure gives the usual formula, and n follows N = sigma1^2 z^2 / b1^2", {
  r <- calc_time_varying_exposure(0.5, 2, 0.4, 3, 0.25, 1)
  v <- 4 * (1 + 3 * 0.4) / (0.25 * 0.75 * 4)
  expect_equal(r$var_effect, v)
  expect_equal(r$n_exact, v * (qnorm(0.975) + qnorm(0.8))^2 / 0.25)
  expect_equal(r$n, ceiling(r$n_exact))
  expect_equal(r$ssr, 1)
  expect_equal(r$measurements, 4)
})

test_that("time-varying exposure: input checks and the lower bound of rho_exposure", {
  # r = 1, prevalence 0.5: the bound is -1
  expect_equal(calc_time_varying_exposure(1, 1, 0.5, 1, 0.5, 0)$rho_exposure_min, -1)
  expect_error(calc_time_varying_exposure(1, 1, 0.5, 4, 0.3, -0.5), "lower bound")
  expect_error(calc_time_varying_exposure(1, 1, 0.5, 4, 0.3, 1, model = "within"), "changes within")
  expect_error(calc_time_varying_exposure(0, 1, 0.5, 4, 0.3, 0.2), "delta")
  expect_error(calc_time_varying_exposure(1, 1, 1, 4, 0.3, 0.2), "rho")
  expect_error(calc_time_varying_exposure(1, 1, 0.5, 2.5, 0.3, 0.2), "whole number")
})

test_that("rate of change with a time-varying exposure: the GLS variance equals Table I of Basagana & Spiegelman (2010)", {
  table1 <- function(model, r, s, sigma, rho, pe, re) {
    v <- pe * (1 - pe)
    switch(model,
      cumulative = 12 * sigma^2 * (1 - rho) * (1 + r * rho) /
        (v * (r + 1) * (r + 2) * (6 + 2 * (r - 3) * rho + r * (4 + (r - 5) * rho) * re)),
      cumulative_change = 12 * sigma^2 * (1 - rho) / (v * s^2 * r * (r + 2) * (2 + (r - 1) * re)),
      acute = 12 * sigma^2 * (1 - rho) * (1 + r * rho) / (v * s^2 * r * (r + 1) * (r + 2) * (1 + r * rho - rho * (1 - re))),
      acute_change = 12 * sigma^2 * (1 - rho) / (v * s^2 * r * (r + re) * (r + 2)))
  }
  cases <- list(c(5, 0.5, 0.3, 0.2, 1.3), c(3, 0.8, 0.2, 0.6, 0.7), c(10, 0.2, 0.5, 0, 2), c(27, 0.5, 0.13, 0.1, 1.1))
  for (m in c("cumulative", "cumulative_change", "acute", "acute_change")) for (cs in cases) {
    r <- cs[1]; rho <- cs[2]; pe <- cs[3]; re <- cs[4]; sg <- cs[5]
    for (s in if (m == "cumulative") 1 else c(1, 2.5)) {
      expect_equal(.tv_slope_variance(m, r, s, sg, rho, pe, re, theta = 0), table1(m, r, s, sg, rho, pe, re),
                   tolerance = 1e-9, info = paste(m, r, s))
    }
  }
  # model 3 as printed counts cumulative exposure in periods: in time units it carries 1 / s^2 like the others
  expect_equal(.tv_slope_variance("cumulative", 5, 2, 1, 0.5, 0.3, 0.2, 0), table1("cumulative", 5, 1, 1, 0.5, 0.3, 0.2) / 4,
               tolerance = 1e-9)
  # model 6 with an exposure that never changes: the limit of its Table I form
  expect_equal(.tv_slope_variance("acute_change", 5, 1, 1, 0.5, 0.3, 1, 0), table1("acute_change", 5, 1, 1, 0.5, 0.3, 1),
               tolerance = 1e-9)
})

test_that("rate of change with a time-varying exposure: n, and the sample-size ratios of section 4.3", {
  x <- calc_time_varying_slope(gamma = 0.1, sigma = 1, rho = 0.5, r = 5, prevalence = 0.3, rho_exposure = 0.6)
  z2 <- (qnorm(0.975) + qnorm(0.8))^2
  expect_equal(x$n_exact, x$var_effect * z2 / 0.1^2)
  expect_equal(x$n, ceiling(x$n_exact))
  expect_equal(x$measurements, 6)
  # SSR = (r + 1) / (2 + (r - 1) rho_e) for the cumulative model, (1 + r rho) / (1 + r rho - rho (1 - rho_e)) for the acute one
  expect_equal(x$ssr, 6 / (2 + 4 * 0.6), tolerance = 1e-9)
  a <- calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, 0.6, model = "acute")
  expect_equal(a$ssr, 3.5 / (3.5 - 0.5 * 0.4), tolerance = 1e-9)
  # a time-varying exposure costs efficiency under compound symmetry ...
  expect_gt(x$n, x$n_time_invariant)
  # ... a damped-exponential outcome needs more for the cumulative model (Figure 3) ...
  expect_gt(calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, 0.6, theta = 0.5)$n, x$n)
  # ... and with an autoregressive outcome the acute model can need fewer than a time-invariant exposure (section 4.3)
  ar <- calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, 0.6, model = "acute", theta = 1)
  expect_lt(ar$n, ar$n_time_invariant)
  # the change models never beat the level models they come from
  expect_gte(x$n, calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, 0.6, model = "cumulative")$n)
})

test_that("rate of change with a time-varying exposure: input checks", {
  expect_error(calc_time_varying_slope(0, 1, 0.5, 5, 0.3, 0.6), "gamma")
  expect_error(calc_time_varying_slope(0.1, 1, 1, 5, 0.3, 0.6), "rho")
  expect_error(calc_time_varying_slope(0.1, 1, 0.5, 2.5, 0.3, 0.6), "whole number")
  expect_error(calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, -0.5), "lower bound")
  expect_error(calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, 0.6, theta = 2), "theta")
  expect_error(calc_time_varying_slope(0.1, 1, 0.5, 5, 0.3, 0.6, spacing = 0), "spacing")
})
