# Dunnett for proportions (GEN-77): the integrals against mvtnorm, the published table and simulated trials.

test_that("the critical values are Dunnett's (table, mvtnorm, unequal arms)", {
  expect_equal(vapply(2:4, function(k) .dunnett_crit_z(k, 1, 0.05), 0), c(2.212, 2.349, 2.442), tolerance = 5e-4)
  skip_if_not_installed("mvtnorm")
  for (a in list(c(3, 1), c(3, 2), c(5, sqrt(5)))) for (two in c(TRUE, FALSE)) {
    R <- matrix(1 / (1 + a[2]), a[1], a[1]); diag(R) <- 1
    c0 <- .dunnett_crit_z(a[1], a[2], 0.05, two)
    set.seed(1)
    inside <- mvtnorm::pmvnorm(if (two) rep(-c0, a[1]) else rep(-Inf, a[1]), rep(c0, a[1]), corr = R, abseps = 1e-5)
    expect_equal(as.numeric(inside), 0.95, tolerance = 2e-4)
  }
})

test_that("the joint powers equal the multivariate normal probabilities, arms on both sides of the control included", {
  skip_if_not_installed("mvtnorm")
  p0 <- 0.5; p <- c(0.35, 0.65, 0.7); n <- 120; n0 <- 200; crit <- 2.3
  V <- diag(p * (1 - p) / n) + p0 * (1 - p0) / n0
  pb <- (n * p + n0 * p0) / (n + n0)
  e <- crit * sqrt(pb * (1 - pb) * (1 / n + 1 / n0))
  set.seed(2)
  any <- 1 - mvtnorm::pmvnorm(-e, e, mean = p - p0, sigma = V, abseps = 1e-5)
  all <- mvtnorm::pmvnorm(c(-Inf, e[2], e[3]), c(-e[1], Inf, Inf), mean = p - p0, sigma = V, abseps = 1e-5)
  expect_equal(.dunnett_prop_power(n, n0, p0, p, crit, "any")$power, as.numeric(any), tolerance = 5e-4)
  expect_equal(.dunnett_prop_power(n, n0, p0, p, crit, "all")$power, as.numeric(all), tolerance = 5e-4)
})

test_that("worked example, and the n is the smallest that reaches the power", {
  r <- calc_multiplicity_dunnett_prop(0.3, rep(0.45, 3))
  expect_equal(c(r$n_per_active_arm, r$n_control, r$n_total, r$n_bonferroni, r$n_total_sqrt_k), c(211, 211, 844, 217, 791))
  expect_null(r$notes)
  for (target in c("each", "any", "all")) {
    r <- calc_multiplicity_dunnett_prop(0.3, c(0.45, 0.5), target = target)
    pw <- function(n) .dunnett_prop_power(n, n, 0.3, c(0.45, 0.5), r$critical_value, target)$power
    expect_gte(pw(r$n_per_active_arm), 0.8)
    expect_lt(pw(r$n_per_active_arm - 1), 0.8)
    expect_gte(r$n_bonferroni, r$n_per_active_arm)
  }
  r <- calc_multiplicity_dunnett_prop(0.3, rep(0.45, 3), ratio = sqrt(3))
  expect_equal(c(r$n_per_active_arm, r$n_control, r$n_total), c(167, 290, 791))
})

test_that("simulated trials: the power asked for, and the family-wise error", {
  skip_on_cran()
  B <- 20000
  z <- function(r, p) {
    n <- r$n_per_active_arm; n0 <- r$n_control
    x0 <- stats::rbinom(B, n0, r$inputs$p_control) / n0
    vapply(p, function(q) {
      x <- stats::rbinom(B, n, q) / n
      pb <- (n * x + n0 * x0) / (n + n0)
      (x - x0) / sqrt(pb * (1 - pb) * (1 / n + 1 / n0))
    }, numeric(B))
  }
  set.seed(77)
  for (a in list(list(0.3, rep(0.45, 3), 1, "each"), list(0.3, c(0.3, 0.3, 0.45), 1, "any"), list(0.5, c(0.35, 0.65, 0.7), 2, "all"))) {
    r <- calc_multiplicity_dunnett_prop(a[[1]], a[[2]], ratio = a[[3]], target = a[[4]])
    hit <- abs(z(r, a[[2]])) > r$critical_value
    got <- switch(a[[4]], each = min(colMeans(hit)), any = mean(rowSums(hit) > 0), all = mean(rowSums(hit) == ncol(hit)))
    expect_lt(abs(got - 0.8), 0.015)
    expect_lt(abs(mean(rowSums(abs(z(r, rep(a[[1]], length(a[[2]])))) > r$critical_value) > 0) - 0.05), 0.007)
  }
})

test_that("few events give a warning; impossible requests are refused", {
  expect_match(calc_multiplicity_dunnett_prop(0.05, c(0.25, 0.3))$notes, "events")
  expect_error(calc_multiplicity_dunnett_prop(0.3, 0.45), "2 to 20 arms")
  expect_error(calc_multiplicity_dunnett_prop(0.3, c(0.3, 0.45)), "at least one comparison")
  expect_error(calc_multiplicity_dunnett_prop(0.3, c(0.3, 0.3), target = "any"), "must differ")
  expect_error(calc_multiplicity_dunnett_prop(0.5, c(0.4, 0.6), alternative = "one.sided"), "same side")
  expect_error(calc_multiplicity_dunnett_prop(0.3, c(0.45, 0.5), ratio = 0), "positive")
})

test_that("the page gives the function's result, takes percentages and refuses fractions", {
  shiny::testServer(mod_multiplicity_server, {
    session$setInputs(design = "dunnett_prop", m = 4, alpha = 5, power = 80, p_control = 30, p_active = "45, 45 45%", ratio_dp = 1,
                      target_dp = "each", side_dp = "two.sided")
    expect_equal(result()$value$n_per_active_arm, 211)
    expect_match(output$result$html, "211 in each of the 3 active arms and 211 controls (844 total)", fixed = TRUE)
    session$setInputs(p_active = "0.45, 0.45")
    expect_false(result()$ok)
    expect_match(result()$message, "45, 45 instead of 0.45, 0.45")
  })
})
