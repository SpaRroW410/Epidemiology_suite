test_that("calc_roc_auc matches pROC's own worked example (aSAH S100B biomarker)", {
  # auc=0.73, alpha=.05, power=.95, kappa=1.7 -> ncases=29.67, ncontrols=50.44
  # (ceiling 30/51).
  res <- calc_roc_auc(auc = 0.73, alpha = 0.05, power = 0.95, kappa = 1.7)
  expect_equal(res$n_cases, 30)
  expect_equal(res$n_controls, 51)
  expect_equal(res$n_total, 81)
})

test_that("pROC::power.roc.test backend reproduces the aSAH real-data power exactly", {
  # ncases=41, ncontrols=72, auc=0.73 (the real aSAH/S100B numbers) ->
  # power = 0.9897453.
  fit <- pROC::power.roc.test(ncases = 41, ncontrols = 72, auc = 0.73, sig.level = 0.05)
  expect_equal(round(fit$power, 7), 0.9897453)
})

test_that("calc_roc_auc rejects invalid inputs", {
  expect_error(calc_roc_auc(auc = 0.5), "between 0.5 and 1")
  expect_error(calc_roc_auc(auc = 1), "between 0.5 and 1")
  expect_error(calc_roc_auc(auc = 0.73, kappa = -1), "positive")
})

test_that("calc_compare_two_aucs matches Obuchowski & McClish (1997) Example 2 (partial AUC)", {
  # A1=2.6, B1=1, A2=1.9, B2=1, rn=ra=0.6, delta=0.037, FPR range [0,0.2]
  # -- pROC's own documentation example, sourced from the paper itself.
  # Raw ncases=ncontrols=107.02; this calculator's always-round-up
  # convention gives 108 (the package's own doc rounds to the nearest
  # whole number, 107, for illustration -- both describe the same raw
  # computation).
  res <- calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6,
                                delta = 0.037, alpha = 0.05, power = 0.8,
                                fpr11 = 0, fpr12 = 0.2, fpr21 = 0, fpr22 = 0.2)
  expect_equal(res$n_cases, 108)
  expect_equal(res$n_controls, 108)
  expect_equal(res$n_total, 216)
})

test_that("calc_compare_two_aucs matches the full-AUC version of the same scenario", {
  # Same binormal parameters, no partial-AUC restriction -- pROC's own
  # computation (verified directly against pROC::power.roc.test()).
  res <- calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6,
                                delta = 0.037, alpha = 0.05, power = 0.8)
  expect_equal(res$n_cases, 166)
  expect_equal(res$n_controls, 166)
  expect_equal(res$n_total, 332)

  # Round-trip self-consistency: power at that n should be ~0.80.
  fit <- pROC::power.roc.test(
    list(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6, delta = 0.037),
    power = NULL, sig.level = 0.05, ncases = res$n_cases
  )
  expect_true(abs(fit$power - 0.8) < 0.01)
})

test_that("calc_compare_two_aucs respects the kappa (control:case) ratio", {
  res <- calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6,
                                delta = 0.037, alpha = 0.05, power = 0.8, kappa = 2)
  expect_equal(round(res$n_controls / res$n_cases), 2)
})

test_that("calc_compare_two_aucs rejects invalid inputs", {
  expect_error(calc_compare_two_aucs(A1 = 2.6, B1 = -1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6, delta = 0.037), "positive")
  expect_error(calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 1.5, ra = 0.6, delta = 0.037), "\\[-1, 1\\]")
  expect_error(calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6, delta = 0), "non-zero")
  expect_error(calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6, delta = 0.037, fpr11 = 0), "all provided")
  expect_error(calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6, delta = 0.037,
                                      fpr11 = 0, fpr12 = 0.2, fpr21 = 0, fpr22 = 1.5), "\\[0, 1\\]")
})

# calc_compare_two_aucs_unpaired(): Hanley & McNeil (1982) variance, independent samples
test_that("unpaired AUCs: the closed form, by hand", {
  v <- function(a, k) (a / (2 - a) - a^2) / k + (2 * a^2 / (1 + a) - a^2)
  for (k in c(1, 2)) {
    r <- calc_compare_two_aucs_unpaired(0.7, 0.8, kappa = k)
    n <- (qnorm(0.975) * sqrt(2 * v(0.75, k)) + qnorm(0.8) * sqrt(v(0.7, k) + v(0.8, k)))^2 / 0.1^2
    expect_equal(r$n_cases_exact, n, tolerance = 1e-10)
    expect_equal(r$n_cases, ceiling(n))
    expect_equal(r$n_controls, ceiling(k * ceiling(n)))
    expect_equal(r$n_total, 2 * (r$n_cases + r$n_controls))
  }
  expect_equal(calc_compare_two_aucs_unpaired(0.7, 0.8)$n_cases, 185)
  # symmetric in the two AUCs
  expect_equal(calc_compare_two_aucs_unpaired(0.8, 0.7)$n_cases, 185)
})

test_that("unpaired AUCs: the per-case variance is the large-sample limit of Hanley & McNeil's SE", {
  hm <- function(A, na, nn) {
    Q1 <- A / (2 - A); Q2 <- 2 * A^2 / (1 + A)
    (A * (1 - A) + (na - 1) * (Q1 - A^2) + (nn - 1) * (Q2 - A^2)) / (na * nn)
  }
  n <- 1e7
  for (A in c(0.6, 0.75, 0.9)) for (k in c(0.5, 1, 3)) {
    v <- (A / (2 - A) - A^2) / k + (2 * A^2 / (1 + A) - A^2)
    expect_equal(n * hm(A, n, k * n), v, tolerance = 1e-5)
  }
})

test_that("unpaired AUCs: simulated power of the z test at the calculated n (binormal scores)", {
  skip_on_cran()
  auc <- function(x, y) (sum(rank(c(x, y))[seq_along(x)]) - length(x) * (length(x) + 1) / 2) / (length(x) * length(y))
  hm <- function(A, na, nn) {
    Q1 <- A / (2 - A); Q2 <- 2 * A^2 / (1 + A)
    (A * (1 - A) + (na - 1) * (Q1 - A^2) + (nn - 1) * (Q2 - A^2)) / (na * nn)
  }
  n <- calc_compare_two_aucs_unpaired(0.7, 0.8)$n_cases
  withr::local_seed(20261209)
  rej <- replicate(2000, {
    d1 <- sqrt(2) * qnorm(0.7); d2 <- sqrt(2) * qnorm(0.8)
    a1 <- auc(rnorm(n, d1), rnorm(n)); a2 <- auc(rnorm(n, d2), rnorm(n))
    abs(a2 - a1) / sqrt(hm(a1, n, n) + hm(a2, n, n)) > qnorm(0.975)
  })
  expect_gt(mean(rej), 0.77)
  expect_lt(mean(rej), 0.85)
})

test_that("unpaired AUCs: input checks", {
  expect_error(calc_compare_two_aucs_unpaired(0.4, 0.8), "auc1")
  expect_error(calc_compare_two_aucs_unpaired(0.7, 1), "auc2")
  expect_error(calc_compare_two_aucs_unpaired(0.7, 0.7), "differ")
})
