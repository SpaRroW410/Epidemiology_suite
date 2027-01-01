# Pure calculation function for Pearson correlation sample size.
# No Shiny dependency here so this is directly unit-testable (see
# tests/testthat). Wraps pwr::pwr.r.test() rather than reimplementing the
# underlying math (project convention).

#' Sample size to detect a Pearson correlation
#'
#' Equal to pwr::pwr.r.test() (Cohen 1988), using the Fisher z' transformation. `n_exact` is the size from the exact distribution of r
#' when both variables are normally distributed (Hotelling 1953), for the usual test of zero correlation: usually the
#' same as `n`, sometimes one less, and one more in some cases with a power of 99%.
#'
#' @param r Expected correlation coefficient (-1, 1), != 0
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n, n_exact, inputs)
#' @references Hotelling H. New light on the correlation coefficient and its transforms. J R Stat Soc B. 1953;15(2):193-225.
#'   doi:10.1111/j.2517-6161.1953.tb00135.x
#' @examples
#' calc_correlation(r = 0.3, alpha = 0.05, power = 0.8, alternative = "two.sided")
#' @export
calc_correlation <- function(r, alpha = 0.05, power = 0.8,
                              alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (!is.numeric(r) || length(r) != 1 || is.na(r) || r <= -1 || r >= 1) {
    stop("r must be a single number strictly between -1 and 1.")
  }
  if (isTRUE(all.equal(r, 0))) stop("r must not be zero (no effect to detect).")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  fit <- .cf_pwr_r_test(r = r, sig.level = alpha, power = power,
                          alternative = alternative)

  new_ss_result(list(
    n = ceiling(fit$n),
    n_exact = .cor_n_exact(abs(r), alpha, power, two_sided = alternative == "two.sided", start = ceiling(fit$n)),
    inputs = list(r = r, alpha = alpha, power = power, alternative = alternative)
  ))
}

# The exact distribution of r for bivariate normal data (GEN-66, 1 Jan 2027; Hotelling 1953), on the scale z = atanh(r),
# where it is nearly normal. The hypergeometric series converges fast (its argument is at most 1 and n is in the denominator).
.cor_density_z <- function(z, rho, n) {
  r <- tanh(z)
  x <- (1 + rho * r) / 2
  term <- total <- rep(1, length(z))
  for (k in 0:500) {
    term <- term * (k + 0.5)^2 / ((n - 0.5 + k) * (k + 1)) * x
    total <- total + term
    if (max(term) < 1e-14 * max(total)) break
  }
  total * exp(log(n - 2) + lgamma(n - 1) - 0.5 * log(2 * pi) - lgamma(n - 0.5) + (n - 1) / 2 * log1p(-rho^2) -
                (n - 2) * log(cosh(z)) - (n - 1.5) * log1p(-rho * r))
}
# P(R > r0) when the correlation is rho
.cor_upper <- function(r0, rho, n) {
  mid <- atanh(rho)
  from <- atanh(r0)
  reach <- (if (n > 12) 14 else 40) / sqrt(n - 3)
  area <- function(a, b) if (b > a) stats::integrate(.cor_density_z, a, b, rho = rho, n = n, rel.tol = 1e-8)$value else 0
  if (from < mid) area(max(from, mid - reach), mid) + area(mid, mid + reach) else area(from, from + reach)
}
# Power of the t test of zero correlation with n pairs, for a true correlation rho > 0
.cor_power_exact <- function(n, rho, alpha, two_sided = TRUE) {
  t <- stats::qt(1 - alpha / (1 + two_sided), n - 2)
  r0 <- t / sqrt(n - 2 + t^2)
  .cor_upper(r0, rho, n) + if (two_sided) .cor_upper(r0, -rho, n) else 0
}
.cor_n_exact <- function(rho, alpha, power, two_sided, start) {
  enough <- function(n) .cor_power_exact(n, rho, alpha, two_sided) >= power
  n <- max(4, start)
  if (enough(n)) while (n > 4 && enough(n - 1)) n <- n - 1 else while (!enough(n)) n <- n + 1
  n
}

#' Sample size to compare two independent Pearson correlations
#'
#' Closed-form (Cohen 1988): Cohen's q effect size via the Fisher z'
#' transformation of each correlation, then the standard two-sample
#' normal-test sample size formula for a known-variance difference,
#' n = 2 ((z_alpha + z_beta) / q)^2 + 3 per group: each group's z' has variance
#' 1 / (n - 3). (Up to version 1.1.1 the factor 2 was missing, which is the size for
#' comparing one group with a known correlation; two groups of that size had
#' about 50% power instead of 80%.) No
#' dedicated function exists in pwr for this two-sample case (only
#' pwr::pwr.r.test() for a single correlation against zero), so this is
#' reimplemented directly from the closed-form algebra rather than a
#' package wrap.
#'
#' @param r1 Expected correlation in group 1 (-1, 1)
#' @param r2 Expected correlation in group 2 (-1, 1); must differ from r1
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n_per_group, n_total, q, inputs)
#' @examples
#' calc_correlation_two_independent(r1 = 0.89, r2 = 0.76, alpha = 0.05, power = 0.9)
#' @export
calc_correlation_two_independent <- function(r1, r2, alpha = 0.05, power = 0.8,
                                              alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (!is.numeric(r1) || length(r1) != 1 || is.na(r1) || r1 <= -1 || r1 >= 1) {
    stop("r1 must be a single number strictly between -1 and 1.")
  }
  if (!is.numeric(r2) || length(r2) != 1 || is.na(r2) || r2 <= -1 || r2 >= 1) {
    stop("r2 must be a single number strictly between -1 and 1.")
  }
  if (isTRUE(all.equal(r1, r2))) stop("r1 and r2 must differ (no effect to detect).")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  q <- abs(atanh(r1) - atanh(r2))
  z_alpha <- if (identical(alternative, "two.sided")) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  z_beta <- qnorm(power)
  n <- 2 * ((z_alpha + z_beta) / q)^2 + 3

  new_ss_result(list(
    n_per_group = ceiling(n),
    n_total = 2 * ceiling(n),
    q = q,
    inputs = list(r1 = r1, r2 = r2, alpha = alpha, power = power, alternative = alternative)
  ))
}

#' Sample size for a point-biserial correlation (continuous outcome vs. a
#' naturally dichotomous grouping variable)
#'
#' A point-biserial correlation is mathematically a Pearson correlation
#' between a continuous variable and a 0/1-coded variable, and testing it
#' against zero is equivalent to a two-independent-samples t-test on the
#' continuous variable across the two groups (Cohen 1988, ch. 2) -- so
#' this converts r to Cohen's d via the standard large-sample identity
#' d = 2r/sqrt(1-r^2) (equal group sizes) and reuses
#' pwr::pwr.t.test() -- already a project dependency (the Means module's
#' two-independent-means design) -- rather than a separate approximate
#' Fisher-z-based formula. Verified: the r <-> d conversion was
#' independently confirmed by simulating data at a target r and checking
#' that the resulting slope/correlation recover the intended value.
#'
#' @param r Expected point-biserial correlation (-1, 1), != 0
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n_per_group, n_total, d, inputs)
#' @examples
#' calc_correlation_point_biserial(r = 0.5, alpha = 0.05, power = 0.8)
#' @export
calc_correlation_point_biserial <- function(r, alpha = 0.05, power = 0.8,
                                             alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (!is.numeric(r) || length(r) != 1 || is.na(r) || r <= -1 || r >= 1) {
    stop("r must be a single number strictly between -1 and 1.")
  }
  if (isTRUE(all.equal(r, 0))) stop("r must not be zero (no effect to detect).")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  d <- 2 * r / sqrt(1 - r^2)
  fit <- .cf_pwr_t_test(d = abs(d), sig.level = alpha, power = power,
                          type = "two.sample", alternative = alternative)
  n_per_group <- ceiling(fit$n)

  new_ss_result(list(
    n_per_group = n_per_group,
    n_total = n_per_group * 2,
    d = d,
    inputs = list(r = r, alpha = alpha, power = power, alternative = alternative)
  ))
}

#' Sample size for a simple linear regression slope (bivariate regression
#' coefficient significantly different from zero)
#'
#' Testing whether a simple (one-predictor) linear regression slope
#' differs from zero is mathematically identical to testing whether the
#' Pearson correlation between the predictor and outcome differs from
#' zero -- the standard identity r = b*SDx/SDy (equivalently
#' b = r*SDy/SDx) connects the raw-scale slope to the standardized
#' correlation (see e.g. Kutner, Nachtsheim, Neter & Li, Applied Linear
#' Statistical Models). This converts the user's raw-scale inputs to r
#' and reuses pwr::pwr.r.test() -- already a project dependency -- rather
#' than a separate regression-specific formula, since the two tests are
#' exactly equivalent for a single predictor (not an approximation).
#' Verified by simulation: generating data with a known slope/SDx/SDy
#' recovers both the intended slope and the predicted r.
#'
#' @param slope Expected/assumed regression slope (!= 0)
#' @param sd_x Standard deviation of the predictor X (> 0)
#' @param sd_y Standard deviation of the outcome Y (> 0)
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n, r, inputs)
#' @examples
#' calc_regression_slope(slope = 0.5, sd_x = 2, sd_y = 4, alpha = 0.05, power = 0.8)
#' @export
calc_regression_slope <- function(slope, sd_x, sd_y, alpha = 0.05, power = 0.8,
                                   alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  .validate_number(slope, "slope")
  if (isTRUE(all.equal(slope, 0))) stop("slope must not be zero (no effect to detect).")
  .validate_positive(sd_x, "sd_x")
  .validate_positive(sd_y, "sd_y")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  r <- slope * sd_x / sd_y
  if (abs(r) >= 1) {
    stop("the implied correlation r = slope * sd_x / sd_y must be strictly between -1 and 1 -- check that slope, sd_x and sd_y are on consistent scales.")
  }

  fit <- .cf_pwr_r_test(r = r, sig.level = alpha, power = power, alternative = alternative)

  new_ss_result(list(
    n = ceiling(fit$n),
    r = r,
    inputs = list(slope = slope, sd_x = sd_x, sd_y = sd_y, alpha = alpha,
                  power = power, alternative = alternative)
  ))
}

#' Sample size for a partial correlation (controlling for k covariates)
#'
#' Testing a partial correlation r_yx.z (the correlation between Y and X
#' after controlling for a set of k covariates Z) uses the same Fisher z'
#' transformation as an ordinary (zero-order) correlation, but the
#' standard error of z' loses one degree of freedom per covariate
#' controlled for: SE(z') = 1/sqrt(n-k-3) instead of 1/sqrt(n-3) (Cohen
#' 1988, ch. 3 -- Cohen's own power tables for partial correlation are
#' read off the *same* table as zero-order correlation, just entered with
#' n' = n - k). Equivalently, this is the standard zero-order-correlation
#' sample size (pwr::pwr.r.test()) plus k additional subjects to pay for
#' the covariates. Verified by simulation: generating data with a known
#' partial correlation (via residualizing X and Y on k simulated
#' covariates) and fitting a multiple regression of Y on X and the
#' covariates recovers empirical power matching the target closely at
#' the computed n.
#'
#' @param r Expected partial correlation (-1, 1), != 0
#' @param k Number of covariates being controlled for (>= 1, whole number)
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n, inputs)
#' @examples
#' calc_correlation_partial(r = 0.3, k = 2, alpha = 0.05, power = 0.8)
#' @export
calc_correlation_partial <- function(r, k, alpha = 0.05, power = 0.8,
                                      alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (!is.numeric(r) || length(r) != 1 || is.na(r) || r <= -1 || r >= 1) {
    stop("r must be a single number strictly between -1 and 1.")
  }
  if (isTRUE(all.equal(r, 0))) stop("r must not be zero (no effect to detect).")
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 1 || k != round(k)) {
    stop("k must be a single whole number, at least 1.")
  }
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  fit <- .cf_pwr_r_test(r = r, sig.level = alpha, power = power, alternative = alternative)

  new_ss_result(list(
    n = ceiling(fit$n) + k,
    inputs = list(r = r, k = k, alpha = alpha, power = power, alternative = alternative)
  ))
}

#' Sample size to compare two dependent (overlapping) Pearson correlations
#' sharing one common variable
#'
#' Tests whether r_yx1 (the correlation between Y and X1) differs from
#' r_yx2 (the correlation between Y and X2), when both are measured on the
#' SAME sample -- e.g. "is a new biomarker more strongly correlated with
#' disease severity than the old biomarker, measured in the same
#' patients?" -- which needs a different formula than
#' calc_correlation_two_independent() above (that function assumes two
#' separate, unrelated samples). This is Steiger (1980)'s Fisher
#' z'-transformation test (eq. 14-15 in the original paper) for two
#' correlations that share one index in common: the two Fisher z' values
#' are correlated with each other (since both involve Y), with asymptotic
#' covariance c depending on the third pairwise correlation r_x1x2 between
#' the two predictors themselves. The sample-size formula solves the
#' resulting Z-test (Z = (z_yx1 - z_yx2) * sqrt(n-3) / sqrt(2 - 2c)) for n
#' directly, since c does not depend on n.
#'
#' Verified two ways: (1) this Fisher-z Z-statistic reproduces
#' psych::r.test()'s own exact raw-r t-statistic implementation of
#' Steiger's original formula (which itself reproduces Steiger (1980)'s
#' own classic textbook example -- r_yx1=.4, r_yx2=.5, r_x1x2=.1, n=103 ->
#' t=-0.89 -- exactly) within 0.01 of the t-value across n=50 to n=5000,
#' confirming the covariance term c is correct; (2) 5,000-replicate Monte
#' Carlo simulation, generating trivariate normal data at r_yx1=0.4,
#' r_yx2=0.6, r_x1x2=0.3 and testing each replicate with the exact
#' psych::r.test() t-test, gives an empirical power of 0.816 at the
#' computed n=183 (target power 0.80).
#'
#' The "non-overlapping" case (two correlations that share NO variable) is
#' calc_correlation_two_nonoverlap().
#'
#' @param r_yx1 Expected correlation between Y and X1 (-1, 1)
#' @param r_yx2 Expected correlation between Y and X2 (-1, 1); must differ from r_yx1
#' @param r_x1x2 Expected correlation between X1 and X2 (-1, 1)
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n, c, inputs)
#' @examples
#' calc_correlation_two_dependent(r_yx1 = 0.4, r_yx2 = 0.6, r_x1x2 = 0.3, alpha = 0.05, 
#'     power = 0.8)
#' @export
calc_correlation_two_dependent <- function(r_yx1, r_yx2, r_x1x2, alpha = 0.05, power = 0.8,
                                            alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  if (!is.numeric(r_yx1) || length(r_yx1) != 1 || is.na(r_yx1) || r_yx1 <= -1 || r_yx1 >= 1) {
    stop("r_yx1 must be a single number strictly between -1 and 1.")
  }
  if (!is.numeric(r_yx2) || length(r_yx2) != 1 || is.na(r_yx2) || r_yx2 <= -1 || r_yx2 >= 1) {
    stop("r_yx2 must be a single number strictly between -1 and 1.")
  }
  if (!is.numeric(r_x1x2) || length(r_x1x2) != 1 || is.na(r_x1x2) || r_x1x2 <= -1 || r_x1x2 >= 1) {
    stop("r_x1x2 must be a single number strictly between -1 and 1.")
  }
  if (isTRUE(all.equal(r_yx1, r_yx2))) stop("r_yx1 and r_yx2 must differ (no effect to detect).")
  determinant <- 1 - r_yx1^2 - r_yx2^2 - r_x1x2^2 + 2 * r_yx1 * r_yx2 * r_x1x2
  if (determinant <= 0) {
    stop("r_yx1, r_yx2 and r_x1x2 are not a valid correlation matrix for three variables (the implied 3x3 correlation matrix is not positive definite) -- check the three values are mutually consistent.")
  }
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  z1 <- atanh(r_yx1)
  z2 <- atanh(r_yx2)
  rbar2 <- (r_yx1^2 + r_yx2^2) / 2
  c_term <- (r_x1x2 * (1 - 2 * rbar2) - 0.5 * rbar2 * (1 - 2 * rbar2 - r_x1x2^2)) / (1 - rbar2)^2

  z_alpha <- if (identical(alternative, "two.sided")) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  z_beta <- qnorm(power)
  n <- ((z_alpha + z_beta) * sqrt(2 - 2 * c_term) / abs(z1 - z2))^2 + 3

  new_ss_result(list(
    n = ceiling(n),
    c = c_term,
    inputs = list(r_yx1 = r_yx1, r_yx2 = r_yx2, r_x1x2 = r_x1x2, alpha = alpha,
                  power = power, alternative = alternative)
  ))
}

#' Sample size to compare two dependent, non-overlapping Pearson correlations
#'
#' Tests whether r_jk (between variables j and k) differs from r_hm (between h and m) when all four variables are measured on the
#' SAME sample and the two correlations share no variable -- for example, is the correlation between a test and its outcome at
#' baseline different from the correlation between two other measures at follow-up? The two Fisher z values are correlated through
#' the four cross correlations r_jh, r_jm, r_kh, r_km. Steiger (1980)'s form (as implemented in the R package cocor, which is used
#' only to check this function): with r_p = (r_jk + r_hm) / 2, the covariance of the two Fisher z values is
#' c = \[(r_jh - r_p r_kh)(r_km - r_kh r_p) + (r_jm - r_jh r_p)(r_kh - r_p r_jh) + (r_jh - r_jm r_p)(r_km - r_p r_jm) +
#' (r_jm - r_p r_km)(r_kh - r_km r_p)\] / \[2 (1 - r_p^2)^2\], and Z = (z_jk - z_hm) sqrt(n - 3) / sqrt(2 - 2c).
#' The sample size solves Z for n. The tests compare Z with cocor's Steiger statistic and the power with a simulation.
#'
#' `test` picks the test to be used in the analysis; they differ only in the correlation used for r_p in c. Steiger (1980) pools
#' r_p = (r_jk + r_hm) / 2; Silver, Hittner & May (2004) use the back-transformed mean Fisher z, r_p = tanh((z_jk + z_hm) / 2);
#' Raghunathan, Rosenthal & Rubin (1996) use the two correlations themselves (r_jk in the place of the first r_p of each product and
#' r_hm in the second; the denominator is 2 (1 - r_jk^2)(1 - r_hm^2)), which is Dunn & Clark's (1969) statistic. That last
#' covariance is the asymptotic covariance of the two Fisher z values at the planned correlations, so it gives the spread of the
#' statistic under the alternative: n = ((z_alpha sqrt(2 - 2 c_test) + z_beta sqrt(2 - 2 c_1)) / |z_jk - z_hm|)^2 + 3, with c_1
#' the Raghunathan covariance. All three statistics equal cocor's to 10 digits.
#'
#' @param r_jk Expected correlation between j and k (-1, 1)
#' @param r_hm Expected correlation between h and m (-1, 1); must differ from r_jk
#' @param r_jh,r_jm,r_kh,r_km Expected correlations between the two pairs (-1, 1)
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @param test The test of the analysis: "steiger1980" (default), "silver2004" or "raghunathan1996".
#' @return list(n, c (the covariance the test uses), c_alternative (the covariance under the alternative), test, inputs)
#' @examples
#' calc_correlation_two_nonoverlap(r_jk = 0.6, r_hm = 0.4, r_jh = 0.3, r_jm = 0.2,
#'     r_kh = 0.2, r_km = 0.3)
#' @export
calc_correlation_two_nonoverlap <- function(r_jk, r_hm, r_jh, r_jm, r_kh, r_km, alpha = 0.05, power = 0.8,
                                            alternative = c("two.sided", "less", "greater"),
                                            test = c("steiger1980", "silver2004", "raghunathan1996")) {
  alternative <- match.arg(alternative)
  test <- match.arg(test)
  rs <- c(r_jk = r_jk, r_hm = r_hm, r_jh = r_jh, r_jm = r_jm, r_kh = r_kh, r_km = r_km)
  for (nm in names(rs)) {
    x <- rs[[nm]]
    if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= -1 || x >= 1) stop(sprintf("%s must be a single number strictly between -1 and 1.", nm))
  }
  if (isTRUE(all.equal(r_jk, r_hm))) stop("r_jk and r_hm must differ (no effect to detect).")
  R <- matrix(c(1, r_jk, r_jh, r_jm,
                r_jk, 1, r_kh, r_km,
                r_jh, r_kh, 1, r_hm,
                r_jm, r_km, r_hm, 1), 4, 4)
  if (min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) <= 1e-8)
    stop("The six correlations are not a valid correlation matrix for four variables (it is not positive definite) -- check that the values are consistent with each other.")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  # covariance of the two Fisher z values with correlations a and b in the places of r_jk and r_hm (cocor's forms)
  cov_z <- function(a, b) ((r_jh - a * r_kh) * (r_km - r_kh * b) + (r_jm - r_jh * b) * (r_kh - a * r_jh) +
                             (r_jh - r_jm * b) * (r_km - a * r_jm) + (r_jm - a * r_km) * (r_kh - r_km * b)) / (2 * (1 - a^2) * (1 - b^2))
  r_p <- switch(test, steiger1980 = (r_jk + r_hm) / 2, silver2004 = tanh((atanh(r_jk) + atanh(r_hm)) / 2), NA_real_)
  c_term <- if (test == "raghunathan1996") cov_z(r_jk, r_hm) else cov_z(r_p, r_p)
  c_alt <- cov_z(r_jk, r_hm)
  if (c_term >= 1 || c_alt >= 1) stop("The correlations imply a covariance of the two Fisher z values of 1 or more; check that they are consistent.")
  z_alpha <- if (identical(alternative, "two.sided")) qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  n <- ((z_alpha * sqrt(2 - 2 * c_term) + qnorm(power) * sqrt(2 - 2 * c_alt)) / abs(atanh(r_jk) - atanh(r_hm)))^2 + 3
  new_ss_result(list(
    n = ceiling(n), c = c_term, c_alternative = c_alt, test = test,
    inputs = list(r_jk = r_jk, r_hm = r_hm, r_jh = r_jh, r_jm = r_jm, r_kh = r_kh, r_km = r_km, alpha = alpha, power = power,
                  alternative = alternative, test = test)
  ))
}

# Asymptotic relative efficiency of Spearman's rank correlation coefficient
# relative to Pearson's r under bivariate normality: 9/pi^2 ~ 0.9119
# (Hotelling & Pabst 1936; the precise constant used here is from Fieller,
# Hartley & Pearson 1957, who derive it via the same Fisher z'-type
# transformation this app's own calc_correlation() already uses). A
# rank-based test needs n / (9/pi^2) = n * pi^2/9 subjects to match the
# power of the parametric Pearson test at the same effect size when the
# data really are bivariate normal -- exactly the same style of ARE
# shortcut already used by calc_kruskal_wallis() (3/pi relative to
# one-way ANOVA) and calc_friedman() ((3/pi)*k/(k+1) relative to
# RM-ANOVA) in calc_nonparametric.R.
.ARE_SPEARMAN_NORMAL <- 9 / pi^2

#' Sample size to detect a Spearman rank correlation
#'
#' No installed package provides a closed-form Spearman's-rho-specific
#' sample-size formula (unlike Kendall's tau, which `TrialSize::
#' Nonpara.Independ()` covers directly -- see the Nonparametric Tests
#' module). This instead uses the checklist's own suggested approach for
#' this item: solve the equivalent Pearson-correlation n via this app's
#' own already-verified `calc_correlation()`, then inflate it by the
#' classical asymptotic relative efficiency of Spearman's rho relative to
#' Pearson's r under bivariate normality (9/pi^2), the same ARE-inflation
#' pattern already used by `calc_kruskal_wallis()`/`calc_friedman()`.
#'
#' @param r Expected Spearman rank correlation coefficient (-1, 1), != 0
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param alternative "two.sided", "less", or "greater"
#' @return list(n, n_pearson, are, inputs)
#' @examples
#' calc_correlation_spearman(r = 0.3, alpha = 0.05, power = 0.8)
#' @export
calc_correlation_spearman <- function(r, alpha = 0.05, power = 0.8,
                                       alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative)
  base <- calc_correlation(r = r, alpha = alpha, power = power, alternative = alternative)

  new_ss_result(list(
    n = ceiling(base$n / .ARE_SPEARMAN_NORMAL),
    n_pearson = base$n,
    are = .ARE_SPEARMAN_NORMAL,
    inputs = list(r = r, alpha = alpha, power = power, alternative = alternative)
  ))
}
