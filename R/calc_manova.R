# Pure calculation function for MANOVA / Hotelling's two-sample T-squared
# test sample size. No Shiny dependency here so this is directly
# unit-testable (see tests/testthat).
#
# No installed package provides a two-group Hotelling's T-squared
# sample-size function (checked: no Hotelling/MANOVA-specific package is
# installed in this sandbox), so this reimplements the standard
# noncentral-F approach directly (Rencher, Methods of Multivariate
# Analysis; the same general framework this project's own docs/SDD.md
# already names for this item, Vonesh & Schork 1986): Hotelling's T^2
# test for two independent groups on p response variables converts
# exactly to an F test with df1 = p, df2 = 2n-p-1 (equal group size n),
# and noncentrality lambda = (n/2) * D^2, where D^2 is the squared
# Mahalanobis distance between the two population mean vectors
# (D^2 = delta' Sigma^-1 delta, delta = mu1 - mu2, Sigma = the common
# covariance matrix) -- the multivariate generalization of Cohen's d^2.

#' Sample size for a two-group Hotelling's T-squared test (MANOVA special
#' case: comparing two groups on p response variables jointly)
#'
#' Verified two ways. (1) Algebraic reduction: at p = 1, this formula
#' collapses EXACTLY to the ordinary two-independent-samples t-test
#' (D^2 = Cohen's d^2, lambda = (n/2)*d^2 is precisely the noncentral-t/F
#' relationship pwr::pwr.t.test() itself uses) -- confirmed by direct
#' comparison: d = 0.5, alpha = 0.05, power = 0.80 gives n = 63.766 from
#' both this formula and pwr::pwr.t.test(), bit-for-bit identical. (2)
#' Monte Carlo simulation for a genuine multivariate case (p = 3,
#' correlated response variables, a real two-sample Hotelling's T^2 test
#' computed from simulated data): D^2 = 0.1243, alpha = 0.05,
#' power = 0.80 gives n = 178/group, and 5,000 simulated replicates at
#' that n give an empirical power of 0.8068, closely matching the 0.80
#' target.
#'
#' @param p Number of response (outcome) variables measured jointly
#'   (whole number >= 1; use the Means module's two-independent-means
#'   design for p = 1)
#' @param d2 Squared Mahalanobis distance between the two group mean
#'   vectors (> 0) -- the multivariate generalization of Cohen's d^2,
#'   i.e. delta' Sigma^-1 delta where delta is the vector of mean
#'   differences and Sigma is the (assumed common) covariance matrix
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @return list(n_per_group, n_total, achieved_power, inputs)
#' @examples
#' calc_manova_hotelling(p = 1, d2 = 0.25, alpha = 0.05, power = 0.8)
#' @export
calc_manova_hotelling <- function(p, d2, alpha = 0.05, power = 0.8) {
  if (!is.numeric(p) || length(p) != 1 || is.na(p) || p < 1 || p != round(p)) {
    stop("p must be a single whole number, at least 1 (use the Means module's two independent means design for p = 1).")
  }
  .validate_positive(d2, "d2")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  power_given_n <- function(n) {
    df1 <- p
    df2 <- 2 * n - p - 1
    if (df2 <= 0) return(NA_real_)
    lambda <- (n / 2) * d2
    fcrit <- qf(alpha, df1, df2, lower.tail = FALSE)
    pf(fcrit, df1, df2, ncp = lambda, lower.tail = FALSE)
  }

  n_lower <- p + 2
  n_upper <- 1e7
  if (!is.finite(power_given_n(n_upper)) || power_given_n(n_upper) < power) {
    stop("No feasible sample size for these inputs (effect size likely too small).")
  }

  n <- ceiling(uniroot(function(n) power_given_n(n) - power, c(n_lower, n_upper))$root)

  new_ss_result(list(
    n_per_group = n,
    n_total = n * 2,
    achieved_power = power_given_n(n),
    inputs = list(p = p, d2 = d2, alpha = alpha, power = power)
  ))
}

# ---------------------------------------------------------------------------------------------------------------------------------
# k groups: the global MANOVA test (GEN-73). The population matrices stand in for the sample ones: B is the between-group
# covariance of the means (equal group shares) and Sigma the within-group covariance, and phi_1..phi_s are the eigenvalues of
# Sigma^-1 B (s = min(p, k - 1)). The chosen statistic gives an effect size f^2 (Pillai's trace V: V / (s - V); Wilks' lambda:
# Lambda^(-1/g) - 1 with Rao's g; the Hotelling-Lawley trace: T / s) and power comes from the noncentral F distribution of the
# usual F approximation, with noncentrality N x s x f^2 (N x g x f^2 for Wilks): the "O'Brien-Shieh" form of G*Power and Shieh
# (2003), which multiplies by the total N rather than by df2 as Muller & Peterson (1984) did. It is exact in the two special
# cases: one outcome gives the one-way ANOVA F test (lambda = N f^2), two groups Hotelling's T^2 (lambda = n D^2 / 2). Simulations
# of the MANOVA test (tests/testthat/test-calc_manova_k.R) agree within a few percentage points; Muller & Peterson's form was a
# little further off in them.

.manova_k_power <- function(phi, p, k, n, test, alpha, N = n * k) {
  q <- k - 1; s <- min(p, q)
  df1 <- p * q
  if (test == "pillai") {
    v <- sum(phi / (1 + phi)); f2 <- v / (s - v); df2 <- s * (N - k - p + s); mult <- s
  } else if (test == "wilks") {
    g <- if (p^2 + q^2 - 5 > 0) sqrt((p^2 * q^2 - 4) / (p^2 + q^2 - 5)) else 1
    f2 <- prod(1 / (1 + phi))^(-1 / g) - 1; df2 <- g * ((N - k) - (p - q + 1) / 2) - (p * q - 2) / 2; mult <- g
  } else {
    f2 <- sum(phi) / s; df2 <- s * (N - k - p - 1) + 2; mult <- s
  }
  if (!is.finite(df2) || df2 <= 0) return(list(power = NA_real_, df1 = df1, df2 = df2, ncp = NA_real_))
  ncp <- f2 * N * mult
  list(power = stats::pf(stats::qf(1 - alpha, df1, df2), df1, df2, ncp = ncp, lower.tail = FALSE), df1 = df1, df2 = df2, ncp = ncp)
}

#' Sample size for a one-way MANOVA comparing k groups on p outcomes (global test)
#'
#' The power of the overall test that k group mean vectors are equal. The population means and covariance matrix give the
#' population value of the chosen statistic (Pillai's trace, Wilks' lambda or the Hotelling-Lawley trace), turned into an effect
#' size f^2; power comes from the noncentral F distribution of the usual F approximation with noncentrality N x s x f^2 (the
#' O'Brien-Shieh form used by G*Power; Shieh 2003). It reduces exactly to the one-way ANOVA F test for one outcome and to
#' Hotelling's T-squared for two groups; simulations of the MANOVA test agree within a few percentage points (see the tests).
#'
#' @param means Matrix of expected means, one row per group (k >= 2 rows) and one column per outcome (p >= 1 columns)
#' @param sd Standard deviations of the outcomes: one value for all, or one per outcome (> 0)
#' @param rho Common correlation between two outcomes in a person, above -1 / (p - 1) and below 1; ignored when `sigma` is given
#' @param sigma Optional p x p covariance matrix of the outcomes within a group (replaces `sd` and `rho`)
#' @param test `"pillai"` (default), `"wilks"` or `"hotelling_lawley"`
#' @param alpha Significance level (0, 1)
#' @param power Desired power (0, 1)
#' @param allocation Optional relative group sizes, one per group (e.g. `c(1, 1, 2)`); NULL for equal groups. The effect
#'   matrix B then weights each group by its share of the sample, and the groups are whole numbers (each rounded up).
#' @return A `ss_result` list: n_per_group (one number for equal groups, the size of each group otherwise), n_total,
#'   achieved_power, df1, df2, pillai_v (population Pillai's trace), eigenvalues (of Sigma^-1 B), inputs.
#' @references Shieh G. A comparative study of power and sample size calculations for multivariate general linear models.
#'   Multivariate Behav Res. 2003;38(3):285-307. doi:10.1207/S15327906MBR3803_01. Muller KE, Peterson BL. Practical methods for
#'   computing power in testing the multivariate general linear hypothesis. Comput Stat Data Anal. 1984;2:143-158.
#' @examples
#' m <- rbind(c(0, 0, 0), c(0.3, 0.2, 0.1), c(0.5, 0.1, 0.4), c(0.1, 0.4, 0.2))
#' calc_manova_k_groups(m, sd = 1, rho = 0.4)
#' @export
calc_manova_k_groups <- function(means, sd = 1, rho = 0, sigma = NULL, test = c("pillai", "wilks", "hotelling_lawley"),
                                 alpha = 0.05, power = 0.8, allocation = NULL) {
  test <- match.arg(test)
  if (!is.numeric(means) || !is.matrix(means) || anyNA(means)) {
    stop("means must be a numeric matrix: one row per group, one column per outcome.", call. = FALSE)
  }
  k <- nrow(means); p <- ncol(means)
  if (k < 2) stop("means needs at least two rows (groups).", call. = FALSE)
  if (is.null(sigma)) {
    if (!is.numeric(sd) || anyNA(sd) || any(sd <= 0) || !(length(sd) %in% c(1, p))) {
      stop(sprintf("sd must be positive: one value, or one for each of the %d outcomes.", p), call. = FALSE)
    }
    .validate_number(rho, "rho")
    if (p > 1 && (rho <= -1 / (p - 1) || rho >= 1)) {
      stop(sprintf("rho must be above %s and below 1 for %d outcomes.", format(signif(-1 / (p - 1), 3)), p), call. = FALSE)
    }
    sd <- rep_len(sd, p)
    r <- matrix(rho, p, p); diag(r) <- 1
    sigma <- r * outer(sd, sd)
  } else if (!is.matrix(sigma) || any(dim(sigma) != p) || anyNA(sigma) || max(abs(sigma - t(sigma))) > 1e-9) {
    stop(sprintf("sigma must be a symmetric %d x %d covariance matrix.", p, p), call. = FALSE)
  }
  ev <- eigen(sigma, symmetric = TRUE, only.values = TRUE)$values
  if (min(ev) <= 1e-10 * max(ev)) stop("The covariance matrix of the outcomes must be positive definite.", call. = FALSE)
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  if (!is.null(allocation)) {
    if (!is.numeric(allocation) || length(allocation) != k || anyNA(allocation) || any(allocation <= 0))
      stop(sprintf("allocation must give a positive relative size for each of the %d groups.", k), call. = FALSE)
    if (max(allocation) / min(allocation) < 1 + 1e-12) allocation <- NULL
  }
  # eigenvalues of Sigma^-1 B, B the between-group matrix with each group weighted by its share w of the sample
  eig_of <- function(w) {
    mu <- colSums(means * w)
    b <- crossprod(sweep(means, 2, mu) * sqrt(w))
    phi <- sort(Re(eigen(solve(sigma, b), only.values = TRUE)$values), decreasing = TRUE)[seq_len(min(p, k - 1))]
    pmax(phi, 0)
  }
  phi <- eig_of(rep(1 / k, k))
  if (sum(phi) < 1e-12) stop("The group means are all equal: there is no difference to detect.", call. = FALSE)
  key <- if (test == "hotelling_lawley") "hl" else test
  if (!is.null(allocation)) {
    w0 <- allocation / sum(allocation)
    sizes <- function(N) ceiling(N * w0 - 1e-9)
    at <- function(N) { ni <- sizes(N); .manova_k_power(eig_of(ni / sum(ni)), p, k, NA, key, alpha, N = sum(ni)) }
    pwN <- function(N) at(N)$power
    lo <- k
    while (is.na(pwN(lo + 1))) lo <- lo + 1
    hi <- lo + 1
    while (pwN(hi) < power) { lo <- hi; hi <- hi * 2; if (hi > 1e8) stop("More than 100 million would be needed.", call. = FALSE) }
    while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (pwN(mid) >= power) hi <- mid else lo <- mid }
    ni <- sizes(hi); out <- at(hi)
    return(new_ss_result(list(
      n_per_group = ni, n_total = sum(ni), achieved_power = out$power, df1 = out$df1, df2 = out$df2,
      pillai_v = sum(eig_of(ni / sum(ni)) / (1 + eig_of(ni / sum(ni)))), eigenvalues = eig_of(ni / sum(ni)),
      inputs = list(means = means, sigma = sigma, test = test, alpha = alpha, power = power, allocation = allocation)
    )))
  }
  pw <- function(n) .manova_k_power(phi, p, k, n, key, alpha)$power
  lo <- 1
  while (is.na(pw(lo + 1))) lo <- lo + 1   # smallest n with positive error degrees of freedom is lo + 1
  hi <- lo + 1
  while (pw(hi) < power) { lo <- hi; hi <- hi * 2; if (hi > 1e7) stop("More than 10 million per group would be needed.", call. = FALSE) }
  while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (pw(mid) >= power) hi <- mid else lo <- mid }
  out <- .manova_k_power(phi, p, k, hi, key, alpha)
  new_ss_result(list(
    n_per_group = hi, n_total = hi * k, achieved_power = out$power, df1 = out$df1, df2 = out$df2,
    pillai_v = sum(phi / (1 + phi)), eigenvalues = phi,
    inputs = list(means = means, sigma = sigma, test = test, alpha = alpha, power = power)
  ))
}
