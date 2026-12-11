# MMRM with any correlation (or covariance) of the repeated measures and any missing-data pattern (GEN-71, the open half of the
# MMRM design beyond AR(1) with monotone dropout).
#
# Lu, Luo & Chen (2008): in a mixed model for repeated measures with an unstructured mean per arm and visit, the information about
# an arm's mean vector from one subject who is observed at the visits of pattern p is P_p' Sigma_p^{-1} P_p (P_p picks those
# visits, Sigma_p is their covariance). Averaged over the patterns, with the proportion of subjects pi_p in each,
# I = sum_p pi_p P_p' Sigma_p^{-1} P_p, and the variance of an estimated contrast c' mu (by default the mean at the last visit)
# is c' I^{-1} c / n. Missingness is assumed to be at random (it does not depend on the unobserved outcomes). With monotone
# dropout (the retention r_j of each visit) the patterns are "observed up to visit j" with pi_j = r_j - r_{j+1}, which is
# longpower::power.mmrm() exactly; with an AR(1) correlation it is the closed form of calc_mmrm_ar1(). Intermittent
# (non-monotone) patterns, such as a missed visit followed by a return, are given as rows of 0/1 with their proportions.
# The sample size uses the normal approximation, as Lu, Luo & Chen and longpower do.

.mmrm_info <- function(Sigma, patterns, prob) {
  J <- ncol(Sigma)
  info <- matrix(0, J, J)
  for (i in seq_len(nrow(patterns))) {
    obs <- which(patterns[i, ] == 1)
    if (!length(obs) || prob[i] == 0) next
    info[obs, obs] <- info[obs, obs] + prob[i] * solve(Sigma[obs, obs, drop = FALSE])
  }
  info
}

# monotone retention (non-increasing, r_1 = 1 not required) -> patterns "observed at visits 1..j" and their proportions
.mmrm_monotone_patterns <- function(r) {
  J <- length(r)
  pat <- t(vapply(seq_len(J), function(j) as.numeric(seq_len(J) <= j), numeric(J)))
  list(patterns = pat, prob = r - c(r[-1], 0), never = 1 - r[1])
}

.mmrm_check_patterns <- function(patterns, prob, J, label) {
  if (!is.matrix(patterns) || ncol(patterns) != J || !all(patterns %in% c(0, 1)))
    stop(sprintf("patterns must be a matrix of 0 (missing) and 1 (observed) with one column per visit (%d).", J), call. = FALSE)
  if (!is.numeric(prob) || length(prob) != nrow(patterns) || anyNA(prob) || any(prob < 0))
    stop(sprintf("%s must give a proportion (0 or more) for each row of patterns.", label), call. = FALSE)
  if (abs(sum(prob) - 1) > 1e-6) stop(sprintf("The proportions in %s must add up to 1 (they add up to %.4g).", label, sum(prob)), call. = FALSE)
}

#' Sample size for a mixed model of repeated measures with any correlation and any missing-data pattern
#'
#' The two-arm comparison of a contrast of visit means (by default the mean at the last visit) in a mixed model for repeated
#' measures (MMRM) with an unstructured mean per arm and visit, when subjects miss visits: by monotone dropout (the share
#' still observed at each visit) or by any pattern of missed visits with its proportion. The correlation between visits can
#' have any form (unstructured, compound symmetry, AR(1), Toeplitz), and the SD may differ between visits. Lu, Luo & Chen
#' (2008), generalized from the monotone case to any missing-data pattern; missing at random is assumed.
#'
#' @param delta Difference between the arms in the contrast (by default, the mean at the last visit), not 0
#' @param R Correlation matrix of the repeated measures (J x J, J >= 2 visits; symmetric, positive definite)
#' @param sigma SD of the outcome: one number, or one per visit (length J)
#' @param ra Retention of arm 1: the share still observed at each visit (length J, non-increasing, in (0, 1]); or NULL with
#'   `patterns`
#' @param rb Retention of arm 2; defaults to `ra` (with `ra`) or NULL
#' @param patterns Missing-data patterns instead of retention: a 0/1 matrix, one row per pattern and one column per visit (1 =
#'   observed); a row of zeros is a subject never measured
#' @param pa Proportion of arm 1's subjects with each pattern (adds up to 1)
#' @param pb Proportion of arm 2's subjects with each pattern; defaults to `pa`
#' @param sigma_b SD in arm 2 (one number or one per visit); defaults to `sigma`
#' @param lambda Allocation ratio n1 / n2 (> 0), as in `longpower::power.mmrm()`
#' @param contrast Weights of the visit means in the contrast tested (length J); NULL for the last visit
#' @param alpha Significance level (0, 1)
#' @param power Desired power (0, 1)
#' @param alternative "two.sided" or "one.sided"
#' @param test "z" (normal approximation, as `longpower::power.mmrm()`) or "t": the final test is a t test with N - 2 degrees
#'   of freedom, a small-sample correction that is exact for complete data and the last visit (then the size is that of
#'   [stats::power.t.test()]); with missing data the actual (Kenward-Roger) degrees of freedom are somewhat fewer
#' @return A `ss_result` list: n1, n2, n_total; inflation_1 and inflation_2 (variance of the contrast with the missing data
#'   divided by that with complete data, per arm); n_total_complete (the total with no missing data); achieved_power (normal
#'   approximation, at the rounded sizes); inputs.
#' @references Lu K, Luo X, Chen P-Y. Sample size estimation for repeated measures analysis in randomized clinical trials with
#'   missing data. Int J Biostat. 2008;4(1):Article 9. doi:10.2202/1557-4679.1098
#' @examples
#' # unstructured correlation, an intermittent missed visit 3 in 10% of each arm, dropout before visit 4 in another 15%
#' R <- matrix(c(1, .6, .5, .4, .6, 1, .6, .5, .5, .6, 1, .6, .4, .5, .6, 1), 4)
#' pat <- rbind(c(1, 1, 1, 1), c(1, 1, 0, 1), c(1, 1, 1, 0))
#' calc_mmrm_patterns(delta = 0.5, R = R, sigma = 1, patterns = pat, pa = c(0.75, 0.10, 0.15))
#' @export
calc_mmrm_patterns <- function(delta, R, sigma = 1, ra = NULL, rb = NULL, patterns = NULL, pa = NULL, pb = NULL, sigma_b = sigma,
                               lambda = 1, contrast = NULL, alpha = 0.05, power = 0.8,
                               alternative = c("two.sided", "one.sided"), test = c("z", "t")) {
  alternative <- match.arg(alternative)
  test <- match.arg(test)
  .validate_number(delta, "delta")
  if (delta == 0) stop("delta must be nonzero.", call. = FALSE)
  if (!is.matrix(R) || nrow(R) != ncol(R) || nrow(R) < 2 || anyNA(R))
    stop("R must be a square correlation matrix with one row per visit (at least 2).", call. = FALSE)
  J <- nrow(R)
  if (max(abs(R - t(R))) > 1e-8 || any(abs(diag(R) - 1) > 1e-8) || any(abs(R) > 1))
    stop("R must be symmetric, with 1 on the diagonal and correlations between -1 and 1.", call. = FALSE)
  if (min(eigen(R, symmetric = TRUE, only.values = TRUE)$values) <= 1e-10)
    stop("R is not positive definite: these correlations cannot occur together.", call. = FALSE)
  for (s in list(sigma, sigma_b)) {
    if (!is.numeric(s) || !(length(s) %in% c(1, J)) || anyNA(s) || any(s <= 0))
      stop(sprintf("sigma and sigma_b must be positive: one number, or one per visit (%d).", J), call. = FALSE)
  }
  .validate_positive(lambda, "lambda")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  if (is.null(contrast)) contrast <- c(rep(0, J - 1), 1)
  if (!is.numeric(contrast) || length(contrast) != J || anyNA(contrast) || all(contrast == 0))
    stop(sprintf("contrast must give a weight to each visit (%d), not all 0.", J), call. = FALSE)

  if (!is.null(ra)) {
    if (!is.null(patterns)) stop("Give either retention (ra, rb) or patterns (with pa, pb), not both.", call. = FALSE)
    if (is.null(rb)) rb <- ra
    for (r in list(ra, rb)) {
      if (!is.numeric(r) || length(r) != J || anyNA(r) || any(r <= 0) || any(r > 1))
        stop(sprintf("ra and rb must give the share observed at each visit (%d values, each in (0, 1]).", J), call. = FALSE)
      if (any(diff(r) > 1e-12)) stop("Retention cannot rise from one visit to the next (ra, rb); use patterns for returns.", call. = FALSE)
    }
    ma <- .mmrm_monotone_patterns(ra); mb <- .mmrm_monotone_patterns(rb)
    pat_a <- rbind(ma$patterns, 0); prob_a <- c(ma$prob, ma$never)
    pat_b <- rbind(mb$patterns, 0); prob_b <- c(mb$prob, mb$never)
  } else {
    if (is.null(patterns) || is.null(pa)) stop("Give the retention (ra) or the missing-data patterns with their proportions (patterns, pa).", call. = FALSE)
    if (is.null(pb)) pb <- pa
    .mmrm_check_patterns(patterns, pa, J, "pa")
    .mmrm_check_patterns(patterns, pb, J, "pb")
    pat_a <- pat_b <- patterns; prob_a <- pa; prob_b <- pb
  }

  cov_of <- function(s) { s <- rep_len(s, J); outer(s, s) * R }
  Sa <- cov_of(sigma); Sb <- cov_of(sigma_b)
  var_unit <- function(S, pat, prob, label) {
    info <- .mmrm_info(S, pat, prob)
    used <- which(contrast != 0)
    if (min(eigen(info, symmetric = TRUE, only.values = TRUE)$values) <= 1e-10) {
      seen <- colSums(pat[prob > 0, , drop = FALSE]) > 0
      stop(sprintf("In %s, visit %s is never observed: its mean cannot be estimated.", label,
                   paste(which(!seen), collapse = ", ")), call. = FALSE)
    }
    drop(t(contrast) %*% solve(info, contrast))
  }
  va <- var_unit(Sa, pat_a, prob_a, "arm 1"); vb <- var_unit(Sb, pat_b, prob_b, "arm 2")
  va0 <- drop(t(contrast) %*% Sa %*% contrast); vb0 <- drop(t(contrast) %*% Sb %*% contrast)

  z_a <- if (alternative == "two.sided") stats::qnorm(1 - alpha / 2) else stats::qnorm(1 - alpha)
  zz <- (z_a + stats::qnorm(power))^2 / delta^2
  # Var = va / n1 + vb / n2 with n1 = lambda n2
  n1 <- (va + lambda * vb) * zz
  n2 <- n1 / lambda
  n1c <- (va0 + lambda * vb0) * zz
  # small-sample correction: the final test is a t test with N - 2 degrees of freedom (exact for complete data and the
  # contrast of the last visit: then this is power.t.test()); the sizes keep the ratio lambda
  t_power <- function(m1, m2) {
    df <- m1 + m2 - 2
    ncp <- abs(delta) / sqrt(va / m1 + vb / m2)
    if (alternative == "two.sided") {
      q <- stats::qt(1 - alpha / 2, df)
      stats::pt(q, df, ncp, lower.tail = FALSE) + stats::pt(-q, df, ncp)
    } else stats::pt(stats::qt(1 - alpha, df), df, ncp, lower.tail = FALSE)
  }
  if (test == "t") {
    f <- function(m2) t_power(lambda * m2, m2) - power
    hi <- max(n2, 2 / lambda, 2) * 2 + 10
    while (f(hi) < 0) hi <- hi * 2
    n2 <- stats::uniroot(f, c(max(n2, 1.5 / min(lambda, 1)), hi), tol = 1e-10)$root
    n1 <- lambda * n2
  }
  N1 <- ceiling(n1 - 1e-9); N2 <- ceiling(n2 - 1e-9)
  achieved <- if (test == "t") t_power(N1, N2) else stats::pnorm(abs(delta) / sqrt(va / N1 + vb / N2) - z_a)

  new_ss_result(list(
    n1 = N1, n2 = N2, n_total = N1 + N2,
    inflation_1 = va / va0, inflation_2 = vb / vb0,
    n_total_complete = ceiling(n1c - 1e-9) + ceiling(n1c / lambda - 1e-9),
    achieved_power = achieved,
    inputs = list(delta = delta, R = R, sigma = sigma, ra = ra, rb = rb, patterns = if (is.null(ra)) patterns else NULL,
                  pa = if (is.null(ra)) pa else NULL, pb = if (is.null(ra)) pb else NULL, sigma_b = sigma_b, lambda = lambda,
                  contrast = contrast, alpha = alpha, power = power, alternative = alternative, test = test)
  ))
}

#' Correlation matrix of repeated measures from a named structure
#'
#' A helper for [calc_mmrm_patterns()]: the J x J correlation matrix of compound symmetry (the same correlation between any two
#' visits), AR(1) (rho to the power of the distance in visits, or in time with `times`) or Toeplitz (one correlation per distance).
#' @param J Number of visits (>= 2)
#' @param structure "cs", "ar1" or "toeplitz"
#' @param rho The correlation (cs, ar1), or the correlations at distance 1, 2, ..., J - 1 (toeplitz)
#' @param times Visit times for "ar1" (default 1, ..., J)
#' @return A J x J matrix
#' @examples
#' mmrm_correlation(4, "ar1", 0.6)
#' @export
mmrm_correlation <- function(J, structure = c("cs", "ar1", "toeplitz"), rho, times = seq_len(J)) {
  structure <- match.arg(structure)
  if (!is.numeric(J) || length(J) != 1 || J < 2 || J != round(J)) stop("J must be a whole number, 2 or more.", call. = FALSE)
  if (!is.numeric(rho) || anyNA(rho) || any(abs(rho) >= 1)) stop("rho must be between -1 and 1.", call. = FALSE)
  lag <- abs(outer(seq_len(J), seq_len(J), "-"))
  R <- switch(structure,
    cs = { if (length(rho) != 1) stop("rho must be one number for compound symmetry.", call. = FALSE); m <- matrix(rho, J, J); diag(m) <- 1; m },
    ar1 = {
      if (length(rho) != 1) stop("rho must be one number for AR(1).", call. = FALSE)
      if (length(times) != J) stop("times must have one value per visit.", call. = FALSE)
      rho^abs(outer(times, times, "-"))
    },
    toeplitz = {
      if (length(rho) != J - 1) stop(sprintf("rho must give the correlation at each distance 1 to %d.", J - 1), call. = FALSE)
      matrix(c(1, rho)[lag + 1], J, J)
    })
  R
}
