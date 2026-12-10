# Pure closed-form (one 1-D numerical integral) calculation functions for
# meta-analysis power: the probability that a planned meta-analysis of k
# studies, each of a given per-study size, detects a true summary effect
# under a fixed-effect OR random-effects model, accounting for between-
# study heterogeneity (I-squared). Reimplements the Hedges & Pigott (2004)/
# Jackson & Turner (2017) power formulas underlying `metapower::mpower()`,
# read from that package's own source (installed via the github.com/cran
# mirror as a verification oracle only -- not a runtime dependency, per
# this project's vendoring policy) and verified bit-for-bit against it
# across all three effect-size types it supports (Cohen's d, correlation
# r, and odds ratio via a 2x2 table) and both one- and two-tailed tests.

#' Per-study sampling variance for a meta-analysis effect size
#' @keywords internal
#' @noRd
.meta_power_variance <- function(study_size, effect_size, es_type, con_table = NULL) {
  if (es_type == "d") {
    (study_size / 2 + study_size / 2) / ((study_size / 2) * (study_size / 2)) +
      (effect_size^2) / (2 * (study_size / 2 + study_size / 2))
  } else if (es_type == "r") {
    1 / (study_size - 3)
  } else {
    (1 / con_table[1]) + (1 / con_table[2]) + (1 / con_table[3]) + (1 / con_table[4])
  }
}

#' @keywords internal
.meta_power_integrand <- function(x, z, df, ncp, i2) {
  x * pnorm(z * x - ncp * sqrt(1 - i2)) * dchisq(df * x^2, df)
}

#' CDF of the random-effects summary-effect test statistic (Jackson & Turner 2017)
#' @keywords internal
#' @noRd
.meta_power_cdf <- function(t, k, ncp, i2) {
  df <- k - 1
  constant <- sqrt(1 - i2)
  part1 <- pgamma(df * (1 - i2) / 2, df / 2) * pnorm((t - ncp) * constant)
  part2 <- 2 * df * stats::integrate(.meta_power_integrand, z = t, df = df, ncp = ncp, i2 = i2,
                                      lower = constant, upper = Inf, rel.tol = 1e-14)$value
  part1 + part2
}

#' Fixed- and random-effects power for a planned meta-analysis
#'
#' Computes the probability of detecting a true summary effect of the
#' given size in a meta-analysis of k studies, each contributing the given
#' per-study sample size, under both a fixed-effect model (assumes zero
#' between-study heterogeneity) and a random-effects model (accounts for
#' heterogeneity via I-squared) -- Hedges & Pigott (2004) and its
#' random-effects generalization, Jackson & Turner (2017).
#'
#' @param effect_size True summary effect size. For es_type = "d", Cohen's
#'   d; for "r", the correlation coefficient (-1, 1) (internally converted
#'   to Fisher's z); ignored for "or" (derived instead from con_table)
#' @param study_size Number of participants per study (> 3 for es_type =
#'   "r"; split evenly between two arms for "d")
#' @param k Total number of studies in the meta-analysis (whole number >= 2)
#' @param i2 Heterogeneity (I-squared), the proportion of total variance
#'   due to between-study differences, \[0, 1)
#' @param es_type Effect size metric: "d" (Cohen's d), "r" (correlation),
#'   or "or" (odds ratio, requires con_table)
#' @param test_type "two-tailed" or "one-tailed"
#' @param alpha Significance level (Type I error), (0,1)
#' @param con_table For es_type = "or" only: a length-4 numeric vector
#'   c(a,b,c,d) for a single representative 2x2 table (exposed-with-event,
#'   unexposed-with-event, exposed-without-event, unexposed-without-event),
#'   used to derive the log odds ratio and its variance
#' @return list(fixed_power, random_power, effect_size_used, variance, inputs)
#' @examples
#' calc_meta_analysis_power(effect_size = 0.2, study_size = 10, k = 10, i2 = 0.5, 
#'     es_type = "d")
#' @export
calc_meta_analysis_power <- function(effect_size = NULL, study_size, k, i2, es_type = c("d", "r", "or"),
                                      test_type = c("two-tailed", "one-tailed"),
                                      alpha = 0.05, con_table = NULL) {
  es_type <- match.arg(es_type)
  test_type <- match.arg(test_type)

  .validate_positive(study_size, "study_size")
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 2 || k != round(k)) {
    stop("k (number of studies) must be a single whole number >= 2.")
  }
  if (!is.numeric(i2) || length(i2) != 1 || is.na(i2) || i2 < 0 || i2 >= 1) {
    stop("i2 must be a single number in [0, 1).")
  }
  .validate_unit_interval(alpha, "alpha")

  if (es_type == "or") {
    if (is.null(con_table) || length(con_table) != 4 || any(is.na(con_table)) || any(con_table <= 0)) {
      stop("con_table must be a length-4 vector of positive cell counts c(a, b, c, d) for es_type = 'or'.")
    }
    if (round(study_size) != sum(con_table)) {
      stop("study_size must equal the sum of con_table's four cells for es_type = 'or'.")
    }
    effect_size_used <- log((con_table[1] * con_table[4]) / (con_table[2] * con_table[3]))
    variance <- round(.meta_power_variance(study_size, effect_size_used, es_type, con_table), 3)
  } else if (es_type == "r") {
    if (is.null(effect_size) || !is.numeric(effect_size) || length(effect_size) != 1 ||
          is.na(effect_size) || effect_size <= -1 || effect_size >= 1) {
      stop("effect_size must be a single number in (-1, 1) for es_type = 'r'.")
    }
    if (study_size <= 3) stop("study_size must be > 3 for es_type = 'r'.")
    effect_size_used <- round(0.5 * log((1 + effect_size) / (1 - effect_size)), 2)
    variance <- .meta_power_variance(study_size, effect_size_used, es_type)
  } else {
    if (is.null(effect_size) || !is.numeric(effect_size) || length(effect_size) != 1 || is.na(effect_size)) {
      stop("effect_size must be a single number for es_type = 'd'.")
    }
    effect_size_used <- effect_size
    variance <- .meta_power_variance(study_size, effect_size_used, es_type)
  }

  c_alpha <- if (test_type == "two-tailed") qnorm(1 - alpha / 2) else qnorm(1 - alpha)
  ncp <- effect_size_used / sqrt(variance / k)

  if (test_type == "two-tailed") {
    fixed_power <- (1 - pnorm(c_alpha - ncp)) + pnorm(-c_alpha - ncp)
    random_power <- 1 - (.meta_power_cdf(c_alpha, k, ncp, i2) - .meta_power_cdf(-c_alpha, k, ncp, i2))
  } else {
    fixed_power <- 1 - pnorm(c_alpha - ncp)
    random_power <- 1 - .meta_power_cdf(c_alpha, k, ncp, i2)
  }

  new_ss_result(list(
    fixed_power = fixed_power,
    random_power = random_power,
    effect_size_used = effect_size_used,
    variance = variance,
    inputs = list(effect_size = effect_size, study_size = study_size, k = k, i2 = i2,
                  es_type = es_type, test_type = test_type, alpha = alpha, con_table = con_table)
  ))
}

#' Required number of studies (k) for a target meta-analysis power
#'
#' Searches for the smallest k reaching the target power, under either the
#' fixed-effect or random-effects model, holding effect size, per-study
#' size, and heterogeneity fixed.
#'
#' @param power Target power (0,1)
#' @param model "random" (accounts for heterogeneity -- the more realistic,
#'   typically conservative default) or "fixed" (assumes zero heterogeneity)
#' @return list(k, achieved_power, model, inputs)
#' @inheritParams calc_meta_analysis_power
#' @examples
#' calc_meta_analysis_k(effect_size = 0.3, study_size = 25, i2 = 0.4, es_type = "d", 
#'     power = 0.8, model = "random")
#' @export
calc_meta_analysis_k <- function(effect_size = NULL, study_size, i2, es_type = c("d", "r", "or"),
                                  test_type = c("two-tailed", "one-tailed"),
                                  alpha = 0.05, power = 0.8, con_table = NULL,
                                  model = c("random", "fixed")) {
  es_type <- match.arg(es_type)
  test_type <- match.arg(test_type)
  model <- match.arg(model)
  .validate_unit_interval(power, "power")

  power_at_k <- function(k) {
    res <- calc_meta_analysis_power(effect_size = effect_size, study_size = study_size, k = k,
                                     i2 = i2, es_type = es_type, test_type = test_type,
                                     alpha = alpha, con_table = con_table)
    if (model == "random") res$random_power else res$fixed_power
  }

  k_lo <- 2
  k_hi <- 4
  while (power_at_k(k_hi) < power) {
    k_lo <- k_hi
    k_hi <- k_hi * 2
    if (k_hi > 2000) {
      stop("No feasible number of studies found up to 2000 -- the effect size is likely too small relative to the heterogeneity and per-study size.")
    }
  }
  for (i in 1:14) {
    mid <- round((k_lo + k_hi) / 2)
    if (mid == k_lo || mid == k_hi) break
    if (power_at_k(mid) >= power) k_hi <- mid else k_lo <- mid
  }

  new_ss_result(list(
    k = k_hi,
    achieved_power = power_at_k(k_hi),
    model = model,
    inputs = list(effect_size = effect_size, study_size = study_size, i2 = i2, es_type = es_type,
                  test_type = test_type, alpha = alpha, power = power, con_table = con_table)
  ))
}

#' Network meta-analysis: effective sample size, information fraction and power of one comparison
#'
#' Thorlund and Mills (2012): the evidence for a comparison A vs. B in a network is its direct (head-to-head) evidence plus,
#' for each common comparator C, the indirect evidence through C, whose **effective sample size** is
#' n_AC n_BC / (n_AC + n_BC) (the number of patients in a head-to-head meta-analysis that would give the same precision).
#' With heterogeneity, each sample size is first penalized by its "lack of homogeneity", n (1 - I^2) (the direct evidence too).
#' The total is compared with the sample size a head-to-head meta-analysis would need, N = C (z_(1-alpha/2) + z_(1-beta))^2 V / d^2
#' (C = 4 for two arms 1:1; for a binary outcome V = pbar (1 - pbar) and d the risk difference, for a continuous one V = SD^2 and d
#' the mean difference), giving the information fraction n / N and the power Phi(sqrt(n / N) (z_(1-alpha/2) + z_(1-beta)) -
#' z_(1-alpha/2)). Paths through two or more comparators ("weak links") add little and are left out, as the paper advises.
#'
#' @param n_direct Patients in the head-to-head trials of A vs. B (0 if none).
#' @param i2_direct Heterogeneity (I-squared) of the head-to-head evidence, \[0, 1).
#' @param n_ac,n_bc Patients in the trials of A vs. C and of B vs. C, one value per common comparator C (vectors of the same length;
#'   empty or NULL when there is no indirect evidence).
#' @param i2_ac,i2_bc Heterogeneity (I-squared) of those comparisons, \[0, 1); recycled to the length of `n_ac`.
#' @param required_n The sample size a head-to-head meta-analysis would need; or NULL to work it out from `p1` and `p2` (binary) or
#'   `mean_diff` and `sd` (continuous) with `alpha` and `power`.
#' @param p1,p2 Expected proportions with the two treatments (binary outcome).
#' @param mean_diff,sd Smallest important mean difference and the standard deviation (continuous outcome).
#' @param alpha Two-sided significance level.
#' @param power Power the required sample size is planned for.
#' @return A named list of class `ss_result` with `n_effective` (total, no heterogeneity penalty), `n_effective_penalized`,
#'   `required_n`, `information_fraction`, `information_fraction_penalized`, `power_achieved`, `power_achieved_penalized`,
#'   `n_indirect` and `n_indirect_penalized` (one per common comparator) and `inputs`.
#' @references Thorlund K, Mills EJ. Sample size and power considerations in network meta-analysis. Syst Rev 2012;1:41.
#'   doi:10.1186/2046-4053-1-41
#' @examples
#' # Thorlund & Mills (2012), smoking cessation, combination NRT vs. low-dose NRT: 1,664 patients head to head;
#' # through inert control 19,929 (I2 63%) and 1,848 (I2 0%); 15% quit on control, 22.5% on low-dose NRT, 26% on the new one
#' calc_meta_nma_power(n_direct = 1664, n_ac = 19929, i2_ac = 0.63, n_bc = 1848, i2_bc = 0,
#'                     p1 = 0.225, p2 = 0.26, alpha = 0.05, power = 0.9)
#' @export
calc_meta_nma_power <- function(n_direct = 0, i2_direct = 0, n_ac = NULL, n_bc = NULL, i2_ac = 0, i2_bc = 0, required_n = NULL,
                                p1 = NULL, p2 = NULL, mean_diff = NULL, sd = NULL, alpha = 0.05, power = 0.9) {
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  if (!is.numeric(n_direct) || length(n_direct) != 1 || is.na(n_direct) || n_direct < 0) stop("n_direct must be a number >= 0.", call. = FALSE)
  i2_ok <- function(x, label) if (!is.numeric(x) || anyNA(x) || any(x < 0 | x >= 1)) stop(sprintf("%s must be in [0, 1).", label), call. = FALSE)
  i2_ok(i2_direct, "i2_direct")
  k <- length(n_ac)
  if (length(n_bc) != k) stop("Give n_ac and n_bc for every common comparator (the same number of each).", call. = FALSE)
  if (k > 0) {
    if (any(!is.finite(n_ac) | !is.finite(n_bc) | n_ac <= 0 | n_bc <= 0)) stop("The indirect sample sizes must be positive.", call. = FALSE)
    if (!length(i2_ac) %in% c(1, k) || !length(i2_bc) %in% c(1, k)) stop("Give one I-squared per comparison, or one for all.", call. = FALSE)
    i2_ok(i2_ac, "i2_ac"); i2_ok(i2_bc, "i2_bc")
    i2_ac <- rep_len(i2_ac, k); i2_bc <- rep_len(i2_bc, k)
  }
  if (n_direct == 0 && k == 0) stop("Give the head-to-head evidence, the indirect evidence, or both.", call. = FALSE)

  za <- stats::qnorm(1 - alpha / 2); zb <- stats::qnorm(power)
  if (is.null(required_n)) {
    if (!is.null(p1) && !is.null(p2)) {
      .validate_unit_interval(p1, "p1"); .validate_unit_interval(p2, "p2")
      if (p1 == p2) stop("p1 and p2 must differ.", call. = FALSE)
      pbar <- (p1 + p2) / 2
      N <- 4 * (za + zb)^2 * pbar * (1 - pbar) / (p1 - p2)^2
    } else if (!is.null(mean_diff) && !is.null(sd)) {
      .validate_positive(sd, "sd")
      if (!is.numeric(mean_diff) || mean_diff == 0) stop("mean_diff must be a non-zero number.", call. = FALSE)
      N <- 4 * (za + zb)^2 * sd^2 / mean_diff^2
    } else {
      stop("Give the required sample size, or p1 and p2, or mean_diff and sd.", call. = FALSE)
    }
    required_n <- .ceil_tol(N)
  } else {
    .validate_positive(required_n, "required_n")
  }

  eff <- function(a, b) a * b / (a + b)
  n_ind <- if (k > 0) eff(n_ac, n_bc) else numeric()
  n_ind_pen <- if (k > 0) eff(n_ac * (1 - i2_ac), n_bc * (1 - i2_bc)) else numeric()
  n_tot <- n_direct + sum(n_ind)
  n_tot_pen <- n_direct * (1 - i2_direct) + sum(n_ind_pen)
  pow <- function(n) stats::pnorm(sqrt(n / required_n) * (za + zb) - za)

  new_ss_result(list(
    n_effective = n_tot, n_effective_penalized = n_tot_pen, required_n = required_n,
    information_fraction = n_tot / required_n, information_fraction_penalized = n_tot_pen / required_n,
    power_achieved = pow(n_tot), power_achieved_penalized = pow(n_tot_pen),
    n_indirect = n_ind, n_indirect_penalized = n_ind_pen,
    inputs = list(n_direct = n_direct, i2_direct = i2_direct, n_ac = n_ac, n_bc = n_bc, i2_ac = if (k) i2_ac else NULL,
                  i2_bc = if (k) i2_bc else NULL, p1 = p1, p2 = p2, mean_diff = mean_diff, sd = sd, alpha = alpha, power = power)
  ))
}
