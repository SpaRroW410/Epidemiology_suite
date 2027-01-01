# Pure calculation function for a 2x2 crossover trial's sample size
# (continuous outcome, testing for a difference/superiority -- not
# equivalence, which is already covered by the Equivalence (TOST) module).
# No Shiny dependency here so this is directly unit-testable (see
# tests/testthat). Wraps TrialSize::TwoSampleCrossOver.Equality() rather
# than reimplementing the underlying math (project convention) -- TrialSize
# has zero package dependencies (Imports: only base R's stats functions),
# so no dependency-weight concern here.

#' Sample size for a 2x2 crossover trial, continuous outcome, testing
#' for a difference between treatments
#'
#' Each subject receives both treatments (in one of two sequences, AB or
#' BA, separated by a washout period), so the analysis uses each subject
#' as their own control. Sizes the trial to detect a given true mean
#' difference, given the standard deviation of the within-subject differences.
#'
#' @param delta True mean difference to detect (test minus control), != 0
#' @param sigma Standard deviation, > 0; which one is said by `sd_type`
#' @param alpha Significance level, two-sided (0,1)
#' @param power Desired power (0,1)
#' @param sd_type `"differences"` (the default): `sigma` is the SD of each subject's difference between the two treatments, which
#'   is what the formula uses. `"within"`: `sigma` is the within-subject SD (of repeated measurements on one treatment, or the
#'   residual SD of a mixed model), which is multiplied by the square root of 2. Up to version 1.1.1 `sigma` was described as the
#'   within-subject SD but used as the SD of the differences, which gave half the subjects needed.
#' @return list(n_per_sequence, n_total, sd_difference, inputs)
#' @examples
#' calc_crossover_2x2(delta = 0.2, sigma = 0.4, alpha = 0.05, power = 0.8)
#' calc_crossover_2x2(delta = 0.2, sigma = 0.4, sd_type = "within")
#' @export
calc_crossover_2x2 <- function(delta, sigma, alpha = 0.05, power = 0.8, sd_type = c("differences", "within")) {
  sd_type <- match.arg(sd_type)
  .validate_number(delta, "delta")
  if (isTRUE(all.equal(delta, 0))) stop("delta must differ from 0 (no effect to detect).")
  .validate_positive(sigma, "sigma")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  sd_difference <- if (sd_type == "within") sqrt(2) * sigma else sigma
  n_per_sequence <- ceiling(.cf_ts_crossover_equality(
    alpha = alpha, beta = 1 - power, sigma = sd_difference, margin = delta
  ))

  new_ss_result(list(
    n_per_sequence = n_per_sequence,
    n_total = n_per_sequence * 2,
    sd_difference = sd_difference,
    inputs = list(delta = delta, sigma = sigma, alpha = alpha, power = power, sd_type = sd_type)
  ))
}

#' Number of patients for a randomized evaluation of personalized (N-of-1) trials
#'
#' Cheung & Mitsumoto (2022): patients are randomized either to an N-of-1
#' trial or to standard of care (SOC) and followed for `periods` treatment
#' periods. In the N-of-1 arm the first `experiment_periods` (m) periods
#' randomize two treatments in a balanced multiple-crossover sequence; the
#' patient then continues on the treatment that did better (least-squares
#' estimate of their own effect) for the remaining T - m periods. In the SOC
#' arm a physician picks one treatment, B with probability `p_soc_b`. The
#' outcome model is y_it = a_i + b_i x_it + e_it, with patient-level
#' a_i ~ N(mu_A, sd_between^2), treatment effects b_i ~ N(mean_effect,
#' sd_effect^2) (heterogeneity of treatment effects), and within-patient
#' noise with SD `sd_within` and compound-symmetry correlation `rho`.
#'
#' The comparison is of the mean outcome over the validation periods
#' m + 1, ..., T (one-sided Z test). With tau^2 = (1 - rho) sd_within^2 / m
#' and s = sqrt(sd_effect^2 + tau^2), the quality improvement is
#' Delta = 2 mu {Phi(mu / s) - p} + (2 sd_effect^2 / s) phi(mu / s), the
#' variances are (4.7) and (4.8) of the paper, and n per arm =
#' (z_{1-alpha} + z_{1-beta})^2 (var* + var') / Delta^2. With no average
#' effect (mean_effect = 0) the power does not depend on `p_soc_b`, and the
#' length of experimentation that is best for the patient is
#' m* = 2T / (sqrt(9 + 8 xi T) + 3), xi = sd_effect^2 / ((1 - rho) sd_within^2)
#' (equation 4.2), at most about T / 3.
#'
#' The paper codes the treatments as x = -1 and 1, so its effect b_i is HALF
#' the difference between B and A in patient i. Say with `effect_scale`
#' which of the two you give: taking the SD of the difference for that of
#' the half gives a program about 4 times too small (42% power in the
#' example below).
#'
#' @param sd_effect SD between patients of the treatment effect (> 0): the effect size
#' @param sd_between SD of the patient-specific mean outcome, sigma_A (>= 0)
#' @param sd_within Within-patient SD of one period's outcome, sigma (> 0)
#' @param periods Total number of treatment periods T (whole number, >= 3)
#' @param experiment_periods Periods in the experimentation phase m (even, 2 to T - 1)
#' @param mean_effect Average treatment effect of B over A (default 0), on the same scale as `sd_effect`
#' @param p_soc_b Probability that standard of care gives treatment B (0,1)
#' @param rho Within-patient correlation between periods [0, 1)
#' @param alpha One-sided significance level (0,1)
#' @param power Desired power (0,1)
#' @param effect_scale `"half"` (the default, the paper's sigma_B and mu_B: half the difference between B and A) or
#'   `"difference"` (`sd_effect` and `mean_effect` are of the difference B - A itself)
#' @return A `ss_result` list: n_per_arm, n_total, delta (quality improvement),
#'   achieved_power, m_patient_optimal (equation 4.2, NA when mean_effect is
#'   not 0), var_nof1, var_soc, inputs.
#' @references Cheung K, Mitsumoto H. Evaluating personalized (N-of-1) trials
#'   in rare diseases: how much experimentation is enough? Harvard Data
#'   Science Review 2022 (Special Issue 3). doi:10.1162/99608f92.e11adff0
#' @examples
#' # Cheung & Mitsumoto (2022), section 5: ALS muscle cramps, 18 two-week periods,
#' # 4 of them experimenting; sigma_A = 4.8, sigma = 1.6, heterogeneity sigma_B = 4.8
#' calc_nof1_program(sd_effect = 4.8, sd_between = 4.8, sd_within = 1.6, periods = 18,
#'                   experiment_periods = 4)
#' # the same program, from the SD of the difference between the two treatments
#' calc_nof1_program(sd_effect = 9.6, sd_between = 4.8, sd_within = 1.6, periods = 18,
#'                   experiment_periods = 4, effect_scale = "difference")
#' @export
calc_nof1_program <- function(sd_effect, sd_between, sd_within, periods, experiment_periods,
                              mean_effect = 0, p_soc_b = 0.5, rho = 0, alpha = 0.05, power = 0.8,
                              effect_scale = c("half", "difference")) {
  effect_scale <- match.arg(effect_scale)
  .validate_positive(sd_effect, "sd_effect")
  .validate_number(sd_between, "sd_between")
  if (sd_between < 0) stop("sd_between must be 0 or more.", call. = FALSE)
  .validate_positive(sd_within, "sd_within")
  .validate_number(periods, "periods")
  .validate_number(experiment_periods, "experiment_periods")
  if (periods != round(periods) || periods < 3) stop("periods must be a whole number, 3 or more.", call. = FALSE)
  m <- experiment_periods; T <- periods
  if (m != round(m) || m < 2 || m %% 2 != 0 || m >= T) {
    stop("experiment_periods must be an even whole number from 2 to periods - 1 (half of them on each treatment).", call. = FALSE)
  }
  .validate_number(mean_effect, "mean_effect")
  .validate_unit_interval(p_soc_b, "p_soc_b")
  .validate_number(rho, "rho")
  if (rho < 0 || rho >= 1) stop("rho must be at least 0 and below 1.", call. = FALSE)
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  h <- if (effect_scale == "difference") 0.5 else 1   # to the paper's coding, x = -1 or 1
  sb <- sd_effect * h
  tau2 <- (1 - rho) * sd_within^2 / m
  s <- sqrt(sb^2 + tau2)
  mu <- mean_effect * h; p <- p_soc_b
  delta <- 2 * mu * (stats::pnorm(mu / s) - p) + 2 * sb^2 / s * stats::dnorm(mu / s)
  if (delta <= 0) {
    stop("With these values the N-of-1 trials would not improve on standard of care (quality improvement <= 0).", call. = FALSE)
  }
  common <- sd_between^2 + sb^2 + mu^2 + sd_within^2 / (T - m)
  var_nof1 <- common - (delta + mu * (2 * p - 1))^2
  var_soc <- common - mu^2 * (2 * p - 1)^2
  n <- (stats::qnorm(1 - alpha) + stats::qnorm(power))^2 * (var_nof1 + var_soc) / delta^2
  n_arm <- .ceil_tol(n)
  achieved <- stats::pnorm(sqrt(n_arm) * delta / sqrt(var_nof1 + var_soc) - stats::qnorm(1 - alpha))
  xi <- sb^2 / ((1 - rho) * sd_within^2)
  m_star <- if (mu == 0) 2 * T / (sqrt(9 + 8 * xi * T) + 3) else NA_real_
  new_ss_result(list(
    n_per_arm = n_arm, n_total = 2 * n_arm, delta = delta, achieved_power = achieved,
    m_patient_optimal = m_star, var_nof1 = var_nof1, var_soc = var_soc,
    inputs = list(sd_effect = sd_effect, sd_between = sd_between, sd_within = sd_within, periods = periods,
                  experiment_periods = experiment_periods, mean_effect = mean_effect, p_soc_b = p_soc_b,
                  rho = rho, alpha = alpha, power = power, effect_scale = effect_scale)
  ))
}
