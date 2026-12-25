# Pure calculation functions for non-inferiority trial sample size (means,
# proportions, odds ratio, and hazard ratio). No Shiny dependency here so
# these are directly unit-testable (see tests/testthat). Wraps
# epiR::epi.ssninfc()/epi.ssninfb() and TrialSize::RelativeRisk.NIS()/
# Cox.NIS() rather than reimplementing the underlying math (project
# convention).

#' Sample size for a non-inferiority trial, continuous (means) outcome
#'
#' Wraps epiR::epi.ssninfc(). A non-inferiority trial aims to show a new
#' treatment is not worse than a standard treatment by more than a
#' clinically acceptable margin, rather than showing a difference exists.
#'
#' @param mean_new Expected mean of the outcome in the new-treatment group
#' @param mean_standard Expected mean of the outcome in the standard-treatment group
#' @param sd Expected population standard deviation of the outcome (> 0)
#' @param margin Non-inferiority margin (> 0): the maximum acceptable
#'   (mean_standard - mean_new) still considered "not inferior"
#' @param alpha One-sided significance level (0,1)
#' @param power Desired power (0,1)
#' @param ratio Number in the new-treatment group divided by the number in
#'   the standard-treatment group (> 0)
#' @return list(n_total, n_new, n_standard, inputs)
#' @examples
#' calc_noninferiority_means(mean_new = 0.2, mean_standard = 0.2, sd = 0.1, margin = 0.05, 
#'     alpha = 0.05, power = 0.8, ratio = 1)
#' @export
calc_noninferiority_means <- function(mean_new, mean_standard, sd, margin,
                                       alpha = 0.05, power = 0.8, ratio = 1) {
  .validate_number(mean_new, "mean_new")
  .validate_number(mean_standard, "mean_standard")
  .validate_positive(sd, "sd")
  .validate_positive(margin, "margin")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  .validate_positive(ratio, "ratio")

  fit <- .cf_ssninfc(treat = mean_new, control = mean_standard, sigma = sd,
                     delta = margin, power = power, r = ratio, alpha = alpha)

  new_ss_result(list(
    n_total = fit$n.total,
    n_new = fit$n.treat,
    n_standard = fit$n.control,
    inputs = list(mean_new = mean_new, mean_standard = mean_standard, sd = sd,
                  margin = margin, alpha = alpha, power = power, ratio = ratio)
  ))
}

#' Sample size for a non-inferiority trial, binary (proportions) outcome
#'
#' Wraps epiR::epi.ssninfb(). See calc_noninferiority_means() for the
#' non-inferiority framing.
#'
#' @param p_new Expected proportion of successes in the new-treatment group (0,1)
#' @param p_standard Expected proportion of successes in the standard-treatment group (0,1)
#' @param margin Non-inferiority margin (0,1): the maximum acceptable
#'   (p_standard - p_new) still considered "not inferior"
#' @param alpha One-sided significance level (0,1)
#' @param power Desired power (0,1)
#' @param ratio Number in the new-treatment group divided by the number in
#'   the standard-treatment group (> 0)
#' @return list(n_total, n_new, n_standard, inputs)
#' @examples
#' calc_noninferiority_proportions(p_new = 0.85, p_standard = 0.65, margin = 0.1, 
#'     alpha = 0.05, power = 0.8, ratio = 1)
#' @export
calc_noninferiority_proportions <- function(p_new, p_standard, margin,
                                             alpha = 0.05, power = 0.8, ratio = 1) {
  .validate_unit_interval(p_new, "p_new")
  .validate_unit_interval(p_standard, "p_standard")
  .validate_unit_interval(margin, "margin")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  .validate_positive(ratio, "ratio")

  fit <- .cf_ssninfb(treat = p_new, control = p_standard, delta = margin,
                     power = power, r = ratio, alpha = alpha)

  new_ss_result(list(
    n_total = fit$n.total,
    n_new = fit$n.treat,
    n_standard = fit$n.control,
    inputs = list(p_new = p_new, p_standard = p_standard, margin = margin,
                  alpha = alpha, power = power, ratio = ratio)
  ))
}

#' Sample size for a non-inferiority trial, odds ratio outcome
#'
#' Wraps TrialSize::RelativeRisk.NIS() -- despite that function's name (and
#' the "or" argument's ambiguous documentation, which even calls it "OR"
#' inconsistently in different places), reading its source confirms the
#' formula's noncentrality term is log(or) where
#' or = pt(1-pc) / (pc(1-pt)) -- the odds ratio, not the relative risk
#' pt/pc. `RelativeRisk.Equality()` (the non-inferiority package's
#' equivalent equality-test function) uses the identical odds-ratio
#' expression, confirming this is a package-wide naming inconsistency
#' (Chow, Shao & Wang 2003's own formula is genuinely odds-ratio-based),
#' not a one-off documentation typo -- so this app labels the design by
#' what the formula actually computes. TrialSize already a project
#' dependency (zero package dependencies of its own).
#'
#' @param pt Expected probability of the outcome in the test/new-treatment
#'   group (0,1)
#' @param pc Expected probability of the outcome in the control/standard
#'   group (0,1)
#' @param margin Non-inferiority margin, on the log-odds-ratio scale
#'   (0 or below for a favourable outcome such as cure: the lowest acceptable log(OR), for example log(0.6) = -0.51; above 0 for
#'   an unfavourable outcome such as death: the highest acceptable log(OR)). The expected log(OR) must be on the acceptable side
#' @param k Allocation ratio, n_test / n_control (> 0)
#' @param alpha One-sided significance level (0,1)
#' @param power Desired power (0,1)
#' @return list(n_control, n_test, n_total, or, inputs)
#' @examples
#' # cure in 60% with both treatments; an odds ratio down to 0.61 (log -0.5) is acceptable
#' calc_noninferiority_or(pt = 0.6, pc = 0.6, margin = -0.5, alpha = 0.025, power = 0.8)
#' @export
calc_noninferiority_or <- function(pt, pc, margin, k = 1, alpha = 0.05, power = 0.8) {
  .validate_unit_interval(pt, "pt")
  .validate_unit_interval(pc, "pc")
  .validate_number(margin, "margin")
  .validate_positive(k, "k")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  or <- (pt * (1 - pc)) / (pc * (1 - pt))
  if (isTRUE(all.equal(log(or), margin))) {
    stop("The implied log-odds-ratio equals the margin exactly (no effect to detect).")
  }
  .ni_check_side(log(or), margin, "log odds ratio")

  n_control <- .cf_ts_rr_nis(alpha = alpha, beta = 1 - power, or = or,
                                            k = k, pt = pt, pc = pc, margin = margin)
  n_control <- ceiling(n_control)
  n_test <- ceiling(n_control * k)

  new_ss_result(list(
    n_control = n_control, n_test = n_test, n_total = n_control + n_test,
    or = or,
    inputs = list(pt = pt, pc = pc, margin = margin, k = k, alpha = alpha, power = power)
  ))
}

#' Sample size for a non-inferiority trial, relative risk (risk ratio) margin
#'
#' The Farrington-Manning (1990) test of a relative risk against a margin other than 1: the null hypothesis is
#' p_new / p_standard = `rr_margin`, tested with the restricted maximum-likelihood estimates of the two proportions under that null
#' (their closed form, the root of a quadratic). The sample size is
#' N = ((z_(1-alpha) sigma0 + z_(1-beta) sigma1) / (p_new - rr_margin p_standard))^2, with sigma0 from the restricted estimates and
#' sigma1 from the expected proportions; written out from the paper's method and equal to `gsDesign::nBinomial(scale = "RR")`
#' (compared in the tests).
#'
#' For a **favourable** outcome (cure, response) the margin is below 1 (for example 0.9: the new treatment keeps at least 90% of
#' the standard's response rate) and non-inferiority means p_new / p_standard > margin. For an **unfavourable** outcome (failure,
#' infection, death) the margin is above 1 (for example 1.5: at most 50% more events) and non-inferiority means
#' p_new / p_standard < margin. The expected relative risk must be on the non-inferior side of the margin.
#'
#' @param p_new Expected proportion with the outcome, new treatment (0, 1).
#' @param p_standard Expected proportion with the outcome, standard treatment (0, 1).
#' @param rr_margin Non-inferiority margin as a relative risk (> 0, not 1).
#' @param alpha One-sided significance level (0, 1).
#' @param power Desired power (0, 1).
#' @param ratio Number in the new-treatment group divided by the number in the standard group (> 0).
#' @return A named list of class `ss_result` with `n_total`, `n_new`, `n_standard`, `rr` (the expected relative risk), `direction`
#'   ("favourable" or "unfavourable" outcome), `p_new_null` and `p_standard_null` (the restricted estimates under the null) and
#'   `inputs`.
#' @references Farrington CP, Manning G. Test statistics and sample size formulae for comparative binomial trials with null
#'   hypothesis of non-zero risk difference or non-unity relative risk. Stat Med 1990;9(12):1447-1454. doi:10.1002/sim.4780091208
#' @examples
#' # cure 85% with both treatments; the new one may keep no less than 90% of the standard's cure rate
#' calc_noninferiority_rr(p_new = 0.85, p_standard = 0.85, rr_margin = 0.9, alpha = 0.025, power = 0.8)
#' # infection 10% with both; at most 1.5 times the standard's risk
#' calc_noninferiority_rr(p_new = 0.10, p_standard = 0.10, rr_margin = 1.5, alpha = 0.025, power = 0.9)
#' @export
calc_noninferiority_rr <- function(p_new, p_standard, rr_margin, alpha = 0.025, power = 0.8, ratio = 1) {
  .validate_unit_interval(p_new, "p_new")
  .validate_unit_interval(p_standard, "p_standard")
  .validate_positive(rr_margin, "rr_margin")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  .validate_positive(ratio, "ratio")
  if (abs(rr_margin - 1) < 1e-9) stop("The margin must differ from 1 (a margin of 1 is a superiority test).", call. = FALSE)
  rr <- p_new / p_standard
  favourable <- rr_margin < 1
  if (abs(rr - rr_margin) < 1e-7) stop("The expected relative risk equals the margin (no effect to detect).", call. = FALSE)
  if (favourable && rr < rr_margin) {
    stop(sprintf("With a margin below 1 (a favourable outcome) the expected relative risk (%s) must be above the margin (%s).",
                 format(signif(rr, 4)), format(rr_margin)), call. = FALSE)
  }
  if (!favourable && rr > rr_margin) {
    stop(sprintf("With a margin above 1 (an unfavourable outcome) the expected relative risk (%s) must be below the margin (%s).",
                 format(signif(rr, 4)), format(rr_margin)), call. = FALSE)
  }
  r <- 1 / ratio                                   # standard / new, as group 2 / group 1 in the formula
  p1 <- p_new; p2 <- p_standard; R <- rr_margin
  # restricted MLEs under p1 = R p2 (Farrington & Manning 1990): the smaller root of a quadratic
  a <- 1 + r
  b <- -(R * (1 + r * p2) + r + p1)
  c <- R * (p1 + r * p2)
  p10 <- (-b - sqrt(b^2 - 4 * a * c)) / (2 * a)
  p20 <- p10 / R
  sigma0 <- sqrt((r + 1) * (p10 * (1 - p10) + R^2 * p20 * (1 - p20) / r))
  sigma1 <- sqrt((r + 1) * (p1 * (1 - p1) + R^2 * p2 * (1 - p2) / r))
  N <- ((stats::qnorm(1 - alpha) * sigma0 + stats::qnorm(power) * sigma1) / (p1 - R * p2))^2
  n_new <- .ceil_tol(N / (r + 1))
  n_standard <- .ceil_tol(r * N / (r + 1))
  new_ss_result(list(
    n_total = n_new + n_standard, n_new = n_new, n_standard = n_standard,
    rr = rr, direction = if (favourable) "favourable" else "unfavourable",
    p_new_null = p10, p_standard_null = p20,
    inputs = list(p_new = p_new, p_standard = p_standard, rr_margin = rr_margin, alpha = alpha, power = power, ratio = ratio)
  ))
}

# The expected effect must be on the non-inferior side of the margin; otherwise the formula sizes another trial (superiority by a
# margin), as in Chow, Shao & Wang (2003), Examples 4.6.4 (OR 2, margin 0.2) and 7.3.4 (HR 2, margin 0.5).
.ni_check_side <- function(effect, margin, label) {
  if (margin > 0 && effect > margin) {
    stop(sprintf(paste("With a margin above 0 (an unfavourable outcome) the expected %s (%s) must be below the margin (%s).",
                       "If a higher value is better, the non-inferiority margin is negative."),
                 label, format(signif(effect, 3)), format(margin)), call. = FALSE)
  }
  if (margin <= 0 && effect < margin) {
    stop(sprintf(paste("With a margin of 0 or below (a favourable outcome) the expected %s (%s) must be above the margin (%s).",
                       "If a lower value is better, the non-inferiority margin is positive."),
                 label, format(signif(effect, 3)), format(margin)), call. = FALSE)
  }
}

#' Sample size for a non-inferiority trial, hazard ratio (Cox PH) outcome
#'
#' Wraps TrialSize::Cox.NIS() (Chow, Shao & Wang 2003).
#'
#' @param hr Expected hazard ratio (test/control), > 0, e.g. hr < 1 if the
#'   new treatment is expected to reduce the hazard
#' @param margin Non-inferiority margin on the log-hazard-ratio scale
#'   (the largest acceptable log(HR) still considered "not inferior";
#'   typically a small positive number since a hazard ratio > 1 usually
#'   means a worse outcome; negative if the event is a good one). The expected log(HR) must be on the acceptable side
#' @param p1 Proportion of patients allocated to the treatment group (0,1)
#' @param d Probability of observing an event during the study (0,1)
#' @param alpha One-sided significance level (0,1)
#' @param power Desired power (0,1)
#' @return list(n, hr, inputs)
#' @examples
#' # equal hazards expected; a hazard ratio up to 1.30 (log 0.26) is acceptable
#' calc_noninferiority_hr(hr = 1, margin = 0.26, p1 = 0.5, d = 0.6, alpha = 0.025, power = 0.8)
#' @export
calc_noninferiority_hr <- function(hr, margin, p1 = 0.5, d = 0.8, alpha = 0.05, power = 0.8) {
  .validate_positive(hr, "hr")
  .validate_number(margin, "margin")
  .validate_unit_interval(p1, "p1")
  .validate_unit_interval(d, "d")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  loghr <- log(hr)
  if (isTRUE(all.equal(loghr, margin))) {
    stop("The log-hazard-ratio equals the margin exactly (no effect to detect).")
  }
  .ni_check_side(loghr, margin, "log hazard ratio")

  n <- .cf_ts_cox_nis(alpha = alpha, beta = 1 - power, loghr = loghr,
                           p1 = p1, d = d, delta = margin)

  new_ss_result(list(
    n = ceiling(n), hr = hr,
    inputs = list(hr = hr, margin = margin, p1 = p1, d = d, alpha = alpha, power = power)
  ))
}
