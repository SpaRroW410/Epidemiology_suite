# Pure calculation function for repeated-measures / mixed (split-plot)
# ANOVA sample size. No Shiny dependency here so this is directly
# unit-testable (see tests/testthat).
#
# Closed-form reimplementation of WebPower::wp.rmanova()'s noncentral-F
# calculation (Cohen 1988), rather than depending on the WebPower package
# (project convention: prefer a lightweight reimplementation over a heavy
# dependency when the needed function is itself pure/light-dependency
# code). WebPower's own Depends (MASS, lme4, lavaan, PearsonDS) and
# Imports (dplyr) are far heavier than this one formula needs -- and
# wp.rmanova() itself never calls into any of them, only base stats
# (qf/pf/uniroot).

#' Sample size for repeated-measures / mixed (split-plot) ANOVA
#'
#' Solves for the total sample size needed to detect a between-subjects
#' group effect, a within-subjects (repeated-measures) effect, or their
#' interaction, using Cohen's (1988) noncentral-F approach -- the same
#' algorithm as WebPower::wp.rmanova().
#'
#' **Which f.** The formula needs an effect size that already carries the gain from measuring each subject several times. Give the
#' usual Cohen's f (the SD of the means divided by the SD of one measurement: 0.10 small, 0.25 medium, 0.40 large) together with
#' `rho`, the correlation between two measurements of the same subject, and it is adjusted here: f is multiplied by
#' sqrt(nm / (1 - rho)) for the within-subjects effect and the interaction, and by sqrt(nm / (1 + (nm - 1) rho)) for the
#' between-subjects effect (the constant C of WebPower's manual; G*Power's u is its square). With `rho = NULL` f is used as given, as
#' WebPower does, and must have been adjusted already; entering the usual f there gives a sample size several times too large
#' (156 instead of 28 for f = 0.25, three measurements and a correlation of 0.5).
#'
#' @param ng Number of between-subjects groups (>= 1; >= 2 required for
#'   "between" or "interaction", since a single group has no between-group
#'   effect to test)
#' @param nm Number of repeated measurements/occasions (>= 2)
#' @param f Cohen's f effect size (> 0): the usual f when `rho` is given, else f already adjusted for the correlation
#' @param nscor Nonsphericity correction coefficient in (0, 1\]; 1 = sphericity
#'   assumption met (default). With `rho` given it is not applied to the between-subjects effect, which does not depend on it.
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param type One of "between", "within", "interaction"
#' @param rho Correlation between two measurements of the same subject, in \[0, 1); NULL (the default) if f is already adjusted
#' @return list(n, achieved_power, inputs), with f_adjusted when `rho` is given
#' @examples
#' # the usual f, one group measured three times, correlation 0.5: 28 subjects
#' calc_rm_anova(ng = 1, nm = 3, f = 0.25, rho = 0.5, type = "within")
#' # f already adjusted (WebPower's own example)
#' calc_rm_anova(ng = 3, nm = 4, f = 0.36, nscor = 0.7, alpha = 0.05, power = 0.8, 
#'     type = "between")
#' @export
calc_rm_anova <- function(ng, nm, f, nscor = 1, alpha = 0.05, power = 0.8,
                           type = c("between", "within", "interaction"), rho = NULL) {
  type <- match.arg(type)

  if (!is.numeric(ng) || length(ng) != 1 || is.na(ng) || ng < 1 || ng != round(ng)) {
    stop("ng must be a single positive integer.")
  }
  if (type %in% c("between", "interaction") && ng < 2) {
    stop("ng must be at least 2 to test a between-subjects effect or interaction.")
  }
  if (!is.numeric(nm) || length(nm) != 1 || is.na(nm) || nm < 2 || nm != round(nm)) {
    stop("nm must be a single integer >= 2 (at least two repeated measurements).")
  }
  .validate_positive(f, "f")
  if (!is.numeric(nscor) || length(nscor) != 1 || is.na(nscor) || nscor <= 0 || nscor > 1) {
    stop("nscor must be a single number in (0, 1].")
  }
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  f_used <- f
  eps_used <- nscor
  if (!is.null(rho)) {
    if (!is.numeric(rho) || length(rho) != 1 || is.na(rho) || rho < 0 || rho >= 1) stop("rho must be a single number in [0, 1).")
    f_used <- f * sqrt(nm / (if (type == "between") 1 + (nm - 1) * rho else 1 - rho))
    if (type == "between") eps_used <- 1   # sphericity concerns the within-subject F tests only
  }

  power_given_n <- function(n) {
    if (type == "between") {
      df1 <- ng - 1
      df2 <- n - ng
    } else if (type == "within") {
      df1 <- (nm - 1) * nscor
      df2 <- (n - ng) * df1
    } else {
      df1 <- (ng - 1) * (nm - 1) * nscor
      df2 <- (n - ng) * (nm - 1) * nscor
    }
    if (df1 <= 0 || df2 <= 0) return(NA_real_)
    lambda <- f_used^2 * n * eps_used
    pf(qf(alpha, df1, df2, lower.tail = FALSE), df1, df2, lambda, lower.tail = FALSE)
  }

  n_lower <- ng + 2
  n_upper <- 1e7
  if (!is.finite(power_given_n(n_upper)) || power_given_n(n_upper) < power) {
    stop("No feasible sample size for these inputs (effect size likely too small).")
  }

  # a large effect can reach the power at the smallest size the test allows
  n <- if (power_given_n(n_lower) >= power) n_lower
       else ceiling(uniroot(function(n) power_given_n(n) - power, c(n_lower, n_upper))$root)

  new_ss_result(c(
    list(n = n, achieved_power = power_given_n(n)),
    if (!is.null(rho)) list(f_adjusted = f_used),
    list(inputs = c(list(ng = ng, nm = nm, f = f, nscor = nscor, alpha = alpha, power = power, type = type),
                    if (!is.null(rho)) list(rho = rho)))
  ))
}
