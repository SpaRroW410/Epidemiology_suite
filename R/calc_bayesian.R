# Pure calculation function for a Bayesian assurance / averaged-power sample
# size (two-arm trial, log odds-ratio scale). No Shiny dependency here so
# this is directly unit-testable (see tests/testthat). Wraps
# Hmisc::gbayes2() rather than reimplementing the underlying integral
# (project convention).

#' Bayesian assurance (prior-averaged power) for a two-arm proportions trial
#'
#' Implements Spiegelhalter & Freedman (1986)'s Bayesian sample-size method:
#' rather than powering a trial against one fixed assumed effect, a prior
#' distribution is placed on the (unknown) true log odds ratio, and the
#' reported "assurance" is the power to observe a two-sided 1-alpha
#' confidence interval for the log odds ratio lying wholly above `delta_w`
#' (a minimally-worthwhile effect, 0 by default), averaged over that prior.
#' Wraps `Hmisc::gbayes2()` (already a project dependency), which performs
#' the averaging by numerical integration over an arbitrary prior density
#' -- here restricted to a single Normal or a Uniform prior on the log odds
#' ratio, the two shapes covering the package's own worked examples.
#'
#' The variance of the log odds ratio test statistic is approximated, as in
#' `gbayes2`'s own documented example, by the standard two-sample proportion
#' variance 1/(n1*p1*(1-p1)) + 1/(n2*p2*(1-p2)), evaluated at the
#' anticipated response rates `p1`/`p2`.
#'
#' @param p1 Anticipated response probability, group 1 (0,1)
#' @param p2 Anticipated response probability, group 2 (0,1)
#' @param prior_type "normal" (single Gaussian prior on the log odds ratio)
#'   or "uniform" (a flat prior between prior_lower and prior_upper)
#' @param prior_mean Prior mean of the log odds ratio (normal prior only)
#' @param prior_sd Prior SD of the log odds ratio, > 0 (normal prior only)
#' @param prior_lower,prior_upper Bounds of the log odds ratio prior
#'   (uniform prior only); prior_lower < prior_upper
#' @param delta_w Minimally worthwhile log odds ratio (default 0, i.e. any
#'   true improvement counts)
#' @param n_ratio Allocation ratio n2/n1 (> 0), default 1 (equal arms)
#' @param alpha Significance level for the two-sided credible interval (0,1)
#' @param power Target assurance (prior-averaged power) (0,1)
#' @return list(n1, n2, n_total, achieved_power, inputs)
#' @examples
#' calc_bayesian_assurance_or(p1 = 0.3, p2 = 0.3, prior_type = "uniform", prior_lower = log(1.2), 
#'     prior_upper = log(1.3), delta_w = 0, n_ratio = 1, alpha = 0.05, power = 0.9)
#' @export
calc_bayesian_assurance_or <- function(p1, p2,
                                        prior_type = c("normal", "uniform"),
                                        prior_mean = NULL, prior_sd = NULL,
                                        prior_lower = NULL, prior_upper = NULL,
                                        delta_w = 0, n_ratio = 1,
                                        alpha = 0.05, power = 0.8) {
  prior_type <- match.arg(prior_type)
  .validate_unit_interval(p1, "p1")
  .validate_unit_interval(p2, "p2")
  .validate_number(delta_w, "delta_w")
  .validate_positive(n_ratio, "n_ratio")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  if (prior_type == "normal") {
    .validate_number(prior_mean, "prior_mean")
    .validate_positive(prior_sd, "prior_sd")
    prior <- function(delta) dnorm(delta, prior_mean, prior_sd)
  } else {
    .validate_number(prior_lower, "prior_lower")
    .validate_number(prior_upper, "prior_upper")
    if (prior_upper <= prior_lower) {
      stop("prior_upper must be greater than prior_lower.")
    }
    prior <- function(delta) dunif(delta, prior_lower, prior_upper)
  }

  v <- function(n1) 1 / (n1 * p1 * (1 - p1)) + 1 / (n1 * n_ratio * p2 * (1 - p2))
  assurance_given_n1 <- function(n1) {
    .cf_gbayes2(sqrt(v(n1)), prior, delta.w = delta_w, alpha = alpha)
  }

  n1_lower <- 2
  n1_upper <- 1e7
  if (!is.finite(assurance_given_n1(n1_upper)) || assurance_given_n1(n1_upper) < power) {
    stop("No feasible sample size for these inputs (prior/effect likely too weak or delta_w too large).")
  }

  n1 <- ceiling(uniroot(function(n1) assurance_given_n1(n1) - power, c(n1_lower, n1_upper))$root)
  n2 <- ceiling(n1 * n_ratio)

  new_ss_result(list(
    n1 = n1,
    n2 = n2,
    n_total = n1 + n2,
    achieved_power = assurance_given_n1(n1),
    inputs = list(
      p1 = p1, p2 = p2, prior_type = prior_type,
      prior_mean = prior_mean, prior_sd = prior_sd,
      prior_lower = prior_lower, prior_upper = prior_upper,
      delta_w = delta_w, n_ratio = n_ratio, alpha = alpha, power = power
    )
  ))
}

#' Bayes Factor Design Analysis for a two-sample t-test, via Monte Carlo
#' simulation
#'
#' Schoenbrodt & Wagenmakers (2018)'s "Bayes Factor Design Analysis" (BFDA)
#' asks a different question than ordinary frequentist power: not "what
#' sample size gives X% probability of a significant p-value," but "what
#' sample size gives X% probability that the actual Bayes factor (BF10,
#' the JZS/Cauchy-prior default Bayesian t-test of Rouder et al. 2009)
#' will exceed a chosen evidence threshold" (e.g. BF10 > 10, conventionally
#' "strong evidence," Jeffreys 1961/Lee & Wagenmakers 2013). BFDA has no
#' closed form by design -- the original paper's own method IS direct
#' simulation -- so this simulates the JZS Bayes factor `.cf_ttest_bf10()` (the closed-form integral of Rouder et al. 2009, equal to `BayesFactor::ttestBF()` to about 1e-9 and ~80x faster; it replaced that package, which is
#' now a test-only oracle; formerly already
#' installed; a new project dependency) exactly the same way this app's
#' `calc_ks_two_sample()`/`calc_wald_wolfowitz_runs()` wrap `stats::
#' ks.test()`/`tseries::runs.test()`, reusing the identical
#' exponential-search-then-bisection engine (`.mc_search_n1()`), but
#' warm-started from the classical two-sample t-test n (via
#' `pwr::pwr.t.test()`) to keep the search fast despite `ttestBF()` being
#' much slower per call (~7ms) than `ks.test()`/`runs.test()` (~0.3ms).
#'
#' @param effect_size Cohen's d effect size between the two groups (> 0)
#' @param bf_threshold Target Bayes factor (BF10) threshold counted as
#'   "compelling evidence" (> 1; e.g. 3 = "moderate," 10 = "strong,"
#'   the two conventional Jeffreys/Lee & Wagenmakers benchmarks)
#' @param alpha Significance level, used only to compute the classical
#'   warm-start n (0,1) -- BFDA itself has no alpha; this does not affect
#'   the returned n directly
#' @param power Target probability that the simulated BF10 exceeds
#'   `bf_threshold` (0,1)
#' @param nsim Monte Carlo replicates per sample-size candidate evaluated
#'   during the search (>= 50; `ttestBF()` is slow enough that this
#'   defaults lower than the KS/runs-test designs' nsim)
#' @param seed RNG seed for reproducibility
#' @return list(n1, n2, n_total, n_classical, achieved_power, inputs)
#' @examples
#' calc_bfda_ttest(effect_size = 0.5, bf_threshold = 10, alpha = 0.05, power = 0.8, 
#'     nsim = 50)
#' @export
calc_bfda_ttest <- function(effect_size, bf_threshold = 10, alpha = 0.05, power = 0.8,
                             nsim = 100, seed = 20240607) {
  .validate_positive(effect_size, "effect_size")
  if (!is.numeric(bf_threshold) || length(bf_threshold) != 1 || is.na(bf_threshold) || bf_threshold <= 1) {
    stop("bf_threshold must be a single number greater than 1.")
  }
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  if (!is.numeric(nsim) || length(nsim) != 1 || is.na(nsim) || nsim < 50 || nsim != round(nsim)) {
    stop("nsim must be a single whole number >= 50.")
  }

  n_classical <- ceiling(.cf_pwr_t_test(d = effect_size, sig.level = alpha, power = power,
                                          type = "two.sample")$n)

  empirical_power <- function(n1, reps) {
    .local_seed(seed)
    bfs <- replicate(reps, {
      x <- rnorm(n1, 0, 1)
      y <- rnorm(n1, effect_size, 1)
      .cf_ttest_bf10(x, y)
    })
    mean(bfs > bf_threshold)
  }

  n_lo <- max(5, round(n_classical / 2))
  n_hi <- max(10, n_classical)
  n1 <- .mc_search_n1(function(n) empirical_power(n, nsim), power, n_lo = n_lo, n_hi = n_hi, n_max = 5000)

  new_ss_result(list(
    n1 = n1,
    n2 = n1,
    n_total = n1 * 2,
    n_classical = n_classical,
    achieved_power = empirical_power(n1, nsim * 3),
    inputs = list(effect_size = effect_size, bf_threshold = bf_threshold,
                  alpha = alpha, power = power, nsim = nsim)
  ))
}
