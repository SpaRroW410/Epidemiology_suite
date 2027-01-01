# Pure calculation functions for agreement/reliability studies -- i.e. when
# there is no gold standard/reference test to compare against, so instead of
# sensitivity/specificity (R/calc_diagnostic.R) you assess how well two
# raters or methods *agree* with each other.
#
# Both functions wrap validated presize:: functions rather than reimplementing
# the underlying math (project convention -- see docs/archive/project-brief.md), so
# there is no local re-derivation of the confidence-interval formulas here.

#' Sample size for Cohen's kappa (categorical agreement, no gold standard)
#'
#' The goodness-of-fit confidence interval of Donner & Eliasziw (1987; two
#' categories) and Rotondi & Donner (2012; more categories or raters), as in the
#' kappaSize package, written out in the package (no runtime dependency).
#' Precision-based: no hypothesis test, no power target -- just an expected kappa,
#' a desired confidence-interval width, and how the categories are expected to split.
#'
#' The size is the smallest n whose expected two-sided interval is `conf_width` wide. The interval is
#' not symmetric: it reaches further below kappa than above it. Two other sizes are in use.
#' `kappaSize::CIBinary()` and its relatives, given kappa -/+ half the width as limits, ask for both
#' limits to lie inside them, which needs more subjects. `presize::prec_kappa()` calls them with twice
#' the alpha, so its size is the one for a 90% interval when 95% is asked for, and the 95% interval is
#' about 10% wider than wanted with two raters; this function gave the same size up to version 1.1.1.
#'
#' @param kappa Expected value of Cohen's kappa (-1, 1) -- in practice
#'   almost always reported as 0 to 1.
#' @param n_category Number of outcome categories (2-5)
#' @param raters Number of raters (2-6)
#' @param props Expected proportion of subjects in each category; length
#'   must equal n_category and sum to 1
#' @param conf_width Desired full width of the confidence interval for kappa
#' @param conf_level Confidence level (0,1), e.g. 0.95
#' @return list(n, lwr, upr, inputs); `lwr` and `upr` are the limits of the interval expected with n subjects
#' @examples
#' calc_kappa(kappa = 0.5, n_category = 2, raters = 4, props = c(0.3, 0.7), conf_width = 0.15, 
#'     conf_level = 0.95)
#' @export
calc_kappa <- function(kappa, n_category = 2, raters = 2, props,
                        conf_width = 0.15, conf_level = 0.95) {
  if (!is.numeric(kappa) || length(kappa) != 1 || is.na(kappa) || kappa <= -1 || kappa >= 1) {
    stop("kappa must be a single number strictly between -1 and 1.")
  }
  if (!is.numeric(n_category) || length(n_category) != 1 || !(n_category %in% 2:5)) {
    stop("n_category must be a single whole number between 2 and 5.")
  }
  if (!is.numeric(raters) || length(raters) != 1 || !(raters %in% 2:6)) {
    stop("raters must be a single whole number between 2 and 6.")
  }
  if (!is.numeric(props) || length(props) != n_category) {
    stop(sprintf("props must have exactly %d value(s), one per category.", n_category))
  }
  if (any(is.na(props)) || any(props <= 0) || any(props >= 1)) {
    stop("each value in props must be strictly between 0 and 1.")
  }
  if (abs(sum(props) - 1) > 1e-6) {
    stop("props must sum to 1.")
  }
  if (!is.numeric(conf_width) || length(conf_width) != 1 || is.na(conf_width) ||
        conf_width <= 0 || conf_width >= 2) {
    stop("conf_width must be a single number strictly between 0 and 2.")
  }
  .validate_unit_interval(conf_level, "conf_level")

  res <- .cf_prec_kappa(kappa = kappa, conf.width = conf_width,
                              raters = raters, n_category = n_category,
                              props = props, conf.level = conf_level)

  new_ss_result(list(
    n = ceiling(res$n),
    lwr = res$lwr,
    upr = res$upr,
    inputs = list(kappa = kappa, n_category = n_category, raters = raters,
                  props = props, conf_width = conf_width, conf_level = conf_level)
  ))
}

#' Sample size for the intraclass correlation coefficient (continuous
#' agreement/reliability, no gold standard)
#'
#' Wraps presize::prec_icc() (Bonett 2002). Precision-based: no hypothesis
#' test, no power target -- just an expected ICC, the number of raters or
#' repeated measurements per subject, and a desired confidence-interval width.
#'
#' @param rho Expected intraclass correlation (0, 1)
#' @param k Number of raters/measurements per subject (>= 2)
#' @param conf_width Desired full width of the confidence interval for the ICC
#' @param conf_level Confidence level (0,1), e.g. 0.95
#' @return list(n, inputs)
#' @examples
#' calc_icc(rho = 0.85, k = 4, conf_width = 0.2, conf_level = 0.95)
#' @export
calc_icc <- function(rho, k, conf_width = 0.2, conf_level = 0.95) {
  .validate_unit_interval(rho, "rho")
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 2 || k != round(k)) {
    stop("k must be a single whole number >= 2.")
  }
  if (!is.numeric(conf_width) || length(conf_width) != 1 || is.na(conf_width) ||
        conf_width <= 0 || conf_width >= 2) {
    stop("conf_width must be a single number strictly between 0 and 2.")
  }
  .validate_unit_interval(conf_level, "conf_level")

  res <- .cf_prec_icc(rho = rho, k = k, conf.width = conf_width,
                            conf.level = conf_level)

  new_ss_result(list(
    n = ceiling(res$n),
    inputs = list(rho = rho, k = k, conf_width = conf_width, conf_level = conf_level)
  ))
}

#' Sample size for Cronbach's alpha (scale internal consistency)
#'
#' Wraps presize::prec_cronb() (Bonett & Wright 2015).
#'
#' @param k Number of items/measurements in the scale (>= 2)
#' @param calpha Desired/expected Cronbach's alpha (0, 1)
#' @param conf_width Desired full width of the confidence interval for alpha
#' @param conf_level Confidence level (0,1), e.g. 0.95
#' @return list(n, inputs)
#' @examples
#' calc_agreement_cronbach(k = 5, calpha = 0.7, conf_width = 0.1, conf_level = 0.95)
#' @export
calc_agreement_cronbach <- function(k, calpha, conf_width = 0.1, conf_level = 0.95) {
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 2 || k != round(k)) {
    stop("k must be a single whole number >= 2.")
  }
  .validate_unit_interval(calpha, "calpha")
  .validate_positive(conf_width, "conf_width")
  .validate_unit_interval(conf_level, "conf_level")

  res <- .cf_prec_cronb(k = k, calpha = calpha, n = NULL,
                              conf.level = conf_level, conf.width = conf_width)

  new_ss_result(list(
    n = ceiling(res$n),
    lwr = res$lwr,
    upr = res$upr,
    inputs = list(k = k, calpha = calpha, conf_width = conf_width, conf_level = conf_level)
  ))
}

#' Sample size for Lin's Concordance Correlation Coefficient (CCC)
#'
#' Closed-form, rather than a package wrap: no CRAN package implements a
#' dedicated CCC sample-size function (DescTools::CCC() and
#' epiR::epi.ccc() are estimation-only). Reimplements the asymptotic
#' variance formula for CCC that epiR::epi.ccc() itself uses internally
#' for its "asymptotic" confidence interval (Lin 1989; correction Lin
#' 2000) -- epiR is already a project dependency, so this formula was
#' extracted from, and cross-verified numerically against, its own
#' installed source (see tests/testthat) rather than reimplemented from
#' a secondary description.
#'
#' @param rho_c Expected/target CCC (-1, 1); |rho_c| must not exceed |rho|
#' @param rho Expected underlying Pearson correlation between the two
#'   measurements (-1, 1, and != 0)
#' @param u Expected location-shift parameter, i.e. the standardized mean
#'   difference between the two measurements: (mean2 - mean1) /
#'   (sd1 * sd2)^0.25. 0 (default) means no systematic bias between the
#'   two methods -- CCC driven purely by precision (correlation), the
#'   most common planning assumption when no pilot data exist.
#' @param conf_width Desired full width of the (symmetric, raw-scale)
#'   confidence interval for the CCC
#' @param conf_level Confidence level (0,1), e.g. 0.95
#' @return list(n, inputs)
#' @examples
#' calc_agreement_ccc(rho_c = 0.7966592, rho = 0.8326027, u = 0.2696744, conf_width = 0.06060282, 
#'     conf_level = 0.95)
#' @export
calc_agreement_ccc <- function(rho_c, rho, u = 0, conf_width = 0.2, conf_level = 0.95) {
  if (!is.numeric(rho_c) || length(rho_c) != 1 || is.na(rho_c) || rho_c <= -1 || rho_c >= 1) {
    stop("rho_c must be a single number strictly between -1 and 1.")
  }
  if (!is.numeric(rho) || length(rho) != 1 || is.na(rho) || rho <= -1 || rho >= 1 || rho == 0) {
    stop("rho must be a single number strictly between -1 and 1, and not 0.")
  }
  if (abs(rho_c) > abs(rho)) {
    stop("|rho_c| cannot exceed |rho| (the CCC can never exceed the underlying Pearson correlation in magnitude).")
  }
  if (!is.numeric(u) || length(u) != 1 || is.na(u)) {
    stop("u must be a single number.")
  }
  .validate_positive(conf_width, "conf_width")
  .validate_unit_interval(conf_level, "conf_level")

  A <- (1 - rho^2) * rho_c^2 * (1 - rho_c^2) / rho^2 +
    2 * rho_c^3 * (1 - rho_c) * u^2 / rho -
    0.5 * rho_c^4 * u^4 / rho^2

  if (!is.finite(A) || A <= 0) {
    stop("No feasible sample size for this combination of rho_c, rho, and u (the implied variance is non-positive) -- try a smaller u or check rho_c/rho.")
  }

  zv <- qnorm(1 - (1 - conf_level) / 2)
  n <- ceiling(2 + 4 * zv^2 * A / conf_width^2)
  achieved_width <- 2 * zv * sqrt(A / (n - 2))

  new_ss_result(list(
    n = n,
    achieved_width = achieved_width,
    inputs = list(rho_c = rho_c, rho = rho, u = u, conf_width = conf_width, conf_level = conf_level)
  ))
}

#' Sample size for Bland-Altman limits of agreement
#'
#' Wraps presize::prec_lim_agree() (Bland & Altman 1986). Precision is
#' expressed in SD-units of the paired differences, not the original
#' measurement units -- the confidence interval width for the *limit of
#' agreement itself*, not for the mean difference.
#'
#' @param conf_width Desired full width of the confidence interval for the
#'   limit of agreement, in SD-units of the paired differences
#' @param conf_level Confidence level (0,1), e.g. 0.95
#' @return list(n, inputs)
#' @examples
#' calc_agreement_bland_altman(conf_width = 1, conf_level = 0.95)
#' @export
calc_agreement_bland_altman <- function(conf_width = 1, conf_level = 0.95) {
  .validate_positive(conf_width, "conf_width")
  .validate_unit_interval(conf_level, "conf_level")

  res <- .cf_prec_lim_agree(n = NULL, conf.width = conf_width, conf.level = conf_level)

  new_ss_result(list(
    n = ceiling(res$n),
    inputs = list(conf_width = conf_width, conf_level = conf_level)
  ))
}

# ---------------------------------------------------------------------------------------------------------------------------------
# Weighted kappa (AGR-07, 11 Dec 2026). Vanbelle, Engelhart & Blix (BMC Med Res Methodol 2024;24:310) set out the sample size for a
# weighted kappa: the n at which the Wald interval kappa +/- z SE has the width wanted, or at which the one-sided test of kappa <=
# kappa0 has the power wanted, Phi((kappaA - kappa0) / SE(kappaA) - z_(1 - alpha)) >= 1 - beta, with SE from the delta method and the
# anticipated table of the two raters' ratings. For two raters the delta-method variance is that of Fleiss, Cohen & Everitt (1969),
# the one calc_analyze_kappa() reports; it is Var = V1 / n, so n follows in closed form. As the paper recommends, the n is then
# checked by simulating tables of that size (the achieved width and coverage, or the power of the test as it is done on the data).

.kappa_weights <- function(k, weights) {
  switch(weights,
    unweighted = diag(k),
    linear = 1 - abs(outer(1:k, 1:k, "-")) / (k - 1),
    quadratic = 1 - (abs(outer(1:k, 1:k, "-")) / (k - 1))^2)
}

# pm: the table as proportions; w: agreement weights -> c(kappa, V1) with Var(kappa-hat) = V1 / n (Fleiss, Cohen & Everitt 1969)
.kappa_w_v1 <- function(pm, w) {
  r <- rowSums(pm); cl <- colSums(pm)
  pe <- sum(w * outer(r, cl))
  if (pe >= 1 - 1e-12) return(c(kappa = NA_real_, V1 = NA_real_))
  ka <- (sum(w * pm) - pe) / (1 - pe)
  inner <- w - outer(as.vector(w %*% cl), as.vector(t(w) %*% r), "+") * (1 - ka)
  c(kappa = ka, V1 = max(0, (sum(pm * inner^2) - (ka - pe * (1 - ka))^2) / (1 - pe)^2))
}

#' Sample size for a weighted (or unweighted) Cohen's kappa between two raters
#'
#' The number of subjects rated by both raters so that the confidence interval of the weighted kappa has the width wanted, or so
#' that a one-sided test that kappa exceeds `kappa0` has the power wanted (Vanbelle, Engelhart & Blix 2024). The standard error is
#' the large-sample one of Fleiss, Cohen & Everitt (1969), worked out on the table of the two raters' ratings that is expected.
#' That table is given in full (`table`), or built from the expected share of subjects in each category (`props`, the same for
#' both raters) and the expected kappa: p_ij = (1 - kappa) p_i p_j + kappa p_i (i = j), on which every weighted kappa equals
#' `kappa`.
#'
#' The formulas are large-sample ones, so the n is checked by simulating `n_sims` studies of that size (multinomial tables): the
#' average width and the coverage of the Wald interval, or the share of studies in which the test, done with the estimated
#' standard error, rejects. With few subjects or a kappa near 1 the achieved values fall somewhat short; the simulated figures
#' show by how much.
#'
#' @param kappa Expected kappa (weighted with `weights`) when the table is built from `props`; for `target = "test"`, the kappa
#'   under the alternative.
#' @param props Expected share of subjects in each category (2 to 6 categories, summing to 1).
#' @param table Instead of `kappa` and `props`: the expected table of the two raters' ratings (rows rater 1, columns rater 2), as
#'   proportions or counts.
#' @param weights "quadratic" (default), "linear" or "unweighted" agreement weights.
#' @param target "precision" (a confidence interval of width `conf_width`) or "test" (one-sided test of kappa <= `kappa0`).
#' @param conf_width Full width of the confidence interval wanted.
#' @param conf_level Confidence level.
#' @param kappa0 For `target = "test"`: the kappa under the null hypothesis (below the expected kappa).
#' @param power,alpha For `target = "test"`: the power and the one-sided significance level.
#' @param n_sims Number of simulated studies for the check (0 = no check).
#' @param seed Seed for the simulated studies.
#' @return An `ss_result` with `n`, `kappa` (of the expected table), `se_one` (sqrt(V1): the standard error times sqrt(n)), `se`
#'   and the expected interval at `n` (precision) or `power_formula` (test), the simulated `width_simulated`, `coverage_simulated`
#'   and `share_within_width` (precision) or `power_simulated` with its Monte Carlo SE and `n_simulated`, the smallest n whose
#'   simulated power reaches `power` (test), and `inputs`; the expected table is `attr(result, "table")`.
#' @references Vanbelle S, Engelhart CH, Blix E. A comprehensive guide to study the agreement and reliability of multi-observer
#'   ordinal data. BMC Med Res Methodol 2024;24:310. Fleiss JL, Cohen J, Everitt BS. Large sample standard errors of kappa and
#'   weighted kappa. Psychol Bull 1969;72:323-327.
#' @examples
#' calc_kappa_weighted(kappa = 0.75, props = c(0.4, 0.4, 0.2), conf_width = 0.2)[c("n", "width_simulated")]
#' calc_kappa_weighted(kappa = 0.8, props = c(0.4, 0.4, 0.2), target = "test", kappa0 = 0.7)[c("n", "power_simulated")]
#' @export
calc_kappa_weighted <- function(kappa = NULL, props = NULL, table = NULL, weights = c("quadratic", "linear", "unweighted"),
                                target = c("precision", "test"), conf_width = 0.2, conf_level = 0.95, kappa0 = NULL,
                                power = 0.8, alpha = 0.05, n_sims = 4000, seed = 1) {
  weights <- match.arg(weights)
  target <- match.arg(target)
  if (!is.null(table)) {
    pm <- tryCatch(as.matrix(table), error = function(e) NULL)
    if (is.null(pm) || !is.numeric(pm) || nrow(pm) != ncol(pm) || nrow(pm) < 2 || nrow(pm) > 6) {
      stop("The expected table must be square, with 2 to 6 categories.", call. = FALSE)
    }
    if (anyNA(pm) || any(pm < 0) || sum(pm) <= 0) stop("Every cell of the expected table must be a number >= 0.", call. = FALSE)
    pm <- pm / sum(pm)
  } else {
    if (is.null(props) || !is.numeric(props) || length(props) < 2 || length(props) > 6 || anyNA(props) || any(props <= 0)) {
      stop("Give the expected share of subjects in each of 2 to 6 categories (each above 0).", call. = FALSE)
    }
    if (abs(sum(props) - 1) > 1e-6) stop("The shares of the categories must add up to 1 (100%).", call. = FALSE)
    if (is.null(kappa) || !is.numeric(kappa) || length(kappa) != 1 || is.na(kappa) || kappa < 0 || kappa >= 1) {
      stop("Give the expected kappa, from 0 to below 1.", call. = FALSE)
    }
    pm <- (1 - kappa) * outer(props, props) + kappa * diag(props)
  }
  k <- nrow(pm)
  w <- .kappa_weights(k, weights)
  st <- .kappa_w_v1(pm, w)
  if (is.na(st[["kappa"]])) stop("With this table the agreement expected by chance is complete, so kappa is not defined.", call. = FALSE)
  ka <- st[["kappa"]]; v1 <- st[["V1"]]
  if (v1 <= 0) stop("With this table kappa has no sampling variation (perfect agreement): no sample size is needed.", call. = FALSE)
  if (!is.numeric(n_sims) || length(n_sims) != 1 || is.na(n_sims) || n_sims < 0 || n_sims > 20000 || n_sims != round(n_sims)) {
    stop("n_sims must be a whole number from 0 to 20,000.", call. = FALSE)
  }
  .teach_check_seed(seed)

  if (target == "precision") {
    if (!is.numeric(conf_width) || length(conf_width) != 1 || is.na(conf_width) || conf_width <= 0 || conf_width >= 2) {
      stop("The width of the confidence interval must be above 0 and below 2.", call. = FALSE)
    }
    .validate_unit_interval(conf_level, "Confidence level")
    z <- stats::qnorm(1 - (1 - conf_level) / 2)
    n <- max(2, ceiling(round(z^2 * v1 / (conf_width / 2)^2, 9)))
  } else {
    if (is.null(kappa0) || !is.numeric(kappa0) || length(kappa0) != 1 || is.na(kappa0) || kappa0 >= ka || kappa0 <= -1) {
      stop(sprintf("Give the kappa under the null hypothesis (kappa0), below the expected kappa (%s).", format(round(ka, 4))), call. = FALSE)
    }
    .validate_unit_interval(power, "Power")
    .validate_unit_interval(alpha, "Significance level")
    n <- max(2, ceiling(round((stats::qnorm(1 - alpha) + stats::qnorm(power))^2 * v1 / (ka - kappa0)^2, 9)))
  }
  se <- sqrt(v1 / n)

  simulate <- function(nn) {
    tabs <- .rand_with_seed(seed, stats::rmultinom(n_sims, nn, as.vector(pm)))
    s <- t(apply(tabs, 2, function(x) .kappa_w_v1(matrix(x, k) / nn, w)))
    s[!is.na(s[, "kappa"]), , drop = FALSE]
  }
  sim_power <- function(nn, s = simulate(nn)) mean((s[, "kappa"] - kappa0) / sqrt(s[, "V1"] / nn) > stats::qnorm(1 - alpha))
  sim <- if (n_sims > 0) simulate(n) else NULL
  out <- list(n = n, kappa = ka, se_one = sqrt(v1), se = se, weights = weights, target = target, categories = k)
  if (target == "precision") {
    out$expected_lower <- ka - z * se; out$expected_upper <- ka + z * se
    if (!is.null(sim)) {
      s_se <- sqrt(sim[, "V1"] / n)
      out$width_simulated <- mean(2 * z * s_se)
      out$coverage_simulated <- mean(sim[, "kappa"] - z * s_se <= ka & sim[, "kappa"] + z * s_se >= ka)
      out$share_within_width <- mean(2 * z * s_se <= conf_width)
    }
  } else {
    out$power_formula <- stats::pnorm((ka - kappa0) / se - stats::qnorm(1 - alpha))
    if (!is.null(sim)) {
      out$power_simulated <- sim_power(n, sim)
      out$power_simulated_mc_se <- sqrt(out$power_simulated * (1 - out$power_simulated) / nrow(sim))
      # the smallest n whose simulated power reaches the target (the same simulated studies at each n: bisection up to 4 n)
      out$n_simulated <- if (out$power_simulated >= power) n else {
        lo <- n; hi <- 4 * n
        if (sim_power(hi) < power) NA_real_ else {
          while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (sim_power(mid) >= power) hi <- mid else lo <- mid }
          hi
        }
      }
    }
  }
  if (!is.null(sim)) out$n_sims <- nrow(sim)
  out$inputs <- Filter(Negate(is.null), list(
    kappa = if (is.null(table)) kappa, props = if (is.null(table)) props, table = if (!is.null(table)) paste(signif(as.vector(t(pm)), 6), collapse = ","),
    weights = weights, target = target,
    conf_width = if (target == "precision") conf_width, conf_level = if (target == "precision") conf_level,
    kappa0 = if (target == "test") kappa0, power = if (target == "test") power, alpha = if (target == "test") alpha,
    n_sims = n_sims, seed = seed))
  res <- new_ss_result(out)
  attr(res, "table") <- pm
  res
}
