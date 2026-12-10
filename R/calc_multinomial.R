# Nominal (unordered) outcome: multinomial logistic regression with one predictor (GEN-75, the open half of the ordinal /
# multinomial item; built 11 Dec 2026). The likelihood-ratio test that the predictor has no effect on any category (K - 1
# coefficients, df = K - 1) has, for large n, a noncentral chi-square distribution whose noncentrality is n times twice the
# expected Kullback-Leibler divergence between the true category probabilities given the predictor and the best fit of the
# model without it -- the marginal category probabilities (Self, Mauritsen & Ohara 1992; for a continuous predictor, Shieh
# 2000). With a binary predictor this is the likelihood-ratio (G-squared) test of the 2 x K table.

# Gauss-Hermite nodes and weights for E[f(X)], X ~ N(0, 1) (Golub-Welsch)
.gh_normal <- function(m = 60) {
  b <- sqrt(seq_len(m - 1) / 2)
  J <- matrix(0, m, m); J[cbind(1:(m - 1), 2:m)] <- b; J[cbind(2:m, 1:(m - 1))] <- b
  e <- eigen(J, symmetric = TRUE)
  list(x = sqrt(2) * e$values, w = e$vectors[1, ]^2)
}

# category probabilities at predictor value x: p_j(x) proportional to p_ref_j * OR_j^x (OR_1 = 1, the reference category)
.mnl_probs <- function(p_ref, or, x) {
  lp <- outer(x, log(c(1, or))) + matrix(log(p_ref), length(x), length(p_ref), byrow = TRUE)
  lp <- exp(lp - apply(lp, 1, max))
  lp / rowSums(lp)
}

#' Sample size for multinomial (nominal-outcome) logistic regression with one predictor
#'
#' The outcome has K unordered categories (category 1 the reference); the predictor is binary (two groups) or continuous
#' (standard normal: odds ratios per SD). Sample size for the likelihood-ratio test that the predictor changes none of the
#' category odds (df = K - 1), from the noncentral chi-square with the expected noncentrality of Self, Mauritsen & Ohara
#' (1992) and Shieh (2000).
#'
#' @param p_ref Category probabilities in the reference group (binary predictor) or at the predictor's mean (continuous);
#'   at least 3 categories (2 is the ordinary logistic case), each in (0, 1), adding up to 1
#' @param odds_ratios Odds ratios of categories 2, ..., K against category 1: between the groups (binary) or per SD of the
#'   predictor (continuous); length K - 1, positive, not all 1
#' @param predictor "binary" or "continuous"
#' @param fraction With a binary predictor, the share of the sample in the second group (0, 1)
#' @param alpha Significance level (0, 1)
#' @param power Desired power (0, 1)
#' @return A `ss_result` list: n (total), df, ncp_per_subject (the noncentrality for one subject), achieved_power,
#'   p_second (binary: the category probabilities in the second group) or p_marginal (continuous: averaged over the
#'   predictor), inputs.
#' @references Self SG, Mauritsen RH, Ohara J. Power calculations for likelihood ratio tests in generalized linear models.
#'   Biometrics. 1992;48(1):31-39. Shieh G. On power and sample size calculations for likelihood ratio tests in generalized
#'   linear models. Biometrics. 2000;56(4):1192-1196. doi:10.1111/j.0006-341x.2000.01192.x
#' @examples
#' calc_multinomial_logistic(p_ref = c(0.5, 0.3, 0.2), odds_ratios = c(1.5, 2), predictor = "binary")
#' @export
calc_multinomial_logistic <- function(p_ref, odds_ratios, predictor = c("binary", "continuous"), fraction = 0.5,
                                      alpha = 0.05, power = 0.8) {
  predictor <- match.arg(predictor)
  if (!is.numeric(p_ref) || length(p_ref) < 3 || anyNA(p_ref) || any(p_ref <= 0) || any(p_ref >= 1))
    stop("p_ref must give at least 3 category probabilities, each strictly between 0 and 1.", call. = FALSE)
  if (abs(sum(p_ref) - 1) > 1e-6) stop("p_ref must add up to 1 (100%).", call. = FALSE)
  K <- length(p_ref)
  if (!is.numeric(odds_ratios) || length(odds_ratios) != K - 1 || anyNA(odds_ratios) || any(odds_ratios <= 0))
    stop(sprintf("odds_ratios must give a positive odds ratio for each of categories 2 to %d (%d values).", K, K - 1), call. = FALSE)
  if (all(abs(odds_ratios - 1) < 1e-12)) stop("At least one odds ratio must differ from 1 (no effect to detect).", call. = FALSE)
  .validate_unit_interval(fraction, "fraction")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  p_ref <- p_ref / sum(p_ref)
  if (predictor == "binary") {
    P <- .mnl_probs(p_ref, odds_ratios, c(0, 1))
    w <- c(1 - fraction, fraction)
  } else {
    gh <- .gh_normal()
    P <- .mnl_probs(p_ref, odds_ratios, gh$x)
    w <- gh$w
  }
  pbar <- colSums(P * w)
  ncp1 <- 2 * sum(w * rowSums(P * log(P / matrix(pbar, nrow(P), K, byrow = TRUE))))
  df <- K - 1
  crit <- stats::qchisq(1 - alpha, df)
  pow <- function(n) stats::pchisq(crit, df, ncp = n * ncp1, lower.tail = FALSE)
  hi <- 100
  while (pow(hi) < power) hi <- hi * 2
  n <- ceiling(stats::uniroot(function(n) pow(n) - power, c(1e-6, hi), tol = 1e-10)$root - 1e-9)
  out <- list(n = n, df = df, ncp_per_subject = ncp1, achieved_power = pow(n))
  if (predictor == "binary") {
    # whole groups: the total is their sum (at least the n from the formula)
    out$n_group_1 <- ceiling(n * (1 - fraction) - 1e-9); out$n_group_2 <- ceiling(n * fraction - 1e-9)
    out$n <- out$n_group_1 + out$n_group_2
    out$achieved_power <- pow(out$n)
    out$p_second <- P[2, ]
  } else out$p_marginal <- pbar
  out$inputs <- list(p_ref = p_ref, odds_ratios = odds_ratios, predictor = predictor, fraction = fraction, alpha = alpha,
                     power = power)
  new_ss_result(out)
}
