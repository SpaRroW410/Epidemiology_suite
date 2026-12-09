# Pure calculation functions for Lot Quality Assurance Sampling (LQAS)
# sample size. No Shiny dependency here so these are directly
# unit-testable (see tests/testthat).

#' Sample size for a Lot Quality Assurance Sampling (LQAS) survey
#'
#' Finds the smallest sample size n and decision threshold d (accept the
#' "lot"/area as high-performing if X >= d successes are observed out of n)
#' such that both classification-error risks are controlled: the
#' probability of misclassifying a truly high-performing area (indicator
#' proportion = p_upper) as low-performing is at most alpha, and the
#' probability of misclassifying a truly low-performing area (indicator
#' proportion = p_lower) as high-performing is at most beta. This is the
#' standard binomial operating-characteristic-curve construction used
#' throughout the LQAS literature (Robertson & Valadez 2006; originally
#' from classical acceptance sampling). No R package implements this
#' (confirmed not installed / not on the reachable CRAN mirror), but the
#' method is a direct, exact application of the binomial CDF, so it is
#' implemented directly with base R's pbinom() rather than approximated.
#'
#' Verified against a real published worked example (the widely-used
#' "n=19" LQAS rule for a 50%/80% coverage threshold pair): at
#' alpha=beta=0.10 this search recovers exactly n=19, d=13, matching the
#' published rule's own reported classification-error figures (~6.8% and
#' ~8.4%, total ~15%, "below 20%") -- see tests/testthat/test-calc_lqas.R.
#'
#' @param p_upper Indicator proportion defining an acceptable/high-performing
#'   area (0,1); must exceed p_lower
#' @param p_lower Indicator proportion defining an unacceptable/low-performing
#'   area (0,1)
#' @param alpha Producer's risk: max acceptable probability of classifying a
#'   truly high-performing area (at p_upper) as low-performing; default 0.10
#' @param beta Consumer's risk: max acceptable probability of classifying a
#'   truly low-performing area (at p_lower) as high-performing; default 0.10
#' @param n_max Upper search bound on n; default 2000
#' @return list(n, d, alpha_achieved, beta_achieved, inputs)
#' @examples
#' calc_lqas(p_upper = 0.8, p_lower = 0.5, alpha = 0.1, beta = 0.1)
#' @export
calc_lqas <- function(p_upper, p_lower, alpha = 0.10, beta = 0.10, n_max = 2000) {
  .validate_unit_interval(p_upper, "p_upper")
  .validate_unit_interval(p_lower, "p_lower")
  if (p_upper <= p_lower) stop("p_upper must be strictly greater than p_lower.")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(beta, "beta")
  if (!is.numeric(n_max) || length(n_max) != 1 || is.na(n_max) || n_max < 2) {
    stop("n_max must be a single number >= 2.")
  }

  for (n in 2:n_max) {
    ds <- 1:n
    alpha_d <- pbinom(ds - 1, n, p_upper)      # P(X < d | p = p_upper)
    beta_d <- 1 - pbinom(ds - 1, n, p_lower)   # P(X >= d | p = p_lower)
    valid <- which(alpha_d <= alpha & beta_d <= beta)
    if (length(valid) > 0) {
      best <- valid[which.min(alpha_d[valid] + beta_d[valid])]
      return(new_ss_result(list(
        n = n, d = ds[best],
        alpha_achieved = alpha_d[best], beta_achieved = beta_d[best],
        inputs = list(p_upper = p_upper, p_lower = p_lower, alpha = alpha, beta = beta)
      )))
    }
  }
  stop(sprintf("No feasible sample size found up to n_max=%d (thresholds likely too close together).", n_max))
}

# Probabilities of 0..k favourable outcomes in one cluster of k when the
# cluster's own proportion varies as Beta with mean p and intraclass
# correlation icc (the beta-binomial); icc = 0 is the plain binomial.
.lqas_bb_pmf <- function(k, p, icc) {
  x <- 0:k
  if (icc == 0) return(stats::dbinom(x, k, p))
  a <- p * (1 - icc) / icc
  b <- (1 - p) * (1 - icc) / icc
  exp(lchoose(k, x) + lbeta(x + a, k - x + b) - lbeta(a, b))
}

# Distribution of the total over m independent clusters: the m-fold
# convolution of the one-cluster probabilities.
# The sum of m clusters' counts takes values 0..m*k, so a discrete Fourier
# transform of that length raised to the m-th power is the exact (circular,
# with no wrap-around) m-fold convolution.
.lqas_cluster_total_pmf <- function(k, m, p, icc) {
  f <- .lqas_bb_pmf(k, p, icc)
  len <- m * k + 1
  out <- Re(stats::fft(stats::fft(c(f, numeric(len - k - 1)))^m, inverse = TRUE)) / len
  out <- pmax(out, 0)
  out / sum(out)
}

# Risks of every decision rule d = 1..n for m clusters of k.
.lqas_cluster_risks <- function(k, m, p_upper, p_lower, icc) {
  cdf_u <- c(0, cumsum(.lqas_cluster_total_pmf(k, m, p_upper, icc)))
  cdf_l <- c(0, cumsum(.lqas_cluster_total_pmf(k, m, p_lower, icc)))
  ds <- seq_len(m * k)
  # cdf[j] = P(X <= j - 2) = P(X < j - 1), so P(X < d) = cdf[d + 1]
  list(d = ds, alpha = cdf_u[ds + 1], beta = 1 - cdf_l[ds + 1])
}

#' Sample size for a cluster LQAS survey (C-LQAS)
#'
#' Lot quality assurance sampling when the sample is taken as \code{clusters}
#' clusters (villages, health workers' catchments) of \code{k} people each
#' rather than by simple random sampling. People in one cluster are alike, so
#' the count X of favourable outcomes is more spread out than a binomial
#' count and the classical LQAS rule misclassifies more often. Following
#' Hedt-Gauthier et al. (2013), each cluster's count is beta-binomial with
#' intraclass correlation \code{icc}, and X is the sum over the clusters. For
#' the number of clusters given, the function finds the smallest number per
#' cluster \code{k} for which some decision rule d gives
#' \eqn{P(X < d \mid p_u) \le \alpha} and \eqn{P(X \ge d \mid p_l) \le \beta};
#' among the rules that qualify it takes the one with the smallest total
#' error, as \code{\link{calc_lqas}} does.
#'
#' Reproduces Table 1 of Hedt-Gauthier et al. (2013) (thresholds 25\% and
#' 5\%, both risks 0.10), including the cells where too few clusters make
#' the risks unreachable. The direction of the rule does not matter: the
#' paper counts defects and calls a cell poor when X >= d; here X counts the
#' favourable outcome and the area is high-performing when X >= d, which is
#' the same calculation.
#'
#' @param p_upper Proportion defining an acceptable area (0, 1); above p_lower
#' @param p_lower Proportion defining an unacceptable area (0, 1)
#' @param icc Intraclass correlation of the outcome within a cluster, in [0, 1)
#' @param clusters Number of clusters to sample (an integer, at least 1)
#' @param alpha Maximum risk of calling an area at p_upper low-performing
#' @param beta Maximum risk of calling an area at p_lower high-performing
#' @param k_max Largest number per cluster to try; default 500
#' @return An \code{ss_result} list: \code{n} (clusters times k), \code{k}
#'   (people per cluster), \code{clusters}, \code{d}, \code{alpha_achieved},
#'   \code{beta_achieved}, \code{n_srs} and \code{d_srs} (the LQAS rule under
#'   simple random sampling, for comparison), \code{inputs}.
#' @references Hedt-Gauthier BL, Mitsunaga T, Hund L, Olives C, Pagano M.
#'   The effect of clustering on lot quality assurance sampling: a
#'   probabilistic model to calculate sample sizes for quality assessments.
#'   Emerg Themes Epidemiol. 2013;10(1):11. \doi{10.1186/1742-7622-10-11}
#' @examples
#' calc_lqas_cluster(p_upper = 0.25, p_lower = 0.05, icc = 0.1, clusters = 4)
#' @export
calc_lqas_cluster <- function(p_upper, p_lower, icc, clusters, alpha = 0.10, beta = 0.10,
                              k_max = 500) {
  .validate_unit_interval(p_upper, "p_upper")
  .validate_unit_interval(p_lower, "p_lower")
  if (p_upper <= p_lower) stop("p_upper must be strictly greater than p_lower.")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(beta, "beta")
  if (!is.numeric(icc) || length(icc) != 1 || is.na(icc) || icc < 0 || icc >= 1) {
    stop("icc must be a single number in [0, 1).")
  }
  if (!is.numeric(clusters) || length(clusters) != 1 || is.na(clusters) || clusters < 1 ||
      clusters != round(clusters)) {
    stop("clusters must be a whole number of at least 1.")
  }
  if (!is.numeric(k_max) || length(k_max) != 1 || is.na(k_max) || k_max < 1) {
    stop("k_max must be a single number >= 1.")
  }

  srs <- calc_lqas(p_upper = p_upper, p_lower = p_lower, alpha = alpha, beta = beta)
  feasible <- function(r) which(r$alpha <= alpha & r$beta <= beta)
  # The risks fall towards a limit as k grows (the binomial noise within a
  # cluster vanishes), so in practice a design that fails at k_max fails for
  # every smaller k too: checking it first spares the search.
  if (length(feasible(.lqas_cluster_risks(k_max, clusters, p_upper, p_lower, icc))) > 0) {
    for (k in seq_len(k_max)) {
      r <- .lqas_cluster_risks(k, clusters, p_upper, p_lower, icc)
      valid <- feasible(r)
      if (length(valid) > 0) {
        best <- valid[which.min(r$alpha[valid] + r$beta[valid])]
        return(new_ss_result(list(
          n = clusters * k, k = k, clusters = clusters, d = r$d[best],
          alpha_achieved = r$alpha[best], beta_achieved = r$beta[best],
          n_srs = srs$n, d_srs = srs$d,
          inputs = list(p_upper = p_upper, p_lower = p_lower, icc = icc, clusters = clusters,
                        alpha = alpha, beta = beta)
        )))
      }
    }
  }
  stop(sprintf(paste(
    "No rule with %d clusters meets both risks, even with %d people per cluster:",
    "with this intraclass correlation, sample more clusters."), clusters, k_max))
}
