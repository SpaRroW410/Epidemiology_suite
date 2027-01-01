# Two-arm parallel cluster randomised trial (CHECKLIST TRIAL-33, built 1 Dec 2026): the number of clusters per arm. Formulas from
# Rutterford C, Copas A, Eldridge S. Methods for sample size determination in cluster randomized trials. Int J Epidemiol
# 2015;44(3):1051-1067 (PMC4521133, read in full), which collects them from the original papers (cited there, not read here):
#
#   ICC (rho) as the measure of clustering, cluster size n (mean), coefficient of variation of cluster size CV:
#     design effect           DE = 1 + ((CV^2 + 1) n - 1) rho                                       (eq. 17; eq. 3/5 when CV = 0)
#     continuous, per arm      m = (z_{1-a/2} + z_{1-b})^2 2 sigma^2 / Delta^2 x DE                 (eq. 3)
#     binary, per arm          m = (z_{1-a/2} + z_{1-b})^2 [P1(1-P1) + P2(1-P2)] / Delta^2 x DE     (eq. 5)
#     clusters per arm         c = m / n (rounded up)
#   Coefficient of variation k of the true cluster means / proportions / rates between clusters (Hayes & Bennett 1999), one
#   cluster per arm already added for the normal approximation:
#     continuous   c = 1 + (z + z)^2 [(sigma1^2 + sigma2^2) / n + k^2 (mu1^2 + mu2^2)] / (mu1 - mu2)^2               (eq. 7)
#     binary       c = 1 + (z + z)^2 [P1(1-P1)/n + P2(1-P2)/n + k^2 (P1^2 + P2^2)] / (P1 - P2)^2                 (eq. 8)
#     rate         c = 1 + (z + z)^2 [(r1 + r2) / y + k^2 (r1^2 + r2^2)] / (r1 - r2)^2, y person-years per cluster (eq. 14)
#   Few clusters: the review suggests adding one cluster per arm (Snedecor & Cochran) to the ICC formulas; offered as an option
#   (on by default when the ICC route gives fewer than 30 clusters per arm -- a threshold of mine, said in the help).
# Checked by simulating cluster-level analyses (a t-test on the cluster means, proportions or rates) at the computed number of
# clusters: the power is close to the target (tests).

#' Clusters per arm for a two-arm parallel cluster randomised trial
#'
#' The number of clusters per arm (and people per arm) for comparing two arms when whole clusters are randomised, with the
#' clustering given as an intracluster correlation (ICC, continuous or binary outcome) or as the coefficient of variation k of
#' the true cluster means, proportions or rates (Hayes & Bennett's method; continuous, binary or rate outcome).
#'
#' @param outcome "continuous", "binary" or "rate"
#' @param measure "icc" (intracluster correlation; continuous or binary) or "k" (coefficient of variation between clusters)
#' @param cluster_size Mean number of people per cluster, n (>= 1; not used for a rate)
#' @param icc Intracluster correlation, \[0, 1) (measure = "icc")
#' @param cv_size Coefficient of variation of the cluster sizes (>= 0; 0 = all clusters the same size; measure = "icc")
#' @param k Coefficient of variation of the true cluster means, proportions or rates within an arm (> 0; measure = "k")
#' @param delta,sd Continuous outcome, ICC route: the difference in means and the total SD
#' @param mu1,mu2,sd1,sd2 Continuous outcome, k route: the means and within-cluster SDs in the control and intervention arms
#' @param p1,p2 Binary outcome: the proportions in the control and intervention arms
#' @param r1,r2,person_time Rate outcome: the rates in the control and intervention arms, and the person-time per cluster (same
#'   time unit as the rates)
#' @param alpha Two-sided significance level
#' @param power Desired power
#' @param add_one Add one cluster per arm for a small number of clusters (ICC route; NULL = when fewer than 30 per arm)
#' @return list(clusters_per_arm, clusters_total, people_per_arm, people_total, design_effect, inputs)
#' @examples
#' calc_crt("binary", "icc", cluster_size = 20, icc = 0.05, p1 = 0.3, p2 = 0.2)
#' calc_crt("rate", "k", k = 0.25, r1 = 0.01, r2 = 0.005, person_time = 1000)
#' @export
calc_crt <- function(outcome = c("continuous", "binary", "rate"), measure = c("icc", "k"), cluster_size = NULL, icc = NULL,
                     cv_size = 0, k = NULL, delta = NULL, sd = NULL, mu1 = NULL, mu2 = NULL, sd1 = NULL, sd2 = NULL,
                     p1 = NULL, p2 = NULL, r1 = NULL, r2 = NULL, person_time = NULL, alpha = 0.05, power = 0.8, add_one = NULL) {
  outcome <- match.arg(outcome); measure <- match.arg(measure)
  if (outcome == "rate" && measure == "icc") stop("For a rate outcome give k, the coefficient of variation of the true rates between clusters.")
  .validate_unit_interval(alpha, "alpha"); .validate_unit_interval(power, "power")
  zz <- (stats::qnorm(1 - alpha / 2) + stats::qnorm(power))^2
  if (outcome != "rate") .validate_positive(cluster_size, "cluster_size")
  de <- NULL; people <- NULL
  if (measure == "icc") {
    if (!is.numeric(icc) || length(icc) != 1 || is.na(icc) || icc < 0 || icc >= 1) stop("icc must be a single number in [0, 1).")
    if (!is.numeric(cv_size) || length(cv_size) != 1 || is.na(cv_size) || cv_size < 0) stop("cv_size must be a single number >= 0.")
    de <- 1 + ((cv_size^2 + 1) * cluster_size - 1) * icc
    m_ind <- if (outcome == "continuous") {
      .validate_number(delta, "delta"); .validate_positive(sd, "sd")
      if (isTRUE(all.equal(delta, 0))) stop("delta must differ from 0 (no effect to detect).")
      zz * 2 * sd^2 / delta^2
    } else {
      .validate_unit_interval(p1, "p1"); .validate_unit_interval(p2, "p2")
      if (isTRUE(all.equal(p1, p2))) stop("p1 and p2 must differ (no effect to detect).")
      zz * (p1 * (1 - p1) + p2 * (1 - p2)) / (p1 - p2)^2
    }
    m <- m_ind * de
    c_raw <- m / cluster_size
    c_arm <- ceiling(round(c_raw, 8))
    if (is.null(add_one)) add_one <- c_arm < 30
    if (isTRUE(add_one)) c_arm <- c_arm + 1L
    people <- c_arm * cluster_size
    individual <- ceiling(round(m_ind, 8))
  } else {
    .validate_positive(k, "k")
    c_raw <- switch(outcome,
      continuous = {
        .validate_number(mu1, "mu1"); .validate_number(mu2, "mu2"); .validate_positive(sd1, "sd1"); .validate_positive(sd2, "sd2")
        if (isTRUE(all.equal(mu1, mu2))) stop("mu1 and mu2 must differ (no effect to detect).")
        1 + zz * ((sd1^2 + sd2^2) / cluster_size + k^2 * (mu1^2 + mu2^2)) / (mu1 - mu2)^2
      },
      binary = {
        .validate_unit_interval(p1, "p1"); .validate_unit_interval(p2, "p2")
        if (isTRUE(all.equal(p1, p2))) stop("p1 and p2 must differ (no effect to detect).")
        1 + zz * (p1 * (1 - p1) / cluster_size + p2 * (1 - p2) / cluster_size + k^2 * (p1^2 + p2^2)) / (p1 - p2)^2
      },
      rate = {
        .validate_positive(r1, "r1"); .validate_positive(r2, "r2"); .validate_positive(person_time, "person_time")
        if (isTRUE(all.equal(r1, r2))) stop("r1 and r2 must differ (no effect to detect).")
        1 + zz * ((r1 + r2) / person_time + k^2 * (r1^2 + r2^2)) / (r1 - r2)^2
      })
    c_arm <- ceiling(round(c_raw, 8)); add_one <- TRUE    # already includes the one extra cluster
    if (outcome != "rate") people <- c_arm * cluster_size
    individual <- NULL
  }
  new_ss_result(list(
    clusters_per_arm = as.integer(c_arm), clusters_total = as.integer(2 * c_arm),
    people_per_arm = people, people_total = if (!is.null(people)) 2 * people,
    person_time_per_arm = if (outcome == "rate") c_arm * person_time,
    design_effect = de, individual_per_arm = individual, clusters_unrounded = c_raw,
    inputs = list(outcome = outcome, measure = measure, cluster_size = cluster_size, icc = icc, cv_size = cv_size, k = k,
                  delta = delta, sd = sd, mu1 = mu1, mu2 = mu2, sd1 = sd1, sd2 = sd2, p1 = p1, p2 = p2, r1 = r1, r2 = r2,
                  person_time = person_time, alpha = alpha, power = power, add_one = add_one)
  ))
}
