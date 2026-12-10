# Multilevel (mixed-model) longitudinal power: 2-level (subjects with
# repeated measures) and 3-level (subjects nested in clusters, e.g. a
# cluster-randomized trial with repeated measures) designs -- the
# "closed-form, equal group/cluster sizes, no missing data" case of
# `powerlmm::study_parameters()` + `get_power()`.
#
# Reimplemented from scratch by reading that package's own source
# (`get_se_classic()` and `var_T()` in R/power.R, and the var_ratio/icc_slope
# variance-component solving in R/setup.R) -- installed in this sandbox via
# the github.com/cran/powerlmm mirror (see the Trial Sequential Analysis
# entry in docs/archive/checklist_by_design.md's Phase 6 batch 4 for how that route
# was found), then used purely as a verification oracle per this project's
# vendoring policy: no new runtime dependency is added.
#
# Verified exactly (bit-for-bit) against real `powerlmm::get_power()` calls
# for both the 2-level and 3-level cases, including confirming a genuine and
# non-obvious property of the underlying model: under `powerlmm`'s own
# default (uncorrelated random intercept/slope, `cor_subject = cor_cluster =
# 0`), icc_pre_subject and icc_pre_cluster have NO effect on the power of
# this slope-difference test -- confirmed directly by running the real
# package across 5 (2-level) and 6 (3-level) different ICC values with every
# other input held fixed and observing bit-identical power each time. Those
# two inputs describe baseline (intercept) variance, which this test's
# noncentrality parameter does not depend on -- so they are honestly left
# out of this calculator's inputs rather than included as inert decoration.
# `icc_slope` (the fraction of *slope* variance that is between-cluster, not
# between-subject) does matter for the 3-level case and is kept.
#
# Dropout (GEN-70, 11 Dec 2026): with `dropout`, the closed form gives way to the matrix calculation powerlmm uses for
# missing data (get_power() with dropout_manual() or dropout_weibull(), "matrix" type). A subject who drops out after
# occasion m is observed at occasions 1..m; with X_m = (1, t_1..t_m) and V_m = X_m G X_m' + sigma^2 I (G the random intercept
# and slope covariance), the expected information per subject is M = sum_m pi_m X_m' V_m^{-1} X_m, pi_m the share whose last
# occasion is m. Two levels: Var(slope) = [M^{-1}]_22 / n2 per arm. Three levels: a cluster of n2 subjects has information
# ((n2 M)^{-1} + G3)^{-1} (G3 the cluster-level covariance), so Var(slope) = ([(n2 M)^{-1}]_22 + v1^2) / n3 per arm. Here the
# baseline (intercept) variance and its correlation with the slope do matter, through the subjects who leave early.
# powerlmm assigns the dropouts at random to subjects, after rounding their number: in two levels this gives exactly the
# expected information whenever the numbers are whole; in three levels its clusters differ in how many dropouts they have,
# which raises the variance slightly over the "typical cluster" used here (checked against powerlmm and by simulation in
# tests/testthat/test-calc_multilevel_dropout.R).

.var_T <- function(n1, T_end) {
  T_end^2 * (n1 + 1) / (12 * (n1 - 1))
}

# Retention at each occasion (share still observed) from the cumulative dropout (powerlmm's dropout_manual()), checked.
.ml_retention <- function(dropout, n1, label) {
  if (!is.numeric(dropout) || length(dropout) != n1 || anyNA(dropout))
    stop(sprintf("%s must give the cumulative dropout at each of the %d occasions.", label, n1), call. = FALSE)
  if (dropout[1] != 0) stop(sprintf("%s must be 0 at the first occasion (everyone is measured at baseline).", label), call. = FALSE)
  if (any(dropout < 0) || any(dropout >= 1)) stop(sprintf("%s must be at least 0 and below 1.", label), call. = FALSE)
  if (any(diff(dropout) < -1e-12)) stop(sprintf("%s cannot fall from one occasion to the next (it is cumulative).", label), call. = FALSE)
  1 - dropout
}

#' Cumulative dropout at each occasion from a Weibull curve (as powerlmm's dropout_weibull())
#'
#' The share of subjects who have dropped out by each of `n1` equally spaced occasions, when `proportion` have dropped out by
#' the last one and the timing follows a Weibull curve: retention (1 - proportion)^((t / T)^rate). A `rate` below 1 puts most
#' dropout early, above 1 late. For the `dropout` argument of [calc_multilevel_two_level()] and [calc_multilevel_three_level()].
#' @param n1 Number of occasions (>= 2)
#' @param proportion Share who have dropped out by the last occasion, in \[0, 1)
#' @param rate Shape of the curve (> 0)
#' @return Numeric vector of length `n1`, starting at 0
#' @examples
#' multilevel_dropout_weibull(11, proportion = 0.3, rate = 2)
#' @export
multilevel_dropout_weibull <- function(n1, proportion, rate) {
  if (!is.numeric(n1) || length(n1) != 1 || n1 < 2 || n1 != round(n1)) stop("n1 must be a whole number, 2 or more.", call. = FALSE)
  if (!is.numeric(proportion) || length(proportion) != 1 || is.na(proportion) || proportion < 0 || proportion >= 1)
    stop("proportion must be at least 0 and below 1.", call. = FALSE)
  .validate_positive(rate, "rate")
  tt <- seq(0, 1, length.out = n1)
  1 - (1 - proportion)^(tt^rate)
}

# Expected information about (intercept, slope) per subject, over the dropout patterns.
.ml_info_per_subject <- function(times, retention, G, sigma2) {
  n1 <- length(times)
  prob <- retention - c(retention[-1], 0)
  M <- matrix(0, 2, 2)
  for (m in seq_len(n1)) {
    if (prob[m] <= 0) next
    X <- cbind(1, times[seq_len(m)])
    V <- X %*% G %*% t(X) + diag(sigma2, m)
    M <- M + prob[m] * crossprod(X, solve(V, X))
  }
  M
}

.noncentral_t_power_two_sided <- function(lambda, df, alpha) {
  crit <- qt(1 - alpha / 2, df)
  pt(crit, df, ncp = abs(lambda), lower.tail = FALSE) +
    pt(-crit, df, ncp = abs(lambda), lower.tail = TRUE)
}

#' Subjects per arm for a two-level longitudinal design (subjects with repeated measures)
#'
#' Power of the test of a difference in slopes between two arms when each subject is measured repeatedly (random intercept
#' and random slope, equal numbers of subjects per arm, equally spaced occasions, no missing data). The closed form of
#' `powerlmm::study_parameters()` with `get_power()`, which it reproduces exactly (see the file header for how it was checked).
#' @param n1 Number of measurement occasions per subject (at least 2: a baseline and at least one follow-up), equally spaced.
#' @param T_end Study duration: the time of the last measurement, the first being at time 0 (any time unit).
#' @param var_ratio Variance of the subject-level slopes divided by the residual variance `sigma_error^2` (greater than 0).
#' @param delta Expected difference between the two arms in the outcome at the end of the study, that is the slope difference times `T_end` (not 0).
#' @param sigma_error Residual (single-occasion) standard deviation, default 10.
#' @param alpha Significance level (type I error rate), strictly between 0 and 1.
#' @param power Desired power, strictly between 0 and 1.
#' @param dropout Cumulative share of subjects who have dropped out by each occasion (length `n1`, starting at 0, never
#'   falling; see [multilevel_dropout_weibull()]), or NULL for no dropout. Dropouts are missing from then on; the analysis
#'   uses all their earlier measurements (missing at random).
#' @param dropout_b Dropout in the treatment arm, if it differs; defaults to `dropout`.
#' @param icc_pre_subject With dropout: the share of the variance at baseline that lies between subjects, in \[0, 1).
#' @param cor_subject With dropout: correlation of a subject's random intercept and slope, in (-1, 1).
#' @return A named list of class `ss_result` (printed by `print()`) with the components `n_per_arm`, `n_total`, `achieved_power` and `inputs`, the arguments the result was calculated from; with dropout also `n_per_arm_no_dropout`.
#' @examples
#' calc_multilevel_two_level(n1 = 11, T_end = 10, var_ratio = 0.02, delta = -0.9, sigma_error = 10,
#'     dropout = multilevel_dropout_weibull(11, proportion = 0.3, rate = 2))
#' calc_multilevel_two_level(n1 = 11, T_end = 10, var_ratio = 0.02, delta = -0.9, 
#'     sigma_error = 10, alpha = 0.05, power = 0.8)
#' @export
calc_multilevel_two_level <- function(n1, T_end, var_ratio, delta, sigma_error = 10,
                                       alpha = 0.05, power = 0.8, dropout = NULL, dropout_b = dropout,
                                       icc_pre_subject = 0.5, cor_subject = 0) {
  .validate_positive(n1, "n1 (number of measurement occasions)")
  if (n1 < 2) stop("n1 must be at least 2 (a baseline and at least one follow-up).")
  .validate_positive(T_end, "T_end (study duration)")
  .validate_positive(var_ratio, "var_ratio")
  .validate_number(delta, "delta")
  if (isTRUE(all.equal(delta, 0))) stop("delta must be nonzero.")
  .validate_positive(sigma_error, "sigma_error")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  u1 <- sqrt(var_ratio * sigma_error^2)
  sx <- .var_T(n1, T_end)
  slope_diff <- delta / T_end
  unit_var <- rep((sigma_error^2 + n1 * u1^2 * sx) / (n1 * sx), 2)   # per subject, control and treatment arms
  unit_var_complete <- unit_var
  if (!is.null(dropout)) {
    if (n1 != round(n1)) stop("n1 must be a whole number with dropout.", call. = FALSE)
    if (is.null(dropout_b)) dropout_b <- dropout
    r_a <- .ml_retention(dropout, n1, "dropout"); r_b <- .ml_retention(dropout_b, n1, "dropout_b")
    .validate_ml_baseline(icc_pre_subject, cor_subject)
    u0sq <- sigma_error^2 * icc_pre_subject / (1 - icc_pre_subject)
    G <- matrix(c(u0sq, cor_subject * sqrt(u0sq) * u1, cor_subject * sqrt(u0sq) * u1, u1^2), 2)
    times <- seq(0, T_end, length.out = n1)
    unit_var <- vapply(list(r_a, r_b), function(r) solve(.ml_info_per_subject(times, r, G, sigma_error^2))[2, 2], 0)
  }

  power_at_n2 <- function(n2, uv = unit_var) {
    se <- sqrt(sum(uv) / n2)
    df <- 2 * n2 - 2
    .noncentral_t_power_two_sided(slope_diff / se, df, alpha)
  }
  solve_n2 <- function(uv) ceiling(uniroot(function(n2) power_at_n2(n2, uv) - power, interval = c(3, 1e6))$root)
  n2 <- solve_n2(unit_var)

  out <- list(
    n_per_arm = n2,
    n_total = 2 * n2,
    achieved_power = power_at_n2(n2),
    inputs = list(n1 = n1, T_end = T_end, var_ratio = var_ratio, delta = delta,
                  sigma_error = sigma_error, alpha = alpha, power = power)
  )
  if (!is.null(dropout)) {
    out$n_per_arm_no_dropout <- solve_n2(unit_var_complete)
    out$inputs <- c(out$inputs, list(dropout = dropout, dropout_b = dropout_b, icc_pre_subject = icc_pre_subject,
                                     cor_subject = cor_subject))
  }
  new_ss_result(out)
}

.validate_ml_baseline <- function(icc_pre_subject, cor_subject, icc_pre_cluster = 0) {
  if (!is.numeric(icc_pre_subject) || length(icc_pre_subject) != 1 || is.na(icc_pre_subject) || icc_pre_subject < 0 || icc_pre_subject >= 1)
    stop("icc_pre_subject must be at least 0 and below 1.", call. = FALSE)
  if (!is.numeric(icc_pre_cluster) || length(icc_pre_cluster) != 1 || is.na(icc_pre_cluster) || icc_pre_cluster < 0 ||
      icc_pre_cluster > icc_pre_subject)
    stop("icc_pre_cluster must be at least 0 and no larger than icc_pre_subject.", call. = FALSE)
  if (!is.numeric(cor_subject) || length(cor_subject) != 1 || is.na(cor_subject) || abs(cor_subject) >= 1)
    stop("cor_subject must be between -1 and 1.", call. = FALSE)
}

#' Clusters per arm for a three-level longitudinal design (subjects nested in clusters)
#'
#' As [calc_multilevel_two_level()], with subjects nested in clusters that are the unit of randomisation (for example a
#' cluster-randomised trial with repeated measures): the number of clusters per arm, for a given number of subjects per cluster.
#' @param n1 Number of measurement occasions per subject (at least 2), equally spaced.
#' @param n2 Subjects per cluster: one number, or the sizes of clusters that differ in size (the sizes are used in turn as
#'   more clusters are needed; the variance is that of powerlmm's `unequal_clusters()`).
#' @param T_end Study duration: the time of the last measurement, the first being at time 0 (any time unit).
#' @param var_ratio Variance of the subject-level slopes divided by the residual variance `sigma_error^2` (greater than 0).
#' @param icc_slope Share of the slope variance that lies between clusters rather than between subjects of the same cluster, in \[0, 1).
#' @param delta Expected difference between the two arms in the outcome at the end of the study, that is the slope difference times `T_end` (not 0).
#' @param sigma_error Residual (single-occasion) standard deviation, default 10.
#' @param alpha Significance level (type I error rate), strictly between 0 and 1.
#' @param power Desired power, strictly between 0 and 1.
#' @param dropout,dropout_b,cor_subject As in [calc_multilevel_two_level()].
#' @param icc_pre_subject With dropout or unequal cluster sizes: the share of the variance at baseline that lies between
#'   subjects, clusters included (as in powerlmm), in \[0, 1).
#' @param icc_pre_cluster With dropout or unequal cluster sizes: the share of the variance at baseline that lies between
#'   clusters, no larger than `icc_pre_subject` (with equal clusters it only fixes the subject-level part of
#'   `icc_pre_subject`; with unequal ones the cluster random intercept also changes the weights of the clusters).
#' @param cor_cluster With unequal cluster sizes: correlation of a cluster's random intercept and slope, in \[-1, 1].
#' @return A named list of class `ss_result` (printed by `print()`) with the components `n_clusters_per_arm`, `n_subjects_per_cluster`, `n_total_clusters`, `n_total_subjects`, `achieved_power` and `inputs`, the arguments the result was calculated from; with dropout also `n_clusters_per_arm_no_dropout`; with unequal cluster sizes also `n_clusters_per_arm_equal` (clusters all of the mean size).
#' @examples
#' calc_multilevel_three_level(n1 = 11, n2 = 10, T_end = 10, var_ratio = 0.02, icc_slope = 0.1, 
#'     delta = -0.9, sigma_error = 10, alpha = 0.05, power = 0.8)
#' @export
calc_multilevel_three_level <- function(n1, n2, T_end, var_ratio, icc_slope, delta,
                                         sigma_error = 10, alpha = 0.05, power = 0.8, dropout = NULL, dropout_b = dropout,
                                         icc_pre_subject = 0.5, icc_pre_cluster = 0, cor_subject = 0, cor_cluster = 0) {
  .validate_positive(n1, "n1 (number of measurement occasions)")
  if (n1 < 2) stop("n1 must be at least 2 (a baseline and at least one follow-up).")
  if (!is.numeric(n2) || !length(n2) || anyNA(n2) || any(n2 <= 0))
    stop("n2 (subjects per cluster) must be positive: one number, or the size of each cluster.", call. = FALSE)
  unequal <- length(n2) > 1 && length(unique(n2)) > 1
  if (!unequal) n2 <- n2[1]
  .validate_positive(T_end, "T_end (study duration)")
  .validate_positive(var_ratio, "var_ratio")
  .validate_unit_interval(icc_slope, "icc_slope")
  .validate_number(delta, "delta")
  if (isTRUE(all.equal(delta, 0))) stop("delta must be nonzero.")
  .validate_positive(sigma_error, "sigma_error")
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")

  u1 <- sqrt(var_ratio * sigma_error^2 * (1 - icc_slope))
  v1 <- sqrt(var_ratio * sigma_error^2 * icc_slope)
  sx <- .var_T(n1, T_end)
  slope_diff <- delta / T_end

  # per cluster, control and treatment arms
  cluster_var <- rep((sigma_error^2 + n1 * u1^2 * sx + n1 * n2 * v1^2 * sx) / (n1 * n2 * sx), 2)
  cluster_var_complete <- cluster_var
  # Unequal cluster sizes (n2 a vector: the sizes of the clusters, repeated as more clusters are needed). Each cluster's
  # information on (intercept, slope) is ((n2_j M)^-1 + G3)^-1, M a subject's information and G3 the covariance of the
  # cluster's random intercept and slope; the arm's variance of the slope is [(sum of the clusters' information)^-1]_22, the
  # sum over the actual clusters: n3 clusters take the sizes n2[1], n2[2], ... in turn (as powerlmm's unequal_clusters() with
  # rep(n2, length.out = n3)). The cluster random intercept and its correlation with the slope matter here (they cancel when
  # all clusters are equal).
  if (unequal) {
    .validate_ml_baseline(icc_pre_subject, cor_subject, icc_pre_cluster)
    if (!is.numeric(cor_cluster) || length(cor_cluster) != 1 || is.na(cor_cluster) || abs(cor_cluster) > 1)
      stop("cor_cluster must be a correlation between -1 and 1.", call. = FALSE)
    if (n1 != round(n1)) stop("n1 must be a whole number with unequal cluster sizes.", call. = FALSE)
    u0sq <- sigma_error^2 / (1 - icc_pre_subject) * (icc_pre_subject - icc_pre_cluster)
    v0sq <- sigma_error^2 / (1 - icc_pre_subject) * icc_pre_cluster
    G <- matrix(c(u0sq, cor_subject * sqrt(u0sq) * u1, cor_subject * sqrt(u0sq) * u1, u1^2), 2)
    G3 <- matrix(c(v0sq, cor_cluster * sqrt(v0sq) * v1, cor_cluster * sqrt(v0sq) * v1, v1^2), 2)
    times <- seq(0, T_end, length.out = n1)
    size_info <- function(r, sizes = n2) {
      M <- .ml_info_per_subject(times, r, G, sigma_error^2)
      lapply(sizes, function(m) solve(solve(m * M) + G3))
    }
    unit_var <- function(r, sizes = n2) solve(Reduce(`+`, size_info(r, sizes)) / length(sizes))[2, 2]
    info_a <- info_b <- info_complete <- size_info(rep(1, n1))
    cluster_var <- cluster_var_complete <- rep(unit_var(rep(1, n1)), 2)
    cluster_var_equal <- rep(unit_var(rep(1, n1), mean(n2)), 2)
  }
  if (!is.null(dropout)) {
    if (n1 != round(n1)) stop("n1 must be a whole number with dropout.", call. = FALSE)
    if (is.null(dropout_b)) dropout_b <- dropout
    r_a <- .ml_retention(dropout, n1, "dropout"); r_b <- .ml_retention(dropout_b, n1, "dropout_b")
    .validate_ml_baseline(icc_pre_subject, cor_subject, icc_pre_cluster)
    u0sq <- sigma_error^2 / (1 - icc_pre_subject) * (icc_pre_subject - icc_pre_cluster)
    G <- matrix(c(u0sq, cor_subject * sqrt(u0sq) * u1, cor_subject * sqrt(u0sq) * u1, u1^2), 2)
    times <- seq(0, T_end, length.out = n1)
    if (unequal) {
      cluster_var_equal <- vapply(list(r_a, r_b), unit_var, 0, sizes = mean(n2))
      info_a <- size_info(r_a); info_b <- size_info(r_b)
    }
    cluster_var <- if (unequal) vapply(list(r_a, r_b), unit_var, 0) else
      vapply(list(r_a, r_b), function(r) solve(n2 * .ml_info_per_subject(times, r, G, sigma_error^2))[2, 2] + v1^2, 0)
  }

  power_at_n3 <- function(n3, cv = cluster_var) {
    se <- sqrt(sum(cv) / n3)
    df <- 2 * n3 - 2
    .noncentral_t_power_two_sided(slope_diff / se, df, alpha)
  }
  solve_n3 <- function(cv) ceiling(uniroot(function(n3) power_at_n3(n3, cv) - power, interval = c(2, 1e5))$root)
  if (unequal) {
    power_exact <- function(n3, ia = info_a, ib = info_b) {
      counts <- tabulate(rep(seq_along(n2), length.out = n3), length(n2))
      v <- function(info) solve(Reduce(`+`, Map(`*`, counts, info)))[2, 2]
      .noncentral_t_power_two_sided(slope_diff / sqrt(v(ia) + v(ib)), 2 * n3 - 2, alpha)
    }
    # start from the size with the clusters' average information, then step to the smallest whole number that has the power
    solve_exact <- function(cv, ia, ib) {
      n3 <- solve_n3(cv)
      while (power_exact(n3, ia, ib) < power) n3 <- n3 + 1
      while (n3 > 2 && power_exact(n3 - 1, ia, ib) >= power) n3 <- n3 - 1
      n3
    }
    n3 <- solve_exact(cluster_var, info_a, info_b)
  } else {
    n3 <- solve_n3(cluster_var)
  }

  out <- list(
    n_clusters_per_arm = n3,
    n_subjects_per_cluster = n2,
    n_total_clusters = 2 * n3,
    n_total_subjects = if (unequal) 2 * sum(rep(n2, length.out = n3)) else 2 * n3 * n2,
    achieved_power = if (unequal) power_exact(n3) else power_at_n3(n3),
    inputs = list(n1 = n1, n2 = n2, T_end = T_end, var_ratio = var_ratio, icc_slope = icc_slope,
                  delta = delta, sigma_error = sigma_error, alpha = alpha, power = power)
  )
  if (unequal) {
    out$n_clusters_per_arm_equal <- solve_n3(cluster_var_equal)
    out$inputs <- c(out$inputs, list(icc_pre_subject = icc_pre_subject, icc_pre_cluster = icc_pre_cluster,
                                     cor_subject = cor_subject, cor_cluster = cor_cluster))
  }
  if (!is.null(dropout)) {
    out$n_clusters_per_arm_no_dropout <- if (unequal) solve_exact(cluster_var_complete, info_complete, info_complete) else
      solve_n3(cluster_var_complete)
    out$inputs <- utils::modifyList(out$inputs, list(dropout = dropout, dropout_b = dropout_b, icc_pre_subject = icc_pre_subject,
                                                     icc_pre_cluster = icc_pre_cluster, cor_subject = cor_subject))
  }
  new_ss_result(out)
}
