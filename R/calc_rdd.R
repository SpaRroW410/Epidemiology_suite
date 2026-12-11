# Regression discontinuity: sample size and power (OBS-14).
#
# Source, read in full through the PubMed connector: Pennell ML, Hade EM, Murray DM, Rhoda DA. Cutoff designs for community-based
# intervention studies. Stat Med. 2011;30(15):1865-1882. doi:10.1002/sim.4237 (PMC3127461).
#
# * People assigned by a score (section 3, equation 16): the ANCOVA of the outcome on the treatment indicator z and the score X.
#   The variance of the effect is that of a randomized ANCOVA divided by 1 - r_xz^2, the squared correlation between the score and
#   the treatment indicator (the design effect of the cut-off): 2 / pi for a normal score cut at its median (2.75 times the
#   participants), 3 / 4 for a uniform score (4 times). With a randomization band (the cut-off based randomized design of
#   Cappelleri et al.), the middle proportion q is randomized and r_xz shrinks.
# * Groups assigned by their pretest mean (section 4, equations 17-22): the two-stage ANCOVA of the group means, nested
#   cross-sectional or nested cohort, with the same 1 - r_z,pre^2 factor; the pretest means are taken to be normal.
#
# Power follows the noncentral t distribution on N - 3 (people) or 2g - 3 (groups) degrees of freedom. Equation 4 of the paper
# uses a shifted central t instead; both give the group counts of its section 5, which the tests reproduce.

# Squared correlation between the score and the treatment indicator. `treated` is the share assigned to treatment by the score (the
# cut-off at that quantile); `band` the share in the middle that is randomized 1:1 (only with treated = 0.5).
.rdd_r2 <- function(score = c("normal", "uniform"), treated = 0.5, band = 0) {
  score <- match.arg(score)
  if (band > 0) {
    a <- (1 - band) / 2   # share assigned by the score on each side
    return(if (score == "normal") 4 * stats::dnorm(stats::qnorm(a))^2 else 12 * a^2 * (1 - a)^2)
  }
  p <- treated
  if (score == "normal") stats::dnorm(stats::qnorm(p))^2 / (p * (1 - p)) else 3 * p * (1 - p)
}

.rdd_power <- function(ncp, df, alpha) {
  tc <- stats::qt(1 - alpha / 2, df)
  stats::pt(tc, df, ncp = ncp, lower.tail = FALSE) + stats::pt(-tc, df, ncp = ncp)
}

.rdd_check_band <- function(treated, random_band) {
  .validate_number(random_band, "random_band")
  if (random_band < 0 || random_band >= 1) stop("random_band must be at least 0 and below 1 (1 would be a randomized trial).", call. = FALSE)
  if (random_band > 0 && abs(treated - 0.5) > 1e-9) {
    stop("With a randomization band the cut-offs are placed symmetrically: treated must be 0.5.", call. = FALSE)
  }
}

#' Participants for a regression discontinuity design
#'
#' People are assigned to treatment by a cut-off on a score measured beforehand (all below it treated, say), and the effect is
#' the jump in the outcome at the cut-off, estimated by regressing the outcome on the treatment indicator and the score. Because
#' treatment is a function of the score, the two are correlated and the effect is estimated less precisely than in a randomized
#' trial: the variance is multiplied by 1 / (1 - r^2), r being the correlation between the score and the treatment indicator
#' (Pennell et al. 2011, equation 16). For a normally distributed score cut at its median r^2 = 2 / pi, about 2.75 times the
#' participants of a randomized trial; for a uniform score 3 / 4, 4 times. Randomizing a middle band of the score (the
#' cut-off based randomized design) recovers much of the loss.
#'
#' The model assumes a straight-line relation between score and outcome, the same on both sides of the cut-off, and that the
#' cut-off is followed exactly (a sharp design).
#'
#' @param delta Effect to detect: the jump in the mean outcome at the cut-off (!= 0)
#' @param sd SD of the outcome (> 0)
#' @param r2_score Squared correlation between the score and the outcome within a group, from 0 to below 1: the precision the score adds,
#'   as in an ANCOVA (0 for none)
#' @param treated Share of participants on the treated side of the cut-off (0, 1)
#' @param score Distribution of the score: `"normal"` or `"uniform"`
#' @param random_band Share of participants in a middle band of the score who are randomized 1:1, from 0 to below 1; needs treated = 0.5
#' @param alpha Two-sided significance level (0, 1)
#' @param power Desired power (0, 1); ignored when `n_total` is given
#' @param n_total Participants available: give it to compute power instead
#' @return A `ss_result` list: n_total, n_treated, n_control, achieved_power, r2_assignment (r^2), design_effect
#'   (1 / (1 - r^2)), n_rct (a randomized trial analyzed the same way), inputs.
#' @references Pennell ML, Hade EM, Murray DM, Rhoda DA. Cutoff designs for community-based intervention studies. Stat Med.
#'   2011;30(15):1865-1882. doi:10.1002/sim.4237
#' @examples
#' calc_rdd(delta = 0.3, sd = 1, r2_score = 0.25)
#' calc_rdd(delta = 0.3, sd = 1, r2_score = 0.25, random_band = 0.5)
#' @export
calc_rdd <- function(delta, sd = 1, r2_score = 0, treated = 0.5, score = c("normal", "uniform"), random_band = 0,
                     alpha = 0.05, power = 0.8, n_total = NULL) {
  score <- match.arg(score)
  .validate_number(delta, "delta")
  if (delta == 0) stop("delta must differ from 0 (no effect to detect).", call. = FALSE)
  .validate_positive(sd, "sd")
  .validate_number(r2_score, "r2_score")
  if (r2_score < 0 || r2_score >= 1) stop("r2_score must be at least 0 and below 1.", call. = FALSE)
  .validate_unit_interval(treated, "treated")
  .rdd_check_band(treated, random_band)
  .validate_unit_interval(alpha, "alpha")
  r2 <- .rdd_r2(score, treated, random_band)
  # noncentrality for n1 treated and n0 controls: delta^2 (1 - r^2) / (sigma^2 (1 - R^2) (1/n1 + 1/n0))
  ncp_of <- function(n1, n0, rz2) abs(delta) * sqrt((1 - rz2) / (sd^2 * (1 - r2_score) * (1 / n1 + 1 / n0)))
  split <- function(n) { n1 <- max(2, round(n * treated)); c(n1, max(2, n - n1)) }
  pw_n <- function(n, rz2) { s <- split(n); .rdd_power(ncp_of(s[1], s[2], rz2), n - 3, alpha) }
  solve_n <- function(rz2) {
    hi <- 8
    while (pw_n(hi, rz2) < power) { hi <- hi * 2; if (hi > 1e8) stop("More than 100 million participants would be needed.", call. = FALSE) }
    lo <- 4
    while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (pw_n(mid, rz2) >= power) hi <- mid else lo <- mid }
    hi
  }
  if (is.null(n_total)) {
    .validate_unit_interval(power, "power")
    n <- solve_n(r2)
    n_rct <- solve_n(0)
  } else {
    .validate_number(n_total, "n_total")
    if (n_total != round(n_total) || n_total < 5) stop("n_total must be a whole number, 5 or more.", call. = FALSE)
    n <- n_total
    n_rct <- NA_real_
  }
  s <- split(n)
  new_ss_result(list(
    n_total = n, n_treated = s[1], n_control = s[2], achieved_power = pw_n(n, r2),
    r2_assignment = r2, design_effect = 1 / (1 - r2), n_rct = n_rct,
    inputs = list(delta = delta, sd = sd, r2_score = r2_score, treated = treated, score = score, random_band = random_band,
                  alpha = alpha, power = power, n_total = n_total)
  ))
}

#' Groups for a regression discontinuity design with groups assigned by their pretest mean
#'
#' Communities, schools or clinics are measured before the intervention, and those whose pretest mean falls below the median
#' receive it (or a middle band of them is randomized). The analysis is the two-stage ANCOVA of the group posttest means on the
#' pretest means and the condition (Pennell et al. 2011, section 4), in a nested cross-sectional design (new people sampled at
#' follow-up) or a nested cohort (the same people). Equal numbers of groups per arm and normally distributed pretest means are
#' assumed; the cut-off multiplies the variance by 1 / (1 - r^2), r^2 = 2 / pi without a randomization band (2.75 times the
#' groups of a group-randomized trial with the same analysis).
#'
#' @param delta Effect to detect, the difference in mean outcome (!= 0)
#' @param sd SD of the outcome between people (> 0)
#' @param m People measured per group at each time (whole number >= 1)
#' @param icc Intraclass correlation of the outcome [0, 1)
#' @param group_stability Share of the group-level variance that persists from pretest to posttest, r_yy(g), from 0 to 1: sigma^2_g:c
#'   = r_yy(g) x icc x sd^2
#' @param member_stability For a nested cohort, the share of the member-level variance that persists, r_yy(m), from 0 to below 1; `NULL` (the
#'   default) for a nested cross-sectional design
#' @param random_band Share of the groups in the middle of the pretest distribution that are randomized 1:1, from 0 to below 1
#' @param alpha Two-sided significance level (0, 1)
#' @param power Desired power (0, 1); ignored when `groups` is given
#' @param groups Groups per arm available: give it to compute power instead
#' @return A `ss_result` list: groups_per_arm, groups_total, n_total (people at each time), achieved_power, r2_assignment,
#'   design_effect, groups_grt (a group-randomized trial analyzed the same way), inputs.
#' @references Pennell ML, Hade EM, Murray DM, Rhoda DA. Cutoff designs for community-based intervention studies. Stat Med.
#'   2011;30(15):1865-1882. doi:10.1002/sim.4237
#' @examples
#' calc_rdd_cluster(delta = 0.25, m = 200, icc = 0.05, group_stability = 0.76)
#' @export
calc_rdd_cluster <- function(delta, sd = 1, m, icc, group_stability, member_stability = NULL, random_band = 0,
                             alpha = 0.05, power = 0.8, groups = NULL) {
  .validate_number(delta, "delta")
  if (delta == 0) stop("delta must differ from 0 (no effect to detect).", call. = FALSE)
  .validate_positive(sd, "sd")
  .validate_number(m, "m")
  if (m != round(m) || m < 1) stop("m must be a whole number, 1 or more (people per group).", call. = FALSE)
  .validate_number(icc, "icc")
  if (icc < 0 || icc >= 1) stop("icc must be at least 0 and below 1.", call. = FALSE)
  .validate_number(group_stability, "group_stability")
  if (group_stability < 0 || group_stability > 1) stop("group_stability must be between 0 and 1.", call. = FALSE)
  if (!is.null(member_stability)) {
    .validate_number(member_stability, "member_stability")
    if (member_stability < 0 || member_stability >= 1) stop("member_stability must be at least 0 and below 1.", call. = FALSE)
  }
  .rdd_check_band(0.5, random_band)
  .validate_unit_interval(alpha, "alpha")
  s2 <- sd^2
  a <- s2 * (1 + (m - 1) * icc)                  # m x Var(group mean)
  b <- m * group_stability * icc * s2            # m x Cov(pre mean, post mean), equation 7 or 12
  if (!is.null(member_stability)) b <- b + member_stability * (1 - icc) * s2
  if (b >= a) stop("The pretest and posttest group means would be perfectly correlated: lower the stability values.", call. = FALSE)
  r2 <- .rdd_r2("normal", 0.5, random_band)
  ncp_of <- function(g, rz2) sqrt(g * m * delta^2 * (1 - rz2) * a / (2 * (a^2 - b^2)))   # equations 17-22
  pw_g <- function(g, rz2) .rdd_power(ncp_of(g, rz2), 2 * g - 3, alpha)
  solve_g <- function(rz2) {
    g <- 2
    while (pw_g(g, rz2) < power) { g <- g + 1; if (g > 1e6) stop("More than a million groups per arm would be needed.", call. = FALSE) }
    g
  }
  if (is.null(groups)) {
    .validate_unit_interval(power, "power")
    g <- solve_g(r2)
    g_grt <- solve_g(0)
  } else {
    .validate_number(groups, "groups")
    if (groups != round(groups) || groups < 2) stop("groups must be a whole number, 2 or more (groups per arm).", call. = FALSE)
    g <- groups
    g_grt <- NA_real_
  }
  new_ss_result(list(
    groups_per_arm = g, groups_total = 2 * g, n_total = 2 * g * m, achieved_power = pw_g(g, r2),
    r2_assignment = r2, design_effect = 1 / (1 - r2), groups_grt = g_grt,
    inputs = list(delta = delta, sd = sd, m = m, icc = icc, group_stability = group_stability, member_stability = member_stability,
                  random_band = random_band, alpha = alpha, power = power, groups = groups)
  ))
}
