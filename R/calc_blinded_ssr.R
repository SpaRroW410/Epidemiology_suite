# Blinded sample-size re-estimation in an internal pilot study (TRIAL-29, open half of the group sequential item).
#
# The procedure of Kieser & Friede (2003): a two-arm trial with a continuous outcome is planned with an assumed SD; after n1
# patients the SD is re-estimated WITHOUT unblinding, by the ordinary one-sample variance of all n1 outcomes pooled over the two
# arms, and the total sample size is recalculated with the same formula, n = (1 + r)^2 / r x (z_{1-alpha} + z_{1-beta})^2 x
# s^2 / delta^2 (never below n1, never above n_max). The final analysis is the usual t test on all patients.
#
# Distribution of the re-estimated variance: with t = r / (1 + r)^2 and c = sqrt(n1 t) delta_true / sigma, (n1 - 1) s^2 / sigma^2 =
# chi^2_{n1-2} + (Z + c)^2, a noncentral chi-square with n1 - 1 degrees of freedom and noncentrality c^2 (the between-arm part
# of the pooled sum of squares). The distribution of the final sample size follows exactly from it. Power and the type I error
# rate of the final t test are simulated from the same sufficient statistics (stage-1 and stage-2 mean differences and
# within-arm sums of squares), the representation used by the R package blindrecalc, whose results the tests reproduce.

.bssr_n_of_var <- function(var_hat, delta, alpha, beta, r, n1, n_max) {
  t <- r / (1 + r)^2
  n <- ceiling((stats::qnorm(1 - alpha) + stats::qnorm(1 - beta))^2 * var_hat / (t * delta^2))
  pmin(n_max, pmax(n, n1))
}

# Rejection rate of the final one-sided t test after recalculation, simulated (vectorized) from the sufficient statistics.
.bssr_simulate <- function(n1, sigma, delta_plan, delta_true, alpha, beta, r, n_max, iters, seed) {
  if (!is.null(seed)) {
    old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
    set.seed(seed)
  }
  t <- r / (1 + r)^2
  z1 <- stats::rnorm(iters)
  v1 <- stats::rchisq(iters, n1 - 2)
  var_hat <- sigma^2 / (n1 - 1) * (v1 + (z1 + sqrt(n1 * t) * delta_true / sigma)^2)
  n <- .bssr_n_of_var(var_hat, delta_plan, alpha, beta, r, n1, n_max)
  n2 <- n - n1
  z2 <- stats::rnorm(iters)
  w2 <- ifelse(n2 > 1, stats::rchisq(iters, pmax(n2 - 1, 1)), 0)
  # within-arm sum of squares of all n patients: stage 1, stage 2, and the part from the difference between the stage means
  v2 <- ifelse(n2 > 0, w2 + (sqrt(n2 / n) * z1 - sqrt(n1 / n) * z2)^2, 0)
  num <- sqrt(n1 / n) * z1 + sqrt(n2 / n) * z2 + sqrt(n * t) * delta_true / sigma
  stat <- num / sqrt((v1 + v2) / (n - 2))
  list(reject = mean(stat >= stats::qt(1 - alpha, n - 2)), n = n)
}

#' Blinded sample-size re-estimation with an internal pilot study (two arms, continuous outcome)
#'
#' A trial planned with an assumed SD re-estimates the SD after `n1` patients without unblinding (the one-sample variance of
#' the pooled outcomes, Kieser & Friede 2003) and recalculates the total sample size with the planning formula, between `n1` and
#' `n_max`. For a scenario with true SD `sigma_true` and true effect `delta_true`, the function gives the exact distribution of
#' the final sample size and the simulated power (at the planning effect) and type I error rate (at no effect) of the final t
#' test. The pooled variance includes the between-arm difference, so it overestimates the SD slightly when there is an effect;
#' this is what keeps the type I error rate essentially at its nominal level.
#'
#' @param delta Effect assumed in planning and used in the recalculation (difference in means, != 0; positive)
#' @param sd_plan SD assumed in planning (> 0): gives the initially planned sample size
#' @param sigma_true True SD in the scenario to evaluate (> 0); defaults to `sd_plan`
#' @param n1 Patients in the internal pilot study (total, both arms; >= 4)
#' @param alpha One-sided significance level (0, 0.5)
#' @param power Desired power (0, 1)
#' @param r Allocation ratio, experimental : control (> 0)
#' @param n_max Largest total sample size allowed (>= n1); `Inf` for none
#' @param delta_true True effect in the power scenario; defaults to `delta`
#' @param iters Simulated trials for power and type I error (>= 1000)
#' @param seed Random seed for the simulation (`NULL` for none)
#' @return A `ss_result` list: n_planned (with sd_plan), n_fixed_true (what a fixed design would need with the true SD),
#'   n_expected, n_quantiles (5%, 25%, 50%, 75%, 95% of the final total), p_n_max (probability of reaching n_max),
#'   power_recalc (simulated), type1_recalc (simulated, at no effect), power_fixed_planned (a fixed design with n_planned under
#'   the true SD), mc_se (simulation standard error at 50%), inputs.
#' @references Kieser M, Friede T. Simple procedures for blinded sample size adjustment that do not affect the type I error rate.
#'   Stat Med. 2003;22(23):3571-3581. doi:10.1002/sim.1585. Friede T, Kieser M. A comparison of methods for adaptive sample size
#'   adjustment. Stat Med. 2001;20(24):3861-3873. doi:10.1002/sim.972
#' @examples
#' calc_blinded_ssr(delta = 5, sd_plan = 10, sigma_true = 12, n1 = 60, iters = 20000)
#' @export
calc_blinded_ssr <- function(delta, sd_plan, sigma_true = sd_plan, n1, alpha = 0.025, power = 0.8, r = 1, n_max = Inf,
                             delta_true = delta, iters = 1e5, seed = 20261211) {
  .validate_positive(delta, "delta")
  .validate_positive(sd_plan, "sd_plan")
  .validate_positive(sigma_true, "sigma_true")
  .validate_number(n1, "n1")
  if (n1 != round(n1) || n1 < 4) stop("n1 must be a whole number, 4 or more (patients in the internal pilot).", call. = FALSE)
  .validate_unit_interval(alpha, "alpha")
  if (alpha >= 0.5) stop("alpha is one-sided and must be below 0.5.", call. = FALSE)
  .validate_unit_interval(power, "power")
  .validate_positive(r, "r")
  .validate_number(n_max, "n_max")
  if (n_max < n1) stop("n_max must be at least n1.", call. = FALSE)
  .validate_number(delta_true, "delta_true")
  .validate_number(iters, "iters")
  if (iters < 1000) stop("iters must be at least 1000.", call. = FALSE)
  beta <- 1 - power
  t <- r / (1 + r)^2
  zz <- (stats::qnorm(1 - alpha) + stats::qnorm(power))^2
  n_fix <- function(s) zz * s^2 / (t * delta^2)
  n_planned <- ceiling(n_fix(sd_plan))
  # exact distribution of the final total: P(N <= m) = P(var_hat <= v(m)), (n1 - 1) var_hat / sigma^2 ~ chi'^2(n1 - 1, c^2)
  ncp <- n1 * t * (delta_true / sigma_true)^2
  cdf_var <- function(v) stats::pchisq((n1 - 1) * v / sigma_true^2, n1 - 1, ncp = ncp)
  n_cdf <- function(m) {   # P(N <= m) for whole numbers m
    out <- numeric(length(m))
    out[m >= n_max] <- 1
    mid <- m >= n1 & m < n_max
    # ceiling(K var) <= m  <=>  var <= m / K
    out[mid] <- cdf_var(m[mid] * t * delta^2 / zz)
    out
  }
  hi <- if (is.finite(n_max)) n_max else {
    v99 <- stats::qchisq(1 - 1e-9, n1 - 1, ncp = ncp) * sigma_true^2 / (n1 - 1)
    max(n1, ceiling(v99 * zz / (t * delta^2)))
  }
  support <- seq(n1, hi)
  cdf <- n_cdf(support)
  pmf <- diff(c(0, cdf))
  quant <- vapply(c(0.05, 0.25, 0.5, 0.75, 0.95), function(q) support[which(cdf >= q - 1e-12)[1]], numeric(1))
  names(quant) <- c("5%", "25%", "50%", "75%", "95%")
  sim_power <- .bssr_simulate(n1, sigma_true, delta, delta_true, alpha, beta, r, n_max, iters, seed)
  sim_null <- .bssr_simulate(n1, sigma_true, delta, 0, alpha, beta, r, n_max, iters, if (is.null(seed)) NULL else seed + 1)
  # a fixed design with the planned n, under the true SD (one-sided t test)
  df_fixed <- n_planned - 2
  ncp_fixed <- sqrt(n_planned * t) * delta_true / sigma_true
  power_fixed <- stats::pt(stats::qt(1 - alpha, df_fixed), df_fixed, ncp = ncp_fixed, lower.tail = FALSE)
  new_ss_result(list(
    n_planned = n_planned, n_fixed_true = ceiling(n_fix(sigma_true)), n_expected = sum(support * pmf),
    n_quantiles = quant, p_n_max = if (is.finite(n_max)) 1 - n_cdf(n_max - 1) else 0,
    power_recalc = sim_power$reject, type1_recalc = sim_null$reject, power_fixed_planned = power_fixed,
    mc_se = 0.5 / sqrt(iters),
    inputs = list(delta = delta, sd_plan = sd_plan, sigma_true = sigma_true, n1 = n1, alpha = alpha, power = power, r = r,
                  n_max = n_max, delta_true = delta_true, iters = iters, seed = seed)
  ))
}
