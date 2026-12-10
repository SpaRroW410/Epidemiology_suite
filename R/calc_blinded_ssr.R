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
.bssr_simulate <- function(n1, sigma, delta_plan, delta_true, alpha, beta, r, n_max, iters, seed, margin = 0) {
  if (!is.null(seed)) {
    old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
    set.seed(seed)
  }
  t <- r / (1 + r)^2
  z1 <- stats::rnorm(iters)
  v1 <- stats::rchisq(iters, n1 - 2)
  var_hat <- sigma^2 / (n1 - 1) * (v1 + (z1 + sqrt(n1 * t) * delta_true / sigma)^2)
  n <- .bssr_n_of_var(var_hat, delta_plan + margin, alpha, beta, r, n1, n_max)
  n2 <- n - n1
  z2 <- stats::rnorm(iters)
  w2 <- ifelse(n2 > 1, stats::rchisq(iters, pmax(n2 - 1, 1)), 0)
  # within-arm sum of squares of all n patients: stage 1, stage 2, and the part from the difference between the stage means
  v2 <- ifelse(n2 > 0, w2 + (sqrt(n2 / n) * z1 - sqrt(n1 / n) * z2)^2, 0)
  num <- sqrt(n1 / n) * z1 + sqrt(n2 / n) * z2 + sqrt(n * t) * (delta_true + margin) / sigma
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
#' @param delta Effect assumed in planning and used in the recalculation (difference in means, experimental - control;
#'   positive; with a non-inferiority `margin`, any value above `-margin`, often 0)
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
#' @param margin Non-inferiority margin (>= 0): the final test is of H0: difference <= -margin, and the recalculation uses
#'   (delta + margin)^2 (Friede & Kieser 2003); the type I error rate is simulated at the margin, difference = -margin. 0 for
#'   a superiority trial
#' @return A `ss_result` list: n_planned (with sd_plan), n_fixed_true (what a fixed design would need with the true SD),
#'   n_expected, n_quantiles (5%, 25%, 50%, 75%, 95% of the final total), p_n_max (probability of reaching n_max),
#'   power_recalc (simulated), type1_recalc (simulated, at no effect), power_fixed_planned (a fixed design with n_planned under
#'   the true SD), mc_se (simulation standard error at 50%), inputs.
#' @references Kieser M, Friede T. Simple procedures for blinded sample size adjustment that do not affect the type I error rate.
#'   Stat Med. 2003;22(23):3571-3581. doi:10.1002/sim.1585. Friede T, Kieser M. A comparison of methods for adaptive sample size
#'   adjustment. Stat Med. 2001;20(24):3861-3873. doi:10.1002/sim.972. Friede T, Kieser M. Blinded sample size reassessment in
#'   non-inferiority and equivalence trials. Stat Med. 2003;22(6):995-1007. doi:10.1002/sim.1456
#' @examples
#' calc_blinded_ssr(delta = 5, sd_plan = 10, sigma_true = 12, n1 = 60, iters = 20000)
#' @export
calc_blinded_ssr <- function(delta, sd_plan, sigma_true = sd_plan, n1, alpha = 0.025, power = 0.8, r = 1, n_max = Inf,
                             delta_true = delta, iters = 1e5, seed = 20261211, margin = 0) {
  .validate_number(margin, "margin")
  if (margin < 0) stop("margin must be 0 or more (0 for superiority).", call. = FALSE)
  .validate_number(delta, "delta")
  if (delta + margin <= 0)
    stop(if (margin == 0) "delta must be positive." else "delta must be above -margin (the margin is the difference ruled out).", call. = FALSE)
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
  eff <- delta + margin
  n_fix <- function(s) zz * s^2 / (t * eff^2)
  n_planned <- ceiling(n_fix(sd_plan))
  # exact distribution of the final total: P(N <= m) = P(var_hat <= v(m)), (n1 - 1) var_hat / sigma^2 ~ chi'^2(n1 - 1, c^2)
  ncp <- n1 * t * (delta_true / sigma_true)^2
  cdf_var <- function(v) stats::pchisq((n1 - 1) * v / sigma_true^2, n1 - 1, ncp = ncp)
  n_cdf <- function(m) {   # P(N <= m) for whole numbers m
    out <- numeric(length(m))
    out[m >= n_max] <- 1
    mid <- m >= n1 & m < n_max
    # ceiling(K var) <= m  <=>  var <= m / K
    out[mid] <- cdf_var(m[mid] * t * eff^2 / zz)
    out
  }
  hi <- if (is.finite(n_max)) n_max else {
    v99 <- stats::qchisq(1 - 1e-9, n1 - 1, ncp = ncp) * sigma_true^2 / (n1 - 1)
    max(n1, ceiling(v99 * zz / (t * eff^2)))
  }
  support <- seq(n1, hi)
  cdf <- n_cdf(support)
  pmf <- diff(c(0, cdf))
  quant <- vapply(c(0.05, 0.25, 0.5, 0.75, 0.95), function(q) support[which(cdf >= q - 1e-12)[1]], numeric(1))
  names(quant) <- c("5%", "25%", "50%", "75%", "95%")
  sim_power <- .bssr_simulate(n1, sigma_true, delta, delta_true, alpha, beta, r, n_max, iters, seed, margin)
  sim_null <- .bssr_simulate(n1, sigma_true, delta, -margin, alpha, beta, r, n_max, iters, if (is.null(seed)) NULL else seed + 1,
                             margin)
  # a fixed design with the planned n, under the true SD (one-sided t test)
  df_fixed <- n_planned - 2
  ncp_fixed <- sqrt(n_planned * t) * (delta_true + margin) / sigma_true
  power_fixed <- stats::pt(stats::qt(1 - alpha, df_fixed), df_fixed, ncp = ncp_fixed, lower.tail = FALSE)
  new_ss_result(list(
    n_planned = n_planned, n_fixed_true = ceiling(n_fix(sigma_true)), n_expected = sum(support * pmf),
    n_quantiles = quant, p_n_max = if (is.finite(n_max)) 1 - n_cdf(n_max - 1) else 0,
    power_recalc = sim_power$reject, type1_recalc = sim_null$reject, power_fixed_planned = power_fixed,
    mc_se = 0.5 / sqrt(iters),
    inputs = list(delta = delta, sd_plan = sd_plan, sigma_true = sigma_true, n1 = n1, alpha = alpha, power = power, r = r,
                  n_max = n_max, delta_true = delta_true, iters = iters, seed = seed, margin = margin)
  ))
}

# ---------------------------------------------------------------------------------------------------------------------------------
# Binary outcome (open item of TRIAL-29, built 10 Dec 2026): Friede & Kieser (2004). The trial is planned for a difference
# delta = pE - pC with the sample size of the one-sided chi-square (pooled z) test, n = (1 + r) / r (z_a sqrt((1 + r) p (1 - p)) +
# z_b sqrt(r pC (1 - pC) + pE (1 - pE)))^2 / delta^2 with p the overall rate (1 + r) / (1 + r) weighted, pE = p + delta / (1 + r),
# pC = pE - delta. After the internal pilot the overall rate is estimated blindly, p_hat = (events) / n1, and the size
# recalculated at p_hat with the same delta, between n1 and n_max. Everything is exact: the outcomes of the pilot (i events in
# control, j in the experimental arm) are enumerated, and for each recalculated size the rejection probability of the final
# test is a two-dimensional convolution of binomial probabilities with the rejection region, done as matrix products. This is
# the algorithm of the R package blindrecalc (setupChiSquare(), toer(), pow(), n_dist(), allocation "exact"), which the tests
# reproduce.

.bssr_bin_n <- function(p, delta, alpha, beta, r) {
  pE <- p + delta / (1 + r); pC <- pE - delta
  ok <- pE >= 0 & pE <= 1 & pC >= 0 & pC <= 1
  n <- (1 + r) / r * (stats::qnorm(1 - alpha) * sqrt(pmax(0, (1 + r) * p * (1 - p))) +
                        stats::qnorm(1 - beta) * sqrt(pmax(0, r * pC * (1 - pC) + pE * (1 - pE))))^2 / delta^2
  n[!ok] <- NA
  n
}

# whole-number arm sizes: a multiple of (1 + r) when r is a whole number (blindrecalc's "exact" allocation)
.bssr_bin_round <- function(n, r) {
  n <- ceiling(n - 1e-9)
  if (r == round(r)) n + (-n) %% (1 + r) else n
}
.bssr_bin_arms <- function(n, r) c(ceiling(n / (1 + r) - 1e-9), ceiling(n * r / (1 + r) - 1e-9))

# rejection region of the final one-sided pooled z test, over the events in control (rows, 0..nc) and experimental (cols, 0..ne)
.bssr_bin_region <- function(nc, ne, crit) {
  xc <- 0:nc; xe <- 0:ne
  ph <- outer(xc, xe, "+") / (nc + ne)
  ts <- sqrt(nc * ne / (nc + ne)) * outer(-xc / nc, xe / ne, "+") / sqrt(ph * (1 - ph))
  ts[ph == 0 | ph == 1] <- -Inf
  ts > crit
}

.bssr_bin_engine <- function(pc, pe, delta, n1, alpha, beta, r, n_max) {
  crit <- stats::qnorm(1 - alpha)
  a1 <- .bssr_bin_arms(n1, r); nc1 <- a1[1]; ne1 <- a1[2]
  P1 <- outer(stats::dbinom(0:nc1, nc1, pc), stats::dbinom(0:ne1, ne1, pe))
  ev <- outer(0:nc1, 0:ne1, "+")
  n_new <- .bssr_bin_round(.bssr_bin_n(ev / (nc1 + ne1), delta, alpha, beta, r), r)
  n_new[is.na(n_new)] <- n1
  n_new <- pmin(n_max, pmax(n_new, n1))
  reject <- 0
  for (m in sort(unique(c(n_new)))) {
    cells <- n_new == m
    if (m == n1) {
      reject <- reject + sum(P1[cells & .bssr_bin_region(nc1, ne1, crit)])
      next
    }
    a2 <- .bssr_bin_arms(m - n1, r); nc2 <- a2[1]; ne2 <- a2[2]
    A <- .bssr_bin_region(nc1 + nc2, ne1 + ne2, crit) * 1
    # Mc[i, x] = P(stage-2 control events = x - i)
    Mc <- outer(0:nc1, 0:(nc1 + nc2), function(i, x) stats::dbinom(x - i, nc2, pc))
    Me <- outer(0:ne1, 0:(ne1 + ne2), function(j, x) stats::dbinom(x - j, ne2, pe))
    inner <- Mc %*% A %*% t(Me)
    reject <- reject + sum((P1 * inner)[cells])
  }
  dist <- tapply(c(P1), c(n_new), sum)
  list(reject = reject, n = as.numeric(names(dist)), prob = as.numeric(dist))
}

#' Blinded sample-size re-estimation with an internal pilot study (two arms, binary outcome)
#'
#' The trial is planned for a difference in proportions `pE - pC`; after `n1` patients the overall event rate is estimated
#' without unblinding and the total sample size recalculated for that rate and the same difference, between `n1` and `n_max`
#' (Friede & Kieser 2004). For a scenario with a true overall rate `p_true`, gives the exact distribution of the final sample
#' size and the exact power and type I error rate of the final one-sided chi-square (pooled z) test.
#'
#' @param pC,pE Planned proportions in the control and experimental arms (the difference `pE - pC` is kept at the recalculation)
#' @param n1 Patients in the internal pilot study (total, both arms; a multiple of 1 + r when r is a whole number)
#' @param p_true True overall event rate in the scenario; defaults to the planned one, (pC + r pE) / (1 + r)
#' @param alpha One-sided significance level (0, 0.5)
#' @param power Desired power (0, 1)
#' @param r Allocation ratio, experimental : control (> 0)
#' @param n_max Largest total sample size allowed (>= n1); `Inf` for none
#' @return A `ss_result` list: n_planned, n_fixed_true (fixed design at the true overall rate), n_expected, n_quantiles,
#'   p_n_max, power_recalc and type1_recalc (exact), power_fixed_planned (exact, the planned n at the true rate), inputs.
#' @references Friede T, Kieser M. Sample size recalculation for binary data in internal pilot study designs. Pharm Stat.
#'   2004;3(4):269-279. doi:10.1002/pst.140
#' @examples
#' calc_blinded_ssr_binary(pC = 0.3, pE = 0.5, n1 = 40, p_true = 0.5)
#' @export
calc_blinded_ssr_binary <- function(pC, pE, n1, p_true = NULL, alpha = 0.025, power = 0.8, r = 1, n_max = Inf) {
  .validate_unit_interval(pC, "pC"); .validate_unit_interval(pE, "pE")
  if (pE <= pC) stop("pE must be above pC (the test is one-sided, for a higher rate in the experimental arm).", call. = FALSE)
  .validate_positive(r, "r")
  .validate_number(n1, "n1")
  if (n1 != round(n1) || n1 < 4) stop("n1 must be a whole number, 4 or more (patients in the internal pilot).", call. = FALSE)
  if (r == round(r) && n1 %% (1 + r) != 0) stop(sprintf("n1 must be a multiple of %d so that the arms are %d : 1.", 1 + r, r), call. = FALSE)
  .validate_unit_interval(alpha, "alpha")
  if (alpha >= 0.5) stop("alpha is one-sided and must be below 0.5.", call. = FALSE)
  .validate_unit_interval(power, "power")
  .validate_number(n_max, "n_max")
  if (n_max < n1) stop("n_max must be at least n1.", call. = FALSE)
  delta <- pE - pC
  p_plan <- (pC + r * pE) / (1 + r)
  if (is.null(p_true)) p_true <- p_plan
  .validate_unit_interval(p_true, "p_true")
  beta <- 1 - power
  # true arm rates in the scenario: blindrecalc uses the actual allocation of the pilot, n_e1 / n_c1
  a1 <- .bssr_bin_arms(n1, r); r_act <- a1[2] / a1[1]
  pe_t <- p_true + delta / (1 + r_act); pc_t <- pe_t - delta
  if (pc_t <= 0 || pe_t >= 1) stop("With this overall rate and difference, a proportion would fall outside (0, 1).", call. = FALSE)
  n_planned <- .bssr_bin_round(.bssr_bin_n(p_plan, delta, alpha, beta, r), r)
  if (is.finite(n_max) && r == round(r) && n_max %% (1 + r) != 0) stop(sprintf("n_max must be a multiple of %d.", 1 + r), call. = FALSE)
  alt <- .bssr_bin_engine(pc_t, pe_t, delta, n1, alpha, beta, r, n_max)
  nul <- .bssr_bin_engine(p_true, p_true, delta, n1, alpha, beta, r, n_max)
  cdf <- cumsum(alt$prob)
  quant <- vapply(c(0.05, 0.25, 0.5, 0.75, 0.95), function(q) alt$n[which(cdf >= q - 1e-12)[1]], numeric(1))
  names(quant) <- c("5%", "25%", "50%", "75%", "95%")
  # fixed design at the planned n, under the true rates (exact)
  af <- .bssr_bin_arms(n_planned, r)
  Pf <- outer(stats::dbinom(0:af[1], af[1], pc_t), stats::dbinom(0:af[2], af[2], pe_t))
  power_fixed <- sum(Pf[.bssr_bin_region(af[1], af[2], stats::qnorm(1 - alpha))])
  new_ss_result(list(
    n_planned = n_planned, n_fixed_true = .bssr_bin_round(.bssr_bin_n(p_true, delta, alpha, beta, r), r),
    n_expected = sum(alt$n * alt$prob), n_quantiles = quant,
    p_n_max = if (is.finite(n_max)) sum(alt$prob[alt$n >= n_max]) else 0,
    power_recalc = alt$reject, type1_recalc = nul$reject, power_fixed_planned = power_fixed,
    inputs = list(pC = pC, pE = pE, n1 = n1, p_true = p_true, alpha = alpha, power = power, r = r, n_max = n_max)
  ))
}
