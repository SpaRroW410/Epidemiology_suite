# Analyze from counts: aberration detection in a series of counts (ROADMAP Track B4, item 20).
# The input is a plain series of counts (daily or weekly cases) pasted in; nothing is estimated from line lists.
#
# EARS (CDC Early Aberration Reporting System; Hutwagner L, Thompson W, Seeman GM, Treadwell T. The bioterrorism
# preparedness and response Early Aberration Reporting System (EARS). J Urban Health 2003;80(Suppl 1):i89-i96; the
# formulas as laid out by Fricker RD, Hegler BL, Dunfee DA. Comparing syndromic surveillance detection methods: EARS'
# versus a CUSUM-based methodology. Stat Med 2008;27:3407-3429):
#   C1  S_t = (x_t - mean) / sd of the `baseline` observations just before t (default 7); signal if S_t > 3.
#   C2  the same with a guard band of 2 observations between the baseline and t (baseline t-9 ... t-3), so a rising
#       outbreak does not contaminate its own baseline; signal if S_t > 3.
#   C3  sum over t, t-1, t-2 of max(0, C2 statistic - 1); signal if the sum exceeds 2.
#   The baseline sd is the sample sd (n - 1). If it is zero the statistic is undefined (reported as missing, no
#   signal) unless a minimum sd is given.
# CUSUM (Page ES. Continuous inspection schemes. Biometrika 1954;41:100-115):
#   normal  z_t = (x_t - mu0) / sigma0, C_t = max(0, C_{t-1} + z_t - k); signal if C_t > h. mu0 and sigma0 are the
#           mean and sd of a baseline period (the first observations) or given. k = 0.5 detects a shift of one sd
#           quickly. This is the one-sided (upward) scheme: with k = 0.5, h = 4 the average run length to a false signal is
#           about 336 observations and with h = 5 about 931 (the familiar 168 and 465 are the two-sided values, half of
#           these). These are computed by spc::xcusum.arl() and checked by simulation in the tests
#           (Hawkins & Olwell, Cumulative Sum Charts and Charting for Quality Improvement, Springer 1998).
#   Poisson C_t = max(0, C_{t-1} + x_t - k_p) with k_p = (lambda1 - lambda0) / ln(lambda1 / lambda0), lambda0 the
#           baseline mean and lambda1 = shift_ratio * lambda0 (Lucas JM. Counted data CUSUMs. Technometrics
#           1985;27:129-144); signal if C_t > h (in counts).
#   After a signal the statistic is restarted at 0 when `reset` is TRUE (the usual practice in surveillance).
# Verification: C1 and C2 statistics and thresholds equal surveillance::earsC() (same baseline windows; earsC thresholds at
# qnorm(1 - alpha), so alpha = 1 - pnorm(3) reproduces the EARS value 3); C3 is checked by direct recomputation because
# earsC's C3 alarm rule leaves out the current-day term of the three-day sum, so it is not the same rule (noted, not
# copied). CUSUM run lengths in control and after 0.5 and 1 sd shifts agree with spc::xcusum.arl() by simulation (slow
# lane), and the recursions equal a by-hand computation. Both packages are used as oracles only (not runtime dependencies).

.sv_check_counts <- function(counts, min_n) {
  if (!is.numeric(counts) || anyNA(counts) || any(!is.finite(counts)) || any(counts < 0)) stop("Counts must be numbers, 0 or more.")
  if (length(counts) < min_n) stop(sprintf("Give at least %d observations for this method.", min_n))
  if (length(counts) > 5000) stop("At most 5000 observations are supported.")
}
.sv_check_pos <- function(x, label) if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0) stop(sprintf("%s must be a single positive number.", label))

.sv_result <- function(fields, series, inputs) {
  fields$inputs <- inputs
  res <- new_ss_result(fields)
  attr(res, "series") <- series
  res
}

#' EARS C1, C2 and C3 aberration detection
#' @param counts Counts in time order.
#' @param method "C1", "C2" or "C3".
#' @param baseline Length of the baseline (default 7).
#' @param threshold Signal threshold (default 3; 2 for C3).
#' @param min_sd Smallest baseline sd allowed (default 0: undefined when the baseline has no variation).
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `n_obs`, `n_monitored`, `n_alarms`, `first_alarm`, `threshold`, `baseline`, `n_undefined` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_surveillance_ears(rep(5, 30), "C3")
#' @export
calc_surveillance_ears <- function(counts, method = c("C1", "C2", "C3"), baseline = 7, threshold = NULL, min_sd = 0) {
  method <- match.arg(method)
  if (!is.numeric(baseline) || length(baseline) != 1 || is.na(baseline) || baseline < 3 || baseline != round(baseline)) stop("The baseline must be a whole number of at least 3 observations.")
  if (is.null(threshold)) threshold <- if (method == "C3") 2 else 3
  .sv_check_pos(threshold, "The threshold")
  if (!is.numeric(min_sd) || length(min_sd) != 1 || is.na(min_sd) || min_sd < 0) stop("The minimum sd must be a single number, 0 or more.")
  guard <- if (method == "C1") 0 else 2
  first_c <- baseline + guard + 1
  first <- first_c + if (method == "C3") 2 else 0
  .sv_check_counts(counts, first)
  n <- length(counts)
  stat_c <- rep(NA_real_, n)
  for (t in first_c:n) {
    base <- counts[(t - guard - baseline):(t - guard - 1)]
    s <- stats::sd(base)
    if (s < min_sd) s <- min_sd
    stat_c[t] <- if (s > 0) (counts[t] - mean(base)) / s else NA_real_
  }
  if (method == "C3") {
    stat <- rep(NA_real_, n)
    for (t in first:n) stat[t] <- sum(pmax(0, stat_c[t - 0:2] - 1))
  } else stat <- stat_c
  alarm <- !is.na(stat) & stat > threshold
  series <- data.frame(t = seq_len(n), count = counts, statistic = stat, threshold = threshold, alarm = alarm)
  .sv_result(list(method = method, n_obs = n, n_monitored = sum(!is.na(stat)), n_alarms = sum(alarm),
                  first_alarm = if (any(alarm)) which(alarm)[1] else NA_integer_, threshold = threshold, baseline = baseline,
                  n_undefined = sum(seq_len(n) >= first & is.na(stat))),
             series, list(method = method, baseline = baseline, threshold = threshold, min_sd = min_sd))
}

#' One-sided upward CUSUM for counts (normal or Poisson form)
#' @param counts Counts in time order.
#' @param type "normal" (standardized, reference value k, threshold h in sd units) or "poisson".
#' @param baseline Number of leading observations used to estimate the in-control mean (and sd); they are not monitored.
#' @param k,h Reference value and decision threshold (normal: sd units; Poisson: k is derived from `shift_ratio`).
#' @param shift_ratio Poisson: the out-of-control mean as a multiple of the in-control mean (> 1).
#' @param reset Restart the statistic at 0 after a signal.
#' @param min_sd Smallest baseline standard deviation allowed (default 0.5), so that a flat baseline does not inflate the statistic.
#' @param sided "upper" (rises only, the default) or "two" (also a lower CUSUM for falls: normal L_t = max(0, L_{t-1} - z_t - k);
#'   Poisson L_t = max(0, L_{t-1} + k_low - x_t) with k_low = lambda0 (1 - 1/r) / ln r for a fall to lambda0 / r). Each signals
#'   above h and restarts on its own.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `n_obs`, `n_monitored`, `n_alarms`, `n_alarms_lower` (two-sided: signals of a fall, included in `n_alarms`), `first_alarm`, `threshold`, `baseline`, `baseline_mean`, `baseline_sd`, `reference_value`, `reference_value_lower` and `inputs`, the arguments the result was calculated from. The series (attribute `series`) has the lower statistic and its signals as `statistic_lower` and `alarm_lower`.
#' @examples
#' calc_surveillance_cusum(rep(5, 40), "poisson")
#' @export
calc_surveillance_cusum <- function(counts, type = c("normal", "poisson"), baseline = 14, k = 0.5, h = 4,
                                    shift_ratio = 2, reset = TRUE, min_sd = 0.5, sided = c("upper", "two")) {
  type <- match.arg(type)
  sided <- match.arg(sided)
  if (!is.numeric(baseline) || length(baseline) != 1 || is.na(baseline) || baseline < 3 || baseline != round(baseline)) stop("The baseline must be a whole number of at least 3 observations.")
  .sv_check_counts(counts, baseline + 1)
  .sv_check_pos(h, "The decision threshold h")
  if (type == "normal") {
    if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 0) stop("The reference value k must be a single number, 0 or more.")
  } else {
    .sv_check_pos(shift_ratio - 1, "The shift ratio minus 1 (the shift ratio must exceed 1)")
  }
  n <- length(counts)
  base <- counts[seq_len(baseline)]
  mu0 <- mean(base)
  if (type == "poisson" && mu0 <= 0) stop("The baseline has no cases, so a Poisson reference mean cannot be set.")
  sigma0 <- max(stats::sd(base), min_sd)
  kp <- if (type == "poisson") mu0 * (shift_ratio - 1) / log(shift_ratio) else NA_real_
  kp_low <- if (type == "poisson") mu0 * (1 - 1 / shift_ratio) / log(shift_ratio) else NA_real_
  cs <- cl <- rep(NA_real_, n); alarm <- alarm_low <- rep(FALSE, n)
  prev <- prev_low <- 0
  for (t in (baseline + 1):n) {
    inc <- if (type == "normal") (counts[t] - mu0) / sigma0 - k else counts[t] - kp
    cs[t] <- max(0, prev + inc)
    if (cs[t] > h) { alarm[t] <- TRUE; prev <- if (reset) 0 else cs[t] } else prev <- cs[t]
    if (sided == "two") {
      inc_low <- if (type == "normal") -(counts[t] - mu0) / sigma0 - k else kp_low - counts[t]
      cl[t] <- max(0, prev_low + inc_low)
      if (cl[t] > h) { alarm_low[t] <- TRUE; prev_low <- if (reset) 0 else cl[t] } else prev_low <- cl[t]
    }
  }
  any_alarm <- alarm | alarm_low
  series <- data.frame(t = seq_len(n), count = counts, statistic = cs, threshold = h, alarm = any_alarm,
                       statistic_lower = cl, alarm_lower = alarm_low)
  .sv_result(list(method = paste0(if (sided == "two") "Two-sided " else "", "CUSUM (", type, ")"), n_obs = n,
                  n_monitored = n - baseline, n_alarms = sum(any_alarm), n_alarms_lower = sum(alarm_low),
                  first_alarm = if (any(any_alarm)) which(any_alarm)[1] else NA_integer_, threshold = h, baseline = baseline,
                  baseline_mean = mu0, baseline_sd = if (type == "normal") sigma0 else NA_real_,
                  reference_value = if (type == "normal") k else kp,
                  reference_value_lower = if (sided == "two") (if (type == "normal") k else kp_low) else NA_real_),
             series, list(type = type, baseline = baseline, k = k, h = h, shift_ratio = shift_ratio, reset = reset, sided = sided))
}

# CUSUM run lengths (WB-04). Average run length (ARL) of the one-sided CUSUM C_t = max(0, C_{t-1} + X_t - k), signal when
# C_t > h, started at 0.
#   normal  X_t ~ N(delta, 1): Page's (1954) integral equation
#           L(u) = 1 + L(0) Phi(k - u + ... ) + int_0^h L(y) phi(y - u + k - delta) dy,
#           solved by the Nystrom method on Gauss-Legendre nodes (Vance 1986; the method spc::xcusum.arl() uses).
#   Poisson X_t ~ Poisson(lambda): an exact Markov chain on the grid of multiples of 1/m (Brook & Evans 1972), with k
#           rounded to that grid (m = 100 by default: k to 2 decimals).
#   two-sided: two one-sided schemes with the same k and h; 1 / ARL = 1 / ARL_up + 1 / ARL_down (Lucas & Crosier 1982),
#           exact when the two statistics cannot both be positive.
.gauss_legendre <- function(r) {
  i <- seq_len(r - 1)
  J <- matrix(0, r, r)
  J[cbind(i, i + 1)] <- J[cbind(i + 1, i)] <- i / sqrt(4 * i^2 - 1)
  e <- eigen(J, symmetric = TRUE)
  list(x = e$values, w = 2 * e$vectors[1, ]^2)
}

.cusum_arl_normal <- function(k, h, delta, r = 60) {
  gl <- .gauss_legendre(r)
  y <- h / 2 * (gl$x + 1); w <- h / 2 * gl$w
  u <- c(0, y)
  # unknowns L(0), L(y_1..y_r); L(u) - L(0) Phi(k - u + delta... ) - sum_j w_j phi(y_j - u + k - delta) L(y_j) = 1
  A <- diag(r + 1)
  A[, 1] <- A[, 1] - stats::pnorm(k - u - delta)
  A[, -1] <- A[, -1] - outer(u, y, function(a, b) stats::dnorm(b - a + k - delta)) * rep(w, each = r + 1)
  solve(A, rep(1, r + 1))[1]
}

.cusum_arl_poisson <- function(k, h, lambda, m = 100, lower = FALSE) {
  K <- round(k * m); M <- floor(h * m + 1e-9)    # states 0, 1/m, ..., M/m; C > h signals
  P <- matrix(0, M + 1, M + 1)
  x <- 0:(stats::qpois(1 - 1e-15, lambda) + ceiling((M + K) / m) + 1)
  pr <- stats::dpois(x, lambda)
  for (i in 0:M) {
    # upper: next = i + m x - K; lower: next = i + K - m x (both floored at 0)
    j <- if (lower) i + K - m * x else i + m * x - K
    in0 <- j <= 0; inside <- j > 0 & j <= M
    P[i + 1, 1] <- sum(pr[in0])
    if (any(inside)) P[cbind(i + 1, j[inside] + 1)] <- P[cbind(i + 1, j[inside] + 1)] + pr[inside]
  }
  solve(diag(M + 1) - P, rep(1, M + 1))[1]
}

.cusum_arl <- function(type, k, h, sided, at, lambda0 = NULL, shift_ratio = NULL, m = 100) {
  # `at`: the mean shift in SD units (normal) or the mean count (Poisson)
  if (type == "normal") {
    up <- .cusum_arl_normal(k, h, at)
    if (sided == "one") return(up)
    1 / (1 / up + 1 / .cusum_arl_normal(k, h, -at))
  } else {
    up <- .cusum_arl_poisson(k, h, at, m)
    if (sided == "one") return(up)
    k_low <- lambda0 * (1 - 1 / shift_ratio) / log(shift_ratio)
    1 / (1 / up + 1 / .cusum_arl_poisson(k_low, h, at, m, lower = TRUE))
  }
}

#' Average run length of a CUSUM: how often it signals falsely, and how fast it detects a change
#'
#' The average run length (ARL) of the CUSUM schemes of [calc_surveillance_cusum()], started at 0, signalling when the statistic
#' exceeds h. In control, ARL0 is the mean number of observations to a false signal (its inverse is the false-alarm rate per
#' observation); after a change, ARL1 is the mean delay to a signal. Normal form: X standardized, mean shift `shift` in SD units;
#' Page's (1954) integral equation solved by the Nystrom method on 60 Gauss-Legendre nodes (equal to spc::xcusum.arl()). Poisson
#' form: counts with usual mean `lambda0`, reference value k = lambda0 (r - 1) / ln r for a rise to r lambda0 (Lucas 1985),
#' rounded to 2 decimals; an exact Markov chain on the grid of 1/100 (Brook & Evans 1972; equal to surveillance::arlCusum()).
#' Two-sided: an upper and a lower scheme with the same h (the lower one for a fall to lambda0 / r), combined as
#' 1 / ARL = 1 / ARL_up + 1 / ARL_down (Lucas & Crosier 1982). With `target_arl0`, h is chosen as the smallest giving at least
#' that in-control ARL (to 0.01 for the Poisson form).
#'
#' @param type "normal" or "poisson".
#' @param k Normal form: reference value in SD units (0.5 is tuned to a shift of 1 SD).
#' @param h Decision threshold (SD units, or counts for the Poisson form); ignored when `target_arl0` is given.
#' @param shift Normal form: the mean shift to detect, in SD units.
#' @param lambda0 Poisson form: the usual mean count per observation.
#' @param shift_ratio Poisson form: the rise to detect, as a multiple of `lambda0` (> 1).
#' @param sided "one" (rises only) or "two" (rises and falls).
#' @param target_arl0 Optional: the in-control ARL wanted (e.g. 365 for one false signal a year of daily data); h is solved for.
#' @return A named list of class `ss_result` with `h`, `reference_value`, `arl0`, `arl1`, `false_alarm_rate`
#'   (1 / ARL0), `false_alarms_per_365` and `inputs`.
#' @references Page ES (1954) Biometrika 41:100-115; Brook D, Evans DA (1972) Biometrika 59:539-549; Lucas JM, Crosier RB
#'   (1982) Technometrics 24:199-205; Lucas JM (1985) Technometrics 27:129-144.
#' @examples
#' calc_cusum_arl("normal", k = 0.5, h = 4, shift = 1)
#' calc_cusum_arl("poisson", lambda0 = 4, shift_ratio = 2, target_arl0 = 365)
#' @export
calc_cusum_arl <- function(type = c("normal", "poisson"), k = 0.5, h = 4, shift = 1, lambda0 = NULL, shift_ratio = 2,
                           sided = c("one", "two"), target_arl0 = NULL) {
  type <- match.arg(type); sided <- match.arg(sided)
  if (type == "normal") {
    if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < 0) stop("The reference value k must be a single number, 0 or more.")
    if (!is.numeric(shift) || length(shift) != 1 || is.na(shift)) stop("The shift must be a single number (in SD units).")
    ref <- k
    arl_at <- function(hh, at) .cusum_arl("normal", k, hh, sided, at)
    at0 <- 0; at1 <- shift
  } else {
    .sv_check_pos(lambda0, "The usual mean count lambda0")
    .sv_check_pos(shift_ratio - 1, "The shift ratio minus 1 (the shift ratio must exceed 1)")
    ref <- round(lambda0 * (shift_ratio - 1) / log(shift_ratio), 2)
    if (sided == "two" && lambda0 * (1 - 1 / shift_ratio) / log(shift_ratio) < 0.01) stop("The usual mean is too small for a lower CUSUM.")
    arl_at <- function(hh, at) .cusum_arl("poisson", ref, hh, sided, at, lambda0, shift_ratio)
    at0 <- lambda0; at1 <- lambda0 * shift_ratio
  }
  if (!is.null(target_arl0)) {
    .sv_check_pos(target_arl0 - 1, "The target in-control ARL minus 1 (the target must exceed 1)")
    if (target_arl0 > 1e6) stop("The target in-control ARL must be at most 1,000,000.")
    f <- function(hh) arl_at(hh, at0) - target_arl0
    hi <- 1
    while (f(hi) < 0) { hi <- hi * 2; if (hi > 1000) stop("No threshold up to 1,000 reaches this in-control ARL.") }
    if (type == "normal") {
      h <- if (f(1e-6) >= 0) 1e-6 else stats::uniroot(f, c(1e-6, hi), tol = 1e-8)$root
    } else {
      lo <- 0; hi_g <- round(hi * 100)        # smallest h on the 0.01 grid with ARL0 >= target
      while (hi_g - lo > 1) { mid <- (lo + hi_g) %/% 2; if (f(mid / 100) >= 0) hi_g <- mid else lo <- mid }
      h <- hi_g / 100
    }
  } else {
    .sv_check_pos(h, "The decision threshold h")
    if (type == "poisson" && h * 100 > 5000) stop("For the Poisson form, h must be at most 50 counts.")
  }
  arl0 <- arl_at(h, at0); arl1 <- arl_at(h, at1)
  new_ss_result(list(
    h = h, reference_value = ref, arl0 = arl0, arl1 = arl1, false_alarm_rate = 1 / arl0, false_alarms_per_365 = 365 / arl0,
    inputs = list(type = type, k = k, h = h, shift = shift, lambda0 = lambda0, shift_ratio = shift_ratio, sided = sided,
                  target_arl0 = target_arl0)
  ))
}

# ---- WB-10: seasonal baselines (Farrington et al. 1996) -------------------------------------------------------------
# Farrington CP, Andrews NJ, Beale AD, Catchpole MA. A statistical algorithm for the early detection of outbreaks of
# infectious disease. J R Stat Soc A 1996;159:547-563. For each week t0 to check, the reference values are the counts of
# the 2w + 1 weeks centred on the same week in each of the b previous years (t0 - i * freq + (-w..w), i = 1..b), so the
# baseline follows the season without a seasonal model. On them a quasi-Poisson log-linear model with a linear time trend
# is fitted; the dispersion phi = max(1, Pearson X^2 / (n - p)). Past outbreaks in the reference values are down-weighted:
# Anscombe residuals s_i = 3/2 (y^(2/3) mu^(-1/6) - mu^(1/2)) / sqrt(phi (1 - h_ii)); weights gamma s_i^-2 for s_i > 1, gamma
# otherwise, gamma making them average 1; the model is refitted with these weights and phi recomputed. The trend is kept
# only if it is significant (t test, p < 0.05, b >= 3) and the prediction does not exceed the largest reference value;
# otherwise the model is refitted without it. The prediction mu0 at t0 and its standard error give the threshold on the
# 2/3-power scale: U = (mu0^(2/3) + z_(1 - alpha/2) sqrt(4/9 mu0^(1/3) (phi + se^2 / mu0)))^(3/2). A signal needs
# y_t0 > U and at least 5 cases in the last 4 weeks (t0 included). This is surveillance::algo.farrington() (the R package
# surveillance, 1.27.0, its "fast" fit) step by step; its defaults b = 5, w = 3, alpha = 0.05 are used here.

.farr_fit <- function(y, t, trend, reweight) {
  X <- if (trend) cbind(1, t) else matrix(1, length(y), 1)
  fit1 <- function(w) {
    f <- suppressWarnings(stats::glm.fit(X, y, weights = w, family = stats::quasipoisson()))
    W <- f$weights
    V <- tryCatch(solve(crossprod(X * sqrt(W))), error = function(e) NULL)
    list(f = f, W = W, V = V, phi = max(1, sum(W * f$residuals^2) / f$df.residual),
         disp = sum((W * f$residuals^2)[W > 0]) / f$df.residual)
  }
  m <- fit1(rep(1, length(y)))
  if (trend && (!m$f$converged || is.null(m$V))) return(.farr_fit(y, t, FALSE, reweight))
  if (reweight && !is.null(m$V)) {
    mu <- m$f$fitted.values
    h <- m$W * rowSums((X %*% m$V) * X)
    s <- 1.5 * (y^(2 / 3) * mu^(-1 / 6) - mu^(1 / 2)) / sqrt(m$phi * (1 - h))
    big <- s > 1
    gam <- length(s) / sum(ifelse(big, s^-2, 1))
    m <- fit1(ifelse(big, gam * s^-2, gam))
  }
  m$X <- X; m$trend <- trend
  m
}

.farr_predict <- function(m, t0) {
  x0 <- if (m$trend) c(1, t0) else 1
  eta <- sum(x0 * m$f$coefficients)
  mu0 <- exp(eta)
  se <- sqrt(m$phi * sum(x0 * (m$V %*% x0))) * mu0
  list(mu0 = mu0, se = se)
}

#' Seasonal outbreak detection: the Farrington algorithm
#'
#' For each week (or month) to check, the expected count is predicted from the same time of year in the previous `b` years
#' (a window of 2w + 1 weeks around it), with a quasi-Poisson model, an optional time trend and down-weighting of past
#' outbreaks; a signal is raised when the count exceeds the upper limit. It is surveillance::algo.farrington() in base R.
#'
#' @param counts Counts in time order (weekly, monthly or daily), at least `b` years plus `w` + 1 observations.
#' @param freq Observations per year: 52 (weekly), 12 (monthly) or 365 (daily).
#' @param b Number of past years used (default 5).
#' @param w Half-width of the window around the same time of year (default 3).
#' @param alpha The upper limit is the 1 - alpha/2 prediction limit (default 0.05).
#' @param n_check How many of the most recent observations to check (default: every one with a full baseline).
#' @param trend Allow a linear time trend (kept only when significant).
#' @param reweight Down-weight past outbreaks in the baseline.
#' @param min_cases,min_period No signal unless at least `min_cases` cases fell in the last `min_period` observations
#'   (default 5 in 4).
#' @param method "original" (Farrington et al. 1996; surveillance::algo.farrington()) or "improved" (Noufaily et al. 2013;
#'   surveillance::farringtonFlexible() with the improvements: a seasonal factor over the whole past years, the last
#'   `past_excluded` observations left out, reweighting above 2.58, the trend kept unless it extrapolates, and a
#'   negative-binomial (1 - alpha) quantile as the limit).
#' @param n_periods,past_excluded Improved method: levels of the seasonal factor (10) and recent observations left out of
#'   the baseline (26).
#' @param day_of_week Daily counts with the improved method only: add a day-of-week factor (7 levels) to the model, so each
#'   day is compared with the usual level for its weekday (default FALSE).
#' @return An `ss_result` with `n_checked`, `n_signals`, the last observation's `last_count`, `last_expected`, `last_upper`,
#'   `last_signal`, and `inputs`; the per-observation table (expected, upper limit, signal, trend used, dispersion) is
#'   `attr(result, "series")`.
#' @examples
#' set.seed(2)
#' wk <- 1:(52 * 6)
#' y <- rpois(length(wk), exp(1.5 + 0.8 * sin(2 * pi * wk / 52)))
#' y[300:304] <- y[300:304] + c(6, 10, 14, 9, 5)
#' r <- calc_surveillance_farrington(y, n_check = 20)
#' r$n_signals
#' @export
calc_surveillance_farrington <- function(counts, freq = 52, b = 5, w = 3, alpha = 0.05, n_check = NULL, trend = TRUE,
                                         reweight = TRUE, min_cases = 5, min_period = 4, method = c("original", "improved"),
                                         n_periods = 10, past_excluded = 26, day_of_week = FALSE) {
  method <- match.arg(method)
  if (!is.logical(day_of_week) || length(day_of_week) != 1 || is.na(day_of_week)) stop("day_of_week must be TRUE or FALSE.")
  if (day_of_week && (method != "improved" || freq != 365)) stop("The day-of-week effect is for daily counts (365 a year) with the improved method.")
  if (!is.numeric(freq) || length(freq) != 1 || !freq %in% c(12, 52, 365)) stop("The frequency must be 12 (monthly), 52 (weekly) or 365 (daily).")
  for (a in list(list(b, "The number of past years"), list(w, "The window half-width"))) {
    if (!is.numeric(a[[1]]) || length(a[[1]]) != 1 || is.na(a[[1]]) || a[[1]] != round(a[[1]]) || a[[1]] < 0) stop(sprintf("%s must be a whole number.", a[[2]]))
  }
  if (b < 1 || b > 20) stop("Use 1 to 20 past years.")
  if (w > freq / 4) stop("The window is too wide for the frequency.")
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 0.5) stop("alpha must be between 0 and 0.5.")
  first <- freq * b + w + 1
  if (!is.numeric(counts) || anyNA(counts) || any(!is.finite(counts)) || any(counts < 0) || any(counts != round(counts)))
    stop("Counts must be whole numbers, 0 or more.")
  if (length(counts) < first) stop(sprintf("With %d past years of %d observations and a window of %d, give at least %d observations (%d given).",
                                           b, freq, w, first, length(counts)))
  if (length(counts) > 20000) stop("At most 20,000 observations are supported.")
  N <- length(counts)
  rng <- if (is.null(n_check)) first:N else {
    if (!is.numeric(n_check) || length(n_check) != 1 || is.na(n_check) || n_check < 1 || n_check != round(n_check)) stop("n_check must be a whole number >= 1.")
    max(first, N - n_check + 1):N
  }
  if (method == "improved") {
    if (!is.numeric(n_periods) || length(n_periods) != 1 || is.na(n_periods) || n_periods < 1 || n_periods != round(n_periods) ||
        (n_periods > 1 && freq - 2 * w - 1 < n_periods - 1)) stop("The number of seasonal periods must be a whole number that fits in a year.")
    if (!is.numeric(past_excluded) || length(past_excluded) != 1 || is.na(past_excluded) || past_excluded < 0 ||
        past_excluded != round(past_excluded) || past_excluded >= freq) stop("The recent observations left out must be a whole number less than a year.")
    ser <- do.call(rbind, lapply(rng, function(k) {
      enough <- sum(counts[max(1, k - min_period + 1):k]) >= min_cases
      pt <- .farr_improved_point(counts, k, freq, b, w, n_periods, past_excluded, 2.58, 1, alpha, trend, reweight, day_of_week)
      if (is.null(pt)) return(data.frame(time = k, count = counts[k], expected = NA_real_, upper = NA_real_, signal = FALSE,
                                         trend_used = NA, dispersion = NA_real_, score = NA_real_))
      score <- (counts[k] - pt$eta0) / (pt$upper - pt$eta0)
      data.frame(time = k, count = counts[k], expected = pt$expected, upper = pt$upper,
                 signal = enough && counts[k] != 0 && score > 1, trend_used = pt$trend, dispersion = pt$phi,
                 score = if (enough) score else NA_real_)
    }))
    last <- ser[nrow(ser), ]
    return(.sv_result(list(n_observations = N, n_checked = nrow(ser), n_signals = sum(ser$signal), first_checked = min(rng),
                           last_count = last$count, last_expected = last$expected, last_upper = last$upper, last_signal = as.numeric(last$signal),
                           freq = freq, b = b, w = w, alpha = alpha, method = method),
                      ser,
                      list(n = N, freq = freq, b = b, w = w, alpha = alpha, n_check = if (is.null(n_check)) "all" else n_check,
                           trend = trend, reweight = reweight, min_cases = min_cases, min_period = min_period, method = method,
                           n_periods = n_periods, past_excluded = past_excluded, day_of_week = day_of_week)))
  }
  ser <- lapply(rng, function(k) {
    wt <- unlist(lapply(b:1, function(i) (k - freq * i - w):(k - freq * i + w)))
    y <- counts[wt]
    enough <- sum(counts[max(1, k - min_period + 1):k]) >= min_cases
    if (sum(y) == 0) {
      return(data.frame(time = k, count = counts[k], expected = 0, upper = 0, signal = enough && counts[k] > 0,
                        trend_used = FALSE, dispersion = NA_real_, score = NA_real_))
    }
    m <- .farr_fit(y, wt, trend, reweight)
    used <- m$trend
    if (used) {
      se_b <- sqrt(m$disp * m$V[2, 2])
      p <- 2 * stats::pt(-abs(m$f$coefficients[2] / se_b), m$f$df.residual)
      mu_hat <- exp(sum(c(1, k) * m$f$coefficients))
      if (!(b >= 3 && p < 0.05 && mu_hat <= max(y))) { m <- .farr_fit(y, wt, FALSE, reweight); used <- FALSE }
    }
    pr <- .farr_predict(m, k)
    tau <- m$phi + pr$se^2 / pr$mu0
    sd23 <- sqrt(4 / 9 * pr$mu0^(1 / 3) * tau)
    U <- (pr$mu0^(2 / 3) + stats::qnorm(1 - alpha / 2) * sd23)^(3 / 2)
    score <- if (enough) (counts[k] - pr$mu0) / (U - pr$mu0) else 0
    data.frame(time = k, count = counts[k], expected = pr$mu0, upper = U, signal = score > 1, trend_used = used,
               dispersion = m$phi, score = score)
  })
  ser <- do.call(rbind, ser)
  last <- ser[nrow(ser), ]
  .sv_result(list(n_observations = N, n_checked = nrow(ser), n_signals = sum(ser$signal), first_checked = min(rng),
                  last_count = last$count, last_expected = last$expected, last_upper = last$upper, last_signal = as.numeric(last$signal),
                  freq = freq, b = b, w = w, alpha = alpha, method = method),
             ser,
             list(n = N, freq = freq, b = b, w = w, alpha = alpha, n_check = if (is.null(n_check)) "all" else n_check,
                  trend = trend, reweight = reweight, min_cases = min_cases, min_period = min_period, method = method))
}

# Improved Farrington (Noufaily A, Enki DG, Farrington P, Garthwaite P, Andrews N, Charlett A. An improved algorithm for
# outbreak detection in multiple surveillance systems. Stat Med 2013;32:1206-1222), as surveillance::farringtonFlexible()
# with noPeriods = 10, pastWeeksNotIncluded = 26, weightsThreshold = 2.58, pThresholdTrend = 1, thresholdMethod = "nbPlugin":
# the whole of the past b years is used, with a seasonal factor of `n_periods` levels (the same-time-of-year windows form one
# level, the rest of each year is cut into n_periods - 1 blocks); the last `past_excluded` observations before t0 are left
# out; reweighting only above an Anscombe residual of 2.58; the trend is kept unless the prediction extrapolates beyond the
# largest baseline count; the limit is the (1 - alpha) quantile of a negative binomial with mean mu0 and variance phi mu0
# (Poisson if phi = 1). A signal needs y > limit, y > 0 and 5 cases in the last 4 observations.
.farr_blocks <- function(k, freq, b, w, p) {
  v <- rep(NA_real_, k)
  v[(k - w):k] <- p
  for (i in seq_len(b)) {
    ref <- k - freq * i
    v[(ref - w):(ref + w)] <- p
    if (p != 1) {
      period <- (k - freq * (i - 1)) - 2 * w - 1 - ref
      if (period < p - (2 * w + 1)) stop("Too many seasonal periods for this window.")
      len <- rep(period %/% (p - 1), p - 1)
      rest <- period %% (p - 1)
      if (rest > 0) len[seq_len(rest)] <- len[seq_len(rest)] + 1
      cs <- c(0, cumsum(len))
      for (j in seq_len(p - 1)) v[(ref + w + 1 + cs[j]):(ref + w + cs[j + 1])] <- j
    }
  }
  v
}

.farr_improved_point <- function(counts, k, freq, b, w, p, past, thr, ptrend, alpha, trend, reweight, dow = FALSE) {
  bl <- .farr_blocks(k, freq, b, w, p)
  bl[max(1, k - past):k] <- NA
  idx <- which(!is.na(bl))
  y <- counts[idx]; tt <- idx; g <- factor(bl[idx])
  lev <- levels(g)
  # Day of week (WB-16): observation t falls on weekday t mod 7 whatever the first day was, so a 7-level factor of t mod 7
  # is the day-of-week effect; the day checked gets the indicator of its own weekday.
  wd <- if (dow) factor(tt %% 7) else NULL
  wlev <- levels(wd)
  if (dow && length(wlev) < 7) stop("The day-of-week effect needs every weekday in the baseline.")
  fit <- function(use_trend) {
    X <- cbind(1, if (use_trend) tt, if (p > 1 && length(lev) > 1) stats::model.matrix(~ g)[, -1, drop = FALSE],
               if (dow) stats::model.matrix(~ wd)[, -1, drop = FALSE])
    one <- function(wt) suppressWarnings(stats::glm.fit(X, y, weights = wt, family = stats::quasipoisson()))
    f <- one(rep(1, length(y)))
    if (!f$converged && use_trend) return(fit(FALSE))
    if (!f$converged) return(NULL)
    W <- f$weights; V <- tryCatch(solve(crossprod(X * sqrt(W))), error = function(e) NULL)
    if (is.null(V)) return(if (use_trend) fit(FALSE) else NULL)
    phi <- max(1, sum(W * f$residuals^2) / f$df.residual)
    if (reweight) {
      mu <- f$fitted.values; h <- W * rowSums((X %*% V) * X)
      s <- 1.5 * (y^(2 / 3) * mu^(-1 / 6) - mu^(1 / 2)) / sqrt(phi * (1 - h))
      big <- s > thr
      gam <- length(s) / sum(ifelse(big, s^-2, 1))
      f <- one(ifelse(big, gam * s^-2, gam))
      W <- f$weights; V <- solve(crossprod(X * sqrt(W)))
      phi <- max(1, sum(W * f$residuals^2) / f$df.residual)
    }
    x0 <- c(1, if (use_trend) k, if (p > 1 && length(lev) > 1) as.numeric(lev[-1] == as.character(p)),
            if (dow) as.numeric(wlev[-1] == as.character(k %% 7)))
    list(f = f, V = V, phi = phi, trend = use_trend, eta0 = sum(x0 * f$coefficients),
         disp = sum((W * f$residuals^2)[W > 0]) / f$df.residual)
  }
  m <- fit(trend)
  if (is.null(m)) return(NULL)
  if (m$trend) {
    pval <- 2 * stats::pt(-abs(m$f$coefficients[2] / sqrt(m$disp * m$V[2, 2])), m$f$df.residual)
    if (!(b >= 3 && pval < ptrend && exp(m$eta0) <= max(y))) m <- fit(FALSE)
    if (is.null(m)) return(NULL)
  }
  mu0 <- exp(m$eta0)
  U <- if (m$phi > 1) stats::qnbinom(1 - alpha, mu0 / (m$phi - 1), 1 / m$phi) else stats::qpois(1 - alpha, mu0)
  list(expected = mu0, upper = U, eta0 = m$eta0, trend = m$trend, phi = m$phi)
}
