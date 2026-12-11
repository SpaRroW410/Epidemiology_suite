# Value of Information for a health-economic (cost-effectiveness) decision:
# Expected Value of Perfect Information (EVPI), Expected Value of Sample
# Information (EVSI) for a proposed future study, and the sample size that
# maximizes the Expected Net Benefit of Sampling (ENBS) -- the
# health-economics analogue of "how many patients do I need" when the
# actual question is "is it worth running more research at all, and if so,
# how much."
#
# This is a genuinely different kind of input than every other calculator
# in this app: instead of a single assumed effect size, it needs the FULL
# decision uncertainty already summarized as a prior mean and SD of the
# INCREMENTAL NET BENEFIT (INB = willingness-to-pay x incremental effect -
# incremental cost), typically obtained from an existing probabilistic
# sensitivity analysis (PSA) of a decision-analytic model. Reimplements the
# closed-form Normal-approximation EVPI/EVSI formulas (Ades, Lu & Claxton
# 2004 Med Decis Making 24:207-227; Willan & Pinto 2005 Stat Med
# 24:1791-1806) -- the "unit normal loss integral" for EVPI, and its
# normal-normal-conjugate pre-posterior extension for EVSI -- rather than
# the general-purpose `voi` R package, which needs a full simulated PSA
# sample (thousands of Monte Carlo draws) as input, not a simple
# mean/SD pair, and is used here only as a verification oracle.
#
# Verified three ways against real `voi::evpi()`/`evsi(study =
# "normal_known")` calls (voi installed via the github.com/cran/voi mirror,
# plus its dbarts/earth/posterior/mgcv dependencies -- cran.r-project.org
# itself is network-blocked in this sandbox):
#   1. EVPI: the closed form matches voi::evpi()'s own Monte Carlo estimate
#      to 4 decimal places once nsim is large enough to make voi's own
#      estimator converge (39.559 vs 39.559 at nsim = 5,000,000; voi's own
#      estimate bounces around within noise between nsim = 100,000 and
#      1,000,000 -- consistent with a converging MC estimator, not a
#      formula disagreement).
#   2. EVSI: an independent numerical integration (bypassing voi entirely)
#      matches the closed form bit-for-bit (39.16682 = 39.16682) -- the
#      strongest check, since it shares no code with voi at all.
#   3. EVSI: voi::evsi()'s own GAM-regression estimate converges toward the
#      closed-form value as its own nsim grows (39.35 at nsim=20,000, 39.14
#      at nsim=200,000, closed form 39.167) -- confirming the residual gap
#      at smaller nsim is voi's own estimator noise, not a formula error.
#   4. Self-consistency: EVSI(n) is verified to increase monotonically with
#      n and converge exactly to EVPI as n -> Infinity (both provable
#      properties of the underlying formula, confirmed numerically).

.evpi_unit_normal_loss <- function(mean, sd) {
  sd * dnorm(mean / sd) - mean * pnorm(-mean / sd)
}

#' Expected Value of Perfect Information for a normally-distributed
#' incremental net benefit
#'
#' @param mean_inb Prior mean of the incremental net benefit (e.g.
#'   willingness-to-pay x incremental effect - incremental cost), from an
#'   existing PSA or decision model
#' @param sd_inb Prior SD of the incremental net benefit (> 0)
#' @param population Number of current/future patients over the decision's
#'   relevant time horizon who would benefit from resolving this
#'   uncertainty (> 0); leave at 1 for a per-patient value
#' @return list(evpi_per_patient, evpi_population, inputs)
#' @examples
#' calc_evpi_normal(mean_inb = 100, sd_inb = 200)
#' @export
calc_evpi_normal <- function(mean_inb, sd_inb, population = 1) {
  .validate_number(mean_inb, "mean_inb")
  .validate_positive(sd_inb, "sd_inb")
  .validate_positive(population, "population")

  evpi_per_patient <- .evpi_unit_normal_loss(mean_inb, sd_inb)

  new_ss_result(list(
    evpi_per_patient = evpi_per_patient,
    evpi_population = evpi_per_patient * population,
    inputs = list(mean_inb = mean_inb, sd_inb = sd_inb, population = population)
  ))
}

#' Expected Value of Sample Information for a proposed study of size n,
#' normally-distributed incremental net benefit with a single normally-
#' distributed, known-SD outcome driving the decision uncertainty
#'
#' @param mean_inb Prior mean of the incremental net benefit
#' @param sd_inb Prior SD of the incremental net benefit (> 0)
#' @param sampling_sd SD of a single patient's outcome in the proposed
#'   study (> 0) -- the "known SD" of `voi`'s own `study = "normal_known"`
#' @param n Proposed study's sample size (> 0)
#' @param population Number of current/future patients (> 0); 1 = per-patient
#' @return list(evsi_per_patient, evsi_population, inputs)
#' @examples
#' calc_evsi_normal(mean_inb = 100, sd_inb = 200, sampling_sd = 300, n = 200)
#' @export
calc_evsi_normal <- function(mean_inb, sd_inb, sampling_sd, n, population = 1) {
  .validate_number(mean_inb, "mean_inb")
  .validate_positive(sd_inb, "sd_inb")
  .validate_positive(sampling_sd, "sampling_sd")
  .validate_positive(n, "n")
  .validate_positive(population, "population")

  post_var <- 1 / (1 / sd_inb^2 + n / sampling_sd^2)
  prepost_sd <- sqrt(sd_inb^2 - post_var)
  evsi_per_patient <- .evpi_unit_normal_loss(mean_inb, prepost_sd)

  new_ss_result(list(
    evsi_per_patient = evsi_per_patient,
    evsi_population = evsi_per_patient * population,
    inputs = list(mean_inb = mean_inb, sd_inb = sd_inb, sampling_sd = sampling_sd,
                  n = n, population = population)
  ))
}

#' Sample size that maximizes the Expected Net Benefit of Sampling (ENBS)
#'
#' ENBS(n) = population x EVSI(n) - fixed_cost - n x cost_per_patient.
#' EVSI(n) is increasing and concave in n (bounded above by EVPI), while
#' the sampling cost is linear in n, so ENBS(n) has a single interior
#' maximum -- found here by direct maximization rather than a root-find.
#'
#' @param mean_inb Prior mean of the incremental net benefit
#' @param sd_inb Prior SD of the incremental net benefit (> 0)
#' @param sampling_sd SD of a single patient's outcome in the proposed study (> 0)
#' @param cost_per_patient Marginal cost of sampling one more patient (> 0)
#' @param population Number of current/future patients (> 0)
#' @param fixed_cost Fixed cost of running the study at all (>= 0)
#' @param n_max Upper bound for the sample-size search (> 1)
#' @return list(n_optimal, evsi_at_optimal, enbs_at_optimal, evpi_population,
#'   inputs)
#' @examples
#' calc_enbs_optimal_n(mean_inb = 1000, sd_inb = 3000, sampling_sd = 8000, cost_per_patient = 500, 
#'     population = 50000)
#' @export
calc_enbs_optimal_n <- function(mean_inb, sd_inb, sampling_sd, cost_per_patient,
                                 population = 1, fixed_cost = 0, n_max = 1e6) {
  .validate_number(mean_inb, "mean_inb")
  .validate_positive(sd_inb, "sd_inb")
  .validate_positive(sampling_sd, "sampling_sd")
  .validate_positive(cost_per_patient, "cost_per_patient")
  .validate_positive(population, "population")
  if (!is.numeric(fixed_cost) || length(fixed_cost) != 1 || is.na(fixed_cost) || fixed_cost < 0) {
    stop("fixed_cost must be a single number >= 0.")
  }
  .validate_positive(n_max, "n_max")
  if (n_max <= 1) stop("n_max must be greater than 1.")

  evsi_fn <- function(n) {
    post_var <- 1 / (1 / sd_inb^2 + n / sampling_sd^2)
    prepost_sd <- sqrt(sd_inb^2 - post_var)
    .evpi_unit_normal_loss(mean_inb, prepost_sd)
  }
  enbs_fn <- function(n) population * evsi_fn(n) - fixed_cost - cost_per_patient * n

  opt <- optimize(enbs_fn, interval = c(1, n_max), maximum = TRUE)
  n_optimal <- round(opt$maximum)

  evpi_per_patient <- .evpi_unit_normal_loss(mean_inb, sd_inb)

  new_ss_result(list(
    n_optimal = n_optimal,
    evsi_at_optimal = evsi_fn(n_optimal) * population,
    enbs_at_optimal = enbs_fn(n_optimal),
    evpi_population = evpi_per_patient * population,
    at_search_boundary = isTRUE(all.equal(opt$maximum, n_max, tolerance = 1e-3)),
    inputs = list(mean_inb = mean_inb, sd_inb = sd_inb, sampling_sd = sampling_sd,
                  cost_per_patient = cost_per_patient, population = population,
                  fixed_cost = fixed_cost, n_max = n_max)
  ))
}

# ---------------------------------------------------------------------------------------------------------------------------------
# Partial perfect information (EVPPI) for several, possibly correlated, parameters (HE-03, built 10 Dec 2026). When the incremental
# net benefit is linear in parameters that are jointly normal, INB = a0 + a' theta with theta ~ N(mu, Sigma), the expected INB
# given the parameters of interest phi is itself normal, with mean a0 + a' mu and variance a' Sigma[, phi] Sigma[phi, phi]^-1
# Sigma[phi, ] a (the part of the INB's variance that phi explains). EVPPI is then the unit normal loss at that SD -- exact, the
# same integral as EVPI, which is the case phi = all parameters.

#' Expected value of partial perfect information (EVPPI), incremental effect and cost
#'
#' A two-option decision with the incremental net benefit INB = wtp x (incremental effect) - (incremental cost); the incremental
#' effect and cost are uncertain, normally distributed and possibly correlated. Gives the value of learning the effect exactly,
#' the cost exactly, or both (EVPI). Exact for this linear-normal model (no simulation).
#'
#' @param mean_effect,sd_effect Mean and SD (> 0) of the incremental effect (e.g. QALYs gained)
#' @param mean_cost,sd_cost Mean and SD (> 0) of the incremental cost
#' @param cor Correlation between the incremental effect and cost, in (-1, 1)
#' @param wtp Willingness to pay per unit of effect (>= 0)
#' @param population Patients who would benefit from the decision (> 0); 1 for a per-patient value
#' @return A `ss_result` list: mean_inb, sd_inb, evpi, evppi_effect, evppi_cost (per patient), the same times the population
#'   (`*_population`), share_effect and share_cost (EVPPI / EVPI), inputs.
#' @references Ades AE, Lu G, Claxton K. Expected value of sample information calculations in medical decision modeling. Med
#'   Decis Making. 2004;24(2):207-227. doi:10.1177/0272989X04263162
#' @examples
#' calc_evppi_normal(mean_effect = 0.05, sd_effect = 0.04, mean_cost = 1500, sd_cost = 800, cor = 0.3, wtp = 30000)
#' @export
calc_evppi_normal <- function(mean_effect, sd_effect, mean_cost, sd_cost, cor = 0, wtp, population = 1) {
  .validate_number(mean_effect, "mean_effect"); .validate_positive(sd_effect, "sd_effect")
  .validate_number(mean_cost, "mean_cost"); .validate_positive(sd_cost, "sd_cost")
  .validate_number(cor, "cor")
  if (cor <= -1 || cor >= 1) stop("cor must be between -1 and 1.", call. = FALSE)
  .validate_number(wtp, "wtp")
  if (wtp < 0) stop("wtp must be 0 or more.", call. = FALSE)
  .validate_positive(population, "population")
  mu <- c(mean_effect, mean_cost)
  Sigma <- matrix(c(sd_effect^2, cor * sd_effect * sd_cost, cor * sd_effect * sd_cost, sd_cost^2), 2)
  a <- c(wtp, -1)
  out <- .evppi_linear_normal(a, mu, Sigma, list(effect = 1, cost = 2, all = 1:2))
  new_ss_result(list(
    mean_inb = out$mean, sd_inb = out$sd[["all"]],
    evpi = out$evppi[["all"]], evppi_effect = out$evppi[["effect"]], evppi_cost = out$evppi[["cost"]],
    evpi_population = out$evppi[["all"]] * population, evppi_effect_population = out$evppi[["effect"]] * population,
    evppi_cost_population = out$evppi[["cost"]] * population,
    share_effect = out$evppi[["effect"]] / out$evppi[["all"]], share_cost = out$evppi[["cost"]] / out$evppi[["all"]],
    inputs = list(mean_effect = mean_effect, sd_effect = sd_effect, mean_cost = mean_cost, sd_cost = sd_cost, cor = cor,
                  wtp = wtp, population = population)
  ))
}

# EVPPI of each subset of parameters in `subsets` (a named list of index vectors), INB = a' theta, theta ~ N(mu, Sigma)
.evppi_linear_normal <- function(a, mu, Sigma, subsets) {
  m <- sum(a * mu)
  sds <- vapply(subsets, function(phi) {
    c_phi <- Sigma[, phi, drop = FALSE] %*% solve(Sigma[phi, phi, drop = FALSE], t(Sigma[, phi, drop = FALSE]))
    sqrt(max(0, drop(t(a) %*% c_phi %*% a)))
  }, numeric(1))
  ev <- vapply(sds, function(s) if (s > 0) .evpi_unit_normal_loss(m, s) else 0, numeric(1))
  list(mean = m, sd = sds, evppi = ev)
}

# ---------------------------------------------------------------------------------------------------------------------------------
# Value of information from a probabilistic sensitivity analysis (PSA) sample (HE-04, the EVPPI half). The user's own model,
# however non-linear and whatever its distributions, has been run for many parameter draws theta_s, giving the net benefit
# NB_d(theta_s) of each option d. EVPI = mean_s max_d NB_d - max_d mean_s NB_d. For the EVPPI of a parameter or group phi, the
# expected incremental net benefit given phi, E[NB_d - NB_1 | phi], is estimated by regressing the simulated differences on phi
# (Strong, Oakley & Brennan 2014): a smoothing spline with the smoothness chosen by generalized cross-validation for one
# parameter (stats::smooth.spline()), and for a group a least-squares fit on natural cubic splines (4 df per parameter, with a
# full tensor product for two parameters and all pairwise products of 3-df bases for three to six). Then EVPPI =
# mean_s max(0, g_2(phi_s), ...) - max(0, mean g_2, ...). The regression smooths out the noise that would otherwise bias the
# estimate upwards. For one parameter, the method of Strong & Oakley (2013) is also offered: sort the draws by the parameter,
# cut them into blocks, and take the mean over blocks of the best option's block mean; it equals voi::evppi(method = "so").

.evppi_regress <- function(X, D, df = 4) {
  X <- as.matrix(X); p <- ncol(X)
  if (p == 1) {
    return(apply(D, 2, function(y) stats::predict(stats::smooth.spline(X[, 1], y), X[, 1])$y))
  }
  B <- lapply(seq_len(p), function(j) splines::ns(X[, j], df))
  M <- if (p == 2) {
    cbind(B[[1]], B[[2]], do.call(cbind, lapply(seq_len(df), function(i) B[[1]][, i] * B[[2]])))
  } else {
    B3 <- lapply(seq_len(p), function(j) splines::ns(X[, j], 3))
    inter <- unlist(lapply(seq_len(p - 1), function(a) lapply((a + 1):p, function(b) {
      do.call(cbind, lapply(1:3, function(i) B3[[a]][, i] * B3[[b]]))
    })), recursive = FALSE)
    cbind(do.call(cbind, B), do.call(cbind, inter))
  }
  apply(D, 2, function(y) stats::lm.fit(cbind(1, M), y)$fitted.values)
}

.evppi_from_fitted <- function(Fm) mean(apply(cbind(0, Fm), 1, max)) - max(0, colMeans(Fm))

#' Value of information from a probabilistic sensitivity analysis (EVPI and EVPPI by regression)
#'
#' For any decision model, however non-linear: give the parameter draws of a probabilistic sensitivity analysis and the net
#' benefit of each option for every draw. Returns the EVPI and the EVPPI of single parameters or groups of parameters,
#' estimated by non-parametric regression (Strong, Oakley & Brennan 2014), as the R package voi does.
#'
#' @param inputs Data frame of parameter draws, one row per draw, one numeric column per parameter.
#' @param outputs Matrix or data frame of net benefits, one row per draw (same order) and one column per option (2 to 10).
#' @param parameters List of parameter names (character vectors) whose EVPPI is wanted: each element one parameter or a group
#'   (up to 6). Default: every parameter alone.
#' @param method "regression" (default) or "so" (Strong & Oakley 2013 sorting into blocks; single parameters only).
#' @param n_blocks For method "so": number of blocks, which must divide the number of draws (default: the divisor nearest the
#'   square root of the number of draws).
#' @param population People affected by the decision; the values are also given times this number.
#' @return An `ss_result` with `evpi`, `evpi_population`, `n_draws`, `n_options`, the option with the highest mean net benefit
#'   (`best_option`) and the share of draws in which it is best, and `inputs`; the EVPPI table (parameters, EVPPI, share of
#'   EVPI, population value) is `attr(result, "evppi")`.
#' @references Strong M, Oakley JE, Brennan A. Estimating multiparameter partial expected value of perfect information from a
#'   probabilistic sensitivity analysis sample: a nonparametric regression approach. Med Decis Making 2014;34:311-326.
#' @examples
#' set.seed(1)
#' n <- 2000
#' x <- data.frame(effect = rnorm(n, 0.05, 0.04), cost = rnorm(n, 1500, 800))
#' nb <- cbind(old = 0, new = 30000 * x$effect - x$cost)
#' r <- calc_evppi_psa(x, nb)
#' attr(r, "evppi")
#' @export
calc_evppi_psa <- function(inputs, outputs, parameters = NULL, method = c("regression", "so"), n_blocks = NULL, population = 1) {
  method <- match.arg(method)
  X <- as.data.frame(inputs)
  NB <- as.matrix(outputs)
  if (!is.numeric(NB) || ncol(NB) < 2 || ncol(NB) > 10) stop("Give the net benefit of 2 to 10 options, one column each.")
  if (anyNA(NB) || any(!is.finite(NB))) stop("The net benefits must all be numbers.")
  n <- nrow(NB)
  if (nrow(X) != n) stop("Give one row of parameter values for each row of net benefits (the same draws, in the same order).")
  if (n < 200) stop("Give at least 200 draws (thousands are better).")
  if (n > 100000) stop("At most 100,000 draws are supported.")
  if (ncol(X) < 1 || !all(vapply(X, is.numeric, TRUE)) || anyNA(X)) stop("Every parameter column must be numeric, with no missing values.")
  if (is.null(colnames(NB))) colnames(NB) <- paste("Option", seq_len(ncol(NB)))
  .validate_positive(population, "population")
  if (is.null(parameters)) parameters <- as.list(names(X))
  if (is.character(parameters)) parameters <- as.list(parameters)
  for (pp in parameters) {
    if (!is.character(pp) || length(pp) < 1 || length(pp) > 6 || !all(pp %in% names(X)))
      stop(sprintf("Unknown parameter in %s; use the column names of the draws (groups of up to 6).", paste(pp, collapse = " + ")))
  }
  means <- colMeans(NB)
  evpi <- mean(apply(NB, 1, max)) - max(means)
  D <- NB[, -1, drop = FALSE] - NB[, 1]
  if (method == "so") {
    if (any(lengths(parameters) > 1)) stop("The sorting method (so) values one parameter at a time; use the regression method for groups.")
    if (is.null(n_blocks)) {
      dv <- which(n %% seq_len(n) == 0)
      n_blocks <- dv[which.min(abs(dv - sqrt(n)))]
    }
    if (!is.numeric(n_blocks) || length(n_blocks) != 1 || n_blocks < 2 || n %% n_blocks != 0) stop("The number of blocks must divide the number of draws.")
  }
  ev <- vapply(parameters, function(pp) {
    x <- as.matrix(X[, pp, drop = FALSE])
    if (any(apply(x, 2, function(v) length(unique(v))) < 5)) stop(sprintf("The parameter %s takes fewer than 5 distinct values.", paste(pp, collapse = " + ")))
    if (method == "so") {
      o <- order(x[, 1]); J <- n / n_blocks
      U <- array(NB[o, ], dim = c(J, n_blocks, ncol(NB)))
      mk <- apply(U, c(2, 3), mean)
      return(mean(apply(mk, 1, max)) - max(means))
    }
    max(0, .evppi_from_fitted(.evppi_regress(x, D)))
  }, numeric(1))
  tab <- data.frame(parameters = vapply(parameters, paste, "", collapse = " + "), evppi = ev,
                    share_of_evpi = if (evpi > 0) ev / evpi else NA_real_, evppi_population = ev * population, stringsAsFactors = FALSE)
  best <- which.max(means)
  res <- new_ss_result(list(
    evpi = evpi, evpi_population = evpi * population, n_draws = n, n_options = ncol(NB),
    best_option = colnames(NB)[best], best_option_mean = means[[best]],
    prob_best_optimal = mean(apply(NB, 1, which.max) == best),
    method = method,
    inputs = list(n_draws = n, n_options = ncol(NB), options = paste(colnames(NB), collapse = " | "),
                  parameters = paste(tab$parameters, collapse = "; "), method = method,
                  n_blocks = if (method == "so") n_blocks else NA, population = population)))
  attr(res, "evppi") <- tab
  res
}

# The built-in example: 5,000 draws of a non-linear two-option model. Response to usual care p0 ~ Beta(30, 70); the new drug
# multiplies the odds of response by exp(log_or), log_or ~ N(log 1.8, 0.25^2); QALYs gained per response ~ Gamma (mean 0.6,
# shape 25); extra cost of the new drug ~ Gamma (mean 4,000, shape 100); net benefit at 50,000 per QALY.
evppi_psa_example <- function(n = 5000, seed = 2026) {
  .rand_with_seed(seed, {
    p0 <- stats::rbeta(n, 30, 70); lor <- stats::rnorm(n, log(1.8), 0.25)
    q <- stats::rgamma(n, 25, 25 / 0.6); cst <- stats::rgamma(n, 100, 100 / 4000)
    p1 <- stats::plogis(stats::qlogis(p0) + lor)
    data.frame(p0 = p0, log_or = lor, qaly = q, cost = cst, usual_care = 50000 * p0 * q, new_drug = 50000 * p1 * q - cst)
  })
}

# ---------------------------------------------------------------------------------------------------------------------------------
# EVSI of a proposed study from a PSA sample (HE-05). For each parameter draw theta_s, one data set of the proposed study is
# simulated and reduced to its summary statistics T_s (the number of responders in each arm, or the sample mean). The expected
# incremental net benefit after the study, E[NB_d - NB_1 | T], is estimated by regressing the simulated differences on T, as for
# EVPPI (Strong, Oakley & Brennan 2015; voi::evsi(method = "gam")); EVSI(n) = mean_s max(0, g(T_s)) - max(0, mean g). When a
# summary takes fewer than 5 distinct values the regression is replaced by the mean within each value (the exact conditional mean
# for that sample). Expected net benefit of sampling: ENBS(n) = population x EVSI(n) - fixed cost - cost per patient x patients.

.evsi_studies <- c(binary = 1L, trial_binary = 2L, trial_binary_or = 2L, normal_known = 1L, trial_normal = 2L, normal_unknown = 2L,
                   survival_exp = 1L, trial_survival_exp = 2L, costs_gamma = 2L)
.evsi_two_arm <- c("trial_binary", "trial_binary_or", "trial_normal", "trial_survival_exp")

# Exponential survival with follow-up `followup` for everyone (administrative censoring): the number of events and the total time
# at risk, which are sufficient for the rate. Given d events, the event times are exponential truncated at the follow-up.
.evsi_exp_followup <- function(rate, n, followup) {
  k <- length(rate)
  pe <- 1 - exp(-rate * followup)
  d <- stats::rbinom(k, n, pe)
  who <- rep.int(seq_len(k), d)
  u <- stats::runif(length(who))
  t_ev <- -log(1 - u * pe[who]) / rate[who]
  time <- (n - d) * followup + as.numeric(vapply(split(t_ev, factor(who, levels = seq_len(k))), sum, numeric(1)))
  cbind(d, time)
}

.evsi_simulate <- function(study, P, n, sd, followup = NULL) {
  k <- nrow(P)
  switch(study,
    binary = cbind(X1 = stats::rbinom(k, n, P[, 1])),
    trial_binary = cbind(X1 = stats::rbinom(k, n, P[, 1]), X2 = stats::rbinom(k, n, P[, 2])),
    trial_binary_or = cbind(X1 = stats::rbinom(k, n, P[, 1]), X2 = stats::rbinom(k, n, stats::plogis(stats::qlogis(P[, 1]) + P[, 2]))),
    normal_known = cbind(X1 = stats::rnorm(k, P[, 1], sd / sqrt(n))),
    trial_normal = cbind(X1 = stats::rnorm(k, P[, 1], sd / sqrt(n)), X2 = stats::rnorm(k, P[, 2], sd / sqrt(n))),
    # the sample mean and SD of n normal outcomes are independent: N(mu, sigma / sqrt(n)) and sigma sqrt(chi^2_{n-1} / (n - 1))
    normal_unknown = cbind(X1 = stats::rnorm(k, P[, 1], P[, 2] / sqrt(n)), X2 = P[, 2] * sqrt(stats::rchisq(k, n - 1) / (n - 1))),
    survival_exp = {
      e <- .evsi_exp_followup(P[, 1], n, followup)
      cbind(X1 = e[, 1], X2 = log(e[, 2]))
    },
    trial_survival_exp = {
      e1 <- .evsi_exp_followup(P[, 1], n, followup)
      e2 <- .evsi_exp_followup(P[, 1] * exp(P[, 2]), n, followup)
      # the log of each arm's event rate (events + 0.5 per time at risk) is the summary
      cbind(X1 = log((e1[, 1] + 0.5) / e1[, 2]), X2 = log((e2[, 1] + 0.5) / e2[, 2]))
    },
    costs_gamma = {
      # one sample of n costs per draw, gamma with the draw's mean and SD; summarized by the sample mean and SD
      shape <- (P[, 1] / P[, 2])^2
      X <- matrix(stats::rgamma(k * n, shape = rep(shape, n), rate = rep(shape / P[, 1], n)), nrow = k)
      cbind(X1 = rowMeans(X), X2 = if (n > 1) sqrt(rowSums((X - rowMeans(X))^2) / (n - 1)) else rep(0, k))
    })
}

.evsi_fit <- function(Tm, D) {
  if (any(apply(Tm, 2, function(v) length(unique(v))) < 5)) {
    key <- do.call(paste, c(as.data.frame(Tm), sep = "_"))
    return(apply(D, 2, function(y) stats::ave(y, key)))
  }
  .evppi_regress(Tm, D)
}

#' Expected value of sample information (EVSI) of a proposed study, from a PSA sample
#'
#' For any decision model: give the parameter draws and each option's net benefit from a probabilistic sensitivity analysis, and
#' the study that would inform some of the parameters. For each sample size, one data set of the study is simulated per draw and
#' the expected net benefit after the study is estimated by regression on the study's summary statistics (Strong et al. 2015), as
#' `voi::evsi()` does. With costs, the expected net benefit of sampling (ENBS) and the best of the sample sizes tried.
#'
#' @param inputs Data frame of parameter draws (one row per draw).
#' @param outputs Net benefit of each option (2 to 10 columns), one row per draw.
#' @param study "binary" (one group, number of responders; `pars` = its probability), "trial_binary" (two arms; `pars` = the
#'   probability in each arm), "trial_binary_or" (two arms; `pars` = the control probability and the log odds ratio),
#'   "normal_known" (one group, sample mean of an outcome with known SD `sd`; `pars` = its mean), "trial_normal" (two arms, an
#'   outcome with known SD `sd`; `pars` = the mean in each arm), "normal_unknown" (one group, sample mean and SD of a normal outcome;
#'   `pars` = its mean and SD), "survival_exp" (one group followed for `followup`, exponential event times; `pars` = the event rate
#'   per unit of time), "trial_survival_exp" (two arms followed for `followup`; `pars` = the control event rate and the log hazard
#'   ratio), or "costs_gamma" (one group, sample mean and SD of gamma-distributed costs; `pars` = the mean cost and its SD).
#'   The first three are those of `voi::evsi()`; the others are its "custom data-generating function" route.
#' @param pars Names of the input columns the study informs.
#' @param n Sample sizes to try (per arm for the two-arm studies).
#' @param sd For "normal_known" and "trial_normal": the SD of one person's outcome.
#' @param followup For "survival_exp" and "trial_survival_exp": the follow-up of every patient, in the time unit of the rates.
#' @param population People affected by the decision.
#' @param cost_fixed,cost_per_patient Cost of setting up the study and of each patient enrolled (both arms counted).
#' @param seed Seed for the simulated study data (the result is reproducible).
#' @return An `ss_result` with `evpi`, `evppi_pars` (the value of learning the study's parameters exactly: the limit of EVSI as n
#'   grows), the sample size with the highest ENBS among those tried (`n_best`, when a cost is given) and `inputs`; the table by
#'   sample size is `attr(result, "evsi")`.
#' @references Strong M, Oakley JE, Brennan A, Breeze P. Estimating the expected value of sample information using the
#'   probabilistic sensitivity analysis sample: a fast, nonparametric regression-based method. Med Decis Making 2015;35:570-583.
#' @examples
#' set.seed(1)
#' x <- data.frame(p = rbeta(3000, 12, 28))
#' nb <- cbind(old = 0, new = 20000 * (x$p - 0.3))
#' r <- calc_evsi_psa(x, nb, study = "binary", pars = "p", n = c(20, 100, 500), population = 1000,
#'                    cost_per_patient = 50)
#' attr(r, "evsi")
#' @export
calc_evsi_psa <- function(inputs, outputs, study = c("binary", "trial_binary", "trial_binary_or", "normal_known", "trial_normal",
                                                    "normal_unknown", "survival_exp", "trial_survival_exp", "costs_gamma"), pars,
                          n = c(25, 50, 100, 200, 400, 800), sd = NULL, population = 1, cost_fixed = 0, cost_per_patient = 0,
                          seed = 1, followup = NULL) {
  study <- match.arg(study)
  X <- as.data.frame(inputs)
  NB <- as.matrix(outputs)
  if (!is.numeric(NB) || ncol(NB) < 2 || ncol(NB) > 10) stop("Give the net benefit of 2 to 10 options, one column each.")
  if (anyNA(NB) || any(!is.finite(NB))) stop("The net benefits must all be numbers.")
  ns <- nrow(NB)
  if (nrow(X) != ns) stop("Give one row of parameter values for each row of net benefits (the same draws, in the same order).")
  if (ns < 200) stop("Give at least 200 draws (thousands are better).")
  if (ns > 100000) stop("At most 100,000 draws are supported.")
  if (is.null(colnames(NB))) colnames(NB) <- paste("Option", seq_len(ncol(NB)))
  if (missing(pars) || !is.character(pars) || length(pars) != .evsi_studies[[study]])
    stop(sprintf("This study informs %d parameter%s: give %s column name%s.", .evsi_studies[[study]], if (.evsi_studies[[study]] > 1) "s" else "",
                 if (.evsi_studies[[study]] > 1) "their" else "its", if (.evsi_studies[[study]] > 1) "s" else ""))
  if (!all(pars %in% names(X))) stop(sprintf("No column named %s in the draws.", paste(setdiff(pars, names(X)), collapse = ", ")))
  P <- as.matrix(X[, pars, drop = FALSE])
  if (!is.numeric(P) || anyNA(P)) stop("The parameters the study informs must be numbers.")
  if (study %in% c("binary", "trial_binary") && any(P < 0 | P > 1)) stop("Probabilities must lie between 0 and 1.")
  if (study == "trial_binary_or" && any(P[, 1] < 0 | P[, 1] > 1)) stop("The control probability must lie between 0 and 1.")
  if (study %in% c("normal_known", "trial_normal")) {
    if (is.null(sd) || !is.numeric(sd) || length(sd) != 1 || is.na(sd) || sd <= 0) stop("Give the SD of one person's outcome (sd > 0).")
  }
  if (study %in% c("normal_unknown", "costs_gamma") && any(P[, 2] <= 0)) stop("The SD column must be positive in every draw.")
  if (study == "costs_gamma" && any(P[, 1] <= 0)) stop("The mean cost must be positive in every draw.")
  if (study %in% c("survival_exp", "trial_survival_exp")) {
    if (any(P[, 1] <= 0)) stop("The event rate must be positive in every draw.")
    if (is.null(followup) || !is.numeric(followup) || length(followup) != 1 || is.na(followup) || followup <= 0)
      stop("Give the follow-up of each patient (followup > 0), in the time unit of the event rate.")
  }
  if (!is.numeric(n) || !length(n) || anyNA(n) || any(n < 1) || any(n != round(n)) || length(n) > 20)
    stop("Give 1 to 20 sample sizes, whole numbers of at least 1.")
  n <- sort(unique(n))
  if (study %in% c("normal_unknown", "costs_gamma") && n[1] < 2) stop("This study needs at least 2 people, for the sample SD.")
  if (study == "costs_gamma" && as.numeric(max(n)) * ns > 2e7)
    stop("The costs study simulates every patient: keep the largest sample size times the number of draws under 20 million.")
  .validate_positive(population, "population")
  for (v in c("cost_fixed", "cost_per_patient")) {
    x <- get(v)
    if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 0) stop(sprintf("%s must be a single number >= 0.", v))
  }
  means <- colMeans(NB)
  evpi <- mean(apply(NB, 1, max)) - max(means)
  D <- NB[, -1, drop = FALSE] - NB[, 1]
  evppi <- max(0, .evppi_from_fitted(.evppi_regress(P, D)))
  arms <- if (study %in% .evsi_two_arm) 2 else 1
  ev <- .rand_with_seed(seed, vapply(n, function(m) max(0, .evppi_from_fitted(.evsi_fit(.evsi_simulate(study, P, m, sd, followup), D))), numeric(1)))
  patients <- n * arms
  costed <- cost_fixed > 0 || cost_per_patient > 0
  tab <- data.frame(n = n, patients = patients, evsi = ev, share_of_evpi = if (evpi > 0) ev / evpi else NA_real_,
                    evsi_population = ev * population,
                    study_cost = cost_fixed + cost_per_patient * patients,
                    enbs = ev * population - cost_fixed - cost_per_patient * patients)
  best <- which.max(tab$enbs)
  res <- new_ss_result(list(
    evpi = evpi, evpi_population = evpi * population, evppi_pars = evppi, evppi_pars_population = evppi * population,
    n_best = if (costed && tab$enbs[best] > 0) n[best] else NA_real_,
    enbs_best = if (costed) tab$enbs[best] else NA_real_,
    evsi_largest_n = ev[length(ev)], n_draws = ns, study = study,
    inputs = list(study = study, pars = paste(pars, collapse = ", "), n = paste(n, collapse = ", "), sd = if (is.null(sd)) NA else sd,
                  followup = if (is.null(followup)) NA else followup,
                  population = population, cost_fixed = cost_fixed, cost_per_patient = cost_per_patient, seed = seed)))
  attr(res, "evsi") <- tab
  res
}
