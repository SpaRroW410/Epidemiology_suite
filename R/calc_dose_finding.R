# Phase I dose-finding (CHECKLIST TRIAL-25, 1 Jan 2027): the number of patients for the continual reassessment method (CRM), the
# operating characteristics of a CRM by simulation, and those of the 3+3 design exactly. No Shiny here. The CRM is the one-parameter
# power model with a normal prior of Cheung (2013), the default of dfcrm::crmsim(), against which the dose decisions are checked.

.df_check_tox <- function(p_tox) {
  if (!is.numeric(p_tox) || length(p_tox) < 2 || length(p_tox) > 12 || anyNA(p_tox) || any(p_tox <= 0 | p_tox >= 1)) {
    stop("p_tox must give the chance of a dose-limiting toxicity at 2 to 12 doses, each between 0 and 1.")
  }
  if (any(diff(p_tox) < 0)) stop("The chance of a dose-limiting toxicity must not fall from one dose to the next.")
}
.df_check_whole <- function(x, name, lo, hi) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x != round(x) || x < lo || x > hi) {
    stop(sprintf("%s must be a whole number from %s to %s.", name, format(lo, big.mark = ","), format(hi, big.mark = ",")))
  }
}

#' Number of patients for a phase I trial with the continual reassessment method
#'
#' Cheung's (2013) formulae for the Bayesian continual reassessment method (CRM): the smallest number of patients with which the
#' trial picks the right dose with the average probability asked for. The average is over the scenarios in which each dose in turn is
#' the maximum tolerated dose (MTD), the odds of toxicity rising by the same ratio from dose to dose.
#'
#' The formula starts from an ideal trial in which every patient's outcome is known at every dose (its size is `benchmark_n`) and
#' corrects it by a regression fitted to simulated CRM trials with a target of 10% to 30%, 4 to 8 doses, odds ratios of 1.25 to 2.5 and
#' 20 to 40 patients. Outside that range `notes` says so. The author's advice is to treat the result as a starting point and to
#' simulate the design ([calc_dose_finding_crm()]).
#'
#' @param target Target probability of a dose-limiting toxicity at the MTD (0,1)
#' @param n_doses Number of doses (3 to 12)
#' @param odds_ratio Ratio of the odds of toxicity of one dose to those of the dose below (> 1): how far apart the doses are
#' @param accuracy Average probability of choosing the MTD wanted (between `1 / n_doses` and 1)
#' @return list(n, benchmark_n, tox_below, tox_above, notes, inputs): the number of patients, that of the ideal trial, and the toxicity
#'   probabilities of the doses just below and just above the MTD that the odds ratio means
#' @references Cheung YK. Sample size formulae for the Bayesian continual reassessment method. Clin Trials. 2013;10(6):852-861.
#'   doi:10.1177/1740774513497294 (PMC3843987)
#' @examples
#' calc_dose_finding_n(target = 0.25, n_doses = 5, odds_ratio = 1.8, accuracy = 0.6)   # Cheung's example: 32 patients
#' @export
calc_dose_finding_n <- function(target = 0.25, n_doses = 5, odds_ratio = 1.8, accuracy = 0.6) {
  .validate_unit_interval(target, "target")
  .df_check_whole(n_doses, "n_doses", 3, 12)
  if (!is.numeric(odds_ratio) || length(odds_ratio) != 1 || is.na(odds_ratio) || odds_ratio <= 1 || odds_ratio > 20) {
    stop("odds_ratio must be greater than 1 and at most 20.")
  }
  .validate_unit_interval(accuracy, "accuracy")
  if (accuracy <= 1 / n_doses) {
    stop(sprintf("accuracy must be more than %.0f%%, the chance of picking the right one of %d doses blindly.", 100 / n_doses, n_doses))
  }
  K <- n_doses
  R <- odds_ratio
  below <- target / (target + R * (1 - target))
  above <- R * target / (1 - target + R * target)
  s_below <- sqrt(target * (1 - target) + below * (1 - below) + 2 * below * (1 - target))
  s_above <- sqrt(target * (1 - target) + above * (1 - above) + 2 * target * (1 - above))
  delta <- function(n) ((target - below + 0.5 / n) / s_below + (above - target - 0.5 / n) / s_above) / 2
  bench <- function(n) 1 / K + (1 - 1 / K) * (2 * stats::pnorm(sqrt(n) * delta(n)) - 1)                       # equation 8
  # the smallest whole n whose index reaches `a` fixes the continuity correction; equation 9 then gives n
  size <- function(a) {
    cap <- 10000
    ok <- which(bench(seq_len(cap)) >= a)
    if (!length(ok)) return(Inf)
    (stats::qnorm(1 - K * (1 - a) / (2 * (K - 1))) / delta(ok[1]))^2
  }
  b <- stats::plogis((stats::qlogis(accuracy) - 2.26 + 0.00235 * K^2 + 0.7 * R + 1.903 / R) / 0.854)             # equation 12
  n <- size(b)
  if (!is.finite(n)) stop("More than 10,000 patients would be needed: ask for a lower accuracy or place the doses further apart.")
  out <- c(if (target < 0.1 - 1e-9 || target > 0.3 + 1e-9) "a target outside 10% to 30%",
           if (K < 4 || K > 8) "fewer than 4 or more than 8 doses",
           if (R < 1.25 || R > 2.5) "an odds ratio outside 1.25 to 2.5",
           if (n > 40) "more than 40 patients")
  new_ss_result(list(
    n = ceiling(n - 1e-9), benchmark_n = ceiling(size(accuracy) - 1e-9), tox_below = below, tox_above = above,
    notes = if (length(out)) sprintf("The formula was not fitted for %s: check this size by simulating the design.", paste(out, collapse = ", or ")),
    inputs = list(target = target, n_doses = n_doses, odds_ratio = odds_ratio, accuracy = accuracy)
  ))
}

# Cheung's equation 2: the model's toxicity probability at each dose (the "skeleton"), from the dose thought to be the MTD and the
# half-width of the indifference interval. Equals dfcrm::getprior().
.crm_skeleton <- function(target, n_doses, prior_mtd, halfwidth) {
  target^((log(target + halfwidth) / log(target - halfwidth))^(seq_len(n_doses) - prior_mtd))
}

# Posterior mean of beta for each row of (patients, toxicities) per dose, and the dose whose modelled toxicity is nearest the target.
# The likelihood depends on the data only through these counts. Trapezium rule on a fine grid (the integrand is smooth and
# vanishes at both ends); equal rows are worked out once.
.crm_model <- function(skeleton, target, prior_var = 1.34) {
  b <- seq(-7, 7, length.out = 281)
  p <- outer(log(skeleton), exp(b))                          # log p(dose) at each beta
  list(skeleton = skeleton, target = target, b = b, lp = p, lq = pmax(log(-expm1(p)), -1e4), prior = -b^2 / (2 * prior_var),
       code = sqrt(c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79, 83, 89)))
}
.crm_decide <- function(model, n, y) {
  key <- drop(cbind(n, y) %*% model$code[seq_len(2 * ncol(n))])          # one number per row: square roots of primes, so rows with different counts do not collide
  u <- !duplicated(key)
  ll <- y[u, , drop = FALSE] %*% model$lp + (n - y)[u, , drop = FALSE] %*% model$lq + rep(model$prior, each = sum(u))
  w <- exp(ll - ll[cbind(seq_len(nrow(ll)), max.col(ll, ties.method = "first"))])
  est <- drop(w %*% model$b) / rowSums(w)
  fit <- exp(outer(exp(est), log(model$skeleton)))
  best <- max.col(-abs(fit - model$target), ties.method = "first")
  m <- match(key, key[u])
  list(beta = est[m], dose = best[m])
}

#' Operating characteristics of a continual reassessment method (CRM) trial, by simulation
#'
#' Simulates phase I trials run with the Bayesian CRM when the true chance of a dose-limiting toxicity (DLT) at each dose is `p_tox`:
#' how often each dose is chosen as the maximum tolerated dose (MTD), how many patients are treated at it and how many have a DLT.
#'
#' The model is \eqn{p_k = d_k^{\exp(\beta)}} with a normal prior for \eqn{\beta} (mean 0, variance 1.34). The \eqn{d_k} are set from
#' `prior_mtd` and `halfwidth` (Cheung 2013, equation 2). After each cohort the next one is given the dose whose estimated toxicity
#' is nearest the target; with `restrict = TRUE` no untried dose is skipped, and the dose is not raised straight after a cohort whose
#' share of DLTs reached the target. All `n` patients are always treated: there is no rule that stops the trial when even the lowest
#' dose is too toxic, which a protocol should add.
#'
#' @param p_tox True probability of a DLT at each dose, from the lowest dose up (2 to 12 doses, not decreasing)
#' @param target Target probability of a DLT at the MTD (0,1)
#' @param n Number of patients (a multiple of `cohort`, up to 200)
#' @param cohort Patients treated before the dose is reconsidered
#' @param start Dose level given to the first cohort
#' @param prior_mtd Dose level thought to be the MTD before the trial (default: the middle one)
#' @param halfwidth Half-width of the indifference interval: the trial homes in on a dose with a toxicity within `target` plus or minus
#'   this (default: a quarter of the target)
#' @param restrict Do not skip doses, and do not escalate straight after a cohort with too many DLTs
#' @param n_sims Number of simulated trials
#' @param seed Random seed
#' @return list(doses, mtd, p_correct, p_above, mean_dlt, overdosed, prob_untried, mc_error, notes, inputs): `doses` is a data frame with one row per
#'   dose (`p_tox`, `skeleton`, `selected`, `patients`, `dlts`); `mtd` the true MTD (the dose nearest the target); `p_correct` the
#'   proportion of trials that choose it and `p_above` a higher dose; `mean_dlt` the average number of DLTs in a trial; `overdosed` the
#'   average share of patients treated above the true MTD; `prob_untried` the proportion of trials whose chosen dose no patient had received;
#'   `mc_error` the standard error of `p_correct` from the number of simulated trials
#' @references Cheung YK. Sample size formulae for the Bayesian continual reassessment method. Clin Trials. 2013;10(6):852-861.
#'   doi:10.1177/1740774513497294 (PMC3843987). O'Quigley J, Pepe M, Fisher L. Continual reassessment method: a practical design for
#'   phase 1 clinical trials in cancer. Biometrics. 1990;46(1):33-48.
#' @examples
#' calc_dose_finding_crm(p_tox = c(0.05, 0.12, 0.25, 0.40, 0.55), target = 0.25, n = 30, n_sims = 500)
#' @export
calc_dose_finding_crm <- function(p_tox, target = 0.25, n = 30, cohort = 1, start = 1, prior_mtd = NULL, halfwidth = target / 4,
                                  restrict = TRUE, n_sims = 2000, seed = 1) {
  .df_check_tox(p_tox)
  .validate_unit_interval(target, "target")
  K <- length(p_tox)
  if (is.null(prior_mtd)) prior_mtd <- ceiling(K / 2)
  .df_check_whole(n, "n", 2, 200)
  .df_check_whole(cohort, "cohort", 1, 10)
  if (n %% cohort != 0 || n <= cohort) stop("n must be a multiple of the cohort size, with at least two cohorts.")
  .df_check_whole(start, "start", 1, K)
  .df_check_whole(prior_mtd, "prior_mtd", 1, K)
  if (!is.numeric(halfwidth) || length(halfwidth) != 1 || is.na(halfwidth) || halfwidth <= 0 || halfwidth >= min(target, 1 - target)) {
    stop("halfwidth must be more than 0 and less than both the target and 1 minus the target.")
  }
  .df_check_whole(n_sims, "n_sims", 100, 20000)
  model <- .crm_model(.crm_skeleton(target, K, prior_mtd, halfwidth), target)
  sim <- .rand_with_seed(seed, {
    N <- Y <- matrix(0, n_sims, K)
    at <- rep(start, n_sims)
    rows <- seq_len(n_sims)
    for (m in seq_len(n / cohort)) {
      if (m > 1) {
        want <- .crm_decide(model, N, Y)$dose
        at <- if (restrict) pmin(want, ifelse(tox / cohort >= target, at, at + 1)) else want
      }
      tox <- stats::rbinom(n_sims, cohort, p_tox[at])
      i <- cbind(rows, at)
      N[i] <- N[i] + cohort
      Y[i] <- Y[i] + tox
    }
    list(N = N, Y = Y, mtd = .crm_decide(model, N, Y)$dose)
  })
  true <- which.min(abs(p_tox - target))
  sel <- tabulate(sim$mtd, K) / n_sims
  p_correct <- sel[true]
  new_ss_result(list(
    doses = data.frame(dose = seq_len(K), p_tox = p_tox, skeleton = model$skeleton, selected = sel, patients = colMeans(sim$N), dlts = colMeans(sim$Y)),
    mtd = true, p_correct = p_correct, p_above = sum(sel[seq_len(K) > true]), mean_dlt = sum(colMeans(sim$Y)),
    overdosed = sum(colMeans(sim$N)[seq_len(K) > true]) / n,
    prob_untried = mean(sim$N[cbind(seq_len(n_sims), sim$mtd)] == 0),
    mc_error = sqrt(p_correct * (1 - p_correct) / n_sims),
    notes = .df_target_note(p_tox, target),
    inputs = list(p_tox = p_tox, target = target, n = n, cohort = cohort, start = start, prior_mtd = prior_mtd, halfwidth = halfwidth,
                  restrict = restrict, n_sims = n_sims, seed = seed)
  ))
}

# No dose is near the target: "the right dose" then means the least wrong one
.df_target_note <- function(p_tox, target) {
  if (p_tox[1] > target * 1.5) {
    "Even the lowest dose is well above the target: a good design should usually recommend none of these doses."
  } else if (max(p_tox) < target / 1.5) {
    "Even the highest dose is well below the target: the maximum tolerated dose is not among these doses."
  }
}

#' Operating characteristics of the 3+3 phase I design, computed exactly
#'
#' For the chances of a dose-limiting toxicity (DLT) in `p_tox`: how often the 3+3 design chooses each dose as the maximum tolerated dose
#' (MTD), and how many patients it treats. Exact probabilities, no simulation.
#'
#' Three patients start at the lowest dose. None with a DLT: go up. One: treat three more at the same dose, and go up if none of them has
#' a DLT. Otherwise the dose is too toxic and a lower dose is the MTD. With `confirm = TRUE` (the usual requirement) six patients must have been treated
#' at the MTD with at most one DLT: three more are added where only three were treated, and the dose goes down again if two or more of
#' the six have a DLT. With `confirm = FALSE` the dose below the one that was too toxic is the MTD as it stands.
#'
#' @param p_tox True probability of a DLT at each dose, from the lowest dose up (2 to 12 doses, not decreasing)
#' @param target Target probability of a DLT, used only to say which dose is the true MTD (the 3+3 design has no target)
#' @param confirm Require six patients at the MTD
#' @return list(expected_n, n_max, n_90, doses, p_none, mtd, p_correct, p_above, mean_dlt, overdosed, notes, inputs): `expected_n` the average
#'   number of patients, `n_max` the most possible, `n_90` the number not exceeded in 90% of trials; `doses` a data frame with one row per
#'   dose (`p_tox`, `selected`, `patients`, `dlts`); `p_none` the chance that even the lowest dose is found too toxic; the rest as in
#'   [calc_dose_finding_crm()]
#' @references Lin Y, Shih WJ. Statistical properties of the traditional algorithm-based designs for phase I cancer clinical trials.
#'   Biostatistics. 2001;2(2):203-215. doi:10.1093/biostatistics/2.2.203. Chiuzan C, Garrett-Mayer E, Yeatts SD. A likelihood-based
#'   approach for computing the operating characteristics of the 3+3 phase I clinical trial design with extensions to other A+B
#'   designs. Clin Trials. 2015;12(1):24-33. doi:10.1177/1740774514555585 (PMC4344878)
#' @examples
#' calc_dose_finding_3plus3(p_tox = c(0.05, 0.12, 0.25, 0.40, 0.55), target = 0.25)
#' @export
calc_dose_finding_3plus3 <- function(p_tox, target = 0.25, confirm = TRUE) {
  .df_check_tox(p_tox)
  .validate_unit_interval(target, "target")
  if (!is.logical(confirm) || length(confirm) != 1 || is.na(confirm)) stop("confirm must be TRUE or FALSE.")
  K <- length(p_tox)
  q <- 1 - p_tox
  up3 <- q^3                                    # none of 3: escalate after 3 patients
  up6 <- 3 * p_tox * q^2 * q^3                   # 1 of 3, then none of 3: escalate after 6
  stop6 <- 3 * p_tox * q^2 * (1 - q^3)           # 1 of 3, then some of 3: too toxic after 6
  stop3 <- 1 - up3 - up6 - stop6                 # 2 or 3 of 3: too toxic after 3
  ok6 <- q^3 + 3 * p_tox * q^2                   # three more after none of 3: at most 1 of 6
  # Every course of the trial is: stop at dose j (K + 1: never), then MTD = m (0: none). Given these the doses are independent, each
  # with 3 or 6 patients; `a` and `b` hold the probabilities of 3 and of 6 patients at each dose along the course.
  pmf <- numeric(6 * K + 1)
  sel <- numeric(K + 1)
  pat <- numeric(K)
  for (j in seq_len(K + 1)) for (m in if (confirm) 0:(j - 1) else j - 1) {
    a <- up3
    b <- up6
    if (confirm) {
      if (m >= 1) { b[m] <- up6[m] + up3[m] * ok6[m]; a[m] <- 0 }
      back <- seq_len(K) > m & seq_len(K) < j                # came back to these doses, and they failed
      b[back] <- up3[back] * (1 - ok6[back])
      a[back] <- 0
    }
    if (j <= K) { a[j] <- stop3[j]; b[j] <- stop6[j] }
    used <- seq_len(min(j, K))
    pr <- prod((a + b)[used])
    if (pr <= 0) next
    sel[m + 1] <- sel[m + 1] + pr
    pat[used] <- pat[used] + pr * ((3 * a + 6 * b) / (a + b))[used]
    course <- 1
    for (i in used) course <- c(course * a[i], 0, 0, 0) + c(0, 0, 0, course * b[i])        # position = patients beyond 3 per dose
    at <- 3 * length(used) + (seq_along(course) - 1)
    pmf[at + 1] <- pmf[at + 1] + course
  }
  true <- which.min(abs(p_tox - target))
  above <- seq_len(K) > true
  new_ss_result(list(
    expected_n = sum(pat), n_max = 6 * K, n_90 = which(cumsum(pmf) >= 0.9 - 1e-12)[1] - 1,
    doses = data.frame(dose = seq_len(K), p_tox = p_tox, selected = sel[-1], patients = pat, dlts = pat * p_tox),
    p_none = sel[1], mtd = true, p_correct = sel[true + 1], p_above = sum(sel[-1][above]), mean_dlt = sum(pat * p_tox),
    overdosed = sum(pat[above]) / sum(pat), notes = .df_target_note(p_tox, target),
    inputs = list(p_tox = p_tox, target = target, confirm = confirm)
  ))
}
