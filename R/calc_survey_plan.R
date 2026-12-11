# Survey sampling plan: a multistage (two-stage) cluster survey planned in one place (owner's design, 9 Dec 2026), from the sample
# size to the clusters, the people to take in each and the households to visit. Each step reuses a calculation the app already has,
# so the plan cannot disagree with the single calculators:
#
#   1   primary sample size, as if by simple random sampling: n0 = z^2 p (1 - p) / d^2 for a proportion, z^2 sd^2 / d^2 for a mean
#       (the formulas of calc_proportion_precision() and calc_means_single_precision(); the same checks on the precision asked for);
#   1a  design effect DEFF = 1 + ((CV^2 + 1) m - 1) rho (Kish 1965; with CV = 0 the equal-take form 1 + (m - 1) rho, as in
#       calc_cluster_deff() and calc_cluster_deff_variable()), where m is the number of people analyzed per cluster. rho can be given,
#       or derived from a design effect reported by an earlier survey with its own take m_ref: rho = (DEFF_ref - 1) / (m_ref - 1).
#       A design effect can also be assumed directly (1.5 or 2 when nothing is known); it then holds only for a take close to the
#       one it came from, and the result says so;
#   2   n0 x DEFF, then the finite population correction n = n' / (1 + (n' - 1) / N) when the size N of the (sub)population is known,
#       rounded up; clusters k = ceiling(n / m); people analyzed k m; people to select per cluster m / (1 - non-response), rounded
#       up (the convention of calc_cluster_survey_binary()). The precision the rounded design reaches is worked back from k m;
#   3   the clusters, from a list with their sizes: PPS systematic (calc_survey_select_pps(): certainty clusters taken with
#       probability 1) with the same take in every cluster, which makes every person's selection probability k m / M (self-weighting,
#       Bennett et al. 1991), or an equal-probability (simple random or systematic) selection with the same take (weights differ by
#       cluster size) or a take proportional to size (self-weighting again), or clusters chosen by hand (no selection probability:
#       reported as a non-probability step);
#   4   households to visit in each cluster: people to select / (eligible people per household, or the share of households with an
#       eligible person when one person per household is interviewed) / (1 - household non-response), rounded up; with the number of
#       households in each selected cluster, a systematic sample of them (interval and random start, as calc_survey_select_systematic()).
#       Choosing the person inside a household (all eligible, Kish grid, youngest man / oldest woman, last or next birthday) is a field
#       procedure: the plan records the rule and its source.
#
# Verification: step 1-2 against calc_cluster_survey_binary() (epiR::epi.ssclus2estb()) and calc_cluster_deff(), and the WHO EPI
# 30 x 7 design (p = 0.5, d = 0.1, DEFF = 2: 192 children, 30 clusters of 7); step 3 by its defining properties (self-weighting where
# it should be, Horvitz-Thompson totals equal to the list total); step 4 by its arithmetic (tests/testthat/test-calc_survey_plan.R).

.splan_whole <- function(x, label, min = 1) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || !is.finite(x) || x < min || x != round(x)) {
    stop(sprintf("%s must be a whole number of at least %d.", label, as.integer(min)), call. = FALSE)
  }
  x
}
.splan_has <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))
.splan_number <- function(x, label, lower = 0, lower_open = TRUE, upper = Inf, upper_open = TRUE) {
  ok <- is.numeric(x) && length(x) == 1 && !is.na(x) && is.finite(x) &&
    (if (lower_open) x > lower else x >= lower) && (if (upper_open) x < upper else x <= upper)
  if (!ok) stop(sprintf("%s is outside its allowed range.", label), call. = FALSE)
  x
}

#' Survey sampling plan, steps 1 to 2: sample size, design effect and number of clusters
#'
#' Plans a two-stage cluster survey that estimates a proportion (or a mean): the sample size a simple random sample would need, the
#' design effect of taking `m` people in each cluster, the finite population correction for a known (sub)population, the number of
#' clusters, the people to select in each cluster to allow for non-response, and the precision the rounded design reaches. Optionally,
#' the households to visit in each cluster.
#'
#' Give the design effect one of three ways: the intracluster correlation `icc` (with `cv`, the coefficient of variation of the take
#' per cluster, when it differs between clusters); a design effect `deff` reported by an earlier survey together with that survey's
#' take per cluster `deff_m` (the ICC is worked out from them and the design effect recalculated for `m`); or a design effect `deff`
#' alone, assumed (1.5 or 2 are common when nothing is known; no source for these values was checked), which holds only for a take
#' close to the one it came from.
#'
#' @param indicator "proportion" (default) or "mean".
#' @param p Expected proportion in the (sub)population surveyed, (0, 1); for `indicator = "proportion"`.
#' @param mean,sd Expected mean (not 0) and standard deviation (> 0); for `indicator = "mean"`.
#' @param d Desired precision: the half-width of the confidence interval, absolute (on the scale of `p` or `mean`) or, with
#'   `error = "relative"`, as a fraction of `p` or `mean`.
#' @param error "absolute" (default) or "relative".
#' @param conf_level Confidence level, (0, 1).
#' @param m People analyzed per cluster (whole number >= 1).
#' @param icc Intracluster correlation (ICC, rho), \[0, 1).
#' @param cv Coefficient of variation (SD / mean) of the number of people analyzed per cluster, >= 0; 0 (default) when every cluster
#'   gives the same number, as in a PPS selection with a fixed take.
#' @param deff A design effect (>= 1): from an earlier survey when `deff_m` is given, otherwise assumed as it is.
#' @param deff_m The number of people per cluster of the survey that reported `deff` (> 1).
#' @param N Optional size of the population (or subpopulation) surveyed, for the finite population correction; NULL = large.
#' @param nonresponse Expected fraction of the people selected who are not analyzable (absent, refusal), \[0, 1).
#' @param per_household For the households to visit: NULL (default, not worked out), "all" (every eligible person in a household is
#'   interviewed) or "one" (one eligible person per household).
#' @param eligible_per_household With `per_household = "all"`: average number of eligible people per household (> 0).
#' @param households_with_eligible With `per_household = "one"`: share of households with at least one eligible person, (0, 1].
#' @param household_nonresponse Expected share of households not reached or refusing, \[0, 1).
#' @return A named list of class `ss_result` with `clusters` (clusters to select), `n_analyzed` (= `clusters` x `m`), `per_cluster`
#'   (people to select per cluster), `n_select` (`clusters` x `per_cluster`), `households_per_cluster` (when `per_household` is
#'   given), then the steps: `n_srs` (step 1, rounded up), `n_srs_exact`, `deff`, `icc` (NA when the design effect was assumed),
#'   `deff_route`, `n_deff` (n_srs_exact x deff, unrounded), `n_required` (after the finite population correction, rounded up),
#'   `d_absolute`, `d_achieved` and `epsilon_achieved` (the precision of the rounded design), `z`, `notes` (warnings) and `inputs`.
#' @examples
#' # WHO EPI 30 x 7 survey: coverage 50% +/- 10 points, design effect 2 assumed, 7 children per cluster
#' calc_survey_plan_size(p = 0.5, d = 0.1, m = 7, deff = 2)
#' # Prevalence 30% +/- 5 points among women 15-49 (12,000 in the district),
#' # 15 women per cluster, ICC 0.05, 10% non-response,
#' # all eligible women in a household interviewed (1.2 per household on average)
#' calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, N = 12000, nonresponse = 0.1,
#'                       per_household = "all", eligible_per_household = 1.2)
#' @export
calc_survey_plan_size <- function(indicator = c("proportion", "mean"), p = NULL, mean = NULL, sd = NULL, d,
                                  error = c("absolute", "relative"), conf_level = 0.95, m,
                                  icc = NULL, cv = 0, deff = NULL, deff_m = NULL, N = NULL, nonresponse = 0,
                                  per_household = NULL, eligible_per_household = NULL, households_with_eligible = 1,
                                  household_nonresponse = 0) {
  indicator <- match.arg(indicator)
  error <- match.arg(error)
  .validate_unit_interval(conf_level, "conf_level")
  .splan_whole(m, "The number of people analyzed per cluster (m)")
  if (!is.null(N)) .validate_population(N)
  .validate_nonresponse(nonresponse)
  if (!is.numeric(d) || length(d) != 1 || is.na(d) || d <= 0) stop("d must be a single positive number.", call. = FALSE)

  # step 1: as if by simple random sampling (the single-proportion / single-mean formulas and checks)
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  if (indicator == "proportion") {
    if (is.null(p)) stop("Give the expected proportion p.", call. = FALSE)
    .validate_unit_interval(p, "p")
    if (error == "absolute" && d >= 1) stop("d must be a single number strictly between 0 and 1.", call. = FALSE)
    chk <- .precision_checks_proportion(p, d, error, "p")
    unit_var <- p * (1 - p)
    estimate <- p
  } else {
    if (is.null(mean) || is.null(sd)) stop("Give the expected mean and standard deviation.", call. = FALSE)
    .validate_number(mean, "mean")
    if (isTRUE(all.equal(mean, 0))) stop("mean must not be zero.", call. = FALSE)
    .validate_positive(sd, "sd")
    chk <- .precision_checks_mean(mean, d, error)
    unit_var <- sd^2
    estimate <- mean
  }
  n0 <- z^2 * unit_var / chk$d^2
  notes <- chk$notes

  # step 1a: the design effect for this take
  if (!is.numeric(cv) || length(cv) != 1 || is.na(cv) || cv < 0) stop("cv must be a single number >= 0.", call. = FALSE)
  if (!is.null(icc) && !is.null(deff)) stop("Give either the ICC or a design effect, not both.", call. = FALSE)
  if (!is.null(icc)) {
    if (!is.numeric(icc) || length(icc) != 1 || is.na(icc) || icc < 0 || icc >= 1) stop("icc must be a single number in [0, 1).", call. = FALSE)
    route <- "icc"
    rho <- icc
  } else if (!is.null(deff)) {
    if (!is.numeric(deff) || length(deff) != 1 || is.na(deff) || !is.finite(deff) || deff < 1) {
      stop("The design effect must be a single number of at least 1.", call. = FALSE)
    }
    if (!is.null(deff_m)) {
      if (!is.numeric(deff_m) || length(deff_m) != 1 || is.na(deff_m) || deff_m <= 1) {
        stop("The reference survey's number of people per cluster must be more than 1.", call. = FALSE)
      }
      route <- "reference"
      rho <- (deff - 1) / (deff_m - 1)
      if (rho >= 1) stop("That design effect and number per cluster give an ICC of 1 or more; check the reference survey's figures.", call. = FALSE)
    } else {
      route <- "assumed"
      rho <- NA_real_
    }
  } else {
    stop("Give the ICC, or a design effect (with the reference survey's number of people per cluster if it came from one).", call. = FALSE)
  }
  deff_plan <- if (route == "assumed") deff else 1 + ((cv^2 + 1) * m - 1) * rho
  if (route == "assumed") {
    notes <- c(notes, sprintf(paste("The design effect %s is assumed: it holds only for a number per cluster close to the one it came from.",
                                    "With the ICC, or the design effect and number per cluster of an earlier survey, it is recalculated for %d per cluster."),
                              .prec_fmt(deff), as.integer(m)))
  }

  # step 2: inflate, correct for a finite population, round to whole clusters
  n_deff <- n0 * deff_plan
  n_fpc <- if (is.null(N)) n_deff else n_deff / (1 + (n_deff - 1) / N)
  n_required <- .ceil_tol(n_fpc)
  if (!is.null(N) && n_required > N) stop("The sample size is larger than the population; check N and the precision.", call. = FALSE)
  clusters <- .ceil_tol(n_required / m)
  n_analyzed <- clusters * m
  per_cluster <- .inflate_nonresponse(m, nonresponse)
  n_select <- clusters * per_cluster
  if (!is.null(N) && n_analyzed >= N) stop("The clusters hold the whole population; take fewer people per cluster or check N.", call. = FALSE)
  if (clusters < 20) {
    notes <- c(notes, sprintf(paste("Only %d clusters: a design-based confidence interval from so few clusters is unstable;",
                                    "20 to 30 or more clusters, with fewer people in each, are usual."), as.integer(clusters)))
  }

  # the precision the rounded design reaches: invert the finite population correction, then the formula of step 1
  n_eq <- if (is.null(N)) n_analyzed else n_analyzed * (N - 1) / (N - n_analyzed)
  d_achieved <- z * sqrt(unit_var * deff_plan / n_eq)

  out <- list(clusters = clusters, n_analyzed = n_analyzed, per_cluster = per_cluster, n_select = n_select)

  # households to visit per cluster
  if (!is.null(per_household)) {
    per_household <- match.arg(per_household, c("all", "one"))
    .validate_nonresponse(household_nonresponse)
    yield <- if (per_household == "all") {
      if (is.null(eligible_per_household)) stop("Give the average number of eligible people per household.", call. = FALSE)
      .validate_positive(eligible_per_household, "eligible_per_household")
      eligible_per_household
    } else {
      .splan_number(households_with_eligible, "The share of households with an eligible person", 0, TRUE, 1, FALSE)
    }
    out$households_per_cluster <- .ceil_tol(per_cluster / yield / (1 - household_nonresponse))
  }

  new_ss_result(c(out, list(
    n_srs = .ceil_tol(n0), n_srs_exact = n0, deff = deff_plan, icc = rho, deff_route = route,
    n_deff = n_deff, n_required = n_required,
    d_absolute = chk$d, d_achieved = d_achieved, epsilon_achieved = d_achieved / abs(estimate), z = z,
    notes = notes,
    inputs = list(indicator = indicator, p = p, mean = mean, sd = sd, d = d, error = error, conf_level = conf_level, m = m,
                  icc = icc, cv = cv, deff = deff, deff_m = deff_m, N = N, nonresponse = nonresponse,
                  per_household = per_household, eligible_per_household = eligible_per_household,
                  households_with_eligible = households_with_eligible, household_nonresponse = household_nonresponse)
  )))
}

# Largest-remainder rounding of `total` into parts proportional to `w`, each at least 1.
.splan_apportion <- function(total, w) {
  raw <- total * w / sum(w)
  out <- pmax(1, floor(raw))
  left <- total - sum(out)
  if (left > 0) {
    ord <- order(raw - floor(raw), decreasing = TRUE)
    out[ord[seq_len(left)]] <- out[ord[seq_len(left)]] + 1
  } else if (left < 0) {
    while (left < 0) {                       # take back from the parts most above their share, never below 1
      can <- which(out > 1)
      i <- can[which.min(raw[can] - out[can])]
      out[i] <- out[i] - 1
      left <- left + 1
    }
  }
  out
}

#' Survey sampling plan, steps 3 and 4: select the clusters, the people to take in each, and the households to visit
#'
#' Selects `n_clusters` clusters from a list with their sizes (populations), sets how many people are analyzed and selected in each,
#' and gives every person's selection probability and design weight. Optionally works out the households to visit in each cluster and,
#' when the number of households in each cluster is known, which ones (a systematic sample: interval and random start).
#'
#' Methods: `"pps"` selects the clusters with probability proportional to size (systematic, Madow; clusters at least as large as the
#' interval are taken with certainty) and takes the same number `m` in each, so every person has the same chance k m / M
#' (self-weighting) apart from certainty clusters. `"srs"` and `"systematic"` select clusters with equal probability; with
#' `allocation = "equal"` the take is `m` in each (weights then differ with cluster size), with `allocation = "proportional"` the
#' k m people are shared in proportion to size (self-weighting). `"manual"` uses the clusters given in `chosen`: their selection
#' probabilities are unknown, so no weights are given and the plan records a non-probability step.
#'
#' The size of a cluster is used as its number of people when the within-cluster probability is worked out; if the sizes count the
#' whole population and the survey a subpopulation, the probabilities are right as long as the subpopulation is the same share of
#' every cluster.
#'
#' @param sizes Sizes (populations) of the clusters in the list, in list order (positive numbers, at least two).
#' @param labels Optional cluster names, one per cluster.
#' @param n_clusters Number of clusters to select.
#' @param m People analyzed per cluster (with `allocation = "proportional"`, the average).
#' @param method "pps" (default), "srs", "systematic" or "manual".
#' @param seed Whole-number seed: the same seed and settings give the same selection.
#' @param allocation For "srs", "systematic" and "manual": "equal" (default) or "proportional".
#' @param chosen For "manual": the clusters chosen, as positions in the list or as names.
#' @param nonresponse Expected fraction of the people selected who are not analyzable, \[0, 1).
#' @param per_household,eligible_per_household,households_with_eligible,household_nonresponse As in [calc_survey_plan_size()]: the
#'   households to visit in each cluster (NULL `per_household` = not worked out).
#' @param households Optional number of households in each cluster of the list (one per cluster, in list order), for a systematic
#'   sample of households in each selected cluster.
#' @return A named list of class `ss_result` with `method`, `n_clusters`, `n_analyzed`, `n_select`, `n_certainty`, `self_weighting`,
#'   `probability_sample`, `interval` and `random_start` (PPS and systematic), `seed`, `notes` and `inputs`; attribute `"clusters"`: a
#'   data frame of the selected clusters (`position`, `cluster`, `size`, `certainty`, `cluster_probability`, `m`, `select`,
#'   `person_probability`, `design_weight`, and `households_to_visit`, `households`, `household_interval`, `household_start` when
#'   asked); attribute `"households"`: the household numbers to visit in each cluster (when `households` is given).
#' @examples
#' villages <- c(1200, 300, 5000, 800, 950, 400, 2500, 60, 700, 1500, 880, 1750)
#' r <- calc_survey_plan_clusters(villages, labels = paste("Village", 1:12), n_clusters = 4, m = 10,
#'                                seed = 2026, nonresponse = 0.1)
#' attr(r, "clusters")
#' @export
calc_survey_plan_clusters <- function(sizes, labels = NULL, n_clusters, m, method = c("pps", "srs", "systematic", "manual"), seed,
                                      allocation = c("equal", "proportional"), chosen = NULL, nonresponse = 0,
                                      per_household = NULL, eligible_per_household = NULL, households_with_eligible = 1,
                                      household_nonresponse = 0, households = NULL) {
  method <- match.arg(method)
  allocation <- match.arg(allocation)
  if (!is.numeric(sizes) || length(sizes) < 2 || anyNA(sizes) || any(!is.finite(sizes)) || any(sizes <= 0)) {
    stop("Give at least two clusters, each with a positive size.", call. = FALSE)
  }
  K <- length(sizes)
  lab <- .survey_labels(labels, K)
  .splan_whole(m, "The number of people analyzed per cluster (m)")
  .validate_nonresponse(nonresponse)
  if (!is.null(households) && (!is.numeric(households) || length(households) != K || anyNA(households) || any(households < 1) ||
                                 any(households != round(households)))) {
    stop("Give the number of households of every cluster in the list as a whole number (or none).", call. = FALSE)
  }
  notes <- character()
  if (method != "manual") .survey_check_seed(seed)
  if (method == "pps") allocation <- "equal"

  # step 3: the clusters
  if (method == "manual") {
    if (is.null(chosen) || length(chosen) == 0) stop("Choose the clusters to survey.", call. = FALSE)
    pos <- if (is.character(chosen)) match(chosen, lab) else chosen
    if (anyNA(pos) || any(pos < 1 | pos > K | pos != round(pos)) || anyDuplicated(pos)) {
      stop("Each chosen cluster must be in the list, once.", call. = FALSE)
    }
    pos <- sort(as.integer(pos))
    n_clusters <- length(pos)
    p_cl <- rep(NA_real_, length(pos))
    cert <- rep(FALSE, length(pos))
    sel_res <- NULL
    notes <- c(notes, paste("The clusters were chosen by hand, so their selection probabilities are unknown: the sample is not a",
                            "probability sample at this stage, no design weights can be given, and confidence intervals assume the",
                            "chosen clusters are like a random selection."))
  } else {
    .survey_check_n(n_clusters, K, "clusters")
    sel_res <- switch(method,
      pps = calc_survey_select_pps(sizes, n_clusters, seed, lab),
      srs = calc_survey_select_srs(K, n_clusters, seed, lab),
      systematic = calc_survey_select_systematic(K, n_clusters, seed, lab))
    s <- attr(sel_res, "selection")
    pos <- s$position
    p_cl <- s$inclusion_probability
    cert <- if (method == "pps") s$certainty else rep(FALSE, length(pos))
  }
  M <- sizes[pos]

  # people per cluster
  take <- if (allocation == "proportional") .splan_apportion(n_clusters * m, M) else rep(m, length(pos))
  select <- vapply(take, function(t) .inflate_nonresponse(t, nonresponse), numeric(1))
  if (any(select > M)) {
    notes <- c(notes, sprintf("In %d cluster(s) the number to select is more than its size: everyone there is taken, and the size may be wrong.",
                              sum(select > M)))
    select <- pmin(select, M)
  }
  p_person <- p_cl * select / M
  w <- 1 / p_person
  # self-weighting by design: PPS with the same take and no certainty cluster, or a take proportional to size (up to rounding)
  self_w <- method != "manual" && !any(cert) && !any(select >= M) && (method == "pps" || allocation == "proportional")
  if (self_w && allocation == "proportional" && !isTRUE(all.equal(min(p_person), max(p_person), tolerance = 1e-9))) {
    notes <- c(notes, paste("The numbers per cluster are rounded to whole people, so the selection probabilities differ slightly between",
                            "clusters; use the design weights for exact estimates."))
  }
  if (method == "pps" && any(cert)) {
    notes <- c(notes, sprintf(paste("%d cluster(s) are so large that they are taken with certainty; their people have a different chance of",
                                    "selection, so use the design weights in the analysis."), sum(cert)))
  }
  if (method %in% c("srs", "systematic") && allocation == "equal" && !self_w) {
    notes <- c(notes, paste("Clusters chosen with equal probability and the same number taken in each: people in large clusters have a smaller",
                            "chance of selection, so the analysis needs the design weights (or take a number proportional to size)."))
  }

  tab <- data.frame(position = pos, cluster = lab[pos], size = M, certainty = cert, cluster_probability = p_cl,
                    m = take, select = select, person_probability = p_person, design_weight = w, stringsAsFactors = FALSE)

  # step 4: households
  hh_lists <- NULL
  if (!is.null(per_household)) {
    per_household <- match.arg(per_household, c("all", "one"))
    .validate_nonresponse(household_nonresponse)
    yield <- if (per_household == "all") {
      if (is.null(eligible_per_household)) stop("Give the average number of eligible people per household.", call. = FALSE)
      .validate_positive(eligible_per_household, "eligible_per_household")
      eligible_per_household
    } else {
      .splan_number(households_with_eligible, "The share of households with an eligible person", 0, TRUE, 1, FALSE)
    }
    tab$households_to_visit <- vapply(select, function(s) .ceil_tol(s / yield / (1 - household_nonresponse)), numeric(1))
    if (!is.null(households)) {
      H <- households[pos]
      h <- pmin(tab$households_to_visit, H)
      if (any(tab$households_to_visit > H)) {
        notes <- c(notes, sprintf("%d cluster(s) have fewer households than needed: all their households are visited.", sum(tab$households_to_visit > H)))
      }
      if (missing(seed)) stop("Give a whole-number seed for the households (it is what makes the selection reproducible).", call. = FALSE)
      .survey_check_seed(seed)
      # the first draw is the one the cluster selection used; the household starts take the next ones
      starts01 <- .rand_with_seed(seed, { stats::runif(1); 1 - stats::runif(length(pos)) })
      tab$households <- H
      tab$household_interval <- H / h
      tab$household_start <- starts01 * tab$household_interval
      hh_lists <- do.call(rbind, lapply(seq_along(pos), function(i) {
        num <- pmin(ceiling(round(tab$household_start[i] + (seq_len(h[i]) - 1) * tab$household_interval[i], 9)), H[i])
        data.frame(cluster = tab$cluster[i], household = num, stringsAsFactors = FALSE)
      }))
    }
  }

  res <- new_ss_result(list(
    method = method, n_clusters = n_clusters, n_analyzed = sum(take), n_select = sum(select), n_certainty = sum(cert),
    self_weighting = self_w, probability_sample = method != "manual",
    interval = if (!is.null(sel_res) && !is.null(sel_res$interval)) sel_res$interval else NA_real_,
    random_start = if (!is.null(sel_res) && !is.null(sel_res$random_start)) sel_res$random_start else NA_real_,
    seed = if (missing(seed)) NA else seed,
    notes = notes,
    inputs = list(n_list = K, n_clusters = n_clusters, m = m, method = method, allocation = allocation, nonresponse = nonresponse,
                  per_household = per_household, eligible_per_household = eligible_per_household,
                  households_with_eligible = households_with_eligible, household_nonresponse = household_nonresponse,
                  seed = if (missing(seed)) NA else seed)
  ))
  attr(res, "clusters") <- tab
  attr(res, "households") <- hh_lists
  res
}

# Choosing the person inside a household: the rules the plan offers, each with what the interviewer does and its source.
survey_plan_person_rules <- list(
  all = list(label = "Everyone eligible in the household",
             how = "Interview every eligible person in the household.",
             methods = "All eligible members of each household were interviewed",
             source = NULL, cite = NULL),
  kish = list(label = "One person: Kish grid",
              how = paste("List the eligible people by sex and age on the household form; the selection table printed on that form (one of",
                          "eight versions, assigned to the forms in advance) gives the line of the person to interview. A probability method."),
              methods = "In each household one eligible person was selected with the Kish selection grid",
              source = "Kish L. A procedure for objective respondent selection within the household. J Am Stat Assoc 1949;44(247):380-387. doi:10.1080/01621459.1949.10483314",
              cite = "Kish 1949"),
  ymof = list(label = "One person: youngest man, else oldest woman (YMOF)",
              how = paste("Ask for the youngest eligible man in the household; if there is none, the oldest eligible woman. An age-and-sex rule",
                          "of the kind introduced by Hagan and Collier: quick and not intrusive, and it offsets the usual under-representation",
                          "of young men, but it is not a probability method (people do not all have a known chance of selection)."),
              methods = "In each household one eligible person was selected: the youngest man, or, if there was none, the oldest woman",
              source = paste("Hagan DE, Collier CM. Must respondent selection procedures for telephone surveys be invasive? Public Opin Q",
                             "1983;47(4):547-556. doi:10.1086/268811; reviewed with the other methods in Gaziano C. Comparative analysis of",
                             "within-household respondent selection techniques. Public Opin Q 2005;69(1):124-157. doi:10.1093/poq/nfi006"),
              cite = "Hagan and Collier 1983; Gaziano 2005"),
  last_birthday = list(label = "One person: the one whose birthday was most recent",
                       how = "Interview the eligible person whose birthday was most recent (a quasi-random rule: simple, and close to random when people answer it correctly).",
                       methods = "In each household the eligible person with the most recent birthday was interviewed",
                       source = "Gaziano C. Comparative analysis of within-household respondent selection techniques. Public Opin Q 2005;69(1):124-157. doi:10.1093/poq/nfi006",
                       cite = "Gaziano 2005"),
  next_birthday = list(label = "One person: the one whose birthday comes next",
                       how = "Interview the eligible person whose birthday comes next (a quasi-random rule).",
                       methods = "In each household the eligible person with the next birthday was interviewed",
                       source = "Salmon CT, Nichols JS. The next-birthday method of respondent selection. Public Opin Q 1983;47(2):270-276. doi:10.1086/268785",
                       cite = "Salmon and Nichols 1983"),
  random = list(label = "One person: chosen at random from the list",
                how = "List the eligible people in the household, then choose one at random (a random number, or a table prepared in advance). A probability method.",
                methods = "In each household the eligible members were listed and one was chosen at random",
                source = NULL, cite = NULL)
)

# How the households are chosen inside a cluster.
survey_plan_household_rules <- list(
  systematic = list(label = "Systematic sample from a list of the cluster's households",
                    how = paste("List (or map) the households of each selected cluster, number them, and visit every k-th from the random",
                                "start: the plan gives the interval, the start and the household numbers when the number of households is entered."),
                    methods = "In each selected cluster the households were listed and a systematic sample taken (interval and random start in the plan)."),
  segment = list(label = "Segments: divide the cluster into segments and take one at random",
                 how = paste("Divide the cluster into segments of about the number of households needed, choose one segment at random, and",
                             "visit every household in it (compact segment sampling)."),
                 methods = "Each selected cluster was divided into segments of about the number of households needed; one segment was chosen at random and all its households visited."),
  random_walk = list(label = "Random walk from the centre (EPI method)",
                     how = paste("From the centre of the cluster, choose a direction at random (spin a pen), count the households along it, choose",
                                 "the first at random, then go to the next nearest household until the number is reached. Simple, but not a",
                                 "probability method: households near the centre are more likely to be chosen."),
                     methods = paste("In each selected cluster the households were chosen by the EPI random-walk method (Henderson and Sundaresan 1982):",
                                     "a random direction from the centre, a random first household along it, then the next nearest households.")),
  all = list(label = "Every household in the cluster",
             how = "Visit every household in the selected clusters (a one-stage cluster sample).",
             methods = "All households in the selected clusters were visited.")
)

# The plan as a methods paragraph: one sentence per step, with the numbers and the sources.
survey_plan_methods_text <- function(size, clusters = NULL, household_rule = NULL, person_rule = NULL, p_source = NULL,
                                     population = NULL, strata = NULL, strata_selected = NULL) {
  i <- size$inputs
  pct <- function(x) paste0(format(round(100 * x, 1), nsmall = 0, trim = TRUE), "%")
  est <- if (i$indicator == "proportion") {
    sprintf("an expected proportion of %s%s", pct(i$p), if (.splan_has(p_source)) paste0(" (", p_source, ")") else "")
  } else {
    sprintf("an expected mean of %s (SD %s)%s", format(i$mean), format(i$sd), if (.splan_has(p_source)) paste0(" (", p_source, ")") else "")
  }
  prec <- if (i$error == "relative") sprintf("a relative precision of %s", pct(i$d)) else
    if (i$indicator == "proportion") sprintf("a precision of +/- %s points", format(round(100 * i$d, 2))) else sprintf("a precision of +/- %s", format(i$d))
  deff_txt <- switch(size$deff_route,
    icc = sprintf("a design effect of %s for %d people per cluster (intracluster correlation %s%s)", .prec_fmt(size$deff), as.integer(i$m),
                  format(i$icc), if (i$cv > 0) sprintf(", coefficient of variation of the cluster take %s", format(i$cv)) else ""),
    reference = sprintf("a design effect of %s for %d people per cluster, from an intracluster correlation of %s derived from a reported design effect of %s with %s per cluster",
                        .prec_fmt(size$deff), as.integer(i$m), .prec_fmt(size$icc), format(i$deff), format(i$deff_m)),
    assumed = sprintf("an assumed design effect of %s", format(i$deff)))
  s1 <- sprintf(paste("The sample size was calculated for %s%s, with %s at %s%% confidence: %d participants would be needed by simple random",
                      "sampling (n = z^2 %s / d^2)."),
                est, if (.splan_has(population)) paste0(" in ", population) else "", prec, format(100 * i$conf_level),
                as.integer(size$n_srs), if (i$indicator == "proportion") "p(1 - p)" else "SD^2")
  s2 <- sprintf("Allowing for cluster sampling (Kish 1965) with %s, %s%s participants are required.",
                deff_txt, if (!is.null(i$N)) sprintf("and correcting for a finite population of %s, ", format(i$N, big.mark = ",")) else "",
                format(size$n_required, big.mark = ","))
  s3 <- sprintf(paste("This gives %d clusters of %d participants (%s analyzed)%s."),
                as.integer(size$clusters), as.integer(i$m), format(size$n_analyzed, big.mark = ","),
                if (i$nonresponse > 0) sprintf("; to allow for %s non-response, %d people are selected in each cluster (%s in total)",
                                               pct(i$nonresponse), as.integer(size$per_cluster), format(size$n_select, big.mark = ",")) else "")
  s3b <- sprintf("With this design the expected precision is +/- %s%s.",
                 if (i$indicator == "proportion") paste(format(round(100 * size$d_achieved, 2)), "points") else .prec_fmt(size$d_achieved),
                 sprintf(" (%s relative)", pct(size$epsilon_achieved)))
  out <- c(s1, s2, s3, s3b)
  if (!is.null(strata)) out <- .splan_strata_sentences(strata, deff_txt, prec, p_source, population)
  if (!is.null(clusters) && !is.null(attr(clusters, "by_stratum"))) {
    st4 <- attr(clusters, "strata")
    meth <- switch(clusters$method,
      pps = "with probability proportional to size (systematic, Madow), with the same number of participants in each cluster, so that each stratum's sample is self-weighting",
      srs = "by simple random sampling", systematic = "by systematic sampling")
    if (clusters$method == "pps" && clusters$n_certainty > 0) meth <- paste(meth, "apart from the certainty clusters")
    if (clusters$method != "pps") {
      meth <- paste0(meth, if (identical(attr(clusters, "by_stratum")[[1]]$inputs$allocation, "proportional"))
        ", with the number of participants in each cluster proportional to its size" else ", with the same number of participants in each cluster; design weights correct for the cluster sizes")
    }
    per <- sprintf("%s, %d of %d%s, seed %s", st4$stratum, as.integer(st4$n_clusters), as.integer(st4$n_list),
                   if (clusters$method == "srs") "" else sprintf(" (interval %s, random start %s)", format(round(st4$interval, 1)), format(round(st4$random_start, 1))),
                   st4$seed)
    out <- c(out, sprintf(paste("The clusters of each stratum were selected independently from that stratum's own list %s: %s",
                                "(R, Mersenne-Twister generator; epidemiologysuite). The design weights, which differ between strata, are used",
                                "for estimates of the whole population."),
                          meth, paste(per, collapse = "; ")),
             if (clusters$n_certainty > 0) sprintf("%d cluster(s) were taken with certainty because of their size.", as.integer(clusters$n_certainty)))
  } else if (!is.null(clusters)) {
    ci <- clusters$inputs
    how <- switch(clusters$method,
      pps = sprintf(paste("The %d clusters were selected from a list of %d with probability proportional to size (systematic, Madow; interval %s,",
                          "random start %s%s), with the same number of participants in each, so that the sample is self-weighting%s."),
                    as.integer(clusters$n_clusters), as.integer(ci$n_list), format(round(clusters$interval, 1)), format(round(clusters$random_start, 1)),
                    if (clusters$n_certainty > 0) sprintf("; %d taken with certainty because of their size", as.integer(clusters$n_certainty)) else "",
                    if (clusters$n_certainty > 0) " apart from the certainty clusters" else ""),
      srs = sprintf("The %d clusters were selected from a list of %d by simple random sampling, with %s.", as.integer(clusters$n_clusters),
                    as.integer(ci$n_list), if (ci$allocation == "proportional") "the number of participants in each proportional to its size, so that the sample is self-weighting" else "the same number of participants in each; design weights correct for the cluster sizes"),
      systematic = sprintf("The %d clusters were selected from a list of %d by systematic sampling (interval %s, random start %s), with %s.",
                           as.integer(clusters$n_clusters), as.integer(ci$n_list), format(round(clusters$interval, 2)), format(round(clusters$random_start, 2)),
                           if (ci$allocation == "proportional") "the number of participants in each proportional to its size, so that the sample is self-weighting" else "the same number of participants in each; design weights correct for the cluster sizes"),
      manual = sprintf("The %d clusters were chosen purposively from a list of %d [give the reasons]; this stage is not a probability sample.",
                       as.integer(clusters$n_clusters), as.integer(ci$n_list)))
    if (clusters$method != "manual") how <- paste(how, sprintf("The selection is reproducible from the seed %s (R, Mersenne-Twister generator; epidemiologysuite).", clusters$seed))
    if (identical(strata_selected, "__each__")) strata_selected <- NULL
    if (!is.null(strata) && .splan_has(strata_selected)) how <- paste0("In the ", strata_selected, " stratum: ", tolower(substr(how, 1, 1)), substr(how, 2, nchar(how)),
                                                                  " [Repeat for each stratum from its own list.]")
    if (!is.null(strata) && !.splan_has(strata_selected)) how <- paste(how, "[This selection follows the plan without strata; select the clusters of each stratum from its own list.]")
    out <- c(out, how)
  }
  if (!is.null(household_rule) && !is.null(survey_plan_household_rules[[household_rule]])) {
    out <- c(out, paste0(survey_plan_household_rules[[household_rule]]$methods,
                         if (!is.null(i$per_household)) sprintf(" About %d households are visited in each cluster.", as.integer(size$households_per_cluster)) else ""))
  }
  if (!is.null(person_rule) && !is.null(survey_plan_person_rules[[person_rule]])) {
    r <- survey_plan_person_rules[[person_rule]]
    out <- c(out, paste0(r$methods, if (!is.null(r$cite)) paste0(" (", r$cite, ")") else "", "."))
  }
  paste(out, collapse = " ")
}

# ---------------------------------------------------------------------------------------------------------------------------------
# Strata (FIELD-08, first part, 11 Dec 2026): a separate plan in each stratum (urban and rural, districts), each with the precision
# asked for, as when an estimate is wanted for every stratum; each stratum's plan is calc_survey_plan_size() with that stratum's
# expected value and, when the finite population correction is used, its size. The strata are then combined: the totals, and the
# precision of the population estimate, the strata estimates weighted by their population shares W_h = N_h / N. With independent
# samples in the strata, Var(sum W_h y_h) = sum W_h^2 Var(y_h), and each stratum's variance is (d_h / z)^2 from the precision its
# rounded design reaches, so the combined half-width is sqrt(sum W_h^2 d_h^2) (Cochran 1977, ch. 5; Lohr 2010, ch. 3).

#' Survey sampling plan in strata: a plan per stratum, then combined
#'
#' Plans a two-stage cluster survey separately in each stratum with the same precision in each (an estimate for every stratum), by
#' [calc_survey_plan_size()], then combines the strata: total clusters and people, and the precision of the population estimate
#' (the strata estimates weighted by their population shares).
#'
#' @param strata Names of the strata (2 to 30, distinct).
#' @param values Expected proportion (for `indicator = "proportion"`) or mean in each stratum.
#' @param sizes Population size of each stratum (> 0): the weights of the combined estimate, and the finite population correction
#'   when `fpc = TRUE`.
#' @param fpc Use the finite population correction in each stratum (default FALSE).
#' @param indicator,sd,d,error,conf_level,m,icc,cv,deff,deff_m,nonresponse,per_household,eligible_per_household,households_with_eligible,household_nonresponse
#'   As in [calc_survey_plan_size()], the same in every stratum (`sd` for a mean).
#' @return An `ss_result` with the totals (`clusters`, `n_analyzed`, `n_select`), the combined estimate (`combined_value`) and its
#'   expected precision (`d_combined`, half-width), `n_strata` and `inputs`; the plan of each stratum is `attr(result, "strata")`.
#' @references Cochran WG. Sampling Techniques, 3rd ed. Wiley 1977, chapter 5.
#' @examples
#' calc_survey_plan_strata(c("Urban", "Rural"), values = c(0.25, 0.35), sizes = c(48000, 152000),
#'                         d = 0.05, m = 15, icc = 0.05, nonresponse = 0.1)
#' @export
calc_survey_plan_strata <- function(strata, values, sizes, fpc = FALSE, indicator = c("proportion", "mean"), sd = NULL, d,
                                    error = c("absolute", "relative"), conf_level = 0.95, m, icc = NULL, cv = 0, deff = NULL,
                                    deff_m = NULL, nonresponse = 0, per_household = NULL, eligible_per_household = NULL,
                                    households_with_eligible = 1, household_nonresponse = 0) {
  indicator <- match.arg(indicator)
  error <- match.arg(error)
  strata <- as.character(strata)
  k <- length(strata)
  if (k < 2 || k > 30) stop("Give 2 to 30 strata.", call. = FALSE)
  if (anyNA(strata) || any(!nzchar(trimws(strata))) || anyDuplicated(strata)) stop("Give each stratum a distinct name.", call. = FALSE)
  if (!is.numeric(values) || length(values) != k || anyNA(values)) stop("Give the expected value of each stratum.", call. = FALSE)
  if (!is.numeric(sizes) || length(sizes) != k || anyNA(sizes) || any(sizes <= 0) || any(!is.finite(sizes)))
    stop("Give the population size of each stratum (a positive number).", call. = FALSE)
  if (!is.logical(fpc) || length(fpc) != 1 || is.na(fpc)) stop("fpc must be TRUE or FALSE.", call. = FALSE)
  plans <- lapply(seq_len(k), function(h) {
    args <- list(indicator = indicator, d = d, error = error, conf_level = conf_level, m = m, icc = icc, cv = cv, deff = deff,
                 deff_m = deff_m, N = if (fpc) sizes[h] else NULL, nonresponse = nonresponse, per_household = per_household,
                 eligible_per_household = eligible_per_household, households_with_eligible = households_with_eligible,
                 household_nonresponse = household_nonresponse)
    if (indicator == "proportion") args$p <- values[h] else { args$mean <- values[h]; args$sd <- sd }
    tryCatch(do.call(calc_survey_plan_size, args),
             error = function(e) stop(sprintf("Stratum %s: %s", strata[h], conditionMessage(e)), call. = FALSE))
  })
  W <- sizes / sum(sizes)
  get <- function(f) vapply(plans, function(p) as.numeric(p[[f]]), 0)
  tab <- data.frame(stratum = strata, value = values, size = sizes, weight = W, n_srs = get("n_srs"), deff = get("deff"),
                    n_required = get("n_required"), clusters = get("clusters"), n_analyzed = get("n_analyzed"),
                    per_cluster = get("per_cluster"), n_select = get("n_select"), d_achieved = get("d_achieved"),
                    stringsAsFactors = FALSE)
  if (!is.null(per_household)) tab$households_per_cluster <- get("households_per_cluster")
  d_comb <- sqrt(sum(W^2 * tab$d_achieved^2))
  comb_value <- sum(W * values)
  notes <- unique(unlist(lapply(seq_len(k), function(h) {
    n <- plans[[h]]$notes
    if (length(n)) paste0(strata[h], ": ", n) else NULL
  })))
  res <- new_ss_result(list(
    clusters = sum(tab$clusters), n_analyzed = sum(tab$n_analyzed), n_select = sum(tab$n_select),
    households = if (!is.null(per_household)) sum(tab$households_per_cluster * tab$clusters) else NULL,
    combined_value = comb_value, d_combined = d_comb, epsilon_combined = d_comb / abs(comb_value), n_strata = k,
    deff = plans[[1]]$deff, deff_route = plans[[1]]$deff_route, icc = plans[[1]]$icc, z = plans[[1]]$z,
    d_absolute_first = plans[[1]]$d_absolute, notes = notes,
    inputs = list(strata = paste(strata, collapse = ", "), indicator = indicator, d = d, error = error, conf_level = conf_level,
                  m = m, icc = icc, cv = cv, deff = deff, deff_m = deff_m, fpc = fpc, nonresponse = nonresponse,
                  sd = sd, per_household = per_household)))
  attr(res, "strata") <- tab
  res
}

# The sample-size sentences of the methods paragraph for a stratified plan (calc_survey_plan_strata()).
.splan_strata_sentences <- function(st, deff_txt, prec, p_source = NULL, population = NULL) {
  i <- st$inputs; tb <- attr(st, "strata")
  pct <- function(x) paste0(format(round(100 * x, 1), nsmall = 0, trim = TRUE), "%")
  big <- function(x) format(x, big.mark = ",", trim = TRUE)
  vals <- paste(sprintf("%s %s", tb$stratum, if (i$indicator == "proportion") pct(tb$value) else format(tb$value)), collapse = ", ")
  s1 <- sprintf("The survey%s was stratified by %s (%d strata), with a separate sample in each so that each stratum's estimate has %s at %s%% confidence.",
                if (.splan_has(population)) paste0(" of ", population) else "", paste(tb$stratum, collapse = ", "), nrow(tb), prec,
                format(100 * i$conf_level))
  s2 <- sprintf(paste("In each stratum the sample size was calculated from its expected %s (%s)%s by the simple random sampling formula (n = z^2 %s / d^2),",
                      "allowing for cluster sampling (Kish 1965) with %s%s."),
                if (i$indicator == "proportion") "proportion" else sprintf("mean (SD %s)", format(i$sd)), vals,
                if (.splan_has(p_source)) paste0(" (", p_source, ")") else "", if (i$indicator == "proportion") "p(1 - p)" else "SD^2", deff_txt,
                if (isTRUE(i$fpc)) " and a finite population correction for the stratum's size" else "")
  s3 <- sprintf("This gives %s: %d clusters and %s participants in all%s.",
                paste(sprintf("%s %d clusters of %d (%s analyzed)", tb$stratum, as.integer(tb$clusters), as.integer(i$m), big(tb$n_analyzed)), collapse = ", "),
                as.integer(st$clusters), big(st$n_analyzed),
                if (i$nonresponse > 0) sprintf("; to allow for %s non-response, %d people are selected in each cluster (%s in total)",
                                               pct(i$nonresponse), as.integer(tb$per_cluster[1]), big(st$n_select)) else "")
  s4 <- sprintf("The estimate for the whole population, weighting the strata by their population shares (%s), has an expected precision of +/- %s.",
                paste(sprintf("%s %s", tb$stratum, pct(tb$weight)), collapse = ", "),
                if (i$indicator == "proportion") paste(format(round(100 * st$d_combined, 2)), "points") else .prec_fmt(st$d_combined))
  c(s1, s2, s3, s4)
}

# ---------------------------------------------------------------------------------------------------------------------------------
# Clusters of every stratum in one step (FIELD-09, part, 11 Dec 2026): each stratum's clusters are selected from its own part of the
# list, independently, with calc_survey_plan_clusters() and the stratum's own number of clusters; stratum h uses the seed + h - 1,
# so each selection is reproducible on its own and the strata get different random starts.

#' Select the clusters of every stratum in one step
#'
#' A stratified two-stage plan selects the clusters of each stratum separately, from that stratum's own list. This applies
#' [calc_survey_plan_clusters()] in every stratum, with the number of clusters the stratum's plan needs (for example the `clusters`
#' column of the table that [calc_survey_plan_strata()] attaches), and stacks the results. Stratum h (in the order of `n_clusters`)
#' uses the seed `seed + h - 1`, so the strata get independent selections and each can be checked on its own.
#'
#' Within a stratum the properties are those of [calc_survey_plan_clusters()] (PPS with the same take in each cluster is
#' self-weighting in that stratum). Across strata the chance of selection differs unless the sample is allocated in proportion to
#' the strata's sizes, so the design weights (or the stratum weights) are used for estimates of the whole population.
#'
#' @param sizes Sizes (populations) of the clusters in the whole list, in list order.
#' @param strata The stratum of each cluster in the list (one per cluster).
#' @param n_clusters Number of clusters to select in each stratum: a vector named by stratum (every stratum in `strata` must be named).
#' @param labels Optional cluster names, one per cluster (unique across the list).
#' @param m People analyzed per cluster (the same in every stratum).
#' @param method "pps" (default), "srs" or "systematic" (clusters chosen by hand are chosen stratum by stratum with
#'   [calc_survey_plan_clusters()]).
#' @param seed Whole-number seed of the first stratum; stratum h uses `seed + h - 1`.
#' @param households Optional number of households in each cluster of the list, in list order.
#' @param ... Passed on to [calc_survey_plan_clusters()]: `allocation`, `nonresponse`, `per_household`, `eligible_per_household`,
#'   `households_with_eligible`, `household_nonresponse`.
#' @return A named list of class `ss_result` with `method`, `n_clusters`, `n_analyzed`, `n_select`, `n_certainty`, `self_weighting`
#'   (within every stratum), `seed`, `notes` and `inputs`; attribute `"strata"`: one row per stratum (`stratum`, `n_list`,
#'   `n_clusters`, `n_analyzed`, `n_select`, `interval`, `random_start`, `seed`, `self_weighting`); attribute `"clusters"`: the
#'   selected clusters of all strata, as in [calc_survey_plan_clusters()] with a `stratum` column first (`position` is the place in
#'   the whole list); attribute `"households"`: the household numbers, with a `stratum` column (when `households` is given); and
#'   attribute `"by_stratum"`: the result of [calc_survey_plan_clusters()] for each stratum.
#' @examples
#' sizes <- c(1200, 300, 5000, 800, 950, 400, 2500, 60, 700, 1500, 880, 1750)
#' r <- calc_survey_plan_clusters_strata(sizes, strata = rep(c("Urban", "Rural"), each = 6),
#'                                       n_clusters = c(Urban = 2, Rural = 3), m = 10, seed = 2026)
#' attr(r, "strata")
#' attr(r, "clusters")[, c("stratum", "cluster", "size", "design_weight")]
#' @export
calc_survey_plan_clusters_strata <- function(sizes, strata, n_clusters, labels = NULL, m, method = c("pps", "srs", "systematic"), seed,
                                             households = NULL, ...) {
  method <- match.arg(method)
  if (!is.numeric(sizes) || length(sizes) < 2) stop("Give at least two clusters, each with a positive size.", call. = FALSE)
  K <- length(sizes)
  lab <- .survey_labels(labels, K)
  if (anyDuplicated(lab)) stop(sprintf("The cluster name '%s' is listed twice.", lab[anyDuplicated(lab)]), call. = FALSE)
  if (length(strata) != K || anyNA(strata) || any(!nzchar(trimws(as.character(strata))))) {
    stop("Give the stratum of every cluster in the list.", call. = FALSE)
  }
  strata <- trimws(as.character(strata))
  if (!is.numeric(n_clusters) || is.null(names(n_clusters)) || anyNA(n_clusters) || anyDuplicated(names(n_clusters))) {
    stop("Give the number of clusters of each stratum as a vector named by stratum, for example c(Urban = 12, Rural = 18).", call. = FALSE)
  }
  missing_list <- setdiff(names(n_clusters), strata)
  if (length(missing_list)) {
    stop(sprintf("No clusters are listed for the stratum %s.", paste0("'", missing_list, "'", collapse = ", ")), call. = FALSE)
  }
  extra <- setdiff(unique(strata), names(n_clusters))
  if (length(extra)) stop(sprintf("The list has clusters of %s, which is not one of the strata.", paste0("'", extra, "'", collapse = ", ")), call. = FALSE)
  if (missing(seed)) stop("Give a whole-number seed (it is what makes the selection reproducible).", call. = FALSE)
  .survey_check_seed(seed)
  if (!is.null(households) && length(households) != K) {
    stop("Give the number of households of every cluster in the list as a whole number (or none).", call. = FALSE)
  }

  by <- list(); tabs <- list(); hhs <- list(); rows <- list(); notes <- character()
  for (h in seq_along(n_clusters)) {
    s <- names(n_clusters)[h]
    idx <- which(strata == s)
    if (length(idx) < 2) stop(sprintf("The stratum '%s' needs at least two clusters in its list.", s), call. = FALSE)
    if (n_clusters[[h]] > length(idx)) {
      stop(sprintf("The %s stratum needs %d clusters but its list has %d: list more clusters, or take more people per cluster.",
                   s, as.integer(n_clusters[[h]]), length(idx)), call. = FALSE)
    }
    r <- calc_survey_plan_clusters(sizes[idx], labels = lab[idx], n_clusters = n_clusters[[h]], m = m, method = method,
                                   seed = seed + h - 1, households = if (!is.null(households)) households[idx], ...)
    by[[s]] <- r
    t <- attr(r, "clusters")
    t$position <- idx[t$position]
    tabs[[s]] <- cbind(data.frame(stratum = s, stringsAsFactors = FALSE), t)
    if (!is.null(attr(r, "households"))) hhs[[s]] <- cbind(data.frame(stratum = s, stringsAsFactors = FALSE), attr(r, "households"))
    if (length(r$notes)) notes <- c(notes, paste0(s, ": ", r$notes))
    rows[[s]] <- data.frame(stratum = s, n_list = length(idx), n_clusters = r$n_clusters, n_analyzed = r$n_analyzed, n_select = r$n_select,
                            interval = r$interval, random_start = r$random_start, seed = r$seed, self_weighting = r$self_weighting,
                            stringsAsFactors = FALSE)
  }
  st <- do.call(rbind, unname(rows))
  self_w <- all(st$self_weighting)
  notes <- c(notes, paste("The clusters of each stratum were selected separately, from that stratum's own list; the chance of selection",
                          "differs between strata unless the sample is allocated in proportion to their sizes, so estimates for the whole",
                          "population use the design weights (or weight the strata by their population shares)."))
  res <- new_ss_result(list(
    method = method, n_clusters = sum(st$n_clusters), n_analyzed = sum(st$n_analyzed), n_select = sum(st$n_select),
    n_certainty = sum(vapply(by, function(r) r$n_certainty, numeric(1))), self_weighting = self_w, probability_sample = TRUE,
    seed = seed, notes = unique(notes),
    inputs = list(n_list = K, n_clusters = n_clusters, m = m, method = method, allocation = by[[1]]$inputs$allocation, seed = seed)
  ))
  attr(res, "strata") <- st
  attr(res, "clusters") <- do.call(rbind, unname(tabs))
  rownames(attr(res, "clusters")) <- NULL
  attr(res, "households") <- if (length(hhs)) `rownames<-`(do.call(rbind, unname(hhs)), NULL) else NULL
  attr(res, "by_stratum") <- by
  res
}
