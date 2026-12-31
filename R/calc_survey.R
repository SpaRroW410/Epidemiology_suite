# Survey and field epidemiology tools (ROADMAP Track B3, item 20): sample selection and design weights.
# Base R only. Selections are reproducible from a seed in the same way as the randomization lists
# (.rand_with_seed(): pinned generator, caller's RNG stream restored).
#
# Selection methods
#   SRS         n units drawn without replacement from N: every unit has inclusion probability n / N.
#   systematic  interval k = N / n (need not be a whole number), random start r in (0, k], units
#               ceiling(r + (j - 1) k), j = 1..n. Exactly n units; inclusion probability n / N.
#               Every n-th unit of a list ordered by place or time spreads the sample over the frame.
#   PPS         probability proportional to size, systematic (Madow 1949): units listed with sizes x_i,
#               total X, interval k = X / n, random start r in (0, k]; unit i is selected when one of the
#               points r + (j - 1) k falls in its range of the cumulative sizes. Inclusion probability
#               n x_i / X. A unit with x_i >= k would be hit twice or more, so such "certainty" units
#               are taken with probability 1 and set aside, and the interval is recomputed from the
#               rest, repeatedly until none is left (the usual treatment, e.g. Valliant, Dever & Kreuter 2013).
#   EPI 30 x 7  the WHO Expanded Programme on Immunization cluster design (Henderson & Sundaresan 1982;
#               Bennett et al. 1991): first stage = PPS selection of 30 clusters (villages, blocks) from a
#               list with population sizes; second stage = a fixed number (7) of subjects per cluster,
#               which is a self-weighting design. The selection of households inside a cluster (random
#               walk, spin the pen, GPS) is a field procedure and is NOT computed here.
# Weights
#   design weight d = 1 / inclusion probability; nonresponse adjustment in weighting classes:
#   w = d n_h / r_h (sample n_h, respondents r_h in class h); Kish's approximate design effect of
#   unequal weights deff_w = n sum(w^2) / (sum w)^2 = 1 + CV(w)^2 and n_eff = n / deff_w (Kish 1965).
# Verification: sample selection is checked by its defining properties (exact sample size, inclusion
# probabilities, Horvitz-Thompson totals reproduce the frame total exactly for PPS) and, for PPS, against
# sampling::UPsystematic() (Madow's method) given the same random start; the weights by identities
# (adjusted weights sum to the class population sizes) and a Monte Carlo check of unbiasedness.

.survey_check_n <- function(n, upper, what) {
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n != round(n)) stop(sprintf("The number of %s to select must be a whole number >= 1.", what))
  if (n > upper) stop(sprintf("Cannot select %d %s from a frame of %d.", as.integer(n), what, as.integer(upper)))
}
.survey_check_seed <- function(seed) {
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) || abs(seed) > 2^31 - 1) {
    stop("Give a whole-number seed (it is what makes the selection reproducible).")
  }
}
.survey_labels <- function(labels, n) {
  if (is.null(labels)) return(as.character(seq_len(n)))
  if (length(labels) != n) stop("There must be one label per unit.")
  as.character(labels)
}
.survey_start <- function() 1 - stats::runif(1)       # uniform on (0, 1]

# PPS systematic selection given the random start u in (0, 1] (a fraction of one interval). Returns the
# 0/1 hit counts per unit; `x` must satisfy x < total / n for every unit (certainty units removed by the caller).
.survey_pps_hits <- function(x, n, u) {
  k <- sum(x) / n
  cum <- cumsum(x)
  points <- (u + seq_len(n) - 1) * k
  # unit index containing each point: first i with cum_i >= point (ties go to the earlier unit)
  idx <- findInterval(points, c(0, cum), left.open = TRUE)
  idx <- pmin(idx, length(x))
  tabulate(idx, nbins = length(x))
}

.survey_result <- function(fields, selection, inputs) {
  fields$inputs <- inputs
  res <- new_ss_result(fields)
  attr(res, "selection") <- selection
  res
}

#' Simple random sample of units from a frame
#' @param N Frame size.
#' @param n Number to select.
#' @param seed Whole-number seed.
#' @param labels Optional unit labels (length N).
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `frame_size`, `n_selected`, `sampling_fraction`, `design_weight`, `seed` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_survey_select_srs(500, 40, seed = 3, labels = paste0("U", 1:500))
#' @export
calc_survey_select_srs <- function(N, n, seed, labels = NULL) {
  if (!is.numeric(N) || length(N) != 1 || is.na(N) || N < 2 || N != round(N)) stop("The frame size must be a whole number >= 2.")
  .survey_check_n(n, N, "units")
  .survey_check_seed(seed)
  lab <- .survey_labels(labels, N)
  pick <- .rand_with_seed(seed, sort(sample.int(N, n)))
  sel <- data.frame(position = pick, unit = lab[pick], inclusion_probability = n / N, design_weight = N / n, stringsAsFactors = FALSE)
  .survey_result(list(method = "srs", frame_size = N, n_selected = n, sampling_fraction = n / N, design_weight = N / n, seed = seed),
                 sel, list(N = N, n = n, seed = seed))
}

#' Systematic sample (random start, fractional interval allowed)
#' @param N Size of the list (number of units, a whole number of at least 2).
#' @param n Number of units to select.
#' @param seed Whole-number seed, so that the same seed and settings give the same sample.
#' @param labels Optional unit labels, one per unit of the list.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `frame_size`, `n_selected`, `interval`, `random_start`, `sampling_fraction`, `design_weight`, `seed` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_survey_select_systematic(100, 10, seed = 5)
#' @export
calc_survey_select_systematic <- function(N, n, seed, labels = NULL) {
  if (!is.numeric(N) || length(N) != 1 || is.na(N) || N < 2 || N != round(N)) stop("The frame size must be a whole number >= 2.")
  .survey_check_n(n, N, "units")
  .survey_check_seed(seed)
  lab <- .survey_labels(labels, N)
  k <- N / n
  r <- .rand_with_seed(seed, k * .survey_start())
  pick <- ceiling(round(r + (seq_len(n) - 1) * k, 9))
  pick <- pmin(pick, N)
  sel <- data.frame(position = pick, unit = lab[pick], inclusion_probability = n / N, design_weight = N / n, stringsAsFactors = FALSE)
  .survey_result(list(method = "systematic", frame_size = N, n_selected = n, interval = k, random_start = r,
                      sampling_fraction = n / N, design_weight = N / n, seed = seed),
                 sel, list(N = N, n = n, seed = seed))
}

#' PPS systematic selection (Madow) with certainty units
#' @param sizes Positive sizes (e.g. populations), one per unit, in frame order.
#' @param n Number of units to select.
#' @param randomize_order Shuffle the list before selecting (random-order systematic PPS).
#' @param seed Whole-number seed, so that the same seed and settings give the same sample.
#' @param labels Optional unit labels, one per unit.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `frame_size`, `total_size`, `n_selected`, `n_certainty`, `interval`, `random_start`, `ht_total_size`, `seed` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_survey_select_pps(c(100, 60, 10, 10, 10, 10), 3, seed = 1)
#' @export
calc_survey_select_pps <- function(sizes, n, seed, labels = NULL, randomize_order = FALSE) {
  if (!is.numeric(sizes) || length(sizes) < 2 || anyNA(sizes) || any(!is.finite(sizes)) || any(sizes <= 0)) {
    stop("Give at least two units, each with a positive size.")
  }
  N <- length(sizes)
  .survey_check_n(n, N, "units")
  .survey_check_seed(seed)
  lab <- .survey_labels(labels, N)

  # certainty units: size >= interval of what is left; iterate (removing one raises no other unit's rank, but
  # lowers the remaining total, so the interval can fall and expose more)
  cert <- rep(FALSE, N)
  repeat {
    n_rem <- n - sum(cert)
    if (n_rem <= 0) break
    k <- sum(sizes[!cert]) / n_rem
    newc <- !cert & sizes >= k
    if (!any(newc)) break
    cert <- cert | newc
  }
  n_cert <- sum(cert)
  if (n_cert > n) stop("More units than the sample size are large enough to be taken with certainty; increase the number to select.")
  n_rem <- n - n_cert
  rest <- which(!cert)
  hits <- numeric(N)
  hits[cert] <- 1
  u <- NA_real_
  k <- NA_real_
  if (n_rem > 0) {
    u <- .rand_with_seed(seed, {
      start <- .survey_start()
      if (isTRUE(randomize_order)) rest <- rest[sample.int(length(rest))]
      start
    })
    h <- .survey_pps_hits(sizes[rest], n_rem, u)
    hits[rest] <- h
    k <- sum(sizes[rest]) / n_rem
  }
  pi_i <- rep(1, N)
  pi_i[!cert] <- if (n_rem > 0) n_rem * sizes[!cert] / sum(sizes[!cert]) else 0
  # cumulative size range of each non-certainty unit, in the order used for the systematic pass
  cum_to <- rep(NA_real_, N)
  cum_to[rest] <- cumsum(sizes[rest])
  cum_from <- cum_to - sizes
  sel_idx <- which(hits > 0)
  if (any(hits > 1)) stop("Internal error: a unit was selected twice.")
  sel <- data.frame(position = sel_idx, unit = lab[sel_idx], size = sizes[sel_idx], certainty = cert[sel_idx],
                    inclusion_probability = pi_i[sel_idx], design_weight = 1 / pi_i[sel_idx], stringsAsFactors = FALSE)
  full <- data.frame(position = seq_len(N), unit = lab, size = sizes, certainty = cert, selected = hits > 0,
                     cumulative_from = cum_from, cumulative_to = cum_to,
                     inclusion_probability = pi_i, design_weight = ifelse(pi_i > 0, 1 / pi_i, NA_real_),
                     stringsAsFactors = FALSE)
  res <- .survey_result(list(method = "pps", frame_size = N, total_size = sum(sizes), n_selected = nrow(sel),
                             n_certainty = n_cert, interval = k, random_start = if (is.na(u)) NA_real_ else u * k,
                             ht_total_size = sum(sel$size * sel$design_weight), seed = seed),
                        sel, list(n_units = N, n = n, randomize_order = randomize_order, seed = seed))
  attr(res, "frame") <- full
  res
}

#' WHO EPI cluster survey: PPS selection of clusters and the per-cluster take
#' @param n_clusters Clusters to select (30 in the EPI design).
#' @param per_cluster Subjects per cluster (7).
#' @param sizes Positive sizes (for example village populations), one per cluster in the list.
#' @param seed Whole-number seed, so that the same seed and settings give the same sample.
#' @param labels Optional cluster labels, one per cluster in the list.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `frame_size`, `total_size`, `n_selected`, `n_certainty`, `interval`, `random_start`, `ht_total_size`, `seed`, `clusters`, `per_cluster`, `total_sample` and `inputs`, the arguments the result was calculated from.
#' @examples
#' set.seed(3)
#' villages <- round(runif(120, 200, 3000))   # populations of 120 villages
#' calc_survey_epi_clusters(villages, n_clusters = 30, per_cluster = 7, seed = 11,
#'                          labels = paste("Village", 1:120))
#' @export
calc_survey_epi_clusters <- function(sizes, n_clusters = 30, per_cluster = 7, seed, labels = NULL) {
  if (!is.numeric(per_cluster) || length(per_cluster) != 1 || is.na(per_cluster) || per_cluster < 1 || per_cluster != round(per_cluster)) {
    stop("The number of subjects per cluster must be a whole number >= 1.")
  }
  r <- calc_survey_select_pps(sizes, n_clusters, seed, labels)
  r$clusters <- r$n_selected
  r$per_cluster <- per_cluster
  r$total_sample <- r$n_selected * per_cluster
  r$method <- "epi"
  r$inputs$per_cluster <- per_cluster
  r$inputs$n_clusters <- n_clusters
  r
}

# Wording for a methods section; states what was done, not who held the list.
survey_selection_methods_text <- function(result) {
  m <- result$method
  how <- switch(m,
    srs = sprintf("a simple random sample of %d of %d units", result$n_selected, result$frame_size),
    systematic = sprintf("a systematic sample of %d of %d units (sampling interval %s, random start %s)", result$n_selected,
                         result$frame_size, format(round(result$interval, 3)), format(round(result$random_start, 3))),
    pps = sprintf("a probability-proportional-to-size systematic sample of %d of %d units (Madow 1949; interval %s, random start %s%s)",
                  result$n_selected, result$frame_size, format(round(result$interval, 1)), format(round(result$random_start, 1)),
                  if (result$n_certainty > 0) sprintf("; %d units taken with certainty", result$n_certainty) else ""),
    epi = sprintf("a two-stage cluster sample: %d clusters selected with probability proportional to size (systematic, interval %s, random start %s) and %d subjects per cluster (%d in total)",
                  result$clusters, format(round(result$interval, 1)), format(round(result$random_start, 1)), result$per_cluster, result$total_sample),
    two_stage = sprintf("a two-stage sample: %d clusters selected with probability proportional to size (systematic, interval %s, random start %s), then a simple random sample of %d of the units listed in each selected cluster (%d units in total; %s)",
                        result$n_selected, format(round(result$interval, 1)), format(round(result$random_start, 1)), result$per_cluster, result$total_sample,
                        if (isTRUE(result$self_weighting)) sprintf("self-weighting, design weight %s", format(round(result$max_weight, 2))) else sprintf("design weights %s to %s", format(round(result$min_weight, 2)), format(round(result$max_weight, 2)))))
  sprintf("The sample was drawn by computer as %s, reproducible from the seed %s (R %s, Mersenne-Twister generator; epidemiologysuite). [Describe how the frame was built, how it was ordered, and how subjects inside each selected unit are chosen.]",
          how, result$seed, paste0(R.version$major, ".", R.version$minor))
}

# --- design weights and nonresponse adjustment --------------------------------------------------------

#' Design weights, nonresponse adjustment in weighting classes, and Kish's effective sample size
#'
#' @param population Population (frame) count in each weighting class N_h.
#' @param sampled Number sampled in each class n_h.
#' @param responded Number of respondents in each class r_h (at least 1).
#' @param labels Optional class labels.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `n_classes`, `population_total`, `sampled_total`, `respondents_total`, `unweighted_response_rate`, `weighted_response_rate`, `sum_of_adjusted_weights`, `cv_weights`, `design_effect_weighting`, `effective_sample_size`, `min_weight`, `max_weight`, `adjusted_weight_1`, `response_rate_1`, `adjusted_weight_2`, `response_rate_2`, `adjusted_weight_3`, `response_rate_3` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_survey_weights(c(500, 300, 200), c(50, 50, 40), c(40, 30, 35))
#' @export
calc_survey_weights <- function(population, sampled, responded, labels = NULL) {
  k <- length(population)
  if (k < 1 || k > 20 || length(sampled) != k || length(responded) != k) stop("Give the population, sampled and responded counts for each class (1 to 20 classes).")
  for (nm in c("population", "sampled", "responded")) {
    v <- get(nm)
    if (!is.numeric(v) || anyNA(v) || any(v != round(v)) || any(v < 0)) stop(sprintf("%s must be whole numbers, 0 or more.", nm))
  }
  if (any(sampled < 1) || any(population < sampled)) stop("In every class the number sampled must be at least 1 and no more than the population.")
  if (any(responded > sampled)) stop("In every class the number of respondents cannot exceed the number sampled.")
  if (any(responded < 1)) stop("A class with no respondents cannot be adjusted: merge it with a similar class first.")
  lab <- if (is.null(labels)) paste("Class", seq_len(k)) else as.character(labels)
  base <- population / sampled                   # design weight of a sampled unit (equal-probability sampling within the class)
  rr <- responded / sampled
  w <- base / rr                                 # = population / responded
  r_tot <- sum(responded)
  n_eff <- sum(responded * w)^2 / sum(responded * w^2)
  tb <- data.frame(class = lab, population = population, sampled = sampled, responded = responded,
                   sampling_fraction = sampled / population, design_weight = base, response_rate = rr,
                   adjusted_weight = w, stringsAsFactors = FALSE)
  out <- list(
    n_classes = k, population_total = sum(population), sampled_total = sum(sampled), respondents_total = r_tot,
    unweighted_response_rate = r_tot / sum(sampled),
    weighted_response_rate = sum(base * responded) / sum(base * sampled),
    sum_of_adjusted_weights = sum(responded * w),
    cv_weights = sqrt(sum(responded * (w - sum(responded * w) / r_tot)^2) / r_tot) / (sum(responded * w) / r_tot),
    design_effect_weighting = r_tot / n_eff, effective_sample_size = n_eff,
    min_weight = min(w), max_weight = max(w)
  )
  for (i in seq_len(k)) {
    out[[paste0("adjusted_weight_", i)]] <- w[i]
    out[[paste0("response_rate_", i)]] <- rr[i]
  }
  out$inputs <- list(population = paste(population, collapse = ", "), sampled = paste(sampled, collapse = ", "),
                     responded = paste(responded, collapse = ", "))
  res <- new_ss_result(out)
  attr(res, "classes") <- tb
  res
}

#' Kish's effective sample size and design effect of unequal weights, from a list of weights
#' @param weights Survey weights, one per respondent (at least two, all positive).
#' @return A named list of class `ss_result` (printed by `print()`) with the components `n`, `effective_sample_size`, `design_effect_weighting`, `cv_weights`, `one_plus_cv_squared`, `min_weight`, `max_weight`, `max_to_min_ratio` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_survey_effective_n(c(1, 1, 2, 2))
#' @export
calc_survey_effective_n <- function(weights) {
  if (!is.numeric(weights) || length(weights) < 2 || anyNA(weights) || any(!is.finite(weights)) || any(weights <= 0)) {
    stop("Give at least two positive weights.")
  }
  n <- length(weights)
  m <- mean(weights)
  cv <- sqrt(sum((weights - m)^2) / n) / m          # population-style CV, as in Kish's 1 + CV^2
  n_eff <- sum(weights)^2 / sum(weights^2)
  new_ss_result(list(
    n = n, effective_sample_size = n_eff, design_effect_weighting = n / n_eff, cv_weights = cv,
    one_plus_cv_squared = 1 + cv^2, min_weight = min(weights), max_weight = max(weights),
    max_to_min_ratio = max(weights) / min(weights),
    inputs = list(n = n)
  ))
}

# ---- WB-03: AAPOR response rates; raking with weight trimming ------------------------------------------------------
# Response, cooperation, refusal and contact rates from final case dispositions, as defined in AAPOR's Standard
# Definitions (American Association for Public Opinion Research, Standard Definitions: Final Dispositions of Case Codes
# and Outcome Rates for Surveys, 10th edition 2023): I complete, P partial, R refusal and break-off, NC non-contact,
# O other non-interview, UH unknown whether household / occupied, UO unknown other, e the estimated share of the unknown
# cases that are eligible (default: the eligible share among the cases whose eligibility was resolved, the
# "proportional allocation" method, needing NE, the number found not eligible).
#   RR1 = I / ((I+P) + (R+NC+O) + (UH+UO))       RR2 = (I+P) / same
#   RR3 = I / ((I+P) + (R+NC+O) + e(UH+UO))      RR4 = (I+P) / same
#   RR5 = I / ((I+P) + (R+NC+O))                 RR6 = (I+P) / same
#   COOP1 = I / ((I+P)+R+O)   COOP2 = (I+P) / ((I+P)+R+O)   COOP3 = I / ((I+P)+R)   COOP4 = (I+P) / ((I+P)+R)
#   REF1-3 = R over the RR1, RR3 and RR5 denominators;   CON1-3 = ((I+P)+R+O) over the same three denominators.

#' Survey outcome rates (AAPOR standard definitions) from case dispositions
#'
#' Response rates RR1 to RR6, cooperation rates COOP1 to COOP4, refusal rates REF1 to REF3 and contact rates CON1 to
#' CON3 from the final disposition counts of a survey, as defined by AAPOR's Standard Definitions (10th ed., 2023).
#'
#' @param I,P Completed and partial interviews.
#' @param R Refusals and break-offs.
#' @param NC Non-contacts (eligible).
#' @param O Other eligible non-interviews.
#' @param UH,UO Cases of unknown eligibility (unknown if household / occupied; unknown other).
#' @param NE Cases found not eligible (used for the default `e`).
#' @param e Share of the unknown-eligibility cases assumed eligible (0-1); default: the eligible share among the resolved
#'   cases, (I+P+R+NC+O) / (I+P+R+NC+O+NE), or 1 when `NE` is 0.
#' @return A named list of class `ss_result` with `rr1` to `rr6`, `coop1` to `coop4`, `ref1` to `ref3`, `con1` to `con3`,
#'   `e`, `eligible_known`, `unknown` and `inputs`.
#' @examples
#' calc_survey_response_rates(I = 600, P = 50, R = 150, NC = 100, O = 20, UH = 60, UO = 20, NE = 100)
#' @export
calc_survey_response_rates <- function(I, P = 0, R = 0, NC = 0, O = 0, UH = 0, UO = 0, NE = 0, e = NULL) {
  x <- c(I = I, P = P, R = R, NC = NC, O = O, UH = UH, UO = UO, NE = NE)
  for (nm in names(x)) {
    v <- x[[nm]]
    if (!is.numeric(v) || length(v) != 1 || is.na(v) || v < 0 || v != round(v)) stop(sprintf("%s must be a whole number, 0 or more.", nm))
  }
  if (I + P < 1) stop("At least one completed or partial interview is needed.")
  elig <- I + P + R + NC + O; unk <- UH + UO
  if (is.null(e)) {
    e <- if (NE > 0) elig / (elig + NE) else 1
  } else if (!is.numeric(e) || length(e) != 1 || is.na(e) || e < 0 || e > 1) {
    stop("e (the eligible share of the unknown cases) must be between 0 and 1.")
  }
  d1 <- elig + unk; d3 <- elig + e * unk; d5 <- elig
  ip <- I + P; contact <- ip + R + O
  new_ss_result(list(
    rr1 = I / d1, rr2 = ip / d1, rr3 = I / d3, rr4 = ip / d3, rr5 = I / d5, rr6 = ip / d5,
    coop1 = I / (ip + R + O), coop2 = ip / (ip + R + O), coop3 = I / (ip + R), coop4 = ip / (ip + R),
    ref1 = R / d1, ref2 = R / d3, ref3 = R / d5,
    con1 = contact / d1, con2 = contact / d3, con3 = contact / d5,
    e = e, eligible_known = elig, unknown = unk,
    inputs = list(I = I, P = P, R = R, NC = NC, O = O, UH = UH, UO = UO, NE = NE, e = e)
  ))
}

# Trimming as survey::trimWeights(strict = TRUE): weights above `upper` are set to it and the excess is shared equally
# among the weights never trimmed, repeated until none is above.
.survey_trim <- function(w, upper) {
  trimmed <- rep(FALSE, length(w))
  for (it in 1:100) {
    out <- w > upper * (1 + 1e-12)
    if (!any(out)) break
    excess <- sum(w[out] - upper)
    w[out] <- upper
    trimmed <- trimmed | out
    can <- !trimmed
    if (!any(can)) stop("Trimming failed: every weight would be at the cap; raise it.")
    w[can] <- w[can] + excess / sum(can)
  }
  w
}

#' Raking survey weights to two sets of population margins (with optional trimming)
#'
#' Adjusts the weights of respondents, cross-classified by two variables, so that the weighted counts match known
#' population totals for each variable (raking, iterative proportional fitting; Deming & Stephan 1940). All respondents
#' in a cell start with the same weight (`base_weight`, default population / respondents). Optionally the raked weights are
#' then trimmed at `trim_ratio` times their mean, the excess shared equally among the untrimmed respondents (as
#' survey::trimWeights(strict = TRUE)); trimming keeps the total but moves the margins a little, which is reported.
#'
#' @param counts Matrix of respondent counts: rows the categories of the first variable, columns those of the second.
#' @param row_totals,col_totals Population totals of the categories of the first and the second variable (equal sums).
#' @param trim_ratio Optional upper cap for a weight, as a multiple of the mean weight (e.g. 3.5).
#' @param tol Convergence tolerance (largest relative margin error).
#' @return A named list of class `ss_result` with `iterations`, `converged`, `n_respondents`, `population_total`,
#'   `min_weight`, `max_weight`, `max_to_min_ratio`, `effective_sample_size`, `design_effect_weighting`, after trimming
#'   `trimmed_respondents`, `max_weight_trimmed`, `effective_sample_size_trimmed`, `design_effect_weighting_trimmed` and
#'   `max_margin_error_trimmed` (largest relative miss of a margin), and `inputs`. The cell weights are the attributes
#'   `weights` and `weights_trimmed` (matrices).
#' @examples
#' calc_survey_rake(matrix(c(80, 60, 50, 30, 40, 20), 2, byrow = TRUE),
#'                  row_totals = c(5000, 5000), col_totals = c(4000, 3500, 2500))
#' @export
calc_survey_rake <- function(counts, row_totals, col_totals, trim_ratio = NULL, tol = 1e-10) {
  n <- as.matrix(counts)
  if (!is.numeric(n) || anyNA(n) || any(n < 0) || any(n != round(n))) stop("The respondent counts must be whole numbers, 0 or more.")
  if (nrow(n) < 2 || ncol(n) < 2 || nrow(n) > 10 || ncol(n) > 10) stop("Give 2 to 10 categories for each variable.")
  if (length(row_totals) != nrow(n) || length(col_totals) != ncol(n)) stop("Give one population total for each category of each variable.")
  if (!is.numeric(row_totals) || !is.numeric(col_totals) || anyNA(c(row_totals, col_totals)) || any(c(row_totals, col_totals) <= 0))
    stop("The population totals must be positive numbers.")
  if (abs(sum(row_totals) - sum(col_totals)) > 1e-6 * sum(row_totals)) stop("The two sets of population totals must add up to the same total.")
  if (any(rowSums(n) == 0) || any(colSums(n) == 0)) stop("Every category needs at least one respondent: merge empty categories first.")
  N <- sum(row_totals)
  a <- rep(N / sum(n), nrow(n)); b <- rep(1, ncol(n))
  conv <- FALSE
  for (it in 1:1000) {
    a <- row_totals / as.vector(n %*% b)
    b <- col_totals / as.vector(t(n) %*% a)
    w <- outer(a, b)
    err <- max(abs(rowSums(n * w) / row_totals - 1), abs(colSums(n * w) / col_totals - 1))
    if (err < tol) { conv <- TRUE; break }
  }
  if (!conv) warning("Raking did not converge in 1,000 iterations: some margins cannot be met with these cells (a zero pattern).")
  wv <- rep(as.vector(w), as.vector(n))
  kish <- function(x) sum(x)^2 / sum(x^2)
  out <- list(iterations = it, converged = as.numeric(conv), n_respondents = sum(n), population_total = N,
              min_weight = min(w[n > 0]), max_weight = max(w[n > 0]), max_to_min_ratio = max(w[n > 0]) / min(w[n > 0]),
              effective_sample_size = kish(wv), design_effect_weighting = sum(n) / kish(wv))
  w_tr <- NULL
  if (!is.null(trim_ratio)) {
    if (!is.numeric(trim_ratio) || length(trim_ratio) != 1 || is.na(trim_ratio) || trim_ratio <= 1) stop("The trimming cap must be more than 1 times the mean weight.")
    cap <- trim_ratio * N / sum(n)
    # every respondent in a cell has the same weight, so trimming cell by cell with respondent counts as multiplicities
    cells <- which(n > 0)
    wt <- .survey_trim(rep(w[cells], n[cells]), cap)
    w_tr <- w; w_tr[cells] <- wt[cumsum(n[cells])]
    wvt <- rep(w_tr[cells], n[cells])
    out$trimmed_respondents <- sum(n[cells][abs(w_tr[cells] - cap) <= 1e-9 * cap])
    out$max_weight_trimmed <- max(w_tr[cells])
    out$effective_sample_size_trimmed <- kish(wvt)
    out$design_effect_weighting_trimmed <- sum(n) / kish(wvt)
    out$max_margin_error_trimmed <- max(abs(rowSums(n * w_tr) / row_totals - 1), abs(colSums(n * w_tr) / col_totals - 1))
  }
  out$inputs <- list(counts = paste(apply(n, 1, paste, collapse = " "), collapse = "; "), row_totals = paste(row_totals, collapse = ", "),
                     col_totals = paste(col_totals, collapse = ", "), trim_ratio = trim_ratio)
  res <- new_ss_result(out)
  attr(res, "weights") <- w
  attr(res, "weights_trimmed") <- w_tr
  res
}

# --- WB-12: estimates with their standard error from survey data; two-stage selection --------------------------------
# Estimate (Taylor linearization, the ultimate-cluster variance of the R package survey): the weighted mean (or
# proportion of 1s) ybar = sum w y / sum w; its linearized values z_i = w_i (y_i - ybar) / sum w are summed within each
# primary sampling unit (PSU; each respondent is its own PSU when no clusters are given), and
#   Var(ybar) = sum_h (1 - f_h) n_h / (n_h - 1) sum_i (z_hi - zbar_h)^2
# over the strata h with n_h PSUs; f_h = n_h / N_h when the number of PSUs in the stratum's population N_h is given (fpc),
# otherwise 0 (first-stage sampling treated as with replacement). Design degrees of freedom = PSUs - strata. Confidence
# interval: t with the design df for a mean; for a proportion the logit interval of svyciprop() (method "logit"):
# expit(logit(p) +/- t SE / (p (1 - p))). Design effect: Var / (s_w^2 / n), with s_w^2 the weighted variance with the
# n / (n - 1) factor (svymean(deff = "replace")).
# Two-stage selection: first stage PPS systematic (calc_survey_select_pps()); second stage a simple random sample of m of
# the L_i units listed in each selected cluster (all of them when L_i <= m). Unit inclusion probability
# pi_i m / L_i; with L_i equal to the size used at the first stage the design is self-weighting (weight X / (n m)).

#' Mean or proportion from survey data, with its design-based standard error
#'
#' @param y Values (for a proportion: 0/1, or TRUE/FALSE).
#' @param weights Sampling weights (default 1 for all).
#' @param strata Optional stratum of each respondent.
#' @param cluster Optional primary sampling unit (cluster) of each respondent; cluster labels are taken within strata.
#' @param fpc Optional population number of PSUs in each stratum, named by stratum (or one number without strata), for the
#'   finite population correction; leave NULL for sampling with replacement at the first stage.
#' @param type "mean" or "proportion".
#' @param conf_level Confidence level.
#' @return An `ss_result` with `estimate`, `se`, `lower`, `upper`, `df`, `n`, `n_psu`, `n_strata`, `design_effect`,
#'   `design_effect_weighting` (Kish), `effective_sample_size`, `sum_of_weights` and `inputs`.
#' @examples
#' set.seed(1)
#' d <- data.frame(village = rep(1:12, each = 8), stratum = rep(c("north", "south"), each = 48))
#' d$vaccinated <- rbinom(96, 1, plogis(rnorm(12, 1, 0.8))[d$village])
#' calc_survey_estimate(d$vaccinated, weights = rep(c(40, 55), each = 48), strata = d$stratum,
#'                      cluster = d$village, type = "proportion")
#' @export
calc_survey_estimate <- function(y, weights = NULL, strata = NULL, cluster = NULL, fpc = NULL,
                                 type = c("mean", "proportion"), conf_level = 0.95) {
  type <- match.arg(type)
  if (is.logical(y)) y <- as.numeric(y)
  if (!is.numeric(y) || length(y) < 2 || anyNA(y) || any(!is.finite(y))) stop("Give at least two values, none missing.")
  n <- length(y)
  if (type == "proportion" && any(!y %in% c(0, 1))) stop("For a proportion, every value must be 0 or 1.")
  if (is.null(weights)) weights <- rep(1, n)
  if (!is.numeric(weights) || length(weights) != n || anyNA(weights) || any(weights <= 0)) stop("Give one positive weight per respondent.")
  if (!is.numeric(conf_level) || length(conf_level) != 1 || is.na(conf_level) || conf_level <= 0.5 || conf_level >= 1)
    stop("The confidence level must be between 0.5 and 1.")
  h <- if (is.null(strata)) rep("All", n) else as.character(strata)
  if (length(h) != n || anyNA(h)) stop("Give one stratum per respondent.")
  psu <- if (is.null(cluster)) as.character(seq_len(n)) else as.character(cluster)
  if (length(psu) != n || anyNA(psu)) stop("Give one cluster per respondent.")
  psu <- paste(h, psu, sep = "\r")                         # clusters are nested in strata
  W <- sum(weights); est <- sum(weights * y) / W
  z <- weights * (y - est) / W
  zt <- tapply(z, psu, sum); ph <- tapply(h, psu, `[`, 1)
  nh <- table(ph)
  if (any(nh < 2)) stop(sprintf("Stratum %s has a single cluster; its variance cannot be estimated (combine it with a similar stratum).",
                                names(nh)[nh < 2][1]))
  f <- setNames(rep(0, length(nh)), names(nh))
  if (!is.null(fpc)) {
    if (is.null(names(fpc)) && length(fpc) == 1 && length(nh) == 1) names(fpc) <- names(nh)
    if (!is.numeric(fpc) || !all(names(nh) %in% names(fpc))) stop("Give the population number of clusters for every stratum (fpc).")
    Nh <- fpc[names(nh)]
    if (any(Nh < nh)) stop("A stratum has more sampled clusters than its population number (fpc).")
    f <- as.numeric(nh) / Nh; names(f) <- names(nh)
  }
  v <- sum(vapply(names(nh), function(s) {
    zs <- zt[ph == s]; m <- length(zs)
    (1 - f[[s]]) * m / (m - 1) * sum((zs - mean(zs))^2)
  }, 1))
  se <- sqrt(v)
  df <- length(zt) - length(nh)
  tq <- stats::qt(1 - (1 - conf_level) / 2, df)
  if (type == "proportion" && est > 0 && est < 1) {
    l <- stats::qlogis(est); sl <- se / (est * (1 - est))
    ci <- stats::plogis(l + c(-1, 1) * tq * sl)
  } else {
    ci <- est + c(-1, 1) * tq * se
  }
  s2 <- sum(weights * (y - est)^2) / W * n / (n - 1)
  deff <- if (s2 > 0) v / (s2 / n) else NA_real_
  deff_w <- n * sum(weights^2) / W^2
  new_ss_result(list(
    type = type, estimate = est, se = se, lower = ci[1], upper = ci[2], df = df, conf_level = conf_level,
    n = n, n_psu = length(zt), n_strata = length(nh), sum_of_weights = W,
    design_effect = deff, design_effect_weighting = deff_w,
    effective_sample_size = if (is.finite(deff) && deff > 0) n / deff else NA_real_,
    inputs = list(n = n, type = type, weights = if (all(weights == 1)) "none" else "given",
                  strata = if (is.null(strata)) "none" else "given", cluster = if (is.null(cluster)) "none" else "given",
                  fpc = if (is.null(fpc)) "none" else paste(fpc, collapse = ", "), conf_level = conf_level)
  ))
}

#' Two-stage selection: clusters with probability proportional to size, then a simple random sample inside each
#'
#' @param sizes Sizes (measures of size) of the clusters in the frame.
#' @param n_clusters Number of clusters to select.
#' @param per_cluster Units to select in each selected cluster.
#' @param seed Whole-number seed.
#' @param labels Optional cluster labels.
#' @param listed Optional number of units found when each cluster is listed (one per cluster in the frame; only the
#'   selected clusters' values are used). Defaults to `sizes`, which makes the design self-weighting.
#' @return An `ss_result` with the first-stage fields of [calc_survey_select_pps()] plus `per_cluster`, `total_sample`,
#'   `min_weight`, `max_weight`, `self_weighting` and `ht_total_units`; the selected units are `attr(result, "units")`.
#' @examples
#' calc_survey_select_two_stage(c(120, 340, 80, 560, 210, 150, 300, 95), n_clusters = 3, per_cluster = 5, seed = 1)
#' @export
calc_survey_select_two_stage <- function(sizes, n_clusters, per_cluster, seed, labels = NULL, listed = NULL) {
  if (!is.numeric(per_cluster) || length(per_cluster) != 1 || is.na(per_cluster) || per_cluster < 1 || per_cluster != round(per_cluster))
    stop("The number of units per cluster must be a whole number >= 1.")
  r <- calc_survey_select_pps(sizes, n_clusters, seed, labels)
  if (is.null(listed)) listed <- sizes
  if (!is.numeric(listed) || length(listed) != length(sizes) || anyNA(listed) || any(listed < 1) || any(listed != round(listed)))
    stop("Give the number of listed units (a whole number >= 1) for every cluster.")
  sel <- attr(r, "selection")
  # second stage drawn after the first, from a seed derived from the given one (the first stage is unchanged)
  units <- .rand_with_seed((seed * 7919 + 17) %% (2^31 - 1), {
    do.call(rbind, lapply(seq_len(nrow(sel)), function(i) {
      L <- listed[sel$position[i]]; m <- min(per_cluster, L)
      u <- sort(sample.int(L, m))
      p2 <- m / L
      data.frame(cluster = sel$unit[i], cluster_position = sel$position[i], listed_units = L, unit_number = u,
                 first_stage_probability = sel$inclusion_probability[i], second_stage_probability = p2,
                 inclusion_probability = sel$inclusion_probability[i] * p2,
                 design_weight = 1 / (sel$inclusion_probability[i] * p2), stringsAsFactors = FALSE)
    }))
  })
  r$per_cluster <- per_cluster
  r$total_sample <- nrow(units)
  r$min_weight <- min(units$design_weight); r$max_weight <- max(units$design_weight)
  r$self_weighting <- (r$max_weight - r$min_weight) < 1e-8 * r$max_weight
  r$ht_total_units <- sum(units$design_weight)
  r$method <- "two_stage"
  r$inputs$per_cluster <- per_cluster
  r$inputs$listed <- if (identical(listed, sizes)) "sizes" else "given"
  attr(r, "units") <- units
  .ss_call_record(r)   # the fields of the second stage are part of the result
  r
}
