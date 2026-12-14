# Teaching demos (WB-02, 11 Dec 2026): three simulations that show what the formulas of the other pages mean, each set beside the
# exact (theoretical) answer so the simulation can be seen to agree with it.
#
#   sampling distribution of the mean -- many samples of size n from a population (normal, skewed, binary or uniform); the means
#     spread with SD sigma / sqrt(n) (the standard error) and look more normal as n grows (the central limit theorem);
#   coverage of confidence intervals -- many samples, one interval each; the share that contains the true value is the coverage.
#     For a mean: the t interval has exactly the nominal coverage; z with the sample SD has 2 F_t(z; n - 1) - 1. For a proportion
#     the coverage of each method is computed exactly by summing the binomial probabilities of the outcomes whose interval
#     contains p (Newcombe 1998): the Wald interval falls short at small n or extreme p, Wilson and Agresti-Coull stay close,
#     Clopper-Pearson is at least nominal;
#   power by simulation -- many two-group trials analysed by the pooled two-sample t test; the share significant is the power,
#     beside stats::power.t.test() (Arnold et al. 2011).
#
# Every simulation is reproducible from its seed (.rand_with_seed(), R/calc_randomization.R).

.teach_check_seed <- function(seed) {
  if (!is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed)) stop("The seed must be a whole number.", call. = FALSE)
}

# population draws of each shape with the given mean and SD (or proportion p)
.teach_population <- function(k, population, mean, sd, p) {
  switch(population,
    normal = stats::rnorm(k, mean, sd),
    skewed = { s2 <- log(1 + sd^2 / mean^2); stats::rlnorm(k, log(mean) - s2 / 2, sqrt(s2)) },
    uniform = stats::runif(k, mean - sqrt(3) * sd, mean + sqrt(3) * sd),
    binary = stats::rbinom(k, 1, p))
}

.teach_skew <- function(x) { m <- mean(x); s <- sqrt(mean((x - m)^2)); if (s == 0) 0 else mean((x - m)^3) / s^3 }

#' Teaching demo: the sampling distribution of the mean
#'
#' Draws `n_samples` samples of size `n` from a population and returns the spread of their means beside the standard error
#' sigma / sqrt(n): the central limit theorem in numbers.
#'
#' @param population "normal", "skewed" (log-normal with the given mean and SD), "uniform" or "binary" (0/1 with probability `p`).
#' @param mean,sd Population mean and SD (not used for "binary"; the skewed population needs a positive mean).
#' @param p Proportion of 1s, for "binary".
#' @param n Size of each sample (1 to 10,000).
#' @param n_samples Number of samples (100 to 20,000; at most 2 million values in all).
#' @param seed Seed for the random draws.
#' @return An `ss_result` with the population mean and SD, `se_theory` (sigma / sqrt(n)), `mean_of_means`, `sd_of_means`, the
#'   skewness of the population and of the means, `share_within_1.96_se` and `inputs`; the means are `attr(result, "means")` and
#'   5,000 draws from the population `attr(result, "population_draws")`.
#' @examples
#' r <- calc_teach_sampling(population = "skewed", mean = 10, sd = 8, n = 30)
#' c(r$se_theory, r$sd_of_means)
#' @export
calc_teach_sampling <- function(population = c("normal", "skewed", "uniform", "binary"), mean = 50, sd = 10, p = 0.3, n = 10,
                                n_samples = 2000, seed = 1) {
  population <- match.arg(population)
  .teach_check_seed(seed)
  if (population == "binary") {
    .validate_unit_interval(p, "p")
    mu <- p; sigma <- sqrt(p * (1 - p)); skew_pop <- (1 - 2 * p) / sigma
  } else {
    .validate_number(mean, "mean")
    .validate_positive(sd, "sd")
    if (population == "skewed" && mean <= 0) stop("The skewed (log-normal) population needs a positive mean.", call. = FALSE)
    mu <- mean; sigma <- sd
    skew_pop <- switch(population, normal = 0, uniform = 0, skewed = { cv2 <- sd^2 / mean^2; (exp(log(1 + cv2)) + 2) * sqrt(cv2) })
  }
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n > 10000 || n != round(n)) stop("The sample size n must be a whole number from 1 to 10,000.", call. = FALSE)
  if (!is.numeric(n_samples) || length(n_samples) != 1 || is.na(n_samples) || n_samples < 100 || n_samples > 20000 || n_samples != round(n_samples))
    stop("The number of samples must be a whole number from 100 to 20,000.", call. = FALSE)
  if (n * n_samples > 2e6) stop("At most 2 million values in all: take fewer samples or a smaller n.", call. = FALSE)
  out <- .rand_with_seed(seed, {
    pop <- .teach_population(5000, population, mean, sd, p)
    x <- matrix(.teach_population(n * n_samples, population, mean, sd, p), nrow = n_samples)
    list(pop = pop, means = rowMeans(x))
  })
  means <- out$means
  se <- sigma / sqrt(n)
  res <- new_ss_result(list(
    population_mean = mu, population_sd = sigma, se_theory = se, mean_of_means = mean(means), sd_of_means = stats::sd(means),
    skewness_population = skew_pop, skewness_means = .teach_skew(means), skewness_means_theory = skew_pop / sqrt(n),
    share_within_1.96_se = mean(abs(means - mu) <= stats::qnorm(0.975) * se),
    inputs = list(population = population, mean = if (population == "binary") NA else mean, sd = if (population == "binary") NA else sd,
                  p = if (population == "binary") p else NA, n = n, n_samples = n_samples, seed = seed)))
  attr(res, "means") <- means
  attr(res, "population_draws") <- out$pop
  res
}

# interval limits for x successes of n, vectorized in x
.teach_prop_ci <- function(x, n, method, conf_level) {
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  ph <- x / n
  switch(method,
    wald = { h <- z * sqrt(ph * (1 - ph) / n); cbind(pmax(0, ph - h), pmin(1, ph + h)) },
    wilson = { c0 <- (ph + z^2 / (2 * n)) / (1 + z^2 / n); h <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2)) / (1 + z^2 / n); cbind(c0 - h, c0 + h) },
    agresti_coull = { nt <- n + z^2; pt <- (x + z^2 / 2) / nt; h <- z * sqrt(pt * (1 - pt) / nt); cbind(pmax(0, pt - h), pmin(1, pt + h)) },
    exact = { a <- (1 - conf_level) / 2
      cbind(ifelse(x == 0, 0, stats::qbeta(a, x, n - x + 1)), ifelse(x == n, 1, stats::qbeta(1 - a, x + 1, n - x))) })
}

#' Teaching demo: how often confidence intervals contain the true value
#'
#' Draws `n_intervals` samples, computes a confidence interval from each and counts how many contain the true value, beside the
#' exact coverage of the method.
#'
#' @param indicator "mean" or "proportion".
#' @param method For a mean: "t" (the t interval) or "z" (1.96 x the sample SD / sqrt(n), which falls short for small n). For a
#'   proportion: "wald", "wilson", "agresti_coull" or "exact" (Clopper-Pearson).
#' @param true_value The true mean or proportion.
#' @param sd The population SD (for a mean).
#' @param n Sample size of each sample.
#' @param conf_level Confidence level.
#' @param n_intervals Number of samples (and intervals), 20 to 20,000.
#' @param seed Seed for the random draws.
#' @return An `ss_result` with `coverage_simulated`, `coverage_exact`, `n_missed`, `n_intervals`, `mean_width` and `inputs`; the
#'   intervals (estimate, lower, upper, covers) are `attr(result, "intervals")`.
#' @references Newcombe RG. Two-sided confidence intervals for the single proportion: comparison of seven methods. Stat Med
#'   1998;17:857-872.
#' @examples
#' calc_teach_coverage("proportion", "wald", true_value = 0.1, n = 30)$coverage_exact
#' @export
calc_teach_coverage <- function(indicator = c("mean", "proportion"), method = NULL, true_value = NULL, sd = 10, n = 20,
                                conf_level = 0.95, n_intervals = 100, seed = 1) {
  indicator <- match.arg(indicator)
  .teach_check_seed(seed)
  .validate_unit_interval(conf_level, "conf_level")
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2 || n > 100000 || n != round(n)) stop("The sample size n must be a whole number from 2 to 100,000.", call. = FALSE)
  if (!is.numeric(n_intervals) || length(n_intervals) != 1 || is.na(n_intervals) || n_intervals < 20 || n_intervals > 20000 || n_intervals != round(n_intervals))
    stop("The number of intervals must be a whole number from 20 to 20,000.", call. = FALSE)
  if (indicator == "mean") {
    if (is.null(method)) method <- "t"
    method <- match.arg(method, c("t", "z"))
    if (is.null(true_value)) true_value <- 50
    .validate_number(true_value, "true_value")
    .validate_positive(sd, "sd")
    if (n * n_intervals > 2e6) stop("At most 2 million values in all: fewer intervals or a smaller n.", call. = FALSE)
    x <- .rand_with_seed(seed, matrix(stats::rnorm(n * n_intervals, true_value, sd), nrow = n_intervals))
    est <- rowMeans(x); s <- sqrt(rowSums((x - est)^2) / (n - 1))
    q <- if (method == "t") stats::qt(1 - (1 - conf_level) / 2, n - 1) else stats::qnorm(1 - (1 - conf_level) / 2)
    lo <- est - q * s / sqrt(n); hi <- est + q * s / sqrt(n)
    exact <- if (method == "t") conf_level else 2 * stats::pt(q, n - 1) - 1
  } else {
    if (is.null(method)) method <- "wald"
    method <- match.arg(method, c("wald", "wilson", "agresti_coull", "exact"))
    if (is.null(true_value)) true_value <- 0.3
    .validate_unit_interval(true_value, "true_value")
    xs <- .rand_with_seed(seed, stats::rbinom(n_intervals, n, true_value))
    ci <- .teach_prop_ci(xs, n, method, conf_level)
    est <- xs / n; lo <- ci[, 1]; hi <- ci[, 2]
    all_x <- 0:n
    ca <- .teach_prop_ci(all_x, n, method, conf_level)
    exact <- sum(stats::dbinom(all_x, n, true_value)[ca[, 1] <= true_value & ca[, 2] >= true_value])
  }
  covers <- lo <= true_value & hi >= true_value
  res <- new_ss_result(list(
    coverage_simulated = mean(covers), coverage_exact = exact, n_missed = sum(!covers), n_intervals = n_intervals,
    mean_width = mean(hi - lo), mc_se = sqrt(exact * (1 - exact) / n_intervals),
    inputs = list(indicator = indicator, method = method, true_value = true_value, sd = if (indicator == "mean") sd else NA, n = n,
                  conf_level = conf_level, n_intervals = n_intervals, seed = seed)))
  attr(res, "intervals") <- data.frame(estimate = est, lower = lo, upper = hi, covers = covers)
  res
}

#' Teaching demo: power by simulation
#'
#' Simulates `n_sims` two-group trials with normal outcomes, a true difference of `d` SDs and `n` per group, analysed by the pooled
#' two-sample t test, and returns the share significant beside the power from [stats::power.t.test()].
#'
#' @param d True difference between the group means, in SDs (0 shows the type I error rate).
#' @param n Participants per group (2 to 5,000).
#' @param alpha Significance level (two-sided).
#' @param n_sims Number of simulated trials (100 to 20,000; at most 4 million values per group).
#' @param seed Seed for the random draws.
#' @return An `ss_result` with `power_simulated`, its Monte Carlo SE `mc_se`, `power_formula`, `n_significant`, `n_sims`, `critical_t`
#'   and `inputs`; the t statistics are `attr(result, "t")`.
#' @references Arnold BF, Hogan DR, Colford JM, Hubbard AE. Simulation methods to estimate design power: an overview for applied
#'   research. BMC Med Res Methodol 2011;11:94.
#' @examples
#' calc_teach_power(d = 0.5, n = 64)[c("power_simulated", "power_formula")]
#' @export
calc_teach_power <- function(d = 0.5, n = 64, alpha = 0.05, n_sims = 2000, seed = 1) {
  .teach_check_seed(seed)
  .validate_number(d, "d")
  if (abs(d) > 10) stop("d must be between -10 and 10 SDs.", call. = FALSE)
  .validate_unit_interval(alpha, "alpha")
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2 || n > 5000 || n != round(n)) stop("The number per group must be a whole number from 2 to 5,000.", call. = FALSE)
  if (!is.numeric(n_sims) || length(n_sims) != 1 || is.na(n_sims) || n_sims < 100 || n_sims > 20000 || n_sims != round(n_sims))
    stop("The number of simulated trials must be a whole number from 100 to 20,000.", call. = FALSE)
  if (n * n_sims > 4e6) stop("At most 4 million values per group: fewer trials or a smaller n.", call. = FALSE)
  tt <- .rand_with_seed(seed, {
    a <- matrix(stats::rnorm(n * n_sims), nrow = n_sims)
    b <- matrix(stats::rnorm(n * n_sims, d), nrow = n_sims)
    ma <- rowMeans(a); mb <- rowMeans(b)
    sp2 <- (rowSums((a - ma)^2) + rowSums((b - mb)^2)) / (2 * n - 2)
    (mb - ma) / sqrt(sp2 * 2 / n)
  })
  crit <- stats::qt(1 - alpha / 2, 2 * n - 2)
  sig <- abs(tt) > crit
  pw <- if (d == 0) alpha else stats::power.t.test(n = n, delta = abs(d), sd = 1, sig.level = alpha, strict = TRUE)$power
  res <- new_ss_result(list(
    power_simulated = mean(sig), mc_se = sqrt(mean(sig) * (1 - mean(sig)) / n_sims), power_formula = pw,
    n_significant = sum(sig), n_sims = n_sims, critical_t = crit, ncp = d / sqrt(2 / n),
    inputs = list(d = d, n = n, alpha = alpha, n_sims = n_sims, seed = seed)))
  attr(res, "t") <- tt
  res
}
