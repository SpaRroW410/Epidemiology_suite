# Reference-scaled average bioequivalence for highly variable drugs (CHECKLIST TRIAL-32, built 30 Nov 2026): the EMA's widened
# limits (ABEL) and the FDA's reference-scaled test (RSABE), for the replicate designs 2x2x4 (four periods, two sequences), 2x3x3
# (partial replicate, three sequences) and 2x2x3 (three periods, two sequences). Neither test has a closed form for its power, so
# the power is a simulation, and the sample size the smallest balanced n whose simulated power reaches the target.
#
# The simulation is transcribed from the source of PowerTOST 1.5.7 (Labes D, Schuetz H, Lang B; GPL; read in full: power.scABEL1(),
# .pwr.ABEL.ANOVA(), power.RSABE(), .pwr.SABE.isc(), the regulatory constants and the sample-size search), not called: it draws the
# study's summary statistics instead of subjects -- the log point estimate ~ N(mu, sdm), the pooled intra-subject variance and the
# reference variance each as a scaled chi-square -- and applies each regulator's decision rule to the draws:
#   ABEL (EMA): if the reference's within-subject variance s2wR is at most log(1 + 0.3^2), the usual 80-125% limits apply; above it
#     the limits are +/- 0.76 sqrt(s2wR) on the log scale, capped at CVwR = 50%; the 90% CI must lie inside them and the point
#     estimate inside 80-125% (ANOVA evaluation).
#   RSABE (FDA): above CVwR = 30% the 95% upper bound of (mu_T - mu_R)^2 - theta s2wR (Howe's approximation, with the
#     bias-corrected estimate of (mu_T - mu_R)^2) must be at most 0, theta = (log(1.25) / 0.25)^2, and the point estimate inside
#     80-125%; at or below 30% the usual 90% CI test applies.
# With the same seed (123456) the draws are PowerTOST's, so the power equals power.scABEL() and power.RSABE() exactly (the tests
# compare them when PowerTOST is installed; it is used only to check, as in calc_closed_forms_tost.R).

.sbe_const <- function(method) {
  if (method == "abel") list(CVswitch = 0.3, r_const = 0.76, CVcap = 0.5)
  else list(CVswitch = 0.3, r_const = log(1.25) / 0.25, CVcap = Inf)
}

.sbe_nvec <- function(n, seqs) {
  q <- n %/% seqs; r <- n %% seqs
  c(rep.int(q + 1L, r), rep.int(q, seqs - r))
}

.sbe_power <- function(n, method, design, CVwT, CVwR, theta0, theta1, theta2, alpha, nsims, seed) {
  cst <- .sbe_const(method)
  s2wT <- log(1 + CVwT^2); s2wR <- log(1 + CVwR^2)
  seqs <- switch(design, "2x3x3" = 3L, 2L)
  nv <- .sbe_nvec(as.integer(round(n)), seqs); n <- sum(nv)
  mlog <- log(theta0)
  s2switch <- log(1 + cst$CVswitch^2); s2cap <- log(1 + cst$CVcap^2)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(old)) rm(list = ".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed)
  if (method == "abel") {
    # ANOVA evaluation (PowerTOST::power.scABEL1 and .pwr.ABEL.ANOVA)
    bkni <- switch(design, "2x3x3" = 1/6, "2x2x4" = 1/4, 3/8)
    C2 <- sum(1 / nv) * bkni
    df <- switch(design, "2x3x3" = 2 * n - 3, "2x2x4" = 3 * n - 4, 2 * n - 3)
    if (design == "2x2x3") { dfTT <- nv[1] - 1; dfRR <- nv[2] - 1 }
    else { dfRR <- n - 2; dfTT <- dfRR }
    Emse <- switch(design, "2x3x3" = (s2wT + 2 * s2wR) / 3, "2x2x4" = (s2wT + s2wR) / 2,
                   (nv[1] * (2 * s2wT + s2wR) / 3 + nv[2] * (s2wT + 2 * s2wR) / 3) / n)
    sdm <- sqrt(Emse * C2)
    tcrit <- stats::qt(1 - alpha, df); capABEL <- sqrt(s2cap) * cst$r_const
    means <- stats::rnorm(nsims, mean = mlog, sd = sdm)
    s2wRs <- s2wR * stats::rchisq(nsims, dfRR) / dfRR
    s2wTs <- s2wT * stats::rchisq(nsims, dfTT) / dfTT
    if (design == "2x3x3") { mses_ABE <- Emse * stats::rchisq(nsims, df) / df; mses <- (s2wTs + 2 * s2wRs) / 3 }
    if (design == "2x2x4") { mses_ABE <- Emse * stats::rchisq(nsims, df) / df; mses <- (mses_ABE + (s2wTs + s2wRs) / 2) / 2 }
    if (design == "2x2x3") {
      mses_ABE <- Emse * stats::rchisq(nsims, df) / df
      mses <- 0.5 * mses_ABE + 0.5 * ((dfTT + 1) * (2 * s2wTs + s2wRs) / 3 + (dfRR + 1) * (s2wTs + 2 * s2wRs) / 3) / (dfTT + dfRR + 2)
    }
    uABEL <- sqrt(s2wRs) * cst$r_const; lABEL <- -uABEL
    uABEL[s2wRs > s2cap] <- capABEL; lABEL[s2wRs > s2cap] <- -capABEL
    hw <- tcrit * sqrt(C2 * mses); lCL <- means - hw; uCL <- means + hw
    BE <- (lABEL <= lCL) & (uCL <= uABEL)
    if (s2wR <= log(1 + 0.2^2)) { hw <- tcrit * sqrt(C2 * mses_ABE); lCL <- means - hw; uCL <- means + hw }
    BEABE <- (log(theta1) <= lCL) & (uCL <= log(theta2))
    BE <- ifelse(s2wRs > s2switch, BE, BEABE)
  } else {
    # FDA: intra-subject-contrast evaluation (PowerTOST::power.RSABE and .pwr.SABE.isc, test "fda")
    if (design == "2x3x3") { df <- n - 3; dfRR <- n - 3; Emse <- s2wT + s2wR / 2 }
    if (design == "2x2x4") { df <- n - 2; dfRR <- n - 2; Emse <- (s2wT + s2wR) / 2 }
    if (design == "2x2x3") {
      df <- n - 2; dfTT <- nv[1] - 1; dfRR <- nv[2] - 1
      Emse <- (dfRR * (s2wT + s2wR / 2) + dfTT * (s2wT / 2 + s2wR)) / (dfRR + dfTT)
    }
    C3 <- sum(1 / nv) / seqs^2
    sdm <- sqrt(Emse * C3)
    tval <- stats::qt(1 - alpha, df); chisqval <- stats::qchisq(1 - alpha, dfRR); r2const <- cst$r_const^2
    pes <- stats::rnorm(nsims, mean = mlog, sd = sdm)
    sd2s <- Emse * C3 * stats::rchisq(nsims, df) / df
    s2wRs <- s2wR * stats::rchisq(nsims, dfRR) / dfRR
    SEs <- sqrt(sd2s); hw <- tval * SEs; lCL <- pes - hw; uCL <- pes + hw
    BE_ABE <- (log(theta1) <= lCL) & (uCL <= log(theta2))
    Em <- pes^2 - SEs^2; Es <- r2const * s2wRs; Cm <- (abs(pes) + hw)^2; Cs <- Es * dfRR / chisqval
    BE_RSABE <- (Em - Es + sqrt((Cm - Em)^2 + (Cs - Es)^2)) <= 0
    BE <- ifelse(s2wRs > s2switch, BE_RSABE, BE_ABE)
  }
  BEpe <- (if (method == "abel") means else pes) >= log(theta1) & (if (method == "abel") means else pes) <= log(theta2)
  sum(BE & BEpe) / nsims
}

#' Sample size for a reference-scaled bioequivalence study of a highly variable drug (EMA ABEL or FDA RSABE)
#'
#' Finds the smallest balanced number of subjects whose simulated power reaches the target, for a replicate crossover design.
#' EMA: average bioequivalence with expanding limits (ABEL), above a reference CV of 30% the limits widen to at most 69.84-143.19%.
#' FDA: reference-scaled average bioequivalence (RSABE). Both also require the point estimate inside 80-125%.
#' The power is a simulation of the study's summary statistics, drawn with the seed given, so the result is reproducible.
#'
#' @param method "abel" (EMA) or "rsabe" (FDA)
#' @param cv Intra-subject CV of the test formulation (and of the reference when `cv_ref` is NULL), on the log scale (> 0)
#' @param cv_ref Intra-subject CV of the reference, if different (NULL: the same as `cv`)
#' @param theta0 Assumed true test/reference ratio (default 0.9)
#' @param theta1 Lower limit for the point estimate and the conventional limit (default 0.8; the upper one is 1 / theta1)
#' @param design "2x2x4" (four-period full replicate), "2x3x3" (partial replicate) or "2x2x3" (three-period full replicate)
#' @param alpha Significance level, one-sided (default 0.05, a 90% interval)
#' @param power Desired power
#' @param nsims Number of simulated studies per step (default 100,000; the simulation error of a power near 0.8 is about 0.0013)
#' @param seed Random seed (default 123456, the one PowerTOST uses)
#' @param n Optional: a fixed number of subjects, to get the power instead of the sample size
#' @return list(n_total, n_per_sequence, achieved_power, limits (ABEL: the limits at the reference CV), inputs)
#' @examples
#' calc_scaled_be("abel", cv = 0.4, theta0 = 0.9, design = "2x2x4")
#' @export
calc_scaled_be <- function(method = c("abel", "rsabe"), cv, cv_ref = NULL, theta0 = 0.9, theta1 = 0.8,
                           design = c("2x2x4", "2x3x3", "2x2x3"), alpha = 0.05, power = 0.8, nsims = 1e5, seed = 123456, n = NULL) {
  method <- match.arg(method); design <- match.arg(design)
  .validate_positive(cv, "cv"); if (is.null(cv_ref)) cv_ref <- cv else .validate_positive(cv_ref, "cv_ref")
  .validate_positive(theta0, "theta0"); .validate_unit_interval(theta1, "theta1")
  theta2 <- 1 / theta1
  if (!(theta0 > theta1 && theta0 < theta2)) stop("theta0 must lie strictly between theta1 and 1 / theta1.")
  .validate_unit_interval(alpha, "alpha"); .validate_unit_interval(power, "power")
  if (!is.numeric(nsims) || length(nsims) != 1 || is.na(nsims) || nsims < 1000 || nsims > 1e7) stop("nsims must be between 1,000 and 10,000,000.")
  seqs <- switch(design, "2x3x3" = 3L, 2L)
  pw <- function(m) .sbe_power(m, method, design, cv, cv_ref, theta0, theta1, theta2, alpha, nsims, seed)
  nmin <- 6L
  if (!is.null(n)) {
    if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < nmin) stop("n must be a number of at least 6.")
    n_found <- as.integer(round(n)); p <- pw(n_found)
  } else {
    n_found <- as.integer(seqs * ceiling(nmin / seqs)); p <- pw(n_found)
    if (p < power) {
      lo <- n_found
      repeat {                                      # double until the target is reached
        hi <- as.integer(seqs * ceiling(lo * 1.6 / seqs)); ph <- pw(hi)
        if (ph >= power) break
        lo <- hi
        if (lo > 2000) stop("No feasible design found below 2,000 subjects -- the assumed ratio is too close to the limits for this CV.")
      }
      while (hi - lo > seqs) {                      # bisection on multiples of the number of sequences
        mid <- as.integer(seqs * round((lo + hi) / 2 / seqs)); if (mid <= lo || mid >= hi) break
        if (pw(mid) >= power) hi <- mid else lo <- mid
      }
      n_found <- hi
      p <- pw(n_found)
      # PowerTOST's own final step: go down while the power still reaches the target (the simulated power is not exactly monotone)
      while (n_found - seqs >= nmin && pw(n_found - seqs) >= power) { n_found <- n_found - seqs; p <- pw(n_found) }
    }
  }
  limits <- NULL
  if (method == "abel") {
    cst <- .sbe_const("abel"); cvr <- min(cv_ref, cst$CVcap)
    limits <- if (cv_ref <= cst$CVswitch) c(theta1, theta2) else { w <- exp(cst$r_const * sqrt(log(1 + cvr^2))); c(1 / w, w) }
  }
  nv <- .sbe_nvec(n_found, seqs)
  new_ss_result(list(n_total = n_found, n_per_sequence = nv, achieved_power = p, limits = limits,
                     inputs = list(method = method, cv = cv, cv_ref = cv_ref, theta0 = theta0, theta1 = theta1, design = design,
                                   alpha = alpha, power = power, nsims = nsims, seed = seed, n = n)))
}
