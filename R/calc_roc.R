# Pure calculation function for a single ROC curve's AUC sample size. No
# Shiny dependency here so this is directly unit-testable (see
# tests/testthat). The Obuchowski formulas are written out in calc_closed_forms_pwr.R and
# equal pROC::power.roc.test() (the tests compare them).

#' Sample size to detect that a single test's AUC differs from chance (0.5)
#'
#' Obuchowski's sample size (equal to pROC::power.roc.test()) for the one-ROC-curve case (Obuchowski et
#' al. 2004, formulas 2 and 3). Solves the number of cases (subjects with
#' the target condition) needed given the expected AUC, then the number of
#' controls via the case:control ratio (kappa).
#'
#' @param auc Expected AUC of the test (0.5, 1) -- must be better than chance
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param kappa Ratio of controls to cases (> 0); 1 = equal allocation
#' @return list(n_cases, n_controls, n_total, inputs)
#' @examples
#' calc_roc_auc(auc = 0.73, alpha = 0.05, power = 0.95, kappa = 1.7)
#' @export
calc_roc_auc <- function(auc, alpha = 0.05, power = 0.8, kappa = 1) {
  if (!is.numeric(auc) || length(auc) != 1 || is.na(auc) || auc <= 0.5 || auc >= 1) {
    stop("auc must be a single number strictly between 0.5 and 1.")
  }
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  .validate_positive(kappa, "kappa")

  res <- .cf_pwr_roc_auc(auc = auc, sig.level = alpha, power = power, kappa = kappa)

  n_cases <- ceiling(res$ncases)
  n_controls <- ceiling(res$ncontrols)

  new_ss_result(list(
    n_cases = n_cases,
    n_controls = n_controls,
    n_total = n_cases + n_controls,
    inputs = list(auc = auc, alpha = alpha, power = power, kappa = kappa)
  ))
}

#' Sample size to compare two correlated (paired) ROC curves' AUCs
#'
#' Obuchowski & McClish's sample size (equal to pROC::power.roc.test()) for the two-ROC-curve case with a list
#' of binormal parameters (no empirical ROC curve needed) -- Obuchowski &
#' McClish (1997)'s method for comparing two AUCs measured on the same
#' subjects (e.g. two diagnostic tests applied to the same patients).
#' Each curve's shape is described by its own binormal A/B parameters
#' (see e.g. Metz 1978); the correlation between the two tests' results
#' is given separately for the diseased ("cases") and non-diseased
#' ("controls") subgroups, since it need not be the same in both. An
#' optional partial-AUC region (restricted to a false-positive-rate
#' range) can be specified via the fpr* arguments; omitting them
#' compares the FULL AUC of each curve.
#'
#' @param A1,B1 Binormal parameters for ROC curve 1
#' @param A2,B2 Binormal parameters for ROC curve 2
#' @param rn Correlation between the two tests' results in controls (non-diseased)
#' @param ra Correlation between the two tests' results in cases (diseased)
#' @param delta The AUC (or partial-AUC) difference between the two curves to detect (!= 0)
#' @param alpha Significance level (0,1)
#' @param power Desired power (0,1)
#' @param kappa Ratio of controls to cases (> 0); 1 = equal allocation
#' @param fpr11,fpr12 Upper/lower FPR bounds for curve 1's partial AUC (both NULL = full AUC)
#' @param fpr21,fpr22 Upper/lower FPR bounds for curve 2's partial AUC (both NULL = full AUC)
#' @return list(n_cases, n_controls, n_total, inputs)
#' @examples
#' calc_compare_two_aucs(A1 = 2.6, B1 = 1, A2 = 1.9, B2 = 1, rn = 0.6, ra = 0.6, delta = 0.037, 
#'     alpha = 0.05, power = 0.8, fpr11 = 0, fpr12 = 0.2, fpr21 = 0, fpr22 = 0.2)
#' @export
calc_compare_two_aucs <- function(A1, B1, A2, B2, rn, ra, delta,
                                   alpha = 0.05, power = 0.8, kappa = 1,
                                   fpr11 = NULL, fpr12 = NULL, fpr21 = NULL, fpr22 = NULL) {
  .validate_number(A1, "A1"); .validate_positive(B1, "B1")
  .validate_number(A2, "A2"); .validate_positive(B2, "B2")
  if (!is.numeric(rn) || length(rn) != 1 || is.na(rn) || rn < -1 || rn > 1) {
    stop("rn must be a single number in [-1, 1].")
  }
  if (!is.numeric(ra) || length(ra) != 1 || is.na(ra) || ra < -1 || ra > 1) {
    stop("ra must be a single number in [-1, 1].")
  }
  if (!is.numeric(delta) || length(delta) != 1 || is.na(delta) || delta == 0) {
    stop("delta must be a single non-zero number.")
  }
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  .validate_positive(kappa, "kappa")

  fpr_args <- list(fpr11 = fpr11, fpr12 = fpr12, fpr21 = fpr21, fpr22 = fpr22)
  fpr_given <- !vapply(fpr_args, is.null, logical(1))
  if (any(fpr_given) && !all(fpr_given)) {
    stop("fpr11, fpr12, fpr21, and fpr22 must be either all provided (partial AUC) or all omitted (full AUC).")
  }

  if (all(fpr_given)) {
    for (nm in names(fpr_args)) {
      if (!is.numeric(fpr_args[[nm]]) || length(fpr_args[[nm]]) != 1 || is.na(fpr_args[[nm]]) ||
            fpr_args[[nm]] < 0 || fpr_args[[nm]] > 1) {
        stop(sprintf("%s must be a single number in [0, 1].", nm))
      }
    }
  }

  res <- .cf_pwr_roc_two(A1 = A1, B1 = B1, A2 = A2, B2 = B2, rn = rn, ra = ra, delta = delta, sig.level = alpha, power = power,
                         kappa = kappa, fpr11 = fpr11, fpr12 = fpr12, fpr21 = fpr21, fpr22 = fpr22)

  n_cases <- ceiling(res$ncases)
  n_controls <- ceiling(res$ncontrols)

  new_ss_result(list(
    n_cases = n_cases,
    n_controls = n_controls,
    n_total = n_cases + n_controls,
    inputs = list(A1 = A1, B1 = B1, A2 = A2, B2 = B2, rn = rn, ra = ra, delta = delta,
                  alpha = alpha, power = power, kappa = kappa,
                  fpr11 = fpr11, fpr12 = fpr12, fpr21 = fpr21, fpr22 = fpr22)
  ))
}

#' Sample size to compare two independent (unpaired) AUCs
#'
#' Two diagnostic tests (or one test in two populations) each studied in its
#' own sample of cases and controls, compared by a two-sided z test of the
#' difference of the two empirical AUCs. The variance of an AUC is Hanley &
#' McNeil's (1982), with Q1 = A / (2 - A) and Q2 = 2A^2 / (1 + A); per case,
#' with kappa controls per case,
#' V(A) = (Q1 - A^2) / kappa + (Q2 - A^2). With independent samples the
#' covariance term is 0, so
#' n_cases = (z_{1-alpha/2} sqrt(2 V(Abar)) + z_{1-beta} sqrt(V(A1) + V(A2)))^2 / (A2 - A1)^2,
#' with Abar = (A1 + A2) / 2 under the null, in each of the two samples.
#'
#' @param auc1,auc2 Expected AUCs of the two tests, each in (0.5, 1), different
#' @param alpha Two-sided significance level (0,1)
#' @param power Desired power (0,1)
#' @param kappa Ratio of controls to cases in each sample (> 0)
#' @return A `ss_result` list: n_cases and n_controls (in EACH sample),
#'   n_per_sample, n_total (both samples), inputs.
#' @references Hanley JA, McNeil BJ. The meaning and use of the area under a
#'   receiver operating characteristic (ROC) curve. Radiology 1982;143:29-36.
#'   doi:10.1148/radiology.143.1.7063747. The variance as written in Emir B et
#'   al. BMC Med Res Methodol 2026;26:(equations 17-18).
#'   doi:10.1186/s12874-026-02768-6
#' @examples
#' calc_compare_two_aucs_unpaired(auc1 = 0.7, auc2 = 0.8)
#' calc_compare_two_aucs_unpaired(auc1 = 0.7, auc2 = 0.8, kappa = 2)
#' @export
calc_compare_two_aucs_unpaired <- function(auc1, auc2, alpha = 0.05, power = 0.8, kappa = 1) {
  ok_auc <- function(a) is.numeric(a) && length(a) == 1 && !is.na(a) && a > 0.5 && a < 1
  if (!ok_auc(auc1)) stop("auc1 must be a single number strictly between 0.5 and 1.", call. = FALSE)
  if (!ok_auc(auc2)) stop("auc2 must be a single number strictly between 0.5 and 1.", call. = FALSE)
  if (abs(auc1 - auc2) < 1e-9) stop("auc1 and auc2 must differ (no difference to detect).", call. = FALSE)
  .validate_unit_interval(alpha, "alpha")
  .validate_unit_interval(power, "power")
  .validate_positive(kappa, "kappa")
  v <- function(a) (a / (2 - a) - a^2) / kappa + (2 * a^2 / (1 + a) - a^2)
  abar <- (auc1 + auc2) / 2
  n <- (stats::qnorm(1 - alpha / 2) * sqrt(2 * v(abar)) + stats::qnorm(power) * sqrt(v(auc1) + v(auc2)))^2 /
    (auc2 - auc1)^2
  n_cases <- .ceil_tol(n)
  n_controls <- .ceil_tol(kappa * n_cases)
  new_ss_result(list(
    n_cases = n_cases, n_controls = n_controls, n_per_sample = n_cases + n_controls,
    n_total = 2 * (n_cases + n_controls), n_cases_exact = n,
    inputs = list(auc1 = auc1, auc2 = auc2, alpha = alpha, power = power, kappa = kappa)
  ))
}
