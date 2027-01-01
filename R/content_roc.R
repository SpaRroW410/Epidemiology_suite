# Metadata for the ROC / AUC module: formula text, plain-language
# explanation, worked example, and citation. Content is data, rendered
# generically by mod_roc.R (SDD 4.2: "content is data, not hardcoded UI").

roc_content <- list(
  single_auc = list(
    title = "Single ROC AUC vs. Chance (0.5)",
    formula_latex = paste0(
      "$$n_{cases} \\text{ solved from Obuchowski et al. (2004), formulas 2 \\& 3; } ",
      "n_{controls} = \\kappa \\times n_{cases}$$"
    ),
    explanation = paste(
      "Use this to size a study testing whether a diagnostic test's area",
      "under the ROC curve (AUC) is significantly better than chance",
      "(AUC = 0.5) -- a global test of whether the test discriminates",
      "diseased from non-diseased subjects at all.",
      "",
      "- **auc** - the AUC you expect the test to achieve (must exceed",
      "  0.5; e.g. 0.7-0.8 fair, 0.8-0.9 good, >0.9 excellent",
      "  discrimination, per common conventions).",
      "- **alpha, power** - as elsewhere.",
      "- **kappa** - the ratio of controls to cases (1 = equal",
      "  allocation); useful when the condition is rare and controls are",
      "  easier to recruit than cases.",
      "",
      "This calculator returns the number of *cases* (subjects with the",
      "condition) and *controls* (without it) needed -- not a simple",
      "total, since AUC studies need both groups represented.",
      sep = "\n"
    ),
    worked_example = paste(
      "Worked from pROC's own example data (the aSAH dataset, S100B",
      "biomarker, observed AUC = 0.73): wanting to detect this AUC with",
      "95% power at alpha = 0.05, with 1.7 controls per case (kappa =",
      "1.7), this calculator returns 30 cases and 51 controls (81 total)",
      "-- matching pROC's own computed answer (29.67/50.44) after",
      "rounding up.",
      sep = "\n"
    ),
    citation = paste(
      "Obuchowski NA, Lieber ML, Wians FH Jr. ROC curves in clinical",
      "chemistry: uses, misuses, and possible solutions. Clin Chem.",
      "2004;50(7):1118-1125. (formulas 2 and 3, as implemented by",
      "pROC::power.roc.test)."
    ),
    backend = "closed form written out in the app, equal to pROC::power.roc.test() (compared with the package in the tests; the package is not a dependency)"
  ),

  compare_two_aucs = list(
    title = "Compare Two Correlated (Paired) ROC AUCs",
    formula_latex = paste0(
      "$$N \\text{ solved from Obuchowski \\& McClish (1997), formulas 2 \\& 3, ",
      "given binormal parameters } A_1,B_1,A_2,B_2 \\text{ and correlations } r_n, r_a$$"
    ),
    explanation = paste(
      "Use this to size a study comparing whether TWO diagnostic tests'",
      "AUCs differ, when both tests are applied to the SAME subjects",
      "(paired/correlated design) -- e.g. comparing a new biomarker",
      "against an existing one on the same patient cohort.",
      "",
      "Each ROC curve's shape is described by its own **binormal",
      "parameters A and B** (the standard way to parameterize an ROC",
      "curve's shape without needing raw patient-level data) -- if you",
      "only know each test's AUC, B=1 (the equal-variance/standard",
      "binormal case) and A = qnorm(AUC) x sqrt(2) recovers A from AUC.",
      "",
      "- **A1, B1 / A2, B2** - binormal shape parameters for curve 1/2.",
      "- **rn** - correlation between the two tests' results in",
      "  CONTROLS (non-diseased subjects).",
      "- **ra** - correlation between the two tests' results in CASES",
      "  (diseased subjects) -- can differ from rn.",
      "- **delta** - the AUC difference between the two curves you want",
      "  to detect.",
      "- **kappa** - the ratio of controls to cases.",
      "- **Partial AUC (optional)** - restrict the comparison to a false-",
      "  positive-rate (1-specificity) range via the FPR bounds for each",
      "  curve; leave blank to compare the FULL AUC of each curve.",
      sep = "\n"
    ),
    worked_example = paste(
      "Obuchowski & McClish (1997)'s own Example 2 (reproduced exactly",
      "as pROC's own documentation example): A1=2.6, B1=1, A2=1.9, B2=1,",
      "rn=ra=0.6, comparing a PARTIAL AUC restricted to the FPR range",
      "[0, 0.2] for both curves, delta=0.037, alpha=0.05, target power=",
      "0.80. This calculator's underlying computation gives ncases =",
      "ncontrols = 107.02 (this calculator rounds UP to 108/108, 216",
      "total, per this app's own always-round-up convention for a",
      "REQUIRED sample size -- the package's own documentation examples",
      "simply illustrate with the nearest whole number, 107, since 107.02",
      "is only marginally above it). Comparing the FULL AUC of the same",
      "two curves instead (omitting the partial-AUC FPR bounds) needs",
      "substantially more: 166 cases and 166 controls (332 total) --",
      "confirmed self-consistent via a round-trip power check at that n",
      "(power = 0.8004, matching the 0.80 target).",
      sep = "\n"
    ),
    citation = paste(
      "Obuchowski NA, McClish DK. Sample size determination for",
      "diagnostic accuracy studies involving binormal ROC curve",
      "indices. Stat Med. 1997;16(13):1529-1542."
    ),
    backend = "closed form written out in the app, equal to pROC::power.roc.test() (list/binormal-parameter method) (compared with the package in the tests; the package is not a dependency)"
  ),

  unpaired = list(
    title = "Compare Two Independent (Unpaired) ROC AUCs",
    formula_latex = paste0(
      "$$V(A) = \\frac{Q_1 - A^2}{\\kappa} + (Q_2 - A^2), \\qquad Q_1 = \\frac{A}{2-A}, \\quad Q_2 = \\frac{2A^2}{1+A}$$",
      "$$n_{cases} = \\frac{\\left(z_{1-\\alpha/2}\\sqrt{2V(\\bar A)} + z_{1-\\beta}\\sqrt{V(A_1) + V(A_2)}\\right)^2}{(A_2 - A_1)^2}, ",
      "\\qquad \\bar A = \\frac{A_1 + A_2}{2}$$"
    ),
    explanation = paste(
      "Use this when the two AUCs come from **different subjects**: two tests each studied in its own sample, or one",
      "test in two populations (for example adults and children). Each sample has its own cases and controls, so the",
      "two AUC estimates are independent and their difference has the sum of their variances. (When both tests are",
      "applied to the same subjects, the paired design above needs far fewer.)",
      "",
      "- **AUC 1, AUC 2** - the expected AUCs; the difference between them is what the study must detect.",
      "- **kappa** - controls per case, the same in both samples.",
      "- **alpha, power** - two-sided z test of the difference of the two empirical (Mann-Whitney) AUCs.",
      "",
      "The variance of an AUC is Hanley & McNeil's (1982) large-sample form, V(A) per case; Q1 and Q2 are its",
      "approximations, exact when the scores are exponentially distributed. Under the null hypothesis both AUCs are",
      "taken as their average. n is the number of cases in EACH sample; the controls follow from kappa.",
      "",
      "With **normally distributed scores and unequal numbers of cases and controls** the approximation is less good: in",
      "simulated studies (AUC 0.70 against 0.80 or 0.85, 80% power asked for) the power was 87-88% with three controls",
      "per case and 74% with three cases per control. With exponential scores it was 80-82% at each of these ratios. If",
      "there are more cases than controls, ask for a higher power or check the plan by simulation.",
      sep = "\n"
    ),
    worked_example = paste(
      "AUC 0.70 against 0.80, one control per case, two-sided alpha 0.05, power 80%. V(0.70) = 0.0485 + 0.0865 =",
      "0.1349, V(0.80) = 0.0267 + 0.0711 = 0.0978, V(0.75) = 0.0375 + 0.0804 = 0.1179, so",
      "n = (1.960 x sqrt(0.2357) + 0.8416 x sqrt(0.2327))^2 / 0.1^2 = 184.3, rounded up to 185 cases and 185 controls in",
      "each sample, 740 subjects in all. In 2,000 simulated studies of that size with binormal scores the z test",
      "rejected in 80-81% (the tests of this calculator), and in 80% with exponential scores.",
      sep = "\n"
    ),
    citation = paste(
      "Hanley JA, McNeil BJ. The meaning and use of the area under a receiver operating characteristic (ROC) curve.",
      "Radiology. 1982;143(1):29-36. doi:10.1148/radiology.143.1.7063747. The variance as written (per case, with",
      "the control:case ratio) in Emir B et al. Sample size and power analysis for ROC AUC differences in",
      "diagnostic tests. BMC Med Res Methodol. 2026;26. doi:10.1186/s12874-026-02768-6 (PMC12924612), equations 17-18."
    ),
    backend = "closed form (Hanley & McNeil 1982 variance, covariance 0), checked by simulation in the tests"
  )
)
