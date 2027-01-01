# Metadata for the Longitudinal Slope Difference module: formula text,
# plain-language explanation, worked example, and citation. Content is
# data, rendered generically by mod_longitudinal.R (SDD 4.2: "content is
# data, not hardcoded UI").

longitudinal_content <- list(
  slope_diff = list(
    title = "Longitudinal Group-Slope-Difference Test (Liu & Liang GEE/GLS Method)",
    formula_latex = paste0(
      "$$N = \\frac{\\left(Z_{1-\\alpha/2} + Z_{power}\\right)^2}{\\delta^2 \\Sigma_1}, ",
      "\\quad \\Sigma_1 \\text{ from the GLS/GEE information matrix}$$",
      "$$R_{jk} = \\sigma^2_{\\text{intercept}} + t_j t_k \\sigma^2_{\\text{slope}} + ",
      "(t_j+t_k)\\,\\text{Cov}(\\text{intercept},\\text{slope}) + \\sigma^2_{\\text{residual}}\\mathbb{1}[j=k]$$"
    ),
    explanation = paste(
      "Many longitudinal trials (e.g. tracking cognitive decline,",
      "biomarker trajectories, or lung function over repeated visits)",
      "test whether two groups' RATE OF CHANGE over time (slope) differs",
      "-- not just their level at one time point. Liu & Liang (1997)",
      "give a general GLS/GEE-style sample-size method for testing a",
      "linear contrast in a correlated-observations model; this",
      "calculator applies it to its single most common use: comparing",
      "two groups' linear slopes under a random-intercept + random-",
      "slope + residual-error covariance structure (the standard linear",
      "mixed model for longitudinal data).",
      "",
      "- **visit_times** - the time (e.g. in years or months) of each",
      "  planned repeated measurement.",
      "- **delta** - the between-group difference in slope (rate of",
      "  change per unit time) you want to detect.",
      "- **sigma2_intercept, sigma2_slope** - the variance of each",
      "  subject's random intercept and random slope (how much subjects",
      "  vary in their baseline level and their rate of change).",
      "- **cov_intercept_slope** - the covariance between a subject's",
      "  random intercept and random slope.",
      "- **sigma2_residual** - the residual (within-subject,",
      "  measurement-to-measurement) error variance.",
      "- **allocation1** - the proportion of subjects in group 1.",
      "- **alpha, power** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "`longpower` (the checklist's named package for GEE-based",
      "longitudinal tests) is not installable from CRAN in this sandbox",
      "(no network access); `liu.liang.linear.power()` -- a single,",
      "self-contained function with no cross-file dependencies -- was",
      "read directly from its public GitHub CRAN mirror and",
      "reimplemented. Verified by reproducing the function's own",
      "documented Alzheimer's-disease example exactly: 7 visits from",
      "0 to 1.5 years (0, 0.25, ..., 1.5), slope difference to detect =",
      "1.5, random-intercept variance = 55, random-slope variance = 24,",
      "intercept-slope correlation = 0.8 (covariance = 0.8*sqrt(55*24)",
      "= 30.79), residual variance = 10, alpha = 0.05, target power =",
      "0.80: this calculator gives N = 415 total (208/arm), matching",
      "the package's own vignette statement -- \"the study would",
      "require about 207 subjects per arm\" -- to within rounding",
      "(raw N = 414.62, 207.31/arm, identical to this calculator's",
      "unrounded computation).",
      sep = "\n"
    ),
    citation = paste(
      "Liu G, Liang KY. Sample size calculations for studies with",
      "correlated observations. Biometrics. 1997;53(3):937-947."
    ),
    backend = "closed-form reimplementation of longpower::liu.liang.linear.power()"
  ),

  mmrm_ar1 = list(
    title = "Mixed Model of Repeated Measures (MMRM) with Dropout, AR(1) Correlation",
    formula_latex = paste0(
      "$$\\phi_g = \\frac{1}{r_{g,J}} - \\sum_{j=1}^{J-1} \\rho^{2(t_J - t_j)} ",
      "\\left(\\frac{1}{r_{g,j+1}} - \\frac{1}{r_{g,j}}\\right)$$",
      "$$N_1 = \\big(\\phi_1 + \\lambda\\phi_2\\big)\\frac{\\big(Z_{1-\\alpha/2}+Z_{power}\\big)^2\\sigma^2}",
      "{\\delta^2}, \\quad N_2 = N_1/\\lambda$$"
    ),
    explanation = paste(
      "Comparing two arms' mean outcome at a trial's endpoint (or",
      "another single contrast) using all the REPEATED, possibly",
      "incomplete, measurements collected along the way -- the standard",
      "MMRM (mixed model of repeated measures) analysis used to handle",
      "dropout in longitudinal trials without discarding partially-",
      "observed subjects. This design assumes an AR(1) correlation",
      "structure between visits (correlation between visits j and k is",
      "rho^|t_j - t_k|; the squared rho in the formula comes from the AR(1) algebra) and lets each arm have its own dropout",
      "(retention) pattern over time.",
      "",
      "- **rho** - the AR(1) correlation between adjacent visits.",
      "- **ra, rb** - each arm's CUMULATIVE retention proportion at",
      "  each visit (e.g. 1, 0.9, 0.8 means 100%/90%/80% of subjects",
      "  still have data by visits 1/2/3); non-increasing.",
      "- **sigma** - the residual standard deviation of a single",
      "  observation.",
      "- **lambda** - the allocation ratio, arm 1's size / arm 2's",
      "  size (N2 = N1 / lambda).",
      "",
      "For another correlation structure (unstructured, compound symmetry, Toeplitz), an SD that changes over visits, or",
      "missed visits that are not dropout, use *MMRM, any correlation and missing-data pattern*.",
      "- **delta** - the between-arm difference to detect.",
      "- **alpha, power** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "`power.mmrm.ar1()` of the `longpower` package was read and",
      "reimplemented; on 10 Dec 2026 the installed package (1.0.27) gave",
      "the same unrounded sizes (36.92 and 43.69 below).",
      "Verified against the package's own documented \"approximate",
      "simulation results from Table 5\" of Lu, Luo & Chen (2008):",
      "rho=0.6, arm-1 retention=(1, 0.76, 0.63, 0.52), arm-2",
      "retention=(1, 0.87, 0.81, 0.78), sigma=1, delta=0.9,",
      "lambda=sqrt(1.25/1.75), target power=0.904 -- this calculator",
      "gives N=81 total (37/44 per arm), matching the package's own",
      "companion example exactly (which fixes N=81 and solves back for",
      "rho, recovering rho=0.585, close to the input 0.6 -- the small",
      "gap is explained by N=81 being a rounded integer, not the exact",
      "unrounded root 80.61). A second round-trip (N=87, rho=0.6,",
      "lambda=1.25/1.75, power=0.910, solve for delta) recovers",
      "delta=0.891, close to the documented delta=0.9, the same",
      "rounding-explained gap.",
      sep = "\n"
    ),
    citation = paste(
      "Lu K, Luo X, Chen P-Y. Sample size estimation for repeated",
      "measures analysis in randomized clinical trials with missing",
      "data. International Journal of Biostatistics. 2008;4(1)."
    ),
    backend = "closed-form reimplementation of longpower::power.mmrm.ar1()"
  ),

  mmrm_patterns = list(
    title = "MMRM with Any Correlation and Any Missing-Data Pattern",
    formula_latex = paste0(
      "$$I_g = \\sum_p \\pi_{g,p}\\, P_p' \\Sigma_{g,p}^{-1} P_p, \\qquad ",
      "\\text{Var}(c'\\hat\\mu_1 - c'\\hat\\mu_2) = \\frac{c' I_1^{-1} c}{N_1} + \\frac{c' I_2^{-1} c}{N_2}$$",
      "$$N_1 = \\big(c' I_1^{-1} c + \\lambda\\, c' I_2^{-1} c\\big)\\frac{(z_{1-\\alpha/2} + z_{1-\\beta})^2}{\\delta^2}, \\quad N_2 = N_1/\\lambda$$"
    ),
    explanation = paste(
      "The MMRM comparison of two arms -- a mean per arm and visit, the correlation between visits left free -- when",
      "the correlation is not AR(1), the SD changes from visit to visit, or subjects miss visits without leaving the",
      "study. A subject observed at the visits of pattern p (P_p picks them out, Sigma_p is their covariance) adds",
      "P_p' Sigma_p^{-1} P_p to what is known about the arm's mean vector; the shares pi of the patterns weight these",
      "(Lu, Luo & Chen 2008, whose monotone-dropout case this generalizes). Subjects who miss visits still count with",
      "the visits they attend, assuming the data are missing at random.",
      "",
      "- **Correlation between visits** - unstructured (type the matrix, one row per line), compound symmetry,",
      "  AR(1) (rho to the power of the distance in visits) or Toeplitz (one correlation per distance).",
      "- **SD** - one number, or one per visit (the variance often grows over a trial).",
      "- **Missing data** - dropout, as the share of each arm still observed at each visit (as the AR(1) design), or",
      "  any patterns: one line per pattern, the visits as 1 (observed) and 0 (missing), a colon, then the percentage",
      "  of arm 1 with it and, if different, of arm 2. A pattern of all 0s is a subject randomized but never measured.",
      "- **Difference tested** - the difference between the arms at the last visit, or averaged over the visits",
      "  after the first.",
      "- **lambda** - arm 1's size / arm 2's size (N2 = N1 / lambda), as in `longpower::power.mmrm()`.",
      "",
      "The result shows how much the missing data inflate the variance in each arm and the total that complete",
      "data would need. The sizes use the normal approximation, as Lu, Luo & Chen and `longpower` do. With a few",
      "dozen subjects per arm, choose **Small-sample t**: the final test is then a t test with N - 2 degrees of freedom",
      "(noncentral t power), which is exact for complete data at the last visit; with missing data the model's",
      "Kenward-Roger degrees of freedom are somewhat fewer, so treat it as a lower bound on the correction.",
      sep = "\n"
    ),
    worked_example = paste(
      "Four visits, unstructured correlation (0.6 between neighbours, 0.5 two apart, 0.4 three apart), SD 1, a",
      "difference of 0.5 at the last visit, two-sided alpha 5%, 80% power. In each arm 75% attend every visit, 10%",
      "miss visit 3 but return, and 15% miss the last visit: the variance of the difference grows by 10.8%, and 140",
      "subjects (70 per arm) are needed instead of 126. With monotone dropout the calculator gives `longpower::power.mmrm()`",
      "exactly (1.0.27; unstructured, AR(1) and compound symmetry, unequal retention and allocation), and with AR(1) the",
      "closed form of the AR(1) design. For intermittent patterns, `nlme::gls()` (unstructured correlation, a variance",
      "per visit) fitted to 1,500 simulated trials at the computed 81 per arm gave power 0.793 (predicted 0.804, SE",
      "0.010) and a type I error rate of 0.050. With the small-sample t option the first example needs 142 (71 per arm), and",
      "with complete data the size equals `power.t.test()` and `pwr::pwr.t2n.test()` exactly.",
      sep = "\n"
    ),
    citation = paste(
      "Lu K, Luo X, Chen P-Y. Sample size estimation for repeated measures analysis in randomized clinical trials with",
      "missing data. Int J Biostat. 2008;4(1):Article 9. doi:10.2202/1557-4679.1098"
    ),
    backend = "closed-form reimplementation (expected information over the missing-data patterns; longpower::power.mmrm() for dropout)"
  ),

  diggle = list(
    title = "Longitudinal Group-Slope-Difference Test (Diggle et al 2002 Method)",
    formula_latex = paste0(
      "$$n_{\\text{per group}} = \\frac{2\\left(Z_{1-\\alpha/2} + Z_{power}\\right)^2 \\xi}{\\delta^2}, ",
      "\\quad \\xi = \\left[\\begin{pmatrix}1 & t\\end{pmatrix} V^{-1} \\begin{pmatrix}1 \\\\ t\\end{pmatrix}\\right]^{-1}_{22}$$",
      "$$V = \\sigma^2 R, \\quad R_{jk} = \\rho \\text{ (exchangeable)} \\ \\text{ or } \\ \\rho^{|t_j - t_k|^{\\gamma}} \\text{ (damped exponential)}$$"
    ),
    explanation = paste(
      "A second method (alongside the Liu & Liang design above) for the",
      "same longitudinal group-slope-difference problem, from Diggle,",
      "Heagerty, Liang & Zeger's standard longitudinal-data-analysis",
      "textbook. Rather than separately specifying random-intercept and",
      "random-slope variances, this marginal/GEE-style method works",
      "directly from the marginal (residual) variance at a single visit",
      "and a working correlation between visits -- here, a single",
      "exchangeable correlation (the same correlation between any two",
      "visits, regardless of how far apart).",
      "",
      "- **visit_times** - the time of each planned repeated measurement.",
      "- **delta** - the between-group difference in slope to detect.",
      "- **sigma2** - the marginal (residual) variance at a single visit.",
      "- **rho** - the working correlation between visits (0 to 1): for the exchangeable choice the same between any two visits; for the",
      "  damped exponential the correlation at a time lag of one unit.",
      "- **Working correlation** - *exchangeable*, or *damped exponential*, where the correlation between visits at times s and t is",
      "  rho^(|t - s|^gamma): gamma = 0 gives the exchangeable correlation, gamma = 1 the usual exponential (continuous-time AR(1)),",
      "  and a gamma between 0 and 1 a correlation that falls quickly over short gaps and then levels off. The form is as defined by",
      "  Munoz et al. 1992 (not read here); the tests check that gamma = 0 and 1 give the two special cases and that the variance of the",
      "  slope matches a simulation.",
      "- **alpha, power** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "`longpower::diggle.linear.power()` -- a single, self-contained",
      "function with no cross-file dependencies -- was read directly",
      "from its public GitHub CRAN mirror and reimplemented. Verified by",
      "literally reproducing the printed table on page 29 of Diggle et",
      "al (2002) -- the function's own documented example -- across a",
      "3x3 grid of correlation (rho = 0.2, 0.5, 0.8) and residual",
      "variance (sigma2 = 100, 200, 300), 3 visits at t = 0, 2, 5, delta",
      "= 0.5, one-sided alpha = 0.05, power = 0.80: this calculator",
      "exactly reproduces every cell of the table -- n = 313/625/938 at",
      "rho=0.2, n = 196/391/586 at rho=0.5, n = 79/157/235 at rho=0.8",
      "(per group).",
      sep = "\n"
    ),
    citation = paste(
      "Diggle PJ, Heagerty PJ, Liang KY, Zeger SL. Analysis of",
      "Longitudinal Data. 2nd ed. Oxford Statistical Science Series,",
      "2002. Page 29."
    ),
    backend = "closed-form reimplementation of longpower::diggle.linear.power()"
  ),

  edland = list(
    title = "Longitudinal Group-Slope-Difference Test (Ard & Edland 2011 Method)",
    formula_latex = paste0(
      "$$n_{\\text{per group}} = \\frac{2\\left(Z_{1-\\alpha/2} + Z_{power}\\right)^2}{\\delta^2}",
      "\\left[\\begin{pmatrix}1 & t\\end{pmatrix}^\\top V^{-1} \\begin{pmatrix}1 & t\\end{pmatrix}\\right]^{-1}_{22}$$",
      "$$V_{jk} = t_j t_k \\, \\sigma^2_{\\text{slope}} + \\sigma^2_{\\text{residual}}\\,\\mathbb{1}[j=k]$$"
    ),
    explanation = paste(
      "A third method (alongside Liu & Liang and Diggle above) for the",
      "same longitudinal group-slope-difference problem, designed",
      "specifically to translate pilot mixed-model estimates (e.g. from",
      "an `lmer`/`lme` REML fit) directly into a sample size -- as used",
      "e.g. for Alzheimer's disease trial planning from ADAS-cog pilot",
      "estimates. This calculator covers the method's default case:",
      "equal variances across groups, equal allocation, and no subject",
      "attrition (every subject completes all planned visits), with a",
      "random slope but no random-intercept variance.",
      "",
      "- **visit_times** - the time of each planned repeated measurement.",
      "- **delta** - the between-group difference in slope to detect.",
      "- **sigma2_slope** - the variance of the random slope (how much",
      "  subjects vary in their rate of change), from a REML fit to pilot",
      "  data.",
      "- **sigma2_residual** - the residual (within-subject) error",
      "  variance, from the same fit.",
      "- **alpha, power** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "`longpower::edland.linear.power()` -- a single, self-contained",
      "function with no cross-file dependencies -- was read directly",
      "from its public GitHub CRAN mirror and reimplemented. Verified",
      "two ways: (1) reproducing the function's own documented",
      "Alzheimer's-disease example exactly -- 7 visits from 0 to 1.5",
      "years, slope difference to detect = 1.5, random-slope variance =",
      "24, residual variance = 10, alpha = 0.05, target power = 0.80 ->",
      "this calculator gives N = 416 total (208/arm), matching the raw,",
      "unrounded N = 414.62 the package itself computes; and (2)",
      "independently, this app's own already-verified Liu & Liang",
      "implementation gives the identical raw N = 414.62 for the",
      "equivalent scenario (near-zero random-intercept variance) -- two",
      "mathematically distinct derivations landing on the same raw",
      "number is strong cross-method confirmation (the two designs'",
      "*rounded* totals differ by 1 -- 415 vs 416 -- purely because Liu &",
      "Liang ceilings the total N directly while this design ceilings",
      "the per-group n first, then doubles it).",
      sep = "\n"
    ),
    citation = paste(
      "Ard MC, Edland SD. Power calculations for clinical trials in",
      "Alzheimer's disease. Journal of Alzheimer's Disease.",
      "2011;21(2):369-377."
    ),
    backend = "closed-form reimplementation of longpower::edland.linear.power()"
  ),

  hu = list(
    title = "Longitudinal Group-Slope-Difference Test Under Attrition (Hu, Mackey & Thomas 2021 RCRM Method)",
    formula_latex = paste0(
      "$$N = \\frac{(1+\\lambda)^2}{\\lambda \\sum_i p_i c^*_i} ",
      "\\left(\\frac{Z_{1-\\alpha/2} + Z_{power}}{|\\delta|}\\right)^2$$",
      "$$c^*_i \\text{: per-visit information contribution, from the random-coefficient}$$",
      "$$\\text{regression model given retention pattern } p, \\text{ visit } i$$"
    ),
    explanation = paste(
      "A fourth method (alongside Liu & Liang, Diggle, and Ard & Edland",
      "above) for the longitudinal group-slope-difference problem --",
      "this one from a 2021 paper, and the only one of the four that",
      "directly models MONOTONE STUDY-SUBJECT ATTRITION (dropout) rather",
      "than assuming complete data throughout. Random coefficient",
      "regression models (RCRM) are fit to each subject's repeated",
      "measurements; this calculator sizes a two-arm trial to detect a",
      "given slope difference, given the pattern of when subjects are",
      "expected to drop out.",
      "",
      "The size holds for an analysis in which both arms share one baseline",
      "mean (fixed effects time and time x group, no group term), as is",
      "usual after randomization. If your model has an intercept for each",
      "arm, the power is lower, the more so the stronger the correlation",
      "between intercept and slope (62% instead of 80% with an intercept",
      "variance of 55 and a correlation of 0.8 in the example below): use",
      "the Liu & Liang design instead.",
      "",
      "- **visit_times** - the time of each planned repeated measurement",
      "  (must start at 0).",
      "- **p** - the expected ATTRITION pattern: p[i] is the proportion",
      "  of subjects whose LAST observed visit is visit i (must sum to",
      "  1). Put all the mass on the final visit (e.g. 0,0,...,0,1) for",
      "  the no-attrition case.",
      "- **delta** - the between-group difference in slope to detect.",
      "- **sigma2_slope, sigma2_residual** - random-slope and residual",
      "  error variances, from a REML fit to pilot data.",
      "- **sigma2_intercept, cor_intercept_slope** - optional random-",
      "  intercept variance and its correlation with the random slope",
      "  (both default to 0/irrelevant if no random-intercept variance is",
      "  specified).",
      "- **lambda** - the allocation ratio (group 1 size / group 2 size).",
      "- **alpha, power** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "`longpower::hu.mackey.thomas.linear.power()` -- a single, self-",
      "contained function with no cross-file dependencies -- was read",
      "directly from its public GitHub CRAN mirror and reimplemented.",
      "Verified by reproducing 3 of the package's own documented round-",
      "trip examples exactly (all using the same ADAS-cog-style pilot",
      "estimates: random-slope variance=24, residual variance=10,",
      "intercept-slope correlation=0.5, no attrition -- all mass on the",
      "final of 7 visits from 0 to 1.5 years): (1) slope difference=1.5,",
      "target power=0.80, equal allocation -> this calculator gives",
      "n=180/180 (360 total), matching the package's own paired example",
      "exactly; (2) same scenario but with a 2:1 allocation ratio ->",
      "n=270/135 (405 total), again matching exactly; (3) same scenario",
      "but one-sided -> n=142/142 (284 total), again matching exactly.",
      sep = "\n"
    ),
    citation = paste(
      "Hu N, Mackey H, Thomas R. Power and sample size for random",
      "coefficient regression models in randomized experiments with",
      "monotone missing data. Biometrical Journal. 2021;63(4):806-824."
    ),
    backend = "closed-form reimplementation of longpower::hu.mackey.thomas.linear.power()"
  ),

  time_varying = list(
    title = "Time-Varying Exposure in an Observational Cohort (Constant Mean Difference)",
    formula_latex = paste0(
      "$$\\sigma_1^2 = \\frac{\\sigma^2(1-\\rho)(1+r\\rho)}{p_e(1-p_e)(r+1)\\{1-\\rho(2-(r+1)(1-\\rho_e)-\\rho_e)\\}} ",
      "\\;\\text{(marginal)}, \\qquad \\sigma_1^2 = \\frac{\\sigma^2(1-\\rho)}{p_e(1-p_e)\\,r\\,(1-\\rho_e)} \\;\\text{(within-person)}$$",
      "$$N = \\frac{\\sigma_1^2\\,(z_{1-\\alpha/2}+z_{1-\\beta})^2}{\\beta_1^2}, \\qquad ",
      "\\frac{N_{\\rho_e=1}}{N_{\\rho_e}} = \\frac{1-\\rho+r\\rho-r\\rho\\rho_e}{1-\\rho}$$"
    ),
    explanation = paste(
      "For an **observational cohort** in which a binary exposure changes within people between visits (days with",
      "and without a cleaning spray, smoking and quitting, a medicine started and stopped), and a continuous outcome",
      "is measured at baseline and r times after. The exposure shifts the outcome by a constant amount while it is",
      "present. Formulas that treat the exposure as fixed for each person can overstate the number needed many times.",
      "",
      "- **r** - follow-up measurements after baseline (r + 1 in all).",
      "- **Correlation rho** - between two measurements of the same person (compound symmetry, as with a random",
      "  intercept), and the **residual SD** of the outcome.",
      "- **Proportion exposed** - the same at every visit.",
      "- **Intraclass correlation of the exposure, rho_e** - how much each person's exposure stays the same: 1 for an",
      "  exposure that never changes (a parallel-group design), -1/r when everyone is exposed for the same number of",
      "  periods (a uniform crossover). Pilot data give it; otherwise try a range.",
      "- **Analysis** - the marginal model uses differences between and within people; the within-person model",
      "  uses only changes within a person, so anything constant in a person cannot confound it, at the cost of",
      "  more participants (and it needs an exposure that changes, rho_e below 1).",
      "",
      "These are the exact formulas when the outcome's correlation is the same between any two visits; the authors",
      "show they stay close when it fades with time. The result is the number of participants.",
      sep = "\n"
    ),
    worked_example = paste(
      "Basagana, Liao & Spiegelman (2011), section 4: 31 cleaning women followed for 15 days (r = 14). For vacuuming,",
      "37% of days exposed with rho_e = 0.13; with rho = 0.8 the time-invariant formula asks for",
      "(1 - 0.8 + 14 x 0.8 - 14 x 0.8 x 0.13) / 0.2 = 49.7 times as many participants as needed (Table 1: 49.7); for",
      "air-freshener sprays (17%, rho_e = 0.59) 24.0 times (Table 1: 24.0). To detect a shift of 0.2 residual SDs with",
      "the vacuuming values, two-sided alpha 5% and 80% power: sigma1^2 = 0.0702, N = 0.0702 x 7.849 / 0.04 = 13.8,",
      "so 14 participants (685 if the exposure were treated as fixed); the within-person analysis also needs 14.",
      sep = "\n"
    ),
    citation = paste(
      "Basagana X, Liao X, Spiegelman D. Power and sample size calculations for longitudinal studies estimating a",
      "main effect of a time-varying exposure. Stat Methods Med Res. 2011;20(5):471-487. doi:10.1177/0962280210371563",
      "(PMC3777279)."
    ),
    backend = "closed form (equations 3.4-3.6), checked against the general GLS variances (3.1)-(3.2) in the tests"
  ),

  time_varying_slope = list(
    title = "Time-Varying Exposure in an Observational Cohort (Difference in Rates of Change)",
    formula_latex = paste0(
      "$$\\tilde\\sigma^2 = \\frac{12\\,\\sigma^2(1-\\rho)}{p_e(1-p_e)\\,s^2\\,r(r+2)\\{2+(r-1)\\rho_e\\}} ",
      "\\;\\text{(cumulative exposure, changes)}, \\qquad ",
      "\\tilde\\sigma^2 = \\frac{12\\,\\sigma^2(1-\\rho)(1+r\\rho)}{p_e(1-p_e)\\,s^2\\,r(r+1)(r+2)\\{1+r\\rho-\\rho(1-\\rho_e)\\}} ",
      "\\;\\text{(acute)}$$",
      "$$N = \\frac{\\tilde\\sigma^2\\,(z_{1-\\alpha/2}+z_{1-\\beta})^2}{\\gamma^2}$$"
    ),
    explanation = paste(
      "For an **observational cohort** that asks whether a continuous outcome **changes at a different rate** while",
      "a binary exposure is present (lung function declining faster in the years a person smokes), when the exposure",
      "can switch on and off between visits. The outcome is measured at baseline and r times after, every s units of",
      "time; gamma is the difference in slope, in outcome units per unit of time.",
      "",
      "- **Model** -",
      "  - *Cumulative exposure, fitted to the changes* (the default): the outcome drifts by gamma for every unit of",
      "    time spent exposed; using the changes between visits removes confounding by anything constant in a person.",
      "  - *Cumulative exposure, fitted to the levels*: the same effect, more efficient, but it assumes no confounding",
      "    between people.",
      "  - *Acute*: while exposed a person follows a slope that differs by gamma (an exposure-by-time interaction).",
      "  - *Acute, fitted to the changes*: the same, using the changes between visits.",
      "- **Correlation rho**, the **residual SD**, the **proportion exposed** and the **intraclass correlation of the",
      "  exposure rho_e** have the same meaning as for the constant-difference design above (rho_e = 1 for an exposure",
      "  that never changes).",
      "- **Damping theta** - 0 keeps the same correlation between any two visits (compound symmetry); values up to 1",
      "  let it fade with the distance between visits, rho^(|j - j'|^theta), 1 being first-order autoregressive.",
      "",
      "The variance is the generalized least-squares variance of the paper's model, averaged over the exposure process,",
      "and equals the closed forms of its Table I under compound symmetry. The page also shows how many participants",
      "an exposure that never changed would need: under compound symmetry a changing exposure costs efficiency, while",
      "with a correlation that fades in time the acute model can need fewer. The result is the number of participants.",
      sep = "\n"
    ),
    worked_example = paste(
      "Yearly visits for 5 years after baseline (r = 5, s = 1), rho = 0.5, residual SD 1, 30% exposed in each year",
      "with rho_e = 0.6; detect a slope difference of 0.1 per year, two-sided alpha 5% and 80% power. Cumulative",
      "exposure fitted to the changes: sigma-tilde^2 = 12 x 0.5 / (0.21 x 5 x 7 x (2 + 4 x 0.6)) = 0.1855, so",
      "N = 0.1855 x 7.849 / 0.01 = 145.6, that is 146 participants. An exposure that never changed (rho_e = 1) would",
      "need 107; the ratio (2 + 4) / (2 + 4 x 0.6) = 1.36 is the cost of the changing exposure. The same inputs give",
      "94 for the levels model, 114 for the acute model and 115 for the acute model fitted to the changes.",
      sep = "\n"
    ),
    citation = paste(
      "Basagana X, Spiegelman D. Power and sample size calculations for longitudinal studies comparing rates of",
      "change with a time-varying exposure. Stat Med. 2010;29(2):181-192. doi:10.1002/sim.3772 (PMC3772653)."
    ),
    backend = paste(
      "generalized least-squares variance of equation (1) averaged over the exposure process (any damping theta);",
      "checked against the closed forms of Table I in the tests"
    )
  )
)
