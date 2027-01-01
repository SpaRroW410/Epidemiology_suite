# Metadata for the Correlation module: formula text, plain-language
# explanation, worked example, and citation. Content is data, rendered
# generically by mod_correlation.R (SDD 4.2: "content is data, not
# hardcoded UI").

correlation_content <- list(
  pearson = list(
    title = "Pearson Correlation Coefficient",
    formula_latex = paste0(
      "$$Z' = \\text{arctanh}(r) = \\frac{1}{2}\\ln\\!\\left(\\frac{1+r}{1-r}\\right)$$",
      "$$n = \\left(\\frac{Z_{1-\\alpha/2} + Z_{1-\\beta}}{Z'}\\right)^2 + 3$$"
    ),
    explanation = paste(
      "This calculator finds the sample size needed to detect a Pearson",
      "correlation coefficient of a given size between two continuous",
      "variables, using Fisher's z' (arctanh) transformation to",
      "approximate the sampling distribution of r.",
      "",
      "- **r** - the correlation coefficient you expect to find/detect",
      "  (conventionally, |r| ~0.1 small, ~0.3 medium, ~0.5 large, per",
      "  Cohen's conventions).",
      "- **alpha** - the significance level (Type I error rate), typically",
      "  0.05.",
      "- **power** - the desired probability of detecting a true",
      "  correlation (1 - Type II error rate), typically 0.8 or 0.9.",
      "- **Alternative hypothesis** - two-sided by default; use",
      "  one-sided only if you have a directional hypothesis (e.g. \"the",
      "  correlation is positive\").",
      "",
      "The result also gives the size from the **exact distribution of r**",
      "for normally distributed data (Hotelling 1953), without the z'",
      "approximation. It is usually the same or one less than the main",
      "figure; with a very high power (99%) it can be one more.",
      "",
      "The Pearson correlation assumes the two variables are bivariate",
      "normal; if that assumption is doubtful, a rank-based coefficient",
      "may be more appropriate -- see the Nonparametric Tests module's",
      "Kendall's tau design.",
      sep = "\n"
    ),
    worked_example = paste(
      "Cohen (1988)'s conventional medium effect size: to detect a",
      "correlation of r = 0.3 at alpha = 0.05 (two-sided) with 80% power,",
      "this calculator returns n = 85 -- one of the most frequently",
      "quoted sample-size figures in the behavioral and health sciences",
      "literature. The exact distribution gives 84.",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Hillsdale, NJ: Lawrence Erlbaum Associates; 1988.",
      "(Fisher z' transformation and correlation power analysis, as",
      "implemented by pwr::pwr.r.test); Hotelling H. New light on the",
      "correlation coefficient and its transforms. J R Stat Soc B.",
      "1953;15(2):193-225. doi:10.1111/j.2517-6161.1953.tb00135.x",
      "(exact distribution of r; formula checked by simulation)."
    ),
    backend = "closed form written out in the app, equal to pwr::pwr.r.test() (compared with the package in the tests; the package is not a dependency)"
  ),

  two_independent = list(
    title = "Compare Two Independent Pearson Correlations",
    formula_latex = paste0(
      "$$q = \\left|\\,\\text{arctanh}(r_1) - \\text{arctanh}(r_2)\\,\\right|$$",
      "$$n_{\\text{per group}} = 2\\left(\\frac{Z_{1-\\alpha/2} + Z_{1-\\beta}}{q}\\right)^2 + 3$$"
    ),
    explanation = paste(
      "Use this to test whether the strength of a correlation between",
      "two variables differs between two independent groups (e.g. does",
      "a screening test correlate more strongly with the reference",
      "standard in one population than another?), rather than testing",
      "one correlation against zero.",
      "",
      "- **r1, r2** - the correlation coefficients you expect in each",
      "  group; they must differ, since the test detects a difference",
      "  between them.",
      "- **alpha, power, Alternative hypothesis** - as elsewhere.",
      "",
      "Cohen's q (the difference between the two Fisher z'-transformed",
      "correlations) plays the same effect-size role here that d plays",
      "for two means, or h for two proportions -- conventionally, q ~0.1",
      "small, ~0.3 medium, ~0.5 large. No dedicated `pwr` function covers",
      "this two-sample case (only the single-correlation-vs-zero test",
      "does), so this reimplements Cohen's own closed-form formula",
      "directly.",
      sep = "\n"
    ),
    worked_example = paste(
      "Correlations of 0.6 in one group and 0.3 in the other: q = 0.693 -",
      "0.310 = 0.384. With two-sided alpha = 0.05 and 80% power, n = 2 x",
      "(2.80 / 0.384)^2 + 3 = **110 per group** (220 in all). Simulated",
      "studies of this size reach 80% power.",
      "",
      "For r1 = 0.89 and r2 = 0.76 at 90% power, 119 per group. Up to",
      "version 1.1.1 this page gave 61, the figure of a published G*Power",
      "example: that is the size for comparing one sample with a *known*",
      "correlation, where only one of the two is estimated.",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Hillsdale, NJ: Lawrence Erlbaum Associates; 1988 (ch. 4)."
    ),
    backend = "closed-form (Cohen 1988)"
  ),

  point_biserial = list(
    title = "Point-Biserial Correlation (Continuous vs. Dichotomous Variable)",
    formula_latex = paste0(
      "$$d = \\frac{2r}{\\sqrt{1-r^2}} \\quad \\text{(Cohen 1988)}$$",
      "$$n_{\\text{per group}} = \\text{solved from } d, \\alpha, \\text{power (two-sample t-test)}$$"
    ),
    explanation = paste(
      "A point-biserial correlation is a Pearson correlation between a",
      "continuous variable and a naturally dichotomous (0/1) grouping",
      "variable -- e.g. \"does score correlate with sex/treatment group?\"",
      "Testing it against zero is mathematically the same question as a",
      "two-independent-samples t-test on the continuous variable across",
      "the two groups, so this calculator converts the expected",
      "correlation to Cohen's *d* and reuses the same two-sample t-test",
      "machinery as the Means module.",
      "",
      "- **r** - the expected point-biserial correlation between the",
      "  continuous outcome and the two-group membership variable.",
      "- **alpha, power** - as elsewhere.",
      "",
      "Use this framing when your research question is naturally phrased",
      "as a correlation (\"how strongly does X relate to group\"); use the",
      "Means module's \"Two independent means\" design directly if you'd",
      "rather think in terms of an assumed difference and SD -- both give",
      "the same answer for the same effect.",
      sep = "\n"
    ),
    worked_example = paste(
      "For an expected point-biserial correlation of r = 0.5 between a",
      "continuous outcome and a two-group indicator, this calculator",
      "converts to Cohen's d = 1.1547 and returns n = 13 per group (26",
      "total) at alpha = 0.05 (two-sided) and 80% power -- independently",
      "confirmed by simulating data at r = 0.5 and checking the fitted",
      "correlation and equivalent group-mean difference both recover the",
      "intended value.",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Hillsdale, NJ: Lawrence Erlbaum Associates; 1988, ch. 2",
      "(the r-to-d conversion for equal group sizes)."
    ),
    backend = "closed form written out in the app, equal to closed-form (Cohen 1988) via pwr::pwr.t.test() (compared with the package in the tests; the package is not a dependency)"
  ),

  regression_slope = list(
    title = "Simple Linear Regression Slope",
    formula_latex = paste0(
      "$$r = \\frac{b \\cdot SD_x}{SD_y} \\quad \\text{(exact identity for one predictor)}$$",
      "$$n = \\text{solved from } r, \\alpha, \\text{power (Fisher z')}$$"
    ),
    explanation = paste(
      "Testing whether a simple (one-predictor) linear regression slope",
      "differs from zero is *exactly* the same test as whether the",
      "Pearson correlation between the predictor and outcome differs",
      "from zero -- not an approximation, a mathematical identity",
      "(r = slope x SDx / SDy) for the one-predictor case. This",
      "calculator converts your raw-scale slope and SDs to the implied",
      "correlation and reuses the Pearson-correlation calculator's",
      "engine.",
      "",
      "- **slope** - the assumed/expected regression slope, in the",
      "  outcome's units per unit of the predictor.",
      "- **SDx, SDy** - the standard deviations of the predictor and the",
      "  outcome.",
      "- **alpha, power** - as elsewhere.",
      "",
      "If you already know the expected correlation directly, use the",
      "Pearson Correlation design above instead -- this one exists for",
      "when your assumption is more naturally phrased as a raw-scale",
      "slope (e.g. \"a 1-unit increase in exposure raises the outcome by",
      "b units\") than as a standardized correlation.",
      sep = "\n"
    ),
    worked_example = paste(
      "For an assumed slope of 0.5 (outcome units per predictor unit),",
      "with SDx = 2 and SDy = 4, this calculator computes the implied",
      "correlation r = 0.5 x 2 / 4 = 0.25 and returns n = 123 at",
      "alpha = 0.05 (two-sided) and 80% power -- independently confirmed",
      "by simulating data with this exact slope/SDx/SDy combination and",
      "checking that both the fitted slope and correlation recover the",
      "intended values.",
      sep = "\n"
    ),
    citation = paste(
      "Kutner MH, Nachtsheim CJ, Neter J, Li W. Applied Linear",
      "Statistical Models. 5th ed. McGraw-Hill/Irwin; 2005 (the",
      "slope-correlation identity for simple linear regression)."
    ),
    backend = "closed form written out in the app, equal to closed-form identity via pwr::pwr.r.test() (compared with the package in the tests; the package is not a dependency)"
  ),

  partial = list(
    title = "Partial Correlation (Controlling for k Covariates)",
    formula_latex = paste0(
      "$$Z' = \\text{arctanh}(r)$$",
      "$$n = \\left(\\frac{Z_{1-\\alpha/2} + Z_{1-\\beta}}{Z'}\\right)^2 + 3 + k$$"
    ),
    explanation = paste(
      "A partial correlation is the correlation between two variables",
      "after statistically removing (\"controlling for\") the effect of",
      "one or more other covariates -- e.g. the correlation between diet",
      "and blood pressure, adjusted for age and BMI. Testing a partial",
      "correlation against zero uses the same Fisher z' transformation as",
      "an ordinary correlation, but loses one degree of freedom per",
      "covariate controlled for, so a partial-correlation study needs k",
      "more subjects than the equivalent zero-order-correlation study for",
      "the same r, alpha, and power (Cohen 1988's own power tables read",
      "partial correlation off the *same* table as zero-order correlation,",
      "just entered with n' = n - k).",
      "",
      "- **r** - the expected partial correlation, controlling for the",
      "  covariates.",
      "- **k** - the number of covariates being controlled for (a whole",
      "  number, at least 1 -- use the plain Correlation design above if",
      "  k = 0).",
      "- **alpha, power** - as elsewhere.",
      "",
      "This reuses `pwr::pwr.r.test()`'s zero-order-correlation engine and",
      "simply adds k to the result -- verified by simulation: generating",
      "data with a known partial correlation (via residualizing the",
      "outcome and predictor on k simulated covariates) and fitting a",
      "multiple regression recovers empirical power matching the target",
      "closely at the computed n.",
      sep = "\n"
    ),
    worked_example = paste(
      "For an expected partial correlation of r = 0.3 controlling for",
      "k = 2 covariates, at alpha = 0.05 (two-sided) and 80% power, this",
      "calculator returns n = 87 (the zero-order n = 85, plus 2 for the",
      "covariates) -- independently confirmed by a 5,000-replicate Monte",
      "Carlo simulation (empirical power 0.826, closely matching the 0.80",
      "target).",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Hillsdale, NJ: Lawrence Erlbaum Associates; 1988, ch. 3",
      "(partial correlation power analysis via the zero-order correlation",
      "table, entered with n - k)."
    ),
    backend = "closed form written out in the app, equal to closed-form (Cohen 1988) via pwr::pwr.r.test() (compared with the package in the tests; the package is not a dependency)"
  ),

  two_nonoverlap = list(
    title = "Compare Two Dependent, Non-Overlapping Pearson Correlations",
    formula_latex = paste0(
      "$$r_p = \\frac{r_{jk}+r_{hm}}{2}, \\quad c = \\frac{(r_{jh}-r_p r_{kh})(r_{km}-r_{kh}r_p)+(r_{jm}-r_{jh}r_p)(r_{kh}-r_p r_{jh})+(r_{jh}-r_{jm}r_p)(r_{km}-r_p r_{jm})+(r_{jm}-r_p r_{km})(r_{kh}-r_{km}r_p)}{2(1-r_p^2)^2}$$",
      "$$n = \\left(\\frac{Z_{1-\\alpha/2}\\sqrt{2-2c}+Z_{1-\\beta}\\sqrt{2-2c_1}}{|Z'_{jk}-Z'_{hm}|}\\right)^2 + 3$$"
    ),
    explanation = paste(
      "Use this to test whether the correlation between two variables (j and k) differs from the correlation between two other",
      "variables (h and m), when all four are measured on the SAME people and the two correlations share no variable -- for example, is",
      "a test's correlation with the outcome at baseline different from another test's correlation with the outcome at follow-up? The",
      "two correlations are dependent because the same people give all four variables, so the test needs the four cross correlations.",
      "",
      "- **r_jk, r_hm** - the two correlations to compare; they must differ.",
      "- **r_jh, r_jm, r_kh, r_km** - the expected correlations between the two pairs (j with h, j with m, k with h, k with m).",
      "  All six together must form a valid (positive-definite) 4x4 correlation matrix; the calculator says when they do not.",
      "- **alpha, power, Alternative hypothesis** - as elsewhere.",
      "",
      "- **Test to be used in the analysis** - the three Fisher z' tests differ only in the correlation r_p put into c. Steiger",
      "  (1980) averages the two correlations; Silver, Hittner & May (2004) back-transform the average Fisher z; Raghunathan,",
      "  Rosenthal & Rubin (1996) use r_jk and r_hm themselves (the same statistic as Dunn & Clark 1969). The sample sizes",
      "  rarely differ by more than a subject or two.",
      "",
      "The statistics are those of the R package cocor. The sample size solves the Z-test for n, with the spread of the",
      "statistic under the planned correlations taken from the covariance c_1 of the two Fisher z values there (Raghunathan's).",
      sep = "\n"
    ),
    worked_example = paste(
      "r_jk = 0.6, r_hm = 0.4, r_jh = 0.3, r_jm = 0.2, r_kh = 0.2, r_km = 0.3, alpha = 0.05 (two-sided), 80% power -> n = 203.",
      "Checked: the Z statistic equals cocor's Steiger (1980) statistic to 10 digits for random correlation matrices, and a simulation of",
      "1,500 studies at the computed n (four-variable normal data, each tested with cocor's Steiger test) gives power close to 0.80",
      "(tests). With r_jk = 0.8, r_hm = 0.5 and cross correlations 0.6, 0.4, 0.5, 0.6, Steiger and Silver need 40 and",
      "Raghunathan 39; 4,000 simulated studies at those sizes, each tested with cocor's statistic, reject 80.3%, 80.5% and",
      "80.5% of the time.",
      sep = "\n"
    ),
    citation = paste(
      "Steiger JH. Tests for comparing elements of a correlation matrix. Psychol Bull. 1980;87(2):245-251 (not read; the formula is",
      "read from the R package cocor).",
      "",
      "Diedenhofen B, Musch J. cocor: a comprehensive solution for the statistical comparison of correlations. PLoS ONE.",
      "2015;10(4):e0121945 (not read). The package's implementations are used only to check this calculator.",
      "Raghunathan TE, Rosenthal R, Rubin DB. Comparing correlated but nonoverlapping correlations. Psychol Methods.",
      "1996;1(2):178-183; Silver NC, Hittner JB, May K. Testing dependent correlations with nonoverlapping variables: a Monte",
      "Carlo simulation. J Exp Educ. 2004;73(1):53-69 (neither read; the forms are cocor's)."
    ),
    backend = "base R, Steiger (1980), Silver (2004) and Raghunathan (1996) forms as in cocor; Z statistics equal cocor::cocor.dep.groups.nonoverlap()"
  ),

  two_dependent = list(
    title = "Compare Two Dependent (Overlapping) Pearson Correlations",
    formula_latex = paste0(
      "$$c = \\frac{r_{x_1x_2}(1-2\\bar r^2) - \\tfrac{1}{2}\\bar r^2(1-2\\bar r^2-r_{x_1x_2}^2)}{(1-\\bar r^2)^2}, \\quad \\bar r^2 = \\frac{r_{yx_1}^2+r_{yx_2}^2}{2}$$",
      "$$n = \\left(\\frac{(Z_{1-\\alpha/2}+Z_{1-\\beta})\\sqrt{2-2c}}{|Z'_{yx_1}-Z'_{yx_2}|}\\right)^2 + 3$$"
    ),
    explanation = paste(
      "Use this to test whether a variable Y correlates more strongly",
      "with X1 than with X2, when X1 and X2 are BOTH measured on the",
      "SAME sample as Y -- e.g. \"is a new biomarker more strongly",
      "correlated with disease severity than the old biomarker, measured",
      "in the same patients?\" This needs a different formula than the",
      "\"Compare two independent correlations\" design above, which",
      "assumes r1 and r2 come from two separate, unrelated samples: here",
      "the two correlations are statistically dependent (both involve Y),",
      "so the test must account for that dependence via the third",
      "pairwise correlation, r_x1x2 (the correlation between X1 and X2",
      "themselves).",
      "",
      "- **r_yx1, r_yx2** - the correlations you expect between Y and each",
      "  of X1 and X2; they must differ, since the test detects a",
      "  difference between them.",
      "- **r_x1x2** - the expected correlation between X1 and X2 (the two",
      "  variables being compared, not involving Y). The three",
      "  correlations together must form a valid (positive-definite) 3x3",
      "  correlation matrix.",
      "- **alpha, power, Alternative hypothesis** - as elsewhere.",
      "",
      "This is Steiger (1980)'s Fisher z'-transformation test for two",
      "correlations sharing one variable in common: the covariance c",
      "between the two z'-transformed correlations depends on r_x1x2, and",
      "the sample-size formula solves the resulting Z-test for n directly",
      "(c does not itself depend on n).",
      "",
      "Only the \"one variable in common\" case is covered here (comparing",
      "r_yx1 to r_yx2). Two correlations that share NO variable have their",
      "own design (\"Compare two dependent, non-overlapping correlations\").",
      sep = "\n"
    ),
    worked_example = paste(
      "For r_yx1 = 0.4, r_yx2 = 0.6, r_x1x2 = 0.3, alpha = 0.05",
      "(two-sided) and 80% power, this calculator returns n = 183.",
      "Verified two ways: this formula's Z-statistic reproduces the",
      "psych package's own exact implementation of Steiger's original",
      "t-test (which itself reproduces Steiger (1980)'s own classic",
      "textbook example -- r_yx1=.4, r_yx2=.5, r_x1x2=.1, n=103 ->",
      "t=-0.89 -- exactly) within 0.01 of the t-value at every sample",
      "size tested; and a 5,000-replicate Monte Carlo simulation at the",
      "computed n=183 (generating trivariate normal data and testing each",
      "replicate with the psych package's exact test) gives an empirical",
      "power of 0.816, closely matching the 0.80 target.",
      sep = "\n"
    ),
    citation = paste(
      "Steiger JH. Tests for comparing elements of a correlation matrix.",
      "Psychol Bull. 1980;87(2):245-251 (eq. 14-15, the Fisher",
      "z'-transformation test for two correlations sharing one variable",
      "in common). Cross-checked against psych::r.test()'s",
      "implementation of the same paper's eq. 3-4 (exact raw-r t-test)."
    ),
    backend = "closed-form (Steiger 1980)"
  ),
  spearman = list(
    title = "Spearman Rank Correlation Coefficient",
    formula_latex = paste0(
      "$$n_{\\text{Spearman}} = \\frac{n_{\\text{Pearson}}}{\\text{ARE}}, ",
      "\\qquad \\text{ARE} = \\frac{9}{\\pi^2} \\approx 0.9119$$"
    ),
    explanation = paste(
      "Use this to size a study whose primary analysis is Spearman's rank",
      "correlation (rho) rather than Pearson's r -- e.g. when the",
      "relationship is expected to be monotonic but not necessarily",
      "linear, or the variables are ordinal.",
      "",
      "No installed package provides a Spearman-specific closed-form",
      "sample-size formula (unlike Kendall's tau, already covered by the",
      "Nonparametric Tests module's own direct closed form). This design",
      "instead does exactly what this app's own checklist names for this",
      "item: solves the equivalent Pearson-correlation n (via this",
      "module's own `calc_correlation()`), then inflates it by the",
      "classical asymptotic relative efficiency (ARE) of Spearman's rho",
      "relative to Pearson's r under bivariate normality, 9/pi^2 ~ 0.9119",
      "-- the same style of ARE-inflation shortcut already used by the",
      "Nonparametric Tests module's Kruskal-Wallis (3/pi relative to",
      "one-way ANOVA) and Friedman ((3/pi)*k/(k+1) relative to RM-ANOVA)",
      "designs.",
      "",
      "- **r** - expected Spearman rank correlation coefficient.",
      "- **alpha, power, alternative** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "r = 0.3, alpha = 0.05 (two-sided), 80% power: the equivalent",
      "Pearson-correlation design (this module's own already-verified",
      "`calc_correlation()`) gives n = 85; inflating by 1/ARE = pi^2/9 ~",
      "1.0966 gives n = 94 for Spearman's rho. Independently confirmed by",
      "a 3,000-replicate Monte Carlo simulation -- generating bivariate",
      "normal data at rho = 0.3 and running the actual",
      "`stats::cor.test(method=\"spearman\")` on each replicate -- gives",
      "empirical power 0.796 at n = 94 (matching the 0.80 target closely),",
      "versus only 0.752 at the unadjusted Pearson n = 85, confirming the",
      "inflation is both necessary and closely calibrated.",
      sep = "\n"
    ),
    citation = paste(
      "Hotelling H, Pabst MR. Rank correlation and tests of significance",
      "involving no assumption of normality. Ann Math Stat.",
      "1936;7(1):29-43 (establishes the asymptotic relative efficiency of",
      "rank correlation). Fieller EC, Hartley HO, Pearson ES. Tests for",
      "rank correlation coefficients. I. Biometrika. 1957;44(3-4):470-481",
      "(the standard citation for the precise 9/pi^2 ARE constant used",
      "here, via the same Fisher z'-type transformation already used by",
      "this module's own Pearson-correlation design)."
    ),
    backend = "closed form written out in the app, equal to closed-form wrapper around calc_correlation() (pwr::pwr.r.test()), ARE-inflated (compared with the package in the tests; the package is not a dependency)"
  )
)
