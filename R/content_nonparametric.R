# Metadata for the Nonparametric Tests module: formula text, plain-language
# explanation, worked example, and citation. Content is data, rendered
# generically by mod_nonparametric.R (SDD 4.2: "content is data, not
# hardcoded UI").

nonparametric_content <- list(
  wilcoxon_rank_sum = list(
    title = "Wilcoxon Rank-Sum Test (Mann-Whitney U)",
    formula_latex = paste0(
      "$$n_2 = \\frac{\\left(Z_{1-\\alpha/2}\\sqrt{k(k+1)/12} + ",
      "Z_{1-\\beta}\\sqrt{k^2(p_2-p_1^2) + k(p_3-p_1^2)}\\right)^2}{k^2(1/2-p_1)^2}, ",
      "\\quad n_1 = k\\,n_2$$"
    ),
    explanation = paste(
      "Use this to compare two independent groups on a continuous or",
      "ordinal outcome WITHOUT assuming normality -- the nonparametric",
      "alternative to the two-independent-means t-test in the Means",
      "module, based on ranks rather than raw values.",
      "",
      "- **k** - the allocation ratio n1/n2 (1 for equal group sizes).",
      "- **p1** - P(Y >= X) for one observation from each group: the",
      "  probability a random group-2 value exceeds a random group-1",
      "  value. Exactly 0.5 under the null of no shift; further from 0.5",
      "  means a bigger effect (this plays the same role that Cohen's d",
      "  plays for the parametric t-test, and can be estimated from pilot",
      "  data or from an assumed effect size and distribution shape).",
      "- **p2, p3** - higher-order concordance probabilities involving",
      "  three observations (needed for the variance of the rank-sum",
      "  statistic under the alternative); like p1, these are typically",
      "  estimated from pilot data or a assumed parametric alternative",
      "  distribution. p2 is the probability that one group-2 value is at",
      "  least as large as two different group-1 values, p3 that two",
      "  different group-2 values are both at least as large as one",
      "  group-1 value. Each lies between p1 squared and p1.",
      "- **alpha, power** - as elsewhere (two-sided test).",
      "",
      "The result is the size of **each group**: group 2 by the formula,",
      "group 1 k times that, and the total of the two.",
      sep = "\n"
    ),
    worked_example = paste(
      "Two normal distributions 0.74 SD apart have p1 = 0.7 and p2 = p3 =",
      "0.56. With equal groups (k = 1), alpha = 0.05 and 80% power this",
      "needs **32 per group, 64 in total**; simulated trials of this size",
      "reach 80% power, and trials with 32 in total only about 50%.",
      "",
      "Chow, Shao & Wang (2003), Example 14.3, uses p1 = 0.7, p2 = 0.8 and",
      "p3 = 0.8 and obtains 54, which is the size of one group (108 in",
      "total); this calculator reproduces it, and notes that p2 and p3",
      "cannot really exceed p1. (Up to version 1.1.1 this page wrongly",
      "called 54 the total.)",
      sep = "\n"
    ),
    citation = paste(
      "Chow SC, Shao J, Wang H. Sample Size Calculations in Clinical",
      "Research. New York: Marcel Dekker; 2003. Section 14.3."
    ),
    backend = "closed form written out in the app, equal to TrialSize::Nonpara.Two.Sample() (compared with the package in the tests; the package is not a dependency)"
  ),

  wilcoxon_signed_rank = list(
    title = "Wilcoxon Signed-Rank Test (One Sample / Paired Differences)",
    formula_latex = paste0(
      "$$n = \\frac{\\left(Z_{1-\\alpha/2}/\\sqrt{12} + ",
      "Z_{1-\\beta}\\sqrt{p_3 + 4p_4 - 4p_2^2}\\right)^2}{(1/4-p_2)^2}$$"
    ),
    explanation = paste(
      "Use this to test whether the median of a single distribution (or",
      "the median of paired differences, e.g. before-after) differs from",
      "zero, WITHOUT assuming normality -- the nonparametric alternative",
      "to the one-sample or paired t-test in the Means module.",
      "",
      "- **p2** - P(|Z_i| >= |Z_j|, Z_i > 0) for two independent",
      "  observations: exactly 0.25 under the null of a symmetric",
      "  distribution centered at zero.",
      "- **p3, p4** - higher-order probabilities (three observations)",
      "  needed for the variance of the signed-rank statistic under the",
      "  alternative. p3 is P(|Z_i| is at least as large as both |Z_j| and",
      "  |Z_k|, Z_i > 0), so it cannot exceed p2; p4 is",
      "  P(|Z_j| >= |Z_i| >= |Z_k|, Z_j > 0, Z_i > 0).",
      "- **alpha, power** - as elsewhere.",
      "",
      "As with the rank-sum test above, p2/p3/p4 are typically estimated",
      "from pilot data or an assumed alternative distribution rather than",
      "specified directly from intuition.",
      sep = "\n"
    ),
    worked_example = paste(
      "Chow, Shao & Wang (2003), Example 14.2: with p2 = 0.3, p3 = 0.4,",
      "and p4 = 0.05, at alpha = 0.05 and 80% power, this calculator",
      "returns n = 383, matching the textbook's own worked answer",
      "exactly (with a note: a p3 above p2 cannot occur, so these are",
      "numbers for the arithmetic only).",
      "",
      "For normal differences with a mean of 0.3 SD, p2 = 0.332, p3 = 0.230",
      "and p4 = 0.071 give n = 94; simulated studies of 94 reach 80% power.",
      sep = "\n"
    ),
    citation = paste(
      "Chow SC, Shao J, Wang H. Sample Size Calculations in Clinical",
      "Research. New York: Marcel Dekker; 2003. Section 14.2."
    ),
    backend = "closed form written out in the app, equal to TrialSize::Nonpara.One.Sample() (compared with the package in the tests; the package is not a dependency)"
  ),

  kendall_tau = list(
    title = "Kendall's Tau (Nonparametric Test of Association)",
    formula_latex = paste0(
      "$$n = \\frac{\\left(Z_{1-\\alpha/2}/3 + ",
      "Z_{1-\\beta}\\sqrt{2p_2 - 1 - (2p_1-1)^2}\\right)^2}{(2p_1-1)^2/4}$$",
      "$$\\tau = 2p_1 - 1$$"
    ),
    explanation = paste(
      "Use this to test whether two continuous variables are associated",
      "WITHOUT assuming bivariate normality -- the nonparametric",
      "alternative to the Pearson-correlation test in the Correlation",
      "module, based on the probability that pairs of observations are",
      "\"concordant\" (both variables move the same direction) rather",
      "than on the raw values.",
      "",
      "- **p1 (concordance probability)** - P((X1-X2)(Y1-Y2) > 0) for two",
      "  independent pairs: the probability that a randomly chosen pair",
      "  of subjects is concordant. Exactly 0.5 under independence; this",
      "  directly determines Kendall's tau via tau = 2\\*p1 - 1, so an",
      "  expected tau of 0.4 corresponds to p1 = 0.7.",
      "- **p2** - a higher-order concordance probability (three",
      "  independent pairs sharing one member) needed for the variance",
      "  of the test statistic under the alternative.",
      "- **alpha, power** - as elsewhere.",
      sep = "\n"
    ),
    worked_example = paste(
      "Chow, Shao & Wang (2003), Example 14.4: with p1 = 0.6",
      "(tau = 0.2) and p2 = 0.7, at alpha = 0.05 and 80% power, this",
      "calculator returns n = 135, matching the textbook's own worked",
      "answer exactly.",
      sep = "\n"
    ),
    citation = paste(
      "Chow SC, Shao J, Wang H. Sample Size Calculations in Clinical",
      "Research. New York: Marcel Dekker; 2003. Section 14.4."
    ),
    backend = "closed form written out in the app, equal to TrialSize::Nonpara.Independ() (compared with the package in the tests; the package is not a dependency)"
  ),

  kruskal_wallis = list(
    title = "Kruskal-Wallis Test (k Independent Groups)",
    formula_latex = paste0(
      "$$n_{\\text{ANOVA}} \\text{ solved from } k, f, \\alpha, \\text{power (Cohen 1988)}$$",
      "$$n_{\\text{per group}} = \\left\\lceil n_{\\text{ANOVA}} \\times \\frac{\\pi}{3} \\right\\rceil$$"
    ),
    explanation = paste(
      "Use this to compare k >= 3 independent groups on a continuous or",
      "ordinal outcome WITHOUT assuming normality -- the nonparametric",
      "alternative to one-way ANOVA in the Means module, based on ranks",
      "across all groups rather than raw values.",
      "",
      "- **k** - the number of groups (use the Wilcoxon rank-sum design",
      "  above for k = 2).",
      "- **f (Cohen's f)** - the same standardized effect size the ANOVA",
      "  design uses (small ~0.10, medium ~0.25, large ~0.40).",
      "- **alpha, power** - as elsewhere.",
      "",
      "No installed package provides a genuine k-sample rank-test closed",
      "form (unlike this module's other three designs, each a direct",
      "TrialSize:: formula) -- so this uses the approach this project's",
      "own feasibility review named for this item: solve the equivalent",
      "one-way ANOVA sample size at the same Cohen's f, then inflate it by",
      "the classical asymptotic relative efficiency (ARE) of the",
      "Kruskal-Wallis test relative to ANOVA under normality, 3/pi ~ 0.955",
      "(Hodges & Lehmann 1956) -- the same constant that relates the",
      "Wilcoxon rank-sum test to the two-sample t-test. This is an",
      "asymptotic approximation, not an exact finite-sample formula, and",
      "is conservative (adequately large, if anything) for many",
      "non-normal distributions, since the Kruskal-Wallis test's",
      "efficiency relative to ANOVA is often *higher* than 3/pi when the",
      "data are non-normal.",
      "",
      "**Other ways to enter the effect.** Cohen's f can be worked out from the group means and the common SD, or from eta-squared.",
      sep = "\n"
    ),
    worked_example = paste(
      "For k = 3 groups and a medium effect (f = 0.25) at alpha = 0.05",
      "and 80% power, one-way ANOVA needs n = 53 per group; this",
      "calculator inflates that by pi/3 to n = 56 per group (168 total)",
      "for the Kruskal-Wallis test -- independently confirmed by",
      "simulation: running the actual `kruskal.test()` on 5,000",
      "replicates of 3-group data at this exact effect size gives an",
      "empirical power of 0.812 at n = 56 (closely matching the 0.80",
      "target), versus only 0.787 at the unadjusted ANOVA n = 53.",
      sep = "\n"
    ),
    citation = paste(
      "Hodges JL, Lehmann EL. The Efficiency of Some Nonparametric",
      "Competitors of the t-Test. Ann Math Stat. 1956;27(2):324-335",
      "(asymptotic relative efficiency 3/pi); Lehmann EL. Nonparametrics:",
      "Statistical Methods Based on Ranks. Holden-Day; 1975; Cohen J.",
      "Statistical Power Analysis for the Behavioral Sciences. 2nd ed.",
      "Lawrence Erlbaum Associates; 1988 (one-way ANOVA power analysis,",
      "as implemented by pwr::pwr.anova.test)."
    ),
    backend = "closed form written out in the app, equal to pwr::pwr.anova.test() inflated by the 3/pi asymptotic relative efficiency (Hodges & Lehmann 1956) (compared with the package in the tests; the package is not a dependency)"
  ),

  jonckheere_terpstra = list(
    title = "Jonckheere-Terpstra Test (Ordered Alternatives)",
    formula_latex = paste0(
      "$$N = \\frac{(Z_{1-\\alpha/2} + Z_{1-\\beta})^2\\,(1 - \\sum w_i^3)}{9\\,(1 - \\sum w_i^2)^2\\,(p_1 - 1/2)^2}, ",
      "\\quad w_i = n_i/N \\quad (Z_{1-\\alpha} \\text{ for a one-sided test})$$"
    ),
    explanation = paste(
      "Use this to test for a trend in an outcome across k *ordered*",
      "groups (e.g. increasing dose levels, disease severity stages)",
      "WITHOUT assuming normality. It has more power than the",
      "Kruskal-Wallis design above when the groups do follow an order.",
      "",
      "- **k** - the number of groups, of equal size here (the function",
      "  `calc_jonckheere_terpstra()` also takes unequal sizes).",
      "- **The trend**, stated in one of two ways: the difference between",
      "  the means of neighbouring groups in SDs, for an outcome that is",
      "  about normal and changes evenly; or **p1**, the probability that,",
      "  of two subjects from different groups, the one from the later",
      "  group has the larger value (0.5 with no trend).",
      "- **Test** - two-sided, or one-sided for a trend in the expected",
      "  direction only.",
      "- **alpha, power** - as elsewhere.",
      "",
      "The formula compares the test's expected value under the trend with",
      "its variance under no trend, as Noether (1987) does for the Wilcoxon",
      "and other rank tests; with two groups it is Noether's formula for",
      "the rank-sum test.",
      sep = "\n"
    ),
    worked_example = paste(
      "Three equal groups and p1 = 0.6, two-sided alpha = 0.05 and 80%",
      "power: the sum of w squared is 1/3 and of w cubed 1/9, so N = 7.85 x",
      "0.889 / (9 x 0.444 x 0.01) = 174.4, **59 per group** (177 in all).",
      "Four groups whose means rise by 0.25 SD from each to the next need",
      "**28 per group**. Simulated trials of both sizes reach 80% power.",
      "",
      "Up to version 1.1.1 this page used the formula for Kendall's tau",
      "between two continuous variables and gave 135 in all for p1 = 0.6",
      "whatever the number of groups, which has 54% power with two groups",
      "and 70% with three: subjects of one group are tied, which that",
      "formula does not allow for.",
      sep = "\n"
    ),
    citation = paste(
      "Noether GE. Sample size determination for some common nonparametric",
      "tests. J Am Stat Assoc. 1987;82(398):645-647 (the approach); null",
      "variance of the statistic: Hollander M, Wolfe DA. Nonparametric",
      "Statistical Methods. 2nd ed. Wiley; 1999. Test: Jonckheere AR.",
      "Biometrika. 1954;41(1-2):133-145."
    ),
    backend = "closed form written out in the app (checked by simulation in the tests)"
  ),

  friedman = list(
    title = "Friedman Test (k Related/Repeated Measurements)",
    formula_latex = paste0(
      "$$n_{\\text{RM-ANOVA}} \\text{ solved from } k, f, \\alpha, \\text{power (Cohen 1988)}$$",
      "$$ARE = \\frac{3}{\\pi}\\cdot\\frac{k}{k+1} \\quad n_{\\text{Friedman}} = \\left\\lceil n_{\\text{RM-ANOVA}} / ARE \\right\\rceil$$"
    ),
    explanation = paste(
      "Use this to compare k >= 3 related/repeated measurements (e.g. the",
      "same subjects measured at k time points, or under k treatment",
      "conditions) WITHOUT assuming normality -- the nonparametric",
      "alternative to the one-group within-subjects design in the",
      "RM-ANOVA / Mixed ANOVA module, based on within-subject ranks",
      "rather than raw values.",
      "",
      "- **k** - the number of repeated measurements/conditions (use the",
      "  Wilcoxon signed-rank design above for k = 2).",
      "- **f (Cohen's f)** - the usual f: the SD of the k means divided by",
      "  the SD of one measurement (0.10 small, 0.25 medium, 0.40 large).",
      "- **Correlation** between two measurements of the same subject. f is",
      "  multiplied by sqrt(k / (1 - correlation)) before the calculation;",
      "  tick the box if your f has been adjusted already.",
      "- **nscor** - nonsphericity correction (1 = sphericity assumption",
      "  met), same as the RM-ANOVA module.",
      "- **alpha, power** - as elsewhere.",
      "",
      "Like the Kruskal-Wallis design above, no installed package provides",
      "a genuine closed form for the Friedman test's sample size -- so",
      "this solves the equivalent one-group within-subjects RM-ANOVA",
      "sample size at the same Cohen's f, then inflates it by the",
      "asymptotic relative efficiency (ARE) of Friedman relative to",
      "RM-ANOVA under normality. Unlike Kruskal-Wallis's constant 3/pi",
      "(which applies for any number of groups), Friedman's ARE also",
      "depends on k itself: ARE = (3/pi) x k/(k+1), only approaching the",
      "familiar 3/pi limit as k grows large (Zimmerman & Zumbo 1993). This",
      "is an asymptotic approximation, not an exact finite-sample formula.",
      "",
      "**Other ways to enter the effect.** Cohen's f can be worked out from the group means and the common SD, or from eta-squared.",
      sep = "\n"
    ),
    worked_example = paste(
      "For k = 4 repeated measurements, a medium effect (f = 0.25) and a",
      "correlation of 0.5 between a subject's measurements, at alpha = 0.05",
      "and 80% power, the equivalent one-group within-subjects RM-ANOVA",
      "needs n = 24; the ARE for k = 4 is (3/pi) x 4/5 = 0.764, so this",
      "calculator inflates n to 32 for the Friedman test, and simulated",
      "studies of 32 subjects reach 83% power. (Entering 0.25 as an f that",
      "is already adjusted gives 231, which is what this page did up to",
      "version 1.1.1.)",
      "Independently confirmed by simulation: searching for the n at which",
      "the actual `stats::friedman.test()` and a from-scratch RM-ANOVA",
      "F-test each cross 80% empirical power, on identical simulated",
      "compound-symmetric data (k = 4), gives a ratio",
      "n_Friedman/n_RM-ANOVA of about 1.28 -- closely matching this",
      "formula's predicted 1/ARE = pi/3 x 5/4 = 1.31.",
      sep = "\n"
    ),
    citation = paste(
      "Zimmerman DW, Zumbo BD. Relative power of the Wilcoxon test, the",
      "Friedman test, and repeated-measures ANOVA on ranks. J Exp Educ.",
      "1993;62(1):75-86 (ARE = (3/pi) x k/(k+1)); Cohen J. Statistical",
      "Power Analysis for the Behavioral Sciences. 2nd ed. Lawrence",
      "Erlbaum Associates; 1988 (repeated-measures ANOVA power analysis)."
    ),
    backend = "calc_rm_anova() inflated by the (3/pi)*k/(k+1) asymptotic relative efficiency (Zimmerman & Zumbo 1993)"
  ),
  ks_two_sample = list(
    title = "Kolmogorov-Smirnov Test (Two Independent Samples), via Monte Carlo Simulation",
    formula_latex = paste0(
      "$$\\hat{\\text{power}}(n) = \\frac{1}{R}\\sum_{r=1}^{R} \\mathbb{1}\\left[",
      "\\text{ks.test}(X_r, Y_r)_{p\\text{-value}} < \\alpha\\right]$$",
      "$$X_r \\sim N(0,1)^{n_1}, \\quad Y_r \\sim N(\\delta,1)^{n_2}$$"
    ),
    explanation = paste(
      "Unlike every other design in this module, the two-sample",
      "Kolmogorov-Smirnov (KS) test has NO closed-form power/sample-size",
      "formula against a general alternative -- its power depends on the",
      "full shape of the difference between the two groups' distributions,",
      "not a single effect-size number, so the asymptotic-relative-",
      "efficiency shortcuts used elsewhere in this module don't apply.",
      "This design instead does exactly what this app's own checklist",
      "names for this situation: direct Monte Carlo simulation of the",
      "actual test.",
      "",
      "- **effect_size** - a standardized mean shift between two Normal",
      "  distributions with equal variance (comparable to Cohen's d for",
      "  the t-test) -- a representative benchmark scenario for framing",
      "  the KS test's sensitivity to a location shift, not a claim that",
      "  real data will be exactly Normal. KS power for a genuinely",
      "  different kind of distributional difference (a scale change, a",
      "  shape change, heavy tails) will differ from what's reported here.",
      "- **nsim** - the number of simulated datasets drawn per candidate",
      "  sample size while searching; more replicates reduce the Monte",
      "  Carlo sampling error in the reported n and achieved power, at the",
      "  cost of runtime.",
      "- **alpha, power, n_ratio** - as elsewhere.",
      "",
      "Because this searches by simulation, the result carries ordinary",
      "Monte Carlo error (bigger than the negligible rounding error of a",
      "closed-form calculation) -- re-running with a different seed or a",
      "larger nsim will give a slightly different but converging answer.",
      sep = "\n"
    ),
    worked_example = paste(
      "A medium shift (effect_size = 0.5, comparable to Cohen's d = 0.5),",
      "alpha = 0.05, 80% power, equal groups, nsim = 500: this calculator",
      "returns n = 91 per group (182 total), achieved simulated power",
      "0.797. For comparison, the equivalent two-sample t-test (which IS",
      "the optimal test against exactly this Normal location-shift",
      "alternative) needs only n = 64/group -- the KS test's well-known",
      "efficiency loss against a plain mean shift, since it is a",
      "general-purpose omnibus test for ANY distributional difference,",
      "not one tuned to detect a location shift specifically.",
      sep = "\n"
    ),
    citation = paste(
      "Massey FJ Jr. The Kolmogorov-Smirnov test for goodness of fit.",
      "J Am Stat Assoc. 1951;46(253):68-78 (defines the two-sample KS",
      "test statistic; no general power formula is given there or",
      "anywhere else in the literature for an arbitrary alternative, which",
      "is why direct simulation -- as this app's own checklist recommends",
      "for this test -- is used here instead)."
    ),
    backend = "direct Monte Carlo simulation of stats::ks.test()"
  ),
  wald_wolfowitz = list(
    title = "Wald-Wolfowitz Runs Test (Two Independent Samples), via Monte Carlo Simulation",
    formula_latex = paste0(
      "$$\\hat{\\text{power}}(n) = \\frac{1}{R}\\sum_{r=1}^{R} \\mathbb{1}\\left[",
      "\\text{runs.test}(\\text{labels}_r)_{p\\text{-value}} < \\alpha\\right]$$",
      "$$\\text{labels}_r = \\text{group labels of } (X_r, Y_r), ",
      "\\text{ sorted by pooled value}$$"
    ),
    explanation = paste(
      "Like the Kolmogorov-Smirnov design above, the Wald-Wolfowitz runs",
      "test has NO closed-form power/sample-size formula against a",
      "general alternative. It tests whether two independent samples come",
      "from the same distribution by pooling both samples, sorting the",
      "combined values, and counting \"runs\" -- unbroken stretches of the",
      "same group's label -- in that sorted sequence: too few runs means",
      "the two groups' values cluster apart from each other (evidence of",
      "a real difference) rather than interleaving as they would if both",
      "samples came from the same distribution.",
      "",
      "- **effect_size** - a standardized mean shift between two Normal",
      "  distributions with equal variance (comparable to Cohen's d) --",
      "  a representative benchmark scenario, not a generality claim.",
      "- **nsim** - simulated datasets drawn per candidate sample size",
      "  while searching; more replicates reduce Monte Carlo sampling",
      "  error at the cost of runtime.",
      "- **alpha, power, n_ratio** - as elsewhere.",
      "",
      "As with the KS design, the result carries ordinary Monte Carlo",
      "sampling error rather than the negligible rounding error of a",
      "closed-form calculation.",
      sep = "\n"
    ),
    worked_example = paste(
      "A large shift (effect_size = 0.8), alpha = 0.05, 80% power, equal",
      "groups, nsim = 500: this calculator returns n = 216 per group (432",
      "total), simulated achieved power 0.817. This is far more than the",
      "equivalent Kolmogorov-Smirnov design's n = 37/group at the same",
      "effect size -- the runs test is known to be a comparatively weak",
      "omnibus test against a plain location shift (it discards the",
      "actual magnitude of each observation, using only its rank position",
      "relative to the pooled sequence), so this large a gap between the",
      "two general-purpose distribution-free tests is expected, not a",
      "sign of an error.",
      sep = "\n"
    ),
    citation = paste(
      "Wald A, Wolfowitz J. On a test whether two samples are from the",
      "same population. Ann Math Stat. 1940;11(2):147-162 (defines the",
      "two-sample runs test; no general power formula is given there or",
      "anywhere else in the literature for an arbitrary alternative,",
      "which is why direct simulation -- as this app's own checklist",
      "recommends for this test -- is used here instead)."
    ),
    backend = "direct Monte Carlo simulation of the Wald-Wolfowitz runs test (closed form, identical to tseries::runs.test(), which it is tested against)"
  ),

  animal_rank_test = list(
    title = "Animal / Preclinical K-Sample Rank Test (Lehmann Alternative)",
    formula_latex = paste0(
      "$$H_0: \\text{all } k \\text{ groups share the same distribution}$$",
      "$$H_1 \\text{ (Lehmann alternative)}: \\quad ",
      "1 - F_i(x) = [1 - F_1(x)]^{\\theta_i}, \\quad \\theta_i = OR_i$$"
    ),
    explanation = paste(
      "Heller (2006) targets a specifically preclinical/animal-study",
      "setting: small planned group sizes, one control group and one or",
      "more treated groups, and an effect expressed as an odds ratio",
      "under the Lehmann alternative -- a proportional-odds-style shift",
      "in the whole outcome distribution -- rather than a location-shift",
      "effect size like Cohen's d, which rarely matches how a preclinical",
      "effect is actually anticipated (e.g. \"the treated group's",
      "response is expected to be about 4x more likely to exceed any",
      "given value than control's\").",
      "",
      "No closed-form solve-for-n exists for either rank statistic under",
      "this alternative, so `clinfun::power.ladesign()` computes",
      "power-given-n via its own internal Monte Carlo simulation of the",
      "actual test statistic, and this design searches over n by calling",
      "that engine directly -- the same pattern already used above for",
      "the Kolmogorov-Smirnov and Wald-Wolfowitz designs.",
      "",
      "- **Kruskal-Wallis** - an omnibus test (any group differs from any",
      "  other); two-sided only.",
      "- **Jonckheere-Terpstra** - tests for an ORDERED trend across",
      "  groups (e.g. a dose-response); supports a one-sided alternative",
      "  when the expected direction of the trend is known in advance.",
      "- **odds_ratio** - one value per non-control group (or a single",
      "  value applied to all of them), each the assumed odds ratio of",
      "  that group's outcome distribution vs. the control's under the",
      "  Lehmann alternative.",
      sep = "\n"
    ),
    worked_example = paste(
      "k = 2 groups (1 control, 1 treated), odds ratio = 4, alpha = 0.05,",
      "80% power, Kruskal-Wallis statistic: this calculator returns n = 13",
      "per group (26 total), simulated achieved power 0.805 -- reproducing",
      "`power.ladesign()`'s own documented example exactly",
      "(`power.ladesign(c(9,7), 4, statistic=\"Kruskal-Wallis\")` gives",
      "power = 0.588 at the package's own n=9/n=7, confirming this",
      "calculator's search engine calls the identical underlying",
      "function). A 3-group Jonckheere-Terpstra example (odds ratios 2 and",
      "4 vs. control) similarly reproduces the package's own power=0.659",
      "(two-sided) / 0.771 (one-sided) at its own documented group sizes.",
      sep = "\n"
    ),
    citation = paste(
      "Heller G. Power calculations for preclinical studies using a",
      "K-sample rank test and the Lehmann alternative hypothesis. Stat",
      "Med. 2006;25(15):2543-2553."
    ),
    backend = "clinfun::power.ladesign() (own internal Monte Carlo simulation), searched over n via this app's shared exponential-search-then-bisection engine"
  )
)
