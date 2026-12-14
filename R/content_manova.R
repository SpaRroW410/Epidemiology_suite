# Metadata for the MANOVA / Hotelling's T-squared module: formula text,
# plain-language explanation, worked example, and citation. Content is
# data, rendered generically by mod_manova.R (SDD 4.2: "content is data,
# not hardcoded UI").

manova_content <- list(
  hotelling = list(
    title = "Two-Group Hotelling's T-Squared Test (MANOVA, Two Groups)",
    formula_latex = paste0(
      "$$D^2 = (\\mu_1-\\mu_2)'\\Sigma^{-1}(\\mu_1-\\mu_2) \\quad \\text{(squared Mahalanobis distance)}$$",
      "$$n \\text{ solved from noncentral } F(p,\\, 2n-p-1),\\ \\lambda = \\tfrac{n}{2}D^2$$"
    ),
    explanation = paste(
      "Use this to compare two independent groups on SEVERAL continuous",
      "outcome variables JOINTLY (e.g. several symptom-severity scores,",
      "or several biomarkers measured at once) -- the two-group special",
      "case of MANOVA, testing whether the two groups' mean VECTORS",
      "differ, using Hotelling's T-squared statistic. This is more",
      "appropriate than running a separate t-test on each outcome",
      "variable when the outcomes are correlated and you want a single",
      "overall test that (implicitly) controls the combined Type I error",
      "across all of them.",
      "",
      "- **p (number of response variables)** - how many outcome",
      "  variables are being compared jointly (use the Means module's",
      "  \"Two independent means\" design instead if p = 1, a single",
      "  outcome).",
      "- **D-squared (squared Mahalanobis distance)** - the multivariate",
      "  generalization of Cohen's d-squared: how far apart the two",
      "  groups' mean vectors are, standardized by their (assumed common)",
      "  covariance structure. Conventionally, small ~0.25, medium ~0.50,",
      "  large ~1.0 (loosely following Cohen's d benchmarks applied per",
      "  dimension), though the right value depends heavily on how",
      "  correlated the outcome variables are -- pilot data or a",
      "  hypothesized mean-vector/covariance-matrix pair is the most",
      "  reliable source.",
      "- **alpha, power** - as elsewhere.",
      "",
      "Hotelling's T-squared test statistic, converted to an F statistic",
      "with p and 2n-p-1 degrees of freedom (n = the size of EACH of the",
      "two equal-sized groups), follows a noncentral F distribution under",
      "the alternative with noncentrality (n/2) x D-squared -- exactly the",
      "same noncentral-F machinery already used elsewhere in this app",
      "(the ANOVA/regression F-test modules), just with a different",
      "effect-size/df mapping specific to the multivariate two-sample",
      "case.",
      sep = "\n"
    ),
    worked_example = paste(
      "At p = 1 outcome variable, this reduces EXACTLY to the ordinary",
      "two-independent-samples t-test: D-squared = Cohen's d-squared, and",
      "for d = 0.5, alpha = 0.05, power = 0.80 this calculator returns",
      "n = 64 per group -- identical to the Means module's own",
      "two-independent-means design for the same d (both derive from the",
      "identical noncentral-F/t relationship).",
      "",
      "For a genuine multivariate case, p = 3 correlated outcome",
      "variables with squared Mahalanobis distance D-squared = 0.1243,",
      "alpha = 0.05, and 80% power: this calculator returns n = 178 per",
      "group (356 total). Independently confirmed by a 5,000-replicate",
      "Monte Carlo simulation -- generating trivariate normal data for",
      "both groups and computing the actual two-sample Hotelling's",
      "T-squared statistic on each replicate -- giving an empirical power",
      "of 0.8068, closely matching the 0.80 target.",
      sep = "\n"
    ),
    citation = paste(
      "Rencher AC. Methods of Multivariate Analysis. 2nd ed. New York:",
      "Wiley; 2002 (two-sample Hotelling's T-squared power via the",
      "noncentral F distribution). Vonesh EF, Schork MA. Sample sizes in",
      "the multivariate analysis of repeated measurements. Biometrics.",
      "1986;42(3):601-610 (the general noncentral-F approach to",
      "multivariate sample-size planning that this app's own docs name",
      "for the MANOVA checklist item)."
    ),
    backend = "closed-form (noncentral F distribution, Rencher 2002)"
  ),

  k_groups = list(
    title = "One-Way MANOVA, k Groups (Global Test)",
    formula_latex = paste0(
      "$$B = \\frac{1}{k}\\sum_{g=1}^{k} (\\mu_g - \\bar\\mu)(\\mu_g - \\bar\\mu)', \\qquad \\phi_1, \\dots, \\phi_s ",
      "\\text{ eigenvalues of } \\Sigma^{-1}B,\\ s = \\min(p, k-1)$$",
      "$$V = \\sum_i \\frac{\\phi_i}{1+\\phi_i}, \\quad f^2 = \\frac{V}{s - V}, \\quad ",
      "F \\sim F'\\!\\left(p(k-1),\\ s(N-k-p+s),\\ \\lambda = N\\,s\\,f^2\\right)\\ \\text{(Pillai's trace)}$$"
    ),
    explanation = paste(
      "Use this to compare **three or more** independent groups on several continuous outcomes at once, with the overall",
      "MANOVA test that all the groups have the same mean vector (for two groups it gives the same answer as Hotelling's",
      "T-squared above).",
      "",
      "- **Expected means** - one row per group, one value per outcome in each row (rows on separate lines or separated by",
      "  semicolons). Only the differences between the groups matter.",
      "- **SDs of the outcomes** - one value for all of them, or one per outcome, and the **correlation** between two outcomes",
      "  in the same person (assumed the same for every pair).",
      "- **Test** - Pillai's trace (the default, the most robust), Wilks' lambda or the Hotelling-Lawley trace. They differ",
      "  little unless the group differences lie along more than one direction.",
      "",
      "The population means and covariance matrix give the value each statistic would take in the population; it is turned",
      "into an effect size f-squared and power comes from the noncentral F distribution of the usual F approximation, with",
      "noncentrality N x s x f-squared (the O'Brien-Shieh form, also used by G*Power). This is exact for one outcome (the",
      "one-way ANOVA F test) and for two groups (Hotelling's T-squared); for the cases in between, simulations of the MANOVA",
      "test agree with it within a few percentage points.",
      "",
      "- **Relative group sizes** - leave blank for equal groups, or give one number per group (e.g. 2, 1, 1, 1 for a control",
      "  group twice the size of the others). B then weights each group by its share of the sample, and each group is",
      "  rounded up to a whole number; the result lists the size of every group. Still exact for one outcome and for two",
      "  groups.",
      sep = "\n"
    ),
    worked_example = paste(
      "Four groups, three outcomes with SD 1 and correlation 0.4, expected means (0, 0, 0), (0.3, 0.2, 0.1), (0.5, 0.1, 0.4)",
      "and (0.1, 0.4, 0.2); alpha 5%, 80% power. The eigenvalues of Sigma^-1 B are 0.0600, 0.0191 and 0.0064, so Pillai's V =",
      "0.0817 and f-squared = 0.0817 / (3 - 0.0817) = 0.0280. With 48 per group (N = 192) the noncentrality is 192 x 3 x 0.0280",
      "= 16.1 on 9 and 564 degrees of freedom: power 80.7%, so **48 per group** (192 in all); 47 per group with Wilks' lambda or",
      "the Hotelling-Lawley trace. R's own manova() on 3,000 simulated data sets of that size rejected 80.2% of the time.",
      "With the first group twice the size of the others (2, 1, 1, 1): 81, 41, 41 and 41 (204 in all); manova() on 2,000",
      "simulated data sets rejected 78.5% of the time (SE 0.9), with a type I error rate of 4.7%. One outcome with groups",
      "1 : 2 : 3 equals the unequal-n ANOVA F test, and two groups 1 : 3 Hotelling's T-squared for n1 = 82, n2 = 244, exactly.",
      sep = "\n"
    ),
    citation = paste(
      "Shieh G. A comparative study of power and sample size calculations for multivariate general linear models.",
      "Multivariate Behav Res. 2003;38(3):285-307. doi:10.1207/S15327906MBR3803_01 (not read: the form is checked by the",
      "exact special cases and by simulation). Muller KE, Peterson BL. Practical methods for computing power in testing the",
      "multivariate general linear hypothesis. Comput Stat Data Anal. 1984;2:143-158."
    ),
    backend = "closed form (noncentral F, O'Brien-Shieh noncentrality); exact against pwr.anova.test and Hotelling, simulated otherwise"
  )
)
