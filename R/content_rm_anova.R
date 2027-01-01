# Metadata for the RM-ANOVA / Mixed ANOVA module: formula text,
# plain-language explanation, worked example, and citation. Content is
# data, rendered generically by mod_rm_anova.R (SDD 4.2: "content is
# data, not hardcoded UI").

rm_anova_content <- list(
  between = list(
    title = "Repeated-Measures ANOVA -- Between-Subjects Effect",
    formula_latex = paste0(
      "$$df_1 = n_g - 1, \\quad df_2 = n - n_g, \\quad \\lambda = f_{adj}^2 \\, n \\, \\epsilon$$",
      "$$f_{adj} = f\\sqrt{\\frac{n_m}{1 + (n_m - 1)\\rho}} \\quad (\\epsilon = 1 \\text{ when } \\rho \\text{ is given})$$",
      "$$\\text{Power} = P\\!\\left(F_{df_1, df_2, \\lambda} > F_{1-\\alpha; df_1, df_2}\\right)$$"
    ),
    explanation = paste(
      "Tests whether the between-subjects grouping factor (e.g. treatment",
      "arm) has an overall effect, averaged across the repeated",
      "measurements, in a repeated-measures or mixed (split-plot)",
      "ANOVA design.",
      "",
      "- **ng** - number of between-subjects groups (>= 2).",
      "- **nm** - number of repeated measurements/occasions. More of them",
      "  make each subject's average more precise, less so when they are",
      "  highly correlated.",
      "- **f** - the usual Cohen's f (Cohen 1988): the SD of the group means",
      "  divided by the SD of one measurement; small = 0.10, medium = 0.25,",
      "  large = 0.40.",
      "- **Correlation (rho)** between two measurements of the same subject.",
      "  f is multiplied by sqrt(nm / (1 + (nm - 1) rho)) before the",
      "  calculation. Tick the box if your f has been adjusted already, as",
      "  `WebPower::wp.rmanova()` expects.",
      "- **nscor (epsilon)** - a nonsphericity correction coefficient in",
      "  (0, 1]; 1 = sphericity assumption fully met (Cohen's original",
      "  case). Lower values (down to 1/(nm-1)) inflate the required",
      "  sample size to compensate for violated sphericity. It concerns the",
      "  within-subjects and interaction tests; with a correlation given it",
      "  is not applied to this effect.",
      "- **alpha, power** - as elsewhere.",
      "",
      "**Other ways to enter the effect.** Cohen's f can be worked out from the group means and the common SD, or from eta-squared (the share of the variance of one measurement, not the partial eta-squared of a repeated-measures ANOVA table).",
      sep = "\n"
    ),
    worked_example = paste(
      "Three groups measured four times, a medium effect (f = 0.25) and a",
      "correlation of 0.5 between a subject's measurements: f becomes",
      "0.316 and **100 subjects** are needed in all (34 per group).",
      "Simulated studies of 34 per group reach 80% power.",
      "",
      "WebPower::wp.rmanova()'s own documented example: with 3 groups",
      "(ng = 3), 4 repeated measurements (nm = 4), an already adjusted",
      "effect size f = 0.36, and a nonsphericity correction of 0.7, a sample",
      "of n = 110 gives",
      "80.29% power -- this calculator solves the same equation for the",
      "sample size needed to reach 80% power and returns n = 110.",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Lawrence Erlbaum Associates; 1988. Reference implementation:",
      "Zhang Z, Yuan K-H. WebPower: Basic and Advanced Statistical Power",
      "Analysis. R package."
    ),
    backend = "closed-form (Cohen 1988; WebPower::wp.rmanova() algorithm, type = 0)"
  ),

  within = list(
    title = "Repeated-Measures ANOVA -- Within-Subjects Effect",
    formula_latex = paste0(
      "$$df_1 = (n_m - 1)\\epsilon, \\quad df_2 = (n - n_g)\\,df_1, ",
      "\\quad \\lambda = f_{adj}^2 \\, n \\, \\epsilon$$",
      "$$f_{adj} = f\\sqrt{\\frac{n_m}{1 - \\rho}}$$",
      "$$\\text{Power} = P\\!\\left(F_{df_1, df_2, \\lambda} > F_{1-\\alpha; df_1, df_2}\\right)$$"
    ),
    explanation = paste(
      "Tests whether the repeated-measurement factor itself (e.g. change",
      "across time points) has an effect, averaged across the",
      "between-subjects groups.",
      "",
      "- **ng** - number of between-subjects groups (>= 1; a single-group",
      "  purely-repeated-measures design is fine here).",
      "- **nm** - number of repeated measurements/occasions (>= 2).",
      "- **f** - the usual Cohen's f for the within-subjects effect: the SD of",
      "  the effect's means divided by the SD of one measurement (0.10 small,",
      "  0.25 medium, 0.40 large).",
      "- **Correlation (rho)** between two measurements of the same subject.",
      "  f is multiplied by sqrt(nm / (1 - rho)) before the calculation: the",
      "  higher the correlation, the fewer subjects. Tick the box if your f",
      "  has been adjusted already, as `WebPower::wp.rmanova()` expects.",
      "- **nscor (epsilon)** - nonsphericity correction, as above.",
      "- **alpha, power** - as elsewhere.",
      "",
      "**Other ways to enter the effect.** Cohen's f can be worked out from the group means and the common SD, or from eta-squared (the share of the variance of one measurement, not the partial eta-squared of a repeated-measures ANOVA table).",
      sep = "\n"
    ),
    worked_example = paste(
      "One group measured three times, a medium effect (f = 0.25), a",
      "correlation of 0.5 and sphericity met: f becomes 0.612 and **28",
      "subjects** are needed. Simulated studies of 28 reach 82% power. (Up to",
      "version 1.1.1 this page asked only for f and gave 156 for 0.25.)",
      "",
      "With 2 groups (ng = 2), 3 repeated measurements (nm = 3), an already",
      "adjusted f = 0.25, and a nonsphericity correction of 0.8, this",
      "calculator returns n = 182 to reach 80% power for the",
      "within-subjects effect (cross-verified by directly running",
      "WebPower::wp.rmanova()'s own extracted algorithm with the same",
      "inputs, since this specific design combination isn't in that",
      "package's own published examples).",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Lawrence Erlbaum Associates; 1988. Reference implementation:",
      "Zhang Z, Yuan K-H. WebPower: Basic and Advanced Statistical Power",
      "Analysis. R package."
    ),
    backend = "closed-form (Cohen 1988; WebPower::wp.rmanova() algorithm, type = 1)"
  ),

  interaction = list(
    title = "Repeated-Measures / Mixed ANOVA -- Group x Time Interaction",
    formula_latex = paste0(
      "$$df_1 = (n_g - 1)(n_m - 1)\\epsilon, \\quad df_2 = (n - n_g)(n_m - 1)\\epsilon, ",
      "\\quad \\lambda = f_{adj}^2 \\, n \\, \\epsilon$$",
      "$$f_{adj} = f\\sqrt{\\frac{n_m}{1 - \\rho}}$$",
      "$$\\text{Power} = P\\!\\left(F_{df_1, df_2, \\lambda} > F_{1-\\alpha; df_1, df_2}\\right)$$"
    ),
    explanation = paste(
      "Tests whether the effect of the repeated-measurement factor",
      "differs across the between-subjects groups (e.g. whether one",
      "treatment arm changes over time differently from another) -- the",
      "classic \"mixed (split-plot) ANOVA\" interaction test.",
      "",
      "- **ng** - number of between-subjects groups (>= 2).",
      "- **nm** - number of repeated measurements/occasions (>= 2).",
      "- **f** - the usual Cohen's f for the interaction: the SD of",
      "  the effect's means divided by the SD of one measurement (0.10 small,",
      "  0.25 medium, 0.40 large).",
      "- **Correlation (rho)** between two measurements of the same subject.",
      "  f is multiplied by sqrt(nm / (1 - rho)) before the calculation: the",
      "  higher the correlation, the fewer subjects. Tick the box if your f",
      "  has been adjusted already, as `WebPower::wp.rmanova()` expects.",
      "- **nscor (epsilon)** - nonsphericity correction, as above.",
      "- **alpha, power** - as elsewhere.",
      "",
      "**Other ways to enter the effect.** Cohen's f can be worked out from the group means and the common SD, or from eta-squared (the share of the variance of one measurement, not the partial eta-squared of a repeated-measures ANOVA table).",
      sep = "\n"
    ),
    worked_example = paste(
      "Two groups measured three times, a medium interaction (f = 0.25), a",
      "correlation of 0.5 and sphericity met: **28 subjects** in all (14 per",
      "group). Simulated studies of this size reach 81% power.",
      "",
      "With 3 groups (ng = 3), 3 repeated measurements (nm = 3), an already",
      "adjusted f = 0.25, and a nonsphericity correction of 0.8, this",
      "calculator returns n = 226 to reach 80% power for the",
      "group-by-time interaction (again cross-verified by directly",
      "running WebPower::wp.rmanova()'s own extracted algorithm with the",
      "same inputs).",
      sep = "\n"
    ),
    citation = paste(
      "Cohen J. Statistical Power Analysis for the Behavioral Sciences.",
      "2nd ed. Lawrence Erlbaum Associates; 1988. Reference implementation:",
      "Zhang Z, Yuan K-H. WebPower: Basic and Advanced Statistical Power",
      "Analysis. R package."
    ),
    backend = "closed-form (Cohen 1988; WebPower::wp.rmanova() algorithm, type = 2)"
  )
)
