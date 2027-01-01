# Metadata for the Crossover and N-of-1 Trials module: formula text,
# plain-language explanation, worked example, and citation. Content is
# data, rendered generically by mod_crossover.R (SDD 4.2: "content is
# data, not hardcoded UI").

crossover_content <- list(
  crossover_2x2 = list(
    title = "2x2 Crossover Trial (Continuous Outcome) -- Test for a Difference",
    formula_latex = paste0(
      "$$n_{sequence} = \\frac{\\left(Z_{1-\\alpha/2}+Z_{1-\\beta}\\right)^2\\sigma_d^2}",
      "{2\\delta^2}, \\qquad n_{total} = 2\\,n_{sequence}, \\qquad \\sigma_d = \\sqrt{2}\\,\\sigma_{within}$$"
    ),
    explanation = paste(
      "Use this for a **2x2 crossover trial** with a continuous outcome,",
      "testing whether two treatments differ in their mean effect (not an",
      "equivalence/non-inferiority test -- for that, see the Equivalence",
      "(TOST) module). Subjects are randomized to one of two sequences",
      "(treatment A then B, or B then A, each separated by a washout",
      "period long enough to eliminate carryover), so each subject acts",
      "as their own control.",
      "",
      "- **delta** - the true mean difference you want to be able to",
      "  detect (test minus control).",
      "- **sigma** - a standard deviation; say which one you have. The",
      "  formula uses the **SD of each subject's difference** between the two",
      "  treatments. If you have the **within-subject SD** (how much repeated",
      "  measurements of one subject on one treatment vary, or the residual",
      "  SD of a mixed model), choose it: a difference between two such",
      "  measurements varies more, by the square root of 2, and the page",
      "  converts it. Neither is the between-subject SD of a parallel-group",
      "  trial, which is usually much larger; that is why crossover designs",
      "  need far fewer subjects.",
      "- **alpha, power** - as elsewhere (two-sided test).",
      "",
      "n_sequence is the number of subjects needed in EACH of the two",
      "sequences; the total trial enrollment is twice that (equal",
      "allocation across the two sequences).",
      sep = "\n"
    ),
    worked_example = paste(
      "An SD of the differences of 0.4, a difference to detect of 0.2,",
      "alpha = 0.05 (two-sided) and 80% power give n = 15.7 per sequence",
      "-> 16 per sequence (32 total). If 0.4 is instead the within-subject",
      "SD, the differences have an SD of 0.566 and 32 per sequence (64",
      "total) are needed; simulated trials confirm both. (Up to version",
      "1.1.1 this page asked for the within-subject SD but used it as the SD",
      "of the differences, which gives half the subjects needed.)",
      "This reproduces `TrialSize::TwoSampleCrossOver.Equality()`'s output",
      "exactly for these inputs.",
      sep = "\n"
    ),
    citation = "Chow SC, Shao J, Wang H. Sample Size Calculations in Clinical Research. New York: Marcel Dekker; 2003. Chapter 3.",
    backend = "closed form written out in the app, equal to TrialSize::TwoSampleCrossOver.Equality() (compared with the package in the tests; the package is not a dependency)"
  ),

  nof1_program = list(
    title = "Personalized (N-of-1) Trials -- Randomized Evaluation Against Standard of Care",
    formula_latex = paste0(
      "$$\\tau^2 = \\frac{(1-\\rho)\\sigma^2}{m}, \\quad s = \\sqrt{\\sigma_B^2 + \\tau^2}, \\quad ",
      "\\Delta = 2\\mu_B\\left\\{\\Phi\\!\\left(\\tfrac{\\mu_B}{s}\\right) - p_1\\right\\} + \\frac{2\\sigma_B^2}{s}\\,\\phi\\!\\left(\\tfrac{\\mu_B}{s}\\right)$$",
      "$$n_{arm} = \\frac{(z_{1-\\alpha} + z_{1-\\beta})^2\\,\\{\\mathrm{var}(y^*) + \\mathrm{var}(y')\\}}{\\Delta^2}, \\qquad ",
      "m^* = \\frac{2T}{\\sqrt{9 + 8\\xi T} + 3}, \\quad \\xi = \\frac{\\sigma_B^2}{(1-\\rho)\\sigma^2}$$"
    ),
    explanation = paste(
      "An **N-of-1 trial** gives one patient two treatments in several randomized periods, so that the patient can learn",
      "which one works for them. Its value is greatest when patients respond differently (heterogeneity of treatment",
      "effects), as in many rare and chronic diseases. Cheung & Mitsumoto (2022) plan an **evaluation programme**:",
      "patients are randomized to an N-of-1 trial or to standard of care (SOC), and both are followed for T periods.",
      "",
      "- **Experimentation periods m** - in the N-of-1 arm the first m periods randomize the two treatments, half each",
      "  (so m is even). The patient then stays on the treatment that did better for the remaining T - m periods (the",
      "  validation phase). Under SOC the physician picks one treatment, B with probability p1.",
      "- **SD of the treatment effects** - how much the benefit of B over A varies between patients. This is",
      "  the effect size: with no heterogeneity there is nothing to personalize. Say whether you give the SD of the",
      "  *difference* between B and A, or of *half* of it: the paper codes the treatments as -1 and 1, so its sigma_B and",
      "  mu_B are half the difference. Up to version 1.1.1 the page did not say so, and taking the SD of the",
      "  difference for sigma_B gives a program about 4 times too small.",
      "- **Between-patient SD (sigma_A)** and **within-patient SD (sigma)** of a period's outcome, with an optional",
      "  correlation rho between periods (compound symmetry), for example from natural-history or pilot data.",
      "- **Average effect** (on the same scale) - 0 when neither treatment is better on average (then p1 does not matter).",
      "",
      "The outcome compared is the mean over the validation periods; Delta is the improvement in it that the N-of-1",
      "trials bring, and the test is one-sided. n is per arm. m* is the experimentation length that is best for the",
      "patient's own outcome over the whole trial (with mu_B = 0); it is never more than about T / 3, and the paper",
      "finds that m changes the power far less than n and sigma_B do, so a short experimentation phase costs little.",
      sep = "\n"
    ),
    worked_example = paste(
      "Cheung & Mitsumoto (2022), section 5: muscle cramps in amyotrophic lateral sclerosis, T = 18 two-week periods,",
      "sigma_A = 4.8 and sigma = 1.6 from natural-history data, mu_B = 0, one-sided alpha 5% and power 80%. With",
      "sigma_B = 4.8 (an SD of 9.6 for the difference between the treatments) and m = 4: tau^2 = 1.6^2 / 4 = 0.64, s = sqrt(23.04 + 0.64) = 4.866, Delta = 2 x 23.04 / 4.866 x",
      "0.3989 = 3.78, and n = 34 per arm, as in the paper (its Table 1 then shows power falling from 80% to 39% as SOC",
      "becomes fully informed of a growing average effect). With sigma_B = 3.2 and m = 6, n = 60 per arm (Delta 2.5);",
      "with sigma_B = 1.6 and m = 12, n = 208 (the paper reads 210 off a grid; Delta 1.2).",
      sep = "\n"
    ),
    citation = paste(
      "Cheung K, Mitsumoto H. Evaluating personalized (N-of-1) trials in rare diseases: how much experimentation is",
      "enough? Harvard Data Science Review. 2022;(Special Issue 3). doi:10.1162/99608f92.e11adff0 (PMC10813653)."
    ),
    backend = "closed-form formulas (4.2) and (4.5)-(4.8) of Cheung & Mitsumoto (2022), written out in the app"
  )
)
