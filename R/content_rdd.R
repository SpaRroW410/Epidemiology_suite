# Metadata for the Regression Discontinuity module: formula text, plain-language explanation, worked example and citation, rendered
# generically by mod_rdd.R. Content is data, not hard-coded UI. Source and checks: see R/calc_rdd.R.

.rdd_citation <- paste(
  "Pennell ML, Hade EM, Murray DM, Rhoda DA. Cutoff designs for community-based intervention studies. Stat Med.",
  "2011;30(15):1865-1882. doi:10.1002/sim.4237 (PMC3127461)."
)

rdd_content <- list(
  individual = list(
    title = "Regression discontinuity: people assigned by a cut-off on a score",
    formula_latex = paste0(
      "$$\\lambda = |\\Delta|\\,\\sqrt{\\frac{1 - r_{xz}^2}{\\sigma^2 (1 - R^2)\\,(1/n_1 + 1/n_0)}}, \\qquad ",
      "\\text{power} = P\\left(\\left|T'_{N-3}(\\lambda)\\right| > t_{1-\\alpha/2,\\,N-3}\\right)$$",
      "$$r_{xz}^2 = \\frac{2}{\\pi}\\ \\text{(normal score, cut at the median)}, \\qquad r_{xz}^2 = \\frac{3}{4}\\ ",
      "\\text{(uniform score)}, \\qquad r_{xz}^2 = 4\\,\\phi\\!\\left(z_{(1-q)/2}\\right)^2\\ \\text{(middle } q \\text{ randomized)}$$"
    ),
    explanation = paste(
      "For a study in which **a cut-off on a score decides who receives the intervention**: a severity score, a test result, an",
      "age, an income or a date measured beforehand, everyone on one side of the cut-off treated and everyone on the other not.",
      "The effect is the jump in the outcome at the cut-off, estimated by regressing the outcome on treatment and the score.",
      "",
      "Treatment is then a function of the score, so the two are correlated and the effect is estimated less precisely than in a",
      "randomized trial: the variance is multiplied by **1 / (1 - r^2)**, r being the correlation between the score and being",
      "treated. With a normally distributed score cut at its median that is **2.75 times** the participants of a randomized trial",
      "analyzed the same way; with a uniform score, 4 times; with the cut-off away from the median, more.",
      "",
      "- **Effect** - the jump in the mean outcome at the cut-off, in the units of the outcome, and the outcome's **SD**.",
      "- **R-squared of the score with the outcome** - how much of the outcome the score predicts (as for a covariate in an",
      "  ANCOVA); 0 if unknown, which is conservative.",
      "- **Share on the treated side** and the **distribution of the score**.",
      "- **Randomization band** - optionally, those with a score in a middle band are randomized 1:1 (a cut-off based randomized",
      "  design); 50% of participants in the band already recovers much of the loss.",
      "",
      "**Assumptions.** A straight-line relation between the score and the outcome, the same slope on both sides of the cut-off,",
      "and a cut-off followed exactly (a sharp design). A curved relation or local regression near the cut-off needs more",
      "participants than this; a fuzzy design (the cut-off only changes the chance of treatment) needs many more.",
      sep = "\n"
    ),
    worked_example = paste(
      "Detect a jump of 0.3 SD at the cut-off of a normally distributed score that predicts 25% of the outcome's variance, cut",
      "at its median, two-sided alpha 5% and 80% power. A randomized trial with the same analysis needs 264 participants; the",
      "cut-off design multiplies this by pi / (pi - 2) = 2.75: **722** (361 each side). Randomizing the middle half of the",
      "scores lowers r^2 from 0.637 to 4 x phi(-0.674)^2 = 0.404, and the number needed to 441.",
      sep = "\n"
    ),
    citation = .rdd_citation,
    backend = "closed form (equation 16 of the source), noncentral t; checked by simulation of the regression in the tests"
  ),

  cluster = list(
    title = "Regression discontinuity: groups assigned by their pretest mean",
    formula_latex = paste0(
      "$$\\lambda = \\sqrt{\\frac{g\\,m\\,\\Delta^2 (1 - r_{z,pre}^2)\\,\\sigma_y^2[1+(m-1)\\rho]}",
      "{2\\left(\\sigma_y^4[1+(m-1)\\rho]^2 - B^2\\right)}}, \\qquad B = m\\,\\sigma^2_{g:c}\\ \\text{(cross-sectional)}, ",
      "\\ B = m\\,\\sigma^2_{g:c} + \\sigma^2_{m:g:c}\\ \\text{(cohort)}$$",
      "$$\\sigma^2_{g:c} = r_{yy(g)}\\,\\rho\\,\\sigma_y^2, \\quad \\sigma^2_{m:g:c} = r_{yy(m)}(1-\\rho)\\,\\sigma_y^2, \\quad ",
      "r_{z,pre}^2 = \\frac{2}{\\pi}\\ \\text{or}\\ 4\\,\\phi\\!\\left(z_{(1-q)/2}\\right)^2, \\quad ",
      "\\text{power} = P\\left(\\left|T'_{2g-3}(\\lambda)\\right| > t_{1-\\alpha/2,\\,2g-3}\\right)$$"
    ),
    explanation = paste(
      "For a **community-based** study in which groups (schools, clinics, villages) are measured before the intervention and",
      "those whose **pretest mean** is below the median receive it, so that the groups most in need are not denied it. The",
      "analysis is the two-stage ANCOVA of a group-randomized trial: the posttest group means regressed on the pretest means and",
      "the condition. The cut-off multiplies the variance by 2.75 against a group-randomized trial; randomizing a middle band of",
      "the groups (a cut-off group-randomized trial) recovers much of it.",
      "",
      "- **People per group, m** - measured at each time, and the **intraclass correlation** of the outcome.",
      "- **Group stability r_yy(g)** - the share of the between-group variance that persists from pretest to posttest (0.76 for",
      "  physical activity in schools in the source; often nearer 0.4). Higher stability means a better pretest adjustment.",
      "- **Nested cohort** - when the same people are measured twice, also the **member stability r_yy(m)** (0.26 for fruit",
      "  servings in the source); a nested cross-sectional design samples new people at follow-up.",
      "- **Randomization band** - the share of groups in the middle of the pretest distribution that are randomized 1:1.",
      "",
      "Equal numbers of groups per arm and normally distributed pretest means are assumed (reasonable when each mean is over many",
      "people), with a straight-line relation between pretest and posttest means. The result is the number of groups per arm.",
      sep = "\n"
    ),
    worked_example = paste(
      "Pennell et al. (2011), section 5, nested cross-sectional: delta 0.25 SD, 200 people per school, ICC 0.05, r_yy(g) 0.76,",
      "alpha 5%, 80% power. A group-randomized trial needs 9 schools per arm; randomizing the middle 60% of schools by pretest",
      "mean needs 12 per arm (both as in the source); a pure cut-off design needs 21. With 50 people per school the trial needs",
      "14 and an 80% randomization band 15 (source: 14 and 15).",
      sep = "\n"
    ),
    citation = .rdd_citation,
    backend = "closed form (equations 17-22 of the source), noncentral t; the tests reproduce the group counts of its section 5"
  )
)
