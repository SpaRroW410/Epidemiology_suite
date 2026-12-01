# Metadata for the Cluster Randomised Trial module: formula text, explanation, worked example and citation (rendered by mod_crt.R).

crt_content <- list(
  crt = list(
    title = "Cluster Randomised Trial (Two Arms, Parallel)",
    formula_latex = paste0(
      "$$DE = 1 + \\left((CV^2 + 1)\\,n - 1\\right)\\rho, \\qquad c = \\frac{m_{\\text{individual}} \\times DE}{n}$$",
      "$$\\text{binary: } m_{\\text{individual}} = \\frac{(z_{1-\\alpha/2} + z_{1-\\beta})^2\\,[P_1(1-P_1) + P_2(1-P_2)]}{(P_1 - P_2)^2}, \\quad ",
      "\\text{continuous: } \\frac{(z_{1-\\alpha/2} + z_{1-\\beta})^2\\, 2\\sigma^2}{\\Delta^2}$$",
      "$$\\text{rate, coefficient of variation } k: \\ c = 1 + \\frac{(z_{1-\\alpha/2} + z_{1-\\beta})^2 \\left[\\frac{r_1 + r_2}{y} + k^2 (r_1^2 + r_2^2)\\right]}{(r_1 - r_2)^2}$$"
    ),
    explanation = paste(
      "Use this when **whole groups are randomised** -- villages, schools, clinics, wards -- and everyone in a group gets the same arm.",
      "People in the same cluster resemble each other, so each person adds less information than in an individually randomised trial.",
      "",
      "- **ICC route** (continuous or binary): the sample size of an individually randomised trial is multiplied by the **design",
      "  effect** 1 + ((CV^2 + 1) n - 1) ICC, where n is the mean cluster size and CV the coefficient of variation of the cluster sizes",
      "  (0 if all clusters are the same size). The clusters per arm are that number of people divided by n.",
      "- **k route** (Hayes and Bennett): clustering given as the coefficient of variation k of the true cluster means, proportions or",
      "  rates within an arm -- useful when an ICC is not natural, and the only route here for a **rate** outcome (events per",
      "  person-time), with y the person-time per cluster. These formulas already add one cluster per arm.",
      "- **Few clusters**: the normal approximation underestimates when there are few clusters; one extra cluster per arm is added",
      "  (Snedecor and Cochran, as the review describes). Here it is added when the ICC route gives fewer than 30 clusters per arm",
      "  (that threshold is this app's choice); untick the box to leave it out.",
      "- A trial with very few clusters per arm (under about 4) is unreliable whatever the calculation says.",
      "",
      "Other cluster designs in the app: **Stepped-Wedge CRT**, **Monte Carlo Mixed Models** (simulates the mixed-model analysis),",
      "**Multilevel** (three levels, repeated measures) and **Cluster / Design Effect** (the design effect alone, or from the variance",
      "between clusters).",
      sep = "\n"
    ),
    worked_example = paste(
      "Binary outcome, 30% in the control arm and 20% with the intervention, 20 people per cluster, ICC 0.05, alpha 0.05, power 0.80:",
      "an individually randomised trial needs 291 per arm; the design effect is 1.95, so 28.3 -> 29 clusters per arm, plus one for few",
      "clusters = **30 clusters per arm** (600 people per arm). Rate outcome, 10 vs 5 per 1,000 person-years, 1,000 person-years per",
      "cluster, k = 0.25 -> **9 clusters per arm**. Simulations of a t-test on the cluster summaries at these sizes gave power 0.81 (ICC,",
      "binary), 0.80 (ICC, continuous) and 0.86 (k, rate: the Hayes formulas are slightly conservative).",
      sep = "\n"
    ),
    citation = paste(
      "Rutterford C, Copas A, Eldridge S. Methods for sample size determination in cluster randomized trials. Int J Epidemiol.",
      "2015;44(3):1051-1067. doi:10.1093/ije/dyv113 (PMC4521133; read in full: equations 3, 5, 7, 8, 14 and 17, and the advice on few",
      "clusters).",
      "",
      "Original sources, as cited there (not read here): Donner A, Klar N. Design and Analysis of Cluster Randomization Trials in Health",
      "Research. Arnold, 2000; Hayes RJ, Bennett S. Simple sample size calculation for cluster-randomized trials. Int J Epidemiol.",
      "1999;28:319-326; Eldridge SM, Ashby D, Kerry S. Int J Epidemiol. 2006;35:1292-1300 (unequal cluster sizes)."
    ),
    backend = "closed form (Rutterford, Copas & Eldridge 2015, equations 3, 5, 7, 8, 14, 17); checked by simulation"
  )
)
