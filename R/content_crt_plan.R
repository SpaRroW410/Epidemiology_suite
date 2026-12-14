# Metadata for the Cluster Trial Plan module (FIELD-09): formula text, explanation, worked example and citation (rendered by
# mod_crt_plan.R). The calculations are calc_crt_plan() and calc_crt_plan_allocate() (R/calc_crt_plan.R).

crt_plan_content <- list(
  plan = list(
    title = "Cluster randomized trial plan: individuals, design effect, clusters per arm, randomization, recruitment",
    formula_latex = paste0(
      "$$n_{\\text{ind}}=\\frac{(z_{1-\\alpha/2}+z_{1-\\beta})^2\\,[p_1(1-p_1)+p_2(1-p_2)]}{(p_1-p_2)^2},\\qquad ",
      "\\text{DE}=1+\\big((\\text{CV}^2+1)\\,m-1\\big)\\rho$$",
      "$$c=\\Big\\lceil\\frac{n_{\\text{ind}}\\,\\text{DE}}{m}\\Big\\rceil\\ (+1\\text{ if } c<30),\\qquad ",
      "c_{\\text{randomize}}=\\Big\\lceil\\frac{c}{1-q}\\Big\\rceil,\\qquad m_{\\text{recruit}}=\\Big\\lceil\\frac{m}{1-r}\\Big\\rceil$$"
    ),
    explanation = paste(
      "A plan for a trial that randomizes whole **clusters** (villages, schools, clinics, wards) to two arms, built in the order you",
      "decide it, like the Survey Sampling Plan:",
      "",
      "1. **Sample size if individuals were randomized**: the proportions (or the difference in means and the SD) you expect in the",
      "two arms, the significance level and the power. For a continuous outcome $n_{\\text{ind}}=(z_{1-\\alpha/2}+z_{1-\\beta})^2\\,2\\sigma^2/\\Delta^2$.",
      "2. **Design effect.** People in one cluster are alike, so the trial needs more of them: with $m$ people analyzed per cluster and",
      "an intracluster correlation $\\rho$, $\\text{DE}=1+(m-1)\\rho$, or $1+((\\text{CV}^2+1)m-1)\\rho$ when the cluster sizes vary",
      "with coefficient of variation CV (Eldridge, Ashby & Kerry 2006; below CV 0.23 it makes little difference).",
      "3. **Clusters per arm**: $n_{\\text{ind}}\\,\\text{DE}/m$ rounded up, with one more per arm when there are few (fewer than 30",
      "per arm here). Then the clusters to randomize if some may drop out entirely ($q$) and the people to recruit in each cluster",
      "if some will not be analyzed ($r$). If you know how many clusters could take part, the plan says whether they are enough and,",
      "if not, the number per cluster that would be; when the ICC is large, no number per cluster is enough, because the clusters,",
      "not the people in them, limit the power.",
      "4. **Randomize the clusters** from your list: in balanced random order (within strata if you head the strata with lines such",
      "as [Urban]), or by **constrained randomization**, which keeps only the allocations best balanced on the numbers given after",
      "each cluster (its size, a baseline rate) and draws one of them (Moulton 2004). With more clusters listed than needed, the",
      "clusters to randomize can first be drawn at random. The seed makes the allocation reproducible.",
      "5. **Participants in each cluster**: how they are found and how consent is sought, the two places where a cluster trial is",
      "most easily biased (recruiters who know the allocation).",
      "",
      "The plan adds a sentence for each step to the **methods paragraph** at the bottom, with the items the CONSORT extension for",
      "cluster trials asks for.",
      sep = "\n"
    ),
    worked_example = paste(
      "A school trial: 30% of pupils in control schools and 20% in intervention schools, 80% power, two-sided 5%, 20 pupils analyzed",
      "per school, ICC 0.05. Step 1: 291 pupils per arm if pupils were randomized. Step 2: DE = 1 + 19 x 0.05 = 1.95. Step 3:",
      "291 x 1.95 / 20 = 28.4, so 29 schools per arm, and 30 with one added for few clusters. With 5% of schools dropping out and 10%",
      "of pupils not analyzed: 30 / 0.95 -> 32 schools per arm (64 in all) and 20 / 0.9 -> 23 pupils recruited per school (1,472 in",
      "all). Simulated trials with 30 schools per arm analyzed by a t-test on the school proportions had power 0.81.",
      sep = "\n"
    ),
    citation = paste(
      "Rutterford C, Copas A, Eldridge S. Methods for sample size determination in cluster randomized trials. Int J Epidemiol.",
      "2015;44(3):1051-1067. doi:10.1093/ije/dyv113 (PMC4521133); Eldridge SM, Ashby D, Kerry S. Sample size for cluster randomized",
      "trials: effect of coefficient of variation of cluster size and analysis method. Int J Epidemiol. 2006;35(5):1292-1300.",
      "doi:10.1093/ije/dyl129 (abstract read); Moulton LH. Covariate-based constrained randomization of group-randomized trials. Clin",
      "Trials. 2004;1:297-305. doi:10.1191/1740774504cn024oa; Campbell MK, Piaggio G, Elbourne DR, Altman DG; CONSORT Group. Consort",
      "2010 statement: extension to cluster randomised trials. BMJ. 2012;345:e5661. doi:10.1136/bmj.e5661."
    ),
    backend = "closed form (calc_crt_plan(), from calc_crt()); allocation by calc_randomization_clusters() or calc_randomization_constrained(); checked by simulation"
  )
)
