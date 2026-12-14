# Metadata for the Survey Sampling Plan module (owner's design, 9 Dec 2026): one plan for a two-stage cluster survey, built step by
# step. Content is data, rendered by mod_survey_plan.R; the calculation is in calc_survey_plan.R.

.survey_plan_citation <- paste(
  "Kish L. Survey Sampling. New York: Wiley; 1965 (the design effect 1 + (m - 1) rho and its form for unequal cluster sizes; the book",
  "exists, its pages were not read here); Bennett S, Woods T, Liyanage WM, Smith DL. A simplified general method for cluster-sample",
  "surveys of health in developing countries. World Health Stat Q 1991;44:98-106 (PPS selection with the same number per cluster,",
  "self-weighting; confirmed); Henderson RH, Sundaresan T. Cluster sampling to assess immunization coverage: a review of experience",
  "with a simplified sampling method. Bull World Health Organ 1982;60:253-260 (the 30 x 7 design and the random walk; confirmed);",
  "Madow WG. On the theory of systematic sampling, II. Ann Math Stat 1949;20:333-354 (systematic PPS; confirmed); Kish L. A procedure",
  "for objective respondent selection within the household. J Am Stat Assoc 1949;44:380-387, doi:10.1080/01621459.1949.10483314;",
  "Hagan DE, Collier CM. Must respondent selection procedures for telephone surveys be invasive? Public Opin Q 1983;47:547-556,",
  "doi:10.1086/268811; Salmon CT, Nichols JS. The next-birthday method of respondent selection. Public Opin Q 1983;47:270-276,",
  "doi:10.1086/268785; Gaziano C. Comparative analysis of within-household respondent selection techniques. Public Opin Q",
  "2005;69:124-157, doi:10.1093/poq/nfi006 (the four DOIs resolve to these articles)."
)

survey_plan_content <- list(
  plan = list(
    title = "Survey sampling plan: two-stage cluster survey (sample size, clusters, households, respondent)",
    formula_latex = paste0(
      "$$n_0=\\frac{z^2\\,p(1-p)}{d^2},\\qquad \\text{DEFF}=1+\\big((\\text{CV}^2+1)\\,m-1\\big)\\rho,\\qquad ",
      "n=\\frac{n_0\\,\\text{DEFF}}{1+(n_0\\,\\text{DEFF}-1)/N}$$",
      "$$k=\\Big\\lceil\\frac{n}{m}\\Big\\rceil,\\qquad m_{\\text{select}}=\\Big\\lceil\\frac{m}{1-r}\\Big\\rceil,\\qquad ",
      "\\pi_{\\text{person}}=\\frac{k\\,M_c}{M}\\cdot\\frac{m}{M_c}=\\frac{k\\,m}{M}\\ \\text{(PPS, same take)}$$"
    ),
    explanation = paste(
      "A plan for a survey that samples **clusters** (villages, wards, schools, enumeration areas) and then **people** inside them,",
      "built in the order you decide it:",
      "",
      "1. **Sample size as if by simple random sampling**, from the expected proportion (or mean) in the population you survey and the",
      "precision you want. If you survey a subpopulation (women 15-49, children 12-23 months), use the value for that subpopulation and",
      "say where it comes from.",
      "2. **Design effect.** People in one cluster are alike, so a cluster sample needs more people. The design effect depends on the",
      "intracluster correlation (ICC) and on the number of people per cluster $m$: give the ICC, or a design effect and number per",
      "cluster from an earlier survey of the same indicator (the ICC is worked out and the design effect recalculated for your $m$), or",
      "assume a design effect (2 is the classic EPI assumption).",
      "3. **Adjusted sample size and number of clusters**: the design effect, the finite population correction when the size $N$ of",
      "the (sub)population is known, then whole clusters of $m$, and the people to select in each to allow for non-response.",
      "4. **Choose the clusters** from a list with their sizes: with probability proportional to size (PPS) and the same number in each",
      "(self-weighting), with equal probability, or by hand (then the plan says this stage is not a probability sample).",
      "5. **Households and respondents**: how many households to visit in each cluster, how they are chosen, and who is interviewed in",
      "each household.",
      "",
      "Each step adds a sentence to the **sampling strategy** at the bottom, ready for the protocol.",
      sep = "\n"
    ),
    worked_example = paste(
      "WHO EPI coverage survey: expected coverage 50%, precision +/- 10 points, 95% confidence, design effect 2 (assumed), 7 children per",
      "cluster. Step 1: 1.96^2 x 0.25 / 0.1^2 = 96.04, so 97 by simple random sampling. Steps 2-3: 96.04 x 2 = 192.08, so 193 children",
      "and 193 / 7 = 27.6, so 28 clusters of 7 (196 children); the EPI rounds this up to 30 x 7 = 210 by convention. With 10%",
      "non-response, 8 children are selected per cluster.",
      sep = "\n"
    ),
    citation = .survey_plan_citation,
    backend = "closed form (calc_survey_plan_size(), calc_survey_plan_clusters()); checked against epiR::epi.ssclus2estb() and the PPS selection of calc_survey_select_pps()"
  ),
  steps = list(
    list(title = "Step 1: sample size as if by simple random sampling",
         formula_latex = "$$n_0=\\frac{z_{1-\\alpha/2}^2\\,p(1-p)}{d^2}\\quad\\text{(a proportion)},\\qquad n_0=\\frac{z_{1-\\alpha/2}^2\\,\\sigma^2}{d^2}\\quad\\text{(a mean)}$$",
         explanation = paste(
           "$p$ is the expected proportion in the population surveyed (from an earlier survey, a pilot or the literature; 50% when",
           "nothing is known, which gives the largest sample), $d$ the precision (half-width of the confidence interval). A relative",
           "precision is a share of $p$: 20% of 30% is +/- 6 points. These are the formulas of the Proportions and Means calculators,",
           "with the same checks on the precision.", sep = "\n")),
    list(title = "Step 2: the design effect",
         formula_latex = "$$\\text{DEFF}=1+(m-1)\\rho,\\qquad \\text{DEFF}=1+\\big((\\text{CV}^2+1)m-1\\big)\\rho,\\qquad \\rho=\\frac{\\text{DEFF}_{\\text{ref}}-1}{m_{\\text{ref}}-1}$$",
         explanation = paste(
           "$m$ is the number of people **analyzed** per cluster and $\\rho$ the intracluster correlation of the indicator. When the",
           "number per cluster varies, CV is its coefficient of variation (SD / mean); with a fixed take, as in a PPS design, CV = 0.",
           "A design effect reported by an earlier survey belongs to that survey's number per cluster: with that number, the ICC is",
           "worked back and the design effect recalculated for your $m$. Taking fewer people in more clusters lowers the design effect.",
           sep = "\n")),
    list(title = "Step 3: adjusted sample size and number of clusters",
         formula_latex = "$$n'=n_0\\,\\text{DEFF},\\quad n=\\Big\\lceil\\frac{n'}{1+(n'-1)/N}\\Big\\rceil,\\quad k=\\Big\\lceil\\frac{n}{m}\\Big\\rceil,\\quad m_{\\text{select}}=\\Big\\lceil\\frac{m}{1-r}\\Big\\rceil,\\quad d_{\\text{achieved}}=z\\sqrt{\\frac{p(1-p)\\,\\text{DEFF}}{n_{\\text{eq}}}}$$",
         explanation = paste(
           "The finite population correction is used only when the size $N$ of the population (or subpopulation) surveyed is known and",
           "the sample is a noticeable share of it. The clusters are rounded up, so the plan reaches at least the precision asked for;",
           "$d_{achieved}$ is the precision of $k m$ people ($n_{eq}$ undoes the finite population correction). Non-response $r$ is",
           "allowed for by selecting more people per cluster. Fewer than about 20-30 clusters give unstable confidence intervals.",
           sep = "\n")),
    list(title = "Step 3b (optional): strata",
         formula_latex = "$$n_h \\text{ from steps 1-3 with } p_h \\ (\\text{and } N_h),\\qquad W_h=\\frac{N_h}{\\sum_h N_h},\\qquad d_{\\text{all}}=\\sqrt{\\sum_h W_h^2\\, d_{h,\\text{achieved}}^2}$$",
         explanation = paste(
           "When an estimate is wanted for **each stratum** (urban and rural, every district) with the precision of step 1, each",
           "stratum gets its own plan: steps 1-3 with that stratum's expected value $p_h$ (and its size $N_h$ for the finite population",
           "correction), the same number per cluster and design effect. The clusters of each stratum are then chosen from that",
           "stratum's own list (step 4, one stratum at a time). The samples add up, and the estimate for the whole population,",
           "$\\sum_h W_h \\hat p_h$ with the strata weighted by their population shares, has the half-width $d_{all}$ (independent",
           "samples in the strata; Cochran 1977, chapter 5), better than each stratum's. If only the population estimate is needed,",
           "one plan without strata needs fewer people.", sep = "\n")),
    list(title = "Step 4: choosing the clusters",
         formula_latex = "$$\\text{PPS: }\\pi_c=\\frac{k\\,M_c}{M},\\ \\pi_{i|c}=\\frac{m}{M_c}\\Rightarrow \\pi_i=\\frac{k\\,m}{M};\\qquad \\text{equal probability: }\\pi_c=\\frac{k}{K},\\ \\pi_{i|c}=\\frac{m_c}{M_c}$$",
         explanation = paste(
           "**PPS** (probability proportional to size, systematic): larger clusters are more likely to be chosen and the same number is",
           "taken in each, so every person has the same chance of selection (**self-weighting**). A cluster larger than the sampling",
           "interval is taken with certainty and its people have a different chance; use the design weights. **Equal probability**",
           "(simple random or systematic) suits clusters of similar size (classes, schools of one type); take the same number in each",
           "(weights then differ by cluster size) or a number proportional to size (self-weighting). **Chosen by hand**: possible for",
           "practical reasons, but the selection probabilities are unknown, so the plan records a non-probability stage.",
           "The selection is reproducible from the seed.", sep = "\n")),
    list(title = "Step 5: households and the person interviewed",
         formula_latex = "$$h=\\Big\\lceil\\frac{m_{\\text{select}}}{e\\,(1-r_h)}\\Big\\rceil$$",
         explanation = paste(
           "$e$ is the average number of eligible people per household when all of them are interviewed, or the share of households",
           "with at least one eligible person when one person per household is interviewed; $r_h$ the share of households not reached",
           "or refusing. Households: a systematic sample from a list of the cluster's households (a probability method; give the number",
           "of households in the cluster as a third item, `name, size, households`, for the household numbers), compact segments, or",
           "the EPI random walk (quick, not a probability method). Respondent: everyone eligible, or one person by the Kish grid or",
           "one at random (probability methods), the youngest man / oldest woman rule (YMOF), or the last or next birthday.",
           "Interviewing one person per household gives people in large households a smaller chance; weight by the number of",
           "eligible people in the household in the analysis.", sep = "\n"))
  )
)
