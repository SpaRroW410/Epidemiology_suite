# Metadata for the Survey Sample Selection and Survey Weights modules (ROADMAP Track B3, item 20): formula text,
# plain-language explanation, worked example and citation per design. Content is data, rendered generically by
# mod_survey_selection.R / mod_survey_weights.R.

.survey_citation <- paste(
  "Madow WG. On the theory of systematic sampling, II. Ann Math Stat 1949;20:333-354 (systematic selection with",
  "probability proportional to size; existence, journal, volume and pages confirmed by web search); Henderson RH, Sundaresan T.",
  "Cluster sampling to assess immunization coverage: a review of experience with a simplified sampling method. Bull World Health",
  "Organ 1982;60:253-260 (the 30 x 7 EPI design; confirmed); Bennett S, Woods T, Liyanage WM, Smith DL. A simplified general",
  "method for cluster-sample surveys of health in developing countries. World Health Stat Q 1991;44:98-106 (confirmed);",
  "Valliant R, Dever JA, Kreuter F. Practical Tools for Designing and Weighting Survey Samples. Springer; 2013 (certainty units,",
  "design and nonresponse weights; the book exists, its pages were not read here). The selection routines are checked by their",
  "defining properties and, for PPS, against sampling::UPsystematic() (Madow's method) for the same random start; none of the",
  "originals could be read."
)

survey_selection_content <- list(
  srs = list(
    title = "Simple random sample from a list of units",
    formula_latex = "$$\\pi_i=\\frac{n}{N},\\qquad w_i=\\frac{N}{n}$$",
    explanation = paste(
      "Enter the size of the list (the **sampling frame**) and the number to select, or paste the list of unit names. The app draws",
      "`n` units without replacement, so every unit has the same chance $n/N$ of being chosen, and shows each selected unit's",
      "**design weight** $N/n$ (how many frame units it stands for). The draw is reproducible from the **seed**: the same seed and",
      "inputs give the same sample, which you can keep in the study records.",
      "",
      "The frame should list every eligible unit once, and only once. Simple random sampling is the benchmark design; when units",
      "differ a lot in size, or you want the sample spread evenly over a list ordered by place or time, use the systematic or PPS design.",
      sep = "\\n"
    ),
    worked_example = "A frame of 500 households, 40 to select, seed 3: 40 distinct household numbers, each with inclusion probability 0.08 and design weight 12.5.",
    citation = .survey_citation,
    backend = "base R sample.int() with a pinned generator (Mersenne-Twister, rejection sampling); verified by property tests"
  ),
  systematic = list(
    title = "Systematic sample (every k-th unit from a random start)",
    formula_latex = "$$k=\\frac{N}{n},\\qquad r\\sim U(0,k],\\qquad \\text{select units }\\lceil r+(j-1)k\\rceil,\\ j=1,\\dots,n$$",
    explanation = paste(
      "The sampling interval is $k=N/n$ and does **not** have to be a whole number: with a random start $r$ in $(0,k]$ the",
      "units $\\lceil r+(j-1)k\\rceil$ are chosen, which always gives exactly $n$ units, each with probability $n/N$. It is quick to do in the",
      "field and spreads the sample evenly over a list that is ordered by place, date or record number.",
      "",
      "**Caution:** if the list has a repeating pattern that matches the interval (for example every 7th day), the sample can be",
      "biased; and variance estimation from a single systematic sample needs an assumption (the usual one is to treat it as",
      "simple random if the list order is unrelated to the outcome).",
      sep = "\\n"
    ),
    worked_example = "A list of 100 units, 12 to select: interval 8.33, units about 8 or 9 apart from a random start; with 100 and 10 the interval is exactly 10 and the units are exactly 10 apart.",
    citation = .survey_citation,
    backend = "closed form (random start, fractional interval); verified by property tests"
  ),
  pps = list(
    title = "Probability-proportional-to-size (PPS) systematic sample",
    formula_latex = paste0(
      "$$k=\\frac{X}{n},\\quad X=\\sum_i x_i,\\qquad r\\sim U(0,k],\\qquad \\text{unit } i \\text{ is chosen if } r+(j-1)k \\in \\Big(\\sum_{l<i}x_l,\\ \\sum_{l\\le i}x_l\\Big]$$",
      "$$\\pi_i=\\frac{n\\,x_i}{X},\\qquad w_i=\\frac1{\\pi_i},\\qquad \\sum_{i\\in s}x_iw_i=X$$"
    ),
    explanation = paste(
      "Enter the units with a **size** for each (population, households, beds, ...), one per line as `name, size`. Larger units get",
      "a proportionally larger chance: a unit of size $x_i$ is chosen with probability $\\pi_i=n x_i/X$. The method lays the units",
      "end to end on a line of length $X$ and places $n$ equally spaced points from a random start; the units hit are the sample. Use",
      "it for the first stage of a cluster survey, where each cluster should be chosen in proportion to its population.",
      "",
      "A unit at least as large as the interval $k$ would be hit more than once, so it is taken with **certainty** ($\\pi=1$) and set aside, and the",
      "interval is recomputed from the rest, repeating until no unit is that large. The order of the list matters (it acts as implicit",
      "stratification); tick *randomize order* for a random-order systematic sample instead. The table also gives each selected unit's design",
      "weight $1/\\pi_i$. A built-in check: the weighted sum of the selected sizes equals the frame total exactly.",
      sep = "\\n"
    ),
    worked_example = paste(
      "Ten villages with populations 1200, 300, 5000, 800, 950, 400, 2500, 60, 700 and 1500 (total 13,410), 4 to select, seed 1:",
      "the 5000-person village is a certainty unit; the other three are chosen from the remaining 8410 at interval 2803.3,",
      "each with inclusion probability n x / X (for the 2500 village 0.892).",
      sep = "\\n"
    ),
    citation = .survey_citation,
    backend = "closed form (Madow 1949); identical to sampling::UPsystematic() for the same random start, which it is tested against"
  ),
  epi = list(
    title = "WHO EPI cluster survey (30 x 7): choosing the clusters",
    formula_latex = "$$n_{\\text{clusters}}=30,\\quad m=7,\\quad n=30\\times 7=210,\\qquad \\pi_{\\text{cluster}}=\\frac{30\\,x_c}{X}$$",
    explanation = paste(
      "The classic cluster design of the Expanded Programme on Immunization: **30 clusters** (villages, blocks, enumeration areas) are",
      "chosen with probability proportional to size from a list with population sizes, then **7 subjects per cluster** (for example children",
      "aged 12-23 months), 210 in all. Because clusters are chosen in proportion to size and the same number is taken in each, the design",
      "is **self-weighting**. The app does the first stage with the PPS method above and shows the clusters; change the numbers for other",
      "designs (for example 40 x 10).",
      "",
      "**What this does not do:** choosing the households inside a cluster (a random walk from a random start, spinning a pen, a",
      "GPS-based draw or a household listing) is a field procedure and is not computed here. Cluster designs also lose precision",
      "to the **design effect**; plan the number of clusters and subjects with the Cluster / Design Effect calculator.",
      sep = "\\n"
    ),
    worked_example = "A list of 120 villages with populations, 30 clusters, 7 per cluster, seed 11: 30 selected villages, 210 subjects; the weighted sum of the selected populations reproduces the list total.",
    citation = .survey_citation,
    backend = "closed form (PPS systematic, Madow 1949); verified by property tests"
  ),
  two_stage = list(
    title = "Two-stage sample: clusters in proportion to size, then a random sample of listed units in each",
    formula_latex = "$$\\pi_{ij}=\\underbrace{\\frac{n\\,x_i}{X}}_{\\text{stage 1 (PPS)}}\\times\\underbrace{\\frac{m}{L_i}}_{\\text{stage 2 (SRS)}},\\qquad w_{ij}=\\frac{1}{\\pi_{ij}}=\\frac{X}{n\\,m}\\ \\text{when } L_i=x_i$$",
    explanation = paste(
      "The usual household-survey design: **first stage**, clusters (villages, enumeration areas) chosen with probability",
      "proportional to size by the PPS method above; **second stage**, in each selected cluster the households (or people) are",
      "**listed** and a simple random sample of m of the L_i listed units is drawn. The app numbers the listed units 1 to L_i and",
      "gives the unit numbers to visit in each cluster, with each unit's inclusion probability and design weight.",
      "",
      "Enter the clusters as `name, size` (the size from the frame, for example the census household count), or as",
      "`name, size, listed` when the listing found a different number of units. When the listed count equals the size, every",
      "unit has the same chance n m / X and the design is **self-weighting**; when it differs, or when a cluster is so large",
      "that it is taken with certainty (probability 1, so its units get weight L_i / m), the weights differ and the page shows",
      "by how much. Units are numbered in the order of the listing, so keep the listing sheet with the survey records.",
      "The second-stage draw uses its own stream derived from the seed, so changing m does not change the clusters.",
      sep = "\n"
    ),
    worked_example = paste(
      "Eight villages of 120, 340, 80, 560, 210, 150, 300 and 95 households (1,855 in all), 3 villages, 5 households each, seed 1:",
      "villages 2, 4 and 7 and five household numbers in each; every household's weight is 1,855 / 15 = 123.67, and the weights add",
      "up to the 1,855 households of the frame.",
      sep = "\n"
    ),
    citation = .survey_citation,
    backend = "PPS systematic (Madow 1949) then sample.int() inside each cluster, pinned generator; verified by property tests"
  )
)

survey_weights_content <- list(
  estimate = list(
    title = "A mean or proportion from survey data, with its design-based standard error",
    formula_latex = paste0(
      "$$\\bar y_w=\\frac{\\sum w_i y_i}{\\sum w_i},\\quad z_{hc}=\\sum_{i\\in hc}\\frac{w_i(y_i-\\bar y_w)}{\\sum w},\\quad ",
      "\\widehat{V}=\\sum_h (1-f_h)\\frac{n_h}{n_h-1}\\sum_c (z_{hc}-\\bar z_h)^2$$",
      "$$\\text{CI: }\\bar y_w\\pm t_{df}\\sqrt{\\widehat V}\\ \\text{(mean)};\\quad \\operatorname{expit}\\!\\left(\\operatorname{logit}\\hat p\\pm t_{df}\\frac{\\sqrt{\\widehat V}}{\\hat p(1-\\hat p)}\\right)\\ \\text{(proportion)},\\quad df=\\#\\text{clusters}-\\#\\text{strata}$$"
    ),
    explanation = paste(
      "Paste the respondents' data: a header line, then one line per respondent. The **first column** is the value (for a",
      "proportion, 1 = yes and 0 = no); optional columns named **weight**, **stratum** and **cluster** give the survey design.",
      "",
      "- The estimate is the weighted mean (or proportion).",
      "- Its variance is the **Taylor-linearization (ultimate cluster)** variance: each respondent's contribution is added up",
      "  within its cluster (the primary sampling unit), and the variance comes from how the cluster totals vary within each",
      "  stratum. Later stages of selection are covered by the first-stage clusters. Without clusters every respondent is its",
      "  own unit; without strata there is one stratum.",
      "- Give the **population number of clusters in each stratum** (fpc, for example `north = 20, south = 25`) only when a large",
      "  share of the clusters was sampled; otherwise the first stage is treated as with replacement (slightly conservative).",
      "- The interval uses t with the **design degrees of freedom** (clusters minus strata); for a proportion it is the logit",
      "  interval, which stays within 0 to 1.",
      "- The **design effect** compares the variance with that of a simple random sample of the same size; the effective",
      "  sample size is n / design effect.",
      "",
      "Each stratum needs at least two clusters. These are the defaults of the R package survey (svymean(), svyciprop()",
      "with method \"logit\"), to which the page is equal.",
      sep = "\n"
    ),
    worked_example = paste(
      "24 children in 6 villages, 3 in each of two strata (weights 120 north, 250 south): vaccinated 44.4%, standard error",
      "0.0987, 95% CI 20.8% to 70.8% (4 degrees of freedom), design effect 0.91. survey::svyciprop() gives the same.",
      sep = "\n"
    ),
    citation = paste(
      "Lumley T. Analysis of complex survey samples. J Stat Softw 2004;9(8):1-19 (doi:10.18637/jss.v009.i08), and the R package",
      "survey (svymean(), svyciprop(); used to check this calculator); Wolter KM. Introduction to Variance Estimation, 2nd ed.",
      "Springer; 2007 (Taylor-series variance; the book exists, its pages were not read here)."),
    backend = "Taylor linearization in base R; equal to survey::svymean() and svyciprop(method = \"logit\") to 1e-10"
  ),
  classes = list(
    title = "Design weights and nonresponse adjustment in weighting classes",
    formula_latex = paste0(
      "$$d_h=\\frac{N_h}{n_h},\\qquad RR_h=\\frac{r_h}{n_h},\\qquad w_h=\\frac{d_h}{RR_h}=\\frac{N_h}{r_h},\\qquad \\sum_h r_hw_h=\\sum_hN_h$$",
      "$$n_{\\text{eff}}=\\frac{\\left(\\sum w\\right)^2}{\\sum w^2},\\qquad \\text{deff}_w=\\frac{r}{n_{\\text{eff}}}=1+CV_w^2$$"
    ),
    explanation = paste(
      "Group the sample into **weighting classes** (for example age by sex, or region) and enter, for each class, the number of units in the",
      "population $N_h$, the number sampled $n_h$ and the number who responded $r_h$. A sampled unit stands for $d_h=N_h/n_h$ population units",
      "(its **design weight**); respondents also stand for the non-respondents of their class, so each respondent's **adjusted weight** is",
      "$d_h/RR_h = N_h/r_h$, and the adjusted weights add up to the population. This removes the bias from non-response only if, *within a class*,",
      "respondents resemble non-respondents -- choose classes that predict both response and the outcome.",
      "",
      "Unequal weights cost precision. **Kish's** approximation gives the design effect of the weighting, $1+CV_w^2$, and the **effective sample",
      "size** $n_{\\text{eff}}=r/\\text{deff}_w$: the number of equally weighted respondents that would give the same variance. Very large",
      "weights (small response in a large class) are a warning: merge classes or trim. A class with no respondents cannot be adjusted.",
      sep = "\\n"
    ),
    worked_example = paste(
      "Three classes with populations 500, 300, 200, samples 50, 50, 40 and respondents 40, 30, 35: design weights 10, 6, 5; response rates",
      "80%, 60%, 87.5%; adjusted weights 12.5, 10, 5.71; they add up to 1000. Weighted response rate 75.5%, Kish effective sample size 96.2 of",
      "105 respondents (design effect 1.09).",
      sep = "\\n"
    ),
    citation = paste(.survey_citation, "Kish L. Survey Sampling. New York: Wiley; 1965 (the design effect of unequal weights, 1 + CV^2; the formula was verified",
                     "numerically, the book was not read here)."),
    backend = "closed forms; identities and a Monte Carlo unbiasedness check in the unit tests"
  ),
  kish = list(
    title = "Effective sample size and design effect of a set of weights (Kish)",
    formula_latex = "$$n_{\\text{eff}}=\\frac{\\left(\\sum_i w_i\\right)^2}{\\sum_i w_i^2},\\qquad \\text{deff}_w=\\frac{n}{n_{\\text{eff}}}=1+CV_w^2$$",
    explanation = paste(
      "Paste the survey weights of your respondents (one number each, separated by spaces, commas or new lines). The app returns Kish's",
      "**effective sample size** and the **design effect due to weighting**: how much the variance of a mean grows because the weights",
      "differ. Equal weights give $n_{\\text{eff}}=n$ and a design effect of 1. This covers the effect of weighting only, not clustering or",
      "stratification; multiply by the cluster design effect separately.",
      sep = "\\n"
    ),
    worked_example = "Weights 1, 1, 2, 2: effective sample size 36/10 = 3.6 of 4, design effect 1.11.",
    citation = paste("Kish L. Survey Sampling. New York: Wiley; 1965 (formula verified numerically; the book was not read here);", .survey_citation),
    backend = "closed form; verified by identities (n sum w^2 / (sum w)^2 = 1 + CV^2)"
  ),
  aapor = list(
    title = "Response, cooperation, refusal and contact rates (AAPOR standard definitions)",
    formula_latex = paste0(
      "$$RR1=\\frac{I}{(I+P)+(R+NC+O)+(UH+UO)},\\quad RR3=\\frac{I}{(I+P)+(R+NC+O)+e\\,(UH+UO)},\\quad RR5=\\frac{I}{(I+P)+(R+NC+O)}$$",
      "$$COOP1=\\frac{I}{(I+P)+R+O},\\qquad REF1=\\frac{R}{(I+P)+(R+NC+O)+(UH+UO)},\\qquad CON1=\\frac{(I+P)+R+O}{(I+P)+(R+NC+O)+(UH+UO)}$$"
    ),
    explanation = paste(
      "Enter the **final disposition** of every case in the sample: completed (I) and partial (P) interviews, refusals and",
      "break-offs (R), non-contacts (NC), other eligible non-interviews (O), cases whose eligibility stayed unknown (UH:",
      "unknown whether a household or eligible person is there; UO: other unknown) and cases found **not eligible** (NE).",
      "",
      "- **Response rates**: RR1 counts every unknown case as eligible (the most conservative); RR3 counts a share *e* of them",
      "  (by default the eligible share among the resolved cases); RR5 counts none. RR2, RR4 and RR6 also count partials as",
      "  responses.",
      "- **Cooperation rates** use only the cases contacted; **refusal** and **contact** rates use the RR1, RR3 and RR5",
      "  denominators.",
      "",
      "Report which rate you give (for example RR3, with how *e* was estimated): the AAPOR definitions exist so that rates from",
      "different surveys can be compared.",
      sep = "\n"
    ),
    worked_example = paste(
      "I 600, P 50, R 150, NC 100, O 20, UH 60, UO 20, NE 100: e = 920 / 1,020 = 0.902; RR1 = 60.0%, RR3 = 60.5%, RR5 = 65.2%;",
      "COOP1 = 73.2%; REF1 = 15.0%; CON1 = 82.0%.",
      sep = "\n"
    ),
    citation = paste(
      "The American Association for Public Opinion Research. Standard Definitions: Final Dispositions of Case Codes and",
      "Outcome Rates for Surveys. 10th edition. AAPOR; 2023 (the rate definitions; not read here, the formulas are the widely",
      "reproduced ones and are checked by hand in the tests)."),
    backend = "closed forms (AAPOR definitions); checked by hand"
  ),
  rake = list(
    title = "Raking weights to two sets of population margins, with trimming",
    formula_latex = paste0(
      "$$w_{ij}=a_i b_j:\\quad a_i=\\frac{N_{i\\cdot}}{\\sum_j n_{ij} b_j},\\ \\ b_j=\\frac{N_{\\cdot j}}{\\sum_i n_{ij} a_i}",
      "\\ \\text{(repeated until the margins are met)}$$",
      "$$\\text{trim: } w \\leftarrow \\min(w, c\\,\\bar w),\\ \\text{the excess shared equally among the untrimmed}$$"
    ),
    explanation = paste(
      "Use this when you know the population totals of two variables (for example age group and sex, or region and sex) but not",
      "their cross-classification. Enter the **respondents** cross-classified by the two variables (one row per category of the",
      "first, numbers separated by spaces; rows on separate lines or separated by semicolons) and the **population totals** of",
      "each variable's categories.",
      "",
      "- **Raking** (iterative proportional fitting) adjusts the weights so that the weighted respondents match both sets of",
      "  totals. Respondents in the same cell share one weight.",
      "- **Trimming** (optional) caps the largest weights at a multiple of the mean weight and shares the excess equally among",
      "  the others, as survey::trimWeights() does; it lowers the design effect of the weighting but the margins are then met",
      "  only approximately (the page shows by how much).",
      "",
      "Raking corrects bias only for differences the two variables explain; the Kish design effect shows what the weights cost",
      "in precision.",
      sep = "\n"
    ),
    worked_example = paste(
      "Respondents 80 60 50 / 30 40 20 (rows: two sexes; columns: three age groups); population totals 5,000 and 5,000, and",
      "4,000, 3,500 and 2,500. Raked weights 27.70, 23.99, 26.90 / 59.48, 51.52, 57.76; Kish design effect 1.151. Trimmed at",
      "1.5 times the mean weight (53.57): 50 respondents capped, design effect 1.114, margins within 4.3%. These equal",
      "survey::rake() and survey::trimWeights(strict = TRUE).",
      sep = "\n"
    ),
    citation = paste(
      "Deming WE, Stephan FF. On a least squares adjustment of a sampled frequency table when the expected marginal totals are",
      "known. Ann Math Stat 1940;11(4):427-444 (raking; not read here); Lumley T. survey: analysis of complex survey samples, R",
      "package (rake() and trimWeights(), used only to check this calculator)."),
    backend = "iterative proportional fitting and strict trimming in base R; equal to survey::rake() and trimWeights() to 1e-8"
  )
)
