# Metadata for the LQAS module: formula text, plain-language explanation,
# worked example, and citation. Content is data, rendered generically by
# mod_lqas.R (SDD 4.2: "content is data, not hardcoded UI").

lqas_content <- list(
  standard = list(
    title = "Lot Quality Assurance Sampling (LQAS)",
    formula_latex = paste0(
      "$$\\text{find smallest } n, d \\text{ s.t. } ",
      "P(X<d \\mid p=p_u) \\le \\alpha \\text{ and } ",
      "P(X\\ge d \\mid p=p_l) \\le \\beta, \\quad X\\sim\\text{Binomial}(n,p)$$"
    ),
    explanation = paste(
      "Use this for a rapid classification survey of a small area, health",
      "facility catchment, or program \"lot\" -- rather than estimating a",
      "proportion precisely (see the standard Proportion module), LQAS",
      "instead classifies the area as *high-performing* or",
      "*low-performing* against two pre-specified thresholds, using the",
      "smallest sample that controls both kinds of misclassification",
      "risk. This is the standard tool for rapid program monitoring",
      "(vaccination coverage, treatment access, water/sanitation access)",
      "in public health and humanitarian settings.",
      "",
      "- **p_upper** - the indicator proportion that defines an",
      "  *acceptable/high-performing* area (e.g. 80% vaccination coverage).",
      "- **p_lower** - the indicator proportion that defines an",
      "  *unacceptable/low-performing* area (e.g. 50% coverage). Must be",
      "  below p_upper -- the gap between the two drives the required n:",
      "  a narrow gap needs a much larger sample.",
      "- **alpha (producer's risk)** - the maximum acceptable probability",
      "  of wrongly classifying a truly high-performing area (at p_upper)",
      "  as low-performing.",
      "- **beta (consumer's risk)** - the maximum acceptable probability",
      "  of wrongly classifying a truly low-performing area (at p_lower)",
      "  as high-performing.",
      "",
      "The decision rule: sample n individuals; if X (the number showing",
      "the favorable outcome) is >= the returned decision value d, classify",
      "the area as high-performing; otherwise, low-performing. Both n and",
      "d are chosen together -- the smallest n for which some d satisfies",
      "both risk constraints simultaneously.",
      sep = "\n"
    ),
    worked_example = paste(
      "The widely-used LQAS \"n=19\" rule, as commonly applied to",
      "vaccination/treatment coverage surveys with a 30-percentage-point",
      "gap between thresholds: p_upper=0.80 (acceptable coverage),",
      "p_lower=0.50 (unacceptable coverage), targeting alpha=beta=0.10.",
      "This calculator returns n=19, d=13 -- classify the area as",
      "high-performing if 13 or more of the 19 sampled individuals show",
      "the favorable outcome. The achieved risks (alpha=6.8%, beta=8.4%,",
      "total ~15%) match the figures reported for this exact rule in the",
      "LQAS field literature (\"total error below 20%\"), including an",
      "independent mirror-image check of the same n=19/d rule reported",
      "for a malaria-treatment-access survey framed the opposite direction",
      "(counting *untreated* cases, d=6, giving the identical alpha=6.8%,",
      "beta=8.4% by binomial symmetry).",
      sep = "\n"
    ),
    citation = paste(
      "Robertson SE, Valadez JJ. Global review of health care surveys",
      "using lot quality assurance sampling (LQAS), 1984-2004.",
      "Soc Sci Med. 2006;63(6):1648-1660.",
      "Valadez JJ. Assessing Child Survival Programs in Developing",
      "Countries: Testing Lot Quality Assurance Sampling. Harvard",
      "University Press, 1991."
    ),
    backend = "Direct binomial operating-characteristic search (base R pbinom()) -- no package needed"
  ),

  cluster = list(
    title = "Cluster LQAS (C-LQAS): people per cluster and decision rule",
    formula_latex = paste0(
      "$$X=\\sum_{j=1}^{m} X_j,\\quad X_j \\sim \\text{Beta-binomial}\\Big(k,\\ a=\\tfrac{p(1-\\rho)}{\\rho},",
      "\\ b=\\tfrac{(1-p)(1-\\rho)}{\\rho}\\Big)$$",
      "$$\\text{smallest } k \\text{ with some } d:\\ P(X<d \\mid p_u)\\le\\alpha,\\ ",
      "P(X\\ge d \\mid p_l)\\le\\beta$$"
    ),
    explanation = paste(
      "Use this when the LQAS sample is not a simple random sample of",
      "people but **m clusters** (villages, health workers' catchment",
      "areas, schools) with **k people in each**. People in one cluster",
      "tend to be alike, so the count of favourable outcomes varies more",
      "than the binomial count the classic LQAS rule assumes, and a rule",
      "built for simple random sampling misclassifies more often than its",
      "stated risks.",
      "",
      "Following Hedt-Gauthier et al. (2013), each cluster's count is",
      "beta-binomial: the cluster's own proportion varies around p with",
      "intraclass correlation **rho (ICC)**. The total over the m clusters",
      "is their sum. For the number of clusters you can visit, the",
      "calculator finds the smallest number per cluster k, and the",
      "decision value d, so that both risks stay within their limits; when",
      "several values of d qualify it takes the one with the smallest total",
      "error.",
      "",
      "- **Clusters (m)** - fixed by you, usually by cost or travel. Fewer",
      "  clusters need more people in all, and below some number no k is",
      "  enough: the calculator then says to sample more clusters.",
      "- **ICC (rho)** - how alike people in one cluster are. Use an",
      "  estimate from an earlier survey of the same indicator; if the ICC",
      "  is underestimated the real risks are higher than planned, so lean",
      "  towards a larger value. With rho = 0 this is the simple random",
      "  sampling rule rounded up to a multiple of m.",
      "",
      "The decision rule is as in standard LQAS: if d or more of the m x k",
      "people show the favourable outcome, classify the area as",
      "high-performing. The model assumes clusters of equal size drawn at",
      "random from many clusters; with only a few clusters in the area the",
      "real risks are a little smaller than shown.",
      sep = "\n"
    ),
    worked_example = paste(
      "Hedt-Gauthier et al. (2013) checked community health workers'",
      "registers in Rwanda: a cell with 25% or more registers in error is",
      "poor, one with 5% or fewer is good, both risks 0.10, ICC 0.1. Counted",
      "as correct registers, the thresholds are p_upper = 0.95 and",
      "p_lower = 0.75. With m = 4 health workers this calculator returns",
      "k = 9 households each (n = 36) and d = 32: classify the cell as good",
      "if 32 or more of the 36 registers are correct, that is 4 or fewer",
      "errors (the paper's rule: poor if 5 or more errors). The achieved",
      "risks are 0.082 and 0.090, the paper's 0.090 and 0.082 with the",
      "roles of the two thresholds swapped. Simple random sampling would",
      "need only 20 households; 9 health workers with 3 households each",
      "(n = 27, d = 24) is cheaper in households but costs more visits.",
      "The calculator reproduces the paper's whole Table 1 (m = 2 to 20,",
      "ICC 0.01 to 0.2).",
      sep = "\n"
    ),
    citation = paste(
      "Hedt-Gauthier BL, Mitsunaga T, Hund L, Olives C, Pagano M. The effect",
      "of clustering on lot quality assurance sampling: a probabilistic",
      "model to calculate sample sizes for quality assessments. Emerg Themes",
      "Epidemiol. 2013;10(1):11. doi:10.1186/1742-7622-10-11"
    ),
    backend = "calc_lqas_cluster(): exact beta-binomial sums by convolution (base R) -- no package needed"
  )
)
