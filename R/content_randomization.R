# Metadata for the Randomization List module (ROADMAP Track B2, item 14): formula text,
# plain-language explanation, worked example and citation per design. Content is data,
# rendered generically by mod_randomization.R.

.rand_citation <- paste(
  "Altman DG, Bland JM. How to randomise. BMJ 1999;319:703-704; Schulz KF, Grimes DA. Generation of allocation sequences in",
  "randomised trials: chance, not choice. Lancet 2002;359:515-519; Schulz KF, Grimes DA. Allocation concealment in randomised",
  "trials: defending against deciphering. Lancet 2002;359:614-618; Matts JP, Lachin JM. Properties of permuted-block",
  "randomization in clinical trials. Control Clin Trials 1988;9:327-344. Existence, journal, volume and pages of all four were",
  "confirmed by web search; the papers themselves could not be read here. The generator is checked by its defining properties",
  "(exact balance in complete blocks, equally likely permutations, reproducibility from the seed), not against a package."
)

.rand_concealment <- paste(
  "**Allocation concealment** is separate from sequence generation. A good sequence is useless if recruiters can see or guess",
  "the next assignment. Keep the list with a person or system independent of recruitment, release one assignment at a time",
  "only after the participant is enrolled, and do not disclose block sizes in the protocol that recruiters read. With a",
  "fixed small block size in an unmasked trial the last assignments of each block can be guessed (Matts & Lachin 1988),",
  "which is why several block sizes chosen at random are usually preferred. The seed reproduces the entire list, so treat it",
  "as confidential too. Reporting guidelines ask you to state how the sequence was generated, what restriction (blocks,",
  "strata) was used and how it was concealed.",
  sep = "\n"
)

randomization_content <- list(
  block = list(
    title = "Permuted-block randomization (reproducible list)",
    formula_latex = paste0(
      "$$\\text{block size } b = c\\cdot\\sum_j r_j,\\qquad \\text{each arm } j \\text{ appears } c\\,r_j \\text{ times per block},\\qquad ",
      "P(\\text{any ordering of a block})=\\frac{\\prod_j (c\\,r_j)!}{b!}$$"
    ),
    explanation = paste(
      "Enter the number of participants, the arm labels, the allocation ratio (for example 2:1) and one or more **block sizes**",
      "(each a multiple of the sum of the ratio, e.g. 4 and 6 for 1:1). The list is built from consecutive blocks; each block is a",
      "random ordering of the arm labels in the allocation ratio, so the arms are balanced after every complete block. When",
      "several block sizes are given, one is chosen at random for each block. The **last block is cut** at the number of",
      "participants, so the final counts can differ from the ratio by less than one block.",
      "",
      "The list is a function of the **seed**: the same seed, method and block sizes give exactly the same list (on R 3.6 or later),",
      "and your own random-number stream is not disturbed. Download the list as CSV and keep the seed in the study records.",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = paste(
      "23 participants, arms A and B (1:1), block sizes 4 and 6, seed 1: the list is built from blocks such as BBAA | ... and the",
      "final counts are 12 and 11 (the last block is incomplete). Re-entering the same inputs reproduces the same list.",
      sep = "\n"
    ),
    citation = .rand_citation,
    backend = "base R sample() with a pinned generator (Mersenne-Twister, rejection sampling); verified by property tests"
  ),
  simple = list(
    title = "Simple (unrestricted) randomization",
    formula_latex = "$$P(\\text{arm } j)=\\frac{r_j}{\\sum_k r_k},\\ \\text{independently for each participant}$$",
    explanation = paste(
      "Each participant is assigned independently, with probabilities proportional to the allocation ratio -- the computer",
      "equivalent of a coin toss or die roll. It is completely unpredictable and unbiased, but **arm sizes can differ by chance**,",
      "noticeably in small trials (for 20 participants and two arms the arms are unequal more often than not). Blocks or",
      "strata are usually added for that reason; simple randomization is mostly used for large trials.",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = "20 participants, arms A and B (1:1), seed 1: the two arms are unequal in size in most seeds; the app shows the counts it got.",
    citation = .rand_citation,
    backend = "base R sample.int() with a pinned generator (Mersenne-Twister, rejection sampling)"
  ),
  stratified = list(
    title = "Stratified permuted-block randomization",
    formula_latex = "$$\\text{an independent permuted-block list for each stratum } s=1,\\dots,S$$",
    explanation = paste(
      "Enter stratum labels (for example sites, or sex-by-age groups) and the number of participants **per stratum**. Each stratum gets",
      "its own independent permuted-block list, so the arms are balanced within every stratum, not just overall. Stratify only on a",
      "few strong prognostic factors: with many strata and few participants in each, the incomplete last block of every stratum",
      "leaves the trial unbalanced. Each participant gets an ID that includes the stratum, and the recruiter picks the next unused",
      "ID in the participant's stratum.",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = "3 sites, 20 participants per site, arms A and B (1:1), block size 4, seed 8: every site has exactly 10 and 10 (20 is five complete blocks).",
    citation = .rand_citation,
    backend = "base R sample() per stratum with a pinned generator (Mersenne-Twister, rejection sampling); verified by property tests"
  ),
  minimization = list(
    title = "Minimization (Pocock-Simon covariate-adaptive allocation)",
    formula_latex = paste0(
      "$$G_k=\\sum_{f} w_f\\,\\operatorname{spread}_{a}\\!\\left(\\frac{n_{f,a}+[a=k]}{r_a}\\right),\\qquad ",
      "P(\\text{arm } k)=\\begin{cases}p/|B| & k\\in B=\\arg\\min_k G_k\\\\ (1-p)/(K-|B|) & \\text{otherwise}\\end{cases}$$"
    ),
    explanation = paste(
      "Paste the participants' **factor levels in enrolment order**: a header line with the factor names, then one line per",
      "participant (for example `F, <50, Site A`). Each participant is allocated in turn. For every arm k the app asks: if this",
      "participant went to arm k, how unequal would the arms be among the earlier participants who share this participant's",
      "level of each factor? The spread is the **range** (largest minus smallest arm count, after dividing by the allocation",
      "ratio) or the **variance**, summed over the factors with their weights (G_k). The arm(s) with the smallest G get",
      "probability **p** (shared), the others 1 - p; when every arm ties the choice is equally likely; the first participant is",
      "allocated at random. p = 1 is deterministic minimization (Taves 1974); p between 0.7 and 0.9 keeps the next assignment",
      "less predictable while still balancing well.",
      "",
      "Minimization balances **many factors at once, including small trials**, where stratified blocks would leave most strata",
      "with incomplete blocks. In practice it runs **live**: the next participant's levels are entered when they enrol, so the",
      "list here is how the rule works out for the participants you paste (and is reproducible from the seed). The table shows,",
      "for every participant, each arm's imbalance score, and the balance of every factor level at the end.",
      "Regulators and CONSORT accept minimization; adjust the analysis for the minimization factors.",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = paste(
      "60 participants with sex (2 levels), age group (3) and site (4), two arms 1:1, range, p = 1, seed 3: 30 and 30, and no",
      "level of any factor differs by more than 2 between the arms. Every allocation that had a single best arm is the one the",
      "R package Minirand chooses with the same history (46 of 46; 57 of 57 for three arms 2:1:1 with the variance).",
      sep = "\n"
    ),
    citation = paste(
      "Pocock SJ, Simon R. Sequential treatment assignment with balancing for prognostic factors in the controlled clinical",
      "trial. Biometrics 1975;31:103-115 (doi:10.2307/2529712); Taves DR. Minimization: a new method of assigning patients to",
      "treatment and control groups. Clin Pharmacol Ther 1974;15:443-453 (doi:10.1002/cpt1974155443). Existence, journal, volume",
      "and pages confirmed in PubMed (PMID 1100130, 4597226); the papers themselves were not read here. The rule is that of the R",
      "package Minirand (Jin, Polis & Hartzel), against which the imbalance scores and every deterministic choice are checked."
    ),
    backend = "base R with a pinned generator (Mersenne-Twister, rejection sampling); checked against Minirand::Minirand()"
  ),
  cluster = list(
    title = "Cluster randomization (clusters to arms, optionally within strata)",
    formula_latex = "$$\\text{within each stratum: a random ordering of the clusters, matched to repeated random permutations of } (a_1^{r_1},\\dots,a_K^{r_K})$$",
    explanation = paste(
      "List the **clusters** (clinics, villages, schools), one per line; add `, stratum` after a name to allocate within strata",
      "(for example region or size: `Clinic 4, urban`). Within each stratum the clusters are put in random order and given the arms",
      "of successive random permutations of the arm labels in the allocation ratio; the places left over in the strata (for example",
      "the odd cluster of each stratum of 5) are filled from one shared random permutation stream, so the arms are as equal as",
      "possible in every stratum and overall (each to less than one permutation). With few clusters, chance imbalance on cluster characteristics is",
      "likely; stratify (or match) on the one or two that predict the outcome most. The allocation is reproducible from the seed.",
      "",
      "Plan the number of clusters first (Plan: Sample Size, cluster-randomized designs).",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = "11 clinics, 6 urban and 5 rural, two arms 1:1, seed 2: 3 and 3 urban clinics and 3 and 2 rural ones in the two arms; with 10 clinics, 5 urban and 5 rural, the arms always get 5 and 5.",
    citation = paste(
      "Ivers NM, Halperin IJ, Barnsley J, et al. Allocation techniques for balance at baseline in cluster randomized trials: a",
      "methodological review. Trials 2012;13:120 (doi:10.1186/1745-6215-13-120); Campbell MK, Piaggio G, Elbourne DR, Altman DG.",
      "Consort 2010 statement: extension to cluster randomised trials. BMJ 2012;345:e5661 (doi:10.1136/bmj.e5661).",
      "Existence, journal, volume and pages confirmed in PubMed (PMID 22853820, 22951546). The allocation is checked by its defining",
      "properties (balance within strata, every allocation equally likely, reproducibility)."
    ),
    backend = "base R sample() per stratum with a pinned generator (Mersenne-Twister, rejection sampling); verified by property tests"
  ),
  constrained = list(
    title = "Constrained randomization (clusters balanced on their covariates)",
    formula_latex = paste0(
      "$$z_{ik}=w_k\\,\\frac{x_{ik}-\\bar x_k}{s_k},\\qquad B_{\\ell_2}=\\sum_k\\Big(\\sum_{i\\in T} z_{ik}\\Big)^2,\\quad ",
      "B_{\\ell_1}=\\sum_k\\Big|\\sum_{i\\in T} z_{ik}\\Big|$$",
      "$$\\text{keep the allocations with the lowest } B \\text{ (the best share, e.g. 10\\%), then choose one at random}$$"
    ),
    explanation = paste(
      "With few clusters, simple or stratified randomization often leaves the arms unequal on things that matter (size, baseline",
      "rate, urban or rural), and stratification runs out of room after one or two factors. **Constrained randomization**",
      "(also called covariate-constrained or restricted randomization) balances several cluster characteristics at once:",
      "",
      "1. list every possible way of choosing which clusters get the first arm (or, when there are more than 50,000, the distinct",
      "   ones among 50,000 random draws);",
      "2. give each a **balance score** B: every covariate is standardized over the clusters (a categorical one becomes 0/1",
      "   indicators of every level but the first), and B adds up the squared (l2) or absolute (l1) sums of the standardized values",
      "   in the first arm -- 0 is perfect balance; optional weights make some covariates count more;",
      "3. keep the best-balanced share (the **constrained space**, often 10%; or a fixed number) and choose **one of them at",
      "   random**.",
      "",
      "Paste one line per cluster: a header line with `cluster` and the covariate names, then the name and its values (numbers,",
      "or words for categories). The result shows the means in each arm and the standardized differences.",
      "",
      "**Validity.** The allocation is still random, but only within the constrained space. If it is too small, some pairs of",
      "clusters are always together or always apart, the design is close to deterministic and a permutation test loses its",
      "meaning; the page lists the pairs together in more than 75% or fewer than 25% of the kept allocations, and flags any",
      "always together or always apart. Keep a larger share if it does. Analyse with an adjustment for the balancing covariates,",
      "or with a permutation test over the same constrained space (Li et al. 2016).",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = paste(
      "The page's 12 clinics (patients, share uninsured, urban or rural), 6 to each arm, l2 score, best 10%, seed 2026: 924",
      "possible allocations, 92 kept (scores up to 0.40, against a median of 5.44 over all of them); the chosen one has a score",
      "of 0.14, 3 urban clinics in each arm and standardized differences of -0.07 (patients) and 0.10 (uninsured). Simple cluster",
      "randomization with the same seed gave differences of 0.37 and -0.52. No pair of clinics is always together or apart; 4",
      "pairs are together in fewer than 25% of the kept allocations. Checked against cvcrand::cvrall() on the 16 Colorado counties of",
      "Dickinson et al. (2015): the same chosen allocation, scores, cutoff, number kept and validity counts, for l1 and l2,",
      "weights, categorical covariates, a fixed number kept, and drawn (not enumerated) allocations.",
      sep = "\n"
    ),
    citation = paste(
      "Moulton LH. Covariate-based constrained randomization of group-randomized trials. Clin Trials 2004;1:297-305",
      "(doi:10.1191/1740774504cn024oa; PMID 16279255); Raab GM, Butcher I. Balance in cluster randomized trials. Stat Med",
      "2001;20:351-365 (PMID 11180306); Li F, Lokhnygina Y, Murray DM, Heagerty PJ, DeLong ER. An evaluation of constrained",
      "randomization for the design and analysis of group-randomized trials. Stat Med 2016;35:1565-1579 (doi:10.1002/sim.6813;",
      "PMID 26598212); Dickinson LM, Beaty B, Fox C, et al. Pragmatic cluster randomized trials using covariate constrained",
      "randomization: a method for practice-based research networks (PBRNs). J Am Board Fam Med 2015;28:663-672",
      "(doi:10.3122/jabfm.2015.05.150001; PMID 26355139). The steps follow the R package cvcrand (Yu, Li, Gallis & Turner),",
      "its source read for this implementation and its results reproduced."
    ),
    backend = "base R (combn(), a balance score from standardized covariates, sample()) with a pinned generator; equal to cvcrand::cvrall() 0.1.1"
  ),
  stepped_wedge = list(
    title = "Stepped-wedge randomization (clusters to sequences)",
    formula_latex = "$$X_{st}=\\begin{cases}0 & t\\le s\\\\ 1 & t>s\\end{cases},\\qquad s=1,\\dots,S,\\ t=1,\\dots,S+1$$",
    explanation = paste(
      "List the clusters, one per line, and the number of **sequences** (steps) S. In a stepped-wedge trial every cluster starts",
      "in the control condition and switches to the intervention at a time that is randomized: the clusters are put in random",
      "order and cut into S sequences of (nearly) equal size (which sequences get an extra cluster is also random). Sequence s",
      "switches at the start of period s + 1, so there are S + 1 periods and the first period is all control (the standard",
      "complete design of Hussey & Hughes 2007). The schedule shows which periods each sequence spends under the intervention.",
      "",
      "Plan the number of clusters, periods and people per cluster-period first (Plan: Sample Size, stepped-wedge design).",
      "",
      .rand_concealment,
      sep = "\n"
    ),
    worked_example = "10 wards, 4 sequences, seed 2: sequences of 3, 2, 3 and 2 wards switching at periods 2, 3, 4 and 5 of 5.",
    citation = paste(
      "Hussey MA, Hughes JP. Design and analysis of stepped wedge cluster randomized trials. Contemp Clin Trials 2007;28:182-191",
      "(doi:10.1016/j.cct.2006.05.007); Hemming K, Taljaard M, McKenzie JE, et al. Reporting of stepped wedge cluster randomised",
      "trials: extension of the CONSORT 2010 statement with explanation and elaboration. BMJ 2018;363:k1614 (doi:10.1136/bmj.k1614).",
      "Existence, journal, volume and pages confirmed in PubMed (PMID 16829207, 30413417). Checked by property tests."
    ),
    backend = "base R sample.int() with a pinned generator (Mersenne-Twister, rejection sampling); verified by property tests"
  )
)
