# Checklist

Every item of the project, done or open, in one list. **This is the only place where status is kept.**

- **Done:** tick the item (`- [x]`) and add a line to `NEWS.md` under the current date.
- **New:** add it to its section with the next free number of that section's ID; an ID is never reused or renumbered.
  A new design or decision also goes into `docs/SDD.md`.
- **Then** run `Rscript tools/docs/build_pending.R`: it rewrites `docs/PENDING.md` (the open items only, by the same sections).
  `tests/testthat/test-docs_pending.R` fails when PENDING is out of date, so the two cannot drift apart.

Key: `- [x]` done, `- [ ]` open. **[owner]** only the repository owner can do it; **[blocked]** waits on something outside the code
(a paper, a package, an account), with what would unblock it; **[paused]** stopped by an owner decision; **[optional]** nothing promised; **[next]** the work the owner chose to do next,
in the order listed (PENDING shows these first).
Calculator lines give the design as the app's catalog names it, the source of its formula and, where the help page names one, the package
function it is computed with or tested against; the help page in the app has the full reference and the worked example. History: `NEWS.md`
and `docs/archive/` (the old roadmap, plan, to-do list and checklists, frozen on 6 November 2026).

## 1. Owner steps (OWN)

Steps only the owner can take that belong to no section below; the section items marked **[owner]** are listed with their sections.

- [x] **OWN-01** Licence GPL-3, name `epidemiologysuite`, scope and distribution decisions D1-D5 (28 Sep 2026; `SDD.md`, section 17).
- [x] **OWN-02** Repository renamed `Epidemiology_suite`, version 1.0.0, Zenodo DOI, ORCID (30 Oct - 3 Nov 2026).
- [x] **OWN-03** Automatic deletion of merged branches (owner setting, November 2026).
- [ ] **OWN-04** **[owner]** Decision D6: when to reopen the paused items (PRED, section 2).

## 2. Calculators (Plan: Sample Size and Analyze)

All 269 designs of the app's catalog are built (1 Jan 2027); the open items are designs not built yet, or the open half of a built one.
The guide's end points for designs not built yet are tested to be listed here (`tests/testthat/test-design_tree.R`).

### Plan, Effect Sizes: Effect Sizes (ES)

- [x] **ES-01** Effect size: Cohen's d and Hedges' g from two means (SDs or variances) -- Cohen 1988
- [x] **ES-02** Effect size: Cohen's d from a t statistic -- Cohen 1988; `stats::t.test`
- [x] **ES-03** Effect size: d for paired measurements (from the SDs and their correlation) -- Cohen 1988
- [x] **ES-04** Effect size: Cohen's f for several means (from means and SD, eta-squared or F) -- Cohen 1988
- [x] **ES-05** Effect size: odds ratio, risk ratio, risk difference and Cohen's h from two proportions (also case-control) -- Cohen 1988;
  `pwr::ES.h`
- [x] **ES-06** Effect size: Cohen's w and Cramer's V for a chi-square test -- Cohen 1988; `pwr::ES.w1`
- [x] **ES-07** Effect size: hazard ratio from median survival or survival probabilities
- [x] **ES-08** Effect size: convert between d, r, odds ratio, R-squared and f-squared -- Chinn 2000
- [x] **ES-09** Effect size: mean and SD from a median and interquartile range -- Wan et al. 2014
- [x] **ES-10** Effect size: phi from a table of matched case-control pairs -- Dupont 1988

### Plan, Estimate: Surveys and Descriptive Studies: Descriptive & Estimation (DESC)

- [x] **DESC-01** Single proportion -- precision-based (no reference value) -- Cochran 1977; `epiR::epi.sssimpleestb`
- [x] **DESC-02** Single proportion vs. known/reference value -- Cohen 1988; `pwr::pwr.p.test`, `pwr::ES.h`
- [x] **DESC-03** Two independent proportions -- Cohen 1988; `pwr::pwr.2p.test`, `pwr::ES.h`
- [x] **DESC-04** Post-hoc pairwise comparison of proportions (Bonferroni-adjusted) -- Chow et al. 2003;
  `TrialSize::OneWayANOVA.PairwiseComparison`
- [x] **DESC-05** Single mean -- precision-based (no reference value) -- Levy & Lemeshow 1999; `epiR::epi.sssimpleestc`
- [x] **DESC-06** Single mean vs. known value -- Cohen 1988; `pwr::pwr.t.test`
- [x] **DESC-07** Two independent means -- Cohen 1988; `pwr::pwr.t.test`
- [x] **DESC-08** Two independent means, unequal group sizes -- Cohen 1988; `pwr::pwr.t2n.test`
- [x] **DESC-09** Two independent means, unequal variances (Welch's t-test) -- Julious 2004
- [x] **DESC-10** Two paired means (e.g. pre-post) -- Cohen 1988; `pwr::pwr.t.test`
- [x] **DESC-11** Three or more group means -- Cohen 1988; `pwr::pwr.anova.test`
- [x] **DESC-12** Planned linear contrast among k group means -- Chow et al. 2003; `TrialSize::Dose.Response.Linear`
- [x] **DESC-13** Post-hoc pairwise comparison of means (Bonferroni-adjusted) -- Chow et al. 2003; `TrialSize::OneWayANOVA.pairwise`
- [x] **DESC-14** Incidence rate, precision-based -- Barker 2002; `presize::prec_rate`
- [x] **DESC-15** Comparison of two incidence rates -- Demidenko 2007; `WebPower::wp.poisson`
- [x] **DESC-16** Poisson regression, continuous predictor -- Signorini 1991; `powerMediation::sizePoisson`
- [x] **DESC-17** Comparison of two negative binomial rates -- Zhu & Lakkis 2014; `MKpower::power.nb.test`
- [x] **DESC-18** Risk ratio -- precision-based -- Koopman 1984; `presize::prec_riskratio`
- [x] **DESC-19** Odds ratio -- precision-based -- Gart & Zweifel 1967; `presize::prec_or`
- [x] **DESC-20** Rate ratio -- precision-based -- Rothman & Greenland 2018; `presize::prec_rateratio`

### Plan, Estimate: Surveys and Descriptive Studies: Survey & Cross-Sectional (SVY)

- [x] **SVY-01** Two-sample mark-recapture (Chapman-Petersen), precision-based -- Chapman 1951
- [x] **SVY-02** Cluster / multistage sampling -- design effect (DEFF) -- Kish 1965
- [x] **SVY-03** Cluster designs -- calculate the design effect from the variance between clusters -- Kish 1965
- [x] **SVY-04** Cluster / multistage sampling -- design effect, variable cluster size -- Donner & Klar 2000
- [x] **SVY-05** Cluster survey precision (WHO EPI-style, proportion) -- Levy & Lemeshow 1999; `epiR::epi.ssclus2estb`
- [x] **SVY-06** Two-stage PPS sampling -- optimal cluster allocation (take b) -- Hansen et al. 1953
- [x] **SVY-07** Stratified sampling -- total size and per-stratum allocation -- Cochran 1977
- [x] **SVY-08** Lot Quality Assurance Sampling (LQAS) -- Robertson & Valadez 1984

- [x] **SVY-09** Cluster LQAS (C-LQAS). Built 10 Dec 2026 from Hedt-Gauthier, Mitsunaga, Hund, Olives & Pagano (2013, Emerg
  Themes Epidemiol 10:11, doi:10.1186/1742-7622-10-11, PMC3819670, read in full through the PubMed connector):
  `calc_lqas_cluster()`, beta-binomial counts per cluster summed over m clusters; for a given m, the smallest k per cluster and
  the rule d that keep both risks within their limits. A design on the LQAS page. The tests reproduce its Table 1 (m = 2 to 20,
  ICC 0.01 and 0.1 in full, 0.2 in part, and the cells with too few clusters) and check the risks by simulation. Olives et al.
  (2009, J R Stat Soc A 172:495, PMC2784900) is simulation only (67 x 3, 33 x 6 and sequential designs) and is not built; the
  comparison of C-LQAS parameterizations by Hund, Bedrick & Pagano (2015, PLoS One, doi:10.1371/journal.pone.0129564) is open.
### Plan, Estimate: Surveys and Descriptive Studies: Surveillance (SURVL)

- [x] **SURVL-01** Upper bound on an unseen event rate (rule of three) -- Hanley & Lippman-Hand 1983
- [x] **SURVL-02** Sample size to detect at least one event -- Hanley & Lippman-Hand 1983
- [x] **SURVL-03** Detect at least one case, imperfect test (finite population) -- Cannon 2001

### Plan, Estimate: Surveys and Descriptive Studies: Survey & Field Tools (FIELD)

- [x] **FIELD-01** Survey sample selection: simple random sample from a list (reproducible) -- Madow 1949
- [x] **FIELD-02** Survey sample selection: systematic sample, every k-th unit from a random start -- Madow 1949
- [x] **FIELD-03** Survey sample selection: PPS systematic (probability proportional to size), e.g. choosing clusters -- Madow 1949;
  `sampling::UPsystematic`
- [x] **FIELD-04** WHO EPI cluster survey (30 x 7): choose the clusters from a village list -- Madow 1949
- [x] **FIELD-05** Survey design weights and nonresponse adjustment by weighting class -- Madow 1949
- [x] **FIELD-06** Effective sample size and design effect of a set of survey weights (Kish) -- Kish 1965
- [x] **FIELD-07** Survey sampling plan: a multistage cluster survey step by step (sample size, design effect, clusters, PPS or random
  or chosen clusters, households, respondent), with a methods paragraph -- Kish 1965; Bennett et al. 1991; `epiR::epi.ssclus2estb`
  (owner's design, 9 Dec 2026)
- [x] **FIELD-08** Survey sampling plan, later steps: strata (a plan per stratum, then combined); save and reopen a plan; the same
  step-by-step plan for a cluster-randomized trial; "use this n" links from Attrition, Subgroup and the cluster base n. Strata built
  11 Dec 2026: `calc_survey_plan_strata()` and an optional step 3b on the page -- a plan per stratum with the precision of step 1,
  the totals, and the precision of the population estimate (strata weighted by their shares; checked by simulation); step 4
  selects the clusters of one stratum at a time, and the methods paragraph describes the stratified design. The other parts are
  now FIELD-09.
- [x] **FIELD-09** Survey sampling plan, open part of FIELD-08: the same step-by-step plan for a cluster-randomized trial; "use
  this n" links from Attrition, Subgroup and the cluster base n. Built on 11 Dec 2026: the Cluster Trial Plan page (`calc_crt_plan()`,
  `calc_crt_plan_allocate()`, R/mod_crt_plan.R: individual n, design effect, clusters per arm from `calc_crt()`, losses of people and of
  whole clusters, the clusters available and the cluster size that would do, the randomization of the list -- balanced within strata or
  constrained -- after drawing the clusters needed, recruitment and consent, and a methods paragraph; simulated power 0.81 in the worked
  example; `test-calc_crt_plan.R`), the "use this n" links (R/mod_shared_n_link.R:
  "Use a sample size worked out here" under the base n of Attrition, Subgroup and the three Cluster designs lists the sample sizes
  of the recent calculations and the studies, newest first, the asking calculator's own left out; `test-n_links.R`, and a browser
  chain Proportions 384 -> Cluster 557 -> Attrition); the per-stratum cluster lists in one step
  (`calc_survey_plan_clusters_strata()`; a line such as [Urban] in the step 4 list heads each stratum's clusters, and "every
  stratum at once" in step 3b selects them all, stratum h with the seed + h - 1; `test-calc_survey_plan_strata.R`), and save and
  reopen a plan ("Save this plan" writes the page's settings to a small CSV file, "Open a saved plan" restores them, the same
  results and methods text in a browser check; `test-survey_plan_save.R`).

### Plan, Trials and Experiments: Clinical Trials (TRIAL)

- [x] **TRIAL-01** Stepped-wedge cluster-randomized trial (continuous outcome) -- Hooper et al. 2016
- [x] **TRIAL-02** Subgroup / interaction testing sample-size inflation (4x rule) -- Brookes et al. 2004
- [x] **TRIAL-03** Cluster-randomized trial, continuous outcome (Monte Carlo LMM) -- Bolker et al. 2009; `lme4::lmer`
- [x] **TRIAL-04** Cluster-randomized trial, binary outcome (Monte Carlo GLMM) -- Bolker et al. 2009; `lme4::glmer`
- [x] **TRIAL-05** Growth curve model, group difference in slope (Monte Carlo LMM) -- Green & MacLeod 2016; `lme4::lmer`, `simr::doTest`
- [x] **TRIAL-06** 2x2 crossover trial (continuous outcome) -- test for a difference -- Chow et al. 2003;
  `TrialSize::TwoSampleCrossOver.Equality`
- [x] **TRIAL-07** Pilot / feasibility study -- Julious 2005
- [x] **TRIAL-08** Simon two-stage Phase II design -- Simon 1989; `clinfun::ph2simon`
- [x] **TRIAL-09** Equivalence of two means (TOST) -- Phillips 1990; `PowerTOST::sampleN.TOST`
- [x] **TRIAL-10** Equivalence of two proportions (TOST) -- Bennett et al. 1979; `epiR::epi.ssequb`
- [x] **TRIAL-11** Pharmacokinetic bioequivalence crossover (TOST) -- Phillips 1990; `PowerTOST::sampleN.TOST`
- [x] **TRIAL-12** Bioequivalence crossover, expected power (assurance) -- Julious & Owen 2006; `PowerTOST::expsampleN.TOST`
- [x] **TRIAL-13** Non-inferiority trial, two means -- Chow et al. 2008; `epiR::epi.ssninfc`
- [x] **TRIAL-14** Non-inferiority trial, two proportions -- Chow et al. 2008; `epiR::epi.ssninfb`
- [x] **TRIAL-15** Non-inferiority trial, odds ratio -- Chow et al. 2003; `TrialSize::RelativeRisk.NIS`
- [x] **TRIAL-16** Non-inferiority trial, hazard ratio (Cox PH) -- Chow et al. 2003; `TrialSize::Cox.NIS`
- [x] **TRIAL-17** Group sequential design, continuous outcome -- Wang & Tsiatis 1987; `clinfun::gsdesign.normal`
- [x] **TRIAL-18** Group sequential design, binary outcome -- Casagrande et al. 1978; `clinfun::gsdesign.binomial`
- [x] **TRIAL-19** Group sequential design, time-to-event outcome -- Schoenfeld 1983; `clinfun::gsdesign.survival`
- [x] **TRIAL-20** Lan-DeMets alpha-spending design, continuous outcome (2 looks) -- Lan & DeMets 1983
- [x] **TRIAL-21** Trial sequential analysis, risk ratio
- [x] **TRIAL-22** Trial sequential analysis, odds ratio
- [x] **TRIAL-23** Trial sequential analysis, risk difference
- [x] **TRIAL-24** Trial sequential analysis, mean difference

- [x] **TRIAL-25** Dose-finding / phase I (3+3, CRM): the output is operating characteristics at a fixed n. Built 1 Jan 2027, page
  *Phase I Dose-Finding*: `calc_dose_finding_n()` (patients for a CRM trial, Cheung 2013, PMC3843987; equal to `dfcrm::getn()` in
  1,008 cases), `calc_dose_finding_crm()` (simulation; the dose chosen equals `dfcrm::crm()`'s in 1,500 random data sets, Table 6 of
  the paper within simulation error) and `calc_dose_finding_3plus3()` (exact probabilities, checked by a separate simulation). Not
  covered: a stopping rule for a too toxic lowest dose, the time-to-event CRM, two-parameter models.
- [ ] **TRIAL-26** **[blocked]** Platform / basket / umbrella trials. *Unblock:* a simulator for trials with several
  treatments or diseases and a package or paper to verify it, or a multi-arm
  group-sequential design verified against `rpact`.
- [x] **TRIAL-27** N-of-1 trials: `nof1` / `Nof1` not reachable, no single accepted formula. Built 9 Dec 2026 from Cheung &
  Mitsumoto (2022, Harv Data Sci Rev Special Issue 3, doi:10.1162/99608f92.e11adff0, PMC10813653, read in full through the PubMed
  connector): `calc_nof1_program()`, the number of patients for a randomized evaluation of N-of-1 trials against standard of care
  (equations 4.5-4.8) and the experimentation length best for the patient (equation 4.2, the period-count formula). The tests
  reproduce its section 5.2 designs (34 and 60 per arm; 208 where the paper reads 210 off a figure; 78% power for 210 with m = 6)
  and every row of Table 1. Senn (2019, Stat Methods Med Res 28:372, doi:10.1177/0962280217726801), on the precision of a series of
  N-of-1 trials, has no free full text and is not built. The Crossover page is now "Crossover and N-of-1 Trials".
- [x] **TRIAL-28** Stepped-wedge, binary outcome (logit scale, cross-sectional, constant cluster effect). Built 19 Nov 2026 from Xia et al.
  2021 (Trials 22:598, PMC8419932); the paper's equations were not readable, so the power is matched to the authors' function
  `swCRTdesign::swGlmPwr()` (10 digits over random settings, test skips without the package). Open: a conversion from ICC to tau,
  time-varying cluster effects, closed cohort.
- [x] **TRIAL-29** Group sequential / Lan-DeMets, open half: blinded sample-size re-estimation (`spass`-style). Built 28 Nov 2026: the
  spending-function design with any number of looks, for a continuous, binary or time-to-event outcome (`calc_lan_demets_k()`):
  boundaries and inflation factors equal gsDesign to 6-7 digits (2 to 5 looks, OF- and Pocock-type), events equal gsDesign's
  for n.fix = nEvents(); the binary design was simulated (20,000 trials: power 0.793, one-sided error 0.026). Efficacy boundaries
  only (no futility). Blinded re-estimation built 10 Dec 2026:
  `calc_blinded_ssr()` (Kieser & Friede 2003, the one-sample variance of the internal pilot): exact distribution of the final
  sample size (noncentral chi-square), simulated power and type I error rate; equal to blindrecalc 1.1.1 within simulation error in
  five scenarios (unequal allocation, a cap), and to a raw-data simulation with t.test(). Completed 10 Dec 2026: non-binding
  futility boundaries from beta spending (`calc_lan_demets_k(futility =)`), equal to gsDesign test.type = 4 to 6 digits (bounds,
  inflation, expected sample sizes) and simulated (20,000 trials); a non-inferiority margin (`calc_blinded_ssr(margin =)`, Friede &
  Kieser 2003), equal to blindrecalc's setupStudent(delta_NI) within simulation error in three scenarios; and a binary outcome
  (`calc_blinded_ssr_binary()`, Friede & Kieser 2004), exact by enumeration, equal to blindrecalc's setupChiSquare() to eight
  digits in four scenarios (allocation 1:1 to 3:1, with and without a cap).
- [x] **TRIAL-30** Trial sequential analysis, open half: the heterogeneity-adjusted (random-effects / diversity-adjusted) information size.
  Built 16 Nov 2026: an anticipated heterogeneity (diversity D-squared, or I-squared) multiplies the fixed-effect size by
  1 / (1 - D-squared); Wetterslev, Thorlund, Brok & Gluud 2009 (BMC Med Res Methodol 9:86, read in full), whose Table 2 (seven
  meta-analyses, both adjustments) the tests reproduce to within the rounding of its printed percentages.
- [x] **TRIAL-31** Non-inferiority, open half: a true relative-risk-scale margin (`TrialSize::RelativeRisk.NIS()` is
  odds-ratio based, so it ships as the OR design). Done 9 Dec 2026: `calc_noninferiority_rr()`, the Farrington & Manning (1990,
  doi:10.1002/sim.4780091208; abstract read on PubMed) test with restricted maximum-likelihood estimates under the null, for a
  favourable (margin < 1) or unfavourable (margin > 1) outcome; equal to `gsDesign::nBinomial(scale = "RR")` in five settings
  (equal and unequal allocation).
- [x] **TRIAL-32** Bioequivalence, reference-scaled designs for highly variable drugs: EMA widened limits (ABEL) and FDA RSABE, for the
  replicate designs 2x2x4, 2x3x3 and 2x2x3. Built 30 Nov 2026 as a simulation transcribed from the source of PowerTOST 1.5.7 (read in
  full), which is used only to check: with the same seed the power is identical, and 60 of 60 sample sizes (both methods, three designs,
  five CVs, two ratios) equal `sampleN.scABEL()` / `sampleN.RSABE()`. Open: other regulators (Health Canada, GCC), the narrow-therapeutic-
  index limits, the guidance texts themselves (not read; constants as coded in PowerTOST).
- [x] **TRIAL-33** Two-arm parallel cluster randomised trial: clusters per arm, with the clustering as an ICC (continuous or binary;
  unequal cluster sizes through the coefficient of variation of cluster size) or as the between-cluster coefficient of variation k
  (continuous, binary or rate, Hayes & Bennett). Built 1 Dec 2026 from Rutterford, Copas & Eldridge 2015 (Int J Epidemiol 44:1051,
  PMC4521133, read in full: equations 3, 5, 7, 8, 14, 17 and the one-extra-cluster advice); simulations of the cluster-level analysis
  reach the target power (0.81, 0.80; 0.86 for the slightly conservative rate formula). Open: matched / stratified designs, a rate
  outcome with an ICC, cluster-level dropout.
### Plan, Trials and Experiments: Several Measurements per Patient (UNIT)

- [x] **UNIT-01** Several units per patient (eyes, lesions, patches), same treatment in all of a patient's units -- two means -- Donner &
  Klar 2000; `clusterPower::cpa.normal`
- [x] **UNIT-02** Several units per patient (eyes, lesions, patches), same treatment in all of a patient's units -- two proportions --
  Donner & Klar 2000; `clusterPower::cpa.binary`
- [x] **UNIT-03** Both treatments in every patient (split-face, split-body, one eye per arm) -- two means -- Cohen 1988

- [ ] **UNIT-04** **[blocked]** Eyes / lesions per patient, open half: binary outcome with both treatments in each patient (clustered
  McNemar), a patient-by-treatment variance part for the split designs, unequal allocation, different numbers of units in the two arms,
  and the analysis side. 24 Nov 2026: searched PubMed. Found the analysis tests only, as abstracts with no formula and no free full text:
  Obuchowski, Stat Med 1998 (PMID 9695194); Yang, Sun & Hardin, Biom J 2010 (PMID 20976694); Rosner & Milton, Biometrics 1988 (PMID
  3390508). None gives a sample-size formula. *Unblock:* a readable paper with a sample-size formula for clustered paired binary data
  (e.g. Eliasziw & Donner 1991, not found in PubMed Central). 9 Dec 2026: found Gonen 2004 (Stat Med 23:2283,
  doi:10.1002/sim.1768) on sample size for paired binary data in clustered designs, abstract only, no free full text.
### Plan, Trials and Experiments: Preclinical / Animal Studies (PRE)

- [x] **PRE-01** Resource equation method (animal studies) -- Mead 1988

### Plan, Trials and Experiments: Study Planning Tools, randomization (PLAN)

- [x] **PLAN-04** Randomization list: permuted blocks (reproducible from a seed) -- Altman & Bland 1999
- [x] **PLAN-05** Randomization list: permuted blocks within strata (sites, prognostic groups) -- Altman & Bland 1999
- [x] **PLAN-06** Randomization list: simple (unrestricted) randomization -- Altman & Bland 1999

### Plan, Observational Studies and Natural Experiments: Observational Studies (OBS)

- [x] **OBS-01** Unmatched case-control study -- two proportions (Fleiss; Kelsey), equal to `Hmisc::bsamsize`
- [x] **OBS-02** Matched case-control study (1:1 or 1:m) -- Dupont 1988; `epiR::epi.sscc`
- [x] **OBS-03** Matched case-control study, measured exposure (1:1 or 1:m) -- Lachin 2008; `powerSurvEpi::powerConLogistic.bin`,
  `survival::clogit`
- [x] **OBS-04** Case-crossover study -- Dupont 1988; `epiR::epi.sscc`
- [x] **OBS-05** Nested case-control study -- Lachin 2008; `powerSurvEpi::powerConLogistic.bin`, `survival::clogit`
- [x] **OBS-06** Case-cohort study -- Cai & Zeng 2004
- [x] **OBS-07** Cohort study (relative risk) -- Kelsey et al. 1986; `epiR::epi.sscohortc`
- [x] **OBS-08** Self-controlled case series (SCCS) -- Musonda et al. 2006
- [x] **OBS-09** Ecological study guidance (group-level design, no formula) -- Morgenstern 1995

- [ ] **OBS-10** **[blocked]** Propensity-score-matched designs (matching efficiency): `MatchIt` / `Matching` are analysis-only and the
  efficiency depends on each data set's overlap. *Unblock:* a published planning heuristic with a worked example.
- [x] **OBS-11** Time-varying exposure (OPTITXS; Basagana & Spiegelman 2010, 2011). Built 9 Dec 2026 from Basagana, Liao &
  Spiegelman (2011, Stat Methods Med Res 20:471, doi:10.1177/0962280210371563, PMC3777279, read in full through the PubMed
  connector): `calc_time_varying_exposure()`, a constant mean difference with compound-symmetric outcome and constant exposure
  prevalence, marginal (equation 3.4) or within-person (3.6) model, on the Longitudinal / MMRM page. The tests reproduce the CS
  column of its Table 1 (49.7, 24.0, 13.2, 6.7 for the printed 6.76) and check 3.4 and 3.6 against the general GLS variances
  (3.1, 3.2) computed from the matrices. Rates of change built 10 Dec 2026 from Basagana & Spiegelman (2010, Stat Med 29:181,
  doi:10.1002/sim.3772, PMC3772653, read in full through the PubMed connector): `calc_time_varying_slope()`, models 3 to 6
  (cumulative or acute exposure, fitted to the levels or to the changes), as the generalized least-squares variance of its
  equation (1) averaged over the exposure process, with compound symmetry or a damped-exponential outcome correlation and any
  spacing of visits. The tests reproduce its Table I closed forms for all four models (model 3 as printed counts cumulative
  exposure in periods, so it is checked at unit spacing). Open: a prevalence that changes over time, a random-slope outcome
  covariance, and the models with time (2.6, 2.7) of the 2011 paper.
- [x] **OBS-12** Interrupted time series (segmented regression), reached by FIND-16: sample size or power. Built 14 Nov 2026
  (`R/calc_its.R`, the Interrupted Time Series calculator): time points needed, or power, for a change in level or in slope, with
  AR(1) errors, a baseline trend and both changes in the model by default. A calculation (generalised least squares variance,
  noncentral t), not a simulation. Checked against Beard, Brown & Shahab 2026 (Addiction 121:695-712, read in full): within 0.06 of
  its simulated Table 1 (level) from 100 time points; a simulation of fitted `arima()` models here reproduces its Table 3 (slope,
  0.54 against 0.55) and shows why the calculation is lower (0.45): the fitted test rejects 6-12% of the time when nothing changed.
  The help text says so and warns under 50 time points. Zhang, Wagner & Ross-Degnan 2011 has no free full text; not read, not cited.
  Not covered: seasonality, a control series, count models, several interruptions.
- [x] **OBS-13** Controlled before-after / difference-in-differences, reached by FIND-16: sample size. Built 17 Nov 2026
  (`R/calc_did.R`, the Difference-in-Differences calculator): units needed or power for a continuous outcome measured b times before
  and k times after on every unit, compound-symmetry correlation; Hu & Hoover 2018 (J Biom Biostat 9:415, PMC6663085, read in full),
  equation 6. **The source's equation 7 and worked example are a factor 2 too small** (they omit the 2 of 1/n0 + 1/n1 = 2/n): a
  simulation of 20 000 studies per setting agrees with equation 6 and the calculator (its 19 per group give 49% power, not 80%; 39
  are needed), and the calculator equals `power.t.test()` on the units' changes. The help text states the correction. Not covered:
  clusters sampled afresh each time, covariates, binary outcomes.
- [x] **OBS-14** Regression discontinuity, reached by FIND-16: sample size. Built 10 Dec 2026 (`R/calc_rdd.R`, the Regression
  Discontinuity calculator) from Pennell, Hade, Murray & Rhoda (2011, Stat Med 30:1865, doi:10.1002/sim.4237, PMC3127461, read in
  full through the PubMed connector): `calc_rdd()`, people assigned by a cut-off on a score (equation 16: the ANCOVA variance over
  1 - r^2, r^2 = 2/pi for a normal score at the median, 3/4 for a uniform one, any cut-off position, or a randomized middle band),
  and `calc_rdd_cluster()`, groups assigned by their pretest mean, nested cross-sectional or cohort (equations 17-22), each for the
  number needed or the power. The tests reproduce the group counts of its section 5 (14 and 15, 9 and 12, 23 and 20; its 14 for
  the cohort GRT gives 79.8%, so 15 here), and a simulation of the regression checks the individual design (power 0.578 simulated,
  0.577 by formula). The guide asks whether people or groups are assigned. Open: local-linear (bandwidth-based) analysis
  (Cattaneo, Titiunik & Vazquez-Bare 2019, not read) and fuzzy designs.
- [x] **OBS-15** Mendelian randomisation, reached by FIND-16: power. Built 14 Nov 2026 (`R/calc_mendelian.R`, the Mendelian
  Randomisation calculator): sample size or power with a single genetic instrument, for a continuous and for a binary outcome, from
  Burgess 2014 (Int J Epidemiol 43:922-929; read in full, equations 4-6 and 9-12 from the article's equation images). Reproduces
  all 54 formula values of the paper's validation table; the continuous formula was also checked by a two-stage least squares
  simulation here (80.0% by formula, 79.6% simulated without confounding). The guide asks the outcome type and opens the matching
  design. Brion, Shakhbazov & Visscher 2013 could not be read in full (no full text through PubMed Central) and is not cited.

### Plan, Survival: Survival Analysis (SURV)

- [x] **SURV-01** Log-rank test (comparing two survival curves) -- Freedman 1982; `powerSurvEpi::ssizeCT.default`
- [x] **SURV-02** Cox proportional-hazards regression -- binary covariate -- Latouche et al. 2004; `powerSurvEpi::ssizeEpi.default`
- [x] **SURV-03** Cox proportional-hazards regression -- continuous covariate -- Hsieh & Lavori 2000; `powerSurvEpi::ssizeEpiCont.default`
- [x] **SURV-04** Stratified log-rank test, exponential survival -- Palta & Amini 1985; `powerSurvEpi::ssize.stratify`
- [x] **SURV-05** Log-rank test with accrual, follow-up & noncompliance -- Peterson & George 1993; `Hmisc::cpower`
- [x] **SURV-06** Weighted log-rank test under non-proportional hazards (Monte Carlo) -- Harrington & Fleming 1982; `survival::survdiff`
- [x] **SURV-07** Joint cause-specific/any-cause hazard test (competing risks) -- Yang & Fung 2017; `powerCompRisk::powerCompRisk`,
  `mvtnorm::pmvnorm`
- [x] **SURV-08** Restricted mean survival time (RMST) comparison -- Uno et al. 2014; `SSRMST::ssrmst`, `survRM2::rmst2`

- [x] **SURV-09** One-sample survival vs. a historical control (Finkelstein et al. 2003; Schmidt et al. 2015). Built 9 Dec 2026 from
  Wu (2017, Stat Biopharm Res 9:25-34, doi:10.1080/19466315.2016.1174147, PMC5619878, read in full through the PubMed connector):
  `calc_survival_one_sample()`, the modified one-sample log-rank test under proportional hazards with a Weibull reference curve,
  uniform accrual and administrative censoring. The tests reproduce 20 entries of its Tables 2-4 (n to the paper's nearest-integer
  rounding, events exactly) and the section 6 example to within the fit of its Weibull; a 20,000-trial simulation gives power 0.81
  at the Table 3 n of 108.
### Plan, Tests, Relationships and Models: General Statistical Tests (GEN)

- [x] **GEN-01** Two paired/dependent proportions (e.g. before-after, matched pairs) -- Chow et al. 2003; `TrialSize::McNemar.Test`
- [x] **GEN-02** Three or more group proportions -- Cohen 1988; `pwr::ES.w2`, `pwr::pwr.chisq.test`
- [x] **GEN-03** Pearson correlation
- [x] **GEN-04** Compare two independent correlations -- Cohen 1988
- [x] **GEN-05** Compare two dependent (overlapping) correlations -- Steiger 1980
- [x] **GEN-06** Point-biserial correlation -- Cohen 1988; `pwr::pwr.t.test`
- [x] **GEN-07** Simple linear regression slope -- Kutner et al. 2005; `pwr::pwr.r.test`
- [x] **GEN-08** Partial correlation (controlling for k covariates) -- Cohen 1988; `pwr::pwr.r.test`
- [x] **GEN-09** Spearman rank correlation (ARE-inflated) -- Hotelling & Pabst 1936; `pwr::pwr.r.test`
- [x] **GEN-10** Chi-square goodness of fit -- Cohen 1988; `pwr::ES.w1`, `pwr::pwr.chisq.test`
- [x] **GEN-11** Chi-square test of independence / association (R x C table) -- Cohen 1988; `pwr::ES.w2`, `pwr::pwr.chisq.test`
- [x] **GEN-12** McNemar's test (paired proportions) -- Chow et al. 2003; `TrialSize::McNemar.Test`
- [x] **GEN-13** Mantel-Haenszel test (stratified proportions) -- Chow et al. 2003; `TrialSize::Propensity.Score.strata`,
  `TrialSize::Propensity.Score.nostrata`
- [x] **GEN-14** Cochran-Armitage trend test (dose-response) -- Chow et al. 2003; `TrialSize::Cochran.Armitage.Trend`
- [x] **GEN-15** Cochran's Q test (k >= 3 paired/repeated binary measurements) -- Cochran 1950; `rstatix::cochran_qtest`
- [x] **GEN-16** Longitudinal group-slope-difference test (GEE/GLS, Liu & Liang) -- Liu & Liang 1997; `longpower::liu.liang.linear.power`
- [x] **GEN-17** Longitudinal group-slope difference (Diggle et al.) -- Diggle et al. 2002; `longpower::diggle.linear.power`
- [x] **GEN-18** Longitudinal group-slope difference (Ard & Edland) -- Ard & Edland 2011; `longpower::edland.linear.power`
- [x] **GEN-19** Longitudinal group-slope difference with dropout (Hu, Mackey & Thomas) -- Mackey & Thomas 2021;
  `longpower::hu.mackey.thomas.linear.power`
- [x] **GEN-20** Multilevel model, two-level (subjects, repeated measures)
- [x] **GEN-21** Multilevel model, three-level (subjects nested in clusters)
- [x] **GEN-22** Required number of studies (k) for a planned meta-analysis -- Hedges & Pigott 2004
- [x] **GEN-23** MMRM with dropout, AR(1) correlation (Lu, Luo & Chen) -- Luo & Chen 2008; `longpower::power.mmrm.ar1`
- [x] **GEN-24** Factorial ANOVA / ANCOVA (general F-test) -- Cohen 1988; `pwr::pwr.f2.test`
- [x] **GEN-25** Logistic regression -- binary predictor -- Hsieh et al. 1998; `powerMediation::SSizeLogisticBin`
- [x] **GEN-26** Logistic regression -- continuous predictor -- Hsieh et al. 1998; `powerMediation::SSizeLogisticCon`
- [x] **GEN-27** Ordinal (proportional odds) regression, two groups -- Whitehead 1993; `Hmisc::posamsize`
- [x] **GEN-28** Multiple logistic regression, covariate-adjusted -- binary predictor -- Hsieh et al. 1998;
  `powerMediation::SSizeLogisticBin`
- [x] **GEN-29** Multiple logistic regression, covariate-adjusted -- continuous predictor -- Hsieh et al. 1998;
  `powerMediation::SSizeLogisticCon`
- [x] **GEN-30** Repeated-measures ANOVA -- between-subjects effect -- Cohen 1988; `WebPower::wp.rmanova`
- [x] **GEN-31** Repeated-measures ANOVA -- within-subjects effect -- Cohen 1988; `WebPower::wp.rmanova`
- [x] **GEN-32** Wilcoxon rank-sum test (Mann-Whitney U)
- [x] **GEN-33** Wilcoxon signed-rank test (one sample / paired)
- [x] **GEN-34** Kendall's tau (nonparametric association)
- [x] **GEN-35** Kruskal-Wallis test (k independent groups) -- Hodges & Lehmann 1956; `pwr::pwr.anova.test`
- [x] **GEN-36** Jonckheere-Terpstra test (ordered alternatives)
- [x] **GEN-37** Friedman test (k related/repeated measurements) -- Zimmerman & Zumbo 1993
- [x] **GEN-38** Kolmogorov-Smirnov test (two independent samples, Monte Carlo)
- [x] **GEN-39** Wald-Wolfowitz runs test (two independent samples, Monte Carlo)
- [x] **GEN-40** Animal/preclinical K-sample rank test (Lehmann alternative, Monte Carlo)
- [x] **GEN-41** Mixed (split-plot) ANOVA -- group x time interaction -- Cohen 1988; `WebPower::wp.rmanova`
- [x] **GEN-42** Binomial test, single proportion (exact) -- Chernick & Liu 2002; `stats::binom.test`
- [x] **GEN-43** Fisher's exact test, two independent proportions -- Calhoun 2002; `Exact::power.exact.test`
- [x] **GEN-44** Boschloo's exact test, two independent proportions (unconditional) -- Boschloo 1970; `Exact::power.exact.test`
- [x] **GEN-45** Exact Poisson test, single rate vs. reference -- Chernick & Liu 2002; `stats::poisson.test`
- [x] **GEN-46** Sign test (paired data / one-sample median)
- [x] **GEN-47** Multiple linear regression, R-squared deviation from zero -- Cohen 1988; `pwr::pwr.f2.test`
- [x] **GEN-48** Hierarchical multiple regression, R-squared increase -- Cohen 1988; `pwr::pwr.f2.test`
- [x] **GEN-49** Single-variance test (vs. a reference SD) -- Rosner 2015
- [x] **GEN-50** Two-variance test (compare two groups) -- Rosner 2015
- [x] **GEN-51** Precision-based SD estimation (CI width, no hypothesis test) -- Rosner 2015
- [x] **GEN-52** Multiplicity-adjusted: one proportion vs. reference
- [x] **GEN-53** Multiplicity-adjusted: two independent proportions
- [x] **GEN-54** Multiplicity-adjusted: one mean vs. reference
- [x] **GEN-55** Multiplicity-adjusted: two independent means
- [x] **GEN-56** Multiplicity-adjusted: two independent means, FDR (Benjamini-Hochberg)-controlled
- [x] **GEN-57** Multiplicity-adjusted: two-sample microarray/genomics, FDR-controlled (exact) -- Liu & Hwang 2007
- [x] **GEN-58** Multi-arm trial vs. common control (Dunnett-adjusted) -- Dunnett 1955; `mvtnorm::qmvt`
- [x] **GEN-59** Two-group Hotelling's T-squared test (MANOVA, two groups) -- Rencher 2002
- [x] **GEN-60** Bayesian assurance, two-arm proportions trial (log odds ratio) -- Spiegelhalter & Freedman 1986; `Hmisc::gbayes2`
- [x] **GEN-61** Bayes Factor Design Analysis, two-sample means -- Schoenbrodt & Wagenmakers 2018; `BayesFactor::ttestBF`

- [ ] **GEN-62** **[blocked]** GWAS / candidate-gene association: `genpwr` / `Haplin` are numerical-MLE engines. *Unblock:* a multi-batch
  effort with `genpwr` as the reference.
- [ ] **GEN-63** **[blocked]** Gene-environment interaction: same engine as GWAS.
- [ ] **GEN-64** **[blocked]** Microarray / RNA-seq differential expression (`ssize`, `RNASeqPower`, `PROPER`, Bioconductor only); partly
  served by the exact Liu & Hwang FDR design (GEN-57). *Unblock:* Bioconductor access.
- [ ] **GEN-65** **[blocked]** Random-model multiple regression (Gatsonis & Sampson 1989): no R implementation. *Unblock:* paper access,
  checked against G*Power's random-model output.
- [x] **GEN-66** Exact bivariate-normal correlation test (exact distribution of r). Built 1 Jan 2027: `calc_correlation()` also gives
  `n_exact` (Hotelling 1953), shown under the result. In place of G*Power's values: 200,000 simulated studies in each of five cases,
  and the size of the test under no correlation. Over 2,880 settings the two sizes differ by at most one: the z' size is one too
  large in 450, and one too small in 47, all with 99% power. A null correlation other than zero is not covered.
- [ ] **GEN-67** **[optional]** General permutation-test power: no general formula; out of scope unless a specific statistic is named (KS
  and runs tests are covered).
- [ ] **GEN-68** **[blocked]** Average coverage criterion / HPD interval width (Joseph & Belisle): `BayesianPower` implements a different
  method; partly served by Bayesian assurance and BFDA. *Unblock:* paper access or an implementation to verify against.
- [x] **GEN-69** Meta-analysis power, open half: Network meta-analysis (no verified closed form yet). The guide test battery's network
  meta-analysis (article 49, 3 Dec 2026) reaches this end point: the one study design in batches 1 and 2 without a calculator.
  Done 9 Dec 2026: `calc_meta_nma_power()`, Thorlund & Mills (2012, Syst Rev 1:41, doi:10.1186/2046-4053-1-41; full text read in
  PMC via the PubMed connector): effective indirect sample size, heterogeneity penalty, information fraction and power of one
  comparison; reproduces the paper's worked example and Table 4. A design on Meta-Analysis Power; the guide's network
  meta-analysis end point now leads to it.
- [x] **GEN-70** Multilevel 2- / 3-level, open half: with dropout (`powerlmm`'s missing-data calculation). Built 10 Dec 2026: the
  `dropout` argument of `calc_multilevel_two_level()` / `calc_multilevel_three_level()` (cumulative dropout per occasion, or
  `multilevel_dropout_weibull()`), the expected GLS information over the dropout patterns. Two levels: standard errors equal
  powerlmm 0.4.0's matrix calculation to 8 digits (three settings, and a different dropout per arm); simulated with lme4::lmer()
  (3,000 trials at the computed 156 per arm: power 0.795 for 0.801, type I error 0.046, lmer's SE within 0.2% of the formula).
  Three levels: every cluster with the expected mix of dropouts, standard errors 0.1-0.8% below powerlmm's (which spreads the
  dropouts over the clusters at random). Unequal cluster sizes added 10 Dec 2026 (`n2` as the sizes, used in turn; each cluster's
  information ((n2_j M)^-1 + G3)^-1 with the cluster random intercept and its correlation with the slope): power equal to
  powerlmm's unequal_clusters() to eight digits in three scenarios, also with dropout in the model.
- [x] **GEN-71** MMRM, open half: general missing-data patterns beyond the AR(1) / dropout design. Built 10 Dec 2026:
  `calc_mmrm_patterns()`, any correlation (unstructured, compound symmetry, AR(1), Toeplitz; `mmrm_correlation()`), an SD per
  visit, dropout per arm or any patterns of missed visits with their shares, the last-visit or average contrast (Lu, Luo & Chen
  2008, generalized). Equals longpower::power.mmrm() 1.0.27 for dropout (four correlations, to 1e-6); intermittent patterns
  checked by a simulation of the known-covariance GLS estimate (4,000 trials, variance within 6%) and by fitting nlme::gls()
  (unstructured correlation, a variance per visit) to 1,500 simulated trials with four patterns, unequal across arms, at the
  computed 81 per arm: power 0.793 (SE 0.010) for 0.804, SD of the estimate 0.210 for 0.213, type I error 0.050. Small-sample t
  correction added 10 Dec 2026 (`test = "t"`: noncentral t with N - 2 df), equal to power.t.test() and pwr.t2n.test() for
  complete data.
- [x] **GEN-72** GEE marginal models, the damped-exponential correlation. Built 30 Nov 2026 in the Diggle design of Longitudinal / MMRM:
  correlation rho^(|lag|^gamma) (Munoz et al. 1992, not read; the form is checked): gamma = 0 reproduces the exchangeable case
  (Diggle et al. p. 29, n = 313), gamma = 1 the continuous-time AR(1), and a simulation of the GLS slope estimate matches the variance
  used.
- [x] **GEN-73** MANOVA: the global test for k > 2 groups. Built 10 Dec 2026: `calc_manova_k_groups()`, a design of the MANOVA
  page, from expected mean vectors and a common covariance (or SDs and a common correlation), with Pillai's trace, Wilks' lambda
  or the Hotelling-Lawley trace; noncentral F with the O'Brien-Shieh noncentrality N x s x f^2 (as G*Power; Shieh 2003,
  Multivariate Behav Res 38:285, doi:10.1207/S15327906MBR3803_01, found through the PubMed connector but not read). Exact
  against pwr.anova.test() for one outcome and Hotelling's T-squared for two groups (all three statistics); simulations of the
  MANOVA test agree within 0.03 (R's manova() at the worked example's 48 per group: 0.802 against 0.807). Muller & Peterson's
  (1984) df2-based noncentrality was compared and was further from the simulations. Unequal group sizes added 10 Dec 2026
  (`allocation =`, B weighted by each group's share): exact against the unequal-n ANOVA F test and Hotelling's T-squared with
  n1 != n2; manova() on 2,000 simulated data sets with groups 2 : 1 : 1 : 1 rejected 78.5% for 80.0%. Open: special-effect
  contrasts.
- [x] **GEN-74** Two dependent correlations, non-overlapping case (four variables, six correlations). Built 24 Nov 2026 from Steiger's
  (1980) form as implemented in the R package cocor (formula read from its code; the paper itself was not read): the Z statistic
  equals cocor's to 10 digits on random matrices and a 1,500-study simulation reaches the target power. 10 Dec 2026: the
  Silver (2004) and Raghunathan (1996) tests (`test =`), equal to cocor's statistics, with the spread under the alternative
  from the planned correlations; simulated power 80.3-80.5%. Open: the papers' text (not read).
- [x] **GEN-75** Ordinal / multinomial regression, open half: the nominal (multinomial) model. Built 10 Dec 2026:
  `calc_multinomial_logistic()`, a design of Logistic Regression: K unordered categories, one predictor (two groups, or
  continuous per SD), likelihood-ratio test of the K - 1 coefficients with the expected noncentrality of Self, Mauritsen & Ohara
  (1992) and Shieh (2000), Gauss-Hermite quadrature for the normal predictor. The noncentrality equals nnet::multinom()'s
  likelihood-ratio statistic on the expected counts (10 digits) and a Poisson log-linear fit; the Pearson test of the 2 x K table
  needs about the same (pwr.chisq.test). 3,000 simulated studies per setting with multinom(), four settings (K = 3 and 4, binary and
  continuous, unequal groups): power 0.818, 0.813, 0.792, 0.807 at the computed sizes (target 0.80), type I error 0.046-0.053.
  Open: covariate adjustment.
- [x] **GEN-76** Multiplicity: Holm's step-down as its own design. Built 10 Dec 2026: `calc_multiplicity_holm()`, two groups on m
  endpoints (one Cohen's d each, common correlation), two-sided t-tests simulated with common random numbers (multivariate normal
  means, Wishart variances by the Bartlett decomposition); power to reject all, each, or at least one endpoint, with the Bonferroni
  n beside it. Checked against exact results: one endpoint is pwr.t.test; uncorrelated endpoints match the closed forms from
  noncentral-t powers; correlated endpoints at large n match the bivariate normal (mvtnorm); the family-wise error holds with no
  effects. A design on the Multiplicity page. Hochberg's step-up and the fixed-sequence procedure added 10 Dec 2026
  (`procedure =`), on the same simulated tests: equal to their closed forms for uncorrelated endpoints (200,000 trials), Hochberg
  rejects whatever Holm rejects, family-wise error at most alpha with correlated endpoints and no effects. Open: binary endpoints,
  graphical procedures.
- [x] **GEN-77** Multi-arm vs. common control, open half: Dunnett for binary outcomes (means only; the guide falls back to
  Bonferroni / Sidak). Candidate sources found 16 Nov 2026, no free full text, not read: Piegorsch 1991-type many-to-one comparisons
  in Stat Med 1995;14:2547 (PMID 8746885) and Stat Med 2003;22:2031 (PMID 12802814). Searched PubMed again 10 Dec 2026 (Dunnett,
  binary, many-to-one, sample size): no new source with a free full text. Built 1 Jan 2027 without the papers,
  from its own derivation: given the control arm's error the active arms are independent, so the critical value and the power (each,
  any, all) are one-dimensional integrals (`calc_multiplicity_dunnett_prop()`, Multiplicity Adjustment; unequal arms, different
  proportions). Checked against `mvtnorm`, Dunnett's table and simulated trials (`test-calc_multiplicity_dunnett_prop.R`).
### Plan, Diagnosis, Agreement, Prediction and Measurement: Diagnostic & Screening (DX)

- [x] **DX-01** Sensitivity & specificity -- precision-based (no reference value) -- Buderer 1996
- [x] **DX-02** Sensitivity & specificity vs. known/reference value -- Akoglu 2022
- [x] **DX-03** Two independent (unpaired) diagnostic tests -- Casagrande & Pike 1978
- [x] **DX-04** Two paired diagnostic tests (same subjects) -- Connor 1987
- [x] **DX-05** Predictive values (PPV/NPV), precision-based -- Altman & Bland 1994
- [x] **DX-06** Likelihood ratios (LR+/LR-), precision-based -- Simel et al. 1991; `presize::prec_lr`, `presize::prec_pos_lr`
- [x] **DX-07** Diagnostic odds ratio (DOR) -- Glas et al. 2003
- [x] **DX-08** Single ROC AUC vs. chance (0.5) -- Obuchowski et al. 2004; `pROC::power.roc.test`
- [x] **DX-09** Compare two correlated (paired) ROC AUCs

- [ ] **DX-10** **[blocked]** Multi-reader multi-case (MRMC) studies, Obuchowski-Rockette / DBM: `iMRMC`'s Roe-Metz model (6 fixed
  effects, 18 variance components) is too large for one batch. *Unblock:* a multi-batch effort with `iMRMC` as the reference.
- [x] **DX-11** ROC comparison, open half: Unpaired AUCs (two independent AUCs; `pROC::power.roc.test` does not support
  them). Built 9 Dec 2026: `calc_compare_two_aucs_unpaired()`, a z test of the difference with Hanley & McNeil's (1982,
  doi:10.1148/radiology.143.1.7063747; abstract only) variance and no covariance. The variance per case with the control:case ratio
  was read in full in Emir et al. (2026, BMC Med Res Methodol, doi:10.1186/s12874-026-02768-6, PMC12924612, equations 17-18); its
  tables are for paired AUCs whose correlation PASS converts through Hanley & McNeil's 1983 table, so they could not check the
  unpaired case. Verified instead by simulation: at the calculated n the test has power 0.80-0.82 with binormal and exponential
  scores across four settings, and type I error 0.04-0.05 (a seeded 2,000-run check is in the tests).
### Plan, Diagnosis, Agreement, Prediction and Measurement: Agreement & Reliability (AGR)

- [x] **AGR-01** Cohen's kappa (categorical agreement, no gold standard) -- Donner & Eliasziw 1987; `presize::prec_kappa`
- [x] **AGR-02** Intraclass correlation - ICC (continuous agreement, no gold standard) -- Bonett 2002; `presize::prec_icc`
- [x] **AGR-03** Cronbach's alpha (scale internal consistency) -- Bonett & Wright 2015; `presize::prec_cronb`
- [x] **AGR-04** Bland-Altman limits of agreement -- Bland & Altman 1986; `presize::prec_lim_agree`
- [x] **AGR-05** Lin's concordance correlation coefficient (CCC) -- Lin 1989; `epiR::epi.ccc`

- [ ] **AGR-06** **[blocked]** Method comparison by Deming / Passing-Bablok regression: `deming`, `mcr`, `MethComp` are analysis-only; the
  literature is simulation-based. *Unblock:* a citable simulation protocol (e.g. Linnet) to reproduce.
- [x] **AGR-07** Agreement, open half: weighted kappa. No source with a formula and a worked example that I could read
  (19 Nov 2026). 10 Dec 2026: searched PubMed again ("sample size weighted kappa", 207 hits): Cohen 1968 (Psychol Bull 70:213,
  doi:10.1037/h0026256) has the variance, and Sim & Wright 2005 (Phys Ther 85:257, PMID 15733050) tabulates sample sizes, but
  neither has a free full text. Built 11 Dec 2026 from Vanbelle, Engelhart & Blix 2024 (BMC Med Res Methodol 24:310,
  doi:10.1186/s12874-024-02431-y, PMC11660713, read in full): its CI-width and one-sided-test equations with the Fleiss, Cohen &
  Everitt (1969) variance (the one `calc_analyze_kappa()` reports, equal in the tests), on an expected table given in full or
  built from the category shares and kappa, and the simulation check the paper recommends (`calc_kappa_weighted()`, Agreement /
  Reliability, design "Weighted kappa"; `test-calc_kappa_weighted.R`). The paper's own tables are for 5 to 8 raters (its
  supplementary SE formulas were not readable), so the check for two raters is by simulation.
### Plan, Diagnosis, Agreement, Prediction and Measurement: Prediction Models (PRED)

- [x] **PRED-01** Prediction model development -- binary outcome -- Riley et al. 2019; `pmsampsize::pmsampsize`
- [x] **PRED-02** Prediction model development -- continuous outcome -- Riley et al. 2019; `pmsampsize::pmsampsize`
- [x] **PRED-03** Prediction model development -- survival outcome -- Riley et al. 2020; `pmsampsize::pmsampsize`
- [x] **PRED-04** Prediction model external validation -- binary outcome -- Riley et al. 2021; `pmvalsampsize::pmvalsampsize`,
  `pROC::ci.auc`

- [ ] **PRED-05** **[paused]** External validation, time-to-event (Riley et al. 2022): paused by the owner pending paper access
  (`pmvalsampsize` may have a time-to-event branch worth checking first). Reopen: decision D6.
- [ ] **PRED-06** **[paused]** Model updating / recalibration; machine-learning model sample size; calibration-assessment sample size:
  paused by the owner, same reason.
### Plan, Diagnosis, Agreement, Prediction and Measurement: Psychometrics / Scale Development (PSY)

- [x] **PSY-01** EFA/CFA subjects-per-item sample size guidance -- Costello & Osborne 2005
- [x] **PSY-02** CFA/SEM test of close fit via RMSEA -- MacCallum et al. 1996
- [x] **PSY-03** IRT item calibration -- minimum sample size by model type -- Linacre 1994

### Plan, Other Designs and General Tools: Study Planning Tools, attrition (PLAN)

- [x] **PLAN-01** Inflate a sample size for attrition and non-response (one or several stages)
- [x] **PLAN-02** Inflate each arm for different expected losses
- [x] **PLAN-03** Inflate a sample size for drop-out and drop-in (non-compliance) -- Lachin 1981

### Plan, Other Designs and General Tools: Qualitative / Mixed Methods (QUAL)

- [x] **QUAL-01** Qualitative / mixed methods sample size guidance -- Guest et al. 2006

### Plan, Other Designs and General Tools: Health Economics / Value of Information (HE)

- [x] **HE-01** Value of information (EVPI) for a cost-effectiveness decision
- [x] **HE-02** Value of sample information (EVSI) and optimal sample size (ENBS)

- [x] **HE-03** Value of information, open half: multi-parameter EVPPI. Built 10 Dec 2026: `calc_evppi_normal()`, a design of the
  Value of Information page -- the value of learning the incremental effect or the incremental cost, correlated, when the net
  benefit is linear in normal parameters (exact; checked against voi::evppi() and numerical integration).
- [x] **HE-04** Value of information for non-normal outcomes or a net benefit that is not linear in its parameters (EVPPI and
  EVSI by regression on simulated draws, as in voi). EVPPI half built 11 Dec 2026: `calc_evppi_psa()`, a design of the Value of
  Information page -- EVPI and the EVPPI of single parameters or groups from pasted PSA draws of any decision model, by
  non-parametric regression (Strong, Oakley & Brennan 2014) or sorting into blocks (Strong & Oakley 2013); checked against
  voi::evpi() and voi::evppi(). The EVSI half is now HE-05.
- [x] **HE-05** Value of information, open half of HE-04: EVSI of a proposed study from PSA draws by regression on summary
  statistics of simulated study data (Strong et al. 2015), with the optimal sample size (ENBS). Built 11 Dec 2026:
  `calc_evsi_psa()`, a design of the Value of Information page -- one simulated study per draw (two-arm or one-group binary,
  or a normal mean with known SD), EVSI and ENBS over the sizes tried; checked against the exact beta-binomial and normal
  EVSI and against voi::evsi() on the same simulated trials. Other kinds of study data are HE-06.
- [x] **HE-06** **[optional]** EVSI, open half of HE-05: other kinds of study data (survival times, costs, a continuous outcome
  with unknown SD, two-arm normal), as voi's own data-generating functions allow. Built 11 Dec 2026 in `calc_evsi_psa()`:
  "trial_normal" (exact preposterior value within 3%, as voi), "normal_unknown" (sample mean and SD), "survival_exp" and
  "trial_survival_exp" (exponential, fixed follow-up; events and time at risk simulated exactly), "costs_gamma" (sample mean and
  SD of gamma costs); each within 2% of `voi::evsi()` with a custom data-generating function on the same draws. Tested in
  `test-calc_evsi_psa_more.R`.
### Plan, Other Designs and General Tools: Infectious Disease Models (IDM)

- [x] **IDM-01** Herd-immunity threshold and vaccination coverage needed (with imperfect vaccine efficacy) -- Kermack & McKendrick 1927;
  `stats::uniroot`
- [x] **IDM-02** SIR / SEIR epidemic simulation with vaccination (final size, peak, infections averted) -- Kermack & McKendrick 1927;
  `deSolve::ode`
- [x] **IDM-03** R0 from an epidemic growth rate (doubling time) or from a final attack fraction -- Kermack & McKendrick 1927

### Analyze: From summary counts (AN)

- [x] **AN-01** Compare two proportions: difference, risk ratio, odds ratio (several interval methods) -- Newcombe 1998;
  `DescTools::BinomDiffCI`, `DescTools::BinomRatioCI`
- [x] **AN-02** Compare two means from summary statistics: difference, variance ratio, Cohen's d -- Welch 1947
- [x] **AN-03** Direct standardization: age-standardized rates, with a comparison of two groups -- Fay & Feuer 1997; `epiR::epi.directadj`
- [x] **AN-04** Indirect standardization: expected events from reference rates, and the SMR -- Liddell 1984; `stats::poisson.test`,
  `DescTools::PoissonCI`
- [x] **AN-05** Standardized mortality (morbidity) ratio from observed and expected events -- Liddell 1984; `stats::poisson.test`,
  `DescTools::PoissonCI`
- [x] **AN-06** Paired binary data: McNemar's test and matched-pair odds ratio (from counts) -- McNemar 1947; `stats::mcnemar.test`
- [x] **AN-07** Agreement between two raters or tests: Cohen's kappa (from a table) -- Cohen 1960; `DescTools::CohenKappa`,
  `epiR::epi.kappa`
- [x] **AN-08** Trend in proportions across ordered groups: chi-square for trend -- Cochran 1954; `stats::prop.trend.test`
- [x] **AN-09** Confidence interval for an incidence rate (events per person-time) -- Garwood 1936; `epiR::epi.conf`
- [x] **AN-10** Compare two rates: rate ratio, rate difference, attributable fractions (person-time) -- Kirkwood & Sterne 2003;
  `epiR::epi.2by2`
- [x] **AN-11** Rates in several strata: Mantel-Haenszel rate ratio and rate difference (person-time) -- Rothman & Boice 1979;
  `epiR::epi.2by2`
- [x] **AN-12** Vaccine efficacy from cases and participants (attack rates): 1 - risk ratio -- Orenstein et al. 1985; `epiR::epi.2by2`
- [x] **AN-13** Vaccine efficacy from cases and person-time (incidence rates): 1 - rate ratio -- Orenstein et al. 1985
- [x] **AN-14** Vaccine effectiveness from a case-control or test-negative study: 1 - odds ratio -- Orenstein et al. 1985
- [x] **AN-15** Stratified 2x2 tables: Mantel-Haenszel adjusted OR, RR, RD (cohort / trial) -- Mantel & Haenszel 1959; `epiR::epi.2by2`,
  `DescTools::BreslowDayTest`
- [x] **AN-16** Stratified 2x2 tables: Mantel-Haenszel adjusted odds ratio (case-control) -- Mantel & Haenszel 1959; `epiR::epi.2by2`,
  `DescTools::BreslowDayTest`
- [x] **AN-17** Confidence interval for a proportion (Wilson, exact, Agresti-Coull, Jeffreys, mid-P, Wald) -- Wilson et al. 1927;
  `epiR::epi.conf`
- [x] **AN-18** Confidence interval for a mean and a standard deviation (from n, mean, SD) -- Rosner
- [x] **AN-19** Analyze a diagnostic test from a 2x2 table (sensitivity, specificity, PPV, NPV) -- Clopper & Pearson 1934; `epiR::epi.tests`
- [x] **AN-20** Combine diagnostic tests: serial and parallel testing (2-6 tests) -- Vacek 1985
- [x] **AN-21** Analyze a 2x2 table: cohort / trial (risk ratio, risk difference) -- Katz et al. 1978; `epiR::epi.2by2`
- [x] **AN-22** Analyze a 2x2 table: cross-sectional (prevalence ratio) -- Katz et al. 1978; `epiR::epi.2by2`
- [x] **AN-23** Analyze a 2x2 table: case-control (odds ratio) -- Katz et al. 1978; `epiR::epi.2by2`

### Analyze: Outbreaks and surveillance (ANO)

- [x] **ANO-01** Outbreak attack rate (cases / population at risk) with confidence intervals -- `epiR::epi.conf`
- [x] **ANO-02** Outbreak investigation: exposure-specific attack rates and risk ratios (food-specific table)
- [x] **ANO-03** Secondary attack rate among contacts of cases
- [x] **ANO-04** Case fatality: crude and among resolved cases, with confidence intervals
- [x] **ANO-05** Aberration detection in a series of counts: EARS C1, C2, C3 -- Hutwagner et al. 2003; `surveillance::earsC`
- [x] **ANO-06** Aberration detection in a series of counts: CUSUM (normal or Poisson) -- Hutwagner et al. 2003; `spc::xcusum.arl`

## 3. Finding a calculator: the guide, search and Find tab (FIND)

- [x] **FIND-01** The guide ("Which calculator?"): a decision tree from the research question to the design and calculator, every built
  design reachable, a test that every end point opens a real calculator or is listed in this checklist (28 Sep 2026).
- [x] **FIND-02** Free-text reader: a description of the study is read for design, outcome and matching words and walks the tree as far as
  it can (`R/design_free_text.R`).
- [x] **FIND-03** Search box on Home and in the navbar, over every built design by name and description (29 Oct 2026).
- [x] **FIND-04** The Find tab: the guide and the browse lists (by design, by test) moved out of Home (1 Nov 2026). Back on Home since
  28 Nov 2026 as its "Find a calculator" section, opened by the three doors at the top (UI remap step 6, `docs/ui_remap_plan.md`).
- [x] **FIND-05** The guide says when nothing in a description was recognised, and how to rephrase (3 Nov 2026).
- [x] **FIND-06** Research questions phrased by topic: knowledge-attitude-practice, awareness, utilization reach a survey estimate;
  "determinants / risk factors of X" offer four candidate designs (survey, case-control, cohort, prediction model); the last step points to
  the association's own sample size and, for a place, to cluster sampling (4 Nov 2026).
- [x] **FIND-07** Routes for a cohort with ordered or scaled exposure, a case-control with categorical or ordered exposure (4 Nov 2026), and
  a matched case-control with a measured exposure, 1:1 or 1:m (5 Nov 2026).
- [x] **FIND-08** Glossary of 43 terms with info tips in the guide (4 Nov 2026).
- [ ] **FIND-09** **[owner]** A list of 50-100 real research questions / thesis titles (community medicine, public health) to test the
  reader against. 3 Dec 2026: batch 1, 16 published articles (title, DOI and the study type each reports) in
  `tools/guide-validation/articles.csv`; batch 2, 50 titles with the study type each reports (no DOI: 33 PMIDs found by a PubMed
  title search, 17 titles not found and tested on the title only); more batches to follow.
- [x] **FIND-10** A test battery of those questions with the route each should take; the hit rate before and after each change. Done
  3 Dec 2026: `tools/guide-validation/` (run.R: PubMed abstract by DOI or PMID, kept offline; the reader on the title and on the
  title with the abstract; the expected route per study type in `expected_routes.csv`; make_workbook.py writes
  `docs/guide_validation/guide_validation.xlsx`, with the hit rates as formulas). Batch 1: title only 14 of 16 right (87.5%), title
  with abstract 10 of 15 (66.7%); the misses are FIND-26 to FIND-30. Batch 2 (50): title only 46 of 50 (92.0%), title with abstract
  17 of 33 (51.5%); all 66: 60 of 66 (90.9%) and 27 of 48 (56.3%). New verdict "Offers designs, incl. the right one" (the guide
  lists the designs a determinants question can mean and one of them is right). The abstract misses are mostly FIND-28. 4 Dec
  2026, after FIND-26 to FIND-28 and FIND-31: all 66, title 66 of 66, title with abstract 47 of 48.
- [x] **FIND-26** The reader does not recognise "cross-sectional study / survey" on its own, nor "knowledge among / level of
  knowledge" (battery article 5: no route). With no comparison, route to Estimate a parameter; with one, to Compare groups >
  observe > cross-sectional. Batch 2: "cross-sectional study of ..." no route (54); "risk factors" / "determinants" with a stated
  "cross-sectional study" still offer four designs (22, 34; a stated design should settle it); "correlated factors" taken as a
  correlation study (33). Done 4 Dec 2026 with FIND-28: a stated cross-sectional study is an estimate (a determinants question too:
  the survey route, the determinants flag kept), or a cross-sectional comparison when something is compared; "knowledge among /
  levels of knowledge" is a descriptive topic; "correlated factors" a determinants phrase.
- [x] **FIND-27** "Umbrella review of meta-analyses" goes to Plan a meta-analysis because the meta-analysis rule is checked first
  (article 14); check "umbrella review / overview of reviews" before it (Review published studies > umbrella review). Done 4 Dec
  2026 with FIND-28 (umbrella first among the stated designs and in the kind-of-review rules).
- [x] **FIND-28** With a whole abstract, a word elsewhere in the text overrides the stated design: "correlated" over "randomized" (article
  2), a study named "...Pregnancy Testing" taken as diagnostic (article 6), a nationwide cohort taken as case-control (article 7). A
  design statement (randomized, trial, cohort, case-control, cross-sectional) should outrank them. Batch 2, 16 of 33 abstracts: an
  analysis word over the stated design -- "regression / logistic / correlat" to correlation-regression (22, 27, 29, 33, 42, 50),
  "sensitivity" of a sensitivity analysis to diagnostic (24, 35, 38, 44), "ROC" of a nomogram to diagnostic AUC (23, 41),
  "prognostic" to prediction (a trial protocol, 28), "qualitative" (a scoping review, 30), "PPS" as an abbreviation to survey
  sampling (51). Also in a title: "case series" does not silence the "associated with" question (39); add it to the design words.
  Done 4 Dec 2026 (`.free_text_statements` in R/design_free_text.R): the design a text states answers the first questions before
  any other rule (reviews, then case reports and series, mixed methods, qualitative, prediction models, diagnostic accuracy,
  non-randomised then randomised trials, then observational designs); designs only mentioned (plural, or after "previous",
  "unlike", "other" ...) do not count; two designs stated outright are still asked; analysis and planning requests still come first.
  "Sensitivity analysis" is not diagnostic, "PPS" needs a sampling context, "network" means a network meta-analysis. Battery: title
  66 of 66 (was 60), title with abstract 47 of 48 (was 27; the one left is the guideline, FIND-30).
  `tests/testthat/test-design_free_text_statements.R`. The rules were written from the battery's articles: the next batches test them.
- [x] **FIND-29** Prognostic factor study (one or more factors' effect on the outcome, Cox regression in a cohort; article 16): the
  prediction branch offers only model development or validation. Add an option that leads to the cohort route (Cox regression,
  binary or continuous covariate), which already has calculators. Done 4 Dec 2026: "Prognostic factor study" is the seventh option of
  the prediction question; a new question asks the outcome and leads to Cox regression (time to event), logistic regression (an
  event by a fixed time) or linear regression, each with the factor's adjustment for other covariates. The reader recognises
  "prognostic factors for / prognostic value of / independent prognostic", except in a text that builds a model (a nomogram).
- [x] **FIND-30** **[optional]** Recognise documents that are not primary studies (practice guidelines, consensus statements,
  editorials) and say that no sample size applies (article 12; today the guide finds no route, which is right but says nothing).
  Batch 2: the 2024 stroke guideline is right from its title, but its abstract goes to Compare groups, from "compare" (36). Done 4
  Dec 2026: a text that names itself a guideline ("2024 Guideline for ...", "a guideline from"), a consensus, position or scientific
  statement, or an editorial, and states no study design, gets "This looks like a practice guideline or a statement, not a study: it
  has no sample size to plan"; a study about guidelines (adherence, a trial of a guideline) is still a study. Battery: title with
  abstract 48 of 48.
- [x] **FIND-31** "Case-Fatality Rate in Parkinson's Disease: A Nationwide Registry Study" (article 53): no route. Recognise
  "case-fatality rate / ratio", "mortality rate" and "... rate in X" with no comparison as an estimate (a proportion or an
  incidence rate), and "registry study / registry-based" as observational. Done 4 Dec 2026: a case-fatality rate is a proportion
  (Estimate > a proportion); a registry study with nothing compared is an estimate, with a comparison a cross-sectional comparison.
- [x] **FIND-11** More phrasings: the five the checklist names are covered (24 Nov 2026). "Effect / effectiveness / impact of" without a
  design word ends at the question who assigns the intervention (trial or quasi-experiment: it asks); "association between", "incidence /
  follow-up", "survival / time to" and "screening" ask which design (FIND-12); "accuracy" goes to the diagnostic branch. Cases in
  `test-design_free_text.R`. Tuning against real questions still waits for FIND-09 and FIND-10.
- [x] **FIND-12** Ask instead of guessing when a phrase fits several designs (offer two or three starting points). Built 20 Nov 2026:
  four phrases that name a topic but no design -- incidence / follow-up, survival / time to an event, screening, "association between"
  -- are not routed; the guide shows two or three starting points and the user chooses (`.free_text_ambiguities`, `.rq_routes`). A
  description that names a design (cohort, trial, log-rank, a 2x2 table ...) is routed as before. Joins the determinants question.
  "Effect / effectiveness / impact of" already ends at the question who assigns the intervention, so it asks.
- [x] **FIND-13** A guide that asks for each objective of a study in turn. Built 24 Nov 2026: at a design end point, "Save as an objective
  and plan another" keeps the design and returns the guide to the first question; the saved objectives are listed above the guide, each
  with a button to its calculator and a remove button (up to 12; kept for the session). Earlier: buttons to the association
  calculators after a determinants question. 28 Nov 2026: "Add all" puts every saved objective into a chosen study at once, each as
  a design choice with the answers that led to it.
- [ ] **FIND-14** **[optional]** A language-model reader, only by a separate decision (no API, nothing sent anywhere in the browser
  version). Not now: decision F1 (6 Nov 2026) keeps the reader deterministic.
- [x] **FIND-15** The owner's routing material (drafted with Gemini, shared from Google Drive) stored in `docs/find_routing/` with a
  review: the tree and guardrails summarised, the problems found, its 46 MeSH headings checked against NLM (4 do not exist or are
  misnamed); decisions F1-F4 (6 Nov 2026).
- [x] **FIND-16** New branches merged into the guide (F2): literature reviews (with and without meta-analysis, scoping, network, umbrella,
  qualitative evidence synthesis), mixed methods (explanatory, exploratory, convergent, embedded), the five qualitative approaches,
  quasi-experiments (controlled before-after / difference-in-differences, interrupted time series, regression discontinuity, single-arm
  pre-post), ecological snapshot or time trend, case report and case series, Mendelian randomisation. Every end point opens a calculator
  or names its open item; `test-design_tree.R` covers them. Built 6 Nov 2026.
- [x] **FIND-17** Who assigned the intervention: the study team (trial or quasi-experiment), or someone else such as a programme or a
  policy (a natural experiment, studied from routine data by interrupted time series, difference-in-differences or regression
  discontinuity). The source tree reaches quasi-experiments only when the team assigns. Built 6 Nov 2026 (two answers at "who determines",
  both to the quasi-experimental question).
- [x] **FIND-18** A study state asked one question at a time: each answer known or missing, with the words that set it; the guide asks the
  first missing question that blocks the route; a later answer that contradicts an earlier one is shown and asked about, never replaced
  silently. Built 6 Nov 2026: the guide was already one question at a time; each pre-filled answer now shows the words that set it, and a
  description that states two answers of "who determines" outright stops there and names both (`.free_text_conflicts` takes more
  questions).
- [x] **FIND-19** Warnings that ask, never silent changes: a harmful exposure proposed for assignment (suggest an observational design);
  group-level data with an individual-level question (ecological fallacy, with the two ways out: individual data or a group-level
  question); a rare outcome or long latency (case-control, nested case-control); existing records with a prospective design. Built 6 Nov
  2026, plus an assigned intervention in existing data.
- [x] **FIND-20** The keyword reader fills the new questions (F1): existing records, registries or national surveys (secondary data);
  review, qualitative and mixed-methods words; "we will assign / randomise"; group-level data; Mendelian randomisation only from
  "Mendelian randomi[sz]ation" or "genetic instrument" (not "variant"). Each rule gets cases in the FIND-10 battery. Built 6 Nov 2026; the
  cases are in `test-design_free_text.R` until the FIND-10 battery exists.
- [x] **FIND-21** A design card at the guide's end points (F3): fallback design and what it costs, three threats to validity with
  mitigations, reporting guideline, effect measure, workflow; from the registry text, edited; each statement cites a source checked for it
  (SRC-06) or carries a warning sign whose hover reads "Suggestion only -- no confirmed source". Built 7 Nov 2026 (`R/design_cards.R`): 35
  cards (reviews, qualitative approaches, mixed methods, trials, quasi-experiments, observational and descriptive designs, Mendelian
  randomisation), shown by the end point's own design or by the answer that decided the design; the registry's factorial row has no end
  point in the guide yet.
- [x] **FIND-22** A PubMed search builder (F4): the design's filter from a published validated filter where one exists (for example the
  Cochrane highly sensitive search strategy for randomised trials), otherwise marked "simple filter, not validated"; the user's concepts
  as `[tiab]` terms plus the MeSH headings they choose; the four wrong headings of the source corrected. Built 8 Nov 2026
  (`R/pubmed_search.R`), under the design card at each end point: Cochrane Boxes 3.a / 3.b (Handbook 6.5 technical supplement,
  section 3.6.1, read in full) for trials; PubMed Clinical Queries Therapy and Etiology (Haynes et al., copied from the PubMed help
  page with their sensitivity and specificity); PubMed's Systematic Review filter labelled as built into PubMed, not validated; design
  terms for every design labelled as not validated. All 78 filter choices were run through PubMed (E-utilities): results, no
  warnings. "Network Meta-Analysis" is used as the publication type it is.
- [x] **FIND-23** A test that every MeSH heading the app prints is in a stored list checked against NLM (with the MeSH year), and a
  `tools/` script that refreshes the list. Built 8 Nov 2026: `inst/extdata/mesh_checked.csv` (38 headings, publication types and
  subheadings with their NLM identifiers, MeSH 2026, including the example headings shown in the boxes), `tools/find/check_mesh.R`
  (NLM's MeSH SPARQL service, the chosen year only, names not entry terms), `test-pubmed_search.R`. Re-run the script when the terms
  change and after each year's MeSH is published.
- [ ] **FIND-24** **[optional]** Clinical codes for record-based studies (WHO ICD-10, ICD-10-CM, SNOMED CT, LOINC, RxNorm), taken only
  from the official code lists and never generated; needs a decision on which lists and their licence terms.
- [x] **FIND-25** Design cards for the guide's end points the registry lacks: diagnostic accuracy (STARD), agreement and reliability,
  prediction models (TRIPOD), self-controlled case series, case-cohort, propensity-score and time-varying designs, phase II and
  dose-finding trials; each with its sources checked as in SRC-06. Built 11 Nov 2026: 9 cards on 28 end points, 22 sources checked in
  PubMed (abstracts; STARD 2015, QUADAS-2, Lijmer 1999, GRRAS, Bland & Altman 1986, Feinstein & Cicchetti 1990, Koo & Li 2016,
  TRIPOD+AI, PROBAST, Riley 2019, Collins 2016, Whitaker 2006, Sharp 2014, Austin 2011, Hernan & Robins 2016, VanderWeele & Ding 2017,
  TARGET 2025, Suissa 2008, Robins 2000, Simon 1989, CONSORT-DEFINE, Le Tourneau 2009); statements without a checked source carry the
  "Suggestion only" mark. The PubMed builder covers them, with the Clinical Queries Diagnosis and Clinical Prediction Guides filters
  (validated); 55 MeSH headings checked. The single-arm phase II card names no reporting guideline (none found for that design).

## 4. Studies: a working record of calculations (STUDY)

Decisions S1-S5 are in `SDD.md`, section 17.

- [x] **STUDY-01** Storage in the browser tab only (`sessionStorage`), restored after a reload; "Add this result to [Study]" under every
  result (the shared export hook), Undo; the Studies tab with one drop-down (studies, "+ New study", Recent calculations) (3 Nov 2026).
- [x] **STUDY-02** Tables for repeated use of one calculator and design; Recent calculations (last 20, recorded once a result is stable)
  (3 Nov 2026).
- [x] **STUDY-03** Built-in .docx writer (no new runtime package): headings, tables, formulas as LaTeX for Word's Insert > Equation,
  numbered references; tested by reading the file back with `officer` and LibreOffice (3 Nov 2026).
- [x] **STUDY-04** "Add this design choice" from the guide; notes on results and studies; moving rows and sections; readable input names
  (3 Nov 2026).
- [x] **STUDY-05** Add to study for the Analyze tools, the randomization list and survey selection (3 Nov 2026).
- [ ] **STUDY-06** **[owner]** Open one downloaded file in Word (desktop and phone) and try Insert > Equation > LaTeX on a formula.
- [ ] **STUDY-07** **[owner]** Real-phone check on Connect Cloud and the browser build: sleep, switch apps, reload.
- [x] **STUDY-08** Readable names for more calculators (only names with one meaning are labelled now). 16 Nov 2026: 23 more calculators
  labelled (29 of 70), with the wording of each function's help page, and the results of the newer calculators; a test checks every
  labelled name is an argument of that calculator. Still unlabelled: the larger families (chi-square, survival, prediction, ROC,
  longitudinal, multiplicity, effect size and others), where one name has several meanings within the calculator. 28 Nov 2026: 27
  more, then 9 more (65 of 71), again from each function's help page, leaving out any name with two meanings in one calculator (e.g.
  p1 in Nonparametric Tests, theta in Log-Rank, lambda in Longitudinal, whose two functions define the ratio in opposite directions).
  Still unlabelled: the two guidance pages (qualitative, ecological), Diagnostic Test Evaluation, Standardization, Survey Sample
  Selection and Survey Weights (no help page wording found for their inputs yet). Done 4 Dec 2026: Survey Sample Selection's four
  inputs from its functions' help pages (number of units to select, shuffle the list, clusters to select, subjects per cluster);
  Diagnostic Test Evaluation, Standardization and SMR, Survey Weights and the two guidance pages record no study entry, so they
  have no names to label.
- [ ] **STUDY-09** Check Word on phones and Google Docs (pasted LaTeX, table styles); a long study on a phone. LibreOffice done 1 Jan
  2027 (24.2: the report and the protocol text of a study with eight results: headings, tables, symbols, accents and references are
  right). Found on the way: a Simon two-stage entry had an empty Result table; fixed.
- [x] **STUDY-10** "Add to study" for Diagnostic Test Evaluation, Standardization and SMR, and Survey Weights. 10 Dec 2026: checked in
  the running app (Playwright): all three do add their result to a study (the finding of 4 Dec 2026 no longer holds), but the entry
  led with whatever came first (Diagnostic Test Evaluation's n_total, Standardization's strata and events). Now each leads its entry,
  its summary and its protocol paragraph with its findings (sensitivity and specificity; the standardized rate, rate ratio or SMR;
  the effective sample size and design effect), and their inputs have labels from the help pages.

## 5. Interface and accessibility (UI)

- [x] **UI-01** Workbench navigation: Home, Plan, Analyze, Find, Studies, Cite, with a grouped list inside each workbench (14 Oct 2026).
- [x] **UI-02** Task-first Home: search, quick links, task cards (29 Oct 2026).
- [x] **UI-03** Calculator pages with folded Export and curves; a short result pinned while inputs are edited (29 Oct 2026).
- [x] **UI-04** Phone layout: a bar of large tabs at the bottom, one drop-down for the calculator list, touch-sized controls (29 Oct 2026).
- [x] **UI-05** Dark mode; dark-mode contrast fixed (light boxes 1 Nov; buttons and success colour 4 Nov 2026).
- [x] **UI-06** Accessibility: axe-core scan (WCAG 2.0/2.1 A and AA) of every calculator and the other pages, light and dark, desktop and
  phone, at 0 violations; alt text on the plots (28 Oct - 4 Nov 2026).
- [x] **UI-07** Effect Size tab (ten converters), "Calculate this / Use this value" links from 30 calculator inputs, pre-filled from the
  calculator (1-4 Nov 2026).
- [x] **UI-08** The effect entered the way people know it (both means or the difference, OR / RR / RD, Cohen's f from means), absolute and
  relative precision with non-response in the precision calculators (1-2 Nov 2026).
- [x] **UI-09** "Advanced options" folded in the calculators that have optional settings (30 Oct, 4 Nov 2026).
- [x] **UI-10** A table comparing the three versions, on Home and the Cite tab, with the one in use marked (4 Nov 2026).
- [ ] **UI-11** A person's keyboard and screen-reader walk-through (a scan cannot judge reading order or whether names make sense).
- [x] **UI-12** Dark-mode plots (plots stay white); text-resize and reduced-motion checks. Done 16 Nov 2026: the power curves, the
  surveillance charts and the epidemic chart take their colours from one light / dark palette (`.plot_palette()`, every colour at
  least 3:1 against its background, tested) and redraw when the switch is used. Checked in a browser on one calculator page: with
  text at 200% nothing is clipped and the page does not scroll sideways; with reduced motion set, no animation runs.
- [ ] **UI-13** **[owner]** Phone: a layout pass on a real phone; **[optional]** a slimmer phone-only app. (The dark-mode switch is in
  the phone's bottom bar and tested, `test-phone_shell.R`; checked 16 Nov 2026.)
  2 Dec 2026: checked in phone-sized browser windows (360 and 390 px, light and dark, scripted; `test-phone_shell.R` at 360 px);
  a pass on a real phone is still the owner's. The slimmer phone-only app is not started.
- [x] **UI-14** **[optional]** Two-column layout on wide screens (inputs left, result right). Taken up by UI-23 (1 Dec 2026). Done 2 Dec
  2026: 53 of the 72 calculators; the other 19 keep one column by the plan's choice (listed in `docs/ui_teal_comparison.md`).
- [ ] **UI-15** Revisit with real usage: Home quick links and cards, the background loading order and the four start-up calculators.
- [x] **UI-16** A start-up screen for the browser build instead of Shinylive's spinner (`tools/pages/status_overlay.html`): what the app
  is and what is inside, the start-up progress, rotating feature tips, how to cite it, the author's papers (public ORCID record),
  workshops and other projects (public GitHub), a link to report a problem; light and dark, phone layout; it goes as soon as the app is on
  screen (7 Nov 2026). Conferences: none listed yet (a commented block in the file shows where to add them).
- [x] **UI-17** Finding a calculator, remapped (`docs/ui_remap_plan.md`, owner's decisions 24 and 27 Nov 2026), built 27-28 Nov 2026:
  the Plan sidebar in seven groups led by study design (Effect Sizes first); Browse and Studies use the same group names; a one-line
  description of each calculator on hover; a filter box over the sidebars (name or description, both workbenches); favourites (star)
  and the last five calculators at the top of the sidebars, also saved to a file when run from the R package on one's own computer;
  Home as the one start page with three doors (the "Find a calculator" top tab became a section of Home). Every calculator kept.
- [x] **UI-18** UI redesign (`docs/ui_teal_plan.md`, owner's plan of 1 Dec 2026), phase 0: baseline. Full suite green on
  branch `ui-teal`; reference screenshots of Home, Proportions, the 2x2 analysis, the guide and the phone view. Done 1 Dec 2026 (0 failures;
  screenshots in `docs/ui_teal_screens/before/`).
- [x] **UI-19** UI redesign phase 1: teal colour scheme, colours only (primary `#0e5a6a`, tint `#e6f1f3`, border `#a9cdd5`;
  info colour separated from primary; teal navbar, buttons and selected options; a lighter teal in dark mode; every new pair WCAG AA
  in `test-accessibility.R`). Owner decision: serif or system sans-serif body font, shown side by side first. Done 1 Dec
  2026: serif kept (owner); info became indigo `#475389`; axe clean light and dark; 0 test failures.
- [x] **UI-20** UI redesign phase 2: shell and wording. The browser banner with the R install code becomes one header line
  plus an "R package" link (dialog or Cite page), no banner on phones; a formal-wording pass (same meaning); one spelling convention
  (owner decision: Analyse or Analyze). Done 1 Dec 2026:
  "Analyze" (American) throughout the on-screen text; two titles renamed with saved favourites mapped; 0 test failures.
- [x] **UI-21** UI redesign phase 3: Home as "Select a task": one search field, four task tiles (study planning, analysis of
  existing data, outbreak and surveillance, field survey methods), a guide panel with one "Begin" button, "Saved work" (recent
  Studies, recent / favourite calculators, or "Most used" when there is no history), a footer of chips. Browse all, Glossary,
  Formulas & LaTeX and "Three versions" relocated, not deleted (owner decision: Help / More menu or a section lower on Home); every
  link of the old section cards kept. Done 1 Dec 2026: a Help menu in the navbar (owner); every old
  Home id kept; 0 test failures, axe clean.
- [x] **UI-22** UI redesign phase 4: the guide one question at a time, previous answers with "Edit", option cards (title,
  an example from practice, the resulting design), a classification-tree side panel (Grimes & Schulz 2002; collapsed on phones);
  first question unchanged; the non-design routes kept (owner decision: a "Type of task" step or the Home tiles); free text still
  pre-fills; `test-ui_wizard.R` and `test-ui_every_design.R` pass. Done 1 Dec 2026: a "Type of task"
  step (owner, a); the tree unchanged; 0 test failures (every-design included), axe clean. Examples only on the classifying
  questions so far.
- [x] **UI-23** UI redesign phase 5: shared two-column calculator layout (inputs left, sticky result card right with the
  arithmetic, a formal result sentence, Copy protocol text, Add to study, formula and reference); Export, curves and Advanced options
  kept; on phones a result bar above the bottom navigation. Proportions first, shown to the owner, then batches by sidebar group.
  Supersedes UI-14. Done 1 Dec 2026: pilot approved; 52 calculators converted; 0 test failures, axe clean.
  Open: label hints and statements beyond Proportions.
- [x] **UI-24** UI redesign phase 6 (highest risk): percentage inputs through a shared `pct_input()` converting only at the
  module boundary (`calc_*` still gets fractions); confidence level and margin as segmented controls; a "Did you mean 5%?" guard;
  cross-calculator links multiplied by 100 where they target a percent input, each tested; Studies, protocol text, .docx, CSV and
  JSON consistent, older Studies still open; equality tests against the old results (e.g. 385). Owner decision: alpha and power in
  percent too? Then the remaining modules in batches. Done 1 Dec 2026: owner said yes to alpha and power, unit in bold on every
  field; every calculator with proportion-type inputs converted (list and the coefficients kept as decimals in
  `docs/ui_teal_plan.md`); parity test: 2506 default results in 69 calculators unchanged, and every other radio / drop-down choice of the
  63 converted calculators (13439 numbers) unchanged.
- [x] **UI-25** UI redesign phase 7: an optional "Source of estimate" field under the anticipated proportion, carried into the
  protocol paragraph, the Studies entry and the .docx (the paragraph unchanged when empty). Done 2 Dec 2026: Proportions, every
  design (`source_estimate_input()`, `render_export_handlers(source_fn = )`); other calculators can take the same field later.
- [x] **UI-26** UI redesign phase 8: Proportions sensitivity table, 3 prevalences x 3 margins at the chosen confidence level,
  current cell highlighted, computed with the existing `calc_*` function; in addition to the curves. Done 2 Dec 2026 (precision
  design; the user's values take the place of the nearest defaults; relative precision has its own columns).
- [x] **UI-27** UI redesign phase 9: 2x2 analysis as a real 2x2 table (a / b / c / d, live totals and risks per 1,000),
  optional exposure / outcome labels, design as a segmented control, the principal measure by design (owner decision: case-control
  risk ratio shown as "not estimable"), a CI line with a mark at 1, a formal result sentence, a "Measures of impact" card, adequacy
  notes, display rounding on screen only (owner decision: 2 or 3 significant figures below 10); `test-calc_analyze_2x2.R` unchanged.
  Done 2 Dec 2026 (owner: "As not estimable, yes 2 to 3 figures": ratios 3 significant figures below 10, 2 from 10 up).
- [x] **UI-28** UI redesign phase 10: phones: the 2x2 grid keeps two columns at 360 px (tested), the sticky result bar, no
  install banner; `test-phone_shell.R` passes. Done 2 Dec 2026 (count fields wide enough for four digits at 360 px).
- [x] **UI-29** UI redesign phase 11: the phase 9 display rules in Mantel-Haenszel, Rates, Standardisation / SMR, Diagnostic
  test evaluation, Vaccine efficacy and Outbreak measures, one tool per commit. Done 2 Dec 2026 (attack rates and case fatality kept
  in percent; meta-analysis and the other tools not in the list unchanged).
- [x] **UI-30** UI redesign phase 12: full suite (smoke, every design, lazy, browser build, accessibility), Shinylive rebuild,
  a manual desktop and phone check in light and dark mode, NEWS, version 1.1.0, `CITATION.cff` / `inst/CITATION`, a new Zenodo
  version.
  2 Dec 2026: everything except the release is done (`docs/ui_teal_comparison.md`): the whole suite with the slow lane, 0
  failures; old and new results identical; no id lost; axe clean (324 scans); the manual checklist scripted, 55 of 55; the
  Shinylive build exported and booted in CI; version 1.1.0 with the Zenodo concept DOI. Done 3 Dec 2026: merged (PR #54), GitHub
  release v1.1.0 published by the owner, archived by Zenodo (version DOI 10.5281/zenodo.24798157), `date-released` 2026-12-03 and
  the version DOI in `CITATION.cff` (PR #56). The check on a real phone stays with the owner (UI-13, DIST-06).

## 6. The R package (PKG)

- [x] **PKG-01** Installable package `epidemiologysuite` (GPL-3), `run_app()`, every `calc_*()` exported with a help page, an example and
  every argument described (29 Oct 2026).
- [x] **PKG-02** `ss_find()`, the RStudio / Positron addin, `run_app(calculator = ...)` (29 Oct 2026).
- [x] **PKG-03** Common result class with `print()`; `ss_text()`, `ss_export()`, `ss_curve()` (30 Oct, 4 Nov 2026).
- [x] **PKG-04** Vignettes: getting started, sample sizes, analysis, and by topic (survival, trials, diagnostic accuracy, surveillance)
  (30 Oct, 5 Nov 2026).
- [x] **PKG-05** CRAN groundwork: ASCII-only source, fast examples, browser tests skipped on CRAN, `R CMD check --as-cran` clean apart from
  check-machine notes; version 1.0.0, `NEWS.md`, Zenodo DOI 10.5281/zenodo.23794230, ORCID in `DESCRIPTION` (30 Oct - 3 Nov 2026).
- [ ] **PKG-06** **[owner]** **[next]** Release on r-universe, then submit to CRAN: the steps are in `docs/release.md`.
  1.1.0 (released 3 Dec 2026, Zenodo 10.5281/zenodo.24798157) failed CRAN's automatic pre-tests on 4 Dec 2026 with one note on
  each platform (check time over 10 minutes on Windows; possibly misspelled words in DESCRIPTION). **1.1.1 is the resubmission**, built
  from `main` with the presize 0.3.14 test fix (PKG-07), and it passed the package workflow's `R CMD check --as-cran` on Ubuntu,
  Windows and macOS (7 Dec 2026). It was submitted: on 1 Jan 2027 CRAN's public queue lists it under `newbies` (dated 7 Dec 2026),
  where new packages wait for a person's review after the automatic checks. Left for the owner: answer the reviewers' e-mails. After
  acceptance, 1.1.2 with the corrections made since (the kappa sizes above all); if changes are asked for, they go into the
  resubmission. Release `v1.1.1` is not on GitHub yet, and r-universe (`docs/release.md`, section 3) is not set up yet.

- [x] **PKG-07** **[owner]** File the two upstream bug reports drafted in `docs/upstream_reports.md`: presize as an issue on its GitHub
  tracker, pmsampsize by e-mail to its maintainer (it has no tracker); both still unfixed on CRAN on 6 Nov 2026. Done by the owner (3 Dec 2026).
  7 Dec 2026: presize 0.3.14 fixes its bug (NEWS: conf.level now passed from prec_pos_lr / prec_neg_lr to prec_lr). The test that
  recorded the old behaviour failed in the package check against 0.3.14 (macOS, PR #60) and now checks both versions.
  pmsampsize: still 1.1.3 on CRAN on 7 Dec 2026, the version the report is about, so its bug (criterion 4 of `type = "c"`) is
  not fixed; look again when a new version appears.
- [ ] **PKG-08** **[optional]** Tell powerSurvEpi's maintainer that `powerConLogistic.con()` uses Lachin's information factor, which is too
  large for two or more cases per set (NEWS, 5 Nov 2026); Tang's 2009 comment (Stat Med 28:175-177) was not read and may say the same.
- [ ] **PKG-09** **[optional]** Split a computation-only core package from the app (CRAN).
- [x] **PKG-10** Name confirmed with `available::available("epidemiologysuite")`: valid, free on CRAN, Bioconductor and GitHub
  (owner, 6 Nov 2026).
- [x] **PKG-11** A GitHub Action for the tarball (`.github/workflows/package.yml`): `R CMD build` once, `R CMD check --as-cran` of that
  file on Linux (R release and devel), Windows and macOS, an informational Windows-on-ARM install, and the tarball attached to the
  release on a version tag; green on all four with the current CRAN versions, R-devel 4.7.0 "Status: OK" (6 Nov 2026).
- [ ] **PKG-12** **[optional]** Ask epiR's maintainer about 3.0.0's population attributable fraction interval for a single 2 x 2 table:
  it is built from the limits of the two risks' intervals, where 2.0.67 reported Jewell's (2004) interval (this app keeps Jewell's).
- [x] **PKG-14** Sample sizes that did not mean what the page said, reported by the owner from testing the examples (25 Dec 2026):
  Wilcoxon rank-sum (per group, called the total), crossover (SD of the differences, called within-subject), non-inferiority by
  odds ratio (margin of the wrong sign), Cochran-Armitage (one-sided, not said), repeated-measures ANOVA and Friedman (f without
  the correlation). All five confirmed by simulation and corrected, with four more of the same kind found by looking for them: the
  non-inferiority hazard ratio's default, and the one-sided alpha of the planned contrast, the case-cohort and the stratified
  log-rank designs. Simulations in `test-power_as_labelled.R`; NEWS "Corrections". All are in 1.1.1 as submitted to CRAN.
- [x] **PKG-15** The other hypothesis-test designs simulated the same way (26 Dec 2026; about 80 designs, each with one or a few sets
  of inputs, 300 to 4000 simulated studies each). Two more were wrong and are corrected: two independent correlations (a factor
  of 2 missing) and Jonckheere-Terpstra (Kendall's formula, no allowance for ties within a group). Hu-Mackey-Thomas is right only
  for a common baseline mean; the page now says so. A little under target, as known approximations: Cox with a continuous
  covariate (0.76 at a hazard ratio of 1.5 per SD), adjusted logistic (0.74 with a covariate correlated a little more than
  entered). Conservative: nested case-control with a large odds ratio (0.94 at 3.5), small exact designs, and matched
  case-control when the marginal odds ratio is given. Second round, 31 Dec 2026: the designs left out of the first (assurance, FDR
  microarray, SEM RMSEA, N-of-1 program, network and sequential meta-analysis, competing risks, cluster regression
  discontinuity, time-varying slope, interrupted time series, patients with several units, Holm) and about 30 designs again
  with **unequal groups**, which the first round had simulated 1:1. Three more were wrong and are corrected: the number of
  patients in the joint competing-risks test (right only for an accrual of 1), the N-of-1 program (the paper's effect is half
  the difference between treatments, which the page did not say) and the unmatched case-control study with more than one
  control per case (the ratio on the wrong group, as in `epiR::epi.sscc`; 70-87% power). With unequal groups the log-rank
  (Freedman), group-sequential binary and unpaired AUC sizes are further from the target; their pages say by how much. Not
  simulated: scaled bioequivalence (itself a simulation, compared with PowerTOST), two of the time-varying slope models, mixed
  network meta-analysis, and the designs whose own search is a simulation (GLMM, growth curve, RMST, Cochran's Q).
  Third round, 1 Jan 2027: 30 designs that give a size for a **precision** (interval width) rather than a power: proportions, means,
  rates, SD, risk, odds and rate ratios with 1:3 to 3:1 groups, sensitivity, specificity, PPV, likelihood ratios, ICC, alpha,
  Bland-Altman, concordance, stratified and cluster samples, capture-recapture, detection of disease. All give the width asked
  for and about 95% coverage except **Cohen's kappa**, which was sized for a 90% interval (as `presize::prec_kappa()` does) and is
  corrected. One mean with n below 30 falls short because its formula uses z, not t; the size for the t interval is now given too.
- [ ] **PKG-13** RStudio / Positron addins that do not block the console and bring results back into the script: start the app in
  the background (Viewer pane), open a calculator in the running app (`?open=<key>`), *Insert sample-size code* (a gadget that
  writes the `calc_*()` call), *Methods sentence for the selected call* (`ss_text()`), stop the app. Plan, milestones and the
  owner's decisions: [`docs/rstudio_addin_plan.md`](rstudio_addin_plan.md) (25 Dec 2026). Milestone 1 built 25 Dec 2026:
  `ss_app_start()` / `ss_app_stop()` (a separate R process, the Viewer pane), the `?open=<key>` link, *Find* opening in the running
  app, two new addins; start, reuse, link and stop checked in a browser. Milestone 2 built 25-26 Dec 2026: `ss_code()` and the
  *Insert sample-size code* addin, from a design-to-function map made from each page (`tools/ui-audit/design_calls.R`): 253 of
  269 designs, each design's code giving the page's numbers. Milestone 3 built 26 Dec 2026: `ss_methods()` and the *Methods sentence
  for the selected call* addin. Milestone 4 built 31 Dec 2026: *R code for this study* on the Studies tab. Open: the 16 designs left to the app (3 guidance or list pages give no result; 5 compute without an
  exported function; 8 change a function's result or need uploaded data); trying the addins inside RStudio and Positron (owner).

## 7. Versions, hosting and distribution (DIST)

- [x] **DIST-01** Documentation site (pkgdown) on GitHub Pages, with a page per calculator (17 Oct 2026).
- [x] **DIST-02** Browser build (Shinylive / WebAssembly) on GitHub Pages, with a start-up status panel (21-27 Oct 2026).
- [x] **DIST-03** Docker image with a CI smoke test (21 Oct 2026).
- [x] **DIST-04** Phone / server version on Posit Connect Cloud from the `connect` branch, checked in CI; phones and tablets redirected to
  it;
  a notice that inputs go to the server (28 Oct - 3 Nov 2026).
- [x] **DIST-05** Lazy loading of calculators; the browser build loads only what is opened (27 Oct, 1 Nov 2026).
- [ ] **DIST-06** **[owner]** Republish on Connect Cloud after each merge; try the redirect, Find, Effect Size, the links, the server
  notice and dark mode on a real phone (Android and iPhone / Safari).
- [ ] **DIST-07** **[owner]** Long-term hosting: check the Connect Cloud free-plan limits (apps, active hours, memory, idle sleep); decide
  whether a paid plan or the Docker image elsewhere is needed.
- [ ] **DIST-08** **[owner]** After the repository rename: check the Pages address; rename `EPIDEMIOLOGICASUITE_OPEN` to
  `EPIDEMIOLOGYSUITE_OPEN` on Connect if it was set there.
- [ ] **DIST-09** Browser build: about 64 MB on first visit; trim it and measure first load and memory on a real phone connection (desktop,
  3 Nov 2026: 38.9 s until Home is usable; `tools/ui-audit/live_timing.js`). The offline / Android route waits on that measurement.
- [x] **DIST-10** Park the `shinylive-spike` workflow (`if: false`) or move it to a weekly schedule. Done 16 Nov 2026: it now also
  runs every Monday; it is not parked and keeps running on changes to `tools/pages/` and `tools/webr-spike/`, because it is the check
  that the exported browser build boots and its start-up screen goes away.
- [ ] **DIST-11** Documentation site: look at it once (navigation, search, MathJax); custom domain; "Try it online" links; a link from each
  calculator page to the app.
- [ ] **DIST-12** Docker: first publish to GHCR, image size, an arm64 build.
- [ ] **DIST-13** Multi-user scaling: more background workers or replicas (ShinyProxy); check each worker's memory on the chosen host first.
- [ ] **DIST-14** HTTPS and a domain; then the installable web app (PWA), the Android wrapper (TWA), iOS via the PWA, a desktop wrapper.
- [ ] **DIST-15** **[optional]** Test a real shinyapps.io deploy, if still wanted.
- [ ] **DIST-16** **[owner]** **[next]** Turn GitHub Pages back on: Settings > Pages > Source: "GitHub Actions". The repository has no
  Pages site (7 Dec 2026), so the docs workflow's deploy step fails on every push to `main` ("Failed to create deployment (status:
  404) ... Ensure GitHub Pages has been enabled"), and each one sends a failure e-mail; the site and the browser build still build.
  It last deployed on 3 Dec 2026. Then check the Pages address (DIST-08).
- [ ] **DIST-17** **[optional]** Recheck the system-library step in the docs workflow: it installs udunits2, GDAL, GEOS and PROJ
  itself because pak found no system requirements and `units.so` could not load (7 Dec 2026). Remove the step if a later
  `setup-r-dependencies` finds them again.

## 8. Engineering and quality (ENG)

- [x] **ENG-01** CI on GitHub Actions (unit tests, browser tests, site, Docker, browser bundle, Connect bundle); `renv.lock` (Sep-Oct 2026).
- [x] **ENG-02** Every formula traced to a source and checked numerically against a published example, a package or a simulation; the tests
  hold the values (ongoing rule).
- [x] **ENG-03** Browser tests with `shinytest2`, split by area; every design of every module in the weekly slow lane (Oct - 4 Nov 2026).
- [x] **ENG-04** Background computation with `mirai` and `shiny::ExtendedTask` for the Monte Carlo calculators; result cache `memo_calc()`
  (30-31 Oct 2026).
- [x] **ENG-05** Runtime dependencies reduced to shiny, bslib, promises, clinfun, mvtnorm, lme4 and survival (`mirai`, suggested, for
  background computation on a server); the removed packages kept as test references (17 Oct - 4 Nov 2026).
- [x] **ENG-06** UI audit tools: `tools/ui-audit/audit.R`, `a11y.R`, `contrast.R`, `live_timing.js`.
- [x] **ENG-09** Project documents reorganised: SDD, this checklist (the only place status is kept), PENDING generated from it and
  tested, NEWS; the old roadmap, plan, to-do list and checklists archived (6 Nov 2026).
- [x] **ENG-11** Verification record on every calculator: a table on each Reference tab with one or two checks of the answer
  against a published worked example, a reference R package, a simulation or a hand calculation, labelled by type
  (`R/content_verification.R`, `verification_ui()`). A fixed record, not recomputed in the app; `test-verification_records.R`
  re-runs 77 of the 96 recorded values and checks every calculator has a row. Found and fixed one wrong worked example
  (capture-recapture: +/-10% needs 776, not 474) (1 Dec 2026).
- [x] **ENG-07** Re-snapshot `renv.lock` when convenient (it lists packages removed from the runtime and not the test-only ones).
  Done 4 Dec 2026: snapshot of DESCRIPTION's Imports and Suggests (shinytest2 and mirai stay installed by the workflow): 228
  packages (was 180); 48 added (DescTools, gsDesign, metafor, surveillance, sampling, spc, swCRTdesign, cocor, chromote and their
  dependencies, whose tests CI skipped), pacman, rematch2 and remotes removed; no version lowered (each package keeps the newer of
  the locked and the installed version; 19 moved up, e.g. shiny 1.15.0, testthat 3.3.2; gtable 0.3.6 for gt's `as.gtable`). Still
  R 4.3.3 (ENG-10). The tests workflow restores it with renv's install-time load test off (`RENV_INSTALL_TEST_LOAD`: renv links
  cached packages before it builds the others, so a binary can be load-tested before a dependency is built). CI, run 47420057430:
  0 failures, 15884 passed, 107 skipped (was 15685 passed, 120 skipped).
- [x] **ENG-08** The sandbox's `R CMD check` ends with a locale warning and a clock note that are not the package's; confirm on a normal
  machine or in CI. Confirmed 4 Dec 2026: the package workflow's `R CMD check` on Ubuntu (R release and R-devel) and Windows
  (run 47202751594, 3 Dec 2026) ends "Status: OK", with "checking for future file timestamps ... OK" and no locale warning.
- [x] **ENG-10** Bring `renv.lock` up to the current CRAN versions. Done 25 Dec 2026: the lock could not move on R 4.3.3 (the
  current Matrix and MASS, which lme4 2.x needs, require R 4.4 or later), so a new workflow (`renv-lock`, by hand from the Actions
  tab) installs the current Imports and Suggests on the R release, runs the suite, saves the lockfile, then restores it as the
  tests workflow does and runs the suite again. The lock is now R 4.6.2 with 249 packages (lme4 2.1-0, Matrix 1.7-8, mvtnorm 1.5-0,
  epiR 3.0.3, officer 0.7.9, shiny 1.16.1, testthat 3.3.2); restored from it: 0 failures, 19134 passed, 112 skipped. shinytest2
  (0.6.0) and mirai are in the lock, so the tests workflow no longer installs them separately. `clusterPower`, archived on CRAN in
  2023, is no longer in Suggests (its cross-checks skip when it is not installed). Still on older versions: the Docker image
  (R 4.4.3; Connect and the browser build do not use the lock).
- [x] **ENG-12** The weekly slow-lane test run on `main` failed every Monday (9, 16 and 23 Nov 2026; 9 failures): the UI test
  files share one app, and `test-ui_every_design.R` left every calculator on its last design for the files after it. It now uses
  its own app; slow run on the branch: 0 failures, 13319 passed; Monday 7 Dec on `main`: passed. The docs and docker workflows no
  longer run on every push to a work branch, only on pull requests and `main`, to cut failure e-mails (PR #59, 5 Dec 2026).
- [x] **ENG-13** Fewer automatic GitHub Actions runs (7 Dec 2026). Automatic: tests on pull requests (no longer on every push as
  well); docs on `main` (it publishes the site); connect-bundle on `main` when the app's code changes (it feeds the phone
  version); package and docker on a version tag. By hand only (Actions tab, "Run workflow"): package, docker, the full suite with
  the slow tests (the weekly Monday run is off; run it before a release), shinylive-spike (no longer weekly; the docs workflow
  boots the browser build on every push to `main`) and memory-spike.

## 9. Sources not yet read (SRC)

Formulas behind these were checked numerically (against a package or a published example) but the paper itself was not read; the app's
help text says so.

- [ ] **SRC-01** **[blocked]** Rothman & Boice 1979, Greenland & Robins 1985, Newcombe 1998, Miettinen & Nurminen 1985, Mee 1984, Koopman
  1984, Orenstein 1985, Lachin 1981, Rouder et al. 2009, Matts & Lachin 1988, Lachin & Foulkes 1986, Hotelling 1953, and the others named in the
  archived ROADMAP. *Unblock:* paper access.
- [ ] **SRC-02** **[blocked]** Kish 1965 (design effect); Killip et al. 2004 and Chinn 2000 in full (only the abstracts were read).
- [x] **SRC-03** A source for "design effect 1.5 or 2 when nothing is known" (the owner's wording). Found 16 Nov 2026 (PubMed,
  abstracts read): Kaiser et al. 2006 (Disasters 30:199-211) reviewed nine cluster surveys in emergencies and recommend assuming 1.5
  for acute malnutrition in children and 2 or less for crude mortality; Hulland et al. 2021 (PLoS One 16:e0254031) suggest 1.4-1.8
  with about 20 per cluster and 1.2-1.4 with about 10 for anaemia. Cited in the cluster calculator's help and the glossary, with
  the caveat that these are nutrition and mortality surveys. Henderson & Sundaresan 1982 (the EPI 30 x 7 design's assumed design
  effect of 2) is a scanned article without text; not read, not cited.
- [ ] **SRC-04** Regidor et al. 1993 (epiR's source for the Byar SMR interval) could not be found; not cited.
- [ ] **SRC-05** **[blocked]** Tang Y. Comments on Lachin (2008). Stat Med 2009;28:175-177, and the author's reply.
- [x] **SRC-06** Sources for the design-card claims (FIND-21), checked in PubMed 6-7 Nov 2026 (list in `R/design_cards.R`): the 23
  reporting guidelines resolve to their statements (CONSORT 2025 replaces 2010 for parallel trials); factorial interaction needs four
  times the sample size: confirmed in the full text of Montgomery, Peters & Little 2003 (not yet shown: no factorial end point);
  prevalence ratio when the outcome is common (Zhang & Yu 1998; Barros & Hirakata 2003); p < 5e-8 (Pe'er et al. 2008); corrected covered
  area (Pieper et al. 2014); Jadad's algorithm (1997). Contradicted by their sources and corrected: F > 10 for Mendelian randomisation
  (Burgess & Thompson 2011: misleading) and 8-12 time points for an interrupted time series (Bernal, Cummins & Gasparrini 2017: no fixed
  minimum).
- [ ] **SRC-07** **[blocked]** Two card statements stay marked as suggestions: a crossover washout of more than five half-lives and a
  non-inferiority margin preserving at least half the control effect; both come from regulatory guidance (bioequivalence; FDA 2016
  non-inferiority) that is not in PubMed and was not read. *Unblock:* reading the guidance documents.

## 10. Bigger workbenches and extensions (WB)

Scope decision D1 (`SDD.md`, section 17): calculators from summary data only; raw data goes to a later full (server) app.

- [x] **WB-01** Evidence synthesis from study summaries (fixed / random effects, forest plot), base R, checked against `metafor`.
  Built 16 Nov 2026 (`R/calc_analyze_meta.R`, Analyze > Meta-Analysis): studies typed one per line (estimate with its confidence
  interval or standard error), ratios pooled on the log scale; fixed-effect and DerSimonian-Laird random-effects estimates, Q,
  I-squared, tau-squared, weights and a forest plot. Equal to `metafor::rma()` (5.2.1; `FE` and `DL`) on the BCG trials and on other
  data. Review read for the estimator: Veroniki et al. 2016; the original DerSimonian & Laird 1986 and Higgins & Thompson 2002
  papers were not read. Not covered: pooling from raw counts, REML / Paule-Mandel, Hartung-Knapp, prediction intervals, subgroups,
  meta-regression, funnel plots.
- [x] **WB-02** Teaching mode: interactive power curves, sampling-distribution and CI-coverage demos. Built 11 Dec 2026 as the
  Teaching Demos page (`calc_teach_sampling()`, `calc_teach_coverage()`, `calc_teach_power()`): repeated samples from a
  normal, skewed, uniform or 0/1 population; 100 confidence intervals with the exact coverage by the binomial sum; two-arm
  trials simulated against `power.t.test()`. Tested in `test-calc_teaching.R`.
- [x] **WB-03** **[optional]** Survey extras: raking, weight trimming and an AAPOR response-rate table. Built 10 Dec 2026:
  `calc_survey_rake()` (equal to survey::rake() and trimWeights()) and `calc_survey_response_rates()` (RR1-RR6, COOP1-4,
  REF1-3, CON1-3), two designs of the Survey Weights page.
- [x] **WB-12** **[optional]** Survey extras, open half of WB-03: variance estimation for the selected design and two-stage selection
  inside clusters. Built 10 Dec 2026: `calc_survey_estimate()` (a mean or proportion with its Taylor-linearization standard error
  from weights, strata, clusters and an optional fpc; equal to survey::svymean() / svyciprop(method = "logit") to 1e-10), a design
  of the Survey Weights page; `calc_survey_select_two_stage()` (PPS clusters, then a simple random sample of the listed units in
  each, with weights), a design of the Survey Sample Selection page.
- [x] **WB-04** **[optional]** Surveillance extras: two-sided CUSUM and a false-alarm-rate calculator. Built 10 Dec 2026: the two-sided CUSUM (`calc_surveillance_cusum(sided = "two")`) and a CUSUM
  run-length calculator (`calc_cusum_arl()`, a design of Aberration Detection): false-alarm rate, detection delay and the threshold
  for a target in-control run length; equal to spc::xcusum.arl() / xcusum.crit() and surveillance::arlCusum().
- [x] **WB-10** **[optional]** Surveillance extras, open half of WB-04: seasonal / day-of-week baselines (Farrington-type or regression).
  Built 10 Dec 2026: `calc_surveillance_farrington()`, a design of Aberration Detection -- the Farrington et al. (1996) algorithm
  (same weeks of past years, quasi-Poisson with trend, down-weighting of past outbreaks, 2/3-power limits); limits, trend
  decisions and alarms equal surveillance::algo.farrington() (1.27.0) on its data and on simulated weekly and monthly series.
- [x] **WB-14** **[optional]** Surveillance extras, open half of WB-10: the improved Farrington algorithm (Noufaily et al. 2013,
  negative-binomial limits) and day-of-week baselines for daily data. Built 10 Dec 2026 (the improved half):
  `calc_surveillance_farrington(method = "improved")`, a choice on the Farrington design; equal to
  surveillance::farringtonFlexible() with the improvements (noPeriods 10, pastWeeksNotIncluded 26, weightsThreshold 2.58,
  pThresholdTrend 1, nbPlugin).
- [x] **WB-16** **[optional]** Surveillance extras, open half of WB-14: day-of-week baselines for daily counts (a regression with
  day-of-week and seasonal terms). Built 11 Dec 2026: `calc_surveillance_farrington(day_of_week = TRUE)`, a choice on the
  Farrington design for daily counts with the improved method -- a 7-level weekday factor added to the quasi-Poisson model with
  the seasonal factor; equal to glm(y ~ season + weekday) on the same baseline, and without it still equal to
  farringtonFlexible() on daily counts; in simulations a weekend rise is found (76% of outbreak days) that the model without
  the factor misses (Noufaily et al. 2019, doi:10.1093/bioinformatics/bty997).
- [x] **WB-05** **[optional]** Model extras: waning immunity, births and deaths (endemic SIRS). Built 10 Dec 2026: `calc_endemic_model()`,
  a design of the epidemic-model page -- equilibrium, infections a year, mean age at infection, the newborn share to immunize,
  the cycle period (Jacobian), and a simulation equal to deSolve::ode().
- [x] **WB-11** **[optional]** Model extras, open half of WB-05: vaccination during an epidemic (campaigns, a time-varying coverage)
  and age structure. Built 10 Dec 2026 (the campaign half): `calc_epidemic_campaign()`, a design of Epidemic Models -- an SIR /
  SEIR epidemic with doses a day from a start day or a case trigger plus a delay, up to a coverage cap, doses to people not ill
  (wasted on the latent and recovered), all-or-nothing efficacy; with and without the campaign; equal to deSolve::ode().
- [x] **WB-15** **[optional]** Model extras, open half of WB-11: age structure (contact matrices) and a delay from dose to
  protection. Built 11 Dec 2026 (the age-structure half):
  `calc_epidemic_age()`, a design of Epidemic Models -- a multi-group SIR / SEIR with a contact matrix (made reciprocal by
  default), relative susceptibility and vaccination coverage by group; R0 and the effective R from the next-generation matrix
  (Diekmann, Heesterbeek & Metz 1990), the final size by group from the multi-group final-size equations and the simulation;
  equal to deSolve::ode() by group and to the one-group model under proportionate mixing. The delay from dose to protection
  is now WB-18.
- [x] **WB-18** **[optional]** Model extras, open half of WB-15: a delay from dose to protection (campaign and age-group models).
  Built 11 Dec 2026 on the campaign model: `calc_epidemic_campaign(protection_delay, delay_stages)` -- dosed people wait,
  still susceptible, for an Erlang-distributed delay (1 stage: exponential; 10: close to fixed) before protection; reports
  the people infected while waiting; equal to deSolve::ode() with the stages. (The age-group model vaccinates before the
  epidemic, where a delay does not apply.)
- [x] **WB-06** **[optional]** Planning: minimization / covariate-adaptive allocation, cluster- and stepped-wedge randomization lists. Built
  10 Dec 2026: three designs of the Randomization List page -- minimization (`calc_randomization_minimization()`, Pocock-Simon range
  or variance rule with probability p; every deterministic choice equals Minirand::Minirand()), cluster allocation within strata and
  stepped-wedge sequences (`calc_randomization_clusters()`, checked by property tests).
- [x] **WB-13** **[optional]** Planning extras, open half of WB-06: a downloadable protocol section (partly covered by Studies), and
  constrained / covariate-balanced cluster randomization. Built 11 Dec 2026 (the constrained
  half): `calc_randomization_constrained()`, a design of the Randomization List page -- covariate-constrained randomization of
  clusters to two arms (Moulton 2004; Raab & Butcher 2001; Li et al. 2016): every allocation (or 50,000 random draws) scored by
  the l2 or l1 balance score of the standardized covariates, the best share kept and one chosen at random, with the pairs of
  clusters that threaten validity; equal to cvcrand::cvrall() (the chosen allocation, scores, cutoff, number kept and validity
  counts on the Dickinson et al. 2015 counties). The protocol-section half is now WB-17.
- [x] **WB-17** **[optional]** Planning extras, open half of WB-13: a downloadable protocol section (sample size, randomization
  and analysis paragraphs together; partly covered by Studies). Built 11 Dec 2026: "Protocol text (.docx)" on the Studies page
  (`study_protocol_docx()`) -- the methods paragraphs of a study's results under Sample size, Sampling, Randomization and
  Statistical analysis, sources numbered, a bracketed placeholder where a heading has no result. An analysis paragraph written
  from the planned design is WB-19.
- [x] **WB-19** **[optional]** Protocol text, open part of WB-17: a planned-analysis paragraph written from each sample-size
  design (the test or model the calculation assumes), in place of the placeholder. Built 31 Dec 2026: one sentence for each of
  the 125 hypothesis-test functions (`R/content_planned_analysis.R`), with the direction and the significance level of the result,
  then a bracketed note of what is left to state.
- [x] **WB-07** **[optional]** Analyze: exact (conditional) intervals for the stratified rate ratio. Built 10 Dec 2026: the conditional
  MLE, exact and mid-P limits and the exact test (Martin & Austin 1996), on the stratified-rates design; one stratum equals
  binom.test(), the estimate equals stratified Poisson regression, tails equal brute-force enumeration.
- [ ] **WB-08** **[blocked]** Analyze: Ury-Wiggins (1985) SMR limits (epiR's own comment says its reference code was wrong). *Unblock:*
  paper
  access.
- [ ] **WB-09** Later, outside the browser app (D1): the raw-data workbench (upload, Table 1, adjusted estimates, Kaplan-Meier, adjusted
  vaccine efficacy), line lists, epidemic curves, R0 / Rt; merged with the owner's `Easy_analysis` application; needs a data-privacy
  policy first.
