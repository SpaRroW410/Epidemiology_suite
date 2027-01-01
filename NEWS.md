# epidemiologysuite (development version)

## New calculators and designs

* **Cluster Trial Plan** (Plan > Trials and Experiments, `calc_crt_plan()`, `calc_crt_plan_allocate()`): the Survey Sampling Plan's
  step-by-step page for a two-arm cluster randomized trial. Step 1, the sample size if individuals were randomized (two proportions
  or two means); step 2, the design effect for the people analyzed per cluster, the ICC and the variation in cluster size; step 3,
  the clusters per arm (as on the Cluster Randomized Trial page), the clusters to randomize and the people to recruit in each
  when some drop out, and, given the clusters that could take part, whether they are enough or which cluster size would be; step
  4, the randomization of your list of clusters (balanced within strata, or constrained on the numbers given for each cluster),
  after drawing the clusters needed at random when the list has more; step 5, how participants are found and consent is sought.
  A methods paragraph follows each step. In the example, 30 schools per arm analyzed gave power 0.81 in simulated trials.

* **"Use a sample size worked out here"** on Attrition and Non-response, Subgroup / Interaction Testing and the base sample size
  of Cluster / Design Effect: the link lists the sample sizes of your recent calculations and your studies, and the one chosen goes
  into the field, so a chain such as Proportions, then the design effect, then non-response needs no retyping. Opening the list
  does not count as a calculation of its own.

* **Phase I Dose-Finding** (Plan > Trials and Experiments), for the maximum tolerated dose: the number of patients for a trial with the
  continual reassessment method (`calc_dose_finding_n()`, Cheung 2013), how often a given design picks the right dose, how many
  patients it treats at each dose and how many have a toxicity (`calc_dose_finding_crm()`, by simulation), and the same for the 3+3
  design, with the number of patients it takes (`calc_dose_finding_3plus3()`, exact). Checked against the package `dfcrm`. The study
  design guide now leads here; before, it said the design was not built.

* **Several active arms against one control, yes/no outcome** (Multiplicity Adjustment, `calc_multiplicity_dunnett_prop()`):
  Dunnett's correction for proportions, with a different percentage in each arm if wanted, any size of the control arm, and power
  for each comparison, at least one or all of them. Worked out from the joint normal distribution of the observed proportions and
  checked by simulating trials. The study design guide now leads here instead of to a Bonferroni-adjusted two-group comparison.

* **Weighted kappa between two raters** (Agreement / Reliability, `calc_kappa_weighted()`): the number of subjects for a
  confidence interval of a given width around a quadratic- or linear-weighted (or unweighted) kappa, or for a one-sided test
  that kappa exceeds a lower value, from the expected share of each category and kappa or from a full expected table
  (Vanbelle, Engelhart & Blix 2024; Fleiss, Cohen & Everitt 1969). Each n is checked by simulating studies of that size; for
  the test, the n that reaches the power by simulation is given too.

* **Save and reopen a survey sampling plan**: "Save this plan" downloads the page's settings as a small CSV file; "Open a saved
  plan" puts them back, strata, cluster list, seed and the clusters chosen by hand included, so the same plan, clusters and
  methods paragraph come back.

* **More kinds of study for EVSI from PSA draws** (`calc_evsi_psa()`, Value of Information page): a two-arm trial of a
  continuous outcome, one group whose outcome SD is also uncertain, time to an event with exponential survival and a fixed
  follow-up (one group, or a two-arm trial on the log hazard ratio), and gamma-distributed costs. Each agrees with `voi::evsi()`
  run with a matching data-generating function on the same draws. `voi`, which the tests use as a reference, is added to
  Suggests (`clusterPower`, archived on CRAN in 2023, is not: its cross-checks skip when it is not installed).

* **Every stratum's clusters in one step** (Survey Sampling Plan, `calc_survey_plan_clusters_strata()`): head each stratum's
  clusters in the step 4 list with a line such as [Urban] and choose "every stratum at once" in step 3b; each stratum's clusters
  are selected from its own part of the list with its own seed, in one table with a stratum column, and the methods paragraph
  gives each stratum's selection. With one stratum picked, step 4 now uses that stratum's part of the list.

* **Teaching Demos** (new page "Teaching Demos (Sampling, CIs, Power)"; `calc_teach_sampling()`, `calc_teach_coverage()`,
  `calc_teach_power()`): the sampling distribution of a mean or proportion drawn from a normal, skewed, uniform or 0/1
  population, with its standard error; 100 confidence intervals for a mean (t or z) or a proportion (Wald, Wilson,
  Agresti-Coull, exact) with the share that miss and the exact coverage; and simulated two-arm trials compared with the power
  formula. Each demo is reproducible from its seed.

* **Protocol text from a study** (Studies page, "Protocol text (.docx)"): the methods paragraphs of the study's results gathered
  under Sample size, Sampling, Randomization and Statistical analysis, with the sources numbered, ready to edit into a protocol.

* **Strata in the Survey Sampling Plan** (`calc_survey_plan_strata()`, optional step 3b): a plan for each stratum (urban and
  rural, districts) with the precision asked for, the totals, and the precision of the estimate for the whole population with
  the strata weighted by their population shares (checked by simulation). Step 4 selects the clusters of one stratum at a time,
  and the methods paragraph describes the stratified design.

* **EVSI and the best study size from your PSA draws** (Value of Information page, `calc_evsi_psa()`): for a proposed
  two-arm trial or one-group study informing some parameters of any decision model, the expected value of sample information
  at each size tried, by regression on simulated study results (Strong et al. 2015), and the expected net benefit of
  sampling with the best size. Close to the exact beta-binomial and normal EVSI, and to `voi::evsi()` on the same trials.

* **EVPI and EVPPI from your PSA draws** (Value of Information page, `calc_evppi_psa()`): paste the draws of a probabilistic
  sensitivity analysis of any decision model (the parameters and each option's net benefit) and get the EVPI and the value
  of learning each parameter, or a group of parameters together, by non-parametric regression (Strong, Oakley & Brennan 2014)
  or by sorting into blocks (Strong & Oakley 2013). Agrees with `voi::evppi()`: identical for the sorting method, within
  about 1% of its GAM regression. A built-in example (a non-linear model with an odds ratio, QALYs and cost) shows the use.

* **Epidemic with age groups and a contact matrix** (Epidemic Models page, `calc_epidemic_age()`): groups that differ in size,
  in whom they meet, in susceptibility and in vaccination coverage. R0 and the effective R come from the next-generation
  matrix, the final size by group from the multi-group final-size equations (equal to the simulation and to `deSolve::ode()`);
  compare which group the same doses protect most.

* **Vaccination campaign during an epidemic** (Epidemic Models page, `calc_epidemic_campaign()`): an SIR / SEIR epidemic with
  doses given from a start day, or a set delay after a number of infections (reactive vaccination), up to a coverage cap:
  infections averted, doses per infection averted, doses wasted on people already infected, and the shift of the peak.
  Equal to an independent `deSolve::ode()` solution. A delay from dose to protection (`protection_delay`, exponential or
  close to fixed) shows the people infected after their dose but before it protects.

* **Seasonal outbreak detection: the Farrington algorithm** (Aberration Detection page, `calc_surveillance_farrington()`):
  each week (or month) is compared with the same time of year in the past years, with a quasi-Poisson baseline, an optional
  trend and down-weighting of past outbreaks. The limits, trend decisions and signals equal `surveillance::algo.farrington()`.
  `method = "improved"` is the Noufaily et al. (2013) version (whole past years with a seasonal factor, the last 26 weeks
  left out, negative-binomial limits), equal to `surveillance::farringtonFlexible()`. For daily counts, `day_of_week = TRUE`
  adds a weekday factor to the improved model, so each day is compared with the usual level for its own weekday (a weekend
  rise that a single daily level misses is found).

* **Survey estimates with their standard error, and two-stage selection**: `calc_survey_estimate()` (Survey Weights page)
  gives a mean or proportion from respondent data with its design-based standard error (Taylor linearization with weights,
  strata, clusters and an optional finite population correction), the t or logit confidence interval and the design effect,
  equal to `survey::svymean()` and `svyciprop()`. `calc_survey_select_two_stage()` (Survey Sample Selection page) selects
  clusters by PPS and then a random sample of the units listed in each, with every unit's weight.

* **Constrained (covariate-balanced) randomization of clusters** (Randomization List page,
  `calc_randomization_constrained()`): with few clusters, every possible allocation to two arms is scored for balance on the
  clusters' covariates (numbers or categories), the best-balanced share is kept and one of them is chosen at random; the pairs
  of clusters always together or apart are flagged. Equal to `cvcrand::cvrall()`.

* **Minimization, cluster and stepped-wedge randomization** (Randomization List page): `calc_randomization_minimization()`
  allocates participants in enrolment order by the Pocock-Simon rule (range or variance, probability p of the minimizing arm,
  factor weights; equal to `Minirand::Minirand()`), and `calc_randomization_clusters()` allocates clusters to arms within strata
  or to the sequences of a stepped-wedge trial, with the schedule. Both are reproducible from a seed and write a methods paragraph.

* **Raking with trimming and AAPOR response rates** (Survey Weights page): `calc_survey_rake()` rakes respondent weights to
  the population totals of two variables and optionally trims them (equal to `survey::rake()` and `trimWeights()`);
  `calc_survey_response_rates()` gives AAPOR's RR1-RR6, cooperation, refusal and contact rates from case dispositions.

* **Endemic infection model** (Epidemic Models page, `calc_endemic_model()`): an SIR / SIRS model with births, deaths, waning
  immunity and vaccination of newborns -- the endemic equilibrium, infections a year, mean age at infection, the share of
  newborns to immunize for elimination and the period of the epidemic cycles; the simulation equals `deSolve::ode()`.

* **CUSUM run lengths and a two-sided CUSUM** (Aberration Detection page): `calc_cusum_arl()` gives the false-alarm rate
  (in-control average run length) and the detection delay of a normal or Poisson CUSUM, or the threshold h for a target
  in-control run length (equal to `spc::xcusum.arl()` / `xcusum.crit()` and `surveillance::arlCusum()`);
  `calc_surveillance_cusum(sided = "two")` also watches for falls.

* **Two non-overlapping correlations: Silver and Raghunathan tests** (`calc_correlation_two_nonoverlap(test = )`, a choice
  on the Correlation page): the sample size for the test to be used in the analysis -- Steiger (1980), Silver, Hittner & May
  (2004) or Raghunathan, Rosenthal & Rubin (1996) -- with the statistic's spread under the planned correlations. Equal to
  cocor's statistics; checked by simulation.

* **Exact rate ratio across strata** (Analyze rates, stratified design; `calc_analyze_rate_stratified()` gains
  `exact_rate_ratio` and its exact and mid-P limits and tests): the conditional maximum-likelihood rate ratio with exact
  limits from the convolution of the stratum binomials (Martin & Austin 1996), for small counts where the Mantel-Haenszel
  Wald interval is unreliable.

* **EVPPI for the effect and the cost** (Value of Information page, `calc_evppi_normal()`): what learning the incremental
  effect, or the incremental cost, exactly would be worth when the two are uncertain and correlated, for a net benefit
  that is linear in them (Ades, Lu & Claxton 2004). Exact; checked against `voi::evppi()` and numerical integration.

* **MANOVA for k groups of unequal size** (`calc_manova_k_groups(allocation =)`, a field on the MANOVA page): relative group
  sizes; exact for one outcome (unequal-n ANOVA) and two groups (Hotelling's T-squared).

* **Several endpoints with Hochberg or a fixed sequence** (Multiplicity page, `calc_multiplicity_holm(procedure =)`):
  Hochberg's step-up procedure and the fixed-sequence (hierarchical) procedure beside Holm's step-down, on the same simulated
  t-tests; checked against closed forms for uncorrelated endpoints.

* **Multinomial logistic regression** (Logistic Regression page, `calc_multinomial_logistic()`): sample size to show that one
  predictor (two groups, or a measurement per SD) changes the mix of an outcome with three or more unordered categories,
  from the expected likelihood-ratio noncentrality (Self, Mauritsen & Ohara 1992; Shieh 2000). Checked against
  `nnet::multinom()` fitted to expected counts and by simulation. The design guide offers it among the regression designs.

* **MMRM with any correlation and missing-data pattern** (Longitudinal / MMRM, `calc_mmrm_patterns()`): the two-arm MMRM
  comparison (at the last visit, or averaged over the follow-up visits) with an unstructured, compound-symmetry, AR(1) or Toeplitz
  correlation, an SD that may change over visits, and missing data given as dropout per arm or as any patterns of missed visits
  with their shares. Shows how much the missing data inflate the variance. Equals `longpower::power.mmrm()` for dropout; checked
  by simulation with `nlme::gls()` for intermittent patterns. `mmrm_correlation()` builds the usual correlation matrices. A
  small-sample option (`test = "t"`) uses a t test with N - 2 degrees of freedom, exact for complete data.

* **Multilevel models with dropout** (Multilevel / Hierarchical Model, `calc_multilevel_two_level()` and
  `calc_multilevel_three_level()`, new arguments `dropout`, `dropout_b`, `icc_pre_subject`, `cor_subject`): subjects or clusters
  per arm when participants leave before the end, from the cumulative dropout at each occasion or a Weibull curve
  (`multilevel_dropout_weibull()`). Two levels equal powerlmm's matrix calculation to 8 digits; three levels within 1%.
  Three-level designs also take clusters of unequal size (`n2` as the sizes, with `icc_pre_cluster` and `cor_cluster`),
  equal to powerlmm's `unequal_clusters()` to eight digits, and show how many clusters equal sizes would need.

* **Blinded sample-size re-estimation** (Group Sequential Design page, `calc_blinded_ssr()`): a two-arm trial with a continuous
  outcome re-estimates the SD after an internal pilot, without unblinding, and recalculates its sample size (Kieser & Friede
  2003). For a true SD that differs from the planning one, gives the exact distribution of the final sample size and the simulated
  power and type I error rate, beside what a fixed design would have achieved. Agrees with the R package blindrecalc. The design
  guide offers it among the interim-analysis designs. It also takes a non-inferiority margin (Friede & Kieser 2003) and a binary
  outcome (`calc_blinded_ssr_binary()`, Friede & Kieser 2004): the overall event rate is re-estimated blindly, and power, type I
  error rate and the final size distribution are computed exactly by enumeration, equal to blindrecalc's to eight digits.

* **Futility boundaries for Lan-DeMets designs with any number of looks** (`calc_lan_demets_k(futility = "OF" | "Pocock")`):
  non-binding futility boundaries from spending beta, with the maximum sample size inflated so that power holds, and the expected
  sample size with and without an effect. Equal to gsDesign (test.type = 4) to six digits.

* **One-way MANOVA for three or more groups** (MANOVA page, `calc_manova_k_groups()`): subjects per group for the overall test
  that k groups share the same mean vector, from the expected means and the outcomes' SDs and correlation, with Pillai's trace,
  Wilks' lambda or the Hotelling-Lawley trace. Exact for one outcome (ANOVA) and two groups (Hotelling's T-squared); checked by
  simulation otherwise. The design guide asks how many groups.

* **Regression Discontinuity** (Plan > Observational Studies and Natural Experiments, `calc_rdd()`, `calc_rdd_cluster()`):
  participants, or groups, needed (or the power) when a cut-off decides who receives an intervention, from Pennell, Hade, Murray
  & Rhoda (2011). People assigned by a cut-off on their own score (normal or uniform score, any cut-off position), or schools,
  clinics and villages assigned by their pretest mean (nested cross-sectional or cohort), each with an optional randomized middle
  band. Shows the randomized trial analyzed the same way for comparison (2.75 times fewer at a median cut-off). The tests
  reproduce the group counts of the paper's section 5. The design guide's regression discontinuity end point now opens it.

* **Time-varying exposure and rates of change** (Longitudinal / MMRM, `calc_time_varying_slope()`): participants for an
  observational cohort that asks whether a continuous outcome changes faster or slower while an exposure that switches on and off
  is present (Basagana & Spiegelman 2010). Cumulative or acute exposure, fitted to the levels or to the changes between visits;
  constant or fading outcome correlation; any spacing of visits. Shows the number an exposure that never changed would need. The
  tests reproduce the paper's Table I.

* **Survey Sampling Plan** (Plan > Estimate: Surveys and Descriptive Studies): a multistage cluster survey planned in order on one
  page. Step 1, the sample size as if by simple random sampling (a proportion or a mean, with the reference for the expected value);
  step 2, the design effect from the ICC, from an earlier survey's design effect and number per cluster (the ICC is worked back and
  the design effect recalculated for the new take), or assumed; step 3, the finite population correction for a known
  (sub)population, the number of clusters and the people to select per cluster; step 4, the clusters from a list with their
  populations, by PPS with the same take (self-weighting), simple random or systematic selection (same or proportional take), or
  chosen by hand (recorded as a non-probability stage); step 5, the households to visit (with the household numbers when the number
  of households per cluster is given) and the person to interview (everyone eligible, Kish grid, youngest man / oldest woman, last
  or next birthday, one at random). Each step adds to a methods paragraph, and the plan can be added to a study. New exported
  functions `calc_survey_plan_size()` and `calc_survey_plan_clusters()`; checked against `epiR::epi.ssclus2estb()`.
* **Non-Inferiority: relative risk margin** (TRIAL-31): a margin set as a ratio of risks (the new treatment keeps at least 90% of
  the standard's cure rate, or raises a harm by at most 50%), by the Farrington-Manning (1990) test; `calc_noninferiority_rr()`,
  equal to `gsDesign::nBinomial(scale = "RR")`. The odds-ratio design stays as it was.
* **Meta-Analysis Power: network meta-analysis** (GEN-69): how much evidence a network holds for one comparison, A vs. B -- the
  effective sample size of the indirect evidence through each common comparator, with and without a heterogeneity penalty, the
  information fraction and the power, by Thorlund & Mills (2012); `calc_meta_nma_power()` reproduces the paper's worked example
  and its Table 4. The guide's network meta-analysis end point, which had no calculator, now leads here.
* **Log-Rank / Survival: one group vs. a historical survival curve** (SURV-09): a single-arm (phase II) trial compared with a
  fixed reference curve by the one-sample log-rank test, with uniform accrual, a minimum follow-up and a Weibull reference curve;
  `calc_survival_one_sample()`, from Wu (2017), whose tables it reproduces. The study design guide's end point for it now opens it.
* **Crossover and N-of-1 Trials** (TRIAL-27; the page was "Crossover Trial (2x2)"): the number of patients for a randomized
  evaluation of personalized (N-of-1) trials against standard of care, driven by how much the treatment effect varies between
  patients, and the experimentation length that is best for the patient (at most about a third of the periods);
  `calc_nof1_program()`, from Cheung & Mitsumoto (2022), whose section 5 and Table 1 it reproduces.
* **ROC / AUC: two independent (unpaired) AUCs** (DX-11): two tests each studied in its own sample, or one test in two
  populations, by Hanley & McNeil's (1982) variance; `calc_compare_two_aucs_unpaired()`, checked by simulation.
* **Longitudinal / MMRM: time-varying exposure** (OBS-11): an observational cohort in which a binary exposure switches on
  and off within people between repeated measurements; marginal or within-person analysis, by the exact formulas of
  Basagana, Liao & Spiegelman (2011); `calc_time_varying_exposure()`. Treating such an exposure as fixed can ask for many
  times the participants needed, and the result shows by how much.
* Holm's step-down procedure for several endpoints: `calc_multiplicity_holm()` simulates the two-sample t-tests on m correlated
  endpoints and gives the n per group to reject every endpoint, each endpoint, or at least one, with the Bonferroni n beside it.
  A design on the Multiplicity page.
* Cluster LQAS (C-LQAS): when the LQAS sample is taken as m clusters, `calc_lqas_cluster()` gives the number per cluster and the
  decision rule from beta-binomial counts with an intraclass correlation (Hedt-Gauthier et al. 2013). A design on the LQAS page,
  reproducing the paper's Table 1.
* The study design guide offers the plan for a cluster or multistage survey, and its note on surveys in a named place now links to it.

## RStudio and Positron

* **The app in the background** (`ss_app_start()`, `ss_app_stop()`; CHECKLIST PKG-13, milestone 1 of
  `docs/rstudio_addin_plan.md`): the app runs in a separate R process, so the console stays free, and is shown in the RStudio or
  Positron Viewer pane (or the browser). Calling it again shows the running app instead of starting another, and
  `ss_app_start("kappa")` points it at a calculator without a restart. The app also stops when the R session ends. Two new
  addins, *Open Epidemiology Suite* and *Stop Epidemiology Suite*; *Find a sample size calculator* now opens its choice in the
  background app instead of blocking the console. No new dependencies.
* A link ending in `?open=<design key>` (a key from `ss_find()`) opens the app on that calculator; an unknown key opens Home.
* **Code for a design** (`ss_code()`, the *Insert sample-size code* addin `ss_insert_addin()`; milestone 2): `ss_code("two means")`
  writes the `calc_*()` call that the design's page makes, with the page's default inputs or `values = list(...)`, as code that
  can be run again. The addin opens a window to choose a design, change its inputs (and the function's other arguments, such as
  `alpha` and `power`), see the result as they change, and insert the code at the cursor. The calls come from a map made from each
  page (`tools/ui-audit/design_calls.R`, `R/design_calls_data.R`): 249 of the 265 designs; the other 16 (guidance pages, pages
  that need uploaded data or that change a function's result) say so and point to the page. Each design's code gives the page's
  numbers (checked against the percent-parity fixture for over 200 designs). `rstudioapi` is added to Suggests.
* **The methods sentence from a script** (`ss_methods()`, the *Methods sentence for the selected call* addin `ss_methods_addin()`;
  milestone 3): `ss_methods(calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2))` runs the call and returns the sentence the app's
  Studies tab writes for it, with the design's name and reference. The addin does this for the `calc_*()` call selected in the
  editor and inserts the sentence as comments below it. `ss_code(methods = TRUE)`, or the box in the *Insert sample-size code*
  window, adds the sentence to the code.
* **Protocol text**: "Statistical analysis" now starts with the test or model that each sample-size result assumes, with its
  direction and significance level (125 functions), in place of the general placeholder; a bracketed note lists what is left to
  state (outcome, covariates, missing data, software).
* **R code of a study** (Studies tab, *R code for this study* and *Copy as R code*; milestone 4): the study's results as one script,
  one `calc_*()` call for each result with the inputs as they were entered, and its headline as a comment. A result that no
  single function gives (the two step-by-step plans, simulations run in the background, results saved by an earlier version) is
  named in a comment instead. The code is kept only when its function returned exactly the result shown.

## Corrections

**These change sample sizes. If you used one of these designs in version 1.1.1 or earlier, please recalculate.** Each was found by
following the page's own wording and simulating trials of the size it gave; the simulations are now tests
(`test-power_as_labelled.R`).

* **Wilcoxon rank-sum** (`calc_wilcoxon_rank_sum()`): the number given is the size of each group, but the page called it the total;
  half of it per group has about 50% power. The page and the function now give both groups and the total (`n_group1`, `n_group2`,
  `n_total`; the ambiguous `n` is gone). The default p2 and p3 were values that cannot occur with p1 = 0.7; they are now those of
  two normal distributions, and impossible values are pointed out. The same for the signed-rank design's p3.
* **2x2 crossover** (`calc_crossover_2x2()`): the page asked for the within-subject SD but the formula uses the SD of each subject's
  difference, which is larger by the square root of 2, so half the subjects needed were given. The page now asks which of the two
  SDs you have (`sd_type = "differences"`, the default and what the function always computed, or `"within"`).
* **Non-inferiority by odds ratio** (`calc_noninferiority_or()`): when a higher percentage is good the margin must be negative. The
  page's default, +0.2, sized a superiority trial (242 per group instead of 74); it is now -0.2. The page and the function
  (`test`, `notes`) say so when the expected ratio lies beyond the margin. The **hazard ratio** design had the same fault in its
  default (now an expected hazard ratio of 1 with a margin of 0.26, a ratio of 1.3) and has the same check.
* **One-sided alpha that was not mentioned**: the **Cochran-Armitage trend** test, the **planned contrast** of k means, the
  **case-cohort** study and the **stratified log-rank** test (whose page even said two-sided) were calculated with a one-sided alpha,
  as in their published examples. A two-sided test, the usual one, had about 70% power instead of 80%. They now take
  `alternative`, `"two.sided"` by default, so **their results increase by about a quarter** (by more for the case-cohort
  subcohort); `"one.sided"` gives the former numbers. The trend test's delta is now described as what it is, the continuity
  correction, and a falling trend needs the same size as a rising one with it.
* **Repeated-measures ANOVA and Friedman** (`calc_rm_anova()`, `calc_friedman()`): the formula needs an f that already carries the
  correlation between a subject's measurements, but the pages asked for the usual Cohen's f (0.25 gave 156 people instead of 28,
  with three measurements and a correlation of 0.5). They now ask for that correlation and adjust f (`rho`); without `rho` the
  functions take f as already adjusted, as `WebPower::wp.rmanova()` does. A very large effect no longer stops with an error.
* **Two independent correlations** (`calc_correlation_two_independent()`): the formula left out a factor of 2, giving the size for
  comparing one group with a known correlation. The size it gave per group had 52% power instead of 80% for correlations of 0.6
  and 0.3. **The result roughly doubles** (0.6 against 0.3: 110 per group). The function now also returns `n_total`.
* **Jonckheere-Terpstra** (`calc_jonckheere_terpstra()`): it used the formula for Kendall's tau between two continuous variables,
  which does not allow for the ties within a group, and did not ask for the number of groups: 54% power with two groups, 70% with
  three. It now uses the test's own variance and asks for the number of groups (`k`) and either the probability that the subject of
  the later group has the larger value (`p1`) or the difference between neighbouring groups in SDs (`d`); `p2` is gone.
* **Unmatched case-control study with more than one control per case** (`calc_case_control_unmatched()`): the ratio was applied to
  the wrong group, as in `epiR::epi.sscc()`, which this followed. With 2 to 4 controls per case the power was between about 70%
  (odds ratio below 1) and 87% (odds ratio well above 1) instead of 80%. **Results with one control per case are unchanged.**
* **Joint test in competing risks** (`calc_competing_risks_joint()`): the number of patients was right only for an accrual period of
  1 time unit (an error in the formula of the `powerCompRisk` package, whose own example has an accrual of 1). With an accrual of
  0.25 the size had 47% power; with 3 there was no result. The numbers of events are unchanged. The page also described the share
  of failures due to the event (`rr`, an average over the two groups, not group 1's) and the Bonferroni size (the smaller of two,
  not the larger) wrongly.
* **Personalized (N-of-1) trials against standard of care** (`calc_nof1_program()`): the paper's treatment effect is half the
  difference between the two treatments, which the page did not say; entering the SD of the difference gave 42% power. The page
  now asks which of the two you give (`effect_scale`); the function's default is still the paper's.
* **Cohen's kappa, interval width** (`calc_kappa()`): the size was that of a 90% interval when 95% was asked for, because it followed
  `presize::prec_kappa()`, which passes twice the alpha to `kappaSize`. With two raters the 95% interval was about 10% wider than
  wanted. It is now the smallest n whose expected interval has the width entered (kappa 0.6, categories 40%/60%, width 0.2: 254
  subjects instead of 211), which agrees with the Fleiss-Cohen-Everitt standard error and with simulated studies. The limits shown
  are those expected at that n; they reach a little further below kappa than above it.
* The **Hu, Mackey & Thomas** design for slopes with dropout now says that it holds when the analysis gives both arms one common
  baseline mean. With an intercept for each arm the power is lower. Its results are unchanged. The log-rank, group
  sequential (binary) and unpaired AUC pages say how far the power is from the target when the groups are unequal.
* **The margin in the text of a result**: the protocol paragraph, the Studies tab and the Word file gave the margin of the
  non-inferiority designs for means, odds ratios and hazard ratios, and of the equivalence of two means, in percentage points (a
  margin of 2 units read "200 percentage points"). It is now shown as entered. The sample sizes were not affected.
* **Pages that opened on an error**: chi-square goodness of fit and independence and the planned contrast started from values with no
  effect to detect, and with 3, 6 or 7 groups the starting shares added up to 99.9% or 100.2%. They now open on a result, whatever number of
  groups is chosen; the stratified log-rank, Mantel-Haenszel, ordinal logistic and kappa pages' starting shares are exact too.

* **One mean, by precision** (`calc_means_single_precision()`) also gives `n_t`, the size that allows for the t interval computed from
  the data; the page shows it when fewer than 30 people are needed (a mean of 75, SD 15, within 20%: 7 instead of 4).
* **Pearson correlation** also gives the size from the exact distribution of r (`n_exact`): usually the same or one
  less, and one more in some cases with 99% power. A very strong correlation with a low power now gives 4 pairs, and a direction
  opposite to the expected correlation a plain message, in place of an internal error.
* **Simon's two-stage design in a study**: the Word file had an empty Result table; both designs are now in it, each number with its name.
* **`ss_methods()`** leads with the findings a tool reports first (sensitivity, a standardized rate, the chance of the right dose), as
  the app does.
* **Optimal sample size by net benefit** (Value of Information): the page now says so when the net benefit is negative at every size,
  instead of recommending a study of one patient without comment.

* Lan-DeMets designs with any number of looks: the sample size shown at the last look is now the maximum total sample size
  (it could be one lower, from rounding each look separately).

* The MMRM design with AR(1) correlation now says what its inputs mean: the correlation between visits j and k is rho^|t_j - t_k|
  (not rho^(2|t_j - t_k|)), and the allocation ratio is arm 1 : arm 2 (n1/n2, not n2/n1); its results are unchanged.

# epidemiologysuite 1.1.1

Resubmission to CRAN after the automatic pre-tests of 1.1.0 (4 Dec 2026). No calculator's result changes; the study design guide's
free-text reader is improved (below).

## CRAN resubmission

* Tests that take a second or more (52 of them: app page checks, catalog consistency and the Monte Carlo coverage checks) are
  skipped on CRAN with `skip_on_cran()`; the full check on CRAN's Windows machine took 11 minutes, over its 10-minute limit. They
  still run locally and in CI. The cross-checks of the calculators against other packages that take under a second still run on CRAN.
* The package workflow's `R CMD check --as-cran` now runs with `NOT_CRAN=false`, as on CRAN, so its timings match CRAN's; the full
  suite still runs in the tests workflow.
* DESCRIPTION: "citable source" is now "the published source it comes from" (flagged by CRAN's spelling check).
* The 15 `calc_*()` functions that fix their own seed (Monte Carlo power in the GLMM, nonparametric, Cochran's Q, Bayes factor,
  weighted log-rank, RMST and external-validation calculators, Dunnett's critical value, and the group sequential designs) no
  longer change the caller's random-number stream: the seed is set with an internal `.local_seed()`, which restores the stream
  when the function returns. Results are unchanged (the examples of all 15 give identical output); new test `test-rng_state.R`.
* presize 0.3.14 (on CRAN 4 Dec 2026) fixed `prec_pos_lr()` / `prec_neg_lr()`, which had ignored `conf.level`. A test asserted
  the old behaviour and failed with 0.3.14; it now passes with either version and, from 0.3.14, also checks the likelihood-ratio
  sample sizes against presize at 80%, 90% and 99%. The method note of the likelihood-ratio calculator says which versions ignored
  the level. The package's own results are unchanged (they already used the level, as presize 0.3.14 now does).
* DESCRIPTION: the Description field cites the main methods with their DOIs (Lachin 1981, Schoenfeld 1983, Buderer 1996, Riley et
  al. 2020).
* `run_app()`, `epidemiologysuite_app()` and `ss_find_addin()`, the three exported functions without an example, now have one
  (`epidemiologysuite_app()` builds the app object in the check; the other two open the app only in an interactive session).

## Tests and CI (5 Dec 2026)

* The weekly run of the full test suite failed every Monday since 9 Nov 2026: the browser test of every design of every calculator
  shared the app with the browser tests after it and left each calculator on its last design. It now starts its own app.
* Fewer automatic workflow runs (7 Dec 2026): tests run on pull requests, docs on `main`, connect-bundle on `main` when the
  app's code changes, package and docker on a version tag; everything else (the package check, the slow suite, which no longer
  runs weekly, the Docker image, the browser-build checks) is run by hand from the Actions tab.
* Documentation site: the links on the home page and the project pages to the repository's documents (`docs/PENDING.md`,
  `docs/CHECKLIST.md`, `NEWS.md`, ...) gave 404s on the site; they now open the site's own page for that document, or the file on
  GitHub. Each generated article's "Source" link (also a 404) opens the file it comes from. The cluster design-effect worked example
  wrote `[...](0.05)`, which markdown showed as a link; it now reads `[...] x 0.05`.

## Study design guide: a design the text states comes first (4 Dec 2026)

* The guide's free-text reader now looks first for the design a description states for itself ("...: a cross-sectional study",
  "A Randomized Clinical Trial", "systematic review and meta-analysis", "nested case-control study", "nomogram", ...) and lets it
  answer the first questions. Words found elsewhere in a long text, such as "regression", "correlated", "sensitivity analysis",
  "ROC" or "qualitative", no longer decide the design. A design the text only mentions ("previous meta-analyses", "unlike
  randomized trials") does not count, and a text that states two designs outright (a trial nested in a cohort study) is still
  asked. Reviews come before the studies they include, and an umbrella review before a meta-analysis (checklist FIND-26 to
  FIND-28).
* "Cross-sectional study", "knowledge among", "correlated factors", "case-fatality rate" and "registry study" are recognised: with
  nothing compared, a cross-sectional or registry study is an estimate (a proportion or a rate) (FIND-26, FIND-31).
* A prognostic factor study has its own option under "Build or validate a prediction/prognostic model": the guide asks the outcome
  and leads to Cox, logistic or linear regression for the factor, adjusted for the other covariates, instead of the prediction-model
  calculators (FIND-29).
* A practice guideline, a consensus, position or scientific statement, or an editorial is recognised, and the guide says that it is not
  a study and has no sample size to plan (FIND-30).
* "PPS" counts as probability-proportional-to-size sampling only with a sampling context, and "network" in a review only as a
  network meta-analysis.
* Test against 66 published articles (`tools/guide-validation/`, `docs/guide_validation/guide_validation.xlsx`): right from the
  title 66 of 66 (was 60), from the title with the PubMed abstract 48 of 48 (was 27). The new rules were written from these
  articles, so the next batches are the real test.

# epidemiologysuite 1.1.0

## UI redesign started (1 Dec 2026)

* The owner's interface plan (teal scheme, formal wording, clinician-first layout) is recorded in `docs/ui_teal_plan.md`, 13 phases on
  branch `ui-teal` (checklist UI-18 to UI-30). Phase 0 done: the test suite passes before any change, and reference screenshots
  of Home, the guide, Proportions and the 2x2 analysis (desktop and phone) are in `docs/ui_teal_screens/before/`.
* Phase 1, teal colours: the primary colour is teal (`#0e5a6a`) instead of blue, with a light teal tint for selected rows and
  highlighted cells; the top bar is solid teal with white text; information boxes are a muted indigo so they are not mistaken for
  buttons; dark mode uses a lighter teal. Layout and font unchanged (the serif font stays, owner's choice). Every new colour pair
  passes WCAG AA; the axe scan is clean in light and dark mode.
* Phase 2, shell and wording: in the browser version the banner with the R install code is now one line ("Browser version: runs
  locally in the browser") with an "R package" link that opens the install instructions in a dialog; it is not shown on phones.
  Home, the guide and the result text use formal wording (no contractions or casual phrases) and American spelling throughout
  (randomized, analyzed, program, ...; citations keep their published spelling). "Cluster Randomised Trial" and "Mendelian
  Randomisation" are now "Cluster Randomized Trial" and "Mendelian Randomization"; favourites saved under the old names are kept.
* Phase 3, Home: Home is now "Select a task": one search field, four task tiles (study planning, analysis of existing data,
  outbreak and surveillance, field survey methods) with four examples each, a panel that starts the study design guide, a "Saved
  work" panel (your studies, favorite and recent calculators; the most used calculators until there is something saved) and a row
  with the counts, the DOI and the R package. The guide, Browse all calculators, the glossary, Formulas & LaTeX and "Three
  versions" are in a new Help menu in the top bar (on a phone, a tab of the bottom bar). Nothing was removed.
* Phase 4, the study design guide: it starts with the type of task (plan a study, analyze existing counts, study logistics, browse
  by test, a review, mixed methods, a case report); planning a study leads to the design questions. Each answer is a card with an
  example and the design it leads to; the answers so far are listed above the question with "Edit" on each; a side panel shows
  where the study sits in the classification of clinical research (Grimes & Schulz 2002), folded under the question on a phone.
  The free-text description still fills in the answers, and every design is still reachable.
* Phase 5, calculator layout: the sample-size calculators show their inputs on the left and a result card on the right that stays
  in view: a teal header with the required sample size, the result, "Copy protocol text", "Add to study", the method and its
  reference, and the folded Export and curves. On a phone the result is a bar above the bottom navigation with "Details".
  Proportions also writes out the non-response adjustment (385 / 0.90 = 428) and states the result in one sentence. 52
  calculators use it; the converters, lists, guidance pages and the Analyze tools keep their layout for now.
* Phase 6, percentages: proportions, prevalences, risks, sensitivities and specificities, non-response, alpha, power and the
  confidence level are now typed in percent (50, not 0.5) in every calculator, and each such field says so in bold ("in percent
  (%)", or "in percentage points" for margins and differences). The confidence level is a 90 / 95 / 99 % / Other choice, and the
  margin of a proportion a +/-3 / 5 / 10 / Other choice. A value under 1 typed into a percent field (0.05) is not computed: the
  field asks "Did you mean 5%?" and offers both readings. Studies, the protocol text, the Word file and the curves show
  percentages; CSV and JSON keep the exact fractions and say so. Coefficients (ICC, correlations, R-squared, kappa, AUC) stay
  decimals. Results are unchanged: a test runs every calculator on its defaults and compares 2506 numbers with those before; every other choice of
  every drop-down and radio group was compared once as well (13439 numbers).
* Phase 7, source of the anticipated value: Proportions has an optional field "Source of estimate (included in protocol text)"
  under the expected proportion of each design. What is typed there is added to the protocol paragraph as one sentence ("Source of
  the anticipated value: ...") before the reference, shown under the inputs of the Studies entry, and written into the Word file (a
  column when the results of one table come from different sources). Left empty, all three read exactly as before.
* Results in percent: where a result is a proportion (precision, a risk, a sensitivity, coverage, power and so on) the Studies entry,
  the Word file and the protocol paragraph show it in percent, or in percentage points for differences and margins, as the inputs
  are. p-values, ratios and coefficients stay decimals; CSV and JSON keep the fractions.
* Phase 8, sensitivity table: Proportions (precision design) shows the required sample size for 20 / 30 / 50% against +/-3 / 5 /
  10 percentage points (or +/-5 / 10 / 20% of p) at the chosen confidence level, with the user's own values in place of the
  nearest ones and the current calculation highlighted. Highlighted table cells are now readable in dark mode.
* Phase 9, 2x2 table analysis: the counts are entered in a real 2x2 table with totals and risks per 1,000 shown as they are typed;
  the study design is a three-way switch; the result card leads with the measure that fits the design (risk ratio, prevalence
  ratio or odds ratio) and its interval, drawn as a line with a mark at 1, and states the result in one sentence that can use the
  names of the exposure and the outcome. For case-control data the risk ratio, the risk difference and the number needed are
  stated as not estimable. Notes on the data (a zero cell, few events, small expected counts) come first; the impact measures
  have their own card; the full table of measures is kept under "Show". Ratios are shown to 3 significant figures below 10 and 2
  from 10 up, p to 3 decimals; exports keep full precision.
* Phase 10, phones: on a 360 px screen the 2x2 table keeps its two-by-two grid and shows four-digit counts in full (they were cut
  to two digits), with the result bar at the bottom; tested in the browser.
* Phase 11, the other Analyze tools: Mantel-Haenszel, Rates, Standardisation / SMR, Diagnostic test evaluation, Vaccine efficacy
  and Outbreak measures now open with their principal measure and its interval in one line, and use the rounding of the 2x2 page
  (ratios to 3 significant figures below 10 and 2 from 10 up; rates, percentages and statistics to 3; p to 3 decimals, "p <
  0.001" below). Some values were shown to 4 or more figures before, and two p-values with dozens of decimals.
* Phase 12, release checks: the whole test suite (slow lane included) passes; every calculator gives the same default results as
  1.0.0 and keeps every input and output; axe finds no accessibility violation on any page; the browser build boots without
  errors. Fixed on the way: a result card taller than the window now scrolls inside itself, so Export and the curves can always be
  reached, and at 200% text no table makes the page scroll sideways. Version 1.1.0; the citations use the Zenodo concept DOI.
  The full comparison of old and new is in `docs/ui_teal_comparison.md`.
* Recent calculations: they are now recorded only for calculators the user has changed. Before, a calculator page added while
  the app loaded the others looked like a change, so within a minute of opening the app the list held about 20 calculators the
  user had not touched, and every calculator, the simulations included, computed its defaults while the app was loading, which
  made the first minute slow (a change of the expected proportion took up to 30 s to show).

## Verification on every calculator (1 Dec 2026)

* Each calculator's **Reference** tab ends with a **Verification** table: one or two checks of the calculator's answer against a
  published worked example, a reference R package, a simulation or a hand calculation from the formula, labelled by type, with the
  source's value next to the app's. It is a fixed record (nothing is recomputed when the app runs); the unit tests re-run the checks
  and fail if an answer changes.
* Fix: the capture-recapture worked example said a +/-10% target needs a second sample of 474; that is the answer for a 10%
  coefficient of variation (+/-19.6%). The calculator was right (776); the text is corrected.

## Cluster randomised trial calculator (1 Dec 2026)

* New calculator **Plan > Trials and Experiments > Cluster Randomised Trial**: clusters per arm for a two-arm trial that randomises
  whole villages, schools or clinics, with the clustering as an ICC (means or proportions, equal or unequal cluster sizes) or as the
  coefficient of variation between clusters (means, proportions or rates per person-time). From Rutterford, Copas & Eldridge 2015.
  The guide offers it when whole groups are randomised. New function `calc_crt()`.

## Longitudinal: damped-exponential correlation (30 Nov 2026)

* **Plan > Longitudinal / MMRM**, the Diggle design, can use a damped-exponential working correlation (rho to the power of the time
  gap raised to gamma) as well as the exchangeable one. `calc_longitudinal_diggle()` gets `correlation` and `gamma`.

## Bioequivalence of highly variable drugs (30 Nov 2026)

* **Plan > Equivalence (TOST)** has a new design: reference-scaled bioequivalence for a highly variable drug, with the EMA's widened
  limits (ABEL) or the FDA's reference-scaled test (RSABE), for the replicate designs 2x2x4, 2x3x3 and 2x2x3. The power is a
  simulation, transcribed from PowerTOST (which the tests compare against: identical power for the same seed). New function
  `calc_scaled_be()`; the guide offers it under bioequivalence.
* Fixes: two Rd/Suggests warnings that made R CMD check fail on every platform after the last merge.

## Group sequential: Lan-DeMets spending with any number of looks (28 Nov 2026)

* **Plan > Group Sequential Design** has a new design: Lan-DeMets alpha spending (O'Brien-Fleming-type or Pocock-type) with any
  number of interim analyses at chosen information fractions, for two means, two proportions or a hazard ratio (events). It gives
  the maximum size, the size at each look, the boundaries and the alpha spent. Checked against gsDesign. New function
  `calc_lan_demets_k()`.

## Finding a calculator: regrouped sidebar, filter, favourites (27 Nov 2026)

* The Plan sidebar has seven groups led by study design (Effect Sizes stays first); Browse by study design and Studies use the same
  group names. Every calculator is still listed once, with the same name.
* Resting the pointer on a calculator shows a one-line description of what it answers.
* A filter box over each sidebar narrows the list to the calculators whose name or description contains the words typed, and lists
  matches in the other workbench.
* A star beside each calculator marks it as a favourite; favourites and the last five calculators opened are listed at the top of
  the sidebar. Type "star", "fav" or a star symbol in the filter box to see only favourites. They are kept in the browser, and when
  the app is run from the R package on your own computer, also in a small file in R's user folder.

## The guide keeps the objectives of a study (24 Nov 2026)

* At a design end point the guide now offers **Save as an objective and plan another**. The saved objectives are listed above the
  guide, each with a button to its calculator, so a study with several aims (a prevalence and its determinants, a comparison and a
  diagnostic test) can be planned one after another.

## Two correlations that share no variable (24 Nov 2026)

* **Plan > Correlation** has a new design: compare two dependent, non-overlapping correlations (four variables measured on the same
  people). Steiger's (1980) Fisher z test, in the form used by the R package cocor, which the tests compare against. New function
  `calc_correlation_two_nonoverlap()`; the guide's correlation question offers it.

## The guide asks when a phrase fits several designs (20 Nov 2026)

* Typing a description such as "incidence of dengue followed up for a year", "survival of patients with ...", "screening for diabetes" or
  "association between smoking and asthma" no longer sends the guide down one route. It shows two or three starting points (for
  example: an incidence rate, a cohort, a Cox regression) and lets you choose. Descriptions that name a design are routed as before.

## Stepped-wedge trial with a yes / no outcome (19 Nov 2026)

* **Plan: Trials > Stepped-Wedge CRT** now has an Outcome switch: Continuous (as before) or Binary. The binary design gives the clusters
  needed per step, or the power for the clusters you have, on the log odds scale with a cluster effect of SD tau. The method is Xia et
  al. 2021 (Trials 22:598); its power equals the authors' R function `swCRTdesign::swGlmPwr()` to 10 digits in the tests. The guide asks
  continuous or binary at the stepped-wedge end point. New function `calc_stepped_wedge_binary()`.

## Difference-in-differences calculator (17 Nov 2026)

* New calculator, **Plan: Sample Size > Observational Studies > Difference-in-Differences**: the units needed in the intervention
  and comparison groups, or the power with the units you have, when a continuous outcome is measured on every unit before and after
  the intervention starts. From Hu & Hoover 2018, equation 6. Their printed sample-size formula and example are a factor 2 too small;
  a simulation confirms the variance formula used here, and the help text explains the correction. New function `calc_did()`.

## Meta-analysis in Analyze, dark-mode plots and smaller items (16 Nov 2026)

* The power curves under each result, the surveillance charts and the epidemic chart are now drawn in the page's colours: dark
  background and light lines in dark mode, redrawn when you use the switch. Every colour keeps a contrast of at least 3:1.
* New in **Analyze**: **Meta-Analysis (pooling study results)**. Type each study's estimate with its confidence interval or
  standard error, one per line, and get the fixed-effect and random-effects (DerSimonian-Laird) pooled estimates, the heterogeneity
  statistics (Q, I-squared, tau-squared), each study's weight and a forest plot. Ratios (odds, risk, hazard) or differences. The
  results equal those of the metafor package. New function `calc_analyze_meta()`.
* Trial sequential analysis: enter the heterogeneity you anticipate between trials and the calculator also gives the
  heterogeneity-adjusted (random-effects) information size, the fixed-effect size divided by 1 - D-squared (Wetterslev et al. 2009).
* Studies: the inputs of 23 more calculators are shown with readable names next to their short names.
* The cluster calculator's advice to use a design effect of 1.5 or 2 when nothing is known now names its sources (Kaiser et al.
  2006; Hulland et al. 2021) and says they are nutrition and mortality surveys.

## Mendelian randomisation and interrupted time series calculators (14 Nov 2026)

* New calculator, **Plan: Sample Size > Observational Studies > Mendelian Randomisation**: the sample size, or the power at a sample
  size you have, when genetic variants stand in for the exposure. Two designs: a measured (continuous) outcome, and a disease (yes /
  no) outcome with cases and controls. You enter the effect to detect and the share of the exposure's variance the variants explain
  (R-squared). From Burgess 2014 (Int J Epidemiol), reproducing all 54 values of the paper's validation table. New functions
  `calc_mr_continuous()` and `calc_mr_binary()`.
* New calculator, **Plan: Sample Size > Observational Studies > Interrupted Time Series**: the time points needed, or the power
  with the time points you have, to detect a change in level or a change in slope by segmented regression, allowing for
  autocorrelation. Checked against the simulated tables of Beard, Brown & Shahab 2026 (Addiction). It warns when the series is
  short (under 50 time points), where no such calculation is reliable. New functions `calc_its_power()` and `calc_its_n()`. The
  guide's interrupted time series answer asks whether a step or a change in trend is expected and opens the matching design.
* The guide's Mendelian randomisation answer now asks the outcome type and opens the matching design (it used to end at "not yet
  built").

## Design cards for diagnostic, agreement, prediction and other end points (11 Nov 2026)

* The guide now shows a design card at 28 more end points: diagnostic accuracy, agreement and reliability, prediction models,
  self-controlled case series, case-cohort, propensity-score and time-varying designs, single-arm phase II and phase I dose-finding
  trials. Each statement names the source checked for it (22 new sources, from STARD 2015 and TRIPOD+AI to the TARGET statement), or
  carries the "Suggestion only" mark.
* The PubMed search builder covers these designs, with PubMed's validated Clinical Queries filters for diagnosis and clinical
  prediction guides.

## A PubMed search builder in the guide (8 Nov 2026)

* At each design's end point in the guide, "Search PubMed for studies like this" turns your words for the population, the exposure
  or intervention and the outcome into a PubMed search, with a study-design filter, and links to PubMed (nothing is sent until you
  open the link). Where a published, validated filter exists it is used exactly as printed and named: the Cochrane highly sensitive
  strategies for randomised trials and PubMed's Clinical Queries (Therapy, Etiology). Any other filter says it is not validated.
* Every MeSH heading the builder prints has been checked against NLM's MeSH 2026 (`tools/find/check_mesh.R`); a test fails if one is
  added unchecked.

## A start-up screen for the browser version (7 Nov 2026)

* While the browser version starts (about a minute or two: R is downloaded and started in the page), it now shows a start-up screen
  instead of Shinylive's spinner: what the app is and what is inside, the start-up progress with plain advice if it is slow, rotating
  "Did you know?" tips about the app's features, how to cite it, and an About section with the author's papers (from the public ORCID
  record), workshops and other projects (public GitHub repositories), and a link to report a problem. It follows the light or dark
  setting of the device, stacks on a phone, and goes as soon as the app is on screen. The diagnostic log for problem reports is kept.

## Find: design cards, with their sources checked (7 Nov 2026)

* **A design card** under the guide's end points (35 designs: reviews, qualitative approaches, mixed methods, trials,
  quasi-experiments, observational and descriptive designs, Mendelian randomisation): what to do if the design is not feasible, the
  three main threats with what to do about them, the reporting guideline, the main effect measure and a workflow. It opens from a
  collapsed "Design card" line.
* **Every statement is sourced or marked.** The text comes from the owner's routing material, edited. A statement names a source only
  when that source was read for it (PubMed); every other statement carries a warning sign whose hover reads "Suggestion only -- no
  confirmed source". The 23 reporting guidelines were checked against their records (CONSORT 2025 now for parallel trials).
* **Two figures in the material were wrong and are corrected:** Mendelian randomisation's "F > 10" (Burgess & Thompson 2011 call that
  rule of thumb misleading) and "8-12 time points" for an interrupted time series (Bernal, Cummins & Gasparrini 2017: there is no fixed
  minimum; simulate the power). Two others (a crossover washout of more than five half-lives, a non-inferiority margin keeping half the
  control effect) come from regulatory guidance not read here and stay marked as suggestions (CHECKLIST SRC-07).
* FIND-21 and SRC-06 done; cards for the guide's other end points listed as FIND-25.

## Find: reviews, mixed methods, quasi-experiments and more in the guide (6 Nov 2026)

* **New branches** in "Which calculator?", merged from the owner's routing material (decisions F1-F2): reviews (pooling goes to the
  meta-analysis calculators; narrative, scoping, umbrella reviews and qualitative evidence syntheses say there is no sample size to
  plan); the five qualitative approaches; mixed methods (each sequence says which part needs a calculator); case reports and series;
  ecological studies at one time or over time, with the ecological fallacy spelled out; Mendelian randomisation.
* **Who assigned it:** besides "I assign it" and "I only observe", the guide now asks about an intervention the team assigns without
  randomisation, and one a programme, a policy or a law assigned (a natural experiment). Both lead to interrupted time series,
  difference-in-differences, regression discontinuity and the single-arm pre-post study; the last opens the paired-means or
  paired-proportions calculator, the other three are listed as not yet built (CHECKLIST OBS-12 to OBS-14, and OBS-15 for Mendelian
  randomisation).
* **The reader** (still keyword rules, nothing sent anywhere) knows the new designs' words; "effect", "effectiveness" or "impact" alone
  never decide who assigns the intervention. Each pre-filled answer shows the words that set it; a description that is both randomised
  and observational ("a randomised trial nested in a cohort study") stops at that question and names both; warnings ask and never
  change the route (a harmful exposure taken as assigned, existing records with a prospective or an assigned design, a rare or slow
  outcome on the cohort route, individual-level wording on the ecological route).
* `docs/design_identification_algorithm.md` updated; FIND-16 to FIND-20 done.

## Package release workflow (6 Nov 2026)

* **The tarball from GitHub:** a new workflow (`.github/workflows/package.yml`) builds `epidemiologysuite_<version>.tar.gz` once and
  runs `R CMD check --as-cran` on that file on Linux (R release and devel), Windows and macOS, on every pull request that touches the
  package and on demand; on a version tag it attaches the tarball to the GitHub release. An informational job installs it on Windows on
  ARM. Nothing has to be built on the owner's own computer.
* `docs/release.md`: the steps from version number to GitHub release, r-universe and CRAN, and a note on Windows on ARM.
* Bug-report drafts (`docs/upstream_reports.md`): presize takes reports as GitHub issues (no existing issue on this bug); pmsampsize
  has no tracker, so by e-mail to its maintainer; both bugs still present in the current CRAN versions.
* The name `epidemiologysuite` is confirmed free on CRAN, Bioconductor and GitHub.
* `R CMD check --as-cran` findings fixed: a stray empty file `--version` at the top of the repository (committed by accident on
  4 Nov) removed; the names mirai binds in the background workers (`lib`, `pkg`, `rng_kind`) declared for the code check; four example
  comments shortened below 100 characters; a formula in a help page that R read as a link rewritten; `digest`, `later`, `officer`
  and `xml2`, used by the tests, added to Suggests.
* **Checked against the current CRAN versions** (the new workflow installs them; the test workflow uses the older versions in
  `renv.lock`), which broke 51 tests on Windows and macOS:
  * officer 0.7 requires a `word/settings.xml` part: the Word writer now includes one (it also marks the file as current Word format,
    so Word does not open it in compatibility mode).
  * epiR 3.0.0 changed two conventions: the finite population correction (n / (1 + n/N) instead of n N / (n + N - 1)) and the rounding
    of controls in the matched case-control design; and for a single 2 x 2 table it now reports other intervals for the attributable
    fractions. The app keeps its methods (the correction epiR used before, Rothman-Greenland-Lash for the exposed fraction, Jewell 2004
    for the population fraction); the tests now compare epiR where both versions agree (unrounded, no population size, point
    estimates) and check the rest against the published formulas, so they pass with epiR 2.0.67 and 3.0.0.
  * lme4 2.1-0 (a new major version, imported by the app): the mixed-model calculators give the same results, slow Monte Carlo tests
    included.

## Find: the owner's routing material reviewed and planned (6 Nov 2026)

* The routing design the owner drafted with Gemini (a 37-design tree, guardrails, design cards, search terms) is stored in
  `docs/find_routing/` with a review. Its 46 MeSH headings were checked against the NLM vocabulary: 4 do not exist or are misnamed.
  The tree has no branch for diagnostic accuracy, agreement, prediction or estimation, reaches quasi-experiments only when the
  investigator assigns, and its ethical guardrail overwrites a stated answer.
* Decisions F1-F4 (`docs/SDD.md`): a deterministic reader; the new branches merged into the guide; design cards from the drafted text,
  cited where a source is found and otherwise marked as a suggestion; search terms only from checkable sources. The work is listed as
  FIND-16 to FIND-24, OBS-12 to OBS-15 and SRC-06.

## Project documents reorganised (6 Nov 2026)

* **One list for everything:** `docs/CHECKLIST.md` holds every item, done or open, grouped as the app groups its calculators (and
  then the guide, Studies, interface, package, hosting, engineering, sources, workbenches), each with a stable ID such as `SURV-03`;
  every calculator line names its source and the package it is checked against. It is the only place where status is kept.
* **`docs/PENDING.md`** is generated from it (`Rscript tools/docs/build_pending.R`), owner steps first; a test fails when it is out
  of date, and another when the app cites an ID that is not an open item.
* **`docs/SDD.md`** gains the decisions log (D1-D6, hosting, Studies S1-S5, way of working), a section on how the documents are kept,
  and the developer notes from the README (adding a module, Shiny patterns); its catalog table now points to the checklist.
* **README** shortened to a summary; the roadmap, plan, to-do list, the two first checklists, the brief and the mock-ups moved to
  `docs/archive/`, frozen. The website shows "What is open" and the checklist instead of the roadmap.
* Found on the way: the log-rank help still called staggered accrual and non-proportional hazards "planned" (both are built), and
  the stepped-wedge note in the guide credited Hussey & Hughes for a calculator that follows Hooper et al. 2016; both corrected.

## Matched case-control with a measured exposure; vignettes by topic (5 Nov 2026)

* **Matched sets, measured exposure:** the case-control design for matched sets (conditional logistic regression, Lachin 2008) now
  takes the effect as the mean exposure in cases and in their matched controls, as an odds ratio per SD, or per unit
  (`calc_case_control_nested_continuous(mean_diff =, OR_sd =, OR =)`), and shows cases and controls separately. The guide asks
  whether each case has one control or several: 1:1 goes to the paired comparison as before, 1:m to this design (it was sent to the
  paired test, an approximation). Lachin's examples (sec. 4.1) are reproduced: 125 cases with 2 controls each for an odds ratio of
  1.39 per SD at 85% power.
* **Correction, two or more cases per set:** the information per set is now nD nH / (nD + nH). Lachin's paper, and
  `powerSurvEpi::powerConLogistic.con()`, use nD [1 - 1/C(nD + nH, nD)], which is the same for one case per set but larger for two or
  more. Simulated matched data analysed with `survival::clogit` (1500 data sets per design, 80% planned) gave 79-82% power with the
  new factor and 51-66% with the paper's (for 2 cases and 3 controls per set, 41 sets against 28). Designs with one case per set --
  every 1:1 and 1:m matched case-control study -- are unchanged. The binary exposure already used the new factor (as
  `powerConLogistic.bin()` does).
* **Vignettes by topic:** survival, clinical trials, diagnostic accuracy and surveillance, each with the examples the tests check
  against the published answers.
* Opening a calculator from Find, the guide or the search box can now preset more than its design (`also_set` in the catalog).

## Small items cleared (4 Nov 2026)

* **Three versions** compared in a table (folded on Home, and on the Cite tab), with the one in use marked.
* **Guide:** a cohort with the exposure in ordered levels or on a scale, and a case-control with the exposure in categories or ordered
  levels, now have their own routes (trend test, logistic regression, chi-square).
* **Calculate this** for the Welch design's two SDs; **8 more glossary terms**.
* **Advanced options** (folded) for the alternative hypothesis and the simulation settings in 7 more calculators.
* **Accessibility:** the navbar's search box and dark-mode switch were inside the tab list (screen readers expect only tabs there); moved
  beside it. The group headers of the calculator lists were list items in a tab list too; now marked as presentation.
  The axe scan now covers the Find, Studies and Cite tabs, the guide's new steps and the Use this value panel: 0 violations.
* **No `kappaSize` at run time:** the kappa sample size is written out and equal to the package.
* **From R:** `ss_text()`, `ss_export()`, `ss_curve()`.
* **Fixed:** the protocol paragraph showed "N = NULL" for inputs that were not given.
* **Checked:** the detection sample size against epiR 3.0.0 (same when N x prevalence is whole; the difference is in the help).

## The guide understands research questions

* Questions phrased by topic now get an answer; before, they matched nothing. "Knowledge, attitude and practice of ...", "awareness of",
  "utilization of", "pattern of" lead to a survey estimate.
* "Determinants of smoking in youth", "factors associated with ...", "risk factors of ..." can mean several designs, so the guide shows four,
  each with a line on when it applies (a survey of a population now, case-control, cohort, prediction model), and continues from the one
  you choose.
* After the survey route, the last step also points to the sample size for the associations (two groups for one factor, multiple logistic or
  linear regression for several), and, for a population named by place (a city, district, villages, schools), to the design effect.

## Studies: a working record of calculations (phases 1 to 3)

* **Design choice from the guide:** at its last step, "Add this design choice to [Study v]" keeps the design, the calculator it leads to and
  the questions and answers; it comes first in the Studies tab and in the Word file ("How the design was chosen").
* **Notes and order:** a note on each result (a Comment line in the Word file, or a Comment column in a table) and on the whole study
  (under the title); move a result up or down within its table, and a section up or down.
* **Also under the randomization list and survey selection** (with their own methods paragraph; the list itself stays in the CSV), and
  under the Analyze tools: every page that calculates something can add its result to a study.
* **The guide** now says when nothing in a description could be matched to a design, with how to rephrase it (it showed nothing before).
* **Readable names:** inputs and results show as "Significance level (alpha)", "Sample size (n)"; names whose meaning differs between
  calculators (d, p1, r, ...) are labelled only for the calculators where the meaning is known, otherwise kept as they are.

* **Download (.docx)** for each study: title, a summary line, one section per calculator and design (a result table and an inputs table,
  or one table for repeated use), notes, the justification paragraph, each formula in LaTeX ready for Word's Insert > Equation (with a
  plain-text form where it can be made), the source, and numbered references ending with the suite's own citation. The file is written by a
  small built-in .docx writer (no new package; it also works in the browser version) and saved by the browser, so nothing is written on a server.
* **Fixed:** the DOI on the Cite tab, in `CITATION.cff` and in `R/citation_info.R` is again 10.5281/zenodo.23794230 (an old branch merged into
  main had put back a deleted Zenodo record); the ORCID is back in `CITATION.cff`.

* **Add this result to [Study v] Add** under every result (the 64 calculators with the export panel): the result is recorded as shown, with its
  inputs, warnings, formula (LaTeX), justification paragraph and citation; a short message confirms it, with Undo.
* **Studies tab:** one drop-down for Study 1, 2, 3 ("+ New study", up to 10) and Recent calculations; a name for each study; repeated use of one
  calculator and design shown as one table (the inputs that changed as columns, the others listed once); remove an entry or clear a study;
  references without duplicates.
* **Recent calculations:** the last 20 results, recorded once a result has stayed the same for 3 seconds after you changed something in that
  calculator; each can be added to a study later.
* **Kept only in this browser tab** (`sessionStorage`): a reload, or a phone waking after the server version dropped the connection, keeps it;
  closing the tab loses it. Nothing is saved on a server.

## Links from the calculators to the Effect Size converters

* **Pre-filled converters:** nine "Calculate this" links copy what the calculator already holds into the converter (group means and SD,
  eta-squared, median survival or event probabilities, the controls' exposure, the paired SDs and their correlation, Cohen's d) and open it on
  the route the calculator was using, so the same numbers are not typed twice.
* **Server version notice:** the Posit Connect version says, in a closable line at the top, that what is typed is sent to the server and is
  not saved to disk (the browser version already says that everything stays on the device).
* **Author:** ORCID added to `DESCRIPTION`, `CITATION.cff` and `citation()`.
* **Tools:** `tools/ui-audit/contrast.R` (colour-contrast crawl, dark or light mode) and `tools/ui-audit/live_timing.js` (times a published
  version as a person meets it).
* **Calculate this / Use this value:** 28 calculator inputs that ask for a number the Effect Size converters produce now have a "Calculate this"
  link: Cohen's d (from a t statistic), Cohen's f and f-squared, r (from d), the hazard ratio, the odds ratio (from proportions), the SD (from a
  median and interquartile range) and the SD of paired differences. The link opens the matching converter; once it has a result, "Use this value"
  (pinned at the bottom of the window) puts the number into the calculator's input, switches the calculator to the way of entering it that shows that
  input, and goes back. "Back without a value" leaves the input as it was. If the converter's result does not give the number, no button is offered.

## The effect, entered the way people know it (OpenEpi-style inputs)

* **Means** (two independent means, unequal group sizes, unequal variances / Welch): give both means **or their difference**, and the SD
  **or the variance** (each group's own in the Welch design, with the ratio of group sizes), as in OpenEpi's "Sample Size For Comparing Two
  Means" form; the first two designs also take **Cohen's d** directly. A line under the inputs shows the difference and the Cohen's d they
  give. OpenEpi's example inputs (means 132.86 and 127.44, SDs 15.34 and 18.23, 95% and 80%, equal groups) give 152 per group. Paired means:
  the SD of the differences, or the two SDs and their correlation.
* **Cohort / trial and two proportions:** give the exposed group's risk, or instead the **odds ratio**, the **risk ratio** or the **risk
  difference** ("fill in 1 of the following"); the others are shown. For 5% unexposed and an odds ratio of 2: 9.52%, 1.90, 4.52 points.
  Group 2 is the reference in the two-proportion design.
* **Cluster / Design Effect:** the design effect applies to **any cluster design** (a survey, a cluster-randomised trial, a quasi-experimental
  community trial), and the module now says so. A new design, **Calculate the design effect from the variance between clusters**, gives the
  design effect and the ICC from the between- and within-cluster variances, from the variance of the cluster means or proportions (with the
  overall variance or proportion), or from the variances of the estimate under the cluster design and under simple random sampling; each is
  checked by simulating clustered data. In the inflation design the design effect can be entered directly: 1.5 if nothing is known ("most
  commonly taken as 1.5 or 2"; a common planning habit, no source checked). From R: `calc_cluster_deff_variance()` and
  `calc_cluster_deff(deff =)`. The single-proportion calculator has no design-effect input; it points to this module for cluster surveys.
* **Cohen's f** (Kruskal-Wallis, Friedman, repeated-measures ANOVA): enter f, or work it out from group means and SD or from eta-squared.
  **Cohen's d** (FDR and Dunnett designs): enter d, or a difference with an SD or a variance. **Log-rank:** the hazard ratio can also be
  calculated from median survival times.
* From R: `calc_means_2s_indep()`, `calc_means_2s_unequal_n()` (`diff`, `variance`, `d`), `calc_means_welch()` (`diff`, `var1`, `var2`),
  `calc_means_paired()` (`sd1`, `sd2`, `r`), `calc_cohort()` and `calc_proportion_2s()` (`OR`, `RR`, `RD`). Existing calls are unchanged. Each route is tested to give exactly the result of the plain one.
* **Information tips** (i) on the labels of the matching terms: phi, odds ratio, ICC, design effect, sensitivity, specificity, prevalence,
  allocation ratio, rate ratio, hazard ratio, absolute and relative precision, non-response.

## Effect Size tab, glossary and information tips

* **Effect Size** is a new calculator, the first group in the Plan: Sample Size list (Plan still opens on Proportions). It works out
  the number a sample-size calculator asks for from what is usually known; each result has the formula, a worked example and a source,
  and a plain reading against Cohen's conventions:
  two means (SDs **or variances**; means **or their difference**; Cohen's d, Hedges' g and an interval with the group sizes),
  d from a t statistic, d for paired measurements (from the SD of the differences, or from the two SDs and their correlation, or the
  correlation implied by all three), Cohen's f (from group means and SD, eta-squared, an F statistic or d), two proportions (give
  **one** of p1, the odds ratio, the risk ratio or the risk difference, as in OpenEpi's cohort and case-control forms; also Cohen's h and
  the number needed to treat), Cohen's w and Cramer's V (a table, a chi-square statistic, or expected proportions), a hazard ratio
  (from median survival, assuming exponential survival, or from survival or event probabilities), conversions among d, r, an odds ratio,
  R-squared and f-squared, a mean and SD from a median and IQR, and phi from a table of matched pairs.
* From R: `calc_es_two_means()`, `calc_es_from_t()`, `calc_es_paired()`, `calc_es_f()`, `calc_es_proportions()`, `calc_es_chisq_w()`,
  `calc_es_hazard_ratio()` and `calc_es_convert()`. Each is checked against a package or a defining identity (`pwr`, `cor()`,
  `t.test()`, `aov()`, `chisq.test()`, the Analyze tool's d and g), by simulation, and by round trip.
* **Sources:** Chinn 2000 (odds ratio to d, ln(OR) / 1.81 = d x pi / sqrt(3)) was read as an abstract only; Cohen 1988, Hedges 1981 and
  Hedges & Olkin 1985 were not read, and the text says so (the formulas are checked numerically). The odds-ratio conversion is marked
  approximate.
* **Information tips:** a small (i) beside a term shows its meaning on hover, on keyboard focus and on a tap (phones). The same
  definitions, about 35 terms, are on a new **Glossary** page under Find a calculator, with a filter box.
* The guide has a new route, "An effect size to enter in a calculator", and recognises phrases such as "calculate the effect size".

## Finding a calculator, dark mode, the browser version

* **Find a calculator** is now its own tab (guided questions, the list of every calculator by study design or by test, formulas).
  "Start the guide" and the new "Browse all calculators" button on Home open it at the top of the page; before, they opened a folded
  section below the visible part of the page and seemed to do nothing. On a phone the tab is "Find".
* **Browser version (GitHub Pages):** calculators are no longer loaded one by one in the background. R runs on the page's single
  thread there, so a click waited behind the queue: "Start the guide" took 80 s and a Home button 72 s on the published site; now 5 s
  and 1.5 s. A calculator loads when it is opened; the "Loading calculators" bar is not shown there.
* **Dark mode:** the guide's "describe your study" box, the formula preview and a note in the attrition calculator kept a white
  background with light text (contrast 1.3:1). They now use the theme's colours; a contrast check over every page found nothing else.
* **The guide** asks how a continuous outcome is summarised: mean and SD, or median and IQR. Both lead to the paired / unpaired
  mean-difference calculators; with a median and IQR the result explains how to estimate a mean and SD and offers the rank-based
  test. The free-text box recognises "median", "IQR" and "interquartile".

## Effect sizes from what people usually know

* **Case-control (unmatched and matched):** the effect can be given as the proportion of cases exposed (p1) instead of the odds
  ratio (`p1 =`); OR = p1 (1 - p0) / (p0 (1 - p1)), the relation the Dupont formula uses. Both are shown.
* **Matched case-control:** phi can be calculated from a table of matched pairs (both exposed, case only, control only, neither):
  `calc_matched_pairs_phi()`, the phi coefficient of the pairs table; checked against `cor()` and by simulation of Dupont's model.
* **Log-rank:** the hazard ratio can be calculated from pE and pC (proportional hazards: HR = log(1 - pE) / log(1 - pC)); an entered
  HR that differs from it by more than 10% gives a warning.
* **Rates (two groups, negative binomial):** the rate ratio can be given as the second group's rate.
* **Means:** `calc_mean_sd_from_median_iqr()` and a converter in the Means calculator estimate a mean and SD from a median and IQR
  (Wan, Wang, Liu & Tong, BMC Med Res Methodol 2014;14:135, scenario C3; read through PubMed Central; checked by simulation).

## Absolute and relative precision, non-response

* The five precision-based calculators (single proportion, single mean, cluster survey of a proportion, incidence rate, diagnostic
  accuracy) take the precision as **absolute** (+/- d on the scale of the estimate) or **relative** (+/- a fraction of it, d = epsilon x
  estimate). Single proportion, incidence rate (`epsilon =`) and diagnostic accuracy (`error = "relative"`) gain the relative form; means
  and the cluster survey already had it.
* **Refused:** a precision whose interval would pass 0 or 1 (d >= p or d >= 1 - p for a proportion, sensitivity or specificity) and a
  relative precision of 100% or more.
* **Warned, not refused:** a relative precision above 20% (a common rule of thumb; no published source checked, and the text says so); a
  proportion below 10% with d above one-fourth of it (Pourhoseingholi, Vahedi & Rahimzadeh, Gastroenterol Hepatol Bed Bench
  2013;6:14-17), applied by the app to 1 - p above 90%; for a mean, an absolute precision as large as the mean. The warnings are in the
  result's `precision_notes`.
* **Non-response / loss to follow-up** (`nonresponse =`): the number to enrol is n / (1 - r), rounded up (`n_enrolled`); for the cluster
  survey each cluster selects b / (1 - r) and the number of clusters is unchanged; for a rate the person-time to plan is divided by
  1 - r.
* Each calculator shows its precision both ways under the inputs and has a "When should I use absolute or relative precision?" panel.
  The protocol paragraph, CSV and JSON state the precision type and the inflation.
* Verified against Pourhoseingholi et al.'s Table 1 (8 of 9 cells; the ninth, p = 0.05 with d = 0.1, is now refused) and against
  `epiR::epi.sssimpleestb()` for relative and absolute precision.

# epidemiologysuite 1.0.0

First release (tag `v1.0.0`). The package was called `epidemiologicasuite` until 30 October 2026, when it followed the renaming of the
GitHub repository to `Epidemiology_suite`; the app is shown to people as **Epidemiological suite**.

## What it contains

* **Plan: Sample Size.** 50 calculator modules covering 159 study designs (proportions, means, diagnostic accuracy, agreement, case-control
  and cohort studies, clinical trials, survival, prediction models, cluster and multilevel designs, non-parametric and other tests, and
  more). Each calculator shows its formula, a worked example and a citable source, and says when a formula is derived rather than
  published or a source was not read.
* **Several measurements per patient** (eyes, lesions, patches, teeth, split-face): patients needed when treatment is given to whole
  patients (two means, two proportions) or to each patient's units (two means), units per patient needed for a fixed number of patients,
  and the floor that extra units cannot get below.
* **Analyze.** 11 summary-data tools (2 x 2 tables, rates, Mantel-Haenszel, standardization, diagnostic accuracy, vaccine efficacy and
  others), plus planning tools (randomization lists, attrition inflation), survey tools (sample selection, EPI 30 x 7 clusters, survey
  weights), outbreak and surveillance tools (attack rates, EARS and CUSUM aberration detection) and SIR / SEIR teaching models.
* **Design wizard and plain-language search.** Describe a study in words, or answer a few questions, and the app suggests calculators.
  In R, `ss_find()` does the same (also as an RStudio add-in).
* **Cite tab.** The citation in APA, Vancouver, Harvard, IEEE, MLA, Chicago, BibTeX and RIS, and a sentence for a Methods section, with
  copy and download buttons; `citation("epidemiologysuite")` and `CITATION.cff` too. Archived on Zenodo: doi:10.5281/zenodo.23794230.

## From R

* All 195 `calc_*()` functions are exported, each with a help page, every argument documented, a description of the returned
  `ss_result` object and an example that runs. `print()` and `format()` methods are registered for `ss_result`.
* `run_app()` and `epidemiologysuite_app()` start the application. Setting the environment variable `EPIDEMIOLOGYSUITE_OPEN` to a design
  key makes a deployment open on that calculator.
* Vignettes: getting started, sample size from R, analyze from R.

## Interface and accessibility

* Task-first Home page, search from every page, calculator pages with export and power-curve panels folded away, advanced options for
  the main calculators, a dark mode, and a phone layout with a bottom tab bar.
* An axe-core scan (WCAG 2.0 / 2.1 A and AA) of every calculator, light and dark, desktop and phone, finds no violations. A person's
  keyboard and screen-reader walk-through, dark-mode plots and a real-phone layout check are still to do.

## Where it runs

* In the browser (Shinylive / webR) on GitHub Pages, as a phone and server version on Posit Connect Cloud, as a Docker image, and as this
  R package. Phones and tablets are sent to the Connect version when its address is set.

## Verification

* Every formula is checked numerically against a published example, a real package (for example `pwr`, `clusterPower` and
  `powerlmm`) or a simulation; the packages used as checks are only suggested, never required at run time.
* The tests cover every calculator, the catalog and wizard, the help pages and a headless-browser smoke test of the interface.

## Known limits

* Slow Monte Carlo designs run inside the user's session and block other users on a shared server; running them in the background is
  planned.
* The browser build needs about 1 GB of memory and a large download, which is why phones are sent to the server version.
* Not yet checked: a real phone and Safari, the free-plan limits of Connect Cloud, and the package name against CRAN's rules
  (`available::available()`).
