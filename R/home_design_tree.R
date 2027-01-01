# Flat-registry decision tree for the "Which calculator?" wizard
# (docs/design_identification_algorithm.md). Routes a guided Q&A session to
# either a built catalog entry (see home_catalog.R) or an honest "not yet
# built" terminal naming what is missing and why (an open item of docs/CHECKLIST.md) --
# never a silent guess and never a broken link.
#
# Node shape:
#   Question node:  id, stage, question, help (optional),
#                    options = list(list(label=, next_id=, set=(optional flag list)))
#   Terminal node:   id, terminal = TRUE, design (label shown to user),
#                    catalog_key (string, or function(flags) -> string/NULL,
#                                 for terminals whose module depends on an
#                                 earlier answer -- e.g. continuous vs binary),
#                    would_use / citation (only when not built),
#                    guidance = TRUE (only for non-calculator guidance panels,
#                                 e.g. qualitative research -- no numeric N),
#                    note (optional extra text shown regardless of built state)
#
# `next_id` may also be a function(flags) -> id, for the same "depends on an
# earlier answer" reason. `flags` accumulate as the user answers (`outcome`:
# "continuous"|"binary", `cluster`: TRUE/FALSE, `tsa_outcome`) rather than
# being threaded through as separate tree branches, to keep the node count
# from exploding combinatorially (Stage 5 in the source document makes the
# identical point about modifiers).
#
# Option order matters for nodes that have free-text rules
# (design_free_text.R refers to options by position): only ever APPEND
# options to root, est_type, allocation, selection_basis, cc_matching,
# outcome_type, groups_count and dependence_q.
#
# Coverage contract (tests/testthat/test-design_tree.R): every built entry in
# calculator_catalog, and so every module in the navbar, is reachable from
# root. The last root option ("I already know which test...") is generated
# from home_catalog.R's test_families, so home_catalog.R must be loaded
# before this file. Package files load in alphabetical (C-locale) order, which is
# why this file is named home_design_tree.R (it sorts after home_catalog.R) --
# do not rename it to something that sorts before "home_catalog.R".

# Terminal constructors -- keep the node list below readable.
.term <- function(id, design, key, note = NULL) {
  list(id = id, terminal = TRUE, design = design, catalog_key = key, note = note)
}
.term_open <- function(id, design, would_use, citation = "-", note = NULL) {
  list(id = id, terminal = TRUE, design = design, would_use = would_use,
       citation = citation, note = note)
}
.by_outcome <- function(continuous, binary) {
  force(continuous); force(binary)
  function(flags) if (identical(flags$outcome, "continuous")) continuous else binary
}

.qual_note <- paste(
  "Sample size in qualitative research is justified, not calculated: the guidance module explains information power (Malterud,",
      "Siersma & Guassora 2016) and saturation (Guest, Bunce & Johnson 2006).")

design_nodes <- list(

  root = list(
    id = "root", stage = 1,
    question = "What is the primary purpose of your study?",
    help = "If there is a hypothesis, or a difference or association is to be tested, choose \"Compare\". If the study only describes its own population, with no comparison, choose \"Estimate\".",
    options = list(
      list(label = "Estimate a parameter with precision (prevalence, mean, rate...)", next_id = "est_type"),
      list(label = "Compare groups / test an association or hypothesis", next_id = "allocation"),
      list(label = "Build or validate a prediction/prognostic model", next_id = "pred_type"),
      list(label = "Assess the accuracy of a diagnostic test", next_id = "diag_type"),
      list(label = "Assess agreement/reliability between raters or methods", next_id = "agree_scale"),
      list(label = "Explore experiences or meanings (qualitative)", next_id = "qual_approach"),
      list(label = "Plan a meta-analysis (number of studies, or trial sequential analysis)", next_id = "meta_type", set = list(design = "sr_meta")),
      list(label = "Study the relationship between variables (correlation / regression)", next_id = "rel_type"),
      list(label = "Something else: survey sampling, scale development, rare events, animal studies, pilots, health economics, genetics", next_id = "other_purpose"),
      list(label = "Analyze counts I already have (a 2x2 table: risk ratio, odds ratio, ...)", next_id = "analyze_type"),
      list(label = "Plan study logistics: a randomization list, enrolling extra for attrition, selecting a survey sample, or survey weights", next_id = "planning_type"),
      list(label = "I already know which statistical test I will use -- browse by test family", next_id = "bytest_family"),
      list(label = "Review published studies (systematic or scoping review, umbrella review, qualitative evidence synthesis)", next_id = "review_type"),
      list(label = "Combine a qualitative and a quantitative part (mixed methods)", next_id = "mm_sequence"),
      list(label = "Describe one patient or a short series of patients (case report, case series)", next_id = "case_desc")
    )
  ),

  analyze_type = list(
    id = "analyze_type", stage = 1,
    question = "What do you want to analyze from counts you already have?",
    options = list(
      list(label = "An exposure-outcome association (2x2 table: risk ratio, odds ratio, ...)", next_id = "analyze_design"),
      list(label = "An association adjusted for a confounder (stratified 2x2 tables, Mantel-Haenszel)", next_id = "analyze_mh_design"),
      list(label = "Incidence rates from events and person-time (one rate, or a rate ratio of two groups)", next_id = "analyze_rate_type"),
      list(label = "Paired data, agreement between raters, or a trend across ordered groups (McNemar, kappa, chi-square for trend)", next_id = "analyze_paired_type"),
      list(label = "Rates for populations with different age structures: standardized rates or an SMR", next_id = "analyze_std_type"),
      list(label = "Compare two groups from summary figures: two proportions (difference, ratio, odds ratio) or two means", next_id = "analyze_compare_type"),
      list(label = "Vaccine efficacy or effectiveness (1 - relative risk) from a trial, cohort or case-control study", next_id = "analyze_vaccine_type"),
      list(label = "A diagnostic test (sensitivity, specificity, PPV, NPV from a test-by-disease table)", next_id = "term_analyze_dx_single"),
      list(label = "Two or more diagnostic tests used together (serial / parallel testing)", next_id = "term_analyze_dx_combined"),
      list(label = "A confidence interval for a proportion, or for a mean and standard deviation", next_id = "analyze_ci_type"),
      list(label = "An outbreak investigation: attack rates, which food or exposure, secondary attack rate, case fatality", next_id = "analyze_outbreak_type"),
      list(label = "A series of case counts over time: has there been an unusual rise (aberration detection)?", next_id = "analyze_surv_type"),
      list(label = "The results of several studies, to pool them (meta-analysis: fixed and random effects, forest plot)", next_id = "analyze_meta_type")
    )
  ),

  analyze_outbreak_type = list(
    id = "analyze_outbreak_type", stage = 1,
    question = "Which outbreak measure do you need?",
    options = list(
      list(label = "The attack rate (cases / population at risk)", next_id = "term_analyze_outbreak_attack"),
      list(label = "Attack rates by exposure and risk ratios: which food or event was the vehicle?", next_id = "term_analyze_outbreak_exposure"),
      list(label = "The secondary attack rate among contacts", next_id = "term_analyze_outbreak_secondary"),
      list(label = "Case fatality (deaths / cases), with the bias while an outbreak runs", next_id = "term_analyze_outbreak_cfr")
    )
  ),

  analyze_surv_type = list(
    id = "analyze_surv_type", stage = 1,
    question = "Which aberration-detection method?",
    options = list(
      list(label = "EARS C1, C2, C3 (compare each day with the last few days)", next_id = "term_analyze_surveillance_ears"),
      list(label = "CUSUM (accumulates small excesses over a baseline period; normal or Poisson)", next_id = "term_analyze_surveillance_cusum"),
      list(label = "Choosing the CUSUM threshold: false-alarm rate and detection delay (run lengths)", next_id = "term_analyze_surveillance_cusum_arl"),
      list(label = "Seasonal counts with several years of history: compare with the same weeks of past years (Farrington)", next_id = "term_analyze_surveillance_farrington")
    )
  ),

  analyze_compare_type = list(
    id = "analyze_compare_type", stage = 1,
    question = "What are the two groups' summary figures?",
    options = list(
      list(label = "Events and sample sizes (two proportions)", next_id = "term_analyze_compare_proportions"),
      list(label = "Sample size, mean and standard deviation (two means)", next_id = "term_analyze_compare_means")
    )
  ),

  analyze_std_type = list(
    id = "analyze_std_type", stage = 1,
    question = "What do you have?",
    options = list(
      list(label = "Stratum-specific events and person-time for my group(s) and a standard population: direct standardization", next_id = "term_analyze_std_direct"),
      list(label = "My group's person-time by stratum and reference rates from a larger population: indirect standardization (SMR)", next_id = "term_analyze_std_indirect"),
      list(label = "Observed and expected numbers of events already: SMR with a confidence interval", next_id = "term_analyze_std_smr")
    )
  ),

  analyze_paired_type = list(
    id = "analyze_paired_type", stage = 1,
    question = "Which of these describes your counts?",
    options = list(
      list(label = "The same subjects classified twice (two tests, before/after, matched pairs): McNemar", next_id = "term_analyze_mcnemar"),
      list(label = "Two raters or tests classifying the same subjects: how well do they agree (kappa)?", next_id = "term_analyze_kappa"),
      list(label = "Proportions across ordered groups (dose levels, age bands): is there a trend?", next_id = "term_analyze_trend")
    )
  ),

  planning_type = list(
    id = "planning_type", stage = 1,
    question = "What do you need to plan?",
    options = list(
      list(label = "A randomization list (permuted blocks, strata, simple, minimization, clusters or stepped wedge), reproducible from a seed", next_id = "planning_rand_type"),
      list(label = "How many to enroll to allow for attrition, non-response or non-compliance", next_id = "planning_attr_type"),
      list(label = "Select the units of a survey sample from a list (random, systematic, PPS, WHO EPI 30 x 7 clusters)", next_id = "planning_sel_type"),
      list(label = "Survey weights: design weights, nonresponse adjustment, effective sample size", next_id = "planning_weight_type"),
      list(label = "Infectious-disease models: herd immunity and vaccination coverage, an SIR / SEIR epidemic, R0", next_id = "planning_epi_type"),
      list(label = "An effect size to enter in a calculator: Cohen's d, f, h or w, an odds ratio, a hazard ratio, a mean and SD from a median", next_id = "effect_size_type")
    )
  ),

  effect_size_type = list(
    id = "effect_size_type", stage = 1,
    question = "Which effect size do you need to work out?",
    options = list(
      list(label = "Cohen's d for two means, from means and SDs or variances", next_id = "term_es_two_means"),
      list(label = "Cohen's d from a t statistic", next_id = "term_es_from_t"),
      list(label = "d for paired (before-after) measurements", next_id = "term_es_paired"),
      list(label = "Cohen's f for three or more means (ANOVA)", next_id = "term_es_anova_f"),
      list(label = "An odds ratio, risk ratio, risk difference or Cohen's h from two proportions (also case-control)", next_id = "term_es_proportions"),
      list(label = "Cohen's w for a chi-square test", next_id = "term_es_chisq_w"),
      list(label = "A hazard ratio from median survival or survival probabilities", next_id = "term_es_hazard_ratio"),
      list(label = "Convert between d, r, an odds ratio, R-squared and f-squared", next_id = "term_es_convert"),
      list(label = "A mean and SD from a median and interquartile range", next_id = "term_es_median_iqr"),
      list(label = "phi from a table of matched case-control pairs", next_id = "term_es_matched_pairs")
    )
  ),

  planning_epi_type = list(
    id = "planning_epi_type", stage = 1,
    question = "What do you want from the infectious-disease model?",
    options = list(
      list(label = "The herd-immunity threshold and the vaccination coverage needed", next_id = "term_epi_model_herd"),
      list(label = "Simulate an epidemic (SIR / SEIR) with vaccination: final size, peak, infections averted", next_id = "term_epi_model_sim"),
      list(label = "Estimate R0 from a growth rate or a final attack fraction", next_id = "term_epi_model_r0"),
      list(label = "An endemic infection over years: births, deaths, waning immunity, vaccinating newborns", next_id = "term_epi_model_endemic"),
      list(label = "A vaccination campaign started during the epidemic: how many infections it averts", next_id = "term_epi_model_campaign"),
      list(label = "Age groups that mix unevenly (a contact matrix): the epidemic and vaccination by group", next_id = "term_epi_model_age")
    )
  ),

  planning_sel_type = list(
    id = "planning_sel_type", stage = 1,
    question = "How should the survey units be selected?",
    options = list(
      list(label = "A simple random sample from a list", next_id = "term_survey_select_srs"),
      list(label = "A systematic sample (every k-th unit from a random start)", next_id = "term_survey_select_systematic"),
      list(label = "Units chosen in proportion to size (PPS), for example clusters", next_id = "term_survey_select_pps"),
      list(label = "The clusters of a WHO EPI 30 x 7 survey", next_id = "term_survey_select_epi"),
      list(label = "Two stages: clusters by PPS, then a random sample of the households listed in each", next_id = "term_survey_select_two_stage")
    )
  ),

  planning_weight_type = list(
    id = "planning_weight_type", stage = 1,
    question = "What do you need for the weights?",
    options = list(
      list(label = "Design weights and nonresponse adjustment by weighting class", next_id = "term_survey_weights_classes"),
      list(label = "Effective sample size and design effect of a list of weights (Kish)", next_id = "term_survey_weights_kish"),
      list(label = "Rake the weights to known population totals of two variables (with trimming)", next_id = "term_survey_weights_rake"),
      list(label = "Response, cooperation, refusal and contact rates from case dispositions (AAPOR)", next_id = "term_survey_response_rates"),
      list(label = "A mean or proportion from my survey data, with its standard error and design effect", next_id = "term_survey_estimate")
    )
  ),

  planning_rand_type = list(
    id = "planning_rand_type", stage = 1,
    question = "Which kind of randomization list?",
    options = list(
      list(label = "Permuted blocks (balanced after every block; fixed or random block sizes)", next_id = "term_plan_randomization_block"),
      list(label = "Permuted blocks within strata (sites or prognostic groups)", next_id = "term_plan_randomization_stratified"),
      list(label = "Simple (unrestricted) randomization", next_id = "term_plan_randomization_simple"),
      list(label = "Minimization: balance several factors (sex, age, site) as participants enrol", next_id = "term_plan_randomization_minimization"),
      list(label = "Whole clusters (clinics, villages) to arms, optionally within strata", next_id = "term_plan_randomization_cluster"),
      list(label = "Few clusters, balanced on several of their characteristics at once (constrained randomization)", next_id = "term_plan_randomization_constrained"),
      list(label = "A stepped wedge: clusters to the sequences that switch to the intervention", next_id = "term_plan_randomization_stepped_wedge")
    )
  ),

  planning_attr_type = list(
    id = "planning_attr_type", stage = 1,
    question = "What do you expect to lose?",
    options = list(
      list(label = "Participants lost at one or several stages (non-response, loss to follow-up, unusable data)", next_id = "term_plan_attrition_stages"),
      list(label = "Different numbers lost in each arm", next_id = "term_plan_attrition_arms"),
      list(label = "Participants who stop the treatment or cross over (drop-out / drop-in)", next_id = "term_plan_attrition_noncompliance")
    )
  ),

  analyze_vaccine_type = list(
    id = "analyze_vaccine_type", stage = 1,
    question = "What data do you have for the vaccine comparison?",
    options = list(
      list(label = "Cases and number of participants in a vaccinated and an unvaccinated group (attack rates)", next_id = "term_analyze_vaccine_risk"),
      list(label = "Cases and person-time in each group (incidence rates)", next_id = "term_analyze_vaccine_rate"),
      list(label = "Vaccinated and unvaccinated cases and controls (case-control or test-negative design)", next_id = "term_analyze_vaccine_odds")
    )
  ),

  analyze_rate_type = list(
    id = "analyze_rate_type", stage = 1,
    question = "What do you want to do with your events and person-time?",
    options = list(
      list(label = "A confidence interval for one incidence rate", next_id = "term_analyze_rate_single"),
      list(label = "Compare two groups: rate ratio, rate difference, attributable fractions", next_id = "term_analyze_rate_ratio"),
      list(label = "Compare two groups within strata of a confounder: adjusted (Mantel-Haenszel) rate ratio and rate difference", next_id = "term_analyze_rate_stratified")
    )
  ),

  analyze_mh_design = list(
    id = "analyze_mh_design", stage = 1,
    question = "How were the subjects in your stratified tables sampled?",
    help = "Risk ratios and risk differences can only be estimated if subjects were followed from exposure to outcome (or sampled without regard to either); a case-control sample gives the odds ratio only.",
    options = list(
      list(label = "Followed from exposure to outcome, or a cross-sectional survey (cohort / trial / cross-sectional)", next_id = "term_analyze_mh_cohort"),
      list(label = "Sampled by outcome: cases and controls", next_id = "term_analyze_mh_case_control")
    )
  ),

  # Meta-analysis of study results (WB-01, built 16 Nov 2026)
  analyze_meta_type = list(
    id = "analyze_meta_type", stage = 1,
    question = "What does each study report?",
    help = "Pool only results of the same kind. Each study needs its estimate with a confidence interval or a standard error.",
    options = list(
      list(label = "A ratio: odds ratio, risk ratio, rate ratio or hazard ratio", next_id = "term_analyze_meta_ratio"),
      list(label = "A difference: mean difference or risk difference", next_id = "term_analyze_meta_difference")
    )
  ),
  term_analyze_meta_ratio = .term("term_analyze_meta_ratio", "Meta-analysis of ratios", "analyze_meta_ratio"),
  term_analyze_meta_difference = .term("term_analyze_meta_difference", "Meta-analysis of differences", "analyze_meta_difference"),

  analyze_ci_type = list(
    id = "analyze_ci_type", stage = 1,
    question = "Which summary figures do you have?",
    options = list(
      list(label = "A proportion: x events out of n", next_id = "term_analyze_ci_proportion"),
      list(label = "A mean and standard deviation from a sample of size n", next_id = "term_analyze_ci_mean")
    )
  ),

  analyze_design = list(
    id = "analyze_design", stage = 1,
    question = "How were the subjects in your 2x2 table sampled?",
    help = "This decides which measures are valid: risks (and so risk ratio, risk difference, number needed) can only be estimated if subjects were followed from exposure to outcome or sampled without regard to either.",
    options = list(
      list(label = "Followed from exposure to outcome (cohort study or trial)", next_id = "term_analyze_2x2_cohort"),
      list(label = "Exposure and outcome measured together (cross-sectional / survey)", next_id = "term_analyze_2x2_cross_sectional"),
      list(label = "Sampled by outcome: cases and controls", next_id = "term_analyze_2x2_case_control")
    )
  ),

  other_purpose = list(
    id = "other_purpose", stage = 1,
    question = "Which of these best describes the study?",
    options = list(
      list(label = "A survey with a sampling scheme (cluster, multistage, stratified, LQAS, population size)", next_id = "survey_type"),
      list(label = "Developing or validating a scale/questionnaire (factor analysis, SEM, IRT)", next_id = "psych_type"),
      list(label = "Rare events or surveillance (no events seen, detecting at least one case)", next_id = "rare_type"),
      list(label = "An animal / preclinical experiment", next_id = "animal_type"),
      list(label = "A pilot or feasibility study (ahead of a main trial)", next_id = "term_pilot"),
      list(label = "A health-economic value-of-information analysis (EVPI / EVSI)", next_id = "voi_type"),
      list(label = "A genetic or genomic study (GWAS, gene-environment, microarray)", next_id = "gen_type"),
      list(label = "Not a study: a teaching demonstration (standard error, confidence intervals, power by simulation)", next_id = "teach_type")
    )
  ),

  teach_type = list(
    id = "teach_type", stage = 1,
    question = "Which demonstration?",
    options = list(
      list(label = "The sampling distribution of the mean (standard error, central limit theorem)", next_id = "term_teach_sampling"),
      list(label = "How often confidence intervals contain the true value (coverage)", next_id = "term_teach_coverage"),
      list(label = "Power by simulating the trial many times", next_id = "term_teach_power")
    )
  ),

  # ---------------------------------------------------------------- sec. 1F ----
  meta_type = list(
    id = "meta_type", stage = 1,
    question = "What do you need for the meta-analysis?",
    options = list(
      list(label = "How many studies a planned pairwise meta-analysis needs (power)", next_id = "term_meta_power"),
      list(label = "Required information size for a cumulative meta-analysis of trials (trial sequential analysis)", next_id = "tsa_outcome"),
      list(label = "Network meta-analysis (several treatments compared indirectly)", next_id = "term_nma"),
      list(label = "Pool the results of studies I already have (pooled estimate, heterogeneity, forest plot)", next_id = "analyze_meta_type")
    )
  ),

  tsa_outcome = list(
    id = "tsa_outcome", stage = 1,
    question = "What outcome metric will the meta-analysis pool?",
    help = paste(
      "Trial sequential analysis (TSA) computes the required/optimal",
      "information size (RIS/OIS) -- the meta-analysis-level analogue of",
      "a single trial's sample size -- for a planned or",
      "cumulatively-updated meta-analysis of trials."
    ),
    options = list(
      list(label = "Risk ratio (RR)", next_id = "term_tsa", set = list(tsa_outcome = "RR")),
      list(label = "Odds ratio (OR)", next_id = "term_tsa", set = list(tsa_outcome = "OR")),
      list(label = "Risk difference (RD)", next_id = "term_tsa", set = list(tsa_outcome = "RD")),
      list(label = "Mean difference (MD)", next_id = "term_tsa", set = list(tsa_outcome = "MD"))
    )
  ),

  # ---------------------------------------------------------------- sec. 1A ----
  est_type = list(
    id = "est_type", stage = 1,
    question = "What are you estimating?",
    help = "No comparison group and no hypothesis: only a target precision (confidence interval width) and a confidence level.",
    options = list(
      list(label = "A proportion / prevalence", next_id = "term_prop_precision", set = list(design = "descriptive_cs")),
      list(label = "A mean", next_id = "term_mean_precision", set = list(design = "descriptive_cs")),
      list(label = "An incidence rate", next_id = "term_rate_precision"),
      list(label = "A ratio (risk ratio / odds ratio / rate ratio)", next_id = "ratio_type"),
      list(label = "Sensitivity or specificity of a test", next_id = "diag_type"),
      list(label = "An ICC or kappa (agreement)", next_id = "agree_scale"),
      list(label = "A standard deviation / variance", next_id = "term_sd_precision"),
      list(label = "The size of a hidden or hard-to-count population (capture-recapture)", next_id = "term_capture_recapture"),
      list(label = "A prevalence from a cluster, multistage or stratified survey", next_id = "survey_type", set = list(design = "descriptive_cs")),
      list(label = "An upper bound on a rare event rate when no events were seen", next_id = "term_rule3_bound")
    )
  ),

  ratio_type = list(
    id = "ratio_type", stage = 1,
    question = "Which ratio?",
    options = list(
      list(label = "Risk ratio (cohort / trial)", next_id = "term_ratio_rr"),
      list(label = "Odds ratio (case-control / cross-sectional)", next_id = "term_ratio_or"),
      list(label = "Rate ratio (person-time)", next_id = "term_ratio_rate")
    )
  ),

  # ---------------------------------------------------------------- sec. 1D ----
  diag_type = list(
    id = "diag_type", stage = 1,
    question = "What do you need for the diagnostic test?",
    options = list(
      list(label = "Precision for sensitivity/specificity, no reference value", next_id = "term_diag_precision"),
      list(label = "Whether sensitivity/specificity differs from a known/reference value", next_id = "term_diag_vs_ref"),
      list(label = "Compare two tests on two independent groups of subjects", next_id = "term_diag_two_indep"),
      list(label = "Compare two tests on the same subjects (paired)", next_id = "term_diag_two_paired"),
      list(label = "Predictive values (PPV/NPV)", next_id = "term_ppv_npv"),
      list(label = "Area under the ROC curve (AUC)", next_id = "auc_type"),
      list(label = "Likelihood ratios (LR+ / LR-)", next_id = "term_diag_lr"),
      list(label = "Diagnostic odds ratio (DOR)", next_id = "term_diag_dor"),
      list(label = "Several readers read the same cases (multi-reader multi-case, MRMC)", next_id = "term_mrmc")
    )
  ),

  auc_type = list(
    id = "auc_type", stage = 1,
    question = "Which AUC question?",
    options = list(
      list(label = "One test: is its AUC better than chance (0.5)?", next_id = "term_auc_single"),
      list(label = "Two tests on the same subjects (correlated AUCs)", next_id = "term_auc_paired"),
      list(label = "Two tests on different subjects (independent AUCs)", next_id = "term_auc_unpaired")
    )
  ),

  # ---------------------------------------------------------------- sec. 1E ----
  agree_scale = list(
    id = "agree_scale", stage = 1,
    question = "What is the scale of the outcome being rated or measured?",
    options = list(
      list(label = "Categorical (e.g. present/absent, disease grade)", next_id = "term_kappa"),
      list(label = "Continuous -- reliability coefficient (ICC)", next_id = "term_icc"),
      list(label = "Continuous -- limits of agreement (Bland-Altman)", next_id = "term_bland_altman"),
      list(label = "Continuous -- concordance correlation (CCC)", next_id = "term_ccc"),
      list(label = "Scale internal consistency (Cronbach's alpha)", next_id = "term_cronbach"),
      list(label = "Method comparison by regression (Deming / Passing-Bablok)", next_id = "term_deming"),
      list(label = "Ordinal categories, two raters, near-misses count partly (weighted kappa)", next_id = "term_kappa_weighted")
    )
  ),

  # ---------------------------------------------------------------- sec. 1C ----
  pred_type = list(
    id = "pred_type", stage = 1,
    question = "Developing a new model, validating an existing one, or studying one prognostic factor?",
    help = paste("Development sample sizes follow Riley et al.'s criteria (minimize overfitting, precise intercept/R-squared), not a single hypothesis test.",
                 "A prognostic factor study is different: it asks whether one factor (a biomarker, a drug, a stage) is associated with the later",
                 "outcome, usually adjusted for the known prognostic factors, and is planned as a test of that factor's coefficient."),
    options = list(
      list(label = "Develop a model -- binary outcome (logistic)", next_id = "term_pred_binary"),
      list(label = "Develop a model -- continuous outcome (linear)", next_id = "term_pred_continuous"),
      list(label = "Develop a model -- time-to-event outcome (Cox / survival)", next_id = "term_pred_survival"),
      list(label = "Externally validate an existing model -- binary outcome", next_id = "term_pred_extval"),
      list(label = "Externally validate an existing model -- time-to-event outcome", next_id = "term_pred_extval_tte"),
      list(label = "Update / recalibrate a model, or a machine-learning model", next_id = "term_pred_updating"),
      list(label = "Prognostic factor study: the effect of one factor on the outcome, adjusted for others (not a model)", next_id = "progfactor_outcome")
    )
  ),

  # FIND-29: a prognostic factor study is a regression on the factor (Cox, logistic or linear), the factor's adjustment for the other
  # prognostic factors entering as its R-squared with them (the variance inflation in calc_cox_*() rho2 and
  # calc_logistic_*_adjusted() r2).
  progfactor_outcome = list(
    id = "progfactor_outcome", stage = 1,
    question = "What is the outcome of the prognostic factor study?",
    help = "The factor's effect is tested in the regression model that fits the outcome; give how strongly the factor is correlated with the other covariates in the model (R-squared) where the calculator asks for it.",
    options = list(
      list(label = "Time to an event (death, recurrence, progression): Cox regression", next_id = "cox_type"),
      list(label = "An event by a fixed time (e.g. 30-day mortality, yes / no): logistic regression", next_id = "logit_type"),
      list(label = "A measured value (a score, a level): linear regression", next_id = "reg_type")
    )
  ),

  # --------------------------------------------- relationships (sec.  Part 2) ----
  rel_type = list(
    id = "rel_type", stage = 3,
    question = "What kind of relationship?",
    options = list(
      list(label = "Correlation between two variables", next_id = "corr_type"),
      list(label = "Regression with a continuous outcome (linear regression, ANOVA/ANCOVA)", next_id = "reg_type"),
      list(label = "Regression with a binary outcome (logistic regression)", next_id = "logit_type"),
      list(label = "Regression with an ordinal outcome (proportional odds)", next_id = "term_ordinal"),
      list(label = "Regression with a count / rate outcome (Poisson regression)", next_id = "term_poisson_reg"),
      list(label = "Regression with a time-to-event outcome (Cox regression)", next_id = "cox_type"),
      list(label = "Regression with an unordered outcome of 3+ categories (multinomial logistic regression)", next_id = "term_multinomial")
    )
  ),

  corr_type = list(
    id = "corr_type", stage = 3,
    question = "Which correlation question?",
    options = list(
      list(label = "Pearson correlation (two continuous, roughly normal variables)", next_id = "term_corr_pearson"),
      list(label = "Spearman rank correlation", next_id = "term_corr_spearman"),
      list(label = "Kendall's tau", next_id = "term_kendall"),
      list(label = "Point-biserial (one binary, one continuous variable)", next_id = "term_corr_pb"),
      list(label = "Partial correlation (controlling for covariates)", next_id = "term_corr_partial"),
      list(label = "Compare two correlations from independent samples", next_id = "term_corr_two_indep"),
      list(label = "Compare two overlapping correlations in the same sample", next_id = "term_corr_two_dep"),
      list(label = "Compare two correlations in the same sample that share no variable (four variables)", next_id = "term_corr_two_nonoverlap")
    )
  ),

  reg_type = list(
    id = "reg_type", stage = 3,
    question = "Which linear-model question?",
    options = list(
      list(label = "One predictor's slope (simple linear regression)", next_id = "term_reg_slope"),
      list(label = "Overall R-squared of a multiple regression", next_id = "term_reg_r2"),
      list(label = "R-squared increase when adding predictors (hierarchical regression)", next_id = "term_reg_r2_increase"),
      list(label = "Factorial ANOVA / ANCOVA (main effects, interactions, covariates)", next_id = "term_anova_general")
    )
  ),

  logit_type = list(
    id = "logit_type", stage = 3,
    question = "What kind of predictor, and is the model adjusted for other covariates?",
    options = list(
      list(label = "Binary predictor, unadjusted", next_id = "term_logit_bin"),
      list(label = "Continuous predictor, unadjusted", next_id = "term_logit_cont"),
      list(label = "Binary predictor, adjusted for other covariates", next_id = "term_logit_bin_adj"),
      list(label = "Continuous predictor, adjusted for other covariates", next_id = "term_logit_cont_adj")
    )
  ),

  cox_type = list(
    id = "cox_type", stage = 3,
    question = "What kind of covariate is being tested in the Cox model?",
    options = list(
      list(label = "Binary covariate (e.g. treatment vs. control)", next_id = "term_cox_binary"),
      list(label = "Continuous covariate (e.g. a biomarker)", next_id = "term_cox_continuous")
    )
  ),

  # ------------------------------------------------------ specialised ----
  survey_type = list(
    id = "survey_type", stage = 1,
    question = "What is the sampling scheme?",
    options = list(
      list(label = "Simple random sampling of individuals", next_id = "term_prop_precision"),
      list(label = "Cluster / multistage survey, planned step by step (sample size, design effect, clusters, PPS, households, respondent)",
           next_id = "term_survey_plan"),
      list(label = "Cluster / multistage sampling, equal cluster sizes (design effect)", next_id = "term_cluster_deff"),
      list(label = "Cluster / multistage sampling, unequal cluster sizes", next_id = "term_cluster_deff_var"),
      list(label = "Cluster sampling, and I want to calculate the design effect from the variance between clusters", next_id = "term_cluster_deff_calc"),
      list(label = "WHO EPI-style cluster survey (e.g. 30 x 7)", next_id = "term_cluster_survey"),
      list(label = "Two-stage PPS sampling -- how many per cluster (optimal allocation)", next_id = "term_cluster_pps"),
      list(label = "Stratified sampling (allocate across strata)", next_id = "term_stratified"),
      list(label = "Lot quality assurance sampling (LQAS) -- classify areas as pass/fail", next_id = "term_lqas"),
      list(label = "LQAS with the sample taken in clusters (C-LQAS)", next_id = "term_lqas_cluster"),
      list(label = "Estimate a population's size (capture-recapture)", next_id = "term_capture_recapture")
    )
  ),

  psych_type = list(
    id = "psych_type", stage = 1,
    question = "Which analysis will the scale be developed or validated with?",
    options = list(
      list(label = "Exploratory / confirmatory factor analysis (EFA / CFA)", next_id = "term_efa_cfa"),
      list(label = "CFA / SEM model fit (RMSEA test of close fit)", next_id = "term_sem_rmsea"),
      list(label = "Item response theory (IRT) calibration", next_id = "term_irt"),
      list(label = "Internal consistency (Cronbach's alpha)", next_id = "term_cronbach"),
      list(label = "Test-retest reliability (ICC)", next_id = "term_icc")
    )
  ),

  rare_type = list(
    id = "rare_type", stage = 1,
    question = "What do you need?",
    options = list(
      list(label = "An upper bound on the event rate after observing zero events (rule of three)", next_id = "term_rule3_bound"),
      list(label = "How many to observe to see at least one event, with a given probability", next_id = "term_rule3_n"),
      list(label = "How many to test to detect at least one case with an imperfect test (finite population)", next_id = "term_rule3_imperfect"),
      list(label = "Exact test of one proportion against a reference value (binomial)", next_id = "term_exact_binomial"),
      list(label = "Exact test of one incidence rate against a reference rate (Poisson)", next_id = "term_exact_poisson")
    )
  ),

  animal_type = list(
    id = "animal_type", stage = 1,
    question = "How will the animal study be sized?",
    options = list(
      list(label = "Resource equation (exploratory study, effect size unknown)", next_id = "term_resource_equation"),
      list(label = "Rank-based comparison of K groups (small samples, Monte Carlo)", next_id = "term_animal_rank"),
      list(label = "A formal power calculation for a specified effect size", next_id = "exp_intent", set = list(cluster = FALSE))
    )
  ),

  voi_type = list(
    id = "voi_type", stage = 1,
    question = "Which value-of-information quantity?",
    options = list(
      list(label = "Expected value of perfect information (EVPI) -- is more research worth it at all?", next_id = "term_evpi"),
      list(label = "Expected value of sample information (EVSI) and the optimal study size (ENBS)", next_id = "term_evsi"),
      list(label = "Which parameter is worth researching -- the effect or the cost (EVPPI)", next_id = "term_evppi"),
      list(label = "EVPI and EVPPI from my decision model's PSA draws (any model, any parameters)", next_id = "term_evppi_psa"),
      list(label = "EVSI and the best size of a proposed study, from my decision model's PSA draws", next_id = "term_evsi_psa")
    )
  ),

  gen_type = list(
    id = "gen_type", stage = 1,
    question = "Which genetic / genomic design?",
    options = list(
      list(label = "Genome-wide or candidate-gene association study", next_id = "term_gwas"),
      list(label = "Gene-environment interaction", next_id = "term_gxe"),
      list(label = "Two-group gene-expression (microarray) study with FDR control", next_id = "term_microarray"),
      list(label = "Genetic variants as a stand-in for an exposure, to estimate its effect (Mendelian randomization)", next_id = "mr_outcome")
    )
  ),

  # ------------------------------------------------------ Stage 2 (Q2.1) ----
  allocation = list(
    id = "allocation", stage = 2,
    question = "Who determines who receives the exposure or intervention?",
    help = "If the investigator assigns it, the study is experimental (a trial). If the investigator only observes what happened naturally, the study is observational.",
    options = list(
      list(label = "I (the investigator) assign it", next_id = "exp_unit", set = list(design = "parallel_rct")),
      list(label = "I only observe what happened naturally", next_id = "selection_basis"),
      list(label = "I (my team) assign it, but not at random (quasi-experiment)", next_id = "quasi_type", set = list(assigned = "team")),
      list(label = "Someone else assigned it -- a program, a policy or a law -- and I study its effect (natural experiment)",
           next_id = "quasi_type", set = list(assigned = "other"))
    )
  ),

  # ------------------------------------------------------ Stage 2 (Q2.2) ----
  exp_unit = list(
    id = "exp_unit", stage = 2,
    question = "What is the unit of allocation?",
    options = list(
      list(label = "Individual subjects", next_id = "exp_intent", set = list(cluster = FALSE)),
      list(label = "Groups/clusters (villages, schools, PHCs, wards)", next_id = "exp_intent", set = list(cluster = TRUE, design = "cluster_rct")),
      list(label = "Same subject receives both, in sequence (crossover)", next_id = "term_crossover"),
      list(label = "Clusters cross over in sequence (stepped-wedge)", next_id = "sw_outcome"),
      list(label = "Single subject, repeated periods (N-of-1)", next_id = "term_n_of_1"),
      list(label = "Groups/clusters, and I want to simulate the mixed-model analysis directly (Monte Carlo)", next_id = "glmm_outcome", set = list(cluster = TRUE, design = "cluster_rct")),
      list(label = "Each patient has several eyes, lesions or patches, and all of a patient's units get the same treatment", next_id = "pu_outcome"),
      list(label = "Each patient has several eyes, lesions or patches, and gets both treatments (split-face, one eye per arm)", next_id = "term_pu_within"),
      # added last (1 Dec 2026) so that the free-text rules' option numbers stay as they were
      list(label = "Groups/clusters, two arms, and I want the number of clusters per arm directly (cluster randomized trial)", next_id = "crt_measure",
           set = list(cluster = TRUE, design = "cluster_rct")),
      list(label = "Groups/clusters, two arms: the whole trial plan step by step (clusters per arm, randomizing my list of clusters, recruitment)",
           next_id = "term_crt_plan", set = list(cluster = TRUE, design = "cluster_rct"))
    )
  ),

  pu_outcome = list(
    id = "pu_outcome", stage = 3,
    question = "Is the outcome of each eye / lesion / patch continuous or binary?",
    options = list(
      list(label = "Continuous (a measurement, a score)", next_id = "term_pu_between_cont"),
      list(label = "Binary (event or no event, healed or not)", next_id = "term_pu_between_bin")
    )
  ),

  sw_outcome = list(
    id = "sw_outcome", stage = 3,
    question = "Is the outcome continuous or binary?",
    options = list(
      list(label = "Continuous (a measurement)", next_id = "term_stepped_wedge"),
      list(label = "Binary (yes / no, an odds ratio)", next_id = "term_stepped_wedge_binary")
    )
  ),

  crt_measure = list(
    id = "crt_measure", stage = 3,
    question = "How do you know how alike people in the same cluster are?",
    options = list(
      list(label = "An intracluster correlation (ICC), for a continuous or yes / no outcome", next_id = "term_crt_icc"),
      list(label = "How much the cluster means, proportions or rates vary between clusters (coefficient of variation k), or a rate outcome",
           next_id = "term_crt_k")
    )
  ),

  glmm_outcome = list(
    id = "glmm_outcome", stage = 3,
    question = "Is the outcome continuous or binary?",
    options = list(
      list(label = "Continuous (linear mixed model)", next_id = "term_glmm_cont"),
      list(label = "Binary (logistic mixed model)", next_id = "term_glmm_binary")
    )
  ),

  # ------------------------------------------------------ Stage 2 (Q2.3) ----
  exp_intent = list(
    id = "exp_intent", stage = 2,
    question = "What is the comparison intent of the trial?",
    options = list(
      list(label = "Show one arm is better (superiority)", next_id = "outcome_type"),
      list(label = "Show that it is not unacceptably worse (non-inferiority)", next_id = "noninf_outcome", set = list(design = "noninferiority")),
      list(label = "Show both arms are practically equivalent (equivalence)", next_id = "equiv_outcome", set = list(design = "noninferiority")),
      list(label = "Show pharmacokinetic equivalence of formulations (bioequivalence)", next_id = "be_type", set = list(design = "none")),
      list(label = "Single-arm, response rate vs. a historical control (Phase II)", next_id = "term_simon", set = list(design = "none")),
      list(label = "Interim analyses planned (group sequential)", next_id = "gs_type"),
      list(label = "Several primary endpoints or comparisons (multiplicity adjustment)", next_id = "mult_type"),
      list(label = "Detect whether the effect differs between subgroups (interaction)", next_id = "term_subgroup"),
      list(label = "A Bayesian design (assurance, or a Bayes-factor target)", next_id = "bayes_type"),
      list(label = "Phase I dose-finding (3+3, continual reassessment method)", next_id = "dose_finding_kind", set = list(design = "none")),
      list(label = "Platform / basket / umbrella trial", next_id = "term_platform", set = list(design = "none"))
    )
  ),

  equiv_outcome = list(
    id = "equiv_outcome", stage = 2,
    question = "Is the outcome continuous (a mean) or a proportion?",
    options = list(
      list(label = "Continuous (means)", next_id = "term_tost_means"),
      list(label = "Proportion", next_id = "term_tost_proportions")
    )
  ),

  noninf_outcome = list(
    id = "noninf_outcome", stage = 2,
    question = "Is the outcome continuous (a mean) or a proportion?",
    options = list(
      list(label = "Continuous (means)", next_id = "term_noninferiority_means"),
      list(label = "Proportion", next_id = "term_noninferiority_proportions"),
      list(label = "Binary, with the margin set as an odds ratio", next_id = "term_noninferiority_or"),
      list(label = "Binary, with the margin set as a relative risk (risk ratio)", next_id = "term_noninferiority_rr"),
      list(label = "Time-to-event, with the margin set as a hazard ratio", next_id = "term_noninferiority_hr")
    )
  ),

  be_type = list(
    id = "be_type", stage = 2,
    question = "How should the bioequivalence study be powered?",
    options = list(
      list(label = "Power at an assumed true ratio and CV (standard)", next_id = "term_bioequivalence"),
      list(label = "Expected power averaged over uncertainty in the CV/ratio (assurance)", next_id = "term_be_assurance"),
      list(label = "A highly variable drug (reference CV above about 30%), with limits scaled to the reference's variability (replicate design)", next_id = "term_be_scaled")
    )
  ),

  gs_type = list(
    id = "gs_type", stage = 2,
    question = "What is the outcome, and how are the interim boundaries set?",
    options = list(
      list(label = "Continuous outcome, O'Brien-Fleming / Pocock boundaries", next_id = "term_gs_normal"),
      list(label = "Binary outcome", next_id = "term_gs_binary"),
      list(label = "Time-to-event outcome", next_id = "term_gs_survival"),
      list(label = "Continuous outcome, Lan-DeMets alpha-spending function (2 looks)", next_id = "term_lan_demets"),
      list(label = "Lan-DeMets alpha spending with two or more interim looks, or a binary or time-to-event outcome", next_id = "term_lan_demets_k"),
      list(label = "No early stopping: re-estimate the SD blindly after an internal pilot and recalculate the sample size", next_id = "term_blinded_ssr")
    )
  ),

  mult_type = list(
    id = "mult_type", stage = 2,
    question = "Which comparison is repeated across the endpoints / arms?",
    options = list(
      list(label = "One proportion vs. a reference value", next_id = "term_mult_p1"),
      list(label = "Two independent proportions", next_id = "term_mult_p2"),
      list(label = "One mean vs. a reference value", next_id = "term_mult_m1"),
      list(label = "Two independent means (family-wise error, Bonferroni / Sidak)", next_id = "term_mult_m2"),
      list(label = "Two independent means (false discovery rate, Benjamini-Hochberg)", next_id = "term_mult_fdr"),
      list(label = "Several arms vs. one common control, means (Dunnett)", next_id = "term_dunnett"),
      list(label = "Several arms vs. one common control, proportions (Dunnett)", next_id = "term_dunnett_prop"),
      list(label = "Two independent means on several endpoints, Holm's step-down", next_id = "term_mult_holm")
    )
  ),

  bayes_type = list(
    id = "bayes_type", stage = 2,
    question = "Which Bayesian criterion?",
    options = list(
      list(label = "Assurance: probability of success averaged over a prior (two proportions, odds ratio)", next_id = "term_bayes_assurance"),
      list(label = "Bayes factor design analysis: probability the Bayes factor reaches a threshold (two means)", next_id = "term_bfda")
    )
  ),

  # ------------------------------------------------------ Stage 2 (Q2.4) ----
  selection_basis = list(
    id = "selection_basis", stage = 2,
    question = "On what basis were participants selected into the study?",
    help = paste(
      "This is the single most useful discriminator in the whole tree.",
      "Ask what you knew about each person BEFORE enrolling them -- not",
      "whether the data collection was prospective or retrospective",
      "(a retrospective cohort and a case-control are both",
      "\"backward-looking\" in time but differ completely in how people",
      "were selected)."
    ),
    options = list(
      list(label = "Their exposure status (outcome measured/ascertained later)", next_id = "cohort_outcome", set = list(design = "cohort")),
      list(label = "Their outcome/disease status (exposure ascertained backwards)", next_id = "cc_exposure_type", set = list(design = "case_control")),
      list(label = "Neither -- both exposure and outcome measured at the same time (cross-sectional)", next_id = "outcome_type", set = list(design = "analytic_cs")),
      list(label = "Cases drawn from within a defined cohort, controls sampled from it (nested case-control)", next_id = "term_nested_cc", set = list(design = "nested_cc")),
      list(label = "Cases + a randomly sampled sub-cohort from a defined cohort (case-cohort)", next_id = "term_case_cohort"),
      list(label = "Each case is their own control, compared across different time windows (case-crossover)", next_id = "term_case_crossover", set = list(design = "case_crossover")),
      list(label = "Repeated events within the same individuals, self-controlled (SCCS)", next_id = "term_sccs"),
      list(label = "The unit of observation is a group/area, not a person (ecological)", next_id = "eco_time"),
      list(label = "Exposed and unexposed matched on a propensity score", next_id = "term_psm"),
      list(label = "Exposure changes over time within the same people (time-varying exposure)", next_id = "term_time_varying"),
      list(label = "Genetic variants stand in for the exposure (Mendelian randomization)", next_id = "mr_outcome"),
      list(label = "Exposure changes over time within the same people, and the question is the outcome's rate of change",
           next_id = "term_time_varying_slope")
    )
  ),

  # ---------------------------------------------------- Stage 2 (Q2.4a) ----
  # A cohort is not only "relative risk of a yes/no outcome": the outcome can be a measurement compared between exposed and
  # unexposed (a mean difference), a rate per person-time, or a time to event, and each has its own calculator.
  cohort_outcome = list(
    id = "cohort_outcome", stage = 2,
    question = "What is the outcome in the cohort?",
    help = "The exposed and unexposed groups are the two groups being compared; what matters here is how the outcome is measured.",
    options = list(
      list(label = "Whether the disease/event occurred (a risk: relative risk)", next_id = "term_cohort_rr"),
      list(label = "A measurement compared between exposed and unexposed (a difference in means, e.g. blood pressure, hemoglobin)",
           next_id = "cont_summary", set = list(outcome = "continuous", cont_next = "indep_cont")),
      list(label = "An incidence rate per person-time (rate ratio)", next_id = "term_count_rate"),
      list(label = "Time to an event (survival, hazard ratio)", next_id = "surv_type"),
      list(label = "An ordinal outcome (e.g. a grade or stage)", next_id = "term_ordinal"),
      # dose-response (4 Nov 2026): the exposure in ordered levels, or measured on a scale
      list(label = "Whether the event occurred, with the exposure in three or more ordered levels or doses (a trend in risk)", next_id = "term_cohort_trend"),
      list(label = "Whether the event occurred, with the exposure measured on a scale (risk per unit of exposure)", next_id = "term_logit_cont")
    )
  ),

  # ---------------------------------------------------- Stage 2 (Q2.4b) ----
  # A case-control study usually compares a yes/no exposure (odds ratio), but the exposure can be a measurement (a serum level)
  # compared between cases and controls: that is a difference in means, not an odds ratio.
  cc_exposure_type = list(
    id = "cc_exposure_type", stage = 2,
    question = "How is the exposure measured in cases and controls?",
    help = "Cases and controls are the two groups being compared; what matters here is whether exposure is yes/no or a measurement.",
    options = list(
      list(label = "Exposed or not (yes/no): odds ratio", next_id = "cc_matching"),
      list(label = "A measurement compared between cases and controls (a difference in mean levels, e.g. serum lead, vitamin D)",
           next_id = "cont_summary", set = list(outcome = "continuous", cont_next = "cc_cont_matching")),
      # categorical exposure (4 Nov 2026)
      list(label = "In three or more unordered categories (e.g. occupation): a chi-square test", next_id = "term_chisq_independence_direct"),
      list(label = "In three or more ordered levels or doses (e.g. never / former / current smoker): a trend across the levels", next_id = "term_cc_trend")
    )
  ),

  cc_cont_matching = list(
    id = "cc_cont_matching", stage = 2,
    question = "Are cases and controls matched?",
    options = list(
      list(label = "No -- unmatched (two independent groups)", next_id = "indep_cont"),
      list(label = "Yes -- individually matched, one control per case (analyzed as paired differences)", next_id = "term_two_groups_paired_cont"),
      list(label = "Frequency-matched (analyzed as two independent groups, adjusting for the matching factors)", next_id = "indep_cont"),
      list(label = "Yes -- individually matched, two or more controls per case (conditional logistic regression)", next_id = "term_cc_matched_measured")
    )
  ),

  # ------------------------------------------------------ Stage 2 (Q2.5) ----
  cc_matching = list(
    id = "cc_matching", stage = 2,
    question = "Are cases and controls matched?",
    options = list(
      list(label = "No -- unmatched", next_id = "term_cc_unmatched"),
      list(label = "Yes -- individually matched 1:1 or 1:m", next_id = "term_cc_matched"),
      list(label = "Frequency-matched (matched at group level, analyzed unmatched/stratified)", next_id = "term_cc_freq_matched")
    )
  ),

  # A continuous outcome is planned from a mean and SD; when the pilot data or the literature give a median and IQR instead
  # (a skewed outcome), the path is the same -- paired or unpaired groups -- and the calculator page then explains how to estimate
  # a mean and SD from them (Wan et al. 2014) or offers the rank-based test. `cont_next` (set by the option that led here) says
  # which question follows.
  cont_summary = list(
    id = "cont_summary", stage = 3,
    question = "How is the outcome summarized in your pilot data or in the literature?",
    help = "Symmetric measurements are usually reported as mean and SD; skewed ones (length of stay, costs, many biomarkers) as median and IQR.",
    options = list(
      list(label = "Mean and standard deviation (roughly symmetric)", set = list(summary = "mean"),
           next_id = function(flags) if (is.null(flags$cont_next)) "groups_count" else flags$cont_next),
      list(label = "Median and interquartile range (skewed)", set = list(summary = "median"),
           next_id = function(flags) if (is.null(flags$cont_next)) "groups_count" else flags$cont_next)
    )
  ),

  # ---------------------------------------------------------- Stage 3 ----
  outcome_type = list(
    id = "outcome_type", stage = 3,
    question = "What type is the outcome (dependent) variable?",
    options = list(
      list(label = "Continuous (e.g. BP, Hb, BMI, a score)", next_id = "cont_summary",
           set = list(outcome = "continuous", cont_next = "groups_count")),
      list(label = "Binary (e.g. cured/not, positive/negative)", next_id = "groups_count", set = list(outcome = "binary")),
      list(label = "Categorical, 3+ unordered categories", next_id = "term_chisq_independence_direct"),
      list(label = "Ordinal (e.g. Likert, stage, grade)", next_id = "term_ordinal"),
      list(label = "Count / rate (e.g. episodes per person-time)", next_id = "rate_type"),
      list(label = "Time-to-event (e.g. survival, time to recurrence)", next_id = "surv_type"),
      list(label = "Repeated measurements over time on the same subjects (longitudinal)", next_id = "long_type"),
      list(label = "Several continuous outcomes analyzed jointly (multivariate)", next_id = "manova_groups"),
      list(label = "Continuous but clearly non-normal -- a rank-based (nonparametric) test", next_id = "np_type")
    )
  ),

  rate_type = list(
    id = "rate_type", stage = 3,
    question = "Which count / rate comparison?",
    options = list(
      list(label = "Two groups' incidence rates (Poisson)", next_id = "term_count_rate"),
      list(label = "Two groups' rates with overdispersion (negative binomial)", next_id = "term_nb_rates"),
      list(label = "One group's rate vs. a known reference rate (exact Poisson)", next_id = "term_exact_poisson"),
      list(label = "Effect of a continuous exposure on the rate (Poisson regression)", next_id = "term_poisson_reg")
    )
  ),

  surv_type = list(
    id = "surv_type", stage = 3,
    question = "Which time-to-event design?",
    options = list(
      list(label = "Log-rank test (two survival curves)", next_id = "term_logrank"),
      list(label = "Log-rank test stratified by a factor (e.g. center)", next_id = "term_surv_stratified"),
      list(label = "Log-rank test allowing for accrual, follow-up and noncompliance", next_id = "term_surv_noncompliance"),
      list(label = "Non-proportional hazards (weighted log-rank, e.g. delayed effect)", next_id = "term_weighted_logrank"),
      list(label = "Restricted mean survival time (RMST) difference", next_id = "term_rmst"),
      list(label = "Competing risks (cause-specific hazards)", next_id = "term_competing_risks"),
      list(label = "Cox regression for a covariate's hazard ratio", next_id = "cox_type"),
      list(label = "Non-inferiority on a hazard ratio", next_id = "term_noninferiority_hr"),
      list(label = "One group's survival vs. a historical control", next_id = "term_surv_one_sample")
    )
  ),

  long_type = list(
    id = "long_type", stage = 3,
    question = "How will the repeated measurements be analyzed?",
    options = list(
      list(label = "Difference in rate of change between two groups (GEE / GLS, Liu & Liang)", next_id = "term_long_slope"),
      list(label = "Difference in rate of change (Diggle et al.)", next_id = "term_long_diggle"),
      list(label = "Difference in rate of change, random-slope model (Ard & Edland)", next_id = "term_long_edland"),
      list(label = "Difference in rate of change allowing for dropout (Hu, Mackey & Thomas)", next_id = "term_long_hu"),
      list(label = "MMRM with dropout and AR(1) correlation (end-of-study difference)", next_id = "term_mmrm"),
      list(label = "Repeated-measures ANOVA: between-subjects effect", next_id = "term_rm_between"),
      list(label = "Repeated-measures ANOVA: within-subjects (time) effect", next_id = "term_rm_within"),
      list(label = "Mixed (split-plot) ANOVA: group x time interaction", next_id = "term_rm_interaction"),
      list(label = "Multilevel model, two levels (measurements within subjects)", next_id = "term_multilevel2"),
      list(label = "Multilevel model, three levels (subjects within clusters)", next_id = "term_multilevel3"),
      list(label = "Growth-curve mixed model, simulated directly (Monte Carlo)", next_id = "term_growth_curve"),
      list(label = "Binary outcome measured on k >= 3 occasions (Cochran's Q)", next_id = "term_cochran_q"),
      list(label = "Non-normal outcome measured on k >= 3 occasions (Friedman)", next_id = "term_friedman"),
      list(label = "MMRM with another correlation structure, an SD that changes over visits, or missed visits (not only dropout)", next_id = "term_mmrm_patterns")
    )
  ),

  np_type = list(
    id = "np_type", stage = 3,
    question = "Which rank-based comparison?",
    options = list(
      list(label = "Two independent groups (Wilcoxon rank-sum / Mann-Whitney)", next_id = "term_wilcoxon_rs"),
      list(label = "Paired data or one sample vs. a value (Wilcoxon signed-rank)", next_id = "term_wilcoxon_sr"),
      list(label = "Paired data, signs only (sign test)", next_id = "term_sign_test"),
      list(label = "Three or more independent groups (Kruskal-Wallis)", next_id = "term_kruskal"),
      list(label = "Three or more ordered groups (Jonckheere-Terpstra trend)", next_id = "term_jonckheere"),
      list(label = "Three or more repeated measurements (Friedman)", next_id = "term_friedman"),
      list(label = "Two independent groups, any difference in distribution (Kolmogorov-Smirnov)", next_id = "term_ks"),
      list(label = "Two independent groups, runs test (Wald-Wolfowitz)", next_id = "term_runs")
    )
  ),

  groups_count = list(
    id = "groups_count", stage = 3,
    question = "How many groups are being compared?",
    options = list(
      list(label = "1 group vs. a known/reference value", next_id = "term_one_group_vs_ref"),
      list(label = "2 groups", next_id = "dependence_q"),
      list(label = "3 or more groups", next_id = "k_type")
    )
  ),

  k_type = list(
    id = "k_type", stage = 3,
    question = "What question about the 3+ groups?",
    options = list(
      list(label = "Is there any difference among the groups? (omnibus)", next_id = "term_k_groups"),
      list(label = "Is there a trend across ordered groups? (dose-response)", next_id = "term_k_trend"),
      list(label = "Which pairs differ? (all pairwise, post-hoc)", next_id = "term_k_pairwise"),
      list(label = "Does each group differ from one common control?", next_id = "term_k_vs_control")
    )
  ),

  dependence_q = list(
    id = "dependence_q", stage = 3,
    question = "Are the two groups independent, or the same subjects measured twice (paired)?",
    options = list(
      list(label = "Independent",
           next_id = function(flags) if (identical(flags$outcome, "continuous")) "indep_cont" else "indep_bin"),
      list(label = "Paired / dependent (before-after, matched pairs)",
           next_id = function(flags) {
             if (identical(flags$outcome, "continuous")) "term_two_groups_paired_cont" else "term_binary_paired_mcnemar"
           })
    )
  ),

  indep_cont = list(
    id = "indep_cont", stage = 3,
    question = "Anything unusual about the two groups?",
    options = list(
      list(label = "No -- equal group sizes and similar variances (t-test)", next_id = "term_two_groups_independent"),
      list(label = "Unequal group sizes (e.g. 2:1 allocation)", next_id = "term_means_unequal_n"),
      list(label = "Clearly unequal variances (Welch's t-test)", next_id = "term_means_welch")
    )
  ),

  indep_bin = list(
    id = "indep_bin", stage = 3,
    question = "Which analysis of the two proportions?",
    options = list(
      list(label = "Standard large-sample test (z / chi-square)", next_id = "term_two_groups_independent"),
      list(label = "Small samples -- Fisher's exact test", next_id = "term_exact_fisher"),
      list(label = "Small samples -- Boschloo's exact unconditional test", next_id = "term_exact_boschloo"),
      list(label = "Pooled across strata or centers (Mantel-Haenszel)", next_id = "term_mantel_haenszel")
    )
  ),

  # ================================================================== #
  # Terminal nodes -- built (route via calculator_catalog)
  # ================================================================== #

  term_es_two_means = .term("term_es_two_means", "Effect size: Cohen's d and Hedges' g from two means", "effect_size_two_means"),
  term_es_from_t = .term("term_es_from_t", "Effect size: Cohen's d from a t statistic", "effect_size_from_t"),
  term_es_paired = .term("term_es_paired", "Effect size: d for paired measurements", "effect_size_paired"),
  term_es_anova_f = .term("term_es_anova_f", "Effect size: Cohen's f for several means", "effect_size_anova_f"),
  term_es_proportions = .term("term_es_proportions", "Effect size: odds ratio, risk ratio, risk difference and h from two proportions", "effect_size_proportions"),
  term_es_chisq_w = .term("term_es_chisq_w", "Effect size: Cohen's w for a chi-square test", "effect_size_chisq_w"),
  term_es_hazard_ratio = .term("term_es_hazard_ratio", "Effect size: hazard ratio from median survival", "effect_size_hazard_ratio"),
  term_es_convert = .term("term_es_convert", "Effect size: convert between d, r, odds ratio, R-squared, f-squared", "effect_size_convert"),
  term_es_median_iqr = .term("term_es_median_iqr", "Effect size: mean and SD from a median and IQR", "effect_size_median_iqr"),
  term_es_matched_pairs = .term("term_es_matched_pairs", "Effect size: phi from matched pairs", "effect_size_matched_pairs"),

  term_prop_precision = .term("term_prop_precision", "Single proportion, precision-based", "proportion_single_precision"),
  term_mean_precision = .term("term_mean_precision", "Single mean, precision-based", "means_single_precision"),
  term_rate_precision = .term("term_rate_precision", "Incidence rate, precision-based", "incidence_rate_precision"),
  term_sd_precision = .term("term_sd_precision", "Standard deviation, precision-based", "variance_sd_precision"),
  term_capture_recapture = .term("term_capture_recapture", "Capture-recapture population size estimate", "capture_recapture"),
  term_ratio_rr = .term("term_ratio_rr", "Risk ratio, precision-based", "ratio_risk_ratio"),
  term_ratio_or = .term("term_ratio_or", "Odds ratio, precision-based", "ratio_odds_ratio"),
  term_ratio_rate = .term("term_ratio_rate", "Rate ratio, precision-based", "ratio_rate_ratio"),

  term_diag_precision = .term("term_diag_precision", "Sensitivity/specificity, precision-based", "diagnostic_precision"),
  term_diag_vs_ref = .term("term_diag_vs_ref", "Sensitivity/specificity vs. known/reference value", "diagnostic_vs_reference"),
  term_diag_two_indep = .term("term_diag_two_indep", "Two independent (unpaired) diagnostic tests", "diagnostic_two_indep"),
  term_diag_two_paired = .term("term_diag_two_paired", "Two paired diagnostic tests (same subjects)", "diagnostic_two_paired"),
  term_ppv_npv = .term("term_ppv_npv", "Predictive values (PPV/NPV)", "diagnostic_ppv_npv"),
  term_diag_lr = .term("term_diag_lr", "Likelihood ratios (LR+ / LR-), precision-based", "diagnostic_likelihood_ratio"),
  term_diag_dor = .term("term_diag_dor", "Diagnostic odds ratio (DOR)", "diagnostic_odds_ratio"),
  term_auc_single = .term("term_auc_single", "Single ROC AUC vs. chance", "roc_single_auc"),
  term_auc_paired = .term("term_auc_paired", "Two correlated (paired) ROC AUCs", "roc_compare_two_aucs"),

  term_kappa = .term("term_kappa", "Cohen's kappa (categorical agreement)", "agreement_kappa"),
  term_kappa_weighted = .term("term_kappa_weighted", "Weighted kappa between two raters (ordinal categories)", "agreement_kappa_weighted"),
  term_icc = .term("term_icc", "Intraclass correlation (ICC)", "agreement_icc"),
  term_bland_altman = .term("term_bland_altman", "Limits of agreement (Bland-Altman)", "agreement_bland_altman"),
  term_ccc = .term("term_ccc", "Concordance correlation coefficient (CCC)", "agreement_ccc"),
  term_cronbach = .term("term_cronbach", "Scale internal consistency (Cronbach's alpha)", "agreement_cronbach"),

  term_pred_binary = .term("term_pred_binary", "Prediction model development, binary outcome", "prediction_binary"),
  term_pred_continuous = .term("term_pred_continuous", "Prediction model development, continuous outcome", "prediction_continuous"),
  term_pred_survival = .term("term_pred_survival", "Prediction model development, time-to-event outcome", "prediction_survival"),
  term_pred_extval = .term("term_pred_extval", "Prediction model external validation, binary outcome", "prediction_external_validation"),

  term_meta_power = .term("term_meta_power", "Number of studies for a planned meta-analysis", "meta_power_k"),
  term_tsa = list(id = "term_tsa", terminal = TRUE,
    design = "Trial sequential analysis (required information size)",
    catalog_key = function(flags) {
      switch(if (is.null(flags$tsa_outcome)) "RR" else flags$tsa_outcome,
             RR = "tsa_rr", OR = "tsa_or", RD = "tsa_rd", MD = "tsa_md")
    }),

  term_corr_pearson = .term("term_corr_pearson", "Pearson correlation", "correlation_pearson"),
  term_corr_spearman = .term("term_corr_spearman", "Spearman rank correlation", "correlation_spearman"),
  term_kendall = .term("term_kendall", "Kendall's tau", "kendall_tau"),
  term_corr_pb = .term("term_corr_pb", "Point-biserial correlation", "correlation_point_biserial"),
  term_corr_partial = .term("term_corr_partial", "Partial correlation", "correlation_partial"),
  term_corr_two_indep = .term("term_corr_two_indep", "Two independent correlations", "correlation_two_independent"),
  term_corr_two_dep = .term("term_corr_two_dep", "Two dependent (overlapping) correlations", "correlation_two_dependent"),
  term_corr_two_nonoverlap = .term("term_corr_two_nonoverlap", "Two dependent, non-overlapping correlations", "correlation_two_nonoverlap"),
  term_reg_slope = .term("term_reg_slope", "Simple linear regression slope", "correlation_regression_slope"),
  term_reg_r2 = .term("term_reg_r2", "Multiple regression, R-squared", "regression_r2"),
  term_reg_r2_increase = .term("term_reg_r2_increase", "Hierarchical regression, R-squared increase", "regression_r2_increase"),
  term_anova_general = .term("term_anova_general", "Factorial ANOVA / ANCOVA", "anova_general"),
  term_cohort_trend = .term("term_cohort_trend", "Trend in risk across ordered exposure levels (Cochran-Armitage)", "chisq_cochran_armitage",
    note = "In the calculator, the groups are the exposure levels (with their doses or scores), each with its expected risk and its share of the cohort."),
  term_cc_trend = .term("term_cc_trend", "Trend in exposure across ordered levels, case-control (Cochran-Armitage)", "chisq_cochran_armitage",
    note = paste("The trend test is the same for a case-control table, but the calculator assumes that the number of people at each exposure",
                 "level is fixed, whereas a case-control study fixes the numbers of cases and controls, so the sample size is approximate. Enter,",
                 "for each exposure level, the expected proportion of cases among the people at that level and that level's share of all subjects.")),
  term_logit_bin = .term("term_logit_bin", "Logistic regression, binary predictor", "logistic_binary"),
  term_logit_cont = .term("term_logit_cont", "Logistic regression, continuous predictor", "logistic_continuous"),
  term_logit_bin_adj = .term("term_logit_bin_adj", "Multiple logistic regression, binary predictor (adjusted)", "logistic_binary_adjusted"),
  term_logit_cont_adj = .term("term_logit_cont_adj", "Multiple logistic regression, continuous predictor (adjusted)", "logistic_continuous_adjusted"),
  term_cox_binary = .term("term_cox_binary", "Cox regression, binary covariate", "cox_binary"),
  term_cox_continuous = .term("term_cox_continuous", "Cox regression, continuous covariate", "cox_continuous"),
  term_poisson_reg = .term("term_poisson_reg", "Poisson regression, continuous predictor", "poisson_regression_continuous"),

  term_pu_between_cont = .term("term_pu_between_cont", "Several units per patient, same treatment in all of a patient's units (two means)", "patient_units_between_continuous"),
  term_pu_between_bin = .term("term_pu_between_bin", "Several units per patient, same treatment in all of a patient's units (two proportions)", "patient_units_between_binary"),
  term_pu_within = .term("term_pu_within", "Both treatments in every patient (split-face, one eye per arm)", "patient_units_within_continuous"),
  term_survey_plan = .term("term_survey_plan", "Multistage cluster survey: the whole sampling plan", "survey_plan"),
  term_cluster_deff = .term("term_cluster_deff", "Cluster / multistage sampling, design effect", "cluster_deff"),
  term_cluster_deff_calc = .term("term_cluster_deff_calc", "Cluster designs, design effect from the variance between clusters", "cluster_deff_calc"),
  term_cluster_deff_var = .term("term_cluster_deff_var", "Cluster sampling, variable cluster size", "cluster_deff_variable"),
  term_cluster_survey = .term("term_cluster_survey", "WHO EPI-style cluster survey", "cluster_survey"),
  term_cluster_pps = .term("term_cluster_pps", "Two-stage PPS sampling, optimal take per cluster", "cluster_pps_optimal"),
  term_stratified = .term("term_stratified", "Stratified sampling", "stratified_sampling"),
  term_lqas = .term("term_lqas", "Lot quality assurance sampling (LQAS)", "lqas"),
  term_lqas_cluster = .term("term_lqas_cluster", "Cluster LQAS (C-LQAS)", "lqas_cluster"),

  term_efa_cfa = .term("term_efa_cfa", "EFA / CFA sample size", "efa_cfa_guidance"),
  term_sem_rmsea = .term("term_sem_rmsea", "CFA / SEM test of close fit (RMSEA)", "sem_rmsea"),
  term_irt = .term("term_irt", "IRT item calibration", "irt_calibration"),

  term_rule3_bound = .term("term_rule3_bound", "Upper bound on an unseen event rate (rule of three)", "rule_of_three_bound"),
  term_rule3_n = .term("term_rule3_n", "Sample size to observe at least one event", "rule_of_three_n_required"),
  term_rule3_imperfect = .term("term_rule3_imperfect", "Detect at least one case with an imperfect test", "rule_of_three_detect_imperfect"),
  term_exact_binomial = .term("term_exact_binomial", "Exact binomial test, one proportion", "exact_binomial"),
  term_exact_poisson = .term("term_exact_poisson", "Exact Poisson test, one rate vs. reference", "exact_poisson"),

  term_resource_equation = .term("term_resource_equation", "Resource equation (animal studies)", "resource_equation"),
  term_animal_rank = .term("term_animal_rank", "Animal / preclinical K-sample rank test", "animal_rank_test"),
  term_pilot = .term("term_pilot", "Pilot / feasibility study", "pilot_feasibility"),
  term_evpi = .term("term_evpi", "Expected value of perfect information (EVPI)", "evpi"),
  term_teach_sampling = .term("term_teach_sampling", "Teaching demo: the sampling distribution of the mean", "teach_sampling"),
  term_teach_coverage = .term("term_teach_coverage", "Teaching demo: coverage of confidence intervals", "teach_coverage"),
  term_teach_power = .term("term_teach_power", "Teaching demo: power by simulation", "teach_power"),
  term_evsi = .term("term_evsi", "Expected value of sample information (EVSI) / optimal n", "evsi_enbs"),
  term_evppi = .term("term_evppi", "Partial perfect information (EVPPI) for the effect or the cost", "evppi"),
  term_evppi_psa = .term("term_evppi_psa", "EVPI and EVPPI from your PSA draws (regression)", "evppi_psa"),
  term_evsi_psa = .term("term_evsi_psa", "EVSI and the best study size from your PSA draws (regression)", "evsi_psa"),
  term_microarray = .term("term_microarray", "Two-sample microarray study, FDR-controlled", "multiplicity_fdr_microarray",
    note = "Bioconductor tools for RNA-seq designs (RNASeqPower, PROPER, ssize) are not available here -- this is the exact Liu & Hwang FDR design for two-group expression studies."),

  term_crossover = .term("term_crossover", "Crossover trial (2x2, continuous)", "crossover_2x2"),
  term_stepped_wedge = .term("term_stepped_wedge", "Stepped-wedge cluster-randomized trial", "stepped_wedge_normal",
    note = "Continuous outcome (Hooper et al. 2016)."),
  term_stepped_wedge_binary = .term("term_stepped_wedge_binary", "Stepped-wedge cluster-randomized trial, binary outcome", "stepped_wedge_binary",
    note = "Logit scale, cross-sectional, constant cluster effect (Xia et al. 2021; power equals the authors' R function). Needs the SD of the cluster effect on the log odds scale."),
  term_crt_icc = .term("term_crt_icc", "Cluster randomized trial, two arms (ICC)", "crt_icc"),
  term_crt_k = .term("term_crt_k", "Cluster randomized trial, two arms (coefficient of variation k)", "crt_k"),
  term_crt_plan = .term("term_crt_plan", "Cluster randomized trial: the whole plan step by step", "crt_plan"),
  term_glmm_cont = .term("term_glmm_cont", "Cluster-randomized trial, continuous outcome (Monte Carlo LMM)", "glmm_lmm_continuous"),
  term_glmm_binary = .term("term_glmm_binary", "Cluster-randomized trial, binary outcome (Monte Carlo GLMM)", "glmm_binary"),

  term_simon = .term("term_simon", "Simon two-stage Phase II design", "simon_two_stage"),
  term_tost_means = .term("term_tost_means", "Equivalence of two means (TOST)", "tost_means"),
  term_tost_proportions = .term("term_tost_proportions", "Equivalence of two proportions (TOST)", "tost_proportions"),
  term_bioequivalence = .term("term_bioequivalence", "Bioequivalence crossover (TOST)", "tost_bioequivalence"),
  term_be_assurance = .term("term_be_assurance", "Bioequivalence crossover, expected power (assurance)", "tost_assurance"),
  term_be_scaled = .term("term_be_scaled", "Bioequivalence of a highly variable drug (reference-scaled)", "tost_scaled"),
  term_noninferiority_means = .term("term_noninferiority_means", "Non-inferiority trial, two means", "noninferiority_means"),
  term_noninferiority_proportions = .term("term_noninferiority_proportions", "Non-inferiority trial, two proportions", "noninferiority_proportions"),
  term_noninferiority_or = .term("term_noninferiority_or", "Non-inferiority trial, odds ratio", "noninferiority_or"),
  term_noninferiority_rr = .term("term_noninferiority_rr", "Non-inferiority trial, relative risk margin", "noninferiority_rr"),
  term_noninferiority_hr = .term("term_noninferiority_hr", "Non-inferiority trial, hazard ratio", "noninferiority_hr"),
  term_gs_normal = .term("term_gs_normal", "Group sequential design, continuous outcome", "group_sequential_normal"),
  term_gs_binary = .term("term_gs_binary", "Group sequential design, binary outcome", "group_sequential_binary"),
  term_gs_survival = .term("term_gs_survival", "Group sequential design, time-to-event outcome", "group_sequential_survival"),
  term_lan_demets = .term("term_lan_demets", "Lan-DeMets alpha-spending design", "lan_demets_normal"),
  term_lan_demets_k = .term("term_lan_demets_k", "Lan-DeMets alpha-spending design, any number of looks", "lan_demets_k"),
  term_blinded_ssr = .term("term_blinded_ssr", "Blinded sample-size re-estimation (internal pilot study)", "blinded_ssr"),
  term_mult_p1 = .term("term_mult_p1", "Multiplicity-adjusted, one proportion", "multiplicity_proportion_1s"),
  term_mult_p2 = .term("term_mult_p2", "Multiplicity-adjusted, two proportions", "multiplicity_proportion_2s"),
  term_mult_m1 = .term("term_mult_m1", "Multiplicity-adjusted, one mean", "multiplicity_means_1s"),
  term_mult_m2 = .term("term_mult_m2", "Multiplicity-adjusted, two means", "multiplicity_means_2s"),
  term_mult_fdr = .term("term_mult_fdr", "FDR-controlled, two means", "multiplicity_fdr_means_2s"),
  term_dunnett = .term("term_dunnett", "Multi-arm trial vs. a common control (Dunnett)", "multiplicity_dunnett"),
  term_dunnett_prop = .term("term_dunnett_prop", "Several active arms vs. one control, yes/no outcome (Dunnett)", "multiplicity_dunnett_prop"),
  term_mult_holm = .term("term_mult_holm", "Several endpoints, Holm's step-down", "multiplicity_holm"),
  term_subgroup = .term("term_subgroup", "Subgroup / interaction testing", "subgroup_interaction"),
  term_bayes_assurance = .term("term_bayes_assurance", "Bayesian assurance, two proportions", "bayesian_assurance_or"),
  term_bfda = .term("term_bfda", "Bayes factor design analysis, two means", "bfda_ttest"),

  term_analyze_compare_proportions = .term("term_analyze_compare_proportions", "Compare two proportions", "analyze_compare_proportions"),
  term_analyze_compare_means = .term("term_analyze_compare_means", "Compare two means from summary statistics", "analyze_compare_means"),
  term_analyze_std_direct = .term("term_analyze_std_direct", "Direct standardization", "analyze_std_direct"),
  term_analyze_std_indirect = .term("term_analyze_std_indirect", "Indirect standardization and SMR", "analyze_std_indirect"),
  term_analyze_std_smr = .term("term_analyze_std_smr", "SMR from observed and expected events", "analyze_std_smr"),
  term_analyze_mcnemar = .term("term_analyze_mcnemar", "McNemar's test and matched-pair odds ratio", "analyze_mcnemar"),
  term_analyze_kappa = .term("term_analyze_kappa", "Cohen's kappa agreement", "analyze_kappa"),
  term_analyze_trend = .term("term_analyze_trend", "Chi-square test for trend", "analyze_trend"),
  term_analyze_rate_single = .term("term_analyze_rate_single", "Confidence interval for an incidence rate", "analyze_rate_single"),
  term_analyze_outbreak_attack = .term("term_analyze_outbreak_attack", "Outbreak attack rate", "analyze_outbreak_attack"),
  term_analyze_outbreak_exposure = .term("term_analyze_outbreak_exposure", "Exposure-specific attack rates (food-specific table)", "analyze_outbreak_exposure"),
  term_analyze_outbreak_secondary = .term("term_analyze_outbreak_secondary", "Secondary attack rate", "analyze_outbreak_secondary"),
  term_analyze_outbreak_cfr = .term("term_analyze_outbreak_cfr", "Case fatality", "analyze_outbreak_cfr"),
  term_analyze_surveillance_ears = .term("term_analyze_surveillance_ears", "Aberration detection: EARS C1, C2, C3", "analyze_surveillance_ears"),
  term_analyze_surveillance_cusum = .term("term_analyze_surveillance_cusum", "Aberration detection: CUSUM", "analyze_surveillance_cusum"),
  term_analyze_surveillance_cusum_arl = .term("term_analyze_surveillance_cusum_arl", "CUSUM run lengths (false-alarm rate)", "analyze_surveillance_cusum_arl"),
  term_analyze_surveillance_farrington = .term("term_analyze_surveillance_farrington", "Seasonal outbreak detection (Farrington)", "analyze_surveillance_farrington"),
  term_epi_model_herd = .term("term_epi_model_herd", "Herd-immunity threshold and coverage needed", "epi_model_herd"),
  term_epi_model_sim = .term("term_epi_model_sim", "SIR / SEIR epidemic with vaccination", "epi_model_sim"),
  term_epi_model_r0 = .term("term_epi_model_r0", "R0 from growth rate or final size", "epi_model_r0"),
  term_epi_model_endemic = .term("term_epi_model_endemic", "Endemic SIR / SIRS with births, deaths and vaccination", "epi_model_endemic"),
  term_epi_model_campaign = .term("term_epi_model_campaign", "Vaccination campaign during an epidemic", "epi_model_campaign"),
  term_epi_model_age = .term("term_epi_model_age", "Epidemic with age groups and a contact matrix", "epi_model_age"),
  term_survey_select_srs = .term("term_survey_select_srs", "Survey sample: simple random", "survey_select_srs"),
  term_survey_select_systematic = .term("term_survey_select_systematic", "Survey sample: systematic", "survey_select_systematic"),
  term_survey_select_pps = .term("term_survey_select_pps", "Survey sample: PPS systematic", "survey_select_pps"),
  term_survey_select_epi = .term("term_survey_select_epi", "WHO EPI 30 x 7 clusters", "survey_select_epi"),
  term_survey_select_two_stage = .term("term_survey_select_two_stage", "Two-stage sample of listed units", "survey_select_two_stage"),
  term_survey_weights_classes = .term("term_survey_weights_classes", "Design weights and nonresponse adjustment", "survey_weights_classes"),
  term_survey_weights_kish = .term("term_survey_weights_kish", "Effective sample size of weights (Kish)", "survey_weights_kish"),
  term_survey_weights_rake = .term("term_survey_weights_rake", "Raking weights to two sets of totals", "survey_weights_rake"),
  term_survey_response_rates = .term("term_survey_response_rates", "AAPOR response rates", "survey_response_rates"),
  term_survey_estimate = .term("term_survey_estimate", "Survey estimate with its standard error", "survey_estimate"),
  term_plan_randomization_block = .term("term_plan_randomization_block", "Randomization list: permuted blocks", "plan_randomization_block"),
  term_plan_randomization_stratified = .term("term_plan_randomization_stratified", "Randomization list: blocks within strata", "plan_randomization_stratified"),
  term_plan_randomization_simple = .term("term_plan_randomization_simple", "Randomization list: simple", "plan_randomization_simple"),
  term_plan_randomization_minimization = .term("term_plan_randomization_minimization", "Randomization: minimization", "plan_randomization_minimization"),
  term_plan_randomization_cluster = .term("term_plan_randomization_cluster", "Randomization: clusters to arms", "plan_randomization_cluster"),
  term_plan_randomization_constrained = .term("term_plan_randomization_constrained", "Randomization: constrained, covariate-balanced clusters", "plan_randomization_constrained"),
  term_plan_randomization_stepped_wedge = .term("term_plan_randomization_stepped_wedge", "Randomization: stepped wedge", "plan_randomization_stepped_wedge"),
  term_plan_attrition_stages = .term("term_plan_attrition_stages", "Enroll extra for attrition and non-response", "plan_attrition_stages"),
  term_plan_attrition_arms = .term("term_plan_attrition_arms", "Enroll extra, per arm", "plan_attrition_arms"),
  term_plan_attrition_noncompliance = .term("term_plan_attrition_noncompliance", "Inflate for drop-out and drop-in", "plan_attrition_noncompliance"),
  term_analyze_rate_stratified = .term("term_analyze_rate_stratified", "Mantel-Haenszel rate ratio over strata", "analyze_rate_stratified"),
  term_analyze_vaccine_risk = .term("term_analyze_vaccine_risk", "Vaccine efficacy from attack rates", "analyze_vaccine_risk"),
  term_analyze_vaccine_rate = .term("term_analyze_vaccine_rate", "Vaccine efficacy from person-time rates", "analyze_vaccine_rate"),
  term_analyze_vaccine_odds = .term("term_analyze_vaccine_odds", "Vaccine effectiveness from a case-control study", "analyze_vaccine_odds"),
  term_analyze_rate_ratio = .term("term_analyze_rate_ratio", "Rate ratio and rate difference from person-time", "analyze_rate_ratio"),
  term_analyze_mh_cohort = .term("term_analyze_mh_cohort", "Mantel-Haenszel, cohort / trial / cross-sectional", "analyze_mh_cohort"),
  term_analyze_mh_case_control = .term("term_analyze_mh_case_control", "Mantel-Haenszel, case-control", "analyze_mh_case_control"),
  term_analyze_ci_proportion = .term("term_analyze_ci_proportion", "Confidence interval for a proportion", "analyze_ci_proportion"),
  term_analyze_ci_mean = .term("term_analyze_ci_mean", "Confidence interval for a mean and standard deviation", "analyze_ci_mean"),
  term_analyze_dx_single = .term("term_analyze_dx_single", "Diagnostic test evaluation from a 2x2 table", "analyze_dx_single"),
  term_analyze_dx_combined = .term("term_analyze_dx_combined", "Serial / parallel testing of 2-6 tests", "analyze_dx_combined"),
  term_analyze_2x2_cohort = .term("term_analyze_2x2_cohort", "2x2 table analysis, cohort / trial", "analyze_2x2_cohort"),
  term_analyze_2x2_cross_sectional = .term("term_analyze_2x2_cross_sectional", "2x2 table analysis, cross-sectional", "analyze_2x2_cross_sectional"),
  term_analyze_2x2_case_control = .term("term_analyze_2x2_case_control", "2x2 table analysis, case-control", "analyze_2x2_case_control"),

  term_cohort_rr = .term("term_cohort_rr", "Cohort study (relative risk)", "cohort_rr",
    note = paste(
      "This module is for a yes/no outcome (relative risk). If the cohort's outcome is a measurement (a mean difference),",
      "an incidence rate per person-time or a time to an event, go back and choose that answer for the outcome:",
      "each has its own calculator.")),
  term_cc_unmatched = .term("term_cc_unmatched", "Unmatched case-control study", "case_control_unmatched"),
  term_cc_freq_matched = .term("term_cc_freq_matched", "Frequency-matched case-control study", "case_control_unmatched",
    note = "Frequency matching is analyzed like an unmatched design (stratified), not the individually-matched formula -- use the unmatched calculator."),
  term_cc_matched = .term("term_cc_matched", "Individually matched case-control study", "case_control_matched"),
  term_cc_matched_measured = .term("term_cc_matched_measured", "Matched case-control study, measured exposure (1:m)",
    "case_control_matched_measured",
    note = paste("The calculator opens on matched sets with a measured exposure (Lachin 2008): give the mean exposure in cases",
                 "and in their controls and the SD within matched sets, and the number of controls per case. With one control",
                 "per case it gives the same number as the paired comparison, so either route can be used for 1:1.")),
  term_nested_cc = .term("term_nested_cc", "Nested case-control study", "case_control_nested"),
  term_case_cohort = .term("term_case_cohort", "Case-cohort study", "case_control_case_cohort"),
  term_case_crossover = .term("term_case_crossover", "Case-crossover study", "case_crossover",
    note = paste(
      "A case-crossover study is mathematically a 1:M matched case-control",
      "design, with M control PERIODS per case instead of separately",
      "sampled control people (Maclure 1991; Mittleman et al. 1995) -- so",
      "this app's matched case-control calculator applies directly, with",
      "inputs reinterpreted as control-period exposure prevalence/",
      "correlation/count. Dharmarajan, Lee & Izem (2019), who confirm that",
      "equivalence, also show this formula can UNDERESTIMATE the true",
      "required N for case-crossover specifically -- treat the result as",
      "an optimistic planning estimate, not a precise one.")),
  term_sccs = .term("term_sccs", "Self-controlled case series (SCCS)", "sccs_samplesize"),

  term_chisq_independence_direct = .term("term_chisq_independence_direct", "Chi-square test of independence/association", "chisq_independence"),
  term_ordinal = .term("term_ordinal", "Ordinal outcome, two groups (proportional odds)", "logistic_ordinal",
    note = "For an ordinal outcome across 3+ groups, a rank-based test (Kruskal-Wallis, or Jonckheere-Terpstra for ordered groups) in Nonparametric Tests is the usual alternative. An unordered outcome with three or more categories needs a multinomial model (Logistic Regression, multinomial design)."),
  term_multinomial = .term("term_multinomial", "Multinomial logistic regression (unordered outcome, one predictor)", "logistic_multinomial",
    note = "With two groups and no other covariates the chi-square test of the 2 x K table (Chi-Square Tests) answers the same question and needs about the same number."),
  term_count_rate = .term("term_count_rate", "Comparison of two incidence rates", "rate_comparison"),
  term_nb_rates = .term("term_nb_rates", "Two negative binomial rates", "negative_binomial_rates"),
  term_logrank = .term("term_logrank", "Log-rank test (two survival curves)", "logrank"),
  term_surv_stratified = .term("term_surv_stratified", "Stratified log-rank test", "survival_stratified"),
  term_surv_noncompliance = .term("term_surv_noncompliance", "Log-rank test with accrual, follow-up and noncompliance", "survival_noncompliance"),
  term_weighted_logrank = .term("term_weighted_logrank", "Weighted log-rank test (non-proportional hazards)", "weighted_logrank"),
  term_rmst = .term("term_rmst", "Restricted mean survival time comparison", "rmst_comparison"),
  term_competing_risks = .term("term_competing_risks", "Competing risks", "competing_risks_joint"),
  term_long_slope = .term("term_long_slope", "Longitudinal slope difference (Liu & Liang)", "longitudinal_slope_diff"),
  term_long_diggle = .term("term_long_diggle", "Longitudinal slope difference (Diggle et al.)", "longitudinal_diggle"),
  term_long_edland = .term("term_long_edland", "Longitudinal slope difference (Ard & Edland)", "longitudinal_edland"),
  term_long_hu = .term("term_long_hu", "Longitudinal slope difference with dropout (Hu, Mackey & Thomas)", "longitudinal_hu"),
  term_mmrm = .term("term_mmrm", "MMRM with dropout, AR(1)", "mmrm_ar1"),
  term_mmrm_patterns = .term("term_mmrm_patterns", "MMRM, any correlation and missing-data pattern", "mmrm_patterns"),
  term_rm_between = .term("term_rm_between", "Repeated-measures ANOVA, between-subjects effect", "rm_anova_between"),
  term_rm_within = .term("term_rm_within", "Repeated-measures ANOVA, within-subjects effect", "rm_anova_within"),
  term_rm_interaction = .term("term_rm_interaction", "Mixed ANOVA, group x time interaction", "rm_anova_interaction"),
  term_multilevel2 = .term("term_multilevel2", "Multilevel model, two levels", "multilevel_two_level"),
  term_multilevel3 = .term("term_multilevel3", "Multilevel model, three levels", "multilevel_three_level"),
  term_growth_curve = .term("term_growth_curve", "Growth-curve mixed model (Monte Carlo)", "growth_curve_lmm"),
  term_cochran_q = .term("term_cochran_q", "Cochran's Q test", "cochran_q"),
  term_friedman = .term("term_friedman", "Friedman test", "friedman"),
  # MANOVA (GEN-73, k groups built 10 Dec 2026): one question, the number of groups, decides between the module's two designs
  manova_groups = list(
    id = "manova_groups", stage = 3,
    question = "How many groups are compared on the outcomes?",
    help = "Two groups are compared with Hotelling's T-squared; three or more with the overall one-way MANOVA test.",
    options = list(
      list(label = "Two groups", next_id = "term_manova"),
      list(label = "Three or more groups", next_id = "term_manova_k")
    )
  ),
  term_manova = .term("term_manova", "Two-group Hotelling's T-squared (MANOVA)", "manova_hotelling"),
  term_manova_k = .term("term_manova_k", "One-way MANOVA, three or more groups (global test)", "manova_k_groups"),
  term_wilcoxon_rs = .term("term_wilcoxon_rs", "Wilcoxon rank-sum (Mann-Whitney) test", "wilcoxon_rank_sum"),
  term_wilcoxon_sr = .term("term_wilcoxon_sr", "Wilcoxon signed-rank test", "wilcoxon_signed_rank"),
  term_sign_test = .term("term_sign_test", "Sign test", "sign_test"),
  term_kruskal = .term("term_kruskal", "Kruskal-Wallis test", "kruskal_wallis"),
  term_jonckheere = .term("term_jonckheere", "Jonckheere-Terpstra trend test", "jonckheere_terpstra"),
  term_ks = .term("term_ks", "Two-sample Kolmogorov-Smirnov test", "ks_two_sample"),
  term_runs = .term("term_runs", "Wald-Wolfowitz runs test", "wald_wolfowitz_runs"),

  term_one_group_vs_ref = .term("term_one_group_vs_ref", "One group vs. a known/reference value",
    .by_outcome("means_single", "proportion_single")),
  term_two_groups_independent = .term("term_two_groups_independent", "Two independent groups",
    .by_outcome("means_two_indep", "proportion_two_indep")),
  term_means_unequal_n = .term("term_means_unequal_n", "Two independent means, unequal group sizes", "means_two_indep_unequal_n"),
  term_means_welch = .term("term_means_welch", "Two independent means, unequal variances (Welch)", "means_welch"),
  term_exact_fisher = .term("term_exact_fisher", "Fisher's exact test, two proportions", "exact_fisher"),
  term_exact_boschloo = .term("term_exact_boschloo", "Boschloo's exact unconditional test, two proportions", "exact_boschloo"),
  term_mantel_haenszel = .term("term_mantel_haenszel", "Mantel-Haenszel test (stratified proportions)", "chisq_mantelhaenszel"),
  term_two_groups_paired_cont = .term("term_two_groups_paired_cont", "Two paired means (e.g. pre-post)", "means_two_dep"),
  term_binary_paired_mcnemar = .term("term_binary_paired_mcnemar", "Two paired/dependent proportions (McNemar)", "proportion_two_dep"),
  term_k_groups = .term("term_k_groups", "Three or more groups", .by_outcome("means_k", "proportion_k")),
  term_k_trend = .term("term_k_trend", "Trend across ordered groups",
    .by_outcome("means_planned_contrast", "chisq_cochran_armitage")),
  term_k_pairwise = .term("term_k_pairwise", "All pairwise comparisons (post-hoc)",
    .by_outcome("means_posthoc_pairwise", "proportion_posthoc_pairwise")),
  term_k_vs_control = .term("term_k_vs_control", "Each group vs. one common control",
    .by_outcome("multiplicity_dunnett", "multiplicity_dunnett_prop"),
    note = paste(
      "Dunnett's many-to-one design, for means or for proportions: every arm",
      "is compared with the same control, and the family-wise error is kept",
      "for all the comparisons together.")),

  # ================================================================== #
  # Terminal nodes -- not yet built (honest placeholder, no catalog_key).
  # Every one of these is an open item of docs/CHECKLIST.md (section 2) with what would
  # unblock it.
  # ================================================================== #

  term_n_of_1 = .term("term_n_of_1", "Personalized (N-of-1) trials, evaluated against standard of care", "nof1_program"),
  term_auc_unpaired = .term("term_auc_unpaired", "Two independent (unpaired) ROC AUCs", "roc_compare_two_aucs_unpaired"),
  term_mrmc = .term_open("term_mrmc", "Multi-reader multi-case (MRMC) study",
    would_use = "iMRMC as a verification oracle (Obuchowski-Rockette / DBM); multi-batch effort (docs/PENDING.md, DX-10)",
    citation = "Obuchowski & Rockette (1995) Commun Stat Simul Comput 24:285-308"),
  term_deming = .term_open("term_deming", "Method comparison by Deming / Passing-Bablok regression",
    would_use = "a citable simulation protocol (e.g. Linnet) -- deming, mcr and MethComp are analysis-only (docs/PENDING.md, AGR-06)"),
  term_pred_extval_tte = .term_open("term_pred_extval_tte", "External validation, time-to-event outcome",
    would_use = "paused by the project owner pending paper access (Riley et al. 2022) (docs/PENDING.md, PRED-05)",
    citation = "Riley et al. (2022) Stat Med 41:1280-1295"),
  term_pred_updating = .term_open("term_pred_updating", "Model updating / recalibration, or a machine-learning model",
    would_use = "paused by the project owner (docs/PENDING.md, PRED-06)"),
  term_nma = .term("term_nma", "Network meta-analysis", "meta_power_nma"),
  dose_finding_kind = list(
    id = "dose_finding_kind",
    question = "What do you want to know about the phase I trial?",
    options = list(
      list(label = "How many patients a continual reassessment method (CRM) trial needs", next_id = "term_dose_finding_n"),
      list(label = "How often a CRM design with a given number of patients picks the right dose", next_id = "term_dose_finding_crm"),
      list(label = "How a 3+3 design performs and how many patients it takes", next_id = "term_dose_finding_3plus3")
    )
  ),
  term_dose_finding_n = .term("term_dose_finding_n", "Phase I dose-finding (CRM): number of patients", "dose_finding_n"),
  term_dose_finding_crm = .term("term_dose_finding_crm", "Phase I dose-finding (CRM): how a design performs", "dose_finding_crm"),
  term_dose_finding_3plus3 = .term("term_dose_finding_3plus3", "Phase I dose-finding (3+3)", "dose_finding_3plus3"),
  term_platform = .term_open("term_platform", "Platform / basket / umbrella trial",
    would_use = "a simulator for trials with several treatments or diseases, or a multi-arm group-sequential design verified against rpact (docs/PENDING.md, TRIAL-26)",
    note = "For several arms against one shared control, the multiplicity option (Dunnett) covers the fixed-design case."),
  term_surv_one_sample = .term("term_surv_one_sample", "One-sample survival vs. a historical control", "survival_one_sample"),
  term_psm = .term_open("term_psm", "Propensity-score-matched comparison",
    would_use = "a published planning heuristic with a worked example (MatchIt/Matching are analysis-only) (docs/PENDING.md, OBS-10)",
    note = "A common interim approach: size the unmatched comparison with the matching calculator for your outcome, then inflate for the expected fraction of unmatched subjects."),
  term_time_varying = .term("term_time_varying", "Time-varying exposure, observational cohort", "time_varying_exposure"),
  term_time_varying_slope = .term("term_time_varying_slope", "Time-varying exposure and rates of change, observational cohort",
                                  "time_varying_slope"),
  term_gwas = .term_open("term_gwas", "Genome-wide / candidate-gene association study",
    would_use = "genpwr as a verification oracle (numerical-MLE engine); multi-batch effort (docs/PENDING.md, GEN-62)"),
  term_gxe = .term_open("term_gxe", "Gene-environment interaction",
    would_use = "genpwr as a verification oracle (same engine as GWAS) (docs/PENDING.md, GEN-63)"),


  # ================================================================== #
  # Reviews, qualitative approaches, mixed methods, quasi-experiments, ecological designs, case reports and Mendelian randomisation
  # (docs/find_routing/, decisions F1-F2, CHECKLIST FIND-16/17). Merged into this tree rather than replacing it.
  # ================================================================== #

  review_type = list(
    id = "review_type", stage = 1,
    question = "What kind of review is it?",
    help = "A review's size is the number of studies its search finds, so most reviews have no sample size to plan. A planned meta-analysis can be checked for power (the number of studies), and a cumulative one for the information size (trial sequential analysis).",
    options = list(
      list(label = "A systematic review that pools similar studies (meta-analysis)", next_id = "meta_type", set = list(design = "sr_meta")),
      list(label = "A systematic review without pooling (narrative synthesis)", next_id = "term_sr_narrative"),
      list(label = "A scoping review or evidence map (what has been studied, not how well it works)", next_id = "term_scoping"),
      list(label = "Several treatments compared directly and indirectly (network meta-analysis)", next_id = "term_nma"),
      list(label = "A review of existing systematic reviews (umbrella review, overview of reviews)", next_id = "term_umbrella"),
      list(label = "A synthesis of qualitative studies (meta-ethnography, qualitative evidence synthesis)", next_id = "term_qes")
    )
  ),

  qual_approach = list(
    id = "qual_approach", stage = 1,
    question = "Which qualitative approach fits your question?",
    options = list(
      list(label = "What an experience is like for the people who live it (phenomenology)", next_id = "term_qual_phenomenology"),
      list(label = "Build a theory of a process from the data (grounded theory)", next_id = "term_qual_grounded"),
      list(label = "The shared culture and practices of a group, by spending time with it (ethnography)", next_id = "term_qual_ethnography"),
      list(label = "One or a few bounded cases -- a program, a clinic, a village -- in depth (qualitative case study)", next_id = "term_qual_case_study"),
      list(label = "Describe views and experiences in plain terms (qualitative descriptive, thematic analysis)", next_id = "term_qual_descriptive"),
      list(label = "Not decided yet", next_id = "term_qualitative")
    )
  ),

  mm_sequence = list(
    id = "mm_sequence", stage = 1,
    question = "How are the two parts combined?",
    help = "Each part has its own sample size: the quantitative part from a calculator (start the guide again with that part's aim), the qualitative part justified by information power or saturation.",
    options = list(
      list(label = "Quantitative first, then interviews to explain its results (explanatory sequential)", next_id = "term_mm_explanatory"),
      list(label = "Qualitative first, then a survey or a scale built on it (exploratory sequential)", next_id = "term_mm_exploratory"),
      list(label = "Both at the same time, merged at the end (convergent)", next_id = "term_mm_convergent"),
      list(label = "Qualitative work inside a trial, such as a process evaluation (embedded)", next_id = "term_mm_embedded")
    )
  ),

  case_desc = list(
    id = "case_desc", stage = 1,
    question = "One patient or several?",
    options = list(
      list(label = "One patient (case report)", next_id = "term_case_report"),
      list(label = "A series of patients with the same condition or treatment (case series)", next_id = "term_case_series")
    )
  ),

  quasi_type = list(
    id = "quasi_type", stage = 2,
    question = "How is the effect measured?",
    help = "Without randomization the comparison carries the weight: a group that did not receive it, or many measurements over time, or a cut-off that decided who received it.",
    options = list(
      list(label = "Many measurements before and after a start date, e.g. monthly counts for two years either side (interrupted time series)", next_id = "its_effect"),
      list(label = "Before and after, in the group that received it and in a comparison group that did not (controlled before-after / difference-in-differences)", next_id = "term_did"),
      list(label = "A cut-off on a score, an age or a date decided who received it (regression discontinuity)", next_id = "rdd_unit"),
      list(label = "One group, measured before and after, with no comparison group (single-arm pre-post)", next_id = "prepost_outcome")
    )
  ),

  prepost_outcome = list(
    id = "prepost_outcome", stage = 3,
    question = "Is the outcome a measurement or a yes/no?",
    help = "Each person is their own comparison, so the before and after values are paired.",
    options = list(
      list(label = "A measurement (a score, blood pressure, ...)", next_id = "term_prepost_means"),
      list(label = "Yes / no (present or absent, practices it or not)", next_id = "term_prepost_props")
    )
  ),

  eco_time = list(
    id = "eco_time", stage = 2,
    question = "Are the areas or groups compared at one time, or followed over time?",
    help = "Group-level data answer group-level questions (are districts with more X also districts with more Y?). They cannot say whether the individuals with X are the ones with Y: that is the ecological fallacy. If your question is about individuals, use individual data (a cross-sectional, cohort or case-control design) instead.",
    options = list(
      list(label = "At one time: areas or groups compared in the same period", next_id = "term_ecological"),
      list(label = "Over time: the same areas or groups followed through several years (time trend)", next_id = "term_ecological_trend")
    )
  ),

  term_prepost_means = .term("term_prepost_means", "Single-arm pre-post study, measured outcome (paired means)", "means_two_dep",
    note = "Without a comparison group a before-after change also contains whatever else changed over the same time; a comparison group or several baseline measurements make the result easier to interpret."),
  term_prepost_props = .term("term_prepost_props", "Single-arm pre-post study, yes/no outcome (paired proportions)", "proportion_two_dep",
    note = "Without a comparison group a before-after change also contains whatever else changed over the same time; a comparison group or several baseline measurements make the result easier to interpret."),

  # Interrupted time series (OBS-12, built 14 Nov 2026): one question, the kind of change, decides between the calculator's designs
  its_effect = list(
    id = "its_effect", stage = 3,
    question = "What kind of change do you expect at the start date?",
    help = "An immediate step (a change in level) is typical when a rule takes effect on one day; a change in slope when the effect builds up, for example as a program is taken up. The usual segmented regression estimates both; choose the one your main hypothesis is about.",
    options = list(
      list(label = "An immediate, lasting step up or down (change in level)", next_id = "term_its"),
      list(label = "A gradual change: the trend afterwards differs from the trend before (change in slope)", next_id = "term_its_slope")
    )
  ),
  term_its = .term("term_its", "Interrupted time series, change in level (segmented regression)", "its_level"),
  term_its_slope = .term("term_its_slope", "Interrupted time series, change in slope (segmented regression)", "its_slope"),
  term_did = .term("term_did", "Controlled before-after study / difference-in-differences", "did_repeated",
    note = paste(
      "The calculator is for a continuous outcome measured on the same units before and after (people, clinics, districts). For a",
      "yes/no outcome, or when different people are sampled each time, it gives only a rough guide.")),
  # Regression discontinuity (OBS-14, built 10 Dec 2026): one question, who the cut-off assigns, decides between the two designs
  rdd_unit = list(
    id = "rdd_unit", stage = 3,
    question = "What does the cut-off assign: individual people, or whole groups?",
    help = "People are assigned by their own score (a severity score, a test result, an age). Groups such as schools, clinics or villages are assigned by their mean on a baseline measurement, so that those most in need receive the program.",
    options = list(
      list(label = "Individual people, by a score measured on each of them", next_id = "term_rdd_individual"),
      list(label = "Groups (schools, clinics, villages), by their mean at baseline", next_id = "term_rdd_cluster")
    )
  ),
  term_rdd_individual = .term("term_rdd_individual", "Regression discontinuity, people assigned by a cut-off on a score", "rdd_individual"),
  term_rdd_cluster = .term("term_rdd_cluster", "Regression discontinuity, groups assigned by their pretest mean", "rdd_cluster"),
  # Mendelian randomisation (OBS-15, built 14 Nov 2026): one question, the outcome, decides between the two designs of the calculator
  mr_outcome = list(
    id = "mr_outcome", stage = 3,
    question = "In your Mendelian randomization study, what kind of outcome is it?",
    help = "Both calculators need the share of the exposure's variance that your genetic variants explain (R-squared), from a published genome-wide association study or your own data. A yes/no outcome needs far more people than a measured one.",
    options = list(
      list(label = "A measurement (continuous outcome, e.g. blood pressure)", next_id = "term_mr"),
      list(label = "A disease or event, yes / no (cases and controls)", next_id = "term_mr_binary")
    )
  ),
  term_mr = .term("term_mr", "Mendelian randomization, continuous outcome (single genetic instrument)", "mendelian_continuous"),
  term_mr_binary = .term("term_mr_binary", "Mendelian randomization, binary outcome (single genetic instrument)", "mendelian_binary"),

  # ================================================================== #
  # Guidance terminals -- deliberately no numeric N
  # ================================================================== #

  term_qualitative = list(id = "term_qualitative", terminal = TRUE, guidance = TRUE,
    design = "Qualitative study -- no numeric sample size",
    catalog_key = "qualitative_guidance",
    note = paste(
      "Justify sample size with information power (Malterud, Siersma &",
      "Guassora 2016) and/or saturation evidence (Guest, Bunce & Johnson",
      "2006) instead of a formula. Emitting a numeric N here would be",
      "false precision -- this app deliberately does not compute one.")),

  term_ecological = list(id = "term_ecological", terminal = TRUE, guidance = TRUE,
    design = "Ecological study (unit of observation is a group/area)",
    catalog_key = "ecological_guidance",
    note = paste(
      "The unit of analysis here is the group (e.g. district, PHC catchment),",
      "not the individual -- none of this app's individual-level calculators",
      "apply directly, and ecological analyses carry their own inference",
      "caveats (the ecological fallacy). The guidance module linked below explains how to plan one.")),

  term_qual_phenomenology = list(id = "term_qual_phenomenology", terminal = TRUE, guidance = TRUE,
    design = "Phenomenological study -- no numeric sample size", catalog_key = "qualitative_guidance",
    note = paste("A small number of people who have lived the experience, interviewed in depth.", .qual_note)),
  term_qual_grounded = list(id = "term_qual_grounded", terminal = TRUE, guidance = TRUE,
    design = "Grounded theory study -- no numeric sample size", catalog_key = "qualitative_guidance",
    note = paste("Sampling follows the emerging theory (theoretical sampling) and stops when new data add nothing to it.", .qual_note)),
  term_qual_ethnography = list(id = "term_qual_ethnography", terminal = TRUE, guidance = TRUE,
    design = "Ethnography -- no numeric sample size", catalog_key = "qualitative_guidance",
    note = paste("The unit is a setting and the time spent in it (observation, field notes, informal interviews), more than a number of people.", .qual_note)),
  term_qual_case_study = list(id = "term_qual_case_study", terminal = TRUE, guidance = TRUE,
    design = "Qualitative case study -- no numeric sample size", catalog_key = "qualitative_guidance",
    note = paste("Define the case's boundaries (place, time, organization) first; the sources within it (interviews, documents, observation) are chosen to cover it.", .qual_note)),
  term_qual_descriptive = list(id = "term_qual_descriptive", terminal = TRUE, guidance = TRUE,
    design = "Qualitative descriptive study (thematic analysis) -- no numeric sample size", catalog_key = "qualitative_guidance",
    note = paste("Interviews or focus groups with people chosen to cover the range of views (purposive sampling).", .qual_note)),

  term_mm_explanatory = list(id = "term_mm_explanatory", terminal = TRUE, guidance = TRUE,
    design = "Explanatory sequential mixed methods (quantitative, then qualitative)", catalog_key = "qualitative_guidance",
    note = paste("The quantitative phase needs its own sample size: start the guide again with that phase's aim. The interviews are then",
                 "sampled from its respondents (ask for consent to re-contact them).", .qual_note)),
  term_mm_exploratory = list(id = "term_mm_exploratory", terminal = TRUE, guidance = TRUE,
    design = "Exploratory sequential mixed methods (qualitative, then quantitative)", catalog_key = "qualitative_guidance",
    note = paste("The quantitative phase needs its own sample, apart from the interviewees; if it validates a new scale, see",
                 "Scale development (Something else -> Developing or validating a scale).", .qual_note)),
  term_mm_convergent = list(id = "term_mm_convergent", terminal = TRUE, guidance = TRUE,
    design = "Convergent mixed methods (both parts at the same time)", catalog_key = "qualitative_guidance",
    note = paste("Each part has its own sample size: the quantitative part from a calculator (start the guide again with its aim), the",
                 "qualitative part justified separately.", .qual_note)),
  term_mm_embedded = list(id = "term_mm_embedded", terminal = TRUE, guidance = TRUE,
    design = "Embedded mixed methods (qualitative work inside a trial)", catalog_key = "qualitative_guidance",
    note = paste("The trial's sample size comes first: Compare groups -> I (the investigator) assign it. The qualitative part (for example",
                 "a process evaluation) samples from the trial's participants or staff.", .qual_note)),

  term_sr_narrative = list(id = "term_sr_narrative", terminal = TRUE, guidance = TRUE,
    design = "Systematic review without meta-analysis -- no sample size",
    note = "A review includes the studies its search finds; there is no sample size to plan. Register the protocol before searching."),
  term_scoping = list(id = "term_scoping", terminal = TRUE, guidance = TRUE,
    design = "Scoping review -- no sample size",
    note = "A scoping review maps what has been studied; it includes the studies its search finds and has no sample size to plan."),
  term_umbrella = list(id = "term_umbrella", terminal = TRUE, guidance = TRUE,
    design = "Umbrella review (review of reviews) -- no sample size",
    note = "An umbrella review includes the systematic reviews its search finds; there is no sample size to plan. Check how far the reviews include the same primary studies."),
  term_qes = list(id = "term_qes", terminal = TRUE, guidance = TRUE,
    design = "Qualitative evidence synthesis -- no sample size",
    note = "A synthesis of qualitative studies includes the studies its search finds (or a purposive sample of them); there is no numeric sample size to plan."),

  term_case_report = list(id = "term_case_report", terminal = TRUE, guidance = TRUE,
    design = "Case report -- no sample size",
    note = "A case report describes one patient; there is nothing to calculate. To test whether an exposure is linked to the condition, add a comparison group: Compare groups -> I only observe -> selected on their outcome (case-control)."),
  term_case_series = list(id = "term_case_series", terminal = TRUE, guidance = TRUE,
    design = "Case series -- no sample size",
    note = "A case series reports the patients there are (ideally all consecutive ones in a stated period); there is nothing to calculate. To estimate a proportion with a set precision, use Estimate a parameter instead; to test an association, add a comparison group (case-control)."),

  term_ecological_trend = list(id = "term_ecological_trend", terminal = TRUE, guidance = TRUE,
    design = "Ecological time-trend study (areas or groups followed over time)",
    catalog_key = "ecological_guidance",
    note = paste(
      "Group-level data followed over time: the trend describes the groups, not the individuals in them (the ecological fallacy).",
      "Changes in how cases are counted or coded over the years also change the trend. If a program or policy started at a known",
      "date, an interrupted time series (Compare groups -> Someone else assigned it) asks the question more directly."))
)


# Design cards (R/design_cards.R) for end points that are always one design; the others show the card of the `design` flag
# set by the answer that decided the design.
.terminal_cards <- c(
  term_crossover = "crossover",
  term_stepped_wedge = "stepped_wedge",
  term_stepped_wedge_binary = "stepped_wedge",
  term_nma = "nma",
  term_sr_narrative = "sr_narrative",
  term_scoping = "scoping",
  term_umbrella = "umbrella",
  term_qes = "qes",
  term_qual_phenomenology = "phenomenology",
  term_qual_grounded = "grounded",
  term_qual_ethnography = "ethnography",
  term_qual_case_study = "case_study",
  term_qual_descriptive = "qual_descriptive",
  term_mm_explanatory = "mm_explanatory",
  term_mm_exploratory = "mm_exploratory",
  term_mm_convergent = "mm_convergent",
  term_mm_embedded = "mm_embedded",
  term_case_report = "case_report",
  term_case_series = "case_series",
  term_ecological = "ecological",
  term_ecological_trend = "ecological_trend",
  term_its = "its", term_its_slope = "its",
  term_did = "did",
  term_rdd_individual = "rdd", term_rdd_cluster = "rdd",
  term_prepost_means = "prepost",
  term_prepost_props = "prepost",
  term_mr = "mr", term_mr_binary = "mr",
  # FIND-25: the guide's own end points that the registry lacked
  term_diag_precision = "diagnostic_accuracy", term_diag_vs_ref = "diagnostic_accuracy", term_diag_two_indep = "diagnostic_accuracy",
  term_diag_two_paired = "diagnostic_accuracy", term_ppv_npv = "diagnostic_accuracy", term_diag_lr = "diagnostic_accuracy",
  term_diag_dor = "diagnostic_accuracy", term_auc_single = "diagnostic_accuracy", term_auc_paired = "diagnostic_accuracy",
  term_auc_unpaired = "diagnostic_accuracy", term_mrmc = "diagnostic_accuracy",
  term_kappa = "agreement", term_kappa_weighted = "agreement", term_icc = "agreement", term_bland_altman = "agreement", term_ccc = "agreement", term_deming = "agreement",
  term_pred_binary = "prediction", term_pred_continuous = "prediction", term_pred_survival = "prediction",
  term_pred_extval = "prediction", term_pred_extval_tte = "prediction", term_pred_updating = "prediction",
  term_sccs = "sccs", term_case_cohort = "case_cohort", term_psm = "psm", term_time_varying = "time_varying",
  term_time_varying_slope = "time_varying",
  term_simon = "phase2", term_dose_finding_n = "dose_finding", term_dose_finding_crm = "dose_finding",
  term_dose_finding_3plus3 = "dose_finding")
for (.id in names(.terminal_cards)) design_nodes[[.id]]$card <- .terminal_cards[[.id]]
rm(.id)

# "I already know which test" branch, generated from home_catalog.R's
# test_families so a new calculator added to a family appears here without
# touching this file: bytest_family -> bytest_<family id> -> term_cat_<key>.
.bytest_nodes <- function(families = test_families) {
  nodes <- list()
  fam_opts <- list()
  for (fam in families) {
    keys <- Filter(function(k) isTRUE(catalog_entry(k)$built), fam$catalog_keys)
    if (length(keys) == 0) next
    fam_node <- paste0("bytest_", fam$id)
    fam_opts[[length(fam_opts) + 1]] <- list(label = fam$label, next_id = fam_node)
    nodes[[fam_node]] <- list(
      id = fam_node, stage = 3,
      question = paste0(fam$label, ": which calculation?"),
      help = fam$hint,
      options = lapply(keys, function(k) {
        list(label = catalog_entry(k)$label, next_id = paste0("term_cat_", k))
      })
    )
    for (k in keys) {
      tid <- paste0("term_cat_", k)
      nodes[[tid]] <- .term(tid, catalog_entry(k)$label, k)
    }
  }
  nodes$bytest_family <- list(
    id = "bytest_family", stage = 3,
    question = "Which family of statistical test?",
    help = "The same grouping as the \"Browse all calculators\" tab's test-family view.",
    options = fam_opts
  )
  nodes
}

design_nodes <- c(design_nodes, .bytest_nodes())

# Every catalog key some path from root can end on, trying each value a
# flag-dependent next_id/catalog_key branches on. Used by the coverage tests.
design_reachable_keys <- function(nodes = design_nodes) {
  flag_sets <- c(
    list(list(outcome = "continuous"), list(outcome = "binary")),
    lapply(c("groups_count", "indep_cont", "cc_cont_matching"), function(n) list(outcome = "continuous", cont_next = n)),
    lapply(c("RR", "OR", "RD", "MD"), function(t) list(tsa_outcome = t))
  )
  resolve <- function(x, flags) if (is.function(x)) x(flags) else x
  seen <- character(0)
  keys <- character(0)
  queue <- "root"
  while (length(queue)) {
    id <- queue[1]
    queue <- queue[-1]
    if (id %in% seen) next
    seen <- c(seen, id)
    node <- nodes[[id]]
    for (flags in flag_sets) {
      if (isTRUE(node$terminal)) {
        keys <- c(keys, resolve(node$catalog_key, flags))
      } else {
        for (opt in node$options) queue <- c(queue, resolve(opt$next_id, flags))
      }
    }
  }
  structure(unique(keys), nodes_reached = seen)
}
