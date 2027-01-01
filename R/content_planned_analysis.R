# The analysis each sample-size function assumes, as one sentence (CHECKLIST WB-19). study_protocol_text() (R/mod_studies.R) writes
# it under "Statistical analysis" for a result whose R code is known (.ss_call_find(), R/calc_result.R), followed by a bracketed
# reminder of what only the investigator can say. Keyed by the calc_*() function without "calc_"; the first word is how the
# significance level is given:
#   two   two-sided                       one   one-sided
#   ask   as the result's `alternative`   any   no direction (an omnibus test)
#   each  each of two one-sided tests     fam   two-sided, family-wise (all comparisons together)
#   none  no significance test, or the sentence says it itself
# The tests are the ones the formulas assume, checked by simulation where test-power_as_labelled.R and PKG-14 / PKG-15 say so.
.planned_analysis <- c(
  # means
  means_1s = "ask The mean will be compared with the reference value by a one-sample t test",
  means_2s_indep = "ask The means of the two groups will be compared by a two-sample t test",
  means_2s_unequal_n = "ask The means of the two groups will be compared by a two-sample t test",
  means_welch = "ask The means of the two groups will be compared by Welch's t test, which does not assume equal variances",
  means_paired = "ask The mean of the within-pair differences will be tested by a paired t test",
  means_anova = "any The group means will be compared by one-way analysis of variance (F test)",
  means_posthoc_pairwise = "fam The group means will be compared pair by pair, with a Bonferroni correction for the number of comparisons",
  means_planned_contrast = "ask The planned linear contrast of the group means will be tested by a t test with the pooled variance",
  anova_general = "any The effect of interest will be tested by the F test of the factorial model (ANOVA or ANCOVA)",
  rm_anova = "any The effect of interest will be tested by the F test of a repeated-measures analysis of variance, with a correction for non-sphericity if needed",
  manova_hotelling = "any The two groups will be compared on all outcomes together by Hotelling's T-squared test",
  manova_k_groups = "any The groups will be compared on all outcomes together by a one-way multivariate analysis of variance",
  variance_single = "ask The variance will be compared with the reference value by the chi-square test of a single variance",
  variance_two = "ask The variances of the two groups will be compared by the F test",
  tost_means = "each Equivalence of the two means will be concluded if both one-sided t tests against the equivalence limits reject",
  noninferiority_means = "one Non-inferiority will be concluded if the t test of the difference in means against the margin rejects",
  # proportions and tables
  proportion_1s = "ask The proportion will be compared with the reference value by a z test",
  proportion_2s = "ask The proportions of the two groups will be compared by a z test (equivalently, for a two-sided test, the chi-square test without continuity correction)",
  proportion_posthoc_pairwise = "fam The proportions will be compared pair by pair, with a Bonferroni correction for the number of comparisons",
  binomial_exact = "ask The proportion will be compared with the reference value by the exact binomial test",
  fisher_exact = "ask The proportions of the two groups will be compared by Fisher's exact test",
  boschloo_exact = "ask The proportions of the two groups will be compared by Boschloo's exact unconditional test",
  chisq_gof = "any The observed distribution will be compared with the reference distribution by the chi-square goodness-of-fit test",
  chisq_independence = "any The association between the two categorical variables will be tested by Pearson's chi-square test",
  cochran_armitage_trend = "ask The trend in the proportions across the ordered groups will be tested by the Cochran-Armitage test",
  mcnemar = "two The paired proportions will be compared by McNemar's test",
  mantelhaenszel = "two The proportions of the two groups will be compared by the Mantel-Haenszel test, stratified as in the calculation",
  tost_proportions = "each Equivalence of the two proportions will be concluded if both one-sided z tests against the equivalence limits reject",
  noninferiority_proportions = "one Non-inferiority will be concluded if the z test of the difference in proportions against the margin rejects",
  noninferiority_or = "one Non-inferiority will be concluded if the test of the log odds ratio against the margin rejects",
  noninferiority_rr = "one Non-inferiority will be concluded if the Farrington-Manning test of the relative risk against the margin rejects",
  bayesian_assurance_or = "none The treatment effect will be estimated as a log odds ratio with a credible interval of the level used in the calculation, and success will be declared if the interval lies on the required side of the threshold",
  dose_finding_n = "none The maximum tolerated dose will be the dose whose probability of a dose-limiting toxicity, estimated by the model of the continual reassessment method from the outcomes of all patients, is nearest the target",
  dose_finding_crm = "none The maximum tolerated dose will be the dose whose probability of a dose-limiting toxicity, estimated by the model of the continual reassessment method from the outcomes of all patients, is nearest the target",
  dose_finding_3plus3 = "none The maximum tolerated dose will be chosen by the rules of the 3+3 design from the number of patients with a dose-limiting toxicity at each dose",
  simon = "none The treatment will be judged by the decision rule of the two-stage design: the trial stops for futility after the first stage, or the treatment is declared promising at the end, according to the numbers of responses given above",
  # rates and counts
  rate_comparison = "ask The incidence rates of the two groups will be compared by Poisson regression of the event counts, with person-time as offset",
  poisson_exact = "ask The rate will be compared with the reference rate by the exact Poisson test",
  poisson_regression_continuous = "two The association between the continuous predictor and the rate will be tested in a Poisson regression (Wald test)",
  negative_binomial_rates = "ask The event rates of the two groups will be compared by negative binomial regression, with follow-up time as offset",
  # observational studies
  cohort = "ask The risks of the exposed and the unexposed will be compared by a chi-square test without continuity correction, and summarized as a relative risk",
  case_control_unmatched = "ask Exposure among cases and controls will be compared by a chi-square test without continuity correction, and summarized as an odds ratio",
  case_control_matched = "ask Exposure among cases and their matched controls will be compared by a matched analysis (McNemar or Mantel-Haenszel test; conditional logistic regression), and summarized as an odds ratio",
  case_control_nested_binary = "two The odds ratio will be estimated and tested by conditional logistic regression on the matched sets",
  case_control_nested_continuous = "two The odds ratio per unit of the exposure will be estimated and tested by conditional logistic regression on the matched sets",
  case_control_case_cohort = "ask The hazard ratio will be estimated and tested by a Cox model weighted for the case-cohort sampling",
  sccs_samplesize = "two The relative incidence in the risk period will be estimated by conditional Poisson regression of the self-controlled case series and tested by a likelihood ratio test",
  did = "two The effect will be estimated by a difference-in-differences model of the repeated measurements, allowing for the correlation within a unit",
  its_n = "two The change after the interruption will be estimated by segmented regression, allowing for autocorrelation",
  rdd = "two The effect at the cut-off will be estimated by a linear regression of the outcome on the assignment score and the condition",
  rdd_cluster = "two The effect will be estimated from the group means by an analysis of covariance on the pretest mean and the condition",
  mr_binary = "two The causal effect will be estimated by Mendelian randomization with the genetic instrument, and tested through the association between the instrument and the outcome",
  mr_continuous = "two The causal effect will be estimated by Mendelian randomization (two-stage least squares) with the genetic instrument",
  time_varying_exposure = "two The effect of the exposure will be estimated by a regression model of the repeated measurements, allowing for the correlation within a person",
  time_varying_slope = "two The effect of the exposure on the rate of change will be estimated by a regression model of the repeated measurements, allowing for the correlation within a person",
  # regression and correlation
  regression_slope = "ask The slope will be tested by the t test in a simple linear regression",
  regression_f2 = "any The predictors will be tested together by the overall F test of a multiple linear regression",
  regression_r2_increase = "any The added predictors will be tested together by the F test for the increase in R-squared",
  logistic_binary = "two The odds ratio will be estimated and tested by logistic regression",
  logistic_binary_adjusted = "two The odds ratio will be estimated and tested by logistic regression, adjusted for the covariates",
  logistic_continuous = "two The odds ratio per standard deviation of the predictor will be estimated and tested by logistic regression",
  logistic_continuous_adjusted = "two The odds ratio per standard deviation of the predictor will be estimated and tested by logistic regression, adjusted for the covariates",
  multinomial_logistic = "any The association will be tested by the likelihood ratio test of a multinomial logistic regression",
  ordinal_proportional_odds = "two The distributions of the ordered outcome in the two groups will be compared by a proportional-odds model (equivalently, the Wilcoxon-Mann-Whitney test)",
  correlation = "ask The Pearson correlation will be tested against zero",
  correlation_partial = "ask The partial correlation, given the covariates, will be tested against zero",
  correlation_point_biserial = "ask The point-biserial correlation will be tested against zero (equivalently, a two-sample t test)",
  correlation_spearman = "ask Spearman's rank correlation will be tested against zero",
  correlation_two_independent = "ask The two independent correlations will be compared by a z test of their Fisher-transformed values",
  correlation_two_dependent = "ask The two correlations, which share a variable and a sample, will be compared by a test for dependent correlations",
  correlation_two_nonoverlap = "ask The two correlations, measured in the same sample, will be compared by a test for dependent, non-overlapping correlations",
  sem_rmsea_samplesize = "any The fit of the model will be judged by the RMSEA test of the calculation",
  # nonparametric tests
  wilcoxon_rank_sum = "two The two groups will be compared by the Wilcoxon rank-sum (Mann-Whitney) test",
  wilcoxon_signed_rank = "two The differences will be tested by the Wilcoxon signed-rank test",
  sign_test = "ask The differences will be tested by the sign test",
  kruskal_wallis = "any The groups will be compared by the Kruskal-Wallis test",
  friedman = "any The repeated measurements will be compared by the Friedman test",
  jonckheere_terpstra = "ask The ordered alternative will be tested by the Jonckheere-Terpstra test",
  kendall_tau = "two The association will be tested by Kendall's tau",
  # diagnostic accuracy and agreement
  roc_auc = "two The area under the ROC curve will be estimated and compared with 0.5",
  compare_two_aucs = "two The areas under the two ROC curves, measured in the same subjects, will be compared by a test for correlated curves",
  compare_two_aucs_unpaired = "two The areas under the two ROC curves will be compared by a z test for independent samples",
  diagnostic_vs_reference = "ask Sensitivity and specificity will each be compared with the reference value by a one-sample test of a proportion, with continuity correction",
  diagnostic_two_indep = "ask The accuracy of the two tests, used in different subjects, will be compared by a two-proportion test with continuity correction",
  diagnostic_two_paired = "ask The accuracy of the two tests, used in the same subjects, will be compared by McNemar's test",
  diagnostic_odds_ratio = "ask The diagnostic odds ratio will be tested against 1 by comparing the proportions of positive results in people with and without the condition",
  kappa_weighted = "none Agreement will be summarized by the weighted kappa, with the weights of the calculation, and its confidence interval",
  # survival
  logrank = "two The survival curves of the two groups will be compared by the log-rank test",
  survival_noncompliance = "two The survival curves of the two groups will be compared by the log-rank test, by intention to treat",
  survival_stratified = "ask The survival curves of the two groups will be compared by the stratified log-rank test",
  survival_one_sample = "one Survival will be compared with the historical control curve by the one-sample log-rank test",
  cox_binary = "two The hazard ratio will be estimated and tested in a Cox proportional-hazards model, adjusted for any covariates",
  cox_continuous = "two The hazard ratio per unit of the covariate will be estimated and tested in a Cox proportional-hazards model, adjusted for any other covariates",
  noninferiority_hr = "one Non-inferiority will be concluded if the test of the log hazard ratio against the margin, in a Cox model, rejects",
  competing_risks_joint = "two The cause-specific hazard and the any-cause hazard will be tested jointly by the test chosen in the calculation",
  # trials: crossover, bioequivalence, monitoring, multiplicity
  crossover_2x2 = "two The within-subject treatment difference will be tested by a t test that allows for the period and sequence of the crossover",
  nof1_program = "one The patients randomized to personalized (N-of-1) trials and those on standard of care will be compared on the mean outcome",
  tost_bioequivalence = "each Bioequivalence will be concluded if both one-sided t tests of the log-scale ratio against the limits reject",
  tost_assurance = "each Bioequivalence will be concluded if both one-sided t tests of the log-scale ratio against the limits reject",
  scaled_be = "one Bioequivalence will be judged by the reference-scaled method of the regulator chosen in the calculation, with the constraint on the point estimate",
  blinded_ssr = "one The means of the two groups will be compared by a t test at the end of the trial, after the blinded re-estimation of the sample size",
  group_sequential_normal = "ask The means will be compared at each planned analysis with the stopping boundaries of the group-sequential design",
  group_sequential_binary = "ask The proportions will be compared at each planned analysis with the stopping boundaries of the group-sequential design",
  group_sequential_survival = "ask The survival curves will be compared by the log-rank test at each planned analysis, with the stopping boundaries of the group-sequential design",
  lan_demets_k = "two The groups will be compared at each planned analysis with the boundaries of the alpha-spending function",
  lan_demets_normal = "two The means will be compared at each planned analysis with the boundaries of the alpha-spending function",
  multiplicity_dunnett = "fam Each active arm will be compared with the common control by Dunnett's test",
  multiplicity_dunnett_prop = "ask The proportion in each active arm will be compared with the control arm's by a z test with the pooled variance, against Dunnett's critical value, which keeps the family-wise error of all the comparisons together",
  multiplicity_holm = "fam The endpoints will be tested by two-sample t tests, with the multiple-testing procedure chosen in the calculation",
  multiplicity_means_1s = "none Each endpoint will be tested by a one-sample t test at the adjusted significance level of the calculation",
  multiplicity_means_2s = "none Each comparison will be made by a two-sample t test at the adjusted significance level of the calculation",
  multiplicity_proportion_1s = "none Each endpoint will be tested by a z test of the proportion at the adjusted significance level of the calculation",
  multiplicity_proportion_2s = "none Each comparison will be made by a z test of two proportions at the adjusted significance level of the calculation",
  # clusters, units and repeated measurements
  crt = "two The arms will be compared by an analysis that allows for the clustering (a mixed model, or a comparison of cluster-level summaries)",
  stepped_wedge_normal = "two The intervention effect will be estimated by a linear mixed model with fixed effects for time and random effects for the clusters",
  stepped_wedge_binary = "two The intervention effect will be estimated on the log odds scale by a logistic model with effects for time that allows for the clustering",
  patient_units_between_binary = "two The proportions will be compared by an analysis that allows for the correlation between units of one patient",
  patient_units_between_continuous = "two The means will be compared by an analysis that allows for the correlation between units of one patient",
  patient_units_within_continuous = "two The two treatments will be compared within patients, by an analysis that allows for the correlation between units of one patient",
  multilevel_two_level = "two The difference between the groups' slopes will be estimated by a mixed model with random intercepts and slopes for the subjects",
  multilevel_three_level = "two The difference between the groups' slopes will be estimated by a mixed model with random effects for the clusters and for the subjects in them",
  longitudinal_diggle = "ask The difference between the groups' slopes will be tested in a marginal (GEE) model of the repeated measurements",
  longitudinal_slope_diff = "ask The difference between the groups' slopes will be tested in a marginal (GEE) model of the repeated measurements",
  longitudinal_edland = "ask The difference between the groups' slopes will be tested in a mixed model with random intercepts and slopes",
  longitudinal_hu = "ask The difference between the groups' slopes will be tested in a mixed model with random intercepts and slopes and one baseline mean common to both arms",
  mmrm_ar1 = "ask The groups will be compared at the last visit in a mixed model for repeated measures (MMRM)",
  mmrm_patterns = "ask The groups will be compared by the contrast of the calculation in a mixed model for repeated measures (MMRM)",
  # meta-analysis
  meta_nma_power = "two The comparison will be estimated by a network meta-analysis that combines direct and indirect evidence",
  tsa_information_size = "any The pooled effect will be tested with the monitoring boundaries of a trial sequential analysis, until the required information size is reached"
)

# The planned-analysis sentence of a study entry, or "" when its function is not known or has no sentence
.planned_analysis_text <- function(e) {
  if (!is.character(e$code) || length(e$code) != 1 || !startsWith(e$code, "calc_")) return("")
  fun <- sub("^calc_([A-Za-z0-9_]+)\\(.*$", "\\1", sub("\n.*$", "", e$code))
  if (!fun %in% names(.planned_analysis)) return("")
  how <- sub(" .*$", "", .planned_analysis[[fun]])
  text <- sub("^[a-z]+ ", "", .planned_analysis[[fun]])
  alpha <- e$inputs$alpha
  if (how == "none" || !is.character(alpha) || length(alpha) != 1 || !nzchar(alpha)) return(paste0(text, "."))
  if (how == "ask") {
    alt <- e$inputs$alternative
    how <- if (!is.character(alt) || length(alt) != 1) "any" else if (grepl("two", alt, fixed = TRUE)) "two" else "one"
  }
  paste0(text, switch(how,
    two = ", two-sided at a significance level of ",
    one = ", one-sided at a significance level of ",
    any = ", at a significance level of ",
    each = ", each at a significance level of ",
    fam = ", with a two-sided significance level for all comparisons together of "), alpha, ".")
}
