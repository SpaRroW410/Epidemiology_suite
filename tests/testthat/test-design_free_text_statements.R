# A design the text states for itself answers the guide's first questions (FIND-26, FIND-28, FIND-31; R/design_free_text.R,
# .free_text_statements). The texts are titles and phrases from the guide test battery (tools/guide-validation/), where a word
# elsewhere in an abstract used to decide the design, and phrasings the battery does not contain.

answers_of <- function(text) vapply(walk_free_text(text)$trace, function(t) t$answer, "")
first_of <- function(text) answers_of(text)[1]

test_that("a stated cross-sectional study: an estimate, or a cross-sectional comparison when something is compared (FIND-26)", {
  expect_equal(walk_free_text("Cross-sectional study on public health knowledge among first-year university students in Japan")$node_id,
               "term_prop_precision")
  expect_equal(walk_free_text("A cross-sectional study of anaemia prevalence among pregnant women")$node_id, "term_prop_precision")
  # a determinants question with a stated cross-sectional design takes the survey route (.rq_routes), not the four-design choice
  r <- walk_free_text("Prevalence and Risk Factors of Obesity Among Type 2 Diabetic Participants in Abha, Saudi Arabia: A Cross-Sectional Study")
  expect_equal(r$node_id, "term_prop_precision")
  expect_null(r$flags$ambiguous)
  expect_true(isTRUE(r$flags$determinants))   # the guide's last step still notes the association's own sample size
  expect_match(first_of("Determinants of COVID-19 Vaccine Hesitancy: A Cross-Sectional Study in Three Communities"), "^Estimate a parameter")
  # "correlated factors" is a determinants phrase, not a correlation study
  expect_match(first_of("Gender differences in the prevalence, correlated factors and comorbidity of depression in adolescents: a cross-sectional study"),
               "^(Estimate a parameter|Compare groups)")
  expect_equal(answers_of("Comparing mean BMI between men and women: a cross-sectional study")[3],
               "Neither -- both exposure and outcome measured at the same time (cross-sectional)")
  # "knowledge among" names a descriptive topic
  expect_equal(walk_free_text("Knowledge among nurses about hand hygiene in a tertiary hospital")$node_id, "term_prop_precision")
})

test_that("a stated design outranks analysis words found elsewhere in an abstract (FIND-28)", {
  rct <- "Digital treatment for anxiety: a randomized clinical trial. Outcome scores were correlated with adherence in a regression model."
  expect_equal(answers_of(rct)[1:2], c("Compare groups / test an association or hypothesis", "I (the investigator) assign it"))
  expect_equal(answers_of("Nested case-control study of maternal mortality. Conditional logistic regression was used.")[3],
               "Cases drawn from within a defined cohort, controls sampled from it (nested case-control)")
  # "sensitivity analysis" is not a diagnostic word
  expect_match(first_of("Physical activity programme for workers: cluster-level nonrandomized controlled trial. A sensitivity analysis was done."),
               "^Compare groups")
  expect_false(isTRUE(grepl("^Assess the accuracy", first_of("Daily steps and depression. Sensitivity analyses excluded early cases."))))
  expect_match(first_of("Sensitivity and specificity of a rapid test"), "^Assess the accuracy")   # the diagnostic words still work
  # the ROC curve of a nomogram is its discrimination, not a diagnostic test
  expect_match(first_of("A novel nomogram for survival prediction in renal cell carcinoma. The area under the ROC curve was 0.81."),
               "^Build or validate a prediction")
  # reviews first: a review of trials is a review
  expect_match(first_of("A Systematic Review and Meta-Analysis of RCTs Assessing Efficacy of Lifestyle Interventions"), "^Plan a meta-analysis")
  expect_equal(walk_free_text("Healthcare workers' perceptions of patient safety culture: a scoping review. Qualitative and quantitative studies were included.")$node_id,
               "term_scoping")
  expect_equal(walk_free_text("Drug treatments for mild or moderate covid-19: systematic review and network meta-analysis")$node_id, "term_nma")
  # PPS as an abbreviation is not survey sampling; PPS with a sampling context still is
  expect_match(first_of("Dexmedetomidine for paediatric CT sedation: a randomized controlled trial. PPS scores were recorded."), "^Compare groups")
  expect_equal(walk_free_text("We will select villages by PPS and estimate the prevalence of anaemia")$node_id, "term_survey_select_pps")
  # a case series that also says "associated with" is a case series, not the association question
  expect_equal(walk_free_text("A Case Series Examining the 1-year Follow-up Outcomes of Myocarditis Associated with COVID-19 Vaccination")$node_id,
               "term_case_series")
})

test_that("umbrella reviews are checked before meta-analysis (FIND-27)", {
  expect_equal(walk_free_text("An exposure-wide umbrella review of meta-analyses of risk factors for type 2 diabetes")$node_id, "term_umbrella")
})

test_that("a design the text only mentions does not decide it; two designs stated outright are still asked", {
  expect_equal(answers_of("Evidence from randomized trials is lacking, so we conducted a prospective cohort study of statin users")[2],
               "I only observe what happened naturally")
  expect_match(first_of("We did a retrospective cohort study; findings agree with a previous meta-analysis"), "^Compare groups")
  expect_equal(answers_of("Unlike previous cross-sectional studies, we followed a birth cohort for 10 years")[3],
               "Their exposure status (outcome measured/ascertained later)")
  r <- walk_free_text("A randomised trial nested in a prospective cohort study of pregnant women")
  expect_equal(r$node_id, "allocation")
  expect_setequal(r$flags$conflict$options, c(1, 2))
  # case-cohort is not a cohort
  expect_equal(walk_free_text("Case-cohort design with a random sub-cohort")$node_id, "term_case_cohort")
})

test_that("a case-fatality rate or a registry study with nothing compared is an estimate (FIND-31)", {
  expect_equal(walk_free_text("Case-Fatality Rate in Parkinson's Disease: A Nationwide Registry Study")$node_id, "term_prop_precision")
  expect_equal(walk_free_text("Case fatality rate of dengue in Kerala")$node_id, "term_prop_precision")
  expect_match(first_of("A registry-based study comparing survival of men and women after stroke"), "^Compare groups")
  # analysis of counts already in hand still goes to Analyze
  expect_match(first_of("Analyze the counts I have: a 2x2 table from a case-control study"), "^Analyze counts")
})

test_that("a prognostic factor study has its own option, leading to the regression for its outcome (FIND-29)", {
  opt <- design_nodes$pred_type$options[[7]]
  expect_match(opt$label, "^Prognostic factor study")
  expect_equal(vapply(design_nodes$progfactor_outcome$options, function(o) o$next_id, ""), c("cox_type", "logit_type", "reg_type"))
  r <- walk_free_text("Retrospective cohort study evaluating clinical, biochemical and pharmacological prognostic factors for prostate cancer progression")
  expect_equal(r$node_id, "cox_type")
  expect_equal(walk_free_text("Prognostic value of serum albumin for 30-day mortality in sepsis")$node_id, "logit_type")
  expect_equal(walk_free_text("Prognostic significance of tumour budding for survival in colorectal cancer")$node_id, "cox_type")
  # a model is still a model
  expect_equal(walk_free_text("Develop a prognostic model to predict mortality")$node_id, "pred_type")
  expect_match(walk_free_text("A prognostic nomogram for ICU mortality in sepsis")$trace[[1]]$answer, "^Build or validate")
  expect_length(walk_free_text("A prognostic nomogram for ICU mortality in sepsis")$trace, 1)
})

test_that("a nomogram paper that selects 'independent prognostic factors' for its model stays a model (FIND-29)", {
  txt <- paste("A novel nomogram for survival prediction in renal cell carcinoma with brain metastases.",
               "Cox regression identified independent prognostic factors, which were used to construct the nomogram.")
  r <- walk_free_text(txt)
  expect_equal(r$node_id, "pred_type")
})

test_that("a guideline or a statement is not a study, and the guide says so; a study about guidelines is a study (FIND-30)", {
  skip_on_cran() # over 1 s; see helper-slow.R
  for (t in c("2024 Guideline for the Primary Prevention of Stroke",
              "2022 AHA/ACC/HFSA Guideline for the Management of Heart Failure",
              "Cardiovascular risk in women: A Scientific Statement From the American Heart Association",
              "International consensus statement on the diagnosis of sepsis")) {
    r <- walk_free_text(t)
    expect_true(isTRUE(r$flags$not_a_study), info = t)
    expect_length(r$trace, 0)
  }
  # the guideline's abstract speaks of comparing evidence: still not a study
  expect_true(isTRUE(walk_free_text("2024 Guideline for the Primary Prevention of Stroke. Recommendations compare the evidence for each therapy.")$flags$not_a_study))
  expect_null(walk_free_text("Adherence to guidelines for hypertension care: a cross-sectional study")$flags$not_a_study)
  expect_null(walk_free_text("Guidelines for antibiotic use: a cluster randomized trial of an education programme")$flags$not_a_study)

  shiny::testServer(function(input, output, session) design_wizard_server(input, output, session), {
    session$setInputs(design_wizard_freetext = "2024 Guideline for the Primary Prevention of Stroke")
    session$setInputs(design_wizard_parse = 1)
    expect_match(as.character(output$design_wizard_trace$html), "not a study: it has no sample size to plan")
  })
})
