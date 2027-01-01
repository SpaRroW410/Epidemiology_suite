# Resolve a possibly-dynamic field (string, or function(flags) -> string/NULL)
# against every flag combination the tree can actually produce, so tests
# exercise both the "continuous" and "binary" outcome paths.
.flag_combos <- list(
  list(outcome = "continuous", cluster = FALSE),
  list(outcome = "binary", cluster = FALSE),
  list(outcome = "continuous", cluster = TRUE),
  list(outcome = "binary", cluster = TRUE)
)

.resolve <- function(field, flags) if (is.function(field)) field(flags) else field

# The structural checks below collect every problem and assert once: with
# ~320 nodes x 4 flag combinations, one expectation per check made this file
# take over half a minute.

test_that("every next_id (static or dynamic) points at a real node", {
  bad <- character(0)
  for (node in design_nodes) {
    if (isTRUE(node$terminal)) next
    for (opt in node$options) {
      for (flags in .flag_combos) {
        nid <- .resolve(opt$next_id, flags)
        if (is.null(nid) || !(nid %in% names(design_nodes))) {
          bad <- c(bad, paste0("node '", node$id, "' option '", opt$label, "' -> missing node '", nid, "'"))
        }
      }
    }
  }
  expect_equal(unique(bad), character(0))
})

test_that("every terminal is either a built catalog entry, an explicit not-built note, or guidance", {
  bad <- character(0)
  terminals <- Filter(function(n) isTRUE(n$terminal), design_nodes)
  for (node in terminals) {
    for (flags in .flag_combos) {
      key <- .resolve(node$catalog_key, flags)
      if (!is.null(key)) {
        entry <- catalog_entry(key)
        if (is.null(entry)) {
          bad <- c(bad, paste0("terminal '", node$id, "' catalog_key '", key, "' not in calculator_catalog"))
        } else if (!isTRUE(entry$built)) {
          bad <- c(bad, paste0("terminal '", node$id, "' points at an unbuilt catalog entry '", key, "'"))
        }
      } else if (!isTRUE(node$guidance) && is.null(node$would_use)) {
        bad <- c(bad, paste0("terminal '", node$id, "' has no catalog_key, isn't guidance, and has no would_use note"))
      }
    }
  }
  expect_equal(unique(bad), character(0))
})

test_that("no node id collides with itself as its own next_id (no accidental infinite loop)", {
  bad <- character(0)
  for (node in design_nodes) {
    if (isTRUE(node$terminal)) next
    for (opt in node$options) {
      for (flags in .flag_combos) {
        if (identical(.resolve(opt$next_id, flags), node$id)) bad <- c(bad, node$id)
      }
    }
  }
  expect_equal(unique(bad), character(0))
})

# --- Spot-check full paths end-to-end, mirroring how the wizard server walks
#     the tree (state$node_id starts at "root", flags accumulate from `set`).

.walk <- function(answer_labels) {
  node_id <- "root"
  flags <- list()
  for (label in answer_labels) {
    node <- design_nodes[[node_id]]
    opt <- Find(function(o) identical(o$label, label), node$options)
    if (is.null(opt)) stop("no option '", label, "' at node '", node_id, "'")
    if (!is.null(opt$set)) for (nm in names(opt$set)) flags[[nm]] <- opt$set[[nm]]
    node_id <- if (is.function(opt$next_id)) opt$next_id(flags) else opt$next_id
  }
  list(node = design_nodes[[node_id]], flags = flags)
}

test_that("estimation -> single proportion precision routes correctly", {
  res <- .walk(c("Estimate a parameter with precision (prevalence, mean, rate...)",
                 "A proportion / prevalence"))
  expect_true(isTRUE(res$node$terminal))
  expect_equal(res$node$catalog_key, "proportion_single_precision")
  expect_true(isTRUE(catalog_entry(res$node$catalog_key)$built))
})

test_that("RCT superiority, individual allocation, 2 independent continuous groups -> two independent means", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I (the investigator) assign it",
                 "Individual subjects",
                 "Show one arm is better (superiority)",
                 "Continuous (e.g. BP, Hb, BMI, a score)", "Mean and standard deviation (roughly symmetric)",
                 "2 groups",
                 "Independent",
                 "No -- equal group sizes and similar variances (t-test)"))
  expect_true(isTRUE(res$node$terminal))
  key <- res$node$catalog_key(res$flags)
  expect_equal(key, "means_two_indep")
})

test_that("RCT superiority, cluster allocation, 2 independent binary groups -> two proportions, cluster flag set", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I (the investigator) assign it",
                 "Groups/clusters (villages, schools, PHCs, wards)",
                 "Show one arm is better (superiority)",
                 "Binary (e.g. cured/not, positive/negative)",
                 "2 groups",
                 "Independent",
                 "Standard large-sample test (z / chi-square)"))
  expect_true(isTRUE(res$node$terminal))
  expect_true(isTRUE(res$flags$cluster))
  key <- res$node$catalog_key(res$flags)
  expect_equal(key, "proportion_two_indep")
})

test_that("observational, selected on outcome, unmatched -> unmatched case-control", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I only observe what happened naturally",
                 "Their outcome/disease status (exposure ascertained backwards)",
                 "Exposed or not (yes/no): odds ratio",
                 "No -- unmatched"))
  expect_true(isTRUE(res$node$terminal))
  expect_equal(res$node$catalog_key, "case_control_unmatched")
})

test_that("observational, selected on outcome, individually matched -> matched case-control", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I only observe what happened naturally",
                 "Their outcome/disease status (exposure ascertained backwards)",
                 "Exposed or not (yes/no): odds ratio",
                 "Yes -- individually matched 1:1 or 1:m"))
  expect_equal(res$node$catalog_key, "case_control_matched")
})

test_that("observational, each case is own control -> case-crossover, reuses matched case-control catalog entry", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I only observe what happened naturally",
                 "Each case is their own control, compared across different time windows (case-crossover)"))
  expect_true(isTRUE(res$node$terminal))
  expect_equal(res$node$catalog_key, "case_crossover")
  entry <- catalog_entry(res$node$catalog_key)
  expect_true(isTRUE(entry$built))
  expect_equal(entry$module_input_id, "case_control-design")
  expect_equal(entry$design_value, "matched")
})

.key <- function(res) { k <- res$node$catalog_key; if (is.function(k)) k(res$flags) else k }

test_that("observational, selected on exposure: the cohort's outcome decides the calculator", {
  base <- c("Compare groups / test an association or hypothesis", "I only observe what happened naturally",
            "Their exposure status (outcome measured/ascertained later)")
  expect_equal(.key(.walk(c(base, "Whether the disease/event occurred (a risk: relative risk)"))), "cohort_rr")
  # a measurement compared between exposed and unexposed is a difference in means, not a relative risk
  cont <- c(base, "A measurement compared between exposed and unexposed (a difference in means, e.g. blood pressure, hemoglobin)", "Mean and standard deviation (roughly symmetric)")
  expect_equal(.key(.walk(c(cont, "No -- equal group sizes and similar variances (t-test)"))), "means_two_indep")
  expect_equal(.key(.walk(c(cont, "Unequal group sizes (e.g. 2:1 allocation)"))), "means_two_indep_unequal_n")
  expect_equal(.key(.walk(c(cont, "Clearly unequal variances (Welch's t-test)"))), "means_welch")
  expect_equal(.key(.walk(c(base, "An incidence rate per person-time (rate ratio)"))), "rate_comparison")
  expect_equal(.key(.walk(c(base, "Time to an event (survival, hazard ratio)", "Log-rank test (two survival curves)"))), "logrank")
})

test_that("case-control: a yes/no exposure gives the odds-ratio calculators, a measured exposure the mean-difference ones", {
  base <- c("Compare groups / test an association or hypothesis", "I only observe what happened naturally",
            "Their outcome/disease status (exposure ascertained backwards)")
  expect_equal(.key(.walk(c(base, "Exposed or not (yes/no): odds ratio", "No -- unmatched"))), "case_control_unmatched")
  expect_equal(.key(.walk(c(base, "Exposed or not (yes/no): odds ratio", "Yes -- individually matched 1:1 or 1:m"))), "case_control_matched")
  cont <- c(base, "A measurement compared between cases and controls (a difference in mean levels, e.g. serum lead, vitamin D)", "Mean and standard deviation (roughly symmetric)")
  expect_equal(.key(.walk(c(cont, "No -- unmatched (two independent groups)", "No -- equal group sizes and similar variances (t-test)"))),
               "means_two_indep")
  expect_equal(.key(.walk(c(cont, "Yes -- individually matched, one control per case (analyzed as paired differences)"))), "means_two_dep")
  expect_equal(.key(.walk(c(cont, "Yes -- individually matched, two or more controls per case (conditional logistic regression)"))),
               "case_control_matched_measured")
  expect_equal(.key(.walk(c(cont, "Frequency-matched (analyzed as two independent groups, adjusting for the matching factors)",
                            "Clearly unequal variances (Welch's t-test)"))), "means_welch")
})

test_that("comparison, time-to-event outcome -> log-rank", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I (the investigator) assign it",
                 "Individual subjects",
                 "Show one arm is better (superiority)",
                 "Time-to-event (e.g. survival, time to recurrence)",
                 "Log-rank test (two survival curves)"))
  expect_equal(res$node$catalog_key, "logrank")
})

test_that("single-arm Phase II -> Simon two-stage", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I (the investigator) assign it",
                 "Individual subjects",
                 "Single-arm, response rate vs. a historical control (Phase II)"))
  expect_equal(res$node$catalog_key, "simon_two_stage")
})

test_that("equivalence, continuous outcome -> TOST means; proportion outcome -> TOST proportions", {
  res_cont <- .walk(c("Compare groups / test an association or hypothesis",
                       "I (the investigator) assign it",
                       "Individual subjects",
                       "Show both arms are practically equivalent (equivalence)",
                       "Continuous (means)"))
  expect_equal(res_cont$node$catalog_key, "tost_means")

  res_prop <- .walk(c("Compare groups / test an association or hypothesis",
                       "I (the investigator) assign it",
                       "Individual subjects",
                       "Show both arms are practically equivalent (equivalence)",
                       "Proportion"))
  expect_true(isTRUE(res_prop$node$terminal))
  expect_equal(res_prop$node$catalog_key, "tost_proportions")
  expect_true(isTRUE(catalog_entry(res_prop$node$catalog_key)$built))
})

test_that("non-inferiority, continuous outcome -> means; proportion outcome -> proportions", {
  res_cont <- .walk(c("Compare groups / test an association or hypothesis",
                       "I (the investigator) assign it",
                       "Individual subjects",
                       "Show that it is not unacceptably worse (non-inferiority)",
                       "Continuous (means)"))
  expect_equal(res_cont$node$catalog_key, "noninferiority_means")

  res_prop <- .walk(c("Compare groups / test an association or hypothesis",
                       "I (the investigator) assign it",
                       "Individual subjects",
                       "Show that it is not unacceptably worse (non-inferiority)",
                       "Proportion"))
  expect_equal(res_prop$node$catalog_key, "noninferiority_proportions")
  expect_true(isTRUE(catalog_entry(res_prop$node$catalog_key)$built))
})

test_that("estimation -> single mean precision and incidence rate precision now route to built modules", {
  res_mean <- .walk(c("Estimate a parameter with precision (prevalence, mean, rate...)",
                      "A mean"))
  expect_equal(res_mean$node$catalog_key, "means_single_precision")
  expect_true(isTRUE(catalog_entry(res_mean$node$catalog_key)$built))

  res_rate <- .walk(c("Estimate a parameter with precision (prevalence, mean, rate...)",
                      "An incidence rate"))
  expect_equal(res_rate$node$catalog_key, "incidence_rate_precision")
  expect_true(isTRUE(catalog_entry(res_rate$node$catalog_key)$built))
})

test_that("qualitative branch asks the approach; every approach is a guidance terminal pointing at the guidance module", {
  q <- "Explore experiences or meanings (qualitative)"
  expect_equal(.walk(q)$node$id, "qual_approach")
  for (o in design_nodes$qual_approach$options) {
    res <- .walk(c(q, o$label))
    expect_true(isTRUE(res$node$terminal), info = o$label)
    expect_true(isTRUE(res$node$guidance), info = o$label)
    expect_equal(res$node$catalog_key, "qualitative_guidance", info = o$label)
  }
})

# --- Branches merged from the owner's routing material (docs/find_routing/, FIND-16/17) ---

test_that("reviews: pooling goes to the meta-analysis calculators, the other reviews are guidance with no sample size", {
  r <- "Review published studies (systematic or scoping review, umbrella review, qualitative evidence synthesis)"
  opts <- vapply(design_nodes$review_type$options, function(o) o$label, "")
  expect_equal(.walk(c(r, opts[1]))$node$id, "meta_type")
  expect_equal(.walk(c(r, opts[4]))$node$id, "term_nma")
  for (i in c(2, 3, 5, 6)) {
    res <- .walk(c(r, opts[i]))
    expect_true(isTRUE(res$node$guidance) && is.null(res$node$catalog_key), info = opts[i])
    expect_match(res$node$design, "no sample size")
  }
})

test_that("mixed methods: each sequence is guidance that names the two samples", {
  m <- "Combine a qualitative and a quantitative part (mixed methods)"
  for (o in design_nodes$mm_sequence$options) {
    res <- .walk(c(m, o$label))
    expect_true(isTRUE(res$node$guidance), info = o$label)
    expect_match(res$node$note, "quantitative|trial", info = o$label)
  }
})

test_that("case report and case series are guidance with nothing to calculate", {
  for (o in design_nodes$case_desc$options) {
    res <- .walk(c("Describe one patient or a short series of patients (case report, case series)", o$label))
    expect_true(isTRUE(res$node$guidance) && is.null(res$node$catalog_key))
    expect_match(res$node$note, "nothing to calculate")
  }
})

test_that("who assigned it: the team without randomisation, or a programme / policy, both reach the quasi-experimental designs", {
  cmp <- "Compare groups / test an association or hypothesis"
  team <- design_nodes$allocation$options[[3]]$label
  other <- design_nodes$allocation$options[[4]]$label
  expect_equal(.walk(c(cmp, team))$flags$assigned, "team")
  expect_equal(.walk(c(cmp, other))$flags$assigned, "other")
  q <- vapply(design_nodes$quasi_type$options, function(o) o$label, "")
  # interrupted time series: built 14 Nov 2026 (OBS-12); one question on the kind of change decides between its two designs
  expect_equal(.walk(c(cmp, other, q[1]))$node$id, "its_effect")
  expect_equal(.walk(c(cmp, other, q[1], design_nodes$its_effect$options[[1]]$label))$node$catalog_key, "its_level")
  expect_equal(.walk(c(cmp, other, q[1], design_nodes$its_effect$options[[2]]$label))$node$catalog_key, "its_slope")
  expect_equal(.walk(c(cmp, other, q[2]))$node$id, "term_did")
  expect_equal(design_nodes$term_did$catalog_key, "did_repeated")   # built 17 Nov 2026 (OBS-13)
  expect_equal(.walk(c(cmp, team, q[3]))$node$id, "rdd_unit")   # built 10 Dec 2026 (OBS-14)
  ru <- vapply(design_nodes$rdd_unit$options, function(o) o$label, "")
  expect_equal(.walk(c(cmp, team, q[3], ru[1]))$node$catalog_key, "rdd_individual")
  expect_equal(.walk(c(cmp, team, q[3], ru[2]))$node$catalog_key, "rdd_cluster")
  pp <- vapply(design_nodes$prepost_outcome$options, function(o) o$label, "")
  expect_equal(.walk(c(cmp, team, q[4], pp[1]))$node$catalog_key, "means_two_dep")
  expect_equal(.walk(c(cmp, team, q[4], pp[2]))$node$catalog_key, "proportion_two_dep")
})

test_that("ecological designs ask snapshot or trend, both carry the ecological fallacy; Mendelian randomisation is an open item", {
  obs <- c("Compare groups / test an association or hypothesis", "I only observe what happened naturally")
  eco <- design_nodes$selection_basis$options[[8]]$label
  expect_match(design_nodes$eco_time$help, "ecological fallacy")
  for (o in design_nodes$eco_time$options) {
    res <- .walk(c(obs, eco, o$label))
    expect_equal(res$node$catalog_key, "ecological_guidance")
  }
  # Mendelian randomisation: built 14 Nov 2026 (OBS-15); one question on the outcome decides between its two designs
  mr <- design_nodes$selection_basis$options[[11]]$label
  expect_equal(.walk(c(obs, mr))$node$id, "mr_outcome")
  expect_equal(.walk(c(obs, mr, design_nodes$mr_outcome$options[[1]]$label))$node$catalog_key, "mendelian_continuous")
  expect_equal(.walk(c(obs, mr, design_nodes$mr_outcome$options[[2]]$label))$node$catalog_key, "mendelian_binary")
})

test_that("diagnostic -> PPV/NPV now routes to a built module", {
  res <- .walk(c("Assess the accuracy of a diagnostic test",
                 "Predictive values (PPV/NPV)"))
  expect_equal(res$node$catalog_key, "diagnostic_ppv_npv")
  expect_true(isTRUE(catalog_entry(res$node$catalog_key)$built))
})

test_that("comparison, count/rate outcome -> comparison of two incidence rates, now built", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I (the investigator) assign it",
                 "Individual subjects",
                 "Show one arm is better (superiority)",
                 "Count / rate (e.g. episodes per person-time)",
                 "Two groups' incidence rates (Poisson)"))
  expect_equal(res$node$catalog_key, "rate_comparison")
  expect_true(isTRUE(catalog_entry(res$node$catalog_key)$built))
})

test_that("paired binary outcome -> McNemar (paired proportions), now built", {
  res <- .walk(c("Compare groups / test an association or hypothesis",
                 "I (the investigator) assign it",
                 "Individual subjects",
                 "Show one arm is better (superiority)",
                 "Binary (e.g. cured/not, positive/negative)",
                 "2 groups",
                 "Paired / dependent (before-after, matched pairs)"))
  expect_equal(res$node$catalog_key, "proportion_two_dep")
  expect_equal(catalog_entry(res$node$catalog_key)$design_value, "mcnemar")
})

test_that("3+ groups branches by question and outcome type", {
  base <- c("Compare groups / test an association or hypothesis",
            "I (the investigator) assign it",
            "Individual subjects",
            "Show one arm is better (superiority)")
  trend_cont <- .walk(c(base, "Continuous (e.g. BP, Hb, BMI, a score)", "Mean and standard deviation (roughly symmetric)", "3 or more groups",
                        "Is there a trend across ordered groups? (dose-response)"))
  expect_equal(trend_cont$node$catalog_key(trend_cont$flags), "means_planned_contrast")
  trend_bin <- .walk(c(base, "Binary (e.g. cured/not, positive/negative)", "3 or more groups",
                       "Is there a trend across ordered groups? (dose-response)"))
  expect_equal(trend_bin$node$catalog_key(trend_bin$flags), "chisq_cochran_armitage")
  ctrl <- .walk(c(base, "Continuous (e.g. BP, Hb, BMI, a score)", "Mean and standard deviation (roughly symmetric)", "3 or more groups",
                  "Does each group differ from one common control?"))
  expect_equal(ctrl$node$catalog_key(ctrl$flags), "multiplicity_dunnett")
  ctrl_bin <- .walk(c(base, "Binary (e.g. cured/not, positive/negative)", "3 or more groups", "Does each group differ from one common control?"))
  expect_equal(ctrl_bin$node$catalog_key(ctrl_bin$flags), "multiplicity_dunnett_prop")
})

test_that("prediction branch routes development and validation to the Prediction Model module", {
  res <- .walk(c("Build or validate a prediction/prognostic model",
                 "Develop a model -- binary outcome (logistic)"))
  expect_equal(res$node$catalog_key, "prediction_binary")
  paused <- .walk(c("Build or validate a prediction/prognostic model",
                    "Externally validate an existing model -- time-to-event outcome"))
  expect_null(paused$node$catalog_key)
  expect_match(paused$node$would_use, "paused")
})

test_that("browse-by-test branch reaches a family's calculators", {
  res <- .walk(c("I already know which statistical test I will use -- browse by test family",
                 "Nonparametric Tests",
                 catalog_entry("kruskal_wallis")$label))
  expect_true(isTRUE(res$node$terminal))
  expect_equal(res$node$catalog_key, "kruskal_wallis")
})

test_that("every built catalog entry is reachable from the wizard root", {
  built <- vapply(Filter(function(e) isTRUE(e$built), calculator_catalog), `[[`, character(1), "key")
  expect_equal(setdiff(built, design_reachable_keys()), character(0))
})

test_that("every node is reachable from root (no orphaned questions or terminals)", {
  reached <- attr(design_reachable_keys(), "nodes_reached")
  expect_equal(setdiff(names(design_nodes), reached), character(0))
})

test_that("every not-built terminal is an open item of docs/CHECKLIST.md", {
  root <- file.path("..", "..")
  skip_if_not(file.exists(file.path(root, "docs", "CHECKLIST.md")) && file.exists(file.path(root, "tools", "docs", "build_pending.R")),
              "docs/ are not part of the installed package")
  env <- new.env()
  sys.source(file.path(root, "tools", "docs", "build_pending.R"), envir = env)
  items <- env$checklist_items(readLines(file.path(root, "docs", "CHECKLIST.md"), warn = FALSE, encoding = "UTF-8"))
  open_text <- vapply(Filter(function(it) it$open, items), env$item_text, character(1))
  # One distinctive phrase per open terminal; update both together (and tick the item when the terminal gets a calculator).
  tracked <- c(term_mrmc = "MRMC",
               term_deming = "Deming / Passing-Bablok", term_pred_extval_tte = "time-to-event (Riley et al. 2022)",
               term_pred_updating = "Model updating",
               term_platform = "Platform / basket",
               term_psm = "Propensity-score",
               term_gwas = "GWAS",
               term_gxe = "environment interaction")
  open_terms <- names(Filter(function(n) isTRUE(n$terminal) && is.null(n$catalog_key) && !isTRUE(n$guidance), design_nodes))
  expect_setequal(open_terms, names(tracked))
  for (id in names(tracked)) {
    expect_true(any(grepl(tracked[[id]], open_text, fixed = TRUE)), info = paste(id, "->", tracked[[id]]))
  }
})

test_that("every complete click path through the wizard ends on a terminal with a valid catalog entry, in at most 10 questions", {
  bad <- character(); n_paths <- 0; deepest <- 0
  walk <- function(id, flags, depth, seen) {
    n <- design_nodes[[id]]
    if (is.null(n)) { bad <<- c(bad, paste("missing node", id)); return(invisible()) }
    if (isTRUE(n$terminal)) {
      n_paths <<- n_paths + 1; deepest <<- max(deepest, depth)
      k <- .resolve(n$catalog_key, flags)
      if (is.character(k) && is.null(catalog_entry(k))) bad <<- c(bad, paste("no catalog entry for", id, k))
      return(invisible())
    }
    if (id %in% seen) { bad <<- c(bad, paste("cycle at", id)); return(invisible()) }
    if (length(n$options) == 0) { bad <<- c(bad, paste("question without options:", id)); return(invisible()) }
    for (o in n$options) {
      f <- flags
      if (!is.null(o$set)) for (nm in names(o$set)) f[[nm]] <- o$set[[nm]]
      walk(.resolve(o$next_id, f), f, depth + 1, c(seen, id))
    }
  }
  walk("root", list(), 0, character())
  expect_equal(bad, character(0))
  expect_gt(n_paths, 500)
  expect_lte(deepest, 10)
})

test_that("a continuous outcome summarised by median and IQR reaches the same paired / unpaired calculators, with the rank-based alternative", {
  base <- c("Compare groups / test an association or hypothesis", "I (the investigator) assign it", "Individual subjects",
            "Show one arm is better (superiority)", "Continuous (e.g. BP, Hb, BMI, a score)",
            "Median and interquartile range (skewed)", "2 groups")
  unpaired <- .walk(c(base, "Independent", "No -- equal group sizes and similar variances (t-test)"))
  expect_equal(.key(unpaired), "means_two_indep")
  expect_equal(unpaired$flags$summary, "median")
  expect_equal(.rank_alternative(.key(unpaired)), "wilcoxon_rank_sum")
  paired <- .walk(c(base, "Paired / dependent (before-after, matched pairs)"))
  expect_equal(.key(paired), "means_two_dep")
  expect_equal(.rank_alternative(.key(paired)), "wilcoxon_signed_rank")
  cohort <- .walk(c("Compare groups / test an association or hypothesis", "I only observe what happened naturally",
                    "Their exposure status (outcome measured/ascertained later)",
                    "A measurement compared between exposed and unexposed (a difference in means, e.g. blood pressure, hemoglobin)",
                    "Median and interquartile range (skewed)", "No -- equal group sizes and similar variances (t-test)"))
  expect_equal(.key(cohort), "means_two_indep")
  cc <- .walk(c("Compare groups / test an association or hypothesis", "I only observe what happened naturally",
                "Their outcome/disease status (exposure ascertained backwards)",
                "A measurement compared between cases and controls (a difference in mean levels, e.g. serum lead, vitamin D)",
                "Median and interquartile range (skewed)", "Yes -- individually matched, one control per case (analyzed as paired differences)"))
  expect_equal(.key(cc), "means_two_dep")
  # the free-text parser answers the new question from the words used
  expect_equal(walk_free_text("Cohort study, difference in median length of stay (IQR) between exposed and unexposed")$flags$summary, "median")
})

test_that("the phase I dose-finding branch leads to its three designs", {
  n <- design_nodes[["dose_finding_kind"]]
  ends <- vapply(n$options, function(o) design_nodes[[o$next_id]]$catalog_key, "")
  expect_equal(ends, c("dose_finding_n", "dose_finding_crm", "dose_finding_3plus3"))
  expect_true(all(ends %in% vapply(calculator_catalog, function(e) e$key, "")))
  expect_true(all(vapply(n$options, function(o) identical(design_nodes[[o$next_id]]$card, "dose_finding"), NA)))
})
