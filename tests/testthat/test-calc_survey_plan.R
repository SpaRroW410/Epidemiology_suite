cl <- function(r) attr(r, "clusters")
villages <- c(1200, 300, 5000, 800, 950, 400, 2500, 60, 700, 1500, 880, 1750)

test_that("plan size: WHO EPI coverage survey (p = 0.5, d = 0.1, DEFF 2, 7 per cluster) by hand", {
  r <- calc_survey_plan_size(p = 0.5, d = 0.1, m = 7, deff = 2)
  n0 <- qnorm(0.975)^2 * 0.25 / 0.01                                  # 96.04
  expect_equal(r$n_srs_exact, n0); expect_equal(r$n_srs, 97)
  expect_equal(r$n_deff, 2 * n0); expect_equal(r$n_required, 193)   # 192.08 up
  expect_equal(r$clusters, 28); expect_equal(r$n_analyzed, 196)      # the EPI rounds to 30 x 7 = 210 by convention
  expect_equal(r$deff_route, "assumed"); expect_true(is.na(r$icc))
  expect_true(any(grepl("assumed", r$notes)))
  expect_equal(r$d_achieved, qnorm(0.975) * sqrt(0.25 * 2 / 196))
  expect_lt(r$d_achieved, 0.1)
})

test_that("plan size agrees with epiR (calc_cluster_survey_binary) and calc_cluster_deff", {
  for (cfg in list(c(p = 0.3, d = 0.05, m = 15, icc = 0.05), c(p = 0.12, d = 0.03, m = 20, icc = 0.02),
                   c(p = 0.6, d = 0.07, m = 10, icc = 0.1))) {
    r <- calc_survey_plan_size(p = cfg[["p"]], d = cfg[["d"]], m = cfg[["m"]], icc = cfg[["icc"]])
    o <- calc_cluster_survey_binary(b = cfg[["m"]], p = cfg[["p"]], epsilon = cfg[["d"]], error = "absolute", rho = cfg[["icc"]])
    expect_equal(r$deff, o$deff)
    expect_equal(r$clusters, o$n_psu)
    expect_equal(r$n_required, ceiling(r$n_srs_exact * r$deff))
    dd <- calc_cluster_deff(n_base = r$n_srs, icc = cfg[["icc"]], cluster_size = cfg[["m"]])
    expect_equal(r$deff, dd$deff)
  }
  # relative precision gives the same plan as the equivalent absolute one
  a <- calc_survey_plan_size(p = 0.2, d = 0.04, m = 12, icc = 0.03)
  b <- calc_survey_plan_size(p = 0.2, d = 0.2, error = "relative", m = 12, icc = 0.03)
  expect_equal(a$clusters, b$clusters); expect_equal(a$n_required, b$n_required)
})

test_that("plan size: unequal cluster takes (CV) follow the Kish formula of calc_cluster_deff_variable", {
  r <- calc_survey_plan_size(p = 0.4, d = 0.05, m = 20, icc = 0.05, cv = 0.5)
  expect_equal(r$deff, 1 + ((0.5^2 + 1) * 20 - 1) * 0.05)          # 2.2, the worked example of content_cluster.R
  v <- calc_cluster_deff_variable(n_base = 100, icc = 0.05, cluster_size = 20, cv = 0.5)
  expect_equal(r$deff, v$deff)
})

test_that("plan size: the ICC from a reference survey's design effect, recalculated for this take", {
  r <- calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, deff = 1.7, deff_m = 10)
  expect_equal(r$icc, 0.7 / 9); expect_equal(r$deff, 1 + 14 * 0.7 / 9); expect_equal(r$deff_route, "reference")
  expect_false(any(grepl("assumed", r$notes)))
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, deff = 12, deff_m = 3), "ICC of 1")
})

test_that("plan size: finite population correction, non-response, means, and its inverse", {
  r <- calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, N = 12000, nonresponse = 0.1)
  nd <- r$n_srs_exact * r$deff
  expect_equal(r$n_required, ceiling(nd / (1 + (nd - 1) / 12000)))
  expect_equal(r$per_cluster, ceiling(15 / 0.9)); expect_equal(r$n_select, r$clusters * r$per_cluster)
  # the achieved precision inverts the FPC: plugging it back in gives the analyzed number
  n_eq <- qnorm(0.975)^2 * 0.21 * r$deff / r$d_achieved^2
  expect_equal(n_eq / (1 + (n_eq - 1) / 12000), r$n_analyzed)
  expect_lte(r$d_achieved, 0.05 + 1e-12)
  # a mean: n0 = z^2 sd^2 / d^2, as calc_means_single_precision
  m <- calc_survey_plan_size(indicator = "mean", mean = 12, sd = 1.5, d = 0.2, m = 10, icc = 0.04)
  ref <- calc_means_single_precision(mean = 12, sd = 1.5, epsilon = 0.2, error = "absolute")
  expect_equal(m$n_srs, ref$n)
  expect_equal(m$n_required, ceiling(m$n_srs_exact * (1 + 9 * 0.04)))
  # few clusters are flagged
  few <- calc_survey_plan_size(p = 0.5, d = 0.1, m = 30, icc = 0.01)
  expect_lt(few$clusters, 20); expect_true(any(grepl("clusters", few$notes)))
})

test_that("plan size: households to visit", {
  r <- calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, nonresponse = 0.1,
                             per_household = "all", eligible_per_household = 1.2, household_nonresponse = 0.05)
  expect_equal(r$households_per_cluster, ceiling(ceiling(15 / 0.9) / 1.2 / 0.95))
  o <- calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, per_household = "one", households_with_eligible = 0.6)
  expect_equal(o$households_per_cluster, ceiling(15 / 0.6))
  expect_null(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05)$households_per_cluster)
})

test_that("plan size: input errors", {
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15), "ICC")
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, deff = 2), "not both")
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 0, icc = 0.05), "whole number")
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 7.5, icc = 0.05), "whole number")
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, deff = 0.8), "at least 1")
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, N = 50), "whole population")
  expect_error(calc_survey_plan_size(d = 0.05, m = 15, icc = 0.05), "proportion")
  expect_error(calc_survey_plan_size(p = 0.3, d = 0.05, m = 15, icc = 0.05, per_household = "all"), "eligible")
})

test_that("plan clusters: PPS with an equal take is self-weighting (person probability k m / M)", {
  sizes <- c(400, 650, 900, 300, 1200, 800, 500, 700, 1000, 550)
  r <- calc_survey_plan_clusters(sizes, n_clusters = 4, m = 10, seed = 11)
  t <- cl(r)
  expect_equal(nrow(t), 4); expect_true(r$self_weighting); expect_true(r$probability_sample)
  expect_equal(t$person_probability, rep(4 * 10 / sum(sizes), 4))
  expect_equal(t$design_weight, rep(sum(sizes) / 40, 4))
  expect_equal(sum(t$size / t$cluster_probability), sum(sizes))          # Horvitz-Thompson total of the sizes
  expect_identical(t, cl(calc_survey_plan_clusters(sizes, n_clusters = 4, m = 10, seed = 11)))
  set.seed(1); a <- runif(2); set.seed(1); invisible(calc_survey_plan_clusters(sizes, n_clusters = 4, m = 10, seed = 11))
  expect_identical(runif(2), a)
})

test_that("plan clusters: certainty clusters, non-response and the methods text", {
  r <- calc_survey_plan_clusters(villages, labels = paste("Village", 1:12), n_clusters = 4, m = 10, seed = 2026, nonresponse = 0.1)
  t <- cl(r)
  expect_true("Village 3" %in% t$cluster[t$certainty])
  expect_false(r$self_weighting); expect_true(any(grepl("certainty", r$notes)))
  expect_equal(t$select, rep(12, 4)); expect_equal(r$n_select, 48); expect_equal(r$n_analyzed, 40)
  expect_equal(t$person_probability[t$certainty], 12 / 5000)
  size <- calc_survey_plan_size(p = 0.3, d = 0.05, m = 10, icc = 0.05, nonresponse = 0.1)
  txt <- survey_plan_methods_text(size, r, household_rule = "systematic", person_rule = "ymof")
  expect_match(txt, "probability proportional to size"); expect_match(txt, "seed 2026"); expect_match(txt, "youngest man")
  expect_match(txt, "Hagan and Collier 1983")
})

test_that("plan clusters: equal-probability selection, equal or proportional take", {
  e <- calc_survey_plan_clusters(villages, n_clusters = 4, m = 10, method = "srs", seed = 1)
  te <- cl(e)
  expect_equal(te$cluster_probability, rep(4 / 12, 4)); expect_equal(te$m, rep(10, 4))
  expect_equal(te$design_weight, te$size / 10 * 3)                  # weights follow cluster size
  expect_false(e$self_weighting); expect_true(any(grepl("design weights", e$notes)))
  p <- calc_survey_plan_clusters(villages, n_clusters = 4, m = 10, method = "systematic", allocation = "proportional", seed = 1)
  tp <- cl(p)
  expect_equal(sum(tp$m), 40); expect_true(p$self_weighting)
  expect_lt(max(tp$person_probability) / min(tp$person_probability), 1.2)  # equal up to rounding
  expect_equal(epidemiologysuite:::.splan_apportion(10, c(1, 1, 1)), c(4, 3, 3))
  expect_equal(epidemiologysuite:::.splan_apportion(5, c(100, 1, 1, 1)), c(2, 1, 1, 1))
})

test_that("plan clusters: manual selection is flagged as non-probability, with no weights", {
  r <- calc_survey_plan_clusters(villages, labels = paste("Village", 1:12), n_clusters = 2, m = 10, method = "manual",
                                 chosen = c("Village 5", "Village 2"))
  t <- cl(r)
  expect_equal(t$cluster, c("Village 2", "Village 5")); expect_true(all(is.na(t$design_weight)))
  expect_false(r$probability_sample); expect_true(any(grepl("not a\\s+probability sample", r$notes)))
  expect_equal(cl(calc_survey_plan_clusters(villages, n_clusters = 2, m = 10, method = "manual", chosen = c(5, 2)))$position, c(2, 5))
  expect_error(calc_survey_plan_clusters(villages, n_clusters = 2, m = 10, method = "manual", chosen = c(5, 13)), "in the list")
  expect_error(calc_survey_plan_clusters(villages, n_clusters = 2, m = 10, method = "manual"), "Choose")
})

test_that("plan clusters: households to visit and a systematic sample of them", {
  hh <- round(villages / 5)
  r <- calc_survey_plan_clusters(villages, n_clusters = 4, m = 10, seed = 2026, nonresponse = 0.1,
                                 per_household = "one", households_with_eligible = 0.8, households = hh)
  t <- cl(r)
  expect_equal(t$households_to_visit, rep(ceiling(12 / 0.8), 4))
  h <- attr(r, "households")
  for (i in seq_len(nrow(t))) {
    nums <- h$household[h$cluster == t$cluster[i]]
    expect_equal(length(nums), 15); expect_false(anyDuplicated(nums) > 0)
    expect_true(all(nums >= 1 & nums <= t$households[i]))
    expect_equal(nums, ceiling(t$household_start[i] + (0:14) * t$household_interval[i]))
  }
  expect_identical(h, attr(calc_survey_plan_clusters(villages, n_clusters = 4, m = 10, seed = 2026, nonresponse = 0.1,
                                                     per_household = "one", households_with_eligible = 0.8, households = hh), "households"))
  # a cluster with too few households: all are visited
  small <- calc_survey_plan_clusters(c(100, 120, 90), n_clusters = 3, m = 10, method = "srs", seed = 3,
                                     per_household = "all", eligible_per_household = 1, households = c(30, 8, 30))
  expect_equal(sort(attr(small, "households")$household[attr(small, "households")$cluster == "2"]), 1:8)
  expect_true(any(grepl("fewer households", small$notes)))
  expect_error(calc_survey_plan_clusters(villages, n_clusters = 4, m = 10, seed = 1, per_household = "one", households = 1:3), "households")
})

test_that("the within-household and household rules carry their how-to and sources", {
  for (r in survey_plan_person_rules) { expect_true(nzchar(r$label)); expect_true(nzchar(r$how)); expect_true(nzchar(r$methods)) }
  for (r in survey_plan_household_rules) { expect_true(nzchar(r$label)); expect_true(nzchar(r$how)); expect_true(nzchar(r$methods)) }
  expect_match(survey_plan_person_rules$kish$source, "10.1080/01621459.1949.10483314", fixed = TRUE)
  expect_match(survey_plan_person_rules$ymof$source, "10.1086/268811", fixed = TRUE)
  expect_match(survey_plan_person_rules$next_birthday$source, "10.1086/268785", fixed = TRUE)
})
