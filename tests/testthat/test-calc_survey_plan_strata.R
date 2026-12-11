test_that("Each stratum's plan is calc_survey_plan_size() with its own value (and size)", {
  r <- calc_survey_plan_strata(c("Urban", "Rural"), values = c(0.25, 0.35), sizes = c(48000, 152000), d = 0.05, m = 15, icc = 0.05,
                               nonresponse = 0.1)
  tb <- attr(r, "strata")
  for (h in 1:2) {
    one <- calc_survey_plan_size(p = tb$value[h], d = 0.05, m = 15, icc = 0.05, nonresponse = 0.1)
    expect_equal(tb$clusters[h], one$clusters); expect_equal(tb$n_analyzed[h], one$n_analyzed)
    expect_equal(tb$n_select[h], one$n_select); expect_equal(tb$d_achieved[h], one$d_achieved)
  }
  expect_equal(tb$clusters, c(33, 40))
  expect_equal(c(r$clusters, r$n_analyzed, r$n_select), c(73, 1095, 1241))
  expect_equal(tb$weight, c(0.24, 0.76))
  expect_equal(r$combined_value, 0.24 * 0.25 + 0.76 * 0.35)
  expect_equal(r$d_combined, sqrt(sum(tb$weight^2 * tb$d_achieved^2)))
  expect_lt(r$d_combined, min(tb$d_achieved))
  # with the finite population correction, each stratum uses its own size
  f <- calc_survey_plan_strata(c("A", "B"), c(0.3, 0.3), c(800, 1e6), fpc = TRUE, d = 0.05, m = 10, icc = 0.02)
  tf <- attr(f, "strata")
  expect_equal(tf$n_required[1], calc_survey_plan_size(p = 0.3, d = 0.05, m = 10, icc = 0.02, N = 800)$n_required)
  expect_lt(tf$n_required[1], tf$n_required[2])
})

test_that("The combined precision agrees with simulation", {
  # recorded, 20,000 simulated surveys (seed 1): no clustering 0.04019; beta-binomial clusters, ICC 0.1 (seed 2): 0.04917
  a <- calc_survey_plan_strata(c("A", "B", "C"), c(0.2, 0.4, 0.6), c(1e5, 3e5, 6e5), d = 0.06, m = 10, icc = 0)
  expect_equal(a$d_combined, 0.04019, tolerance = 0.01)
  b <- calc_survey_plan_strata(c("A", "B"), c(0.3, 0.5), c(2e5, 2e5), d = 0.07, m = 10, icc = 0.1)
  expect_equal(b$d_combined, 0.04917, tolerance = 0.01)
  # a quick live check without clustering
  tb <- attr(a, "strata")
  est <- .rand_with_seed(3, replicate(4000, sum(tb$weight * stats::rbinom(3, tb$n_analyzed, tb$value) / tb$n_analyzed)))
  expect_equal(stats::qnorm(0.975) * stats::sd(est), a$d_combined, tolerance = 0.05)
})

test_that("A mean, households and the methods sentences", {
  r <- calc_survey_plan_strata(c("North", "South", "East"), values = c(11.8, 11.2, 12.1), sizes = c(1, 2, 1), indicator = "mean", sd = 1.6,
                               d = 0.2, m = 12, deff = 1.8, deff_m = 20, per_household = "all", eligible_per_household = 1.2)
  tb <- attr(r, "strata")
  expect_equal(tb$clusters, rep(calc_survey_plan_size(indicator = "mean", mean = 11.8, sd = 1.6, d = 0.2, m = 12, deff = 1.8, deff_m = 20)$clusters, 3))
  expect_equal(r$combined_value, (11.8 + 2 * 11.2 + 12.1) / 4)
  expect_true("households_per_cluster" %in% names(tb))
  sz <- calc_survey_plan_size(indicator = "mean", mean = 11.8, sd = 1.6, d = 0.2, m = 12, deff = 1.8, deff_m = 20)
  txt <- survey_plan_methods_text(sz, strata = r)
  expect_match(txt, "stratified by North, South, East \\(3 strata\\)")
  expect_match(txt, "weighting the strata by their population shares \\(North 25%, South 50%, East 25%\\)")
  expect_no_match(txt, "would be needed by simple random")
})

test_that("Bad strata are refused with a plain message", {
  expect_error(calc_survey_plan_strata("A", 0.3, 100, d = 0.05, m = 10, icc = 0.05), "2 to 30 strata")
  expect_error(calc_survey_plan_strata(c("A", "A"), c(0.3, 0.3), c(1, 1), d = 0.05, m = 10, icc = 0.05), "distinct name")
  expect_error(calc_survey_plan_strata(c("A", "B"), c(0.3, 0.3), c(1, 0), d = 0.05, m = 10, icc = 0.05), "population size")
  expect_error(calc_survey_plan_strata(c("A", "B"), c(0.3, 1.2), c(1, 1), d = 0.05, m = 10, icc = 0.05), "Stratum B")
  expect_equal(.splan_parse_strata("Urban, 25, 48000\nRural; 35%; 152000")$values, c(0.25, 0.35))
  expect_equal(.splan_parse_strata("Urban, 25, 48 000\nRural, 35, 152000")$sizes, c(48000, 152000))
  expect_equal(.splan_parse_strata("A, 11.8, 10\nB, 12, 20", "mean")$values, c(11.8, 12))
  expect_error(.splan_parse_strata("Urban, 25, 48000"), "at least two strata")
  expect_error(.splan_parse_strata("Urban, 25\nRural, 35"), "Line 1 needs")
  expect_error(.splan_parse_strata("Urban, 125, 4\nRural, 35, 5"), "between 0 and 100")
})
