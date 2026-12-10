# WB-12: survey estimates with their design-based standard error, and two-stage selection.

.est_data <- function() {
  d <- data.frame(v = rep(1:12, each = 8), st = rep(c("n", "s"), each = 48))
  d$y <- c(1L, 1L, 1L, 1L, 0L, 1L, 1L, 1L, 1L, 1L, 0L, 1L, 0L, 1L, 1L, 1L, 0L, 0L, 0L, 1L, 1L, 0L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
           1L, 1L, 1L, 1L, 1L, 0L, 1L, 1L, 1L, 0L, 1L, 1L, 0L, 1L, 0L, 1L, 0L, 1L, 1L, 1L, 0L, 0L, 1L, 1L, 0L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
           1L, 1L, 1L, 1L, 1L, 1L, 0L, 1L, 1L, 1L, 1L, 0L, 1L, 1L, 1L, 1L, 0L, 1L, 1L, 1L, 1L, 0L, 1L, 0L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L)
  d$x <- c(75, 50.6, 57.9, 51.3, 43.6, 52.9, 33, 65.7, 53.5, 73.7, 56.8, 44.9, 58.1, 42.7, 39.5, 54.9, 48.6, 53, 53.7, 47.1, 47.3, 51.6,
           64.8, 37.8, 59.9, 57.3, 64.6, 51, 57.7, 56.7, 48.6, 66.1, 66.6, 62, 70.9, 60.6, 42.2, 49.3, 42.8, 50.3, 49.8, 56.4, 46.9, 57.6,
           49.5, 73.7, 63.2, 65.1, 60.8, 73.8, 50.6, 52.4, 71.3, 50.5, 54.9, 53.1, 54.8, 55.2, 62.9, 56.2, 52.9, 71.4, 55.9, 56.2, 58, 66.1,
           58.3, 58.6, 52.2, 55.8, 59.6, 53.1, 65.3, 44.8, 63.1, 44.6, 57, 54.7, 53.5, 59.4, 41.9, 72.8, 44.4, 56.4, 49.8, 53.5, 81.9, 61.2,
           49.1, 45.6, 66.5, 61.8, 58.8, 52.7, 47.1, 51.2)
  d$w <- c(45.5, 43.5, 36.3, 39.9, 33.3, 37.7, 47.5, 42, 42.6, 37, 38.5, 47.9, 45.7, 47.3, 45, 44.5, 36.3, 44.2, 47.8, 36.7, 38.4, 45,
           33.2, 37.8, 39.1, 34.5, 41.3, 47.5, 47.8, 34.8, 40.7, 38.1, 42.8, 36.3, 39.5, 34.7, 37.9, 43.6, 39.8, 33, 44.6, 38.7, 47.7, 36.5,
           45.6, 33.3, 46.2, 39.6, 46.4, 51.3, 62.4, 50.1, 56.9, 62.4, 45.6, 59.5, 59.4, 54.2, 53.6, 56.4, 64.4, 49.1, 48.9, 53.2, 51.3, 63,
           47.9, 54.9, 53.5, 56.4, 58.4, 65.5, 49.1, 49.3, 61.5, 62.3, 46.5, 65.2, 47.2, 47.2, 64.4, 55.2, 47.4, 51.7, 58.5, 50.9, 51.7, 47.3,
           58.5, 48.1, 65, 63.8, 64.8, 59.9, 52.1, 61.2)
  d
}

test_that("a stratified cluster mean and proportion equal survey::svymean() and svyciprop(method = 'logit') (recorded, survey 4.5)", {
  d <- .est_data()
  m <- calc_survey_estimate(d$x, d$w, d$st, d$v)
  expect_equal(c(m$estimate, m$se, m$lower, m$upper, m$design_effect),
               c(55.814080291496, 0.600601165888, 54.475857499233, 57.152303083759, 0.434431408857), tolerance = 1e-10)
  expect_equal(m$df, 10); expect_equal(m$n_psu, 12); expect_equal(m$n_strata, 2)
  p <- calc_survey_estimate(d$y, d$w, d$st, d$v, type = "proportion")
  expect_equal(c(p$estimate, p$se, p$lower, p$upper), c(0.7994881471360, 0.0521680860802, 0.6588116631315, 0.8916970083887), tolerance = 1e-10)
  f <- calc_survey_estimate(d$x, d$w, d$st, d$v, fpc = c(n = 10, s = 9))
  expect_equal(f$se, 0.368462382914, tolerance = 1e-10)
  skip_if_not_installed("survey")
  des <- survey::svydesign(ids = ~v, strata = ~st, weights = ~w, data = d)
  sm <- survey::svymean(~x, des, deff = "replace")
  expect_equal(c(m$estimate, m$se, m$design_effect), unname(c(coef(sm), survey::SE(sm), survey::deff(sm))), tolerance = 1e-10)
  expect_equal(c(m$lower, m$upper), unname(confint(sm, df = survey::degf(des))[1, ]), tolerance = 1e-10)
  sp <- survey::svyciprop(~y, des, method = "logit")
  expect_equal(c(p$lower, p$upper), unname(attr(sp, "ci")), tolerance = 1e-10)
  d$N <- ifelse(d$st == "n", 10, 9)
  expect_equal(f$se, as.numeric(survey::SE(survey::svymean(~x, survey::svydesign(ids = ~v, strata = ~st, weights = ~w, fpc = ~N, data = d)))), tolerance = 1e-10)
  expect_equal(calc_survey_estimate(d$x, d$w)$se, as.numeric(survey::SE(survey::svymean(~x, survey::svydesign(ids = ~1, weights = ~w, data = d)))), tolerance = 1e-10)
  expect_equal(calc_survey_estimate(d$x, d$w, cluster = d$v)$se, as.numeric(survey::SE(survey::svymean(~x, survey::svydesign(ids = ~v, weights = ~w, data = d)))), tolerance = 1e-10)
})

test_that("without a design the estimate is the sample mean with its usual standard error and t interval", {
  y <- c(3, 5, 4, 8, 6, 7, 2, 5)
  r <- calc_survey_estimate(y)
  expect_equal(r$estimate, mean(y)); expect_equal(r$se, sd(y) / sqrt(8)); expect_equal(r$design_effect, 1)
  expect_equal(c(r$lower, r$upper), t.test(y)$conf.int[1:2], tolerance = 1e-12)
  expect_equal(r$design_effect_weighting, 1)
  # with equal weights in one stratum and clusters of equal size, the design effect is that of the cluster means
  q <- calc_survey_estimate(c(1, 1, 0, 0, 1, 0, 1, 1), cluster = rep(1:4, each = 2), type = "proportion")
  expect_equal(q$estimate, 0.625); expect_equal(q$df, 3)
})

test_that("the survey estimate checks its inputs", {
  expect_error(calc_survey_estimate(c(1, 2, 3), type = "proportion"), "0 or 1")
  expect_error(calc_survey_estimate(1:6, strata = rep(c("a", "b"), each = 3), cluster = c(1, 1, 2, 3, 3, 3)), "single cluster")
  expect_error(calc_survey_estimate(1:4, weights = c(1, 1, 0, 1)), "positive weight")
  expect_error(calc_survey_estimate(1:4, cluster = c(1, 1, 2, 2), fpc = 1), "more sampled clusters")
  expect_error(calc_survey_estimate(1:4, strata = c("a", "a", "b", "b"), fpc = c(a = 10)), "every stratum")
})

test_that("two-stage selection: PPS clusters, then a simple random sample of listed units in each", {
  sz <- c(120, 340, 80, 560, 210, 150, 300, 95)
  r <- calc_survey_select_two_stage(sz, 3, 5, seed = 1); u <- attr(r, "units")
  expect_equal(r$total_sample, 15); expect_true(r$self_weighting)
  expect_equal(r$max_weight, sum(sz) / 15); expect_equal(r$ht_total_units, sum(sz))
  expect_true(all(tapply(u$unit_number, u$cluster, function(x) !anyDuplicated(x))))
  expect_true(all(u$unit_number >= 1 & u$unit_number <= u$listed_units))
  # the first stage is the PPS selection with the same seed, whatever m is
  expect_equal(unique(u$cluster), attr(calc_survey_select_pps(sz, 3, seed = 1), "selection")$unit)
  expect_equal(unique(attr(calc_survey_select_two_stage(sz, 3, 9, seed = 1), "units")$cluster), unique(u$cluster))
  # listed counts different from the sizes: weights x-dependent, still unbiased for the listed total over repeated samples
  listed <- c(100, 360, 80, 500, 230, 150, 320, 90)
  l2 <- calc_survey_select_two_stage(sz, 3, 5, seed = 1, listed = listed)
  expect_false(l2$self_weighting)
  ht <- vapply(1:3000, function(s) calc_survey_select_two_stage(sz, 3, 5, seed = s, listed = listed)$ht_total_units, 1)
  expect_equal(mean(ht), sum(listed), tolerance = 0.01)
  # a cluster with fewer listed units than m is taken whole
  small <- calc_survey_select_two_stage(c(50, 60, 70), 3, 5, seed = 2, listed = c(3, 60, 70))
  expect_equal(sum(attr(small, "units")$listed_units == 3), 3)
  # every unit of a cluster is equally likely
  hits <- unlist(lapply(1:2000, function(s) { x <- attr(calc_survey_select_two_stage(c(10, 10), 1, 2, seed = s), "units"); paste(x$cluster, x$unit_number) }))
  expect_lt(max(abs(table(hits) / 2000 - 0.1)), 0.02)
  set.seed(3); x <- runif(2); set.seed(3); invisible(calc_survey_select_two_stage(sz, 3, 5, seed = 9)); expect_identical(runif(2), x)
  expect_error(calc_survey_select_two_stage(sz, 3, 0, seed = 1), "per cluster")
  expect_true(grepl("two-stage sample", survey_selection_methods_text(r)))
})
