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

test_that("Every stratum's clusters in one step: each stratum is calc_survey_plan_clusters() on its own list with its own seed", {
  sizes <- c(1200, 300, 5000, 800, 950, 400, 2500, 60, 700, 1500, 880, 1750, 640, 920)
  hh <- round(sizes / 5)
  str <- rep(c("Urban", "Rural"), c(6, 8))
  lab <- paste("C", seq_along(sizes))
  r <- calc_survey_plan_clusters_strata(sizes, strata = str, n_clusters = c(Urban = 2, Rural = 3), labels = lab, m = 10, seed = 2026,
                                        nonresponse = 0.1, households = hh, per_household = "all", eligible_per_household = 2)
  u <- calc_survey_plan_clusters(sizes[1:6], labels = lab[1:6], n_clusters = 2, m = 10, seed = 2026, nonresponse = 0.1,
                                 households = hh[1:6], per_household = "all", eligible_per_household = 2)
  ru <- calc_survey_plan_clusters(sizes[7:14], labels = lab[7:14], n_clusters = 3, m = 10, seed = 2027, nonresponse = 0.1,
                                  households = hh[7:14], per_household = "all", eligible_per_household = 2)
  ct <- attr(r, "clusters")
  expect_equal(ct$cluster, c(attr(u, "clusters")$cluster, attr(ru, "clusters")$cluster))
  expect_equal(ct$design_weight, c(attr(u, "clusters")$design_weight, attr(ru, "clusters")$design_weight))
  expect_equal(ct$position, match(ct$cluster, lab))
  expect_equal(ct$stratum, rep(c("Urban", "Rural"), c(2, 3)))
  expect_equal(r$n_clusters, 5)
  expect_equal(r$n_select, u$n_select + ru$n_select)
  st <- attr(r, "strata")
  expect_equal(st$seed, c(2026, 2027))
  expect_equal(st$interval, c(u$interval, ru$interval))
  expect_equal(attr(r, "households")$household, c(attr(u, "households")$household, attr(ru, "households")$household))
  expect_equal(unique(attr(r, "households")$stratum), c("Urban", "Rural"))
  # the order of n_clusters is the order of the strata (and of the seeds)
  r2 <- calc_survey_plan_clusters_strata(sizes, strata = str, n_clusters = c(Rural = 3, Urban = 2), labels = lab, m = 10, seed = 2026)
  expect_equal(attr(r2, "strata")$stratum, c("Rural", "Urban"))
  expect_equal(attr(r2, "clusters")$cluster[1:3],
               attr(calc_survey_plan_clusters(sizes[7:14], labels = lab[7:14], n_clusters = 3, m = 10, seed = 2026), "clusters")$cluster)
  # proportional allocation with systematic selection: self-weighting within each stratum
  s3 <- calc_survey_plan_clusters_strata(sizes, strata = str, n_clusters = c(Urban = 3, Rural = 4), m = 10, method = "systematic",
                                         allocation = "proportional", seed = 1)
  expect_equal(s3$method, "systematic")
  expect_true(all(attr(s3, "strata")$self_weighting))
  expect_equal(s3$inputs$allocation, "proportional")
})

test_that("Every stratum at once: the methods paragraph and the list with [stratum] lines", {
  st <- calc_survey_plan_strata(c("Urban", "Rural"), c(0.25, 0.35), c(48000, 152000), indicator = "proportion", d = 0.05, m = 10,
                                icc = 0.05, nonresponse = 0.1)
  tb <- attr(st, "strata")
  sz <- round(800 + 4200 * ((1:120 * 37) %% 101) / 100, -1)
  r <- calc_survey_plan_clusters_strata(sz, strata = rep(c("Urban", "Rural"), each = 60), n_clusters = stats::setNames(tb$clusters, tb$stratum),
                                        m = 10, seed = 2026, nonresponse = 0.1)
  size <- calc_survey_plan_size(indicator = "proportion", p = 0.25, d = 0.05, m = 10, icc = 0.05, nonresponse = 0.1)
  txt <- survey_plan_methods_text(size, r, strata = st, strata_selected = "__each__")
  expect_match(txt, "selected independently from that stratum's own list with probability proportional to size")
  expect_match(txt, sprintf("Urban, %d of 60 \\(interval [0-9.]+, random start [0-9.]+\\), seed 2026; Rural, %d of 60", tb$clusters[1], tb$clusters[2]))
  expect_no_match(txt, "Repeat for each stratum|plan without strata")
  u <- .splan_parse_units("[Urban]\nA, 100, 20\nB, 200, 40\n[Rural]\nC, 50, 10\nD, 60, 12")
  expect_equal(u$strata, c("Urban", "Urban", "Rural", "Rural"))
  expect_equal(u$households, c(20, 40, 10, 12))
  expect_null(.splan_parse_units("A, 1\nB, 2")$strata)
  expect_error(.splan_parse_units("A, 100\n[Urban]\nB, 2"), "before the first cluster")
  expect_error(.splan_parse_units("[U]\n[R]\nB, 2"), "has no clusters")
  expect_error(.splan_parse_units("[U]\nA, 1\n[U]\nB, 2"), "listed twice")
})

test_that("Every stratum at once: bad lists are refused with a plain message", {
  sizes <- c(100, 200, 300, 400, 500)
  str <- c("U", "U", "U", "R", "R")
  expect_error(calc_survey_plan_clusters_strata(sizes, str, c(U = 2), m = 5, seed = 1), "'R', which is not one of the strata")
  expect_error(calc_survey_plan_clusters_strata(sizes, str, c(U = 2, R = 1, H = 1), m = 5, seed = 1), "No clusters are listed for the stratum 'H'")
  expect_error(calc_survey_plan_clusters_strata(sizes, str, c(U = 2, R = 3), m = 5, seed = 1), "R stratum needs 3 clusters but its list has 2")
  expect_error(calc_survey_plan_clusters_strata(sizes, str, c(2, 1), m = 5, seed = 1), "named by stratum")
  expect_error(calc_survey_plan_clusters_strata(sizes, str[-1], c(U = 2, R = 1), m = 5, seed = 1), "stratum of every cluster")
  expect_error(calc_survey_plan_clusters_strata(sizes, str, c(U = 2, R = 1), m = 5), "seed")
})
