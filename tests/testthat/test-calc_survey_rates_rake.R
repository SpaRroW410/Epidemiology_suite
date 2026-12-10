# WB-03: AAPOR outcome rates; raking with trimming (survey::rake() and trimWeights() as oracles).

test_that("AAPOR rates by hand", {
  r <- calc_survey_response_rates(I = 600, P = 50, R = 150, NC = 100, O = 20, UH = 60, UO = 20, NE = 100)
  e <- 920 / 1020
  expect_equal(r$e, e)
  expect_equal(c(r$rr1, r$rr2), c(600, 650) / 1000)
  expect_equal(c(r$rr3, r$rr4), c(600, 650) / (920 + e * 80))
  expect_equal(c(r$rr5, r$rr6), c(600, 650) / 920)
  expect_equal(c(r$coop1, r$coop2, r$coop3, r$coop4), c(600 / 820, 650 / 820, 600 / 800, 650 / 800))
  expect_equal(c(r$ref1, r$ref2, r$ref3), 150 / c(1000, 920 + e * 80, 920))
  expect_equal(c(r$con1, r$con2, r$con3), 820 / c(1000, 920 + e * 80, 920))
  # the orderings the definitions imply
  expect_true(r$rr1 <= r$rr3 && r$rr3 <= r$rr5 && r$rr1 <= r$rr2)
  # a given e; no unknowns makes RR1 = RR3 = RR5
  expect_equal(calc_survey_response_rates(I = 600, P = 50, R = 150, NC = 100, O = 20, UH = 60, UO = 20, e = 0.5)$rr3, 600 / 960)
  z <- calc_survey_response_rates(I = 300, R = 100, NC = 50)
  expect_equal(c(z$rr1, z$rr3, z$rr5), rep(300 / 450, 3))
  expect_equal(calc_survey_response_rates(I = 10, UH = 10)$e, 1)
  expect_error(calc_survey_response_rates(I = 0), "At least one")
  expect_error(calc_survey_response_rates(I = 5, e = 2), "between 0 and 1")
  expect_error(calc_survey_response_rates(I = 5.5), "whole number")
})

expand_cells <- function(n) data.frame(A = factor(rep(row(n), n), levels = seq_len(nrow(n))),
                                       B = factor(rep(col(n), n), levels = seq_len(ncol(n))))

test_that("raking equals survey::rake() and trimming equals survey::trimWeights(strict = TRUE)", {
  skip_if_not_installed("survey")
  set.seed(3)
  for (k in 1:4) {
    n <- matrix(sample(5:60, 12, replace = TRUE), 3, 4)
    rt <- round(runif(3, 1000, 5000)); ct <- runif(4); ct <- ct / sum(ct) * sum(rt)
    cap <- c(1.5, 2, 2.5, 3)[k]
    r <- calc_survey_rake(n, rt, ct, trim_ratio = cap)
    df <- expand_cells(n)
    d <- survey::svydesign(ids = ~1, data = df, weights = rep(sum(rt) / sum(n), nrow(df)))
    rk <- survey::rake(d, list(~A, ~B), list(data.frame(A = factor(1:3), Freq = rt), data.frame(B = factor(1:4), Freq = ct)),
                       control = list(epsilon = 1e-12, maxit = 1000))
    idx <- cbind(as.integer(df$A), as.integer(df$B))
    expect_equal(attr(r, "weights")[idx], unname(stats::weights(rk)), tolerance = 1e-8)
    tw <- stats::weights(survey::trimWeights(rk, upper = cap * sum(rt) / sum(n), strict = TRUE))
    expect_equal(attr(r, "weights_trimmed")[idx], unname(tw), tolerance = 1e-8)
    expect_equal(sum(attr(r, "weights_trimmed") * n), sum(rt))
    expect_lte(r$max_weight_trimmed, cap * sum(rt) / sum(n) * (1 + 1e-9))
  }
})

test_that("raking meets the margins exactly; Kish figures; the trimming effect on the margins is reported", {
  n <- matrix(c(80, 60, 50, 30, 40, 20), 2, byrow = TRUE); rt <- c(5000, 5000); ct <- c(4000, 3500, 2500)
  r <- calc_survey_rake(n, rt, ct, trim_ratio = 1.5)
  w <- attr(r, "weights")
  expect_equal(rowSums(n * w), rt, tolerance = 1e-9)
  expect_equal(colSums(n * w), ct, tolerance = 1e-9)
  wv <- rep(as.vector(w), as.vector(n))
  expect_equal(r$effective_sample_size, sum(wv)^2 / sum(wv^2))
  expect_equal(r$trimmed_respondents, 50)
  wt <- attr(r, "weights_trimmed")
  expect_equal(r$max_margin_error_trimmed, max(abs(rowSums(n * wt) / rt - 1), abs(colSums(n * wt) / ct - 1)))
  expect_gt(r$max_margin_error_trimmed, 0)
  expect_lt(r$design_effect_weighting_trimmed, r$design_effect_weighting)
  # recorded from survey 4.5: rake(epsilon = 1e-12) and trimWeights(upper = 1.5 x mean, strict = TRUE)
  expect_equal(as.vector(w), c(27.69687098, 59.47501073, 23.98998813, 51.51501780, 26.89702068, 57.75744830), tolerance = 1e-9)
  expect_equal(as.vector(wt), c(28.83090515, 53.57142857, 25.12402230, 52.64905197, 28.03105485, 53.57142857), tolerance = 1e-9)
  expect_null(attr(calc_survey_rake(n, rt, ct), "weights_trimmed"))
  expect_error(calc_survey_rake(n, rt, c(4000, 3500, 2000)), "same total")
  expect_error(calc_survey_rake(n, rt, ct, trim_ratio = 1), "more than 1")
  expect_error(calc_survey_rake(cbind(n, 0), rt, c(ct, 10) * 10000 / 10010), "at least one respondent")
})
