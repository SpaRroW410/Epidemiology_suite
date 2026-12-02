# Results in percent (owner, 2 Dec 2026): the results of a Studies entry, the Word file and the protocol paragraph are shown in
# percent where they are proportions, as the inputs are (R/mod_shared_percent.R, .percent_result_specs). The result itself, the CSV
# and the JSON keep the fractions; p-values, ratios and coefficients stay decimals.

test_that("Proportions, precision: the precision results are percentage points and a percentage of p in the Studies entry", {
  r <- calc_proportion_precision(p = 0.5, d = 0.05)
  e <- study_entry("proportion", "Proportions", r, proportion_content[["precision"]])
  expect_identical(e$results$d_absolute, "5 percentage points")
  expect_identical(e$results$epsilon_relative, "10%")
  expect_identical(e$results$n, "385")
  expect_identical(e$results$z, .ss_result_fmt_value(r$z))        # not a proportion: unchanged
  expect_equal(r$d_absolute, 0.05)                                 # the result keeps the fraction
  expect_false(grepl("percentage", ss_result_to_csv(r), fixed = TRUE))
})

test_that("power is a percentage in every calculator, in the entry and in the protocol paragraph", {
  expect_identical(.percent_result_kind("tost", "achieved_power"), "pct")
  expect_identical(.percent_result_kind("rmst", "achieved_power_pooled"), "pct")
  expect_identical(.percent_result_kind("not_a_calculator", "power"), "pct")
  d <- .percent_result_display("chisq", list(power = 0.81234, n = 120, inputs = list(alpha = 0.05)))
  expect_identical(d, list(power = "81.23%"))
  ct <- proportion_content[["single"]]
  r <- structure(list(power = 0.81234, n = 120, inputs = list(p0 = 0.2)), class = "ss_result")
  txt <- format_justification(ct$title, r, ct$citation, result_display = .percent_result_display("proportion", r))
  expect_match(txt, "gives power = 81.23%, n = 120", fixed = TRUE)
  # without a display the paragraph is as before
  expect_match(format_justification(ct$title, r, ct$citation), "power = 0.8123,", fixed = TRUE)
})

test_that("p-values, ratios and coefficients stay decimals; a tool's mean design is not shown in percent", {
  expect_null(.percent_result_kind("analyze_2x2", "chisq_p"))
  expect_null(.percent_result_kind("analyze_2x2", "odds_ratio"))
  expect_null(.percent_result_kind("analyze_tests", "kappa"))
  expect_null(.percent_result_kind("correlation", "r"))
  expect_null(.percent_result_kind("cluster", "icc"))
  expect_identical(.percent_result_kind("analyze_2x2", "risk_difference_lower"), "points")
  expect_identical(.percent_result_kind("analyze_2x2", "risk_exposed"), "pct")
  p <- calc_analyze_ci_proportion(x = 30, n = 120)
  dp <- .percent_result_display("analyze_ci", p)
  expect_identical(dp$proportion, "25%")
  expect_true(all(c("wilson_lower", "wilson_upper", "exact_lower") %in% names(dp)))
  m <- calc_analyze_ci_mean(n = 40, mean = 10, sd = 2)
  expect_length(.percent_result_display("analyze_ci", m), 0)
})

test_that("every rule matches only values between -1 and 1 in the reference results of all calculators", {
  skip_on_cran()
  d <- utils::read.csv(test_path("fixtures", "percent_parity.csv"), stringsAsFactors = FALSE)
  d <- d[!is.na(d$value) & !grepl("^inputs\\.", d$field) & !grepl("\\.", d$field), ]
  bad <- character()
  for (g in split(d, paste(d$module, d$design))) {
    fields <- unique(c(g$field, sub("[0-9]+$", "", g$field)))
    have <- stats::setNames(as.list(rep(1, length(fields))), fields)
    for (i in seq_len(nrow(g))) {
      f <- g$field[i]
      k <- .percent_result_kind(g$module[i], f, have)
      if (is.null(k)) k <- .percent_result_kind(g$module[i], sub("[0-9]+$", "", f), have)
      if (!is.null(k) && abs(g$value[i]) > 1 + 1e-9) bad <- c(bad, paste(g$module[i], g$design[i], f, g$value[i]))
    }
  }
  expect_identical(bad, character(0))
})
