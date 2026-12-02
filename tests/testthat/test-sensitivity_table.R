# Sensitivity table of Proportions (docs/ui_teal_plan.md, phase 8): the required sample size for other expected proportions and
# margins at the chosen confidence level, computed with calc_proportion_precision(); the current calculation is one of the cells.

test_that("the default table: 20 / 30 / 50% against +/-3 / 5 / 10 points, every cell from calc_proportion_precision()", {
  t <- proportion_sensitivity_table(p = 0.5, d = 0.05)
  expect_equal(t$rows, c(0.2, 0.3, 0.5))
  expect_equal(t$cols, c(0.03, 0.05, 0.10))
  expect_equal(t$current, c(3L, 2L))
  expect_equal(t$n[3, 2], 385)
  for (i in 1:3) for (j in 1:3) expect_equal(t$n[i, j], calc_proportion_precision(p = t$rows[i], d = t$cols[j])$n)
  expect_equal(t$n[1, 2], 246)
  expect_equal(t$n[2, 2], 323)
})

test_that("the user's own values take the place of the nearest ones; the current cell is the result shown", {
  t <- proportion_sensitivity_table(p = 0.12, d = 0.04, conf_level = 0.99, N = 2000, nonresponse = 0.1)
  expect_equal(t$rows, c(0.12, 0.3, 0.5))
  expect_equal(t$cols, c(0.04, 0.05, 0.10))
  expect_true(t$enrol)
  main <- calc_proportion_precision(p = 0.12, d = 0.04, conf_level = 0.99, N = 2000, nonresponse = 0.1)
  expect_equal(t$n[t$current[1], t$current[2]], main$n_enrolled)
  expect_equal(.sens_axis(c(0.2, 0.3, 0.5), 0.4), c(0.2, 0.4, 0.5))   # a tie replaces the smaller one
  expect_equal(.sens_axis(c(0.2, 0.3, 0.5), 0.7), c(0.2, 0.3, 0.7))
  r <- proportion_sensitivity_table(p = 0.2, d = 0.1, error = "relative")
  expect_equal(r$cols, c(0.05, 0.10, 0.20))
  expect_equal(r$n[1, 2], calc_proportion_precision(p = 0.2, d = 0.1, error = "relative")$n)
})

test_that("the table on the page: labels in percent, the current cell marked for screen readers, no cell where there is no answer", {
  html <- as.character(proportion_sensitivity_ui(p = 0.5, d = 0.05))
  expect_match(html, "Sample size for other assumptions", fixed = TRUE)
  expect_match(html, "(95% confidence; other inputs as entered)", fixed = TRUE)
  expect_match(html, "±3 points", fixed = TRUE)
  expect_match(html, '<th scope="row" class="text-start">30%</th>', fixed = TRUE)
  expect_match(html, 'class="table-active fw-bold" aria-current="true">\\s*385', perl = TRUE)
  expect_match(html, "(current calculation)", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("aria-current", html))), 1)
  rel <- as.character(proportion_sensitivity_ui(p = 0.2, d = 0.1, error = "relative", nonresponse = 0.1))
  expect_match(rel, "±10% of p", fixed = TRUE)
  expect_match(rel, "number to enroll", fixed = TRUE)
  narrow <- as.character(proportion_sensitivity_ui(p = 0.05, d = 0.03))
  expect_match(narrow, "no sample size for this combination", fixed = TRUE)
})

test_that("Proportions: the table follows the inputs of the precision design and is not shown for the other designs", {
  shiny::testServer(mod_proportion_server, args = list(id = "proportion"), {
    session$setInputs(design = "precision", p_precision = 50, error_precision = "absolute", d_choice = "5", conf_level = "95",
                      nonresponse_precision = 0, N_precision = NA)
    h <- output$sens_table$html
    expect_match(h, 'aria-current="true">\\s*385', perl = TRUE)
    session$setInputs(p_precision = 12, d_choice = "other", d_precision = 4, conf_level = "99")
    expect_match(output$sens_table$html, sprintf('aria-current="true">\\s*%d', calc_proportion_precision(p = 0.12, d = 0.04, conf_level = 0.99)$n),
                 perl = TRUE)
    expect_match(output$sens_table$html, "(99% confidence", fixed = TRUE)
    session$setInputs(design = "single", p0 = 20, p1_single = 30, alpha = 5, power = 80, alternative = "two.sided")
    expect_error(output$sens_table)
  })
})
