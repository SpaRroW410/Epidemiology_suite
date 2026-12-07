# 2x2 table analysis page (docs/ui_teal_plan.md, phase 9): the counts as a real 2x2 table with live totals and risks, the design as
# a segmented control, the principal measure by design (case-control: the risk ratio "not estimable"), a CI line with a mark at 1,
# a formal sentence, measures of impact, adequacy notes first, and the display rounding (owner, 2 Dec 2026: "2 to 3 figures").
# calc_analyze_2x2() is unchanged (test-calc_analyze_2x2.R).

test_that("display rounding: ratios 3 significant figures below 10 and 2 from 10 up, no trailing point; p to 3 decimals", {
  expect_identical(.ratio_fmt(4.0347), "4.03")
  expect_identical(.ratio_fmt(4), "4.00")
  expect_identical(.ratio_fmt(1.4327), "1.43")
  expect_identical(.ratio_fmt(0.53214), "0.532")
  expect_identical(.ratio_fmt(11.31), "11")
  expect_identical(.ratio_fmt(150.3), "150")
  expect_identical(.ratio_fmt(1234), "1,200")
  expect_true(is.na(.ratio_fmt(NA)))
  expect_identical(.per1000_fmt(13 / 2176), "5.97")
  expect_identical(.pct3_fmt(0.5432), "54.3%")
  expect_identical(.p_fmt(0.00412), "p = 0.004")
  expect_identical(.p_fmt(0.00002), "p < 0.001")
  expect_false(any(grepl("\\.$", vapply(c(10, 100, 99.96, 1e3), .ratio_fmt, ""))))
})

two_by_two <- function(...) shiny::testServer(mod_analyze_2x2_server, args = list(id = "analyze_2x2"), ...)

test_that("the principal measure follows the design; case-control shows the risk ratio as not estimable", {
  two_by_two({
    session$setInputs(design = "cohort", a = 13, b = 2163, c = 5, d = 3349, conf_level = "95", exposure_label = "", outcome_label = "")
    v <- result()$value
    h <- .analyze_2x2_headline(result())
    expect_identical(h$label, "Risk ratio")
    expect_identical(h$value, .ratio_fmt(v$risk_ratio))
    expect_identical(h$sub, paste("95% CI", .ratio_fmt(v$risk_ratio_lower), "to", .ratio_fmt(v$risk_ratio_upper)))
    expect_match(output$impact$html, "Measures of impact", fixed = TRUE)
    expect_match(output$impact$html, "Risk difference per 1,000", fixed = TRUE)
    expect_match(output$impact$html, "Odds ratio: </strong>", fixed = TRUE)          # secondary, under "Show"
    session$setInputs(design = "cross_sectional")
    expect_identical(.analyze_2x2_headline(result())$label, "Prevalence ratio")
    expect_match(output$impact$html, "Prevalence odds ratio", fixed = TRUE)
    expect_identical(output$risk_head, "Prevalence per 1,000")
    session$setInputs(design = "case_control")
    h <- .analyze_2x2_headline(result())
    expect_identical(h$label, "Odds ratio")
    expect_identical(h$value, "4.03")
    expect_match(output$result$html, "Risk ratio: </strong>\\s*not estimable from case-control sampling", perl = TRUE)
    expect_match(output$impact$html, "not estimable from case-control sampling", fixed = TRUE)
    expect_false(grepl("Risk difference per 1,000", output$impact$html, fixed = TRUE))
    expect_identical(output$risk_exposed_cell, "n/a")
  })
})

test_that("live totals and risks per 1,000; adequacy notes come before the results", {
  two_by_two({
    session$setInputs(design = "cohort", a = 13, b = 2163, c = 5, d = 3349, conf_level = "95")
    expect_identical(output$total_exposed, "2,176")
    expect_identical(output$total_unexposed, "3,354")
    expect_identical(output$total_present, "18")
    expect_identical(output$total_all, "5,530")
    expect_identical(output$risk_exposed_cell, "5.97")
    expect_identical(output$risk_unexposed_cell, .per1000_fmt(5 / 3354))
    session$setInputs(a = 0, c = 3)
    html <- output$result$html
    expect_match(html, "A cell is zero", fixed = TRUE)
    expect_match(html, "Few events (3 in all)", fixed = TRUE)
    expect_lt(regexpr("A cell is zero", html, fixed = TRUE), regexpr("Fisher's exact p", html, fixed = TRUE))
    expect_match(output$statement$html, "The risk ratio is 0 because a cell is zero; its confidence interval is not estimable.", fixed = TRUE)
    expect_match(output$impact$html, "not estimable", fixed = TRUE)
    expect_false(grepl(">NA<", output$impact$html, fixed = TRUE))
  })
})

test_that("the result sentence uses the labels; the CI line marks 1 and is described for screen readers", {
  two_by_two({
    session$setInputs(design = "cohort", a = 13, b = 2163, c = 5, d = 3349, conf_level = "95", exposure_label = "smoking",
                      outcome_label = "lung cancer")
    s <- output$statement$html
    expect_match(s, "The risk of lung cancer among those exposed to smoking was 4.01 times that among those not exposed", fixed = TRUE)
    expect_match(s, "(5.97 vs 1.49 per 1,000; 95% CI 1.43 to 11). Chi-square p = 0.004; Fisher's exact p = 0.006.", fixed = TRUE)
    session$setInputs(exposure_label = "", outcome_label = "")
    expect_match(output$statement$html, "The risk of the outcome among the exposed was", fixed = TRUE)
    session$setInputs(design = "case_control", exposure_label = "smoking", outcome_label = "lung cancer")
    expect_match(output$statement$html, "The odds of exposure to smoking among cases of lung cancer were 4.03 times those among controls",
                 fixed = TRUE)
  })
  svg <- as.character(ci_line_svg(4.03, 1.43, 11.3, "Odds ratio"))
  expect_match(svg, 'role="img"', fixed = TRUE)
  expect_match(svg, "the dashed line marks 1, no association", fixed = TRUE)
  expect_match(svg, ">1</text>", fixed = TRUE)
  expect_null(ci_line_svg(4, NA, NA))
})

test_that("the page keeps the ids a, b, c, d, design and conf_level, labels every count field, and adds the two label fields", {
  html <- as.character(mod_analyze_2x2_ui("analyze_2x2"))
  for (id in c("a", "b", "c", "d", "exposure_label", "outcome_label")) expect_match(html, sprintf('id="analyze_2x2-%s"', id), fixed = TRUE)
  expect_match(html, 'name="analyze_2x2-design"', fixed = TRUE)
  expect_match(html, 'name="analyze_2x2-conf_level"', fixed = TRUE)
  expect_match(html, "seg-control", fixed = TRUE)
  expect_match(html, "a: exposed with the outcome", fixed = TRUE)
  expect_match(html, "Outcome present", fixed = TRUE)
})

# --- Phase 11: the same display rules in the other Analyze tools -----------------------------------------------------------------
analyze_text <- function(id, extra = list()) {
  tool <- test_path("..", "..", "tools", "ui-audit", "percent_parity.R")
  skip_if_not(file.exists(tool)); skip_if_not_installed("xml2")
  env <- new.env(); sys.source(tool, envir = env)
  m <- Filter(function(x) x$id == id, module_registry())[[1]]
  defaults <- env$.pp_inputs(as.character(htmltools::renderTags(m$ui(m$id))$html), paste0(id, "-"))
  out <- NULL
  shiny::testServer(m$server, args = list(id = id), {
    do.call(session$setInputs, defaults); if (length(extra)) do.call(session$setInputs, extra)
    h <- paste(vapply(c("headline", "result", "statement"), function(o) tryCatch(output[[o]]$html, error = function(e) ""), ""), collapse = " ")
    out <<- gsub("\\s+", " ", xml2::xml_text(xml2::read_html(paste0("<html><body>", h, "</body></html>"))))
  })
  out
}

test_that("Mantel-Haenszel: the principal measure first, ratios to 2 or 3 figures, differences per 1,000, p to 3 decimals", {
  txt <- analyze_text("analyze_mh")
  expect_match(txt, "Mantel-Haenszel adjusted risk ratio: 2.14 (95% CI 1.63 to 2.80); crude 1.97.", fixed = TRUE)
  expect_match(txt, "Risk difference per 1,000", fixed = TRUE)
  expect_match(txt, "6.00 (2.30 to 16)", fixed = TRUE)                     # 2 significant figures from 10 up
  expect_match(txt, "29.1 (1 df), p < 0.001", fixed = TRUE)
  expect_match(txt, "p = 0.485", fixed = TRUE)
  expect_lt(regexpr("Risk ratio", txt, fixed = TRUE), regexpr("Odds ratio", txt, fixed = TRUE))
  cc <- analyze_text("analyze_mh", list(design = "case_control"))
  expect_match(cc, "Mantel-Haenszel adjusted odds ratio: 3.80 (95% CI 2.31 to 6.26)", fixed = TRUE)
  expect_false(grepl("Risk difference", cc, fixed = TRUE))
})

test_that("Rates: the principal measure first; rates, ratios, percentages and p by the display rules", {
  one <- analyze_text("analyze_rates", list(design = "single"))
  expect_match(one, "Rate per 1,000 (exact): 7.00 (95% CI 2.81 to 14.4).", fixed = TRUE)
  two <- analyze_text("analyze_rates", list(design = "two"))
  expect_match(two, "Rate ratio (exact): 0.461 (95% CI 0.384 to 0.549).", fixed = TRUE)
  expect_match(two, "Exact conditional test: p < 0.001; mid-P: p < 0.001", fixed = TRUE)
  expect_match(two, "Score chi-square (1 df) = 79.5, p < 0.001", fixed = TRUE)
  expect_match(two, "-117% (-160% to -82.2%)", fixed = TRUE)
  st <- analyze_text("analyze_rates", list(design = "stratified"))
  expect_match(st, "Mantel-Haenszel adjusted rate ratio: 2.16 (95% CI 1.30 to 3.60).", fixed = TRUE)
  expect_match(st, "0.607 (2 df), p = 0.738", fixed = TRUE)
  expect_false(grepl("[0-9]\\.[0-9]{4}", paste(one, two, st)))         # nothing to 4 decimals any more
})

test_that("Standardisation / SMR: the SMR or the standardized rate first; ratios, rates and p by the display rules", {
  smr <- analyze_text("analyze_std", list(design = "smr"))
  expect_match(smr, "SMR (exact interval): 1.12 (95% CI 0.847 to 1.44).", fixed = TRUE)
  expect_match(smr, "Observed 58, expected 52.0.", fixed = TRUE)
  expect_match(smr, "Exact Poisson test: p = ", fixed = TRUE)
  expect_false(grepl("p = p", smr, fixed = TRUE))
  d <- analyze_text("analyze_std", list(design = "direct"))
  expect_match(d, "Directly standardized rate per 1,000: 265 (95% CI 187 to 369).", fixed = TRUE)
  expect_false(grepl("[0-9]\\.[0-9]{4}", paste(smr, d)))
})

test_that("Diagnostic test evaluation: sensitivity and specificity first; percentages to 3 figures, ratios by the rule", {
  skip_on_cran() # over 1 s; see helper-slow.R
  one <- analyze_text("analyze_dx", list(design = "single"))
  expect_match(one, "Sensitivity: 90.1% (87.7 to 92.1); specificity: 76.0% (73.0 to 78.9) (95% CI).", fixed = TRUE)
  expect_match(one, "Total N = 1,586; Youden's index = 0.661.", fixed = TRUE)
  expect_match(one, "3.75 (3.32 to 4.24)", fixed = TRUE)
  expect_match(one, "(46.9%)", fixed = TRUE)
  comb <- analyze_text("analyze_dx", list(design = "combined"))
  # more than 3 significant figures after the point (0.00595 is 3)
  expect_false(grepl("(^|[^0-9.])([1-9][0-9]*|0)\\.[1-9][0-9]{3}", paste(one, comb)))
  expect_match(comb, "0.00595", fixed = TRUE)
})

test_that("Vaccine efficacy: VE and its interval first; percentages, ratios and p by the display rules", {
  r <- analyze_text("analyze_vaccine", list(design = "risk"))
  expect_match(r, "Vaccine efficacy: 95.0% (95% CI 90.0% to 97.5%, Koopman score).", fixed = TRUE)
  expect_match(r, "Attack rate 0.800% in the vaccinated and 16.0% in the unvaccinated; risk ratio 0.0500.", fixed = TRUE)
  expect_match(r, "(Fisher's exact): p < 0.001.", fixed = TRUE)
  expect_false(grepl("0.0000", r, fixed = TRUE))
  o <- analyze_text("analyze_vaccine", list(design = "odds"))
  expect_match(o, "Vaccine efficacy: 75.0% (95% CI 44.6% to 88.7%, Woolf log).", fixed = TRUE)
})

test_that("Outbreak measures: the headline measure first; percentages to 3 figures, ratios by the rule, p to 3 decimals", {
  skip_on_cran() # over 1 s; see helper-slow.R
  a <- analyze_text("analyze_outbreak", list(design = "attack"))
  expect_match(a, "Attack rate 25.0% (30 of 120)", fixed = TRUE)
  expect_match(a, "Wilson 18.1% to 33.4%", fixed = TRUE)
  cfr <- analyze_text("analyze_outbreak", list(design = "cfr"))
  expect_match(cfr, "Case fatality 7.50% (6 deaths among 80 cases)", fixed = TRUE)
  e <- analyze_text("analyze_outbreak", list(design = "exposure"))
  expect_match(e, "Highest risk ratio: Salad, 6.00 (95% CI 2.38 to 15); attack rate 80.0% in the exposed and 13.3% in the unexposed.", fixed = TRUE)
  expect_lt(regexpr("Highest risk ratio", e, fixed = TRUE), regexpr("Ill / total", e, fixed = TRUE))
  expect_match(e, "-53.3 < 0.001", fixed = TRUE)
  expect_false(grepl("0.0000", e, fixed = TRUE))
})
