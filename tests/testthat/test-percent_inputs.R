# Percentage inputs (docs/ui_teal_plan.md, phase 6): the fields are in percent, the calc_*() functions still get fractions, so
# entering 50% / +/- 5 must give exactly what 0.5 / 0.05 gave before. Also the "Did you mean 5%?" guard: a value under 1 does not
# compute until it is confirmed.

test_that("pct_value(): percent to fraction, empty is NULL, a value under 1 waits for confirmation", {
  shiny::testServer(function(input, output, session) {
    output$x <- renderText(format(pct_value(input, "a")))
  }, {
    session$setInputs(a = 50); expect_equal(pct_value(input, "a"), 0.5)
    session$setInputs(a = 0); expect_equal(pct_value(input, "a"), 0)
    session$setInputs(a = NA); expect_null(pct_value(input, "a"))
    session$setInputs(a = 0.05)
    expect_error(pct_value(input, "a"), "Did you mean 5%")
    session$setInputs(a_keep = 0.05); expect_equal(pct_value(input, "a"), 0.0005)
  })
})

prop_server <- function(...) shiny::testServer(mod_proportion_server, args = list(id = "proportion"), ...)

test_that("Proportions, precision: 50% and +/- 5 points at 95% give 385, as 0.5 / 0.05 / 0.95 did", {
  prop_server({
    session$setInputs(design = "precision", p_precision = 50, error_precision = "absolute", d_choice = "5", conf_level = "95",
                      nonresponse_precision = 0, N_precision = NA)
    expect_equal(result()$value$n, 385)
    expect_equal(result()$value$n, calc_proportion_precision(p = 0.5, d = 0.05, conf_level = 0.95)$n)
    session$setInputs(nonresponse_precision = 10)
    expect_equal(result()$value$n_enrolled, 428)
    expect_equal(result()$value$n_enrolled, calc_proportion_precision(p = 0.5, d = 0.05, nonresponse = 0.1)$n_enrolled)
    session$setInputs(nonresponse_precision = 0, d_choice = "other", d_precision = 3.5, conf_level = "other", conf_level_other = 97)
    expect_equal(result()$value$n, calc_proportion_precision(p = 0.5, d = 0.035, conf_level = 0.97)$n)
    session$setInputs(d_choice = "10", conf_level = "99")
    expect_equal(result()$value$n, calc_proportion_precision(p = 0.5, d = 0.10, conf_level = 0.99)$n)
    session$setInputs(error_precision = "relative", eps_precision = 10, p_precision = 20, conf_level = "95")
    expect_equal(result()$value$n, calc_proportion_precision(p = 0.2, d = 0.1, error = "relative")$n)
  })
})

test_that("Proportions, hypothesis tests: percent inputs (alpha and power too) give the fraction results", {
  skip_on_cran() # over 1 s; see helper-slow.R
  prop_server({
    session$setInputs(design = "single", p0 = 20, p1_single = 30, alpha = 5, power = 80, alternative = "two.sided")
    expect_equal(result()$value$n, 146)
    expect_equal(result()$value$n, calc_proportion_1s(p0 = 0.2, p1 = 0.3, alpha = 0.05, power = 0.8)$n)
    session$setInputs(design = "two_sample", p2_two = 25, two_given = "p1", p1_two = 10)
    expect_equal(result()$value$n_per_group, calc_proportion_2s(p1 = 0.1, p2 = 0.25)$n_per_group)
    session$setInputs(two_given = "RD", two_RD = -15)
    expect_equal(result()$value$n_per_group, calc_proportion_2s(p2 = 0.25, RD = -0.15)$n_per_group)
    session$setInputs(two_given = "OR", two_OR = 2)   # a ratio: not a percent
    expect_equal(result()$value$n_per_group, calc_proportion_2s(p2 = 0.25, OR = 2)$n_per_group)
    session$setInputs(design = "posthoc_pairwise", tau_posthoc = 3, p1_posthoc = 20, p2_posthoc = 40, alpha = 5, power = 90)
    expect_equal(result()$value$n_per_group, calc_proportion_posthoc_pairwise(3, 0.2, 0.4, alpha = 0.05, power = 0.9)$n_per_group)
  })
})

test_that("Proportions: a value under 1 in a percent field gives no result until it is confirmed", {
  prop_server({
    session$setInputs(design = "precision", p_precision = 0.5, error_precision = "absolute", d_choice = "5", conf_level = "95",
                      nonresponse_precision = 0, N_precision = NA)
    expect_error(result(), "Did you mean 50%")
    session$setInputs(p_precision_keep = 0.5, error_precision = "relative", eps_precision = 20)   # "Keep 0.5%": a rare outcome
    expect_true(isTRUE(result()$ok))
    expect_equal(result()$value$inputs$p, 0.005)
    session$setInputs(error_precision = "absolute")
    session$setInputs(p_precision = 50)
    expect_equal(result()$value$n, 385)
  })
})

test_that("the shared non-response field is in percent in all five precision calculators", {
  shiny::testServer(mod_means_server, args = list(id = "means"), {
    session$setInputs(design = "single_precision", mean_precision = 75, sd_precision = 15, epsilon_precision = 0.2,
                      error_precision = "relative", conf_level_precision = 0.95, nonresponse_precision = 10, N_mean_precision = NA)
    r <- result()
    if (isTRUE(r$ok)) expect_equal(r$value$inputs$nonresponse, 0.1)
  })
  # the sources are not part of the installed package (R CMD check)
  skip_if_not(file.exists(test_path("..", "..", "R", "mod_means.R")), "package sources not available")
  for (f in c("R/mod_cluster.R", "R/mod_diagnostic.R", "R/mod_means.R", "R/mod_proportion.R", "R/mod_rate.R")) {
    src <- paste(readLines(test_path("..", "..", f)), collapse = "\n")
    expect_match(src, ".nonresponse_pct(input, ", fixed = TRUE, info = f)
  }
})

test_that("percent fields state their unit in bold", {
  html <- as.character(mod_proportion_ui("proportion"))
  expect_match(html, '<strong class="pct-unit">in percent (%)</strong>', fixed = TRUE)
  expect_match(html, '<strong class="pct-unit">in percentage points</strong>', fixed = TRUE)
  expect_match(html, "pct-guard", fixed = TRUE)
  expect_match(as.character(nonresponse_input("x")), "in percent (%)", fixed = TRUE)
})

test_that("a study saved before the change (inputs as fractions) still groups, normalizes and exports next to a new entry", {
  new <- study_entry("proportion", "Proportions", calc_proportion_precision(p = 0.3, d = 0.05), proportion_content[["precision"]])
  old <- new; old$inputs$p <- "0.3"; old$inputs$d <- "0.05"; old$inputs$conf_level <- "0.95"
  old$key <- sub("p=30%", "p=0.3", old$key, fixed = TRUE); old$id <- "e1"; new$id <- "e2"
  expect_false(identical(old$key, new$key))                       # not taken for the same entry
  st <- studies_normalize(list(studies = list(list(id = "s1", name = "S", entries = list(old, new)))))
  expect_length(st$studies[[1]]$entries, 2)
  tb <- study_table(list(old, new))
  expect_equal(tb$table$d, c("0.05", "5 percentage points"))
  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  writeBin(study_docx(list(id = "s1", name = "S", entries = list(old, new))), f)
  txt <- paste(officer::docx_summary(officer::read_docx(f))$text, collapse = " ")
  expect_match(txt, "5 percentage points", fixed = TRUE)
  expect_match(txt, "0.05", fixed = TRUE)
})

test_that("the CSV and JSON keep the exact fraction and carry a units note; the paragraph shows percent", {
  v <- calc_proportion_precision(p = 0.3, d = 0.05)
  expect_match(ss_result_to_json(v), '"inputs.p":0.3', fixed = TRUE)
  expect_match(format_justification("x", v, "c", display = .percent_display("proportion", v$inputs)), "p = 30%, d = 5 percentage points", fixed = TRUE)
  expect_equal(.percent_display("means", list(nonresponse = 0.1, sd = 15)), list(nonresponse = "10%"))
  expect_equal(.percent_display("logrank", list(alpha = 0.05)), list(alpha = "5%"))
  expect_equal(.percent_display("qualitative", list(alpha = 0.05)), list())   # no percent fields: unchanged
  expect_match(.pct_units_note, "0.05 = 5%", fixed = TRUE)
})

test_that("Studies and protocol display: percent, percentage points, and margins that follow the absolute/relative switch", {
  expect_equal(.percent_kind("diagnostic", "sens"), "pct")
  expect_equal(.percent_kind("diagnostic", "prec_ppv"), "points")
  expect_equal(.percent_kind("diagnostic", "prec_sens", list(error = "absolute")), "points")
  expect_equal(.percent_kind("diagnostic", "prec_sens", list(error = "relative")), "pct")
  expect_equal(.percent_kind("tsa", "mc", list(outcome = "RD")), "points")
  expect_null(.percent_kind("tsa", "mc", list(outcome = "RR")))
  expect_null(.percent_kind("cluster", "icc"))   # a coefficient: stays a decimal
  expect_equal(.percent_display("diagnostic", list(sens = 0.9, prec_sens = 0.05, error = "absolute", icc = 0.1)),
               list(sens = "90%", prec_sens = "5 percentage points"))
  expect_equal(.percent_display("rule_of_three", list(se = c(0.9, 0.85), N = 1000)), list(se = "90%, 85%"))
  expect_equal(.percent_display("cluster", list(epsilon = 0.1, error = "relative")), list(epsilon = "10%"))
})

test_that("Batch A calculators: percent fields reach calc_*() as fractions (a few hand-checked cases besides the parity table)", {
  shiny::testServer(mod_diagnostic_server, args = list(id = "diagnostic"), {
    session$setInputs(design = "precision", sens = 90, spec = 85, prevalence = 10, error_precision = "absolute",
                      prec_sens = 5, prec_spec = 5, conf_level = "other", conf_level_other = 90, nonresponse_precision = 0)
    expect_equal(result()$value$n, calc_diagnostic_accuracy(sens = 0.9, spec = 0.85, prevalence = 0.1, prec_sens = 0.05,
                                                                  prec_spec = 0.05, conf_level = 0.9)$n)
  })
  shiny::testServer(mod_agreement_server, args = list(id = "agreement"), {
    session$setInputs(design = "kappa", kappa = 0.6, raters = "2", n_category = "2", conf_width_kappa = 0.2, conf_level_kappa = "95",
                      prop_1 = 30, prop_2 = 70)
    expect_equal(result()$value$n, calc_kappa(kappa = 0.6, n_category = 2, raters = 2, props = c(0.3, 0.7), conf_width = 0.2)$n)
  })
})

test_that("the precision line under a proportion's inputs is in percent, with the same arithmetic as the fraction version", {
  expect_equal(precision_equivalents_pct(0.5, 0.05, "absolute", 0.95),
               "Absolute +/- 5 percentage points = relative +/- 10% of p = 50%: the 95% interval aimed for is about 45% to 55%.")
  expect_match(precision_equivalents_pct(0.2, 0.1, "relative", 0.95, "sensitivity"), "\\+/- 2 percentage points .* 18% to 22%")
  expect_match(precision_equivalents_text(0.2, 0.1, "relative", 0.95, "proportion"), "0.18 to 0.22")   # unchanged
  expect_null(precision_equivalents_pct(NA, 0.05, "absolute", 0.95))
})

test_that("pct_value(quiet = TRUE) gives NULL, not the question, for an unconfirmed value under 1", {
  shiny::testServer(function(input, output, session) NULL, {
    session$setInputs(a = 0.05)
    expect_null(pct_value(input, "a", quiet = TRUE))
    session$setInputs(a = 5); expect_equal(pct_value(input, "a", quiet = TRUE), 0.05)
  })
})

test_that("a margin is in percentage points only when the design compares proportions", {
  # until 31 Dec 2026 every margin of these two calculators was: "margin = -20 percentage points" for a log odds ratio of -0.2
  shown <- function(module, v) .percent_display(module, v$inputs)$margin
  expect_equal(shown("noninferiority", calc_noninferiority_proportions(0.85, 0.65, 0.1)), "10 percentage points")
  expect_equal(shown("tost", calc_tost_proportions(0.5, 0.5, 0.2)), "20 percentage points")
  expect_null(shown("noninferiority", calc_noninferiority_or(pt = 0.4, pc = 0.25, margin = -0.2)))
  expect_null(shown("noninferiority", calc_noninferiority_means(0.2, 0.2, 0.1, 0.05)))
  expect_null(.percent_kind("noninferiority", "margin", list(hr = 1, margin = 0.26, p1 = 0.5, d = 0.8)))
  expect_null(.percent_kind("tost", "margin", list(mean_new = 0, mean_standard = 0, sd = 5, margin = 2)))
  # and no design shows a number above 1 (100%) as a percentage: a sign of an input that is not a proportion
  reg <- module_registry()
  for (k in names(.design_calls)) {
    e <- catalog_entry(k)
    m <- Filter(function(x) identical(x$title, e$nav_target), reg)[[1]]$id
    for (cl in .design_calls[[k]]$calls) for (a in names(cl$args)) {
      if (is.null(.percent_kind(m, a, cl$args)) || !is.numeric(cl$args[[a]])) next
      expect_true(all(abs(cl$args[[a]]) <= 1), label = paste(k, a))
    }
  }
})
