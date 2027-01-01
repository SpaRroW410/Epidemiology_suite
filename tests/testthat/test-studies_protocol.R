test_that("the protocol text gathers the methods paragraphs under protocol headings, with numbered sources", {
  e1 <- study_entry("proportion", "Proportions", calc_proportion_precision(p = 0.3, d = 0.05), proportion_content[["precision"]]); e1$id <- "e1"
  m1 <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), means_content[["single"]]); m1$id <- "m1"
  m2 <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 126, sd = 15), means_content[["single"]]); m2$id <- "m2"
  v <- calc_randomization_list(20, c("A", "B"), c(1, 1), "block", 4, NULL, seed = 1)
  r <- study_entry("randomization", "Randomization List", v, randomization_content[["block"]]); r$id <- "r"
  r$justification <- randomization_methods_text(v)
  st <- list(id = "s1", name = "Trial X", entries = list(e1, m1, r, m2))
  tx <- study_protocol_text(st)
  expect_equal(names(tx$sections), c("sample_size", "randomization", "analysis"))
  # the paragraphs are the entries' own, with the source number at the end
  expect_true(startsWith(tx$sections$sample_size[1], substr(gsub("\\s+", " ", e1$justification), 1, 40)))
  expect_match(tx$sections$sample_size[1], "\\[1\\]$")
  expect_true(any(grepl("\\[1 other scenarios of this calculation", tx$sections$sample_size)))
  expect_true(any(startsWith(tx$sections$randomization, substr(randomization_methods_text(v), 1, 40))))
  expect_match(tx$sections$analysis, "^\\[Statistical analysis:")
  expect_equal(length(tx$refs), length(unique(c(e1$citation, m1$citation, r$citation)[nzchar(c(e1$citation, m1$citation, r$citation))])))
  expect_false("sampling" %in% names(tx$sections))
  # no result for sample size: a placeholder
  only_r <- study_protocol_text(list(id = "s2", name = "R", entries = list(r)))
  expect_match(only_r$sections$sample_size, "^\\[Sample size:")
  expect_equal(.study_protocol_section("survey_plan"), "sampling")
  expect_equal(.study_protocol_section("analyze_2x2"), "analysis")
  expect_equal(.study_protocol_section("logrank"), "sample_size")
  # the Word file
  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  writeBin(study_protocol_docx(st), f)
  txt <- officer::docx_summary(officer::read_docx(f))$text
  expect_equal(txt[1], "Trial X")
  expect_true(all(c("Sample size", "Randomization", "Statistical analysis", "References") %in% txt))
  expect_lt(which(txt == "Sample size"), which(txt == "Randomization"))
  expect_true(any(grepl("^1\\. ", txt)))
})

test_that("the Studies tab offers the protocol text once there is a result", {
  e1 <- study_entry("proportion", "Proportions", calc_proportion_precision(p = 0.3, d = 0.05), proportion_content[["precision"]]); e1$id <- "e1"
  html <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(e1))))
  expect_match(html, "Protocol text (.docx)", fixed = TRUE)
  expect_match(html, "kind: &#39;protocol&#39;", fixed = TRUE)
  empty <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list())))
  expect_match(empty, 'id="studies_protocol"[^>]*disabled', perl = TRUE)
})

# --- the planned analysis from each sample-size design (WB-19, R/content_planned_analysis.R) --------------------------------------

test_that("every hypothesis-test design has a planned-analysis sentence, with a direction its function has", {
  ns <- asNamespace("epidemiologysuite")
  args <- function(f) names(formals(get(f, ns)))
  funs <- unique(unlist(lapply(.design_calls, function(r) if (length(r$calls) == 1) r$calls[[1]]$fun)))
  need <- Filter(function(f) "alpha" %in% args(f) && any(c("power", "beta") %in% args(f)), funs)
  expect_setequal(setdiff(sub("^calc_", "", need), names(.planned_analysis)), c("lqas", "lqas_cluster"))   # a decision rule per area
  expect_true(all(paste0("calc_", names(.planned_analysis)) %in% getNamespaceExports(ns)))
  how <- sub(" .*$", "", .planned_analysis)
  expect_true(all(how %in% c("two", "one", "ask", "any", "each", "fam", "none")))
  asks <- vapply(names(how), function(n) "alternative" %in% args(paste0("calc_", n)), logical(1))
  expect_true(all(asks[how == "ask"]))
  expect_true(all(how[asks] %in% c("ask", "none")))
  # a documented direction of alpha is the one written
  skip_if_not(dir.exists(test_path("..", "..", "man")))
  for (n in names(how)[how %in% c("one", "two")]) {
    f <- test_path("..", "..", "man", paste0("calc_", n, ".Rd"))
    if (!file.exists(f)) next
    a <- grep("item{alpha}", readLines(f), fixed = TRUE, value = TRUE)
    said <- tolower(unlist(regmatches(a, gregexpr("(one|two)-sided", a, ignore.case = TRUE))))   # the first one named
    if (length(said)) expect_equal(how[[n]], sub("-sided", "", said[1]), label = n)
  }
})

test_that("the statistical analysis section names the test, its direction and level, then what is left to state", {
  entry <- function(value, code, content) { e <- study_entry("means", "Means", value, content); e$id <- "m"; e$code <- code; e }
  a <- entry(calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), "calc_means_1s(\n  mu0 = 120,\n  mu1 = 125,\n  sd = 15\n)", means_content[["single"]])
  expect_equal(.planned_analysis_text(a),
               "The mean will be compared with the reference value by a one-sample t test, two-sided at a significance level of 5%.")
  b <- entry(calc_means_1s(mu0 = 120, mu1 = 125, sd = 15, alpha = 0.025, alternative = "greater"), a$code, means_content[["single"]])
  expect_match(.planned_analysis_text(b), "one-sided at a significance level of 2.5%.", fixed = TRUE)
  d <- entry(calc_multiplicity_dunnett_prop(0.3, c(0.45, 0.5), alternative = "one.sided"),
             'calc_multiplicity_dunnett_prop(\n  p_control = 0.3,\n  p_active = c(0.45, 0.5),\n  alternative = "one.sided"\n)',
             multiplicity_content[["dunnett_prop"]])
  expect_match(.planned_analysis_text(d), "Dunnett's critical value.*one-sided at a significance level of 5%")
  tx <- study_protocol_text(list(id = "s", name = "S", entries = list(a)))
  expect_length(tx$sections$analysis, 2)
  expect_match(tx$sections$analysis[2], "^\\[This is the analysis that the sample size assumes")
  # an estimate, a result without code, or an entry of an earlier version: the placeholder as before
  a$code <- NULL
  expect_equal(.planned_analysis_text(a), "")
  a$code <- "calc_proportion_precision(p = 0.3, d = 0.05)"
  expect_match(study_protocol_text(list(id = "s", name = "S", entries = list(a)))$sections$analysis, "^\\[Statistical analysis:")
})
