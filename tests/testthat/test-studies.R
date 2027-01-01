# Studies (R/mod_studies.R): entries, grouping into tables, the record sent back by the page, and the Studies tab's drawing.

prop_entry <- function(d, id) {
  e <- study_entry("proportion", "Proportions", calc_proportion_precision(p = 0.3, d = d), proportion_content[["precision"]])
  e$id <- id
  e
}

test_that("an entry carries the result as shown: inputs, headline, formula, citation, paragraph, and a key for the same calculation", {
  e <- prop_entry(0.05, "e1")
  expect_equal(e$module, "proportion")
  expect_equal(e$results$n, "323")
  expect_true("n" %in% unlist(e$headline))
  expect_equal(e$inputs$d, "5 percentage points")   # shown in percent since phase 6; the result keeps 0.05
  expect_equal(e$inputs$p, "30%")
  expect_true(nzchar(e$formula_latex))
  expect_equal(e$citation, proportion_content[["precision"]]$citation)
  expect_match(e$justification, "this app's calculation gives")
  expect_equal(e$version, .release_label)
  expect_identical(e$key, prop_entry(0.05, "e9")$key)
  expect_false(identical(e$key, prop_entry(0.04, "e2")$key))
  expect_match(study_entry_summary(e), "^Proportions -- .*: n = 323")
})

test_that("warnings travel with the entry and empty or list fields are left out", {
  x <- calc_proportion_precision(p = 0.05, d = 0.03)
  e <- study_entry("proportion", "Proportions", x, proportion_content[["precision"]])
  expect_gt(length(x$precision_notes), 0)
  expect_equal(length(e$notes), length(x$precision_notes))
  expect_false("N" %in% names(e$results))      # NULL in the result
  expect_false("precision_notes" %in% names(e$results))
})

test_that("repeated use of one design is one table: the inputs that changed as columns, the others listed once", {
  g <- list(prop_entry(0.05, "e1"), prop_entry(0.04, "e2"), prop_entry(0.03, "e3"))
  tb <- study_table(g)
  expect_equal(names(tb$table)[1:2], c("#", "d"))
  expect_equal(tb$table$d, c("5 percentage points", "4 percentage points", "3 percentage points"))   # percent since phase 6
  expect_true("n" %in% names(tb$table))
  expect_equal(tb$table$n[1], "323")
  expect_true(all(c("p", "conf_level") %in% names(tb$constant)))
  expect_false("d" %in% names(tb$constant))
})

test_that("entries are grouped by calculator and design in the order first added", {
  m <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), means_content[["single"]]); m$id <- "e3"
  gs <- study_groups(list(prop_entry(0.05, "e1"), m, prop_entry(0.04, "e2")))
  expect_length(gs, 2)
  expect_length(gs[[1]], 2)
  expect_equal(gs[[2]][[1]]$module, "means")
  expect_length(study_groups(list()), 0)
})

test_that("the record sent back by the page is checked: malformed studies and entries are dropped, nothing gives three empty studies", {
  blank <- studies_normalize(NULL)
  expect_equal(vapply(blank$studies, `[[`, "", "id"), c("s1", "s2", "s3"))
  e <- prop_entry(0.05, "e1")
  bad <- e; bad$id <- "e1\"><script>"
  st <- studies_normalize(list(studies = list(list(id = "s1", name = "Survey", entries = list(e, bad, "x")),
                                               list(id = "bad id!", name = "x", entries = list())),
                               recent = list(e, list(id = "r1"))))
  expect_length(st$studies, 1)
  expect_equal(st$studies[[1]]$name, "Survey")
  expect_length(st$studies[[1]]$entries, 1)
  expect_length(st$recent, 1)
})

test_that("the Studies tab draws a table, a single result, references, and escapes what came from the page", {
  e1 <- prop_entry(0.05, "e1"); e2 <- prop_entry(0.04, "e2")
  e3 <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), means_content[["single"]]); e3$id <- "e3"
  html <- as.character(study_view_ui(list(id = "s1", name = "Study <b>1</b>", entries = list(e1, e2, e3))))
  expect_match(html, "3 result(s) from 2 calculator design(s)", fixed = TRUE)
  expect_match(html, "<table", fixed = TRUE)
  expect_match(html, "Same in every row", fixed = TRUE)
  expect_match(html, "References", fixed = TRUE)
  expect_false(grepl("<b>1</b>", html, fixed = TRUE))
  expect_match(html, "esStudies.remove(&quot;s1&quot;, &quot;e3&quot;)", fixed = TRUE)
  expect_match(as.character(study_view_ui(list(id = "s2", name = "Study 2", entries = list()))), "Nothing added yet")
  expect_match(as.character(recent_view_ui(list(e1))), "esStudies.addFromRecent(&quot;e1&quot;", fixed = TRUE)
  expect_match(as.character(recent_view_ui(list())), "No calculations yet")
})

test_that("every calculator that exports a result also offers Add to study, and the app has the Studies tab and script", {
  skip_on_cran() # over 1 s; see helper-slow.R
  html <- as.character(export_controls_ui(NS("proportion")))
  expect_match(html, 'id="proportion-study_target"', fixed = TRUE)
  expect_match(html, "esStudies.request(&quot;proportion-study_add&quot;", fixed = TRUE)
  ui <- as.character(attr(epidemiologysuite_app(lazy = FALSE), "ui_tags"))
  expect_match(ui, 'data-value="Studies"', fixed = TRUE)
  expect_match(ui, "es_studies_v1", fixed = TRUE)
  expect_match(ui, "sessionStorage", fixed = TRUE)
})

test_that("JavaScript string literals are quoted safely", {
  expect_equal(.study_js_str("a\"b"), "\"a\\\"b\"")
  expect_equal(.study_js_str("</script>"), "\"\\u003c/script>\"")
})

# --- R code of a study (CHECKLIST PKG-13, milestone 4) -----------------------------------------------------------------------------

test_that("a result calculated in the app keeps its call; one changed afterwards has none", {
  shiny::testServer(function(input, output, session) {}, {
    x <- calc_means_1s(mu0 = 120, mu1 = 125, sd = 15, power = 0.9)
    y <- do.call(calc_multiplicity_means_1s, list(mu0 = 0, mu1 = 0.5, sd = 1, m = 3))   # fields set after new_ss_result()
    for (i in 1:60) calc_means_1s(mu0 = 120, mu1 = 125 + i, sd = 15)                    # a sensitivity curve
    code <- .ss_call_text(.ss_call_find(x, session))
    expect_match(code, "^calc_means_1s\\(")
    expect_equal(eval(parse(text = code)), x)
    expect_equal(eval(parse(text = .ss_call_text(.ss_call_find(y, session)))), y)
    x$n <- x$n + 1
    expect_null(.ss_call_find(x, session))
    expect_equal(.ss_call_text(NULL), "")
  })
  expect_null(.ss_call_find(calc_means_1s(mu0 = 120, mu1 = 125, sd = 15)))   # outside a session nothing is kept
})

test_that("a page's result is found again as code, with the inputs as entered", {
  shiny::testServer(mod_case_control_server, {
    session$setInputs(design = "unmatched", p0 = 15, effect_as = "or", OR = 2.2, ratio = 3, alpha = 5, power = 80, alternative = "two.sided", N = NA)
    expect_true(result()$ok)
    code <- .ss_call_text(.ss_call_find(result()$value, session))
    expect_equal(eval(parse(text = code))$n_case, 99)
  })
})

test_that("a study's results are one script that runs; a result without a call is named in a comment", {
  e1 <- prop_entry(0.05, "e1"); e1$code <- "calc_proportion_precision(\n  p = 0.3,\n  d = 0.05\n)"
  e2 <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), means_content[["single"]]); e2$id <- "e2"
  st <- list(id = "s1", name = "Two\nlines </pre>", entries = list(e1, e2))
  code <- study_code(st)
  env <- new.env()
  eval(parse(text = sub("library(epidemiologysuite)", "", code, fixed = TRUE)), env)
  expect_equal(env$res1$n, 323)
  expect_false(exists("res2", env, inherits = FALSE))
  expect_match(code, "no single function call", fixed = TRUE)
  html <- as.character(study_view_ui(st))
  expect_match(html, "Copy as R code", fixed = TRUE)
  expect_false(grepl("lines </pre>", html, fixed = TRUE))
  expect_equal(study_code(list(id = "s2", name = "x", entries = list(e2))), "")
  expect_false(grepl("Copy as R code", as.character(study_view_ui(list(id = "s2", name = "x", entries = list(e2)))), fixed = TRUE))
})

# --- phase S-3: readable names, design choices, notes ---------------------------------------------------------------------------

test_that("names that mean one thing everywhere get a label; names whose meaning depends on the calculator only where it is known", {
  skip_on_cran() # over 1 s; see helper-slow.R
  expect_equal(.study_label("alpha"), "Significance level (alpha)")
  expect_equal(.study_label("conf_level"), "Confidence level (conf_level)")
  expect_equal(.study_label("n", kind = "result"), "Sample size (n)")
  # d, p1, r, sd1: different meanings in different calculators, so no label unless the calculator says
  for (nm in c("d", "p1", "r", "sd1", "k", "unknown_name")) expect_equal(.study_label(nm), nm)
  expect_equal(.study_label("d", "proportion"), "Margin of error (absolute) (d)")
  expect_equal(.study_label("p", "proportion"), "Expected proportion (p)")
  expect_equal(.study_label("p1", "cohort"), "Risk in the exposed group (p1)")
  expect_equal(.study_label("pE", "logrank"), "Event probability, experimental group (pE)")
  expect_equal(.study_label("pE", "case_control"), "Probability of exposure (pE)")
  # STUDY-08: more calculators; the same name still means different things in different ones, and "k" stays unlabelled as a result
  expect_equal(.study_label("beta", "mendelian"), "Causal effect, SD of outcome per SD of exposure (beta)")
  expect_equal(.study_label("beta", "simon"), "Type II error rate (beta)")
  expect_equal(.study_label("beta"), "beta")
  expect_equal(.study_label("n", "pilot"), "Pilot sample size per arm (n)")
  expect_equal(.study_label("rho", "its"), "Autocorrelation (rho)")
  expect_equal(.study_label("rho", "cluster"), "Intracluster correlation (rho)")
  expect_equal(.study_label("heterogeneity", "tsa"), "Anticipated heterogeneity between trials (heterogeneity)")
  expect_equal(.study_label("n_total_adjusted", kind = "result"), "Heterogeneity-adjusted information size (n_total_adjusted)")
  expect_equal(.study_label("k", kind = "result"), "k")
  # every labelled name is an argument of one of the calculator's own functions
  ns <- asNamespace("epidemiologysuite"); fns <- grep("^calc_", ls(ns), value = TRUE)
  more_files <- list(group_sequential = c("lan_demets", "blinded_ssr"), longitudinal = "mmrm_patterns", logistic = "multinomial")   # calculators whose functions span files (calc_*.R)
  for (id in names(.study_labels_module)) {
    f <- file.path(testthat::test_path("..", ".."), "R", paste0("calc_", c(id, more_files[[id]]), ".R"))
    if (!file.exists(f[1])) next
    src <- unlist(lapply(f[file.exists(f)], readLines, warn = FALSE))
    mine <- fns[vapply(fns, function(x) any(grepl(paste0("^", x, " <- function"), src)), TRUE)]
    args <- unique(unlist(lapply(mine, function(x) names(formals(get(x, ns))))))
    expect_equal(setdiff(names(.study_labels_module[[id]]), args), character(0), info = id)
  }
  expect_equal(names(.study_relabel(list(alpha = "0.05", zz = "1"))), c("Significance level (alpha)", "zz"))
  # Survey Sample Selection (its functions are in calc_survey.R): every labelled name is an argument of one of them
  sel <- unique(unlist(lapply(c("calc_survey_select_srs", "calc_survey_select_systematic", "calc_survey_select_pps", "calc_survey_epi_clusters", "calc_survey_select_two_stage"),
                              function(x) names(formals(get(x, ns))))))
  expect_equal(setdiff(names(.study_labels_module$survey_selection), sel), character(0))
  expect_equal(.study_label("per_cluster", "survey_selection"), "Subjects per cluster (per_cluster)")
  # every per-calculator entry names a real calculator
  ids <- vapply(module_registry(), `[[`, character(1), "id")
  expect_true(all(names(.study_labels_module) %in% ids))
})

test_that("a design choice from the guide is its own kind of entry: first in the tab and in the Word file, not in a table", {
  d <- study_design_entry("Two independent proportions", list(list(question = "What is the outcome?", answer = "Yes / no", confidence = "High"),
                                                            list(question = "How many groups?", answer = "Two")),
                          "Proportions: Two independent proportions")
  d$id <- "e9"
  expect_true(.study_is_design(d))
  expect_true(d$trail[[1]]$auto); expect_false(d$trail[[2]]$auto)
  expect_match(study_entry_summary(d), "^Design chosen with the guide: Two independent proportions")
  e1 <- prop_entry(0.05, "e1")
  expect_length(study_groups(list(d, e1)), 1)
  html <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(e1, d))))
  expect_match(html, "How the design was chosen", fixed = TRUE)
  expect_match(html, "1 result(s) from 1 calculator design(s).", fixed = TRUE)
  expect_match(html, "1 design choice(s) from the guide.", fixed = TRUE)
  expect_match(html, "suggested from the description", fixed = TRUE)
  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  writeBin(study_docx(list(id = "s1", name = "S", note = "Pilot in two districts.", entries = list(e1, d))), f)
  txt <- officer::docx_summary(officer::read_docx(f))$text
  expect_true("How the design was chosen" %in% txt)
  expect_true("Notes: Pilot in two districts." %in% txt)
  expect_true(any(grepl("^What is the outcome\\? Yes / no \\(suggested from the description\\)$", txt)))
  expect_true("Calculator: Proportions: Two independent proportions" %in% txt)
  expect_lt(which(txt == "How the design was chosen"), which(grepl("^1\\. Proportions", txt)))
})

test_that("notes on results reach the tab and the Word file, as a Comment line or a Comment column", {
  e1 <- prop_entry(0.05, "e1"); e1$note <- "Lower bound of the budget"
  e2 <- prop_entry(0.04, "e2"); e2$note <- ""
  html <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(e1, e2))))
  expect_match(html, "Lower bound of the budget", fixed = TRUE)
  expect_match(html, "esStudies.note(&quot;s1&quot;, &quot;e1&quot;", fixed = TRUE)
  expect_match(html, "esStudies.moveRow(&quot;s1&quot;, &quot;e2&quot;, -1)", fixed = TRUE)
  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  writeBin(study_docx(list(id = "s1", name = "S", entries = list(e1, e2))), f)
  s <- officer::docx_summary(officer::read_docx(f))
  cells <- s$text[s$content_type == "table cell"]
  expect_true(all(c("Comment", "Lower bound of the budget") %in% cells))
  m <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), means_content[["single"]]); m$id <- "e3"; m$note <- "From the 2019 survey"
  writeBin(study_docx(list(id = "s1", name = "S", entries = list(m))), f)
  expect_true("Comment: From the 2019 survey" %in% officer::docx_summary(officer::read_docx(f))$text)
})

test_that("section moves are offered between calculator sections, and the study note survives the record from the page", {
  m <- study_entry("means", "Means", calc_means_1s(mu0 = 120, mu1 = 125, sd = 15), means_content[["single"]]); m$id <- "e3"
  html <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(prop_entry(0.05, "e1"), m))))
  expect_match(html, "Move section down", fixed = TRUE)
  expect_match(html, "Move section up", fixed = TRUE)
  expect_match(html, "esStudies.moveSection(&quot;s1&quot;, &quot;proportion\\r", fixed = TRUE)
  st <- studies_normalize(list(studies = list(list(id = "s1", name = "S", note = "keep me", entries = list()))))
  expect_equal(st$studies[[1]]$note, "keep me")
})

test_that("the guide's last step offers Add this design choice", {
  node <- Filter(function(n) isTRUE(n$terminal), design_nodes)[[1]]
  html <- as.character(.render_design_terminal(node, list()))
  expect_match(html, 'id="design_wizard_study_target"', fixed = TRUE)
  expect_match(html, "esStudies.request(&#39;design_wizard_study_add&#39;", fixed = TRUE)
})

test_that("the randomization list and survey selection offer Add to study, with their own methods paragraph", {
  for (m in c("randomization", "survey_selection")) {
    html <- as.character(get(paste0("mod_", m, "_ui"))(m))
    expect_match(html, sprintf('id="%s-study_target"', m), fixed = TRUE)
  }
  v <- calc_randomization_list(20, c("A", "B"), c(1, 1), "block", 4, NULL, seed = 1)
  e <- study_entry("randomization", "Randomization List", v, randomization_content[["block"]])
  expect_equal(e$inputs$seed, "1")
  expect_true(nzchar(randomization_methods_text(v)))
})

test_that("the guide says when nothing in a description could be matched, and clears it on the next answer", {
  shiny::testServer(function(input, output, session) design_wizard_server(input, output, session), {
    session$setInputs(design_wizard_freetext = "My research is about young people in our town")
    session$setInputs(design_wizard_parse = 1)
    expect_match(as.character(output$design_wizard_trace$html), "Nothing in this description could be matched")
    session$setInputs(design_wizard_freetext = "Prevalence of anaemia among adolescent girls in a district")
    session$setInputs(design_wizard_parse = 2)
    expect_false(grepl("Nothing in this description", as.character(output$design_wizard_trace$html)))
    expect_match(as.character(output$design_wizard_trace$html), "A proportion / prevalence")
  })
})

test_that("each section of the tab and of the Word file names the sidebar group of its calculator (remap step 2)", {
  e1 <- prop_entry(0.05, "e1")
  html <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(e1))))
  expect_match(html, "Estimate: Surveys and Descriptive Studies", fixed = TRUE)
  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  writeBin(study_docx(list(id = "s1", name = "S", note = "", entries = list(e1))), f)
  txt <- officer::docx_summary(officer::read_docx(f))$text
  i <- which(grepl("^1\\. Proportions", txt))
  expect_equal(txt[i + 1], "Estimate: Surveys and Descriptive Studies")
})

test_that("tools that analyze data lead their entry and paragraph with their findings, not a count (STUDY-10)", {
  e <- study_entry("analyze_dx", "Diagnostic Test Evaluation", calc_analyze_dx_single(670, 202, 74, 640), analyze_dx_content$single)
  expect_equal(unlist(e$headline), c("sensitivity", "specificity"))
  expect_match(e$justification, "gives sensitivity = 90.05%, specificity = 76.01%", fixed = TRUE)
  e <- study_entry("analyze_std", "Standardization and SMR", calc_analyze_smr(10, 8), analyze_std_content$smr)
  expect_equal(unlist(e$headline)[1], "smr")
  e <- study_entry("survey_weights", "Survey Weights", calc_survey_effective_n(c(1, 2, 3, 4)), survey_weights_content$kish)
  expect_equal(unlist(e$headline), c("effective_sample_size", "design_effect_weighting"))
  # a planning calculator is unchanged
  e <- study_entry("lqas", "LQAS", calc_lqas(0.8, 0.5), lqas_content$standard)
  expect_equal(unlist(e$headline), "n")
  # every listed tool exists
  ids <- vapply(module_registry(), `[[`, character(1), "id")
  expect_true(all(names(.study_headline_module) %in% ids))
  # their labels are arguments of their own functions (their files are not named after the calculator, so the general check skips them)
  ns <- asNamespace("epidemiologysuite")
  args_of <- function(fs) unique(unlist(lapply(fs, function(x) names(formals(get(x, ns))))))
  fns <- list(analyze_dx = c("calc_analyze_dx_single", "calc_analyze_dx_combined"),
              analyze_std = c("calc_analyze_dsr", "calc_analyze_indirect", "calc_analyze_smr"),
              survey_weights = c("calc_survey_weights", "calc_survey_effective_n", "calc_survey_rake", "calc_survey_response_rates", "calc_survey_estimate"))
  for (id in names(fns)) expect_equal(setdiff(names(.study_labels_module[[id]]), args_of(fns[[id]])), character(0), info = id)
})

test_that("an argument that itself calls a calculator: each result has its own code, and nothing is evaluated over and over", {
  # Kruskal-Wallis with Cohen's f from group means: effect_f_value() calls calc_es_f() while calc_kruskal_wallis() is running. Until
  # 1 Jan 2027 the recorder went round some 590 times (a minute on R 4.6) and kept calc_es_f()'s result as calc_kruskal_wallis().
  times <- 0
  server <- function(id) moduleServer(id, function(input, output, session) {
    f_of <- function() { times <<- times + 1; calc_es_f(means = c(10, 12, 14), sd = 5) }
    r <- reactive(calc_kruskal_wallis(k = 3, f = f_of()$f))
  })
  testServer(server, args = list(id = "m"), {
    v <- r()
    expect_lte(times, 2)
    found <- .ss_call_find(v, session)
    expect_equal(found$fun, "calc_kruskal_wallis")
    expect_equal(eval(parse(text = .ss_call_text(found))), v)
    expect_true(all(vapply(session$userData[[paste0(".ss_calls_", session$ns(""))]], function(x) x$fun, "") %in% c("calc_kruskal_wallis", "calc_es_f")))
    es <- .ss_call_find(f_of(), session)
    expect_equal(es$fun, "calc_es_f")
    expect_false(.ss_recording$on)
  })
})

test_that("Simon's two designs are in the study entry, each number with its name", {
  e <- study_entry("simon", "Simon Two-Stage", calc_simon(0.2, 0.4), simon_content$ph2simon)
  expect_match(e$results$minimax, "(r1 3, n1 19, r 10, n 36, EN 28.26", fixed = TRUE)
  expect_match(e$results$optimal, "n 37", fixed = TRUE)
  expect_match(e$justification, "minimax = (r1 3, n1 19", fixed = TRUE)
})
