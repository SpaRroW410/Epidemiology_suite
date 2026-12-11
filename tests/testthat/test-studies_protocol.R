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
