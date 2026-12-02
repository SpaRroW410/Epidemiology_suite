# "Source of estimate" (docs/ui_teal_plan.md, phase 7): an optional text field under the anticipated proportion, carried into the
# protocol paragraph, the Studies entry and the Word file. Left empty, every one of them reads exactly as before.

src_entry <- function(d, id, source = NULL) {
  e <- study_entry("proportion", "Proportions", calc_proportion_precision(p = 0.3, d = d), proportion_content[["precision"]],
                   source = source)
  e$id <- id
  e
}

test_that("the protocol paragraph is unchanged without a source and gains one sentence with it", {
  r <- calc_proportion_precision(p = 0.5, d = 0.05)
  ct <- proportion_content[["precision"]]
  base <- format_justification(ct$title, r, ct$citation, ct$backend)
  for (empty in list(NULL, "", "   ", NA_character_, character(0))) {
    expect_identical(format_justification(ct$title, r, ct$citation, ct$backend, source = empty), base)
  }
  with_src <- format_justification(ct$title, r, ct$citation, ct$backend, source = "  National health survey 2022. ")
  expect_identical(with_src, sub(". Reference: ", ". Source of the anticipated value: National health survey 2022. Reference: ",
                                 base, fixed = TRUE))
  # one line, ASCII, at most 500 characters
  expect_identical(.source_text("a\nb\tc"), "a b c")
  expect_equal(nchar(.source_text(strrep("x", 600))), 500)
  expect_match(format_justification(ct$title, r, ct$citation, source = "Müller 2019"), "Source of the anticipated value: Mueller 2019.",
               fixed = TRUE)
})

test_that("the Studies entry keeps the source; entries without one, and older entries, are as before", {
  e0 <- src_entry(0.05, "e0")
  e1 <- src_entry(0.05, "e1", source = "Pilot study, 2021")
  expect_identical(e0$source, "")
  expect_identical(e1$source, "Pilot study, 2021")
  expect_match(e1$justification, "Source of the anticipated value: Pilot study, 2021. Reference:", fixed = TRUE)
  expect_false(grepl("Source of the anticipated value", e0$justification, fixed = TRUE))
  # the same calculation with another source is another entry; without a source the key is the one used before
  expect_false(identical(e0$key, e1$key))
  expect_identical(e0$key, prop_key <- study_entry("proportion", "Proportions", calc_proportion_precision(p = 0.3, d = 0.05),
                                                   proportion_content[["precision"]])$key)
  old <- e0; old$source <- NULL
  expect_identical(.study_source(old), "")

  html <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(e1))))
  expect_match(html, "Source of estimate: </strong>\\s*Pilot study, 2021")
  html0 <- as.character(study_view_ui(list(id = "s1", name = "S", note = "", entries = list(old))))
  expect_false(grepl("Source of estimate", html0, fixed = TRUE))
})

test_that("several entries: one source for all is one line, different sources are a column", {
  a <- src_entry(0.05, "a", "Survey A"); b <- src_entry(0.04, "b", "Survey A"); c <- src_entry(0.03, "c", "Survey B")
  same <- .study_table_source(study_table(list(a, b)), list(a, b))
  expect_identical(same$source, "Survey A")
  expect_false("Source of estimate" %in% names(same$table))
  diff <- .study_table_source(study_table(list(a, c)), list(a, c))
  expect_identical(diff$source, "")
  expect_identical(diff$table[["Source of estimate"]], c("Survey A", "Survey B"))
  none <- .study_table_source(study_table(list(src_entry(0.05, "x"), src_entry(0.04, "y"))), list(src_entry(0.05, "x"), src_entry(0.04, "y")))
  expect_identical(none$table, study_table(list(src_entry(0.05, "x"), src_entry(0.04, "y")))$table)

  skip_if_not_installed("officer")
  f <- tempfile(fileext = ".docx"); on.exit(unlink(f))
  writeBin(study_docx(list(id = "s1", name = "S", entries = list(src_entry(0.05, "e1", "Pilot study, 2021")))), f)
  txt <- officer::docx_summary(officer::read_docx(f))$text
  expect_true("Source of estimate: Pilot study, 2021" %in% txt)
  expect_true(any(grepl("Source of the anticipated value: Pilot study, 2021. Reference:", txt, fixed = TRUE)))
  writeBin(study_docx(list(id = "s1", name = "S", entries = list(a, c))), f)
  s <- officer::docx_summary(officer::read_docx(f))
  expect_true(all(c("Source of estimate", "Survey A", "Survey B") %in% s$text[s$content_type == "table cell"]))
  writeBin(study_docx(list(id = "s1", name = "S", entries = list(src_entry(0.05, "e0")))), f)
  expect_false(any(grepl("Source of", officer::docx_summary(officer::read_docx(f))$text, fixed = TRUE)))
})

test_that("Proportions: each design's source field reaches the protocol text; empty leaves it unchanged", {
  html <- as.character(mod_proportion_ui("proportion"))
  for (d in c("precision", "single", "two_sample", "posthoc_pairwise")) {
    expect_match(html, sprintf('id="proportion-source_%s"', d), fixed = TRUE)
  }
  expect_match(html, "Source of estimate (included in protocol text)", fixed = TRUE)
  shiny::testServer(mod_proportion_server, args = list(id = "proportion"), {
    session$setInputs(design = "precision", p_precision = 50, error_precision = "absolute", d_choice = "5", conf_level = "95",
                      nonresponse_precision = 0, N_precision = NA, source_precision = "")
    base <- output$justification_text
    expect_false(grepl("Source of the anticipated value", base, fixed = TRUE))
    session$setInputs(source_precision = "National health survey 2022")
    expect_identical(output$justification_text,
                     sub(". Reference: ", ". Source of the anticipated value: National health survey 2022. Reference: ", base, fixed = TRUE))
    # another design's field is not used
    session$setInputs(design = "single", p0 = 20, p1_single = 30, alpha = 5, power = 80, alternative = "two.sided", source_single = "")
    expect_false(grepl("Source of the anticipated value", output$justification_text, fixed = TRUE))
    session$setInputs(source_single = "Registry data")
    expect_match(output$justification_text, "Source of the anticipated value: Registry data. Reference:", fixed = TRUE)
  })
})

test_that("recent calculations start only on a change of an input the calculator already had (not on inputs added later)", {
  # R/mod_studies.R, study_capture_server(): the snapshot taken when the calculator's server starts, and the comparison with it.
  # (The whole path, a change in the browser recorded a few seconds later, is in test-ui_studies.R.)
  base <- .recent_snapshot(list(d = 5, design = "precision", export_acc = "export", study_target = "s1", curves_acc = NULL))
  expect_identical(names(base), c("d", "design"))
  now <- list(d = 5, design = "precision", other = 1, `p_precision` = 50)   # inputs added later
  expect_false(.recent_changed(base, function(n) now[[n]]))
  now$d <- 4
  expect_true(.recent_changed(base, function(n) now[[n]]))
  # the observer reads only the snapshot's inputs, so another calculator's inputs do not wake it
  seen <- character()
  .recent_changed(base, function(n) { seen <<- c(seen, n); base[[n]] })
  expect_identical(seen, c("d", "design"))
})
