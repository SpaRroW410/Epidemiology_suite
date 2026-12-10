# Home as "Select a task" and the Help menu (docs/ui_teal_plan.md, phase 3, 1 Dec 2026). Nothing that was on Home is lost: what left
# it is on the Help page, and every id the old Home had still exists.

test_that("Home has one search field, four task tiles, the guide panel, Saved work and the chips", {
  html <- as.character(home_panel_ui())
  expect_match(html, "Select a task", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr('id="home_search"', html, fixed = TRUE))), 1)
  expect_equal(lengths(regmatches(html, gregexpr("home-tile card", html, fixed = TRUE))), 4)
  for (t in c("Study planning", "Analysis of existing data", "Outbreak and surveillance", "Field survey methods",
              "Study design selection guide", "Saved work", "calculators, 243 designs", "R package"))
    expect_match(html, t, fixed = TRUE)
  # the guide, Browse, the glossary, the formulas and the versions are no longer on Home
  expect_no_match(html, 'id="home_helper"', fixed = TRUE)
  expect_no_match(html, "design_wizard_freetext", fixed = TRUE)
})

test_that("every button and link id of the old Home still exists (links, tests and the guide use them)", {
  html <- as.character(home_panel_ui())
  for (id in c("home_search", "home_go_wizard", "home_go_browse", "home_go_plan", "home_go_analyze", "home_go_outbreak",
               "home_go_survey", paste0("home_quick_", .home_quick_ids)))
    expect_match(html, sprintf('id="%s"', id), fixed = TRUE, info = id)
})

test_that("each example on a tile is a built catalog design", {
  keys <- .home_example_keys()
  expect_length(keys, 16)
  for (k in keys) expect_true(isTRUE(catalog_entry(k)$built), info = k)
})

test_that("the Help page holds the guide, Browse, the glossary, the formulas and the versions, with the old tab values", {
  html <- as.character(help_panel_ui())
  expect_match(html, 'id="home_helper"', fixed = TRUE)
  for (v in c("Guided questions", "Browse all calculators", "Glossary", "Formulas &amp; LaTeX", "Three versions"))
    expect_match(html, sprintf('data-value="%s"', v), fixed = TRUE, info = v)
  expect_match(html, "design_wizard_freetext", fixed = TRUE)   # the free-text description of the study is still there
})

test_that("the app has the Help menu and its hidden page in the navbar", {
  skip_on_cran() # over 1 s; see helper-slow.R
  skip_if_not_installed("htmltools")
  html <- as.character(htmltools::as.tags(attr(epidemiologysuite_app(lazy = TRUE), "ui_tags")))
  expect_match(html, 'data-value="help_menu"', fixed = TRUE)
  expect_match(html, 'data-value="Help"', fixed = TRUE)
  expect_match(html, 'id="home_helper"', fixed = TRUE)
  # one menu item per tab of the Help page
  for (v in gsub("&", "&amp;", names(.help_tabs), fixed = TRUE)) expect_match(html, sprintf('data-help-tab="%s"', v), fixed = TRUE, info = v)
  expect_match(html, "Study design guide", fixed = TRUE)
})
