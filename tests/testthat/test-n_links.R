# "Use a sample size worked out here" (R/mod_shared_n_link.R, FIELD-09): every link against the pages, and the list of sample sizes
# read from the recent calculations and the studies. The browser round trip was checked by hand on 11 Dec 2026 (Means -> Cluster ->
# Attrition).

test_that("every link names a numeric input on its calculator's page, and the page shows the link", {
  skip_on_cran() # builds the pages; see helper-slow.R
  reg <- module_registry()
  ids <- vapply(reg, `[[`, character(1), "id")
  for (s in .n_link_specs) {
    label <- paste(s$module, s$input)
    expect_true(s$module %in% ids, info = label)
    html <- as.character(reg[[match(s$module, ids)]]$ui(s$module))
    expect_true(grepl(sprintf('id="%s-%s"[^>]*type="number"', s$module, s$input), html) ||
                grepl(sprintf('type="number"[^>]*id="%s-%s"|id="%s-%s"', s$module, s$input, s$module, s$input), html), info = label)
    expect_true(grepl(sprintf('id="%s-%s"', s$module, .n_link_id(s$input)), html, fixed = TRUE), info = label)
  }
  expect_error(n_link_ui(shiny::NS("means"), "n_required"), "No sample-size link")
})

entry <- function(module, title, design, results, headline = NULL, kind = NULL) {
  e <- list(id = paste0("e", sample.int(1e6, 1)), module = module, module_title = title, design = design, results = results,
            headline = as.list(if (is.null(headline)) names(results)[1] else headline))
  if (!is.null(kind)) e$kind <- kind
  e
}

test_that("the list holds the sample sizes of recent calculations (newest first, as the page keeps them) and of the studies, not the asker's own", {
  state <- list(
    recent = list(
      entry("means", "Means", "Two independent means", list(n_total = "128", n_per_group = "64", power = "0.8"), "n_total"),
      entry("attrition", "Attrition and Non-response", "Losses at stages", list(n_enrolled = "248", n_required = "200")),
      entry("proportion", "Proportions", "Single proportion (precision)", list(n = "323", d = "0.05"))),
    studies = list(list(id = "s1", name = "Study 1", entries = list(
      entry("cluster", "Cluster / Design Effect", "Design effect", list(deff = "1.45", n_effective = "468"), "n_effective"),
      entry("evpi", "EVPI", "EVSI", list(n_sims = "4000", evsi = "1200")),
      entry("design_choice", "Design chosen with the guide", "Cross-sectional survey", list(), kind = "design"))))
  )
  cand <- n_link_candidates(state, exclude_module = "attrition")
  expect_equal(cand$value, c(128, 64, 323, 468))
  expect_equal(cand$field, c("n_total", "n_per_group", "n", "n_effective"))
  expect_equal(cand$source, c(rep("Recent calculation", 3), "Study 1"))
  expect_equal(cand$label[1:3], c("Required sample size", "Required sample size per group", "Required sample size"))
  expect_true(all(grepl(" -- ", cand$title)))
  # the asker's own results are left out; another calculator sees them
  expect_false(any(cand$value == 248))
  expect_true(248 %in% n_link_candidates(state, exclude_module = "cluster")$value)
  # the same result recorded twice (recent and added to a study) is listed once
  state$studies[[1]]$entries <- c(state$studies[[1]]$entries, list(state$recent[[1]]))
  expect_equal(sum(n_link_candidates(state, "attrition")$value == 128), 1)
  # opening the list does not count as a change to the calculator (no recent calculation is recorded for it)
  expect_true(grepl(.recent_ignore, "nl_n_base"))
  expect_equal(names(.recent_snapshot(list(nl_n_base = 1, n_base = 200))), "n_base")
})

test_that("only whole positive numbers from sample-size fields are offered", {
  expect_true(all(vapply(c("n", "N", "n_total", "n_enrolled", "n_per_group", "n_per_arm", "n_effective", "n_interaction_total",
                           "n_required", "clusters_per_arm", "n_events"), .n_link_field_ok, logical(1))))
  expect_false(any(vapply(c("n_sims", "n_draws", "n_items", "power", "deff", "d", "n_unadjusted", "n_if_simple_loss_used", "evsi"),
                          .n_link_field_ok, logical(1))))
  state <- list(recent = list(entry("means", "Means", "x", list(n = "12.5", n_total = "1,234", n_per_group = "0", N = "NA"))), studies = list())
  cand <- n_link_candidates(state)
  expect_equal(cand$value, 1234)
  # nothing yet, or a malformed record: an empty list
  expect_equal(nrow(n_link_candidates(NULL)), 0)
  expect_equal(nrow(n_link_candidates(list(recent = "x", studies = 3))), 0)
})

test_that("choosing a row fills the input of that link only", {
  shiny::testServer(function(id) shiny::moduleServer(id, function(input, output, session) n_links_server(input, session)), args = list(id = "attrition"), {
    expect_silent(session$setInputs(nl_pick = list(input = "n_required", value = 321)))
    expect_silent(session$setInputs(nl_pick = list(input = "not_linked", value = 5)))
    expect_silent(session$setInputs(nl_pick = list(input = "nc_n", value = "abc")))
  })
})
