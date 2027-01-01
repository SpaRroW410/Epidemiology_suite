# A page's starting values must give a result, whatever number of groups, categories or strata is chosen.

test_that("equal shares add up to 1 for any number of groups", {
  for (d in 2:3) for (k in 2:20) expect_lt(abs(sum(.equal_shares(k, d)) - 1), 1e-9)
  expect_equal(.equal_shares(3), c(0.333, 0.333, 0.334))
})

# the values the server puts in a page's generated fields, set as inputs (percent fields hold percentages)
fill_generated <- function(session, html) {
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  n <- xml2::xml_find_all(doc, "//input[@id]")
  ids <- sub("^.*?-", "", xml2::xml_attr(n, "id"))
  vals <- as.list(as.numeric(xml2::xml_attr(n, "value")))
  do.call(session$setInputs, stats::setNames(vals, ids))
}

test_that("chi-square goodness of fit and independence start with a result", {
  skip_if_not_installed("xml2")
  shiny::testServer(mod_chisq_server, {
    for (k in c(2, 3, 4, 7)) {
      session$setInputs(design = "gof", k_gof = as.character(k), alpha = 5, power = 80)
      fill_generated(session, output$gof_props_ui$html)
      expect_true(result()$ok, label = paste("goodness of fit", k, result()$message))
    }
    for (rc in list(c(2, 2), c(2, 3), c(3, 4))) {
      session$setInputs(design = "independence", rows = as.character(rc[1]), cols = as.character(rc[2]), alpha = 5, power = 80)
      fill_generated(session, output$indep_props_ui$html)
      expect_true(result()$ok, label = paste("independence", paste(rc, collapse = "x"), result()$message))
      expect_lt(result()$value$N, 1000)
    }
  })
})

test_that("a planned contrast starts with a linear trend that gives a result", {
  skip_if_not_installed("xml2")
  shiny::testServer(mod_means_server, {
    for (k in c(2, 3, 4, 7)) {
      session$setInputs(design = "planned_contrast", k_contrast = as.character(k), sigma_contrast = 0.22, alpha = 5, power = 80)
      fill_generated(session, output$contrast_ui$html)
      expect_true(result()$ok, label = paste("contrast", k, result()$message))
    }
  })
})
