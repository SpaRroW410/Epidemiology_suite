# Save and reopen a survey sampling plan (FIELD-09, 11 Dec 2026): the settings file round trip.

test_that("Every kind of setting comes back with its type", {
  v <- list(indicator = "proportion", p = 25, d = 5, do_strata = TRUE, N_known = FALSE, strata = "Urban, 25, 48000\nRural, 35, 152000",
            chosen = c("Ward 1", "Ward, 2"), seed = 2026, strata_step4 = "__each__", units = "[Urban]\nA, 100\nB, 200", m = NA_real_,
            p_source = "a \"quoted\" source, with a comma", bogus = 1, method = NULL)
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(.splan_save_table(v), f, row.names = FALSE)
  r <- .splan_read_saved(f)
  expect_setequal(names(r), setdiff(names(v), c("bogus", "method")))
  for (k in names(r)) expect_identical(r[[k]], v[[k]], info = k)
  expect_true(all(names(r) %in% .splan_saved_ids))
})

test_that("A file that is not a saved plan is refused; unknown settings are ignored", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines("a,b\n1,2", f)
  expect_error(.splan_read_saved(f), "not a saved survey sampling plan")
  writeLines("", f)
  expect_error(.splan_read_saved(f), "not a saved survey sampling plan")
  t <- .splan_save_table(list(seed = 1))
  t <- rbind(t, data.frame(input = "system", type = "character", value = "x"))
  utils::write.csv(t, f, row.names = FALSE)
  expect_identical(.splan_read_saved(f), list(seed = 1))
})

test_that("The page has the save and open controls, and every saved setting is an input of the page", {
  html <- as.character(mod_survey_plan_ui("survey_plan"))
  expect_match(html, "survey_plan-save_plan", fixed = TRUE)
  expect_match(html, "survey_plan-open_plan", fixed = TRUE)
  for (i in .splan_saved_ids) expect_match(html, sprintf("id=\"survey_plan-%s\"", i), fixed = TRUE, info = i)
})
