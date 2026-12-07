# The Verification table on each calculator's Reference tab is a fixed
# record (R/content_verification.R). These tests keep it honest: every
# calculator has a record, every row is complete, and every value the app is
# said to give is re-computed here and must still come out the same.

ids <- vapply(module_registry(), function(m) m$id, "")
fields <- c("module", "design", "kind", "source", "check", "reference", "app",
            "agree", "call", "value", "tol", "test")

test_that("every calculator has at least one verification row", {
  covered <- unique(vapply(verification_records, `[[`, "", "module"))
  expect_setequal(intersect(covered, ids), ids)
  expect_length(setdiff(covered, ids), 0)
})

test_that("every row is complete, uses a known kind and is plain ASCII", {
  skip_on_cran() # over 1 s; see helper-slow.R
  for (r in verification_records) {
    expect_setequal(names(r), fields)
    expect_true(r$kind %in% names(verification_kinds), info = r$design)
    for (f in c("design", "source", "check", "reference", "app", "agree")) {
      expect_true(nzchar(r[[f]]), info = paste(r$module, f))
      expect_false(grepl("[^ -~]", r[[f]]), info = paste(r$module, f))
    }
    if (r$kind != "none") {
      expect_false(is.na(r$test), info = r$design)
    }
  }
})

test_that("each row's unit-test file exists", {
  for (r in verification_records) {
    if (is.na(r$test)) next
    expect_true(file.exists(test_path(r$test)), info = paste(r$module, r$test))
  }
})

test_that("each recorded app value is what the calculator gives today", {
  n_run <- 0
  for (r in verification_records) {
    if (is.na(r$call)) next
    got <- eval(parse(text = r$call))
    expect_true(is.numeric(got) && length(got) == 1, info = r$call)
    expect_lte(abs(got - r$value), r$tol + 1e-12)
    n_run <- n_run + 1
  }
  # most rows are re-run here; the rest point to slow simulation tests or to
  # checks that need a reference package
  expect_gte(n_run, 75)
})

test_that("every calculator shows its Verification table on the Reference tab", {
  skip_on_cran() # over 1 s; see helper-slow.R
  for (m in module_registry()) {
    html <- as.character(m$ui(m$id))
    expect_match(html, "verification-table", fixed = TRUE, info = m$id)
  }
  html <- as.character(verification_ui("proportion"))
  expect_match(html, "Verification")
  expect_match(html, "Pourhoseingholi")
  expect_match(html, "Published example")
  expect_null(verification_ui("no_such_module"))
})
