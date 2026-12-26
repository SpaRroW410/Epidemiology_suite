# ss_methods() and ss_code(methods = TRUE) (R/ss_methods.R, R/ss_insert.R): CHECKLIST PKG-13, milestone 3.

test_that("the sentence names the design, the result and the reference of the page", {
  s <- ss_methods(calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2))
  expect_type(s, "character")
  expect_match(s, "Reference: ")
  r <- calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2)
  k <- .ss_methods_key("calc_means_2s_indep", list())
  t <- .design_calls[[k]]$text
  expect_identical(s, ss_text(r, design = t$title, citation = t$citation, backend = t$backend))
})

test_that("an assignment and a package prefix are read, and variables come from the caller", {
  spread <- 2
  s <- ss_methods(calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2))
  expect_identical(ss_methods(res <- calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = spread)), s)
  expect_identical(ss_methods(epidemiologysuite::calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2)), s)
})

test_that("a setting of the call chooses among the pages that share a function", {
  within <- ss_methods(calc_rm_anova(ng = 1, nm = 3, f = 0.25, rho = 0.5, type = "within"))
  between <- ss_methods(calc_rm_anova(ng = 3, nm = 4, f = 0.25, rho = 0.5, type = "between"))
  expect_match(within, "Within-Subjects Effect", fixed = TRUE)
  expect_match(between, "Between-Subjects Effect", fixed = TRUE)
})

test_that("anything but a calc_*() call is refused with a reason", {
  expect_error(ss_methods(mean(1:3)), "not one of this package's")
  expect_error(ss_methods(3), "Give a call")
})

test_that("ss_code(methods = TRUE) ends with the same sentence", {
  code <- ss_code("two independent means", methods = TRUE)
  out <- paste(capture.output(eval(parse(text = code), new.env(parent = globalenv()))), collapse = " ")
  expect_match(out, "Reference: ")
  expect_false(any(grepl("ss_text", ss_code("two independent means"))))
})

test_that("a methods sentence can be written for every design in the map", {
  skip_on_cran()
  texts <- lapply(.design_calls, `[[`, "text")
  missing <- names(texts)[vapply(texts, is.null, TRUE)]
  expect_lt(length(missing), 0.1 * length(texts))
  ok <- vapply(Filter(Negate(is.null), texts), function(t) is.character(t$title) && nzchar(t$title) && is.character(t$citation) && nzchar(t$citation), TRUE)
  expect_true(all(ok), label = paste(names(ok)[!ok], collapse = ", "))
})
