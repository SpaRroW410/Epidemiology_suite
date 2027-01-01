# The design-to-function map (R/design_calls_data.R, made by tools/ui-audit/design_calls.R) and ss_code() / the Insert sample-size
# code addin (R/ss_insert.R): CHECKLIST PKG-13, milestone 2.

test_that("every design of the catalog either has code or is listed as app-only, not both", {
  keys <- .home_search_table()$key
  expect_setequal(c(names(.design_calls), names(.design_calls_app_only)), keys)
  expect_length(intersect(names(.design_calls), names(.design_calls_app_only)), 0)
  expect_gt(length(.design_calls), 240)
})

test_that("every call names an exported calc_*() function and only its own arguments", {
  exported <- getNamespaceExports("epidemiologysuite")
  for (k in names(.design_calls)) for (cl in .design_calls[[k]]$calls) {
    expect_true(cl$fun %in% exported && startsWith(cl$fun, "calc_"), label = paste(k, cl$fun))
    f <- names(formals(get(cl$fun, asNamespace("epidemiologysuite"))))
    expect_true(all(names(cl$args) %in% f) || "..." %in% f, label = paste(k, cl$fun, "arguments"))
  }
})

# every finite number of a result, as tools/ui-audit/percent_parity.R records them for the fixture
.dc_numbers <- function(value) {
  x <- rapply(unclass(value), function(v) as.numeric(v), classes = c("numeric", "integer"), how = "unlist")
  if (!length(x)) return(NULL)
  if (is.null(names(x))) names(x) <- seq_along(x)
  names(x) <- make.unique(names(x))
  signif(x[is.finite(x)], 10)
}

test_that("every design's code runs and gives the numbers of the app's page (percent-parity fixture)", {
  skip_on_cran()
  fixture <- utils::read.csv(test_path("fixtures", "percent_parity.csv"), stringsAsFactors = FALSE)
  compared <- 0
  for (k in names(.design_calls)) {
    code <- ss_code(k)
    env <- new.env(parent = globalenv())
    val <- tryCatch(eval(parse(text = code), env), error = function(e) e)
    expect_false(inherits(val, "error"), label = paste(k, if (inherits(val, "error")) conditionMessage(val)))
    row <- .design_calls[[k]]
    e <- catalog_entry(k)
    if (inherits(val, "error") || row$status != "ok" || length(e$also_set)) next
    d <- if (is.na(e$module_input_id)) NA_character_ else e$design_value
    ref <- fixture[fixture$module == row$module & (if (is.na(d)) is.na(fixture$design) else fixture$design %in% d), ]
    if (!nrow(ref) || any(ref$field == "(no result)")) next
    got <- .dc_numbers(val)
    common <- intersect(ref$field, names(got))
    expect_gt(length(common), 0)
    want <- stats::setNames(ref$value, ref$field)[common]
    expect_equal(unname(got[common]), unname(want), tolerance = 1e-8, label = k)
    compared <- compared + 1
  }
  expect_gt(compared, 200)
})

test_that("ss_code() writes runnable code, takes other values, and explains the designs it has no code for", {
  code <- ss_code("two independent means")
  expect_s3_class(code, "ss_code")
  expect_match(code[1], "^# ")
  expect_true(any(grepl("^res <- calc_", code)))
  expect_identical(tail(code, 1), "res")
  res <- eval(parse(text = code), new.env())
  expect_s3_class(res, "ss_result")
  code9 <- ss_code("two independent means", values = list(power = 0.9))
  expect_true(any(grepl("power = 0.9", code9, fixed = TRUE)))
  res9 <- eval(parse(text = code9), new.env())
  expect_gt(res9$n_total, res$n_total)
  expect_error(ss_code("two independent means", values = list(not_an_argument = 1)), "Not an argument")
  expect_error(ss_code("two independent means", values = list(0.9)), "named list")
  expect_error(ss_code(names(.design_calls_app_only)[1]), "Use the app's page")
  expect_output(print(code), "calc_")
})

test_that("argument values are written as R code that gives them back", {
  df <- data.frame(pupils = c(1, 2), `pass rate` = c(0.5, NA), check.names = FALSE)
  m <- matrix(1:6, nrow = 2, dimnames = list(NULL, c("a", "b", "c")))
  for (v in list(df, m, matrix(c(0.1, 0.2, 0.3, 0.4), 2), c(a = 1, b = 2), c("x", "y"), NA_real_, TRUE, 0.05, 1:3)) {
    expect_equal(eval(parse(text = .ss_deparse(v))), v)
  }
  expect_match(.ss_deparse(m), "^matrix\\(")
  expect_match(.ss_deparse(df), "^data\\.frame\\(")
})

test_that("the addin window builds the inputs of a design, rewrites the code as they change and shows the result", {
  key <- "patient_units_within_continuous"
  ui <- .ss_insert_ui(key)
  expect_true(grepl("Insert sample-size code", as.character(ui)))
  shiny::testServer(.ss_insert_server, {
    session$setInputs(pick = key)
    expect_match(output$code, "calc_patient_units_within_continuous(", fixed = TRUE)
    session$setInputs(arg_1_power = "0.9")
    expect_match(output$code, "power = 0.9", fixed = TRUE)
    session$elapse(1000)
    expect_false(grepl("^(Error|Not valid)", output$result))
    session$setInputs(arg_1_power = "0.9 +")
    session$elapse(1000)
    expect_match(output$result, "^Not valid R code")
  })
})
