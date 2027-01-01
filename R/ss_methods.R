# The methods sentence for a calculation written as code (CHECKLIST PKG-13, docs/rstudio_addin_plan.md, milestone 3): the
# sentence the app's Studies tab writes ("For the ... design, this app's calculation gives ... Reference: ..."), for a calc_*() call
# in a script. The design's title and citation are those of the app's page that makes the same call (R/design_calls_data.R).

#' Methods sentence for a calculation
#'
#' Runs a `calc_*()` call and writes the sentence for a methods section that the app's Studies tab writes for the same
#' calculation: the design, the result, the inputs it assumes, and the reference for the formula. The design and the reference are
#' those of the app's page that makes this call; when several pages use the same function, the one whose settings (such as
#' `design = "icc"`) agree with the call is used, or the one named in `calculator`. The *Methods sentence for the selected call*
#' addin ([ss_methods_addin()]) does the same for a call selected in a script.
#'
#' @param call A call to an exported `calc_*()` function, e.g. `calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2)`, or an
#'   assignment of one (`res <- calc_...(...)`). It is evaluated in the calling environment.
#' @param calculator Optional design key from [ss_find()] or a few words: the page whose design and reference to use.
#' @return The sentence, a character string.
#' @examples
#' ss_methods(calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2))
#' @export
ss_methods <- function(call, calculator = NULL) {
  .ss_methods_expr(substitute(call), parent.frame(), calculator)
}

# The function a call names (calc_x(...) or epidemiologysuite::calc_x(...)), after taking the right side of an assignment
.ss_call_parts <- function(expr) {
  if (is.call(expr) && (identical(expr[[1]], as.name("<-")) || identical(expr[[1]], as.name("=")))) expr <- expr[[3]]
  if (!is.call(expr)) stop("Give a call to a calc_*() function, e.g. calc_means_2s_indep(mu1 = 12.5, mu2 = 11.5, sd = 2).", call. = FALSE)
  head <- expr[[1]]
  fun <- if (is.name(head)) as.character(head)
         else if (is.call(head) && as.character(head[[1]]) %in% c("::", ":::")) as.character(head[[3]]) else ""
  if (!startsWith(fun, "calc_") || !fun %in% getNamespaceExports("epidemiologysuite")) {
    stop("'", if (nzchar(fun)) fun else deparse(head)[1], "' is not one of this package's calc_*() functions.", call. = FALSE)
  }
  list(expr = expr, fun = fun)
}

# The design key whose page makes a call to `fun` with settings closest to `args` (evaluated arguments of the call)
.ss_methods_key <- function(fun, args) {
  keys <- names(.design_calls)[vapply(.design_calls, function(r) !is.null(r$text) && any(vapply(r$calls, `[[`, "", "fun") == fun), logical(1))]
  if (!length(keys)) return(NULL)
  score <- vapply(keys, function(k) {
    stored <- Filter(function(cl) cl$fun == fun, .design_calls[[k]]$calls)[[1]]$args
    sum(vapply(names(args), function(a) {
      v <- args[[a]]
      (is.character(v) || is.logical(v)) && length(v) == 1 && !is.null(stored[[a]]) && identical(stored[[a]], v)
    }, logical(1)))
  }, numeric(1))
  keys[which.max(score)]
}

.ss_methods_expr <- function(expr, env, calculator = NULL) {
  parts <- .ss_call_parts(expr)
  value <- eval(parts$expr, env)
  if (!inherits(value, "ss_result")) stop(parts$fun, "() did not return a result of class ss_result.", call. = FALSE)
  key <- if (!is.null(calculator)) .resolve_calculator(calculator, verb = "Design") else {
    mc <- match.call(get(parts$fun, asNamespace("epidemiologysuite")), parts$expr)
    args <- lapply(as.list(mc)[-1], function(a) tryCatch(eval(a, env), error = function(e) NULL))
    .ss_methods_key(parts$fun, args)
  }
  text <- if (!is.null(key)) .design_calls[[key]]$text
  if (is.null(text)) {
    stop("No page of the app uses ", parts$fun, "() with a reference to cite",
         if (!is.null(key)) paste0(" ('", key, "')"), "; give calculator = , or use ss_text() with your own design name and citation.",
         call. = FALSE)
  }
  # the results the page reports first, for the tools whose findings are not a sample size (.study_headline_fields())
  format_justification(text$title, value, text$citation, text$backend, headline = .study_headline_fields(.design_calls[[key]]$module, names(value)))
}

#' RStudio / Positron addin: methods sentence for the selected call
#'
#' Runs the `calc_*()` call selected in the open script (or the call on the cursor's line when nothing is selected) and inserts
#' its methods sentence ([ss_methods()]) as comment lines below it. It appears under *Addins* as "Methods sentence for the
#' selected call".
#'
#' @return The sentence, invisibly. In RStudio or Positron only.
#' @examples
#' if (interactive()) ss_methods_addin()
#' @export
ss_methods_addin <- function() {
  if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
    stop("This addin works in RStudio or Positron; elsewhere use ss_methods(calc_...(...)).", call. = FALSE)
  }
  ctx <- rstudioapi::getSourceEditorContext()
  sel <- ctx$selection[[1]]
  text <- sel$text
  end_row <- sel$range$end[["row"]]
  if (!nzchar(trimws(text))) text <- ctx$contents[[sel$range$start[["row"]]]]
  sentence <- tryCatch({
    exprs <- parse(text = text)
    if (length(exprs) != 1) stop("Select one calc_*() call.", call. = FALSE)
    .ss_methods_expr(exprs[[1]], globalenv())
  }, error = function(e) {
    message("Methods sentence: ", conditionMessage(e))
    NULL
  })
  if (is.null(sentence)) return(invisible(NULL))
  lines <- paste0("# ", strwrap(sentence, width = 100))
  rstudioapi::insertText(rstudioapi::document_position(end_row + 1, 1), paste0(paste(lines, collapse = "\n"), "\n"), id = ctx$id)
  invisible(sentence)
}
