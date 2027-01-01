# R code for a design, as the app computes it (CHECKLIST PKG-13, docs/rstudio_addin_plan.md, milestone 2): ss_code() writes the
# calc_*() call of a design with the app's default inputs, and the *Insert sample-size code* addin lets the inputs be changed,
# shows the result as they change, and inserts the code at the cursor. The calls come from R/design_calls_data.R, made by
# tools/ui-audit/design_calls.R from each calculator's page, so the code gives the page's numbers.

#' R code for a design, as the app computes it
#'
#' Writes the `calc_*()` call that the app's page makes for a design, with the page's default inputs (or the values given), so
#' the calculation can be kept in a script, an R Markdown or a Quarto document and run again. The *Insert sample-size code* addin
#' ([ss_insert_addin()]) does the same from a window and inserts the code at the cursor.
#'
#' Proportions, rates and probabilities are fractions in the code (`0.05`), where the app shows them in percent (`5`). A few
#' designs have no single call to write (pages that only give guidance, that need uploaded data, or that change a function's
#' result): for those an error says so and names the page to use.
#'
#' @param calculator A design key from [ss_find()] (the `key` column) or a few words describing one (the best match is used).
#' @param values Optional named list of argument values to use instead of the page's defaults, e.g. `list(alpha = 0.01)`. A
#'   value is used in every call of the design that has that argument.
#' @param methods If `TRUE`, the code ends by writing the methods sentence that the app's Studies tab writes (with
#'   [ss_text()] and the page's design title and reference).
#' @return The code, a character vector of lines of class `"ss_code"` (it prints as code).
#' @examples
#' ss_code("two independent means")
#' code <- ss_code("two independent means", values = list(power = 0.9))
#' res <- eval(parse(text = code))
#' res
#' @export
ss_code <- function(calculator, values = NULL, methods = FALSE) {
  key <- .resolve_calculator(calculator, verb = "Code for")
  if (!is.null(values) && (!is.list(values) || is.null(names(values)) || any(!nzchar(names(values))))) {
    stop("values must be a named list, e.g. list(alpha = 0.01).", call. = FALSE)
  }
  row <- .design_calls[[key]]
  if (is.null(row)) stop(.ss_code_unavailable(key), call. = FALSE)
  texts <- lapply(row$calls, function(cl) {
    a <- cl$args
    for (v in intersect(names(values), names(formals(get(cl$fun, asNamespace("epidemiologysuite")))))) a[v] <- list(values[[v]])
    vapply(a, .ss_deparse, character(1))
  })
  unknown <- setdiff(names(values), unlist(lapply(row$calls, function(cl) names(formals(get(cl$fun, asNamespace("epidemiologysuite")))))))
  if (length(unknown)) stop("Not an argument of ", paste(vapply(row$calls, `[[`, "", "fun"), collapse = " or "), ": ",
                            paste(unknown, collapse = ", "), call. = FALSE)
  .ss_code_lines(key, row, texts, methods = methods)
}

#' @export
print.ss_code <- function(x, ...) {
  cat(x, sep = "\n")
  invisible(x)
}

# Why a design has no code, and where to compute it instead
.ss_code_unavailable <- function(key) {
  e <- catalog_entry(key)
  why <- .design_calls_app_only[[key]]
  reason <- switch(if (is.null(why)) "" else why,
    "no result" = "its page gives guidance or needs data that you enter, not a single calculation from its inputs",
    "no call" = "its page computes it without one of the exported calc_*() functions",
    why)
  paste0("There is no code for '", key, "' (", e$label, "): ", reason, ". Use the app's page: ss_app_start(\"", key, "\").")
}

# Of a call's arguments, those that differ from the function's own defaults (used here and by tools/ui-audit/design_calls.R)
.ss_keep_args <- function(fun, args) {
  f <- formals(get(fun, asNamespace("epidemiologysuite")))
  keep <- vapply(names(args), function(a) {
    if (!a %in% names(f) || identical(f[[a]], quote(expr = ))) return(TRUE)   # through ..., or no default
    if (is.null(f[[a]])) return(!is.null(args[[a]]))                          # NULL, as the function's own default, is left out
    d <- f[[a]]
    if (is.call(d) && !identical(d[[1]], as.name("c"))) return(TRUE)
    dv <- tryCatch(eval(d, baseenv()), error = function(e) NULL)
    if (is.character(dv) && length(dv) > 1) dv <- dv[1]   # match.arg() choices: the first is the default
    !isTRUE(all.equal(dv, args[[a]], check.attributes = FALSE))
  }, logical(1))
  args[keep]
}

# A recorded call (list(fun, args), .ss_call_find()) as R code, or "" when there is none or its data are too long to write out
.ss_call_text <- function(call, max_chars = 20000) {
  if (is.null(call)) return("")
  a <- vapply(.ss_keep_args(call$fun, call$args), .ss_deparse, character(1))
  body <- if (length(a)) paste0("\n", paste0("  ", names(a), " = ", gsub("\n", "\n  ", a, fixed = TRUE), collapse = ",\n"), "\n") else ""
  out <- paste0(call$fun, "(", body, ")")
  if (nchar(out) > max_chars) "" else out
}

# One argument value as R code: plain vectors as deparse() writes them, a data frame as data.frame(...), a plain matrix as
# matrix(..., nrow = ).
.ss_deparse <- function(v) {
  dp <- function(x) paste(deparse(x, width.cutoff = 500L, control = c("keepNA", "niceNames", "showAttributes")), collapse = "\n")
  if (is.data.frame(v)) {
    cols <- vapply(names(v), function(nm) paste0(if (make.names(nm) == nm) nm else paste0("`", nm, "`"), " = ", dp(v[[nm]])), "")
    rn <- attr(v, "row.names")
    extra <- c(if (is.character(rn)) paste0("row.names = ", dp(rn)), if (any(make.names(names(v)) != names(v))) "check.names = FALSE")
    return(paste0("data.frame(", paste(c(cols, extra), collapse = ", "), ")"))
  }
  if (is.matrix(v) && is.atomic(v) && all(names(attributes(v)) %in% c("dim", "dimnames"))) {
    dn <- dimnames(v)
    return(paste0("matrix(", dp(as.vector(v)), ", nrow = ", nrow(v), if (!is.null(dn)) paste0(", dimnames = ", dp(dn)), ")"))
  }
  dp(v)
}

# The code of a design from its calls and the argument texts (one character vector per call)
.ss_code_lines <- function(key, row, texts, methods = FALSE) {
  e <- catalog_entry(key)
  one <- length(row$calls) == 1
  out <- c(paste0("# ", e$label),
           paste0("# (Epidemiology Suite, ", e$nav_target, "; design \"", key, "\")"))
  for (i in seq_along(row$calls)) {
    fun <- row$calls[[i]]$fun
    obj <- if (one) "res" else sub("^calc_", "", fun)
    a <- texts[[i]]
    body <- if (length(a)) paste0("  ", names(a), " = ", gsub("\n", "\n  ", a, fixed = TRUE), collapse = ",\n") else ""
    call <- if (length(a)) paste0(obj, " <- ", fun, "(\n", body, "\n)") else paste0(obj, " <- ", fun, "()")
    out <- c(out, strsplit(call, "\n", fixed = TRUE)[[1]], obj)
  }
  if (isTRUE(methods) && !is.null(row$text)) {
    obj <- if (one) "res" else sub("^calc_", "", row$calls[[1]]$fun)
    dq <- function(x) deparse(x, width.cutoff = 500L)
    out <- c(out, "# The methods sentence, as the app's Studies tab writes it",
             paste0("writeLines(ss_text(", obj, ","),
             paste0("  design = ", dq(row$text$title), ","),
             paste0("  citation = ", dq(row$text$citation), if (!is.null(row$text$backend)) "," else ""),
             if (!is.null(row$text$backend)) paste0("  backend = ", dq(row$text$backend)),
             "))")
  }
  structure(out, class = "ss_code")
}

#' RStudio / Positron addin: insert the R code of a sample size
#'
#' A window in which a design is chosen (the same search as [ss_find()]), its inputs are shown as the app's page sets them and
#' can be changed, and the result is shown as they change. *Insert* puts the code ([ss_code()]) at the cursor in the open
#' script or document. It appears under *Addins* as "Insert sample-size code".
#'
#' @param calculator Optional design key or a few words: the design the window opens on.
#' @return The code inserted (class `"ss_code"`), invisibly; `NULL` if the window is cancelled. Outside RStudio and Positron the
#'   code is printed instead of inserted.
#' @examples
#' if (interactive()) ss_insert_addin()
#' @export
ss_insert_addin <- function(calculator = NULL) {
  start <- if (is.null(calculator)) character(0) else .resolve_calculator(calculator, verb = "Design")
  code <- shiny::runGadget(.ss_insert_ui(start), .ss_insert_server,
                           viewer = shiny::dialogViewer("Insert sample-size code", width = 900, height = 760))
  if (is.null(code)) return(invisible(NULL))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::insertText(text = paste0(paste(code, collapse = "\n"), "\n"))
  } else {
    print(code)
  }
  invisible(code)
}

# The designs that have code, labelled as on the Home page
.ss_insert_choices <- function() {
  tab <- .home_search_table()
  tab <- tab[tab$key %in% names(.design_calls), ]
  stats::setNames(tab$key, paste0(tab$label, "  [", tab$module, "]"))
}

.ss_insert_ui <- function(selected = character(0)) {
  shiny::fluidPage(
    shiny::tags$style(shiny::HTML("pre { max-height: 14rem; overflow: auto; font-size: .8rem; } .ssi-args .form-group { margin-bottom: .4rem; }")),
    shiny::h4("Insert sample-size code"),
    shiny::selectizeInput("pick", "Design (search by words)", choices = .ss_insert_choices(), selected = selected, width = "100%",
                          options = list(placeholder = "e.g. two means, kappa, cluster trial")),
    shiny::helpText("The inputs are the page's defaults, as R code: proportions are fractions (0.05, not 5)."),
    shiny::div(class = "ssi-args", shiny::uiOutput("form")),
    shiny::checkboxInput("methods", "Also write the methods sentence (as the Studies tab does)", value = FALSE),
    shiny::strong("Code"), shiny::verbatimTextOutput("code"),
    shiny::strong("Result"), shiny::verbatimTextOutput("result"),
    shiny::actionButton("insert", "Insert at the cursor", class = "btn-primary"),
    shiny::actionButton("cancel", "Cancel")
  )
}

# The fields of one call in the window: the arguments the page sets (always written in the code), then the function's other
# arguments that have a plain default (a number, a word, TRUE / FALSE, or a choice of words), written only when changed.
.ss_insert_fields <- function(cl) {
  f <- formals(get(cl$fun, asNamespace("epidemiologysuite")))
  page <- lapply(names(cl$args), function(a) list(name = a, text = .ss_deparse(cl$args[[a]]), page = TRUE, choices = NULL))
  other <- lapply(setdiff(names(f), c(names(cl$args), "...")), function(a) {
    d <- f[[a]]
    if (identical(d, quote(expr = )) || is.null(d) || is.call(d) && !identical(d[[1]], as.name("c"))) return(NULL)
    v <- tryCatch(eval(d, baseenv()), error = function(e) NULL)
    if (is.character(v) && length(v) > 1) return(list(name = a, text = .ss_deparse(v[1]), page = FALSE, choices = v))
    if (!(is.numeric(v) || is.logical(v) || is.character(v)) || length(v) != 1) return(NULL)
    list(name = a, text = .ss_deparse(v), page = FALSE, choices = NULL)
  })
  c(page, Filter(Negate(is.null), other))
}

.ss_insert_server <- function(input, output, session) {
  row <- shiny::reactive({
    shiny::req(input$pick)
    .design_calls[[input$pick]]
  })
  fields <- shiny::reactive(lapply(row()$calls, .ss_insert_fields))
  field_input <- function(id, lab, fl) {
    if (!is.null(fl$choices)) return(shiny::selectInput(id, lab, stats::setNames(vapply(fl$choices, .ss_deparse, ""), fl$choices),
                                                        selected = fl$text, width = "100%"))
    if (grepl("\n", fl$text, fixed = TRUE) || nchar(fl$text) > 70) shiny::textAreaInput(id, lab, fl$text, width = "100%", rows = 3)
    else shiny::textInput(id, lab, fl$text, width = "100%")
  }
  output$form <- shiny::renderUI({
    r <- row()
    fs <- fields()
    shiny::tagList(lapply(seq_along(r$calls), function(i) {
      fun <- r$calls[[i]]$fun
      page <- Filter(function(fl) fl$page, fs[[i]])
      other <- Filter(function(fl) !fl$page, fs[[i]])
      shiny::tagList(
        if (length(r$calls) > 1) shiny::h5(fun),
        lapply(page, function(fl) field_input(paste0("arg_", i, "_", fl$name), .study_label(fl$name, r$module), fl)),
        if (length(other)) shiny::tags$details(
          shiny::tags$summary(paste0("Other arguments of ", fun, "() (its own defaults)")),
          lapply(other, function(fl) field_input(paste0("arg_", i, "_", fl$name), .study_label(fl$name, r$module), fl)))
      )
    }))
  })
  code <- shiny::reactive({
    r <- row()
    fs <- fields()
    texts <- lapply(seq_along(r$calls), function(i) {
      t <- vapply(fs[[i]], function(fl) {
        v <- input[[paste0("arg_", i, "_", fl$name)]]
        if (is.null(v) || !nzchar(trimws(v))) fl$text else v
      }, character(1))
      names(t) <- vapply(fs[[i]], `[[`, "", "name")
      keep <- vapply(fs[[i]], `[[`, TRUE, "page") | t != vapply(fs[[i]], `[[`, "", "text")
      t[keep]
    })
    .ss_code_lines(input$pick, r, texts, methods = isTRUE(input$methods))
  })
  code_d <- shiny::debounce(code, 600)
  checked <- shiny::reactive({
    cd <- code_d()
    parsed <- tryCatch(parse(text = cd), error = function(e) e)
    if (inherits(parsed, "error")) return(list(ok = FALSE, text = paste("Not valid R code:", conditionMessage(parsed))))
    val <- tryCatch(eval(parsed, new.env(parent = globalenv())), error = function(e) e)
    if (inherits(val, "error")) return(list(ok = FALSE, text = paste("Error:", conditionMessage(val))))
    out <- utils::capture.output(print(val))
    list(ok = TRUE, text = paste(utils::head(out, 60), collapse = "\n"))
  })
  output$code <- shiny::renderText(paste(code(), collapse = "\n"))
  output$result <- shiny::renderText(checked()$text)
  shiny::observeEvent(input$insert, {
    if (!isTRUE(checked()$ok)) {
      shiny::showNotification("The code does not run yet; see Result.", type = "error")
      return()
    }
    shiny::stopApp(code())
  })
  shiny::observeEvent(input$cancel, shiny::stopApp(NULL))
}
