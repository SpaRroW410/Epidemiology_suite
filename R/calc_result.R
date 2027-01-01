# Standard result object (ROADMAP P1 item 8): every calc_*() function's
# return value is wrapped in this lightweight S3 class before being handed
# back to its caller. It changes nothing about the returned list itself --
# every existing field (n, n_total, achieved_power, inputs, ...) is kept
# exactly as before, so `res$n` etc. keeps working unchanged in every
# module's server code and every existing test. What it adds is a generic
# print()/format() method, so a calc_*() result reads sensibly on its own
# (at the R console, or later from an installed package) without a bespoke
# method per design, plus a single recognizable class for the future
# export/report/power-curve features (ROADMAP P1 items 9-10) to hook into
# instead of guessing each function's field names.
#
# Adoption is per calc_*() function, one batch at a time like every other
# incremental item in this project (see docs/archive/ROADMAP.md #8 for progress):
# wrap the function's final `list(...)` return in `new_ss_result(list(...))`.
# Nothing else about the function changes.

#' Construct a standard sample-size result object
#'
#' @param x A named list, the calc_*() function's usual return value
#'   (whatever fields that specific design produces -- n, n_total, n1, n2,
#'   achieved_power, inputs, ... -- nothing here is renamed or removed).
#' @return `x`, unchanged, with class c("ss_result", class(x)) prepended.
#' @noRd
new_ss_result <- function(x) {
  stopifnot(is.list(x))
  class(x) <- c("ss_result", class(x))
  .ss_call_record(x)
  x
}

# In the app, every calculator page keeps the calc_*() calls behind its last results, so that a saved result can also be given
# as R code (Studies tab, CHECKLIST PKG-13, milestone 4). Outside a Shiny session nothing is recorded. The call kept is the
# outermost calc_*() on the stack, with its arguments evaluated; .ss_call_find() returns a call only for a result identical to the
# recorded one, so a result that the page or an outer function changed afterwards has no code rather than wrong code.
# The sensitivity curves of a page make dozens of calls after the result shown, hence the number kept; attributes (tables, lists) are
# left out, so a call takes a few kB.
.ss_calls_max <- 200L
.ss_plain <- function(x) {
  attributes(x) <- list(names = names(x))
  x
}
# The calc_*() is looked for among the callers of this function (parent frames), not on the whole stack: an argument such as
# effect_f_value(input, "f") runs while the outer calc_*() is already on the stack, and may itself call a calc_*(), whose result is
# its own. The arguments are evaluated once more here; that must not record again, or it would go round without end (1 Jan 2027).
.ss_recording <- new.env(parent = emptyenv())
.ss_recording$on <- FALSE
.ss_call_record <- function(x) {
  session <- shiny::getDefaultReactiveDomain()
  if (.ss_recording$on || is.null(session) || !is.environment(session$userData)) return(invisible(NULL))
  calls <- sys.calls()
  parents <- sys.parents()
  i <- sys.nframe()
  callers <- integer(0)
  while (i > 0) { callers <- c(i, callers); i <- if (parents[i] < i) parents[i] else 0 }   # outermost first
  .ss_recording$on <- TRUE
  on.exit(.ss_recording$on <- FALSE)
  tryCatch({
    ns <- topenv(environment(.ss_call_record))
    for (i in callers) {
      f <- calls[[i]][[1]]
      fun <- if (is.name(f)) as.character(f) else if (is.function(f)) {   # do.call() with the function itself, not its name
        nms <- ls(ns, pattern = "^calc_")
        c(nms[vapply(nms, function(n) identical(get(n, envir = ns), f), logical(1))], "")[1]
      } else ""
      if (!startsWith(fun, "calc_") || !exists(fun, envir = ns, inherits = FALSE)) next
      mc <- match.call(sys.function(i), calls[[i]], envir = sys.frame(parents[i]))
      args <- lapply(as.list(mc)[-1], eval, envir = sys.frame(parents[i]))
      id <- paste0(".ss_calls_", session$ns(""))
      kept <- c(list(list(fun = fun, args = args, value = .ss_plain(x))), session$userData[[id]])
      assign(id, utils::head(kept, .ss_calls_max), envir = session$userData)
      break
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

# The recorded call (list(fun, args)) of a result shown on this page, or NULL
.ss_call_find <- function(value, session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session) || !is.environment(session$userData)) return(NULL)
  # tables and lists that a function attaches as attributes after new_ss_result() are not compared; every field must be identical
  for (r in session$userData[[paste0(".ss_calls_", session$ns(""))]]) {
    if (identical(r$value, .ss_plain(value))) return(r[c("fun", "args")])
  }
  NULL
}

# Fields printed first, if present, ahead of any other top-level field --
# every calc_*() function names its headline sample size and (if it has
# one) its achieved/simulated power differently (n, n_total, n_per_group,
# n1, n2, n_clusters, k, achieved_power, achieved_power_pooled, ...), so
# this is a match on shape (leading n/k, or containing "power"), not a
# fixed list of exact names.
.ss_result_is_headline <- function(name) {
  grepl("^(n|k)(_|$)", name) || grepl("power", name, fixed = TRUE)
}

# Shared by format.ss_result() and calc_export.R's CSV/JSON/justification-
# paragraph generators, so every rendering of a result formats the same
# value the same way.
.ss_is_nested <- function(v) {
  is.list(v) && !is.data.frame(v) && length(v) > 0 && !is.null(names(v)) && all(nzchar(names(v))) &&
    all(vapply(v, function(x) is.atomic(x) && length(x) == 1, NA))
}
.ss_result_fmt_value <- function(v) {
  if (.ss_is_nested(v)) {        # a design inside a result (Simon's minimax and optimal designs): each number with its name
    return(paste0("(", paste(names(v), vapply(v, .ss_result_fmt_value, ""), collapse = ", "), ")"))
  }
  if (is.numeric(v) && length(v) == 1 && is.finite(v) && v == round(v)) {
    as.character(as.integer(v))
  } else if (is.numeric(v)) {
    paste(format(round(v, 4), trim = TRUE), collapse = ", ")
  } else {
    paste(format(v, trim = TRUE), collapse = ", ")
  }
}

#' @method format ss_result
format.ss_result <- function(x, ...) {
  nms <- setdiff(names(x), "inputs")
  headline <- Filter(.ss_result_is_headline, nms)
  other <- setdiff(nms, headline)

  lines <- vapply(c(headline, other), function(nm) sprintf("%s: %s", nm, .ss_result_fmt_value(x[[nm]])),
                   character(1))

  if (!is.null(x$inputs) && is.list(x$inputs) && length(x$inputs) > 0) {
    input_lines <- vapply(names(x$inputs), function(nm) sprintf("  %s: %s", nm, .ss_result_fmt_value(x$inputs[[nm]])),
                           character(1))
    lines <- c(lines, "inputs:", input_lines)
  }

  lines
}

#' @method print ss_result
print.ss_result <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
