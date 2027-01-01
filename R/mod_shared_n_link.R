# "Use a sample size worked out here" (FIELD-09, 11 Dec 2026): the tools that start from a sample size found elsewhere -- Attrition and
# Non-response, Subgroup Interaction, and the base n of Cluster / Design Effect -- can take it from a recent calculation or a study entry
# instead of having it typed again.
#
# The link under the input opens a list of the sample sizes in the recent calculations and the studies (R/mod_studies.R keeps both in
# the browser tab and sends them back as input$studies_state); choosing one puts it in the input. Nothing is calculated here: the
# numbers are the results as they were shown. A calculator's own results are left out of its own list (the n it would inflate is never
# the n it gave).
#
# One entry of .n_link_specs per linked input: module (registry id), input (the numeric input's id), label (what the input wants).
# test-n_links.R checks every entry against the calculators' pages.

.n_link_specs <- list(
  list(module = "attrition", input = "n_required", label = "the number that must be analyzable at the end"),
  list(module = "attrition", input = "nc_n", label = "the sample size per arm with full compliance"),
  list(module = "subgroup_interaction", input = "n_main_total", label = "the main-effect total sample size"),
  list(module = "cluster", input = "n_base", label = "the base sample size"),
  list(module = "cluster", input = "dc_nbase", label = "the base sample size"),
  list(module = "cluster", input = "n_base_var", label = "the base sample size")
)

.n_link_spec <- function(module, input) {
  for (s in .n_link_specs) if (identical(s$module, module) && identical(s$input, input)) return(s)
  NULL
}
.n_link_id <- function(input) paste0("nl_", input)

# The link under a calculator input. `ns` is the module's ns(); the module is taken from it.
n_link_ui <- function(ns, input) {
  module <- sub("-$", "", ns(""))
  spec <- .n_link_spec(module, input)
  if (is.null(spec)) stop("No sample-size link is defined for ", module, "$", input, ".", call. = FALSE)
  div(class = "small mb-2 n-link",
      actionLink(ns(.n_link_id(input)), "Use a sample size worked out here",
                 title = sprintf("Choose %s from your recent calculations or your studies.", spec$label)))
}

# Result fields that are a number of people (or units) to study, and fields with "n" in the name that are not
.n_link_field_ok <- function(name) {
  (grepl("^(n|N)(_|$)", name) || grepl("^(clusters_per_arm|events|n_events)$", name)) &&
    !grepl("(sims|draws|items|reps|replicates|boot|categories|groups$|arms$|strata$|steps$|params|predictors|covariates|outcomes|tests|comparisons|looks|raters|levels|unadjusted|if_simple)", name)
}

# A field's label in the list: the result card's wording when it has one ("Required sample size per group"), else the name made readable
.n_link_field_label <- function(name) .headline_label(name)

#' The sample sizes offered by the link: one row per (entry, field), recent calculations first (newest first), then the studies.
#' @param state input$studies_state (or its normalized form).
#' @param exclude_module The calculator asking (its own results are left out).
#' @return data.frame(source, title, field, label, value) with value a positive whole number; no rows when there is none.
#' @noRd
n_link_candidates <- function(state, exclude_module = "") {
  st <- studies_normalize(state)
  rows <- list()
  add <- function(e, source) {
    if (identical(e$module, exclude_module) || .study_is_design(e)) return()
    res <- e$results
    if (!is.list(res) || is.null(names(res))) return()
    head <- as.character(unlist(e$headline))
    nms <- c(intersect(head, names(res)), setdiff(names(res), head))
    for (nm in Filter(.n_link_field_ok, nms)) {
      v <- suppressWarnings(as.numeric(gsub(",", "", as.character(res[[nm]])[1])))
      if (length(v) != 1 || !is.finite(v) || v < 1 || v != round(v)) next
      rows[[length(rows) + 1]] <<- data.frame(source = source, title = paste0(e$module_title, " -- ", e$design), field = nm,
                                              label = .n_link_field_label(nm), value = v, stringsAsFactors = FALSE)
    }
  }
  for (e in st$recent) add(e, "Recent calculation")   # the page keeps them newest first
  for (s in st$studies) for (e in s$entries) add(e, s$name)
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(source = character(), title = character(), field = character(), label = character(), value = numeric(), stringsAsFactors = FALSE)
  out[!duplicated(out[c("title", "field", "value")]), , drop = FALSE]
}

# Called in a calculator's server: the link opens the list; choosing a row fills the input.
n_links_server <- function(input, session) {
  module <- sub("-$", "", session$ns(""))
  root <- session$rootScope()
  ns <- session$ns
  for (s in Filter(function(s) identical(s$module, module), .n_link_specs)) local({
    spec <- s
    observeEvent(input[[.n_link_id(spec$input)]], {
      cand <- n_link_candidates(root$input$studies_state, exclude_module = module)
      body <- if (!nrow(cand)) {
        p("No sample size yet. Work one out in a calculator (change any input there; it is listed here a few seconds later), or add a",
          "result to a study, then come back.")
      } else {
        pick <- ns("nl_pick")
        tagList(
          p(class = "small text-muted", sprintf("Choose %s. The number goes into the field; nothing else changes.", spec$label)),
          tags$table(class = "table table-sm align-middle mb-0",
            tags$thead(tags$tr(tags$th("From"), tags$th("Result"), tags$th(class = "text-end", ""))),
            tags$tbody(lapply(seq_len(nrow(cand)), function(i) {
              r <- cand[i, ]
              tags$tr(tags$td(div(r$title), div(class = "small text-muted", r$source)),
                      tags$td(sprintf("%s = %s", r$label, format(r$value, big.mark = ",", trim = TRUE))),
                      tags$td(class = "text-end",
                        tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
                          onclick = sprintf("Shiny.setInputValue(%s, {input: %s, value: %s, t: Date.now()}, {priority: 'event'}); return false;",
                                            .study_js_str(pick), .study_js_str(spec$input), format(r$value, scientific = FALSE, trim = TRUE)),
                          sprintf("Use %s", format(r$value, big.mark = ",", trim = TRUE)))))
            }))))
      }
      showModal(modalDialog(title = "Use a sample size worked out here", body, easyClose = TRUE, footer = modalButton("Close"), size = "l"))
    }, ignoreInit = TRUE)
  })
  observeEvent(input$nl_pick, {
    x <- input$nl_pick
    spec <- .n_link_spec(module, x$input)
    v <- suppressWarnings(as.numeric(x$value))
    if (is.null(spec) || length(v) != 1 || !is.finite(v)) return()
    updateNumericInput(session, spec$input, value = v)
    removeModal()
  }, ignoreInit = TRUE)
  invisible(NULL)
}
