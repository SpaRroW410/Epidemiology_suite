# Proportions module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the module contract in docs/SDD.md #8 -- UI + server + metadata,
# so a future module (e.g. mod_means.R) can copy this file and swap the
# calculation call, content list, and input fields.

proportion_meta <- list(
  id = "proportion",
  nav_title = "Proportions"
)

mod_proportion_ui <- function(id) {
  ns <- NS(id)

  # Non-idiomatic-for-plain-R note: conditionalPanel() evaluates a JS
  # expression in the browser, so a module input id must be referenced as
  # input['<namespaced id>'] rather than the bare R variable name. ns("design")
  # returns the namespaced id (e.g. "proportion-design") as a string.
  design_is <- function(...) {
    values <- c(...)
    paste(sprintf("input['%s'] == '%s'", ns("design"), values), collapse = " || ")
  }

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      # the shared calculator layout (docs/ui_teal_plan.md, phase 5): inputs left, the result card right
      # the sensitivity table (docs/ui_teal_plan.md, phase 8): other prevalences and margins at the same confidence level
      calculator_layout_ui(ns, below_method = uiOutput(ns("sens_table")),
      radioButtons(
        ns("design"), "Design",
        choices = c(
          "Single proportion - precision-based (no reference value)" = "precision",
          "Single proportion vs. known/reference value (hypothesis test)" = "single",
          "Two independent proportions" = "two_sample",
          "Post-hoc pairwise comparison (Bonferroni-adjusted)" = "posthoc_pairwise"
        ),
        selected = "precision"
      ),
      conditionalPanel(
        condition = design_is("precision"),
        # in percent since 1 Dec 2026 (docs/ui_teal_plan.md, phase 6); converted back to fractions in the server (pct_value())
        pct_input(ns("p_precision"), "Expected proportion, p", 0.5, min = 0, max = 1, step = 0.01,
                  hint = "Use 50 if unknown and the precision is absolute"),
        # where the anticipated value comes from, one field per design (docs/ui_teal_plan.md, phase 7)
        source_estimate_input(ns("source_precision")),
        precision_type_input(ns("error_precision"),
                             absolute = "Absolute (\u00b1 d percentage points)",
                             relative = "Relative (\u00b1 a percentage of p)"),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'relative'", ns("error_precision")),
          margin_choice_input(ns, "d_choice", "d_precision")
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'relative'", ns("error_precision")),
          pct_input(ns("eps_precision"), "Relative margin of error", 0.10, min = 0.001, max = 0.99, step = 0.01,
                    hint = "A percentage of p, for example 10 = \u00b1 10% of p")
        ),
        conf_choice_input(ns, "conf_level"),
        nonresponse_input(ns("nonresponse_precision")),
        uiOutput(ns("precision_equiv")),
        precision_guidance_ui("proportion")
      ),
      conditionalPanel(
        condition = design_is("single"),
        pct_input(ns("p0"), "Reference proportion, p0", 0.20, min = 0, max = 1, step = 0.01, hint = "The known or published value"),
        pct_input(ns("p1_single"), "Expected proportion, p1", 0.30, min = 0, max = 1, step = 0.01, hint = "The value expected in the study population"),
        source_estimate_input(ns("source_single"))
      ),
      conditionalPanel(
        condition = design_is("two_sample"),
        pct_input(ns("p2_two"), "Proportion in group 2, p2", 0.25, min = 0, max = 1, step = 0.01, hint = "The reference or control group"),
        p(class = "text-muted small mb-1", "Fill in one of the following for group 1; the others are calculated."),
        prop_given_ui(ns, "two", "p1_two", "Proportion in group 1, p1", 0.10, ref_label = "group 2", min = 0, percent = TRUE),
        source_estimate_input(ns("source_two_sample"))
      ),
      conditionalPanel(
        condition = design_is("posthoc_pairwise"),
        numericInput(ns("tau_posthoc"), label_hint("Pairwise comparisons planned, tau", "The alpha is divided among them"),
                     value = 3, min = 1, step = 1),
        pct_input(ns("p1_posthoc"), "Proportion in the first group of this pair, p1", 0.2, min = 0, max = 1, step = 0.01),
        pct_input(ns("p2_posthoc"), "Proportion in the second group of this pair, p2", 0.4, min = 0, max = 1, step = 0.01),
        source_estimate_input(ns("source_posthoc_pairwise"))
      ),
      conditionalPanel(
        condition = design_is("single", "two_sample", "posthoc_pairwise"),
        pct_input(ns("alpha"), "Significance level, alpha", 0.05, min = 0.001, max = 0.5, step = 0.01, hint = "For example 5"),
        pct_input(ns("power"), "Power", 0.8, min = 0.5, max = 0.999, step = 0.01, hint = "For example 80")
      ),
      advanced_options_ui(
        ns, condition = design_is("precision", "single", "two_sample"),
        conditionalPanel(
          condition = design_is("precision"),
          numericInput(ns("N_precision"),
                       label_hint("Population size, N", "Optional; leave blank for a large or community population"),
                       value = NA, min = 1)
        ),
        conditionalPanel(
          condition = design_is("single", "two_sample"),
          selectInput(
            ns("alternative"), "Alternative hypothesis",
            choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
          )
        )
      ),
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(proportion_content$precision$title),
      render_formula_block(proportion_content$precision$formula_latex),
      shiny::markdown(proportion_content$precision$explanation),
      h5("Worked example"),
      shiny::markdown(proportion_content$precision$worked_example),
      hr(),
      h4(proportion_content$single$title),
      render_formula_block(proportion_content$single$formula_latex),
      shiny::markdown(proportion_content$single$explanation),
      h5("Worked example"),
      shiny::markdown(proportion_content$single$worked_example),
      hr(),
      h4(proportion_content$two_sample$title),
      render_formula_block(proportion_content$two_sample$formula_latex),
      shiny::markdown(proportion_content$two_sample$explanation),
      h5("Worked example"),
      shiny::markdown(proportion_content$two_sample$worked_example),
      hr(),
      h4(proportion_content$posthoc_pairwise$title),
      render_formula_block(proportion_content$posthoc_pairwise$formula_latex),
      shiny::markdown(proportion_content$posthoc_pairwise$explanation),
      h5("Worked example"),
      shiny::markdown(proportion_content$posthoc_pairwise$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(proportion_content$precision$title),
      p(strong("Citation: "), proportion_content$precision$citation),
      p(strong("Implemented via: "), code(proportion_content$precision$backend)),
      hr(),
      h4(proportion_content$single$title),
      p(strong("Citation: "), proportion_content$single$citation),
      p(strong("Implemented via: "), code(proportion_content$single$backend)),
      hr(),
      h4(proportion_content$two_sample$title),
      p(strong("Citation: "), proportion_content$two_sample$citation),
      p(strong("Implemented via: "), code(proportion_content$two_sample$backend)),
      hr(),
      h4(proportion_content$posthoc_pairwise$title),
      p(strong("Citation: "), proportion_content$posthoc_pairwise$citation),
      p(strong("Implemented via: "), code(proportion_content$posthoc_pairwise$backend)),
      verification_ui("proportion")
    )
  )
}

mod_proportion_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # every percent field is read through pct_value(): a fraction for calc_*() (docs/ui_teal_plan.md, phase 6)
    pv <- function(id) pct_value(input, id)
    conf <- function() conf_choice_value(input, "conf_level")
    prop_given_server(input, output, "two", "p1_two", ref = function() pv("p2_two"), ref_name = "group 2", percent = TRUE)
    precision_error <- reactive(if (identical(input$error_precision, "relative")) "relative" else "absolute")
    precision_value <- reactive(if (precision_error() == "relative") pv("eps_precision") else margin_choice_value(input, "d_choice", "d_precision"))
    # Sensitivity table (phase 8): the required sample size for other expected proportions and margins, every other input as
    # entered, computed with calc_proportion_precision() as the result itself is. The current calculation is one of the cells.
    output$sens_table <- renderUI({
      req(identical(input$design, "precision"), isTRUE(tryCatch(result()$ok, error = function(e) FALSE)))
      p <- tryCatch(pct_value(input, "p_precision", quiet = TRUE), error = function(e) NULL)
      d <- tryCatch(precision_value(), error = function(e) NULL)
      cl <- tryCatch(conf(), error = function(e) NULL)
      req(is.numeric(p), is.numeric(d), is.numeric(cl), length(p) == 1, length(d) == 1, p > 0, p < 1, d > 0)
      proportion_sensitivity_ui(p, d, precision_error(), cl, N = .input_or_null(input$N_precision),
                                nonresponse = .nonresponse_pct(input, "nonresponse_precision"))
    })

    output$precision_equiv <- renderUI({
      precision_equivalents_ui(tryCatch(precision_equivalents_pct(pct_value(input, "p_precision", quiet = TRUE), precision_value(), precision_error(), conf(), "p"),
                                         shiny.silent.error = function(e) NULL, error = function(e) NULL))
    })

    result <- reactive({
      req(input$design)

      if (input$design == "precision") {
        req(pv("p_precision"), precision_value(), conf())
        # N_precision is optional: numericInput(value = NA) renders an empty
        # field, which Shiny reports as NULL (untouched) or NA (cleared) --
        # either means "no finite population correction".
        N <- .input_or_null(input$N_precision)
        tryCatch(
          list(ok = TRUE, value = calc_proportion_precision(
            p = pv("p_precision"), d = precision_value(),
            conf_level = conf(), N = N, error = precision_error(),
            nonresponse = .nonresponse_pct(input, "nonresponse_precision")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "single") {
        req(pv("p0"), pv("p1_single"), pv("alpha"), pv("power"), input$alternative)
        tryCatch(
          list(ok = TRUE, value = calc_proportion_1s(
            p0 = pv("p0"), p1 = pv("p1_single"),
            alpha = pv("alpha"), power = pv("power"),
            alternative = input$alternative
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "two_sample") {
        req(pv("p2_two"), pv("alpha"), pv("power"), input$alternative)
        tryCatch(
          list(ok = TRUE, value = do.call(calc_proportion_2s, c(list(
            p2 = pv("p2_two"),
            alpha = pv("alpha"), power = pv("power"),
            alternative = input$alternative
          ), prop_given_args(input, "two", "p1_two", percent = TRUE)))),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(input$tau_posthoc, pv("p1_posthoc"), pv("p2_posthoc"), pv("alpha"), pv("power"))
        tryCatch(
          list(ok = TRUE, value = calc_proportion_posthoc_pairwise(
            tau = input$tau_posthoc, p1 = pv("p1_posthoc"), p2 = pv("p2_posthoc"),
            alpha = pv("alpha"), power = pv("power")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      }
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      if (input$design == "precision") {
        nr <- v$inputs$nonresponse
        tagList(
          p(strong("Sample for analysis: "), v$n),
          if (!is.null(v$N)) {
            p(sprintf("(before finite population correction: %d, for population N = %s)",
                      v$n_unadjusted, v$N))
          },
          # the non-response adjustment written out (docs/ui_teal_plan.md, phase 5)
          if (!is.null(nr) && nr > 0) p(strong(sprintf("Allowing for %s non-response: ", .prec_pct(nr))),
            sprintf("%d \u00f7 %.2f = %s, rounded up to %d to enroll.", v$n, 1 - nr,
                    format(round(v$n / (1 - nr), 1), nsmall = 1), v$n_enrolled)),
          p(sprintf("Precision (%s): \u00b1%s percentage points = \u00b1%s of p. Z = %.4f", v$inputs$error,
                    format(signif(100 * v$d_absolute, 4), trim = TRUE), .prec_pct(v$epsilon_relative), v$z)),
          precision_notes_ui(v$precision_notes)
        )
      } else if (input$design == "single") {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("Effect size h = %.4f", v$h))
        )
      } else if (input$design == "two_sample") {
        tagList(
          p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Effect size h = %.4f", v$h))
        )
      } else {
        tagList(
          p(strong("Required sample size per group (this pair): "), v$n_per_group)
        )
      }
    })

    render_export_handlers(output, result, function() proportion_content[[input$design]],
                           source_fn = function() input[[paste0("source_", input$design)]])
    render_result_card(output, result, function() proportion_content[[input$design]],
      headline_fn = function() .proportion_headline(result(), input$design),
      statement_fn = function() .proportion_statement(result(), input$design))

    # Power curves (ROADMAP P1 item 10): wired for the two designs with a
    # single scalar effect parameter and a power argument to vary.
    # "precision" has no power argument (it isn't a hypothesis test);
    # "posthoc_pairwise" is left for a later batch, same incremental
    # rollout as items 8/9.
    render_power_curves(output, function() {
      if (input$design == "single") {
        req(pv("p0"), pv("p1_single"), pv("alpha"), pv("power"), input$alternative)
        list(
          calc_fn = calc_proportion_1s,
          args = list(p0 = pv("p0"), p1 = pv("p1_single"), alpha = pv("alpha"),
                       power = pv("power"), alternative = input$alternative),
          effect = list(param = "p1", values = curve_range_proportion(), label = "p1 (expected proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "two_sample") {
        p1 <- prop_given_p1(input, "two", "p1_two", pv("p2_two"), percent = TRUE)
        req(p1, pv("p2_two"), pv("alpha"), pv("power"), input$alternative)
        list(
          calc_fn = calc_proportion_2s,
          args = list(p1 = p1, p2 = pv("p2_two"), alpha = pv("alpha"),
                       power = pv("power"), alternative = input$alternative),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (group 2 proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "posthoc_pairwise") {
        req(input$tau_posthoc, pv("p1_posthoc"), pv("p2_posthoc"), pv("alpha"), pv("power"))
        list(
          calc_fn = calc_proportion_posthoc_pairwise,
          args = list(tau = input$tau_posthoc, p1 = pv("p1_posthoc"), p2 = pv("p2_posthoc"),
                       alpha = pv("alpha"), power = pv("power")),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (this pair's second group proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "precision") {
        # Precision-based: there is no power, so the two curves are n against
        # the key assumption (p) and against the precision target (d).
        req(pv("p_precision"), precision_value(), conf())
        N <- .input_or_null(input$N_precision)
        rel <- precision_error() == "relative"
        list(
          calc_fn = calc_proportion_precision,
          args = list(p = pv("p_precision"), d = precision_value(), conf_level = conf(), N = N,
                      error = precision_error()),
          effect = list(param = "p", values = curve_range_proportion(),
                      label = "p (expected proportion)",
                      title = "Required n vs. expected proportion"),
          power = list(param = "d", values = curve_range_multiplicative(precision_value(), 0.25, 2),
                      label = if (rel) "Relative margin of error" else "d (desired margin of error)",
                      title = if (rel) "Required n vs. relative precision" else "Required n vs. precision (margin of error d)")
        )
      } else {
        NULL
      }
    })
  })
}


# The result card's headline and sentence (docs/ui_teal_plan.md, phase 5).
.proportion_headline <- function(res, design) {
  if (!isTRUE(res$ok)) return(NULL)
  v <- res$value
  switch(design,
    precision = {
      nr <- v$inputs$nonresponse
      if (!is.null(nr) && nr > 0) list(label = "Required sample size", value = v$n_enrolled,
                                       sub = sprintf("%d for analysis, enrolled for %s non-response", v$n, .prec_pct(nr)))
      else list(label = "Required sample size", value = v$n, sub = "for analysis")
    },
    single = list(label = "Required sample size", value = v$n),
    two_sample = list(label = "Required sample size", value = v$n_total, sub = sprintf("%d per group", v$n_per_group)),
    posthoc_pairwise = list(label = "Required sample size per group", value = v$n_per_group, sub = "for this pair"),
    NULL)
}

.proportion_statement <- function(res, design) {
  if (!isTRUE(res$ok)) return(NULL)
  v <- res$value; i <- v$inputs
  pct <- function(x) paste0(format(round(100 * x, 2), trim = TRUE), "%")
  side <- function(a) if (identical(a, "two.sided")) "two-sided" else "one-sided"
  switch(design,
    precision = {
      nr <- i$nonresponse
      n <- if (!is.null(nr) && nr > 0) v$n_enrolled else v$n
      prec <- if (identical(i$error, "relative")) sprintf("a relative precision of \u00b1%s of the proportion", pct(v$epsilon_relative))
              else sprintf("an absolute precision of \u00b1%s percentage points", format(round(100 * v$d_absolute, 2), trim = TRUE))
      sprintf("A sample of %d participants is required to estimate a proportion of %s with %s at %s confidence%s%s.",
              n, pct(i$p), prec, pct(i$conf_level),
              if (!is.null(v$N)) sprintf(" in a population of %s", format(v$N, big.mark = ",", trim = TRUE)) else "",
              if (!is.null(nr) && nr > 0) sprintf(", allowing for %s non-response", .prec_pct(nr)) else "")
    },
    single = sprintf("A sample of %d participants gives %s power to detect a proportion of %s against a reference value of %s (%s test, alpha = %s).",
                     v$n, pct(i$power), pct(i$p1), pct(i$p0), side(i$alternative), format(i$alpha, trim = TRUE)),
    two_sample = sprintf("A total of %d participants (%d per group) gives %s power to detect proportions of %s and %s (%s test, alpha = %s).",
                         v$n_total, v$n_per_group, pct(i$power), pct(i$p1), pct(i$p2), side(i$alternative), format(i$alpha, trim = TRUE)),
    posthoc_pairwise = sprintf("%d participants per group give %s power to detect proportions of %s and %s in this pair, with alpha %s divided among %d comparisons.",
                               v$n_per_group, pct(i$power), pct(i$p1), pct(i$p2), format(i$alpha, trim = TRUE), i$tau),
    NULL)
}


# --- Sensitivity table (docs/ui_teal_plan.md, phase 8) ----------------------------------------------------------------------------
# Rows: expected proportions 20 / 30 / 50%; columns: margins of +/-3 / 5 / 10 percentage points (absolute precision) or +/-5 / 10 /
# 20% of p (relative precision). The user's own value takes the place of the nearest one when it is not among them, so the current
# calculation is always a cell. Confidence level, population size and non-response are as entered.
.sens_axis <- function(default, x) {
  if (any(abs(default - x) < 1e-9)) return(default)
  default[which.min(round(abs(default - x), 9))] <- x      # ties: the first (smaller) one, so 50% stays
  sort(default)
}

proportion_sensitivity_table <- function(p, d, error = "absolute", conf_level = 0.95, N = NULL, nonresponse = 0) {
  rows <- .sens_axis(c(0.20, 0.30, 0.50), p)
  cols <- .sens_axis(if (identical(error, "relative")) c(0.05, 0.10, 0.20) else c(0.03, 0.05, 0.10), d)
  enrol <- !is.null(nonresponse) && nonresponse > 0
  n <- vapply(cols, function(dd) vapply(rows, function(pp) {
    r <- tryCatch(calc_proportion_precision(p = pp, d = dd, conf_level = conf_level, N = N, error = error, nonresponse = nonresponse),
                  error = function(e) NULL)
    if (is.null(r)) NA_real_ else as.numeric(if (enrol) r$n_enrolled else r$n)
  }, numeric(1)), numeric(length(rows)))
  n <- matrix(n, nrow = length(rows), dimnames = NULL)
  list(rows = rows, cols = cols, n = n, current = c(which(abs(rows - p) < 1e-9)[1], which(abs(cols - d) < 1e-9)[1]),
       error = error, conf_level = conf_level, enrol = enrol)
}

proportion_sensitivity_ui <- function(p, d, error = "absolute", conf_level = 0.95, N = NULL, nonresponse = 0) {
  t <- proportion_sensitivity_table(p, d, error, conf_level, N, nonresponse)
  rel <- identical(t$error, "relative")
  col_label <- function(x) if (rel) sprintf("\u00b1%s of p", .pct_fmt(x)) else sprintf("\u00b1%s points", format(signif(100 * x, 4), trim = TRUE))
  cell <- function(i, j) {
    v <- t$n[i, j]
    txt <- if (is.na(v)) "\u2013" else format(v, big.mark = ",", trim = TRUE)
    if (identical(c(i, j), t$current)) tags$td(class = "table-active fw-bold", `aria-current` = "true", txt,
                                               span(class = "visually-hidden", " (current calculation)"))
    else tags$td(txt)
  }
  # the table scrolls inside its box when the text is very large (200%), so the page itself never scrolls sideways
  div(class = "calc-sens mt-3", style = "overflow-x: auto;",
    tags$table(class = "table table-sm table-bordered calc-sens-table mb-1 text-center",
      tags$caption(class = "caption-top small text-body-secondary",
        strong("Sample size for other assumptions"),
        sprintf(" (%s confidence%s; other inputs as entered)", .pct_fmt(t$conf_level),
                if (t$enrol) ", number to enroll" else "")),
      tags$thead(tags$tr(tags$th(scope = "col", class = "text-start", "Expected proportion"),
                         lapply(t$cols, function(x) tags$th(scope = "col", col_label(x))))),
      tags$tbody(lapply(seq_along(t$rows), function(i)
        tags$tr(tags$th(scope = "row", class = "text-start", .pct_fmt(t$rows[i])), lapply(seq_along(t$cols), function(j) cell(i, j)))))),
    p(class = "small text-body-secondary mb-0", "The highlighted cell is the calculation above.",
      if (anyNA(t$n)) " \u2013: no sample size for this combination (the margin is too wide for the proportion)."))
}
