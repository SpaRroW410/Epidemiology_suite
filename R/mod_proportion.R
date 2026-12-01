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
      calculator_layout_ui(ns,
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
        numericInput(ns("p_precision"), label_hint("Expected proportion, p", "Use 0.5 if unknown and the precision is absolute"),
                     value = 0.5, min = 0, max = 1, step = 0.01),
        precision_type_input(ns("error_precision"),
                             absolute = "Absolute (+/- d on the 0-1 scale of p)",
                             relative = "Relative (+/- a fraction of p)"),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'relative'", ns("error_precision")),
          numericInput(ns("d_precision"), label_hint("Absolute margin of error, d", "For example 0.05 = +/- 5 percentage points"),
                       value = 0.05, min = 0.001, max = 0.5, step = 0.01)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'relative'", ns("error_precision")),
          numericInput(ns("eps_precision"), label_hint("Relative margin of error", "A fraction of p, for example 0.10 = +/- 10% of p"),
                       value = 0.10, min = 0.001, max = 0.99, step = 0.01)
        ),
        numericInput(ns("conf_level"), label_hint("Confidence level", "For example 0.95"),
                     value = 0.95, min = 0.5, max = 0.999, step = 0.01),
        nonresponse_input(ns("nonresponse_precision")),
        uiOutput(ns("precision_equiv")),
        precision_guidance_ui("proportion")
      ),
      conditionalPanel(
        condition = design_is("single"),
        numericInput(ns("p0"), label_hint("Reference proportion, p0", "The known or published value"), value = 0.20, min = 0, max = 1, step = 0.01),
        numericInput(ns("p1_single"), label_hint("Expected proportion, p1", "The value expected in the study population"), value = 0.30, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("two_sample"),
        numericInput(ns("p2_two"), label_hint("Proportion in group 2, p2", "The reference or control group"), value = 0.25, min = 0, max = 1, step = 0.01),
        p(class = "text-muted small mb-1", "Fill in ONE of the following for group 1; the others are calculated."),
        prop_given_ui(ns, "two", "p1_two", "p1 (group 1 proportion)", 0.10, ref_label = "group 2", min = 0)
      ),
      conditionalPanel(
        condition = design_is("posthoc_pairwise"),
        numericInput(ns("tau_posthoc"), label_hint("Pairwise comparisons planned, tau", "The alpha is divided among them"),
                     value = 3, min = 1, step = 1),
        numericInput(ns("p1_posthoc"), label_hint("Proportion in the first group of this pair, p1"),
                     value = 0.2, min = 0, max = 1, step = 0.01),
        numericInput(ns("p2_posthoc"), label_hint("Proportion in the second group of this pair, p2"),
                     value = 0.4, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("single", "two_sample", "posthoc_pairwise"),
        numericInput(ns("alpha"), label_hint("Significance level, alpha", "For example 0.05"), value = 0.05, min = 0.001, max = 0.5, step = 0.01),
        numericInput(ns("power"), label_hint("Power", "For example 0.80"), value = 0.8, min = 0.5, max = 0.999, step = 0.01)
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
    prop_given_server(input, output, "two", "p1_two", ref = function() input$p2_two, ref_name = "group 2")
    precision_error <- reactive(if (identical(input$error_precision, "relative")) "relative" else "absolute")
    precision_value <- reactive(if (precision_error() == "relative") input$eps_precision else input$d_precision)
    output$precision_equiv <- renderUI({
      precision_equivalents_ui(precision_equivalents_text(input$p_precision, precision_value(), precision_error(),
                                                          input$conf_level, "proportion", "p"))
    })

    result <- reactive({
      req(input$design)

      if (input$design == "precision") {
        req(input$p_precision, precision_value(), input$conf_level)
        # N_precision is optional: numericInput(value = NA) renders an empty
        # field, which Shiny reports as NULL (untouched) or NA (cleared) --
        # either means "no finite population correction".
        N <- .input_or_null(input$N_precision)
        tryCatch(
          list(ok = TRUE, value = calc_proportion_precision(
            p = input$p_precision, d = precision_value(),
            conf_level = input$conf_level, N = N, error = precision_error(),
            nonresponse = .nonresponse_value(input$nonresponse_precision)
          )),
          error = function(e) list(ok = FALSE, message = conditionMessage(e))
        )
      } else if (input$design == "single") {
        req(input$p0, input$p1_single, input$alpha, input$power, input$alternative)
        tryCatch(
          list(ok = TRUE, value = calc_proportion_1s(
            p0 = input$p0, p1 = input$p1_single,
            alpha = input$alpha, power = input$power,
            alternative = input$alternative
          )),
          error = function(e) list(ok = FALSE, message = conditionMessage(e))
        )
      } else if (input$design == "two_sample") {
        req(input$p2_two, input$alpha, input$power, input$alternative)
        tryCatch(
          list(ok = TRUE, value = do.call(calc_proportion_2s, c(list(
            p2 = input$p2_two,
            alpha = input$alpha, power = input$power,
            alternative = input$alternative
          ), prop_given_args(input, "two", "p1_two")))),
          error = function(e) list(ok = FALSE, message = conditionMessage(e))
        )
      } else {
        req(input$tau_posthoc, input$p1_posthoc, input$p2_posthoc, input$alpha, input$power)
        tryCatch(
          list(ok = TRUE, value = calc_proportion_posthoc_pairwise(
            tau = input$tau_posthoc, p1 = input$p1_posthoc, p2 = input$p2_posthoc,
            alpha = input$alpha, power = input$power
          )),
          error = function(e) list(ok = FALSE, message = conditionMessage(e))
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
          p(sprintf("Precision (%s): +/- %s on the 0-1 scale = +/- %s of p. Z = %.4f", v$inputs$error,
                    .prec_fmt(v$d_absolute), .prec_pct(v$epsilon_relative), v$z)),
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

    render_export_handlers(output, result, function() proportion_content[[input$design]])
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
        req(input$p0, input$p1_single, input$alpha, input$power, input$alternative)
        list(
          calc_fn = calc_proportion_1s,
          args = list(p0 = input$p0, p1 = input$p1_single, alpha = input$alpha,
                       power = input$power, alternative = input$alternative),
          effect = list(param = "p1", values = curve_range_proportion(), label = "p1 (expected proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "two_sample") {
        p1 <- prop_given_p1(input, "two", "p1_two", input$p2_two)
        req(p1, input$p2_two, input$alpha, input$power, input$alternative)
        list(
          calc_fn = calc_proportion_2s,
          args = list(p1 = p1, p2 = input$p2_two, alpha = input$alpha,
                       power = input$power, alternative = input$alternative),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (group 2 proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "posthoc_pairwise") {
        req(input$tau_posthoc, input$p1_posthoc, input$p2_posthoc, input$alpha, input$power)
        list(
          calc_fn = calc_proportion_posthoc_pairwise,
          args = list(tau = input$tau_posthoc, p1 = input$p1_posthoc, p2 = input$p2_posthoc,
                       alpha = input$alpha, power = input$power),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (this pair's second group proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "precision") {
        # Precision-based: there is no power, so the two curves are n against
        # the key assumption (p) and against the precision target (d).
        req(input$p_precision, precision_value(), input$conf_level)
        N <- .input_or_null(input$N_precision)
        rel <- precision_error() == "relative"
        list(
          calc_fn = calc_proportion_precision,
          args = list(p = input$p_precision, d = precision_value(), conf_level = input$conf_level, N = N,
                      error = precision_error()),
          effect = list(param = "p", values = curve_range_proportion(),
                      label = "p (expected proportion)",
                      title = "Required n vs. expected proportion"),
          power = list(param = "d", values = curve_range_multiplicative(precision_value(), 0.25, 2),
                      label = if (rel) "Relative margin of error (fraction of p)" else "d (desired margin of error)",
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
