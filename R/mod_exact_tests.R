# Exact Tests module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same design-radio pattern as mod_tost.R (docs/SDD.md #8).

exact_tests_meta <- list(
  id = "exact_tests",
  nav_title = "Exact Tests"
)

mod_exact_tests_ui <- function(id) {
  ns <- NS(id)

  design_is <- function(...) {
    values <- c(...)
    paste(sprintf("input['%s'] == '%s'", ns("design"), values), collapse = " || ")
  }

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c(
          "Binomial test, single proportion" = "binomial",
          "Fisher's exact test, two independent proportions" = "fisher",
          "Boschloo's exact test, two independent proportions (unconditional)" = "boschloo",
          "Exact Poisson test, single rate vs. reference" = "poisson",
          "Sign test (paired data / one-sample median)" = "sign"
        )
      ),
      conditionalPanel(
        condition = design_is("binomial"),
        pct_input(ns("p0"), "p0 (reference proportion)", 0.10, min = 0, max = 1, step = 0.01),
        pct_input(ns("p1_bin"), "p1 (expected proportion)", 0.30, min = 0, max = 1, step = 0.01),
        pct_input(ns("alpha_bin"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_bin"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        advanced_options_ui(ns, id = "adv_bin",
          selectInput(
            ns("alternative_bin"), "Alternative hypothesis",
            choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
          ))
      ),
      conditionalPanel(
        condition = design_is("fisher"),
        pct_input(ns("p1_fisher"), "p1 (group 1 proportion)", 0.15, min = 0, max = 1, step = 0.01),
        pct_input(ns("p2_fisher"), "p2 (group 2 proportion)", 0.60, min = 0, max = 1, step = 0.01),
        pct_input(ns("alpha_fisher"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_fisher"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        numericInput(ns("ratio_fisher"), with_tip("Allocation ratio (group 2 : group 1)", "allocation_ratio"), value = 2, min = 0.1, step = 0.1),
        advanced_options_ui(ns, id = "adv_fisher",
          selectInput(
            ns("alternative_fisher"), "Alternative hypothesis",
            choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
          ))
      ),
      conditionalPanel(
        condition = design_is("boschloo"),
        pct_input(ns("p1_boschloo"), "p1 (group 1 proportion)", 0.30, min = 0, max = 1, step = 0.01),
        pct_input(ns("p2_boschloo"), "p2 (group 2 proportion)", 0.60, min = 0, max = 1, step = 0.01),
        pct_input(ns("alpha_boschloo"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_boschloo"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        numericInput(ns("ratio_boschloo"), with_tip("Allocation ratio (group 2 : group 1)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1),
        advanced_options_ui(ns, id = "adv_boschloo",
          selectInput(
            ns("alternative_boschloo"), "Alternative hypothesis",
            choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
          ))
      ),
      conditionalPanel(
        condition = design_is("poisson"),
        numericInput(ns("rate0_poisson"), "rate0 (reference/standard rate)", value = 5, min = 0.0001, step = 0.1),
        numericInput(ns("rate1_poisson"), "rate1 (expected/anticipated true rate)", value = 10, min = 0.0001, step = 0.1),
        pct_input(ns("alpha_poisson"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_poisson"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        advanced_options_ui(ns, id = "adv_poisson",
          selectInput(
            ns("alternative_poisson"), "Alternative hypothesis",
            choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
          ))
      ),
      conditionalPanel(
        condition = design_is("sign"),
        pct_input(ns("p_pos_sign"), "Expected proportion of pairs with a positive difference", 0.7, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("alpha_sign"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_sign"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        advanced_options_ui(ns, id = "adv_sign",
          selectInput(
            ns("alternative_sign"), "Alternative hypothesis",
            choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
          ))
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(exact_tests_content$binomial$title),
      render_formula_block(exact_tests_content$binomial$formula_latex),
      shiny::markdown(exact_tests_content$binomial$explanation),
      h5("Worked example"),
      shiny::markdown(exact_tests_content$binomial$worked_example),
      hr(),
      h4(exact_tests_content$fisher$title),
      render_formula_block(exact_tests_content$fisher$formula_latex),
      shiny::markdown(exact_tests_content$fisher$explanation),
      h5("Worked example"),
      shiny::markdown(exact_tests_content$fisher$worked_example),
      hr(),
      h4(exact_tests_content$boschloo$title),
      render_formula_block(exact_tests_content$boschloo$formula_latex),
      shiny::markdown(exact_tests_content$boschloo$explanation),
      h5("Worked example"),
      shiny::markdown(exact_tests_content$boschloo$worked_example),
      hr(),
      h4(exact_tests_content$poisson$title),
      render_formula_block(exact_tests_content$poisson$formula_latex),
      shiny::markdown(exact_tests_content$poisson$explanation),
      h5("Worked example"),
      shiny::markdown(exact_tests_content$poisson$worked_example),
      hr(),
      h4(exact_tests_content$sign_test$title),
      render_formula_block(exact_tests_content$sign_test$formula_latex),
      shiny::markdown(exact_tests_content$sign_test$explanation),
      h5("Worked example"),
      shiny::markdown(exact_tests_content$sign_test$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(exact_tests_content$binomial$title),
      p(strong("Citation: "), exact_tests_content$binomial$citation),
      p(strong("Implemented via: "), code(exact_tests_content$binomial$backend)),
      hr(),
      h4(exact_tests_content$fisher$title),
      p(strong("Citation: "), exact_tests_content$fisher$citation),
      p(strong("Implemented via: "), code(exact_tests_content$fisher$backend)),
      hr(),
      h4(exact_tests_content$boschloo$title),
      p(strong("Citation: "), exact_tests_content$boschloo$citation),
      p(strong("Implemented via: "), code(exact_tests_content$boschloo$backend)),
      hr(),
      h4(exact_tests_content$poisson$title),
      p(strong("Citation: "), exact_tests_content$poisson$citation),
      p(strong("Implemented via: "), code(exact_tests_content$poisson$backend)),
      hr(),
      h4(exact_tests_content$sign_test$title),
      p(strong("Citation: "), exact_tests_content$sign_test$citation),
      p(strong("Implemented via: "), code(exact_tests_content$sign_test$backend)),
      verification_ui("exact_tests")
    )
  )
}

mod_exact_tests_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)

      if (input$design == "binomial") {
        req(pct_value(input, "p0"), pct_value(input, "p1_bin"), pct_value(input, "alpha_bin"), pct_value(input, "power_bin"), input$alternative_bin)
        tryCatch(
          list(ok = TRUE, value = calc_binomial_exact(
            p0 = pct_value(input, "p0"), p1 = pct_value(input, "p1_bin"), alpha = pct_value(input, "alpha_bin"),
            power = pct_value(input, "power_bin"), alternative = input$alternative_bin
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "fisher") {
        req(pct_value(input, "p1_fisher"), pct_value(input, "p2_fisher"), pct_value(input, "alpha_fisher"), pct_value(input, "power_fisher"),
            input$ratio_fisher, input$alternative_fisher)
        tryCatch(
          list(ok = TRUE, value = calc_fisher_exact(
            p1 = pct_value(input, "p1_fisher"), p2 = pct_value(input, "p2_fisher"), alpha = pct_value(input, "alpha_fisher"),
            power = pct_value(input, "power_fisher"), ratio = input$ratio_fisher,
            alternative = input$alternative_fisher
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "boschloo") {
        req(pct_value(input, "p1_boschloo"), pct_value(input, "p2_boschloo"), pct_value(input, "alpha_boschloo"), pct_value(input, "power_boschloo"),
            input$ratio_boschloo, input$alternative_boschloo)
        tryCatch(
          list(ok = TRUE, value = calc_boschloo_exact(
            p1 = pct_value(input, "p1_boschloo"), p2 = pct_value(input, "p2_boschloo"), alpha = pct_value(input, "alpha_boschloo"),
            power = pct_value(input, "power_boschloo"), ratio = input$ratio_boschloo,
            alternative = input$alternative_boschloo
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "poisson") {
        req(input$rate0_poisson, input$rate1_poisson, pct_value(input, "alpha_poisson"),
            pct_value(input, "power_poisson"), input$alternative_poisson)
        tryCatch(
          list(ok = TRUE, value = calc_poisson_exact(
            rate0 = input$rate0_poisson, rate1 = input$rate1_poisson,
            alpha = pct_value(input, "alpha_poisson"), power = pct_value(input, "power_poisson"),
            alternative = input$alternative_poisson
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(pct_value(input, "p_pos_sign"), pct_value(input, "alpha_sign"), pct_value(input, "power_sign"), input$alternative_sign)
        tryCatch(
          list(ok = TRUE, value = calc_sign_test(
            p_pos = pct_value(input, "p_pos_sign"), alpha = pct_value(input, "alpha_sign"),
            power = pct_value(input, "power_sign"), alternative = input$alternative_sign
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
      if (input$design %in% c("fisher", "boschloo")) {
        tagList(
          p(strong("Required sample size per group: "), sprintf("n1 = %d, n2 = %d", v$n1, v$n2)),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Achieved exact power at this n: %.4f", v$achieved_power))
        )
      } else if (input$design == "poisson") {
        tagList(
          p(strong("Required person-time: "), v$person_time),
          p(sprintf("Expected number of events at rate1: %.2f", v$expected_events)),
          p(sprintf("Achieved exact power at this person-time: %.4f", v$achieved_power))
        )
      } else {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("Achieved exact power at this n: %.4f", v$achieved_power))
        )
      }
    })

    render_export_handlers(output, result, function() {
      key <- input$design
      remap <- c("sign" = "sign_test")
      exact_tests_content[[if (key %in% names(remap)) remap[[key]] else key]]
    }, card = TRUE)

    # Power curves (ROADMAP P1 item 10): every exact design searches for the
    # smallest n whose exact power reaches the target, which costs
    # ~0.2-2.1 s per call, so all but the Poisson one are click-gated with a
    # short grid; the Poisson design (~0.05 s) stays live.
    render_power_curves(output, function() {
      req(input$design)
      axis_power <- function(n) list(param = "power", values = curve_range_power(n = n))
      if (input$design == "binomial") {
        req(pct_value(input, "p0"), pct_value(input, "p1_bin"), pct_value(input, "alpha_bin"), pct_value(input, "power_bin"), input$alternative_bin)
        list(
          calc_fn = calc_binomial_exact,
          args = list(p0 = pct_value(input, "p0"), p1 = pct_value(input, "p1_bin"), alpha = pct_value(input, "alpha_bin"),
                       power = pct_value(input, "power_bin"), alternative = input$alternative_bin),
          effect = list(param = "p1", values = curve_range_proportion(n = 10), label = "p1 (expected proportion)"),
          power = axis_power(10),
          gated = list(note = "Each point is an exact-power search (~0.4 s), so these 20 points take about 5-10 seconds.")
        )
      } else if (input$design == "fisher") {
        req(pct_value(input, "p1_fisher"), pct_value(input, "p2_fisher"), pct_value(input, "alpha_fisher"), pct_value(input, "power_fisher"),
            input$ratio_fisher, input$alternative_fisher)
        list(
          calc_fn = calc_fisher_exact,
          args = list(p1 = pct_value(input, "p1_fisher"), p2 = pct_value(input, "p2_fisher"), alpha = pct_value(input, "alpha_fisher"),
                       power = pct_value(input, "power_fisher"), ratio = input$ratio_fisher,
                       alternative = input$alternative_fisher),
          effect = list(param = "p2", values = curve_range_proportion(n = 10), label = "p2 (group 2 proportion)"),
          power = axis_power(10),
          gated = list(note = "Each point is an exact-power search (~0.7 s), so these 20 points take about 10-15 seconds.")
        )
      } else if (input$design == "boschloo") {
        req(pct_value(input, "p1_boschloo"), pct_value(input, "p2_boschloo"), pct_value(input, "alpha_boschloo"), pct_value(input, "power_boschloo"),
            input$ratio_boschloo, input$alternative_boschloo)
        list(
          calc_fn = calc_boschloo_exact,
          args = list(p1 = pct_value(input, "p1_boschloo"), p2 = pct_value(input, "p2_boschloo"), alpha = pct_value(input, "alpha_boschloo"),
                       power = pct_value(input, "power_boschloo"), ratio = input$ratio_boschloo,
                       alternative = input$alternative_boschloo),
          effect = list(param = "p2", values = curve_range_proportion(n = 8), label = "p2 (group 2 proportion)"),
          power = axis_power(8),
          gated = list(note = "Each point is an unconditional exact-power search (~2 s), so these 16 points take about 40 seconds.")
        )
      } else if (input$design == "poisson") {
        req(input$rate0_poisson, input$rate1_poisson, pct_value(input, "alpha_poisson"),
            pct_value(input, "power_poisson"), input$alternative_poisson)
        list(
          calc_fn = calc_poisson_exact,
          args = list(rate0 = input$rate0_poisson, rate1 = input$rate1_poisson,
                       alpha = pct_value(input, "alpha_poisson"), power = pct_value(input, "power_poisson"),
                       alternative = input$alternative_poisson),
          effect = list(param = "rate1", values = curve_range_multiplicative(input$rate0_poisson, 0.3, 4, n = 20),
                        label = "rate1 (expected true rate)"),
          power = axis_power(20)
        )
      } else {
        req(pct_value(input, "p_pos_sign"), pct_value(input, "alpha_sign"), pct_value(input, "power_sign"), input$alternative_sign)
        list(
          calc_fn = calc_sign_test,
          args = list(p_pos = pct_value(input, "p_pos_sign"), alpha = pct_value(input, "alpha_sign"),
                       power = pct_value(input, "power_sign"), alternative = input$alternative_sign),
          effect = list(param = "p_pos", values = curve_range_proportion(n = 10),
                        label = "Proportion of pairs with a positive difference"),
          power = axis_power(10),
          gated = list(note = "Each point is an exact-power search (~0.2 s), so these 20 points take about 15 seconds.")
        )
      }
    }, input = input)
  })
}
