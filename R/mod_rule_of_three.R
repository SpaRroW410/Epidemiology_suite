# Rule of Three module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same design-radio pattern as mod_tost.R (docs/SDD.md #8).
# Like Pilot/Feasibility, this is a closed-form rule-of-thumb tool, not a
# formal hypothesis-test power calculation.

rule_of_three_meta <- list(
  id = "rule_of_three",
  nav_title = "Rule of Three"
)

mod_rule_of_three_ui <- function(id) {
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
          "Upper bound on the true rate, given zero events observed" = "bound",
          "Sample size to detect at least one event" = "n_required",
          "Detect at least one case, imperfect test (finite population)" = "detect_imperfect"
        )
      ),
      conditionalPanel(
        condition = design_is("bound"),
        numericInput(ns("n"), "Subjects observed (with zero events seen)", value = 30, min = 1, step = 1),
        conf_choice_input(ns, "conf_level_bound", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("n_required"),
        pct_input(ns("p"), "Assumed true event rate", 0.01, min = 0.0001, max = 0.9999, step = 0.001),
        pct_input(ns("conf_level_n"), "Desired probability of observing >= 1 event", 0.95, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("detect_imperfect"),
        numericInput(ns("N_detect"), "Total population size (N)", value = 1000, min = 1, step = 1),
        pct_input(ns("prev_detect"), "Assumed prevalence, if present", 0.05, min = 0.0001, max = 0.9999, step = 0.001),
        selectInput(ns("n_tests_detect"), "Number of tests", choices = c("One" = "1", "Two" = "2")),
        pct_input(ns("se1_detect"), "Test 1 sensitivity (Se)", 0.90, min = 0.0001, max = 1, step = 0.01),
        pct_input(ns("sp1_detect"), "Test 1 specificity (Sp)", 1.00, min = 0.0001, max = 1, step = 0.01),
        conditionalPanel(
          condition = sprintf("input['%s'] == '2'", ns("n_tests_detect")),
          pct_input(ns("se2_detect"), "Test 2 sensitivity (Se)", 0.95, min = 0.0001, max = 1, step = 0.01),
          pct_input(ns("sp2_detect"), "Test 2 specificity (Sp)", 0.85, min = 0.0001, max = 1, step = 0.01),
          selectInput(ns("interpretation_detect"), "Interpretation",
                      choices = c("Series (both must be positive)" = "series",
                                  "Parallel (either positive suffices)" = "parallel"))
        ),
        conf_choice_input(ns, "conf_level_detect", label = "Confidence level", value = 0.95)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(rule_of_three_content$bound$title),
      render_formula_block(rule_of_three_content$bound$formula_latex),
      shiny::markdown(rule_of_three_content$bound$explanation),
      h5("Worked example"),
      shiny::markdown(rule_of_three_content$bound$worked_example),
      hr(),
      h4(rule_of_three_content$n_required$title),
      render_formula_block(rule_of_three_content$n_required$formula_latex),
      shiny::markdown(rule_of_three_content$n_required$explanation),
      h5("Worked example"),
      shiny::markdown(rule_of_three_content$n_required$worked_example),
      hr(),
      h4(rule_of_three_content$detect_imperfect$title),
      render_formula_block(rule_of_three_content$detect_imperfect$formula_latex),
      shiny::markdown(rule_of_three_content$detect_imperfect$explanation),
      h5("Worked example"),
      shiny::markdown(rule_of_three_content$detect_imperfect$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(rule_of_three_content$bound$title),
      p(strong("Citation: "), rule_of_three_content$bound$citation),
      p(strong("Implemented via: "), code(rule_of_three_content$bound$backend)),
      hr(),
      h4(rule_of_three_content$n_required$title),
      p(strong("Citation: "), rule_of_three_content$n_required$citation),
      p(strong("Implemented via: "), code(rule_of_three_content$n_required$backend)),
      hr(),
      h4(rule_of_three_content$detect_imperfect$title),
      p(strong("Citation: "), rule_of_three_content$detect_imperfect$citation),
      p(strong("Implemented via: "), code(rule_of_three_content$detect_imperfect$backend)),
      verification_ui("rule_of_three")
    )
  )
}

mod_rule_of_three_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)

      if (input$design == "bound") {
        req(input$n, conf_choice_value(input, "conf_level_bound"))
        tryCatch(
          list(ok = TRUE, value = calc_rule_of_three_bound(
            n = input$n, conf_level = conf_choice_value(input, "conf_level_bound")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "n_required") {
        req(pct_value(input, "p"), pct_value(input, "conf_level_n"))
        tryCatch(
          list(ok = TRUE, value = calc_rule_of_three_n(
            p = pct_value(input, "p"), conf_level = pct_value(input, "conf_level_n")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(input$N_detect, pct_value(input, "prev_detect"), input$n_tests_detect,
            pct_value(input, "se1_detect"), pct_value(input, "sp1_detect"), conf_choice_value(input, "conf_level_detect"))
        if (input$n_tests_detect == "1") {
          se <- pct_value(input, "se1_detect")
          sp <- pct_value(input, "sp1_detect")
          interpretation <- "series"
        } else {
          req(pct_value(input, "se2_detect"), pct_value(input, "sp2_detect"), input$interpretation_detect)
          se <- c(pct_value(input, "se1_detect"), pct_value(input, "se2_detect"))
          sp <- c(pct_value(input, "sp1_detect"), pct_value(input, "sp2_detect"))
          interpretation <- input$interpretation_detect
        }
        tryCatch(
          list(ok = TRUE, value = calc_detect_event_imperfect_test(
            N = input$N_detect, prev = pct_value(input, "prev_detect"), se = se, sp = sp,
            interpretation = interpretation, conf_level = conf_choice_value(input, "conf_level_detect")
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
      if (input$design == "bound") {
        tagList(
          p(strong("Approximate upper bound (\"3/n\" rule): "), sprintf("%.4f", v$approx_bound)),
          p(strong("Exact upper bound: "), sprintf("%.4f", v$exact_bound))
        )
      } else if (input$design == "n_required") {
        tagList(
          p(strong("Exact required sample size: "), v$n_exact),
          p(strong("Approximate (\"3/p\" rule): "), v$n_approx)
        )
      } else {
        tagList(
          p(strong("Required sample size (hypergeometric, finite population): "), v$n_hypergeometric),
          p(sprintf("(infinite-population/binomial approximation: %d)", v$n_binomial)),
          p(sprintf("Combined test performance: Se = %.4f, Sp = %.4f", v$combined_se, v$combined_sp))
        )
      }
    })

    render_export_handlers(output, result, function() rule_of_three_content[[input$design]], card = TRUE)

    # Precision curves (ROADMAP P1 item 10): a precision-based design has no
    # power, so its two curves are n against the key assumption and n against
    # the precision target.
    render_power_curves(output, function() {
      req(input$design)
      if (input$design == "n_required") {
        req(pct_value(input, "p"), pct_value(input, "conf_level_n"))
        list(
          calc_fn = calc_rule_of_three_n,
          args = list(p = pct_value(input, "p"), conf_level = pct_value(input, "conf_level_n")),
          effect = list(param = "p", values = curve_range_multiplicative(pct_value(input, "p"), 0.2, 3),
                      label = "Assumed event probability (p)",
                      title = "Required n vs. event probability"),
          power = list(param = "conf_level", values = curve_range_within(0.8, 0.99),
                      label = "Confidence level",
                      title = "Required n vs. confidence level")
        )
      } else if (input$design == "detect_imperfect") {
        req(input$N_detect, pct_value(input, "prev_detect"), input$n_tests_detect,
            pct_value(input, "se1_detect"), pct_value(input, "sp1_detect"), conf_choice_value(input, "conf_level_detect"))
        if (input$n_tests_detect == "1") {
          se <- pct_value(input, "se1_detect")
          sp <- pct_value(input, "sp1_detect")
          interpretation <- "series"
        } else {
          req(pct_value(input, "se2_detect"), pct_value(input, "sp2_detect"), input$interpretation_detect)
          se <- c(pct_value(input, "se1_detect"), pct_value(input, "se2_detect"))
          sp <- c(pct_value(input, "sp1_detect"), pct_value(input, "sp2_detect"))
          interpretation <- input$interpretation_detect
        }
        list(
          calc_fn = calc_detect_event_imperfect_test,
          args = list(N = input$N_detect, prev = pct_value(input, "prev_detect"), se = se, sp = sp,
                       interpretation = interpretation, conf_level = conf_choice_value(input, "conf_level_detect")),
          effect = list(param = "prev", values = curve_range_multiplicative(pct_value(input, "prev_detect"), 0.2, 3),
                      label = "Assumed prevalence, if present",
                      title = "Required n vs. prevalence"),
          power = list(param = "conf_level", values = curve_range_within(0.8, 0.99),
                      label = "Confidence level",
                      title = "Required n vs. confidence level")
        )
      } else {
        NULL
      }
    })
  })
}
