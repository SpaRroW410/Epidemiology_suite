# Crossover and N-of-1 Trials module: Calculate / Formula-Help / Reference
# sub-tabs. A design radio (as in mod_tost.R, docs/SDD.md #8): the 2x2
# crossover trial, and the randomized evaluation of personalized (N-of-1)
# trials (Cheung & Mitsumoto 2022).

crossover_meta <- list(
  id = "crossover",
  nav_title = "Crossover and N-of-1 Trials"
)

mod_crossover_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c("2x2 crossover trial (continuous outcome)" = "two_by_two",
                    "Personalized (N-of-1) trials vs. standard of care: patients needed" = "nof1_program")
      ),
      conditionalPanel(
        condition = design_is("two_by_two"),
        numericInput(ns("delta"), "True mean difference to detect (delta)", value = 0.2, step = 0.05),
        radioButtons(ns("sd_type"), "The standard deviation I have is",
                     choices = c("of each subject's difference between the two treatments" = "differences",
                                 "within-subject (repeated measurements on one treatment, or a mixed model's residual SD)" = "within")),
        numericInput(ns("sigma"), "Standard deviation (sigma)", value = 0.4, min = 0.0001, step = 0.05),
        pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("nof1_program"),
        radioButtons(ns("n1_effect_scale"), "The treatment effect is given as",
                     choices = c("the difference between B and A" = "difference",
                                 "half that difference (sigma_B and mu_B of the paper)" = "half")),
        numericInput(ns("n1_sd_effect"), "SD of the treatment effect between patients (heterogeneity)",
                     value = 9.6, min = 0.0001, step = 0.1),
        fluidRow(
          column(6, numericInput(ns("n1_sd_between"), "Between-patient SD of the outcome (sigma_A)", value = 4.8, min = 0, step = 0.1)),
          column(6, numericInput(ns("n1_sd_within"), "Within-patient SD of one period's outcome (sigma)", value = 1.6,
                                 min = 0.0001, step = 0.1))
        ),
        fluidRow(
          column(6, numericInput(ns("n1_periods"), "Treatment periods in all (T)", value = 18, min = 3, step = 1)),
          column(6, numericInput(ns("n1_m"), "Experimentation periods (m, even)", value = 4, min = 2, step = 2))
        ),
        numericInput(ns("n1_rho"), "Correlation between periods of one patient (rho)", value = 0, min = 0, max = 0.99, step = 0.1),
        numericInput(ns("n1_mean_effect"), "Average effect of B over A (0 = neither better on average)", value = 0, step = 0.1),
        conditionalPanel(
          condition = sprintf("input['%s'] != 0", ns("n1_mean_effect")),
          pct_input(ns("n1_p_soc_b"), "Probability that standard of care gives B (p1)", 0.5, min = 0.001, max = 0.999, step = 0.05)
        ),
        pct_input(ns("n1_alpha"), "One-sided significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("n1_power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(crossover_content$crossover_2x2$title),
      render_formula_block(crossover_content$crossover_2x2$formula_latex),
      shiny::markdown(crossover_content$crossover_2x2$explanation),
      h5("Worked example"),
      shiny::markdown(crossover_content$crossover_2x2$worked_example),
      hr(),
      h4(crossover_content$nof1_program$title),
      render_formula_block(crossover_content$nof1_program$formula_latex),
      shiny::markdown(crossover_content$nof1_program$explanation),
      h5("Worked example"),
      shiny::markdown(crossover_content$nof1_program$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(crossover_content$crossover_2x2$title),
      p(strong("Citation: "), crossover_content$crossover_2x2$citation),
      p(strong("Implemented via: "), code(crossover_content$crossover_2x2$backend)),
      hr(),
      h4(crossover_content$nof1_program$title),
      p(strong("Citation: "), crossover_content$nof1_program$citation),
      p(strong("Implemented via: "), code(crossover_content$nof1_program$backend)),
      verification_ui("crossover")
    )
  )
}

mod_crossover_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    design <- function() if (is.null(input$design)) "two_by_two" else input$design

    two_by_two_args <- function() {
      req(input$delta, input$sigma, pct_value(input, "alpha"), pct_value(input, "power"))
      list(delta = input$delta, sigma = input$sigma, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
           sd_type = if (is.null(input$sd_type)) "differences" else input$sd_type)
    }
    nof1_args <- function() {
      req(input$n1_sd_effect, !is.null(input$n1_sd_between), !is.na(input$n1_sd_between), input$n1_sd_within,
          input$n1_periods, input$n1_m, !is.null(input$n1_rho), !is.na(input$n1_rho),
          !is.null(input$n1_mean_effect), !is.na(input$n1_mean_effect),
          pct_value(input, "n1_alpha"), pct_value(input, "n1_power"))
      p_soc <- pct_value(input, "n1_p_soc_b")
      list(sd_effect = input$n1_sd_effect, sd_between = input$n1_sd_between, sd_within = input$n1_sd_within,
           periods = input$n1_periods, experiment_periods = input$n1_m, mean_effect = input$n1_mean_effect,
           p_soc_b = if (is.null(p_soc) || is.na(p_soc)) 0.5 else p_soc, rho = input$n1_rho,
           alpha = pct_value(input, "n1_alpha"), power = pct_value(input, "n1_power"),
           effect_scale = if (is.null(input$n1_effect_scale)) "difference" else input$n1_effect_scale)
    }

    result <- reactive({
      if (design() == "nof1_program") {
        args <- nof1_args()
        tryCatch(list(ok = TRUE, value = do.call(calc_nof1_program, args)),
                 error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
      } else {
        args <- two_by_two_args()
        tryCatch(list(ok = TRUE, value = do.call(calc_crossover_2x2, args)),
                 error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
      }
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      if (design() == "nof1_program") {
        m_star <- v$m_patient_optimal
        tagList(
          p(strong("Patients per arm: "), v$n_per_arm),
          p(strong("Total (N-of-1 arm + standard of care): "), v$n_total),
          p(sprintf("Quality improvement expected from the N-of-1 trials (Delta): %.2f; power with %d per arm: %.3f",
                    v$delta, v$n_per_arm, v$achieved_power)),
          if (!is.na(m_star)) p(class = "text-muted small", sprintf(
            "Best experimentation length for the patient's own outcome (equation 4.2): m* = %.1f periods%s.",
            m_star, if (m_star < 2) ", below the shortest balanced phase of 2" else ""))
        )
      } else {
        tagList(
          p(strong("Subjects per sequence: "), v$n_per_sequence),
          p(strong("Total sample size (both sequences): "), v$n_total),
          if (identical(v$inputs$sd_type, "within")) p(sprintf("SD of the differences used: %.4g x sqrt(2) = %.4g", v$inputs$sigma, v$sd_difference))
        )
      }
    })

    render_export_handlers(output, result, function() crossover_content[[if (design() == "nof1_program") "nof1_program" else "crossover_2x2"]],
                           card = TRUE)

    render_power_curves(output, function() {
      if (design() == "nof1_program") {
        args <- nof1_args()
        list(
          calc_fn = calc_nof1_program,
          args = args,
          effect = list(param = "sd_effect", values = curve_range_within(args$sd_effect / 4, 3 * args$sd_effect),
                        label = "SD of the treatment effect between patients"),
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        args <- two_by_two_args()
        list(
          calc_fn = calc_crossover_2x2,
          args = args,
          effect = list(param = "delta", values = curve_range_around(0, 3 * input$sigma), label = "delta (true mean difference)"),
          power = list(param = "power", values = curve_range_power())
        )
      }
    })
  })
}
