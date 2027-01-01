# Variance Tests module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same design-radio pattern as mod_rate.R (docs/SDD.md #8):
# a single-variance chi-squared test against a reference SD, or a
# two-variance F test comparing two groups' SDs.

variance_meta <- list(
  id = "variance",
  nav_title = "Variance Tests"
)

mod_variance_ui <- function(id) {
  ns <- NS(id)

  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c(
          "Single-variance test (vs. a reference SD)" = "single",
          "Two-variance test (compare two groups)" = "two",
          "Precision-based SD estimation (CI width, no test)" = "sd_precision"
        ),
        selected = "single"
      ),
      conditionalPanel(
        condition = design_is("single"),
        numericInput(ns("sigma0"), "Reference standard deviation (sigma0)", value = 10, min = 0.0001, step = 0.1),
        numericInput(ns("sigma1"), "Assumed true standard deviation (sigma1)", value = 14, min = 0.0001, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("two"),
        numericInput(ns("sigma1_two"), "Assumed standard deviation, group 1", value = 10, min = 0.0001, step = 0.1),
        numericInput(ns("sigma2_two"), "Assumed standard deviation, group 2", value = 14, min = 0.0001, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("sd_precision"),
        numericInput(ns("target_width"), "Target CI width for sigma (as a multiple of the observed SD)",
                     value = 0.5, min = 0.001, step = 0.05)
      ),
      conditionalPanel(
        condition = paste0("!(", design_is("sd_precision"), ")"),
        pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      advanced_options_ui(
        ns, condition = paste0("!(", design_is("sd_precision"), ")"),
        selectInput(
          ns("alternative"), "Alternative hypothesis",
          choices = c("Two-sided" = "two.sided", "Greater" = "greater", "Less" = "less")
        )
      ),
      conditionalPanel(
        condition = design_is("sd_precision"),
        conf_choice_input(ns, "conf_level", label = "Confidence level", value = 0.95)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(variance_content$single$title),
      render_formula_block(variance_content$single$formula_latex),
      shiny::markdown(variance_content$single$explanation),
      h5("Worked example"),
      shiny::markdown(variance_content$single$worked_example),
      hr(),
      h4(variance_content$two$title),
      render_formula_block(variance_content$two$formula_latex),
      shiny::markdown(variance_content$two$explanation),
      h5("Worked example"),
      shiny::markdown(variance_content$two$worked_example),
      hr(),
      h4(variance_content$sd_precision$title),
      render_formula_block(variance_content$sd_precision$formula_latex),
      shiny::markdown(variance_content$sd_precision$explanation),
      h5("Worked example"),
      shiny::markdown(variance_content$sd_precision$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(variance_content$single$title),
      p(strong("Citation: "), variance_content$single$citation),
      p(strong("Implemented via: "), code(variance_content$single$backend)),
      hr(),
      h4(variance_content$two$title),
      p(strong("Citation: "), variance_content$two$citation),
      p(strong("Implemented via: "), code(variance_content$two$backend)),
      hr(),
      h4(variance_content$sd_precision$title),
      p(strong("Citation: "), variance_content$sd_precision$citation),
      p(strong("Implemented via: "), code(variance_content$sd_precision$backend)),
      verification_ui("variance")
    )
  )
}

mod_variance_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)

      tryCatch({
        value <- if (input$design == "single") {
          req(input$sigma0, input$sigma1, pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
          calc_variance_single(
            sigma0 = input$sigma0, sigma1 = input$sigma1,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            alternative = input$alternative
          )
        } else if (input$design == "two") {
          req(input$sigma1_two, input$sigma2_two, pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
          calc_variance_two(
            sigma1 = input$sigma1_two, sigma2 = input$sigma2_two,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            alternative = input$alternative
          )
        } else {
          req(input$target_width, conf_choice_value(input, "conf_level"))
          calc_variance_sd_precision(
            target_width = input$target_width, conf_level = conf_choice_value(input, "conf_level")
          )
        }
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      if (res$design == "single") {
        p(strong("Required sample size: "), v$n)
      } else if (res$design == "two") {
        tagList(
          p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total)
        )
      } else {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("At this n, the %.0f%% CI for sigma spans %.2fx to %.2fx whatever SD is observed.",
                     v$inputs$conf_level * 100, v$lower_mult, v$upper_mult))
        )
      }
    })

    render_export_handlers(output, result, function() variance_content[[input$design]], card = TRUE)

    # Power curves (ROADMAP P1 item 10): wired for "single"/"two".
    # "sd_precision" has no power argument (it isn't a hypothesis test).
    render_power_curves(output, function() {
      if (input$design == "single") {
        req(input$sigma0, input$sigma1, pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_variance_single,
          args = list(sigma0 = input$sigma0, sigma1 = input$sigma1, alpha = pct_value(input, "alpha"),
                       power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "sigma1", values = curve_range_multiplicative(input$sigma0),
                        label = "sigma1 (assumed true SD)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "two") {
        req(input$sigma1_two, input$sigma2_two, pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_variance_two,
          args = list(sigma1 = input$sigma1_two, sigma2 = input$sigma2_two, alpha = pct_value(input, "alpha"),
                       power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "sigma2", values = curve_range_multiplicative(input$sigma1_two),
                        label = "sigma2 (group 2 SD)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "sd_precision") {
        req(input$target_width, conf_choice_value(input, "conf_level"))
        list(
          calc_fn = calc_variance_sd_precision,
          args = list(target_width = input$target_width, conf_level = conf_choice_value(input, "conf_level")),
          effect = list(param = "target_width", values = curve_range_multiplicative(input$target_width, 0.3, 3),
                      label = "Target CI width (multiple of the observed SD)",
                      title = "Required n vs. target CI width"),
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
