# MANOVA / Hotelling's T-Squared module: Calculate / Formula-Help /
# Reference sub-tabs. Follows the same module contract as mod_cohort.R
# (docs/SDD.md #8) -- a single calculation, no design radio needed.

manova_meta <- list(
  id = "manova",
  nav_title = "MANOVA / Hotelling's T-squared"
)

mod_manova_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      numericInput(ns("p"), "Number of response variables (p)", value = 3, min = 1, step = 1),
      numericInput(ns("d2"), "Squared Mahalanobis distance (D-squared)",
                   value = 0.25, min = 0.0001, step = 0.01),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(manova_content$hotelling$title),
      render_formula_block(manova_content$hotelling$formula_latex),
      shiny::markdown(manova_content$hotelling$explanation),
      h5("Worked example"),
      shiny::markdown(manova_content$hotelling$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(manova_content$hotelling$title),
      p(strong("Citation: "), manova_content$hotelling$citation),
      p(strong("Implemented via: "), code(manova_content$hotelling$backend)),
      verification_ui("manova")
    )
  )
}

mod_manova_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$p, input$d2, pct_value(input, "alpha"), pct_value(input, "power"))
      tryCatch(
        list(ok = TRUE, value = calc_manova_hotelling(
          p = input$p, d2 = input$d2, alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
        )),
        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
      )
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      tagList(
        p(strong("Required sample size per group: "), v$n_per_group),
        p(strong("Total sample size: "), v$n_total),
        p(sprintf("Achieved power at this n: %.4f", v$achieved_power))
      )
    })

    render_export_handlers(output, result, function() manova_content$hotelling, card = TRUE)

    render_power_curves(output, function() {
      req(input$p, input$d2, pct_value(input, "alpha"), pct_value(input, "power"))
      list(
        calc_fn = calc_manova_hotelling,
        args = list(p = input$p, d2 = input$d2, alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
        effect = list(param = "d2", values = curve_range_multiplicative(input$d2), label = "D-squared (Mahalanobis distance)"),
        power = list(param = "power", values = curve_range_power())
      )
    })
  })
}
