# Competing Risks module: Calculate / Formula-Help / Reference sub-tabs.
# Single design (no design radio, following mod_manova.R's pattern).

competing_risks_meta <- list(
  id = "competing_risks",
  nav_title = "Competing Risks"
)

mod_competing_risks_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      numericInput(ns("lambda_11"), "Cause-1 cause-specific hazard, group 1 (lambda_11)",
                   value = 0.3, min = 0.0001, step = 0.01),
      numericInput(ns("hr_1"), "Cause-1 cause-specific hazard ratio (hr_1)", value = 1.44, min = 0.001, step = 0.01),
      numericInput(ns("hr_all"), "Any-cause hazard ratio (hr_all)", value = 1.33, min = 0.001, step = 0.01),
      numericInput(ns("rr"), "Relative risk, cause-1 vs. any-cause failure, group 1 (rr)",
                   value = 0.8, min = 0.001, max = 0.999, step = 0.01),
      numericInput(ns("accrual"), "Accrual (enrollment) period length", value = 1, min = 0, step = 0.1),
      numericInput(ns("follow_up"), "Total follow-up period", value = 8, min = 0.001, step = 0.5),
      pct_input(ns("attrition"), "Attrition (loss to follow-up) rate", 0.1, min = 0, max = 0.999, step = 0.01),
      pct_input(ns("a1"), "Allocation proportion to group 1", 0.5, min = 0.001, max = 0.999, step = 0.01),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(competing_risks_content$joint$title),
      render_formula_block(competing_risks_content$joint$formula_latex),
      shiny::markdown(competing_risks_content$joint$explanation),
      h5("Worked example"),
      shiny::markdown(competing_risks_content$joint$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(competing_risks_content$joint$title),
      p(strong("Citation: "), competing_risks_content$joint$citation),
      p(strong("Implemented via: "), code(competing_risks_content$joint$backend)),
      verification_ui("competing_risks")
    )
  )
}

mod_competing_risks_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$lambda_11, input$hr_1, input$hr_all, input$rr, input$accrual,
          input$follow_up, pct_value(input, "attrition"), pct_value(input, "a1"), pct_value(input, "alpha"), pct_value(input, "power"))
      tryCatch(
        list(ok = TRUE, value = calc_competing_risks_joint(
          lambda_11 = input$lambda_11, hr_1 = input$hr_1, hr_all = input$hr_all,
          rr = input$rr, accrual = input$accrual, follow_up = input$follow_up,
          attrition = pct_value(input, "attrition"), a1 = pct_value(input, "a1"),
          alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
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
        p(strong("Chi-square joint test: "),
          sprintf("%d cause-1 events, %d total patients", v$chi2_events, v$chi2_n)),
        p(strong("Maximum joint test: "),
          sprintf("%d cause-1 events, %d total patients", v$max_events, v$max_n)),
        p(strong("Bonferroni joint test: "),
          sprintf("%d cause-1 events, %d total patients", v$bonferroni_events, v$bonferroni_n))
      )
    })

    render_export_handlers(output, result, function() competing_risks_content$joint, card = TRUE, headline_fn = function() {
      res <- result()
      if (!isTRUE(res$ok)) return(NULL)
      v <- res$value
      list(label = "Required number of patients (chi-square joint test)", value = v$chi2_n,
           sub = sprintf("%d cause-1 events. Maximum test: %d patients; Bonferroni: %d.", v$chi2_events, v$max_n, v$bonferroni_n))
    })

    render_power_curves(output, function() {
      req(input$lambda_11, input$hr_1, input$hr_all, input$rr, input$accrual,
          input$follow_up, pct_value(input, "attrition"), pct_value(input, "a1"), pct_value(input, "alpha"), pct_value(input, "power"))
      list(
        calc_fn = calc_competing_risks_joint,
        args = list(lambda_11 = input$lambda_11, hr_1 = input$hr_1, hr_all = input$hr_all,
                     rr = input$rr, accrual = input$accrual, follow_up = input$follow_up,
                     attrition = pct_value(input, "attrition"), a1 = pct_value(input, "a1"),
                     alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
        effect = list(param = "hr_1", values = curve_range_ratio(), label = "Cause-1 hazard ratio (hr_1)"),
        power = list(param = "power", values = curve_range_power())
      )
    })
  })
}
