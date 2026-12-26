# Non-Inferiority module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same design-radio pattern as mod_proportion.R (docs/SDD.md #8).

noninferiority_meta <- list(
  id = "noninferiority",
  nav_title = "Non-Inferiority"
)

mod_noninferiority_ui <- function(id) {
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
          "Two means" = "means",
          "Two proportions" = "proportions",
          "Odds ratio" = "odds_ratio",
          "Relative risk (risk ratio) margin" = "relative_risk",
          "Hazard ratio (Cox PH)" = "hazard_ratio"
        )
      ),
      conditionalPanel(
        condition = design_is("means"),
        numericInput(ns("mean_new"), "Expected mean, new-treatment group", value = 0.20),
        numericInput(ns("mean_standard"), "Expected mean, standard-treatment group", value = 0.20),
        numericInput(ns("sd"), "Expected standard deviation", value = 0.10, min = 0.0001),
        numericInput(ns("margin"), "Non-inferiority margin (> 0)", value = 0.05, min = 0.0001),
        pct_input(ns("alpha"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        numericInput(ns("ratio"), with_tip("Allocation ratio (new : standard)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("proportions"),
        pct_input(ns("p_new"), "p (new-treatment group proportion)", 0.85, min = 0, max = 1, step = 0.01),
        pct_input(ns("p_standard"), "p (standard-treatment group proportion)", 0.65, min = 0, max = 1, step = 0.01),
        pct_input(ns("margin_prop"), "Non-inferiority margin", 0.10, min = 0.001, max = 0.99, step = 0.01, points = TRUE),
        pct_input(ns("alpha_prop"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_prop"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        numericInput(ns("ratio_prop"), with_tip("Allocation ratio (new : standard)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("odds_ratio"),
        pct_input(ns("pt_or"), "pt (probability of outcome, test/new-treatment group)", 0.6, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("pc_or"), "pc (probability of outcome, control/standard group)", 0.6, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("margin_or"), label_hint("Non-inferiority margin (log-odds-ratio scale)",
                                                 "below 0 when the outcome is good (cure): -0.5 is an odds ratio of 0.61; above 0 when it is bad (death, relapse): 0.26 is an odds ratio of 1.30"),
                     value = -0.5, step = 0.05),
        numericInput(ns("k_or"), with_tip("Allocation ratio (k = n_test/n_control)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1),
        pct_input(ns("alpha_or"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_or"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("relative_risk"),
        pct_input(ns("p_new_rr"), "Expected proportion with the outcome, new treatment", 0.85, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p_standard_rr"), "Expected proportion with the outcome, standard treatment", 0.85, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("rr_margin"), label_hint("Non-inferiority margin as a relative risk",
                                                 "below 1 for a favourable outcome (0.9 = keeps at least 90% of the standard's rate); above 1 for an unfavourable one (1.5 = at most 50% more events)"),
                     value = 0.9, min = 0.01, step = 0.05),
        pct_input(ns("alpha_rr"), "Significance level, one-sided (alpha)", 0.025, min = 0.001, max = 0.5, step = 0.005),
        pct_input(ns("power_rr"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        numericInput(ns("ratio_rr"), with_tip("Allocation ratio (new : standard)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("hazard_ratio"),
        numericInput(ns("hr_val"), "Expected hazard ratio (treatment vs. control)", value = 1, min = 0.001, step = 0.1),
        es_link_ui(ns, "hr_val"),
        numericInput(ns("margin_hr"), label_hint("Non-inferiority margin (log-hazard-ratio scale)",
                                                 "below 0 when the outcome is good (cure): -0.5 is a hazard ratio of 0.61; above 0 when it is bad (death, relapse): 0.26 is a hazard ratio of 1.30"),
                     value = 0.26, step = 0.05),
        pct_input(ns("p1_hr"), "p1 (proportion allocated to treatment)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("d_hr"), "d (probability of observing an event)", 0.8, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("alpha_hr"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_hr"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(noninferiority_content$means$title),
      render_formula_block(noninferiority_content$means$formula_latex),
      shiny::markdown(noninferiority_content$means$explanation),
      h5("Worked example"),
      shiny::markdown(noninferiority_content$means$worked_example),
      hr(),
      h4(noninferiority_content$proportions$title),
      render_formula_block(noninferiority_content$proportions$formula_latex),
      shiny::markdown(noninferiority_content$proportions$explanation),
      h5("Worked example"),
      shiny::markdown(noninferiority_content$proportions$worked_example),
      hr(),
      h4(noninferiority_content$odds_ratio$title),
      render_formula_block(noninferiority_content$odds_ratio$formula_latex),
      shiny::markdown(noninferiority_content$odds_ratio$explanation),
      h5("Worked example"),
      shiny::markdown(noninferiority_content$odds_ratio$worked_example),
      hr(),
      h4(noninferiority_content$relative_risk$title),
      render_formula_block(noninferiority_content$relative_risk$formula_latex),
      shiny::markdown(noninferiority_content$relative_risk$explanation),
      h5("Worked example"),
      shiny::markdown(noninferiority_content$relative_risk$worked_example),
      hr(),
      h4(noninferiority_content$hazard_ratio$title),
      render_formula_block(noninferiority_content$hazard_ratio$formula_latex),
      shiny::markdown(noninferiority_content$hazard_ratio$explanation),
      h5("Worked example"),
      shiny::markdown(noninferiority_content$hazard_ratio$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(noninferiority_content$means$title),
      p(strong("Citation: "), noninferiority_content$means$citation),
      p(strong("Implemented via: "), code(noninferiority_content$means$backend)),
      hr(),
      h4(noninferiority_content$proportions$title),
      p(strong("Citation: "), noninferiority_content$proportions$citation),
      p(strong("Implemented via: "), code(noninferiority_content$proportions$backend)),
      hr(),
      h4(noninferiority_content$odds_ratio$title),
      p(strong("Citation: "), noninferiority_content$odds_ratio$citation),
      p(strong("Implemented via: "), code(noninferiority_content$odds_ratio$backend)),
      hr(),
      h4(noninferiority_content$relative_risk$title),
      p(strong("Citation: "), noninferiority_content$relative_risk$citation),
      p(strong("Implemented via: "), code(noninferiority_content$relative_risk$backend)),
      hr(),
      h4(noninferiority_content$hazard_ratio$title),
      p(strong("Citation: "), noninferiority_content$hazard_ratio$citation),
      p(strong("Implemented via: "), code(noninferiority_content$hazard_ratio$backend)),
      verification_ui("noninferiority")
    )
  )
}

mod_noninferiority_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    es_links_server(input, session)
    result <- reactive({
      req(input$design)

      if (input$design == "means") {
        req(input$mean_new, input$mean_standard, input$sd, input$margin,
            pct_value(input, "alpha"), pct_value(input, "power"), input$ratio)
        tryCatch(
          list(ok = TRUE, value = calc_noninferiority_means(
            mean_new = input$mean_new, mean_standard = input$mean_standard,
            sd = input$sd, margin = input$margin,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), ratio = input$ratio
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "proportions") {
        req(pct_value(input, "p_new"), pct_value(input, "p_standard"), pct_value(input, "margin_prop"), pct_value(input, "alpha_prop"),
            pct_value(input, "power_prop"), input$ratio_prop)
        tryCatch(
          list(ok = TRUE, value = calc_noninferiority_proportions(
            p_new = pct_value(input, "p_new"), p_standard = pct_value(input, "p_standard"), margin = pct_value(input, "margin_prop"),
            alpha = pct_value(input, "alpha_prop"), power = pct_value(input, "power_prop"), ratio = input$ratio_prop
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "odds_ratio") {
        req(pct_value(input, "pt_or"), pct_value(input, "pc_or"), input$margin_or, input$k_or, pct_value(input, "alpha_or"), pct_value(input, "power_or"))
        tryCatch(
          list(ok = TRUE, value = calc_noninferiority_or(
            pt = pct_value(input, "pt_or"), pc = pct_value(input, "pc_or"), margin = input$margin_or,
            k = input$k_or, alpha = pct_value(input, "alpha_or"), power = pct_value(input, "power_or")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "relative_risk") {
        req(pct_value(input, "p_new_rr"), pct_value(input, "p_standard_rr"), input$rr_margin, pct_value(input, "alpha_rr"),
            pct_value(input, "power_rr"), input$ratio_rr)
        tryCatch(
          list(ok = TRUE, value = calc_noninferiority_rr(
            p_new = pct_value(input, "p_new_rr"), p_standard = pct_value(input, "p_standard_rr"), rr_margin = input$rr_margin,
            alpha = pct_value(input, "alpha_rr"), power = pct_value(input, "power_rr"), ratio = input$ratio_rr
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(input$hr_val, input$margin_hr, pct_value(input, "p1_hr"), pct_value(input, "d_hr"), pct_value(input, "alpha_hr"), pct_value(input, "power_hr"))
        tryCatch(
          list(ok = TRUE, value = calc_noninferiority_hr(
            hr = input$hr_val, margin = input$margin_hr, p1 = pct_value(input, "p1_hr"),
            d = pct_value(input, "d_hr"), alpha = pct_value(input, "alpha_hr"), power = pct_value(input, "power_hr")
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
      if (input$design %in% c("means", "proportions", "relative_risk")) {
        tagList(
          p(strong("Required sample size, new group: "), v$n_new),
          p(strong("Required sample size, standard group: "), v$n_standard),
          p(strong("Total sample size: "), v$n_total),
          if (input$design == "relative_risk")
            p(sprintf("Expected relative risk %.4f against a margin of %s (%s outcome: non-inferior if the relative risk is %s the margin).",
                      v$rr, format(v$inputs$rr_margin), v$direction, if (v$direction == "favourable") "above" else "below"))
        )
      } else if (input$design == "odds_ratio") {
        tagList(
          p(strong("Required sample size, test group: "), v$n_test),
          p(strong("Required sample size, control group: "), v$n_control),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Implied odds ratio: %.4f; the margin %s is an odds ratio of %.2f (non-inferior if the odds ratio is %s it).",
                    v$or, format(v$inputs$margin), exp(v$inputs$margin), if (v$inputs$margin > 0) "below" else "above"))
        )
      } else {
        tagList(
          p(strong("Required total sample size: "), v$n),
          p(sprintf("The margin %s is a hazard ratio of %.2f (non-inferior if the hazard ratio is %s it).",
                    format(v$inputs$margin), exp(v$inputs$margin), if (v$inputs$margin > 0) "below" else "above"))
        )
      }
    })

    render_export_handlers(output, result, function() noninferiority_content[[input$design]], card = TRUE)

    # Power curves (ROADMAP P1 item 10): all four designs have a single
    # scalar effect parameter and a power argument.
    render_power_curves(output, function() {
      if (input$design == "means") {
        req(input$mean_new, input$mean_standard, input$sd, input$margin,
            pct_value(input, "alpha"), pct_value(input, "power"), input$ratio)
        list(
          calc_fn = calc_noninferiority_means,
          args = list(mean_new = input$mean_new, mean_standard = input$mean_standard, sd = input$sd,
                       margin = input$margin, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), ratio = input$ratio),
          effect = list(param = "mean_new", values = curve_range_around(input$mean_standard, 3 * input$sd),
                        label = "mean_new (new-treatment group)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "proportions") {
        req(pct_value(input, "p_new"), pct_value(input, "p_standard"), pct_value(input, "margin_prop"), pct_value(input, "alpha_prop"),
            pct_value(input, "power_prop"), input$ratio_prop)
        list(
          calc_fn = calc_noninferiority_proportions,
          args = list(p_new = pct_value(input, "p_new"), p_standard = pct_value(input, "p_standard"), margin = pct_value(input, "margin_prop"),
                       alpha = pct_value(input, "alpha_prop"), power = pct_value(input, "power_prop"), ratio = input$ratio_prop),
          effect = list(param = "p_new", values = curve_range_proportion(), label = "p (new-treatment group)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "odds_ratio") {
        req(pct_value(input, "pt_or"), pct_value(input, "pc_or"), input$margin_or, input$k_or, pct_value(input, "alpha_or"), pct_value(input, "power_or"))
        list(
          calc_fn = calc_noninferiority_or,
          args = list(pt = pct_value(input, "pt_or"), pc = pct_value(input, "pc_or"), margin = input$margin_or,
                       k = input$k_or, alpha = pct_value(input, "alpha_or"), power = pct_value(input, "power_or")),
          effect = list(param = "pt", values = curve_range_proportion(), label = "pt (test/new-treatment group)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "relative_risk") {
        req(pct_value(input, "p_new_rr"), pct_value(input, "p_standard_rr"), input$rr_margin, pct_value(input, "alpha_rr"),
            pct_value(input, "power_rr"), input$ratio_rr)
        list(
          calc_fn = calc_noninferiority_rr,
          args = list(p_new = pct_value(input, "p_new_rr"), p_standard = pct_value(input, "p_standard_rr"), rr_margin = input$rr_margin,
                      alpha = pct_value(input, "alpha_rr"), power = pct_value(input, "power_rr"), ratio = input$ratio_rr),
          effect = list(param = "p_new", values = curve_range_proportion(), label = "p (new-treatment group)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        req(input$hr_val, input$margin_hr, pct_value(input, "p1_hr"), pct_value(input, "d_hr"), pct_value(input, "alpha_hr"), pct_value(input, "power_hr"))
        list(
          calc_fn = calc_noninferiority_hr,
          args = list(hr = input$hr_val, margin = input$margin_hr, p1 = pct_value(input, "p1_hr"),
                       d = pct_value(input, "d_hr"), alpha = pct_value(input, "alpha_hr"), power = pct_value(input, "power_hr")),
          effect = list(param = "hr", values = curve_range_ratio(), label = "Hazard ratio (HR)"),
          power = list(param = "power", values = curve_range_power())
        )
      }
    })
  })
}
