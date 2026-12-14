# TOST Equivalence module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same design-radio pattern as mod_proportion.R (docs/SDD.md #8).

tost_meta <- list(
  id = "tost",
  nav_title = "Equivalence (TOST)"
)

mod_tost_ui <- function(id) {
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
          "Bioequivalence crossover" = "bioequivalence",
          "Bioequivalence crossover, expected power (assurance)" = "assurance",
          "Bioequivalence, highly variable drug (reference-scaled: EMA ABEL or FDA RSABE)" = "scaled"
        )
      ),
      conditionalPanel(
        condition = design_is("means"),
        numericInput(ns("mean_diff"), "Expected difference in means (test - reference)", value = 0.5),
        numericInput(ns("margin"), "Equivalence margin (+/-)", value = 2, min = 0.0001),
        numericInput(ns("sd"), "Common/pooled standard deviation", value = 5, min = 0.0001),
        pct_input(ns("alpha"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("proportions"),
        pct_input(ns("p_new"), "p (new-treatment group proportion)", 0.50, min = 0, max = 1, step = 0.01),
        pct_input(ns("p_standard"), "p (standard-treatment group proportion)", 0.50, min = 0, max = 1, step = 0.01),
        pct_input(ns("margin_prop"), "Equivalence margin (+/-)", 0.20, min = 0.001, max = 0.99, step = 0.01, points = TRUE),
        pct_input(ns("alpha_prop"), "Significance level, one-sided (alpha)", 0.10, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_prop"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        numericInput(ns("ratio_prop"), with_tip("Allocation ratio (new : standard)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("bioequivalence"),
        pct_input(ns("cv_be"), "Intra-subject CV (log scale)", 0.3, min = 0.001, max = NA, step = 0.01),
        numericInput(ns("theta0_be"), "Assumed true test/reference ratio (theta0)",
                     value = 0.95, min = 0.001, step = 0.01),
        numericInput(ns("theta1_be"), "Lower bioequivalence limit (theta1)", value = 0.8, min = 0.001, step = 0.01),
        numericInput(ns("theta2_be"), "Upper bioequivalence limit (theta2)", value = 1.25, min = 0.001, step = 0.01),
        pct_input(ns("alpha_be"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_be"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        selectInput(ns("design_be"), "Crossover design", choices = c(
          "2x2 (classical crossover)" = "2x2",
          "2x2x4 (full replicate)" = "2x2x4",
          "2x3x3 (partial replicate)" = "2x3x3"
        ))
      ),
      conditionalPanel(
        condition = design_is("assurance"),
        pct_input(ns("cv_as"), "Intra-subject CV estimate (log scale)", 0.3, min = 0.001, max = NA, step = 0.01),
        numericInput(ns("prior_n_as"), "Prior/pilot study size (m subjects) that estimated the CV",
                     value = 30, min = 4, step = 1),
        numericInput(ns("theta0_as"), "Assumed true test/reference ratio (theta0)",
                     value = 0.95, min = 0.001, step = 0.01),
        numericInput(ns("theta1_as"), "Lower bioequivalence limit (theta1)", value = 0.8, min = 0.001, step = 0.01),
        numericInput(ns("theta2_as"), "Upper bioequivalence limit (theta2)", value = 1.25, min = 0.001, step = 0.01),
        pct_input(ns("alpha_as"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_as"), "Desired EXPECTED power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        selectInput(ns("design_as"), "Crossover design (prior study and planned study)", choices = c(
          "2x2 (classical crossover)" = "2x2",
          "2x2x4 (full replicate)" = "2x2x4",
          "2x3x3 (partial replicate)" = "2x3x3"
        ))
      ),
      conditionalPanel(
        condition = design_is("scaled"),
        radioButtons(ns("method_sc"), "Regulator and method", choices = c("EMA: widened limits (ABEL)" = "abel", "FDA: reference-scaled (RSABE)" = "rsabe"),
                     selected = "abel"),
        pct_input(ns("cv_sc"), "Intra-subject CV (log scale)", 0.4, min = 0.001, max = NA, step = 0.01),
        pct_input(ns("cvref_sc"), "Intra-subject CV of the reference, if different (leave empty to use the same)", NA, min = 0.001, max = NA, step = 0.01),
        numericInput(ns("theta0_sc"), "Assumed true test/reference ratio (theta0)", value = 0.9, min = 0.001, step = 0.01),
        pct_input(ns("power_sc"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        selectInput(ns("design_sc"), "Replicate design", choices = c(
          "2x2x4 (four-period full replicate)" = "2x2x4",
          "2x3x3 (partial replicate)" = "2x3x3",
          "2x2x3 (three-period full replicate)" = "2x2x3"
        )),
        advanced_options_ui(ns, id = "adv_sc",
          pct_input(ns("alpha_sc"), "Significance level, one-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
          numericInput(ns("nsims_sc"), "Simulated studies per step", value = 1e5, min = 1000, max = 1e6, step = 10000),
          numericInput(ns("seed_sc"), "Random seed", value = 123456, step = 1))
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(tost_content$means$title),
      render_formula_block(tost_content$means$formula_latex),
      shiny::markdown(tost_content$means$explanation),
      h5("Worked example"),
      shiny::markdown(tost_content$means$worked_example),
      hr(),
      h4(tost_content$proportions$title),
      render_formula_block(tost_content$proportions$formula_latex),
      shiny::markdown(tost_content$proportions$explanation),
      h5("Worked example"),
      shiny::markdown(tost_content$proportions$worked_example),
      hr(),
      h4(tost_content$bioequivalence$title),
      render_formula_block(tost_content$bioequivalence$formula_latex),
      shiny::markdown(tost_content$bioequivalence$explanation),
      h5("Worked example"),
      shiny::markdown(tost_content$bioequivalence$worked_example),
      hr(),
      h4(tost_content$assurance$title),
      render_formula_block(tost_content$assurance$formula_latex),
      shiny::markdown(tost_content$assurance$explanation),
      h5("Worked example"),
      shiny::markdown(tost_content$assurance$worked_example),
      hr(),
      h4(tost_content$scaled$title),
      render_formula_block(tost_content$scaled$formula_latex),
      shiny::markdown(tost_content$scaled$explanation),
      h5("Worked example"),
      shiny::markdown(tost_content$scaled$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(tost_content$means$title),
      p(strong("Citation: "), tost_content$means$citation),
      p(strong("Implemented via: "), code(tost_content$means$backend)),
      hr(),
      h4(tost_content$proportions$title),
      p(strong("Citation: "), tost_content$proportions$citation),
      p(strong("Implemented via: "), code(tost_content$proportions$backend)),
      hr(),
      h4(tost_content$bioequivalence$title),
      p(strong("Citation: "), tost_content$bioequivalence$citation),
      p(strong("Implemented via: "), code(tost_content$bioequivalence$backend)),
      hr(),
      h4(tost_content$assurance$title),
      p(strong("Citation: "), tost_content$assurance$citation),
      p(strong("Implemented via: "), code(tost_content$assurance$backend)),
      hr(),
      h4(tost_content$scaled$title),
      p(strong("Citation: "), tost_content$scaled$citation),
      p(strong("Implemented via: "), code(tost_content$scaled$backend)),
      verification_ui("tost")
    )
  )
}

mod_tost_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)

      if (input$design == "means") {
        req(input$mean_diff, input$margin, input$sd, pct_value(input, "alpha"), pct_value(input, "power"))
        tryCatch(
          list(ok = TRUE, value = calc_tost_means(
            mean_diff = input$mean_diff, margin = input$margin, sd = input$sd,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "proportions") {
        req(pct_value(input, "p_new"), pct_value(input, "p_standard"), pct_value(input, "margin_prop"), pct_value(input, "alpha_prop"),
            pct_value(input, "power_prop"), input$ratio_prop)
        tryCatch(
          list(ok = TRUE, value = calc_tost_proportions(
            p_new = pct_value(input, "p_new"), p_standard = pct_value(input, "p_standard"), margin = pct_value(input, "margin_prop"),
            alpha = pct_value(input, "alpha_prop"), power = pct_value(input, "power_prop"), ratio = input$ratio_prop
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "bioequivalence") {
        req(pct_value(input, "cv_be"), input$theta0_be, input$theta1_be, input$theta2_be,
            pct_value(input, "alpha_be"), pct_value(input, "power_be"), input$design_be)
        tryCatch(
          list(ok = TRUE, value = calc_tost_bioequivalence(
            cv = pct_value(input, "cv_be"), theta0 = input$theta0_be, theta1 = input$theta1_be,
            theta2 = input$theta2_be, alpha = pct_value(input, "alpha_be"), power = pct_value(input, "power_be"),
            design = input$design_be
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "scaled") {
        req(input$method_sc, pct_value(input, "cv_sc"), input$theta0_sc, pct_value(input, "power_sc"), input$design_sc, pct_value(input, "alpha_sc"), input$nsims_sc, input$seed_sc)
        tryCatch(
          list(ok = TRUE, value = calc_scaled_be(
            method = input$method_sc, cv = pct_value(input, "cv_sc"), cv_ref = pct_value(input, "cvref_sc"),
            theta0 = input$theta0_sc, design = input$design_sc, alpha = pct_value(input, "alpha_sc"), power = pct_value(input, "power_sc"),
            nsims = input$nsims_sc, seed = input$seed_sc
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(pct_value(input, "cv_as"), input$prior_n_as, input$theta0_as, input$theta1_as, input$theta2_as,
            pct_value(input, "alpha_as"), pct_value(input, "power_as"), input$design_as)
        tryCatch(
          list(ok = TRUE, value = calc_tost_assurance(
            cv = pct_value(input, "cv_as"), prior_n = input$prior_n_as, theta0 = input$theta0_as,
            theta1 = input$theta1_as, theta2 = input$theta2_as,
            alpha = pct_value(input, "alpha_as"), power = pct_value(input, "power_as"), design = input$design_as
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
      if (input$design == "means") {
        tagList(
          p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Achieved power at this n: %.4f", v$achieved_power))
        )
      } else if (input$design == "proportions") {
        tagList(
          p(strong("Required sample size, new group: "), v$n_new),
          p(strong("Required sample size, standard group: "), v$n_standard),
          p(strong("Total sample size: "), v$n_total)
        )
      } else if (input$design == "bioequivalence") {
        tagList(
          p(strong("Required total sample size: "), v$n_total),
          p(sprintf("Achieved power at this n: %.4f", v$achieved_power))
        )
      } else if (input$design == "scaled") {
        tagList(
          p(strong("Required total sample size: "), v$n_total),
          p(sprintf("Per sequence: %s", paste(v$n_per_sequence, collapse = " / "))),
          p(sprintf("Simulated power at this n: %.4f (%s studies)", v$achieved_power, format(v$inputs$nsims, big.mark = ","))),
          if (!is.null(v$limits)) p(sprintf("EMA limits at this reference CV: %.2f%% to %.2f%%", 100 * v$limits[1], 100 * v$limits[2])),
          p(class = "text-muted", "The power is a simulation: a different seed can move it, and the sample size by one step, around the target.")
        )
      } else {
        tagList(
          p(strong("Required total sample size: "), v$n_total),
          p(sprintf("Achieved EXPECTED power at this n: %.4f", v$achieved_expected_power))
        )
      }
    })

    render_export_handlers(output, result, function() tost_content[[input$design]], card = TRUE)

    # Power curves (ROADMAP P1 item 10): all four designs have a single
    # scalar effect parameter and a power argument.
    render_power_curves(output, function() {
      if (input$design == "means") {
        req(input$mean_diff, input$margin, input$sd, pct_value(input, "alpha"), pct_value(input, "power"))
        list(
          calc_fn = calc_tost_means,
          args = list(mean_diff = input$mean_diff, margin = input$margin, sd = input$sd,
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
          effect = list(param = "mean_diff", values = curve_range_within(-input$margin, input$margin),
                        label = "mean_diff (test - reference)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "proportions") {
        req(pct_value(input, "p_new"), pct_value(input, "p_standard"), pct_value(input, "margin_prop"), pct_value(input, "alpha_prop"),
            pct_value(input, "power_prop"), input$ratio_prop)
        list(
          calc_fn = calc_tost_proportions,
          args = list(p_new = pct_value(input, "p_new"), p_standard = pct_value(input, "p_standard"), margin = pct_value(input, "margin_prop"),
                       alpha = pct_value(input, "alpha_prop"), power = pct_value(input, "power_prop"), ratio = input$ratio_prop),
          effect = list(param = "p_new", values = curve_range_proportion(), label = "p (new-treatment group)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "bioequivalence") {
        req(pct_value(input, "cv_be"), input$theta0_be, input$theta1_be, input$theta2_be,
            pct_value(input, "alpha_be"), pct_value(input, "power_be"), input$design_be)
        list(
          calc_fn = calc_tost_bioequivalence,
          args = list(cv = pct_value(input, "cv_be"), theta0 = input$theta0_be, theta1 = input$theta1_be,
                       theta2 = input$theta2_be, alpha = pct_value(input, "alpha_be"), power = pct_value(input, "power_be"),
                       design = input$design_be),
          effect = list(param = "theta0", values = curve_range_within(input$theta1_be, input$theta2_be),
                        label = "theta0 (assumed true test/reference ratio)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "scaled") {
        NULL    # no power curve: every point is a simulation and a search over n
      } else {
        req(pct_value(input, "cv_as"), input$prior_n_as, input$theta0_as, input$theta1_as, input$theta2_as,
            pct_value(input, "alpha_as"), pct_value(input, "power_as"), input$design_as)
        list(
          calc_fn = calc_tost_assurance,
          args = list(cv = pct_value(input, "cv_as"), prior_n = input$prior_n_as, theta0 = input$theta0_as,
                       theta1 = input$theta1_as, theta2 = input$theta2_as,
                       alpha = pct_value(input, "alpha_as"), power = pct_value(input, "power_as"), design = input$design_as),
          effect = list(param = "theta0", values = curve_range_within(input$theta1_as, input$theta2_as),
                        label = "theta0 (assumed true test/reference ratio)"),
          power = list(param = "power", values = curve_range_power())
        )
      }
    })
  })
}
