# Logistic Regression module: Calculate / Formula-Help / Reference
# sub-tabs. Follows the same design-radio pattern as mod_tost.R
# (docs/SDD.md #8).

logistic_meta <- list(
  id = "logistic",
  nav_title = "Logistic Regression"
)

mod_logistic_ui <- function(id) {
  ns <- NS(id)

  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Predictor type",
        choices = c("Binary predictor" = "binary", "Continuous predictor" = "continuous",
                    "Ordinal outcome (proportional odds), two groups" = "ordinal",
                    "Binary predictor, covariate-adjusted (multiple regression)" = "binary_adjusted",
                    "Continuous predictor, covariate-adjusted (multiple regression)" = "continuous_adjusted",
                    "Unordered outcome, 3+ categories (multinomial regression)" = "nominal")
      ),
      conditionalPanel(
        condition = design_is("nominal"),
        radioButtons(ns("predictor_nom"), "Predictor", inline = TRUE,
                     choices = c("Two groups (binary)" = "binary", "Continuous (per SD)" = "continuous"), selected = "binary"),
        textInput(ns("p_nom"), "Category probabilities in percent, separated by commas (in group 1, or at the predictor's mean; category 1 is the reference)",
                  value = "50, 30, 20"),
        textInput(ns("or_nom"), "Odds ratios of categories 2, 3, ... against category 1 (group 2 vs group 1, or per SD)",
                  value = "1.5, 2"),
        conditionalPanel(condition = sprintf("input['%s'] == 'binary'", ns("predictor_nom")),
          pct_input(ns("fraction_nom"), "Proportion of the sample in group 2", 0.5, min = 0.001, max = 0.999, step = 0.01)),
        pct_input(ns("alpha_nom"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_nom"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("binary"),
        pct_input(ns("p1_b"), "Event rate at X = 0 (p1)", 0.4, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p2_b"), "Event rate at X = 1 (p2)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("prop_x1"), "Proportion of sample with X = 1", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("alpha_b"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_b"), "Desired power", 0.95, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("continuous"),
        pct_input(ns("p1_c"), "Event rate at the mean of the predictor (p1)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("or"), "Expected odds ratio per one-SD increase", value = exp(0.405), min = 0.001, step = 0.1),
        pct_input(ns("alpha_c"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_c"), "Desired power", 0.95, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("ordinal"),
        selectInput(ns("k_ord"), "Number of ordered categories (k)", choices = 3:8, selected = 4),
        p(class = "text-muted", "Category probabilities, averaged over the two groups, must sum to 100%."),
        uiOutput(ns("ordcat_ui")),
        numericInput(ns("or_ord"), "Odds ratio between the two groups", value = 1.2, min = 0.001, step = 0.1),
        pct_input(ns("fraction_ord"), "Allocation fraction (proportion in group 1)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("alpha_ord"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_ord"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("binary_adjusted"),
        pct_input(ns("p1_ba"), "Event rate at X = 0 (p1)", 0.4, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p2_ba"), "Event rate at X = 1 (p2)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("prop_x1_ba"), "Proportion of sample with X = 1", 0.5, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("r2_ba"), "R-squared with other covariates", value = 0.3, min = 0, max = 0.999, step = 0.01),
        pct_input(ns("alpha_ba"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_ba"), "Desired power", 0.95, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("continuous_adjusted"),
        pct_input(ns("p1_ca"), "Event rate at the mean of the predictor (p1)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("or_ca"), "Expected odds ratio per one-SD increase", value = exp(0.405), min = 0.001, step = 0.1),
        numericInput(ns("r2_ca"), "R-squared with other covariates", value = 0.3, min = 0, max = 0.999, step = 0.01),
        pct_input(ns("alpha_ca"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_ca"), "Desired power", 0.95, min = 0.5, max = 0.999, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(logistic_content$binary$title),
      render_formula_block(logistic_content$binary$formula_latex),
      shiny::markdown(logistic_content$binary$explanation),
      h5("Worked example"),
      shiny::markdown(logistic_content$binary$worked_example),
      hr(),
      h4(logistic_content$continuous$title),
      render_formula_block(logistic_content$continuous$formula_latex),
      shiny::markdown(logistic_content$continuous$explanation),
      h5("Worked example"),
      shiny::markdown(logistic_content$continuous$worked_example),
      hr(),
      h4(logistic_content$ordinal$title),
      render_formula_block(logistic_content$ordinal$formula_latex),
      shiny::markdown(logistic_content$ordinal$explanation),
      h5("Worked example"),
      shiny::markdown(logistic_content$ordinal$worked_example),
      hr(),
      h4(logistic_content$binary_adjusted$title),
      render_formula_block(logistic_content$binary_adjusted$formula_latex),
      shiny::markdown(logistic_content$binary_adjusted$explanation),
      h5("Worked example"),
      shiny::markdown(logistic_content$binary_adjusted$worked_example),
      hr(),
      h4(logistic_content$continuous_adjusted$title),
      render_formula_block(logistic_content$continuous_adjusted$formula_latex),
      shiny::markdown(logistic_content$continuous_adjusted$explanation),
      h5("Worked example"),
      shiny::markdown(logistic_content$continuous_adjusted$worked_example),
      hr(),
      h4(logistic_content$nominal$title),
      render_formula_block(logistic_content$nominal$formula_latex),
      shiny::markdown(logistic_content$nominal$explanation),
      h5("Worked example"),
      shiny::markdown(logistic_content$nominal$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(logistic_content$binary$title),
      p(strong("Citation: "), logistic_content$binary$citation),
      p(strong("Implemented via: "), code(logistic_content$binary$backend)),
      hr(),
      h4(logistic_content$continuous$title),
      p(strong("Citation: "), logistic_content$continuous$citation),
      p(strong("Implemented via: "), code(logistic_content$continuous$backend)),
      hr(),
      h4(logistic_content$ordinal$title),
      p(strong("Citation: "), logistic_content$ordinal$citation),
      p(strong("Implemented via: "), code(logistic_content$ordinal$backend)),
      hr(),
      h4(logistic_content$binary_adjusted$title),
      p(strong("Citation: "), logistic_content$binary_adjusted$citation),
      p(strong("Implemented via: "), code(logistic_content$binary_adjusted$backend)),
      hr(),
      h4(logistic_content$continuous_adjusted$title),
      p(strong("Citation: "), logistic_content$continuous_adjusted$citation),
      p(strong("Implemented via: "), code(logistic_content$continuous_adjusted$backend)),
      hr(),
      h4(logistic_content$nominal$title),
      p(strong("Citation: "), logistic_content$nominal$citation),
      p(strong("Implemented via: "), code(logistic_content$nominal$backend)),
      verification_ui("logistic")
    )
  )
}

# The multinomial design's arguments from the page: two comma-separated lists (probabilities in percent, odds ratios).
.nominal_args <- function(input) {
  req(input$predictor_nom, input$p_nom, input$or_nom, pct_value(input, "alpha_nom"), pct_value(input, "power_nom"))
  num <- function(x) suppressWarnings(as.numeric(strsplit(trimws(x), "[,;[:space:]]+")[[1]]))
  p <- num(input$p_nom); or <- num(input$or_nom)
  if (!length(p) || anyNA(p)) stop("Type the category probabilities as percentages separated by commas, e.g. 50, 30, 20.", call. = FALSE)
  if (abs(sum(p) - 100) > 0.01)
    stop(sprintf("The category probabilities are in percent and must add up to 100 (these add up to %s).", format(sum(p))), call. = FALSE)
  if (!length(or) || anyNA(or)) stop("Type the odds ratios as numbers separated by commas, one for each category after the first.", call. = FALSE)
  args <- list(p_ref = p / 100, odds_ratios = or, predictor = input$predictor_nom,
               alpha = pct_value(input, "alpha_nom"), power = pct_value(input, "power_nom"))
  if (input$predictor_nom == "binary") {
    req(pct_value(input, "fraction_nom"))
    args$fraction <- pct_value(input, "fraction_nom")
  }
  args
}

mod_logistic_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$ordcat_ui <- renderUI({
      req(input$k_ord)
      k <- as.integer(input$k_ord)
      default_p <- .equal_shares(k)
      tagList(lapply(seq_len(k), function(i) {
        pct_input(session$ns(paste0("ordcat_p_", i)), sprintf("Category %d probability", i), default_p[i], min = 0.001, max = 0.999, step = 0.01)
      }))
    })

    result <- reactive({
      req(input$design)

      if (input$design == "binary") {
        req(pct_value(input, "p1_b"), pct_value(input, "p2_b"), pct_value(input, "prop_x1"), pct_value(input, "alpha_b"), pct_value(input, "power_b"))
        tryCatch(
          list(ok = TRUE, value = calc_logistic_binary(
            p1 = pct_value(input, "p1_b"), p2 = pct_value(input, "p2_b"), prop_x1 = pct_value(input, "prop_x1"),
            alpha = pct_value(input, "alpha_b"), power = pct_value(input, "power_b")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "continuous") {
        req(pct_value(input, "p1_c"), input$or, pct_value(input, "alpha_c"), pct_value(input, "power_c"))
        tryCatch(
          list(ok = TRUE, value = calc_logistic_continuous(
            p1 = pct_value(input, "p1_c"), or = input$or, alpha = pct_value(input, "alpha_c"), power = pct_value(input, "power_c")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "ordinal") {
        req(input$k_ord, input$or_ord, pct_value(input, "fraction_ord"), pct_value(input, "alpha_ord"), pct_value(input, "power_ord"))
        k <- as.integer(input$k_ord)
        p_vals <- sapply(seq_len(k), function(i) pct_value(input, paste0("ordcat_p_", i)))
        req(!any(sapply(p_vals, is.null)))
        tryCatch(
          list(ok = TRUE, value = calc_ordinal_proportional_odds(
            p = unlist(p_vals), odds_ratio = input$or_ord, fraction = pct_value(input, "fraction_ord"),
            alpha = pct_value(input, "alpha_ord"), power = pct_value(input, "power_ord")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "nominal") {
        tryCatch(
          list(ok = TRUE, value = do.call(calc_multinomial_logistic, .nominal_args(input))),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "binary_adjusted") {
        req(pct_value(input, "p1_ba"), pct_value(input, "p2_ba"), pct_value(input, "prop_x1_ba"), input$r2_ba, pct_value(input, "alpha_ba"), pct_value(input, "power_ba"))
        tryCatch(
          list(ok = TRUE, value = calc_logistic_binary_adjusted(
            p1 = pct_value(input, "p1_ba"), p2 = pct_value(input, "p2_ba"), prop_x1 = pct_value(input, "prop_x1_ba"), r2 = input$r2_ba,
            alpha = pct_value(input, "alpha_ba"), power = pct_value(input, "power_ba")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(pct_value(input, "p1_ca"), input$or_ca, input$r2_ca, pct_value(input, "alpha_ca"), pct_value(input, "power_ca"))
        tryCatch(
          list(ok = TRUE, value = calc_logistic_continuous_adjusted(
            p1 = pct_value(input, "p1_ca"), or = input$or_ca, r2 = input$r2_ca,
            alpha = pct_value(input, "alpha_ca"), power = pct_value(input, "power_ca")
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

      if (!is.null(res$value$ncp_per_subject)) {
        v <- res$value
        cats <- paste(.pct_fmt(v$inputs$p_ref, 3), collapse = ", ")
        return(tagList(
          p(strong("Required total sample size: "), v$n),
          if (!is.null(v$n_group_1)) p(sprintf("Group 1: %d, group 2: %d", as.integer(v$n_group_1), as.integer(v$n_group_2))),
          if (!is.null(v$p_second))
            p(sprintf("Category probabilities: group 1 %s; group 2 %s.", cats, paste(.pct_fmt(v$p_second, 3), collapse = ", ")))
          else
            p(sprintf("Category probabilities: %s at the predictor's mean; %s averaged over the predictor.", cats,
                      paste(.pct_fmt(v$p_marginal, 3), collapse = ", "))),
          p(sprintf("Likelihood-ratio test with %d degrees of freedom; power %.1f%% at this size.", as.integer(v$df), v$achieved_power * 100))
        ))
      }

      if (!is.null(res$value$eff)) {
        tagList(
          p(strong("Required total sample size: "), res$value$n),
          p(sprintf("Efficiency relative to a continuous response: %.3f", res$value$eff))
        )
      } else if (!is.null(res$value$n_unadjusted)) {
        tagList(
          p(strong("Required total sample size (covariate-adjusted): "), res$value$n),
          p(sprintf("Unadjusted (simple-model) sample size: %d", res$value$n_unadjusted))
        )
      } else {
        tagList(
          p(strong("Required total sample size: "), res$value$n)
        )
      }
    })

    render_export_handlers(output, result, function() logistic_content[[input$design]], card = TRUE)

    # Power curves (ROADMAP P1 item 10): wired for the four scalar-effect
    # designs. "ordinal" takes a vector of category probabilities and is
    # left for a later batch.
    render_power_curves(output, function() {
      if (input$design == "binary") {
        req(pct_value(input, "p1_b"), pct_value(input, "p2_b"), pct_value(input, "prop_x1"), pct_value(input, "alpha_b"), pct_value(input, "power_b"))
        list(
          calc_fn = calc_logistic_binary,
          args = list(p1 = pct_value(input, "p1_b"), p2 = pct_value(input, "p2_b"), prop_x1 = pct_value(input, "prop_x1"),
                       alpha = pct_value(input, "alpha_b"), power = pct_value(input, "power_b")),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (event rate at X = 1)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "continuous") {
        req(pct_value(input, "p1_c"), input$or, pct_value(input, "alpha_c"), pct_value(input, "power_c"))
        list(
          calc_fn = calc_logistic_continuous,
          args = list(p1 = pct_value(input, "p1_c"), or = input$or, alpha = pct_value(input, "alpha_c"), power = pct_value(input, "power_c")),
          effect = list(param = "or", values = curve_range_ratio(), label = "Odds ratio per 1-SD increase"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "binary_adjusted") {
        req(pct_value(input, "p1_ba"), pct_value(input, "p2_ba"), pct_value(input, "prop_x1_ba"), input$r2_ba, pct_value(input, "alpha_ba"), pct_value(input, "power_ba"))
        list(
          calc_fn = calc_logistic_binary_adjusted,
          args = list(p1 = pct_value(input, "p1_ba"), p2 = pct_value(input, "p2_ba"), prop_x1 = pct_value(input, "prop_x1_ba"), r2 = input$r2_ba,
                       alpha = pct_value(input, "alpha_ba"), power = pct_value(input, "power_ba")),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (event rate at X = 1)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "continuous_adjusted") {
        req(pct_value(input, "p1_ca"), input$or_ca, input$r2_ca, pct_value(input, "alpha_ca"), pct_value(input, "power_ca"))
        list(
          calc_fn = calc_logistic_continuous_adjusted,
          args = list(p1 = pct_value(input, "p1_ca"), or = input$or_ca, r2 = input$r2_ca,
                       alpha = pct_value(input, "alpha_ca"), power = pct_value(input, "power_ca")),
          effect = list(param = "or", values = curve_range_ratio(), label = "Odds ratio per 1-SD increase"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "nominal") {
        args <- tryCatch(.nominal_args(input), error = function(e) NULL)
        req(!is.null(args))
        list(
          calc_fn = function(or_scale, ...) {
            a <- list(...); a$odds_ratios <- exp(log(a$odds_ratios) * or_scale)
            do.call(calc_multinomial_logistic, a)
          },
          args = c(args, list(or_scale = 1)),
          effect = list(param = "or_scale", values = seq(0.25, 2, length.out = 30),
                        label = "Odds ratios scaled (1 = as entered; log odds ratios multiplied)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "ordinal") {
        req(input$k_ord, input$or_ord, pct_value(input, "fraction_ord"), pct_value(input, "alpha_ord"), pct_value(input, "power_ord"))
        k <- as.integer(input$k_ord)
        p_vals <- lapply(seq_len(k), function(i) pct_value(input, paste0("ordcat_p_", i)))
        req(!any(vapply(p_vals, is.null, logical(1))))
        list(
          calc_fn = calc_ordinal_proportional_odds,
          args = list(p = as.numeric(unlist(p_vals)), odds_ratio = input$or_ord,
                       fraction = pct_value(input, "fraction_ord"), alpha = pct_value(input, "alpha_ord"), power = pct_value(input, "power_ord")),
          effect = list(param = "odds_ratio", values = curve_range_ratio(), label = "Odds ratio between the two groups"),
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        NULL
      }
    })
  })
}
