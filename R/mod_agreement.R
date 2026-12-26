# Agreement/Reliability module: Calculate / Formula-Help / Reference
# sub-tabs. Follows the same module contract as mod_proportion.R (docs/
# SDD.md #8), for the case where there is no gold standard to compare
# against -- see R/calc_agreement.R and R/content_agreement.R.

agreement_meta <- list(
  id = "agreement",
  nav_title = "Agreement / Reliability"
)

mod_agreement_ui <- function(id) {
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
          "Cohen's kappa (categorical agreement)" = "kappa",
          "Weighted kappa, two raters (ordinal categories; precision or test)" = "kappa_weighted",
          "Intraclass correlation - ICC (continuous agreement)" = "icc",
          "Cronbach's alpha (scale internal consistency)" = "cronbach",
          "Bland-Altman limits of agreement" = "bland_altman",
          "Lin's concordance correlation coefficient (CCC)" = "ccc"
        ),
        selected = "kappa"
      ),
      conditionalPanel(
        condition = design_is("kappa"),
        numericInput(ns("kappa"), "Expected kappa", value = 0.6, min = -0.99, max = 0.99, step = 0.01),
        selectInput(ns("raters"), "Number of raters", choices = 2:6, selected = 2),
        selectInput(ns("n_category"), "Number of categories", choices = 2:5, selected = 2),
        # Dynamically rendered below: one proportion input per category,
        # since the number of inputs depends on n_category.
        uiOutput(ns("props_ui")),
        numericInput(ns("conf_width_kappa"), "Desired CI width", value = 0.2, min = 0.01, max = 1.99, step = 0.01),
        conf_choice_input(ns, "conf_level_kappa", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("kappa_weighted"),
        radioButtons(ns("kw_weights"), "Weights", inline = TRUE,
                     choices = c("Quadratic" = "quadratic", "Linear" = "linear", "Unweighted" = "unweighted")),
        radioButtons(ns("kw_source"), "Expected ratings", choices = c(
          "The share of subjects in each category and the expected kappa" = "props",
          "The expected table of the two raters' ratings" = "table")),
        conditionalPanel(sprintf("input['%s'] == 'props'", ns("kw_source")),
          textInput(ns("kw_props"), "Share of subjects in each category (%, comma-separated, in order)", value = "40, 40, 20"),
          numericInput(ns("kw_kappa"), "Expected weighted kappa (under the alternative for a test)", value = 0.75, min = 0, max = 0.99, step = 0.05)),
        conditionalPanel(sprintf("input['%s'] == 'table'", ns("kw_source")),
          textAreaInput(ns("kw_table"), label_hint("Expected table: one row per category of rater 1, the columns rater 2",
                                                   "counts or percentages, comma-separated"),
                        value = "30, 8, 2\n7, 28, 5\n1, 5, 14", rows = 4)),
        radioButtons(ns("kw_target"), "Aim", choices = c("A confidence interval of a given width" = "precision",
                                                         "A test that kappa exceeds a lower value (power)" = "test")),
        conditionalPanel(sprintf("input['%s'] == 'precision'", ns("kw_target")),
          numericInput(ns("kw_width"), "Desired CI width", value = 0.2, min = 0.01, max = 1.99, step = 0.01),
          conf_choice_input(ns, "conf_level_kw", label = "Confidence level", value = 0.95)),
        conditionalPanel(sprintf("input['%s'] == 'test'", ns("kw_target")),
          numericInput(ns("kw_kappa0"), "Kappa under the null hypothesis (kappa0)", value = 0.6, min = -0.99, max = 0.99, step = 0.05),
          pct_input(ns("kw_power"), "Power", 0.8, min = 0.5, max = 0.99, step = 0.05),
          pct_input(ns("kw_alpha"), "Significance level (one-sided)", 0.05, min = 0.001, max = 0.2, step = 0.005))
      ),
      conditionalPanel(
        condition = design_is("icc"),
        numericInput(ns("rho"), with_tip("Expected ICC (rho)", "icc"), value = 0.75, min = 0, max = 1, step = 0.01),
        numericInput(ns("k_icc"), "Number of raters/measurements per subject",
                     value = 2, min = 2, max = 20, step = 1),
        numericInput(ns("conf_width_icc"), "Desired CI width", value = 0.2, min = 0.01, max = 1.99, step = 0.01),
        conf_choice_input(ns, "conf_level_icc", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("cronbach"),
        numericInput(ns("k_cronbach"), "Number of items (k)", value = 5, min = 2, step = 1),
        numericInput(ns("calpha"), "Expected Cronbach's alpha", value = 0.7, min = 0.01, max = 0.99, step = 0.01),
        numericInput(ns("conf_width_cronbach"), "Desired CI width", value = 0.1, min = 0.001, max = 1, step = 0.01),
        conf_choice_input(ns, "conf_level_cronbach", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("bland_altman"),
        numericInput(ns("conf_width_ba"), "Desired CI width for the limit of agreement (SD-units)",
                     value = 1, min = 0.01, step = 0.1),
        conf_choice_input(ns, "conf_level_ba", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("ccc"),
        numericInput(ns("rho_c"), "Expected CCC (rho_c)", value = 0.8, min = -0.99, max = 0.99, step = 0.01),
        numericInput(ns("rho_ccc"), "Expected underlying Pearson correlation (rho)",
                     value = 0.85, min = -0.99, max = 0.99, step = 0.01),
        numericInput(ns("u_ccc"), "Location-shift bias (u; 0 = no systematic bias)",
                     value = 0, step = 0.05),
        numericInput(ns("conf_width_ccc"), "Desired CI width", value = 0.2, min = 0.001, max = 1.99, step = 0.01),
        conf_choice_input(ns, "conf_level_ccc", label = "Confidence level", value = 0.95)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(agreement_content$kappa$title),
      render_formula_block(agreement_content$kappa$formula_latex),
      shiny::markdown(agreement_content$kappa$explanation),
      h5("Worked example"),
      shiny::markdown(agreement_content$kappa$worked_example),
      hr(),
      h4(agreement_content$kappa_weighted$title),
      render_formula_block(agreement_content$kappa_weighted$formula_latex),
      shiny::markdown(agreement_content$kappa_weighted$explanation),
      h5("Worked example"),
      shiny::markdown(agreement_content$kappa_weighted$worked_example),
      hr(),
      h4(agreement_content$icc$title),
      render_formula_block(agreement_content$icc$formula_latex),
      shiny::markdown(agreement_content$icc$explanation),
      h5("Worked example"),
      shiny::markdown(agreement_content$icc$worked_example),
      hr(),
      h4(agreement_content$cronbach$title),
      render_formula_block(agreement_content$cronbach$formula_latex),
      shiny::markdown(agreement_content$cronbach$explanation),
      h5("Worked example"),
      shiny::markdown(agreement_content$cronbach$worked_example),
      hr(),
      h4(agreement_content$bland_altman$title),
      render_formula_block(agreement_content$bland_altman$formula_latex),
      shiny::markdown(agreement_content$bland_altman$explanation),
      h5("Worked example"),
      shiny::markdown(agreement_content$bland_altman$worked_example),
      hr(),
      h4(agreement_content$ccc$title),
      render_formula_block(agreement_content$ccc$formula_latex),
      shiny::markdown(agreement_content$ccc$explanation),
      h5("Worked example"),
      shiny::markdown(agreement_content$ccc$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(agreement_content$kappa$title),
      p(strong("Citation: "), agreement_content$kappa$citation),
      p(strong("Implemented via: "), code(agreement_content$kappa$backend)),
      hr(),
      h4(agreement_content$kappa_weighted$title),
      p(strong("Citation: "), agreement_content$kappa_weighted$citation),
      p(strong("Implemented via: "), code(agreement_content$kappa_weighted$backend)),
      hr(),
      h4(agreement_content$icc$title),
      p(strong("Citation: "), agreement_content$icc$citation),
      p(strong("Implemented via: "), code(agreement_content$icc$backend)),
      hr(),
      h4(agreement_content$cronbach$title),
      p(strong("Citation: "), agreement_content$cronbach$citation),
      p(strong("Implemented via: "), code(agreement_content$cronbach$backend)),
      hr(),
      h4(agreement_content$bland_altman$title),
      p(strong("Citation: "), agreement_content$bland_altman$citation),
      p(strong("Implemented via: "), code(agreement_content$bland_altman$backend)),
      hr(),
      h4(agreement_content$ccc$title),
      p(strong("Citation: "), agreement_content$ccc$citation),
      p(strong("Implemented via: "), code(agreement_content$ccc$backend)),
      verification_ui("agreement")
    )
  )
}

# "40, 40, 20" (percent) -> fractions; a table of counts or percentages, one row per line
.kw_parse_props <- function(text) {
  v <- suppressWarnings(as.numeric(trimws(strsplit(paste0(text, ""), "[,;\t ]+")[[1]])))
  v <- v[!is.na(v)]
  if (length(v) < 2) stop("Give the share of subjects in each category, in percent, for example 40, 40, 20.", call. = FALSE)
  v / 100
}
.kw_parse_table <- function(text) {
  lines <- trimws(strsplit(paste0(text, ""), "\n")[[1]]); lines <- lines[nzchar(lines)]
  rows <- lapply(lines, function(l) suppressWarnings(as.numeric(trimws(strsplit(l, "[,;\t ]+")[[1]]))))
  k <- length(rows)
  if (k < 2 || any(lengths(rows) != k) || anyNA(unlist(rows))) {
    stop("Give a square table: as many numbers on each line as there are lines (one line per category of rater 1).", call. = FALSE)
  }
  do.call(rbind, rows)
}

mod_agreement_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    kw_args <- reactive({
      req(input$kw_weights, input$kw_source, input$kw_target)
      a <- list(weights = input$kw_weights, target = input$kw_target)
      if (input$kw_source == "props") {
        req(!is.null(input$kw_props), input$kw_kappa)
        a$props <- .kw_parse_props(input$kw_props); a$kappa <- input$kw_kappa
      } else {
        req(!is.null(input$kw_table))
        a$table <- .kw_parse_table(input$kw_table)
      }
      if (input$kw_target == "precision") {
        req(input$kw_width, conf_choice_value(input, "conf_level_kw"))
        a$conf_width <- input$kw_width; a$conf_level <- conf_choice_value(input, "conf_level_kw")
      } else {
        req(!is.null(input$kw_kappa0), pct_value(input, "kw_power"), pct_value(input, "kw_alpha"))
        a$kappa0 <- input$kw_kappa0; a$power <- pct_value(input, "kw_power"); a$alpha <- pct_value(input, "kw_alpha")
      }
      a
    })
    output$props_ui <- renderUI({
      req(input$n_category)
      k <- as.integer(input$n_category)
      default <- .equal_shares(k, 2)
      # Built outside mod_agreement_ui(), so these inputs need session$ns()
      # (the module-scoped namespacer) rather than the ns() closure the
      # static UI function uses -- same namespace, different way to reach it.
      tagList(lapply(seq_len(k), function(i) {
        pct_input(session$ns(paste0("prop_", i)), sprintf("Proportion in category %d", i), default[i],
                  min = 0.001, max = 0.999, step = 0.01)
      }))
    })

    result <- reactive({
      req(input$design)

      if (input$design == "kappa") {
        req(input$kappa, input$raters, input$n_category,
            input$conf_width_kappa, conf_choice_value(input, "conf_level_kappa"))
        k <- as.integer(input$n_category)
        prop_vals <- lapply(seq_len(k), function(i) pct_value(input, paste0("prop_", i)))
        req(!any(vapply(prop_vals, is.null, logical(1))))
        props <- as.numeric(unlist(prop_vals))

        tryCatch(
          list(ok = TRUE, value = calc_kappa(
            kappa = input$kappa, n_category = k, raters = as.integer(input$raters),
            props = props, conf_width = input$conf_width_kappa,
            conf_level = conf_choice_value(input, "conf_level_kappa")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "kappa_weighted") {
        tryCatch(list(ok = TRUE, value = do.call(calc_kappa_weighted, kw_args())),
                 error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
      } else if (input$design == "icc") {
        req(input$rho, input$k_icc, input$conf_width_icc, conf_choice_value(input, "conf_level_icc"))
        tryCatch(
          list(ok = TRUE, value = calc_icc(
            rho = input$rho, k = input$k_icc,
            conf_width = input$conf_width_icc, conf_level = conf_choice_value(input, "conf_level_icc")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "cronbach") {
        req(input$k_cronbach, input$calpha, input$conf_width_cronbach, conf_choice_value(input, "conf_level_cronbach"))
        tryCatch(
          list(ok = TRUE, value = calc_agreement_cronbach(
            k = input$k_cronbach, calpha = input$calpha,
            conf_width = input$conf_width_cronbach, conf_level = conf_choice_value(input, "conf_level_cronbach")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "bland_altman") {
        req(input$conf_width_ba, conf_choice_value(input, "conf_level_ba"))
        tryCatch(
          list(ok = TRUE, value = calc_agreement_bland_altman(
            conf_width = input$conf_width_ba, conf_level = conf_choice_value(input, "conf_level_ba")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(input$rho_c, input$rho_ccc, input$u_ccc, input$conf_width_ccc, conf_choice_value(input, "conf_level_ccc"))
        tryCatch(
          list(ok = TRUE, value = calc_agreement_ccc(
            rho_c = input$rho_c, rho = input$rho_ccc, u = input$u_ccc,
            conf_width = input$conf_width_ccc, conf_level = conf_choice_value(input, "conf_level_ccc")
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
      if (input$design == "kappa") {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("Expected CI at that n: kappa in [%.3f, %.3f]", v$lwr, v$upr))
        )
      } else if (input$design == "kappa_weighted") {
        pc <- function(x) sprintf("%.1f%%", 100 * x)
        wt <- c(quadratic = "quadratic-weighted", linear = "linear-weighted", unweighted = "unweighted")[[v$weights]]
        if (v$target == "precision") {
          tagList(
            p(strong("Required sample size: "), v$n, " subjects rated by both raters"),
            p(sprintf("Expected %s kappa %.3f, SE %.4f at that n: %s%% confidence interval %.3f to %.3f.", wt, v$kappa, v$se,
                      format(100 * v$inputs$conf_level), v$expected_lower, v$expected_upper)),
            if (!is.null(v$width_simulated))
              p(class = "text-muted small", sprintf(paste("Check on %s simulated studies of %d subjects: average width %.3f, coverage %s,",
                                                          "width at or below the target in %s of them."),
                                                    format(v$n_sims, big.mark = ","), as.integer(v$n), v$width_simulated,
                                                    pc(v$coverage_simulated), pc(v$share_within_width))))
        } else {
          tagList(
            p(strong("Required sample size: "), v$n, " subjects rated by both raters (formula)"),
            p(sprintf("Expected %s kappa %.3f against kappa0 %.3f: power %s by the formula.", wt, v$kappa, v$inputs$kappa0, pc(v$power_formula))),
            if (!is.null(v$power_simulated))
              p(sprintf(paste("Check on %s simulated studies: power %s (Monte Carlo SE %s) with the test done on the data;",
                              "%s subjects reach the target by simulation."),
                        format(v$n_sims, big.mark = ","), pc(v$power_simulated), pc(v$power_simulated_mc_se),
                        if (is.na(v$n_simulated)) "more than 4 times as many" else v$n_simulated)))
        }
      } else if (input$design == "cronbach") {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("Expected CI at that n: alpha in [%.3f, %.3f]", v$lwr, v$upr))
        )
      } else if (input$design == "ccc") {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("Achieved CI width at that n: %.4f", v$achieved_width))
        )
      } else {
        p(strong("Required sample size: "), v$n)
      }
    })

    render_export_handlers(output, result, function() agreement_content[[input$design]], card = TRUE)

    # Precision curves (ROADMAP P1 item 10): a precision-based design has no
    # power, so its two curves are n against the key assumption and n against
    # the precision target.
    render_power_curves(output, function() {
      req(input$design)
      if (input$design == "kappa") {
        req(input$kappa, input$raters, input$n_category, input$conf_width_kappa, conf_choice_value(input, "conf_level_kappa"))
        k <- as.integer(input$n_category)
        prop_vals <- lapply(seq_len(k), function(i) pct_value(input, paste0("prop_", i)))
        req(!any(vapply(prop_vals, is.null, logical(1))))
        list(
          calc_fn = calc_kappa,
          args = list(kappa = input$kappa, n_category = k, raters = as.integer(input$raters),
                       props = as.numeric(unlist(prop_vals)), conf_width = input$conf_width_kappa,
                       conf_level = conf_choice_value(input, "conf_level_kappa")),
          effect = list(param = "kappa", values = curve_range_correlation(),
                      label = "Expected kappa",
                      title = "Required n vs. expected kappa"),
          power = list(param = "conf_width", values = curve_range_multiplicative(input$conf_width_kappa, 0.3, 3),
                      label = "Desired CI width",
                      title = "Required n vs. precision (CI width)")
        )
      } else if (input$design == "kappa_weighted") {
        a <- c(kw_args(), list(n_sims = 0))
        req(!is.null(a$kappa))
        list(
          calc_fn = calc_kappa_weighted,
          args = a,
          effect = list(param = "kappa", values = curve_range_within(0.05, 0.95),
                        label = "Expected weighted kappa", title = "Required n vs. expected kappa"),
          power = if (a$target == "precision")
            list(param = "conf_width", values = curve_range_multiplicative(a$conf_width, 0.3, 3),
                 label = "Desired CI width", title = "Required n vs. precision (CI width)")
          else list(param = "power", values = curve_range_within(0.5, 0.99), label = "Power", title = "Required n vs. power")
        )
      } else if (input$design == "icc") {
        req(input$rho, input$k_icc, input$conf_width_icc, conf_choice_value(input, "conf_level_icc"))
        list(
          calc_fn = calc_icc,
          args = list(rho = input$rho, k = input$k_icc, conf_width = input$conf_width_icc,
                       conf_level = conf_choice_value(input, "conf_level_icc")),
          effect = list(param = "rho", values = curve_range_within(0, 1),
                      label = "Expected ICC (rho)",
                      title = "Required n vs. expected ICC"),
          power = list(param = "conf_width", values = curve_range_multiplicative(input$conf_width_icc, 0.3, 3),
                      label = "Desired CI width",
                      title = "Required n vs. precision (CI width)")
        )
      } else if (input$design == "cronbach") {
        req(input$k_cronbach, input$calpha, input$conf_width_cronbach, conf_choice_value(input, "conf_level_cronbach"))
        list(
          calc_fn = calc_agreement_cronbach,
          args = list(k = input$k_cronbach, calpha = input$calpha, conf_width = input$conf_width_cronbach,
                       conf_level = conf_choice_value(input, "conf_level_cronbach")),
          effect = list(param = "calpha", values = curve_range_within(0, 1),
                      label = "Expected Cronbach's alpha",
                      title = "Required n vs. expected alpha"),
          power = list(param = "conf_width", values = curve_range_multiplicative(input$conf_width_cronbach, 0.3, 3),
                      label = "Desired CI width",
                      title = "Required n vs. precision (CI width)")
        )
      } else if (input$design == "bland_altman") {
        req(input$conf_width_ba, conf_choice_value(input, "conf_level_ba"))
        list(
          calc_fn = calc_agreement_bland_altman,
          args = list(conf_width = input$conf_width_ba, conf_level = conf_choice_value(input, "conf_level_ba")),
          effect = list(param = "conf_width", values = curve_range_multiplicative(input$conf_width_ba, 0.3, 3),
                      label = "Desired CI width (SD-units)",
                      title = "Required n vs. precision (CI width)"),
          power = list(param = "conf_level", values = curve_range_within(0.8, 0.99),
                      label = "Confidence level",
                      title = "Required n vs. confidence level")
        )
      } else {
        req(input$rho_c, input$rho_ccc, input$u_ccc, input$conf_width_ccc, conf_choice_value(input, "conf_level_ccc"))
        list(
          calc_fn = calc_agreement_ccc,
          args = list(rho_c = input$rho_c, rho = input$rho_ccc, u = input$u_ccc,
                       conf_width = input$conf_width_ccc, conf_level = conf_choice_value(input, "conf_level_ccc")),
          effect = list(param = "rho_c", values = curve_range_within(0, input$rho_ccc),
                      label = "Expected CCC (rho_c)",
                      title = "Required n vs. expected CCC"),
          power = list(param = "conf_width", values = curve_range_multiplicative(input$conf_width_ccc, 0.3, 3),
                      label = "Desired CI width",
                      title = "Required n vs. precision (CI width)")
        )
      }
    })
  })
}
