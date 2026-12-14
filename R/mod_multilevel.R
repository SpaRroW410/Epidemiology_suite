# Multilevel / Hierarchical Model module: Calculate / Formula-Help /
# Reference sub-tabs. Follows the same design-radio pattern as
# mod_variance.R (docs/SDD.md #8) -- two-level (subjects with repeated
# measures) and three-level (subjects nested in clusters) designs.

multilevel_meta <- list(
  id = "multilevel",
  nav_title = "Multilevel / Hierarchical Model"
)

mod_multilevel_ui <- function(id) {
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
          "Two-level (subjects, repeated measures)" = "two_level",
          "Three-level (subjects nested in clusters)" = "three_level"
        ),
        selected = "two_level"
      ),
      numericInput(ns("n1"), "Number of measurement occasions (n1)", value = 11, min = 2, step = 1),
      numericInput(ns("T_end"), "Study duration (T_end)", value = 10, min = 0.0001, step = 1),
      numericInput(ns("var_ratio"), "Slope variance ratio (var_ratio)", value = 0.02, min = 0.0001, step = 0.01),
      conditionalPanel(
        condition = design_is("three_level"),
        checkboxInput(ns("unequal_n2"), "Clusters differ in size", value = FALSE),
        conditionalPanel(condition = sprintf("!input['%s']", ns("unequal_n2")),
          numericInput(ns("n2"), "Subjects per cluster (n2)", value = 10, min = 1, step = 1)),
        conditionalPanel(condition = sprintf("input['%s']", ns("unequal_n2")),
          textInput(ns("n2_sizes"), "Cluster sizes, separated by commas (the pattern repeats as more clusters are needed)",
                    value = "5, 10, 15, 20, 30")),
        numericInput(ns("icc_slope"), "Slope ICC (fraction of slope variance that is between-cluster)",
                     value = 0.1, min = 0, max = 0.999, step = 0.05)
      ),
      numericInput(ns("delta"), "Expected difference between arms by end of study (delta)", value = -0.9, step = 0.1),
      numericInput(ns("sigma_error"), "Residual (single-occasion) SD (sigma_error)", value = 10, min = 0.0001, step = 1),
      checkboxInput(ns("has_dropout"), "Participants drop out before the end", value = FALSE),
      conditionalPanel(
        condition = sprintf("input['%s']", ns("has_dropout")),
        radioButtons(ns("dropout_mode"), "Dropout", inline = TRUE,
                     choices = c("Share by the end and timing" = "weibull", "Cumulative share at each occasion" = "manual")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'weibull'", ns("dropout_mode")),
          pct_input(ns("dropout_prop"), "Dropped out by the last occasion", 0.3, min = 0, max = 0.99, step = 0.05),
          numericInput(ns("dropout_rate"), "Timing (Weibull shape: below 1 mostly early, 1 even, above 1 mostly late)",
                       value = 1, min = 0.05, step = 0.25)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'manual'", ns("dropout_mode")),
          textInput(ns("dropout_manual"), "Cumulative dropout at each occasion, in percent (first 0; separated by commas)",
                    value = "0, 5, 10, 15, 20, 20, 25, 30, 30, 35, 40")
        ),
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] || (%s && input['%s'])", ns("has_dropout"), design_is("three_level"), ns("unequal_n2")),
        numericInput(ns("icc_pre_subject"), "Baseline ICC (share of the baseline variance between subjects)", value = 0.5, min = 0, max = 0.99, step = 0.05),
        numericInput(ns("cor_subject"), "Correlation of a subject's intercept and slope", value = 0, min = -0.99, max = 0.99, step = 0.1),
        conditionalPanel(
          condition = design_is("three_level"),
          numericInput(ns("icc_pre_cluster"), "Baseline ICC between clusters (share of the baseline variance; at most the baseline ICC)",
                       value = 0, min = 0, max = 0.99, step = 0.05),
          conditionalPanel(condition = sprintf("input['%s']", ns("unequal_n2")),
            numericInput(ns("cor_cluster"), "Correlation of a cluster's intercept and slope", value = 0, min = -0.99, max = 0.99, step = 0.1)))
      ),
      hr(),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      shiny::markdown(multilevel_content$shared$explanation),
      hr(),
      h4(multilevel_content$two_level$title),
      render_formula_block(multilevel_content$two_level$formula_latex),
      hr(),
      h4(multilevel_content$three_level$title),
      render_formula_block(multilevel_content$three_level$formula_latex),
      hr(),
      h5("Worked example"),
      shiny::markdown(multilevel_content$shared$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      p(strong("Citation: "), multilevel_content$shared$citation),
      p(strong("Implemented via: "), code(multilevel_content$two_level$backend)),
      verification_ui("multilevel")
    )
  )
}

# The dropout arguments from the inputs (NULL without dropout); the manual vector is typed in percent.
.multilevel_dropout_args <- function(input) {
  if (!isTRUE(input$has_dropout)) return(list())
  n1 <- input$n1
  d <- if (identical(input$dropout_mode, "manual")) {
    v <- suppressWarnings(as.numeric(strsplit(trimws(input$dropout_manual), "[,; ]+")[[1]]))
    if (!length(v) || anyNA(v)) stop("Type the cumulative dropout at each occasion as numbers separated by commas.", call. = FALSE)
    if (length(v) != n1) stop(sprintf("Give the dropout at each of the %d occasions (%d given).", n1, length(v)), call. = FALSE)
    v / 100
  } else {
    req(pct_value(input, "dropout_prop"), input$dropout_rate)
    multilevel_dropout_weibull(n1, pct_value(input, "dropout_prop"), input$dropout_rate)
  }
  req(input$icc_pre_subject, input$cor_subject)
  list(dropout = d, icc_pre_subject = input$icc_pre_subject, cor_subject = input$cor_subject)
}

# The three-level design's cluster sizes and the cluster-level inputs that matter with unequal sizes or dropout.
.multilevel_three_level_args <- function(input, drop_args) {
  if (isTRUE(input$unequal_n2)) {
    req(input$n2_sizes)
    n2 <- suppressWarnings(as.numeric(strsplit(trimws(input$n2_sizes), "[,;[:space:]]+")[[1]]))
    if (!length(n2) || anyNA(n2)) stop("Type the cluster sizes as numbers separated by commas.", call. = FALSE)
  } else {
    req(input$n2)
    n2 <- input$n2
  }
  args <- list(n2 = n2)
  if (isTRUE(input$unequal_n2) || length(drop_args)) {
    req(input$icc_pre_subject, input$cor_subject, input$icc_pre_cluster)
    args <- c(args, list(icc_pre_subject = input$icc_pre_subject, cor_subject = input$cor_subject,
                         icc_pre_cluster = input$icc_pre_cluster))
  }
  if (isTRUE(input$unequal_n2)) {
    req(input$cor_cluster)
    args$cor_cluster <- input$cor_cluster
  }
  utils::modifyList(drop_args, args)
}

mod_multilevel_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design, input$n1, input$T_end, input$var_ratio, input$delta,
          input$sigma_error, pct_value(input, "alpha"), pct_value(input, "power"))

      tryCatch({
        drop_args <- .multilevel_dropout_args(input)
        value <- if (input$design == "two_level") {
          do.call(calc_multilevel_two_level, c(list(
            n1 = input$n1, T_end = input$T_end, var_ratio = input$var_ratio,
            delta = input$delta, sigma_error = input$sigma_error,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          ), drop_args))
        } else {
          req(input$icc_slope)
          do.call(calc_multilevel_three_level, c(list(
            n1 = input$n1, T_end = input$T_end, var_ratio = input$var_ratio,
            icc_slope = input$icc_slope, delta = input$delta, sigma_error = input$sigma_error,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          ), .multilevel_three_level_args(input, drop_args)))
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
      if (res$design == "two_level") {
        tagList(
          p(strong("Required sample size per arm: "), v$n_per_arm),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Achieved power at this n: %.4f", v$achieved_power)),
          if (!is.null(v$n_per_arm_no_dropout))
            p(sprintf("Without dropout: %d per arm (dropout adds %.0f%%).", as.integer(v$n_per_arm_no_dropout),
                      (v$n_per_arm / v$n_per_arm_no_dropout - 1) * 100))
        )
      } else {
        tagList(
          p(strong("Required clusters per arm: "), v$n_clusters_per_arm),
          if (length(v$n_subjects_per_cluster) > 1)
            p(sprintf("Total clusters: %d, about %d subjects in all (cluster sizes %s, in turn; mean %.1f)",
                      v$n_total_clusters, v$n_total_subjects, paste(v$n_subjects_per_cluster, collapse = ", "),
                      mean(v$n_subjects_per_cluster)))
          else
            p(sprintf("Total clusters: %d (%d subjects per arm, %d total)",
                      v$n_total_clusters, v$n_clusters_per_arm * v$n_subjects_per_cluster,
                      v$n_total_subjects)),
          if (length(v$n_subjects_per_cluster) > 1 && !is.null(v$n_clusters_per_arm_equal))
            p(sprintf("Clusters all of the mean size would need %d per arm.", as.integer(v$n_clusters_per_arm_equal))),
          p(sprintf("Achieved power at this n: %.4f", v$achieved_power)),
          if (!is.null(v$n_clusters_per_arm_no_dropout))
            p(sprintf("Without dropout: %d clusters per arm (dropout adds %.0f%%).", as.integer(v$n_clusters_per_arm_no_dropout),
                      (v$n_clusters_per_arm / v$n_clusters_per_arm_no_dropout - 1) * 100))
        )
      }
    })

    # multilevel_content's per-design entries carry title/backend but not
    # citation -- that's on the shared entry (see mod_tsa.R/mod_evpi.R for
    # the same shape).
    render_export_handlers(output, result, function() {
      modifyList(multilevel_content[[input$design]], list(citation = multilevel_content$shared$citation))
    }, card = TRUE)

    render_power_curves(output, function() {
      req(input$design, input$n1, input$T_end, input$var_ratio, input$delta,
          input$sigma_error, pct_value(input, "alpha"), pct_value(input, "power"))
      effect <- list(param = "delta", values = curve_range_around(0, 3 * abs(input$delta)),
                     label = "delta (difference between arms by end of study)")
      drop_args <- tryCatch(.multilevel_dropout_args(input), error = function(e) NULL)
      req(!is.null(drop_args))
      if (input$design == "two_level") {
        list(
          calc_fn = calc_multilevel_two_level,
          args = c(list(n1 = input$n1, T_end = input$T_end, var_ratio = input$var_ratio,
                       delta = input$delta, sigma_error = input$sigma_error,
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power")), drop_args),
          effect = effect,
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        req(input$icc_slope)
        list(
          calc_fn = calc_multilevel_three_level,
          args = c(list(n1 = input$n1, T_end = input$T_end, var_ratio = input$var_ratio,
                       icc_slope = input$icc_slope, delta = input$delta, sigma_error = input$sigma_error,
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
                   tryCatch(.multilevel_three_level_args(input, drop_args), error = function(e) req(FALSE))),
          effect = effect,
          power = list(param = "power", values = curve_range_power())
        )
      }
    })
  })
}
