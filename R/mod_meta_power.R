# Meta-Analysis Power module: Calculate / Formula-Help / Reference
# sub-tabs. Single-design module (solves for the required number of
# studies, k), following the same simple pattern as mod_evpi.R, but with
# an effect-size-type radio (Cohen's d / correlation r / odds ratio) since
# the underlying variance formula genuinely differs by type.

meta_power_meta <- list(
  id = "meta_power",
  nav_title = "Meta-Analysis Power"
)

mod_meta_power_ui <- function(id) {
  ns <- NS(id)

  es_is <- function(...) {
    values <- c(...)
    paste(sprintf("input['%s'] == '%s'", ns("es_type"), values), collapse = " || ")
  }

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c("Pairwise meta-analysis: number of studies" = "pairwise",
                    "Network meta-analysis: effective sample size and power of one comparison" = "nma"),
        selected = "pairwise"
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'nma'", ns("design")),
        p(class = "text-muted small",
          "For one comparison A vs. B: its head-to-head trials plus the indirect evidence through each common comparator C",
          "(Thorlund and Mills 2012). Leave a part at 0 or empty when there is none."),
        fluidRow(column(6, numericInput(ns("nma_n_direct"), "Patients in head-to-head trials of A vs. B", value = 1664, min = 0, step = 1)),
                 column(6, pct_input(ns("nma_i2_direct"), "Their heterogeneity (I-squared)", 0, min = 0, max = 0.99, step = 0.05))),
        textAreaInput(ns("nma_indirect"),
                      label_hint("Indirect evidence: one line per common comparator C as  n(A vs C), n(B vs C), I2(A vs C) %, I2(B vs C) %",
                                 "the two I-squared values are optional (0 if left out)"),
                      value = "19929, 1848, 63, 0", rows = 3, width = "100%"),
        radioButtons(ns("nma_required"), "Sample size a head-to-head meta-analysis would need", inline = TRUE,
                     choices = c("From two proportions" = "prop", "From a mean difference" = "mean", "Enter it" = "enter")),
        conditionalPanel(sprintf("input['%s'] == 'prop'", ns("nma_required")),
          fluidRow(column(6, pct_input(ns("nma_p1"), "Proportion with treatment A", 0.225, min = 0.001, max = 0.999, step = 0.01)),
                   column(6, pct_input(ns("nma_p2"), "Proportion with treatment B", 0.26, min = 0.001, max = 0.999, step = 0.01)))),
        conditionalPanel(sprintf("input['%s'] == 'mean'", ns("nma_required")),
          fluidRow(column(6, numericInput(ns("nma_mean_diff"), "Smallest important mean difference", value = 5, step = 0.5)),
                   column(6, numericInput(ns("nma_sd"), "Standard deviation", value = 15, min = 0, step = 0.5)))),
        conditionalPanel(sprintf("input['%s'] == 'enter'", ns("nma_required")),
          numericInput(ns("nma_required_n"), "Required sample size (patients)", value = 6303, min = 1, step = 1)),
        fluidRow(column(6, pct_input(ns("nma_alpha"), "Significance level, two-sided (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01)),
                 column(6, pct_input(ns("nma_power"), "Power the required size is planned for", 0.9, min = 0.5, max = 0.999, step = 0.01)))
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'pairwise'", ns("design")),
      radioButtons(
        ns("es_type"), "Effect size type",
        choices = c("Cohen's d" = "d", "Correlation (r)" = "r", "Odds ratio (2x2 table)" = "or"),
        selected = "d"
      ),
      conditionalPanel(
        condition = es_is("d"),
        numericInput(ns("d_effect"), "Assumed true effect size (Cohen's d)", value = 0.3, step = 0.05),
        es_link_ui(ns, "d_effect")
      ),
      conditionalPanel(
        condition = es_is("r"),
        numericInput(ns("r_effect"), "Assumed true correlation (r)", value = 0.3, min = -0.999, max = 0.999, step = 0.05),
        es_link_ui(ns, "r_effect")
      ),
      conditionalPanel(
        condition = es_is("or"),
        p("Enter a single representative 2x2 table (exposed/unexposed x event/no-event):"),
        numericInput(ns("or_a"), "a (exposed, event)", value = 30, min = 1, step = 1),
        numericInput(ns("or_b"), "b (unexposed, event)", value = 20, min = 1, step = 1),
        numericInput(ns("or_c"), "c (exposed, no event)", value = 15, min = 1, step = 1),
        numericInput(ns("or_d"), "d (unexposed, no event)", value = 35, min = 1, step = 1)
      ),
      numericInput(ns("study_size"), "Participants per study", value = 30, min = 4, step = 1),
      pct_input(ns("i2"), "Heterogeneity (I-squared)", 0.3, min = 0, max = 0.999, step = 0.05),
      selectInput(ns("test_type"), "Test type", choices = c("Two-tailed" = "two-tailed", "One-tailed" = "one-tailed")),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      radioButtons(
        ns("model"), "Solve using",
        choices = c("Random-effects (accounts for heterogeneity; recommended)" = "random",
                    "Fixed-effect (assumes zero heterogeneity)" = "fixed"),
        selected = "random"
      )
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(meta_power_content$power$title),
      render_formula_block(meta_power_content$power$formula_latex),
      shiny::markdown(meta_power_content$power$explanation),
      h5("Worked example"),
      shiny::markdown(meta_power_content$power$worked_example),
      hr(),
      h4(meta_power_content$nma$title),
      render_formula_block(meta_power_content$nma$formula_latex),
      shiny::markdown(meta_power_content$nma$explanation),
      h5("Worked example"),
      shiny::markdown(meta_power_content$nma$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      p(strong("Citation: "), meta_power_content$power$citation),
      p(strong("Implemented via: "), code(meta_power_content$power$backend)),
      hr(),
      h4(meta_power_content$nma$title),
      p(strong("Citation: "), meta_power_content$nma$citation),
      p(strong("Implemented via: "), code(meta_power_content$nma$backend)),
      verification_ui("meta_power")
    )
  )
}

mod_meta_power_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    es_links_server(input, session)
    # network meta-analysis: lines of "n_AC, n_BC[, I2_AC %, I2_BC %]"
    nma_paths <- function(text) {
      lines <- trimws(strsplit(paste0(text, ""), "\n")[[1]]); lines <- lines[nzchar(lines)]
      if (!length(lines)) return(list(n_ac = NULL, n_bc = NULL, i2_ac = 0, i2_bc = 0))
      v <- lapply(strsplit(lines, "[,;\t ]+"), function(x) suppressWarnings(as.numeric(x[nzchar(x)])))
      bad <- which(vapply(v, function(x) length(x) < 2 || length(x) > 4 || anyNA(x), TRUE))
      if (length(bad)) stop(sprintf("Line %d: give n(A vs C), n(B vs C) and, optionally, the two I-squared values in percent.", bad[1]), call. = FALSE)
      g <- function(i, default) vapply(v, function(x) if (length(x) >= i) x[i] else default, 0)
      list(n_ac = g(1, NA), n_bc = g(2, NA), i2_ac = g(3, 0) / 100, i2_bc = g(4, 0) / 100)
    }
    nma_result <- reactive({
      req(input$nma_required, pct_value(input, "nma_alpha"), pct_value(input, "nma_power"))
      tryCatch({
        pth <- nma_paths(input$nma_indirect)
        req_args <- switch(input$nma_required,
          prop = list(p1 = pct_value(input, "nma_p1"), p2 = pct_value(input, "nma_p2")),
          mean = list(mean_diff = input$nma_mean_diff, sd = input$nma_sd),
          enter = list(required_n = input$nma_required_n))
        v <- do.call(calc_meta_nma_power, c(list(n_direct = if (is.null(input$nma_n_direct) || is.na(input$nma_n_direct)) 0 else input$nma_n_direct,
                                                 i2_direct = { x <- pct_value(input, "nma_i2_direct"); if (is.null(x)) 0 else x }),
                                            pth, req_args, list(alpha = pct_value(input, "nma_alpha"), power = pct_value(input, "nma_power"))))
        list(ok = TRUE, value = v)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    pairwise_result <- reactive({
      req(input$es_type, input$study_size, pct_value(input, "i2"), input$test_type,
          pct_value(input, "alpha"), pct_value(input, "power"), input$model)

      tryCatch({
        con_table <- NULL
        effect_size <- NULL
        if (input$es_type == "d") {
          req(input$d_effect)
          effect_size <- input$d_effect
        } else if (input$es_type == "r") {
          req(input$r_effect)
          effect_size <- input$r_effect
        } else {
          req(input$or_a, input$or_b, input$or_c, input$or_d)
          con_table <- c(input$or_a, input$or_b, input$or_c, input$or_d)
        }

        k_res <- calc_meta_analysis_k(
          effect_size = effect_size, study_size = input$study_size, i2 = pct_value(input, "i2"),
          es_type = input$es_type, test_type = input$test_type, alpha = pct_value(input, "alpha"),
          power = pct_value(input, "power"), con_table = con_table, model = input$model
        )
        power_res <- calc_meta_analysis_power(
          effect_size = effect_size, study_size = input$study_size, k = k_res$k, i2 = pct_value(input, "i2"),
          es_type = input$es_type, test_type = input$test_type, alpha = pct_value(input, "alpha"), con_table = con_table
        )
        list(ok = TRUE, k_res = k_res, power_res = power_res)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    result <- reactive(if (identical(input$design, "nma")) nma_result() else pairwise_result())

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }
      if (identical(input$design, "nma")) {
        v <- res$value
        pc <- function(x) sprintf("%.0f%%", 100 * x)
        n0 <- function(x) format(round(x), big.mark = ",")
        return(tagList(
          tags$table(class = "table table-sm",
            tags$thead(tags$tr(tags$th(""), tags$th("Without heterogeneity penalty"), tags$th("Penalized for heterogeneity"))),
            tags$tbody(
              if (length(v$n_indirect)) tags$tr(tags$td("Effective indirect sample size"),
                                                tags$td(paste(n0(v$n_indirect), collapse = " + ")), tags$td(paste(n0(v$n_indirect_penalized), collapse = " + "))),
              tags$tr(tags$td(strong("Total effective sample size")), tags$td(strong(n0(v$n_effective))), tags$td(strong(n0(v$n_effective_penalized)))),
              tags$tr(tags$td("Information fraction (of ", n0(v$required_n), " required)"), tags$td(pc(v$information_fraction)),
                      tags$td(pc(v$information_fraction_penalized))),
              tags$tr(tags$td(strong("Power")), tags$td(strong(pc(v$power_achieved))), tags$td(strong(pc(v$power_achieved_penalized)))))),
          p(class = "text-muted small", "An information fraction of 100% or more: the network holds as much evidence as a head-to-head",
            "meta-analysis planned for this power. Paths through two or more comparators are left out (they add little).")))
      }

      k_res <- res$k_res
      power_res <- res$power_res
      tagList(
        p(strong("Required number of studies (k): "), k_res$k),
        p(sprintf("Achieved power: fixed-effect = %.3f, random-effects = %.3f",
                   power_res$fixed_power, power_res$random_power)),
        p(class = "text-muted",
          sprintf("Effect size used on the analysis scale: %.4f (variance/study = %.5f)",
                   power_res$effect_size_used, power_res$variance))
      )
    })

    render_export_handlers(output, result, function() meta_power_content[[if (identical(input$design, "nma")) "nma" else "power"]],
                            value_fn = function(res) if (identical(input$design, "nma")) res$value else res$k_res, card = TRUE)

    # Power curves (ROADMAP P1 item 10): required k vs. effect size / power
    # for the d and r effect types. The "or" type takes a whole 2x2 table
    # rather than one scalar effect and is left for a later batch.
    render_power_curves(output, function() {
      if (identical(input$design, "nma")) return(NULL)
      req(input$es_type, input$study_size, pct_value(input, "i2"), input$test_type,
          pct_value(input, "alpha"), pct_value(input, "power"), input$model)
      if (input$es_type == "d") {
        req(input$d_effect)
        effect_size <- input$d_effect
        values <- curve_range_around(0, 3 * abs(input$d_effect))
        label <- "Assumed true effect size (Cohen's d)"
      } else if (input$es_type == "r") {
        req(input$r_effect)
        effect_size <- input$r_effect
        values <- curve_range_correlation()
        label <- "Assumed true correlation (r)"
      } else {
        return(NULL)
      }
      list(
        calc_fn = calc_meta_analysis_k,
        args = list(effect_size = effect_size, study_size = input$study_size, i2 = pct_value(input, "i2"),
                     es_type = input$es_type, test_type = input$test_type, alpha = pct_value(input, "alpha"),
                     power = pct_value(input, "power"), con_table = NULL, model = input$model),
        effect = list(param = "effect_size", values = values, label = label),
        power = list(param = "power", values = curve_range_power())
      )
    })
  })
}
