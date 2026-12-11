# Teaching Demos module (WB-02, 11 Dec 2026): the sampling distribution of the mean, the coverage of confidence intervals and power
# by simulation, each beside its exact answer. Calculate / Formula-Help / Reference sub-tabs (docs/SDD.md #8); the calculations are
# calc_teach_sampling(), calc_teach_coverage() and calc_teach_power() (R/calc_teaching.R).

teaching_meta <- list(
  id = "teaching",
  nav_title = "Teaching Demos (Sampling, CIs, Power)"
)

mod_teaching_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted",
        "Simulations that show what the formulas of the other pages mean: draw many samples, compute, and compare with the exact",
        "answer. Change the seed for another set of random samples."),
      radioButtons(ns("design"), "Demo", choices = c(
        "Sampling distribution of the mean (standard error, central limit theorem)" = "sampling",
        "Coverage of confidence intervals (what 95% means)" = "coverage",
        "Power by simulation (two-group trial, t test)" = "power"), selected = "sampling"),
      conditionalPanel(design_is("sampling"),
        selectInput(ns("population"), "Population", choices = c("Normal" = "normal", "Skewed (log-normal)" = "skewed",
                                                                 "Uniform" = "uniform", "Binary (0/1, a proportion)" = "binary"),
                    selected = "skewed"),
        conditionalPanel(sprintf("input['%s'] != 'binary'", ns("population")),
          fluidRow(column(6, numericInput(ns("pop_mean"), "Population mean", value = 10, step = 1)),
                   column(6, numericInput(ns("pop_sd"), "Population SD", value = 8, min = 0.0001, step = 1)))),
        conditionalPanel(sprintf("input['%s'] == 'binary'", ns("population")),
          pct_input(ns("pop_p"), "Proportion of 1s in the population", 0.3, min = 0.001, max = 0.999, step = 0.05)),
        fluidRow(column(6, numericInput(ns("samp_n"), "Size of each sample (n)", value = 30, min = 1, max = 10000, step = 1)),
                 column(6, numericInput(ns("samp_k"), "Number of samples", value = 2000, min = 100, max = 20000, step = 500)))),
      conditionalPanel(design_is("coverage"),
        radioButtons(ns("cov_indicator"), "Estimate", inline = TRUE, choices = c("A proportion" = "proportion", "A mean" = "mean"),
                     selected = "proportion"),
        conditionalPanel(sprintf("input['%s'] == 'proportion'", ns("cov_indicator")),
          selectInput(ns("cov_method_p"), "Interval method", choices = c("Wald (p +/- 1.96 SE)" = "wald", "Wilson score" = "wilson",
                                                                         "Agresti-Coull" = "agresti_coull", "Clopper-Pearson (exact)" = "exact"),
                      selected = "wald"),
          pct_input(ns("cov_p"), "True proportion", 0.1, min = 0.001, max = 0.999, step = 0.01)),
        conditionalPanel(sprintf("input['%s'] == 'mean'", ns("cov_indicator")),
          selectInput(ns("cov_method_m"), "Interval method", choices = c("t interval" = "t", "z interval with the sample SD (1.96 x s / sqrt(n))" = "z"),
                      selected = "t"),
          fluidRow(column(6, numericInput(ns("cov_mean"), "True mean", value = 50, step = 1)),
                   column(6, numericInput(ns("cov_sd"), "Population SD", value = 10, min = 0.0001, step = 1)))),
        fluidRow(column(6, numericInput(ns("cov_n"), "Size of each sample (n)", value = 30, min = 2, max = 100000, step = 1)),
                 column(6, numericInput(ns("cov_k"), "Number of samples (intervals)", value = 100, min = 20, max = 20000, step = 100))),
        conf_choice_input(ns, "cov_conf", value = 0.95)),
      conditionalPanel(design_is("power"),
        fluidRow(column(6, numericInput(ns("pow_d"), "True difference between the groups (in SDs, d)", value = 0.5, step = 0.1)),
                 column(6, numericInput(ns("pow_n"), "Participants per group", value = 64, min = 2, max = 5000, step = 1))),
        fluidRow(column(6, pct_input(ns("pow_alpha"), "Significance level (two-sided)", 0.05, min = 0.001, max = 0.5, step = 0.01)),
                 column(6, numericInput(ns("pow_k"), "Number of simulated trials", value = 2000, min = 100, max = 20000, step = 500)))),
      numericInput(ns("seed"), "Seed (the same seed and settings give the same samples)", value = 1, step = 1),
      hr(),
      h5("Result"),
      uiOutput(ns("result")),
      plotOutput(ns("plot"), height = "380px"),
      export_controls_ui(ns)
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(c("sampling", "coverage", "power"), function(d) {
        x <- teaching_content[[d]]
        tagList(h4(x$title), render_formula_block(x$formula_latex), shiny::markdown(x$explanation),
                h5("Worked example"), shiny::markdown(x$worked_example), hr())
      })
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      lapply(c("sampling", "coverage", "power"), function(d) p(strong(teaching_content[[d]]$title, ": "), teaching_content[[d]]$citation)),
      hr(),
      lapply(c("sampling", "coverage", "power"), function(d) p(strong("Implemented via: "), code(teaching_content[[d]]$backend))),
      verification_ui("teaching")
    )
  )
}

mod_teaching_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)
      seed <- input$seed
      tryCatch({
        if (is.null(seed) || is.na(seed)) stop("Give a seed (a whole number).", call. = FALSE)
        value <- switch(input$design,
          sampling = {
            req(input$population)
            calc_teach_sampling(input$population, mean = input$pop_mean, sd = input$pop_sd,
                                p = if (identical(input$population, "binary")) pct_value(input, "pop_p") else 0.5,
                                n = input$samp_n, n_samples = input$samp_k, seed = seed)
          },
          coverage = {
            req(input$cov_indicator)
            prop <- identical(input$cov_indicator, "proportion")
            calc_teach_coverage(input$cov_indicator, method = if (prop) input$cov_method_p else input$cov_method_m,
                                true_value = if (prop) pct_value(input, "cov_p") else input$cov_mean, sd = input$cov_sd, n = input$cov_n,
                                conf_level = conf_choice_value(input, "cov_conf"), n_intervals = input$cov_k, seed = seed)
          },
          power = calc_teach_power(d = input$pow_d, n = input$pow_n, alpha = pct_value(input, "pow_alpha"), n_sims = input$pow_k, seed = seed))
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) {
        if (inherits(e, "shiny.silent.error") || inherits(e, "validation")) stop(e)
        list(ok = FALSE, message = .ui_message(conditionMessage(e)))
      })
    })

    g <- function(x, d = 4) format(signif(x, d), big.mark = ",", trim = TRUE, scientific = FALSE)
    pc <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
    row <- function(a, b) tags$tr(tags$td(a), tags$td(b))

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value; i <- v$inputs
      switch(res$design,
        sampling = tagList(
          p(strong(sprintf("The %s means of samples of %d spread with SD %s; the standard error sigma / sqrt(n) is %s.",
                           format(i$n_samples, big.mark = ","), as.integer(i$n), g(v$sd_of_means), g(v$se_theory)))),
          tags$table(class = "table table-sm", tags$tbody(
            row("Population mean and SD", sprintf("%s and %s", g(v$population_mean), g(v$population_sd))),
            row("Mean of the sample means", g(v$mean_of_means)),
            row("SD of the sample means (simulated) / standard error (formula)", sprintf("%s / %s", g(v$sd_of_means), g(v$se_theory))),
            row("Skewness: population / sample means (simulated) / sample means (theory)",
                sprintf("%s / %s / %s", g(v$skewness_population, 3), g(v$skewness_means, 3), g(v$skewness_means_theory, 3))),
            row("Sample means within 1.96 standard errors of the population mean", pc(v$share_within_1.96_se)))),
          p(class = "text-muted", "Make n larger: the means bunch closer (the standard error falls as 1 / sqrt(n)) and their histogram looks more like the normal curve, whatever the population.")),
        coverage = tagList(
          p(strong(sprintf("%s of the %s intervals contain the true value (%d miss); the method's exact coverage is %s.",
                           pc(v$coverage_simulated), format(v$n_intervals, big.mark = ","), as.integer(v$n_missed), pc(v$coverage_exact)))),
          tags$table(class = "table table-sm", tags$tbody(
            row("Nominal confidence level", pc(i$conf_level, 0)),
            row("Exact coverage of this method at this n and true value", pc(v$coverage_exact, 2)),
            row("Simulated coverage (Monte Carlo SE)", sprintf("%s (%s)", pc(v$coverage_simulated, 2), pc(v$mc_se, 2))),
            row("Average width of the intervals", if (i$indicator == "proportion") paste(g(100 * v$mean_width, 3), "percentage points") else g(v$mean_width, 3)))),
          if (v$coverage_exact < i$conf_level - 0.02)
            p(class = "text-warning", sprintf("This method covers %s, not %s: its intervals are too narrow here.", pc(v$coverage_exact), pc(i$conf_level, 0)))),
        power = tagList(
          p(strong(sprintf("%s of the %s simulated trials were significant: power %s by simulation, %s by the formula.",
                           format(v$n_significant, big.mark = ","), format(v$n_sims, big.mark = ","), pc(v$power_simulated), pc(v$power_formula)))),
          tags$table(class = "table table-sm", tags$tbody(
            row(if (i$d == 0) "Type I error rate (no true difference)" else "Power by simulation (Monte Carlo SE)",
                sprintf("%s (%s)", pc(v$power_simulated, 2), pc(v$mc_se, 2))),
            row(if (i$d == 0) "Significance level" else "Power by the formula (stats::power.t.test)", pc(v$power_formula, 2)),
            row("Critical value of t (two-sided)", sprintf("+/- %s on %d degrees of freedom", g(v$critical_t), as.integer(2 * i$n - 2))))),
          p(class = "text-muted", "Each trial: two groups, normal outcomes, the pooled two-sample t test. Try d = 0 to see the type I error, and halve or double n.")))
    })

    output$plot <- renderPlot({
      res <- result()
      req(isTRUE(res$ok))
      v <- res$value; i <- v$inputs
      st <- .plot_start(); pal <- st$pal
      on.exit(graphics::par(st$op))
      main_col <- "#2c7fb8"; miss_col <- "#d95f02"
      if (res$design == "sampling") {
        graphics::par(mfrow = c(1, 2))
        pop <- attr(v, "population_draws")
        graphics::hist(pop, breaks = if (i$population == "binary") c(-0.5, 0.5, 1.5) else 40, col = "grey80", border = pal$bg,
                       main = "The population", xlab = "Value", ylab = "Count")
        m <- attr(v, "means")
        h <- graphics::hist(m, breaks = 40, plot = FALSE)
        xs <- seq(min(m), max(m), length.out = 200)
        dn <- stats::dnorm(xs, v$population_mean, v$se_theory) * length(m) * diff(h$breaks[1:2])
        graphics::plot(h, col = main_col, border = pal$bg, main = sprintf("Means of %s samples of %d", format(i$n_samples, big.mark = ","), as.integer(i$n)),
                       xlab = "Sample mean", ylab = "Count", ylim = c(0, max(h$counts, dn)))
        graphics::lines(xs, dn, lwd = 2, col = pal$fg)
      } else if (res$design == "coverage") {
        ci <- attr(v, "intervals"); k <- min(100, nrow(ci)); ci <- ci[seq_len(k), ]
        cols <- ifelse(ci$covers, main_col, miss_col)
        graphics::plot(NA, xlim = range(c(ci$lower, ci$upper, i$true_value)), ylim = c(0.5, k + 0.5), yaxt = "n",
                       xlab = if (i$indicator == "proportion") "Proportion" else "Mean", ylab = sprintf("Sample (first %d)", k),
                       main = sprintf("%d intervals: %d miss the true value", k, sum(!ci$covers)))
        graphics::segments(ci$lower, seq_len(k), ci$upper, seq_len(k), col = cols, lwd = if (k > 60) 1.5 else 2.5)
        graphics::points(ci$estimate, seq_len(k), pch = 16, cex = 0.4, col = cols)
        graphics::abline(v = i$true_value, lwd = 2, col = pal$fg)
      } else {
        t <- attr(v, "t"); df <- 2 * i$n - 2
        h <- graphics::hist(t, breaks = 50, plot = FALSE)
        xs <- seq(min(t, -4), max(t, 4), length.out = 300)
        scale <- length(t) * diff(h$breaks[1:2])
        d0 <- stats::dt(xs, df) * scale
        graphics::plot(h, col = ifelse(abs(h$mids) > v$critical_t, main_col, "grey80"), border = pal$bg, xlim = range(xs),
                       ylim = c(0, max(h$counts, d0)), main = "t statistics of the simulated trials", xlab = "t", ylab = "Trials")
        graphics::lines(xs, d0, lwd = 2, lty = 2, col = pal$fg)
        graphics::abline(v = c(-1, 1) * v$critical_t, col = miss_col, lwd = 2)
        graphics::legend("topleft", legend = c("Significant trials", "t if there were no effect", "Critical values"),
                         fill = c(main_col, NA, NA), border = c(pal$bg, NA, NA), lty = c(NA, 2, 1), col = c(NA, pal$fg, miss_col),
                         lwd = c(NA, 2, 2), bty = "n", cex = 0.85)
      }
    }, res = 96, alt = function() {
      res <- result()
      req(isTRUE(res$ok))
      v <- res$value; i <- v$inputs
      switch(res$design,
        sampling = sprintf("Two histograms: the %s population, and the means of %s samples of %d, centred on %s with SD %s, with the normal curve of the standard error.",
                           i$population, format(i$n_samples, big.mark = ","), as.integer(i$n), g(v$mean_of_means), g(v$sd_of_means)),
        coverage = sprintf("The first %d of %s confidence intervals drawn as horizontal lines with the true value as a vertical line; %d of them miss it.",
                           min(100L, as.integer(v$n_intervals)), format(v$n_intervals, big.mark = ","), sum(!utils::head(attr(v, "intervals")$covers, 100))),
        power = sprintf("Histogram of the t statistics of %s simulated trials with the critical values at plus and minus %s; %s of the trials are beyond them.",
                        format(v$n_sims, big.mark = ","), g(v$critical_t, 3), pc(v$power_simulated)))
    })

    render_export_handlers(output, result, function() teaching_content[[input$design]], headline_fn = function() {
      res <- result()
      if (!isTRUE(res$ok)) return(NULL)
      v <- res$value
      switch(res$design,
        sampling = list(label = "SD of the sample means", value = g(v$sd_of_means), sub = sprintf("standard error %s", g(v$se_theory))),
        coverage = list(label = "Coverage (simulated)", value = pc(v$coverage_simulated), sub = sprintf("exact %s", pc(v$coverage_exact))),
        power = list(label = "Power (simulated)", value = pc(v$power_simulated), sub = sprintf("formula %s", pc(v$power_formula))))
    })
  })
}
