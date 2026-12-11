# Longitudinal / MMRM module: Calculate / Formula-Help / Reference
# sub-tabs. Follows the same design-radio pattern as mod_logrank.R
# (docs/SDD.md #8) -- outer radio for "which method", with a
# conditionalPanel per design.

longitudinal_meta <- list(
  id = "longitudinal",
  nav_title = "Longitudinal / MMRM"
)

.parse_visit_times <- function(x) {
  vals <- suppressWarnings(as.numeric(trimws(strsplit(x, ",")[[1]])))
  if (any(is.na(vals)) || length(vals) == 0) stop("Could not parse a comma-separated list of visit times.")
  vals
}

# MMRM with any missing-data pattern: one pattern per line, "1 1 0 1: 10, 5" -- 0/1 per visit (1 observed), then the
# percentage of arm 1 and (optionally) of arm 2 with that pattern.
.parse_mmrm_patterns <- function(x, J) {
  lines <- strsplit(trimws(x), "\\s*[;\n]\\s*")[[1]]
  lines <- lines[nzchar(lines)]
  if (!length(lines)) stop("Enter at least one missing-data pattern.", call. = FALSE)
  parts <- strsplit(lines, ":", fixed = TRUE)
  if (any(lengths(parts) != 2)) stop("Write each pattern as the visits (1 observed, 0 missing), a colon, then the percentages: 1 1 0 1: 10, 5", call. = FALSE)
  pat <- lapply(parts, function(p) { d <- gsub("[^01]", "", p[1]); as.numeric(strsplit(d, "")[[1]]) })
  if (any(lengths(pat) != J)) stop(sprintf("Each pattern needs one 0 or 1 per visit (%d visits).", J), call. = FALSE)
  pct <- lapply(parts, function(p) suppressWarnings(as.numeric(strsplit(trimws(p[2]), "[,[:space:]]+")[[1]])))
  if (any(!lengths(pct) %in% 1:2) || anyNA(unlist(pct))) stop("After the colon, give the percentage in arm 1 and, if different, in arm 2.", call. = FALSE)
  list(patterns = do.call(rbind, pat), pa = vapply(pct, `[`, 0, 1) / 100,
       pb = vapply(pct, function(v) v[length(v)], 0) / 100)
}

.mmrm_patterns_correlation <- function(structure, J, rho, rho_list, matrix_text) {
  if (structure == "unstructured") {
    R <- .parse_means_matrix(matrix_text)
    if (nrow(R) != ncol(R)) stop("The correlation matrix must be square: one row and one column per visit.", call. = FALSE)
    return(R)
  }
  if (structure == "toeplitz") {
    r <- suppressWarnings(as.numeric(strsplit(trimws(rho_list), "[,[:space:]]+")[[1]]))
    if (anyNA(r) || !length(r)) stop("Give the correlations at distance 1, 2, ... as numbers separated by commas.", call. = FALSE)
    return(mmrm_correlation(length(r) + 1, "toeplitz", r))
  }
  mmrm_correlation(J, structure, rho)
}

mod_longitudinal_ui <- function(id) {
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
          "Group-slope difference (GEE/GLS, Liu & Liang)" = "slope_diff",
          "MMRM with dropout, AR(1) correlation (Lu, Luo & Chen)" = "mmrm_ar1",
          "MMRM, any correlation and missing-data pattern (Lu, Luo & Chen)" = "mmrm_patterns",
          "Group-slope difference (Diggle et al)" = "diggle",
          "Group-slope difference (Ard & Edland)" = "edland",
          "Group-slope difference under attrition (Hu, Mackey & Thomas)" = "hu",
          "Time-varying exposure, observational cohort (Basagana, Liao & Spiegelman)" = "time_varying",
          "Time-varying exposure and rates of change, observational cohort (Basagana & Spiegelman)" = "time_varying_slope"
        )
      ),
      conditionalPanel(
        condition = design_is("slope_diff"),
        textInput(ns("visit_times"), "Visit times (comma-separated)", value = "0, 0.25, 0.5, 0.75, 1, 1.25, 1.5"),
        numericInput(ns("delta"), "Slope difference to detect (delta)", value = 1.5, step = 0.1),
        numericInput(ns("sigma2_intercept"), "Random-intercept variance", value = 55, min = 0.0001, step = 1),
        numericInput(ns("sigma2_slope"), "Random-slope variance", value = 24, min = 0.0001, step = 1),
        numericInput(ns("corr_intercept_slope"), "Intercept-slope correlation", value = 0.8, min = -0.999, max = 0.999, step = 0.01),
        numericInput(ns("sigma2_residual"), "Residual (within-subject) error variance", value = 10, min = 0.0001, step = 1),
        pct_input(ns("allocation1"), "Proportion of subjects in group 1", 0.5, min = 0.001, max = 0.999, step = 0.01),
        selectInput(ns("alternative"), "Alternative hypothesis",
                    choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided")),
        pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("mmrm_ar1"),
        numericInput(ns("rho_mmrm"), "AR(1) correlation (rho, between adjacent visits)", value = 0.6, min = 0.001, max = 0.999, step = 0.01),
        textInput(ns("ra_mmrm"), "Arm 1 cumulative retention per visit (comma-separated, non-increasing)", value = "1, 0.76, 0.63, 0.52"),
        textInput(ns("rb_mmrm"), "Arm 2 cumulative retention per visit (blank = same as arm 1)", value = "1, 0.87, 0.81, 0.78"),
        numericInput(ns("sigma_mmrm"), "Residual standard deviation (sigma)", value = 1, min = 0.0001, step = 0.1),
        numericInput(ns("lambda_mmrm"), with_tip("Allocation ratio, arm 1 : arm 2 (n1/n2)", "allocation_ratio"), value = 1, min = 0.01, step = 0.1),
        numericInput(ns("delta_mmrm"), "Between-arm difference to detect (delta)", value = 0.9, step = 0.1),
        selectInput(ns("alternative_mmrm"), "Alternative hypothesis",
                    choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided")),
        pct_input(ns("alpha_mmrm"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_mmrm"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("mmrm_patterns"),
        radioButtons(ns("corr_mmrmp"), "Correlation between visits",
                     choices = c("Unstructured (type the matrix)" = "unstructured", "Compound symmetry (the same for any two visits)" = "cs",
                                 "AR(1) (rho to the power of the distance)" = "ar1", "Toeplitz (one correlation per distance)" = "toeplitz")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'unstructured'", ns("corr_mmrmp")),
          textAreaInput(ns("matrix_mmrmp"), "Correlation matrix (one row per line)", rows = 4,
                        value = "1, 0.6, 0.5, 0.4\n0.6, 1, 0.6, 0.5\n0.5, 0.6, 1, 0.6\n0.4, 0.5, 0.6, 1")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'cs' || input['%s'] == 'ar1'", ns("corr_mmrmp"), ns("corr_mmrmp")),
          numericInput(ns("visits_mmrmp"), "Number of visits", value = 4, min = 2, step = 1),
          numericInput(ns("rho_mmrmp"), "Correlation (rho)", value = 0.5, min = -0.99, max = 0.99, step = 0.05)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'toeplitz'", ns("corr_mmrmp")),
          textInput(ns("rho_list_mmrmp"), "Correlations at distance 1, 2, ... (visits = one more than the number given)", value = "0.6, 0.5, 0.4")),
        textInput(ns("sd_mmrmp"), "SD of the outcome: one number, or one per visit", value = "1"),
        radioButtons(ns("missing_mmrmp"), "Missing data", inline = TRUE,
                     choices = c("Dropout (retention per visit)" = "monotone", "Any pattern (missed visits, returns)" = "patterns")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'monotone'", ns("missing_mmrmp")),
          textInput(ns("ra_mmrmp"), "Arm 1: share still observed at each visit (comma-separated, non-increasing)", value = "1, 0.9, 0.85, 0.8"),
          textInput(ns("rb_mmrmp"), "Arm 2: share still observed at each visit (blank = as arm 1)", value = "")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'patterns'", ns("missing_mmrmp")),
          textAreaInput(ns("patterns_mmrmp"), "Patterns: visits (1 observed, 0 missing), colon, percentage in arm 1 and in arm 2", rows = 4,
                        value = "1 1 1 1: 75\n1 1 0 1: 10\n1 1 1 0: 15")),
        radioButtons(ns("contrast_mmrmp"), "Difference tested", inline = TRUE,
                     choices = c("At the last visit" = "last", "Average over the visits after the first" = "average")),
        numericInput(ns("delta_mmrmp"), "Difference between the arms to detect (delta)", value = 0.5, step = 0.1),
        numericInput(ns("lambda_mmrmp"), with_tip("Allocation ratio, arm 1 : arm 2 (n1/n2)", "allocation_ratio"), value = 1, min = 0.01, step = 0.1),
        selectInput(ns("alternative_mmrmp"), "Alternative hypothesis", choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided")),
        radioButtons(ns("test_mmrmp"), "Final test", inline = TRUE,
                     choices = c("Normal approximation (z)" = "z", "Small-sample t (N - 2 df)" = "t"), selected = "z"),
        pct_input(ns("alpha_mmrmp"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_mmrmp"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("diggle"),
        textInput(ns("visit_times_diggle"), "Visit times (comma-separated)", value = "0, 2, 5"),
        numericInput(ns("delta_diggle"), "Slope difference to detect (delta)", value = 0.5, step = 0.1),
        numericInput(ns("sigma2_diggle"), "Marginal (residual) variance at a single visit", value = 100, min = 0.0001, step = 1),
        selectInput(ns("correlation_diggle"), "Working correlation", choices = c(
          "Exchangeable (the same between any two visits)" = "exchangeable",
          "Damped exponential (falls with the time between visits)" = "damped_exponential")),
        numericInput(ns("rho_diggle"), "Working correlation (rho; for the damped exponential, at a lag of one time unit)", value = 0.2, min = 0.001, max = 0.999, step = 0.01),
        conditionalPanel(condition = sprintf("input['%s'] == 'damped_exponential'", ns("correlation_diggle")),
          numericInput(ns("gamma_diggle"), "Damping parameter (gamma; 0 = exchangeable, 1 = exponential)", value = 1, min = 0, step = 0.1)),
        selectInput(ns("alternative_diggle"), "Alternative hypothesis",
                    choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided"), selected = "one.sided"),
        pct_input(ns("alpha_diggle"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_diggle"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("edland"),
        textInput(ns("visit_times_edland"), "Visit times (comma-separated)", value = "0, 0.25, 0.5, 0.75, 1, 1.25, 1.5"),
        numericInput(ns("delta_edland"), "Slope difference to detect (delta)", value = 1.5, step = 0.1),
        numericInput(ns("sigma2_slope_edland"), "Random-slope variance", value = 24, min = 0.0001, step = 1),
        numericInput(ns("sigma2_residual_edland"), "Residual (within-subject) error variance", value = 10, min = 0.0001, step = 1),
        selectInput(ns("alternative_edland"), "Alternative hypothesis",
                    choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided")),
        pct_input(ns("alpha_edland"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_edland"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("hu"),
        textInput(ns("visit_times_hu"), "Visit times (comma-separated, must start at 0)", value = "0, 0.25, 0.5, 0.75, 1, 1.25, 1.5"),
        textInput(ns("p_hu"), "Attrition pattern: proportion whose last visit is each listed time (comma-separated, sums to 1)",
                  value = "0, 0, 0, 0, 0, 0, 1"),
        numericInput(ns("delta_hu"), "Slope difference to detect (delta)", value = 1.5, step = 0.1),
        numericInput(ns("sigma2_slope_hu"), "Random-slope variance", value = 24, min = 0.0001, step = 1),
        numericInput(ns("sigma2_residual_hu"), "Residual (within-subject) error variance", value = 10, min = 0.0001, step = 1),
        numericInput(ns("sigma2_intercept_hu"), "Random-intercept variance (0 if not applicable)", value = 0, min = 0, step = 1),
        numericInput(ns("corr_intercept_slope_hu"), "Intercept-slope correlation", value = 0.5, min = -0.999, max = 0.999, step = 0.01),
        numericInput(ns("lambda_hu"), with_tip("Allocation ratio (group 1 / group 2)", "allocation_ratio"), value = 1, min = 0.01, step = 0.1),
        selectInput(ns("alternative_hu"), "Alternative hypothesis",
                    choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided")),
        pct_input(ns("alpha_hu"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_hu"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("time_varying"),
        fluidRow(
          column(6, numericInput(ns("delta_tv"), "Exposure effect to detect (mean difference)", value = 0.2, step = 0.05)),
          column(6, numericInput(ns("sigma_tv"), "Residual SD of the outcome", value = 1, min = 0.0001, step = 0.1))
        ),
        fluidRow(
          column(6, numericInput(ns("r_tv"), "Follow-up measurements after baseline (r)", value = 14, min = 1, step = 1)),
          column(6, numericInput(ns("rho_tv"), "Correlation between two measurements of a person", value = 0.8,
                                 min = 0, max = 0.99, step = 0.05))
        ),
        fluidRow(
          column(6, pct_input(ns("prevalence_tv"), "Proportion exposed at each visit", 0.37, min = 0.001, max = 0.999, step = 0.01)),
          column(6, numericInput(ns("rho_e_tv"), "Intraclass correlation of the exposure (1 = never changes)", value = 0.13,
                                 min = -1, max = 1, step = 0.05))
        ),
        radioButtons(ns("model_tv"), "Analysis",
                     choices = c("Marginal: exposure effect between and within people" = "marginal",
                                 "Within-person changes only (removes confounding by anything constant in a person)" = "within")),
        pct_input(ns("alpha_tv"), "Significance level (alpha, two-sided)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_tv"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("time_varying_slope"),
        fluidRow(
          column(6, numericInput(ns("gamma_tvs"), "Difference in rate of change to detect (per unit of time)",
                                 value = 0.1, step = 0.05)),
          column(6, numericInput(ns("sigma_tvs"), "Residual SD of the outcome", value = 1, min = 0.0001, step = 0.1))
        ),
        fluidRow(
          column(6, numericInput(ns("r_tvs"), "Follow-up measurements after baseline (r)", value = 5, min = 1, max = 60, step = 1)),
          column(6, numericInput(ns("spacing_tvs"), "Time between measurements (same unit as the rate)", value = 1,
                                 min = 0.0001, step = 0.5))
        ),
        fluidRow(
          column(6, numericInput(ns("rho_tvs"), "Correlation between two measurements of a person", value = 0.5,
                                 min = 0, max = 0.99, step = 0.05)),
          column(6, numericInput(ns("theta_tvs"), "Damping of that correlation (0 = constant, 1 = autoregressive)",
                                 value = 0, min = 0, max = 1, step = 0.1))
        ),
        fluidRow(
          column(6, pct_input(ns("prevalence_tvs"), "Proportion exposed at each visit", 0.3, min = 0.001, max = 0.999, step = 0.01)),
          column(6, numericInput(ns("rho_e_tvs"), "Intraclass correlation of the exposure (1 = never changes)", value = 0.6,
                                 min = -1, max = 1, step = 0.05))
        ),
        radioButtons(ns("model_tvs"), "Model",
                     choices = c("Cumulative exposure, fitted to the changes between visits" = "cumulative_change",
                                 "Cumulative exposure, fitted to the levels" = "cumulative",
                                 "Acute: a different slope while exposed" = "acute",
                                 "Acute, fitted to the changes between visits" = "acute_change")),
        pct_input(ns("alpha_tvs"), "Significance level (alpha, two-sided)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_tvs"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(longitudinal_content$slope_diff$title),
      render_formula_block(longitudinal_content$slope_diff$formula_latex),
      shiny::markdown(longitudinal_content$slope_diff$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$slope_diff$worked_example),
      hr(),
      h4(longitudinal_content$mmrm_ar1$title),
      render_formula_block(longitudinal_content$mmrm_ar1$formula_latex),
      shiny::markdown(longitudinal_content$mmrm_ar1$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$mmrm_ar1$worked_example),
      hr(),
      h4(longitudinal_content$mmrm_patterns$title),
      render_formula_block(longitudinal_content$mmrm_patterns$formula_latex),
      shiny::markdown(longitudinal_content$mmrm_patterns$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$mmrm_patterns$worked_example),
      hr(),
      h4(longitudinal_content$diggle$title),
      render_formula_block(longitudinal_content$diggle$formula_latex),
      shiny::markdown(longitudinal_content$diggle$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$diggle$worked_example),
      hr(),
      h4(longitudinal_content$edland$title),
      render_formula_block(longitudinal_content$edland$formula_latex),
      shiny::markdown(longitudinal_content$edland$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$edland$worked_example),
      hr(),
      h4(longitudinal_content$hu$title),
      render_formula_block(longitudinal_content$hu$formula_latex),
      shiny::markdown(longitudinal_content$hu$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$hu$worked_example),
      hr(),
      h4(longitudinal_content$time_varying$title),
      render_formula_block(longitudinal_content$time_varying$formula_latex),
      shiny::markdown(longitudinal_content$time_varying$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$time_varying$worked_example),
      hr(),
      h4(longitudinal_content$time_varying_slope$title),
      render_formula_block(longitudinal_content$time_varying_slope$formula_latex),
      shiny::markdown(longitudinal_content$time_varying_slope$explanation),
      h5("Worked example"),
      shiny::markdown(longitudinal_content$time_varying_slope$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(longitudinal_content$slope_diff$title),
      p(strong("Citation: "), longitudinal_content$slope_diff$citation),
      p(strong("Implemented via: "), code(longitudinal_content$slope_diff$backend)),
      hr(),
      h4(longitudinal_content$mmrm_ar1$title),
      p(strong("Citation: "), longitudinal_content$mmrm_ar1$citation),
      p(strong("Implemented via: "), code(longitudinal_content$mmrm_ar1$backend)),
      hr(),
      h4(longitudinal_content$mmrm_patterns$title),
      p(strong("Citation: "), longitudinal_content$mmrm_patterns$citation),
      p(strong("Implemented via: "), code(longitudinal_content$mmrm_patterns$backend)),
      hr(),
      h4(longitudinal_content$diggle$title),
      p(strong("Citation: "), longitudinal_content$diggle$citation),
      p(strong("Implemented via: "), code(longitudinal_content$diggle$backend)),
      hr(),
      h4(longitudinal_content$edland$title),
      p(strong("Citation: "), longitudinal_content$edland$citation),
      p(strong("Implemented via: "), code(longitudinal_content$edland$backend)),
      hr(),
      h4(longitudinal_content$hu$title),
      p(strong("Citation: "), longitudinal_content$hu$citation),
      p(strong("Implemented via: "), code(longitudinal_content$hu$backend)),
      hr(),
      h4(longitudinal_content$time_varying$title),
      p(strong("Citation: "), longitudinal_content$time_varying$citation),
      p(strong("Implemented via: "), code(longitudinal_content$time_varying$backend)),
      hr(),
      h4(longitudinal_content$time_varying_slope$title),
      p(strong("Citation: "), longitudinal_content$time_varying_slope$citation),
      p(strong("Implemented via: "), code(longitudinal_content$time_varying_slope$backend)),
      verification_ui("longitudinal")
    )
  )
}

mod_longitudinal_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tv_args <- function() {
      req(input$delta_tv, input$sigma_tv, input$r_tv, !is.null(input$rho_tv), !is.na(input$rho_tv),
          pct_value(input, "prevalence_tv"), !is.null(input$rho_e_tv), !is.na(input$rho_e_tv), input$model_tv,
          pct_value(input, "alpha_tv"), pct_value(input, "power_tv"))
      list(delta = input$delta_tv, sigma = input$sigma_tv, rho = input$rho_tv, r = input$r_tv,
           prevalence = pct_value(input, "prevalence_tv"), rho_exposure = input$rho_e_tv, model = input$model_tv,
           alpha = pct_value(input, "alpha_tv"), power = pct_value(input, "power_tv"))
    }

    mmrmp_args <- function() {
      req(input$corr_mmrmp, input$sd_mmrmp, input$missing_mmrmp, input$contrast_mmrmp, input$delta_mmrmp, input$lambda_mmrmp,
          input$alternative_mmrmp, pct_value(input, "alpha_mmrmp"), pct_value(input, "power_mmrmp"))
      if (input$corr_mmrmp %in% c("cs", "ar1")) req(input$visits_mmrmp, !is.null(input$rho_mmrmp), !is.na(input$rho_mmrmp))
      R <- .mmrm_patterns_correlation(input$corr_mmrmp, input$visits_mmrmp, input$rho_mmrmp, input$rho_list_mmrmp, input$matrix_mmrmp)
      J <- nrow(R)
      sds <- suppressWarnings(as.numeric(strsplit(trimws(input$sd_mmrmp), "[,[:space:]]+")[[1]]))
      if (!length(sds) || anyNA(sds)) stop("Give the SD as a number, or one number per visit separated by commas.", call. = FALSE)
      contrast <- if (input$contrast_mmrmp == "last") c(rep(0, J - 1), 1) else c(0, rep(1 / (J - 1), J - 1))
      args <- list(delta = input$delta_mmrmp, R = R, sigma = sds, lambda = input$lambda_mmrmp, contrast = contrast,
                   alpha = pct_value(input, "alpha_mmrmp"), power = pct_value(input, "power_mmrmp"), alternative = input$alternative_mmrmp,
                   test = if (is.null(input$test_mmrmp)) "z" else input$test_mmrmp)
      if (input$missing_mmrmp == "monotone") {
        args$ra <- .parse_visit_times(input$ra_mmrmp)
        if (nzchar(trimws(input$rb_mmrmp))) args$rb <- .parse_visit_times(input$rb_mmrmp)
      } else {
        pp <- .parse_mmrm_patterns(input$patterns_mmrmp, J)
        args$patterns <- pp$patterns; args$pa <- pp$pa; args$pb <- pp$pb
      }
      args
    }

    tvs_args <- function() {
      req(input$gamma_tvs, input$sigma_tvs, input$r_tvs, input$spacing_tvs, !is.null(input$rho_tvs), !is.na(input$rho_tvs),
          !is.null(input$theta_tvs), !is.na(input$theta_tvs), pct_value(input, "prevalence_tvs"),
          !is.null(input$rho_e_tvs), !is.na(input$rho_e_tvs), input$model_tvs,
          pct_value(input, "alpha_tvs"), pct_value(input, "power_tvs"))
      list(gamma = input$gamma_tvs, sigma = input$sigma_tvs, rho = input$rho_tvs, r = input$r_tvs,
           prevalence = pct_value(input, "prevalence_tvs"), rho_exposure = input$rho_e_tvs, model = input$model_tvs,
           spacing = input$spacing_tvs, theta = input$theta_tvs,
           alpha = pct_value(input, "alpha_tvs"), power = pct_value(input, "power_tvs"))
    }

    result <- reactive({
      req(input$design)

      if (input$design == "mmrm_patterns") {
        return(tryCatch(list(ok = TRUE, value = do.call(calc_mmrm_patterns, mmrmp_args())),
                        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))))
      }

      if (input$design == "time_varying_slope") {
        args <- tvs_args()
        return(tryCatch(list(ok = TRUE, value = do.call(calc_time_varying_slope, args)),
                        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))))
      }

      if (input$design == "time_varying") {
        args <- tv_args()
        return(tryCatch(list(ok = TRUE, value = do.call(calc_time_varying_exposure, args)),
                        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))))
      }

      if (input$design == "slope_diff") {
        req(input$visit_times, input$delta, input$sigma2_intercept, input$sigma2_slope,
            input$corr_intercept_slope, input$sigma2_residual, pct_value(input, "allocation1"),
            input$alternative, pct_value(input, "alpha"), pct_value(input, "power"))
        tryCatch(
          {
            visit_times <- .parse_visit_times(input$visit_times)
            cov_intercept_slope <- input$corr_intercept_slope *
              sqrt(input$sigma2_intercept) * sqrt(input$sigma2_slope)
            list(ok = TRUE, value = calc_longitudinal_slope_diff(
              visit_times = visit_times, delta = input$delta,
              sigma2_intercept = input$sigma2_intercept, sigma2_slope = input$sigma2_slope,
              cov_intercept_slope = cov_intercept_slope, sigma2_residual = input$sigma2_residual,
              allocation1 = pct_value(input, "allocation1"), alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
              alternative = input$alternative
            ))
          },
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "mmrm_ar1") {
        req(input$rho_mmrm, input$ra_mmrm, input$sigma_mmrm, input$lambda_mmrm,
            input$delta_mmrm, input$alternative_mmrm, pct_value(input, "alpha_mmrm"), pct_value(input, "power_mmrm"))
        tryCatch(
          {
            ra <- .parse_visit_times(input$ra_mmrm)
            rb <- if (nzchar(trimws(input$rb_mmrm))) .parse_visit_times(input$rb_mmrm) else NULL
            list(ok = TRUE, value = calc_mmrm_ar1(
              rho = input$rho_mmrm, ra = ra, rb = rb, sigma = input$sigma_mmrm,
              lambda = input$lambda_mmrm, delta = input$delta_mmrm,
              alpha = pct_value(input, "alpha_mmrm"), power = pct_value(input, "power_mmrm"),
              alternative = input$alternative_mmrm
            ))
          },
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "diggle") {
        req(input$visit_times_diggle, input$delta_diggle, input$sigma2_diggle, input$rho_diggle,
            input$alternative_diggle, pct_value(input, "alpha_diggle"), pct_value(input, "power_diggle"))
        tryCatch(
          {
            visit_times <- .parse_visit_times(input$visit_times_diggle)
            list(ok = TRUE, value = calc_longitudinal_diggle(
              visit_times = visit_times, delta = input$delta_diggle, sigma2 = input$sigma2_diggle,
              rho = input$rho_diggle, alpha = pct_value(input, "alpha_diggle"), power = pct_value(input, "power_diggle"),
              alternative = input$alternative_diggle,
              correlation = if (is.null(input$correlation_diggle)) "exchangeable" else input$correlation_diggle, gamma = if (is.null(input$gamma_diggle) || is.na(input$gamma_diggle)) 1 else input$gamma_diggle
            ))
          },
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "edland") {
        req(input$visit_times_edland, input$delta_edland, input$sigma2_slope_edland,
            input$sigma2_residual_edland, input$alternative_edland, pct_value(input, "alpha_edland"), pct_value(input, "power_edland"))
        tryCatch(
          {
            visit_times <- .parse_visit_times(input$visit_times_edland)
            list(ok = TRUE, value = calc_longitudinal_edland(
              visit_times = visit_times, delta = input$delta_edland,
              sigma2_slope = input$sigma2_slope_edland, sigma2_residual = input$sigma2_residual_edland,
              alpha = pct_value(input, "alpha_edland"), power = pct_value(input, "power_edland"),
              alternative = input$alternative_edland
            ))
          },
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(input$visit_times_hu, input$p_hu, input$delta_hu, input$sigma2_slope_hu,
            input$sigma2_residual_hu, input$sigma2_intercept_hu, input$corr_intercept_slope_hu,
            input$lambda_hu, input$alternative_hu, pct_value(input, "alpha_hu"), pct_value(input, "power_hu"))
        tryCatch(
          {
            visit_times <- .parse_visit_times(input$visit_times_hu)
            p <- .parse_visit_times(input$p_hu)
            list(ok = TRUE, value = calc_longitudinal_hu(
              visit_times = visit_times, p = p, delta = input$delta_hu,
              sigma2_slope = input$sigma2_slope_hu, sigma2_residual = input$sigma2_residual_hu,
              sigma2_intercept = input$sigma2_intercept_hu, cor_intercept_slope = input$corr_intercept_slope_hu,
              lambda = input$lambda_hu, alpha = pct_value(input, "alpha_hu"), power = pct_value(input, "power_hu"),
              alternative = input$alternative_hu
            ))
          },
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
      if (input$design == "mmrm_patterns") {
        return(tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Arm 1: %d, arm 2: %d", as.integer(v$n1), as.integer(v$n2))),
          p(sprintf("The missing data inflate the variance of the difference by %.1f%% in arm 1 and %.1f%% in arm 2; with complete data %d would do.",
                    (v$inflation_1 - 1) * 100, (v$inflation_2 - 1) * 100, as.integer(v$n_total_complete))),
          p(class = "text-muted small", if (identical(v$inputs$test, "t"))
            "t test with N - 2 degrees of freedom (exact for complete data at the last visit; with missing data the model's own degrees of freedom are somewhat fewer); assumes the data are missing at random."
            else "Normal approximation, as Lu, Luo & Chen; assumes the data are missing at random.")
        ))
      }
      if (input$design == "time_varying_slope") {
        return(tagList(
          p(strong("Participants: "), v$n),
          p(sprintf("Each measured %d times (%d measurements in all).", v$measurements, v$n * v$measurements)),
          p(class = "text-muted small", sprintf(
            "An exposure that never changed (intraclass correlation 1) would ask for %d participants with this model (ratio %.2f).",
            v$n_time_invariant, v$ssr)),
          p(class = "text-muted small", sprintf("Lowest possible intraclass correlation of the exposure here: %.3f.",
                                                v$rho_exposure_min))
        ))
      }
      if (input$design == "time_varying") {
        return(tagList(
          p(strong("Participants: "), v$n),
          p(sprintf("Each measured %d times (%d measurements in all).", v$measurements, v$n * v$measurements)),
          if (!is.na(v$n_time_invariant)) p(class = "text-muted small", sprintf(
            "Treating the exposure as fixed for each person would ask for %d participants (%.1f times as many).",
            v$n_time_invariant, v$ssr)),
          p(class = "text-muted small", sprintf("Lowest possible intraclass correlation of the exposure here: %.3f.",
                                                v$rho_exposure_min))
        ))
      }
      if (input$design == "slope_diff") {
        tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Group 1: %d, Group 0: %d", v$n1, v$n0))
        )
      } else if (input$design %in% c("mmrm_ar1", "hu")) {
        tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Group 1: %d, Group 2: %d", v$n1, v$n2))
        )
      } else {
        tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Per group: %d", v$n_per_group))
        )
      }
    })

    render_export_handlers(output, result, function() longitudinal_content[[input$design]], card = TRUE)

    # Power curves (ROADMAP P1 item 10): all five designs; effect = delta
    # in each, scanned symmetrically around 0 (0 itself is excluded).
    render_power_curves(output, function() {
      req(input$design)
      axis_power <- list(param = "power", values = curve_range_power())
      delta_axis <- function(delta) {
        list(param = "delta", values = curve_range_around(0, 3 * abs(delta)), label = "delta (treatment effect)")
      }
      parse_or_null <- function(expr) tryCatch(expr, error = function(e) NULL)
      if (input$design == "mmrm_patterns") {
        args <- parse_or_null(mmrmp_args())
        req(args)
        return(list(calc_fn = calc_mmrm_patterns, args = args, effect = delta_axis(args$delta), power = axis_power))
      }
      if (input$design == "time_varying_slope") {
        args <- tvs_args()
        return(list(calc_fn = calc_time_varying_slope, args = args,
                    effect = list(param = "gamma", values = curve_range_around(0, 3 * abs(args$gamma)),
                                  label = "gamma (difference in rate of change)"),
                    power = axis_power))
      }
      if (input$design == "time_varying") {
        args <- tv_args()
        return(list(calc_fn = calc_time_varying_exposure, args = args, effect = delta_axis(args$delta), power = axis_power))
      }

      if (input$design == "slope_diff") {
        req(input$visit_times, input$delta, input$sigma2_intercept, input$sigma2_slope,
            input$corr_intercept_slope, input$sigma2_residual, pct_value(input, "allocation1"),
            input$alternative, pct_value(input, "alpha"), pct_value(input, "power"))
        visit_times <- parse_or_null(.parse_visit_times(input$visit_times))
        req(visit_times)
        list(
          calc_fn = calc_longitudinal_slope_diff,
          args = list(visit_times = visit_times, delta = input$delta,
                       sigma2_intercept = input$sigma2_intercept, sigma2_slope = input$sigma2_slope,
                       cov_intercept_slope = input$corr_intercept_slope *
                         sqrt(input$sigma2_intercept) * sqrt(input$sigma2_slope),
                       sigma2_residual = input$sigma2_residual, allocation1 = pct_value(input, "allocation1"),
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative),
          effect = delta_axis(input$delta), power = axis_power
        )
      } else if (input$design == "mmrm_ar1") {
        req(input$rho_mmrm, input$ra_mmrm, input$sigma_mmrm, input$lambda_mmrm,
            input$delta_mmrm, input$alternative_mmrm, pct_value(input, "alpha_mmrm"), pct_value(input, "power_mmrm"))
        ra <- parse_or_null(.parse_visit_times(input$ra_mmrm))
        req(ra)
        rb <- if (nzchar(trimws(input$rb_mmrm))) parse_or_null(.parse_visit_times(input$rb_mmrm)) else NULL
        list(
          calc_fn = calc_mmrm_ar1,
          args = list(rho = input$rho_mmrm, ra = ra, rb = rb, sigma = input$sigma_mmrm,
                       lambda = input$lambda_mmrm, delta = input$delta_mmrm,
                       alpha = pct_value(input, "alpha_mmrm"), power = pct_value(input, "power_mmrm"),
                       alternative = input$alternative_mmrm),
          effect = delta_axis(input$delta_mmrm), power = axis_power
        )
      } else if (input$design == "diggle") {
        req(input$visit_times_diggle, input$delta_diggle, input$sigma2_diggle, input$rho_diggle,
            input$alternative_diggle, pct_value(input, "alpha_diggle"), pct_value(input, "power_diggle"))
        visit_times <- parse_or_null(.parse_visit_times(input$visit_times_diggle))
        req(visit_times)
        list(
          calc_fn = calc_longitudinal_diggle,
          args = list(visit_times = visit_times, delta = input$delta_diggle, sigma2 = input$sigma2_diggle,
                       rho = input$rho_diggle, alpha = pct_value(input, "alpha_diggle"), power = pct_value(input, "power_diggle"),
                       alternative = input$alternative_diggle,
                       correlation = if (is.null(input$correlation_diggle)) "exchangeable" else input$correlation_diggle, gamma = if (is.null(input$gamma_diggle) || is.na(input$gamma_diggle)) 1 else input$gamma_diggle),
          effect = delta_axis(input$delta_diggle), power = axis_power
        )
      } else if (input$design == "edland") {
        req(input$visit_times_edland, input$delta_edland, input$sigma2_slope_edland,
            input$sigma2_residual_edland, input$alternative_edland, pct_value(input, "alpha_edland"), pct_value(input, "power_edland"))
        visit_times <- parse_or_null(.parse_visit_times(input$visit_times_edland))
        req(visit_times)
        list(
          calc_fn = calc_longitudinal_edland,
          args = list(visit_times = visit_times, delta = input$delta_edland,
                       sigma2_slope = input$sigma2_slope_edland, sigma2_residual = input$sigma2_residual_edland,
                       alpha = pct_value(input, "alpha_edland"), power = pct_value(input, "power_edland"),
                       alternative = input$alternative_edland),
          effect = delta_axis(input$delta_edland), power = axis_power
        )
      } else {
        req(input$visit_times_hu, input$p_hu, input$delta_hu, input$sigma2_slope_hu,
            input$sigma2_residual_hu, input$sigma2_intercept_hu, input$corr_intercept_slope_hu,
            input$lambda_hu, input$alternative_hu, pct_value(input, "alpha_hu"), pct_value(input, "power_hu"))
        visit_times <- parse_or_null(.parse_visit_times(input$visit_times_hu))
        p <- parse_or_null(.parse_visit_times(input$p_hu))
        req(visit_times, p)
        list(
          calc_fn = calc_longitudinal_hu,
          args = list(visit_times = visit_times, p = p, delta = input$delta_hu,
                       sigma2_slope = input$sigma2_slope_hu, sigma2_residual = input$sigma2_residual_hu,
                       sigma2_intercept = input$sigma2_intercept_hu,
                       cor_intercept_slope = input$corr_intercept_slope_hu,
                       lambda = input$lambda_hu, alpha = pct_value(input, "alpha_hu"), power = pct_value(input, "power_hu"),
                       alternative = input$alternative_hu),
          effect = delta_axis(input$delta_hu), power = axis_power
        )
      }
    })
  })
}
