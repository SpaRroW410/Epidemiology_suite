# Multiplicity Adjustment module: Calculate / Formula-Help / Reference
# sub-tabs. Follows the same module contract as mod_means.R (docs/SDD.md
# #8) -- a "base test" radio selects which of this app's own already-
# verified formulas to re-run with a Bonferroni/Sidak-adjusted alpha.

multiplicity_meta <- list(
  id = "multiplicity",
  nav_title = "Multiplicity Adjustment"
)

mod_multiplicity_ui <- function(id) {
  ns <- NS(id)

  # See mod_proportion.R for why conditionalPanel() conditions are built
  # with ns() rather than hardcoded -- same reasoning applies here.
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
        ns("design"), "Base test to re-run with the adjusted alpha",
        choices = c(
          "One proportion vs. reference" = "proportion_1s",
          "Two independent proportions" = "proportion_2s",
          "One mean vs. reference" = "means_1s",
          "Two independent means" = "means_2s",
          "Two independent means, FDR (Benjamini-Hochberg)-controlled" = "fdr_means_2s",
          "Two-sample microarray/genomics, FDR-controlled (exact)" = "fdr_microarray",
          "Multi-arm trial vs. common control, means (Dunnett)" = "dunnett",
          "Multi-arm trial vs. common control, proportions (Dunnett)" = "dunnett_prop",
          "Several endpoints: Holm, Hochberg or fixed sequence (simulated)" = "holm"
        ),
        selected = "proportion_2s"
      ),
      conditionalPanel(
        condition = design_is("proportion_1s"),
        pct_input(ns("p0"), "p0 (reference proportion)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p1_prop1s"), "p1 (expected proportion)", 0.65, min = 0.001, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("proportion_2s"),
        pct_input(ns("p1"), "p1 (group 1 proportion)", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p2"), "p2 (group 2 proportion)", 0.65, min = 0.001, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("means_1s"),
        numericInput(ns("mu0"), "mu0 (reference mean)", value = 0),
        numericInput(ns("mu1_means1s"), "mu1 (expected mean)", value = 0.5),
        numericInput(ns("sd_1s"), "sd (expected standard deviation)", value = 1, min = 0.0001)
      ),
      conditionalPanel(
        condition = design_is("means_2s"),
        numericInput(ns("mu1_means2s"), "mu1 (group 1 mean)", value = 10),
        numericInput(ns("mu2_means2s"), "mu2 (group 2 mean)", value = 12),
        numericInput(ns("sd_2s"), "sd (common/pooled standard deviation)", value = 5, min = 0.0001)
      ),
      conditionalPanel(
        condition = design_is("fdr_means_2s"),
        effect_d_ui(ns, "d_fdr", 1, label = "Cohen's d (effect size for the truly non-null tests)"),
        pct_input(ns("pi1_fdr"), "pi1 (assumed proportion of the m tests that are truly non-null)", 0.25, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("fdr_level"), "Target false discovery rate (FDR)", 0.05, min = 0.001, max = 0.5, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("fdr_microarray"),
        numericInput(ns("delta_fdrma"), "delta (common difference in mean expression between groups)",
                     value = 1, step = 0.1),
        numericInput(ns("sigma_fdrma"), "sigma (common within-group standard deviation)",
                     value = 0.5, min = 0.0001, step = 0.1),
        pct_input(ns("pi0_fdrma"), "pi0 (assumed proportion of genes/tests that are truly NOT differentially expressed)", 0.95, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("fdr_level_fdrma"), "Target false discovery rate (FDR)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        numericInput(ns("max_n_fdrma"), "Maximum per-group sample size to search up to",
                     value = 35, min = 3, step = 1),
        selectInput(ns("side_fdrma"), "Alternative",
                    choices = c("Two-sided" = "two-sided", "Upper" = "upper", "Lower" = "lower")),
        pct_input(ns("power_fdrma"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("dunnett"),
        effect_d_ui(ns, "d_dunnett", 0.5, label = "Cohen's d (same for every active arm vs. control)"),
        numericInput(ns("k_dunnett"), "Number of active (non-control) arms, k", value = 3, min = 2, step = 1)
      ),
      conditionalPanel(
        condition = design_is("dunnett_prop"),
        pct_input(ns("p_control"), "Proportion with the outcome in the control arm", 0.3, min = 0.001, max = 0.999, step = 0.01),
        textInput(ns("p_active"), "Percentage with the outcome in each active arm (comma-separated, one per arm)", value = "45, 45, 45"),
        numericInput(ns("ratio_dp"), "Controls per patient in one active arm (1 = all arms equal)", value = 1, min = 0.1, max = 20, step = 0.1),
        radioButtons(ns("target_dp"), "Power for",
                     choices = c("Each comparison on its own" = "each",
                                 "At least one comparison significant" = "any",
                                 "Every comparison significant" = "all")),
        radioButtons(ns("side_dp"), "Alternative hypothesis",
                     choices = c("Two-sided" = "two.sided", "One-sided, in the expected direction" = "one.sided"))
      ),
      conditionalPanel(
        condition = design_is("holm"),
        textInput(ns("d_holm"), "Cohen's d for each endpoint (comma-separated; one value = the same for all m)",
                  value = "0.4, 0.5, 0.5"),
        numericInput(ns("rho_holm"), "Correlation between the endpoints (rho)", value = 0.3, min = -0.99, max = 0.99, step = 0.1),
        radioButtons(ns("procedure_holm"), "Procedure",
                     choices = c("Holm (step-down)" = "holm", "Hochberg (step-up)" = "hochberg",
                                 "Fixed sequence (in the order given, each at alpha)" = "fixed_sequence")),
        radioButtons(ns("target_holm"), "Power to",
                     choices = c("Reject every endpoint" = "all",
                                 "Reject each endpoint (each one's own power)" = "each",
                                 "Reject at least one endpoint" = "any"))
      ),
      hr(),
      conditionalPanel(
        condition = paste0("!(", design_is("dunnett", "dunnett_prop", "fdr_microarray"), ")"),
        numericInput(ns("m"), "Number of planned simultaneous comparisons (m)", value = 4, min = 1, step = 1)
      ),
      conditionalPanel(
        condition = paste0("!(", design_is("fdr_means_2s", "fdr_microarray"), ")"),
        pct_input(ns("alpha"), "Family-wise significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01)
      ),
      conditionalPanel(
        condition = paste0("!(", design_is("fdr_means_2s", "fdr_microarray", "dunnett", "dunnett_prop", "holm"), ")"),
        radioButtons(
          ns("method"), "Correction method",
          choices = c("Bonferroni (always valid)" = "bonferroni",
                      "Sidak (exact under independence)" = "sidak"),
          selected = "bonferroni"
        )
      ),
      advanced_options_ui(
        ns, condition = paste0("!(", design_is("fdr_means_2s", "fdr_microarray", "dunnett", "dunnett_prop", "holm"), ")"),
        selectInput(
          ns("alternative"), "Alternative hypothesis",
          choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
        )
      ),
      conditionalPanel(
        condition = paste0("!(", design_is("fdr_microarray"), ")"),
        pct_input(ns("power"), "Desired power (average power, for the FDR design; per-comparison power otherwise)", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(multiplicity_content$overview$title),
      render_formula_block(multiplicity_content$overview$formula_latex),
      shiny::markdown(multiplicity_content$overview$explanation),
      h5("Worked example"),
      shiny::markdown(multiplicity_content$overview$worked_example),
      hr(),
      h4(multiplicity_content$fdr$title),
      render_formula_block(multiplicity_content$fdr$formula_latex),
      shiny::markdown(multiplicity_content$fdr$explanation),
      h5("Worked example"),
      shiny::markdown(multiplicity_content$fdr$worked_example),
      hr(),
      h4(multiplicity_content$fdr_microarray$title),
      render_formula_block(multiplicity_content$fdr_microarray$formula_latex),
      shiny::markdown(multiplicity_content$fdr_microarray$explanation),
      h5("Worked example"),
      shiny::markdown(multiplicity_content$fdr_microarray$worked_example),
      hr(),
      h4(multiplicity_content$dunnett$title),
      render_formula_block(multiplicity_content$dunnett$formula_latex),
      shiny::markdown(multiplicity_content$dunnett$explanation),
      h5("Worked example"),
      shiny::markdown(multiplicity_content$dunnett$worked_example),
      hr(),
      h4(multiplicity_content$dunnett_prop$title),
      render_formula_block(multiplicity_content$dunnett_prop$formula_latex),
      shiny::markdown(multiplicity_content$dunnett_prop$explanation),
      h5("Worked example"),
      shiny::markdown(multiplicity_content$dunnett_prop$worked_example),
      hr(),
      h4(multiplicity_content$holm$title),
      render_formula_block(multiplicity_content$holm$formula_latex),
      shiny::markdown(multiplicity_content$holm$explanation),
      h5("Worked example"),
      shiny::markdown(multiplicity_content$holm$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(multiplicity_content$overview$title),
      p(strong("Citation: "), multiplicity_content$overview$citation),
      p(strong("Implemented via: "), code(multiplicity_content$overview$backend)),
      hr(),
      h4(multiplicity_content$fdr$title),
      p(strong("Citation: "), multiplicity_content$fdr$citation),
      p(strong("Implemented via: "), code(multiplicity_content$fdr$backend)),
      hr(),
      h4(multiplicity_content$fdr_microarray$title),
      p(strong("Citation: "), multiplicity_content$fdr_microarray$citation),
      p(strong("Implemented via: "), code(multiplicity_content$fdr_microarray$backend)),
      hr(),
      h4(multiplicity_content$dunnett$title),
      p(strong("Citation: "), multiplicity_content$dunnett$citation),
      p(strong("Implemented via: "), code(multiplicity_content$dunnett$backend)),
      hr(),
      h4(multiplicity_content$dunnett_prop$title),
      p(strong("Citation: "), multiplicity_content$dunnett_prop$citation),
      p(strong("Implemented via: "), code(multiplicity_content$dunnett_prop$backend)),
      hr(),
      h4(multiplicity_content$holm$title),
      p(strong("Citation: "), multiplicity_content$holm$citation),
      p(strong("Implemented via: "), code(multiplicity_content$holm$backend)),
      verification_ui("multiplicity")
    )
  )
}

mod_multiplicity_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    es_links_server(input, session)
    effect_d_server(input, output, "d_fdr")
    effect_d_server(input, output, "d_dunnett")
    holm_args <- function() {
      req(input$d_holm, input$m, !is.null(input$rho_holm), !is.na(input$rho_holm), input$target_holm,
          pct_value(input, "alpha"), pct_value(input, "power"))
      d <- suppressWarnings(as.numeric(strsplit(trimws(input$d_holm), "[,;[:space:]]+")[[1]]))
      if (length(d) == 0 || anyNA(d)) stop("Give Cohen's d as numbers separated by commas.")
      list(d = d, m = if (length(d) > 1) length(d) else input$m, rho = input$rho_holm,
           alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), target = input$target_holm,
           procedure = if (is.null(input$procedure_holm)) "holm" else input$procedure_holm)
    }
    dunnett_prop_args <- function() {
      req(input$p_active, pct_value(input, "p_control"), input$ratio_dp, input$target_dp, input$side_dp,
          pct_value(input, "alpha"), pct_value(input, "power"))
      p <- suppressWarnings(as.numeric(strsplit(trimws(gsub("%", "", input$p_active, fixed = TRUE)), "[,;[:space:]]+")[[1]]))
      if (length(p) == 0 || anyNA(p)) stop("Give the percentage in each active arm as numbers separated by commas, for example 45, 45, 50.")
      if (all(p < 1) && pct_value(input, "p_control") > 0.01) {
        stop(sprintf("Enter percentages for the active arms, for example %s instead of %s.",
                     paste(100 * p, collapse = ", "), paste(p, collapse = ", ")))
      }
      list(p_control = pct_value(input, "p_control"), p_active = p / 100, ratio = input$ratio_dp, alpha = pct_value(input, "alpha"),
           power = pct_value(input, "power"), target = input$target_dp, alternative = input$side_dp)
    }
    result <- reactive({
      req(input$design, input$m, pct_value(input, "power"))
      tryCatch(
        list(ok = TRUE, value = switch(
          input$design,
          proportion_1s = {
            req(pct_value(input, "p0"), pct_value(input, "p1_prop1s"), input$method, pct_value(input, "alpha"), input$alternative)
            calc_multiplicity_proportion_1s(
              p0 = pct_value(input, "p0"), p1 = pct_value(input, "p1_prop1s"), m = input$m, method = input$method,
              alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative
            )
          },
          proportion_2s = {
            req(pct_value(input, "p1"), pct_value(input, "p2"), input$method, pct_value(input, "alpha"), input$alternative)
            calc_multiplicity_proportion_2s(
              p1 = pct_value(input, "p1"), p2 = pct_value(input, "p2"), m = input$m, method = input$method,
              alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative
            )
          },
          means_1s = {
            req(input$mu0, input$mu1_means1s, input$sd_1s, input$method, pct_value(input, "alpha"), input$alternative)
            calc_multiplicity_means_1s(
              mu0 = input$mu0, mu1 = input$mu1_means1s, sd = input$sd_1s, m = input$m,
              method = input$method, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
              alternative = input$alternative
            )
          },
          means_2s = {
            req(input$mu1_means2s, input$mu2_means2s, input$sd_2s, input$method, pct_value(input, "alpha"), input$alternative)
            calc_multiplicity_means_2s(
              mu1 = input$mu1_means2s, mu2 = input$mu2_means2s, sd = input$sd_2s, m = input$m,
              method = input$method, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
              alternative = input$alternative
            )
          },
          fdr_means_2s = {
            req(pct_value(input, "pi1_fdr"), pct_value(input, "fdr_level"))
            calc_multiplicity_fdr_means(
              d = effect_d_value(input, "d_fdr"), m = input$m, pi1 = pct_value(input, "pi1_fdr"),
              fdr_level = pct_value(input, "fdr_level"), power = pct_value(input, "power")
            )
          },
          fdr_microarray = {
            req(input$delta_fdrma, input$sigma_fdrma, pct_value(input, "pi0_fdrma"),
                pct_value(input, "fdr_level_fdrma"), input$max_n_fdrma, input$side_fdrma, pct_value(input, "power_fdrma"))
            calc_fdr_microarray_two_sample(
              delta = input$delta_fdrma, sigma = input$sigma_fdrma,
              fdr_level = pct_value(input, "fdr_level_fdrma"), power = pct_value(input, "power_fdrma"),
              pi0 = pct_value(input, "pi0_fdrma"), max_n = as.integer(input$max_n_fdrma),
              side = input$side_fdrma
            )
          },
          holm = do.call(calc_multiplicity_holm, holm_args()),
          dunnett_prop = do.call(calc_multiplicity_dunnett_prop, dunnett_prop_args()),
          dunnett = {
            req(input$k_dunnett, pct_value(input, "alpha"))
            calc_multiplicity_dunnett(
              d = effect_d_value(input, "d_dunnett"), k = as.integer(input$k_dunnett),
              alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
            )
          }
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
      if (input$design == "fdr_microarray") {
        tagList(
          p(strong("Required sample size: "), v$n_per_group, " per group (", v$n_total, " total)"),
          p(sprintf("Achieved power = %.4f (critical value = %.3f, pi0 = %.3f, FDR level = %.3f)",
                     v$achieved_power, v$critical_value, v$inputs$pi0, v$inputs$fdr_level))
        )
      } else if (!is.null(v$alpha_star)) {
        tagList(
          p(strong("Required sample size: "), v$n_per_group, " per group (", v$n_total, " total)"),
          p(sprintf("Per-test alpha* = %.5f (m = %d, m1 = %d truly non-null, m0 = %d truly null, FDR level = %.3f)",
                     v$alpha_star, v$m, v$m1, v$m0, v$inputs$fdr_level))
        )
      } else if (input$design == "holm") {
        target <- c(all = "every endpoint rejected", each = "each endpoint's own power (smallest shown)",
                    any = "at least one endpoint rejected")[[v$target]]
        tagList(
          p(strong("Required sample size: "), v$n_per_group, " per group (", v$n_total, " total)"),
          p(sprintf("Simulated power (%s): %.3f, from %d simulated trials", target, v$achieved_power, v$inputs$nsim)),
          p(sprintf("Each endpoint's power with %s: %s",
                    c(holm = "Holm", hochberg = "Hochberg", fixed_sequence = "the fixed sequence")[[if (is.null(v$procedure)) "holm" else v$procedure]],
                    paste(sprintf("%.3f", v$marginal_power), collapse = ", "))),
          p(class = "text-muted small", sprintf("Bonferroni (alpha / %d for every endpoint) would need %d per group.",
                                                v$m, v$n_bonferroni))
        )
      } else if (!is.null(v$power_each_arm)) {
        what <- c(each = "each comparison on its own", any = "at least one comparison significant",
                  all = "every comparison significant")[[v$inputs$target]]
        tagList(
          p(strong("Required sample size: "), sprintf("%d in each of the %d active arms and %d controls (%d total)",
                                                       as.integer(v$n_per_active_arm), as.integer(v$k), as.integer(v$n_control),
                                                       as.integer(v$n_total))),
          p(sprintf("Power for %s: %.1f%%. Dunnett critical value: %.3f.", what, 100 * v$achieved_power, v$critical_value)),
          p(sprintf("Each comparison's own power: %s.", paste(sprintf("%.1f%%", 100 * v$power_each_arm), collapse = ", "))),
          if (!is.null(v$notes)) p(class = "text-danger", v$notes),
          p(class = "text-muted small", sprintf("With Bonferroni instead of Dunnett: %d in each active arm.", as.integer(v$n_bonferroni))),
          if (v$n_total_sqrt_k < v$n_total) {
            p(class = "text-muted small", sprintf(
              "With %.2f controls per patient of one active arm (the square root of the number of active arms), the total would be %d.",
              sqrt(v$k), as.integer(v$n_total_sqrt_k)))
          }
        )
      } else if (!is.null(v$n_per_arm)) {
        tagList(
          p(strong("Required sample size: "), v$n_per_arm, " per arm (", v$n_total,
            sprintf(" total, %d arms including control)", v$k + 1)),
          p(sprintf("Dunnett critical value = %.3f (k = %d active arms vs. control); achieved power = %.3f",
                     v$critical_value, v$k, v$achieved_power))
        )
      } else {
        n_line <- if (!is.null(v$n_total)) {
          p(strong("Required sample size: "), v$n_per_group, " per group (", v$n_total, " total)")
        } else {
          p(strong("Required total sample size: "), v$n)
        }
        tagList(
          n_line,
          p(sprintf("Adjusted per-comparison alpha = %.5f (from family-wise alpha = %.3f, m = %d, %s)",
                     v$alpha_adjusted, v$inputs$alpha_family, v$m, v$method))
        )
      }
    })

    render_export_handlers(output, result, function() {
      key <- input$design
      remap <- c("proportion_1s" = "overview", "proportion_2s" = "overview", "means_1s" = "overview", "means_2s" = "overview", "fdr_means_2s" = "fdr")
      multiplicity_content[[if (key %in% names(remap)) remap[[key]] else key]]
    }, card = TRUE, eager = FALSE)

    # Power curves (ROADMAP P1 item 10): wired for the four designs that
    # re-run an already-wired single-effect base test (proportion_1s/2s,
    # means_1s/2s). "fdr_means_2s" and "fdr_microarray" use a different
    # power concept (average/FDR-level power, not family-wise alpha) and
    # are left for a later batch. "dunnett" has a single scalar effect
    # (Cohen's d) but calc_multiplicity_dunnett() is NOT wired here: each
    # call does an internal mvtnorm::qmvt() root search (~1.4s), so a
    # 40-point grid takes ~47s per curve (measured) -- unusable in a plain
    # reactive. It would need a Calculate-button-gated pattern like the
    # Monte Carlo designs (item 7's monte_carlo_calculate_ui()), not a
    # live curve; left for a dedicated follow-up.
    render_power_curves(output, function() {
      if (input$design == "proportion_1s") {
        req(pct_value(input, "p0"), pct_value(input, "p1_prop1s"), input$m, input$method, pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_multiplicity_proportion_1s,
          args = list(p0 = pct_value(input, "p0"), p1 = pct_value(input, "p1_prop1s"), m = input$m, method = input$method,
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "p1", values = curve_range_proportion(), label = "p1 (expected proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "proportion_2s") {
        req(pct_value(input, "p1"), pct_value(input, "p2"), input$m, input$method, pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_multiplicity_proportion_2s,
          args = list(p1 = pct_value(input, "p1"), p2 = pct_value(input, "p2"), m = input$m, method = input$method,
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "p2", values = curve_range_proportion(), label = "p2 (group 2 proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "means_1s") {
        req(input$mu0, input$mu1_means1s, input$sd_1s, input$m, input$method,
            pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_multiplicity_means_1s,
          args = list(mu0 = input$mu0, mu1 = input$mu1_means1s, sd = input$sd_1s, m = input$m,
                       method = input$method, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
                       alternative = input$alternative),
          effect = list(param = "mu1", values = curve_range_around(input$mu0, 3 * input$sd_1s),
                        label = "mu1 (expected mean)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "means_2s") {
        req(input$mu1_means2s, input$mu2_means2s, input$sd_2s, input$m, input$method,
            pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_multiplicity_means_2s,
          args = list(mu1 = input$mu1_means2s, mu2 = input$mu2_means2s, sd = input$sd_2s, m = input$m,
                       method = input$method, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
                       alternative = input$alternative),
          effect = list(param = "mu2", values = curve_range_around(input$mu1_means2s, 3 * input$sd_2s),
                        label = "mu2 (group 2 mean)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "fdr_means_2s") {
        dv <- effect_d_value(input, "d_fdr")
        req(dv, pct_value(input, "pi1_fdr"), pct_value(input, "fdr_level"), input$m, pct_value(input, "power"))
        list(
          calc_fn = calc_multiplicity_fdr_means,
          args = list(d = dv, m = input$m, pi1 = pct_value(input, "pi1_fdr"),
                       fdr_level = pct_value(input, "fdr_level"), power = pct_value(input, "power")),
          effect = list(param = "d", values = curve_range_multiplicative(dv), label = "Cohen's d"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "fdr_microarray") {
        req(input$delta_fdrma, input$sigma_fdrma, pct_value(input, "pi0_fdrma"), pct_value(input, "fdr_level_fdrma"),
            input$max_n_fdrma, input$side_fdrma, pct_value(input, "power_fdrma"))
        list(
          calc_fn = calc_fdr_microarray_two_sample,
          args = list(delta = input$delta_fdrma, sigma = input$sigma_fdrma,
                       fdr_level = pct_value(input, "fdr_level_fdrma"), power = pct_value(input, "power_fdrma"),
                       pi0 = pct_value(input, "pi0_fdrma"), max_n = as.integer(input$max_n_fdrma),
                       side = input$side_fdrma),
          effect = list(param = "delta", values = curve_range_multiplicative(abs(input$delta_fdrma)),
                        label = "delta (difference in mean expression)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "dunnett") {
        dv <- effect_d_value(input, "d_dunnett")
        req(dv, input$k_dunnett, pct_value(input, "alpha"), pct_value(input, "power"))
        list(
          calc_fn = calc_multiplicity_dunnett,
          args = list(d = dv, k = as.integer(input$k_dunnett),
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
          effect = list(param = "d", values = curve_range_multiplicative(dv, n = 8),
                        label = "Cohen's d"),
          power = list(param = "power", values = curve_range_power(n = 8)),
          gated = list(note = "Each point needs a multivariate-t quantile search (~1.4 s), so these 16 points take about 20-25 seconds.")
        )
      } else if (input$design == "dunnett_prop") {
        a <- dunnett_prop_args()
        gaps <- abs(a$p_active - a$p_control)
        d1 <- min(gaps[gaps > 1e-9])
        most <- min(ifelse(a$p_active > a$p_control, 1 - a$p_control, a$p_control)[gaps > 1e-9] / gaps[gaps > 1e-9])
        vals <- curve_range_multiplicative(d1)
        list(
          calc_fn = function(d, ...) {
            b <- a
            b$p_active <- a$p_control + (a$p_active - a$p_control) * d / d1
            b$power <- list(...)$power
            do.call(calc_multiplicity_dunnett_prop, b)
          },
          args = list(d = d1, power = a$power),
          effect = list(param = "d", values = vals[vals < 0.99 * most * d1],
                        label = "Smallest difference from control, as a fraction (the others scaled with it)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "holm") {
        a <- holm_args()
        holm_curve <- function(d, rho, m, alpha, power, target, procedure) {
          calc_multiplicity_holm(d = d, m = m, rho = rho, alpha = alpha, power = power, target = target, nsim = 2000,
                                 procedure = procedure)
        }
        d1 <- min(a$d)
        list(
          calc_fn = function(d, ...) holm_curve(d = a$d * d / d1, ...),
          args = list(d = d1, rho = a$rho, m = a$m, alpha = a$alpha, power = a$power, target = a$target, procedure = a$procedure),
          effect = list(param = "d", values = curve_range_multiplicative(d1, n = 8),
                        label = "Smallest Cohen's d (the others scaled with it)"),
          power = list(param = "power", values = curve_range_power(n = 8)),
          gated = list(note = "Each point is a simulation (2,000 trials per n), so these 16 points take about 20-30 seconds.")
        )
      } else {
        NULL
      }
    }, input = input)
  })
}
