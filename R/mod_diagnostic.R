# Diagnostic Accuracy module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same module contract as mod_proportion.R / mod_means.R (docs/
# SDD.md #8): a `design` radioButtons()/conditionalPanel() switch across the
# four designs in Akoglu (2022) -- see R/calc_diagnostic.R and
# R/content_diagnostic.R for the formulas and citations.

diagnostic_meta <- list(
  id = "diagnostic",
  nav_title = "Diagnostic Accuracy"
)

mod_diagnostic_ui <- function(id) {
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
          "Sensitivity & specificity - precision-based (no reference value)" = "precision",
          "Sensitivity & specificity vs. known/reference value (hypothesis test)" = "vs_reference",
          "Two independent (unpaired) diagnostic tests" = "two_indep",
          "Two paired diagnostic tests (same subjects)" = "two_paired",
          "Predictive values (PPV/NPV), precision-based" = "ppv_npv",
          "Likelihood ratios (LR+/LR-), precision-based" = "likelihood_ratio",
          "Diagnostic odds ratio (DOR)" = "odds_ratio"
        ),
        selected = "precision"
      ),
      conditionalPanel(
        condition = design_is("precision"),
        pct_input(ns("sens"), with_tip("Expected sensitivity (Sn)", "sensitivity"), 0.90, min = 0, max = 1, step = 0.01),
        pct_input(ns("spec"), with_tip("Expected specificity (Sp)", "specificity"), 0.85, min = 0, max = 1, step = 0.01),
        pct_input(ns("prevalence"), with_tip("Expected prevalence of the target condition (P)", "prevalence"), 0.10, min = 0, max = 1, step = 0.01),
        precision_type_input(ns("error_precision"),
                             absolute = "Absolute (+/- percentage points; for example 5 = +/- 5 points)",
                             relative = "Relative (+/- a percentage of the sensitivity / specificity)"),
        pct_input(ns("prec_sens"), "Desired precision for sensitivity (W_Sn)", 0.05, min = 0.001, max = 0.5, step = 0.01, points = "switch"),
        pct_input(ns("prec_spec"), "Desired precision for specificity (W_Sp)", 0.05, min = 0.001, max = 0.5, step = 0.01, points = "switch"),
        conf_choice_input(ns, "conf_level", label = "Confidence level", value = 0.95),
        nonresponse_input(ns("nonresponse_precision"),
                          "Expected non-response / loss (no reference-standard result)"),
        uiOutput(ns("precision_equiv")),
        precision_guidance_ui("diagnostic")
      ),
      conditionalPanel(
        condition = design_is("vs_reference"),
        pct_input(ns("sens0"), "Sn0 (reference/null sensitivity)", 0.90, min = 0, max = 1, step = 0.01),
        pct_input(ns("sens1"), "Sn1 (expected sensitivity of new test)", 0.95, min = 0, max = 1, step = 0.01),
        pct_input(ns("spec0"), "Sp0 (reference/null specificity)", 0.80, min = 0, max = 1, step = 0.01),
        pct_input(ns("spec1"), "Sp1 (expected specificity of new test)", 0.85, min = 0, max = 1, step = 0.01),
        pct_input(ns("prevalence_ref"), with_tip("Expected prevalence of the target condition (P)", "prevalence"), 0.40, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("two_indep"),
        pct_input(ns("p1_indep"), "P1 (test 1's expected Sn or Sp)", 0.80, min = 0, max = 1, step = 0.01),
        pct_input(ns("p2_indep"), "P2 (test 2's expected Sn or Sp)", 0.70, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("two_paired"),
        pct_input(ns("p1_paired"), "P1 (test 1's expected Sn or Sp)", 0.80, min = 0, max = 1, step = 0.01),
        pct_input(ns("p2_paired"), "P2 (test 2's expected Sn or Sp)", 0.70, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("ppv_npv"),
        pct_input(ns("sens_ppv"), with_tip("Expected sensitivity (Sn)", "sensitivity"), 0.90, min = 0, max = 1, step = 0.01),
        pct_input(ns("spec_ppv"), with_tip("Expected specificity (Sp)", "specificity"), 0.85, min = 0, max = 1, step = 0.01),
        pct_input(ns("prevalence_ppv"), with_tip("Expected prevalence of the target condition (P)", "prevalence"), 0.20, min = 0, max = 1, step = 0.01),
        pct_input(ns("prec_ppv"), "Desired precision for PPV (W_PPV)", 0.05, min = 0.001, max = 0.5, step = 0.01, points = TRUE),
        pct_input(ns("prec_npv"), "Desired precision for NPV (W_NPV)", 0.05, min = 0.001, max = 0.5, step = 0.01, points = TRUE),
        conf_choice_input(ns, "conf_level_ppv", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("likelihood_ratio"),
        pct_input(ns("sens_lr"), with_tip("Expected sensitivity (Sn)", "sensitivity"), 0.80, min = 0, max = 1, step = 0.01),
        pct_input(ns("spec_lr"), with_tip("Expected specificity (Sp)", "specificity"), 0.73, min = 0, max = 1, step = 0.01),
        pct_input(ns("prevalence_lr"), with_tip("Expected prevalence of the target condition (P)", "prevalence"), 0.50, min = 0, max = 1, step = 0.01),
        selectInput(ns("lr_type"), "Likelihood ratio type",
                    choices = c("Positive (LR+)" = "positive", "Negative (LR-)" = "negative")),
        numericInput(ns("conf_width_lr"), "Desired CI width for the LR", value = 2.2, min = 0.01, step = 0.1),
        conf_choice_input(ns, "conf_level_lr", label = "Confidence level", value = 0.95)
      ),
      conditionalPanel(
        condition = design_is("odds_ratio"),
        pct_input(ns("sens_dor"), with_tip("Expected sensitivity (Sn)", "sensitivity"), 0.80, min = 0, max = 1, step = 0.01),
        pct_input(ns("spec_dor"), with_tip("Expected specificity (Sp)", "specificity"), 0.70, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("vs_reference", "two_indep", "two_paired", "odds_ratio"),
        pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      advanced_options_ui(
        ns, condition = design_is("vs_reference", "two_indep", "two_paired", "odds_ratio"),
        selectInput(
          ns("alternative"), "Alternative hypothesis",
          choices = c("Two-sided" = "two.sided", "Less" = "less", "Greater" = "greater")
        )
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      div(class = "text-muted mb-3",
          strong("No gold standard available? "),
          "All four designs below assume a reference/gold-standard test",
          "exists (even if the true disease status is only established",
          "later, e.g. by surgery or follow-up). If there is no reference",
          "standard at all -- you only have two raters or methods being",
          "compared to each other -- see the ",
          strong("Agreement / Reliability"), " tab instead (Cohen's kappa",
          "for categorical ratings, or ICC for continuous measurements)."),
      h4(diagnostic_content$precision$title),
      render_formula_block(diagnostic_content$precision$formula_latex),
      shiny::markdown(diagnostic_content$precision$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$precision$worked_example),
      hr(),
      h4(diagnostic_content$vs_reference$title),
      render_formula_block(diagnostic_content$vs_reference$formula_latex),
      shiny::markdown(diagnostic_content$vs_reference$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$vs_reference$worked_example),
      hr(),
      h4(diagnostic_content$two_indep$title),
      render_formula_block(diagnostic_content$two_indep$formula_latex),
      shiny::markdown(diagnostic_content$two_indep$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$two_indep$worked_example),
      hr(),
      h4(diagnostic_content$two_paired$title),
      render_formula_block(diagnostic_content$two_paired$formula_latex),
      shiny::markdown(diagnostic_content$two_paired$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$two_paired$worked_example),
      hr(),
      h4(diagnostic_content$ppv_npv$title),
      render_formula_block(diagnostic_content$ppv_npv$formula_latex),
      shiny::markdown(diagnostic_content$ppv_npv$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$ppv_npv$worked_example),
      hr(),
      h4(diagnostic_content$likelihood_ratio$title),
      render_formula_block(diagnostic_content$likelihood_ratio$formula_latex),
      shiny::markdown(diagnostic_content$likelihood_ratio$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$likelihood_ratio$worked_example),
      hr(),
      h4(diagnostic_content$odds_ratio$title),
      render_formula_block(diagnostic_content$odds_ratio$formula_latex),
      shiny::markdown(diagnostic_content$odds_ratio$explanation),
      h5("Worked example"),
      shiny::markdown(diagnostic_content$odds_ratio$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(diagnostic_content$precision$title),
      p(strong("Citation: "), diagnostic_content$precision$citation),
      p(strong("Implemented via: "), code(diagnostic_content$precision$backend)),
      hr(),
      h4(diagnostic_content$vs_reference$title),
      p(strong("Citation: "), diagnostic_content$vs_reference$citation),
      p(strong("Implemented via: "), code(diagnostic_content$vs_reference$backend)),
      hr(),
      h4(diagnostic_content$two_indep$title),
      p(strong("Citation: "), diagnostic_content$two_indep$citation),
      p(strong("Implemented via: "), code(diagnostic_content$two_indep$backend)),
      hr(),
      h4(diagnostic_content$two_paired$title),
      p(strong("Citation: "), diagnostic_content$two_paired$citation),
      p(strong("Implemented via: "), code(diagnostic_content$two_paired$backend)),
      hr(),
      h4(diagnostic_content$ppv_npv$title),
      p(strong("Citation: "), diagnostic_content$ppv_npv$citation),
      p(strong("Implemented via: "), code(diagnostic_content$ppv_npv$backend)),
      hr(),
      h4(diagnostic_content$likelihood_ratio$title),
      p(strong("Citation: "), diagnostic_content$likelihood_ratio$citation),
      p(strong("Implemented via: "), code(diagnostic_content$likelihood_ratio$backend)),
      hr(),
      h4(diagnostic_content$odds_ratio$title),
      p(strong("Citation: "), diagnostic_content$odds_ratio$citation),
      p(strong("Implemented via: "), code(diagnostic_content$odds_ratio$backend)),
      verification_ui("diagnostic")
    )
  )
}

mod_diagnostic_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    dx_error <- reactive(if (identical(input$error_precision, "relative")) "relative" else "absolute")
    output$precision_equiv <- renderUI({
      a <- precision_equivalents_text(pct_value(input, "sens"), pct_value(input, "prec_sens"), dx_error(), conf_choice_value(input, "conf_level"), "proportion", "sensitivity")
      b <- precision_equivalents_text(pct_value(input, "spec"), pct_value(input, "prec_spec"), dx_error(), conf_choice_value(input, "conf_level"), "proportion", "specificity")
      tagList(precision_equivalents_ui(a), precision_equivalents_ui(b))
    })

    result <- reactive({
      req(input$design)

      if (input$design == "precision") {
        req(pct_value(input, "sens"), pct_value(input, "spec"), pct_value(input, "prevalence"), pct_value(input, "prec_sens"),
            pct_value(input, "prec_spec"), conf_choice_value(input, "conf_level"))
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_accuracy(
            sens = pct_value(input, "sens"), spec = pct_value(input, "spec"), prevalence = pct_value(input, "prevalence"),
            prec_sens = pct_value(input, "prec_sens"), prec_spec = pct_value(input, "prec_spec"),
            conf_level = conf_choice_value(input, "conf_level"), error = dx_error(),
            nonresponse = .nonresponse_pct(input, "nonresponse_precision")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "vs_reference") {
        req(pct_value(input, "sens0"), pct_value(input, "sens1"), pct_value(input, "spec0"), pct_value(input, "spec1"),
            pct_value(input, "prevalence_ref"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_vs_reference(
            sens0 = pct_value(input, "sens0"), sens1 = pct_value(input, "sens1"),
            spec0 = pct_value(input, "spec0"), spec1 = pct_value(input, "spec1"),
            prevalence = pct_value(input, "prevalence_ref"),
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "two_indep") {
        req(pct_value(input, "p1_indep"), pct_value(input, "p2_indep"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_two_indep(
            p1 = pct_value(input, "p1_indep"), p2 = pct_value(input, "p2_indep"),
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "two_paired") {
        req(pct_value(input, "p1_paired"), pct_value(input, "p2_paired"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_two_paired(
            p1 = pct_value(input, "p1_paired"), p2 = pct_value(input, "p2_paired"),
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "ppv_npv") {
        req(pct_value(input, "sens_ppv"), pct_value(input, "spec_ppv"), pct_value(input, "prevalence_ppv"),
            pct_value(input, "prec_ppv"), pct_value(input, "prec_npv"), conf_choice_value(input, "conf_level_ppv"))
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_ppv_npv(
            sens = pct_value(input, "sens_ppv"), spec = pct_value(input, "spec_ppv"), prevalence = pct_value(input, "prevalence_ppv"),
            prec_ppv = pct_value(input, "prec_ppv"), prec_npv = pct_value(input, "prec_npv"), conf_level = conf_choice_value(input, "conf_level_ppv")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "likelihood_ratio") {
        req(pct_value(input, "sens_lr"), pct_value(input, "spec_lr"), pct_value(input, "prevalence_lr"), input$lr_type,
            input$conf_width_lr, conf_choice_value(input, "conf_level_lr"))
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_likelihood_ratio(
            sens = pct_value(input, "sens_lr"), spec = pct_value(input, "spec_lr"), prevalence = pct_value(input, "prevalence_lr"),
            type = input$lr_type, conf_width = input$conf_width_lr, conf_level = conf_choice_value(input, "conf_level_lr")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(pct_value(input, "sens_dor"), pct_value(input, "spec_dor"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        tryCatch(
          list(ok = TRUE, value = calc_diagnostic_odds_ratio(
            sens = pct_value(input, "sens_dor"), spec = pct_value(input, "spec_dor"),
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative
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
      if (input$design %in% c("precision", "vs_reference")) {
        tagList(
          p(strong("Required total sample size: "), v$n,
            sprintf(" (%s binds)", v$binding)),
          p(sprintf("Sensitivity requires n = %d; specificity requires n = %d", v$n_sens, v$n_spec)),
          p(sprintf("At this prevalence, that is about %d diseased and about %d non-diseased subjects",
                    v$n_diseased, v$n_healthy)),
          if (input$design == "precision") {
            tagList(
              nonresponse_result_ui(v$n_enrolled, v$n, v$inputs$nonresponse),
              p(sprintf("Precision (%s): sensitivity +/- %s, specificity +/- %s on the 0-1 scale.", v$inputs$error,
                        .prec_fmt(v$prec_sens_absolute), .prec_fmt(v$prec_spec_absolute))),
              precision_notes_ui(v$precision_notes)
            )
          }
        )
      } else if (input$design == "two_indep") {
        tagList(
          p(strong("Required sample size per test/pathway: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total)
        )
      } else if (input$design == "two_paired") {
        tagList(
          p(strong("Sample size range: "), sprintf("%d (Psi_min) to %d (Psi_max)", v$n_min, v$n_max)),
          p(sprintf("Psi_min = %.4f, Psi_max = %.4f", v$psi_min, v$psi_max)),
          p("Choose based on how correlated you expect the two tests' results to be; ",
            "the upper bound is the conservative default.")
        )
      } else if (input$design == "ppv_npv") {
        tagList(
          p(strong("Required total sample size: "), v$n,
            sprintf(" (%s binds)", v$binding)),
          p(sprintf("PPV requires n = %d; NPV requires n = %d", v$n_ppv, v$n_npv)),
          p(sprintf("PPV = %.4f, NPV = %.4f at these inputs", v$ppv, v$npv))
        )
      } else if (input$design == "likelihood_ratio") {
        tagList(
          p(strong("Required total sample size: "), v$n),
          p(sprintf("Diseased: %d, Non-diseased: %d", v$n_diseased, v$n_healthy)),
          p(sprintf("LR = %.4f, expected CI [%.4f, %.4f]", v$lr, v$lwr, v$upr))
        )
      } else {
        tagList(
          p(strong("Required sample size, diseased group: "), v$n_diseased),
          p(strong("Required sample size, non-diseased group: "), v$n_healthy),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Diagnostic odds ratio (DOR) = %.4f", v$dor))
        )
      }
    })

    render_export_handlers(output, result, function() diagnostic_content[[input$design]], card = TRUE)

    # Power curves (ROADMAP P1 item 10): wired for the four designs with a
    # power argument and one clear scalar effect to vary.
    # "precision"/"ppv_npv"/"likelihood_ratio" are precision-based (no
    # power argument) and are left out, same as items 8/9's own
    # not-a-hypothesis-test exclusions.
    render_power_curves(output, function() {
      if (input$design == "vs_reference") {
        req(pct_value(input, "sens0"), pct_value(input, "sens1"), pct_value(input, "spec0"), pct_value(input, "spec1"),
            pct_value(input, "prevalence_ref"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_diagnostic_vs_reference,
          args = list(sens0 = pct_value(input, "sens0"), sens1 = pct_value(input, "sens1"), spec0 = pct_value(input, "spec0"),
                       spec1 = pct_value(input, "spec1"), prevalence = pct_value(input, "prevalence_ref"),
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "sens1", values = curve_range_proportion(), label = "sens1 (expected sensitivity of new test)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "two_indep") {
        req(pct_value(input, "p1_indep"), pct_value(input, "p2_indep"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_diagnostic_two_indep,
          args = list(p1 = pct_value(input, "p1_indep"), p2 = pct_value(input, "p2_indep"), alpha = pct_value(input, "alpha"),
                       power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "p2", values = curve_range_proportion(), label = "P2 (test 2's expected Sn or Sp)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "two_paired") {
        req(pct_value(input, "p1_paired"), pct_value(input, "p2_paired"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_diagnostic_two_paired,
          args = list(p1 = pct_value(input, "p1_paired"), p2 = pct_value(input, "p2_paired"), alpha = pct_value(input, "alpha"),
                       power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "p2", values = curve_range_proportion(), label = "P2 (test 2's expected Sn or Sp)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "odds_ratio") {
        req(pct_value(input, "sens_dor"), pct_value(input, "spec_dor"), pct_value(input, "alpha"), pct_value(input, "power"), input$alternative)
        list(
          calc_fn = calc_diagnostic_odds_ratio,
          args = list(sens = pct_value(input, "sens_dor"), spec = pct_value(input, "spec_dor"), alpha = pct_value(input, "alpha"),
                       power = pct_value(input, "power"), alternative = input$alternative),
          effect = list(param = "sens", values = curve_range_proportion(), label = "sens (expected sensitivity)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "precision") {
        req(pct_value(input, "sens"), pct_value(input, "spec"), pct_value(input, "prevalence"), pct_value(input, "prec_sens"), pct_value(input, "prec_spec"), conf_choice_value(input, "conf_level"))
        acc_by_scale <- function(sens, spec, prevalence, scale, prec_sens, prec_spec, conf_level, error) {
          calc_diagnostic_accuracy(sens = sens, spec = spec, prevalence = prevalence,
                                   prec_sens = prec_sens * scale, prec_spec = prec_spec * scale,
                                   conf_level = conf_level, error = error)
        }
        list(
          calc_fn = acc_by_scale,
          args = list(sens = pct_value(input, "sens"), spec = pct_value(input, "spec"), prevalence = pct_value(input, "prevalence"), scale = 1,
                       prec_sens = pct_value(input, "prec_sens"), prec_spec = pct_value(input, "prec_spec"), conf_level = conf_choice_value(input, "conf_level"),
                       error = dx_error()),
          effect = list(param = "prevalence", values = curve_range_proportion(),
                      label = "Expected prevalence",
                      title = "Required n vs. expected prevalence"),
          power = list(param = "scale", values = curve_range_multiplicative(1, 0.3, 3),
                      label = "Multiplier on both precision targets (1 = as entered; larger = looser)",
                      title = "Required n vs. precision (both targets scaled)")
        )
      } else if (input$design == "ppv_npv") {
        req(pct_value(input, "sens_ppv"), pct_value(input, "spec_ppv"), pct_value(input, "prevalence_ppv"), pct_value(input, "prec_ppv"), pct_value(input, "prec_npv"), conf_choice_value(input, "conf_level_ppv"))
        ppv_by_scale <- function(sens, spec, prevalence, scale, prec_ppv, prec_npv, conf_level) {
          calc_diagnostic_ppv_npv(sens = sens, spec = spec, prevalence = prevalence,
                                  prec_ppv = prec_ppv * scale, prec_npv = prec_npv * scale, conf_level = conf_level)
        }
        list(
          calc_fn = ppv_by_scale,
          args = list(sens = pct_value(input, "sens_ppv"), spec = pct_value(input, "spec_ppv"), prevalence = pct_value(input, "prevalence_ppv"), scale = 1,
                       prec_ppv = pct_value(input, "prec_ppv"), prec_npv = pct_value(input, "prec_npv"), conf_level = conf_choice_value(input, "conf_level_ppv")),
          effect = list(param = "prevalence", values = curve_range_proportion(),
                      label = "Expected prevalence",
                      title = "Required n vs. expected prevalence"),
          power = list(param = "scale", values = curve_range_multiplicative(1, 0.3, 3),
                      label = "Multiplier on both precision targets (1 = as entered; larger = looser)",
                      title = "Required n vs. precision (both targets scaled)")
        )
      } else if (input$design == "likelihood_ratio") {
        req(pct_value(input, "sens_lr"), pct_value(input, "spec_lr"), pct_value(input, "prevalence_lr"), input$lr_type, input$conf_width_lr, conf_choice_value(input, "conf_level_lr"))
        list(
          calc_fn = calc_diagnostic_likelihood_ratio,
          args = list(sens = pct_value(input, "sens_lr"), spec = pct_value(input, "spec_lr"), prevalence = pct_value(input, "prevalence_lr"),
                       type = input$lr_type, conf_width = input$conf_width_lr, conf_level = conf_choice_value(input, "conf_level_lr")),
          effect = list(param = "prevalence", values = curve_range_proportion(),
                      label = "Expected prevalence",
                      title = "Required n vs. expected prevalence"),
          power = list(param = "conf_width", values = curve_range_multiplicative(input$conf_width_lr, 0.3, 3),
                      label = "Desired CI width for the LR",
                      title = "Required n vs. precision (CI width)")
        )
      } else {
        NULL
      }
    })
  })
}
