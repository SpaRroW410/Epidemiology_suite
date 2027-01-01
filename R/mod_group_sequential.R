# Group Sequential Design module: Calculate / Formula-Help / Reference
# sub-tabs. Follows the same design-radio pattern as mod_tost.R (docs/SDD.md
# #8) -- three outcome-type designs (continuous, binary, survival) sharing
# a common set of interim-monitoring inputs (number of looks, boundary
# shape, futility, allocation ratio, alpha/power/alternative).

group_sequential_meta <- list(
  id = "group_sequential",
  nav_title = "Group Sequential Design"
)

mod_group_sequential_ui <- function(id) {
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
        ns("design"), "Outcome type / boundary method",
        choices = c(
          "Continuous (means), power-family boundary" = "normal",
          "Binary (proportions), power-family boundary" = "binary",
          "Time-to-event (survival), power-family boundary" = "survival",
          "Continuous (means), Lan-DeMets alpha spending (2 looks)" = "lan_demets_normal",
          "Lan-DeMets alpha spending, any number of looks (continuous, binary or time-to-event)" = "lan_demets_k",
          "Blinded sample-size re-estimation (internal pilot, continuous or binary outcome)" = "blinded_ssr"
        ),
        selected = "normal"
      ),
      conditionalPanel(
        condition = design_is("normal"),
        numericInput(ns("delta_normal"), "Assumed difference in means (delta)", value = 0.25),
        numericInput(ns("sd_normal"), "Common standard deviation (SD)", value = 1, min = 0.0001)
      ),
      conditionalPanel(
        condition = design_is("binary"),
        pct_input(ns("pC_binary"), "pC (control-arm event/response probability)", 0.30, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("pE_binary"), "pE (experimental-arm event/response probability)", 0.50, min = 0.001, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("survival"),
        numericInput(ns("hr_survival"), "Assumed hazard ratio (experimental vs. control)",
                     value = 0.5, min = 0.001, step = 0.01),
        es_link_ui(ns, "hr_survival")
      ),
      conditionalPanel(
        condition = design_is("lan_demets_normal"),
        numericInput(ns("delta_ld"), "Assumed difference in means (delta)", value = 0.5),
        numericInput(ns("sd_ld"), "Common standard deviation (SD)", value = 1, min = 0.0001),
        sliderInput(ns("timing_ld"), "Interim look timing (information fraction)",
                    value = 0.5, min = 0.05, max = 0.95, step = 0.05),
        radioButtons(ns("spending_ld"), "Spending function",
                     choices = c("O'Brien-Fleming-type" = "OF", "Pocock-type" = "Pocock"),
                     selected = "OF")
      ),
      conditionalPanel(
        condition = design_is("lan_demets_k"),
        radioButtons(ns("outcome_k"), "Outcome", inline = TRUE,
                     choices = c("Continuous" = "continuous", "Binary" = "binary", "Time-to-event" = "survival"), selected = "continuous"),
        conditionalPanel(condition = sprintf("input['%s'] == 'continuous'", ns("outcome_k")),
          numericInput(ns("delta_k"), "Assumed difference in means (delta)", value = 0.5),
          numericInput(ns("sd_k"), "Common standard deviation (SD)", value = 1, min = 0.0001)),
        conditionalPanel(condition = sprintf("input['%s'] == 'binary'", ns("outcome_k")),
          pct_input(ns("pC_k"), "pC (control-arm probability)", 0.30, min = 0.001, max = 0.999, step = 0.01),
          pct_input(ns("pE_k"), "pE (experimental-arm probability)", 0.45, min = 0.001, max = 0.999, step = 0.01)),
        conditionalPanel(condition = sprintf("input['%s'] == 'survival'", ns("outcome_k")),
          numericInput(ns("hr_k"), "Assumed hazard ratio (experimental vs. control)", value = 0.7, min = 0.001, step = 0.01)),
        textInput(ns("timing_k"), "Interim analyses (information fractions, separated by commas; the final one is at 1)",
                  value = "0.33, 0.67"),
        radioButtons(ns("spending_k"), "Spending function",
                     choices = c("O'Brien-Fleming-type" = "OF", "Pocock-type" = "Pocock"), selected = "OF"),
        radioButtons(ns("futility_k"), "Futility boundary (non-binding, from spending beta)",
                     choices = c("None" = "none", "O'Brien-Fleming-type" = "OF", "Pocock-type" = "Pocock"), selected = "none")
      ),
      conditionalPanel(
        condition = design_is("blinded_ssr"),
        radioButtons(ns("outcome_bssr"), "Outcome", inline = TRUE,
                     choices = c("Continuous (t test)" = "continuous", "Binary (chi-square test)" = "binary"), selected = "continuous"),
        conditionalPanel(condition = sprintf("input['%s'] == 'continuous'", ns("outcome_bssr")),
          numericInput(ns("delta_bssr"), "Difference in means the trial is powered for (delta)", value = 5),
          numericInput(ns("margin_bssr"), "Non-inferiority margin (0 = superiority trial)", value = 0, min = 0),
          numericInput(ns("sd_plan_bssr"), "Planning SD (assumed now)", value = 10, min = 0.0001),
          numericInput(ns("sigma_true_bssr"), "True SD to evaluate the procedure under (scenario)", value = 12, min = 0.0001)),
        conditionalPanel(condition = sprintf("input['%s'] == 'binary'", ns("outcome_bssr")),
          pct_input(ns("pC_bssr"), "pC (planned control-arm proportion)", 0.30, min = 0.001, max = 0.999, step = 0.01),
          pct_input(ns("pE_bssr"), "pE (planned experimental-arm proportion)", 0.50, min = 0.001, max = 0.999, step = 0.01),
          pct_input(ns("p_true_bssr"), "True overall proportion to evaluate the procedure under (scenario)", 0.50,
                    min = 0.001, max = 0.999, step = 0.01)),
        numericInput(ns("n1_bssr"), "Internal pilot: patients at the blinded review (n1, both arms)", value = 60, min = 4, step = 1),
        numericInput(ns("n_max_bssr"), "Maximum total sample size (0 = no cap)", value = 0, min = 0, step = 1),
        p(class = "text-muted", "The final test is one-sided at alpha / 2 (2.5% for the default alpha of 5%).")
      ),
      hr(),
      conditionalPanel(
        condition = paste0("!(", design_is("lan_demets_normal"), " || ", design_is("lan_demets_k"), " || ", design_is("blinded_ssr"), ")"),
        selectInput(ns("n_looks"), "Number of planned analyses (including the final one)",
                    choices = 1:6, selected = 4),
        sliderInput(ns("boundary_shape"), "Boundary shape (0 = Pocock, 0.5 = O'Brien-Fleming)",
                    value = 0.5, min = 0, max = 0.5, step = 0.05),
        checkboxInput(ns("futility"), "Include a (non-binding) futility boundary", value = TRUE),
        advanced_options_ui(ns, id = "adv_gs",
          selectInput(ns("alternative"), "Alternative hypothesis",
                      choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided")))
      ),
      numericInput(ns("r"), with_tip("Allocation ratio, experimental:control (r)", "allocation_ratio"), value = 1, min = 0.01, step = 0.1),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      # the interim analysis (conditional power / re-estimation) follows the design's inputs (phase 5: the result card is beside them)
      conditionalPanel(
        condition = design_is("lan_demets_normal"),
        hr(),
        checkboxInput(ns("has_interim"), "I have an observed interim result -- compute conditional power / SSR", value = FALSE),
        conditionalPanel(
          condition = sprintf("input['%s']", ns("has_interim")),
          numericInput(ns("z1_interim"), "Observed interim Z-statistic", value = 1.5, step = 0.1),
          pct_input(ns("target_cp"), "Target conditional power for re-estimation", 0.9, min = 0.5, max = 0.999, step = 0.01),
          numericInput(ns("maxinc"), "Maximum fold-increase in sample size allowed", value = 3, min = 1.1, step = 0.5),
          h5("Interim result"),
          uiOutput(ns("interim_result"))
        )
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(group_sequential_content$normal$title),
      render_formula_block(group_sequential_content$normal$formula_latex),
      shiny::markdown(group_sequential_content$normal$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$normal$worked_example),
      hr(),
      h4(group_sequential_content$binary$title),
      render_formula_block(group_sequential_content$binary$formula_latex),
      shiny::markdown(group_sequential_content$binary$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$binary$worked_example),
      hr(),
      h4(group_sequential_content$survival$title),
      render_formula_block(group_sequential_content$survival$formula_latex),
      shiny::markdown(group_sequential_content$survival$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$survival$worked_example),
      hr(),
      h4(group_sequential_content$lan_demets_normal$title),
      render_formula_block(group_sequential_content$lan_demets_normal$formula_latex),
      shiny::markdown(group_sequential_content$lan_demets_normal$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$lan_demets_normal$worked_example),
      hr(),
      h4(group_sequential_content$lan_demets_k$title),
      render_formula_block(group_sequential_content$lan_demets_k$formula_latex),
      shiny::markdown(group_sequential_content$lan_demets_k$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$lan_demets_k$worked_example),
      hr(),
      h4(group_sequential_content$blinded_ssr$title),
      render_formula_block(group_sequential_content$blinded_ssr$formula_latex),
      shiny::markdown(group_sequential_content$blinded_ssr$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$blinded_ssr$worked_example),
      hr(),
      h4(group_sequential_content$conditional_power_ssr$title),
      render_formula_block(group_sequential_content$conditional_power_ssr$formula_latex),
      shiny::markdown(group_sequential_content$conditional_power_ssr$explanation),
      h5("Worked example"),
      shiny::markdown(group_sequential_content$conditional_power_ssr$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(group_sequential_content$normal$title),
      p(strong("Citation: "), group_sequential_content$normal$citation),
      p(strong("Implemented via: "), code(group_sequential_content$normal$backend)),
      hr(),
      h4(group_sequential_content$binary$title),
      p(strong("Citation: "), group_sequential_content$binary$citation),
      p(strong("Implemented via: "), code(group_sequential_content$binary$backend)),
      hr(),
      h4(group_sequential_content$survival$title),
      p(strong("Citation: "), group_sequential_content$survival$citation),
      p(strong("Implemented via: "), code(group_sequential_content$survival$backend)),
      hr(),
      h4(group_sequential_content$lan_demets_normal$title),
      p(strong("Citation: "), group_sequential_content$lan_demets_normal$citation),
      p(strong("Implemented via: "), code(group_sequential_content$lan_demets_normal$backend)),
      hr(),
      h4(group_sequential_content$lan_demets_k$title),
      p(strong("Citation: "), group_sequential_content$lan_demets_k$citation),
      p(strong("Implemented via: "), code(group_sequential_content$lan_demets_k$backend)),
      hr(),
      h4(group_sequential_content$blinded_ssr$title),
      p(strong("Citation: "), group_sequential_content$blinded_ssr$citation),
      p(strong("Implemented via: "), code(group_sequential_content$blinded_ssr$backend)),
      hr(),
      h4(group_sequential_content$conditional_power_ssr$title),
      p(strong("Citation: "), group_sequential_content$conditional_power_ssr$citation),
      p(strong("Implemented via: "), code(group_sequential_content$conditional_power_ssr$backend)),
      verification_ui("group_sequential")
    )
  )
}

mod_group_sequential_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    es_links_server(input, session)
    result <- reactive({
      req(input$design, input$r, pct_value(input, "alpha"), pct_value(input, "power"))

      if (input$design == "blinded_ssr") {
        req(input$n1_bssr)
        n_max <- input$n_max_bssr
        n_max <- if (is.null(n_max) || is.na(n_max) || n_max <= 0) Inf else n_max
        if (identical(input$outcome_bssr, "binary")) {
          req(pct_value(input, "pC_bssr"), pct_value(input, "pE_bssr"), pct_value(input, "p_true_bssr"))
          return(tryCatch(
            list(ok = TRUE, value = calc_blinded_ssr_binary(
              pC = pct_value(input, "pC_bssr"), pE = pct_value(input, "pE_bssr"), n1 = input$n1_bssr,
              p_true = pct_value(input, "p_true_bssr"), alpha = pct_value(input, "alpha") / 2, power = pct_value(input, "power"),
              r = input$r, n_max = n_max
            )),
            error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
          ))
        }
        req(input$delta_bssr, input$sd_plan_bssr, input$sigma_true_bssr)
        margin <- input$margin_bssr
        margin <- if (is.null(margin) || is.na(margin)) 0 else margin
        return(tryCatch(
          list(ok = TRUE, value = calc_blinded_ssr(
            delta = input$delta_bssr, sd_plan = input$sd_plan_bssr, sigma_true = input$sigma_true_bssr, n1 = input$n1_bssr,
            alpha = pct_value(input, "alpha") / 2, power = pct_value(input, "power"), r = input$r, n_max = n_max,
            margin = margin
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        ))
      }
      if (input$design == "lan_demets_k") {
        req(input$outcome_k, input$timing_k, input$spending_k)
        tm <- suppressWarnings(as.numeric(strsplit(input$timing_k, "[,; ]+")[[1]]))
        tm <- tm[!is.na(tm)]
        return(tryCatch(
          list(ok = TRUE, value = calc_lan_demets_k(
            outcome = input$outcome_k, timing = tm, spending = input$spending_k,
            delta = input$delta_k, sd = input$sd_k, pC = pct_value(input, "pC_k"), pE = pct_value(input, "pE_k"), haz_ratio = input$hr_k,
            r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            futility = if (is.null(input$futility_k)) "none" else input$futility_k
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        ))
      }
      if (input$design == "lan_demets_normal") {
        req(input$delta_ld, input$sd_ld, input$timing_ld, input$spending_ld)
        return(tryCatch(
          list(ok = TRUE, value = calc_lan_demets_normal(
            delta = input$delta_ld, sd = input$sd_ld, timing = input$timing_ld,
            r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            spending = input$spending_ld
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        ))
      }

      req(input$n_looks, input$boundary_shape, input$alternative)
      n_looks <- as.integer(input$n_looks)

      if (input$design == "normal") {
        req(input$delta_normal, input$sd_normal)
        tryCatch(
          list(ok = TRUE, value = calc_group_sequential_normal(
            delta = input$delta_normal, sd = input$sd_normal, n_looks = n_looks,
            r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            alternative = input$alternative, boundary_shape = input$boundary_shape,
            futility = input$futility
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "binary") {
        req(pct_value(input, "pC_binary"), pct_value(input, "pE_binary"))
        tryCatch(
          list(ok = TRUE, value = calc_group_sequential_binary(
            pC = pct_value(input, "pC_binary"), pE = pct_value(input, "pE_binary"), n_looks = n_looks,
            r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            alternative = input$alternative, boundary_shape = input$boundary_shape,
            futility = input$futility
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else {
        req(input$hr_survival)
        tryCatch(
          list(ok = TRUE, value = calc_group_sequential_survival(
            haz_ratio = input$hr_survival, n_looks = n_looks,
            r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            alternative = input$alternative, boundary_shape = input$boundary_shape,
            futility = input$futility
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

      if (input$design == "blinded_ssr") {
        q <- v$n_quantiles
        return(tagList(
          p(strong("Initially planned total sample size (planning SD): "), v$n_planned),
          p(strong("Expected final total sample size after the blinded review: "), sprintf("%.0f", v$n_expected)),
          p(sprintf("Final total, 5%% / 25%% / 50%% / 75%% / 95%%: %s", paste(round(q), collapse = " / "))),
          if (is.finite(v$inputs$n_max)) p(sprintf("Probability of reaching the cap of %d: %.1f%%", as.integer(v$inputs$n_max), v$p_n_max * 100)),
          p(strong("Power with the re-estimation: "), sprintf("%.1f%%", v$power_recalc * 100),
            sprintf(" (type I error rate %.2f%%, nominal %.2f%%)", v$type1_recalc * 100, v$inputs$alpha * 100)),
          if (is.null(v$inputs$p_true))
            p(sprintf("Without it: a fixed design of %d has %.1f%% power if the true SD is %s; it would have needed %d.",
                      as.integer(v$n_planned), v$power_fixed_planned * 100, format(v$inputs$sigma_true), as.integer(v$n_fixed_true)))
          else
            p(sprintf("Without it: a fixed design of %d has %.1f%% power if the true overall proportion is %s; it would have needed %d.",
                      as.integer(v$n_planned), v$power_fixed_planned * 100, .pct_fmt(v$inputs$p_true), as.integer(v$n_fixed_true))),
          if (!is.null(v$inputs$margin) && v$inputs$margin > 0)
            p(sprintf("Non-inferiority: the final test rejects 'the experimental arm is worse by %s or more'; the type I error rate is at a true difference of -%s.",
                      format(v$inputs$margin), format(v$inputs$margin))),
          if (is.null(v$inputs$p_true))
            p(class = "text-muted", sprintf("Power and type I error simulated from %s trials (simulation SE at most %.2f percentage points); the sample-size distribution is exact.",
                                            format(v$inputs$iters, big.mark = ",", scientific = FALSE), v$mc_se * 100))
          else
            p(class = "text-muted", "Power, type I error rate (at a common proportion equal to the true overall one) and the sample-size distribution are exact: every outcome of the internal pilot and of the second stage is enumerated.")
        ))
      }

      if (input$design == "lan_demets_k") {
        surv <- !is.null(v$n_events_total)
        tab <- data.frame(Look = seq_along(v$timing), `Information fraction` = round(v$timing, 3),
                          check.names = FALSE)
        tab[[if (surv) "Events by this look" else "Total sample size by this look"]] <- v$at_each_look
        tab$`Efficacy boundary (Z)` <- round(v$boundaries, 3)
        if (!is.null(v$futility_boundaries)) tab$`Futility boundary (Z)` <- round(v$futility_boundaries, 3)
        tab$`Cumulative alpha spent` <- signif(v$alpha_spent, 3)
        return(tagList(
          if (surv) p(strong("Maximum number of events: "), v$n_events_total)
          else tagList(p(strong("Maximum total sample size: "), v$n_total),
                       p(sprintf("Per arm: control = %d, experimental = %d", v$n_control, v$n_experimental))),
          tags$table(class = "table table-sm", tags$thead(tags$tr(lapply(names(tab), tags$th))),
                     tags$tbody(lapply(seq_len(nrow(tab)), function(i) tags$tr(lapply(tab[i, ], function(x) tags$td(format(x))))))),
          p(sprintf("Inflation over a single-look design: %.1f%% (fixed design: %s).", (v$inflation_factor - 1) * 100,
                    if (surv) sprintf("%.0f events", ceiling(v$n_fixed)) else sprintf("n = %.0f", ceiling(v$n_fixed)))),
          p(sprintf("Expected %s: %.0f with no effect, %.0f with the effect assumed%s.", if (surv) "events" else "total size",
                    v$expected_n_h0, v$expected_n_h1,
                    if (!is.null(v$futility_boundaries)) " (stopping for futility or efficacy)" else " (stopping for efficacy)")),
          if (surv) p(class = "text-muted", "Events, not people: convert with an accrual and follow-up assumption (Log-Rank / Survival).")
        ))
      }

      if (input$design == "lan_demets_normal") {
        return(tagList(
          p(strong("Maximum total sample size: "), v$n_total),
          p(sprintf("Per arm: control = %d, experimental = %d", v$n_control, v$n_experimental)),
          p(strong("Interim boundary (Z-scale): "), round(v$boundary_interim, 3)),
          p(strong("Final boundary (Z-scale): "), round(v$boundary_final, 3)),
          p(sprintf("Cumulative alpha spent: %.5f at the interim, %.4f at the final look",
                     v$alpha_spent[1], v$alpha_spent[2])),
          p(sprintf("Sample-size inflation vs. a single-look fixed design: %.1f%%",
                     (v$inflation_factor - 1) * 100))
        ))
      }

      boundary_rows <- tagList(
        p(strong("Information fraction: "), paste(round(v$ifrac, 3), collapse = ", ")),
        p(strong("Efficacy boundary (Z-scale): "), paste(round(v$efficacy_boundary, 3), collapse = ", "))
      )
      if (!is.null(v$futility_boundary)) {
        boundary_rows <- tagList(
          boundary_rows,
          p(strong("Futility boundary (Z-scale): "), paste(round(v$futility_boundary, 3), collapse = ", "))
        )
      }

      if (input$design == "survival") {
        tagList(
          p(strong("Maximum required number of events: "), v$n_events_total),
          boundary_rows,
          p(class = "text-muted", "Convert to enrolled subjects using a separate accrual/censoring assumption.")
        )
      } else {
        tagList(
          p(strong("Maximum total sample size: "), v$n_total),
          p(sprintf("Per arm: control = %d, experimental = %d", v$n_control, v$n_experimental)),
          boundary_rows
        )
      }
    })

    interim_result <- reactive({
      req(input$design == "lan_demets_normal", isTRUE(input$has_interim))
      res <- result()
      req(res$ok)
      req(input$z1_interim, pct_value(input, "target_cp"), input$maxinc)

      v <- res$value
      tryCatch(
        list(ok = TRUE, value = calc_ssr_normal(
          z1 = input$z1_interim, timing = v$inputs$timing, n_max = v$n_total,
          boundary_final = v$boundary_final, target_power = pct_value(input, "target_cp"),
          maxinc = input$maxinc
        )),
        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
      )
    })

    output$interim_result <- renderUI({
      res <- interim_result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      tagList(
        p(strong("Observed trend (theta): "), round(v$theta, 4)),
        p(strong("Conditional power at the originally planned sample size: "),
          sprintf("%.1f%%", v$conditional_power_at_planned_n * 100)),
        if (v$adapted) {
          tagList(
            p(class = "text-success",
              sprintf("Recommendation: increase the total sample size to %d (%d more participants beyond the interim).",
                       v$n_total_new, v$n_remaining)),
            p(class = "text-muted", "This uses a fixed-weight inverse-normal combination test at the final analysis to preserve the type-I error -- do not simply re-test the pooled data at the new size with the original test statistic.")
          )
        } else {
          p(class = "text-muted", "No sample-size adaptation recommended (the trend is non-positive, or conditional power at the planned size is already outside the adaptation window) -- keep the originally planned sample size.")
        }
      )
    })

    render_export_handlers(output, result, function() group_sequential_content[[input$design]], card = TRUE, headline_fn = function() {
      h <- .generic_headline(result())
      v <- tryCatch(result()$value, error = function(e) NULL)
      if (is.null(h) || is.null(v$n_expected)) return(h)
      # blinded re-estimation: the final size is random; lead with its mean, the planned size beside it
      list(label = "Expected final total sample size", value = sprintf("%.0f", v$n_expected),
           sub = sprintf("planned %d; 95%% of trials end at %d or fewer", as.integer(v$n_planned), as.integer(v$n_quantiles[["95%"]])))
    })

    # Power curves (ROADMAP P1 item 10): all four designs. The three
    # power-family designs measured ~140ms/call (boundary computation), so
    # they use a 12-point grid (~1.7s per curve) instead of 40; the
    # Lan-DeMets 2-look design is fast (~14ms/call) and keeps the full grid.
    render_power_curves(output, function() {
      req(input$design, input$r, pct_value(input, "alpha"), pct_value(input, "power"))
      if (input$design == "blinded_ssr") return(NULL)     # no curve: power is simulated at each point
      if (input$design == "lan_demets_k") return(NULL)    # no curve: each point is a full boundary search over several looks
      if (input$design == "lan_demets_normal") {
        req(input$delta_ld, input$sd_ld, input$timing_ld, input$spending_ld)
        return(list(
          calc_fn = calc_lan_demets_normal,
          args = list(delta = input$delta_ld, sd = input$sd_ld, timing = input$timing_ld,
                       r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
                       spending = input$spending_ld),
          effect = list(param = "delta", values = curve_range_multiplicative(abs(input$delta_ld)),
                        label = "delta (difference in means)"),
          power = list(param = "power", values = curve_range_power())
        ))
      }

      req(input$n_looks, input$boundary_shape, input$alternative)
      n_looks <- as.integer(input$n_looks)
      power_axis <- list(param = "power", values = curve_range_power(n = 12))
      if (input$design == "normal") {
        req(input$delta_normal, input$sd_normal)
        list(
          calc_fn = calc_group_sequential_normal,
          args = list(delta = input$delta_normal, sd = input$sd_normal, n_looks = n_looks,
                       r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
                       alternative = input$alternative, boundary_shape = input$boundary_shape,
                       futility = input$futility),
          effect = list(param = "delta", values = curve_range_around(0, 3 * abs(input$delta_normal), n = 12),
                        label = "delta (difference in means)"),
          power = power_axis
        )
      } else if (input$design == "binary") {
        req(pct_value(input, "pC_binary"), pct_value(input, "pE_binary"))
        list(
          calc_fn = calc_group_sequential_binary,
          args = list(pC = pct_value(input, "pC_binary"), pE = pct_value(input, "pE_binary"), n_looks = n_looks,
                       r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
                       alternative = input$alternative, boundary_shape = input$boundary_shape,
                       futility = input$futility),
          effect = list(param = "pE", values = curve_range_proportion(n = 12),
                        label = "pE (experimental-arm probability)"),
          power = power_axis
        )
      } else {
        req(input$hr_survival)
        list(
          calc_fn = calc_group_sequential_survival,
          args = list(haz_ratio = input$hr_survival, n_looks = n_looks,
                       r = input$r, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
                       alternative = input$alternative, boundary_shape = input$boundary_shape,
                       futility = input$futility),
          effect = list(param = "haz_ratio", values = curve_range_ratio(n = 12), label = "Hazard ratio"),
          power = power_axis
        )
      }
    })
  })
}
