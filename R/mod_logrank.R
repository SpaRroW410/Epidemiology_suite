# Log-Rank / Survival module: Calculate / Formula-Help / Reference sub-tabs.
# Follows the same design-radio pattern as mod_tost.R (docs/SDD.md #8) --
# outer radio for "which method", with a conditionalPanel per design. The
# "stratified" design additionally follows mod_stratified.R's dynamic-inputs
# pattern (renderUI() + session$ns()) since its number of strata is itself a
# user choice.

logrank_meta <- list(
  id = "logrank",
  nav_title = "Log-Rank / Survival"
)

mod_logrank_ui <- function(id) {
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
          "Log-rank test (two survival curves)" = "logrank",
          "Cox regression -- binary covariate" = "cox_binary",
          "Cox regression -- continuous covariate" = "cox_continuous",
          "Stratified log-rank, exponential survival" = "stratified",
          "Log-rank with accrual, follow-up & noncompliance" = "noncompliance",
          "Weighted log-rank (non-proportional hazards, Monte Carlo)" = "weighted_logrank",
          "One group vs. a historical survival curve (one-sample log-rank)" = "one_sample"
        )
      ),
      conditionalPanel(
        condition = design_is("logrank"),
        pct_input(ns("pE"), "pE (cumulative event probability, experimental group)", 0.3707, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("pC"), "pC (cumulative event probability, control group)", 0.4890, min = 0.001, max = 0.999, step = 0.01),
        radioButtons(ns("hr_as_logrank"), tagList("Hazard ratio", info_tip("hazard_ratio")),
                     choices = c("Enter it" = "value", "Calculate from pE and pC (proportional hazards)" = "implied",
                                 "Calculate from median survival (exponential survival)" = "medians")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'medians'", ns("hr_as_logrank")),
          fluidRow(column(6, numericInput(ns("hr_median_e"), "Median survival, experimental arm", value = 18, min = 0.0001)),
                   column(6, numericInput(ns("hr_median_c"), "Median survival, control arm", value = 12, min = 0.0001)))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'implied'", ns("hr_as_logrank")),
          numericInput(ns("hr_logrank"), "Postulated hazard ratio (HR)", value = 0.7, min = 0.01, step = 0.05),
          es_link_ui(ns, "hr_logrank")
        ),
        uiOutput(ns("hr_implied_logrank")),
        numericInput(ns("ratio"), "Experimental:control allocation ratio", value = 1, min = 0.1, step = 0.5),
        pct_input(ns("alpha_logrank"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_logrank"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("cox_binary"),
        numericInput(ns("theta_b"), "Postulated hazard ratio (theta)", value = 2, min = 0.01, step = 0.1),
        pct_input(ns("p_b"), "Proportion with covariate of interest = 1 (p)", 0.39, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("psi_b"), "Overall event probability (psi)", 0.505, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("rho2_b"), "Squared correlation with adjustment covariate (rho-squared)",
                     value = 0.132^2, min = 0, max = 0.999, step = 0.01),
        pct_input(ns("alpha_b"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_b"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("cox_continuous"),
        numericInput(ns("theta_c"), "Postulated hazard ratio per unit increase (theta)",
                     value = exp(1), min = 0.01, step = 0.1),
        numericInput(ns("sigma2_c"), "Variance of the covariate of interest (sigma-squared)",
                     value = 0.3126^2, min = 0.0001, step = 0.01),
        pct_input(ns("psi_c"), "Overall event probability (psi)", 0.738, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("rho2_c"), "Squared multiple correlation with other covariates (rho-squared)",
                     value = 0.1837, min = 0, max = 0.999, step = 0.01),
        pct_input(ns("alpha_c"), "Significance level (alpha)", 0.1, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_c"), "Desired power", 0.806, min = 0.5, max = 0.999, step = 0.001)
      ),
      conditionalPanel(
        condition = design_is("stratified"),
        numericInput(ns("timeUnit"), "Total study length (accrual + follow-up)", value = 1.25, min = 0.0001, step = 0.1),
        numericInput(ns("hr_strat"), "Postulated hazard ratio (HR)", value = 1 / 1.91, min = 0.01, step = 0.05),
        es_link_ui(ns, "hr_strat"),
        selectInput(ns("m_strata"), "Number of strata", choices = 2:6, selected = 2),
        uiOutput(ns("strata_ui")),
        test_side_ui(ns, "alternative_strat"),
        pct_input(ns("alpha_strat"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_strat"), "Desired power", 0.9, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("noncompliance"),
        numericInput(ns("tref_nc"), "Reference time (tref)", value = 5, min = 0.01, step = 0.5),
        pct_input(ns("mc_nc"), "Control-arm event probability by tref (mc)", 0.18, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("r_nc"), "Postulated percent reduction in mc (%)", value = 15, min = 0.1, max = 99, step = 1),
        numericInput(ns("accrual_nc"), "Accrual period length", value = 1.5, min = 0.01, step = 0.1),
        numericInput(ns("tmin_nc"), "Minimum follow-up time", value = 5, min = 0.01, step = 0.5),
        numericInput(ns("noncomp_c_nc"), "Control-arm drop-in (%)", value = 15, min = 0, max = 99, step = 1),
        numericInput(ns("noncomp_i_nc"), "Intervention-arm non-adherence (%)", value = 25, min = 0, max = 99, step = 1),
        pct_input(ns("alpha_nc"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_nc"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("weighted_logrank"),
        numericInput(ns("hazard0_wlr"), "Baseline (control-arm) hazard", value = 0.15, min = 0.0001, step = 0.01),
        numericInput(ns("hr_wlr"), "Treatment-arm hazard ratio during the effect period", value = 0.5, min = 0.01, step = 0.05),
        es_link_ui(ns, "hr_wlr"),
        numericInput(ns("change_time_wlr"), "Time the hazard ratio switches on/off", value = 4, min = 0.01, step = 0.5),
        radioButtons(ns("effect_timing_wlr"), "Non-PH shape",
                     choices = c("Delayed effect (curves separate later)" = "delayed",
                                 "Early/fading effect (curves converge later)" = "early_fading")),
        numericInput(ns("accrual_wlr"), "Accrual period length", value = 12, min = 0.01, step = 1),
        numericInput(ns("tot_time_wlr"), "Total study time (final analysis)", value = 30, min = 0.01, step = 1),
        numericInput(ns("rho_wlr"), "Fleming-Harrington weight (rho); 0 = log-rank, 1 = Gehan-Wilcoxon-type",
                     value = 0, min = 0, step = 0.5),
        pct_input(ns("allocation1_wlr"), "Allocation proportion to treatment arm", 0.5, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("alpha_wlr"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_wlr"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
        monte_carlo_calculate_ui(ns)
      ),
      conditionalPanel(
        condition = design_is("one_sample"),
        fluidRow(
          column(6, pct_input(ns("s0_os"), "Survival at the landmark time, historical curve (s0)", 0.71,
                              min = 0.001, max = 0.999, step = 0.01)),
          column(6, pct_input(ns("s1_os"), "Survival at the landmark time hoped for (s1)", 0.82,
                              min = 0.001, max = 0.999, step = 0.01))
        ),
        uiOutput(ns("hr_implied_os")),
        numericInput(ns("landmark_os"), "Landmark time (x)", value = 5, min = 0.0001, step = 1),
        numericInput(ns("shape_os"), "Weibull shape of the historical curve (1 = exponential)", value = 1.22,
                     min = 0.01, step = 0.1),
        fluidRow(
          column(6, numericInput(ns("accrual_os"), "Accrual period", value = 8, min = 0.0001, step = 1)),
          column(6, numericInput(ns("follow_up_os"), "Follow-up after the last entry", value = 3, min = 0, step = 1))
        ),
        pct_input(ns("alpha_os"), "One-sided significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("power_os"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(logrank_content$logrank$title),
      render_formula_block(logrank_content$logrank$formula_latex),
      shiny::markdown(logrank_content$logrank$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$logrank$worked_example),
      hr(),
      h4(logrank_content$cox_binary$title),
      render_formula_block(logrank_content$cox_binary$formula_latex),
      shiny::markdown(logrank_content$cox_binary$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$cox_binary$worked_example),
      hr(),
      h4(logrank_content$cox_continuous$title),
      render_formula_block(logrank_content$cox_continuous$formula_latex),
      shiny::markdown(logrank_content$cox_continuous$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$cox_continuous$worked_example),
      hr(),
      h4(logrank_content$stratified$title),
      render_formula_block(logrank_content$stratified$formula_latex),
      shiny::markdown(logrank_content$stratified$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$stratified$worked_example),
      hr(),
      h4(logrank_content$noncompliance$title),
      render_formula_block(logrank_content$noncompliance$formula_latex),
      shiny::markdown(logrank_content$noncompliance$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$noncompliance$worked_example),
      hr(),
      h4(logrank_content$weighted_logrank$title),
      render_formula_block(logrank_content$weighted_logrank$formula_latex),
      shiny::markdown(logrank_content$weighted_logrank$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$weighted_logrank$worked_example),
      hr(),
      h4(logrank_content$one_sample$title),
      render_formula_block(logrank_content$one_sample$formula_latex),
      shiny::markdown(logrank_content$one_sample$explanation),
      h5("Worked example"),
      shiny::markdown(logrank_content$one_sample$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(logrank_content$logrank$title),
      p(strong("Citation: "), logrank_content$logrank$citation),
      p(strong("Implemented via: "), code(logrank_content$logrank$backend)),
      hr(),
      h4(logrank_content$cox_binary$title),
      p(strong("Citation: "), logrank_content$cox_binary$citation),
      p(strong("Implemented via: "), code(logrank_content$cox_binary$backend)),
      hr(),
      h4(logrank_content$cox_continuous$title),
      p(strong("Citation: "), logrank_content$cox_continuous$citation),
      p(strong("Implemented via: "), code(logrank_content$cox_continuous$backend)),
      hr(),
      h4(logrank_content$stratified$title),
      p(strong("Citation: "), logrank_content$stratified$citation),
      p(strong("Implemented via: "), code(logrank_content$stratified$backend)),
      hr(),
      h4(logrank_content$noncompliance$title),
      p(strong("Citation: "), logrank_content$noncompliance$citation),
      p(strong("Implemented via: "), code(logrank_content$noncompliance$backend)),
      hr(),
      h4(logrank_content$weighted_logrank$title),
      p(strong("Citation: "), logrank_content$weighted_logrank$citation),
      p(strong("Implemented via: "), code(logrank_content$weighted_logrank$backend)),
      hr(),
      h4(logrank_content$one_sample$title),
      p(strong("Citation: "), logrank_content$one_sample$citation),
      p(strong("Implemented via: "), code(logrank_content$one_sample$backend)),
      verification_ui("logrank")
    )
  )
}

mod_logrank_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    es_links_server(input, session)
    # the hazard ratio of the two-group design: as entered, or NULL so that calc_logrank() calculates it from pE and pC
    logrank_hr <- function() {
      mode <- input$hr_as_logrank
      if (identical(mode, "implied")) NULL
      else if (identical(mode, "medians")) { req(input$hr_median_e, input$hr_median_c); calc_es_hazard_ratio(median_e = input$hr_median_e, median_c = input$hr_median_c)$hr }
      else { req(input$hr_logrank); input$hr_logrank }
    }
    output$hr_implied_logrank <- renderUI({
      pE <- pct_value(input, "pE"); pC <- pct_value(input, "pC")
      ok <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0 && x < 1
      if (!ok(pE) || !ok(pC)) return(NULL)
      div(class = "text-muted small mb-2", sprintf(
        "With proportional hazards, pE = %s and pC = %s imply a hazard ratio of %.3f (log(1 - pE) / log(1 - pC)).",
        format(pE), format(pC), log(1 - pE) / log(1 - pC)))
    })
    output$hr_implied_os <- renderUI({
      s0 <- pct_value(input, "s0_os"); s1 <- pct_value(input, "s1_os")
      ok <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0 && x < 1
      if (!ok(s0) || !ok(s1) || s1 <= s0) return(NULL)
      div(class = "text-muted small mb-2", sprintf(
        "Hazard ratio delta = log(s1) / log(s0) = %.3f (proportional hazards).", log(s1) / log(s0)))
    })
    os_args <- function() {
      req(pct_value(input, "s0_os"), pct_value(input, "s1_os"), input$landmark_os, input$accrual_os,
          !is.null(input$follow_up_os), !is.na(input$follow_up_os), input$shape_os,
          pct_value(input, "alpha_os"), pct_value(input, "power_os"))
      list(s0 = pct_value(input, "s0_os"), s1 = pct_value(input, "s1_os"), landmark = input$landmark_os,
           accrual = input$accrual_os, follow_up = input$follow_up_os, shape = input$shape_os,
           alpha = pct_value(input, "alpha_os"), power = pct_value(input, "power_os"))
    }
    # the simulations run in a background R process on a server (background.R); `result` is the finished calculation
    bg <- background_calc()
    result <- bg$result(function() result_now())

    output$strata_ui <- renderUI({
      req(input$m_strata)
      m <- as.integer(input$m_strata)
      tagList(lapply(seq_len(m), function(i) {
        fluidRow(
          column(4, pct_input(session$ns(paste0("g_", i)), sprintf("Stratum %d: share of total n", i),
                               .equal_shares(m)[i], min = 0.001, max = 0.999, step = 0.01)),
          column(4, pct_input(session$ns(paste0("p_", i)), sprintf("Stratum %d: proportion treated", i),
                               0.5, min = 0.001, max = 0.999, step = 0.01)),
          column(4, numericInput(session$ns(paste0("lambda0_", i)), sprintf("Stratum %d: baseline hazard", i),
                                  value = 1, min = 0.0001, step = 0.1))
        )
      }))
    })

    # weighted_logrank is Monte Carlo (ROADMAP F9/P1#7): once selected,
    # recompute only on Calculate, not on every keystroke -- see
    # monte_carlo_calculate_ui()'s comment in mod_shared_ui.R.
    SLOW_DESIGNS <- "weighted_logrank"

    result_now <- reactive({
      req(input$design)
      is_slow <- input$design %in% SLOW_DESIGNS
      if (is_slow) input$calculate

      compute <- function() {
      if (input$design == "logrank") {
        req(pct_value(input, "pE"), pct_value(input, "pC"), input$ratio, pct_value(input, "alpha_logrank"), pct_value(input, "power_logrank"))
        tryCatch(
          list(ok = TRUE, value = calc_logrank(
            pE = pct_value(input, "pE"), pC = pct_value(input, "pC"), hr = logrank_hr(), ratio = input$ratio,
            alpha = pct_value(input, "alpha_logrank"), power = pct_value(input, "power_logrank")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "cox_binary") {
        req(pct_value(input, "power_b"), input$theta_b, pct_value(input, "p_b"), pct_value(input, "psi_b"), input$rho2_b, pct_value(input, "alpha_b"))
        tryCatch(
          list(ok = TRUE, value = calc_cox_binary(
            power = pct_value(input, "power_b"), theta = input$theta_b, p = pct_value(input, "p_b"),
            psi = pct_value(input, "psi_b"), rho2 = input$rho2_b, alpha = pct_value(input, "alpha_b")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "cox_continuous") {
        req(pct_value(input, "power_c"), input$theta_c, input$sigma2_c, pct_value(input, "psi_c"), input$rho2_c, pct_value(input, "alpha_c"))
        tryCatch(
          list(ok = TRUE, value = calc_cox_continuous(
            power = pct_value(input, "power_c"), theta = input$theta_c, sigma2 = input$sigma2_c,
            psi = pct_value(input, "psi_c"), rho2 = input$rho2_c, alpha = pct_value(input, "alpha_c")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "stratified") {
        req(input$m_strata, input$timeUnit, input$hr_strat, pct_value(input, "alpha_strat"), pct_value(input, "power_strat"))
        m <- as.integer(input$m_strata)
        g_vals <- lapply(seq_len(m), function(i) pct_value(input, paste0("g_", i)))
        p_vals <- lapply(seq_len(m), function(i) pct_value(input, paste0("p_", i)))
        lambda0_vals <- lapply(seq_len(m), function(i) input[[paste0("lambda0_", i)]])
        req(!any(vapply(g_vals, is.null, logical(1))),
            !any(vapply(p_vals, is.null, logical(1))),
            !any(vapply(lambda0_vals, is.null, logical(1))))

        tryCatch(
          list(ok = TRUE, value = calc_survival_stratified(
            power = pct_value(input, "power_strat"), timeUnit = input$timeUnit,
            gVec = as.numeric(unlist(g_vals)), pVec = as.numeric(unlist(p_vals)),
            hr = input$hr_strat, lambda0Vec = as.numeric(unlist(lambda0_vals)),
            alpha = pct_value(input, "alpha_strat"), alternative = test_side_value(input, "alternative_strat")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "noncompliance") {
        req(input$tref_nc, pct_value(input, "mc_nc"), input$r_nc, input$accrual_nc, input$tmin_nc,
            input$noncomp_c_nc, input$noncomp_i_nc, pct_value(input, "alpha_nc"), pct_value(input, "power_nc"))
        tryCatch(
          list(ok = TRUE, value = calc_survival_noncompliance(
            tref = input$tref_nc, mc = pct_value(input, "mc_nc"), pct_reduction = input$r_nc,
            accrual = input$accrual_nc, tmin = input$tmin_nc,
            noncomp_c = input$noncomp_c_nc, noncomp_i = input$noncomp_i_nc,
            alpha = pct_value(input, "alpha_nc"), power = pct_value(input, "power_nc")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "weighted_logrank") {
        req(input$hazard0_wlr, input$hr_wlr, input$change_time_wlr, input$effect_timing_wlr,
            input$accrual_wlr, input$tot_time_wlr, input$rho_wlr, pct_value(input, "allocation1_wlr"),
            pct_value(input, "alpha_wlr"), pct_value(input, "power_wlr"))
        tryCatch(
          list(ok = TRUE, value = bg$calc("calc_weighted_logrank",
            hazard0 = input$hazard0_wlr, hr = input$hr_wlr, change_time = input$change_time_wlr,
            effect_timing = input$effect_timing_wlr, accrual = input$accrual_wlr,
            tot_time = input$tot_time_wlr, rho = input$rho_wlr, allocation1 = pct_value(input, "allocation1_wlr"),
            alpha = pct_value(input, "alpha_wlr"), power = pct_value(input, "power_wlr")
          )),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      } else if (input$design == "one_sample") {
        args <- os_args()
        tryCatch(
          list(ok = TRUE, value = do.call(calc_survival_one_sample, args)),
          error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
        )
      }
      }

      if (is_slow) isolate(compute()) else compute()
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      if (input$design == "logrank") {
        tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Experimental group: %d, Control group: %d", v$n_exp, v$n_control)),
          p(class = "text-muted small", sprintf("Hazard ratio used: %.3f%s", v$hr,
                                                if (identical(input$hr_as_logrank, "implied")) " (from pE and pC)" else if (identical(input$hr_as_logrank, "medians")) " (from the median survival times)" else "")),
          lapply(v$notes, function(n) div(class = "text-warning", n))
        )
      } else if (input$design == "stratified") {
        tagList(
          p(strong("Total sample size: "), v$n_total)
        )
      } else if (input$design == "noncompliance") {
        tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Per arm: %d, achieved power: %.4f", v$n_per_group, v$achieved_power))
        )
      } else if (input$design == "weighted_logrank") {
        tagList(
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Per arm: %d treatment / %d control, achieved power: %.4f",
                     v$n1, v$n0, v$achieved_power))
        )
      } else if (input$design == "one_sample") {
        tagList(
          p(strong("Patients to enrol: "), v$n),
          p(sprintf("Events expected under the historical curve: %d (%.1f); hazard ratio delta = %.3f",
                    v$events, v$events_exact, v$hr)),
          p(class = "text-muted small", sprintf(
            "Probability of an event during the study: %.3f on the historical curve, %.3f on the hoped-for curve.",
            v$p_event_null, v$p_event_alt))
        )
      } else {
        tagList(
          p(strong("Required total sample size: "), v$n)
        )
      }
    })

    render_export_handlers(output, result, function() logrank_content[[input$design]], card = TRUE, eager = FALSE)

    # Power curves (ROADMAP P1 item 10): wired for logrank, cox_binary and
    # cox_continuous. "logrank" uses a 20-point grid -- powerSurvEpi's
    # ssizeCT.default() measured ~95ms/call, so a 40-point grid would take
    # ~3.8s per curve. Not wired: "stratified" (vectors), "noncompliance"
    # (its cost was first measured as ~6.3 s per call, which was one-off start-up; warmed up it is ~20 ms, so it is wired) and
    # "weighted_logrank" (Monte Carlo).
    render_power_curves(output, function() {
      if (input$design == "logrank") {
        req(pct_value(input, "pE"), pct_value(input, "pC"), input$ratio, pct_value(input, "alpha_logrank"), pct_value(input, "power_logrank"))
        list(
          calc_fn = calc_logrank,
          args = list(pE = pct_value(input, "pE"), pC = pct_value(input, "pC"), hr = logrank_hr(), ratio = input$ratio,
                       alpha = pct_value(input, "alpha_logrank"), power = pct_value(input, "power_logrank")),
          effect = list(param = "hr", values = curve_range_ratio(n = 20), label = "Hazard ratio (HR)"),
          power = list(param = "power", values = curve_range_power(n = 20))
        )
      } else if (input$design == "cox_binary") {
        req(pct_value(input, "power_b"), input$theta_b, pct_value(input, "p_b"), pct_value(input, "psi_b"), input$rho2_b, pct_value(input, "alpha_b"))
        list(
          calc_fn = calc_cox_binary,
          args = list(power = pct_value(input, "power_b"), theta = input$theta_b, p = pct_value(input, "p_b"),
                       psi = pct_value(input, "psi_b"), rho2 = input$rho2_b, alpha = pct_value(input, "alpha_b")),
          effect = list(param = "theta", values = curve_range_ratio(), label = "Hazard ratio (theta)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "cox_continuous") {
        req(pct_value(input, "power_c"), input$theta_c, input$sigma2_c, pct_value(input, "psi_c"), input$rho2_c, pct_value(input, "alpha_c"))
        list(
          calc_fn = calc_cox_continuous,
          args = list(power = pct_value(input, "power_c"), theta = input$theta_c, sigma2 = input$sigma2_c,
                       psi = pct_value(input, "psi_c"), rho2 = input$rho2_c, alpha = pct_value(input, "alpha_c")),
          effect = list(param = "theta", values = curve_range_ratio(), label = "Hazard ratio per unit (theta)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "stratified") {
        req(input$m_strata, input$timeUnit, input$hr_strat, pct_value(input, "alpha_strat"), pct_value(input, "power_strat"))
        m <- as.integer(input$m_strata)
        g_vals <- lapply(seq_len(m), function(i) pct_value(input, paste0("g_", i)))
        p_vals <- lapply(seq_len(m), function(i) pct_value(input, paste0("p_", i)))
        lambda0_vals <- lapply(seq_len(m), function(i) input[[paste0("lambda0_", i)]])
        req(!any(vapply(g_vals, is.null, logical(1))), !any(vapply(p_vals, is.null, logical(1))),
            !any(vapply(lambda0_vals, is.null, logical(1))))
        list(
          calc_fn = calc_survival_stratified,
          args = list(power = pct_value(input, "power_strat"), timeUnit = input$timeUnit,
                       gVec = as.numeric(unlist(g_vals)), pVec = as.numeric(unlist(p_vals)),
                       hr = input$hr_strat, lambda0Vec = as.numeric(unlist(lambda0_vals)),
                       alpha = pct_value(input, "alpha_strat"), alternative = test_side_value(input, "alternative_strat")),
          effect = list(param = "hr", values = curve_range_ratio(n = 20), label = "Hazard ratio (HR)"),
          power = list(param = "power", values = curve_range_power(n = 20))
        )
      } else if (input$design == "noncompliance") {
        req(input$tref_nc, pct_value(input, "mc_nc"), input$r_nc, input$accrual_nc, input$tmin_nc,
            input$noncomp_c_nc, input$noncomp_i_nc, pct_value(input, "alpha_nc"), pct_value(input, "power_nc"))
        list(
          calc_fn = calc_survival_noncompliance,
          args = list(tref = input$tref_nc, mc = pct_value(input, "mc_nc"), pct_reduction = input$r_nc,
                       accrual = input$accrual_nc, tmin = input$tmin_nc,
                       noncomp_c = input$noncomp_c_nc, noncomp_i = input$noncomp_i_nc,
                       alpha = pct_value(input, "alpha_nc"), power = pct_value(input, "power_nc")),
          effect = list(param = "pct_reduction", values = curve_range_within(0, 100),
                        label = "Percent reduction in the event rate"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "one_sample") {
        args <- os_args()
        req(args$s1 > args$s0)
        s1_top <- function(s0) min(0.995, s0 + 0.4)
        list(
          calc_fn = calc_survival_one_sample,
          args = args,
          effect = list(param = "s1", values = curve_range_within(args$s0 + (s1_top(args$s0) - args$s0) / 10, s1_top(args$s0)),
                        label = "Survival at the landmark time hoped for (s1)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        NULL
      }
    })
  })
}
