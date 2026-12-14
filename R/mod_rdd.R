# Regression Discontinuity module (OBS-14): Calculate / Formula-Help / Reference sub-tabs. Two designs, people assigned by a cut-off
# on a score and groups assigned by their pretest mean, each solved for the number needed or for the power (as mod_did.R).

rdd_meta <- list(
  id = "rdd",
  nav_title = "Regression Discontinuity"
)

mod_rdd_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)
  solve_is <- function(value) sprintf("input['%s'] == '%s'", ns("solve"), value)
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c("People assigned by a cut-off on a score" = "individual",
                    "Groups (schools, clinics, villages) assigned by their pretest mean" = "cluster"),
        selected = "individual"
      ),
      radioButtons(
        ns("solve"), "Find",
        choices = c("Number needed (for a chosen power)" = "n", "Power (for the number you have)" = "power"),
        selected = "n", inline = TRUE
      ),
      numericInput(ns("delta"), "Effect to detect: jump in the mean outcome at the cut-off", value = 0.3, step = 0.05),
      numericInput(ns("sd"), "SD of the outcome", value = 1, min = 0.0001, step = 0.1),
      conditionalPanel(
        condition = design_is("individual"),
        numericInput(ns("r2_score"), "R-squared of the score with the outcome (0 if unknown)", value = 0.25, min = 0, max = 0.99,
                     step = 0.05),
        radioButtons(ns("score"), "Distribution of the score",
                     choices = c("Roughly normal" = "normal", "Roughly even across its range (uniform)" = "uniform"), inline = TRUE),
        pct_input(ns("treated"), "Share on the treated side of the cut-off", 0.5, min = 0.01, max = 0.99, step = 0.05)
      ),
      conditionalPanel(
        condition = design_is("cluster"),
        fluidRow(
          column(6, numericInput(ns("m"), "People measured per group at each time (m)", value = 200, min = 1, step = 10)),
          column(6, numericInput(ns("icc"), "Intraclass correlation of the outcome", value = 0.05, min = 0, max = 0.99, step = 0.01))
        ),
        numericInput(ns("group_stability"), "Group stability: share of the between-group variance that persists, r_yy(g)",
                     value = 0.76, min = 0, max = 1, step = 0.05),
        radioButtons(ns("followup"), "At follow-up",
                     choices = c("New people are sampled (nested cross-sectional)" = "cross_sectional",
                                 "The same people are measured again (nested cohort)" = "cohort")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'cohort'", ns("followup")),
          numericInput(ns("member_stability"), "Member stability: share of the between-person variance that persists, r_yy(m)",
                       value = 0.26, min = 0, max = 0.99, step = 0.05)
        )
      ),
      pct_input(ns("random_band"), "Randomization band: share in the middle of the score randomized 1:1 (0 = none)", 0,
                min = 0, max = 0.99, step = 0.1),
      pct_input(ns("alpha"), "Significance level (two-sided)", 0.05, min = 0.0001, max = 0.5, step = 0.01),
      conditionalPanel(condition = solve_is("n"),
        pct_input(ns("power"), "Power", 0.8, min = 0.5, max = 0.999, step = 0.05)),
      conditionalPanel(condition = solve_is("power"),
        conditionalPanel(condition = design_is("individual"),
          numericInput(ns("n_total"), "Participants available", value = 500, min = 5, step = 10)),
        conditionalPanel(condition = design_is("cluster"),
          numericInput(ns("groups"), "Groups per arm available", value = 15, min = 2, step = 1))),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(names(rdd_content), function(k) tagList(
        h4(rdd_content[[k]]$title),
        render_formula_block(rdd_content[[k]]$formula_latex),
        shiny::markdown(rdd_content[[k]]$explanation),
        h5("Worked example"),
        shiny::markdown(rdd_content[[k]]$worked_example),
        hr()
      ))
    ),
    tabPanel(
      "Reference",
      br(),
      lapply(names(rdd_content), function(k) tagList(
        h4(rdd_content[[k]]$title),
        p(strong("Citation: "), rdd_content[[k]]$citation),
        p(strong("Implemented via: "), code(rdd_content[[k]]$backend)),
        hr()
      )),
      verification_ui("rdd")
    )
  )
}

mod_rdd_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    args <- reactive({
      req(input$design, input$solve, input$delta, input$sd, pct_value(input, "alpha"))
      band <- pct_value(input, "random_band")
      req(!is.null(band))
      a <- list(delta = input$delta, sd = input$sd, random_band = band, alpha = pct_value(input, "alpha"))
      if (input$design == "individual") {
        req(!is.null(input$r2_score), !is.na(input$r2_score), input$score, pct_value(input, "treated"))
        a <- c(a, list(r2_score = input$r2_score, score = input$score, treated = pct_value(input, "treated")))
        if (input$solve == "power") { req(input$n_total); a$n_total <- input$n_total }
      } else {
        req(input$m, !is.null(input$icc), !is.na(input$icc), !is.null(input$group_stability), !is.na(input$group_stability),
            input$followup)
        a <- c(a, list(m = input$m, icc = input$icc, group_stability = input$group_stability))
        if (input$followup == "cohort") {
          req(!is.null(input$member_stability), !is.na(input$member_stability))
          a$member_stability <- input$member_stability
        }
        if (input$solve == "power") { req(input$groups); a$groups <- input$groups }
      }
      if (input$solve == "n") { req(pct_value(input, "power")); a$power <- pct_value(input, "power") }
      a
    })
    calc_fn <- function() if (input$design == "individual") calc_rdd else calc_rdd_cluster

    result <- reactive({
      a <- args()
      tryCatch(list(ok = TRUE, value = do.call(calc_fn(), a)), error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value
      pw <- sprintf("%.1f%%", 100 * v$achieved_power)
      de <- p(class = "text-muted small", sprintf(
        "The cut-off multiplies the variance by %.2f (squared correlation between the score and treatment: %.3f).",
        v$design_effect, v$r2_assignment))
      if (input$design == "individual") {
        size <- sprintf("%s participants (%s on the treated side, %s on the other)", v$n_total, v$n_treated, v$n_control)
        rct <- if (!is.na(v$n_rct)) p(class = "text-muted small", sprintf("A randomized trial analyzed the same way: %s.", v$n_rct))
      } else {
        size <- sprintf("%s groups per arm (%s groups, %s people at each time)", v$groups_per_arm, v$groups_total, v$n_total)
        rct <- if (!is.na(v$groups_grt)) p(class = "text-muted small", sprintf(
          "A group-randomized trial analyzed the same way: %s groups per arm.", v$groups_grt))
      }
      tagList(
        if (input$solve == "n") tagList(p(strong("Needed: "), size), p(class = "text-muted", "Power at that size: ", pw))
        else tagList(p(strong("Power: "), pw), p(class = "text-muted", paste0("With ", size, "."))),
        de, rct,
        p(class = "text-muted small", "This assumes a straight-line relation with the score and a cut-off followed exactly.")
      )
    })

    render_export_handlers(output, result, function() rdd_content[[input$design]], card = TRUE)

    # Curves (number solved for only): against the randomization band, and against power.
    render_power_curves(output, function() {
      a <- args()
      if (input$solve != "n") return(NULL)
      if (input$design == "individual" && abs(a$treated - 0.5) > 1e-9) return(NULL)
      list(
        calc_fn = calc_fn(), args = a,
        effect = list(param = "random_band", values = curve_range_within(0, 0.9),
                      label = "Share randomized in the middle band", title = "Number needed vs. randomization band"),
        power = list(param = "power", values = curve_range_power())
      )
    })
  })
}
