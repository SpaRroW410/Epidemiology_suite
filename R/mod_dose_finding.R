# Phase I Dose-Finding module (TRIAL-25, 1 Jan 2027): Calculate / Formula-Help / Reference sub-tabs with a design radio (docs/SDD.md #8):
# the size of a CRM trial, how a CRM design performs (simulation) and how the 3+3 design performs (exact).

dose_finding_meta <- list(
  id = "dose_finding",
  nav_title = "Phase I Dose-Finding"
)

mod_dose_finding_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(...) paste(sprintf("input['%s'] == '%s'", ns("design"), c(...)), collapse = " || ")
  one <- function(x) dose_finding_content[[x]]

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
        radioButtons(ns("design"), "Design",
                     choices = c("Continual reassessment method (CRM): number of patients" = "n",
                                 "Continual reassessment method (CRM): how a design performs (simulation)" = "crm",
                                 "3+3 design: how it performs and how many patients it takes" = "three")),
        pct_input(ns("target"), "Target chance of a dose-limiting toxicity at the maximum tolerated dose", 0.25, min = 0.01, max = 0.6, step = 0.01),
        conditionalPanel(
          condition = design_is("n"),
          numericInput(ns("n_doses"), "Number of doses", value = 5, min = 3, max = 12, step = 1),
          numericInput(ns("odds_ratio"), "Odds ratio of toxicity from one dose to the next (1.25 to 2.5 is usual)", value = 1.8, min = 1.05, max = 20, step = 0.1),
          pct_input(ns("accuracy"), "Chance of choosing the right dose (accuracy; 50% to 60% is usual)", 0.6, min = 0.1, max = 0.95, step = 0.05)
        ),
        conditionalPanel(
          condition = design_is("crm", "three"),
          textInput(ns("p_tox"), "True percentage with a dose-limiting toxicity at each dose, lowest dose first (comma-separated)", value = "5, 12, 25, 40, 55")
        ),
        conditionalPanel(
          condition = design_is("crm"),
          fluidRow(
            column(6, numericInput(ns("n"), "Number of patients", value = 30, min = 2, max = 200, step = 1)),
            column(6, numericInput(ns("cohort"), "Patients per cohort", value = 3, min = 1, max = 10, step = 1))
          ),
          fluidRow(
            column(6, numericInput(ns("start"), "Starting dose (1 = lowest)", value = 1, min = 1, max = 12, step = 1)),
            column(6, numericInput(ns("prior_mtd"), "Dose believed to be the maximum tolerated dose", value = 3, min = 1, max = 12, step = 1))
          ),
          checkboxInput(ns("restrict"), "Do not skip doses, and do not go up straight after a cohort with too many toxicities", value = TRUE),
          fluidRow(
            column(6, numericInput(ns("n_sims"), "Simulated trials", value = 2000, min = 100, max = 20000, step = 1000)),
            column(6, numericInput(ns("seed"), "Random seed", value = 1, min = 1, step = 1))
          )
        ),
        conditionalPanel(
          condition = design_is("three"),
          checkboxInput(ns("confirm"), "Require six patients at the dose that is chosen (usual)", value = TRUE)
        ),
        after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(names(dose_finding_content), function(x) tagList(
        if (x != names(dose_finding_content)[1]) hr(),
        h4(one(x)$title),
        render_formula_block(one(x)$formula_latex),
        shiny::markdown(one(x)$explanation),
        h5("Worked example"),
        shiny::markdown(one(x)$worked_example)
      ))
    ),
    tabPanel(
      "Reference",
      br(),
      lapply(names(dose_finding_content), function(x) tagList(
        h4(one(x)$title),
        p(strong("Citation: "), one(x)$citation),
        p(strong("Implemented via: "), code(one(x)$backend)),
        hr()
      )),
      verification_ui("dose_finding")
    )
  )
}

mod_dose_finding_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    design <- function() if (is.null(input$design)) "n" else input$design

    tox <- function() {
      req(input$p_tox)
      p <- suppressWarnings(as.numeric(strsplit(trimws(gsub("%", "", input$p_tox, fixed = TRUE)), "[,;[:space:]]+")[[1]]))
      if (length(p) < 2 || anyNA(p)) stop("Give the percentage with a toxicity at each dose as numbers separated by commas, for example 5, 12, 25, 40.")
      if (all(p < 1)) {
        stop(sprintf("Enter percentages, for example %s instead of %s.", paste(100 * p, collapse = ", "), paste(p, collapse = ", ")))
      }
      p / 100
    }
    n_args <- function() {
      req(pct_value(input, "target"), input$n_doses, input$odds_ratio, pct_value(input, "accuracy"))
      list(target = pct_value(input, "target"), n_doses = input$n_doses, odds_ratio = input$odds_ratio, accuracy = pct_value(input, "accuracy"))
    }

    # the simulation runs as the inputs change: about 2 seconds at this limit
    affordable <- function() {
      steps <- input$n / input$cohort * input$n_sims
      if (is.finite(steps) && steps > 300000) {
        stop(sprintf(paste("That is too much to simulate on this page: with %g patients in cohorts of %g, use at most %s simulated trials",
                           "(2,000 are enough for most purposes). In R, calc_dose_finding_crm() has no such limit."),
                     input$n, input$cohort, format(floor(300000 * input$cohort / input$n / 100) * 100, big.mark = ",")))
      }
    }

    result <- reactive({
      target <- pct_value(input, "target")
      req(target)
      if (design() == "crm") req(input$n, input$cohort, input$start, input$prior_mtd, !is.null(input$restrict), input$n_sims, input$seed)
      if (design() == "n") n_args()
      tryCatch(
        list(ok = TRUE, value = switch(design(),
          n = do.call(calc_dose_finding_n, n_args()),
          crm = {
            affordable()
            calc_dose_finding_crm(p_tox = tox(), target = target, n = input$n, cohort = input$cohort, start = input$start,
                                  prior_mtd = input$prior_mtd, restrict = input$restrict, n_sims = input$n_sims, seed = input$seed)
          },
          three = calc_dose_finding_3plus3(p_tox = tox(), target = target, confirm = !identical(input$confirm, FALSE))
        )),
        shiny.silent.error = function(e) stop(e),
        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
      )
    })

    pc <- function(x, d = 1) sprintf("%.*f%%", d, 100 * x)
    # when no dose is near the target there is no right dose, only a nearest one
    right <- function(v) if (is.null(v$notes)) "the right dose" else "the dose nearest the target"
    dose_table <- function(v) {
      d <- v$doses
      cell <- function(x, ...) tags$td(class = "text-end", x, ...)
      row <- function(i) tags$tr(
        class = if (i == v$mtd) "table-active",
        tags$th(scope = "row", if (i == v$mtd) sprintf("%d (%s)", i, sub("^the ", "", sub("the dose ", "", right(v)))) else i),
        cell(pc(d$p_tox[i], 0)), cell(pc(d$selected[i])), cell(sprintf("%.1f", d$patients[i])), cell(sprintf("%.1f", d$dlts[i])))
      none <- if (!is.null(v$p_none)) tags$tr(tags$th(scope = "row", "None"), cell(""), cell(pc(v$p_none)), cell(""), cell(""))
      div(style = "overflow-x: auto;", tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(scope = "col", "Dose"), lapply(c("True toxicity", "Chosen", "Patients (average)", "Toxicities (average)"),
                                                                 function(x) tags$th(scope = "col", class = "text-end", x)))),
        tags$tbody(lapply(seq_len(nrow(d)), row), none)))
    }

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value
      warn <- if (!is.null(v$notes)) p(class = "text-danger", v$notes)
      if (!is.null(v$benchmark_n)) {
        return(tagList(
          p(strong("Patients needed: "), v$n),
          warn,
          p(sprintf("The doses next to the maximum tolerated dose have toxicities of %s and %s with this odds ratio.", pc(v$tox_below, 0), pc(v$tox_above, 0))),
          p(class = "text-muted small", sprintf(paste(
            "An ideal trial, with every patient's outcome known at every dose, would need %d. This size is a starting point: simulate the design with the",
            "second choice above, for several sets of true toxicities."), as.integer(v$benchmark_n)))
        ))
      }
      if (!is.null(v$expected_n)) {
        return(tagList(
          p(strong("Patients on average: "), sprintf("%.1f", v$expected_n),
            sprintf("(at most %d in 90%% of trials, never more than %d)", as.integer(v$n_90), as.integer(v$n_max))),
          p(strong(sprintf("Chooses %s: ", right(v))), pc(v$p_correct), sprintf(" of trials; a higher dose: %s.", pc(v$p_above))),
          warn, dose_table(v),
          p(class = "text-muted small", sprintf("On average %.1f toxicities per trial; %s of patients treated above %s. Exact probabilities.",
                                                 v$mean_dlt, pc(v$overdosed, 0), right(v)))
        ))
      }
      t3 <- calc_dose_finding_3plus3(v$inputs$p_tox, v$inputs$target)
      tagList(
        p(strong(sprintf("Chooses %s: ", right(v))), pc(v$p_correct), sprintf(" of trials; a higher dose: %s.", pc(v$p_above))),
        warn, dose_table(v),
        p(sprintf("On average %.1f toxicities per trial; %s of patients treated above %s.", v$mean_dlt, pc(v$overdosed, 0), right(v))),
        if (v$prob_untried >= 0.005) p(sprintf("In %s of trials the dose chosen at the end had not been given to anyone.", pc(v$prob_untried))),
        p(sprintf("The 3+3 design would choose %s in %s of trials, with %.1f patients on average.", right(v), pc(t3$p_correct), t3$expected_n)),
        p(class = "text-muted small", sprintf(paste(
          "%s simulated trials; standard error of the first percentage above %.1f percentage points. There is no rule here that stops the trial",
          "when even the lowest dose is too toxic: add one to the protocol."), format(v$inputs$n_sims, big.mark = ","), 100 * v$mc_error))
      )
    })

    render_export_handlers(output, result, function() dose_finding_content[[design()]], card = TRUE, headline_fn = function() {
      res <- result()
      if (!isTRUE(res$ok)) return(NULL)
      v <- res$value
      if (!is.null(v$benchmark_n)) {
        list(label = "Patients needed", value = v$n, sub = sprintf("to choose the right one of %d doses in %s of trials on average.", as.integer(v$inputs$n_doses), pc(v$inputs$accuracy, 0)))
      } else {
        list(label = paste("Chance of choosing", right(v)), value = pc(v$p_correct, 0),
             sub = if (!is.null(v$expected_n)) sprintf("3+3 design, %.1f patients on average.", v$expected_n) else sprintf("CRM with %d patients.", as.integer(v$inputs$n)))
      }
    })

    render_power_curves(output, function() {
      if (design() != "n") return(NULL)
      a <- n_args()
      list(
        calc_fn = calc_dose_finding_n,
        args = a,
        effect = list(param = "odds_ratio", values = seq(1.25, 2.5, length.out = 26), label = "Odds ratio of toxicity from one dose to the next"),
        power = list(param = "accuracy", values = seq(max(0.3, 1 / a$n_doses + 0.05), 0.75, length.out = 20),
                     title = "Patients needed by the chance of choosing the right dose", label = "Chance of choosing the right dose")
      )
    })
  })
}
