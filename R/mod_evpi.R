# Value of Information (EVPI/EVSI) module: Calculate / Formula-Help /
# Reference sub-tabs. Follows the same design-radio pattern as
# mod_variance.R (docs/SDD.md #8) -- EVPI (a bound on the value of any
# future research) vs. EVSI/ENBS (the value, and optimal size, of a
# specific proposed study).

evpi_meta <- list(
  id = "evpi",
  nav_title = "Value of Information (EVPI/EVSI)"
)

# Pasted PSA draws: a header line of column names, then one line per draw; columns separated by tabs (as copied from a
# spreadsheet), commas or semicolons.
.evpi_parse_psa <- function(x) {
  x <- trimws(x)
  if (is.null(x) || !nzchar(x)) stop("Paste the draws: a header line of column names, then one line per draw.")
  lines <- strsplit(x, "\r?\n")[[1]]
  lines <- trimws(lines[nzchar(trimws(lines))])
  sep <- if (grepl("\t", lines[1])) "\t" else if (grepl(";", lines[1])) ";" else ","
  cells <- lapply(strsplit(lines, sep), trimws)
  nm <- cells[[1]]
  if (length(nm) < 3 || anyDuplicated(nm) || any(!nzchar(nm))) stop("The header line needs a distinct name for each column (at least one parameter and two options).")
  body <- cells[-1]
  if (any(lengths(body) != length(nm))) stop(sprintf("Every line needs %d values, one per column of the header.", length(nm)))
  m <- suppressWarnings(matrix(as.numeric(unlist(body)), ncol = length(nm), byrow = TRUE))
  if (anyNA(m)) stop("Every value below the header must be a number.")
  stats::setNames(as.data.frame(m), nm)
}
# "a + b; b + c" -> list(c("a","b"), c("b","c"))
.evpi_parse_groups <- function(x) {
  x <- trimws(if (is.null(x)) "" else x)
  if (!nzchar(x)) return(list())
  g <- trimws(strsplit(x, "[;\n]+")[[1]])
  g <- g[nzchar(g)]
  lapply(g, function(z) { v <- trimws(strsplit(z, "[+,]")[[1]]); v[nzchar(v)] })
}

mod_evpi_ui <- function(id) {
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
          "EVPI (value of perfect information)" = "evpi",
          "EVSI / optimal sample size (ENBS)" = "evsi",
          "EVPPI: the value of learning the effect or the cost" = "evppi",
          "EVPI and EVPPI from your PSA draws (any decision model)" = "psa"
        ),
        selected = "evpi"
      ),
      conditionalPanel(
        condition = paste0("!(", design_is("evppi"), " || ", design_is("psa"), ")"),
        numericInput(ns("mean_inb"), "Mean incremental net benefit (mean_inb)", value = 1000, step = 100),
        numericInput(ns("sd_inb"), "SD of incremental net benefit (sd_inb)", value = 3000, min = 0.0001, step = 100)),
      conditionalPanel(
        condition = design_is("evppi"),
        fluidRow(
          column(6, numericInput(ns("mean_effect"), "Incremental effect: mean (e.g. QALYs)", value = 0.05, step = 0.01)),
          column(6, numericInput(ns("sd_effect"), "Incremental effect: SD", value = 0.04, min = 0.000001, step = 0.01))),
        fluidRow(
          column(6, numericInput(ns("mean_cost"), "Incremental cost: mean", value = 1500, step = 100)),
          column(6, numericInput(ns("sd_cost"), "Incremental cost: SD", value = 800, min = 0.000001, step = 100))),
        numericInput(ns("cor_ec"), "Correlation between the incremental effect and cost", value = 0.3, min = -0.99, max = 0.99, step = 0.1),
        numericInput(ns("wtp"), "Willingness to pay per unit of effect", value = 30000, min = 0, step = 1000)),
      conditionalPanel(
        condition = design_is("psa"),
        radioButtons(ns("psa_source"), "Draws", choices = c("Built-in example: 5,000 draws of a non-linear two-option model" = "example",
                                                            "Paste my draws" = "paste"), selected = "example"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'paste'", ns("psa_source")),
          textAreaInput(ns("psa_data"), "PSA draws (header line, then one line per draw; tab-, comma- or semicolon-separated)",
                        rows = 8, placeholder = "p_response, cost, usual_care, new_drug\n0.31, 3980, 9120, 8875\n..."),
          p(class = "text-muted", "Copy the columns from your spreadsheet: one column per uncertain parameter and one per option giving its net benefit (willingness to pay x effect - cost) for that draw.")),
        textInput(ns("psa_nb_cols"), "Net-benefit columns, one per option (comma-separated names)", value = "usual_care, new_drug"),
        textInput(ns("psa_groups"), "Groups of parameters to value together (optional; + within a group, ; between groups)",
                  value = "p0 + log_or; log_or + qaly"),
        radioButtons(ns("psa_method"), "Method", choices = c("Regression (Strong, Oakley & Brennan 2014; single parameters and groups)" = "regression",
                                                            "Sorting into blocks (Strong & Oakley 2013; single parameters)" = "so"),
                     selected = "regression")),
      numericInput(ns("population"), "Population (current + future patients over the decision horizon)",
                   value = 1, min = 1, step = 1),
      conditionalPanel(
        condition = design_is("evsi"),
        numericInput(ns("sampling_sd"), "Per-patient outcome SD in the proposed study (sampling_sd)",
                     value = 8000, min = 0.0001, step = 100),
        numericInput(ns("cost_per_patient"), "Cost per patient sampled", value = 500, min = 0.0001, step = 50),
        numericInput(ns("fixed_cost"), "Fixed cost of running the study", value = 0, min = 0, step = 1000),
        numericInput(ns("n_max"), "Maximum sample size to consider", value = 100000, min = 10, step = 1000)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      shiny::markdown(evpi_content$shared$explanation),
      hr(),
      h4(evpi_content$evpi$title),
      render_formula_block(evpi_content$evpi$formula_latex),
      hr(),
      h4(evpi_content$evsi$title),
      render_formula_block(evpi_content$evsi$formula_latex),
      hr(),
      h5("Worked example"),
      shiny::markdown(evpi_content$shared$worked_example),
      hr(),
      h4(evpi_content$evppi$title),
      render_formula_block(evpi_content$evppi$formula_latex),
      shiny::markdown(evpi_content$evppi$explanation),
      h5("Worked example"),
      shiny::markdown(evpi_content$evppi$worked_example),
      hr(),
      h4(evpi_content$psa$title),
      render_formula_block(evpi_content$psa$formula_latex),
      shiny::markdown(evpi_content$psa$explanation),
      h5("Worked example"),
      shiny::markdown(evpi_content$psa$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      p(strong("Citation: "), evpi_content$shared$citation),
      p(strong("Implemented via: "), code(evpi_content$evpi$backend)),
      p(strong("EVPPI, implemented via: "), code(evpi_content$evppi$backend)),
      p(strong("EVPI and EVPPI from PSA draws: "), evpi_content$psa$citation),
      p(strong("Implemented via: "), code(evpi_content$psa$backend)),
      verification_ui("evpi")
    )
  )
}

mod_evpi_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design, input$population)
      if (!input$design %in% c("evppi", "psa")) req(input$mean_inb, input$sd_inb)

      tryCatch({
        value <- if (input$design == "psa") {
          req(input$psa_source, input$psa_method, !is.null(input$psa_nb_cols))
          d <- if (input$psa_source == "example") evppi_psa_example() else .evpi_parse_psa(input$psa_data)
          nb_cols <- trimws(strsplit(input$psa_nb_cols, ",")[[1]])
          nb_cols <- nb_cols[nzchar(nb_cols)]
          if (length(nb_cols) < 2) stop("Name at least two net-benefit columns, one per option.")
          miss <- setdiff(nb_cols, names(d))
          if (length(miss)) stop(sprintf("No column named %s in the draws (columns: %s).", paste(miss, collapse = ", "), paste(names(d), collapse = ", ")))
          pars <- setdiff(names(d), nb_cols)
          if (!length(pars)) stop("Give at least one parameter column besides the net benefits.")
          groups <- if (input$psa_method == "so") list() else .evpi_parse_groups(input$psa_groups)
          calc_evppi_psa(d[pars], d[nb_cols], parameters = c(as.list(pars), groups), method = input$psa_method,
                         population = input$population)
        } else if (input$design == "evppi") {
          req(!is.null(input$mean_effect), input$sd_effect, !is.null(input$mean_cost), input$sd_cost, !is.null(input$cor_ec),
              !is.null(input$wtp))
          calc_evppi_normal(mean_effect = input$mean_effect, sd_effect = input$sd_effect, mean_cost = input$mean_cost,
                            sd_cost = input$sd_cost, cor = input$cor_ec, wtp = input$wtp, population = input$population)
        } else if (input$design == "evpi") {
          calc_evpi_normal(mean_inb = input$mean_inb, sd_inb = input$sd_inb, population = input$population)
        } else {
          req(input$sampling_sd, input$cost_per_patient, input$fixed_cost, input$n_max)
          calc_enbs_optimal_n(
            mean_inb = input$mean_inb, sd_inb = input$sd_inb, sampling_sd = input$sampling_sd,
            cost_per_patient = input$cost_per_patient, population = input$population,
            fixed_cost = input$fixed_cost, n_max = input$n_max
          )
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
      money <- function(x) format(round(x, 2), nsmall = 2, big.mark = ",", trim = TRUE)
      if (res$design == "psa") {
        tb <- attr(v, "evppi")
        pct <- function(x) ifelse(is.na(x), "", sprintf("%.0f%%", 100 * x))
        return(tagList(
          p(strong("EVPI: "), money(v$evpi), sprintf(" per patient; %s for the population", money(v$evpi_population))),
          p(sprintf("Choose %s now (highest mean net benefit, %s); it is the best option in %s of the %s draws.",
                    v$best_option, money(v$best_option_mean), pct(v$prob_best_optimal), format(v$n_draws, big.mark = ","))),
          h6(sprintf("EVPPI (%s)", if (v$method == "so") sprintf("sorting into %d blocks", v$inputs$n_blocks) else "non-parametric regression")),
          tags$table(class = "table table-sm",
            tags$thead(tags$tr(lapply(c("Parameter(s)", "EVPPI per patient", "Share of EVPI", "For the population"), tags$th))),
            tags$tbody(lapply(seq_len(nrow(tb)), function(i) tags$tr(tags$td(tb$parameters[i]), tags$td(money(tb$evppi[i])),
                                                                    tags$td(pct(tb$share_of_evpi[i])), tags$td(money(tb$evppi_population[i])))))),
          p(class = "text-muted", "Estimates from a sample of draws: with a few thousand draws they carry a few percent of Monte Carlo error, and a parameter group can come out slightly above EVPI. A small EVPPI means research on that parameter alone would not change the decision.")
        ))
      }
      if (res$design == "evppi") {
        return(tagList(
          p(strong("EVPPI of the effect: "), money(v$evppi_effect), sprintf(" per patient (%.0f%% of EVPI); %s for the population",
                                                                              v$share_effect * 100, money(v$evppi_effect_population))),
          p(strong("EVPPI of the cost: "), money(v$evppi_cost), sprintf(" per patient (%.0f%% of EVPI); %s for the population",
                                                                          v$share_cost * 100, money(v$evppi_cost_population))),
          p(strong("EVPI (both): "), money(v$evpi), sprintf(" per patient; %s for the population", money(v$evpi_population))),
          p(class = "text-muted", sprintf("Incremental net benefit: mean %s, SD %s.", money(v$mean_inb), money(v$sd_inb)))
        ))
      }
      if (res$design == "evpi") {
        tagList(
          p(strong("EVPI per patient: "), signif(v$evpi_per_patient, 4)),
          p(strong("Population EVPI: "), signif(v$evpi_population, 4)),
          p(class = "text-muted",
            "This is the maximum possible value of ANY future research -- no real (finite) study can be worth more.")
        )
      } else {
        boundary_note <- if (v$at_search_boundary) {
          p(class = "text-danger",
            "The optimum sits at your maximum sample size -- more sampling is still worthwhile at this cap. Consider raising n_max.")
        } else {
          NULL
        }
        tagList(
          p(strong("Recommended (ENBS-optimal) sample size: "), v$n_optimal),
          p(strong("Expected net benefit of sampling at this size: "), signif(v$enbs_at_optimal, 4)),
          p(strong("EVSI at this size (population-scaled): "), signif(v$evsi_at_optimal, 4)),
          p(strong("Population EVPI (upper bound for comparison): "), signif(v$evpi_population, 4)),
          boundary_note
        )
      }
    })

    # evpi_content's per-design entries carry title/backend but not
    # citation -- that's on the shared entry (see the Reference tab above,
    # and mod_tsa.R/mod_multilevel.R for the same shape).
    render_export_handlers(output, result, function() {
      modifyList(evpi_content[[input$design]], list(citation = evpi_content$shared$citation))
    }, card = TRUE, headline_fn = function() {
      res <- result()
      if (!isTRUE(res$ok)) return(NULL)
      v <- res$value
      money <- function(x) format(round(x, 2), nsmall = 2, big.mark = ",", trim = TRUE)
      # EVPI is a monetary value, shown to two decimals; the EVSI design gives the sample size that maximizes the net benefit
      if (!is.null(v$evpi_per_patient)) return(list(label = "EVPI per patient", value = money(v$evpi_per_patient),
                                                    sub = sprintf("%s for the population", money(v$evpi_population))))
      if (!is.null(v$prob_best_optimal)) {
        tb <- attr(v, "evppi"); top <- which.max(tb$evppi)
        return(list(label = "EVPI per patient (from the PSA draws)", value = money(v$evpi),
                    sub = sprintf("largest EVPPI: %s, %s", tb$parameters[top], money(tb$evppi[top]))))
      }
      if (!is.null(v$evppi_effect)) return(list(label = "EVPPI of the effect, per patient", value = money(v$evppi_effect),
                                                sub = sprintf("cost %s; EVPI %s", money(v$evppi_cost), money(v$evpi))))
      .generic_headline(res)
    })

    # Curves (ROADMAP P1 item 10): only the EVSI/ENBS design returns a sample
    # size (the ENBS-optimal n). EVPI is a monetary value, not an n, so it has
    # no curve of this kind. A warmed-up ENBS search takes ~10 ms, so it runs
    # live.
    render_power_curves(output, function() {
      if (input$design != "evsi") return(NULL)
      req(input$mean_inb, input$sd_inb, input$population, input$sampling_sd,
          input$cost_per_patient, input$fixed_cost, input$n_max)
      list(
        calc_fn = calc_enbs_optimal_n,
        args = list(mean_inb = input$mean_inb, sd_inb = input$sd_inb, sampling_sd = input$sampling_sd,
                     cost_per_patient = input$cost_per_patient, population = input$population,
                     fixed_cost = input$fixed_cost, n_max = input$n_max),
        effect = list(param = "mean_inb", values = curve_range_multiplicative(abs(input$mean_inb)),
                      label = "Mean incremental net benefit",
                      title = "ENBS-optimal n vs. mean incremental net benefit"),
        power = list(param = "cost_per_patient", values = curve_range_multiplicative(input$cost_per_patient),
                     label = "Cost per patient sampled",
                     title = "ENBS-optimal n vs. cost per patient")
      )
    })
  })
}
