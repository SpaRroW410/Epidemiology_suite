# Cluster Randomised Trial module (two-arm parallel design): clusters per arm, with the clustering given as an ICC or as the
# coefficient of variation k between clusters (R/calc_crt.R; CHECKLIST TRIAL-33).

crt_meta <- list(
  id = "crt",
  nav_title = "Cluster Randomized Trial"
)

mod_crt_ui <- function(id) {
  ns <- NS(id)
  is <- function(input, value) sprintf("input['%s'] == '%s'", ns(input), value)
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = FALSE,
      radioButtons(ns("outcome"), "Outcome", inline = TRUE,
                   choices = c("Continuous" = "continuous", "Binary (yes / no)" = "binary", "Rate (events per person-time)" = "rate"),
                   selected = "binary"),
      conditionalPanel(condition = sprintf("input['%s'] != 'rate'", ns("outcome")),
        radioButtons(ns("measure"), "Clustering given as", inline = TRUE,
                     choices = c("Intracluster correlation (ICC)" = "icc", "Coefficient of variation between clusters (k)" = "k"),
                     selected = "icc")),
      conditionalPanel(condition = sprintf("input['%s'] != 'rate'", ns("outcome")),
        numericInput(ns("cluster_size"), "People per cluster (mean, n)", value = 20, min = 1, step = 1)),
      conditionalPanel(condition = sprintf("input['%s'] != 'rate' && %s", ns("outcome"), is("measure", "icc")),
        numericInput(ns("icc"), with_tip("Intracluster correlation (ICC)", "icc"), value = 0.05, min = 0, max = 0.999, step = 0.01),
        numericInput(ns("cv_size"), "Coefficient of variation of cluster size (0 = all the same size)", value = 0, min = 0, step = 0.05)),
      conditionalPanel(condition = sprintf("input['%s'] == 'rate' || %s", ns("outcome"), is("measure", "k")),
        numericInput(ns("k"), "Coefficient of variation of the true cluster means / proportions / rates (k)", value = 0.25, min = 0.001, step = 0.05)),
      conditionalPanel(condition = sprintf("%s && %s", is("outcome", "continuous"), is("measure", "icc")),
        numericInput(ns("delta"), "Difference in means to detect", value = 0.3, step = 0.1),
        numericInput(ns("sd"), "Standard deviation of the outcome (total)", value = 1, min = 0.0001, step = 0.1)),
      conditionalPanel(condition = sprintf("%s && %s", is("outcome", "continuous"), is("measure", "k")),
        numericInput(ns("mu1"), "Mean, control arm", value = 10, step = 0.5),
        numericInput(ns("mu2"), "Mean, intervention arm", value = 9, step = 0.5),
        numericInput(ns("sd1"), "Within-cluster SD, control arm", value = 3, min = 0.0001, step = 0.1),
        numericInput(ns("sd2"), "Within-cluster SD, intervention arm", value = 3, min = 0.0001, step = 0.1)),
      conditionalPanel(condition = is("outcome", "binary"),
        pct_input(ns("p1"), "Proportion with the outcome, control arm", 0.3, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p2"), "Proportion with the outcome, intervention arm", 0.2, min = 0.001, max = 0.999, step = 0.01)),
      conditionalPanel(condition = is("outcome", "rate"),
        numericInput(ns("r1"), "Rate, control arm (events per person-time unit)", value = 0.01, min = 0.000001, step = 0.001),
        numericInput(ns("r2"), "Rate, intervention arm", value = 0.005, min = 0.000001, step = 0.001),
        numericInput(ns("person_time"), "Person-time per cluster (same unit as the rates)", value = 1000, min = 0.001, step = 100)),
      pct_input(ns("alpha"), "Significance level (two-sided)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Power", 0.8, min = 0.5, max = 0.999, step = 0.05),
      conditionalPanel(condition = sprintf("input['%s'] != 'rate' && %s", ns("outcome"), is("measure", "icc")),
        checkboxInput(ns("add_one"), "Add one cluster per arm when there are few clusters (under 30 per arm)", value = TRUE)),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(crt_content$crt$title),
      render_formula_block(crt_content$crt$formula_latex),
      shiny::markdown(crt_content$crt$explanation),
      h5("Worked example"),
      shiny::markdown(crt_content$crt$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(crt_content$crt$title),
      p(strong("Citation: "), crt_content$crt$citation),
      p(strong("Implemented via: "), code(crt_content$crt$backend)),
      verification_ui("crt")
    )
  )
}

mod_crt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$outcome, pct_value(input, "alpha"), pct_value(input, "power"))
      measure <- if (input$outcome == "rate") "k" else { req(input$measure); input$measure }
      a <- list(outcome = input$outcome, measure = measure, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"))
      if (input$outcome != "rate") a$cluster_size <- input$cluster_size
      if (measure == "icc") { a$icc <- input$icc; a$cv_size <- input$cv_size; a$add_one <- if (isTRUE(input$add_one)) NULL else FALSE }
      else a$k <- input$k
      if (input$outcome == "continuous") {
        if (measure == "icc") { a$delta <- input$delta; a$sd <- input$sd }
        else { a$mu1 <- input$mu1; a$mu2 <- input$mu2; a$sd1 <- input$sd1; a$sd2 <- input$sd2 }
      }
      if (input$outcome == "binary") { a$p1 <- pct_value(input, "p1"); a$p2 <- pct_value(input, "p2") }
      if (input$outcome == "rate") { a$r1 <- input$r1; a$r2 <- input$r2; a$person_time <- input$person_time }
      tryCatch(list(ok = TRUE, value = do.call(calc_crt, a)), error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value
      tagList(
        p(strong("Clusters per arm: "), v$clusters_per_arm, sprintf(" (%d in all)", v$clusters_total)),
        if (!is.null(v$people_per_arm)) p(sprintf("People per arm: %s (%s in all), at %s per cluster.", format(v$people_per_arm),
                                                  format(v$people_total), format(v$inputs$cluster_size))),
        if (!is.null(v$person_time_per_arm)) p(sprintf("Person-time per arm: %s.", format(v$person_time_per_arm))),
        if (!is.null(v$design_effect)) p(class = "text-muted", sprintf(
          "Design effect %.3f: an individually randomized trial would need %s per arm.", v$design_effect, format(v$individual_per_arm))),
        p(class = "text-muted small", if (isTRUE(v$inputs$add_one)) "Includes one extra cluster per arm for the small number of clusters."
                                      else "No extra cluster added."),
        if (v$clusters_per_arm < 4) p(class = "text-warning small", "Very few clusters: a cluster randomized trial with fewer than about 4 clusters per arm cannot give a reliable answer; consider more, smaller clusters.")
      )
    })

    render_export_handlers(output, result, function() crt_content$crt, card = TRUE)
  })
}
