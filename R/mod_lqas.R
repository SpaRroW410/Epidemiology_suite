# LQAS module: Calculate / Formula-Help / Reference sub-tabs. A design
# radio (as in mod_crossover.R, docs/SDD.md #8): the classic LQAS rule under
# simple random sampling, and cluster LQAS (Hedt-Gauthier et al. 2013).

lqas_meta <- list(
  id = "lqas",
  nav_title = "LQAS"
)

mod_lqas_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c("Simple random sample of people" = "standard",
                    "Sample taken in clusters (C-LQAS)" = "cluster")
      ),
      conditionalPanel(
        condition = design_is("standard"),
        pct_input(ns("p_upper"), "Upper threshold (acceptable/high-performing proportion)", 0.80, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p_lower"), "Lower threshold (unacceptable/low-performing proportion)", 0.50, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("alpha"), "Producer's risk (alpha)", 0.10, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("beta"), "Consumer's risk (beta)", 0.10, min = 0.001, max = 0.5, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("cluster"),
        pct_input(ns("p_upper_cl"), "Upper threshold (acceptable/high-performing proportion)", 0.80, min = 0.001, max = 0.999, step = 0.01),
        pct_input(ns("p_lower_cl"), "Lower threshold (unacceptable/low-performing proportion)", 0.50, min = 0.001, max = 0.999, step = 0.01),
        fluidRow(
          column(6, numericInput(ns("clusters_cl"), "Clusters to sample (m)", value = 6, min = 1, step = 1)),
          column(6, numericInput(ns("icc_cl"), "Intraclass correlation (ICC, rho)", value = 0.1, min = 0, max = 0.99, step = 0.01))
        ),
        pct_input(ns("alpha_cl"), "Producer's risk (alpha)", 0.10, min = 0.001, max = 0.5, step = 0.01),
        pct_input(ns("beta_cl"), "Consumer's risk (beta)", 0.10, min = 0.001, max = 0.5, step = 0.01)
      ),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(lqas_content$standard$title),
      render_formula_block(lqas_content$standard$formula_latex),
      shiny::markdown(lqas_content$standard$explanation),
      h5("Worked example"),
      shiny::markdown(lqas_content$standard$worked_example),
      hr(),
      h4(lqas_content$cluster$title),
      render_formula_block(lqas_content$cluster$formula_latex),
      shiny::markdown(lqas_content$cluster$explanation),
      h5("Worked example"),
      shiny::markdown(lqas_content$cluster$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(lqas_content$standard$title),
      p(strong("Citation: "), lqas_content$standard$citation),
      p(strong("Implemented via: "), code(lqas_content$standard$backend)),
      hr(),
      h4(lqas_content$cluster$title),
      p(strong("Citation: "), lqas_content$cluster$citation),
      p(strong("Implemented via: "), code(lqas_content$cluster$backend)),
      verification_ui("lqas")
    )
  )
}

mod_lqas_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    design <- function() if (is.null(input$design)) "standard" else input$design

    standard_args <- function() {
      req(pct_value(input, "p_upper"), pct_value(input, "p_lower"), pct_value(input, "alpha"), pct_value(input, "beta"))
      list(p_upper = pct_value(input, "p_upper"), p_lower = pct_value(input, "p_lower"),
           alpha = pct_value(input, "alpha"), beta = pct_value(input, "beta"))
    }
    cluster_args <- function() {
      req(pct_value(input, "p_upper_cl"), pct_value(input, "p_lower_cl"), input$clusters_cl,
          !is.null(input$icc_cl), !is.na(input$icc_cl),
          pct_value(input, "alpha_cl"), pct_value(input, "beta_cl"))
      list(p_upper = pct_value(input, "p_upper_cl"), p_lower = pct_value(input, "p_lower_cl"),
           icc = input$icc_cl, clusters = input$clusters_cl,
           alpha = pct_value(input, "alpha_cl"), beta = pct_value(input, "beta_cl"))
    }

    result <- reactive({
      cluster <- design() == "cluster"
      args <- if (cluster) cluster_args() else standard_args()
      tryCatch(
        list(ok = TRUE, value = do.call(if (cluster) calc_lqas_cluster else calc_lqas, args)),
        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
      )
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      if (design() == "cluster") {
        tagList(
          p(strong("People per cluster (k): "), v$k),
          p(strong("Total sample size: "), sprintf("%d (%d clusters x %d)", v$n, v$clusters, v$k)),
          p(strong("Decision threshold (accept if X >= d): "), v$d),
          p(sprintf("Achieved producer's risk (alpha): %.4f", v$alpha_achieved)),
          p(sprintf("Achieved consumer's risk (beta): %.4f", v$beta_achieved)),
          p(class = "text-muted small", sprintf(
            "A simple random sample would need %d people (accept if X >= %d).", v$n_srs, v$d_srs))
        )
      } else {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(strong("Decision threshold (accept if X >= d): "), v$d),
          p(sprintf("Achieved producer's risk (alpha): %.4f", v$alpha_achieved)),
          p(sprintf("Achieved consumer's risk (beta): %.4f", v$beta_achieved))
        )
      }
    })

    render_export_handlers(output, result, function() lqas_content[[if (design() == "cluster") "cluster" else "standard"]],
                           card = TRUE)

    # Power curves (ROADMAP P1 item 10): LQAS has no power input, but its
    # consumer's risk beta is the type II error -- the chance a bad lot
    # (p = p_lower) is wrongly accepted -- so power = 1 - beta. The calc
    # functions are called through adapters that expose it as `power`.
    lqas_by_power <- function(p_upper, p_lower, alpha, power) {
      calc_lqas(p_upper = p_upper, p_lower = p_lower, alpha = alpha, beta = 1 - power)
    }
    lqas_cluster_by_power <- function(p_upper, p_lower, icc, clusters, alpha, power) {
      calc_lqas_cluster(p_upper = p_upper, p_lower = p_lower, icc = icc, clusters = clusters,
                        alpha = alpha, beta = 1 - power)
    }
    render_power_curves(output, function() {
      if (design() == "cluster") {
        a <- cluster_args()
        list(
          calc_fn = lqas_cluster_by_power,
          args = list(p_upper = a$p_upper, p_lower = a$p_lower, icc = a$icc, clusters = a$clusters,
                      alpha = a$alpha, power = 1 - a$beta),
          effect = list(param = "p_lower", values = curve_range_within(0, a$p_upper),
                        label = "p_lower (unacceptable proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        a <- standard_args()
        list(
          calc_fn = lqas_by_power,
          args = list(p_upper = a$p_upper, p_lower = a$p_lower, alpha = a$alpha, power = 1 - a$beta),
          effect = list(param = "p_lower", values = curve_range_within(0, a$p_upper),
                        label = "p_lower (unacceptable proportion)"),
          power = list(param = "power", values = curve_range_power())
        )
      }
    })
  })
}
