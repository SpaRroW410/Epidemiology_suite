# MANOVA / Hotelling's T-Squared module: Calculate / Formula-Help / Reference sub-tabs. Two designs: two groups (Hotelling's
# T-squared from a squared Mahalanobis distance) and k groups (the global MANOVA test from expected mean vectors, GEN-73).

manova_meta <- list(
  id = "manova",
  nav_title = "MANOVA / Hotelling's T-squared"
)

# "0, 0, 0; 0.3, 0.2, 0.1" or one row per line -> a numeric matrix, one row per group
.parse_means_matrix <- function(x) {
  rows <- strsplit(trimws(x), "\\s*[;\n]\\s*")[[1]]
  rows <- rows[nzchar(rows)]
  vals <- lapply(rows, function(r) suppressWarnings(as.numeric(strsplit(trimws(r), "[,[:space:]]+")[[1]])))
  if (length(vals) < 2) stop("Enter at least two groups: one row of means per group.", call. = FALSE)
  len <- lengths(vals)
  if (any(len != len[1])) stop("Every group needs the same number of means (one per outcome).", call. = FALSE)
  if (anyNA(unlist(vals))) stop("The means must be numbers.", call. = FALSE)
  do.call(rbind, vals)
}

mod_manova_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c("Two groups (Hotelling's T-squared)" = "hotelling", "Three or more groups (one-way MANOVA, global test)" = "k_groups"),
        selected = "hotelling"
      ),
      conditionalPanel(
        condition = design_is("hotelling"),
        numericInput(ns("p"), "Number of response variables (p)", value = 3, min = 1, step = 1),
        numericInput(ns("d2"), "Squared Mahalanobis distance (D-squared)", value = 0.25, min = 0.0001, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("k_groups"),
        textAreaInput(ns("means_k"), "Expected means: one row per group, one value per outcome",
                      value = "0, 0, 0\n0.3, 0.2, 0.1\n0.5, 0.1, 0.4\n0.1, 0.4, 0.2", rows = 4),
        fluidRow(
          column(6, textInput(ns("sd_k"), "SD of the outcomes (one value, or one per outcome)", value = "1")),
          column(6, numericInput(ns("rho_k"), "Correlation between two outcomes", value = 0.4, min = -0.99, max = 0.99, step = 0.05))
        ),
        textInput(ns("alloc_k"), "Relative group sizes, one per group (e.g. 2, 1, 1, 1; blank = equal groups)", value = ""),
        radioButtons(ns("test_k"), "Test",
                     choices = c("Pillai's trace" = "pillai", "Wilks' lambda" = "wilks", "Hotelling-Lawley trace" = "hotelling_lawley"),
                     inline = TRUE)
      ),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(names(manova_content), function(k) tagList(
        h4(manova_content[[k]]$title),
        render_formula_block(manova_content[[k]]$formula_latex),
        shiny::markdown(manova_content[[k]]$explanation),
        h5("Worked example"),
        shiny::markdown(manova_content[[k]]$worked_example),
        hr()
      ))
    ),
    tabPanel(
      "Reference",
      br(),
      lapply(names(manova_content), function(k) tagList(
        h4(manova_content[[k]]$title),
        p(strong("Citation: "), manova_content[[k]]$citation),
        p(strong("Implemented via: "), code(manova_content[[k]]$backend)),
        hr()
      )),
      verification_ui("manova")
    )
  )
}

mod_manova_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    k_args <- function() {
      req(input$means_k, input$sd_k, !is.null(input$rho_k), !is.na(input$rho_k), input$test_k,
          pct_value(input, "alpha"), pct_value(input, "power"))
      a <- list(means = .parse_means_matrix(input$means_k),
                sd = suppressWarnings(as.numeric(strsplit(trimws(input$sd_k), "[,;[:space:]]+")[[1]])),
                rho = input$rho_k, test = input$test_k, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"))
      if (!is.null(input$alloc_k) && nzchar(trimws(input$alloc_k))) {
        al <- suppressWarnings(as.numeric(strsplit(trimws(input$alloc_k), "[,;[:space:]]+")[[1]]))
        if (!length(al) || anyNA(al)) stop("Type the relative group sizes as numbers separated by commas, or leave the field blank.", call. = FALSE)
        a$allocation <- al
      }
      a
    }

    result <- reactive({
      req(input$design)
      if (input$design == "k_groups") {
        return(tryCatch(list(ok = TRUE, value = do.call(calc_manova_k_groups, k_args())),
                        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))))
      }
      req(input$p, input$d2, pct_value(input, "alpha"), pct_value(input, "power"))
      tryCatch(
        list(ok = TRUE, value = calc_manova_hotelling(
          p = input$p, d2 = input$d2, alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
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
      if (input$design == "k_groups") {
        k <- nrow(v$inputs$means)
        return(tagList(
          if (length(v$n_per_group) > 1)
            p(strong("Required sample size by group: "), paste(v$n_per_group, collapse = ", "))
          else
            p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), sprintf("%d (%d groups)", as.integer(v$n_total), k)),
          p(sprintf("Achieved power at this n: %.4f", v$achieved_power)),
          p(class = "text-muted small", sprintf(
            "F test on %d and %s degrees of freedom; population Pillai's trace %.4f (eigenvalues of the effect: %s).",
            v$df1, format(round(v$df2, 1)), v$pillai_v, paste(format(signif(v$eigenvalues, 3)), collapse = ", ")))
        ))
      }
      tagList(
        p(strong("Required sample size per group: "), v$n_per_group),
        p(strong("Total sample size: "), v$n_total),
        p(sprintf("Achieved power at this n: %.4f", v$achieved_power))
      )
    })

    render_export_handlers(output, result, function() manova_content[[input$design]], card = TRUE)

    render_power_curves(output, function() {
      req(input$design)
      if (input$design == "k_groups") {
        a <- tryCatch(k_args(), error = function(e) NULL)
        req(a)
        return(list(
          calc_fn = calc_manova_k_groups, args = a,
          effect = list(param = "rho", values = curve_range_within(-0.2, 0.9), label = "Correlation between two outcomes",
                        title = "Required n vs. correlation between outcomes"),
          power = list(param = "power", values = curve_range_power())
        ))
      }
      req(input$p, input$d2, pct_value(input, "alpha"), pct_value(input, "power"))
      list(
        calc_fn = calc_manova_hotelling,
        args = list(p = input$p, d2 = input$d2, alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
        effect = list(param = "d2", values = curve_range_multiplicative(input$d2), label = "D-squared (Mahalanobis distance)"),
        power = list(param = "power", values = curve_range_power())
      )
    })
  })
}
