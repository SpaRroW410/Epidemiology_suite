# Survey Weights and Non-response module (ROADMAP Track B3, item 20): Calculate / Formula-Help / Reference sub-tabs,
# design-radio contract as in mod_rate.R (docs/SDD.md #8). "classes": design weights and nonresponse adjustment in
# weighting classes; "kish": effective sample size of a pasted list of weights.

survey_weights_meta <- list(
  id = "survey_weights",
  nav_title = "Survey Weights and Non-response"
)

.sw_max_classes <- 8
.sw_defaults <- list(c(500, 50, 40), c(300, 50, 30), c(200, 40, 35), c(100, 20, 15), c(100, 20, 15), c(100, 20, 15), c(100, 20, 15), c(100, 20, 15))

.sw_est_example <- paste(c("vaccinated, weight, stratum, cluster", sprintf("%d, %d, %s, V%d",
  c(1, 1, 1, 1, 0, 0, 1, 0, 0, 1, 0, 0, 0, 1, 0, 1, 1, 0, 1, 0, 0, 0, 0, 1), rep(c(120, 250), each = 12),
  rep(c("north", "south"), each = 12), rep(1:6, each = 4))), collapse = "\n")

# Respondent data: header line, first column the value, optional columns weight / stratum / cluster (any case).
.sw_parse_data <- function(text) {
  lines <- trimws(strsplit(paste0(text, ""), "\n")[[1]]); lines <- lines[nzchar(lines)]
  if (length(lines) < 3) stop("Give a header line and at least two respondents.")
  cells <- lapply(strsplit(lines, "[,;\t]"), trimws)
  k <- length(cells[[1]])
  if (any(lengths(cells) != k)) stop(sprintf("Every line needs %d entries, as in the header line.", k))
  hdr <- tolower(cells[[1]]); body <- do.call(rbind, cells[-1])
  col <- function(nm) { j <- match(nm, hdr[-1]) + 1; if (is.na(j)) NULL else body[, j] }
  y <- suppressWarnings(as.numeric(body[, 1])); if (anyNA(y)) stop("The first column must hold numbers (for a proportion, 0 or 1).")
  w <- col("weight"); if (!is.null(w)) { w <- suppressWarnings(as.numeric(w)); if (anyNA(w)) stop("The weight column must hold numbers.") }
  extra <- setdiff(hdr[-1], c("weight", "stratum", "cluster"))
  if (length(extra)) stop(sprintf("Unknown column %s: name the optional columns weight, stratum and cluster.", extra[1]))
  list(y = y, weight = w, stratum = col("stratum"), cluster = col("cluster"))
}
# "north = 20, south = 25" -> c(north = 20, south = 25); a bare number for an unstratified design; NULL for blank.
.sw_parse_fpc <- function(x) {
  x <- trimws(if (is.null(x)) "" else x); if (!nzchar(x)) return(NULL)
  parts <- trimws(strsplit(x, "[,;]")[[1]])
  if (length(parts) == 1 && !grepl("=", parts)) { v <- suppressWarnings(as.numeric(parts)); if (is.na(v)) stop("Give the number of clusters in the population."); return(v) }
  kv <- strsplit(parts, "=")
  if (any(lengths(kv) != 2)) stop("Write the population numbers of clusters as stratum = number, separated by commas.")
  v <- suppressWarnings(as.numeric(vapply(kv, function(z) trimws(z[2]), ""))); if (anyNA(v)) stop("The population numbers of clusters must be numbers.")
  setNames(v, vapply(kv, function(z) trimws(z[1]), ""))
}

mod_survey_weights_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)
  rows <- lapply(seq_len(.sw_max_classes), function(i) {
    v <- .sw_defaults[[i]]
    conditionalPanel(
      condition = sprintf("input['%s'] >= %d", ns("n_classes"), i),
      fluidRow(
        column(3, textInput(ns(paste0("label", i)), NULL, value = "", placeholder = sprintf("Class %d", i))),
        column(3, numericInput(ns(paste0("pop", i)), NULL, value = v[1], min = 1, step = 1)),
        column(3, numericInput(ns(paste0("smp", i)), NULL, value = v[2], min = 1, step = 1)),
        column(3, numericInput(ns(paste0("rsp", i)), NULL, value = v[3], min = 0, step = 1))
      )
    )
  })
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted", "Weights for survey estimates, from counts you already have. This tool does not plan the sample; use the calculators under Plan: Sample Size."),
      radioButtons(
        ns("design"), "What do you want to do?",
        choices = c("Design weights and nonresponse adjustment by weighting class" = "classes",
                    "Effective sample size and design effect of a list of weights (Kish)" = "kish",
                    "Raking to two sets of population totals, with trimming" = "rake",
                    "Response, cooperation, refusal and contact rates (AAPOR)" = "aapor",
                    "A mean or proportion from survey data, with its design-based standard error" = "estimate"),
        selected = "classes"
      ),
      conditionalPanel(
        condition = design_is("classes"),
        numericInput(ns("n_classes"), "Number of weighting classes (1-8)", value = 3, min = 1, max = .sw_max_classes, step = 1),
        fluidRow(column(3, strong("Class label (optional)")), column(3, strong("Population N")), column(3, strong("Sampled n")), column(3, strong("Responded r"))),
        rows
      ),
      conditionalPanel(
        condition = design_is("kish"),
        textAreaInput(ns("weights"), "Weights (one per respondent; spaces, commas or new lines)", value = "1 1 2 2", rows = 5, width = "100%")
      ),
      conditionalPanel(
        condition = design_is("rake"),
        textAreaInput(ns("rake_counts"), "Respondents: one row per category of the first variable, one number per category of the second",
                      value = "80 60 50\n30 40 20", rows = 4, width = "100%"),
        textInput(ns("rake_rows"), "Population totals of the first variable (one per row)", value = "5000, 5000"),
        textInput(ns("rake_cols"), "Population totals of the second variable (one per column)", value = "4000, 3500, 2500"),
        checkboxInput(ns("rake_trim"), "Trim the largest weights", value = FALSE),
        conditionalPanel(
          condition = sprintf("input['%s']", ns("rake_trim")),
          numericInput(ns("rake_cap"), "Cap, as a multiple of the mean weight", value = 3.5, min = 1.01, step = 0.5)
        )
      ),
      conditionalPanel(
        condition = design_is("estimate"),
        textAreaInput(ns("est_data"), "Respondents: a header line, then one line per respondent. First column = the value; optional columns named weight, stratum, cluster",
                      value = .sw_est_example, rows = 10, width = "100%"),
        fluidRow(
          column(4, radioButtons(ns("est_type"), "Estimate", choices = c("Proportion (values 0 / 1)" = "proportion", "Mean" = "mean"))),
          column(4, numericInput(ns("est_conf"), "Confidence level", value = 0.95, min = 0.5, max = 0.999, step = 0.01)),
          column(4, textInput(ns("est_fpc"), "Population number of clusters per stratum (optional), e.g. north = 20, south = 25", value = ""))
        )
      ),
      conditionalPanel(
        condition = design_is("aapor"),
        fluidRow(
          column(3, numericInput(ns("aa_I"), "Complete (I)", value = 600, min = 0, step = 1)),
          column(3, numericInput(ns("aa_P"), "Partial (P)", value = 50, min = 0, step = 1)),
          column(3, numericInput(ns("aa_R"), "Refusal / break-off (R)", value = 150, min = 0, step = 1)),
          column(3, numericInput(ns("aa_NC"), "Non-contact (NC)", value = 100, min = 0, step = 1))),
        fluidRow(
          column(3, numericInput(ns("aa_O"), "Other (O)", value = 20, min = 0, step = 1)),
          column(3, numericInput(ns("aa_UH"), "Unknown household (UH)", value = 60, min = 0, step = 1)),
          column(3, numericInput(ns("aa_UO"), "Unknown other (UO)", value = 20, min = 0, step = 1)),
          column(3, numericInput(ns("aa_NE"), "Not eligible (NE)", value = 100, min = 0, step = 1))),
        numericInput(ns("aa_e"), "Eligible share e of the unknown cases (empty = estimated from the resolved cases)", value = NA, min = 0, max = 1, step = 0.05)
      ),
      hr(),
      h5("Result"),
      uiOutput(ns("result")),
      export_controls_ui(ns)
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(c("classes", "kish", "rake", "aapor", "estimate"), function(d) {
        x <- survey_weights_content[[d]]
        tagList(h4(x$title), render_formula_block(x$formula_latex), shiny::markdown(x$explanation),
                h5("Worked example"), shiny::markdown(x$worked_example), hr())
      })
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(survey_weights_content$classes$citation),
      p(strong("Raking: "), survey_weights_content$rake$citation),
      p(strong("Response rates: "), survey_weights_content$aapor$citation),
      p(strong("Estimates and standard errors: "), survey_weights_content$estimate$citation),
      hr(),
      p(strong("Implemented via: "), code(survey_weights_content$classes$backend)),
      verification_ui("survey_weights")
    )
  )
}

mod_survey_weights_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)
      tryCatch({
        value <- if (input$design == "classes") {
          req(input$n_classes)
          k <- as.integer(input$n_classes)
          if (is.na(k) || k < 1 || k > .sw_max_classes) stop("Give between 1 and 8 classes.")
          cell <- function(prefix) vapply(seq_len(k), function(i) { v <- input[[paste0(prefix, i)]]; if (is.null(v)) NA_real_ else v }, 0)
          pop <- cell("pop"); smp <- cell("smp"); rsp <- cell("rsp")
          req(!anyNA(pop), !anyNA(smp), !anyNA(rsp))
          labs <- vapply(seq_len(k), function(i) { v <- input[[paste0("label", i)]]; if (is.null(v) || !nzchar(trimws(v))) paste("Class", i) else trimws(v) }, "")
          calc_survey_weights(pop, smp, rsp, labs)
        } else if (input$design == "rake") {
          req(input$rake_counts, input$rake_rows, input$rake_cols)
          nums <- function(x) suppressWarnings(as.numeric(strsplit(trimws(x), "[,[:space:]]+")[[1]]))
          rows <- Filter(nzchar, trimws(strsplit(input$rake_counts, "[;\n]")[[1]]))
          cells <- lapply(rows, nums)
          if (length(unique(lengths(cells))) != 1 || anyNA(unlist(cells))) stop("Give the same number of counts in every row (numbers separated by spaces).")
          rt <- nums(input$rake_rows); ct <- nums(input$rake_cols)
          if (anyNA(rt) || anyNA(ct)) stop("Enter the population totals as numbers separated by commas.")
          trim <- if (isTRUE(input$rake_trim)) { req(input$rake_cap); input$rake_cap } else NULL
          calc_survey_rake(do.call(rbind, cells), rt, ct, trim_ratio = trim)
        } else if (input$design == "estimate") {
          req(input$est_data, input$est_type, input$est_conf)
          d <- .sw_parse_data(input$est_data)
          calc_survey_estimate(d$y, d$weight, d$stratum, d$cluster, fpc = .sw_parse_fpc(input$est_fpc), type = input$est_type, conf_level = input$est_conf)
        } else if (input$design == "aapor") {
          v <- vapply(c("I", "P", "R", "NC", "O", "UH", "UO", "NE"), function(x) { y <- input[[paste0("aa_", x)]]; if (is.null(y) || is.na(y)) 0 else y }, 0)
          e <- if (is.null(input$aa_e) || is.na(input$aa_e)) NULL else input$aa_e
          calc_survey_response_rates(v[["I"]], v[["P"]], v[["R"]], v[["NC"]], v[["O"]], v[["UH"]], v[["UO"]], v[["NE"]], e)
        } else {
          w <- suppressWarnings(as.numeric(strsplit(trimws(input$weights), "[,;[:space:]]+")[[1]]))
          if (anyNA(w)) stop("Enter numbers separated by spaces, commas or new lines.")
          calc_survey_effective_n(w)
        }
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value
      g <- function(x, d = 4) formatC(x, digits = d, format = "fg", flag = "#")
      pct <- function(x) sprintf("%.1f%%", 100 * x)
      if (res$design == "classes") {
        tb <- attr(v, "classes")
        tagList(
          p(sprintf("%s respondents of %s sampled (%s); weighted response rate %s.", format(v$respondents_total, big.mark = ","),
                    format(v$sampled_total, big.mark = ","), pct(v$unweighted_response_rate), pct(v$weighted_response_rate))),
          tags$table(
            class = "table table-sm",
            tags$thead(tags$tr(lapply(c("Class", "N", "n", "r", "Design weight", "Response rate", "Adjusted weight"), tags$th))),
            tags$tbody(lapply(seq_len(nrow(tb)), function(i) tags$tr(
              tags$td(tb$class[i]), tags$td(tb$population[i]), tags$td(tb$sampled[i]), tags$td(tb$responded[i]),
              tags$td(g(tb$design_weight[i])), tags$td(pct(tb$response_rate[i])), tags$td(strong(g(tb$adjusted_weight[i]))))))
          ),
          p(sprintf("The adjusted weights add up to %s (the population). Kish effective sample size %s of %d respondents; design effect of the weighting %s (CV of the weights %s).",
                    format(round(v$sum_of_adjusted_weights, 2), big.mark = ","), g(v$effective_sample_size), v$respondents_total, g(v$design_effect_weighting), g(v$cv_weights, 3))),
          if (v$max_weight / v$min_weight > 5) div(class = "text-warning", sprintf("The largest weight is %s times the smallest: consider merging classes or trimming.", g(v$max_weight / v$min_weight, 3))),
          div(class = "text-muted", "Nonresponse adjustment removes bias only if, within a class, respondents resemble non-respondents.")
        )
      } else if (res$design == "rake") {
        w <- attr(v, "weights"); wt <- attr(v, "weights_trimmed")
        wtab <- function(m) tags$table(class = "table table-sm",
          tags$thead(tags$tr(tags$th(""), lapply(seq_len(ncol(m)), function(j) tags$th(sprintf("Second variable %d", j))))),
          tags$tbody(lapply(seq_len(nrow(m)), function(i) tags$tr(tags$td(sprintf("First variable %d", i)), lapply(m[i, ], function(x) tags$td(g(x))))))
        )
        tagList(
          h5(sprintf("Raked weights (%s, %d iterations)", if (v$converged == 1) "converged" else "NOT converged", v$iterations)),
          wtab(w),
          p(sprintf("Weights from %s to %s (ratio %s). Kish effective sample size %s of %s respondents; design effect of the weighting %s.",
                    g(v$min_weight), g(v$max_weight), g(v$max_to_min_ratio, 3), g(v$effective_sample_size), format(v$n_respondents, big.mark = ","),
                    g(v$design_effect_weighting))),
          if (!is.null(wt)) tagList(
            h6("After trimming"),
            wtab(wt),
            p(sprintf("%d respondents capped at %s; design effect %s (effective sample size %s); the margins are now met within %s.",
                      v$trimmed_respondents, g(v$max_weight_trimmed), g(v$design_effect_weighting_trimmed), g(v$effective_sample_size_trimmed),
                      pct(v$max_margin_error_trimmed)))
          ),
          div(class = "text-muted", "Raking removes bias only for differences the two variables explain.")
        )
      } else if (res$design == "estimate") {
        show <- if (v$type == "proportion") pct else function(x) g(x)
        tagList(
          h5(sprintf("%s %s (%s%% CI %s to %s)", if (v$type == "proportion") "Proportion" else "Mean", show(v$estimate), format(100 * v$conf_level),
                     show(v$lower), show(v$upper))),
          p(sprintf("Standard error %s, from %d respondents in %d %s%s (%d degrees of freedom).", g(v$se), v$n, v$n_psu,
                    if (v$n_psu == v$n) "units (each respondent its own unit)" else "clusters",
                    if (v$n_strata > 1) sprintf(" and %d strata", v$n_strata) else "", v$df)),
          p(sprintf("Design effect %s (effective sample size %s); of which the unequal weights alone account for %s.",
                    g(v$design_effect, 3), g(v$effective_sample_size), g(v$design_effect_weighting, 3))),
          if (v$df < 10) div(class = "text-warning", sprintf("Only %d degrees of freedom: the interval is wide, and the standard error itself is imprecise.", v$df)),
          div(class = "text-muted", "The standard error covers the sampling design given; it does not cover bias from nonresponse or measurement.")
        )
      } else if (res$design == "aapor") {
        row <- function(name, a, b, c) tags$tr(tags$td(name), tags$td(pct(a)), tags$td(pct(b)), tags$td(pct(c)))
        tagList(
          h5(sprintf("Response rate RR3 %s (RR1 %s, RR5 %s)", pct(v$rr3), pct(v$rr1), pct(v$rr5))),
          tags$table(class = "table table-sm",
            tags$thead(tags$tr(tags$th("Rate"), tags$th("All unknown cases eligible"), tags$th(sprintf("A share e = %s eligible", g(v$e, 3))), tags$th("No unknown case eligible"))),
            tags$tbody(
              row("Response, completes only (RR1 / RR3 / RR5)", v$rr1, v$rr3, v$rr5),
              row("Response, completes and partials (RR2 / RR4 / RR6)", v$rr2, v$rr4, v$rr6),
              row("Refusal (REF1 / REF2 / REF3)", v$ref1, v$ref2, v$ref3),
              row("Contact (CON1 / CON2 / CON3)", v$con1, v$con2, v$con3)
            )),
          p(sprintf("Cooperation rates: COOP1 %s, COOP2 %s, COOP3 %s, COOP4 %s.", pct(v$coop1), pct(v$coop2), pct(v$coop3), pct(v$coop4))),
          div(class = "text-muted", "Name the rate you report (e.g. AAPOR RR3) and say how e was estimated.")
        )
      } else {
        tagList(
          h5(sprintf("Effective sample size %s of %d", g(v$effective_sample_size), v$n)),
          p(sprintf("Design effect of the weighting %s (= 1 + CV^2 = 1 + %s^2); largest / smallest weight %s.", g(v$design_effect_weighting), g(v$cv_weights, 3), g(v$max_to_min_ratio, 3))),
          div(class = "text-muted", "This covers the effect of unequal weights only, not clustering or stratification.")
        )
      }
    })

    render_export_handlers(output, result, function() survey_weights_content[[input$design]])
  })
}
