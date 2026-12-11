# Survey Sampling Plan module (owner's design, 9 Dec 2026): a two-stage cluster survey planned in five steps on one page, each
# adding to the sampling strategy at the bottom. Calculate / Formula-Help / Reference sub-tabs (docs/SDD.md #8). The calculations are
# calc_survey_plan_size() and calc_survey_plan_clusters(); the household and respondent rules are survey_plan_household_rules and
# survey_plan_person_rules (R/calc_survey_plan.R).

survey_plan_meta <- list(
  id = "survey_plan",
  nav_title = "Survey Sampling Plan"
)

# Lines of "name, size" or "name, size, households" (comma, semicolon or tab); a bare size also works.
.splan_parse_units <- function(text) {
  lines <- trimws(strsplit(paste0(text, ""), "\n")[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) stop("Enter the clusters, one per line.", call. = FALSE)
  parts <- lapply(strsplit(lines, "[,;\t]+"), trimws)
  num <- function(x) suppressWarnings(as.numeric(x))
  rows <- lapply(seq_along(parts), function(i) {
    p <- parts[[i]]
    k <- length(p)
    if (k >= 3 && !is.na(num(p[k])) && !is.na(num(p[k - 1]))) {
      list(label = paste(p[seq_len(k - 2)], collapse = ", "), size = num(p[k - 1]), households = num(p[k]))
    } else if (k >= 2) {
      list(label = paste(p[-k], collapse = ", "), size = num(p[k]), households = NA_real_)
    } else {
      list(label = as.character(i), size = num(p[1]), households = NA_real_)
    }
  })
  sizes <- vapply(rows, `[[`, 0, "size")
  if (anyNA(sizes)) stop(sprintf("Line %d needs a size, for example: Village A, 1200 (or Village A, 1200, 240 with its households)",
                                 which(is.na(sizes))[1]), call. = FALSE)
  hh <- vapply(rows, `[[`, 0, "households")
  labels <- vapply(rows, `[[`, "", "label")
  if (anyDuplicated(labels)) stop(sprintf("The cluster name '%s' is listed twice.", labels[anyDuplicated(labels)]), call. = FALSE)
  list(labels = labels, sizes = sizes, households = if (all(!is.na(hh))) hh else NULL, some_households = any(!is.na(hh)))
}

# 120 wards with populations of 800 to 5,000 and about 5 people per household (a fixed, made-up list: no random numbers at load time)
.splan_example_units <- local({
  i <- 1:120
  size <- round(800 + 4200 * ((i * 37) %% 101) / 100, -1)
  paste(sprintf("Ward %d, %d, %d", i, size, round(size / 5)), collapse = "\n")
})

# Lines of "name, expected value, population size" (comma, semicolon or tab); for a proportion the value is in percent.
.splan_parse_strata <- function(text, indicator = "proportion") {
  lines <- trimws(strsplit(paste0(text, ""), "\n")[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) < 2) stop("Enter at least two strata, one per line: name, expected value, population size.", call. = FALSE)
  parts <- lapply(strsplit(lines, "[,;\t]+"), trimws)
  num <- function(x) suppressWarnings(as.numeric(sub("%$", "", gsub("[ ,]", "", x))))
  rows <- lapply(seq_along(parts), function(i) {
    p <- parts[[i]]; k <- length(p)
    if (k < 3 || is.na(num(p[k])) || is.na(num(p[k - 1])))
      stop(sprintf("Line %d needs a name, the expected value and the population size, for example: Urban, 25, 48000", i), call. = FALSE)
    list(name = paste(p[seq_len(k - 2)], collapse = ", "), value = num(p[k - 1]), size = num(p[k]))
  })
  v <- vapply(rows, `[[`, 0, "value")
  if (indicator == "proportion") {
    if (any(v <= 0 | v >= 100)) stop("For a proportion, give each stratum's expected value in percent, between 0 and 100.", call. = FALSE)
    v <- v / 100
  }
  list(strata = vapply(rows, `[[`, "", "name"), values = v, sizes = vapply(rows, `[[`, 0, "size"))
}

.splan_num <- function(x, default) if (is.null(x) || length(x) != 1 || is.na(x)) default else x

.splan_step <- function(number, title, ...) {
  div(class = "card mb-3 splan-step",
      div(class = "card-header fw-semibold", sprintf("Step %s. %s", number, title)),
      div(class = "card-body", ...))
}

mod_survey_plan_ui <- function(id) {
  ns <- NS(id)
  is <- function(input_id, ...) paste(sprintf("input['%s'] == '%s'", ns(input_id), c(...)), collapse = " || ")
  checked <- function(input_id) sprintf("input['%s']", ns(input_id))
  rule_choices <- function(rules) stats::setNames(names(rules), vapply(rules, `[[`, "", "label"))
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted",
        "Plan a survey that samples clusters (villages, wards, schools) and then people in them, step by step: the sample size, the",
        "design effect, the number of clusters, which clusters, and the households and people to interview. Each step adds to the",
        "sampling strategy at the bottom."),

      .splan_step(1, "Sample size as if by simple random sampling",
        radioButtons(ns("indicator"), "The main indicator is", inline = TRUE,
                     choices = c("A proportion (prevalence, coverage)" = "proportion", "A mean" = "mean"), selected = "proportion"),
        textInput(ns("population"), label_hint("Population surveyed (optional)", "for example: women aged 15-49 years in X district"),
                  value = ""),
        conditionalPanel(is("indicator", "proportion"),
          pct_input(ns("p"), "Expected proportion in the population surveyed", 0.3, min = 0.001, max = 0.999, step = 0.01,
                    hint = "use the value for the subpopulation you survey; 50 if nothing is known"),
          selectInput(ns("error"), "Precision expressed as",
                      choices = c("Absolute (percentage points; for example 5 = +/- 5 points)" = "absolute",
                                  "Relative (a percentage of p; for example 20 = +/- 20% of p)" = "relative")),
          pct_input(ns("d"), "Desired precision (half-width of the confidence interval)", 0.05, min = 0.0001, max = 0.999, step = 0.01,
                    points = "switch")),
        conditionalPanel(is("indicator", "mean"),
          fluidRow(column(6, numericInput(ns("mean"), "Expected mean", value = 11.5, step = 0.1)),
                   column(6, numericInput(ns("sd"), "Standard deviation", value = 1.6, min = 0, step = 0.1))),
          selectInput(ns("error_mean"), "Precision expressed as",
                      choices = c("Absolute (in the units of the mean)" = "absolute", "Relative (percent of the mean)" = "relative")),
          numericInput(ns("d_mean"), "Desired precision (half-width): in the units of the mean, or in percent of the mean if relative",
                       value = 0.2, min = 0, step = 0.05)),
        textInput(ns("p_source"), label_hint("Where the expected value comes from (reference)", "for example: NFHS-5 2021, district fact sheet"),
                  value = ""),
        conf_choice_input(ns, "conf_level", label = "Confidence level", value = 0.95),
        uiOutput(ns("step1"))
      ),

      .splan_step(2, "Design effect",
        numericInput(ns("m"), label_hint("People analyzed per cluster (m)", "fewer per cluster, in more clusters, gives a smaller design effect"),
                     value = 15, min = 1, step = 1),
        radioButtons(ns("deff_source"), "The design effect comes from",
                     choices = c("The intracluster correlation (ICC) of the indicator" = "icc",
                                 "A design effect reported by an earlier survey (with its number per cluster)" = "reference",
                                 "An assumed design effect" = "assumed"), selected = "icc"),
        conditionalPanel(is("deff_source", "icc"),
          numericInput(ns("icc"), with_tip("Intracluster correlation (rho)", "icc"), value = 0.05, min = 0, max = 0.999, step = 0.01)),
        conditionalPanel(is("deff_source", "reference"),
          fluidRow(column(6, numericInput(ns("deff_ref"), with_tip("Design effect reported", "deff"), value = 1.8, min = 1, step = 0.1)),
                   column(6, numericInput(ns("deff_m"), "People per cluster in that survey", value = 20, min = 2, step = 1)))),
        conditionalPanel(is("deff_source", "assumed"),
          numericInput(ns("deff_assumed"), label_hint(with_tip("Design effect", "deff"), "2 is the classic EPI assumption"),
                       value = 2, min = 1, step = 0.1)),
        conditionalPanel(sprintf("!(%s)", is("deff_source", "assumed")),
          numericInput(ns("cv"), label_hint("Coefficient of variation of the number per cluster (SD / mean)",
                                            "0 when every cluster gives the same number (PPS with a fixed take)"),
                       value = 0, min = 0, step = 0.05)),
        uiOutput(ns("step2"))
      ),

      .splan_step(3, "Adjusted sample size and number of clusters",
        checkboxInput(ns("N_known"), "The size of the population (or subpopulation) surveyed is known: use the finite population correction",
                      value = FALSE),
        conditionalPanel(checked("N_known"),
          numericInput(ns("N"), "Size of the population surveyed (N)", value = 12000, min = 2, step = 1)),
        nonresponse_input(ns("nonresponse"), "Expected non-response among the people selected"),
        uiOutput(ns("step3"))
      ),

      .splan_step("3b", "Strata (optional)",
        checkboxInput(ns("do_strata"), paste("Plan separately in strata (for example urban and rural, or districts): an estimate for each",
                                             "stratum with the precision of step 1"), value = FALSE),
        conditionalPanel(checked("do_strata"),
          textAreaInput(ns("strata"), label_hint("One stratum per line: name, expected value, population size",
                                                 "the expected value in percent for a proportion; the sizes weight the population estimate"),
                        value = "Urban, 25, 48000\nRural, 35, 152000", rows = 4),
          selectInput(ns("strata_step4"), "In step 4, select the clusters of", choices = c("the whole population (the plan without strata)" = "")),
          uiOutput(ns("step3b")))
      ),

      .splan_step(4, "Choose the clusters",
        checkboxInput(ns("do_clusters"), "Select the clusters from my list", value = TRUE),
        conditionalPanel(checked("do_clusters"),
          textAreaInput(ns("units"), label_hint("Clusters: one per line as  name, size  or  name, size, households",
                                                "size = population (or the subpopulation); households optional, for the household numbers"),
                        value = .splan_example_units, rows = 8, width = "100%"),
          radioButtons(ns("method"), "How the clusters are chosen",
                       choices = c("Probability proportional to size (PPS), the same number in each: self-weighting" = "pps",
                                   "Simple random (equal probability; clusters of similar size)" = "srs",
                                   "Systematic from the list (equal probability)" = "systematic",
                                   "Chosen by hand (not a probability sample)" = "manual"), selected = "pps"),
          conditionalPanel(sprintf("!(%s)", is("method", "pps")),
            radioButtons(ns("allocation"), "People per cluster", inline = TRUE,
                         choices = c("The same number in each" = "equal", "In proportion to size (self-weighting)" = "proportional"))),
          conditionalPanel(is("method", "manual"),
            selectizeInput(ns("chosen"), "The clusters chosen", choices = NULL, multiple = TRUE, width = "100%")),
          fluidRow(
            column(6, numericInput(ns("seed"), "Seed (same seed and settings = same selection)", value = 2026, step = 1)),
            column(6, br(), actionButton(ns("new_seed"), "New random seed", class = "btn-sm btn-outline-secondary"))),
          uiOutput(ns("step4"))
        )
      ),

      .splan_step(5, "Households and the person interviewed",
        checkboxInput(ns("do_households"), "Work out the households to visit in each cluster", value = TRUE),
        conditionalPanel(checked("do_households"),
          radioButtons(ns("per_household"), "In each household, interview", inline = TRUE,
                       choices = c("Every eligible person" = "all", "One eligible person" = "one"), selected = "all"),
          conditionalPanel(is("per_household", "all"),
            numericInput(ns("eligible_per_household"), "Average number of eligible people per household", value = 1.2, min = 0.01, step = 0.1)),
          conditionalPanel(is("per_household", "one"),
            pct_input(ns("households_with_eligible"), "Households with at least one eligible person", 0.8, min = 0.01, max = 1, step = 0.05),
            selectInput(ns("person_rule"), "Choosing the person in the household",
                        choices = rule_choices(survey_plan_person_rules[names(survey_plan_person_rules) != "all"]), selected = "kish")),
          pct_input(ns("household_nonresponse"), "Households not reached or refusing", 0.05, min = 0, max = 0.95, step = 0.05),
          selectInput(ns("household_rule"), "Choosing the households in a cluster",
                      choices = rule_choices(survey_plan_household_rules), selected = "systematic"),
          uiOutput(ns("step5"))
        )
      ),

      div(class = "card mb-3 border-primary",
          div(class = "card-header fw-semibold", "Sampling strategy"),
          div(class = "card-body",
              uiOutput(ns("result")),
              study_add_ui(ns),
              hr(),
              p(class = "text-muted small", "Wording for the methods section (edit the bracketed parts):"),
              verbatimTextOutput(ns("methods_text")),
              tags$button("Copy text", type = "button", class = "btn btn-sm btn-outline-secondary mb-2",
                          onclick = sprintf("navigator.clipboard.writeText(document.getElementById('%s').innerText)", ns("methods_text"))),
              div(class = "d-flex flex-wrap gap-2",
                  downloadButton(ns("download_clusters"), "Download the clusters (CSV)", class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("download_households"), "Download the household numbers (CSV)", class = "btn-sm btn-outline-secondary"))))
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(survey_plan_content$plan$title), shiny::markdown(survey_plan_content$plan$explanation),
      h5("Worked example"), shiny::markdown(survey_plan_content$plan$worked_example), hr(),
      lapply(survey_plan_content$steps, function(x) {
        tagList(h5(x$title), render_formula_block(x$formula_latex), shiny::markdown(x$explanation), hr())
      }),
      h5("Choosing the person in a household"),
      tags$ul(lapply(survey_plan_person_rules, function(r) tags$li(strong(r$label), ": ", r$how,
                                                                    if (!is.null(r$source)) tags$span(class = "text-muted", paste0(" Source: ", r$source))))),
      h5("Choosing the households in a cluster"),
      tags$ul(lapply(survey_plan_household_rules, function(r) tags$li(strong(r$label), ": ", r$how)))
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(survey_plan_content$plan$citation),
      hr(),
      p(strong("Implemented via: "), code(survey_plan_content$plan$backend)),
      verification_ui("survey_plan")
    )
  )
}

mod_survey_plan_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$new_seed, updateNumericInput(session, "seed", value = sample.int(.Machine$integer.max, 1)))

    units <- reactive({
      req(isTRUE(input$do_clusters))
      tryCatch(c(list(ok = TRUE), .splan_parse_units(input$units)),
               error = function(e) list(ok = FALSE, message = conditionMessage(e)))
    })
    observe({
      u <- units()
      if (!isTRUE(u$ok)) return()
      keep <- intersect(isolate(input$chosen), u$labels)
      updateSelectizeInput(session, "chosen", choices = u$labels, selected = keep, server = TRUE)
    })

    household_args <- reactive({
      if (!isTRUE(input$do_households)) return(list(per_household = NULL))
      list(per_household = input$per_household,
           eligible_per_household = if (identical(input$per_household, "all")) input$eligible_per_household else NULL,
           households_with_eligible = if (identical(input$per_household, "one")) pct_value(input, "households_with_eligible") else 1,
           household_nonresponse = { x <- pct_value(input, "household_nonresponse"); if (is.null(x)) 0 else x })
    })

    plan_args <- reactive({
      req(input$indicator, input$m, input$deff_source)
      conf <- conf_choice_value(input, "conf_level")
      args <- if (identical(input$indicator, "proportion")) {
        list(indicator = "proportion", p = pct_value(input, "p"), d = pct_value(input, "d"), error = input$error)
      } else {
        list(indicator = "mean", mean = input$mean, sd = input$sd, error = input$error_mean,
             d = if (identical(input$error_mean, "relative")) input$d_mean / 100 else input$d_mean)
      }
      req(!is.null(args$d), !is.na(args$d))
      deff_args <- switch(input$deff_source,
        icc = list(icc = input$icc, cv = .splan_num(input$cv, 0)),
        reference = list(deff = input$deff_ref, deff_m = input$deff_m, cv = .splan_num(input$cv, 0)),
        assumed = list(deff = input$deff_assumed))
      c(args, deff_args, list(conf_level = conf, m = input$m, nonresponse = .nonresponse_pct(input, "nonresponse")), household_args())
    })
    size <- reactive({
      a <- plan_args()
      tryCatch({
        v <- do.call(calc_survey_plan_size, c(a, list(N = if (isTRUE(input$N_known)) input$N else NULL)))
        list(ok = TRUE, value = v)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })
    strata <- reactive({
      if (!isTRUE(input$do_strata)) return(NULL)
      a <- plan_args()
      tryCatch({
        st <- .splan_parse_strata(input$strata, a$indicator)
        a$p <- NULL; a$mean <- NULL
        if (a$indicator == "proportion") a$sd <- NULL
        v <- do.call(calc_survey_plan_strata, c(list(strata = st$strata, values = st$values, sizes = st$sizes, fpc = isTRUE(input$N_known)), a))
        list(ok = TRUE, value = v)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })
    strata_seen <- reactiveVal(NULL)
    observe({
      st <- strata()
      names_ok <- if (isTRUE(st$ok)) attr(st$value, "strata")$stratum else character(0)
      current <- isolate(input$strata_step4)
      keep <- intersect(current, names_ok)
      # when strata first appear, step 4 selects the first stratum's clusters; "the whole population" stays available and, once
      # chosen, is kept
      fresh <- is.null(isolate(strata_seen()))
      sel <- if (length(keep)) keep else if (!length(names_ok)) "" else if (fresh || !identical(current, "")) names_ok[1] else ""
      strata_seen(if (length(names_ok)) TRUE else NULL)
      updateSelectInput(session, "strata_step4", choices = c("the whole population (the plan without strata)" = "", stats::setNames(names_ok, names_ok)),
                        selected = sel)
    })
    # the stratum whose clusters step 4 selects (NULL: the plan without strata)
    stratum_pick <- reactive({
      st <- strata()
      if (!isTRUE(st$ok) || !.splan_has(input$strata_step4)) return(NULL)
      tb <- attr(st$value, "strata")
      if (!input$strata_step4 %in% tb$stratum) return(NULL)
      tb[tb$stratum == input$strata_step4, ]
    })

    clusters <- reactive({
      s <- size()
      if (!isTRUE(input$do_clusters) || !isTRUE(s$ok)) return(NULL)
      u <- units()
      if (!isTRUE(u$ok)) return(list(ok = FALSE, message = u$message))
      tryCatch({
        sp <- stratum_pick()
        k <- if (is.null(sp)) s$value$clusters else sp$clusters
        if (!identical(input$method, "manual") && k > length(u$sizes)) {
          stop(sprintf(paste("The plan needs %d clusters but the list has %d: list more clusters, or take more people per cluster",
                             "(step 2) so that fewer clusters are needed."), as.integer(k), length(u$sizes)), call. = FALSE)
        }
        hh_given <- isTRUE(input$do_households) && !is.null(u$households) &&
          identical(input$household_rule, "systematic")
        v <- do.call(calc_survey_plan_clusters, c(
          list(sizes = u$sizes, labels = u$labels, n_clusters = k, m = input$m, method = input$method,
               allocation = if (is.null(input$allocation)) "equal" else input$allocation,
               chosen = if (identical(input$method, "manual")) input$chosen else NULL,
               nonresponse = .nonresponse_pct(input, "nonresponse"),
               households = if (hh_given) u$households else NULL),
          if (identical(input$method, "manual") && is.na(.splan_num(input$seed, NA))) list() else list(seed = input$seed),
          household_args()))
        if (identical(input$method, "manual") && v$n_clusters != k) {
          v$notes <- c(v$notes, sprintf("The plan needs %d clusters; %d are chosen.", as.integer(k), as.integer(v$n_clusters)))
        }
        if (isTRUE(input$do_households) && identical(input$household_rule, "systematic") && is.null(u$households)) {
          v$notes <- c(v$notes, paste("Add the number of households of each cluster as a third item on its line (name, size, households)",
                                      "for the household numbers to visit."))
        }
        list(ok = TRUE, value = v)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", trim = TRUE, scientific = FALSE)
    int <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
    err <- function(res) div(class = "text-danger", res$message)
    notes_ui <- function(notes) if (length(notes)) div(class = "alert alert-warning small py-2 mt-2", lapply(notes, function(n) p(class = "mb-1", n)))

    output$step1 <- renderUI({
      s <- size(); if (!isTRUE(s$ok)) return(err(s))
      v <- s$value
      div(class = "alert alert-light border py-2 mt-2 mb-0",
          sprintf("n0 = z^2 %s / d^2 = %s, so %s people by simple random sampling (d = +/- %s).",
                  if (v$inputs$indicator == "proportion") "p(1 - p)" else "SD^2", fmt(v$n_srs_exact, 5), int(v$n_srs),
                  if (v$inputs$indicator == "proportion") paste(fmt(100 * v$d_absolute), "points") else fmt(v$d_absolute)),
          notes_ui(Filter(function(n) !grepl("design effect|clusters", n), v$notes)))
    })
    output$step2 <- renderUI({
      s <- size(); req(isTRUE(s$ok)); v <- s$value; i <- v$inputs
      txt <- switch(v$deff_route,
        icc = sprintf("DEFF = 1 + (%s%s - 1) x %s = %s", if (i$cv > 0) sprintf("(%s^2 + 1) x ", fmt(i$cv)) else "", i$m, fmt(i$icc), fmt(v$deff, 4)),
        reference = sprintf("ICC = (%s - 1) / (%s - 1) = %s; for %d per cluster DEFF = 1 + (%s%d - 1) x %s = %s", fmt(i$deff), fmt(i$deff_m),
                            fmt(v$icc), as.integer(i$m), if (i$cv > 0) sprintf("(%s^2 + 1) x ", fmt(i$cv)) else "", as.integer(i$m), fmt(v$icc), fmt(v$deff, 4)),
        assumed = sprintf("DEFF = %s (assumed)", fmt(v$deff, 4)))
      div(class = "alert alert-light border py-2 mt-2 mb-0", txt,
          notes_ui(Filter(function(n) grepl("design effect", n), v$notes)))
    })
    output$step3 <- renderUI({
      s <- size(); req(isTRUE(s$ok)); v <- s$value; i <- v$inputs
      rows <- list(
        c("Simple random sample", sprintf("%s", fmt(v$n_srs_exact, 5))),
        c("x design effect", sprintf("%s x %s = %s", fmt(v$n_srs_exact, 5), fmt(v$deff, 4), fmt(v$n_deff, 5))),
        if (!is.null(i$N)) c("Finite population correction", sprintf("%s / (1 + (%s - 1) / %s) = %s, rounded up %s", fmt(v$n_deff, 5),
                                                                     fmt(v$n_deff, 5), int(i$N), fmt(v$n_deff / (1 + (v$n_deff - 1) / i$N), 5), int(v$n_required)))
        else c("Required (rounded up)", int(v$n_required)),
        c("Clusters", sprintf("%s / %d = %s, so %d clusters of %d = %s analyzed", int(v$n_required), as.integer(i$m), fmt(v$n_required / i$m, 4),
                              as.integer(v$clusters), as.integer(i$m), int(v$n_analyzed))),
        if (i$nonresponse > 0) c("To select", sprintf("%d / (1 - %s) = %d per cluster, %s in all", as.integer(i$m), fmt(i$nonresponse),
                                                       as.integer(v$per_cluster), int(v$n_select))),
        c("Expected precision", if (i$indicator == "proportion") sprintf("+/- %s points (%s%% relative)", fmt(100 * v$d_achieved), fmt(100 * v$epsilon_achieved))
                                else sprintf("+/- %s (%s%% relative)", fmt(v$d_achieved), fmt(100 * v$epsilon_achieved))))
      rows <- Filter(Negate(is.null), rows)
      tagList(
        tags$table(class = "table table-sm mt-2 mb-1", tags$tbody(lapply(rows, function(r) tags$tr(tags$th(class = "fw-normal text-muted", r[1]), tags$td(r[2]))))),
        p(strong(sprintf("%d clusters x %d people = %s%s", as.integer(v$clusters), as.integer(i$m), int(v$n_analyzed),
                         if (i$nonresponse > 0) sprintf(" (select %d per cluster, %s in all)", as.integer(v$per_cluster), int(v$n_select)) else ""))),
        notes_ui(Filter(function(n) grepl("clusters:", n), v$notes)))
    })
    output$step3b <- renderUI({
      st <- strata(); req(!is.null(st)); if (!isTRUE(st$ok)) return(err(st))
      v <- st$value; tb <- attr(v, "strata"); i <- v$inputs
      prop <- i$indicator == "proportion"
      val <- function(x) if (prop) paste0(fmt(100 * x), "%") else fmt(x)
      prec <- function(x) if (prop) sprintf("+/- %s points", fmt(100 * x)) else sprintf("+/- %s", fmt(x))
      cols <- c("Stratum", "Expected", "Population", "Share", "Required", "Clusters", "Analyzed", if (i$nonresponse > 0) "To select", "Precision")
      tagList(
        div(class = "table-responsive mt-2", tags$table(class = "table table-sm mb-1",
          tags$thead(tags$tr(lapply(cols, tags$th))),
          tags$tbody(
            lapply(seq_len(nrow(tb)), function(h) tags$tr(tags$td(tb$stratum[h]), tags$td(val(tb$value[h])), tags$td(int(tb$size[h])),
                                                         tags$td(paste0(fmt(100 * tb$weight[h]), "%")), tags$td(int(tb$n_required[h])),
                                                         tags$td(int(tb$clusters[h])), tags$td(int(tb$n_analyzed[h])),
                                                         if (i$nonresponse > 0) tags$td(int(tb$n_select[h])), tags$td(prec(tb$d_achieved[h])))),
            tags$tr(class = "fw-semibold", tags$td("All strata"), tags$td(val(v$combined_value)), tags$td(int(sum(tb$size))), tags$td("100%"),
                    tags$td(int(sum(tb$n_required))), tags$td(int(v$clusters)), tags$td(int(v$n_analyzed)),
                    if (i$nonresponse > 0) tags$td(int(v$n_select)), tags$td(prec(v$d_combined)))))),
        p(class = "text-muted small mb-1", sprintf(paste("Each stratum gets its own plan with the precision of step 1 and the design effect of step 2%s.",
                                                         "The population estimate weights the strata by their shares; its precision (%s) is better than each stratum's."),
                                                   if (isTRUE(i$fpc)) ", with the finite population correction for its own size" else "", prec(v$d_combined))),
        notes_ui(v$notes))
    })
    cluster_table <- function(v) {
      t <- attr(v, "clusters")
      cols <- c(cluster = "Cluster", size = "Size", certainty = "Certainty", cluster_probability = "Cluster probability",
                m = "Analyzed", select = "To select", person_probability = "Person probability", design_weight = "Weight",
                households_to_visit = "Households to visit", household_interval = "Household interval", household_start = "Random start")
      cols <- cols[names(cols) %in% names(t)]
      if (!any(t$certainty)) cols <- cols[names(cols) != "certainty"]
      cell <- function(x) if (is.logical(x)) (if (isTRUE(x)) "yes" else "") else if (is.numeric(x)) (if (is.na(x)) "-" else if (x == round(x)) int(x) else fmt(x, 4)) else x
      div(class = "table-responsive", tags$table(class = "table table-sm",
        tags$thead(tags$tr(lapply(unname(cols), tags$th))),
        tags$tbody(lapply(seq_len(nrow(t)), function(r) tags$tr(lapply(names(cols), function(cn) tags$td(cell(t[[cn]][r]))))))))
    }
    output$step4 <- renderUI({
      cr <- clusters(); req(!is.null(cr)); if (!isTRUE(cr$ok)) return(err(cr))
      v <- cr$value
      tagList(
        div(class = "alert alert-light border py-2 mt-2 mb-2",
            switch(v$method,
              pps = sprintf("%d of %d clusters selected with probability proportional to size: interval %s, random start %s%s.",
                            as.integer(v$n_clusters), as.integer(v$inputs$n_list), fmt(v$interval, 5), fmt(v$random_start, 5),
                            if (v$n_certainty > 0) sprintf("; %d taken with certainty", as.integer(v$n_certainty)) else ""),
              srs = sprintf("%d of %d clusters selected at random.", as.integer(v$n_clusters), as.integer(v$inputs$n_list)),
              systematic = sprintf("%d of %d clusters selected systematically: interval %s, random start %s.", as.integer(v$n_clusters),
                                   as.integer(v$inputs$n_list), fmt(v$interval, 4), fmt(v$random_start, 4)),
              manual = sprintf("%d clusters chosen by hand from %d.", as.integer(v$n_clusters), as.integer(v$inputs$n_list))),
            if (!is.null(stratum_pick())) sprintf(" Stratum %s (step 3b): put this stratum's own list above, and repeat for each stratum.", stratum_pick()$stratum),
            if (isTRUE(v$self_weighting)) " Self-weighting: every person has the same chance of selection."),
        cluster_table(v),
        notes_ui(v$notes))
    })
    output$step5 <- renderUI({
      s <- size(); req(isTRUE(s$ok), !is.null(s$value$households_per_cluster)); v <- s$value
      hrule <- survey_plan_household_rules[[input$household_rule]]
      pr <- if (identical(input$per_household, "one")) survey_plan_person_rules[[input$person_rule]] else survey_plan_person_rules$all
      div(class = "alert alert-light border py-2 mt-2 mb-0",
          p(class = "mb-1", strong(sprintf("About %d households per cluster", as.integer(v$households_per_cluster))),
            sprintf(" (%d people to select / %s / (1 - %s%% not reached or refusing)).", as.integer(v$per_cluster),
                    if (identical(input$per_household, "all")) sprintf("%s eligible per household", fmt(v$inputs$eligible_per_household))
                    else sprintf("%s%% of households with an eligible person", fmt(100 * v$inputs$households_with_eligible)),
                    fmt(100 * v$inputs$household_nonresponse))),
          p(class = "mb-1", strong("Households: "), hrule$how),
          p(class = "mb-0", strong("In the household: "), pr$how, if (!is.null(pr$source)) span(class = "text-muted", paste0(" Source: ", pr$source))),
          household_numbers_ui())
    })
    household_numbers_ui <- function() {
      cr <- clusters()
      h <- if (isTRUE(cr$ok)) attr(cr$value, "households") else NULL
      if (is.null(h)) return(NULL)
      by_cluster <- split(h$household, factor(h$cluster, levels = unique(h$cluster)))
      tags$details(class = "mt-2",
        tags$summary(sprintf("Household numbers to visit in each of the %d clusters (number the households of a cluster 1, 2, 3 ... in the listing)",
                             length(by_cluster))),
        tags$ul(class = "small mb-0", lapply(names(by_cluster), function(cn) tags$li(strong(cn), ": ", paste(by_cluster[[cn]], collapse = ", ")))))
    }

    # the whole plan, for the summary, the study entry and the methods text
    result <- reactive({
      s <- size(); if (!isTRUE(s$ok)) return(s)
      cr <- clusters()
      v <- s$value
      value <- c(list(clusters = v$clusters, n_analyzed = v$n_analyzed, per_cluster = v$per_cluster, n_select = v$n_select),
                 if (!is.null(v$households_per_cluster)) list(households_per_cluster = v$households_per_cluster),
                 list(n_srs = v$n_srs, deff = v$deff, icc = v$icc, n_required = v$n_required,
                      expected_precision = if (v$inputs$indicator == "proportion") sprintf("+/- %s percentage points", fmt(100 * v$d_achieved))
                                           else sprintf("+/- %s", fmt(v$d_achieved))))
      inputs <- Filter(Negate(is.null), v$inputs)
      if (isTRUE(cr$ok)) {
        c2 <- cr$value
        value$selection_method <- c2$method
        value$clusters_selected <- paste(attr(c2, "clusters")$cluster, collapse = "; ")
        value$self_weighting <- c2$self_weighting
        inputs$method <- c2$method
        if (c2$method != "pps") inputs$allocation <- c2$inputs$allocation
        if (!is.na(c2$seed)) inputs$seed <- c2$seed
      }
      st <- strata()
      if (isTRUE(st$ok)) {
        sv <- st$value; tb <- attr(sv, "strata")
        value$strata <- paste(sprintf("%s: %d clusters, %s analyzed", tb$stratum, as.integer(tb$clusters), int(tb$n_analyzed)), collapse = "; ")
        value$strata_clusters <- sv$clusters
        value$strata_n_analyzed <- sv$n_analyzed
        value$strata_n_select <- sv$n_select
        value$strata_precision <- if (v$inputs$indicator == "proportion") sprintf("+/- %s percentage points", fmt(100 * sv$d_combined)) else sprintf("+/- %s", fmt(sv$d_combined))
        inputs$strata <- sv$inputs$strata
        if (!is.null(stratum_pick())) inputs$clusters_selected_for_stratum <- stratum_pick()$stratum
      }
      value$notes <- unique(c(v$notes, if (isTRUE(cr$ok)) cr$value$notes, if (isTRUE(st$ok)) st$value$notes))
      value$inputs <- inputs
      list(ok = TRUE, value = new_ss_result(value), size = v, clusters = if (isTRUE(cr$ok)) cr$value else NULL,
           strata = if (isTRUE(st$ok)) st$value else NULL)
    })
    methods_text <- function(res) {
      survey_plan_methods_text(res$size, res$clusters,
                               household_rule = if (isTRUE(input$do_households)) input$household_rule else NULL,
                               person_rule = if (isTRUE(input$do_households)) (if (identical(input$per_household, "one")) input$person_rule else "all") else NULL,
                               p_source = input$p_source, population = input$population,
                               strata = res$strata, strata_selected = if (!is.null(stratum_pick())) stratum_pick()$stratum)
    }

    output$result <- renderUI({
      res <- result(); if (!isTRUE(res$ok)) return(err(res))
      v <- res$size; i <- v$inputs; c2 <- res$clusters
      if (!is.null(res$strata)) {
        sv <- res$strata; tb <- attr(sv, "strata")
        items <- list(
          sprintf("Strata: %s", paste(sprintf("%s %d clusters of %d (%s analyzed)", tb$stratum, as.integer(tb$clusters), as.integer(i$m), int(tb$n_analyzed)), collapse = "; ")),
          sprintf("In all: %d clusters, %s analyzed%s", as.integer(sv$clusters), int(sv$n_analyzed),
                  if (i$nonresponse > 0) sprintf(" (%s selected, %d per cluster)", int(sv$n_select), as.integer(tb$per_cluster[1])) else ""),
          sprintf("Design effect: %s%s", fmt(v$deff, 4), if (v$deff_route == "assumed") " (assumed)" else sprintf(" (ICC %s, %d per cluster)", fmt(v$icc), as.integer(i$m))),
          sprintf("Precision: %s in each stratum; %s for the whole population", if (i$indicator == "proportion") sprintf("+/- %s points or better", fmt(100 * max(tb$d_achieved))) else sprintf("+/- %s or better", fmt(max(tb$d_achieved))),
                  if (i$indicator == "proportion") sprintf("+/- %s points", fmt(100 * sv$d_combined)) else sprintf("+/- %s", fmt(sv$d_combined))),
          if (!is.null(c2)) sprintf("Clusters%s: %s", if (!is.null(stratum_pick())) paste0(" (", stratum_pick()$stratum, ")") else "", paste(attr(c2, "clusters")$cluster, collapse = ", ")),
          if (!is.null(v$households_per_cluster)) sprintf("Households: about %d per cluster", as.integer(v$households_per_cluster)))
        return(tags$ol(class = "mb-2", lapply(Filter(Negate(is.null), items), tags$li)))
      }
      items <- list(
        sprintf("Sample size by simple random sampling: %s", int(v$n_srs)),
        sprintf("Design effect: %s%s", fmt(v$deff, 4), if (v$deff_route == "assumed") " (assumed)" else sprintf(" (ICC %s, %d per cluster)", fmt(v$icc), as.integer(i$m))),
        sprintf("Required: %s; %d clusters of %d = %s analyzed%s", int(v$n_required), as.integer(v$clusters), as.integer(i$m), int(v$n_analyzed),
                if (i$nonresponse > 0) sprintf("; %d selected per cluster (%s in all)", as.integer(v$per_cluster), int(v$n_select)) else ""),
        if (!is.null(c2)) sprintf("Clusters: %s", paste(attr(c2, "clusters")$cluster, collapse = ", ")),
        if (!is.null(v$households_per_cluster)) sprintf("Households: about %d per cluster", as.integer(v$households_per_cluster)))
      tags$ol(class = "mb-2", lapply(Filter(Negate(is.null), items), tags$li))
    })
    output$methods_text <- renderText({ res <- result(); req(isTRUE(res$ok)); methods_text(res) })

    study_capture_server(result, function() survey_plan_content$plan, justification_fn = methods_text)

    output$download_clusters <- downloadHandler(
      filename = function() "epidemiologysuite_survey_plan_clusters.csv",
      content = function(file) {
        cr <- clusters(); req(isTRUE(cr$ok))
        utils::write.csv(attr(cr$value, "clusters"), file, row.names = FALSE, na = "")
      })
    output$download_households <- downloadHandler(
      filename = function() "epidemiologysuite_survey_plan_households.csv",
      content = function(file) {
        cr <- clusters(); req(isTRUE(cr$ok))
        h <- attr(cr$value, "households")
        if (is.null(h)) h <- data.frame(note = "Give the number of households of each cluster (name, size, households) for the household numbers.")
        utils::write.csv(h, file, row.names = FALSE, na = "")
      })
  })
}
