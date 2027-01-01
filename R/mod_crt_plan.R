# Cluster Trial Plan module (FIELD-09, 11 Dec 2026): the step-by-step plan of the Survey Sampling Plan for a two-arm parallel cluster
# randomized trial, in five steps on one page that add to the methods paragraph at the bottom. Calculate / Formula-Help / Reference
# sub-tabs (docs/SDD.md #8). The calculations are calc_crt_plan() and calc_crt_plan_allocate() (R/calc_crt_plan.R).

crt_plan_meta <- list(
  id = "crt_plan",
  nav_title = "Cluster Trial Plan"
)

# The cluster list: one per line as  name  or  name, number, number, ...  (comma, semicolon or tab). A first line whose extra fields
# are not numbers names the numbers (name, pupils, baseline); otherwise they are "covariate 1", "covariate 2", ... A line "[Urban]"
# starts the clusters of that stratum, as in the Survey Sampling Plan.
.crtp_parse_clusters <- function(text) {
  lines <- trimws(strsplit(paste0(text, ""), "\n")[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) stop("Enter the clusters, one per line.", call. = FALSE)
  num <- function(x) suppressWarnings(as.numeric(gsub(",", "", x)))
  split_line <- function(l) trimws(strsplit(l, "[;\t]+|,\\s*")[[1]])
  head_names <- NULL
  first <- split_line(lines[1])
  if (!grepl("^\\[.*\\]$", lines[1]) && length(first) >= 2 && all(is.na(num(first[-1])))) {
    head_names <- make.unique(first[-1]); lines <- lines[-1]
  }
  is_head <- grepl("^\\[.*\\]$", lines)
  stratum <- NULL
  if (any(is_head)) {
    if (!is_head[1]) stop("Put a stratum line such as [Urban] before the first cluster, or remove the stratum lines.", call. = FALSE)
    heads <- trimws(sub("^\\[(.*)\\]$", "\\1", lines[is_head]))
    if (any(!nzchar(heads))) stop("Give each stratum line a name, for example [Urban].", call. = FALSE)
    if (anyDuplicated(heads)) stop(sprintf("The stratum [%s] is listed twice: put all its clusters under one line.", heads[anyDuplicated(heads)]), call. = FALSE)
    stratum <- heads[cumsum(is_head)][!is_head]
    empty <- setdiff(heads, stratum)
    if (length(empty)) stop(sprintf("The stratum [%s] has no clusters under it.", empty[1]), call. = FALSE)
    lines <- lines[!is_head]
  }
  if (length(lines) < 2) stop("Enter at least two clusters.", call. = FALSE)
  parts <- lapply(lines, split_line)
  k <- lengths(parts) - 1L
  labels <- vapply(parts, `[`, "", 1)
  if (anyDuplicated(labels)) stop(sprintf("The cluster name '%s' is listed twice.", labels[anyDuplicated(labels)]), call. = FALSE)
  cov <- NULL
  if (any(k > 0)) {
    if (length(unique(k)) > 1) stop("Give every cluster the same number of values after its name (or none).", call. = FALSE)
    vals <- do.call(rbind, lapply(parts, function(p) num(p[-1])))
    if (anyNA(vals)) stop(sprintf("Line %d: the values after the name must be numbers.", which(apply(is.na(vals), 1, any))[1]), call. = FALSE)
    nm <- if (!is.null(head_names) && length(head_names) == k[1]) head_names else paste("covariate", seq_len(k[1]))
    cov <- stats::setNames(as.data.frame(vals), nm)
  }
  list(labels = labels, covariates = cov, strata = stratum)
}

# 70 schools with their pupils and last year's pass rate (a fixed, made-up list: no random numbers at load time)
.crtp_example_clusters <- local({
  i <- 1:70
  pupils <- 150 + 10 * ((i * 37) %% 46)
  rate <- 45 + ((i * 53) %% 31)
  paste(c("name, pupils, pass rate", sprintf("School %d, %d, %d", i, pupils, rate)), collapse = "\n")
})

mod_crt_plan_ui <- function(id) {
  ns <- NS(id)
  is <- function(input_id, ...) paste(sprintf("input['%s'] == '%s'", ns(input_id), c(...)), collapse = " || ")
  checked <- function(input_id) sprintf("input['%s']", ns(input_id))
  rule_choices <- function(rules) stats::setNames(names(rules), vapply(rules, `[[`, "", "label"))
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted",
        "Plan a trial that randomizes whole clusters (villages, schools, clinics) to two arms, step by step: the sample size if",
        "individuals were randomized, the design effect, the clusters per arm and the people to recruit, the randomization of your",
        "clusters, and how participants are found. Each step adds to the methods paragraph at the bottom."),

      .splan_step(1, "Sample size if individuals were randomized",
        radioButtons(ns("outcome"), "The primary outcome is", inline = TRUE,
                     choices = c("Yes / no (a proportion)" = "binary", "A measurement (a mean)" = "continuous"), selected = "binary"),
        conditionalPanel(is("outcome", "binary"),
          fluidRow(column(6, pct_input(ns("p1"), "Proportion in the control arm", 0.3, min = 0.001, max = 0.999, step = 0.01)),
                   column(6, pct_input(ns("p2"), "Proportion in the intervention arm", 0.2, min = 0.001, max = 0.999, step = 0.01)))),
        conditionalPanel(is("outcome", "continuous"),
          fluidRow(column(6, numericInput(ns("delta"), "Difference in means to detect", value = 0.3, step = 0.1)),
                   column(6, numericInput(ns("sd"), "Standard deviation of the outcome", value = 1, min = 0, step = 0.1)))),
        fluidRow(column(6, pct_input(ns("alpha"), "Significance level (two-sided)", 0.05, min = 0.001, max = 0.5, step = 0.01)),
                 column(6, pct_input(ns("power"), "Power", 0.8, min = 0.5, max = 0.999, step = 0.05))),
        uiOutput(ns("step1"))
      ),

      .splan_step(2, "Design effect",
        numericInput(ns("m"), label_hint("People analyzed per cluster (m)", "the mean, if the clusters differ"), value = 20, min = 1, step = 1),
        numericInput(ns("icc"), with_tip("Intracluster correlation (ICC, rho)", "icc"), value = 0.05, min = 0, max = 0.999, step = 0.01),
        numericInput(ns("cv_size"), label_hint("Coefficient of variation of the cluster sizes (SD / mean)", "0 if they are all the same; about 0.65 for UK general practices"),
                     value = 0, min = 0, step = 0.05),
        textInput(ns("icc_source"), label_hint("Where the ICC comes from (reference)", "for example: a published trial in similar schools"), value = ""),
        uiOutput(ns("step2"))
      ),

      .splan_step(3, "Clusters per arm, and the people to recruit",
        radioButtons(ns("add_one"), "Add one cluster per arm for few clusters", inline = TRUE,
                     choices = c("When fewer than 30 per arm" = "auto", "Yes" = "yes", "No" = "no"), selected = "auto"),
        fluidRow(column(6, pct_input(ns("loss_people"), "People in a cluster not analyzed (refusal, loss to follow-up)", 0.1, min = 0, max = 0.95, step = 0.05)),
                 column(6, pct_input(ns("loss_clusters"), "Whole clusters dropping out", 0, min = 0, max = 0.95, step = 0.05))),
        numericInput(ns("clusters_available"), label_hint("Clusters that could take part, both arms together (optional)",
                                                          "the plan then says whether they are enough"), value = NA, min = 4, step = 1),
        uiOutput(ns("step3"))
      ),

      .splan_step(4, "Randomize the clusters",
        checkboxInput(ns("do_alloc"), "Randomize my list of clusters", value = TRUE),
        conditionalPanel(checked("do_alloc"),
          textAreaInput(ns("clusters"), label_hint("Clusters: one per line as  name  or  name, number, number ...",
                                                   "a first line such as  name, pupils, pass rate  names the numbers; [Urban] lines head strata"),
                        value = .crtp_example_clusters, rows = 8, width = "100%"),
          radioButtons(ns("method"), "How the clusters are allocated",
                       choices = c("Balanced random order (within strata, if given)" = "balanced",
                                   "Constrained: only allocations well balanced on the numbers given (Moulton 2004)" = "constrained"),
                       selected = "balanced"),
          conditionalPanel(is("method", "constrained"),
            pct_input(ns("cutoff"), "Share of the best-balanced allocations kept", 0.1, min = 0.001, max = 1, step = 0.05)),
          checkboxInput(ns("choose_first"), "When the list has more clusters than the plan needs, draw the clusters to randomize at random first", value = TRUE),
          fluidRow(column(6, textInput(ns("arm1"), "First arm", value = "Intervention")),
                   column(6, textInput(ns("arm2"), "Second arm", value = "Control"))),
          fluidRow(
            column(6, numericInput(ns("seed"), "Seed (same seed and settings = same allocation)", value = 2026, step = 1)),
            column(6, br(), actionButton(ns("new_seed"), "New random seed", class = "btn-sm btn-outline-secondary"))),
          uiOutput(ns("step4")))
      ),

      .splan_step(5, "Participants in each cluster",
        checkboxInput(ns("do_people"), "Describe how participants are recruited", value = TRUE),
        conditionalPanel(checked("do_people"),
          selectInput(ns("recruit"), "Participants in a cluster are", choices = rule_choices(crt_plan_recruit_rules), width = "100%"),
          selectInput(ns("consent"), "Consent", choices = rule_choices(crt_plan_consent_rules), width = "100%"),
          uiOutput(ns("step5")))
      ),

      div(class = "card mb-3 border-primary",
          div(class = "card-header fw-semibold", "Trial plan"),
          div(class = "card-body",
              uiOutput(ns("result")),
              study_add_ui(ns),
              hr(),
              p(class = "text-muted small", "Wording for the methods section (edit the bracketed parts):"),
              verbatimTextOutput(ns("methods_text")),
              tags$button("Copy text", type = "button", class = "btn btn-sm btn-outline-secondary mb-2",
                          onclick = sprintf("navigator.clipboard.writeText(document.getElementById('%s').innerText)", ns("methods_text"))),
              div(downloadButton(ns("download_allocation"), "Download the allocation (CSV)", class = "btn-sm btn-outline-secondary"))))
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(crt_plan_content$plan$title),
      render_formula_block(crt_plan_content$plan$formula_latex),
      shiny::markdown(crt_plan_content$plan$explanation),
      h5("Worked example"), shiny::markdown(crt_plan_content$plan$worked_example), hr(),
      h5("Finding participants"),
      tags$ul(lapply(crt_plan_recruit_rules, function(r) tags$li(strong(r$label), ": ", r$text, "."))),
      h5("Consent"),
      tags$ul(lapply(crt_plan_consent_rules, function(r) tags$li(strong(r$label), ": ", r$text, ".")))
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(crt_plan_content$plan$citation),
      hr(),
      p(strong("Implemented via: "), code(crt_plan_content$plan$backend)),
      verification_ui("crt_plan")
    )
  )
}

mod_crt_plan_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$new_seed, updateNumericInput(session, "seed", value = sample.int(.Machine$integer.max, 1)))
    fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", trim = TRUE, scientific = FALSE)
    int <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
    err <- function(res) div(class = "text-danger", res$message)
    notes_ui <- function(notes) if (length(notes)) div(class = "alert alert-warning small py-2 mt-2", lapply(notes, function(n) p(class = "mb-1", n)))
    box <- function(...) div(class = "alert alert-light border py-2 mt-2 mb-0", ...)

    plan_args <- reactive({
      req(input$outcome, input$m, input$add_one)
      eff <- if (identical(input$outcome, "binary")) list(p1 = pct_value(input, "p1"), p2 = pct_value(input, "p2"))
             else list(delta = input$delta, sd = input$sd)
      c(list(outcome = input$outcome), eff,
        list(alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), m = input$m, icc = input$icc,
             cv_size = .splan_num(input$cv_size, 0), add_one = switch(input$add_one, auto = NULL, yes = TRUE, no = FALSE),
             loss_people = .splan_num(pct_value(input, "loss_people", quiet = TRUE), 0),
             loss_clusters = .splan_num(pct_value(input, "loss_clusters", quiet = TRUE), 0),
             clusters_available = if (is.null(input$clusters_available) || is.na(input$clusters_available)) NULL else input$clusters_available))
    })
    plan <- reactive({
      a <- plan_args()
      tryCatch(list(ok = TRUE, value = do.call(calc_crt_plan, a)),
               error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })
    alloc <- reactive({
      if (!isTRUE(input$do_alloc)) return(NULL)
      pl <- plan()
      tryCatch({
        cl <- .crtp_parse_clusters(input$clusters)
        v <- calc_crt_plan_allocate(cl$labels, n_per_arm = if (isTRUE(pl$ok)) pl$value$clusters_per_arm else NULL,
                                    covariates = cl$covariates, strata = cl$strata, method = input$method,
                                    arms = c(trimws(input$arm1), trimws(input$arm2)), choose_first = isTRUE(input$choose_first),
                                    cutoff = .splan_num(pct_value(input, "cutoff", quiet = TRUE), 0.1), seed = input$seed)
        list(ok = TRUE, value = v)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$step1 <- renderUI({
      p <- plan(); if (!isTRUE(p$ok)) return(err(p))
      v <- p$value; i <- v$inputs
      box(sprintf("%s per arm if individuals were randomized (%s).", int(v$n_individual_per_arm),
                  if (i$outcome == "binary") sprintf("%s%% vs %s%%", fmt(100 * i$p1), fmt(100 * i$p2)) else sprintf("difference %s, SD %s", fmt(i$delta), fmt(i$sd))))
    })
    output$step2 <- renderUI({
      p <- plan(); if (!isTRUE(p$ok)) return(NULL)
      v <- p$value; i <- v$inputs
      box(sprintf("DE = 1 + (%s%d - 1) x %s = %s: a cluster of %d is worth %s people randomized individually.",
                  if (i$cv_size > 0) sprintf("(%s^2 + 1) x ", fmt(i$cv_size)) else "", as.integer(i$m), fmt(i$icc), fmt(v$design_effect, 4),
                  as.integer(i$m), fmt(i$m / v$design_effect)))
    })
    output$step3 <- renderUI({
      p <- plan(); if (!isTRUE(p$ok)) return(NULL)
      v <- p$value; i <- v$inputs
      box(tags$ul(class = "mb-0",
        tags$li(sprintf("%d clusters per arm analyzed%s: %s people per arm.", as.integer(v$clusters_per_arm_analyzed),
                        if (isTRUE(v$added_one)) " (one added for few clusters)" else "", int(v$people_analyzed_per_arm))),
        tags$li(strong(sprintf("Randomize %d clusters per arm (%d in all) and recruit %d people in each (%s in all).", as.integer(v$clusters_per_arm),
                               as.integer(v$clusters_total), as.integer(v$people_per_cluster), int(v$people_recruited_total))))),
        notes_ui(Filter(function(n) !grepl("^One cluster per arm", n), v$notes)))
    })
    output$step4 <- renderUI({
      a <- alloc(); if (is.null(a)) return(NULL); if (!isTRUE(a$ok)) return(err(a))
      v <- a$value; al <- attr(v, "allocation"); bal <- attr(v, "balance")
      by <- split(al$cluster, al$arm)
      tagList(
        box(p(class = "mb-1", sprintf("%d of %d clusters randomized: %s %d, %s %d (seed %s%s).", as.integer(v$n_randomized), as.integer(v$n_listed),
                                      v$arm_1, as.integer(v$n_arm_1), v$arm_2, as.integer(v$n_arm_2), format(v$seed, scientific = FALSE),
                                      if (v$method == "constrained") sprintf("; %s of %s allocations kept", int(v$accepted_allocations), int(v$checked_allocations)) else "")),
            tags$ul(class = "small mb-0", lapply(names(by), function(g) tags$li(strong(g), ": ", paste(by[[g]], collapse = ", ")))),
            if (!is.null(bal)) tags$table(class = "table table-sm small mt-2 mb-0 w-auto",
              tags$thead(tags$tr(tags$th("Mean of"), lapply(names(bal)[-1], tags$th))),
              tags$tbody(lapply(seq_len(nrow(bal)), function(r) tags$tr(tags$td(bal$covariate[r]), lapply(bal[r, -1], function(x) tags$td(fmt(x, 4)))))))),
        notes_ui(v$notes))
    })
    output$step5 <- renderUI({
      p <- plan(); if (!isTRUE(p$ok)) return(NULL)
      box(sprintf("Recruit %d people in each cluster so that about %d are analyzed. The recruiters should not choose who takes part once they know the arm.",
                  as.integer(p$value$people_per_cluster), as.integer(p$value$inputs$m)))
    })

    # the whole plan, for the summary, the study entry and the methods text
    result <- reactive({
      p <- plan(); if (!isTRUE(p$ok)) return(p)
      v <- p$value
      value <- unclass(v)
      a <- alloc()
      if (!is.null(a) && isTRUE(a$ok)) {
        av <- a$value
        value$allocation_method <- av$method
        value$clusters_randomized <- av$n_randomized
        value$allocation <- paste(sprintf("%s: %s", c(av$arm_1, av$arm_2),
                                          vapply(split(attr(av, "allocation")$cluster, attr(av, "allocation")$arm), paste, "", collapse = "; ")), collapse = " | ")
        value$inputs$seed <- av$seed
        value$notes <- unique(c(value$notes, av$notes))
      }
      list(ok = TRUE, value = do.call(new_ss_result, list(value)), plan = v, alloc = if (!is.null(a) && isTRUE(a$ok)) a$value else NULL)
    })
    methods_text <- function(res) {
      crt_plan_methods_text(res$plan, res$alloc,
                            recruit = if (isTRUE(input$do_people)) input$recruit else NULL,
                            consent = if (isTRUE(input$do_people)) input$consent else NULL,
                            source = trimws(paste0(input$icc_source, "")))
    }
    output$result <- renderUI({
      res <- result(); if (!isTRUE(res$ok)) return(err(res))
      v <- res$plan
      items <- list(
        sprintf("If individuals were randomized: %s per arm", int(v$n_individual_per_arm)),
        sprintf("Design effect: %s (ICC %s, %d analyzed per cluster)", fmt(v$design_effect, 4), fmt(v$inputs$icc), as.integer(v$inputs$m)),
        sprintf("Clusters: %d per arm analyzed; randomize %d per arm (%d in all)", as.integer(v$clusters_per_arm_analyzed), as.integer(v$clusters_per_arm), as.integer(v$clusters_total)),
        sprintf("People: recruit %d per cluster, %s in all; %s per arm analyzed", as.integer(v$people_per_cluster), int(v$people_recruited_total), int(v$people_analyzed_per_arm)),
        if (!is.null(res$alloc)) sprintf("Allocation: %s, seed %s", if (res$alloc$method == "constrained") "constrained randomization" else "balanced random order", format(res$alloc$seed, scientific = FALSE)))
      tags$ol(class = "mb-2", lapply(Filter(Negate(is.null), items), tags$li))
    })
    output$methods_text <- renderText({ res <- result(); req(isTRUE(res$ok)); methods_text(res) })

    study_capture_server(result, function() crt_plan_content$plan, justification_fn = methods_text)

    output$download_allocation <- downloadHandler(
      filename = function() "epidemiologysuite_cluster_trial_allocation.csv",
      content = function(file) {
        a <- alloc(); req(isTRUE(a$ok))
        utils::write.csv(attr(a$value, "allocation"), file, row.names = FALSE, na = "")
      })
  })
}
