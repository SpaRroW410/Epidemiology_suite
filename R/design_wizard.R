# "Which calculator?" guided wizard (docs/design_identification_algorithm.md).
# Walks the flat node registry in home_design_tree.R one question at a time,
# showing the reasoning trace as it goes, and ends either on a jump button
# into a built module (reusing the same nav_select()/updateRadioButtons()
# mechanism as the Home finders) or an honest "not yet built" note.
#
# Same non-idiomatic pattern as home_finder.R: plain UI-building + server
# logic, not a Shiny module, because it needs to jump the top-level navbar
# and update another module's input from the root session.

design_wizard_body <- function() {
  tagList(
    p(paste(
      "Answer the questions below about the study; the guide then suggests",
      "an appropriate calculator and shows its reasoning at each step, so",
      "that it can be checked. It only suggests: nothing is decided without",
      "being shown, and the guide can be restarted at any point if a question does not fit the study."
    )),
    div(class = "card card-body bg-body-tertiary mb-3",
      p(class = "small text-muted",
        paste("Optional: describe the study in one or two sentences. The answers",
              "that can be inferred with confidence are filled in below, and the",
              "guide stops at the first question that cannot be; check the",
              "filled-in answers and continue from there. The reader is",
              "keyword-based, not a language model: it never guesses a final",
              "answer and skips only the questions it can answer with confidence.")),
      textAreaInput("design_wizard_freetext", NULL, rows = 4, width = "100%", resize = "vertical",
                    placeholder = "e.g. \"We compared cases and controls, individually matched, for exposure to pesticide.\""),
      actionButton("design_wizard_parse", "Suggest from this text", class = "btn-outline-primary btn-sm")
    ),
    tags$style(HTML(wizard_steps_css)),
    # one question at a time, the answers so far above it, and the classification of the design beside it (under it on a phone,
    # folded); docs/ui_teal_plan.md, phase 4
    div(class = "row g-3",
      div(class = "col-lg-8",
        uiOutput("design_wizard_objectives"),
        uiOutput("design_wizard_trace"),
        uiOutput("design_wizard_body"),
        div(class = "d-lg-none mt-3", tags$details(class = "wz-tree-phone", tags$summary("Classification of the study design"),
                                                   div(class = "mt-2", uiOutput("design_wizard_tree_phone"))))),
      div(class = "col-lg-4 d-none d-lg-block", uiOutput("design_wizard_tree")))
  )
}

design_wizard_server <- function(input, output, session) {
  # the guide starts with the type of task (R/design_wizard_steps.R); "root" is the tree's first design question
  state <- reactiveValues(node_id = "task", trace = list(), flags = list(), history = list(), objectives = list())
  # one step back: every move first saves where the user was
  remember <- function() {
    state$history <- c(state$history, list(list(node_id = state$node_id, trace = state$trace, flags = state$flags)))
  }

  observeEvent(input$design_wizard_parse, {
    remember()
    res <- walk_free_text(input$design_wizard_freetext)
    state$node_id <- res$node_id
    state$trace <- res$trace
    state$flags <- res$flags
    # nothing recognised: say so, instead of leaving the guide as it was (a research question such as "determinants of ... among
    # youth" names no design; ROADMAP: expanding the free-text reader)
    state$parse_note <- if (isTRUE(res$flags$not_a_study)) "not_a_study"
                        else if (!is.null(res$flags$ambiguous)) "choose"
                        else if (length(res$trace) == 0 && !is.null(input$design_wizard_freetext) && nzchar(trimws(input$design_wizard_freetext))) "none"
                        else NULL
  }, ignoreInit = TRUE)

  output$design_wizard_trace <- renderUI({
    if (identical(state$parse_note, "choose")) return(.render_rq_choices(state$flags$ambiguous))
    if (identical(state$parse_note, "not_a_study")) {
      return(div(class = "alert alert-info small", role = "status",
        p(class = "mb-1", strong("This looks like a practice guideline or a statement, not a study: it has no sample size to plan.")),
        p(class = "mb-0", "A guideline, a consensus or position statement and an editorial summarize evidence; they do not enroll participants. ",
          "If you are planning a study about guidelines (for example, how often they are followed), describe that study's design, ",
          "or answer the questions below.")))
    }
    if (identical(state$parse_note, "none")) {
      return(div(class = "alert alert-warning small", role = "status",
        p(class = "mb-1", strong("Nothing in this description could be matched to a study design yet.")),
        p(class = "mb-1", "The reader looks for words about the design (survey, prevalence, cohort, case-control, trial, compare, ",
          "before and after, ...) and the outcome (a proportion, a mean, time to an event). A research question that names only the topic, ",
          "such as \"determinants of ... among ...\", does not say which design you plan."),
        p(class = "mb-0", "Answer the questions below instead, or add a few words, for example: \"cross-sectional survey of the prevalence of ... ",
          "and the factors associated with it\".")))
    }
    conflict <- state$flags$conflict
    warnings <- state$flags$warnings
    if (length(state$trace) == 0 && is.null(conflict) && !length(warnings)) return(NULL)
    tagList(
      .render_wizard_answers(state$trace),
      # the description fits two answers of the next question: say which words point where, and let the user choose (FIND-18)
      if (!is.null(conflict)) {
        opts <- design_nodes[[conflict$node_id]]$options
        div(class = "alert alert-info small", role = "status",
          p(class = "mb-1", strong("Your description fits more than one answer to the question below:")),
          tags$ul(class = "mb-1", lapply(seq_along(conflict$words), function(i)
            tags$li(paste0("\"", conflict$words[[i]], "\" suggests: ", opts[[conflict$options[[i]]]]$label)))),
          p(class = "mb-0", "Choose the one that describes how your study is run."))
      },
      # warnings that ask, never a silent change of the route (FIND-19)
      if (length(warnings)) div(class = "alert alert-warning small", role = "status",
        p(class = "mb-1", strong("Please check:")),
        tags$ul(class = "mb-0", lapply(warnings, tags$li)))
    )
  })

  pubmed_builder_server(input, output, session, reactive({
    node <- design_nodes[[state$node_id]]
    if (isTRUE(node$terminal)) .design_card_key(node, state$flags) else NULL
  }))

  output$design_wizard_body <- renderUI({
    can_back <- length(state$history) > 0
    if (identical(state$node_id, "task")) return(.render_wizard_task(can_back))
    node <- design_nodes[[state$node_id]]
    if (isTRUE(node$terminal)) .render_design_terminal(node, state$flags, can_back) else .render_design_question(node, can_back)
  })
  output$design_wizard_tree <- renderUI(.render_wizard_tree(state$trace))
  output$design_wizard_tree_phone <- renderUI(.render_wizard_tree(state$trace))

  observeEvent(input$design_wizard_next, {
    req(input$design_wizard_choice)
    if (identical(state$node_id, "task")) {
      # the type of task: "Plan a study" goes on to the design questions; the other tasks answer the tree's first question
      t <- .wizard_task_options()[[as.integer(input$design_wizard_choice)]]
      req(t)
      remember()
      state$parse_note <- NULL
      state$trace <- c(state$trace, list(list(question = .wizard_task_question, answer = t$label)))
      if (is.na(t$root)) { state$node_id <- "root"; return() }
      opt <- design_nodes$root$options[[t$root]]
      for (nm in names(opt$set)) state$flags[[nm]] <- opt$set[[nm]]
      state$node_id <- if (is.function(opt$next_id)) opt$next_id(state$flags) else opt$next_id
      return()
    }
    node <- design_nodes[[state$node_id]]
    req(!isTRUE(node$terminal))
    opt <- node$options[[as.integer(input$design_wizard_choice)]]

    if (!is.null(opt$set)) {
      for (nm in names(opt$set)) state$flags[[nm]] <- opt$set[[nm]]
    }
    remember()
    state$parse_note <- NULL
    state$trace <- c(state$trace, list(list(question = node$question, answer = opt$label)))
    state$node_id <- if (is.function(opt$next_id)) opt$next_id(state$flags) else opt$next_id
  }, ignoreInit = TRUE)

  observeEvent(input$design_wizard_back, {
    n <- length(state$history)
    req(n > 0)
    prev <- state$history[[n]]
    state$history <- state$history[-n]
    state$node_id <- prev$node_id
    state$trace <- prev$trace
    state$flags <- prev$flags
  }, ignoreInit = TRUE)

  observeEvent(input$design_wizard_restart, {
    state$parse_note <- NULL
    state$node_id <- "task"
    state$trace <- list()
    state$flags <- list()
    state$history <- list()
    updateTextAreaInput(session, "design_wizard_freetext", value = "")
  }, ignoreInit = TRUE)

  observeEvent(input$design_wizard_study_add, {
    node <- design_nodes[[state$node_id]]
    req(isTRUE(node$terminal))
    key <- .terminal_catalog_key(node, state$flags)
    entry <- if (!is.null(key)) catalog_entry(key) else NULL
    calc <- if (!is.null(entry) && isTRUE(entry$built)) paste0(entry$nav_target, ": ", entry$label) else NULL
    e <- study_design_entry(node$design, state$trace, calc)
    session$sendCustomMessage("study_add", list(study = input$design_wizard_study_add$study, entry = e, summary = study_entry_summary(e)))
  }, ignoreInit = TRUE)

  observeEvent(input$design_wizard_jump, {
    node <- design_nodes[[state$node_id]]
    .design_wizard_go(session, .terminal_catalog_key(node, state$flags))
  }, ignoreInit = TRUE)

  # Cluster-randomised paths: the per-arm n from the matched module still
  # needs inflating, so offer the two modules that do that.
  observeEvent(input$design_wizard_jump_deff, {
    .design_wizard_go(session, "cluster_deff")
  }, ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_crt, .design_wizard_go(session, "crt_icc"), ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_crt_plan, .design_wizard_go(session, "crt_plan"), ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_rank, {
    node <- design_nodes[[state$node_id]]
    .design_wizard_go(session, .rank_alternative(.terminal_catalog_key(node, state$flags)))
  }, ignoreInit = TRUE)
  # a determinants question: the user picks the design (.rq_routes); the guide continues from there
  for (r in names(.rq_routes)) local({
    route <- r
    observeEvent(input[[paste0("design_wizard_rq_", route)]], {
      remember()
      answers <- .rq_routes[[route]]$answers
      if (route == "survey" && grepl("\\blevels?\\b|\\bscores?\\b|\\bconcentrations?\\b|\\bmean\\b|average", if (is.null(input$design_wizard_freetext)) "" else input$design_wizard_freetext, ignore.case = TRUE)) answers <- c(1, 2)
      w <- .walk_answers(answers, state$flags[intersect(names(state$flags), c("determinants", "population"))])
      state$node_id <- w$node_id; state$trace <- w$trace; state$flags <- w$flags
      state$parse_note <- NULL
    }, ignoreInit = TRUE)
  })

  # Edit an earlier answer: go back to that question with the answers before it (the later ones are dropped)
  for (i in seq_len(.wizard_max_edit)) local({
    k <- i
    observeEvent(input[[paste0("design_wizard_edit_", k)]], {
      req(length(state$trace) >= k)
      keep <- state$flags[intersect(names(state$flags), c("determinants", "population"))]   # what the free-text reader noted
      r <- .wizard_replay(state$trace[seq_len(k - 1)])
      req(r)
      remember()
      state$parse_note <- NULL
      state$node_id <- r$node_id; state$trace <- r$trace; state$flags <- c(r$flags, keep[setdiff(names(keep), names(r$flags))])
    }, ignoreInit = TRUE)
  })
  # from the design questions back to the type of task (for the tasks that are not a study design)
  observeEvent(input$design_wizard_to_task, {
    remember()
    state$parse_note <- NULL
    state$node_id <- "task"; state$trace <- list(); state$flags <- list()
  }, ignoreInit = TRUE)

  # FIND-13: a study has several objectives, each with its own design: save this one, then answer the questions again for the next
  .max_objectives <- 12L
  observeEvent(input$design_wizard_objective_add, {
    node <- design_nodes[[state$node_id]]
    req(isTRUE(node$terminal), length(state$objectives) < .max_objectives)
    key <- .terminal_catalog_key(node, state$flags)
    state$objectives <- c(state$objectives, list(list(design = node$design, key = key, trace = state$trace)))
    state$parse_note <- NULL; state$node_id <- "task"; state$trace <- list(); state$flags <- list(); state$history <- list()
    updateTextAreaInput(session, "design_wizard_freetext", value = "")
  }, ignoreInit = TRUE)
  observeEvent(input$design_wizard_objectives_clear, state$objectives <- list(), ignoreInit = TRUE)
  # all the objectives into a study at once, each as a design choice with the answers that led to it (FIND-13 follow-up)
  observeEvent(input$design_wizard_objectives_study_add, {
    req(length(state$objectives))
    for (o in state$objectives) {
      entry <- if (!is.null(o$key)) catalog_entry(o$key) else NULL
      calc <- if (!is.null(entry) && isTRUE(entry$built)) paste0(entry$nav_target, ": ", entry$label) else NULL
      e <- study_design_entry(o$design, if (is.null(o$trace)) list() else o$trace, calc)
      session$sendCustomMessage("study_add", list(study = input$design_wizard_objectives_study_add$study, entry = e,
                                                  summary = study_entry_summary(e)))
    }
  }, ignoreInit = TRUE)
  output$design_wizard_objectives <- renderUI(.render_objectives(state$objectives))
  for (i in seq_len(.max_objectives)) local({
    k <- i
    observeEvent(input[[paste0("design_wizard_objective_go_", k)]], {
      o <- state$objectives[[k]]
      req(!is.null(o$key))
      .design_wizard_go(session, o$key)
    }, ignoreInit = TRUE)
    observeEvent(input[[paste0("design_wizard_objective_rm_", k)]], {
      if (k <= length(state$objectives)) state$objectives <- state$objectives[-k]
    }, ignoreInit = TRUE)
  })

  # research questions: the association part, and the design effect for a population named by place (.render_research_question_notes())
  rq_key <- function() .terminal_catalog_key(design_nodes[[state$node_id]], state$flags)
  observeEvent(input$design_wizard_jump_assoc_two, .design_wizard_go(session, .rq_assoc_keys(rq_key())[["two"]]), ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_assoc_reg, .design_wizard_go(session, .rq_assoc_keys(rq_key())[["reg"]]), ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_pop_deff, .design_wizard_go(session, "cluster_deff"), ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_pop_plan, .design_wizard_go(session, "survey_plan"), ignoreInit = TRUE)
  observeEvent(input$design_wizard_jump_glmm, {
    .design_wizard_go(session, if (identical(state$flags$outcome, "binary")) "glmm_binary" else "glmm_lmm_continuous")
  }, ignoreInit = TRUE)
}

# The objectives saved so far in this guide session (FIND-13).
.render_objectives <- function(objectives) {
  if (!length(objectives)) return(NULL)
  div(class = "card card-body mb-3", role = "region", `aria-label` = "Objectives of your study",
    p(class = "mb-2", strong("Objectives of your study so far")),
    tags$ol(class = "mb-2", lapply(seq_along(objectives), function(i) {
      o <- objectives[[i]]
      entry <- if (!is.null(o$key)) catalog_entry(o$key) else NULL
      tags$li(
        o$design, " ",
        if (!is.null(entry) && isTRUE(entry$built))
          actionButton(paste0("design_wizard_objective_go_", i), paste("Go to:", entry$nav_target), class = "btn-light btn-sm"),
        " ", actionButton(paste0("design_wizard_objective_rm_", i), "Remove", class = "btn-link btn-sm"))
    })),
    div(class = "small text-muted", "Plan each objective, use the largest sample size, and add each to your study in Studies."),
    div(class = "study-add d-flex flex-wrap gap-2 align-items-center mt-2",
      tags$label(class = "small mb-0", `for` = "design_wizard_objectives_study_target", "Add all the objectives to"),
      tags$select(id = "design_wizard_objectives_study_target", class = "form-select form-select-sm study-target w-auto"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
                  onclick = "esStudies.request('design_wizard_objectives_study_add', this.previousElementSibling.value);", "Add all")),
    actionButton("design_wizard_objectives_clear", "Clear the list", class = "btn-link btn-sm"))
}

.render_design_question <- function(node, can_back = FALSE) {
  # the tree's first question shows the study designs; the other tasks are offered in the type-of-task step
  idx <- if (identical(node$id, "root")) .wizard_design_root_options else seq_along(node$options)
  tagList(
    .render_wizard_cards(node$id, node$question, node$options[idx], idx, node$help),
    if (identical(node$id, "root")) p(class = "small text-muted",
      "For a task that is not a study design (existing counts, study logistics, a review, mixed methods, a case report), ",
      actionLink("design_wizard_to_task", "return to the type of task"), "."),
    if (can_back) tagList(actionButton("design_wizard_back", "Back", class = "btn-outline-secondary"), " "),
    actionButton("design_wizard_next", "Next", class = "btn-primary"),
    tagList(" ", actionButton("design_wizard_restart", "Start over", class = "btn-link"))
  )
}

.render_wizard_task <- function(can_back = FALSE) {
  opts <- .wizard_task_options()
  tagList(
    .render_wizard_cards("task", "What is the task?", opts, seq_along(opts),
                         "Planning a study leads to the design questions. The other tasks lead directly to their tools."),
    if (can_back) tagList(actionButton("design_wizard_back", "Back", class = "btn-outline-secondary"), " "),
    actionButton("design_wizard_next", "Next", class = "btn-primary")
  )
}

.terminal_catalog_key <- function(node, flags) {
  if (is.function(node$catalog_key)) node$catalog_key(flags) else node$catalog_key
}

.design_wizard_go <- function(session, key) {
  req(key)
  entry <- catalog_entry(key)
  req(entry)
  catalog_open(session, entry)
}

# Terminals that already account for clustering themselves -- no need to
# tell the user to inflate their n afterwards.
.cluster_aware_keys <- c("crt_icc", "crt_k", "crt_plan", "cluster_deff", "cluster_deff_calc", "cluster_deff_variable", "cluster_survey",
                         "cluster_pps_optimal", "stepped_wedge_normal",
                         "glmm_lmm_continuous", "glmm_binary", "multilevel_three_level")

# The rank-based counterpart of a means design, offered when the outcome is summarised by a median and IQR.
.rank_alternative <- function(key) {
  if (is.null(key)) return(NULL)
  switch(key,
    means_two_indep = , means_two_indep_unequal_n = , means_welch = "wilcoxon_rank_sum",
    means_two_dep = , means_single = "wilcoxon_signed_rank",
    means_k = "kruskal_wallis",
    NULL)
}

# The designs a determinants question can mean (docs/design_identification_algorithm.md: show them, let the user choose), with the guide's
# answers from the root that lead to each.
.rq_routes <- list(
  survey = list(label = "A survey of a population now (cross-sectional)",
                when = "You will study a sample of the population once, measuring the outcome and the possible factors together. The usual design for \"determinants of ... in the youth of a city\".",
                answers = c(1, 1)),
  case_control = list(label = "Cases compared with people without the condition (case-control)",
                      when = "You start from people who have the outcome and people who do not, and look back at their exposures. Suitable for rare outcomes.",
                      answers = c(2, 2, 2)),
  cohort = list(label = "People followed over time (cohort)",
                when = "You start from people with and without the exposures and follow them until the outcome appears.",
                answers = c(2, 2, 1)),
  prediction = list(label = "A model to predict who will have the outcome (prediction model)",
                    when = "The aim is a score or model that predicts the outcome for an individual, not the role of each factor.",
                    answers = c(3)),
  # more starting points for the other ambiguous phrases (.free_text_ambiguities, FIND-12); each ends at a question or a calculator
  incidence = list(label = "How common new cases are (an incidence rate)",
                   when = "One group, and you want the rate of new cases with a stated precision.",
                   answers = c(1, 3)),
  compare = list(label = "Two groups compared",
                 when = "You compare an outcome between two groups (for example exposed and not exposed, or treated and not treated). The next questions ask how the groups arise and what the outcome is.",
                 answers = c(2)),
  cox = list(label = "Time to the event related to a factor (Cox regression)",
             when = "The outcome is the time until an event and you want the hazard ratio for a factor, adjusted for others if needed.",
             answers = c(8, 6)),
  corr = list(label = "Two measured variables (correlation or regression)",
              when = "Both are measurements on each person, and you want the strength of their relationship, or a regression of one on the other(s).",
              answers = c(8)),
  dx = list(label = "How well a test finds the disease (diagnostic accuracy)",
            when = "A screening test is compared with a reference standard: sensitivity, specificity, predictive values.",
            answers = c(4))
)
.render_rq_choices <- function(id = "determinants") {
  a <- .free_text_ambiguities[[id]]
  routes <- if (is.null(a)) names(.rq_routes)[1:4] else a$routes
  div(class = "card card-body mb-3", role = "group", `aria-label` = "Which design is your study?",
    if (is.null(a)) p(class = "mb-2", strong("Your question asks about determinants or risk factors. "), info_tip("determinants"), " ",
      "That can mean different designs, and the sample size depends on which. Choose the one you plan:")
    else p(class = "mb-2", strong("The description does not say which design you plan. "), a$intro),
    lapply(routes, function(r) {
      x <- .rq_routes[[r]]
      div(class = "mb-2",
          actionButton(paste0("design_wizard_rq_", r), x$label, class = "btn-outline-primary btn-sm text-start"),
          div(class = "small text-muted mt-1", x$when))
    }))
}

# A survey reached from a research question (R/design_free_text.R, .free_text_flags()): the estimate is only part of the answer.
.rq_estimate_keys <- c("proportion_single_precision", "means_single_precision", "cluster_survey")
.rq_assoc_keys <- function(key) {
  if (identical(key, "means_single_precision")) c(two = "means_two_indep", reg = "regression_r2")
  else c(two = "proportion_two_indep", reg = "logistic_binary_adjusted")
}
.render_research_question_notes <- function(key, flags) {
  if (is.null(key) || !key %in% .rq_estimate_keys) return(NULL)
  assoc <- .rq_assoc_keys(key)
  tagList(
    if (isTRUE(flags$determinants)) div(class = "alert alert-info small",
      p(strong("Your question also asks what is associated with the outcome (its determinants or risk factors). "),
        "The calculator below gives the sample size for how common the outcome is (or its average). The associations need a sample size ",
        "of their own: for one factor at a time, a comparison of two groups (for example users and non-users); for several factors together, ",
        "a multiple regression", info_tip("logistic_regression"), ". Plan each, use the largest, and add each to your study."),
      actionButton("design_wizard_jump_assoc_two", paste("Go to:", catalog_entry(assoc[["two"]])$label), class = "btn-light btn-sm"), " ",
      actionButton("design_wizard_jump_assoc_reg", paste("Go to:", catalog_entry(assoc[["reg"]])$label), class = "btn-light btn-sm")),
    if (isTRUE(flags$population) && !key %in% c("cluster_survey", "survey_plan")) div(class = "alert alert-info small",
      p(strong("The population is named by a place or setting. "), info_tip("cluster_sampling"), " ",
        "If you will select clusters (wards, villages, schools, colleges ...) and then people within them, rather than people from one list, ",
        "multiply the sample size by the design effect (most commonly taken as 1.5 or 2 when nothing is known), or calculate the design ",
        "effect from the variance between clusters. The Survey Sampling Plan does it in order: this sample size, the design effect, ",
        "the number of clusters, which clusters (PPS), and the households and people to interview."),
      actionButton("design_wizard_jump_pop_plan", "Go to: Survey Sampling Plan", class = "btn-light btn-sm"), " ",
      actionButton("design_wizard_jump_pop_deff", "Go to: Cluster / Design Effect", class = "btn-light btn-sm"))
  )
}

.render_design_terminal <- function(node, flags, can_back = FALSE) {
  key <- .terminal_catalog_key(node, flags)
  entry <- if (!is.null(key)) catalog_entry(key) else NULL

  body <- if (!is.null(entry) && isTRUE(entry$built)) {
    tagList(
      if (!is.null(entry$answers) && !is.na(entry$answers)) p(class = "text-muted", entry$answers),
      actionButton("design_wizard_jump", paste("Go to:", entry$nav_target), class = "btn-success")
    )
  } else if (!isTRUE(node$guidance)) {
    div(class = "alert alert-warning",
        p(strong("Not yet built in this app.")),
        if (!is.null(node$would_use)) p("What it needs: ", code(node$would_use)),
        if (!is.null(node$citation) && !identical(node$citation, "-")) p(class = "text-muted small", node$citation),
        p("This item is tracked, with what would unblock it, in the project's list of open items (", code("docs/PENDING.md"), ")."))
  }

  tagList(
    h4(node$design),
    if (!is.null(node$note)) div(class = "alert alert-info small", node$note),
    if (isTRUE(flags$cluster) && !any(key %in% .cluster_aware_keys)) div(class = "alert alert-info small",
      p(paste(
        "This was reached via a cluster-randomized design. The calculator below",
        "returns the n for individually randomized subjects. For the number of clusters per arm use the",
        "Cluster Randomized Trial calculator; or inflate n by the design effect, DEFF = 1 + (m - 1) x ICC",
        "(or the unequal-cluster-size version); or simulate the mixed-model analysis directly.")),
      actionButton("design_wizard_jump_crt", "Go to: Cluster Randomized Trial (clusters per arm)", class = "btn-primary btn-sm"),
      " ",
      actionButton("design_wizard_jump_crt_plan", "Go to: Cluster Trial Plan (step by step)", class = "btn-light btn-sm"),
      " ",
      actionButton("design_wizard_jump_deff", "Go to: Cluster / Design Effect", class = "btn-light btn-sm"),
      " ",
      actionButton("design_wizard_jump_glmm", "Go to: Monte Carlo Mixed Models", class = "btn-light btn-sm")),
    if (identical(flags$summary, "median") && !is.null(.rank_alternative(key))) div(class = "alert alert-info small",
      p(strong("Your outcome is summarized by a median and IQR. "),
        "Either estimate a mean and SD from them and use the calculator below (Wan et al. 2014: mean = (q1 + median + q3) / 3,",
        "SD = IQR / 1.35 for a large sample; the Means calculator has a converter under its design list), or, for a clearly skewed",
        "outcome, plan the rank-based test instead."),
      actionButton("design_wizard_jump_rank", paste("Go to:", catalog_entry(.rank_alternative(key))$label), class = "btn-outline-primary btn-sm")),
    .render_research_question_notes(key, flags),
    body,
    # planning notes for the design (R/design_cards.R): fallback, threats, reporting guideline; sourced or marked as a suggestion
    .render_design_card(.design_card_key(node, flags)),
    # a PubMed search for studies of this design (R/pubmed_search.R): published filters where they exist, labelled
    .render_pubmed_builder(.design_card_key(node, flags)),
    # Studies (R/mod_studies.R): keep this design choice, with the answers that led to it, in a study
    div(class = "study-add d-flex flex-wrap gap-2 align-items-center mt-3",
      tags$label(class = "small mb-0", `for` = "design_wizard_study_target", "Add this design choice to"),
      tags$select(id = "design_wizard_study_target", class = "form-select form-select-sm study-target w-auto"),
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
                  onclick = "esStudies.request('design_wizard_study_add', this.previousElementSibling.value);", "Add")),
    br(),
    actionButton("design_wizard_objective_add", "Save as an objective and plan another", class = "btn-outline-primary btn-sm"),
    " ",
    if (can_back) tagList(actionButton("design_wizard_back", "Back one question", class = "btn-outline-secondary btn-sm"), " "),
    actionButton("design_wizard_restart", "Start over / this is not my design", class = "btn-link")
  )
}
