# The guide's presentation since 1 Dec 2026 (docs/ui_teal_plan.md, phase 4; owner's choice (a)): a short "Type of task" step
# before the design questions, each option as a card (title, an example from community or hospital practice, the design it
# leads to), the answers so far as a numbered row with "Edit" on each, and a side panel with the classification of clinical
# research of Grimes & Schulz (Lancet 2002) with the current path marked. The decision tree itself (R/home_design_tree.R) is
# unchanged: the type-of-task step only answers its first question (root) for the tasks that are not a study design, so the
# free-text reader, the tests that walk the tree and every end point keep working.

# ---- the type-of-task step -------------------------------------------------------------------------------------------------
# root's options 1-9 are study designs (asked after "Plan a study"); 10-15 are other tasks, offered here directly.
.wizard_design_root_options <- 1:9
.wizard_task_question <- "Type of task"
.wizard_task_options <- function() {
  root <- design_nodes$root$options
  c(list(list(label = "Plan a study: identify its design and the sample size", root = NA_integer_)),
    lapply(10:15, function(i) list(label = root[[i]]$label, root = i)))
}

# ---- examples and the design each option leads to ----------------------------------------------------------------------------
# Illustrations only (not claims from a source). Keyed by node id and option position; "task" is the type-of-task step.
.wizard_examples <- list(
  task = list(
    `1` = c("A survey of anemia among adolescent girls, or a trial of a new wound dressing on a surgical ward.", "Study design questions follow"),
    `2` = c("A 2x2 table of food exposure and illness from an outbreak investigation.", "Analysis of existing data"),
    `3` = c("A block-randomized allocation list for a two-arm trial in three hospitals.", "Study logistics"),
    `4` = c("The analysis is fixed in advance as a chi-square test, and only its sample size is needed.", "Browse by test family"),
    `5` = c("A systematic review of trials of iron supplementation in pregnancy.", "Systematic or scoping review"),
    `6` = c("A household survey of immunization coverage, followed by interviews with mothers who declined vaccination.", "Mixed methods"),
    `7` = c("A series of patients with an unusual adverse reaction to a new drug.", "Case report or case series")),
  root = list(
    `1` = c("The prevalence of hypertension among adults in a district.", "Descriptive study"),
    `2` = c("Mortality with drug A compared with drug B, or smoking among cases compared with controls.", "Analytical or experimental study"),
    `3` = c("A score that predicts death within 30 days of admission with sepsis.", "Prediction model study"),
    `4` = c("A rapid malaria test compared with microscopy as the reference standard.", "Diagnostic accuracy study"),
    `5` = c("Two radiologists reading the same chest radiographs.", "Agreement (reliability) study"),
    `6` = c("Interviews with nurses on the barriers to hand hygiene.", "Qualitative study"),
    `7` = c("Pooling ten trials of a vaccine, or judging whether a further trial is needed.", "Meta-analysis"),
    `8` = c("Body mass index and blood pressure measured in schoolchildren.", "Correlation or regression study"),
    `9` = c("A scale validation, an animal experiment or a pilot study.", "Other designs")),
  allocation = list(
    `1` = c("Patients on a ward are randomly allocated to a new or the standard dressing.", "Randomized controlled trial"),
    `2` = c("Smokers and non-smokers identified in a community and followed up.", "Observational study"),
    `3` = c("One health center receives a training program and a neighboring center does not.", "Non-randomized controlled study"),
    `4` = c("Admissions for myocardial infarction before and after a state-wide smoking ban.", "Natural experiment")),
  selection_basis = list(
    `1` = c("Factory workers exposed and not exposed to silica dust, followed for tuberculosis.", "Cohort study"),
    `2` = c("Women with and without breast cancer, asked about earlier hormone use.", "Case-control study"),
    `3` = c("A household survey recording the drinking-water source and current diarrhea.", "Cross-sectional study")),
  exp_unit = list(
    `1` = c("Each patient is randomized to a treatment.", "Individually randomized trial"),
    `2` = c("Whole villages are randomized to a health education program.", "Cluster randomized trial"),
    `3` = c("Each patient receives both inhalers, one after the other with a washout.", "Crossover trial"))
)

# The design an option leads to: its own entry above, else the end point it reaches directly, else the design its answer sets.
.wizard_option_design <- function(node_id, i, opt) {
  ex <- .wizard_examples[[node_id]][[as.character(i)]]
  if (!is.null(ex)) return(ex[[2]])
  nxt <- if (is.character(opt$next_id)) design_nodes[[opt$next_id]] else NULL
  if (isTRUE(nxt$terminal)) return(nxt$design)
  d <- opt$set$design
  if (is.character(d) && length(d) == 1 && !identical(d, "none") && !is.null(design_cards[[d]]$title)) return(design_cards[[d]]$title)
  NULL
}

# One option as a card: the title, the example, the resulting design.
.wizard_option_card <- function(node_id, i, opt) {
  ex <- .wizard_examples[[node_id]][[as.character(i)]]
  design <- .wizard_option_design(node_id, i, opt)
  div(class = "wz-opt",
    div(class = "wz-opt-title", opt$label),
    if (!is.null(ex)) div(class = "wz-opt-example", "Example: ", ex[[1]]),
    if (!is.null(design)) div(class = "wz-opt-design", span(class = "badge wz-badge", design)))
}

# The question as cards (still one radio input, design_wizard_choice, so the tests and the keyboard work as before).
.render_wizard_cards <- function(node_id, question, options, values, help = NULL) {
  tagList(
    if (!is.null(help)) p(class = "text-muted", help),
    div(class = "wz-cards",
      radioButtons("design_wizard_choice", question, width = "100%",
                   choiceNames = unname(Map(function(o, v) .wizard_option_card(node_id, as.integer(v), o), options, values)),
                   choiceValues = as.list(as.character(values)), selected = character(0))))
}

# ---- the answers so far, and Edit ------------------------------------------------------------------------------------------
.wizard_max_edit <- 40L
.render_wizard_answers <- function(trace) {
  if (!length(trace)) return(NULL)
  div(class = "wz-answers", role = "list", `aria-label` = "Answers so far",
    lapply(seq_along(trace), function(i) {
      t <- trace[[i]]
      div(class = "wz-answer", role = "listitem",
        span(class = "wz-answer-n", paste0(i, ".")),
        span(class = "wz-answer-q", if (grepl("[?]$", t$question)) paste0(t$question, " ") else paste0(t$question, ": ")),
        span(class = "wz-answer-a fw-semibold", t$answer),
        if (!is.null(t$confidence)) span(class = "wz-answer-auto small text-muted",
          paste0(" (auto-suggested", if (!is.null(t$words)) paste0(" from \"", t$words, "\""), ", ", t$confidence, " confidence)")),
        if (i <= .wizard_max_edit) actionLink(paste0("design_wizard_edit_", i), "Edit", class = "wz-edit small ms-2",
                                              `aria-label` = paste("Edit answer", i)))
    }))
}

# Replay a list of answers from the start: the node reached, the trace and the flags the answers set. NULL if an answer no longer
# matches its question (it never should: the trace is made from the same tree).
.wizard_replay <- function(trace) {
  node_id <- if (length(trace) && identical(trace[[1]]$question, .wizard_task_question)) "task" else if (length(trace)) "root" else "task"
  flags <- list(); kept <- list()
  for (t in trace) {
    if (identical(node_id, "task")) {
      opts <- .wizard_task_options()
      j <- match(t$answer, vapply(opts, `[[`, "", "label")); if (is.na(j)) return(NULL)
      o <- opts[[j]]
      if (is.na(o$root)) { node_id <- "root" } else {
        ro <- design_nodes$root$options[[o$root]]
        for (nm in names(ro$set)) flags[[nm]] <- ro$set[[nm]]
        node_id <- if (is.function(ro$next_id)) ro$next_id(flags) else ro$next_id
      }
    } else {
      node <- design_nodes[[node_id]]
      if (is.null(node) || isTRUE(node$terminal) || !identical(node$question, t$question)) return(NULL)
      j <- match(t$answer, vapply(node$options, `[[`, "", "label")); if (is.na(j)) return(NULL)
      o <- node$options[[j]]
      for (nm in names(o$set)) flags[[nm]] <- o$set[[nm]]
      node_id <- if (is.function(o$next_id)) o$next_id(flags) else o$next_id
    }
    kept <- c(kept, list(t))
  }
  list(node_id = node_id, trace = kept, flags = flags)
}

# ---- the classification of clinical research (Grimes & Schulz 2002) ---------------------------------------------------------
.wizard_tree <- list(
  list(key = "experimental", label = "Experimental: the investigator assigns the exposure", depth = 1),
  list(key = "rct", label = "Randomized controlled trial", depth = 2),
  list(key = "nonrandom", label = "Non-randomized controlled trial", depth = 2),
  list(key = "observational", label = "Observational: the investigator does not assign the exposure", depth = 1),
  list(key = "analytical", label = "Analytical: with a comparison group", depth = 2),
  list(key = "cohort", label = "Cohort: from exposure to outcome", depth = 3),
  list(key = "case_control", label = "Case-control: from outcome back to exposure", depth = 3),
  list(key = "cross_sectional", label = "Cross-sectional: both at one point in time", depth = 3),
  list(key = "descriptive", label = "Descriptive: no comparison group", depth = 2)
)

# The branches of the classification that the answers so far have taken.
.wizard_tree_path <- function(trace) {
  ans <- function(q) { for (t in trace) if (identical(t$question, q)) return(t$answer); NULL }
  idx <- function(node_id) { a <- ans(design_nodes[[node_id]]$question); if (is.null(a)) NA_integer_ else match(a, vapply(design_nodes[[node_id]]$options, `[[`, "", "label")) }
  path <- character()
  root_a <- ans(design_nodes$root$question)
  task_a <- ans(.wizard_task_question)
  root_i <- if (!is.null(root_a)) match(root_a, vapply(design_nodes$root$options, `[[`, "", "label")) else if (!is.null(task_a)) match(task_a, vapply(design_nodes$root$options, `[[`, "", "label")) else NA_integer_
  if (identical(root_i, 1L) || identical(root_i, 15L)) return(c("observational", "descriptive"))
  a <- idx("allocation")
  if (identical(a, 1L)) return(c("experimental", "rct"))
  if (identical(a, 3L)) return(c("experimental", "nonrandom"))
  if (identical(a, 4L)) return(c("observational", "analytical"))
  if (identical(a, 2L)) {
    path <- "observational"
    s <- idx("selection_basis")
    if (is.na(s)) return(path)
    if (s == 8L) return(path)   # ecological: groups, not people
    path <- c(path, "analytical")
    if (s %in% c(1L, 5L, 9L, 10L, 12L)) path <- c(path, "cohort")
    else if (s %in% c(2L, 4L)) path <- c(path, "case_control")
    else if (s == 3L) path <- c(path, "cross_sectional")
  }
  path
}

.render_wizard_tree <- function(trace) {
  path <- .wizard_tree_path(trace)
  current <- if (length(path)) path[[length(path)]] else NULL
  div(class = "wz-tree",
    h6(class = "mb-2", "Classification of the study design"),
    tags$ul(class = "list-unstyled mb-2",
      tags$li(class = if (length(path)) "wz-tree-on" else NULL, "Clinical research"),
      lapply(.wizard_tree, function(n) tags$li(
        class = paste0("wz-tree-d", n$depth, if (n$key %in% path) " wz-tree-on", if (identical(n$key, current)) " wz-tree-current"),
        `aria-current` = if (identical(n$key, current)) "step" else NULL,
        n$label))),
    if (!length(path) && length(trace)) p(class = "small text-muted mb-1", "The answers so far do not place the study in this classification (for example a diagnostic accuracy, agreement or prediction study)."),
    p(class = "small text-muted mb-0",
      "Based on the classification of Grimes and Schulz (Lancet, 2002): Grimes DA, Schulz KF. An overview of clinical research: the lay of ",
      "the land. Lancet 2002;359:57-61. doi:10.1016/S0140-6736(02)07283-5 (abstract read; the full text was not available)."))
}

wizard_steps_css <- "
.wz-cards .shiny-options-group { display: grid; gap: .5rem; }
.wz-cards .form-check, .wz-cards .radio { position: relative; border: 1px solid var(--bs-border-color); border-radius: .5rem; padding: .6rem .8rem; margin: 0; background: var(--bs-body-bg); }
.wz-cards .form-check:hover, .wz-cards .radio:hover { border-color: var(--bs-primary); }
.wz-cards .form-check:has(input:checked), .wz-cards .radio:has(input:checked) { border-color: var(--bs-primary); background: var(--app-tint); box-shadow: inset 4px 0 0 var(--bs-primary); }
.wz-cards .radio label, .wz-cards .form-check label { display: flex; align-items: flex-start; gap: .7rem; width: 100%; margin: 0; cursor: pointer; padding-left: 0; }
.wz-cards input[type=radio] { flex: 0 0 auto; margin: .3rem 0 0 0 !important; position: static !important; float: none !important; }
.wz-cards label > span { flex: 1 1 auto; min-width: 0; }
.wz-opt-title { font-weight: 600; }
.wz-opt-example { font-size: .85rem; color: var(--bs-secondary-color); margin-top: .15rem; }
.wz-badge { background: var(--app-tint); color: var(--bs-body-color); border: 1px solid var(--app-border); font-weight: 500; margin-top: .3rem; white-space: normal; text-align: left; }
.wz-answers { border-left: 3px solid var(--bs-primary); padding: .3rem .8rem; margin-bottom: 1rem; background: var(--bs-tertiary-bg); }
.wz-answer { padding: .15rem 0; font-size: .9rem; }
.wz-answer-n { font-weight: 700; margin-right: .3rem; }
.wz-answer-q { color: var(--bs-secondary-color); }
.wz-tree { border: 1px solid var(--bs-border-color); border-radius: .5rem; padding: .8rem; font-size: .88rem; position: sticky; top: 4.5rem; }
.wz-tree li { padding: .12rem .3rem; border-radius: .25rem; color: var(--bs-secondary-color); }
.wz-tree li.wz-tree-on { color: var(--bs-body-color); font-weight: 600; }
.wz-tree li.wz-tree-current { background: var(--app-tint); box-shadow: inset 3px 0 0 var(--bs-primary); }
.wz-tree .wz-tree-d1 { margin-left: .8rem; } .wz-tree .wz-tree-d2 { margin-left: 1.6rem; } .wz-tree .wz-tree-d3 { margin-left: 2.4rem; }
.wz-tree-phone summary { cursor: pointer; font-weight: 600; }
"
