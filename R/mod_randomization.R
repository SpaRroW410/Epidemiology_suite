# Study planning: Randomization List module (ROADMAP Track B2, item 14):
# Calculate / Formula-Help / Reference sub-tabs, design-radio contract as in mod_rate.R
# (docs/SDD.md #8). "block": permuted blocks; "simple": unrestricted; "stratified":
# permuted blocks within strata. The list is reproducible from the seed.

randomization_meta <- list(
  id = "randomization",
  nav_title = "Randomization List"
)

# "4, 6" / "4 6" / "4;6" -> c(4, 6); NULL for blank.
.rand_parse_numbers <- function(x) {
  x <- trimws(x)
  if (is.null(x) || !nzchar(x)) return(NULL)
  v <- suppressWarnings(as.numeric(strsplit(x, "[,;[:space:]]+")[[1]]))
  if (anyNA(v)) stop("Enter numbers separated by commas, for example 4, 6.")
  v
}
# Minimization: "sex, age" header then one line per participant -> data frame
.rand_parse_factors <- function(x) {
  lines <- trimws(strsplit(if (is.null(x)) "" else x, "\n")[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) < 2) stop("Give a header line with the factor names and at least one participant.")
  cells <- lapply(strsplit(lines, "[,;\t]"), trimws)
  k <- length(cells[[1]])
  if (any(lengths(cells) != k)) stop(sprintf("Every line needs %d entries, one per factor (as in the header line).", k))
  fx <- as.data.frame(do.call(rbind, cells[-1]), stringsAsFactors = FALSE)
  names(fx) <- make.unique(cells[[1]])
  fx
}
.rand_min_example <- paste(c("sex, age group, site", "F, <50, A", "M, 50+, B", "F, 50+, A", "F, <50, B", "M, <50, A", "M, 50+, A",
                             "F, 50+, B", "M, <50, B", "F, <50, A", "F, 50+, B", "M, 50+, A", "M, <50, B"), collapse = "\n")
# Clusters: one per line, optionally "name, stratum"
.rand_parse_clusters <- function(x) {
  lines <- trimws(strsplit(if (is.null(x)) "" else x, "\n")[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) < 2) stop("Give at least two clusters, one per line.")
  parts <- lapply(strsplit(lines, "[,;\t]"), trimws)
  if (any(lengths(parts) > 2)) stop("Write each cluster as a name, optionally followed by a comma and its stratum.")
  has <- lengths(parts) == 2
  if (any(has) && !all(has)) stop("Give a stratum for every cluster, or for none.")
  list(cluster = vapply(parts, `[`, "", 1), stratum = if (all(has)) vapply(parts, `[`, "", 2) else NULL)
}
.rand_table <- function(d) {
  cell <- function(x) if (is.na(x)) "" else if (is.numeric(x)) format(round(x, 3)) else as.character(x)
  tags$table(class = "table table-sm",
             tags$thead(tags$tr(lapply(names(d), tags$th))),
             tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(d[i, , drop = TRUE], function(x) tags$td(cell(x)))))))
}
.rand_result_more <- function(design, v) {
  a <- attr(v, "allocation")
  if (design == "minimization") {
    show <- utils::head(a, 20)
    names(show) <- sub("^imbalance_if_", "G if ", names(show))
    return(tagList(
      p(sprintf("%d participants allocated by minimization on %d factor(s) (%s, p = %s; seed %s): %s.", v$n, v$n_factors, v$method, v$p, v$seed,
                paste(vapply(grep("^arm_", names(v), value = TRUE), function(k) sprintf("%s %d", v[[k]], v[[sub("arm_", "n_arm_", k)]]), ""), collapse = ", "))),
      p(sprintf("Largest difference between the arms within any factor level: %s. %s", format(round(v$max_marginal_imbalance, 2)),
                if (is.na(v$share_preferred)) "" else sprintf("%.0f%% of the allocations with a single best arm went to it.", 100 * v$share_preferred))),
      h6("Balance of every factor level"),
      .rand_table(attr(v, "balance")),
      h6(sprintf("First %d allocations, with each arm's imbalance score G", nrow(show))),
      .rand_table(show)
    ))
  }
  if (design == "constrained") {
    bal <- attr(v, "balance"); names(bal) <- c("Covariate", names(bal)[2:3], "SD over clusters", "Standardized difference")
    pairs <- attr(v, "pairs"); names(pairs) <- c("Cluster", "Cluster", "Share of kept allocations in the same arm")
    tb <- a; names(tb) <- c("Cluster", "Arm")
    return(tagList(
      p(sprintf("%s of %s %s allocations kept (the best-balanced %s by the %s score; cutoff score %s, median of all %s). Chosen at random among them (seed %s): score %s.",
                format(v$n_accepted, big.mark = ","), format(v$n_checked, big.mark = ","), if (v$simulated) "distinct randomly drawn" else "possible",
                if (is.na(v$inputs$cutoff)) "ones" else paste0(format(100 * v$inputs$cutoff), "%"), v$metric,
                format(signif(v$score_cutoff, 3)), format(signif(v$score_median, 3)), v$seed, format(signif(v$score_chosen, 3)))),
      if (v$pairs_always_same + v$pairs_always_apart > 0)
        div(class = "text-danger", sprintf("%d pair(s) of clusters are always in the same arm and %d always apart in the kept allocations: the design is close to deterministic. Keep a larger share.",
                                          v$pairs_always_same, v$pairs_always_apart)),
      h6("Balance of the chosen allocation"), .rand_table(bal),
      h6(sprintf("%s: %d clusters; %s: %d clusters", v$arm_1, v$n_treated, v$arm_2, v$n_clusters - v$n_treated)), .rand_table(tb),
      if (nrow(pairs) > 0) tagList(h6(sprintf("Pairs together in more than 75%% or fewer than 25%% of the kept allocations (%d)", nrow(pairs))),
                                   .rand_table(utils::head(pairs, 30)))
      else p(class = "text-muted", "Every pair of clusters is together in 25% to 75% of the kept allocations.")
    ))
  }
  if (design == "cluster") {
    tb <- as.data.frame.matrix(table(factor(a$stratum, levels = unique(a$stratum)), a$arm))
    tb <- cbind(Stratum = rownames(tb), tb, Total = rowSums(tb))
    return(tagList(
      p(sprintf("%d clusters allocated%s (seed %s).", v$n_clusters, if (v$n_strata > 1) sprintf(" within %d strata", v$n_strata) else "", v$seed)),
      h6("Clusters by arm"), .rand_table(tb),
      h6("Allocation"), .rand_table(a)
    ))
  }
  sch <- attr(v, "schedule")
  sd <- data.frame(Sequence = rownames(sch), Clusters = vapply(seq_len(nrow(sch)), function(s) paste(a$cluster[a$sequence == s], collapse = ", "), ""),
                   matrix(ifelse(sch == 1, "Intervention", "Control"), nrow(sch), dimnames = list(NULL, colnames(sch))), check.names = FALSE)
  tagList(
    p(sprintf("%d clusters in %d sequences (%s clusters) over %d periods (seed %s).", v$n_clusters, v$n_sequences, v$clusters_per_sequence, v$n_periods, v$seed)),
    h6("Schedule"), .rand_table(sd),
    h6("Allocation"), .rand_table(a)
  )
}
# Constrained randomization (WB-13): a header line "cluster, covariate, ..." then one line per cluster -> list(cluster, covariates);
# a column whose every entry is a number is numeric, any other is a category.
.rand_parse_cluster_table <- function(x) {
  fx <- .rand_parse_factors(x)
  if (ncol(fx) < 2) stop("Give the cluster name and at least one covariate on each line (a header line first).")
  cov <- fx[, -1, drop = FALSE]
  for (j in seq_along(cov)) {
    v <- suppressWarnings(as.numeric(cov[[j]]))
    if (!anyNA(v)) cov[[j]] <- v
  }
  list(cluster = fx[[1]], covariates = cov)
}
.rand_constrained_example <- paste(c("cluster, patients, uninsured %, area",
  sprintf("Clinic %d, %d, %d, %s", 1:12, c(420, 1150, 310, 860, 540, 1320, 275, 690, 980, 455, 760, 1040),
          c(18, 9, 24, 12, 15, 7, 27, 14, 10, 21, 13, 8),
          c("rural", "urban", "rural", "urban", "rural", "urban", "rural", "rural", "urban", "rural", "urban", "urban"))), collapse = "\n")
# "Site A, Site B" / one per line -> c("Site A", "Site B"); NULL for blank.
.rand_parse_labels <- function(x) {
  x <- trimws(x)
  if (is.null(x) || !nzchar(x)) return(NULL)
  v <- trimws(strsplit(x, "[,;\n]+")[[1]])
  v[nzchar(v)]
}

mod_randomization_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(...) paste(sprintf("input['%s'] == '%s'", ns("design"), c(...)), collapse = " || ")

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted",
        "Generate a reproducible allocation list. This tool does not plan the sample size; use the calculators under Plan: Sample Size",
        "first, and Attrition and Non-response to turn it into the number to enroll."),
      radioButtons(
        ns("design"), "Method",
        choices = c("Permuted blocks (balanced after every block)" = "block",
                    "Permuted blocks within strata (e.g. sites)" = "stratified",
                    "Simple randomization (independent assignments)" = "simple",
                    "Minimization (balance several factors as participants enrol)" = "minimization",
                    "Cluster randomization (clusters to arms, optionally within strata)" = "cluster",
                    "Constrained randomization (clusters balanced on several covariates)" = "constrained",
                    "Stepped wedge (clusters to the sequences that switch to the intervention)" = "stepped_wedge"),
        selected = "block"
      ),
      conditionalPanel(
        condition = design_is("block", "stratified", "simple"),
        numericInput(ns("n"), "Number of participants (per stratum when stratified)", value = 24, min = 1, step = 1)
      ),
      conditionalPanel(
        condition = design_is("minimization"),
        textAreaInput(ns("min_factors"), "Participants' factor levels in enrolment order: a header line with the factor names, then one line per participant",
                      value = .rand_min_example, rows = 8),
        fluidRow(
          column(6, numericInput(ns("min_p"), "Probability of the arm that minimizes the imbalance (p)", value = 0.8, min = 0.5, max = 1, step = 0.05)),
          column(6, radioButtons(ns("min_method"), "Imbalance measure", choices = c("Range" = "range", "Variance" = "variance"), inline = TRUE))
        ),
        textInput(ns("min_weights"), "Factor weights, one per factor (blank = equal)", value = "")
      ),
      conditionalPanel(
        condition = design_is("cluster", "stepped_wedge"),
        textAreaInput(ns("clusters"), "Clusters, one per line (cluster randomization: add \", stratum\" to allocate within strata)",
                      value = paste(sprintf("Clinic %d, %s", 1:10, rep(c("urban", "rural"), each = 5)), collapse = "\n"), rows = 8)
      ),
      conditionalPanel(
        condition = design_is("constrained"),
        textAreaInput(ns("con_data"), "Clusters and their covariates: a header line (cluster, then the covariate names), then one line per cluster",
                      value = .rand_constrained_example, rows = 10),
        fluidRow(
          column(4, textInput(ns("con_arms"), "Two arm labels", value = "Intervention, Control")),
          column(4, numericInput(ns("con_n_treated"), "Clusters in the first arm (empty = half)", value = NA, min = 1, step = 1)),
          column(4, numericInput(ns("con_cutoff"), "Share of best-balanced allocations kept", value = 0.1, min = 0.001, max = 0.999, step = 0.05))
        ),
        fluidRow(
          column(6, radioButtons(ns("con_metric"), "Balance score", choices = c("l2: sum of squares" = "l2", "l1: sum of absolute values" = "l1"), inline = TRUE)),
          column(6, textInput(ns("con_weights"), "Covariate weights, one per covariate (blank = equal)", value = ""))
        )
      ),
      conditionalPanel(
        condition = design_is("stepped_wedge"),
        numericInput(ns("n_sequences"), "Number of sequences (steps); there is one more period than sequences", value = 4, min = 2, step = 1)
      ),
      conditionalPanel(
        condition = design_is("block", "stratified", "simple", "minimization", "cluster"),
        textInput(ns("arms"), "Arm labels (separated by commas)", value = "Intervention, Control"),
        textInput(ns("ratio"), "Allocation ratio, one number per arm (blank = equal)", value = "1, 1")
      ),
      conditionalPanel(
        condition = design_is("block", "stratified"),
        textInput(ns("block_sizes"), "Block size(s): multiples of the sum of the ratio; several sizes are picked at random", value = "4, 6")
      ),
      conditionalPanel(
        condition = design_is("stratified"),
        textInput(ns("strata"), "Stratum labels (separated by commas)", value = "Site A, Site B")
      ),
      fluidRow(
        column(6, numericInput(ns("seed"), "Seed (same seed and settings = same list)", value = 2026, step = 1)),
        column(6, br(), actionButton(ns("new_seed"), "New random seed", class = "btn-sm btn-outline-secondary"))
      ),
      hr(),
      h5("Result"),
      uiOutput(ns("result")),
      study_add_ui(ns),   # Studies (R/mod_studies.R): the list itself stays in the CSV download
      hr(),
      h5("Download and methods text"),
      downloadButton(ns("download_list"), "Download the full list (CSV)", class = "btn-sm btn-outline-secondary"),
      p(class = "text-muted small mt-2", "Wording for the methods section (edit the bracketed part):"),
      verbatimTextOutput(ns("methods_text")),
      tags$button(
        "Copy text", type = "button", class = "btn btn-sm btn-outline-secondary mb-2",
        onclick = sprintf("navigator.clipboard.writeText(document.getElementById('%s').innerText)", ns("methods_text"))
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(names(randomization_content), function(d) tagList(
        h4(randomization_content[[d]]$title),
        render_formula_block(randomization_content[[d]]$formula_latex),
        shiny::markdown(randomization_content[[d]]$explanation),
        h5("Worked example"),
        shiny::markdown(randomization_content[[d]]$worked_example),
        hr()
      ))
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(randomization_content$block$citation),
      p(randomization_content$minimization$citation),
      p(randomization_content$cluster$citation),
      p(randomization_content$constrained$citation),
      p(randomization_content$stepped_wedge$citation),
      hr(),
      p(strong("Implemented via: "), code(randomization_content$block$backend)),
      verification_ui("randomization")
    )
  )
}

mod_randomization_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$new_seed, {
      updateNumericInput(session, "seed", value = sample.int(.Machine$integer.max, 1))
    })

    result <- reactive({
      req(input$design, input$seed)
      tryCatch({
        if (input$design == "stepped_wedge") {
          cl <- .rand_parse_clusters(input$clusters)
          value <- calc_randomization_clusters(cl$cluster, "stepped_wedge", n_sequences = input$n_sequences, seed = input$seed)
          return(list(ok = TRUE, design = input$design, value = value))
        }
        if (input$design == "constrained") {
          cl <- .rand_parse_cluster_table(input$con_data)
          arms <- .rand_parse_labels(input$con_arms)
          if (length(arms) != 2) stop("Give two arm labels, separated by a comma.")
          nt <- if (is.null(input$con_n_treated) || is.na(input$con_n_treated)) NULL else input$con_n_treated
          req(input$con_cutoff, input$con_metric)
          value <- calc_randomization_constrained(cl$cluster, cl$covariates, nt, arms, metric = input$con_metric, cutoff = input$con_cutoff,
                                                  weights = .rand_parse_numbers(input$con_weights), seed = input$seed)
          return(list(ok = TRUE, design = input$design, value = value))
        }
        arms <- .rand_parse_labels(input$arms)
        if (is.null(arms)) stop("Give at least two arm labels.")
        ratio <- .rand_parse_numbers(input$ratio)
        if (is.null(ratio)) ratio <- rep(1, length(arms))
        if (input$design == "minimization") {
          w <- .rand_parse_numbers(input$min_weights)
          value <- calc_randomization_minimization(.rand_parse_factors(input$min_factors), arms, ratio, p = input$min_p,
                                                   method = input$min_method, weights = w, seed = input$seed)
          return(list(ok = TRUE, design = input$design, value = value))
        }
        if (input$design == "cluster") {
          cl <- .rand_parse_clusters(input$clusters)
          value <- calc_randomization_clusters(cl$cluster, "parallel", arms, ratio, strata = cl$stratum, seed = input$seed)
          return(list(ok = TRUE, design = input$design, value = value))
        }
        req(input$n)
        method <- if (input$design == "simple") "simple" else "block"
        sizes <- if (method == "block") .rand_parse_numbers(input$block_sizes) else NULL
        strata <- if (input$design == "stratified") {
          s <- .rand_parse_labels(input$strata)
          if (is.null(s)) stop("Give at least one stratum label.")
          s
        } else NULL
        value <- calc_randomization_list(input$n, arms, ratio, method, sizes, strata, seed = input$seed)
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }
      v <- res$value
      if (res$design %in% c("minimization", "cluster", "constrained", "stepped_wedge")) return(.rand_result_more(res$design, v))
      a <- attr(v, "allocation")
      sm <- randomization_summary_table(v)
      show <- utils::head(a[, c("id", "stratum", "block", "block_size", "arm")], 20)
      cell <- function(x) if (is.na(x)) "" else as.character(x)
      tagList(
        p(sprintf("%d participants listed (%s; seed %s).", v$n_total,
                  if (v$method == "simple") "simple randomization" else paste("blocks of", v$block_sizes), v$seed)),
        h6("Counts by arm"),
        tags$table(
          class = "table table-sm",
          tags$thead(tags$tr(lapply(names(sm), tags$th))),
          tags$tbody(lapply(seq_len(nrow(sm)), function(i) tags$tr(lapply(sm[i, ], function(x) tags$td(cell(x))))))
        ),
        if (v$method == "block" && !isTRUE(v$last_block_complete)) {
          div(class = "text-muted", "The last block is incomplete, so the counts can differ slightly from the ratio.")
        },
        if (v$method == "simple") {
          div(class = "text-muted", "With simple randomization the arm sizes can differ by chance; blocks keep them balanced.")
        },
        h6(sprintf("First %d assignments", nrow(show))),
        tags$table(
          class = "table table-sm",
          tags$thead(tags$tr(lapply(c("ID", "Stratum", "Block", "Block size", "Arm"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(show)), function(i) {
            tags$tr(lapply(show[i, ], function(x) tags$td(cell(x))))
          }))
        )
      )
    })

    study_capture_server(result, function() randomization_content[[input$design]], justification_fn = function(res) randomization_methods_text(res$value))

    output$methods_text <- renderText({
      res <- result()
      req(res$ok)
      randomization_methods_text(res$value)
    })

    output$download_list <- downloadHandler(
      filename = function() "epidemiologysuite_randomization_list.csv",
      content = function(file) {
        res <- result()
        req(res$ok)
        a <- attr(res$value, "allocation")
        utils::write.csv(a, file, row.names = FALSE, na = "")
      }
    )
  })
}
