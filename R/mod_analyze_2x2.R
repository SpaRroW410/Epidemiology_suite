# Analyze: 2x2 table module (ROADMAP Track B1): Calculate / Formula-Help /
# Reference sub-tabs, same design-radio contract as mod_rate.R (docs/SDD.md #8).
# It analyzes counts the user already has instead of planning a study, so it has
# no power curves; results still export through the shared export controls.

analyze_2x2_meta <- list(
  id = "analyze_2x2",
  nav_title = "2x2 Table Analysis"
)

mod_analyze_2x2_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted",
        "Analyze counts you already have. This tool does not plan a study; for sample size use the",
        "calculators under Plan: Sample Size."),
      # the shared layout (docs/ui_teal_plan.md, phase 9): the table on the left, the result card on the right
      calculator_layout_ui(ns, curves = FALSE, below_method = uiOutput(ns("impact")),
        div(class = "seg-control",
          radioButtons(ns("design"), "Study design", inline = TRUE,
                       choices = c("Cohort / trial" = "cohort", "Cross-sectional" = "cross_sectional", "Case-control" = "case_control"),
                       selected = "cohort")),
        conditionalPanel(sprintf("input['%s'] == 'cohort'", ns("design")),
          p(class = "calc-hint", "Followed from exposure to outcome: risks, the risk ratio and the risk difference.")),
        conditionalPanel(sprintf("input['%s'] == 'cross_sectional'", ns("design")),
          p(class = "calc-hint", "Exposure and outcome measured together: prevalences and the prevalence ratio.")),
        conditionalPanel(sprintf("input['%s'] == 'case_control'", ns("design")),
          p(class = "calc-hint", "Sampled by outcome (cases and controls): the odds ratio; risks cannot be estimated.")),
        .analyze_2x2_table_ui(ns),
        textInput(ns("exposure_label"), label_hint("Exposure label", "Optional, for the result sentence; for example: smoking"),
                  placeholder = "exposure"),
        textInput(ns("outcome_label"), label_hint("Outcome label", "Optional, for the result sentence; for example: lung cancer"),
                  placeholder = "the outcome"),
        conf_choice_input(ns, "conf_level", label = "Confidence level", value = 0.95)
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(analyze_2x2_content$cohort$title),
      render_formula_block(analyze_2x2_content$cohort$formula_latex),
      shiny::markdown(analyze_2x2_content$cohort$explanation),
      h5("Worked example"),
      shiny::markdown(analyze_2x2_content$cohort$worked_example),
      hr(),
      h4(analyze_2x2_content$cross_sectional$title),
      shiny::markdown(analyze_2x2_content$cross_sectional$explanation),
      h5("Worked example"),
      shiny::markdown(analyze_2x2_content$cross_sectional$worked_example),
      hr(),
      h4(analyze_2x2_content$case_control$title),
      shiny::markdown(analyze_2x2_content$case_control$explanation),
      h5("Worked example"),
      shiny::markdown(analyze_2x2_content$case_control$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(analyze_2x2_content$cohort$citation),
      hr(),
      h4(analyze_2x2_content$cohort$title),
      p(strong("Implemented via: "), code(analyze_2x2_content$cohort$backend)),
      h4(analyze_2x2_content$cross_sectional$title),
      p(strong("Implemented via: "), code(analyze_2x2_content$cross_sectional$backend)),
      h4(analyze_2x2_content$case_control$title),
      p(strong("Implemented via: "), code(analyze_2x2_content$case_control$backend)),
      verification_ui("analyze_2x2")
    )
  )
}

# One estimates row as table cells: "estimate (lower to upper)".
.fmt_est_row <- function(measure, est, lo, hi, digits = 3) {
  f <- function(x) if (is.na(x)) "n/a" else formatC(x, digits = digits, format = "fg", flag = "#")
  tags$tr(tags$td(measure), tags$td(f(est)),
          tags$td(if (is.na(lo) && is.na(hi)) "undefined" else paste(f(lo), "to", f(hi))))
}

# --- Display rounding (docs/ui_teal_plan.md, phase 9; owner, 2 Dec 2026: "2 to 3 figures") --------------------------------------
# Ratios: 3 significant figures below 10, 2 from 10 up (4.00, 1.43, 0.532, 11, 150); risks and risk differences per 1,000 and
# percentages: 3 significant figures; p: 3 decimals, "< 0.001" below that. No trailing decimal point. The result, the CSV and the
# JSON keep full precision.
.sig_fmt <- function(x, digits = 3) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !is.finite(x)) return(NA_character_)
  s <- formatC(signif(x, digits), digits = digits, format = "fg", flag = "#", big.mark = ",")
  sub("\\.$", "", trimws(s))
}
.ratio_fmt <- function(x) if (is.null(x) || is.na(x) || !is.finite(x)) NA_character_ else .sig_fmt(x, if (abs(x) < 10) 3 else 2)
.per1000_fmt <- function(x) .sig_fmt(1000 * x, 3)
.pct3_fmt <- function(x) { s <- .sig_fmt(100 * x, 3); if (is.na(s)) s else paste0(s, "%") }
.p_fmt <- function(p) if (is.null(p) || is.na(p)) "p not available" else if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)
.ci_fmt <- function(lo, hi, fmt = .ratio_fmt) {
  if (is.na(lo) || is.na(hi)) return(NA_character_)
  paste(fmt(lo), "to", fmt(hi))
}

# --- The 2x2 table of counts (phase 9) -------------------------------------------------------------------------------------------
# Inputs a, b, c, d keep their ids; totals and risks per 1,000 are drawn by the server as the counts change.
.analyze_2x2_cell <- function(ns, id, what) {
  div(class = "cell-2x2",
      span(class = "cell-tag", `aria-hidden` = "true", id),
      numericInput(ns(id), span(class = "visually-hidden", paste0(id, ": ", what)), value = c(a = 13, b = 2163, c = 5, d = 3349)[[id]],
                   min = 0, step = 1))
}
.analyze_2x2_table_ui <- function(ns) {
  out <- function(id) textOutput(ns(id), inline = TRUE)
  tagList(
    tags$style(HTML(paste(
      ".calc-2x2 { width: 100%; table-layout: fixed; } .calc-2x2 th, .calc-2x2 td { vertical-align: middle; }",
      ".calc-2x2 .cell-2x2 { position: relative; } .calc-2x2 .cell-2x2 .form-group { margin-bottom: 0; }",
      ".calc-2x2 .cell-2x2 .cell-tag { position: absolute; top: -.15rem; left: .3rem; font-size: .7rem; color: var(--bs-secondary-color); z-index: 1; }",
      ".calc-2x2 .cell-2x2 input { padding-top: .85rem; }",
      ".calc-2x2 td.calc-2x2-total, .calc-2x2 td.calc-2x2-risk { text-align: right; font-variant-numeric: tabular-nums; }",
      # phones (docs/ui_teal_plan.md, phase 10): the table stays a 2 x 2 grid at 360 px; tighter cells, no spin arrows, and count
      # fields wide enough for four digits
      "@media (max-width: 575.98px) {",
      "  .calc-2x2 { table-layout: auto; font-size: .82rem; } .calc-2x2 th, .calc-2x2 td { padding: .3rem .2rem; }",
      "  .calc-2x2 .cell-2x2 input { min-width: 3.9rem; padding-left: .3rem; padding-right: .3rem; -moz-appearance: textfield; appearance: textfield; }",
      "  .calc-2x2 .cell-2x2 input::-webkit-inner-spin-button, .calc-2x2 .cell-2x2 input::-webkit-outer-spin-button { -webkit-appearance: none; margin: 0; }",
      "  .calc-2x2 .cell-2x2 .cell-tag { left: .15rem; }",
      "}"))),
    tags$table(class = "table table-bordered calc-2x2 mb-1",
      tags$caption(class = "caption-top small text-body-secondary", "Counts (rows: exposure; columns: outcome)"),
      tags$thead(tags$tr(tags$th(scope = "col", ""), tags$th(scope = "col", "Outcome present"), tags$th(scope = "col", "Outcome absent"),
                         tags$th(scope = "col", "Total"), tags$th(scope = "col", out("risk_head")))),
      tags$tbody(
        tags$tr(tags$th(scope = "row", "Exposed"), tags$td(.analyze_2x2_cell(ns, "a", "exposed with the outcome")),
                tags$td(.analyze_2x2_cell(ns, "b", "exposed without the outcome")),
                tags$td(class = "calc-2x2-total", out("total_exposed")), tags$td(class = "calc-2x2-risk", out("risk_exposed_cell"))),
        tags$tr(tags$th(scope = "row", "Unexposed"), tags$td(.analyze_2x2_cell(ns, "c", "unexposed with the outcome")),
                tags$td(.analyze_2x2_cell(ns, "d", "unexposed without the outcome")),
                tags$td(class = "calc-2x2-total", out("total_unexposed")), tags$td(class = "calc-2x2-risk", out("risk_unexposed_cell"))),
        tags$tr(tags$th(scope = "row", "Total"), tags$td(class = "calc-2x2-total", out("total_present")),
                tags$td(class = "calc-2x2-total", out("total_absent")), tags$td(class = "calc-2x2-total fw-bold", out("total_all")),
                tags$td(class = "calc-2x2-risk", out("risk_all_cell"))))),
    uiOutput(ns("risk_note"))
  )
}

# --- The confidence-interval line with a mark at 1 (phase 9) -----------------------------------------------------------------
# A log scale from a little below the smaller of the lower limit and 1 to a little above the larger of the upper limit and 1.
ci_line_svg <- function(est, lo, hi, label = "Ratio") {
  if (any(is.na(c(est, lo, hi))) || any(c(est, lo, hi) <= 0)) return(NULL)
  rng <- log(c(min(lo, 1) / 1.25, max(hi, 1) * 1.25))
  w <- 300; pad <- 12
  x <- function(v) pad + (log(v) - rng[1]) / diff(rng) * (w - 2 * pad)
  f <- function(v) sprintf("%.1f", v)
  aria <- sprintf("%s %s, confidence interval %s to %s; the dashed line marks 1, no association.", label, .ratio_fmt(est),
                  .ratio_fmt(lo), .ratio_fmt(hi))
  HTML(paste0(
    '<svg class="ci-line" viewBox="0 0 ', w, ' 46" width="100%" height="46" role="img" aria-label="', htmltools::htmlEscape(aria, TRUE), '">',
    '<line x1="', f(x(1)), '" y1="4" x2="', f(x(1)), '" y2="30" stroke="currentColor" stroke-opacity=".55" stroke-dasharray="3 3"/>',
    '<text x="', f(x(1)), '" y="42" text-anchor="middle" font-size="10" fill="currentColor">1</text>',
    '<line x1="', f(x(lo)), '" y1="17" x2="', f(x(hi)), '" y2="17" stroke="var(--bs-primary)" stroke-width="3" stroke-linecap="round"/>',
    '<circle cx="', f(x(est)), '" cy="17" r="5.5" fill="var(--bs-primary)"/>',
    '<text x="', f(x(lo)), '" y="42" text-anchor="middle" font-size="10" fill="currentColor">', htmltools::htmlEscape(.ratio_fmt(lo)), '</text>',
    '<text x="', f(x(hi)), '" y="42" text-anchor="middle" font-size="10" fill="currentColor">', htmltools::htmlEscape(.ratio_fmt(hi)), '</text>',
    '</svg>'))
}

# --- What the result card shows, by design (phase 9) ---------------------------------------------------------------------------
# The principal measure: cohort, the risk ratio; cross-sectional, the prevalence ratio (the same arithmetic); case-control, the odds
# ratio. Case-control sampling fixes the numbers of cases and controls, so risks, the risk ratio and the risk difference are not
# estimable (content_analyze_2x2.R, case_control explanation).
.analyze_2x2_principal <- function(v) {
  switch(v$design,
    cohort = list(label = "Risk ratio", est = v$risk_ratio, lo = v$risk_ratio_lower, hi = v$risk_ratio_upper),
    cross_sectional = list(label = "Prevalence ratio", est = v$risk_ratio, lo = v$risk_ratio_lower, hi = v$risk_ratio_upper),
    case_control = list(label = "Odds ratio", est = v$odds_ratio, lo = v$odds_ratio_lower, hi = v$odds_ratio_upper))
}

.analyze_2x2_headline <- function(res) {
  if (!isTRUE(res$ok)) return(NULL)
  v <- res$value; m <- .analyze_2x2_principal(v)
  lvl <- .pct_fmt(v$inputs$conf_level)
  ci <- .ci_fmt(m$lo, m$hi)
  list(label = m$label, value = if (is.na(m$est)) "not estimable" else .ratio_fmt(m$est),
       sub = if (is.na(ci)) paste(lvl, "CI not estimable (a zero cell)") else paste(lvl, "CI", ci))
}

# Data adequacy notes, shown before the results.
.analyze_2x2_notes <- function(v) {
  i <- v$inputs; events <- i$a + i$c
  notes <- character()
  if (isTRUE(v$zero_cell))
    notes <- c(notes, "A cell is zero: the interval for any ratio that needs its logarithm is undefined (no 0.5 correction is applied).")
  if (events < 10)
    notes <- c(notes, sprintf("Few %s (%d in all): the estimates are imprecise.", if (v$design == "case_control") "cases" else "events", events))
  if (v$min_expected_count < 5)
    notes <- c(notes, sprintf("The smallest expected count is %s (below 5): prefer Fisher's exact test to the chi-square test.",
                              .sig_fmt(v$min_expected_count, 2)))
  if (!is.null(v$number_needed) && !is.na(v$number_needed) && is.na(v$number_needed_lower))
    notes <- c(notes, "The risk-difference interval includes 0, so the interval for the number needed is not finite (Altman 1998).")
  notes
}

.analyze_2x2_statement <- function(res, exposure = "", outcome = "") {
  if (!isTRUE(res$ok)) return(NULL)
  v <- res$value; m <- .analyze_2x2_principal(v)
  ex <- trimws(if (is.null(exposure)) "" else exposure); oc <- trimws(if (is.null(outcome)) "" else outcome)
  lvl <- .pct_fmt(v$inputs$conf_level)
  ci <- .ci_fmt(m$lo, m$hi)
  ci_txt <- if (is.na(ci)) paste(lvl, "CI not estimable") else paste(lvl, "CI", ci)
  tests <- sprintf("Chi-square %s; Fisher's exact %s.", .p_fmt(v$chisq_p), .p_fmt(v$fisher_p))
  exposed <- if (nzchar(ex)) paste("those exposed to", ex) else "the exposed"
  unexposed <- if (nzchar(ex)) "those not exposed" else "the unexposed"
  of_outcome <- if (nzchar(oc)) oc else "the outcome"
  if (is.na(m$est)) return(sprintf("The %s is not estimable from these counts (a zero cell). %s", tolower(m$label), tests))
  if (m$est == 0) return(sprintf("The %s is 0 because a cell is zero; its confidence interval is not estimable. %s", tolower(m$label), tests))
  if (v$design == "case_control") {
    return(sprintf("The odds of exposure%s among cases%s were %s times those among controls (%s). %s",
                   if (nzchar(ex)) paste(" to", ex) else "", if (nzchar(oc)) paste(" of", oc) else "", .ratio_fmt(m$est), ci_txt, tests))
  }
  what <- if (v$design == "cross_sectional") "prevalence" else "risk"
  sprintf("The %s of %s among %s was %s times that among %s (%s vs %s per 1,000; %s). %s",
          what, of_outcome, exposed, .ratio_fmt(m$est), unexposed, .per1000_fmt(v$risk_exposed), .per1000_fmt(v$risk_unexposed),
          ci_txt, tests)
}

# Measures of impact (risk difference per 1,000, attributable fractions, number needed) and, folded, the other measures.
.analyze_2x2_impact_ui <- function(v) {
  lvl <- .pct_fmt(v$inputs$conf_level)
  row <- function(label, est, ci) tags$tr(tags$th(scope = "row", class = "fw-normal", label), tags$td(if (is.na(est)) "not estimable" else est),
                                          tags$td(if (is.na(ci)) "not estimable" else ci))
  ne <- "not estimable from case-control sampling"
  cc <- v$design == "case_control"
  diff_label <- if (v$design == "cross_sectional") "Prevalence difference per 1,000" else "Risk difference per 1,000"
  rows <- list(
    if (cc) tags$tr(tags$th(scope = "row", class = "fw-normal", "Risk difference"), tags$td(colspan = 2, class = "text-body-secondary", ne))
    else row(diff_label, .per1000_fmt(v$risk_difference), .ci_fmt(v$risk_difference_lower, v$risk_difference_upper, .per1000_fmt)),
    row(if (cc) "Attributable fraction among the exposed (rare outcome)" else "Attributable fraction among the exposed",
        .pct3_fmt(v$attributable_fraction_exposed), .ci_fmt(v$attributable_fraction_exposed_lower, v$attributable_fraction_exposed_upper, .pct3_fmt)),
    row("Population attributable fraction", .pct3_fmt(v$population_attributable_fraction),
        .ci_fmt(v$population_attributable_fraction_lower, v$population_attributable_fraction_upper, .pct3_fmt)),
    if (cc) tags$tr(tags$th(scope = "row", class = "fw-normal", "Number needed to treat or harm"), tags$td(colspan = 2, class = "text-body-secondary", ne))
    else if (v$design == "cohort" && !is.null(v$number_needed) && !is.na(v$number_needed))
      row(v$number_needed_label, .sig_fmt(v$number_needed, 3), .ci_fmt(v$number_needed_lower, v$number_needed_upper, function(x) .sig_fmt(x, 3)))
  )
  secondary <- switch(v$design,
    cohort = list(c("Odds ratio", "odds_ratio")),
    cross_sectional = list(c("Prevalence odds ratio", "odds_ratio")),
    case_control = list())
  tb <- analyze_2x2_table(v)
  div(class = "mt-3",
    div(class = "card calc-impact",
      div(class = "card-body py-2",
        h6(class = "card-title mb-1", "Measures of impact"),
        tags$table(class = "table table-sm mb-0",
          tags$thead(tags$tr(tags$th(scope = "col", ""), tags$th(scope = "col", "Estimate"), tags$th(scope = "col", paste(lvl, "CI")))),
          tags$tbody(Filter(Negate(is.null), rows))))),
    tags$details(class = "small mt-2",
      tags$summary("Show other measures and the full table"),
      lapply(secondary, function(s) p(class = "mb-1", strong(paste0(s[1], ": ")), .ratio_fmt(v[[s[2]]]), " (", lvl, " CI ",
                                      { ci <- .ci_fmt(v[[paste0(s[2], "_lower")]], v[[paste0(s[2], "_upper")]]); if (is.na(ci)) "not estimable" else ci }, ")")),
      if (v$design == "case_control") p(class = "mb-1", strong("Risk ratio: "), ne, "."),
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th("Measure"), tags$th("Estimate"), tags$th(paste(lvl, "CI")))),
        tags$tbody(lapply(seq_len(nrow(tb)), function(i) .fmt_est_row(tb$measure[i], tb$estimate[i], tb$lower[i], tb$upper[i])))),
      p(class = "mb-0", sprintf("Pearson chi-square (uncorrected) = %s, %s; Fisher's exact test %s. Total N = %s.",
                                .sig_fmt(v$chisq, 3), .p_fmt(v$chisq_p), .p_fmt(v$fisher_p), format(v$n_total, big.mark = ",")))))
}

mod_analyze_2x2_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design, conf_choice_value(input, "conf_level"))
      cells <- list(input$a, input$b, input$c, input$d)
      req(!any(vapply(cells, is.null, logical(1))))
      tryCatch(
        list(ok = TRUE, design = input$design, value = calc_analyze_2x2(
          input$a, input$b, input$c, input$d, design = input$design, conf_level = conf_choice_value(input, "conf_level")
        )),
        error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))
      )
    })

    # live totals and risks per 1,000 (shown while the counts are typed, before any result)
    cnt <- function(id) { x <- input[[id]]; if (is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0) x else NA_real_ }
    num <- function(x) if (is.na(x)) "" else format(x, big.mark = ",", trim = TRUE)
    risk <- function(k, n) {
      if (identical(input$design, "case_control")) return("n/a")
      if (is.na(k) || is.na(n) || n <= 0) "" else .per1000_fmt(k / n)
    }
    output$risk_head <- renderText(switch(if (is.null(input$design)) "cohort" else input$design,
      cohort = "Risk per 1,000", cross_sectional = "Prevalence per 1,000", case_control = "Risk per 1,000"))
    output$total_exposed <- renderText(num(cnt("a") + cnt("b")))
    output$total_unexposed <- renderText(num(cnt("c") + cnt("d")))
    output$total_present <- renderText(num(cnt("a") + cnt("c")))
    output$total_absent <- renderText(num(cnt("b") + cnt("d")))
    output$total_all <- renderText(num(cnt("a") + cnt("b") + cnt("c") + cnt("d")))
    output$risk_exposed_cell <- renderText(risk(cnt("a"), cnt("a") + cnt("b")))
    output$risk_unexposed_cell <- renderText(risk(cnt("c"), cnt("c") + cnt("d")))
    output$risk_all_cell <- renderText(risk(cnt("a") + cnt("c"), cnt("a") + cnt("b") + cnt("c") + cnt("d")))
    output$risk_note <- renderUI(if (identical(input$design, "case_control"))
      p(class = "calc-hint", "Risks are not estimable from case-control sampling: the numbers of cases and controls were chosen."))

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }
      v <- res$value; m <- .analyze_2x2_principal(v)
      notes <- .analyze_2x2_notes(v)
      tagList(
        # data adequacy first
        if (length(notes)) div(class = "calc-notes mb-2", lapply(notes, function(n) div(class = "text-warning-emphasis small", n))),
        ci_line_svg(m$est, m$lo, m$hi, m$label),
        if (v$design != "case_control")
          p(class = "mb-1", strong(if (v$design == "cross_sectional") "Prevalence per 1,000: " else "Risk per 1,000: "),
            sprintf("exposed %s, unexposed %s", .per1000_fmt(v$risk_exposed), .per1000_fmt(v$risk_unexposed)))
        else p(class = "mb-1", strong("Risk ratio: "), "not estimable from case-control sampling."),
        p(class = "mb-1", sprintf("Chi-square %s; Fisher's exact %s.", .p_fmt(v$chisq_p), .p_fmt(v$fisher_p)))
      )
    })
    output$impact <- renderUI({
      res <- result()
      req(isTRUE(res$ok))
      .analyze_2x2_impact_ui(res$value)
    })

    render_export_handlers(output, result, function() analyze_2x2_content[[input$design]])
    render_result_card(output, result, function() analyze_2x2_content[[input$design]],
      headline_fn = function() .analyze_2x2_headline(result()),
      statement_fn = function() .analyze_2x2_statement(result(), input$exposure_label, input$outcome_label))
  })
}
