# Home: the one start page. Since 1 Dec 2026 (docs/ui_teal_plan.md, phase 3) it is task-first: "Select a task" with one search
# field, four task tiles (study planning, analysis of existing data, outbreak and surveillance, field survey methods), a panel
# that starts the study design guide, a "Saved work" panel (studies, favorite and recent calculators; the most used calculators
# when there is nothing yet) and a row of chips (counts, DOI, R package). The guide, Browse, the glossary, the formula notes and
# the three versions moved to the Help menu (R/home_help.R). Earlier: three doors and a "Find a calculator" section (28 Nov
# 2026, docs/ui_remap_plan.md, step 6). The LaTeX sandbox of the Help page is defined here (home_sandbox_ui()).
#
# Same non-idiomatic pattern as home_finder.R/design_wizard.R: plain
# UI-building + server logic, not a Shiny module, since the pieces it
# composes need root-session access to jump the top-level navbar.

# Title of a module (what the navbar lists), looked up from the registry so the Home page cannot drift from it.
.home_module_title <- function(id) {
  for (m in module_registry()) if (identical(m$id, id)) return(m$title)
  stop("No module with id '", id, "'.")
}

# The calculators a person is most likely to want first: shown as quick links under the search box.
.home_quick_ids <- c("proportion", "means", "logrank", "correlation", "case_control", "cohort")

# How many calculators each workbench lists (counted from the workbench definitions, never typed in by hand).
.home_workbench_count <- function(wb_id) {
  for (wb in module_workbenches) if (identical(wb$id, wb_id)) return(length(unlist(lapply(wb$groups, `[[`, "module_ids"))))
  0L
}

# The small search box at the right of the navbar, so a calculator can be found from any page.
nav_search_ui <- function() {
  selectizeInput(
    "nav_search",
    label = tags$span(class = "visually-hidden", "Search all calculators"),
    choices = NULL, width = "15rem",
    options = list(
      placeholder = "Search calculators", valueField = "key", labelField = "label",
      searchField = c("label", "answers", "module"), maxOptions = 12, openOnFocus = FALSE
    )
  )
}

# One row per built calculator for the search box: the catalog key it opens, its label, a short "answers" text and the module it lives in.
.home_search_table <- function() {
  built <- Filter(function(e) isTRUE(e$built), calculator_catalog)
  data.frame(
    key = vapply(built, `[[`, "", "key"),
    label = vapply(built, `[[`, "", "label"),
    answers = vapply(built, function(e) if (is.null(e$answers) || is.na(e$answers)) "" else e$answers, ""),
    module = vapply(built, function(e) e$nav_target, ""),
    stringsAsFactors = FALSE
  )
}

# The four task tiles of Home (docs/ui_teal_plan.md, phase 3): the button id each "open" link keeps from the old task cards, the title,
# one line of description, four examples (catalog keys, opened on that design) and the link text.
.home_tiles <- list(
  list(id = "home_go_plan", title = "Study planning",
       text = "Sample size and power for surveys, trials and observational studies.",
       examples = c(proportion_single_precision = "Prevalence survey (single proportion)", means_two_indep = "Two independent means",
                    case_control_unmatched = "Unmatched case-control study", crt_icc = "Cluster randomized trial"),
       link = function() sprintf("All %d planning calculators", .home_workbench_count("plan"))),
  list(id = "home_go_analyze", title = "Analysis of existing data",
       text = "Estimates and tests from counts already collected: 2x2 tables, rates, SMR and more.",
       examples = c(analyze_2x2_cohort = "2x2 table: risk ratio and odds ratio", analyze_mh_cohort = "Mantel-Haenszel stratified analysis",
                    analyze_dx_single = "Diagnostic test evaluation", analyze_vaccine_risk = "Vaccine efficacy"),
       link = function() sprintf("All %d analysis tools", .home_workbench_count("analyze"))),
  list(id = "home_go_outbreak", title = "Outbreak and surveillance",
       text = "Measures for an outbreak investigation, aberration detection and epidemic models.",
       examples = c(analyze_outbreak_attack = "Attack rates", analyze_surveillance_ears = "Aberration detection (EARS, CUSUM)",
                    epi_model_sim = "SIR / SEIR epidemic model", epi_model_herd = "Herd immunity threshold"),
       link = function() "Open outbreak measures"),
  list(id = "home_go_survey", title = "Field survey methods",
       text = "Selection of clusters and units, randomization lists, non-response and survey weights.",
       examples = c(survey_select_epi = "WHO EPI 30 x 7 cluster survey", survey_select_pps = "PPS and systematic sampling",
                    plan_randomization_block = "Randomization list", survey_weights_classes = "Non-response and weights"),
       link = function() "Open survey sample selection")
)
.home_example_keys <- function() unlist(lapply(.home_tiles, function(t) names(t$examples)))

home_panel_ui <- function() {
  n_designs <- length(Filter(function(e) isTRUE(e$built), calculator_catalog))
  doi <- tryCatch(suite_citation_info()$doi, error = function(e) NA_character_)
  tile <- function(t) {
    div(class = "home-tile card h-100",
      div(class = "card-body d-flex flex-column",
        h5(class = "home-tile-title", t$title),
        p(class = "text-muted small", t$text),
        tags$ul(class = "home-tile-examples list-unstyled small mb-3",
          lapply(names(t$examples), function(k) tags$li(actionLink(paste0("home_ex_", k), t$examples[[k]])))),
        actionLink(t$id, t$link(), class = "home-tile-link mt-auto fw-semibold")))
  }
  tagList(
    tags$style(HTML("
.home-head { text-align: center; padding: 1.4rem 0 .6rem; }
.home-head h2 { margin-bottom: .2rem; }
.home-head .selectize-control { max-width: 46rem; margin: .8rem auto .3rem; text-align: left; }
.home-head .selectize-input { border-radius: 2rem; padding: .7rem 1.2rem; font-size: 1.05rem; border: 2px solid var(--bs-primary); }
.home-tile { border-top: 4px solid var(--bs-primary) !important; }
.home-tile-title { margin-bottom: .3rem; }
.home-tile-examples li { padding: .12rem 0; }
.home-panel { height: 100%; }
.home-saved-list a { display: inline-block; margin: .1rem .5rem .1rem 0; }
.home-saved-head { font-size: .72rem; font-weight: 700; letter-spacing: .06em; text-transform: uppercase; color: var(--bs-secondary-color); margin-top: .4rem; }
.home-quick .btn { margin: .15rem; border-radius: 2rem; }
.home-chips { display: flex; flex-wrap: wrap; justify-content: center; gap: .4rem; margin: 1.6rem 0 .8rem; }
.home-chip { font-size: .78rem; padding: .2rem .7rem; border-radius: 1rem; border: 1px solid var(--app-border); background: var(--app-tint); color: var(--bs-body-color); }
.home-chip a { color: inherit; }
")),
    div(class = "home-head",
      h2("Select a task"),
      p(class = "text-muted mb-0", "Sample size, power and analysis tools for community medicine, epidemiology and clinical research."),
      selectizeInput(
        "home_search",
        label = tags$span(class = "visually-hidden", "Search all calculators"),
        choices = NULL, width = "100%",
        options = list(
          placeholder = "Search calculators, e.g. two means, kappa",
          valueField = "key", labelField = "label", searchField = c("label", "answers", "module"),
          maxOptions = 12, openOnFocus = FALSE
        )
      ),
      p(class = "small mb-0", actionLink("home_go_browse", "Browse all calculators"))
    ),
    do.call(bslib::layout_column_wrap, c(list(width = "15rem", heights_equal = "row", fill = FALSE, fillable = FALSE, class = "home-tiles mt-3"),
                                         lapply(.home_tiles, tile))),
    bslib::layout_column_wrap(width = "20rem", heights_equal = "row", fill = FALSE, fillable = FALSE, class = "mt-3",
      div(class = "card home-panel", div(class = "card-body",
        h5("Study design selection guide"),
        p(class = "text-muted small",
          "A short series of questions on how the participants are selected and what is compared identifies the study design ",
          "and the corresponding calculator. A description of the study in one or two sentences may be entered instead."),
        actionButton("home_go_wizard", "Begin", class = "btn-primary"))),
      div(class = "card home-panel", div(class = "card-body",
        h5("Saved work"),
        # filled in the browser from the studies of this tab and the favorite and recent calculators (see the script below);
        # when there is nothing yet, the most used calculators are shown instead, so a first visit still has shortcuts
        div(id = "home_saved", class = "home-saved-list"),
        div(id = "home_saved_default", class = "home-quick",
          p(class = "text-muted small mb-1", "No saved work yet. Most used calculators:"),
          lapply(.home_quick_ids, function(id) actionButton(paste0("home_quick_", id), .home_module_title(id), class = "btn-outline-secondary btn-sm")))))
    ),
    div(class = "home-chips",
      span(class = "home-chip", sprintf("%d calculators, %d designs", length(module_registry()), n_designs)),
      if (!is.na(doi)) span(class = "home-chip", "DOI ", tags$a(href = paste0("https://doi.org/", doi), target = "_blank", rel = "noopener", doi)),
      span(class = "home-chip", actionLink("home_go_rpackage", "R package"))),
    tags$script(HTML(paste(
      "if (window.Shiny && Shiny.addCustomMessageHandler) {",
      "  Shiny.addCustomMessageHandler('home_scroll_top', function (msg) { window.scrollTo(0, 0); });",
      "}",
      # Saved work: read-only views of the studies kept in this tab (R/mod_studies.R) and the favorite / recent calculators (R/sidebar_personal.R)
      "(function () {",
      "  function el(tag, cls, text) { var e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; }",
      "  function render() {",
      "    var box = document.getElementById('home_saved'), dflt = document.getElementById('home_saved_default'); if (!box || !dflt) return;",
      "    box.innerHTML = ''; var any = false, studies = [];",
      "    try { var s = JSON.parse(sessionStorage.getItem('es_studies_v1')); if (s && s.studies) studies = s.studies.filter(function (x) { return x.entries && x.entries.length; }); } catch (e) {}",
      "    if (studies.length) { any = true; box.appendChild(el('div', 'home-saved-head', 'Studies'));",
      "      studies.forEach(function (x) { var a = el('a', null, x.name + ' (' + x.entries.length + (x.entries.length === 1 ? ' result)' : ' results)')); a.href = '#';",
      "        a.addEventListener('click', function (ev) { ev.preventDefault(); var t = document.querySelector('nav.navbar a[data-value=\"Studies\"]'); if (t) t.click(); }); box.appendChild(a); }); }",
      "    var p = window.esPersonal && window.esPersonal.lists ? window.esPersonal.lists() : { fav: [], recent: [] };",
      "    [['Favorite calculators', p.fav], ['Recent calculators', p.recent]].forEach(function (g) {",
      "      if (!g[1] || !g[1].length) return; any = true; box.appendChild(el('div', 'home-saved-head', g[0]));",
      "      g[1].forEach(function (t) { var a = el('a', null, t); a.href = '#'; a.addEventListener('click', function (ev) { ev.preventDefault(); window.esPersonal.open(t); }); box.appendChild(a); }); });",
      "    box.style.display = any ? '' : 'none'; dflt.style.display = any ? 'none' : '';",
      "  }",
      "  document.addEventListener('DOMContentLoaded', render);",
      "  document.addEventListener('es-personal-changed', render);",
      "  document.addEventListener('shown.bs.tab', function (ev) { if (ev.target && ev.target.getAttribute('data-value') === 'Home') render(); });",
      "  if (window.jQuery) jQuery(document).on('shiny:connected', render);",
      "})();")))
  )
}

home_server <- function(input, output, session) {
  home_finder_server(input, output, session)
  design_wizard_server(input, output, session)

  # search boxes (the big one on Home and the small one in the navbar): choose a calculator and it opens, on the design that was named
  search_table <- .home_search_table()
  for (box in c("home_search", "nav_search")) local({
    box <- box
    updateSelectizeInput(session, box, choices = search_table, server = TRUE)
    observeEvent(input[[box]], {
      key <- input[[box]]
      if (is.null(key) || !nzchar(key)) return()
      entry <- catalog_entry(key)
      catalog_open(session, entry)
      updateSelectizeInput(session, box, selected = "")
    }, ignoreInit = TRUE)
  })

  # quick links and task cards
  for (id in .home_quick_ids) local({
    id <- id
    observeEvent(input[[paste0("home_quick_", id)]], jump_to_module(session, .home_module_title(id)), ignoreInit = TRUE)
  })
  observeEvent(input$home_go_plan, nav_select("main_nav", "Plan: Sample Size", session = session), ignoreInit = TRUE)
  observeEvent(input$home_go_analyze, nav_select("main_nav", "Analyze", session = session), ignoreInit = TRUE)
  observeEvent(input$home_go_outbreak, jump_to_module(session, .home_module_title("analyze_outbreak")), ignoreInit = TRUE)
  observeEvent(input$home_go_survey, jump_to_module(session, .home_module_title("survey_selection")), ignoreInit = TRUE)
  # the examples on the task tiles open their calculator on that design
  for (k in .home_example_keys()) local({
    k <- k
    observeEvent(input[[paste0("home_ex_", k)]], catalog_open(session, catalog_entry(k)), ignoreInit = TRUE)
  })
  # the guide and the list of every calculator are on the Help page since phase 3 (R/home_help.R)
  observeEvent(input$home_go_wizard, open_help(session, "Guided questions"), ignoreInit = TRUE)
  observeEvent(input$home_go_browse, open_help(session, "Browse all calculators"), ignoreInit = TRUE)
  # "R package": the install command is on the Cite page (and, in the browser version, in the dialog of the line under the navbar)
  observeEvent(input$home_go_rpackage, {
    nav_select("main_nav", "Cite", session = session)
    session$sendCustomMessage("home_scroll_top", list())
  }, ignoreInit = TRUE)

  latex_input <- debounce(reactive(input$home_latex_sandbox), 400)

  output$home_latex_preview <- renderUI({
    raw <- latex_input()
    body <- gsub("\\${2}", "", if (is.null(raw)) "" else raw)
    tagList(
      div(id = "home_latex_output", class = "border rounded p-3 bg-body-tertiary",
          withMathJax(HTML(paste0("$$", body, "$$")))),
      tags$script(HTML(
        "if (window.MathJax && MathJax.Hub) {",
        "  MathJax.Hub.Queue(['Typeset', MathJax.Hub, 'home_latex_output']);",
        "}"
      ))
    )
  })
}

home_sandbox_ui <- function() {
  tagList(
    h4("How formulas are written in this app"),
    shiny::markdown(paste(
      "Every formula in this app is typeset with MathJax using standard",
      "LaTeX, wrapped in `$$...$$` for display-mode equations (e.g.",
      "`$$n = ...$$`). A multi-line formula is several `$$...$$` blocks",
      "one after another. Because R itself treats a single backslash as an",
      "escape character, every LaTeX backslash has to be doubled when it is",
      "written inside an R string -- `\\frac` becomes `\\\\frac`,",
      "`\\alpha` becomes `\\\\alpha`, and so on.",
      "",
      "To test an expression, type LaTeX below (without the `$$`); it is",
      "rendered as it is typed."
    )),
    textAreaInput(
      "home_latex_sandbox", NULL,
      value = "n = \\frac{Z_{1-\\alpha/2}^2\\,p(1-p)}{d^2}",
      width = "100%", rows = 2
    ),
    uiOutput("home_latex_preview")
  )
}
