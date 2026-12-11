# The Help menu in the navbar (docs/ui_teal_plan.md, phase 3; owner's choice, 1 Dec 2026). Home keeps only the tasks; the study design
# guide, the list of every calculator, the glossary, the formula notes and the comparison of the three versions moved here from Home.
# They stay one page with tabs (`home_helper`, the same tab values as before), which the navbar has as a hidden panel ("Help"):
# each item of the Help menu shows that page on its tab. Ids are unchanged, so the tests, the guide and the links keep working.

# Tab value (what input$home_helper reports, kept from before) and the title shown, in menu order.
.help_tabs <- c(
  "Guided questions" = "Study design guide",
  "Browse all calculators" = "Browse all calculators",
  "Glossary" = "Glossary",
  "Formulas & LaTeX" = "Formulas & LaTeX",
  "Three versions" = "Three versions: which one to use"
)

help_panel_ui <- function() {
  div(class = "help-page",
    help_assets(),
    h3(class = "mt-2 mb-3", "Help"),
    # not a fill item: bslib's default makes the card as tall as the window and scrolls its content inside it
    bslib::remove_all_fill(navset_card_tab(
      id = "home_helper",
      nav_panel(.help_tabs[["Guided questions"]], value = "Guided questions", br(), design_wizard_body()),
      nav_panel(.help_tabs[["Browse all calculators"]], value = "Browse all calculators", br(), home_finder_body()),
      nav_panel(.help_tabs[["Glossary"]], value = "Glossary", br(), glossary_ui()),
      nav_panel(.help_tabs[["Formulas & LaTeX"]], value = "Formulas & LaTeX", br(), home_sandbox_ui()),
      nav_panel(.help_tabs[["Three versions"]], value = "Three versions", br(),
                p("The suite is available in three forms. The table compares them; the version in use is marked."),
                versions_table_ui())
    ))
  )
}

# The Help menu itself: one link per tab of the Help page. A click reports the tab; help_server() shows the page on it.
help_menu_ui <- function() {
  do.call(bslib::nav_menu, c(
    list(title = "Help", value = "help_menu"),
    unname(Map(function(value, title) bslib::nav_item(tags$a(
      class = "dropdown-item", href = "#", `data-help-tab` = value,
      onclick = sprintf("event.preventDefault(); if (window.Shiny) Shiny.setInputValue('help_open', '%s', { priority: 'event' });", value),
      title)), names(.help_tabs), .help_tabs))
  ))
}

# Show the Help page on one of its tabs (also used by Home's "Begin" button and the "browse all calculators" link).
open_help <- function(session, tab) {
  stopifnot(tab %in% names(.help_tabs))
  # the hidden panel's link stays marked active after another tab is chosen, and Bootstrap does not show an "active" tab again
  session$sendCustomMessage("help_reset", list())
  nav_select("main_nav", "Help", session = session)
  nav_select("home_helper", tab, session = session)
  session$sendCustomMessage("home_scroll_top", list())
}

help_assets <- function() {
  tags$script(HTML(paste(
    "if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('help_reset', function (msg) {",
    "  document.querySelectorAll('nav.navbar a[data-value=\"Help\"][data-bs-toggle=\"tab\"]').forEach(function (a) {",
    "    if (!document.querySelector('.tab-pane.active[data-value=\"Help\"]')) a.classList.remove('active'); }); });")))
}

help_server <- function(input, output, session) {
  observeEvent(input$help_open, open_help(session, input$help_open), ignoreInit = TRUE)
}
