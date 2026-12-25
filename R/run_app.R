# Entry points of the package: builds the navbar shell and wires up modules
# from the registry in registry.R. Adding a new calculator = append to
# module_registry() and to the right group of module_workbenches; nothing in this
# file needs to change beyond that.

#' Run the epidemiologysuite application
#'
#' Starts the sample size / power calculator in the default web browser (or the
#' RStudio viewer). Blocks until the app is stopped.
#'
#' @param calculator Optional: open the app straight on one calculator. Either a design key from [ss_find()]
#'   (the `key` column) or a few words describing it (the best match of [ss_find()] is opened).
#' @param ... Passed on to [shiny::runApp()], e.g. `port = 8080`,
#'   `host = "0.0.0.0"` or `launch.browser = FALSE`.
#' @return Does not return while the app is running.
#' @examples
#' if (interactive()) {
#'   run_app()
#'   run_app(calculator = "kappa")   # open on the best match of ss_find("kappa")
#' }
#' @export
run_app <- function(calculator = NULL, ...) {
  shiny::runApp(epidemiologysuite_app(calculator = calculator), ...)
}

#' Build the epidemiologysuite Shiny app object
#'
#' The app object itself, without running it -- for `shiny::runApp()`, for the
#' root `app.R` used during development, and for deployment or testing
#' (e.g. `shiny::testServer()`, shinytest2).
#'
#' @param lazy If `TRUE` (the default) only a few basic calculators are built when the app
#'   starts and the others are loaded when opened, and in the background with a progress bar,
#'   which makes the first screen much faster; `FALSE` builds every calculator up front.
#'   The default can be changed with `options(epidemiologysuite.lazy = FALSE)`.
#' @param calculator Optional design key or search words (see [run_app()]): the calculator the app opens on. Defaults to the
#'   environment variable `EPIDEMIOLOGYSUITE_OPEN` when it is set (for a deployment that should open on one calculator), else none.
#' @return A [shiny::shinyApp()] object.
#' @examples
#' app <- epidemiologysuite_app()
#' class(app)
#' if (interactive()) shiny::runApp(app)
#' @export
epidemiologysuite_app <- function(lazy = getOption("epidemiologysuite.lazy", TRUE),
                                    calculator = if (nzchar(Sys.getenv("EPIDEMIOLOGYSUITE_OPEN"))) Sys.getenv("EPIDEMIOLOGYSUITE_OPEN")) {
  start_key <- if (is.null(calculator)) NULL else .resolve_calculator(calculator)
  registry <- module_registry()
  registry_by_id <- setNames(registry, vapply(registry, `[[`, character(1), "id"))
  # Modules that exist at start-up; the others are placeholders filled by lazy_module_loader() (lazy_modules.R).
  core_ids <- if (isTRUE(lazy)) intersect(lazy_core_modules, names(registry_by_id)) else names(registry_by_id)

  # One top-navbar item per workbench (module_workbenches in registry.R); inside
  # it a vertical list of modules under one small header per group
  # (bslib::navset_pill_list turns a bare string into a header). bslib dropdowns
  # cannot nest and 15 of them no longer fit one navbar, hence the sidebar.
  # jump_to_module() (registry.R) selects the workbench and then the module, so
  # the Home hub and wizard buttons work whichever workbench a module is in.
  pending_titles <- vapply(registry[!names(registry_by_id) %in% core_ids], `[[`, character(1), "title")
  workbench_panels <- lapply(module_workbenches, function(wb) {
    items <- unlist(lapply(wb$groups, function(g) {
      c(list(g$title), lapply(g$module_ids, function(mid) {
        m <- registry_by_id[[mid]]
        # the one-line description shows on hover: set as the link's title attribute by sidebar_filter_assets() (R/sidebar_filter.R),
        # so the link's text stays exactly the calculator's title (the phone drop-down and the browser tests read it)
        nav_panel(title = m$title, if (m$id %in% core_ids) m$ui(m$id) else lazy_placeholder(m$id))
      }))
    }), recursive = FALSE)
    # a workbench opens on its first module unless it names another (Plan lists Effect Sizes first and opens on Proportions)
    opens_on <- if (!is.null(wb$open_on)) list(selected = registry_by_id[[wb$open_on]]$title)
    nav_panel(
      title = wb$title,
      do.call(navset_pill_list, c(
        list(id = wb$nav_id, widths = c(3, 9), well = FALSE),
        opens_on,
        items
      ))
    )
  })

  home_panel <- nav_panel("Home", home_panel_ui())

  # do.call() lets us pass a variable-length, dynamically built list of nav
  # panels as page_navbar()'s "..." argument -- equivalent to calling
  # page_navbar(title = ..., theme = ..., home_panel, workbench_panels[[1]], ...)
  # but built from the module_workbenches loop above instead of hardcoded.
  # id = "main_nav" lets the Home hub jump to a workbench programmatically via
  # bslib::nav_select("main_nav", ...) -- see jump_to_module() in registry.R.
  ui <- do.call(page_navbar, c(
    list(
      id = "main_nav", title = "Epidemiological suite", lang = "en",
      theme = bs_theme(
        version = 5,
        bootswatch = "litera",
        # litera's blue (#4582ec) has a contrast of 3.7:1 against white; WCAG AA needs 4.5:1 for normal-size text
        primary = .theme_colours[["primary"]],
        # the same limit for litera's grey buttons (#adb5bd, 2.1:1) and its white-on-teal / white-on-amber alerts (3.0:1, 2.0:1)
        secondary = .theme_colours[["secondary"]], info = .theme_colours[["info"]],
        warning = .theme_colours[["warning"]], danger = .theme_colours[["danger"]], success = .theme_colours[["success"]],
        # A local font stack, not bslib::font_google(): that downloads the font when the first page is
        # rendered, so the app could not start without internet (a Shinylive/offline build, a locked-down
        # server). "Source Serif 4" is used if it is installed on the viewer's machine.
        base_font = font_collection("Source Serif 4", "Georgia", "Cambria", "Times New Roman", "serif"),
        heading_font = font_collection("Source Serif 4", "Georgia", "Cambria", "Times New Roman", "serif"),
        "font-size-base" = "0.95rem",
        # teal scheme (docs/ui_teal_plan.md, phase 1): the light tint and border for selected rows, highlighted cells and
        # panels, links in the primary colour, and a lighter teal for text and links on the dark background
        "primary-bg-subtle" = .theme_tokens[["tint"]], "primary-border-subtle" = .theme_tokens[["border"]],
        "primary-text-emphasis" = .theme_colours[["primary"]], "link-color" = .theme_colours[["primary"]],
        "primary-text-emphasis-dark" = .theme_tokens[["dark_primary"]], "link-color-dark" = .theme_tokens[["dark_primary"]],
        "primary-bg-subtle-dark" = .theme_tokens[["dark_tint"]], "primary-border-subtle-dark" = .theme_tokens[["dark_border"]],
        "table-active-bg-factor" = 1, "table-active-bg" = .theme_tokens[["tint"]]
      ),
      header = tagList(browser_notice_ui(), server_notice_ui(), studies_assets(), tags$style(HTML(.workbench_css)), tags$style(HTML(.calculator_layout_css)), pct_assets(), accessibility_script(), phone_shell_assets(), sidebar_filter_assets(), sidebar_personal_assets(),
                       if (length(pending_titles)) lazy_sidebar_assets(pending_titles, show_progress = .background_load_enabled()))
    ),
    list(home_panel),   # task-first Home since 1 Dec 2026 (docs/ui_teal_plan.md, phase 3); its old "Find a calculator" section is the Help page
    workbench_panels,
    list(nav_panel("Studies", studies_ui()), nav_panel("Cite", cite_ui())),
    # the Help menu (guide, every calculator, glossary, formulas, versions) and the page it opens, hidden from the navbar itself
    list(help_menu_ui(), bslib::nav_panel_hidden(value = "Help", help_panel_ui())),
    # light / dark switch (starts from the viewer's operating-system setting)
    list(bslib::nav_item(nav_search_ui()), bslib::nav_item(bslib::input_dark_mode(id = "dark_mode")))
  ))

  server <- function(input, output, session) {
    home_server(input, output, session)
    help_server(input, output, session)
    sidebar_personal_server(input, session)    # favourites and recent: also saved to a file when run on the user's own computer
    cite_server(input, output, session)
    studies_server(input, output, session)
    # opened on one calculator, by a link ending in ?open=<design key> (ss_app_start(), the addins) or by run_app(calculator = ...):
    # go there once the page is connected (the navbar's value arrives first). The link wins, so a running app can be pointed at
    # another calculator without a restart.
    observeEvent(input$main_nav, {
      key <- .url_open_key(session$clientData$url_search)
      if (is.null(key)) key <- start_key
      if (!is.null(key)) catalog_open(session, catalog_entry(key))
    }, once = TRUE)
    for (m in registry[names(registry_by_id) %in% core_ids]) {
      m$server(m$id)
    }
    if (length(core_ids) < length(registry)) {
      loader <- lazy_module_loader(session, registry, core_ids)
      # jump_to_module() (registry.R) loads a module before selecting it
      session$userData$ensure_module_title <- loader$ensure_title
      # opening a not-yet-loaded calculator from its sidebar loads it at once
      for (wb in module_workbenches) local({
        nav_id <- wb$nav_id
        observeEvent(input[[nav_id]], loader$ensure_title(input[[nav_id]]), ignoreNULL = TRUE)
      })
      # the browser reports each inserted calculator once its inputs are bound; then its server starts
      observeEvent(input$lazy_bound, for (id in input$lazy_bound$ids) loader$start_server(id), ignoreNULL = TRUE)
      loader$start_background()
    }
  }

  app <- shinyApp(ui, server)
  attr(app, "ui_tags") <- ui   # for tests that inspect the page without a browser
  app
}

# Theme colours that replace litera's: each reaches the WCAG AA contrast of 4.5:1 against white (checked in test-accessibility.R).
# Teal scheme since 1 Dec 2026 (docs/ui_teal_plan.md, phase 1): primary teal #0e5a6a (was blue #2a66cf). The info colour was a
# teal too (#0b7285), too close to the new primary for an information box to be told apart from a primary button, so it is a
# muted indigo now. Warning, danger, success and the greys are unchanged.
.theme_colours <- c(primary = "#0e5a6a", secondary = "#5d6770", info = "#475389", warning = "#8a5300", danger = "#c62828", success = "#157347")

# The other colours of the teal scheme. tint: selected rows, highlighted cells, panels; border: their outline; navbar: the solid
# top bar (white text on it); dark_*: the same roles on the dark background, where the primary teal itself is too dark to read.
.theme_tokens <- c(tint = "#e6f1f3", border = "#a9cdd5", navbar = "#0e5a6a", navbar_dark = "#0b4652",
                   dark_primary = "#5fb8c9", dark_on_primary = "#0b1f24", dark_tint = "#0d2f36", dark_border = "#1f5f6b")

# The CSS below names the teal-scheme colours as @TOKEN@ placeholders, filled in from .theme_tokens here.
.fill_theme_tokens <- function(css) {
  map <- c(TINT = "tint", BORDER = "border", NAVBAR = "navbar", NAVBARDARK = "navbar_dark", DPRIMARY = "dark_primary",
           DONPRIMARY = "dark_on_primary", DTINT = "dark_tint", DBORDER = "dark_border")
  for (k in names(map)) css <- gsub(paste0("@", k, "@"), .theme_tokens[[map[[k]]]], css, fixed = TRUE)
  stopifnot(!grepl("@[A-Z]+@", css))
  css
}

# Styling for the workbench sidebars: a scrollable, sticky module list whose group
# headers are small caps labels (navset_pill_list renders them as .navbar-brand
# items, which are far too large for a list heading). On phones the list stacks
# above the calculator, so its height is capped.
.workbench_css <- .fill_theme_tokens(paste0(info_tip_css, "
/* teal scheme (docs/ui_teal_plan.md, phase 1): a solid teal top bar with white text and a white line under the active tab; a
   darker teal in dark mode. On a phone the tabs are a bar at the bottom (phone_shell.R), which keeps its own colours; only the
   title bar at the top turns teal there. */
:root { --app-tint: @TINT@; --app-border: @BORDER@; --app-navbar: @NAVBAR@; }
html[data-bs-theme='dark'] { --app-tint: @DTINT@; --app-border: @DBORDER@; --app-navbar: @NAVBARDARK@; }
nav.navbar.navbar-default { background-color: var(--app-navbar) !important; border-bottom: 0; }
nav.navbar .navbar-brand { color: #fff !important; }
@media (min-width: 576px) {
  nav.navbar .navbar-nav > li > .nav-link { color: rgba(255, 255, 255, .88) !important; }
  nav.navbar .navbar-nav > li > .nav-link:hover, nav.navbar .navbar-nav > li > .nav-link:focus-visible { color: #fff !important; }
  nav.navbar .navbar-nav > li > .nav-link.active { color: #fff !important; box-shadow: inset 0 -3px 0 #fff; }
  nav.navbar .navbar-extras bslib-input-dark-mode { --text-1: #fff; --text-2: #fff; --text-1-light: #fff; --text-2-light: #fff; --text-1-dark: #fff; --text-2-dark: #fff; }
}
nav.navbar .navbar-toggler { border-color: rgba(255, 255, 255, .6); }
nav.navbar .navbar-toggler-icon { filter: invert(1); }
/* actionButton(class = btn-link) also gets btn-default, which litera paints as a filled grey button: keep it a link */
.btn.btn-default.btn-link { background: transparent; border-color: transparent; color: var(--bs-link-color); box-shadow: none; }
.btn.btn-default.btn-link:hover, .btn.btn-default.btn-link:focus-visible { color: var(--bs-link-hover-color, var(--bs-link-color)); text-decoration: underline; }
/* selected rows, highlighted cells and panels in the light tint */
.table-active, .table > tbody > tr.active > td, .selectize-dropdown .active { background-color: var(--app-tint) !important; }
/* Bootstrap paints a table's active cell with an overlay (--bs-table-bg-state) set when the theme is built, so in light colours:
   in dark mode that put white text on the light tint. The overlay follows the theme's tint instead. */
.table > :not(caption) > * > .table-active, .table > :not(caption) > .table-active > * { --bs-table-bg-state: var(--app-tint); --bs-table-color-state: var(--bs-emphasis-color); }
.table-primary { --bs-table-bg: var(--app-tint); --bs-table-border-color: var(--app-border); }
/* dark mode: the primary teal is too dark on the dark background, so its text, outlines and selected controls use a lighter teal */
html[data-bs-theme='dark'] .btn-primary { --bs-btn-bg: @DPRIMARY@; --bs-btn-border-color: @DPRIMARY@; --bs-btn-color: @DONPRIMARY@; --bs-btn-hover-bg: #7ccad8; --bs-btn-hover-border-color: #7ccad8; --bs-btn-hover-color: @DONPRIMARY@; --bs-btn-active-bg: #7ccad8; --bs-btn-active-color: @DONPRIMARY@; --bs-btn-disabled-bg: @DPRIMARY@; --bs-btn-disabled-color: @DONPRIMARY@; }
html[data-bs-theme='dark'] .form-check-input:checked { background-color: @DPRIMARY@; border-color: @DPRIMARY@; }
html[data-bs-theme='dark'] .form-check-input:focus { border-color: @DPRIMARY@; box-shadow: 0 0 0 .25rem rgba(95, 184, 201, .25); }
html[data-bs-theme='dark'] .text-primary { color: @DPRIMARY@ !important; }
html[data-bs-theme='dark'] .nav-pills .nav-link.active, html[data-bs-theme='dark'] .nav-pills .show > .nav-link { background-color: @DPRIMARY@ !important; color: @DONPRIMARY@ !important; }
.design-card summary { cursor: pointer; }
.dc-unsourced { color: var(--bs-warning-text-emphasis); cursor: help; }   /* the design cards' mark for a statement with no confirmed source */
.navbar-extras { display: flex; align-items: center; gap: .5rem; margin-left: auto; }   /* the search box and the dark-mode switch, at the right end */
.navbar-extras .form-group { margin-bottom: 0; }
.navbar .selectize-input { padding: .2rem .6rem; min-height: 0; font-size: .85rem; border-radius: 1rem; }
.navbar .selectize-input, .navbar .selectize-input input, .navbar .selectize-dropdown { color: var(--bs-body-color) !important; }
.navbar .selectize-input input::placeholder { color: var(--bs-secondary-color); }
.navbar .selectize-dropdown { min-width: 26rem; right: 0; left: auto !important; }
html { scroll-padding-bottom: 7rem; }   /* a focused input is scrolled clear of the pinned result below */
/* a short calculator result stays at the bottom of the window while the inputs above it are changed */
.pin-result { position: sticky; bottom: 0; z-index: 5; background: var(--bs-body-bg); border-top: 2px solid var(--bs-primary);
  box-shadow: 0 -6px 12px rgba(0, 0, 0, .07); padding: .5rem .25rem .25rem; margin-bottom: .5rem; }   /* the dark-mode switch sits at the right end of the navbar */
/* the darker light-mode colours above (secondary, danger, warning) are too dark for the dark background */
html[data-bs-theme='dark'] .btn-outline-secondary { --bs-btn-color: #adb5bd; --bs-btn-border-color: #adb5bd; --bs-btn-hover-bg: #adb5bd; --bs-btn-hover-border-color: #adb5bd; --bs-btn-hover-color: #212529; --bs-btn-active-bg: #adb5bd; --bs-btn-active-color: #212529; --bs-btn-disabled-color: #adb5bd; --bs-btn-disabled-border-color: #adb5bd; }
html[data-bs-theme='dark'] .btn-outline-primary { --bs-btn-color: @DPRIMARY@; --bs-btn-border-color: @DPRIMARY@; --bs-btn-hover-bg: @DPRIMARY@; --bs-btn-hover-border-color: @DPRIMARY@; --bs-btn-hover-color: @DONPRIMARY@; --bs-btn-active-bg: @DPRIMARY@; --bs-btn-active-color: @DONPRIMARY@; --bs-btn-disabled-color: @DPRIMARY@; --bs-btn-disabled-border-color: @DPRIMARY@; }
html[data-bs-theme='dark'] .btn-outline-danger { --bs-btn-color: #ea868f; --bs-btn-border-color: #ea868f; --bs-btn-hover-bg: #c62828; --bs-btn-hover-border-color: #c62828; --bs-btn-hover-color: #fff; }
html[data-bs-theme='dark'] .text-danger { color: #ea868f !important; }
html[data-bs-theme='dark'] .text-warning { color: #ffda6a !important; }
.tab-pane > .row > .col-sm-3 > ul.nav-stacked {
  position: sticky; top: 4.5rem; max-height: calc(100vh - 6rem); overflow-y: auto;
  padding-right: .5rem;
  flex-direction: column; flex-wrap: nowrap; /* Bootstrap 5 .nav wraps; a capped height would otherwise make columns */
}
.tab-pane > .row > .col-sm-3 > ul.nav-stacked > li.navbar-brand {
  display: block; margin: .9rem 0 .2rem 0; padding: 0;
  font-size: .72rem; font-weight: 700; letter-spacing: .06em; text-transform: uppercase;
  color: var(--bs-secondary-color, #6c757d);
  white-space: normal; overflow-wrap: anywhere; line-height: 1.3;   /* a long group name wraps instead of being cut off */
}
.tab-pane > .row > .col-sm-3 > ul.nav-stacked > li > a { padding: .3rem .6rem; font-size: .9rem; }
@media (max-width: 575.98px) {
  .tab-pane > .row > .col-sm-3 > ul.nav-stacked { position: static; max-height: 40vh; }
}
"))
