# The app also runs in the browser (a Shinylive / WebAssembly build published on GitHub Pages, ROADMAP item 15).
# The installed R package is the complete version; the browser build runs the same code but a few designs need
# compiled packages that have no WebAssembly build (none at present: TOST, Fisher and Boschloo were rewritten in R on
# 31 Oct 2026), and the simulation designs are slower. These helpers tell the user so, and say how to get the full version.

# Single place for the install instructions, so a repository rename touches one line.
.install_instructions <- paste0(
  "install.packages(\"remotes\"); remotes::install_github(\"SpaRroW410/Epidemiology_suite\"); ",
  "epidemiologysuite::run_app()"
)

# TRUE when running inside webR (the browser build).
is_browser_build <- function() identical(Sys.info()[["sysname"]], "Emscripten")

# The browser build's notice (NULL elsewhere). Since 1 Dec 2026 (docs/ui_teal_plan.md, phase 2) it is one short line under the
# navbar instead of a coloured banner holding the install code: "Browser version: runs locally in the browser" and an "R package"
# link that opens a dialog with the full text (nothing entered leaves the device; simulations are faster in the package; the
# install command). The line is hidden on phones; the same install command is in the versions table on Home and the Cite page.
browser_notice_ui <- function() {
  if (!is_browser_build()) return(NULL)
  tagList(
    tags$style(HTML("
.browser-line { align-items: center; gap: .75rem; padding: .2rem 1rem; font-size: .8rem; color: var(--bs-secondary-color);
  border-bottom: 1px solid var(--bs-border-color); background: var(--bs-body-bg); }
.browser-line a { color: var(--bs-link-color); }
#install_dialog .install-code { white-space: pre-wrap; overflow-wrap: anywhere; }
")),
    div(class = "browser-line d-none d-sm-flex", role = "note",
        span(strong("Browser version:"), " runs locally in the browser."),
        tags$a(href = "#", `data-bs-toggle` = "modal", `data-bs-target` = "#install_dialog", "R package")),
    div(class = "modal fade", id = "install_dialog", tabindex = "-1", `aria-labelledby` = "install_dialog_title", `aria-hidden` = "true",
        div(class = "modal-dialog modal-lg modal-dialog-centered",
            div(class = "modal-content",
                div(class = "modal-header",
                    h5(class = "modal-title", id = "install_dialog_title", "Browser version and R package"),
                    tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = "Close")),
                div(class = "modal-body",
                    p("This browser version runs entirely on this device; nothing that is entered is sent anywhere. Simulation ",
                      "designs run when Calculate is pressed and are faster in the installed R package."),
                    p("To install the R package, run in R:"),
                    tags$pre(class = "install-code", .noWS = c("after-begin", "before-end"), HTML(paste0("<code>", gsub("<", "&lt;", gsub("&", "&amp;", gsub("; ", "\n", .install_instructions, fixed = TRUE), fixed = TRUE), fixed = TRUE), "</code>"))),
                    p(class = "small text-muted mb-0", "The same command is given on the Cite page and under \"Three versions: which one should I use?\" on Home.")))))
  )
}

# TRUE in the server version deployed to Posit Connect Cloud (tools/connect/app.R sets the option); the phones use this one.
# EPIDEMIOLOGYSUITE_SERVER_VERSION=true does the same for a local run (used by tools/ui-audit/a11y.R to check the notice).
is_server_version <- function() isTRUE(getOption("epidemiologysuite.server_version", FALSE)) ||
  identical(tolower(Sys.getenv("EPIDEMIOLOGYSUITE_SERVER_VERSION")), "true")

# A one-line notice in the server version only (NULL elsewhere): unlike the browser version, what is typed is sent to the server.
# It can be closed; it stays closed for the rest of the visit in that tab.
server_notice_ui <- function() {
  if (!is_server_version()) return(NULL)
  div(
    id = "server_notice", class = "alert alert-info alert-dismissible py-1 px-3 mb-0 rounded-0 small", role = "note",
    strong("Server version. "),
    "What you type is sent to the server to calculate the results. The app does not ask who you are and does not save your inputs ",
    "to disk; they are held in memory while needed (a few simulation results are kept for a while so a repeat is instant).",
    tags$button(type = "button", class = "btn-close py-1", `aria-label` = "Close", `data-bs-dismiss` = "alert",
                onclick = "try { sessionStorage.setItem('es_server_notice_closed', '1'); } catch (e) {}"),
    tags$script(HTML("try { if (sessionStorage.getItem('es_server_notice_closed') === '1') { var n = document.getElementById('server_notice'); if (n) n.remove(); } } catch (e) {}"))
  )
}

# A function of a large package that only a few calculators use (lme4 for the mixed-model simulations, survival for RMST and the
# weighted log-rank test), looked up by name. Written this way, shinylive does not bundle the package with the browser build's first
# download (it bundles every package written as pkg::fn), and the browser build does not load it at start-up: the first calculation
# that needs it downloads and loads it (webR's webr::install()), which takes a few seconds once. Elsewhere the package is a normal
# dependency and this is getExportedValue().
.pkg_fn <- function(pkg, name) {
  if (!isNamespaceLoaded(pkg) && is_browser_build() && !requireNamespace(pkg, quietly = TRUE)) {
    tryCatch(getExportedValue("webr", "install")(pkg, quiet = TRUE), error = function(e) NULL)
  }
  .require_pkg(pkg, sprintf("This calculation (it uses %s::%s())", pkg, name))
  getExportedValue(pkg, name)
}
