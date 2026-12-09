# Shared rendering helper for formula display, used by every mod_*.R's
# "Formula / Help" tab in place of a bare withMathJax(HTML(...)) call.
# Centralizes the MathJax rendering plus a collapsible raw-LaTeX view with a
# copy-to-clipboard button, so all modules render formulas identically (SDD
# 4.2: content is data, rendered generically) and every formula's LaTeX
# source becomes visible/copyable without editing 24 files' content.

.formula_block_counter <- local({
  n <- 0L
  function() {
    n <<- n + 1L
    n
  }
})

render_formula_block <- function(latex) {
  raw_id <- paste0("formula_raw_", .formula_block_counter())
  tagList(
    div(class = "formula-block", withMathJax(HTML(latex))),
    tags$details(
      tags$summary("Show LaTeX source"),
      tags$pre(
        tags$code(id = raw_id, latex),
        style = "white-space: pre-wrap;"
      ),
      tags$button(
        "Copy", type = "button",
        class = "btn btn-sm btn-outline-secondary mt-1",
        onclick = sprintf(
          paste0(
            "navigator.clipboard.writeText(document.getElementById('%s').innerText)",
            ".then(function(btn){ return function(){",
            "  var old = btn.innerText; btn.innerText = 'Copied!';",
            "  setTimeout(function(){ btn.innerText = old; }, 1500);",
            "}; }(this));"
          ),
          raw_id
        )
      )
    )
  )
}

# Explicit "Calculate" button for Monte Carlo designs (ROADMAP F9/P1#7):
# these simulate (and refit models, or search over thousands of replicates)
# rather than solve a closed form, so recomputing on every keystroke would
# make one user's slow design freeze the single R process for everyone else
# on the same app instance. Paired with the server-side pattern in each
# affected module: the reactive depends on the design radio (so switching
# TO a Monte Carlo design still computes once with its current defaults)
# and the Calculate button, but isolates every other input so typing in a
# numeric field no longer re-triggers the simulation. On a server the
# calculation itself runs in a background R process (background.R), and the
# button says "Calculating..." until it is done.
monte_carlo_calculate_ui <- function(ns, note = "can take a few seconds. Set the inputs above, then click Calculate.") {
  tagList(
    div(class = "alert alert-warning small", strong("Monte Carlo simulation: "), note,
        if (is_browser_build()) " In the browser version the first run may also download a package it needs, once."),
    bslib::input_task_button(ns("calculate"), "Calculate", label_busy = "Calculating...", type = "primary")
  )
}

# A folded "Advanced options" section for the inputs most people leave alone (the sidedness of the test, an optional finite-population
# size, an allocation ratio). Closed by default. `condition` is the JavaScript condition under which the section exists at all, so a
# design with nothing advanced to show does not get an empty section; inputs inside keep their own conditionalPanel()s. A collapsed
# section still holds live inputs: their values are bound and used whether or not it is open.
advanced_options_ui <- function(ns, ..., condition = NULL, title = "Advanced options", id = "adv_acc") {
  panel <- bslib::accordion(
    id = ns(id), open = FALSE, class = "mb-3",
    bslib::accordion_panel(title, value = "advanced", ...)
  )
  if (is.null(condition)) panel else conditionalPanel(condition = condition, panel)
}

# Results export (ROADMAP P1 item 9 / finding F10): a copy-able sample-size
# justification paragraph, CSV/JSON downloads, and a citation download
# (BibTeX/RIS), generic across every design -- calc_export.R's functions
# take a design title + ss_result (calc_result.R) + citation/backend, all
# already known to each module's own content_*.R. One UI block
# (`export_controls_ui()`) and one server call (`render_export_handlers()`)
# per module; add both once, not per design.
export_controls_ui <- function(ns) {
  # "Add this result to [Study v] Add" (Studies, R/mod_studies.R), then the export panel,
  # folded by default: most visits only want the number, and a closed panel is not rendered until it is opened
  tagList(study_add_ui(ns), export_accordion_ui(ns))
}

# The folded export panel on its own (the result card of calculator_layout_ui() places "Add to study" elsewhere).
export_accordion_ui <- function(ns) {
  tagList(bslib::accordion(
    id = ns("export_acc"), open = FALSE, class = "mt-3",
    bslib::accordion_panel(
      "Export this result: protocol paragraph, CSV, JSON, citation", value = "export",
      p(class = "text-muted small",
        "A ready-to-paste justification paragraph for a protocol or ethics submission."),
      verbatimTextOutput(ns("justification_text")),
      tags$button(
        "Copy paragraph", type = "button",
        class = "btn btn-sm btn-outline-secondary mb-2",
        onclick = sprintf(
          paste0(
            "navigator.clipboard.writeText(document.getElementById('%s').innerText)",
            ".then(function(btn){ return function(){",
            "  var old = btn.innerText; btn.innerText = 'Copied!';",
            "  setTimeout(function(){ btn.innerText = old; }, 1500);",
            "}; }(this));"
          ),
          ns("justification_text")
        )
      ),
      div(
        downloadButton(ns("download_csv"), "CSV", class = "btn-sm btn-outline-secondary"),
        downloadButton(ns("download_json"), "JSON", class = "btn-sm btn-outline-secondary"),
        downloadButton(ns("download_bibtex"), "Citation (BibTeX)", class = "btn-sm btn-outline-secondary"),
        downloadButton(ns("download_ris"), "Citation (RIS)", class = "btn-sm btn-outline-secondary")
      )
    )
  ))
}

#' Wire the export_controls_ui() outputs into a module's server
#'
#' @param output The module's own `output`
#' @param result The module's own `result` reactive -- must return
#'   `list(ok, value, message)` exactly as every module's existing
#'   `tryCatch()`-wrapped design dispatch already does; `value` is the
#'   `ss_result` returned by whichever `calc_*()` function was called.
#' @param content_fn A plain function (not a reactive -- called from
#'   inside each output's own reactive context, so a plain `input$design`
#'   read inside it already establishes the right dependency) returning
#'   that design's `content_*.R` entry: `list(title, citation, backend)`
#'   (`backend` optional).
#' @param value_fn Extracts the `ss_result` from what `result()` returns;
#'   defaults to `res$value`, the shape every module's dispatch already
#'   uses. Override only for the rare module whose `result` reactive
#'   returns more than one `ss_result` in one go (e.g. Meta-Analysis Power
#'   bundles a required-k result with a companion achieved-power one) --
#'   pick whichever one is this module's own headline answer.
#' @noRd
render_export_handlers <- function(output, result, content_fn, value_fn = function(res) res$value, card = FALSE, eager = TRUE,
                                   headline_fn = NULL, source_fn = NULL) {
  # the "Source of estimate" field (source_estimate_input(), phase 7), if the calculator has one: "" when it has none or it is empty
  src <- function() if (is.function(source_fn)) .source_text(tryCatch(source_fn(), error = function(e) NULL)) else ""
  build <- function(fn) {
    res <- result()
    req(res$ok)
    entry <- content_fn()
    fn(value_fn(res), entry)
  }
  # Reuses calc_export.R's own BibTeX-key slugifier so a design's exported
  # files are named after it (e.g. "epidemiologysuite_two_independent_
  # proportions.csv") instead of a generic name every design would collide on.
  slug <- function() .citation_key(content_fn()$title)
  # Studies: "Add to study" and the recent calculations (R/mod_studies.R)
  study_capture_server(result, content_fn, value_fn, source_fn = src)

  # the calculator's id, for the inputs it shows in percent (R/mod_shared_percent.R)
  module_id <- tryCatch(sub("-$", "", shiny::getDefaultReactiveDomain()$ns("")), error = function(e) "")
  pct <- !is.null(.percent_input_specs[[if (length(module_id) && nzchar(module_id)) module_id else ""]])
  output$justification_text <- renderText({
    build(function(v, entry) format_justification(entry$title, v, entry$citation, entry$backend,
                                                   display = .percent_display(module_id, v$inputs), source = src(),
                                                   result_display = .percent_result_display(module_id, v),
                                                   headline = .study_headline_fields(module_id, names(v))))
  })
  # the result card of calculator_layout_ui() (docs/ui_teal_plan.md, phase 5), with a headline read from the result
  if (isTRUE(card)) render_result_card(output, result, content_fn,
                                       headline_fn = if (is.null(headline_fn)) function() .generic_headline(result(), value_fn) else headline_fn,
                                       eager = eager)
  output$download_csv <- downloadHandler(
    filename = function() paste0("epidemiologysuite_", slug(), ".csv"),
    content = function(file) writeLines(build(function(v, entry) {
      x <- ss_result_to_csv(v)
      # the CSV keeps the exact fractions; a calculator that shows percent says so in a note column
      if (pct) { l <- strsplit(x, "\n", fixed = TRUE)[[1]]; l[1] <- paste0(l[1], ",\"units_note\""); l[-1] <- paste0(l[-1], ",\"", .pct_units_note, "\""); x <- paste(l, collapse = "\n") }
      x
    }), file)
  )
  output$download_json <- downloadHandler(
    filename = function() paste0("epidemiologysuite_", slug(), ".json"),
    content = function(file) writeLines(build(function(v, entry) {
      x <- ss_result_to_json(v)
      if (pct) x <- sub("\\}$", paste0(",\"units_note\":\"", .pct_units_note, "\"}"), x)
      x
    }), file)
  )
  output$download_bibtex <- downloadHandler(
    filename = function() paste0("epidemiologysuite_", slug(), ".bib"),
    content = function(file) {
      writeLines(build(function(v, entry) format_citation_bibtex(entry$title, entry$citation)), file)
    }
  )
  output$download_ris <- downloadHandler(
    filename = function() paste0("epidemiologysuite_", slug(), ".ris"),
    content = function(file) {
      writeLines(build(function(v, entry) format_citation_ris(entry$title, entry$citation)), file)
    }
  )
}

# Power / sensitivity curves (ROADMAP P1 item 10): "required n vs. effect
# size" and "required n vs. power", computed by calc_curve.R's
# ss_curve_points() from the design's own calc_*() function and current
# inputs -- base R graphics (plot()), no new dependency.
power_curves_ui <- function(ns) {
  # folded by default; the plots are not drawn (so not computed) until the panel is opened
  bslib::accordion(
    id = ns("curves_acc"), open = FALSE, class = "mt-2",
    bslib::accordion_panel(
      "Power / sensitivity curves", value = "curves",
      p(class = "text-muted small",
        "Every other input held at its current value. A point where the",
        "formula has no solution (e.g. an effect size outside its valid",
        "range) is simply omitted, not fabricated."),
      uiOutput(ns("curve_unavailable")),
      # Only shown for a design whose curve is too slow to recompute on every
      # input change (see render_power_curves()'s `gated`). The button is
      # static so its click count survives re-renders of the rest of the block.
      conditionalPanel(
        condition = sprintf("output['%s'] == 'yes'", ns("curve_gated")),
        uiOutput(ns("curve_gate_note")),
        actionButton(ns("curve_go"), "Compute / recompute curves", class = "btn-sm btn-outline-primary mb-2")
      ),
      plotOutput(ns("curve_effect"), height = "260px"),
      plotOutput(ns("curve_power"), height = "260px")
    )
  )
}

#' Wire power_curves_ui() outputs into a module's server
#'
#' @param output The module's own `output`.
#' @param curve_spec A plain function (not a reactive -- called from inside
#'   each output's own reactive context, like `content_fn` in
#'   `render_export_handlers()`, so a bare `input$design` read inside it
#'   already establishes the right dependency) returning either `NULL`
#'   (this design has no curve wiring) or
#'   `list(calc_fn, args, effect = list(param, values, label, title),
#'   power = list(param, values, label, title), gated)`.
#'   - Each axis's optional `title` replaces the default plot title; a
#'     precision-based design uses the second axis for its precision
#'     target (e.g. a CI width) instead of power.
#'   - `gated = list(note = "...")` marks a design whose calc_fn is too
#'     slow to recompute on every input change: its curves are computed only
#'     when the user clicks "Compute / recompute curves", and are never shown
#'     for inputs other than the ones they were computed from. Requires
#'     `input`.
#' @param input The module's own `input`; needed only for gated designs.
#' @noRd
# --- plot colours for light and dark mode (CHECKLIST UI-12) ------------------------------------------------------------------
# Base-graphics plots are images, so the page's dark mode does not reach them: each plot asks which mode the page is in (the
# navbar switch, input$dark_mode of the root session; reading it also redraws the plot when the switch is used) and takes its
# colours from here. Every colour has a contrast of at least 3:1 against its background (tests/testthat/test-plot_palette.R).
.plot_palette <- function(dark = FALSE) {
  if (isTRUE(dark)) list(bg = "#212529", fg = "#dee2e6", muted = "#adb5bd", line = "#dee2e6", accent = "#ea868f", grey = "#9aa4ad",
                         series = c(susceptible = "#6ea8fe", exposed = "#ffc107", infectious = "#ea868f", removed = "#adb5bd"))
  else list(bg = "#ffffff", fg = "#212529", muted = "#5d6770", line = "#212529", accent = "#b22222", grey = "#6c757d",
            series = c(susceptible = "#2C7BB6", exposed = "#9a6700", infectious = "#C0392B", removed = "#6c757d"))
}

.plot_is_dark <- function(session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) return(FALSE)
  mode <- tryCatch(session$rootScope()$input$dark_mode, error = function(e) NULL)
  identical(mode, "dark")
}

# Sets the page-matching background and text colours for the plot being drawn and returns the palette; the caller restores par().
.plot_start <- function(..., dark = .plot_is_dark()) {
  pal <- .plot_palette(dark)
  op <- graphics::par(bg = pal$bg, fg = pal$fg, col = pal$line, col.axis = pal$fg, col.lab = pal$fg, col.main = pal$fg,
                      col.sub = pal$fg, ...)
  list(pal = pal, op = op)
}

render_power_curves <- function(output, curve_spec, input = NULL) {
  gated_store <- reactiveVal(NULL)
  # an axis whose argument the calculator takes in percent is drawn in percent (docs/ui_teal_plan.md, phase 6)
  dom <- shiny::getDefaultReactiveDomain()
  module_id <- if (is.null(dom)) NULL else sub("-$", "", dom$ns(""))
  axis_scale <- function(spec, axis) {
    kind <- .percent_kind(module_id, axis$param, spec$args)
    label <- if (!is.null(axis$label)) axis$label else axis$param
    if (is.null(kind)) return(list(f = 1, label = label))
    list(f = 100, label = paste0(label, if (kind == "points") " (percentage points)" else " (%)"))
  }

  is_gated <- function(spec) !is.null(spec) && !is.null(spec$gated)
  store_matches <- function(store, spec) {
    !is.null(store) && is_gated(spec) &&
      identical(store$args, spec$args) &&
      identical(store$effect_param, spec$effect$param)
  }

  output$curve_unavailable <- renderUI({
    spec <- curve_spec()
    if (is.null(spec)) {
      div(class = "text-muted small", "Power curves are not yet available for this design.")
    }
  })
  output$curve_gated <- renderText({
    if (is_gated(curve_spec())) "yes" else "no"
  })
  outputOptions(output, "curve_gated", suspendWhenHidden = FALSE)
  output$curve_gate_note <- renderUI({
    spec <- curve_spec()
    if (!is_gated(spec)) return(NULL)
    fresh <- store_matches(gated_store(), spec)
    div(class = if (fresh) "text-muted small" else "alert alert-warning small",
        strong("Slow calculation: "), spec$gated$note,
        if (!fresh) " The curves below are not shown until you click the button; they are never shown for inputs other than the ones they were computed from.")
  })

  if (!is.null(input)) {
    observeEvent(input$curve_go, {
      spec <- tryCatch(isolate(curve_spec()), error = function(e) NULL)
      if (!is_gated(spec)) return()
      shiny::withProgress(message = "Computing curves", value = 0, {
        pts <- list()
        for (which in c("effect", "power")) {
          axis <- spec[[which]]
          if (!is.null(axis)) {
            pts[[which]] <- ss_curve_points(spec$calc_fn, spec$args, axis$param, axis$values,
                                            time_limit = 4)
          }
          shiny::incProgress(0.5)
        }
      })
      gated_store(list(args = spec$args, effect_param = spec$effect$param, pts = pts))
    })
  }

  .draw_curve <- function(pts, spec, which) {
    axis <- spec[[which]]
    st <- .plot_start(); pal <- st$pal
    on.exit(graphics::par(st$op), add = TRUE)
    if (nrow(pts) == 0) {
      # Every grid point was rejected by the design's own validation (e.g.
      # a contrast of all zeros): say so rather than leave a blank box.
      plot.new()
      text(0.5, 0.5, "No valid points for the current inputs\n(the design's own validation rejected every value)",
           cex = 0.9, col = pal$muted)
      return(invisible())
    }
    sc <- axis_scale(spec, axis); label <- sc$label
    main <- if (!is.null(axis$title)) axis$title else
      if (which == "power") "Required n vs. power" else "Required n vs. effect size"
    plot(sc$f * pts$x, pts$y, type = "l", lwd = 2, xlab = label, ylab = "Required n", main = main)
    skipped <- attr(pts, "timeouts")
    if (!is.null(skipped) && skipped > 0) {
      mtext(sprintf("%d point(s) left out: too slow to compute (typically where the effect is close to zero)", skipped),
            side = 1, line = 4, cex = 0.7, col = pal$accent)
    }

    current <- tryCatch(do.call(spec$calc_fn, spec$args), error = function(e) NULL)
    if (!is.null(current)) {
      fname <- .ss_curve_n_field(current)
      if (!is.null(fname)) {
        points(sc$f * spec$args[[axis$param]], current[[fname]], pch = 19, col = pal$accent)
      }
    }
  }

  # the points of one curve (shared by the plot and its text description, so they are computed once)
  .curve_pts <- function(spec, which) {
    axis <- spec[[which]]
    req(axis)
    if (is_gated(spec)) {
      store <- gated_store()
      req(store_matches(store, spec))
      store$pts[[which]]
    } else {
      ss_curve_points(spec$calc_fn, spec$args, axis$param, axis$values, time_limit = 2)
    }
  }
  pts_effect <- reactive({ spec <- curve_spec(); req(spec); .curve_pts(spec, "effect") })
  pts_power <- reactive({ spec <- curve_spec(); req(spec); .curve_pts(spec, "power") })

  # text description of a curve for people who cannot see it (the plot's alt text): axes, ranges, the trend, and the current setting
  .curve_alt <- function(pts, spec, which) {
    axis <- spec[[which]]
    sc <- axis_scale(spec, axis); label <- sc$label
    main <- if (!is.null(axis$title)) axis$title else
      if (which == "power") "Required n vs. power" else "Required n vs. effect size"
    if (is.null(pts) || nrow(pts) == 0) return(sprintf("%s. No valid points for the current inputs, so no curve is drawn.", main))
    fmt <- function(v) format(signif(v, 3), trim = TRUE)
    d <- diff(pts$y)
    trend <- if (all(d <= 1e-9)) "The required n falls as the horizontal value increases."
      else if (all(d >= -1e-9)) "The required n rises as the horizontal value increases."
      else sprintf("The required n is lowest at %s = %s and highest at %s = %s.", label, fmt(sc$f * pts$x[which.min(pts$y)]), label, fmt(sc$f * pts$x[which.max(pts$y)]))
    cur <- if (is_gated(spec)) NULL else tryCatch(do.call(spec$calc_fn, spec$args), error = function(e) NULL)
    fname <- if (is.null(cur)) NULL else .ss_curve_n_field(cur)
    now <- if (!is.null(fname)) sprintf(" At the current setting, %s = %s, the required n is %s (marked with a red dot).",
                                         label, fmt(sc$f * spec$args[[axis$param]]), fmt(cur[[fname]])) else ""
    sprintf("Line chart: %s. Horizontal axis: %s, from %s to %s. Vertical axis: required n, from %s to %s. %s%s",
            main, label, fmt(sc$f * min(pts$x)), fmt(sc$f * max(pts$x)), fmt(min(pts$y)), fmt(max(pts$y)), trend, now)
  }

  output$curve_effect <- renderPlot({
    spec <- curve_spec()
    req(spec)
    .draw_curve(pts_effect(), spec, "effect")
  }, alt = function() { spec <- curve_spec(); req(spec); .curve_alt(pts_effect(), spec, "effect") })
  output$curve_power <- renderPlot({
    spec <- curve_spec()
    req(spec)
    .draw_curve(pts_power(), spec, "power")
  }, alt = function() { spec <- curve_spec(); req(spec); .curve_alt(pts_power(), spec, "power") })
}


# ---- The shared calculator layout (docs/ui_teal_plan.md, phase 5) ------------------------------------------------------------
# Desktop: the inputs on the left (each row a label with its hint, and the control beside it) and a result card on the right that
# stays in view: a teal strip with the headline ("Required sample size" and the number), the arithmetic, one formal sentence, "Copy
# protocol text" and "Add to study", the method and its reference, then the folded Export and the power / sensitivity curves. On a
# phone the card follows the inputs and a bar above the bottom navigation shows the headline with "Details". A module switches by
# wrapping its inputs in calculator_layout_ui() (instead of the Result heading, export_controls_ui() and power_curves_ui()) and calling
# render_result_card() next to render_export_handlers(). Ids are unchanged: the result is still output "result".

calculator_layout_ui <- function(ns, ..., curves = TRUE, after_result = NULL, below_method = NULL) {
  tagList(
    div(class = "calc-layout row g-4",
      div(class = "col-lg-7 calc-inputs", ...),
      div(class = "col-lg-5 calc-result-col", result_card_ui(ns, curves = curves, after_result = after_result, below_method = below_method))),
    # the phone's result bar (shown under 576 px, above the bottom navigation)
    div(class = "calc-result-bar", role = "status", `aria-live` = "polite",
        uiOutput(ns("headline_bar"), inline = TRUE),
        tags$a(href = paste0("#", ns("result_card")), class = "btn btn-sm btn-light calc-result-bar-details", "Details")))
}

# `below_method`: more of the result under the method and reference, above Export (the sensitivity table of Proportions, phase 8)
result_card_ui <- function(ns, curves = TRUE, after_result = NULL, below_method = NULL) {
  div(class = "calc-result-card card", id = ns("result_card"),
    div(class = "calc-result-head", uiOutput(ns("headline"))),
    div(class = "card-body",
      uiOutput(ns("result")),
      after_result,
      uiOutput(ns("statement")),
      div(class = "calc-result-actions d-flex flex-wrap gap-2 align-items-center mt-2",
        tags$button(type = "button", class = "btn btn-sm btn-primary",
          # the paragraph is rendered (kept up to date even while the Export panel is folded) in output justification_text
          # when the paragraph has not been drawn yet (a simulation calculator keeps it folded until asked), open the Export panel
          # and copy once it is there
          onclick = sprintf(paste0(
            "var b = this, id = '%s', acc = '%s', n = 0; if (!navigator.clipboard) return;",
            "function done() { var o = b.innerText; b.innerText = 'Copied'; setTimeout(function () { b.innerText = o; }, 1500); }",
            "function go() { var t = document.getElementById(id), x = t ? t.textContent.trim() : '';",
            "  if (x) { navigator.clipboard.writeText(x).then(done); return; }",
            "  if (n === 0) { var h = document.querySelector('#' + acc + ' .accordion-button.collapsed'); if (h) h.click(); }",
            "  if (++n < 30) setTimeout(go, 150); }",
            "go();"),
            ns("justification_text"), ns("export_acc")),
          "Copy protocol text"),
        study_add_ui(ns)),
      uiOutput(ns("method_line")),
      below_method,
      export_accordion_ui(ns),
      if (isTRUE(curves)) power_curves_ui(ns)))
}

# The optional "Source of estimate" field under an anticipated value (docs/ui_teal_plan.md, phase 7): where the value comes from (a
# study, a survey, a pilot). It goes into the protocol text, the Studies entry and the Word file; left empty, they read as before.
source_estimate_input <- function(id, value = "") {
  textInput(id, label_hint("Source of estimate (included in protocol text)",
                           "Optional: the study, survey or pilot the anticipated value comes from"),
            value = value, placeholder = "For example: the national health survey of 2022")
}

# A label with its hint below it (the inputs' rows of the shared layout).
label_hint <- function(label, hint = NULL, tip = NULL) {
  tagList(span(class = "calc-label", label, tip), if (!is.null(hint)) span(class = "calc-hint", hint))
}

#' Wire the result card of calculator_layout_ui()
#' @param headline_fn function() returning list(label, value, sub) for the teal strip (NULL: no headline yet)
#' @param statement_fn function() returning one formal sentence stating the result (NULL: none)
#' @noRd
render_result_card <- function(output, result, content_fn, headline_fn, statement_fn = NULL, eager = TRUE) {
  safe <- function(fn) tryCatch(fn(), error = function(e) NULL, shiny.silent.error = function(e) NULL)
  head_ui <- function(compact = FALSE) {
    h <- safe(headline_fn)
    if (is.null(h)) return(span(class = "calc-headline-label", "Result"))
    if (compact) return(tagList(span(class = "calc-bar-label", paste0(h$label, ": ")), span(class = "calc-bar-value", h$value)))
    tagList(div(class = "calc-headline-label", h$label), div(class = "calc-headline-value", h$value),
            if (!is.null(h$sub)) div(class = "calc-headline-sub", h$sub))
  }
  output$headline <- renderUI(head_ui())
  output$headline_bar <- renderUI(head_ui(compact = TRUE))
  output$statement <- renderUI({
    if (is.null(statement_fn)) return(NULL)
    s <- safe(statement_fn)
    if (is.null(s)) NULL else p(class = "calc-statement", s)
  })
  output$method_line <- renderUI({
    entry <- safe(content_fn)
    if (is.null(entry)) return(NULL)
    p(class = "calc-method small text-muted mt-3 mb-2",
      strong("Method: "), paste0(entry$title, ". "), strong("Reference: "), entry$citation,
      " The formula and a worked example are on the Formula / Help tab.")
  })
  # "Copy protocol text" reads this output, so it is kept up to date while the Export panel is folded
  # (not for the simulation calculators, eager = FALSE: their result is computed only when asked)
  if (isTRUE(eager)) outputOptions(output, "justification_text", suspendWhenHidden = FALSE)
  invisible(NULL)
}

# A headline for the result card read from the result itself: the total sample size if there is one (with the size per group under
# it), else the first sample-size, number-of-studies or power field, else the first number; the number to enroll when it differs.
.headline_label <- function(nm) {
  lab <- c(n = "Required sample size", N = "Required sample size", n_total = "Required sample size", n_per_group = "Required sample size per group",
           n2 = "Second sample size, n2", nclusters = "Clusters per step", n_patients_per_arm = "Patients per arm",
           n_interaction_total = "Required sample size for the interaction test", n_effective = "Sample size with the design effect",
           n_exact = "Required sample size (exact)", exact_bound = "Upper bound (exact)", evpi_per_patient = "EVPI per patient",
           e = "Error degrees of freedom, E",
           n_per_arm = "Required sample size per arm", n_enrolled = "Required sample size", n_per_sequence = "Required per sequence",
           k = "Required number of studies", clusters_per_arm = "Clusters per arm", n_events = "Required number of events",
           events = "Required number of events", power = "Power", achieved_power = "Power")
  if (!is.na(lab[nm])) return(unname(lab[nm]))
  x <- gsub("_", " ", nm)
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}
.generic_headline <- function(res, value_fn = function(r) r$value) {
  if (!isTRUE(res$ok)) return(NULL)
  v <- tryCatch(value_fn(res), error = function(e) NULL)
  if (!is.list(v)) return(NULL)
  nms <- setdiff(names(v), "inputs")
  num <- nms[vapply(nms, function(n) is.numeric(v[[n]]) && length(v[[n]]) == 1 && is.finite(v[[n]]), logical(1))]
  if (!length(num)) return(NULL)
  # a check of a design that is already chosen (the resource equation) reports E and its verdict, not a sample size
  if (all(c("e", "verdict") %in% names(v))) return(list(label = .headline_label("e"), value = .ss_result_fmt_value(v$e), sub = v$verdict))
  pref <- c("n_enrolled", "n_total", "n", "n2", "N", "nclusters", "clusters_per_arm", "n_patients_per_arm", "n_per_group", "n_per_arm",
            "n_interaction_total", "n_effective", "n_exact", "n_events", "events", "k", "exact_bound", "evpi_per_patient")
  inputs_like <- c("n_items", "n1", "n_pre", "n_post", "n_unadjusted")   # copies of inputs or parts, never the answer
  num <- setdiff(num, inputs_like)
  if (!length(num)) return(NULL)
  pick <- c(intersect(pref, num), Filter(.ss_result_is_headline, num), num)[[1]]
  per <- intersect(c("n_per_group", "n_per_arm", "clusters_per_arm"), num)
  sub <- NULL
  if (identical(pick, "n_enrolled") && "n" %in% num && v$n_enrolled != v$n) sub <- sprintf("%s for analysis, enrolled for non-response", .ss_result_fmt_value(v$n))
  else if (identical(pick, "n_enrolled")) pick <- if ("n_total" %in% num) "n_total" else if ("n" %in% num) "n" else pick
  if (is.null(sub) && pick %in% c("n_total", "n") && length(per) && per[[1]] != pick) sub <- sprintf("%s %s", .ss_result_fmt_value(v[[per[[1]]]]),
    switch(per[[1]], n_per_group = "per group", n_per_arm = "per arm", clusters_per_arm = "clusters per arm"))
  list(label = .headline_label(pick), value = .ss_result_fmt_value(v[[pick]]), sub = sub)
}

.calculator_layout_css <- "
.calc-inputs .shiny-input-container:not(.shiny-input-radiogroup):not(.shiny-input-checkboxgroup) {
  display: grid; grid-template-columns: minmax(0, 1.5fr) minmax(7rem, 1fr); column-gap: 1rem; align-items: center; width: 100% !important; }
.calc-inputs .shiny-input-container:not(.shiny-input-radiogroup):not(.shiny-input-checkboxgroup) > label { margin-bottom: 0; }
.calc-inputs .shiny-input-container:not(.shiny-input-radiogroup):not(.shiny-input-checkboxgroup) > :not(label) { grid-column: 2; }
.calc-label { display: block; }
.calc-hint { display: block; font-size: .8rem; color: var(--bs-secondary-color); font-weight: normal; }
.calc-result-card { position: sticky; top: 4.5rem; border-color: var(--app-border); }
/* a card taller than the window scrolls inside itself, so Export and the curves at its foot can always be reached (phase 12) */
@media (min-width: 576px) { .calc-result-card { max-height: calc(100vh - 5.5rem); overflow-y: auto; } }
.calc-result-head { background: var(--bs-primary); color: #fff; padding: .8rem 1rem; border-radius: calc(.375rem - 1px) calc(.375rem - 1px) 0 0; }
html[data-bs-theme='dark'] .calc-result-head { background: var(--app-navbar); }
.calc-headline-label { font-size: .9rem; opacity: .9; }
.calc-headline-value { font-size: 2.4rem; font-weight: 700; line-height: 1.1; }
.calc-headline-sub { font-size: .9rem; opacity: .95; }
.calc-statement { border-left: 3px solid var(--bs-primary); padding-left: .7rem; margin-top: .6rem; }
.calc-result-card .study-add { margin-top: 0 !important; }
.calc-result-bar { display: none; }
@media (max-width: 575.98px) {
  .calc-inputs .shiny-input-container:not(.shiny-input-radiogroup):not(.shiny-input-checkboxgroup) { grid-template-columns: 1fr; row-gap: .25rem; }
  .calc-inputs .shiny-input-container:not(.shiny-input-radiogroup):not(.shiny-input-checkboxgroup) > :not(label) { grid-column: 1; }
  .calc-result-card { position: static; }
  .calc-result-bar { display: flex; align-items: center; justify-content: space-between; gap: .5rem; position: fixed; left: 0; right: 0;
    bottom: 3.3rem; z-index: 1030; background: var(--bs-primary); color: #fff; padding: .45rem .9rem; font-size: .95rem; }
  html[data-bs-theme='dark'] .calc-result-bar { background: var(--app-navbar); }
  .calc-bar-value { font-weight: 700; font-size: 1.15rem; }
  .tab-pane:has(.calc-result-bar) { padding-bottom: 3rem; }
}
"
