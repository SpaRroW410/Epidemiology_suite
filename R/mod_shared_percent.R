# Percentage inputs (docs/ui_teal_plan.md, phase 6; owner, 1 Dec 2026: proportions, margins, the confidence level, non-response,
# alpha and power are entered in percent, and the unit is stated in bold on every such field).
#
# The conversion happens only here, at the module boundary: the field shows and takes a percentage, pct_value() hands the server
# code a fraction, and the calc_*() functions receive fractions exactly as before. A value under 1 typed into a percent field (0.05)
# is the classic slip of a fraction entered as a percentage: the field shows "Did you mean 5%?" and pct_value() returns nothing
# (the result waits) until the person either takes 5% or keeps the value as entered.

# The unit, in bold, in the label of every percent field.
.pct_unit <- function(points = FALSE) strong(class = "pct-unit", if (points) "in percentage points" else "in percent (%)")

#' A numeric input shown in percent
#' @param value,min,max,step as fractions (0.05), as the calculator used them before; the field shows them in percent (5)
#' @param points TRUE for a difference of two proportions (percentage points)
#' @noRd
pct_input <- function(id, label, value, min = 0, max = 1, step = 0.01, hint = NULL, tip = NULL, points = FALSE) {
  r <- function(x) if (is.null(x) || is.na(x)) x else round(100 * x, 10)
  div(class = "pct-input",
    numericInput(id, label_hint(tagList(label, " ", .pct_unit(points)), hint, tip),
                 value = r(value), min = r(min), max = r(max), step = r(step)),
    div(class = "pct-guard small py-1 px-2 mb-2", id = paste0(id, "_guard"), role = "alert", style = "display: none;",
        span(class = "pct-guard-text"), " ",
        tags$button(type = "button", class = "btn btn-sm btn-primary py-0 pct-guard-use", ""), " ",
        tags$button(type = "button", class = "btn btn-sm btn-outline-secondary py-0 pct-guard-keep", "")))
}

# The fraction behind a percent field; NULL while it is empty, and a validation message (no result) while a value under 1 has not
# been confirmed. `input` is the module's input; `id` the field's id inside the module.
pct_value <- function(input, id) {
  x <- input[[id]]
  if (is.null(x) || length(x) != 1 || is.na(x)) return(NULL)
  if (x > 0 && x < 1 && !isTRUE(all.equal(input[[paste0(id, "_keep")]], x))) {
    validate(need(FALSE, sprintf("Did you mean %s%%? This field is in percent: %s means %s%%. Choose one above the field.",
                                 format(100 * x, trim = TRUE), format(x, trim = TRUE), format(x, trim = TRUE))))
  }
  x / 100
}

# The confidence level as a segmented control: 90, 95 or 99 percent, or another value in percent.
conf_choice_input <- function(ns, id = "conf_level", other_id = paste0(id, "_other"), selected = "95", label = "Confidence level") {
  tagList(
    div(class = "seg-control",
      radioButtons(ns(id), tagList(label, " ", .pct_unit()), inline = TRUE,
                   choices = c("90%" = "90", "95%" = "95", "99%" = "99", "Other" = "other"), selected = selected)),
    conditionalPanel(sprintf("input['%s'] == 'other'", ns(id)),
                     pct_input(ns(other_id), "Other confidence level", 0.95, min = 0.5, max = 0.999, step = 0.005)))
}
conf_choice_value <- function(input, id = "conf_level", other_id = paste0(id, "_other")) {
  ch <- input[[id]]
  if (is.null(ch)) return(NULL)
  if (identical(ch, "other")) pct_value(input, other_id) else as.numeric(ch) / 100
}

# The absolute margin of error as a segmented control: +/- 3, 5 or 10 percentage points, or another value.
margin_choice_input <- function(ns, id, other_id, selected = "5", label = "Absolute margin of error, d") {
  tagList(
    div(class = "seg-control",
      # choiceNames as HTML entities: the R source stays ASCII, and no locale can mangle the sign
      radioButtons(ns(id), tagList(label, " ", .pct_unit(points = TRUE)), inline = TRUE,
                   choiceNames = list(HTML("&plusmn;3"), HTML("&plusmn;5"), HTML("&plusmn;10"), "Other"),
                   choiceValues = c("3", "5", "10", "other"), selected = selected)),
    conditionalPanel(sprintf("input['%s'] == 'other'", ns(id)),
                     pct_input(ns(other_id), "Other margin of error", 0.05, min = 0.001, max = 0.5, step = 0.005, points = TRUE)))
}
margin_choice_value <- function(input, id, other_id) {
  ch <- input[[id]]
  if (is.null(ch)) return(NULL)
  if (identical(ch, "other")) pct_value(input, other_id) else as.numeric(ch) / 100
}

# Format a fraction as a percentage for the screen, the Studies entry and the protocol paragraph (the CSV and JSON keep the fraction).
.pct_fmt <- function(x, digits = 4) paste0(format(signif(100 * x, digits), trim = TRUE, scientific = FALSE), "%")

# Script and styles, added once to the page (run_app.R): the "Did you mean ...%?" guard and the segmented controls.
pct_assets <- function() {
  tagList(
    tags$style(HTML("
.pct-unit { font-weight: 700; }
.pct-guard { background: var(--bs-warning-bg-subtle); color: var(--bs-warning-text-emphasis); border: 1px solid var(--bs-warning-border-subtle); border-radius: .375rem; }
.pct-guard .btn-outline-secondary { color: var(--bs-warning-text-emphasis); border-color: var(--bs-warning-text-emphasis); background: transparent; }
.seg-control .shiny-options-group { display: inline-flex; flex-wrap: wrap; gap: 0; }
.seg-control .radio-inline, .seg-control .form-check-inline { margin: 0 !important; padding: 0 !important; }
.seg-control .radio-inline input, .seg-control .form-check-inline input { position: absolute; opacity: 0; width: 1px; height: 1px; }
.seg-control .radio-inline span, .seg-control .form-check-inline span, .seg-control .form-check-label {
  display: inline-block; padding: .3rem .8rem; border: 1px solid var(--app-border); margin-left: -1px; cursor: pointer; background: var(--bs-body-bg); }
.seg-control .radio-inline:first-child span, .seg-control .form-check-inline:first-child .form-check-label { border-radius: .375rem 0 0 .375rem; margin-left: 0; }
.seg-control .radio-inline:last-child span, .seg-control .form-check-inline:last-child .form-check-label { border-radius: 0 .375rem .375rem 0; }
.seg-control input:checked + span, .seg-control input:checked + .form-check-label { background: var(--bs-primary); color: #fff; border-color: var(--bs-primary); }
html[data-bs-theme='dark'] .seg-control input:checked + span, html[data-bs-theme='dark'] .seg-control input:checked + .form-check-label { background: #5fb8c9; color: #0b1f24; border-color: #5fb8c9; }
.seg-control input:focus-visible + span, .seg-control input:focus-visible + .form-check-label { outline: 2px solid var(--bs-primary); outline-offset: 2px; }
")),
    tags$script(HTML("
(function () {
  function check(inp) {
    var box = inp.closest('.pct-input'); if (!box) return;
    var g = box.querySelector('.pct-guard'); if (!g) return;
    var v = parseFloat(inp.value), kept = inp.getAttribute('data-pct-kept');
    if (isFinite(v) && v > 0 && v < 1 && kept !== String(v)) {
      var pct = Math.round(v * 100 * 1e6) / 1e6;
      g.querySelector('.pct-guard-text').textContent = 'Did you mean ' + pct + '%? This field is in percent.';
      var use = g.querySelector('.pct-guard-use'), keep = g.querySelector('.pct-guard-keep');
      use.textContent = 'Use ' + pct + '%'; keep.textContent = 'Keep ' + v + '%';
      use.onclick = function () { inp.value = pct; inp.dispatchEvent(new Event('change', { bubbles: true })); g.style.display = 'none'; };
      keep.onclick = function () { inp.setAttribute('data-pct-kept', String(v)); if (window.Shiny) Shiny.setInputValue(inp.id + '_keep', v); g.style.display = 'none'; };
      g.style.display = '';
    } else { g.style.display = 'none'; }
  }
  document.addEventListener('input', function (e) { if (e.target && e.target.matches && e.target.matches('.pct-input input')) check(e.target); });
  document.addEventListener('change', function (e) { if (e.target && e.target.matches && e.target.matches('.pct-input input')) check(e.target); });
})();"))
  )
}


# ---- How a saved or exported result shows these inputs (docs/ui_teal_plan.md, phase 6) -------------------------------------------
# The Studies entry and the protocol paragraph show an input in percent where the calculator's screen does; the CSV and JSON keep
# the exact fraction and say so (.pct_units_note). Per calculator: the calc_*() inputs entered in percent; "d" of Proportions is a
# margin in percentage points when the precision is absolute and a percentage of p when it is relative.
.percent_input_specs <- list(
  proportion = c("p", "d", "conf_level", "nonresponse", "p0", "p1", "p2", "alpha", "power"),
  means = "nonresponse", cluster = "nonresponse", rate = "nonresponse", diagnostic = "nonresponse"
)
.pct_units_note <- "Proportions, margins, confidence levels, non-response, alpha and power are given here as fractions (0.05 = 5%)."

# Display strings for the percent inputs of a result's inputs (a named list; empty when the calculator has none).
.percent_display <- function(module_id, inputs) {
  args <- .percent_input_specs[[if (is.null(module_id)) "" else module_id]]
  if (is.null(args) || !is.list(inputs)) return(list())
  out <- list()
  for (a in intersect(args, names(inputs))) {
    x <- inputs[[a]]
    if (!is.numeric(x) || length(x) != 1 || is.na(x)) next
    out[[a]] <- if (identical(module_id, "proportion") && identical(a, "d") && !identical(inputs$error, "relative"))
      paste(format(signif(100 * x, 4), trim = TRUE, scientific = FALSE), "percentage points") else .pct_fmt(x)
  }
  out
}
