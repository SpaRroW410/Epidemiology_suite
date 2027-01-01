# Percentage inputs (docs/ui_teal_plan.md, phase 6; owner, 1 Dec 2026: proportions, margins, the confidence level, non-response,
# alpha and power are entered in percent, and the unit is stated in bold on every such field).
#
# The conversion happens only here, at the module boundary: the field shows and takes a percentage, pct_value() hands the server
# code a fraction, and the calc_*() functions receive fractions exactly as before. A value under 1 typed into a percent field (0.05)
# is the classic slip of a fraction entered as a percentage: the field shows "Did you mean 5%?" and pct_value() returns nothing
# (the result waits) until the person either takes 5% or keeps the value as entered.

# The unit, in bold, in the label of every percent field.
# points: FALSE (a proportion, in percent), TRUE (a difference of proportions, in percentage points) or "switch" (a margin that is
# absolute or relative as the calculator's switch says).
.pct_unit <- function(points = FALSE) strong(class = "pct-unit",
  if (identical(points, "switch")) "in percentage points (absolute) or in percent of the estimate (relative)"
  else if (isTRUE(points)) "in percentage points" else "in percent (%)")

#' A numeric input shown in percent
#' @param value,min,max,step as fractions (0.05), as the calculator used them before; the field shows them in percent (5)
#' @param points TRUE for a difference of two proportions (percentage points); "switch" for a margin that may be absolute or relative
#' @noRd
pct_input <- function(id, label, value, min = 0, max = 1, step = 0.01, hint = NULL, tip = NULL, points = FALSE) {
  r <- function(x) if (is.null(x) || is.na(x)) x else round(100 * x, 10)
  div(class = "pct-input", `data-pct-for` = id,
    numericInput(id, label_hint(tagList(label, " ", .pct_unit(points)), hint, tip),
                 value = r(value), min = r(min), max = r(max), step = r(step)),
    div(class = "pct-guard small py-1 px-2 mb-2", id = paste0(id, "_guard"), role = "alert", style = "display: none;",
        span(class = "pct-guard-text"), " ",
        tags$button(type = "button", class = "btn btn-sm btn-primary py-0 pct-guard-use", ""), " ",
        tags$button(type = "button", class = "btn btn-sm btn-outline-secondary py-0 pct-guard-keep", "")))
}

# The fraction behind a percent field; NULL while it is empty, and a validation message (no result) while a value under 1 has not
# been confirmed. `input` is the module's input; `id` the field's id inside the module. quiet = TRUE gives NULL instead of the
# message (for side lines such as the precision line, so the question is shown once, in the result).
pct_value <- function(input, id, quiet = FALSE) {
  x <- input[[id]]
  if (is.null(x) || length(x) != 1 || is.na(x)) return(NULL)
  if (x > 0 && x < 1 && !isTRUE(all.equal(input[[paste0(id, "_keep")]], x))) {
    if (quiet) return(NULL)
    validate(need(FALSE, sprintf("Did you mean %s%%? This field is in percent: %s means %s%%. Use one of the two buttons under the field.",
                                 format(100 * x, trim = TRUE), format(x, trim = TRUE), format(x, trim = TRUE))))
  }
  x / 100
}

# The confidence level as a segmented control: 90, 95 or 99 percent, or another value in percent.
# `value` (a fraction) picks the preset it equals, or "Other" holding that value.
conf_choice_input <- function(ns, id = "conf_level", other_id = paste0(id, "_other"), selected = NULL, label = "Confidence level",
                              value = 0.95) {
  if (is.null(selected)) {
    pre <- c("90", "95", "99")[abs(c(0.90, 0.95, 0.99) - value) < 1e-9]
    selected <- if (length(pre)) pre else "other"
  }
  tagList(
    div(class = "seg-control",
      radioButtons(ns(id), tagList(label, " ", .pct_unit()), inline = TRUE,
                   choices = c("90%" = "90", "95%" = "95", "99%" = "99", "Other" = "other"), selected = selected)),
    conditionalPanel(sprintf("input['%s'] == 'other'", ns(id)),
                     pct_input(ns(other_id), "Other confidence level", value, min = 0.5, max = 0.999, step = 0.005)))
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

# The percent fields of a calculator's page (ids inside the module, e.g. "pE"), read once from the rendered page. Used where a
# number moves between two calculators (mod_shared_link.R): a percent field and a fraction field differ by a factor of 100.
.pct_fields_cache <- new.env(parent = emptyenv())
.pct_fields <- function(module_id) {
  if (is.null(module_id) || !nzchar(module_id)) return(character())
  hit <- .pct_fields_cache[[module_id]]
  if (!is.null(hit)) return(hit)
  m <- Filter(function(x) identical(x$id, module_id), module_registry())
  ids <- character()
  if (length(m)) {
    html <- as.character(htmltools::renderTags(m[[1]]$ui(module_id))$html)
    hits <- regmatches(html, gregexpr('data-pct-for="[^"]+"', html))[[1]]
    ids <- sub(paste0("^", module_id, "-"), "", sub('^data-pct-for="([^"]+)"$', "\\1", hits))
  }
  assign(module_id, ids, envir = .pct_fields_cache)
  ids
}
# The factor that turns a value of field `from_id` of module `from` into the units of field `to_id` of module `to`.
.pct_factor <- function(from, from_id, to, to_id) {
  (if (to_id %in% .pct_fields(to)) 100 else 1) / (if (from_id %in% .pct_fields(from)) 100 else 1)
}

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
# The Studies entry, the protocol paragraph and the curves show an input in percent where the calculator's screen does; the CSV and
# JSON keep the exact fraction and say so (.pct_units_note). Per calculator, the calc_*() arguments that come from percent fields:
#   pct     proportions, probabilities, alpha, power, confidence levels, non-response: "30%"
#   points  differences and margins of proportions: "5 percentage points"
#   switch  margins that are absolute (percentage points) or relative (percent of the estimate) as the calculation's `error` says
#   when    arguments in percent for one setting only: list(arg = list(kind, field, value)), e.g. TSA's effect `mc` is a risk
#           difference (percentage points) when outcome = "RD" and a ratio or a mean difference otherwise; or list(kind, has), in
#           percent only when the calculation has that other argument: a margin is one of proportions when it has p_new, and else
#           in the units of the mean or on the log scale of the odds or hazard ratio
.percent_input_specs <- list(
  proportion = list(pct = c("p", "conf_level", "nonresponse", "p0", "p1", "p2", "alpha", "power"), switch = "d"),
  means = list(pct = c("alpha", "power", "conf_level", "nonresponse", "fi")),
  cluster = list(pct = c("p", "conf_level", "nonresponse"), switch = "epsilon"),
  survey_plan = list(pct = c("p", "conf_level", "nonresponse", "households_with_eligible", "household_nonresponse")),
  rate = list(pct = c("alpha", "power", "conf_level", "nonresponse", "prop_exposed", "epsilon")),
  ratio = list(pct = c("p1", "p2", "conf_level")),
  stratified = list(pct = "conf_level"),
  capture_recapture = list(pct = c("conf_level", "precision")),
  rule_of_three = list(pct = c("conf_level", "p", "prev", "se", "sp")),
  lqas = list(pct = c("alpha", "beta", "p_lower", "p_upper")),
  pilot = list(pct = "conf_level"),
  variance = list(pct = c("alpha", "power", "conf_level")),
  diagnostic = list(pct = c("alpha", "power", "conf_level", "nonresponse", "p1", "p2", "prevalence", "sens", "sens0", "sens1",
                            "spec", "spec0", "spec1"),
                    points = c("prec_ppv", "prec_npv"), switch = c("prec_sens", "prec_spec")),
  agreement = list(pct = c("conf_level", "props", "power", "alpha")),
  crt = list(pct = c("alpha", "power", "p1", "p2")),
  crt_plan = list(pct = c("alpha", "power", "p1", "p2", "loss_people", "loss_clusters", "cutoff")),
  simon = list(pct = c("alpha", "beta", "pa", "pu")),
  dose_finding = list(pct = c("target", "accuracy", "p_tox", "halfwidth")),
  tost = list(pct = c("alpha", "power", "p_new", "p_standard", "cv", "cv_ref"), when = list(margin = list(kind = "points", has = "p_new"))),
  noninferiority = list(pct = c("alpha", "power", "p_new", "p_standard", "p1", "pt", "pc", "d"),
                        when = list(margin = list(kind = "points", has = "p_new"))),
  crossover = list(pct = c("alpha", "power", "p_soc_b")),
  group_sequential = list(pct = c("alpha", "power", "pC", "pE", "p_true", "target_power")),
  glmm = list(pct = c("alpha", "power", "baseline_prob")),
  tsa = list(pct = c("alpha", "power", "pC", "p1"), when = list(mc = list(kind = "points", field = "outcome", value = "RD"))),
  stepped_wedge = list(pct = c("alpha", "power", "p0", "p1")),
  patient_units = list(pct = c("alpha", "power", "p1", "p2")),
  multiplicity = list(pct = c("alpha", "power", "fdr_level", "p0", "p1", "p2", "pi0", "pi1", "p_control", "p_active")),
  exact_tests = list(pct = c("alpha", "power", "p0", "p1", "p2", "p_pos")),
  bayesian = list(pct = c("alpha", "power", "p1", "p2")),
  case_control = list(pct = c("alpha", "power", "p0", "p1", "pD", "pE")),
  cohort = list(pct = c("alpha", "power", "p0")),
  sccs = list(pct = c("alpha", "power", "p")),
  mendelian = list(pct = c("alpha", "power")),
  its = list(pct = c("alpha", "power")),
  did = list(pct = c("alpha", "power")),
  rdd = list(pct = c("alpha", "power", "treated", "random_band")),
  logrank = list(pct = c("alpha", "power", "allocation1", "mc", "p", "pC", "pE", "psi", "gVec", "pVec", "s0", "s1")),
  competing_risks = list(pct = c("alpha", "power", "a1", "attrition")),
  rmst = list(pct = c("alpha", "power", "allocation1")),
  correlation = list(pct = c("alpha", "power")),
  chisq = list(pct = c("alpha", "power", "p10", "p01", "p0", "p1", "probs", "a", "b", "pi")),
  regression = list(pct = c("alpha", "power")),
  anova_general = list(pct = c("alpha", "power")),
  logistic = list(pct = c("alpha", "power", "p1", "p2", "prop_x1", "fraction", "p", "p_ref")),
  rm_anova = list(pct = c("alpha", "power")),
  nonparametric = list(pct = c("alpha", "power")),
  manova = list(pct = c("alpha", "power")),
  longitudinal = list(pct = c("alpha", "power", "allocation1", "prevalence", "pa", "pb")),
  multilevel = list(pct = c("alpha", "power", "dropout", "dropout_b")),
  meta_power = list(pct = c("alpha", "power", "i2", "i2_direct", "i2_ac", "i2_bc", "p1", "p2")),
  roc = list(pct = c("alpha", "power")),
  prediction = list(pct = c("prevalence", "sensitivity", "specificity", "threshold")),
  efa_cfa = list(pct = c("alpha", "power")),
  epidemic_model = list(pct = c("efficacy", "coverage", "final_attack", "immune_share")),
  teaching = list(pct = c("p", "alpha", "conf_level"), when = list(true_value = list(kind = "pct", field = "indicator", value = "proportion"))),
  effect_size = list(pct = c("p0", "p1", "surv_e", "surv_c", "pe", "pc"), points = "RD"),
  attrition = list(pct = c("losses", "dropout", "dropin")),
  # the Analyze tools: the confidence level
  analyze_2x2 = list(pct = "conf_level"),
  analyze_ci = list(pct = "conf_level"),
  analyze_compare = list(pct = "conf_level"),
  analyze_dx = list(pct = "conf_level"),
  analyze_mh = list(pct = "conf_level"),
  analyze_outbreak = list(pct = "conf_level"),
  analyze_rates = list(pct = "conf_level"),
  analyze_std = list(pct = "conf_level"),
  analyze_tests = list(pct = "conf_level"),
  analyze_vaccine = list(pct = "conf_level"),
  analyze_meta = list(pct = c("conf_level", "ci_level"))
)
.pct_units_note <- "Proportions, margins, confidence levels, non-response, alpha and power are given here as fractions (0.05 = 5%)."

# How one argument of a calculator is shown: "pct", "points" or NULL (not a percent input). `inputs` are the calculation's other
# inputs (its absolute/relative `error` for the "switch" arguments, the setting named by a "when" entry).
.percent_kind <- function(module_id, arg, inputs = NULL) {
  sp <- .percent_input_specs[[if (is.null(module_id)) "" else module_id]]
  if (is.null(sp) || is.null(arg)) return(NULL)
  if (arg %in% sp$pct) return("pct")
  if (arg %in% sp$points) return("points")
  if (arg %in% sp$switch) return(if (identical(inputs$error, "relative")) "pct" else "points")
  w <- sp$when[[arg]]
  if (!is.null(w$has)) return(if (w$has %in% names(inputs)) w$kind)
  if (!is.null(w) && identical(as.character(inputs[[w$field]]), w$value)) return(w$kind)
  NULL
}

.pct_points_fmt <- function(x, digits = 4)
  paste(format(signif(100 * x, digits), trim = TRUE, scientific = FALSE), if (isTRUE(all.equal(abs(100 * x), 1))) "percentage point" else "percentage points")

# Display strings for the percent inputs of a result's inputs (a named list; empty when the calculator has none). A vector input
# (the sensitivities of several tests) is shown as a comma-separated list.
.percent_display <- function(module_id, inputs) {
  if (!is.list(inputs)) return(list())
  out <- list()
  for (a in names(inputs)) {
    kind <- .percent_kind(module_id, a, inputs)
    x <- inputs[[a]]
    if (is.null(kind) || !is.numeric(x) || !length(x) || anyNA(x)) next
    out[[a]] <- paste(vapply(x, if (kind == "points") .pct_points_fmt else .pct_fmt, ""), collapse = ", ")
  }
  out
}

# Results in percent (owner, 2 Dec 2026: "change this accordingly" -- the results of a Studies entry, the Word file and the protocol
# paragraph follow the inputs). Per calculator, regular expressions on a result's top-level field names: `pct` is shown as a
# percentage, `points` as percentage points (differences and absolute margins); `when` names a field the result must have (a tool
# whose designs share field names, such as the confidence interval of a proportion and of a mean). Power is a percentage in every
# calculator. p-values, ratios (odds, risk, rate, hazard, likelihood), coefficients (kappa, ICC, correlation, R-squared, AUC,
# effect sizes), coefficients of variation, weights, design effects and information fractions stay decimals, as their inputs do.
# Only what is shown changes: the result itself, the CSV and the JSON keep the fractions.
.percent_result_power <- "^(power|achieved_power|achieved_expected_power|achieved_power_pooled|achieved_power_separate)$"
.percent_result_specs <- list(
  attrition = list(pct = "^(loss_.*|overall_loss|overall_retention)$"),
  capture_recapture = list(pct = "^(achieved_precision|precision|conf_level)$"),
  case_control = list(pct = "^p[0-9]+$"),
  cohort = list(pct = "^p[0-9]+$", points = "^risk_difference$"),
  cluster = list(pct = "^epsilon_relative$", points = "^d_absolute$"),
  diagnostic = list(pct = "^(npv|ppv|psi_min|psi_max)$", points = "^prec_(sens|spec)_absolute$"),
  dose_finding = list(pct = "^(tox_below|tox_above|p_above|p_correct|p_none|overdosed|prob_untried|mc_error)$"),
  effect_size = list(pct = "^p[0-9]+$", points = "^RD$"),
  epidemic_model = list(pct = paste0("^(coverage|coverage_needed|final_attack_rate|final_attack_rate_no_vaccination|final_size_fraction|",
                                     "final_size_fraction_no_vaccination|herd_immunity_threshold|immune_share|max_reduction_in_r0|",
                                     "peak_infectious_fraction|simulated_attack_fraction|vaccine_efficacy)$")),
  group_sequential = list(pct = "^(alpha_spent|power_recalc|type1_recalc|power_fixed_planned|p_n_max)$"),
  lqas = list(pct = "^(alpha_achieved|beta_achieved)$"),
  multiplicity = list(pct = "^(alpha_adjusted|alpha_star|power_each_arm|p[0-9]+|pi[0-9]+)$"),
  proportion = list(pct = "^(epsilon_relative|p[0-9]+)$", points = "^d_absolute$"),
  rate = list(pct = "^epsilon_relative$"),
  rule_of_three = list(pct = "^(approx_bound|exact_bound)$"),
  survey_selection = list(pct = "^sampling_fraction$"),
  teaching = list(pct = "^(coverage_simulated|coverage_exact|mc_se|share_within_1.96_se|power_simulated|power_formula)$"),
  survey_weights = list(pct = "^(response_rate_.*|unweighted_response_rate|weighted_response_rate)$"),
  analyze_2x2 = list(pct = "^((attributable_fraction_exposed|population_attributable_fraction)(_lower|_upper)?|risk_exposed|risk_unexposed)$",
                     points = "^risk_difference(_lower|_upper)?$"),
  analyze_ci = list(when = "proportion", pct = "^(proportion|.*_lower|.*_upper)$"),
  analyze_compare = list(when = "proportion_1", pct = "^proportion_[12]$",
                         points = "^(risk_difference|(wald|wald_cc|agresti_caffo|newcombe|newcombe_cc|miettinen_nurminen|mee)_(lower|upper))$"),
  analyze_dx = list(pct = "^(((parallel|serial|test[0-9]+)_)?(accuracy|sensitivity|specificity|ppv|npv)(_lower|_upper)?|prevalence_in_sample|prevalence_used_for_pv)$"),
  analyze_mh = list(points = "^(crude|mh)_risk_difference(_lower|_upper)?$"),
  analyze_outbreak = list(pct = paste0("^(attack_rate|case_fatality|case_fatality_resolved|secondary_attack_rate|",
                                       "(crude_|resolved_)?(wald|wilson|exact|jeffreys|mid_p|agresti_coull)_(lower|upper))$")),
  analyze_tests = list(pct = "^(group[0-9]+_(proportion|wilson_lower|wilson_upper)|overall_proportion|observed_agreement|expected_agreement|positive_test[0-9]+)$",
                       points = "^paired_difference(_lower|_upper)?$"),
  analyze_vaccine = list(pct = "^(attack_rate_vaccinated|attack_rate_unvaccinated|ve|ve_conditional|ve_.*_(lower|upper))$")
)

.percent_result_kind <- function(module_id, field, value = NULL) {
  if (is.null(field) || !nzchar(field)) return(NULL)
  if (grepl(.percent_result_power, field)) return("pct")
  sp <- .percent_result_specs[[if (is.null(module_id)) "" else module_id]]
  if (is.null(sp) || (!is.null(sp$when) && is.null(value[[sp$when]]))) return(NULL)
  if (!is.null(sp$pct) && grepl(sp$pct, field)) return("pct")
  if (!is.null(sp$points) && grepl(sp$points, field)) return("points")
  NULL
}

# Display strings for the percent fields of a result (its top-level numbers; `inputs` is left to .percent_display()).
.percent_result_display <- function(module_id, value) {
  if (!is.list(value)) return(list())
  out <- list()
  for (a in setdiff(names(value), "inputs")) {
    x <- value[[a]]
    if (!is.numeric(x) || !length(x) || anyNA(x) || is.list(x)) next
    kind <- .percent_result_kind(module_id, a, value)
    if (is.null(kind)) next
    out[[a]] <- paste(vapply(x, if (kind == "points") .pct_points_fmt else .pct_fmt, ""), collapse = ", ")
  }
  out
}

# A calc_*() error shown on a page whose proportions are typed in percent: "must sum to 1" also says "(100%)". Only that phrase is
# touched (proportions are the only inputs that sum to 1); the calc_*() messages themselves are unchanged.
.ui_message <- function(msg) gsub("sum to 1(?![0-9]|\\.[0-9])", "sum to 1 (100%)", msg, perl = TRUE)

# The precision line under a proportion's inputs, in percent (the fraction version, precision_equivalents_text(), is kept for the
# calculators whose inputs are not proportions). Same arithmetic: d = the absolute half-width, eps = d / p.
precision_equivalents_pct <- function(estimate, value, error, conf_level, label = "p") {
  ok <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && is.finite(x)
  if (!ok(estimate) || !ok(value) || !ok(conf_level) || value <= 0 || estimate == 0) return(NULL)
  d <- .prec_absolute(estimate, value, error)
  pc <- function(x) paste0(.prec_fmt(100 * x), "%")
  sprintf("Absolute +/- %s percentage points = relative +/- %s of %s = %s: the %s interval aimed for is about %s to %s.",
          .prec_fmt(100 * d), .prec_pct(d / abs(estimate)), label, pc(estimate), .prec_pct(conf_level), pc(estimate - d), pc(estimate + d))
}
