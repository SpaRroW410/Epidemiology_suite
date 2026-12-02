# UI redesign: teal scheme, formal wording, clinician-first layout (plan, 1 Dec 2026)

Status: plan given by the owner on 1 Dec 2026; recorded here before any work starts. Follows the earlier remap
([`ui_remap_plan.md`](ui_remap_plan.md)). Checklist items UI-18 to UI-30, one per phase, marked **[next]** in
[`CHECKLIST.md`](CHECKLIST.md). Each phase gets a "Done" note below when it is finished, as in the remap plan.

## Open questions for the owner (asked when the phase is reached, not guessed)

| Phase | Question |
|---|---|
| 1 | Body font: keep the serif stack (Source Serif 4 / Georgia) or switch to a system sans-serif stack (system-ui, "Segoe UI", Roboto, Arial, sans-serif)? Shown side by side first. |
| 2 | One spelling convention: "Analyse" (British, suggested) or "Analyze". |
| 3 | Where the Home extras go (Browse all calculators, Glossary, Formulas & LaTeX, "Three versions"): a Help / More menu in the navbar, or a labelled section lower on Home. |
| 4 | The non-design routes of the guide's first step: (a) a short "Type of task" first step, or (b) routed from the Home tiles. |
| 5 | Approval of the Proportions pilot of the two-column layout before it is rolled out. |
| 6 | Should alpha and power also be shown in percent? Then the list of other modules with proportion-type inputs, for batch conversion. Answered 1 Dec 2026: yes, with the unit stated in bold on every field. |
| 9 | Case-control 2x2: show the risk ratio as "not estimable from case-control sampling" instead of a number (today it may be shown). Ratios to 2 significant figures, or 3 when below 10? |

## Part A: Rules for the whole job

1. Work on a new branch (`ui-teal`). Make one commit per phase and run the full test suite (`tests/testthat`) after each phase. Stop
   and ask the owner if any test fails or a decision is unclear.
2. Do not change any `calc_*` function or the R package's exported API. All changes are in the UI layer (`mod_*`, `home_*`,
   `design_*`, `phone_shell.R`, `run_app.R`, CSS).
3. Do not rename module ids, input ids or calculator ids. Links, Studies, the guide, `run_app(calculator = ...)`, favourites and
   recent items all depend on them.
4. Never delete a feature. If something leaves a page, move it somewhere else and say where. Ask the owner before removing anything.
5. Use no web fonts or online resources, so the offline and Shinylive build keeps working.
6. Write all on-screen text in a formal register, like a protocol or textbook. No casual phrases, no emojis, no exclamation marks.
7. Record this plan as `docs/ui_teal_plan.md` and link it from `docs/ui_remap_plan.md`. Keep a "done" note for each step.

## Part B: Phases

### Phase 0: Baseline (UI-18)

- Run all tests and confirm they pass before any change.
- Take reference screenshots of the current Home page, the Proportions calculator, the 2x2 analysis, the guide and the phone view,
  for before/after comparison.

Done 1 Dec 2026: on `ui-teal` at main 951c69e (PR #53 merged), the full suite (`tests/testthat`, browser tests included) ran with
0 failures; 118 skips: 104 in the slow lane (`S2R_SLOW_TESTS`, run weekly in CI) and 14 for reference packages not installed in the
sandbox (DescTools, clusterPower, metafor, mirai, sampling, surveillance, swCRTdesign). Reference screenshots in
`docs/ui_teal_screens/before/`: Home, the guide, Proportions and the 2x2 analysis at 1366 px; Home, Proportions and the 2x2
analysis at 390 px. Already visible in them: the 2x2 cells stack in one column on a phone (phase 10) and the NNH shows a trailing
point ("223.", phase 9). The slow-lane `test-ui_every_design.R` (every design of every calculator renders without an output error),
run separately with `S2R_SLOW_TESTS=true` after phase 1: 0 failures, 16 skips (calculators with no design selector).

### Phase 1: Teal colour scheme, colours only, no layout change (UI-19)

- In `R/run_app.R`, set `.theme_colours["primary"]` to teal `#0e5a6a` (currently `#2a66cf`).
- Add theme tokens: light tint `#e6f1f3` for selected rows, highlighted cells and info panels; border `#a9cdd5`; text and link
  colour = primary.
- Check info (`#0b7285`) against the new primary; darken or neutralise it so info boxes are not confused with primary buttons.
- Keep warning, danger and success as they are. Keep neutral greys.
- Top navigation bar: solid teal background with white text, and a white underline on the active tab.
- Buttons: primary is filled teal; secondary is white with a teal border.
- Selected radio and segmented options use teal.
- Dark mode (`input_dark_mode` already exists): a lighter teal for dark backgrounds; every teal element readable in both modes.
- Update `test-accessibility.R` so every new colour pair passes WCAG AA (4.5:1 for text).
- Decision for the owner: keep the serif font stack or switch body text to a system sans-serif stack; show both before deciding.

Done 1 Dec 2026 (owner's font choice: A, the serif stack stays). `R/run_app.R`: primary `#0e5a6a`; `.theme_tokens` holds the
tint `#e6f1f3`, the border `#a9cdd5`, the navbar teal (`#0b4652` in dark mode) and the dark-mode colours; Bootstrap's primary
subtle colours, link colour and table-active colour come from them. Info was `#0b7285`, a teal next to the new primary, and is a
muted indigo `#475389` now (hue more than 30 degrees away, tested); warning, danger, success and the greys unchanged. Solid teal
navbar with white text and a white line under the active tab on desktop; on a phone the title bar is teal and the bottom tab bar
keeps its own colours (phase 10). Primary buttons filled teal; outline buttons white with a teal border; selected radios and pills
teal. Dark mode: text, links, outlines, selected controls and filled buttons in the lighter teal `#5fb8c9` (dark text on the
filled ones). The browser build's start-up screen uses the same teal. `test-accessibility.R` checks 12 new colour pairs at WCAG
AA (4.5:1). axe-core finds no violation on Home, the guide, Browse, Glossary, Studies, Cite, Proportions, Means and the 2x2
analysis, desktop and phone, light and dark (the audit tools still opened the removed "Find a calculator" tab and were fixed).
Full suite: 0 failures. Not changed: the plots keep their own palette (`.plot_palette()`). Screenshots in
`docs/ui_teal_screens/phase1/`.

### Phase 2: Shell and wording (UI-20)

- Browser notice (`browser_notice_ui()`): replace the large teal banner that contains the R install code with one short line in the
  header ("Runs locally in the browser") plus an "R package" link that opens the install instructions in a dialog or on the Cite
  page. Do not show the banner on phones. Keep the information; only move it.
- Formal wording pass over Home, the guide, the calculator labels touched in later phases, and the result text. Keep the meaning
  identical.
- One spelling convention throughout (Analyse vs Analyze: ask the owner; British English suggested).

Done 1 Dec 2026 (owner: "Analyze", American spelling). Browser notice (`R/browser_build.R`): the banner with the install code
became one line under the navbar, "Browser version: runs locally in the browser", and an "R package" link opening a dialog with
the full text (nothing entered leaves the device; simulations are faster in the package) and the install command on three lines;
the line is hidden on phones, and the command stays on the Cite page and under "Three versions" on Home. Formal wording on Home,
the guide and result text: contractions expanded ("does not", "it is"), casual phrases rewritten ("this points you to the right
calculator" became "the guide then suggests an appropriate calculator"), meaning unchanged; the quoted research questions in
Browse ("Answers: ...") keep the researcher's voice, with contractions expanded. American spelling in on-screen strings (171
strings: randomized, analyzed, program, standardized, center, enroll, favorites, hemoglobin, ...); left as published: citations
and paper titles, the Expanded Programme on Immunization, the free-text reader's patterns (it still accepts both spellings) and
the file name `favourites.txt`. Two calculator titles changed with it, "Cluster Randomized Trial" and "Mendelian Randomization"
(ids unchanged); because favourites and recent items are kept by title, saved old titles are mapped to the new ones in the
browser's list and in the saved file (`.personal_renamed_titles`, tested). The two audit-tool and five test strings that named the
old wording were updated. Full suite: 0 failures after updating two browser-test strings ("Enrol" to "Enroll"). Not in this phase:
the Formula / Help texts of the calculators (their explanations were not part of the wording pass, apart from the spelling).
Screenshots in `docs/ui_teal_screens/phase2/`.

### Phase 3: Home page (UI-21; `home_hub.R`, `home_finder.R`, `home_catalog.R`, `home_versions.R`, `home_design_tree.R`)

- Heading "Select a task", one subtitle line, then one large search field. The navbar search may stay; remove the duplicate search
  inside the cards.
- Four task tiles, each with a teal top border, a title, a one-line description, four example items and a link:
  1. Study planning: sample size and power.
  2. Analysis of existing data: 2x2 tables, Mantel-Haenszel, diagnostic tests, rates, SMR, vaccine efficacy.
  3. Outbreak and surveillance: attack rates, EARS/CUSUM, SIR/SEIR, herd immunity.
  4. Field survey methods: 30x7 cluster, PPS, systematic sampling, randomisation lists, non-response and weights.
- A "Study design selection guide" panel with one "Begin" button. The full guide no longer appears on Home.
- A "Saved work" panel showing recent Studies and recent or favourite calculators (from `sidebar_personal.R` and `mod_studies.R`).
  With no history, show the current "Most used" calculators instead, so new users still have shortcuts.
- A footer row of small chips: number of calculators and designs, DOI, R package link.
- Relocate, do not delete: Browse all calculators, Glossary, Formulas & LaTeX, and the "Three versions: which one should I use?"
  section; in a Help / More navbar menu or a labelled section lower on Home (ask the owner which).
- The four current section cards (Plan / Analyze / Outbreak / Survey) are replaced by the task tiles; every link they had must
  still exist.

Done 1 Dec 2026 (owner: the extras go to a Help menu in the navbar). Home (`R/home_hub.R`): "Select a task", one subtitle line,
one large search field with a "Browse all calculators" link under it (the duplicate search inside the old door card is gone; the
navbar search stays); four task tiles with a teal top border, a title, a one-line description, four examples that open their
calculator on that design (catalog keys, all built designs, tested) and a link: Study planning (all 60 planning calculators),
Analysis of existing data (all 12 analysis tools), Outbreak and surveillance (Outbreak Measures), Field survey methods (Survey
Sample Selection); a "Study design selection guide" panel with one "Begin" button; a "Saved work" panel filled in the browser from
the studies of this tab (with results) and the favorite and recent calculators, showing the six most used calculators when there
is nothing yet; a row of chips (72 calculators, 228 designs; the DOI; "R package", which opens the Cite page with the install
command). The Help menu (`R/home_help.R`) has five items: Study design guide, Browse all calculators, Glossary, Formulas & LaTeX,
Three versions: which one to use. They open one hidden page, "Help", whose tabs keep the old values of `home_helper`, so the guide
(free-text description included), Browse, the glossary and the formula sandbox are the same code as before; "Begin" and "Browse
all calculators" on Home open it. Every id of the old Home is kept (`home_search`, `home_go_wizard`, `home_go_browse`,
`home_go_plan`, `home_go_analyze`, `home_go_outbreak`, `home_go_survey`, `home_quick_*`), and the old cards' four links are the
tiles' links. On a phone, Help is a sixth tab of the bottom bar on the same row, opening upwards (tested at 390 px). A hidden
panel's link stays "active" after another tab is chosen, so Help would not open a second time; a small script clears it.
Tests: new `test-home_help.R`; the browser tests and the two audit tools follow the guide, Browse and the glossary to the Help
page. Full suite: 0 failures; axe clean on 18 pages (Home, the guide and its steps, Browse, Glossary, Studies, Cite) on desktop and
phone, light and dark. Screenshots in `docs/ui_teal_screens/phase3/`.

### Phase 4: Study design guide (UI-22; `design_wizard.R`, `design_free_text.R`, `design_cards.R`)

- One question at a time.
- Above the question, a row of previous answers ("1. Exposure assigned by investigator: No (observational)") with an "Edit" link
  on each.
- Each option is a card with a formal title, one example from community or hospital practice, and the resulting design name as a
  small label.
- A side panel shows the design classification tree with the current path highlighted, and a note "Based on the classification of
  Grimes and Schulz (Lancet, 2002)". On phones the tree collapses under the question.
- The first question stays as it is now (the branching follows `docs/design_identification_algorithm.md`, based on how
  participants were selected).
- The current first step has 15 options. The non-design options (analyse counts, randomisation list, browse by test family,
  systematic review, mixed methods, case report or series) must stay reachable: (a) a short first step "Type of task" before the
  design questions, or (b) routed from the Home tiles. Ask the owner which. No route removed.
- Keep the free-text feature ("describe your study in a sentence"); it fills in the answer row the same way it does now.
- `test-ui_wizard.R` and `test-ui_every_design.R` must still pass: every design endpoint remains reachable.

Done 1 Dec 2026 (owner: (a), a "Type of task" step). New `R/design_wizard_steps.R`; the decision tree (`R/home_design_tree.R`) is
unchanged, so the free-text reader, the tree tests and every end point are as before. The guide opens on "What is the task?":
"Plan a study: identify its design and the sample size" leads to the tree's first question, which now shows its nine design options;
the six other tasks (existing counts, study logistics, browse by test family, a review, mixed methods, a case report or series) are
root's options 10-15 offered here and lead straight to their tools (the step answers root for them), and the first design question
has a link back to the type of task. One question at a time, as before; each option is a card (the radio input
`design_wizard_choice` is kept, so the keyboard and the tests work as before) with the title, an example from community or
hospital practice for the classifying questions (type of task, the first question, allocation, selection basis, unit of
allocation; illustrations, not claims from a source) and the design it leads to (its own label, else the end point it reaches,
else the design its answer sets). The answers so far are a numbered row above the question ("2. What is the primary purpose of
your study? Compare groups / ...") with "Edit" on each: it replays the earlier answers and drops the later ones; answers filled in
by the free-text reader keep their "auto-suggested" note. A side panel shows the classification of clinical research with the
current path marked, citing Grimes & Schulz, Lancet 2002;359:57-61 (the abstract was read in PubMed; the full text was not
available); on phones it is folded under the question. Also: buttons styled as links no longer render as filled grey buttons.
Tests: new `test-design_wizard_steps.R` (the task step covers root, Edit replays reach the same question for free-text traces, the
classification path, the cards); a browser test for the type of task and Edit. Full suite 0 failures; the slow
`test-ui_every_design.R` 0 failures; axe clean on 18 pages, light and dark. Not done: examples for the options of the later, more
specific questions (about 140 question nodes); they show the design they lead to but no example. Screenshots in
`docs/ui_teal_screens/phase4/`.

### Phase 5: Shared calculator layout (UI-23; `mod_shared_ui.R`, pilot on `mod_proportion.R`)

- Desktop: two columns. Left: inputs, each row as label + short hint on the left and the control on the right. Right: a sticky
  result card.
- Result card: a teal header strip showing "Required sample size" and the large number. Below it: the arithmetic (sample for
  analysis, then the non-response adjustment shown explicitly, e.g. 385 / 0.90 = 428); a one-sentence formal statement of the
  result; buttons Copy protocol text and Add to study; the formula and reference line.
- Keep the existing Export (protocol paragraph, CSV, JSON, citation), Power / sensitivity curves and Advanced options; they move
  under the result card or stay collapsed, not removed.
- Phones: the result becomes a bar fixed above the bottom navigation, with "Details" opening the full result card. Formula / Help /
  Reference move into the overflow menu.
- Built in the shared UI layer so every calculator can use it. Proportions first, shown to the owner before roll-out; then batches
  by sidebar group, tests after each batch.

Done 1 Dec 2026 (owner approved the Proportions pilot). Shared layer in `R/mod_shared_ui.R`: `calculator_layout_ui()` (inputs left,
each row a label and the control beside it; the result card right, sticky), `result_card_ui()`, `render_result_card()`,
`label_hint()`, `export_accordion_ui()`, a generic headline read from the result (`.generic_headline()`: the total, the size
per group under it, the number to enroll when it differs, with labels for the fields that are not a plain n) and
`render_export_handlers(card = TRUE, eager, headline_fn)`. The card: a teal strip with the headline, the module's result as
before (output `result`, ids unchanged), the arithmetic, a formal sentence (Proportions), "Copy protocol text" (copies the
protocol paragraph; for the simulation calculators, whose result is computed only when asked, it opens the Export panel first),
"Add to study", the method and its reference, then the folded Export and power / sensitivity curves. On a phone the card follows
the inputs and a teal bar above the bottom navigation shows the headline with "Details". Proportions (pilot): label-and-hint rows,
the non-response adjustment written out (385 / 0.90 = 427.8, rounded up to 428), a one-sentence statement per design. Converted
by sidebar group, tests after each batch: 52 calculators in all (Estimate 9, Trials 12, Observational 6, Survival 3, Tests 15,
Diagnosis 5, Attrition and EVPI). Own headlines where the generic one would mislead: Simon (the minimax design), Interrupted Time
Series (time points), Competing Risks (patients for the chi-square test), Psychometrics (10 subjects per item), EVPI (money, two
decimals); resource-equation checks show E and the verdict. Not converted (no single answer to put in a headline): Effect Size,
Pilot, Epidemic Models, Randomization List, Survey Sample Selection, Survey Weights, Qualitative, Ecological; the 12 Analyze tools
follow in phases 9 and 11. Group Sequential's interim-analysis inputs now come before the result. Also: the calc_ prefix is kept
for the exported calculators (the layout helpers are named calculator_*), headline labels are not upper case. Full suite 0
failures, slow every-design test 0 failures, axe clean (15 calculators light, 6 dark, desktop and phone). Not done: the
label-and-hint rows and the one-sentence statement exist for Proportions only; the other calculators keep their labels in the
two-column rows and have no statement (writing one per design for about 50 calculators is open); the phone's overflow menu for
Formula / Help / Reference was not added (the three tabs fit in one row). Screenshots in `docs/ui_teal_screens/phase5/`.

### Phase 6: Percentage inputs (UI-24; highest-risk phase)

- A shared helper (e.g. `pct_input()`) that shows a numeric input in percent and returns a fraction to the server code. Convert
  only at the module boundary; `calc_*` keeps receiving fractions.
- Applied first to: Proportions (expected proportion, absolute margin, relative margin, p0, p1, p2); the shared non-response input
  in `mod_shared_precision.R`; confidence level as a segmented control 90 / 95 / 99 % plus "Other".
- Margin of error: segmented control +/-3 / +/-5 / +/-10 percentage points plus "Other". Keep the absolute / relative switch.
- Guard: a value under 1 typed into a percent field (e.g. 0.05) shows "Did you mean 5%?" and is not silently computed.
- `mod_shared_link.R` pushes values into other calculators' inputs with `updateNumericInput()`; every pushed value going into a
  percent input is multiplied by 100. A test for each link that targets a converted input.
- Check `mod_randomization.R` and `mod_survey_selection.R` (they also call `updateNumericInput()`).
- Studies entries, the protocol paragraph, the .docx export, CSV and JSON show percentages where the screen does. JSON and CSV still
  carry the exact numeric value, with the unit in the field name or a note.
- Studies saved before the change show fractions; they must still display and export correctly and not be treated as duplicates or
  errors.
- Tests: for each converted calculator, 50 % / +/-5 gives exactly the same `calc_*` result as 0.5 / 0.05 did before (e.g. 385 for
  the default proportion case).
- After the pilot, list every other module with proportion-type inputs and convert them in batches (about 925 `numericInput()`
  calls in all; counts, means, SDs, alpha and power stay as they are unless the owner decides otherwise). Ask whether alpha and power
  should also be in percent.

Done 1 Dec 2026 (owner: alpha and power in percent too, "mention this in bold and specifically"). Shared layer, new
`R/mod_shared_percent.R`: `pct_input()` shows a field in percent and states the unit in bold in its label ("in percent (%)", "in
percentage points", or for a margin with an absolute / relative switch "in percentage points (absolute) or in percent of the
estimate (relative)"); `pct_value()` hands the server code the fraction, NULL while the field is empty, and while a value under 1 has
not been confirmed a validation message instead of a result ("Did you mean 5%?"; the field shows the same question with "Use 5%"
and "Keep 0.05%" buttons). `conf_choice_input()` (90 / 95 / 99 % / Other) and `margin_choice_input()` (+/-3 / 5 / 10 points / Other,
the absolute / relative switch kept). No default value of any calculator is under 1%, so the guard never fires on a default.

- Pilot (commit c6ca554): Proportions and the shared non-response field (`nonresponse_input()`, used by Means, Cluster, Rate,
  Diagnostic). Batches A to E (commits e9ea75a and 972eecc): every other calculator with proportion-type inputs. Converted to
  percent: proportions, risks, prevalences, sensitivities and specificities, response and event probabilities, allocation shares,
  category and cell proportions (also those the page builds itself: kappa categories, contrast shares, strata, goodness-of-fit and
  contingency cells, ordinal categories), attrition and non-response, vaccine efficacy and coverage, FDR level, I-squared,
  bioequivalence CVs, alpha, beta, power and target conditional power; confidence levels as the 90 / 95 / 99 / Other control,
  including the confidence level of the Analyze tools. Margins and differences of proportions (TOST and non-inferiority margins,
  risk differences, the precision of PPV / NPV) are in percentage points. Attrition already took percentages; it now states the
  unit in bold. The Effect Size converters' list of null / alternative proportions is typed in percent ("25, 25, 25, 25"); a list
  that sums to 1 is refused with a request for percentages rather than divided silently.
- Kept as decimals, on purpose: correlation-type and model coefficients (ICC, rho, R-squared, eta-squared, kappa, Cronbach's alpha,
  AUC and C-statistic, shrinkage, nonsphericity epsilon, the CRT coefficient of variation k, the slope ICC), the Noether
  probabilities of the nonparametric tests (effect-size parameters defined by their formulas, e.g. tau = 2 p1 - 1), the ROC false
  positive rate bounds of a partial AUC, the information fraction and boundary shape of group sequential designs, the ITS share of
  time points before the interruption, the competing-risks ratio rr, and the relative precision of a mean (Means: in absolute mode
  the same field is in the outcome's units).
- Display: the Studies entry, the protocol paragraph (and so the .docx), the power / sensitivity curves (axis in % or percentage
  points) show percentages; the CSV and JSON keep the exact fractions with a `units_note`. Which `calc_*()` argument is in percent is
  listed once per calculator (`.percent_input_specs`, with "switch" margins and conditional cases such as TSA's effect `mc`, a risk
  difference only when the outcome is RD). Studies saved before the change keep their stored strings and still open and export.
- Links between calculators (`mod_shared_link.R`): each pre-filled value is scaled by the factor between the two fields (x 100 or
  / 100), read from the pages themselves (`data-pct-for` on every percent field), so no list has to be kept by hand; today every
  linked proportion is in percent on both sides (factor 1) and the test checks each entry. `mod_randomization.R` and
  `mod_survey_selection.R` only update their random seed: nothing to change.
- `calc_*()` functions are unchanged. Their message "must sum to 1" is shown as "must sum to 1 (100%)" on the pages
  (`.ui_message()`), as the fields now sum to 100.
- Tests: `test-percent_inputs.R` (equality: 385, 428, 146 and the other Proportions cases, diagnostic and kappa cases, the guard,
  old Studies entries, CSV / JSON / display, the switch and conditional units); `test-effect_links.R` (scaling of every link);
  `test-percent_parity.R`: every calculator, design by design, on its default inputs, gives the same numbers as before the change
  (2506 numbers in 69 calculators; ecological, meta-analysis power and qualitative have no numeric default result; reference table
  `tests/testthat/fixtures/percent_parity.csv` built by `tools/ui-audit/percent_parity.R` from commit 8fc4281). The same tool's
  extended mode, which also tries every other choice of every radio group and drop-down one at a time, was run on the old and the
  current code for the 63 converted calculators (1516 runs, 13439 numbers): no difference. Correction (2 Dec 2026): the first
  reference table (2240 numbers, 64 calculators) had missed chi-square, log-rank, nonparametric, Bayesian, GLMM and RMST, whose
  result is computed in the background and was not found by the tool; the tool now reads it, the table was rebuilt from 8fc4281,
  and these six match too.
- Accessibility (2 Dec 2026): axe-core (`tools/ui-audit/a11y.R`) on the 63 converted calculators, desktop and phone width,
  light and dark: no violations.

### Phase 7: Source of the anticipated value (UI-25)

- An optional text field under expected prevalence / proportion (and similar inputs in other calculators later): "Source of
  estimate (included in protocol text)".
- Inserted into the justification / protocol paragraph, the Studies entry and the .docx export. When empty, the paragraph reads
  exactly as it does now.

Done (2 Dec 2026):
- Proportions: one field per design, under the expected proportion(s): `source_precision`, `source_single`, `source_two_sample`,
  `source_posthoc_pairwise` (new ids; none renamed). The field is `source_estimate_input()` (R/mod_shared_ui.R), labelled "Source of
  estimate (included in protocol text)" with the hint "Optional: the study, survey or pilot the anticipated value comes from". A
  calculator passes it with `render_export_handlers(..., source_fn = )`; no other calculator has it yet.
- Protocol paragraph (`format_justification(source = )`): one sentence before the reference, "Source of the anticipated value:
  <text>." The text is put on one line, trimmed, cut at 500 characters and made ASCII like the rest of the paragraph. Empty, blank
  or missing: the paragraph is identical to before (tested).
- Studies entry: a `source` field (entries made before have none and show nothing); a line "Source of estimate: ..." under the
  inputs; in a table of several results, one line when all have the same source, otherwise a column. The same result with another
  source is a separate entry.
- Word file: the same line under the inputs (and the paragraph carries the sentence); the column in a table.
- `calc_*()` unchanged; CSV and JSON unchanged (they hold the result, not the protocol text).
- Found while checking in the browser, and fixed (R/mod_studies.R): the "recent calculations" recorder counted a calculator page
  being added while the app loads the others as a change, so every calculator computed its defaults during the first minute (the
  simulations too) and about 20 untouched calculators filled the recent list. It now starts only when an input the calculator
  already had changes; the folding panels and the study picker do not count. After the fix, with no action at all, the recent list
  stays empty except for the calculator the app was opened on; the browser test of recent calculations still passes.
- Tests: `test-source_estimate.R` (paragraph identical when empty, the sentence, ASCII and length, the Studies entry and old
  entries, one line or a column, the Word file, each Proportions design in the server, the recorder rule).
- Screenshots: `docs/ui_teal_screens/phase7/` (the field; the Studies entry with the source).

### Phase 8: Sensitivity table (UI-26)

- Proportions calculator: a 3 x 3 table of required sample size for alternative prevalence values (20 / 30 / 50 %, or values
  around the user's input) against +/-3 / +/-5 / +/-10 points at the chosen confidence level, with the current cell highlighted.
- Computed with the existing `calc_*` function; no new formula.
- In addition to the Power / sensitivity curves, not a replacement. Later the same idea for Means and other precision calculators.

Done (2 Dec 2026):
- Proportions, precision design: the result card has a table "Sample size for other assumptions" under the method and reference,
  above Export (new slot `below_method` of `calculator_layout_ui()`; no other calculator uses it yet). Rows 20 / 30 / 50%, columns
  +/-3 / 5 / 10 percentage points, or +/-5 / 10 / 20% of p with relative precision. The user's own proportion and margin take the
  place of the nearest default (a tie replaces the smaller, so 50% stays), so the current calculation is always a cell; it is
  highlighted in the teal tint, bold, and marked for screen readers (`aria-current`, "current calculation").
- Confidence level, population size and non-response are as entered (the caption says which confidence level, and "number to
  enroll" when non-response is given, as the headline then is). Every cell is `calc_proportion_precision()`; no new formula. A
  combination with no answer (a margin as wide as the proportion) shows a dash, explained under the table. The table is shown only
  when the main result exists, and not for the other designs.
- Fixed on the way: in dark mode a highlighted table cell (`table-active`) had white text on the light tint, because Bootstrap
  paints it with an overlay colour fixed when the theme is built; the overlay now follows the theme's tint (R/run_app.R).
- Tests: `test-sensitivity_table.R` (every cell equals `calc_proportion_precision()`; 20/30/50 x 3/5/10 with 385 at 50% / +/-5;
  the user's values in place; the current cell equals the headline with 99%, a population size and non-response; relative
  columns; the labels, the single `aria-current`, the dash; the server output follows the inputs and is absent for other designs).
  axe clean on Proportions, desktop and phone, light and dark.
- Screenshots: `docs/ui_teal_screens/phase8/` (defaults; 12%, +/-4 points, 99%; dark mode).

Also done on 2 Dec 2026 (owner: "change this accordingly", after phase 7): results that are proportions are shown in percent where
the inputs are -- the Studies entry, the Word file and the protocol paragraph (`.percent_result_specs` in R/mod_shared_percent.R,
per calculator: percentages, and percentage points for differences and absolute margins; power everywhere). p-values, ratios,
coefficients, coefficients of variation, weights, design effects and information fractions stay decimals; the result itself, the
CSV and the JSON keep the fractions. Every rule was checked against the reference results of all calculators (no value outside
-1 to 1 is caught; `test-percent_results.R`).

### Phase 9: 2x2 table analysis (UI-27; `mod_analyze_2x2.R`, `content_analyze_2x2.R`)

- The input laid out as a real 2x2 table: columns Outcome present, Outcome absent, Total, Risk per 1,000; rows Exposed, Unexposed,
  Total; small a / b / c / d labels in the cells; totals and risks calculated live.
- Optional "Exposure label" and "Outcome label" fields, used in the result sentence.
- Study design as a segmented control (Cohort / trial, Cross-sectional, Case-control).
- The principal measure depends on the design: cohort, the risk ratio as the headline; case-control, the odds ratio as the headline,
  with the risk ratio shown as "not estimable from case-control sampling" rather than a number (confirm with the owner first: today
  the RR may be displayed for case-control data); cross-sectional, the headline labelled "prevalence ratio" (same arithmetic as RR),
  prevalence odds ratio as secondary.
- Below the headline, a simple confidence-interval line with a reference mark at 1.
- A formal result sentence, e.g. "The risk of the outcome among the exposed was 4.0 times that among the unexposed (6.0 vs 1.5 per
  1,000; 95% CI 1.4 to 11.2). Chi-square p = 0.004; Fisher's exact p = 0.006."
- A "Measures of impact" card: risk difference per 1,000, AF exposed, PAF, NNT/NNH.
- Measures secondary for the chosen design (e.g. OR in a cohort) collapsed under "Show", not removed.
- Data adequacy notes before the results: few events, any expected cell count below 5, any zero cell.
- Display rounding: ratios to 2 significant figures (3 when below 10 preferred: ask the owner); risks and risk differences per
  1,000; p to 3 decimals ("p < 0.001" below that); no trailing decimal point. Exports (CSV / JSON) keep full precision.
- `test-calc_analyze_2x2.R` passes unchanged. UI tests added for the design switch and the rounding.

Done (2 Dec 2026). Owner's answers: case-control risk ratio "as not estimable"; rounding "yes 2 to 3 figures", read as the plan's
question put it: ratios to 3 significant figures below 10 and 2 from 10 up (4.03, 1.43, 0.532, 11, 150).
- The page uses the shared layout (inputs left, result card right). The counts are a real table: Outcome present / Outcome absent /
  Total / Risk per 1,000 (Prevalence per 1,000 for cross-sectional), rows Exposed / Unexposed / Total, small a / b / c / d tags in
  the cells, totals and risks drawn by the server as the counts change. The count fields keep their ids (a, b, c, d) and each has a
  label for screen readers ("a: exposed with the outcome"). For case-control the risk cells read "n/a", with a line under the
  table saying why.
- Study design is a segmented control (Cohort / trial, Cross-sectional, Case-control; id `design` unchanged) with one line under it
  for the chosen design. Optional Exposure label and Outcome label fields (new ids `exposure_label`, `outcome_label`) are used in
  the result sentence.
- The headline is the principal measure: risk ratio (cohort), prevalence ratio (cross-sectional; the same arithmetic), odds ratio
  (case-control), with its interval under it. For case-control the risk ratio is stated as "not estimable from case-control
  sampling", and so are the risk difference and the number needed. `calc_analyze_2x2()` already returned no risk ratio for
  case-control data, so no number was being shown before either.
- Under the headline: the data adequacy notes first (a zero cell, fewer than 10 events or cases, an expected count below 5, an NNT
  interval that is not finite), then a confidence-interval line on a log scale with a dashed mark at 1 (an SVG with a text
  description for screen readers), the risks per 1,000, and the chi-square and Fisher's exact p.
- The formal sentence, e.g. "The risk of lung cancer among those exposed to smoking was 4.01 times that among those not exposed
  (5.97 vs 1.49 per 1,000; 95% CI 1.43 to 11). Chi-square p = 0.004; Fisher's exact p = 0.006." Case-control: "The odds of
  exposure ... among cases ... were 4.03 times those among controls". A ratio of 0 (a zero cell) is said as such.
- "Measures of impact" card under the method: risk (or prevalence) difference per 1,000, attributable fraction among the exposed,
  population attributable fraction, NNT or NNH (cohort), each with its interval. Folded under "Show other measures and the full
  table": the secondary ratio (odds ratio for cohort, prevalence odds ratio for cross-sectional), the full table of every measure
  as before, the chi-square statistic and N. Nothing was removed.
- Rounding (screen only): ratios as above; risks per 1,000, differences and percentages 3 significant figures; p to 3 decimals,
  "p < 0.001" below; no trailing decimal point. The result, the Studies entry, the CSV and the JSON keep full precision.
- Tests: `test-calc_analyze_2x2.R` unchanged and passing; `test-analyze_2x2_ui.R` (rounding; the design switch and the principal
  measure; case-control "not estimable"; live totals and risks; notes before the results; the sentence with and without labels;
  the CI line; the ids). Percent parity unchanged. axe clean, desktop and phone, light and dark.
- Screenshots: `docs/ui_teal_screens/phase9/` (cohort with labels; case-control; a zero cell in dark mode).


### Phase 10: Phones (UI-28; `phone_shell.R`)

- The 2x2 table stays a grid on phones (today the headings and four cells stack in one column, so it is not clear which cell is a,
  b, c or d).
- Sticky result bar on calculators (from Phase 5).
- No install banner on phones (from Phase 2).
- `test-phone_shell.R` passes; a check that the 2x2 grid keeps two columns at 360 px width.

Done (2 Dec 2026):
- The 2x2 table of phase 9 kept its grid at 360 px (a beside b, c beside d), but the count fields were 48 px wide and showed "21"
  for 2163. Below 576 px the table now has tighter cells, no spin arrows and count fields of at least 3.9 rem: at 360 px each is
  77 px and four-digit counts show in full; the page does not scroll sideways (R/mod_analyze_2x2.R).
- The sticky result bar of phase 5 is on the 2x2 page too (it uses the shared layout since phase 9): "Risk ratio: 4.01" and
  Details. The browser version's line under the navbar is hidden on phones (phase 2, `d-none d-sm-flex`).
- Checked at 360 px: Proportions with the phase 7 source field and the phase 8 table fits without sideways scrolling.
- Tests: `test-phone_shell.R` passes, with a browser test at 360 px (the four count fields in two rows of two, the counts shown in
  full, no sideways scrolling, the result bar fixed with the measure, no errors) and a test that the browser version's line is
  hidden below 576 px.
- Screenshots: `docs/ui_teal_screens/phase10/` (the 2x2 table at 360 px before and after; Proportions' table at 360 px).


### Phase 11: Units and rounding in the other Analyse tools (UI-29)

- The Phase 9 display rules (per 1,000, p to 3 decimals, no trailing dots, principal measure first) in Mantel-Haenszel; Rates;
  Standardisation / SMR; Diagnostic test evaluation; Vaccine efficacy; Outbreak measures. One tool per commit.

Done (2 Dec 2026), one commit per tool:
- The rounding helpers of the 2x2 page are shared (R/display_format.R): ratios to 3 significant figures below 10 and 2 from 10 up;
  risks per 1,000, rates, differences, percentages and test statistics to 3 significant figures; p to 3 decimals ("p < 0.001"
  below); no trailing decimal point. Only the page is rounded; results, Studies, CSV and JSON keep full precision.
- Mantel-Haenszel: a line with the adjusted principal measure first (risk ratio for cohort data, odds ratio for case-control) and
  the crude value; the risk ratio row before the odds ratio; risk differences per 1,000; the tests as "29.1 (1 df), p < 0.001".
- Rates: each design opens with its principal measure (the rate with its exact interval; the exact rate ratio; the
  Mantel-Haenszel adjusted rate ratio); rates were shown to 4 significant figures before.
- Standardisation / SMR: the SMR with its exact interval, the directly standardized rate, or the ratio of two standardized rates
  first; observed counts as whole numbers.
- Diagnostic test evaluation: sensitivity and specificity in one line first; percentages to 3 significant figures (90.1%, 0.500%),
  likelihood ratios by the ratio rule (0.00595 is 3 significant figures).
- Vaccine efficacy: VE with the interval of the tool's first method first; a p-value that was printed with forty decimals is now
  "p < 0.001".
- Outbreak measures: the exposure with the highest risk ratio first, with its interval and both attack rates; the risk difference
  in percentage points; Fisher p to 3 decimals (it was "0.00000000498").
- Attack rates and case fatality stay percentages (Outbreak, Vaccine efficacy), as they are usually reported; "per 1,000" is used
  for the risks of the 2x2 page and the risk differences of Mantel-Haenszel.
- Not in this phase and left as they were: Meta-analysis, Confidence intervals, Compare two groups, Paired and trend tests, and
  Aberration detection (Mantel-Haenszel's old helpers are kept for Meta-analysis, which uses them).
- Tests: `test-analyze_2x2_ui.R`, one test per tool on its default inputs (the principal line first, the rounding, p); the calc tests
  are unchanged; percent parity unchanged.


### Phase 12: Testing and release (UI-30)

- Run the full test suite, including `test-ui_smoke.R`, `test-ui_every_design.R`, `test-ui_lazy.R`, `test-browser_build.R` and
  `test-accessibility.R`.
- Rebuild the browser (Shinylive) version and confirm it starts and loads calculators in the background as before.
- Manual checklist on desktop and on a phone, in light and dark mode: every calculator opens; search, favourites and recent work;
  the guide reaches every design, and free text pre-fills; Add to study and Word export; Export CSV / JSON / citation; curves and
  advanced options; Cite page and glossary; `run_app(calculator = ...)` opens the right calculator.
- Update `NEWS.md`, bump the version (e.g. 1.1.0), update `CITATION.cff` / `inst/CITATION`, and release a new Zenodo version (the
  concept DOI stays the same).

Done (2 Dec 2026), apart from the release itself. Results in `docs/ui_teal_comparison.md` (old `main` 951c69e against `ui-teal`):
- Full suite with the slow lane (`S2R_SLOW_TESTS=true`), browser tests included: 1,235 tests, 0 failures; 31 skips, each explained
  (16 calculators with one design; 15 cross-checks against reference packages not installed in the sandbox). The five named files
  pass; `test-ui_every_design.R` had been skipped in the normal runs (slow lane) and was run on its own: 56 calculators, every
  design, 0 failures.
- Old against new: every calculator's default results identical (72 calculators, 2,499 values); every other choice identical
  (13,439 values, phase 6); no input, button or output id lost on any page; two titles respelled in phase 2 with saved favourites
  mapped.
- Shinylive: the `docs` workflow run by hand on `ui-teal` exported the app and booted it in Chrome (page after 32.7 s, first result
  1.4 s, no output errors; last `main` build 34.4 s and 0.8 s); not deployed (deploy runs from `main` only). Calculators load when
  opened in the browser build, as before.
- The manual checklist, scripted with Playwright in a real browser, desktop (1366 px) and phone (390 px), light and dark: 55 of 55
  (Home; search; a result; advanced options; curves; export of the protocol text, CSV, JSON, BibTeX and RIS, read back; Add to study
  and the Word file; glossary; the guide's free text; Cite; text at 200% on six pages; no JavaScript errors; `run_app(calculator =
  "means")` opens Means). Favourites, recent calculators and the every-route guide are covered by their browser tests.
- Found and fixed: a result card taller than the window (Proportions with its sensitivity table) could not be scrolled to Export
  and the curves; it now scrolls inside itself. At 200% text the sensitivity table and the 2x2 measure tables made the page scroll
  sideways; they scroll inside their boxes now.
- axe-core on every calculator (desktop and phone) and the other screens, light and dark: 324 scans, 0 violations.
- Version 1.1.0 (`DESCRIPTION`, `R/citation_info.R`, `CITATION.cff`, `inst/CITATION`, `NEWS.md`); the citations use the Zenodo
  concept DOI 10.5281/zenodo.23793832 (looked up in Zenodo's public record of v1.0.0), which resolves to the latest release.
- Left for the owner: merge into `main`, publish the GitHub release `v1.1.0` (Zenodo then archives it), set `date-released` in
  `CITATION.cff` to that day; a pass on a real phone (UI-13).


## Part C: Places where a function could be lost, and how each is protected

1. Percent conversion (Phase 6): a silent factor-of-100 error is the only way results could become wrong. Protected by converting
   only at the boundary, equality tests against the old results, the "Did you mean 5%?" check, and converting the cross-calculator
   links.
2. Guide routes (Phase 4): the 15-option first step includes non-design tasks. Protected by keeping every route (via a "Type of
   task" step or the Home tiles) and the every-design test.
3. Free-text study description: must still pre-fill the guide.
4. Home extras: Browse all, Glossary, Formulas & LaTeX, "Three versions", Most used. Moved, not deleted.
5. Install instructions: moved into a link / dialog, not deleted.
6. Odds ratio in cohort, risk ratio in case-control: collapsed or marked, not deleted. Exports still include all measures.
7. Rounding: on screen only; exports keep full precision.
8. Studies saved before the change: must still open and export.
9. Ids: no module, input or calculator id is renamed, so links, favourites, recent items and Studies keep working.
10. Offline build: no web fonts or external assets.
