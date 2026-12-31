# Plan: RStudio / Positron addins for the app (PKG-13)

Status: milestone 1 built 25 Dec 2026 (`R/ss_app.R`, the `?open=` link in `R/run_app.R`); milestone 2 built 26 Dec 2026
(`R/ss_insert.R`, `R/design_calls_data.R` made by `tools/ui-audit/design_calls.R`); milestone 3
built 26 Dec 2026 (`R/ss_methods.R`); milestone 4 built 31 Dec 2026
(`R/calc_result.R`, `study_code()` in `R/mod_studies.R`). The addins have not yet been tried inside RStudio or Positron.

Milestone 4 as built: it does not use the map, which knows only each page's default inputs. In a Shiny session `new_ss_result()`
keeps the outermost `calc_*()` call with its arguments, per page; a result added to a study takes the call whose value is identical
to the result shown, so a result the page changed has no code rather than wrong code. Checked by running every design's page and
its code: they agree for all designs with a single exported call.

Milestone 3 as built: the generator also keeps each page's title, citation and backend, so `ss_methods()` names the same design and
reference as the Studies tab. When several pages use one function, the page whose settings agree with the call is taken.

Milestone 2 as built: the map is not written by hand. The generator runs each design's page on its default inputs (as the
percent-parity check does) with every exported `calc_*()` function wrapped, and keeps the call whose value is the page's
result, so the code gives the page's numbers by construction. It also adds `ss_code()`, the same code from the console. The
window shows the page's arguments and, folded, the function's other plain arguments (such as `alpha` and `power`).

As built, milestone 1 differs from step 1 below in one point: the app always runs in a separate R process started with
`system2()`, also in RStudio, not as an RStudio background job. A background job cannot be stopped from R code, so
`ss_app_stop()` could not end it; a process can be (`tools::pskill()`), and it is stopped when the R session ends. The Viewer is
`getOption("viewer")`, which RStudio and Positron both set, so milestone 1 needs neither `rstudioapi` nor `mirai`.

## Where it stands

The package has one addin, *Find a sample size calculator* (`ss_find_addin()`, `inst/rstudio/addins.dcf`, PKG-02). It opens a
search window and then calls `run_app(calculator = key)`. This has three problems:

- **`run_app()` blocks the console.** While the app is open the user cannot run code, and closing the app ends the session's work
  in it.
- **Every search starts a new app.** Each one waits for the app to start up again, and the Studies list (kept in the browser tab's
  sessionStorage) is lost each time.
- **Nothing comes back into the script.** A number worked out in the app has to be copied by hand. The package already has what
  the script side needs: the exported `calc_*()` functions, `print()` of the result and `ss_text()`.

## Goal

The app runs next to the editor without blocking it, and its results go into the user's script or report as code that runs again.

## The addins

Each is one row in `inst/rstudio/addins.dcf` and one exported function.

| Addin | Kind | What it does |
|---|---|---|
| **Open Epidemiology Suite** | not interactive | Starts the app in the background and shows it in the Viewer pane. A second click shows the running app and does not start another. |
| **Find a sample size calculator** (exists) | gadget | Same search as now, but it opens the choice in the running app. It starts the app only if none is running. |
| **Insert sample-size code** | gadget | Pick a design, fill in its inputs and see the result live. *Insert* writes `res <- calc_...(...)` at the cursor, optionally with the `ss_text(res)` sentence as a comment. |
| **Methods sentence for the selected call** | not interactive | Select a `calc_*()` call in the editor; the addin runs it and inserts the `ss_text()` sentence below it. In R it goes in as a comment; in R Markdown or Quarto, as plain text. |
| **Stop Epidemiology Suite** | not interactive | Stops the background app. |

Later, and optional: a *Copy as R code* button on the app's Studies tab, giving one `calc_*()` call per saved entry. It needs the
same design-to-function map as *Insert sample-size code*.

## How

### 1. Background launch: `ss_app_start(calculator = NULL, where = c("viewer", "browser"))` and `ss_app_stop()`

- **In RStudio:** `rstudioapi::jobRunScript()` runs a temporary script that calls
  `run_app(port = <free port>, launch.browser = FALSE)`. The console stays free, and the app's log is in the Background Jobs pane.
- **Elsewhere** (Positron, a terminal, or RStudio without the API): a background R process via `mirai`, already in Suggests. If
  that is not installed either, it falls back to the current blocking `run_app()` with a message saying so.
- **Wait and show:** the addin waits until the port answers (with a timeout and a clear message if it doesn't), then opens the
  URL with `rstudioapi::viewer()` (the Viewer pane allows localhost) or `utils::browseURL()`.
- **One app at a time:** the URL and the job or process id are kept in a package environment. A second call reuses the running
  app; `ss_app_stop()` ends it.

### 2. A link that opens one calculator: `?open=<design key>`

Today the starting calculator can only be set when the app object is built (`epidemiologysuite_app(calculator = ...)`). The server
will read `session$clientData$url_search` once at start and, for a known key, call `jump_to_module()` (an unknown key is ignored).
Then *Find* only has to point the Viewer at `<url>?open=<key>`, with no restart. A tab that is already open keeps its Studies list.

### 3. Design-to-function map, for *Insert sample-size code*

No table today says which `calc_*()` function, with which fixed arguments, computes each of the 265 designs.

- **New file:** `R/design_calls.R` holds `.design_calls`, with one row per design key: the function name, its fixed arguments
  (e.g. `design = "icc"`) and the arguments the user fills in.
- **Defaults:** the default inputs are the app's own defaults, so the gadget opens with the same numbers as the page.
- **Tests:**
  - every key in `.home_search_table()` either has a row or is listed as "app only" (e.g. pages that need an uploaded file);
  - every named function exists;
  - every row's call runs with its defaults;
  - for a sample of rows, the call's headline number equals the app's for the same inputs, using the percent-parity fixture
    already in `tests/`.

### 4. The *Insert sample-size code* gadget

`shiny::runGadget()` in a `dialogViewer`, like the existing addin.

- **Layout:** the search box at the top; then a form built from the map row (numeric inputs, choices for `match.arg()` arguments);
  then the printed result, updated as inputs change.
- **Insert:** `rstudioapi::insertText()` at the cursor. The code is written with `deparse()`, one argument per line, with only the
  arguments that differ from the function's own defaults.
- **Test:** the written code is parsed and run again, and it must give the same result as the preview.

### 5. *Methods sentence for the selected call*

- **Run:** `rstudioapi::getSourceEditorContext()` gives the selection. It is parsed and must be a single call to an exported
  `calc_*()` function, or else the addin shows a message and changes nothing. The call runs in a new environment that has the
  global environment as its parent.
- **Insert:** the `ss_text()` sentence goes in on the line after the selection.

## Packaging and CRAN

- `rstudioapi` goes in Suggests, not Imports. Every use is guarded by `requireNamespace("rstudioapi")` and
  `rstudioapi::isAvailable()`, so the package installs and checks without it.
- No new Imports. `mirai` is already in Suggests.
- The new exported functions get help pages, with examples wrapped in `if (interactive())`. Tests that start a process use
  `skip_on_cran()`.
- README (the "Finding a calculator" part), NEWS, a vignette paragraph and CHECKLIST PKG-13.

## Tests

- **Automatic:**
  - the map's tests (step 3);
  - the code writer gives code that parses and runs (step 4);
  - `?open=` is read through `shiny::testServer()`, for a known and an unknown key;
  - start, reuse and stop of the background app through the `mirai` path, skipped on CRAN;
  - `addins.dcf` lists exactly the exported addin functions.
- **By hand (owner):** each addin in RStudio and in Positron. Positron reads `addins.dcf` but supports only part of `rstudioapi`;
  where it lacks a call, the addin uses the browser or a message.

## Milestones

1. **Background launch, `?open=` and *Find* reusing the running app (steps 1–2).** Small, and it removes the blocked console
   straight away.
2. **The design-to-function map and *Insert sample-size code* (steps 3–4).** The largest part: 265 designs. Start with the main
   design of each of the 76 calculators, and list the rest as "app only" until they are added.
3. ***Methods sentence for the selected call* (step 5).** Small, once milestone 2's checks on calls exist.
4. **Optional: *Copy as R code* on the Studies tab.** It reuses the map.

## For the owner to decide

- **Where the app opens by default:** the Viewer pane, which is narrow but stays inside RStudio, or the browser.
- **Positron:** whether it must work fully there, or only as well as its partial `rstudioapi` allows.
- **Which designs the map covers first,** if not one per calculator.
- **Timing:** build now on this branch, or after CRAN accepts 1.1.1 (all of it would go into the next release, 1.2.0).
