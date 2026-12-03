## Submission

This is a new submission (epidemiologysuite 1.1.0). Version 1.0.0 was released on GitHub and archived on Zenodo only; it was never
submitted to CRAN.

## R CMD check results

0 errors | 0 warnings | 2 notes

* `R CMD check --as-cran` on the source tarball, Ubuntu 24.04, R 4.3.3, every package in Suggests installed, with the PDF and HTML
  manuals (3 Dec 2026):
  * "New submission" (expected).
  * "unable to verify current time": the machine the check ran on could not reach a time server.
* `R CMD check --as-cran` (remote incoming checks and the PDF manual left out) on GitHub Actions, on the submitted tarball, 3 Dec
  2026: Ubuntu 24.04 with R 4.6.2 and with R-devel (4.7.0, r91021), Windows Server 2022 with R 4.6.2, and macOS 26 (arm64) with
  R 4.6.2: Status OK on each.

Timings on the Ubuntu machine: examples 50 s, examples with `--run-donttest` 60 s (no single example over 5 s), tests 301 s.

## Notes for the reviewers

* The package is a 'shiny' application and a set of exported calculation functions (`calc_*()`). Every exported function has a help page
  with a runnable example; the slow Monte Carlo examples are wrapped in `\donttest{}` and use a small number of simulations.
* Packages in Suggests are used only as numerical checks in the tests (each test skips when its package is missing) or for vignettes.
* Tests that start a browser (shinytest2 / chromote) are skipped on CRAN.
