## Resubmission

This is a resubmission. Version 1.1.0 did not pass the automatic incoming pre-tests on 4 Dec 2026, with one NOTE on each platform.
In this version (1.1.1):

* "Overall checktime 11 min > 10 min" (r-devel-windows-x86_64): the tests took 411 s there. Tests that take a second or more
  (checks of the app's pages, of its catalog and of the Monte Carlo coverage of intervals) are now skipped on CRAN with
  `skip_on_cran()`; they still run locally and in CI. On our Ubuntu machine the tests now take 77 s instead of about 300 s. The
  cross-checks of the calculation functions against other packages that take under a second still run on CRAN.
* "Possibly misspelled words in DESCRIPTION": "citable" has been reworded. "Haenszel" (the Mantel-Haenszel method, named after its
  authors) and "RIS" (the reference-manager file format) are spelled correctly.

This is still a new submission: version 1.0.0 was released on GitHub and archived on Zenodo only.

## R CMD check results

0 errors | 0 warnings | 1 note

* "New submission", with the two words above in "Possibly misspelled words in DESCRIPTION".

CHECK_RESULTS_FROM_CI

## Notes for the reviewers

* The package is a 'shiny' application and a set of exported calculation functions (`calc_*()`). Every exported function has a help page
  with a runnable example; the slow Monte Carlo examples are wrapped in `\donttest{}` and use a small number of simulations.
* Packages in Suggests are used only as numerical checks in the tests (each test skips when its package is missing) or for vignettes.
* Tests that start a browser (shinytest2 / chromote) are skipped on CRAN.
