## Resubmission

This is a resubmission. Version 1.1.0 did not pass the automatic incoming pre-tests on 4 Dec 2026, with one NOTE on each platform.
In this version (1.1.1):

* "Overall checktime 11 min > 10 min" (r-devel-windows-x86_64): the tests took 411 s there. Tests that take a second or more
  (checks of the app's pages, of its catalog and of the Monte Carlo coverage of intervals) are now skipped on CRAN with
  `skip_on_cran()`; they still run locally and in CI. On our Ubuntu machine the tests now take 77 s instead of about 300 s. The
  cross-checks of the calculation functions against other packages that take under a second still run on CRAN.
* "Possibly misspelled words in DESCRIPTION": "citable" has been reworded. "Haenszel" (the Mantel-Haenszel method, named after its
  authors) and "RIS" (the reference-manager file format) are spelled correctly.

Also in this version:

* A test cross-checked against 'presize' asserted that `presize::prec_pos_lr()` ignores `conf.level`; presize 0.3.14 (released on
  4 Dec 2026, after the 1.1.0 pre-tests) fixed that, so the test would have failed. It now passes with either version.
* The functions that fix their own seed for reproducible simulations no longer change the user's random-number stream (it is
  restored on exit), and the three exported functions that had no example now have one.
* The Description field now cites the main methods with their DOIs: Lachin (1981), Schoenfeld (1983), Buderer (1996) and Riley et
  al. (2020). "Lachin", "Schoenfeld" and "Buderer" are the authors' surnames.
* The app's study design guide reads a pasted study title or abstract better: it looks first for the design the text states,
  recognises a prognostic factor study, and says when a text describes a guideline or statement rather than a study. No
  calculator's result changes.

This is still a new submission: version 1.0.0 was released on GitHub and archived on Zenodo only.

## R CMD check results

0 errors | 0 warnings | 1 note

* "New submission", with "Haenszel", "RIS", "Lachin", "Schoenfeld" and "Buderer" in "Possibly misspelled words in DESCRIPTION"
  (method and format names and authors' surnames, see above).

`R CMD check --as-cran` on a tarball of this version on GitHub Actions, 7 Dec 2026, with `NOT_CRAN=false` as on CRAN (remote
incoming checks and the PDF manual left out; the presize 0.3.14 now on CRAN installed): Ubuntu 24.04 with R 4.6.2 and with R-devel
(4.7.0, r91033), Windows Server 2022 with R 4.6.2, and macOS 26 (arm64) with R 4.6.2: Status OK on each. On Windows the tests took
130 s (61 s to 98 s on the others), the examples with `--run-donttest` 56 s, and the timed steps of the check about 5.5 minutes
together (3.5 to 4.5 minutes on the others).

## Notes for the reviewers

* The package is a 'shiny' application and a set of exported calculation functions (`calc_*()`). Every exported function has a help page
  with a runnable example; the slow Monte Carlo examples are wrapped in `\donttest{}` and use a small number of simulations.
* Packages in Suggests are used only as numerical checks in the tests (each test skips when its package is missing) or for vignettes.
* Tests that start a browser (shinytest2 / chromote) are skipped on CRAN.
