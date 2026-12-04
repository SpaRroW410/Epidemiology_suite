# Monte Carlo tests (seconds to minutes each) are skipped by default so the
# everyday run stays fast; CI runs them weekly. Run them locally with
#   S2R_SLOW_TESTS=true Rscript -e 'testthat::test_dir("tests/testthat")'
skip_if_not_slow <- function() {
  if (!identical(tolower(Sys.getenv("S2R_SLOW_TESTS")), "true")) {
    testthat::skip("slow Monte Carlo test (set S2R_SLOW_TESTS=true to run)")
  }
}

# Tests that take a second or more are skipped on CRAN with skip_on_cran() as
# their first line (marked "over 1 s; see helper-slow.R"): the whole suite took
# about 7 minutes on CRAN's Windows machine, over its 10-minute limit for the
# full check. They still run locally and in CI, where NOT_CRAN is "true". The
# calculators' cross-checks against other packages mostly take under a second
# and still run on CRAN.
