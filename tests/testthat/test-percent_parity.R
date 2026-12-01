# Percent fields (docs/ui_teal_plan.md, phase 6): the same defaults, now shown as 5 instead of 0.05, must give the same results.
#
# fixtures/percent_parity.csv holds every number of every calculator's result, design by design, on the default inputs, computed by
# tools/ui-audit/percent_parity.R on the code before any field moved to percent (commit 8fc4281). Here the same table is built from
# the current code and compared. A difference means a percent field reaches a calc_*() function unconverted (or converted twice).
# If a calculator's defaults or results change on purpose later, rebuild the fixture with that tool and say why in NEWS.

test_that("every calculator's default results are unchanged by the percent fields", {
  skip_on_cran()
  skip_if_not_installed("xml2")
  tool <- test_path("..", "..", "tools", "ui-audit", "percent_parity.R")
  skip_if_not(file.exists(tool), "tools/ui-audit is not part of the installed package")
  env <- new.env(parent = environment())
  sys.source(tool, envir = env)
  before <- utils::read.csv(test_path("fixtures", "percent_parity.csv"), stringsAsFactors = FALSE)
  after <- suppressWarnings(env$percent_parity_table())
  key <- function(d) paste(d$module, d$design, d$field, sep = " | ")
  m <- merge(before, after, by = c("module", "design", "field"), all = TRUE, suffixes = c("_before", "_after"))
  differs <- with(m, xor(is.na(value_before), is.na(value_after)) |
                     (!is.na(value_before) & !is.na(value_after) & abs(value_before - value_after) > 1e-9 * pmax(1, abs(value_before))))
  expect_equal(key(m[differs, ]), character(0))
  expect_gt(nrow(after), 2000)
})
