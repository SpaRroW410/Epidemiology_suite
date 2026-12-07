# Functions that fix their own seed (Monte Carlo power, quadrature in clinfun::gsdesign.*) must leave the caller's random-number
# stream as they found it: .local_seed() puts it back when the function exits.

test_that(".local_seed() seeds like set.seed() inside the function and restores the caller's stream on exit", {
  f <- function() { epidemiologysuite:::.local_seed(42); stats::runif(2) }
  set.seed(42); ref <- stats::runif(2)
  set.seed(99); x1 <- stats::runif(3)
  set.seed(99); inside <- f(); x2 <- stats::runif(3)
  expect_identical(inside, ref)                                # the same draws as set.seed(42)
  expect_identical(x1, x2)                                     # the caller's stream neither reset nor consumed
  # no stream before the call: none after it
  rm(list = ".Random.seed", envir = globalenv()); invisible(f())
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  set.seed(NULL)
})

test_that("calc_*() functions with a fixed internal seed leave the caller's stream untouched", {
  calls <- list(
    function() calc_group_sequential_normal(delta = 0.5, sd = 1, n_looks = 3),
    function() calc_group_sequential_binary(pC = 0.3, pE = 0.45, n_looks = 2),
    function() calc_multiplicity_dunnett(d = 0.5, k = 3)
  )
  for (call in calls) {
    set.seed(123); x1 <- stats::runif(3)
    set.seed(123); r1 <- call(); x2 <- stats::runif(3)
    expect_identical(x1, x2)
    set.seed(7); r2 <- call()
    expect_identical(r1$value, r2$value)                       # and the result does not depend on the caller's seed
  }
})
