psa <- evppi_psa_example()
inp <- psa[1:4]
nb <- psa[5:6]

test_that("EVPI from the draws is the mean of the maxima minus the maximum of the means", {
  r <- calc_evppi_psa(inp, nb, parameters = "log_or")
  m <- as.matrix(nb)
  expect_equal(r$evpi, mean(pmax(m[, 1], m[, 2])) - max(colMeans(m)))
  expect_equal(r$evpi, 764.7293, tolerance = 1e-6)
  expect_identical(r$best_option, "new_drug")
  expect_equal(r$prob_best_optimal, mean(m[, 2] > m[, 1]))
  expect_equal(r$n_draws, 5000L)
  expect_s3_class(r, "ss_result")
})

test_that("Sorting into blocks equals voi::evppi(method = 'so') (recorded and live)", {
  # voi 1.0.3, 10 Dec 2026, these draws, n.blocks = 50: 74.7648, 677.1466, 275.871, 129.226
  r <- calc_evppi_psa(inp, nb, method = "so")
  tb <- attr(r, "evppi")
  expect_equal(r$inputs$n_blocks, 50)
  expect_equal(tb$evppi, c(74.7648, 677.1466, 275.871, 129.226), tolerance = 1e-6)
  skip_if_not_installed("voi")
  live <- vapply(names(inp), function(p) voi::evppi(as.matrix(nb), inp, p, method = "so", n.blocks = 50)$evppi, 0)
  expect_equal(tb$evppi, unname(live), tolerance = 1e-10)
  expect_equal(r$evpi, voi::evpi(as.matrix(nb)), tolerance = 1e-10)
})

test_that("Regression EVPPI agrees with voi's GAM regression (recorded)", {
  # voi 1.0.3 (mgcv GAM), these draws: 43.717, 674.724, 261.959, 114.027; p0+log_or 681.235; log_or+qaly 742.125; all four 764.979
  r <- calc_evppi_psa(inp, nb, parameters = list("p0", "log_or", "qaly", "cost", c("p0", "log_or"), c("log_or", "qaly"), names(inp)))
  tb <- attr(r, "evppi")
  expect_equal(tb$evppi[2:7], c(674.724, 261.959, 114.027, 681.235, 742.125, 764.979), tolerance = 0.005)
  expect_equal(tb$evppi[1], 43.717, tolerance = 0.03)
  expect_identical(tb$parameters[5], "p0 + log_or")
  expect_equal(tb$share_of_evpi, tb$evppi / r$evpi)
  # learning more never loses value (up to Monte Carlo error)
  expect_gte(tb$evppi[5], tb$evppi[2] - 1)
  expect_gte(tb$evppi[7], tb$evppi[6] - 1)
})

test_that("Regression EVPPI is close to the exact linear-normal values", {
  set.seed(11)
  n <- 20000
  S <- matrix(c(0.04^2, 0.3 * 0.04 * 800, 0.3 * 0.04 * 800, 800^2), 2)
  z <- matrix(rnorm(2 * n), n) %*% chol(S)
  x <- data.frame(effect = 0.05 + z[, 1], cost = 1500 + z[, 2])
  r <- calc_evppi_psa(x, cbind(old = 0, new = 30000 * x$effect - x$cost), parameters = list("effect", "cost", c("effect", "cost")))
  ex <- calc_evppi_normal(0.05, 0.04, 1500, 800, 0.3, 30000)
  tb <- attr(r, "evppi")
  expect_equal(tb$evppi[1], ex$evppi_effect, tolerance = 0.06)
  expect_equal(tb$evppi[2], ex$evppi_cost, tolerance = 0.08)
  expect_equal(tb$evppi[3], r$evpi, tolerance = 0.01)
  expect_equal(r$evpi, ex$evpi, tolerance = 0.06)
})

test_that("Three options, population scaling, and a parameter that does not matter", {
  m <- as.matrix(nb)
  nb3 <- cbind(m, half = rowMeans(m) + 300 * (inp$qaly - 0.6))
  r <- calc_evppi_psa(inp, nb3, parameters = c("log_or", "qaly"), population = 1000)
  expect_equal(r$n_options, 3L)
  tb <- attr(r, "evppi")
  # voi 1.0.3 (GAM): 674.72 and 261.96
  expect_equal(tb$evppi, c(674.72, 261.96), tolerance = 0.005)
  expect_equal(tb$evppi_population, tb$evppi * 1000)
  expect_equal(r$evpi_population, r$evpi * 1000)
  set.seed(3)
  noise <- cbind(inp, junk = rnorm(5000))
  expect_lt(attr(calc_evppi_psa(noise, nb, parameters = "junk"), "evppi")$evppi, 5)
})

test_that("Bad input is refused with a plain message", {
  expect_error(calc_evppi_psa(inp, nb[1]), "2 to 10 options")
  expect_error(calc_evppi_psa(inp[1:100, ], nb[1:100, ]), "at least 200")
  expect_error(calc_evppi_psa(inp[-1, ], nb), "one row of parameter values")
  expect_error(calc_evppi_psa(inp, nb, parameters = "nope"), "Unknown parameter")
  expect_error(calc_evppi_psa(inp, nb, parameters = list(c("p0", "qaly")), method = "so"), "one parameter at a time")
  expect_error(calc_evppi_psa(inp, nb, method = "so", n_blocks = 7), "divide")
  expect_error(calc_evppi_psa(cbind(inp, k = rep(1:2, 2500)), nb, parameters = "k"), "fewer than 5")
  bad <- nb; bad[1, 1] <- NA
  expect_error(calc_evppi_psa(inp, bad), "must all be numbers")
})

test_that("Pasted draws and groups are parsed", {
  txt <- paste(c("a\tb\tA\tB", apply(format(as.matrix(psa[1:300, c(1, 2, 5, 6)]), digits = 10), 1, paste, collapse = "\t")), collapse = "\n")
  d <- .evpi_parse_psa(txt)
  expect_equal(dim(d), c(300L, 4L))
  expect_equal(d$A, psa$usual_care[1:300], tolerance = 1e-8)
  expect_equal(.evpi_parse_psa("x, y, z\n1, 2, 3\n4, 5, 6")$z, c(3, 6))
  expect_error(.evpi_parse_psa("x, y, z\n1, 2"), "needs 3 values")
  expect_error(.evpi_parse_psa("x, y, z\n1, 2, a"), "must be a number")
  expect_error(.evpi_parse_psa(""), "Paste the draws")
  expect_equal(.evpi_parse_groups("p0 + log_or; log_or+qaly"), list(c("p0", "log_or"), c("log_or", "qaly")))
  expect_equal(.evpi_parse_groups("  "), list())
})
