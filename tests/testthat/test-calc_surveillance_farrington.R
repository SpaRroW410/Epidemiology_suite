# WB-10: the Farrington seasonal-baseline algorithm (surveillance::algo.farrington() in base R).

.farr_default <- function() as.numeric(strsplit(.surv_farrington_counts, " ")[[1]])

test_that("the default series gives the recorded limits and signals (equal to surveillance::algo.farrington() 1.27.0)", {
  y <- .farr_default()
  r <- calc_surveillance_farrington(y); s <- attr(r, "series")
  expect_equal(r$n_checked, 27); expect_equal(r$first_checked, 264); expect_equal(s$time[s$signal], 286:289)
  expect_equal(s$upper[c(1, 10, 23:27)], c(7.18573330519, 11.33427826020, 14.13662762570, 16.97073647799, 16.48027767903,
                                           12.74053376308, 15.41455425805), tolerance = 1e-10)
  expect_equal(s$expected[c(23, 24)], c(7.92610220423, 9.67083345609), tolerance = 1e-10)
  expect_equal(s$trend_used[c(1, 10, 23:27)], c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE))
  expect_equal(r$last_signal, 0); expect_equal(r$n_signals, 4)
})

test_that("limits, trend decisions and alarms equal surveillance::algo.farrington() on several series", {
  skip_if_not_installed("surveillance")
  cmp <- function(y, freq = 52, b = 5, w = 3, alpha = 0.05, trend = TRUE, reweight = TRUE) {
    r <- calc_surveillance_farrington(y, freq = freq, b = b, w = w, alpha = alpha, trend = trend, reweight = reweight); s <- attr(r, "series")
    dp <- suppressWarnings(surveillance::create.disProg(week = seq_along(y), observed = y, state = 0 * y, freq = freq))
    f <- suppressWarnings(surveillance::algo.farrington(dp, control = list(range = s$time, b = b, w = w, alpha = alpha, trend = trend, reweight = reweight)))
    enough <- f$upperbound[, 1] != 0
    expect_equal(s$upper[enough], f$upperbound[enough, 1], tolerance = 1e-9)
    expect_equal(as.numeric(s$signal), f$alarm[, 1])
    expect_equal(as.numeric(s$trend_used), f$trend[, 1])
  }
  cmp(.farr_default())
  cmp(.farr_default(), b = 3, w = 2, alpha = 0.01)
  cmp(.farr_default(), trend = FALSE, reweight = FALSE)
  set.seed(2); wk <- 1:(52 * 8); y <- rpois(length(wk), exp(1.5 + 0.004 * wk + 0.8 * sin(2 * pi * wk / 52))); y[400:404] <- y[400:404] + c(6, 10, 14, 9, 5)
  cmp(y)
  set.seed(5); m <- 1:(12 * 9); cmp(rnbinom(length(m), mu = exp(2.5 + 0.5 * cos(2 * pi * m / 12)), size = 3), freq = 12, b = 4, w = 1)
  e <- new.env(); utils::data("salmonella.agona", package = "surveillance", envir = e); cmp(e$salmonella.agona$observed)
})

test_that("without trend and reweighting the limit is the quasi-Poisson prediction limit on the 2/3-power scale, by hand", {
  y <- .farr_default(); k <- 280
  r <- calc_surveillance_farrington(y, n_check = 11, trend = FALSE, reweight = FALSE); s <- attr(r, "series")
  wt <- unlist(lapply(5:1, function(i) (k - 52 * i - 3):(k - 52 * i + 3))); ref <- y[wt]
  fit <- glm(ref ~ 1, family = quasipoisson())
  phi <- max(1, sum(residuals(fit, type = "pearson")^2) / fit$df.residual)
  mu0 <- mean(ref); se <- sqrt(phi * mu0 / length(ref))          # se of the fitted mean of an intercept-only Poisson model
  U <- (mu0^(2 / 3) + qnorm(0.975) * sqrt(4 / 9 * mu0^(1 / 3) * (phi + se^2 / mu0)))^(3 / 2)
  expect_equal(s$expected[s$time == k], mu0, tolerance = 1e-6); expect_equal(s$upper[s$time == k], U, tolerance = 1e-6)   # glm.fit stops at its convergence tolerance
})

test_that("a signal needs 5 cases in the last 4 weeks, and an all-zero baseline is handled", {
  y <- rep(c(0, 0, 0, 1), length.out = 52 * 5 + 10); y[length(y)] <- 3
  r <- calc_surveillance_farrington(y, n_check = 1)
  expect_equal(r$last_signal, 0)                                    # 3 + 0 + 0 + 0 < 5 cases
  z <- c(rep(0, 52 * 5 + 6), 2, 1, 1, 3)
  rz <- calc_surveillance_farrington(z, n_check = 1)
  expect_equal(rz$last_expected, 0); expect_equal(rz$last_signal, 1)
})

test_that("Farrington checks its inputs", {
  expect_error(calc_surveillance_farrington(1:100), "at least 264")
  expect_error(calc_surveillance_farrington(c(1.5, rep(1, 300))), "whole numbers")
  expect_error(calc_surveillance_farrington(rep(1, 300), freq = 7), "frequency")
  expect_error(calc_surveillance_farrington(rep(1, 300), alpha = 0.7), "alpha")
  expect_error(calc_surveillance_farrington(rep(1, 300), w = 20), "too wide")
})

test_that("the improved method gives the recorded limits and equals surveillance::farringtonFlexible() (Noufaily 2013 settings)", {
  y <- .farr_default()
  r <- calc_surveillance_farrington(y, method = "improved"); s <- attr(r, "series")
  expect_equal(s$time[s$signal], 286:288); expect_equal(s$upper[23:25], c(16, 16, 15))
  expect_equal(s$expected[23:25], c(10.319149, 10.393676, 9.662618), tolerance = 1e-6)
  # the seasonal blocks: 10 levels, the windows at level 10, each year's remaining 45 weeks cut into 9 blocks of 5
  bl <- .farr_blocks(280, 52, 5, 3, 10)
  expect_equal(sum(bl == 10, na.rm = TRUE), 5 * 7 + 4); expect_equal(as.integer(table(bl[bl < 10])), rep(25L, 9))
  skip_if_not_installed("surveillance")
  cmp <- function(y, freq = 52, b = 5, w = 3, alpha = 0.05, np = 10, past = 26, trend = TRUE, reweight = TRUE) {
    r <- calc_surveillance_farrington(y, freq = freq, b = b, w = w, alpha = alpha, method = "improved", n_periods = np,
                                      past_excluded = past, trend = trend, reweight = reweight); s <- attr(r, "series")
    f <- suppressWarnings(surveillance::farringtonFlexible(surveillance::sts(observed = y, frequency = freq), control = list(
      range = s$time, b = b, w = w, alpha = alpha, noPeriods = np, pastWeeksNotIncluded = past, weightsThreshold = 2.58,
      pThresholdTrend = 1, thresholdMethod = "nbPlugin", trend = trend, reweight = reweight, glmWarnings = FALSE)))
    ub <- as.numeric(surveillance::upperbound(f)); ok <- !is.na(ub)
    expect_equal(s$upper[ok], ub[ok]); expect_equal(s$expected[ok], f@control$expected[ok, 1], tolerance = 1e-10)
    expect_equal(s$signal, surveillance::alarms(f)[, 1] %in% TRUE)
    expect_equal(s$trend_used, f@control$trend[, 1] == 1)
  }
  cmp(.farr_default())
  set.seed(2); wk <- 1:(52 * 8); y <- rpois(length(wk), exp(1.5 + 0.004 * wk + 0.8 * sin(2 * pi * wk / 52))); y[400:404] <- y[400:404] + c(6, 10, 14, 9, 5)
  cmp(y); cmp(y, b = 3, np = 5, past = 13, alpha = 0.01); cmp(y, trend = FALSE, reweight = FALSE)
  set.seed(5); m <- 1:(12 * 9); cmp(rnbinom(length(m), mu = exp(2.5 + 0.5 * cos(2 * pi * m / 12)), size = 3), freq = 12, b = 4, w = 1, np = 4, past = 6)
  e <- new.env(); utils::data("salmonella.agona", package = "surveillance", envir = e); cmp(e$salmonella.agona$observed)
})
