# WB-05: endemic SIR / SIRS with births, deaths, waning immunity and vaccination at birth.

test_that("lifelong immunity: the textbook equilibrium and critical coverage", {
  r <- calc_endemic_model(15, 8, 70, coverage = 0.7, years = 1)
  mu <- 1 / (70 * 365.25); g <- 1 / 8
  expect_equal(r$susceptible_share, 1 / 15)
  expect_equal(r$infectious_share, mu * (1 - 1 / 15 - 0.7) / (g + mu))
  expect_equal(r$critical_immune_share, 1 - 1 / 15)
  expect_equal(r$critical_coverage, (1 - 1 / 15) / 1)
  expect_equal(calc_endemic_model(15, 8, 70, coverage = 0.96, vaccine_efficacy = 0.95, years = 1)$critical_coverage,
               (1 - 1 / 15) / 0.95)
  # the equilibrium is a fixed point of the equations; infections per year = deaths of the never-infected avoided
  bet <- 15 * (g + mu)
  expect_equal(bet * r$susceptible_share * r$infectious_share, (g + mu) * r$infectious_share)
  expect_equal(r$infections_per_year, 1e6 * 365.25 * mu * (1 - 0.7 - 1 / 15), tolerance = 1e-12)
  expect_equal(r$mean_age_at_infection, 1 / (r$force_of_infection_per_year / 365.25 + mu) / 365.25)
})

test_that("waning immunity: the equilibrium is a fixed point, the threshold moves, and elimination switches at it", {
  r <- calc_endemic_model(6, 10, 60, immunity_duration = 5, coverage = 0.5, years = 1)
  mu <- 1 / (60 * 365.25); om <- 1 / (5 * 365.25); g <- 1 / 10; bet <- 6 * (g + mu); pe <- 0.5
  S <- r$susceptible_share; I <- r$infectious_share; R <- r$immune_share
  expect_equal(S + I + R, 1)
  expect_equal(mu * (1 - pe) - bet * S * I - mu * S + om * R, 0, tolerance = 1e-15)
  expect_equal(g * I + mu * pe - (mu + om) * R, 0, tolerance = 1e-15)
  expect_equal(r$critical_immune_share, (1 - 1 / 6) * (mu + om) / mu)
  expect_gt(r$critical_immune_share, 1)                      # waning vaccine immunity: newborn vaccination cannot eliminate
  # lifelong immunity: just above / below the critical coverage
  expect_equal(calc_endemic_model(4, 7, 70, coverage = 0.76, years = 1)$endemic, 0)
  expect_equal(calc_endemic_model(4, 7, 70, coverage = 0.74, years = 1)$endemic, 1)
  expect_equal(calc_endemic_model(4, 7, 70, coverage = 0.76, years = 1)$infectious_share, 0)
})

test_that("the Runge-Kutta solution equals deSolve, approaches the equilibrium, and cycles with the Jacobian's period", {
  skip_if_not_installed("deSolve")
  r <- calc_endemic_model(8, 7, 50, immunity_duration = 10, coverage = 0.3, years = 40)
  rt <- .em_endemic_rates(8, 7, 50, 10); pe <- 0.3
  ode_f <- function(t, y, p) {
    inf <- rt$beta * y[1] * y[2]
    list(c(rt$mu * (1 - pe) - inf - rt$mu * y[1] + rt$omega * y[3], inf - (rt$gamma + rt$mu) * y[2],
           rt$gamma * y[2] + rt$mu * pe - (rt$mu + rt$omega) * y[3]))
  }
  # the simulation starts at the equilibrium without vaccination
  i_pre <- (rt$mu + rt$omega) * (1 - 1 / 8) / (rt$gamma + rt$mu + rt$omega)
  s <- attr(r, "series")
  expect_equal(s$infectious[1] / 1e6, i_pre)
  expect_equal(s$susceptible[1] / 1e6, 1 / 8)
  times <- s$year * 365.25
  sol <- deSolve::ode(c(1 / 8, i_pre, 1 - 1 / 8 - i_pre), times, ode_f, NULL, rtol = 1e-11, atol = 1e-16)
  idx <- seq(1, nrow(s), by = 50)
  # a quarter-day step: within 1e-4 of the largest value over 40 years of cycles
  expect_lt(max(abs(s$infectious / 1e6 - sol[, 3])) / max(sol[, 3]), 1e-4)
  expect_lt(max(abs(s$susceptible / 1e6 - sol[, 2])), 1e-4)
  # a long run settles at the closed-form equilibrium
  long <- calc_endemic_model(8, 7, 50, immunity_duration = 10, coverage = 0.3, years = 200)
  expect_equal(long$simulated_infectious_share_end, long$infectious_share, tolerance = 1e-4)
  # started next to the equilibrium, the oscillation's period is the Jacobian's
  i_eq <- long$infectious_share; s_eq <- long$susceptible_share
  # (over 10 years: the oscillation damps with a time constant of about 2 years)
  sol2 <- deSolve::ode(c(s_eq * 1.0001, i_eq, 1 - s_eq * 1.0001 - i_eq), seq(0, 10 * 365.25, by = 0.25), ode_f, NULL,
                       rtol = 1e-13, atol = 1e-22)
  ii <- sol2[, 3]
  peaks <- which(diff(sign(diff(ii))) == -2) + 1
  expect_equal(mean(diff(sol2[peaks, 1])) / 365.25, long$cycle_period_years, tolerance = 0.002)
})

test_that("Anderson and May's approximation is close; a post-vaccination fade-out is flagged", {
  r <- calc_endemic_model(15, 8, 70, years = 30)
  expect_equal(r$cycle_period_years_approx, r$cycle_period_years, tolerance = 0.1)
  expect_equal(r$fade_out, 0)                                    # no vaccination: it stays at its equilibrium
  expect_equal(attr(r, "series")$infectious[nrow(attr(r, "series"))], r$infectious_people, tolerance = 1e-6)
  expect_equal(calc_endemic_model(12, 8, 70, coverage = 0.9, vaccine_efficacy = 0.95, years = 80)$fade_out, 1)  # honeymoon
  expect_equal(calc_endemic_model(12, 8, 70, coverage = 0.6, years = 80)$fade_out, 0)
  expect_true(is.na(calc_endemic_model(4, 7, 70, coverage = 0.9, years = 1)$cycle_period_years))
})

test_that("calc_endemic_model rejects bad inputs", {
  expect_error(calc_endemic_model(0, 7), "R0")
  expect_error(calc_endemic_model(5, 7, immunity_duration = 0), "immunity")
  expect_error(calc_endemic_model(5, 300, life_expectancy = 5), "much shorter")
  expect_error(calc_endemic_model(5, 7, years = 500), "years")
})
