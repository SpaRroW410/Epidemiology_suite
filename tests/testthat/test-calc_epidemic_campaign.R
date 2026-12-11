# WB-11: a vaccination campaign during an SIR / SEIR epidemic.

test_that("without doses the campaign model is calc_epidemic_sim(), SIR and SEIR", {
  for (lat in c(0, 4)) {
    z <- calc_epidemic_campaign(2.5, 7, lat, 1e5, 10, doses_per_day = 0, days = 365)
    s <- calc_epidemic_sim(2.5, 7, lat, population = 1e5, initial_infected = 10, days = 365)
    expect_equal(z$final_size_cases, attr(s, "series")$cumulative_infected[366], tolerance = 1e-10)
    expect_equal(z$peak_infectious, s$peak_infectious, tolerance = 1e-10); expect_equal(z$peak_day, s$peak_day)
    expect_equal(z$final_size_cases_no_campaign, z$final_size_cases); expect_equal(z$infections_averted, 0)
    expect_true(is.na(z$campaign_start_day))
  }
})

test_that("the campaign equals an independent deSolve::ode() solution (piecewise, lsoda)", {
  skip_if_not_installed("deSolve")
  ode_campaign <- function(r0, Ti, Tl, N, I0, D, start, cap, ve, days) {
    g <- 1 / Ti; b <- r0 * g; sg <- if (Tl > 0) 1 / Tl else NA
    fn <- function(t, y, p) with(as.list(y), {
      nu <- if (p$on) D / (S + E + R) else 0; lam <- b * (I + Iv) / N
      if (Tl > 0) { dE <- lam * S - sg * E - nu * E; dI <- sg * E - g * I; dEv <- lam * Sv - sg * Ev + nu * E; dIv <- sg * Ev - g * Iv }
      else { dE <- 0; dI <- lam * S - g * I; dEv <- 0; dIv <- lam * Sv - g * Iv }
      list(c(-lam * S - nu * S, dE, dI, g * I - nu * R, -lam * Sv + (1 - ve) * nu * S, dEv, dIv, g * Iv + nu * R, ve * nu * S, if (p$on) D else 0))
    })
    y <- c(S = N - I0, E = 0, I = I0, R = 0, Sv = 0, Ev = 0, Iv = 0, Rv = 0, V = 0, doses = 0)
    seg <- function(y, t0, t1, on) deSolve::ode(y, c(t0, t1), fn, list(on = on), method = "lsoda", rtol = 1e-11, atol = 1e-8)[2, -1]
    y <- seg(seg(seg(y, 0, start, FALSE), start, start + cap / D, TRUE), start + cap / D, days, FALSE)
    c(sum(y[c("E", "I", "R", "Ev", "Iv", "Rv")]), y[["V"]])
  }
  for (cfg in list(list(2.5, 7, 0, 1000, 30, 0.6, 0.9), list(1.8, 5, 3, 500, 10, 0.4, 0.7), list(3, 10, 5, 3000, 45, 0.8, 0.95))) {
    r <- calc_epidemic_campaign(cfg[[1]], cfg[[2]], cfg[[3]], 1e5, 10, doses_per_day = cfg[[4]], start_day = cfg[[5]],
                                max_coverage = cfg[[6]], vaccine_efficacy = cfg[[7]], days = 365)
    o <- ode_campaign(cfg[[1]], cfg[[2]], cfg[[3]], 1e5, 10, cfg[[4]], cfg[[5]], cfg[[6]] * 1e5, cfg[[7]], 365)
    expect_equal(r$final_size_cases, o[1], tolerance = 1e-8); expect_equal(r$protected, o[2], tolerance = 1e-8)
    expect_equal(r$doses_given, cfg[[6]] * 1e5, tolerance = 1e-10); expect_equal(r$campaign_end_day, cfg[[5]] + cfg[[6]] * 1e5 / cfg[[4]])
  }
})

test_that("recorded values, and the limits that pin the model down", {
  r <- calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, doses_per_day = 1500, start_day = 20, max_coverage = 0.7, vaccine_efficacy = 0.9, days = 300)
  expect_equal(r$infections_averted, 78096.06, tolerance = 1e-6); expect_equal(r$doses_wasted, 1972.028, tolerance = 1e-5)
  # an instant campaign before any spread is vaccination before the start
  q <- calc_epidemic_campaign(2.5, 7, 0, 1e5, 1, doses_per_day = 1e7, start_day = 0, max_coverage = 0.4, vaccine_efficacy = 0.9, days = 600)
  p <- calc_epidemic_sim(2.5, 7, coverage = 0.4, vaccine_efficacy = 0.9, population = 1e5, initial_infected = 1, days = 600)
  expect_equal(q$final_size_cases, attr(p, "series")$cumulative_infected[601], tolerance = 1e-4)
  # a useless vaccine changes nothing; earlier starts avert more
  v0 <- calc_epidemic_campaign(2.5, 7, 0, 1e5, 10, doses_per_day = 1000, vaccine_efficacy = 0)
  expect_equal(v0$final_size_cases, v0$final_size_cases_no_campaign, tolerance = 1e-10); expect_equal(v0$protected, 0)
  av <- vapply(c(0, 20, 40, 60), function(d) calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, 1500, start_day = d, max_coverage = 0.7, days = 300)$infections_averted, 1)
  expect_true(all(diff(av) < 0))
  # every person is accounted for, and the doses go only to people who are not ill
  s <- attr(r, "series"); expect_true(all(s$doses_given <= 0.7 * 1e5 + 1e-6))
  expect_lte(r$doses_wasted, r$doses_given); expect_gte(r$doses_wasted, 0)
})

test_that("a reactive campaign starts the given delay after the trigger is reached", {
  r <- calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, doses_per_day = 1500, trigger_cases = 200, delay = 10, max_coverage = 0.7, days = 300)
  s0 <- calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, doses_per_day = 0, days = 300)
  ci <- attr(s0, "series")$cumulative_infected
  trig_day <- min(which(ci >= 200)) - 1
  expect_gte(r$campaign_start_day, trig_day - 1 + 10); expect_lte(r$campaign_start_day, trig_day + 10)
  never <- calc_epidemic_campaign(0.8, 7, 0, 1e5, 10, doses_per_day = 1000, trigger_cases = 5000, delay = 5)
  expect_true(is.na(never$campaign_start_day)); expect_equal(never$doses_given, 0)
  expect_error(calc_epidemic_campaign(2, doses_per_day = -1), "Doses per day")
  expect_error(calc_epidemic_campaign(2, max_coverage = 1.5), "maximum coverage")
})

test_that("a delay from dose to protection (WB-18) equals deSolve::ode(), and a short delay approaches none", {
  r <- calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, doses_per_day = 1000, start_day = 30, max_coverage = 0.6, vaccine_efficacy = 0.9,
                              protection_delay = 14, delay_stages = 2)
  expect_equal(r$final_size_cases, 55898.22297, tolerance = 1e-9)
  skip_if_not_installed("deSolve")
  N <- 1e5; bet <- 2.5 / 7; rt <- 2 / 14
  fn <- function(t, y, p) {
    nu <- if (p > 0) p / (y[1] + y[2] + y[4]) else 0
    inf <- bet * (y[3] + y[7]) / N; P <- y[10:11]
    list(c(-inf * y[1] - nu * y[1], inf * y[1] - y[2] / 3 - nu * y[2], y[2] / 3 - y[3] / 7, y[3] / 7 - nu * y[4],
           -inf * y[5] + 0.1 * rt * P[2], inf * (y[5] + sum(P)) - y[6] / 3 + nu * y[2], y[6] / 3 - y[7] / 7, y[7] / 7 + nu * y[4],
           0.9 * rt * P[2], c(nu * y[1], rt * P[1]) - rt * P - inf * P))
  }
  o1 <- deSolve::ode(c(N - 10, 0, 10, rep(0, 8)), 0:30, fn, 0, rtol = 1e-11, atol = 1e-9)
  o2 <- deSolve::ode(o1[31, -1], 30:90, fn, 1000, rtol = 1e-11, atol = 1e-9)    # 60,000 doses at 1,000 a day: days 30 to 90
  o3 <- deSolve::ode(o2[61, -1], 90:365, fn, 0, rtol = 1e-11, atol = 1e-9)
  yf <- o3[276, -1]
  expect_equal(r$final_size_cases, sum(yf[c(2, 3, 4, 6, 7, 8)]), tolerance = 1e-9)
  expect_equal(r$protected, yf[[9]], tolerance = 1e-8)
  # the longer (and the less variable) the delay, the fewer infections averted; half a day is close to none
  base <- calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, 1500, start_day = 20, max_coverage = 0.7, days = 300)
  av <- vapply(list(c(0.5, 1), c(7, 1), c(14, 1), c(14, 10)), function(d) calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, 1500, start_day = 20,
                 max_coverage = 0.7, days = 300, protection_delay = d[1], delay_stages = d[2])$infections_averted, 1)
  expect_equal(round(av[3:4]), c(63432, 62058))
  expect_true(all(diff(c(base$infections_averted, av)) < 0))
  expect_lt(abs(av[1] - base$infections_averted) / base$infections_averted, 0.01)
  # a nearly fixed 14-day delay costs about what a 14-day later start costs
  late <- calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, 1500, start_day = 34, max_coverage = 0.7, days = 300)$infections_averted
  expect_lt(abs(av[4] - late) / late, 0.01)
  expect_equal(base$infected_before_protection, 0); expect_gt(calc_epidemic_campaign(2.5, 7, 3, 1e5, 10, 1500, start_day = 20,
    max_coverage = 0.7, days = 300, protection_delay = 14, delay_stages = 10)$infected_before_protection, 6000)
  expect_error(calc_epidemic_campaign(2, protection_delay = -1), "delay from dose")
  expect_error(calc_epidemic_campaign(2, protection_delay = 1, delay_stages = 5), "half a day per stage")
  expect_error(calc_epidemic_campaign(2, protection_delay = 14, delay_stages = 2.5), "stages")
})
