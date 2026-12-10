# Infectious-disease teaching models (ROADMAP Track B5, item 20): herd immunity and vaccination, a deterministic
# SIR / SEIR epidemic with vaccination, and R0 from an observed growth rate or final size. These are textbook
# models for teaching and rough planning, not forecasts: homogeneous mixing, a closed population, no births or
# deaths, constant rates (exponentially distributed stage durations), and a vaccine that protects a fixed share
# of those vaccinated before the epidemic starts.
#
# Formulas (Kermack WO, McKendrick AG. A contribution to the mathematical theory of epidemics. Proc R Soc Lond A
# 1927;115:700-721; Anderson RM, May RM. Infectious Diseases of Humans. Oxford University Press; 1991; Hethcote HW.
# The mathematics of infectious diseases. SIAM Rev 2000;42:599-653; Fine P, Eames K, Heymann DL. "Herd immunity": a
# rough guide. Clin Infect Dis 2011;52:911-916; Wallinga J, Lipsitch M. How generation intervals shape the
# relationship between growth rates and reproductive numbers. Proc R Soc B 2007;274:599-604):
#   herd-immunity threshold            HIT = 1 - 1/R0
#   coverage needed with efficacy E    c = HIT / E   (a threshold above 1 cannot be reached by vaccination alone)
#   effective reproduction number      Re = R0 (1 - c E)
#   epidemic equations (fractions)     S' = -b S I, I' = b S I - g I, R' = g I; SEIR adds E' = b S I - s E, I' = s E - g I
#                                      with b = R0 g, g = 1 / infectious period, s = 1 / latent period
#   final size (SIR and SEIR alike)    s_inf = s0 exp(-R0 (1 - s_inf - v)),  v = c E immune at the start
#   peak infectious fraction (SIR)     i0 + s0 - (1 + ln(R0 s0)) / R0   when R0 s0 > 1
#   early growth rate                  SIR: r = g (R0 s0 - 1);  SEIR: (r + s)(r + g) = s g R0 s0, so
#                                      r = (-(s + g) + sqrt((s - g)^2 + 4 s g R0 s0)) / 2
#   R0 from a growth rate r            SIR: R0 = 1 + r / g;  SEIR: R0 = (1 + r / s)(1 + r / g)
#   R0 from a final size z (share of the whole population infected, fully susceptible before)  R0 = -ln(1 - z) / z;
#                                      with an immune share v: R0 = ln(s0 / s_inf) / (s0 - s_inf), s0 = 1 - v, s_inf = 1 - v - z
# The ODEs are stepped with a fixed-step fourth-order Runge-Kutta method in base R (no solver package at run time).
# Verification: the stepped solution equals deSolve::ode() at tight tolerance (oracle only), the closed forms above equal
# the stepped final size and peak, and R0 recovered from the stepped growth rate and final size equals the input R0.

.em_pos <- function(x, label, max = Inf) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || !is.finite(x) || x <= 0 || x > max) stop(sprintf("%s must be a single positive number%s.", label, if (is.finite(max)) sprintf(" (at most %g)", max) else ""))
}
.em_unit <- function(x, label) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 0 || x > 1) stop(sprintf("%s must be a single number between 0 and 1.", label))
}

# Final size fraction s_inf (the share of the population still susceptible at the end): the unique root in (0, s0).
.em_final_susceptible <- function(r0, s0, v) {
  g <- function(s) s - s0 * exp(-r0 * (1 - s - v))
  stats::uniroot(g, c(0, s0), tol = 1e-14, extendInt = "no")$root
}

#' Herd-immunity threshold and the vaccination coverage needed
#' @param r0 Basic reproduction number.
#' @param vaccine_efficacy Share of vaccinated people protected (0-1).
#' @param coverage Optional vaccination coverage (0-1) to evaluate.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `r0`, `vaccine_efficacy`, `herd_immunity_threshold`, `coverage_needed`, `attainable`, `max_reduction_in_r0`, `coverage`, `immune_share`, `effective_r0`, `above_threshold`, `final_attack_rate`, `final_attack_rate_no_vaccination` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_herd_immunity(12, 0.95, 0.9)
#' @export
calc_herd_immunity <- function(r0, vaccine_efficacy = 1, coverage = NULL) {
  .em_pos(r0, "R0", 50)
  .em_pos(vaccine_efficacy, "Vaccine efficacy"); .em_unit(vaccine_efficacy, "Vaccine efficacy")
  hit <- max(0, 1 - 1 / r0)
  needed <- hit / vaccine_efficacy
  out <- list(r0 = r0, vaccine_efficacy = vaccine_efficacy, herd_immunity_threshold = hit,
              coverage_needed = needed, attainable = as.numeric(needed <= 1),
              max_reduction_in_r0 = vaccine_efficacy)
  if (!is.null(coverage)) {
    .em_unit(coverage, "Coverage")
    v <- coverage * vaccine_efficacy
    out$coverage <- coverage; out$immune_share <- v
    out$effective_r0 <- r0 * (1 - v)
    out$above_threshold <- as.numeric(out$effective_r0 < 1)
    # final size when a negligible number of cases is introduced
    seed <- 1e-9
    out$final_attack_rate <- if (out$effective_r0 > 1) 1 - v - .em_final_susceptible(r0, 1 - v - seed, v) else 0
    out$final_attack_rate_no_vaccination <- 1 - .em_final_susceptible(r0, 1 - seed, 0)
  }
  out$inputs <- list(r0 = r0, vaccine_efficacy = vaccine_efficacy, coverage = if (is.null(coverage)) NA else coverage)
  new_ss_result(out)
}

#' Deterministic SIR / SEIR epidemic with vaccination before the start
#' @param r0 Basic reproduction number.
#' @param infectious_period Mean infectious period (days).
#' @param latent_period Mean latent period (days); 0 gives an SIR model.
#' @param coverage,vaccine_efficacy Share vaccinated before the start and the share of those protected.
#' @param population Population size.
#' @param initial_infected Infectious people at day 0.
#' @param days Days to simulate.
#' @param steps_per_day Runge-Kutta steps per day.
#' @return A named list of class `ss_result` (printed by `print()`) with the components `model`, `r0`, `population`, `immune_at_start`, `effective_r0`, `final_size_fraction`, `final_size_cases`, `final_size_fraction_no_vaccination`, `infections_averted`, `peak_infectious`, `peak_infectious_fraction`, `peak_infectious_analytic`, `peak_day`, `simulated_attack_fraction`, `epidemic_over`, `growth_rate`, `doubling_time`, `generation_interval` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_epidemic_sim(2.5, infectious_period = 7, population = 1e+05, initial_infected = 10, 
#'     days = 400)
#' @export
calc_epidemic_sim <- function(r0, infectious_period = 7, latent_period = 0, coverage = 0, vaccine_efficacy = 1,
                              population = 100000, initial_infected = 10, days = 365, steps_per_day = 20) {
  .em_pos(r0, "R0", 50); .em_pos(infectious_period, "The infectious period", 365)
  if (!is.numeric(latent_period) || length(latent_period) != 1 || is.na(latent_period) || latent_period < 0 || latent_period > 365) stop("The latent period must be a single number from 0 to 365 days (0 gives an SIR model).")
  .em_unit(coverage, "Coverage"); .em_pos(vaccine_efficacy, "Vaccine efficacy"); .em_unit(vaccine_efficacy, "Vaccine efficacy")
  .em_pos(population, "The population", 1e10); .em_pos(initial_infected, "The initial number infectious", population)
  .em_pos(days, "The number of days", 1825)
  if (!is.numeric(steps_per_day) || length(steps_per_day) != 1 || is.na(steps_per_day) || steps_per_day < 1 || steps_per_day > 200 || steps_per_day != round(steps_per_day)) stop("Steps per day must be a whole number from 1 to 200.")
  days <- ceiling(days)
  v <- coverage * vaccine_efficacy
  i0 <- initial_infected / population
  s0 <- 1 - v - i0
  if (s0 <= 0) stop("The vaccinated share plus the initially infectious share leaves no one susceptible.")
  seir <- latent_period > 0
  gam <- 1 / infectious_period; sig <- if (seir) 1 / latent_period else NA_real_
  bet <- r0 * gam
  f <- function(y) {
    inf <- bet * y[1] * y[3]
    if (seir) c(-inf, inf - sig * y[2], sig * y[2] - gam * y[3], gam * y[3]) else c(-inf, 0, inf - gam * y[3], gam * y[3])
  }
  h <- 1 / steps_per_day
  y <- c(S = s0, E = 0, I = i0, R = v)
  out <- matrix(NA_real_, days + 1, 4); out[1, ] <- y
  for (d in seq_len(days)) {
    for (k in seq_len(steps_per_day)) {
      k1 <- f(y); k2 <- f(y + h / 2 * k1); k3 <- f(y + h / 2 * k2); k4 <- f(y + h * k3)
      y <- y + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    }
    out[d + 1, ] <- y
  }
  series <- data.frame(day = 0:days, susceptible = out[, 1] * population, exposed = out[, 2] * population,
                       infectious = out[, 3] * population, removed = out[, 4] * population)
  series$cumulative_infected <- (1 - v - out[, 1]) * population
  series$new_infections <- c(NA_real_, -diff(out[, 1])) * population
  peak <- which.max(out[, 3])
  s_inf <- if (r0 * (1 - v) > 0) .em_final_susceptible(r0, s0, v) else s0
  growth <- if (seir) (-(sig + gam) + sqrt((sig - gam)^2 + 4 * sig * gam * r0 * s0)) / 2 else gam * (r0 * s0 - 1)
  peak_analytic <- if (!seir) (if (r0 * s0 > 1) i0 + s0 - (1 + log(r0 * s0)) / r0 else i0) else NA_real_
  base_s <- .em_final_susceptible(r0, 1 - i0, 0)
  fin <- list(
    model = NA_character_, r0 = r0, population = population,
    immune_at_start = v * population, effective_r0 = r0 * (1 - v),
    final_size_fraction = 1 - v - s_inf,
    final_size_cases = (1 - v - s_inf) * population,
    final_size_fraction_no_vaccination = 1 - base_s,
    infections_averted = ((1 - base_s) - (1 - v - s_inf)) * population,
    peak_infectious = out[peak, 3] * population, peak_infectious_fraction = out[peak, 3],
    peak_infectious_analytic = peak_analytic * population,
    peak_day = peak - 1, simulated_attack_fraction = 1 - v - out[days + 1, 1],
    epidemic_over = as.numeric((out[days + 1, 2] + out[days + 1, 3]) * population < 1),
    growth_rate = growth, doubling_time = if (growth > 0) log(2) / growth else NA_real_,
    generation_interval = if (seir) latent_period + infectious_period else infectious_period
  )
  fin$model <- if (seir) "SEIR" else "SIR"
  fin$inputs <- list(r0 = r0, infectious_period = infectious_period, latent_period = latent_period, coverage = coverage,
                     vaccine_efficacy = vaccine_efficacy, population = population, initial_infected = initial_infected,
                     days = days, steps_per_day = steps_per_day)
  res <- new_ss_result(fin)
  attr(res, "series") <- series
  res
}

#' R0 from an observed growth rate or a final attack fraction
#' @param method "growth" (needs growth_rate or doubling_time, and the infectious / latent periods) or "final_size".
#' @param growth_rate Exponential growth rate per day.
#' @param doubling_time Days to double (alternative to growth_rate).
#' @param infectious_period,latent_period Mean periods in days (latent 0 gives the SIR form).
#' @param final_attack Share of the whole population infected over the whole epidemic.
#' @param immune_share Share immune before the epidemic (final-size method).
#' @return A named list of class `ss_result` (printed by `print()`) with the components `method`, `growth_rate`, `doubling_time`, `r0`, `model` and `inputs`, the arguments the result was calculated from.
#' @examples
#' calc_r0_estimate("growth", growth_rate = (2.2 * (1 - 1e-06) - 1)/8, infectious_period = 8)
#' @export
calc_r0_estimate <- function(method = c("growth", "final_size"), growth_rate = NULL, doubling_time = NULL,
                             infectious_period = 7, latent_period = 0, final_attack = NULL, immune_share = 0) {
  method <- match.arg(method)
  if (method == "growth") {
    if (is.null(growth_rate) == is.null(doubling_time)) stop("Give either a growth rate or a doubling time, not both.")
    r <- if (!is.null(growth_rate)) growth_rate else { .em_pos(doubling_time, "The doubling time"); log(2) / doubling_time }
    if (!is.numeric(r) || length(r) != 1 || is.na(r) || !is.finite(r)) stop("The growth rate must be a single number.")
    .em_pos(infectious_period, "The infectious period", 365)
    if (!is.numeric(latent_period) || length(latent_period) != 1 || is.na(latent_period) || latent_period < 0) stop("The latent period must be 0 or more days.")
    gam <- 1 / infectious_period
    r0 <- if (latent_period > 0) (1 + r * latent_period) * (1 + r / gam) else 1 + r / gam
    if (r0 < 0) stop("The growth rate is too negative for these periods (R0 would be negative).")
    out <- list(method = "growth", growth_rate = r, doubling_time = if (r > 0) log(2) / r else NA_real_, r0 = r0,
                model = if (latent_period > 0) "SEIR" else "SIR")
    out$inputs <- list(method = "growth", growth_rate = r, infectious_period = infectious_period, latent_period = latent_period)
  } else {
    .em_unit(immune_share, "The immune share")
    if (immune_share >= 1) stop("The immune share must be below 1.")
    z <- final_attack
    if (!is.numeric(z) || length(z) != 1 || is.na(z) || z <= 0 || z >= 1 - immune_share) stop("The final attack fraction must be above 0 and below the susceptible share at the start (1 - immune share).")
    s0 <- 1 - immune_share
    r0 <- log(s0 / (s0 - z)) / z
    out <- list(method = "final_size", final_attack = z, immune_share = immune_share, r0 = r0,
                herd_immunity_threshold = max(0, 1 - 1 / r0))
    out$inputs <- list(method = "final_size", final_attack = z, immune_share = immune_share)
  }
  new_ss_result(out)
}

# Endemic SIR(S) model with births and deaths, waning immunity and routine vaccination at birth (WB-05). Fractions of a
# population of constant size; mu = 1 / life expectancy (births = deaths), omega = 1 / duration of immunity (0 = lifelong),
# p E = the share of newborns made immune (coverage times efficacy); vaccine-derived and natural immunity wane alike.
#   S' = mu (1 - p E) - b S I - mu S + omega R,  I' = b S I - (g + mu) I,  R' = g I + mu p E - (mu + omega) R
#   R0 = b / (g + mu) (Anderson & May 1991; Hethcote 2000)
#   disease-free state: R_0 = mu p E / (mu + omega), S_0 = 1 - R_0; the infection persists if R0 S_0 > 1
#   endemic equilibrium: S* = 1 / R0, I* = (mu + omega) (1 - 1/R0 - p E mu / (mu + omega)) / (g + mu + omega)
#   critical share of newborns to make immune: p E > (1 - 1/R0) (mu + omega) / mu (lifelong immunity: 1 - 1/R0)
#   damped oscillation towards the equilibrium: eigenvalues of the Jacobian of (S, I) there, period 2 pi / |Im|;
#   Anderson & May's approximation 2 pi sqrt(A D), A the mean age at infection, D = 1 / (g + mu)
#   mean age at infection of the unvaccinated: 1 / (force of infection + mu) (exponential lifetimes; first infection)
.em_endemic_rates <- function(r0, infectious_period, life_expectancy, immunity_duration) {
  mu <- 1 / (life_expectancy * 365.25); om <- if (is.infinite(immunity_duration)) 0 else 1 / (immunity_duration * 365.25)
  gam <- 1 / infectious_period
  list(mu = mu, omega = om, gamma = gam, beta = r0 * (gam + mu))
}

#' Endemic infection with births, deaths, waning immunity and vaccination at birth (SIR / SIRS)
#'
#' The long-run (endemic) state of an infection in a population with births and deaths, optionally with immunity that
#' wanes (SIRS), and with routine vaccination of newborns: the equilibrium shares susceptible, infectious and immune, the
#' yearly number of infections, the mean age at infection, the share of newborns that must be made immune to eliminate
#' the infection, and the period of the damped epidemic cycles on the way to equilibrium. A deterministic simulation
#' (fourth-order Runge-Kutta in base R) starts at the endemic equilibrium without vaccination and introduces the newborn
#' vaccination at time 0, showing the post-vaccination "honeymoon" and the damped cycles towards the new equilibrium (with
#' R0 <= 1, from the infection-free state with `initial_infected`). Formulas in the source header.
#'
#' @param r0 Basic reproduction number, R0 = b / (g + mu).
#' @param infectious_period Mean infectious period (days).
#' @param life_expectancy Mean life expectancy (years); births balance deaths.
#' @param immunity_duration Mean duration of immunity (years); `Inf` for lifelong immunity (SIR).
#' @param coverage,vaccine_efficacy Share of newborns vaccinated, and the share of those made immune.
#' @param population Population size (for counts).
#' @param initial_infected Used only when R0 <= 1 (no pre-vaccination equilibrium): infectious people introduced at time 0.
#' @param years Years to simulate (up to 200).
#' @return A named list of class `ss_result` with `endemic` (1 if the infection persists), `effective_r0` (R0 times the
#'   susceptible share without infection), `critical_immune_share`, `critical_coverage`, `susceptible_share`,
#'   `infectious_share`, `immune_share`, `infectious_people`, `infections_per_year`, `force_of_infection_per_year`,
#'   `mean_age_at_infection`, `cycle_period_years`, `cycle_period_years_approx`, `damping_time_years`,
#'   `simulated_infectious_share_end`, `fade_out` (1 if the simulated number infectious falls below one person: a real
#'   population would probably lose the infection there) and `inputs`; the series is the attribute `series` (weekly).
#' @examples
#' calc_endemic_model(r0 = 15, infectious_period = 8, life_expectancy = 70, coverage = 0.7, years = 60)
#' @export
calc_endemic_model <- function(r0, infectious_period = 7, life_expectancy = 70, immunity_duration = Inf, coverage = 0,
                               vaccine_efficacy = 1, population = 1e6, initial_infected = 10, years = 50) {
  .em_pos(r0, "R0", 50); .em_pos(infectious_period, "The infectious period", 365)
  .em_pos(life_expectancy, "The life expectancy", 150)
  if (!is.numeric(immunity_duration) || length(immunity_duration) != 1 || is.na(immunity_duration) || immunity_duration <= 0)
    stop("The duration of immunity must be a single positive number of years (Inf for lifelong).")
  .em_unit(coverage, "Coverage"); .em_pos(vaccine_efficacy, "Vaccine efficacy"); .em_unit(vaccine_efficacy, "Vaccine efficacy")
  .em_pos(population, "The population", 1e10); .em_pos(initial_infected, "The initial number infectious", population)
  .em_pos(years, "The number of years", 200)
  if (infectious_period / 365.25 >= life_expectancy / 10) stop("The infectious period must be much shorter than the life expectancy.")
  rt <- .em_endemic_rates(r0, infectious_period, life_expectancy, immunity_duration)
  mu <- rt$mu; om <- rt$omega; gam <- rt$gamma; bet <- rt$beta
  pe <- coverage * vaccine_efficacy
  r_free <- mu * pe / (mu + om); s_free <- 1 - r_free
  endemic <- r0 * s_free > 1
  crit_immune <- (1 - 1 / r0) * (mu + om) / mu
  if (endemic) {
    s_eq <- 1 / r0
    i_eq <- (mu + om) * (1 - 1 / r0 - pe * mu / (mu + om)) / (gam + mu + om)
    r_eq <- 1 - s_eq - i_eq
    foi <- bet * i_eq
    J <- matrix(c(-foi - mu - om, foi, -bet * s_eq - om, 0), 2, 2)
    ev <- eigen(J, only.values = TRUE)$values
    period <- if (any(abs(Im(ev)) > 0)) 2 * pi / max(abs(Im(ev))) / 365.25 else NA_real_
    damping <- 1 / abs(max(Re(ev))) / 365.25
    age <- 1 / (foi + mu) / 365.25
    approx_period <- 2 * pi * sqrt(age * 365.25 * (1 / (gam + mu))) / 365.25
  } else {
    s_eq <- s_free; i_eq <- 0; r_eq <- r_free; foi <- 0
    period <- approx_period <- damping <- age <- NA_real_
  }
  # simulation from the endemic equilibrium without vaccination (vaccination of newborns starts at time 0), RK4 with a
  # quarter-day step, weekly output
  f <- function(y) {
    inf <- bet * y[1] * y[2]
    c(mu * (1 - pe) - inf - mu * y[1] + om * y[3], inf - (gam + mu) * y[2], gam * y[2] + mu * pe - (mu + om) * y[3])
  }
  if (r0 > 1) {
    i_pre <- (mu + om) * (1 - 1 / r0) / (gam + mu + om)
    y <- c(1 / r0, i_pre, 1 - 1 / r0 - i_pre)
  } else {
    i0 <- initial_infected / population
    y <- c(s_free - i0, i0, r_free)
  }
  h <- 0.25; steps_week <- 28L; weeks <- ceiling(years * 365.25 / 7)
  out <- matrix(NA_real_, weeks + 1, 3); out[1, ] <- y
  for (w in seq_len(weeks)) {
    for (k in seq_len(steps_week)) {
      k1 <- f(y); k2 <- f(y + h / 2 * k1); k3 <- f(y + h / 2 * k2); k4 <- f(y + h * k3)
      y <- y + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    }
    out[w + 1, ] <- y
  }
  series <- data.frame(year = (0:weeks) * 7 / 365.25, susceptible = out[, 1] * population, infectious = out[, 2] * population,
                       immune = out[, 3] * population)
  res <- new_ss_result(list(
    endemic = as.numeric(endemic), r0 = r0, effective_r0 = r0 * s_free,
    critical_immune_share = crit_immune, critical_coverage = crit_immune / vaccine_efficacy,
    susceptible_share = s_eq, infectious_share = i_eq, immune_share = r_eq,
    infectious_people = i_eq * population, infections_per_year = bet * s_eq * i_eq * population * 365.25,
    force_of_infection_per_year = foi * 365.25, mean_age_at_infection = age,
    cycle_period_years = period, cycle_period_years_approx = approx_period, damping_time_years = damping,
    simulated_infectious_share_end = out[weeks + 1, 2],
    fade_out = as.numeric(endemic && min(out[, 2]) * population < 1),
    inputs = list(r0 = r0, infectious_period = infectious_period, life_expectancy = life_expectancy,
                  immunity_duration = immunity_duration, coverage = coverage, vaccine_efficacy = vaccine_efficacy,
                  population = population, initial_infected = initial_infected, years = years)
  ))
  attr(res, "series") <- series
  res
}
