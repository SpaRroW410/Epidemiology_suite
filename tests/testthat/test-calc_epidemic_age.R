# Epidemic model with age groups and a contact matrix (WB-15): R0 from the next-generation matrix, the multi-group final-size
# equations, an independent deSolve::ode() solution, and the one-group model under proportionate mixing.

.age_C <- function() matrix(c(7, 5, 1, 2.3, 8, 1.5, 1.2, 4, 3), 3, byrow = TRUE)
.age_N <- c(25000, 55000, 20000)
.age_g <- c("0-19", "20-59", "60+")

test_that("the page's example gives the recorded final sizes, and the equations equal the simulation", {
  r <- calc_epidemic_age(2, .age_C(), .age_N, .age_g)
  gt <- attr(r, "groups")
  expect_equal(r$final_size_fraction, 0.7753144, tolerance = 1e-6)
  expect_equal(gt$infected_share, c(0.8329033, 0.7932606, 0.6539760), tolerance = 1e-6)
  expect_equal(gt$infected_share_simulated, gt$infected_share, tolerance = 1e-8)
  expect_equal(r$simulated_attack_fraction, r$final_size_fraction, tolerance = 1e-8)
  expect_equal(r$peak_day, 64); expect_equal(round(r$peak_infectious), 14732)
  expect_equal(r$effective_r, 2)
  expect_equal(r$contact_asymmetry, 0.04081633, tolerance = 1e-6)
  expect_equal(sum(gt$share_of_all_infections), 1)
  # the contacts used are reciprocal, and the R0 is the spectral radius of the next-generation matrix
  C <- attr(r, "contacts")
  expect_equal(C * .age_N, t(C * .age_N))
  expect_equal(max(Mod(eigen(attr(r, "ngm"))$values)), 2)
  expect_equal(attr(r, "ngm")[1, 2], r$transmission_rate * 7 * C[1, 2] * .age_N[1] / .age_N[2])
})

test_that("vaccination by group: the recorded effective R and infections averted for the same doses", {
  r1 <- calc_epidemic_age(2, .age_C(), .age_N, .age_g, coverage = c(0, 0, 0.9), vaccine_efficacy = 0.9)
  r2 <- calc_epidemic_age(2, .age_C(), .age_N, .age_g, coverage = c(0.72, 0, 0), vaccine_efficacy = 0.9)
  expect_equal(c(r1$effective_r, r2$effective_r), c(1.889, 1.645), tolerance = 1e-3)
  expect_equal(round(c(r1$infections_averted, r2$infections_averted)), c(14760, 23220))
  expect_equal(attr(r1, "groups")$infected_share[3], 0.099, tolerance = 1e-2)
  # effective R by hand: rows of the next-generation matrix scaled by the share left susceptible
  K <- attr(r1, "ngm")
  expect_equal(r1$effective_r, max(Mod(eigen(diag(1 - c(0, 0, 0.81)) %*% K)$values)))
  # uniform coverage at the threshold stops spread
  cu <- (1 - 1 / 2) / 0.9
  expect_equal(calc_epidemic_age(2, .age_C(), .age_N, .age_g, coverage = rep(cu, 3), vaccine_efficacy = 0.9)$effective_r, 1, tolerance = 1e-12)
})

test_that("with proportionate mixing and equal susceptibility the model equals the one-group SIR / SEIR", {
  Cp <- matrix(rep(10 * .age_N / sum(.age_N), each = 3), 3)
  for (lat in c(0, 3)) {
    rh <- calc_epidemic_age(2.5, Cp, .age_N, latent_period = lat, coverage = rep(0.5, 3), vaccine_efficacy = 0.8)
    r1 <- calc_epidemic_sim(2.5, 7, lat, coverage = 0.5, vaccine_efficacy = 0.8, population = sum(.age_N), initial_infected = 10)
    expect_equal(rh$final_size_fraction, r1$final_size_fraction, tolerance = 1e-8)
    expect_equal(rh$peak_infectious, r1$peak_infectious, tolerance = 1e-8)
    expect_equal(rh$peak_day, r1$peak_day)
    expect_equal(rh$effective_r, r1$effective_r0, tolerance = 1e-12)
    expect_equal(attr(rh, "series")$infectious, attr(r1, "series")$infectious, tolerance = 1e-8)
  }
})

test_that("the final size satisfies its equations, for SIR and SEIR and unequal susceptibility", {
  a <- c(1.5, 1, 0.6)
  for (lat in c(0, 4)) {
    r <- calc_epidemic_age(1.8, .age_C(), .age_N, susceptibility = a, latent_period = lat, coverage = c(0.2, 0.4, 0.6),
                           vaccine_efficacy = 0.85, days = 730)
    gt <- attr(r, "groups"); C <- attr(r, "contacts")
    i0 <- 10 / sum(.age_N); v <- gt$immune_at_start; s0 <- 1 - v - i0; sinf <- 1 - v - gt$infected_share
    expect_equal(sinf, s0 * exp(-r$transmission_rate * 7 * a * as.vector(C %*% (i0 + s0 - sinf))), tolerance = 1e-12)
    expect_equal(gt$infected_share_simulated, gt$infected_share, tolerance = 1e-6)
  }
})

test_that("the simulation equals an independent deSolve::ode() solution, group by group", {
  skip_if_not_installed("deSolve")
  r <- calc_epidemic_age(2, .age_C(), .age_N, .age_g, latent_period = 3, coverage = c(0.3, 0, 0.6), vaccine_efficacy = 0.9)
  C <- attr(r, "contacts"); b <- r$transmission_rate; v <- c(0.27, 0, 0.54)
  fn <- function(t, y, p) {
    s <- y[1:3]; e <- y[4:6]; i <- y[7:9]; lam <- b * as.vector(C %*% i)
    list(c(-lam * s, lam * s - e / 3, e / 3 - i / 7, i / 7))
  }
  i0 <- rep(10 / sum(.age_N), 3)
  o <- deSolve::ode(c(1 - v - i0, rep(0, 3), i0, v), 0:365, fn, NULL, method = "lsoda", rtol = 1e-12, atol = 1e-14)
  sim <- as.matrix(attr(r, "series")[, 2:4])
  expect_lt(max(abs(o[, 8:10] %*% diag(.age_N) - sim)), 1e-4)
  expect_equal(1 - v - o[366, 2:4], attr(r, "groups")$infected_share_simulated, tolerance = 1e-8, ignore_attr = TRUE)
})

test_that("contacts left as given when not made reciprocal; bad input is refused", {
  r <- calc_epidemic_age(2, .age_C(), .age_N, reciprocal = FALSE)
  expect_equal(unname(attr(r, "contacts")), .age_C())
  expect_equal(attr(r, "groups")$infected_share_simulated, attr(r, "groups")$infected_share, tolerance = 1e-6)
  expect_error(calc_epidemic_age(2, matrix(1, 2, 3), c(1, 2)), "square")
  expect_error(calc_epidemic_age(2, .age_C(), c(1, 2)), "size for each")
  expect_error(calc_epidemic_age(2, .age_C(), .age_N, groups = c("a", "a", "b")), "distinct")
  expect_error(calc_epidemic_age(2, .age_C(), .age_N, coverage = c(0, 0, 1.2)), "coverage")
  expect_error(calc_epidemic_age(2, .age_C() * 0, .age_N), "no one can infect")
  expect_error(calc_epidemic_age(2, -.age_C(), .age_N), "0 or more")
  expect_error(calc_epidemic_age(2, .age_C(), .age_N, susceptibility = c(1, 1)), "susceptibility")
})
