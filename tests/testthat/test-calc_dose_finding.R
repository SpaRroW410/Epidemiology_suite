odds_curve <- function(j, K = 5, t = 0.25, R = 1.8) { o <- t / (1 - t) * R^(seq_len(K) - j); o / (1 + o) }

test_that("CRM size: Cheung 2013's example, entries of the paper's Table 5 and dfcrm::getn()", {
  r <- calc_dose_finding_n(0.25, 5, 1.8, 0.6)
  expect_equal(r$n, 32); expect_equal(r$benchmark_n, 24)
  expect_equal(c(r$tox_below, r$tox_above), c(0.16, 0.38), tolerance = 0.03)
  expect_null(r$notes)
  n <- function(t, K, R, a) calc_dose_finding_n(t, K, R, a)$n
  expect_equal(c(n(0.10, 4, 1.6, 0.5), n(0.10, 5, 1.6, 0.5), n(0.15, 8, 2, 0.6), n(0.20, 6, 1.8, 0.5), n(0.30, 4, 2, 0.5), n(0.30, 7, 1.6, 0.6)),
               c(39, 51, 45, 22, 9, 56))
  expect_match(calc_dose_finding_n(0.10, 5, 1.6, 0.5)$notes, "more than 40 patients")
  expect_match(calc_dose_finding_n(0.35, 3, 3, 0.6)$notes, "target outside 10% to 30%, or fewer than 4")
  expect_error(calc_dose_finding_n(0.25, 5, 1.8, 0.2), "20%, the chance of picking")
  expect_error(calc_dose_finding_n(0.25, 5, 1, 0.6), "odds_ratio"); expect_error(calc_dose_finding_n(0.25, 2, 1.8, 0.6), "n_doses")
})

test_that("CRM model: skeleton and dose decisions equal dfcrm's (values recorded from dfcrm 0.2-2.1)", {
  rec <- read.csv(test_path("fixtures", "dfcrm_decisions.csv"), stringsAsFactors = FALSE)
  nums <- function(x) as.numeric(strsplit(x, " ")[[1]])
  for (i in seq_len(nrow(rec))) {
    x <- rec[i, ]
    sk <- .crm_skeleton(x$target, x$K, x$nu, x$halfwidth)
    expect_equal(sk, nums(x$skeleton), tolerance = 1e-7)
    d <- .crm_decide(.crm_model(sk, x$target), t(nums(x$n)), t(nums(x$y)))
    expect_equal(d$beta, x$beta, tolerance = 2e-4)
    expect_equal(d$dose, x$mtd)
  }
})

test_that("CRM simulation: the paper's Table 6, and the safety rule", {
  t6 <- rbind(c(.77, .22, .01, 0, 0), c(.24, .56, .20, .01, 0), c(.03, .26, .52, .19, .01), c(0, .03, .27, .52, .18), c(0, 0, .04, .31, .65))
  m <- t(vapply(1:5, function(j) calc_dose_finding_crm(odds_curve(j), 0.25, 32, 1, start = 3, n_sims = 6000)$doses$selected, numeric(5)))
  expect_lt(max(abs(m - t6)), 0.03)
  expect_equal(mean(diag(m)), 0.604, tolerance = 0.03)
  p <- c(0.05, 0.12, 0.25, 0.40, 0.55)
  a <- calc_dose_finding_crm(p, 0.25, 30, 3, n_sims = 4000)
  expect_equal(a, calc_dose_finding_crm(p, 0.25, 30, 3, n_sims = 4000))             # same seed, same result
  expect_equal(sum(a$doses$patients), 30); expect_equal(sum(a$doses$selected), 1); expect_equal(a$mtd, 3L)
  expect_equal(a$doses$dlts, a$doses$patients * p, tolerance = 0.06)
  expect_equal(a$p_correct, 0.62, tolerance = 0.05)                                   # dfcrm::crmsim(): 0.601 (1,200 trials)
  expect_gte(a$doses$patients[1], 3); expect_gte(a$doses$patients[2], 2.5)
  free <- calc_dose_finding_crm(p, 0.25, 30, 3, restrict = FALSE, n_sims = 4000)      # may skip the second dose
  expect_lt(free$doses$patients[2], a$doses$patients[2])
  old <- { set.seed(5); calc_dose_finding_crm(p, n_sims = 100); stats::runif(1) }
  set.seed(5); expect_equal(stats::runif(1), old)                                      # the user's random numbers are left alone
  expect_match(calc_dose_finding_crm(c(0.5, 0.6), 0.25, 12, n_sims = 100)$notes, "lowest dose is well above")
  expect_match(calc_dose_finding_3plus3(c(0.02, 0.05), 0.25)$notes, "highest dose is well below")
  expect_error(calc_dose_finding_crm(p, n = 31, cohort = 3), "multiple"); expect_error(calc_dose_finding_crm(rev(p)), "must not fall")
  expect_error(calc_dose_finding_crm(p, start = 6), "start"); expect_error(calc_dose_finding_crm(p, halfwidth = 0.3), "halfwidth")
})

test_that("3+3: exact probabilities against a simulation written separately, and by hand for two doses", {
  p <- c(0.05, 0.12, 0.25, 0.40, 0.55)
  a <- calc_dose_finding_3plus3(p)
  expect_equal(a$expected_n, 16.00093, tolerance = 1e-6); expect_equal(a$p_correct, 0.3449, tolerance = 1e-3)
  expect_equal(a$p_none + sum(a$doses$selected), 1); expect_equal(a$n_max, 30)
  trial <- function(p, confirm) {
    K <- length(p); n <- y <- numeric(K); j <- 1
    repeat {
      x <- rbinom(1, 3, p[j]); n[j] <- 3; y[j] <- x; ok <- x == 0
      if (x == 1) { z <- rbinom(1, 3, p[j]); n[j] <- 6; y[j] <- 1 + z; ok <- z == 0 }
      if (!ok) { m <- j - 1; break }
      if (j == K) { m <- K; break }
      j <- j + 1
    }
    if (confirm) while (m > 0 && n[m] == 3) { n[m] <- 6; y[m] <- y[m] + rbinom(1, 3, p[m]); if (y[m] <= 1) break; m <- m - 1 }
    c(m, sum(n))
  }
  set.seed(11)
  for (confirm in c(TRUE, FALSE)) for (q in list(p, c(0.3, 0.4, 0.5))) {
    s <- replicate(8000, trial(q, confirm)); r <- calc_dose_finding_3plus3(q, confirm = confirm)
    expect_lt(max(abs(c(r$p_none, r$doses$selected) - tabulate(s[1, ] + 1, length(q) + 1) / 8000)), 0.025)
    expect_equal(r$expected_n, mean(s[2, ]), tolerance = 0.02)
    expect_lte(abs(r$n_90 - quantile(s[2, ], 0.9, type = 1)), 3)
  }
  # without the requirement: never cleared dose 1 = 1 - P(go up), the chance of going up of Chiuzan et al. 2015
  up <- function(p) (1 - p)^3 + 3 * p * (1 - p)^5
  b <- calc_dose_finding_3plus3(c(0.2, 0.3), confirm = FALSE)
  expect_equal(c(b$p_none, b$doses$selected), c(1 - up(0.2), up(0.2) * (1 - up(0.3)), up(0.2) * up(0.3)))
  expect_equal(b$doses$patients[1], 3 + 3 * 3 * 0.2 * 0.8^2)
})

test_that("the page: each design gives its result, percentages are asked for, and the curve only where there is a size", {
  shiny::testServer(mod_dose_finding_server, args = list(id = "d"), {
    session$setInputs(design = "n", target = 25, n_doses = 5, odds_ratio = 1.8, accuracy = 60)
    expect_equal(result()$value$n, 32)
    session$setInputs(design = "crm", p_tox = "5, 12, 25, 40, 55", n = 30, cohort = 3, start = 1, prior_mtd = 3, restrict = TRUE, n_sims = 500, seed = 1)
    expect_true(result()$ok); html <- output$result$html
    expect_match(html, "3 (right dose)", fixed = TRUE); expect_match(html, "The 3+3 design would choose the right dose in 34.5%", fixed = TRUE)
    session$setInputs(n = 31); expect_match(result()$message, "multiple")
    session$setInputs(n = 200, cohort = 1, n_sims = 20000)
    expect_match(result()$message, "at most 1,500 simulated trials")                     # would hold the page for a long time
    session$setInputs(n = 30, cohort = 3, n_sims = 500, p_tox = "45, 55, 60", prior_mtd = 2)
    expect_match(output$result$html, "Chooses the dose nearest the target", fixed = TRUE)
    expect_match(output$result$html, "lowest dose is well above the target", fixed = TRUE)
    session$setInputs(p_tox = "5, 12, 25, 40, 55")
    session$setInputs(design = "three", confirm = TRUE)
    expect_equal(result()$value$expected_n, 16.00093, tolerance = 1e-6)
    session$setInputs(p_tox = "0.05, 0.12, 0.25"); expect_match(result()$message, "Enter percentages, for example 5, 12, 25")
    session$setInputs(p_tox = "5, x"); expect_match(result()$message, "numbers separated by commas")
  })
})

test_that("the protocol sentence reports the chance of the right dose, in the app and by ss_methods()", {
  p <- c(0.05, 0.12, 0.25, 0.40, 0.55)
  expect_match(ss_methods(calc_dose_finding_3plus3(p)), "gives expected_n = 16.0009[0-9]*, n_90 = 21, n_max = 30, p_correct = 0.34")
  expect_match(ss_methods(calc_dose_finding_crm(p, n = 30, cohort = 3, n_sims = 200)), "gives p_correct = ")
  expect_match(ss_methods(calc_dose_finding_n()), "gives n = 32 (assuming", fixed = TRUE)
})
