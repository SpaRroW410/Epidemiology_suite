# Each design below once gave a sample size that did not mean what its page said (reported 25 Dec 2026): a group's size called the
# total, one SD asked for and another used, a margin of the wrong sign, a one-sided alpha not mentioned, an unadjusted effect size.
# The trials a user would run after following the page are simulated here with the sizes given; the power must be the one asked for.

sim_power <- function(p_value, reps = 2000) mean(replicate(reps, p_value()) < 0.05)
near_80 <- function(power) { expect_gt(power, 0.77); expect_lt(power, 0.86) }

test_that("Wilcoxon rank-sum: the sizes are per group", {
  r <- calc_wilcoxon_rank_sum(k = 1, p1 = 0.7, p2 = 0.557, p3 = 0.557)
  expect_equal(r$n_total, r$n_group1 + r$n_group2)
  expect_null(r$n)
  expect_null(r$notes)
  r2 <- calc_wilcoxon_rank_sum(k = 2, p1 = 0.7, p2 = 0.557, p3 = 0.557)
  expect_equal(r2$n_group1, 2 * r2$n_group2)
  expect_match(calc_wilcoxon_rank_sum(k = 1, p1 = 0.7, p2 = 0.8, p3 = 0.8)$notes, "must lie between")
  skip_on_cran()
  set.seed(101); shift <- sqrt(2) * qnorm(0.7)
  near_80(sim_power(function() wilcox.test(rnorm(r$n_group1), rnorm(r$n_group2, shift))$p.value))
})

test_that("Wilcoxon signed-rank: impossible probabilities are pointed out", {
  expect_equal(calc_wilcoxon_signed_rank(p2 = 0.3, p3 = 0.4, p4 = 0.05)$n, 383)
  expect_match(calc_wilcoxon_signed_rank(p2 = 0.3, p3 = 0.4, p4 = 0.05)$notes, "p3 cannot be larger")
  r <- calc_wilcoxon_signed_rank(p2 = 0.332, p3 = 0.230, p4 = 0.071)
  expect_null(r$notes)
  skip_on_cran()
  set.seed(102)
  near_80(sim_power(function() wilcox.test(rnorm(r$n, 0.3))$p.value))
})

test_that("crossover: the SD is the one the user says it is", {
  d <- calc_crossover_2x2(0.2, 0.4)
  w <- calc_crossover_2x2(0.2, 0.4, sd_type = "within")
  expect_equal(d$n_per_sequence, 16)
  expect_equal(w$n_per_sequence, 32)
  expect_equal(w$n_per_sequence, calc_crossover_2x2(0.2, 0.4 * sqrt(2))$n_per_sequence)
  skip_on_cran()
  set.seed(103); m <- w$n_per_sequence
  near_80(sim_power(function() {
    dif <- 0.2 + rnorm(2 * m, 0, 0.4) - rnorm(2 * m, 0, 0.4)   # two measurements per subject, each with the within-subject SD
    s <- rep(c(1, -1), each = m)                                # period effect, removed by averaging over the sequences
    t.test((dif + 0.1 * s)[s == 1], -(dif + 0.1 * s)[s == -1], var.equal = TRUE)$p.value
  }))
})

test_that("non-inferiority by a ratio: a margin of the wrong sign is pointed out", {
  ok <- calc_noninferiority_or(pt = 0.4, pc = 0.25, margin = -0.2)
  expect_equal(ok$n_control, 74)
  expect_equal(ok$test, "non-inferiority")
  expect_null(ok$notes)
  bad <- calc_noninferiority_or(pt = 0.4, pc = 0.25, margin = 0.2)
  expect_equal(bad$n_control, 242)
  expect_match(bad$notes, "not a non-inferiority sample size.*must be negative")
  # a bad outcome: positive margin, expected odds ratio below it
  expect_null(calc_noninferiority_or(pt = 0.10, pc = 0.10, margin = 0.4)$notes)
  expect_match(calc_noninferiority_or(pt = 0.10, pc = 0.20, margin = -0.2)$notes, "must be positive")
  expect_null(calc_noninferiority_hr(hr = 1, margin = 0.26)$notes)
  expect_match(calc_noninferiority_hr(hr = 2, margin = 0.5)$notes, "hazard ratio \\(2.00\\) lies beyond the margin \\(1.65\\)")
  skip_on_cran()
  set.seed(104); n <- ok$n_control
  near_80(mean(replicate(4000, {
    a <- rbinom(1, n, 0.4); b <- rbinom(1, n, 0.25)
    (log(a / (n - a)) - log(b / (n - b)) + 0.2) / sqrt(1 / a + 1 / (n - a) + 1 / b + 1 / (n - b)) > qnorm(0.95)
  })))
})

test_that("Cochran-Armitage trend: two-sided unless asked", {
  p <- c(0.10, 0.15, 0.20, 0.30)
  two <- calc_cochran_armitage_trend(p, 1:4, rep(1, 4))
  one <- calc_cochran_armitage_trend(p, 1:4, rep(1, 4), alternative = "one.sided")
  expect_equal(c(two$n_group1, one$n_group1), c(57, 45))
  expect_equal(calc_cochran_armitage_trend(p, 1:4, rep(1, 4), alpha = 0.025, alternative = "one.sided")$n_group1, two$n_group1)
  expect_equal(calc_cochran_armitage_trend(1 - p, 1:4, rep(1, 4), delta = 1)$n_group1, calc_cochran_armitage_trend(p, 1:4, rep(1, 4), delta = 1)$n_group1)
  expect_error(calc_cochran_armitage_trend(p, 1:4, rep(1, 4), delta = -1), "0 or more")
  skip_on_cran()
  set.seed(105)
  near_80(sim_power(function() suppressWarnings(prop.trend.test(rbinom(4, two$n_group1, p), rep(two$n_group1, 4)))$p.value, 4000))
})

test_that("repeated measures: the usual f with a correlation gives the size needed", {
  expect_equal(calc_rm_anova(ng = 1, nm = 3, f = 0.25, type = "within", rho = 0.5)$n, 28)
  expect_equal(calc_rm_anova(ng = 1, nm = 3, f = 0.25, type = "within")$n, 156)   # f taken as already adjusted, as in WebPower
  expect_equal(calc_rm_anova(ng = 2, nm = 3, f = 0.25, type = "interaction", rho = 0.5)$n, 28)
  b <- calc_rm_anova(ng = 3, nm = 4, f = 0.25, nscor = 0.7, type = "between", rho = 0.5)
  expect_equal(b$n, 100)
  expect_equal(b$f_adjusted, 0.25 * sqrt(4 / 2.5))
  # the between-subjects test is a one-way ANOVA of the subjects' means
  expect_equal(b$n, ceiling(3 * pwr::pwr.anova.test(k = 3, f = b$f_adjusted, sig.level = 0.05, power = 0.8)$n), tolerance = 0.011)
  expect_error(calc_rm_anova(ng = 1, nm = 3, f = 0.25, type = "within", rho = 1), "\\[0, 1\\)")
  expect_equal(calc_rm_anova(ng = 1, nm = 3, f = 3, type = "within", rho = 0.5)$n, 3)   # a very large effect: the smallest size, no error
  fr <- calc_friedman(k = 4, f = 0.25, rho = 0.5)
  expect_equal(c(fr$n_rm_anova, fr$n), c(24, 32))
  skip_on_cran()
  set.seed(106); one_group <- function(n, k) {   # variance 1, correlation 0.5, SD of the k means 0.25
    mu <- scale(seq_len(k))[, 1] * sqrt(k / (k - 1)) * 0.25
    sqrt(0.5) * rnorm(n) + matrix(rnorm(n * k, 0, sqrt(0.5)), n) + rep(mu, each = n)
  }
  near_80(sim_power(function() {
    y <- one_group(28, 3); g <- mean(y); ssb <- 28 * sum((colMeans(y) - g)^2)
    sse <- sum((y - outer(rowMeans(y), colMeans(y), "+") + g)^2)
    pf((ssb / 2) / (sse / 54), 2, 54, lower.tail = FALSE)
  }))
  near_80(sim_power(function() friedman.test(one_group(fr$n, 4))$p.value))
})

test_that("Jonckheere-Terpstra: the size depends on the number of groups and reaches the power", {
  skip_on_cran()
  jt_p <- function(y, g) {   # J with its null variance (no ties in the outcome)
    k <- max(g); n <- tabulate(g); N <- sum(n); J <- 0
    for (i in 1:(k - 1)) for (j in (i + 1):k) J <- J + sum(outer(y[g == j], y[g == i], ">"))
    2 * pnorm(-abs(J - (N^2 - sum(n^2)) / 4) / sqrt((N^2 * (2 * N + 3) - sum(n^2 * (2 * n + 3))) / 72))
  }
  set.seed(109)
  for (k in c(2, 4)) {
    r <- calc_jonckheere_terpstra(d = 0.4, k = k); g <- rep(seq_len(k), each = r$n_per_group)
    near_80(sim_power(function() jt_p(rnorm(length(g), 0.4 * g), g)))
  }
})

test_that("N-of-1 program: the SD of the difference between the treatments, simulated as the page words it", {
  skip_on_cran()
  r <- calc_nof1_program(9.6, 4.8, 1.6, 18, 4, effect_scale = "difference")
  expect_equal(r$n_per_arm, calc_nof1_program(4.8, 4.8, 1.6, 18, 4)$n_per_arm)
  expect_equal(calc_nof1_program(9.6, 4.8, 1.6, 18, 4, mean_effect = 2, effect_scale = "difference")$delta,
               calc_nof1_program(4.8, 4.8, 1.6, 18, 4, mean_effect = 1)$delta)
  set.seed(110); n <- r$n_per_arm
  power <- mean(replicate(3000, {
    a <- rnorm(2 * n, 0, 4.8); d <- rnorm(2 * n, 0, 9.6)                      # outcome on A = a - d / 2, on B = a + d / 2
    seen <- d + rnorm(2 * n, 0, 1.6 * sqrt(1 / 2 + 1 / 2))                     # 2 periods on each treatment
    nof1 <- rep(c(TRUE, FALSE), each = n); on_b <- ifelse(nof1, seen > 0, runif(2 * n) < 0.5)
    y <- a + ifelse(on_b, d / 2, -d / 2) + rnorm(2 * n, 0, 1.6 / sqrt(14))
    (mean(y[nof1]) - mean(y[!nof1])) / sqrt(var(y[nof1]) / n + var(y[!nof1]) / n) > qnorm(0.95)
  }))
  expect_gt(power, 0.77); expect_lt(power, 0.83)
})

test_that("unmatched case-control: the power holds with several controls per case", {
  skip_on_cran()
  set.seed(111)
  for (a in list(c(0.15, 2.2, 3), c(0.1, 0.3, 4), c(0.05, 4, 2))) {
    r <- calc_case_control_unmatched(p0 = a[1], OR = a[2], ratio = a[3]); n <- r$n_case; m <- r$n_control
    x <- rbinom(20000, n, r$p1); y <- rbinom(20000, m, a[1]); p <- (x + y) / (n + m)
    power <- mean(abs(x / n - y / m) / sqrt(p * (1 - p) * (1 / n + 1 / m)) > qnorm(0.975), na.rm = TRUE)
    expect_gt(power, 0.78); expect_lt(power, 0.84)
  }
})

test_that("planned contrast, case-cohort and stratified log-rank: two-sided unless asked", {
  mu <- c(0.05, 0.12, 0.14, 0.16); ci <- c(-6, 1, 2, 3)
  r <- calc_means_planned_contrast(mu, 0.22, ci, rep(0.25, 4))
  expect_equal(r$n_total, 226)
  expect_equal(calc_means_planned_contrast(mu, 0.22, ci, rep(0.25, 4), alpha = 0.025, alternative = "one.sided")$n_total, 226)
  expect_equal(calc_case_control_case_cohort(15792, 0.03, 0.25, 1.45)$subcohort_n, 800)
  expect_equal(calc_case_control_case_cohort(15792, 0.03, 0.25, 1.45, alpha = 0.025, alternative = "one.sided")$subcohort_n, 800)
  st <- function(...) calc_survival_stratified(0.9, 1.25, c(0.5, 0.5), c(0.5, 0.5), 1 / 1.91, c(2.303, 1.139), ...)$n_total
  expect_equal(st(), 179)
  expect_equal(st(alpha = 0.025, alternative = "one.sided"), 179)
  expect_error(calc_survival_stratified(0.9, 0.5, c(0.5, 0.5), c(0.5, 0.5), 0.5, c(1, 1)), "at least 1")
  skip_on_cran()
  set.seed(107); n <- r$n_per_group[1]; g <- gl(4, n)
  near_80(sim_power(function() {
    m <- colMeans(y <- matrix(rnorm(4 * n, rep(mu, each = n), 0.22), n)); s <- sqrt(sum(sweep(y, 2, m)^2) / (4 * n - 4))
    2 * pt(-abs(sum(ci * m) / (s * sqrt(sum(ci^2) / n))), 4 * n - 4)
  }))
})

test_that("the pages say what the numbers are", {
  html <- function(ui) as.character(htmltools::renderTags(ui)$html)
  expect_match(html(mod_crossover_ui("crossover")), "of each subject&#39;s difference|of each subject's difference")
  expect_match(html(mod_rm_anova_ui("rm_anova")), "Correlation between two measurements of the same subject")
  expect_match(html(mod_nonparametric_ui("nonparametric")), "Correlation between two measurements of the same subject")
  expect_match(html(mod_noninferiority_ui("noninferiority")), "negative when a higher percentage is good")
  for (ui in list(mod_chisq_ui("chisq"), mod_means_ui("means"), mod_case_control_ui("case_control"), mod_logrank_ui("logrank"))) {
    expect_match(html(ui), "One-sided \\(an effect in the expected direction only\\)")
  }
})
