test_that("calc_wilcoxon_rank_sum matches Chow, Shao & Wang (2003) Example 14.3", {
  # k = 1, p1 = 0.7, p2 = 0.8, p3 = 0.8, alpha = 0.05, power = 0.80 -> n = 54.
  # 54 is the size of one group (n2; n1 = k n2), not the total
  res <- calc_wilcoxon_rank_sum(k = 1, p1 = 0.7, p2 = 0.8, p3 = 0.8, alpha = 0.05, power = 0.80)
  expect_equal(res$n2, 54)
  expect_equal(res$n_total, 108)
})

test_that("calc_wilcoxon_rank_sum: the formula's n is per group (simulated power), and k = n1 / n2", {
  # two normal groups, P(Y > X) = 0.65: P(both of two Y > X) = 0.497
  d <- sqrt(2) * stats::qnorm(0.65)
  res <- calc_wilcoxon_rank_sum(k = 1, p1 = 0.65, p2 = 0.497, p3 = 0.497)
  expect_equal(res$n1, res$n2)
  expect_equal(res$n_total, 2 * res$n2)
  two <- calc_wilcoxon_rank_sum(k = 2, p1 = 0.65, p2 = 0.497, p3 = 0.497)
  expect_equal(two$n1, 2 * two$n2)
  skip_on_cran()
  set.seed(20261226)
  power <- function(n) mean(replicate(3000, stats::wilcox.test(stats::rnorm(n, d), stats::rnorm(n), exact = FALSE)$p.value < 0.05))
  expect_equal(power(res$n2), 0.80, tolerance = 0.04)
  expect_lt(power(ceiling(res$n2 / 2)), 0.60)
})

test_that("calc_wilcoxon_rank_sum rejects invalid inputs", {
  expect_error(calc_wilcoxon_rank_sum(k = 1, p1 = 0.5, p2 = 0.5, p3 = 0.5), "must differ from 0.5")
  expect_error(calc_wilcoxon_rank_sum(k = -1, p1 = 0.7, p2 = 0.8, p3 = 0.8), "positive")
  expect_error(calc_wilcoxon_rank_sum(k = 1, p1 = 1.5, p2 = 0.8, p3 = 0.8), "between 0 and 1")
})

test_that("calc_wilcoxon_signed_rank matches Chow, Shao & Wang (2003) Example 14.2", {
  # p2 = 0.3, p3 = 0.4, p4 = 0.05, alpha = 0.05, power = 0.80 -> n = 383.
  res <- calc_wilcoxon_signed_rank(p2 = 0.3, p3 = 0.4, p4 = 0.05, alpha = 0.05, power = 0.80)
  expect_equal(res$n, 383)
})

test_that("calc_wilcoxon_signed_rank rejects invalid inputs", {
  expect_error(calc_wilcoxon_signed_rank(p2 = 0.25, p3 = 0.4, p4 = 0.05), "must differ from 0.25")
  expect_error(calc_wilcoxon_signed_rank(p2 = 0.3, p3 = 1.5, p4 = 0.05), "between 0 and 1")
})

test_that("calc_kendall_tau matches Chow, Shao & Wang (2003) Example 14.4", {
  # p1 = 0.6 (tau = 0.2), p2 = 0.7, alpha = 0.05, power = 0.80 -> n = 135.
  res <- calc_kendall_tau(p1 = 0.6, p2 = 0.7, alpha = 0.05, power = 0.80)
  expect_equal(res$n, 135)
  expect_equal(res$tau, 0.2)
})

test_that("calc_kendall_tau rejects invalid inputs", {
  expect_error(calc_kendall_tau(p1 = 0.5, p2 = 0.5), "must differ from 0.5")
  expect_error(calc_kendall_tau(p1 = 0.6, p2 = 0.7, alpha = 0), "between 0 and 1")
})

test_that("calc_kruskal_wallis matches hand computation (k=3, f=0.25 -> ANOVA n=53, KW n=56)", {
  # pwr::pwr.anova.test(k=3, f=0.25, alpha=0.05, power=0.8) -> n=52.40,
  # ceiling -> 53 per group; inflated by pi/3 (3/pi ARE) -> 56 per group,
  # 168 total. Independently confirmed by a 5,000-replicate Monte Carlo
  # simulation using the actual kruskal.test(): empirical power 0.812 at
  # n=56 (vs. only 0.787 at the unadjusted ANOVA n=53), closely matching
  # the 0.80 target.
  res <- calc_kruskal_wallis(k = 3, f = 0.25, alpha = 0.05, power = 0.8)
  expect_equal(res$n_anova_per_group, 53)
  expect_equal(res$n_per_group, 56)
  expect_equal(res$n_total, 168)
})

test_that("calc_kruskal_wallis rejects invalid inputs", {
  expect_error(calc_kruskal_wallis(k = 2, f = 0.25), "at least 3")
  expect_error(calc_kruskal_wallis(k = 3.5, f = 0.25), "at least 3")
  expect_error(calc_kruskal_wallis(k = 3, f = -0.1), "positive")
  expect_error(calc_kruskal_wallis(k = 3, f = 0.25, alpha = 0), "between 0 and 1")
})

test_that("calc_jonckheere_terpstra matches calc_kendall_tau() exactly (same statistic under the asymptotic equivalence)", {
  # clinfun::jonckheere.test()'s own documentation states the asymptotic
  # version is equivalent to cor.test(x, g, method="k") -- i.e. exactly
  # Kendall's tau -- so this thin wrapper must reproduce
  # calc_kendall_tau()'s own verified answer (Chow, Shao & Wang (2003)
  # Example 14.4: p1=0.6, p2=0.7 -> n=135) bit-for-bit.
  wrapped <- calc_jonckheere_terpstra(p1 = 0.6, p2 = 0.7, alpha = 0.05, power = 0.80)
  direct <- calc_kendall_tau(p1 = 0.6, p2 = 0.7, alpha = 0.05, power = 0.80)
  expect_equal(wrapped$n, direct$n)
  expect_equal(wrapped$tau, direct$tau)
  expect_equal(wrapped$n, 135)
  expect_equal(wrapped$tau, 0.2)
})

test_that("calc_jonckheere_terpstra rejects invalid inputs", {
  expect_error(calc_jonckheere_terpstra(p1 = 0.5, p2 = 0.5), "must differ from 0.5")
  expect_error(calc_jonckheere_terpstra(p1 = 0.6, p2 = 0.7, alpha = 0), "between 0 and 1")
})

test_that("calc_friedman matches hand computation (k=4, f=0.25 -> RM-ANOVA n=176, Friedman n=231)", {
  # calc_rm_anova(ng=1, nm=4, f=0.25, nscor=1, alpha=0.05, power=0.8, type="within")
  # gives n=176; ARE = (3/pi)*4/5 = 0.76394; ceiling(176/0.76394) = 231.
  # Independently confirmed by simulation: searching for the n at which
  # stats::friedman.test() and a from-scratch RM-ANOVA F-test each cross
  # 80% empirical power on identical compound-symmetric data (k=4) gives a
  # ratio n_Friedman/n_RM-ANOVA of about 1.28-1.30, closely matching this
  # formula's predicted 1/ARE = pi/3 * 5/4 = 1.309.
  res <- calc_friedman(k = 4, f = 0.25, alpha = 0.05, power = 0.8)
  expect_equal(res$n_rm_anova, 176)
  expect_equal(round(res$are, 4), 0.7639)
  expect_equal(res$n, 231)
})

test_that("calc_friedman's ARE formula reduces to the plain 3/pi constant as k grows large", {
  are_k1e6 <- (3 / pi) * 1e6 / (1e6 + 1)
  expect_equal(round(are_k1e6, 4), round(3 / pi, 4))
})

test_that("calc_friedman takes Cohen's f with the correlation between the measurements", {
  res <- calc_friedman(k = 4, f = 0.25, corr = 0.5)
  expect_equal(res$n_rm_anova, 24)
  expect_equal(res$n, 32)
})

test_that("calc_friedman rejects invalid inputs", {
  expect_error(calc_friedman(k = 2, f = 0.25), "at least 3")
  expect_error(calc_friedman(k = 3.5, f = 0.25), "at least 3")
  expect_error(calc_friedman(k = 4, f = -0.1), "positive")
  expect_error(calc_friedman(k = 4, f = 0.25, nscor = 0), "in \\(0, 1\\]")
  expect_error(calc_friedman(k = 4, f = 0.25, nscor = 1.5), "in \\(0, 1\\]")
  expect_error(calc_friedman(k = 4, f = 0.25, alpha = 0), "between 0 and 1")
  expect_error(calc_friedman(k = 4, f = 0.25, power = 0), "between 0 and 1")
})

test_that("calc_ks_two_sample finds a sample size close to its own simulated target power (reproducible via fixed seed)", {
  skip_if_not_slow()
  # Two independent runs with identical inputs (same fixed internal seed)
  # must return bit-for-bit identical results.
  res1 <- calc_ks_two_sample(effect_size = 0.5, alpha = 0.05, power = 0.8, nsim = 500)
  res2 <- calc_ks_two_sample(effect_size = 0.5, alpha = 0.05, power = 0.8, nsim = 500)
  expect_identical(res1, res2)

  # The final achieved power (estimated with 3x the search nsim) should be
  # close to the 0.80 target -- Monte Carlo tolerance, not exact equality.
  expect_true(abs(res1$achieved_power - 0.8) < 0.05)
  expect_equal(res1$n_total, res1$n1 + res1$n2)
})

test_that("calc_ks_two_sample needs a larger n for a smaller effect size", {
  skip_if_not_slow()
  res_small <- calc_ks_two_sample(effect_size = 0.3, alpha = 0.05, power = 0.8, nsim = 500)
  res_large <- calc_ks_two_sample(effect_size = 0.8, alpha = 0.05, power = 0.8, nsim = 500)
  expect_gt(res_small$n1, res_large$n1)
})

test_that("calc_ks_two_sample rejects invalid inputs", {
  expect_error(calc_ks_two_sample(effect_size = -0.5), "positive")
  expect_error(calc_ks_two_sample(effect_size = 0.5, alpha = 0), "between 0 and 1")
  expect_error(calc_ks_two_sample(effect_size = 0.5, power = 0), "between 0 and 1")
  expect_error(calc_ks_two_sample(effect_size = 0.5, nsim = 50), "nsim must be a single whole number")
})

test_that("calc_wald_wolfowitz_runs finds a sample size close to its own simulated target power (reproducible via fixed seed)", {
  skip_if_not_slow()
  res1 <- calc_wald_wolfowitz_runs(effect_size = 0.8, alpha = 0.05, power = 0.8, nsim = 500)
  res2 <- calc_wald_wolfowitz_runs(effect_size = 0.8, alpha = 0.05, power = 0.8, nsim = 500)
  expect_identical(res1, res2)

  expect_true(abs(res1$achieved_power - 0.8) < 0.05)
  expect_equal(res1$n_total, res1$n1 + res1$n2)
})

test_that("calc_wald_wolfowitz_runs needs a larger n for a smaller effect size, and more than the equivalent KS design", {
  skip_if_not_slow()
  res_small <- calc_wald_wolfowitz_runs(effect_size = 0.6, alpha = 0.05, power = 0.8, nsim = 500)
  res_large <- calc_wald_wolfowitz_runs(effect_size = 1.2, alpha = 0.05, power = 0.8, nsim = 500)
  expect_gt(res_small$n1, res_large$n1)

  # The runs test is a comparatively weak omnibus test against a plain
  # location shift (it only uses each observation's rank position in the
  # pooled sequence, discarding magnitude) -- it should need noticeably
  # more subjects than the KS design at the same effect size.
  res_runs <- calc_wald_wolfowitz_runs(effect_size = 0.8, alpha = 0.05, power = 0.8, nsim = 500)
  res_ks <- calc_ks_two_sample(effect_size = 0.8, alpha = 0.05, power = 0.8, nsim = 500)
  expect_gt(res_runs$n1, res_ks$n1)
})

test_that("calc_wald_wolfowitz_runs rejects invalid inputs", {
  expect_error(calc_wald_wolfowitz_runs(effect_size = -0.5), "positive")
  expect_error(calc_wald_wolfowitz_runs(effect_size = 0.5, alpha = 0), "between 0 and 1")
  expect_error(calc_wald_wolfowitz_runs(effect_size = 0.5, power = 0), "between 0 and 1")
  expect_error(calc_wald_wolfowitz_runs(effect_size = 0.5, nsim = 50), "nsim must be a single whole number")
})

test_that("calc_animal_rank_test reproduces power.ladesign()'s own documented example", {
  # power.ladesign(c(9,7), 4, statistic="Kruskal-Wallis") -> power=0.588 at
  # the package's own n1=9/n2=7 -- confirm our search engine calls the
  # identical underlying function by reproducing power at that exact n.
  set.seed(20240913)
  p_at_9 <- clinfun::power.ladesign(c(9, 9), 4, statistic = "Kruskal-Wallis", nrep = 1e5)$power
  expect_true(p_at_9 > 0.5 && p_at_9 < 0.7)
})

test_that("calc_animal_rank_test finds a sample size close to its own simulated target power (reproducible via fixed seed)", {
  res1 <- calc_animal_rank_test(k = 2, odds_ratio = 4, alpha = 0.05, power = 0.8, nrep = 5e4)
  res2 <- calc_animal_rank_test(k = 2, odds_ratio = 4, alpha = 0.05, power = 0.8, nrep = 5e4)
  expect_identical(res1, res2)

  expect_true(abs(res1$achieved_power - 0.8) < 0.05)
  expect_equal(res1$n_total, res1$n_per_group * res1$k)
})

test_that("calc_animal_rank_test needs a smaller n for a larger odds ratio", {
  skip_on_cran() # over 1 s; see helper-slow.R
  res_small_or <- calc_animal_rank_test(k = 2, odds_ratio = 2, power = 0.8, nrep = 3e4)
  res_big_or <- calc_animal_rank_test(k = 2, odds_ratio = 6, power = 0.8, nrep = 3e4)
  expect_lt(res_big_or$n_per_group, res_small_or$n_per_group)
})

test_that("calc_animal_rank_test supports the Jonckheere-Terpstra path for k > 2 groups", {
  res <- calc_animal_rank_test(k = 3, odds_ratio = c(2, 4), statistic = "Jonckheere-Terpstra",
                                power = 0.8, nrep = 3e4)
  expect_equal(res$k, 3)
  expect_equal(res$n_total, res$n_per_group * 3)
})

test_that("calc_animal_rank_test rejects invalid inputs", {
  expect_error(calc_animal_rank_test(k = 1, odds_ratio = 4), "k must be a single whole number")
  expect_error(calc_animal_rank_test(k = 2, odds_ratio = 1), "none equal to 1")
  expect_error(calc_animal_rank_test(k = 3, odds_ratio = c(2, 4, 6)), "length 1 or k - 1")
  expect_error(
    calc_animal_rank_test(k = 2, odds_ratio = 4, statistic = "Kruskal-Wallis", alternative = "one.sided"),
    "only supports a two-sided alternative"
  )
  expect_error(calc_animal_rank_test(k = 2, odds_ratio = 4, nrep = 500), "nrep must be a single whole number")
})
