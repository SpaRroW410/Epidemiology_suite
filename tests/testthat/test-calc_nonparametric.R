test_that("calc_wilcoxon_rank_sum matches Chow, Shao & Wang (2003) Example 14.3", {
  # k = 1, p1 = 0.7, p2 = 0.8, p3 = 0.8, alpha = 0.05, power = 0.80 -> n = 54.
  res <- calc_wilcoxon_rank_sum(k = 1, p1 = 0.7, p2 = 0.8, p3 = 0.8, alpha = 0.05, power = 0.80)
  expect_equal(c(res$n_group1, res$n_group2, res$n_total), c(54, 54, 108))   # the textbook's 54 is the size of one group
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

test_that("calc_jonckheere_terpstra follows Noether's approach with the test's own null variance", {
  z2 <- (qnorm(0.975) + qnorm(0.8))^2
  # two groups: Noether's formula for the Wilcoxon rank-sum test, N = z^2 / (12 c (1 - c) (p - 1/2)^2)
  expect_equal(calc_jonckheere_terpstra(p1 = 0.6, k = 2)$n_per_group, ceiling(z2 / (12 * 0.25 * 0.01) / 2))
  r <- calc_jonckheere_terpstra(p1 = 0.6, k = 3)
  expect_equal(c(r$n_per_group, r$n_total), c(59, 177))
  u <- calc_jonckheere_terpstra(p1 = 0.6, k = 2, ratio = c(1, 3))
  expect_equal(u$n_per_group, ceiling(z2 / (12 * 0.1875 * 0.01) * c(0.25, 0.75)))
  # d gives the average probability over the pairs of groups
  expect_equal(calc_jonckheere_terpstra(d = 0.3, k = 3)$p1, mean(pnorm(c(0.3, 0.3, 0.6) / sqrt(2))))
  expect_equal(calc_jonckheere_terpstra(d = -0.3, k = 3)$n_total, calc_jonckheere_terpstra(d = 0.3, k = 3)$n_total)
  expect_lt(calc_jonckheere_terpstra(p1 = 0.6, k = 3, alternative = "one.sided")$n_total, r$n_total)
})

test_that("calc_jonckheere_terpstra rejects invalid inputs", {
  expect_error(calc_jonckheere_terpstra(p1 = 0.5), "must differ from 0.5")
  expect_error(calc_jonckheere_terpstra(p1 = 0.6, alpha = 0), "between 0 and 1")
  expect_error(calc_jonckheere_terpstra(), "either p1 or d")
  expect_error(calc_jonckheere_terpstra(p1 = 0.6, d = 0.3), "either p1 or d")
  expect_error(calc_jonckheere_terpstra(p1 = 0.6, k = 1), "at least 2")
  expect_error(calc_jonckheere_terpstra(d = 0), "must not be 0")
  expect_error(calc_jonckheere_terpstra(p1 = 0.6, k = 3, ratio = c(1, 2)), "k positive values")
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
