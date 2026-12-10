# WB-06: minimization (Pocock-Simon), cluster and stepped-wedge allocation.

.min_data <- function() {
  data.frame(sex = rep_len(c("F", "M", "M", "F", "F"), 60), age = rep_len(c("<40", "40-60", ">60", "40-60"), 60),
             site = rep_len(c("A", "B", "C", "D", "B", "A", "C"), 60), stringsAsFactors = FALSE)
}

test_that("every imbalance score equals a direct recomputation (range and variance, unequal ratio, weights)", {
  f <- .min_data()
  for (cfg in list(list(c("A", "B"), c(1, 1), "range", c(1, 1, 1)), list(c("A", "B", "C"), c(2, 1, 1), "variance", c(2, 1, 0.5)))) {
    r <- calc_randomization_minimization(f, cfg[[1]], cfg[[2]], p = 0.8, method = cfg[[3]], weights = cfg[[4]], seed = 5)
    a <- attr(r, "allocation"); K <- length(cfg[[1]]); arm <- as.integer(a$arm)
    spread <- if (cfg[[3]] == "range") function(x) max(x) - min(x) else stats::var
    for (j in c(2, 10, 31, 60)) {
      G <- vapply(seq_len(K), function(k) {
        sum(vapply(seq_along(f), function(fi) {
          same <- which(f[seq_len(j - 1), fi] == f[j, fi])
          cnt <- tabulate(arm[same], K); cnt[k] <- cnt[k] + 1
          cfg[[4]][fi] * spread(cnt / cfg[[2]])
        }, 1))
      }, 1)
      expect_equal(unname(unlist(a[j, paste0("imbalance_if_", cfg[[1]])])), G, info = paste(cfg[[3]], j))
    }
  }
})

test_that("with p = 1 every allocation with a single best arm takes it, as Minirand::Minirand() does", {
  f <- .min_data()
  r <- calc_randomization_minimization(f, p = 1, seed = 3); a <- attr(r, "allocation")
  G <- as.matrix(a[, grep("^imbalance_if_", names(a))])
  single <- which(apply(G, 1, function(g) sum(abs(g - min(g)) < 1e-12) == 1))
  expect_true(length(single) > 30)
  expect_true(all(as.integer(a$arm)[single] == apply(G[single, ], 1, which.min)))
  expect_equal(r$share_preferred, 1)
  expect_lte(r$max_marginal_imbalance, 2)
  skip_if_not_installed("Minirand")
  res <- as.integer(a$arm)
  for (j in single) expect_equal(Minirand::Minirand(covmat = as.matrix(f), j = j, covwt = c(1, 1, 1), ratio = c(1, 1), ntrt = 2,
                                                    trtseq = 1:2, method = "Range", result = res, p = 1), res[j], info = j)
  r3 <- calc_randomization_minimization(f, c("A", "B", "C"), c(2, 1, 1), p = 1, method = "variance", seed = 9); a3 <- attr(r3, "allocation")
  G3 <- as.matrix(a3[, grep("^imbalance_if_", names(a3))]); res3 <- as.integer(a3$arm)
  s3 <- which(apply(G3, 1, function(g) sum(abs(g - min(g)) < 1e-12) == 1))
  for (j in s3) expect_equal(Minirand::Minirand(covmat = as.matrix(f), j = j, covwt = c(1, 1, 1), ratio = c(2, 1, 1), ntrt = 3,
                                                trtseq = 1:3, method = "Var", result = res3, p = 1), res3[j], info = j)
})

test_that("the minimizing arm is taken with probability p, and minimization balances better than simple randomization", {
  f <- .min_data()
  pref <- vapply(1:40, function(s) calc_randomization_minimization(f, p = 0.75, seed = s)$share_preferred, 1)
  expect_equal(mean(pref), 0.75, tolerance = 0.03)
  mm <- vapply(1:40, function(s) calc_randomization_minimization(f, p = 0.8, seed = s)$max_marginal_imbalance, 1)
  simple <- vapply(1:40, function(s) {
    arm <- attr(calc_randomization_list(60, c("A", "B"), method = "simple", seed = s), "allocation")$arm
    max(unlist(lapply(f, function(x) abs(apply(table(x, arm), 1, diff)))))
  }, 1)
  expect_lt(mean(mm), mean(simple) / 2)
})

test_that("minimization is reproducible, leaves the caller's random numbers alone, and checks its inputs", {
  f <- .min_data()
  expect_identical(attr(calc_randomization_minimization(f, seed = 7), "allocation"), attr(calc_randomization_minimization(f, seed = 7), "allocation"))
  set.seed(42); x <- runif(2); set.seed(42); invisible(calc_randomization_minimization(f, seed = 7)); expect_identical(runif(2), x)
  b <- attr(calc_randomization_minimization(f, seed = 7), "balance")
  expect_equal(nrow(b), 2 + 3 + 4); expect_true(all(rowSums(b[, c("Intervention", "Control")]) == c(table(f$sex)[unique(f$sex)], table(f$age)[unique(f$age)], table(f$site)[unique(f$site)])))
  expect_error(calc_randomization_minimization(f), "seed")
  expect_error(calc_randomization_minimization(f, p = 0.3, seed = 1), "p must")
  expect_error(calc_randomization_minimization(f, weights = 1, seed = 1), "weight")
  expect_error(calc_randomization_minimization(data.frame(a = c("x", "")), seed = 1), "level")
  expect_true(grepl("minimization", randomization_methods_text(calc_randomization_minimization(f, seed = 7))))
})

test_that("cluster allocation is balanced within every stratum, follows the ratio and is reproducible", {
  cl <- paste("Clinic", 1:11); st <- rep(c("urban", "rural"), c(6, 5))
  r <- calc_randomization_clusters(cl, strata = st, seed = 2); a <- attr(r, "allocation")
  expect_equal(r$n_clusters, 11); expect_equal(r$n_strata, 2)
  tb <- table(a$stratum, a$arm); expect_true(all(abs(tb[, 1] - tb[, 2]) <= 1)); expect_equal(as.integer(tb["urban", ]), c(3, 3))
  expect_identical(a, attr(calc_randomization_clusters(cl, strata = st, seed = 2), "allocation"))
  r2 <- attr(calc_randomization_clusters(paste("V", 1:30), arms = c("A", "B", "C"), ratio = c(2, 1, 1), seed = 4), "allocation")
  expect_true(all(abs(as.integer(table(r2$arm)) - c(15, 7.5, 7.5)) <= 1))
  # every allocation of 4 clusters (2 per arm) is equally likely: 6 patterns
  pat <- vapply(1:3000, function(s) paste(as.character(attr(calc_randomization_clusters(letters[1:4], seed = s), "allocation")$arm), collapse = ""), "")
  expect_equal(length(unique(pat)), 6); expect_lt(max(abs(table(pat) / 3000 - 1 / 6)), 0.03)
  expect_error(calc_randomization_clusters(c("a", "a"), seed = 1), "distinct")
  expect_error(calc_randomization_clusters(letters[1:4], strata = c("x", "y"), seed = 1), "stratum")
  expect_true(grepl("stratified into 2 strata", randomization_methods_text(r)))
})

test_that("stepped-wedge allocation fills the sequences evenly and gives the standard schedule", {
  w <- calc_randomization_clusters(paste("Ward", 1:10), design = "stepped_wedge", n_sequences = 4, seed = 2)
  a <- attr(w, "allocation"); sch <- attr(w, "schedule")
  expect_equal(w$n_periods, 5); expect_equal(sort(as.integer(table(a$sequence))), c(2, 2, 3, 3))
  expect_setequal(a$cluster, paste("Ward", 1:10)); expect_equal(a$starts_intervention_in_period, a$sequence + 1L)
  expect_equal(unname(sch), outer(1:4, 1:5, function(s, t) as.integer(t > s)))
  expect_true(all(sch[, 1] == 0) && all(sch[, 5] == 1))
  # every cluster is equally likely to be in the first sequence
  first <- unlist(lapply(1:2000, function(s) {
    x <- attr(calc_randomization_clusters(letters[1:6], design = "stepped_wedge", n_sequences = 3, seed = s), "allocation")
    x$cluster[x$sequence == 1]
  }))
  expect_lt(max(abs(table(first) / 2000 - 1 / 3)), 0.04)
  expect_error(calc_randomization_clusters(letters[1:3], design = "stepped_wedge", n_sequences = 4, seed = 1), "sequences")
  expect_true(grepl("stepped-wedge", randomization_methods_text(w)))
})

test_that("the strata's leftover clusters keep the arms balanced overall", {
  x <- vapply(1:200, function(s) {
    a <- attr(calc_randomization_clusters(paste("C", 1:13), strata = rep(c("u", "r", "q"), c(5, 5, 3)), seed = s), "allocation")
    t <- table(a$stratum, a$arm)
    c(max(abs(t[, 1] - t[, 2])), abs(diff(as.integer(table(a$arm)))))
  }, c(1, 1))
  expect_true(all(x <= 1))
})
