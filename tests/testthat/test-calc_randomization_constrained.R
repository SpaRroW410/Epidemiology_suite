# Constrained (covariate-balanced) randomization of clusters (WB-13): equal to cvcrand::cvrall() 0.1.1; the balance score by
# hand; the constrained space, its validity check and the methods paragraph.

.con_clinics <- function() {
  data.frame(patients = c(420, 1150, 310, 860, 540, 1320, 275, 690, 980, 455, 760, 1040),
             uninsured = c(18, 9, 24, 12, 15, 7, 27, 14, 10, 21, 13, 8),
             area = c("rural", "urban", "rural", "urban", "rural", "urban", "rural", "rural", "urban", "rural", "urban", "urban"))
}

test_that("the page's example gives the recorded constrained space and a well-balanced allocation", {
  r <- calc_randomization_constrained(sprintf("Clinic %d", 1:12), .con_clinics(), seed = 2026)
  expect_equal(c(r$n_possible, r$n_checked, r$n_accepted), c(924, 924, 92))
  expect_false(r$simulated)
  expect_equal(r$score_chosen, 0.1439709, tolerance = 1e-6)
  expect_equal(r$score_cutoff, 0.3990301, tolerance = 1e-6)
  expect_equal(r$score_median, 5.435149, tolerance = 1e-6)
  expect_equal(c(r$pairs_always_same, r$pairs_always_apart, r$pairs_extreme), c(0, 0, 4))
  a <- attr(r, "allocation")
  expect_equal(a$cluster[a$arm == "Intervention"], sprintf("Clinic %d", c(1, 4, 6, 7, 8, 11)))
  b <- attr(r, "balance")
  expect_equal(b$covariate, c("patients", "uninsured", "area: urban"))
  expect_equal(b$std_difference, c(-0.07290101, 0.10335475, 0), tolerance = 1e-6)
  expect_length(attr(r, "scores"), 924)
  expect_true(grepl("covariate-constrained randomization", randomization_methods_text(r)))
  expect_true(grepl("No pair of clusters was always", randomization_methods_text(r)))
  # the same seed gives the same allocation; the caller's random stream is left alone
  set.seed(9); u1 <- runif(1); set.seed(9)
  r2 <- calc_randomization_constrained(sprintf("Clinic %d", 1:12), .con_clinics(), seed = 2026)
  expect_equal(runif(1), u1)
  expect_identical(attr(r2, "allocation"), a)
})

test_that("the balance score equals the hand calculation, and an allocation scores as its mirror image", {
  x <- .con_clinics()
  r <- calc_randomization_constrained(1:12, x, seed = 1, metric = "l2")
  r1 <- calc_randomization_constrained(1:12, x, seed = 1, metric = "l1", weights = c(2, 1, 1))
  m <- cbind(x$patients, x$uninsured, as.numeric(x$area == "urban"))
  z <- scale(m)
  combs <- utils::combn(12, 6)
  by_hand <- apply(combs, 2, function(i) sum(colSums(z[i, , drop = FALSE])^2))
  by_hand1 <- apply(combs, 2, function(i) sum(abs(colSums(z[i, , drop = FALSE] * rep(c(2, 1, 1), each = 6)))))
  expect_equal(attr(r, "scores"), by_hand, tolerance = 1e-12)
  expect_equal(attr(r1, "scores"), by_hand1, tolerance = 1e-12)
  # choosing the other 6 gives the same score (the sums are minus each other)
  mirror <- apply(combs, 2, function(i) match(paste(setdiff(1:12, i), collapse = " "), apply(combs, 2, paste, collapse = " ")))
  expect_equal(by_hand[mirror], by_hand, tolerance = 1e-12)
  # the kept allocations are the lowest-scoring ones
  expect_equal(r$score_cutoff, sort(by_hand)[92], tolerance = 1e-12)
  expect_lte(r$score_chosen, r$score_cutoff)
})

test_that("a very small constrained space is flagged: pairs always together or always apart", {
  r <- calc_randomization_constrained(sprintf("C%d", 1:12), .con_clinics(), n_schemes = 2, seed = 4)
  expect_equal(r$n_accepted, 2)
  expect_gt(r$pairs_always_same + r$pairs_always_apart, 0)
  expect_true(grepl("NOTE", randomization_methods_text(r)))
  p <- attr(r, "pairs")
  expect_true(all(p$share_same_arm %in% c(0, 0.5, 1)))
})

test_that("more possible allocations than `size` are drawn at random, and distinct draws kept", {
  set.seed(3); x <- data.frame(a = rnorm(30), b = rnorm(30))
  r <- calc_randomization_constrained(paste("S", 1:30), x, seed = 7, size = 2000)
  expect_true(r$simulated)
  expect_equal(r$n_possible, choose(30, 15))
  expect_equal(r$n_checked, 2000)                 # 2,000 draws from 155 million are all distinct
  expect_equal(r$n_accepted, 200)
  expect_equal(sum(attr(r, "allocation")$arm == "Intervention"), 15)
})

test_that("bad input is refused with a clear message", {
  x <- .con_clinics()
  expect_error(calc_randomization_constrained(1:3, x[1:3, ], seed = 1), "4 to 200")
  expect_error(calc_randomization_constrained(1:12, x), "seed")
  expect_error(calc_randomization_constrained(1:12, x[1:11, ], seed = 1), "one row of covariates")
  expect_error(calc_randomization_constrained(1:12, x, n_treated = 12, seed = 1), "first arm")
  expect_error(calc_randomization_constrained(1:12, x, arms = c("A", "B", "C"), seed = 1), "two arms")
  expect_error(calc_randomization_constrained(1:12, x, cutoff = 1, seed = 1), "cutoff")
  expect_error(calc_randomization_constrained(1:12, x, cutoff = 0.001, seed = 1), "Fewer than 2")
  expect_error(calc_randomization_constrained(1:12, x, weights = c(1, 2), seed = 1), "weight")
  expect_error(calc_randomization_constrained(1:12, cbind(x, k = 5), seed = 1), "same value")
  expect_error(calc_randomization_constrained(1:12, cbind(x, k = "a"), seed = 1), "same value")
  y <- x; y$patients[2] <- NA
  expect_error(calc_randomization_constrained(1:12, y, seed = 1), "missing")
})

test_that("the page's parser reads numbers as numeric covariates and words as categories", {
  cl <- .rand_parse_cluster_table(.rand_constrained_example)
  expect_equal(cl$cluster, sprintf("Clinic %d", 1:12))
  expect_equal(names(cl$covariates), c("patients", "uninsured %", "area"))
  expect_true(is.numeric(cl$covariates$patients)); expect_true(is.character(cl$covariates$area))
  expect_error(.rand_parse_cluster_table("cluster\nA\nB"), "at least one covariate")
})

test_that("equals cvcrand::cvrall() on the Dickinson et al. (2015) counties", {
  skip_if_not_installed("cvcrand")
  e <- new.env(); utils::data("Dickinson_design", package = "cvcrand", envir = e); d <- e$Dickinson_design
  cmp <- function(cols, cat = NULL, ntrt = 8, metric = "l2", cutoff = 0.1, weights = NULL, seed = 12345, size = 50000,
                  numschemes = NULL, rows = 1:16) {
    dd <- d[rows, ]
    ref <- suppressWarnings(cvcrand::cvrall(clustername = dd$county, x = dd[, cols], categorical = cat, weights = weights,
                                            ntotal_cluster = nrow(dd), ntrt_cluster = ntrt, cutoff = cutoff, numschemes = numschemes,
                                            seed = seed, balancemetric = metric, size = size, bhist = FALSE, check_validity = TRUE))
    cv <- dd[, cols]
    for (cc in cat) cv[[cc]] <- as.character(cv[[cc]])
    r <- calc_randomization_constrained(dd$county, cv, ntrt, metric = metric, cutoff = cutoff, n_schemes = numschemes,
                                        weights = weights, size = size, seed = seed)
    a <- attr(r, "allocation")
    expect_equal(a$arm == "Intervention", ref$allocation[, 2] == 1)
    bs <- unlist(ref$bscores[, 2])
    expect_equal(round(r$score_chosen, 3), bs[[1]]); expect_equal(round(r$score_cutoff, 3), bs[[2]])
    sc <- attr(r, "scores")
    expect_equal(unname(round(c(mean(sc), stats::sd(sc), stats::quantile(sc, c(0, 0.05, 0.1, 0.2, 0.25, 0.3, 0.5, 0.75, 0.95, 1))), 3)),
                 unname(bs[3:14]))
    expect_equal(r$n_accepted, as.numeric(ref$overall_allocations[1, 3]))
    expect_equal(r$n_checked, as.numeric(ref$overall_allocations[1, 2]))
    expect_equal(r$pairs_always_same, NROW(ref$clusters_always_pair))
    expect_equal(r$pairs_always_apart, NROW(ref$clusters_always_not_pair))
    expect_equal(r$pairs_extreme, NROW(ref$clusters_high_pair) + NROW(ref$clusters_low_pair))
    r
  }
  r <- cmp(c("location", "inciis", "uptodateonimmunizations", "hispanic", "incomecat"), c("location", "incomecat"))
  expect_equal(c(round(r$score_chosen, 3), round(r$score_cutoff, 3), r$n_accepted), c(2.684, 7.638, 1287))
  cmp(c("inciis", "uptodateonimmunizations", "hispanic", "income"), metric = "l1", cutoff = 0.2, seed = 7)
  cmp(c("location", "inciis", "hispanic", "incomecat"), c("location", "incomecat"), weights = c(1, 2, 1, 1), seed = 3)
  cmp(c("inciis", "uptodateonimmunizations", "hispanic", "income", "location"), "location", numschemes = 50, seed = 99)
  cmp(c("inciis", "uptodateonimmunizations", "hispanic", "income", "location"), "location", numschemes = 12, seed = 5)
  cmp(c("inciis", "hispanic", "income"), ntrt = 5, seed = 11, size = 300, rows = 1:12)    # 300 draws of 792 possible
})
