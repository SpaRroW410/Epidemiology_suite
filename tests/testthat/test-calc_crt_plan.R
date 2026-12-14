# Cluster Trial Plan (R/calc_crt_plan.R, FIELD-09): the numbers are calc_crt()'s, the losses and the cluster list are added here.

test_that("the plan's clusters per arm are calc_crt()'s, and the losses round up as stated", {
  r <- calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05, loss_people = 0.1, loss_clusters = 0.05)
  base <- calc_crt("binary", "icc", cluster_size = 20, icc = 0.05, p1 = 0.3, p2 = 0.2)
  expect_equal(r$clusters_per_arm_analyzed, base$clusters_per_arm)
  expect_equal(r$design_effect, base$design_effect)
  expect_equal(r$n_individual_per_arm, base$individual_per_arm)
  # 291 per arm x DE 1.95 / 20 = 28.4 -> 29, + 1 (fewer than 30 per arm) = 30; 30 / 0.95 -> 32; 20 / 0.9 -> 23
  expect_equal(c(r$n_individual_per_arm, r$clusters_per_arm_analyzed, r$clusters_per_arm, r$people_per_cluster), c(291, 30, 32, 23))
  expect_equal(r$clusters_total, 64L)
  expect_equal(r$people_analyzed_per_arm, 600L)
  expect_equal(r$people_recruited_total, 2L * 32L * 23L)
  expect_true(r$added_one)
  expect_match(r$notes, "One cluster per arm was added", all = FALSE)
  # no losses: recruited = analyzed
  r0 <- calc_crt_plan("continuous", delta = 0.3, sd = 1, m = 15, icc = 0.02, add_one = FALSE)
  expect_equal(r0$clusters_per_arm, r0$clusters_per_arm_analyzed)
  expect_equal(r0$people_per_cluster, 15L)
  expect_false(r0$added_one)
  # exact multiples are not pushed up by rounding error: 0.2 loss of 8 people -> 10, not 11
  expect_equal(calc_crt_plan("continuous", delta = 0.3, sd = 1, m = 8, icc = 0.02, loss_people = 0.2)$people_per_cluster, 10L)
})

test_that("at the planned number of clusters a cluster-level t-test reaches the power (simulation)", {
  skip_on_cran() # simulation
  sim <- function(c, m, p1, p2, icc, R = 3000) {
    ab <- function(p) c(p * (1 - icc) / icc, (1 - p) * (1 - icc) / icc)
    .rand_with_seed(11, mean(replicate(R, {
      b1 <- ab(p1); b2 <- ab(p2)
      x1 <- stats::rbinom(c, m, stats::rbeta(c, b1[1], b1[2])) / m
      x2 <- stats::rbinom(c, m, stats::rbeta(c, b2[1], b2[2])) / m
      stats::t.test(x1, x2, var.equal = TRUE)$p.value < 0.05
    })))
  }
  r <- calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05)
  expect_gt(sim(r$clusters_per_arm_analyzed, 20, 0.3, 0.2, 0.05), 0.78)   # 0.81 with 4000 runs (11 Dec 2026)
})

test_that("too few clusters available: the cluster size that would do, or a plain no", {
  r <- calc_crt_plan("continuous", delta = 0.3, sd = 1, m = 15, icc = 0.02, clusters_available = 30)
  expect_equal(r$clusters_total, 32L)
  expect_equal(r$clusters_short, 2L)
  expect_equal(r$m_needed, 17L)
  # m_needed is the smallest that fits: one fewer does not
  fits <- function(mm) calc_crt_plan("continuous", delta = 0.3, sd = 1, m = mm, icc = 0.02)$clusters_total <= 30
  expect_true(fits(17)); expect_false(fits(16))
  expect_match(r$notes[1], "With 17 people analyzed per cluster instead of 15, 30 clusters are enough")
  # enough clusters: nothing to say
  ok <- calc_crt_plan("continuous", delta = 0.3, sd = 1, m = 15, icc = 0.02, clusters_available = 40)
  expect_equal(ok$clusters_short, 0L); expect_true(is.na(ok$m_needed))
  # an ICC so large that no cluster size is enough
  no <- calc_crt_plan("binary", p1 = 0.3, p2 = 0.25, m = 20, icc = 0.2, clusters_available = 20)
  expect_true(is.na(no$m_needed))
  expect_match(no$notes[1], "No cluster size makes up for it")
})

test_that("the plan refuses impossible settings with plain messages", {
  expect_error(calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05, loss_people = 1), "loss_people")
  expect_error(calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05, loss_clusters = -0.1), "loss_clusters")
  expect_error(calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 2.5, icc = 0.05), "whole number")
  expect_error(calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05, clusters_available = 3), "at least 4")
  expect_error(calc_crt_plan("binary", p1 = 0.3, p2 = 0.3, m = 20, icc = 0.05), "must differ")
  expect_error(calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 1), "icc")
})

test_that("allocation: balanced (within strata), the clusters drawn first, and reproducible from the seed", {
  cl <- paste("School", 1:12)
  a <- calc_crt_plan_allocate(cl, seed = 7)
  b <- calc_crt_plan_allocate(cl, seed = 7)
  expect_identical(attr(a, "allocation"), attr(b, "allocation"))
  expect_equal(c(a$n_arm_1, a$n_arm_2), c(6L, 6L))
  # the same as calc_randomization_clusters() on the same list and seed
  expect_identical(as.character(attr(a, "allocation")$arm), as.character(attr(calc_randomization_clusters(cl, seed = 7), "allocation")$arm))
  # within strata: each stratum balanced
  st <- rep(c("Urban", "Rural"), c(6, 6))
  s <- attr(calc_crt_plan_allocate(cl, strata = st, seed = 3), "allocation")
  expect_equal(as.vector(table(s$stratum, s$arm)), rep(3L, 4))
  # more clusters than needed: draw 2 x 5 first, in proportion to the strata (6 + 6 -> 5 + 5)
  d <- calc_crt_plan_allocate(cl, n_per_arm = 5, strata = st, choose_first = TRUE, seed = 3)
  expect_equal(d$n_randomized, 10L)
  expect_equal(as.vector(table(attr(d, "allocation")$stratum)), c(5L, 5L))
  expect_true(all(attr(d, "allocation")$cluster %in% cl))
  # without choose_first every cluster is randomized, and the note says the trial has more power than planned
  e <- calc_crt_plan_allocate(cl, n_per_arm = 5, seed = 3)
  expect_equal(e$n_randomized, 12L); expect_match(e$notes, "more power than planned", all = FALSE)
  # too few listed
  f <- calc_crt_plan_allocate(cl[1:8], n_per_arm = 5, seed = 3)
  expect_equal(f$shortfall, 2L); expect_match(f$notes, "2 short", all = FALSE)
  # the caller's random numbers are left alone
  set.seed(99); x <- stats::runif(1); set.seed(99); invisible(calc_crt_plan_allocate(cl, n_per_arm = 5, choose_first = TRUE, seed = 1))
  expect_equal(stats::runif(1), x)
})

test_that("constrained allocation is calc_randomization_constrained()'s, with the covariate means by arm", {
  cl <- paste("School", 1:12)
  x <- data.frame(pupils = c(320, 410, 150, 600, 280, 390, 220, 510, 330, 270, 460, 190))
  a <- calc_crt_plan_allocate(cl, covariates = x, method = "constrained", seed = 7)
  ref <- attr(calc_randomization_constrained(cl, x, seed = 7), "allocation")
  al <- attr(a, "allocation")
  expect_identical(as.character(al$arm), as.character(ref$arm[match(cl, ref$cluster)]))
  bal <- attr(a, "balance")
  expect_equal(bal$Intervention, mean(x$pupils[al$arm == "Intervention"]))
  expect_lt(abs(bal$Intervention - bal$Control), 0.1 * mean(x$pupils))
  expect_gt(a$accepted_allocations, 0)
  expect_error(calc_crt_plan_allocate(cl, method = "constrained", seed = 7), "needs at least one number")
  expect_error(calc_crt_plan_allocate(cl, seed = 1.5), "whole-number seed")
  expect_error(calc_crt_plan_allocate(c("A", "A"), seed = 1), "distinct")
  expect_error(calc_crt_plan_allocate(cl, strata = c("a", "b"), seed = 1), "one stratum label")
})

test_that("the methods paragraph says each step", {
  r <- calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05, loss_people = 0.1, loss_clusters = 0.05)
  cl <- paste("School", 1:12)
  a <- calc_crt_plan_allocate(cl, covariates = data.frame(pupils = seq(100, 650, 50)), method = "constrained", seed = 7)
  txt <- crt_plan_methods_text(r, a, recruit = "random", consent = "after", source = "an earlier trial")
  for (s in c("from 30% in the control arm to 20%", "291 participants per arm", "design effect is 1.95", "30 clusters per arm",
              "one extra cluster per arm", "32 clusters per arm \\(64 in all\\)", "23 people recruited", "constrained randomization",
              "best balanced on pupils", "seed 7", "simple random sample", "consent after it", "an earlier trial", "CONSORT"))
    expect_match(txt, s)
  # without the optional steps: placeholders, and no loss sentence
  t2 <- crt_plan_methods_text(calc_crt_plan("continuous", delta = 0.3, sd = 1, m = 15, icc = 0.02))
  expect_match(t2, "\\[source of the ICC\\]"); expect_match(t2, "by \\[method\\]")
  expect_false(grepl("Allowing for", t2))
  t3 <- crt_plan_methods_text(r, calc_crt_plan_allocate(cl, n_per_arm = 5, strata = rep(c("U", "R"), 6), choose_first = TRUE, seed = 2))
  expect_match(t3, "drawn at random from a list of 12 eligible clusters, within strata")
  expect_match(t3, "within each stratum")
})

test_that("the page's cluster list: names, numbers with a header line, and [stratum] lines", {
  x <- .crtp_parse_clusters("name, pupils, rate\nA, 100, 50\nB, 200, 60\nC, 150, 55")
  expect_equal(x$labels, c("A", "B", "C"))
  expect_equal(x$covariates, data.frame(pupils = c(100, 200, 150), rate = c(50, 60, 55)))
  expect_null(x$strata)
  y <- .crtp_parse_clusters("[Urban]\nA, 1\nB, 2\n[Rural]\nC, 3\nD, 4")
  expect_equal(y$strata, c("Urban", "Urban", "Rural", "Rural"))
  expect_equal(names(y$covariates), "covariate 1")
  z <- .crtp_parse_clusters("Clinic 1\nClinic 2\n\nClinic 3")
  expect_equal(z$labels, paste("Clinic", 1:3)); expect_null(z$covariates)
  expect_error(.crtp_parse_clusters(""), "one per line")
  expect_error(.crtp_parse_clusters("A, 1\nA, 2"), "listed twice")
  expect_error(.crtp_parse_clusters("A, 1\nB"), "same number of values")
  expect_error(.crtp_parse_clusters("A, 1\nB, x\nC, 3"), "Line 2")
  expect_error(.crtp_parse_clusters("A\n[S]\nB"), "before the first cluster")
  # the example list has 70 schools, more than the default plan's 60
  ex <- .crtp_parse_clusters(.crtp_example_clusters)
  expect_equal(length(ex$labels), 70L); expect_equal(names(ex$covariates), c("pupils", "pass rate"))
})
