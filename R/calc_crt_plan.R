# Cluster Trial Plan (FIELD-09, 11 Dec 2026): the step-by-step plan of the Survey Sampling Plan, for a two-arm parallel cluster
# randomized trial. Nothing new is estimated here: the clusters per arm are calc_crt()'s (Rutterford, Copas & Eldridge 2015, ICC
# route, the design effect 1 + ((CV^2 + 1) m - 1) rho of Eldridge, Ashby & Kerry 2006), and the allocation is
# calc_randomization_clusters() (balanced, within strata) or calc_randomization_constrained() (covariate-constrained, Moulton
# 2004). This file adds the steps around them:
#
#   people lost within clusters (r)     recruit m_r = ceil(m / (1 - r)) per cluster so that m are analyzed
#   whole clusters lost (q)             randomize c_r = ceil(c / (1 - q)) per arm so that c per arm are analyzed
#   clusters available (K, both arms)   when 2 c_r > K, the smallest whole m (up to 100,000) that needs no more than K; none when
#                                       even very large clusters cannot do it (c falls towards n_ind rho (1 + CV^2) / ... as m grows)
#   choosing the clusters first         when the list has more clusters than 2 c_r, the clusters to randomize may first be drawn at
#                                       random (within strata in proportion to their size in the list), with the seed
#
# and the methods paragraph (items of the CONSORT extension for cluster trials: Campbell, Piaggio, Elbourne & Altman 2012).

#' Cluster randomized trial plan: individuals, design effect, clusters per arm, recruitment
#'
#' The numbers of a two-arm parallel cluster randomized trial in the order they are decided: the sample size per arm if
#' individuals were randomized, the design effect for `m` people analyzed per cluster, the clusters per arm
#' ([calc_crt()]), then the clusters to randomize and the people to recruit in each to allow for losses.
#'
#' @param outcome "binary" or "continuous".
#' @param p1,p2 Binary outcome: the proportions in the control and intervention arms.
#' @param delta,sd Continuous outcome: the difference in means and the SD of the outcome.
#' @param alpha Two-sided significance level.
#' @param power Desired power.
#' @param m People analyzed per cluster (mean).
#' @param icc Intracluster correlation, \[0, 1).
#' @param cv_size Coefficient of variation of the cluster sizes (0 = all the same).
#' @param add_one Add one cluster per arm for a small number of clusters (NULL = when fewer than 30 per arm).
#' @param loss_people Share of the people recruited in a cluster who are not analyzed (refusal, loss to follow-up), \[0, 1).
#' @param loss_clusters Share of the randomized clusters expected to drop out entirely, \[0, 1).
#' @param clusters_available Optional: the number of clusters that could take part (both arms together).
#' @return An `ss_result` with `clusters_per_arm` (to randomize), `clusters_per_arm_analyzed`, `clusters_total`,
#'   `people_per_cluster` (to recruit), `people_analyzed_per_arm`, `people_recruited_total`, `n_individual_per_arm`,
#'   `design_effect`, `added_one`, and, when `clusters_available` is given, `clusters_short` and `m_needed`.
#' @examples
#' calc_crt_plan("binary", p1 = 0.3, p2 = 0.2, m = 20, icc = 0.05, loss_people = 0.1)
#' calc_crt_plan("continuous", delta = 0.3, sd = 1, m = 15, icc = 0.02, clusters_available = 30)
#' @export
calc_crt_plan <- function(outcome = c("binary", "continuous"), p1 = NULL, p2 = NULL, delta = NULL, sd = NULL, alpha = 0.05,
                          power = 0.8, m, icc, cv_size = 0, add_one = NULL, loss_people = 0, loss_clusters = 0,
                          clusters_available = NULL) {
  outcome <- match.arg(outcome)
  for (nm in c("loss_people", "loss_clusters")) {
    x <- get(nm)
    if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 0 || x >= 1) stop(nm, " must be a single number from 0 up to (but not including) 1, e.g. 0.1 for 10%.")
  }
  if (!is.numeric(m) || length(m) != 1 || is.na(m) || m < 1 || m != round(m)) stop("m, the people analyzed per cluster, must be a whole number of at least 1.")
  base <- calc_crt(outcome, "icc", cluster_size = m, icc = icc, cv_size = cv_size, delta = delta, sd = sd, p1 = p1, p2 = p2,
                   alpha = alpha, power = power, add_one = add_one)
  c_an <- base$clusters_per_arm
  c_r <- as.integer(ceiling(round(c_an / (1 - loss_clusters), 8)))
  m_r <- as.integer(ceiling(round(m / (1 - loss_people), 8)))
  out <- list(clusters_per_arm = c_r, clusters_per_arm_analyzed = c_an, clusters_total = 2L * c_r, people_per_cluster = m_r,
              people_analyzed_per_arm = as.integer(c_an * m), people_recruited_total = as.integer(2L * c_r * m_r),
              n_individual_per_arm = base$individual_per_arm, design_effect = base$design_effect, added_one = isTRUE(base$inputs$add_one))
  notes <- character(0)
  if (!is.null(clusters_available)) {
    if (!is.numeric(clusters_available) || length(clusters_available) != 1 || is.na(clusters_available) || clusters_available < 4 ||
        clusters_available != round(clusters_available)) stop("clusters_available must be a whole number of at least 4 (both arms together).")
    out$clusters_short <- as.integer(max(0, 2L * c_r - clusters_available))
    out$m_needed <- NA_integer_
    if (out$clusters_short > 0) {
      need <- function(mm) {
        cc <- calc_crt(outcome, "icc", cluster_size = mm, icc = icc, cv_size = cv_size, delta = delta, sd = sd, p1 = p1, p2 = p2,
                       alpha = alpha, power = power, add_one = add_one)$clusters_per_arm
        2L * as.integer(ceiling(round(cc / (1 - loss_clusters), 8)))
      }
      # the clusters needed fall as m grows (to a floor set by the ICC): the smallest m that fits, by doubling then bisection
      hi <- m; lim <- 1e5
      while (hi < lim && need(hi) > clusters_available) hi <- min(lim, hi * 2)
      if (need(hi) <= clusters_available) {
        lo <- m
        while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (need(mid) <= clusters_available) hi <- mid else lo <- mid }
        out$m_needed <- as.integer(hi)
        notes <- c(notes, sprintf(paste("Only %d clusters can take part, and the plan needs %d. With %d people analyzed per cluster instead of %d,",
                                        "%d clusters are enough (at the same ICC); otherwise the trial has less power than planned."),
                                  as.integer(clusters_available), 2L * c_r, out$m_needed, as.integer(m), need(out$m_needed)))
      } else {
        notes <- c(notes, sprintf(paste("Only %d clusters can take part, and the plan needs %d. No cluster size makes up for it: with an ICC of %s",
                                        "the clusters, not the people in them, limit the power. Find more clusters, or plan for a larger difference."),
                                  as.integer(clusters_available), 2L * c_r, format(icc)))
      }
    }
  }
  if (isTRUE(out$added_one)) notes <- c(notes, "One cluster per arm was added because there are few clusters (fewer than 30 per arm).")
  if (c_an < 4) notes <- c(notes, "Fewer than 4 clusters per arm: the analysis rests on very few clusters; consider more, smaller clusters if the ICC allows it.")
  out$notes <- notes
  out$inputs <- c(base$inputs[c("outcome", "p1", "p2", "delta", "sd", "alpha", "power", "icc", "cv_size")],
                  list(m = m, add_one = out$added_one, loss_people = loss_people, loss_clusters = loss_clusters,
                       clusters_available = clusters_available))
  out$inputs <- Filter(Negate(is.null), out$inputs)
  new_ss_result(out)
}

#' Cluster randomized trial plan: allocate the clusters to the two arms
#'
#' Randomizes a list of clusters to two arms with [calc_randomization_clusters()] (balanced, within strata if given) or
#' [calc_randomization_constrained()] (only the best-balanced allocations on the cluster covariates are kept). When the
#' list holds more clusters than the trial needs and `choose_first = TRUE`, the clusters to randomize are first drawn at random
#' from it (within strata, in proportion to the strata's share of the list).
#'
#' @param clusters Cluster names (distinct).
#' @param n_per_arm Optional: clusters per arm the plan needs (from [calc_crt_plan()]).
#' @param covariates Optional data frame, one row per cluster, for constrained randomization (and the balance table).
#' @param strata Optional stratum label for each cluster.
#' @param method "balanced" or "constrained".
#' @param arms Two arm labels.
#' @param choose_first Draw `2 * n_per_arm` clusters at random from the list before randomizing (when it has more).
#' @param cutoff Constrained randomization: share of the best-balanced allocations kept.
#' @param seed Whole-number seed.
#' @return An `ss_result` with `n_listed`, `n_randomized`, `n_arm_1`, `n_arm_2`, `method`, `seed`, `shortfall`; the allocation is
#'   `attr(result, "allocation")` (cluster, stratum, covariates, arm) and the covariate means by arm `attr(result, "balance")`.
#' @examples
#' cl <- paste("School", 1:12)
#' calc_crt_plan_allocate(cl, n_per_arm = 5, choose_first = TRUE, seed = 7)
#' x <- data.frame(pupils = c(320, 410, 150, 600, 280, 390, 220, 510, 330, 270, 460, 190))
#' attr(calc_crt_plan_allocate(cl, covariates = x, method = "constrained", seed = 7), "allocation")
#' @export
calc_crt_plan_allocate <- function(clusters, n_per_arm = NULL, covariates = NULL, strata = NULL, method = c("balanced", "constrained"),
                                   arms = c("Intervention", "Control"), choose_first = FALSE, cutoff = 0.1, seed) {
  method <- match.arg(method)
  clusters <- trimws(as.character(clusters))
  K <- length(clusters)
  if (K < 2 || any(!nzchar(clusters)) || anyDuplicated(clusters)) stop("Give at least 2 distinct cluster names.")
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) || abs(seed) > 2^31 - 1)
    stop("Give a whole-number seed (it is what makes the allocation reproducible).")
  if (!is.null(strata) && (length(strata) != K || any(!nzchar(trimws(as.character(strata)))))) stop("Give one stratum label for each cluster.")
  if (!is.null(covariates)) {
    covariates <- as.data.frame(covariates, stringsAsFactors = FALSE)
    if (nrow(covariates) != K || ncol(covariates) < 1) stop("Give one row of covariates for each cluster.")
  }
  if (!is.null(n_per_arm) && (!is.numeric(n_per_arm) || length(n_per_arm) != 1 || is.na(n_per_arm) || n_per_arm < 1 || n_per_arm != round(n_per_arm)))
    stop("n_per_arm must be a whole number of at least 1.")
  keep <- seq_len(K)
  need <- if (is.null(n_per_arm)) NA_integer_ else as.integer(2 * n_per_arm)
  if (isTRUE(choose_first) && !is.na(need) && K > need) {
    st <- if (is.null(strata)) rep("All", K) else as.character(strata)
    keep <- .rand_with_seed(seed, {
      # a share of `need` for each stratum in proportion to its clusters (largest remainders), then a simple random sample in each
      grp <- split(seq_len(K), factor(st, levels = unique(st)))
      quota <- need * lengths(grp) / K
      q <- floor(quota); left <- need - sum(q)
      if (left > 0) q[order(quota - q, decreasing = TRUE)[seq_len(left)]] <- q[order(quota - q, decreasing = TRUE)[seq_len(left)]] + 1
      sort(unlist(lapply(seq_along(grp), function(g) { ix <- grp[[g]]; if (q[g] >= length(ix)) ix else ix[sample.int(length(ix), q[g])] })))
    })
  }
  cl <- clusters[keep]
  st <- if (is.null(strata)) NULL else trimws(as.character(strata))[keep]
  cv <- if (is.null(covariates)) NULL else covariates[keep, , drop = FALSE]
  if (method == "balanced") {
    r <- calc_randomization_clusters(cl, design = "parallel", arms = arms, strata = st, seed = seed)
    a <- attr(r, "allocation")
    arm <- as.character(a$arm)
  } else {
    if (is.null(cv)) stop("Constrained randomization needs at least one number for each cluster (its size, or a baseline value).")
    cvx <- cv
    if (!is.null(st) && length(unique(st)) > 1) cvx$stratum <- st
    r <- calc_randomization_constrained(cl, cvx, arms = arms, cutoff = cutoff, seed = seed)
    a <- attr(r, "allocation")
    arm <- as.character(a$arm[match(cl, a$cluster)])
  }
  alloc <- data.frame(cluster = cl, stringsAsFactors = FALSE)
  if (!is.null(st)) alloc$stratum <- st
  if (!is.null(cv)) alloc <- cbind(alloc, cv)
  alloc$arm <- factor(arm, levels = arms)
  bal <- NULL
  if (!is.null(cv)) {
    num <- names(cv)[vapply(cv, is.numeric, logical(1))]
    if (length(num)) bal <- data.frame(covariate = num, t(vapply(num, function(v) vapply(arms, function(g) mean(cv[[v]][arm == g]), 0), numeric(2))),
                                       check.names = FALSE, row.names = NULL)
  }
  n1 <- sum(arm == arms[1]); n2 <- sum(arm == arms[2])
  out <- list(n_listed = K, n_randomized = length(cl), n_arm_1 = n1, n_arm_2 = n2, arm_1 = arms[1], arm_2 = arms[2], method = method,
              seed = seed, shortfall = if (is.na(need)) 0L else as.integer(max(0, need - length(cl))))
  if (method == "constrained") { out$accepted_allocations <- r$n_accepted; out$checked_allocations <- r$n_checked }
  notes <- character(0)
  if (out$shortfall > 0) notes <- c(notes, sprintf("The list has %d clusters and the plan needs %d: %d short.", length(cl), need, out$shortfall))
  if (!is.na(need) && K > need && !isTRUE(choose_first)) notes <- c(notes, sprintf("All %d clusters listed are randomized (the plan needs %d): the trial has more power than planned.", K, need))
  if (method == "constrained" && !is.null(r$notes)) notes <- c(notes, r$notes)
  out$notes <- notes
  out$inputs <- list(n_listed = K, n_per_arm = n_per_arm, method = method, arms = paste(arms, collapse = " | "),
                     strata = if (is.null(strata)) "none" else "given", choose_first = isTRUE(choose_first), seed = seed)
  out$inputs <- Filter(Negate(is.null), out$inputs)
  res <- new_ss_result(out)
  attr(res, "allocation") <- alloc
  attr(res, "balance") <- bal
  res
}

# How the people in a cluster are found, and how consent is sought (the methods paragraph's wording)
crt_plan_recruit_rules <- list(
  all = list(label = "Everyone eligible in the cluster", text = "all eligible people are invited"),
  random = list(label = "A random sample from the cluster's register", text = "a simple random sample of eligible people is drawn from the cluster's register"),
  consecutive = list(label = "Consecutive eligible attenders", text = "consecutive eligible people attending the cluster's facility are invited until the number is reached")
)
crt_plan_consent_rules <- list(
  individual = list(label = "Individual informed consent before randomization of the clusters",
                    text = "individual informed consent is sought before the clusters are randomized"),
  after = list(label = "Cluster permission, then individual consent after randomization",
               text = "the cluster's gatekeeper agrees to take part before randomization, and individuals are asked for consent after it (recruiters who know the allocation can bias recruitment: the eligibility rules are fixed beforehand)"),
  waiver = list(label = "Cluster permission only (consent waived for a cluster-level intervention)",
                text = "the cluster's gatekeeper agrees to take part; individual consent is waived for the cluster-level intervention, with the approval of the ethics committee")
)

#' The methods paragraph of a cluster trial plan
#' @param plan The result of calc_crt_plan().
#' @param alloc The result of calc_crt_plan_allocate(), or NULL.
#' @param recruit,consent Names of crt_plan_recruit_rules and crt_plan_consent_rules, or NULL.
#' @param source Where the ICC comes from (free text), or "".
#' @noRd
crt_plan_methods_text <- function(plan, alloc = NULL, recruit = NULL, consent = NULL, source = "") {
  i <- plan$inputs
  f <- function(x, d = 3) format(signif(x, d), trim = TRUE)
  pc <- function(x) paste0(f(100 * x), "%")
  effect <- if (i$outcome == "binary") sprintf("a change in the proportion from %s in the control arm to %s in the intervention arm", pc(i$p1), pc(i$p2))
            else sprintf("a difference in means of %s (SD %s)", f(i$delta), f(i$sd))
  s <- c(
    sprintf(paste("Sample size. To detect %s with %s power at a two-sided significance level of %s, %d participants per arm would be",
                  "needed if individuals were randomized."), effect, pc(i$power), f(i$alpha), as.integer(plan$n_individual_per_arm)),
    sprintf(paste("With %d participants analyzed per cluster, an intracluster correlation of %s%s%s, the design effect is %s",
                  "(Eldridge, Ashby & Kerry 2006), giving %d clusters per arm%s (Rutterford, Copas & Eldridge 2015)."),
            as.integer(i$m), f(i$icc), if (nzchar(source)) paste0(" (", source, ")") else " [source of the ICC]",
            if (i$cv_size > 0) sprintf(" and a coefficient of variation of cluster size of %s", f(i$cv_size)) else "",
            f(plan$design_effect, 4), as.integer(plan$clusters_per_arm_analyzed),
            if (isTRUE(plan$added_one)) ", including one extra cluster per arm because the clusters are few" else ""),
    if (i$loss_clusters > 0 || i$loss_people > 0)
      sprintf("Allowing for %s, %d clusters per arm (%d in all) will be randomized and %d people recruited in each (%s in all).",
              paste(c(if (i$loss_clusters > 0) sprintf("%s of clusters dropping out", pc(i$loss_clusters)),
                      if (i$loss_people > 0) sprintf("%s of participants not analyzed", pc(i$loss_people))), collapse = " and "),
              as.integer(plan$clusters_per_arm), as.integer(plan$clusters_total), as.integer(plan$people_per_cluster),
              format(plan$people_recruited_total, big.mark = ",")),
    if (!is.null(alloc)) {
      a <- alloc
      how <- if (a$method == "constrained") sprintf(paste("by constrained randomization: of the possible allocations, the %s best balanced on %s",
                                                          "were kept and one of them was drawn at random (Moulton 2004)"),
                                                    format(a$accepted_allocations, big.mark = ","),
                                                    paste(setdiff(names(attr(a, "allocation")), c("cluster", "stratum", "arm")), collapse = ", "))
             else if (!identical(a$inputs$strata, "none")) "in balanced random order within each stratum" else "in balanced random order"
      c(if (isTRUE(a$inputs$choose_first) && a$n_listed > a$n_randomized)
          sprintf("The %d clusters were drawn at random from a list of %d eligible clusters%s.", as.integer(a$n_randomized), as.integer(a$n_listed),
                  if (!identical(a$inputs$strata, "none")) ", within strata in proportion to their size" else ""),
        sprintf(paste("Randomization. The %d clusters will be allocated to %s (%d) and %s (%d) %s, with a computer-generated sequence",
                      "(seed %s) produced by [name] who is not involved in recruitment; all clusters are randomized at once, after they have",
                      "agreed to take part."), as.integer(a$n_randomized), a$arm_1, as.integer(a$n_arm_1), a$arm_2, as.integer(a$n_arm_2), how,
                format(a$seed, scientific = FALSE)))
    } else "Randomization. The clusters will be allocated to the two arms by [method], by [name] who is not involved in recruitment.",
    if (!is.null(recruit) || !is.null(consent))
      paste0("Participants. In each cluster, ", paste(c(if (!is.null(recruit)) crt_plan_recruit_rules[[recruit]]$text,
                                                         if (!is.null(consent)) crt_plan_consent_rules[[consent]]$text), collapse = "; "), "."),
    paste("Analysis. The outcome will be compared between arms with an analysis that accounts for clustering (a mixed-effects model or",
          "generalized estimating equations, or a cluster-level analysis when there are fewer than about 15 clusters per arm), and the",
          "ICC observed will be reported (Campbell et al. 2012, CONSORT extension for cluster randomised trials).")
  )
  paste(Filter(Negate(is.null), s), collapse = " ")
}
