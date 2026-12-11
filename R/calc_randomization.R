# Study planning: reproducible randomization lists (ROADMAP Track B2, item 14). Base R only.
#
# Methods
#   simple   each participant is assigned independently with probability proportional to the
#            allocation ratio (a coin toss / die roll). Unbiased and unpredictable, but the arm sizes
#            can differ by chance, markedly in small trials (Altman & Bland, BMJ 1999;319:703-704).
#   block    permuted blocks: the list is built from consecutive blocks, each a random permutation of
#            the arm labels repeated in the allocation ratio (block size = a multiple of the sum of
#            the ratio), so the arms are balanced after every complete block. Block sizes may be fixed
#            or drawn at random from several allowed sizes, which makes the next assignment harder to
#            guess in unmasked trials (Matts & Lachin, Control Clin Trials 1988;9:327-344).
#   stratified  an independent permuted-block list for each stratum (e.g. each site, or each
#            sex x age band), so balance holds within every stratum.
# The last block of a list is cut at the requested size, so it may be incomplete and the final
# counts may differ from the ratio by less than one block.
#
# Reproducibility: the list is a deterministic function of the seed. The generator is pinned
# (Mersenne-Twister, "Rejection" sampling, the R >= 3.6 default) inside the call and the user's
# own random-number stream is restored afterwards, so calling this function never disturbs
# other code and the same seed gives the same list on any R >= 3.6. Keep the seed, the method
# and the block sizes with the trial master file; the seed alone does NOT conceal the sequence
# -- keep the list away from the people who recruit (allocation concealment).
#
# There is no package oracle for "the correct list": the unit tests check the defining
# properties instead (exact balance in complete blocks, every permutation of a block equally
# likely, reproducibility, the global stream untouched, long-run arm frequencies).

.rand_with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  suppressWarnings(set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection"))
  force(expr)
}

# set.seed(seed) for the rest of the calling function only: the caller's random-number stream (and generator kinds) are put back
# when that function exits, so a calc_*() function that fixes its own seed for reproducible simulations or quadrature leaves the
# user's stream as it found it. Unlike .rand_with_seed() it keeps the current generator kinds, so results are those of set.seed(seed).
.local_seed <- function(seed, envir = parent.frame()) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  restore <- function() {
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }
  do.call(base::on.exit, list(as.call(list(restore)), add = TRUE), envir = envir)
  set.seed(seed)
}

.rand_block_list <- function(n, arms, ratio, block_sizes) {
  unit <- sum(ratio)
  out <- character(0); blk <- integer(0); bsz <- integer(0)
  b <- 0L
  while (length(out) < n) {
    b <- b + 1L
    size <- block_sizes[sample.int(length(block_sizes), 1L)]
    perm <- sample(rep(arms, times = ratio * (size / unit)))
    out <- c(out, perm); blk <- c(blk, rep(b, size)); bsz <- c(bsz, rep(size, size))
  }
  keep <- seq_len(n)
  list(arm = out[keep], block = blk[keep], block_size = bsz[keep])
}

#' Generate a randomization list
#'
#' @param n Number of participants (per stratum when `strata` is given).
#' @param arms Arm labels (2 to 8, distinct, non-empty).
#' @param ratio Positive whole-number allocation ratio, one per arm (e.g. c(2, 1)).
#' @param method "simple" or "block" (permuted blocks; with `strata`, one independent list per stratum).
#' @param block_sizes Allowed block sizes (multiples of sum(ratio)); one is picked at random for each block.
#' @param strata Optional stratum labels (1 to 40).
#' @param seed Whole-number seed that makes the list reproducible.
#' @return An `ss_result` of flat summary fields; the list itself is in `attr(result, "allocation")`.
#' @examples
#' calc_randomization_list(50, seed = 5)
#' @export
calc_randomization_list <- function(n, arms = c("Intervention", "Control"), ratio = rep(1, length(arms)),
                                    method = c("block", "simple"), block_sizes = NULL, strata = NULL, seed) {
  method <- match.arg(method)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1 || n != round(n)) stop("The number of participants must be a whole number >= 1.")
  if (n > 100000) stop("At most 100,000 participants per list.")
  if (!is.character(arms) || length(arms) < 2 || length(arms) > 8) stop("Give between 2 and 8 arm labels.")
  arms <- trimws(arms)
  if (any(!nzchar(arms)) || anyDuplicated(arms)) stop("Arm labels must be non-empty and distinct.")
  if (!is.numeric(ratio) || length(ratio) != length(arms) || any(is.na(ratio)) || any(ratio < 1) || any(ratio != round(ratio))) {
    stop("The allocation ratio needs one whole number >= 1 for each arm.")
  }
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) || abs(seed) > 2^31 - 1) {
    stop("Give a whole-number seed (it is what makes the list reproducible).")
  }
  if (!is.null(strata)) {
    strata <- trimws(strata)
    if (length(strata) < 1 || length(strata) > 40 || any(!nzchar(strata)) || anyDuplicated(strata)) {
      stop("Give 1 to 40 distinct, non-empty stratum labels.")
    }
  }
  unit <- sum(ratio)
  if (method == "block") {
    if (is.null(block_sizes)) block_sizes <- unit * 2
    if (!is.numeric(block_sizes) || length(block_sizes) < 1 || any(is.na(block_sizes)) ||
        any(block_sizes != round(block_sizes)) || any(block_sizes %% unit != 0) || any(block_sizes < unit)) {
      stop(sprintf("Every block size must be a multiple of %d (the sum of the allocation ratio).", unit))
    }
    block_sizes <- sort(unique(block_sizes))
  }
  groups <- if (is.null(strata)) NA_character_ else strata

  built <- .rand_with_seed(seed, {
    lapply(groups, function(g) {
      if (method == "simple") {
        arm <- arms[sample.int(length(arms), n, replace = TRUE, prob = ratio / unit)]
        list(arm = arm, block = rep(NA_integer_, n), block_size = rep(NA_integer_, n))
      } else {
        .rand_block_list(n, arms, ratio, block_sizes)
      }
    })
  })
  alloc <- do.call(rbind, lapply(seq_along(groups), function(i) {
    b <- built[[i]]
    data.frame(
      stratum = if (is.null(strata)) "All" else groups[i], sequence = seq_len(n),
      id = if (is.null(strata)) sprintf("%04d", seq_len(n)) else sprintf("S%02d-%03d", i, seq_len(n)),
      block = b$block, block_size = b$block_size, arm = b$arm, stringsAsFactors = FALSE)
  }))
  alloc$arm <- factor(alloc$arm, levels = arms)
  rownames(alloc) <- NULL

  counts <- as.integer(table(alloc$arm))
  # largest departure of any arm in any stratum from its expected count
  dev <- max(vapply(groups, function(g) {
    a <- if (is.na(g)) alloc$arm else alloc$arm[alloc$stratum == g]  # g is NA when there are no strata
    max(abs(as.integer(table(a)) - n * ratio / unit))
  }, numeric(1)))
  nblocks <- if (method == "block") sum(vapply(built, function(b) length(unique(b$block)), integer(1))) else NA_integer_
  last_complete <- if (method == "block") all(vapply(built, function(b) {
    nb <- max(b$block); sum(b$block == nb) == b$block_size[length(b$block_size)]
  }, logical(1))) else NA
  out <- list(
    n_total = nrow(alloc), n_per_list = n, n_lists = length(groups), method = method, seed = seed,
    block_sizes = if (method == "block") paste(block_sizes, collapse = ", ") else "none (simple randomization)",
    n_blocks = nblocks, last_block_complete = last_complete,
    max_departure_from_ratio = dev,
    r_version = paste0(R.version$major, ".", R.version$minor)
  )
  for (i in seq_along(arms)) {
    out[[paste0("arm_", i)]] <- arms[i]
    out[[paste0("ratio_arm_", i)]] <- ratio[i]
    out[[paste0("n_arm_", i)]] <- counts[i]
  }
  out$inputs <- list(n = n, arms = paste(arms, collapse = " | "), ratio = paste(ratio, collapse = ":"),
                     method = method, strata = if (is.null(strata)) "none" else paste(strata, collapse = " | "),
                     seed = seed)
  res <- new_ss_result(out)
  attr(res, "allocation") <- alloc
  res
}

# Counts of each arm per stratum (or overall), for display.
randomization_summary_table <- function(result) {
  a <- attr(result, "allocation")
  tb <- as.data.frame.matrix(table(factor(a$stratum, levels = unique(a$stratum)), a$arm))
  tb <- cbind(Stratum = rownames(tb), tb, Total = rowSums(tb))
  rownames(tb) <- NULL
  tb
}

# A paragraph for the methods section / trial master file. Generic wording; it states only what
# the tool did (it does not claim concealment, blinding or who generated the list).
randomization_methods_text <- function(result) {
  inp <- result$inputs
  if (!is.null(result$n_factors)) {
    return(sprintf(paste0("Participants were allocated (arms: %s; %s) by minimization (Pocock and Simon) on %s, using the %s of the arm",
                          " counts%s; the arm that minimized the imbalance was chosen with probability %s, and ties at random. The",
                          " sequence is reproducible from the seed %s (Mersenne-Twister generator; epidemiologysuite). [State who ran the",
                          " minimization, how participants' factors were entered at enrolment, and how assignments were concealed.]"),
                   gsub(" \\| ", ", ", inp$arms), if (length(unique(strsplit(inp$ratio, ":", fixed = TRUE)[[1]])) == 1) "equal allocation" else paste0("ratio ", inp$ratio),
                   gsub(" \\| ", ", ", inp$factors), result$method,
                   if (length(unique(strsplit(inp$weights, ", ", fixed = TRUE)[[1]])) == 1) "" else paste0(" with factor weights ", inp$weights),
                   result$p, result$seed))
  }
  if (!is.null(result$n_accepted)) {
    return(sprintf(paste0("The %d clusters were allocated to %s (%d clusters) and %s (%d) by covariate-constrained randomization",
                          " (Moulton 2004): of the %s %s allocations, the %s with the best balance on %s, by %s balance score of the",
                          " standardized covariates%s, formed the constrained space, and one of them was chosen at random.%s",
                          " The allocation is reproducible from the seed %s (Mersenne-Twister generator;",
                          " epidemiologysuite). [State who ran the randomization, and plan an analysis that accounts for the",
                          " constraint, e.g. adjusting for the balancing covariates or a permutation test over the constrained space.]"),
                   result$n_clusters, result$arm_1, result$n_treated, result$arm_2, result$n_clusters - result$n_treated,
                   format(result$n_checked, big.mark = ","), if (result$simulated) "distinct randomly drawn" else "possible",
                   if (is.na(inp$cutoff)) format(result$n_accepted, big.mark = ",") else sprintf("%s%% (%s)", format(100 * inp$cutoff), format(result$n_accepted, big.mark = ",")),
                   inp$covariates, if (result$metric == "l2") "an l2 (sum of squares)" else "an l1 (sum of absolute values)",
                   if (identical(inp$weights, "equal")) "" else paste0(", weights ", inp$weights),
                   if (result$pairs_always_same + result$pairs_always_apart == 0) " No pair of clusters was always in the same arm or always apart." else
                     sprintf(" [NOTE: %d pair(s) of clusters were always in the same arm and %d always apart; report this, or keep a larger share.]",
                             result$pairs_always_same, result$pairs_always_apart),
                   result$seed))
  }
  if (!is.null(result$n_clusters) && identical(result$design, "stepped_wedge")) {
    return(sprintf(paste0("The %d clusters were randomly allocated to %d sequences of a stepped-wedge design (%s clusters per sequence),",
                          " all starting in the control condition and switching to the intervention one sequence at a time over %d periods.",
                          " The allocation is reproducible from the seed %s (Mersenne-Twister generator; epidemiologysuite). [State who",
                          " generated the allocation and when clusters were told their switch time.]"),
                   result$n_clusters, result$n_sequences, result$clusters_per_sequence, result$n_periods, result$seed))
  }
  if (!is.null(result$n_clusters)) {
    return(sprintf(paste0("The %d clusters were randomly allocated to the arms (%s; %s)%s by computer. The allocation is reproducible",
                          " from the seed %s (Mersenne-Twister generator; epidemiologysuite). [State who generated the allocation and",
                          " whether it was done before or after the clusters were recruited.]"),
                   result$n_clusters, gsub(" \\| ", ", ", inp$arms),
                   if (length(unique(strsplit(inp$ratio, ":", fixed = TRUE)[[1]])) == 1) "equal allocation" else paste0("ratio ", inp$ratio),
                   if (result$n_strata > 1) sprintf(", stratified into %d strata", result$n_strata) else "", result$seed))
  }
  ratio_txt <- if (length(unique(strsplit(inp$ratio, ":", fixed = TRUE)[[1]])) == 1) "equal allocation" else paste0("an allocation ratio of ", inp$ratio)
  arms <- strsplit(inp$arms, " | ", fixed = TRUE)[[1]]
  how <- if (result$method == "simple") {
    "simple (unrestricted) randomization"
  } else if (result$n_lists > 1) {
    sprintf("permuted-block randomization within strata (%s), with block sizes %s chosen at random for each block", gsub(" \\| ", ", ", inp$strata), result$block_sizes)
  } else {
    sprintf("permuted-block randomization with block sizes %s%s", result$block_sizes,
            if (grepl(",", result$block_sizes)) " chosen at random for each block" else "")
  }
  sprintf(paste0("A randomization list for %d participants%s (arms: %s; %s) was generated by computer using %s. The list is reproducible from",
                 " the seed %s (R %s, Mersenne-Twister generator, rejection sampling; epidemiologysuite). [State who generated the list, where the seed, method",
                 " and block sizes are recorded, and how assignments are concealed from those who recruit and assign participants.]"),
          result$n_total, if (result$n_lists > 1) sprintf(" in %d strata of %d each", result$n_lists, result$n_per_list) else "",
          paste(arms, collapse = ", "), ratio_txt, how, result$seed, result$r_version)
}

# ---- WB-06: minimization; cluster and stepped-wedge allocation -----------------------------------------------------
# Minimization (Pocock & Simon, Biometrics 1975;31:103-115; Taves, Clin Pharmacol Ther 1974;15:443-453): participants are
# allocated one at a time in enrolment order. For participant j and each candidate arm k, add j to arm k hypothetically;
# for each factor f take the counts, in every arm, of the earlier participants who share j's level of f (divided by the
# arm's allocation ratio), and measure their spread across arms -- range (max - min) or variance; G_k = sum_f w_f spread_f.
# The arms with the smallest G share probability p; the others share 1 - p; if every arm ties, each is equally likely
# (the rule of the R package Minirand, which is used to check this one). The first participant is allocated at random.
# Cluster allocation: clusters (named) are allocated to arms by random permutations of the arm labels repeated in the
# allocation ratio, within each stratum; the places left over in the strata are filled from one shared stream of such
# permutations (so the arms are balanced in every stratum and overall, each to less than one unit); stepped wedge: the
# clusters are randomly ordered and cut into S sequences of (nearly) equal size, sequence s switching to the
# intervention at the start of period s + 1 of S + 1 periods (Hussey & Hughes, Contemp Clin Trials 2007;28:182-191).

#' Minimization (Pocock-Simon covariate-adaptive allocation)
#'
#' Allocates participants, in the order given, so that the arms stay balanced on several factors at once. See the source
#' header for the rule; it is the one of the R package Minirand.
#'
#' @param factors A data frame (or matrix) of the participants' factor levels, one row per participant in enrolment order,
#'   one column per factor (e.g. sex, age group, site).
#' @param arms Arm labels (2 to 6).
#' @param ratio Allocation ratio, one whole number per arm.
#' @param p Probability of the arm(s) that minimize the imbalance (0.5 to 1; 1 is deterministic minimization, 0.7 to
#'   0.9 is usual).
#' @param method "range" or "variance" of the arm counts.
#' @param weights Optional weight for each factor (default 1).
#' @param seed Whole-number seed (reproducible list).
#' @return An `ss_result` with `n`, `n_factors`, counts per arm (`n_arm_1`, ...), `max_marginal_imbalance` (largest range
#'   of the arm counts within any factor level), `share_preferred` (share of the allocations, after the first, that went
#'   to a minimizing arm when not all tied) and `inputs`; the list, with each arm's imbalance score, is
#'   `attr(result, "allocation")` and the counts per factor level `attr(result, "balance")`.
#' @examples
#' f <- data.frame(sex = c("F", "M", "F", "F", "M", "M"), age = c("<50", "<50", "50+", "<50", "50+", "50+"))
#' calc_randomization_minimization(f, seed = 4)
#' @export
calc_randomization_minimization <- function(factors, arms = c("Intervention", "Control"), ratio = rep(1, length(arms)), p = 0.8,
                                            method = c("range", "variance"), weights = NULL, seed) {
  method <- match.arg(method)
  fx <- as.data.frame(factors, stringsAsFactors = FALSE)
  if (nrow(fx) < 1 || ncol(fx) < 1 || ncol(fx) > 10) stop("Give the participants' levels of 1 to 10 factors, one row per participant.")
  if (nrow(fx) > 5000) stop("At most 5,000 participants.")
  fx[] <- lapply(fx, function(x) trimws(as.character(x)))
  if (anyNA(fx) || any(!nzchar(as.matrix(fx)))) stop("Every participant needs a level for every factor.")
  if (!is.character(arms) || length(arms) < 2 || length(arms) > 6 || anyDuplicated(trimws(arms)) || any(!nzchar(trimws(arms))))
    stop("Give 2 to 6 distinct arm labels.")
  arms <- trimws(arms)
  if (!is.numeric(ratio) || length(ratio) != length(arms) || anyNA(ratio) || any(ratio < 1) || any(ratio != round(ratio)))
    stop("The allocation ratio needs one whole number >= 1 for each arm.")
  if (!is.numeric(p) || length(p) != 1 || is.na(p) || p < 0.5 || p > 1) stop("p must be between 0.5 and 1.")
  if (is.null(weights)) weights <- rep(1, ncol(fx))
  if (!is.numeric(weights) || length(weights) != ncol(fx) || anyNA(weights) || any(weights < 0)) stop("Give one non-negative weight per factor.")
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) || abs(seed) > 2^31 - 1)
    stop("Give a whole-number seed (it is what makes the list reproducible).")
  n <- nrow(fx); K <- length(arms); Fn <- ncol(fx)
  spread <- if (method == "range") function(x) max(x) - min(x) else stats::var
  arm <- integer(n); G <- matrix(NA_real_, n, K); preferred <- rep(NA, n)
  fm <- as.matrix(fx)
  .rand_with_seed(seed, {
    for (j in seq_len(n)) {
      if (j == 1) { arm[1] <- sample.int(K, 1); next }
      prev <- seq_len(j - 1)
      # counts, per factor, of earlier participants with j's level, in each arm
      cnt <- matrix(0, Fn, K)
      for (f in seq_len(Fn)) {
        same <- prev[fm[prev, f] == fm[j, f]]
        cnt[f, ] <- tabulate(arm[same], nbins = K)
      }
      for (k in seq_len(K)) {
        tmp <- cnt; tmp[, k] <- tmp[, k] + 1
        tmp <- sweep(tmp, 2, ratio, "/")
        G[j, k] <- sum(weights * apply(tmp, 1, spread))
      }
      best <- which(abs(G[j, ] - min(G[j, ])) < 1e-12)
      if (length(best) == K) {
        arm[j] <- sample.int(K, 1)
      } else {
        others <- setdiff(seq_len(K), best)
        pr <- numeric(K); pr[best] <- p / length(best); pr[others] <- (1 - p) / length(others)
        arm[j] <- sample.int(K, 1, prob = pr)
        preferred[j] <- arm[j] %in% best
      }
    }
  })
  alloc <- data.frame(sequence = seq_len(n), fx, arm = factor(arms[arm], levels = arms), stringsAsFactors = FALSE, check.names = FALSE)
  for (k in seq_len(K)) alloc[[paste0("imbalance_if_", arms[k])]] <- G[, k]
  bal <- do.call(rbind, lapply(seq_len(Fn), function(f) {
    tb <- table(factor(fm[, f], levels = unique(fm[, f])), alloc$arm)
    data.frame(factor = names(fx)[f], level = rownames(tb), as.data.frame.matrix(tb), check.names = FALSE, stringsAsFactors = FALSE)
  }))
  rownames(bal) <- NULL
  counts <- tabulate(arm, nbins = K)
  out <- list(n = n, n_factors = Fn, method = method, p = p, seed = seed,
              max_marginal_imbalance = max(apply(as.matrix(bal[, arms, drop = FALSE]) %*% diag(1 / ratio, K), 1, function(x) max(x) - min(x))),
              share_preferred = if (all(is.na(preferred))) NA_real_ else mean(preferred, na.rm = TRUE))
  for (k in seq_len(K)) { out[[paste0("arm_", k)]] <- arms[k]; out[[paste0("n_arm_", k)]] <- counts[k] }
  out$inputs <- list(n = n, factors = paste(names(fx), collapse = " | "), arms = paste(arms, collapse = " | "),
                     ratio = paste(ratio, collapse = ":"), p = p, method = method,
                     weights = paste(weights, collapse = ", "), seed = seed)
  res <- new_ss_result(out)
  attr(res, "allocation") <- alloc
  attr(res, "balance") <- bal
  res
}

#' Allocate clusters to arms, or to the sequences of a stepped-wedge trial
#'
#' @param clusters Cluster names (2 to 500, distinct).
#' @param design "parallel" (clusters to arms, within strata if given) or "stepped_wedge" (clusters to sequences).
#' @param arms,ratio Parallel design: arm labels and allocation ratio.
#' @param strata Parallel design: optional stratum label for each cluster (allocation is balanced within each stratum).
#' @param n_sequences Stepped wedge: number of sequences (2 to the number of clusters); there are n_sequences + 1 periods.
#' @param seed Whole-number seed.
#' @return An `ss_result` with `n_clusters`, `design`, counts per arm or `clusters_per_sequence`, `n_periods` and `inputs`;
#'   the allocation is `attr(result, "allocation")` and, for a stepped wedge, the schedule (sequence x period, 1 =
#'   intervention) `attr(result, "schedule")`.
#' @examples
#' calc_randomization_clusters(paste("Clinic", 1:8), seed = 2)
#' calc_randomization_clusters(paste("Ward", 1:9), design = "stepped_wedge", n_sequences = 3, seed = 2)
#' @export
calc_randomization_clusters <- function(clusters, design = c("parallel", "stepped_wedge"), arms = c("Intervention", "Control"),
                                        ratio = rep(1, length(arms)), strata = NULL, n_sequences = 3, seed) {
  design <- match.arg(design)
  clusters <- trimws(as.character(clusters))
  if (length(clusters) < 2 || length(clusters) > 500 || any(!nzchar(clusters)) || anyDuplicated(clusters))
    stop("Give 2 to 500 distinct cluster names.")
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) || abs(seed) > 2^31 - 1)
    stop("Give a whole-number seed (it is what makes the allocation reproducible).")
  m <- length(clusters)
  if (design == "parallel") {
    arms <- trimws(arms)
    if (length(arms) < 2 || length(arms) > 8 || anyDuplicated(arms) || any(!nzchar(arms))) stop("Give 2 to 8 distinct arm labels.")
    if (!is.numeric(ratio) || length(ratio) != length(arms) || anyNA(ratio) || any(ratio < 1) || any(ratio != round(ratio)))
      stop("The allocation ratio needs one whole number >= 1 for each arm.")
    st <- if (is.null(strata)) rep("All", m) else trimws(as.character(strata))
    if (length(st) != m || any(!nzchar(st))) stop("Give one stratum label for each cluster.")
    arm <- character(m)
    .rand_with_seed(seed, {
      # whole ratio units within each stratum; the strata's leftover places are filled from one shared stream of random
      # permutations, so the arms are balanced within every stratum (to less than one unit) and overall as well
      left <- vapply(unique(st), function(s) sum(st == s) %% sum(ratio), 1)
      shared <- unlist(lapply(seq_len(ceiling(sum(left) / sum(ratio))), function(u) sample(rep(arms, ratio))))
      used <- 0
      for (s in unique(st)) {
        idx <- which(st == s)
        whole <- length(idx) %/% sum(ratio)
        pool <- unlist(lapply(seq_len(whole), function(u) sample(rep(arms, ratio))))
        nl <- length(idx) - length(pool)
        if (nl > 0) { pool <- c(pool, shared[used + seq_len(nl)]); used <- used + nl }
        arm[idx[sample.int(length(idx))]] <- pool
      }
    })
    alloc <- data.frame(cluster = clusters, stratum = st, arm = factor(arm, levels = arms), stringsAsFactors = FALSE)
    counts <- as.integer(table(alloc$arm))
    out <- list(n_clusters = m, design = "parallel", n_strata = length(unique(st)), seed = seed)
    for (k in seq_along(arms)) { out[[paste0("arm_", k)]] <- arms[k]; out[[paste0("n_arm_", k)]] <- counts[k] }
    out$inputs <- list(n_clusters = m, arms = paste(arms, collapse = " | "), ratio = paste(ratio, collapse = ":"),
                       strata = if (is.null(strata)) "none" else "given", seed = seed)
    res <- new_ss_result(out)
    attr(res, "allocation") <- alloc
    return(res)
  }
  if (!is.numeric(n_sequences) || length(n_sequences) != 1 || is.na(n_sequences) || n_sequences != round(n_sequences) ||
      n_sequences < 2 || n_sequences > m) stop("The number of sequences must be a whole number from 2 to the number of clusters.")
  S <- n_sequences
  ord <- .rand_with_seed(seed, {
    extra <- if (m %% S > 0) sample.int(S, m %% S) else integer(0)       # which sequences get the extra clusters
    sz <- rep(m %/% S, S); sz[extra] <- sz[extra] + 1L
    list(perm = sample.int(m), sz = sz)
  })
  seqs <- rep(seq_len(S), ord$sz)
  alloc <- data.frame(cluster = clusters[ord$perm], sequence = seqs, starts_intervention_in_period = seqs + 1L,
                      stringsAsFactors = FALSE)
  alloc <- alloc[order(alloc$sequence, match(alloc$cluster, clusters)), ]
  rownames(alloc) <- NULL
  sched <- outer(seq_len(S), seq_len(S + 1), function(s, t) as.integer(t > s))
  dimnames(sched) <- list(paste("Sequence", seq_len(S)), paste("Period", seq_len(S + 1)))
  res <- new_ss_result(list(n_clusters = m, design = "stepped_wedge", n_sequences = S, n_periods = S + 1,
                            clusters_per_sequence = paste(ord$sz, collapse = ", "), seed = seed,
                            inputs = list(n_clusters = m, n_sequences = S, seed = seed)))
  attr(res, "allocation") <- alloc
  attr(res, "schedule") <- sched
  res
}

# ---- WB-13: constrained (covariate-balanced) randomization of clusters ---------------------------------------------
# Moulton LH. Covariate-based constrained randomization of group-randomized trials. Clin Trials 2004;1:297-305; Raab GM,
# Butcher I. Balance in cluster randomized trials. Stat Med 2001;20:351-365; Li F, Lokhnygina Y, Murray DM, Heagerty PJ,
# DeLong ER. An evaluation of constrained randomization for the design and analysis of group-randomized trials. Stat Med
# 2016;35:1565-1579. Every way of choosing the n_treated clusters (or, when there are more than `size`, the distinct ones
# among `size` random draws) gets a balance score: each covariate is standardized over the clusters (categorical ones as
# 0/1 indicators of every level but the first), z_ik = w_k (x_ik - mean_k) / sd_k, and the score is
# B = sum_k (sum_{i treated} z_ik)^2 ("l2") or sum_k |sum_{i treated} z_ik| ("l1"). The allocations with the lowest
# scores -- the best `cutoff` share, or a fixed number -- form the constrained space, and one of them is drawn at random.
# The steps, the seed's use and the scores are those of cvcrand::cvrall() (0.1.1). A valid design needs every pair of
# clusters to be together in some accepted allocations and apart in others; the pairs that are always together or always
# apart, and those together in more than 75% or fewer than 25% of them, are reported.

#' Constrained (covariate-balanced) randomization of clusters
#'
#' Allocates clusters to two arms by restricted randomization: of all the possible allocations, only the best-balanced
#' share on the cluster covariates is kept, and one of them is chosen at random. Equal to cvcrand::cvrall().
#'
#' @param clusters Cluster names (4 to 200, distinct).
#' @param covariates A data frame with one row per cluster; numeric columns are used as they are, other columns as
#'   categories (an indicator for every level but the first).
#' @param n_treated Number of clusters in the first arm (default half, rounded down).
#' @param arms Two arm labels; the first gets `n_treated` clusters.
#' @param metric "l2" (sum of squared standardized differences, default) or "l1" (sum of absolute ones).
#' @param cutoff Share of the best-balanced allocations kept (default 0.1).
#' @param n_schemes Instead of `cutoff`, keep this many of the best-balanced allocations.
#' @param weights Optional weight for each covariate column (a categorical one's weight applies to all its indicators).
#' @param size Above this many possible allocations, `size` random ones are drawn and their distinct ones used (50,000).
#' @param seed Whole-number seed.
#' @return An `ss_result` with `n_clusters`, `n_treated`, the numbers of possible, checked and accepted allocations, the
#'   chosen and cutoff balance scores, `pairs_always_same`, `pairs_always_apart`, `pairs_extreme` and `inputs`; the
#'   allocation is `attr(result, "allocation")`, the covariate balance `attr(result, "balance")`, every checked score
#'   `attr(result, "scores")` and the pairs that threaten validity `attr(result, "pairs")`.
#' @examples
#' x <- data.frame(size = c(120, 340, 95, 410, 260, 180, 75, 300), area = rep(c("urban", "rural"), 4))
#' r <- calc_randomization_constrained(paste("Clinic", 1:8), x, seed = 2026, cutoff = 0.2)
#' attr(r, "allocation")
#' @export
calc_randomization_constrained <- function(clusters, covariates, n_treated = NULL, arms = c("Intervention", "Control"),
                                           metric = c("l2", "l1"), cutoff = 0.1, n_schemes = NULL, weights = NULL,
                                           size = 50000, seed) {
  metric <- match.arg(metric)
  clusters <- trimws(as.character(clusters))
  m <- length(clusters)
  if (m < 4 || m > 200 || any(!nzchar(clusters)) || anyDuplicated(clusters)) stop("Give 4 to 200 distinct cluster names.")
  if (missing(seed) || !is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) || abs(seed) > 2^31 - 1)
    stop("Give a whole-number seed (it is what makes the allocation reproducible).")
  arms <- trimws(arms)
  if (length(arms) != 2 || anyDuplicated(arms) || any(!nzchar(arms))) stop("Constrained randomization here is for two arms: give two distinct labels.")
  if (is.null(n_treated)) n_treated <- m %/% 2
  if (!is.numeric(n_treated) || length(n_treated) != 1 || is.na(n_treated) || n_treated != round(n_treated) || n_treated < 1 || n_treated >= m)
    stop("The number of clusters in the first arm must be a whole number from 1 to one less than the number of clusters.")
  covariates <- as.data.frame(covariates, stringsAsFactors = FALSE)
  if (nrow(covariates) != m || ncol(covariates) < 1) stop("Give one row of covariates for each cluster, with at least one covariate.")
  if (anyNA(covariates)) stop("The covariates have missing values; constrained randomization needs every cluster's values.")
  if (!is.null(weights) && (!is.numeric(weights) || length(weights) != ncol(covariates) || anyNA(weights) || any(weights < 0)))
    stop("Give one weight (0 or more) for each covariate, or none.")
  if (is.null(n_schemes)) {
    if (!is.numeric(cutoff) || length(cutoff) != 1 || is.na(cutoff) || cutoff <= 0 || cutoff >= 1) stop("The cutoff must be a share between 0 and 1.")
  } else if (!is.numeric(n_schemes) || length(n_schemes) != 1 || is.na(n_schemes) || n_schemes != round(n_schemes) || n_schemes < 2) {
    stop("The number of allocations kept must be a whole number of at least 2.")
  }
  if (!is.numeric(size) || length(size) != 1 || is.na(size) || size < 100 || size > 200000) stop("The number of random allocations drawn must be 100 to 200,000.")
  # numeric columns first, then indicators of the categorical ones, as cvcrand builds its matrix
  num <- vapply(covariates, is.numeric, TRUE)
  w <- if (is.null(weights)) NULL else weights[num]
  x <- covariates[, num, drop = FALSE]
  for (j in which(!num)) {
    f <- factor(as.character(covariates[[j]]))
    if (nlevels(f) < 2) stop(sprintf("The covariate '%s' has the same value for every cluster.", names(covariates)[j]))
    d <- stats::model.matrix(~ f)[, -1, drop = FALSE]
    colnames(d) <- paste0(names(covariates)[j], ": ", levels(f)[-1])
    x <- cbind(x, d)
    if (!is.null(weights)) w <- c(w, rep(weights[j], ncol(d)))
  }
  x <- as.matrix(x)
  sds <- apply(x, 2, stats::sd)
  if (any(sds == 0)) stop(sprintf("The covariate '%s' has the same value for every cluster.", colnames(x)[sds == 0][1]))
  z <- (x - matrix(colMeans(x), m, ncol(x), byrow = TRUE))
  z <- if (is.null(w)) z / matrix(sds, m, ncol(x), byrow = TRUE) else z * matrix(w, m, ncol(x), byrow = TRUE) / matrix(sds, m, ncol(x), byrow = TRUE)
  n_possible <- choose(m, n_treated)
  out <- .rand_with_seed(seed, {
    if (n_possible <= size) {
      emr <- t(utils::combn(m, n_treated))
      pmt <- matrix(0, nrow(emr), m); pmt[cbind(rep(seq_len(nrow(emr)), n_treated), as.vector(emr))] <- 1
      sim <- FALSE
    } else {
      pmt <- matrix(0, size, m)
      for (s in seq_len(size)) pmt[s, sample(1:m, n_treated)] <- 1
      pmt <- unique(pmt)
      sim <- TRUE
    }
    sc <- pmt %*% z
    bl <- if (metric == "l2") apply(sc^2, 1, sum) else apply(abs(sc), 1, sum)
    R <- nrow(pmt)
    cho <- if (is.null(n_schemes)) round(R * cutoff) else n_schemes
    if (!is.null(n_schemes) && n_schemes >= R) stop("Keep fewer allocations than were checked.")
    if (cho < 2) stop("Fewer than 2 allocations pass this cutoff; keep a larger share.")
    subid <- order(bl)[1:cho]
    rw <- sample(subid, 1)
    list(pmt = pmt, bl = bl, R = R, cho = cho, subid = subid, rw = rw, sim = sim)
  })
  q <- out$pmt[out$subid, , drop = FALSE]
  same <- (crossprod(q) + crossprod(1 - q)) / out$cho
  pr <- which(upper.tri(same), arr.ind = TRUE)
  pr <- pr[order(pr[, 1], pr[, 2]), , drop = FALSE]
  frac <- same[pr]
  pairs <- data.frame(cluster_1 = clusters[pr[, 1]], cluster_2 = clusters[pr[, 2]], share_same_arm = frac, stringsAsFactors = FALSE)
  pairs <- pairs[frac >= 0.75 | frac <= 0.25, , drop = FALSE]
  rownames(pairs) <- NULL
  chosen <- out$pmt[out$rw, ] == 1
  alloc <- data.frame(cluster = clusters, arm = factor(ifelse(chosen, arms[1], arms[2]), levels = arms), stringsAsFactors = FALSE)
  bal <- data.frame(covariate = colnames(x), mean_1 = colMeans(x[chosen, , drop = FALSE]), mean_2 = colMeans(x[!chosen, , drop = FALSE]),
                    sd = sds, stringsAsFactors = FALSE)
  bal$std_difference <- (bal$mean_1 - bal$mean_2) / bal$sd
  names(bal)[2:3] <- paste("mean,", arms)
  rownames(bal) <- NULL
  res <- new_ss_result(list(
    n_clusters = m, n_treated = n_treated, arm_1 = arms[1], arm_2 = arms[2], metric = metric,
    n_possible = n_possible, n_checked = out$R, n_accepted = out$cho, share_accepted = out$cho / out$R, simulated = out$sim,
    score_chosen = out$bl[out$rw], score_cutoff = out$bl[out$subid[out$cho]], score_min = min(out$bl), score_median = stats::median(out$bl),
    max_abs_std_difference = max(abs(bal$std_difference)),
    pairs_always_same = sum(frac == 1), pairs_always_apart = sum(frac == 0), pairs_extreme = sum(frac >= 0.75 | frac <= 0.25),
    seed = seed,
    inputs = list(n_clusters = m, n_treated = n_treated, arms = paste(arms, collapse = " | "), covariates = paste(names(covariates), collapse = ", "),
                  metric = metric, cutoff = if (is.null(n_schemes)) cutoff else NA, n_schemes = if (is.null(n_schemes)) "share" else n_schemes,
                  weights = if (is.null(weights)) "equal" else paste(weights, collapse = ", "), size = size, seed = seed)))
  attr(res, "allocation") <- alloc
  attr(res, "balance") <- bal
  attr(res, "scores") <- out$bl
  attr(res, "pairs") <- pairs
  res
}
