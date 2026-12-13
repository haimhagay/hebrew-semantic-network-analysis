# Word-score estimates and sampling-aware pointwise confidence intervals.
# References: Monroe et al. (2008), doi:10.1093/pan/mpn018;
# https://search.r-project.org/CRAN/refmans/tidylo/html/bind_log_odds.html
# https://stat.ethz.ch/R-manual/R-devel/library/boot/html/boot.html
# https://stat.ethz.ch/R-manual/R-devel/library/stats/html/p.adjust.html
# Analytic p-values below use the independent-token approximation. Resampling
# does NOT change those p-values into cluster-aware or paired hypothesis tests.

sna_counts <- function(x, label) {
  if (length(dim(x)) != 2L || is.null(colnames(x)) ||
      anyNA(colnames(x)) || any(!nzchar(colnames(x))) || anyDuplicated(colnames(x))) {
    stop(label, " must be a count matrix with unique, non-empty term names.")
  }
  values <- if (methods::is(x, "sparseMatrix")) x@x else as.numeric(x)
  if (any(!is.finite(values)) || any(values < 0) || any(values != floor(values))) {
    stop(label, " must contain finite non-negative integer token counts.")
  }
  stats::setNames(as.numeric(Matrix::colSums(x)), colnames(x))
}

# Priors: "informative" uses the full pooled counts as pseudo-counts (tidylo
# style). Its prior is as large as the data, which shrinks estimates and makes
# z very conservative (null sd(z) ~ 0.6 in simulation). "informative_scaled"
# follows Monroe et al. (2008): alpha_w = alpha0 * pooled share of w, so the
# prior adds alpha0 pseudo-tokens in total; alpha0 = 1000 gives null z spread
# comparable to the uniform prior while keeping the empirical shrinkage.
sna_prior_counts <- function(pooled, prior, alpha = .5, prior_scale = 1000) {
  switch(prior,
    informative = pmax(pooled, alpha),
    informative_scaled = {
      if (length(prior_scale) != 1L || !is.finite(prior_scale) || prior_scale <= 0) stop("Prior strength alpha0 must be positive.")
      pmax(prior_scale * pooled / sum(pooled), .01)
    },
    uniform = rep(alpha, length(pooled)),
    stop("Unknown prior: ", prior))
}

sna_log_odds_counts <- function(countsA, countsB, alpha = .5,
                                 prior = c("informative", "uniform", "informative_scaled"), prior_counts = NULL,
                                 prior_scale = 1000) {
  prior <- match.arg(prior)
  if (length(alpha) != 1L || !is.finite(alpha) || alpha <= 0) stop("alpha must be positive and finite.")
  if (length(countsA) < 2L || !identical(names(countsA), names(countsB))) stop("A fixed vocabulary of at least two aligned terms is required.")
  nA <- sum(countsA); nB <- sum(countsB)
  if (!is.finite(nA) || !is.finite(nB) || nA <= 0 || nB <= 0) {
    stop("Log-odds requires non-empty token counts in both groups.")
  }
  if (is.null(prior_counts)) prior_counts <- sna_prior_counts(countsA + countsB, prior, alpha, prior_scale)
  if (length(prior_counts) != length(countsA) || any(!is.finite(prior_counts)) || any(prior_counts <= 0)) {
    stop("Dirichlet prior counts must be positive, finite and aligned with the vocabulary.")
  }
  a0 <- sum(prior_counts)
  denominatorA <- (nA - countsA) + (a0 - prior_counts)
  denominatorB <- (nB - countsB) + (a0 - prior_counts)
  if (any(!is.finite(c(denominatorA, denominatorB))) || any(c(denominatorA, denominatorB) <= 0)) {
    stop("Log-odds has a non-positive or non-finite complement denominator.")
  }
  delta <- log(countsA + prior_counts) - log(denominatorA) -
    log(countsB + prior_counts) + log(denominatorB)
  # Eliminate cancellation error when groups are exactly identical.
  if (identical(as.numeric(countsA), as.numeric(countsB))) delta[] <- 0
  variance <- 1 / (countsA + prior_counts) + 1 / (countsB + prior_counts)
  z <- delta / sqrt(variance)
  if (any(!is.finite(c(delta, z)))) stop("Log-odds produced non-finite estimates.")
  list(logratio = unname(delta), z = unname(z), prior_counts = stats::setNames(prior_counts, names(countsA)))
}

sna_aligned_counts <- function(dfmA, dfmB) {
  a <- sna_counts(dfmA, "Group A"); b <- sna_counts(dfmB, "Group B")
  terms <- union(names(a), names(b))
  a <- a[terms]; b <- b[terms]; a[is.na(a)] <- 0; b[is.na(b)] <- 0
  names(a) <- names(b) <- terms
  observed <- a + b > 0
  if (sum(observed) < 2L) stop("Log-odds needs at least two observed terms.")
  list(A = a[observed], B = b[observed], terms = terms[observed])
}

sna_compute_log_odds <- function(dfmA, dfmB, alpha = .5, prior = c("informative", "uniform", "informative_scaled"),
                                 prior_scale = 1000) {
  prior <- match.arg(prior)
  counts <- sna_aligned_counts(dfmA, dfmB)
  estimate <- sna_log_odds_counts(counts$A, counts$B, alpha, prior, prior_scale = prior_scale)
  p <- 2 * stats::pnorm(-abs(estimate$z))
  q <- stats::p.adjust(p, method = "BH")
  out <- tibble::tibble(term = counts$terms, logratio = estimate$logratio,
                       z = estimate$z, score = estimate$z, sign = sign(estimate$logratio),
                       p_value = p, p_fdr = q, sig_fdr = q < .05)
  out <- out[order(-abs(out$score), out$term), ]
  attr(out, "inference") <- list(
    estimand = "Dirichlet-smoothed token log-odds difference (natural log)",
    analytic_p = "Approximate independent-token z test; not adjusted for pairing, clustering or serial dependence",
    multiple_testing = "BH across all observed terms; depends on valid analytic p-values and BH dependence assumptions",
    prior = prior, prior_floor = if (prior == "informative_scaled") .01 else alpha,
    prior_total = sum(estimate$prior_counts), prior_scale = if (prior == "informative_scaled") prior_scale else NULL,
    prior_counts = estimate$prior_counts,
    vocabulary = counts$terms)
  out
}

sna_complete_ids <- function(ids, n, label, unique_required = FALSE) {
  if (is.null(ids) || length(ids) != n) stop(label, " must contain one ID per document row.")
  ids <- as.character(ids)
  if (anyNA(ids) || any(!nzchar(trimws(ids)))) stop(label, " must be complete and non-empty; unknown sources cannot be pooled.")
  if (unique_required && anyDuplicated(ids)) stop(label, " must uniquely identify the paired rows.")
  ids
}

# Planning and drawing are separate so tests can inspect actual resampled rows.
sna_resampling_plan <- function(dfmA, dfmB, paired = FALSE, cluster_ids_A = NULL,
                                cluster_ids_B = NULL, pair_ids_A = NULL, pair_ids_B = NULL) {
  nA <- nrow(dfmA); nB <- nrow(dfmB)
  if (!nA || !nB) stop("Both groups need document rows.")
  clustered <- !is.null(cluster_ids_A) || !is.null(cluster_ids_B)
  if (paired) {
    if (nA != nB) stop("Paired bootstrap requires equally sized, row-aligned document sets.")
    if (is.null(pair_ids_A) && is.null(pair_ids_B)) {
      pair_ids_A <- rownames(dfmA); pair_ids_B <- rownames(dfmB)
    }
    pa <- sna_complete_ids(pair_ids_A, nA, "Group A pair IDs", TRUE)
    pb <- sna_complete_ids(pair_ids_B, nB, "Group B pair IDs", TRUE)
    if (!identical(pa, pb)) stop("Paired bootstrap requires identical pair IDs in the same row order.")
  }
  if (clustered) {
    a <- sna_complete_ids(cluster_ids_A, nA, "Group A cluster IDs")
    b <- sna_complete_ids(cluster_ids_B, nB, "Group B cluster IDs")
    if (paired && !identical(a, b)) stop("Paired rows must have matching cluster IDs.")
    unitsA <- unique(a); unitsB <- unique(b)
    overlap <- intersect(unitsA, unitsB)
    joint <- length(overlap) > 0L
    if (joint && !setequal(unitsA, unitsB)) {
      stop("Partially overlapping cluster sets require an explicit mixed sampling design. Use disjoint clusters or the same source IDs in both groups; do not rename shared sources to make them independent.")
    }
  } else {
    a <- as.character(seq_len(nA)); b <- as.character(seq_len(nB))
    unitsA <- a; unitsB <- b; joint <- paired
  }
  if (length(unitsA) < 2L || length(unitsB) < 2L) stop("Bootstrap needs at least two independent sampling units in each group.")
  list(idsA = a, idsB = b, unitsA = unitsA, unitsB = unitsB,
       rowsA = split(seq_along(a), factor(a, levels = unitsA)),
       rowsB = split(seq_along(b), factor(b, levels = unitsB)),
       joint = joint, paired = paired, clustered = clustered,
       unit = if (clustered) "source/author cluster" else if (paired) "paired row" else "document row",
       n_units_A = length(unitsA), n_units_B = length(unitsB))
}

# Row lists per unit are precomputed in the plan; the former which() scan per
# drawn unit was quadratic (about 10 s per draw at 20,000 documents).
sna_draw_resample <- function(plan) {
  rowsA <- if (is.null(plan$rowsA)) split(seq_along(plan$idsA), factor(plan$idsA, levels = plan$unitsA)) else plan$rowsA
  rowsB <- if (is.null(plan$rowsB)) split(seq_along(plan$idsB), factor(plan$idsB, levels = plan$unitsB)) else plan$rowsB
  drawnA <- plan$unitsA[sample.int(length(plan$unitsA), length(plan$unitsA), replace = TRUE)]
  drawnB <- if (plan$joint) drawnA else plan$unitsB[sample.int(length(plan$unitsB), length(plan$unitsB), replace = TRUE)]
  list(A = unlist(rowsA[match(drawnA, plan$unitsA)], use.names = FALSE),
       B = unlist(rowsB[match(drawnB, plan$unitsB)], use.names = FALSE))
}

sna_compute_log_odds_with_ci <- function(dfmA, dfmB, alpha = .5, n_bootstrap = 1000,
                                         conf_level = .95, seed = 123, report_progress = NULL,
                                         paired = FALSE, prior = "informative", cluster_ids_A = NULL,
                                         cluster_ids_B = NULL, prior_policy = c("reestimate", "fixed"),
                                         pair_ids_A = NULL, pair_ids_B = NULL, prior_scale = 1000) {
  prior_policy <- match.arg(prior_policy)
  prior <- match.arg(prior, c("informative", "uniform", "informative_scaled"))
  if (length(n_bootstrap) != 1L || !is.finite(n_bootstrap) || n_bootstrap < 2 || n_bootstrap != floor(n_bootstrap)) stop("n_bootstrap must be an integer of at least 2.")
  if (length(conf_level) != 1L || !is.finite(conf_level) || conf_level <= 0 || conf_level >= 1) stop("conf_level must be strictly between 0 and 1.")
  plan <- sna_resampling_plan(dfmA, dfmB, paired, cluster_ids_A, cluster_ids_B, pair_ids_A, pair_ids_B)
  result <- sna_compute_log_odds(dfmA, dfmB, alpha, prior, prior_scale)
  terms <- result$term
  info <- attr(result, "inference")
  fixed_prior <- info$prior_counts[terms]
  if (!is.null(seed)) {
    if (length(seed) != 1L || !is.finite(seed) || seed < 0 || seed > .Machine$integer.max || seed != floor(seed)) stop("seed must be a non-negative integer or NULL.")
    # Keep resampling reproducible without changing the app's other RNG streams.
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
    on.exit(if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
    set.seed(seed)
  }
  # The vocabulary is fixed at the original observed vocabulary. A bootstrap
  # sample may omit a term; its Dirichlet count remains positive (floor alpha).
  # A group with zero total tokens is undefined and aborts the entire run.
  samples <- matrix(NA_real_, nrow = n_bootstrap, ncol = length(terms), dimnames = list(NULL, terms))
  # The inputs were validated by sna_compute_log_odds. A sampled row can
  # appear many times. Count those multiplicities without copying DFM rows.
  prepare <- function(x) {
    m <- if (inherits(x, "dfm")) methods::as(x, "dgCMatrix") else x
    index <- match(terms, colnames(m))
    function(rows) {
      counts <- as.numeric(Matrix::crossprod(m, tabulate(rows, nrow(m))))[index]
      counts[is.na(index)] <- 0
      stats::setNames(counts, terms)
    }
  }
  countA <- prepare(dfmA); countB <- prepare(dfmB)
  for (i in seq_len(n_bootstrap)) {
    draw <- sna_draw_resample(plan)
    samples[i, ] <- tryCatch({
      ca <- countA(draw$A); cb <- countB(draw$B)
      sna_log_odds_counts(ca, cb, alpha, prior, if (prior_policy == "fixed") fixed_prior else NULL, prior_scale)$logratio
    }, error = function(e) stop(sprintf("Bootstrap replicate %d of %d failed: %s No confidence interval was returned; failed draws were not discarded or replaced.", i, n_bootstrap, conditionMessage(e)), call. = FALSE))
    if (!is.null(report_progress) && (i %% 50L == 0L || i == n_bootstrap)) {
      increment <- if (i %% 50L == 0L) 50L else i %% 50L
      report_progress(increment / n_bootstrap, detail = sprintf("Bootstrap sample %d of %d", i, n_bootstrap))
    }
  }
  if (any(!is.finite(samples))) stop("Bootstrap produced non-finite values; no confidence interval was returned.")
  interval <- apply(samples, 2, stats::quantile, probs = c((1 - conf_level) / 2, (1 + conf_level) / 2), names = FALSE)
  result$ci_lower <- interval[1, ]; result$ci_upper <- interval[2, ]
  result$significant <- result$ci_lower > 0 | result$ci_upper < 0
  info$bootstrap <- list(
    method = "pointwise percentile", confidence_level = conf_level,
    multiplicity_correction = "none; these are not simultaneous intervals or BH-adjusted tests",
    resampling_unit = plan$unit, joint = plan$joint, paired = plan$paired,
    n_units_A = plan$n_units_A, n_units_B = plan$n_units_B,
    requested = n_bootstrap, completed = n_bootstrap, invalid = 0L, seed = seed,
    prior_policy = prior_policy, vocabulary_policy = "original observed vocabulary held fixed",
    limitations = "Assumes independent sampling units. Cluster resampling preserves within-source rows; it does not model serial dependence between sources or time periods. Few independent units can yield unreliable intervals.")
  attr(result, "inference") <- info
  result
}
