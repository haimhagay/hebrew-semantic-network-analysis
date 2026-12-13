# Centrality measures, their stability under case dropping, rank intervals,
# and the community resolution profile. Pure functions (no Shiny).

sna_centrality_names <- c("Degree", "Strength", "Betweenness", "Eigenvector", "PageRank", "Harmonic")

# The same definitions as the network build: weights are similarities;
# path-based measures use the chosen distance transform.
sna_centralities <- function(g, distance_transform = "inverse") {
  ew <- igraph::E(g)$weight
  d <- sna_distance_weights(ew, distance_transform)
  # Epsilon avoids zero path lengths for betweenness, but its reciprocal
  # would dominate harmonic rankings when two terms match perfectly.
  zero_length <- distance_transform %in% c("complement", "neglog") && any(ew == 1)
  data.frame(name = igraph::V(g)$name,
             Degree = as.numeric(igraph::degree(g)),
             Strength = as.numeric(igraph::strength(g, weights = ew)),
             Betweenness = as.numeric(igraph::betweenness(g, directed = FALSE, weights = d)),
             Eigenvector = as.numeric(igraph::eigen_centrality(g, weights = ew)$vector),
             PageRank = as.numeric(igraph::page_rank(g, weights = ew)$vector),
             Harmonic = if (zero_length) NA_real_ else as.numeric(igraph::harmonic_centrality(g, weights = d, normalized = TRUE)),
             stringsAsFactors = FALSE)
}

# Align a subsample's centralities to the reference nodes. A reference node
# missing from the subsample network has lost all its ties: centrality 0.
sna_align_centrality <- function(cent, ref_names, metric) {
  v <- if (is.null(cent)) rep(NA_real_, 0) else stats::setNames(cent[[metric]], cent$name)
  if (metric == "Harmonic" && any(!is.finite(v)))
    stop("Harmonic ranks unavailable with perfect similarities. Rebuild with inverse distances or select another measure.")
  out <- unname(v[ref_names]); out[is.na(out)] <- 0
  out
}

# CS coefficient (Epskamp, Borsboom & Fried 2018): the largest proportion of
# cases (here: authors or documents) that can be dropped while the
# correlation between subsample and full-sample centrality stays >= threshold
# in at least `certainty` of the subsamples. `cors` is a list (one element per
# proportion) of correlation vectors. Rank (Spearman) correlations are used
# because the centrality tables report rankings.
sna_cs_coefficient <- function(cors, props, threshold = .7, certainty = .95) {
  # A subsample whose correlation cannot be computed (empty or constant
  # network) is a FAILURE, not a missing value: the denominator is every
  # subsample drawn. Proportions are sorted before reading the first failure.
  ord <- order(props); props <- props[ord]; cors <- cors[ord]
  ok <- vapply(cors, function(r) length(r) > 0 && mean(is.finite(r) & r >= threshold) >= certainty, logical(1))
  first_fail <- which(!ok)[1]
  passing <- if (is.na(first_fail)) props else props[seq_len(first_fail - 1)]
  if (!length(passing)) 0 else max(passing)
}

# Rank intervals from subsample centralities. `samples`: matrix resamples x
# nodes (aligned to `ref`; missing nodes already 0). Rank 1 = most central.
# Ties share the average rank, and a word with centrality 0 in a subsample
# (dropped from that network) never counts as being in the top N.
sna_rank_summary <- function(ref, samples, names, top_n = 20, probs = c(.025, .975)) {
  samples <- matrix(as.numeric(samples), ncol = length(ref))
  ref_rank <- rank(-ref, ties.method = "average")
  rk <- matrix(t(apply(samples, 1, function(x) rank(-x, ties.method = "average"))), ncol = length(ref))
  if (length(ref) == 1L) rk <- matrix(1, nrow(samples), 1)
  q <- apply(rk, 2, stats::quantile, probs = probs, names = FALSE, type = 7)
  q <- matrix(q, nrow = 2)
  in_top <- rk <= top_n & samples > 0
  data.frame(term = names, value = ref, rank = ref_rank,
             rank_low = q[1, ], rank_high = q[2, ],
             top_share = colMeans(in_top), stringsAsFactors = FALSE)[order(ref_rank), , drop = FALSE]
}

# Community resolution profile: for each resolution, the best-of-`restarts`
# partition (by modularity at that resolution), the number of communities,
# agreement among the restarts (mean pairwise ARI: is the partition
# reproducible at this resolution?), agreement with the reference partition
# and with the neighbouring resolution. Plateaus of stable values indicate
# robust community structure.
sna_resolution_profile <- function(g, algorithm = "Leiden", resolutions = seq(.25, 3, by = .25),
                                   restarts = 10, reference = NULL, report_progress = NULL) {
  if (!algorithm %in% c("Louvain", "Leiden")) stop("The resolution profile applies to Louvain and Leiden.")
  w <- igraph::E(g)$weight
  ari <- function(a, b) igraph::compare(as.integer(factor(a)), as.integer(factor(b)), method = "adjusted.rand")
  prev <- NULL
  rows <- lapply(resolutions, function(r) {
    runs <- lapply(seq_len(max(2, restarts)), function(i)
      igraph::membership(sna_run_community(g, algorithm, r)))
    q <- vapply(runs, function(m) igraph::modularity(g, m, weights = w, resolution = r), numeric(1))
    best <- runs[[which.max(q)]]
    pairs <- utils::combn(length(runs), 2)
    agree <- mean(apply(pairs, 2, function(p) ari(runs[[p[1]]], runs[[p[2]]])))
    out <- data.frame(resolution = r, communities = length(unique(best)),
                      largest_share = max(tabulate(best)) / length(best),
                      modularity = max(q), restart_agreement = agree,
                      ari_reference = if (is.null(reference)) NA_real_ else ari(best, reference),
                      ari_previous = if (is.null(prev)) NA_real_ else ari(best, prev))
    prev <<- best
    if (!is.null(report_progress)) report_progress(1 / length(resolutions), detail = sprintf("resolution %.2f", r))
    out
  })
  do.call(rbind, rows)
}
