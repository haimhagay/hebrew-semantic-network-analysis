# Pure network / vocabulary helpers shared by the app, its resampling
# procedures and the tests. No Shiny objects are used here.

# ---- Vocabulary mappings ------------------------------------------------------
# `mp` must already be normalized (normalize_mappings) and ordered: longer
# phrases first, equal lengths in dictionary order. Semantics are identical to
# applying the rules one by one: a later rule can match the output of an
# earlier rule, deletions keep padding, and phrase rules run before all
# single-token rules. Phrase rules (usually few) are applied sequentially;
# single-token rules are resolved on the small rule table first (chains such
# as a -> b -> c, and deletions reached through a chain), then applied with
# one vectorized removal and one vectorized replacement on the corpus.
sna_resolve_single_mappings <- function(original, replacement) {
  keys <- unique(original)
  current <- keys
  for (i in seq_along(original)) {
    hit <- current == original[i]
    if (any(hit)) current[hit] <- replacement[i]
  }
  changed <- current != keys
  list(delete = keys[changed & current == ""],
       from = keys[changed & current != ""], to = current[changed & current != ""])
}

sna_apply_mappings <- function(tok, mp) {
  if (is.null(mp) || !nrow(mp)) return(tok)
  phrase <- lengths(strsplit(mp$Original, " ", fixed = TRUE)) > 1
  if (any(phrase) && any(diff(phrase) > 0)) stop("Mappings must list multi-word phrases before single words.")
  for (i in which(phrase)) {
    pattern <- quanteda::phrase(mp$Original[i])
    tok <- if (mp$Replacement[i] == "")
      quanteda::tokens_remove(tok, pattern, valuetype = "fixed", case_insensitive = FALSE, padding = TRUE)
    else quanteda::tokens_replace(tok, pattern, list(mp$Replacement[i]), valuetype = "fixed", case_insensitive = FALSE)
  }
  single <- mp[!phrase, , drop = FALSE]
  if (nrow(single)) {
    r <- sna_resolve_single_mappings(single$Original, single$Replacement)
    # Delete first: a surviving replacement may legitimately produce a type
    # whose own (earlier) deletion rule must not apply to it.
    if (length(r$delete)) tok <- quanteda::tokens_remove(tok, r$delete, valuetype = "fixed",
                                                         case_insensitive = FALSE, padding = TRUE)
    if (length(r$from)) tok <- quanteda::tokens_replace(tok, r$from, r$to, valuetype = "fixed",
                                                        case_insensitive = FALSE)
  }
  tok
}

# ---- Path distances -----------------------------------------------------------
# Shortest-path measures need lengths, while association weights are
# similarities. "inverse" (1/w; Newman 2001, Opsahl et al. 2010) is the
# historical default and works for every positive weight. "neglog" (-log w)
# and "complement" (1 - w) apply only to similarities bounded by 1.
sna_distance_weights <- function(w, transform = "inverse") {
  if (!length(w) || any(!is.finite(w) | w <= 0)) stop("Distances need finite, strictly positive weights.")
  eps <- sqrt(.Machine$double.eps)
  switch(transform,
    inverse = 1 / w,
    neglog = { if (max(w) > 1) stop("-log(w) distances require weights <= 1 (nPMI, Dice, Jaccard, Cosine)."); -log(w) + eps },
    complement = { if (max(w) > 1) stop("1 - w distances require weights <= 1 (nPMI, Dice, Jaccard, Cosine)."); 1 - w + eps },
    stop("Unknown distance transform: ", transform))
}

# ---- Community detection ------------------------------------------------------
sna_run_community <- function(g, algorithm, resolution = 1, trials = 1) {
  switch(algorithm,
    "Leiden"     = igraph::cluster_leiden(g, objective_function = "modularity", resolution = resolution, n_iterations = -1),
    "Walktrap"   = igraph::cluster_walktrap(g),
    "Fastgreedy" = igraph::cluster_fast_greedy(g),
    "Infomap"    = igraph::cluster_infomap(g, nb.trials = max(1, trials)),
    igraph::cluster_louvain(g, resolution = resolution))
}

# Louvain/Leiden depend on node order and random choices; one run can land on a
# poor local optimum. Run `restarts` times and keep the highest-modularity
# partition (deterministic algorithms run once; Infomap uses its own trials).
sna_best_partition <- function(g, algorithm, resolution = 1, restarts = 10) {
  restarts <- max(1L, as.integer(restarts))
  stochastic <- algorithm %in% c("Louvain", "Leiden")
  runs <- if (stochastic) restarts else 1L
  w <- igraph::E(g)$weight
  best <- NULL; qs <- numeric(runs)
  for (r in seq_len(runs)) {
    m <- igraph::membership(sna_run_community(g, algorithm, resolution, trials = restarts))
    qs[r] <- igraph::modularity(g, m, weights = w, resolution = resolution)
    if (is.null(best) || qs[r] > best$q) best <- list(membership = m, q = qs[r])
  }
  best$q_runs <- qs
  best
}

# ---- Edge significance --------------------------------------------------------
# One-sided hypergeometric test for over-represented document co-occurrence:
# P(X >= n11) with X ~ Hypergeometric(n1 successes, N - n1 failures, n2 draws).
# BH counts every possible pair (unobserved pairs have p = 1).
sna_hypergeom_pvalues <- function(n11, n1, n2, N, n_terms) {
  p <- stats::phyper(n11 - 1, n1, N - n1, n2, lower.tail = FALSE)
  m <- max(length(p), n_terms * (n_terms - 1) / 2)
  list(p = p, q = stats::p.adjust(p, method = "BH", n = m))
}

# ---- Disparity-filter backbone ------------------------------------------------
# Serrano, Boguna & Vespignani (2009, PNAS). For each endpoint i of an edge,
#   alpha_ij = (1 - w_ij / s_i)^(k_i - 1),
# the probability that a share this large arises when the strength s_i is
# split at random among the k_i edges. The edge is kept when alpha_ij < alpha
# for AT LEAST ONE endpoint. For k_i = 1 the expression equals 1: a node's
# only edge is never significant from that node's side, so the other endpoint
# decides. An isolated pair
# (both endpoints of degree 1) has no test at all and is kept.
# Requires strictly positive weights.
sna_disparity_filter <- function(ed, alpha = 0.05) {
  if (!nrow(ed)) return(ed)
  node <- c(ed$From, ed$To); w <- c(ed$Weight, ed$Weight)
  k <- as.numeric(table(node)[node]); s <- as.numeric(tapply(w, node, sum)[node])
  # Subtract before division so 1 - 9/10 does not fall just below 0.10.
  # For higher degrees allow a few ulps for the power at a strict cutoff.
  a <- ifelse(k > 1, ((s - w) / s)^(k - 1), 1)
  n <- nrow(ed); i <- seq_len(n)
  isolated_pair <- k[i] == 1 & k[n + i] == 1
  threshold <- alpha * (1 - 16 * .Machine$double.eps)
  ed[pmin(a[i], a[n + i]) < threshold | isolated_pair, , drop = FALSE]
}

# ---- Community profile (publication "Table 1") -------------------------------
# For each community: size, internal edges / density, E-I index (Krackhardt &
# Stern 1988; (external - internal) / (external + internal) edge ties of its
# members), and the most central members.
sna_community_summary <- function(g, membership, top = 5, rank_by = "Strength", labels = NULL) {
  names_v <- igraph::V(g)$name
  if (is.null(labels)) labels <- names_v
  ends <- igraph::ends(g, igraph::E(g), names = FALSE)
  m <- as.integer(membership)
  same <- m[ends[, 1]] == m[ends[, 2]]
  score <- igraph::vertex_attr(g, rank_by)
  if (is.null(score)) score <- igraph::strength(g)
  comms <- sort(unique(m))
  rows <- lapply(comms, function(k) {
    idx <- which(m == k); n <- length(idx)
    touches <- m[ends[, 1]] == k | m[ends[, 2]] == k
    internal <- sum(touches & same); external <- sum(touches & !same)
    ord <- idx[order(-score[idx], names_v[idx])]
    data.frame(Community = k, Nodes = n, Internal_edges = internal, External_edges = external,
      Internal_density = if (n > 1) internal / (n * (n - 1) / 2) else NA_real_,
      EI_index = if (internal + external > 0) (external - internal) / (external + internal) else NA_real_,
      Top_terms = paste(labels[head(ord, top)], collapse = ", "),
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out[order(-out$Nodes, out$Community), , drop = FALSE]
}

# ---- Labels ----------------------------------------------------------------------
# Which nodes get a text label: the top N by the size metric (ties at the
# boundary kept), or all nodes at/above an absolute threshold.
sna_label_selection <- function(values, mode = "top", top_n = 30, threshold = 0) {
  if (identical(mode, "threshold")) return(is.finite(values) & values >= threshold)
  if (!length(values)) return(logical())
  top_n <- max(0, as.integer(top_n))
  if (top_n == 0) return(rep(FALSE, length(values)))
  cutoff <- sort(values, decreasing = TRUE)[min(top_n, length(values))]
  is.finite(values) & values >= cutoff
}

# ---- Bidirectional labels for devices without BiDi -----------------------------
# Quartz draws text in logical order. For strings containing Hebrew, split into
# runs (Hebrew / other letters+digits with internal . , : / _ - and a trailing
# % / spaces+punctuation), reverse the run order, reverse Hebrew runs
# character-wise, and reverse + mirror bracket characters inside punctuation
# runs. Characters outside these classes (symbols, emoji, accented letters)
# belong to the "other" run and are never dropped.
sna_visual_rtl <- function(x) {
  x <- as.character(x)
  heb <- !is.na(x) & stringi::stri_detect_regex(x, "\\p{Hebrew}")
  if (!any(heb)) return(x)
  pat <- paste0("\\p{Hebrew}+",
                "|[^\\p{Hebrew}\\s\\p{P}]+(?:[._:/,\\-][^\\p{Hebrew}\\s\\p{P}]+)*%?",
                "|[\\s\\p{P}]+")
  x[heb] <- vapply(x[heb], function(s) {
    runs <- stringi::stri_extract_all_regex(s, pat)[[1]]
    is_heb <- stringi::stri_detect_regex(runs, "^\\p{Hebrew}")
    is_punct <- stringi::stri_detect_regex(runs, "^[\\s\\p{P}]+$")
    runs[is_heb] <- stringi::stri_reverse(runs[is_heb])
    runs[is_punct] <- chartr("()[]{}<>", ")(][}{><", stringi::stri_reverse(runs[is_punct]))
    paste(rev(runs), collapse = "")
  }, character(1), USE.NAMES = FALSE)
  x
}

# Defaults for incomplete settings preserve one community fit and inverse-weight paths.
sna_restarts <- function(s) if (is.null(s$community_restarts)) 1L else s$community_restarts
sna_resolution <- function(s) if (is.null(s$community_resolution)) 1 else s$community_resolution

# Count-based cut-offs (documents / occurrences) scaled to a subset holding a
# share `fraction` of the documents: used by subsampling, centrality stability
# and the per-period networks. Document and source minimums are rounded,
# never below 1 (a source minimum of 0, i.e. off, stays off).
sna_scale_cutoffs <- function(s, fraction) {
  z <- s
  if (!is.null(s$min_term_freq)) z$min_term_freq <- max(1, round(s$min_term_freq * fraction))
  if (!is.null(s$min_term_docs)) z$min_term_docs <- max(1, round(s$min_term_docs * fraction))
  if (!is.null(s$min_edge_docs)) z$min_edge_docs <- max(1, round(s$min_edge_docs * fraction))
  # The number of sources behind an edge shrinks with the subset as well: an
  # edge of exactly 3 authors survives an 80% author subsample only if all
  # three are drawn (probability about .51), however stable it is.
  if (!is.null(s$min_edge_sources) && s$min_edge_sources > 0)
    z$min_edge_sources <- max(1, round(s$min_edge_sources * fraction))
  if (identical(s$weight_method, "count") && identical(s$filter_mode, "threshold"))
    z$threshold_value <- s$threshold_value * fraction
  z
}

# Label each community of a (period) partition by the reference-network
# community that most of its members belong to, so the same theme keeps the
# same ID across periods. Members absent from the reference are ignored;
# a tie or a community without any reference member gets NA.
sna_track_communities <- function(terms, membership, ref_terms, ref_membership) {
  ref <- stats::setNames(as.integer(ref_membership), ref_terms)
  out <- data.frame(term = terms, community = as.integer(membership), tracked_community = NA_integer_,
                    tracked_share = NA_real_, stringsAsFactors = FALSE)
  for (k in unique(out$community)) {
    idx <- which(out$community == k)
    r <- ref[out$term[idx]]; r <- r[!is.na(r)]
    if (!length(r)) next
    tab <- sort(table(r), decreasing = TRUE)
    if (sum(tab == tab[1]) == 1L) out$tracked_community[idx] <- as.integer(names(tab)[1])
    out$tracked_share[idx] <- as.numeric(tab[1]) / length(idx)
  }
  # A reference community that two or more period communities map to has
  # split in this period: flagged, not forced into a one-to-one match.
  out$tracked_split <- rep(FALSE, nrow(out))
  if (all(is.na(out$tracked_community))) return(out)
  per_ref <- tapply(out$community, out$tracked_community, function(k) length(unique(k)))
  out$tracked_split <- !is.na(out$tracked_community) & per_ref[as.character(out$tracked_community)] > 1
  out$tracked_split[is.na(out$tracked_split)] <- FALSE
  out
}


# Only occupied cells of the partition cross-tabulation are needed. This also
# works for thousands of singleton communities without a dense k-by-k table.
sna_partition_cells <- function(x, y) {
  xy <- paste(x, y, sep = "/")
  first <- !duplicated(xy)
  cell <- match(xy, xy[first])
  list(i = x[first], j = y[first], n = tabulate(cell), cell = cell)
}

# Both vectors must already refer to the same terms in the same order.
sna_partition_stats <- function(x, y) {
  if (length(x) != length(y) || anyNA(x) || anyNA(y)) stop("Partition memberships must align.")
  n <- length(x)
  if (n < 2L) return(list(ari = NA_real_, jaccard = rep(NA_real_, n)))
  x <- match(x, unique(x)); y <- match(y, unique(y))
  a <- tabulate(x); b <- tabulate(y)
  cells <- sna_partition_cells(x, y)
  together <- cells$n[cells$cell]
  pairs <- function(z) sum(as.double(z) * (z - 1) / 2)
  left <- pairs(a); right <- pairs(b)
  expected <- left * right / pairs(n)
  denom <- (left + right) / 2 - expected
  list(ari = if (denom > 0) (pairs(cells$n) - expected) / denom else NA_real_,
       jaccard = together / (a[x] + b[y] - together))
}

# For every saved community find its closest match in the other partition.
# Use the full union, including lost nodes and newcomers. Matches are independent.
sna_community_recovery <- function(reference, other) {
  if (is.null(names(reference)) || anyDuplicated(names(reference)) || anyNA(reference) ||
      (length(other) && (is.null(names(other)) || anyDuplicated(names(other)) || anyNA(other))))
    stop("Community recovery requires unique named terms and complete memberships.")
  ids <- sort(unique(reference))
  x <- match(reference, ids); y <- match(other, unique(other))
  pos <- match(names(reference), names(other))
  keep <- !is.na(pos)
  sizes <- tabulate(x)
  best <- numeric(length(ids))
  if (any(keep)) {
    ct <- sna_partition_cells(x[keep], y[pos[keep]])
    score <- ct$n / (sizes[ct$i] + tabulate(y)[ct$j] - ct$n)
    order_score <- order(score)
    best[ct$i[order_score]] <- score[order_score]
  }
  data.frame(community = ids, size = sizes, retained = tabulate(x[keep], nbins = length(ids)) / sizes,
             best_jaccard = best)
}

sna_agreement_summary <- function(draws) {
  keys <- c("full_pair", "full_vs_saved", "full_pair_shared", "subset_pair_shared", "full_vs_subset_shared", "subset_vs_saved")
  labels <- c("Two fits on the full graph", "Full graph fit vs saved partition",
              "Two full graph fits on shared nodes", "Two fits on the same subset on shared nodes",
              "Full graph vs subset on shared nodes", "Subset vs saved partition on shared nodes")
  do.call(rbind, lapply(seq_along(keys), function(i) {
    z <- draws[[keys[i]]]
    z <- z[is.finite(z)]
    q <- if (length(z)) quantile(z, c(.1, .5, .9), names = FALSE) else rep(NA_real_, 3)
    data.frame(comparison = labels[i], valid = length(z), total = nrow(draws),
               p10 = q[1], median = q[2], p90 = q[3])
  }))
}

# Compare all methods on exactly the same graph. A joint group is the
# intersection of four partitions, independent of their numeric labels.
sna_method_names <- c("Louvain", "Leiden", "Infomap", "Walktrap")

sna_method_memberships <- function(g, seed, resolution, restarts, reuse = NULL) {
  terms <- igraph::V(g)$name
  if (is.null(terms) || anyNA(terms) || anyDuplicated(terms)) stop("Expected unique node names.")
  columns <- lapply(sna_method_names, function(method) {
    if (!is.null(reuse[[method]])) return(as.integer(reuse[[method]][terms]))
    set.seed(seed)
    gamma <- if (method %in% c("Louvain", "Leiden")) resolution else 1
    as.integer(sna_best_partition(g, method, gamma, restarts)$membership)
  })
  names(columns) <- sna_method_names
  if (anyNA(unlist(columns)) || any(lengths(columns) != length(terms))) stop("Incomplete community fit.")
  data.frame(Word = terms, columns, check.names = FALSE, stringsAsFactors = FALSE)
}

sna_joint_group <- function(memberships) {
  labels <- do.call(paste, c(unname(as.list(memberships[sna_method_names])), sep = "/"))
  match(labels, unique(labels))
}

sna_method_pairs <- function(x) {
  pairs <- utils::combn(sna_method_names, 2)
  vapply(seq_len(ncol(pairs)), function(j)
    sna_partition_stats(x[[pairs[1,j]]], x[[pairs[2,j]]])$ari, numeric(1))
}

sna_method_start <- function(full, B) {
  full$joint_group <- sna_joint_group(full)
  sizes <- tabulate(full$joint_group)
  full$joint_size <- sizes[full$joint_group]
  pairs <- utils::combn(sna_method_names, 2)
  key <- paste(pairs[1,], pairs[2,], sep = "_")
  blank <- function(nms) matrix(NA_real_, B, length(nms), dimnames = list(NULL, nms))
  list(full = full, size = sizes, present = integer(length(sizes)), intact = integer(length(sizes)),
       pairs = blank(key), counts = blank(sna_method_names), agreement = blank(sna_method_names),
       shared = integer(B), nodes = integer(B))
}

sna_method_record <- function(state, subset, b) {
  full <- state$full
  state$nodes[b] <- nrow(subset)
  state$pairs[b, ] <- sna_method_pairs(subset)
  pos <- match(full$Word, subset$Word)
  hit <- !is.na(pos)
  state$shared[b] <- sum(hit)
  for (method in sna_method_names) {
    state$counts[b, method] <- length(unique(subset[[method]]))
    state$agreement[b, method] <- sna_partition_stats(full[[method]][hit], subset[[method]][pos[hit]])$ari
  }
  # Test complete retention and co-assignment without building an n-by-n matrix.
  i <- full$joint_group[hit]
  j <- sna_joint_group(subset)[pos[hit]]
  k <- length(state$size)
  complete <- tabulate(i, nbins = k) == state$size
  distinct <- tabulate(i[!duplicated(paste(i, j, sep = "/"))], nbins = k)
  state$present <- state$present + complete
  state$intact <- state$intact + (complete & distinct == 1L)
  state
}

sna_method_finish <- function(state, seed, resolution, restarts) {
  full <- state$full
  B <- nrow(state$counts)
  dist <- function(x) {
    rows <- lapply(seq_len(ncol(x)), function(j) {
      ok <- x[is.finite(x[,j]), j]
      q <- if (length(ok)) quantile(ok, c(.1,.5,.9), names = FALSE) else rep(NA_real_, 3)
      data.frame(valid = length(ok), p10 = q[1], median = q[2], p90 = q[3])
    })
    do.call(rbind, rows)
  }
  pairs <- utils::combn(sna_method_names, 2)
  agreement <- data.frame(first = pairs[1,], second = pairs[2,], full_ari = sna_method_pairs(full),
                          dist(state$pairs), row.names = NULL)
  counts <- lapply(full[sna_method_names], table)
  methods <- data.frame(method = sna_method_names, groups = unname(lengths(counts)),
    largest_share = unname(vapply(counts, max, numeric(1))) / nrow(full),
    one_group_draws = unname(colSums(state$counts == 1, na.rm = TRUE)),
    dist(state$agreement), row.names = NULL)
  z <- full$joint_group
  full$all_present <- state$present[z]
  full$intact_draws <- ifelse(full$joint_size > 1L, state$intact[z], NA_integer_)
  full$intact_share <- full$intact_draws / B
  full$together_when_present <- ifelse(full$all_present > 0, full$intact_draws / full$all_present, NA_real_)
  prefix <- function(x, key) {colnames(x) <- paste0(key, colnames(x)); x}
  draws <- data.frame(draw = seq_len(B), nodes = state$nodes, shared = state$shared,
                      prefix(state$counts, "groups_"), prefix(state$agreement, "vs_full_"),
                      prefix(state$pairs, "between_"))
  list(methods = methods, pairs = agreement, terms = full, draws = draws,
       settings = list(seed = seed, resolution = resolution, restarts = restarts,
         walktrap_steps = 4L, draws = B, nonempty = sum(state$nodes > 0),
         reference_nodes = nrow(full), median_shared = median(state$shared)))
}
