# Comparing co-occurrence networks between two subsets of documents (groups
# defined by a column or by date ranges), with permutation inference that
# respects dependence between documents of the same author.
#
# Everything is computed from additive counts (documents, term document
# frequencies, pair co-occurrences), so a permutation only re-sums
# pre-aggregated blocks:
#   * authors nested in groups (e.g. source categories): whole authors
#     are permuted between the groups ("between units");
#   * authors present in both groups (e.g. days): labels are permuted among
#     each author's own documents ("within units"), which holds every
#     author's contribution to each group fixed;
#   * no author column: documents are permuted.

# Calendar day of each timestamp in the time zone that defines the days.
# source_tz applies to timestamps written without a UTC offset (the same
# rule as the Time comparison tab).
sna_local_days <- function(x, format = "iso", source_tz = "UTC", tz = "Asia/Jerusalem") {
  parsed <- sna_parse_dates(x, format, source_tz)
  list(day = as.Date(as.POSIXct(parsed$epoch, origin = "1970-01-01", tz = "UTC"), tz = tz), valid = parsed$valid)
}

sna_compare_edge_stat <- function(N, Fi, Fj, Z, statistic) {
  if (statistic == "rate") return(Z / N)
  # Positive nPMI: negative associations and pairs never seen together are 0
  # (no positive association), +1 for pairs present in every document. With
  # the -1 convention for Z = 0, the jump between "never together" (-1) and
  # "together once" (> 0) dominated differences between subsets of unequal
  # size; clipping at 0 matches a network of positive associations.
  out <- log2(Z * N / (Fi * Fj)) / -log2(Z / N)
  out[Z == 0] <- 0
  out[Z > 0 & Z == N] <- 1
  out[out > 1] <- 1; out[out < 0] <- 0
  out
}

sna_network_compare <- function(X, group, units = NULL, min_docs = 3, min_units = 5,
                                statistic = c("npmi", "rate"), B = 1999, seed = 1, top_k = 200,
                                pairs_keep = NULL, report_progress = NULL) {
  statistic <- match.arg(statistic)
  if (length(B) != 1 || !is.finite(B) || B < 99 || B != floor(B)) stop("Permutations must be an integer of at least 99.")
  X <- methods::as(X, "CsparseMatrix"); X@x[] <- 1
  if (is.null(colnames(X))) stop("The document-term matrix needs term names.")
  if (length(group) != nrow(X)) stop("Group labels must align with the documents.")
  keep <- !is.na(group) & group %in% c("A", "B") & Matrix::rowSums(X) > 0
  missing_units <- c(A = 0L, B = 0L)
  if (!is.null(units)) {
    units <- as.character(units)
    if (length(units) != nrow(X)) stop("Author IDs must align with the documents.")
    missing_id <- is.na(units) | !nzchar(trimws(units, whitespace = "[\\h\\v]"))
    missing_units <- c(A = sum(keep & missing_id & group == "A"),
                       B = sum(keep & missing_id & group == "B"))
    keep <- keep & !missing_id
  }
  X <- X[keep, , drop = FALSE]; group <- group[keep]; if (!is.null(units)) units <- units[keep]
  if (sum(group == "A") < 2 || sum(group == "B") < 2) stop("Each group needs at least two documents with retained terms.")

  # Candidate pairs: pooled document support, then support across units.
  C <- Matrix::summary(Matrix::crossprod(X))
  C <- C[C$i < C$j & C$x >= min_docs, , drop = FALSE]
  if (!is.null(pairs_keep)) {
    # Restrict to given pairs (e.g. the edges of the reference network): fewer
    # tests, so more power after the multiple-testing correction.
    tn <- colnames(X)
    key <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = "\u001f")
    C <- C[key(tn[C$i], tn[C$j]) %in% key(pairs_keep$from, pairs_keep$to), , drop = FALSE]
  }
  if (!nrow(C)) stop("No term pair reaches the minimum document support.")
  Z <- sna_pair_incidence(X, C$i, C$j)
  unit_ids <- if (is.null(units)) as.character(seq_len(nrow(X))) else units
  ulev <- unique(unit_ids)
  Iu <- Matrix::sparseMatrix(i = match(unit_ids, ulev), j = seq_along(unit_ids), x = 1, dims = c(length(ulev), nrow(X)))
  n_units_pair <- Matrix::colSums((Iu %*% Z) > 0)
  tested <- n_units_pair >= min_units
  if (!any(tested)) stop("No term pair is used by enough authors/documents; lower the minimum.")
  C <- C[tested, , drop = FALSE]; Z <- Z[, tested, drop = FALSE]; n_units_pair <- n_units_pair[tested]

  # Design and permutation blocks, with checks that the design can support
  # a test at all.
  warnings <- character(); distinct <- NA_real_
  if (sum(missing_units) > 0)
    warnings <- sprintf("Excluded documents with retained terms but no source ID (A = %d, B = %d). Check the ID column.",
                        missing_units["A"], missing_units["B"])
  if (is.null(units)) {
    design <- "documents permuted between groups"; blk <- seq_len(nrow(X)); strata <- NULL
  } else {
    per_unit <- tapply(group, units, function(g) length(unique(g)))
    if (all(per_unit == 1)) {
      design <- "authors permuted between groups"; blk <- match(units, ulev); strata <- NULL
      uA <- length(unique(units[group == "A"])); uB <- length(unique(units[group == "B"]))
      if (uA < 2 || uB < 2)
        stop(sprintf("Each subset needs at least two authors for an author-level test (A: %d, B: %d). Compare without the author column only if documents are independent.", uA, uB))
      distinct <- choose(uA + uB, uA)
      if (distinct < B + 1)
        warnings <- c(warnings, sprintf("Only %s distinct ways to assign the %d authors. Random draws can repeat assignments.",
                                        format(distinct, big.mark = ","), uA + uB))
    } else {
      design <- "labels permuted within each author"; blk <- seq_len(nrow(X)); strata <- units
      mixed <- names(per_unit)[per_unit > 1]
      share <- mean(units %in% mixed)
      if (length(mixed) < 2)
        stop("Fewer than two authors write in both subsets, so labels cannot be permuted within authors. Use subsets each author belongs to only one of, or compare without the author column if documents are independent.")
      if (share < .5)
        warnings <- c(warnings, sprintf("Only %d authors (%.0f%% of the documents) write in both subsets; the test rests on their documents alone, and differences between the other authors are not tested.",
                                        length(mixed), 100 * share))
    }
  }
  nb <- max(blk)
  Ib <- Matrix::sparseMatrix(i = blk, j = seq_along(blk), x = 1, dims = c(nb, nrow(X)))
  Nb <- as.numeric(Ib %*% rep(1, nrow(X)))
  Fb <- Ib %*% X
  Zb <- Ib %*% Z
  blkA <- as.numeric((Ib %*% as.numeric(group == "A")) > 0)
  if (!is.null(strata) || design == "documents permuted between groups") blkA <- as.numeric(group == "A")
  Ntot <- sum(Nb); Ftot <- Matrix::colSums(Fb); Ztot <- Matrix::colSums(Zb)
  pi <- C$i; pj <- C$j; P <- length(pi); V <- ncol(X)
  Inc <- Matrix::sparseMatrix(i = c(seq_len(P), seq_len(P)), j = c(pi, pj), x = 1, dims = c(P, V))
  K <- max(1, min(top_k, floor(P / 2)))
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv) else
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  # Independent random tie-breaks for A and B (fixed for the whole run), so
  # tied strengths do not line up by column order and inflate top-K overlap.
  tieA <- stats::runif(P); tieB <- stats::runif(P)

  evaluate <- function(G) {
    G <- methods::as(G, "CsparseMatrix")
    nA <- as.numeric(G %*% Nb); FA <- as.matrix(G %*% Fb); ZA <- as.matrix(G %*% Zb)
    nB <- Ntot - nA
    FB <- matrix(Ftot, nrow(FA), V, byrow = TRUE) - FA
    ZB <- matrix(Ztot, nrow(ZA), P, byrow = TRUE) - ZA
    sA <- sna_compare_edge_stat(nA, FA[, pi, drop = FALSE], FA[, pj, drop = FALSE], ZA, statistic)
    sB <- sna_compare_edge_stat(nB, FB[, pi, drop = FALSE], FB[, pj, drop = FALSE], ZB, statistic)
    strA <- as.matrix(sA %*% Inc); strB <- as.matrix(sB %*% Inc)
    r <- vapply(seq_len(nrow(sA)), function(k) suppressWarnings(stats::cor(sA[k, ], sB[k, ])), numeric(1))
    jac <- vapply(seq_len(nrow(sA)), function(k) {
      a <- order(-sA[k, ], tieA)[seq_len(K)]; b <- order(-sB[k, ], tieB)[seq_len(K)]
      shared <- sum(a %in% b)
      shared / (2 * K - shared)
    }, numeric(1))
    list(sA = sA, sB = sB, ZA = ZA, ZB = ZB, nA = nA, nB = nB, strA = strA, strB = strB, r = r, jac = jac)
  }

  obs <- evaluate(Matrix::Matrix(matrix(blkA, 1), sparse = TRUE))
  d_edge <- obs$sA[1, ] - obs$sB[1, ]; d_node <- obs$strA[1, ] - obs$strB[1, ]
  if (!is.null(strata)) { o <- order(strata); s_sorted <- strata[o] }
  ex_edge <- numeric(P); ex_node <- numeric(V); ex_r <- 0; ex_j <- 0; done <- 0
  undefined_r <- 0L
  nA_blocks <- sum(blkA)
  # Target ~128 MiB for dense permutation temporaries. The sparse incidence
  # matrices and retained results are additional. Always permit one full draw.
  batch <- max(1L, min(50L, floor(128 * 1024^2 / (8 * (14 * P + 6 * V + 2 * nb)))))
  while (done < B) {
    b <- min(batch, B - done)
    G <- matrix(0, b, nb)
    for (k in seq_len(b)) {
      if (is.null(strata)) G[k, sample.int(nb, nA_blocks)] <- 1
      else { o2 <- order(s_sorted, stats::runif(length(o))); G[k, o] <- blkA[o][o2] }
    }
    e <- evaluate(G)
    de <- e$sA - e$sB; dn <- e$strA - e$strB
    ex_edge <- ex_edge + colSums(abs(de) >= matrix(abs(d_edge), b, P, byrow = TRUE) - 1e-12)
    ex_node <- ex_node + colSums(abs(dn) >= matrix(abs(d_node), b, V, byrow = TRUE) - 1e-12)
    undefined_r <- undefined_r + sum(!is.finite(e$r))
    if (is.finite(obs$r) && undefined_r == 0L)
      ex_r <- ex_r + sum(e$r <= obs$r + 1e-12)
    ex_j <- ex_j + sum(e$jac <= obs$jac + 1e-12)
    done <- done + b
    if (!is.null(report_progress)) report_progress(b / B, detail = sprintf("Permutation %d of %d", done, B))
  }
  # Dropping undefined correlations would change the permutation reference set.
  p_correlation <- NA_real_
  if (is.finite(obs$r) && undefined_r == 0L) {
    p_correlation <- (ex_r + 1) / (B + 1)
  } else {
    reason <- if (is.finite(obs$r)) "undefined permutation correlations" else "undefined observed correlation"
    warnings <- c(warnings, sprintf(
      "Correlation p-value unavailable (%s). Undefined permutations: %d of %d. Check the number of pairs and variation in edge strengths.",
      reason, undefined_r, B))
  }
  pe <- (ex_edge + 1) / (B + 1); pn <- (ex_node + 1) / (B + 1)
  terms <- colnames(X)
  node_in <- Matrix::colSums(Inc) > 0
  edges <- data.frame(from = terms[pi], to = terms[pj], A = obs$sA[1, ], B = obs$sB[1, ], difference = d_edge,
                      docs_A = obs$ZA[1, ], docs_B = obs$ZB[1, ], authors = as.numeric(n_units_pair),
                      p = pe, q = stats::p.adjust(pe, "BH"), stringsAsFactors = FALSE)
  nodes <- data.frame(term = terms, A = obs$strA[1, ], B = obs$strB[1, ], difference = d_node,
                      p = pn, stringsAsFactors = FALSE)[node_in, , drop = FALSE]
  nodes$q <- stats::p.adjust(nodes$p, "BH")
  list(edges = edges[order(edges$p, -abs(edges$difference)), , drop = FALSE],
       nodes = nodes[order(nodes$p, -abs(nodes$difference)), , drop = FALSE],
       global = list(correlation = obs$r, p_correlation = p_correlation, undefined_correlations = undefined_r,
                     top_k = K, top_k_jaccard = obs$jac, p_top_k = (ex_j + 1) / (B + 1)),
       info = list(design = design, statistic = statistic, B = B, seed = seed, min_docs = min_docs,
                   warnings = warnings, distinct_assignments = distinct, missing_units = missing_units,
                   min_units = min_units, docs_A = obs$nA, docs_B = obs$nB,
                   pairs = if (is.null(pairs_keep)) "all co-occurring pairs of the vocabulary" else "given pairs only",
                   units_A = if (is.null(units)) NA else length(unique(units[group == "A"])),
                   units_B = if (is.null(units)) NA else length(unique(units[group == "B"])),
                   batch_size = batch, tested_pairs = P, tested_terms = sum(node_in),
                   p_value = "two-sided per edge / node, (exceedances + 1) / (B + 1), BH within edges and within nodes; global tests one-sided (networks less similar than under the null)",
                   node_strength = if (statistic == "npmi") "sum of positive nPMI (clipped at 0) over tested pairs" else "sum of co-occurrence rates over tested pairs"))
}
