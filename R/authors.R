# Dependence between documents from the same source / author.
# On social media a few prolific accounts can dominate counts, networks and
# token-level tests (which treat every token as independent). These helpers
# describe the concentration, cap documents per source, and test word-score
# differences by permuting group labels between SOURCES (or documents).

# An explicit source column takes precedence over a possible ID inferred from
# the header. Never use a guessed column to change the sampling design.
sna_repeated_source_warning <- function(data, source, unit, rows, selector) {
  if (length(unit) && nzchar(unit) || !length(rows)) return(NULL)
  if (!length(source) || !source %in% names(data)) {
    candidates <- c("author_id", "author", "user_id", "username", "screen_name",
                    "handle", "account", "source_id", "user", "source",
                    "כותב", "משתמש", "מחבר", "מזהה מחבר", "מזהה משתמש")
    cols <- names(data)[match(candidates, tolower(names(data)), nomatch = 0L)]
  } else cols <- source
  for (col in cols) {
    ids <- trimws(as.character(data[[col]][rows]), whitespace = "[\\h\\v]")
    ids <- ids[!is.na(ids) & nzchar(ids)]
    repeated <- unique(ids[duplicated(ids)])
    if (length(repeated)) return(sprintf(
      "%d IDs in ‘%s’ occur on multiple rows (%d of %d selected rows). Treating rows as independent can overstate significance. If these IDs identify independent sources, select that column under %s.",
      length(repeated), col, sum(ids %in% repeated), length(rows), selector))
  }
  NULL
}

sna_author_concentration <- function(ids) {
  ids <- as.character(ids)
  ids <- ids[!is.na(ids) & nzchar(trimws(ids))]
  if (!length(ids)) return(NULL)
  n <- sort(as.numeric(table(ids)), decreasing = TRUE)
  k <- max(1, ceiling(.1 * length(n)))
  # Sorted form of the mean absolute difference: O(n log n). The former
  # outer(n, n) needed n^2 memory (about 6 GB for 20,000 sources).
  x <- rev(n); m <- length(x)
  gini <- if (m > 1) sum((2 * seq_len(m) - m - 1) * x) / (m * sum(x)) else 0
  list(n_sources = length(n), n_docs = sum(n), max_docs = max(n), median_docs = stats::median(n),
       top10_share = sum(n[seq_len(k)]) / sum(n), gini = gini)
}

# Keep at most `cap` documents per source: a seeded random sample within each
# source that exceeds the cap (row order otherwise preserved). Missing IDs are
# never pooled into one source; their rows are kept and counted.
sna_author_cap <- function(ids, cap, seed = 1) {
  ids <- as.character(ids)
  keep <- rep(TRUE, length(ids))
  if (is.null(cap) || !is.finite(cap) || cap < 1) return(keep)
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv) else
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  valid <- !is.na(ids) & nzchar(trimws(ids))
  for (rows in split(which(valid), ids[valid])) {
    if (length(rows) > cap) keep[rows[-sample.int(length(rows), cap)]] <- FALSE
  }
  keep
}

# Unit-by-term count matrix (rows summed within each unit).
sna_unit_counts <- function(dfm, units) {
  units <- as.character(units)
  lev <- unique(units)
  ind <- Matrix::sparseMatrix(i = match(units, lev), j = seq_along(units), x = 1, dims = c(length(lev), length(units)))
  m <- ind %*% methods::as(dfm, "dgCMatrix")
  rownames(m) <- lev
  m
}

# Vectorized statistics on a batch of A/B count matrices (rows = permutations).
sna_score_stat <- function(yA, yB, nA, nB, statistic, prior = NULL) {
  if (any(nA <= 0 | nB <= 0)) stop("Both groups must contain tokens in every permutation.")
  if (ncol(yA) < 2L) stop("At least two observed terms are required.")
  if (statistic == "logodds") {
    pr <- matrix(prior, nrow(yA), length(prior), byrow = TRUE); a0 <- sum(prior)
    delta <- log(yA + pr) - log(nA - yA + a0 - pr) - log(yB + pr) + log(nB - yB + a0 - pr)
    return(delta / sqrt(1 / (yA + pr) + 1 / (yB + pr)))
  }
  # Full 2 x 2 G² for term vs all other tokens, as in textstat_keyness (no correction).
  N <- nA + nB; tot <- yA + yB
  eA <- nA * tot / N; eB <- nB * tot / N
  xlogx <- function(o, e) ifelse(o > 0, o * log(o / e), 0)
  other <- N - tot
  g2 <- 2 * (xlogx(yA, eA) + xlogx(yB, eB) +
             xlogx(nA - yA, nA * other / N) + xlogx(nB - yB, nB * other / N))
  sign(yA / nA - yB / nB) * pmax(g2, 0)
}

# Permutation test for word scores.
# Independent groups: group labels are permuted among units (sources, or
# documents when no source column is given). Requires every unit to belong to
# one group. Paired designs (two text columns of the same rows): A/B are
# swapped within each unit. The vocabulary and the pooled prior are fixed (the
# pooled counts do not change under permutation). Two-sided p-values with the
# +1 correction (Phipson & Smyth 2010), BH across terms.
sna_permutation_scores <- function(dfmA, dfmB, unitsA, unitsB, B = 1000, seed = 1,
                                   statistic = c("logodds", "keyness"), paired = FALSE,
                                   prior = "informative_scaled", prior_scale = 1000, alpha = .5,
                                   min_units = 1, report_progress = NULL) {
  statistic <- match.arg(statistic)
  if (length(B) != 1 || !is.finite(B) || B < 99 || B != floor(B)) stop("Permutations must be an integer of at least 99.")
  unitsA <- as.character(unitsA); unitsB <- as.character(unitsB)
  if (length(unitsA) != nrow(dfmA) || length(unitsB) != nrow(dfmB) || anyNA(c(unitsA, unitsB)) ||
      any(!nzchar(trimws(c(unitsA, unitsB))))) stop("Permutation units must be complete and aligned with the documents.")
  terms <- union(quanteda::featnames(dfmA), quanteda::featnames(dfmB))
  CA <- sna_unit_counts(quanteda::dfm_match(dfmA, terms), unitsA)
  CB <- sna_unit_counts(quanteda::dfm_match(dfmB, terms), unitsB)
  if (paired) {
    if (!setequal(rownames(CA), rownames(CB))) stop("Paired permutation needs the same units in A and B.")
    CB <- CB[rownames(CA), , drop = FALSE]
  } else if (length(intersect(rownames(CA), rownames(CB)))) {
    stop(sprintf("%d source(s) appear in both groups. Label permutation needs each source in one group; use document-level units or remove the shared sources.",
                 length(intersect(rownames(CA), rownames(CB)))))
  }
  obsA <- Matrix::colSums(CA); obsB <- Matrix::colSums(CB)
  keep <- obsA + obsB > 0
  terms <- terms[keep]; CA <- CA[, keep, drop = FALSE]; CB <- CB[, keep, drop = FALSE]
  obsA <- obsA[keep]; obsB <- obsB[keep]
  pr <- if (statistic == "logodds") sna_prior_counts(obsA + obsB, prior, alpha, prior_scale) else NULL
  stat_obs <- sna_score_stat(matrix(obsA, 1), matrix(obsB, 1), sum(obsA), sum(obsB), statistic, pr)[1, ]
  # Independent filtering (Bourgon et al. 2010): test only terms used by at
  # least `min_units` units. The number of units using a term does not depend
  # on the group labels, so the filter is valid under the permutation null and
  # keeps BH from being swamped by thousands of hapaxes (with B permutations
  # the smallest p is 1/(B+1), so q < .05 is unreachable for 16,000 tests).
  n_units_using <- if (paired) Matrix::colSums((CA + CB) > 0) else Matrix::colSums(CA > 0) + Matrix::colSums(CB > 0)
  tested <- n_units_using >= min_units
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv) else
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  exceed <- numeric(length(terms)); done <- 0
  if (!paired) { C <- rbind(CA, CB); nAu <- nrow(CA); total <- obsA + obsB; nU <- nrow(C) }
  else { D <- CB - CA; nU <- nrow(CA) }
  # Keep dense term-by-permutation intermediates near a 128 MiB budget.
  batch <- max(1L, min(100L, floor(128 * 1024^2 / (8 * (16 * length(terms) + 2 * nU)))))
  while (done < B) {
    b <- min(batch, B - done)
    if (!paired) {
      pick <- t(vapply(seq_len(b), function(i) sample.int(nU, nAu), integer(nAu)))
      ind <- Matrix::sparseMatrix(i = rep(seq_len(b), each = nAu), j = as.vector(t(pick)), x = 1, dims = c(b, nU))
      yA <- as.matrix(ind %*% C); yB <- matrix(total, b, length(total), byrow = TRUE) - yA
    } else {
      flips <- Matrix::Matrix(matrix(stats::rbinom(b * nU, 1, .5), b, nU), sparse = TRUE)
      yA <- matrix(obsA, b, length(obsA), byrow = TRUE) + as.matrix(flips %*% D)
      yB <- matrix(obsA + obsB, b, length(obsA), byrow = TRUE) - yA
    }
    st <- sna_score_stat(yA, yB, rowSums(yA), rowSums(yB), statistic, pr)
    exceed <- exceed + colSums(abs(st) >= matrix(abs(stat_obs), b, length(stat_obs), byrow = TRUE) - 1e-12)
    done <- done + b
    if (!is.null(report_progress)) report_progress(b / B, detail = sprintf("Permutation %d of %d", done, B))
  }
  p <- (exceed + 1) / (B + 1)
  p[!tested] <- NA
  q <- rep(NA_real_, length(p)); q[tested] <- stats::p.adjust(p[tested], "BH")
  out <- data.frame(term = terms, stat = stat_obs, p_perm = p, q_perm = q, stringsAsFactors = FALSE)
  attr(out, "permutation") <- list(statistic = statistic, B = B, seed = seed, paired = paired, batch_size = batch,
    n_units_A = nrow(CA), n_units_B = if (paired) nrow(CA) else nrow(CB),
    design = if (paired) "A/B swapped within units" else "group labels permuted among units",
    tested_terms = sum(tested), min_units = min_units,
    min_p = 1 / (B + 1),
    p_value = "two-sided, (exceedances + 1) / (B + 1); BH across terms")
  out
}
