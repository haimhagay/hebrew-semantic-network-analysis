# Run from the project directory:  Rscript tests/run_tests.R
# Pure-function tests for the analysis helpers. Checks that need quanteda are
# skipped (with a message) when it is not installed.
suppressPackageStartupMessages({
  library(testthat)
  library(igraph)
})
for (f in c("research", "language", "inference", "network", "morphology", "authors", "temporal", "compare", "centrality", "reliability")) source(file.path("R", paste0(f, ".R")), encoding = "UTF-8")
if (!isTRUE(l10n_info()$`UTF-8`)) stop("Run the tests in a UTF-8 locale, e.g. LC_ALL=C.UTF-8 Rscript tests/run_tests.R")
has_quanteda <- requireNamespace("quanteda", quietly = TRUE)
has_stringi <- requireNamespace("stringi", quietly = TRUE)

test_that("RTL visual order keeps numbers, symbols and brackets intact", {
  skip_if_not(has_stringi)
  expect_equal(sna_visual_rtl("שנת 2020-2021"), "2020-2021 תנש")
  expect_equal(sna_visual_rtl("חינוך (קהילה)"), "(הליהק) ךוניח")
  expect_equal(sna_visual_rtl("שלום, עולם"), "םלוע ,םולש")
  expect_equal(sna_visual_rtl("קורונה 3.5%"), "3.5% הנורוק")
  expect_equal(sna_visual_rtl("מחיר $5 café"), "café $5 ריחמ")      # nothing dropped
  expect_equal(sna_visual_rtl("מרכז_קהילה"), "הליהק_זכרמ")
  expect_equal(sna_visual_rtl(c("covid_19", NA)), c("covid_19", NA)) # no Hebrew: unchanged
})

# Reference: apply single-token rules one by one, as the original loop did.
sequential_map <- function(tokens, original, replacement) {
  for (i in seq_along(original)) tokens[!is.na(tokens) & tokens == original[i]] <- replacement[i]
  tokens[tokens == ""] <- NA  # deleted -> padding
  tokens
}
resolved_map <- function(tokens, original, replacement) {
  r <- sna_resolve_single_mappings(original, replacement)
  tokens[tokens %in% r$delete] <- NA
  hit <- match(tokens, r$from); tokens[!is.na(hit)] <- r$to[hit[!is.na(hit)]]
  tokens
}

test_that("resolved single-word mappings equal sequential application", {
  # chains, deletion reached through a chain, deletion BEFORE a rule that produces the deleted type
  o <- c("a", "b", "x", "y", "d", "e")
  r <- c("b", "c", "y", "",  "",  "d")
  toks <- c("a", "b", "c", "x", "y", "d", "e", "z")
  expect_identical(resolved_map(toks, o, r), sequential_map(toks, o, r))
  set.seed(1)
  vocab <- letters[1:8]
  for (k in 1:300) {
    n <- sample(1:8, 1)
    o <- sample(vocab, n)                       # originals are unique after normalization
    r <- sample(c(vocab, ""), n, replace = TRUE)
    toks <- sample(vocab, 50, replace = TRUE)
    expect_identical(resolved_map(toks, o, r), sequential_map(toks, o, r))
  }
})

test_that("vectorized quanteda mapping equals the original rule-by-rule loop", {
  skip_if_not(has_quanteda)
  loop_apply <- function(tok, mp) {
    for (i in seq_len(nrow(mp))) {
      pattern <- quanteda::phrase(mp$Original[i])
      tok <- if (mp$Replacement[i] == "")
        quanteda::tokens_remove(tok, pattern, valuetype = "fixed", case_insensitive = FALSE, padding = TRUE)
      else quanteda::tokens_replace(tok, pattern, list(mp$Replacement[i]), valuetype = "fixed", case_insensitive = FALSE)
    }
    tok
  }
  tok <- quanteda::tokens(c("a b c d e", "x y a a b", "e d c b a z", "b c", "tel aviv a"))
  mp <- data.frame(Original = c("tel aviv", "a b", "a", "b", "c", "z"),
                   Replacement = c("tel_aviv", "ab", "b", "c", "", "e"))
  expect_identical(as.list(sna_apply_mappings(tok, mp)), as.list(loop_apply(tok, mp)))
})

test_that("scaled informative prior gives calibrated z under the null", {
  set.seed(3); V <- 3000; p <- rgamma(V, .3); p <- p / sum(p)
  A <- rmultinom(1, 50000, p)[, 1]; B <- rmultinom(1, 50000, p)[, 1]
  names(A) <- names(B) <- paste0("w", seq_len(V)); keep <- A + B > 0
  z_full <- sna_log_odds_counts(A[keep], B[keep], prior = "informative")$z
  z_scaled <- sna_log_odds_counts(A[keep], B[keep], prior = "informative_scaled", prior_scale = 1000)$z
  expect_lt(sd(z_full), 0.7)              # documents the conservative full-count prior
  expect_gt(sd(z_scaled), 0.8); expect_lt(sd(z_scaled), 1.05)
})

test_that("resampling plan draws the same rows as before, quickly", {
  ids <- as.character(rep(1:5000, each = 4))
  plan <- list(idsA = ids, unitsA = unique(ids), idsB = ids, unitsB = unique(ids), joint = FALSE)
  old_draw <- function(plan) {
    dA <- plan$unitsA[sample.int(length(plan$unitsA), length(plan$unitsA), replace = TRUE)]
    dB <- plan$unitsB[sample.int(length(plan$unitsB), length(plan$unitsB), replace = TRUE)]
    list(A = unlist(lapply(dA, function(id) which(plan$idsA == id)), use.names = FALSE),
         B = unlist(lapply(dB, function(id) which(plan$idsB == id)), use.names = FALSE))
  }
  set.seed(9); a <- old_draw(plan); set.seed(9); b <- sna_draw_resample(plan)
  expect_identical(a, b)
  big <- as.character(1:20000)
  plan2 <- list(idsA = big, unitsA = big, idsB = big, unitsB = big, joint = FALSE,
                rowsA = split(seq_along(big), factor(big, levels = big)), rowsB = split(seq_along(big), factor(big, levels = big)))
  expect_lt(system.time(sna_draw_resample(plan2))[["elapsed"]], 1)
})

test_that("best-of-restarts partition is at least as modular as a single run", {
  set.seed(5)
  g <- sample_sbm(120, matrix(c(.15, .02, .02, .02, .15, .02, .02, .02, .15), 3), c(40, 40, 40))
  E(g)$weight <- runif(ecount(g), .5, 3)
  set.seed(1); single <- modularity(g, membership(cluster_louvain(g)), weights = E(g)$weight)
  set.seed(1); best <- sna_best_partition(g, "Louvain", restarts = 15)
  expect_gte(best$q, single - 1e-12)
  expect_length(best$q_runs, 15)
  expect_length(sna_best_partition(g, "Walktrap", restarts = 15)$q_runs, 1)
})

test_that("hypergeometric p-values match one-sided Fisher tests", {
  n11 <- c(5, 2, 10); n1 <- c(20, 30, 12); n2 <- c(15, 10, 40); N <- 200
  fisher <- mapply(function(a, r1, c1) fisher.test(matrix(c(a, r1 - a, c1 - a, N - r1 - c1 + a), 2),
                                                    alternative = "greater")$p.value, n11, n1, n2)
  h <- sna_hypergeom_pvalues(n11, n1, n2, N, n_terms = 10)
  expect_equal(h$p, fisher, tolerance = 1e-10)
  expect_equal(h$q, p.adjust(h$p, "BH", n = 45))
})

test_that("community profile counts internal/external ties and E-I index", {
  g <- graph_from_literal(a - b, b - c, a - c, c - d, d - e, e - f, d - f)
  E(g)$weight <- 1; V(g)$Strength <- strength(g)
  s <- sna_community_summary(g, c(1, 1, 1, 2, 2, 2))
  expect_equal(s$Internal_edges, c(3, 3)); expect_equal(s$External_edges, c(1, 1))
  expect_equal(s$EI_index, c(-0.5, -0.5)); expect_equal(s$Internal_density, c(1, 1))
})

test_that("label selection and distance transforms", {
  expect_equal(sna_label_selection(c(5, 1, 3, 3), "top", 2), c(TRUE, FALSE, TRUE, TRUE))  # ties kept
  expect_equal(sna_label_selection(c(.2, .01), "threshold", threshold = .1), c(TRUE, FALSE))
  expect_equal(sna_distance_weights(c(1, 2)), c(1, .5))
  expect_error(sna_distance_weights(c(.5, 2), "neglog"))
  expect_true(all(sna_distance_weights(c(.5, 1), "neglog") > 0))
})

test_that("corpus prefix suggestions need an attested base word and flag ambiguity", {
  skip_if_not(has_stringi)
  terms <- c("ממשלה", "בממשלה", "והממשלה", "כנסת", "ובכנסת", "בחירות", "חירות", "הלך", "covid")
  freq  <- c(100, 30, 10, 40, 5, 80, 3, 10, 9)
  pc <- sna_prefix_candidates(terms, freq)
  expect_equal(pc$Suggested[match(c("בממשלה", "והממשלה", "ובכנסת"), pc$Original)], c("ממשלה", "ממשלה", "כנסת"))
  expect_equal(pc$Confidence[pc$Original == "בחירות"], "check")      # stem rarer than the word
  expect_false("הלך" %in% pc$Original)                               # 2-letter stem not allowed by default
  expect_false("covid" %in% pc$Original)
  comb <- sna_combine_morph(pc, existing = "ובכנסת", unsplit = "בממשלה")
  expect_false("ובכנסת" %in% comb$Original)                          # already mapped
  expect_equal(comb$Confidence[comb$Original == "בממשלה"], "check")  # the model disputes the split: always for review
  pc2 <- sna_prefix_candidates(c("ממשלה", "בממשלה"), c(100, 40))
  expect_equal(pc2$Confidence, "high")
  comb2 <- sna_combine_morph(pc2, unsplit = "בממשלה")
  expect_equal(comb2$Confidence, "check")
  expect_equal(sna_combine_morph(pc2)$Confidence, "high")            # not disputed: corpus evidence stands
})

test_that("UDPipe suggestions split prefixes structurally", {
  skip_if_not(requireNamespace("udpipe", quietly = TRUE))
  model <- tryCatch(sna_udpipe_model("models"), error = function(e) NULL)
  skip_if(is.null(model), "Hebrew UDPipe model not downloaded")
  terms <- c("ממשלה", "בממשלה", "לביתו", "בית", "בחירות")
  u <- sna_udpipe_candidates(terms, c(100, 30, 4, 20, 50), model, "segment")
  expect_equal(u$Suggested[match(c("בממשלה", "לביתו"), u$Original)], c("ממשלה", "בית"))
  expect_true("בחירות" %in% attr(u, "unsplit"))
  # The ה of an infinitive / hif'il form is not an article after ל / ב / כ.
  w <- sna_udpipe_candidates(c("להיקרא", "להנפיק", "להפנים", "יקרא", "פנים", "להצעתו", "הצעה"),
                             c(5, 5, 5, 5, 20, 3, 10), model, "segment")
  expect_false(any(c("להיקרא", "להנפיק", "להפנים") %in% w$Original))
})

test_that("author cap keeps at most N per source, reproducibly, and leaves the RNG alone", {
  ids <- c(rep("a", 10), rep("b", 3), NA, "")
  set.seed(99); before <- runif(1); set.seed(99)
  k1 <- sna_author_cap(ids, 4, seed = 1); after <- runif(1)
  expect_equal(before, after)
  expect_equal(sum(k1[ids %in% "a"]), 4); expect_true(all(k1[ids %in% "b"])); expect_true(all(k1[14:15]))
  expect_identical(k1, sna_author_cap(ids, 4, seed = 1))
  expect_equal(sna_author_concentration(c("a", "a", "a", "b"))$top10_share, .75)
})

test_that("author-level permutation is calibrated where token-level tests are not", {
  skip_if_not(has_quanteda)
  set.seed(7); V <- 300; base <- rgamma(V, .5); base <- base / sum(base); vocab <- paste0("w", 1:V)
  grp <- function(n, tag) {
    docs <- character(); ids <- character()
    for (a in seq_len(n)) { pa <- rgamma(V, base * 50); nd <- rpois(1, 25) + 1
      docs <- c(docs, replicate(nd, paste(sample(vocab, 12, TRUE, pa), collapse = " "))); ids <- c(ids, rep(paste0(tag, a), nd)) }
    list(d = quanteda::dfm(quanteda::tokens(docs)), ids = ids)
  }
  A <- grp(25, "a"); B <- grp(25, "b")
  perm <- sna_permutation_scores(A$d, B$d, A$ids, B$ids, B = 499, seed = 1)
  lo <- sna_compute_log_odds(A$d, B$d, prior = "informative_scaled")
  k <- match(perm$term, lo$term)
  expect_equal(perm$stat, lo$z[k], tolerance = 1e-8)                 # same statistic
  frequent <- (Matrix::colSums(quanteda::dfm_match(A$d, perm$term)) + Matrix::colSums(quanteda::dfm_match(B$d, perm$term))) >= 20
  expect_gt(mean(lo$p_value[k][frequent] < .05), .2)                  # token test: many false positives
  expect_lt(mean(perm$p_perm[frequent] < .05), .1)                    # permutation: near nominal
  expect_error(sna_permutation_scores(A$d, B$d, A$ids, c("a1", B$ids[-1]), B = 99), "both groups")
  pk <- sna_permutation_scores(A$d, B$d, A$ids, B$ids, B = 199, statistic = "keyness")
  expect_true(all(pk$p_perm > 0 & pk$p_perm <= 1))
  # paired design: identical A and B -> statistic 0, p = 1
  pp <- sna_permutation_scores(A$d, A$d, A$ids, A$ids, B = 99, paired = TRUE)
  expect_true(all(abs(pp$stat) < 1e-8)); expect_true(all(pp$p_perm == 1))
})

test_that("broken X-preview links are removed, Hebrew slashes kept", {
  skip_if_not(has_stringi)
  x <- sna_strip_url_fragments(c("טקסט https:// x.com/ExampleUser/stat /ExampleUser/status/00000123456 …",
                                 "ראו example.org/articles/1 ו/או 7/06"))
  expect_false(any(grepl("x.com|ExampleUser|example|https", x)))
  expect_true(grepl("ו/או 7/06", x[2]))
})

test_that("negations attach to the next content word and keep positions", {
  skip_if_not(has_quanteda)
  t <- quanteda::tokens(c("הוא לא היה מוכן לזה", "אין תשובה", "לא לא", "זה לא"), padding = TRUE)
  t <- quanteda::tokens_remove(t, c("היה", "הוא", "זה", "לזה"), padding = TRUE)
  a <- as.list(sna_attach_negation(t, c("לא", "אין")))
  expect_equal(a[[1]], c("", "", "", "לא_מוכן", ""))   # skips the removed stopword, same length
  expect_equal(a[[2]], c("", "אין_תשובה"))
  expect_true(all(a[[3]] == "")); expect_true(all(a[[4]] == ""))
})

sim_compare <- function(seed, nested = TRUE, effect = FALSE, n_auth = 30) {
  set.seed(seed); V <- 50; base <- rgamma(V, 1); rows <- list(); grp <- au <- character()
  for (a in seq_len(n_auth)) {
    pa <- rgamma(V, base * 3); nd <- rpois(1, 15) + 2
    for (d in seq_len(nd)) {
      g <- if (nested) c("A", "B")[1 + (a > n_auth / 2)] else sample(c("A", "B"), 1)
      w <- unique(sample(V, 6, TRUE, pa))
      if (effect && g == "A" && runif(1) < .4) w <- unique(c(w, 1, 2))
      rows[[length(rows) + 1]] <- w; grp <- c(grp, g); au <- c(au, paste0("u", a))
    }
  }
  X <- Matrix::sparseMatrix(i = rep(seq_along(rows), lengths(rows)), j = unlist(rows), x = 1,
                            dims = c(length(rows), V), dimnames = list(NULL, paste0("t", 1:V)))
  list(X = X, g = grp, u = au)
}

test_that("network comparison picks the design and is calibrated under the null", {
  d <- sim_compare(1)
  r <- sna_network_compare(d$X, d$g, d$u, B = 199, min_units = 3)
  expect_match(r$info$design, "authors permuted between groups")
  expect_true(all(r$edges$p > 0 & r$edges$p <= 1)); expect_true(all(r$edges$q >= r$edges$p))
  edge_rates <- sapply(2:9, function(s) { d <- sim_compare(s, nested = FALSE)
    rr <- sna_network_compare(d$X, d$g, d$u, B = 99, min_units = 3); mean(rr$edges$p < .05) })
  expect_lt(mean(edge_rates), .08)                                   # near nominal 5%
  d2 <- sim_compare(2, nested = FALSE)
  expect_match(sna_network_compare(d2$X, d2$g, d2$u, B = 99, min_units = 3)$info$design, "within each author")
  expect_match(sna_network_compare(d$X, d$g, NULL, B = 99, min_units = 3)$info$design, "documents")
})

test_that("a planted association difference is found; pair restriction works", {
  d <- sim_compare(3, effect = TRUE)
  r <- sna_network_compare(d$X, d$g, d$u, B = 499, min_units = 3)
  planted <- r$edges$from == "t1" & r$edges$to == "t2"
  expect_true(any(planted)); expect_gt(r$edges$difference[planted], 0)
  expect_lte(r$edges$p[planted], 2 / 500)
  r2 <- sna_network_compare(d$X, d$g, d$u, B = 99, min_units = 3, pairs_keep = data.frame(from = c("t2", "t3"), to = c("t1", "t4")))
  expect_lte(nrow(r2$edges), 2); expect_true("t1" %in% c(r2$edges$from, r2$edges$to))
  expect_equal(sna_compare_edge_stat(10, 4, 4, 0, "npmi"), 0)            # positive nPMI: never together = no association
  expect_equal(sna_compare_edge_stat(10, 10, 10, 10, "npmi"), 1)
})

test_that("centralities, CS coefficient and rank intervals", {
  set.seed(4); g <- sample_gnp(40, .15); E(g)$weight <- runif(ecount(g), .2, 2); V(g)$name <- paste0("w", 1:40)
  ce <- sna_centralities(g)
  expect_equal(ce$Strength, as.numeric(strength(g)))
  expect_equal(sna_align_centrality(ce, c("w1", "zz"), "Degree"), c(unname(degree(g)[1]), 0))
  props <- seq(.1, .7, .1)
  cors <- list(rep(.9, 20), rep(.85, 20), c(rep(.8, 19), .5), rep(.6, 20), rep(.9, 20), rep(.9, 20), rep(.9, 20))
  expect_equal(sna_cs_coefficient(cors, props), .3)                 # stops at the first failing proportion
  expect_equal(sna_cs_coefficient(list(rep(.5, 10)), .1), 0)
  ref <- c(10, 5, 1); smp <- rbind(c(10, 5, 1), c(4, 6, 1), c(9, 3, 2))
  rs <- sna_rank_summary(ref, smp, c("a", "b", "c"), top_n = 1)
  expect_equal(rs$term, c("a", "b", "c")); expect_equal(rs$top_share, c(2/3, 1/3, 0))
})

test_that("resolution profile finds a stable plateau on planted communities", {
  set.seed(8)
  g <- sample_sbm(90, matrix(c(.3, .01, .01, .01, .3, .01, .01, .01, .3), 3), c(30, 30, 30))
  E(g)$weight <- 1; V(g)$name <- paste0("v", 1:90)
  truth <- rep(1:3, each = 30)
  rp <- sna_resolution_profile(g, "Leiden", c(.5, 1, 1.5), restarts = 5, reference = truth)
  expect_equal(rp$communities[rp$resolution == 1], 3)
  expect_gt(rp$restart_agreement[rp$resolution == 1], .95)
  expect_gt(rp$ari_reference[rp$resolution == 1], .95)
  expect_error(sna_resolution_profile(g, "Walktrap"), "Louvain and Leiden")
})

test_that("Curveball within strata keeps row sums, column sums and per-stratum column sums", {
  set.seed(2)
  m <- Matrix::Matrix((matrix(runif(40 * 12), 40) < .3) * 1, sparse = TRUE)
  st <- rep(c("a", "b", "c", "d"), each = 10)
  out <- sna_curveball(m, 2000, strata = st)
  expect_equal(Matrix::rowSums(out), Matrix::rowSums(m))
  expect_equal(Matrix::colSums(out), Matrix::colSums(m))
  for (k in unique(st)) expect_equal(Matrix::colSums(out[st == k, ]), Matrix::colSums(m[st == k, ]))
  expect_gt(attr(out, "changed_trades"), 0)
})

test_that("null diagnostics flag dense networks and degenerate nulls", {
  res <- list(observed = list(density = .9), model = "rewire", n_simulations = 10,
              null_models = list(transitivity = rep(.99, 10), avg_path_length = rnorm(10), modularity = rep(0, 10),
                                 assortativity = rnorm(10), core_density = rep(1, 10)))
  w <- sna_null_diagnostics(res)
  expect_true(any(grepl("very dense", w))); expect_true(any(grepl("transitivity, modularity, core_density", w)))
  res$observed$density <- .1; res$model <- "incidence"
  res$null_models <- lapply(res$null_models, function(x) rnorm(10))
  expect_true(any(grepl("Only 10 simulations", sna_null_diagnostics(res))))
  res$n_simulations <- 999
  expect_length(sna_null_diagnostics(res), 0)
})

test_that("author Gini uses the sorted formula (no n x n memory)", {
  set.seed(4); ids <- sample(paste0("a", 1:300), 3000, TRUE, prob = (1:300)^2)
  n <- as.numeric(table(ids))
  brute <- sum(outer(n, n, function(a, b) abs(a - b))) / (2 * length(n)^2 * mean(n))
  expect_equal(sna_author_concentration(ids)$gini, brute)
  expect_equal(sna_author_concentration(rep("x", 5))$gini, 0)
  big <- as.character(seq_len(60000))                       # one document per source
  expect_lt(system.time(g <- sna_author_concentration(big)$gini)[["elapsed"]], 5)
  expect_equal(g, 0)
})

test_that("disparity filter: a node's only edge is decided by the other endpoint", {
  ed <- data.frame(From = c("hub", "hub", "hub", "hub", "x", "p"), To = c("a", "b", "c", "leaf", "y", "q"),
                   Weight = c(50, 1, 1, 1, 3, 2), stringsAsFactors = FALSE)
  kept <- sna_disparity_filter(ed, .05)
  expect_setequal(paste(kept$From, kept$To), c("hub a", "x y", "p q"))   # weak pendant edges are dropped
  # hub-a: (1 - 50/53)^3 = 0.00018 < .05; hub-leaf: (1 - 1/53)^3 = 0.94
  expect_equal(nrow(sna_disparity_filter(ed, 1e-6)), 2)                  # only the isolated pairs remain
  expect_equal(nrow(sna_disparity_filter(ed[0, ], .05)), 0)
})

test_that("disparity filter uses a strict cutoff even at floating-point ties", {
  for (a in c(.01, .05, .1, .2)) {
    ed <- data.frame(From = "hub", To = c("a", "b"), Weight = c(1 / a - 1, 1))
    expect_equal(nrow(sna_disparity_filter(ed, a)), 0)
    expect_equal(nrow(sna_disparity_filter(ed, a - 1e-10)), 0)
    expect_equal(sna_disparity_filter(ed, a + 1e-10)$To, "a")
  }
  ed <- data.frame(From = "hub", To = c("a", "b", "c"), Weight = c(18, 1, 1))
  expect_equal(nrow(sna_disparity_filter(ed, .01)), 0)
  expect_equal(sna_disparity_filter(ed, .0100000001)$To, "a")
})

test_that("source minimum is scaled with the subset, and stays off when 0", {
  s <- list(min_edge_docs = 8, min_edge_sources = 3)
  expect_equal(sna_scale_cutoffs(s, .8)$min_edge_sources, 2)
  expect_equal(sna_scale_cutoffs(s, .1)$min_edge_sources, 1)
  expect_equal(sna_scale_cutoffs(s, 2)$min_edge_sources, 6)
  expect_equal(sna_scale_cutoffs(list(min_edge_sources = 0), .5)$min_edge_sources, 0)
})

test_that("cut-off scaling and community tracking", {
  s <- list(min_term_freq = 10, min_term_docs = 4, min_edge_docs = 8, weight_method = "count", filter_mode = "threshold", threshold_value = 8)
  z <- sna_scale_cutoffs(s, .25)
  expect_equal(c(z$min_term_freq, z$min_term_docs, z$min_edge_docs, z$threshold_value), c(2, 1, 2, 2))
  expect_equal(sna_scale_cutoffs(modifyList(s, list(weight_method = "npmi")), .5)$threshold_value, 8)
  tr <- sna_track_communities(c("a", "b", "c", "x"), c(1, 1, 2, 2), c("a", "b", "c"), c(5, 5, 7))
  expect_equal(tr$tracked_community, c(5L, 5L, 7L, 7L))
  expect_equal(tr$tracked_share, c(1, 1, .5, .5))                   # x is not in the reference
})

test_that("Krippendorff's alpha reproduces the published reference example", {
  # Krippendorff (2011), 4 observers x 12 units
  x <- t(rbind(c(1,2,3,3,2,1,4,1,2,NA,NA,NA), c(1,2,3,3,2,2,4,1,2,5,NA,3),
               c(NA,3,3,3,2,3,4,2,2,5,1,NA), c(1,2,3,3,2,4,4,1,2,5,1,NA)))
  expect_equal(round(sna_krippendorff_alpha(x, "nominal")$alpha, 3), .743)
  expect_equal(round(sna_krippendorff_alpha(x, "ordinal")$alpha, 3), .815)
  expect_equal(round(sna_krippendorff_alpha(x, "interval")$alpha, 3), .849)
  expect_equal(round(sna_krippendorff_alpha(x, "ratio")$alpha, 3), .797)
  expect_equal(sna_krippendorff_alpha(x, "nominal")$units, 11)          # unit 12 has one value only
  ci <- sna_alpha_bootstrap(x, "nominal", B = 200); expect_true(ci[1] < .743 && ci[2] > .743)
})

test_that("coded evidence files become a units x coders matrix", {
  d <- tempfile(); dir.create(d)
  base <- data.frame(text = c("t1", "t2", "t3"), .sna_source_row = c("4", "9", "12"), .sna_edge_from = "עיר", .sna_edge_to = "קהילה",
                     .sna_run_id = "r", coder_id = "", code = c("frame", "other", "frame"), memo = "", check.names = FALSE)
  write.csv(base, file.path(d, "dana.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  base$code <- c("frame", "frame", "frame"); base$coder_id <- "yossi"
  write.csv(base, file.path(d, "y.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cm <- sna_coding_matrix(file.path(d, c("dana.csv", "y.csv")))
  expect_equal(cm$coders, c("dana", "yossi")); expect_equal(dim(cm$matrix), c(3, 2))
  expect_equal(unname(cm$matrix[, "yossi"]), rep("frame", 3))
  expect_error(sna_coding_matrix(file.path(d, c("dana.csv", "dana.csv"))), "more than once")
})

test_that("coding matches by run, source row and unchanged text regardless of order", {
  files <- c(tempfile(fileext = ".csv"), tempfile(fileext = ".csv"))
  base <- data.frame(text = c("אב", "גד"), .sna_source_row = c("5", "9"), .sna_run_id = "r",
                     .sna_edge_from = "a", .sna_edge_to = "b", code = c("0", "1"))
  write <- function(d, i = 2) sna_write_csv(d, files[i])
  write(base, 1)
  write(base[2:1, ])
  expect_equal(sna_krippendorff_alpha(sna_coding_matrix(files)$matrix)$alpha, 1)
  write(transform(base, .sna_run_id = "other"))
  expect_error(sna_coding_matrix(files), "single network")
  write(transform(base, text = c("other", "text")))
  expect_error(sna_coding_matrix(files), "Conflicting text")
  write(base[names(base) != ".sna_source_row"])
  expect_error(sna_coding_matrix(files), "sna_source_row")
  base$.sna_item_hash <- sna_evidence_hash(base, "text")
  write(transform(base, text = c("other", "text")))
  expect_error(sna_coding_matrix(files), "changed since export")
})

test_that("alpha reports undefined draws and rejects invalid numeric codes", {
  x <- rbind(c(0, 0), c(1, 1))
  ci <- sna_alpha_bootstrap(x)
  expect_true(all(is.na(ci)))
  expect_equal(attr(ci, "valid"), 491)
  expect_true(all(is.na(sna_alpha_bootstrap(x, B = 10, documents = c("d", "d")))))
  expect_error(sna_krippendorff_alpha(rbind(c(-1, 1), c(2, 2)), "ratio"), "nonnegative")
  expect_error(sna_krippendorff_alpha(rbind(c(Inf, 1), c(2, 2)), "interval"), "finite")
})

test_that("vectorized date parser equals the row-by-row reference", {
  source(file.path("tests", "reference_parse_dates.R"), local = TRUE)
  source(file.path("R", "temporal.R"), local = TRUE)
  x <- c("2023-06-07", "2023-06-07T06:30:00Z", "2023-06-07 06:30:00", "2023-06-07T06:30:00.250Z", "2023-06-07T09:30:00+03:00",
         "2023-06-07T09:30:00+0300", "2023-06-07T09:30:00-14:30", "2023-02-30", "2023-06-07T24:00:00", "", NA, "garbage",
         "2023-03-24 02:30:00", "2023-10-29 01:30:00", "2023-10-29 00:30:00", "2023-06-07T06:30:00+15:00", " 2023-06-07 ")
  for (tz in c("UTC", "Asia/Jerusalem", "America/New_York")) {
    a <- sna_parse_dates(x, "iso", tz); b <- sna_parse_dates_reference(x, "iso", tz)
    expect_equal(a$epoch, b$epoch); expect_identical(a$reason, b$reason)
  }
  expect_identical(sna_parse_dates("2023-10-29 01:30:00", "iso", "Asia/Jerusalem")$reason, "ambiguous local time: provide a UTC offset")
  d <- c("07/06/2023", "07/06/2023 06:30:00", "31/02/2023", NA)
  for (f in c("dmy", "mdy")) expect_identical(sna_parse_dates(d, f)$reason, sna_parse_dates_reference(d, f)$reason)
  u <- c("1686119400", "1686119400123", "abc", "99999999999999")
  for (f in c("unix", "unix_ms")) expect_equal(sna_parse_dates(u, f)$epoch, sna_parse_dates_reference(u, f)$epoch)
})

# ---- Centrality and inference --------------------------------------
test_that("rank intervals: a word with centrality 0 is never in the top N; one node works", {
  ref <- c(10, 9, 8, 7, 6, 5, 4, 3, 2, 1)
  rs <- sna_rank_summary(ref, matrix(c(10, 9, 8, 0, 0, 0, 0, 0, 0, 0), nrow = 1), letters[1:10], top_n = 5)
  expect_equal(rs$top_share, c(1, 1, 1, rep(0, 7)))
  expect_equal(rs$rank_low[rs$term == "d"], 7)                       # ties share the average rank (4..10)
  one <- sna_rank_summary(5, matrix(c(5, 0, 3), ncol = 1), "a", top_n = 1)
  expect_equal(nrow(one), 1); expect_equal(one$top_share, 2/3)
})

test_that("CS coefficient counts collapsed subsamples as failures and sorts proportions", {
  expect_equal(sna_cs_coefficient(list(rep(.9, 100), c(rep(NA, 98), .75, .8)), c(.1, .7)), .1)
  expect_equal(sna_cs_coefficient(list(rep(.9, 20), rep(.9, 20)), c(.3, .1)), .3)
  expect_equal(sna_cs_coefficient(list(rep(NA_real_, 10)), .1), 0)
})

test_that("Hebrew prefixes exclude non-existent sequences (bh/lh/kh)", {
  p <- sna_hebrew_prefixes()
  expect_false(any(p %in% c("בה", "לה", "כה", "ובה", "ולה", "שבה")))
  expect_true(all(c("ה", "וה", "מה", "ומה", "שה", "כשה", "ב", "ל", "וב", "שב") %in% p))
  pc <- sna_prefix_candidates(c("להילחם", "ילחם", "בהחלט", "חלט", "מהבית", "בית", "והממשלה", "ממשלה"), c(5, 20, 30, 70, 4, 50, 6, 90))
  expect_false(any(c("להילחם", "בהחלט") %in% pc$Original))
  expect_equal(pc$Suggested[match(c("מהבית", "והממשלה"), pc$Original)], c("בית", "ממשלה"))
})

test_that("negations: no preposition 'al', prefixed forms recognized and joined in base form", {
  he <- sna_negation_terms("he")
  expect_false("אל" %in% he); expect_true(all(c("שלא", "ולא", "ואין", "שאין", "כשלא") %in% he))
  skip_if_not(has_quanteda)
  t <- quanteda::tokens(c("אמר שלא יגיע", "פנה אל הציבור", "ואין תשובה"), padding = TRUE)
  a <- as.list(sna_attach_negation(t, he))
  expect_true("לא_יגיע" %in% a[[1]]); expect_true("אל" %in% a[[2]]); expect_true("אין_תשובה" %in% a[[3]])
})

test_that("link repair keeps ordinary words with one slash", {
  x <- sna_strip_url_fragments(c("AI/ML research and/or policy, he/she said, 50 km/h, ו/או 7/06",
                                 "טקסט https:// x.com/ExampleUser/stat /ExampleUser/status/00000123456 …",
                                 "ביקורת https:// example.org/short-li nk-sample/ …"))
  for (w in c("AI/ML", "and/or", "he/she", "km/h", "ו/או", "7/06")) expect_true(grepl(w, x[1], fixed = TRUE))
  expect_false(any(grepl("ExampleUser|x.com|example|sample", x[2:3])))
})

test_that("Krippendorff's alpha is undefined (not 1, no crash) without variation", {
  expect_true(is.na(sna_krippendorff_alpha(matrix("frame", 5, 2))$alpha))
  expect_true(is.na(sna_krippendorff_alpha(matrix(c(1, 1, 1, 1, 1, 1), 3), "interval")$alpha))
})

test_that("network comparison refuses designs that cannot support a test, and warns", {
  X <- Matrix::sparseMatrix(i = rep(1:40, each = 3), j = rep(c(1, 2, 3), 40), x = 1, dims = c(40, 5), dimnames = list(NULL, paste0("t", 1:5)))
  g <- rep(c("A", "B"), each = 20)
  expect_error(sna_network_compare(X, g, rep(c("u1", "u2"), each = 20), B = 99, min_units = 1, min_docs = 1), "at least two authors")
  au <- c(rep(paste0("a", 1:10), each = 2), rep(paste0("b", 1:10), each = 2)); au[21] <- "a1"   # one author in both (row 21 is in B)
  expect_error(sna_network_compare(X, g, au, B = 99, min_units = 1, min_docs = 1), "Fewer than two authors")
  au2 <- c(rep(c("a1", "a2"), 10), rep(c("b1", "b2"), 10))
  r <- sna_network_compare(X, g, au2, B = 99, min_units = 1, min_docs = 1)
  expect_true(any(grepl("distinct ways", r$info$warnings)))            # only choose(4, 2) = 6 assignments
})

test_that("network correlation requires a defined observation and all permutation draws", {
  docs <- c("ac", "c", "abcd", "cd", "cd", "cd", "acd", "acd", "cd", "abc")
  X <- sapply(letters[1:4], function(term) as.numeric(grepl(term, docs)))
  groups <- ifelse(seq_along(docs) %in% c(1, 2, 3, 7, 10), "A", "B")
  compare <- function(x, statistic = "npmi") {
    sna_network_compare(Matrix::Matrix(x, sparse = TRUE), groups, min_units = 3,
                        statistic = statistic, B = 199, seed = 1234)
  }
  mixed <- compare(X)
  expect_equal(mixed$global$correlation, -.5)
  expect_gt(mixed$global$undefined_correlations, 0)
  expect_true(is.na(mixed$global$p_correlation))
  expect_true(all(is.finite(c(mixed$edges$p, mixed$nodes$p, mixed$global$p_top_k))))

  X[] <- 1
  constant <- compare(X)
  expect_true(is.na(constant$global$correlation))
  expect_true(is.na(constant$global$p_correlation))
  expect_equal(constant$global$undefined_correlations, 199)

  # a and b always occur together, c occurs in only three of ten documents.
  # Every five-document subset has unequal edge weights.
  X[4:10, "c"] <- 0
  valid <- compare(X, "rate")
  expect_equal(valid$global$undefined_correlations, 0)
  expect_equal(valid$global$p_correlation, 1)
})

test_that("null comparison counts undefined draws as exceedances instead of dropping the test", {
  set.seed(1)
  obs <- igraph::sample_gnp(30, .2)
  gen <- function(i) if (i %% 2) igraph::make_ring(30) else igraph::sample_gnp(30, .2)   # ring: assortativity undefined
  r <- sna_null_compare(obs, gen, B = 20, repeats = 1)
  expect_false(is.na(r$p_values$assortativity))
  expect_gte(r$p_values$assortativity, (1 + 10) / 21)                   # the 10 undefined draws count against
})

test_that("Holm retains all five planned network tests with missing observations", {
  raw <- c(transitivity = 1/101, avg_path_length = 2/101, modularity = 1/101,
           assortativity = NA_real_, core_density = 1)
  expected <- c(5/101, 6/101, 5/101, NA_real_, 1)
  expect_equal(unname(unlist(sna_null_holm(raw))), expected)
  expect_identical(sna_null_holm(as.list(raw)), sna_null_holm(raw))
  raw["assortativity"] <- .4
  expect_equal(unlist(sna_null_holm(raw)), stats::p.adjust(raw, "holm"))
  raw[] <- NA_real_
  expect_identical(sna_null_holm(raw), as.list(raw))
})

test_that("community tracking flags a reference community split across period communities", {
  tr <- sna_track_communities(c("a", "b", "c", "d"), c(1, 1, 2, 2), c("a", "b", "c", "d"), c(7, 7, 7, 7))
  expect_true(all(tr$tracked_split))
  tr2 <- sna_track_communities(c("a", "b", "c"), c(1, 1, 2), c("a", "b", "c"), c(7, 7, 8))
  expect_false(any(tr2$tracked_split))
})



test_that("a negation is not attached across the end of a sentence", {
  skip_if_not(has_quanteda)
  cfg <- sna_language_config(list(normalize_quotes = TRUE)); neg <- sna_negation_terms("he")
  run <- function(x) as.list(sna_attach_negation(sna_tokenize_language(x, cfg, sentence_marker = sna_negation_break), neg))[[1]]
  plain <- function(x) as.list(sna_tokenize_language(x, cfg))[[1]]
  a <- run("הוא אמר לא. הממשלה תתכנס מחר")
  expect_false(any(grepl("לא_", a, fixed = TRUE))); expect_true("הממשלה" %in% a)
  expect_equal(length(a), length(plain("הוא אמר לא. הממשלה תתכנס מחר")))      # positions unchanged
  expect_true("לא_ברור" %in% run("זה לא ברור. נקודה"))                        # inside the sentence
  expect_true("לא_תודה" %in% run("לא, תודה רבה"))                             # a comma is not a sentence end
  expect_false(any(grepl("אין_", run("\"אין!\" צבא נכנס"), fixed = TRUE)))      # closing quote after the mark
  expect_false(sna_negation_break %in% unlist(lapply(c("א. ב", "לא? כן", "סוף."), run)))
})

test_that("link repair keeps Hebrew lists and dates with several slashes", {
  expect_equal(trimws(sna_strip_url_fragments("ימין/מרכז/שמאל הצביעו")), "ימין/מרכז/שמאל הצביעו")
  expect_equal(trimws(sna_strip_url_fragments("ביום 7/06/2023 בבוקר")), "ביום 7/06/2023 בבוקר")
  expect_equal(trimws(sna_strip_url_fragments("/user/status/123 שלום")), "שלום")
  expect_equal(trimws(sna_strip_url_fragments("x.com/a/b שלום")), "שלום")
  expect_equal(trimws(sna_strip_url_fragments("status/1712345678901 שלום")), "שלום")
})

test_that("days for date comparisons respect the time zone of offset-less timestamps", {
  x <- c("2023-06-07 23:30:00", "2023-06-07T23:30:00+03:00", "not a date")
  utc <- sna_local_days(x, "iso", "UTC", "Asia/Jerusalem"); loc <- sna_local_days(x, "iso", "Asia/Jerusalem", "Asia/Jerusalem")
  expect_equal(as.character(utc$day[1:2]), c("2023-06-08", "2023-06-07"))    # read as UTC: 02:30 on the 8th
  expect_equal(as.character(loc$day[1:2]), c("2023-06-07", "2023-06-07"))
  expect_equal(loc$valid, c(TRUE, TRUE, FALSE))
})

test_that("CSV exports start with a byte-order mark and read back unchanged", {
  f <- tempfile(fileext = ".csv"); d <- data.frame(term = c("צה\"ל", "לא_ברור", NA), n = c(1.5, 2, NA), stringsAsFactors = FALSE)
  sna_write_csv(d, f)
  expect_identical(readBin(f, "raw", 3), as.raw(c(0xEF, 0xBB, 0xBF)))
  back <- utils::read.csv(f, fileEncoding = "UTF-8-BOM", encoding = "UTF-8", stringsAsFactors = FALSE)
  expect_equal(names(back), c("term", "n")); expect_equal(back$term, d$term); expect_equal(back$n, d$n)
})

test_that("signed keyness uses all four cells for every allocation", {
  skip_if_not(has_quanteda)
  y <- matrix(c(47,1,39,5,80,1,12,4,75,22,65,68,65,22,77,46), ncol = 2, byrow = TRUE,
              dimnames = list(paste0("u", 1:8), c("a", "b")))
  d <- quanteda::as.dfm(y)
  cells <- rbind(colSums(y[1:4, ]), colSums(y[5:8, ]))
  expected <- outer(rowSums(cells), colSums(cells)) / sum(cells)
  reference <- 2 * sum(cells * log(cells / expected))
  p <- sna_permutation_scores(d[1:4, ], d[5:8, ], 1:4, 5:8, B = 4999, seed = 123, statistic = "keyness")
  expect_equal(unname(p$stat), c(reference, -reference), tolerance = 1e-9)
  expect_equal(p$p_perm[1], p$p_perm[2])
  a <- t(combn(8, 4, function(i) colSums(y[i, ])))
  b <- matrix(colSums(y), nrow(a), 2, byrow = TRUE) - a
  g <- sna_score_stat(a, b, rowSums(a), rowSums(b), "keyness")
  expect_equal(unname(colSums(abs(g) >= abs(p$stat[1]) - 1e-9)), c(2, 2))
  expect_error(sna_score_stat(a, b, 0, rowSums(b), "keyness"), "contain tokens")
  both <- sna_score_stat(matrix(c(10,0), 1), matrix(c(0,10), 1), 10, 10, "keyness")
  expect_equal(as.numeric(both), c(1,-1) * 40 * log(2))
})

test_that("scaled prior metadata includes the actual floor and total", {
  skip_if_not(has_quanteda)
  y <- rbind(c(495000, rep(1, 10000)), c(495000, rep(0, 10000)))
  colnames(y) <- paste0("w", seq_len(ncol(y)))
  d <- quanteda::as.dfm(y)
  info <- attr(sna_compute_log_odds(d[1, ], d[2, ], prior = "informative_scaled"), "inference")
  expect_equal(info$prior_floor, .01)
  expect_equal(info$prior_total, 1090)
})

test_that("period ties are untracked while direct partition agreement uses shared terms", {
  track <- function(m) sna_track_communities(letters[1:4], m, letters[1:4], c(1,1,2,2))
  a <- track(c(1,2,1,2)); b <- track(c(1,2,2,1))
  expect_true(all(is.na(a$tracked_community)))
  z <- sna_period_agreement(a, b)
  expect_equal(z$shared_terms, 4)
  expect_equal(z$tracked_coverage, 0)
  expect_identical(z$tracked_community_agreement, NA_real_)
  expect_equal(z$partition_ari, -.5)
  expect_equal(sna_period_agreement(NULL, a)$shared_terms, 0)
  z <- sna_period_agreement(track(c(1,1,2,2)), track(c(2,2,1,1))[4:1, ])
  expect_equal(z$partition_ari, 1)
  expect_equal(z$tracked_community_agreement, 1)
})

test_that("perfect similarities cannot create epsilon-dominated harmonic ranks", {
  g <- igraph::graph_from_data_frame(data.frame(from = c("a","b"), to = c("b","c"), weight = c(1,.5)), directed = FALSE)
  for (transform in c("neglog", "complement")) {
    z <- sna_centralities(g, transform)
    expect_true(all(is.na(z$Harmonic)))
    expect_error(sna_align_centrality(z, z$name, "Harmonic"), "inverse")
    expect_true(all(is.finite(sna_align_centrality(z, z$name, "Strength"))))
  }
  expect_true(all(is.finite(sna_centralities(g, "inverse")$Harmonic)))
})

test_that("window support matches independent per-document FCMs across blocks", {
  skip_if_not(has_quanteda)
  t <- quanteda::tokens(c("a b a a b", "b stop a", "a", "", "a b", "c a c", "a b a", "b"))
  t <- quanteda::tokens_remove(t, "stop", padding = TRUE)
  d <- quanteda::dfm(t)
  ids <- c("one","one","two","two","one","three","two","three")
  e <- data.frame(From = c("b","c","b"), To = c("a","a","c"), Weight = 1)
  for (radius in 1:3) {
    ref <- vapply(seq_along(ids), function(i) {
      m <- as.matrix(quanteda::fcm(t[i], context = "window", window = radius, tri = FALSE))
      vapply(seq_len(nrow(e)), function(j) {
        if (all(c(e$From[j], e$To[j]) %in% rownames(m))) m[e$From[j], e$To[j]] else 0
      }, numeric(1))
    }, numeric(nrow(e)))
    r <- sna_edge_support(e, d, t, list(window_mode = "slide", context_window = radius, support_ids = ids))
    expect_equal(r$n_cooc, rowSums(ref))
    expect_equal(r$n_docs, rowSums(ref > 0))
    expect_equal(r$n_sources, colSums(rowsum(t(ref), ids) > 0))
    e0 <- e
    e0$n_cooc <- e0$n_docs <- numeric(nrow(e))
    e0$n_sources <- rep(NA_real_, nrow(e))
    expect_equal(sna_window_support(e0, t, radius, ids, block_tokens = 3), r)
  }
  z <- sna_edge_support(e, d, t, list(window_mode = "doc", support_ids = ids))
  expect_equal(z$n_docs, c(4,1,0))
  expect_equal(z$n_sources, c(2,1,0))
})

test_that("bounded pair expansion keeps the candidate order", {
  x <- Matrix::Matrix(diag(4) + 1, sparse = TRUE)
  x <- methods::as(methods::as(x, "generalMatrix"), "CsparseMatrix")
  i <- rep(1:4, 4); j <- rep(1:4, each = 4)
  expect_equal(sna_pair_incidence(x, i, j, limit = 6), x[, i] * x[, j])
})

test_that("source warning uses only selected rows and never discloses IDs", {
  d <- data.frame(author_id = c("secret", "b", "secret", NA, "", " ", "\u00a0"), account = 1:7)
  warn <- function(rows, source = "", unit = "") sna_repeated_source_warning(d, source, unit, rows, "ID")
  expect_null(warn(c(1, 2, 4:7)))
  expect_null(warn(1:7, unit = "author_id"))
  expect_null(warn(1:7, source = "account"))
  expect_match(warn(1:7), "2 of 7 selected rows")
  expect_false(grepl("secret", warn(1:7)))
  names(d)[1] <- "מחבר"
  expect_match(warn(1:3, NULL, NULL), "מחבר")
})

test_that("network comparison reports missing units only for otherwise eligible rows", {
  x <- Matrix::Matrix(matrix(1, 12, 3, dimnames = list(NULL, letters[1:3])), sparse = TRUE)
  x[2, ] <- 0
  groups <- c(rep("A", 6),rep("B", 5),NA)
  ids <- c(NA, "", "a","a","b","b","c","c","d","d","\u00a0",NA)
  r <- sna_network_compare(x,groups,ids,B=99,min_docs=1,min_units=1)
  expect_equal(r$info$missing_units,c(A=1,B=1))
  expect_equal(c(r$info$docs_A,r$info$docs_B),c(4,4))
  expect_true(any(grepl("no source ID",r$info$warnings)))
})

test_that("protected spellings can distinguish US from us", {
  skip_if_not(has_quanteda)
  apply_sw <- function(lowercase) {
    cfg <- list(lowercase = lowercase, use_builtin = FALSE, protected_terms = c("US", "שלום"))
    sw <- sna_effective_stopwords(c("us", "שלום", "other"), cfg)
    tok <- sna_tokenize_language("US us Us שלום OTHER", cfg)
    as.list(sna_filter_stopwords(tok, sw$words, sw$exceptions))[[1]]
  }
  expect_equal(apply_sw(FALSE), c("US", "", "", "שלום", ""))
  expect_equal(apply_sw(TRUE), c("us", "us", "us", "שלום", ""))
})

test_that("agreement needs two sources and a single target", {
  skip_if_not(has_stringi)
  p <- sna_prefix_candidates(c("ממשלה", "בממשלה"), c(100, 40))
  q <- p
  q$Source <- "UDPipe prefix"
  expect_equal(sna_combine_morph(p, q)$Confidence, "very high")
  expect_equal(sna_combine_morph(p, p)$Confidence, "high")
  q$Suggested <- "משל"
  expect_equal(sna_combine_morph(p, q)$Confidence, "check")
})

test_that("negation expressions retain internal stopwords and boundaries", {
  skip_if_not(has_quanteda)
  raw <- sna_tokenize_language(c("לא רק מדע", "אין ספק", "לא בלתי אפשרי",
    "לא כל כך ברור", "ושאינו מוכן", "לא?המשך", "Not Ready", "לא בהכרח"),
    list(lowercase = FALSE), sentence_marker = sna_negation_break)
  filtered <- sna_filter_stopwords(raw, c("רק", "כל", "כך", "בהכרח"))
  neg <- sna_negation_terms("mixed")
  z <- as.list(sna_attach_negation(filtered, neg, before_stopwords = raw))
  expect_equal(z[[1]], c("", "לא_רק", "מדע"))
  expect_equal(z[[2]], c("", "אין_ספק"))
  expect_equal(z[[3]], c("", "", "לא_בלתי_אפשרי"))
  expect_equal(z[[4]], c("", "", "", "לא_כל_כך_ברור"))
  expect_true("אינו_מוכן" %in% z[[5]])
  expect_true("המשך" %in% z[[6]])
  expect_true("Not_Ready" %in% z[[7]])
  expect_true("לא_בהכרח" %in% z[[8]])
  expect_true("לא_מדע" %in% as.list(sna_attach_negation(filtered, neg))[[1]])
})

test_that("partition agreement is label invariant and matches adjusted Rand", {
  set.seed(66)
  for (i in 1:60) {
    x <- sample(1:6, 80, TRUE)
    y <- sample(1:9, 80, TRUE)
    a <- sna_partition_stats(x, y)
    expect_equal(a$ari, igraph::compare(x, y, "adjusted.rand"), tolerance = 1e-10)
    expect_equal(a$jaccard[1], sum(x == x[1] & y == y[1]) / sum(x == x[1] | y == y[1]))
  }
  expect_equal(sna_partition_stats(c(8,8,9), c(3,3,1))$ari, 1)
  expect_true(is.na(sna_partition_stats(c(1,1), c(3,3))$ari))
  expect_true(is.na(sna_partition_stats(1:5000, 1:5000)$ari))
  expect_true(is.na(sna_partition_stats(1, 2)$ari))
  expect_error(sna_partition_stats(1:3, 1:2), "align")
})

test_that("community recovery penalizes lost terms, newcomers, splits and merges", {
  ref <- c(a=1, b=1, c=2, d=2, e=3)
  r <- sna_community_recovery(ref, c(new=9, b=9, a=9, c=9))
  expect_equal(r$retained, c(1,.5,0))
  expect_equal(r$best_jaccard, c(.5,.2,0))
  expect_equal(sna_community_recovery(ref, integer())$best_jaccard, rep(0,3))
  expect_equal(sna_community_recovery(ref, rev(ref)+12)$best_jaccard, rep(1,3))
  expect_equal(sna_community_recovery(ref, c(a=8,b=7))$best_jaccard, c(.5,0,0))
  expect_error(sna_community_recovery(ref, c(a=1,a=2)), "unique")
})

test_that("joint groups are invariant to labels and distinguish absence from a split", {
  x <- data.frame(Word=letters[1:5], Louvain=c(1,1,2,2,2), Leiden=c(3,3,1,1,1),
                  Infomap=1L, Walktrap=c(9,9,9,9,7))
  expect_equal(sna_joint_group(x), c(1,1,2,2,3))
  a <- sna_method_start(x,4)
  a <- sna_method_record(a,x[5:1,],1)
  a <- sna_method_record(a,x[-1,],2)
  y <- x; y$Leiden[1] <- 7
  a <- sna_method_record(a,y,3)
  d <- sna_method_finish(a,1234,1,10)
  expect_equal(d$terms$all_present,c(2,2,3,3,3))
  expect_equal(d$terms$intact_draws,c(1,1,3,3,NA))
  expect_equal(d$terms$intact_share,c(.25,.25,.75,.75,NA))
  expect_equal(d$terms$together_when_present,c(.5,.5,1,1,NA))
  expect_equal(d$methods$one_group_draws,c(0,0,3,0))
  expect_equal(d$methods$valid[3],0)
  expect_true(is.na(d$methods$median[3]))
  expect_equal(d$pairs$full_ari[1],1)
  expect_equal(d$draws$shared,c(5,4,5,0))
  expect_equal(d$settings$nonempty,3)
})

test_that("all four algorithms agree with direct weighted fits", {
  g <- igraph::make_ring(9)
  igraph::V(g)$name <- letters[1:9]
  igraph::E(g)$weight <- rep(c(10, 7, 1), 3)
  x <- sna_method_memberships(g, 9, 1, 4)
  for (method in sna_method_names) {
    set.seed(9)
    m <- sna_best_partition(g, method, 1, 4)
    expect_identical(x[[method]], as.integer(m$membership))
    reused <- setNames(list(setNames(x[[method]], x$Word)[9:1]), method)
    expect_identical(sna_method_memberships(g, 9, 1, 4, reused), x)
  }
})

cat("All tests finished.\n")
