# End-to-end server test on a synthetic Hebrew corpus (shiny::testServer).
# Run from the project directory:  LC_ALL=C.UTF-8 Rscript tests/e2e_server.R
D <- tempfile("sna-e2e-"); dir.create(D)
local({
set.seed(42)
topics <- list(
  c("ממשלה","בחירות","כנסת","סיעות","קואליציה","הצבעה"),
  c("חינוך","מכללה","עיר","קמפוס","מחקר","השכלה"),
  c("כלכלה","מחירים","דיור","ריבית","משכורת","יוקר"),
  c("קורונה","חיסון","בריאות","בית_חולים","רופאים","מגפה"))
filler <- c("של","את","על","זה","גם","היום","כל","אני","לא")
n <- 600
docs <- character(n); group <- character(n); author <- character(n)
for (i in seq_len(n)) {
  t <- sample(length(topics), 1, prob = c(.3,.3,.2,.2))
  w <- c(sample(topics[[t]], sample(3:5,1)), sample(unlist(topics), 1), sample(filler, 3))
  if (runif(1) < .1) w <- c(w, "2020-2021", "#חדשות", "@user")
  if (runif(1) < .2) w <- c(w, "לא", sample(topics[[t]], 1))
  if (i %% 25 == 0) w <- sample(filler, 3)   # documents emptied by stopwords
  pre <- c("ב", "ה", "ו", "וה", "ל")
  k <- runif(length(w)) < .15 & w %in% unlist(topics) & !grepl("_", w)
  w[k] <- paste0(sample(pre, sum(k), TRUE), w[k])     # prefixed variants
  docs[i] <- paste(sample(w), collapse = " ")
  group[i] <- if (t <= 2 && runif(1) < .7) "A" else if (runif(1) < .5) "A" else "B"
  author[i] <- paste0("u", sample(1:150, 1))
}
docs[5] <- "RT @x ממשלה בחירות"
write.csv(data.frame(id = seq_len(n), text = docs, side = group, author = author,
                     date = format(as.Date("2026-01-01") + sample(0:9, n, TRUE))),
          file.path(D, "corpus.csv"), row.names = FALSE, fileEncoding = "UTF-8")
})
suppressPackageStartupMessages(source("app.R", encoding = "UTF-8"))
csv <- file.path(D, "corpus.csv")
failures <- character()
step <- function(name, expr) {
  t0 <- Sys.time()
  r <- tryCatch({ force(expr); "OK" }, error = function(e) paste("ERROR:", conditionMessage(e)))
  if (r != "OK") failures <<- c(failures, name)
  cat(sprintf("%-42s %s (%.1fs)\n", name, r, as.numeric(Sys.time() - t0, units = "secs")))
}
step("UI builds with all controls and the stylesheet", {
  html <- as.character(ui)
  ids <- c("datafile", "authorColumn", "negationMode", "suggestMorph", "freqToStopwords", "calcWeights", "usePermutation", "buildNetwork",
           "communitySummary", "runCompare", "runCS", "runResolution", "uploadCoding", "exportGraphSVG", "runTemporal")
  stopifnot(all(vapply(ids, function(i) grepl(paste0('id="', i, '"'), html, fixed = TRUE), logical(1))), grepl("styles.css", as.character(htmltools::renderTags(ui)$head), fixed = TRUE))
})
shiny::testServer(server, {
  session$setInputs(hasHeader = TRUE, docUnit = "paragraphs", lowercaseText = TRUE, textLanguage = "he",
    useIso = TRUE, dropHash = TRUE, removeNumbers = TRUE, removeSymbols = TRUE, removeUrls = TRUE,
    mainTab = "network")
  session$setInputs(datafile = list(name = "corpus.csv", size = file.size(csv), type = "text/csv", datapath = csv))
  session$setInputs(selectedColumn = "text")
  step("load + tokens", stopifnot(quanteda::ndoc(processed_tokens()) == 600))

  # vocabulary quick actions
  session$setInputs(showFreqTable = 1)
  f <- frequencyData()
  i_mem <- which(f$feature %in% c("ממשלה", "כנסת"))
  session$setInputs(mergeFreqTable_rows_selected = i_mem, freqMergeSelected = 1)
  step("merge selected -> mapping table", stopifnot(nrow(mergeTable()) == 1))
  f <- frequencyData(); stopifnot(sum(c("כנסת", "ממשלה") %in% f$feature) == 1)   # table refreshed itself after the merge
  session$setInputs(mergeFreqTable_rows_selected = which(f$feature == "היום"), freqToStopwords = 1)
  step("add selected to stopwords", stopifnot("היום" %in% stopwordList()))
  step("mapping applied in tokens", stopifnot(!mergeTable()$Original %in% quanteda::featnames(processed_dfm())))

  # author column: concentration, cap
  session$setInputs(authorColumn = "author", authorCap = 3)
  step("author cap excludes rows", { stopifnot(any(grepl("author cap", cleaningResult()$removed$.sna_exclusion_reason)),
                                               max(table(finalData()$author)) <= 3) })
  step("author concentration shown", stopifnot(!is.null(output$authorConcentration)))
  session$setInputs(authorCap = 0)
  step("cap off restores rows", stopifnot(nrow(finalData()) == 600))

  # negation handling
  session$setInputs(negationMode = "attach")
  step("negation attached to next word", { f <- quanteda::featnames(processed_dfm()); stopifnot(any(startsWith(f, "לא_")), !"לא" %in% f) })
  # stopwords and merges that name a negation phrase (created late in the pipeline)
  neg_terms <- sort(grep("^לא_", quanteda::featnames(processed_dfm()), value = TRUE))
  sw0 <- stopwordList(); mp0 <- mergeTable()
  stopwordList(c(sw0, neg_terms[1]))
  step("negation phrase as stopword is removed", stopifnot(!neg_terms[1] %in% quanteda::featnames(processed_dfm())))
  stopwordList(sw0); mergeTable(rbind(mp0, data.frame(Original = neg_terms[2], Replacement = "שלילה_מאוחדת")))
  step("negation phrase can be merged", { f <- quanteda::featnames(processed_dfm()); stopifnot(!neg_terms[2] %in% f, "שלילה_מאוחדת" %in% f) })
  mergeTable(mp0)
  # an expression that exists only after a merge is compounded everywhere
  step("compound formed after a merge", {
    tk <- as.list(make_tokens_processed(c("ראש הממשלה הודיע", "ראש ממשלה אמר", "ראש הממשלה נאם"),
      data.frame(Original = c("הממשלה", "ראש_ממשלה"), Replacement = c("ממשלה", "רהמ")), character(), TRUE, FALSE, "ראש ממשלה", TRUE, languageSettings(), 0))
    stopifnot(all(vapply(tk, function(x) "רהמ" %in% x && !any(c("ראש", "ממשלה", "ראש_ממשלה") %in% x), logical(1))))
  })
  # defaults of the unit selectors: once per upload, and "" is not a choice then
  step("author default is offered once per upload", {
    stopifnot(isTRUE(defaultPending$cmpUnitCol), isTRUE(defaultPending$csUnitCol), !isTRUE(defaultPending$authorColumn))
    session$setInputs(cmpUnitCol = "")
    stopifnot(retained_choice("cmpUnitCol", c("", "author"), "author", empty_is_unset = TRUE) == "author",
              retained_choice("cmpUnitCol", c("", "author"), "author") == "")
  })
  session$setInputs(negationMode = "remove")
  step("negation removed (default)", stopifnot(!any(startsWith(quanteda::featnames(processed_dfm()), "לא"))))

  # manual mapping with an invalid replacement is refused, processing keeps working
  n_map <- nrow(mergeTable())
  session$setInputs(originalWord = "עיר", replacementWord = "עיר (קהילה)", addMapping = 1)
  step("invalid manual mapping refused", { stopifnot(nrow(mergeTable()) == n_map); quanteda::ndoc(processed_tokens()) })

  # Hebrew morphology suggestions (corpus evidence; + UDPipe when the model is present)
  n_types0 <- quanteda::nfeat(processed_dfm())
  method <- if (length(list.files("models", "udpipe$"))) "segment" else "corpus"
  session$setInputs(morphMethod = method, morphMinStemChars = 3, morphMinStemFreq = 2, suggestMorph = 1)
  step(paste("morphology suggestions:", method), { x <- morphCandidates(); stopifnot(nrow(x) > 10, any(c("בעיר", "במכללה", "הכלכלה") %in% x$Original)) })
  session$setInputs(morphTable_rows_selected = which(morphCandidates()$Confidence %in% c("high", "very high")))
  step("preview source text before merging", {
    stopifnot(grepl("Row ", output$morphPreview$html), quanteda::nfeat(processed_dfm()) == n_types0)
  })
  session$setInputs(acceptMorph = 1)
  step("accept suggestions -> fewer types", { n1 <- quanteda::nfeat(processed_dfm()); cat("   types", n_types0, "->", n1, "\n"); stopifnot(n1 < n_types0) })

  session$setInputs(manualPhrase = "צירוף   ידני", addManualPhrase = 1, protectedTerms = "AI, WHO")
  session$setInputs(addManualPhrase = 2)
  step("manual phrases and protected words", {
    stopifnot(identical(compoundList(), "צירוף ידני"), identical(languageSettings()$protected_terms, c("AI", "WHO")))
  })

  # network build, several configurations
  base <- list(edgeWeightMethod = "count", edgeThreshold = 2, useQuantile = FALSE, useBackbone = FALSE, useHypergeom = FALSE,
    nodeFilterType = "degree", minNodeDegree = 1, giantOnly = FALSE, communityAlgorithm = "Louvain", communityResolution = 1,
    communityRestarts = 10, distanceTransform = "inverse", computeStability = FALSE, windowMode = "doc", contextWindow = 3,
    minTermFreq = 1, minTermDocs = 1, minEdgeDocs = 1, minEdgeSources = 0, supportSourceCol = "",
    nodeSizeMetric = "degree", nodeColorMode = "community", layout = "stress", showLabels = TRUE, labelMode = "top", labelTopN = 20,
    labelSize = 4, nodeSize = 1, nodeAlpha = .8, edgeAlpha = .8, edgeThickness = 1, showUnstableEdges = FALSE, normalizeLayout = FALSE)
  do.call(session$setInputs, base)
  session$setInputs(buildNetwork = 1)
  step("build: count / threshold", { nd <- networkData(); stopifnot(nrow(nd$nodes) > 5, !is.null(nd$settings$n_docs_active)) })
  cat("   nodes", nrow(networkData()$nodes), "edges", nrow(networkData()$edges), "Q", round(networkData()$modularity, 3),
      "| docs active", networkData()$settings$n_docs_active, "of", nrow(networkData()$snapshot$data), "\n")
  step("static plot (app)", { png(file.path(D, "app_plot.png"), 1400, 1100, res = 120); print(current_network_plot("app")); dev.off() })
  session$setInputs(layout = "community_circles", communitySpacing = 1.5, normalizeLayout = FALSE)
  step("layout is reproducible and separation does not rerun it", {
    l1 <- graphLayout(); session$setInputs(normalizeLayout = TRUE, communitySeparation = .5); session$setInputs(normalizeLayout = FALSE)
    l2 <- graphLayout(); stopifnot(isTRUE(all.equal(l1$x, l2$x)), isTRUE(all.equal(l1$y, l2$y))) })
  session$setInputs(layout = "stress")
  session$setInputs(useQuantile = TRUE); session$setInputs(useHypergeom = TRUE)
  step("edge filters are mutually exclusive", stopifnot(isTRUE(liveInput$useHypergeom)))
  session$setInputs(useQuantile = FALSE, useHypergeom = FALSE)
  step("community profile", { cs <- communitySummary(); stopifnot(nrow(cs) >= 2); print(cs[, c("Community","Nodes","EI_index","Top_terms")]) })
  step("community colours match both maps", {
    scheme <- community_style(networkData()$nodes$Community)
    nodes <- colour_vis_nodes(networkData()$nodes)
    stopifnot(identical(nodes$color, scheme$colours), length(scheme$palette) > 0)
    many <- community_style(rep(1:10, 1:10))
    stopifnot(length(many$palette) == 9, !anyNA(many$colours), many$group[1] == "other")
  })
  step("interactive network", output$visNetworkPlot)
  step("kwic network", output$netForKwic)

  session$setInputs(edgeWeightMethod = "npmi", useHypergeom = TRUE, hypergeomAlpha = .05, distanceTransform = "neglog", buildNetwork = 2)
  step("build: npmi / hypergeom / -log", { nd <- networkData(); stopifnot(all(nd$edges$q_hyper < .05)) })
  cat("   nodes", nrow(networkData()$nodes), "edges", nrow(networkData()$edges), "\n")
  session$setInputs(distanceTransform = "neglog", edgeWeightMethod = "count", buildNetwork = 3)
  step("guard: -log with counts -> no network", stopifnot(is.null(networkData())))
  session$setInputs(distanceTransform = "inverse", useHypergeom = FALSE, useBackbone = TRUE, backboneAlpha = .2,
                    communityAlgorithm = "Leiden", buildNetwork = 4)
  step("build: backbone / Leiden", stopifnot(nrow(networkData()$nodes) > 0))
  session$setInputs(useBackbone = FALSE, communityAlgorithm = "Louvain", windowMode = "slide", buildNetwork = 5)
  step("build: sliding window", stopifnot(nrow(networkData()$nodes) > 0))
  session$setInputs(windowMode = "doc", computeStability = TRUE, stabilityRuns = 20, buildNetwork = 6)
  step("build: count + node stability", stopifnot(all(is.finite(networkData()$nodes$Stability))))

  # network comparison
  session$setInputs(cmpMode = "values", cmpColumn = "side", cmpLevelsA = "A", cmpLevelsB = "B", cmpUnitCol = "author",
                    cmpStatistic = "npmi", cmpReferenceEdges = TRUE, cmpMinUnits = 3, cmpPermutations = 199, cmpTopK = 50, cmpPlotQ = .1, runCompare = 1)
  step("unit defaults are used up by the first build", stopifnot(!isTRUE(defaultPending$cmpUnitCol), !isTRUE(defaultPending$csUnitCol)))
  step("compare networks: column values", { r <- compareResults(); stopifnot(nrow(r$edges) > 0, grepl("within", r$info$design)) })
  step("equal weights have no direction", {
    equal <- compareResults()
    equal$edges$difference <- 0
    stopifnot(grepl("All tested edge strengths are equal", tryCatch({cmp_plot(equal); ""}, error = conditionMessage)))
  })
  step("difference network plot", { png(file.path(D, "cmp.png"), 1200, 900); print(cmp_plot(compareResults())); dev.off() })
  session$setInputs(cmpMode = "dates", cmpDateColumn = "date", cmpDateFormat = "iso", cmpTimezone = "Asia/Jerusalem",
                    cmpAStart = "2026-01-01", cmpAEnd = "2026-01-04", cmpBStart = "2026-01-06", cmpBEnd = "2026-01-10", cmpUnitCol = "", runCompare = 2)
  step("compare networks: date ranges", { r <- compareResults(); stopifnot(grepl("documents", r$info$design), r$info$docs_A > 0) })
  session$setInputs(cmpMode = "values")

  step("document comparison warns about repeated authors in the frozen data",
       stopifnot(any(grepl("occur on multiple rows", compareResults()$info$warnings))))
  step("pending comparison settings flagged", stopifnot(grepl("Controls changed", output$cmpSummary),
    "documents" %in% names(compareResults()$edges)))
  # evidence export -> two coders -> Krippendorff's alpha
  session$setInputs(evidenceEdge = "1", evidenceN = 30, evidenceSeed = 1)
  step("evidence coding round trip + alpha", {
    stopifnot(identical(readBin(output$exportEvidence, "raw", 3), as.raw(c(0xEF, 0xBB, 0xBF))))   # byte-order mark for Excel
    ev <- read.csv(output$exportEvidence, colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8-BOM", encoding = "UTF-8")
    stopifnot(names(ev)[1] == "id", any(grepl("\\p{Hebrew}", ev$text, perl = TRUE)))
    set.seed(5); c1 <- sample(c("frame", "other"), nrow(ev), TRUE); c2 <- ifelse(runif(nrow(ev)) < .85, c1, ifelse(c1 == "frame", "other", "frame"))
    f1 <- file.path(D, "coder_a.csv"); f2 <- file.path(D, "coder_b.csv")
    ev$code <- c1; sna_write_csv(ev, f1)                                    # one coder file with the mark, one without
    ev$code <- c2; write.csv(ev[rev(seq_len(nrow(ev))), ], f2, row.names = FALSE, fileEncoding = "UTF-8")
    session$setInputs(uploadCoding = data.frame(name = c("coder_a.csv", "coder_b.csv"), size = file.size(c(f1, f2)), type = "text/csv", datapath = c(f1, f2)),
                      alphaLevel = "nominal")
    a <- alphaResults(); stopifnot(a$overall$units == nrow(ev), a$overall$alpha > .3, a$overall$alpha < 1, length(a$coders) == 2,
      grepl("draws defined", output$alphaSummary), ".sna_item_hash" %in% names(ev)) })

  # time comparison (per-day networks, scaled cut-offs, tracked communities)
  session$setInputs(timeColumn = "date", timeFormat = "iso", timeSourceTZ = "UTC", timeZone = "Asia/Jerusalem", timeUnit = "day",
                    timeStart = "", timeEnd = "", timeCustom = "", timeInvalid = "error", timeScaleCutoffs = TRUE, runTemporal = 1)
  step("time comparison with tracked communities", { r <- temporalState$results()
    stopifnot(nrow(r$periods) == 10, "tracked_community" %in% names(r$nodes), "tracked_community_agreement" %in% names(r$changes),
              grepl("scaled", r$settings$cutoffs)) })

  # validation, bootstrap, sensitivity
  session$setInputs(nullModel = "rewire", nullMixing = 5, nSimulations = 100, runValidation = 1)
  step("null model (rewire) + diagnostics", { out <- capture.output(output$validationSummary); stopifnot(any(grepl("WARNING", out))) })
  session$setInputs(authorColumn = "side", nullModel = "incidence", nullWithinAuthor = TRUE, nullMixing = 2, nSimulations = 100, minEdgeSources = 0, runValidation = 2)
  step("incidence uses the saved author column", stopifnot(grepl("within authors ('author')", validationResults()$description, fixed = TRUE)))
  session$setInputs(nullModel = "rewire", authorColumn = "author")
  session$setInputs(nBootNet = 20, bootFraction = .8, bootClusterCol = "", bootScaleThresholds = TRUE, runNetBootstrap = 1)
  step("network bootstrap (scaled)", { r <- netBootResults(); stopifnot(isTRUE(r$scaled_thresholds)) })
  ordinary <- netBootResults()
  session$setInputs(compareCommunityMethods = TRUE, compareCommunityFits = TRUE, runNetBootstrap = 2)
  step("paired community fits preserve draws and primary results", {
    r <- netBootResults()
    d <- r$community_diagnostic
    stopifnot(identical(ordinary$edges, r$edges), identical(ordinary$ari, r$ari),
              identical(ordinary$nodes, r$nodes), identical(d$draws$subset_vs_saved, r$ari),
              nrow(d$draws) == 20, nrow(d$summary) == 6, all(d$summary$valid <= 20),
              sum(d$recovery$size) == nrow(r$nodes),
              all(d$recovery$subset_jaccard <= d$recovery$retained + 1e-10),
              grepl("Median ARI", output$communityFitReport$html),
              nrow(read.csv(output$exportFitDraws)) == 20,
              nrow(read.csv(output$exportRecovery)) == nrow(d$recovery))
  })
  step("matched method comparison and CSV exports", {
    r <- netBootResults(); m <- r$method_comparison
    stopifnot(m$settings$draws == r$B, nrow(m$methods)==4, nrow(m$pairs)==6,
              nrow(m$terms)==nrow(networkData()$nodes), nrow(m$draws)==r$B,
              isTRUE(all.equal(m$draws$nodes, r$n_nodes)),
              all(m$pairs$valid<=r$B), all(m$methods$valid<=r$B),
              grepl("Agreement across algorithms", output$communityMethodReport$html),
              nrow(read.csv(output$exportMethodPairs))==6,
              nrow(read.csv(output$exportMethodDraws))==r$B,
              identical(read.csv(output$exportMethodTerms)$Word, m$terms$Word))
    method <- networkData()$settings$community_algorithm
    stopifnot(identical(as.integer(networkData()$nodes$Community), m$terms[[method]]))
  })
  step("empty subsets and independent fit seeds", {
    nd <- networkData()
    s <- nd$settings
    s$filter_mode <- "threshold"; s$threshold_value <- 1e20
    set.seed(3401); state <- .Random.seed
    r <- bootstrap_network(nd$snapshot$tokens, nd$snapshot$dfm, s, nd, B=3, compare_fits=TRUE, compare_methods=TRUE)
    d <- r$community_diagnostic
    stopifnot(identical(state, .Random.seed), all(d$draws$shared_nodes == 0),
              all(r$method_comparison$methods$valid == 0), all(r$method_comparison$pairs$valid == 0),
              all(r$method_comparison$terms$all_present == 0),
              all(is.na(r$ari)), all(d$recovery$subset_jaccard == 0),
              all(d$summary$valid[3:6] == 0), all(is.na(d$summary$median[3:6])))
  })
  step("disparity label distinguishes isolated pairs", {
    s <- networkData()$settings
    s$filter_mode <- "backbone"; s$backbone_alpha <- .05; s$min_edge_sources <- 0
    edges <- data.frame(From = c("a","a","d"), To = c("b","c","e"), Weight = c(10,1,1))
    stopifnot(grepl("0 significant, 1 isolated", filter_edges(edges, s)$label))
  })
  step("small subsamples must drop at least one unit", {
    nd <- networkData()
    boot <- function(k) bootstrap_network(nd$snapshot$tokens, nd$snapshot$dfm, nd$settings, nd,
      B = 2, cluster = rep(seq_len(k), length.out = nrow(nd$snapshot$data)), fraction = .9)
    stopifnot(grepl("three units", tryCatch({boot(2); ""}, error = conditionMessage)))
    small <- sna_analysis_metadata(boot(3))
    stopifnot(small$m == 2, small$n_units == 3, small$fraction == .9, !is.null(small$subsample_settings))
  })
  step("centrality rank intervals", { rk <- netBootResults()$ranks; stopifnot(nrow(rk) > 0, all(rk$rank_low <= rk$rank_high)) })
  session$setInputs(csUnitCol = "author", csPerProp = 10, csMetrics = c("Strength", "Degree"), runCS = 1)
  step("centrality stability (CS)", { r <- csResults(); stopifnot(all(r$cs >= 0 & r$cs <= .7)); print(r$cs) })
  step("CS plot", { png(file.path(D, "cs.png"), 900, 600); print(output$csPlot); dev.off() })
  session$setInputs(rpMin = .5, rpMax = 2, rpStep = .5, rpRestarts = 3, runResolution = 1)
  step("resolution profile", { rp <- rpResults(); stopifnot(nrow(rp) == 4, all(rp$communities >= 1)) })
  cat("   median inclusion", median(netBootResults()$edges$inclusion), "| subsample settings:",
      paste(names(netBootResults()$subsample_settings), unlist(netBootResults()$subsample_settings), collapse = ", "), "\n")
  session$setInputs(sensitivityMode = "threshold", runSensitivity = 1)
  step("sensitivity", stopifnot(nrow(sensitivityResults()) > 1))
  session$setInputs(sensitivityMode = "preprocessing", runSensitivity = 2)
  step("language sensitivity leaves the built graph and manual controls intact", {
    st <- sensitivityResults()
    stopifnot(all(c("no protected terms", "no phrases", "no mappings", "attach negations") %in% st$setting),
              st$edges[1] == nrow(networkData()$edges), st$edge_jaccard[1] == 1,
              all(st$edges == st$edges[1] + st$edges_added - st$edges_removed),
              identical(compoundList(), "צירוף ידני"))
  })

  # word scores
  session$setInputs(compareMode = "byLevels", groupColumn = "side", levelA = "A", levelB = "B", weightMethod = "logodds",
                    lorPrior = "informative_scaled", lorPriorScale = 1000, useBootstrapCI = FALSE, calcWeights = 1)
  step("log-odds (scaled prior)", stopifnot(nrow(weightedTerms()) > 5))
  session$setInputs(topN = 5, balancedTop = TRUE)
  step("balanced plot: N words from each side on screen", {
    p <- word_score_plot(weightedTerms(), 5, balanced = TRUE); d <- p$data
    stopifnot(nrow(d) == 10, sum(d$score > 0) == 5, sum(d$score < 0) == 5) })
  session$setInputs(balancedTop = FALSE)
  session$setInputs(usePermutation = TRUE, nPermutations = 199, wordClusterCol = "", calcWeights = 11)
  step("comparison warns when repeated authors are treated as independent",
       stopifnot(grepl("occur on multiple rows", output$wordSourceWarning$html)))
  step("permutation p (document units)", { wt <- weightedTerms(); stopifnot(any(!is.na(wt$p_perm)), all(wt$p_perm > 0 & wt$p_perm <= 1, na.rm = TRUE)) })
  session$setInputs(wordClusterCol = "author", calcWeights = 12)
  step("source warning clears when clustered", stopifnot(is.null(output$wordSourceWarning)))
  step("permutation skipped: shared authors", stopifnot(!"p_perm" %in% names(weightedTerms())))
  session$setInputs(usePermutation = FALSE, calcWeights = 13)
  session$setInputs(useBootstrapCI = TRUE, nBootstrap = 200, ciLevel = .95, wordClusterCol = "", wordPriorPolicy = "reestimate", calcWeights = 2)
  step("log-odds bootstrap CI (cluster)", stopifnot("ci_lower" %in% names(weightedTerms())))
  session$setInputs(wordFreqTable_rows_selected = 1, kwicSide = "both", kwicWindow = 5)
  step("word-score KWIC (sliced tokens)", stopifnot(nrow(wordContext()) > 0))
  session$setInputs(weightMethod = "keyness", calcWeights = 3)
  step("keyness uses the permutation statistic", {
    wt <- weightedTerms()
    g <- sna_score_stat(matrix(wt$A, 1), matrix(wt$B, 1), sum(wt$A), sum(wt$B), "keyness")
    stopifnot(nrow(wt) > 5, isTRUE(all.equal(wt$delta, as.numeric(g))))
  })

  # exports
  for (id in c("exportGraph", "exportGraphPDF", "exportGraphSVG", "exportCommunitySummary", "exportEdge", "saveEnv", "exportMethods"))
    step(paste("export", id), { p <- output[[id]]; stopifnot(file.exists(p), file.size(p) > 0); assign(paste0("f_", id), p, envir = globalenv()) })
  step("Pajek export carries the words", {
    lines <- readLines(output$exportPajek, encoding = "UTF-8"); nd <- networkData()
    stopifnot(sum(grepl('^[0-9]+ "', lines)) == nrow(nd$nodes), any(grepl(nd$nodes$Word[1], lines, fixed = TRUE))) })
  step("Methods text: support, resolution, no per-document IDs", {
    m <- readLines(f_exportMethods, encoding = "UTF-8"); nd <- networkData()
    stopifnot(any(grepl("Four community algorithms", m)), any(grepl("Community fit comparison", m)), any(grepl("^Edge support: >=", m)), any(grepl("Resolution:", m)), any(grepl("Negation words:", m)), grepl("support >= ", nd$cutoff_label),
              is.numeric(nd$outside_giant))
    red <- sna_redact_ids(list(support_ids = c("u1", "u2", "u1")))$support_ids
    stopifnot(length(red) == 1, grepl("3 source IDs, 2 distinct", red), !grepl("u1", red)) })
  step("Methods keep network source separate from a new upload", {
    nd <- networkData()
    p <- sna_new_project(raw_data = data.frame(text = c("one","two")), network = nd,
                         import = list(filename = "later.csv", source_sha256 = "new"))
    m <- sna_project_methods(p)
    stopifnot("Imported source: corpus.csv" %in% m, "Raw source rows: 600" %in% m,
              "Current file: later.csv | Rows: 2" %in% m,
              identical(sna_project_manifest(p)$network_import, nd$snapshot$import))
  })
  step("project reload + raw-data marker", {
    pr <- sna_read_project(f_saveEnv); stopifnot(identical(pr$analysis$network$snapshot$raw_data, pr$raw_data))
    stopifnot(!is.null(pr$analysis$comparison), !is.null(pr$analysis$centrality_stability), !is.null(pr$analysis$resolution_profile))
    env <- readRDS(f_saveEnv); stopifnot(is.character(sna_unpack(env$payload)$analysis$network$snapshot$raw_data)) })
  session$setInputs(loadEnv = list(name = "p.rds", size = file.size(f_saveEnv), type = "", datapath = f_saveEnv), loadEnvButton = 99)
  step("project restore into the app (comparison, CS, profile)", {
    pr <- sna_read_project(f_saveEnv)
    stopifnot(identical(netBootResults()$method_comparison, pr$analysis$bootstrap$method_comparison),
              identical(netBootResults()$community_diagnostic, pr$analysis$bootstrap$community_diagnostic),
              identical(languageSettings()$protected_terms, c("AI", "WHO")),
              identical(compoundList(), "צירוף ידני"), identical(mergeTable(), pr$processing$merge_mappings),
              identical(networkData()$run_id, pr$analysis$network$run_id),
              identical(compareResults()$info, pr$analysis$comparison$info),
              identical(csResults()$cs, pr$analysis$centrality_stability$cs),
              nrow(rpResults()) == nrow(pr$analysis$resolution_profile)) })
  file.copy(f_exportGraphSVG, file.path(D, "network.svg"), overwrite = TRUE)
  file.copy(f_exportGraph, file.path(D, "network.png"), overwrite = TRUE)
  cat(grep("Weighted path|restarts|retained term", readLines(f_exportMethods), value = TRUE), sep = "\n")
})
groups_csv <- file.path(D, "groups.csv")
write.csv(data.frame(text = c("apple", "apple", "coffee apple", "coffee", "bread", "dish", "the", "and"),
                     side = rep(LETTERS[1:4], each = 2)), groups_csv, row.names = FALSE)
shiny::testServer(server, {
  session$setInputs(hasHeader = TRUE, docUnit = "paragraphs", lowercaseText = TRUE, textLanguage = "en",
                    useIso = TRUE, dropHash = FALSE, mainTab = "word")
  session$setInputs(datafile = list(name = "groups.csv", size = file.size(groups_csv), type = "text/csv", datapath = groups_csv))
  session$setInputs(selectedColumn = "text", compareMode = "byLevels", groupColumn = "side", levelB = "B",
                    wordClusterCol = "", usePermutation = FALSE, useBootstrapCI = FALSE)
  for (method in c("freq","keyness","tfidf","logodds")) {
    session$setInputs(levelA = "A", weightMethod = method, calcWeights = paste0("valid", method))
    step(paste("exclude third group", method), stopifnot(setequal(weightedTerms()$term, c("apple","coffee"))))
    session$setInputs(levelA = "D", calcWeights = paste0("empty", method))
    step(paste("reject empty group", method), stopifnot(grepl("0 tokens after processing",
      tryCatch({weightedTerms(); ""}, error = conditionMessage))))
  }
})
author_csv <- file.path(D, "missing-authors.csv")
write.csv(data.frame(text = rep(c("apple bread", "bread coffee", "coffee apple"), 3),
                     author = c("", "  ", rep(c("a", "b"), length.out = 7)), id = 1:9),
          author_csv, row.names = FALSE)
shiny::testServer(server, {
  session$setInputs(hasHeader = TRUE, docUnit = "paragraphs", textLanguage = "en",
                    datafile = list(name = "authors.csv", size = file.size(author_csv), type = "text/csv", datapath = author_csv))
  session$setInputs(selectedColumn = "text", authorColumn = "author", supportSourceCol = "",
                    windowMode = "doc", communityAlgorithm = "Louvain", buildNetwork = 1,
                    nullModel = "incidence", nullWithinAuthor = TRUE, nullMixing = 1, nSimulations = 100)
  validation_error <- function() tryCatch(validationResults(), validation = function(e) conditionMessage(e))
  session$setInputs(runValidation = 1)
  step("missing IDs block within-author trades", stopifnot(grepl("2 of 9 documents", validation_error())))
  session$setInputs(nullWithinAuthor = FALSE, runValidation = 2)
  step("explicit unrestricted trades", stopifnot(grepl("unrestricted across authors", validationResults()$description)))
  session$setInputs(authorColumn = "", buildNetwork = 2)
  session$setInputs(nullWithinAuthor = TRUE, runValidation = 3)
  step("no saved author column blocks trades", stopifnot(grepl("Choose an author column", validation_error())))
  session$setInputs(authorColumn = "id", buildNetwork = 3)
  session$setInputs(runValidation = 4)
  step("singleton authors block trades", stopifnot(grepl("at least one author", validation_error())))
})

shiny::testServer(server, {
  session$setInputs(loadSample = 1)
  step("synthetic corpus and inert file inputs", {
    stopifnot(nrow(finalData_raw()) == 72L, isTRUE(importInfo()$synthetic),
      identical(sna_persistent_inputs(list(uploadCoding = NULL, loadSample = 1, textLanguage = "he")), list(textLanguage = "he")))
  })
})

# A Hebrew CSV saved by Excel in windows-1255 is converted (and recorded), not rejected.
cp <- file.path(D, "cp1255.csv")
writeBin(stringi::stri_conv("id,text\n1,ממשלה חדשה\n2,בחירות בקרוב\n", from = "UTF-8", to = "windows-1255", to_raw = TRUE)[[1]], cp)
shiny::testServer(server, {
  session$setInputs(hasHeader = TRUE, docUnit = "paragraphs", datafile = list(name = "cp1255.csv", size = file.size(cp), type = "text/csv", datapath = cp))
  step("windows-1255 CSV converted and recorded", {
    stopifnot(identical(finalData_raw()$text[1], "ממשלה חדשה"), grepl("windows-1255", importInfo()$encoding)) })
})

# A Western (Latin-1) file must not be accepted as Hebrew windows-1255.
l1 <- file.path(D, "latin1.csv")
writeBin(iconv("id,text\n1,café résumé naïve\n2,le président a déclaré\n", "UTF-8", "latin1", toRaw = TRUE)[[1]], l1)
shiny::testServer(server, {
  session$setInputs(hasHeader = TRUE, docUnit = "paragraphs", datafile = list(name = "latin1.csv", size = file.size(l1), type = "text/csv", datapath = l1))
  step("Latin-1 CSV is rejected, not read as Hebrew", stopifnot(is.null(csvData()), grepl("not valid UTF-8", dataError())))
})

# Mimic a fresh workspace after an RDS round-trip, not a restore over the
# session that created the mapping. Shiny may retain an identical data frame.
mapped <- file.path(D, "mapped.rds")
empty <- file.path(D, "empty.csv")
header_only <- file.path(D, "header.csv")
file.create(empty)
writeLines("text,group", header_only)
upload <- function(path) list(name = basename(path), size = file.size(path), type = "text/csv", datapath = path)
shiny::testServer(server, {
  session$setInputs(hasHeader = TRUE, docUnit = "paragraphs", textLanguage = "he", datafile = upload(csv))
  session$setInputs(selectedColumn = "text", windowMode = "doc", communityAlgorithm = "Louvain",
                    originalWord = "משכורת", replacementWord = "שכר", addMapping = 1)
  session$setInputs(buildNetwork = 1)
  step("save with a manual mapping", {
    stopifnot(!networkStale(), nrow(mergeTable()) == 1L, !is.null(networkData()))
    sna_save_project(projectSnapshot(), mapped)
  })
  step("changing source clears live analysis", {
    session$setInputs(datafile = upload(author_csv))
    stopifnot(is.null(networkData()), is.null(projectSnapshot()$analysis$network))
    session$setInputs(buildNetwork = 2)
    stopifnot(identical(networkData()$snapshot$import$filename, basename(author_csv)))
  })
})
shiny::testServer(server, {
  session$setInputs(loadEnv = upload(mapped), loadEnvButton = 1)
  step("fresh restore respects mapping content", {
    stopifnot(!is.null(networkData()), !networkStale(), identical(mergeTable()$Replacement, "שכר"))
    m <- mergeTable()
    mergeTable(transform(m, Replacement = "תשלום"))
    stopifnot(networkStale())
    mergeTable(m)
    stopifnot(!networkStale())
  })
  step("failed imports preserve project", {
    keep <- networkData()$run_id
    for (path in c(empty, header_only, l1)) {
      session$setInputs(datafile = upload(path))
      stopifnot(grepl("unchanged",dataError()), nrow(finalData_raw()) == 600L,
                identical(importInfo()$filename,"corpus.csv"), identical(keep,networkData()$run_id), !networkStale())
    }
  })
  step("changing source clears restored analysis", {
    session$setInputs(datafile = upload(author_csv))
    z <- projectSnapshot()
    stopifnot(is.null(dataError()), nrow(z$raw_data) == 9, all(vapply(z$analysis,is.null,logical(1))),
              identical(mergeTable()$Replacement, "שכר"))
  })
})

if (length(failures)) { cat("\nFAILED STEPS:", paste(failures, collapse = "; "), "\n"); quit(status = 1) }
cat("\nAll end-to-end steps passed.\n")
