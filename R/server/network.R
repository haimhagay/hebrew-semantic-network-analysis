# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 9. Network pipeline helpers - pure functions of a settings list `s`.
  # The SAME helpers are used by the main build, the threshold-sensitivity
  # table and the document bootstrap, so all three run identical logic.
  # ===========================================================================
  num_or <- function(x, default) if (is.numeric(x) && length(x) == 1 && is.finite(x)) x else default

  # Snapshot of every setting the pipeline needs, read from the UI once
  current_build_settings <- function() {
    list(
      built_at = Sys.time(), n_docs = nrow(finalData()), text_column = input$selectedColumn,
      dedup = isTRUE(input$deduplicateData), remove_rt = isTRUE(input$removeRetweets),
      use_iso = isTRUE(input$useIso), n_stopwords = length(stopwordList()),
      n_merges = nrow(mergeTable()), n_compounds = length(compoundList()),
      drop_hash = isTRUE(input$dropHash),
      window_mode = if (isTruthy(input$windowMode)) input$windowMode else "doc",
      context_window = num_or(input$contextWindow, 3),
      weight_method = if (isTruthy(input$edgeWeightMethod)) input$edgeWeightMethod else "count",
      min_term_freq = max(1, round(num_or(input$minTermFreq, 1))),
      filter_mode = if (isTRUE(input$useBackbone)) "backbone" else if (isTRUE(input$useHypergeom)) "hypergeom" else if (isTRUE(input$useQuantile)) "quantile" else "threshold",
      hypergeom_alpha = num_or(input$hypergeomAlpha, 0.05),
      community_restarts = max(1, round(num_or(input$communityRestarts, 10))),
      distance_transform = if (isTruthy(input$distanceTransform)) input$distanceTransform else "inverse",
      backbone_alpha = num_or(input$backboneAlpha, 0.05),
      quantile_prob = num_or(input$edgeQuantile, 0.8),
      threshold_value = num_or(input$edgeThreshold, 2),
      weight_policy = "positive_associations",
      edge_probability = if (identical(input$windowMode, "slide")) "directed_context_events_including_self" else "binary_document_presence_in_documents_with_retained_terms",
      lowercase = lowercase_enabled(), language=languageSettings(),effective_stopwords=effectiveStopwords()$words,
      sentence_padding=sentencePadding(), min_term_docs=max(1,round(num_or(input$minTermDocs,1))),
      min_edge_docs=max(1,round(num_or(input$minEdgeDocs,1))),min_edge_sources=max(0,round(num_or(input$minEdgeSources,0))),
      support_column=if(isTruthy(input$supportSourceCol))input$supportSourceCol else "",
      support_ids=if(isTruthy(input$supportSourceCol))as.character(finalData()[[input$supportSourceCol]]) else NULL,
      community_resolution=if(input$communityAlgorithm %in% c("Louvain","Leiden"))num_or(input$communityResolution,1) else 1,
      dedup_column = input$dedupColumn, dedup_mode = input$dedupMode, rt_column = input$retweetColumn,
      author_column = if (isTruthy(input$authorColumn)) input$authorColumn else "", author_cap = num_or(input$authorCap, 0),
      stopwords = stopwordList(), merge_mappings = mergeTable(), compounds = compoundList(),
      node_filter = if (isTruthy(input$nodeFilterType)) input$nodeFilterType else "degree",
      min_node_degree = num_or(input$minNodeDegree, 0),
      giant_only = isTRUE(input$giantOnly),
      community_algorithm = if (isTruthy(input$communityAlgorithm)) input$communityAlgorithm else "Louvain",
      stability = isTRUE(input$computeStability),
      stability_runs = num_or(input$stabilityRuns, 100),
      seed = 1234
    )
  }

  # Window PMI: choose uniformly from directed target-context events in the
  # symmetric FCM. Self-context events remain in the probability space, even
  # though self-edges are not exported. Vocabulary restriction keeps padding.
  compute_edges_base <- function(dfm_in, tok_in, s) {
    empty <- data.frame(From = character(), To = character(), Weight = numeric())
    dfm_in <- quanteda::dfm_trim(dfm_in, min_termfreq = s$min_term_freq, min_docfreq=if(is.null(s$min_term_docs))1 else s$min_term_docs)
    if (quanteda::nfeat(dfm_in) == 0) return(empty)
    if (!identical(s$window_mode, "slide")) return(compute_edge_table(dfm_in, method = s$weight_method))
    if (!s$weight_method %in% c("count", "pmi", "ppmi", "npmi"))
      stop("Window mode supports Count/PMI/PPMI/nPMI. Dice, Jaccard and Cosine require document mode.")
    if (length(s$context_window) != 1 || !is.finite(s$context_window) || s$context_window < 1 || s$context_window != as.integer(s$context_window))
      stop("Context radius must be a positive integer.")
    tok <- quanteda::tokens_select(tok_in, quanteda::featnames(dfm_in), selection = "keep",
                                   valuetype = "fixed", case_insensitive = FALSE, padding = TRUE)
    fcm_obj <- quanteda::fcm(tok, context = "window", window = s$context_window,
                             count = "frequency", ordered = FALSE, tri = FALSE)
    m <- methods::as(fcm_obj, "dgCMatrix")
    terms <- quanteda::featnames(fcm_obj)
    coo <- Matrix::summary(m)
    coo <- coo[coo$i < coo$j & coo$x > 0, , drop = FALSE]
    if (!nrow(coo)) return(empty)
    total <- sum(m)
    marginals <- Matrix::rowSums(m) / total
    joint <- as.numeric(coo$x) / total
    pmi <- association_pmi(joint, marginals[coo$i], marginals[coo$j])
    w <- switch(s$weight_method, count = as.numeric(coo$x), pmi = pmi,
                ppmi = pmax(0, pmi), npmi = normalized_pmi(pmi, joint))
    if (any(!is.finite(w))) stop("Non-finite window association weights.")
    data.frame(From = terms[coo$i], To = terms[coo$j], Weight = as.numeric(w), stringsAsFactors = FALSE)
  }

  compute_edges <- function(dfm_in,tok_in,s) {
    ed <- compute_edges_base(dfm_in,tok_in,s)
    sna_edge_support(ed,dfm_in,tok_in,s)
  }

  # Explicit positive-association network. All filtering uses this eligible
  # population. Do not truncate the analysis graph for rendering convenience.
  filter_edges <- function(ed_all, s) {
    if (any(!is.finite(ed_all$Weight))) stop("Non-finite edge weights; analysis stopped.")
    excluded <- sum(ed_all$Weight <= 0)
    eligible <- ed_all[ed_all$Weight > 0, , drop = FALSE]
    if(!is.null(s$min_edge_docs) && "n_docs" %in% names(eligible)) eligible<-eligible[eligible$n_docs>=s$min_edge_docs,,drop=FALSE]
    if(!is.null(s$min_edge_sources) && s$min_edge_sources>0) {
      if(is.null(s$support_ids))stop("Choose a source ID column before filtering by source support.")
      eligible<-eligible[!is.na(eligible$n_sources)&eligible$n_sources>=s$min_edge_sources,,drop=FALSE]
    }
    if (identical(s$filter_mode, "backbone")) {
      if (!is.finite(s$backbone_alpha) || s$backbone_alpha <= 0 || s$backbone_alpha >= 1) stop("Backbone alpha must be between 0 and 1.")
      ed0 <- disparity_filter(eligible, alpha = s$backbone_alpha)
      degree <- table(c(eligible$From, eligible$To))
      isolated <- sum(degree[eligible$From] == 1 & degree[eligible$To] == 1)
      label <- sprintf("disparity backbone alpha < %.3g (%d significant, %d isolated pairs retained without a test)",
                       s$backbone_alpha, nrow(ed0) - isolated, isolated)
      if (s$weight_method %in% c("pmi", "npmi", "ppmi"))
        label <- paste0(label, " [caution: the disparity filter assumes additive weights such as counts]")
    } else if (identical(s$filter_mode, "hypergeom")) {
      q_level <- if (is.null(s$hypergeom_alpha)) 0.05 else s$hypergeom_alpha
      if (!is.finite(q_level) || q_level <= 0 || q_level >= 1) stop("FDR level must be between 0 and 1.")
      if (nrow(eligible) && !"q_hyper" %in% names(eligible))
        stop("The hypergeometric filter needs document co-occurrence (it is not defined for sliding windows).")
      ed0 <- if (nrow(eligible)) eligible[eligible$q_hyper < q_level, , drop = FALSE] else eligible
      label <- sprintf("hypergeometric over-representation, BH q < %.3g over all term pairs", q_level)
    } else if (identical(s$filter_mode, "quantile")) {
      if (!is.finite(s$quantile_prob) || s$quantile_prob < 0 || s$quantile_prob > 1) stop("Invalid quantile.")
      qv <- if (nrow(eligible)) stats::quantile(eligible$Weight, probs = s$quantile_prob, type = 7) else NA_real_
      ed0 <- if (nrow(eligible)) eligible[eligible$Weight >= qv, , drop = FALSE] else eligible
      label <- sprintf("quantile %.0f%% of positive weights (weight >= %s; all ties retained)", s$quantile_prob * 100, signif(qv, 3))
    } else {
      if (!is.finite(s$threshold_value)) stop("Edge threshold must be finite.")
      ed0 <- eligible[eligible$Weight >= s$threshold_value, , drop = FALSE]
      label <- sprintf("positive weight >= %s", s$threshold_value)
    }
    # The support minimums are part of the filter: state them with it.
    label <- paste0(label, sprintf("; support >= %d documents", if (is.null(s$min_edge_docs)) 1 else s$min_edge_docs),
                    if (isTRUE(s$min_edge_sources > 0)) sprintf(" and >= %d sources", s$min_edge_sources) else "")
    label <- paste0(label, sprintf("; %d non-positive associations excluded; no edge cap", excluded))
    list(ed0 = ed0, label = label, capped = FALSE, n_pass = nrow(ed0), excluded_nonpositive = excluded)
  }

  # Graph from a filtered edge list: simplify, node filter, giant component.
  # Returns NULL when nothing survives.
  graph_from_edges <- function(ed0, s) {
    if (is.null(ed0) || nrow(ed0) == 0) return(NULL)
    # simplify() keeps only an edge attribute named exactly "weight"
    ed0 <- ed0[,c("From","To","Weight"),drop=FALSE]
    names(ed0)[names(ed0) == "Weight"] <- "weight"
    g <- igraph::graph_from_data_frame(ed0, directed = FALSE)
    g <- igraph::simplify(g, remove.multiple = TRUE, remove.loops = TRUE,
                          edge.attr.comb = list(weight = "sum", "ignore"))
    igraph::E(g)$weight <- as.numeric(igraph::E(g)$weight)
    if (igraph::vcount(g) == 0 || igraph::ecount(g) == 0) return(NULL)
    if (isTRUE(s$min_node_degree > 0)) {
      # "degree" = single pass; "kcore" = iterative pruning via coreness
      keep <- if (identical(s$node_filter, "kcore")) igraph::coreness(g) >= s$min_node_degree
              else igraph::degree(g) >= s$min_node_degree
      if (!any(keep)) return(NULL)
      g <- igraph::induced_subgraph(g, vids = which(keep))
      if (igraph::vcount(g) == 0 || igraph::ecount(g) == 0) return(NULL)
    }
    if (isTRUE(s$giant_only)) {
      comp <- igraph::components(g)
      g <- igraph::induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
      if (igraph::vcount(g) == 0 || igraph::ecount(g) == 0) return(NULL)
    }
    g
  }

  # All analysis graphs must use finite, strictly positive association weights.
  # Invalid graphs are rejected, never silently reinterpreted as unweighted.
  require_positive_weights <- function(g) {
    ew <- igraph::E(g)$weight
    if (length(ew) != igraph::ecount(g) || !length(ew) || any(!is.finite(ew) | ew <= 0))
      stop("Analysis requires finite, strictly positive edge weights. Rebuild with the positive-association policy.")
    ew
  }
  # Highest-modularity partition over `restarts` runs (sna_best_partition).
  # The same function is used by the build, bootstrap, sensitivity, temporal
  # comparison and project replay, so all of them pick partitions identically.
  detect_communities <- function(g, algorithm, resolution=1, restarts=10) {
    require_positive_weights(g)
    best <- sna_best_partition(g, algorithm, resolution, restarts)
    list(membership = best$membership, use_w = TRUE, q = best$q, q_runs = best$q_runs)
  }

  # ===========================================================================
  # ---- 9. Network Construction ----------------------------------------------
  # ===========================================================================

  networkComputed <- eventReactive(input$buildNetwork, {
    progress <- shiny::Progress$new(session)
    on.exit(progress$close())
    progress$set(message = "Building network...", value = 0.2)
    s <- current_build_settings()   # immutable BUILD-TIME snapshot
    dfm_for_network <- processed_dfm(); tok_for_network <- processed_tokens()
    snapshot <- list(data = finalData(), raw_data=finalData_raw(), tokens = tok_for_network, dfm = dfm_for_network,
                     processing_key = processingKey(), excluded = cleaningResult()$removed, import=importInfo())
    s$run_id <- digest::digest(list(session$token, input$buildNetwork, Sys.time()), algo = "sha256")
    s$processing_key <- snapshot$processing_key
    s$runtime <- sna_runtime_manifest(packages=pkgs,code_paths=code_paths())

    if (identical(s$filter_mode, "hypergeom") && identical(s$window_mode, "slide")) {
      showNotification("The hypergeometric filter is defined for document co-occurrence. Switch the window to 'Same document' or choose another filter.", type = "error", duration = 8)
      return(NULL)
    }
    if (s$distance_transform != "inverse" && s$weight_method %in% c("count", "pmi", "ppmi")) {
      showNotification("-log(w) and 1-w path lengths need weights <= 1 (nPMI, Dice, Jaccard, Cosine). Choose '1 / weight' for this measure.", type = "error", duration = 8)
      return(NULL)
    }
    if (identical(s$filter_mode, "backbone") && s$weight_method %in% c("pmi", "ppmi", "npmi"))
      showNotification("Caution: the disparity filter treats weights as additive shares of node strength (counts). With PMI-type weights its alpha has no probabilistic meaning; prefer counts or the hypergeometric filter.", type = "warning", duration = 10)
    ed_all <- compute_edges(dfm_for_network, tok_for_network, s)
    s$n_docs_active <- attr(ed_all, "n_docs_active")
    flt <- filter_edges(ed_all, s)
    s$cutoff_label <- flt$label

    progress$set(message = "Computing metrics & communities...", value = 0.6)
    set.seed(s$seed)
    g <- graph_from_edges(flt$ed0, s)
    if (is.null(g)) {
      showNotification("No edges remain. Review the minimum weight, document support and degree in Settings.", type = "warning", duration = 10)
      return(NULL)
    }

    ew <- require_positive_weights(g)
    cent <- sna_centralities(g, if (is.null(s$distance_transform)) "inverse" else s$distance_transform)
    s$zero_length_edges <- if (s$distance_transform %in% c("complement", "neglog")) sum(ew == 1) else 0L
    if (s$zero_length_edges > 0)
      showNotification(sprintf("%d edges have perfect similarity. Harmonic closeness withheld. Rebuild with inverse distances for harmonic ranks.",
                               s$zero_length_edges), type = "warning", duration = 15)
    V(g)$Degree <- cent$Degree
    V(g)$Betweenness <- cent$Betweenness
    V(g)$Coreness <- igraph::coreness(g)
    V(g)$Strength <- cent$Strength
    V(g)$Eigenvector <- cent$Eigenvector
    V(g)$PageRank <- cent$PageRank

    # Harmonic closeness (Boldi & Vigna 2014): well-defined on disconnected graphs
    V(g)$Harmonic    <- cent$Harmonic
    V(g)$LocalClust  <- igraph::transitivity(g, type = "local", isolates = "zero")

    set.seed(s$seed)
    det <- detect_communities(g, s$community_algorithm, sna_resolution(s), sna_restarts(s))
    V(g)$Community <- det$membership
    cw <- if (det$use_w) NULL else NA   # passed on to compute_node_stability

    if (s$stability) {
      if (s$community_algorithm %in% c("Walktrap", "Fastgreedy")) {
        showNotification("Walktrap and Fastgreedy usually return the same partition on repeated runs. To assess sensitivity to sampling, use Network stability under Validation. To compare repeated fits, use Louvain, Leiden, or Infomap.", type = "warning", duration = 8)
      }
      V(g)$Stability <- compute_node_stability(g, V(g)$Community, s$community_algorithm, R = s$stability_runs, comm_weights = cw,resolution=s$community_resolution)
    } else {
      V(g)$Stability <- NA_real_
    }

    V(g)$degree <- V(g)$Degree; V(g)$btw <- V(g)$Betweenness
    V(g)$coreness <- V(g)$Coreness; V(g)$community <- V(g)$Community

    # Whole-network descriptives for the summary line and the methods report
    comp <- igraph::components(g); n_comp <- comp$no
    outside_giant <- sum(comp$membership != which.max(comp$csize))
    if (outside_giant > 0)
      showNotification(sprintf("%d nodes outside the largest component (%d components). Eigenvector centrality can concentrate on the component with the highest eigenvalue, which may be smaller. Interpret within components.",
                               outside_giant, n_comp), type = "warning", duration = 12)
    dens   <- igraph::edge_density(g)
    diam   <- tryCatch(igraph::diameter(g, weights = NA), error = function(e) NA)

    nodes <- data.frame(Word = igraph::V(g)$name, Degree = igraph::V(g)$Degree, Strength = igraph::V(g)$Strength, Betweenness = igraph::V(g)$Betweenness, Eigenvector = igraph::V(g)$Eigenvector, PageRank = igraph::V(g)$PageRank, HarmonicCloseness = igraph::V(g)$Harmonic, LocalClustering = igraph::V(g)$LocalClust, Coreness = igraph::V(g)$Coreness, Community = igraph::V(g)$Community, Stability = igraph::V(g)$Stability, stringsAsFactors = FALSE)
    edges <- igraph::as_data_frame(g, what = "edges"); colnames(edges) <- c("from", "to", "weight")
    idx_support <- match(sna_edge_key(edges$from,edges$to),sna_edge_key(ed_all$From,ed_all$To))
    edges <- cbind(edges,ed_all[idx_support,intersect(c("n_cooc","n_docs","n_sources","p_hyper","q_hyper"),names(ed_all)),drop=FALSE])
    nodes$Documents <- as.numeric(Matrix::colSums(dfm_for_network>0)[nodes$Word])

    list(graph = g, nodes = nodes, edges = edges, cutoff_label = s$cutoff_label, min_deg_used = s$min_node_degree,
         density = dens, n_components = n_comp, outside_giant = outside_giant, modularity = det$q, diameter = diam,
         n_communities = length(unique(igraph::V(g)$Community)), settings = s,
         edge_table = ed_all, snapshot = snapshot, run_id = s$run_id)   # unfiltered weighted edge list, for sensitivity analysis
  })

  networkData <- reactive(restore_or_compute("network","buildNetwork",networkComputed))
  temporalState <- sna_temporal_server(input,output,session,networkData,restore_or_compute,
    compute_edges,filter_edges,graph_from_edges,detect_communities,publicationTerms,publicationPlotLabels,pkgs)

  # ---- Threshold sensitivity: same pipeline, several cutoffs ----------------
  # Rebuilds the network at quantiles of the weight distribution (plus the
  # threshold actually used) with the SAME node filter and community algorithm,
  # so the reader can see how much the reported structure depends on the cutoff.
  sensitivityComputed <- eventReactive(input$runSensitivity, {
    nd<-networkData();req(nd);s<-nd$settings
    mode<-if(isTruthy(input$sensitivityMode))input$sensitivityMode else "threshold"
    variants<-list(reference=list(s=s,label="reference",tok=nd$snapshot$tokens,dfm=nd$snapshot$dfm))
    add<-function(value,key){z<-s;z[[key]]<-value;variants[[paste(key,value)]]<<-list(s=z,label=paste(key,value),tok=nd$snapshot$tokens,dfm=nd$snapshot$dfm)}
    if(mode=="threshold") {
      w<-nd$edge_table$Weight[nd$edge_table$Weight>0]
      for(v in unique(as.numeric(quantile(w,c(.5,.7,.9,.95))))) {z<-s;z$filter_mode<-"threshold";z$threshold_value<-v
        variants[[paste("threshold",v)]]<-list(s=z,label=paste("threshold",v),tok=nd$snapshot$tokens,dfm=nd$snapshot$dfm)}
    } else if(mode=="backbone") {
      for(v in c(.01,.05,.1,.2)){z<-s;z$filter_mode<-"backbone";z$backbone_alpha<-v
        variants[[paste("alpha",v)]]<-list(s=z,label=paste("alpha",v),tok=nd$snapshot$tokens,dfm=nd$snapshot$dfm)}
    } else if(mode=="window") {
      shiny::validate(need(s$window_mode=="slide","Select a sliding-window reference network first."))
      for(v in unique(pmax(1,c(s$context_window-1,s$context_window+1,s$context_window*2)))) add(v,"context_window")
    } else if(mode=="support") {
      for(v in unique(c(1,2,5,s$min_edge_docs)))add(v,"min_edge_docs")
    } else if(mode=="resolution") {
      shiny::validate(need(s$community_algorithm %in% c("Louvain","Leiden"),"Resolution applies to Louvain/Leiden."))
      for(v in unique(pmax(.1,c(.5,1,1.5,s$community_resolution))))add(v,"community_resolution")
    } else {
      cfg <- sna_language_config(s$language)
      kinds <- c(if (length(s$stopwords)) "no custom stopwords",
                 if (nrow(s$merge_mappings)) "no mappings",
                 if (length(s$compounds)) "no phrases",
                 if (cfg$use_builtin) "no built-in stopwords",
                 if (length(cfg$protected_terms)) "no protected terms",
                 if (!cfg$preserve_negation || cfg$attach_negation) "keep separate negations",
                 if (!cfg$attach_negation) "attach negations",
                 if (cfg$attach_negation && cfg$complex_negation) "simple attachment",
                 if (cfg$attach_negation && !cfg$complex_negation) "complex attachment")
      for (kind in kinds) {
        z <- s
        z$language <- cfg
        if (kind == "no custom stopwords") z$stopwords <- character()
        if (kind == "no mappings") z$merge_mappings <- s$merge_mappings[FALSE,,drop=FALSE]
        if (kind == "no phrases") z$compounds <- character()
        if (kind == "no built-in stopwords") z$language$use_builtin <- z$use_iso <- FALSE
        if (kind == "no protected terms") z$language$protected_terms <- character()
        if (kind %in% c("keep separate negations", "attach negations")) {
          z$language$preserve_negation <- TRUE
          z$language$attach_negation <- kind == "attach negations"
          z$language$complex_negation <- z$language$attach_negation
        }
        if (kind == "simple attachment") z$language$complex_negation <- FALSE
        if (kind == "complex attachment") z$language$complex_negation <- TRUE
        variants[[kind]] <- list(s=z, label=kind, retokenize=TRUE)
      }
    }
    refkey <- sna_edge_key(nd$edges$from, nd$edges$to)
    ref <- data.frame(term=nd$nodes$Word, community=nd$nodes$Community)
    rows <- lapply(variants, function(v) {
      z <- v$s
      if (v$label == "reference") {
        g <- nd$graph
        det <- list(membership=igraph::V(g)$Community, q=nd$modularity)
      } else {
        # Materialize just one alternative corpus at a time.
        if (isTRUE(v$retokenize) || (mode == "window" && s$sentence_padding > 0)) {
          padding <- if (mode == "window") z$context_window else z$sentence_padding
          v$tok <- make_tokens_processed(nd$snapshot$data[[z$text_column]], z$merge_mappings,
            z$stopwords, z$drop_hash, z$use_iso, z$compounds, z$lowercase, z$language, padding)
          v$dfm <- dfm_from_tokens(v$tok)
        }
        ed <- if (!is.null(nd$edge_table) && mode %in% c("threshold", "backbone", "support", "resolution"))
          nd$edge_table else compute_edges(v$dfm, v$tok, z)
        set.seed(z$seed)
        g <- graph_from_edges(filter_edges(ed, z)$ed0, z)
        if (!is.null(g)) det <- detect_communities(g, z$community_algorithm, sna_resolution(z), sna_restarts(z))
      }
      key <- character()
      alt <- data.frame(term=character(), community=integer())
      q <- NA_real_
      if (!is.null(g)) {
        e <- igraph::as_data_frame(g, "edges")
        key <- sna_edge_key(e$from, e$to)
        alt <- data.frame(term=igraph::V(g)$name, community=as.integer(det$membership))
        q <- det$q
      }
      agreement <- sna_period_agreement(ref, alt)
      common <- length(intersect(key, refkey))
      data.frame(setting=v$label, vocabulary=quanteda::nfeat(v$dfm), nodes=nrow(alt), edges=length(key),
        communities=length(unique(alt$community)), modularity=q,
        edge_jaccard=common/(length(key)+length(refkey)-common),
        edges_added=length(key)-common, edges_removed=length(refkey)-common,
        shared_nodes=agreement$shared_terms, partition_ari=agreement$partition_ari)
    })
    out<-do.call(rbind,rows);rownames(out)<-NULL;attr(out,"run_id")<-nd$run_id;attr(out,"mode")<-mode;out
  })

  sensitivityRun <- reactive(restore_or_compute("sensitivity","runSensitivity",sensitivityComputed))

  sensitivityResults <- reactive({
    out <- sensitivityRun(); nd <- networkData(); req(nd)
    shiny::validate(need(identical(attr(out, "run_id"), nd$run_id), "Network rebuilt. Rerun threshold sensitivity."))
    out
  })
  output$sensitivityTable <- renderDT({
    st <- sensitivityResults(); req(st)
    DT::datatable(st, options = list(pageLength = nrow(st), dom = 't', ordering = FALSE, scrollX = TRUE), rownames = FALSE)
  }, server = FALSE)
  output$exportSensitivity <- downloadHandler(
    filename = function() paste0("threshold_sensitivity_", Sys.Date(), ".csv"),
    content = function(f) { st <- sensitivityResults(); req(st); sna_write_csv(st, f) })

  # ---- Document subsampling for network stability ----------------------------
  # Draws a share `fraction` of the documents (or clusters of documents, e.g.
  # respondents) WITHOUT replacement (m-out-of-n subsampling; Politis, Romano &
  # Wolf 1999), rebuilds the network with the identical pipeline, and records
  # for the reference network: how often each edge / node reappears, how often
  # an edge's endpoints share a community, node-level Jaccard stability of the
  # community assignment, and the Adjusted Rand Index (Hubert & Arabie 1985)
  # between bootstrap and reference partitions on their common nodes. With
  # compare_fits, independent fits also measure variation on fixed graphs.
  # Count-based cut-offs are absolute numbers of documents/occurrences. A
  # subsample holding a share f of the units has ~f times the counts, so an
  # unscaled cut-off removes edges near the threshold by construction rather
  # than because they are unstable. Scaling multiplies those cut-offs by f
  # (document minimums are rounded, never below 1).
  scale_subsample_settings <- function(s, fraction) sna_scale_cutoffs(s, fraction)

  bootstrap_network <- function(tok_full, dfm_full, s, ref, B = 100, cluster = NULL, report_progress = NULL, fraction = 0.8, scale_thresholds = FALSE,
                                rank_metric = "Strength", compare_fits = FALSE, compare_methods = FALSE) {
    n <- quanteda::ndoc(tok_full)
    if (length(B)!=1 || !is.finite(B) || B<2 || B>5000 || B!=as.integer(B)) stop("Enter a whole number of subsamples from 2 to 5000.")
    if (length(fraction)!=1 || !is.finite(fraction) || fraction<=0 || fraction>=1) stop("Subsample share must be strictly between 0 and 1.")
    if (n < 3L) stop("Network subsampling requires at least three documents.")
    ref_g <- ref$graph
    ref_nodes <- igraph::V(ref_g)$name
    ref_mem <- stats::setNames(as.integer(igraph::V(ref_g)$Community), ref_nodes)
    e_df <- igraph::as_data_frame(ref_g, what = "edges")
    e_a <- e_df$from; e_b <- e_df$to
    ref_edge_key <- sna_edge_key(e_a, e_b)
    edge_hits <- edge_same <- numeric(length(ref_edge_key))
    node_hits <- node_jac_sum <- node_jac_n <- stats::setNames(numeric(length(ref_nodes)), ref_nodes)
    ari <- rep(NA_real_, B); n_nodes_b <- n_edges_b <- rep(0L, B)
    transform <- if (is.null(s$distance_transform)) "inverse" else s$distance_transform
    rank_metric <- if (rank_metric %in% sna_centrality_names) rank_metric else "Strength"
    had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = .GlobalEnv)
    on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv) else
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
    set.seed(s$seed)
    ref_cent <- sna_align_centrality(sna_centralities(ref_g, transform), ref_nodes, rank_metric)
    rank_samples <- matrix(0, B, length(ref_nodes))
    if (!is.null(cluster) && (length(cluster) != n || anyNA(cluster) || any(!nzchar(trimws(cluster))))) stop("Cluster IDs must be complete and aligned to the snapshot documents.")
    groups <- if (!is.null(cluster)) split(seq_len(n), cluster) else NULL
    n_units <- if (is.null(groups)) n else length(groups)
    if (n_units < 3L) stop("Network subsampling requires at least three units to retain two and drop at least one.")
    m <- max(2L, min(n_units - 1L, as.integer(round(fraction * n_units))))
    s_sub <- if (isTRUE(scale_thresholds)) scale_subsample_settings(s, m / n_units) else s
    # Draws must stay identical when the user changes the number of fits,
    # enables the diagnostic or a resample produces an empty graph.
    set.seed(s$seed + 1)
    seeds <- matrix(sample.int(.Machine$integer.max, 5L * B), ncol = 5, byrow = TRUE)
    fit <- function(g, seed) {
      set.seed(seed)
      det <- detect_communities(g, s$community_algorithm, sna_resolution(s), sna_restarts(s))
      setNames(as.integer(det$membership), igraph::V(g)$name)
    }
    method_results <- NULL
    if (compare_methods) {
      full <- sna_method_memberships(ref_g, s$seed, sna_resolution(s), sna_restarts(s))
      method_state <- sna_method_start(full, B)
    }
    diagnostic <- NULL
    if (compare_fits) {
      draws <- data.frame(draw = seq_len(B), shared_nodes = 0L, full_pair = NA_real_,
        full_vs_saved = NA_real_, full_pair_shared = NA_real_, subset_pair_shared = NA_real_,
        full_vs_subset_shared = NA_real_, subset_vs_saved = NA_real_, full_groups = NA_integer_, subset_groups = NA_integer_)
      recovery <- sna_community_recovery(ref_mem, integer())
      recovery$full_jaccard <- recovery$subset_jaccard <- 0
      recovery$best_jaccard <- NULL
    }
    for (b in seq_len(B)) {
      set.seed(seeds[b, 1])

      if (!is.null(report_progress) && b %% 5 == 0) report_progress(5 / B, detail = sprintf("Resample %d of %d", b, B))
      # WITHOUT replacement: every drawn document appears exactly once.
      idx <- if (is.null(groups)) sort(sample.int(n, m, replace = FALSE))
             else sort(unlist(groups[sample.int(length(groups), m, replace = FALSE)], use.names = FALSE))
      g_b <- tryCatch({
        { sb<-s_sub; if(!is.null(sb$support_ids))sb$support_ids<-sb$support_ids[idx]
          graph_from_edges(filter_edges(compute_edges(dfm_full[idx, ], tok_full[idx], sb), sb)$ed0, sb) }
      }, error = function(e) stop(sprintf("Network subsample %d failed: %s", b, conditionMessage(e))))
      if (compare_fits) {
        fa <- fit(ref_g, seeds[b, 3]); fb <- fit(ref_g, seeds[b, 4])
        draws$full_pair[b] <- sna_partition_stats(fa, fb)$ari
        draws$full_vs_saved[b] <- sna_partition_stats(ref_mem, fa)$ari
        draws$full_groups[b] <- length(unique(fa))
        recovery$full_jaccard <- recovery$full_jaccard + sna_community_recovery(ref_mem, fa)$best_jaccard
      }
      if (is.null(g_b)) next
      rank_samples[b, ] <- sna_align_centrality(sna_centralities(g_b, transform), ref_nodes, rank_metric)
      n_nodes_b[b] <- igraph::vcount(g_b); n_edges_b[b] <- igraph::ecount(g_b)
      nb <- igraph::V(g_b)$name
      eb <- igraph::as_data_frame(g_b, what = "edges")
      eb_key <- sna_edge_key(eb$from, eb$to)
      hit_e <- ref_edge_key %in% eb_key
      edge_hits[hit_e] <- edge_hits[hit_e] + 1
      hit_n <- ref_nodes %in% nb
      node_hits[hit_n] <- node_hits[hit_n] + 1
      mb <- tryCatch(fit(g_b, seeds[b, 2]), error = function(e)
        stop(sprintf("Subsample community fit %d failed. %s", b, conditionMessage(e))))
      if (compare_methods) {
        subset <- sna_method_memberships(g_b, seeds[b, 2], sna_resolution(s), sna_restarts(s),
                                         setNames(list(mb), s$community_algorithm))
        method_state <- sna_method_record(method_state, subset, b)
      }
      same <- hit_e & (mb[e_a] == mb[e_b]); same[is.na(same)] <- FALSE
      edge_same[same] <- edge_same[same] + 1
      common <- intersect(ref_nodes, nb)
      if (length(common) >= 2) {
        stats <- sna_partition_stats(ref_mem[common], mb[common])
        ari[b] <- stats$ari
        node_jac_sum[common] <- node_jac_sum[common] + stats$jaccard
        node_jac_n[common] <- node_jac_n[common] + 1
      }
      if (compare_fits) {
        mb2 <- fit(g_b, seeds[b, 5])
        draws$shared_nodes[b] <- length(common)
        draws$full_pair_shared[b] <- sna_partition_stats(fa[common], fb[common])$ari
        draws$subset_pair_shared[b] <- sna_partition_stats(mb[common], mb2[common])$ari
        draws$full_vs_subset_shared[b] <- sna_partition_stats(fa[common], mb[common])$ari
        draws$subset_vs_saved[b] <- ari[b]
        draws$subset_groups[b] <- length(unique(mb))
        recovered <- sna_community_recovery(ref_mem, mb)
        recovery$retained <- recovery$retained + recovered$retained
        recovery$subset_jaccard <- recovery$subset_jaccard + recovered$best_jaccard
      }
    }
    if (compare_fits) {
      for (key in c("retained", "full_jaccard", "subset_jaccard")) recovery[[key]] <- recovery[[key]] / B
      draws$subset_nodes <- n_nodes_b
      draws$subset_edges <- n_edges_b
      diagnostic <- list(draws = draws, summary = sna_agreement_summary(draws), recovery = recovery,
                         algorithm = s$community_algorithm, resolution = sna_resolution(s), restarts = sna_restarts(s))
    }
    if (compare_methods)
      method_results <- sna_method_finish(method_state, s$seed, sna_resolution(s), sna_restarts(s))
    # Baseline for count weights + fixed threshold in document mode: the share
    # of subsamples in which an edge supported by w documents still has >= thr
    # of them (hypergeometric). Ignores node filtering, so it is an upper
    # reference. Not defined for cluster subsampling or other weight schemes.
    expected_inc <- rep(NA_real_, nrow(e_df))
    support_bound <- rep(NA_real_, nrow(e_df))
    min_docs_sub <- if (is.null(s_sub$min_edge_docs)) 1 else s_sub$min_edge_docs
    if (is.null(groups) && identical(s$weight_method, "count") && !identical(s$window_mode, "slide") &&
        identical(s$filter_mode, "threshold")) {
      thr <- max(ceiling(s_sub$threshold_value), min_docs_sub)
      w <- as.integer(round(e_df$weight))
      expected_inc <- stats::phyper(thr - 1, w, n - w, m, lower.tail = FALSE)
    } else if (is.null(groups) && !identical(s$window_mode, "slide") && min_docs_sub >= 2 && !is.null(ref$edges$n_docs)) {
      # Other weights: only the document-support requirement has a closed form.
      # P(support >= minimum) is an UPPER bound on inclusion, because the
      # weight itself is recomputed (and filtered) in every subsample.
      k <- match(paste(e_a, e_b), paste(pmin(ref$edges$from, ref$edges$to), pmax(ref$edges$from, ref$edges$to)))
      w <- as.integer(ref$edges$n_docs[k])
      support_bound <- stats::phyper(min_docs_sub - 1, w, n - w, m, lower.tail = FALSE)
    }
    list(
      run_id = ref$run_id, B = B, seed = s$seed + 1, method = "subsampling without replacement",
      fraction = fraction, m = m, n_units = n_units, scaled_thresholds = isTRUE(scale_thresholds),
      subsample_settings = s_sub[intersect(c("min_term_freq","min_term_docs","min_edge_docs","min_edge_sources","threshold_value"), names(s_sub))],
      unit = if (is.null(groups)) "documents" else sprintf("clusters (%d)", length(groups)),
      edges = data.frame(from = e_df$from, to = e_df$to, weight = e_df$weight,
                         inclusion = edge_hits / B, expected_inclusion = expected_inc,
                         support_upper_bound = support_bound,
                         same_community = ifelse(edge_hits > 0, edge_same / edge_hits, NA_real_),
                         stringsAsFactors = FALSE),
      nodes = data.frame(Word = ref_nodes, inclusion = unname(node_hits) / B,
                         community_stability = unname(ifelse(node_jac_n > 0, node_jac_sum / node_jac_n, NA_real_)),
                         stringsAsFactors = FALSE),
      method_comparison = method_results, community_diagnostic = diagnostic, ari = ari, n_nodes = n_nodes_b, n_edges = n_edges_b,
      ranks = sna_rank_summary(ref_cent, rank_samples, ref_nodes, top_n = min(20, length(ref_nodes))),
      rank_metric = rank_metric
    )
  }

  observe({
    df <- finalData_raw(); req(df)
    updateSelectInput(session, "bootClusterCol", choices = c("Rows (documents)" = "", names(df)), selected = retained_choice("bootClusterCol",c("",names(df))))
  })
  netBootComputed <- eventReactive(input$runNetBootstrap, {
    nd <- networkData(); req(nd, nd$graph)
    B <- max(20, round(num_or(input$nBootNet, 100)))
    frac <- num_or(input$bootFraction, 0.8)
    shiny::validate(need(frac >= 0.5 && frac <= 0.95, "Share of units kept must be between 0.5 and 0.95."))
    cl <- NULL
    if (isTruthy(input$bootClusterCol)) {
      df <- nd$snapshot$data
      shiny::validate(need(input$bootClusterCol %in% names(df), "Resampling column is not in this network snapshot. Rebuild the network or choose a snapshot column."))
      cl <- as.character(df[[input$bootClusterCol]])
      shiny::validate(need(!anyNA(cl) && all(nzchar(cl)), "Cluster IDs must be complete; missing author IDs cannot be pooled into one cluster."))
    }
    withProgress(message = "Document subsampling...", value = 0, {
      result <- bootstrap_network(nd$snapshot$tokens, nd$snapshot$dfm, nd$settings, nd, B = B, cluster = cl,
                        report_progress = function(step, detail = NULL) incProgress(step, detail = detail),
                        fraction = frac, scale_thresholds = !identical(input$bootScaleThresholds, FALSE),
                        compare_fits = isTRUE(input$compareCommunityFits),
                        compare_methods = isTRUE(input$compareCommunityMethods),
                        rank_metric = if (isTruthy(input$bootRankMetric)) input$bootRankMetric else "Strength")
      result$settings <- list(method = "subsampling without replacement", fraction = frac,
        cluster_column = if(is.null(cl)) NULL else input$bootClusterCol,
        separate_seeds = TRUE, compare_methods = isTRUE(input$compareCommunityMethods), compare_fits = isTRUE(input$compareCommunityFits),
        restarts = sna_restarts(nd$settings), algorithm = nd$settings$community_algorithm,
        resolution = sna_resolution(nd$settings),
        n_units = if(is.null(cl)) nrow(nd$snapshot$data) else length(unique(cl)),
        edge_same_community_condition = "edge present in resample",
        node_community_stability_condition = "node present with at least two shared nodes")
      result$runtime <- sna_runtime_manifest(packages=pkgs,code_paths=code_paths())
      result
    })
  })
  netBootRun <- reactive(restore_or_compute("bootstrap","runNetBootstrap",netBootComputed))

  netBootResults <- reactive({
    out <- netBootRun(); nd <- networkData(); req(nd)
    shiny::validate(need(identical(out$run_id, nd$run_id), "The network has changed. Run Network stability again."))
    shiny::validate(need(!isTRUE(out$m >= out$n_units), "No units were dropped. Rerun with at least three units."))
    out
  })
  output$communityMethodReport <- renderUI({
    d <- netBootResults()$method_comparison
    if (is.null(d)) {
      if (isTRUE(input$compareCommunityMethods))
        return(p("Run stability analysis again to include the four algorithms."))
      return(NULL)
    }
    s <- d$settings
    fmt <- function(x) if (is.finite(x)) sprintf("%.3f", x) else "—"
    small_table <- function(headers, rows) {
      div(class = "method-table", tabindex = "0",
          tags$table(tags$thead(tags$tr(lapply(headers, function(z) tags$th(scope = "col", z)))),
                     tags$tbody(rows)))
    }
    methods <- lapply(seq_len(nrow(d$methods)), function(i) {
      x <- d$methods[i, ]
      tags$tr(tags$th(scope = "row", x$method), tags$td(x$groups),
        tags$td(sprintf("%.1f%%", 100 * x$largest_share)), tags$td(x$one_group_draws),
        tags$td(fmt(x$median)), tags$td(x$valid))
    })
    pairs <- lapply(seq_len(nrow(d$pairs)), function(i) {
      x <- d$pairs[i, ]
      tags$tr(tags$th(scope = "row", paste(x$first, " / ", x$second)),
              tags$td(fmt(x$full_ari)), tags$td(fmt(x$median)), tags$td(x$valid))
    })
    div(class = "subpanel method-report",
      h4("Agreement across algorithms"),
      p(sprintf("%d of %d subsets produced a graph. Median overlap was %.1f of %d reference nodes.",
                s$nonempty, s$draws, s$median_shared, s$reference_nodes)),
      p(sprintf("Louvain and Leiden use %d starts at resolution %g. Infomap uses %d trials. Walktrap uses four steps.",
                s$restarts, s$resolution, s$restarts)),
      h5("Stability within each algorithm"),
      p("Groups and Largest share refer to the full network. For each algorithm, Median ARI summarizes agreement between the full network and its subsets, using only the terms they share."),
      small_table(c("Algorithm","Groups","Largest share","One-group subsets","Median ARI","Valid draws"), methods),
      if (any(d$methods$groups == 1 | d$methods$one_group_draws > 0))
        p(class = "method-note", "Some fits assign every term to the same community. Every pair then belongs to the same group, regardless of the terms involved."),
      h5("Agreement between algorithms"),
      p("Both algorithms in a pair use the same nodes and weights. An ARI of 1 indicates identical partitions. A dash marks an undefined comparison. Medians exclude undefined values."),
      small_table(c("Methods","Full ARI","Median subset ARI","Valid draws"), pairs),
      h5("Words grouped together by all four methods"),
      p("Each group lists the terms that all four methods place together in the full network. Individual methods may include additional terms. Community numbers apply only within their column."),
      p("All present counts subsets that retain every member. Intact counts those in which all four methods also keep the members together. The two shares use all draws and draws with all members present, respectively. A single term has no co-assignment score."),
      DTOutput("methodTerms"),
      div(class = "btn-row", downloadButton("exportMethodTerms", "Word groups (CSV)"),
        downloadButton("exportMethodDraws", "Comparisons by draw (CSV)"),
        downloadButton("exportMethodPairs", "Method pairs (CSV)")))
  })
  output$methodTerms <- renderDT({
    d <- netBootResults()$method_comparison; req(d)
    x <- d$terms
    x <- x[order(x$joint_group, x$Word), c("Word","joint_group","joint_size","all_present","intact_draws",
                                        "intact_share","together_when_present",sna_method_names)]
    DT::datatable(x, rownames = FALSE, selection = "none", escape = TRUE,
      colnames = c("Word","Joint group","Size","All present","Intact","Share of draws","Share when present",sna_method_names),
      options = list(pageLength = 10, scrollX = TRUE, order = list())) |>
      DT::formatRound(columns = c("intact_share","together_when_present"), digits = 3)
  }, server = TRUE)
  method_download <- function(key) downloadHandler(
    filename = function() paste0("community_methods_", key, "_", Sys.Date(), ".csv"),
    content = function(f) {
      d <- netBootResults()$method_comparison; req(d)
      sna_write_csv(data.frame(d[[key]], as.data.frame(d$settings)[rep(1L, nrow(d[[key]])), , drop = FALSE],
                              row.names = NULL), f)
    })
  output$exportMethodTerms <- method_download("terms")
  output$exportMethodPairs <- method_download("pairs")
  output$exportMethodDraws <- method_download("draws")

  output$communityFitReport <- renderUI({
    r <- netBootResults()
    d <- r$community_diagnostic
    if (is.null(d)) {
      if (isTRUE(input$compareCommunityFits))
        return(p("Run stability analysis again to include the comparison of community fits."))
      return(NULL)
    }
    z <- d$summary
    rows <- lapply(seq_len(nrow(z)), function(i) {
      row <- z[i, ]
      fmt <- function(x) if (is.finite(x)) sprintf("%.3f", x) else "—"
      span_range <- if (row$valid) sprintf("%s to %s", fmt(row$p10), fmt(row$p90)) else "Undefined"
      div(class = "agreement-row",
          span(row$comparison),
          strong(fmt(row$median)),
          span(class = "agreement-range", span_range),
          span(sprintf("%d / %d", row$valid, row$total)))
    })
    trials <- if (d$algorithm %in% c("Louvain", "Leiden", "Infomap"))
      sprintf(" · %d starts or trials per fit", d$restarts) else " · repeated deterministic fits may agree by design"
    div(class = "subpanel fit-report",
      h4("Community agreement"),
      p(sprintf("%s%s · median %.1f of %d reference nodes shared per draw",
                d$algorithm, trials, median(d$draws$shared_nodes), nrow(r$nodes))),
      p("The adjusted Rand index (ARI) measures agreement in community assignments after accounting for chance. An ARI of 1 indicates identical partitions. The range spans the 10th to 90th percentiles of valid draws."),
      div(class = "agreement-row agreement-head", span("Comparison"), span("Median ARI"), span("Range"), span("Valid draws")),
      rows,
      p("If the two new fits on the full network agree with each other but differ from the saved partition, the original fit may be unusual. The rows for shared nodes reflect both sampling variation and variation between fits."),
      p("ARI is undefined when fewer than two nodes are shared or the denominator is zero. Check how many nodes the graphs share before interpreting agreement."),
      h5("Recovery of saved communities"),
      p("Retained gives the mean proportion of a community’s original nodes that remain. Jaccard measures overlap with the closest matching community. Both gains and losses reduce overlap. Empty graphs score zero."),
      DTOutput("communityRecovery"),
      div(class = "btn-row",
        downloadButton("exportFitDraws", "Agreement by draw (CSV)"),
        downloadButton("exportRecovery", "Community recovery (CSV)")))
  })
  output$communityRecovery <- renderDT({
    d <- netBootResults()$community_diagnostic
    req(d)
    DT::datatable(d$recovery, rownames = FALSE, selection = "none",
      colnames = c("Community", "Size", "Retained", "Subset Jaccard", "Full graph Jaccard"),
      options = list(pageLength = 10, scrollX = TRUE, dom = "tip")) |>
      DT::formatRound(columns = c("retained", "subset_jaccard", "full_jaccard"), digits = 3)
  }, server = FALSE)
  output$exportFitDraws <- downloadHandler(filename = function() paste0("community_fits_", Sys.Date(), ".csv"),
    content = function(f) {
      r <- netBootResults(); d <- r$community_diagnostic; req(d)
      sna_write_csv(data.frame(d$draws, algorithm = d$algorithm, resolution = d$resolution,
        restarts = d$restarts, seed = r$seed, kept = r$m, units = r$n_units,
        scaled_thresholds = r$scaled_thresholds), f)
    })
  output$exportRecovery <- downloadHandler(filename = function() paste0("community_recovery_", Sys.Date(), ".csv"),
    content = function(f) {
      d <- netBootResults()$community_diagnostic; req(d)
      sna_write_csv(d$recovery, f)
    })
  output$netBootSummary <- renderPrint({
    r <- netBootResults(); req(r)
    inc <- r$edges$inclusion; ninc <- r$nodes$inclusion; ari <- r$ari[is.finite(r$ari)]
    ok <- r$n_edges > 0
    frac <- if (is.null(r$fraction)) NA_real_ else r$fraction
    if (is.null(r$method)) cat("WARNING: sampling method unavailable. Rerun the analysis before interpreting these results.\n\n")
    kept <- if (is.null(r$m) || is.null(r$n_units)) "unknown" else
      sprintf("%d/%d units (%.1f%%)", r$m, r$n_units, 100 * r$m / r$n_units)
    cat(sprintf("Sampling without replacement: %d subsamples of %s, %.1f%% requested, %s kept (%d produced a network)\n",
                r$B, r$unit, 100 * frac, kept, sum(ok)))
    cat(strrep("=", 84), "\n")
    if (!any(ok)) { cat("No resample retained an edge under the selected filters.\n"); return(invisible(NULL)) }
    cat(sprintf("Reference network: %d nodes, %d edges. Subsample networks: median %d nodes (IQR %d-%d), median %d edges.\n",
                nrow(r$nodes), nrow(r$edges), as.integer(stats::median(r$n_nodes[ok])),
                as.integer(stats::quantile(r$n_nodes[ok], .25)), as.integer(stats::quantile(r$n_nodes[ok], .75)),
                as.integer(stats::median(r$n_edges[ok]))))
    cat(sprintf("Edge inclusion: %.0f%% of reference edges appear in >= 90%% of resamples, %.0f%% in >= 50%%; median = %.2f.\n",
                100 * mean(inc >= .9), 100 * mean(inc >= .5), stats::median(inc)))
    cat(sprintf("Node inclusion: %.0f%% of reference nodes appear in >= 90%% of resamples.\n", 100 * mean(ninc >= .9)))
    if (length(ari)) cat(sprintf("Community agreement (ARI on common nodes): mean = %.3f, SD = %.3f, 5th-95th pct = %.3f to %.3f.\n",
                                 mean(ari), stats::sd(ari), stats::quantile(ari, .05), stats::quantile(ari, .95)))
    cat(sprintf("Edges whose endpoints share a community (when the edge is present): median = %.2f.\n", stats::median(r$edges$same_community, na.rm = TRUE)))
    if (!is.null(r$edges$expected_inclusion) && any(is.finite(r$edges$expected_inclusion))) {
      ex <- r$edges$expected_inclusion
      cat(sprintf("Baseline (support only): median expected inclusion = %.2f; observed minus expected, median = %+.2f.\n",
                  stats::median(ex, na.rm = TRUE), stats::median(inc - ex, na.rm = TRUE)))
      cat("  Compare the inclusion rate with the rate expected from document support alone.\n")
    }
    if (!is.null(r$edges$support_upper_bound) && any(is.finite(r$edges$support_upper_bound)))
      cat(sprintf("Support-only upper bound (P[support >= minimum] in a subsample): median = %.2f. Inclusion cannot be expected to exceed it.\n",
                  stats::median(r$edges$support_upper_bound, na.rm = TRUE)))
    if (isTRUE(r$scaled_thresholds))
      cat(sprintf("Count-based cut-offs were scaled to the subsample size: %s.\n",
                  paste(names(r$subsample_settings), unlist(r$subsample_settings), sep = " = ", collapse = ", ")))
    else cat("Count-based cut-offs were NOT scaled: edges near the threshold drop out by construction.\n")
    cat("\nReading: higher inclusion indicates greater resampling stability. ARI compares partitions on common nodes.\n")
    cat("Values such as inclusion 0.9 or ARI 0.5 are exploratory reference points, not validated universal cutoffs.\n")
    cat("Subsampling reflects corpus composition and community fitting. Sampling bias may remain.\n")
  })
  output$netBootPlot <- renderPlot({
    r <- netBootResults(); req(r); par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
    hist(r$edges$inclusion, breaks = seq(0, 1, by = 0.05), main = "Edge inclusion frequency", xlab = "Share of resamples containing the edge", col = "#4361ee", border = "white")
    abline(v = 0.9, col = "red", lty = 2)
    ari <- r$ari[is.finite(r$ari)]
    if (length(ari) > 1) hist(ari, breaks = 20, main = "Community agreement (ARI)", xlab = "ARI vs reference partition", col = "#2a9d8f", border = "white")
    else { plot.new(); title(main = "ARI not available") }
  }, res = 96)
  output$netBootEdges <- renderDT({
    r <- netBootResults(); req(r)
    DT::datatable(r$edges[order(r$edges$inclusion), ], options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) |>
      DT::formatRound(columns = intersect(c("weight", "inclusion", "expected_inclusion", "support_upper_bound", "same_community"), names(r$edges)), digits = 3)
  }, server = TRUE)
  output$netBootNodes <- renderDT({
    r <- netBootResults(); req(r)
    DT::datatable(r$nodes[order(r$nodes$community_stability), ], options = list(pageLength = 10), rownames = FALSE) |>
      DT::formatRound(columns = c("inclusion", "community_stability"), digits = 3)
  }, server = TRUE)
  output$exportNetBootEdges <- downloadHandler(filename = function() paste0("bootstrap_edges_", Sys.Date(), ".csv"),
    content = function(f) { r <- netBootResults(); req(r); sna_write_csv(r$edges, f) })
  output$netBootRanks <- renderDT({
    r <- netBootResults(); req(r, r$ranks)
    x <- r$ranks; names(x)[names(x) == "value"] <- r$rank_metric
    x$Label <- publicationTerms(x$term)
    DT::datatable(x, rownames = FALSE, escape = TRUE, options = list(pageLength = 20, scrollX = TRUE)) |>
      DT::formatRound(columns = c(r$rank_metric, "top_share"), digits = 3)
  }, server = TRUE)
  output$exportNetBootRanks <- downloadHandler(filename = function() paste0("centrality_ranks_", Sys.Date(), ".csv"),
    content = function(f) { r <- netBootResults(); req(r$ranks); x <- r$ranks; names(x)[names(x) == "value"] <- r$rank_metric
      x$Label <- publicationTerms(x$term); sna_write_csv(x, f) })
  output$exportNetBootNodes <- downloadHandler(filename = function() paste0("bootstrap_nodes_", Sys.Date(), ".csv"),
    content = function(f) { r <- netBootResults(); req(r); sna_write_csv(r$nodes, f) })

  # ---- UX: warn when the displayed network no longer matches the settings ---
  # Compare actual settings/data with the immutable build; event ordering must
  # not decide whether a displayed result is stale.
  networkStale <- reactive({
    nd <- tryCatch(networkData(), error = function(e) NULL)
    if (is.null(nd)) return(FALSE)
    current <- tryCatch(current_build_settings(), error = function(e) NULL)
    if (is.null(current)) return(TRUE)
    fields <- setdiff(names(current), "built_at")
    built <- nd$settings
    # When saved settings omit fields, compare results with the
    # behaviour they were computed with, not with an absent value.
    legacy <- list(distance_transform = "inverse", community_restarts = 1, hypergeom_alpha = current$hypergeom_alpha)
    for (k in setdiff(names(legacy), names(built))) built[k] <- list(legacy[[k]])
    !identical(current[fields], built[fields]) ||
      !identical(processingKey(), nd$snapshot$processing_key)
  })
  observe({
    nd <- tryCatch(networkData(), error = function(e) NULL)
    session$sendCustomMessage("buildState", list(ready = !is.null(nd), stale = !is.null(nd) && networkStale()))
  })
  output$buildPreview <- renderUI({
    df <- finalData(); req(df, input$selectedColumn)
    div(class = "build-preview",
        span(strong(nrow(df)), "documents"), span(strong(input$selectedColumn), "text column"),
        span(if (identical(input$windowMode, "slide")) "Sliding window" else "Same document"),
        span("Min. support", input$minEdgeDocs, "documents"),
        span(input$communityAlgorithm))
  })
  output$analysisRunInfo <- renderUI({
    nd <- tryCatch(networkData(), error = function(e) NULL)
    if (is.null(nd)) return(NULL)
    if (networkStale())
      return(div(class = "stale-banner", role = "status", icon("triangle-exclamation"),
                 "The network and its exports use a previous build. Build again to apply changes."))
    div(class = "build-info", role = "status",
        sprintf("Built %s · %s documents · %s", format(nd$settings$built_at, "%d %b %H:%M"),
                format(nd$settings$n_docs, big.mark = ","), nd$settings$text_column))
  })

  # Edge filters are alternatives: ticking one clears the others, so the screen
  # always shows the filter that is actually applied.
  local({
    filters <- c("useQuantile", "useHypergeom", "useBackbone")
    for (id in filters) local({
      this <- id
      observeEvent(liveInput[[this]], {
        if (isTRUE(liveInput[[this]])) for (other in setdiff(filters, this))
          if (isTRUE(liveInput[[other]])) updateCheckboxInput(session, other, value = FALSE)
      }, ignoreInit = TRUE)
    })
  })
