# Portable, versioned research projects. No Shiny session or reactive objects are
# persisted. Special analytical classes are encoded as canonical data and rebuilt
# by their public constructors. Source this module without starting the app.

sna_project_schema <- 1L
# Network-dependent supplementary analyses saved with a project (each carries
# the run_id of the network it was computed on).
sna_supplementary <- c("validation", "sensitivity", "bootstrap", "temporal",
                       "comparison", "centrality_stability", "resolution_profile")

sna_require <- function(package) {
  if (!requireNamespace(package, quietly = TRUE))
    stop("Package '", package, "' is required for this operation; install it during setup.", call. = FALSE)
}

sna_hash <- function(x) {
  sna_require("digest")
  digest::digest(x, algo = "sha256", serialize = TRUE, serializeVersion = 3)
}

sna_record <- function(type, data) structure(list(type = type, data = data), class = "sna_portable_record")

sna_pack <- function(x, depth = 0L) {
  if (depth > 100L) stop("Project nesting is too deep.", call. = FALSE)
  if (inherits(x, "sna_portable_record")) stop("Reserved project class in input.", call. = FALSE)
  if (inherits(x, "igraph")) {
    sna_require("igraph")
    return(sna_record("igraph", sna_pack(list(
      vertices = igraph::as_data_frame(x, what = "vertices"),
      edges = igraph::as_data_frame(x, what = "edges"),
      directed = igraph::is_directed(x), graph_attributes = igraph::graph_attr(x)), depth + 1L)))
  }
  if (inherits(x, "tokens_xptr")) stop("Materialize tokens_xptr as tokens before saving.", call. = FALSE)
  if (inherits(x, "tokens")) {
    sna_require("quanteda")
    return(sna_record("tokens", sna_pack(list(values = as.list(x),
      docvars = quanteda::docvars(x), concatenator = attr(x, "meta")$object$concatenator), depth + 1L)))
  }
  if (inherits(x, "dfm")) {
    sna_require("quanteda"); sna_require("Matrix")
    m <- methods::as(x, "dgCMatrix")
    return(sna_record("dfm", sna_pack(list(i = m@i, p = m@p, x = m@x,
      Dim = m@Dim, Dimnames = dimnames(m), docvars = quanteda::docvars(x)), depth + 1L)))
  }
  if (inherits(x, "sparseMatrix")) {
    sna_require("Matrix")
    m <- methods::as(x, "dgCMatrix")
    return(sna_record("sparse_matrix", sna_pack(list(i = m@i, p = m@p, x = m@x,
      Dim = m@Dim, Dimnames = dimnames(m)), depth + 1L)))
  }
  # readr attaches a session-local parser diagnostic pointer to CSV tables.
  # Parsing problems are checked at import; this pointer is not research data
  # and cannot be restored in another R session. Keep all columns and values.
  if (inherits(x, "spec_tbl_df")) {
    attr(x, "problems") <- NULL
    attr(x, "spec") <- NULL
    class(x) <- setdiff(class(x), "spec_tbl_df")
  }
  if (isS4(x) || is.environment(x) || is.function(x) || is.language(x) ||
      typeof(x) %in% c("externalptr", "weakref") || inherits(x, "connection"))
    stop("Project contains an unsupported live or executable object: ", paste(class(x), collapse = "/"), call. = FALSE)
  if (!(is.null(x) || is.atomic(x) || is.list(x))) stop("Unsupported project value.", call. = FALSE)
  at <- attributes(x)
  if (is.list(x)) {
    out <- lapply(seq_along(x), function(i) sna_pack(x[[i]], depth + 1L))
  } else out <- x
  attributes(out) <- if (is.null(at)) NULL else lapply(at, sna_pack, depth = depth + 1L)
  out
}

sna_unpack <- function(x, depth = 0L) {
  if (depth > 100L) stop("Project nesting is too deep.", call. = FALSE)
  if (inherits(x, "sna_portable_record")) {
    if (!identical(names(x), c("type", "data")) || !is.character(x$type) || length(x$type) != 1L)
      stop("Malformed portable project record.", call. = FALSE)
    d <- sna_unpack(x$data, depth + 1L)
    if (identical(x$type, "tokens")) {
      sna_require("quanteda")
      # as.tokens() drops empty strings; a temporary token restores every padded
      # position through tokens_remove(..., padding=TRUE), including empty docs.
      sentinel <- "__SNA_PADDING_SENTINEL__"
      values <- unlist(d$values, use.names = FALSE)
      while (sentinel %in% values) sentinel <- paste0(sentinel, "_")
      v <- lapply(d$values, function(z) { z[z == ""] <- sentinel; z })
      out <- quanteda::as.tokens(v, concatenator = if (is.null(d$concatenator)) "_" else d$concatenator)
      if (any(values == "")) out <- quanteda::tokens_remove(out, sentinel, valuetype = "fixed",
                                                           case_insensitive = FALSE, padding = TRUE)
      quanteda::docvars(out) <- d$docvars
      return(out)
    }
    if (x$type %in% c("dfm", "sparse_matrix")) {
      sna_require("Matrix")
      out <- methods::new("dgCMatrix", i = d$i, p = d$p, x = d$x, Dim = d$Dim, Dimnames = d$Dimnames)
      methods::validObject(out)
      if (identical(x$type, "dfm")) {
        sna_require("quanteda"); out <- quanteda::as.dfm(out); quanteda::docvars(out) <- d$docvars
      }
      return(out)
    }
    if (identical(x$type, "igraph")) {
      sna_require("igraph")
      out <- igraph::graph_from_data_frame(d$edges, directed = d$directed, vertices = d$vertices)
      for (nm in names(d$graph_attributes)) out <- igraph::set_graph_attr(out, nm, d$graph_attributes[[nm]])
      return(out)
    }
    stop("Unknown portable project type: ", x$type, call. = FALSE)
  }
  if (isS4(x) || is.environment(x) || is.function(x) || is.language(x) ||
      typeof(x) %in% c("externalptr", "weakref") || inherits(x, "connection"))
    stop("Unexpected live or executable object in project.", call. = FALSE)
  if (!(is.null(x) || is.atomic(x) || is.list(x))) stop("Unsupported project value.", call. = FALSE)
  at <- attributes(x)
  if (is.list(x)) out <- lapply(seq_along(x), function(i) sna_unpack(x[[i]], depth + 1L)) else out <- x
  attributes(out) <- if (is.null(at)) NULL else lapply(at, sna_unpack, depth = depth + 1L)
  out
}

sna_runtime_manifest <- function(packages = c("quanteda", "quanteda.textstats", "igraph", "Matrix",
                                             "shiny", "digest", "stringi", "readr", "xml2"),
                                 code_paths = character()) {
  sna_require("digest")
  versions <- vapply(unique(packages), function(p) {
    if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else NA_character_
  }, character(1))
  code <- lapply(code_paths, function(p) {
    list(file = if (startsWith(p, "R/") || startsWith(p, "www/")) p else basename(p), sha256 = if (file.exists(p)) digest::digest(file = p, algo = "sha256") else NA_character_)
  })
  list(app_version = if (exists("APP_VERSION")) get("APP_VERSION") else NULL,
       r_version = R.version.string, platform = R.version$platform, locale = Sys.getlocale(),
       packages = versions, code = code, session_info = capture.output(utils::sessionInfo()))
}

sna_persistent_inputs <- function(inputs) {
  if (!is.list(inputs)) stop("Inputs must be a named list.", call. = FALSE)
  if (length(inputs) && (is.null(names(inputs)) || anyNA(names(inputs)) ||
                        any(!nzchar(names(inputs))) || anyDuplicated(names(inputs))))
    stop("Input names must be present, unique and nonempty.", call. = FALSE)
  # File-upload temp paths, button counters and selection events are never replayed.
  omit <- c("uploadStopwords", "uploadLabels", "uploadMergeMappings", "uploadCoding",
            "loadSample", "findNode", "pickedNode", "vocabView", "networkView", "validationView", "datafile", "loadEnv", "loadEnvButton", "buildNetwork", "calcWeights", "runValidation",
            "runSensitivity", "runNetBootstrap", "runTemporal", "mergeFreqTable_cell_edit", "detectCollocations", "applyMerge", "removeMerge",
            "addStopword", "removeStopword", "addCompound", "removeCompound", "saveEnv",
            "freqToStopwords", "freqMergeSelected", "suggestMorph", "acceptMorph", "downloadMorphModel",
            "selectMorphHigh", "selectMorphAgreement", "morphPreviewTerm", "manualPhrase", "addManualPhrase", "clearMorphSelection",
            "runCompare", "runCS", "runResolution",
            "detectColloc","addColloc","removeColloc","addMapping","removeMapping","showFreqTable","netForKwic_node")
  keep <- !names(inputs) %in% omit & !grepl("_(rows|columns|cell|cells)_(selected|all|current|clicked)$|_(state|search|initialized|click|hover)$", names(inputs))
  out <- inputs[keep]
  # Uploads in optional controls may have different IDs.
  out <- out[!vapply(out, function(v) is.list(v) && "datapath" %in% names(v), logical(1))]
  sna_pack(out) # fail now if a reactive/session object accidentally entered inputs
  out
}

sna_validate_project <- function(project) {
  if (!is.list(project) || !identical(project$format, "semantic-network-project") ||
      !identical(project$schema_version, sna_project_schema))
    stop("Unsupported project schema. Expected semantic-network-project schema 1.", call. = FALSE)
  required <- c("created_at", "raw_data", "inputs", "processing", "analysis", "import", "runtime", "hashes")
  if (!all(required %in% names(project))) stop("Project is missing required fields.", call. = FALSE)
  if (!is.null(project$raw_data) && !is.data.frame(project$raw_data)) stop("Project raw_data must be a data frame.", call. = FALSE)
  if (!all(vapply(project[c("inputs", "processing", "analysis", "import", "runtime", "hashes")], is.list, logical(1))))
    stop("Project configuration fields must be lists.", call. = FALSE)
  labels<-project$processing$publication_labels
  if(!is.null(labels) && (!is.data.frame(labels) || !identical(names(labels),c("Original","Label")) ||
    anyNA(labels) || anyDuplicated(labels$Original) || any(!nzchar(trimws(labels$Original))) ||
    any(!nzchar(trimws(labels$Label))) || any(grepl("[\r\n\t]",labels$Label))))
    stop("Invalid publication label dictionary.",call.=FALSE)
  nd <- project$analysis$network
  if (!is.null(nd)) {
    if (!is.list(nd) || !is.character(nd$run_id) || length(nd$run_id) != 1L || !nzchar(nd$run_id) ||
        !is.list(nd$settings) || !is.list(nd$snapshot) || !is.data.frame(nd$snapshot$data) ||
        !is.data.frame(nd$nodes) || !is.data.frame(nd$edges) || !inherits(nd$graph, "igraph") ||
        !inherits(nd$snapshot$tokens, "tokens") || !inherits(nd$snapshot$dfm, "dfm"))
      stop("Project network has an incomplete frozen snapshot or analytical objects.", call. = FALSE)
    if (nrow(nd$snapshot$data) != length(nd$snapshot$tokens) ||
        nrow(nd$snapshot$data) != nrow(nd$snapshot$dfm)) stop("Network snapshot document counts disagree.", call. = FALSE)
    if (!identical(quanteda::docnames(nd$snapshot$tokens), quanteda::docnames(nd$snapshot$dfm)))
      stop("Network snapshot document order disagrees between tokens and DFM.", call. = FALSE)
    if (!all(c("Word") %in% names(nd$nodes)) || !all(c("from", "to", "weight") %in% names(nd$edges)) ||
        !identical(as.character(nd$nodes$Word), as.character(igraph::V(nd$graph)$name)) ||
        nrow(nd$edges) != igraph::ecount(nd$graph))
      stop("Network node/edge tables disagree with the graph.", call. = FALSE)
    graph_edges <- igraph::as_data_frame(nd$graph, what = "edges")
    if (!isTRUE(all.equal(nd$edges[, c("from", "to", "weight")],
                          graph_edges[, c("from", "to", "weight")], check.attributes = FALSE)))
      stop("Network edge weights or endpoints disagree with the graph.", call. = FALSE)
    if (!is.null(nd$settings$run_id) && !identical(nd$settings$run_id, nd$run_id))
      stop("Network settings have a mismatched run ID.", call. = FALSE)
    for (nm in sna_supplementary) {
      v <- project$analysis[[nm]]
      rid <- if (is.data.frame(v)) attr(v, "run_id") else if (is.list(v)) v$run_id else NULL
      if (!is.null(v) && !identical(rid, nd$run_id)) stop(nm, " belongs to another network run.", call. = FALSE)
    }
    temporal<-project$analysis$temporal
    if(!is.null(temporal) && (!is.data.frame(temporal$date_audit) ||
      nrow(temporal$date_audit)!=nrow(nd$snapshot$data) || !is.data.frame(temporal$periods) ||
      !is.data.frame(temporal$terms) || !is.data.frame(temporal$summary) ||
      !is.character(temporal$settings_key) || length(temporal$settings_key)!=1))
      stop("Incomplete or misaligned temporal result.",call.=FALSE)
  } else if (any(!vapply(project$analysis[intersect(sna_supplementary, names(project$analysis))], is.null, logical(1)))) {
    stop("Supplementary results require a matching network.", call. = FALSE)
  }
  if (!identical(project$hashes$raw_data, sna_hash(sna_pack(project$raw_data))))
    stop("Raw corpus hash does not match project contents.", call. = FALSE)
  if (!is.null(nd) && !identical(project$hashes$network_data, sna_hash(sna_pack(nd$snapshot$data))))
    stop("Frozen network corpus hash does not match project contents.", call. = FALSE)
  invisible(TRUE)
}

sna_new_project <- function(raw_data = NULL, inputs = list(), processing = list(), network = NULL,
                            scores = NULL, validation = NULL, sensitivity = NULL, bootstrap = NULL,
                            import = list(), runtime = sna_runtime_manifest(), temporal = NULL,
                            comparison = NULL, centrality_stability = NULL, resolution_profile = NULL) {
  out <- list(format = "semantic-network-project", schema_version = sna_project_schema,
              created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"),
              raw_data = raw_data, inputs = sna_persistent_inputs(inputs), processing = processing,
              analysis = list(network = network, scores = scores, validation = validation,
                              sensitivity = sensitivity, bootstrap = bootstrap, temporal = temporal,
                              comparison = comparison, centrality_stability = centrality_stability,
                              resolution_profile = resolution_profile),
              import = import, runtime = runtime,
              hashes = list(raw_data = sna_hash(sna_pack(raw_data)),
                            network_data = if (!is.null(network)) sna_hash(sna_pack(network$snapshot$data)) else NULL))
  sna_validate_project(out); sna_pack(out)
  out
}

# The network snapshot normally holds the same pre-cleaning rows as the
# project. saveRDS does not share identical objects, so the file stored them
# twice; write a marker instead and restore the reference on reading.
sna_raw_marker <- "__SNA_SNAPSHOT_RAW_DATA_IS_PROJECT_RAW_DATA__"
sna_save_project <- function(project, path) {
  sna_validate_project(project)
  nd <- project$analysis$network
  if (!is.null(nd) && !is.null(project$raw_data) && identical(nd$snapshot$raw_data, project$raw_data))
    project$analysis$network$snapshot$raw_data <- sna_raw_marker
  payload <- sna_pack(project)
  envelope <- list(format = "semantic-network-project-file", schema_version = sna_project_schema,
                   algorithm = "sha256-r-serialize-v3", sha256 = sna_hash(payload), payload = payload)
  # Write beside destination then rename so an interrupted save leaves the prior file intact.
  staging <- tempfile(".sna-project-", tmpdir = dirname(path))
  on.exit(unlink(staging), add = TRUE)
  saveRDS(envelope, staging, version = 3, compress = "gzip")
  if (!file.rename(staging, path)) stop("Could not complete project save.", call. = FALSE)
  invisible(path)
}

sna_read_project <- function(path) {
  envelope <- readRDS(path)
  if (!is.list(envelope) || !identical(envelope$format, "semantic-network-project-file") ||
      !identical(envelope$schema_version, sna_project_schema) ||
      !identical(envelope$algorithm, "sha256-r-serialize-v3"))
    stop("This is not a supported versioned project. Legacy environment files require an explicit import.", call. = FALSE)
  if (!identical(envelope$sha256, sna_hash(envelope$payload))) stop("Project integrity check failed (SHA-256 mismatch).", call. = FALSE)
  out <- sna_unpack(envelope$payload)
  if (identical(out$analysis$network$snapshot$raw_data, sna_raw_marker))
    out$analysis$network$snapshot$raw_data <- out$raw_data
  sna_validate_project(out)
  out
}

sna_analysis_metadata <- function(value) {
  if (is.null(value)) return(NULL)
  if (is.data.frame(value)) return(attributes(value)[setdiff(names(attributes(value)), c("names", "row.names", "class"))])
  value[intersect(names(value), c("run_id", "settings", "B", "unit", "null_model", "model",
    "description", "n_simulations", "seed", "algorithm", "repeats", "resolution", "mixing",
    "diagnostics", "mixing_diagnostics", "undefined", "runtime",
    "method", "m", "n_units", "fraction", "scaled_thresholds", "subsample_settings",
    "info", "global", "labels", "cs", "n_per", "units", "scaled", "rank_metric"))]
}

# Per-document source IDs are data, not settings: the manifest and the
# Methods text carry their number and a hash, never the IDs themselves.
sna_redact_ids <- function(settings) {
  ids <- settings$support_ids
  if (!is.null(ids)) settings$support_ids <- sprintf("<%d source IDs, %d distinct; sha256 %s>", length(ids), length(unique(ids)), sna_hash(ids))
  settings
}

sna_project_manifest <- function(project) {
  sna_validate_project(project)
  nd <- project$analysis$network
  list(format = project$format, schema_version = project$schema_version, created_at = project$created_at,
       hashes = project$hashes, import = project$import, pending_inputs = project$inputs,
       processing = project$processing, network_run_id = if (!is.null(nd)) nd$run_id else NULL,
       network_import = if (!is.null(nd)) nd$snapshot$import else NULL,
       network_raw_sha256 = if (!is.null(nd$snapshot$raw_data)) sna_hash(sna_pack(nd$snapshot$raw_data)) else NULL,
       network_settings = if (!is.null(nd)) sna_redact_ids(nd$settings) else NULL,
       score_settings = project$processing$score_settings,
       supplementary_metadata = lapply(project$analysis[intersect(c("scores", sna_supplementary), names(project$analysis))], sna_analysis_metadata),
       included_results = names(project$analysis)[!vapply(project$analysis, is.null, logical(1))],
       runtime = project$runtime)
}

sna_project_methods <- function(project) {
  sna_validate_project(project)
  nd <- project$analysis$network
  fmt <- function(v) if (is.null(v) || !length(v)) "not recorded" else paste(v, collapse = ", ")
  manifest <- sna_project_manifest(project)
  version <- fmt(if (is.null(nd)) project$runtime$app_version else nd$settings$runtime$app_version)
  source <- if (is.null(nd)) project$import else nd$snapshot$import
  raw <- if (is.null(nd)) project$raw_data else nd$snapshot$raw_data
  hash <- if (is.null(nd)) project$hashes$raw_data else manifest$network_raw_sha256
  lines <- c("Analysis record from the saved project", "",
    sprintf("Software: Hagay, H. (2026). Hebrew Semantic Network Analysis (Version %s) [Computer software]. https://github.com/haimhagay/hebrew-semantic-network-analysis", version), "",
    paste("Schema:", project$schema_version, "| Saved (UTC):", project$created_at),
    if (!is.null(nd)) "SOURCE AT NETWORK BUILD",
    paste("Raw corpus SHA-256:", fmt(hash)),
    paste("Imported source:", fmt(source$filename)),
    paste("Source file SHA-256:", fmt(source$source_sha256)),
    paste("Import encoding:", fmt(source$encoding), "| Segmentation:", fmt(source$doc_unit)),
    paste("Raw source rows:", fmt(nrow(raw))), "")
  if (!is.null(nd)) {
    s <- nd$settings
    lines <- c(lines, paste("Network run ID:", nd$run_id),
      paste("Frozen network corpus SHA-256:", project$hashes$network_data),
      paste("Analyzed documents:", nrow(nd$snapshot$data), "| Excluded rows:", nrow(nd$snapshot$excluded)),
      paste("Text column:", fmt(s$text_column), "| Case normalization:", fmt(s$lowercase)),
      paste("Duplicate policy:", fmt(s$dedup), fmt(s$dedup_column), fmt(s$dedup_mode), "| Retweet removal:", fmt(s$remove_rt)),
      paste("Language profile:", fmt(s$language$language), "| Negation words:",
        if (isTRUE(s$language$attach_negation)) "attached to the next word" else if (isTRUE(s$language$preserve_negation)) "kept" else "removed with the stopwords",
        "| Documents per author capped at:", if (isTRUE(s$author_cap >= 1)) s$author_cap else "no cap"),
      paste("Complex negation phrases enabled", isTRUE(s$language$complex_negation)),
      paste("Protected stopword exceptions", length(s$language$protected_terms),
            paste(s$language$protected_terms, collapse = ", ")),
      paste("Vocabulary: term frequency >=", fmt(s$min_term_freq), "| documents per term >=", fmt(s$min_term_docs)),
      if (identical(s$window_mode, "slide")) paste("Context: sliding window | Radius per side:", fmt(s$context_window))
      else "Context: same document",
      paste("Association:", fmt(s$weight_method), "| Probability space:", fmt(s$edge_probability)),
      paste("Edge policy:", fmt(s$weight_policy), "| Filter:", fmt(s$cutoff_label)),
      paste("Node filtering:", fmt(s$node_filter), fmt(s$min_node_degree), "| Giant component only:", fmt(s$giant_only)),
      paste("Edge support: >=", fmt(s$min_edge_docs), "documents",
        if (isTRUE(s$min_edge_sources > 0)) sprintf("and >= %s sources (column '%s')", s$min_edge_sources, fmt(s$support_column)) else "| no source minimum"),
      paste("Community method:", fmt(s$community_algorithm), "| Resolution:", sna_resolution(s), "| Seed:", fmt(s$seed)),
      paste("Result:", nrow(nd$nodes), "nodes,", nrow(nd$edges), "edges."),
      "Removed tokens leave gaps in the sequence. Replaced or compounded phrases occupy one position.",
      paste("Weighted path distances:", switch(if (is.null(s$distance_transform)) "inverse" else s$distance_transform,
        inverse = "1 / weight", neglog = "-log(weight) + sqrt(machine epsilon)", complement = "1 - weight + sqrt(machine epsilon)", s$distance_transform),
        "| Community restarts (best modularity kept):", if (is.null(s$community_restarts)) 1 else s$community_restarts),
      if (isTRUE(s$zero_length_edges > 0)) paste("Perfect similarities:", s$zero_length_edges, "| Harmonic closeness withheld."),
      if (!is.null(s$n_docs_active)) paste("Documents with >= 1 retained term (association probability space):", s$n_docs_active),
      "")
  } else lines <- c(lines, "No network build is included in this project.", "")
  if (!is.null(nd) && (!identical(source, project$import) || !identical(hash, project$hashes$raw_data)))
    lines <- c(lines, "CURRENT INPUT (separate from the frozen network source)",
      paste("Current file:", fmt(project$import$filename), "| Rows:", fmt(nrow(project$raw_data))),
      paste("Current source file SHA-256:", fmt(project$import$source_sha256)),
      paste("Current raw corpus SHA-256:", project$hashes$raw_data), "")
  # dput gives a fully specified, machine-readable R representation without
  # inventing descriptions for settings not recorded in earlier result objects.
  lines <- c(lines, "EXACT PROCESSING, IMPORT, INPUT, BUILD AND RUNTIME MANIFEST (R dput)",
    capture.output(dput(manifest)), "",
    "MATCHED SUPPLEMENTARY ANALYSES")
  for (nm in intersect(c("scores", sna_supplementary), names(project$analysis))) {
    v <- project$analysis[[nm]]
    lines <- c(lines, paste0(nm, ": ", if (is.null(v)) "not included" else "included in project"))
    if (!is.null(v)) {
      if (nm == "bootstrap" && !is.null(v$method_comparison)) {
        cmp <- v$method_comparison
        lines <- c(lines, "Four community algorithms on matched subsets",
          "Each algorithm uses the seed from the original network. Louvain and Leiden retain the partition with the highest modularity. Infomap uses its own trials. Walktrap uses four steps.",
          "For each algorithm, the comparison with the full network uses shared terms. Comparisons between algorithms use the same graph.",
          "ARI percentiles exclude undefined comparisons. Joint groups are intersections of the four full partitions.",
          capture.output(dput(cmp$settings)), capture.output(print(cmp$methods, row.names = FALSE)),
          capture.output(print(cmp$pairs, row.names = FALSE)))
      }
      if (nm == "bootstrap" && !is.null(v$community_diagnostic)) {
        d <- v$community_diagnostic
        lines <- c(lines, "Community fit comparison",
          sprintf("%d draws, %d of %d units retained without replacement. Two fits per graph per draw.", v$B, v$m, v$n_units),
          "Shared-node comparisons restrict both partitions to common terms after fitting.",
          "The percentiles summarize draws with a defined ARI.",
          capture.output(print(d$summary, row.names = FALSE)),
          "For each saved community, the table reports the mean of its best Jaccard matches across draws. Empty subsets score zero.",
          capture.output(print(d$recovery, row.names = FALSE)))
      }
      lines <- c(lines, capture.output(dput(sna_analysis_metadata(v))))
    }
  }
  lines
}

sna_replay_network <- function(project, compute_edges, filter_edges, graph_from_edges,
                               detect_communities) {
  sna_validate_project(project)
  nd <- project$analysis$network
  if (is.null(nd)) stop("Project has no frozen network to replay.", call. = FALSE)
  callbacks <- list(compute_edges, filter_edges, graph_from_edges, detect_communities)
  if (!all(vapply(callbacks, is.function, logical(1)))) stop("Replay requires four pure analysis callbacks.", call. = FALSE)
  # Replaying must not modify the caller's random stream.
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) saved_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had_seed) assign(".Random.seed", saved_seed, envir = .GlobalEnv) else
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  s <- nd$settings
  edges <- compute_edges(nd$snapshot$dfm, nd$snapshot$tokens, s)
  filtered <- filter_edges(edges, s)
  set.seed(s$seed)
  graph <- graph_from_edges(filtered$ed0, s)
  community <- if (!is.null(graph)) {
    args <- list(graph, s$community_algorithm)
    if ("resolution" %in% names(formals(detect_communities))) args$resolution <- sna_resolution(s)
    if ("restarts" %in% names(formals(detect_communities))) args$restarts <- sna_restarts(s)
    do.call(detect_communities, args)
  } else NULL
  list(run_id = nd$run_id, edge_table = edges, filtered_edges = filtered$ed0,
       cutoff_label = filtered$label, graph = graph, community = community,
       scope = "Frozen-token network weights, filtering, topology and community detection; excludes preprocessing, scores and validation.")
}

sna_replay_preprocessing <- function(project, clean_rows, make_tokens_processed, dfm_from_tokens) {
  sna_validate_project(project)
  nd<-project$analysis$network
  if(is.null(nd))stop("No network snapshot to replay.")
  s<-nd$settings
  raw<-nd$snapshot$raw_data
  if(is.null(raw))stop("This older snapshot has no original pre-cleaning rows; frozen-token replay is still available.")
  cleaned<-clean_rows(raw,isTRUE(s$dedup),s$dedup_column,
    if(is.null(s$dedup_mode))"exact" else s$dedup_mode,isTRUE(s$remove_rt),s$rt_column,
    if(is.null(s$author_column)||!nzchar(s$author_column)) NULL else s$author_column,
    if(is.null(s$author_cap)) 0 else s$author_cap)
  d<-cleaned$data
  corp<-sna_corpus_from_data(d,s$text_column)
  quanteda::docnames(corp)<-as.character(seq_len(nrow(d)))
  quanteda::docvars(corp,"row_id")<-seq_len(nrow(d))
  tok<-make_tokens_processed(corp,s$merge_mappings,s$stopwords,s$drop_hash,s$use_iso,s$compounds,
    s$lowercase,s$language,if(is.null(s$sentence_padding))0 else s$sentence_padding)
  dfm<-dfm_from_tokens(tok)
  list(data=d,tokens=tok,dfm=dfm,excluded=cleaned$removed,
       match_tokens=identical(as.list(tok),as.list(nd$snapshot$tokens)),
       match_dfm=isTRUE(all.equal(methods::as(dfm,"dgCMatrix"),methods::as(nd$snapshot$dfm,"dgCMatrix"))))
}
