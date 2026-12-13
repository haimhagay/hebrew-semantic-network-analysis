# Research safeguards independent of Shiny. All indices refer to retained rows.

# CSV export as UTF-8 WITH a byte-order mark. Excel opens a UTF-8 file
# without the mark in the system code page, which turns Hebrew into
# gibberish; readr and "UTF-8-BOM" readers skip the mark.
sna_write_csv <- function(x, file, na = "NA") {
  con <- base::file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  cat("\ufeff", file = con)
  utils::write.table(x, con, sep = ",", dec = ".", qmethod = "double", row.names = FALSE, col.names = TRUE, na = na)
  invisible(file)
}
sna_edge_key <- function(a, b) paste(pmin(a,b),pmax(a,b),sep="\u001f")

sna_pair_documents <- function(tok, from, to, mode="doc", radius=3) {
  vapply(as.list(tok), function(x) {
    i <- which(x == from); j <- which(x == to)
    if (!length(i) || !length(j)) return(FALSE)
    if (mode == "doc") return(TRUE)
    any(vapply(i, function(k) any(abs(j-k) <= radius & j != k), logical(1)))
  }, logical(1))
}

# Restrict document-pair incidence to the requested pairs. Bound temporary
# replicated columns when a very frequent term occurs in many candidate pairs.
sna_pair_incidence <- function(x, i, j, limit = 2e6) {
  cost <- diff(x@p)
  groups <- floor(cumsum(as.double(cost[i]) + cost[j]) / limit)
  if (!length(groups) || groups[1L] == groups[length(groups)])
    return(x[, i, drop = FALSE] * x[, j, drop = FALSE])
  parts <- lapply(split(seq_along(i), factor(groups, levels = unique(groups))), function(ix)
    x[, i[ix], drop = FALSE] * x[, j[ix], drop = FALSE])
  do.call(cbind, unname(parts))
}

# Positions include padding and terms outside the trimmed vocabulary. For
# each positive lag count only within-document events, once per unordered pair.
# A block ends at a document boundary so no window is split across blocks.
sna_window_support <- function(ed, tok, radius, ids, block_tokens = 100000L) {
  if (length(radius) != 1L || !is.finite(radius) || radius < 1 || radius != floor(radius))
    stop("Context radius must be a positive integer.")
  terms <- unique(c(ed$From, ed$To))
  stride <- as.double(length(terms))
  pair <- function(a, b) (pmin(a, b) - 1) * stride + pmax(a, b)
  keys <- pair(match(ed$From, terms), match(ed$To, terms))
  docs <- as.list(tok)
  blocks <- split(seq_along(docs), floor(cumsum(as.double(lengths(docs))) / block_tokens))
  source <- if (!is.null(ids)) match(ids, unique(ids))
  hits <- vector("list", length(blocks))
  for (k in seq_along(blocks)) {
    rows <- blocks[[k]]
    lens <- lengths(docs[rows])
    if (max(lens) < 2L) next
    document <- rep.int(rows, lens)
    term <- match(unlist(docs[rows], use.names = FALSE), terms, nomatch = 0L)
    events <- lapply(seq_len(min(radius, max(lens) - 1L)), function(lag) {
      left <- seq_len(length(term) - lag)
      right <- left + lag
      a <- term[left]; b <- term[right]
      ok <- document[left] == document[right] & a != b & a > 0L & b > 0L
      edge <- match(pair(a[ok], b[ok]), keys)
      found <- !is.na(edge)
      cbind(row = document[left[ok][found]], edge = edge[found])
    })
    events <- do.call(rbind, events)
    ed$n_cooc <- ed$n_cooc + tabulate(events[, 2], nrow(ed))
    # Only distinct document-edge and source-edge combinations count as support.
    events <- events[!duplicated((events[, 1] - 1) * nrow(ed) + events[, 2]), , drop = FALSE]
    ed$n_docs <- ed$n_docs + tabulate(events[, 2], nrow(ed))
    if (!is.null(ids)) hits[[k]] <- unique((source[events[, 1]] - 1) * nrow(ed) + events[, 2] - 1)
  }
  if (!is.null(ids)) {
    distinct <- unique(unlist(hits, use.names = FALSE))
    ed$n_sources <- as.numeric(tabulate(distinct %% nrow(ed) + 1, nrow(ed)))
  }
  ed
}

sna_edge_support <- function(ed, dfm, tok, s) {
  if(nrow(dfm)!=quanteda::ndoc(tok) || !identical(quanteda::docnames(dfm),quanteda::docnames(tok))) stop("Support document order is not aligned.")
  if(!all(c(ed$From,ed$To) %in% quanteda::featnames(dfm)))stop("Edge terms absent from vocabulary.")
  counts <- ed$n_cooc
  ed$n_cooc <- ed$n_docs <- numeric(nrow(ed)); ed$n_sources <- rep(NA_real_, nrow(ed))
  if (!nrow(ed)) return(ed)
  ids <- s$support_ids
  if (!is.null(ids) && (length(ids) != nrow(dfm) || anyNA(ids) || any(!nzchar(trimws(ids)))))
    stop("Source support requires complete IDs aligned to retained documents.")
  if (identical(s$window_mode, "slide"))
    return(sna_window_support(ed, tok, s$context_window, ids))
  # Document weights already use the same binary co-occurrence counts.
  if (is.null(counts) || !is.null(ids)) {
    binary <- methods::as(quanteda::dfm_weight(dfm,"boolean"), "dgCMatrix")
    i <- match(ed$From, colnames(binary)); j <- match(ed$To, colnames(binary))
    if (is.null(counts)) counts <- as.numeric(Matrix::crossprod(binary)[cbind(i,j)])
    if (!is.null(ids)) {
      source <- Matrix::sparseMatrix(i = match(ids, unique(ids)), j = seq_along(ids), x = 1)
      present <- sna_pair_incidence(binary, i, j)
      ed$n_sources <- as.numeric(Matrix::colSums((source %*% present) > 0))
    }
  }
  ed$n_cooc <- ed$n_docs <- counts
  ed
}

sna_context_table <- function(tok, data, text_column, term, window=5, side="Corpus") {
  if(!is.data.frame(data) || !text_column %in% names(data) || nrow(data)!=quanteda::ndoc(tok)) stop("Context source rows or text column are not aligned.")
  k <- as.data.frame(quanteda::kwic(tok,pattern=term,window=window,valuetype="fixed",case_insensitive=FALSE))
  if (!nrow(k)) return(data.frame())
  rows <- match(k$docname,quanteda::docnames(tok))
  if (anyNA(rows)) stop("Context document IDs are not aligned.")
  meta <- data[rows,setdiff(names(data),text_column),drop=FALSE]
  names(meta) <- paste0("source.",names(meta))
  cbind(data.frame(side=side, text_column=text_column,
    processed_from=k$from, processed_to=k$to,
    before=stringr::str_squish(as.character(k$pre)), keyword=as.character(k$keyword),
    after=stringr::str_squish(as.character(k$post)), original_text=as.character(data[[text_column]][rows]),
    stringsAsFactors=FALSE),meta)
}

# A Curveball trade chain on binary row incidence sets. No claim of exact
# independent draws after a finite number of trades: diagnostics are exported.
# Strona et al. (2014), Nature Communications 5:4114.
# strata (optional): trade only between rows of the same stratum (e.g.
# author). This also preserves each author's own term totals, so the null
# keeps who-writes-what and randomizes only which of an author's documents
# the terms fall in. Pair selection stays symmetric within each stratum.
sna_curveball <- function(binary, trades, strata = NULL) {
  m <- methods::as(binary,"dgCMatrix")
  if(anyNA(m@x) || any(!is.finite(m@x)) || any(!m@x %in% c(0,1)))stop("Curveball requires a finite binary matrix.")
  if(length(trades)!=1 || !is.finite(trades) || trades<0 || trades!=as.integer(trades))stop("Trades must be a nonnegative integer.")
  z <- Matrix::summary(m)
  rows <- split(z$j[z$x>0], factor(z$i[z$x>0],levels=seq_len(nrow(m))))
  changed <- 0L
  if (!is.null(strata)) {
    if (length(strata) != nrow(m) || anyNA(strata)) stop("Curveball strata must be complete and aligned to the rows.")
    groups <- split(seq_len(nrow(m)), as.character(strata))
    groups <- groups[lengths(groups) >= 2]
    eligible <- unlist(groups, use.names = FALSE)
    key <- as.character(strata)
  }
  can_trade <- if (is.null(strata)) nrow(m) >= 2 else length(eligible) >= 2
  if (can_trade) for (t in seq_len(trades)) {
    if (is.null(strata)) ij <- sample.int(nrow(m),2) else {
      i <- eligible[sample.int(length(eligible), 1)]; others <- groups[[key[i]]]; others <- others[others != i]
      ij <- c(i, others[sample.int(length(others), 1)])
    }
    a<-rows[[ij[1]]]; b<-rows[[ij[2]]]
    common <- intersect(a,b); aa <- setdiff(a,b); bb <- setdiff(b,a)
    pool <- c(aa,bb)
    if (!length(aa) || !length(bb)) next
    shuffled <- pool[sample.int(length(pool))]
    new_a <- c(common,shuffled[seq_along(aa)])
    new_b <- c(common,shuffled[length(aa)+seq_along(bb)])
    if (!setequal(a,new_a)) changed <- changed+1L
    rows[[ij[1]]] <- new_a; rows[[ij[2]]] <- new_b
  }
  out <- Matrix::sparseMatrix(i=rep(seq_len(nrow(m)),lengths(rows)),j=unlist(rows,use.names=FALSE),
    x=1,dims=dim(m),dimnames=dimnames(m))
  attr(out,"changed_trades") <- changed
  out
}

# Input values restored from a project are available synchronously to analysis,
# while Shiny sends the corresponding controls to the browser.
`$.sna_input_proxy` <- function(x, name) unclass(x)[["read"]](name)
`[[.sna_input_proxy` <- function(x, name, ...) unclass(x)[["read"]](name)

sna_graph_statistics <- function(g, algorithm="Louvain", repeats=3, resolution=1) {
  n <- igraph::vcount(g); e <- igraph::ecount(g)
  vals <- list(density=if(n>1)igraph::edge_density(g) else NA_real_,
    transitivity=NA_real_, avg_path_length=NA_real_, modularity=NA_real_, assortativity=NA_real_,
    core_density=NA_real_,core_size=NA_real_,nodes=n,edges=e,components=if(n)igraph::components(g)$no else 0,
    reachable_fraction=if(n>1)sum(igraph::components(g)$csize*(igraph::components(g)$csize-1))/(n*(n-1)) else NA_real_)
  if (!e || n<2) return(vals)
  gu <- if ("weight" %in% igraph::edge_attr_names(g)) igraph::delete_edge_attr(g,"weight") else g
  vals$transitivity <- igraph::transitivity(gu,"global")
  vals$avg_path_length <- igraph::mean_distance(gu,directed=FALSE,weights=NA,unconnected=TRUE)
  vals$assortativity <- igraph::assortativity_degree(gu,directed=FALSE)
  vals$modularity <- median(replicate(repeats, {
    comm <- switch(algorithm, Leiden=igraph::cluster_leiden(gu,objective_function="modularity",resolution=resolution,n_iterations=-1),
      Walktrap=igraph::cluster_walktrap(gu), Fastgreedy=igraph::cluster_fast_greedy(gu), Infomap=igraph::cluster_infomap(gu),
      igraph::cluster_louvain(gu,resolution=resolution))
    igraph::modularity(gu,igraph::membership(comm),resolution=resolution)
  }))
  k <- igraph::coreness(gu); ids <- which(k==max(k))
  vals$core_size <- length(ids)/n
  vals$core_density <- if(length(ids)>1)igraph::edge_density(igraph::induced_subgraph(gu,ids)) else NA_real_
  vals
}

sna_null_metrics <- c("transitivity", "avg_path_length", "modularity", "assortativity", "core_density")

# Keep the planned family intact when an observed statistic is undefined.
sna_null_holm <- function(p_values) {
  p <- unlist(p_values[sna_null_metrics], use.names = TRUE)
  as.list(stats::p.adjust(p, method = "holm", n = length(sna_null_metrics)))
}

# Situations in which the null comparison cannot be informative.
sna_null_diagnostics <- function(res) {
  w <- character()
  dens <- res$observed$density
  if (is.finite(dens) && dens > .5)
    w <- c(w, sprintf("The network is very dense (density %.2f): degree-preserving randomization has almost no freedom, so observed and null values nearly coincide. Raise the edge thresholds before testing.", dens))
  flat <- sna_null_metrics[vapply(sna_null_metrics, function(k) { x <- res$null_models[[k]]; x <- x[is.finite(x)]
    length(x) > 1 && stats::sd(x) < 1e-12 }, logical(1))]
  if (length(flat))
    w <- c(w, sprintf("Degenerate null distribution (every randomized graph gives the same value): %s. Their p-values carry no information.", paste(flat, collapse = ", ")))
  if (isTRUE(res$n_simulations < 200))
    w <- c(w, sprintf("Only %d simulations: the smallest attainable p is %.3f, so after Holm correction across five tests nothing can reach p < .05 unless B is about 100 or more. Use >= 999 for reporting.",
                      res$n_simulations, 1 / (res$n_simulations + 1)))
  if (!is.null(res$mixing_diagnostics) && isTRUE(res$mixing_diagnostics$unique_states < .5 * res$n_simulations))
    w <- c(w, "The incidence chain visited few distinct states; increase the mixing effort.")
  if (identical(res$model, "rewire"))
    w <- c(w, "Rewiring the filtered graph ignores which documents and authors produced the edges. For sampling uncertainty use the author-level subsampling and centrality stability below; for an author-aware null use the incidence model with trades within authors.")
  w
}

sna_null_compare <- function(observed, generate, B=1000, seed=42, algorithm="Louvain", repeats=3,
                             resolution=1, report_progress=NULL, description="degree-preserving rewiring") {
  if (length(B)!=1 || !is.finite(B) || B<2 || B>5000 || B!=as.integer(B)) stop("Simulations must be an integer from 2 to 5000.")
  set.seed(seed)
  obs <- sna_graph_statistics(observed,algorithm,repeats,resolution)
  draws <- vector("list",B)
  for (i in seq_len(B)) {
    g <- generate(i)
    if (is.null(g)) g <- igraph::make_empty_graph(directed=FALSE)
    draws[[i]] <- sna_graph_statistics(g,algorithm,repeats,resolution)
    if (!is.null(report_progress)) report_progress(1/B,detail=paste("Simulation",i,"of",B))
  }
  null <- as.list(as.data.frame(do.call(rbind,lapply(draws,unlist))))
  p <- vapply(sna_null_metrics,function(k) {
    x <- null[[k]]; v<-obs[[k]]
    # Undefined draws are never deleted: each counts as an exceedance on both
    # sides, which keeps the Monte Carlo p-value valid (conservative).
    if (!is.finite(v)) return(NA_real_)
    bad <- !is.finite(x)
    hi <- (1+sum(bad | x>=v, na.rm=TRUE))/(B+1); lo <- (1+sum(bad | x<=v, na.rm=TRUE))/(B+1)
    if(k %in% c("avg_path_length","assortativity")) min(1,2*min(lo,hi)) else hi
  },numeric(1))
  list(observed=obs,null_models=null,p_values=as.list(p),p_adjusted=sna_null_holm(p),
    n_simulations=B,description=description,algorithm=algorithm,repeats=repeats,resolution=resolution,seed=seed,
    undefined=vapply(null,function(x)sum(!is.finite(x)),integer(1)))
}
