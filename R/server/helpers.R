# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ---- Helper Functions ----

  # Read losslessly: identifiers, leading zeros and literal "NA" stay strings.
  # Analysis text is never passed through numeric type inference.
  read_utf8 <- function(path, header = TRUE) {
    raw <- readBin(path, "raw", n = file.info(path)$size)
    source_encoding <- "UTF-8"
    if (!stringi::stri_enc_isutf8(raw)) {
      # Hebrew CSV files saved by Excel / Windows are often windows-1255. Convert
      # only when the result is clearly Hebrew text; the conversion is reported
      # and recorded with the import, never silent.
      converted <- tryCatch(stringi::stri_conv(raw, from = "windows-1255", to = "UTF-8"), error = function(e) NA_character_)
      # Every high byte of a Western (Latin-1) file also maps to a Hebrew
      # letter in windows-1255 ("café" -> "cafי"), so "contains Hebrew" is not
      # enough: in real Hebrew text the letters form words of their own and
      # are almost never glued to Latin letters.
      heb <- if (is.na(converted)) 0 else stringi::stri_count_regex(converted, "\\p{Hebrew}")
      glued <- if (is.na(converted)) 0 else stringi::stri_count_regex(converted, "(?<=[A-Za-z])\\p{Hebrew}|\\p{Hebrew}(?=[A-Za-z])")
      if (heb == 0 || glued / heb >= .05)
        stop("CSV is not valid UTF-8 (and not recognizable Hebrew windows-1255). Save it as 'CSV UTF-8' before importing.")
      path <- tempfile(fileext = ".csv")
      writeBin(charToRaw(enc2utf8(converted)), path)
      source_encoding <- "windows-1255 (converted to UTF-8)"
      showNotification("The CSV was in Hebrew windows-1255 encoding and was converted to UTF-8. Check a few rows in Data Preview.", type = "warning", duration = 12)
    }
    out <- readr::read_csv(path, col_names = header, col_types = readr::cols(.default = readr::col_character()),
                           na = character(), trim_ws = FALSE, show_col_types = FALSE,
                           locale = readr::locale(encoding = "UTF-8"))
    if (nrow(readr::problems(out))) stop("CSV parsing failed: inconsistent fields or quoting. Repair the source file before analysis.")
    attr(out,"problems") <- NULL
    attr(out,"spec") <- NULL
    class(out) <- setdiff(class(out),"spec_tbl_df")
    out[] <- lapply(out, safe_utf)
    attr(out, "source_encoding") <- source_encoding
    out
  }

  # DOCX units come from structural w:p elements, including table-cell
  # paragraphs in document order. Deleted tracked text is excluded; insertions
  # are included. Headers/footers/notes are outside document.xml's body.
  read_docx_paragraphs <- function(path) {
    entries <- utils::unzip(path, list = TRUE)
    if (!"word/document.xml" %in% entries$Name) stop("DOCX has no word/document.xml.")
    con <- unz(path, "word/document.xml", open = "rb")
    on.exit(close(con), add = TRUE)
    xml <- xml2::read_xml(con, options = "NONET")
    ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
    paras <- xml2::xml_find_all(xml, "/w:document/w:body//w:p", ns)
    vapply(paras, function(par) {
      nodes <- xml2::xml_find_all(par, ".//w:t[not(ancestor::w:del)] | .//w:tab | .//w:br | .//w:cr", ns)
      # A text-box paragraph can be nested inside a drawing in another w:p.
      # Each text node belongs only to its nearest paragraph, never both.
      owner <- xml2::xml_find_first(nodes, "ancestor::w:p[1]", ns)
      nodes <- nodes[xml2::xml_path(owner) == xml2::xml_path(par)]
      paste(vapply(nodes, function(node) {
        if (xml2::xml_name(node) == "t") xml2::xml_text(node) else " "
      }, character(1)), collapse = "")
    }, character(1))
  }

  read_any <- function(path, original_name, header = TRUE, unit = "paragraphs") {
    ext <- tolower(tools::file_ext(original_name))
    if (ext %in% c("", "csv")) return(read_utf8(path, header))
    if (!ext %in% c("txt", "docx", "pdf")) stop("Unsupported input format.")
    if (ext == "docx") {
      paras <- read_docx_paragraphs(path)
    } else {
      if (ext == "txt") {
        raw <- readBin(path, "raw", n = file.info(path)$size)
        enc <- if (stringi::stri_enc_isutf8(raw)) "UTF-8" else {
          det <- stringi::stri_enc_detect(raw)[[1]]
          if (nrow(det)) det$Encoding[1] else "windows-1255"
        }
        txt <- stringi::stri_encode(raw, enc, "UTF-8")
      } else {
        if (!requireNamespace("readtext", quietly=TRUE) || !requireNamespace("pdftools", quietly=TRUE)) stop("PDF import requires optional readtext and pdftools packages; install them during setup.")
        tmp <- tempfile(fileext = paste0(".", ext))
        on.exit(unlink(tmp), add = TRUE)
        if (!file.copy(path, tmp)) stop("Could not stage uploaded file.")
        txt <- paste(readtext::readtext(tmp)$text, collapse = "\n\n")
      }
      paras <- unlist(stringi::stri_split_regex(safe_utf(txt), "(?:\\r?\\n){2,}"))
    }
    paras <- safe_utf(stringr::str_squish(paras))
    paragraph_id <- seq_along(paras)
    if (unit == "file") { paras <- paste(paras,collapse="\n\n"); paragraph_id <- 1L }
    if (unit == "sentences") {
      pieces <- stringi::stri_split_boundaries(paras, type = "sentence")
      paragraph_id <- rep(paragraph_id, lengths(pieces))
      parts <- unlist(pieces, use.names = FALSE)
    } else {
      parts <- paras
    }
    parts <- stringr::str_squish(parts)
    keep <- !is.na(parts) & nzchar(parts)
    if (!any(keep)) stop("No readable text units found. Scanned PDFs require OCR before import.")
    data.frame(doc_id = as.character(seq_len(sum(keep))), source_file = original_name,
               paragraph_id = as.character(paragraph_id[keep]), text = parts[keep], stringsAsFactors = FALSE)
  }

  # UTF-8 + Unicode NFC normalisation, so visually identical Hebrew strings
  # with different codepoint compositions are treated as the same token.
  safe_utf <- function(x) if(is.character(x)) stringi::stri_trans_nfc(stringi::stri_enc_toutf8(x)) else x

  clean_text_deep <- function(text_vector) {
    cleaned <- stringr::str_replace_all(text_vector, "\\s+", " ")
    cleaned <- stringr::str_remove_all(cleaned, "[\\p{C}]")
    cleaned <- stringr::str_trim(cleaned)
    return(cleaned)
  }

  # One normalization and tokenization pipeline for every analysis mode.
  normalize_mappings <- function(mp, lowercase = TRUE) {
    if (!all(c("Original", "Replacement") %in% names(mp))) stop("Mappings need Original and Replacement columns.")
    mp <- data.frame(Original = safe_utf(as.character(mp$Original)), Replacement = safe_utf(as.character(mp$Replacement)))
    mp$Original <- stringr::str_squish(mp$Original)
    # Legacy exports wrote missing replacements as the literal string "NA".
    # In a mapping table this denotes deletion, never an analytical term.
    mp$Replacement[is.na(mp$Replacement) | mp$Replacement == "NA"] <- ""
    mp$Replacement <- stringr::str_replace_all(stringr::str_trim(mp$Replacement), "\\s+", "_")
    if (anyNA(mp$Original) || any(!nzchar(mp$Original))) stop("Mapping originals must be non-empty.")
    # Geresh / gershayim (and their ASCII forms) are part of Hebrew words: צה״ל, ג'ורג'.
    bad <- stringi::stri_detect_regex(mp$Replacement, "[^\\p{L}\\p{M}\\p{N}_\u05F3\u05F4'\"]")
    if (any(bad))
      stop(sprintf("Replacement labels may contain letters, numbers, geresh/gershayim, underscores or spaces only (%d invalid, e.g. '%s').",
                   sum(bad), mp$Replacement[bad][1]))
    if (lowercase) {
      mp$Original <- stringi::stri_trans_tolower(mp$Original)
      mp$Replacement <- stringi::stri_trans_tolower(mp$Replacement)
    }
    mp <- unique(mp)
    if (anyDuplicated(mp$Original)) stop("Conflicting replacements for the same normalized original.")
    mp
  }

  make_tokens_processed <- function(text_vec, current_merge_table, current_stopwords_list,
                                    current_drop_hash, current_use_iso, current_compounds = character(),
                                    lowercase = TRUE, language_config = NULL, sentence_padding = 0) {
    cfg <- if (is.null(language_config)) sna_language_config(list(lowercase=lowercase,
      use_builtin=isTRUE(current_use_iso),remove_hashtags=isTRUE(current_drop_hash),remove_mentions=isTRUE(current_drop_hash))) else sna_language_config(language_config)
    if (sentence_padding > 0) {
      pieces <- stringi::stri_split_boundaries(as.character(text_vec),type="sentence")
      pieces <- lapply(pieces,function(x) { x[is.na(x)]<-""; if(!length(x)) "" else x })
      flat <- make_tokens_processed(unlist(pieces,use.names=FALSE),current_merge_table,current_stopwords_list,
        current_drop_hash,current_use_iso,current_compounds,lowercase,cfg,0)
      groups <- split(seq_along(flat),rep(seq_along(pieces),lengths(pieces)))
      # Convert once: as.list() inside the loop rebuilt the whole corpus for
      # every sentence (quadratic in the number of sentences).
      flat_list <- as.list(flat); pad <- rep("", sentence_padding)
      vals <- lapply(groups,function(idx) unlist(lapply(idx,function(i)c(flat_list[[i]],pad)),use.names=FALSE))
      sentinel <- "SNAPADDINGPLACEHOLDER7B61"
      if(any(vapply(vals,function(x)sentinel %in% x,logical(1)))) stop("Reserved padding token in corpus.")
      vals <- lapply(vals,function(x){x[x==""]<-sentinel;x})
      names(vals) <- if(inherits(text_vec,"corpus"))quanteda::docnames(text_vec) else paste0("text",seq_along(vals))
      out <- quanteda::tokens_remove(quanteda::as.tokens(vals),sentinel,valuetype="fixed",padding=TRUE)
      if(inherits(text_vec,"corpus")) quanteda::docvars(out) <- quanteda::docvars(text_vec)
      return(out)
    }
    tok <- sna_tokenize_language(text_vec,cfg,sentence_marker=if(isTRUE(cfg$attach_negation)) sna_negation_break else NULL)
    cmp <- sna_normalize_text(current_compounds,cfg)
    if (length(cmp)) tok <- quanteda::tokens_compound(tok,quanteda::phrase(cmp),valuetype="fixed",case_insensitive=FALSE,concatenator="_")
    mp <- current_merge_table
    mp$Replacement[is.na(mp$Replacement) | mp$Replacement == "NA"] <- ""
    mp$Original <- sna_normalize_text(mp$Original,cfg); mp$Replacement <- sna_normalize_text(mp$Replacement,cfg)
    mp <- normalize_mappings(mp,cfg$lowercase)
    # Longer phrases first so overlapping shorter rules cannot emit a second
    # replacement for the same span; equal lengths keep dictionary order. Rules
    # are sequential (a later rule can match an earlier rule's output) and
    # deletions keep padding. sna_apply_mappings (R/network.R) preserves these
    # semantics while applying all single-word rules in one vectorized pass.
    if (nrow(mp)) {
      phrase_length <- lengths(strsplit(mp$Original, " ", fixed = TRUE))
      mp <- mp[order(-phrase_length, seq_len(nrow(mp))), , drop = FALSE]
      tok <- sna_apply_mappings(tok, mp)
    }
    # Rules for tokens that exist only later in the pipeline: a compound made
    # in the second pass below, or a negation phrase (לא_ברור). They are
    # single tokens containing the concatenator.
    late <- mp[grepl("_", mp$Original, fixed = TRUE) & !grepl(" ", mp$Original, fixed = TRUE), , drop = FALSE]
    # Second compounding pass. Collocations are detected on the processed
    # tokens, i.e. AFTER the mappings; a phrase such as "ראש ממשלה" often
    # exists only once "הממשלה" has been merged into "ממשלה". Without this
    # pass such an expression was compounded only where the raw text happened
    # to contain the merged form.
    if (length(cmp) && nrow(mp)) {
      tok <- quanteda::tokens_compound(tok,quanteda::phrase(cmp),valuetype="fixed",case_insensitive=FALSE,concatenator="_")
      if (nrow(late)) tok <- sna_apply_mappings(tok, late)
    }
    tok <- sna_remove_social_tokens(tok,cfg)
    effective <- sna_effective_stopwords(current_stopwords_list,cfg)
    sw <- effective$words
    before <- if (cfg$attach_negation && cfg$complex_negation) tok
    tok <- sna_filter_stopwords(tok, sw, effective$exceptions)
    if(isTRUE(cfg$attach_negation)) {
      tok <- sna_attach_negation(tok, sna_normalize_text(sna_negation_terms(cfg$language), cfg), before_stopwords = before)
      # Negation phrases are created here, after the mappings and stopwords
      # ran; apply the rules that name them, so "add to stopwords" and
      # "merge" work on a term such as לא_ברור as on any other term.
      if (nrow(late)) tok <- sna_apply_mappings(tok, late)
      sw_late <- sw[grepl("_", sw, fixed = TRUE)]
      tok <- sna_filter_stopwords(tok, sw_late, effective$exceptions)
    }
    tok
  }

  dfm_from_tokens <- function(tok) {
    d <- quanteda::dfm(tok, tolower = FALSE)
    d[, quanteda::featnames(d) != "", drop = FALSE]
  }

  make_dfm_processed <- function(text_vec, current_merge_table, current_stopwords_list,
                                  current_drop_hash, current_use_iso, current_compounds = character(), lowercase = TRUE, language_config=NULL, sentence_padding=0) {
    dfm_from_tokens(make_tokens_processed(text_vec, current_merge_table, current_stopwords_list,
                                          current_drop_hash, current_use_iso, current_compounds, lowercase, language_config, sentence_padding))
  }

  clean_rows <- function(df, dedup = FALSE, dedup_column = NULL, mode = "exact", remove_rt = FALSE, rt_column = NULL,
                         cap_column = NULL, cap_n = 0, cap_seed = 1) {
    reasons <- rep("", nrow(df))
    if (isTRUE(remove_rt)) {
      if (is.null(rt_column) || !rt_column %in% names(df)) stop("Select a valid retweet column.")
      x <- as.character(df[[rt_column]])
      reasons[!is.na(x) & stringr::str_starts(x, "RT @")] <- "retweet: RT @ prefix"
    }
    if (isTRUE(dedup)) {
      if (is.null(dedup_column) || !dedup_column %in% names(df)) stop("Select a valid duplicate key column.")
      if (!mode %in% c("exact", "normalized")) stop("Unknown duplicate-matching mode.")
      idx <- which(reasons == "")
      key <- as.character(df[[dedup_column]][idx])
      if (mode == "normalized") key <- stringr::str_squish(safe_utf(key))
      duplicate <- duplicated(key) & !is.na(key) & nzchar(key)
      reasons[idx[duplicate]] <- paste("duplicate:", dedup_column, mode)
    }
    if (!is.null(cap_column) && nzchar(cap_column) && is.finite(cap_n) && cap_n >= 1) {
      if (!cap_column %in% names(df)) stop("Select a valid source / author column for the document cap.")
      idx <- which(reasons == "")
      keep <- sna_author_cap(df[[cap_column]][idx], cap_n, cap_seed)
      reasons[idx[!keep]] <- sprintf("author cap: random %d per %s (seed %s)", as.integer(cap_n), cap_column, cap_seed)
    }
    removed <- df[reasons != "", , drop = FALSE]
    removed$.sna_exclusion_reason <- reasons[reasons != ""]
    list(data = df[reasons == "", , drop = FALSE], removed = removed, input_rows = nrow(df))
  }

  association_pmi <- function(joint, marginal_i, marginal_j) {
    # Only observed pairs reach this function; no pseudocount is needed.
    value <- log2(joint) - log2(marginal_i) - log2(marginal_j)
    value[abs(value) < 1e-12] <- 0
    value
  }
  normalized_pmi <- function(pmi, joint) {
    value <- pmi / -log2(joint)
    # Convention for two features present in every document (0/0).
    value[joint == 1] <- 1
    pmax(-1, pmin(1, value))
  }

  # Calculate edge weights for co-occurrence networks
  compute_edge_table <- function(dfm_in, method = c("count","pmi","ppmi","npmi","dice","jaccard","cosine")) {
    method <- match.arg(method)
    dfm_bin <- quanteda::dfm_weight(dfm_in, scheme = "boolean")
    terms   <- quanteda::featnames(dfm_bin)
    M  <- methods::as(dfm_bin, "dgCMatrix")
    # Probability space = documents with at least one retained term. Documents
    # emptied by stopwords/trimming carry no co-occurrence information; counting
    # them would add log2(N / N_active) to every PMI and could turn negative
    # associations positive (so they would pass the PPMI/positive filter).
    N  <- sum(Matrix::rowSums(M) > 0)
    A  <- Matrix::t(M) %*% M
    Matrix::diag(A) <- 0L
    f  <- Matrix::colSums(M)
    coo <- Matrix::summary(A)

    if (nrow(coo) == 0) return(data.frame(From=character(), To=character(), Weight=numeric()))

    coo <- coo[coo$i < coo$j & coo$x > 0, , drop = FALSE]
    if (nrow(coo) == 0) return(data.frame(From=character(), To=character(), Weight=numeric()))

    n11 <- as.numeric(coo$x)
    n1  <- as.numeric(f[coo$i])
    n2  <- as.numeric(f[coo$j])

    p11 <- n11 / N
    p1  <- n1  / N
    p2  <- n2  / N
    pmi <- association_pmi(p11, p1, p2)

    hg <- sna_hypergeom_pvalues(n11, n1, n2, N, length(terms))
    w <- switch(
      method,
      "count"   = n11,
      "pmi"     = pmi,
      "ppmi"    = pmax(0, pmi),
      "npmi"    = normalized_pmi(pmi, p11),
      "dice"    = (2 * n11) / (n1 + n2),
      "jaccard" = n11 / (n1 + n2 - n11),
      "cosine"  = n11 / sqrt(n1 * n2)
    )

    out <- data.frame(From = terms[coo$i], To = terms[coo$j], Weight = as.numeric(w),
                      p_hyper = hg$p, q_hyper = hg$q, n_cooc = n11, stringsAsFactors = FALSE)
    attr(out, "n_docs_active") <- N
    out
  }

  compute_log_odds <- function(...) sna_compute_log_odds(...)
  compute_log_odds_with_ci <- function(...) sna_compute_log_odds_with_ci(...)
  compute_network_statistics <- function(observed_graph,n_simulations=1000,report_progress=NULL,seed=42,
    n_louvain_obs=3,n_louvain_null=3,algorithm="Louvain",resolution=1,mixing=20) {
    if(n_louvain_obs!=n_louvain_null) stop("Observed and null modularity must use the same number of algorithm runs.")
    sna_null_compare(observed_graph,function(i) igraph::rewire(observed_graph,
      igraph::keeping_degseq(niter=max(1,igraph::ecount(observed_graph)*mixing))),
      B=n_simulations,seed=seed,algorithm=algorithm,repeats=n_louvain_obs,resolution=resolution,report_progress=report_progress)
  }


  # Disparity-filter backbone: see sna_disparity_filter (R/network.R).
  disparity_filter <- function(ed, alpha = 0.05) sna_disparity_filter(ed, alpha)

  # Node-level Jaccard agreement with a reference partition across repeated runs
  # (cf. Lancichinetti & Fortunato, 2012). For each rerun of the chosen
  # algorithm, a node's agreement is the share of its final-partition community
  # peers that still share a community with it in that run. Stability = mean
  # agreement across runs: 1 = always clusters with the same peers; low values
  # = the node drifts between communities and its assignment should not be
  # over-interpreted.
  compute_node_stability <- function(g, final_membership, algorithm, R = 100, comm_weights = NULL, resolution=1) {
    n <- igraph::vcount(g)
    if (n == 0) return(numeric(0))
    # comm_weights: NULL = weighted (use attribute), NA = unweighted. Weight
    # handling is done via a stripped copy - see the note in networkData.
    g_run <- if (is.null(comm_weights) || !("weight" %in% igraph::edge_attr_names(g))) g else igraph::delete_edge_attr(g, "weight")
    run_algo <- function() {
      switch(algorithm,
             "Louvain"    = igraph::membership(igraph::cluster_louvain(g_run,resolution=resolution)),
             "Leiden"     = igraph::membership(igraph::cluster_leiden(g_run, objective_function = "modularity", resolution=resolution, n_iterations = -1)),
             "Walktrap"   = igraph::membership(igraph::cluster_walktrap(g_run)),
             "Fastgreedy" = igraph::membership(igraph::cluster_fast_greedy(g_run)),
             "Infomap"    = igraph::membership(igraph::cluster_infomap(g_run)),
             igraph::membership(igraph::cluster_louvain(g_run,resolution=resolution)))
    }
    fm <- as.integer(final_membership)
    size_final <- tabulate(fm)
    agree <- matrix(NA_real_, nrow = R, ncol = n)
    for (r in seq_len(R)) {
      m <- run_algo()
      rm_ <- as.integer(m)
      # Node-level JACCARD stability: |final-community(i) ∩ run-community(i)| /
      # |union|. Unlike the previous "share of peers kept" measure this
      # penalises merging: collapsing the network into one community no longer
      # scores 1 (cf. cluster-wise Jaccard stability, Hennig 2007).
      ct <- table(factor(fm, levels = seq_len(max(fm))), factor(rm_, levels = seq_len(max(rm_))))
      size_run <- tabulate(rm_)
      inter <- ct[cbind(fm, rm_)]
      agree[r, ] <- inter / (size_final[fm] + size_run[rm_] - inter)
    }
    colMeans(agree)
  }

  # Unified builder for the static network plot. Used by the in-app plot AND
  # both image exports (PNG/PDF), so styling/colouring logic lives in exactly
  # one place - the previous triplication is what allowed the export bugs.
  # Keep community IDs and colours aligned across the static, interactive
  # and KWIC views even when igraph enumerates communities out of size order.
  community_style <- function(comm) {
    sizes <- sort(table(as.integer(comm)), decreasing = TRUE)
    major <- sort(as.integer(names(head(sizes, 8))))
    keys <- c(as.character(major), if (length(sizes) > 8) "other")
    colours <- c("#00857c","#6255bd","#d77725","#2877ba","#c84e7e","#679638","#906046","#7e679e")
    palette <- stats::setNames(c(colours[seq_along(major)], if (length(sizes) > 8) "#909da9"), keys)
    group <- factor(ifelse(comm %in% major, as.character(comm), "other"), levels = keys)
    list(group = group, palette = palette, colours = unname(palette[as.character(group)]))
  }

  build_static_network_plot <- function(g, layout_df, style = c("app", "export"),
                                        metric_col, legend_title,
                                        node_alpha, node_size_mult, edge_alpha, edge_thickness,
                                        show_labels, label_threshold, label_size,
                                        color_mode = "community", uniform_color = "#4C72B0",
                                        logodds_scores = NULL,
                                        show_size_legend = TRUE, show_color_legend = TRUE,
                                        mark_unstable = FALSE,
                                        publication_labels = data.frame(Original=character(),Label=character()),
                                        label_mode = "threshold", label_top_n = 40,
                                        edge_legend = "Co-occurrence", rtl_flip = TRUE, show_hulls = TRUE, vector_labels = FALSE) {
    style <- match.arg(style)
    label_fun <- if (isTRUE(rtl_flip)) fix_rtl else identity
    scheme <- community_style(igraph::V(g)$community)
    igraph::V(g)$community_display <- scheme$group
    colour_palette <- fill_palette <- scheme$palette

    if (color_mode == "logodds" && !is.null(logodds_scores)) {
      igraph::V(g)$score_val <- unname(logodds_scores[igraph::V(g)$name])
    }

    hull_alpha  <- if (style == "app") 0.15 else 0.10
    hull_expand <- if (style == "app") 2 else 3
    edge_col    <- if (style == "app") "#879cac" else "grey75"
    edge_range  <- if (style == "app") c(0.2, 2) else c(0.4, 2)
    size_range  <- if (style == "app") c(3, 10) else c(4, 12)

    p <- ggraph::ggraph(g, layout = "manual", x = layout_df$x, y = layout_df$y)

    if (!isTRUE(show_hulls)) {
      # no hulls
    } else if (color_mode == "uniform") {
      p <- p + ggforce::geom_mark_hull(aes(x = x, y = y, group = as.factor(community)),
                                       fill = "grey75", concavity = 4,
                                       expand = unit(hull_expand, "mm"), colour = NA, alpha = hull_alpha, show.legend = FALSE)
    } else {
      p <- p + ggforce::geom_mark_hull(aes(x = x, y = y, group = as.factor(community), fill = community_display),
                                       concavity = 4, expand = unit(hull_expand, "mm"),
                                       colour = NA, alpha = hull_alpha, show.legend = FALSE)
    }

    if (isTRUE(mark_unstable) && !is.null(igraph::E(g)$unstable)) {
      # Edges whose bootstrap inclusion frequency is below the cutoff are dashed
      p <- p + geom_edge_link0(aes(edge_width = weight, edge_linetype = ifelse(unstable, "unstable", "stable")),
                              colour = edge_col, edge_alpha = edge_alpha) +
        scale_edge_linetype_manual(values = c(stable = "solid", unstable = "dashed"),
                                   labels = c(stable = "stable", unstable = "low inclusion across subsamples"),
                                   name = "Edge stability",
                                   guide = if (style == "export" && show_size_legend) "legend" else "none")
    } else {
      p <- p + geom_edge_link0(aes(edge_width = weight), colour = edge_col, edge_alpha = edge_alpha)
    }
    p <- p + scale_edge_width(range = edge_range * edge_thickness, name = edge_legend,
                              guide = "none")

    if (color_mode == "community") {
      if (style == "export") {
        p <- p + geom_node_point(aes(size = .data[[metric_col]], color = community_display),
                                 alpha = node_alpha, stroke = 0.5, shape = 21, fill = "white")
      } else {
        p <- p + geom_node_point(aes(size = .data[[metric_col]], color = community_display),
                                 alpha = node_alpha)
      }
      p <- p + scale_colour_manual(values = colour_palette, name = "Community",
                                   guide = if (show_color_legend) "legend" else "none")
    } else if (color_mode == "logodds") {
      p <- p + geom_node_point(aes(size = .data[[metric_col]], color = score_val), alpha = node_alpha) +
        scale_colour_gradient2(low = "#d95f5f", mid = "grey85", high = "#1f9ebc", midpoint = 0,
                               na.value = "grey55", name = "Log-odds (z)",
                               guide = if (show_color_legend) "colourbar" else "none")
    } else {
      p <- p + geom_node_point(aes(size = .data[[metric_col]]), colour = uniform_color, alpha = node_alpha)
    }

    if (color_mode != "uniform") p <- p + scale_fill_manual(values = fill_palette, guide = "none")

    if (isTRUE(show_labels)) {
      node_attrs <- igraph::as_data_frame(g, what = "vertices")
      all_node_data <- dplyr::left_join(layout_df, node_attrs, by = "name")
      all_node_data$publication_label <- sna_publication_labels(all_node_data$name,publication_labels)
      # Threshold applies to the SAME metric used for node size, so the
      # control matches what the user sees on screen.
      keep_label <- sna_label_selection(all_node_data[[metric_col]], label_mode, label_top_n, label_threshold)
      labels_to_plot <- all_node_data[keep_label, , drop = FALSE]
      if (nrow(labels_to_plot) > 0) {
        label_map <- aes(x = x, y = y, label = label_fun(publication_label))
        # A halo uses 16 white copies of the text. In editable vector files
        # use one label on a white background so moving it leaves no copies.
        if (vector_labels) {
          p <- p + geom_node_label(data = labels_to_plot, mapping = label_map,
            repel = TRUE, max.overlaps = 25, colour = "black", fontface = "bold",
            family = hebrew_font, fill = "white", label.size = 0,
            label.padding = grid::unit(0.09, "lines"), size = label_size)
        } else {
          p <- p + geom_node_text(data = labels_to_plot, mapping = label_map,
            repel = TRUE, max.overlaps = 25, colour = "black", fontface = "bold",
            family = hebrew_font, bg.color = "white", bg.r = 0.15, size = label_size)
        }
      }
    }

    p <- p + scale_size_continuous(range = size_range * node_size_mult, name = legend_title,
                                   guide = if (show_size_legend) "legend" else "none") +
      theme_void()

    if (style == "app") {
      p + theme(legend.position = "none", plot.margin = margin(12, 16, 12, 16),
                text = element_text(family = hebrew_font))
    } else {
      p + labs(title = NULL, subtitle = NULL, caption = NULL, x = NULL, y = NULL) +
        theme(legend.position = "bottom", legend.box = "horizontal",
              legend.title = element_text(face = "bold", size = 10),
              legend.text = element_text(size = 9),
              text = element_text(family = hebrew_font))
    }
  }

  # Community detection on a graph whose weight attribute has already been
  # validated (present = weighted, removed = unweighted). Shared by the main
  # build and the threshold-sensitivity analysis so both use identical logic.
  run_community <- function(g, algorithm, resolution=1) sna_run_community(g, algorithm, resolution)

  # Map the UI's node-size choice to the vertex attribute / legend title
  size_metric <- function() {
    switch(if (isTruthy(input$nodeSizeMetric)) input$nodeSizeMetric else "degree",
           "betweenness" = list(col = "Betweenness", title = "Betweenness"),
           "strength"    = list(col = "Strength",    title = "Strength"),
           "eigen"       = list(col = "Eigenvector", title = "Eigenvector"),
           "pagerank"    = list(col = "PageRank",    title = "PageRank"),
           list(col = "degree", title = "Degree"))
  }

  # Resolve the node-colour mode chosen in the UI. Falls back to community
  # colouring (with a notification) if log-odds colouring is requested before a
  # log-odds comparison has been calculated in the Word Scores tab.
  resolve_node_color <- function() {
    mode <- if (isTruthy(input$nodeColorMode)) input$nodeColorMode else "community"
    scores <- NULL
    if (mode == "logodds") {
      wt <- tryCatch(weightedTerms(), error = function(e) NULL)
      if (is.null(wt) || !all(c("term", "score", "logratio") %in% names(wt))) {
        showNotification("Log-odds colouring requires a calculated Log-odds comparison in the Word Scores tab. Falling back to community colours.", type = "warning", duration = 6)
        mode <- "community"
      } else if (!identical(attr(wt, "processing_key"), networkData()$snapshot$processing_key)) {
        showNotification("Word scores and network belong to different processing snapshots. Rebuild/recalculate before overlaying them.", type = "warning")
        mode <- "community"
      } else {
        scores <- stats::setNames(wt$score, wt$term)
      }
    }
    uniform <- if (isTruthy(input$uniformColor) && grepl("^#[0-9A-Fa-f]{6}$", input$uniformColor)) input$uniformColor else "#4C72B0"
    list(mode = mode, scores = scores, uniform = uniform)
  }

  # Annotate edges with bootstrap (in)stability when the option is on and the
  # bootstrap results belong to the currently displayed network.
  annotate_unstable <- function(g) {
    if (!isTRUE(input$showUnstableEdges)) return(list(g = g, mark = FALSE))
    r <- tryCatch(netBootResults(), error = function(e) NULL)
    if (is.null(r) || !identical(r$run_id, networkData()$run_id)) {
      showNotification("To mark edges with low inclusion rates, run Network stability under Validation for this network.", type = "warning", duration = 6)
      return(list(g = g, mark = FALSE))
    }
    ge <- igraph::as_data_frame(g, what = "edges")
    key_g <- paste(pmin(ge$from, ge$to), pmax(ge$from, ge$to), sep = "‖")
    key_r <- paste(pmin(r$edges$from, r$edges$to), pmax(r$edges$from, r$edges$to), sep = "‖")
    inc <- r$edges$inclusion[match(key_g, key_r)]
    if (length(key_g) != length(key_r) || anyNA(inc)) {
      showNotification("These results refer to a different network. Run Network stability again for the current network.", type = "warning", duration = 6)
      return(list(g = g, mark = FALSE))
    }
    cutoff <- if (is.numeric(input$unstableCutoff) && length(input$unstableCutoff) == 1) input$unstableCutoff else 0.5
    igraph::E(g)$unstable <- inc < cutoff
    list(g = g, mark = TRUE)
  }
