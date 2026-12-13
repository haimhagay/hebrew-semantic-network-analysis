# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- Network comparison between two subsets --------------------------------
  # ===========================================================================
  observe({
    nd <- networkData(); req(nd)
    cols <- setdiff(names(nd$snapshot$data), ".sna_source_row")
    updateSelectInput(session, "cmpColumn", choices = cols, selected = retained_choice("cmpColumn", cols, if ("category" %in% cols) "category" else cols[1]))
    dates <- cols[grepl("date|time|created|תאריך", cols, ignore.case = TRUE)]
    updateSelectInput(session, "cmpDateColumn", choices = cols, selected = retained_choice("cmpDateColumn", cols, if (length(dates)) dates[1] else cols[1]))
    # Isolated: a later change of the author column is handled by its own
    # observer (R/server/data.R), which fills these selectors while empty.
    au <- isolate(input$authorColumn); a <- if (isTruthy(au) && au %in% cols) au else ""
    updateSelectInput(session, "cmpUnitCol", choices = c("None: permute documents" = "", cols), selected = retained_choice("cmpUnitCol", c("", cols), a, empty_is_unset = take_default("cmpUnitCol")))
  })
  observe({
    nd <- networkData(); req(nd, isTruthy(input$cmpColumn), input$cmpColumn %in% names(nd$snapshot$data))
    v <- sort(unique(stats::na.omit(as.character(nd$snapshot$data[[input$cmpColumn]]))))
    updateSelectizeInput(session, "cmpLevelsA", choices = v, selected = intersect(isolate(input$cmpLevelsA), v), server = TRUE)
    updateSelectizeInput(session, "cmpLevelsB", choices = v, selected = intersect(isolate(input$cmpLevelsB), v), server = TRUE)
  })

  comparison_inputs <- function() {
    ids <- c("cmpMode","cmpUnitCol","cmpMinUnits","cmpStatistic","cmpPermutations","cmpTopK","cmpReferenceEdges",
      if (identical(input$cmpMode, "dates")) c("cmpDateColumn","cmpTimezone","cmpSourceTZ","cmpDateFormat",
        "cmpAStart","cmpAEnd","cmpBStart","cmpBEnd") else c("cmpColumn","cmpLevelsA","cmpLevelsB"))
    lapply(stats::setNames(ids, ids), function(id) input[[id]])
  }

  compare_groups <- function(nd) {
    df <- nd$snapshot$data
    if (identical(input$cmpMode, "dates")) {
      req(isTruthy(input$cmpDateColumn), input$cmpDateColumn %in% names(df))
      tz <- if (isTruthy(input$cmpTimezone)) input$cmpTimezone else "Asia/Jerusalem"
      src <- if (isTruthy(input$cmpSourceTZ)) input$cmpSourceTZ else "UTC"
      parsed <- sna_local_days(df[[input$cmpDateColumn]], if (isTruthy(input$cmpDateFormat)) input$cmpDateFormat else "iso", src, tz)
      day <- parsed$day
      rng <- function(a, b) {
        d <- suppressWarnings(as.Date(c(a, b)))
        if (anyNA(d) || d[2] < d[1]) stop("Use YYYY-MM-DD dates with the last day on or after the first.")
        d
      }
      ra <- rng(input$cmpAStart, input$cmpAEnd); rb <- rng(input$cmpBStart, input$cmpBEnd)
      if (ra[1] <= rb[2] && rb[1] <= ra[2]) stop("The two date ranges overlap.")
      g <- ifelse(!is.na(day) & day >= ra[1] & day <= ra[2], "A", ifelse(!is.na(day) & day >= rb[1] & day <= rb[2], "B", NA))
      labels <- c(sprintf("%s to %s", ra[1], ra[2]), sprintf("%s to %s", rb[1], rb[2]))
      attr(g, "invalid_dates") <- sum(!parsed$valid); attr(g, "source_tz") <- src
    } else {
      req(isTruthy(input$cmpColumn), input$cmpColumn %in% names(df))
      A <- input$cmpLevelsA; Bv <- input$cmpLevelsB
      if (!length(A) || !length(Bv)) stop("Choose at least one value for each subset.")
      if (length(intersect(A, Bv))) stop("A value cannot belong to both subsets.")
      x <- as.character(df[[input$cmpColumn]])
      g <- ifelse(x %in% A, "A", ifelse(x %in% Bv, "B", NA))
      labels <- c(paste(A, collapse = " + "), paste(Bv, collapse = " + "))
    }
    attr(g, "labels") <- labels
    g
  }

  compareComputed <- eventReactive(input$runCompare, {
    nd <- networkData(); req(nd, nd$graph); s <- nd$settings
    shiny::validate(need(identical(s$window_mode, "doc"), "Network comparison uses document co-occurrence. Rebuild the network with 'Same document/tweet'."))
    g <- tryCatch(compare_groups(nd), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    req(g)
    shiny::validate(need(!isTruthy(input$cmpUnitCol) || input$cmpUnitCol %in% names(nd$snapshot$data),
                         "Choose a unit column in the saved network or explicitly select documents."))
    units <- if (isTruthy(input$cmpUnitCol)) as.character(nd$snapshot$data[[input$cmpUnitCol]]) else NULL
    # Same vocabulary and probability space as the network build: every term
    # that passed the frequency filters (not only the nodes that survived the
    # edge / degree / component filters).
    vocab <- quanteda::dfm_trim(nd$snapshot$dfm, min_termfreq = s$min_term_freq,
                                min_docfreq = if (is.null(s$min_term_docs)) 1 else s$min_term_docs)
    X <- methods::as(quanteda::dfm_weight(vocab, "boolean"), "dgCMatrix")
    res <- tryCatch(withProgress(message = "Comparing networks...", value = 0,
      sna_network_compare(X, as.character(g), units,
        min_docs = if (is.null(s$min_edge_docs)) 1 else s$min_edge_docs,
        min_units = max(1, round(num_or(input$cmpMinUnits, 5))),
        statistic = if (isTruthy(input$cmpStatistic)) input$cmpStatistic else "npmi",
        B = max(99, round(num_or(input$cmpPermutations, 4999))), seed = s$seed, top_k = max(10, round(num_or(input$cmpTopK, 200))),
        pairs_keep = if (!identical(input$cmpReferenceEdges, FALSE)) nd$edges[, c("from", "to")] else NULL,
        report_progress = function(step, detail = NULL) incProgress(step, detail = detail))),
      error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 12); NULL })
    req(res)
    if (is.null(units)) {
      rows <- which(g %in% c("A", "B") & Matrix::rowSums(X) > 0)
      msg <- sna_repeated_source_warning(nd$snapshot$data, s$author_column, input$cmpUnitCol,
                                         rows, "Author / source column")
      res$info$warnings <- c(res$info$warnings, msg)
    }
    res$info$inputs <- comparison_inputs()
    res$labels <- attr(g, "labels"); res$run_id <- nd$run_id
    res$info$unit_column <- if (is.null(units)) "documents" else input$cmpUnitCol
    res$info$subsets <- if (identical(input$cmpMode, "dates")) sprintf("dates in %s from '%s' (format %s; timestamps without an offset read as %s)",
        input$cmpTimezone, input$cmpDateColumn, if (isTruthy(input$cmpDateFormat)) input$cmpDateFormat else "iso", attr(g, "source_tz"))
      else paste("values of", input$cmpColumn)
    res$info$invalid_dates <- attr(g, "invalid_dates")
    res
  })
  compareResults <- reactive({
    r <- restore_or_compute("comparison", "runCompare", compareComputed); nd <- networkData(); req(r, nd)
    shiny::validate(need(identical(r$run_id, nd$run_id), "Network rebuilt. Run the comparison again."))
    if (is.na(r$info$units_A)) names(r$edges)[names(r$edges) == "authors"] <- "documents"
    # Older projects cannot establish whether all permutation correlations existed.
    if (is.null(r$global$undefined_correlations)) {
      r$global$p_correlation <- NA_real_
      r$info$warnings <- unique(c(r$info$warnings,
        "This saved comparison predates correlation checks. Rerun it to verify the correlation p-value."))
    }
    r
  })
  output$cmpSummary <- renderPrint({
    r <- compareResults(); i <- r$info; gl <- r$global
    if (is.null(i$inputs)) cat("Some settings are missing from the saved comparison. Run it again to record the current settings.\n")
    else if (!identical(i$inputs, comparison_inputs()))
      cat("WARNING: Controls changed. These results use the saved settings. Run the comparison again to apply your changes.\n")
    cat(sprintf("A = %s  |  B = %s\n", r$labels[1], r$labels[2]))
    cat(sprintf("Subsets: %s. Documents with network vocabulary: A %d, B %d%s.\n", i$subsets, as.integer(i$docs_A), as.integer(i$docs_B),
                if (!is.na(i$units_A)) sprintf("; authors: A %d, B %d", i$units_A, i$units_B) else ""))
    if (isTRUE(i$invalid_dates > 0)) cat(sprintf("%d rows had missing/invalid dates and are in neither subset.\n", i$invalid_dates))
    cat(sprintf("Design: %s (unit: %s). %d permutations, seed %s.\n", i$design, i$unit_column, i$B, i$seed))
    if (!is.null(i$batch_size)) cat(sprintf("Up to %d permutations per batch (adaptive to network size).\n", i$batch_size))
    for (w in i$warnings) cat(strwrap(paste("WARNING:", w), 84), sep = "\n")
    cat(sprintf("Tested: %d pairs (%s; >= %d documents and >= %d %s pooled), %d words. Edge strength: %s.\n",
                i$tested_pairs, i$pairs, i$min_docs, i$min_units, if (is.na(i$units_A)) "documents" else "authors", i$tested_terms, i$statistic))
    cat(strrep("=", 84), "\n")
    if (is.finite(gl$p_correlation)) {
      cat(sprintf("Whole network: correlation of edge strengths between A and B, r = %.3f, permutation p = %.4f. A small p indicates lower agreement than expected under the permutation scheme.\n", gl$correlation, gl$p_correlation))
    } else {
      observed <- if (is.finite(gl$correlation)) sprintf("%.3f", gl$correlation) else "undefined"
      cat(sprintf("Whole network: correlation of edge strengths A vs B r = %s, permutation p unavailable.\n", observed))
    }
    cat(sprintf("Top-%d edges: overlap (Jaccard) = %.3f, permutation p = %.4f.\n", gl$top_k, gl$top_k_jaccard, gl$p_top_k))
    cat(sprintf("Terms with a difference in node strength at BH q < .05: %d of %d.\n", sum(r$nodes$q < .05), nrow(r$nodes)))
    cat(sprintf("Pairs with a difference in edge strength at BH q < .05: %d of %d. Monte Carlo p-value step = %.4f.\n", sum(r$edges$q < .05), nrow(r$edges), 1 / (i$B + 1)))
    cat("\nRead the network and node tests first. With many pairs, the edge tests may have limited power.\n")
    cat("Report the size and direction of each difference alongside the adjusted q value.\n")
    cat(if (is.na(i$units_A)) "The permutation treats documents as independent, including those from the same author.\n"
        else "The permutation accounts for repeated authors. Group differences may still reflect who contributed to each group.\n")
  })
  cmp_plot <- function(r, rtl = TRUE) {
    e <- r$edges
    e <- e[is.finite(e$difference) & abs(e$difference) > 1e-12, , drop = FALSE]
    shiny::validate(need(nrow(e) > 0, "No differences to display. All tested edge strengths are equal."))
    sel <- e[is.finite(e$q) & e$q < num_or(input$cmpPlotQ, .1), , drop = FALSE]
    exploratory <- !nrow(sel)
    if (exploratory) sel <- head(e[order(-abs(e$difference)), , drop = FALSE], 40)
    sel$direction <- factor(ifelse(sel$difference > 0, paste("Stronger in A:", r$labels[1]), paste("Stronger in B:", r$labels[2])),
                            levels = c(paste("Stronger in A:", r$labels[1]), paste("Stronger in B:", r$labels[2])))
    sel$size <- abs(sel$difference)
    g <- igraph::graph_from_data_frame(sel[, c("from", "to", "direction", "size")], directed = FALSE)
    lab <- publicationTerms(igraph::V(g)$name); if (rtl) lab <- fix_rtl(lab)
    igraph::V(g)$label <- lab
    set.seed(1)
    ggraph::ggraph(g, layout = "stress") +
      ggraph::geom_edge_link(aes(edge_colour = direction, edge_width = size), alpha = .75) +
      ggraph::scale_edge_colour_manual(values = stats::setNames(c("#1f77b4", "#d62728"), levels(sel$direction)), name = NULL) +
      ggraph::scale_edge_width(range = c(.4, 2.5), name = "|difference|") +
      ggraph::geom_node_point(size = 2.5, colour = "grey30") +
      ggraph::geom_node_text(aes(label = label), repel = TRUE, max.overlaps = 25, size = 3.6, family = hebrew_font) +
      labs(caption = if (exploratory) sprintf("No edge below q = %.2f: showing %d largest nonzero differences (exploratory).", num_or(input$cmpPlotQ, .1), nrow(sel))
                     else sprintf("Edges with BH q < %.2f (%s permutation).", num_or(input$cmpPlotQ, .1), r$info$design)) +
      theme_void(base_family = hebrew_font) + theme(legend.position = "bottom")
  }
  output$cmpPlot <- renderPlot(cmp_plot(compareResults()), res = 110)
  output$exportCmpPlot <- downloadHandler(filename = function() paste0("network_difference_", Sys.Date(), ".png"),
    content = function(f) { z <- export_size(); ggsave(f, cmp_plot(compareResults()), width = z$w, height = z$h, dpi = z$d, device = quartz_png) })
  output$exportCmpPlotSVG <- downloadHandler(filename = function() paste0("network_difference_", Sys.Date(), ".svg"),
    content = function(f) { z <- export_size(); ggsave(f, cmp_plot(compareResults(), rtl = FALSE), width = z$w, height = z$h, device = svglite::svglite) })
  cmp_table <- function(x, cols) {
    x$Label <- publicationTerms(x[[cols[1]]])
    DT::datatable(x, rownames = FALSE, escape = TRUE, options = list(pageLength = 10, scrollX = TRUE)) |>
      DT::formatRound(columns = intersect(c("A", "B", "difference"), names(x)), digits = 3) |>
      DT::formatSignif(columns = c("p", "q"), digits = 3)
  }
  output$cmpNodes <- renderDT(cmp_table(compareResults()$nodes, "term"), server = TRUE)
  output$cmpEdges <- renderDT({ e <- compareResults()$edges; cmp_table(e, "from") }, server = TRUE)
  cmp_csv <- function(x, r, f) {
    x$label <- publicationTerms(x[[1]])
    names(x)[names(x) == "A"] <- paste0("A: ", r$labels[1]); names(x)[names(x) == "B"] <- paste0("B: ", r$labels[2])
    sna_write_csv(x, f)
  }
  output$exportCmpEdges <- downloadHandler(filename = function() paste0("network_comparison_edges_", Sys.Date(), ".csv"),
    content = function(f) { r <- compareResults(); cmp_csv(r$edges, r, f) })
  output$exportCmpNodes <- downloadHandler(filename = function() paste0("network_comparison_words_", Sys.Date(), ".csv"),
    content = function(f) { r <- compareResults(); cmp_csv(r$nodes, r, f) })

  # ===========================================================================
  # ---- Centrality stability (CS coefficient) and resolution profile ---------
  # ===========================================================================
  observe({
    nd <- networkData(); req(nd)
    cols <- setdiff(names(nd$snapshot$data), ".sna_source_row")
    # Isolated: a later change of the author column is handled by its own
    # observer (R/server/data.R), which fills these selectors while empty.
    au <- isolate(input$authorColumn); a <- if (isTruthy(au) && au %in% cols) au else ""
    updateSelectInput(session, "csUnitCol", choices = c("Rows (documents)" = "", cols), selected = retained_choice("csUnitCol", c("", cols), a, empty_is_unset = take_default("csUnitCol")))
  })
  csComputed <- eventReactive(input$runCS, {
    nd <- networkData(); req(nd, nd$graph); s <- nd$settings
    metrics <- intersect(input$csMetrics, sna_centrality_names); req(length(metrics) > 0)
    n_per <- max(10, round(num_or(input$csPerProp, 30)))
    props <- seq(.1, .7, by = .1)
    df <- nd$snapshot$data; n <- nrow(df)
    shiny::validate(need(!isTruthy(input$csUnitCol) || input$csUnitCol %in% names(df), "Choose a valid unit column or select documents."))
    units <- if (isTruthy(input$csUnitCol)) as.character(df[[input$csUnitCol]]) else as.character(seq_len(n))
    shiny::validate(need(!anyNA(units) && all(nzchar(trimws(units))), "The unit column has missing values."))
    groups <- split(seq_len(n), units); U <- length(groups)
    shiny::validate(need(U >= 10, "At least 10 units are needed for case dropping."))
    transform <- if (is.null(s$distance_transform)) "inverse" else s$distance_transform
    ref_nodes <- igraph::V(nd$graph)$name
    ref <- sna_centralities(nd$graph, transform)
    ref_vals <- lapply(stats::setNames(metrics, metrics), function(m) sna_align_centrality(ref, ref_nodes, m))
    scale <- !identical(input$bootScaleThresholds, FALSE)
    rows <- list()
    withProgress(message = "Centrality stability...", value = 0, {
      had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      if (had) old <- get(".Random.seed", envir = .GlobalEnv)
      on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv), add = TRUE)
      set.seed(s$seed + 2)
      for (p in props) for (r in seq_len(n_per)) {
        keep_u <- sample.int(U, max(2, round((1 - p) * U)))
        idx <- sort(unlist(groups[keep_u], use.names = FALSE))
        sb <- if (scale) scale_subsample_settings(s, length(idx) / n) else s
        if (!is.null(sb$support_ids)) sb$support_ids <- sb$support_ids[idx]
        # A valid empty network is a stability failure. Computation errors invalidate the run.
        g_b <- graph_from_edges(filter_edges(compute_edges(nd$snapshot$dfm[idx, ], nd$snapshot$tokens[idx], sb), sb)$ed0, sb)
        cb <- if (is.null(g_b)) NULL else sna_centralities(g_b, transform)
        for (m in metrics) {
          v <- sna_align_centrality(cb, ref_nodes, m)
          rho <- if (stats::sd(v) == 0) NA_real_ else suppressWarnings(stats::cor(v, ref_vals[[m]], method = "spearman"))
          rows[[length(rows) + 1]] <- data.frame(proportion_dropped = p, subsample = r, measure = m, correlation = rho)
        }
        incProgress(1 / (length(props) * n_per), detail = sprintf("%.0f%% dropped, subsample %d", 100 * p, r))
      }
    })
    out <- do.call(rbind, rows)
    cs <- vapply(metrics, function(m) {
      d <- out[out$measure == m, ]
      sna_cs_coefficient(split(d$correlation, d$proportion_dropped), props)
    }, numeric(1))
    list(samples = out, cs = cs, run_id = nd$run_id, n_per = n_per, units = U,
         unit = if (isTruthy(input$csUnitCol)) input$csUnitCol else "documents", scaled = scale)
  })
  csResults <- reactive({
    r <- restore_or_compute("centrality_stability", "runCS", csComputed); nd <- networkData(); req(r, nd)
    shiny::validate(need(identical(r$run_id, nd$run_id), "Network rebuilt. Run the centrality stability again."))
    r
  })
  output$csSummary <- renderPrint({
    r <- csResults()
    cat(sprintf("Subsampling from %d %s (%d subsamples per proportion, 10%%-70%% dropped)%s.\n", r$units,
                if (r$unit == "documents") "documents" else paste0("units of '", r$unit, "'"), r$n_per,
                if (r$scaled) "; count-based cut-offs scaled to the subsample size" else ""))
    cat(strrep("=", 70), "\n")
    for (m in names(r$cs)) cat(sprintf("%-12s CS(0.7) = %.1f  %s\n", m, r$cs[[m]],
      if (r$cs[[m]] >= .5) "- ranks were relatively stable under subsampling" else if (r$cs[[m]] >= .25) "- interpret ranks with caution" else "- ranks were sensitive to the omitted observations"))
    for (m in names(r$cs)) {
      d <- r$samples[r$samples$measure == m, ]
      counts <- vapply(split(d$correlation, d$proportion_dropped), function(x)
        sprintf("%d/%d", sum(is.finite(x) & x >= .7), length(x)), character(1))
      cat(sprintf("%s successes by share dropped: %s\n", m, paste(paste0(100 * as.numeric(names(counts)), "%=", counts), collapse = ", ")))
    }
    cat("\nCS = largest share of units that can be dropped while the rank correlation with the full\nnetwork stays >= 0.7 in 95% of subsamples (Epskamp, Borsboom & Fried 2018).\n")
  })
  output$csPlot <- renderPlot({
    r <- csResults(); d <- r$samples
    agg <- do.call(rbind, lapply(split(d, list(d$measure, d$proportion_dropped), drop = TRUE), function(x)
      data.frame(measure = x$measure[1], proportion_dropped = x$proportion_dropped[1],
                 mean = mean(x$correlation, na.rm = TRUE),
                 low = stats::quantile(x$correlation, .025, na.rm = TRUE), high = stats::quantile(x$correlation, .975, na.rm = TRUE))))
    ggplot(agg, aes(proportion_dropped, mean, colour = measure, fill = measure)) +
      geom_hline(yintercept = .7, linetype = "dashed", colour = "grey50") +
      geom_ribbon(aes(ymin = low, ymax = high), alpha = .12, colour = NA) + geom_line(linewidth = .8) + geom_point() +
      scale_x_continuous(labels = scales::percent) + coord_cartesian(ylim = c(min(0, agg$low, na.rm = TRUE), 1)) +
      labs(x = "Share of units dropped", y = "Rank correlation with the full network", colour = NULL, fill = NULL) +
      theme_classic(base_family = hebrew_font) + theme(legend.position = "bottom")
  }, res = 100)
  output$exportCS <- downloadHandler(filename = function() paste0("centrality_stability_", Sys.Date(), ".csv"),
    content = function(f) { r <- csResults(); x <- r$samples; x$CS_of_measure <- r$cs[x$measure]
      sna_write_csv(x, f) })

  rpComputed <- eventReactive(input$runResolution, {
    nd <- networkData(); req(nd, nd$graph); s <- nd$settings
    shiny::validate(need(s$community_algorithm %in% c("Louvain", "Leiden"), "The resolution profile applies to Louvain and Leiden. Rebuild with one of them."))
    from <- num_or(input$rpMin, .25); to <- num_or(input$rpMax, 3); by <- num_or(input$rpStep, .25)
    shiny::validate(need(from > 0 && to > from && by > 0 && (to - from) / by <= 100, "Choose 0 < From < To and at most 100 steps."))
    withProgress(message = "Resolution profile...", value = 0, {
      had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      if (had) old <- get(".Random.seed", envir = .GlobalEnv)
      on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv), add = TRUE)
      set.seed(s$seed)
      out <- sna_resolution_profile(nd$graph, s$community_algorithm, seq(from, to, by = by),
                                    restarts = max(2, round(num_or(input$rpRestarts, 10))),
                                    reference = igraph::V(nd$graph)$Community,
                                    report_progress = function(step, detail = NULL) incProgress(step, detail = detail))
    })
    attr(out, "run_id") <- nd$run_id; attr(out, "reference_resolution") <- sna_resolution(s); attr(out, "algorithm") <- s$community_algorithm
    out
  })
  rpResults <- reactive({
    r <- restore_or_compute("resolution_profile", "runResolution", rpComputed); nd <- networkData(); req(r, nd)
    shiny::validate(need(identical(attr(r, "run_id"), nd$run_id), "Network rebuilt. Run the resolution profile again."))
    r
  })
  output$rpPlot <- renderPlot({
    r <- rpResults(); ref <- attr(r, "reference_resolution")
    long <- rbind(data.frame(resolution = r$resolution, value = r$restart_agreement, series = "Agreement among restarts (ARI)"),
                  data.frame(resolution = r$resolution, value = r$ari_reference, series = "Agreement with reported partition (ARI)"),
                  data.frame(resolution = r$resolution, value = r$ari_previous, series = "Agreement with previous value (ARI)"))
    k_scale <- max(r$communities)
    ggplot() +
      geom_col(data = r, aes(resolution, communities / k_scale), fill = "grey85", width = min(diff(r$resolution), 1) * .8) +
      geom_line(data = long, aes(resolution, value, colour = series), linewidth = .8, na.rm = TRUE) +
      geom_point(data = long, aes(resolution, value, colour = series), na.rm = TRUE) +
      geom_vline(xintercept = ref, linetype = "dashed") +
      geom_hline(yintercept = 0, colour = "grey45") +
      scale_y_continuous("Agreement (ARI)", limits = c(min(0, long$value, na.rm = TRUE), 1), sec.axis = sec_axis(~ . * k_scale, name = "Communities (bars)")) +
      labs(x = sprintf("Resolution (%s; dashed = used for the network)", attr(r, "algorithm")), colour = NULL) +
      theme_classic(base_family = hebrew_font) + theme(legend.position = "bottom", legend.direction = "vertical")
  }, res = 100)
  output$rpTable <- renderDT(DT::datatable(rpResults(), rownames = FALSE, options = list(pageLength = 12, dom = "tip")) |>
    DT::formatRound(columns = c("largest_share", "modularity", "restart_agreement", "ari_reference", "ari_previous"), digits = 3), server = FALSE)
  output$exportResolution <- downloadHandler(filename = function() paste0("resolution_profile_", Sys.Date(), ".csv"),
    content = function(f) sna_write_csv(rpResults(), f))
