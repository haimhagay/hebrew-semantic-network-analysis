# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 13. Static Plots Rendering -------------------------------------------
  # ===========================================================================

  edge_legend_name <- function(method) switch(if (is.null(method)) "count" else method,
    count = "Co-occurrence count", pmi = "PMI", ppmi = "PPMI", npmi = "nPMI",
    dice = "Dice", jaccard = "Jaccard", cosine = "Cosine", "Edge weight")

  map_colours <- reactive(resolve_node_color())
  hulls_enabled <- reactive({
    nd <- networkData(); req(nd)
    switch(if (isTruthy(input$hullMode)) input$hullMode else "auto",
           on = TRUE, off = FALSE, nrow(nd$nodes) <= 300 && nd$density <= .07)
  })
  observe({
    if (identical(input$mainTab, "network"))
      session$sendCustomMessage("hullState", list(enabled = hulls_enabled()))
  })
  # One builder for the in-app plot and every image export.
  current_network_plot <- function(style = c("app", "export"), rtl_flip = TRUE, vector_labels = FALSE) {
    style <- match.arg(style)
    nd <- networkData(); req(nd); au <- annotate_unstable(nd$graph); g <- au$g
    final_layout_df <- graphLayout(); req(final_layout_df)
    sm <- size_metric(); col <- map_colours()
    width <- session$clientData$output_networkPlot_width
    narrow <- style == "app" && isTRUE(width < 560)
    top <- num_or(input$labelTopN, 40)
    if (narrow) top <- min(10, top)
    build_static_network_plot(
      g, final_layout_df, style = style,
      metric_col = sm$col, legend_title = sm$title,
      node_alpha = input$nodeAlpha, node_size_mult = input$nodeSize,
      edge_alpha = input$edgeAlpha, edge_thickness = input$edgeThickness,
      show_labels = input$showLabels, label_threshold = num_or(input$labelDisplayThreshold, 0), label_size = if (narrow) min(3.4, input$labelSize) else input$labelSize,
      color_mode = col$mode, uniform_color = col$uniform, logodds_scores = col$scores,
      show_size_legend = if (style == "app") TRUE else isTRUE(input$exportSizeLegend),
      show_color_legend = if (style == "app") TRUE else isTRUE(input$exportColorLegend),
      mark_unstable = au$mark, publication_labels = activeLabels(),
      label_mode = if (isTruthy(input$labelMode)) input$labelMode else "top",
      label_top_n = top,
      edge_legend = edge_legend_name(nd$settings$weight_method), rtl_flip = rtl_flip,
      # Hulls of large, spread-out communities overlap into an unreadable mass.
      show_hulls = hulls_enabled(), vector_labels = vector_labels
    )
  }
  export_size <- function() list(
    w = if (isTruthy(input$exportImgWidth))  input$exportImgWidth  else 12,
    h = if (isTruthy(input$exportImgHeight)) input$exportImgHeight else 10,
    d = if (isTruthy(input$exportImgDpi))    input$exportImgDpi    else 300)

  output$networkPlot <- renderPlot({
    nd <- networkData()
    shiny::validate(need(nd, "No network to display - either click 'Build Network', or lower the edge-weight threshold / minimum node degree (the current filters removed all edges)."))
    current_network_plot("app")
  }, res = 120)

  output$networkSummaryInfo <- renderUI({
    nd <- networkData(); req(nd)
    div(class = "network-summary",
      div(class = "metrics",
          stat_item("Nodes", nrow(nd$nodes)), stat_item("Edges", nrow(nd$edges)),
          stat_item("Communities", nd$n_communities), stat_item("Density", signif(nd$density, 3))),
      tags$details(class = "run-details", tags$summary("Build details"),
        p(sprintf("%s components · Diameter %s · Modularity %s", nd$n_components, nd$diameter, round(nd$modularity, 3))),
        p("Edge filter ·", nd$cutoff_label),
        p("Minimum node", if (identical(nd$settings$node_filter, "kcore")) "coreness" else "degree", nd$min_deg_used),
        if (isTRUE(nd$outside_giant > 0)) p(nd$outside_giant, "nodes outside the largest component. Eigenvector centrality may concentrate on a smaller component."),
        if (isTRUE(nd$settings$zero_length_edges > 0)) p("Perfect similarities detected. Harmonic closeness withheld.")))
  })

  legend_content <- function(interactive = FALSE) {
    nd <- networkData(); req(nd)
    style <- community_style(nd$nodes$Community)
    col <- map_colours()
    extent <- function(x) paste(unique(signif(range(x, finite = TRUE), 3)), collapse = "–")
    metric <- size_metric()
    values <- igraph::vertex_attr(nd$graph, metric$col)
    div(class = "map-key",
        if (col$mode == "community") tagList(strong("Community"),
          lapply(names(style$palette), function(key)
            span(tags$i(style = paste0("background:", style$palette[[key]])), key)))
        else if (col$mode == "logodds") span("Log-odds", tags$b(class = "colour-ramp"), "− to +"),
        span(paste("Size ·", metric$title, extent(values))),
        span(paste("Edge ·", edge_legend_name(nd$settings$weight_method), extent(nd$edges$weight))),
        if (!interactive && isTRUE(input$showUnstableEdges) && isTRUE(annotate_unstable(nd$graph)$mark))
          span("Dashed · low bootstrap stability"),
        if (!interactive && identical(input$labelMode, "top") && isTRUE(input$showLabels) &&
            isTRUE(session$clientData$output_networkPlot_width < 560) && isTRUE(input$labelTopN > 10))
          span("Up to 10 labels in this view"))
  }
  output$mapLegend <- renderUI(legend_content())
  output$interactiveLegend <- renderUI(legend_content(TRUE))

  output$networkMetrics <- renderDT({
    nd <- networkData(); req(nd)
    DT::datatable(publicationTable(nd$nodes,"Word"), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE, selection = "single") |>
      DT::formatRound(columns = intersect(c("Strength", "Betweenness", "Stability"), names(nd$nodes)), digits = 2)
  }, server = TRUE)

  communitySummary <- reactive({
    nd <- networkData(); req(nd, nd$graph)
    sna_community_summary(nd$graph, igraph::V(nd$graph)$Community, top = 5, rank_by = size_metric()$col,
                          labels = publicationTerms(igraph::V(nd$graph)$name))
  })
  output$communitySummary <- renderDT({
    DT::datatable(communitySummary(), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE, escape = TRUE) |>
      DT::formatRound(columns = c("Internal_density", "EI_index"), digits = 3)
  }, server = FALSE)
  output$exportCommunitySummary <- downloadHandler(filename = function() paste0("community_profile_", Sys.Date(), ".csv"),
    content = function(f) sna_write_csv(communitySummary(), f))
  output$backboneWarning <- renderUI({
    if (isTruthy(input$edgeWeightMethod) && input$edgeWeightMethod %in% c("pmi", "ppmi", "npmi"))
      div(class = "stale-banner", icon("triangle-exclamation"),
          "The disparity filter assumes additive weights (counts). With PMI-type weights its alpha is not a probability; prefer Count or the hypergeometric filter.")
  })

  # Diagnostics: distributions that inform threshold / interpretation choices
  output$degDistPlot <- renderPlot({
    nd <- networkData(); req(nd)
    ggplot(data.frame(k = nd$nodes$Degree), aes(k)) +
      geom_histogram(bins = 30, fill = "#4361ee", colour = "white") +
      labs(x = "Degree", y = "Number of nodes", title = "Degree distribution") +
      theme_classic(base_family = hebrew_font)
  }, res = 96)
  output$weightDistPlot <- renderPlot({
    nd <- networkData(); req(nd)
    ggplot(data.frame(w = nd$edges$weight), aes(w)) +
      geom_histogram(bins = 30, fill = "#2a9d8f", colour = "white") +
      labs(x = "Edge weight", y = "Number of edges", title = "Edge-weight distribution (retained edges)") +
      theme_classic(base_family = hebrew_font)
  }, res = 96)

  output$visNetworkPlot <- renderVisNetwork({
    nd <- networkData(); req(nd, nd$graph, nd$nodes, nd$edges); req(nrow(nd$nodes) > 0, nrow(nd$edges) > 0)
    val_col <- switch(if (isTruthy(input$nodeSizeMetric)) input$nodeSizeMetric else "degree",
                      "betweenness" = nd$nodes$Betweenness,
                      "strength"    = nd$nodes$Strength,
                      "eigen"       = nd$nodes$Eigenvector,
                      "pagerank"    = nd$nodes$PageRank,
                      nd$nodes$Degree)
    nodes_vis <- nd$nodes |> dplyr::mutate(id = Word, label = publicationTerms(Word), value = val_col, group = Community, title = paste0("<b>", htmltools::htmlEscape(Word), "</b><br>Degree: ", Degree, "<br>Betweenness: ", round(Betweenness, 1), "<br>Coreness: ", Coreness, "<br>Community: ", Community))
    nodes_vis <- colour_vis_nodes(nodes_vis)
    edges_vis <- nd$edges |> dplyr::mutate(value = weight, title = paste("Weight:", round(weight, 3)))
    ego_deg <- if (isTruthy(input$egoDepth)) max(1, min(3, round(input$egoDepth))) else 1
    w <- visNetwork(nodes_vis, edges_vis) %>% visOptions(highlightNearest = list(enabled = TRUE, degree = ego_deg, hover = FALSE)) %>%
      visEdges(color = list(color = "#94a7b5", opacity = .55), smooth = FALSE) %>%
      visEvents(selectNode = "function(p){Shiny.setInputValue('pickedNode', p.nodes[0], {priority:'event'});}",
                deselectNode = "function(p){if (!p.nodes.length) Shiny.setInputValue('pickedNode', '', {priority:'event'});}")
    vis_finish(w, nodes_vis, nd)
  })

  # ===========================================================================
  # ---- 14. Data & Image Exports ---------------------------------------------
  # ===========================================================================

  output$exportNode <- downloadHandler(filename = function(){paste0("nodes_", Sys.Date(), ".csv")}, content = function(f){nd <- networkData(); req(nd); sna_write_csv(publicationTable(nd$nodes,"Word"), f)})
  output$exportEdge <- downloadHandler(filename = function(){paste0("edges_", Sys.Date(), ".csv")}, content = function(f){nd <- networkData(); req(nd); sna_write_csv(publicationEdges(nd$edges), f)})
  output$exportValidation <- downloadHandler(
    filename = function() { paste0("network_validation_", Sys.Date(), ".csv") },
    content = function(file) {
      res <- validationResults(); req(res)
      validation_df <- data.frame(
        Metric = c("Density", "Transitivity", "Avg_Path_Length", "Modularity", "Assortativity", "Core_Density", "Core_Size"),
        Observed = c(res$observed$density, res$observed$transitivity, res$observed$avg_path_length, res$observed$modularity, res$observed$assortativity, res$observed$core_density, res$observed$core_size),
        Null_Mean = c(NA, mean(res$null_models$transitivity, na.rm=TRUE), mean(res$null_models$avg_path_length, na.rm=TRUE), mean(res$null_models$modularity, na.rm=TRUE), mean(res$null_models$assortativity, na.rm=TRUE), mean(res$null_models$core_density, na.rm=TRUE), mean(res$null_models$core_size, na.rm=TRUE)),
        Null_SD = c(NA, sd(res$null_models$transitivity, na.rm=TRUE), sd(res$null_models$avg_path_length, na.rm=TRUE), sd(res$null_models$modularity, na.rm=TRUE), sd(res$null_models$assortativity, na.rm=TRUE), sd(res$null_models$core_density, na.rm=TRUE), sd(res$null_models$core_size, na.rm=TRUE)),
        p_value = c(NA, res$p_values$transitivity, res$p_values$avg_path_length, res$p_values$modularity, res$p_values$assortativity, res$p_values$core_density, NA),
        Holm_adj_p = c(NA, res$p_adjusted$transitivity, res$p_adjusted$avg_path_length, res$p_adjusted$modularity, res$p_adjusted$assortativity, res$p_adjusted$core_density, NA),
        Significant_Holm = c("", vapply(list(res$p_adjusted$transitivity, res$p_adjusted$avg_path_length, res$p_adjusted$modularity, res$p_adjusted$assortativity, res$p_adjusted$core_density), function(p) if (is.na(p)) "" else if (p < 0.05) "Yes" else "No", character(1)), "")
      )
      sna_write_csv(validation_df, file)
    }
  )

  # Auto-generated methods-section summary: every processing and analysis
  # choice in one place, so the published description matches what was run.
  projectSnapshot <- reactive({
    safe<-function(fun)tryCatch(fun(),error=function(e)NULL)
    sna_new_project(raw_data=finalData_raw(), inputs=allInputs(),
      processing=list(stopwords=stopwordList(),effective_stopwords=effectiveStopwords(),merge_mappings=mergeTable(),compounds=compoundList(),publication_labels=publicationLabels(),
                      language=languageSettings(),score_settings=sna_persistent_inputs(allInputs())),
      network=safe(networkData),scores=safe(weightedTerms),validation=safe(validationResults),
      sensitivity=safe(sensitivityResults),bootstrap=safe(netBootResults),temporal=safe(temporalState$results),import=importInfo(),
      comparison=safe(compareResults),centrality_stability=safe(csResults),resolution_profile=safe(rpResults),
      runtime=sna_runtime_manifest(packages=c(pkgs,optional_pkgs),code_paths=code_paths()))
  })
  output$exportMethods <- downloadHandler(filename=function()paste0("methods_",Sys.Date(),".txt"),content=function(f){
    writeLines(sna_project_methods(projectSnapshot()),f,useBytes=TRUE)
  })
  manifest_download <- function() downloadHandler(filename=function()paste0("manifest_",Sys.Date(),".json"),content=function(f){
    jsonlite::write_json(sna_project_manifest(projectSnapshot()),f,pretty=TRUE,auto_unbox=TRUE,null="null",na="null",digits=NA)
  })

  output$exportManifest <- manifest_download()
  output$dataManifest <- manifest_download()

  # GEXF is a simple XML format, so we write it directly - no dependency on the
  # rgexf package, which is not available for every R version (e.g. R 4.6).
  output$exportGexf <- downloadHandler(
    filename = function() {
      paste0("network_for_gephi_", Sys.Date(), ".gexf")
    },
    content = function(file) {
      nd <- networkData()
      req(nd, nd$nodes, nd$edges)

      xml_escape <- function(x) {
        x <- gsub("&", "&amp;", x, fixed = TRUE)
        x <- gsub("<", "&lt;",  x, fixed = TRUE)
        x <- gsub(">", "&gt;",  x, fixed = TRUE)
        x <- gsub('"', "&quot;", x, fixed = TRUE)
        gsub("'", "&apos;", x, fixed = TRUE)
      }

      node_ids <- seq_len(nrow(nd$nodes))
      names(node_ids) <- nd$nodes$Word

      # Gephi-standard extras: embed the current layout as viz:position (so the
      # graph opens in Gephi exactly as arranged here, x100 to a comfortable
      # Gephi scale), and the Stability attribute when computed.
      lay <- tryCatch(graphLayout(), error = function(e) NULL)
      lay_x <- if (!is.null(lay)) lay$x[match(nd$nodes$Word, lay$name)] else rep(0, nrow(nd$nodes))
      lay_y <- if (!is.null(lay)) lay$y[match(nd$nodes$Word, lay$name)] else rep(0, nrow(nd$nodes))
      lay_x[is.na(lay_x)] <- 0; lay_y[is.na(lay_y)] <- 0

      stab <- nd$nodes$Stability
      stab_att <- ifelse(is.na(stab), "", sprintf('<attvalue for="3" value="%s"/>', stab))

      node_lines <- sprintf(
        '      <node id="%d" label="%s"><attvalues><attvalue for="0" value="%s"/><attvalue for="1" value="%s"/><attvalue for="2" value="%s"/><attvalue for="4" value="%s"/><attvalue for="5" value="%s"/>%s<attvalue for="6" value="%s"/></attvalues><viz:position x="%.4f" y="%.4f" z="0"/></node>',
        node_ids,
        xml_escape(publicationTerms(nd$nodes$Word)),
        as.numeric(nd$nodes$Degree),
        as.numeric(nd$nodes$Betweenness),
        xml_escape(as.character(nd$nodes$Community)),
        as.numeric(nd$nodes$Strength),
        as.numeric(nd$nodes$Eigenvector),
        stab_att,
        xml_escape(nd$nodes$Word),
        lay_x * 100, lay_y * 100
      )

      edge_lines <- sprintf(
        '      <edge id="%d" source="%d" target="%d" weight="%s"/>',
        seq_len(nrow(nd$edges)),
        node_ids[nd$edges$from],
        node_ids[nd$edges$to],
        as.numeric(nd$edges$weight)
      )

      gexf_xml <- c(
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<gexf xmlns="http://www.gexf.net/1.2draft" xmlns:viz="http://www.gexf.net/1.2draft/viz" version="1.2">',
        '  <graph mode="static" defaultedgetype="undirected">',
        '    <attributes class="node">',
        '      <attribute id="0" title="Degree" type="double"/>',
        '      <attribute id="1" title="Betweenness" type="double"/>',
        '      <attribute id="2" title="Community" type="string"/>',
        '      <attribute id="3" title="Stability" type="double"/>',
        '      <attribute id="4" title="Strength" type="double"/>',
        '      <attribute id="5" title="Eigenvector" type="double"/>',
        '      <attribute id="6" title="Original" type="string"/>',
        '    </attributes>',
        '    <nodes>',
        node_lines,
        '    </nodes>',
        '    <edges>',
        edge_lines,
        '    </edges>',
        '  </graph>',
        '</gexf>'
      )

      writeLines(gexf_xml, con = file, useBytes = FALSE)
    }
  )
  output$exportGraphML <- downloadHandler(filename = function() { paste0("network_export_", Sys.Date(), ".graphml") }, content = function(file) {
    nd <- networkData(); req(nd); g2 <- nd$graph
    igraph::V(g2)$label <- publicationTerms(igraph::V(g2)$name)
    lay <- tryCatch(graphLayout(), error = function(e) NULL)
    if (!is.null(lay)) {
      idx <- match(igraph::V(g2)$name, lay$name)
      igraph::V(g2)$x <- lay$x[idx]; igraph::V(g2)$y <- lay$y[idx]
    }
    igraph::write_graph(g2, file, format = "graphml")
  })
  output$exportPajek <- downloadHandler(
    filename = function() { paste0("network_pajek_", Sys.Date(), ".net") },
    content = function(file) {
      nd <- networkData(); req(nd); g2 <- nd$graph
      # igraph writes Pajek labels from the vertex attribute "id" (not "name");
      # without it the file held numbered vertices and no words.
      igraph::V(g2)$id <- gsub('"', "''", publicationTerms(igraph::V(g2)$name), fixed = TRUE)
      igraph::write_graph(g2, file, format = "pajek")
    }
  )
  output$saveEnv <- downloadHandler(filename=function()paste0("sna_project_",Sys.Date(),".rds"),
    contentType="application/octet-stream",
    content=function(f) {
      tryCatch(sna_save_project(projectSnapshot(),f), error=function(e) {
        showNotification(paste("Project save failed:",conditionMessage(e)),
                         type="error",duration=NULL)
        stop(e)
      })
    })

  output$exportGraph <- downloadHandler(
    filename = function(){ paste0("network_clean_", Sys.Date(), ".png") },
    content = function(f) {
      p <- current_network_plot("export"); z <- export_size()
      ggsave(filename = f, plot = p, width = z$w, height = z$h, dpi = z$d, device = quartz_png)
    }, contentType = "image/png"
  )

  output$exportGraphPDF <- downloadHandler(
    filename = function(){ paste0("network_vector_", Sys.Date(), ".pdf") },
    content = function(f) {
      p <- current_network_plot("export", vector_labels = TRUE); z <- export_size()
      tmp_file <- tempfile(fileext = ".pdf")
      pdf_device <- if (capabilities("aqua")) {
        function(filename, width, height, ...) grDevices::quartz(type = "pdf", file = filename, width = width, height = height)
      } else {
        cairo_pdf
      }
      ggsave(filename = tmp_file, plot = p, width = z$w, height = z$h, device = pdf_device)
      file.copy(tmp_file, f, overwrite = TRUE); unlink(tmp_file)   # rename fails across file systems
    }, contentType = "application/pdf"
  )

  # SVG keeps text as Unicode in logical order and the viewer applies BiDi, so
  # labels must NOT be pre-flipped for quartz here. Labels stay editable text.
  output$exportGraphSVG <- downloadHandler(
    filename = function(){ paste0("network_vector_", Sys.Date(), ".svg") },
    content = function(f) {
      p <- current_network_plot("export", rtl_flip = FALSE, vector_labels = TRUE); z <- export_size()
      if (requireNamespace("svglite", quietly = TRUE)) {
        ggsave(filename = f, plot = p, width = z$w, height = z$h, device = svglite::svglite)
      } else if (isTRUE(capabilities("cairo"))) {
        ggsave(filename = f, plot = p, width = z$w, height = z$h, device = grDevices::svg)
      } else stop("SVG export needs the 'svglite' package (or R built with cairo).")
    }, contentType = "image/svg+xml"
  )

  # CSS hides these links until the corresponding summary has content.
  # Register the download URLs even if the tab is hidden during restore.
  # Content is still generated and checked only on a download request.
  for (id in c("exportValidation", "exportCmpPlot", "exportCmpPlotSVG", "exportCmpEdges",
               "exportCmpNodes", "exportCS", "exportResolution", "exportNetBootEdges",
               "exportNetBootNodes", "exportNetBootRanks"))
    outputOptions(output, id, suspendWhenHidden = FALSE)
