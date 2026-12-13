# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 10. Layout Calculations ----------------------------------------------
  # ===========================================================================
  # VISUAL AID ONLY: pushes each community outward from the global centre so
  # hulls overlap less. Spatial distance between communities is therefore not
  # analytically meaningful - the Methods export declares this when it is on.
  # layout_df must contain name, x, y; communities is aligned with layout_df.
  separate_communities_for_publication <- function(layout_df, communities, strength = 0.35) {

    df <- layout_df
    df$community <- communities

    # Global centre of the whole network
    global_center_x <- mean(df$x, na.rm = TRUE)
    global_center_y <- mean(df$y, na.rm = TRUE)

    # Centre of each community
    community_centers <- df %>%
      dplyr::group_by(community) %>%
      dplyr::summarise(
        cx = mean(x, na.rm = TRUE),
        cy = mean(y, na.rm = TRUE),
        .groups = "drop"
      )

    # Typical distance from the global centre - scales the displacement
    base_radius <- sqrt((community_centers$cx - global_center_x)^2 +
                          (community_centers$cy - global_center_y)^2)

    typical_radius <- stats::median(base_radius, na.rm = TRUE)
    if (is.na(typical_radius) || typical_radius == 0) typical_radius <- 1

    # Push each community a little further out, along its own direction
    community_centers <- community_centers %>%
      dplyr::mutate(
        dx = cx - global_center_x,
        dy = cy - global_center_y,
        dist = sqrt(dx^2 + dy^2),
        dist = ifelse(dist == 0, 1, dist),
        shift_x = strength * typical_radius * (dx / dist),
        shift_y = strength * typical_radius * (dy / dist)
      )

    df <- df %>%
      dplyr::left_join(
        community_centers %>% dplyr::select(community, shift_x, shift_y),
        by = "community"
      ) %>%
      dplyr::mutate(
        x = x + shift_x,
        y = y + shift_y
      ) %>%
      dplyr::select(name, x, y, community)

    df
  }

  # Layouts are reproducible: every algorithm runs under a fixed seed, and the
  # caller's random stream is restored afterwards.
  with_layout_seed <- function(expr, seed = 1234) {
    had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = .GlobalEnv)
    on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv) else
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
    set.seed(seed)
    force(expr)
  }

  # Step 1: the (possibly slow) layout algorithm. Step 2 (graphLayout below)
  # only displaces communities, so its sliders do not rerun the algorithm.
  baseGraphLayout <- reactive({
    nd <- networkData()
    req(nd, nd$graph)
    g <- nd$graph
    with_layout_seed({

    # Community membership is always set by networkData()
    communities <- unique(igraph::V(g)$community)
    n_communities <- length(communities)

    if (input$layout == "community_circles") {
      if (n_communities == 0) return(NULL)

      # Not isolated: moving the spacing slider should re-draw the layout live,
      # consistent with the other layout controls.
      space_factor <- input$communitySpacing
      big_circle_radius <- sqrt(n_communities) * space_factor * 2.5

      community_centers <- data.frame(
        community_id = communities,
        center_x = big_circle_radius * cos(2 * pi * (seq_along(communities)) / n_communities),
        center_y = big_circle_radius * sin(2 * pi * (seq_along(communities)) / n_communities)
      )

      all_layouts <- list()

      for (comm_id in communities) {
        sub_g <- igraph::induced_subgraph(g, igraph::V(g)$community == comm_id)

        if (igraph::vcount(sub_g) > 0) {
          coords <- if (igraph::vcount(sub_g) > 1) {
            igraph::layout_with_fr(sub_g)
          } else {
            matrix(c(0, 0), nrow = 1)
          }

          # scale() divides by the column SD, which is NA for a single node and
          # 0 for identical coordinates - both produce NaN positions that break
          # the plot. Centre and normalise by the max extent instead.
          if (nrow(coords) > 1) {
            coords <- scale(coords, scale = FALSE)
            coords <- coords / max(abs(coords), 1e-9) * 1.5
          } else {
            coords <- matrix(0, nrow = 1, ncol = 2)
          }

          local_layout <- data.frame(
            name = igraph::V(sub_g)$name,
            x = coords[, 1],
            y = coords[, 2],
            community = comm_id,
            stringsAsFactors = FALSE
          )

          center_info <- community_centers[community_centers$community_id == comm_id, ]
          local_layout$x <- local_layout$x + center_info$center_x
          local_layout$y <- local_layout$y + center_info$center_y

          all_layouts[[as.character(comm_id)]] <- local_layout
        }
      }

      if (length(all_layouts) == 0) return(NULL)

      layout_df <- dplyr::bind_rows(all_layouts)

    } else {
      layout_coords <- switch(
        input$layout,

        # Unweighted by default (graph distance). Optionally, stronger edges get
        # shorter target lengths: rank-based, bounded to [1, 3] so a few very
        # strong edges cannot collapse the figure. Visual choice only.
        "stress" = if (isTRUE(input$stressWeighted) && igraph::ecount(g) > 1) {
          w <- igraph::E(g)$weight
          graphlayouts::layout_with_stress(g, weights = 1 + 2 * (1 - (rank(w) - 1) / (length(w) - 1)))
        } else graphlayouts::layout_with_stress(g),

        "fa2" = if (has_gephiforr) {
          GephiForR::layout.forceatlas2(
            g,
            iterations = 1000,
            linlog = FALSE,
            gravity = 1,
            scalingratio = 10,
            stronggravity = FALSE,
            plotstep = 0,
            plotlabels = FALSE,
            jittertol = 1
          )
        } else {
          graphlayouts::layout_with_stress(g)
        },

        "graphopt" = igraph::layout_with_graphopt(
          g,
          charge = input$physicsCharge * 2,
          mass = input$physicsMass,
          spring.length = input$physicsSpring
        ),

        # FR needs non-negative weights, KK needs positive distances (1/weight);
        # PMI-type weights violate both, so fall back to unweighted layouts then.
        # NA (not NULL) disables weights - NULL would read the weight attribute.
        "fr" = { w <- igraph::E(g)$weight
                 igraph::layout_with_fr(g, weights = if (length(w) > 0 && all(w > 0)) w else NA) },

        "kk" = { w <- igraph::E(g)$weight
                 igraph::layout_with_kk(g, weights = if (length(w) > 0 && all(w > 0)) 1 / w else NA) },

        "circle" = igraph::layout_in_circle(g),

        { w <- igraph::E(g)$weight
          igraph::layout_with_fr(g, weights = if (length(w) > 0 && all(w > 0)) w else NA) }
      )

      layout_df <- data.frame(
        name = igraph::V(g)$name,
        x = layout_coords[, 1],
        y = layout_coords[, 2]
      )
    }

    layout_df[match(igraph::V(g)$name, layout_df$name), ]
    })
  })

  graphLayout <- reactive({
    layout_df <- baseGraphLayout(); req(layout_df)
    g <- networkData()$graph
    if (isTRUE(input$normalizeLayout)) {
      layout_df <- separate_communities_for_publication(
        layout_df = layout_df,
        communities = igraph::V(g)$community,
        strength = input$communitySeparation
      )

      layout_df <- layout_df[match(igraph::V(g)$name, layout_df$name), ]
    }

    return(layout_df)
  })
  # ===========================================================================
  # ---- 11. Interactive Network & Network KWIC -------------------------------
  # ===========================================================================

  # Interactive views reuse the R layout (same positions as the static figure
  # and exports) and switch live physics off for large graphs, where the
  # browser simulation would otherwise freeze the tab.
  vis_finish <- function(widget, nodes_vis, nd) {
    big <- nrow(nd$nodes) > 1500 || nrow(nd$edges) > 6000
    widget <- widget %>% visNodes(font = list(size = if (nrow(nd$nodes) <= 50) 26 else 20,
                                               face = "Arial", strokeWidth = 4, strokeColor = "#ffffff"))
    if (big || !identical(input$visUseStaticLayout, FALSE)) {
      lay <- tryCatch(graphLayout(), error = function(e) NULL)
      if (!is.null(lay)) {
        k <- match(nodes_vis$id, lay$name)
        span <- max(diff(range(lay$x, na.rm = TRUE)), diff(range(lay$y, na.rm = TRUE)), 1e-9)
        widget$x$nodes$x <- (lay$x[k] - mean(lay$x, na.rm = TRUE)) / span * 1000
        widget$x$nodes$y <- -(lay$y[k] - mean(lay$y, na.rm = TRUE)) / span * 1000
        return(widget %>% visPhysics(enabled = FALSE) %>% visEdges(smooth = FALSE))
      }
    }
    if (big) return(widget %>% visPhysics(enabled = FALSE) %>% visEdges(smooth = FALSE))
    widget %>% visPhysics(solver = "forceAtlas2Based", forceAtlas2Based = list(gravitationalConstant = -30),
                          stabilization = list(iterations = 300)) %>% visLayout(randomSeed = 123)
  }

  colour_vis_nodes <- function(nodes) {
    col <- map_colours()
    if (col$mode == "uniform") {
      nodes$color <- col$uniform
    } else if (col$mode == "logodds") {
      z <- unname(col$scores[nodes$Word])
      limit <- max(abs(z), 1e-12, na.rm = TRUE)
      nodes$color <- scales::col_numeric(c("#d95f5f", "grey85", "#1f9ebc"), domain = c(-limit,limit), na.color = "grey55")(z)
    } else nodes$color <- community_style(nodes$Community)$colours
    nodes$group <- NULL
    nodes
  }
  observe({
    nd <- networkData(); req(nd)
    words <- nd$nodes$Word
    labels <- publicationTerms(words)
    choices <- stats::setNames(words, ifelse(words == labels, words, paste(labels, "·", words)))
    updateSelectizeInput(session, "findNode", choices = choices, selected = character(), server = TRUE)
  })
  observeEvent(input$pickedNode, {
    updateSelectizeInput(session, "findNode", selected = if (nzchar(input$pickedNode)) input$pickedNode else character())
  })
  observeEvent(input$findNode, {
    proxy <- visNetworkProxy("visNetworkPlot")
    if (isTruthy(input$findNode)) {
      visSelectNodes(proxy, id = input$findNode, clickEvent = FALSE)
      visFocus(proxy, id = input$findNode, scale = 1.2, locked = FALSE, animation = FALSE)
    } else {
      visUnselectAll(proxy)
      visFit(proxy)
    }
  }, ignoreInit = TRUE)
  output$nodeInfo <- renderUI({
    nd <- networkData(); req(nd, input$findNode)
    n <- nd$nodes[nd$nodes$Word == input$findNode, , drop = FALSE]
    req(nrow(n) == 1L)
    div(class = "selected-term", role = "status", strong(n$Word), span("Degree", n$Degree),
        span("Betweenness", round(n$Betweenness, 1)), span("Coreness", n$Coreness), span("Community", n$Community))
  })

  output$netForKwic <- renderVisNetwork({
    nd <- networkData(); req(nd, nd$nodes, nd$edges)
    shiny::validate(need(nrow(nd$nodes) > 0 && nrow(nd$edges) > 0, "Not enough nodes/edges for interactive display."))
    nodes_vis <- nd$nodes |> dplyr::mutate(id = Word, label = publicationTerms(Word), value = Degree, group = Community, title = paste0("<b>", htmltools::htmlEscape(Word), "</b><br>Degree: ", Degree, "<br>Betweenness: ", round(Betweenness, 1), "<br>Coreness: ", Coreness, "<br>Community: ", Community))
    edges_vis <- nd$edges |> dplyr::mutate(value = weight, title = paste("Weight:", round(weight, 3)))

    w <- visNetwork(colour_vis_nodes(nodes_vis), edges_vis) %>% visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE)
    vis_finish(w, nodes_vis, nd) %>% visEvents(select = "function(params){ var node = params.nodes && params.nodes.length ? params.nodes[0] : null; Shiny.setInputValue('netForKwic_node', node, {priority: 'event'}); }")
  })

  selectedNodeNet <- reactiveVal(NULL)
  observeEvent(input$netForKwic_node, { if (!is.null(input$netForKwic_node) && nchar(input$netForKwic_node) > 0) selectedNodeNet(input$netForKwic_node) })
  observeEvent(input$networkMetrics_rows_selected, { sel <- input$networkMetrics_rows_selected; nd <- networkData(); req(nd, length(sel) == 1); selectedNodeNet(nd$nodes$Word[sel]) })

  kwicFromNetwork <- reactive({
    term<-selectedNodeNet();nd<-networkData();req(nd,term,term %in% nd$nodes$Word)
    sna_context_table(nd$snapshot$tokens,nd$snapshot$data,nd$settings$text_column,term,num_or(input$kwicWindowNet,5),"Network")
  })
  observe({
    nd<-networkData();req(nd)
    updateSelectizeInput(session,"evidenceEdge",choices=setNames(as.character(seq_len(nrow(nd$edges))),paste(nd$edges$from,"↔",nd$edges$to)),server=TRUE)
  })
  edgeEvidence <- reactive({
    nd<-networkData();req(nd); i<-suppressWarnings(as.integer(input$evidenceEdge));req(length(i)==1,!is.na(i),i>=1,i<=nrow(nd$edges))
    a<-nd$edges$from[i];b<-nd$edges$to[i]
    hit<-which(sna_pair_documents(nd$snapshot$tokens,a,b,nd$settings$window_mode,nd$settings$context_window))
    set.seed(num_or(input$evidenceSeed,42));limit<-max(1,min(500,round(num_or(input$evidenceN,50))))
    if(length(hit)>limit)hit<-sort(sample(hit,limit))
    x<-nd$snapshot$data[hit,,drop=FALSE]
    x$.sna_edge_from<-rep(a,nrow(x));x$.sna_edge_to<-rep(b,nrow(x));x$.sna_run_id<-rep(nd$run_id,nrow(x))
    x
  })
  output$edgeEvidenceTable<-renderDT(DT::datatable(edgeEvidence(),options=list(pageLength=5,scrollX=TRUE),rownames=FALSE,escape=TRUE))
  output$exportEvidence<-downloadHandler(filename=function()"edge_evidence_coding.csv",content=function(f){
    x <- edgeEvidence()
    column <- networkData()$settings$text_column
    reserved <- c("coder_id", "code", "memo", ".sna_text_column", ".sna_item_hash")
    for (key in intersect(names(x), reserved)) {
      backup <- make.unique(c(names(x), paste0(".source_", key)))[ncol(x) + 1]
      names(x)[names(x) == key] <- backup
      if (column == key) column <- backup
    }
    x$.sna_text_column <- rep(column, nrow(x))
    x$.sna_item_hash <- sna_evidence_hash(x, column)
    x$coder_id <- x$code <- x$memo <- rep("", nrow(x))
    sna_write_csv(x, f)
  })

  codingData <- reactive({
    f <- input$uploadCoding; req(f)
    nd <- networkData()
    tryCatch(sna_coding_matrix(f$datapath, f$name, nd),
             error = function(e) shiny::validate(need(FALSE, conditionMessage(e))))
  })
  alphaResults <- reactive({
    cd <- codingData(); req(cd); level <- if (isTruthy(input$alphaLevel)) input$alphaLevel else "nominal"
    overall <- tryCatch(sna_krippendorff_alpha(cd$matrix, level), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    req(overall)
    ci <- sna_alpha_bootstrap(cd$matrix, level, B = 1000, seed = 1, documents = cd$documents)
    by_edge <- do.call(rbind, lapply(split(seq_along(cd$edge), cd$edge), function(i) {
      a <- tryCatch(sna_krippendorff_alpha(cd$matrix[i, , drop = FALSE], level), error = function(e) NULL)
      data.frame(edge = cd$edge[i[1]], units = if (is.null(a)) 0 else a$units, alpha = if (is.null(a)) NA_real_ else a$alpha)
    }))
    list(overall = overall, ci = ci, by_edge = by_edge, coders = cd$coders, level = level, unmatched = nrow(cd$matrix) - overall$units)
  })
  output$alphaSummary <- renderPrint({
    r <- alphaResults()
    cat(sprintf("Krippendorff's alpha (%s) = %.3f\n", r$level, r$overall$alpha))
    cat(sprintf("%d units coded by >= 2 coders, %d coded by only one; %d coders (%s); %d categories.\n",
                r$overall$units, r$unmatched, length(r$coders), paste(r$coders, collapse = ", "), r$overall$categories))
    cat(sprintf("Bootstrap over %d documents: %d of %d draws defined.\n",
                attr(r$ci, "documents"), attr(r$ci, "valid"), attr(r$ci, "requested")))
    if (!is.finite(r$overall$alpha)) cat("Alpha undefined: no variation in paired codes.\n")
    if (all(is.finite(r$ci))) {
      cat(sprintf("95%% bootstrap CI %.3f to %.3f\n", r$ci[1], r$ci[2]))
    } else {
      cat("CI unavailable: at least two documents and a defined alpha in every draw are required.\n")
    }
  })
  output$alphaByEdge <- renderDT(DT::datatable(alphaResults()$by_edge, rownames = FALSE, options = list(pageLength = 10)) |>
    DT::formatRound("alpha", 3), server = FALSE)

  output$networkKwicTable <- renderDT({
    x<-kwicFromNetwork();shiny::validate(need(nrow(x)>0,"No occurrences for the selected node."))
    DT::datatable(x,options=list(pageLength=10,scrollX=TRUE),rownames=FALSE,escape=TRUE)
  },server=FALSE)
