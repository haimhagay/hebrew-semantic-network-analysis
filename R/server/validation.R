# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 12. Statistical Validation -------------------------------------------
  # ===========================================================================

  validationComputed <- eventReactive(input$runValidation, {
    nd<-networkData();req(nd,nd$graph);s<-nd$settings
    B<-num_or(input$nSimulations,1000);mix<-num_or(input$nullMixing,20)
    shiny::validate(need(mix>=1 && mix<=500 && mix==as.integer(mix),"Mixing effort must be an integer from 1 to 500."))
    model<-if(isTruthy(input$nullModel))input$nullModel else "rewire"
    withProgress(message="Null-model simulation",value=0,{
      if(model=="rewire") {
        results<-compute_network_statistics(nd$graph,n_simulations=B,algorithm=s$community_algorithm,
          resolution=s$community_resolution,mixing=mix,report_progress=function(step,detail=NULL)incProgress(step,detail=detail))
      } else {
        shiny::validate(need(s$window_mode=="doc","Incidence null models require document co-occurrence."),
          need(s$min_edge_sources==0,"Disable source-support filtering for the incidence null model."))
        strata <- NULL
        description <- "fixed-margin binary document-word incidence (Curveball chain, unrestricted across authors)"
        if (!identical(input$nullWithinAuthor, FALSE)) {
          a_col <- s$author_column
          shiny::validate(need(isTruthy(a_col) && a_col %in% names(nd$snapshot$data),
            "Choose an author column and rebuild the network. For unrestricted trades, uncheck the within-author option."))
          strata <- as.character(nd$snapshot$data[[a_col]])
          missing_ids <- sum(is.na(strata) | !nzchar(trimws(strata, whitespace = "[\\h\\v]")))
          shiny::validate(need(missing_ids == 0,
            sprintf("Missing author IDs in '%s': %d of %d documents. Complete the IDs and rebuild, or explicitly uncheck the within-author option for unrestricted trades.",
                    a_col, missing_ids, length(strata))))
          counts <- table(strata)
          eligible <- sum(counts >= 2)
          shiny::validate(need(eligible > 0,
            "Within-author trades require at least one author with two or more documents. Check the author column and rebuild."))
          description <- sprintf("fixed-margin incidence, trades within authors ('%s'): %d authors, %d with at least two documents; preserves each author's term totals",
                                 a_col, length(counts), eligible)
        }
        retained<-quanteda::dfm_trim(nd$snapshot$dfm,min_termfreq=s$min_term_freq,min_docfreq=s$min_term_docs)
        binary<-methods::as(quanteda::dfm_weight(retained,"boolean"),"dgCMatrix")
        sn<-s;sn$min_term_freq<-sn$min_term_docs<-1;sn$support_ids<-NULL
        current<-binary; changed<-numeric(B); hashes<-character(B)
        generator<-function(i){
          current<<-sna_curveball(current,max(1,nrow(binary)*mix*if(i==1)5 else 1),strata)
          changed[i]<<-sum(abs(current-binary))/max(1,2*sum(binary))
          attr(current,"changed_trades")<-NULL
          hashes[i]<<-digest::digest(current,algo="sha256")
          d<-quanteda::as.dfm(current)
          # Tokens are unused for document weights/support, but rows remain aligned.
          tok<-nd$snapshot$tokens;quanteda::docnames(d)<-quanteda::docnames(tok)
          graph_from_edges(filter_edges(compute_edges(d,tok,sn),sn)$ed0,sn)
        }
        results<-sna_null_compare(nd$graph,generator,B=B,algorithm=s$community_algorithm,resolution=s$community_resolution,
          report_progress=function(step,detail=NULL)incProgress(step,detail=detail),description=description)
        results$mixing_diagnostics<-list(changed_fraction=changed,unique_states=length(unique(hashes)),trades_per_draw=nrow(binary)*mix,burnin_trades=5*nrow(binary)*mix,
          caveat="Finite correlated chain; margin preservation and movement do not establish convergence. Compare larger mixing effort and seeds.")
      }
      results$model<-model;results$mixing<-mix;results$run_id<-nd$run_id
      results$runtime<-sna_runtime_manifest(packages=pkgs,code_paths=code_paths())
      results
    })
  })

  validationRun <- reactive(restore_or_compute("validation","runValidation",validationComputed))

  validationResults <- reactive({
    out <- validationRun(); nd <- networkData(); req(nd)
    shiny::validate(need(identical(out$run_id, nd$run_id), "Network rebuilt. Rerun statistical validation."))
    out
  })

  output$validationSummary <- renderPrint({
    res <- validationResults(); req(res)
    fmt <- function(x, d = 4) ifelse(is.na(x), "NA", formatC(x, digits = d, format = "f"))
    line <- function(name, obs, nulls, p, padj) {
      cat(sprintf("%-18s obs = %s | null mean = %s (sd %s) | p = %s | Holm p = %s %s\n",
                  name, fmt(obs), fmt(mean(nulls, na.rm = TRUE)), fmt(stats::sd(nulls, na.rm = TRUE)),
                  fmt(p), fmt(padj), ifelse(!is.na(padj) && padj < 0.05, "*", "")))
    }
    cat(sprintf("NULL-MODEL COMPARISON (%s, %d simulations)\n", res$description, res$n_simulations))
    warn <- sna_null_diagnostics(res)
    if (length(warn)) { cat(strrep("!", 84), "\n"); for (w in warn) cat(strwrap(paste("WARNING:", w), 84), sep = "\n"); cat(strrep("!", 84), "\n") }
    cat("All graph statistics tested here are UNWEIGHTED; weighted association graphs are projected/filtered before testing.\n")
    cat(sprintf("Modularity here is UNWEIGHTED (median of %s runs per graph); the Network tab reports the WEIGHTED Q of the best partition - different quantities.\n",
                if (is.null(res$repeats)) "3" else res$repeats))
    cat(sprintf("Components: %s | Reachable node pairs: %.1f%% | Mean path length conditions on reachable pairs.\n",res$observed$components,100*res$observed$reachable_fraction))
    if(!is.null(res$mixing_diagnostics))cat(sprintf("Incidence chain: %d distinct sampled states; mean changed incidence %.3f. Check sensitivity to mixing effort; this is not a convergence certificate.\n",res$mixing_diagnostics$unique_states,mean(res$mixing_diagnostics$changed_fraction)))
    if(any(res$undefined>0))cat(sprintf("Undefined statistics in some simulations (%s); they are counted as exceedances, so the p-values are conservative.\n",
      paste(names(res$undefined)[res$undefined>0], res$undefined[res$undefined>0], sep=": ", collapse=", ")))
    cat(strrep("=", 84), "\n")
    cat(sprintf("Density: %s | max-core size: %s%% of nodes (descriptive, not tested)\n\n",
                fmt(res$observed$density), fmt(res$observed$core_size * 100, 1)))
    line("Transitivity",   res$observed$transitivity,    res$null_models$transitivity,    res$p_values$transitivity,    res$p_adjusted$transitivity)
    line("Avg path len",   res$observed$avg_path_length, res$null_models$avg_path_length, res$p_values$avg_path_length, res$p_adjusted$avg_path_length)
    line("Modularity",     res$observed$modularity,      res$null_models$modularity,      res$p_values$modularity,      res$p_adjusted$modularity)
    line("Assortativity",  res$observed$assortativity,   res$null_models$assortativity,   res$p_values$assortativity,   res$p_adjusted$assortativity)
    line("Max-core dens.", res$observed$core_density,    res$null_models$core_density,    res$p_values$core_density,    res$p_adjusted$core_density)
    cat("\n* Holm-adjusted p < 0.05 (family of five tests)\n\n")
    cat("READING THE RESULTS (descriptive - deviation from THIS null model only):\n")
    cat(strrep("-", 84), "\n")
    any_sig <- FALSE
    if (isTRUE(res$p_adjusted$transitivity < 0.05)) { any_sig <- TRUE
      cat("- Clustering differs from what the selected null constraints produce.\n") }
    if (isTRUE(res$p_adjusted$avg_path_length < 0.05)) { any_sig <- TRUE
      nm <- mean(res$null_models$avg_path_length, na.rm = TRUE)
      cat(sprintf("- Average path length is %s than the null expectation.\n",
                  ifelse(is.finite(nm) && res$observed$avg_path_length < nm, "SHORTER", "LONGER"))) }
    if (isTRUE(res$p_adjusted$modularity < 0.05)) { any_sig <- TRUE
      cat("- Community structure exceeds what the selected null constraints produce.\n") }
    if (isTRUE(res$p_adjusted$assortativity < 0.05)) { any_sig <- TRUE
      cat("- Degree mixing deviates from the null distribution.\n") }
    if (isTRUE(res$p_adjusted$core_density < 0.05)) { any_sig <- TRUE
      cat("- The densest k-core is denser than in rewired graphs (descriptive;\n  NOT a formal core-periphery test).\n") }
    if (!any_sig) cat("- No available test detects a deviation after Holm correction; unavailable tests support no conclusion.\n")
    cat("\nCaveats: these tests condition on the selected model, observed vocabulary, thresholds, pruning,\n")
    cat("and the selected null constraints); it does not capture uncertainty from sampling or from\n")
    cat("the threshold choice. 'Small-world' claims require jointly elevated\n")
    cat("clustering AND short paths plus sensitivity checks - not one p-value.\n")
  })

  output$validationPlots <- renderPlot({
    res <- validationResults(); req(res)
    narrow <- isTRUE(session$clientData$output_validationPlots_width < 480)
    par(mfrow = if (narrow) c(6, 1) else c(3, 2), mar = c(4, 4, 2, 1))
    safe_hist <- function(vals, obs, main, xlab, extra = NULL) {
      ok <- is.finite(vals)
      if (!any(ok)) { plot.new(); title(main = paste(main, "- not available for this network")); return(invisible()) }
      h <- hist(vals[ok], breaks = 30, plot = FALSE)
      plot(h, main = main, xlab = xlab, col = "lightblue", xlim = range(c(h$breaks, obs), finite = TRUE))
      if (length(obs) == 1 && is.finite(obs)) abline(v = obs, col = "red", lwd = 3)
      if (!is.null(extra)) extra()
    }
    safe_hist(res$null_models$transitivity, res$observed$transitivity, "Transitivity (Clustering)", "Transitivity",
              function() legend("topright", legend = c("Null models", "Observed"), col = c("lightblue", "red"), lwd = c(10, 3), bty = "n"))
    safe_hist(res$null_models$avg_path_length, res$observed$avg_path_length, "Average Path Length", "Path Length")
    safe_hist(res$null_models$modularity, res$observed$modularity, "Modularity", "Modularity Score")
    safe_hist(res$null_models$assortativity, res$observed$assortativity, "Assortativity Coefficient", "Assortativity",
              function() abline(v = 0, col = "gray", lty = 2))
    safe_hist(res$null_models$core_density, res$observed$core_density, "Max-core Density", "Density in Core")
    safe_hist(100 * res$null_models$core_size, 100 * res$observed$core_size, "Max-core Size", "% of Nodes in Core")
  }, height = 900, res = 96)
