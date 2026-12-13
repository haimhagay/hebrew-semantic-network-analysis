# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 7. Word Scores & Analysis --------------------------------------------
  # ===========================================================================

  # Author/document-level permutation p-values added to a word-score table.
  add_permutation <- function(res, parts, statistic, prior = "informative_scaled", prior_scale = 1000) {
    if (!isTRUE(input$usePermutation)) return(res)
    df <- finalData(); col <- input$wordClusterCol
    by_source <- isTruthy(col) && col %in% names(df)
    unitsA <- if (by_source) df[[col]][parts$idxA] else if (isTRUE(parts$paired)) df$.sna_source_row[parts$idxA] else paste0("A", parts$idxA)
    unitsB <- if (by_source) df[[col]][parts$idxB] else if (isTRUE(parts$paired)) df$.sna_source_row[parts$idxB] else paste0("B", parts$idxB)
    perm <- tryCatch(withProgress(message = "Permutation test...", value = 0,
      sna_permutation_scores(parts$dfmA, parts$dfmB, unitsA, unitsB, B = max(99, round(num_or(input$nPermutations, 999))),
        seed = 123, statistic = statistic, paired = isTRUE(parts$paired), prior = prior, prior_scale = prior_scale,
        min_units = max(1, round(num_or(input$permMinUnits, 5))),
        report_progress = function(step, detail = NULL) incProgress(step, detail = detail))),
      error = function(e) { showNotification(paste("Permutation test skipped:", conditionMessage(e)), type = "warning", duration = 12); NULL })
    if (is.null(perm)) return(res)
    k <- match(res$term, perm$term)
    res$p_perm <- perm$p_perm[k]; res$q_perm <- perm$q_perm[k]
    info <- attr(perm, "permutation"); info$unit <- if (by_source) col else if (isTRUE(parts$paired)) "row (paired)" else "document"
    attr(res, "permutation") <- info
    res
  }

  output$wordSourceWarning <- renderUI({
    if (isTruthy(input$wordClusterCol) || !isTRUE(input$compareMode %in% c("byLevels", "byColumns")) ||
        !isTRUE(input$weightMethod %in% c("logodds", "keyness"))) return(NULL)
    df <- finalData()
    if (identical(input$compareMode, "byLevels")) {
      req(input$groupColumn %in% names(df), input$levelA, input$levelB, input$levelA != input$levelB)
      rows <- which(df[[input$groupColumn]] %in% c(input$levelA, input$levelB))
    } else {
      req(input$colA, input$colB, input$colA != input$colB)
      rows <- seq_len(nrow(df))
    }
    msg <- sna_repeated_source_warning(df, input$authorColumn, input$wordClusterCol, rows,
                                       "Source / author ID and use a suitable permutation or bootstrap design")
    if (!is.null(msg)) div(class = "stale-banner", role = "status", msg)
  })

  wordScoreComputed <- eventReactive(input$calcWeights, {
    result <- (function() {
    dfm_all <- processed_dfm()
    shiny::validate(need(dfm_all, "Load data and choose the text column first."))

    if (input$compareMode == "single") {
      shiny::validate(need(!(input$weightMethod %in% c("logodds", "keyness")), "Log-odds and keyness are comparison methods. Please select a comparison mode or another scoring method."))
      if (input$weightMethod == "tfidf") { scores <- colMeans(quanteda::dfm_tfidf(dfm_all, scheme_tf = "prop"))  # same scheme as the comparison mode
      } else { freqs <- quanteda.textstats::textstat_frequency(dfm_all); scores <- freqs$frequency; names(scores) <- freqs$feature }
      return(tibble::tibble(term = names(scores), score = as.numeric(scores)) |> dplyr::arrange(dplyr::desc(score)))
    }

    get_group_dfm <- function() {
      if (input$compareMode == "byLevels") {
        shiny::validate(
          need(nzchar(input$groupColumn), "Please select a grouping column."), need(nzchar(input$levelA), "Please select a value for Group A."),
          need(nzchar(input$levelB), "Please select a value for Group B."), need(input$levelA != input$levelB, "Group A and Group B values must be different.")
        )
        # %in% (rather than ==) so NA values in the grouping column are simply
        # excluded instead of producing NA in the subset condition.
        idxA <- which(finalData()[[input$groupColumn]] %in% input$levelA)
        idxB <- which(finalData()[[input$groupColumn]] %in% input$levelB)
        list(nameA=input$levelA,nameB=input$levelB,dfmA=dfm_all[idxA,],dfmB=dfm_all[idxB,],idxA=idxA,idxB=idxB)
      } else {
        shiny::validate(
          need(nzchar(input$colA), "Please select text column for A."), need(nzchar(input$colB), "Please select text column for B."), need(input$colA != input$colB, "Columns A and B must be different.")
        )
        df <- finalData()
        # Same pipeline as the network: compounds are applied here too, and
        # empty rows are kept so both dfms stay row-aligned (paired bootstrap).
        dfmA <- make_dfm_processed(df[[input$colA]], mergeTable(), stopwordList(), input$dropHash, input$useIso, compoundList(), lowercase_enabled(), languageSettings(), sentencePadding())
        dfmB <- make_dfm_processed(df[[input$colB]], mergeTable(), stopwordList(), input$dropHash, input$useIso, compoundList(), lowercase_enabled(), languageSettings(), sentencePadding())
        list(nameA = input$colA, nameB = input$colB, dfmA = dfmA, dfmB = dfmB, paired = TRUE, idxA=seq_len(nrow(df)),idxB=seq_len(nrow(df)))
      }
    }

    parts <- get_group_dfm()
    shiny::validate(need(quanteda::ndoc(parts$dfmA) > 0, paste("No documents found for Group A:", parts$nameA)), need(quanteda::ndoc(parts$dfmB) > 0, paste("No documents found for Group B:", parts$nameB)))
    # Subsetting documents preserves the full vocabulary, including third groups.
    # Drop only unused columns so paired rows and source IDs remain aligned.
    countsA <- Matrix::colSums(parts$dfmA)
    countsB <- Matrix::colSums(parts$dfmB)
    shiny::validate(need(sum(countsA) > 0 && sum(countsB) > 0, sprintf(
      "Both groups need tokens. A: %d documents, %d tokens after processing. B: %d documents, %d tokens after processing.",
      length(parts$idxA), sum(countsA), length(parts$idxB), sum(countsB))))
    observed <- union(names(countsA)[countsA > 0], names(countsB)[countsB > 0])
    if (input$weightMethod %in% c("logodds", "keyness"))
      shiny::validate(need(length(observed) >= 2L, "At least two observed terms are required."))
    parts$dfmA <- quanteda::dfm_match(parts$dfmA, observed)
    parts$dfmB <- quanteda::dfm_match(parts$dfmB, observed)

    if (input$weightMethod == "logodds") {
      lor_prior <- if (isTruthy(input$lorPrior)) input$lorPrior else "informative_scaled"
      lor_scale <- num_or(input$lorPriorScale, 1000)
      res <- if (isTruthy(input$useBootstrapCI)) {
        withProgress(message = "Computing bootstrap confidence intervals...", value = 0, {
          compute_log_odds_with_ci(
            parts$dfmA, parts$dfmB,
            n_bootstrap = input$nBootstrap,
            conf_level = input$ciLevel,
            seed = 123,
            paired = isTRUE(parts$paired),
            prior = lor_prior,
            cluster_ids_A=if(isTruthy(input$wordClusterCol))as.character(finalData()[[input$wordClusterCol]][parts$idxA]) else NULL,
            cluster_ids_B=if(isTruthy(input$wordClusterCol))as.character(finalData()[[input$wordClusterCol]][parts$idxB]) else NULL,
            pair_ids_A=if(isTRUE(parts$paired))finalData()$.sna_source_row[parts$idxA] else NULL,
            pair_ids_B=if(isTRUE(parts$paired))finalData()$.sna_source_row[parts$idxB] else NULL,
            prior_policy=if(isTruthy(input$wordPriorPolicy))input$wordPriorPolicy else "reestimate",
            prior_scale = lor_scale,
            report_progress = function(step, detail = NULL) incProgress(step, detail = detail)
          )
        })
      } else {
        compute_log_odds(parts$dfmA, parts$dfmB, prior = lor_prior, prior_scale = lor_scale)
      }
      attr(res, "labels") <- c(parts$nameA, parts$nameB)
      attr(res, "prior") <- lor_prior
      return(add_permutation(res, parts, "logodds", lor_prior, lor_scale))
    }

    if (input$weightMethod == "keyness") {
      # Log-likelihood-ratio keyness (Dunning 1993; Rayson & Garside 2000),
      # signed (+ = associated with A), BH-FDR corrected, with Hardie's (2014)
      # log-ratio effect size (base 2, 0.5-smoothed relative frequencies).
      # Use the exact same implementation for observed and permuted scores.
      a <- as.numeric(Matrix::colSums(parts$dfmA))
      b <- as.numeric(Matrix::colSums(parts$dfmB))
      totA <- sum(a); totB <- sum(b)
      g2 <- as.numeric(sna_score_stat(matrix(a, 1), matrix(b, 1), totA, totB, "keyness"))
      p <- stats::pchisq(abs(g2), df = 1, lower.tail = FALSE)
      log_ratio <- log2(((a + 0.5) / totA) / ((b + 0.5) / totB))
      p_fdr <- stats::p.adjust(p, method = "BH")
      out <- tibble::tibble(term = observed, A = a, B = b,
                            delta = g2, log_ratio = log_ratio, p_value = p,
                            p_fdr = p_fdr, sig_fdr = p_fdr < 0.05) |> dplyr::arrange(dplyr::desc(abs(delta)))
      attr(out, "labels") <- c(parts$nameA, parts$nameB)
      attr(out, "kind") <- "keyness"
      return(add_permutation(out, parts, "keyness"))
    }

    if (input$weightMethod == "tfidf") {
      # A TRUE comparison: mean TF-IDF per group and their difference. IDF is
      # computed on the combined A+B corpus; scheme_tf = "prop" normalises by
      # document length so long documents don't dominate the group means.
      # (The old code silently returned ONLY Group A's mean.)
      dfmA2 <- parts$dfmA; dfmB2 <- parts$dfmB
      quanteda::docnames(dfmA2) <- paste0("A_", seq_len(quanteda::ndoc(dfmA2)))
      quanteda::docnames(dfmB2) <- paste0("B_", seq_len(quanteda::ndoc(dfmB2)))
      combined   <- rbind(dfmA2, dfmB2)
      tfidf_full <- quanteda::dfm_tfidf(combined, scheme_tf = "prop")
      nA    <- quanteda::ndoc(dfmA2)
      meanA <- colMeans(tfidf_full[seq_len(nA), , drop = FALSE])
      meanB <- colMeans(tfidf_full[nA + seq_len(quanteda::ndoc(dfmB2)), , drop = FALSE])
      out <- tibble::tibble(term = names(meanA), A = as.numeric(meanA), B = as.numeric(meanB),
                            delta = as.numeric(meanA - meanB)) |> dplyr::arrange(dplyr::desc(abs(delta)))
      attr(out, "labels") <- c(parts$nameA, parts$nameB)
      attr(out, "kind") <- "tfidf"
      return(out)
    }

    if (input$weightMethod == "freq") {
      all_terms <- union(quanteda::featnames(parts$dfmA), quanteda::featnames(parts$dfmB))
      # Index by name: missing terms become NA -> 0 (vocabularies differ).
      tfA <- Matrix::colSums(parts$dfmA)[all_terms]; tfB <- Matrix::colSums(parts$dfmB)[all_terms]
      tfA[is.na(tfA)] <- 0; tfB[is.na(tfB)] <- 0
      # Raw count differences favour whichever group simply has more tokens -
      # compare RATES per 1,000 tokens instead (raw counts still shown).
      totA <- sum(tfA); totB <- sum(tfB)
      rateA <- as.numeric(tfA) / totA * 1000; rateB <- as.numeric(tfB) / totB * 1000
      out <- tibble::tibble(term = all_terms, A = as.numeric(tfA), B = as.numeric(tfB),
                            rate_A = rateA, rate_B = rateB, delta = rateA - rateB) |>
        dplyr::arrange(dplyr::desc(abs(delta)))
      attr(out, "labels") <- c(parts$nameA, parts$nameB)
      attr(out, "kind") <- "freq_rate"
      return(out)
    }
    })()
    attr(result, "score_key") <- scoreKey()
    attr(result, "processing_key") <- processingKey()
    attr(result,"runtime") <- sna_runtime_manifest(packages=pkgs,code_paths=code_paths())
    result
  })

  wordScoreRun <- reactive(restore_or_compute("scores","calcWeights",wordScoreComputed))

  weightedTerms <- reactive({
    wt <- wordScoreRun(); req(wt)
    shiny::validate(need(identical(attr(wt, "score_key"), scoreKey()), "Data or scoring settings changed. Click Calculate to refresh word scores."))
    wt
  })
  output$scoresStaleWarning <- renderUI({
    wt <- tryCatch(wordScoreRun(), error = function(e) NULL)
    if (!is.null(wt) && !identical(attr(wt, "score_key"), scoreKey()))
      div(class = "stale-banner", "Data or scoring settings changed. Click Calculate; previous scores cannot be used or exported.")
  })

  output$wordFreqTable <- renderDT({
    wt <- weightedTerms(); req(wt)
    has_perm <- "q_perm" %in% names(wt)
    unit <- attr(wt, "permutation")$unit
    with_perm <- function(display_df) if (has_perm) {
      display_df[[paste0("Perm. p (", unit, ")")]] <- wt$p_perm
      display_df[[paste0("Perm. BH q (", unit, ")")]] <- wt$q_perm
      display_df
    } else display_df
    perm_fmt <- function(w) if (has_perm) DT::formatSignif(w, columns = paste0(c("Perm. p (", "Perm. BH q ("), unit, ")"), digits = 3) else w
    if (all(c("ci_lower", "ci_upper", "significant") %in% names(wt))) {
      display_df <- wt[, c("term", "logratio", "ci_lower", "ci_upper", "score", "significant", "p_fdr", "sig_fdr")]
      colnames(display_df) <- c("Term", "Log-odds ratio", "CI Lower", "CI Upper", "z", "Pointwise CI excludes 0", "Analytic BH p", "Analytic BH sig.")
      perm_fmt(DT::datatable(publicationTable(with_perm(display_df),"Term"), options = list(pageLength = 15), rownames = FALSE, selection = "single")) %>%
        DT::formatRound(columns = c("Log-odds ratio", "CI Lower", "CI Upper", "z"), digits = 3) %>%
        DT::formatStyle('Pointwise CI excludes 0', backgroundColor = DT::styleEqual(c(TRUE, FALSE), c('#90EE90', '#FFB6C6')))
    } else if (identical(attr(wt, "kind"), "keyness")) {
      display_df <- wt[, c("term","A","B","delta","log_ratio","p_fdr","sig_fdr")]
      colnames(display_df) <- c("Term","Count A","Count B","G² (signed)","Log-ratio (Hardie)","p (FDR)","Sig.")
      perm_fmt(DT::datatable(publicationTable(with_perm(display_df),"Term"), options = list(pageLength = 15), rownames = FALSE, selection = "single")) %>%
        DT::formatRound(columns = c("G² (signed)","Log-ratio (Hardie)"), digits = 2) %>%
        DT::formatSignif(columns = "p (FDR)", digits = 3) %>%
        DT::formatStyle('Sig.', backgroundColor = DT::styleEqual(c(TRUE, FALSE), c('#90EE90', '#FFB6C6')))
    } else if (all(c("rate_A","rate_B","delta") %in% names(wt))) {
      display_df <- wt[, c("term","A","B","rate_A","rate_B","delta")]
      colnames(display_df) <- c("Term","Count A","Count B","Rate A /1k","Rate B /1k","Rate diff /1k")
      perm_fmt(DT::datatable(publicationTable(with_perm(display_df),"Term"), options = list(pageLength = 15), rownames = FALSE, selection = "single")) %>%
        DT::formatRound(columns = c("Rate A /1k","Rate B /1k","Rate diff /1k"), digits = 2)
    } else if (all(c("A","B","delta") %in% names(wt))) { DT::datatable(publicationTable(wt[, c("term","A","B","delta")],"term"), options = list(pageLength = 15), rownames = FALSE, selection = "single") %>% DT::formatRound(columns = c("A","B","delta"), digits = 4)
    } else if (all(c("p_fdr", "sig_fdr") %in% names(wt))) {
      display_df <- wt[, c("term", "score", "logratio", "p_fdr", "sig_fdr")]
      colnames(display_df) <- c("Term", "Log-odds z", "Log-ratio", "p (FDR)", "Sig.")
      perm_fmt(DT::datatable(publicationTable(with_perm(display_df),"Term"), options = list(pageLength = 15), rownames = FALSE, selection = "single")) %>%
        DT::formatRound(columns = c("Log-odds z", "Log-ratio"), digits = 3) %>%
        DT::formatSignif(columns = "p (FDR)", digits = 3) %>%
        DT::formatStyle('Sig.', backgroundColor = DT::styleEqual(c(TRUE, FALSE), c('#90EE90', '#FFB6C6')))
    } else { DT::datatable(publicationTable(wt[, c("term","score")],"term"), options = list(pageLength = 15), rownames = FALSE, selection = "single") }
  }, server = TRUE)

  # Plots for Word Scores
  .color_fill <- function(v) v < 0
  publication_bar_theme <- function() {
    theme_classic(base_family = hebrew_font) +
      theme(
        axis.title.y = element_blank(),
        axis.title.x = element_text(size = 14, face = "plain", colour = "black"),
        axis.text.y  = element_text(size = 12.5, face = "plain", colour = "black"),
        axis.text.x  = element_text(size = 12, colour = "black"),
        axis.line.y  = element_blank(),
        axis.ticks.y = element_blank(),
        panel.border = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.background  = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(10, 20, 10, 10)
      )
  }
  # Actual group names for axis labels (falls back to generic A/B). Read the
  # attribute BEFORE any dplyr manipulation, which strips attributes.
  group_labels <- function(df) {
    grp <- attr(df, "labels")
    if (!is.null(grp) && length(grp) == 2) as.character(grp) else c("Group A", "Group B")
  }
  # Y-axis label for A/B difference plots, by the kind of comparison
  delta_ylab <- function(df, grp) {
    kind <- attr(df, "kind")
    if (identical(kind, "tfidf")) paste0("TF-IDF difference (", grp[1], " - ", grp[2], ")")
    else if (identical(kind, "keyness")) paste0("Log-likelihood G² (signed: + favours ", grp[1], ", - favours ", grp[2], ")")
    else paste0("Rate difference per 1,000 tokens (", grp[1], " - ", grp[2], ")")
  }
  # Shared log-odds bar chart. Without CI it plots the z-score; with bootstrap
  # CI it plots the log-odds RATIO (the CI's estimand) with error bars.
  logodds_bar_plot <- function(dfp, ylab) {
    has_ci <- all(c("ci_lower", "ci_upper") %in% names(dfp))
    if (has_ci) {
      dfp$term <- reorder(dfp$term, dfp$logratio)
      ylab <- sub("^Log-odds z", "Log-odds ratio (bootstrap CI)", ylab)
      p <- ggplot(dfp, aes(term, logratio, fill = .color_fill(logratio))) +
        geom_col(show.legend = FALSE, width = 0.8) +
        geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                      width = 0.25, colour = "grey30", linewidth = 0.4)
    } else {
      p <- ggplot(dfp, aes(term, score, fill = .color_fill(score))) +
        geom_col(show.legend = FALSE, width = 0.8)
    }
    p + coord_flip() +
      scale_x_discrete(labels = publicationPlotLabels) +
      labs(x = NULL, y = ylab) +
      scale_fill_manual(values = c(`FALSE` = "#1f9ebc", `TRUE` = "#d95f5f")) +
      scale_y_continuous(expand = expansion(mult = c(0.03, 0.03)))
  }
  # One builder for the on-screen plot, the second panel and the PNG export,
  # so they always show the same selection. balanced = TRUE takes the N
  # strongest words from EACH side. With bootstrap CIs the bars show the
  # log-odds ratio, so words are also selected by |log-odds ratio|.
  word_score_plot <- function(df, topN, balanced = FALSE) {
    grp <- group_labels(df)
    pick <- function(d, value) {
      if (balanced) d |> dplyr::mutate(.side = .data[[value]] >= 0) |> dplyr::group_by(.side) |>
        dplyr::slice_max(abs(.data[[value]]), n = topN, with_ties = FALSE) |> dplyr::ungroup()
      else d |> dplyr::slice_max(abs(.data[[value]]), n = topN, with_ties = FALSE)
    }
    if (input$weightMethod == "logodds") {
      value <- if (all(c("ci_lower", "ci_upper") %in% names(df))) "logratio" else "score"
      dfp <- pick(df, value) |> dplyr::mutate(term = reorder(term, .data[[value]]))
      return(logodds_bar_plot(dfp, paste0("Log-odds z (", grp[1], " / ", grp[2], ")")))
    }
    if ("delta" %in% names(df)) {
      dfp <- pick(df, "delta") |> dplyr::mutate(term = reorder(term, delta))
      return(ggplot(dfp, aes(term, delta, fill = .color_fill(delta))) +
        geom_col(show.legend = FALSE, width = 0.8) + coord_flip() +
        scale_x_discrete(labels = publicationPlotLabels) +
        labs(x = NULL, y = delta_ylab(df, grp)) +
        scale_fill_manual(values = c(`FALSE` = "#1f9ebc", `TRUE` = "#d95f5f")) +
        scale_y_continuous(expand = expansion(mult = c(0.03, 0.03))))
    }
    dfp <- df |> dplyr::slice_max(score, n = topN, with_ties = FALSE) |> dplyr::mutate(term = reorder(term, score))
    ggplot(dfp, aes(term, score)) + geom_col(fill = "#1f9ebc", width = 0.8) + coord_flip() +
      scale_x_discrete(labels = publicationPlotLabels) +
      labs(x = NULL, y = ifelse(input$weightMethod == "tfidf", "TF-IDF Score", "Frequency")) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.01)))
  }
  word_plot_n <- function() max(1, as.integer(num_or(input$topN, 20)))
  output$weightPlot <- renderPlot({
    df <- weightedTerms(); req(nrow(df) > 0)
    word_score_plot(df, word_plot_n(), balanced = isTRUE(input$balancedTop)) + publication_bar_theme()
  }, res = 96)
  # "Show both plots": the second panel shows the other selection.
  output$weightPlotBalanced <- renderPlot({
    req(isTRUE(input$showBothTop)); df <- weightedTerms(); req(nrow(df) > 0)
    if (!(input$weightMethod == "logodds" || "delta" %in% names(df))) return(NULL)   # single-corpus scores have no sides
    word_score_plot(df, word_plot_n(), balanced = !isTRUE(input$balancedTop)) + publication_bar_theme()
  }, res = 96)
  output$exportWeightsPlot <- downloadHandler(
    filename = function() paste0("word_scores_", Sys.Date(), ".png"),
    content = function(f) {
      df <- weightedTerms(); req(nrow(df) > 0)
      p <- word_score_plot(df, word_plot_n(), balanced = isTRUE(input$balancedTop)) + publication_bar_theme()
      ggsave(filename = f, plot = p, width = 9, height = 7, dpi = 600, bg = "white", device = quartz_png)
    },
    contentType = "image/png"
  )
  output$exportWeights <- downloadHandler(filename = function(){paste0("word_scores_",Sys.Date(),".csv")}, content = function(f){sna_write_csv(publicationTable(weightedTerms(),"term"), f)})

  # Contexts come from the exact comparison columns/rows. We deliberately show
  # full original source beside processed hits instead of inventing span alignment.
  wordContext <- reactive({
    wt <- weightedTerms(); sel <- input$wordFreqTable_rows_selected
    req(length(sel)==1,sel>=1,sel<=nrow(wt)); term <- wt$term[sel]
    df <- finalData(); mode<-input$compareMode; side<-input$kwicSide
    if(!isTruthy(side))side<-"both"
    window <- num_or(input$kwicWindow,5)
    if (mode != "byColumns") {
      # The corpus is already tokenized (processed_tokens, one document per
      # retained row, in row order): slice it instead of re-tokenizing.
      tok_all <- processed_tokens()
      sides <- if (mode == "byLevels") list(A = which(df[[input$groupColumn]] %in% input$levelA),
                                             B = which(df[[input$groupColumn]] %in% input$levelB))
               else list(Corpus = seq_len(nrow(df)))
      if (mode != "single" && side != "both") sides <- sides[side]
      return(do.call(dplyr::bind_rows, lapply(names(sides), function(label) {
        idx <- sides[[label]]
        sna_context_table(tok_all[idx], df[idx, , drop = FALSE], input$selectedColumn, term, window, label)
      })))
    }
    sources <- list(A=list(data=df,col=input$colA),B=list(data=df,col=input$colB))
    if(side!="both")sources<-sources[side]
    do.call(dplyr::bind_rows,lapply(names(sources),function(label){
      x<-sources[[label]]; tok<-make_tokens_processed(x$data[[x$col]],mergeTable(),stopwordList(),input$dropHash,input$useIso,
        compoundList(),lowercase_enabled(),languageSettings(),sentencePadding())
      sna_context_table(tok,x$data,x$col,term,window,label)
    }))
  })

  output$kwicTable <- renderDT({
    x<-wordContext(); shiny::validate(need(nrow(x)>0,"No processed occurrences in the selected comparison side."))
    DT::datatable(x,options=list(pageLength=10,scrollX=TRUE),rownames=FALSE,escape=TRUE)
  },server=TRUE)
