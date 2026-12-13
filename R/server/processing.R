# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 6. Text Processing (Tokens & DFM) ------------------------------------
  # ===========================================================================

  lowercase_enabled <- function() !identical(input$lowercaseText, FALSE)
  # Support projects that store negation as a single checkbox.
  negation_mode <- function() {
    m <- input$negationMode
    if (isTruthy(m)) m else if (isTRUE(input$preserveNegation)) "keep" else "remove"
  }
  languageSettings <- reactive(sna_language_config(list(
    language=if(isTruthy(input$textLanguage))input$textLanguage else "he", use_builtin=isTRUE(input$useIso),
    lowercase=lowercase_enabled(),
    protected_terms=if (isTruthy(input$protectedTerms)) unique(stringi::stri_split_regex(input$protectedTerms, "[,\\s]+", omit_empty=TRUE)[[1]]) else character(),
    complex_negation=identical(negation_mode(),"attach") && isTRUE(input$complexNegation),
    preserve_negation=negation_mode() %in% c("keep","attach"), attach_negation=identical(negation_mode(),"attach"),
    normalize_quotes=isTRUE(input$normalizeHebrewQuotes),normalize_maqaf=isTRUE(input$normalizeMaqaf),strip_niqqud=isTRUE(input$stripNiqqud),
    remove_numbers=!identical(input$removeNumbers,FALSE),remove_symbols=!identical(input$removeSymbols,FALSE),
    remove_url=!identical(input$removeUrls,FALSE),repair_url_fragments=!identical(input$repairUrls,FALSE),remove_hashtags=isTRUE(input$dropHash)||isTRUE(input$removeHashtags),
    remove_mentions=isTRUE(input$dropHash)||isTRUE(input$removeMentions))))
  sentencePadding <- reactive(if(isTRUE(input$sentenceBoundary)) max(1,num_or(input$contextWindow,3)) else 0)
  effectiveStopwords <- reactive(sna_effective_stopwords(stopwordList(),languageSettings()))
  processed_tokens <- reactive({
    current_df <- finalData(); current_col <- input$selectedColumn
    req(current_df, isTruthy(current_col), current_col %in% names(current_df))
    corp <- sna_corpus_from_data(current_df, current_col)
    quanteda::docnames(corp) <- as.character(seq_len(nrow(current_df)))
    quanteda::docvars(corp, "row_id") <- seq_len(nrow(current_df))
    make_tokens_processed(corp, mergeTable(), stopwordList(), isTRUE(input$dropHash),
                           isTRUE(input$useIso), compoundList(), lowercase_enabled(), languageSettings(), sentencePadding())
  })
  processed_dfm <- reactive(dfm_from_tokens(processed_tokens()))

  # A content fingerprint, independent of reactive scheduling/observer order.
  processingKey <- reactive({
    # A round-trip may change automatic row names into explicit integers.
    # Row positions matter to sequential mappings, their row names do not.
    mappings <- mergeTable()
    if (is.data.frame(mappings)) rownames(mappings) <- NULL
    digest::digest(list(data = finalData(), column = input$selectedColumn,
                        merge = mappings, stopwords = stopwordList(), compounds = compoundList(),
                        language=languageSettings(), effective_stopwords=effectiveStopwords()$words, sentence_padding=sentencePadding()), algo = "sha256")
  })
  scoreKey <- reactive({
    ids <- c("compareMode", "weightMethod", "groupColumn", "levelA", "levelB",
             "colA", "colB", "lorPrior", "useBootstrapCI", "nBootstrap", "ciLevel", "wordClusterCol", "wordPriorPolicy")
    # Comparison scores saved before the vocabulary and G² fixes must be recomputed.
    if (identical(input$lorPrior, "informative_scaled")) ids <- c(ids, "lorPriorScale")
    if (isTRUE(input$usePermutation) && input$weightMethod %in% c("logodds", "keyness")) ids <- c(ids, "usePermutation", "nPermutations", "permMinUnits")
    key <- list(processingKey(), lapply(ids, function(id) input[[id]]))
    if (!identical(input$compareMode, "single")) key$comparison_version <- 2L
    digest::digest(key, algo = "sha256")
  })
