# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 8. Stopwords & Merge Operations --------------------------------------
  # ===========================================================================

  output$finalStopwordsTable <- renderDT({ DT::datatable(data.frame(Stopword = stopwordList()), selection = "single", rownames = FALSE) }, server = FALSE)
  observeEvent(input$addStopword, {
    nw <- stringr::str_split(input$newStopword, ",")[[1]] |> stringr::str_trim()
    nw <- nw[nw != ""]
    before <- length(stopwordList())
    stopwordList(unique(c(stopwordList(), nw)))
    added <- length(stopwordList()) - before
    if (added > 0) showNotification(paste(added, "stopword(s) added - analyses will use the updated list."), type = "message")
    updateTextInput(session, "newStopword", value = "")
  })
  observeEvent(input$removeStopword, { sel <- input$finalStopwordsTable_rows_selected; if(length(sel)) stopwordList(stopwordList()[-sel]) })
  observeEvent(input$uploadStopwords, {
    req(input$uploadStopwords)
    sw <- tryCatch(read_utf8(input$uploadStopwords$datapath, TRUE),
                   error = function(e) { showNotification(e$message, type = "error"); NULL })
    if (is.null(sw)) return()
    col <- if ("Stopword" %in% names(sw)) "Stopword" else names(sw)[1]
    new_sw <- as.character(sw[[col]])
    new_sw <- stringr::str_trim(new_sw); new_sw <- new_sw[!is.na(new_sw) & new_sw != ""]
    if (length(new_sw) == 0) { showNotification("No stopwords found in the uploaded file.", type = "error"); return() }
    stopwordList(unique(c(stopwordList(), new_sw)))
    showNotification(paste(length(new_sw), "stopwords loaded from column:", col), type = "message")
  })
  output$exportStopwords <- downloadHandler(filename = function(){paste0("effective_stopwords_",Sys.Date(),".csv")}, content = function(f){sna_write_csv(effectiveStopwords()$audit, f)})
  output$effectiveStopwordsTable <- renderDT(DT::datatable(effectiveStopwords()$audit,options=list(pageLength=10),rownames=FALSE))

  # Refreshed by the button and automatically after a quick action, so the
  # table (and its row selection) never refers to an outdated vocabulary.
  freqRefresh <- reactiveVal(0)
  frequencyRun <- eventReactive(list(input$showFreqTable, freqRefresh()), {
    dfm_obj<-processed_dfm()
    shiny::validate(need(quanteda::nfeat(dfm_obj)>0,"No terms to display. Please process data first."))
    out<-quanteda.textstats::textstat_frequency(dfm_obj)[,c("feature","frequency")]
    attr(out,"processing_key")<-processingKey();out
  },ignoreInit=TRUE)
  frequencyData <- reactive({
    out<-frequencyRun();req(out)
    shiny::validate(need(identical(attr(out,"processing_key"),processingKey()),"Processing changed. Update the frequency table before editing labels."))
    out
  })
  frequencyPublication <- reactive({
    f<-frequencyData();req(f);m<-publicationLabels()
    labels<-m$Label[match(f$feature,m$Original)];labels[is.na(labels)]<-""
    data.frame(Original=f$feature,English_label=labels,Frequency=f$frequency)
  })
  output$mergeFreqTable <- renderDT({
    DT::datatable(frequencyPublication(),options=list(pageLength=15,searchDelay=500,scrollX=TRUE),
      rownames=FALSE,selection="multiple",editable=list(target="cell",disable=list(columns=c(0,2))))
  },server=TRUE)
  selectedFreqTerms <- function() {
    sel <- input$mergeFreqTable_rows_selected; f <- tryCatch(frequencyData(), error = function(e) NULL)
    if (is.null(f) || !length(sel)) { showNotification("Select one or more rows in the frequency table first.", type = "warning"); return(NULL) }
    f[sel[sel >= 1 & sel <= nrow(f)], , drop = FALSE]
  }
  # ---- Hebrew morphology suggestions -----------------------------------------
  morphCandidates <- reactiveVal(NULL)
  morph_model_dir <- file.path(getwd(), "models")
  observeEvent(input$downloadMorphModel, {
    tryCatch({
      withProgress(message = "Downloading the Hebrew UDPipe model...", value = .5, sna_udpipe_model(morph_model_dir, download = TRUE))
      showNotification(paste("Model ready in", morph_model_dir), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
  })
  observeEvent(input$suggestMorph, {
    dfm_obj <- tryCatch(processed_dfm(), error = function(e) NULL)
    if (is.null(dfm_obj) || !quanteda::nfeat(dfm_obj)) { showNotification("Load data and choose the text column first.", type = "warning"); return() }
    fq <- quanteda.textstats::textstat_frequency(dfm_obj)
    method <- if (isTruthy(input$morphMethod)) input$morphMethod else "segment"
    tryCatch(withProgress(message = "Checking word forms...", value = .3, {
      pc <- sna_prefix_candidates(fq$feature, fq$frequency, min_stem_chars = num_or(input$morphMinStemChars, 3),
                                  min_stem_freq = num_or(input$morphMinStemFreq, 2))
      uc <- NULL; unsplit <- character()
      if (method != "corpus") {
        model <- sna_udpipe_model(morph_model_dir, download = FALSE)
        incProgress(.3, detail = "UDPipe")
        uc <- sna_udpipe_candidates(fq$feature, fq$frequency, model, mode = method,
                                    min_stem_chars = num_or(input$morphMinStemChars, 3))
        unsplit <- attr(uc, "unsplit")
      }
      out <- sna_combine_morph(pc, uc, existing = mergeTable()$Original, unsplit = unsplit)
      attr(out, "n_types") <- nrow(fq); attr(out, "processing_key") <- processingKey()
      morphCandidates(out)
    }), error = function(e) showNotification(paste(conditionMessage(e),
          if (method != "corpus") "Use 'Download Hebrew UDPipe model' first, or choose 'Corpus evidence only'." else ""),
          type = "error", duration = 12))
  })
  output$morphSummary <- renderUI({
    x <- morphCandidates(); req(x)
    if (!nrow(x)) return(p("No candidate merges found."))
    hi <- x$Confidence %in% c("high", "very high")
    div(class = "text-muted", sprintf("Of %d suggestions, %d have support from both methods. In total, %d forms are rated high or very high. Select a row to read the original text before adding a rule.",
        nrow(x), sum(x$Confidence == "very high"), sum(hi)))
  })
  selectedMorph <- reactive({
    x <- morphCandidates()
    sel <- input$morphTable_rows_selected
    req(length(sel), nrow(x), all(sel %in% seq_len(nrow(x))))
    shiny::validate(need(identical(attr(x, "processing_key"), processingKey()),
                         "Processing changed. Run Suggest merges again."))
    x[sel, , drop = FALSE]
  })
  output$morphPreviewPicker <- renderUI({
    choices <- selectedMorph()$Original
    current <- isolate(input$morphPreviewTerm)
    selectInput("morphPreviewTerm", "Review original documents", choices,
                selected = if (isTruthy(current) && current %in% choices) current else choices[1])
  })
  output$morphPreview <- renderUI({
    selected <- selectedMorph()
    i <- match(input$morphPreviewTerm, selected$Original)
    if (!length(i) || is.na(i)) i <- 1L
    d <- processed_dfm()
    data <- finalData()
    examples <- function(term, label) {
      col <- match(term, quanteda::featnames(d))
      ids <- if (!is.na(col)) head(which(as.numeric(d[, col]) > 0), 4L) else integer()
      div(strong(label, " ", tags$bdi(term)),
          if (!length(ids)) p("No occurrences in the processed vocabulary."),
          lapply(ids, function(j) {
            id <- if (".sna_source_row" %in% names(data)) data$.sna_source_row[j] else j
            div(tags$small(class = "text-muted", paste("Row", id)),
                p(dir = "auto", style = "max-height:9em; overflow:auto; overflow-wrap:anywhere;",
                  as.character(data[[input$selectedColumn]][j])))
          }))
    }
    div(p("Up to four source rows per form, matched after processing."),
        fluidRow(column(6, examples(selected$Original[i], "Original")),
                 column(6, examples(selected$Suggested[i], "Suggested"))))
  })
  output$morphTable <- renderDT({
    x <- morphCandidates(); req(x, nrow(x) > 0)
    DT::datatable(x, rownames = FALSE, escape = TRUE, filter = "top",
                  selection = list(mode = "multiple", selected = NULL),   # nothing is accepted unseen
                  options = list(pageLength = 15, scrollX = TRUE)) |>
      DT::formatStyle("Confidence", backgroundColor = DT::styleEqual(c("very high", "high", "check"), c("#c5ebe2", "#e7f6f2", "#fff7e6")))
  }, server = TRUE)
  morphProxy <- DT::dataTableProxy("morphTable")
  observeEvent(input$selectMorphAgreement, {
    x <- morphCandidates(); req(x)
    DT::selectRows(morphProxy, which(x$Confidence == "very high"))
  })
  observeEvent(input$selectMorphHigh, {
    x <- morphCandidates(); req(x)
    DT::selectRows(morphProxy, which(x$Confidence %in% c("high", "very high")))
  })
  observeEvent(input$clearMorphSelection, DT::selectRows(morphProxy, NULL))
  observeEvent(input$acceptMorph, {
    x <- morphCandidates(); sel <- input$morphTable_rows_selected
    if (is.null(x) || !length(sel) || !all(sel %in% seq_len(nrow(x)))) { showNotification("Select suggestions to accept.", type = "warning"); return() }
    if (!identical(attr(x, "processing_key"), processingKey())) {
      showNotification("Processing changed since these suggestions were made. Click 'Suggest merges' again.", type = "warning"); return() }
    acc <- x[sel, , drop = FALSE]
    ok <- vapply(seq_len(nrow(acc)), function(i) is.null(tryCatch(
      normalize_mappings(data.frame(Original = acc$Original[i], Replacement = acc$Suggested[i]), lowercase_enabled()),
      error = function(e) NULL)) == FALSE, logical(1))
    if (any(!ok)) showNotification(sprintf("%d suggestion(s) skipped: not valid as mappings (e.g. %s).", sum(!ok), acc$Original[!ok][1]), type = "warning", duration = 10)
    acc <- acc[ok, , drop = FALSE]
    if (!nrow(acc)) return()
    tryCatch({
      tbl <- mergeTable()
      tbl <- rbind(tbl[!tbl$Original %in% acc$Original, , drop = FALSE],
                   data.frame(Original = acc$Original, Replacement = acc$Suggested))
      normalize_mappings(tbl, lowercase_enabled())
      mergeTable(tbl); freqRefresh(freqRefresh() + 1)
      remaining <- x[-sel, , drop = FALSE]
      remaining <- remaining[!remaining$Original %in% acc$Original, , drop = FALSE]
      attributes(remaining)[c("n_types", "processing_key")] <- list(attr(x, "n_types"), processingKey())
      morphCandidates(remaining)
      showNotification(sprintf("%d mapping(s) added. They apply to every analysis and are saved with the project.", nrow(acc)), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$freqToStopwords, {
    f <- selectedFreqTerms(); req(f)
    before <- length(stopwordList())
    stopwordList(unique(c(stopwordList(), as.character(f$feature))))
    freqRefresh(freqRefresh() + 1)
    showNotification(sprintf("%d term(s) added to the stopword list.", length(stopwordList()) - before), type = "message")
  })
  observeEvent(input$freqMergeSelected, {
    f <- selectedFreqTerms(); req(f)
    if (nrow(f) < 2) { showNotification("Select at least two variants to merge.", type = "warning"); return() }
    f <- f[order(-f$frequency, f$feature), , drop = FALSE]
    target <- as.character(f$feature[1]); variants <- as.character(f$feature[-1])
    tryCatch({
      tbl <- mergeTable()
      tbl <- tbl[!tbl$Original %in% variants, , drop = FALSE]
      tbl <- rbind(tbl, data.frame(Original = variants, Replacement = target))
      normalize_mappings(tbl, lowercase_enabled())
      mergeTable(tbl)
      freqRefresh(freqRefresh() + 1)
      showNotification(sprintf("Merged %d variant(s) into '%s'.", length(variants), target), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })
  observeEvent(input$mergeFreqTable_cell_edit,{
    tryCatch({
      edit<-input$mergeFreqTable_cell_edit;f<-frequencyData()
      if(length(edit$row)!=1 || !is.finite(edit$row) || edit$row!=as.integer(edit$row) ||
         edit$row<1 || edit$row>nrow(f) || !identical(as.integer(edit$col),1L))stop("Only the English label cell can be edited.")
      publicationLabels(sna_set_label(publicationLabels(),f$feature[edit$row],edit$value))
    },error=function(e)showNotification(conditionMessage(e),type="error"))
  })
  observeEvent(input$uploadLabels,{
    tryCatch({
      m<-read_utf8(input$uploadLabels$datapath,TRUE)
      if(!all(c("Original","Label")%in%names(m)))stop("CSV needs Original and Label columns.")
      m<-as.data.frame(m[,c("Original","Label")]);sna_validate_labels(m)
      publicationLabels(m)
    },error=function(e)showNotification(conditionMessage(e),type="error"))
  })
  output$exportFrequency<-downloadHandler(filename=function()paste0("frequencies_",Sys.Date(),".csv"),
    content=function(f){x<-frequencyPublication();x$Display_label<-publicationTerms(x$Original);sna_write_csv(x, f)})
  output$exportLabels<-downloadHandler(filename=function()paste0("publication_labels_",Sys.Date(),".csv"),
    content=function(f)sna_write_csv(publicationLabels(), f))

  output$corpusStatsSummary <- renderUI({
    req(frequencyData()); freq_table <- frequencyData()
    wellPanel(style = "margin-top: 15px; background-color: #f9f9f9;", h4(style = "margin-top:0;", "Corpus Statistics"),
              tags$div(style = "display:flex; justify-content: space-around; font-size: 1.2em;",
                       tags$div(strong("Total Words (Tokens): "), prettyNum(sum(freq_table$frequency), big.mark = ",")),
                       tags$div(strong("Unique Terms (Types): "), prettyNum(nrow(freq_table), big.mark = ","))))
  })

  output$mergeTableDisplay <- renderDT({ DT::datatable(mergeTable(), selection = "single", rownames = FALSE) }, server = FALSE)
  observeEvent(input$addMapping, {
    if(stringr::str_trim(input$originalWord) == "") return()
    tbl <- mergeTable()
    new <- data.frame(Original = stringr::str_trim(input$originalWord), Replacement = stringr::str_trim(input$replacementWord))
    i <- match(new$Original, tbl$Original); if(is.na(i)) tbl <- rbind(tbl, new) else tbl[i,] <- new
    # Validate like every other route into the mapping table: an invalid entry
    # would otherwise break processing in every tab.
    ok <- tryCatch({ normalize_mappings(tbl, lowercase_enabled()); TRUE },
                   error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); FALSE })
    if (!ok) return()
    mergeTable(tbl); updateTextInput(session, "originalWord", value = ""); updateTextInput(session, "replacementWord", value = "")
  })
  observeEvent(input$removeMapping, { sel <- input$mergeTableDisplay_rows_selected; if(length(sel)) mergeTable(mergeTable()[-sel,]) })
  observeEvent(input$uploadMergeMappings, {
    req(input$uploadMergeMappings)
    tryCatch({
      mp <- read_utf8(input$uploadMergeMappings$datapath, TRUE)
      if (!all(c("Original", "Replacement") %in% names(mp))) stop("CSV file must have 'Original' and 'Replacement' columns.")
      mp_clean <- mp[, c("Original", "Replacement")]
      mp_clean$Replacement[is.na(mp_clean$Replacement) | mp_clean$Replacement == "NA"] <- ""
      normalize_mappings(mp_clean, lowercase_enabled())
      mergeTable(unique(mp_clean)); showNotification("Merge table replaced successfully!", type = "message")
    }, error = function(e) showNotification(e$message, type = "error"))
  })

  # ---- Collocation detection & compounding ----------------------------------
  observeEvent(input$detectColloc, {
    tok <- processed_tokens()
    req(tok)
    withProgress(message = "Detecting collocations...", value = 0.5, {
      # Padding tokens are KEPT: they mark where stopwords/merged terms were
      # removed, so no false collocation can form across a removed word
      # (quanteda's own recommendation for textstat_collocations).
      tc <- tryCatch(
        quanteda.textstats::textstat_collocations(
          tok, size = 2, min_count = max(2, input$collocMinCount)),
        error = function(e) NULL)
    })
    if (is.null(tc) || nrow(tc) == 0) {
      collocResults(NULL)
      showNotification("No collocations found at this minimum frequency.", type = "warning")
    } else {
      tc <- tc[order(-tc$z), c("collocation", "count", "lambda", "z")]
      collocResults(head(tc, 300))
    }
  })
  output$collocResultsTable <- renderDT({
    req(collocResults())
    DT::datatable(collocResults(), options = list(pageLength = 10, scrollX = TRUE),
                  rownames = FALSE, selection = "multiple") |>
      DT::formatRound(columns = c("lambda", "z"), digits = 2)
  }, server = TRUE)
  observeEvent(input$addManualPhrase, {
    phrase <- stringr::str_squish(input$manualPhrase)
    if (!isTruthy(phrase) || !grepl(" ", phrase, fixed = TRUE)) {
      showNotification("Enter at least two words separated by spaces.", type = "warning")
      return()
    }
    compoundList(unique(c(compoundList(), phrase)))
    updateTextInput(session, "manualPhrase", value = "")
  })
  observeEvent(input$addColloc, {
    sel <- input$collocResultsTable_rows_selected
    req(length(sel) > 0, collocResults())
    new_cmp <- as.character(collocResults()$collocation[sel])
    compoundList(unique(c(compoundList(), new_cmp)))
    showNotification(paste(length(new_cmp), "expression(s) will be treated as single tokens."), type = "message")
  })
  observeEvent(input$removeColloc, {
    sel <- input$compoundListTable_rows_selected
    if (length(sel)) compoundList(compoundList()[-sel])
  })
  output$compoundListTable <- renderDT({
    req(length(compoundList()) > 0)
    DT::datatable(data.frame(`Compound expression` = compoundList(), check.names = FALSE),
                  options = list(pageLength = 5, dom = 'tip'), rownames = FALSE, selection = "single")
  }, server = FALSE)
  output$exportMerge <- downloadHandler(filename = function(){paste0("merge_",Sys.Date(),".csv")}, content = function(f){
    mp <- mergeTable()
    mp$Replacement[is.na(mp$Replacement) | mp$Replacement == "NA"] <- ""
    sna_write_csv(mp, f, na = "")
  })
