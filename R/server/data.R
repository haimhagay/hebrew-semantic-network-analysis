# Part of the Shiny server. Sourced inside server() with local = TRUE (see app.R),
# in the order listed there; uses input/output/session and objects from earlier parts.

  # ===========================================================================
  # ---- 4. Reactive Values & Data Loading ------------------------------------
  # ===========================================================================

  importInfo <- reactiveVal(list())
  restoredProject <- reactiveVal(NULL)
  restoredButtons <- reactiveVal(list())
  # Each successful source change starts a new set of analyses. A cached
  # eventReactive value belongs to the previous corpus until its next click.
  snapshotButtons <- function() {
    buttons <- c("buildNetwork","calcWeights","runValidation","runSensitivity","runNetBootstrap",
                 "runTemporal","runCompare","runCS","runResolution")
    restoredButtons(setNames(lapply(buttons, function(id) input[[id]]), buttons))
  }
  restore_or_compute <- function(name,button,compute) {
    p<-restoredProject()
    baseline <- restoredButtons()
    if (button %in% names(baseline) && identical(input[[button]], baseline[[button]]))
      return(if (is.null(p)) NULL else p$analysis[[name]])
    compute()
  }
  loadProject <- function(p) {
    sna_validate_project(p)
    # Older projects may have used fewer than five tests when a metric was NA.
    raw_p <- p$analysis$validation$p_values
    if (all(sna_null_metrics %in% names(raw_p)))
      p$analysis$validation$p_adjusted <- sna_null_holm(raw_p)
    values <- sna_persistent_inputs(p$inputs)
    if (is.null(values$protectedTerms)) values$protectedTerms <- ""
    if (is.null(values$compareCommunityMethods)) values$compareCommunityMethods <- FALSE
    if (is.null(values$compareCommunityFits)) values$compareCommunityFits <- FALSE
    if (is.null(values$complexNegation)) values$complexNegation <- FALSE
    if(!is.null(values$preserveNegation) && is.null(values$negationMode))
      values$negationMode <- if(isTRUE(values$preserveNegation)) "keep" else "remove"
    for(id in c("edgeWeightMethod","nodeSizeMetric"))
      restoredDefaults[[id]]<-if(!is.null(values[[id]]) && !identical(values[[id]],liveInput[[id]])) list(value=values[[id]]) else NULL
    for(id in names(reactiveValuesToList(inputOverrides))) inputOverrides[[id]]<-NULL
    for(id in names(values)){inputBaseline[[id]]<-liveInput[[id]];inputOverrides[[id]]<-list(value=values[[id]])}
    snapshotButtons()
    restoredProject(p); savedData(NULL); csvData(p$raw_data); importInfo(p$import)
    stopwordList(p$processing$stopwords);mergeTable(p$processing$merge_mappings);compoundList(p$processing$compounds)
    publicationLabels(if(is.null(p$processing$publication_labels))data.frame(Original=character(),Label=character()) else p$processing$publication_labels)
    for(id in names(values))session$sendInputMessage(id,list(value=values[[id]]))
    for(id in c("authorColumn","cmpUnitCol","csUnitCol")) defaultPending[[id]] <- FALSE
    dataError(NULL)
  }
  dataError        <- reactiveVal(NULL)
  csvData          <- reactiveVal(NULL)
  savedData        <- reactiveVal(NULL)
  stopwordList     <- reactiveVal(character())
  mergeTable       <- reactiveVal(data.frame(Original = character(), Replacement = character()))
  compoundList     <- reactiveVal(character())   # multi-word expressions, e.g. "tel aviv"
  publicationLabels <- reactiveVal(data.frame(Original=character(),Label=character()))
  activeLabels <- reactive(if(identical(input$usePublicationLabels,FALSE))data.frame(Original=character(),Label=character()) else publicationLabels())
  publicationTerms <- function(x) sna_publication_labels(x,activeLabels())
  publicationPlotLabels <- function(x) fix_rtl(publicationTerms(x))
  publicationTable <- function(x,column) { x$Label<-publicationTerms(x[[column]]);x }
  publicationEdges <- function(x) {
    labels<-publicationTerms(c(x$from,x$to))
    x$from_label<-head(labels,nrow(x));x$to_label<-tail(labels,nrow(x));x
  }
  collocResults    <- reactiveVal(NULL)          # last collocation-detection table

  observeEvent(input$loadSample, {
    # Avoid replacing a working project with demonstration data.
    if (!is.null(isolate(finalData_raw()))) return()
    df <- demo_corpus()
    savedData(NULL); dataError(NULL); csvData(df)
    for (id in c("authorColumn", "cmpUnitCol", "csUnitCol")) defaultPending[[id]] <- TRUE
    importInfo(list(filename = "Hebrew sample", extension = "synthetic", encoding = "UTF-8",
      doc_unit = "rows", rows = nrow(df), synthetic = TRUE))
    session$sendCustomMessage("sourceReady", TRUE)
  })

  observeEvent(input$datafile, {
    # Parse and fingerprint the candidate before changing any active state.
    tryCatch({
      if (!isTRUE(input$datafile$size > 0) || !isTruthy(input$datafile$datapath))
        stop("This file is empty. Choose a file containing text.")
      df <- read_any(input$datafile$datapath, input$datafile$name,
                     input$hasHeader, input$docUnit)
      if (!nrow(df) || !ncol(df))
        stop("No data rows found. Check the CSV header option or choose another file.")
      csv_encoding <- attr(df, "source_encoding")
      df[] <- lapply(df, safe_utf)
      source_ext<-tolower(tools::file_ext(input$datafile$name))
      info <- list(filename=input$datafile$name,extension=source_ext,
        encoding=switch(source_ext,csv=if(is.null(csv_encoding))"UTF-8" else csv_encoding,docx="XML-declared encoding",txt="auto-detected (detected encoding not retained)",
          pdf="text extraction (not OCR)","not recorded"),
        doc_unit=if(source_ext=="csv")"rows" else input$docUnit,header=if(source_ext=="csv")input$hasHeader else NULL,
        source_sha256=digest::digest(file=input$datafile$datapath,algo="sha256"),rows=nrow(df))
      if (!is.null(finalData_raw())) {
        snapshotButtons()
        restoredProject(NULL)
        collocResults(NULL)
      }
      savedData(NULL); dataError(NULL); csvData(df); importInfo(info)
      for(id in c("authorColumn","cmpUnitCol","csUnitCol")) defaultPending[[id]] <- TRUE
      session$sendCustomMessage("sourceReady", TRUE)
    }, error = function(e) {
      dataError(paste0(conditionMessage(e), if (!is.null(finalData_raw())) " Your current data and results are unchanged." else ""))
    })
  })

  observeEvent(input$loadEnv, {
    session$sendCustomMessage("projectFileReady", input$loadEnv$name)
  })
  observeEvent(input$loadEnvButton, {
    req(input$loadEnv)
    tryCatch({
      raw <- tryCatch(readRDS(input$loadEnv$datapath), error = function(e)
        stop("Cannot open this project. Choose an intact .rds file created by Save project."))
      if(is.list(raw) && identical(raw$format,"semantic-network-project-file")) {
        p<-sna_read_project(input$loadEnv$datapath);loadProject(p)
        session$sendCustomMessage("sourceReady", TRUE)
      } else {
        if (!is.list(raw) || !all(c("dfData","stopwords","mergeMappings") %in% names(raw)))
          stop("This RDS file is not a supported project. Choose a file created by Save project.")
        legacy<-sna_new_project(raw_data=raw$dfData,processing=list(stopwords=raw$stopwords,merge_mappings=raw$mergeMappings,
          compounds=if(is.null(raw$compounds))character() else raw$compounds),import=list(legacy=TRUE))
        loadProject(legacy)
        session$sendCustomMessage("sourceReady", TRUE)
        showNotification("Legacy environment imported as data/dictionaries only. Rebuild analyses; lost numeric ID precision cannot be recovered.",type="warning",duration=10)
      }
    },error=function(e)dataError(e$message))
  })

  finalData_raw <- reactive({
    df <- if(!is.null(savedData())) savedData()$dfData else csvData()
    if (is.null(df)) return(NULL)
    df[] <- lapply(df, function(x) if (is.factor(x)) as.character(x) else x)
    if (!".sna_source_row" %in% names(df)) df$.sna_source_row <- as.character(seq_len(nrow(df)))
    df
  })

  cleaningResult <- reactive({
    df <- finalData_raw(); req(df)
    clean_rows(df, isTRUE(input$deduplicateData), input$dedupColumn,
               if (isTruthy(input$dedupMode)) input$dedupMode else "exact",
               isTRUE(input$removeRetweets), input$retweetColumn,
               if (isTruthy(input$authorColumn)) input$authorColumn else NULL, num_or(input$authorCap, 0))
  })
  finalData <- reactive(cleaningResult()$data)
  output$excludedRowsTable <- renderDT({
    DT::datatable(cleaningResult()$removed, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  }, server = TRUE)

  # ===========================================================================
  # ---- 5. Dynamic UI & Preview ----------------------------------------------
  # ===========================================================================
  # empty_is_unset: an empty value ("not specified") does not count as a
  # choice, so `default` applies. Without it a selector whose choices include
  # "" could never receive its default: "" was always a valid previous value.
  retained_choice <- function(id, choices, default = "", empty_is_unset = FALSE) {
    force(empty_is_unset)   # an argument such as take_default() must run even when it is not needed
    previous <- isolate(input[[id]])
    kept <- length(previous)==1 && previous %in% choices && !(empty_is_unset && !nzchar(previous))
    if(kept) previous else default
  }
  # Selectors that may take an automatic default once per uploaded data set
  # (the author column, and the author as permutation / case-dropping unit).
  # Not after loading a project, whose saved choices must stay as saved, and
  # not again later, so a deliberate "not specified" is respected.
  defaultPending <- new.env(parent = emptyenv())
  take_default <- function(id) { pending <- isTRUE(defaultPending[[id]]); defaultPending[[id]] <- FALSE; pending }

  observe({
    df <- finalData_raw(); req(df)
    charCols <- setdiff(names(df), ".sna_source_row")
    for(id in c("supportSourceCol","wordClusterCol")) updateSelectInput(session,id,choices=c("Not specified / independent rows"="",charCols),selected=retained_choice(id,c("",charCols)))
    guess <- charCols[tolower(charCols) %in% c("user", "author", "username", "screen_name", "handle", "account", "source", "כותב", "משתמש")]
    updateSelectInput(session, "authorColumn", choices = c("Not specified" = "", charCols),
                      selected = retained_choice("authorColumn", c("", charCols), if (length(guess)) guess[1] else "",
                                                 empty_is_unset = take_default("authorColumn")))
    updateSelectInput(session, "groupColumn", choices = c("-- none --" = "", charCols), selected = retained_choice("groupColumn",c("",charCols)))
    updateSelectInput(session, "colA", choices = charCols, selected = retained_choice("colA",charCols,charCols[1]))
    updateSelectInput(session, "colB", choices = charCols, selected = retained_choice("colB",charCols,charCols[1]))
  })

  observe({
    # A new upload can temporarily invalidate the old cleaning-column choices.
    # Their UI is rebuilding; keep this observer alive until choices are valid.
    df<-tryCatch(finalData(),error=function(e)NULL)
    req(df,input$groupColumn,input$groupColumn %in% names(df))
    vals <- sort(as.character(na.omit(unique(df[[input$groupColumn]]))))
    # Server-side choices: a column with thousands of values (an ID or a date)
    # would otherwise send every value to the browser and freeze the tab.
    updateSelectizeInput(session, "levelA", choices = vals, selected = retained_choice("levelA",vals,if(length(vals)) vals[1] else character()), server = TRUE)
    updateSelectizeInput(session, "levelB", choices = vals, selected = retained_choice("levelB",vals,if(length(vals)>1) vals[2] else character()), server = TRUE)
    if (length(vals) > 200) showNotification(sprintf("'%s' has %d different values. A grouping column normally has a few categories.", input$groupColumn, length(vals)), type = "warning", duration = 8)
  })

  # One author column feeds the other source fields when they are still empty.
  observeEvent(input$authorColumn, {
    a <- input$authorColumn; req(isTruthy(a))
    for (id in c("supportSourceCol", "wordClusterCol", "bootClusterCol", "cmpUnitCol", "csUnitCol"))
      if (!isTruthy(isolate(input[[id]]))) updateSelectInput(session, id, selected = a)
  }, ignoreInit = TRUE)
  output$authorConcentration <- renderUI({
    df <- finalData(); a <- input$authorColumn
    if (!isTruthy(a) || !a %in% names(df)) return(NULL)
    k <- sna_author_concentration(df[[a]])
    if (is.null(k)) return(div(class = "stale-banner", "No documents have a source ID."))
    div(class = if (k$top10_share > .3) "stale-banner" else "text-muted",
      sprintf("%s: %d sources • median %s documents per source, max %d • the top 10%% of sources wrote %.0f%% of identified documents (Gini %.2f). Source IDs present for %d/%d documents. The top group accounts for %.1f%% of all documents. %d documents without IDs are exempt from the cap.%s",
              a, k$n_sources, format(k$median_docs), as.integer(k$max_docs), 100 * k$top10_share, k$gini, k$n_docs, nrow(df),
              100 * k$top10_share * k$n_docs / nrow(df), nrow(df) - k$n_docs,
              if (k$top10_share > .3) " Consider a per-author cap and author-level permutation tests." else ""))
  })

  output$upload_error <- renderUI({ if(!is.null(dataError())) div(class = "stale-banner", role = "alert", dataError()) })
  output$columnSelector <- renderUI({
    df <- finalData_raw(); if(is.null(df)) return(NULL)
    charCols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
    charCols <- setdiff(charCols, ".sna_source_row")
    exact <- charCols[tolower(charCols) %in% c("text", "full_text", "tweet", "content", "טקסט")]
    partial <- charCols[grepl("text|tweet|content|body|טקסט|תוכן", charCols, ignore.case = TRUE)]
    preferred <- c(exact, setdiff(partial, exact))
    previous <- isolate(input$selectedColumn)
    selected <- if (length(previous) == 1 && previous %in% charCols) previous else if (length(preferred)) preferred[1] else ""
    selectInput("selectedColumn", "Select text column", choices = c("Choose the text column…" = "", charCols), selected = selected)
  })
  output$dedupColumnUi <- renderUI({
    if (isTruthy(input$deduplicateData)) {
      df <- finalData_raw(); req(df)
      default_selection <- if (!is.null(input$selectedColumn) && input$selectedColumn %in% names(df)) input$selectedColumn else names(df)[1]
      selectInput("dedupColumn", "Select column for deduplication", choices = names(df), selected = retained_choice("dedupColumn",names(df),default_selection))
    } else { NULL }
  })
  output$retweetColumnUi <- renderUI({
    if (isTruthy(input$removeRetweets)) {
      df <- finalData_raw(); req(df)
      charCols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
      default_selection <- if (!is.null(input$selectedColumn) && input$selectedColumn %in% charCols) input$selectedColumn else charCols[1]
      selectInput("retweetColumn", "Select column for retweet detection", choices = charCols, selected = retained_choice("retweetColumn",charCols,default_selection))
    } else { NULL }
  })

  output$sourceName <- renderText({
    if (is.null(finalData_raw())) return("Untitled project")
    if (!isTruthy(importInfo()$filename)) "Saved project" else importInfo()$filename
  })
  observe({
    session$sendCustomMessage("corpusState", list(loaded = !is.null(finalData_raw()),
      selected = isTruthy(input$selectedColumn), failed = !is.null(dataError())))
  })
  output$dataPreviewDtTable <- renderDT({
    df <- finalData()
    headings <- names(df)
    headings[headings == ".sna_source_row"] <- "Source row"
    DT::datatable(df, colnames = headings, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = 'ftip',
      language = list(search = "Search documents", searchPlaceholder = "Term or metadata")))
  }, server = TRUE)
  output$dataPreviewInfo <- renderUI({
    df <- finalData(); req(df)
    div(class = "metrics",
        stat_item("Source rows", cleaningResult()$input_rows),
        stat_item("Retained", nrow(df)),
        stat_item("Excluded", nrow(cleaningResult()$removed)),
        stat_item("Columns", ncol(df)))
  })

  output$edgeWeightUi <- renderUI({
    choices <- c("Count (co-occurrences)" = "count", "PMI" = "pmi", "PPMI" = "ppmi", "nPMI" = "npmi")
    if (!identical(input$windowMode, "slide")) choices <- c(choices, "Dice" = "dice", "Jaccard" = "jaccard", "Cosine" = "cosine")
    previous <- isolate(input$edgeWeightMethod)
    selectInput("edgeWeightMethod", "Edge weight", choices, selected = if (isTruthy(previous) && previous %in% choices) previous else "count", width = "100%")
  })
  output$edgeWeightHelp <- renderUI({
    req(input$edgeWeightMethod)
    help_text <- switch(input$edgeWeightMethod, "count" = "Raw co-occurrence count: documents sharing both terms (document mode) or window pairs (sliding-window mode).", "pmi" = "Pointwise Mutual Information. Can be negative.", "ppmi" = "Positive PMI (sets negative PMI to 0).", "npmi" = "Normalized PMI (range -1 to 1).", "dice" = "Dice coefficient (0 to 1).", "jaccard" = "Jaccard index (0 to 1).", "cosine" = "Cosine similarity (0 to 1).", "")
    if (identical(input$windowMode, "slide")) help_text <- paste(help_text, "PMI uses the symmetric target-context distribution, including self-context counts in its marginals; self-edges are not emitted. Dice/Jaccard/Cosine are available in document mode only.")
    if (nzchar(help_text)) div(style = "background-color: #f0f8ff; padding: 8px; margin-top: 5px; border-radius: 4px; font-size: 0.9em;", icon("info-circle"), HTML(paste("&nbsp;", help_text)))
  })
  outputOptions(output, "edgeWeightUi", suspendWhenHidden = FALSE)

  observe({
    if (isTruthy(input$nodeFilterType) && input$nodeFilterType == "kcore") updateNumericInput(session, "minNodeDegree", label = "Minimal k-core (coreness)")
    else updateNumericInput(session, "minNodeDegree", label = "Min node degree")
  })

  # Each weight measure lives on a different scale; keeping the previous
  # threshold when switching (e.g. 2 with nPMI, whose range is -1..1) silently
  # empties the network. Reset to a sensible per-measure default on change.
  observeEvent(liveInput$edgeWeightMethod, {
    method<-liveInput$edgeWeightMethod
    pending<-isolate(restoredDefaults$edgeWeightMethod);restoredDefaults$edgeWeightMethod<-NULL
    if(!is.null(pending) && identical(method,pending$value))return()
    def<-switch(method,count=2,pmi=0,ppmi=.5,npmi=.2,dice=.1,jaccard=.05,cosine=.2,2)
    updateNumericInput(session,"edgeThreshold",value=def)
  },ignoreInit=TRUE)
  # Same idea for the label threshold: eigenvector/PageRank live on 0-1 scales
  observeEvent(liveInput$nodeSizeMetric, {
    pending<-isolate(restoredDefaults$nodeSizeMetric);restoredDefaults$nodeSizeMetric<-NULL
    if(!is.null(pending) && identical(liveInput$nodeSizeMetric,pending$value))return()
    def <- switch(liveInput$nodeSizeMetric, "eigen" = 0.5, "pagerank" = 0.01, 10)
    updateNumericInput(session, "labelDisplayThreshold", value = def)
  }, ignoreInit = TRUE)

  # Inputs inside a closed inspector must still be ready for a build or reload.
  for (id in c("columnSelector","authorConcentration","upload_error","dedupColumnUi","retweetColumnUi"))
    outputOptions(output, id, suspendWhenHidden = FALSE)
