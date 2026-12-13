sna_temporal_tab <- function() {
  shiny::tabPanel(shiny::tagList(glyph("time"), "Time comparison"),value="temporal",
    shiny::p("Build the reference network first. This analysis uses that saved corpus and its processing choices."),
    shiny::fluidRow(
      shiny::column(4,shiny::selectInput("timeColumn","Tweet date / timestamp column",choices=NULL)),
      shiny::column(4,shiny::selectInput("timeFormat","Date format",c("ISO: YYYY-MM-DD or YYYY-MM-DD HH:MM:SS"="iso",
        "DD/MM/YYYY (optional HH:MM:SS)"="dmy","MM/DD/YYYY (optional HH:MM:SS)"="mdy",
        "Twitter: Thu Jan 01 09:00:00 +0000 2026"="twitter","Unix seconds"="unix","Unix milliseconds"="unix_ms"))),
      shiny::column(4,shiny::selectInput("timeUnit","Compare by",c("Day"="day","Hour"="hour","Week (Monday start)"="week",
        "Month"="month","Custom date periods"="custom")))),
    shiny::fluidRow(
      shiny::column(6,shiny::selectizeInput("timeSourceTZ","Timezone of timestamps without an explicit offset",choices=unique(c("UTC",OlsonNames())),selected="UTC")),
      shiny::column(6,shiny::selectizeInput("timeZone","Timezone used to define periods",choices=unique(c("Asia/Jerusalem","UTC",OlsonNames())),selected="Asia/Jerusalem"))),
    shiny::fluidRow(
      shiny::column(6,shiny::textInput("timeStart","First date, inclusive (blank = earliest)",placeholder="2026-01-01")),
      shiny::column(6,shiny::textInput("timeEnd","Last date, inclusive (blank = latest)",placeholder="2026-01-03"))),
    shiny::conditionalPanel("input.timeUnit == 'custom'",
      shiny::textAreaInput("timeCustom","One row per period; inclusive dates; no overlaps",value="label,start,end\nDay 1,2026-01-01,2026-01-01\nDay 2,2026-01-02,2026-01-02\nDay 3,2026-01-03,2026-01-03",rows=5,width="100%")),
    shiny::selectInput("timeInvalid","Missing / invalid dates",c("Stop and correct dates"="error","Explicitly exclude and audit"="exclude")),
    shiny::checkboxInput("timeScaleCutoffs","Scale count-based cut-offs by period size relative to the median period (recommended when periods differ in volume)",TRUE),
    shiny::tags$details(shiny::tags$summary("Inspect date parsing before comparison"),DT::DTOutput("timeDatePreview")),
    shiny::actionButton("runTemporal","Compare periods",class="btn-primary"),
    shiny::uiOutput("timeRunInfo"),
    shiny::p("Descriptive comparison: no temporal significance or causal test. Rates adjust for corpus volume, not changes in authors or sampling. Vocabulary is selected on the pooled study periods; the same processing and filter rules apply to each period. Community numbers are local to each period; tracked_community uses the most frequent reference label, leaving ties unassigned. Coverage is the fraction of shared terms tracked in both periods. Agreement uses those terms. Partition ARI compares local communities on all shared terms."),
    DT::DTOutput("timeSummary"),DT::DTOutput("timeChanges"),
    shiny::selectizeInput("timeTerms","Terms to plot (up to 12)",choices=NULL,multiple=TRUE,options=list(maxItems=12)),
    shiny::radioButtons("timeMetric","Word trend",c("Documents mentioning term (%)"="document_percent","Occurrences per 1,000 processed tokens"="per_1000_tokens"),inline=TRUE),
    shiny::plotOutput("timeTermPlot",height=350),
    shiny::downloadButton("exportTimePlot","Export trend PNG"),
    shiny::selectInput("timePeriod","Period for tables / network",choices=NULL),
    DT::DTOutput("timeTermsTable"),
    visNetwork::visNetworkOutput("timeNetwork",height="400px"),
    shiny::p("Network layout is illustrative; compare the tables and rates, not distances between separately drawn layouts. Colours = tracked community: the most frequent full-network label. Grey indicates an unresolved tie or missing reference."),
    DT::DTOutput("timeEdgesTable"),
    shiny::selectizeInput("timeEdge","Track a word pair across every period",choices=NULL),
    DT::DTOutput("timeEdgeSeries"),
    shiny::p("An absent pair has zero document support only in a period with observed documents. Empty periods have missing rates. Association weights are left missing when the association cannot be computed."),
    shiny::downloadButton("exportTimeSummary","Period summary CSV"),
    shiny::downloadButton("exportTimeTerms","All word trends CSV"),
    shiny::downloadButton("exportTimeEdges","All pair observations CSV"),
    shiny::downloadButton("exportTimeNodes","Node measures CSV"),
    shiny::downloadButton("exportTimeChanges","Adjacent-period changes CSV"),
    shiny::downloadButton("exportTimeAudit","Date audit CSV"),
    shiny::p("Save research project also saves the period settings, date audit and computed temporal results."))
}

sna_temporal_server <- function(input,output,session,networkData,restore_or_compute,
  compute_edges,filter_edges,graph_from_edges,detect_communities,publicationTerms,publicationPlotLabels,pkgs) {
  settings<-function(){
    defaults<-list(timeColumn="",timeFormat="iso",timeSourceTZ="UTC",timeZone="Asia/Jerusalem",
      timeUnit="day",timeStart="",timeEnd="",timeCustom="",timeInvalid="error")
    for(id in names(defaults))if(!is.null(input[[id]]))defaults[[id]]<-input[[id]]
    # Recorded only when on, so keys of results saved before this option stay valid.
    if(!identical(input$timeScaleCutoffs,FALSE))defaults$timeScaleCutoffs<-TRUE
    defaults
  }
  key<-shiny::reactive(digest::digest(list(networkData()$run_id,settings()),algo="sha256"))
  shiny::observe({
    nd<-networkData();shiny::req(nd)
    cols<-names(nd$snapshot$data)
    prior<-shiny::isolate(input$timeColumn)
    candidates<-cols[grepl("date|time|created|תאריך",cols,ignore.case=TRUE)]
    chosen<-if(length(prior)==1 && prior%in%cols)prior else if(length(candidates))candidates[1] else ""
    shiny::updateSelectInput(session,"timeColumn",choices=c("Choose a date column"="",cols),selected=chosen)
  })
  output$timeDatePreview<-DT::renderDT({
    nd<-networkData();shiny::req(nd,input$timeColumn %in% names(nd$snapshot$data))
    s<-settings();p<-sna_parse_dates(nd$snapshot$data[[s$timeColumn]],s$timeFormat,s$timeSourceTZ)
    p$analysis_local<-format(as.POSIXct(p$epoch,origin="1970-01-01",tz=s$timeZone),"%Y-%m-%d %H:%M:%S %z",tz=s$timeZone)
    p$row_index<-seq_len(nrow(p))
    DT::datatable(p[,c("row_index","original","analysis_local","valid","reason")],rownames=FALSE,options=list(pageLength=10,scrollX=TRUE))
  })
  computed<-shiny::eventReactive(input$runTemporal,{
    nd<-networkData();shiny::req(nd);s<-settings()
    shiny::validate(shiny::need(s$timeColumn %in% names(nd$snapshot$data),"Select a date column in the saved network corpus."))
    shiny::withProgress(message="Comparing time periods",value=.1,{
      p<-sna_period_plan(nd$snapshot$data[[s$timeColumn]],s$timeFormat,s$timeSourceTZ,s$timeZone,
        s$timeUnit,s$timeStart,s$timeEnd,s$timeCustom,s$timeInvalid)
      p$date_column<-s$timeColumn
      if(".sna_source_row"%in%names(nd$snapshot$data))p$audit$source_row<-nd$snapshot$data$.sna_source_row
      shiny::incProgress(.2)
      r<-sna_temporal_analysis(nd,p,compute_edges,filter_edges,graph_from_edges,detect_communities,
        scale_cutoffs=isTRUE(s$timeScaleCutoffs))
      r$settings$requested_inputs<-s;r$settings_key<-key()
      r$runtime<-sna_runtime_manifest(pkgs,code_paths())
      shiny::incProgress(.7);r
    })
  })
  run<-shiny::reactive(restore_or_compute("temporal","runTemporal",computed))
  results<-shiny::reactive({
    r<-run();shiny::req(r);nd<-networkData()
    shiny::validate(shiny::need(!is.null(r$settings$tracking_version),
      "This period comparison predates tie handling. Click Compare periods again."))
    shiny::validate(shiny::need(identical(r$run_id,nd$run_id),"Network rebuilt. Recompute the period comparison."),
      shiny::need(identical(r$settings_key,key()),"Time settings changed. Click Compare periods again."))
    r
  })
  output$timeRunInfo<-shiny::renderUI({
    r<-results()
    shiny::p(sprintf("%d periods; %d included documents; %d excluded/outside periods. Date column: %s; period timezone: %s. Reference run: %s.",
      nrow(r$periods),sum(r$summary$documents),sum(r$date_audit$status!="included"),
      r$settings$date_column,r$settings$analysis_timezone,r$run_id))
  })
  edgeChoices<-shiny::reactive({
    r<-results();unique(r$edges[,c("from","to"),drop=FALSE])
  })
  shiny::observe({
    r<-tryCatch(results(),error=function(e)NULL);shiny::req(r)
    prior<-shiny::isolate(input$timePeriod)
    shiny::updateSelectInput(session,"timePeriod",choices=stats::setNames(as.character(r$periods$period_id),r$periods$period),
      selected=if(length(prior)==1 && prior%in%r$periods$period_id)prior else "1")
    totals<-stats::aggregate(count~term,r$terms,sum);ordered<-totals$term[order(-totals$count,totals$term)]
    prior_terms<-shiny::isolate(input$timeTerms);kept<-intersect(prior_terms,ordered)
    shiny::updateSelectizeInput(session,"timeTerms",choices=stats::setNames(ordered,publicationTerms(ordered)),
      selected=if(length(kept))kept else head(ordered,5),server=TRUE)
    e<-edgeChoices();names<-if(nrow(e))paste(publicationTerms(e$from),publicationTerms(e$to),sep=" — ") else character()
    prior_edge<-shiny::isolate(input$timeEdge)
    shiny::updateSelectizeInput(session,"timeEdge",choices=stats::setNames(as.character(seq_len(nrow(e))),names),
      selected=if(length(prior_edge)==1 && prior_edge%in%seq_len(nrow(e)))prior_edge else if(nrow(e))"1" else "",server=TRUE)
  })
  table<-function(x)DT::datatable(x,rownames=FALSE,options=list(pageLength=10,scrollX=TRUE))
  output$timeSummary<-DT::renderDT(table(merge(results()$summary,results()$periods,by=c("period_id","period"),sort=FALSE)))
  output$timeChanges<-DT::renderDT(table(results()$changes))
  labeled<-function(d){
    if("term"%in%names(d))d$Label<-publicationTerms(d$term)
    if(all(c("from","to")%in%names(d))){
      labels<-publicationTerms(c(d$from,d$to));d$from_label<-head(labels,nrow(d));d$to_label<-tail(labels,nrow(d))
    };d
  }
  output$timeTermsTable<-DT::renderDT({r<-results();shiny::req(input$timePeriod);table(labeled(r$terms[r$terms$period_id==input$timePeriod,]))})
  output$timeEdgesTable<-DT::renderDT({r<-results();shiny::req(input$timePeriod);table(labeled(r$edges[r$edges$period_id==input$timePeriod,]))})
  output$timeEdgeSeries<-DT::renderDT({
    r<-results();e<-edgeChoices();i<-suppressWarnings(as.integer(input$timeEdge))
    shiny::req(length(i)==1,!is.na(i),i>=1,i<=nrow(e))
    table(sna_temporal_edge_series(r,e$from[i],e$to[i]))
  })
  output$timeNetwork<-visNetwork::renderVisNetwork({
    r<-results();shiny::req(input$timePeriod);n<-r$nodes[r$nodes$period_id==input$timePeriod,]
    shiny::validate(shiny::need(nrow(n)>0,"No retained network in this period. See document counts and filter settings above."))
    e<-r$edges[r$edges$period_id==input$timePeriod & r$edges$retained,]
    grp<-if(!is.null(n$tracked_community)) ifelse(is.na(n$tracked_community),"untracked",paste("ref",n$tracked_community)) else n$community
    labels <- sort(unique(stats::na.omit(r$nodes$tracked_community)))
    palette <- stats::setNames(grDevices::hcl.colors(max(1L, length(labels)), "Dark 3")[seq_along(labels)], as.character(labels))
    colours <- if (is.null(n$tracked_community)) rep("grey70", nrow(n)) else unname(palette[as.character(n$tracked_community)])
    colours[is.na(colours)] <- "grey70"
    nodes<-data.frame(id=n$term,label=publicationTerms(n$term),value=n$degree,group=grp,color=colours,
      title=htmltools::htmlEscape(n$term))
    visNetwork::visNetwork(nodes,e[,c("from","to","weight")])|>visNetwork::visLayout(randomSeed=1234)
  })
  trendPlot<-shiny::reactive({
    r<-results();shiny::req(length(input$timeTerms)>0)
    shiny::validate(shiny::need(length(input$timeTerms)<=12,"Choose at most 12 terms for a readable plot."))
    metric<-if(identical(input$timeMetric,"per_1000_tokens"))"per_1000_tokens" else "document_percent"
    d<-r$terms[r$terms$term%in%input$timeTerms,]
    ggplot2::ggplot(d,ggplot2::aes(x=period_id,y=.data[[metric]],colour=term,group=term))+
      ggplot2::geom_line(na.rm=TRUE)+ggplot2::geom_point(na.rm=TRUE)+
      ggplot2::scale_x_continuous(breaks=r$periods$period_id,labels=fix_rtl(r$periods$period))+
      ggplot2::scale_colour_discrete(labels=publicationPlotLabels)+
      ggplot2::labs(x="Period",y=if(metric=="document_percent")"Documents mentioning term (%)" else "Occurrences per 1,000 processed tokens",colour="Term")+
      ggplot2::theme_minimal(base_family=hebrew_font)+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=45,hjust=1))
  })
  output$timeTermPlot<-shiny::renderPlot(trendPlot(),res=120)
  output$exportTimePlot<-shiny::downloadHandler(filename=function()paste0("temporal_trends_",Sys.Date(),".png"),
    content=function(f)ggplot2::ggsave(f,trendPlot(),width=10,height=6,dpi=300,bg="white",device=quartz_png))
  for(nm in c(Summary="summary",Terms="terms",Edges="edges",Nodes="nodes",Changes="changes",Audit="date_audit"))local({
    kind<-nm;id<-names(c(Summary="summary",Terms="terms",Edges="edges",Nodes="nodes",Changes="changes",Audit="date_audit"))[
      match(kind,c("summary","terms","edges","nodes","changes","date_audit"))]
    output[[paste0("exportTime",id)]]<-shiny::downloadHandler(filename=function()paste0("temporal_",kind,"_",Sys.Date(),".csv"),
      content=function(f)sna_write_csv(labeled(results()[[kind]]), f))
  })
  list(results=results,settings=settings,key=key,trendPlot=trendPlot)
}
