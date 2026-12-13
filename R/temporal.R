# Descriptive period comparisons. Dates are never guessed from ambiguous strings.
sna_parse_dates <- function(x, format = "iso", source_tz = "UTC") {
  # Vectorized; same rules and reasons as the earlier row-by-row parser
  # (tests/reference_parse_dates.R checks equality on edge cases).
  if (!source_tz %in% c("UTC", OlsonNames())) stop("Unknown source timezone.")
  if (!format %in% c("iso","dmy","mdy","twitter","unix","unix_ms")) stop("Unknown date format.")
  raw <- as.character(x); n <- length(raw)
  values <- rep(NA_real_, n)
  reason <- rep("unrecognized or invalid date", n)
  z <- trimws(raw)
  missing <- is.na(raw) | !nzchar(z)
  reason[missing] <- "missing date"
  todo <- !missing
  if (format %in% c("unix", "unix_ms")) {
    ok <- todo & grepl("^-?[0-9]+([.][0-9]+)?$", z)
    num <- suppressWarnings(as.numeric(z[ok])) / if (format == "unix_ms") 1000 else 1
    good <- is.finite(num) & abs(num) <= 1e11
    idx <- which(ok)[good]
    values[idx] <- num[good]; reason[idx] <- ""
    return(data.frame(original = raw, epoch = values, valid = is.finite(values), reason = reason, stringsAsFactors = FALSE))
  }
  if (format == "twitter") {
    m <- stringi::stri_match_first_regex(z, "^[A-Za-z]{3} ([A-Za-z]{3}) ([0-9]{2}) ([0-9]{2}:[0-9]{2}:[0-9]{2}) ([+-][0-9]{4}) ([0-9]{4})$")
    month <- match(m[, 2], month.abb)
    ok <- todo & !is.na(m[, 1]) & !is.na(month)
    z[ok] <- sprintf("%s-%02d-%sT%s%s", m[ok, 6], month[ok], m[ok, 3], m[ok, 4], m[ok, 5])
    todo <- ok
  }
  if (format %in% c("dmy", "mdy")) {
    m <- stringi::stri_match_first_regex(z, "^([0-9]{2})/([0-9]{2})/([0-9]{4})(.*)$")
    ok <- todo & !is.na(m[, 1])
    z[ok] <- if (format == "dmy") paste0(m[ok, 4], "-", m[ok, 3], "-", m[ok, 2], m[ok, 5]) else paste0(m[ok, 4], "-", m[ok, 2], "-", m[ok, 3], m[ok, 5])
    todo <- ok
  }
  m <- stringi::stri_match_first_regex(z,
    "^([0-9]{4}-[0-9]{2}-[0-9]{2})(?:[T ]([0-9]{2}):([0-9]{2}):([0-9]{2})([.][0-9]+)?(Z|[+-][0-9]{2}:?[0-9]{2})?)?$")
  m[is.na(m)] <- ""
  ok <- todo & nzchar(m[, 1])
  date <- suppressWarnings(as.Date(m[, 2], format = "%Y-%m-%d"))
  ok <- ok & !is.na(date) & as.character(date) == m[, 2]
  ok[is.na(ok)] <- FALSE
  has_clock <- nzchar(m[, 3])
  hh <- ifelse(has_clock, suppressWarnings(as.integer(m[, 3])), 0L)
  mm <- ifelse(has_clock, suppressWarnings(as.integer(m[, 4])), 0L)
  ss <- ifelse(has_clock, suppressWarnings(as.integer(m[, 5])), 0L)
  ok <- ok & hh <= 23 & mm <= 59 & ss <= 59
  ok[is.na(ok)] <- FALSE
  wall <- sprintf("%s %02d:%02d:%02d", m[, 2], hh, mm, ss)
  offset <- m[, 7]
  epoch <- rep(NA_real_, n)
  for (tz in unique(c("UTC", source_tz))) {
    sel <- which(ok & ((nzchar(offset) & tz == "UTC") | (!nzchar(offset) & tz == source_tz)))
    if (!length(sel)) next
    t <- suppressWarnings(as.POSIXct(strptime(wall[sel], "%Y-%m-%d %H:%M:%S", tz = tz)))
    bad <- is.na(t) | base::format(t, "%Y-%m-%d %H:%M:%S", tz = tz) != wall[sel]
    reason[sel[bad]] <- "invalid or nonexistent local time"
    ok[sel[bad]] <- FALSE
    keep <- !bad
    if (tz == source_tz) {
      # duplicated local wall times at the daylight-saving fall-back
      local <- !nzchar(offset[sel]) & keep
      if (any(local)) {
        amb <- rep(FALSE, length(sel))
        for (d in c(-7200, -3600, -1800, 1800, 3600, 7200))
          amb[local] <- amb[local] | base::format(t[local] + d, "%Y-%m-%d %H:%M:%S", tz = tz) == wall[sel][local]
        reason[sel[amb]] <- "ambiguous local time: provide a UTC offset"
        ok[sel[amb]] <- FALSE; keep <- keep & !amb
      }
    }
    epoch[sel[keep]] <- as.numeric(t[keep])
  }
  off <- ok & nzchar(offset) & offset != "Z"
  if (any(off)) {
    o <- gsub(":", "", offset[off], fixed = TRUE)
    oh <- as.integer(substr(o, 2, 3)); om <- as.integer(substr(o, 4, 5))
    valid_off <- !(oh > 14 | om > 59 | (oh == 14 & om != 0))
    sgn <- ifelse(substr(o, 1, 1) == "+", 1, -1)
    idx <- which(off)
    epoch[idx[valid_off]] <- epoch[idx[valid_off]] - sgn[valid_off] * (oh[valid_off] * 3600 + om[valid_off] * 60)
    ok[idx[!valid_off]] <- FALSE
  }
  frac <- ifelse(nzchar(m[, 6]), suppressWarnings(as.numeric(m[, 6])), 0)
  values[ok] <- epoch[ok] + frac[ok]
  reason[ok] <- ""
  data.frame(original = raw, epoch = values, valid = is.finite(values), reason = reason, stringsAsFactors = FALSE)
}

sna_period_plan <- function(x, format="iso", source_tz="UTC", timezone="Asia/Jerusalem",
                            unit="day", start="", end="", custom="", invalid="error") {
  if(!timezone %in% c("UTC",OlsonNames()))stop("Unknown analysis timezone.")
  if(!unit %in% c("hour","day","week","month","custom"))stop("Unknown time unit.")
  if(!invalid %in% c("error","exclude"))stop("Choose an explicit invalid-date policy.")
  parsed<-sna_parse_dates(x,format,source_tz)
  if(any(!parsed$valid) && invalid=="error")
    stop(sprintf("%d missing/invalid dates. Inspect the date audit; correct them or explicitly choose exclusion.",sum(!parsed$valid)))
  if(!any(parsed$valid))stop("No valid dates.")
  dates<-as.Date(as.POSIXct(parsed$epoch,origin="1970-01-01",tz=timezone),tz=timezone)
  get_date<-function(s,fallback){
    if(is.null(s)||!nzchar(trimws(s)))return(fallback)
    if(length(s)!=1 || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",s))stop("Use YYYY-MM-DD for study bounds.")
    d<-as.Date(s,format="%Y-%m-%d")
    if(is.na(d)||as.character(d)!=s)stop("Invalid study date.")
    d
  }
  begin<-get_date(start,min(dates,na.rm=TRUE)); finish<-get_date(end,max(dates,na.rm=TRUE))
  if(finish<begin)stop("End date precedes start date.")
  midnight<-function(d)as.numeric(as.POSIXct(paste(as.character(d),"00:00:00"),tz=timezone))
  lower<-midnight(begin); upper<-midnight(finish+1)
  if(unit=="custom"){
    p<-tryCatch(utils::read.csv(text=custom,colClasses="character",check.names=FALSE,na.strings=NULL),
                error=function(e)stop("Custom periods require CSV columns: label,start,end."))
    if(!all(c("label","start","end")%in%names(p)) || !nrow(p))stop("Custom periods require CSV columns: label,start,end.")
    p<-p[,c("label","start","end")]
    if(anyNA(p)||any(!nzchar(trimws(p$label)))||anyDuplicated(p$label))stop("Period names must be nonempty and unique.")
    a<-vapply(p$start,function(d)as.numeric(get_date(d,as.Date(NA))),numeric(1))
    b<-vapply(p$end,function(d)as.numeric(get_date(d,as.Date(NA))),numeric(1))
    if(anyNA(a)||anyNA(b)||any(b<a))stop("Invalid custom period bounds.")
    p$start_epoch<-midnight(as.Date(a,origin="1970-01-01"))
    p$end_epoch<-midnight(as.Date(b+1,origin="1970-01-01"))
    p<-p[order(p$start_epoch),]
    if(nrow(p)>1 && any(head(p$end_epoch,-1)>tail(p$start_epoch,-1)))stop("Custom periods must not overlap.")
    if(any(p$start_epoch<lower|p$end_epoch>upper))stop("Custom periods must fit inside the study start/end bounds.")
    labels<-p$label; starts<-p$start_epoch; ends<-p$end_epoch
  } else if(unit=="hour"){
    if((upper-lower)/3600>2000)stop("Too many periods (maximum 2000); narrow the range or choose a larger unit.")
    starts<-seq(lower,upper-1,by=3600); ends<-pmin(starts+3600,upper)
    labels<-base::format(as.POSIXct(starts,origin="1970-01-01",tz=timezone),"%Y-%m-%d %H:%M %z",tz=timezone)
  } else {
    if(as.numeric(finish-begin)>62000)stop("Study range is too large.")
    days<-seq(begin,finish,by="day")
    labels_day<-switch(unit,day=as.character(days),
      week=as.character(days-((as.POSIXlt(days)$wday+6)%%7)),
      month=base::format(days,"%Y-%m"))
    labels<-unique(labels_day)
    starts<-vapply(labels,function(k)midnight(min(days[labels_day==k])),numeric(1))
    ends<-vapply(labels,function(k)midnight(max(days[labels_day==k])+1),numeric(1))
  }
  if(length(labels)>2000)stop("Too many periods (maximum 2000).")
  period<-rep(NA_integer_,nrow(parsed))
  for(i in seq_along(labels))period[which(parsed$valid & parsed$epoch>=starts[i] & parsed$epoch<ends[i])]<-i
  periods<-data.frame(period_id=seq_along(labels),period=labels,start_epoch=starts,end_epoch=ends,
    start_local=base::format(as.POSIXct(starts,origin="1970-01-01",tz=timezone),"%Y-%m-%d %H:%M:%S %z",tz=timezone),
    end_exclusive_local=base::format(as.POSIXct(ends,origin="1970-01-01",tz=timezone),"%Y-%m-%d %H:%M:%S %z",tz=timezone))
  parsed$period_id<-period
  parsed$status<-ifelse(!parsed$valid,parsed$reason,ifelse(is.na(period),"outside selected periods","included"))
  parsed$row_index<-seq_len(nrow(parsed))
  list(periods=periods,audit=parsed,settings=list(format=format,source_timezone=source_tz,
    analysis_timezone=timezone,unit=unit,start=as.character(begin),end=as.character(finish),
    custom=if(unit=="custom")custom else NULL,invalid_date_policy=invalid,bounds="start inclusive; end exclusive"))
}

# scale_cutoffs: count-based cut-offs are scaled by each period's size
# relative to the MEDIAN period size, so a period of typical volume keeps the
# reference cut-offs and a period twice as large needs twice the support - a
# high-volume period does not retain more edges merely because it is larger.
# (Scaling to the share of the whole corpus pushes cut-offs to ~1 document
# and fills the period networks with noise.)
# Reference labels can conflate splits. Compare the actual partitions too.
sna_period_agreement <- function(a, b) {
  common <- intersect(a$term, b$term)
  i <- match(common, a$term); j <- match(common, b$term)
  x <- a$tracked_community[i]; y <- b$tracked_community[j]
  valid <- !is.na(x) & !is.na(y)
  ari <- NA_real_
  if (length(common) >= 2L) {
    ari <- igraph::compare(as.integer(factor(a$community[i])), as.integer(factor(b$community[j])),
                          method = "adjusted.rand")
    if (!is.finite(ari)) ari <- NA_real_
  }
  data.frame(shared_terms = length(common), tracked_terms = sum(valid),
             tracked_coverage = if (length(common)) mean(valid) else NA_real_,
             tracked_community_agreement = if (any(valid)) mean(x[valid] == y[valid]) else NA_real_,
             partition_ari = ari)
}

sna_temporal_analysis <- function(nd,plan,compute_edges,filter_edges,graph_from_edges,detect_communities,scale_cutoffs=FALSE) {
  if(nrow(plan$audit)!=nrow(nd$snapshot$data))stop("Date rows do not align with the saved network corpus.")
  included<-which(!is.na(plan$audit$period_id))
  if(!length(included))stop("No documents in the selected periods.")
  s<-nd$settings; full<-nd$snapshot$dfm; tok<-nd$snapshot$tokens
  if(!identical(quanteda::docnames(full),quanteda::docnames(tok)))stop("Temporal corpus order is not aligned.")
  vocab<-quanteda::featnames(quanteda::dfm_trim(full[included,],min_termfreq=s$min_term_freq,
    min_docfreq=if(is.null(s$min_term_docs))1 else s$min_term_docs))
  if(!length(vocab))stop("No terms meet the pooled vocabulary criteria.")
  if(length(vocab)*nrow(plan$periods)>2e6)stop("Period-by-term table exceeds 2 million rows; narrow the date range or increase the term threshold.")
  # Keep the calling random stream intact, as in project replay.
  had_seed<-exists(".Random.seed",.GlobalEnv,inherits=FALSE)
  if(had_seed)old_seed<-get(".Random.seed",.GlobalEnv)
  on.exit(if(had_seed)assign(".Random.seed",old_seed,.GlobalEnv) else
    if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv),add=TRUE)
  summary<-terms<-edges<-nodes<-graphs<-vector("list",nrow(plan$periods))
  sizes<-tabulate(plan$audit$period_id[!is.na(plan$audit$period_id)],nrow(plan$periods))
  median_size<-if(any(sizes>0)) stats::median(sizes[sizes>0]) else 1
  for(i in seq_len(nrow(plan$periods))){
    idx<-which(plan$audit$period_id==i); n<-length(idx)
    d<-quanteda::dfm_match(full[idx,],vocab)
    tokens_total<-sum(full[idx,]); counts<-as.numeric(Matrix::colSums(d)); docs<-as.numeric(Matrix::colSums(d>0))
    terms[[i]]<-data.frame(period_id=i,period=plan$periods$period[i],term=vocab,count=counts,documents=docs,
      per_1000_tokens=if(tokens_total>0)1000*counts/tokens_total else NA_real_,
      document_percent=if(n>0)100*docs/n else NA_real_)
    z<-if(scale_cutoffs && n>0) sna_scale_cutoffs(s,n/median_size) else s
    z$min_term_freq<-z$min_term_docs<-1
    if(!is.null(z$support_ids))z$support_ids<-z$support_ids[idx]
    ed<-if(n)compute_edges(d,tok[idx],z) else data.frame(From=character(),To=character(),Weight=numeric(),
      n_cooc=numeric(),n_docs=numeric(),n_sources=numeric())
    f<-filter_edges(ed,z);g<-graph_from_edges(f$ed0,z);graphs[i]<-list(g)
    retained<-character(); mem<-integer(); q<-NA_real_
    if(!is.null(g)){
      set.seed(s$seed)
      det<-detect_communities(g,s$community_algorithm,sna_resolution(s),sna_restarts(s))
      mem<-det$membership;q<-det$q
      ge<-igraph::as_data_frame(g,"edges");retained<-sna_edge_key(ge$from,ge$to)
      tr<-sna_track_communities(igraph::V(g)$name,mem,igraph::V(nd$graph)$name,igraph::V(nd$graph)$Community)
      nodes[[i]]<-data.frame(period_id=i,period=plan$periods$period[i],term=igraph::V(g)$name,
        degree=as.numeric(igraph::degree(g)),strength=as.numeric(igraph::strength(g)),community=as.integer(mem),
        tracked_community=tr$tracked_community,tracked_share=tr$tracked_share,tracked_split=tr$tracked_split)
    }
    if(nrow(ed))edges[[i]]<-data.frame(period_id=i,period=plan$periods$period[i],
      from=ed$From,to=ed$To,weight=ed$Weight,n_cooc=ed$n_cooc,n_docs=ed$n_docs,n_sources=ed$n_sources,
      document_percent=100*ed$n_docs/n,retained=sna_edge_key(ed$From,ed$To)%in%retained)
    summary[[i]]<-data.frame(period_id=i,period=plan$periods$period[i],documents=n,tokens=tokens_total,
      observed_terms=sum(counts>0),nodes=if(is.null(g))0 else igraph::vcount(g),edges=if(is.null(g))0 else igraph::ecount(g),
      communities=length(unique(mem)),modularity=q,filter=f$label,
      status=if(!n)"no documents" else if(!tokens_total)"no processed tokens" else if(is.null(g))"no retained edges" else "network available")
  }
  bind<-function(xs,empty)data.table::rbindlist(c(list(empty),xs),fill=TRUE)|>as.data.frame()
  empty_edges<-data.frame(period_id=integer(),period=character(),from=character(),to=character(),weight=numeric(),
    n_cooc=numeric(),n_docs=numeric(),n_sources=numeric(),document_percent=numeric(),retained=logical())
  empty_nodes<-data.frame(period_id=integer(),period=character(),term=character(),degree=numeric(),strength=numeric(),community=integer(),
    tracked_community=integer(),tracked_share=numeric(),tracked_split=logical())
  changes<-list()
  if(length(graphs)>1)for(i in 2:length(graphs)){
    keys<-function(g)if(is.null(g))character() else {e<-igraph::as_data_frame(g,"edges");sna_edge_key(e$from,e$to)}
    a<-keys(graphs[[i-1]]);b<-keys(graphs[[i]]);both_observed<-summary[[i-1]]$documents>0 && summary[[i]]$documents>0
    changes[[i-1]]<-data.frame(from_period=plan$periods$period[i-1],to_period=plan$periods$period[i],
      shared_edges=if(both_observed)length(intersect(a,b)) else NA_integer_,
      added_edges=if(both_observed)length(setdiff(b,a)) else NA_integer_,
      removed_edges=if(both_observed)length(setdiff(a,b)) else NA_integer_,
      edge_jaccard=if(both_observed && length(union(a,b)))length(intersect(a,b))/length(union(a,b)) else NA_real_,
      sna_period_agreement(nodes[[i-1]], nodes[[i]]))
  }
  list(run_id=nd$run_id,settings=c(plan$settings,list(date_column=plan$date_column,
    vocabulary_policy="pooled selected periods, same retained vocabulary for every period",
    cutoffs=if(scale_cutoffs)"count-based cut-offs scaled by each period's size relative to the median period size" else "reference cut-offs applied unchanged to every period",
    tracking_version=2L, community_ids="unique plurality of reference labels, ties untracked. Agreement uses jointly tracked terms. Partition ARI uses all shared terms",
    min_term_freq=s$min_term_freq,min_term_docs=s$min_term_docs,
    token_denominator="all processed tokens in that period",inference="descriptive; no temporal significance or causal test")),
    periods=plan$periods,date_audit=plan$audit,vocabulary=vocab,summary=do.call(rbind,summary),
    terms=do.call(rbind,terms),edges=bind(edges,empty_edges),nodes=bind(nodes,empty_nodes),graphs=graphs,
    changes=if(length(changes))do.call(rbind,changes) else data.frame())
}

sna_temporal_edge_series <- function(result,from,to) {
  key<-sna_edge_key(from,to)
  ed<-result$edges[sna_edge_key(result$edges$from,result$edges$to)==key,,drop=FALSE]
  out<-result$summary[,c("period_id","period","documents")]
  idx<-match(out$period_id,ed$period_id)
  out$n_docs<-ed$n_docs[idx];out$weight<-ed$weight[idx];out$retained<-ed$retained[idx]
  absent<-is.na(idx)&out$documents>0
  out$n_docs[absent]<-0;out$retained[absent]<-FALSE
  out$document_percent<-ifelse(out$documents>0,100*out$n_docs/out$documents,NA_real_)
  out
}
