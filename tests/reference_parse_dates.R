# Reference implementation for checking the vectorized date parser.
sna_parse_dates_reference <- function(x, format = "iso", source_tz = "UTC") {
  if (!source_tz %in% c("UTC", OlsonNames())) stop("Unknown source timezone.")
  if (!format %in% c("iso","dmy","mdy","twitter","unix","unix_ms")) stop("Unknown date format.")
  raw <- as.character(x)
  values <- rep(NA_real_,length(raw))
  reason <- rep("unrecognized or invalid date",length(raw))
  for (i in seq_along(raw)) {
    if (is.na(raw[i]) || !nzchar(trimws(raw[i]))) { reason[i]<-"missing date"; next }
    z<-trimws(raw[i])
    if (format %in% c("unix","unix_ms")) {
      if (!grepl("^-?[0-9]+([.][0-9]+)?$",z)) next
      n<-as.numeric(z)/if(format=="unix_ms")1000 else 1
      if (!is.finite(n) || abs(n)>1e11) next
      values[i]<-n; reason[i]<-""; next
    }
    if (format=="twitter") {
      pattern<-"^[A-Za-z]{3} ([A-Za-z]{3}) ([0-9]{2}) ([0-9]{2}:[0-9]{2}:[0-9]{2}) ([+-][0-9]{4}) ([0-9]{4})$"
      m<-regmatches(z,regexec(pattern,z))[[1]]
      if (!length(m)) next
      month<-match(m[2],month.abb); if(is.na(month))next
      z<-sprintf("%s-%02d-%sT%s%s",m[6],month,m[3],m[4],m[5])
    }
    if (format %in% c("dmy","mdy")) {
      m<-regmatches(z,regexec("^([0-9]{2})/([0-9]{2})/([0-9]{4})(.*)$",z))[[1]]
      if(!length(m))next
      z<-if(format=="dmy")paste0(m[4],"-",m[3],"-",m[2],m[5]) else paste0(m[4],"-",m[2],"-",m[3],m[5])
    }
    pattern<-"^([0-9]{4}-[0-9]{2}-[0-9]{2})(?:[T ]([0-9]{2}):([0-9]{2}):([0-9]{2})([.][0-9]+)?(Z|[+-][0-9]{2}:?[0-9]{2})?)?$"
    m<-regmatches(z,regexec(pattern,z,perl=TRUE))[[1]]
    if (!length(m)) next
    date<-suppressWarnings(as.Date(m[2],format="%Y-%m-%d"))
    if(is.na(date) || as.character(date)!=m[2])next
    has_clock<-nzchar(m[3]); hh<-if(has_clock)as.integer(m[3]) else 0L
    mm<-if(has_clock)as.integer(m[4]) else 0L; ss<-if(has_clock)as.integer(m[5]) else 0L
    if(hh>23 || mm>59 || ss>59)next
    wall<-sprintf("%s %02d:%02d:%02d",m[2],hh,mm,ss)
    offset<-m[7]; tz<-if(nzchar(offset))"UTC" else source_tz
    t<-suppressWarnings(as.POSIXct(strptime(wall,"%Y-%m-%d %H:%M:%S",tz=tz)))
    if(is.na(t) || base::format(t,"%Y-%m-%d %H:%M:%S",tz=tz)!=wall) {
      reason[i]<-"invalid or nonexistent local time"; next
    }
    # Reject duplicated local wall times at the daylight-saving fall-back.
    if(!nzchar(offset) && any(base::format(t+c(-7200,-3600,-1800,1800,3600,7200),"%Y-%m-%d %H:%M:%S",tz=tz)==wall)) {
      reason[i]<-"ambiguous local time: provide a UTC offset"; next
    }
    n<-as.numeric(t)
    if(nzchar(offset) && offset!="Z") {
      o<-gsub(":","",offset,fixed=TRUE); oh<-as.integer(substr(o,2,3)); om<-as.integer(substr(o,4,5))
      if(oh>14 || om>59 || (oh==14 && om!=0))next
      n<-n-(if(substr(o,1,1)=="+")1 else -1)*(oh*3600+om*60)
    }
    values[i]<-n+if(nzchar(m[6]))as.numeric(m[6]) else 0;reason[i]<-""
  }
  data.frame(original=raw,epoch=values,valid=is.finite(values),reason=reason,stringsAsFactors=FALSE)
}
