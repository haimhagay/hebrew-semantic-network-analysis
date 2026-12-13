# Presentation aliases: original terms always remain the analytical identifiers.
sna_validate_labels <- function(mapping) {
  if(!is.data.frame(mapping)||!identical(names(mapping),c("Original","Label")) ||
     anyNA(mapping)||any(!nzchar(trimws(mapping$Original)))||any(!nzchar(trimws(mapping$Label))) ||
     anyDuplicated(mapping$Original))stop("Labels require unique Original terms and nonempty Label values.")
  if(any(grepl("[\r\n\t]",mapping$Label)))stop("Publication labels must be single-line text.")
  invisible(TRUE)
}
sna_set_label <- function(mapping,term,label) {
  sna_validate_labels(mapping)
  if(length(term)!=1 || is.na(term)||!nzchar(term)||length(label)!=1||is.na(label))stop("Select one term and enter a label.")
  label<-stringi::stri_trans_nfc(trimws(label))
  mapping<-mapping[mapping$Original!=term,,drop=FALSE]
  if(nzchar(label))mapping<-rbind(mapping,data.frame(Original=term,Label=label))
  rownames(mapping)<-NULL;sna_validate_labels(mapping);mapping
}
sna_publication_labels <- function(terms,mapping) {
  sna_validate_labels(mapping)
  terms<-as.character(terms);unique_terms<-unique(terms)
  labels<-mapping$Label[match(unique_terms,mapping$Original)]
  labels[is.na(labels)]<-unique_terms[is.na(labels)]
  duplicates<-duplicated(labels)|duplicated(labels,fromLast=TRUE)
  labels[duplicates]<-paste0(labels[duplicates]," [",unique_terms[duplicates],"]")
  # Guard even against a user-supplied alias matching the disambiguated text.
  if(anyDuplicated(labels))labels<-paste0(labels," {",seq_along(labels),"}")
  labels[match(terms,unique_terms)]
}
