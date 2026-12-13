# Explicit, auditable language preprocessing for semantic network analysis.
# No stemming, prefix stripping, language detection, translation or automatic
# lemmatization is performed here. Corpus-specific lemma/alias decisions belong
# in the application's saved Original/Replacement mapping table.

sna_language_config <- function(config = list()) {
  defaults <- list(
    language = "he", use_builtin = TRUE, preserve_negation = FALSE,
    lowercase = TRUE, normalize_quotes = FALSE, normalize_maqaf = FALSE,
    strip_niqqud = FALSE, remove_punct = TRUE, remove_numbers = TRUE,
    remove_symbols = TRUE, remove_url = TRUE, remove_hashtags = TRUE,
    remove_mentions = TRUE, repair_url_fragments = FALSE, attach_negation = FALSE,
    protected_terms = character(), complex_negation = FALSE
  )
  if (!is.list(config) || (length(config) &&
      (is.null(names(config)) || anyNA(names(config)) || any(!nzchar(names(config))) ||
       anyDuplicated(names(config)))))
    stop("Language configuration must be a uniquely named list.")
  unknown <- setdiff(names(config), names(defaults))
  if (length(unknown)) stop("Unknown language setting: ", paste(unknown, collapse = ", "))
  defaults[names(config)] <- config
  if (!is.character(defaults$language) || length(defaults$language) != 1L ||
      is.na(defaults$language) || !defaults$language %in% c("he", "en", "mixed"))
    stop("Language must be he, en or mixed.")
  if (!is.character(defaults$protected_terms) || anyNA(defaults$protected_terms))
    stop("Protected terms must be a character vector without missing values.")
  for (key in setdiff(names(defaults), c("language", "protected_terms"))) {
    value <- defaults[[key]]
    if (!is.logical(value) || length(value) != 1L || is.na(value))
      stop("Language setting '", key, "' must be TRUE or FALSE.")
  }
  defaults
}

sna_normalize_text <- function(text, config = list()) {
  config <- sna_language_config(config)
  text <- stringi::stri_trans_nfc(as.character(text))
  if (config$normalize_quotes) {
    # Hebrew geresh/gershayim and typographic quote variants -> ASCII quotes.
    text <- stringi::stri_replace_all_regex(text, "[\u05F3\u2018\u2019\u201B]", "'")
    text <- stringi::stri_replace_all_regex(text, "[\u05F4\u201C\u201D\u201F]", '"')
  }
  if (config$normalize_maqaf)
    text <- stringi::stri_replace_all_fixed(text, "\u05BE", "-")
  if (config$strip_niqqud) {
    # Hebrew combining vowel/cantillation marks only. Preserve maqaf, paseq,
    # sof pasuq and all non-Hebrew diacritics (e.g. an accented English loanword).
    text <- stringi::stri_replace_all_regex(
      text, "[\\x{0591}-\\x{05BD}\\x{05BF}\\x{05C1}\\x{05C2}\\x{05C4}\\x{05C5}\\x{05C7}]", "")
  }
  if (config$remove_url && config$repair_url_fragments) text <- sna_strip_url_fragments(text)
  if (config$lowercase) text <- stringi::stri_trans_tolower(text)
  text
}

# X/Twitter previews split links with spaces ("https:// x.com/user/stat
# /user/status/123 …"), so standard URL detection misses the pieces and they
# become vocabulary. Remove: links (rejoined first), whitespace-delimited chunks
# that contain a slash next to Latin letters or long digit runs, bare domain
# names, and the truncation mark. Hebrew text with slashes (ו/או, 7/06) stays.
sna_strip_url_fragments <- function(text) {
  text <- stringi::stri_replace_all_regex(text, "(https?://|www\\.)\\s+", "$1")
  text <- stringi::stri_replace_all_regex(text, "\\S*(https?://|www\\.)\\S*", " ")
  # Link remnants only: two or more slashes in a chunk that contains Latin
  # letters (/user/status/123), a slash next to a long digit run, or a
  # trailing slash. Ordinary words with one slash (and/or, AI/ML, he/she,
  # km/h, ו/או) are kept, and so are Hebrew lists and dates with several
  # slashes (ימין/מרכז/שמאל, 7/06/2023).
  text <- stringi::stri_replace_all_regex(text,
    "(?<!\\S)(?=\\S*[A-Za-z])\\S*/\\S*/\\S*(?!\\S)|(?<!\\S)\\S*(?:/\\d{5,}|\\d{5,}/)\\S*(?!\\S)", " ")
  text <- stringi::stri_replace_all_regex(text, "(?<!\\S)\\S*[A-Za-z0-9]/(?!\\S)", " ")
  text <- stringi::stri_replace_all_regex(text,
    "(?<!\\S)[A-Za-z0-9-]+(?:\\.[A-Za-z0-9-]+)*\\.(?:com|co\\.il|org|net|il|ly|io|me|biz|info|news|tv|plus|gov|edu)(?:/\\S*)?(?!\\S)", " ")
  stringi::stri_replace_all_regex(text, "\\s*\u2026\\s*$", "")
}

sna_prefixed_negation_bases <- function() c(
  "לא", "אין", "בלי", "ללא", "אינו", "אינה", "אינם", "אינן",
  "איננו", "אינני", "אינך", "אינכם", "אינכן", "בלתי"
)

sna_negation_prefixes <- function() c("ו", "ש", "כש", "וש", "וכש")

# Base form of a Hebrew negation written with a prefix (שלא -> לא).
sna_negation_base <- function(x) {
  base <- sna_prefixed_negation_bases()
  out <- x
  for (p in sna_negation_prefixes()) {
    hit <- startsWith(x, p) & substring(x, nchar(p) + 1) %in% base
    out[hit] <- substring(x[hit], nchar(p) + 1)
  }
  out
}

sna_negation_terms <- function(language = "mixed") {
  language <- sna_language_config(list(language = language))$language
  # "אל" is not listed: in news text it is mostly the preposition "to"
  # (פנה אל הציבור), not the imperative negation. Negations written with a
  # conjunction / relative prefix (ולא, שלא, כשאין ...) are added below.
  he_base <- sna_prefixed_negation_bases()
  he <- unique(c(he_base, as.vector(outer(sna_negation_prefixes(), he_base, paste0))))
  en <- c("no", "not", "nor", "never", "none", "neither", "nobody", "nothing",
          "nowhere", "without", "cannot", "can't", "couldn't", "didn't", "doesn't",
          "don't", "hadn't", "hasn't", "haven't", "isn't", "mustn't", "needn't",
          "shouldn't", "wasn't", "weren't", "won't", "wouldn't", "ain't", "aren't",
          "shan't", "oughtn't")
  en <- unique(c(en, stringi::stri_replace_all_fixed(en, "'", "\u2019")))
  switch(language, he = he, en = en, mixed = c(he, en))
}

sna_effective_stopwords <- function(custom = character(), config = list()) {
  config <- sna_language_config(config)
  if (!is.character(custom)) stop("Custom stopwords must be a character vector.")
  # Removal remains case-insensitive, even when corpus case is retained. The
  # saved effective list therefore records the actual lower-case match keys.
  match_config <- config
  match_config$lowercase <- TRUE
  normalize_words <- function(x) {
    x <- sna_normalize_text(x, match_config)
    x <- stringi::stri_trim_both(x)
    unique(x[!is.na(x) & nzchar(x)])
  }
  custom_words <- normalize_words(custom)
  entries <- data.frame(term = custom_words, source = rep("custom", length(custom_words)),
                        stringsAsFactors = FALSE)
  languages <- if (config$language == "mixed") c("he", "en") else config$language
  if (config$use_builtin) {
    for (lang in languages) {
      words <- normalize_words(quanteda::stopwords(lang, source = "stopwords-iso"))
      entries <- rbind(entries, data.frame(term = words,
                         source = paste0("stopwords-iso:", lang), stringsAsFactors = FALSE))
    }
  }
  protected <- if (config$preserve_negation)
    normalize_words(sna_negation_terms(config$language)) else character()
  entries$excluded_for_negation <- entries$term %in% protected
  exceptions <- unique(sna_normalize_text(config$protected_terms, config))
  exceptions <- exceptions[nzchar(exceptions)]
  # Stopwords are matched without regard to case. With case retained, only
  # the listed spelling is exempt, e.g. US, while "us" stays a stopword.
  keys <- stringi::stri_trans_tolower(exceptions)
  entries$protected_spelling <- rep("", nrow(entries))
  if (length(keys)) {
    spells <- vapply(split(exceptions, keys), paste, collapse = " | ", FUN.VALUE = character(1))
    hit <- entries$term %in% keys
    entries$protected_spelling[hit] <- spells[entries$term[hit]]
  }
  entries <- unique(entries)
  entries <- entries[order(entries$term, entries$source, method = "radix"), , drop = FALSE]
  rownames(entries) <- NULL
  words <- sort(unique(entries$term[!entries$excluded_for_negation]), method = "radix")
  if (config$lowercase) words <- setdiff(words, exceptions)
  list(words = words, exceptions = exceptions, audit = entries, protected_negations = sort(protected, method = "radix"),
       source = if (config$use_builtin) "stopwords-iso" else "custom only",
       config = config)
}

sna_filter_stopwords <- function(tok, sw, exceptions = character()) {
  if (!length(sw)) return(tok)
  if (length(exceptions)) {
    types <- quanteda::types(tok)
    remove <- types[stringi::stri_trans_tolower(types) %in% sw & !types %in% exceptions]
    if (!length(remove)) return(tok)
    return(quanteda::tokens_remove(tok, remove, valuetype = "fixed", case_insensitive = FALSE, padding = TRUE))
  }
  quanteda::tokens_remove(tok, sw, valuetype = "fixed", case_insensitive = TRUE, padding = TRUE)
}

sna_corpus_from_data <- function(data, text_column) {
  # Replace genuine missing responses only in the analytical copy. Literal
  # "NA" may be real source text and must not silently be deleted.
  data[[text_column]] <- as.character(data[[text_column]])
  data[[text_column]][is.na(data[[text_column]])] <- ""
  quanteda::corpus(data, text_field = text_column)
}

# Marker placed after sentence-final punctuation while negations are attached
# (see sna_attach_negation). It is removed again without leaving a position.
sna_negation_break <- "snanegbreak7c2e"

sna_tokenize_language <- function(text, config = list(), sentence_marker = NULL) {
  config <- sna_language_config(config)
  normalized <- sna_normalize_text(text, config)
  normalized[is.na(normalized)] <- ""
  if (!is.null(sentence_marker)) {
    normalized <- stringi::stri_replace_all_regex(normalized,
      "([.!?\u2026;:]+[\"'\u05F4\u201D)\\]]*)(?=\\s|$)", paste0("$1 ", sentence_marker))
    # Compact social posts may omit a space before the next Hebrew sentence.
    # Avoid dots within identifiers, internal apostrophes and URL query strings.
    normalized <- stringi::stri_replace_all_regex(normalized,
      "(?<=[א-ת])([!?]+)(?=[א-ת])", paste0("$1 ", sentence_marker, " "))
  }
  if (inherits(text, "corpus")) {
    normalized <- quanteda::corpus(normalized, docnames = quanteda::docnames(text),
                                  docvars = quanteda::docvars(text))
  }
  quanteda::tokens(normalized, remove_punct = config$remove_punct,
                   remove_numbers = config$remove_numbers,
                   remove_symbols = config$remove_symbols,
                   remove_url = config$remove_url, split_hyphens = FALSE,
                   split_tags = FALSE, padding = TRUE)
}

# Negation as part of the phrase it negates: "לא מוכן" -> "לא_מוכן",
# "אין תשובה" -> "אין_תשובה". Run AFTER stopword removal (negations must be
# protected), so a removed function word in between is skipped ("לא היה ברור"
# -> "לא_ברור" when "היה" is a stopword). A negation with no content word
# within `max_gap` positions, or followed by another negation, is dropped.
# Padding is kept, so window distances are unchanged.
# A removed punctuation mark leaves the same padding as a removed stopword, so
# "הוא אמר לא. הממשלה תתכנס" used to give לא_הממשלה. When the tokens carry
# `breaker` (sna_tokenize_language(sentence_marker = )), the search stops at
# the end of the sentence; the marker is then removed without a position.
sna_attach_negation <- function(tok, negations, max_gap = 2, concatenator = "_", breaker = sna_negation_break, before_stopwords = NULL) {
  negations <- unique(stringi::stri_trans_tolower(negations[nzchar(negations)]))
  vals <- as.list(tok)
  raw <- if (!is.null(before_stopwords)) as.list(before_stopwords)
  if (!is.null(raw) && !identical(lengths(raw), lengths(vals))) stop("Negation token positions are not aligned.")
  vals <- lapply(seq_along(vals), function(doc) {
    x <- vals[[doc]]
    # Match case-insensitively, but emit the original spelling in a compound.
    key <- stringi::stri_trans_tolower(x)
    k <- which(key %in% negations)
    if (!length(k)) return(x)
    # Protect fixed expressions before removing their internal function words.
    # Do not infer the polarity of a double negative. Keep both negators.
    if (!is.null(raw)) {
      literal <- raw[[doc]]
      lower <- stringi::stri_trans_tolower(literal)
      for (i in k) {
        if (key[i] == "" || i >= length(x)) next
        base <- sna_negation_base(key[i])
        next_word <- lower[i+1L]
        width <- 0L
        if ((base == "לא" && next_word %in% c("רק","בהכרח","תמיד","פחות","יותר")) ||
            (base %in% c("אין","ללא","בלי") && next_word == "ספק") ||
            (base == "not" && next_word %in% c("only","necessarily","always"))) width <- 2L
        if (base == "לא" && next_word == "כל" && i+2L <= length(x) && lower[i+2L] == "כך") width <- 3L
        if (next_word %in% negations) width <- 2L
        if (!width) next
        if ((next_word %in% negations || width == 3L) && i+width <= length(x) &&
            nzchar(x[i+width]) && !key[i+width] %in% c(negations, breaker)) width <- width+1L
        span <- i:(i+width-1L)
        parts <- literal[span]
        parts[1] <- sna_negation_base(parts[1])
        x[span] <- key[span] <- ""
        x[tail(span, 1L)] <- paste(parts, collapse = concatenator)
      }
    }
    for (i in k) {
      if (!key[i] %in% negations) next
      j <- seq.int(i + 1, length.out = max(0, min(max_gap + 1, length(x) - i)))
      stop_at <- which(x[j] == breaker)[1]
      j <- if (is.na(stop_at)) head(j, max_gap) else j[seq_len(stop_at - 1)]
      j <- j[nzchar(x[j])]
      if (length(j) && !key[j[1]] %in% negations) {
        # prefixed negations join in their base form: שלא יגיע -> לא_יגיע
        x[j[1]] <- paste0(sna_negation_base(x[i]), concatenator, x[j[1]])
      }
      x[i] <- ""
    }
    x
  })
  sentinel <- "SNANEGPADDING7C2E"
  while (any(vapply(vals, function(x) sentinel %in% x, logical(1)))) sentinel <- paste0(sentinel, "X")
  vals <- lapply(vals, function(x) { x[x == ""] <- sentinel; x })
  names(vals) <- quanteda::docnames(tok)
  out <- quanteda::tokens_remove(quanteda::as.tokens(vals), sentinel, valuetype = "fixed", padding = TRUE)
  out <- quanteda::tokens_remove(out, breaker, valuetype = "fixed", case_insensitive = FALSE, padding = FALSE)
  quanteda::docvars(out) <- quanteda::docvars(tok)
  out
}

sna_remove_social_tokens <- function(tokens, config = list()) {
  config <- sna_language_config(config)
  patterns <- c(if (config$remove_hashtags) "^#", if (config$remove_mentions) "^@")
  if (length(patterns)) quanteda::tokens_remove(tokens, patterns, valuetype = "regex",
                                               padding = TRUE) else tokens
}
