# Hebrew morphology: SUGGESTED vocabulary mappings for researcher approval.
# Nothing here changes tokens. Each function returns candidate rows
# (Original -> Suggested) with evidence; accepted rows are appended to the
# saved Original/Replacement mapping table, so every decision stays auditable.

sna_morph_empty <- function() data.frame(Original = character(), Suggested = character(), Source = character(),
  Freq_original = numeric(), Freq_suggested = numeric(), Confidence = character(), stringsAsFactors = FALSE)

# Valid Hebrew prefix sequences: [ו][ש|כש][ב|כ|ל|מ][ה]. The definite article
# ה is written only without a preposition or after מ (מה-): after ב/כ/ל it is
# absorbed into the vowel (בבית, not בהבית). Sequences such as בה/לה/כה are not
# prefixes; they begin infinitives and other words (להילחם, בהחלט).
sna_hebrew_prefixes <- function() {
  combos <- expand.grid(conj = c("", "\u05D5"), sub = c("", "\u05E9", "\u05DB\u05E9"),
                        prep_def = c("", "\u05D4", "\u05D1", "\u05DB", "\u05DC", "\u05DE", "\u05DE\u05D4"),
                        stringsAsFactors = FALSE)
  p <- unique(paste0(combos$conj, combos$sub, combos$prep_def))
  p <- p[nzchar(p)]
  p[order(-nchar(p), p)]
}

# Corpus evidence: a word is a prefixed form of a stem that itself occurs in
# the corpus. The longest valid prefix with an attested stem wins (so
# "ובכנסת" goes straight to "כנסת"). Confidence is "high" only when the stem
# is clearly the more common form (>= 2x); otherwise "check" (e.g. "בחירות"
# vs "חירות", "מדינה" vs "דינה" are left for the researcher).
sna_prefix_candidates <- function(terms, freq, min_stem_chars = 3, min_stem_freq = 2) {
  terms <- as.character(terms); freq <- as.numeric(freq)
  heb <- stringi::stri_detect_regex(terms, "^\\p{Hebrew}+$")
  vocab_freq <- stats::setNames(freq, terms)
  best <- rep(NA_character_, length(terms))
  for (p in sna_hebrew_prefixes()) {                 # longest prefixes first
    todo <- heb & is.na(best) & startsWith(terms, p) & nchar(terms) - nchar(p) >= min_stem_chars
    if (!any(todo)) next
    stem <- substring(terms[todo], nchar(p) + 1)
    sf <- vocab_freq[stem]
    ok <- !is.na(sf) & sf >= min_stem_freq
    best[which(todo)[ok]] <- stem[ok]
  }
  k <- which(!is.na(best))
  if (!length(k)) return(sna_morph_empty())
  sf <- unname(vocab_freq[best[k]])
  data.frame(Original = terms[k], Suggested = best[k], Source = "corpus prefix",
             Freq_original = freq[k], Freq_suggested = sf,
             Confidence = ifelse(sf >= 2 * freq[k], "high", "check"), stringsAsFactors = FALSE)
}

# UDPipe (Universal Dependencies, Hebrew HTB model): split each word type into
# prefix clitics + content word + attached pronoun suffixes. The content word is
# identified structurally (prefix letters before it, "_x" suffix parts after
# it), not by POS, because the model sometimes mislabels prefix parts.
# mode "segment": content word's surface form (prefixes / suffixes removed).
# mode "lemma": content word's lemma (also merges plural / inflected forms;
#   the model's lemmas are imperfect, so all lemma rows are marked "check").
sna_udpipe_parse_types <- function(annotation) {
  empty <- data.frame(Original = character(), segment = character(), lemma = character(), split = logical())
  a <- annotation[!grepl("-", annotation$token_id, fixed = TRUE), , drop = FALSE]   # word rows only
  if (!nrow(a)) return(empty)
  # One pass over the annotation (rows of a type are contiguous); the former
  # per-type scan of the whole table was quadratic in the vocabulary size.
  groups <- split(seq_len(nrow(a)), factor(a$doc_id, levels = unique(a$doc_id)))
  suffix <- startsWith(a$token, "_")
  clean <- gsub("_", "", a$token, fixed = TRUE)
  lemma <- gsub("_", "", a$lemma, fixed = TRUE)
  prefix_like <- stringi::stri_detect_regex(clean, "^[\u05D5\u05D4\u05D1\u05DB\u05DC\u05DE\u05E9]{1,3}$")
  hit <- vapply(groups, function(ix) {
    sfx <- suffix[ix]
    if (all(sfx)) return(NA_integer_)
    pfx <- !sfx & prefix_like[ix] & seq_along(ix) < max(which(!sfx))
    content <- which(!sfx & !pfx & !prefix_like[ix])     # a lone ל / ב (לך, בו) is not a base word
    if (length(content) != 1L) NA_integer_ else ix[content]
  }, integer(1))
  n_rows <- lengths(groups)
  keep <- !is.na(hit)
  if (!any(keep)) return(empty)
  data.frame(Original = names(groups)[keep], segment = clean[hit[keep]], lemma = lemma[hit[keep]],
             split = n_rows[keep] > 1, stringsAsFactors = FALSE, row.names = NULL)
}

sna_udpipe_candidates <- function(terms, freq, model, mode = c("segment", "lemma"), min_stem_chars = 3) {
  mode <- match.arg(mode)
  terms <- as.character(terms); freq <- as.numeric(freq)
  heb <- stringi::stri_detect_regex(terms, "^\\p{Hebrew}+$")
  if (!any(heb)) return(sna_morph_empty())
  ann <- as.data.frame(udpipe::udpipe_annotate(model, x = terms[heb], doc_id = terms[heb], parser = "none"),
                       stringsAsFactors = FALSE)
  p <- sna_udpipe_parse_types(ann)
  unsplit <- p$Original[!p$split]
  target <- if (mode == "segment") ifelse(p$split, p$segment, NA_character_) else p$lemma
  keep <- !is.na(target) & nchar(target) >= min_stem_chars & target != p$Original &
    stringi::stri_detect_regex(target, "^\\p{Hebrew}+$")
  # In standard spelling the article is absorbed after ב / כ / ל (לבית, not
  # להבית), so a removed part ending in בה / כה / לה means the model took the
  # word's own ה as an article, typically an infinitive or a hif'il form
  # (להיקרא -> יקרא, להנפיק -> נפיק). Such splits are dropped.
  removed <- ifelse(endsWith(p$Original, target), substr(p$Original, 1, nchar(p$Original) - nchar(target)), "")
  keep <- keep & !stringi::stri_detect_regex(removed, "[בכל]ה$")
  p <- p[keep, , drop = FALSE]; target <- target[keep]
  if (!nrow(p)) return(structure(sna_morph_empty(), unsplit = unsplit))
  vf <- stats::setNames(freq, terms)
  fo <- unname(vf[p$Original]); fs <- unname(vf[target]); fs[is.na(fs)] <- 0
  src <- ifelse(p$split & target == p$segment, "UDPipe prefixes", "UDPipe lemma")
  structure(data.frame(Original = p$Original, Suggested = target, Source = src,
             Freq_original = fo, Freq_suggested = fs,
             Confidence = ifelse(src == "UDPipe prefixes" & fs > 0, "high", "check"), stringsAsFactors = FALSE),
            unsplit = unsplit)
}

# Merge candidate lists. Where methods agree the row is "very high" (source
# "agree"); where they disagree, the corpus-attested suggestion is kept and
# the row is marked "check". Terms already mapped are dropped.
sna_combine_morph <- function(..., existing = character(), unsplit = character()) {
  x <- do.call(rbind, lapply(list(sna_morph_empty(), ...), function(d) { attr(d, "unsplit") <- NULL; d }))
  # The model read these words as having no prefix. A split it disputes is
  # always left for the researcher ("check"), however frequent the base word
  # is. For example, שמים can be a word in its own right.
  disputed <- x$Source == "corpus prefix" & x$Original %in% unsplit
  x$Confidence[disputed] <- "check"
  x$Source[disputed] <- "corpus prefix (UDPipe: no prefix)"
  x <- x[!x$Original %in% existing & x$Original != x$Suggested, , drop = FALSE]
  if (!nrow(x)) return(sna_morph_empty())
  rows <- lapply(split(x, x$Original), function(d) {
    if (length(unique(d$Suggested)) == 1L) {
      r <- d[1, ]
      if (length(unique(d$Source)) > 1L) {
        r$Source <- paste0("agree (", paste(unique(d$Source), collapse = " + "), ")")
        r$Confidence <- "very high"
      }
      return(r)
    }
    d <- d[order(-d$Freq_suggested), ]
    r <- d[1, ]; r$Confidence <- "check"
    r$Source <- paste0(r$Source, "; alternatives: ", paste(unique(d$Suggested[-1]), collapse = ", "))
    r
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out[order(match(out$Confidence, c("very high","high","check")), -out$Freq_original, out$Original), , drop = FALSE]
}

# Locate or download the Hebrew UDPipe model (about 15 MB) into `dir`.
sna_udpipe_model <- function(dir = "models", download = FALSE) {
  if (!requireNamespace("udpipe", quietly = TRUE)) stop("Install the 'udpipe' package for model-based suggestions.")
  f <- list.files(dir, pattern = "^hebrew-htb.*[.]udpipe$", full.names = TRUE)
  if (!length(f)) {
    if (!download) stop("Hebrew UDPipe model not found in '", dir, "'. Download it first.")
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    d <- udpipe::udpipe_download_model("hebrew-htb", model_dir = dir)
    if (isTRUE(d$download_failed)) stop("Model download failed: ", d$download_message)
    f <- d$file_model
  }
  udpipe::udpipe_load_model(f[1])
}
