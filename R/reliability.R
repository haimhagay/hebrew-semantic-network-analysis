# Inter-coder reliability for the human coding of edge evidence.
# Krippendorff's alpha (Krippendorff 2011, "Computing Krippendorff's
# alpha-reliability") via the coincidence matrix; any number of coders,
# missing values allowed, nominal / ordinal / interval / ratio metrics.

# x: matrix units x coders (NA = not coded).
sna_krippendorff_alpha <- function(x, level = c("nominal", "ordinal", "interval", "ratio")) {
  level <- match.arg(level)
  x <- as.matrix(x)
  if (level != "nominal") {
    v <- suppressWarnings(as.numeric(x))
    if (any(!is.na(x) & !is.finite(v)) || any(is.nan(v))) stop("Numeric codes must be finite.")
    if (level == "ratio" && any(v < 0, na.rm = TRUE)) stop("Ratio codes must be nonnegative.")
    x <- matrix(v, nrow(x))
  }
  m <- rowSums(!is.na(x))
  x <- x[m >= 2, , drop = FALSE]; m <- m[m >= 2]
  if (!nrow(x)) stop("No unit was coded by at least two coders.")
  vals <- sort(unique(stats::na.omit(as.vector(x))))
  K <- length(vals)
  o <- matrix(0, K, K)
  for (u in seq_len(nrow(x))) {
    v <- match(stats::na.omit(x[u, ]), vals)
    tab <- tabulate(v, K)
    pair <- outer(tab, tab) - diag(tab, nrow = K)      # ordered pairs from different coders
    o <- o + pair / (m[u] - 1)
  }
  nc <- rowSums(o); n <- sum(nc)
  # One category only: no variation, so expected disagreement is 0 and alpha
  # is undefined (Krippendorff 2011), not 1.
  if (K == 1) return(list(alpha = NA_real_, units = nrow(x), pairable_values = n, categories = K))
  d2 <- switch(level,
    nominal = 1 - diag(K),
    interval = outer(vals, vals, function(a, b) (a - b)^2),
    ratio = outer(vals, vals, function(a, b) ifelse(a + b == 0, 0, ((a - b) / (a + b))^2)),
    ordinal = {
      cs <- cumsum(nc)
      outer(seq_len(K), seq_len(K), function(i, j) {
        lo <- pmin(i, j); hi <- pmax(i, j)
        (cs[hi] - c(0, cs)[lo] - (nc[i] + nc[j]) / 2)^2
      })
    })
  Do <- sum(o * d2) / n
  De <- sum(outer(nc, nc) * d2) / (n * (n - 1))
  list(alpha = if (De == 0) NA_real_ else 1 - Do / De, units = nrow(x), pairable_values = n, categories = K)
}

# Keep all coded edges of a sampled document together.
sna_alpha_bootstrap <- function(x, level = "nominal", B = 1000, seed = 1, documents = seq_len(nrow(x))) {
  x <- as.matrix(x)
  if (length(documents) != nrow(x) || anyNA(documents)) stop("Document IDs must align with coded units.")
  keep <- rowSums(!is.na(x)) >= 2
  if (!any(keep)) stop("No pairable units.")
  rows <- split(which(keep), factor(documents[keep], levels = unique(documents[keep])))
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had) assign(".Random.seed", old, envir = .GlobalEnv) else
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  a <- vapply(seq_len(B), function(b) {
    draw <- sample.int(length(rows), length(rows), replace = TRUE)
    xb <- x[unlist(rows[draw], use.names = FALSE), , drop = FALSE]
    sna_krippendorff_alpha(xb, level)$alpha
  }, numeric(1))
  valid <- sum(is.finite(a))
  ci <- if (valid == B && length(rows) >= 2) stats::quantile(a, c(.025, .975), names = FALSE) else c(NA_real_, NA_real_)
  structure(ci, valid = valid, requested = B, documents = length(rows))
}

sna_evidence_hash <- function(d, text_column) {
  fields <- c(".sna_run_id", ".sna_source_row", ".sna_edge_from", ".sna_edge_to", text_column)
  vapply(seq_len(nrow(d)), function(i) {
    values <- vapply(fields, function(k) enc2utf8(as.character(d[[k]][i])), character(1), USE.NAMES = FALSE)
    digest::digest(values, algo = "sha256", serializeVersion = 3)
  }, character(1))
}

# Coded evidence files -> units x coders matrix. Unit = edge + source row
# (the exported evidence identifies both); coder = coder_id (or the file name
# when coder_id is empty); value = code. Duplicate codes by the same coder for
# the same unit are an error.
sna_coding_matrix <- function(files, file_names = basename(files), network = NULL) {
  long <- do.call(rbind, lapply(seq_along(files), function(i) {
    # "UTF-8-BOM": the app's exports (and Excel's "CSV UTF-8") start with a byte-order mark
    d <- utils::read.csv(files[i], colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8-BOM", encoding = "UTF-8", na.strings = "")
    need <- c(".sna_edge_from", ".sna_edge_to", ".sna_run_id", ".sna_source_row", "code")
    if (!all(need %in% names(d))) stop(sprintf("'%s' is not an evidence-coding export (needs %s).", file_names[i], paste(need, collapse = ", ")))
    if (!nrow(d) || anyDuplicated(names(d)) ||
        any(vapply(d[setdiff(need, "code")], function(v) anyNA(v) || any(!nzchar(trimws(v))), logical(1))))
      stop("Evidence needs unambiguous columns and complete run, row and edge identifiers.")
    row <- d$.sna_source_row
    text_column <- if (is.null(network)) "text" else network$settings$text_column
    if (".sna_text_column" %in% names(d)) {
      columns <- unique(d$.sna_text_column)
      if (length(columns) != 1 || is.na(columns) || !nzchar(columns))
        stop("The coded files must use the same text column as the network.")
      text_column <- columns
    }
    if (!text_column %in% names(d) || anyNA(d[[text_column]]))
      stop("Missing original evidence text. For legacy exports, load the original saved network.")
    if (".sna_item_hash" %in% names(d) && !identical(d$.sna_item_hash, sna_evidence_hash(d, text_column)))
      stop("Evidence text or identifiers changed since export. Use the original sample.")
    if (!is.null(network)) {
      source <- network$snapshot$data
      idx <- match(row, source$.sna_source_row)
      if (any(d$.sna_run_id != network$run_id) || anyNA(idx) || anyDuplicated(source$.sna_source_row) ||
          !all(sna_edge_key(d$.sna_edge_from, d$.sna_edge_to) %in% sna_edge_key(network$edges$from, network$edges$to)) ||
          !identical(unname(d[[text_column]]), unname(as.character(source[[network$settings$text_column]][idx]))))
        stop("Evidence does not match this network. Load the original saved project and check the source rows.")
    }
    coder <- if ("coder_id" %in% names(d)) d$coder_id else rep(NA_character_, nrow(d))
    coder[is.na(coder) | !nzchar(trimws(coder))] <- tools::file_path_sans_ext(file_names[i])
    data.frame(run = d$.sna_run_id, document = row, text = d[[text_column]], column = text_column,
               edge = paste(d$.sna_edge_from, d$.sna_edge_to, sep = " — "), unit = paste(d$.sna_edge_from, d$.sna_edge_to, row, sep = "\u001f"),
               coder = trimws(coder), code = trimws(d$code), stringsAsFactors = FALSE)
  }))
  if (length(unique(long$run)) != 1 || length(unique(long$column)) != 1)
    stop("Combine evidence from a single network run and text column.")
  if (anyDuplicated(unique(long[c("document", "text")])$document))
    stop("Conflicting text for the same source row.")
  long <- long[!is.na(long$code) & nzchar(long$code) & long$code != "NA", , drop = FALSE]
  if (!nrow(long)) stop("No codes found in the uploaded files.")
  if (anyDuplicated(long[, c("unit", "coder")])) stop("A coder coded the same document of the same edge more than once.")
  units <- unique(long$unit); coders <- sort(unique(long$coder))
  x <- matrix(NA_character_, length(units), length(coders), dimnames = list(units, coders))
  x[cbind(match(long$unit, units), match(long$coder, coders))] <- long$code
  idx <- match(units, long$unit)
  list(matrix = x, edge = long$edge[idx], documents = long$document[idx], coders = coders)
}
