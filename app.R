# Hebrew Semantic Network Analysis 6.6.1
# Copyright (c) 2026 Haim Hagay. MIT License. See LICENSE and CITATION.cff.

# ---- 0. Character encoding ---------------------------------------------------
# The source files contain Hebrew. In a non-UTF-8 locale (LANG unset: the
# default in Docker images, cron jobs and many Linux servers) R cannot parse
# them and the app does not start; Hebrew literals that are parsed anyway do
# not match the UTF-8 tokens of the corpus. Switch the character type to
# UTF-8 before anything is read.
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "he_IL.UTF-8"))
    if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break
  if (!isTRUE(l10n_info()[["UTF-8"]])) {
    msg <- "This app needs a UTF-8 locale. Start R with LC_ALL=C.UTF-8 (or en_US.UTF-8); on Windows use R 4.2 or later."
    if (.Platform$OS.type == "windows") warning(msg) else stop(msg)
  }
}

# ---- 1. Packages & Environment Setup ----------------------------------------

# Package lists live in R/packages.R (shared with setup.R).
source(file.path("R", "packages.R"), local = TRUE, encoding = "UTF-8")

# Installation is an explicit setup step; opening the app never installs packages.

# Stop with a CLEAR message if a required package is still missing
still_missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(still_missing) > 0) {
  stop("The following required packages are missing: ",
       paste(still_missing, collapse = ", "),
       ". From the project directory run: Rscript setup.R   (see README.md).")
}

# Load required packages
invisible(lapply(pkgs, library, character.only = TRUE))
APP_VERSION <- "6.6.1"
APP_FILE <- "app.R"
for (module in c("research", "language", "inference", "project_io", "temporal", "temporal_shiny", "publication", "network", "morphology", "authors", "compare", "centrality", "reliability"))
  source(file.path("R", paste0(module, ".R")), local = TRUE, encoding = "UTF-8")
# Files whose SHA-256 is recorded in every result's runtime manifest.
code_paths <- function() c(APP_FILE, list.files("R", pattern = "[.]R$", full.names = TRUE, recursive = TRUE), "www/styles.css", "www/workspace.js")

# Flag for the optional ForceAtlas2 layout
has_gephiforr <- requireNamespace("GephiForR", quietly = TRUE)
if (!has_gephiforr) message("Note: GephiForR not available - the ForceAtlas2 layout will fall back to Stress.")

# ---- Hebrew font setup ----
# We deliberately do NOT use showtext here: it takes over all text drawing and
# disables the operating system's font fallback, which is what produces empty
# boxes (tofu) for Hebrew. macOS (quartz), ragg and cairo all render Hebrew
# natively - we only need to pick a font family that exists on this machine.
hebrew_font <- "sans"
try({
  installed_families <- unique(systemfonts::system_fonts()$family)
  for (f in c("Noto Sans Hebrew", "Arial Hebrew", "Arial", "Tahoma", "DejaVu Sans")) {
    if (f %in% installed_families) { hebrew_font <- f; break }
  }
  message("Plot font family: ", hebrew_font)
}, silent = TRUE)

# Set global ggplot theme to support Hebrew fonts
theme_set(theme_graph(base_family = hebrew_font))

# The quartz device draws Hebrew in logical (memory) order without BiDi
# reordering, so letters appear visually reversed. Reversing each Hebrew string
# just before drawing cancels this out. Applied ONLY to plot labels (never to
# the data itself or CSV exports), only to strings containing Hebrew, and only
# on macOS - so deploying to a Linux server will not double-flip the text.
needs_rtl_flip <- isTRUE(capabilities("aqua")[[1]])
# Run-aware flip (see sna_visual_rtl in R/network.R): Hebrew runs are reversed,
# numbers/Latin tokens with internal punctuation ("2020-2021", "3.5%") stay
# intact, and punctuation runs are reversed with mirrored brackets.
fix_rtl <- function(x) {
  x <- as.character(x)
  if (!needs_rtl_flip) return(x)
  sna_visual_rtl(x)
}

# Allow up to 200 MB for CSV uploads
options(shiny.maxRequestSize = 200 * 1024^2)

# CRITICAL for Hebrew on macOS: when the 'ragg' package is installed (it arrived
# as a dependency during the R upgrade), Shiny silently switches its plotting
# device from quartz to ragg. On this machine ragg fails to substitute Hebrew
# glyphs, producing empty boxes. Force Shiny back to the native quartz device,
# which does OS-level font fallback and always renders Hebrew correctly.
# Shiny tries THREE devices in order: ragg -> Cairo -> grDevices::png.
# Both ragg and Cairo fail to render Hebrew on this macOS setup, so disable
# both and force the native quartz path, which always renders Hebrew.
options(shiny.useragg = FALSE)
options(shiny.usecairo = FALSE)
if (capabilities("aqua")) options(bitmapType = "quartz")

# PNG device for ggsave exports. The formals MUST explicitly include
# width/height/units/res: ggsave inspects them to decide what to pass. With an
# anonymous function(...) wrapper, ggsave passed width = 12 / height = 10
# WITHOUT units, png() interpreted them as PIXELS, and every exported PNG came
# out 12x10 pixels - i.e., unusable. This wrapper fixes the export.
quartz_png <- function(filename, width, height, units = "in", res = 300, ...) {
  if (capabilities("aqua")) {
    grDevices::png(filename = filename, width = width, height = height,
                   units = units, res = res, type = "quartz")
  } else {
    grDevices::png(filename = filename, width = width, height = height,
                   units = units, res = res)
  }
}


# ---- 2. User Interface: R/ui.R (styles: www/styles.css) ---------------------
source(file.path("R", "ui.R"), local = TRUE, encoding = "UTF-8")

# =============================================================================
# ---- 3. Server: the preamble below, then the parts in R/server/ -------------
# =============================================================================

server <- function(input, output, session){
  set.seed(123)
  liveInput <- input
  inputOverrides <- reactiveValues()
  restoredDefaults <- reactiveValues()
  inputBaseline <- new.env(parent=emptyenv())
  input <- structure(list(read=function(id) {
    pending<-inputOverrides[[id]]
    current<-liveInput[[id]]
    if(!is.null(pending) && identical(current,inputBaseline[[id]])) pending$value else current
  }),class="sna_input_proxy")
  observe({
    pending<-reactiveValuesToList(inputOverrides)
    for(id in names(pending)) if(!is.null(pending[[id]]) && !identical(liveInput[[id]],inputBaseline[[id]])) inputOverrides[[id]]<-NULL
  })
  allInputs <- function() {
    values<-reactiveValuesToList(liveInput)
    pending<-reactiveValuesToList(inputOverrides)
    for(id in names(pending))if(!is.null(pending[[id]]))values[id]<-list(input[[id]])
    values
  }

  # The server parts share this function environment (local = TRUE).
  for (part in c("helpers.R", "data.R", "processing.R", "word_scores.R", "vocabulary.R", "network.R", "layout_interactive.R", "compare_stability.R", "validation.R", "plots_exports.R"))
    source(file.path("R", "server", part), local = TRUE, encoding = "UTF-8")
}

# ===========================================================================
# ---- 15. Run Application --------------------------------------------------
# ===========================================================================
shinyApp(ui, server)
