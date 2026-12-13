# User interface. Sourced by app.R; styles are in www/styles.css.

# =============================================================================
# ---- 2. User Interface (UI) -------------------------------------------------
# =============================================================================

# ---- UI helper: collapsible control section (native <details>, no JS deps) --
ctrl_section <- function(title, ..., open = FALSE, icon_name = NULL, note = NULL) {
  # note = "live"  -> changes take effect immediately on the current plot
  # note = "build" -> changes require clicking "Build Network"
  note_span <- if (identical(note, "live")) span(class = "sec-note live", "Live")
  else if (identical(note, "build")) span(class = "sec-note build", "Rebuild")
  args <- list(
    class = "ctrl-group",
    tags$summary(
      div(class = "sum-left",
          if (!is.null(icon_name)) icon(icon_name),
          span(title)),
      note_span
    ),
    div(class = "ctrl-body", ...)
  )
  if (open) args$open <- NA
  do.call(tags$details, args)
}

# Modern Bootstrap 5 theme (bslib ships with Shiny). The Hebrew-capable system
# font stack avoids any web-font download, so the app works offline too.
app_theme <- bslib::bs_theme(
  version   = 5,
  bg        = "#ffffff",
  fg        = "#1d2b3a",
  primary   = "#006e67",
  secondary = "#64748b",
  success   = "#087469",
  base_font = 'system-ui, -apple-system, "Segoe UI", Roboto, "Helvetica Neue", Arial, "Noto Sans Hebrew", sans-serif',
  "border-radius" = "0.5rem"
)

# Inline vectors work offline, including in packaged research projects.
glyph <- function(name, size = 20) {
  path <- switch(name,
    data = "M3 4h18v16H3z M3 9h18M3 14h18M9 9v11",
    filter = "M3 5h18L14 13v6l-4 2v-8z",
    book = "M12 6Q7 3 2 5v14q5-2 10 1 5-3 10-1V5q-5-2-10 1v14",
    scores = "M4 19h16M6 15v-4m6 4V4m6 11V8",
    graph = "M7 7l9 3M6 8l4 9m2 0 5-5M8 5a3 3 0 1 1-6 0 3 3 0 1 1 6 0M22 11a3 3 0 1 1-6 0 3 3 0 1 1 6 0M14 19a3 3 0 1 1-6 0 3 3 0 1 1 6 0",
    explore = "M16 16l5 5M18 10a8 8 0 1 1-16 0 8 8 0 1 1 16 0M10 7v6M7 10h6",
    compare = "M2 7h18l-4-4m6 14H4l4 4",
    time = "M22 12a10 10 0 1 1-20 0 10 10 0 1 1 20 0M12 6v6l4 2",
    check = "M12 2l9 4v5c0 5-5 9-9 11-4-2-9-6-9-11V6zM8 12l3 3 5-6",
    export = "M12 3v12M7 10l5 5 5-5M4 15v5h16v-5",
    upload = "M12 16V3M7 8l5-5 5 5M3 15v5h18v-5",
    file = "M5 2h9l5 5v15H5zM13 2v6h6M9 12h6M9 16h6",
    folder = "M2 19V5h7l3 3h10v11z",
    settings = "M3 6h5m4 0h9M3 17h10m4 0h4M12 6a2 2 0 1 1-4 0 2 2 0 1 1 4 0m5 11a2 2 0 1 1-4 0 2 2 0 1 1 4 0",
    menu = "M3 5h18M3 12h18M3 19h18",
    close = "M5 5l14 14M5 19L19 5",
    expand = "M3 9V3h6M15 3h6v6M21 15v6h-6M9 21H3v-6",
    arrow = "M4 12h16m-6-6 6 6-6 6", stop("Unknown glyph"))
  HTML(sprintf('<svg aria-hidden="true" focusable="false" width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round"><path d="%s"/></svg>', size, size, path))
}

# Synthetic texts power both the sample and the welcome illustration.
demo_terms <- list(c("חדשות","עיתון","מדיה","שידור","תקשורת","כתבה","רדיו"),
                   c("קהילה","חינוך","עיר","תרבות","חברה","נוער","שכונה"),
                   c("מחקר","מדע","רשת","נתונים","ידע","ניתוח","מידע"))
demo_corpus <- function() {
  rows <- lapply(seq_along(demo_terms), function(k) {
    w <- demo_terms[[k]]
    other <- demo_terms[[k %% 3 + 1]]
    text <- vapply(0:23, function(j)
      paste(c(w[1], w[2 + j %% 6], w[2 + (j + 1) %% 6],
              if (j %% 2 == 0) w[2 + (j + 3) %% 6],
              if (j %% 6 == 0) other[1]), collapse = " "), character(1))
    data.frame(text = text, topic = w[1], author = paste0("source", k, "-", 1 + (0:23) %% 8),
               date = as.character(as.Date("2026-01-01") + 0:23))
  })
  do.call(rbind, rows)
}

sample_art <- function() {
  # Hand-positioned terms. Edges indicate co-presence in the sample.
  x <- c(84,29,51,119,147,99,44, 263,221,281,325,303,261,209, 174,128,174,225,212,151,99)
  y <- c(70,58,22,29,64,120,105, 74,30,16,60,111,139,85, 154,116,86,127,177,195,173)
  corpus <- strsplit(demo_corpus()$text, " ", fixed = TRUE)
  incidence <- vapply(unlist(demo_terms), function(w) vapply(corpus, function(z) w %in% z, logical(1)), logical(length(corpus)))
  m <- crossprod(incidence)
  ij <- which(upper.tri(m) & m > 0, arr.ind = TRUE)
  hubs <- c(1,8,15)
  HTML(paste0('<svg class="sample-art" aria-hidden="true" viewBox="0 0 356 212">',
    paste(sprintf('<path d="M%d %dL%d %d" stroke="#92a9bb" stroke-opacity=".67" stroke-width="%.1f"/>',
      x[ij[,1]],y[ij[,1]],x[ij[,2]],y[ij[,2]],.48 + m[ij] / 6), collapse=""),
    paste(sprintf('<circle cx="%d" cy="%d" r="%d" stroke="white" stroke-width="1.5" fill="%s"/>',
      x,y,ifelse(seq_along(x) %in% hubs, 12, rep(c(5,5,7,4,6,4,7),3)),rep(c("#00877f","#6255bd","#d78330"),each=7)),collapse=""),
    paste(sprintf('<text x="%d" y="%d" text-anchor="middle" font-size="16" fill="#16324b" stroke="#f7fafc" stroke-width="5" paint-order="stroke" font-weight="600">%s</text>',
      x[hubs], y[hubs]-18, unlist(demo_terms)[hubs]),collapse=""),'</svg>'))
}

stat_item <- function(title, value) {
  div(class = "stat-item", span(title), strong(format(value, big.mark = ",", trim = TRUE)))
}

source_panel <- function() {
  div(id = "importPanel",
    div(class = "data-loaded stale-banner", role = "note",
        "Save your project first. Importing a new corpus clears previous results and keeps your dictionaries and settings. Opening a project replaces the entire workspace."),
    div(class = "start-grid",
      div(class = "import-box",
        h3("Import a corpus"),
        div(class = "drop-area", id = "dropArea",
          div(class = "upload-mark", glyph("upload", 26)),
          strong("Drop a file here"),
          p("CSV, TXT, DOCX or PDF"),
          fileInput("datafile", "Choose a corpus file", buttonLabel = "Choose file",
                    accept = c(".csv", ".txt", ".docx", ".pdf"))),
        tags$details(class = "import-prefs",
          tags$summary(glyph("settings", 17), "Import options"),
          checkboxInput("hasHeader", "First CSV row contains column names", TRUE),
          radioButtons("docUnit", "Document unit for Word, PDF and TXT files",
                       choices = c("Paragraph" = "paragraphs", "Sentence" = "sentences", "Whole file" = "file"),
                       selected = "paragraphs"),
          p(lang = "he", dir = "rtl", "יחידת הניתוח קובעת אילו מילים נחשבות כחלק מאותו מסמך. יש לבחור אותה לפני העלאת הקובץ."))),
      div(class = "sample-box",
        h3("Explore a sample"),
        p("Explore 72 synthetic Hebrew documents about media, community and research."),
        sample_art(),
        actionButton("loadSample", tagList("Load sample", glyph("arrow",17)), class = "sample-action"))),
    div(class = "project-bar",
        div(class = "folder-icon", glyph("folder",22)),
        div(h3("Open a saved project"),p("Restore data, settings and results. Only open RDS files you trust.")),
        fileInput("loadEnv", "Research project (.rds)", buttonLabel = "Choose project", accept = ".rds"),
        div(id = "projectConfirm", hidden = NA, span(id = "projectFile"),
          actionButton("loadEnvButton", "Open project", class = "btn-primary"))))
}

tool <- function(id, label, symbol, class = "", ...) {
  tags$button(id = id, type = "button", class = paste("tool",class), title = label,
              `aria-label` = label, glyph(symbol, 18), span(label), ...)
}

ui <- fluidPage(
  theme = app_theme,
  title = "Hebrew Semantic Network Analysis",
  tags$head(tags$link(rel = "icon", href = "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 32'%3E%3Crect width='32' height='32' rx='7' fill='%23132a3a'/%3E%3Cpath d='M6 20L13 5 26 12 19 27Z M6 20L26 12M13 5L19 27' stroke='%237ae6cf' stroke-width='2' fill='none'/%3E%3C/svg%3E"),
            tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
            tags$script(src = "workspace.js", defer = NA)),
  tags$a(href = "#pageTitle", class = "skip-link", "Skip to workspace"),
  div(id = "rail",
    div(class = "wordmark",
      HTML('<svg viewBox="0 0 42 42" width="38" height="38" aria-hidden="true"><path d="M7 23L17 6L35 15L27 35ZM7 23L35 15M17 6L27 35" fill="none" stroke="#67d6c9" stroke-width="2"/><g fill="#80ebd2"><circle cx="7" cy="23" r="5"/><circle cx="35" cy="15" r="5"/><circle cx="17" cy="6" r="4"/><circle cx="27" cy="35" r="4"/></g><circle cx="22" cy="19" r="4" fill="white"/></svg>'),
      div(strong("Semantic"),span("Network Analysis")),
      tool("closeNav", "Close navigation", "close", "icon-tool")),
    tags$nav(id = "navigation", `aria-label` = "Analysis workspace"),
    div(class = "credit", span("© Haim Hagay", tags$small(paste0("v", APP_VERSION))),
      a("Cite & source code ↗", href = "https://github.com/haimhagay/hebrew-semantic-network-analysis", target = "_blank", rel = "noopener"),
      " · MIT")),
  div(id = "scrim", hidden = NA),
  tags$header(class = "topbar",
    tool("showNav", "Navigation", "menu", "icon-tool", `aria-controls` = "rail", `aria-expanded` = "false"),
    div(class = "source-name", glyph("file",18), textOutput("sourceName", inline = TRUE)),
    div(class = "actions",
      a(class = "start-guide", href = "https://github.com/haimhagay/hebrew-semantic-network-analysis/blob/main/docs/user-guide.md",
        target = "_blank", rel = "noopener noreferrer", icon("book-open"), "User guide ↗"),
      downloadButton("saveEnv", "Save project", class = "save-btn", icon = icon("floppy-disk")),
      tool("showInspector", "Settings", "settings", `aria-controls` = "inspector", `aria-expanded` = "false"))),
  tags$aside(id = "inspector", `aria-label` = "Settings",
    div(class = "inspector-head", h2("Settings"), tool("hideInspector", "Close settings", "close", "icon-tool")),
    div(class = "inspector-body",
      div(class = "source-settings",
        ctrl_section("Text & cleaning", icon_name = "broom", open = TRUE,
          uiOutput("columnSelector"),
          selectInput("authorColumn", "Source / author ID", choices = c("Not specified" = "")),
          tags$details(class = "hint", tags$summary("About sampling units"),
            p("Repeated authors can be treated as a single sampling unit. Check the unit selected for each test."),
            p(lang = "he", dir = "rtl", "כאשר יש כמה מסמכים לאותו כותב, אפשר לדגום כותבים שלמים. יש לבדוק את בחירת היחידה בכל מבחן.")),
        conditionalPanel("input.authorColumn != ''",
          numericInput("authorCap", "Maximum documents per author (0 = no limit; random sample, seed 1)", value = 0, min = 0, step = 5)),
        checkboxInput("deduplicateData", "Remove duplicate rows (by column)", FALSE),
        conditionalPanel("input.deduplicateData", selectInput("dedupMode", "Duplicate matching", c("Exact full value / ID" = "exact", "Full text with normalized whitespace" = "normalized"))),
        uiOutput("dedupColumnUi")
        ),
        ctrl_section("Language & tokens", icon_name = "language",
        checkboxInput("removeRetweets", "Remove retweets (rows starting with 'RT @')", FALSE),
        checkboxInput("lowercaseText", "Normalize Latin case in ALL analyses", TRUE),
        selectInput("textLanguage", "Language profile", c("Hebrew"="he", "English"="en", "Mixed Hebrew / English"="mixed")),
        radioButtons("negationMode", "Negation words (לא, אין, בלי, ...)",
                     c("Remove with the stopwords" = "remove",
                       "Attach to the next word (לא_מוכן, אין_תשובה)" = "attach",
                       "Keep as separate words" = "keep"), selected = "remove"),
        conditionalPanel("input.negationMode == 'attach'",
          checkboxInput("complexNegation", "Keep complex negations together", TRUE),
          helpText("Preserve expressions such as לא רק and לא בלתי אפשרי without assigning a sentiment.")),
        checkboxInput("normalizeHebrewQuotes", "Unify Hebrew and ASCII quotation marks (צה\"ל = צה״ל)", TRUE),
        checkboxInput("normalizeMaqaf", "Unify Hebrew maqaf with ASCII hyphen", FALSE),
        checkboxInput("stripNiqqud", "Remove Hebrew vowel/cantillation marks", FALSE),
        checkboxInput("removeNumbers", "Remove standalone numbers", TRUE),
        checkboxInput("removeSymbols", "Remove symbols / emoji", TRUE),
        checkboxInput("removeUrls", "Remove URLs", TRUE),
        conditionalPanel("input.removeUrls",
          checkboxInput("repairUrls", "Also remove links broken by X previews (https:// x.com/... fragments)", TRUE)),
        checkboxInput("dropHash", "Drop all # hashtags and @ mentions (all analyses)", TRUE),
        conditionalPanel("!input.dropHash",
          checkboxInput("removeHashtags", "Remove hashtags only", FALSE),
          checkboxInput("removeMentions", "Remove mentions only", FALSE)),
        uiOutput("retweetColumnUi"))),

      # Network specific controls (visible only in Network tabs)
      conditionalPanel(
        "input.mainTab == 'network' || input.mainTab == 'Interactive Network'",
        h6(class = "controls-heading", "Network settings"),

        ctrl_section("Co-occurrence", icon_name = "text-width", note = "build",
          radioButtons("windowMode", "Co-occurrence window:",
                       c("Same document" = "doc", "Sliding window" = "slide"),
                       inline = TRUE),
          conditionalPanel("input.windowMode == 'slide'",
          sliderInput("contextWindow", "Context radius (tokens on EACH side)", 1, 10, 3, 1),
          checkboxInput("sentenceBoundary", "Prevent windows crossing sentence boundaries", FALSE),
          p(class = "text-muted", "Windows stay within each document. Removed tokens retain padding; compounded phrases count as one token. Sentence boundaries use Unicode segmentation.")),
          div(dir = "ltr",
              numericInput("minTermFreq", "Minimum term frequency", value = 1, min = 1, step = 1)),
          numericInput("minTermDocs", "Minimum documents per term", value=1, min=1, step=1),
          numericInput("minEdgeDocs", "Minimum supporting documents per edge", value=3, min=1, step=1),
          selectInput("supportSourceCol", "Source / author ID for support counts", choices=c("Not specified"="")),
          numericInput("minEdgeSources", "Minimum sources per edge (requires IDs)", value=0, min=0, step=1)
        ),

        ctrl_section("Edges & filtering", icon_name = "filter", note = "build",
          uiOutput("edgeWeightUi"),
          uiOutput("edgeWeightHelp"),
          tags$details(class = "hint", tags$summary("About filters"),
            p(lang = "he", dir = "rtl", "סף התמיכה קובע בכמה מסמכים או מקורות הופיע זוג המילים. סף המשקל קובע אילו קשרים ייכללו ברשת לאחר מכן.")),
          p(class = "text-muted", "Analysis uses strictly positive associations only. Zero/negative associations are excluded and counted. No automatic edge cap."),
          conditionalPanel(
            "!input.useQuantile && !input.useBackbone && !input.useHypergeom",
            div(dir = "ltr",
                numericInput("edgeThreshold", "Minimum edge weight", value = 2, min = -10, step = 0.1))
          ),
          checkboxInput("useQuantile", "Use percentile threshold", FALSE),
          conditionalPanel(
            "input.useQuantile && !input.useBackbone && !input.useHypergeom",
            div(dir = "ltr",
                sliderInput("edgeQuantile", "Edge threshold (percentile)", min = 0.5, max = 0.99, value = 0.80, step = 0.01))
          ),
          checkboxInput("useHypergeom", "Keep only significantly over-represented pairs (hypergeometric test, BH-FDR; document mode)", FALSE),
          conditionalPanel(
            "input.useHypergeom && !input.useBackbone",
            div(dir = "ltr",
                sliderInput("hypergeomAlpha", "FDR level (q)", min = 0.001, max = 0.2, value = 0.05, step = 0.001))
          ),
          checkboxInput("useBackbone", "Use disparity-filter backbone", FALSE),
          conditionalPanel(
            "input.useBackbone",
            div(dir = "ltr",
                sliderInput("backboneAlpha", "Backbone significance level (α)", min = 0.01, max = 0.5, value = 0.05, step = 0.01)),
            uiOutput("backboneWarning")
          ),
          radioButtons("nodeFilterType", "Filter nodes by:",
                       choices  = c("Degree (single pass)" = "degree", "k-core (iterative pruning)" = "kcore"),
                       selected = "degree", inline = FALSE),
          div(dir = "ltr",
              numericInput("minNodeDegree", "Minimum node degree", value = 1, min = 0, step = 1)),
          checkboxInput("giantOnly", "Keep only the largest connected component", FALSE)
        ),

        ctrl_section("Communities", icon_name = "people-group", note = "build",
          selectInput("communityAlgorithm", "Community Algorithm",
                      c("Louvain", "Leiden", "Walktrap", "Fastgreedy", "Infomap")),
          numericInput("communityResolution", "Resolution (Louvain / Leiden)", value=1, min=.1, max=5, step=.1),
          numericInput("communityRestarts", "Restarts - keep the highest-modularity partition (Louvain / Leiden; Infomap trials)", value=10, min=1, max=200, step=1),
          selectInput("distanceTransform", "Path length for betweenness / closeness",
                      c("1 / weight (any weight)" = "inverse",
                        "-log(weight) (weights <= 1: nPMI, Dice, Jaccard, Cosine)" = "neglog",
                        "1 - weight (weights <= 1)" = "complement"), selected = "inverse"),
          checkboxInput("computeStability", "Compute node-level agreement across reruns", FALSE),
          conditionalPanel(
            "input.computeStability",
            numericInput("stabilityRuns", "Stability runs", value = 100, min = 10, max = 500, step = 10)
          )
        ),

        ctrl_section("Appearance", icon_name = "circle-dot", note = "live",
          selectInput("nodeSizeMetric", "Node size metric:",
                      choices = c("Degree Centrality" = "degree",
                                  "Strength (weighted degree)" = "strength",
                                  "Betweenness Centrality" = "betweenness",
                                  "Eigenvector Centrality" = "eigen",
                                  "PageRank" = "pagerank"),
                      selected = "degree"),
          selectInput("nodeColorMode", "Node colour:",
                      choices = c("By community" = "community",
                                  "Uniform colour" = "uniform",
                                  "By Word Scores (log-odds)" = "logodds"),
                      selected = "community"),
          conditionalPanel(
            "input.nodeColorMode == 'uniform'",
            textInput("uniformColor", "Uniform colour (hex)", value = "#4C72B0")
          ),
          sliderInput("nodeSize", "Node size multiplier", 0.5, 3, 1, 0.1),
          sliderInput("nodeAlpha", "Node opacity (α)", 0, 1, 0.8),
          sliderInput("edgeThickness", "Edge width multiplier", 0.5, 5, 1, 0.1),
          sliderInput("edgeAlpha", "Edge opacity (α)", 0, 1, 0.54, step = 0.02),
          checkboxInput("showLabels", "Show Labels", TRUE),
          sliderInput("labelSize", "Label size", 3, 10, 4),
          radioButtons("labelMode", "Which nodes get labels", c("Top N by size metric" = "top", "Size metric above a threshold" = "threshold"), selected = "top", inline = TRUE),
          conditionalPanel("input.labelMode == 'top'",
            numericInput("labelTopN", "Number of labelled nodes", value = 25, min = 0, step = 5)),
          conditionalPanel("input.labelMode == 'threshold'",
            numericInput("labelDisplayThreshold", "Label threshold (on selected size metric)", value = 10, min = 0)),
          checkboxInput("showUnstableEdges", "Mark bootstrap-unstable edges (dashed)", FALSE),
          conditionalPanel(
            "input.showUnstableEdges",
            sliderInput("unstableCutoff", "Unstable = bootstrap inclusion below", min = 0.1, max = 0.95, value = 0.5, step = 0.05),
            p(class = "text-muted", style = "font-size:.78rem;", "Requires the document bootstrap (Validation tab) for the current network.")
          )
        ),

        ctrl_section("Layout", icon_name = "diagram-project", note = "live",
          selectInput("layout", "Layout Algorithm",
                      c("Stress (recommended for publication)" = "stress",
                        "ForceAtlas2" = "fa2",
                        "Force-directed" = "fr",
                        "Kamada-Kawai" = "kk",
                        "Circular" = "circle",
                        "Graphopt" = "graphopt",
                        "Community Circles (exploratory)" = "community_circles"),
                      selected = "stress"),
          conditionalPanel(
            condition = "input.layout == 'graphopt'",
            div(class = "subpanel",
                h6("Physics Settings"),
                sliderInput("physicsCharge", "Repulsion (Charge)", min = 0.001, max = 0.1, value = 0.01, step = 0.001),
                sliderInput("physicsSpring", "Spring Length", min = 0, max = 200, value = 0, step = 10),
                sliderInput("physicsMass", "Node Mass", min = 10, max = 100, value = 30, step = 5)
            )
          ),
          conditionalPanel(
            "input.layout == 'community_circles'",
            sliderInput("communitySpacing", "Community Spacing", min = 0.5, max = 5, value = 1.5, step = 0.1)
          ),
          conditionalPanel("input.layout == 'stress'",
            checkboxInput("stressWeighted", "Draw stronger associations shorter (weighted stress)", FALSE)),
          radioButtons("hullMode", "Community hulls", c("Auto (sparse networks)" = "auto", "On" = "on", "Off" = "off"), selected = "auto", inline = TRUE),
          checkboxInput("normalizeLayout", "Displace communities for visual clarity", value = FALSE),
          p(class="text-muted", "Spatial distance is a layout choice, not an estimate of semantic distance. Displacing communities changes only their visual positions."),
          conditionalPanel(
            condition = "input.normalizeLayout == true",
            sliderInput("communitySeparation", "Community separation (publication)",
                        min = 0, max = 1.2, value = 0.35, step = 0.05)
          )
        )
      )
    )),
  tags$main(id = "workspace",
    div(class = "page-heading",
      div(h1(id = "pageTitle", tabindex = "-1", "Map connections between words"), p(id = "pageDescription", "Explore Hebrew, English or mixed-language text on your computer.")),
      div(class = "page-actions",
        tool("changeSource", "Import data", "upload"),
        tool("goNetwork", "Network analysis", "arrow", "accent"),
      # Build Network stays reachable on every tab that uses the built network,
      # so a "settings changed" banner there can always be acted on.
      conditionalPanel(
        "['network','Interactive Network','compare','temporal','validation','Export Network'].indexOf(input.mainTab) >= 0",
        actionButton("buildNetwork", tagList(glyph("graph",18), "Build network"),
                     class = "btn-primary btn-build")))),
    uiOutput("analysisRunInfo"),
    div(id = "noData", role = "status", glyph("file"), span("Import a corpus to start this analysis."), tool("returnData","Go to data","arrow")),
    div(id = "noBuild", role = "status", glyph("graph",32), strong("Network setup"), span(id = "buildHint"), uiOutput("buildPreview")),
    div(id = "views",
      tabsetPanel(id = "mainTab",

                  # Tab 1: Data Preview
                  tabPanel(title = tagList(glyph("data"), "Data preview"), value = "Data Preview",
                           uiOutput("upload_error"),
                           source_panel(),
                           div(class = "data-loaded",
                             uiOutput("dataPreviewInfo"),
                             uiOutput("authorConcentration"),
                             div(class = "sheet", DTOutput("dataPreviewDtTable")),
                             downloadButton("dataManifest", "Project manifest (JSON)", class = "btn-sm"),
                             tags$details(class = "subpanel", tags$summary("Excluded rows and reasons"), DTOutput("excludedRowsTable")))
                  ),

                  # Tab 2: Stopwords
                  tabPanel(title = tagList(glyph("filter"), "Stopwords"), value = "Stopwords",
                           br(),
                           checkboxInput("useIso", "Include built-in stopwords for selected language", TRUE),
                           div(class = "subpanel",
                             textAreaInput("protectedTerms", "Protected terms", placeholder = "AI, WHO, US, UN, X", width = "100%", rows = 2),
                             helpText("Separate terms with commas or new lines. These terms override built-in and custom stopwords. Use underscores for compounds. Explicit mappings still apply."),
                             conditionalPanel("input.lowercaseText", helpText("Case is normalized. Turn off Normalize Latin case in Settings to distinguish US from us."))),
                           textInput("newStopword", "Add stopword(s), comma-separated"),
                           actionButton("addStopword", "Add", class = "btn-success"),
                           actionButton("removeStopword", "Remove selected", class = "btn-danger"),
                           br(), br(),
                           fileInput("uploadStopwords", "Upload stopwords CSV", accept = ".csv"),
                           DTOutput("finalStopwordsTable"), tags$details(tags$summary("Effective stopwords and exceptions"),DTOutput("effectiveStopwordsTable")),
                           br(),
                           downloadButton("exportStopwords", "Export Stopwords CSV")
                  ),

                  # Tab 3: Vocabulary (Merge & Collocations)
                  tabPanel(title = tagList(glyph("book"), "Vocabulary"), value = "Vocabulary",
                           br(),
                           tabsetPanel(id = "vocabView", tabPanel("Frequencies",
                           p("Refresh the table after changing text processing or mappings."),
                           actionButton("showFreqTable", "Refresh frequencies", class = "btn-info"),
                           p("Double-click the English label cell to edit a publication label. Blank restores the original word. Labels never replace analytical terms or merge nodes."),
                           checkboxInput("usePublicationLabels", "Use publication labels in figures and display tables", TRUE),
                           div(class = "freq-actions",
                               actionButton("freqToStopwords", tagList(icon("ban"), "Add selected to stopwords"), class = "btn-outline-danger btn-sm"),
                               actionButton("freqMergeSelected", tagList(icon("code-merge"), "Merge selected into the most frequent"), class = "btn-outline-primary btn-sm")),
                           p(class = "text-muted", "Select rows (click; Shift/Ctrl for several) to act on them. Merges are added to the Mappings tab and can be removed there."),
                           DTOutput("mergeFreqTable"),
                           downloadButton("exportFrequency", "Export frequencies with original terms and labels"),
                           downloadButton("exportLabels", "Export label dictionary"),
                           fileInput("uploadLabels", "Import label dictionary (CSV: Original, Label)", accept=".csv"),
                           uiOutput("corpusStatsSummary")),
                           tabPanel("Phrases",
                           h4("Multi-word expressions"),
                           div(class="input-row",
                             textInput("manualPhrase","Add a phrase manually",placeholder="ראש הממשלה"),
                             actionButton("addManualPhrase","Add phrase",class="btn-primary")),
                           helpText("Enter two or more words. A phrase becomes one term, e.g. ראש_הממשלה."),
                           h4("Find collocations"),
                           p("Detect statistically associated word pairs (e.g., names, fixed expressions) and merge each into a single token, so it becomes one node in the network."),
                           div(class = "input-row",
                               numericInput("collocMinCount", "Minimum pair frequency", value = 5, min = 2, step = 1, width = "160px"),
                               actionButton("detectColloc", "Detect collocations", class = "btn-info")
                           ),
                           DTOutput("collocResultsTable"),
                           br(),
                           actionButton("addColloc", "Compound selected pairs", class = "btn-success"),
                           actionButton("removeColloc", "Remove selected compound", class = "btn-danger"),
                           DTOutput("compoundListTable")),
                           tabPanel("Hebrew forms",
                           h4("Hebrew prefixes and word forms (suggested merges)"),
                           p("Suggests mapping prefixed forms (ו/ה/ב/כ/ל/מ/ש: \"בממשלה\", \"והממשלה\") to their base word, so one concept is one node. Nothing changes until you accept rows; accepted rows go to the Mappings tab and are saved with the project."),
                           radioButtons("morphMethod", "Method",
                                        c("Corpus evidence only (no model): base word must occur in the corpus" = "corpus",
                                          "Corpus + UDPipe prefix segmentation (recommended)" = "segment",
                                          "Corpus + UDPipe lemmas (also merges plurals/inflections - review carefully)" = "lemma"),
                                        selected = "segment"),
                           div(class = "input-row",
                               numericInput("morphMinStemChars", "Minimum letters in base word", value = 3, min = 2, max = 6, step = 1, width = "200px"),
                               numericInput("morphMinStemFreq", "Minimum base-word frequency", value = 2, min = 1, step = 1, width = "200px"),
                               actionButton("suggestMorph", tagList(icon("wand-magic-sparkles"), "Suggest merges"), class = "btn-info"),
                               actionButton("downloadMorphModel", tagList(icon("download"), "Download Hebrew UDPipe model (15 MB)"), class = "btn-outline-secondary btn-sm")),
                           uiOutput("morphSummary"),
                           DTOutput("morphTable"),
                           uiOutput("morphPreviewPicker"),
                           uiOutput("morphPreview"),
                           div(class = "freq-actions",
                               actionButton("acceptMorph", tagList(icon("check"), "Add selected to mapping table"), class = "btn-success btn-sm"),
                               actionButton("selectMorphAgreement", "Select very high only", class = "btn-outline-secondary btn-sm"),
                               actionButton("selectMorphHigh", "Select high and very high", class = "btn-outline-secondary btn-sm"),
                               actionButton("clearMorphSelection", "Clear selection", class = "btn-outline-secondary btn-sm")),
                           p(class = "text-muted", "Very high means both methods agree. High means a single method found supporting evidence. Check ambiguous forms in the original documents. A mapping applies to every occurrence.")),
                           tabPanel("Mappings",
                           h4("Merge / replace words"),
                           br(),
                           textInput("originalWord", "Original Word"),
                           textInput("replacementWord", "Replacement (leave blank to delete)"),
                           actionButton("addMapping", "Add / Update", class = "btn-success"),
                           actionButton("removeMapping", "Remove selected", class = "btn-danger"),
                           br(), br(),
                           fileInput("uploadMergeMappings", "Upload mapping CSV", accept = ".csv"),
                           DTOutput("mergeTableDisplay"),
                           p(class = "text-muted", "Stopword, mapping and compound changes apply automatically to every analysis; built networks are flagged as out of date until rebuilt."),
                           downloadButton("exportMerge", "Export mapping (CSV)")))
                  ),

                  # Tab 4: Word Scores
                  tabPanel(title = tagList(glyph("scores"), "Word scores"), value = "Word Scores",
                           br(),
                           uiOutput("scoresStaleWarning"),
                           radioButtons("compareMode", "Analysis mode", inline = TRUE,
                                        choices = c("Single corpus" = "single",
                                                    "Compare groups" = "byLevels",
                                                    "Compare two text columns" = "byColumns"),
                                        selected = "byLevels"),

                           conditionalPanel(
                             "input.compareMode == 'byLevels'",
                             div(class = "control-line", selectInput("groupColumn", "Grouping column", choices = NULL),
                             selectInput("levelA", "Value for Group A", choices = NULL),
                             selectInput("levelB", "Value for Group B", choices = NULL))
                           ),
                           conditionalPanel(
                             "input.compareMode == 'byColumns'",
                             div(class = "control-line", selectInput("colA", "Text column A", choices = NULL),
                             selectInput("colB", "Text column B", choices = NULL))
                           ),

                           radioButtons("weightMethod", "Scoring method",
                                        c("Raw frequency" = "freq", "TF-IDF" = "tfidf", "Log-odds" = "logodds", "Keyness (log-likelihood G²)" = "keyness"),
                                        inline = TRUE),
                           conditionalPanel(
                             "input.weightMethod == 'logodds' || input.weightMethod == 'keyness'",
                             p(class = "text-muted", "Analytic BH-adjusted p-values use token-count assumptions; they do not correct dependence between documents from the same author or period. Treat ranking, effect size and inferential evidence separately.")
                           ),

                           conditionalPanel(
                             "input.weightMethod == 'logodds'",
                             radioButtons("lorPrior", "Dirichlet prior:",
                                          c("Informative, scaled to α0 (Monroe et al. 2008; recommended)" = "informative_scaled",
                                            "Informative - full pooled counts (very conservative z)" = "informative",
                                            "Uniform (α = 0.5)" = "uniform"),
                                          selected = "informative_scaled"),
                             conditionalPanel("input.lorPrior == 'informative_scaled'",
                               numericInput("lorPriorScale", "Nominal α0 before the 0.01 per-term floor", value = 1000, min = 10, step = 100)),
                             checkboxInput("useBootstrapCI", "Calculate bootstrap confidence intervals (recommended)", FALSE),
                             conditionalPanel(
                               "input.useBootstrapCI",
                               numericInput("nBootstrap", "Number of bootstrap samples", value = 1000, min = 100, max = 5000, step = 100),
                               sliderInput("ciLevel", "Confidence level", min = 0.90, max = 0.99, value = 0.95, step = 0.01),
                               selectInput("wordPriorPolicy", "Empirical prior in each resample", choices=c("Re-estimate from resample"="reestimate", "Keep original pooled prior fixed"="fixed")),
                               p("Intervals are pointwise, without multiplicity adjustment. Cluster bootstrap assumes independent sources; it is not a time-series bootstrap. Its intervals do not replace the separate analytic BH p-values.")
                             )
                           ),

                           conditionalPanel(
                             "input.weightMethod == 'logodds' || input.weightMethod == 'keyness'",
                             div(class = "subpanel",
                               h6("Dependence between documents"),
                               selectInput("wordClusterCol", "Source / author ID (permutation and bootstrap unit)", choices=c("Independent rows"="")),
                               checkboxInput("usePermutation", "Permutation test at this unit (recommended when authors write many documents)", TRUE),
                               conditionalPanel("input.usePermutation",
                                 div(style = "display:flex; gap:12px; flex-wrap:wrap;",
                                   numericInput("nPermutations", "Permutations", value = 4999, min = 99, max = 49999, step = 1000, width = "160px"),
                                   numericInput("permMinUnits", "Test terms used by at least N sources", value = 5, min = 1, step = 1, width = "220px"))),
                               p(class = "text-muted", "For separate groups, each source must belong to one group. For paired columns, values swap within sources. Analytic p-values assume independent tokens even when sources are selected."))
                           ),

                           uiOutput("wordSourceWarning"),
                           actionButton("calcWeights", "Calculate", class = "btn-primary"),
                           br(), br(),

                           div(style="display:flex; gap:12px; align-items:center; flex-wrap:wrap;",
                               numericInput("topN", "Number of words to display (N)", value = 20, min = 5, max = 100, step = 5),
                               checkboxInput("balancedTop", "Balanced (N from each side)", FALSE),
                               checkboxInput("showBothTop", "Also show the other selection", FALSE)
                           ),
                           br(),
                           DTOutput("wordFreqTable"),
                           br(),
                           div(class = "result-plot", plotOutput("weightPlot", height = 350)),
                           br(),

                           conditionalPanel("input.showBothTop",
                                            h5("Second plot (the other selection: balanced / not balanced)"),
                                            div(class = "result-plot", plotOutput("weightPlotBalanced", height = 350)),
                                            br()
                           ),

                           hr(),
                           h4("Keyword in Context (KWIC)"),
                           div(style="display:flex; gap:12px; align-items:center; flex-wrap:wrap;",
                               radioButtons("kwicSource", "Context source:",
                                            choices = c("Processed hit with full original source" = "processed"),
                                            selected = "processed", inline = FALSE),
                               selectInput("kwicSide", "Comparison side", c("Both"="both","A"="A","B"="B")),
                               numericInput("kwicWindow", "Word window size", value = 5, min = 1, max = 20, step = 1)
                           ),
                           DTOutput("kwicTable"),
                           p(class="text-muted", "Positions refer to processed tokens. Full source text and metadata identify the evidence; source and processed spans are not aligned by occurrence order."),
                           br(),
                           downloadButton("exportWeights", "Export CSV"),
                           downloadButton("exportWeightsPlot", "Export Plot (PNG)")
                  ),

                  # Tab 5: Network Analysis (Static)
                  tabPanel(title = tagList(glyph("graph"), "Network analysis"), value = "network",
                           br(),
                           uiOutput("networkSummaryInfo"),
                           div(class = "canvas-panel", id = "staticCanvas",
                             div(class = "canvas-tools", strong("Network map"),
                                 tool("quickHulls","Hulls","graph"),
                                 tool("expandMap","Expand","expand","expand-tool")),
                             plotOutput("networkPlot", height="590px", width="100%"),
                             uiOutput("mapLegend")),
                           tabsetPanel(id = "networkView", tabPanel("Nodes", h4("Node metrics"),
                           DTOutput("networkMetrics")),
                           tabPanel("Communities",
                           h4("Community profile"),
                           p(class = "text-muted", "Size, internal density and E-I index (Krackhardt & Stern 1988: -1 = all ties of the members stay inside, +1 = all go outside) with the most central terms by the selected size metric."),
                           DTOutput("communitySummary"),
                           downloadButton("exportCommunitySummary", "Export community profile (CSV)", class = "btn-sm")),
                           tabPanel("Diagnostics",
                           div(class = "ctrl-group",
                                        h4("Degree and edge-weight distributions"),
                                        div(class = "ctrl-body",
                                            fluidRow(
                                              column(6, plotOutput("degDistPlot", height = 260)),
                                              column(6, plotOutput("weightDistPlot", height = 260))
                                            ),
                                            hr(),
                                            h5("Network sensitivity"),
                                            p("Compare the saved network with alternative settings on the same documents. Choose Language choices to test the effects of mappings, phrases, stopwords and negation without editing your project. Jaccard measures edge overlap. ARI compares communities on shared nodes."),
                                            selectInput("sensitivityMode","Vary one research choice",c("Weight threshold"="threshold","Backbone alpha"="backbone","Window radius"="window","Document support"="support","Community resolution"="resolution","Language choices"="preprocessing")),
                                            actionButton("runSensitivity", "Run sensitivity analysis", class = "btn-info btn-sm"),
                                            downloadButton("exportSensitivity", "Export CSV", class = "btn-sm"),
                                            br(), br(),
                                            DTOutput("sensitivityTable")))),
                           tabPanel("Context",
                           h4("Keyword in Context (KWIC) from selected node"),
                           div(style="display:flex; gap:16px; align-items:center; flex-wrap:wrap;",
                               numericInput("kwicWindowNet", "Word window size", value = 5, min = 1, max = 20, step = 1)
                           ),
                           p("Tip: You can select a node by clicking it in the graph below or by selecting a row in the Nodes tab."),
                           visNetworkOutput("netForKwic", height = "450px", width = "100%"),
                           DTOutput("networkKwicTable")),
                           tabPanel("Evidence & coding", h4("Inspect evidence for an edge"),
                           selectInput("evidenceEdge", "Edge", choices=NULL),
                           numericInput("evidenceN", "Maximum sampled documents", value=50,min=1,max=500),
                           numericInput("evidenceSeed", "Evidence sampling seed", value=42,min=1),
                           DTOutput("edgeEvidenceTable"),
                           downloadButton("exportEvidence", "Export human-coding sample (CSV)"),
                           p("Code whether the excerpts support your defined concept or frame. Co-occurrence alone does not establish agreement, causality, sentiment or a communication frame. The export includes empty coder, code and memo fields; independent human coding remains required."),
                           h5("Inter-coder reliability (Krippendorff's alpha)"),
                           p(class = "text-muted", "Upload the coded exports: one file per coder (coder_id filled in, or the file name is used), or one file with several coders. Use the same saved network and keep the original text and IDs intact. Each unit is one document of one edge. Bootstrap draws keep all edges of each document together."),
                           div(class = "input-row",
                               fileInput("uploadCoding", "Coded evidence (CSV)", multiple = TRUE, accept = ".csv", width = "320px"),
                               selectInput("alphaLevel", "Level of the codes", c("Nominal (categories)" = "nominal", "Ordinal" = "ordinal", "Interval" = "interval", "Ratio" = "ratio"), width = "200px")),
                           verbatimTextOutput("alphaSummary"),
                           DTOutput("alphaByEdge")))
                  ),

                  # Tab 6: Interactive Network
                  tabPanel(title = tagList(glyph("explore"), "Interactive view"), value = "Interactive Network",
                           br(),
                           div(class = "canvas-panel", id = "dynamicCanvas",
                             div(class = "canvas-tools",
                               selectizeInput("findNode","Find a term or publication label", choices = NULL,
                                 options = list(placeholder = "Find a term or label…", allowEmptyOption = TRUE)),
                               tool("expandVis","Expand","expand","expand-tool")),
                             uiOutput("nodeInfo"),
                             visNetworkOutput("visNetworkPlot", height = "600px", width = "100%"),
                             uiOutput("interactiveLegend")),
                           div(class = "subpanel",
                               numericInput("egoDepth", "Neighbourhood depth", value = 1, min = 1, max = 3, step = 1),
                               checkboxInput("visUseStaticLayout", "Match the static layout", TRUE),
                               p(class = "text-muted", "Live physics is disabled above 1,500 nodes or 6,000 edges."))
                  ),

                  tabPanel(title = tagList(glyph("compare"), "Compare networks"), value = "compare",
                           br(),
                           tags$details(class = "hint", tags$summary("How group assignment works"),
                             p("This comparison uses the built network’s vocabulary and support rules. With author IDs, labels are shuffled between authors in separate groups or within authors who appear in both groups. Without IDs, documents are permuted independently.")),
                           radioButtons("cmpMode", "Define the two subsets by", c("Values of a column" = "values", "Date ranges" = "dates"), inline = TRUE),
                           conditionalPanel("input.cmpMode == 'values'",
                             fluidRow(
                               column(4, selectInput("cmpColumn", "Column", choices = NULL)),
                               column(4, selectizeInput("cmpLevelsA", "Subset A: values", choices = NULL, multiple = TRUE)),
                               column(4, selectizeInput("cmpLevelsB", "Subset B: values", choices = NULL, multiple = TRUE)))),
                           conditionalPanel("input.cmpMode == 'dates'",
                             fluidRow(
                               column(4, selectInput("cmpDateColumn", "Date / timestamp column", choices = NULL)),
                               column(4, selectInput("cmpDateFormat", "Date format", c("ISO: YYYY-MM-DD or YYYY-MM-DDTHH:MM:SS(Z)" = "iso", "DD/MM/YYYY" = "dmy", "MM/DD/YYYY" = "mdy",
                                                                                   "Twitter: Thu Jan 01 09:00:00 +0000 2026" = "twitter", "Unix seconds" = "unix", "Unix milliseconds" = "unix_ms"))),
                               column(4, selectizeInput("cmpTimezone", "Timezone that defines the days", choices = unique(c("Asia/Jerusalem", "UTC", OlsonNames())), selected = "Asia/Jerusalem"))),
                             fluidRow(
                               column(6, selectizeInput("cmpSourceTZ", "Timezone of timestamps without an explicit offset", choices = unique(c("UTC", OlsonNames())), selected = "UTC"))),
                             fluidRow(
                               column(3, textInput("cmpAStart", "A: first day", placeholder = "2026-01-01")),
                               column(3, textInput("cmpAEnd", "A: last day (inclusive)", placeholder = "2026-01-02")),
                               column(3, textInput("cmpBStart", "B: first day", placeholder = "2026-01-04")),
                               column(3, textInput("cmpBEnd", "B: last day (inclusive)", placeholder = "2026-01-05")))),
                           fluidRow(
                             column(3, selectInput("cmpUnitCol", "Author / source column", choices = c("None: permute documents" = ""))),
                             column(3, radioButtons("cmpStatistic", "Edge strength", c("nPMI (association beyond frequency)" = "npmi", "Share of documents" = "rate"))),
                             column(3, checkboxInput("cmpReferenceEdges", "Test only the edges of the built network (more power)", TRUE),
                                       numericInput("cmpMinUnits", "Minimum supporting units (authors or documents)", value = 5, min = 1, step = 1)),
                             column(3, numericInput("cmpPermutations", "Permutations", value = 4999, min = 99, step = 1000),
                                       numericInput("cmpTopK", "Top-K edges for the overlap test", value = 200, min = 10, step = 50))),
                           actionButton("runCompare", tagList(icon("play"), "Compare"), class = "btn-primary"),
                           br(), br(),
                           verbatimTextOutput("cmpSummary"),
                           sliderInput("cmpPlotQ", "Show edges with BH q below (if none, the 40 largest differences are shown as exploratory)", min = 0.01, max = 0.5, value = 0.1, step = 0.01),
                           div(class = "result-plot", plotOutput("cmpPlot", height = "650px")),
                           div(class = "btn-row",
                             downloadButton("exportCmpPlot", "Difference network (PNG)", class = "btn-sm"),
                             downloadButton("exportCmpPlotSVG", "Difference network (SVG)", class = "btn-sm"),
                             downloadButton("exportCmpEdges", "Edges (CSV)", class = "btn-sm"),
                             downloadButton("exportCmpNodes", "Words (CSV)", class = "btn-sm")),
                           h5("Words whose centrality differs (strength over tested pairs)"),
                           DTOutput("cmpNodes"),
                           h5("Edges whose association differs"),
                           DTOutput("cmpEdges")
                  ),

                  sna_temporal_tab(),

                  # Tab 7: Statistical Validation
                  tabPanel(title = tagList(glyph("check"), "Validation"), value = "validation",
                           br(),
                           tabsetPanel(id = "validationView", tabPanel("Null model",
                           h4("Compare with a null model"), div(class = "control-line",
                           selectInput("nullModel", "Null model", c("Filtered graph: preserve node degrees"="rewire", "Document-word incidence: fixed row/column totals"="incidence")),
                           numericInput("nullMixing", "Mixing effort multiplier", value=20,min=1,max=500),
                           numericInput("nSimulations", "Simulations", value = 1000, min = 100, max = 5000, step = 100)),
                           conditionalPanel("input.nullModel == 'incidence'",
                             checkboxInput("nullWithinAuthor", "Trade words only between documents of the same author (uses the author column saved at network build)", TRUE)),
                           conditionalPanel("input.nullModel == 'incidence'", p("Incidence randomization is available for document co-occurrence without source-support filtering. It preserves unique terms per document and document frequency per term. Finite trade chains require mixing sensitivity checks; no automatic convergence guarantee is made.")),
                           conditionalPanel("input.nullModel == 'rewire'", p("Random rewiring preserves the degree of each node in the filtered network.")),
                           p("Monte Carlo p-values use Holm correction across five tests. Interpret each result relative to the selected null model."),

                           actionButton("runValidation", "Run Statistical Tests", class = "btn-primary"),
                           hr(),
                           h5("Results"),
                           verbatimTextOutput("validationSummary"),
                           div(class = "result-plot", plotOutput("validationPlots", height = "600px")),
                           hr(),
                           downloadButton("exportValidation", "Export Validation Results (CSV)")),
                           tabPanel("Network stability",
                           h4("Network and community stability"),
                           p("Draw subsets without replacement and rebuild the saved network. Check which terms, edges and groups persist as the sample changes."),
                           checkboxInput("compareCommunityMethods", "Compare four community algorithms on the same samples", FALSE),
                           helpText("Compare Louvain, Leiden, Infomap and Walktrap. This adds fits to each draw and leaves the saved partition unchanged."),
                           checkboxInput("compareCommunityFits", "Compare repeated community fits on the full graph and each subset", FALSE),
                           helpText("Optional. Runs two fits on each graph per draw using the saved algorithm and restart settings. This takes longer on large networks."),
                           div(class = "input-row",
                               numericInput("nBootNet", "Resamples", value = 100, min = 20, max = 1000, step = 10, width = "120px"),
                               numericInput("bootFraction", "Share of units kept", value = 0.8, min = 0.5, max = 0.95, step = 0.05, width = "150px"),
                               selectInput("bootClusterCol", "Resampling unit", choices = c("Rows (documents)" = ""), width = "260px"),
                               checkboxInput("bootScaleThresholds", "Scale count-based thresholds to the subsample size", TRUE),
                               selectInput("bootRankMetric", "Centrality for rank intervals", c("Strength", "Degree", "Betweenness", "Eigenvector", "PageRank", "Harmonic"), width = "200px"),
                               actionButton("runNetBootstrap", "Run stability analysis", class = "btn-primary")
                           ),
                           p(class = "text-muted", "If several documents come from the same respondent/author, choose that ID column as the resampling unit so dependent documents are kept or dropped together. With count weights and a fixed threshold, an edge supported by exactly the threshold number of documents can survive a subsample only if all of them are drawn; the 'expected_inclusion' column gives that baseline."),
                           uiOutput("communityMethodReport"),
                           uiOutput("communityFitReport"),
                           verbatimTextOutput("netBootSummary"),
                           div(class = "result-plot", plotOutput("netBootPlot", height = 300)),
                           h5("Edges of the reference network (sorted by inclusion)"),
                           DTOutput("netBootEdges"),
                           h5("Nodes of the reference network (sorted by community stability)"),
                           DTOutput("netBootNodes"),
                           br(),
                           h5("Centrality ranks across subsamples (rank 1 = most central)"),
                           p(class = "text-muted", "rank_low / rank_high: 2.5% and 97.5% quantiles of the word's rank across subsamples (a word absent from a subsample network gets centrality 0). top_share: share of subsamples in which the word is in the top 20. These are subsampling stability intervals, not exact confidence intervals."),
                           DTOutput("netBootRanks"),
                           br(),
                           downloadButton("exportNetBootEdges", "Export edge stability (CSV)"),
                           downloadButton("exportNetBootNodes", "Export node stability (CSV)"),
                           downloadButton("exportNetBootRanks", "Export centrality ranks (CSV)")),
                           tabPanel("Centrality stability",
                           h4("Centrality stability (CS coefficient)"),
                           p("Drops an increasing share of the authors (or documents) - 10% to 70% - rebuilds the network each time, and correlates (Spearman) the centrality of the reference words with the full network. CS = the largest share that can be dropped while the correlation stays >= 0.7 in at least 95% of the subsamples (Epskamp, Borsboom & Fried 2018). Rule of thumb: report centrality rankings only when CS >= 0.25, preferably >= 0.5."),
                           div(class = "input-row",
                               selectInput("csUnitCol", "Dropped unit", choices = c("Rows (documents)" = ""), width = "220px"),
                               numericInput("csPerProp", "Subsamples per proportion", value = 30, min = 10, max = 500, step = 10, width = "170px"),
                               checkboxGroupInput("csMetrics", "Measures", c("Strength", "Degree", "Betweenness", "Eigenvector", "PageRank", "Harmonic"),
                                                  selected = c("Strength", "Degree", "Betweenness", "PageRank"), inline = TRUE),
                               actionButton("runCS", "Run centrality stability", class = "btn-primary")),
                           verbatimTextOutput("csSummary"),
                           div(class = "result-plot", plotOutput("csPlot", height = 360)),
                           downloadButton("exportCS", "Export CS results (CSV)")),
                           tabPanel("Resolution",
                           h4("Community resolution profile"),
                           p("Repeats community detection over a range of resolution values (higher = more, smaller communities). For each value: number of communities, agreement among restarts (is the partition reproducible?), agreement with the reported partition and with the neighbouring value. Report a resolution from a plateau where these are stable."),
                           div(class = "input-row",
                               numericInput("rpMin", "From", value = 0.25, min = 0.05, step = 0.05, width = "100px"),
                               numericInput("rpMax", "To", value = 3, min = 0.1, step = 0.25, width = "100px"),
                               numericInput("rpStep", "Step", value = 0.25, min = 0.05, step = 0.05, width = "100px"),
                               numericInput("rpRestarts", "Restarts per value", value = 10, min = 2, max = 100, step = 1, width = "150px"),
                               actionButton("runResolution", "Run resolution profile", class = "btn-primary")),
                           div(class = "result-plot", plotOutput("rpPlot", height = 360)),
                           DTOutput("rpTable"),
                           downloadButton("exportResolution", "Export resolution profile (CSV)")))
                  ),

                  # Tab 8: Export Network
                  tabPanel(title = tagList(glyph("export"), "Export"), value = "Export Network",
                           br(),
                           div(class = "subpanel",
                               h4("Data Export"),
                               downloadButton("exportNode", "Export Nodes (CSV)"),
                               downloadButton("exportEdge", "Export Edges (CSV)")
                           ),
                           div(class = "subpanel",
                               h4("Graph Export"),
                               downloadButton("exportGraphML", "Export to Visone/Gephi (.graphml)"),
                               downloadButton("exportGexf", "Export to Gephi (.gexf)"),
                               downloadButton("exportPajek", "Export to Pajek/UCINET (.net)")
                           ),
                           div(class = "subpanel",
                               h4("Image Export"),
                               checkboxInput("exportSizeLegend",  "Include size legend (node centrality)", TRUE),
                               checkboxInput("exportColorLegend", "Include colour legend (Community / Log-odds)", FALSE),
                               div(style = "display:flex; gap:12px; flex-wrap:wrap;",
                                   numericInput("exportImgWidth",  "Width (in)",  value = 12,  min = 4,   max = 30,   step = 0.5, width = "110px"),
                                   numericInput("exportImgHeight", "Height (in)", value = 10,  min = 4,   max = 30,   step = 0.5, width = "110px"),
                                   numericInput("exportImgDpi",    "DPI (PNG)",   value = 300, min = 150, max = 1200, step = 50,  width = "110px")
                               ),
                               downloadButton("exportGraph", "Export Static Graph (PNG)"),
                               downloadButton("exportGraphPDF", "Export Static Graph (Vector PDF)"),
                               downloadButton("exportGraphSVG", "Export Static Graph (SVG, editable text)")
                           ),
                           div(class = "subpanel",
                               h4("Reproducibility"),
                               p("A ready-to-adapt summary of every processing and analysis choice, for your paper's methods section."),
                               downloadButton("exportMethods", "Methods summary (TXT)"),
                               downloadButton("exportManifest", "Project manifest (JSON)")
                           )
                  )
      )
    )
  )
)
