# Packages used by the app. Shared by app.R and setup.R.
pkgs <- c("shiny", "DT", "dplyr", "stringr", "readr", "ggplot2", "quanteda",
          "quanteda.textstats", "igraph", "ggraph", "graphlayouts", "visNetwork", "data.table",
          "stringi", "scales", "ggforce", "concaveman", "RColorBrewer",
          "systemfonts", "bslib", "xml2", "digest", "Matrix", "tibble", "htmltools", "jsonlite")

# Optional: the app runs without them (features are disabled with a message).
# GephiForR: ForceAtlas2 layout; readtext + pdftools: PDF import;
# svglite: SVG export; udpipe: model-based Hebrew prefix suggestions.
optional_pkgs <- c("GephiForR", "readtext", "pdftools", "svglite", "udpipe")

# Needed only for the test scripts in tests/.
test_pkgs <- c("testthat")
