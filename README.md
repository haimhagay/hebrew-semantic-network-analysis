# Hebrew Semantic Network Analysis

**[Download ZIP](https://github.com/haimhagay/hebrew-semantic-network-analysis/archive/refs/heads/main.zip)** &nbsp; · &nbsp; [User guide](docs/user-guide.md) &nbsp; · &nbsp; [Methods](docs/methods.md) &nbsp; · &nbsp; [Citation](#citation)

Which words appear alongside *community* (קהילה)? Does the pattern change across groups? Build a network from Hebrew, English or mixed-language text, then follow a connection back to the passages that produced it.

**R Shiny** &nbsp; / &nbsp; Runs on your computer &nbsp; / &nbsp; Version 6.6.1 &nbsp; / &nbsp; [MIT license](LICENSE)

![A Hebrew network of 21 terms in three communities, with node size mapped to degree and edge width to the number of shared documents.](docs/images/network.png)

*The built-in sample contains 72 synthetic documents. Select **Load sample → Network analysis → Build network** to reproduce this map.*

## Run the app

1. Install [R](https://cran.r-project.org/) and [RStudio Desktop](https://posit.co/download/rstudio-desktop/).
2. [Download the project](https://github.com/haimhagay/hebrew-semantic-network-analysis/archive/refs/heads/main.zip), extract the ZIP and open `SemanticNetworkAnalysis.Rproj`.
3. In the RStudio console, run the first line once to install packages. Use the second line whenever you open the app.

```r
source("setup.R")
shiny::runApp(".")
```

Package installation needs an internet connection. You can complete both examples using the manual Hebrew controls without downloading a language model.

## Start with a question

| Research question | Where to begin |
| --- | --- |
| Should הקהילה and קהילה count as the same term? | [Code Hebrew by hand](docs/user-guide.md#code-hebrew-by-hand) with the [practice CSV](docs/practice_he.csv). |
| What do people mean when they use two words together? | [Inspect the source passages](docs/user-guide.md#read-the-map) behind an edge. |
| Which words or associations distinguish two groups? | [Compare groups](docs/user-guide.md#compare-groups) with word scores and network permutation tests. |
| Would the same clusters appear in another sample? | [Check stability](docs/methods.md#check-stability) across subsets, repeated fits and community algorithms. |
| How can someone reproduce the analysis? | [Save a project and export results](docs/user-guide.md#save-and-export) with settings and a methods summary. |

> **Working with sensitive data?** Keep research files outside the application folder. Saved projects include source text. Review exports and use synthetic examples when [reporting an issue](https://github.com/haimhagay/hebrew-semantic-network-analysis/issues).

## Citation

Hagay, H. (2026). *Hebrew Semantic Network Analysis* (Version 6.6.1) [Computer software]. [GitHub](https://github.com/haimhagay/hebrew-semantic-network-analysis).

[Machine-readable citation](CITATION.cff) &nbsp; · &nbsp; [Reporting checklist](docs/methods.md#reporting-checklist) &nbsp; · &nbsp; [Run the tests](docs/methods.md#run-the-tests)
