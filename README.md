# Hebrew Semantic Network Analysis

[Download the app](https://github.com/haimhagay/hebrew-semantic-network-analysis/archive/refs/heads/main.zip) · [User guide](docs/user-guide.md) · [Methods](docs/methods.md) · [Citation](#citation)

Hebrew Semantic Network Analysis is an R Shiny application for studying how words and phrases occur together in Hebrew, English, or bilingual texts. It runs locally on your computer.

Suppose you are studying trust in the press. With one survey response per row, you can count the responses in which *trust* and *press* appear together. The same pair can occur in statements of trust and distrust. Select the edge to [read the original responses](docs/user-guide.md#read-the-map).

![A network of 21 Hebrew terms in three communities. Larger nodes have more neighbors. Thicker edges indicate more shared documents.](docs/images/network.png)

*Network based on the 72 synthetic documents included in the app. Each line connects two terms that occur in the same documents. Its width indicates how many documents they share.*

## Run the app

1. Install [R](https://cran.r-project.org/) and [RStudio Desktop](https://posit.co/download/rstudio-desktop/).
2. [Download the ZIP](https://github.com/haimhagay/hebrew-semantic-network-analysis/archive/refs/heads/main.zip), extract it, and open `SemanticNetworkAnalysis.Rproj`.
3. In the RStudio console, run the first command once to install the packages. This requires an internet connection. Run the second command each time you start the app.

```r
source("setup.R")
shiny::runApp(".")
```

To reproduce the figure, select **Load sample**, open **Network analysis**, and click **Build network**.

## Working with Hebrew

The decision to count קהילה (*community*) and הקהילה (*the community*) as a single term depends on the research question. The [manual coding exercise](docs/user-guide.md#code-hebrew-by-hand) uses a separate [practice file](docs/practice_he.csv) to show how that decision affects an edge weight. Both examples work without a language model.

## Comparing and reporting results

[Compare groups](docs/user-guide.md#compare-groups) explains how to compare the frequency of a term or the strength of an association. The [methods guide](docs/methods.md#check-stability) describes how to assess the stability of a network when some documents are omitted or the community algorithm changes.

[Save the project](docs/user-guide.md#save-and-export) to retain the data and analysis settings. Project files contain the original text. Keep them in a separate research folder and review any exports before sharing them. Please use synthetic data in [bug reports](https://github.com/haimhagay/hebrew-semantic-network-analysis/issues).

## Citation

Hagay, H. (2026). *Hebrew Semantic Network Analysis* (Version 6.6.1) [Computer software]. [GitHub](https://github.com/haimhagay/hebrew-semantic-network-analysis).

[Citation file](CITATION.cff) · [Reporting checklist](docs/methods.md#reporting-checklist) · [Software tests](docs/methods.md#run-the-tests) · [MIT license](LICENSE)
