[Home](../README.md) · [User guide](user-guide.md)

# Methods and reporting

Hebrew Semantic Network Analysis 6.6.1

In the [practice exercise](user-guide.md#code-hebrew-by-hand), the edge between שיח ציבורי (*public discourse*) and קהילה (*community*) has a weight of 28. That number has a specific interpretation. We counted documents, treated שיח ציבורי as a phrase, and counted both קהילה and הקהילה as instances of the same term. A different definition of the document or a change in the dictionary can change the result.

## Define an edge

In **Same document** mode, a pair counts once in each document that contains both terms. Suppose five documents contain both words and twenty contain at least one. The count is 5. The Jaccard similarity is 5 / 20 = 0.25. The count gives the number of shared documents. Jaccard puts that count in relation to the number of documents that mention either term.

In **Sliding window** mode, a pair can count several times in one document. A radius of three includes terms up to three token positions on either side of a word. Removed tokens leave gaps in the sequence. A phrase treated as a single term occupies one position. Select **Prevent windows crossing sentence boundaries** to restrict the count to pairs within sentences.

| Weight | Calculation | Mode |
| --- | --- | --- |
| Count | Number of documents containing both terms, or number of occurrences within the window | Both |
| Jaccard | Number of documents containing both terms divided by the number containing either term or both | Document |
| Dice | Twice the number of shared documents divided by the sum of the two document frequencies | Document |
| Cosine | Number of shared documents divided by the geometric mean of the two document frequencies | Document |
| PMI | Base-2 logarithm of the ratio of observed to expected co-occurrence under independence, `log2(P(x,y) / (P(x) × P(y)))` | Both |
| PPMI | PMI with negative values set to zero | Both |
| nPMI | PMI divided by the information content of the joint event | Both |

For document PMI, the denominator includes only documents with at least one retained term. For window PMI, the app estimates joint and marginal probabilities from the co-occurrence matrix. A rare pair can have a high PMI. Report how many documents and distinct sources contributed to it.

## Decide what to retain

Term frequency counts occurrences. Document frequency counts documents containing the term. The corresponding cutoffs determine which terms enter the analysis. For a pair of terms, support can be expressed in documents or distinct sources. Ten documents by one author contribute ten documents but only one source.

The app retains only finite, positive edge weights. After applying the support criteria, it uses one of the following filters.

| Filter | Which edges remain? |
| --- | --- |
| Minimum weight | Edges whose weight equals or exceeds the threshold, expressed in units of the selected measure. |
| Percentile | Edges at or above the selected quantile of eligible positive weights. All ties at the cutoff remain. |
| Hypergeometric | In document mode, the test compares observed overlap with the overlap expected given each term’s document frequency. The Benjamini–Hochberg (BH) adjustment covers all possible term pairs. The adjusted *q* value must fall strictly below the cutoff. Dependence among documents can affect interpretation. |
| Disparity backbone | At each endpoint, the filter evaluates the edge’s share of that node’s total strength. The tail probability at one or both eligible endpoints must fall strictly below the chosen alpha. An endpoint with degree one cannot qualify on its own. The app retains an isolated pair of degree-one nodes without a test. The filter assumes additive weights such as counts. |

The node filter also affects the final graph. **Degree (single pass)** removes nodes below the cutoff once. A surviving node may then lose enough neighbors to fall below the cutoff. **k-core (iterative pruning)** repeats the procedure until every remaining node meets the criterion. Report whether the analysis was restricted to the largest connected component.

An absent edge may therefore reflect the coding rules or the filters, even when two terms occur together. Use **Diagnostics** to examine nearby thresholds. Choosing a threshold because it yields the smallest null-model *p* value makes that test difficult to interpret.

## Interpret nodes and communities

**Degree** counts a node’s neighbors in the retained network. **Strength** sums the weights of its incident edges. **Betweenness** depends on shortest paths, so the conversion of edge weights to distances matters. Moving nodes in the figure changes none of these measures.

The app offers Louvain, Leiden, Walktrap, Fastgreedy, and Infomap. Record the algorithm, resolution where applicable, and number of restarts or trials. A community number identifies a group within a particular partition. When comparing runs, identify corresponding groups by the terms they contain. Explain how the terms and the passages in which they occur informed your choice of community names.

## Choose a comparison

### Individual terms

Under **Word scores**, interpret raw frequencies in light of group size. TF-IDF comparisons use the mean document score in each group and a common set of inverse document frequencies. For log-odds, report the prior and its scale. The bootstrap interval applies to the log-odds estimate. The standardized score has a different scale. For log-likelihood keyness, report the effect size alongside the test statistic.

### Associations between terms

Under **Compare networks**, define two groups or date ranges after building a document network. Specify the pooled support thresholds and whether the analysis covers only edges retained in the graph. Check how many documents contain at least one retained term. With an author column selected, documents with missing IDs are excluded from the comparison.

**Share of documents** gives the proportion of eligible documents in each group that contain both terms. **nPMI** uses the positive part of normalized PMI. Select this measure separately from the weight used in the figure.

The app subtracts the value in B from the value in A. It reports the correlation between edge strengths across groups and the overlap of the strongest edges. It also compares individual edges and node strengths over the tested pairs. BH adjustment applies separately to the edge tests and the node tests.

The permutation scheme depends on who contributed the documents.

| Source structure | What the permutation changes |
| --- | --- |
| Each author contributes to one group | The app reassigns authors to groups, keeping each author’s documents together. |
| Authors contribute to both groups | Labels are shuffled within each author, preserving that author’s group counts. Authors who contributed to only one group keep their labels. |
| No source ID selected | Documents move independently between groups. |

A permutation test assumes that the proposed exchanges are plausible under the null hypothesis. Consider the order of observations when comparing dates and the pairing of responses when the same people contribute to both conditions.

### Change over time

**Time comparison** describes successive periods. Report their boundaries and sample sizes, the time zone assigned to timestamps without offsets, and the time zone used to define each day. State whether count thresholds were scaled to period size. A change in the composition of authors can affect rates even when the rates account for the volume of text.

## Check stability

Under **Validation → Network stability**, each draw retains 80% of the selected units by default. The app samples without replacement and rebuilds the network. Select rows for independent documents or an ID column to keep documents from each source together. Report the unit, fraction retained, number of draws, and treatment of count thresholds.

An edge supported by few documents may disappear when one of them is omitted. Read inclusion rates alongside the original support counts. The adjusted Rand index (ARI) compares community assignments for nodes present in both graphs. High agreement can coincide with the loss of many nodes. Report the proportion of shared nodes and examine how well each community was recovered.

- **Compare repeated community fits** estimates how much the partition varies when the algorithm runs again on the same graph. Compare this variation with the changes across subsets.
- **Compare four community algorithms on the same samples** fits Louvain, Leiden, Infomap, and Walktrap to the same subsets. Check how many draws yielded valid comparisons and how often a method assigned all nodes to one community.
- **Centrality stability** assesses how rankings change as more units are omitted. **Resolution** shows how the partition changes across resolution values. The reported subsample percentiles describe variation under the specified sampling procedure.

## Choose a null model

Under **Validation → Null model**, the two options hold different features of the data constant.

**Rewiring** preserves each node’s degree in the filtered graph. **Incidence randomization** preserves the number of distinct terms in each document and the number of documents containing each term. The latter requires document mode with source-support filtering turned off. Restricting exchanges to documents by the same author can leave few possible exchanges. Review the mixing diagnostics and check whether the results change with additional mixing.

The app applies the Holm correction across five tests. All five use unweighted graphs. Compare the observed modularity with the simulated values in the same table. The main network display reports weighted modularity.

To assess whether two groups differ, use a direct comparison. A significant result in one group and a nonsignificant result in the other do not by themselves establish a difference between groups.

## Reporting checklist

- [ ] Describe the corpus and define a document. Report exclusions, retained rows, distinct sources, and repeated observations.
- [ ] Record the language profile and negation rules. Retain the stopword lists, mappings, phrases, and any accepted changes to Hebrew forms.
- [ ] Specify the co-occurrence unit, support requirements, weights, and filters. Give the final numbers of nodes and edges.
- [ ] Describe the centrality measures and community algorithm. Include restarts, resolution, and the evidence for the community names.
- [ ] For each comparison, give the design, sampling unit, repetitions, random seed where available, family of tests adjusted together, effect sizes, and sensitivity results.
- [ ] Archive the methods summary, manifest, settings, results, and [software citation](../CITATION.cff). Check for identifying information before sharing files.

To record the package versions used in a study, run `Rscript setup.R --snapshot` on the analysis computer and retain the resulting `renv.lock`. In a separate project environment with that file, run `Rscript setup.R --restore`. Record any optional language model separately.

## Run the tests

After setup, run these commands in a terminal from the extracted project directory.

```sh
Rscript --vanilla tests/run_tests.R
Rscript --vanilla tests/e2e_server.R
```

The tests use synthetic data. The Hebrew model test runs only when the model is present. To include it, download the model from **Vocabulary → Hebrew forms** first.

The optional browser test requires Node.js, Playwright, and Chromium. Start the app with the first command. Run the second in a separate terminal.

```sh
Rscript -e 'shiny::runApp(".", host="127.0.0.1", port=4877, launch.browser=FALSE)'
node tests/workspace.cjs 4877
```

[User guide](user-guide.md)
