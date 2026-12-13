[Home](../README.md) / Methods &nbsp; · &nbsp; [User guide](user-guide.md)

# Methods and reporting

**Hebrew Semantic Network Analysis · 6.6.1**

The graph represents co-occurrence under a chosen set of coding and filtering rules. An edge records an association in text. Establishing its meaning requires reading the source material.

## Define an edge

**Same document** counts each distinct term pair at most once per document. If two words occur in five documents together and at least one occurs in twenty documents, their Count is 5 and their Jaccard similarity is 5 / 20 = 0.25.

**Sliding window** counts nearby occurrences. A radius of three checks up to three token positions on either side. A pair can contribute more than once per document. Removed tokens retain padding and a compounded phrase occupies one position. Select **Prevent windows crossing sentence boundaries** if the question concerns within-sentence context.

| Measure | Interpretation | Available context |
| --- | --- | --- |
| Count | Number of shared documents or nearby occurrences | Both |
| Jaccard | Intersection divided by union of document sets | Document |
| Dice | Twice the intersection divided by the sum of the two document frequencies | Document |
| Cosine | Intersection divided by the geometric mean of document frequencies | Document |
| PMI | Base-2 log of the observed-to-expected ratio, `log2(P(x,y) / (P(x) × P(y)))` | Both |
| PPMI | PMI with negative values set to zero | Both |
| nPMI | PMI normalized by the information content of the joint event | Both |

Document PMI uses nonempty documents. Window PMI derives joint and marginal probabilities from the co-occurrence matrix. Rare pairs can have high association scores. Inspect their supporting documents and the number of distinct sources.

## Decide what to retain

1. Set minimum term frequency and document frequency. Specify document and, where relevant, source support for pairs. Ten documents by one author provide only one distinct source.
2. Choose one edge filter below. The graph retains finite, strictly positive weights. An absent edge could reflect vocabulary selection, low support, a nonpositive association or filtering.
3. Choose **Degree (single pass)** or **k-core (iterative pruning)**. In the first case, losing a neighbor can leave a retained node below the initial cutoff. A k-core repeats removal until all remaining nodes meet the cutoff. Record any restriction to the largest connected component.

| Edge filter | Decision rule |
| --- | --- |
| Minimum weight | Keep weights at or above a cutoff in the selected measure's units. |
| Percentile | Keep weights at or above the chosen quantile of eligible positive weights. Ties can increase the proportion retained. |
| Hypergeometric | In document mode, test pair overlap against term frequencies and apply Benjamini–Hochberg (BH) adjustment across all possible term pairs. The app uses a strict *q* cutoff. Dependence among documents matters for interpretation. |
| Disparity backbone | Assess how each endpoint distributes its strength. Prefer additive weights such as counts. An edge passes when at least one eligible endpoint falls strictly below the chosen alpha. A degree-one endpoint cannot qualify on its own. The app retains an isolated two-node pair by convention, without a significance test. |

Decide which thresholds make sense for the research design. Use **Diagnostics** to compare nearby choices and report how much the main findings change. Selecting the graph with the smallest null-model *p* value makes that result difficult to interpret.

## Interpret nodes and communities

**Degree** counts retained neighbors. **Strength** sums their edge weights. **Betweenness** depends on shortest paths, so record how weights were converted to distances. Layout positions serve the figure and can change when the layout changes.

The community options include Louvain, Leiden, Walktrap, Fastgreedy and Infomap. Record the algorithm, resolution where supported, restarts or trials and the basis for naming groups. Community numbers identify groups within a partition. Compare membership before treating similarly numbered communities in different runs as the same group.

## Choose a comparison

**Word scores** address differences in term use. Read raw frequency alongside group size. TF-IDF comparisons use mean document scores with shared inverse document frequencies. For log-odds, record the prior and its scale. The standardized score and the log-odds estimate are on different scales. Bootstrap intervals apply to the estimate. For log-likelihood keyness, inspect the effect size as well as the test statistic.

**Compare networks** addresses differences in associations. Build a document network, define two groups or date ranges and check the pooled support rules. Select the scope of tested pairs. Missing source IDs can exclude rows when using an author column. Inspect the counts and warnings.

- **Share of documents** compares the fraction of eligible documents containing both terms. **nPMI** uses the positive part of normalized PMI. The comparison measure is independent of the display weight.
- An estimated difference is A minus B. The app reports network-wide summaries, edge differences and node-strength differences over the tested pairs. BH adjustment applies separately to edge and node tests.
- With distinct authors in each group, the permutation moves whole authors between groups. With shared authors, the within-author design shuffles labels inside each author while preserving their group counts. With no ID selected, it shuffles documents. Check whether these exchanges are defensible for the study, especially for ordered dates or paired responses.

**Time comparison** describes a series of periods. Record how timestamps without offsets were interpreted, the analysis time zone, period boundaries, period sizes and any scaling of count thresholds.

## Check stability

In **Validation → Network stability**, the default draw keeps 80% of the selected units **without replacement** and rebuilds the graph. Choose documents or a suitable cluster ID. Report the fraction, number of draws, unit and whether count cutoffs were scaled.

- Inspect node and edge inclusion alongside observed support. A rare edge can disappear simply because its supporting documents were omitted.
- Read the adjusted Rand index (ARI) with shared-node coverage. High agreement on a small intersection can conceal substantial node loss. Examine recovery of individual communities as well.
- **Compare repeated community fits** helps distinguish variation across fits of the same graph from variation across samples.
- **Compare four community algorithms on the same samples** evaluates Louvain, Leiden, Infomap and Walktrap on matched subsets. Check valid draws and one-community solutions before interpreting agreement.
- **Centrality stability** examines sensitivity to omitted units. **Resolution** explores how the partition changes with resolution. Percentiles across subsamples describe variation under this procedure.

## Choose a null model

Under **Validation → Null model**, rewiring preserves node degrees in the filtered graph. Incidence randomization preserves the number of distinct terms per document and the number of documents per term. It requires document mode without source-support filtering. Restricting trades to one author at a time can leave few possible changes.

Review mixing diagnostics and warnings. The app applies Holm correction across five tests. Compare the observed **unweighted** measures with their reference values in the same table. Weighted modularity elsewhere in the app answers a different question. To test a group difference, use a direct comparison. Separate significance tests within two groups cannot establish that they differ.

## Reporting checklist

- [ ] Define the corpus, document unit, exclusions, retained rows, distinct sources and handling of repeated observations.
- [ ] Archive the language profile, stopwords, mappings, phrases, negation rules and any accepted morphology suggestions.
- [ ] Record the context, support rules, weights, filters, node pruning and final graph size.
- [ ] Report centrality settings, community algorithm, restarts, resolution and the evidence used to interpret groups.
- [ ] State the comparison design, sampling unit, repetitions, seed where available, adjustment family, effect sizes and sensitivity results.
- [ ] Save the methods summary, manifest, settings, results and [software citation](../CITATION.cff). Review files for identifying information before sharing.

For a reproducible package environment, run `Rscript setup.R --snapshot` on the analysis machine and archive the generated `renv.lock`. In a separate project environment with that lockfile, use `Rscript setup.R --restore`. Archive any optional model details separately.

## Run the tests

From the extracted project directory, after setup, run the following commands in a terminal.

```sh
Rscript --vanilla tests/run_tests.R
Rscript --vanilla tests/e2e_server.R
```

The tests use synthetic inputs. The optional Hebrew model test skips when the model is absent. To include it, download the model under **Vocabulary → Hebrew forms** before running the tests.

For the optional browser check, install Node.js, Playwright and Chromium. Start the app in one terminal and run the second command in another.

```sh
Rscript -e 'shiny::runApp(".", host="127.0.0.1", port=4877, launch.browser=FALSE)'
node tests/workspace.cjs 4877
```

[Back to the user guide](user-guide.md)
