[Home](../README.md) · [Methods](methods.md) · [Practice file](practice_he.csv)

# User guide

Hebrew Semantic Network Analysis 6.6.1

The app includes a sample of 72 short Hebrew texts. Use it to learn how to read a network and locate a word in its original context. The [manual coding exercise](#code-hebrew-by-hand) uses a separate file of 96 texts. Both datasets are synthetic.

[First network](#build-your-first-network) · [Data preparation](#prepare-your-data) · [Hebrew coding](#code-hebrew-by-hand) · [Interpretation](#read-the-map) · [Group comparisons](#compare-groups) · [Saving results](#save-and-export) · [Troubleshooting](#troubleshooting)

## Build your first network

Follow the [installation instructions](../README.md#run-the-app) and leave R running while you work. If you use a terminal, change to the extracted project directory. Run `Rscript setup.R` once, then start the app with `Rscript -e 'shiny::runApp(".", launch.browser = TRUE)'`.

1. In **Data preview**, click **Load sample**. The preview should show 72 retained documents, with `text` selected as the text column.
2. Open **Network analysis** and click **Build network** without changing the settings. The network shown below has 21 nodes, 66 edges, and three communities. The positions and colors may vary.
3. Click **Expand** for a larger view. Press **Esc** to return.
4. In **Interactive view**, search for `קהילה` (*community*). Select it to see which terms share an edge with it.
5. Return to **Network analysis**. Select the same term in the **Nodes** table and open **Context** to read the passages in which it occurs.

![The sample network. Node size represents degree and line width represents the number of documents containing both terms.](images/network.png)

On a small screen, the menu opens the list of analyses. **Settings** opens the controls for the current analysis. Settings marked **Live** change the display immediately. If you change a setting marked **Rebuild**, click **Build network** again. Rerun any comparisons or validation that depend on the network.

## Prepare your data

In **Same document** mode, the way you arrange the rows determines which words can form an edge. Suppose a respondent mentions *trust* in one answer and *the press* in another. If you combine the answers in one row, that row contributes to the count for this pair. If you keep one answer per row, neither answer contributes to the count unless it contains both terms.

Save the spreadsheet as a **UTF-8 CSV** with column names in the first row. Keep the original in your research folder. A text column is sufficient for a basic network.

| Column | Example | Use |
| --- | --- | --- |
| `text` | One response, post, or passage | The text of a single document |
| `author` | P042 | A consistent, pseudonymous ID links documents from the same source. |
| `category` | North | Group membership for comparisons |
| `date` | 2026-01-15 | Assignment to a period or date range |

Two respondents may give identical answers. If you remove duplicates on the basis of text alone, you lose one of those observations.

1. Open **Import options** before choosing the file. For a CSV, check whether the first row contains column names. For TXT, DOCX, or a text-based PDF, choose a sentence, a paragraph, or the whole file as the document unit. Scanned pages require optical character recognition first.
2. Click **Choose file**. Read a few rows to check Hebrew characters and punctuation. If **Retained** differs from **Source rows**, open **Excluded rows and reasons**.
3. Under **Settings → Text & cleaning**, check **Select text column** and **Source / author ID**. If you set a limit on documents per author, check how many rows it excludes.
4. Under **Language & tokens**, select the language profile. In English or mixed text, lowercasing makes `US` and `us` indistinguishable. Turn off **Normalize Latin case** if you need to keep them separate.

## Code Hebrew by hand

In this exercise, the unit of analysis is a document. We want to count documents that mention both שיח ציבורי (*public discourse*) and קהילה (*community*). For this purpose we include הקהילה (*the community*) as an instance of קהילה and treat the two words in שיח ציבורי as a single phrase.

Start a new session. Click **Choose file** and open `docs/practice_he.csv` in the extracted folder. The 96 documents are split evenly between North and South. Select `text` as the text column, `author` as the source ID, and Hebrew as the language. Leave the other defaults in place except where indicated below.

### Set the coding rules

1. In **Stopwords**, clear **Include built-in stopwords for selected language**. Enter `מיותר` in **Add stopword(s)** and click **Add**. The exercise uses only this custom stopword.
2. Under **Vocabulary → Mappings**, enter `הקהילה` in **Original Word** and `קהילה` in **Replacement**. Click **Add / Update**. Leaving the replacement blank would delete the term.
3. Under **Vocabulary → Phrases**, type `שיח ציבורי` with a space in **Add a phrase manually**. Click **Add phrase**.
4. Under **Vocabulary → Frequencies**, click **Refresh frequencies**. The table should contain `שיח_ציבורי` and `קהילה`. Neither `הקהילה` nor `מיותר` should appear as a separate entry.

### Build the practice network

Open **Network analysis → Settings** and enter the following values. These thresholds were chosen for the exercise.

| Section | Setting | Value |
| --- | --- | --- |
| Co-occurrence | Co-occurrence window | Same document |
| Co-occurrence | Minimum supporting documents per edge | 4 |
| Edges & filtering | Edge weight | Count (co-occurrences) |
| Edges & filtering | Minimum edge weight | 5 |
| Edges & filtering | Minimum node degree | 1 |
| Communities | Community Algorithm | Leiden |

Click **Build network**. The result should have **13 nodes and 49 edges**. Both thresholds in this example count documents, so a pair needs at least five documents to appear in the graph.

In **Export**, click **Export Edges (CSV)**. Find `שיח_ציבורי` and `קהילה` in either order. The weight is **28**. To verify it in the original CSV, restrict the rows to those containing שיח ציבורי. Count קהילה and הקהילה as whole words, since one spelling contains the other.

| Form in the original text | North | South | Total |
| --- | ---: | ---: | ---: |
| קהילה only | 6 | 10 | 16 |
| הקהילה only | 6 | 2 | 8 |
| Both forms | 0 | 4 | 4 |
| **Documents containing either form** | **12** | **16** | **28** |

Adding the document frequencies for the two forms would count the four documents in the third row twice. Each document contributes once to the edge, even if both forms occur in it.

### When a Hebrew form is ambiguous

In `העיר גדולה` (*the city is large*), העיר means “the city.” In `הוא העיר על כך` (*he commented on it*), העיר is a verb. A rule that replaces העיר with עיר would change both sentences. Read several passages before applying a rule to the entire corpus.

If you only need an English label for a figure, double-click the English label cell under **Frequencies**. The original node and its counts stay the same.

Under **Negation words**, **Keep as separate words** lets you read each negation in context. **Remove with the stopwords** follows the active word lists. **Attach to the next word** joins adjacent words. Check expressions such as `לא רק` (*not only*) before interpreting the resulting terms. You can add a phrase manually if its meaning depends on several words.

The **Hebrew forms** tab is optional. It lists word forms you may wish to combine. Click **Add selected to mapping table** to apply the ones you accept. To see how your coding decisions affect the network, open **Diagnostics**, choose **Language choices**, and click **Run sensitivity analysis**.

## Read the map

In the practice network, קהילה has the most neighbors. A different term, אמון, has a larger sum of edge weights.

| Term | Degree | Strength |
| --- | ---: | ---: |
| קהילה (*community*) | 12 | 208 |
| אמון (*trust*) | 11 | 226 |

קהילה connects to every other term in this graph. אמון has one fewer neighbor, yet its ties carry more weight in total. A single document can contribute to several pairs, so strength can exceed the number of documents. To check whether two nearby nodes share an edge, consult the edge table.

For a study of attitudes toward the press, consider the statements “I trust the press” and “I do not trust the press.” Depending on the treatment of negation, both can contribute to the same edge. Under **Evidence & coding**, select the pair in **Edge** and read the supporting documents before assigning a position or naming a community. Retain the coding decisions and coder IDs with your study records.

## Compare groups

Use **Word scores** to compare the use of individual terms. To compare the frequency with which two terms occur together, continue with the practice network in **Compare networks**.

1. Select **Values of a column**. Set **Column** to `category`, group A to **North**, and group B to **South**.
2. In **Author / source column**, select `author`. For **Edge strength**, change the default, nPMI, to **Share of documents**. This setting is independent of the weight used to draw the network.
3. Click **Compare**. Check that the analysis includes 48 documents per group and that the permutation assigns authors to groups.
4. Read the results for the network as a whole. Then find the pair from the exercise in the edge table. Its shares are 12/48 in North and 16/48 in South. The difference is negative because the app subtracts B from A.

Report both group values, the difference, and the adjusted *q* value. A pair can appear in the plot even when no edge meets the selected threshold. In that case the plot displays the largest observed differences for inspection.

For a series of periods, use **Time comparison**. For a direct comparison of two periods, choose **Date ranges** in **Compare networks**. Check the date format and time zones, particularly for observations near midnight.

The [methods guide](methods.md#check-stability) explains how to assess stability and what each null model tests.

## Save and export

**Save project** downloads an `.rds` file with the original text, settings, and results. Store it with your confidential research materials. The `.Rproj` file opens the software in RStudio. Use the `.rds` file to resume your analysis.

| Task | Procedure |
| --- | --- |
| Resume an analysis | In **Data preview**, click **Choose project**, select a trusted RDS file, and click **Open project**. Check the source and retained row count. |
| Apply the same coding rules to another corpus | Save your work, then select **Import data → Choose file**. A successful import clears the results and retains the dictionaries and settings. Review them before rebuilding. |
| Begin an unrelated study | Save your work, stop the app in RStudio, and start it again. |
| Prepare a figure | In **Export**, choose PDF for print, SVG for editing, or PNG for a raster image. Check Hebrew reading order, overlapping labels, and the legend. |
| Archive the analysis | Export the node and edge tables as CSV files. Download comparison and validation results from their respective panels. Save **Methods summary (TXT)** and **Project manifest (JSON)** alongside them. |

## Troubleshooting

| Problem | What to check |
| --- | --- |
| R cannot find `setup.R` | Open `SemanticNetworkAnalysis.Rproj` in the extracted folder. In the console, `file.exists("setup.R")` should return `TRUE`. |
| Hebrew characters are unreadable | Save a fresh UTF-8 CSV from the original spreadsheet. Check the characters in **Data preview**. |
| **Build network** is unavailable | Load a file and select a text column in **Text & cleaning**. |
| The graph is empty | Check term frequencies, minimum support, the scale of the edge weights, and minimum degree. Vary one setting at a time. |
| The practice counts differ | In a fresh session, check that all 96 rows are present. Verify the stopword setting, the phrase, and the direction of the mapping. Check the threshold again after selecting Count. |
| An optional feature is unavailable | Review the messages from `source("setup.R")`. PDF import uses `readtext` and `pdftools`. SVG export uses `svglite`. Model-based Hebrew suggestions require `udpipe` and a separate Hebrew model. |

[Methods and reporting checklist](methods.md)
