[Home](../README.md) / User guide &nbsp; · &nbsp; [Methods](methods.md) &nbsp; · &nbsp; [Practice CSV](practice_he.csv)

# From text to a semantic network

**Hebrew Semantic Network Analysis · 6.6.1**

Start with the built-in sample to learn the controls. Then use the practice file to answer a specific question. **How many documents mention both “public discourse” and “community” once we combine two Hebrew forms of “community”?**

[First network](#build-your-first-network) · [Prepare data](#prepare-your-data) · [Manual coding](#code-hebrew-by-hand) · [Read the map](#read-the-map) · [Comparison](#compare-groups) · [Export](#save-and-export) · [Help](#troubleshooting)

## Build your first network

Follow the [installation steps](../README.md#run-the-app). Keep R running while you work. If you prefer a terminal, open the extracted folder, run `Rscript setup.R` once and start the app with `Rscript -e 'shiny::runApp(".", launch.browser = TRUE)'`.

1. In **Data preview**, select **Load sample**. Look for 72 retained documents and the text column `text`.
2. Choose **Network analysis** and **Build network**. Keep the defaults. The example below produced 21 nodes, 66 edges and three communities. Positions and colors can vary.
3. Select **Expand** to see the map in detail. Press **Esc** to return.
4. Open **Interactive view** and search for `קהילה` (community). Choose the term and inspect its neighbors.
5. Return to **Network analysis**. Select a term in **Nodes**, then open **Context** to read it in the text.

![The built-in sample, with three groups of Hebrew terms and a panel for network settings.](images/network.png)

On a narrow screen, open the menu to move between analyses. Use **Settings** to reveal the controls for the current view. A **Live** change updates the display immediately. After a **Rebuild** change, select **Build network** again and rerun any comparisons or validation you plan to report.

## Prepare your data

Decide what counts as one document. For a survey, one answer per row lets you count how many answers contain a pair of terms. If you put all of one person's answers in a single row, words from different answers can form a pair.

Save a spreadsheet as **UTF-8 CSV** with a header row. Keep the original file in a separate research folder.

| Example field | What belongs here | Why it matters |
| --- | --- | --- |
| `text` | One answer, post or passage | Select the column to analyze. |
| `author` | A stable pseudonymous ID such as P042 | Identify multiple observations from one source. |
| `category` | A group or condition | Compare two sets of documents. |
| `date` | A date such as 2026-01-15 | Study periods or compare two date ranges. |

Only a text field is needed for a basic network. Two respondents can give identical answers. Deduplicating by text would discard one of those observations.

1. Open **Import options** before selecting a file. For CSV, check the header setting. For TXT, DOCX and text-based PDF, choose paragraphs, sentences or the whole file. Scans need text recognition first.
2. Select **Choose file**. Inspect several rows, including punctuation and Hebrew text. Compare **Source rows** and **Retained**. Open **Excluded rows and reasons** if counts differ.
3. Under **Settings → Text & cleaning**, confirm **Select text column** and **Source / author ID**. Check any cap on documents per author.
4. In **Language & tokens**, choose the language profile. For mixed text, consider whether case matters. Converting both `US` and `us` to lowercase merges them.

## Code Hebrew by hand

Use a fresh session and open `docs/practice_he.csv` from the extracted folder. The file contains 96 synthetic documents split evenly between North and South. Set the text column to `text`, the author ID to `author` and the language to Hebrew. Leave other settings at their defaults unless a step below changes them.

| Step | Control | Action |
| --- | --- | --- |
| 1. Exclude a word | **Stopwords** | Clear **Include built-in stopwords for selected language**. Enter `מיותר` in **Add stopword(s)** and select **Add**. |
| 2. Merge forms | **Vocabulary → Mappings** | Enter `הקהילה` under **Original Word** and `קהילה` under **Replacement**. Select **Add / Update**. A blank replacement deletes the original term. |
| 3. Keep a phrase together | **Vocabulary → Phrases** | Enter `שיח ציבורי` with a space in **Add a phrase manually** and select **Add phrase**. |
| 4. Check the dictionary | **Vocabulary → Frequencies** | Select **Refresh frequencies**. Look for `שיח_ציבורי` and `קהילה`. The separate forms `הקהילה` and `מיותר` should be absent. |

Open **Network analysis → Settings**. Select **Same document** and set **Minimum supporting documents per edge** to **4**. Under **Edges & filtering**, choose **Count (co-occurrences)**, set **Minimum edge weight** to **5** and **Minimum node degree** to **1**. Under **Communities**, choose **Leiden**. Select **Build network**.

**Check your result.** You should see **13 nodes and 49 edges**. In **Export**, select **Export Edges (CSV)**. Find the pair `שיח_ציבורי` and `קהילה` in either order. Its weight of **28** means that 28 documents include both terms. Repetitions within a document count once. With these settings, the weight threshold of five is stricter than the support threshold of four.

### When a Hebrew form is ambiguous

A mapping applies everywhere. In `העיר גדולה`, the first word means “the city.” In `הוא העיר על כך`, the same spelling means “commented.” Read several contexts before combining `העיר` with `עיר`. To translate a term for a figure, edit its English publication label in **Frequencies**. This preserves the original node and its counts.

Under **Negation words**, use **Keep as separate words** to inspect negation yourself. **Remove with the stopwords** follows the active lists. **Attach to the next word** joins adjacent terms, so check expressions like `לא רק` (“not only”). Define phrases manually when needed.

**Hebrew forms** offers optional suggestions. Only **Add selected to mapping table** applies selected suggestions. You can skip this tab entirely. To check how coding choices affect the graph, open **Diagnostics**, choose **Language choices** and select **Run sensitivity analysis**.

## Read the map

Use the practice graph to distinguish two ways a word can be central.

| Term | Degree | Strength | Reading |
| --- | ---: | ---: | --- |
| קהילה (community) | 12 | 208 | It connects to every other retained term. |
| אמון (trust) | 11 | 226 | It has fewer neighbors and a larger sum of edge weights. |

A document can contribute to several edges. This is why strength can exceed the number of documents. Check the edge table before interpreting two nearby points on a map.

Under **Evidence & coding**, select an **Edge** and inspect its supporting documents. Both “I trust the press” and “I do not trust the press” can produce a link between *trust* and *press*. Read the passages before assigning a position or naming a community. Keep coding decisions and coder identifiers with your study materials.

## Compare groups

For differences in individual terms, choose **Word scores**. For differences in connections, use **Compare networks**. The following example uses the practice network from the manual exercise.

1. Choose **Values of a column**, set **Column** to `category`, and choose **North** for A and **South** for B.
2. Set **Author / source column** to `author`. Check **Edge strength** separately. Its default is nPMI, even if the map uses counts. Choose **Share of documents** for a comparison of proportions.
3. Select **Compare**. Verify that each group contains 48 documents and that labels are permuted between authors.
4. Read the whole-network results first. For a particular pair, record both values, the difference A minus B and the adjusted *q* value. A positive difference means a higher value in North. The plot can display exploratory differences even when no edge passes the statistical threshold.

For a sequence of periods, open **Time comparison**. To test two periods directly, choose **Date ranges** in **Compare networks**. Confirm the date format, source time zone and day boundaries before counting documents.

Before drawing conclusions, [check stability and choose a suitable null model](methods.md#check-stability).

## Save and export

**Save project** downloads an RDS file containing your source data, settings and results. Treat it as confidential. The `.Rproj` file opens the software in RStudio. The `.rds` file restores a research session.

| Goal | Action |
| --- | --- |
| Resume work | In **Data preview**, use **Choose project** and **Open project** with a trusted RDS. Verify the source and retained rows. |
| Reuse coding rules | Save first. Select **Import data → Choose file**. A successful import clears results and keeps dictionaries and settings. Review them and rebuild. |
| Start an unrelated study | Save the project, stop the app in RStudio and start it again. |
| Prepare a figure | In **Export**, choose PDF for print, SVG for editing or PNG for a raster image. Check Hebrew labels, overlap and the legend. |
| Archive results | Export nodes and edges as CSV. Save comparison and validation tables from their own panels. Keep **Methods summary (TXT)** and **Project manifest (JSON)** with the study. |

## Troubleshooting

| Symptom | What to check |
| --- | --- |
| R cannot find `setup.R` | Open the extracted `SemanticNetworkAnalysis.Rproj` and check that `file.exists("setup.R")` returns `TRUE`. |
| Hebrew text appears garbled | Export a new UTF-8 CSV from your original spreadsheet. Inspect it in **Data preview**. |
| **Build network** is unavailable | Load a file and select a text column under **Text & cleaning**. |
| The graph is empty | Check term frequencies, support, the scale of the weight measure and minimum degree. Change one setting at a time. |
| The practice counts differ | Start a fresh session. Verify all 96 rows, the stopword checkbox, the phrase and the direction of the mapping. Recheck the weight threshold after choosing Count. |
| An optional feature is unavailable | Review the messages from `source("setup.R")`. PDF import uses `readtext` and `pdftools`, SVG export uses `svglite`, and model-based suggestions require `udpipe` and its separate Hebrew model. |

[Methods and reporting checklist →](methods.md)
