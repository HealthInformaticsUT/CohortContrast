# Patient vs Summary Mode

## Introduction

The **Mode** column in **Studies** tells you what you have opened:

| Mode | What it contains | What you can do |
|----|----|----|
| **Patient** | Individual patient events | Explore results and merge concepts. |
| **Summary** | Precomputed counts, timings and other aggregates | Explore and share results; concept merging is disabled. |

Select a study to open it. To change between patient and summary data,
choose a different study. The bundled examples are `lc500` (patient) and
`lc500s` (summary). See [Opening the
Viewer](https://healthinformaticsut.github.io/CohortContrast/articles/a02_interface.html#introduction)
for the R command.

![Study selection with mode
column](../reference/figures/a02_study_selection.png)

Study selection with mode column

## How each mode is produced

Patient studies are saved from an analysis with
[`saveCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveCohortContrastStudy.md)
or `createOutputFiles = TRUE`. To make a separate aggregate copy, run
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
on a saved patient study:

``` r

studyDir <- file.path(getwd(), "results")

CohortContrast::precomputeSummary(
  studyPath = file.path(studyDir, "my_study"),
  outputPath = file.path(studyDir, "my_study_summary"),
  clusterKValues = c(2, 3, 4, 5),
  minCellCount = 5
)

CohortContrast::runCohortContrastViewer(dataDir = studyDir, openBrowser = FALSE)
```

Replace these paths with your saved study and a separate output folder.
Summary generation can take time and runs only when you request it. It
does not happen automatically when you open the Viewer or finish a
merge.

## What is different in the UI

In **Patient** mode, opening a saved view can fit its initial clusters.
**Recluster** fits a new model when you request one. Display filters and
table selection do not refit the model.

In **Summary** mode, the Viewer loads existing cluster results. Choose
an available cluster count and click **Apply Filters** to use it.
**Recluster** and concept merging are disabled because aggregates cannot
recover individual patient events or the overlap needed for a merge.
Mapping history remains available.

### Initial loading and working edits

Patient merges preserve known cluster assignments and update their
concept summaries. All named comparisons and available occurrence views
remain part of the edited study. If a working view has no previous
assignments, choose **Recluster** to create them.

A merge does not save your changes. Use **Save Study State Copy** to
write the complete edited study to a new folder before stopping the
Viewer. To update a summary study, generate it again from that saved
patient copy. The [Mappings
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md)
explains progress, cancellation and saving.

## Shared analysis and display controls

Use **Comparison** to choose a named comparator and **Occurrences** to
select All or an available occurrence from 1 to 10. Both modes show one
selected view at a time, and its table, plots and exports stay together.
Occurrences refer to the records retained in the study, not first-ever
clinical history. Older summaries may offer fewer views; recreate them
from patient data when you need additional results.

The concept table’s **Occurrence** filter accepts `All` or a number.
Matching is case-insensitive and exact, so `1` does not match `10`. Use
**Heritage Type** and **Level** to distinguish rows with a shared
concept ID.

Demographics’ **Ordinal Progression** shows all available ranks for the
chosen concept and comparison, even when the sidebar selects one
occurrence. Other demographic panels follow the selected view. See
[Demographics](https://healthinformaticsut.github.io/CohortContrast/articles/a08_demographics_tab.md)
for the charts and intervals.

### Missing and withheld values

`NA` is not zero. A value may be unavailable because it was not computed
or saved, or it may be withheld under the study’s small-group rules. A
displayed zero is a recorded zero. Timing can be available even when
comparison statistics are withheld.

Pair timing always requires at least **five actual patients**, even if
`minCellCount` is zero or one. Some pair summaries require more support.
Counts rounded for disclosure do not establish that support. Lowering a
display filter does not reveal withheld values or reconstruct a missing
result.

### Demographics minimum-patient filter

The slider runs from zero to the selected population size. Zero adds no
minimum; the initial choice is 5% of that population, rounded up. After
you adjust it, the study remembers your request for the browser session.
A smaller view clamps the value temporarily, and a larger view restores
it.

Summary mode uses only released population counts. If the population
size is unavailable, the slider is disabled. Lowering it does not change
disclosure rules.

## Recommended usage

Use **Patient** mode when reviewing and combining concepts. Use
**Summary** mode when browsing or sharing precomputed results. Keep the
saved patient study if you may need new merges, occurrence views or
summary exports later.
