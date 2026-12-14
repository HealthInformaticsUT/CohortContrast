# Patient vs Summary Mode

## Introduction

CohortContrast Viewer supports two data modes:

- **Patient**: uses patient-level parquet files (for example
  `data_patients.parquet`).
- **Summary**: uses precomputed aggregate parquet files (for example
  `concept_summaries.parquet`).

In the **Studies** table, the `Mode` column shows this in one word:
`Patient` or `Summary`.

![Study selection with mode
column](../reference/figures/a02_study_selection.png)

Study selection with mode column

## How each mode is produced

- **Patient mode**: produced directly by
  `CohortContrast(..., createOutputFiles = TRUE)`.
- **Summary mode**: produced by
  `precomputeSummary(studyPath = ..., outputPath = ...)`.

The bundled example studies include one patient-mode study and one
summary-mode study:

``` r

patientStudyPath <- system.file("example", "st", "lc500", package = "CohortContrast")
summaryStudyPath <- system.file("example", "st", "lc500s", package = "CohortContrast")

data.frame(
  study = c("lc500", "lc500s"),
  mode = c(
    CohortContrast::checkDataMode(patientStudyPath)$mode,
    CohortContrast::checkDataMode(summaryStudyPath)$mode
  )
)
#>    study    mode
#> 1  lc500 patient
#> 2 lc500s summary
```

This mirrors the distinction shown in the Viewer study-selection table.

``` r

summary_result <- CohortContrast::precomputeSummary(
  studyPath = file.path(getwd(), "studies", "LungCancer_1Y"),
  outputPath = file.path(getwd(), "studies", "LungCancer_1Y_summary"),
  clusterKValues = c(2, 3, 4, 5),
  minCellCount = 5
)

# Open viewer and load the summary study
CohortContrast::runCohortContrastViewer(
  dataDir = file.path(getwd(), "studies")
)
```

[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
is an explicit R operation that fits the requested precomputed cluster
models and writes aggregate files to `outputPath`. Its CPU, memory and
storage costs depend on the comparisons, occurrence views, cluster
counts and requested summary tables. It does not run automatically when
the Viewer opens or a merge finishes. To share an edited working study
as aggregates, first save a patient-study copy, then precompute a
separate summary folder from that copy.

## What is different in the UI

- **Mappings merge actions**:
  - Patient: available (`Manual Merge`, `Hierarchy Suggestions`,
    `Correlation Suggestions`).
  - Summary: disabled (history is still visible).
- **Clustering updates**:
  - Patient: opening a saved view can fit an initial model; `Recluster`
    explicitly fits a new model.
  - Summary: clustering uses precomputed artefacts for selected `k` when
    filters are applied.
- **Data granularity**:
  - Patient: row-level patient events are available.
  - Summary: only aggregate summaries are available.

### Initial loading and working edits

Loading an original or newly saved patient view reads its records,
prepares the concept table and, when enough eligible concepts are
available, fits its initial cluster model. These stages can take time on
a large study. Applying display filters or changing the cluster view
does not fit another patient model.

A patient merge updates an unsaved working study in RAM. It refreshes
concept statistics and cluster summaries while retaining existing
patient assignments and labels for each known comparison and occurrence
view. A working view without earlier assignments asks for **Recluster**;
it does not borrow another view’s model or fit one automatically. The
previous silhouette describes the original fit, not a new fit after the
merge.

Original saved views may be read from the Viewer cache. That cache is
separate from working edits and is not a backup for them. Only **Save
Study State Copy** writes the complete edited study. Save before
stopping the Viewer, then generate new aggregates separately if needed.
The [Mappings
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md)
describes live stage and elapsed-time feedback, cancellation, deadlines
and recovery after a failed request.

### Measured initial-load example

During 1.1.0 pre-release verification, one headless Viewer check on the
same workstation and configuration reduced the initial All-view workflow
from 496 seconds to 113 seconds. The named patient study had 5,000
target and 5,000 control members. The reported view was the self
comparison, with the complete 6,831-row main-and-ordinal concept table,
the same 180-feature clustering matrix, two clusters and three concept
rows plotted. Its matched comparison intentionally retained a
3,750-member target subset; this was a comparison definition, not
patient sampling for speed.

Table preparation changed from about 237 to 36 seconds, and initial
cluster preparation from 192 to 30 seconds. These stages include
preparation and summary work, rather than only the fitting algorithm.
The check matched the complete feature table, clustering input matrix,
assignments and ordered cluster summaries before and after the
optimization. All patients and retained records remained in the
calculations.

These are observed timings for one before/after workflow, not a runtime
promise or a measurement of
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
or Save. Hardware, memory pressure, cache state, event counts, concept
counts and clustering settings affect waiting time.

## Shared analysis and display controls

The global **Occurrences** selector in the sidebar controls the
analysis, tables, plots and exports. The concepts table omits
test-result and p-value columns. Its **Occurrence** column filter
accepts `All` or a number from 1 to 10, ignoring letter case and spaces
around the value. Its default exact match keeps `1` separate from `10`.

In Demographics, **Ordinal Progression** compares all available
occurrence ranks for a chosen concept in the selected comparison. It
shows the same progression while the sidebar selects All, first or a
later occurrence. The other demographic panels continue to describe the
selected occurrence view. The concept search distinguishes domains and
abstraction levels when IDs are shared. If a legacy folder contains only
one projected occurrence, that is the only rank available until the
study is re-exported from retained patient data. The **Ordinal Sex
Progression** chart shows male and female percentage lines without
confidence interval bars. The Viewer header omits internal
study/comparison/occurrence paths; the sidebar provides the study,
comparator and occurrence selections.

Missing or withheld metrics display `NA`; a recorded zero displays zero.
With `minCellCount = 5`, statistical fields can be withheld when an
exposed or unexposed group in either cohort contains one to four
patients. A timing summary can remain available while those comparison
statistics are withheld. Unavailable enrichment is not evidence of high
enrichment.

New summary exports store 95% confidence intervals for male proportion
using distinct contributing patients with recorded gender and the same
normal approximation as patient mode. Intervals require at least
`max(minCellCount, 5)` actual contributors. They are used in figures,
cluster overlays and TSV exports. Existing summaries without these
stored bounds keep their point estimates; re-export them from the saved
patient study to add the intervals. Rounded prevalence counts and counts
of available ages cannot reconstruct the missing gender-specific
support.

### Demographics minimum-patient filter

The minimum-patient slider ranges from zero to the current target
population or the selected cluster’s population at the active cluster
count, in steps of one. Zero applies no additional minimum. Initially,
the automatic minimum is 5% of that population, rounded up. It follows
population changes until you adjust it.

Each study remembers your requested minimum for the browser session
across comparison, occurrence, tab and page reloads. A smaller view
temporarily clamps the value; returning to a larger view restores your
request. For example, a requested minimum of 50 becomes 20 in a
20-person cluster and returns to 50 when you return to the 120-person
target population.

Summary mode uses only released population counts. An unavailable
population size disables the control at zero; counts are not
reconstructed from concept or age statistics. Lowering the slider does
not reveal missing or withheld values.

## Recommended usage

- Use **Patient** mode for interactive concept curation and merge
  decisions.
- Use **Summary** mode for faster sharing and reproducible visualization
  of precomputed results.
