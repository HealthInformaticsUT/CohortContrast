# Read CohortContrast Aggregate Results

Read the aggregate Parquet tables in a summary folder produced by
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md).
No Python session or viewer is needed.

## Usage

``` r
readSummary(path)
```

## Arguments

- path:

  Path to an extracted summary folder containing
  `concept_summaries.parquet`.

## Value

A `CohortContrastSummary` list with these components:

- path:

  The normalised summary folder path.

- tables:

  Available aggregate tables, named by filename without the `.parquet`
  suffix.

- clusters:

  Available clustering results, named `"2"`, `"3"` and so on. Each
  contains the available `summary`, `pairwise_overlap` and
  `patient_burden` tables for that number of clusters.

- metadata:

  The contents of `metadata.json` as a nested list, or an empty list
  when that file is absent.

- status:

  The recorded export status. Older folders without this information
  have `state = "unknown"`.

- comparisons:

  Saved aggregate views keyed by comparison name. Older folders are
  exposed as one `"default"` view.

- activeComparison:

  Name of the currently selected aggregate view.

- concept_log:

  Concept-only decision history, without patient records or detailed
  statistical evidence.

- occurrenceMode:

  The active occurrence analysis: `"all"`, `"first"`, or an occurrence
  number from 2 to 10.

- occurrenceViews:

  When provided by the export, complete aggregate occurrence views
  selectable with
  [`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md).

- timeOriginDays:

  The fixed day offset used for event timing, when recorded by the
  export. Zero means the original cohort start.

## Details

Only the package's recognised aggregate filenames are read.
Patient-level files, unknown files and file paths recorded in metadata
are not followed. Optional tables are omitted when absent, so older
summaries remain readable.

Missing values are kept as `NA`. A missing statistic can mean
suppression, insufficient support or an undefined calculation. The
reader does not replace missing statistics with `"<5"` or with zero. The
export status describes the recorded export run, rather than a new
assessment of the folder's completeness.

## Examples

``` r
if (FALSE) { # \dontrun{
results <- readSummary("results/my_study_summary")
results$tables$concept_summaries
results$tables$pairwise_timing
results$clusters[["3"]]$patient_burden
} # }
```
