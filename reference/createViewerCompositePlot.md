# Export a Composite Plot from Patient Data or Summaries

Export a Composite Plot from Patient Data or Summaries

## Usage

``` r
createViewerCompositePlot(
  study,
  clusterAssignments = NULL,
  clusterIds = NULL,
  conceptIds = NULL,
  selectedCluster = "all",
  outputPath = "viewer_composite.png",
  includeOrdinals = FALSE,
  showClusterOverlay = TRUE,
  showAge = FALSE,
  showMale = FALSE,
  showClusterBreakdown = TRUE,
  python = NULL,
  width = 1800,
  scale = 2,
  clusterK = NULL,
  timing = c("all", "first"),
  comparison = NULL,
  occurrence = NULL
)
```

## Arguments

- study:

  A patient or summary folder, a CohortContrastObject/list, or an object
  returned by
  [`readSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/readSummary.md).

- clusterAssignments:

  Optional data frame with `cluster_id` and `subject_id` for patient
  data. Summary inputs use their stored clustering solutions.

- clusterIds:

  Optional cluster IDs to include in the right-side cluster breakdown
  columns. Default `NULL` includes all clusters.

- conceptIds:

  Optional concept IDs to include. Default `NULL` includes all available
  concepts.

- selectedCluster:

  Cluster to highlight with a selected-cluster overlay in the event,
  prevalence, age, and male percent columns. Use `"all"` for no overlay.

- outputPath:

  Output `.png` or `.html` path.

- includeOrdinals:

  Include ordinal concept rows.

- showClusterOverlay:

  Show selected-cluster overlay when `selectedCluster` is not `"all"`.

- showAge:

  Include the optional age column. Defaults to FALSE.

- showMale:

  Include the optional male percent column. Defaults to FALSE.

- showClusterBreakdown:

  Include the right-side cluster breakdown columns.

- python:

  Optional Python executable.

- width:

  PNG width in pixels.

- scale:

  PNG export scale.

- clusterK:

  Stored clustering solution to use with summary input. If omitted, uses
  the available solution with the highest silhouette score, or the
  smallest stored k when scores are unavailable.

- timing:

  `"all"` shows all recorded occurrences. `"first"` uses each patient's
  earliest recorded occurrence per concept and omits ordinal rows. Old
  summaries without first-occurrence aggregates must be re-exported to
  use this view. Changing timing alone omits all-occurrence cluster
  timing overlays; a complete first-occurrence analysis uses its stored
  first-occurrence clusters.

- comparison:

  Named comparison to plot. Defaults to the active comparison.

- occurrence:

  Optional occurrence number 1 to 10 or NA for all records, with `"all"`
  and `"first"` retained as aliases, selected with
  [`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md).
  NULL uses the study's saved mode. Unlike `timing`, this also selects
  occurrence counts and stored cluster summaries.

## Value

Invisibly returns the output path, timing view, displayed columns and
cluster selection. HTML files are self-contained and do not open a
browser.

## Details

PNG export requires Plotly \>= 6.1.1, Kaleido \>= 1.0.0, and Chrome or
Chromium.
[`installPythonDeps()`](https://healthinformaticsut.github.io/CohortContrast/reference/installPythonDeps.md)
installs the Python packages, not the browser. Kaleido uses an existing
browser in headless mode. Set `BROWSER_PATH` to the browser executable
if it is not detected. HTML export does not require Chrome or Chromium.

## Examples

``` r
if (FALSE) { # \dontrun{
summary <- readSummary("my_study_summary")
summary$tables$occurrence_counts
createViewerCompositePlot(summary, clusterK = 3, timing = "first",
                          showAge = TRUE, showMale = TRUE,
                          outputPath = "composite.html")
} # }
```
