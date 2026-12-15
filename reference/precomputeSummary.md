# Pre-compute Summary Data for a Study

Generates aggregated summary data from patient-level parquet files,
removing all individual patient information. This creates a "summary
mode" dataset without patient identifiers. Review the selected
disclosure settings before sharing the output.

## Usage

``` r
precomputeSummary(
  studyPath,
  outputPath = NULL,
  clusterKValues = c(2, 3, 4, 5),
  conceptLimit = 60,
  minCellCount = 0,
  maxParallelJobs = 1,
  minibatchKMeansCutoffPatients = 50000,
  generatorTables = TRUE,
  overlapConceptLimit = 500,
  overlapOccurrences = NULL
)
```

## Arguments

- studyPath:

  A patient-level `CohortContrastObject` or the path to a directory
  containing patient-level parquet files (data_patients.parquet,
  data_features.parquet, etc.). Objects are saved privately to a
  temporary study folder, which is removed when this function finishes
  or fails.

- outputPath:

  Summary output folder, separate from studyPath. Default is studyPath +
  "\_summary" for path input. Required for object input. Use an empty
  folder for a new export. Unrelated CSVs already in an output folder
  are rejected rather than deleted. Folders containing patient-level
  study files are rejected to keep aggregate exports separate from
  patient data.

- clusterKValues:

  Vector of k values to pre-compute clustering for. Default is c(2, 3,
  4, 5).

- conceptLimit:

  Maximum number of concepts to use for clustering. Default is 60.

- minCellCount:

  Minimum patient count for small cell suppression (privacy). Existing
  viewer tables round counts between 1 and (minCellCount-1) up to
  minCellCount. New occurrence and burden tables merge adjacent bands
  instead. Pair timing and numbered-occurrence timing always require at
  least max(minCellCount, 5) actual patients. Unsupported pair counts
  are missing; pairs with insufficient support are omitted. Pair medians
  and correlations require at least 20 patients. Counts are never raised
  to meet these rules. Default is 0, disabling legacy suppression while
  retaining these timing requirements. Set to e.g. 5 to apply
  suppression to the other tables.

- maxParallelJobs:

  Maximum number of parallel clustering jobs. Default is 1 (sequential)
  to avoid out-of-memory errors on servers. Set to 2-4 on machines with
  ample RAM for faster execution.

- minibatchKMeansCutoffPatients:

  If target patient count is greater than this value, clustering uses
  MiniBatchKMeans instead of KMedoids. Default is 50000.

- generatorTables:

  Include the additional aggregate tables. Default is TRUE. Cluster
  solutions with a cluster smaller than max(minCellCount, 20) are
  skipped. FALSE omits these additional tables and retains the earlier
  clustering rules. First-occurrence timing and export status are always
  generated.

- overlapConceptLimit:

  Maximum number of full clinical rows included in overlap pair
  calculations, independently of `conceptLimit`. A positive whole number
  or `Inf` for no limit. Default is 500. With automatic occurrence
  selection, main rows take priority within this limit. With explicit
  `overlapOccurrences`, insufficient capacity raises an error and
  preserves the previous complete export.

- overlapOccurrences:

  Numbered occurrence rows to include in overlap pairs in the all-record
  analysis, in addition to every retained main row. `NULL` keeps
  automatic selection with main rows first; `integer(0)` explicitly
  selects main rows only. Otherwise provide whole numbers from 1 to 10;
  duplicates are removed and ranks sorted. Numbered analysis views
  retain only their own selected occurrence. Larger selections require
  more memory and computation because the number of pairs grows
  quadratically.

## Value

A list with:

- outputPath:

  Path to the generated summary directory.

- files:

  Named list of generated file paths

- metadata:

  Study metadata including demographics and clustering info

- status:

  Export state (complete or partial) and a compact table of written,
  skipped and failed outputs with reasons.

- comparisons:

  For a named-comparison study, exports for each saved comparison. All
  named views are exported, with the active view also materialized at
  the root for older readers.

- activeComparison:

  The active named view, when exporting a comparison study.

## Details

Named-comparison studies export complete all-record and applicable
numbered occurrence analyses (1 to 10) in separate folders, retaining
every comparator. Numbering uses distinct finite recorded relative times
per patient/concept key. Patients without the selected occurrence remain
in the cohort denominator. The selected analysis is also exposed at the
root for older readers. Both views can be read and switched without
patient records using
[`readSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/readSummary.md)
and
[`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md).
Exporting several views requires more computation and disk space than
one view.

The function pre-computes:

- Concept-level timing for all occurrences and for the first record per
  patient

- Age and gender statistics per concept

- Ordinal concept summaries (1st, 2nd, 3rd occurrences)

- Clustering results for k=2,3,4,5 clusters

- Cluster overlap and differentiation metrics

- Occurrence-count, patient-burden and pair-timing tables for external
  analysis

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires a reticulate-compatible Python installation and Viewer dependencies.
if (interactive() && requireNamespace("reticulate", quietly = TRUE) &&
    (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
  configurePython(createVenv = FALSE)
  deps <- checkPythonDeps()
  if (all(deps$installed)) {
    studyPath <- system.file("example", "st", "lc500", package = "CohortContrast")
    outputPath <- file.path(tempdir(), "lc500_summary")
    result <- precomputeSummary(
      studyPath = studyPath,
      outputPath = outputPath,
      clusterKValues = c(2, 3),
      conceptLimit = 20,
      maxParallelJobs = 1
    )
    result$outputPath
  }
}
} # }
```
