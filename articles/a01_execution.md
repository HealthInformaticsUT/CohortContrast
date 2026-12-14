# Execution

This guide uses CohortContrast 1.1.0 or later. Follow
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md)
to create the database connection and cohort table, or try the bundled
results below without a database.

## Try a workflow without a database

Load the bundled lung cancer study and inspect its concept statistics:

``` r

library(CohortContrast)
exampleDir <- system.file("example", "st", package = "CohortContrast")
exampleStudy <- loadCohortContrastStudy("lc500", pathToResults = exampleDir)
print(exampleStudy)
head(getDataFeatures(exampleStudy))
```

To explore these saved results in the Viewer, use `exampleDir` as
`dataDir` in the launch example below.

## Extract once and add named comparisons

Prepare the target once, then add a separate analysis for each control
cohort. Here, **self** compares the target patients with their own
observed time outside the target window. **matched** compares them with
age- and sex-matched controls.

This continues the PostgreSQL example in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md).
`cdm`, `db` and `cdmResultsSchema` come from that connection. Cohort
`208` must already exist in the results schema’s `cohort` table; replace
it with your own cohort ID when needed.

``` r

library(CohortContrast)

targetTable <- cohortFromCohortTable(
  cdm = cdm, db = db,
  tableName = "cohort", schemaName = cdmResultsSchema, cohortId = 208
)

study <- prepareTarget(
  cdm, targetTable,
  domainsIncluded = c("Drug", "Condition"),
  studyName = "my_study"
)

selfTable <- createControlCohortInverse(cdm, targetTable)
matchedTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)

study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)
features <- getDataFeatures(study, comparison = c("self", "matched"))
head(features)
```

Each comparison retains its own populations and statistics. The names
are labels: they do not enable paired or matched-set tests. The
package’s existing independent-cohort tests are used for both
comparisons.

## Save and open the results

Save the complete study, including both comparisons, to a folder under
`results`:

``` r

resultsDir <- file.path(getwd(), "results")
studyPath <- saveCohortContrastStudy(study, file.path(resultsDir, "my_study"))
```

An existing study folder is protected by default. Choose a new folder
name, or use `overwrite = TRUE` deliberately when replacing it.

With Python configured as described in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md),
launch the Viewer and open the URL printed in the R console:

``` r

runCohortContrastViewer(dataDir = resultsDir, openBrowser = FALSE)
```

Select **my_study**, then choose **self** or **matched** in the
Comparison selector. [The GUI
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a02_interface.md)
explains the table, plots and filters. Mappings made in the Viewer stay
in memory until you click **Save Study State Copy**. Stop the Viewer
with
[`stopCohortContrastViewer()`](https://healthinformaticsut.github.io/CohortContrast/reference/stopCohortContrastViewer.md).

## The parameters

Use `domainsIncluded` to choose which clinical domains to extract. The
example uses Drug and Condition; the default includes all supported
domains. See the function reference for the available settings:

- [`prepareTarget()`](https://healthinformaticsut.github.io/CohortContrast/reference/prepareTarget.md):
  extraction and abstraction levels.
- [`addComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/addComparison.md):
  comparator populations and test settings.
- [`getDataFeatures()`](https://healthinformaticsut.github.io/CohortContrast/reference/getDataFeatures.md):
  comparison and occurrence views.
- [`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md):
  the complete single-comparator workflow.

For mapping, concept removal and occurrence selection, continue with
[Iterative Comparisons and Concept
Decisions](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.md).

## Reloading a saved study

``` r

reloaded <- loadCohortContrastStudy("my_study", pathToResults = resultsDir)
getDataFeatures(reloaded, comparison = "matched")
```

### Include HTML and aggregate exports

To share aggregate results, precompute a separate summary folder:

``` r

export <- precomputeSummary(
  reloaded,
  outputPath = file.path(resultsDir, "my_study_summary"),
  minCellCount = 5
)
summary <- readSummary(export$outputPath)
```

This step needs Python. See [Patient vs Summary
Mode](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.md)
for the exported tables and disclosure rules, and
[`createViewerCompositePlot()`](https://healthinformaticsut.github.io/CohortContrast/reference/createViewerCompositePlot.md)
for HTML and PNG exports.
