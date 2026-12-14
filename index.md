# CohortContrast

[![CRAN
status](https://www.r-pkg.org/badges/version/CohortContrast)](https://CRAN.R-project.org/package=CohortContrast)

CohortContrast helps you find clinical concepts that are more common in
one cohort than another. Use an OMOP CDM to compare diagnoses,
treatments and other recorded events, then explore their timing and
patient groups in the Viewer.

## Installation

The examples below use **CohortContrast 1.1.0 or later**, available from
GitHub:

``` r

# install.packages("devtools")
devtools::install_github("HealthInformaticsUT/CohortContrast")
library(CohortContrast)
```

You can also install the CRAN release with
`install.packages("CohortContrast")`. Check
`packageVersion("CohortContrast")` before using the examples below.

## Usage

### 1. Choose your target cohort

The target is the group you want to study. This example reads cohort
**208** from a results schema’s `cohort` table. It assumes you already
have a database connection called `db` and a CDM reference called `cdm`;
see
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html)
for the connection code.

``` r

cdmResultsSchema <- "my_results_schema" # Change to your results schema.

targetTable <- cohortFromCohortTable(
  cdm = cdm,
  db = db,
  tableName = "cohort",
  schemaName = cdmResultsSchema,
  cohortId = 208
)
head(targetTable)
```

`targetTable` has one row per patient and observation interval:

| cohort_definition_id | subject_id | cohort_start_date | cohort_end_date |
|----------------------|------------|-------------------|-----------------|
| 208                  | 101        | 2020-01-15        | 2021-01-14      |
| 208                  | 102        | 2020-03-01        | 2021-03-01      |

The rows above illustrate the format. In your analysis, IDs and dates
come from your own cohort. You can also build this table from a data
frame, CSV or ATLAS JSON;
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html#building-a-target-cohort)
shows each option.

### 2. Add a comparison

Here we extract diagnoses and drugs from the target and compare them
with a matched cohort, requesting three controls per target patient:

``` r

controlTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)

study <- prepareTarget(
  cdm, targetTable,
  domainsIncluded = c("Condition", "Drug"),
  studyName = "my_study"
)
study <- addComparison(study, "matched", controlTable = controlTable, cdm = cdm)
features <- getDataFeatures(study, comparison = "matched")
head(features)
```

You can add another comparison to the same target. For example, an
inverse control uses the same patients’ observed time outside their
target intervals:

``` r

selfTable <- createControlCohortInverse(cdm, targetTable)
study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
getDataFeatures(study, comparison = c("matched", "self"))
```

Each comparison keeps its own results. Names such as `self` and
`matched` are labels; the tests remain independent-cohort tests. See
[Compare several
populations](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.html)
for mapping, concept removal and occurrence selection.

### 3. Save and explore

Save both comparisons together:

``` r

saveCohortContrastStudy(study, "results/my_study")
```

The Viewer needs a configured Python environment. Check it, then open
the folder containing your studies:

``` r

configurePython()
checkPythonDeps()
# If dependencies are missing: installPythonDeps()
runCohortContrastViewer(dataDir = "results", openBrowser = FALSE)
```

Open the printed URL, choose `my_study`, and switch between `matched`
and `self` using **Comparison**. Use **Occurrences** to select all
events or an occurrence number. Merges in the Viewer stay in memory
until you click **Save Study State Copy**.

## Try it without a database

The package includes patient-level (`lc500`) and summary (`lc500s`)
examples:

``` r

exampleDir <- system.file("example", "st", package = "CohortContrast")
exampleStudy <- loadCohortContrastStudy("lc500", pathToResults = exampleDir)
head(getDataFeatures(exampleStudy))
```

After configuring Python, use `runCohortContrastViewer(exampleDir)` to
explore them.
[Execution](https://healthinformaticsut.github.io/CohortContrast/articles/a01_execution.html)
also walks through analysis and saving.

## Learn more

- [Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html):
  connect to a CDM and define cohort tables.
- [Compare several
  populations](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.html):
  add comparisons, map and remove concepts.
- [Viewer
  guide](https://healthinformaticsut.github.io/CohortContrast/articles/a02_interface.html):
  explore plots and curate a study.
- [Patient and summary
  modes](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.html):
  create aggregate results for sharing.
- [Air-gapped
  setup](https://healthinformaticsut.github.io/CohortContrast/articles/a10_air_gapped_server_setup.html):
  run on an offline server.
- [Function
  reference](https://healthinformaticsut.github.io/CohortContrast/reference/index.html):
  arguments and detailed behavior.

Questions or bugs? [Open an
issue](https://github.com/HealthInformaticsUT/CohortContrast/issues).
