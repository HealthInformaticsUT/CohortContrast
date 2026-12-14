# Execution

The modular workflow and new selection arguments below require
CohortContrast 1.1.0 or later. Run `packageVersion("CohortContrast")`
and follow the [installation
guidance](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html#installation)
if needed.

## Try a workflow without a database

The installed demonstration uses `lc500` to exercise named comparisons,
occurrence views, shared mapping, logged concept removal and save/load.
Its default path needs only R:

``` r

library(CohortContrast)
source(system.file("example", "release_candidate_demo.R", package = "CohortContrast"))
```

It creates a fresh temporary output folder. Python summaries and HTML
are optional: set `CC_DEMO_PYTHON=true` and `CC_DEMO_PYTHON_PATH` to an
existing environment before running it. The script does not install
dependencies, create an environment or open a browser.

### Include HTML and aggregate exports

The bundled quick start loads `lc500`, prints a compact result summary,
inspects concept statistics, maps two existing concepts, exports an HTML
plot, saves the mapped study, precomputes aggregate results and reads
them back into R. Each run uses a fresh folder under
[`tempdir()`](https://rdrr.io/r/base/tempfile.html) and does not open a
browser.

Configure Python for the HTML and summary steps, check its dependencies,
then run the installed quick-start script:

``` r

library(CohortContrast)
configurePython()
checkPythonDeps()
# If the check reports missing or incompatible dependencies:
# installPythonDeps()
source(system.file("example", "quick_start.R", package = "CohortContrast"))
```

The script’s Python and summary steps are not executed while building
this vignette. The [package home
page](https://healthinformaticsut.github.io/CohortContrast/index.html#usage)
also shows the complete code.

## Extract once and add named comparisons

Use the `cdm` connection and `targetTable` prepared in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md).
Build comparator cohort tables, then retain one shared target
extraction:

``` r

selfTable <- createControlCohortInverse(cdm, targetTable)
matchedTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)

study <- prepareTarget(cdm, targetTable, domainsIncluded = c("Drug", "Condition"))
study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)
getDataFeatures(study, comparison = c("self", "matched"))
```

Each comparison has its own populations, settings and statistics. The
names are labels: they do not enable paired or matched-set tests.
Continue with [Iterative Comparisons and Concept
Decisions](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.md)
for scoped mappings, global exclusions, occurrence selection and
save/load.

## Executing a database-backed study

[`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md)
also runs a complete single-comparator analysis. Prepare the connection,
`targetTable` and `controlTable` as described in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md),
then use the call below.

The chunk below shows what a saved study looks like after execution by
loading the bundled `lc500` example results:

``` r

if (requireNamespace("nanoparquet", quietly = TRUE)) {
  studyDir <- system.file("example", "st", package = "CohortContrast")
  study <- CohortContrast::loadCohortContrastStudy("lc500", pathToResults = studyDir)

  print(study)
}
#> CohortContrast result: lc500
#>   Patients: 500 target, 500 control
#>   Concepts: 16 available, 16 selected
#>   Domains: condition_occurrence, death, measurement, observation, procedure_occurrence, visit_detail
#>   Mapping rows: 0
#>   Comparisons: default
#>   Active comparison: default
```

This is the same type of output object you can reload from your own
saved study directory after running
[`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md).

``` r


################################################################################
#
# Execute
#
################################################################################

data = CohortContrast::CohortContrast(
  cdm,
  targetTable = targetTable,
  controlTable = controlTable,
  pathToResults = file.path(getwd(), "studies"),
  domainsIncluded = c(
    "Drug",
    "Condition",
    "Measurement",
    "Observation",
    "Procedure",
    "Visit",
    "Visit detail",
    "Death"
  ),
  minEnrichmentRatio = 2.5,
  maxConcepts = FALSE, # Disable the concept-count limit
  minTargetPrevalence = 0.01, # 1%; used by optional correlation combining
  complementaryMappingTable = NULL, # Optional manual concept mapping table
  getSourceData = FALSE, # If true will generate summaries with source data as well
  runChi2YTests = TRUE,
  runLogitTests = FALSE,
  createOutputFiles = TRUE,
  studyName = "LungCancer_1Y")
```

## The parameters

There are multiple parameters we can tweak for different outcomes:

### Inputs and output location:

`cdm` Connection to the database

`targetTable` Table for target cohort

`controlTable` Table for control cohort

`pathToResults` Path to the results folder, can be project’s working
directory

`domainsIncluded` list of CDM domains to include, choose from Drug,
Condition, Measurement, Observation, Procedure, Visit, Visit detail,
Death

`studyName` Optional name of the output study directory. The default
`NULL` generates a name automatically.

### Customization:

`runChi2YTests` boolean for running CHI2Y tests (chi-squared tests for
two proportions with Yates continuity correction)

`runLogitTests` boolean for logit-tests on the prevalence, builds a
model for predicting whether the patient is in target or control

`getAllAbstractions` boolean for creating abstractions’ levels for the
imported data, this is useful when using GUI and exploring data

`maximumAbstractionLevel` Maximum level of abstraction allowed, if
`getAllAbstractions` is TRUE, for hierarchy the concept_hierarchy table
is used

`getSourceData` boolean for fetching source data, the data abstraction
level which is used to map to OMOP CDM

`minEnrichmentRatio` Target/control prevalence-ratio threshold, default
`10`. Selection uses a strict `>` comparison: `2` selects ratios greater
than two, excluding a ratio of exactly two. This cutoff applies when
`maxConcepts = FALSE`.

`maxConcepts` Positive concept-count limit or `FALSE` (default, no count
limit). A count caps concepts per abstraction level before testing and
ranks selected concepts by enrichment afterward. For selection, this
replaces the `minEnrichmentRatio` cutoff; the test settings still apply.

`minTargetPrevalence` Target prevalence threshold used by the optional
correlation-combining step, default `0.005` (0.5%). Values are
fractions: `0.01` means 1%. This parameter does not filter the initial
statistical screen.

`complementaryMappingTable` Optional mapping table with `CONCEPT_ID`,
`NEW_CONCEPT_ID` and `NEW_CONCEPT_NAME`. The same format is accepted by
[`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md).
Source names are read from the data, `ABSTRACTION_LEVEL` defaults to -1
and `TYPE` to `"custom"`. Use `NULL` for no mapping.

`numCores` Number of cores to allocate to parallel processing. The
default uses 20% of detected cores, with a minimum of one.

`createOutputFiles` Boolean for creating output files, the default value
is TRUE.

`overwrite` Defaults to `FALSE`. Set `TRUE` explicitly to replace an
existing study folder with the same name.

`runRemoveTemporalBias` boolean for optional temporal-bias reduction
step after main workflow

`runAutomaticHierarchyCombineConcepts` boolean for optional
hierarchy-based post-processing

`runAutomaticCorrelationCombineConcepts` boolean for optional
correlation-based post-processing

### Notes:

The GUI has separate sliders for enrichment ratio and target prevalence.

The effect of `runChi2YTests` and `runLogitTests` can be toggled as a
filter.

With `createOutputFiles = TRUE`, the function writes a study directory
named by `studyName`, in this case `LungCancer_1Y`, inside
`pathToResults`. The study directory contains parquet files (for example
`data_patients.parquet`) and a metadata file `metadata.json`.

## Reloading a saved study

``` r

reloaded <- CohortContrast::loadCohortContrastStudy(
  studyName = "LungCancer_1Y",
  pathToResults = file.path(getwd(), "studies")
)
```

To save a result after mapping or other changes, use the full
destination folder path. An existing folder requires `overwrite = TRUE`:

``` r

savedPath <- CohortContrast::saveCohortContrastStudy(
  reloaded, tempfile("LungCancer_1Y_", tmpdir = tempdir())
)
```

Summary precomputation accepts either this saved folder or the result
object. An object requires an explicit summary destination:

``` r

summaryExport <- CohortContrast::precomputeSummary(
  studyPath = reloaded,
  outputPath = tempfile("LungCancer_1Y_summary_", tmpdir = tempdir()),
  clusterKValues = 2
)
summary <- CohortContrast::readSummary(summaryExport$outputPath)
```
