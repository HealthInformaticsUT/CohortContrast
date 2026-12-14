# Run CohortContrast Analysis

Run CohortContrast Analysis

## Usage

``` r
CohortContrast(
  cdm,
  targetTable = NULL,
  controlTable = NULL,
  pathToResults = getwd(),
  domainsIncluded = c("Drug", "Condition", "Measurement", "Observation", "Procedure",
    "Visit", "Visit detail", "Death"),
  minEnrichmentRatio = 10,
  maxConcepts = FALSE,
  minTargetPrevalence = 0.005,
  complementaryMappingTable = NULL,
  runChi2YTests = TRUE,
  runLogitTests = TRUE,
  getAllAbstractions = FALSE,
  getSourceData = FALSE,
  maximumAbstractionLevel = 5,
  createOutputFiles = TRUE,
  studyName = NULL,
  runRemoveTemporalBias = FALSE,
  removeTemporalBiasArgs = list(),
  runAutomaticHierarchyCombineConcepts = FALSE,
  automaticHierarchyCombineConceptsArgs = list(),
  runAutomaticCorrelationCombineConcepts = FALSE,
  automaticCorrelationCombineConceptsArgs = list(),
  numCores = max(1L, ceiling(0.2 * parallel::detectCores()), na.rm = TRUE),
  overwrite = FALSE,
  prevalenceCutOff = NULL,
  topK = NULL,
  presenceFilter = NULL,
  complName = NULL
)
```

## Arguments

- cdm:

  Connection to database

- targetTable:

  Table for target cohort (tbl)

- controlTable:

  Table for control cohort (tbl)

- pathToResults:

  Path to the results folder, can be project's working directory

- domainsIncluded:

  list of CDM domains to include

- minEnrichmentRatio:

  Minimum target-to-control patient-prevalence ratio. Selection keeps
  ratios strictly greater than this value. Default is 10. For example, 2
  means more than twice as prevalent. FALSE is equivalent to 0. This
  selection cutoff is replaced when \`maxConcepts\` is supplied.

- maxConcepts:

  Positive whole number limiting concepts ranked by enrichment, or FALSE
  (default) for no limit. It caps each abstraction level before tests
  and ranks selected concepts afterwards instead of using
  \`minEnrichmentRatio\`.

- minTargetPrevalence:

  Patient-prevalence fraction used by the optional correlation-combining
  step. For example, 0.01 means 1 percent. Default is 0.005. FALSE is
  equivalent to 0. It does not filter the initial statistical screen.

- complementaryMappingTable:

  Optional data frame with \`CONCEPT_ID\`, \`NEW_CONCEPT_ID\` and
  \`NEW_CONCEPT_NAME\`; column names are case-insensitive.
  \`ABSTRACTION_LEVEL\` defaults to -1 and \`TYPE\` to \`"custom"\`.
  Uses the same validation and merging rules as
  \[applyConceptMapping()\]. Mappings apply after abstraction levels are
  generated and before the initial statistical screen; unlisted concepts
  are retained. \`NULL\` or a valid empty table means no custom mapping.

- runChi2YTests:

  Boolean for running the CHI2Y test (chi-squared test for two
  proportions with Yates continuity correction).

- runLogitTests:

  boolean for logit-tests

- getAllAbstractions:

  boolean for creating abstractions' levels for the imported data, this
  is useful when using GUI and exploring data

- getSourceData:

  boolean for fetching source data

- maximumAbstractionLevel:

  Maximum level of abstraction allowed

- createOutputFiles:

  Boolean for creating output files, the default value is TRUE

- studyName:

  Name of the output study folder inside \`pathToResults\`. Defaults to
  a timestamped name when saving.

- runRemoveTemporalBias:

  Logical; when \`TRUE\`, runs \`removeTemporalBias()\` as an optional
  post-processing step.

- removeTemporalBiasArgs:

  A list of additional arguments passed to \`removeTemporalBias()\` (for
  example \`ratio\`, \`alpha\`, \`domainsIncluded\`,
  \`removeIdentified\`). Missing arguments default to \`ratio = 1\`,
  \`alpha = 0.05\`, \`domainsIncluded = NULL\`, and \`removeIdentified =
  TRUE\`.

- runAutomaticHierarchyCombineConcepts:

  Logical; when \`TRUE\`, runs \`automaticHierarchyCombineConcepts()\`
  after temporal-bias processing.

- automaticHierarchyCombineConceptsArgs:

  A list of additional arguments passed to
  \`automaticHierarchyCombineConcepts()\` (for example
  \`abstractionLevel\`, \`minDepthAllowed\`, \`allowOnlyMinors\`).
  Missing arguments default to \`abstractionLevel = -1\`,
  \`minDepthAllowed = 0\`, and \`allowOnlyMinors = TRUE\`.

- runAutomaticCorrelationCombineConcepts:

  Logical; when \`TRUE\`, runs \`automaticCorrelationCombineConcepts()\`
  after hierarchy combining.

- automaticCorrelationCombineConceptsArgs:

  A list of additional arguments passed to
  \`automaticCorrelationCombineConcepts()\` (for example
  \`abstractionLevel\`, \`minCorrelation\`, \`maxDaysInBetween\`,
  \`heritageDriftAllowed\`). Missing arguments default to
  \`abstractionLevel = -1\`, \`minCorrelation = 0.7\`,
  \`maxDaysInBetween = 1\`, and \`heritageDriftAllowed = FALSE\`.

- numCores:

  Number of cores to allocate to parallel processing. Defaults to 20
  percent of detected cores (minimum 1).

- overwrite:

  Whether to replace an existing study folder when saving. Defaults to
  FALSE. An existing named destination is checked before analysis.

- prevalenceCutOff:

  Deprecated alias for `minEnrichmentRatio`.

- topK:

  Deprecated alias for `maxConcepts`. The legacy value zero disables the
  limit, as does `FALSE`; `maxConcepts = 0` is invalid.

- presenceFilter:

  Deprecated alias for `minTargetPrevalence`.

- complName:

  Deprecated alias for `studyName`.

## Value

A CohortContrastObject. This is a list with the main analysis tables
data_patients, data_initial, data_person, data_features, conceptsData,
complementaryMappingTable, selectedFeatureData, trajectoryDataList, and
config. Together these components contain the processed cohort-level,
person-level, feature-level, optional mapping, and configuration outputs
produced by the workflow.

## Details

Existing calls using the deprecated names remain supported and produce
one warning listing the replacement names. Supplying an old name
together with its replacement is an error, even when the values are
equal. Omitted aliases do not override the new defaults. An explicitly
supplied `complName = NULL` retains automatic study naming. The original
positional argument order is unchanged; use the new names when updating
scripts.

## Examples

``` r
# \donttest{
if (requireNamespace("CDMConnector", quietly = TRUE) &&
    requireNamespace("DBI", quietly = TRUE) &&
    requireNamespace("duckdb", quietly = TRUE) &&
    nzchar(Sys.getenv("EUNOMIA_DATA_FOLDER")) &&
    isTRUE(tryCatch(
      CDMConnector::eunomiaIsAvailable("GiBleed"),
      error = function(...) FALSE
    ))) {
  pathToJSON <- system.file(
    "example", "example_json", "diclofenac",
    package = "CohortContrast"
  )
  con <- DBI::dbConnect(
    duckdb::duckdb(),
    dbdir = CDMConnector::eunomiaDir("GiBleed")
  )
  cdm <- CDMConnector::cdmFromCon(
    con = con,
    cdmName = "eunomia",
    cdmSchema = "main",
    writeSchema = "main"
  )

  targetTable <- cohortFromJSON(pathToJSON = pathToJSON, cdm = cdm)
  controlTable <- createControlCohortInverse(cdm = cdm, targetTable = targetTable)

  result <- CohortContrast(
    cdm = cdm,
    targetTable = targetTable,
    controlTable = controlTable,
    pathToResults = tempdir(),
    minEnrichmentRatio = 1,
    maxConcepts = 3,
    minTargetPrevalence = FALSE,
    runChi2YTests = TRUE,
    runLogitTests = TRUE,
    createOutputFiles = FALSE,
    numCores = 1
  )

  head(result$data_features)
  DBI::dbDisconnect(con, shutdown = TRUE)
}
# }
```
