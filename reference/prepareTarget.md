# Prepare a Target for Repeated Comparisons

Extracts one target population without statistical selection or a
comparator. Add named comparisons with \[addComparison()\]. Cohort
inputs use the same four-column format as \[CohortContrast()\].

## Usage

``` r
prepareTarget(
  cdm,
  targetTable,
  domainsIncluded = c("Drug", "Condition", "Measurement", "Observation", "Procedure",
    "Visit", "Visit detail", "Death"),
  getAllAbstractions = FALSE,
  maximumAbstractionLevel = 5,
  numCores = 1,
  studyName = NULL
)
```

## Arguments

- cdm:

  A CDMConnector reference with a writable cohort schema.

- targetTable:

  Target cohort table containing \`cohort_definition_id\`,
  \`subject_id\`, \`cohort_start_date\` and \`cohort_end_date\`.

- domainsIncluded:

  Character vector of OMOP domains to extract.

- getAllAbstractions:

  Include generated abstraction levels.

- maximumAbstractionLevel:

  Highest generated abstraction level.

- numCores:

  Number of workers for abstraction generation.

- studyName:

  Optional name recorded in the object.

## Value

A patient-level \`CohortContrastObject\` containing the complete
extracted target and no comparisons. No files are written.

## Details

All extracted concepts remain available until explicitly removed.
Preparing a target does not run tests, choose a control population or
create matches. A comparator name is a label, not a statistical design:
comparisons use the configured CHI2Y/logistic tests and do not infer
pairing from names such as \`"self"\` or \`"matched"\`.

## Examples

``` r
if (FALSE) { # \dontrun{
study <- prepareTarget(cdm, targetTable, domainsIncluded = "Drug")
study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)
getDataFeatures(study, comparison = c("self", "matched"))
} # }
```
