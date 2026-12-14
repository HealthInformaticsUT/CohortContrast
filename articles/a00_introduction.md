# Setup

## Introduction

CohortContrast compares clinical concepts between a target cohort and a
control cohort in an OMOP CDM database. This page sets up the connection
and defines the patients and time windows to compare. Continue with
[Execution](https://healthinformaticsut.github.io/CohortContrast/articles/a01_execution.md)
to run the analysis and open the results.

## Installation

The workflow below requires CohortContrast 1.1.0 or later. Install the
current GitHub version:

``` r

# install.packages("devtools")
devtools::install_github("HealthInformaticsUT/CohortContrast")
```

The released CRAN version is available with
`install.packages("CohortContrast")`. Check
`packageVersion("CohortContrast")` before following this guide; a 1.0.0
installation does not include the named-comparison workflow.

## Load packages

This example uses PostgreSQL. If needed, install its driver first with
`install.packages("RPostgres")`.

``` r

library(CohortContrast)
library(CDMConnector)
library(DBI)
library(RPostgres)
```

## Initiating database connection

Set your database credentials and schema names in `.Renviron`.
`OHDSI_CDM` is the schema containing the CDM tables, `OHDSI_RESULTS`
contains an existing cohort table, and `OHDSI_WRITE` is a schema where
you can create temporary tables.

``` r

cdmSchema <- Sys.getenv("OHDSI_CDM")
cdmResultsSchema <- Sys.getenv("OHDSI_RESULTS")
writeSchema <- Sys.getenv("OHDSI_WRITE")

db <- DBI::dbConnect(
  RPostgres::Postgres(),
  dbname = Sys.getenv("DB_NAME"),
  host = Sys.getenv("DB_HOST"),
  user = Sys.getenv("DB_USERNAME"),
  password = Sys.getenv("DB_PASSWORD"),
  port = as.integer(Sys.getenv("DB_PORT", "5432"))
)

cdm <- CDMConnector::cdmFromCon(
  con = db,
  cdmSchema = cdmSchema,
  writeSchema = c(schema = writeSchema, prefix = "cc_")
)
```

## Building a target cohort

The target table identifies the patients and periods you want to study.
It requires four columns:

| Column | Meaning |
|----|----|
| `cohort_definition_id` | The cohort identifier, such as `208`. |
| `subject_id` | A patient identifier present in the CDM’s `person` table. |
| `cohort_start_date` | Start of the patient’s study window. |
| `cohort_end_date` | End of that window. |

### 1. Target cohort from OHDSI OMOP database.

Suppose your cohort has been generated in ATLAS as cohort `208`, and its
patient records are in the results schema’s `cohort` table:

``` r

targetTable <- cohortFromCohortTable(
  cdm = cdm,
  db = db,
  tableName = "cohort",
  schemaName = cdmResultsSchema,
  cohortId = 208
)
head(targetTable)
```

Use your own cohort ID if it differs. The following alternatives create
the same kind of target table; choose one source.

### 2. Target cohort from JSON description file.

Use an ATLAS cohort-definition folder. For example, the package includes
a lung cancer definition:

``` r

jsonDir <- system.file("example/example_json/lung", package = "CohortContrast")
targetTable <- cohortFromJSON(pathToJSON = jsonDir, cdm = cdm)
```

### 3. Target cohort from a CSV file.

The CSV needs the four columns listed above:

``` r

targetTable <- cohortFromCSV(pathToCsv = "cohort.csv", cohortId = 208)
```

### 4. Target cohort from a table

You can also supply a data frame. These three patient IDs are
illustrative; replace them with real CDM patients and the dates relevant
to your study.

``` r

cohort <- data.frame(
  cohort_definition_id = rep(208L, 3),
  subject_id = c(1001L, 1002L, 1003L),
  cohort_start_date = as.Date(c("2020-01-01", "2020-02-01", "2020-03-01")),
  cohort_end_date = as.Date(c("2020-12-31", "2021-01-31", "2021-02-28"))
)
targetTable <- cohortFromDataTable(data = cohort, cohortId = 208)
```

## Building a control cohort

A control table defines the patients and periods used for comparison. It
has the same four columns as the target table. You can import your own
control cohort with the same helpers, or generate one of the following.

### 1. Control cohort based on matches

Request three age- and sex-matched controls for each target patient:

``` r

matchedTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)
```

### 2. Control cohort based on inverse controls

Use the target patients’ observed periods outside their target windows:

``` r

selfTable <- createControlCohortInverse(cdm, targetTable)
```

[Execution](https://healthinformaticsut.github.io/CohortContrast/articles/a01_execution.md)
adds these as two named comparisons of the same target cohort.

## Other considerations

For manually defined cohorts, check for overlapping intervals and
periods outside the CDM’s observation periods:

``` r

targetTable <- resolveCohortTableOverlaps(cohortTable = targetTable, cdm = cdm)
```

Apply the same check to any manually defined control table. Keep the
database connection open for the analysis in
[Execution](https://healthinformaticsut.github.io/CohortContrast/articles/a01_execution.md).
When you have finished all database work, close it with
`DBI::dbDisconnect(db)`.

## Configuring Python dependencies (for GUI and summary precompute)

Study extraction, mapping, saving and reading summaries run in R. The
Viewer, summary precomputation and plot exports also need Python:

``` r

configurePython()
checkPythonDeps()
# If dependencies are missing or incompatible:
# installPythonDeps()
```

HTML export needs no browser installation. PNG export uses Kaleido with
an installed Chrome or Chromium executable.

## Air-gapped server setup

For an offline deployment, follow [Air-gapped Server
Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a10_air_gapped_server_setup.md).
