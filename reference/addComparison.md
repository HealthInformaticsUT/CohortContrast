# Add an Independent Named Comparison

Add an Independent Named Comparison

## Usage

``` r
addComparison(
  data,
  name,
  controlTable = NULL,
  cdm = NULL,
  comparatorData = NULL,
  overwrite = FALSE,
  targetIds = NULL,
  runChi2YTests = NULL,
  runLogitTests = NULL
)
```

## Arguments

- data:

  A CohortContrast result or prepared target study.

- name:

  A unique comparison name, such as \`"self"\` or \`"matched"\`.

- controlTable:

  Comparator cohort table used with \`cdm\`.

- cdm:

  CDM connection used to extract comparator records.

- comparatorData:

  Offline comparator tables: \`data_patients\`, \`data_initial\`, and
  \`data_person\`.

- overwrite:

  Replace an existing comparison with this name.

- targetIds:

  Optional explicit target-patient subset; NULL uses all target
  patients.

- runChi2YTests, runLogitTests:

  Optional test settings; NULL inherits study settings.

## Value

A copied object containing all comparisons and the new active
comparison.
