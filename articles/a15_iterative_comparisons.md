# Iterative Comparisons and Concept Decisions

Prepare your target once, add comparisons as you need them, and keep
their results in one study. You can then map concepts, record exclusions
and choose which occurrence to analyse.

This guide uses CohortContrast 1.1.0 or later and the `db`, `cdm` and
`cdmResultsSchema` variables from
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md).

## Prepare one target

For example, read cohort 208 from your results schema and extract its
diagnoses and drugs:

``` r

library(CohortContrast)

targetTable <- cohortFromCohortTable(
  cdm = cdm, db = db,
  tableName = "cohort", schemaName = cdmResultsSchema,
  cohortId = 208
)
study <- prepareTarget(
  cdm, targetTable,
  domainsIncluded = c("Condition", "Drug"),
  studyName = "my_study"
)
```

[`prepareTarget()`](https://healthinformaticsut.github.io/CohortContrast/reference/prepareTarget.md)
keeps the extracted concepts before choosing a comparator. It returns an
R object; saving is a separate step.

## Add ordinary comparator cohort tables

A comparator uses the same four columns as `targetTable`: cohort ID,
patient ID, start date and end date. Here we add two:

- **self**: the same patients’ observed time outside their target
  intervals.
- **matched**: other patients selected by the matching helper,
  requesting three controls per target patient.

``` r

selfTable <- createControlCohortInverse(cdm, targetTable)
matchedTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)

study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)

selfFeatures <- getDataFeatures(study, comparison = "self")
matchedFeatures <- getDataFeatures(study, comparison = "matched")
```

Each comparison has its own results. The names are labels: the CHI2Y and
logistic tests remain independent-cohort tests, rather than paired or
matched-set tests. The inverse helper uses time before and after the
target interval; it is not a one-year lookback.

The full target is used by default. To restrict one comparison’s target
population, pass its patient IDs through `targetIds` in
[`addComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/addComparison.md).

The last comparison added becomes active. Choose another active view, or
read both feature tables together:

``` r

study <- setActiveComparison(study, "self")
study$data_features
getDataFeatures(study, comparison = c("self", "matched"))
```

You can also add comparisons to an existing
[`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md)
result. Older results may retain only previously selected concepts;
adding a comparison cannot recover events that were not saved.

## Map hierarchies across saved comparisons

Apply hierarchy mapping before deciding which concepts to remove:

``` r

study <- automaticHierarchyCombineConcepts(study, abstractionLevel = -1)
```

The helper applies the same mapping to the target and every comparator,
then recalculates their results separately. Concepts in different
domains remain separate even when they share an ID.

By default, a child merges only when its current target prevalence is no
higher than the next observed parent’s **original** prevalence. For
example, if Care regimen started at 10% and Palliative care at 20%,
Palliative care stays separate even if other merges grow Care regimen to
25%.

Merges move through observed parents step by step. A failed intermediate
step stays blocked even if its parent later merges upward. These
original thresholds survive saving and reloading. For an older, already
mapped study, start from a pre-mapping backup to apply this rule to its
original concepts. See
[`automaticHierarchyCombineConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/automaticHierarchyCombineConcepts.md)
for options.

For a custom merge, supply your own concept IDs and destination:

``` r

mapping <- data.frame(
  CONCEPT_ID = c(123, 456),
  NEW_CONCEPT_ID = c(-1001, -1001),
  NEW_CONCEPT_NAME = "Combined concept",
  ABSTRACTION_LEVEL = -1,
  HERITAGE = "condition_occurrence"
)
study <- applyConceptMapping(study, mapping)
```

Replace `123` and `456` with IDs from your study. `HERITAGE` limits this
merge to one domain. The mapping applies to all comparisons, counts
overlapping patients once for prevalence, and is recorded in
`study$complementaryMappingTable`. Without `HERITAGE`, the mapping can
combine domains. See
[Mappings](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md)
for the Viewer workflow.

## Remove concepts and record why

For example, remove concepts that failed CHI2Y in the self comparison:

``` r

features <- getDataFeatures(study, comparison = "self")
decisions <- features[!is.na(features$CHI2Y) & !features$CHI2Y, ]

for (i in seq_len(nrow(decisions))) {
  row <- decisions[i, ]
  study <- removeConcepts(
    study, conceptIds = row$CONCEPT_ID,
    heritage = row$HERITAGE,
    abstractionLevel = row$ABSTRACTION_LEVEL,
    reason = "CHI2Y is FALSE in self",
    sourceComparison = "self"
  )
}
study$concept_log
```

Keep the concept ID, domain (`HERITAGE`) and abstraction level together.
This prevents a failed Visit Detail row from removing a passing Visit
Occurrence row with the same ID. Missing test results are not treated as
failed tests here.

Removal applies across the target and all comparators, including
patient, feature and selection rows. It keeps the patients in the cohort
denominator and records your reason in `concept_log`. Surviving tests
keep their original multiple-testing correction. You can also remove any
chosen concept for a non-statistical reason with
[`removeConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/removeConcepts.md).

## Select numbered occurrences without discarding records

Choose the first or a later occurrence for each patient and concept:

``` r

study <- setOccurrenceMode(study, 1)
getDataFeatures(study, comparison = "matched")

# Read several views without changing the current selection.
getDataFeatures(study, comparison = "matched", occurrence = c(NA, 1, 2))

# Return to all retained events.
study <- setOccurrenceMode(study, NA)
```

`OCCURRENCE` is `NA` for all events, or a number from 1 to 10.
Occurrences use each patient’s sorted, unique recorded times within the
extracted study window. For example, `c(-2, -2, 4, 9)` has first
occurrence `-2`, second `4`, and third `9`. This does not establish a
patient’s first-ever clinical event. Multiple cohort intervals pool
their relative times, rather than ranking absolute dates.

The selected view applies to all comparisons and updates their
statistics. Patients without that occurrence stay in the denominator.
The original records remain available when switching back; removed
concepts stay removed. Mapping combines records before counting
occurrences. Saved summaries can show only the occurrence views included
in their export.

## Set a shared time origin

If your state begins 90 days after the cohort start, move day zero
accordingly:

``` r

study <- setTimeOrigin(study, offsetDays = 90)
```

An event on original day 100 then appears on day 10 in the target and
each comparator, measured from each population’s own start date. This
changes the time labels, not the extracted window, counts or tests.
Repeating the same offset does not shift again; use `offsetDays = 0` to
restore the original origin. Save the patient study and regenerate
summaries after changing it.

## Save, summarise and select a view

Save every comparison and the decision log in one patient-study folder:

``` r

saveCohortContrastStudy(study, "results/my_study")
loaded <- loadCohortContrastStudy("my_study", pathToResults = "results")
```

Use a new folder name if it already exists, or explicitly set
`overwrite = TRUE`. To create a separate aggregate study for sharing,
configure Python as described in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html#configuring-python-dependencies-for-gui-and-summary-precompute),
then run:

``` r

exports <- precomputeSummary(
  study, outputPath = "results/my_study_summary", minCellCount = 5
)
summary <- readSummary(exports$outputPath)
getDataFeatures(summary, comparison = "matched")

runCohortContrastViewer(dataDir = "results", openBrowser = FALSE)
```

The summary contains separate views for each comparator and no patient
IDs or individual event lists. Pair timing always requires at least five
actual patients. Some metrics may be withheld under the disclosure
settings.

In the Viewer, choose the saved study, then use **Comparison** and
**Occurrences** in the sidebar. Patient-mode merges remain in memory
until **Save Study State Copy** writes a new study. Summary mode is
read-only. See the [Viewer
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a02_interface.md)
and [Patient vs Summary
Mode](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.md)
for details.
