# Demographics Tab

## Introduction

The **Demographics** tab summarizes cohort composition and concept-level
demographic shifts.

The next example derives a few cohort-level summary values from the
bundled `lc500` patient data. These are the same kinds of inputs shown
in the KPI cards and demographic overview panels.

``` r

if (requireNamespace("nanoparquet", quietly = TRUE)) {
  studyDir <- system.file("example", "st", package = "CohortContrast")
  study <- CohortContrast::loadCohortContrastStudy("lc500", pathToResults = studyDir)

  # Keep the target population separate from comparator patients.
  targetIds <- unique(study$data_initial$SUBJECT_ID[
    study$data_initial$COHORT_DEFINITION_ID == "target"
  ])
  targetPeople <- study$data_person[
    study$data_person$PERSON_ID %in% targetIds, , drop = FALSE
  ]
  targetPeople <- targetPeople[!duplicated(targetPeople$PERSON_ID), , drop = FALSE]
  knownSex <- targetPeople$GENDER_CONCEPT_ID %in% c(8507, 8532)
  data.frame(
    n_patients = length(targetIds),
    median_birth_year = stats::median(targetPeople$YEAR_OF_BIRTH, na.rm = TRUE),
    male_proportion = if (any(knownSex)) {
      mean(targetPeople$GENDER_CONCEPT_ID[knownSex] == 8507)
    } else NA_real_
  )
}
#>   n_patients median_birth_year male_proportion
#> 1        500              1953           0.562
```

The full Demographics tab expands this with cluster-specific summaries
and concept-level age and sex shifts.

![Demographics
overview](../reference/figures/a08_demographics_overview.png)

Demographics overview

## Components

- **KPI cards**: cohort-level snapshot (patient count, age, sex
  proportions).
- **Age distribution chart**: cohort age profile with autoscaled axis
  range.
- **Cluster Demographics table**: per-cluster patient count and age/sex
  metrics.
- **Demographics by Concept**:
  - age-delta ranking table,
  - sex-skew ranking table,
  - filters for minimum patients and data source.
- **Ordinal Progression**: concept-specific age and sex patterns across
  ordinal events.

![Demographics tables](../reference/figures/a08_demographics_tables.png)

Demographics tables

## Controls

- **Minimum patients**: excludes low-support concepts from rankings. Its
  range follows the selected study or cluster in both modes. The
  automatic minimum is 5% of that population, rounded up; a manual
  choice is retained per study and temporarily clamped when a smaller
  population is selected. Summary mode uses released counts and retains
  the export’s disclosure restrictions.
- **Data source**: switches between overall and cluster-specific
  demographic summaries.
- **Ordinal concept selector**: chooses the concept for ordinal
  progression charts. Progression compares all available retained
  occurrences even when the sidebar is set to occurrence 1 or another
  numbered view. Age and sex progression lines do not display confidence
  intervals.

![Ordinal progression
panel](../reference/figures/a08_demographics_ordinal.png)

Ordinal progression panel

## Patient vs Summary mode behavior

- **Patient mode**: metrics are computed from patient-level event data.
- **Summary mode**: metrics are read from precomputed summary artifacts.

Both modes use the same tab layout. A summary can show only the ranks
and statistics exported into it; it cannot recover withheld or
uncomputed values. Regenerate summaries from the retained patient study
when additional coverage is needed. See [Patient vs Summary
mode](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.md).

## Interpretation

- Large age deltas highlight concepts concentrated in younger/older
  subgroups.
- Male/female skew can reveal cohort heterogeneity by intervention or
  diagnosis context.
- Ordinal progression helps distinguish early vs late events in
  longitudinal patterns.
