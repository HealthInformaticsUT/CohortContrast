# Trajectories Tab

## Introduction

The **Trajectories** tab compares concept ordering patterns across
clusters using median occurrence timing and prevalence.

The example below queries the first retained occurrence for each patient
and concept in the bundled `lc500` study, then shows the median timing
for common target concepts. It uses the 1.1.0 interface; see
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md)
for version and installation guidance.

``` r

if (requireNamespace("nanoparquet", quietly = TRUE)) {
  studyDir <- system.file("example", "st", package = "CohortContrast")
  study <- CohortContrast::loadCohortContrastStudy("lc500", pathToResults = studyDir)

  firstFeatures <- CohortContrast::getDataFeatures(study, occurrence = 1)
  finiteMedian <- function(x) {
    values <- as.numeric(unlist(x, use.names = FALSE))
    values <- values[is.finite(values)]
    if (length(values)) stats::median(values) else NA_real_
  }
  firstFeatures$median_first_day <- vapply(
    firstFeatures$TIME_TO_EVENT,
    finiteMedian,
    numeric(1)
  )
  utils::head(
    firstFeatures[
      order(firstFeatures$TARGET_SUBJECT_PREVALENCE, decreasing = TRUE),
      c("CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL", "CONCEPT_NAME",
        "OCCURRENCE", "median_first_day")
    ],
    5
  )
}
#>    CONCEPT_ID             HERITAGE ABSTRACTION_LEVEL               CONCEPT_NAME
#> 1      443388 condition_occurrence                -1    Malignant tumor of lung
#> 7     4032404 procedure_occurrence                -1               Bronchoscopy
#> 11    4167262 procedure_occurrence                -1      Needle biopsy of lung
#> 16       9202         visit_detail                -1           Outpatient Visit
#> 4     4182985          measurement                -1 Diffusion capacity of lung
#>    OCCURRENCE median_first_day
#> 1           1                5
#> 7           1               10
#> 11          1               10
#> 16          1               16
#> 4           1               19
```

This is a target-wide preview of the timing information used for cluster
comparisons. It keeps domain and abstraction level separate when IDs are
shared. First means the earliest finite timing retained in the extracted
study window, including negative days; it does not establish a patient’s
first-ever event.

![Trajectories tab](../reference/figures/a04_trajectories.png)

Trajectories tab

## Controls

- **Row ordering**:
  - `Overall order`: ranked by overall timing.
  - `Top movers`: emphasizes concepts whose ordering shifts most across
    clusters.
  - `Most stable`: emphasizes concepts with minimal ordering drift.
- **Cluster Prevalence (%)** (sidebar): when a specific cluster is
  selected, filters concepts by minimum within-cluster prevalence.

## Interpretation

- Concepts that move strongly between clusters can indicate
  cluster-defining care pathways.
- Concepts with stable ordering are useful anchors for comparing
  trajectories across cohorts/studies.
- Use this tab together with **Dashboard**: keep only clinically
  relevant concepts active, then inspect temporal ordering stability.

Rows retain their complete concept, domain, abstraction-level and
occurrence identity. Shared concept IDs are shown separately with
readable scope labels; a numbered occurrence uses its own recorded
timing and prevalence. The **Cluster view (Dashboard / Trajectories)**
control above the tabs persists when switching tabs. Existing ordering
and overall-summary methods are unchanged.
