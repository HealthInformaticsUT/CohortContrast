# Dashboard Composite Plot

## Introduction

The **Dashboard** is the primary analysis surface in CohortContrast. It
places event timing, prevalence, enrichment and patient-cluster
summaries alongside the selected concepts.

The example below shows the kind of concept-level summary that feeds the
Dashboard table. Here we sort the bundled `lc500` study by target
prevalence to inspect the most common concepts.

``` r

if (requireNamespace("nanoparquet", quietly = TRUE)) {
  studyDir <- system.file("example", "st", package = "CohortContrast")
  study <- CohortContrast::loadCohortContrastStudy("lc500", pathToResults = studyDir)

  # Order concepts by target prevalence to mimic a common Dashboard review step.
  dashboardPreview <- study$data_features[
    order(study$data_features$TARGET_SUBJECT_PREVALENCE, decreasing = TRUE),
    c("CONCEPT_ID", "CONCEPT_NAME", "HERITAGE", "TARGET_SUBJECT_PREVALENCE")
  ]

  utils::head(dashboardPreview, 5)
}
#>    CONCEPT_ID               CONCEPT_NAME             HERITAGE
#> 1      443388    Malignant tumor of lung condition_occurrence
#> 7     4032404               Bronchoscopy procedure_occurrence
#> 11    4167262      Needle biopsy of lung procedure_occurrence
#> 16       9202           Outpatient Visit         visit_detail
#> 4     4182985 Diffusion capacity of lung          measurement
#>    TARGET_SUBJECT_PREVALENCE
#> 1                      0.966
#> 7                      0.924
#> 11                     0.910
#> 16                     0.910
#> 4                      0.742
```

The composite combines these summaries in one interactive view. The
figure below illustrates the layout with synthetic data.

![Dashboard composite
plot](../reference/figures/a03_dashboard_composite.png)

Dashboard composite plot

## What the composite shows

Each row represents a concept.

- **Event timing** shows the distribution of recorded occurrences. The
  circle marks the median and the thick line spans the interquartile
  range. The sidebar’s **Occurrences** selector chooses the analysis for
  the whole study: all retained records or one numbered occurrence per
  patient. Occurrence 1 uses the earliest retained event for that
  concept within the extracted window. Ordinal rows appear only in the
  all-occurrences view and use each patient’s corresponding distinct
  occurrence.
- **Prevalence / enrichment** uses a filled point for target-cohort
  prevalence and an open point for comparison-cohort prevalence. The
  number below the points is the prevalence ratio. Selecting one cluster
  adds a diamond for that cluster’s prevalence; its hover reports
  enrichment against the same comparator population. Both values use the
  exact domain, abstraction level and occurrence. A measured zero is
  zero, a positive numerator over zero gives infinity, and missing
  values or zero over zero are unavailable. Small positive ratios retain
  enough precision to avoid displaying a false zero.
- **Patient clusters** show concept prevalence within each cluster. Blue
  means below overall target-cohort prevalence and orange means above
  it. The printed value is absolute prevalence; the color represents the
  difference from overall target prevalence. Hover shows both values and
  their signed percentage-point difference: 30% versus 20% is +10
  percentage points. Median occurrence count and median timing appear
  when available, with hover-only detail in narrow cells. The cluster
  labels and sizes appear below this colour key.

Percentages are rounded to whole numbers for readability. A displayed 0%
can therefore represent a small nonzero prevalence. Hover text retains
more precision, and the underlying values are unchanged.

The checkboxes above the figure add **Age** and **Male %**, or hide
**Patient clusters**. Where available, error bars in these columns show
95% confidence intervals. The age axis includes the full intervals.
Dotted reference lines mark the corresponding target-cohort mean age or
male proportion. These summaries also remain available in the
Demographics tab. Programmatic exports use the same options through
`showAge`, `showMale` and `showClusterBreakdown`.

A `[merged]` row label identifies two or more distinct recorded mapped
source concept IDs within that domain and abstraction level. Hover
retains the source mapping details. One-to-one mappings and repeated
records for a single source do not receive the marker.

An `NA` cluster cell means the cluster prevalence is unavailable. It is
left uncoloured. This differs from a measured zero, shown as 0%. A later
occurrence never inherits its parent concept’s prevalence, frequency or
timing when its own summary is missing. Timing follows the selected
occurrence and recorded time origin. Frequency is the median number of
distinct finite retained event times among concept-positive patients
with known timing, excluding non-holders. A selected numbered occurrence
contributes one per holder. New summaries export median occurrence count
only with at least five actual contributing patients (or a stricter
configured minimum); older summaries without this detail display `NA`.

A released cluster percentage can have an unavailable overall target
reference, for example when summary disclosure rules withhold comparison
statistics. That cell has a neutral grey background and a hover note
explaining the unavailable reference. Its supported cluster percentage
remains visible, but its difference from the overall target is
unavailable. Each occurrence uses its own reference; an ordinal row does
not borrow the main row’s prevalence to obtain a colour.

The PNG download keeps the displayed timing view, columns, concept
selection, ordering and labels. In
[`createViewerCompositePlot()`](https://healthinformaticsut.github.io/CohortContrast/reference/createViewerCompositePlot.md),
use `timing = "first"` for first-occurrence timing or the default
`timing = "all"`. Older summary archives lack first-occurrence
summaries. The viewer explains this rather than displaying
all-occurrence timing under the first-occurrence label. Recreate the
summary to make both views available.

## How to use it

1.  Click **Apply Filters** to apply sidebar criteria globally and
    inspect which concepts remain active.
2.  Use **Cluster view (Dashboard / Trajectories)** above the tabs
    (`All`, `Cluster 1`, `Cluster 2`, …) to compare within-cluster
    behavior. This control persists across tab changes; a new study,
    comparison or occurrence resets the cluster context.
3.  Use table filters and the **Show** column for manual
    inclusion/exclusion. **Select all filtered rows** and **Deselect all
    filtered rows** change checks for every matching row, including
    other pages, preserving nonmatching checks.
4.  Click **Apply Table Selection** to commit exactly the checked rows
    without reapplying sidebar criteria, Top N or cluster-prevalence
    limits. Alternatively, **Apply Filters to Selection** intersects
    checked rows with the sidebar criteria; it cannot add an unchecked
    row.
5.  Choose **Occurrences** in the sidebar and optional columns above the
    plot. Enable ordinal rows in the all-occurrences view to compare
    successive records.
6.  Download the displayed figure as PNG.

Checkbox edits alone do not update the composite until applied; grid
text filters alone do not change Show checks. For two checked rows where
one fails a raised sidebar threshold, **Apply Table Selection** keeps
both; **Apply Filters to Selection** keeps only the passing row. **Apply
Filters** can add other qualifying rows globally. The count beneath the
composite reports actual **plotted concept rows**, including displayed
ordinal rows, and is zero for an empty plot.

The heading, controls and legend use their natural height. The plot
resizes when the Dashboard returns or the sidebar changes width, and
shrinks when fewer rows are plotted. These changes do not alter PNG
dimensions or the enabled-column width policy.

Ordinal rows appear immediately below their parent concept in numeric
order (`1st`, `2nd`, …, `10th`), even when several concepts share the
same median event time. Each family keeps its own domain and abstraction
level. Repeated ordinal labels refer to separate rows, with timing and
the other plot columns aligned to that family’s values. Ordinal subrows
are displayed with their selected parent; selecting a parent does not
automatically check its subrows.

**Top N Concepts by SD** ranks the standard deviation of prevalence
across clusters, rather than event timing. Set N and click **Apply
Filters**. Each domain/abstraction/occurrence row is ranked separately,
using only its matching stored cluster prevalences. The plot and table
keep at most N main rows; ordinal subrows are excluded while this filter
is active.

Ranking uses unrounded values, so identical whole percentages can
conceal a small genuine difference. Positive scores rank first; zero-SD
rows can fill remaining places when fewer than N rows vary. Unknown
scores are omitted, requiring known finite estimates in every cluster of
the chosen scope and at least two clusters. Identical duplicate rows do
not add weight; conflicting estimates are unavailable. If fewer than two
valid clusters are selected for the divergence scope, all available
clusters are used. Missing clustering data produces an explicit
unavailable state instead of leaving the filter unapplied.

Changing N or the cluster scope reranks all eligible rows, including
rows hidden by the previous Top N selection. Setting N to zero restores
the pre-ranking selection while retaining manual checkbox changes. Other
sidebar filters still restrict which rows are eligible.

## Time origin

Read the time axis relative to its labelled day 0. For example, an event
one day before diagnosis is day -1 if diagnosis is day 0, but day 89 if
day 0 is the start of a 90-day pre-diagnosis window. Use the plot’s
`Day 0 = ...` label when present. An older study without a recorded
origin requires its extraction settings; this guide cannot establish the
origin.

## Interpretation guidance

- High prevalence difference ratio with solid target prevalence often
  indicates robust cohort contrast.
- Cluster-specific prevalence columns help distinguish global signals
  from cluster-local signals.
- Compare all-occurrence and first-occurrence timing when repeated
  documentation may affect the apparent timing of a concept.
- Add age and male-proportion columns when demographic differences
  matter to interpretation.
