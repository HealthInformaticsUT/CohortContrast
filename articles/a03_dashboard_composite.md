# Dashboard Composite Plot

## Introduction

The **Dashboard** puts event timing, prevalence and demographics side by
side. Each row is a clinical concept. The figure below shows the 1.1.0
Viewer with the bundled `lc500` study.

![Dashboard composite plot in CohortContrast
1.1.0](../reference/figures/a03_dashboard_composite.png)

Dashboard composite plot in CohortContrast 1.1.0

## What the composite shows

- **Event timing**: the distribution of recorded event times. The circle
  marks the median; the thick line spans the interquartile range. Day
  zero is the cohort index unless you have set a different time origin.
- **Prevalence / enrichment**: a filled point for the target and an open
  point for the comparator. The number below is their prevalence ratio.
  Choosing one cluster adds a diamond for that cluster’s prevalence and
  its enrichment against the same comparator.
- **Patient clusters**: the percentage of patients with that concept in
  each cluster. Blue is below the overall target prevalence; orange is
  above it. The percentage is the cluster’s prevalence, while colour
  shows its difference from the target. For example, 30% versus a target
  prevalence of 20% is a difference of +10 percentage points.

Use the checkboxes above the figure to add **Age** and **Male %**, or
hide **Patient clusters**. Where available, the age and male-percentage
columns show 95% confidence intervals. Dotted lines mark the overall
target values.

Hover over points or cells for more precise percentages, counts and
timing. Printed percentages are rounded: 0% can represent a small
nonzero value. Unavailable values show `NA`. A grey cell can also mean
that its cluster percentage is available but the overall reference
needed for colour is not. Missing ordinal values are not copied from the
parent concept.

A `[merged]` label identifies a concept with at least two recorded
mapped source concepts. Hover to inspect those sources.

## How to use it

1.  Choose **Comparison** and **Occurrences** in the sidebar. Occurrence
    1 means the earliest retained event per patient and concept within
    the extracted study window, rather than first-ever history.
2.  Set sidebar criteria and click **Apply Filters**.
3.  Choose **All** or one cluster using **Cluster view (Dashboard /
    Trajectories)**.
4.  Refine the table’s **Show** checkboxes, then click **Apply Table
    Selection**.
5.  Choose the optional plot columns and download the displayed figure
    as PNG.

Table text filters narrow the table, but do not change Show checks by
themselves. **Select all filtered rows** and **Deselect all filtered
rows** update every matching row, including other pages. Apply the
selection to update the plot.

The three apply actions have different purposes:

| Action | Result |
|----|----|
| **Apply Filters** | Select all concepts that meet the sidebar criteria. |
| **Apply Table Selection** | Plot exactly the checked rows, without reapplying sidebar filters or Top N. |
| **Apply Filters to Selection** | Keep only checked rows that also meet the sidebar criteria. |

For example, if you check two concepts and one fails a raised threshold,
**Apply Table Selection** keeps both; **Apply Filters to Selection**
keeps only the passing one. The count beneath the plot reports the
concept rows actually shown.

### Show successive occurrences

In the All-occurrences view, enable **Show ordinal data rows for active
main concepts** to place `1st`, `2nd`, and later rows below each parent
concept. Rows stay with their own concept, domain and abstraction level.
This display option differs from selecting a numbered occurrence for the
whole analysis.

See the [ordinal-row
example](https://healthinformaticsut.github.io/CohortContrast/reference/figures/a03_dashboard_composite_ordinal.png)
and [single-cluster
example](https://healthinformaticsut.github.io/CohortContrast/reference/figures/a03_dashboard_composite_cluster1.png).

### Find concepts that differ between clusters

**Top N Concepts by SD** keeps the N main concepts with the greatest
variation in prevalence across the selected cluster scope. Set N and
click **Apply Filters**; set zero to turn it off. Ordinal subrows are
excluded while Top N is active.

Ranking uses unrounded values, so similar printed percentages may still
have a small difference. Zero-SD concepts fill remaining places if fewer
than N concepts vary. Missing scores are omitted. At least two clusters
with known estimates are needed; a scope with fewer than two falls back
to all available clusters. Other sidebar filters still restrict the
eligible concepts.

## Time origin

Read times relative to the axis’s day-zero label. If diagnosis is day
zero, an event the day before is day -1. If your study begins 90 days
before diagnosis, that same event is day 89. An older study without a
recorded origin needs its extraction settings to establish what day zero
means.

Use
[`setTimeOrigin()`](https://healthinformaticsut.github.io/CohortContrast/reference/setTimeOrigin.md)
to apply a fixed offset to a patient study, and regenerate its summaries
afterward.

## Interpretation guidance

A high enrichment ratio is easier to assess alongside target prevalence
and patient support. Cluster columns help distinguish a pattern common
to the whole target from one concentrated in a subgroup. Compare
occurrence views when repeated documentation may affect the timing
pattern.

R exports use the same plotting options through
[`createViewerCompositePlot()`](https://healthinformaticsut.github.io/CohortContrast/reference/createViewerCompositePlot.md).
`occurrence = 1` selects a complete first-occurrence analysis. By
contrast, `timing = "first"` changes only the timing display of an All
view and hides its ordinal rows and all-occurrence cluster timing
overlays; it does not rerun tests. Older summaries need re-exporting if
the required view is absent.
