# Graphical User Interface

## Introduction

Open the Viewer from R, then choose a study in the **Studies** panel.
This example opens the bundled patient and summary studies:

``` r

exampleDataDir <- system.file("example", "st", package = "CohortContrast", mustWork = TRUE)

CohortContrast::runCohortContrastViewer(
  dataDir = exampleDataDir,
  openBrowser = FALSE
)
```

Open the local URL printed in R. To use your own results, set `dataDir`
to the folder containing your study folders. See
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md)
if the Python environment is not ready. Call
[`CohortContrast::stopCohortContrastViewer()`](https://healthinformaticsut.github.io/CohortContrast/reference/stopCohortContrastViewer.md)
when finished.

## Select a study and mode

Choose `lc500` to try patient data or `lc500s` to try aggregate
summaries. The **Mode** column and badge show which type you opened.
Patient studies support concept merges; summary studies are read-only.

For studies with named analyses, use **Comparison** to choose a
comparator. **Occurrences** selects All retained records or an available
occurrence from 1 to 10. The table, plots and exports follow these
choices together. You view one comparison and occurrence selection at a
time.

![Studies panel and data mode
badge](../reference/figures/a02_study_selection.png)

Studies panel and data mode badge

Use **Heritage Type** and **Level** to distinguish concepts that share
an ID but belong to different domains or abstraction levels. The [mode
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.md)
explains patient and summary data; [iterative
comparisons](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.md)
explains the R workflow.

## Main workflow in the UI

1.  Select a study, comparison and occurrence view, then wait for the
    table and plot.
2.  Set sidebar criteria and click **Apply Filters**.
3.  Review the chart and concept table in **Dashboard**.
4.  To choose rows manually, edit **Show** and click **Apply Table
    Selection**. **Apply Filters to Selection** instead keeps only
    checked rows that pass the sidebar criteria.
5.  Explore **Trajectories**, **Overlap** and **Demographics**.
6.  In patient mode, use **Mappings** if you want to combine concepts.
    Choose **Save Study State Copy** to keep those changes in a new
    study folder.

## Tabs

- [**Dashboard**](https://healthinformaticsut.github.io/CohortContrast/articles/a03_dashboard_composite.md):
  timing, prevalence, enrichment and cluster comparisons, with optional
  demographic columns.
- [**Trajectories**](https://healthinformaticsut.github.io/CohortContrast/articles/a04_trajectories_tab.md):
  compare concept ordering across clusters.
- [**Overlap**](https://healthinformaticsut.github.io/CohortContrast/articles/a05_overlap_tab.md):
  explore which concepts occur together.
- [**Demographics**](https://healthinformaticsut.github.io/CohortContrast/articles/a08_demographics_tab.md):
  inspect age and sex summaries for the cohort, clusters and concepts.
- [**Mappings**](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md):
  merge patient concepts and review mapping history.
- **Help**: explanations of controls and methods inside the Viewer.

See [Sidepanel Filters and
Controls](https://healthinformaticsut.github.io/CohortContrast/articles/a09_sidepanel_controls.md)
for filter behavior, or [Air-gapped Server
Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a10_air_gapped_server_setup.md)
for a server installation.

## Mappings overview

Select at least two concepts from the same domain and level, click
**Merge Selected Concepts**, review the destination ID and name, then
choose **Apply Merge**. Hierarchy and correlation suggestions offer
other candidates to review. Patient merging requires the matching R
backend; summary studies remain read-only.

A merge updates all named comparisons and available occurrence views. It
keeps existing patient cluster assignments and refreshes their concept
summaries. It does not refit clusters or save a study folder. Opening a
saved patient view can fit its initial model; fitting again uses
**Recluster**. If an edited view has no previous assignments, it asks
you to use **Recluster**.

Choose **Save Study State Copy** and a new folder name to keep the
edited study, including its comparisons, occurrence views and history.
The original study is unchanged. Save before stopping or restarting the
Viewer: unsaved edits are not kept when it stops. See
[Mappings](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md)
for progress messages, cancellation and saving.
