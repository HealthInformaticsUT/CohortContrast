# Graphical User Interface

## Introduction

This guide describes the Viewer in CohortContrast 1.1.0 or later. Check
`packageVersion("CohortContrast")`; see
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html#installation)
for released and candidate installation options.

After saving a patient study with
[`saveCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveCohortContrastStudy.md)
or `createOutputFiles = TRUE`, or exporting aggregates with
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md),
launch the Viewer on the directory containing the study folders:

``` r

exampleDataDir <- system.file("example", "st", package = "CohortContrast", mustWork = TRUE)

CohortContrast::runCohortContrastViewer(
  dataDir = exampleDataDir,
  openBrowser = FALSE
)
```

Open the printed local URL when ready. Python is required; configure and
check the environment as described in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md).
Use
[`stopCohortContrastViewer()`](https://healthinformaticsut.github.io/CohortContrast/reference/stopCohortContrastViewer.md)
to stop the background process.

The bundled example studies include both patient-level and summary-mode
outputs:

``` r

patientStudyPath <- system.file("example", "st", "lc500", package = "CohortContrast")
summaryStudyPath <- system.file("example", "st", "lc500s", package = "CohortContrast")

# Check which mode the Viewer would detect for each bundled study.
data.frame(
  study = c("lc500", "lc500s"),
  mode = c(
    CohortContrast::checkDataMode(patientStudyPath)$mode,
    CohortContrast::checkDataMode(summaryStudyPath)$mode
  )
)
#>    study    mode
#> 1  lc500 patient
#> 2 lc500s summary
```

This mirrors the mode badge shown in the Viewer after a study is
selected.

## Select a study and mode

Use the **Studies** panel to pick a study. The badge next to the title
confirms whether the data is loaded in **Patient Level Data** mode or
**Summary Mode**.

For a named study, **Comparison** selects its saved comparator analysis.
The global **Occurrences** selector chooses All or an available numbered
view from 1 through 10. These choices select the populations, statistics
and timing view together. See [iterative
comparisons](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.md)
for the R workflow and the meaning of retained occurrences.

![Studies panel and data mode
badge](../reference/figures/a02_study_selection.png)

Studies panel and data mode badge

The concept table keeps domain and abstraction level separate, including
when they share a concept ID. Use the **Heritage Type** and **Level**
columns to distinguish and filter these rows in patient and summary
modes.

## Main workflow in the UI

Recommended order:

1.  Select study and confirm data mode.
2.  Set filters in the sidebar and click **Apply Filters**.
3.  Review the composite chart and table in **Dashboard**.
4.  Optionally refine visibility using the table **Show** column and
    click **Apply Table Selection**.
5.  Inspect **Trajectories**, **Overlap**, and **Demographics**.
6.  Use **Mappings** to merge patient concepts in a private draft,
    review history, then save a new study copy.

## Tabs

- **Dashboard**: central composite view with enrichment/prevalence,
  time-to-event, age, sex, and cluster prevalence columns.
- **Trajectories**: concept ordering shifts across clusters.
- **Overlap**: concept co-occurrence matrix and pairwise relationship
  table.
- **Demographics**: cohort, cluster, and concept-level age/sex
  summaries.
- **Mappings**: patient-level merges through R, private drafts and
  mapping history; summaries remain read-only.
- **Help**: in-app methods and control reference.

See also:

- [Dashboard Composite
  Plot](https://healthinformaticsut.github.io/CohortContrast/articles/a03_dashboard_composite.html)
- [Trajectories
  Tab](https://healthinformaticsut.github.io/CohortContrast/articles/a04_trajectories_tab.html)
- [Overlap
  Tab](https://healthinformaticsut.github.io/CohortContrast/articles/a05_overlap_tab.html)
- [Mappings
  Tab](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.html)
- [Patient vs Summary
  Mode](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.html)
- [Demographics
  Tab](https://healthinformaticsut.github.io/CohortContrast/articles/a08_demographics_tab.html)
- [Sidepanel Filters and
  Controls](https://healthinformaticsut.github.io/CohortContrast/articles/a09_sidepanel_controls.html)
- [Air-gapped Server
  Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a10_air_gapped_server_setup.html)

## Mappings overview

In patient mode, the **Mappings** tab includes:

- **Manual candidates**: select concepts in the same domain and level,
  review the merge form, then apply it to a private study draft.
- **Hierarchy Suggestions**: tune parameters and click **Update
  Hierarchy Suggestions** to review candidates.
- **Correlation Suggestions**: tune parameters and click **Update
  Correlation Suggestions** to review candidates.
- **Mapping History**: audited list of applied mappings.

The R backend applies patient-level merges to retained canonical records
and refreshes all comparators and occurrence views. Working edits stay
in the Viewer process’s memory; a merge does not automatically write a
study copy. The original study is unchanged. Existing cluster
assignments are preserved while their concept summaries are refreshed;
mapping does not fit new clusters.

**Save Study State Copy** explicitly writes a complete new folder and
can take longer than an in-memory merge. A relative folder name is
resolved alongside the original study. Save before stopping or
restarting the Viewer. Unsaved inactive drafts may be removed after
three hours; an active browser keeps its session alive. Summary mode and
unavailable R backends remain read-only. See
[Mappings](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md)
for operation feedback, mapping history and saving. You can also use
[`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md)
and
[`saveCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveCohortContrastStudy.md)
directly in R.
