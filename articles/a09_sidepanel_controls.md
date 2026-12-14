# Sidepanel Filters and Controls

## Introduction

This vignette documents the **left sidepanel controls** in the Viewer
and how they interact.

One important sidepanel dependency is the detected data mode. The
bundled `lc500s` example is in summary mode and includes precomputed
clustering results:

``` r

summaryStudyPath <- system.file("example", "st", "lc500s", package = "CohortContrast")

# Summary studies expose the available cluster counts up front.
CohortContrast::checkDataMode(summaryStudyPath)[c("mode", "has_clustering", "clusterKValues")]
#> $mode
#> [1] "summary"
#> 
#> $has_clustering
#> [1] TRUE
#> 
#> $clusterKValues
#> [1] 2 3 4 5
```

This is why controls such as cluster count selection and summary-mode
filtering can be enabled immediately when the study is loaded.

![Sidepanel controls](../reference/figures/a09_sidepanel_controls.png)

Sidepanel controls

## Important model: staged vs applied

Most sidepanel inputs are **staged** until you click **Apply Filters**.

- Selecting a study, comparison or occurrence is different: it loads
  that analysis view immediately. Wait for its current table and plot
  before continuing with filter or table edits.
- Moving sliders, changing heritage checkboxes, changing cluster count,
  or editing Top N does not immediately recalculate active concepts.
- **Apply Filters** is the commit action for filter state.
- **Apply Table Selection** commits exact manual `Show` checks in the
  Dashboard table. **Apply Filters to Selection** instead intersects
  those checks with the sidebar criteria.
- **Select all filtered rows** and **Deselect all filtered rows** edit
  every grid-filter match, including other pages, preserving nonmatching
  checks. Apply the edits to update the composite.

## Action buttons

### Apply Filters

Recomputes concept visibility from sidepanel criteria:

- Heritage Types
- Target Prevalence range
- Prevalence Difference Ratio range
- Ordinal-row visibility rule

Then plot-level filtering is applied (cluster prevalence / Top N by SD)
when rendering the dashboard.

### Apply Table Selection

Persists the exact manual table `Show` values without reapplying sidebar
criteria, Top N or cluster-prevalence limits. Ordinal subrows are
plotted with their selected parent; selecting a parent does not
automatically select its subrows.

### Apply Filters to Selection

Intersects checked rows with sidebar criteria in the current occurrence
view. It can remove checked rows but cannot add an unchecked row. For
two selected concepts where one fails a raised threshold, **Apply Table
Selection** keeps both and **Apply Filters to Selection** keeps only the
passing one.

### Recluster

Runs live reclustering only in **Patient** mode.

- Opening an original or newly saved patient view can fit its initial
  model. **Recluster** is the explicit action for fitting another
  patient model; **Apply Filters** and manual table selection do not fit
  one.
- In **Summary** mode this button is disabled.
- Summary clustering changes are applied when **Apply Filters** is
  pressed with the selected cluster count.

Applying a patient merge retains existing assignments and refreshes
their concept summaries. A comparison or occurrence in that working
study without previous assignments asks for **Recluster** instead of
fitting automatically. Merge and Save show live progress and support
cancellation; they are separate from the initial data/table/model
preparation when opening a saved study. See the [Mappings
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md)
for the unsaved RAM workflow and error recovery.

## Sidepanel controls

### Comparison and Occurrences

These selectors switch the whole analysis together, including the table,
plots and exports. Comparisons keep their own target subsets,
denominators and test settings. **Occurrences** selects All retained
records or a numbered occurrence from 1 to 10 when available. It refers
to timings retained in the extracted study, not first-ever clinical
history. The ordinal-row checkbox below is a display control within All,
rather than another occurrence-analysis selector.

### Heritage Types

Domain-family include/exclude control.

- If a heritage is unchecked, its concepts are excluded.
- If all are unchecked, the app falls back to treating this as “all
  heritages selected”.

### Target Prevalence (%)

Range filter on target cohort prevalence.

- Keeps concepts with `TARGET_SUBJECT_PREVALENCE_PCT` inside the
  selected range.

### Prevalence Difference Ratio

Range filter on contrast effect size.

- Keeps concepts with `PREVALENCE_DIFFERENCE_RATIO_DISPLAY` inside the
  selected range.

### Show ordinal data rows for active main concepts

Toggles whether ordinal rows are shown.

- ON: ordinal rows can be shown, but only for main concepts that are
  active.
- OFF: all ordinal rows are hidden.

### Cluster Prevalence (%)

Minimum prevalence threshold within the currently selected cluster view.

- Active only when Dashboard view is a specific cluster (`C1`, `C2`, …).
- Inactive when view is `All`.

### Top N Concepts by SD (across clusters)

Keeps only the top N **main concepts** with highest prevalence SD across
clusters.

- `0` disables this filter.
- Applied **last** in filtering order.
- Ordinal rows are removed when this filter is active.
- Scores use complete, unrounded prevalence vectors for the selected
  clusters. Rows with unavailable scores are omitted; true zero-SD rows
  can fill remaining places. Domain, abstraction level and selected
  occurrence distinguish rows with a shared concept ID.

### Divergence Cluster Scope

Optional cluster subset used by Top N by SD ranking.

- Empty = all clusters.
- Select at least two clusters for scoped divergence ranking.
- Fewer than two valid selected clusters falls back to all available
  clusters. Click **Apply Filters** to apply a changed scope or Top N
  value.

### Clusters

Selects cluster count (`Auto`, `2`, `3`, `4`, `5`).

- Changing this input alone does not run clustering.
- Requires **Recluster** (patient mode) or **Apply Filters** (summary
  mode).

### Clustering scope

Controls whether clustering uses:

- `All concepts`
- `Active concepts only`

Only relevant in patient mode; visually disabled in summary mode.

The **Cluster view** selector above the tabs chooses All or one existing
cluster for Dashboard and Trajectories. It changes the displayed group
immediately; it does not change the cluster count or refit the model.

## Override and precedence rules

1.  **Apply Filters** overrides manual table visibility edits by
    recomputing `_show` from filter criteria.
2.  **Apply Table Selection** can be used after filtering to apply
    additional manual curation.
3.  **Cluster count change alone does nothing** until a clustering
    commit action occurs.
4.  **Top N by SD** is applied after other filters for **Apply Filters**
    and **Apply Filters to Selection**; manual **Apply Table Selection**
    retains the exact checks.
5.  **Cluster Prevalence (%)** applies only for a specific selected
    cluster view when applying criteria.

## Mode-specific behavior

### Patient mode

- `Recluster` is enabled.
- An initial saved-study load can fit a model. Later patient-model
  changes require **Recluster**.
- Merges preserve known assignments and refresh their summaries; they do
  not save or refit automatically.
- Clustering scope (`All concepts` vs `Active concepts only`) is active.

### Summary mode

- `Recluster` is disabled.
- Precomputed clustering artifacts are used.
- Selected cluster count is applied on **Apply Filters**.

Summary files are prepared explicitly with
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
in R. Selecting a summary view reads those aggregates; it does not
repeat patient-level precomputation. Patient startup, in-memory merging,
explicit Save and summary generation are separate operations with
different costs. The [mode
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.md)
gives a scoped initial-load example.

## Recommended operating sequence

1.  Set sidepanel criteria.
2.  Click **Apply Filters**.
3.  Optionally edit Dashboard `Show` values manually.
4.  Click **Apply Table Selection**.
5.  If needed, change clustering settings and commit appropriately by
    mode.
