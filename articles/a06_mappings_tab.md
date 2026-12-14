# Mappings Tab

## Introduction

The **Mappings** tab merges retained patient concepts through R and
records their history. Choose at least two concepts from the same domain
and abstraction level. A successful merge updates an unsaved working
study in memory. It does not write a study folder or a persistent draft.

The draft contains the shared target, every named comparator and all
available occurrence views. R merges the original retained event lists,
recalculates statistics and selected features, and keeps cohort
membership, index dates and existing removal evidence. A merge made
while viewing a second occurrence can therefore create newly supported
second or later occurrences from the combined original event lists. It
is not limited to the currently displayed projection.

Patient editing requires an available R backend from the same
CohortContrast installation. Start the Viewer with
[`runCohortContrastViewer()`](https://healthinformaticsut.github.io/CohortContrast/reference/runCohortContrastViewer.md)
from that R package. Summary mode remains read-only because aggregates
cannot recover patient overlap. If the R backend is unavailable, the
Viewer explains how to use the R workflow below; it does not fall back
to the old Python merge calculation or install packages automatically.

The example below creates a small hierarchy-based mapping table from the
bundled `lc500` study. These are the kinds of candidate merges that can
later be reviewed in the Mappings tab.

``` r

if (requireNamespace("nanoparquet", quietly = TRUE)) {
  studyDir <- system.file("example", "st", package = "CohortContrast")
  study <- CohortContrast::loadCohortContrastStudy("lc500", pathToResults = studyDir)

  maxMinDataFrame <- data.frame(
    descendant_concept_id = c(4008211, 4176729, 2107967, 2107968, 2108158, 32280, 32815),
    maximum_minimal_separation = c(0, 1, 0, 1, 1, 0, 1)
  )

  mappingTable <- CohortContrast::generateMappingTable(
    abstractionLevel = 0,
    data = study,
    maxMinDataFrame = maxMinDataFrame
  )
  utils::head(mappingTable, 4)
}
#> --------------------------------- 
#> Generating mapping table list ... 
#> --------------------------------- 
#> Timestamp:  2026-12-14 13:46:10 
#> 
#> ---------------------------------------------- 
#> Generating mapping for abstraction level 1 ... 
#> ---------------------------------------------- 
#> Timestamp:  2026-12-14 13:46:10
#>   CONCEPT_ID                                           CONCEPT_NAME
#> 1    4176729 Treatment planning for external beam radiation therapy
#> 2    2107968                                      Lobectomy of lung
#> 3    2108158                                  Partial pneumonectomy
#> 4      32815                                      Death Certificate
#>   NEW_CONCEPT_ID NEW_CONCEPT_NAME ABSTRACTION_LEVEL      TYPE
#> 1        4008211     Radiotherapy                 0 hierarchy
#> 2        2107967        Lobectomy                 0 hierarchy
#> 3        2107967        Lobectomy                 0 hierarchy
#> 4          32280            Death                 0 hierarchy
```

Each row links a more specific concept to a broader replacement concept,
together with the mapping type and abstraction level used to generate
the suggestion.

Suggestion previews are unavailable when a candidate ID spans multiple
domains or abstraction levels. Use the scoped R workflow below for these
candidates. Selected executable suggestions follow the same R validation
and in-memory transaction as a manual merge; an invalid batch leaves the
current draft intact.

## Review and merge manual candidates

The candidate table lists concept ID, domain, abstraction level and
occurrence. Use its filters and **Map** checkboxes to select at least
two concepts from the same domain and level. Selecting checkboxes alone
does not change records.

Click **Merge Selected Concepts**, review the destination ID and name,
then click **Apply Merge**. A destination cannot move records into
another domain or level. R validates the selected source keys against
the current draft. Invalid or conflicting requests leave that draft
unchanged.

Merge and save requests immediately show **Merging concepts… Please
wait.** or **Saving study copy… Please wait.** Editing, save and
conflicting suggestion controls are disabled while the request is
pending. Leaving and returning to the tab does not clear its status.
When the request succeeds or fails, the status updates and controls
reflect the actions available for the current study. Review any reported
error before retrying.

Merging reads the affected concept records, including any existing
destination, and calculates their combined occurrences through R.
Unchanged concept results are reused; global test corrections and
selection are refreshed where needed. Every comparator and occurrence
view remains available. Counts, tests, occurrence definitions and
disclosure rules are unchanged. Merge does not save, reload a saved copy
or independently calculate every view a second time. Extensive
round-trip recalculation remains in release tests. An explicit Save
verifies prepared values against the written tables and checks that the
complete study inventory is present before publishing the new folder.
Longer jobs show their current stage, elapsed time, time in that stage
and a heartbeat. Where available, the status also shows comparison or
occurrence-view counts. These are counts within the current stage, not
an estimated percentage of the entire job. Progress remains available
when returning to another tab or occurrence of the same study.
**Cancel** requests termination of that owned native job; editing
remains disabled until cleanup finishes. Cancellation and failure retain
the original study and the previous successful draft.

Viewer merge and study-copy jobs have a default R-process deadline of
**3600 seconds**. Set `CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS` in the
process environment before launching the Viewer: use positive finite
seconds, or `none` for no deadline. For example, in a fresh R session:

``` r

Sys.setenv(CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS = "7200")
library(CohortContrast)
runCohortContrastViewer(dataDir = "/path/to/results")
```

The private Python bridge retains its 300-second default for direct
callers. If an operation times out, its message includes a **diagnostic
ID** and, when available, the last aggregate stage to locate the
corresponding server log. Errors stay visible when returning to another
tab, comparison or occurrence of the same study. A timeout does not
publish a partial result. Review the error before retrying, or use the R
workflow below.

The Viewer shares original, saved views through a bounded disk cache,
with a default limit of 8 GiB. Set `CONTRAST_VIEWER_CACHE_SIZE_BYTES`
before launching it to choose another positive whole number of bytes.
For example,
`Sys.setenv(CONTRAST_VIEWER_CACHE_SIZE_BYTES = "4294967296")` selects 4
GiB. Smaller limits can require a large view to load again when
switching back to it. Entries are evicted individually, so a newly
written view can remain available to the next callback. Data-cache
eviction leaves the separate draft registry and original studies intact.
Unsaved records, working statistics and background callback results
remain in process-shared RAM and are not written to this cache.

Within each process, the data cache and its foreground mirror jointly
retain one decoded view by default. Set
`CONTRAST_VIEWER_PROCESS_CACHE_VIEWS` to a positive whole view count to
retain more. Active operations keep their input data; inactive views can
be loaded again from the disk cache. All patients remain included in
each analysis.

R callers can also observe save progress without changing the saved
data:

``` r

saveWithProgress <- function(study, path) {
  previous <- getOption("CohortContrast.progress")
  on.exit(options(CohortContrast.progress = previous), add = TRUE)
  options(CohortContrast.progress = function(stage, completed = NULL,
                                           total = NULL, unit = NULL) {
    detail <- if (is.null(total)) "" else sprintf(" %d/%d %s", completed, total, unit)
    message(stage, detail)
  })
  saveCohortContrastStudy(study, path)
}
saveWithProgress(study, "new_complete_copy")
```

The updated draft is used when switching comparison, All, first or a
later occurrence. Each comparison keeps its own target subset,
denominators, tests and selection settings; the shared target is
represented once. Existing patient cluster assignments and labels are
retained, and cluster summaries are refreshed for the mapped records.
Within that working study, only **Recluster** fits a new model. Opening
an original or newly saved patient study can perform an initial fit;
that is separate from applying a merge. A comparison or occurrence
without previous assignments asks for Recluster rather than borrowing
another view’s clusters. The previous silhouette describes the original
fit and is not presented as a score for a newly fitted model. Further
merges extend the same in-memory session history.

## Save the complete draft

Enter a **new folder name**, such as `mapped_study`, in the save path
field and click **Save Study State Copy**. A relative name is resolved
in the study parent folder, alongside the original study. An absolute
path can choose another location. The destination must not already
exist. Saving into the original study, one of its descendants, or a
private draft/cache folder is refused.

The saved copy contains every comparison and available occurrence view,
mapping history and existing removal log. It can be reloaded
independently. The source study remains unchanged, and another browser
session does not inherit your private edits.

Saving occurs only after clicking **Save Study State Copy**. Merely
applying a merge, changing tabs, switching comparisons or choosing
another occurrence does not save the working study. Save before closing
or restarting the Viewer. Unsaved edits are discarded when the Viewer
process stops; they cannot be recovered from its disk cache. An active
browser keeps its session alive, but unsaved drafts may be cleaned after
three hours of inactivity. Regenerate aggregate summaries from the saved
patient copy when they should use the new grouping. This is a separate,
explicit
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
job; merging or opening the Viewer does not generate a new summary study
automatically.

## Hierarchy Suggestions

Use hierarchy-based candidate merges:

- Set `Minimum hierarchy depth`.
- Optionally keep `Allow only minors` enabled.
- Click **Update Hierarchy Suggestions**.
- Review and select valid suggestions, then apply them through the
  R-backed draft workflow.

![Hierarchy
suggestions](../reference/figures/a02_mappings_suggestions.png)

Hierarchy suggestions

## Correlation Suggestions

Use correlation-based candidate merges:

- Set `Minimum correlation`.
- Set `Max median days in between`.
- Optionally allow `heritage drift`.
- Click **Update Correlation Suggestions**.
- Review and select valid suggestions, then apply them through the
  R-backed draft workflow.

![Correlation
suggestions](../reference/figures/a06_mappings_correlation.png)

Correlation suggestions

## Mapping History

The history table records applied mappings, including source concept
IDs/names, mapped concept IDs/names, mapping type, and heritage. Use it
as an audit trail for post-processing decisions.

## Apply a mapping in R after a run

Use
[`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md)
when you already have a CohortContrast result and want to group concepts
without rerunning the database extraction. Supply one row per source
concept. Sources with the same destination ID are merged.

``` r

result <- CohortContrast::loadCohortContrastStudy(
  "lc500", pathToResults = system.file("example", "st", package = "CohortContrast")
)
mapping <- data.frame(
  CONCEPT_ID = c(4008211, 4176729),
  NEW_CONCEPT_ID = c(-1001, -1001),
  NEW_CONCEPT_NAME = "Radiotherapy and planning"
)

mapped <- CohortContrast::applyConceptMapping(result, mapping)
mapped$data_features
mapped$complementaryMappingTable

# Configure Python first; installPythonDeps() is needed once per environment.
CohortContrast::configurePython()
CohortContrast::createViewerCompositePlot(mapped, outputPath = tempfile(fileext = ".html"))
savedPath <- CohortContrast::saveCohortContrastStudy(
  mapped, tempfile("lc500_mapped_", tmpdir = tempdir())
)
```

The source IDs above are radiotherapy and treatment planning in the
bundled `lc500` study. Use source IDs present in your own result. For a
custom group, choose an unused numeric ID, such as a negative ID. You
can also use an existing destination ID. Its records will join the
merge. Column names are case-insensitive. `ABSTRACTION_LEVEL` is
optional and defaults to `-1`, the imported concept level.

The original object is unchanged. Unlisted concepts stay in the result.
Patient counts are recalculated from the merged records, so a patient
with both source concepts counts once. All recorded occurrences remain
available, including repeated times. Feature timing summaries use
target-cohort records only. The destination keeps its existing domain. A
new destination takes the source domain with the most recorded
occurrences.

The function refreshes test results and selected features using the
saved settings. Bonferroni thresholds refer to the concepts now present
at each affected abstraction level. These are statistics for the mapped
result. They do not reproduce the original discovery screen or undo
earlier concept selection. When a logistic Wald estimate cannot be
calculated because a table cell is zero, its p-value is `NA` and its
flag is false.

Mappings can be applied again to the returned object. Earlier source IDs
and names remain linked to the final destination in
`complementaryMappingTable`. Chains are resolved within each abstraction
level. Conflicting targets, cycles and names that would conflate
different concept IDs cause an error.

This operation needs patient records. Aggregate summaries cannot recover
the patient overlap required for a merge. It cannot split a previous
merge or restore concepts discarded earlier. No files are overwritten.
Regenerate saved summary exports when they should use the new grouping.
In the Viewer, retained patient assignments remain fixed until you
choose **Recluster** within the working study.
