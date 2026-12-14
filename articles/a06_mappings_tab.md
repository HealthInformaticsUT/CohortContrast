# Mappings Tab

## Introduction

Use **Mappings** to combine concepts in a patient study. Summary studies
are read-only. Start the Viewer from the matching CohortContrast R
installation so that merging is available.

## Review and merge manual candidates

1.  Filter the candidate table and use **Map** to check at least two
    concepts from the same domain and abstraction level.
2.  Click **Merge Selected Concepts**.
3.  Review the destination ID and name. The destination must stay in the
    same domain and level.
4.  Click **Apply Merge** and wait for the updated view.

![Manual concept selection in CohortContrast
1.1.0](../reference/figures/a02_mappings_manual.png)

Manual concept selection in CohortContrast 1.1.0

The merge updates every named comparison and available occurrence view.
It combines retained records before choosing occurrences, so it can
create later occurrences that neither source concept had alone. Counts
and tests are refreshed; cohort membership and earlier removal decisions
are kept.

Existing cluster assignments stay fixed while their concept summaries
update. Use **Recluster** to fit again. An edited view without previous
assignments asks for **Recluster**. Opening a saved patient view can fit
its initial model; that is separate from merging.

Merge and Save show their current stage and elapsed time. Conflicting
controls are disabled until the operation finishes. You can leave the
tab and return to its status. **Cancel** stops the request; wait for
cleanup before retrying. Cancelled, invalid or failed operations keep
the original study and the last successful working copy. A timeout
includes a diagnostic ID to help locate the server log.

## Save the complete draft

A merge does **not** save your changes. Enter a new folder name, such as
`mapped_study`, and click **Save Study State Copy**. Relative names are
saved beside the original study; an absolute path can choose another
location. Existing folders and destinations inside the original study
are refused.

The copy includes all comparisons, available occurrence views, mapping
history and the removal log. The original stays unchanged. Other browser
sessions do not inherit your unsaved edits.

Save before leaving or restarting the Viewer. Unsaved changes are
temporary and are lost when it stops. To update aggregate results, run
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
separately on the saved patient copy.

## Hierarchy Suggestions

Set **Minimum hierarchy depth** and **Allow only minors**, then click
**Update Hierarchy Suggestions**. Review the candidates and apply
checked suggestions using the same merge workflow.

![Hierarchy
suggestions](../reference/figures/a02_mappings_suggestions.png)

Hierarchy suggestions

This R example creates hierarchy candidates for the bundled `lc500`
study:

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
#> Timestamp:  2026-12-14 14:36:54 
#> 
#> ---------------------------------------------- 
#> Generating mapping for abstraction level 1 ... 
#> ---------------------------------------------- 
#> Timestamp:  2026-12-14 14:36:54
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

## Correlation Suggestions

Set **Minimum correlation**, **Max median days in between** and the
optional **heritage drift** setting, then click **Update Correlation
Suggestions**. Review and apply valid candidates. Ambiguous IDs spanning
domains or levels may not offer a preview; use a scoped R mapping for
those cases.

![Correlation
suggestions](../reference/figures/a06_mappings_correlation.png)

Correlation suggestions

## Mapping History

Review the source and destination IDs, names, mapping type and domain
here. Further merges extend the same history; an invalid batch leaves it
unchanged.

## Apply a mapping in R after a run

Use
[`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md)
on retained patient data without extracting it again. Supply one row per
source concept; rows with the same destination merge:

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

The example IDs are radiotherapy and treatment planning in `lc500`. Use
IDs present in your study. Choose an unused numeric ID for a new group,
or an existing destination to include its records. Add `HERITAGE` and
`ABSTRACTION_LEVEL` when IDs need that scope.

The original object and unlisted concepts stay unchanged. A patient
present in both source concepts counts once for prevalence. Timings use
target records; tests and selected features are refreshed using the
saved settings. Mappings can be chained, but cannot split an earlier
merge or recover discarded records. Regenerate saved summaries when they
should use the new grouping.

### Optional long-job settings

Viewer merge and Save jobs have a default deadline of 3600 seconds.
Before launching, set `CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS` to
positive finite seconds, or `none` for no deadline:

``` r

Sys.setenv(CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS = "7200")
library(CohortContrast)
runCohortContrastViewer(dataDir = "/path/to/results")
```

R callers can also print save progress:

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
