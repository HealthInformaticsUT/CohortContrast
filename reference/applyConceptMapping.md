# Apply a Concept Mapping to an Existing Result

Merge or rename concepts in a CohortContrast result without querying the
database again. The input object is unchanged. Concepts not listed in
the mapping table are retained.

## Usage

``` r
applyConceptMapping(data, mappingTable)
```

## Arguments

- data:

  A CohortContrastObject, including `data_patients`, `data_initial` and
  `data_features`. Aggregate summary folders do not contain enough
  information to calculate patient overlap after merging concepts.

- mappingTable:

  Data frame with `CONCEPT_ID`, `NEW_CONCEPT_ID` and `NEW_CONCEPT_NAME`.
  Column names are case-insensitive. Optional `ABSTRACTION_LEVEL`
  defaults to -1 and `TYPE` defaults to `"custom"`. Optional `HERITAGE`
  scopes a mapping to that source domain and preserves the same
  destination domain, keeping shared visit-occurrence and visit-detail
  concept IDs independent. Original concept names are taken from the
  result. A valid empty mapping table returns an unchanged copy.

## Value

A new CohortContrastObject with mapped patient records, recalculated
feature statistics, refreshed selected features and an updated
`complementaryMappingTable`.

## Details

Each source concept must have one destination per abstraction level and,
for scoped mappings, domain. Several sources can share a destination.
Existing records for a destination are included in the merge. Chains are
followed to their final destination. Conflicting mappings and cycles
cause an error. Unused source IDs produce a warning, or an error when
none of the mappings applies.

Patient presence is counted once per concept and cohort. Recorded
occurrences are concatenated, retaining repeated times, and feature
timing contains only target-cohort records. A merged concept uses the
existing destination's domain when available, otherwise the source
domain with the most recorded occurrences. This legacy domain-selection
rule applies to mappings without `HERITAGE`. Scoped mappings merge only
within their specified heritage. Ambiguous changes between unscoped and
scoped history are rejected atomically; use explicit heritage-scoped
mappings or a pre-mapping study.

Counts, prevalence and tests are recalculated for the affected
abstraction levels. The existing test settings are used. When settings
are absent, a test is enabled if its result columns are present. The
Bonferroni denominator is the number of concepts currently present at
that level after mapping. These statistics describe the mapped result,
not a rerun of the original discovery screen. Logistic Wald tests with a
zero contingency-table cell are left `NA`. Selected features are
refreshed using the saved selection settings.

Only concepts still represented in the result can be mapped. This
operation cannot split a previous merge or recover discarded concepts.
Save the returned object and regenerate any plots or summary exports
that should use the new grouping. No files are written automatically.

For a study with named comparisons, the same mapping is applied to the
shared target and every comparator. Each comparison's statistics and
selection are recalculated independently. The operation returns a new
study only after all comparisons succeed. Recorded removals and their
original audit evidence are retained; removed records cannot be restored
by mapping.

## Examples

``` r
if (FALSE) { # \dontrun{
mapping <- data.frame(
  CONCEPT_ID = c(255848, 257315),
  NEW_CONCEPT_ID = c(-1001, -1001),
  NEW_CONCEPT_NAME = c("Pneumonia-related diagnosis", "Pneumonia-related diagnosis")
)
mapped <- applyConceptMapping(result, mapping)
mapped$data_features
mapped$complementaryMappingTable
createViewerCompositePlot(mapped, outputPath = "mapped.html")
} # }
```
