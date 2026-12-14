# Function for discovering ngrams from the extracted data from CohortContrast function

Function for discovering ngrams from the extracted data from
CohortContrast function

## Usage

``` r
nGramDiscovery(data, collapse_size = 0)
```

## Arguments

- data:

  CohortContrastObject returned by CohortContrast or GUI snapshot

- collapse_size:

  integer for days to use for collapse same concept ids

## Value

A data frame of enriched n-grams, or NULL if no significant n-grams are
found. The returned table contains one row per detected n-gram with
cluster assignment, concept identifiers and names, observed and expected
counts, over-representation statistics, person counts, timing summaries,
and p-values used to flag significant patterns.

## Examples

``` r
# \donttest{
if (requireNamespace("nanoparquet", quietly = TRUE) &&
    requireNamespace("Matrix", quietly = TRUE) &&
    requireNamespace("vegan", quietly = TRUE) &&
    requireNamespace("cluster", quietly = TRUE)) {
  studyDir <- system.file("example", "st", package = "CohortContrast")
  study <- loadCohortContrastStudy("lc500", pathToResults = studyDir)
  ngrams <- nGramDiscovery(study)
  head(ngrams)
}
# }
```
