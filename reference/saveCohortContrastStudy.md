# Save a CohortContrast Study

Saves a patient-level result, including its configuration, feature
statistics, selected features and concept-mapping history. The input
object is unchanged. Integer64 columns are saved as decimal strings to
preserve exact identifiers.

## Usage

``` r
saveCohortContrastStudy(data, path, overwrite = FALSE)
```

## Arguments

- data:

  A `CohortContrastObject`, such as a result returned by
  [`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md),
  [`loadCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/loadCohortContrastStudy.md)
  or
  [`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md).

- path:

  Full path to the study folder to create, not its parent directory.

- overwrite:

  Whether to replace an existing study folder. Defaults to `FALSE`.
  Replacement removes previous files, including stale clustering caches.

## Value

Invisibly returns the normalized full path to the saved study folder.

## Details

Files are written to a private staging folder before replacing the
destination. A failed write leaves an existing study folder intact. This
saves patient-level data; use
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
to produce an aggregate export. Named-comparison studies also save the
shared target, every comparison and the concept decision log in a
versioned folder. The root files expose the active comparison for
compatibility with single-comparison readers.

## Examples

``` r
if (FALSE) { # \dontrun{
saveCohortContrastStudy(result, "results/original")
mapped <- applyConceptMapping(result, mapping)
saveCohortContrastStudy(mapped, "results/mapped")
} # }
```
