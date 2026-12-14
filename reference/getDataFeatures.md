# Read Feature Statistics from Named Comparisons

Read Feature Statistics from Named Comparisons

## Usage

``` r
getDataFeatures(
  data,
  comparison = NULL,
  format = c("long", "wide"),
  occurrence = NULL
)
```

## Arguments

- data:

  A result or aggregate summary.

- comparison:

  Comparison names; NULL selects the active comparison.

- format:

  \`"long"\` returns a comparison column; \`"wide"\` joins statistics by
  concept key.

- occurrence:

  Optional occurrence number from 1 to 10, or NA for all records. The
  aliases \`"all"\` and \`"first"\` remain supported. NULL uses the
  current mode. A vector stacks occurrence views using the OCCURRENCE
  column.

## Value

A data frame of feature statistics.
