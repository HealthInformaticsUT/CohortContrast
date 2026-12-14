# Select an Occurrence Analysis Across a Study

Select an Occurrence Analysis Across a Study

## Usage

``` r
setOccurrenceMode(data, mode = "all")
```

## Arguments

- data:

  A patient-level CohortContrast result or aggregate summary.

- mode:

  NA or \`"all"\` retains all records. A whole number from 1 to 10
  selects that occurrence per patient, concept, abstraction level and
  domain, separately in target and comparator cohorts. \`"first"\`
  remains an alias for 1.

## Value

A copied study with the selected occurrence mode in every comparison.

## Details

Canonical patient evidence is retained so switching back to \`"all"\`
restores the complete retained event lists. Occurrences use sorted
unique finite relative times: repeated records at the same time do not
create another ordinal. \`OCCURRENCE\` identifies each derived feature
view: NA for all and 1 to 10 for the selected occurrence. Concept IDs
stay unchanged.

Patients without the selected occurrence contribute zero presence and
remain in the cohort denominator. Counts, prevalence, tests and selected
concepts are rebuilt for each occurrence. The original tested concept
family is retained, including zero-support concepts. Existing test
values remain valid only when the complete recounted contingency table
is unchanged.

In the first view, a recorded presence with no finite timing remains
present with unknown timing. Later occurrences require enough distinct
finite times; a stored occurrence count alone cannot establish their
ordering. This selects within the extracted study window, not first-ever
clinical history. Multiple cohort intervals are pooled in current
results; their relative times do not establish the earliest absolute
date or a separate first per episode. New summaries contain applicable
occurrence views; older summaries need re-exporting to provide
additional occurrence analyses.

## Examples

``` r
if (FALSE) { # \dontrun{
first <- setOccurrenceMode(study, "first")
getDataFeatures(first, comparison = c("self", "matched"))
second <- setOccurrenceMode(study, 2)
getDataFeatures(study, occurrence = c(NA, 1, 2, 10))
all <- setOccurrenceMode(first, "all")
} # }
```
