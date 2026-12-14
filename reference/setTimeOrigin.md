# Set a Fixed Study Time Origin

Set a Fixed Study Time Origin

## Usage

``` r
setTimeOrigin(data, offsetDays = 90)
```

## Arguments

- data:

  A patient-level CohortContrast result or prepared target study.

- offsetDays:

  One finite whole number of days from the original cohort start to the
  new time origin. Positive values move day zero later; negative values
  move it earlier. The same offset applies to every target and
  comparator.

## Value

A copied study with timing relative to the requested origin.

## Details

This is an absolute setting relative to each patient's original cohort
start, not an additional shift. For example, \`offsetDays = 90\` changes
a recorded time of 100 to 10. Calling it again with 90 leaves the study
unchanged; zero restores the original coordinates. The origin date is
\`COHORT_START_DATE + offsetDays\`.

Original cohort dates, extraction windows, patients, event counts,
statistical tests, and occurrence ranks are retained. The function does
not retrieve events outside the extracted window. Age remains defined at
the original cohort start. New CDM comparators are aligned
automatically. Offline comparator tables are assumed to use the original
cohort start unless they declare \`timeOriginDays\` at their top level
or in \`config\`; stored canonical control tables retain this tag.

Existing aggregate summaries must be regenerated from patient-level data
after changing the origin. Bins relative to day zero, such as weekly
burden, can change.

## Examples

``` r
if (FALSE) { # \dontrun{
shifted <- setTimeOrigin(study, offsetDays = 90)
original <- setTimeOrigin(shifted, offsetDays = 0)
} # }
```
