# Overlap Tab

## Reading the matrix

The **Overlap** tab compares the currently active concepts within the
selected **Group**: `Overall` or one cluster. Counts refer to distinct
target patients in that comparison and occurrence view, rather than
event records. Switching to a numbered occurrence therefore changes the
patients counted for each concept. The existing population definitions
are retained: patient-mode `Overall` uses target patients represented in
the retained records, and a cluster uses its assignment members. A
precomputed summary uses its saved group population. This change does
not redefine the population used for phi or diagonal prevalence.

The matrix has three parts:

- The **upper triangle** shows phi correlation, using the existing
  red-to-blue scale for negative to positive association.
- The **lower triangle** shows the overlap coefficient on a
  white-to-green scale.
- The **diagonal** prints prevalence in the selected group. Hover to see
  the patient count when that count is available and permitted for
  disclosure.

The overlap coefficient is the number of patients with both concepts
divided by the smaller concept’s patient count:

``` math
\operatorname{overlap}(A,B)=\frac{|A\cap B|}{\min(|A|,|B|)}.
```

For example, if A occurs in 10 patients and B in 50, with all 10 A
patients also having B, the coefficient is **1.00**. The numerator and
denominator are both 10. This means every patient with the less common
concept also had the other concept; it does not mean the concepts were
equally common. The Jaccard index for this example is 0.20 and remains
available in exported summary tables for existing consumers.

## Pairwise table and selection

The table lists **Correlation**, **Overlap coefficient**, **Co-occur
(n)** and **Smaller concept (n)**. Its initial order remains descending
absolute phi correlation. Sorting or filtering the table does not change
the estimates. Threshold-based cell fills have been removed from the
table; the matrix retains its metric color scales.

Click a matrix cell to outline the clicked row’s concept across both its
row and its corresponding column. A second click selects another row’s
concept. Selection follows the concept’s domain, abstraction level and
occurrence identity when the order changes, rather than following its
display label or row number. The outline clears when that concept leaves
the view or the comparison changes. Hover remains available while the
outline is visible.

## Export coverage

The clustering `conceptLimit` controls model fitting. The separate
`overlapConceptLimit` controls how many clinical rows enter pairwise
overlap precomputation. A row is identified by concept ID, domain,
abstraction level and occurrence; shared IDs in different clinical
scopes count separately. Changing overlap coverage does not change
cluster assignments or the population used for phi.

The default settings preserve the previous export behavior. Choose
coverage with:

- `overlapConceptLimit = 500` (the default) caps pairwise computation at
  500 rows, with main rows first. Use a larger positive whole-number
  limit, or `Inf` for no cap.
- `overlapOccurrences = NULL` (the default) keeps automatic
  occurrence-row selection.
- `overlapOccurrences = integer(0)` explicitly requests main rows only.
- `overlapOccurrences = c(1, 2, 3)` requests every available or saved
  row for those ranks, together with all retained main rows. Other
  ordinal ranks do not enter pairwise computation in the all-occurrences
  view.

For example, regenerate summaries from an existing patient-level result
into a new folder, with unlimited pairwise coverage for main rows and
ranks 1 to 3:

``` r

precomputeSummary(
  filteredStudy,
  outputPath = "NEW_summary",
  minCellCount = 5,
  overlapConceptLimit = Inf,
  overlapOccurrences = 1:3
)
```

This uses retained patient records; no database extraction is needed. It
cannot recover records discarded before the patient study was saved.
Pairwise work and output grow quadratically with the number of included
rows, so unlimited coverage can take substantially more time and memory.
The clustering `conceptLimit` remains independent.

An explicit occurrence selection is a coverage request, not permission
to silently trim it. If all main rows plus the requested available
ordinal rows exceed a finite `overlapConceptLimit`, the export fails
with guidance to increase the limit, use `Inf`, or request fewer ranks.
Existing output is preserved on this failure. The default automatic
selection can still produce bounded coverage, which the Viewer
identifies.

In a globally selected numbered-occurrence view, pairwise overlap
contains only that selected rank. It does not mix in other requested
ranks: a rank-5 view continues to compare rank-5 rows even when
`overlapOccurrences = 1:3`. The settings carry through every named
comparison and saved occurrence sidecar.

Diagonal records are retained for every row, including rows outside the
pairwise selection. Coverage metadata distinguishes a requested subset
from budget truncation. An intentionally excluded ordinal rank is not a
privacy suppression; unchanged support and disclosure rules still apply
to every computed count and statistic.

A concept outside an older export’s clustering input can have no saved
overlap records even when its support is well above `minCellCount`. This
is missing precomputation, not privacy suppression. The Viewer labels it
**Not computed in saved summary**. Re-export from the patient-level
study to recover missing records, choosing the overlap limit and ranks
needed. Increasing the limit changes coverage, not privacy: joint counts
are never inferred from marginals or Jaccard, and rounded-up counts
never establish actual support.

## Missing and suppressed values

A known zero shared count with a positive smaller-concept count gives an
overlap coefficient of **0.00**. A zero denominator, missing count or
withheld statistic is **NA**, rather than zero.

New precomputed summaries record the coefficient and permitted actual
counts, while retaining the existing Jaccard fields. For older
summaries, the viewer can derive the coefficient only when the required
counts are available and known to be exact under the recorded
suppression policy. A legacy count at a configured rounding floor cannot
establish actual support. The viewer does not reconstruct withheld
counts from Jaccard, union counts or prevalence. Re-export from the
patient-level result when the saved summary lacks the required permitted
counts.

Compare `Overall` with individual clusters to inspect treatment or
diagnosis bundles. Overlap describes co-occurrence in the retained study
data; it does not establish causation or automatically justify merging
concepts.
