# Overlap Tab

## Reading the matrix

The **Overlap** tab shows which selected concepts occur in the same
patients. Choose **Overall** or one cluster in **Group**. Counts refer
to distinct target patients in the current comparison and occurrence
view, rather than event rows.

![Overlap matrix in CohortContrast
1.1.0](../reference/figures/a05_overlap_matrix.png)

Overlap matrix in CohortContrast 1.1.0

- **Upper triangle**: phi correlation, from negative (red) to positive
  (blue).
- **Lower triangle**: overlap coefficient, from white to green.
- **Diagonal**: concept prevalence in the selected group. Hover for the
  patient count when available.

The overlap coefficient answers: *what fraction of the smaller concept’s
patients also had the other concept?*

``` math
\operatorname{overlap}(A,B)=\frac{|A\cap B|}{\min(|A|,|B|)}.
```

For example, A occurs in 10 patients and B in 50. If all 10 patients
with A also have B, overlap is **1.00**. That does not mean A and B are
equally common. A known shared count of zero gives **0.00** when the
denominator is positive; a missing, withheld or zero denominator gives
**NA**.

Patient-mode Overall uses target patients represented in the retained
records; cluster views use their assignment members. Summary mode uses
the saved group population. Keep this population in mind when reading
phi and prevalence.

## Pairwise table and selection

The table lists correlation, overlap coefficient, shared patient count
and the smaller concept’s patient count. It initially sorts by absolute
phi correlation. Sorting or filtering changes the display, not the
estimates.

![Pairwise overlap table in CohortContrast
1.1.0](../reference/figures/a05_overlap_table.png)

Pairwise overlap table in CohortContrast 1.1.0

Click a matrix cell to outline its row concept across the matrix. The
selection follows that concept when the order changes, and clears if it
leaves the view or the comparison changes. Hover remains available.

## Export coverage

In patient mode, overlaps are calculated from the retained patient
records. Summary mode can show only pairs calculated during export. To
include more concepts or numbered occurrences, regenerate the summary
from the patient study:

``` r

precomputeSummary(
  study,
  outputPath = "results/my_study_summary",
  minCellCount = 5,
  overlapConceptLimit = Inf,
  overlapOccurrences = 1:3
)
```

The two overlap options are separate from the clustering `conceptLimit`:

| Option | Meaning |
|----|----|
| `overlapConceptLimit = 500` | Default maximum number of rows for overlap calculations. Use a larger positive integer or `Inf` for no cap. |
| `overlapOccurrences = NULL` | Default automatic choice of occurrence rows. |
| `overlapOccurrences = integer(0)` | Include main rows only. |
| `overlapOccurrences = 1:3` | Include all retained main rows and available rows for occurrences 1, 2 and 3. |

Rows with the same concept ID but different domains, levels or
occurrences count separately. If an explicit request exceeds a finite
limit, export stops and preserves the existing output. Increase the
limit or request fewer ranks. More rows mean substantially more pairwise
work and memory.

A saved numbered-occurrence view compares only that rank. For example,
its rank-5 view stays rank 5 even when the All view requests ranks 1 to
3. These settings apply to every named comparison.

## Missing and suppressed values

**Not computed in saved summary** means the export lacks that pair. It
is not a privacy-suppression label. Re-exporting with broader coverage
can provide it; a summary cannot reconstruct the missing patient overlap
from prevalence alone.

Other values may be withheld under the export’s disclosure settings.
Increasing the overlap limit changes coverage, not privacy. The Viewer
does not infer withheld counts from Jaccard, unions or rounded counts.
Older summaries may need re-exporting to supply the overlap coefficient
and permitted exact counts.

Overlap describes co-occurrence in the retained study data. It does not
establish causation or automatically justify merging concepts. See
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
for the full export options and disclosure rules.
