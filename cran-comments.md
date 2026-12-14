## Update

This is the 1.1.0 update to CRAN version 1.0.0. It adds named comparisons,
logged concept removal, study-wide mapping, aggregate comparison views and
reversible all/numbered-occurrence analyses (1 to 10). Clinical keys retain
concept, domain and abstraction level. Hierarchy mapping uses frozen parent
prevalences and blocks failed intermediate steps. A shared fixed time origin
is retained across patient studies and summary exports.

Viewer merges preserve comparison and occurrence views and known cluster
assignments. Unsaved edits remain in memory; saving requires an explicit user
action. Startup and merge optimizations retain the full patient data and
analysis results. Pair-timing statistics always require at least five actual
patients. The license declaration is unchanged from the published package.

## Release status

Prepared for GitHub publication and maintainer review. No CRAN submission has
been made. Final CRAN-style, Windows and current R-devel checks remain pending.

## Current validation

The RC22 source archive passed local macOS arm64, R 4.5.2 checks:

- `R CMD check --no-manual --no-build-vignettes --ignore-vignettes`:
  0 errors, 0 warnings, 0 notes.
- All 16 vignettes were built separately.
- R regression tests: 3,317 assertions passed; eight opt-in database files
  skipped. Database integration was not rerun for RC22.
- Python regression tests: 521 passed; one optional supplied-reference test
  skipped; no failures or errors.
- Actual browser checks covered initial loading, comparison and occurrence
  switching, in-memory merging and preserved assignments.
  Full before/after feature tables and clustering results were unchanged on
  the 5,000-patient load-test fixture.

Subsequent documentation changes rebuilt all 82 website pages, including all
16 articles and 60 function topics, with no broken local references. Analytical
R expressions, NAMESPACE and all 63 production Python modules remained
unchanged. The final source also raises the omopgenerics minimum to 1.3.2;
the checked local environment used omopgenerics 1.3.7.

An earlier RC10 `--as-cran` run passed with 0 errors, 0 warnings and 2 notes.
Those historical results are not final CRAN validation for this source.
The notes concerned an unpublished article URL and an outdated local HTML
validator. Recheck incoming URLs after Pages publication and repeat final
CRAN/platform checks before submission.

## Optional features

The R analysis, comparison, mapping and persistence interfaces do not require
Python. Viewer and aggregate-precomputation features use an explicitly
configured Python environment. PNG rendering additionally needs Chrome or
Chromium. Examples and tests do not install Python dependencies or open a
browser. Database integrations use optional bundled test data in an explicitly
enabled test run.
