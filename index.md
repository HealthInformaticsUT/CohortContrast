# CohortContrast

[![CRAN
status](https://www.r-pkg.org/badges/version/CohortContrast)](https://CRAN.R-project.org/package=CohortContrast)

The goal of CohortContrast is to facilitate the comparison between
cohorts in specified domains across all OMOP CDM datasets. It enables
users to analyze and visualize the contrast between target and control
cohorts effectively.

## Installation

Install the released version from CRAN:

``` r

install.packages("CohortContrast")
```

Install the published GitHub revision with:

``` r

# install.packages("devtools")
devtools::install_github("HealthInformaticsUT/CohortContrast")
```

The named-comparison workflow, occurrence selection and mapping examples
below require **CohortContrast 1.1.0 or later**. Check your installation
before using them:

``` r

packageVersion("CohortContrast")
```

During release preparation, these docs may describe an unreleased
candidate. Install its supplied source archive or local checkout to try
that candidate; CRAN and `install_github()` only provide versions
already published there, not uncommitted local changes. Restart R and
the Viewer after replacing the package.

## Start here

| Your task | Guide |
|----|----|
| Try the bundled study without a database | [Execution](https://healthinformaticsut.github.io/CohortContrast/articles/a01_execution.html) |
| Connect to an OMOP CDM and define cohorts | [Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html) |
| Compare several controls and record concept decisions | [Iterative comparisons](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.html) |
| Explore a saved patient or aggregate study | [Graphical user interface](https://healthinformaticsut.github.io/CohortContrast/articles/a02_interface.html) |
| Prepare an offline deployment | [Air-gapped server setup](https://healthinformaticsut.github.io/CohortContrast/articles/a10_air_gapped_server_setup.html) |

## Usage

Try the bundled `lc500` study without a database connection. Loading,
inspection, mapping, saving and reading summaries run in R. The
installed demonstration exercises named comparisons, occurrence views
and logged decisions with those R-only steps by default:

``` r

source(system.file("example", "release_candidate_demo.R", package = "CohortContrast"))
```

It creates a fresh temporary output folder. To also test summaries and
HTML with an existing Python environment, set `CC_DEMO_PYTHON=true` and
`CC_DEMO_PYTHON_PATH` before running it. The demo does not install
packages, create an environment or open a browser.

HTML export, summary precomputation and the Viewer need Python.
Configure an environment and check it before installing any missing
dependencies:

``` r

library(CohortContrast)
configurePython()
checkPythonDeps()
# If the check reports missing or incompatible dependencies:
# installPythonDeps()
```

PNG export also needs Chrome or Chromium installed on the machine. The
Python requirements include Plotly \>= 6.1.1 and Kaleido \>= 1.0.0;
[`installPythonDeps()`](https://healthinformaticsut.github.io/CohortContrast/reference/installPythonDeps.md)
installs these packages but does not install a browser. Kaleido uses an
existing browser in headless mode. If it cannot find the browser, set
`BROWSER_PATH` to its executable before exporting. HTML export does not
need Chrome or Chromium.

The complete example below is also installed as `example/quick_start.R`:

``` r

library(CohortContrast)
result <- loadCohortContrastStudy(
  "lc500", pathToResults = system.file("example", "st", package = "CohortContrast")
)
print(result)
head(result$data_features[c("CONCEPT_ID", "CONCEPT_NAME", "TARGET_SUBJECT_PREVALENCE")])

# Merge radiotherapy and its treatment planning; both IDs occur in lc500.
mapping <- data.frame(
  CONCEPT_ID = c(4008211, 4176729),
  NEW_CONCEPT_ID = c(-1001, -1001),
  NEW_CONCEPT_NAME = "Radiotherapy and planning"
)
mapped <- applyConceptMapping(result, mapping)
print(mapped)

outputDir <- tempfile("cohortcontrast_quick_start_", tmpdir = tempdir())
dir.create(outputDir)
configurePython() # Select the configured environment in each new R session.
createViewerCompositePlot(
  mapped, outputPath = file.path(outputDir, "mapped.html"), timing = "first"
)
studyPath <- saveCohortContrastStudy(mapped, file.path(outputDir, "lc500_mapped"))
summaryExport <- precomputeSummary(
  studyPath = mapped,
  outputPath = file.path(outputDir, "lc500_mapped_summary"),
  clusterKValues = 2, conceptLimit = 15, minCellCount = 5
)
summary <- readSummary(summaryExport$outputPath)
print(summary)
head(summary$tables$concept_summaries[c("CONCEPT_ID", "CONCEPT_NAME", "patient_count")])
outputDir
```

Each run creates a fresh temporary output folder. The HTML file is
self-contained and does not open a browser. Copy outputs elsewhere to
keep them after the R session.
[`saveCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveCohortContrastStudy.md)
takes the complete study-folder path and returns that path invisibly; an
existing folder requires `overwrite = TRUE`.
[`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
accepts either the result object or a saved study folder. When passing
an object, supply `outputPath` explicitly.

Mapping merges patient records, recalculates feature statistics and
refreshes selected concepts. Unlisted concepts are retained, and the
input is unchanged. Inspect `mapped$complementaryMappingTable` for
mapping history. See the [mapping
article](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.html)
for repeated mappings and interpretation of updated statistics. An
optional `HERITAGE` mapping column restricts the mapping to that domain;
`ABSTRACTION_LEVEL` identifies its level and defaults to `-1`. Mapping
tables without `HERITAGE` keep the existing behavior for merges across
domains.

For iterative analyses, use the `cdm` connection and `targetTable`
defined in
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html).
Extract one target and add named comparisons from ordinary cohort
tables:

``` r

selfTable <- createControlCohortInverse(cdm, targetTable)
matchedTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)
study <- prepareTarget(cdm, targetTable, domainsIncluded = c("Drug", "Condition"))
study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)
getDataFeatures(study, comparison = c("self", "matched"))

study <- automaticHierarchyCombineConcepts(study, abstractionLevel = -1)
study <- setOccurrenceMode(study, 2)
features <- getDataFeatures(study, comparison = "self")
decisions <- features[!is.na(features$CHI2Y) & !features$CHI2Y,
  c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")]
if (nrow(decisions)) {
  decisions$reason <- "CHI2Y is FALSE in self, occurrence 2"
  groups <- dplyr::group_split(dplyr::group_by(decisions,
    HERITAGE, ABSTRACTION_LEVEL, reason))
  for (group in groups) {
    study <- removeConcepts(study, group$CONCEPT_ID,
      reason = group$reason[[1]], sourceComparison = "self",
      heritage = group$HERITAGE[[1]],
      abstractionLevel = group$ABSTRACTION_LEVEL[[1]])
  }
}
study$concept_log
```

Automatic hierarchy mapping plans merges separately within each domain
from the retained shared target and all comparators. It preserves the
selected occurrence and any comparison-specific target subset. Each
comparison keeps its own independently calculated statistics.

Hierarchy mapping defaults to `allowOnlyMinors = TRUE`: each child’s
current target prevalence must be no greater than the next observed
parent’s original prevalence. Parent growth cannot loosen that
threshold. Merges proceed through observed intermediates in separate
rounds, and a failed step cannot be bypassed after its parent merges
farther upward. Frozen thresholds and parent links survive saving and
reloading. Use a pre-hierarchy backup when applying this rule to an
older mapped study; original separate concepts cannot be reconstructed
from already merged records. Explicit `FALSE` disables the prevalence
check.

Keep `CONCEPT_ID`, `ABSTRACTION_LEVEL` and `HERITAGE` together when
deciding which rows to remove. A passing `visit_occurrence` row can
share an ID with a failed `visit_detail` row. Grouping by domain, level
and reason applies each decision to its intended keys. The example uses
the selected second-occurrence view of `self` as its evidence; the
recorded removal then applies across the study.

`setActiveComparison(study, "matched")` switches all legacy data views
together.
[`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md)
maps the target and every comparator and recalculates their results.
Saving and summary export preserve all named comparisons; the Viewer’s
Comparison selector works in both patient and summary modes. Comparison
names do not choose paired or matched-set statistical tests. See the
[iterative-comparison
workflow](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.html)
for observation windows, population subsets, coverage and decision logs.

### All records or a numbered retained occurrence

To anchor event times at a fixed state-entry offset, use
`study <- setTimeOrigin(study, offsetDays = 90)`. An event on original
day 100 then appears on day 10 in the target and every comparator. The
extracted window, cohort dates, counts, tests and age reference are
retained. The setting is absolute: repeat 90 without another shift, or
use 0 to restore the original origin. Save the patient study and
regenerate summaries after changing it.

Select one occurrence view across all comparisons, or query another view
without changing the object’s current mode:

``` r

secondView <- setOccurrenceMode(study, 2)
getDataFeatures(secondView, comparison = "matched")
getDataFeatures(secondView, comparison = "matched", occurrence = c(NA, 1, 2))
allView <- setOccurrenceMode(secondView, NA)
```

`OCCURRENCE` labels each concept’s feature row: `NA` means all retained
records; integers 1 through 10 select that numbered occurrence. `"all"`
and `"first"` remain accepted names for `NA` and `1`. Numbered
occurrences use each patient’s sorted, unique finite timings, separately
by population, concept, abstraction level and domain. For example,
timings `c(-2, -2, 4, 9)` have second occurrence `4`; duplicate `-2`
records do not create another occurrence.

Patients without the requested occurrence stay in the cohort
denominator. Counts, prevalence, tests and selected features reflect the
requested occurrence; concepts with no qualifying patients keep a row
with zero counts. Unknown timing can preserve first-occurrence presence
but cannot establish later occurrences. Stacked getter results keep the
original concept IDs and distinguish their rows by `OCCURRENCE`.
Canonical records remain intact, mapping merges those records before
ranking, and switching views does not recreate removed concepts.

These are **relative timings retained in the study**, including negative
values, and do not establish first-ever history. Separate cohort
intervals are pooled without episode identifiers, so their relative
order need not match absolute date order across intervals. See the
[iterative-comparison
workflow](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.html)
for the selection, persistence and summary-view behavior.

For a new database-backed analysis, the main selection arguments are:

| Argument | Meaning |
|----|----|
| `studyName = NULL` | Optional study-folder name; generated when omitted. |
| `minEnrichmentRatio = 10` | Select concepts whose target/control prevalence ratio is strictly greater than the threshold. |
| `minTargetPrevalence = 0.005` | Target prevalence threshold used by optional correlation combining, expressed as a fraction: `0.01` means 1%. It does not filter the initial statistical screen. |
| `maxConcepts = FALSE` | Disable the concept-count limit. A positive count caps concepts per abstraction level before testing and selects the highest enrichment ratios afterward, replacing the enrichment cutoff for selection. |

Test settings also affect selection. The default `numCores` uses 20% of
detected cores, with a minimum of one.

Continue with the [iterative-comparison
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a15_iterative_comparisons.html)
for the complete extraction, mapping, decision-log and persistence
workflow. The package site is the canonical home for the
[articles](https://healthinformaticsut.github.io/CohortContrast/articles/index.html)
and [function
reference](https://healthinformaticsut.github.io/CohortContrast/reference/index.html).

## Outputs

The CohortContrast package generates the following outputs:

1.  Running `CohortContrast` returns a list of tables (patient level
    summarised data for target and control) and saves a study folder
    with parquet files that can be analysed in the GUI directly.
2.  Using viewer helpers with `runCohortContrastViewer` generates plots
    from parquet-formatted results.
3.  Example studies are available under `inst/example/st`.
4.  Public study outputs can be explored at
    <http://omop-apps.cloud.ut.ee/CohortContrast/>.
5.  A larger example with 1080 diagnosis-level outputs is available in
    the CohortContrast Atlas at
    <http://omop-apps.cloud.ut.ee/CohortContrastAtlas/>.

`precomputeSummary(studyPath, minCellCount = 5)` also saves aggregate
occurrence counts, patient-burden histograms and concept-pair timing
tables. They are available through the returned `files` list and remain
in the summary folder when it is compressed for transfer. See the
[summary-table
documentation](https://healthinformaticsut.github.io/CohortContrast/articles/a12_interpreting_summary_results_lc500s.html)
for columns and disclosure rules. Set `generatorTables = FALSE` to omit
those additional tables.

Pair timing always requires at least five actual patients, including
when `minCellCount` is zero or one. A larger setting raises that
minimum. Unsupported pairs are omitted and unsupported counts remain
missing; counts are never rounded up to meet the requirement.

Load the aggregate folder in R without patient files or cluster
assignments:

``` r

summary <- readSummary("my_study_summary")
summary$tables$occurrence_counts
summary$status

createViewerCompositePlot(
  summary, clusterK = 3, occurrence = 1,
  showAge = TRUE, showMale = TRUE,
  outputPath = "composite.html"
)
```

The Viewer’s global **Occurrences** selector chooses All or a numbered
view from 1 through 10. `occurrence = 1` selects the complete
first-occurrence analysis in an R export;
[`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md)
selects it in a patient study. The separate R argument
`timing = "first"` changes the timing display of an All view,
suppressing ordinal rows and all-occurrence cluster timing overlays. It
does not recalculate the prevalence tests. Older summaries must be
re-exported to provide missing occurrence views. Age and male percentage
remain optional. HTML exports work offline and do not open a browser
automatically.

### More information

CohortContrast provides much more insight generation possibilities. See
the package site for details:
<https://healthinformaticsut.github.io/CohortContrast/>

For feature requests create issues on Github or contact Markus Haug
(<markus.haug@ut.ee>) personally. Bug reports can be opened at
<https://github.com/HealthInformaticsUT/CohortContrast/issues>.
