# Iterative Comparisons and Concept Decisions

## Before starting

This workflow requires CohortContrast 1.1.0 or later. Check
`packageVersion("CohortContrast")` and the [installation
guidance](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.html#installation)
before using the new APIs. For a database-backed analysis,
[Setup](https://healthinformaticsut.github.io/CohortContrast/articles/a00_introduction.md)
defines the `cdm` connection and `targetTable` used below.

To try named comparisons and concept decisions without a database, run
the installed demonstration instead:

``` r

source(system.file("example", "release_candidate_demo.R", package = "CohortContrast"))
```

It uses the bundled study, creates a fresh temporary output folder and
runs R-only steps by default. Python exports are opt-in through
`CC_DEMO_PYTHON` and `CC_DEMO_PYTHON_PATH`; it installs nothing and
opens no browser.

## Prepare one target

[`prepareTarget()`](https://healthinformaticsut.github.io/CohortContrast/reference/prepareTarget.md)
extracts the target without selecting concepts according to a
comparator. Target patients, observation intervals and all extracted
concept records are retained. The usual cohort-table columns are
required: `cohort_definition_id`, `subject_id`, `cohort_start_date`,
`cohort_end_date`.

``` r

library(CohortContrast)
study <- prepareTarget(cdm, targetTable, domainsIncluded = c("Drug", "Condition"))
```

An existing `CohortContrastObject` can also be passed directly to
[`addComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/addComparison.md).
Its initial comparison becomes `"default"`. Objects made before complete
extraction was retained may contain only a selected concept universe;
another comparator cannot recover discarded records without a new
extraction. The target’s coverage metadata records that limitation.

## Add ordinary comparator cohort tables

Comparison names identify saved analyses. They do not choose a
population or statistical test automatically. In this example `"self"`
means the table of the target patients’ observation intervals outside
the target interval, as returned by the existing inverse-control helper.

``` r

selfTable <- createControlCohortInverse(cdm, targetTable)
matchedTable <- createControlCohortMatching(cdm, targetTable, ratio = 3)

study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)

selfFeatures <- getDataFeatures(study, comparison = "self")
matchedFeatures <- getDataFeatures(study, comparison = "matched")
both <- getDataFeatures(study, comparison = c("self", "matched"), format = "long")
```

The new comparison becomes active. Its features are available through
the usual `study$data_features` field.
[`setActiveComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/setActiveComparison.md)
switches the feature, patient, cohort, selection and configuration views
together:

``` r

study <- setActiveComparison(study, "self")
study$data_features
study$comparisons$matched$data_features
```

Each comparison retains its own comparator events, settings, tested
concept family and results. Names must start with a letter and contain
only letters, digits, underscores or hyphens. Reusing a name requires
explicit overwrite.

The CHI2Y and logistic tests retain their existing independent-cohort
interpretation. Calling a comparison `"self"` or `"matched"` does not
convert it into a paired or matched-set test. Matching links are not
inferred from a basic cohort table. The full prepared target is used
unless `targetIds` explicitly selects the target patients for that
comparison.

## Set a shared time origin

Use a fixed offset when a state begins a known number of days after the
original cohort index. The same offset applies to the target and all
saved comparators:

``` r

study <- setTimeOrigin(study, offsetDays = 90)
study$data_patients$TIME_TO_EVENT
getDataFeatures(study, comparison = c("self", "matched"))
```

An event originally on day 100 is now on day 10; one on day 30 is now on
day -60. Calling `setTimeOrigin(study, 90)` again leaves the coordinates
unchanged. `setTimeOrigin(study, 0)` restores the original origin. The
offset is measured from each population’s own original cohort start,
including a self comparator’s earlier start. Newly added comparators are
aligned automatically.

This changes timing coordinates within the extracted window. It retains
all events and original cohort dates, and does not fetch earlier or
later records. Counts, tests, occurrence ordering, age at the original
index, and clustering features are preserved. Weekly bins relative to
day zero can change. Save the patient study and regenerate summaries to
use the origin in both viewer modes; an aggregate-only summary cannot be
rebased with this helper.

## Map hierarchies across saved comparisons

``` r

study <- automaticHierarchyCombineConcepts(study, abstractionLevel = -1,
  minDepthAllowed = 0, allowOnlyMinors = TRUE)
```

For a named study, the helper builds one mapping plan from the shared
target and every comparator’s retained records. Planning uses target
prevalence and the available concept hierarchy, separately within each
`HERITAGE`. It retains each comparison’s `targetIds` and the study’s
active comparison and occurrence view. The complete retained target
remains available to plan mappings even when the active comparison uses
only a target subset.

The common mapping is applied to canonical event records before ranking
occurrences. Statistics and selected features are then rebuilt
independently for each comparison. The same concept ID in
`visit_occurrence` and `visit_detail` remains two domain-specific keys;
automatic hierarchy mapping does not collapse them into one domain.
Inspect `study$complementaryMappingTable` for the domain and abstraction
level of each executed mapping.

The default `allowOnlyMinors = TRUE` compares each lower concept’s
**current** patient prevalence with the higher concept’s **original**
prevalence, captured before the first automatic hierarchy merge.
Equality is allowed. Original prevalence uses distinct patients in the
full shared target, not summed event counts or the selected comparator’s
subset.

For example, Care regimen originally at 10% may grow to 25% after
merging eligible children. Palliative care at 20% remains separate: its
next observed parent’s threshold is still 10%. The parent growing does
not change eligibility.

Mapping moves through the nearest observed parents in separate rounds.
If a child merges into an observed intermediate, that intermediate’s
resulting patient union is compared with the next parent’s original
threshold. It cannot jump directly to the broader parent. A
vocabulary-only intermediate absent from both the target and all
comparators can be skipped. An observed intermediate with zero target
prevalence is still a step, even if it is only in a comparator.

A failed intermediate stays blocked even if its parent later merges
upward; the remaining child cannot bypass the failed step by choosing a
broader parent. Equally near, incomparable eligible parents prefer the
one with greater original target prevalence, then lower concept ID.
`minDepthAllowed` continues to restrict eligible nodes. Explicit
`allowOnlyMinors = FALSE` disables the prevalence check while retaining
the stepwise observed-parent traversal.

The shared target retains the frozen counts and parent links in
`study$target$hierarchyMappingState`. Saving and reloading the patient
study, or switching comparator/occurrence, preserves that baseline.
Repeating the helper does not use newly enlarged parents as a fresh
baseline. New concept keys added later receive a baseline when first
observed; existing thresholds and routes are retained.

Original means the patient study supplied before its first hierarchy
pass. Already merged records cannot reveal their earlier separate
concepts or source prevalences. To use the new rule for an older mapped
study, start from its pre-hierarchy patient backup, such as
`study_before_hierarchy`, and rerun mapping and any subsequent concept
filtering before creating new summaries.

## Remove concepts and record why

[`removeConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/removeConcepts.md)
removes concept records from the working target and all comparators. It
also removes their feature and selection rows, including concepts
outside the currently selected feature list. Patient membership and
population denominators are preserved, even for patients left with no
records. Overall target demographic summaries also retain those
patients; removing a concept does not change the target population’s age
or sex baseline.

``` r

study <- setOccurrenceMode(study, 2)
features <- getDataFeatures(study, comparison = "self")
decisions <- features[!is.na(features$CHI2Y) & !features$CHI2Y,
  c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")]
if (nrow(decisions)) {
  decisions$reason <- "CHI2Y is FALSE in self, occurrence 2"
  groups <- dplyr::group_split(dplyr::group_by(decisions,
    HERITAGE, ABSTRACTION_LEVEL, reason))
  for (group in groups) {
    study <- removeConcepts(study, conceptIds = group$CONCEPT_ID,
      reason = group$reason[[1]], sourceComparison = "self",
      heritage = group$HERITAGE[[1]],
      abstractionLevel = group$ABSTRACTION_LEVEL[[1]])
  }
}
study$concept_log
```

`FALSE` and missing test results are different decisions. Explicit IDs
can be removed for any reason; a statistical result is not required.
Keep the full `CONCEPT_ID`, `ABSTRACTION_LEVEL`, `HERITAGE` key when
forming decisions. Grouping by domain, level and reason lets each call
use one exact scope rather than a cross-product of unrelated IDs and
domains. A failed Visit Detail row therefore leaves a passing Visit
Occurrence row with the same ID intact.

Select the intended occurrence on `study` before deriving decisions. The
audit log records the affected keys, reason, operation, source
comparison, source revision and selected `OCCURRENCE`. This example
bases a global removal on one comparison’s result; the other comparisons
retain their own statistical results.

Removing concepts preserves the surviving test results and original
multiple-testing family. It does not silently rerun Bonferroni
correction over the smaller set. Derived clustering and summary files
must be regenerated for the new working universe. A subsequently added
comparison respects recorded exclusions.

## Apply a mapping consistently

Mapping is study-wide. It changes the target and every comparator and
recalculates each comparison independently from patient-level records.
Overlapping patients in merged concepts are counted once for prevalence.

``` r

mapping <- data.frame(CONCEPT_ID = c(123, 456),
  NEW_CONCEPT_ID = c(-1001, -1001), NEW_CONCEPT_NAME = "Combined concept",
  ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
study <- applyConceptMapping(study, mapping)
```

`HERITAGE` restricts these mappings to that domain at the specified
abstraction level. Scoped history also applies when a new comparator is
added later. Omitting `HERITAGE` retains the existing cross-domain
mapping behavior: one destination domain is chosen for the merged
records. An existing destination’s domain is preferred; otherwise the
source domain with the most recorded occurrences is used.

All comparisons receive the same mapping revision. The original decision
log is retained. A mapping cannot restore removed records or recover
concepts discarded before extraction was preserved. Apply mappings
before creating aggregate summaries; aggregates generally do not retain
the patient overlap needed to merge concepts correctly.

## Select numbered occurrences without discarding records

[`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md)
applies one occurrence view to the target and every named comparator.
The retained patient records remain available for switching back. Use
the getter’s `occurrence` argument to inspect another view without
changing the object’s current mode.

``` r

secondView <- setOccurrenceMode(study, 2)
getDataFeatures(secondView, comparison = "matched")
getDataFeatures(secondView, comparison = "matched", occurrence = c(NA, 1, 2, 10))
allView <- setOccurrenceMode(secondView, NA)
```

The feature-table column `OCCURRENCE` is `NA` for all retained records,
or an integer from 1 through 10 for that numbered occurrence. `"all"`
and `"first"` remain accepted names for `NA` and `1`; canonical numeric
strings such as `"2"` are also accepted. This labels an aggregate view
rather than a patient-level counter inside a concept row. Original
concept IDs remain unchanged. A stacked getter result has one row per
concept key and requested `OCCURRENCE`; the wide format also retains
`OCCURRENCE` as a join key.

Ranking uses each population’s patient, concept, abstraction level and
domain. It sorts unique finite relative timings, including negative
values. Timings `c(-2, -2, 4, 9)` therefore have first occurrence `-2`,
second `4`, third `9` and no fourth occurrence. Duplicate records at the
same relative time do not establish a later occurrence. When timing is
missing, recorded presence remains in the first view with unknown
timing; `PREVALENCE` alone cannot establish a second or later event.

Patients without the requested occurrence contribute no selected event
but remain in `data_initial` and the prevalence denominator. Concept
rows remain available with zero counts and empty timing when no patient
has that occurrence. Counts, prevalence, tests and feature selection are
recalculated for later occurrences using the complete cohort
denominators and original testing family. The all-record statistics
remain recoverable when switching back. First-view binary presence tests
retain their recorded values when presence is unchanged. Timing, burden
and clustering follow the selected view. Mappings first merge the
retained event records and then rank the merged timings. Concept
removals apply globally: switching back to all records does not recreate
exclusions.

“First” is the first retained relative occurrence, not first-ever
clinical or database history. Records outside the extraction windows are
unavailable. When a patient has several cohort intervals, their relative
timings are pooled without an episode identifier; minimum relative time
is not necessarily the earliest absolute date across those intervals.
Neither history-wide nor episode-specific first occurrence is inferred
from these saved lists.

Patient-level saves preserve the selected occurrence and the retained
records. New named summaries provide the all-record and applicable
numbered-occurrence views through 10. An aggregate summary cannot
reconstruct individual events or a missing view; older summaries must be
re-exported from retained patient data.

## Save, summarise and select a view

``` r

saveCohortContrastStudy(study, "results/multi_comparator")
loaded <- loadCohortContrastStudy("multi_comparator", "results")

exports <- precomputeSummary(study,
  outputPath = "results/multi_comparator_summary", minCellCount = 5)
summary <- readSummary(exports$outputPath)
getDataFeatures(summary, comparison = "matched")

createViewerCompositePlot(summary, comparison = "matched", occurrence = 1,
  outputPath = "matched.html")
```

The saved patient study includes every named comparison and the decision
log. The summary export includes separate aggregate views, comparison
metadata and a concept-only decision log. It does not contain patient
identifiers or patient-event arrays. Pair timing always requires at
least five actual patients. Other tables follow the configured
disclosure settings; unsupported feature statistics are missing rather
than inflated to meet a threshold.

The Viewer presents a Comparison selector in both patient and summary
modes. Selecting a view loads its own populations, statistics,
clustering and cache identity. Summary mode can inspect exported
comparisons but cannot create new ones or recompute a mapping. Older
folders remain usable as one default view.

The export above selects the complete first-occurrence analysis. For
interactive inspection, see the [GUI
guide](https://healthinformaticsut.github.io/CohortContrast/articles/a02_interface.md).
Patient-mode Viewer mappings remain in memory until **Save Study State
Copy** writes a complete study; see
[Mappings](https://healthinformaticsut.github.io/CohortContrast/articles/a06_mappings_tab.md).
See [Patient vs Summary
Mode](https://healthinformaticsut.github.io/CohortContrast/articles/a07_patient_vs_summary_mode.md)
for disclosure rules and which operations require retained patient
records.
