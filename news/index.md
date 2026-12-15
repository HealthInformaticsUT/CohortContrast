# Changelog

## CohortContrast 1.1.0

### Iterative comparisons and concept decisions

- [`prepareTarget()`](https://healthinformaticsut.github.io/CohortContrast/reference/prepareTarget.md)
  extracts one target cohort before comparator-driven feature selection.
  [`addComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/addComparison.md)
  adds independently calculated named comparisons from a CDM cohort
  table or offline comparator data. A result retains every comparison
  and its tested concept family, settings and revision.
- [`getDataFeatures()`](https://healthinformaticsut.github.io/CohortContrast/reference/getDataFeatures.md)
  reads one or several comparison views;
  [`setActiveComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/setActiveComparison.md)
  switches the compatible patient, cohort, feature and selection fields
  together. The Viewer provides a Comparison selector in patient and
  summary modes.
- Comparison names are labels. They do not select a population or turn
  the existing independent-cohort tests into paired or matched-set
  tests.
- [`removeConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/removeConcepts.md)
  removes concepts across the target and all comparisons and records the
  full concept key, reason, source comparison, occurrence and revision
  in `concept_log`. Domain and abstraction-level filters preserve other
  rows sharing the same concept ID. Cohort membership and denominators
  remain intact, including patients left without concept records.
  Surviving tests retain their original multiple-testing family.
- [`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md)
  applies a new mapping to retained patient-level results without
  another database query. Named comparisons share the same mapping and
  are recalculated independently. Patient overlap is counted once for
  prevalence, repeated occurrence timings are retained, and mapping
  history is preserved.
- [`automaticHierarchyCombineConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/automaticHierarchyCombineConcepts.md)
  supports named studies using the shared target and every comparator’s
  retained records. It plans hierarchy mappings separately within each
  domain, preserves explicit target subsets and the selected occurrence,
  and recalculates every comparison independently.
- Hierarchy mapping now defaults to `allowOnlyMinors = TRUE`. Each lower
  concept’s current target patient union must be no greater than the
  higher concept’s original prevalence, frozen before the first
  automatic merge. Parent growth cannot raise this threshold. Mapping
  moves through the nearest observed parents in separate rounds,
  including an observed intermediate even when the vocabulary also
  provides a shorter route to a higher ancestor. A failed intermediate
  stays blocked if its parent later disappears into a broader concept.
  Frozen baselines and parent links survive repeat calls and
  patient-study save/load. Explicit `FALSE` disables the prevalence
  restriction. Studies already mapped by an older version need a
  pre-hierarchy backup to apply the rule to their original concepts and
  prevalences.
- Mapping tables can include `HERITAGE` to restrict a mapping to that
  domain at the specified abstraction level. Scoped history is reused
  when adding a later comparator. Tables without `HERITAGE` retain the
  existing cross-domain merge behavior. The iterative example groups
  removal decisions by the complete concept key so a failed Visit Detail
  row does not remove a passing Visit Occurrence row with the same ID.

### Persistence and aggregate exports

- [`saveCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveCohortContrastStudy.md)
  saves all named comparisons, the shared target, mappings and concept
  decisions in a versioned folder. Legacy active-comparison files remain
  available for existing readers. Overwriting requires explicit consent;
  staged writes preserve an existing study if saving fails.
- [`loadCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/loadCohortContrastStudy.md)
  reads the new format and exposes older studies as a default
  comparison. Exact large patient identifiers, target-only feature
  statistics, empty views, cohort dates and absent timing elements
  survive saving and loading. Legacy test settings are inferred when
  result columns exist and explicit settings were not saved.
- [`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
  exports every named comparison separately.
  [`readSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/readSummary.md)
  exposes those aggregate views, per-comparison feature statistics and a
  concept-only decision log. Unsupported feature statistics and small
  cohort denominators are missing rather than inflated. Patient
  identifiers, patient-event arrays and detailed log evidence are
  excluded.
- Summary exports add occurrence-count bands, overall and cluster
  patient-burden histograms, concept-pair timing and first-occurrence
  summaries. Output status identifies written, skipped and failed
  tables; repeated exports remove stale comparison outputs.
- Summary export manifests and returned file paths follow the final
  output folder on Windows, including every comparison and occurrence
  view.
- Pair timing always requires at least five actual patients, including
  when `minCellCount` is zero or one. Counts are never rounded up to
  establish support; unsupported counts and statistics are withheld.
  Pair medians and correlations retain their stronger support
  requirement.
- Named summary exports retain the target population’s overall
  demographic baseline after concept removal, including members without
  remaining events.
- Aggregate Parquet timing columns use dictionary encoding to avoid an
  empty-page defect in older nanoparquet writers. Loading affected
  legacy feature files repairs only a verified empty trailing page in a
  temporary copy; source files, recorded values, types and patient-level
  files remain unchanged.

### Plots and setup

- Cluster view controls have one persistent instance per data mode,
  avoiding duplicate IDs and selection resets when tabs or study content
  are rebuilt. They remain available above the tabs for Dashboard and
  Trajectories.

- Changing study, comparison or occurrence clears the previous view’s
  manual selection action. Returning to an earlier view no longer
  revives an old override that disables Top N and unexpectedly plots
  every ordinal row.

- Trajectories retains concept, domain, abstraction level and occurrence
  as its row identity. Shared IDs no longer collapse distinct rows or
  borrow another row’s timing or prevalence. Existing ordering and
  overall-summary methods are preserved.

- Patient and summary tables preserve retained abstraction levels as
  separate rows and display a filterable Level column. Target-presence
  filtering also retains domain and level when identifiers are shared.

- Demographics, Overlap and Trajectories are computed when their tab is
  opened, avoiding expensive hidden plots during Dashboard filtering.
  Returning to an unchanged Demographics view preserves its controls.

- Background callbacks start fresh worker processes to avoid inherited
  cache connection stalls during rapid view changes.

- Improve Viewer performance with shared occurrence projections and
  patient indexes, deferred clustering imports and batched Plotly row
  rules. Features, APIs and disclosure rules are unchanged.

- Initial patient-mode loading batches feature metrics and
  cluster-summary preparation instead of repeating work for each
  concept. The fitted matrix, clustering method and settings,
  assignments, ordered summaries and complete feature table are
  preserved in before/after checks. Cluster controls avoid republishing
  an unchanged valid selection, reducing redundant plot callbacks while
  retaining redraws for new data, models and manual selection changes.
  The mode guide documents the measured 5,000-patient startup example
  and its scope; timings are not guarantees for other studies or
  hardware. Initial saved-study fitting remains separate from merges,
  which preserve known assignments, and from explicit summary
  precomputation and Save.

- Reuse private feature-only occurrence views when saving and validating
  studies, avoiding repeated canonical patient copies and unused
  selection matrices. Timing serialization reuses identical
  active-comparison files and batches simple timing values. Public study
  objects retain independent copy semantics.

- Patient-study loading parses repeated timing strings and clinical keys
  once and groups only duplicated patient/concept rows during occurrence
  projection. All patients, recorded events and comparison statistics
  remain included. Concurrent callbacks share one cache decode per study
  and occurrence view; source-file invalidation and separate
  study/comparison identities are retained. Patient feature indexes
  reuse normalized clinical keys while retaining domain, level,
  occurrence and missing-value matching. Named patient clustering
  encodes each clinical key once while preserving its complete input
  matrix, assignments, summary rows and clustering settings. Background
  loaders keep their temporary patient mirror inside the worker,
  avoiding serialization of the previous view when switching studies or
  comparisons. The shared disk cache defaults to 8 GiB with
  individual-entry eviction; set `CONTRAST_VIEWER_CACHE_SIZE_BYTES` to a
  positive whole number of bytes to change the limit. Data-cache
  eviction leaves the separate draft registry intact. The process cache
  and foreground mirror jointly retain one decoded view by default;
  `CONTRAST_VIEWER_PROCESS_CACHE_VIEWS` configures a positive view
  count. Eviction releases cache references while active operations keep
  their data.

- Demographics minimum-patient controls follow the selected study or
  cluster in both modes. The automatic minimum is 5% of that population,
  rounded up; manual requests persist per study and temporarily clamp in
  smaller views. Summary controls use only released population counts,
  with existing withholding intact.

- Patient cluster demographics retain string patient identifiers when
  joining cluster assignments to recorded demographics.

- Cluster cells mark an unavailable overall prevalence reference with a
  neutral background and an explanatory hover, including ordinal rows.
  Supported cluster percentages remain visible; unavailable references
  and differences are not inferred. Short plots keep the colour legend
  clear of cluster headings.

- Mapping and save requests show immediate working status and disable
  mutation controls until completion. The status survives tab changes;
  success or failure restores the actions available for the current
  study. Patient data still follow the same R mapping and save
  transaction.

- Viewer merges now keep unsaved edits in process-shared RAM. They read
  and combine affected clinical keys, retain every comparator and
  occurrence view, and refresh statistical corrections and selection
  without writing a complete study. Original patient files and untouched
  statistics are reused. Background callback results and working data
  are not persisted to the disk cache. Only **Save Study State Copy**
  materializes a complete study folder. Stopping the Viewer discards
  unsaved edits.

- Merging preserves existing patient cluster assignments and refreshes
  their concept summaries. Only **Recluster** fits a new model; a view
  without earlier assignments requests that action. The prior silhouette
  remains fit provenance and is not shown as a new score. Unchanged
  processed concept rows are reused when their source signature matches,
  including All-occurrence ordinal rows.

- Explicit Viewer saves check prepared table values against raw
  persisted tables and verify the complete comparison/occurrence
  inventory. Exhaustive reload and independent occurrence recalculation
  remain available for release tests, rather than running after every
  ordinary edit.

- R-backed merge/save work batches occurrence ranking and reuses each
  selected occurrence during validation across comparisons, avoiding
  repeated projections. Timing arrays use bounded encoding/decoding
  batches, and loading reuses the active comparison already read. The
  saved format, counts, tests, occurrence definitions and disclosure
  rules are unchanged. Viewer jobs report live aggregate stages, elapsed
  time, heartbeats and available comparison/view counts. Their default
  R-process deadline is 3600 seconds; configure
  `CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS` with positive finite seconds
  or `none`. Cancel terminates the owned native job and retains the
  original and previous successful draft. The private Python bridge
  keeps its 300-second default for direct callers. Timeout messages
  include a diagnostic ID and the last available aggregate stage. Errors
  remain visible when returning to another view of the same study, with
  the original and previous successful draft preserved. Native errors
  retain the last reported aggregate stage even when diagnostic output
  is long, avoiding misleading dependency messages after loading starts.

- Sparse summary composites include inter-domain gaps in their height
  budget, preventing Plotly spacing errors with five or more small
  domain groups.

- Selected-cluster enrichment uses the exact patient identifiers,
  complete concept/domain/level/occurrence key and recorded comparator
  prevalence. Missing estimates remain unavailable; measured zero, a
  positive numerator over zero, and zero over zero remain distinct.
  Small positive ratios are printed with enough precision to avoid a
  false zero. Cluster prevalence filters use the same scoped estimates
  and full cluster membership.

- Overlap precomputation has separate `overlapConceptLimit` and
  `overlapOccurrences` options, independent of the clustering
  `conceptLimit`. Defaults retain automatic selection and a main-first
  500-row pairwise cap. Use `Inf` for unlimited coverage, `integer(0)`
  for main rows only, or an explicit rank vector such as `1:3` for all
  main rows plus those available ordinal ranks. Explicit requests that
  exceed a finite cap fail without replacing existing output; increase
  the cap, use `Inf`, or narrow the ranks. Numbered views compare only
  their selected rank, even outside the explicit vector. Options apply
  to every named comparison and occurrence sidecar. Diagonals and
  privacy rules are unchanged; coverage metadata distinguishes requested
  subsets from truncation. Pairwise costs grow quadratically. Re-export
  existing patient studies without database extraction to fill missing
  overlap records; missing joint counts cannot be reconstructed from
  marginals or Jaccard.

- Summary study loading joins first-occurrence timing by domain and
  abstraction level as well as concept ID. Shared IDs no longer cause a
  many-to-one merge error. Ambiguous legacy scope and conflicting timing
  records stay unavailable.

- Optional age columns and their cluster overlays retain the full
  clinical row key. Target index dates and exact identifiers are used,
  and plots and TSV exports agree when the same concept appears at
  several abstraction levels.

- Patient-level Viewer mappings use the R mapping and statistics
  implementation. Manual merges require one domain and abstraction
  level. Each successful action creates an immutable in-memory session
  draft representing the shared target, all comparators and occurrence
  views, with recalculated statistics and selections. Switching views
  uses that draft; failed or stale actions do not publish changes.
  Source studies are unchanged. Save Study State Copy writes the
  complete draft to a new folder; existing folders and paths inside the
  source/draft are refused. Relative copy names are resolved beside the
  source study. Save before closing or restarting the Viewer; inactive
  unsaved drafts may be cleaned after three hours. Summary mode and
  unavailable R backends remain read-only, with an R workflow
  explanation. Ambiguous suggestion previews remain guarded.

- Overlap now shows the overlap coefficient in its lower triangle and
  pairwise table, alongside permitted co-occurring and smaller-concept
  patient counts. Phi correlation, diagonal prevalence and default
  absolute-phi sorting retain their existing definitions. New summaries
  retain Jaccard and add the new fields; older summaries supply a
  coefficient only from permitted exact counts. Clicking a cell follows
  the row concept across both its row and column using its complete
  identity, including after reordering.

- Dashboard sizing uses one inner-Plotly controller for tab returns,
  figure updates and wrapper-width changes, including sidebar toggles.
  Surrounding controls use their natural height, and fewer plotted rows
  release unused space. The enabled-column width policy and PNG
  dimensions are preserved. Summary figure caches also distinguish
  abstraction levels and occurrence ranks when concept IDs and names are
  shared.

- The concepts table adds Select all filtered rows and Deselect all
  filtered rows across grid pages, preserving nonmatching checks. Apply
  Table Selection commits the exact manual checks; Apply Filters remains
  global. A separate Apply Filters to Selection intersects checked rows
  with sidebar criteria. The count below the composite reports actual
  plotted concept rows, including displayed ordinal rows, and zero for
  an empty plot.

- Cluster cells add median occurrence count and timing when available.
  Hover reports absolute cluster and target prevalence and their signed
  difference in percentage points. Numbered occurrences retain their own
  details, missing values remain unavailable, and narrow cells keep
  details on hover. New summaries withhold median occurrence counts
  below five actual contributors or a stricter configured minimum.
  Composite labels mark a merge only when two or more distinct recorded
  mapped source IDs contribute within that domain and abstraction level.

- Help explains the labelled time origin, both Overlap triangles,
  optional demographic references, mapping markers and the distinct
  selection actions, retaining patient reclustering and TSV/PNG
  guidance.

- `setTimeOrigin(study, offsetDays = 90)` sets day zero to 90 days after
  each original cohort start for the target and every comparator. Event
  times in data frames, plots and regenerated summaries use that origin,
  including negative times before it. The setting is absolute and
  reversible. Original cohort dates, extracted records, occurrence
  ranks, ages, tests and clustering features are preserved. Saved
  studies retain the origin, and plots and timing exports identify it.
  Existing summaries need re-exporting after this change.

- [`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md)
  switches all named comparisons between all retained records (`NA` or
  `"all"`) and an occurrence numbered 1 through 10.
  `getDataFeatures(..., occurrence = c(NA, 1, 2))` returns these views
  together without changing the saved selection. Original concept IDs
  are unchanged; `OCCURRENCE` identifies each view and is part of the
  feature-row key.

- Occurrence selection is reversible: canonical target and comparator
  records remain intact. Mapping merges retained records before ranking
  their timings; removed concepts stay removed when switching back.
  Later-occurrence prevalence, tests and selected features are
  recalculated using complete cohort denominators and the original
  testing family. All-record statistics remain recoverable.

- Numbered occurrences use sorted, unique finite relative timings per
  patient, population, concept, abstraction level and domain. Duplicate
  timestamps do not create later occurrences. Patients without the
  requested occurrence remain in the cohort denominator, and concepts
  with no qualifying patients retain zero counts. Unknown timing
  preserves first-occurrence presence but cannot establish a second or
  later occurrence.

- Occurrences refer to the timings retained in the extracted study,
  including negative values, rather than first-ever history. Pooled
  cohort intervals do not retain episode identifiers, so their relative
  timings do not establish absolute-date order across separate
  observation windows.

- Composite plots use a shared layout for timing, prevalence, enrichment
  and cluster prevalence. Age and male percentage remain optional.
  All-occurrence and numbered-occurrence views are available in the
  Viewer and exports.

- Ordinal plot rows stay directly beneath their own parent concept,
  including when several parents have the same median event time.
  Grouping includes domain and abstraction level. Repeated labels such
  as `1st` no longer cause patient timing curves to use another
  concept’s values. All plot columns and exports share the corrected
  order; existing studies and summaries can be reused.

- Cluster prevalence cells distinguish concept, domain, abstraction
  level and occurrence. Numbered-occurrence summary rows cannot
  overwrite all-record prevalences when they share the original concept
  ID. Existing summaries keep their correct source values and can be
  reused after restarting the updated Viewer; previously exported
  figures need to be regenerated.

- Top N concepts by SD now ranks distinct main rows using their own
  domain, abstraction level and selected occurrence. Numbered rows
  cannot inflate an all-record score, and shared IDs cannot expand N
  into extra rows. Scores use complete finite vectors of unrounded
  cluster prevalences; duplicate rows do not add weight, and missing or
  conflicting estimates remain unavailable. True zero-SD rows can fill
  remaining places after positive scores. Table Show flags and plots use
  the same keys. Changing N or cluster scope reconsiders the original
  eligible rows; disabling the filter restores manual choices. An
  enabled filter without clustering data shows an explicit unavailable
  state.

- The concepts table omits test-result and p-value columns. Its
  Occurrence filter matches the displayed `All` label or an occurrence
  number, ignoring letter case and surrounding spaces. Exact matching
  keeps occurrence 1 separate from occurrence 10; the stored occurrence
  values remain numeric.

- The sidebar is the only occurrence-selection control. The duplicate
  disabled Timing dropdown above the composite is removed; plot timing
  follows the loaded occurrence analysis, keeping tables, plots and
  exports aligned.

- Demographics’ Ordinal Progression searches the selected comparison’s
  retained concepts and displays all available occurrence ranks,
  including when the sidebar selects a single occurrence. Shared IDs
  remain separate by domain and abstraction level. Other demographic
  panels keep the selected analysis; projected-only legacy studies show
  only the ranks actually saved.

- Ordinal Sex Progression shows male and female percentage lines without
  confidence intervals. Stored intervals remain available for other
  views.

- The Viewer header omits internal study/comparison/occurrence
  breadcrumbs. Loading messages also omit those paths; selection remains
  in the sidebar.

- Composite figures omit the internal study/comparison breadcrumb and
  its extra top margin. Comparison provenance remains in export
  metadata. The on-screen legend omits the cluster-percentage rounding
  sentence.

- Missing or withheld table metrics display `NA`; zero prevalence and
  enrichment display zero. Unavailable enrichment is no longer shown
  as 100. Summary feature statistics are matched by domain, abstraction
  level and occurrence as well as concept ID, while explicit disclosure
  nulls remain withheld.

- New summaries store 95% confidence intervals for male proportion using
  actual distinct patients with recorded gender and the same normal
  approximation as patient mode. The Viewer, composite exports and TSV
  use these stored bounds. Intervals need at least
  `max(minCellCount, 5)` contributing patients; rounded prevalence
  counts and age counts do not establish support. Older summaries keep
  their point estimates and need re-exporting to provide these
  intervals.

- [`createViewerCompositePlot()`](https://healthinformaticsut.github.io/CohortContrast/reference/createViewerCompositePlot.md)
  exports a selected patient or aggregate comparison to self-contained
  HTML or PNG. HTML exports do not open a browser; empty views can be
  inspected as HTML.

- Python requirements now include Plotly \>= 6.1.1 and Kaleido \>=
  1.0.0. PNG export also requires an existing Chrome or Chromium
  installation, used headlessly.
  [`checkPythonDeps()`](https://healthinformaticsut.github.io/CohortContrast/reference/checkPythonDeps.md)
  identifies incompatible renderer versions; dependency installation
  does not install a browser.

- Added a database-free release-candidate demonstration at
  `system.file("example", "release_candidate_demo.R", package = "CohortContrast")`.
  Its R-only workflow runs by default; Python summary and HTML exports
  are opt-in.

### Compatibility

- [`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md)
  uses the clearer argument names `minEnrichmentRatio`, `maxConcepts`,
  `minTargetPrevalence` and `studyName`. The former names
  `prevalenceCutOff`, `topK`, `presenceFilter` and `complName` remain
  available as deprecated aliases. Conflicting old and new arguments are
  rejected.
- Existing saved settings and ordinary single-comparison calls remain
  supported. Previously saved studies can only recompare concepts whose
  evidence was retained; a new extraction is needed to recover discarded
  concepts.
- Results print a compact overview, including saved comparison names and
  the active selection. Documentation covers the iterative workflow and
  migration.
