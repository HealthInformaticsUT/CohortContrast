# Function for automatically combining concepts by hierarchy mapping

Function for automatically combining concepts by hierarchy mapping

## Usage

``` r
automaticHierarchyCombineConcepts(
  data,
  abstractionLevel = -1,
  minDepthAllowed = 0,
  allowOnlyMinors = TRUE
)
```

## Arguments

- data:

  A CohortContrastObject, including a study with named comparisons.

- abstractionLevel:

  Abstraction level to use for mapping.

- minDepthAllowed:

  Non-negative integer restricting eligible concepts to this minimum
  depth in the available hierarchy. Zero allows root concepts.

- allowOnlyMinors:

  Whether to merge a child only when its current target patient
  prevalence is less than or equal to the parent's original prevalence,
  frozen before automatic hierarchy mapping. Defaults to \`TRUE\`.
  Explicit \`FALSE\` disables this prevalence restriction.

## Value

A CohortContrastObject with hierarchy-based concept merges applied. The
returned object keeps the same overall structure as the input, while
updating the patient-, feature-, and cohort-level tables together with
the complementary mapping table to reflect the executed hierarchy
mappings.

## Details

For a study with named comparisons, each iteration plans one common
mapping from the retained canonical target and all comparators. Merges
stay within each HERITAGE and abstraction level, so shared
visit-occurrence and visit-detail concept IDs remain independent.
Parents must already be present in that same domain and level. The
target prevalence criterion uses the full shared target, independently
of the active comparator, its target subset or the selected occurrence
analysis.

Mapping proceeds through the nearest observed parents, with each lower
step applied before the combined concept is considered at the next step.
An observed intermediate cannot be skipped; a vocabulary-only
intermediate may be skipped to the next observed ancestor. If several
incomparable parents are available, the nearest separation is used;
equal-distance eligible ties prefer greater original target prevalence,
then the lower concept ID.

The original observed parent links and original target patient counts
are retained in \`data\$target\$hierarchyMappingState\`, including after
saving and loading. Parent growth cannot raise a merge threshold. A
failed intermediate step stays blocked even if its parent later merges
into a broader ancestor. The lower concept's current patient union is
tested at each successful step. New concept keys introduced later
receive their own first-seen baseline; existing baselines and routes are
retained. The protected rule is the default.

Baselines start from the patient study supplied to the first call, not
from inaccessible source records. To apply this rule to a study mapped
by an older version, restore its pre-hierarchy patient study first.
Earlier merges cannot be undone by this function.

The mapping is applied to the shared target and every comparator, and
each comparison's statistics and selection are recalculated. Raw event
lists are merged before occurrence ranking. The active comparison,
occurrence selection and removal log are retained. The input is
unchanged and no files are written. Existing ambiguous mixtures of
scoped and unscoped mapping history are rejected; use explicit
heritage-scoped mappings or a pre-mapping study.

## Examples

``` r
study <- structure(
  list(
    data_initial = data.frame(
      COHORT_DEFINITION_ID = c("target", "target", "control", "control"),
      SUBJECT_ID = 1:4,
      COHORT_START_DATE = as.Date(rep("2020-01-01", 4)),
      COHORT_END_DATE = as.Date(rep("2020-01-10", 4))
    ),
    data_patients = data.frame(
      COHORT_DEFINITION_ID = c(
        "target", "target", "target", "target", "target", "target",
        "control", "control", "control", "control", "control", "control"
      ),
      PERSON_ID = c(1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4),
      CONCEPT_ID = c(1, 2, 10, 1, 2, 10, 1, 2, 10, 1, 2, 10),
      CONCEPT_NAME = c(
        "Concept A", "Concept B", "Parent concept",
        "Concept A", "Concept B", "Parent concept",
        "Concept A", "Concept B", "Parent concept",
        "Concept A", "Concept B", "Parent concept"
      ),
      HERITAGE = rep("drug_exposure", 12),
      ABSTRACTION_LEVEL = rep(-1, 12),
      PREVALENCE = rep(1, 12),
      TIME_TO_EVENT = I(rep(list(c(0, 2)), 12))
    ),
    data_features = data.frame(
      CONCEPT_ID = c(1, 2, 10),
      CONCEPT_NAME = c("Concept A", "Concept B", "Parent concept"),
      ABSTRACTION_LEVEL = c(-1, -1, -1),
      TARGET_SUBJECT_COUNT = c(2, 2, 2),
      CONTROL_SUBJECT_COUNT = c(2, 2, 2),
      TIME_TO_EVENT = I(list(c(0, 2), c(0, 2), c(0, 2))),
      TARGET_SUBJECT_PREVALENCE = c(1, 1, 1),
      CONTROL_SUBJECT_PREVALENCE = c(1, 1, 1),
      PREVALENCE_DIFFERENCE_RATIO = c(1, 1, 1),
      CHI2Y = c(TRUE, TRUE, TRUE),
      CHI2Y_P_VALUE = c(1, 1, 1),
      LOGITTEST = c(FALSE, FALSE, FALSE),
      LOGITTEST_P_VALUE = c(1, 1, 1),
      HERITAGE = c("drug_exposure", "drug_exposure", "drug_exposure")
    ),
    data_person = data.frame(),
    conceptsData = list(
      concept = data.frame(
        concept_id = c(1, 2, 10),
        concept_name = c("Concept A", "Concept B", "Parent concept"),
        invalid_reason = c(NA, NA, NA)
      ),
      concept_ancestor = data.frame(
        ancestor_concept_id = c(1, 2, 10, 10, 10),
        descendant_concept_id = c(1, 2, 10, 1, 2),
        min_levels_of_separation = c(0, 0, 0, 1, 1),
        max_levels_of_separation = c(0, 0, 0, 1, 1)
      )
    ),
    complementaryMappingTable = data.frame(
      CONCEPT_ID = integer(),
      CONCEPT_NAME = character(),
      NEW_CONCEPT_ID = integer(),
      NEW_CONCEPT_NAME = character(),
      ABSTRACTION_LEVEL = integer(),
      TYPE = character()
    )
  ),
  class = "CohortContrastObject"
)

combined <- suppressWarnings(
  automaticHierarchyCombineConcepts(study, abstractionLevel = -1)
)
combined$data_features
combined$complementaryMappingTable
```
