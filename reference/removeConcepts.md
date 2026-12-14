# Remove Concepts Globally with Recorded Reasons

Remove Concepts Globally with Recorded Reasons

## Usage

``` r
removeConcepts(
  data,
  conceptIds,
  reason,
  sourceComparison = NULL,
  abstractionLevel = NULL,
  heritage = NULL
)
```

## Arguments

- data:

  A patient-level CohortContrast result.

- conceptIds:

  Concept IDs to remove from every comparison.

- reason:

  A non-empty explanation recorded for each removed concept key.

- sourceComparison:

  Optional comparison supplying statistical evidence.

- abstractionLevel:

  Optional abstraction levels; NULL matches every level.

- heritage:

  Optional domains; NULL matches every domain.

## Value

A copied result retaining cohort denominators and a concept_log audit
table.
