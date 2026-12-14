test_that("optional legacy hierarchy stays flat through correlation until final source capture", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  flat <- CohortContrast:::comparisonAsLegacy(study, "self")
  flat$data_patients$HERITAGE <- "condition_occurrence"
  flat$data_features$HERITAGE <- "condition_occurrence"
  flat$conceptsData <- list(concept = data.frame(concept_id = c(101, 102, 103),
    concept_name = paste("Concept", c(101, 102, 103))),
    concept_ancestor = data.frame(ancestor_concept_id = c(101, 102, 103, 101),
      descendant_concept_id = c(101, 102, 103, 102), min_levels_of_separation = c(0, 0, 0, 1)))
  flat$comparisonSource <- CohortContrast:::captureComparisonSource(flat)
  snapshot <- data.table::copy(flat)
  seen <- new.env(parent = emptyenv())
  seen$correlation <- FALSE
  local_mocked_bindings(automaticCorrelationCombineConcepts = function(data, ...) {
    seen$correlation <- TRUE
    expect_false(CohortContrast:::hasComparisonStudy(data))
    expect_null(data$comparisonSource)
    expect_false(any(data$data_patients$CONCEPT_ID == 102))
    expect_true("hierarchy" %in% data$complementaryMappingTable$TYPE)
    # Use the same flat transformation as the legacy correlation processor.
    CohortContrast:::combineSelectedConcepts(newConceptName = "After correlation", newConceptId = 101,
      selectedIds = c(101, 103), abstractionLevel = -1, data = data, type = "correlation")
  })
  processed <- suppressWarnings(CohortContrast:::runOptionalWorkflowSteps(flat, cdm = NULL,
    runAutomaticHierarchyCombineConcepts = TRUE,
    automaticHierarchyCombineConceptsArgs = list(allowOnlyMinors = FALSE),
    runAutomaticCorrelationCombineConcepts = TRUE))
  expect_true(seen$correlation)
  expect_true(processed$stepsApplied)
  expect_false(CohortContrast:::hasComparisonStudy(processed$data))
  expect_null(processed$data$comparisonSource)
  expect_equal(unique(processed$data$data_patients$CONCEPT_ID), 101)
  expect_setequal(processed$data$complementaryMappingTable$TYPE, c("hierarchy", "correlation"))
  expect_identical(flat, snapshot)
  # This is the main workflow's final recapture. A later named upgrade must use
  # the post-correlation records, never the pre-hierarchy canonical extraction.
  processed$data$comparisonSource <- CohortContrast:::captureComparisonSource(processed$data, complete = FALSE)
  upgraded <- CohortContrast:::ensureComparisonStudy(processed$data)
  expect_equal(unique(upgraded$target$data_patients$CONCEPT_ID), 101)
  expect_equal(unique(upgraded$comparisons$default$control$data_patients$CONCEPT_ID), 101)
  expect_false(upgraded$target$coverage$complete)
  expect_equal(subset(upgraded$data_features, CONCEPT_ID == 101)$TARGET_SUBJECT_COUNT, 16)
})

test_that("optional hierarchy preserves a study that is already named", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study$comparisonSource <- list(marker = "Retain existing named state")
  local_mocked_bindings(automaticHierarchyCombineConcepts = function(data, ...) {
    expect_true(CohortContrast:::hasComparisonStudy(data))
    expect_identical(data$comparisonSource, study$comparisonSource)
    data
  })
  result <- CohortContrast:::runOptionalWorkflowSteps(study, cdm = NULL,
    runAutomaticHierarchyCombineConcepts = TRUE)
  expect_identical(result$data, study)
  expect_true(result$stepsApplied)
})
