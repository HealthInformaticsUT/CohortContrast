optional_hierarchy_bridge_fixture <- function() {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  flat <- CohortContrast:::comparisonAsLegacy(study, "self")
  flat$data_patients$HERITAGE <- "condition_occurrence"
  flat$data_features$HERITAGE <- "condition_occurrence"
  flat$conceptsData <- list(concept = data.frame(concept_id = c(101,102,103),
    concept_name = paste("Concept", c(101,102,103))),
    concept_ancestor = data.frame(ancestor_concept_id = c(101,102,103,101),
      descendant_concept_id = c(101,102,103,102), min_levels_of_separation = c(0,0,0,1)))
  flat
}

test_that("optional legacy bridge carries frozen baselines through correlation and final upgrade", {
  flat <- optional_hierarchy_bridge_fixture()
  flat$comparisonSource <- CohortContrast:::captureComparisonSource(flat)
  snapshot <- data.table::copy(flat)
  baseline <- NULL
  local_mocked_bindings(automaticCorrelationCombineConcepts = function(data, ...) {
    expect_false(CohortContrast:::hasComparisonStudy(data))
    expect_null(data$comparisonSource)
    baseline <<- data.table::copy(data$config$hierarchyMappingState)
    expect_equal(baseline$nodes$ORIGINAL_TARGET_SUBJECT_COUNT[baseline$nodes$CONCEPT_ID == 101],10)
    CohortContrast:::combineSelectedConcepts("After correlation",101,c(101,103),-1,data,"correlation")
  })
  processed <- suppressWarnings(CohortContrast:::runOptionalWorkflowSteps(flat,cdm=NULL,
    runAutomaticHierarchyCombineConcepts=TRUE,
    automaticHierarchyCombineConceptsArgs=list(allowOnlyMinors=FALSE),
    runAutomaticCorrelationCombineConcepts=TRUE))$data
  expect_identical(flat,snapshot)
  expect_identical(processed$config$hierarchyMappingState,baseline)
  expect_false(CohortContrast:::hasComparisonStudy(processed))
  processed$comparisonSource <- CohortContrast:::captureComparisonSource(processed,complete=FALSE)
  upgraded <- CohortContrast:::ensureComparisonStudy(processed)
  expect_identical(upgraded$target$hierarchyMappingState,baseline)
  expect_null(upgraded$target$config$hierarchyMappingState)
  expect_null(upgraded$config$hierarchyMappingState)
  expect_true(all(vapply(upgraded$comparisons,function(branch)is.null(branch$config$hierarchyMappingState),logical(1))))
  expect_equal(unique(upgraded$target$data_patients$CONCEPT_ID),101)
  expect_equal(subset(upgraded$data_features,CONCEPT_ID==101)$TARGET_SUBJECT_COUNT,16)
  expect_setequal(upgraded$complementaryMappingTable$TYPE,c("hierarchy","correlation"))
  expect_equal(unique(upgraded$complementaryMappingTable$HERITAGE),"condition_occurrence")
  path <- tempfile("cc-optional-baseline-")
  on.exit(unlink(path,recursive=TRUE),add=TRUE)
  saveCohortContrastStudy(upgraded,path)
  loaded <- loadCohortContrastStudy(basename(path),dirname(path))
  expect_equal(loaded$target$hierarchyMappingState,baseline)
  expect_null(loaded$config$hierarchyMappingState)
  expect_equal(unique(loaded$target$data_patients$CONCEPT_ID),101)
})

test_that("scoped legacy combining updates canonical records in every named comparison", {
  flat <- optional_hierarchy_bridge_fixture()
  named <- CohortContrast:::ensureComparisonStudy(flat)
  extra <- comparison_fixture()$matched
  extra$data_patients$HERITAGE <- "condition_occurrence"
  named <- addComparison(named,"matched",comparatorData=extra)
  named <- automaticHierarchyCombineConcepts(named,allowOnlyMinors=FALSE)
  snapshot <- data.table::copy(named)
  combined <- suppressWarnings(CohortContrast:::combineSelectedConcepts(
    "After correlation",101,c(101,103),-1,named,"correlation"))
  expect_identical(named,snapshot)
  expect_equal(unique(combined$target$data_patients$CONCEPT_ID),101)
  expect_equal(length(unique(combined$target$data_patients$PERSON_ID)),16)
  expect_equal(length(unique(combined$comparisons$default$control$data_patients$PERSON_ID)),10)
  expect_equal(length(unique(combined$comparisons$matched$control$data_patients$PERSON_ID)),14)
  expect_true(all(vapply(combined$comparisons,function(branch)all(branch$data_features$CONCEPT_ID==101),logical(1))))
  expect_identical(combined$target$hierarchyMappingState,named$target$hierarchyMappingState)
})

test_that("scoped history rejects cross-domain legacy proposals without changing input", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target,"self",comparatorData=fixture$self)
  study <- applyConceptMapping(study,data.frame(CONCEPT_ID=103,NEW_CONCEPT_ID=101,
    NEW_CONCEPT_NAME="Concept 101",ABSTRACTION_LEVEL=-1,HERITAGE="condition_occurrence"))
  snapshot <- data.table::copy(study)
  expect_error(CohortContrast:::combineSelectedConcepts("Cross domain",101,c(101,102),-1,study,"correlation"),
    "ambiguous or cross-domain")
  expect_identical(study,snapshot)
})

test_that("seven-column wildcard history continues without incompatible row binding", {
  flat <- optional_hierarchy_bridge_fixture()
  flat <- applyConceptMapping(flat,data.frame(CONCEPT_ID=102,NEW_CONCEPT_ID=101,
    NEW_CONCEPT_NAME="Concept 101",ABSTRACTION_LEVEL=-1,TYPE="custom"))
  flat$complementaryMappingTable$HERITAGE <- NA_character_
  combined <- suppressWarnings(CohortContrast:::combineSelectedConcepts(
    "After correlation",101,c(101,103),-1,flat,"correlation"))
  expect_equal(unique(combined$data_patients$CONCEPT_ID),101)
  expect_true(all(is.na(combined$complementaryMappingTable$HERITAGE)))
  expect_equal(combined$data_features$TARGET_SUBJECT_COUNT,16)
})
