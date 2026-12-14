test_that("mapping changes every branch atomically using one global domain and history", {
  fixture <- comparison_fixture()
  original <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched)
  snapshot <- data.table::copy(original)
  mapping <- data.frame(CONCEPT_ID = c(101, 102), NEW_CONCEPT_ID = 900,
    NEW_CONCEPT_NAME = "Merged condition")
  result <- applyConceptMapping(original, mapping)
  expect_identical(original, snapshot)
  expect_false(any(result$target$data_patients$CONCEPT_ID %in% c(101, 102)))
  expect_equal(subset(getDataFeatures(result, "self"), CONCEPT_ID == 900)$TARGET_SUBJECT_COUNT, 15)
  expect_equal(subset(getDataFeatures(result, "self"), CONCEPT_ID == 900)$CONTROL_SUBJECT_COUNT, 10)
  expect_equal(subset(getDataFeatures(result, "matched"), CONCEPT_ID == 900)$CONTROL_SUBJECT_COUNT, 14)
  domains <- unique(c(result$target$data_patients$HERITAGE[result$target$data_patients$CONCEPT_ID == 900],
    unlist(lapply(result$comparisons, function(branch) branch$control$data_patients$HERITAGE[branch$control$data_patients$CONCEPT_ID == 900]))))
  expect_length(domains, 1)
  expect_equal(nrow(result$complementaryMappingTable), 2)
  expect_false(any(unlist(subset(getDataFeatures(result), CONCEPT_ID == 900)$TIME_TO_EVENT) >= 999))
  after <- addComparison(result, "later", comparatorData = fixture$self)
  expect_false(any(after$data_patients$CONCEPT_ID %in% c(101, 102)))
  expect_equal(subset(after$data_features, CONCEPT_ID == 900)$CONTROL_SUBJECT_COUNT, 10)
  expect_identical(after$complementaryMappingTable, result$complementaryMappingTable)
})

test_that("mapping preserves removals and empty mappings remain exact no-ops", {
  fixture <- comparison_fixture()
  result <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  removed <- removeConcepts(result, 103, "Not relevant", sourceComparison = "self")
  snapshot <- data.table::copy(removed)
  expect_error(applyConceptMapping(removed, data.frame(CONCEPT_ID = 101,
    NEW_CONCEPT_ID = 103, NEW_CONCEPT_NAME = "Removed destination")), "removed concept")
  expect_identical(removed, snapshot)
  mapped <- applyConceptMapping(removed, data.frame(CONCEPT_ID = 101,
    NEW_CONCEPT_ID = 900, NEW_CONCEPT_NAME = "Renamed"))
  expect_identical(mapped$concept_log, removed$concept_log)
  expect_false(103 %in% mapped$data_patients$CONCEPT_ID)
  expect_identical(applyConceptMapping(mapped, data.frame(CONCEPT_ID = numeric(),
    NEW_CONCEPT_ID = numeric(), NEW_CONCEPT_NAME = character())), mapped)
})

test_that("a prepared target can be mapped before its first comparison", {
  fixture <- comparison_fixture()
  mapped <- applyConceptMapping(fixture$target, data.frame(CONCEPT_ID = c(101, 102),
    NEW_CONCEPT_ID = 900, NEW_CONCEPT_NAME = "Combined"))
  expect_length(mapped$comparisons, 0)
  expect_false(any(mapped$data_features$CONCEPT_ID %in% c(101, 102)))
  expect_equal(subset(mapped$data_features, CONCEPT_ID == 900)$TARGET_SUBJECT_COUNT, 15)
  result <- addComparison(mapped, "self", comparatorData = fixture$self)
  expect_equal(subset(result$data_features, CONCEPT_ID == 900)$CONTROL_SUBJECT_COUNT, 10)
})

test_that("legacy upgrades preserve inferred test settings during study-wide mapping", {
  fixture <- comparison_fixture()
  original <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  legacy <- CohortContrast:::comparisonAsLegacy(original, "self")
  legacy$config[c("runChi2YTests", "runLogitTests")] <- NULL
  mapping <- data.frame(CONCEPT_ID = 101, NEW_CONCEPT_ID = 900,
    NEW_CONCEPT_NAME = "Renamed condition")

  study <- CohortContrast:::ensureComparisonStudy(legacy)
  expect_true(study$comparisons$default$config$runChi2YTests)
  expect_true(study$comparisons$default$config$runLogitTests)
  mapped <- applyConceptMapping(study, mapping)
  expected <- applyConceptMapping(legacy, mapping)
  columns <- c("CONCEPT_ID", "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE")
  expect_equal(mapped$data_features[columns], expected$data_features[columns])
  expect_true(any(is.finite(mapped$data_features$CHI2Y_P_VALUE)))

  legacy$config$runChi2YTests <- FALSE
  legacy$config$runLogitTests <- FALSE
  disabled <- applyConceptMapping(CohortContrast:::ensureComparisonStudy(legacy), mapping)
  expect_false(disabled$comparisons$default$config$runChi2YTests)
  expect_true(all(is.na(disabled$data_features$CHI2Y_P_VALUE)))
})
