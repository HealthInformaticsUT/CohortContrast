test_that("result printing is compact and counts distinct patients and concepts", {
  result <- structure(list(
    config = list(complName = "Example study"),
    data_initial = data.frame(
      COHORT_DEFINITION_ID = c(2, 2, 2, 1, 1),
      SUBJECT_ID = c("private-patient-a", "private-patient-a", "private-patient-b",
                     "private-patient-c", "private-patient-c")
    ),
    data_features = data.frame(
      CONCEPT_ID = c(101, 101, 102),
      CONCEPT_NAME = "Long feature name that should not be printed",
      HERITAGE = c("condition_occurrence", "condition_occurrence", "drug_exposure")
    ),
    selectedFeatureData = list(selectedFeatureIds = c(101, 101)),
    complementaryMappingTable = data.frame(CONCEPT_ID = 99, NEW_CONCEPT_ID = 101)
  ), class = "CohortContrastObject")

  output <- capture.output(returned <- withVisible(print(result)))
  expect_identical(returned$value, result)
  expect_false(returned$visible)
  expect_length(output, 5)
  expect_match(output[1], "Example study", fixed = TRUE)
  expect_match(output[2], "2 target, 1 control", fixed = TRUE)
  expect_match(output[3], "2 available, 1 selected", fixed = TRUE)
  expect_match(output[4], "condition_occurrence, drug_exposure", fixed = TRUE)
  expect_match(output[5], "Mapping rows: 1", fixed = TRUE)
  expect_false(any(grepl("private-patient|Long feature name", output)))

  result$data_initial$COHORT_DEFINITION_ID <- c("target", "target", "target", "control", "control")
  expect_match(capture.output(print(result))[2], "2 target, 1 control", fixed = TRUE)
})

test_that("result printing handles absent components and legacy selection", {
  result <- structure(list(), class = "CohortContrastObject")
  output <- capture.output(print(result))
  expect_match(output[1], "unnamed study", fixed = TRUE)
  expect_match(output[2], "unknown target, unknown control", fixed = TRUE)
  expect_match(output[3], "unknown available, unknown selected", fixed = TRUE)
  expect_match(output[4], "none recorded", fixed = TRUE)
  expect_match(output[5], "Mapping rows: 0", fixed = TRUE)

  result$config <- list(complName = NA_character_)
  result$trajectoryDataList <- list(selectedFeatures = data.frame(CONCEPT_ID = c(5, 5, 6)))
  expect_match(capture.output(print(result))[3], "2 selected", fixed = TRUE)
  result$trajectoryDataList <- list(selectedFeatureIds = numeric())
  expect_match(capture.output(print(result))[3], "0 selected", fixed = TRUE)
})
