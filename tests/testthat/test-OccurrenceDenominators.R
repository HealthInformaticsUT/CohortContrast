test_that("occurrence recounts do not retain legacy tests with different cohort denominators", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  # Older extraction can retain several intervals for the same patient. The
  # legacy denominator counted intervals; new comparisons count actual patients.
  study$target$data_initial <- rbind(study$target$data_initial, study$target$data_initial)
  features <- study$comparisons$self$data_features
  features$TARGET_SUBJECT_PREVALENCE <- features$TARGET_SUBJECT_COUNT / 40
  features$CHI2Y_P_VALUE <- rep(.123, nrow(features))
  features$CHI2Y <- rep(FALSE, nrow(features))
  study$comparisons$self$data_features <- features

  first <- setOccurrenceMode(study, "first")
  row <- first$data_features[first$data_features$CONCEPT_ID == 101, , drop = FALSE]
  expected <- stats::prop.test(c(10, 2), c(20, 20), correct = TRUE)$p.value
  expect_equal(row$TARGET_SUBJECT_PREVALENCE, .5)
  expect_equal(row$CONTROL_SUBJECT_PREVALENCE, .1)
  expect_equal(row$CHI2Y_P_VALUE, expected)
  expect_identical(row$CHI2Y, expected < .05 / nrow(features))
  expect_equal(nrow(first$target$data_initial), 40L)
  expect_equal(length(unique(first$target$data_initial$SUBJECT_ID)), 20L)
  expect_identical(study$comparisons$self$data_features, features)
})
