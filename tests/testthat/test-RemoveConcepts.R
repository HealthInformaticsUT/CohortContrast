test_that("global removal keeps cohort denominators, test families and statistical evidence", {
  fixture <- comparison_fixture()
  original <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched)
  snapshot <- data.table::copy(original)
  result <- removeConcepts(original, 101, "Z test FALSE", sourceComparison = "self")
  expect_identical(original, snapshot)
  expect_identical(result$target$data_initial, original$target$data_initial)
  expect_false(101 %in% result$target$data_patients$CONCEPT_ID)
  for (name in names(original$comparisons)) {
    expect_identical(result$comparisons[[name]]$control$data_initial, original$comparisons[[name]]$control$data_initial)
    expect_false(101 %in% result$comparisons[[name]]$control$data_patients$CONCEPT_ID)
    expect_false(101 %in% result$comparisons[[name]]$data_features$CONCEPT_ID)
    expect_false(101 %in% result$comparisons[[name]]$selectedFeatureData$selectedFeatureIds)
    expect_identical(result$comparisons[[name]]$testedConcepts, original$comparisons[[name]]$testedConcepts)
    expected <- subset(original$comparisons[[name]]$data_features, CONCEPT_ID != 101)
    expect_identical(result$comparisons[[name]]$data_features, expected)
  }
  expect_identical(result$concept_log$reason, "Z test FALSE")
  expect_identical(result$concept_log$sourceComparison, "self")
  expect_match(result$concept_log$evidence, "CHI2Y_P_VALUE")
  expect_false(grepl("PERSON_ID|TIME_TO_EVENT", result$concept_log$evidence))
  expect_gt(result$revision, original$revision)
  later <- addComparison(result, "again", comparatorData = fixture$self)
  expect_false(101 %in% later$data_patients$CONCEPT_ID)
  expect_false(101 %in% later$data_features$CONCEPT_ID)
})

test_that("removal filters keys explicitly and rejects unavailable concepts", {
  fixture <- comparison_fixture()
  original <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  expect_error(removeConcepts(original, 101, ""), "reason")
  expect_error(removeConcepts(original, NA, "reason"), "conceptIds")
  expect_error(removeConcepts(original, 999, "reason"), "No retained concept")
  expect_error(removeConcepts(original, 101, "reason", heritage = "not-a-domain"), "No retained concept")
  expect_error(removeConcepts(original, 101, "reason", sourceComparison = "absent"), "Unknown sourceComparison")
  result <- removeConcepts(original, 103, "Exclude singleton", abstractionLevel = -1,
    heritage = "condition_occurrence")
  expect_true("t20" %in% result$target$data_initial$SUBJECT_ID)
  expect_false("t20" %in% result$target$data_patients$PERSON_ID)
  expect_error(removeConcepts(result, 103, "again"), "No retained concept")
})

test_that("removing every event preserves empty comparison tables and all patients", {
  fixture <- comparison_fixture()
  original <- addComparison(fixture$target, "self", comparatorData = fixture$self,
    targetIds = paste0("t", 1:5))
  removed <- removeConcepts(original, c(101, 102, 103), "Excluded from analysis")
  expect_equal(nrow(removed$target$data_patients), 0)
  expect_equal(nrow(removed$data_features), 0)
  expect_equal(nrow(removed$target$data_initial), 20)
  expect_equal(length(removed$comparisons$self$selectedFeatureData$selectedFeatureIds), 0)
  expect_equal(nrow(subset(removed$data_initial, COHORT_DEFINITION_ID == "target")), 5)
  later <- addComparison(removed, "later", comparatorData = fixture$matched)
  expect_equal(nrow(later$data_patients), 0)
  expect_equal(nrow(later$data_features), 0)
  expect_equal(nrow(later$data_initial), 40)
})

test_that("removal selections use each comparison's explicit target membership", {
  fixture <- comparison_fixture()
  fixture$target$target$config$topK <- 3
  original <- addComparison(fixture$target, "self", comparatorData = fixture$self,
    targetIds = paste0("t", 1:5), runChi2YTests = FALSE, runLogitTests = FALSE)
  removed <- removeConcepts(original, 102, "Not relevant")
  expect_false("Concept 103" %in% removed$comparisons$self$selectedFeatureData$selectedFeatureNames)
  expect_identical(removed$comparisons$self$targetIds, original$comparisons$self$targetIds)
})
