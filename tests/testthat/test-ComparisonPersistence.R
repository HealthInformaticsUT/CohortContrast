test_that("named patient comparisons and shared target evidence round-trip independently", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- addComparison(study, "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:15))
  study <- removeConcepts(study, 103, "Remove nonclinical marker", sourceComparison = "self")
  study <- setActiveComparison(study, "self")
  before <- data.table::copy(study)
  path <- tempfile("cc-comparison-persist-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(study, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_identical(study, before)
  expect_named(loaded$comparisons, c("self", "matched"))
  expect_identical(loaded$activeComparison, "self")
  expect_equal(loaded$target, study$target, ignore_attr = TRUE)
  expect_equal(loaded$concept_log, study$concept_log, ignore_attr = TRUE)
  for (name in names(study$comparisons)) {
    expect_equal(loaded$comparisons[[name]]$data_features, study$comparisons[[name]]$data_features, ignore_attr = TRUE)
    expect_equal(loaded$comparisons[[name]]$control, study$comparisons[[name]]$control, ignore_attr = TRUE)
    expect_equal(loaded$comparisons[[name]]$testedConcepts, study$comparisons[[name]]$testedConcepts, ignore_attr = TRUE)
    expect_equal(loaded$comparisons[[name]]$targetIds, study$comparisons[[name]]$targetIds)
    expect_false(file.exists(file.path(path, "comparisons", name, "comparison_manifest.json")))
  }
  expect_equal(loaded$data_features, loaded$comparisons$self$data_features)
  expect_equal(setActiveComparison(loaded, "matched")$data_features, study$comparisons$matched$data_features)
  expect_true(file.exists(file.path(path, "target", "data_patients.parquet")))
})

test_that("target-only studies survive save and load before adding controls", {
  target <- comparison_fixture()$target
  target$data_features <- targetComparisonFeatures(target$target)
  path <- tempfile("cc-target-only-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(target, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_length(loaded$comparisons, 0)
  expect_null(loaded$activeComparison)
  expect_equal(loaded$target, target$target, ignore_attr = TRUE)
  expect_equal(loaded$data_patients, target$data_patients, ignore_attr = TRUE)
  expect_equal(loaded$data_features, target$data_features, ignore_attr = TRUE)
  expect_equal(loaded$data_features$TARGET_SUBJECT_COUNT, c(10L, 11L, 1L))
  expect_true(all(is.na(loaded$data_features$CHI2Y)))
  expect_true(all(is.na(loaded$data_features$CONTROL_SUBJECT_COUNT)))
  expect_false(file.exists(file.path(path, "data_patients.parquet")))
})

test_that("manifest traversal, duplicate names and symlink branches are rejected", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  path <- tempfile("cc-manifest-validation-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(study, path)
  file <- file.path(path, "comparison_manifest.json")
  original <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  invalid <- original
  invalid$comparisons[[1]]$path <- "../outside"
  jsonlite::write_json(invalid, file, auto_unbox = TRUE)
  expect_error(loadCohortContrastStudy(basename(path), dirname(path)), "Unsafe comparison path")
  invalid <- original
  invalid$comparisons <- rep(invalid$comparisons, 2)
  jsonlite::write_json(invalid, file, auto_unbox = TRUE)
  expect_error(loadCohortContrastStudy(basename(path), dirname(path)), "Duplicate comparison")
  jsonlite::write_json(original, file, auto_unbox = TRUE)
  branch <- file.path(path, "comparisons", "self")
  renamed <- file.path(path, "saved-self")
  expect_true(file.rename(branch, renamed))
  if (isTRUE(file.symlink(renamed, branch))) {
    expect_error(loadCohortContrastStudy(basename(path), dirname(path)), "symbolic links")
  }
})

test_that("control-only feature timing preserves explicit NULL elements", {
  fixture <- comparison_fixture()
  extra <- fixture$self$data_patients[1, , drop = FALSE]
  extra$CONCEPT_ID <- 999
  extra$CONCEPT_NAME <- "Control only"
  fixture$self$data_patients <- rbind(fixture$self$data_patients, extra)
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  path <- tempfile("cc-null-timing-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(study, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_equal(loaded$comparisons$self$data_features, study$comparisons$self$data_features, ignore_attr = TRUE)
  expect_null(loaded$data_features$TIME_TO_EVENT[[which(loaded$data_features$CONCEPT_ID == 999)]])
})
