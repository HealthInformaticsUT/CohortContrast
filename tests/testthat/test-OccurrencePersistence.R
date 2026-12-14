test_that("first-occurrence patient saves retain canonical control and target records", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- addComparison(study, "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:15))
  original <- data.table::copy(study)
  first <- setOccurrenceMode(study, "first")
  path <- tempfile("cc-first-patient-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(first, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_identical(study, original)
  expect_identical(loaded$occurrenceMode, "first")
  expect_equal(loaded$target$data_patients, first$target$data_patients, ignore_attr = TRUE)
  expect_true(all(lengths(loaded$data_patients$TIME_TO_EVENT) == 1L))
  for (name in names(study$comparisons)) {
    expect_true(file.exists(file.path(path, "comparisons", name, "control_data_patients.parquet")))
    expect_equal(loaded$comparisons[[name]]$control$data_patients,
      first$comparisons[[name]]$control$data_patients, ignore_attr = TRUE)
    expect_equal(loaded$comparisons[[name]]$targetIds, first$comparisons[[name]]$targetIds)
  }
  restored <- setOccurrenceMode(loaded, "all")
  expect_true(all(lengths(restored$data_patients$TIME_TO_EVENT) == 2L))
  expect_equal(getDataFeatures(restored)$TARGET_SUBJECT_COUNT, getDataFeatures(study)$TARGET_SUBJECT_COUNT)
  expect_true(all(is.na(getDataFeatures(restored)$OCCURRENCE)))
})

test_that("older patient comparison formats fall back only when all records are available", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  path <- tempfile("cc-old-occurrence-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(study, path)
  manifestFile <- file.path(path, "comparison_manifest.json")
  manifest <- jsonlite::fromJSON(manifestFile, simplifyVector = FALSE)
  manifest$occurrence_mode <- NULL
  manifest$occurrence_views <- NULL
  manifest$occurrence_view_type <- NULL
  jsonlite::write_json(manifest, manifestFile, auto_unbox = TRUE, null = "null")
  unlink(file.path(path, "comparisons", "self", "control_data_patients.parquet"))
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_identical(loaded$occurrenceMode, "all")
  expect_true(all(lengths(loaded$comparisons$self$control$data_patients$TIME_TO_EVENT) == 2L))
  manifest$occurrence_mode <- "first"
  jsonlite::write_json(manifest, manifestFile, auto_unbox = TRUE, null = "null")
  expect_error(loadCohortContrastStudy(basename(path), dirname(path)), "missing canonical control")
})

test_that("target-only first-occurrence saves restore the projection and retain raw evidence", {
  target <- comparison_fixture()$target
  canonical <- data.table::copy(target$target$data_patients)
  first <- setOccurrenceMode(target, "first")
  path <- tempfile("cc-first-target-only-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(first, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_length(loaded$comparisons, 0)
  expect_identical(loaded$occurrenceMode, "first")
  expect_true(all(lengths(loaded$data_patients$TIME_TO_EVENT) == 1L))
  expect_true(all(loaded$data_features$OCCURRENCE == 1L))
  expect_equal(loaded$target$data_patients, canonical, ignore_attr = TRUE)
  restored <- setOccurrenceMode(loaded, "all")
  expect_true(all(lengths(restored$data_patients$TIME_TO_EVENT) == 2L))
  expect_equal(restored$target$data_patients, canonical, ignore_attr = TRUE)
})


test_that("patient occurrence sidecars contain exact features without raw-table duplication", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target,"self",comparatorData = fixture$self,
    targetIds = paste0("t",1:5))
  original <- data.table::copy(study)
  path <- tempfile("cc-occurrence-features-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(setOccurrenceMode(study,2L),path)
  manifest <- CohortContrast:::readComparisonManifest(path,"patient")
  expect_identical(manifest$occurrence_view_type,"features")
  expect_named(manifest$occurrence_views,c("all","first","2"))
  expect_identical(study,original)
  expect_false(any(grepl("data_patients|data_initial|data_person",list.files(
    file.path(path,"occurrences"),recursive = TRUE))))
  for (mode in names(manifest$occurrence_views)) {
    folder <- file.path(path,"occurrences",mode,"comparisons","self")
    saved <- CohortContrast:::readStudyParquetComponent(folder,"data_features")
    expected <- getDataFeatures(setOccurrenceMode(study,mode))
    expect_equal(saved,expected[setdiff(names(expected),"comparison")],ignore_attr = TRUE)
    expect_true(file.exists(file.path(folder,"selected_features.parquet")))
  }
  state <- CohortContrast:::readComparisonState(file.path(path,"comparisons","self","comparison_state.json"))
  expect_null(state$occurrenceBaseFeatures)
  loaded <- loadCohortContrastStudy(basename(path),dirname(path))
  expect_equal(getDataFeatures(setOccurrenceMode(loaded,NA)),getDataFeatures(setOccurrenceMode(study,NA)))
  featurePath <- file.path(path,"occurrences","2","comparisons","self","data_features.parquet")
  broken <- nanoparquet::read_parquet(featurePath)
  broken$OCCURRENCE <- 3L
  nanoparquet::write_parquet(broken,featurePath)
  expect_error(loadCohortContrastStudy(basename(path),dirname(path)),"match.*mode")
})
