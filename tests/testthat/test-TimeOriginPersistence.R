test_that("an anchored named study round-trips canonical and numbered timings", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- addComparison(study, "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:15))
  shifted <- setOccurrenceMode(setTimeOrigin(study, 90), 2)
  snapshot <- data.table::copy(shifted)
  path <- tempfile("cc-origin-persist-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(shifted, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_identical(shifted, snapshot)
  expect_equal(loaded$timeOriginDays, 90)
  expect_equal(loaded$target, shifted$target, ignore_attr = TRUE)
  expect_equal(loaded$data_patients, shifted$data_patients, ignore_attr = TRUE)
  expect_equal(loaded$data_features, shifted$data_features, ignore_attr = TRUE)
  expect_identical(loaded$occurrenceMode, "2")
  for (name in names(study$comparisons)) {
    expect_equal(loaded$comparisons[[name]]$control, shifted$comparisons[[name]]$control, ignore_attr = TRUE)
    for (mode in c("all", "first", "2")) {
      expect_equal(getDataFeatures(setOccurrenceMode(loaded, mode), name),
        getDataFeatures(setOccurrenceMode(shifted, mode), name))
    }
  }
  unshifted <- setOccurrenceMode(setTimeOrigin(loaded, 0), "all")
  expect_equal(unshifted$data_patients, study$data_patients, ignore_attr = TRUE)
  # A saved canonical control is already shifted and must not be shifted again.
  reused <- addComparison(loaded, "reused", comparatorData = loaded$comparisons$self$control)
  expect_equal(reused$comparisons$reused$control$data_patients,
    loaded$comparisons$self$control$data_patients, ignore_attr = TRUE)

  manifestFile <- file.path(path, "comparison_manifest.json")
  manifest <- jsonlite::fromJSON(manifestFile, simplifyVector = FALSE)
  expect_equal(manifest$time_origin_days, 90)
  manifest$time_origin_days <- 30
  jsonlite::write_json(manifest, manifestFile, auto_unbox = TRUE, null = "null")
  expect_error(loadCohortContrastStudy(basename(path), dirname(path)), "time.origin", ignore.case = TRUE)
  # A missing optional root declaration cannot hide conflicting sidecar tags.
  manifest$time_origin_days <- NULL
  jsonlite::write_json(manifest, manifestFile, auto_unbox = TRUE, null = "null")
  sidecarFile <- file.path(path, "occurrences", "first", "comparison_manifest.json")
  sidecar <- jsonlite::fromJSON(sidecarFile, simplifyVector = FALSE)
  sidecar$time_origin_days <- 30
  jsonlite::write_json(sidecar, sidecarFile, auto_unbox = TRUE, null = "null")
  expect_error(loadCohortContrastStudy(basename(path), dirname(path)), "time.origin", ignore.case = TRUE)
})

test_that("an anchored target-only study restores its timing metadata", {
  target <- setOccurrenceMode(setTimeOrigin(comparison_fixture()$target, -30), "first")
  path <- tempfile("cc-origin-target-only-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(target, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_length(loaded$comparisons, 0)
  expect_equal(loaded$timeOriginDays, -30)
  expect_equal(loaded$target, target$target, ignore_attr = TRUE)
  expect_equal(loaded$data_patients, target$data_patients, ignore_attr = TRUE)
  expect_equal(setTimeOrigin(loaded, 0)$data_patients,
    setOccurrenceMode(comparison_fixture()$target, "first")$data_patients, ignore_attr = TRUE)
})

test_that("summary bundles retain one origin across every comparison and occurrence", {
  local_mocked_bindings(precomputeSummaryLegacy = function(studyPath, outputPath, timeOriginDays, ...) {
    expect_equal(timeOriginDays, 90)
    config <- jsonlite::fromJSON(file.path(studyPath, "config.json"))
    expect_equal(config$timeOriginDays, 90)
    dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
    features <- nanoparquet::read_parquet(file.path(studyPath, "data_features.parquet"))
    columns <- intersect(c("CONCEPT_ID", "CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL", "OCCURRENCE"), names(features))
    nanoparquet::write_parquet(features[columns], file.path(outputPath, "concept_summaries.parquet"))
    metadata <- list(mode = "summary", export_status = list(state = "complete", outputs = list()))
    jsonlite::write_json(metadata, file.path(outputPath, "metadata.json"), auto_unbox = TRUE)
    list(outputPath = outputPath, files = list(concept_summaries = file.path(outputPath, "concept_summaries.parquet")),
      metadata = metadata, status = metadata$export_status)
  })
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- addComparison(study, "matched", comparatorData = fixture$matched)
  study <- setOccurrenceMode(setTimeOrigin(study, 90), 2)
  path <- tempfile("cc-origin-summary-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  result <- precomputeSummary(study, path, minCellCount = 5)
  summary <- readSummary(path)
  expect_equal(result$metadata$time_origin_days, 90)
  expect_equal(summary$timeOriginDays, 90)
  for (mode in c("all", "first", "2")) for (name in c("self", "matched")) {
    view <- setActiveComparison(setOccurrenceMode(summary, mode), name)
    expect_equal(view$timeOriginDays, 90)
    expect_equal(view$metadata$time_origin_days, 90)
  }
  expect_error(setTimeOrigin(summary, 30), "patient.level.*re.export", ignore.case = TRUE)
  metadataFile <- file.path(path, "occurrences", "first", "comparisons", "self", "metadata.json")
  metadata <- jsonlite::fromJSON(metadataFile, simplifyVector = FALSE)
  metadata$time_origin_days <- 30
  jsonlite::write_json(metadata, metadataFile, auto_unbox = TRUE)
  expect_error(readSummary(path), "time.origin", ignore.case = TRUE)
})
