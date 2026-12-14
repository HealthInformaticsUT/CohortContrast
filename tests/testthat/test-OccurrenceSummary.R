occurrence_summary_stub <- function(studyPath, outputPath, ...) {
  dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
  features <- nanoparquet::read_parquet(file.path(studyPath, "data_features.parquet"))
  patients <- CohortContrast:::readStudyParquetComponent(studyPath, "data_patients")
  summary <- features[c("CONCEPT_ID", "CONCEPT_NAME", "HERITAGE")]
  summary$patient_count <- rep(10L, nrow(summary))
  target <- patients[patients$COHORT_DEFINITION_ID == "target", , drop = FALSE]
  summary$time_median <- vapply(summary$CONCEPT_ID, function(id) {
    times <- unlist(target$TIME_TO_EVENT[target$CONCEPT_ID == id])
    if (length(times)) stats::median(times) else NA_real_
  }, numeric(1))
  CohortContrast:::writeComparisonTable(summary, file.path(outputPath, "concept_summaries.parquet"))
  metadata <- list(mode = "summary", study_name = basename(outputPath),
    export_status = list(state = "complete", outputs = list()))
  jsonlite::write_json(metadata, file.path(outputPath, "metadata.json"), auto_unbox = TRUE)
  list(outputPath = outputPath, files = list(concept_summaries = file.path(outputPath, "concept_summaries.parquet"),
    metadata = file.path(outputPath, "metadata.json")), metadata = metadata, status = metadata$export_status)
}

test_that("summary bundles save every applicable occurrence analysis without patient data", {
  local_mocked_bindings(precomputeSummaryLegacy = occurrence_summary_stub)
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched)
  path <- tempfile("cc-occurrence-summary-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  exported <- precomputeSummary(study, path, minCellCount = 0)
  summary <- readSummary(path)
  expect_named(summary$occurrenceViews, c("all", "first", "2"))
  expect_identical(summary$occurrenceMode, "all")
  expect_identical(summary$activeComparison, "matched")
  expect_named(exported$occurrenceViews, c("all", "first", "2"))
  expect_true(all(file.exists(unlist(exported$files))))
  selected <- setOccurrenceMode(setActiveComparison(summary, "self"), "first")
  expect_identical(selected$activeComparison, "self")
  expect_identical(selected$occurrenceMode, "first")
  expect_identical(selected$metadata$study_name, basename(path))
  expect_true(all(getDataFeatures(selected)$OCCURRENCE == 1L))
  expect_true(all(is.na(getDataFeatures(summary)$OCCURRENCE)))
  expect_equal(selected$tables$concept_summaries$time_median, c(0, 0, 0))
  expect_equal(summary$tables$concept_summaries$time_median, c(1.5, 1.5, 1.5))
  expect_equal(getDataFeatures(setOccurrenceMode(selected, "all"))$TARGET_SUBJECT_COUNT,
    getDataFeatures(setActiveComparison(summary, "self"))$TARGET_SUBJECT_COUNT)
  manifest <- jsonlite::fromJSON(file.path(path, "comparison_manifest.json"), simplifyVector = FALSE)
  expect_identical(manifest$occurrence_views, list(all = "occurrences/all", first = "occurrences/first", `2` = "occurrences/2"))
  for (mode in c("all", "first", "2")) {
    sidecar <- jsonlite::fromJSON(file.path(path, "occurrences", mode, "comparison_manifest.json"), simplifyVector = FALSE)
    expect_null(sidecar$occurrence_views)
    expect_identical(sidecar$occurrence_mode, mode)
  }
  for (file in list.files(path, recursive = TRUE, pattern = "\\.parquet$", full.names = TRUE)) {
    expect_false(any(c("PERSON_ID", "SUBJECT_ID", "TIME_TO_EVENT", "evidence") %in%
      names(nanoparquet::read_parquet(file))))
  }
})

test_that("occurrence summaries validate fixed paths and reject unsupported legacy switching", {
  local_mocked_bindings(precomputeSummaryLegacy = occurrence_summary_stub)
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  path <- tempfile("cc-occurrence-validation-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  precomputeSummary(study, path)
  manifestFile <- file.path(path, "comparison_manifest.json")
  original <- jsonlite::fromJSON(manifestFile, simplifyVector = FALSE)
  invalid <- original
  invalid$occurrence_views$first <- "../outside"
  jsonlite::write_json(invalid, manifestFile, auto_unbox = TRUE)
  expect_error(readSummary(path), "Unsafe occurrence path")
  legacy <- original
  legacy$occurrence_views <- NULL
  jsonlite::write_json(legacy, manifestFile, auto_unbox = TRUE)
  summary <- readSummary(path)
  expect_error(setOccurrenceMode(summary, "first"), "Re-export")
  expect_no_error(setOccurrenceMode(summary, "all"))
  jsonlite::write_json(original, manifestFile, auto_unbox = TRUE)
  first <- file.path(path, "occurrences", "first")
  renamed <- file.path(path, "saved-first")
  expect_true(file.rename(first, renamed))
  if (isTRUE(file.symlink(renamed, first))) expect_error(readSummary(path), "symbolic links")
})


test_that("Nth summary features match R including zero support and subset denominators", {
  local_mocked_bindings(precomputeSummaryLegacy = occurrence_summary_stub)
  fixture <- comparison_fixture()
  fixture$target$target$data_patients$TIME_TO_EVENT[[1L]] <- c(0,0,3,7)
  study <- addComparison(fixture$target, "subset", comparatorData = fixture$self,
    targetIds = paste0("t",1:5))
  path <- tempfile("cc-nth-summary-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  exported <- precomputeSummary(setOccurrenceMode(study,2L), path, minCellCount = 0)
  loaded <- readSummary(path)
  expect_named(loaded$occurrenceViews, c("all","first","2","3"))
  expect_identical(loaded$occurrenceMode,"2")
  expectedSecond <- CohortContrast:::comparisonFeatureSummary(
    CohortContrast:::comparisonAsLegacy(setOccurrenceMode(study,2L),"subset"),0)
  expectedSecond$comparison <- "subset"
  expect_equal(getDataFeatures(loaded), expectedSecond, ignore_attr = TRUE)
  third <- setOccurrenceMode(loaded,3L)
  actual <- getDataFeatures(third)
  expected <- getDataFeatures(setOccurrenceMode(study,3L))
  expect_equal(actual$TARGET_SUBJECT_COUNT, expected$TARGET_SUBJECT_COUNT)
  expect_equal(actual$TARGET_SUBJECT_PREVALENCE, expected$TARGET_SUBJECT_PREVALENCE)
  expect_true(any(actual$TARGET_SUBJECT_COUNT == 0L))
  expect_true(all(actual$OCCURRENCE == 3L))
  expect_error(setOccurrenceMode(loaded,10L),"Re-export")
  expect_true(all(file.exists(unlist(exported$files))))
  sidecar <- file.path(path,"occurrences","3","comparisons","subset","data_features_summary.parquet")
  invalid <- nanoparquet::read_parquet(sidecar)
  invalid$OCCURRENCE <- 2L
  nanoparquet::write_parquet(invalid,sidecar)
  expect_error(readSummary(path),"match.*mode")
})
