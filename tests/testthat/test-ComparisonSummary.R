comparison_summary_stub <- function(studyPath, outputPath, ...) {
  dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
  features <- nanoparquet::read_parquet(file.path(studyPath, "data_features.parquet"))
  summary <- features[c("CONCEPT_ID", "CONCEPT_NAME", "HERITAGE")]
  summary$patient_count <- 10L
  summary$time_median <- 2
  nanoparquet::write_parquet(summary, file.path(outputPath, "concept_summaries.parquet"))
  metadata <- list(mode = "summary", study_name = basename(outputPath), export_status = list(state = "complete", outputs = list()))
  jsonlite::write_json(metadata, file.path(outputPath, "metadata.json"), auto_unbox = TRUE)
  list(outputPath = outputPath, files = list(concept_summaries = file.path(outputPath, "concept_summaries.parquet"),
    metadata = file.path(outputPath, "metadata.json")), metadata = metadata, status = metadata$export_status)
}

test_that("all comparison summaries expose independent safe statistics and concept-only decisions", {
  local_mocked_bindings(precomputeSummaryLegacy = comparison_summary_stub)
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- addComparison(study, "matched", comparatorData = fixture$matched)
  study <- removeConcepts(study, 103, "Remove marker", sourceComparison = "self")
  study$concept_log$evidence <- '{"PERSON_ID":"private","TIME_TO_EVENT":[3,4]}'
  path <- tempfile("cc-all-summary-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  result <- precomputeSummary(study, path, minCellCount = 5)
  summary <- readSummary(path)
  expect_named(summary$comparisons, c("self", "matched"))
  expect_identical(summary$activeComparison, "matched")
  expect_identical(summary$metadata$study_name, basename(path))
  expect_identical(summary$metadata$active_comparison, "matched")
  self <- getDataFeatures(summary, "self")
  matched <- getDataFeatures(summary, "matched")
  expect_true(all(is.na(self[self$CONCEPT_ID == 101, c("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "CHI2Y", "CHI2Y_P_VALUE")])))
  expect_equal(matched$CONTROL_SUBJECT_COUNT[matched$CONCEPT_ID == 101], 10)
  expect_equal(getDataFeatures(setActiveComparison(summary, "self"))$comparison, rep("self", nrow(self)))
  expect_equal(summary$concept_log$reason, "Remove marker")
  expect_equal(summary$concept_log$sourceComparison, "self")
  expect_false("evidence" %in% names(summary$concept_log))
  for (file in list.files(path, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE)) {
    expect_false(any(c("PERSON_ID", "SUBJECT_ID", "TIME_TO_EVENT", "evidence") %in% names(nanoparquet::read_parquet(file))))
  }
  expect_true(all(file.exists(unlist(result$files))))
  expect_false(any(grepl("staging", unlist(result$comparisons$matched$files), fixed = TRUE)))
  study$comparisons$self <- NULL
  precomputeSummary(study, path, minCellCount = 5)
  expect_false(dir.exists(file.path(path, "comparisons", "self")))
  expect_named(readSummary(path)$comparisons, "matched")
})

test_that("failed branch exports preserve the previous complete summary", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  path <- tempfile("cc-summary-failure-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  local_mocked_bindings(precomputeSummaryLegacy = comparison_summary_stub)
  precomputeSummary(study, path)
  files <- list.files(path, recursive = TRUE, full.names = TRUE)
  hashes <- tools::md5sum(files)
  local_mocked_bindings(precomputeSummaryLegacy = function(...) stop("branch export failed"))
  expect_error(precomputeSummary(study, path), "branch export failed")
  expect_identical(tools::md5sum(files), hashes)
  writeLines("private", file.path(path, "private.csv"))
  expect_error(precomputeSummary(study, path), "unrecognised files")
  expect_true(file.exists(file.path(path, "private.csv")))
})

test_that("summary plot comparison selection stages the selected branch", {
  local_mocked_bindings(precomputeSummaryLegacy = comparison_summary_stub)
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- addComparison(study, "matched", comparatorData = fixture$matched)
  path <- tempfile("cc-summary-plot-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  precomputeSummary(study, path)
  summary <- readSummary(path)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() {
    selected <- parent.frame()$study
    seen$name <- selected$comparison
    seen$control <- selected$data_features$CONTROL_SUBJECT_COUNT
    stop("selected branch inspected")
  })
  expect_error(createViewerCompositePlot(summary, comparison = "self"), "selected branch inspected")
  expect_identical(seen$name, "self")
  expect_equal(seen$control, study$comparisons$self$data_features$CONTROL_SUBJECT_COUNT)
  expect_error(createViewerCompositePlot(summary, comparison = "absent"), "Unknown comparison")
})

test_that("empty comparison summaries remain readable after every concept is removed", {
  emptyExport <- function(studyPath, outputPath, ...) {
    dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
    metadata <- list(mode = "summary", export_status = list(state = "complete", outputs = list()))
    jsonlite::write_json(metadata, file.path(outputPath, "metadata.json"), auto_unbox = TRUE)
    list(outputPath = outputPath, files = list(metadata = file.path(outputPath, "metadata.json")),
         metadata = metadata, status = metadata$export_status)
  }
  local_mocked_bindings(precomputeSummaryLegacy = emptyExport)
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- removeConcepts(study, c(101,102,103), "Clear the displayed concepts")
  path <- tempfile("cc-empty-comparison-summary-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  precomputeSummary(study, path, minCellCount = 5)
  summary <- readSummary(path)
  expect_named(summary$comparisons, "self")
  expect_equal(nrow(summary$tables$concept_summaries), 0L)
  expect_equal(nrow(summary$tables$first_occurrence_summaries), 0L)
  expect_equal(nrow(getDataFeatures(summary)), 0L)
  expect_equal(nrow(summary$concept_log), 3L)
  expect_equal(summary$metadata$demographics$target_patients, 20L)
  expect_equal(summary$metadata$demographics$control_patients, 20L)
})

test_that("small cohort sizes and subset denominators are not published as actual counts", {
  local_mocked_bindings(precomputeSummaryLegacy = comparison_summary_stub)
  fixture <- comparison_fixture()
  control <- fixture$self
  ids <- control$data_initial$SUBJECT_ID[1:3]
  control$data_initial <- control$data_initial[1:3, , drop = FALSE]
  control$data_patients <- control$data_patients[control$data_patients$PERSON_ID %in% ids, , drop = FALSE]
  control$data_person <- control$data_person[control$data_person$PERSON_ID %in% ids, , drop = FALSE]
  study <- addComparison(fixture$target, "tiny", comparatorData = control,
                         targetIds = paste0("t", 1:3), runChi2YTests = FALSE, runLogitTests = FALSE)
  path <- tempfile("cc-small-cohort-summary-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  precomputeSummary(study, path, minCellCount = 5)
  summary <- readSummary(path)
  expect_null(summary$metadata$demographics$target_patients)
  expect_null(summary$metadata$demographics$control_patients)
  expect_null(summary$comparisons$tiny$metadata$demographics$target_patients)
  expect_null(summary$comparisons$tiny$metadata$demographics$control_patients)
  stats <- getDataFeatures(summary)
  expect_true(all(is.na(stats$TARGET_SUBJECT_COUNT)))
  expect_true(all(is.na(stats$CONTROL_SUBJECT_COUNT)))
})

test_that("empty in-memory patient and summary plots stage typed tables and selected identity", {
  local_mocked_bindings(precomputeSummaryLegacy = function(studyPath, outputPath, ...) {
    dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
    metadata <- list(mode = "summary", export_status = list(state = "complete", outputs = list()))
    jsonlite::write_json(metadata, file.path(outputPath, "metadata.json"), auto_unbox = TRUE)
    list(outputPath = outputPath, files = list(metadata = file.path(outputPath, "metadata.json")),
         metadata = metadata, status = metadata$export_status)
  })
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- removeConcepts(study, c(101,102,103), "Clear the displayed concepts")
  path <- tempfile("cc-empty-plot-staging-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  precomputeSummary(study, path)
  summary <- readSummary(path)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() {
    folder <- parent.frame()$studyPath
    seen$metadata <- jsonlite::fromJSON(file.path(folder, "metadata.json"))
    seen$tables <- lapply(list.files(folder, pattern = "\\.parquet$", full.names = TRUE), nanoparquet::read_parquet)
    seen$names <- list.files(folder)
    stop("empty staging inspected")
  })
  for (input in list(study, summary)) {
    expect_error(createViewerCompositePlot(input, comparison = "self"), "empty staging inspected")
    expect_identical(seen$metadata$comparison_name, "self")
    expect_true(any(vapply(seen$tables, nrow, integer(1)) == 0L))
  }
  expect_true("data_features_summary.parquet" %in% seen$names)
  expect_error(createViewerCompositePlot(fixture$target), "addComparison", fixed = TRUE)
})
