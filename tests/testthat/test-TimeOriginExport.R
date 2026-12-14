test_that("plot export retains the fixed origin and already shifted patient times", {
  fixture <- comparison_fixture()
  study <- setOccurrenceMode(setTimeOrigin(addComparison(fixture$target, "self", comparatorData = fixture$self), 90), 2)
  snapshot <- data.table::copy(study)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() {
    frame <- parent.frame()
    seen$patients <- nanoparquet::read_parquet(file.path(frame$studyPath, "data_patients.parquet"))
    seen$metadata <- jsonlite::fromJSON(file.path(frame$studyPath, "metadata.json"))
    stop("origin staging inspected", call. = FALSE)
  })
  expect_error(createViewerCompositePlot(study), "origin staging inspected", fixed = TRUE)
  expected <- CohortContrast:::comparisonAsLegacy(study, "self")$data_patients
  expect_equal(seen$patients$TIME_TO_EVENT, vapply(expected$TIME_TO_EVENT, function(times) {
    as.character(jsonlite::toJSON(times, auto_unbox = FALSE, na = "null"))
  }, character(1)))
  expect_equal(seen$metadata$time_origin_days, 90)
  expect_identical(seen$metadata$occurrence_mode, "2")
  expect_identical(seen$metadata$comparison_name, "self")
  expect_identical(study, snapshot)
})

test_that("patient and summary CLI configs report recorded origins without changing their times", {
  scripts <- tempfile("cc-origin-cli-")
  dir.create(scripts)
  file.create(file.path(scripts, "export_viewer_composite.py"))
  on.exit(unlink(scripts, recursive = TRUE), add = TRUE)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() scripts)
  local_mocked_bindings(system2 = function(command, args, ...) {
    configPath <- substring(args[[2L]], 2L, nchar(args[[2L]]) - 1L)
    seen$config <- jsonlite::fromJSON(configPath)
    seen$metadata <- if (file.exists(file.path(seen$config$study_path, "metadata.json"))) {
      jsonlite::fromJSON(file.path(seen$config$study_path, "metadata.json"))
    } else list()
    tableName <- if (file.exists(file.path(seen$config$study_path, "concept_summaries.parquet"))) "concept_summaries" else "data_patients"
    seen$table <- nanoparquet::read_parquet(file.path(seen$config$study_path, paste0(tableName, ".parquet")))
    c("__RESULT_START__", '{"output_path":"example.html"}', "__RESULT_END__")
  }, .package = "base")
  patient <- list(data_patients = data.frame(PERSON_ID = "p", CONCEPT_ID = 101,
      COHORT_DEFINITION_ID = "target", TIME_TO_EVENT = I(list(c(-90, -87)))),
    data_initial = data.frame(SUBJECT_ID = "p", COHORT_DEFINITION_ID = "target"),
    data_features = data.frame(CONCEPT_ID = 101), config = list(timeOriginDays = 90))
  createViewerCompositePlot(patient, python = "unused")
  expect_equal(seen$config$time_origin_days, 90)
  expect_equal(seen$metadata$time_origin_days, 90)
  expect_equal(seen$table$TIME_TO_EVENT, "[-90,-87]")

  folder <- tempfile("cc-origin-flat-summary-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  nanoparquet::write_parquet(data.frame(CONCEPT_ID = "101", time_median = -87),
    file.path(folder, "concept_summaries.parquet"))
  jsonlite::write_json(list(mode = "summary", time_origin_days = 90), file.path(folder, "metadata.json"), auto_unbox = TRUE)
  summary <- readSummary(folder)
  snapshot <- data.table::copy(summary)
  createViewerCompositePlot(summary, python = "unused")
  expect_equal(seen$config$time_origin_days, 90)
  expect_equal(seen$metadata$time_origin_days, 90)
  expect_equal(seen$table$time_median, -87)
  expect_identical(summary, snapshot)
  createViewerCompositePlot(folder, python = "unused")
  expect_equal(seen$config$time_origin_days, 90)

  patient$config <- list()
  createViewerCompositePlot(patient, python = "unused")
  expect_false("time_origin_days" %in% names(seen$config))
  expect_false("time_origin_days" %in% names(seen$metadata))
  patient$config$timeOriginDays <- 0
  createViewerCompositePlot(patient, python = "unused")
  expect_equal(seen$config$time_origin_days, 0)
  expect_equal(seen$metadata$time_origin_days, 0)
})
