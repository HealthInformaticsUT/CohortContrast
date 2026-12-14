overlap_summary_stub <- function(studyPath, outputPath, ...) {
  dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
  features <- nanoparquet::read_parquet(file.path(studyPath, "data_features.parquet"))
  summary <- features[c("CONCEPT_ID", "CONCEPT_NAME", "HERITAGE")]
  summary$patient_count <- rep(10L, nrow(summary))
  summary$time_median <- rep(2, nrow(summary))
  table <- file.path(outputPath, "concept_summaries.parquet")
  nanoparquet::write_parquet(summary, table)
  options <- list(...)
  metadata <- list(mode = "summary", study_name = basename(outputPath),
    overlap_concept_limit = if (is.infinite(options$overlapConceptLimit)) NULL else options$overlapConceptLimit,
    overlap_occurrences = options$overlapOccurrences,
    export_status = list(state = "complete", outputs = list()))
  jsonlite::write_json(metadata, file.path(outputPath, "metadata.json"), auto_unbox = TRUE)
  list(outputPath = outputPath, files = list(concept_summaries = table,
    metadata = file.path(outputPath, "metadata.json")), metadata = metadata, status = metadata$export_status)
}

test_that("overlap arguments reject invalid values before saving or configuring Python", {
  path <- tempfile("cc-overlap-validation-")
  dir.create(path)
  writeLines("previous complete export", file.path(path, "metadata.json"))
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  original <- tools::md5sum(file.path(path, "metadata.json"))
  local_mocked_bindings(saveCohortContrastStudy = function(...) stop("Patient records were saved"),
    configurePython = function(...) stop("Python was configured"),
    .getPythonDir = function(...) stop("Python files were accessed"))
  source <- structure(list(), class = "CohortContrastObject")
  invalidLimits <- list(NULL, numeric(), TRUE, FALSE, NA_real_, NaN, -Inf,
    0, -1, 1.5, c(1, 2), "500", 2 + 1i, matrix(5))
  invalidOccurrences <- list(TRUE, FALSE, logical(), NA_real_, NaN, Inf, -Inf,
    0, -1, 11, 1.5, c(1, NA_real_), "2", list(2), 2 + 1i, matrix(2))
  for (value in invalidLimits) {
    expect_error(precomputeSummary(source, path, overlapConceptLimit = value), "overlapConceptLimit")
    expect_error(CohortContrast:::precomputeSummaryLegacy(source, path,
      overlapConceptLimit = value), "overlapConceptLimit")
  }
  for (value in invalidOccurrences) {
    expect_error(precomputeSummary(source, path, overlapOccurrences = value), "overlapOccurrences")
    expect_error(CohortContrast:::precomputeSummaryLegacy(source, path,
      overlapOccurrences = value), "overlapOccurrences")
  }
  expect_identical(tools::md5sum(file.path(path, "metadata.json")), original)
  expect_identical(list.files(path), "metadata.json")
})

test_that("overlap controls append to the old positional interface and preserve explicit empty ranks", {
  oldNames <- c("studyPath", "outputPath", "clusterKValues", "conceptLimit", "minCellCount",
    "maxParallelJobs", "minibatchKMeansCutoffPatients", "generatorTables")
  expect_identical(names(formals(precomputeSummary)), c(oldNames, "overlapConceptLimit", "overlapOccurrences"))
  seen <- NULL
  local_mocked_bindings(precomputeSummaryLegacy = function(...) {
    seen <<- list(...)
    seen
  })
  result <- precomputeSummary("input", "output", c(2, 4), 20, 5, 2, 1000, FALSE)
  expect_equal(result[oldNames], list(studyPath = "input", outputPath = "output",
    clusterKValues = c(2, 4), conceptLimit = 20, minCellCount = 5,
    maxParallelJobs = 2, minibatchKMeansCutoffPatients = 1000, generatorTables = FALSE))
  expect_equal(seen$overlapConceptLimit, 500)
  expect_null(seen$overlapOccurrences)
  precomputeSummary("input", "output", overlapConceptLimit = Inf, overlapOccurrences = integer())
  expect_identical(seen$overlapConceptLimit, Inf)
  expect_identical(seen$overlapOccurrences, integer())
  precomputeSummary("input", "output", overlapConceptLimit = 2^40,
    overlapOccurrences = c(10, 2, 1, 2))
  expect_equal(seen$overlapConceptLimit, 2^40)
  expect_identical(seen$overlapOccurrences, c(1L, 2L, 10L))
})

test_that("each named comparison and occurrence export receives identical overlap controls", {
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched)
  snapshot <- data.table::copy(study)
  calls <- list()
  local_mocked_bindings(precomputeSummaryLegacy = function(studyPath, outputPath, ...) {
    options <- list(...)
    calls[[length(calls) + 1L]] <<- list(comparison = basename(studyPath), options = options)
    overlap_summary_stub(studyPath, outputPath, ...)
  })
  path <- tempfile("cc-overlap-all-views-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  precomputeSummary(study, path, overlapConceptLimit = 750, overlapOccurrences = c(10, 2, 2))
  expect_setequal(vapply(calls, function(call) paste(call$options$occurrenceMode, call$comparison), character(1)),
    c("all self", "all matched", "first self", "first matched", "2 self", "2 matched"))
  expect_length(calls, 6L)
  for (call in calls) {
    expect_equal(call$options$overlapConceptLimit, 750)
    expect_identical(call$options$overlapOccurrences, c(2L, 10L))
    expect_true(call$options$preserveTargetPopulation)
  }
  expect_identical(study, snapshot)
  expect_named(readSummary(path)$occurrenceViews, c("all", "first", "2"))
})

test_that("a later occurrence capacity failure leaves the prior complete bundle unchanged", {
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched)
  root <- tempfile("cc-overlap-rollback-")
  dir.create(root)
  path <- file.path(root, "summary")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  local_mocked_bindings(precomputeSummaryLegacy = overlap_summary_stub)
  precomputeSummary(study, path)
  files <- list.files(path, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  original <- tools::md5sum(files)
  calls <- 0L
  local_mocked_bindings(precomputeSummaryLegacy = function(studyPath, outputPath, ...) {
    calls <<- calls + 1L
    options <- list(...)
    if (identical(options$occurrenceMode, "2") && identical(basename(studyPath), "matched")) {
      stop("Explicit overlap selection requires 12 clinical rows but overlap_concept_limit is 3.")
    }
    overlap_summary_stub(studyPath, outputPath, ...)
  })
  expect_error(precomputeSummary(study, path, overlapConceptLimit = 3, overlapOccurrences = c(1, 2)),
    "requires 12 clinical rows.*overlap_concept_limit is 3")
  expect_identical(calls, 6L)
  expect_identical(list.files(path, recursive = TRUE, all.files = TRUE, full.names = TRUE), files)
  expect_identical(tools::md5sum(files), original)
  expect_identical(list.files(root, all.files = TRUE, no.. = TRUE), "summary")
  expect_named(readSummary(path)$comparisons, c("self", "matched"))
})

test_that("the generated Python call preserves unlimited empty and ranked settings and quoted paths", {
  skip_if_not_installed("reticulate")
  python <- Sys.getenv("RETICULATE_PYTHON", unset = Sys.which("python3"))
  skip_if(!nzchar(python) || !file.exists(python), "Python is needed to validate generated script arguments")
  root <- tempfile("cc-overlap-python-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  special <- if (.Platform$OS.type == "windows") "quoted input" else "quote'\"$() `literal`\nline"
  study <- file.path(root, special)
  dir.create(study)
  file.create(file.path(study, "data_patients.parquet"))
  modules <- file.path(root, "python modules")
  dir.create(file.path(modules, "precompute"), recursive = TRUE)
  writeLines("", file.path(modules, "precompute", "__init__.py"))
  writeLines(c("def precompute_study_summary(**kwargs):",
    "    limit = kwargs['overlap_concept_limit']",
    "    assert limit is None or isinstance(limit, int)",
    "    return {'output_path': kwargs['output_path'], 'files': {},",
    "            'metadata': kwargs, 'status': {'state': 'complete'}}"),
    file.path(modules, "precompute", "summarize.py"))
  local_mocked_bindings(.getPythonDir = function() modules)
  local_mocked_bindings(py_config = function() list(python = python), .package = "reticulate")
  viewerEnvironment <- CohortContrast:::.ccv_env
  oldConfigured <- viewerEnvironment$python_configured
  viewerEnvironment$python_configured <- TRUE
  on.exit(viewerEnvironment$python_configured <- oldConfigured, add = TRUE)
  output <- file.path(root, paste0("out ", special))
  automatic <- precomputeSummary(study, output)
  expect_equal(automatic$metadata$overlap_concept_limit, 500)
  expect_null(automatic$metadata$overlap_occurrences)
  expect_identical(automatic$metadata$study_path, normalizePath(study))
  expect_identical(automatic$outputPath, normalizePath(output, mustWork = FALSE))
  mainOnly <- precomputeSummary(study, output, overlapConceptLimit = Inf, overlapOccurrences = integer())
  expect_null(mainOnly$metadata$overlap_concept_limit)
  expect_identical(mainOnly$metadata$overlap_occurrences, list())
  ranked <- precomputeSummary(study, output, overlapConceptLimit = 2^40,
    overlapOccurrences = c(10, 2, 2))
  expect_equal(ranked$metadata$overlap_concept_limit, 2^40)
  expect_identical(ranked$metadata$overlap_occurrences, c(2L, 10L))
  large <- precomputeSummary(study, output, overlapConceptLimit = 1e100, overlapOccurrences = 1)
  expect_equal(large$metadata$overlap_concept_limit, 1e100)
  expect_identical(large$metadata$overlap_occurrences, 1L)
})

test_that("Python capacity errors remain actionable through the public R condition", {
  folder <- tempfile("cc-overlap-error-")
  dir.create(folder)
  file.create(file.path(folder, "data_patients.parquet"))
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  local_mocked_bindings(.getPythonDir = function() folder)
  skip_if_not_installed("reticulate")
  local_mocked_bindings(py_config = function() list(python = "unused"), .package = "reticulate")
  local_mocked_bindings(system2 = function(...) {
    c("Traceback (most recent call last):",
      "ValueError: Explicit overlap selection requires 12 rows; overlap_concept_limit=3. Increase the limit or use None.")
  }, .package = "base")
  viewerEnvironment <- CohortContrast:::.ccv_env
  oldConfigured <- viewerEnvironment$python_configured
  viewerEnvironment$python_configured <- TRUE
  on.exit(viewerEnvironment$python_configured <- oldConfigured, add = TRUE)
  expect_error(precomputeSummary(folder, paste0(folder, "_summary"), overlapConceptLimit = 3,
    overlapOccurrences = 1:2), "requires 12 rows; overlap_concept_limit=3.*Increase the limit")
})
