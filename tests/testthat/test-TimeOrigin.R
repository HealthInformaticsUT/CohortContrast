time_origin_fixture <- function() {
  fixture <- comparison_fixture()
  # Include ties, negative times and absent timing without changing presence.
  rows <- fixture$target$target$data_patients
  rows$TIME_TO_EVENT[[1L]] <- c(-20, 0, 0, 120)
  rows$TIME_TO_EVENT[[2L]] <- c(NA_real_, Inf)
  rows$TIME_TO_EVENT[[3L]] <- numeric()
  rows$TIME_TO_EVENT[4L] <- list(NULL)
  fixture$target$target$data_patients <- rows
  fixture$target$data_patients <- rows
  fixture$study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:15))
  fixture
}

time_origin_without_times <- function(frame) as.data.frame(frame)[setdiff(names(frame), "TIME_TO_EVENT")]

time_origin_expect_shift <- function(actual, original, delta) {
  expect_equal(time_origin_without_times(actual), time_origin_without_times(original))
  if (!"TIME_TO_EVENT" %in% names(original)) return(invisible(NULL))
  expect_equal(length(actual$TIME_TO_EVENT), length(original$TIME_TO_EVENT))
  for (i in seq_along(original$TIME_TO_EVENT)) {
    expected <- original$TIME_TO_EVENT[[i]]
    if (!is.null(expected)) expected <- expected - delta
    expect_equal(actual$TIME_TO_EVENT[[i]], expected)
  }
  invisible(NULL)
}

test_that("a study time origin shifts every canonical population without changing evidence or tests", {
  study <- time_origin_fixture()$study
  study$target$data_patients <- data.table::as.data.table(study$target$data_patients)
  study$comparisons$self$control$data_patients <- data.table::as.data.table(study$comparisons$self$control$data_patients)
  study$cache <- list(stale = TRUE)
  study$derived <- list(stale = TRUE)
  study$comparisons$self$occurrenceFeatures <- list(stale = TRUE)
  study$comparisons$self$occurrenceSelections <- list(stale = TRUE)
  study$comparisons$self$derived <- list(stale = TRUE)
  snapshot <- data.table::copy(study)
  expect_identical(setTimeOrigin(study, 0), study)

  shifted <- setTimeOrigin(study, 90)
  expect_identical(study, snapshot)
  expect_equal(shifted$timeOriginDays, 90)
  expect_equal(shifted$target$timeOriginDays, 90)
  expect_equal(shifted$target$config$timeOriginDays, 90)
  time_origin_expect_shift(shifted$target$data_patients, study$target$data_patients, 90)
  expect_identical(shifted$target$data_initial, study$target$data_initial)
  expect_identical(shifted$target$data_person, study$target$data_person)
  expect_identical(shifted$concept_log, study$concept_log)
  expect_identical(shifted$complementaryMappingTable, study$complementaryMappingTable)
  expect_identical(shifted$activeComparison, study$activeComparison)
  for (name in names(study$comparisons)) {
    branch <- shifted$comparisons[[name]]
    before <- study$comparisons[[name]]
    expect_equal(branch$config$timeOriginDays, 90)
    expect_equal(branch$control$timeOriginDays, 90)
    expect_identical(branch$targetIds, before$targetIds)
    expect_identical(branch$testedConcepts, before$testedConcepts)
    expect_identical(branch$control$data_initial, before$control$data_initial)
    time_origin_expect_shift(branch$control$data_patients, before$control$data_patients, 90)
    time_origin_expect_shift(branch$data_features, before$data_features, 90)
    time_origin_expect_shift(branch$occurrenceBaseFeatures, before$occurrenceBaseFeatures, 90)
    expect_equal(branch$revision, before$revision + 1L)
    expect_equal(branch$targetRevision, shifted$target$revision)
    expect_null(branch$occurrenceFeatures)
    expect_null(branch$occurrenceSelections)
    expect_null(branch$derived)
  }
  time_origin_expect_shift(shifted$data_patients, study$data_patients, 90)
  expect_identical(shifted$data_initial, study$data_initial)
  expect_identical(shifted$trajectoryDataList, shifted$selectedFeatureData)
  expect_equal(shifted$revision, study$revision + 1L)
  expect_null(shifted$cache)
  expect_null(shifted$derived)
  expect_identical(setTimeOrigin(shifted, 90), shifted)
  later <- setTimeOrigin(shifted, -30)
  time_origin_expect_shift(later$target$data_patients, study$target$data_patients, -30)
  restored <- setTimeOrigin(later, 0)
  expect_equal(restored$target$data_patients, study$target$data_patients)
  expect_equal(restored$data_features, study$data_features)
})

test_that("time origins commute with occurrence selection and preserve rank two tests and selections", {
  study <- time_origin_fixture()$study
  second <- setOccurrenceMode(study, 2)
  shiftedSecond <- setTimeOrigin(second, 90)
  secondShifted <- setOccurrenceMode(setTimeOrigin(study, 90), 2)
  expect_identical(shiftedSecond$occurrenceMode, "2")
  expect_equal(shiftedSecond$data_patients, secondShifted$data_patients)
  expect_equal(shiftedSecond$data_features, secondShifted$data_features)
  expect_equal(shiftedSecond$selectedFeatureData, secondShifted$selectedFeatureData)
  for (name in names(second$comparisons)) {
    time_origin_expect_shift(shiftedSecond$comparisons[[name]]$data_features,
      second$comparisons[[name]]$data_features, 90)
    expect_identical(shiftedSecond$comparisons[[name]]$testedConcepts, second$comparisons[[name]]$testedConcepts)
  }
  restoredAll <- setOccurrenceMode(shiftedSecond, "all")
  expectedAll <- setTimeOrigin(study, 90)
  time_origin_expect_shift(restoredAll$data_features, expectedAll$data_features, 0)
  expect_equal(restoredAll$data_patients, expectedAll$data_patients)
  expect_equal(setTimeOrigin(shiftedSecond, 0)$data_patients, second$data_patients)
})

test_that("target-only and legacy patient objects can be rebased", {
  target <- setOccurrenceMode(time_origin_fixture()$target, 2)
  shifted <- setTimeOrigin(target, 90)
  expect_length(shifted$comparisons, 0)
  time_origin_expect_shift(shifted$data_patients, target$data_patients, 90)
  time_origin_expect_shift(shifted$data_features, target$data_features, 90)
  expect_identical(shifted$data_initial, target$data_initial)
  expect_equal(setTimeOrigin(shifted, 0)$data_patients, target$data_patients)
  expect_equal(setOccurrenceMode(shifted, "all")$data_patients,
    setTimeOrigin(time_origin_fixture()$target, 90)$data_patients)

  full <- time_origin_fixture()$study
  legacy <- CohortContrast:::comparisonAsLegacy(full, "self")
  shiftedLegacy <- setTimeOrigin(legacy, 90)
  expect_identical(names(shiftedLegacy$comparisons), "default")
  time_origin_expect_shift(shiftedLegacy$data_patients, legacy$data_patients, 90)
  expect_equal(CohortContrast:::studyTimeOriginDays(shiftedLegacy), 90)
  taggedLegacy <- CohortContrast:::comparisonAsLegacy(shiftedLegacy, "default")
  taggedLegacy$timeOriginDays <- NULL
  taggedNoOp <- setTimeOrigin(taggedLegacy, 90)
  expect_equal(taggedNoOp$timeOriginDays, 90)
  expect_equal(taggedNoOp$target$timeOriginDays, 90)
  expect_equal(taggedNoOp$comparisons$default$control$timeOriginDays, 90)
  expect_equal(taggedNoOp$data_patients, taggedLegacy$data_patients)
})

test_that("new comparators align from original or explicitly tagged origins exactly once", {
  fixture <- time_origin_fixture()
  study <- setTimeOrigin(fixture$study, 90)
  rawSnapshot <- data.table::copy(fixture$self)
  expectedControl <- CohortContrast:::comparisonTables(fixture$self, "control")$data_patients
  fromRaw <- addComparison(study, "raw", comparatorData = fixture$self)
  time_origin_expect_shift(fromRaw$comparisons$raw$control$data_patients, expectedControl, 90)
  expect_identical(fixture$self, rawSnapshot)
  fromStored <- addComparison(study, "stored", comparatorData = study$comparisons$self$control)
  expect_equal(fromStored$comparisons$stored$control$data_patients,
    fromRaw$comparisons$raw$control$data_patients)
  expect_equal(fromStored$comparisons$stored$data_features, fromRaw$comparisons$raw$data_features)
  tagged <- fixture$self
  tagged$data_patients <- CohortContrast:::shiftTimeOriginTable(tagged$data_patients, 30)
  tagged$config <- list(timeOriginDays = 30)
  fromTagged <- addComparison(study, "tagged", comparatorData = tagged)
  expect_equal(fromTagged$comparisons$tagged$control$data_patients,
    fromRaw$comparisons$raw$control$data_patients)
  expect_equal(fromTagged$comparisons$tagged$data_features, fromRaw$comparisons$raw$data_features)
  original <- addComparison(fixture$study, "back", comparatorData = study$comparisons$self$control)
  expect_equal(original$comparisons$back$control$data_patients, expectedControl)
  local_mocked_bindings(extractComparatorData = function(...) fixture$self, .package = "CohortContrast")
  controlTable <- data.frame(cohort_definition_id = 1L, subject_id = "c1")
  fromCdm <- addComparison(study, "cdm", cdm = list(), controlTable = controlTable)
  expect_equal(fromCdm$comparisons$cdm$control$data_patients, fromRaw$comparisons$raw$control$data_patients)
  expect_equal(fromCdm$comparisons$cdm$data_features, fromRaw$comparisons$raw$data_features)
  expect_identical(fromCdm$comparisons$cdm$control$cohort_table, controlTable)
  tagged$timeOriginDays <- 90
  expect_error(addComparison(study, "conflict", comparatorData = tagged), "Conflicting time-origin")
})

test_that("mapping and removals retain the configured origin without recreating evidence", {
  study <- time_origin_fixture()$study
  mapping <- data.frame(CONCEPT_ID = c(101,102), NEW_CONCEPT_ID = 900,
    NEW_CONCEPT_NAME = "Mapped")
  after <- applyConceptMapping(setTimeOrigin(study, 90), mapping)
  before <- setTimeOrigin(applyConceptMapping(study, mapping), 90)
  expect_equal(after$target$data_patients, before$target$data_patients)
  expect_equal(after$data_features, before$data_features)
  removed <- removeConcepts(after, 103, "Excluded before time-origin reset", sourceComparison = "self")
  audit <- data.table::copy(removed$concept_log)
  reset <- setTimeOrigin(removed, 0)
  expect_identical(reset$concept_log, audit)
  expect_false(103 %in% reset$target$data_patients$CONCEPT_ID)
  expect_identical(reset$comparisons$self$testedConcepts, removed$comparisons$self$testedConcepts)
  expect_equal(CohortContrast:::studyTimeOriginDays(after), 90)
})

test_that("origin metadata is optional for old studies and preserved when configured", {
  study <- time_origin_fixture()$study
  expect_equal(CohortContrast:::studyTimeOriginDays(study), 0)
  expect_null(CohortContrast:::buildStudyMetadata(study)$time_origin_days)
  shifted <- setTimeOrigin(study, 90)
  expect_equal(CohortContrast:::buildStudyMetadata(shifted)$time_origin_days, 90)
  expect_equal(CohortContrast:::createCohortContrastObject(shifted)$timeOriginDays, 90)
  shifted$config$metadata <- list(time_origin_days = 90)
  shifted$target$config$metadata <- list(time_origin_days = 90)
  shifted$comparisons$matched$config$metadata <- list(time_origin_days = 90)
  reset <- setTimeOrigin(shifted, 0)
  expect_equal(reset$config$metadata$time_origin_days, 0)
  expect_equal(reset$target$config$metadata$time_origin_days, 0)
  expect_equal(reset$comparisons$matched$config$metadata$time_origin_days, 0)
  expect_equal(CohortContrast:::studyTimeOriginDays(reset), 0)
  expect_equal(CohortContrast:::studyTimeOriginDays(list(metadata = list(time_origin_days = 90))), 90)
  shifted$target$config$timeOriginDays <- 30
  expect_error(setTimeOrigin(shifted, 0), "Conflicting time-origin")
})

test_that("time origins reject unsupported values and aggregate-only inputs clearly", {
  study <- time_origin_fixture()$study
  for (value in list(NA_real_, NaN, Inf, -Inf, 1.5, c(0,90), numeric(), "90", TRUE, NULL)) {
    expect_error(setTimeOrigin(study, value), "finite whole number")
  }
  summary <- structure(list(metadata = list(time_origin_days = 0)), class = "CohortContrastSummary")
  expect_error(setTimeOrigin(summary, 90), "patient-level.*re-export")
  expect_error(setTimeOrigin(list(), 90), "patient|cohort|Comparator")
})
