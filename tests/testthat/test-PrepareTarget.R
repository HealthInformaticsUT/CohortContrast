test_that("target preparation preserves all concepts and zero-record patients", {
  cohort <- data.frame(cohort_definition_id = 17L, subject_id = 1:4,
    cohort_start_date = as.Date("2020-01-01"), cohort_end_date = as.Date("2020-12-31"))
  patients <- data.frame(COHORT_DEFINITION_ID = 2L, PERSON_ID = c(1L, 2L, 3L),
    CONCEPT_ID = c(101L, 102L, 103L), CONCEPT_NAME = c("A", "B", "C"),
    HERITAGE = "drug_exposure", PREVALENCE = 1,
    TIME_TO_EVENT = I(list(c(0, 3), 2, 4)), ABSTRACTION_LEVEL = -1L)
  initial <- data.frame(COHORT_DEFINITION_ID = 2L, SUBJECT_ID = 1:4,
    COHORT_START_DATE = cohort$cohort_start_date, COHORT_END_DATE = cohort$cohort_end_date)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    createCohortContrastCdm = function(cdm, targetTable, controlTable) {
      seen$cohort <- targetTable
      seen$controlRows <- nrow(controlTable)
      cdm
    },
    generateTables = function(cdm, domainsIncluded) list(
      data_patients = data.table::copy(patients), data_initial = initial,
      data_person = data.frame(PERSON_ID = 1:4, YEAR_OF_BIRTH = 1950:1953,
        GENDER_CONCEPT_ID = 8507L), cdm = cdm)
  )
  cdm <- list(concept = data.frame(invalid_reason = character()),
    concept_ancestor = data.frame())
  before <- data.table::copy(cohort)
  study <- prepareTarget(cdm, cohort, domainsIncluded = "Drug", studyName = "Prepared")

  expect_s3_class(study, "CohortContrastObject")
  expect_identical(cohort, before)
  expect_identical(seen$cohort, cohort)
  expect_equal(seen$controlRows, 0)
  expect_length(study$comparisons, 0)
  expect_setequal(study$target$data_patients$CONCEPT_ID, 101:103)
  expect_identical(study$target$data_initial$SUBJECT_ID, as.character(1:4))
  expect_true(all(study$target$data_patients$COHORT_DEFINITION_ID == "target"))
  expect_true(study$target$coverage$complete)
  expect_true(all(is.na(study$data_features$CHI2Y)))
  expect_equal(study$data_features$TARGET_SUBJECT_PREVALENCE, rep(.25, 3))
})

test_that("invalid cohort extractions fail before writing to the database", {
  cohort <- data.frame(cohort_definition_id = 1L, subject_id = 1L,
    cohort_start_date = as.Date("2020-01-01"), cohort_end_date = as.Date("2020-12-31"))
  local_mocked_bindings(createCohortContrastCdm = function(...) stop("database touched"))
  expect_error(prepareTarget(NULL, cohort, domainsIncluded = "Unknown"), "domainsIncluded")
  expect_error(prepareTarget(NULL, cohort, numCores = 0), "numCores")
  expect_error(prepareTarget(NULL, cohort, maximumAbstractionLevel = -1), "maximumAbstractionLevel")
  expect_error(prepareTarget(NULL, cohort[0, ]), "empty")
})

test_that("legacy feature selection does not restrict a later comparator's extraction", {
  fixture <- comparison_fixture()
  full <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  legacy <- CohortContrast:::comparisonAsLegacy(full, "self")
  source <- CohortContrast:::captureComparisonSource(legacy)
  legacy$data_patients <- legacy$data_patients[legacy$data_patients$CONCEPT_ID == 101, , drop = FALSE]
  legacy$data_features <- legacy$data_features[legacy$data_features$CONCEPT_ID == 101, , drop = FALSE]
  legacy$comparisonSource <- source
  nextStudy <- addComparison(legacy, "matched", comparatorData = fixture$matched)
  expect_setequal(nextStudy$target$data_patients$CONCEPT_ID, c(101, 102, 103))
  expect_equal(nextStudy$comparisons$default$data_features, legacy$data_features)
  expect_setequal(getDataFeatures(nextStudy, "matched")$CONCEPT_ID, c(101, 102, 103))
  expect_true(nextStudy$target$coverage$complete)
  expect_null(nextStudy$comparisonSource)
})
