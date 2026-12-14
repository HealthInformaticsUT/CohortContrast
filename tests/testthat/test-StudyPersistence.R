persistence_fixture <- function() {
  people <- 1:8
  patient_ids <- c(1, 2, 3, 5, 6, 2, 3, 4, 6, 7, 1, 8)
  concepts <- c(rep(101, 5), rep(102, 5), 103, 103)
  features <- data.frame(
    CONCEPT_ID = 101:103, CONCEPT_NAME = paste("Concept", 101:103),
    HERITAGE = "condition_occurrence", ABSTRACTION_LEVEL = -1L,
    CHI2Y = FALSE, LOGITTEST = FALSE
  )
  original <- structure(list(
    data_patients = data.table::data.table(
      PERSON_ID = patient_ids,
      COHORT_DEFINITION_ID = ifelse(patient_ids <= 4, "target", "control"),
      CONCEPT_ID = concepts, CONCEPT_NAME = paste("Concept", concepts),
      HERITAGE = "condition_occurrence", ABSTRACTION_LEVEL = -1L,
      PREVALENCE = 2, TIME_TO_EVENT = rep(list(c(-2, 3)), length(patient_ids))
    ),
    data_initial = data.frame(
      SUBJECT_ID = people, COHORT_DEFINITION_ID = rep(c("target", "control"), each = 4),
      COHORT_START_DATE = as.Date("2020-01-01"), COHORT_END_DATE = as.Date("2020-12-31")
    ),
    data_person = data.frame(PERSON_ID = people, GENDER_CONCEPT_ID = rep(c(8507, 8532), 4),
                             YEAR_OF_BIRTH = 1950 + people),
    data_features = features,
    complementaryMappingTable = CohortContrast:::emptyComplementaryMappingTable(),
    config = list(complName = "Mapped study", runChi2YTests = FALSE,
                  runLogitTests = FALSE, topK = FALSE, prevalenceCutOff = 0,
                  patientLevelData = TRUE),
    conceptsData = list(concept_ancestor = NULL, concept = data.frame(concept_id = 101:103,
                                            concept_name = paste("Concept", 101:103))),
    selectedFeatureData = list(selectedFeatureIds = 101:103)
  ), class = "CohortContrastObject")
  applyConceptMapping(original, data.frame(
    CONCEPT_ID = c(101, 102), NEW_CONCEPT_ID = 900,
    NEW_CONCEPT_NAME = "Combined concept"
  ))
}

test_that("saving a mapped study preserves patient data and post-processing state", {
  skip_if_not_installed("nanoparquet")
  root <- tempfile("cc-persistence-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  path <- file.path(root, "mapped study")
  mapped <- persistence_fixture()
  snapshot <- data.table::copy(mapped)

  saved <- withVisible(saveCohortContrastStudy(mapped, path))
  expect_false(saved$visible)
  expect_identical(saved$value, normalizePath(path))
  expect_identical(mapped, snapshot)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_s3_class(loaded, "CohortContrastObject")
  expect_equal(loaded$data_patients, as.data.frame(mapped$data_patients), ignore_attr = TRUE)
  expect_equal(loaded$data_features, mapped$data_features, ignore_attr = TRUE)
  expect_equal(loaded$complementaryMappingTable, mapped$complementaryMappingTable, ignore_attr = TRUE)
  expect_equal(loaded$selectedFeatureData, mapped$selectedFeatureData, ignore_attr = TRUE)
  expect_equal(loaded$config[names(mapped$config)], mapped$config)
  expect_equal(loaded$conceptsData, mapped$conceptsData, ignore_attr = TRUE)
  expect_identical(loaded$selectedFeatureData, loaded$trajectoryDataList)
})

test_that("replacement requires consent and removes stale derived files", {
  skip_if_not_installed("nanoparquet")
  root <- tempfile("cc-replacement-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  path <- file.path(root, "study")
  original <- persistence_fixture()
  saveCohortContrastStudy(original, path)
  dir.create(file.path(path, "cluster_cache"))
  writeLines("stale", file.path(path, "cluster_cache", "old-result.txt"))
  oldHash <- tools::md5sum(file.path(path, "data_features.parquet"))
  replacement <- applyConceptMapping(original, data.frame(
    CONCEPT_ID = 900, NEW_CONCEPT_ID = 901, NEW_CONCEPT_NAME = "Renamed combined concept"
  ))

  expect_error(saveCohortContrastStudy(replacement, path), "overwrite = TRUE", fixed = TRUE)
  expect_identical(tools::md5sum(file.path(path, "data_features.parquet")), oldHash)
  expect_true(file.exists(file.path(path, "cluster_cache", "old-result.txt")))
  saveCohortContrastStudy(replacement, path, overwrite = TRUE)
  expect_false(dir.exists(file.path(path, "cluster_cache")))
  loaded <- loadCohortContrastStudy("study", root)
  expect_true(901 %in% loaded$data_features$CONCEPT_ID)
  expect_false(900 %in% loaded$data_features$CONCEPT_ID)
  expect_equal(loaded$complementaryMappingTable, replacement$complementaryMappingTable, ignore_attr = TRUE)
})

test_that("a failed replacement keeps the complete previous study and cleans staging", {
  skip_if_not_installed("nanoparquet")
  root <- tempfile("cc-failed-save-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  path <- file.path(root, "study")
  original <- persistence_fixture()
  saveCohortContrastStudy(original, path)
  oldFiles <- list.files(path, full.names = TRUE, recursive = TRUE, all.files = TRUE)
  oldHashes <- tools::md5sum(oldFiles)
  broken <- original
  broken$config$unsupported <- expression(unsupported)

  expect_error(saveCohortContrastStudy(broken, path, overwrite = TRUE), "expression")
  expect_identical(list.files(path, full.names = TRUE, recursive = TRUE, all.files = TRUE), oldFiles)
  expect_identical(tools::md5sum(oldFiles), oldHashes)
  expect_identical(list.files(root, all.files = TRUE, no.. = TRUE), "study")
  expect_s3_class(loadCohortContrastStudy("study", root), "CohortContrastObject")
})

test_that("invalid object exports fail before Python configuration", {
  skip_if_not_installed("nanoparquet")
  object <- persistence_fixture()
  local_mocked_bindings(configurePython = function(...) stop("Python was configured"),
                       .package = "CohortContrast")
  viewerEnvironment <- CohortContrast:::.ccv_env
  previous <- viewerEnvironment$python_configured
  viewerEnvironment$python_configured <- FALSE
  on.exit(viewerEnvironment$python_configured <- previous, add = TRUE)
  expect_error(precomputeSummary(object), "outputPath.*required")
  expect_error(precomputeSummary(object, outputPath = ""), "outputPath.*folder path")
  originalPath <- tempfile("cc-original-patient-study-")
  on.exit(unlink(originalPath, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(object, originalPath)
  originalFiles <- list.files(originalPath, full.names = TRUE, recursive = TRUE, all.files = TRUE)
  originalHashes <- tools::md5sum(originalFiles)
  temporaryStudies <- list.files(tempdir(), pattern = "^cohortcontrast-summary-input-")
  expect_error(precomputeSummary(object, outputPath = originalPath), "contains patient-level study files")
  expect_identical(list.files(originalPath, full.names = TRUE, recursive = TRUE, all.files = TRUE), originalFiles)
  expect_identical(tools::md5sum(originalFiles), originalHashes)
  expect_identical(list.files(tempdir(), pattern = "^cohortcontrast-summary-input-"), temporaryStudies)
  object$data_patients <- NULL
  expect_error(precomputeSummary(object, outputPath = tempfile()), "data_patients")
  expect_error(saveCohortContrastStudy(object, tempfile()), "data_patients")
  object <- persistence_fixture()
  object$config$patientLevelData <- FALSE
  expect_error(saveCohortContrastStudy(object, tempfile()), "patientLevelData.*FALSE")
})

test_that("object summary input is removed when Python setup fails", {
  skip_if_not_installed("nanoparquet")
  skip_if_not_installed("reticulate")
  object <- persistence_fixture()
  snapshot <- data.table::copy(object)
  local_mocked_bindings(configurePython = function(...) stop("Python setup failed"),
                       .package = "CohortContrast")
  viewerEnvironment <- CohortContrast:::.ccv_env
  previous <- viewerEnvironment$python_configured
  viewerEnvironment$python_configured <- FALSE
  on.exit(viewerEnvironment$python_configured <- previous, add = TRUE)
  temporaryStudies <- list.files(tempdir(), pattern = "^cohortcontrast-summary-input-")

  expect_error(precomputeSummary(object, outputPath = tempfile()), "Python setup failed")
  expect_identical(list.files(tempdir(), pattern = "^cohortcontrast-summary-input-"), temporaryStudies)
  expect_identical(object, snapshot)
})

test_that("integer64 patient identifiers round-trip as exact distinct strings", {
  skip_if_not_installed("nanoparquet")
  skip_if_not_installed("bit64")
  object <- persistence_fixture()
  exactIds <- c("9007199254740992", "9007199254740993")
  integerIds <- bit64::as.integer64(exactIds)
  idColumns <- c(data_patients = "PERSON_ID", data_initial = "SUBJECT_ID", data_person = "PERSON_ID")
  for (component in names(idColumns)) {
    column <- idColumns[[component]]
    object[[component]][[column]] <- integerIds[ifelse(object[[component]][[column]] <= 4, 1L, 2L)]
  }
  snapshot <- data.table::copy(object)
  path <- tempfile("cc-exact-patient-ids-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(object, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))

  for (component in names(idColumns)) {
    ids <- loaded[[component]][[idColumns[[component]]]]
    expect_type(ids, "character")
    expect_setequal(unique(ids), exactIds)
  }
  expect_identical(object, snapshot)
})
