test_that("composite export stages exact integer64 IDs without changing caller tables", {
  skip_if_not_installed("nanoparquet")
  skip_if_not_installed("bit64")
  exactIds <- c("9007199254740993", "9007199254740994")
  ids <- bit64::as.integer64(exactIds)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() {
    studyPath <- parent.frame()$studyPath
    seen$tables <- lapply(c("data_patients", "data_initial", "data_person"), function(nm) {
      nanoparquet::read_parquet(file.path(studyPath, paste0(nm, ".parquet")))
    })
    stop("staging inspected", call. = FALSE)
  })

  for (useDataTable in c(FALSE, TRUE)) {
    patients <- data.frame(
      PERSON_ID = ids, COHORT_DEFINITION_ID = "target", CONCEPT_ID = 101L,
      TIME_TO_EVENT = I(list(c(0, 2), c(10, 12)))
    )
    if (useDataTable) patients <- data.table::as.data.table(patients)
    study <- list(
      data_patients = patients,
      data_initial = data.frame(SUBJECT_ID = ids, COHORT_DEFINITION_ID = "target"),
      data_person = data.frame(PERSON_ID = ids, YEAR_OF_BIRTH = c(1950L, 1980L)),
      data_features = data.frame(CONCEPT_ID = 101L)
    )
    snapshot <- data.table::copy(study)

    expect_error(createViewerCompositePlot(study), "staging inspected", fixed = TRUE)
    expect_identical(seen$tables[[1]]$PERSON_ID, exactIds)
    expect_identical(seen$tables[[2]]$SUBJECT_ID, exactIds)
    expect_identical(seen$tables[[3]]$PERSON_ID, exactIds)
    expect_identical(seen$tables[[1]]$TIME_TO_EVENT, c("[0,2]", "[10,12]"))
    expect_identical(study, snapshot)
    expect_true(is.list(study$data_patients$TIME_TO_EVENT))
  }
})

test_that("composite export stages the selected occurrence analysis without changing its source", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  study <- setOccurrenceMode(study, "first")
  snapshot <- data.table::copy(study)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() {
    frame <- parent.frame()
    seen$patients <- nanoparquet::read_parquet(file.path(frame$studyPath, "data_patients.parquet"))
    seen$features <- nanoparquet::read_parquet(file.path(frame$studyPath, "data_features.parquet"))
    seen$metadata <- jsonlite::fromJSON(file.path(frame$studyPath, "metadata.json"))
    seen$timing <- frame$timing
    stop("occurrence staging inspected", call. = FALSE)
  })
  expect_error(createViewerCompositePlot(study), "occurrence staging inspected", fixed = TRUE)
  expect_true(all(seen$patients$PREVALENCE == 1))
  expect_true(all(seen$features$OCCURRENCE == 1L))
  expect_identical(seen$metadata$occurrence_mode, "first")
  expect_identical(seen$timing, "first")
  expect_error(createViewerCompositePlot(study, occurrence = "all"), "occurrence staging inspected", fixed = TRUE)
  expect_true(all(seen$patients$PREVALENCE == 2))
  expect_true(all(is.na(seen$features$OCCURRENCE)))
  expect_identical(seen$metadata$occurrence_mode, "all")
  expect_identical(seen$timing, "all")
  expect_identical(study, snapshot)
})
