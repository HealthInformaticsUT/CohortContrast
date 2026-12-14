test_that("dictionary encoding is limited to aggregate timing outputs", {
  encoding <- CohortContrast:::featureTimingParquetEncoding
  table <- data.frame(TIME_TO_EVENT = c("[1,2]", NA_character_))
  expected <- c(TIME_TO_EVENT = "RLE_DICTIONARY")
  expect_identical(encoding(table, "data_features"), expected)
  expect_identical(encoding(table, "/tmp/selected_features.parquet"), expected)
  expect_null(encoding(table, "data_patients"))
  expect_null(encoding(table, "control_data_patients.parquet"))
  expect_null(encoding(data.frame(CONCEPT_ID = 1L), "data_features"))
  table$TIME_TO_EVENT <- I(list(c(1, 2), NULL))
  expect_null(encoding(table, "data_features"))
})

test_that("long aggregate timing strings roundtrip without malformed PLAIN pages", {
  # Seven distinct strings exceed four default data pages. The old writer's
  # rounded rows-per-page calculation can then emit a negative-count tail.
  suffix <- paste(rep("1", 300000L), collapse = ",")
  table <- data.frame(CONCEPT_ID = seq_len(7L),
    TIME_TO_EVENT = paste0("[", seq_len(7L), ",", suffix, "]"),
    OCCURRENCE = rep(NA_integer_, 7L), stringsAsFactors = FALSE)
  before <- data.table::copy(table)
  folder <- tempfile("long-feature-encoding-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  path <- file.path(folder, "data_features.parquet")
  CohortContrast:::writeComparisonTable(table, path)
  restored <- as.data.frame(nanoparquet::read_parquet(path))
  expect_identical(restored, table)
  expect_identical(table, before)
  metadata <- nanoparquet::read_parquet_metadata(path)$column_chunks
  timing <- which(vapply(metadata$path_in_schema, function(path) {
    identical(path, "TIME_TO_EVENT")
  }, logical(1)))
  expect_length(timing, 1L)
  expect_true("RLE_DICTIONARY" %in% metadata$encodings[[timing]])
})

test_that("legacy and selected-feature writers use the same safe timing encoding", {
  root <- tempfile("feature-encoding-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  features <- data.frame(CONCEPT_ID = seq_len(6L), CONCEPT_NAME = letters[1:6],
    ABSTRACTION_LEVEL = -1, CHI2Y = FALSE,
    TIME_TO_EVENT = c(NA_character_, "", "null", "[]", "[null]", "[-1,0,1.25]"))
  patients <- data.frame(COHORT_DEFINITION_ID = c("target", "control"),
    PERSON_ID = c("t", "c"), TIME_TO_EVENT = c("[1]", "[2]"))
  data <- list(data_features = features, data_patients = patients,
    data_initial = data.frame(COHORT_DEFINITION_ID = c("target", "control"),
      SUBJECT_ID = c("t", "c")), config = list(complName = "encoding"),
    selectedFeatureData = list(selectedFeatureNames = features$CONCEPT_NAME,
      selectedFeatureIds = features$CONCEPT_ID, selectedFeatures = features))
  CohortContrast:::writeStudyStateArtifacts(data, root)
  CohortContrast:::writeParquetComponents(data, root)
  for (component in c("data_features", "selected_features")) {
    path <- file.path(root, paste0(component, ".parquet"))
    expect_identical(as.data.frame(nanoparquet::read_parquet(path)), features)
    metadata <- nanoparquet::read_parquet_metadata(path)$column_chunks
    timing <- which(vapply(metadata$path_in_schema, function(path) {
      identical(path, "TIME_TO_EVENT")
    }, logical(1)))
    expect_true("RLE_DICTIONARY" %in% metadata$encodings[[timing]])
  }
  expectedPatient <- file.path(root, "expected-patient.parquet")
  nanoparquet::write_parquet(patients, expectedPatient)
  expect_identical(unname(tools::md5sum(file.path(root, "data_patients.parquet"))),
    unname(tools::md5sum(expectedPatient)))
})

test_that("empty and all-missing aggregate timing columns retain their types", {
  root <- tempfile("empty-feature-encoding-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  cases <- list(empty = data.frame(CONCEPT_ID = integer(), TIME_TO_EVENT = character()),
    missing = data.frame(CONCEPT_ID = seq_len(3L), TIME_TO_EVENT = rep(NA_character_, 3L)))
  for (name in names(cases)) {
    folder <- file.path(root, name)
    dir.create(folder)
    path <- file.path(folder, "data_features.parquet")
    CohortContrast:::writeComparisonTable(cases[[name]], path)
    expect_identical(as.data.frame(nanoparquet::read_parquet(path)), cases[[name]])
  }
})
