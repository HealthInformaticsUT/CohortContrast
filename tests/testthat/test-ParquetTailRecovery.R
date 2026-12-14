legacy_tail_fixture <- function(small = FALSE) {
  if (small) {
    previous <- Sys.getenv("NANOPARQUEST_PAGE_SIZE", unset = NA_character_)
    on.exit(if (is.na(previous)) Sys.unsetenv("NANOPARQUEST_PAGE_SIZE") else
      Sys.setenv(NANOPARQUEST_PAGE_SIZE = previous), add = TRUE)
    Sys.setenv(NANOPARQUEST_PAGE_SIZE = "1024")
  }
  suffix <- paste(rep("1", if (small) 400L else 300000L), collapse = ",")
  table <- data.frame(CONCEPT_ID = seq_len(7L), TIME_TO_EVENT = paste0("[", seq_len(7L), ",", suffix, "]"), OCCURRENCE = rep(NA_integer_, 7L))
  folder <- tempfile("legacy-negative-page-"); dir.create(folder)
  path <- file.path(folder, "data_features.parquet")
  nanoparquet::write_parquet(table, path, encoding = c(TIME_TO_EVENT = "PLAIN"))
  reader <- CohortContrast:::studyParquetPageReader()
  if (is.null(reader) || !any(reader(path)$num_values < 0)) {
    unlink(folder, recursive = TRUE)
    skip("Installed writer no longer generates the malformed legacy tail")
  }
  list(folder = folder, path = path, table = table)
}

test_that("the narrow header scanner preserves count width and rejects other structures", {
  header <- as.raw(c(21,0,21,0,21,2,44,21,17,21,0,21,0,21,0,0,0))
  decoded <- CohortContrast:::studyParquetPageCount(header)
  expect_identical(decoded$count, -9)
  expect_identical(decoded$count_from, 9L)
  fixed <- header; fixed[[9L]] <- as.raw(0)
  expect_identical(CohortContrast:::studyParquetPageCount(fixed)$count, 0)
  wider <- append(header[-9L], as.raw(c(129,1)), after = 8L)
  expect_identical(CohortContrast:::studyParquetPageCount(wider)$count, -65)
  wider[9:10] <- as.raw(c(128,0))
  expect_identical(CohortContrast:::studyParquetPageCount(wider)$count, 0)
  expect_error(CohortContrast:::studyParquetPageCount(header[-length(header)]), "Unsupported malformed")
  unknown <- header; unknown[[7L]] <- as.raw(45)
  expect_error(CohortContrast:::studyParquetPageCount(unknown), "Unsupported malformed")
})

test_that("legacy negative empty tails recover exactly with source and scratch protection", {
  fixture <- legacy_tail_fixture(); on.exit(unlink(fixture$folder, recursive = TRUE), add = TRUE)
  before <- unname(tools::md5sum(fixture$path)); temporary <- NULL
  actual <- CohortContrast:::readStudyParquet(fixture$path, reader = function(path) {
    temporary <<- path; as.data.frame(nanoparquet::read_parquet(path))
  })
  expect_identical(actual, fixture$table)
  expect_identical(unname(tools::md5sum(fixture$path)), before)
  expect_false(identical(temporary, fixture$path))
  expect_false(dir.exists(dirname(temporary)))
  expect_error(CohortContrast:::readStudyParquet(fixture$path, reader = function(path) {
    temporary <<- path; stop("deliberate reader failure")
  }), "deliberate reader failure")
  expect_false(dir.exists(dirname(temporary)))
  expect_identical(unname(tools::md5sum(fixture$path)), before)
  planner <- CohortContrast:::studyParquetTailPlan
  local_mocked_bindings(studyParquetTailPlan = function(path) {
    value <- planner(path)
    value[[1L]]$before[] <- as.raw(255)
    value
  })
  connections <- rownames(showConnections())
  scratch <- Sys.glob(file.path(tempdir(), "cohortcontrast-parquet-*"))
  expect_error(CohortContrast:::readStudyParquet(fixture$path), "source Parquet changed")
  expect_identical(rownames(showConnections()), connections)
  expect_identical(Sys.glob(file.path(tempdir(), "cohortcontrast-parquet-*")), scratch)
  expect_identical(unname(tools::md5sum(fixture$path)), before)
})

test_that("available header inspection also protects small custom-page feature files", {
  fixture <- legacy_tail_fixture(small = TRUE)
  on.exit(unlink(fixture$folder, recursive = TRUE), add = TRUE)
  metadata <- nanoparquet::read_parquet_metadata(fixture$path)$column_chunks
  expect_lt(max(metadata$total_uncompressed_size), 1024^2)
  expect_identical(as.data.frame(CohortContrast:::readStudyParquet(fixture$path)), fixture$table)
})

test_that("missing header capability or schema cannot invoke unsafe native decoding", {
  fixture <- legacy_tail_fixture(); on.exit(unlink(fixture$folder, recursive = TRUE), add = TRUE)
  called <- FALSE; reader <- function(path) { called <<- TRUE; stop("unsafe decoder called") }
  local_mocked_bindings(studyParquetPageReader = function() NULL)
  expect_error(CohortContrast:::readStudyParquet(fixture$path, reader), "cannot inspect large timing-column")
  expect_false(called)
  local_mocked_bindings(studyParquetPageReader = function() function(file) data.frame(unknown = 1))
  expect_error(CohortContrast:::readStudyParquet(fixture$path, reader), "unsupported page-header schema")
  expect_false(called)
  metadataReader <- nanoparquet::read_parquet_metadata
  local_mocked_bindings(read_parquet_metadata = function(file, ...) {
    value <- metadataReader(file, ...)
    value$column_chunks$num_values[[1L]] <- NA_real_
    value
  }, .package = "nanoparquet")
  expect_error(CohortContrast:::readStudyParquet(fixture$path, reader), "invalid column value counts")
  expect_false(called)
})

test_that("nonempty or nontrailing negative pages and truncated metadata fail closed", {
  fixture <- legacy_tail_fixture(); on.exit(unlink(fixture$folder, recursive = TRUE), add = TRUE)
  headerReader <- CohortContrast:::studyParquetPageReader(); pages <- headerReader(fixture$path)
  index <- which(pages$num_values < 0)[[1L]]
  connection <- file(fixture$path, "r+b")
  seek(connection, pages$data_offset[[index]], origin = "start", rw = "write")
  writeBin(as.raw(1), connection); close(connection)
  before <- unname(tools::md5sum(fixture$path))
  expect_error(CohortContrast:::readStudyParquet(fixture$path), "Snappy payload is not empty")
  expect_identical(unname(tools::md5sum(fixture$path)), before)
  local_mocked_bindings(studyParquetPageReader = function() function(file) {
    result <- headerReader(file)
    first <- which(result$column == pages$column[[index]] & result$page_type == "DATA_PAGE")[[1L]]
    result$num_values[[first]] <- -1L
    result
  })
  expect_error(CohortContrast:::readStudyParquet(fixture$path), "not a verified empty trailing page")
  broken <- file.path(fixture$folder, "selected_features.parquet")
  writeBin(charToRaw("PAR1truncated"), broken)
  expect_error(CohortContrast:::readStudyParquet(broken), "metadata could not be inspected")
})

test_that("healthy small feature files and patient tables keep the original read path", {
  folder <- tempfile("healthy-parquet-"); dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  table <- data.frame(CONCEPT_ID = 1:2, TIME_TO_EVENT = c("[1]", "[]"))
  path <- file.path(folder, "data_features.parquet"); nanoparquet::write_parquet(table, path)
  local_mocked_bindings(studyParquetPageReader = function() NULL)
  seen <- NULL
  expect_identical(CohortContrast:::readStudyParquet(path, function(value) {
    seen <<- value; as.data.frame(nanoparquet::read_parquet(value))
  }), table)
  expect_identical(seen, path)
  patient <- file.path(folder, "data_patients.parquet"); file.copy(path, patient)
  local_mocked_bindings(studyParquetTailPlan = function(...) stop("feature planner called"))
  expect_identical(as.data.frame(CohortContrast:::readStudyParquet(patient)), table)
})

test_that("valid bundled Arrow feature files bypass the limited private inspector", {
  path <- system.file("example", "st", "lc500", "data_features.parquet", package = "CohortContrast")
  expect_true(nzchar(path))
  before <- unname(tools::md5sum(path))
  expected <- as.data.frame(nanoparquet::read_parquet(path))
  local_mocked_bindings(studyParquetPageReader = function() stop("foreign header inspector called"))
  expect_identical(as.data.frame(CohortContrast:::readStudyParquet(path)), expected)
  expect_identical(unname(tools::md5sum(path)), before)
})
