legacy_timing_json <- function(values) {
  vapply(values, function(value) {
    if (is.null(value)) "null" else as.character(jsonlite::toJSON(value, auto_unbox = FALSE, na = "null"))
  }, character(1))
}

legacy_timing_decode <- function(column) {
  lapply(column, function(value) {
    if (is.null(value) || (length(value) == 1L && is.na(value))) return(numeric())
    if (!is.character(value) || !nzchar(value)) return(value)
    if (identical(trimws(value), "null")) return(NULL)
    parsed <- tryCatch(jsonlite::fromJSON(value), error = function(error) value)
    if (is.null(parsed) || !length(parsed)) return(numeric())
    if (is.numeric(parsed) || is.logical(parsed)) return(as.numeric(parsed))
    parsed
  })
}

test_that("timing batches preserve the exact existing JSON format across types and boundaries", {
  values <- list(NULL, numeric(), integer(), logical(), NA_real_, NA_integer_, NA,
    c(TRUE, FALSE, NA), c(NA_real_, 1), c(Inf, -Inf, NaN),
    c(-0, -0.5, 1e-10, 1.234567890123, 1e20), c(-2147483647L, 2147483647L),
    c(1L, 3L), c(0.125, -4.25), setNames(c(1, 2), c("a", "b")),
    matrix(1:4, 2), list(a = 1), c("a,b", "[quoted]"), as.Date("2020-01-01"))
  names(values) <- paste0("row", seq_along(values))
  expected <- legacy_timing_json(values)
  for (size in c(1L, 2L, 7L, 512L)) {
    expect_identical(CohortContrast:::serializeComparisonTiming(values, size), expected)
  }
  expect_identical(CohortContrast:::serializeComparisonTiming(list()), character())
  table <- data.frame(PERSON_ID = c("9007199254740992", "9007199254740993"),
    TIME_TO_EVENT = I(list(c(0, 3), c(NA_real_, -2.5))))
  before <- data.table::copy(table)
  prepared <- CohortContrast:::prepareComparisonParquet(table)
  expect_identical(prepared$PERSON_ID, table$PERSON_ID)
  expect_identical(prepared$TIME_TO_EVENT, legacy_timing_json(table$TIME_TO_EVENT))
  expect_identical(table, before)
})

test_that("timing decoding keeps null, empty, missing and legacy cell types distinct", {
  values <- c("null", "[]", "[null]", "[1,null,-0.5]", "[true,false,null]", " [ ] ",
    "1", "true", '"null"', '["a,b"]', '[[1,2],[3,4]]', '{"x":1}', "{}", "not-json", "", NA_character_)
  names(values) <- paste0("row", seq_along(values))
  expected <- legacy_timing_decode(values)
  for (size in c(1L, 2L, 5L, 512L)) {
    expect_identical(CohortContrast:::deserializeJsonArrayColumn(values, size), expected)
  }
  expect_identical(CohortContrast:::deserializeJsonArrayColumn(character()), list())
  expect_identical(CohortContrast:::deserializeJsonArrayColumn(list(NULL, 1:3, TRUE)),
    legacy_timing_decode(list(NULL, 1:3, TRUE)))
})

test_that("malformed row boundaries cannot become valid JSON when batched", {
  adversarial <- list(c("[1", "2],3"), c('["a"', '"b"],[]'), c('{"x":', "1},2"),
    c("[[1]", "[2]],3"), c("[1],", "[2]"), c("[1] trailing", "[2]"),
    c('["a,b"]', "[1,2]"), c("[01]", "[+1]", "[.1]", "[1.]", "[1e]"))
  for (values in adversarial) {
    expect_identical(CohortContrast:::deserializeJsonArrayColumn(values), legacy_timing_decode(values))
  }
  expect_identical(CohortContrast:::deserializeJsonArrayColumn(c("[1", "2],3")), list("[1", "2],3"))
})

test_that("batch parser and serializer warnings fall back to established per-cell behavior", {
  originalWrite <- jsonlite::toJSON
  originalRead <- jsonlite::fromJSON
  local_mocked_bindings(toJSON = function(...) {
    warning("legacy timing write warning")
    originalWrite(...)
  }, fromJSON = function(...) {
    warning("legacy timing read warning")
    originalRead(...)
  }, .package = "jsonlite")
  collect <- function(code) {
    warnings <- character()
    value <- withCallingHandlers(force(code), warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
    })
    list(value = value, warnings = warnings)
  }
  values <- list(c(0, 3), c(-2, NA_real_))
  expect_identical(collect(CohortContrast:::serializeComparisonTiming(values)), collect(legacy_timing_json(values)))
  strings <- c("[1,2]", "[null]")
  expect_identical(collect(CohortContrast:::deserializeJsonArrayColumn(strings)), collect(legacy_timing_decode(strings)))
})

test_that("a named study reads its active legacy projection only once", {
  f <- comparison_fixture()
  study <- addComparison(addComparison(f$target, "self", comparatorData = f$self),
    "matched", comparatorData = f$matched, targetIds = paste0("t", 1:10))
  study <- setOccurrenceMode(study, 2)
  folder <- tempfile("timing-roundtrip-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(study, folder)
  calls <- character()
  original <- CohortContrast:::readLegacyStudyFolder
  local_mocked_bindings(readLegacyStudyFolder = function(studyPath, ...) {
    calls <<- c(calls, basename(studyPath)); original(studyPath, ...)
  })
  restored <- loadCohortContrastStudy(basename(folder), dirname(folder))
  expect_identical(calls, c("self", "matched"))
  expect_identical(restored$activeComparison, "matched")
  expect_identical(restored$occurrenceMode, "2")
  expect_equal(restored$target$data_patients, study$target$data_patients, ignore_attr = TRUE)
  for (name in c("self", "matched")) {
    expect_equal(getDataFeatures(restored, name), getDataFeatures(study, name), ignore_attr = TRUE)
    expect_identical(restored$comparisons[[name]]$targetIds, study$comparisons[[name]]$targetIds)
  }
})

test_that("singleton timing rows retain exact tokens across chunk boundaries", {
  values <- rep(list(0, -0.5, NA_real_, Inf, -Inf, 1L, TRUE, FALSE, NA, NULL, numeric(), c(1, 2)), 100)
  names(values) <- paste0("timing", seq_along(values))
  before <- data.table::copy(values)
  expected <- legacy_timing_json(values)
  for (size in c(1L, 7L, 512L, 2048L)) {
    expect_identical(CohortContrast:::serializeComparisonTiming(values, size), expected)
  }
  expect_identical(values, before)
})
