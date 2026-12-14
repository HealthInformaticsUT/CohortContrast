local_legacy_argument_pipeline <- function() {
  local_mocked_bindings(
    prepareCohortInputs = function(cdm, targetTable, controlTable, pathToResults) {
      list(cdm = cdm, pathToResults = pathToResults)
    },
    generateTables = function(...) list(),
    initializeCohortContrastData = function(data, cdm, config, complementaryMappingTable) {
      data$config <- config
      data
    },
    applyAbstractionMappings = function(data, ...) data,
    createDataFeatures = function(data, ...) data,
    handleTests = function(data, ...) data,
    handleFeatureSelection = function(data, ...) data,
    finalizeCohortContrastData = function(data) data,
    runOptionalWorkflowSteps = function(data, ...) list(data = data, stepsApplied = FALSE),
    .package = "CohortContrast", .env = parent.frame()
  )
}

test_that("old named arguments resolve to the new settings with one combined warning", {
  local_legacy_argument_pipeline()
  warnings <- character()
  result <- withCallingHandlers(
    CohortContrast(NULL, createOutputFiles = FALSE, prevalenceCutOff = 2,
      topK = 8, presenceFilter = .01, complName = "legacy-study"),
    warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  for (replacement in c("prevalenceCutOff -> minEnrichmentRatio", "topK -> maxConcepts",
                         "presenceFilter -> minTargetPrevalence", "complName -> studyName")) {
    expect_match(warnings, replacement, fixed = TRUE)
  }
  expect_equal(result$config$prevalenceCutOff, 2)
  expect_equal(result$config$topK, 8)
  expect_equal(result$config$presenceFilter, .01)
  expect_identical(result$config$complName, "legacy-study")
})

test_that("legacy FALSE, zero and explicit NULL study names retain their meanings", {
  local_legacy_argument_pipeline()
  expect_warning(false <- CohortContrast(NULL, createOutputFiles = FALSE,
    prevalenceCutOff = FALSE, topK = FALSE, presenceFilter = FALSE, complName = NULL),
    "Deprecated CohortContrast argument names")
  expect_identical(false$config$prevalenceCutOff, FALSE)
  expect_identical(false$config$topK, FALSE)
  expect_identical(false$config$presenceFilter, FALSE)
  expect_null(false$config$complName)
  expect_warning(zero <- CohortContrast(NULL, createOutputFiles = FALSE,
    prevalenceCutOff = 0, presenceFilter = 0), "Deprecated CohortContrast argument names")
  expect_identical(zero$config$prevalenceCutOff, 0)
  expect_identical(zero$config$presenceFilter, 0)
  expect_warning(noLimit <- CohortContrast(NULL, createOutputFiles = FALSE, topK = 0),
    "Deprecated CohortContrast argument names")
  expect_identical(noLimit$config$topK, FALSE)
  expect_error(CohortContrast(NULL, createOutputFiles = FALSE, maxConcepts = 0), "maxConcepts")
})

test_that("new names and original positional calls do not emit deprecation warnings", {
  local_legacy_argument_pipeline()
  expect_no_warning(new <- CohortContrast(NULL, createOutputFiles = FALSE,
    minEnrichmentRatio = 2, maxConcepts = 8, minTargetPrevalence = .01, studyName = "new-study"))
  expect_equal(new$config$prevalenceCutOff, 2)
  expect_equal(new$config$topK, 8)
  expect_equal(new$config$presenceFilter, .01)
  expect_identical(new$config$complName, "new-study")
  expect_no_warning(defaults <- CohortContrast(NULL, createOutputFiles = FALSE))
  expect_equal(defaults$config$prevalenceCutOff, 10)
  expect_identical(defaults$config$topK, FALSE)
  expect_equal(defaults$config$presenceFilter, .005)
  expect_no_warning(positional <- CohortContrast(NULL, NULL, NULL, tempdir(), "Condition",
    2, 8, .01, NULL, TRUE, TRUE, FALSE, FALSE, 5, FALSE, "positional-study"))
  expect_equal(positional$config$prevalenceCutOff, 2)
  expect_equal(positional$config$topK, 8)
  expect_equal(positional$config$presenceFilter, .01)
  expect_identical(positional$config$complName, "positional-study")
})

test_that("conflicting names and invalid resolved values fail before database access", {
  local_mocked_bindings(prepareCohortInputs = function(...) stop("Database was accessed"))
  expect_error(CohortContrast(NULL, prevalenceCutOff = 2, minEnrichmentRatio = 2),
    "`prevalenceCutOff` and `minEnrichmentRatio`", fixed = TRUE)
  expect_error(CohortContrast(NULL, topK = 8, maxConcepts = 8),
    "`topK` and `maxConcepts`", fixed = TRUE)
  expect_error(CohortContrast(NULL, presenceFilter = 0, minTargetPrevalence = 0),
    "`presenceFilter` and `minTargetPrevalence`", fixed = TRUE)
  expect_error(CohortContrast(NULL, complName = NULL, studyName = NULL),
    "`complName` and `studyName`", fixed = TRUE)
  expect_warning(expect_error(CohortContrast(NULL, prevalenceCutOff = -1), "minEnrichmentRatio"),
    "Deprecated CohortContrast argument names")
  expect_warning(expect_error(CohortContrast(NULL, topK = 1.5), "maxConcepts"),
    "Deprecated CohortContrast argument names")
  expect_warning(expect_error(CohortContrast(NULL, presenceFilter = 2), "minTargetPrevalence"),
    "Deprecated CohortContrast argument names")
  expect_warning(expect_error(CohortContrast(NULL, complName = "../outside"), "studyName"),
    "Deprecated CohortContrast argument names")
  expect_error(CohortContrast(NULL, maxConcetps = 8), "unused argument")
})
