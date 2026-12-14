test_that("readable analysis arguments reach the existing analysis settings", {
  seen <- new.env(parent = emptyenv())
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
    createDataFeatures = function(data, topK) {
      seen$limit <- topK
      data
    },
    handleTests = function(data, presenceFilter, ...) {
      seen$prevalence <- presenceFilter
      data
    },
    handleFeatureSelection = function(data, prevalenceCutOff, ...) {
      seen$enrichment <- prevalenceCutOff
      data
    },
    finalizeCohortContrastData = function(data) data,
    runOptionalWorkflowSteps = function(data, ...) list(data = data, stepsApplied = FALSE),
    createPathToResults = function(...) NULL,
    saveResult = function(data, pathToResults, overwrite = FALSE) {
      seen$saved <- seen$saved + 1L
      seen$overwrite <- overwrite
    }
  )
  seen$saved <- 0L
  result <- CohortContrast(
    cdm = NULL, pathToResults = tempdir(),
    studyName = basename(tempfile("cc_interface_")),
    minEnrichmentRatio = 2, minTargetPrevalence = .01, maxConcepts = 8,
    overwrite = TRUE
  )
  expect_equal(seen$limit, 8)
  expect_equal(seen$prevalence, .01)
  expect_equal(seen$enrichment, 2)
  expect_equal(result$config$topK, 8)
  expect_equal(result$config$prevalenceCutOff, 2)
  expect_equal(result$config$presenceFilter, .01)
  expect_match(result$config$complName, "^cc_interface_")
  expect_identical(seen$saved, 1L)
  expect_true(seen$overwrite)
})

test_that("invalid analysis settings and existing outputs fail before database access", {
  expect_error(CohortContrast(NULL, minTargetPrevalence = 5), "minTargetPrevalence")
  expect_error(CohortContrast(NULL, minEnrichmentRatio = -1), "minEnrichmentRatio")
  expect_error(CohortContrast(NULL, maxConcepts = 1.5), "maxConcepts")
  expect_error(CohortContrast(NULL, maxConcepts = 0), "maxConcepts")
  expect_error(CohortContrast(NULL, studyName = "../outside"), "studyName")
  expect_error(CohortContrast(NULL, overwrite = NA), "overwrite")
  root <- tempfile("cc_existing_")
  dir.create(file.path(root, "study"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE))
  expect_error(CohortContrast(NULL, pathToResults = root, studyName = "study"), "overwrite")
  expect_true(dir.exists(file.path(root, "study")))
})
