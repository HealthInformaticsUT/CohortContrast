legacySelectedFeatureNames <- function(table) {
  summarized <- stats::aggregate(PREVALENCE ~ PERSON_ID + CONCEPT_NAME, data = table, FUN = mean)
  if (!nrow(summarized)) return(character())
  transformed <- tidyr::pivot_wider(summarized, names_from = "CONCEPT_NAME",
    values_from = "PREVALENCE", values_fill = 0)
  if (ncol(transformed) > 1L) colnames(transformed)[-1L] else character()
}

captureSelectedFeatureNames <- function(code) {
  warnings <- character()
  value <- tryCatch(withCallingHandlers(force(code), warning = function(warning) {
    warnings <<- c(warnings, conditionMessage(warning))
    invokeRestart("muffleWarning")
  }), error = function(error) structure(conditionMessage(error), class = "selection_reference_error"))
  list(value = value, warnings = warnings)
}

test_that("plain feature names retain aggregate ordering and missing-row semantics", {
  original <- data.frame(PERSON_ID = c("9007199254740993", "p2", "p2", "p3", NA, "p4", "p4"),
    CONCEPT_NAME = c("Zeta", "Alpha", "Zeta", "Ångström", "Unused ID", "Unused prevalence", NA),
    PREVALENCE = c(1, 2, 3, 0, 1, NA, 1))
  for (order in list(seq_len(nrow(original)), rev(seq_len(nrow(original))), c(3, 1, 7, 4, 6, 2, 5))) {
    table <- original[order, , drop = FALSE]
    expect_identical(CohortContrast:::plainSelectedFeatureNames(table), legacySelectedFeatureNames(table))
    table$PERSON_ID <- match(table$PERSON_ID, unique(table$PERSON_ID))
    expect_identical(CohortContrast:::plainSelectedFeatureNames(table), legacySelectedFeatureNames(table))
  }
  if (requireNamespace("data.table", quietly = TRUE)) {
    expect_identical(CohortContrast:::plainSelectedFeatureNames(data.table::as.data.table(original)),
      legacySelectedFeatureNames(original))
  }
})

test_that("selection extraction preserves legacy warnings, errors and special column labels", {
  ordinary <- data.frame(PERSON_ID = c("p2", "p1", "p2"), CONCEPT_NAME = c("Zeta", "Alpha", "Alpha"),
    PREVALENCE = c(1, 2, 3))
  cases <- list(ordinary, transform(ordinary, CONCEPT_NAME = factor(CONCEPT_NAME)),
    transform(ordinary, PERSON_ID = factor(PERSON_ID)), transform(ordinary, PERSON_ID = as.Date("2020-01-01") + 1:3),
    transform(ordinary, PREVALENCE = rep(NA_real_, 3)), transform(ordinary, CONCEPT_NAME = c("", "Alpha", "Alpha")),
    transform(ordinary, CONCEPT_NAME = c("PERSON_ID", "Alpha", "Alpha")),
    transform(ordinary, CONCEPT_NAME = c("..1", "Alpha", "Alpha")))
  config <- list(runChi2YTests = FALSE, runLogitTests = FALSE, prevalenceCutOff = 0, topK = FALSE)
  for (table in cases) {
    patients <- table
    patients$COHORT_DEFINITION_ID <- "target"
    patients$ABSTRACTION_LEVEL <- -1
    patients$CONCEPT_ID <- seq_len(nrow(patients))
    features <- data.frame(CONCEPT_ID = patients$CONCEPT_ID, ABSTRACTION_LEVEL = -1,
      PREVALENCE_DIFFERENCE_RATIO = 2, CHI2Y = FALSE)
    expected <- captureSelectedFeatureNames(legacySelectedFeatureNames(table))
    actual <- captureSelectedFeatureNames(CohortContrast:::reconstructSelectedFeatureData(features, patients, config))
    if (inherits(expected$value, "selection_reference_error")) {
      expect_identical(actual, expected)
    } else {
      expect_identical(actual$warnings, expected$warnings)
      expect_identical(actual$value$selectedFeatureNames, expected$value)
      expect_identical(actual$value$selectedFeatureIds, features$CONCEPT_ID)
      expect_identical(actual$value$selectedFeatures, features)
    }
  }
})
