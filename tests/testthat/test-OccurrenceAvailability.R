legacy_occurrence_availability <- function(data) {
  frames <- if (length(data$comparisons)) lapply(names(data$comparisons), function(name) {
    branch <- data$comparisons[[name]]
    family <- if (is.data.frame(branch$occurrenceBaseFeatures)) branch$occurrenceBaseFeatures else branch$data_features
    flat <- CohortContrast:::comparisonAsLegacy(data, name, occurrence = "all", restrictFeatures = FALSE)
    flat$data_patients[CohortContrast:::comparisonKey(flat$data_patients) %in% CohortContrast:::comparisonKey(family), , drop = FALSE]
  }) else list(data$target$data_patients)
  maximum <- 1L
  for (patients in frames) if (is.data.frame(patients) && nrow(patients)) {
    counts <- vapply(CohortContrast:::occurrencePatientGroups(patients), function(index)
      length(CohortContrast:::occurrenceTimes(patients$TIME_TO_EVENT[index])), integer(1))
    maximum <- max(maximum, min(10L, max(counts)))
  }
  c("all", "first", if (maximum >= 2L) as.character(seq.int(2L, maximum)))
}

availability_fixture <- function() {
  data.frame(PERSON_ID = c("9007199254740992", "9007199254740992", "9007199254740993", "9007199254740993"),
    COHORT_DEFINITION_ID = c("target", "control", "target", "target"), CONCEPT_ID = 100,
    HERITAGE = c("condition_occurrence", "condition_occurrence", "visit_detail", "condition_occurrence"),
    ABSTRACTION_LEVEL = c(-1, -1, -1, 1), PREVALENCE = c(0, NA_real_, 1, 1),
    TIME_TO_EVENT = I(list(1:5, 6:10, c(0, 0, NA, Inf), NULL)))
}

availability_study <- function(patients) list(target = list(data_patients = patients), comparisons = list())

test_that("availability counts distinct times within full clinical and cohort keys", {
  patients <- availability_fixture()
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)),
    c("all", "first", as.character(2:5)))
  duplicate <- rbind(patients[1, , drop = FALSE], patients[1, , drop = FALSE])
  duplicate$TIME_TO_EVENT <- I(list(c(1, 1, 3), c(3, 5, 7)))
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(duplicate)),
    c("all", "first", "2", "3", "4"))
  patients$PREVALENCE <- 0
  patients$TIME_TO_EVENT[[1L]] <- 1:25
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)),
    c("all", "first", as.character(2:10)))
})

test_that("plain availability reuses batched timing counts without per-group sorting", {
  patients <- availability_fixture()
  patients$TIME_TO_EVENT[[4L]] <- NA
  expected <- legacy_occurrence_availability(availability_study(patients))
  calls <- 0L
  original <- CohortContrast:::occurrenceTimes
  testthat::local_mocked_bindings(occurrenceTimes = function(values) {
    calls <<- calls + 1L
    original(values)
  }, .package = "CohortContrast")
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)), expected)
  expect_identical(calls, 0L)
})

test_that("availability keeps unknown, empty, logical and unused prevalence semantics", {
  patients <- availability_fixture()
  patients$PREVALENCE <- NA_real_
  patients$TIME_TO_EVENT <- I(list(NULL, numeric(), NA, c(NaN, Inf, -Inf)))
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)), c("all", "first"))
  patients$PREVALENCE <- c(FALSE, NA, TRUE, FALSE)
  patients$TIME_TO_EVENT <- I(list(c(FALSE, TRUE, NA), NA, NULL, logical()))
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)), c("all", "first", "2"))
  for (prevalence in list(factor(c("a", "b", "a", "b")), I(list(NULL, 0, NA_real_, 1)), rep(1 + 0i, 4))) {
    patients$PREVALENCE <- prevalence
    expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)),
      legacy_occurrence_availability(availability_study(patients)))
  }
})

test_that("availability retains legacy timing coercion and warning behavior", {
  values <- list(as.Date(c("2020-01-01", "2020-01-02")), factor(c("a", "b")),
    c(1 + 2i, 7 + 0i), c("1", "bad"), list(1, 2), matrix(1:4, 2))
  for (value in values) {
    patients <- availability_fixture()[1, , drop = FALSE]
    patients$TIME_TO_EVENT[[1L]] <- value
    warnings <- referenceWarnings <- character()
    actual <- withCallingHandlers(CohortContrast:::occurrenceAvailableModes(availability_study(patients)),
      warning = function(w) {warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")})
    expected <- withCallingHandlers(legacy_occurrence_availability(availability_study(patients)),
      warning = function(w) {referenceWarnings <<- c(referenceWarnings, conditionMessage(w)); invokeRestart("muffleWarning")})
    expect_identical(actual, expected)
    expect_identical(warnings, referenceWarnings)
  }
})

test_that("availability keeps missing and factor keys, input ownership and errors", {
  patients <- availability_fixture()
  patients$PERSON_ID[[1L]] <- NA_character_
  patients$ABSTRACTION_LEVEL[[2L]] <- NA_real_
  patients$HERITAGE <- factor(patients$HERITAGE, levels = c("unused", "visit_detail", "condition_occurrence"))
  before <- data.table::copy(patients)
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients)),
    legacy_occurrence_availability(availability_study(patients)))
  expect_identical(patients, before)
  expect_identical(CohortContrast:::occurrenceAvailableModes(availability_study(patients[FALSE, , drop = FALSE])), c("all", "first"))
  patients$TIME_TO_EVENT <- NULL
  expect_error(CohortContrast:::occurrenceAvailableModes(availability_study(patients)), "patient concept records with timing lists")
})

test_that("availability respects comparison target subsets and retained families", {
  fixture <- comparison_fixture()
  index <- fixture$target$target$data_patients$PERSON_ID == "t20"
  fixture$target$target$data_patients$TIME_TO_EVENT[index] <- I(list(1:10))
  study <- addComparison(fixture$target, "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:10))
  expect_identical(CohortContrast:::occurrenceAvailableModes(study), c("all", "first", "2"))
  study <- addComparison(study, "self", comparatorData = fixture$self)
  expect_identical(CohortContrast:::occurrenceAvailableModes(study), c("all", "first", as.character(2:10)))
  branch <- study$comparisons$self
  family <- if (is.data.frame(branch$occurrenceBaseFeatures)) branch$occurrenceBaseFeatures else branch$data_features
  study$comparisons$self$occurrenceBaseFeatures <- family[family$CONCEPT_ID != 103, , drop = FALSE]
  expect_identical(CohortContrast:::occurrenceAvailableModes(study), c("all", "first", "2"))
  expect_identical(CohortContrast:::occurrenceAvailableModes(study), legacy_occurrence_availability(study))
})
