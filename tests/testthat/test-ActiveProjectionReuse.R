active_projection_reference <- function(data, mode) {
  project <- CohortContrast:::projectActiveComparison
  testthat::with_mocked_bindings(setOccurrenceMode(data, mode),
    projectActiveComparison = function(data, prepared = NULL) project(data), .package = "CohortContrast")
}

active_projection_normalize <- function(data) {
  for (name in names(data$comparisons)) data$comparisons[[name]]$updatedAt <- "<volatile>"
  data
}

active_projection_fixture <- function() {
  fixture <- comparison_fixture()
  rename <- function(role, old, new) {
    for (field in c("data_patients", "data_initial", "data_person")) {
      column <- if (field == "data_initial") "SUBJECT_ID" else "PERSON_ID"
      role[[field]][[column]][role[[field]][[column]] == old] <- new
    }
    role
  }
  fixture$target$target <- rename(fixture$target$target, "t1", "9007199254740992")
  fixture$target$target <- rename(fixture$target$target, "t2", "9007199254740993")
  fixture$self <- rename(fixture$self, "c1", "9007199254740992")
  for (field in c("data_patients", "data_initial", "data_person")) fixture$target[[field]] <- fixture$target$target[[field]]
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched,
    targetIds = c("9007199254740992", "9007199254740993", paste0("t", 3:15)))
  study$comparisons$self$config$metadata <- list(label = "preserved", values = c(1, 2))
  study$comparisons$matched$config$customSetting <- list(enabled = FALSE, names = c("a", "b"))
  list(study = setOccurrenceMode(study, 2), fixture = fixture)
}

test_that("one active projection is reused without skipping branch statistics or revisions", {
  study <- active_projection_fixture()$study
  before <- data.table::copy(study)
  projection <- CohortContrast:::occurrencePatients
  statistics <- CohortContrast:::mappedConceptStatistics
  projects <- stats <- 0L
  actual <- testthat::with_mocked_bindings(setOccurrenceMode(study, 2),
    occurrencePatients = function(...) {projects <<- projects + 1L; projection(...)},
    mappedConceptStatistics = function(...) {stats <<- stats + 1L; statistics(...)}, .package = "CohortContrast")
  expect_identical(projects, 2L)
  expect_identical(stats, 2L)
  expect_identical(actual$revision, study$revision + 1L)
  for (name in names(study$comparisons)) expect_identical(actual$comparisons[[name]]$revision,
    study$comparisons[[name]]$revision + 1L)
  expect_identical(actual$target$revision, study$target$revision)
  expect_identical(study, before)
  expect_false("prepared" %in% names(actual))
  expect_false(any(vapply(actual$comparisons, function(branch) "projection" %in% names(branch), logical(1))))
})

test_that("all occurrence modes retain complete study values with first and last active branches", {
  study <- active_projection_fixture()$study
  for (name in c("self", "matched")) {
    selected <- setActiveComparison(study, name)
    for (mode in c("all", "first", as.character(2:10))) {
      expect_identical(active_projection_normalize(setOccurrenceMode(selected, mode)),
        active_projection_normalize(active_projection_reference(selected, mode)))
    }
  }
  expect_true(all(c("9007199254740992", "9007199254740993") %in% study$target$data_initial$SUBJECT_ID))
})

test_that("changed feature keys fall back to materialization and empty views stay valid", {
  study <- active_projection_fixture()$study
  study$comparisons$matched$data_features <- study$comparisons$matched$data_features[-1L, , drop = FALSE]
  original <- CohortContrast:::occurrencePatients
  calls <- 0L
  actual <- testthat::with_mocked_bindings(setOccurrenceMode(study, 2),
    occurrencePatients = function(...) {calls <<- calls + 1L; original(...)}, .package = "CohortContrast")
  expect_identical(calls, 3L)
  expect_identical(active_projection_normalize(actual), active_projection_normalize(active_projection_reference(study, 2)))
  empty <- removeConcepts(active_projection_fixture()$study,
    unique(study$target$data_patients$CONCEPT_ID), "Empty retained view", sourceComparison = "self")
  for (mode in c("all", "first", 2, 10)) {
    actual <- setOccurrenceMode(empty, mode)
    expect_equal(nrow(actual$data_patients), 0)
    expect_identical(active_projection_normalize(actual), active_projection_normalize(active_projection_reference(empty, mode)))
  }
})

test_that("target-only and mapped studies retain canonical evidence and selection after additions", {
  data <- active_projection_fixture()
  mapped <- applyConceptMapping(data$study,
    data.frame(CONCEPT_ID = 101, NEW_CONCEPT_ID = 900, NEW_CONCEPT_NAME = "Mapped condition"))
  mapped <- removeConcepts(mapped, 102, "Remove procedure globally", sourceComparison = "self")
  mapped <- addComparison(mapped, "later", comparatorData = data$fixture$self)
  for (study in list(data$fixture$target, mapped)) for (mode in c("all", "first", as.character(2:10))) {
    before <- data.table::copy(study)
    expect_identical(active_projection_normalize(setOccurrenceMode(study, mode)),
      active_projection_normalize(active_projection_reference(study, mode)))
    expect_identical(study, before)
  }
})
