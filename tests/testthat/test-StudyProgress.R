test_that("aggregate progress is opt-in and accepts only fixed typed observations", {
  previous <- options(CohortContrast.progress = NULL)
  on.exit(options(previous), add = TRUE)
  expect_invisible(CohortContrast:::reportStudyProgress("save_study", 0L, 2L, "occurrence_views"))
  events <- list()
  options(CohortContrast.progress = function(...) events[[length(events) + 1L]] <<- list(...))
  CohortContrast:::reportStudyProgress("save_study", 0, 2, "occurrence_views")
  CohortContrast:::reportStudyProgress("save_study", 2L, 2L, "occurrence_views")
  expect_identical(events, list(list(stage = "save_study", completed = 0L, total = 2L, unit = "occurrence_views"),
    list(stage = "save_study", completed = 2L, total = 2L, unit = "occurrence_views")))
  invalid <- list(list("private-study", 0, 2, "occurrence_views"), list("save_study", TRUE, 2, "occurrence_views"),
    list("save_study", 1.5, 2, "occurrence_views"), list("save_study", -1, 2, "occurrence_views"),
    list("save_study", 3, 2, "occurrence_views"), list("save_study", 0, 10001, "occurrence_views"),
    list("save_study", 0, 2, "patients"), list("save_study", 0, NULL, "occurrence_views"))
  for (args in invalid) do.call(CohortContrast:::reportStudyProgress, args)
  expect_length(events, 2L)
})

test_that("writer progress completes each occurrence without changing saved clinical data", {
  previous <- options(CohortContrast.progress = NULL)
  on.exit(options(previous), add = TRUE)
  f <- comparison_fixture()
  study <- addComparison(addComparison(f$target, "self", comparatorData = f$self), "matched", comparatorData = f$matched)
  study <- setOccurrenceMode(study, 2)
  before <- data.table::copy(study)
  folder <- tempfile("study-progress-");dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  events <- list()
  options(CohortContrast.progress = function(...) events[[length(events) + 1L]] <<- list(...))
  saveCohortContrastStudy(study, file.path(folder, "observed"))
  saveEvents <- Filter(function(event) event$stage == "save_study", events)
  expect_identical(vapply(saveEvents, `[[`, integer(1), "completed"), 0:3)
  expect_true(all(vapply(saveEvents, `[[`, integer(1), "total") == 3L))
  expect_true(all(vapply(saveEvents, `[[`, character(1), "unit") == "occurrence_views"))
  options(CohortContrast.progress = function(...) stop("observer failure"))
  expect_silent(saveCohortContrastStudy(study, file.path(folder, "throwing")))
  options(CohortContrast.progress = function(...) warning("observer warning"))
  expect_silent(saveCohortContrastStudy(study, file.path(folder, "warning")))
  expect_identical(study, before)
  a <- loadCohortContrastStudy("observed", folder)
  for (saved in c("throwing", "warning")) {
    b <- loadCohortContrastStudy(saved, folder)
    expect_equal(a$target$data_patients, b$target$data_patients, ignore_attr = TRUE)
    for (name in c("self", "matched")) {
      expect_equal(a$comparisons[[name]]$control$data_patients, b$comparisons[[name]]$control$data_patients, ignore_attr = TRUE)
      expect_equal(getDataFeatures(a, name), getDataFeatures(b, name), ignore_attr = TRUE)
    }
  }
})
