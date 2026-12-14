test_that("active prepared artifacts keep byte identity and caller independence", {
  f <- comparison_fixture()
  study <- addComparison(addComparison(f$target, "self", comparatorData = f$self),
    "matched", comparatorData = f$matched, targetIds = paste0("t", 1:10))
  study$target$data_patients <- data.table::as.data.table(study$target$data_patients)
  for (name in names(study$comparisons)) {
    study$comparisons[[name]]$control$data_patients <- data.table::as.data.table(study$comparisons[[name]]$control$data_patients)
  }
  root <- tempfile("persistence-reuse-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  files <- c("data_patients.parquet", "data_initial.parquet", "data_person.parquet", "data_features.parquet",
    "selected_features.parquet", "selected_feature_data.json", "config.json", "metadata.json")
  for (mode in c("all", "first", "2")) {
    selected <- setOccurrenceMode(study, mode)
    before <- data.table::copy(selected)
    folder <- file.path(root, mode)
    saveCohortContrastStudy(selected, folder)
    expect_identical(selected, before)
    expect_identical(unname(tools::md5sum(file.path(folder, files))),
      unname(tools::md5sum(file.path(folder, "comparisons", "matched", files))))
    restored <- loadCohortContrastStudy(mode, root)
    expect_identical(restored$occurrenceMode, mode)
    for (name in c("self", "matched")) {
      expect_equal(getDataFeatures(restored, name), getDataFeatures(selected, name), ignore_attr = TRUE)
      expect_identical(restored$comparisons[[name]]$targetIds, selected$comparisons[[name]]$targetIds)
    }
  }
})

test_that("a prepared-copy failure preserves the previous study and cleans staging", {
  f <- comparison_fixture()
  study <- addComparison(f$target, "self", comparatorData = f$self)
  before <- data.table::copy(study)
  root <- tempfile("prepared-copy-failure-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  folder <- file.path(root, "study")
  saveCohortContrastStudy(study, folder)
  files <- list.files(folder, full.names = TRUE, recursive = TRUE, all.files = TRUE)
  hashes <- tools::md5sum(files)
  # Observe the real production save/writer while injecting an OS-copy failure
  # in a private environment, without replacing package or base bindings.
  env <- new.env(parent = asNamespace("CohortContrast"))
  env$file.copy <- function(...) FALSE
  env$writeComparisonStudyArtifacts <- CohortContrast:::writeComparisonStudyArtifacts
  environment(env$writeComparisonStudyArtifacts) <- env
  save <- saveCohortContrastStudy
  environment(save) <- env
  expect_error(save(study, folder, overwrite = TRUE), "active comparison artifacts")
  expect_identical(list.files(folder, full.names = TRUE, recursive = TRUE, all.files = TRUE), files)
  expect_identical(tools::md5sum(files), hashes)
  expect_identical(list.files(root, all.files = TRUE, no.. = TRUE), "study")
  expect_identical(study, before)
})
