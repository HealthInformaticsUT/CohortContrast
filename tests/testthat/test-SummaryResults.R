test_that("readSummary exposes recognised aggregates and preserves missing values", {
  root <- tempfile("cc_summary_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  summary <- data.frame(CONCEPT_ID = c("1", "2", "3"),
                        patient_count = c(0L, NA_integer_, 5L),
                        time_median = c(NA_real_, NA_real_, 4.5))
  nanoparquet::write_parquet(summary, file.path(root, "concept_summaries.parquet"))
  nanoparquet::write_parquet(summary, file.path(root, "first_occurrence_summaries.parquet"))
  nanoparquet::write_parquet(data.frame(n_shared_days = NA_integer_),
                            file.path(root, "pairwise_timing.parquet"))
  for (name in c("clustering_k3_summary", "clustering_k3_patient_burden",
                 "clustering_k10_pairwise_overlap")) {
    nanoparquet::write_parquet(summary, file.path(root, paste0(name, ".parquet")))
  }
  # These invalid files would fail if the reader attempted to open them.
  for (name in c("data_patients.parquet", "private.parquet",
                 "clustering_k3_assignments.parquet", "clustering_k3_summary_copy.parquet")) {
    writeLines("not an aggregate Parquet file", file.path(root, name))
  }
  status <- list(state = "partial", outputs = list(
    list(name = "concept_summaries", status = "written"),
    list(name = "clustering_k2_summary", status = "failed")
  ))
  jsonlite::write_json(list(export_status = status, source_path = "do-not-follow",
                            files = list(patient_data = "data_patients.parquet")),
                       file.path(root, "metadata.json"), auto_unbox = TRUE)

  result <- readSummary(root)
  expect_s3_class(result, "CohortContrastSummary")
  expect_identical(result$path, normalizePath(root, winslash = "/"))
  expect_named(result$tables, c("concept_summaries", "first_occurrence_summaries", "pairwise_timing"))
  expect_equal(result$tables$concept_summaries, summary)
  expect_true(is.na(result$tables$pairwise_timing$n_shared_days))
  expect_identical(result$status, status)
  expect_named(result$clusters, c("3", "10"))
  expect_setequal(names(result$clusters[["3"]]), c("summary", "patient_burden"))
  expect_named(result$clusters[["10"]], "pairwise_overlap")
  output <- capture.output(returned <- print(result))
  expect_identical(returned, result)
  expect_true(any(grepl("Export status: partial", output, fixed = TRUE)))
  expect_true(any(grepl("k3, k10", output, fixed = TRUE)))
  expect_false(any(grepl("<5", output, fixed = TRUE)))
})

test_that("older summaries load without optional tables or recorded status", {
  root <- tempfile("cc_legacy_summary_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  nanoparquet::write_parquet(data.frame(CONCEPT_ID = "1", time_median = 10),
                            file.path(root, "concept_summaries.parquet"))
  result <- readSummary(root)
  expect_named(result$tables, "concept_summaries")
  expect_length(result$clusters, 0)
  expect_length(result$metadata, 0)
  expect_identical(result$status$state, "unknown")
  expect_output(print(result), "Export status: unknown")
  jsonlite::write_json(list(study_name = "legacy"), file.path(root, "metadata.json"),
                       auto_unbox = TRUE)
  expect_identical(readSummary(root)$metadata$study_name, "legacy")
  expect_identical(readSummary(root)$status$state, "unknown")
})

test_that("summary input errors name the missing or unreadable file", {
  root <- tempfile("cc_incomplete_summary_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  expect_error(readSummary(NA_character_), "non-empty folder path", fixed = TRUE)
  expect_error(readSummary(c(root, root)), "non-empty folder path", fixed = TRUE)
  expect_error(readSummary(file.path(root, "absent")), "does not exist", fixed = TRUE)
  expect_error(readSummary(root), "concept_summaries.parquet", fixed = TRUE)
  writeLines("not parquet", file.path(root, "concept_summaries.parquet"))
  expect_error(readSummary(root), "Could not read concept_summaries.parquet", fixed = TRUE)
  nanoparquet::write_parquet(data.frame(CONCEPT_ID = "1"),
                            file.path(root, "concept_summaries.parquet"))
  writeLines("not json", file.path(root, "metadata.json"))
  expect_error(readSummary(root), "Could not read metadata.json", fixed = TRUE)
})
