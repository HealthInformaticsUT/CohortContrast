test_that("Windows summary receipts rebase mixed separators and case at directory boundaries", {
  stage <- r"(C:/Users/QA/Temp/.summary-staging\file123)"
  output <- "C:/Results/MyStudy"
  paths <- c(
    root = r"(c:\users\qa\temp\.SUMMARY-STAGING\FILE123)",
    file = r"(C:\Users\QA\Temp\.summary-staging\file123\comparisons\Self\metadata.json)",
    mixed = "c:/users/QA/temp/.summary-staging/file123/occurrences/2/table.parquet",
    sibling = r"(C:\Users\QA\Temp\.summary-staging\file123-other\metadata.json)",
    missing = NA_character_
  )
  expected <- paths
  expected[c("root", "file", "mixed")] <- c(output,
    paste0(output, "/comparisons/Self/metadata.json"),
    paste0(output, "/occurrences/2/table.parquet"))
  expect_identical(CohortContrast:::rebaseSummaryPaths(paths, stage, output, windows = TRUE), expected)
})

test_that("Windows UNC summary receipts retain share roots and suffixes", {
  paths <- c(r"(\\SERVER\Share\.STAGE\comparisons\self\metadata.json)",
    r"(\\server\share\.stage-other\metadata.json)")
  expected <- c("//server/results/study/comparisons/self/metadata.json", paths[[2L]])
  expect_identical(CohortContrast:::rebaseSummaryPaths(paths,
    r"(\\server\share\.stage\)", r"(\\server\results\study\)", windows = TRUE), expected)
})

test_that("POSIX summary receipt rebasing preserves case and literal backslashes", {
  stage <- r"(/tmp/Case\literal/stage)"
  paths <- c(paste0(stage, r"(/file\name.parquet)"),
    "/tmp/Case/literal/stage/file.parquet",
    r"(/tmp/case\literal/stage/file.parquet)",
    paste0(stage, "-other/file.parquet"), NA_character_)
  expected <- paths
  expected[[1L]] <- r"(/results/study/file\name.parquet)"
  expect_identical(CohortContrast:::rebaseSummaryPaths(paths, stage,
    "/results/study", windows = FALSE), expected)
})

test_that("nested summary receipts preserve types attributes and unrelated statistics", {
  input <- structure(list(files = c(table = r"(C:\QA\.stage\table.parquet)", absent = NA_character_),
    status = list(outputs = list(list(path = "c:/qa/.STAGE/table.parquet", state = "written"))),
    counts = c(0L, 5L), pvalues = c(NA_real_, 1e-200), flags = c(TRUE, NA),
    empty = character()), class = c("summary_receipt", "list"), note = "keep")
  original <- data.table::copy(input)
  actual <- CohortContrast:::rebaseSummaryPaths(input, "C:/QA/.stage", "C:/Results/study", windows = TRUE)
  expect_identical(input, original)
  expect_identical(attributes(actual), attributes(input))
  expect_identical(actual$files, c(table = "C:/Results/study/table.parquet", absent = NA_character_))
  expect_identical(actual$status$outputs[[1L]]$path, "C:/Results/study/table.parquet")
  expect_identical(actual[c("counts", "pvalues", "flags", "empty")],
    input[c("counts", "pvalues", "flags", "empty")])
})

test_that("published summary receipts point to the renamed directory", {
  stage <- tempfile("summary-stage-")
  output <- tempfile("summary-result-")
  dir.create(file.path(stage, "comparisons", "self"), recursive = TRUE)
  on.exit(unlink(c(stage, output), recursive = TRUE), add = TRUE)
  file <- file.path(stage, "comparisons", "self", "metadata.json")
  writeLines("published", file)
  receipt <- list(outputPath = stage, files = list(metadata = file),
    comparisons = list(self = list(files = list(metadata = file))))
  receipt <- lapply(receipt, function(value) {
    if (is.character(value)) chartr("/", "\\", value) else value
  })
  receipt$files$metadata <- chartr("/", "\\", file)
  receipt$comparisons$self$files$metadata <- chartr("/", "\\", file)
  CohortContrast:::installComparisonDirectory(stage, output)
  actual <- CohortContrast:::rebaseSummaryPaths(receipt, stage, output, windows = TRUE)
  expect_false(dir.exists(stage))
  expect_true(all(file.exists(unlist(actual$files))))
  expect_true(all(file.exists(unlist(actual$comparisons$self$files))))
  expect_identical(readLines(actual$files$metadata), "published")
})

test_that("comparison and occurrence exports publish native-separator file receipts", {
  rebase <- CohortContrast:::rebaseSummaryPaths
  local_mocked_bindings(rebaseSummaryPaths = function(value, from, to, windows = TRUE) {
    rebase(value, from, to, windows = TRUE)
  })
  local_mocked_bindings(precomputeSummaryLegacy = function(studyPath, outputPath, ...) {
    dir.create(outputPath, recursive = TRUE, showWarnings = FALSE)
    features <- nanoparquet::read_parquet(file.path(studyPath, "data_features.parquet"))
    concepts <- features[c("CONCEPT_ID", "CONCEPT_NAME", "HERITAGE")]
    concepts$patient_count <- rep(10L, nrow(concepts))
    file <- file.path(outputPath, "concept_summaries.parquet")
    nanoparquet::write_parquet(concepts, file)
    metadata <- list(mode = "summary", study_name = basename(outputPath),
      export_status = list(state = "complete", outputs = list()))
    metadataFile <- file.path(outputPath, "metadata.json")
    jsonlite::write_json(metadata, metadataFile, auto_unbox = TRUE)
    list(outputPath = chartr("/", "\\", outputPath),
      files = list(concept_summaries = chartr("/", "\\", file),
        metadata = chartr("/", "\\", metadataFile)),
      metadata = metadata, status = metadata$export_status)
  })
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched)
  output <- tempfile("summary-result-")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  result <- precomputeSummary(study, output, minCellCount = 5)
  expect_true(all(file.exists(unlist(result$files))))
  for (view in c(list(result), result$occurrenceViews)) {
    expect_true(all(file.exists(unlist(view$files))))
    for (branch in view$comparisons) {
      expect_true(all(file.exists(unlist(branch$files))))
      expect_false(any(grepl("staging", unlist(branch$files), fixed = TRUE)))
    }
  }
  summary <- readSummary(output)
  expect_named(summary$comparisons, c("self", "matched"))
  expect_named(summary$occurrenceViews, c("all", "first", "2"))
})
