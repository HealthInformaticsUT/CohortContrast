#' Read CohortContrast Aggregate Results
#'
#' Read the aggregate Parquet tables in a summary folder produced by
#' [precomputeSummary()]. No Python session or viewer is needed.
#'
#' @param path Path to an extracted summary folder containing
#'   `concept_summaries.parquet`.
#'
#' @return A `CohortContrastSummary` list with these components:
#' \describe{
#'   \item{path}{The normalised summary folder path.}
#'   \item{tables}{Available aggregate tables, named by filename without the
#'     `.parquet` suffix.}
#'   \item{clusters}{Available clustering results, named `"2"`, `"3"` and so on.
#'     Each contains the available `summary`, `pairwise_overlap` and
#'     `patient_burden` tables for that number of clusters.}
#'   \item{metadata}{The contents of `metadata.json` as a nested list, or an
#'     empty list when that file is absent.}
#'   \item{status}{The recorded export status. Older folders without this
#'     information have `state = "unknown"`.}
#'   \item{comparisons}{Saved aggregate views keyed by comparison name. Older
#'     folders are exposed as one `"default"` view.}
#'   \item{activeComparison}{Name of the currently selected aggregate view.}
#'   \item{concept_log}{Concept-only decision history, without patient records
#'     or detailed statistical evidence.}
#'   \item{occurrenceMode}{The active occurrence analysis: \code{"all"},
#'     \code{"first"}, or an occurrence number from 2 to 10.}
#'   \item{occurrenceViews}{When provided by the export, complete aggregate
#'     occurrence views selectable with [setOccurrenceMode()].}
#'   \item{timeOriginDays}{The fixed day offset used for event timing, when
#'     recorded by the export. Zero means the original cohort start.}
#' }
#'
#' @details
#' Only the package's recognised aggregate filenames are read. Patient-level
#' files, unknown files and file paths recorded in metadata are not followed.
#' Optional tables are omitted when absent, so older summaries remain readable.
#'
#' Missing values are kept as `NA`. A missing statistic can mean suppression,
#' insufficient support or an undefined calculation. The reader does not replace
#' missing statistics with `"<5"` or with zero. The export status describes the
#' recorded export run, rather than a new assessment of the folder's completeness.
#'
#' @examples
#' \dontrun{
#' results <- readSummary("results/my_study_summary")
#' results$tables$concept_summaries
#' results$tables$pairwise_timing
#' results$clusters[["3"]]$patient_burden
#' }
#' @md
#' @export
readSummary <- function(path) {
  readSummaryBundle(path)
}

readSummaryBundle <- function(path, loadOccurrenceViews = TRUE) {
  validateStudyFolderPath(path, "path")
  if (!dir.exists(path)) stop("Summary folder does not exist: ", path, call. = FALSE)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  manifest <- readComparisonManifest(path, "summary")
  if (is.null(manifest)) {
    flat <- readSummaryFolder(path)
    comparisons <- list(default = flat)
    active <- "default"
  } else {
    if (!length(manifest$comparisons)) stop("Summary manifest contains no comparisons.", call. = FALSE)
    comparisons <- list()
    for (entry in manifest$comparisons) {
      branch <- readSummaryFolder(comparisonDiskFolder(path, entry$name))
      branch$comparison <- entry$name
      branch$revision <- entry$revision
      comparisons[[entry$name]] <- branch
    }
    active <- manifest$active_comparison
    flat <- comparisons[[active]]
    rejectComparisonFileLinks(file.path(path, "metadata.json"))
    rootMetadata <- jsonlite::fromJSON(file.path(path, "metadata.json"), simplifyVector = FALSE)
    if (!is.null(rootMetadata$occurrence_mode) && !is.null(manifest$occurrence_mode) &&
        !identical(rootMetadata$occurrence_mode, manifest$occurrence_mode)) {
      stop("Summary metadata occurrence mode does not match its manifest.", call. = FALSE)
    }
    for (field in intersect(c("study_name", "original_study_name", "export_status", "time_origin_days"), names(rootMetadata))) {
      flat$metadata[[field]] <- rootMetadata[[field]]
    }
    flat$metadata$active_comparison <- active
    flat$status <- flat$metadata$export_status
  }
  flat$path <- path
  flat$schemaVersion <- if (is.null(manifest)) 1L else 2L
  flat$comparisons <- comparisons
  flat$activeComparison <- active
  rejectComparisonFileLinks(file.path(path, "concept_log.parquet"))
  flat$concept_log <- summaryConceptLog(readStudyParquetComponent(path, "concept_log"))
  flat$data_features <- if (is.data.frame(flat$tables$data_features_summary)) flat$tables$data_features_summary else data.frame()
  flat$comparisonManifest <- manifest
  if (!is.null(manifest$time_origin_days)) flat$timeOriginDays <- manifest$time_origin_days
  origin <- studyTimeOriginDays(flat)
  if (length(timeOriginSettings(flat))) flat$timeOriginDays <- origin
  flat$occurrenceMode <- if (!is.null(manifest$occurrence_mode)) manifest$occurrence_mode else if (
    !is.null(flat$metadata$occurrence_mode)) flat$metadata$occurrence_mode else "all"
  flat$occurrenceMode <- normalizeOccurrenceMode(flat$occurrenceMode)
  for (name in names(flat$comparisons)) {
    branch <- flat$comparisons[[name]]
    if (!is.null(branch$metadata$occurrence_mode) &&
        !identical(branch$metadata$occurrence_mode, flat$occurrenceMode)) {
      stop("Comparison summary occurrence mode does not match its manifest.", call. = FALSE)
    }
    validateOccurrenceFeatures(branch$tables$data_features_summary, flat$occurrenceMode,
      required = !is.null(manifest$occurrence_views))
    validateOccurrenceFeatures(branch$tables$concept_summaries, flat$occurrenceMode, required = FALSE)
    flat$comparisons[[name]]$occurrenceMode <- flat$occurrenceMode
  }
  if (!is.null(manifest$occurrence_views)) {
    if (!loadOccurrenceViews) stop("Occurrence sidecars must not contain nested occurrence views.", call. = FALSE)
    modes <- names(manifest$occurrence_views)
    flat$occurrenceViews <- lapply(modes, function(mode) {
      view <- readSummaryBundle(occurrenceDiskFolder(path, mode), loadOccurrenceViews = FALSE)
      if (!identical(view$occurrenceMode, mode)) stop("Occurrence sidecar mode does not match its manifest path.", call. = FALSE)
      if (!setequal(names(view$comparisons), names(flat$comparisons))) {
        stop("Occurrence views must contain the same comparison names.", call. = FALSE)
      }
      if (studyTimeOriginDays(view) != origin) {
        stop("Occurrence summary time origin does not match its study.", call. = FALSE)
      }
      view
    })
    names(flat$occurrenceViews) <- modes
  }
  flat
}

setSummaryOccurrenceMode <- function(data, mode) {
  mode <- normalizeOccurrenceMode(mode)
  if (!inherits(data, "CohortContrastSummary")) stop("Expected a CohortContrastSummary.", call. = FALSE)
  current <- if (is.null(data$occurrenceMode)) "all" else data$occurrenceMode
  if (identical(mode, current)) return(data.table::copy(data))
  if (is.null(data$occurrenceViews[[mode]])) {
    stop("This summary cannot switch to the requested occurrence analysis. Re-export it from patient data to provide that occurrence view.", call. = FALSE)
  }
  result <- data.table::copy(data$occurrenceViews[[mode]])
  identity <- data$metadata[intersect(c("study_name", "original_study_name"), names(data$metadata))]
  result$path <- data$path
  result$occurrenceViews <- data$occurrenceViews
  result$occurrenceMode <- mode
  result$concept_log <- data$concept_log
  result <- setActiveSummaryComparison(result, data$activeComparison)
  for (field in names(identity)) result$metadata[[field]] <- identity[[field]]
  result$metadata$occurrence_mode <- mode
  result
}

# Return a single summary without recursive comparison references.
comparisonSummary <- function(data, name = NULL) {
  if (!inherits(data, "CohortContrastSummary")) stop("Expected a CohortContrastSummary.", call. = FALSE)
  if (is.null(name)) name <- data$activeComparison
  if (is.null(data$comparisons)) {
    if (!is.null(name) && !name %in% c("default", data$comparison)) stop("Unknown comparison: ", name, call. = FALSE)
    return(data)
  }
  if (!is.character(name) || length(name) != 1L || !name %in% names(data$comparisons)) {
    stop("Unknown comparison: ", paste(name, collapse = ", "), call. = FALSE)
  }
  branch <- data$comparisons[[name]]
  branch$data_features <- if (is.data.frame(branch$tables$data_features_summary)) branch$tables$data_features_summary else data.frame()
  branch$concept_log <- data$concept_log
  branch$comparison <- name
  branch
}

setActiveSummaryComparison <- function(data, name) {
  branch <- comparisonSummary(data, name)
  identity <- data$metadata[intersect(c("study_name", "original_study_name"), names(data$metadata))]
  exportStatus <- data$status
  for (field in c("tables", "clusters", "metadata", "status", "data_features")) data[[field]] <- branch[[field]]
  for (field in names(identity)) data$metadata[[field]] <- identity[[field]]
  data$metadata$active_comparison <- name
  data$metadata$export_status <- exportStatus
  data$status <- exportStatus
  data$activeComparison <- name
  data
}

readSummaryFolder <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be one non-empty folder path.", call. = FALSE)
  }
  if (!dir.exists(path)) {
    stop("Summary folder does not exist: ", path, call. = FALSE)
  }
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  required <- file.path(path, "concept_summaries.parquet")
  if (!file.exists(required)) {
    stop("Summary folder must contain concept_summaries.parquet.", call. = FALSE)
  }

  read_table <- function(filename) {
    rejectComparisonFileLinks(file.path(path, filename))
    tryCatch(
      as.data.frame(nanoparquet::read_parquet(file.path(path, filename))),
      error = function(error) {
        stop("Could not read ", filename, ": ", conditionMessage(error), call. = FALSE)
      }
    )
  }
  table_names <- c(
    "concept_summaries", "ordinal_summaries", "first_occurrence_summaries",
    "occurrence_counts", "patient_burden", "pairwise_timing",
    "complementaryMappingTable", "data_features_summary"
  )
  table_names <- table_names[file.exists(file.path(path, paste0(table_names, ".parquet")))]
  tables <- stats::setNames(lapply(paste0(table_names, ".parquet"), read_table), table_names)

  pattern <- "^clustering_k([0-9]+)_(summary|pairwise_overlap|patient_burden)\\.parquet$"
  cluster_files <- list.files(path, pattern = pattern)
  clusters <- list()
  if (length(cluster_files)) {
    k_names <- sub(pattern, "\\1", cluster_files)
    component_names <- sub(pattern, "\\2", cluster_files)
    ordered_k <- unique(k_names[order(as.numeric(k_names), k_names)])
    for (k in ordered_k) {
      files <- cluster_files[k_names == k]
      components <- component_names[k_names == k]
      clusters[[k]] <- stats::setNames(lapply(files, read_table), components)
    }
  }

  metadata_file <- file.path(path, "metadata.json")
  rejectComparisonFileLinks(metadata_file)
  metadata <- if (file.exists(metadata_file)) {
    tryCatch(
      jsonlite::fromJSON(metadata_file, simplifyVector = FALSE),
      error = function(error) {
        stop("Could not read metadata.json: ", conditionMessage(error), call. = FALSE)
      }
    )
  } else {
    list()
  }
  if (!is.list(metadata)) {
    stop("metadata.json must contain a JSON object.", call. = FALSE)
  }
  status <- metadata$export_status
  if (is.null(status)) {
    status <- list(state = "unknown", outputs = list())
  }
  structure(list(path = path, tables = tables, clusters = clusters,
                 metadata = metadata, status = status),
            class = "CohortContrastSummary")
}

#' @export
print.CohortContrastSummary <- function(x, ...) {
  status <- if (is.list(x$status)) x$status$state else x$status
  if (!is.character(status) || length(status) != 1L || is.na(status)) {
    status <- "unknown"
  }
  cat("CohortContrast summary\n")
  if (length(x$comparisons)) {
    cat("  Comparisons: ", paste(names(x$comparisons), collapse = ", "), "\n", sep = "")
    cat("  Active comparison: ", x$activeComparison, "\n", sep = "")
  }
  cat("  Export status: ", status, "\n", sep = "")
  cat("  Tables: ", paste(names(x$tables), collapse = ", "), "\n", sep = "")
  cat("  Cluster results: ",
      if (length(x$clusters)) paste(paste0("k", names(x$clusters)), collapse = ", ") else "none",
      "\n", sep = "")
  invisible(x)
}
