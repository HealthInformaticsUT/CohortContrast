# Output persistence helpers

#' Save a CohortContrast Study
#'
#' Saves a patient-level result, including its configuration, feature statistics,
#' selected features and concept-mapping history. The input object is unchanged.
#' Integer64 columns are saved as decimal strings to preserve exact identifiers.
#'
#' @param data A `CohortContrastObject`, such as a result returned by
#'   [CohortContrast()], [loadCohortContrastStudy()] or [applyConceptMapping()].
#' @param path Full path to the study folder to create, not its parent directory.
#' @param overwrite Whether to replace an existing study folder. Defaults to
#'   `FALSE`. Replacement removes previous files, including stale clustering caches.
#'
#' @details
#' Files are written to a private staging folder before replacing the destination.
#' A failed write leaves an existing study folder intact. This saves patient-level
#' data; use [precomputeSummary()] to produce an aggregate export.
#' Named-comparison studies also save the shared target, every comparison and
#' the concept decision log in a versioned folder. The root files expose the
#' active comparison for compatibility with single-comparison readers.
#'
#' @return Invisibly returns the normalized full path to the saved study folder.
#' @examples
#' \dontrun{
#' saveCohortContrastStudy(result, "results/original")
#' mapped <- applyConceptMapping(result, mapping)
#' saveCohortContrastStudy(mapped, "results/mapped")
#' }
#' @md
#' @export
saveCohortContrastStudy <- function(data, path, overwrite = FALSE) {
  if (hasComparisonStudy(data) || is.list(data$comparisonSource)) data <- ensureComparisonStudy(data)
  validatePatientStudyObject(data)
  validateStudyFolderPath(path, "path")
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE.", call. = FALSE)
  }

  path <- sub("[/\\\\]+$", "", path.expand(path))
  if (!nzchar(path) || basename(path) %in% c(".", "..")) {
    stop("`path` must name a study folder, not a filesystem root or dot directory.", call. = FALSE)
  }
  if (file.exists(path) && !dir.exists(path)) {
    stop("Study path is an existing file: ", path, call. = FALSE)
  }
  if (dir.exists(path) && !overwrite) {
    stop("Study folder already exists: ", path, ". Use `overwrite = TRUE` to replace it.", call. = FALSE)
  }

  parent <- dirname(path)
  if (!dir.exists(parent) && !dir.create(parent, recursive = TRUE, showWarnings = FALSE)) {
    stop("Could not create study parent directory: ", parent, call. = FALSE)
  }
  path <- file.path(normalizePath(parent, mustWork = TRUE), basename(path))
  stage <- tempfile(paste0(".", basename(path), "-staging-"), tmpdir = dirname(path))
  if (!dir.create(stage, mode = "0700")) {
    stop("Could not create study staging directory: ", stage, call. = FALSE)
  }
  on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)

  # Versioned studies were already copied by ensureComparisonStudy above.
  # Legacy writers still need a private copy for data.table preparation.
  savedData <- if (hasComparisonStudy(data)) data else data.table::copy(data)
  studyName <- savedData$config$complName
  if (!is.character(studyName) || length(studyName) != 1L || is.na(studyName) || !nzchar(studyName)) {
    studyName <- basename(path)
    savedData$config$complName <- studyName
  }
  if (hasComparisonStudy(savedData)) {
    writeComparisonStudyArtifacts(savedData, stage, studyName, normalized = TRUE)
  } else {
    writeLegacyStudyFolder(savedData, stage, studyName)
  }

  backup <- NULL
  if (file.exists(path)) {
    if (!overwrite || !dir.exists(path)) {
      stop("Study destination appeared during saving; no files were replaced: ", path, call. = FALSE)
    }
    backup <- tempfile(paste0(".", basename(path), "-backup-"), tmpdir = dirname(path))
    if (!file.rename(path, backup)) {
      stop("Could not move the existing study folder; it has not been replaced: ", path, call. = FALSE)
    }
  }
  if (!file.rename(stage, path)) {
    if (!is.null(backup) && !file.rename(backup, path)) {
      stop("Could not install the saved study. The previous study is preserved at: ", backup, call. = FALSE)
    }
    stop("Could not install the saved study at: ", path, call. = FALSE)
  }
  if (!is.null(backup)) {
    unlink(backup, recursive = TRUE, force = TRUE)
  }
  invisible(normalizePath(path, mustWork = TRUE))
}

#' @keywords internal
validateStudyFolderPath <- function(path, argument) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("`", argument, "` must be a non-empty folder path.", call. = FALSE)
  }
  invisible(NULL)
}

#' @keywords internal
validatePatientStudyObject <- function(data) {
  if (!inherits(data, "CohortContrastObject") || !is.list(data) ||
      inherits(data, "CohortContrastSummary")) {
    stop("`data` must be a patient-level CohortContrastObject.", call. = FALSE)
  }
  if (hasComparisonStudy(data)) {
    if (!length(data$comparisons)) {
      for (component in c("data_patients", "data_initial", "data_person")) {
        if (!is.data.frame(data$target[[component]])) {
          stop("Shared target is missing ", component, ".", call. = FALSE)
        }
      }
      return(invisible(NULL))
    }
    data <- comparisonAsLegacy(data, data$activeComparison)
  }
  required <- list(
    data_patients = c("PERSON_ID", "COHORT_DEFINITION_ID", "CONCEPT_ID", "TIME_TO_EVENT"),
    data_initial = c("SUBJECT_ID", "COHORT_DEFINITION_ID"),
    data_person = "PERSON_ID",
    data_features = c("CONCEPT_ID", "CHI2Y", "ABSTRACTION_LEVEL")
  )
  for (component in names(required)) {
    if (!is.data.frame(data[[component]]) || !all(required[[component]] %in% names(data[[component]]))) {
      stop("`data$", component, "` must be a data frame containing: ",
           paste(required[[component]], collapse = ", "), ".", call. = FALSE)
    }
  }
  if (!is.list(data$config)) {
    stop("`data$config` must be a list of study settings.", call. = FALSE)
  }
  if (isFALSE(data$config$patientLevelData)) {
    stop("This save requires patient-level data, but `config$patientLevelData` is FALSE. ",
         "Use `precomputeSummary()` on a patient-level study to create an aggregate export.", call. = FALSE)
  }
  invisible(NULL)
}

#' Save workflow outputs as parquet files
#' @param data Data list object
#' @param pathToResults Parent directory for study folders
#' @param overwrite Whether to replace an existing study folder
#' @keywords internal
saveResult <- function(data, pathToResults, overwrite = FALSE) {
  studyName <- data$config$complName
  if (is.null(studyName) || !nzchar(studyName)) {
    studyName <- paste0("CohortContrast_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    data$config$complName <- studyName
  }
  studyPath <- saveCohortContrastStudy(
    createCohortContrastObject(data),
    path = file.path(pathToResults, studyName),
    overwrite = overwrite
  )
  printCustomMessage(paste0("Saved parquet study folder to ", studyPath))
  invisible(studyPath)
}
