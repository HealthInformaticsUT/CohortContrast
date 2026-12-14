# A time origin changes display coordinates, never the retained study window.

validateTimeOriginDays <- function(offsetDays, argument = "offsetDays") {
  if (!is.numeric(offsetDays) || inherits(offsetDays, "integer64") ||
      length(offsetDays) != 1L || is.na(offsetDays) ||
      !is.finite(offsetDays) || offsetDays != trunc(offsetDays)) {
    stop(argument, " must be one finite whole number of days.", call. = FALSE)
  }
  as.numeric(offsetDays)
}

timeOriginSettings <- function(data) {
  if (!is.list(data)) return(list())
  settings <- list()
  collect <- function(value, prefix) {
    if (!is.list(value)) return(invisible(NULL))
    for (field in c("timeOriginDays", "time_origin_days")) {
      if (!is.null(value[[field]])) settings[[paste0(prefix, field)]] <<- value[[field]]
    }
    for (field in c("config", "metadata")) {
      if (is.list(value[[field]])) collect(value[[field]], paste0(prefix, field, "$"))
    }
    invisible(NULL)
  }
  collect(data, "data$")
  collect(data$target, "data$target$")
  if (is.list(data$comparisons)) for (name in names(data$comparisons)) {
    branch <- data$comparisons[[name]]
    collect(branch, paste0("data$comparisons$", name, "$"))
    collect(branch$control, paste0("data$comparisons$", name, "$control$"))
  }
  settings
}

studyTimeOriginDays <- function(data) {
  settings <- timeOriginSettings(data)
  if (!length(settings)) return(0)
  values <- vapply(names(settings), function(name) validateTimeOriginDays(settings[[name]], name), numeric(1))
  if (length(unique(values)) != 1L) {
    stop("Conflicting time-origin metadata. All declared timeOriginDays/time_origin_days values must agree.", call. = FALSE)
  }
  unname(values[[1L]])
}

updateTimeOriginSettings <- function(data, offsetDays, canonical = TRUE) {
  if (!is.list(data)) return(data)
  if (canonical || "timeOriginDays" %in% names(data)) data$timeOriginDays <- offsetDays
  if ("time_origin_days" %in% names(data)) data$time_origin_days <- offsetDays
  for (field in c("config", "metadata")) {
    if (is.list(data[[field]])) {
      data[[field]] <- updateTimeOriginSettings(data[[field]], offsetDays, canonical = field == "config")
    }
  }
  data
}

tagStudyTimeOrigin <- function(data, offsetDays) {
  data <- updateTimeOriginSettings(data, offsetDays)
  data$target <- updateTimeOriginSettings(data$target, offsetDays)
  if (!is.list(data$target$config)) data$target$config <- list()
  data$target$config$timeOriginDays <- offsetDays
  for (name in names(data$comparisons)) {
    branch <- updateTimeOriginSettings(data$comparisons[[name]], offsetDays, canonical = FALSE)
    if (!is.list(branch$config)) branch$config <- list()
    branch$config$timeOriginDays <- offsetDays
    branch$control <- updateTimeOriginSettings(branch$control, offsetDays)
    data$comparisons[[name]] <- branch
  }
  data
}

shiftTimeOriginTable <- function(frame, delta) {
  if (!is.data.frame(frame) || !"TIME_TO_EVENT" %in% names(frame) || delta == 0) return(frame)
  shift <- function(value) {
    if (is.null(value)) return(NULL)
    if (is.list(value)) return(lapply(value, shift))
    if (!is.numeric(value) && !(is.logical(value) && all(is.na(value)))) {
      stop("Time-origin changes require numeric TIME_TO_EVENT values.", call. = FALSE)
    }
    result <- value - delta
    if (any(is.finite(value) & !is.finite(result))) {
      stop("The requested time origin exceeds the supported timing range.", call. = FALSE)
    }
    result
  }
  result <- data.table::copy(frame)
  values <- result$TIME_TO_EVENT
  shifted <- shift(values)
  if (inherits(values, "AsIs")) shifted <- I(shifted)
  result$TIME_TO_EVENT <- shifted
  result
}

#' Set a Fixed Study Time Origin
#'
#' @param data A patient-level CohortContrast result or prepared target study.
#' @param offsetDays One finite whole number of days from the original cohort
#'   start to the new time origin. Positive values move day zero later; negative
#'   values move it earlier. The same offset applies to every target and comparator.
#' @return A copied study with timing relative to the requested origin.
#' @details
#' This is an absolute setting relative to each patient's original cohort start,
#' not an additional shift. For example, `offsetDays = 90` changes a recorded time
#' of 100 to 10. Calling it again with 90 leaves the study unchanged; zero restores
#' the original coordinates. The origin date is `COHORT_START_DATE + offsetDays`.
#'
#' Original cohort dates, extraction windows, patients, event counts, statistical
#' tests, and occurrence ranks are retained. The function does not retrieve events
#' outside the extracted window. Age remains defined at the original cohort start.
#' New CDM comparators are aligned automatically. Offline comparator tables are
#' assumed to use the original cohort start unless they declare `timeOriginDays`
#' at their top level or in `config`; stored canonical control tables retain this tag.
#'
#' Existing aggregate summaries must be regenerated from patient-level data after
#' changing the origin. Bins relative to day zero, such as weekly burden, can change.
#' @export
#' @examples
#' \dontrun{
#' shifted <- setTimeOrigin(study, offsetDays = 90)
#' original <- setTimeOrigin(shifted, offsetDays = 0)
#' }
setTimeOrigin <- function(data, offsetDays = 90) {
  offsetDays <- validateTimeOriginDays(offsetDays)
  if (inherits(data, "CohortContrastSummary")) {
    stop("setTimeOrigin requires patient-level data. Change the patient-level study and re-export the summary.", call. = FALSE)
  }
  previousOrigin <- studyTimeOriginDays(data)
  result <- ensureComparisonStudy(data)
  if (length(timeOriginSettings(data)) || offsetDays != 0) {
    result <- tagStudyTimeOrigin(result, offsetDays)
  }
  if (offsetDays == previousOrigin) return(result)
  delta <- offsetDays - previousOrigin
  if (!is.finite(delta)) stop("The requested time-origin change exceeds the supported timing range.", call. = FALSE)

  result$target$data_patients <- shiftTimeOriginTable(result$target$data_patients, delta)
  result$target$revision <- as.integer(result$target$revision) + 1L
  result$target$derived <- NULL
  result$target$cache <- NULL

  now <- comparisonTimestamp()
  for (name in names(result$comparisons)) {
    branch <- result$comparisons[[name]]
    branch$control$data_patients <- shiftTimeOriginTable(branch$control$data_patients, delta)
    branch$data_features <- shiftTimeOriginTable(branch$data_features, delta)
    branch$occurrenceBaseFeatures <- shiftTimeOriginTable(branch$occurrenceBaseFeatures, delta)
    branch$occurrenceFeatures <- NULL
    branch$occurrenceSelections <- NULL
    branch$revision <- as.integer(branch$revision) + 1L
    branch$targetRevision <- result$target$revision
    branch$updatedAt <- now
    branch$derived <- NULL
    branch$cache <- NULL
    result$comparisons[[name]] <- branch
    flat <- comparisonAsLegacy(result, name)
    result$comparisons[[name]]$selectedFeatureData <- reconstructSelectedFeatureData(
      branch$data_features, flat$data_patients, branch$config)
  }
  result$revision <- as.integer(result$revision) + 1L
  result$derived <- NULL
  result$cache <- NULL
  if (length(result$comparisons)) return(projectActiveComparison(result))

  result$data_patients <- occurrencePatients(result$target$data_patients, studyOccurrenceMode(result))
  result$data_initial <- result$target$data_initial
  result$data_person <- result$target$data_person
  result$data_features <- shiftTimeOriginTable(result$data_features, delta)
  result$config <- result$target$config
  result$selectedFeatureData <- reconstructSelectedFeatureData(result$data_features,
    result$data_patients, result$config)
  result$trajectoryDataList <- result$selectedFeatureData
  result
}
