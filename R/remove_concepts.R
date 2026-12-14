#' Remove Concepts Globally with Recorded Reasons
#' @param data A patient-level CohortContrast result.
#' @param conceptIds Concept IDs to remove from every comparison.
#' @param reason A non-empty explanation recorded for each removed concept key.
#' @param sourceComparison Optional comparison supplying statistical evidence.
#' @param abstractionLevel Optional abstraction levels; NULL matches every level.
#' @param heritage Optional domains; NULL matches every domain.
#' @return A copied result retaining cohort denominators and a concept_log audit table.
#' @export
removeConcepts <- function(data, conceptIds, reason, sourceComparison = NULL,
                           abstractionLevel = NULL, heritage = NULL) {
  if (!is.character(reason) || length(reason) != 1L || is.na(reason) || !nzchar(trimws(reason))) {
    stop("reason must be one non-empty explanation.", call. = FALSE)
  }
  if (!length(conceptIds) || anyNA(conceptIds)) stop("conceptIds must contain at least one non-missing concept ID.", call. = FALSE)
  requested <- conceptMappingInteger(conceptIds, "conceptIds")
  result <- ensureComparisonStudy(data)
  if (!is.null(sourceComparison)) {
    validateComparisonName(sourceComparison)
    if (!sourceComparison %in% names(result$comparisons)) stop("Unknown sourceComparison: ", sourceComparison, call. = FALSE)
  }
  if (!is.null(abstractionLevel)) abstractionLevel <- conceptMappingInteger(abstractionLevel, "abstractionLevel")
  if (!is.null(heritage) && (!is.character(heritage) || !length(heritage) || anyNA(heritage) || any(!nzchar(heritage)))) {
    stop("heritage must contain non-empty domain names.", call. = FALSE)
  }
  available <- comparisonConceptKeys(result$target$data_patients)
  for (branch in result$comparisons) {
    available <- dplyr::bind_rows(available, comparisonConceptKeys(branch$control$data_patients),
                                 comparisonConceptKeys(branch$data_features))
  }
  available <- unique(as.data.frame(available))
  keep <- available$CONCEPT_ID %in% requested
  if (!is.null(abstractionLevel)) keep <- keep & available$ABSTRACTION_LEVEL %in% abstractionLevel
  if (!is.null(heritage)) keep <- keep & available$HERITAGE %in% heritage
  removed <- available[keep, , drop = FALSE]
  unknown <- requested[!requested %in% removed$CONCEPT_ID]
  if (length(unknown)) stop("No retained concept matches the requested ID and filters: ", paste(unknown, collapse = ", "), call. = FALSE)
  removed <- removed[!duplicated(comparisonKey(removed)), , drop = FALSE]
  removedKeys <- comparisonKey(removed)
  removeRows <- function(frame) {
    if (!is.data.frame(frame) || !all(c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") %in% names(frame))) return(frame)
    as.data.frame(frame)[!comparisonKey(frame) %in% removedKeys, , drop = FALSE]
  }
  evidence <- rep(NA_character_, nrow(removed))
  sourceRevision <- NA_integer_
  if (!is.null(sourceComparison)) {
    source <- result$comparisons[[sourceComparison]]
    sourceRevision <- source$revision
    rows <- match(removedKeys, comparisonKey(source$data_features))
    for (i in seq_along(rows)) if (!is.na(rows[[i]])) {
      record <- source$data_features[rows[[i]], , drop = FALSE]
      fields <- setdiff(names(record), c("TIME_TO_EVENT"))
      evidence[[i]] <- jsonlite::toJSON(as.list(record[fields]), auto_unbox = TRUE, na = "null", null = "null")
    }
  }
  result$target$data_patients <- removeRows(result$target$data_patients)
  result$target$revision <- as.integer(result$target$revision) + 1L
  now <- comparisonTimestamp()
  for (name in names(result$comparisons)) {
    branch <- result$comparisons[[name]]
    branch$control$data_patients <- removeRows(branch$control$data_patients)
    branch$data_features <- removeRows(branch$data_features)
    branch$occurrenceBaseFeatures <- removeRows(branch$occurrenceBaseFeatures)
    branch$occurrenceFeatures <- NULL
    branch$occurrenceSelections <- NULL
    # Keep testedConcepts and surviving test values exactly as originally calculated.
    result$comparisons[[name]] <- branch
    flat <- comparisonAsLegacy(result, name)
    branch$selectedFeatureData <- reconstructSelectedFeatureData(branch$data_features,
      flat$data_patients, branch$config)
    branch$revision <- as.integer(branch$revision) + 1L
    branch$targetRevision <- result$target$revision
    branch$updatedAt <- now
    branch$derived <- NULL
    result$comparisons[[name]] <- branch
  }
  result$revision <- as.integer(result$revision) + 1L
  log <- removed
  log$reason <- rep(reason, nrow(log))
  log$sourceComparison <- rep(if (is.null(sourceComparison)) NA_character_ else sourceComparison, nrow(log))
  log$sourceRevision <- rep(sourceRevision, nrow(log))
  log$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(result)), nrow(log))
  log$evidence <- evidence
  log$revision <- rep(result$revision, nrow(log))
  log$timestamp <- rep(now, nrow(log))
  log$operationId <- rep(paste0("remove-", result$revision), nrow(log))
  result$concept_log <- as.data.frame(dplyr::bind_rows(result$concept_log, log))
  result$derived <- NULL
  result$cache <- NULL
  if (is.null(result$activeComparison)) {
    result$data_patients <- occurrencePatients(result$target$data_patients, studyOccurrenceMode(result))
    result$data_features <- removeRows(result$data_features)
  } else result <- projectActiveComparison(result)
  result
}

emptyConceptLog <- function() {
  data.frame(CONCEPT_ID = numeric(), CONCEPT_NAME = character(), ABSTRACTION_LEVEL = numeric(),
    HERITAGE = character(), reason = character(), sourceComparison = character(),
    sourceRevision = integer(), evidence = character(), revision = integer(), timestamp = character(),
    operationId = character(), OCCURRENCE = integer(), stringsAsFactors = FALSE)
}
