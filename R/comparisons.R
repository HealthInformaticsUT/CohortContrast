# Shared target evidence and named, independently calculated comparisons.

comparisonTimestamp <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")

comparisonIds <- function(ids, argument = "patient IDs") {
  if (inherits(ids, "integer64")) {
    if (!requireNamespace("bit64", quietly = TRUE)) stop("Package 'bit64' is required for integer64 IDs.", call. = FALSE)
    ids <- as.character(ids)
  } else if (is.numeric(ids)) {
    if (any(!is.finite(ids) | ids != trunc(ids) | abs(ids) > 2^53)) {
      stop(argument, " must contain exact integer or character identifiers.", call. = FALSE)
    }
    ids <- format(ids, scientific = FALSE, trim = TRUE)
  } else ids <- as.character(ids)
  if (anyNA(ids) || any(!nzchar(ids))) stop(argument, " must not contain missing identifiers.", call. = FALSE)
  ids
}

validateComparisonName <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !grepl("^[A-Za-z][A-Za-z0-9_-]*$", name)) {
    stop("Comparison names must start with a letter and contain only letters, numbers, '_' or '-'.", call. = FALSE)
  }
  invisible(name)
}

comparisonConceptKeys <- function(frame) {
  columns <- c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")
  if (!is.data.frame(frame) || !all(columns %in% names(frame))) {
    return(data.frame(CONCEPT_ID = numeric(), CONCEPT_NAME = character(),
                      ABSTRACTION_LEVEL = numeric(), HERITAGE = character()))
  }
  unique(as.data.frame(frame)[columns])
}

comparisonKey <- function(frame) {
  paste(as.character(frame$CONCEPT_ID), as.character(frame$ABSTRACTION_LEVEL),
        as.character(frame$HERITAGE), sep = "\r")
}

comparisonTables <- function(data, role) {
  patients <- as.data.frame(data.table::copy(data$data_patients))
  initial <- as.data.frame(data.table::copy(data$data_initial))
  requiredPatients <- c("PERSON_ID", "CONCEPT_ID", "CONCEPT_NAME", "HERITAGE",
                        "ABSTRACTION_LEVEL", "PREVALENCE", "TIME_TO_EVENT")
  if (!all(requiredPatients %in% names(patients)) || !"SUBJECT_ID" %in% names(initial)) {
    stop("Comparator data must contain patient concept records and a data_initial cohort with SUBJECT_ID.", call. = FALSE)
  }
  patients$PERSON_ID <- comparisonIds(patients$PERSON_ID)
  initial$SUBJECT_ID <- comparisonIds(initial$SUBJECT_ID)
  if (!nrow(initial)) stop("A cohort must contain at least one patient.", call. = FALSE)
  if (any(!patients$PERSON_ID %in% initial$SUBJECT_ID)) {
    stop("Patient records refer to patients absent from data_initial.", call. = FALSE)
  }
  patients$COHORT_DEFINITION_ID <- rep(role, nrow(patients))
  initial$COHORT_DEFINITION_ID <- rep(role, nrow(initial))
  people <- if (is.data.frame(data$data_person)) as.data.frame(data.table::copy(data$data_person)) else data.frame()
  if (!"PERSON_ID" %in% names(people)) people$PERSON_ID <- character(nrow(people))
  people$PERSON_ID <- comparisonIds(people$PERSON_ID)
  people <- people[people$PERSON_ID %in% initial$SUBJECT_ID, , drop = FALSE]
  list(data_patients = patients, data_initial = initial, data_person = people)
}

comparisonRoleSubset <- function(data, role) {
  labels <- if (role == "target") c("target", "2") else c("control", "1")
  result <- list(data_patients = as.data.frame(data$data_patients), data_initial = as.data.frame(data$data_initial),
                 data_person = data$data_person)
  for (component in c("data_patients", "data_initial")) {
    frame <- result[[component]]
    if (!"COHORT_DEFINITION_ID" %in% names(frame)) stop("Missing COHORT_DEFINITION_ID in ", component, call. = FALSE)
    result[[component]] <- frame[as.character(frame$COHORT_DEFINITION_ID) %in% labels, , drop = FALSE]
  }
  comparisonTables(result, role)
}

initializeTargetStudy <- function(data) {
  result <- createCohortContrastObject(data.table::copy(data))
  target <- comparisonRoleSubset(data, "target")
  target$config <- if (is.list(data$config)) data$config else list()
  target$hierarchyMappingState <- data.table::copy(target$config$hierarchyMappingState)
  target$config$hierarchyMappingState <- NULL
  if (is.list(result$config)) result$config$hierarchyMappingState <- NULL
  target$coverage <- data$coverage
  if (is.null(target$coverage)) target$coverage <- target$config$coverage
  if (is.null(target$coverage)) target$coverage <- list(mode = "retained", complete = FALSE)
  target$revision <- 1L
  if (!is.null(data$cohort_table)) target$cohort_table <- data.table::copy(data$cohort_table)
  result$target <- target
  result$schemaVersion <- 2L
  result$comparisons <- list()
  result$activeComparison <- NULL
  result$concept_log <- if (is.data.frame(data$concept_log)) data.table::copy(data$concept_log) else emptyConceptLog()
  result$revision <- 1L
  result$comparisonSource <- NULL
  result$data_patients <- target$data_patients
  result$data_initial <- target$data_initial
  result$data_person <- target$data_person
  result
}

ensureComparisonStudy <- function(data) {
  if (!is.list(data) || inherits(data, "CohortContrastSummary")) {
    stop("A patient-level CohortContrast object is required.", call. = FALSE)
  }
  if (identical(as.integer(data$schemaVersion), 2L) && is.list(data$target) && is.list(data$comparisons)) {
    return(data.table::copy(data))
  }
  source <- if (is.list(data$comparisonSource)) data$comparisonSource else data
  source$config <- data$config
  if (!is.list(source$config)) source$config <- list()
  # Older saved studies did not always retain test settings. Match the legacy
  # remapping behaviour: infer only missing settings from recorded results.
  for (test in c("CHI2Y", "LOGITTEST")) {
    setting <- if (test == "CHI2Y") "runChi2YTests" else "runLogitTests"
    if (is.null(source$config[[setting]])) {
      source$config[[setting]] <- test %in% names(data$data_features) ||
        paste0(test, "_P_VALUE") %in% names(data$data_features)
    }
  }
  source$conceptsData <- data$conceptsData
  source$complementaryMappingTable <- data$complementaryMappingTable
  source$concept_log <- data$concept_log
  source$data_features <- data$data_features
  result <- initializeTargetStudy(source)
  result$complementaryMappingTable <- data$complementaryMappingTable
  if (!is.data.frame(result$complementaryMappingTable)) result$complementaryMappingTable <- emptyComplementaryMappingTable()
  controlMask <- as.character(source$data_initial$COHORT_DEFINITION_ID) %in% c("control", "1")
  if (any(controlMask)) {
    flat <- data.table::copy(data)
    flat$config <- data.table::copy(result$target$config)
    flat$data_features$OCCURRENCE <- rep(NA_integer_, nrow(flat$data_features))
    control <- comparisonRoleSubset(source, "control")
    now <- comparisonTimestamp()
    result$comparisons$default <- list(control = control, data_features = as.data.frame(flat$data_features),
      selectedFeatureData = flat$selectedFeatureData, config = flat$config, targetIds = NULL,
      revision = 1L, targetRevision = result$target$revision,
      testedConcepts = comparisonConceptKeys(flat$data_features), createdAt = now, updatedAt = now,
      status = "current")
    if (is.null(result$comparisons$default$selectedFeatureData)) {
      result$comparisons$default$selectedFeatureData <- flat$trajectoryDataList
    }
    result$activeComparison <- "default"
    result <- projectActiveComparison(result)
  }
  result
}

comparisonAsLegacy <- function(data, name, occurrence = NULL, restrictFeatures = TRUE) {
  validateComparisonName(name)
  if (!name %in% names(data$comparisons)) stop("Unknown comparison: ", name, call. = FALSE)
  branch <- data$comparisons[[name]]
  target <- data$target
  if (!is.null(branch$targetIds)) {
    ids <- comparisonIds(branch$targetIds, "targetIds")
    target$data_patients <- target$data_patients[target$data_patients$PERSON_ID %in% ids, , drop = FALSE]
    target$data_initial <- target$data_initial[target$data_initial$SUBJECT_ID %in% ids, , drop = FALSE]
    target$data_person <- target$data_person[target$data_person$PERSON_ID %in% ids, , drop = FALSE]
  }
  people <- as.data.frame(dplyr::bind_rows(target$data_person, branch$control$data_person))
  if ("PERSON_ID" %in% names(people)) people <- people[!duplicated(people$PERSON_ID), , drop = FALSE]
  flat <- list(data_patients = as.data.frame(dplyr::bind_rows(target$data_patients, branch$control$data_patients)),
    data_initial = as.data.frame(dplyr::bind_rows(target$data_initial, branch$control$data_initial)),
    data_person = people, data_features = data.table::copy(branch$data_features),
    selectedFeatureData = data.table::copy(branch$selectedFeatureData),
    trajectoryDataList = data.table::copy(branch$selectedFeatureData), config = data.table::copy(branch$config),
    conceptsData = data.table::copy(data$conceptsData),
    complementaryMappingTable = data.table::copy(data$complementaryMappingTable))
  mode <- if (is.null(occurrence)) studyOccurrenceMode(data) else normalizeOccurrenceMode(occurrence)
  if (restrictFeatures && !is.null(data$occurrenceMode) &&
      all(c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") %in% names(branch$data_features))) {
    flat$data_patients <- flat$data_patients[comparisonKey(flat$data_patients) %in% comparisonKey(branch$data_features), , drop = FALSE]
  }
  flat$data_patients <- occurrencePatients(flat$data_patients, mode)
  flat$config$occurrenceMode <- mode
  if ((!is.null(data$occurrenceMode) || mode != "all") && is.data.frame(flat$data_features)) {
    flat$data_features$OCCURRENCE <- rep(occurrenceNumber(mode), nrow(flat$data_features))
  }
  createCohortContrastObject(flat)
}

projectActiveComparison <- function(data, prepared = NULL) {
  if (is.null(data$activeComparison)) return(data)
  name <- data$activeComparison
  branch <- data$comparisons[[name]]
  # Only the current setter supplies this operation-local projection. New
  # feature keys or a different context require the usual materialization.
  reuse <- is.list(prepared) && identical(name, prepared$name) &&
    identical(studyOccurrenceMode(data), prepared$occurrenceMode) &&
    identical(comparisonConceptKeys(branch$data_features), prepared$keys)
  if (reuse) {
    flat <- prepared$flat
    flat$data_features <- data.table::copy(branch$data_features)
    flat$selectedFeatureData <- data.table::copy(branch$selectedFeatureData)
    flat$trajectoryDataList <- data.table::copy(branch$selectedFeatureData)
    flat$config <- data.table::copy(branch$config)
    flat$config$occurrenceMode <- studyOccurrenceMode(data)
    flat$data_features$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(data)), nrow(flat$data_features))
    flat$conceptsData <- data.table::copy(data$conceptsData)
    flat$complementaryMappingTable <- data.table::copy(data$complementaryMappingTable)
    flat <- createCohortContrastObject(flat)
  } else {
    flat <- comparisonAsLegacy(data, name)
  }
  for (field in names(flat)) data[field] <- flat[field]
  data
}

storeComparison <- function(data, name, legacy, controlTable = NULL) {
  validateComparisonName(name)
  data <- ensureComparisonStudy(data)
  previous <- data$comparisons[[name]]
  branch <- if (is.list(previous)) previous else list()
  branch$control <- comparisonRoleSubset(legacy, "control")
  if (!is.null(controlTable)) branch$control$cohort_table <- data.table::copy(controlTable)
  else if (!is.null(previous$control$cohort_table)) branch$control$cohort_table <- previous$control$cohort_table
  branch$data_features <- as.data.frame(data.table::copy(legacy$data_features))
  branch$occurrenceBaseFeatures <- NULL
  branch$occurrenceFeatures <- NULL
  branch$occurrenceSelections <- NULL
  branch$selectedFeatureData <- data.table::copy(legacy$selectedFeatureData)
  branch$config <- data.table::copy(legacy$config)
  branch$revision <- if (is.null(previous$revision)) 1L else as.integer(previous$revision) + 1L
  branch$targetRevision <- data$target$revision
  branch$testedConcepts <- comparisonConceptKeys(branch$data_features)
  now <- comparisonTimestamp()
  branch$createdAt <- if (is.null(previous$createdAt)) now else previous$createdAt
  branch$updatedAt <- now
  branch$status <- "current"
  branch$derived <- NULL
  data$comparisons[[name]] <- branch
  data$revision <- as.integer(data$revision) + 1L
  data$derived <- NULL
  data$cache <- NULL
  projectActiveComparison(data)
}

#' Add an Independent Named Comparison
#' @param data A CohortContrast result or prepared target study.
#' @param name A unique comparison name, such as `"self"` or `"matched"`.
#' @param controlTable Comparator cohort table used with `cdm`.
#' @param cdm CDM connection used to extract comparator records.
#' @param comparatorData Offline comparator tables: `data_patients`, `data_initial`, and `data_person`.
#' @param overwrite Replace an existing comparison with this name.
#' @param targetIds Optional explicit target-patient subset; NULL uses all target patients.
#' @param runChi2YTests,runLogitTests Optional test settings; NULL inherits study settings.
#' @return A copied object containing all comparisons and the new active comparison.
#' @export
addComparison <- function(data, name, controlTable = NULL, cdm = NULL, comparatorData = NULL,
                          overwrite = FALSE, targetIds = NULL,
                          runChi2YTests = NULL, runLogitTests = NULL) {
  validateComparisonName(name)
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) stop("overwrite must be TRUE or FALSE.", call. = FALSE)
  result <- ensureComparisonStudy(data)
  if (name %in% names(result$comparisons) && !overwrite) stop("Comparison already exists: ", name, ". Use overwrite = TRUE.", call. = FALSE)
  if (!is.null(targetIds)) {
    targetIds <- unique(comparisonIds(targetIds, "targetIds"))
    if (!length(targetIds) || any(!targetIds %in% result$target$data_initial$SUBJECT_ID)) {
      stop("targetIds must name existing target patients and must not be empty.", call. = FALSE)
    }
  }
  config <- data.table::copy(result$target$config)
  for (setting in c("runChi2YTests", "runLogitTests")) {
    value <- get(setting)
    if (!is.null(value)) {
      if (!is.logical(value) || length(value) != 1L || is.na(value)) stop(setting, " must be TRUE, FALSE or NULL.", call. = FALSE)
      config[[setting]] <- value
    } else if (is.null(config[[setting]])) config[[setting]] <- TRUE
  }
  if (is.null(comparatorData)) {
    if (is.null(cdm) || is.null(controlTable)) stop("Supply comparatorData, or both cdm and controlTable.", call. = FALSE)
    comparatorData <- extractComparatorData(cdm = cdm, controlTable = controlTable,
      domainsIncluded = config$domainsIncluded,
      getAllAbstractions = isTRUE(config$getAllAbstractions),
      maximumAbstractionLevel = if (is.null(config$maximumAbstractionLevel)) 5 else config$maximumAbstractionLevel,
      numCores = if (is.null(config$numCores)) 1 else config$numCores)
  } else if (!is.null(cdm) || !is.null(controlTable)) {
    stop("Use comparatorData alone, or cdm with controlTable, not both.", call. = FALSE)
  }
  control <- comparisonTables(comparatorData, "control")
  if (!is.null(comparatorData$cohort_table)) control$cohort_table <- data.table::copy(comparatorData$cohort_table)
  else if (!is.null(controlTable)) control$cohort_table <- data.table::copy(controlTable)
  inputTimeOriginDays <- studyTimeOriginDays(comparatorData)
  if (length(timeOriginSettings(result)) || length(timeOriginSettings(comparatorData))) {
    config$timeOriginDays <- studyTimeOriginDays(result)
    control$timeOriginDays <- config$timeOriginDays
  }
  control$data_patients <- prepareIncomingComparisonPatients(result, control$data_patients,
    inputTimeOriginDays = inputTimeOriginDays)
  now <- comparisonTimestamp()
  previous <- result$comparisons[[name]]
  result$comparisons[[name]] <- list(control = control, config = config, targetIds = targetIds,
    data_features = data.frame(), selectedFeatureData = list(),
    revision = if (is.null(previous$revision)) 1L else as.integer(previous$revision) + 1L,
    targetRevision = result$target$revision, createdAt = now, updatedAt = now, status = "current")
  flat <- comparisonAsLegacy(result, name, occurrence = "all", restrictFeatures = FALSE)
  flat$data_features <- as.data.frame(mappedConceptStatistics(flat$data_patients, flat$data_initial,
    unique(flat$data_patients$ABSTRACTION_LEVEL), config))
  branch <- result$comparisons[[name]]
  branch$data_features <- flat$data_features
  branch$occurrenceBaseFeatures <- data.table::copy(flat$data_features)
  branch$testedConcepts <- comparisonConceptKeys(flat$data_features)
  branch$selectedFeatureData <- reconstructSelectedFeatureData(flat$data_features, flat$data_patients, config)
  result$comparisons[[name]] <- branch
  if (studyOccurrenceMode(result) != "all") result$comparisons[[name]] <- refreshOccurrenceFeatures(result, name)
  result$activeComparison <- name
  result$revision <- as.integer(result$revision) + 1L
  result$derived <- NULL
  result$cache <- NULL
  projectActiveComparison(result)
}

prepareIncomingComparisonPatients <- function(data, patients, inputTimeOriginDays = 0) {
  inputTimeOriginDays <- validateTimeOriginDays(inputTimeOriginDays, "comparatorData timeOriginDays")
  patients <- shiftTimeOriginTable(patients, studyTimeOriginDays(data) - inputTimeOriginDays)
  history <- data$complementaryMappingTable
  if (is.data.frame(history) && nrow(history) && nrow(patients)) {
    keys <- conceptMappingKey(patients$CONCEPT_ID, patients$ABSTRACTION_LEVEL)
    scoped <- if ("HERITAGE" %in% names(history)) !is.na(history$HERITAGE) else rep(FALSE, nrow(history))
    present <- conceptMappingKey(history$CONCEPT_ID, history$ABSTRACTION_LEVEL) %in% keys
    if (any(scoped)) {
      present[scoped] <- conceptMappingKey(history$CONCEPT_ID[scoped], history$ABSTRACTION_LEVEL[scoped], history$HERITAGE[scoped]) %in%
        conceptMappingKey(patients$CONCEPT_ID, patients$ABSTRACTION_LEVEL, patients$HERITAGE)
    }
    mapping <- history[present, , drop = FALSE]
    if (nrow(mapping)) {
      combined <- as.data.frame(dplyr::bind_rows(data$target$data_patients, patients))
      remapped <- remapConceptPatients(combined, mapping, history)$patients
      patients <- remapped[remapped$COHORT_DEFINITION_ID == "control", , drop = FALSE]
      canonical <- data$target$data_patients
      for (branch in data$comparisons) canonical <- dplyr::bind_rows(canonical, branch$control$data_patients)
      destinationKeys <- conceptMappingKey(history$NEW_CONCEPT_ID, history$ABSTRACTION_LEVEL)
      canonical <- canonical[conceptMappingKey(canonical$CONCEPT_ID, canonical$ABSTRACTION_LEVEL) %in% destinationKeys, , drop = FALSE]
      # Scoped maps retain the source domain; labels are canonical per full key.
      matchIndex <- match(comparisonKey(patients), comparisonKey(canonical))
      matched <- !is.na(matchIndex)
      patients$CONCEPT_NAME[matched] <- canonical$CONCEPT_NAME[matchIndex[matched]]
      # Legacy wildcard mappings intentionally selected one destination domain.
      # Preserve that policy only for wildcard history rows, never for a scoped map.
      legacyKeys <- conceptMappingKey(history$NEW_CONCEPT_ID[!scoped], history$ABSTRACTION_LEVEL[!scoped])
      legacy <- conceptMappingKey(patients$CONCEPT_ID, patients$ABSTRACTION_LEVEL) %in% legacyKeys
      legacyCanonical <- canonical[conceptMappingKey(canonical$CONCEPT_ID, canonical$ABSTRACTION_LEVEL) %in% legacyKeys, , drop = FALSE]
      legacyIndex <- match(conceptMappingKey(patients$CONCEPT_ID, patients$ABSTRACTION_LEVEL),
                           conceptMappingKey(legacyCanonical$CONCEPT_ID, legacyCanonical$ABSTRACTION_LEVEL))
      matched <- legacy & !is.na(legacyIndex)
      patients$CONCEPT_NAME[matched] <- legacyCanonical$CONCEPT_NAME[legacyIndex[matched]]
      patients$HERITAGE[matched] <- legacyCanonical$HERITAGE[legacyIndex[matched]]
    }
  }
  if (is.data.frame(data$concept_log) && nrow(data$concept_log)) {
    patients <- patients[!comparisonKey(patients) %in% comparisonKey(data$concept_log), , drop = FALSE]
  }
  # Feature calculations group by both ID and name. Use the existing label for
  # a concept key even when a fresh vocabulary query returns an unsuffixed name.
  canonical <- data$target$data_patients
  for (branch in data$comparisons) canonical <- dplyr::bind_rows(canonical, branch$control$data_patients)
  canonical <- dplyr::bind_rows(canonical, patients)
  matchIndex <- match(comparisonKey(patients), comparisonKey(canonical))
  patients$CONCEPT_NAME <- canonical$CONCEPT_NAME[matchIndex]
  as.data.frame(patients)
}

#' Select the Active Comparison
#' @param data A result containing named comparisons.
#' @param name Comparison name.
#' @return A copy whose legacy fields expose the named comparison.
#' @export
setActiveComparison <- function(data, name) {
  if (inherits(data, "CohortContrastSummary")) return(setActiveSummaryComparison(data, name))
  result <- ensureComparisonStudy(data)
  validateComparisonName(name)
  if (!name %in% names(result$comparisons)) stop("Unknown comparison: ", name, call. = FALSE)
  result$activeComparison <- name
  projectActiveComparison(result)
}

#' Read Feature Statistics from Named Comparisons
#' @param data A result or aggregate summary.
#' @param comparison Comparison names; NULL selects the active comparison.
#' @param format `"long"` returns a comparison column; `"wide"` joins statistics by concept key.
#' @param occurrence Optional occurrence number from 1 to 10, or NA for all
#'   records. The aliases `"all"` and `"first"` remain supported. NULL uses the
#'   current mode. A vector stacks occurrence views using the OCCURRENCE column.
#' @return A data frame of feature statistics.
#' @export
getDataFeatures <- function(data, comparison = NULL, format = c("long", "wide"), occurrence = NULL) {
  format <- match.arg(format)
  context <- prepareOccurrenceViews(data)
  if (isTRUE(context$fast)) return(occurrenceFeaturesFromContext(context, comparison, format, occurrence))
  if (!is.null(occurrence)) {
    if (!length(occurrence) || is.list(occurrence)) stop("occurrence must contain NA or numbers from 1 to 10.", call. = FALSE)
    modes <- unique(vapply(seq_along(occurrence), function(i) normalizeOccurrenceMode(occurrence[[i]]), character(1)))
    if (length(modes) > 1L) {
      return(as.data.frame(dplyr::bind_rows(lapply(modes, function(mode) getDataFeatures(data, comparison, format, occurrence = mode)))))
    }
    data <- setOccurrenceMode(data, modes[[1L]])
  }
  summaryInput <- inherits(data, "CohortContrastSummary")
  result <- if (summaryInput) data else ensureComparisonStudy(data)
  if (!summaryInput && !length(result$comparisons) && is.null(comparison)) {
    table <- as.data.frame(result$data_features)
    table$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(result)), nrow(table))
    if (format == "long") table$comparison <- rep(NA_character_, nrow(table))
    return(table)
  }
  if (is.null(comparison)) comparison <- result$activeComparison
  if (!length(comparison)) stop("No comparisons are available.", call. = FALSE)
  if (any(!comparison %in% names(result$comparisons))) stop("Unknown comparison: ", paste(setdiff(comparison, names(result$comparisons)), collapse = ", "), call. = FALSE)
  tables <- lapply(comparison, function(name) {
    table <- if (summaryInput) comparisonSummary(result, name)$tables$data_features_summary else result$comparisons[[name]]$data_features
    table$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(result)), nrow(table))
    table
  })
  names(tables) <- comparison
  formatComparisonFeatureTables(tables, comparison, format)
}

formatComparisonFeatureTables <- function(tables, comparison, format) {
  if (format == "long") {
    return(as.data.frame(dplyr::bind_rows(lapply(seq_along(tables), function(i) {
      table <- as.data.frame(tables[[i]])
      table$comparison <- rep(comparison[[i]], nrow(table))
      table
    }))))
  }
  keys <- c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE", "OCCURRENCE")
  keys <- keys[vapply(keys, function(key) all(vapply(tables, function(table) key %in% names(table), logical(1))), logical(1))]
  for (name in comparison) {
    table <- tables[[name]]
    metrics <- setdiff(names(table), keys)
    names(table)[match(metrics, names(table))] <- paste0(name, "__", metrics)
    tables[[name]] <- table
  }
  as.data.frame(Reduce(function(left, right) dplyr::full_join(left, right, by = keys), tables))
}

occurrenceFeaturesFromContext <- function(context, comparison, format, occurrence) {
  data <- context$data
  if (!is.null(occurrence)) {
    if (!length(occurrence) || is.list(occurrence)) stop("occurrence must contain NA or numbers from 1 to 10.", call. = FALSE)
    modes <- unique(vapply(seq_along(occurrence), function(i) normalizeOccurrenceMode(occurrence[[i]]), character(1)))
  } else modes <- NULL
  one <- function(mode = NULL) {
    view <- if (is.null(mode)) NULL else occurrenceView(context, mode)
    branches <- if (is.null(view)) data$comparisons else view$comparisons
    requested <- comparison
    if (is.null(requested)) requested <- data$activeComparison
    if (!length(requested)) stop("No comparisons are available.", call. = FALSE)
    if (any(!requested %in% names(branches))) stop("Unknown comparison: ", paste(setdiff(requested, names(branches)), collapse = ", "), call. = FALSE)
    selectedMode <- if (is.null(view)) studyOccurrenceMode(data) else view$occurrenceMode
    tables <- lapply(requested, function(name) {
      table <- data.table::copy(branches[[name]]$data_features)
      table$OCCURRENCE <- rep(occurrenceNumber(selectedMode), nrow(table))
      table
    })
    names(tables) <- requested
    formatComparisonFeatureTables(tables, requested, format)
  }
  if (length(modes) > 1L) return(as.data.frame(dplyr::bind_rows(lapply(modes, one))))
  one(if (length(modes)) modes[[1L]] else NULL)
}
