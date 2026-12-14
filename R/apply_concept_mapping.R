#' Apply a Concept Mapping to an Existing Result
#'
#' Merge or rename concepts in a CohortContrast result without querying the
#' database again. The input object is unchanged. Concepts not listed in the
#' mapping table are retained.
#'
#' @param data A CohortContrastObject, including `data_patients`, `data_initial`
#'   and `data_features`. Aggregate summary folders do not contain enough
#'   information to calculate patient overlap after merging concepts.
#' @param mappingTable Data frame with `CONCEPT_ID`, `NEW_CONCEPT_ID` and
#'   `NEW_CONCEPT_NAME`. Column names are case-insensitive. Optional
#'   `ABSTRACTION_LEVEL` defaults to -1 and `TYPE` defaults to `"custom"`.
#'   Optional `HERITAGE` scopes a mapping to that source domain and preserves the
#'   same destination domain, keeping shared visit-occurrence and visit-detail
#'   concept IDs independent.
#'   Original concept names are taken from the result. A valid empty mapping
#'   table returns an unchanged copy.
#'
#' @return A new CohortContrastObject with mapped patient records, recalculated
#'   feature statistics, refreshed selected features and an updated
#'   `complementaryMappingTable`.
#'
#' @details
#' Each source concept must have one destination per abstraction level and,
#' for scoped mappings, domain. Several
#' sources can share a destination. Existing records for a destination are
#' included in the merge. Chains are followed to their final destination.
#' Conflicting mappings and cycles cause an error. Unused source IDs produce a
#' warning, or an error when none of the mappings applies.
#'
#' Patient presence is counted once per concept and cohort. Recorded occurrences
#' are concatenated, retaining repeated times, and feature timing contains only
#' target-cohort records. A merged concept uses the existing destination's domain
#' when available, otherwise the source domain with the most recorded occurrences.
#' This legacy domain-selection rule applies to mappings without `HERITAGE`.
#' Scoped mappings merge only within their specified heritage. Ambiguous changes
#' between unscoped and scoped history are rejected atomically; use explicit
#' heritage-scoped mappings or a pre-mapping study.
#'
#' Counts, prevalence and tests are recalculated for the affected abstraction
#' levels. The existing test settings are used. When settings are absent, a test
#' is enabled if its result columns are present. The Bonferroni denominator is
#' the number of concepts currently present at that level after mapping. These
#' statistics describe the mapped result, not a rerun of the original discovery
#' screen. Logistic Wald tests with a zero contingency-table cell are left `NA`.
#' Selected features are refreshed using the saved selection settings.
#'
#' Only concepts still represented in the result can be mapped. This operation
#' cannot split a previous merge or recover discarded concepts. Save the returned
#' object and regenerate any plots or summary exports that should use the new
#' grouping. No files are written automatically.
#'
#' For a study with named comparisons, the same mapping is applied to the shared
#' target and every comparator. Each comparison's statistics and selection are
#' recalculated independently. The operation returns a new study only after all
#' comparisons succeed. Recorded removals and their original audit evidence are
#' retained; removed records cannot be restored by mapping.
#'
#' @examples
#' \dontrun{
#' mapping <- data.frame(
#'   CONCEPT_ID = c(255848, 257315),
#'   NEW_CONCEPT_ID = c(-1001, -1001),
#'   NEW_CONCEPT_NAME = c("Pneumonia-related diagnosis", "Pneumonia-related diagnosis")
#' )
#' mapped <- applyConceptMapping(result, mapping)
#' mapped$data_features
#' mapped$complementaryMappingTable
#' createViewerCompositePlot(mapped, outputPath = "mapped.html")
#' }
#' @md
#' @export
applyConceptMapping <- function(data, mappingTable) {
  if (!is.list(data) || inherits(data, "CohortContrastSummary")) {
    stop("`data` must be a CohortContrast result with patient records, not an aggregate summary.", call. = FALSE)
  }
  mappingTable <- validateConceptMappingTable(mappingTable)
  if (is.list(data) && (identical(as.integer(data$schemaVersion), 2L) || is.list(data$comparisonSource))) {
    if (!nrow(mappingTable)) return(data.table::copy(data))
    data <- ensureComparisonStudy(data)
    mode <- studyOccurrenceMode(data)
    if (mode != "all") data <- setOccurrenceMode(data, "all")
    result <- applyComparisonMapping(data, mappingTable)
    if (mode != "all") result <- setOccurrenceMode(result, mode)
    return(result)
  }
  required <- list(
    data_patients = c("COHORT_DEFINITION_ID", "PERSON_ID", "CONCEPT_ID", "CONCEPT_NAME",
                      "HERITAGE", "ABSTRACTION_LEVEL", "PREVALENCE", "TIME_TO_EVENT"),
    data_initial = c("COHORT_DEFINITION_ID", "SUBJECT_ID"),
    data_features = c("CONCEPT_ID", "ABSTRACTION_LEVEL")
  )
  if (!is.list(data) || inherits(data, "CohortContrastSummary")) {
    stop("`data` must be a CohortContrast result with patient records, not an aggregate summary.", call. = FALSE)
  }
  for (name in names(required)) {
    if (!is.data.frame(data[[name]]) || !all(required[[name]] %in% names(data[[name]]))) {
      stop("`data$", name, "` must contain: ", paste(required[[name]], collapse = ", "), call. = FALSE)
    }
  }
  mappingTable <- validateConceptMappingTable(mappingTable)
  if (!nrow(mappingTable)) return(data.table::copy(data))

  normalise_cohort <- function(x) {
    x <- as.character(x)
    x[x == "2"] <- "target"
    x[x == "1"] <- "control"
    if (anyNA(x) || any(!x %in% c("target", "control"))) {
      stop("Cohort labels must be target/control or 2/1.", call. = FALSE)
    }
    x
  }
  initial <- as.data.frame(data.table::copy(data$data_initial))
  initial$COHORT_DEFINITION_ID <- normalise_cohort(initial$COHORT_DEFINITION_ID)
  patients <- as.data.frame(data.table::copy(data$data_patients))
  patients$COHORT_DEFINITION_ID <- normalise_cohort(patients$COHORT_DEFINITION_ID)
  if (anyNA(initial$SUBJECT_ID)) {
    stop("Patient identifiers must not be missing.", call. = FALSE)
  }
  remapped <- remapConceptPatients(patients, mappingTable, data$complementaryMappingTable)
  mapped <- data
  mapped$data_initial <- initial
  mapped$data_patients <- remapped$patients
  mapped$complementaryMappingTable <- remapped$history
  config <- if (is.list(data$config)) data$config else list()
  for (test in c("CHI2Y", "LOGITTEST")) {
    setting <- if (test == "CHI2Y") "runChi2YTests" else "runLogitTests"
    if (is.null(config[[setting]])) {
      config[[setting]] <- test %in% names(data$data_features) || paste0(test, "_P_VALUE") %in% names(data$data_features)
    }
  }
  levels <- unique(remapped$mapping$ABSTRACTION_LEVEL)
  updated_features <- mappedConceptStatistics(mapped$data_patients, initial, levels, config)
  other_features <- as.data.frame(data$data_features)[!data$data_features$ABSTRACTION_LEVEL %in% levels, , drop = FALSE]
  other_features$CONCEPT_ID <- as.numeric(as.character(other_features$CONCEPT_ID))
  other_features$ABSTRACTION_LEVEL <- as.numeric(as.character(other_features$ABSTRACTION_LEVEL))
  mapped$data_features <- as.data.frame(dplyr::bind_rows(other_features, updated_features))

  mapped$config <- config
  if (!is.null(config$metadata)) mapped$config$metadata <- buildStudyMetadata(mapped)
  mapped$selectedFeatureData <- reconstructSelectedFeatureData(
    mapped$data_features, mapped$data_patients, mapped$config
  )
  mapped$trajectoryDataList <- mapped$selectedFeatureData
  createCohortContrastObject(mapped)
}

applyComparisonMapping <- function(data, mappingTable) {
  combined <- data$target$data_patients
  combined$COHORT_DEFINITION_ID <- rep("target", nrow(combined))
  for (name in names(data$comparisons)) {
    patients <- data$comparisons[[name]]$control$data_patients
    patients$COHORT_DEFINITION_ID <- rep(paste0("comparison:", name), nrow(patients))
    combined <- dplyr::bind_rows(combined, patients)
  }
  transformed <- remapConceptPatients(combined, mappingTable, data$complementaryMappingTable)
  if (is.data.frame(data$concept_log) && nrow(data$concept_log) &&
      any(comparisonKey(transformed$patients) %in% comparisonKey(data$concept_log))) {
    stop("Mapping would recreate a removed concept. Use a different destination.", call. = FALSE)
  }
  result <- data.table::copy(data)
  result$target$data_patients <- transformed$patients[transformed$patients$COHORT_DEFINITION_ID == "target", , drop = FALSE]
  result$target$revision <- as.integer(result$target$revision) + 1L
  result$complementaryMappingTable <- transformed$history
  now <- comparisonTimestamp()
  levels <- unique(transformed$mapping$ABSTRACTION_LEVEL)
  for (name in names(result$comparisons)) {
    branch <- result$comparisons[[name]]
    patients <- transformed$patients[transformed$patients$COHORT_DEFINITION_ID == paste0("comparison:", name), , drop = FALSE]
    patients$COHORT_DEFINITION_ID <- rep("control", nrow(patients))
    branch$control$data_patients <- patients
    result$comparisons[[name]] <- branch
    flat <- comparisonAsLegacy(result, name, restrictFeatures = FALSE)
    updated <- as.data.frame(mappedConceptStatistics(flat$data_patients, flat$data_initial, levels, branch$config))
    retained <- branch$data_features[!branch$data_features$ABSTRACTION_LEVEL %in% levels, , drop = FALSE]
    branch$data_features <- as.data.frame(dplyr::bind_rows(retained, updated))
    if (!is.null(result$occurrenceMode)) {
      branch$data_features$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(result)), nrow(branch$data_features))
    }
    branch$selectedFeatureData <- reconstructSelectedFeatureData(branch$data_features, flat$data_patients, branch$config)
    branch$testedConcepts <- comparisonConceptKeys(branch$data_features)
    branch$occurrenceBaseFeatures <- data.table::copy(branch$data_features)
    branch$occurrenceFeatures <- NULL
    branch$occurrenceSelections <- NULL
    branch$revision <- as.integer(branch$revision) + 1L
    branch$targetRevision <- result$target$revision
    branch$updatedAt <- now
    branch$derived <- NULL
    result$comparisons[[name]] <- branch
  }
  result$revision <- as.integer(result$revision) + 1L
  result$derived <- NULL
  result$cache <- NULL
  if (is.null(result$activeComparison)) {
    result$data_patients <- occurrencePatients(result$target$data_patients, studyOccurrenceMode(result))
    target <- result$target
    target$data_patients <- result$data_patients
    result$data_features <- targetComparisonFeatures(target)
    if (!is.null(result$occurrenceMode)) result$data_features$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(result)), nrow(result$data_features))
  }
  else result <- projectActiveComparison(result)
  createCohortContrastObject(result)
}

targetComparisonFeatures <- function(target, featureKeys = NULL) {
  patients <- target$data_patients
  total <- dplyr::n_distinct(target$data_initial$SUBJECT_ID)
  features <- patients %>%
    dplyr::group_by(.data$CONCEPT_ID, .data$CONCEPT_NAME, .data$ABSTRACTION_LEVEL, .data$HERITAGE) %>%
    dplyr::summarise(TARGET_SUBJECT_COUNT = dplyr::n_distinct(.data$PERSON_ID[.data$PREVALENCE > 0]),
      TIME_TO_EVENT = list(unlist(.data$TIME_TO_EVENT)), .groups = "drop")
  features <- completeOccurrenceFeatures(features, featureKeys)
  as.data.frame(features %>%
    dplyr::mutate(TARGET_SUBJECT_PREVALENCE = .data$TARGET_SUBJECT_COUNT / total,
      CONTROL_SUBJECT_COUNT = NA_integer_, CONTROL_SUBJECT_PREVALENCE = NA_real_,
      PREVALENCE_DIFFERENCE_RATIO = NA_real_, CHI2Y = NA, LOGITTEST = NA,
      CHI2Y_P_VALUE = NA_real_, LOGITTEST_P_VALUE = NA_real_, OCCURRENCE = NA_integer_))
}

# Rebuild statistics from patient presence, rather than summing source prevalences.
mappedConceptStatistics <- function(patients, initial, levels, config, featureKeys = NULL) {
  totals <- vapply(c("target", "control"), function(cohort) {
    ids <- initial$SUBJECT_ID[initial$COHORT_DEFINITION_ID == cohort]
    if (!length(ids)) stop("Both target and control patients are needed to recalculate statistics.", call. = FALSE)
    recorded <- patients$PERSON_ID[patients$COHORT_DEFINITION_ID == cohort]
    if (any(!recorded %in% ids)) stop("Patient records refer to patients absent from data_initial.", call. = FALSE)
    dplyr::n_distinct(ids)
  }, integer(1))
  features <- patients %>% dplyr::filter(.data$ABSTRACTION_LEVEL %in% levels) %>%
    dplyr::group_by(.data$CONCEPT_ID, .data$CONCEPT_NAME, .data$ABSTRACTION_LEVEL, .data$HERITAGE) %>%
    dplyr::summarise(
      TARGET_SUBJECT_COUNT = dplyr::n_distinct(.data$PERSON_ID[.data$COHORT_DEFINITION_ID == "target" & .data$PREVALENCE > 0]),
      CONTROL_SUBJECT_COUNT = dplyr::n_distinct(.data$PERSON_ID[.data$COHORT_DEFINITION_ID == "control" & .data$PREVALENCE > 0]),
      TIME_TO_EVENT = list(unlist(.data$TIME_TO_EVENT[.data$COHORT_DEFINITION_ID == "target"])),
      .groups = "drop")
  features <- completeOccurrenceFeatures(features, featureKeys)
  features <- features %>%
    dplyr::mutate(
      TARGET_SUBJECT_PREVALENCE = .data$TARGET_SUBJECT_COUNT / totals[["target"]],
      CONTROL_SUBJECT_PREVALENCE = .data$CONTROL_SUBJECT_COUNT / totals[["control"]],
      PREVALENCE_DIFFERENCE_RATIO = dplyr::case_when(
        .data$TARGET_SUBJECT_COUNT == 0 ~ 0,
        .data$CONTROL_SUBJECT_COUNT == 0 ~ 100,
        TRUE ~ .data$TARGET_SUBJECT_PREVALENCE / .data$CONTROL_SUBJECT_PREVALENCE))
  features$CHI2Y_P_VALUE <- NA_real_
  features$LOGITTEST_P_VALUE <- NA_real_
  features$OCCURRENCE <- rep(NA_integer_, nrow(features))
  for (i in seq_len(nrow(features))) {
    present <- c(features$TARGET_SUBJECT_COUNT[i], features$CONTROL_SUBJECT_COUNT[i])
    if (isTRUE(config$runChi2YTests)) {
      p <- suppressWarnings(stats::prop.test(present, totals, correct = TRUE)$p.value)
      features$CHI2Y_P_VALUE[i] <- if (is.finite(p)) p else NA_real_
    }
    if (isTRUE(config$runLogitTests)) {
      cells <- c(present, totals - present)
      if (all(cells > 0)) {
        beta <- log(cells[1]) + log(cells[4]) - log(cells[2]) - log(cells[3])
        features$LOGITTEST_P_VALUE[i] <- 2 * stats::pnorm(-abs(beta / sqrt(sum(1 / cells))))
      }
    }
  }
  features %>% dplyr::group_by(.data$ABSTRACTION_LEVEL) %>%
    dplyr::mutate(
      CHI2Y = is.finite(.data$CHI2Y_P_VALUE) & .data$CHI2Y_P_VALUE < 0.05 / dplyr::n(),
      LOGITTEST = is.finite(.data$LOGITTEST_P_VALUE) & .data$LOGITTEST_P_VALUE < 0.05 / dplyr::n()) %>%
    dplyr::ungroup()
}
