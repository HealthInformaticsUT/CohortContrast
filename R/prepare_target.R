#' Prepare a Target for Repeated Comparisons
#'
#' Extracts one target population without statistical selection or a comparator.
#' Add named comparisons with [addComparison()]. Cohort inputs use the same
#' four-column format as [CohortContrast()].
#'
#' @param cdm A CDMConnector reference with a writable cohort schema.
#' @param targetTable Target cohort table containing `cohort_definition_id`,
#'   `subject_id`, `cohort_start_date` and `cohort_end_date`.
#' @param domainsIncluded Character vector of OMOP domains to extract.
#' @param getAllAbstractions Include generated abstraction levels.
#' @param maximumAbstractionLevel Highest generated abstraction level.
#' @param numCores Number of workers for abstraction generation.
#' @param studyName Optional name recorded in the object.
#' @return A patient-level `CohortContrastObject` containing the complete extracted
#'   target and no comparisons. No files are written.
#' @details
#' All extracted concepts remain available until explicitly removed. Preparing
#' a target does not run tests, choose a control population or create matches.
#' A comparator name is a label, not a statistical design: comparisons use the
#' configured CHI2Y/logistic tests and do not infer pairing from names such as
#' `"self"` or `"matched"`.
#' @examples
#' \dontrun{
#' study <- prepareTarget(cdm, targetTable, domainsIncluded = "Drug")
#' study <- addComparison(study, "self", controlTable = selfTable, cdm = cdm)
#' study <- addComparison(study, "matched", controlTable = matchedTable, cdm = cdm)
#' getDataFeatures(study, comparison = c("self", "matched"))
#' }
#' @export
prepareTarget <- function(cdm,
                          targetTable,
                          domainsIncluded = c("Drug", "Condition", "Measurement",
                            "Observation", "Procedure", "Visit", "Visit detail", "Death"),
                          getAllAbstractions = FALSE,
                          maximumAbstractionLevel = 5,
                          numCores = 1,
                          studyName = NULL) {
  extracted <- extractComparatorData(
    cdm, targetTable, domainsIncluded, getAllAbstractions,
    maximumAbstractionLevel, numCores
  )
  extracted$data_patients$COHORT_DEFINITION_ID <- rep("target", nrow(extracted$data_patients))
  extracted$data_initial$COHORT_DEFINITION_ID <- rep("target", nrow(extracted$data_initial))
  extracted$config <- list(
    complName = studyName, domainsIncluded = unique(domainsIncluded),
    getAllAbstractions = getAllAbstractions,
    maximumAbstractionLevel = maximumAbstractionLevel, numCores = numCores,
    patientLevelData = TRUE, runChi2YTests = TRUE, runLogitTests = TRUE,
    topK = FALSE, prevalenceCutOff = 0, presenceFilter = 0
  )
  total <- dplyr::n_distinct(extracted$data_initial$SUBJECT_ID)
  extracted$data_features <- extracted$data_patients %>%
    dplyr::group_by(.data$CONCEPT_ID, .data$CONCEPT_NAME,
      .data$ABSTRACTION_LEVEL, .data$HERITAGE) %>%
    dplyr::summarise(
      TARGET_SUBJECT_COUNT = dplyr::n_distinct(.data$PERSON_ID[.data$PREVALENCE > 0]),
      TIME_TO_EVENT = list(unlist(.data$TIME_TO_EVENT)), .groups = "drop") %>%
    dplyr::mutate(TARGET_SUBJECT_PREVALENCE = .data$TARGET_SUBJECT_COUNT / total,
      CONTROL_SUBJECT_COUNT = NA_integer_, CONTROL_SUBJECT_PREVALENCE = NA_real_,
      PREVALENCE_DIFFERENCE_RATIO = NA_real_, CHI2Y = NA, CHI2Y_P_VALUE = NA_real_,
      LOGITTEST = NA, LOGITTEST_P_VALUE = NA_real_)
  extracted$data_features$OCCURRENCE <- rep(NA_integer_, nrow(extracted$data_features))
  extracted$coverage <- list(mode = "full", complete = TRUE,
    domainsIncluded = unique(domainsIncluded), getAllAbstractions = getAllAbstractions)
  extracted$complementaryMappingTable <- emptyComplementaryMappingTable()
  study <- createCohortContrastObject(extracted)
  study$coverage <- extracted$coverage
  study$cohort_table <- extracted$cohort_table
  initializeTargetStudy(study)
}

# Extract exactly one population through the existing database-domain queries.
# The empty control table is only a way to reuse the existing cohort insertion;
# no second population is queried and no feature-selection step is run.
extractComparatorData <- function(cdm, controlTable, domainsIncluded,
                                  getAllAbstractions = FALSE,
                                  maximumAbstractionLevel = 5,
                                  numCores = 1) {
  cohort <- as.data.frame(controlTable)
  assertRequiredCohortTable(cohort)
  allowed <- c("Drug", "Condition", "Measurement", "Observation", "Procedure",
    "Visit", "Visit detail", "Death")
  if (!is.character(domainsIncluded) || !length(domainsIncluded) ||
      anyNA(domainsIncluded) || any(!domainsIncluded %in% allowed)) {
    stop("`domainsIncluded` must contain recognised OMOP domain names.", call. = FALSE)
  }
  if (!is.logical(getAllAbstractions) || length(getAllAbstractions) != 1L ||
      is.na(getAllAbstractions)) stop("`getAllAbstractions` must be TRUE or FALSE.", call. = FALSE)
  if (!is.numeric(maximumAbstractionLevel) || length(maximumAbstractionLevel) != 1L ||
      !is.finite(maximumAbstractionLevel) || maximumAbstractionLevel < 0 ||
      maximumAbstractionLevel != floor(maximumAbstractionLevel)) {
    stop("`maximumAbstractionLevel` must be a non-negative whole number.", call. = FALSE)
  }
  if (!is.numeric(numCores) || length(numCores) != 1L || !is.finite(numCores) ||
      numCores < 1 || numCores != floor(numCores)) {
    stop("`numCores` must be a positive whole number.", call. = FALSE)
  }
  original <- data.table::copy(cohort)
  cdm <- createCohortContrastCdm(cdm, targetTable = cohort, controlTable = cohort[0, ])
  data <- generateTables(cdm, unique(domainsIncluded))
  data <- initializeCohortContrastData(data, cdm,
    config = list(domainsIncluded = unique(domainsIncluded)),
    complementaryMappingTable = emptyComplementaryMappingTable())
  data <- applyAbstractionMappings(data, cdm, emptyComplementaryMappingTable(),
    getAllAbstractions, maximumAbstractionLevel, numCores)
  data$data_patients$COHORT_DEFINITION_ID <- rep("control", nrow(data$data_patients))
  data$data_initial$COHORT_DEFINITION_ID <- rep("control", nrow(data$data_initial))
  data$cohort_table <- original
  data$cdm <- NULL
  data
}

# Capture the extraction before legacy top-concept selection prunes the view.
captureComparisonSource <- function(data, complete = TRUE) {
  if (!all(vapply(data[c("data_patients", "data_initial", "data_person")],
      is.data.frame, logical(1)))) return(NULL)
  # Match the canonical display names chosen by the legacy feature stage,
  # without pruning any of the extracted concept records.
  normalized <- suppressMessages(resolveConceptNameOverlap(data.table::copy(data)))
  source <- normalized[c("data_patients", "data_initial", "data_person")]
  for (component in c("data_patients", "data_initial")) {
    labels <- as.character(source[[component]]$COHORT_DEFINITION_ID)
    labels[labels == "2"] <- "target"
    labels[labels == "1"] <- "control"
    source[[component]]$COHORT_DEFINITION_ID <- labels
  }
  source$coverage <- list(mode = if (complete) "full" else "retained", complete = complete)
  source
}
