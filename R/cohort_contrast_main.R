
#' Run CohortContrast Analysis
#' @param cdm Connection to database
#' @param targetTable Table for target cohort (tbl)
#' @param controlTable Table for control cohort (tbl)
#' @param pathToResults Path to the results folder, can be project's working directory
#' @param domainsIncluded list of CDM domains to include
#' @param minEnrichmentRatio Minimum target-to-control patient-prevalence ratio.
#'   Selection keeps ratios strictly greater than this value. Default is 10.
#'   For example, 2 means more than twice as prevalent. FALSE is equivalent to 0.
#'   This selection cutoff is replaced when `maxConcepts` is supplied.
#' @param maxConcepts Positive whole number limiting concepts ranked by enrichment,
#'   or FALSE (default) for no limit. It caps each abstraction level before tests
#'   and ranks selected concepts afterwards instead of using `minEnrichmentRatio`.
#' @param minTargetPrevalence Patient-prevalence fraction used by the optional
#'   correlation-combining step. For example, 0.01 means 1 percent. Default is
#'   0.005. FALSE is equivalent to 0. It does not filter the initial statistical screen.
#' @param complementaryMappingTable Optional data frame with `CONCEPT_ID`,
#'   `NEW_CONCEPT_ID` and `NEW_CONCEPT_NAME`; column names are case-insensitive.
#'   `ABSTRACTION_LEVEL` defaults to -1 and `TYPE` to `"custom"`. Uses the same
#'   validation and merging rules as [applyConceptMapping()]. Mappings apply
#'   after abstraction levels are generated and before the initial statistical
#'   screen; unlisted concepts are retained. `NULL` or a valid empty table means
#'   no custom mapping.
#' @param runChi2YTests Boolean for running the CHI2Y test (chi-squared test
#'   for two proportions with Yates continuity correction).
#' @param runLogitTests boolean for logit-tests
#' @param getAllAbstractions boolean for creating abstractions' levels for the imported data, this is useful when using GUI and exploring data
#' @param getSourceData boolean for fetching source data
#' @param maximumAbstractionLevel Maximum level of abstraction allowed
#' @param createOutputFiles Boolean for creating output files, the default value is TRUE
#' @param studyName Name of the output study folder inside `pathToResults`.
#'   Defaults to a timestamped name when saving.
#' @param overwrite Whether to replace an existing study folder when saving.
#'   Defaults to FALSE. An existing named destination is checked before analysis.
#' @param runRemoveTemporalBias Logical; when `TRUE`, runs `removeTemporalBias()`
#'   as an optional post-processing step.
#' @param removeTemporalBiasArgs A list of additional arguments passed to
#'   `removeTemporalBias()` (for example `ratio`, `alpha`, `domainsIncluded`,
#'   `removeIdentified`). Missing arguments default to `ratio = 1`,
#'   `alpha = 0.05`, `domainsIncluded = NULL`, and `removeIdentified = TRUE`.
#' @param runAutomaticHierarchyCombineConcepts Logical; when `TRUE`, runs
#'   `automaticHierarchyCombineConcepts()` after temporal-bias processing.
#' @param automaticHierarchyCombineConceptsArgs A list of additional arguments
#'   passed to `automaticHierarchyCombineConcepts()` (for example
#'   `abstractionLevel`, `minDepthAllowed`, `allowOnlyMinors`). Missing
#'   arguments default to `abstractionLevel = -1`, `minDepthAllowed = 0`,
#'   and `allowOnlyMinors = TRUE`.
#' @param runAutomaticCorrelationCombineConcepts Logical; when `TRUE`, runs
#'   `automaticCorrelationCombineConcepts()` after hierarchy combining.
#' @param automaticCorrelationCombineConceptsArgs A list of additional arguments
#'   passed to `automaticCorrelationCombineConcepts()` (for example
#'   `abstractionLevel`, `minCorrelation`, `maxDaysInBetween`,
#'   `heritageDriftAllowed`). Missing arguments default to
#'   `abstractionLevel = -1`, `minCorrelation = 0.7`,
#'   `maxDaysInBetween = 1`, and `heritageDriftAllowed = FALSE`.
#' @param numCores Number of cores to allocate to parallel processing.
#'   Defaults to 20 percent of detected cores (minimum 1).
#' @param prevalenceCutOff Deprecated alias for \code{minEnrichmentRatio}.
#' @param topK Deprecated alias for \code{maxConcepts}. The legacy value zero
#'   disables the limit, as does \code{FALSE}; \code{maxConcepts = 0} is invalid.
#' @param presenceFilter Deprecated alias for \code{minTargetPrevalence}.
#' @param complName Deprecated alias for \code{studyName}.
#' @details
#' Existing calls using the deprecated names remain supported and produce one
#' warning listing the replacement names. Supplying an old name together with
#' its replacement is an error, even when the values are equal. Omitted aliases
#' do not override the new defaults. An explicitly supplied \code{complName = NULL}
#' retains automatic study naming. The original positional argument order is
#' unchanged; use the new names when updating scripts.
#' @return A CohortContrastObject. This is a list with the main analysis tables
#'   data_patients, data_initial, data_person, data_features, conceptsData,
#'   complementaryMappingTable, selectedFeatureData, trajectoryDataList, and
#'   config. Together these components contain the processed cohort-level,
#'   person-level, feature-level, optional mapping, and configuration outputs
#'   produced by the workflow.
#' @importFrom dplyr %>%
#' @importFrom foreach %dopar%
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("CDMConnector", quietly = TRUE) &&
#'     requireNamespace("DBI", quietly = TRUE) &&
#'     requireNamespace("duckdb", quietly = TRUE) &&
#'     nzchar(Sys.getenv("EUNOMIA_DATA_FOLDER")) &&
#'     isTRUE(tryCatch(
#'       CDMConnector::eunomiaIsAvailable("GiBleed"),
#'       error = function(...) FALSE
#'     ))) {
#'   pathToJSON <- system.file(
#'     "example", "example_json", "diclofenac",
#'     package = "CohortContrast"
#'   )
#'   con <- DBI::dbConnect(
#'     duckdb::duckdb(),
#'     dbdir = CDMConnector::eunomiaDir("GiBleed")
#'   )
#'   cdm <- CDMConnector::cdmFromCon(
#'     con = con,
#'     cdmName = "eunomia",
#'     cdmSchema = "main",
#'     writeSchema = "main"
#'   )
#'
#'   targetTable <- cohortFromJSON(pathToJSON = pathToJSON, cdm = cdm)
#'   controlTable <- createControlCohortInverse(cdm = cdm, targetTable = targetTable)
#'
#'   result <- CohortContrast(
#'     cdm = cdm,
#'     targetTable = targetTable,
#'     controlTable = controlTable,
#'     pathToResults = tempdir(),
#'     minEnrichmentRatio = 1,
#'     maxConcepts = 3,
#'     minTargetPrevalence = FALSE,
#'     runChi2YTests = TRUE,
#'     runLogitTests = TRUE,
#'     createOutputFiles = FALSE,
#'     numCores = 1
#'   )
#'
#'   head(result$data_features)
#'   DBI::dbDisconnect(con, shutdown = TRUE)
#' }
#' }
#'
CohortContrast <- function(cdm,
                           targetTable = NULL,
                           controlTable = NULL,
                           pathToResults = getwd(),
                           domainsIncluded = c(
                             "Drug",
                             "Condition",
                             "Measurement",
                             "Observation",
                             "Procedure",
                             "Visit",
                             "Visit detail",
                             "Death"
                           ),
                           minEnrichmentRatio = 10,
                           maxConcepts = FALSE,
                           minTargetPrevalence = 0.005,
                           complementaryMappingTable = NULL,
                           runChi2YTests = TRUE,
                           runLogitTests = TRUE,
                           getAllAbstractions = FALSE,
                           getSourceData = FALSE,
                           maximumAbstractionLevel = 5,
                           createOutputFiles = TRUE,
                           studyName = NULL,
                           runRemoveTemporalBias = FALSE,
                           removeTemporalBiasArgs = list(),
                           runAutomaticHierarchyCombineConcepts = FALSE,
                           automaticHierarchyCombineConceptsArgs = list(),
                           runAutomaticCorrelationCombineConcepts = FALSE,
                           automaticCorrelationCombineConceptsArgs = list(),
                           numCores = max(1L, ceiling(0.2 * parallel::detectCores()), na.rm = TRUE),
                           overwrite = FALSE,
                           prevalenceCutOff = NULL,
                           topK = NULL,
                           presenceFilter = NULL,
                           complName = NULL
                           ) {

  aliases <- c(prevalenceCutOff = "minEnrichmentRatio", topK = "maxConcepts",
               presenceFilter = "minTargetPrevalence", complName = "studyName")
  oldProvided <- c(!missing(prevalenceCutOff), !missing(topK),
                   !missing(presenceFilter), !missing(complName))
  newProvided <- c(!missing(minEnrichmentRatio), !missing(maxConcepts),
                   !missing(minTargetPrevalence), !missing(studyName))
  conflicts <- oldProvided & newProvided
  if (any(conflicts)) {
    pairs <- paste0("`", names(aliases)[conflicts], "` and `", aliases[conflicts], "`")
    stop("Supply only one argument name for each setting: ", paste(pairs, collapse = ", "), ".", call. = FALSE)
  }
  if (oldProvided[[1]]) minEnrichmentRatio <- prevalenceCutOff
  if (oldProvided[[2]]) {
    maxConcepts <- topK
    # Historical topK comparisons treated numeric zero as FALSE.
    if (is.numeric(topK) && length(topK) == 1L && is.finite(topK) && topK == 0) {
      maxConcepts <- FALSE
    }
  }
  if (oldProvided[[3]]) minTargetPrevalence <- presenceFilter
  if (oldProvided[[4]]) studyName <- complName
  if (any(oldProvided)) {
    replacements <- paste0(names(aliases)[oldProvided], " -> ", aliases[oldProvided])
    warning("Deprecated CohortContrast argument names: ", paste(replacements, collapse = ", "),
            ". Use the replacement names in new code.", call. = FALSE)
  }

  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("`overwrite` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!isFALSE(minEnrichmentRatio) &&
      (!is.numeric(minEnrichmentRatio) || length(minEnrichmentRatio) != 1L ||
       !is.finite(minEnrichmentRatio) || minEnrichmentRatio < 0)) {
    stop("`minEnrichmentRatio` must be a non-negative number or FALSE.", call. = FALSE)
  }
  if (!isFALSE(minTargetPrevalence) &&
      (!is.numeric(minTargetPrevalence) || length(minTargetPrevalence) != 1L ||
       !is.finite(minTargetPrevalence) || minTargetPrevalence < 0 || minTargetPrevalence > 1)) {
    stop("`minTargetPrevalence` must be a fraction from 0 to 1 or FALSE (0.01 means 1%).", call. = FALSE)
  }
  if (!isFALSE(maxConcepts) &&
      (!is.numeric(maxConcepts) || length(maxConcepts) != 1L ||
       !is.finite(maxConcepts) || maxConcepts < 1 || maxConcepts != floor(maxConcepts))) {
    stop("`maxConcepts` must be a positive whole number or FALSE.", call. = FALSE)
  }
  if (!is.null(studyName) &&
      (!is.character(studyName) || length(studyName) != 1L || is.na(studyName) ||
       !nzchar(trimws(studyName)) || studyName %in% c(".", "..") ||
       grepl("[/\\\\]", studyName))) {
    stop("`studyName` must be one folder name without path separators.", call. = FALSE)
  }
  validateStudyFolderPath(pathToResults, "pathToResults")
  pathToResults <- path.expand(pathToResults)
  if (file.exists(pathToResults) && !dir.exists(pathToResults)) {
    stop("`pathToResults` is an existing file.", call. = FALSE)
  }
  if (isTRUE(createOutputFiles)) {
    if (is.null(studyName)) studyName <- paste0("CohortContrast_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    studyPath <- file.path(pathToResults, studyName)
    if (file.exists(studyPath) && (!overwrite || !dir.exists(studyPath))) {
      stop("Study destination already exists: ", studyPath,
           ". Use another studyName or `overwrite = TRUE` to replace a study folder.", call. = FALSE)
    }
  }

  # Keep the existing calculation and stored configuration fields unchanged.
  complName <- studyName
  prevalenceCutOff <- minEnrichmentRatio
  presenceFilter <- minTargetPrevalence
  topK <- maxConcepts

  complementaryMappingTable <- normalizeComplementaryMappingTable(complementaryMappingTable)
  preparedInputs <- prepareCohortInputs(
    cdm = cdm,
    targetTable = targetTable,
    controlTable = controlTable,
    pathToResults = pathToResults
  )
  cdm <- preparedInputs$cdm
  pathToResults <- preparedInputs$pathToResults
  targetCohortId <- 2

  config <- buildCohortContrastConfig(
    complName = complName,
    domainsIncluded = domainsIncluded,
    topK = topK,
    prevalenceCutOff = prevalenceCutOff,
    presenceFilter = presenceFilter,
    runChi2YTests = runChi2YTests,
    runLogitTests = runLogitTests,
    getAllAbstractions = getAllAbstractions,
    getSourceData = getSourceData,
    runRemoveTemporalBias = runRemoveTemporalBias,
    runAutomaticHierarchyCombineConcepts = runAutomaticHierarchyCombineConcepts,
    runAutomaticCorrelationCombineConcepts = runAutomaticCorrelationCombineConcepts
  )

  data <- generateTables(
    cdm = cdm,
    domainsIncluded = domainsIncluded
  )
  data <- initializeCohortContrastData(
    data = data,
    cdm = cdm,
    config = config,
    complementaryMappingTable = complementaryMappingTable
  )
  data <- applyAbstractionMappings(
    data = data,
    cdm = cdm,
    complementaryMappingTable = complementaryMappingTable,
    getAllAbstractions = getAllAbstractions,
    maximumAbstractionLevel = maximumAbstractionLevel,
    numCores = numCores
  )

  if (getSourceData) {
    data <- generateSourceTables(
      data = data,
      domainsIncluded = domainsIncluded
    )
  }

  data$config$maximumAbstractionLevel <- maximumAbstractionLevel
  data$config$numCores <- numCores
  data$comparisonSource <- captureComparisonSource(data)
  data <- createDataFeatures(data, topK)
  data <- handleTests(
    data = data,
    targetCohortId = targetCohortId,
    presenceFilter = presenceFilter,
    runChi2YTests = runChi2YTests,
    runLogitTests = runLogitTests,
    numCores = numCores
  )
  data <- handleFeatureSelection(
    data = data,
    pathToResults = pathToResults,
    topK = topK,
    prevalenceCutOff = prevalenceCutOff,
    targetCohortId = targetCohortId,
    runChi2YTests = runChi2YTests,
    runLogitTests = runLogitTests,
    createOutputFiles = createOutputFiles
  )
  data <- finalizeCohortContrastData(data)

  optionalProcessing <- runOptionalWorkflowSteps(
    data = data,
    cdm = cdm,
    runRemoveTemporalBias = runRemoveTemporalBias,
    removeTemporalBiasArgs = removeTemporalBiasArgs,
    runAutomaticHierarchyCombineConcepts = runAutomaticHierarchyCombineConcepts,
    automaticHierarchyCombineConceptsArgs = automaticHierarchyCombineConceptsArgs,
    runAutomaticCorrelationCombineConcepts = runAutomaticCorrelationCombineConcepts,
    automaticCorrelationCombineConceptsArgs = automaticCorrelationCombineConceptsArgs
  )
  data <- optionalProcessing$data

  if (optionalProcessing$stepsApplied) {
    data <- handleFeatureSelection(
      data = data,
      pathToResults = pathToResults,
      topK = topK,
      prevalenceCutOff = prevalenceCutOff,
      targetCohortId = "target",
      runChi2YTests = runChi2YTests,
      runLogitTests = runLogitTests,
      createOutputFiles = FALSE
    )
    # Older optional processors operate on the selected legacy projection.
    # Do not advertise their pre-processing source as the current full target.
    data$comparisonSource <- captureComparisonSource(data, complete = FALSE)
  }

  if (createOutputFiles) {
    createPathToResults(pathToResults = pathToResults)
    saveResult(data, pathToResults, overwrite = overwrite)
  }

  return(data)
}

emptyComplementaryMappingTable <- function() {
  data.frame(
    CONCEPT_ID = integer(),
    CONCEPT_NAME = character(),
    NEW_CONCEPT_ID = integer(),
    NEW_CONCEPT_NAME = character(),
    ABSTRACTION_LEVEL = integer(),
    TYPE = character(),
    stringsAsFactors = FALSE
  )
}

prepareCohortInputs <- function(cdm,
                                targetTable,
                                controlTable,
                                pathToResults) {
  cli::cli_alert_info("Making sure target and cohort tables are correct")
  assertRequiredCohortTable(targetTable)
  assertRequiredCohortTable(controlTable)
  pathToResults <- normalizePath(pathToResults, winslash = "/", mustWork = FALSE)

  list(
    cdm = createCohortContrastCdm(cdm = cdm, targetTable = targetTable, controlTable = controlTable),
    pathToResults = pathToResults
  )
}

normalizeComplementaryMappingTable <- function(complementaryMappingTable) {
  if (is.null(complementaryMappingTable)) return(emptyComplementaryMappingTable())
  validateConceptMappingTable(complementaryMappingTable)
}

buildCohortContrastConfig <- function(complName,
                                      domainsIncluded,
                                      topK,
                                      prevalenceCutOff,
                                      presenceFilter,
                                      runChi2YTests,
                                      runLogitTests,
                                      getAllAbstractions,
                                      getSourceData,
                                      runRemoveTemporalBias,
                                      runAutomaticHierarchyCombineConcepts,
                                      runAutomaticCorrelationCombineConcepts) {
  list(
    complName = complName,
    domainsIncluded = domainsIncluded,
    topK = topK,
    prevalenceCutOff = prevalenceCutOff,
    presenceFilter = presenceFilter,
    runChi2YTests = runChi2YTests,
    runLogitTests = runLogitTests,
    getAllAbstractions = getAllAbstractions,
    getSourceData = getSourceData,
    runRemoveTemporalBias = runRemoveTemporalBias,
    runAutomaticHierarchyCombineConcepts = runAutomaticHierarchyCombineConcepts,
    runAutomaticCorrelationCombineConcepts = runAutomaticCorrelationCombineConcepts
  )
}

normalizeOptionalStepArgs <- function(args, argName) {
  if (is.null(args)) {
    return(list())
  }
  if (!is.list(args)) {
    stop(paste0("`", argName, "` must be a list."))
  }
  args
}

formatOptionalArgValueForLog <- function(value) {
  if (is.null(value)) {
    return("NULL")
  }
  if (length(value) == 1) {
    if (is.character(value)) {
      return(paste0("\"", value, "\""))
    }
    return(as.character(value))
  }
  paste0(utils::capture.output(dput(value)), collapse = " ")
}

applyOptionalStepDefaults <- function(args, defaults, stepLabel) {
  argsWithDefaults <- args
  for (name in names(defaults)) {
    useDefault <- !(name %in% names(argsWithDefaults)) || is.null(argsWithDefaults[[name]])
    if (isTRUE(useDefault)) {
      argsWithDefaults[[name]] <- defaults[[name]]
      cli::cli_alert_info(
        "Using default {stepLabel} argument `{name} = {formatOptionalArgValueForLog(defaults[[name]])}` (not provided by user)."
      )
    }
  }
  argsWithDefaults
}

dropReservedOptionalArgs <- function(args, reservedNames, stepLabel) {
  if (length(args) == 0) {
    return(args)
  }
  argNames <- names(args)
  if (is.null(argNames)) {
    return(args)
  }

  reservedPresent <- intersect(argNames, reservedNames)
  if (length(reservedPresent) > 0) {
    cli::cli_warn(
      "Ignoring reserved arguments for {stepLabel}: {paste(reservedPresent, collapse = ', ')}"
    )
    args <- args[setdiff(argNames, reservedPresent)]
  }
  args
}

runOptionalWorkflowSteps <- function(data,
                                     cdm,
                                     runRemoveTemporalBias = FALSE,
                                     removeTemporalBiasArgs = list(),
                                     runAutomaticHierarchyCombineConcepts = FALSE,
                                     automaticHierarchyCombineConceptsArgs = list(),
                                     runAutomaticCorrelationCombineConcepts = FALSE,
                                     automaticCorrelationCombineConceptsArgs = list()) {
  removeTemporalBiasDefaults <- list(
    ratio = 1,
    alpha = 0.05,
    domainsIncluded = NULL,
    removeIdentified = TRUE
  )
  automaticHierarchyDefaults <- list(
    abstractionLevel = -1,
    minDepthAllowed = 0,
    allowOnlyMinors = TRUE
  )
  automaticCorrelationDefaults <- list(
    abstractionLevel = -1,
    minCorrelation = 0.7,
    maxDaysInBetween = 1,
    heritageDriftAllowed = FALSE
  )

  stepsApplied <- FALSE

  if (isTRUE(runRemoveTemporalBias)) {
    removeTemporalBiasArgs <- normalizeOptionalStepArgs(removeTemporalBiasArgs, "removeTemporalBiasArgs")
    removeTemporalBiasArgs <- applyOptionalStepDefaults(
      args = removeTemporalBiasArgs,
      defaults = removeTemporalBiasDefaults,
      stepLabel = "removeTemporalBias()"
    )
    cli::cli_alert_info("Running optional step: removeTemporalBias()")
    callArgs <- dropReservedOptionalArgs(
      args = removeTemporalBiasArgs,
      reservedNames = c("data", "cdm"),
      stepLabel = "removeTemporalBias()"
    )
    temporalBiasResult <- do.call(removeTemporalBias, c(list(data = data, cdm = cdm), callArgs))
    if (is.list(temporalBiasResult) && !is.null(temporalBiasResult$data)) {
      data <- temporalBiasResult$data
    } else {
      cli::cli_warn("removeTemporalBias() did not return a list with a `data` element. Keeping the existing object.")
    }
    stepsApplied <- TRUE
  }

  if (isTRUE(runAutomaticHierarchyCombineConcepts)) {
    automaticHierarchyCombineConceptsArgs <- normalizeOptionalStepArgs(
      automaticHierarchyCombineConceptsArgs,
      "automaticHierarchyCombineConceptsArgs"
    )
    automaticHierarchyCombineConceptsArgs <- applyOptionalStepDefaults(
      args = automaticHierarchyCombineConceptsArgs,
      defaults = automaticHierarchyDefaults,
      stepLabel = "automaticHierarchyCombineConcepts()"
    )
    cli::cli_alert_info("Running optional step: automaticHierarchyCombineConcepts()")
    callArgs <- dropReservedOptionalArgs(
      args = automaticHierarchyCombineConceptsArgs,
      reservedNames = "data",
      stepLabel = "automaticHierarchyCombineConcepts()"
    )
    hierarchyInput <- data
    # Optional legacy processors share one flat projection. The main workflow
    # captures their final source after all processors have completed.
    legacyHierarchyInput <- !hasComparisonStudy(hierarchyInput)
    if (legacyHierarchyInput) hierarchyInput$comparisonSource <- NULL
    data <- do.call(automaticHierarchyCombineConcepts, c(list(data = hierarchyInput), callArgs))
    if (legacyHierarchyInput && hasComparisonStudy(data)) {
      baseline <- data.table::copy(data$target$hierarchyMappingState)
      flat <- data.table::copy(data)
      if (length(data$comparisons)) {
        projection <- comparisonAsLegacy(data, data$activeComparison, restrictFeatures = FALSE)
        flat[names(projection)] <- projection
      }
      flat[c("schemaVersion", "target", "comparisons", "activeComparison", "revision")] <- NULL
      flat$comparisonSource <- NULL
      flat$config$hierarchyMappingState <- baseline
      data <- flat
    }
    stepsApplied <- TRUE
  }

  if (isTRUE(runAutomaticCorrelationCombineConcepts)) {
    automaticCorrelationCombineConceptsArgs <- normalizeOptionalStepArgs(
      automaticCorrelationCombineConceptsArgs,
      "automaticCorrelationCombineConceptsArgs"
    )
    automaticCorrelationCombineConceptsArgs <- applyOptionalStepDefaults(
      args = automaticCorrelationCombineConceptsArgs,
      defaults = automaticCorrelationDefaults,
      stepLabel = "automaticCorrelationCombineConcepts()"
    )
    cli::cli_alert_info("Running optional step: automaticCorrelationCombineConcepts()")
    callArgs <- dropReservedOptionalArgs(
      args = automaticCorrelationCombineConceptsArgs,
      reservedNames = "data",
      stepLabel = "automaticCorrelationCombineConcepts()"
    )
    data <- do.call(automaticCorrelationCombineConcepts, c(list(data = data), callArgs))
    stepsApplied <- TRUE
  }

  list(data = data, stepsApplied = stepsApplied)
}

initializeCohortContrastData <- function(data, cdm, config, complementaryMappingTable) {
  data$config <- config
  data$complementaryMappingTable <- emptyComplementaryMappingTable()
  data$conceptsData <- list(
    concept_ancestor = cdm$concept_ancestor %>% as.data.frame(),
    concept = cdm$concept %>% as.data.frame() %>% dplyr::filter(is.na(.data$invalid_reason))
  )
  data
}

applyAbstractionMappings <- function(data,
                                     cdm,
                                     complementaryMappingTable,
                                     getAllAbstractions,
                                     maximumAbstractionLevel,
                                     numCores) {
  complementaryMappingTable <- normalizeComplementaryMappingTable(complementaryMappingTable)
  if (getAllAbstractions) {
    cl <- parallel::makeCluster(numCores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    doParallel::registerDoParallel(cl)
    assertAncestryCompleteness(cdm)
    printCustomMessage("Get data for all concept abstraction levels ...")
    maxMinLevels <- data$conceptsData$concept_ancestor %>%
      dplyr::group_by(.data$descendant_concept_id) %>%
      dplyr::summarise(maximum_minimal_separation = max(.data$max_levels_of_separation))

    maxAbstraction <- NULL
    newDataPatients <- foreach::foreach(
      maxAbstraction = maximumAbstractionLevel:0,
      .combine = rbind,
      .packages = c("CohortContrast", "dplyr"),
      .export = c("maxAbstraction")
    ) %dopar% {
      abstractionMapping <- generateMappingTable(
        abstractionLevel = maxAbstraction,
        data = data,
        maxMinDataFrame = maxMinLevels
      )
      abstractionMapping <- updateMapping(abstractionMapping)
      handleMapping(
        data = data,
        complementaryMappingTable = abstractionMapping,
        abstractionLevel = maxAbstraction
      )
    }
    data$data_patients <- rbind(data$data_patients, newDataPatients)
  }

  if (nrow(complementaryMappingTable) == 0) {
    return(data)
  }

  remapped <- remapConceptPatients(
    data$data_patients, complementaryMappingTable, data$complementaryMappingTable
  )
  data$data_patients <- remapped$patients
  data$complementaryMappingTable <- remapped$history
  data
}

finalizeCohortContrastData <- function(data) {
  data$data_patients <- dplyr::mutate(
    data$data_patients,
    COHORT_DEFINITION_ID = dplyr::if_else(.data$COHORT_DEFINITION_ID == 2, "target", "control")
  )
  data$data_initial <- dplyr::mutate(
    data$data_initial,
    COHORT_DEFINITION_ID = dplyr::if_else(.data$COHORT_DEFINITION_ID == 2, "target", "control")
  )
  if (!is.data.frame(data$complementaryMappingTable)) {
    data$complementaryMappingTable <- emptyComplementaryMappingTable()
  }
  if (is.null(data$selectedFeatureData) && !is.null(data$trajectoryDataList)) {
    data$selectedFeatureData <- data$trajectoryDataList
  }
  if (is.null(data$trajectoryDataList) && !is.null(data$selectedFeatureData)) {
    data$trajectoryDataList <- data$selectedFeatureData
  }
  createCohortContrastObject(data)
}
