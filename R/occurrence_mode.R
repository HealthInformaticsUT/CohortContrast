# Occurrence projections keep canonical evidence intact and operate on both
# cohort roles independently, including self-comparisons with shared IDs.
normalizeOccurrenceMode <- function(mode, argument = "occurrence") {
  if (length(mode) != 1L || is.list(mode)) stop(argument, " must be NA, 'all', or an occurrence from 1 to 10.", call. = FALSE)
  if (is.na(mode)) return("all")
  if (is.logical(mode)) stop(argument, " must be NA, 'all', or an occurrence from 1 to 10.", call. = FALSE)
  value <- as.character(mode)
  if (value == "all") return("all")
  if (value %in% c("first", "1")) return("first")
  if (value %in% as.character(2:10)) return(value)
  stop(argument, " must be NA, 'all', or an occurrence from 1 to 10.", call. = FALSE)
}

occurrenceNumber <- function(mode) {
  mode <- normalizeOccurrenceMode(mode)
  if (mode == "all") NA_integer_ else if (mode == "first") 1L else as.integer(mode)
}

studyOccurrenceMode <- function(data) {
  mode <- data$occurrenceMode
  if (is.null(mode) && is.list(data$config)) mode <- data$config$occurrenceMode
  if (is.null(mode)) mode <- "all"
  normalizeOccurrenceMode(mode)
}

occurrencePatientGroups <- function(patients) {
  keys <- c("COHORT_DEFINITION_ID", "PERSON_ID", "CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
  if (!all(c(keys, "PREVALENCE", "TIME_TO_EVENT") %in% names(patients))) {
    stop("Occurrence selection requires patient concept records with timing lists.", call. = FALSE)
  }
  groups <- dplyr::group_indices(dplyr::group_by(patients, dplyr::across(dplyr::all_of(keys)), .drop = FALSE))
  split(seq_len(nrow(patients)), groups)
}

occurrenceTimes <- function(values) {
  values <- suppressWarnings(as.numeric(unlist(values, use.names = FALSE)))
  sort(unique(values[is.finite(values)]))
}

# Project plain timing vectors together rather than sorting each clinical group
# separately. Existing grouping determines row order and keeps raw IDs/scopes.
# Other timing classes retain occurrenceTimes() and its coercion behavior.
numericOccurrenceProjection <- function(patients, rows, ordinal, countsOnly = FALSE) {
  plain <- typeof(patients$PREVALENCE) %in% c("integer", "double", "logical") &&
    !is.object(patients$PREVALENCE) && is.list(patients$TIME_TO_EVENT) &&
    all(vapply(patients$TIME_TO_EVENT, function(value) {
      is.null(value) || (typeof(value) %in% c("integer", "double", "logical") &&
        !is.object(value) && is.null(dim(value)))
    }, logical(1)))
  if (!plain) return(NULL)

  n <- length(rows)
  group <- integer(nrow(patients))
  group[unlist(rows, use.names = FALSE)] <- rep.int(seq_len(n), lengths(rows))
  first <- vapply(rows, `[[`, integer(1), 1L)
  positive <- patients$PREVALENCE > 0
  positive[is.na(positive)] <- FALSE
  present <- tabulate(group[positive], nbins = n) > 0L
  values <- as.numeric(unlist(patients$TIME_TO_EVENT, use.names = FALSE))
  eventGroup <- rep.int(group, lengths(patients$TIME_TO_EVENT))
  finite <- is.finite(values)
  values <- values[finite]
  eventGroup <- eventGroup[finite]
  if (length(values)) {
    indices <- order(eventGroup, values, method = "radix")
    values <- values[indices]
    eventGroup <- eventGroup[indices]
    different <- if (length(values) > 1L) {
      c(TRUE, diff(eventGroup) != 0L | values[-1L] != values[-length(values)])
    } else TRUE
    values <- values[different]
    eventGroup <- eventGroup[different]
  }
  counts <- tabulate(eventGroup, nbins = n)
  if (countsOnly) return(counts)
  eligible <- if (ordinal == 1L) present else present & counts >= ordinal
  chosen <- rep(NA_real_, n)
  enough <- counts >= ordinal
  starts <- cumsum(c(0, utils::head(as.double(counts), -1L)))
  chosen[enough] <- values[starts[enough] + ordinal]

  selected <- patients[first, , drop = FALSE]
  selected$PREVALENCE <- as.numeric(eligible)
  selected$TIME_TO_EVENT <- I(as.list(chosen))
  selected$OCCURRENCE <- rep(ordinal, nrow(selected))
  selected <- selected[eligible, , drop = FALSE]
  rownames(selected) <- NULL
  selected
}

occurrenceAvailableModes <- function(data) {
  frames <- if (length(data$comparisons)) lapply(names(data$comparisons), function(name) {
    branch <- data$comparisons[[name]]
    family <- if (is.data.frame(branch$occurrenceBaseFeatures)) branch$occurrenceBaseFeatures else branch$data_features
    flat <- comparisonAsLegacy(data, name, occurrence = "all", restrictFeatures = FALSE)
    flat$data_patients[comparisonKey(flat$data_patients) %in% comparisonKey(family), , drop = FALSE]
  }) else list(data$target$data_patients)
  maximum <- 1L
  for (patients in frames) if (is.data.frame(patients) && nrow(patients)) {
    rows <- occurrencePatientGroups(patients)
    counts <- numericOccurrenceProjection(patients, rows, ordinal = 1L, countsOnly = TRUE)
    if (is.null(counts)) {
      counts <- vapply(rows, function(index) length(occurrenceTimes(patients$TIME_TO_EVENT[index])), integer(1))
    }
    maximum <- max(maximum, min(10L, max(counts)))
  }
  c("all", "first", if (maximum >= 2L) as.character(seq.int(2L, maximum)))
}

occurrencePatients <- function(patients, mode) {
  mode <- normalizeOccurrenceMode(mode)
  patients <- as.data.frame(data.table::copy(patients))
  if (mode == "all") return(patients)
  ordinal <- occurrenceNumber(mode)
  if (!nrow(patients)) {
    patients$OCCURRENCE <- integer()
    return(patients)
  }
  rows <- occurrencePatientGroups(patients)
  projected <- numericOccurrenceProjection(patients, rows, ordinal)
  if (!is.null(projected)) return(projected)
  selected <- patients[vapply(rows, function(index) index[[1L]], integer(1)), , drop = FALSE]
  present <- vapply(rows, function(index) any(patients$PREVALENCE[index] > 0, na.rm = TRUE), logical(1))
  times <- lapply(rows, function(index) occurrenceTimes(patients$TIME_TO_EVENT[index]))
  eligible <- if (ordinal == 1L) present else present & lengths(times) >= ordinal
  selected$PREVALENCE <- as.numeric(eligible)
  selected$TIME_TO_EVENT <- I(lapply(seq_along(rows), function(i) {
    if (!eligible[[i]]) return(numeric())
    if (length(times[[i]]) >= ordinal) times[[i]][[ordinal]] else NA_real_
  }))
  selected$OCCURRENCE <- rep(ordinal, nrow(selected))
  selected <- selected[eligible, , drop = FALSE]
  rownames(selected) <- NULL
  selected
}

completeOccurrenceFeatures <- function(features, featureKeys) {
  if (is.null(featureKeys)) return(features)
  keys <- comparisonConceptKeys(featureKeys)
  index <- match(comparisonKey(keys), comparisonKey(features))
  result <- keys
  for (column in setdiff(names(features), names(keys))) result[[column]] <- features[[column]][index]
  for (column in intersect(c("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT"), names(result))) {
    result[[column]][is.na(result[[column]])] <- 0L
  }
  result$TIME_TO_EVENT <- I(lapply(index, function(i) if (is.na(i)) numeric() else features$TIME_TO_EVENT[[i]]))
  result
}

refreshOccurrenceFeatures <- function(data, name, returnProjection = FALSE) {
  branch <- data$comparisons[[name]]
  flat <- comparisonAsLegacy(data, name)
  finish <- function(branch) {
    if (!isTRUE(returnProjection)) return(branch)
    list(branch = branch, projection = list(name = name, occurrenceMode = studyOccurrenceMode(data),
      keys = comparisonConceptKeys(flat$data_features), flat = flat))
  }
  previous <- as.data.frame(if (is.data.frame(branch$occurrenceBaseFeatures)) branch$occurrenceBaseFeatures else branch$data_features)
  if (!nrow(previous)) {
    previous$OCCURRENCE <- integer()
    branch$data_features <- previous
    branch$selectedFeatureData <- reconstructSelectedFeatureData(previous, flat$data_patients, branch$config)
    return(finish(branch))
  }
  patients <- flat$data_patients[comparisonKey(flat$data_patients) %in% comparisonKey(previous), , drop = FALSE]
  recalculated <- as.data.frame(mappedConceptStatistics(patients, flat$data_initial,
    unique(previous$ABSTRACTION_LEVEL), branch$config, featureKeys = previous))
  index <- match(comparisonKey(previous), comparisonKey(recalculated))
  recalculated <- recalculated[index, , drop = FALSE]
  # Concept removal retains the original testing family. Changing event
  # multiplicity must not silently restart multiple-testing correction.
  family <- table(branch$testedConcepts$ABSTRACTION_LEVEL)
  denominator <- as.numeric(family[as.character(recalculated$ABSTRACTION_LEVEL)])
  denominator[is.na(denominator)] <- 1
  for (test in c("CHI2Y", "LOGITTEST")) {
    p <- recalculated[[paste0(test, "_P_VALUE")]]
    recalculated[[test]] <- is.finite(p) & p < 0.05 / denominator
  }
  samePresence <- previous$TARGET_SUBJECT_COUNT == recalculated$TARGET_SUBJECT_COUNT &
    previous$CONTROL_SUBJECT_COUNT == recalculated$CONTROL_SUBJECT_COUNT
  for (column in c("TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE")) {
    if (!column %in% names(previous)) {
      samePresence[] <- FALSE
    } else {
      samePresence <- samePresence & is.finite(previous[[column]]) &
        abs(previous[[column]] - recalculated[[column]]) <= sqrt(.Machine$double.eps)
    }
  }
  # Older analyses sometimes counted cohort intervals as denominators. With
  # repeated intervals, recount the full contingency tables rather than assume
  # that matching positive counts also establishes matching denominators.
  membership <- flat$data_initial[c("COHORT_DEFINITION_ID", "SUBJECT_ID")]
  if (anyDuplicated(membership)) samePresence[] <- FALSE
  samePresence[is.na(samePresence)] <- FALSE
  # These tests use binary presence, so their recorded values and original
  # family remain valid when the independently recounted presence is identical.
  for (column in intersect(c("CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE"), names(previous))) {
    recalculated[[column]][samePresence] <- previous[[column]][samePresence]
  }
  for (column in names(recalculated)) previous[[column]] <- recalculated[[column]]
  previous$OCCURRENCE <- rep(occurrenceNumber(studyOccurrenceMode(data)), nrow(previous))
  branch$data_features <- previous
  branch$selectedFeatureData <- reconstructSelectedFeatureData(previous, flat$data_patients, branch$config)
  finish(branch)
}

# Private, operation-local views for consumers that expose only aggregate
# feature frames. Canonical tables remain read-only and never escape the view.
prepareOccurrenceViews <- function(data) {
  context <- list(data = data, fast = FALSE)
  if (!is.list(data) || inherits(data, "CohortContrastSummary") ||
      (is.object(data) && !identical(class(data), "CohortContrastObject"))) return(context)
  version <- data$schemaVersion
  if (!typeof(version) %in% c("integer", "double") || is.object(version) ||
      length(version) != 1L || !is.finite(version) || version != 2) return(context)
  plainList <- function(value) is.list(value) && !is.object(value)
  safeColumn <- function(value) !is.object(value) || all(class(value) %in%
    c("AsIs", "Date", "POSIXct", "POSIXt", "factor", "ordered", "integer64"))
  plainRole <- function(role) plainList(role) && all(vapply(
    c("data_patients", "data_initial", "data_person"),
    function(name) identical(class(role[[name]]), "data.frame") &&
      all(vapply(role[[name]], safeColumn, logical(1))), logical(1)))
  plainFeatures <- function(frame) {
    keys <- c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")
    identical(class(frame), "data.frame") && all(keys %in% names(frame)) &&
      all(vapply(frame[keys], function(value) !is.object(value) && is.null(dim(value)) &&
        typeof(value) %in% c("integer", "double", "character", "logical"), logical(1)))
  }
  context$fast <- plainRole(data$target) && plainList(data$target$config) &&
    plainList(data$comparisons) && length(data$comparisons) > 0L &&
    !anyDuplicated(names(data$comparisons)) &&
    is.character(data$activeComparison) && length(data$activeComparison) == 1L &&
    !is.na(data$activeComparison) && data$activeComparison %in% names(data$comparisons) &&
    all(vapply(data$comparisons, function(branch) {
      plainList(branch) && plainRole(branch$control) && plainList(branch$config) &&
        plainFeatures(branch$data_features) && plainFeatures(branch$occurrenceBaseFeatures) &&
        identical(comparisonConceptKeys(branch$data_features), comparisonConceptKeys(branch$occurrenceBaseFeatures))
    }, logical(1)))
  context
}

occurrenceView <- function(context, mode = "all") {
  mode <- normalizeOccurrenceMode(mode, "mode")
  data <- context$data
  fields <- c("data_features", "selectedFeatureData", "config")
  if (!isTRUE(context$fast)) {
    selected <- setOccurrenceMode(data, mode)
    branches <- lapply(selected$comparisons, function(branch) data.table::copy(branch[fields]))
    view <- list(comparisons = branches, occurrenceMode = mode, activeComparison = selected$activeComparison)
    if (!length(branches)) {
      view$data_features <- data.table::copy(selected$data_features)
      view$config <- data.table::copy(selected$config)
    }
    return(view)
  }
  transient <- data
  transient$occurrenceMode <- mode
  transient$target$config <- data.table::copy(data$target$config)
  transient$target$config$occurrenceMode <- mode
  for (name in names(data$comparisons)) {
    branch <- data$comparisons[[name]]
    branch$config <- data.table::copy(branch$config)
    branch$config$occurrenceMode <- mode
    transient$comparisons[[name]] <- branch
  }
  branches <- lapply(names(transient$comparisons), function(name) {
    branch <- refreshOccurrenceFeatures(transient, name)
    data.table::copy(branch[fields])
  })
  names(branches) <- names(transient$comparisons)
  list(comparisons = branches, occurrenceMode = mode, activeComparison = data$activeComparison)
}

#' Select an Occurrence Analysis Across a Study
#' @param data A patient-level CohortContrast result or aggregate summary.
#' @param mode NA or `"all"` retains all records. A whole number from 1 to 10
#'   selects that occurrence per patient, concept, abstraction level and domain,
#'   separately in target and comparator cohorts. `"first"` remains an alias for 1.
#' @return A copied study with the selected occurrence mode in every comparison.
#' @details
#' Canonical patient evidence is retained so switching back to `"all"` restores
#' the complete retained event lists. Occurrences use sorted unique finite
#' relative times: repeated records at the same time do not create another
#' ordinal. `OCCURRENCE` identifies each derived feature view: NA for all and
#' 1 to 10 for the selected occurrence. Concept IDs stay unchanged.
#'
#' Patients without the selected occurrence contribute zero presence and remain
#' in the cohort denominator. Counts, prevalence, tests and selected concepts are
#' rebuilt for each occurrence. The original tested concept family is retained,
#' including zero-support concepts. Existing test values remain valid only when
#' the complete recounted contingency table is unchanged.
#'
#' In the first view, a recorded presence with no finite timing remains present
#' with unknown timing. Later occurrences require enough distinct finite times;
#' a stored occurrence count alone cannot establish their ordering.
#' This selects within the extracted study window, not first-ever clinical history.
#' Multiple cohort intervals are pooled in current results; their relative times
#' do not establish the earliest absolute date or a separate first per episode.
#' New summaries contain applicable occurrence views; older summaries need
#' re-exporting to provide additional occurrence analyses.
#' @export
#' @examples
#' \dontrun{
#' first <- setOccurrenceMode(study, "first")
#' getDataFeatures(first, comparison = c("self", "matched"))
#' second <- setOccurrenceMode(study, 2)
#' getDataFeatures(study, occurrence = c(NA, 1, 2, 10))
#' all <- setOccurrenceMode(first, "all")
#' }
setOccurrenceMode <- function(data, mode = "all") {
  mode <- normalizeOccurrenceMode(mode, "mode")
  if (inherits(data, "CohortContrastSummary")) return(setSummaryOccurrenceMode(data, mode))
  result <- ensureComparisonStudy(data)
  # Cache the complete all-occurrence statistics before projecting any nth
  # view. Recounting uses full membership; this also upgrades older first-only
  # metadata while their canonical raw evidence remains available.
  result$occurrenceMode <- "all"
  for (name in names(result$comparisons)) {
    if (!is.data.frame(result$comparisons[[name]]$occurrenceBaseFeatures)) {
      branch <- refreshOccurrenceFeatures(result, name)
      result$comparisons[[name]]$occurrenceBaseFeatures <- branch$data_features
    }
  }
  result$occurrenceMode <- mode
  result$target$config$occurrenceMode <- mode
  now <- comparisonTimestamp()
  prepared <- NULL
  for (name in names(result$comparisons)) {
    result$comparisons[[name]]$config$occurrenceMode <- mode
    if (identical(name, result$activeComparison)) {
      refreshed <- refreshOccurrenceFeatures(result, name, returnProjection = TRUE)
      branch <- refreshed$branch
      prepared <- refreshed$projection
    } else {
      branch <- refreshOccurrenceFeatures(result, name)
    }
    branch$revision <- as.integer(branch$revision) + 1L
    branch$updatedAt <- now
    branch$derived <- NULL
    result$comparisons[[name]] <- branch
  }
  result$revision <- as.integer(result$revision) + 1L
  result$derived <- NULL
  result$cache <- NULL
  if (length(result$comparisons)) return(projectActiveComparison(result, prepared = prepared))
  result$data_patients <- occurrencePatients(result$target$data_patients, mode)
  target <- result$target
  target$data_patients <- result$data_patients
  result$data_features <- targetComparisonFeatures(target, featureKeys = result$target$data_patients)
  result$data_features$OCCURRENCE <- rep(occurrenceNumber(mode), nrow(result$data_features))
  result$config <- result$target$config
  result
}
