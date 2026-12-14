# Private stdin-bridge computation. The caller supplies compact, immutable
# feature views and only canonical records in the mapping's source/dest scope.
ivmFrame <- function(rows, schema = NULL) {
  if (is.data.frame(rows)) return(as.data.frame(data.table::copy(rows)))
  if (is.null(rows) || !length(rows)) {
    if (is.null(schema) || !length(schema)) return(data.frame())
    empty <- lapply(schema, function(type) switch(type, integer = integer(), int32 = integer(),
      double = numeric(), numeric = numeric(), int64 = numeric(), logical = logical(), bool = logical(),
      character = character(), string = character(), stop("Unsupported feature column type.", call. = FALSE)))
    return(as.data.frame(empty, stringsAsFactors = FALSE, optional = TRUE))
  }
  if (!is.list(rows) || any(!vapply(rows, is.list, logical(1)))) stop("Expected an array of records.", call. = FALSE)
  columns <- unique(unlist(lapply(rows, names), use.names = FALSE))
  values <- lapply(columns, function(column) {
    cells <- lapply(rows, `[[`, column)
    if (column == "TIME_TO_EVENT") return(I(lapply(cells, function(cell) {
      if (is.null(cell)) return(NULL)
      if (!is.list(cell)) return(as.numeric(cell))
      vapply(cell, function(value) {
        if (is.null(value)) return(NA_real_)
        if (length(value) != 1L || is.list(value)) stop("Timing arrays must contain scalar values or null.", call. = FALSE)
        as.numeric(value)
      }, numeric(1))
    })))
    type <- schema[[column]]
    if (is.null(type)) {
      type <- if (column %in% c("PERSON_ID", "SUBJECT_ID", "COHORT_DEFINITION_ID", "CONCEPT_NAME", "HERITAGE", "TYPE", "NEW_CONCEPT_NAME")) "character" else
        if (column %in% c("CHI2Y", "LOGITTEST")) "logical" else
        if (column %in% c("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "OCCURRENCE")) "integer" else
        if (column %in% c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL", "PREVALENCE", "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO", "CHI2Y_P_VALUE", "LOGITTEST_P_VALUE")) "double" else {
          present <- Filter(Negate(is.null), cells)
          if (any(vapply(present, is.character, logical(1)))) "character" else
            if (any(vapply(present, is.numeric, logical(1)))) "double" else "logical"
        }
    }
    type <- switch(type, numeric = "double", int32 = "integer", int64 = "double", string = "character", bool = "logical", type)
    missing <- switch(type, character = NA_character_, integer = NA_integer_, double = NA_real_, logical = NA, NA)
    converter <- switch(type, character = as.character, integer = as.integer, double = as.numeric, logical = as.logical, NULL)
    if (is.null(converter)) stop("Unsupported feature column type.", call. = FALSE)
    vapply(cells, function(cell) if (is.null(cell)) missing else {
      if (length(cell) != 1L || is.list(cell)) stop("Feature fields must be scalar.", call. = FALSE)
      converter(cell)
    }, missing)
  })
  names(values) <- columns
  as.data.frame(values, stringsAsFactors = FALSE, optional = TRUE)
}

ivmIds <- function(values, label) {
  if (is.null(values)) return(character())
  values <- unlist(values, use.names = FALSE)
  if (!is.character(values) || anyNA(values) || any(!nzchar(values))) stop(label, " must contain exact string identifiers.", call. = FALSE)
  values
}

ivmPatients <- function(rows, role) {
  frame <- ivmFrame(rows)
  columns <- c("PERSON_ID", "COHORT_DEFINITION_ID", "CONCEPT_ID", "CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL", "PREVALENCE", "TIME_TO_EVENT")
  if (!nrow(frame)) {
    frame <- data.frame(PERSON_ID = character(), COHORT_DEFINITION_ID = character(), CONCEPT_ID = numeric(),
      CONCEPT_NAME = character(), HERITAGE = character(), ABSTRACTION_LEVEL = numeric(), PREVALENCE = numeric(), TIME_TO_EVENT = I(list()))
  }
  if (!all(columns %in% names(frame))) stop("Affected canonical records lack required fields.", call. = FALSE)
  # Reject numeric identifiers before any conversion in JSON input.
  if (!is.data.frame(rows) && length(rows) && any(!vapply(rows, function(row) is.character(row$PERSON_ID) && length(row$PERSON_ID) == 1L, logical(1)))) stop("Patient identifiers must be exact strings.", call. = FALSE)
  frame$PERSON_ID <- ivmIds(frame$PERSON_ID, "Patient identifiers")
  frame$COHORT_DEFINITION_ID <- rep(role, nrow(frame))
  frame$CONCEPT_ID <- conceptMappingInteger(frame$CONCEPT_ID, "CONCEPT_ID")
  frame$ABSTRACTION_LEVEL <- conceptMappingInteger(frame$ABSTRACTION_LEVEL, "ABSTRACTION_LEVEL")
  frame
}

ivmInitial <- function(rows, role) {
  frame <- ivmFrame(rows)
  if (!"SUBJECT_ID" %in% names(frame) || !nrow(frame)) stop("Full cohort membership is required.", call. = FALSE)
  if (!is.data.frame(rows) && any(!vapply(rows, function(row) is.character(row$SUBJECT_ID) && length(row$SUBJECT_ID) == 1L, logical(1)))) stop("Membership identifiers must be exact strings.", call. = FALSE)
  frame$SUBJECT_ID <- ivmIds(frame$SUBJECT_ID, "Membership identifiers")
  frame$COHORT_DEFINITION_ID <- rep(role, nrow(frame))
  frame
}

ivmCountsStatistics <- function(frame, totals, config, family) {
  result <- frame
  for (column in c("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT")) {
    if (!column %in% names(result) || any(!is.finite(result[[column]]) | result[[column]] < 0 | result[[column]] != floor(result[[column]]))) stop("Complete finite patient counts are required for incremental mapping.", call. = FALSE)
  }
  if (any(result$TARGET_SUBJECT_COUNT > totals[["target"]]) || any(result$CONTROL_SUBJECT_COUNT > totals[["control"]])) stop("Feature counts exceed cohort membership.", call. = FALSE)
  result$TARGET_SUBJECT_PREVALENCE <- result$TARGET_SUBJECT_COUNT / totals[["target"]]
  result$CONTROL_SUBJECT_PREVALENCE <- result$CONTROL_SUBJECT_COUNT / totals[["control"]]
  result$PREVALENCE_DIFFERENCE_RATIO <- ifelse(result$TARGET_SUBJECT_COUNT == 0, 0,
    ifelse(result$CONTROL_SUBJECT_COUNT == 0, 100, result$TARGET_SUBJECT_PREVALENCE / result$CONTROL_SUBJECT_PREVALENCE))
  result$CHI2Y_P_VALUE <- rep(NA_real_, nrow(result))
  result$LOGITTEST_P_VALUE <- rep(NA_real_, nrow(result))
  for (index in seq_len(nrow(result))) {
    present <- c(result$TARGET_SUBJECT_COUNT[[index]], result$CONTROL_SUBJECT_COUNT[[index]])
    if (isTRUE(config$runChi2YTests)) {
      value <- suppressWarnings(stats::prop.test(present, totals, correct = TRUE)$p.value)
      result$CHI2Y_P_VALUE[[index]] <- if (is.finite(value)) value else NA_real_
    }
    if (isTRUE(config$runLogitTests)) {
      cells <- c(present, totals - present)
      if (all(cells > 0)) {
        beta <- log(cells[1]) + log(cells[4]) - log(cells[2]) - log(cells[3])
        result$LOGITTEST_P_VALUE[[index]] <- 2 * stats::pnorm(-abs(beta / sqrt(sum(1 / cells))))
      }
    }
  }
  denominator <- as.numeric(family[as.character(result$ABSTRACTION_LEVEL)])
  denominator[is.na(denominator)] <- 1
  for (test in c("CHI2Y", "LOGITTEST")) {
    p <- result[[paste0(test, "_P_VALUE")]]
    result[[test]] <- is.finite(p) & p < 0.05 / denominator
  }
  result
}

ivmCarryPresenceTests <- function(recalculated, base, duplicatedMembership) {
  same <- base$TARGET_SUBJECT_COUNT == recalculated$TARGET_SUBJECT_COUNT & base$CONTROL_SUBJECT_COUNT == recalculated$CONTROL_SUBJECT_COUNT
  for (column in c("TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE")) {
    same <- same & is.finite(base[[column]]) & abs(base[[column]] - recalculated[[column]]) <= sqrt(.Machine$double.eps)
  }
  same[is.na(same)] <- FALSE
  if (duplicatedMembership) same[] <- FALSE
  for (column in intersect(c("CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE"), names(base))) recalculated[[column]][same] <- base[[column]][same]
  recalculated
}

# The shared full-table evaluator assumes at least one feature. An affected
# scope may legitimately be absent from a target subset and its comparator.
ivmMappedStatistics <- function(patients, initial, levels, config, featureKeys = NULL) {
  if (any(patients$ABSTRACTION_LEVEL %in% levels) || (is.data.frame(featureKeys) && nrow(featureKeys))) {
    return(as.data.frame(mappedConceptStatistics(patients, initial, levels, config, featureKeys)))
  }
  data.frame(CONCEPT_ID = numeric(), CONCEPT_NAME = character(), ABSTRACTION_LEVEL = numeric(), HERITAGE = character(),
    TARGET_SUBJECT_COUNT = integer(), CONTROL_SUBJECT_COUNT = integer(), TIME_TO_EVENT = I(list()),
    TARGET_SUBJECT_PREVALENCE = numeric(), CONTROL_SUBJECT_PREVALENCE = numeric(), PREVALENCE_DIFFERENCE_RATIO = numeric(),
    CHI2Y_P_VALUE = numeric(), LOGITTEST_P_VALUE = numeric(), OCCURRENCE = integer(), CHI2Y = logical(), LOGITTEST = logical())
}

ivmCompact <- function(frame) frame[setdiff(names(frame), "TIME_TO_EVENT")]

ivmWire <- function(value) {
  if (is.data.frame(value)) return(lapply(seq_len(nrow(value)), function(index) {
    result <- lapply(names(value), function(column) {
      item <- if (is.list(value[[column]])) value[[column]][[index]] else value[[column]][[index]]
      if (column == "TIME_TO_EVENT" && !is.null(item)) return(as.list(unname(item)))
      ivmWire(item)
    })
    names(result) <- names(value)
    result
  }))
  if (is.list(value)) return(lapply(value, ivmWire))
  value
}

incrementalViewerMapping <- function(request) {
  fail <- function(message) stop(message, call. = FALSE)
  if (!is.list(request) || !identical(as.integer(request$schema_version), 1L)) fail("Unsupported incremental mapping schema.")
  mode <- normalizeOccurrenceMode(request$occurrence)
  modes <- comparisonOccurrenceModes()
  branches <- request$comparisons
  if (!is.list(branches) || !length(branches) || is.null(names(branches)) || anyDuplicated(names(branches))) fail("Named comparisons are required.")
  for (name in names(branches)) validateComparisonName(name)
  active <- request$active_comparison
  if (!is.character(active) || length(active) != 1L || !active %in% names(branches)) fail("Unknown active comparison.")
  rows <- request$mapping_rows
  if (!is.data.frame(rows)) {
    required <- c("CONCEPT_ID", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL")
    allowed <- c(required, "TYPE", "CONCEPT_NAME", "NEW_HERITAGE", "NEW_ABSTRACTION_LEVEL")
    if (!is.list(rows) || !length(rows) || any(!vapply(rows, function(row) {
      is.list(row) && all(required %in% names(row)) && !anyDuplicated(names(row)) && all(names(row) %in% allowed)
    }, logical(1)))) fail("Choose concept-only mappings with explicit source scopes.")
    for (row in rows) for (column in c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) {
      value <- row[[column]]
      if (!is.character(value) || length(value) != 1L || is.na(value) ||
          !grepl("^-?(0|[1-9][0-9]*)$", value) || abs(as.numeric(value)) > 2^53 - 1) {
        fail(paste0(column, " must be an exact integer string within R's concept-ID range."))
      }
    }
  }
  mapping <- validateConceptMappingTable(ivmFrame(rows))
  if (!nrow(mapping) || !"HERITAGE" %in% names(mapping) || anyNA(mapping$HERITAGE)) fail("Incremental mappings require explicit source heritage scopes.")
  if ("NEW_HERITAGE" %in% names(mapping) && any(mapping$NEW_HERITAGE != mapping$HERITAGE)) fail("Viewer mappings cannot combine domains.")
  if ("NEW_ABSTRACTION_LEVEL" %in% names(mapping) && any(as.numeric(mapping$NEW_ABSTRACTION_LEVEL) != mapping$ABSTRACTION_LEVEL)) fail("Viewer mappings cannot combine abstraction levels.")
  groups <- split(mapping, mapping$NEW_CONCEPT_ID)
  if (any(vapply(groups, function(group) nrow(unique(group[c("HERITAGE", "ABSTRACTION_LEVEL", "NEW_CONCEPT_NAME")])) != 1L, logical(1)))) {
    fail("Each destination group must use one domain, abstraction level and name.")
  }
  mapping$TYPE <- rep("viewer", nrow(mapping))
  targetInitial <- ivmInitial(request$target_initial, "target")
  target <- ivmPatients(request$affected$target, "target")
  controls <- lapply(names(branches), function(name) ivmPatients(request$affected$controls[[name]], paste0("comparison:", name)))
  names(controls) <- names(branches)
  combined <- as.data.frame(dplyr::bind_rows(c(list(target), controls)))
  if (any(!target$PERSON_ID %in% targetInitial$SUBJECT_ID)) fail("Affected target records are outside cohort membership.")
  if (any(!comparisonKey(mapping) %in% comparisonKey(combined))) fail("Every mapping source must exist at its exact canonical scope.")
  catalog <- ivmFrame(request$concept_catalog)
  if (!all(c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE") %in% names(catalog))) fail("The complete canonical concept catalog is required.")
  catalog$CONCEPT_ID <- conceptMappingInteger(catalog$CONCEPT_ID, "catalog CONCEPT_ID")
  catalog$ABSTRACTION_LEVEL <- conceptMappingInteger(catalog$ABSTRACTION_LEVEL, "catalog ABSTRACTION_LEVEL")
  destination <- mapping
  destination$CONCEPT_ID <- destination$NEW_CONCEPT_ID
  requestedKeys <- unique(c(comparisonKey(mapping), comparisonKey(destination)))
  expectedKeys <- intersect(comparisonKey(catalog), requestedKeys)
  if (!setequal(unique(comparisonKey(combined)), expectedKeys)) fail("Affected canonical records must include every source and existing destination scope, and no unrelated scopes.")
  missingCatalog <- catalog[!comparisonKey(catalog) %in% comparisonKey(combined), , drop = FALSE]
  # Concept-only sentinel rows preserve the existing mapper's global name and
  # history validation. They never enter any output or patient calculation.
  if (nrow(missingCatalog)) {
    sentinel <- missingCatalog
    sentinel$PERSON_ID <- rep("concept-catalog", nrow(sentinel))
    sentinel$COHORT_DEFINITION_ID <- rep("catalog", nrow(sentinel))
    sentinel$PREVALENCE <- rep(0, nrow(sentinel))
    sentinel$TIME_TO_EVENT <- I(rep(list(numeric()), nrow(sentinel)))
    combined <- as.data.frame(dplyr::bind_rows(combined, sentinel))
  }
  history <- ivmFrame(request$mapping_history)
  if (!nrow(history)) history <- emptyComplementaryMappingTable()
  transformed <- remapConceptPatients(combined, mapping, history)
  actual <- transformed$patients[transformed$patients$COHORT_DEFINITION_ID != "catalog", , drop = FALSE]
  log <- ivmFrame(request$concept_log)
  if (nrow(log) && any(comparisonKey(transformed$patients) %in% comparisonKey(log))) fail("Mapping would recreate a removed concept.")
  removed <- comparisonConceptKeys(combined[combined$COHORT_DEFINITION_ID != "catalog", , drop = FALSE])
  replacedKeys <- comparisonKey(removed)
  mappedTarget <- actual[actual$COHORT_DEFINITION_ID == "target", , drop = FALSE]
  mappedControls <- lapply(names(branches), function(name) {
    frame <- actual[actual$COHORT_DEFINITION_ID == paste0("comparison:", name), , drop = FALSE]
    frame$COHORT_DEFINITION_ID <- rep("control", nrow(frame))
    rownames(frame) <- NULL
    frame
  })
  names(mappedControls) <- names(branches)
  rownames(mappedTarget) <- NULL
  levels <- unique(transformed$mapping$ABSTRACTION_LEVEL)
  changedKeys <- comparisonConceptKeys(actual)
  response <- list()
  maximum <- 1L
  for (name in names(branches)) {
    branch <- branches[[name]]
    initialControl <- ivmInitial(branch$control_initial, "control")
    if (any(!mappedControls[[name]]$PERSON_ID %in% initialControl$SUBJECT_ID)) fail("Affected control records are outside cohort membership.")
    targetIds <- if (is.null(branch$target_ids)) NULL else unique(ivmIds(branch$target_ids, "target_ids"))
    if (!is.null(targetIds) && (!length(targetIds) || any(!targetIds %in% targetInitial$SUBJECT_ID))) fail("Invalid comparison target subset.")
    initialTarget <- targetInitial[if (is.null(targetIds)) rep(TRUE, nrow(targetInitial)) else targetInitial$SUBJECT_ID %in% targetIds, , drop = FALSE]
    initial <- as.data.frame(dplyr::bind_rows(initialTarget, initialControl))
    totals <- c(target = dplyr::n_distinct(initialTarget$SUBJECT_ID), control = dplyr::n_distinct(initialControl$SUBJECT_ID))
    duplicatedMembership <- anyDuplicated(initial[c("COHORT_DEFINITION_ID", "SUBJECT_ID")]) > 0L
    patientsTarget <- mappedTarget[if (is.null(targetIds)) rep(TRUE, nrow(mappedTarget)) else mappedTarget$PERSON_ID %in% targetIds, , drop = FALSE]
    patients <- as.data.frame(dplyr::bind_rows(patientsTarget, mappedControls[[name]]))
    if (nrow(patients)) maximum <- max(maximum, min(10L, max(vapply(patients$TIME_TO_EVENT, function(value) length(occurrenceTimes(list(value))), integer(1)))))
    old <- branch$features
    if (!is.list(old) || !all(modes %in% names(old))) fail("Every compact All/1..10 feature view is required.")
    old <- lapply(modes, function(view) {
      table <- ivmFrame(branch$features[[view]], branch$feature_schema[[view]])
      if (!all(c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE", "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT") %in% names(table))) fail("Compact feature views lack required columns.")
      table$CONCEPT_ID <- conceptMappingInteger(table$CONCEPT_ID, "feature CONCEPT_ID")
      table$ABSTRACTION_LEVEL <- conceptMappingInteger(table$ABSTRACTION_LEVEL, "feature ABSTRACTION_LEVEL")
      if (anyDuplicated(comparisonKey(table))) fail("Compact feature keys must be unique.")
      ivmCompact(table)
    })
    names(old) <- modes
    config <- branch$config
    if (!is.list(config)) fail("Comparison settings are required.")
    oldFamilyKeys <- ivmFrame(branch$tested_concepts)
    if (!nrow(oldFamilyKeys) && !length(names(oldFamilyKeys))) oldFamilyKeys <- comparisonConceptKeys(NULL)
    if (!all(c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") %in% names(oldFamilyKeys))) fail("The previous testing family is required.")
    # The native preselection/All transition recounts presence while preserving
    # recorded tests only when its complete contingency table is unchanged.
    normalizedAll <- ivmCountsStatistics(old$all, totals, config, table(oldFamilyKeys$ABSTRACTION_LEVEL))
    normalizedAll <- ivmCarryPresenceTests(normalizedAll, old$all, duplicatedMembership)
    unchanged <- normalizedAll[!comparisonKey(normalizedAll) %in% replacedKeys, , drop = FALSE]
    affected <- unchanged[unchanged$ABSTRACTION_LEVEL %in% levels, , drop = FALSE]
    affected <- affected[intersect(c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE",
      "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE",
      "PREVALENCE_DIFFERENCE_RATIO", "CHI2Y_P_VALUE", "LOGITTEST_P_VALUE", "OCCURRENCE", "CHI2Y", "LOGITTEST"), names(affected))]
    changedAll <- ivmMappedStatistics(patients, initial, levels, config)
    affected <- as.data.frame(dplyr::bind_rows(affected, ivmCompact(changedAll)))
    affected <- as.data.frame(dplyr::arrange(affected, .data$CONCEPT_ID, .data$CONCEPT_NAME,
      .data$ABSTRACTION_LEVEL, .data$HERITAGE, .locale = "C"))
    affected <- ivmCountsStatistics(affected, totals, config, table(affected$ABSTRACTION_LEVEL))
    base <- as.data.frame(dplyr::bind_rows(unchanged[!unchanged$ABSTRACTION_LEVEL %in% levels, , drop = FALSE], affected))
    base$OCCURRENCE <- rep(NA_integer_, nrow(base))
    familyKeys <- comparisonConceptKeys(base)
    family <- table(familyKeys$ABSTRACTION_LEVEL)
    catalogNames <- ivmFrame(branch$selection_catalog_all)
    if (!nrow(catalogNames) && !length(names(catalogNames))) catalogNames <- comparisonConceptKeys(NULL)
    if (!all(c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE") %in% names(catalogNames))) fail("All target selection-name scopes are required.")
    catalogNames <- catalogNames[!comparisonKey(catalogNames) %in% replacedKeys, , drop = FALSE]
    validNames <- patientsTarget[!is.na(patientsTarget$PREVALENCE) & !is.na(patientsTarget$CONCEPT_NAME), , drop = FALSE]
    catalogNames <- unique(as.data.frame(dplyr::bind_rows(catalogNames, comparisonConceptKeys(validNames))))
    tables <- timings <- selections <- schemas <- list()
    for (view in modes) {
      ordinal <- occurrenceNumber(view)
      projected <- occurrencePatients(patients, view)
      changed <- ivmMappedStatistics(projected, initial, levels, config,
        featureKeys = comparisonConceptKeys(changedAll))
      template <- base
      if (view == "all") {
        counted <- base
      } else {
        previous <- old[[view]]
        keep <- !comparisonKey(base) %in% comparisonKey(changedAll)
        indexes <- match(comparisonKey(base)[keep], comparisonKey(previous))
        if (anyNA(indexes)) fail("A compact occurrence view is incomplete.")
        template$TARGET_SUBJECT_COUNT[keep] <- previous$TARGET_SUBJECT_COUNT[indexes]
        template$CONTROL_SUBJECT_COUNT[keep] <- previous$CONTROL_SUBJECT_COUNT[indexes]
        changedIndex <- match(comparisonKey(base), comparisonKey(changed))
        selected <- !is.na(changedIndex)
        template$TARGET_SUBJECT_COUNT[selected] <- changed$TARGET_SUBJECT_COUNT[changedIndex[selected]]
        template$CONTROL_SUBJECT_COUNT[selected] <- changed$CONTROL_SUBJECT_COUNT[changedIndex[selected]]
        counted <- ivmCountsStatistics(template, totals, config, family)
      }
      counted <- ivmCountsStatistics(counted, totals, config, family)
      counted <- ivmCarryPresenceTests(counted, base, duplicatedMembership)
      counted$OCCURRENCE <- rep(ordinal, nrow(counted))
      selectedNames <- if (view == "all") catalogNames else comparisonConceptKeys(counted[counted$TARGET_SUBJECT_COUNT > 0, , drop = FALSE])
      fakePatients <- selectedNames
      fakePatients$PERSON_ID <- rep("selection-name", nrow(fakePatients))
      fakePatients$COHORT_DEFINITION_ID <- rep("target", nrow(fakePatients))
      fakePatients$PREVALENCE <- rep(1, nrow(fakePatients))
      viewConfig <- config
      viewConfig$occurrenceMode <- view
      selection <- reconstructSelectedFeatureData(counted, fakePatients, viewConfig)
      tables[[view]] <- counted
      timings[[view]] <- changed[c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE", "TIME_TO_EVENT")]
      selections[[view]] <- list(selected_features = ivmCompact(selection$selectedFeatures),
        selected_feature_ids = as.list(unname(selection$selectedFeatureIds)), selected_feature_names = as.list(unname(as.character(selection$selectedFeatureNames))))
      schemas[[view]] <- lapply(counted, typeof)
    }
    config$occurrenceMode <- mode
    increment <- if (mode == "all") 2L else 4L
    response[[name]] <- list(config = config, target_ids = if (is.null(targetIds)) NULL else as.list(targetIds),
      revision = as.integer(branch$revision) + increment, target_revision = as.integer(request$target_revision) + 1L,
      tested_concepts = familyKeys, features = tables, timing_replacements = timings, selections = selections, feature_schema = schemas)
  }
  existing <- unlist(request$available_occurrences, use.names = FALSE)
  if (length(existing)) maximum <- max(maximum, max(vapply(existing, function(value) if (value == "all") 1L else occurrenceNumber(value), integer(1))))
  list(success = TRUE, schema_version = 1L, canonical_affected = list(target = mappedTarget, controls = mappedControls),
    removed_keys = removed, canonical_scope_order = as.list(unique(mapping$HERITAGE)),
    mapping_history = transformed$history, concept_log = log, comparisons = response,
    revision = as.integer(request$revision) + if (mode == "all") 2L else 4L,
    target_revision = as.integer(request$target_revision) + 1L, active_comparison = active, occurrence = mode,
    available_occurrences = as.list(c("all", "first", if (maximum >= 2L) as.character(seq.int(2L, maximum)))))
}
