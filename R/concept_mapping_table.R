# Validate the public mapping format without requiring database or patient data.
validateConceptMappingTable <- function(mappingTable) {
  required <- c("CONCEPT_ID", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME")
  if (!is.data.frame(mappingTable)) {
    stop("`mappingTable` must be a data frame.", call. = FALSE)
  }
  mapping <- as.data.frame(mappingTable, stringsAsFactors = FALSE)
  names(mapping) <- toupper(names(mapping))
  if (anyDuplicated(names(mapping))) {
    stop("`mappingTable` has duplicate column names after ignoring case.", call. = FALSE)
  }
  missing <- setdiff(required, names(mapping))
  if (length(missing)) {
    stop("`mappingTable` is missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (!"ABSTRACTION_LEVEL" %in% names(mapping)) mapping$ABSTRACTION_LEVEL <- rep(-1, nrow(mapping))
  if (!"TYPE" %in% names(mapping)) mapping$TYPE <- rep("custom", nrow(mapping))

  for (column in c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) {
    mapping[[column]] <- conceptMappingInteger(mapping[[column]], column)
  }
  mapping$NEW_CONCEPT_NAME <- trimws(as.character(mapping$NEW_CONCEPT_NAME))
  if (any(is.na(mapping$NEW_CONCEPT_NAME) | !nzchar(mapping$NEW_CONCEPT_NAME))) {
    stop("`NEW_CONCEPT_NAME` must contain a non-empty name for every mapping.", call. = FALSE)
  }
  mapping$TYPE <- as.character(mapping$TYPE)
  mapping$TYPE[is.na(mapping$TYPE) | !nzchar(trimws(mapping$TYPE))] <- "custom"
  scoped <- "HERITAGE" %in% names(mapping)
  if (scoped) {
    mapping$HERITAGE <- trimws(as.character(mapping$HERITAGE))
    if (any(!is.na(mapping$HERITAGE) & (!nzchar(mapping$HERITAGE) | grepl("[\r\n]", mapping$HERITAGE)))) {
      stop("HERITAGE must contain non-empty domain names; NA denotes a legacy unscoped mapping.", call. = FALSE)
    }
    validateMappingScopeOverlap(mapping)
  }

  source_key <- conceptMappingKey(mapping$CONCEPT_ID, mapping$ABSTRACTION_LEVEL, if (scoped) mapping$HERITAGE)
  destination_key <- conceptMappingKey(mapping$NEW_CONCEPT_ID, mapping$ABSTRACTION_LEVEL, if (scoped) mapping$HERITAGE)
  for (indices in split(seq_len(nrow(mapping)), source_key)) {
    choices <- unique(mapping[indices, c("NEW_CONCEPT_ID", "NEW_CONCEPT_NAME"), drop = FALSE])
    if (nrow(choices) > 1L) {
      stop("A source concept has conflicting targets or names within one abstraction level: ",
           sprintf("%.0f", mapping$CONCEPT_ID[indices[1]]), call. = FALSE)
    }
  }
  for (indices in split(seq_len(nrow(mapping)), destination_key)) {
    if (length(unique(mapping$NEW_CONCEPT_NAME[indices])) > 1L) {
      stop("A target concept has conflicting names within one abstraction level: ",
           sprintf("%.0f", mapping$NEW_CONCEPT_ID[indices[1]]), call. = FALSE)
    }
  }
  mapping <- mapping[!duplicated(source_key), , drop = FALSE]
  rownames(mapping) <- NULL
  mapping
}

conceptMappingInteger <- function(values, column) {
  numbers <- suppressWarnings(as.numeric(as.character(values)))
  if ((length(values) && is.logical(values)) ||
      any(!is.finite(numbers) | numbers != trunc(numbers) | abs(numbers) > 2^53 - 1)) {
    stop("`", column, "` must contain non-missing whole numbers within the exact double range.",
         call. = FALSE)
  }
  numbers
}

# Fixed decimal keys keep large, valid integer IDs distinct.
conceptMappingKey <- function(id, level, heritage = NULL) {
  key <- paste(sprintf("%.0f", as.numeric(as.character(level))),
        sprintf("%.0f", as.numeric(as.character(id))), sep = ":")
  if (is.null(heritage)) return(key)
  heritage <- as.character(heritage)
  paste(key, ifelse(is.na(heritage), "unscoped", paste0("heritage:", heritage)), sep = "\r")
}

validateMappingScopeOverlap <- function(mapping) {
  wildcard <- is.na(mapping$HERITAGE)
  source <- conceptMappingKey(mapping$CONCEPT_ID, mapping$ABSTRACTION_LEVEL)
  destination <- conceptMappingKey(mapping$NEW_CONCEPT_ID, mapping$ABSTRACTION_LEVEL)
  if (any(source[wildcard] %in% source[!wildcard]) ||
      any(destination[wildcard] %in% source[!wildcard]) ||
      any(destination[!wildcard] %in% source[wildcard])) {
    stop("Scoped and unscoped mapping sources or chains overlap. Supply heritage-scoped mappings, or recompute from the pre-mapping study.", call. = FALSE)
  }
  invisible(NULL)
}

# Resolve one-to-one source mappings against the levels actually present.
normaliseConceptMapping <- function(mappingTable, available) {
  mapping <- validateConceptMappingTable(mappingTable)
  scoped <- "HERITAGE" %in% names(mapping)
  if (!nrow(mapping)) {
    result <- emptyComplementaryMappingTable()
    if (scoped) result$HERITAGE <- character()
    return(result)
  }
  source_key <- conceptMappingKey(mapping$CONCEPT_ID, mapping$ABSTRACTION_LEVEL, if (scoped) mapping$HERITAGE)
  destination_key <- conceptMappingKey(mapping$NEW_CONCEPT_ID, mapping$ABSTRACTION_LEVEL, if (scoped) mapping$HERITAGE)

  available <- as.data.frame(available, stringsAsFactors = FALSE)
  if (!all(c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL") %in% names(available))) {
    stop("Available concepts must include IDs, names and abstraction levels.", call. = FALSE)
  }
  available$CONCEPT_ID <- conceptMappingInteger(available$CONCEPT_ID, "available CONCEPT_ID")
  available$ABSTRACTION_LEVEL <- conceptMappingInteger(available$ABSTRACTION_LEVEL,
                                               "available ABSTRACTION_LEVEL")
  available$CONCEPT_NAME <- as.character(available$CONCEPT_NAME)
  if (scoped && !"HERITAGE" %in% names(available)) stop("Available concepts must include HERITAGE for scoped mappings.", call. = FALSE)
  available <- available[order(is.na(available$CONCEPT_NAME)), , drop = FALSE]
  available_key <- conceptMappingKey(available$CONCEPT_ID, available$ABSTRACTION_LEVEL, if (scoped) available$HERITAGE)
  for (indices in split(seq_len(nrow(available)), available_key)) {
    labels <- unique(stats::na.omit(available$CONCEPT_NAME[indices]))
    if (length(labels) > 1L) {
      stop("An available concept has more than one current name within an abstraction level.",
           call. = FALSE)
    }
  }
  matched <- match(source_key, available_key)
  if (scoped && anyNA(mapping$HERITAGE)) {
    wildcard <- is.na(mapping$HERITAGE)
    matched[wildcard] <- match(conceptMappingKey(mapping$CONCEPT_ID[wildcard], mapping$ABSTRACTION_LEVEL[wildcard]),
      conceptMappingKey(available$CONCEPT_ID, available$ABSTRACTION_LEVEL))
  }
  applied <- !is.na(matched)
  if (!any(applied)) {
    stop("None of the mapping source concepts is present at its specified abstraction level.",
         call. = FALSE)
  }

  terminal <- integer(nrow(mapping))
  reached <- logical(nrow(mapping))
  next_row <- match(destination_key, source_key)
  for (start in seq_len(nrow(mapping))) {
    visited <- integer()
    current <- start
    repeat {
      if (current %in% visited) {
        stop("The mapping contains a cycle at concept ",
             sprintf("%.0f", mapping$CONCEPT_ID[current]), ".", call. = FALSE)
      }
      visited <- c(visited, current)
      next_step <- next_row[current]
      if (is.na(next_step) || next_step == current) break
      current <- next_step
    }
    terminal[start] <- current
    if (applied[start]) reached[visited] <- TRUE
  }
  unused <- !applied & !reached
  if (any(unused)) {
    warning("Ignoring mapping source concepts absent from the current data: ",
            paste(source_key[unused], collapse = ", "), ".", call. = FALSE)
  }

  result <- mapping[applied, , drop = FALSE]
  result$CONCEPT_NAME <- available$CONCEPT_NAME[matched[applied]]
  result$NEW_CONCEPT_ID <- mapping$NEW_CONCEPT_ID[terminal[applied]]
  result$NEW_CONCEPT_NAME <- mapping$NEW_CONCEPT_NAME[terminal[applied]]
  result <- result[, c("CONCEPT_ID", "CONCEPT_NAME", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME",
                       "ABSTRACTION_LEVEL", "TYPE", if (scoped) "HERITAGE"), drop = FALSE]
  rownames(result) <- NULL
  result
}

# Shared record transformation: no statistics, selection, or cohort-label changes.
remapConceptPatients <- function(patients, mappingTable, mappingHistory = NULL) {
  if ("HERITAGE" %in% toupper(names(mappingTable))) {
    return(remapScopedConceptPatients(patients, mappingTable, mappingHistory))
  }
  patients <- as.data.frame(data.table::copy(patients))
  available <- unique(patients[c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")])
  mapping <- normaliseConceptMapping(mappingTable, available)
  if (!nrow(mapping)) {
    return(list(patients = patients, mapping = mapping, history = data.table::copy(mappingHistory)))
  }
  available$CONCEPT_ID <- as.numeric(as.character(available$CONCEPT_ID))
  available$ABSTRACTION_LEVEL <- as.numeric(as.character(available$ABSTRACTION_LEVEL))
  if (anyNA(patients$PERSON_ID)) {
    stop("Patient identifiers must not be missing.", call. = FALSE)
  }
  if (!is.list(patients$TIME_TO_EVENT)) {
    stop("TIME_TO_EVENT must be a list column. Use loadCohortContrastStudy() for saved results.", call. = FALSE)
  }
  if (!is.numeric(patients$PREVALENCE) || any(!is.finite(patients$PREVALENCE)) || any(patients$PREVALENCE < 0)) {
    stop("PREVALENCE must contain non-negative recorded occurrence counts.", call. = FALSE)
  }
  patients$ABSTRACTION_LEVEL <- as.numeric(as.character(patients$ABSTRACTION_LEVEL))
  patients$CONCEPT_ID <- as.numeric(as.character(patients$CONCEPT_ID))
  if (anyNA(patients$CONCEPT_ID)) stop("Patient concept IDs must be numeric.", call. = FALSE)

  # Include the destination's own records so naming and patient counts agree.
  destinations <- unique(mapping[c("NEW_CONCEPT_ID", "NEW_CONCEPT_NAME", "ABSTRACTION_LEVEL")])
  destination_rows <- merge(available, destinations,
                            by.x = c("CONCEPT_ID", "ABSTRACTION_LEVEL"),
                            by.y = c("NEW_CONCEPT_ID", "ABSTRACTION_LEVEL"))
  destination_rows$NEW_CONCEPT_ID <- destination_rows$CONCEPT_ID
  destination_rows$TYPE <- rep("custom", nrow(destination_rows))
  destination_rows <- destination_rows[!conceptMappingKey(destination_rows$CONCEPT_ID, destination_rows$ABSTRACTION_LEVEL) %in%
                                         conceptMappingKey(mapping$CONCEPT_ID, mapping$ABSTRACTION_LEVEL), names(mapping), drop = FALSE]
  applied <- unique(rbind(mapping, destination_rows))
  keys <- c("CONCEPT_ID", "ABSTRACTION_LEVEL")
  rows <- dplyr::inner_join(patients, applied[c(keys, "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME")], by = keys)

  # Keep an existing destination domain, otherwise use the most common source domain.
  domains <- rows %>%
    dplyr::group_by(.data$NEW_CONCEPT_ID, .data$ABSTRACTION_LEVEL, .data$HERITAGE) %>%
    dplyr::summarise(existing = any(.data$CONCEPT_ID == .data$NEW_CONCEPT_ID),
                     support = sum(.data$PREVALENCE), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(.data$existing), dplyr::desc(.data$support), .data$HERITAGE) %>%
    dplyr::group_by(.data$NEW_CONCEPT_ID, .data$ABSTRACTION_LEVEL) %>%
    dplyr::slice_head(n = 1) %>% dplyr::ungroup() %>%
    dplyr::select("NEW_CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
  rows <- rows %>% dplyr::select(-"HERITAGE") %>%
    dplyr::left_join(domains, by = c("NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) %>%
    dplyr::mutate(CONCEPT_ID = .data$NEW_CONCEPT_ID, CONCEPT_NAME = .data$NEW_CONCEPT_NAME) %>%
    dplyr::group_by(.data$COHORT_DEFINITION_ID, .data$PERSON_ID, .data$CONCEPT_ID,
                    .data$CONCEPT_NAME, .data$HERITAGE, .data$ABSTRACTION_LEVEL) %>%
    dplyr::summarise(PREVALENCE = sum(.data$PREVALENCE),
                     TIME_TO_EVENT = list(sort(unlist(.data$TIME_TO_EVENT), na.last = TRUE)),
                     .groups = "drop")
  unchanged <- dplyr::anti_join(patients, applied[keys], by = keys)
  patients <- as.data.frame(dplyr::bind_rows(unchanged, rows))
  # Existing OMOP concepts can already share a label. Reject only collisions
  # introduced or enlarged by this mapping, not unrelated existing ambiguity.
  previous_names <- available %>%
    dplyr::group_by(.data$CONCEPT_NAME, .data$ABSTRACTION_LEVEL) %>%
    dplyr::summarise(previous_ids = dplyr::n_distinct(.data$CONCEPT_ID), .groups = "drop")
  conflicting_names <- patients %>%
    dplyr::group_by(.data$CONCEPT_NAME, .data$ABSTRACTION_LEVEL) %>%
    dplyr::summarise(ids = dplyr::n_distinct(.data$CONCEPT_ID), .groups = "drop") %>%
    dplyr::left_join(previous_names, by = c("CONCEPT_NAME", "ABSTRACTION_LEVEL")) %>%
    dplyr::filter(.data$ids > 1, .data$ids > dplyr::coalesce(.data$previous_ids, 0L))
  if (nrow(conflicting_names)) {
    stop("A mapped name belongs to more than one concept ID. Use distinct names or include those concepts in the merge: ",
         paste(conflicting_names$CONCEPT_NAME, collapse = ", "), call. = FALSE)
  }
  # Carry earlier sources through the new mapping, updating IDs as well as names.
  if ("HERITAGE" %in% names(mappingHistory)) {
    return(list(patients = patients, mapping = mapping,
      history = updateScopedMappingHistory(mappingHistory, applied, patients)))
  }
  history <- as.data.frame(data.table::copy(mappingHistory))
  if (!nrow(history)) history <- emptyComplementaryMappingTable()
  for (column in c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) {
    if (!column %in% names(history)) stop("Mapping history is missing ", column, ".", call. = FALSE)
    history[[column]] <- suppressWarnings(as.numeric(as.character(history[[column]])))
    if (any(!is.finite(history[[column]]) | history[[column]] != trunc(history[[column]]) |
            abs(history[[column]]) > 2^53 - 1)) {
      stop("Mapping history has an invalid ", column, ".", call. = FALSE)
    }
  }
  for (column in c("CONCEPT_NAME", "NEW_CONCEPT_NAME", "TYPE")) {
    if (!column %in% names(history)) stop("Mapping history is missing ", column, ".", call. = FALSE)
    history[[column]] <- as.character(history[[column]])
  }
  history_keys <- conceptMappingKey(history$NEW_CONCEPT_ID, history$ABSTRACTION_LEVEL)
  index <- match(history_keys, conceptMappingKey(applied$CONCEPT_ID, applied$ABSTRACTION_LEVEL))
  matched <- !is.na(index)
  history$NEW_CONCEPT_ID[matched] <- applied$NEW_CONCEPT_ID[index[matched]]
  history$NEW_CONCEPT_NAME[matched] <- applied$NEW_CONCEPT_NAME[index[matched]]
  # Avoid a redundant self edge unless the name actually changed.
  new_history <- applied[applied$CONCEPT_ID != applied$NEW_CONCEPT_ID |
                           applied$CONCEPT_NAME != applied$NEW_CONCEPT_NAME, , drop = FALSE]
  history <- as.data.frame(unique(dplyr::bind_rows(history, new_history)))
  list(patients = patients, mapping = mapping, history = history)
}

# Scoped maps reuse the legacy transformation inside each domain. This keeps
# occurrence concatenation and validation identical without choosing a winner
# between independent domains that happen to use the same clinical identifier.
remapScopedConceptPatients <- function(patients, mappingTable, mappingHistory = NULL) {
  patients <- as.data.frame(data.table::copy(patients))
  available <- unique(patients[c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")])
  mapping <- normaliseConceptMapping(mappingTable, available)
  if (!nrow(mapping)) return(list(patients = patients, mapping = mapping,
    history = data.table::copy(mappingHistory)))
  applied <- list()
  scopes <- unique(mapping$HERITAGE)
  # A legacy wildcard component is applied before the independent scoped maps.
  scopes <- c(scopes[is.na(scopes)], scopes[!is.na(scopes)])
  for (scope in scopes) {
    wildcard <- is.na(scope)
    selected <- if (wildcard) is.na(mapping$HERITAGE) else !is.na(mapping$HERITAGE) & mapping$HERITAGE == scope
    rows <- if (wildcard) rep(TRUE, nrow(patients)) else !is.na(patients$HERITAGE) & patients$HERITAGE == scope
    part <- remapConceptPatients(patients[rows, , drop = FALSE],
      mapping[selected, setdiff(names(mapping), "HERITAGE"), drop = FALSE])
    patients <- as.data.frame(dplyr::bind_rows(patients[!rows, , drop = FALSE], part$patients))
    records <- as.data.frame(unique(dplyr::bind_rows(part$mapping, part$history)))
    records$HERITAGE <- rep(scope, nrow(records))
    applied[[length(applied) + 1L]] <- records
  }
  applied <- as.data.frame(unique(dplyr::bind_rows(applied)))
  history <- updateScopedMappingHistory(mappingHistory, applied, patients)
  list(patients = patients, mapping = mapping, history = history)
}

updateScopedMappingHistory <- function(mappingHistory, applied, patients) {
  history <- as.data.frame(data.table::copy(mappingHistory))
  if (!nrow(history)) history <- emptyComplementaryMappingTable()
  for (column in c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) {
    if (!column %in% names(history)) stop("Mapping history is missing ", column, ".", call. = FALSE)
    history[[column]] <- conceptMappingInteger(history[[column]], paste0("history ", column))
  }
  for (column in c("CONCEPT_NAME", "NEW_CONCEPT_NAME", "TYPE")) {
    if (!column %in% names(history)) stop("Mapping history is missing ", column, ".", call. = FALSE)
    history[[column]] <- as.character(history[[column]])
  }
  if (!"HERITAGE" %in% names(history)) history$HERITAGE <- rep(NA_character_, nrow(history))
  if (!"HERITAGE" %in% names(applied)) applied$HERITAGE <- rep(NA_character_, nrow(applied))
  history$HERITAGE <- as.character(history$HERITAGE)
  source <- conceptMappingKey(applied$CONCEPT_ID, applied$ABSTRACTION_LEVEL)
  currentKey <- conceptMappingKey(patients$CONCEPT_ID, patients$ABSTRACTION_LEVEL)
  failScope <- function() stop(
    "Mapping history mixes scoped and unscoped domains ambiguously. Supply heritage-scoped mappings, or recompute from the pre-mapping study.",
    call. = FALSE)
  for (i in seq_len(nrow(history))) {
    terminal <- conceptMappingKey(history$NEW_CONCEPT_ID[[i]], history$ABSTRACTION_LEVEL[[i]])
    scope <- history$HERITAGE[[i]]
    candidates <- which(source == terminal & (is.na(applied$HERITAGE) |
      (!is.na(scope) & !is.na(applied$HERITAGE) & applied$HERITAGE == scope) | is.na(scope)))
    if (length(candidates)) {
      if (is.na(scope) && any(!is.na(applied$HERITAGE[candidates]) &
          applied$NEW_CONCEPT_ID[candidates] != history$NEW_CONCEPT_ID[[i]])) failScope()
      choices <- unique(applied[candidates, c("NEW_CONCEPT_ID", "NEW_CONCEPT_NAME"), drop = FALSE])
      if (nrow(choices) != 1L) failScope()
      history$NEW_CONCEPT_ID[[i]] <- choices$NEW_CONCEPT_ID[[1L]]
      history$NEW_CONCEPT_NAME[[i]] <- choices$NEW_CONCEPT_NAME[[1L]]
    }
    terminal <- conceptMappingKey(history$NEW_CONCEPT_ID[[i]], history$ABSTRACTION_LEVEL[[i]])
    present <- patients[currentKey == terminal, , drop = FALSE]
    if (!nrow(present)) next
    if (is.na(scope)) {
      # A wildcard history cannot replay a destination with several domains.
      # Preserve unrelated old ambiguity unless this operation touched it.
      touched <- any(conceptMappingKey(applied$NEW_CONCEPT_ID, applied$ABSTRACTION_LEVEL) == terminal)
      if (touched && length(unique(present$HERITAGE)) != 1L) failScope()
    } else {
      if (!scope %in% present$HERITAGE) failScope()
      present <- present[!is.na(present$HERITAGE) & present$HERITAGE == scope, , drop = FALSE]
    }
    labels <- unique(as.character(present$CONCEPT_NAME))
    if (length(labels) == 1L) history$NEW_CONCEPT_NAME[[i]] <- labels[[1L]]
  }
  newHistory <- applied[applied$CONCEPT_ID != applied$NEW_CONCEPT_ID |
    applied$CONCEPT_NAME != applied$NEW_CONCEPT_NAME, , drop = FALSE]
  history <- as.data.frame(unique(dplyr::bind_rows(history, newHistory)))
  # Reject competing provenance rather than saving a table that could replay
  # the same incoming record in two different domains or destinations.
  validateConceptMappingTable(history)
  history
}
