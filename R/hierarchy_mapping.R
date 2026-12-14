# Shared hierarchy planning uses original observed nodes, including nodes which
# later disappear into an ancestor. This prevents a failed step being bypassed.
hierarchyNodeKey <- function(frame) {
  conceptMappingKey(frame$CONCEPT_ID, frame$ABSTRACTION_LEVEL, frame$HERITAGE)
}

hierarchyTargetCounts <- function(data, available) {
  presence <- data$target$data_patients %>%
    dplyr::group_by(.data$CONCEPT_ID, .data$ABSTRACTION_LEVEL, .data$HERITAGE) %>%
    dplyr::summarise(TARGET_SUBJECT_COUNT = dplyr::n_distinct(.data$PERSON_ID[.data$PREVALENCE > 0]),
                     .groups = "drop")
  counts <- presence$TARGET_SUBJECT_COUNT[match(hierarchyNodeKey(available), hierarchyNodeKey(presence))]
  counts[is.na(counts)] <- 0
  as.numeric(counts)
}

emptyHierarchyEdges <- function() {
  data.frame(CHILD_ID = numeric(), PARENT_ID = numeric(), ABSTRACTION_LEVEL = numeric(),
    HERITAGE = character(), MIN_SEPARATION = numeric(), stringsAsFactors = FALSE)
}

hierarchyEdgeKeys <- function(edges) {
  list(child = conceptMappingKey(edges$CHILD_ID, edges$ABSTRACTION_LEVEL, edges$HERITAGE),
       parent = conceptMappingKey(edges$PARENT_ID, edges$ABSTRACTION_LEVEL, edges$HERITAGE))
}

assertHierarchyAcyclic <- function(edges) {
  if (!nrow(edges)) return(invisible(NULL))
  keys <- hierarchyEdgeKeys(edges)
  while (length(keys$child)) {
    leaves <- setdiff(keys$child, keys$parent)
    if (!length(leaves)) stop("Hierarchy contains a cycle among observed concepts.", call. = FALSE)
    keep <- !keys$child %in% leaves
    keys <- lapply(keys, function(values) values[keep])
  }
  invisible(NULL)
}

hierarchyObservedEdges <- function(nodes, ancestors) {
  result <- list()
  scopes <- unique(nodes[c("ABSTRACTION_LEVEL", "HERITAGE")])
  for (index in seq_len(nrow(scopes))) {
    level <- scopes$ABSTRACTION_LEVEL[[index]]
    heritage <- scopes$HERITAGE[[index]]
    ids <- nodes$CONCEPT_ID[nodes$ABSTRACTION_LEVEL == level & nodes$HERITAGE == heritage]
    relations <- ancestors[ancestors$ancestor_concept_id %in% ids &
      ancestors$descendant_concept_id %in% ids &
      ancestors$ancestor_concept_id != ancestors$descendant_concept_id, , drop = FALSE]
    if (!nrow(relations)) next
    if (any(relations$min_levels_of_separation == 0)) {
      stop("Distinct observed concepts cannot have zero hierarchy separation.", call. = FALSE)
    }
    graph <- data.frame(CHILD_ID = relations$descendant_concept_id,
      PARENT_ID = relations$ancestor_concept_id, ABSTRACTION_LEVEL = level,
      HERITAGE = heritage, MIN_SEPARATION = relations$min_levels_of_separation)
    assertHierarchyAcyclic(graph)
    byChild <- split(seq_len(nrow(graph)), sprintf("%.0f", graph$CHILD_ID))
    # An observed intermediate is a mandatory step, even when another route in
    # the vocabulary gives a higher ancestor a shorter numeric distance.
    for (indices in byChild) {
      candidates <- graph[indices, , drop = FALSE]
      intermediateRows <- unlist(byChild[sprintf("%.0f", candidates$PARENT_ID)], use.names = FALSE)
      intermediateAncestors <- graph$PARENT_ID[intermediateRows]
      candidates <- candidates[!candidates$PARENT_ID %in% intermediateAncestors, , drop = FALSE]
      if (!nrow(candidates)) next
      candidates <- candidates[order(candidates$MIN_SEPARATION, candidates$PARENT_ID), , drop = FALSE]
      candidates <- candidates[!duplicated(candidates$PARENT_ID), , drop = FALSE]
      # Only the nearest observed frontier is considered, before prevalence
      # filtering. A failed nearer parent does not expose a farther parent.
      result[[length(result) + 1L]] <- candidates[
        candidates$MIN_SEPARATION == min(candidates$MIN_SEPARATION), , drop = FALSE]
    }
  }
  if (!length(result)) return(emptyHierarchyEdges())
  as.data.frame(dplyr::bind_rows(result))
}

validateHierarchyState <- function(state, totalTarget) {
  if (!is.list(state) || !identical(as.integer(state$version), 1L) ||
      length(state$total_target) != 1L || is.na(state$total_target) || state$total_target != totalTarget ||
      !is.data.frame(state$nodes) || !is.data.frame(state$edges) ||
      !all(c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "ORIGINAL_TARGET_SUBJECT_COUNT") %in% names(state$nodes)) ||
      !all(names(emptyHierarchyEdges()) %in% names(state$edges))) {
    stop("Invalid hierarchy baseline or changed target population. Use the pre-hierarchy patient study.", call. = FALSE)
  }
  for (column in c("CONCEPT_ID", "ABSTRACTION_LEVEL", "ORIGINAL_TARGET_SUBJECT_COUNT")) {
    conceptMappingInteger(state$nodes[[column]], paste0("hierarchy baseline ", column))
  }
  for (column in c("CHILD_ID", "PARENT_ID", "ABSTRACTION_LEVEL", "MIN_SEPARATION")) {
    conceptMappingInteger(state$edges[[column]], paste0("hierarchy baseline ", column))
  }
  nodes <- state$nodes
  if (anyNA(nodes$HERITAGE) || any(!nzchar(nodes$HERITAGE)) || anyDuplicated(hierarchyNodeKey(nodes)) ||
      any(nodes$ORIGINAL_TARGET_SUBJECT_COUNT < 0 | nodes$ORIGINAL_TARGET_SUBJECT_COUNT > totalTarget)) {
    stop("Invalid hierarchy baseline concept keys or original patient counts.", call. = FALSE)
  }
  keys <- hierarchyEdgeKeys(state$edges)
  if (anyNA(state$edges$HERITAGE) || any(!nzchar(state$edges$HERITAGE)) ||
      any(state$edges$MIN_SEPARATION <= 0) || any(keys$child == keys$parent) ||
      any(!keys$child %in% hierarchyNodeKey(nodes) | !keys$parent %in% hierarchyNodeKey(nodes))) {
    stop("Invalid observed-parent edges in hierarchy baseline.", call. = FALSE)
  }
  assertHierarchyAcyclic(state$edges)
  invisible(state)
}

prepareHierarchyState <- function(data, available, ancestors, totalTarget) {
  state <- data$target$hierarchyMappingState
  if (is.null(state)) {
    state <- list(version = 1L, total_target = totalTarget,
      nodes = data.frame(CONCEPT_ID = numeric(), ABSTRACTION_LEVEL = numeric(), HERITAGE = character(),
        ORIGINAL_TARGET_SUBJECT_COUNT = numeric()), edges = emptyHierarchyEdges())
  } else validateHierarchyState(state, totalTarget)
  new <- available[!hierarchyNodeKey(available) %in% hierarchyNodeKey(state$nodes),
    c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"), drop = FALSE]
  if (!nrow(new)) return(state)
  new$ORIGINAL_TARGET_SUBJECT_COUNT <- hierarchyTargetCounts(data, new)
  state$nodes <- as.data.frame(dplyr::bind_rows(state$nodes, new))
  candidates <- hierarchyObservedEdges(state$nodes, ancestors)
  candidates <- candidates[hierarchyEdgeKeys(candidates)$child %in% hierarchyNodeKey(new), , drop = FALSE]
  state$edges <- as.data.frame(dplyr::bind_rows(state$edges, candidates))
  validateHierarchyState(state, totalTarget)
  state
}

planHierarchyStep <- function(available, state, allowed, allowOnlyMinors) {
  edges <- state$edges
  keys <- hierarchyEdgeKeys(edges)
  active <- hierarchyNodeKey(available)
  keep <- keys$child %in% active & keys$parent %in% active &
    edges$CHILD_ID %in% allowed & edges$PARENT_ID %in% allowed
  edges <- edges[keep, , drop = FALSE]
  keys <- hierarchyEdgeKeys(edges)
  childIndex <- match(keys$child, active)
  original <- state$nodes$ORIGINAL_TARGET_SUBJECT_COUNT[match(keys$parent, hierarchyNodeKey(state$nodes))]
  if (allowOnlyMinors) {
    keep <- available$TARGET_SUBJECT_COUNT[childIndex] <= original
    edges <- edges[keep, , drop = FALSE]
    original <- original[keep]
  }
  if (!nrow(edges)) return(NULL)
  keys <- hierarchyEdgeKeys(edges)
  # Never collapse child->middle and middle->root in the same mapping call:
  # the middle's actual patient union must be evaluated on the next round.
  keep <- !keys$child %in% keys$parent
  if (!any(keep)) stop("Hierarchy contains a cycle among eligible observed concepts.", call. = FALSE)
  edges <- edges[keep, , drop = FALSE]
  original <- original[keep]
  keys <- hierarchyEdgeKeys(edges)
  ordering <- order(keys$child, edges$MIN_SEPARATION, -original, edges$PARENT_ID)
  edges <- edges[ordering, , drop = FALSE]
  edges <- edges[!duplicated(hierarchyEdgeKeys(edges)$child), , drop = FALSE]
  keys <- hierarchyEdgeKeys(edges)
  childIndex <- match(keys$child, active)
  parentIndex <- match(keys$parent, active)
  data.frame(CONCEPT_ID = edges$CHILD_ID, CONCEPT_NAME = available$CONCEPT_NAME[childIndex],
    NEW_CONCEPT_ID = edges$PARENT_ID, NEW_CONCEPT_NAME = available$CONCEPT_NAME[parentIndex],
    ABSTRACTION_LEVEL = edges$ABSTRACTION_LEVEL, HERITAGE = edges$HERITAGE,
    TYPE = "hierarchy", stringsAsFactors = FALSE)
}
