# Independent fixtures for frozen baseline thresholds and observed-edge routing.
hierarchy_baseline_records <- function(ids, concept, heritage = "procedure_occurrence", level = -1L) {
  data.frame(PERSON_ID = paste0("t", ids), COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
    CONCEPT_NAME = paste("Concept", concept), HERITAGE = heritage, ABSTRACTION_LEVEL = level,
    PREVALENCE = 2L, TIME_TO_EVENT = I(rep(list(c(concept, concept + 7)), length(ids))))
}

hierarchy_baseline_fixture <- function(records, edges, comparisons = TRUE) {
  ids <- unique(records$CONCEPT_ID)
  self <- data.frame(ancestor_concept_id = ids, descendant_concept_id = ids, min_levels_of_separation = 0L)
  ancestors <- unique(rbind(self, edges))
  cohort <- function(prefix) data.frame(SUBJECT_ID = paste0(prefix, 1:100), COHORT_DEFINITION_ID = "target",
    COHORT_START_DATE = as.Date("2020-01-01"), COHORT_END_DATE = as.Date("2021-01-01"))
  people <- function(prefix) data.frame(PERSON_ID = paste0(prefix, 1:100), YEAR_OF_BIRTH = rep(1950:1999, 2),
    GENDER_CONCEPT_ID = rep(c(8507,8532), 50))
  raw <- list(data_patients = records, data_initial = cohort("t"), data_person = people("t"),
    data_features = CohortContrast:::comparisonConceptKeys(records),
    conceptsData = list(concept = data.frame(concept_id = ids, concept_name = paste("Concept", ids)),
      concept_ancestor = ancestors),
    config = list(complName = "HierarchyBaseline", patientLevelData = TRUE, topK = FALSE,
      prevalenceCutOff = 0, runChi2YTests = TRUE, runLogitTests = FALSE),
    complementaryMappingTable = CohortContrast:::emptyComplementaryMappingTable())
  study <- CohortContrast:::initializeTargetStudy(raw)
  if (!comparisons) return(study)
  for (prefix in c("c", "m")) {
    control <- data.table::copy(records)
    control$PERSON_ID <- sub("^t", prefix, control$PERSON_ID)
    study <- addComparison(study, if (prefix == "c") "full" else "subset",
      comparatorData = list(data_patients = control, data_initial = cohort(prefix), data_person = people(prefix)),
      targetIds = if (prefix == "m") paste0("t", 1:5) else NULL)
  }
  study
}

hierarchy_baseline_edges <- function(ancestor, descendant, separation = 1L) {
  data.frame(ancestor_concept_id = ancestor, descendant_concept_id = descendant,
    min_levels_of_separation = separation)
}

hierarchy_baseline_count <- function(study, concept, heritage = "procedure_occurrence", level = -1L) {
  rows <- study$target$data_patients
  length(unique(rows$PERSON_ID[rows$CONCEPT_ID == concept & rows$HERITAGE == heritage &
    rows$ABSTRACTION_LEVEL == level & rows$PREVALENCE > 0]))
}

hierarchy_baseline_capture <- function(study, ...) {
  realApply <- CohortContrast::applyConceptMapping
  plans <- list()
  testthat::local_mocked_bindings(applyConceptMapping = function(data, mappingTable) {
    plans[[length(plans) + 1L]] <<- data.table::copy(mappingTable)
    realApply(data, mappingTable)
  }, .package = "CohortContrast")
  result <- automaticHierarchyCombineConcepts(study, allowOnlyMinors = TRUE, ...)
  list(result = result, plans = plans)
}

hierarchy_baseline_care <- function(grandparent = FALSE) {
  rows <- rbind(hierarchy_baseline_records(1:10, 100),       # Care regimen: original10%
    hierarchy_baseline_records(31:50, 200),                # Palliative care:20%
    hierarchy_baseline_records(11:15, 101),                # Three disjoint5% minors
    hierarchy_baseline_records(16:20, 102),
    hierarchy_baseline_records(21:25, 103))
  edges <- hierarchy_baseline_edges(rep(100, 4), c(200,101,102,103))
  if (grandparent) {
    rows <- rbind(rows, hierarchy_baseline_records(51:80, 500))
    edges <- rbind(edges, hierarchy_baseline_edges(500,100),
      hierarchy_baseline_edges(rep(500,4),c(200,101,102,103),2L))
  }
  hierarchy_baseline_fixture(rows, edges)
}

test_that("parent growth never raises its original minor threshold", {
  original <- hierarchy_baseline_care()
  snapshot <- data.table::copy(original)
  result <- automaticHierarchyCombineConcepts(original, allowOnlyMinors = TRUE)
  expect_identical(original, snapshot)
  expect_equal(hierarchy_baseline_count(result,100), 25L)
  expect_equal(hierarchy_baseline_count(result,200), 20L)
  expect_false(any(result$target$data_patients$CONCEPT_ID %in% c(101,102,103)))
  for (name in c("full","subset")) {
    control <- result$comparisons[[name]]$control$data_patients
    expect_setequal(unique(control$CONCEPT_ID), c(100,200))
    expect_equal(length(unique(control$PERSON_ID[control$CONCEPT_ID == 100])),25L)
    expect_equal(length(unique(control$PERSON_ID[control$CONCEPT_ID == 200])),20L)
  }
  expect_identical(automaticHierarchyCombineConcepts(result, allowOnlyMinors = TRUE),result)
})

test_that("frozen hierarchy thresholds survive patient save and reload", {
  result <- automaticHierarchyCombineConcepts(hierarchy_baseline_care(), allowOnlyMinors = TRUE)
  expect_equal(hierarchy_baseline_count(result,100),25L)
  path <- tempfile("cc-hierarchy-baseline-")
  on.exit(unlink(path,recursive=TRUE),add=TRUE)
  saveCohortContrastStudy(setOccurrenceMode(result,2),path)
  loaded <- loadCohortContrastStudy(basename(path),dirname(path))
  expect_identical(loaded$occurrenceMode,"2")
  expect_identical(names(loaded$comparisons),c("full","subset"))
  again <- automaticHierarchyCombineConcepts(loaded,allowOnlyMinors=TRUE)
  expect_equal(hierarchy_baseline_count(again,100),25L)
  expect_equal(hierarchy_baseline_count(again,200),20L)
  expect_equal(again$complementaryMappingTable,loaded$complementaryMappingTable)
  expect_identical(again,loaded)
})

test_that("observed intermediate parents are processed before their broader ancestor", {
  rows <- rbind(hierarchy_baseline_records(1:20,1),hierarchy_baseline_records(21:25,2),
    hierarchy_baseline_records(26:28,3))
  edges <- hierarchy_baseline_edges(c(1,1,2),c(2,3,3),c(1,2,1))
  original <- hierarchy_baseline_fixture(rows,edges)
  captured <- hierarchy_baseline_capture(original)
  expect_gte(length(captured$plans),2L)
  first <- captured$plans[[1L]]
  expect_equal(first$CONCEPT_ID,3)
  expect_equal(first$NEW_CONCEPT_ID,2)
  expect_false(any(first$CONCEPT_ID == 3 & first$NEW_CONCEPT_ID == 1))
  if (length(captured$plans) >= 2L) {
    second <- captured$plans[[2L]]
    expect_equal(second$CONCEPT_ID,2)
    expect_equal(second$NEW_CONCEPT_ID,1)
  }
  expect_equal(hierarchy_baseline_count(captured$result,1),28L)
  expect_setequal(unique(captured$result$target$data_patients$CONCEPT_ID),1)
})

test_that("an unobserved intermediate is skipped to the nearest observed ancestor", {
  rows <- rbind(hierarchy_baseline_records(1:20,1),hierarchy_baseline_records(21:23,3))
  # Vocabulary node2 exists but is absent from target AND every comparator.
  edges <- hierarchy_baseline_edges(c(1,1,2),c(2,3,3),c(1,2,1))
  original <- hierarchy_baseline_fixture(rows,edges)
  captured <- hierarchy_baseline_capture(original)
  expect_length(captured$plans,1L)
  expect_equal(captured$plans[[1L]]$CONCEPT_ID,3)
  expect_equal(captured$plans[[1L]]$NEW_CONCEPT_ID,1)
  expect_equal(hierarchy_baseline_count(captured$result,1),23L)
})

test_that("a grown current child is compared with the broader parent's original support", {
  rows <- rbind(hierarchy_baseline_records(1:12,1),hierarchy_baseline_records(21:30,2),
    hierarchy_baseline_records(31:35,3))
  original <- hierarchy_baseline_fixture(rows,hierarchy_baseline_edges(c(1,1,2),c(2,3,3),c(1,2,1)))
  captured <- hierarchy_baseline_capture(original)
  expect_length(captured$plans,1L)
  expect_equal(captured$plans[[1L]]$CONCEPT_ID,3)
  expect_equal(captured$plans[[1L]]$NEW_CONCEPT_ID,2)
  # Middle starts10<=root12, then grows15 after its own minor is merged.
  # That CURRENT15 is blocked by the root's fixed ORIGINAL12.
  expect_equal(hierarchy_baseline_count(captured$result,1),12L)
  expect_equal(hierarchy_baseline_count(captured$result,2),15L)
  expect_false(any(captured$result$target$data_patients$CONCEPT_ID == 3))
})

test_that("a failed observed-parent edge stays blocked when that parent later disappears", {
  captured <- hierarchy_baseline_capture(hierarchy_baseline_care(grandparent=TRUE))
  expect_equal(hierarchy_baseline_count(captured$result,200),20L)
  expect_false(any(captured$result$target$data_patients$CONCEPT_ID == 100))
  expect_equal(hierarchy_baseline_count(captured$result,500),55L)
  history <- captured$result$complementaryMappingTable
  expect_false(any(history$CONCEPT_ID == 200))
  expect_identical(automaticHierarchyCombineConcepts(captured$result,allowOnlyMinors=TRUE),captured$result)
})

test_that("baseline counts and observed routing use full shared targets and full concept keys", {
  original <- hierarchy_baseline_care()
  extra <- rbind(hierarchy_baseline_records(1:40,100,"visit_detail"),
    hierarchy_baseline_records(41:60,200,"visit_detail"),
    hierarchy_baseline_records(1:40,100,level=1L), hierarchy_baseline_records(41:60,200,level=1L))
  # Rebuild a fresh study so all scopes are genuinely observed before freezing.
  original <- hierarchy_baseline_fixture(rbind(original$target$data_patients,extra),
    hierarchy_baseline_edges(rep(100,4),c(200,101,102,103)))
  a <- automaticHierarchyCombineConcepts(setActiveComparison(original,"full"), abstractionLevel=c(-1,1),allowOnlyMinors=TRUE)
  b <- automaticHierarchyCombineConcepts(setOccurrenceMode(setActiveComparison(original,"subset"),2),
    abstractionLevel=c(-1,1),allowOnlyMinors=TRUE)
  expect_identical(b$activeComparison,"subset")
  expect_identical(b$occurrenceMode,"2")
  expect_identical(b$comparisons$subset$targetIds,paste0("t",1:5))
  expect_equal(hierarchy_baseline_count(a,100),25L)
  expect_equal(hierarchy_baseline_count(a,200),20L)
  expect_equal(hierarchy_baseline_count(a,100,"visit_detail"),60L)
  expect_equal(hierarchy_baseline_count(a,100,level=1L),60L)
  expect_equal(a$target$data_patients,b$target$data_patients)
  expect_equal(a$complementaryMappingTable,b$complementaryMappingTable)
  for(name in c("full","subset")) expect_equal(a$comparisons[[name]]$control$data_patients,
    b$comparisons[[name]]$control$data_patients)
})

test_that("the default keeps the original minor threshold and FALSE explicitly disables it", {
  original <- hierarchy_baseline_care()
  snapshot <- data.table::copy(original)
  protected <- automaticHierarchyCombineConcepts(original)
  expect_equal(hierarchy_baseline_count(protected,100),25L)
  expect_equal(hierarchy_baseline_count(protected,200),20L)
  unrestricted <- automaticHierarchyCombineConcepts(original,allowOnlyMinors=FALSE)
  expect_equal(hierarchy_baseline_count(unrestricted,100),45L)
  expect_equal(hierarchy_baseline_count(unrestricted,200),0L)
  expect_setequal(unique(unrestricted$target$data_patients$CONCEPT_ID),100)
  expect_identical(original,snapshot)
})

test_that("a control-only observed middle blocks a positive-target child from bypassing it", {
  rows <- rbind(hierarchy_baseline_records(1:20,1),hierarchy_baseline_records(21:25,3))
  original <- hierarchy_baseline_fixture(rows,
    hierarchy_baseline_edges(c(1,1,2),c(2,3,3),c(1,2,1)),comparisons=FALSE)
  control <- rbind(rows,hierarchy_baseline_records(26:30,2))
  control$PERSON_ID <- sub("^t","c",control$PERSON_ID)
  initial <- data.table::copy(original$target$data_initial)
  initial$SUBJECT_ID <- sub("^t","c",initial$SUBJECT_ID)
  people <- data.table::copy(original$target$data_person)
  people$PERSON_ID <- sub("^t","c",people$PERSON_ID)
  original <- addComparison(original,"control_middle",comparatorData=list(data_patients=control,
    data_initial=initial,data_person=people))
  captured <- hierarchy_baseline_capture(original)
  # The observed middle has0 target support. Its own eligible0→root step may
  # happen, but leaf5 must remain blocked at that frozen middle rather than root20.
  expect_equal(hierarchy_baseline_count(captured$result,1),20L)
  expect_equal(hierarchy_baseline_count(captured$result,3),5L)
  expect_false(any(captured$result$complementaryMappingTable$CONCEPT_ID == 3))
  allPlans <- dplyr::bind_rows(captured$plans)
  expect_false(any(allPlans$CONCEPT_ID == 3))
  expect_true(any(allPlans$CONCEPT_ID == 2 & allPlans$NEW_CONCEPT_ID == 1))
  controlResult <- captured$result$comparisons$control_middle$control$data_patients
  expect_setequal(unique(controlResult$CONCEPT_ID),c(1,3))
  expect_equal(length(unique(controlResult$PERSON_ID[controlResult$CONCEPT_ID == 1])),25L)
})

test_that("a numerically shorter vocabulary shortcut does not skip an observed middle", {
  rows <- rbind(hierarchy_baseline_records(1:20,1),hierarchy_baseline_records(21:25,2),
    hierarchy_baseline_records(26:28,3))
  # A separate vocabulary route gives root→leaf distance1, although the observed
  # middle remains an ancestor of the leaf and a descendant of the root.
  original <- hierarchy_baseline_fixture(rows,
    hierarchy_baseline_edges(c(1,1,2),c(2,3,3),c(1,1,2)))
  captured <- hierarchy_baseline_capture(original)
  expect_length(captured$plans,2L)
  expect_equal(captured$plans[[1L]]$CONCEPT_ID,3)
  expect_equal(captured$plans[[1L]]$NEW_CONCEPT_ID,2)
  if(length(captured$plans) >= 2L) {
    expect_equal(captured$plans[[2L]]$CONCEPT_ID,2)
    expect_equal(captured$plans[[2L]]$NEW_CONCEPT_ID,1)
  }
  expect_equal(hierarchy_baseline_count(captured$result,1),28L)
})

test_that("an observed hierarchy cycle errors before any mapping or caller mutation", {
  rows <- rbind(hierarchy_baseline_records(1:20,1),hierarchy_baseline_records(21:25,2),
    hierarchy_baseline_records(26:28,3))
  original <- hierarchy_baseline_fixture(rows,
    hierarchy_baseline_edges(c(1,2,3),c(2,3,1)))
  snapshot <- data.table::copy(original)
  calls <- 0L
  local_mocked_bindings(applyConceptMapping=function(...) {
    calls <<- calls+1L
    stop("mapping was called before cycle validation",call.=FALSE)
  },.package="CohortContrast")
  expect_error(automaticHierarchyCombineConcepts(original),"cycle",ignore.case=TRUE)
  expect_identical(calls,0L)
  expect_identical(original,snapshot)
})

test_that("new comparator history and save-load preserve a blocked child after its parent disappeared", {
  original <- hierarchy_baseline_care(grandparent=TRUE)
  incoming <- data.table::copy(original$comparisons$full$control)
  mapped <- automaticHierarchyCombineConcepts(original)
  expect_false(any(mapped$target$data_patients$CONCEPT_ID == 100))
  expect_equal(hierarchy_baseline_count(mapped,200),20L)
  extended <- addComparison(setOccurrenceMode(mapped,2),"later",comparatorData=incoming)
  control <- extended$comparisons$later$control$data_patients
  expect_setequal(unique(control$CONCEPT_ID),c(200,500))
  expect_equal(length(unique(control$PERSON_ID[control$CONCEPT_ID == 200])),20L)
  expect_equal(length(unique(control$PERSON_ID[control$CONCEPT_ID == 500])),55L)
  rawPalliative <- incoming$data_patients[incoming$data_patients$CONCEPT_ID == 200,,drop=FALSE]
  retainedPalliative <- control[control$CONCEPT_ID == 200,,drop=FALSE]
  expect_equal(retainedPalliative$PERSON_ID,rawPalliative$PERSON_ID)
  expect_equal(retainedPalliative$TIME_TO_EVENT,rawPalliative$TIME_TO_EVENT)
  expect_false(any(extended$complementaryMappingTable$CONCEPT_ID == 200))
  path <- tempfile("cc-hierarchy-blocked-new-comparator-")
  on.exit(unlink(path,recursive=TRUE),add=TRUE)
  saveCohortContrastStudy(extended,path)
  loaded <- loadCohortContrastStudy(basename(path),dirname(path))
  again <- automaticHierarchyCombineConcepts(loaded)
  expect_identical(names(again$comparisons),c("full","subset","later"))
  expect_identical(again$occurrenceMode,"2")
  expect_equal(hierarchy_baseline_count(again,200),20L)
  expect_equal(again$comparisons$later$control$data_patients,loaded$comparisons$later$control$data_patients)
  expect_equal(again$complementaryMappingTable,loaded$complementaryMappingTable)
  expect_identical(again,loaded)
})
