hierarchy_comparison_fixture <- function(childIds = paste0("t", 1:4), subsetTarget = NULL, targetOnly = FALSE) {
  fixture <- comparison_fixture()
  records <- function(ids, concept, heritage, label, times = c(0, 4)) {
    data.frame(PERSON_ID = ids, COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
      CONCEPT_NAME = label, HERITAGE = heritage, ABSTRACTION_LEVEL = -1, PREVALENCE = 2,
      TIME_TO_EVENT = I(rep(list(times), length(ids))), stringsAsFactors = FALSE)
  }
  occurrence <- "visit_occurrence"
  detail <- "visit_detail"
  target <- rbind(records(paste0("t", 1:10), 10, occurrence, "Current occurrence parent", c(-5, 5)),
    records(childIds, 30, occurrence, "Shared visit child", c(-4, 10)),
    records(paste0("t", 5:12), 20, detail, "Current detail parent"),
    records(paste0("t", 2:6), 30, detail, "Shared visit child", c(1, 3)))
  raw <- fixture$target
  raw$target$data_patients <- target
  raw$data_patients <- target
  raw$data_features <- CohortContrast:::targetComparisonFeatures(raw$target)
  raw$conceptsData <- list(concept = data.frame(concept_id = c(10, 20, 30),
    concept_name = c("Vocabulary homonym", "Vocabulary homonym", "Old child label")),
    concept_ancestor = data.frame(ancestor_concept_id = c(10, 20, 30, 10, 20),
      descendant_concept_id = c(10, 20, 30, 30, 30), min_levels_of_separation = c(0, 0, 0, 1, 1)))
  if (targetOnly) return(raw)
  fixture$self$data_patients <- rbind(records(paste0("c", 1:2), 10, occurrence, "Current occurrence parent"),
    records(paste0("c", 3:4), 30, occurrence, "Shared visit child"),
    records(paste0("c", 1:3), 20, detail, "Current detail parent"),
    records(paste0("c", 5:6), 30, detail, "Shared visit child"))
  fixture$matched$data_patients <- rbind(records(paste0("m", 1:5), 10, occurrence, "Current occurrence parent"),
    records(paste0("m", 3:8), 30, occurrence, "Shared visit child"),
    records(paste0("m", 5:8), 20, detail, "Current detail parent"),
    records(paste0("m", 10:11), 30, detail, "Shared visit child"))
  addComparison(addComparison(raw, "self", comparatorData = fixture$self), "matched",
    comparatorData = fixture$matched, targetIds = subsetTarget)
}

hierarchy_sorted_patients <- function(data) {
  tables <- c(list(data$target$data_patients), lapply(data$comparisons, function(branch) branch$control$data_patients))
  lapply(tables, function(frame) {
    frame <- as.data.frame(frame)
    frame <- frame[order(frame$HERITAGE, frame$CONCEPT_ID, frame$PERSON_ID), , drop = FALSE]
    rownames(frame) <- NULL
    frame
  })
}

test_that("named hierarchy maps shared visit IDs independently and recalculates both comparisons", {
  original <- hierarchy_comparison_fixture()
  original$concept_log <- data.frame(CONCEPT_ID = 999, CONCEPT_NAME = "Removed unrelated concept",
    ABSTRACTION_LEVEL = -1, HERITAGE = "observation", reason = "Not relevant")
  original$complementaryMappingTable <- data.frame(CONCEPT_ID = 998, CONCEPT_NAME = "Old source",
    NEW_CONCEPT_ID = 997, NEW_CONCEPT_NAME = "Existing unrelated mapping", ABSTRACTION_LEVEL = -1, TYPE = "custom")
  snapshot <- data.table::copy(original)
  result <- automaticHierarchyCombineConcepts(original)
  expect_identical(original, snapshot)
  expect_identical(result$activeComparison, "matched")
  expect_false(any(result$target$data_patients$CONCEPT_ID == 30))
  expect_equal(sort(unique(result$target$data_patients$HERITAGE)), c("visit_detail", "visit_occurrence"))
  expect_equal(unique(subset(result$target$data_patients, HERITAGE == "visit_occurrence")$CONCEPT_ID), 10)
  expect_equal(unique(subset(result$target$data_patients, HERITAGE == "visit_detail")$CONCEPT_ID), 20)
  expect_equal(subset(result$complementaryMappingTable, TYPE == "custom")$NEW_CONCEPT_NAME,
               "Existing unrelated mapping")
  history <- subset(result$complementaryMappingTable, TYPE == "hierarchy")
  expect_equal(nrow(history), 2)
  expect_equal(history$CONCEPT_ID, c(30, 30))
  expect_equal(history$TYPE, rep("hierarchy", 2))
  expect_equal(history$NEW_CONCEPT_ID[match(c("visit_occurrence", "visit_detail"), history$HERITAGE)], c(10, 20))
  expect_equal(history$NEW_CONCEPT_NAME[match(c("visit_occurrence", "visit_detail"), history$HERITAGE)],
               c("Current occurrence parent", "Current detail parent"))
  expect_identical(result$concept_log, original$concept_log)
  for (name in c("self", "matched")) {
    features <- getDataFeatures(result, name)
    expectedControl <- if (name == "self") c(4, 5) else c(8, 6)
    features <- features[match(c("visit_occurrence", "visit_detail"), features$HERITAGE), ]
    expect_equal(features$TARGET_SUBJECT_COUNT, c(10, 11))
    expect_equal(features$CONTROL_SUBJECT_COUNT, expectedControl)
    expect_equal(features$TARGET_SUBJECT_PREVALENCE, c(10, 11) / 20)
    expect_equal(features$CONTROL_SUBJECT_PREVALENCE, expectedControl / 20)
    expectedP <- mapply(function(target, control) suppressWarnings(stats::prop.test(c(target, control), c(20, 20))$p.value),
                        c(10, 11), expectedControl)
    expect_equal(features$CHI2Y_P_VALUE, expectedP)
    expect_equal(as.logical(features$CHI2Y), expectedP < .05 / 2)
    expectedLogit <- mapply(function(target, control) {
      presence <- c(rep(1, target), rep(0, 20 - target), rep(1, control), rep(0, 20 - control))
      role <- rep(c(1, 0), each = 20)
      summary(stats::glm(role ~ presence, family = stats::binomial(),
        control = stats::glm.control(epsilon = 1e-12, maxit = 100)))$coefficients[2, 4]
    }, c(10, 11), expectedControl)
    expect_lt(max(abs(features$LOGITTEST_P_VALUE - expectedLogit)), 1e-6)
  }
  expect_identical(automaticHierarchyCombineConcepts(result), result)
})

test_that("hierarchy planning is canonical across active comparisons and occurrence ranks", {
  original <- hierarchy_comparison_fixture()
  allSelf <- automaticHierarchyCombineConcepts(setActiveComparison(original, "self"))
  secondMatched <- automaticHierarchyCombineConcepts(setOccurrenceMode(setActiveComparison(original, "matched"), 2))
  expect_identical(secondMatched$activeComparison, "matched")
  expect_identical(CohortContrast:::studyOccurrenceMode(secondMatched), "2")
  expect_equal(hierarchy_sorted_patients(secondMatched), hierarchy_sorted_patients(allSelf))
  expect_equal(secondMatched$complementaryMappingTable, allSelf$complementaryMappingTable)
  selected <- subset(secondMatched$data_patients, PERSON_ID == "t1" & CONCEPT_ID == 10 & HERITAGE == "visit_occurrence")
  expect_equal(selected$TIME_TO_EVENT[[1]], -4)
  canonical <- subset(secondMatched$target$data_patients, PERSON_ID == "t1" & CONCEPT_ID == 10 & HERITAGE == "visit_occurrence")
  expect_equal(sort(unlist(canonical$TIME_TO_EVENT)), c(-5, -4, 5, 10))
})

test_that("minor eligibility uses full shared target rather than active target subset", {
  original <- hierarchy_comparison_fixture(childIds = paste0("t", 1:12), subsetTarget = paste0("t", 1:4))
  result <- automaticHierarchyCombineConcepts(setOccurrenceMode(original, 2), allowOnlyMinors = TRUE)
  occurrence <- subset(result$target$data_patients, HERITAGE == "visit_occurrence")
  detail <- subset(result$target$data_patients, HERITAGE == "visit_detail")
  expect_setequal(occurrence$CONCEPT_ID, c(10, 30))
  expect_equal(unique(detail$CONCEPT_ID), 20)
  expect_equal(unique(result$complementaryMappingTable$HERITAGE), "visit_detail")
  expect_identical(result$comparisons$matched$targetIds, paste0("t", 1:4))
  unrestricted <- automaticHierarchyCombineConcepts(original, allowOnlyMinors = FALSE)
  expect_false(any(unrestricted$target$data_patients$CONCEPT_ID == 30))
})

test_that("depth limits and prepared targets use the same domain scoped hierarchy", {
  original <- hierarchy_comparison_fixture(targetOnly = TRUE)
  depthLimited <- automaticHierarchyCombineConcepts(original, minDepthAllowed = 1)
  expect_identical(depthLimited, original)
  mapped <- automaticHierarchyCombineConcepts(setOccurrenceMode(original, 2))
  expect_length(mapped$comparisons, 0)
  expect_null(mapped$activeComparison)
  expect_identical(CohortContrast:::studyOccurrenceMode(mapped), "2")
  expect_false(any(mapped$target$data_patients$CONCEPT_ID == 30))
  expect_equal(nrow(mapped$complementaryMappingTable), 2)
  snapshot <- data.table::copy(original)
  expect_error(automaticHierarchyCombineConcepts(original, minDepthAllowed = -1), "non-negative integer")
  expect_error(automaticHierarchyCombineConcepts(original, allowOnlyMinors = NA), "TRUE or FALSE")
  expect_identical(original, snapshot)
})

test_that("hierarchy depth pruning and abstraction scope retain eligible intermediate parents", {
  original <- hierarchy_comparison_fixture(targetOnly = TRUE)
  root <- subset(original$target$data_patients, CONCEPT_ID == 10 & HERITAGE == "visit_occurrence")
  root$CONCEPT_ID <- 1
  root$CONCEPT_NAME <- "Current root"
  otherLevel <- subset(original$target$data_patients, CONCEPT_ID == 30 & HERITAGE == "visit_occurrence")
  otherLevel$ABSTRACTION_LEVEL <- 1
  original$target$data_patients <- rbind(original$target$data_patients, root, otherLevel)
  original$data_patients <- original$target$data_patients
  original$data_features <- CohortContrast:::targetComparisonFeatures(original$target)
  original$conceptsData$concept_ancestor <- rbind(original$conceptsData$concept_ancestor,
    data.frame(ancestor_concept_id = c(1, 1, 1), descendant_concept_id = c(1, 10, 30),
               min_levels_of_separation = c(0, 1, 2)))
  limited <- automaticHierarchyCombineConcepts(original, minDepthAllowed = 1)
  selected <- subset(limited$target$data_patients, HERITAGE == "visit_occurrence" & ABSTRACTION_LEVEL == -1)
  expect_setequal(selected$CONCEPT_ID, c(1, 10))
  expect_equal(unique(subset(limited$target$data_patients, ABSTRACTION_LEVEL == 1)$CONCEPT_ID), 30)
  expect_equal(unique(limited$complementaryMappingTable$NEW_CONCEPT_ID), 10)
  expect_true(all(limited$complementaryMappingTable$ABSTRACTION_LEVEL == -1))
  unpruned <- automaticHierarchyCombineConcepts(original)
  selected <- subset(unpruned$target$data_patients, HERITAGE == "visit_occurrence" & ABSTRACTION_LEVEL == -1)
  expect_equal(unique(selected$CONCEPT_ID), 1)
})

test_that("comparisonSource dispatch uses retained extraction rather than stale flat records", {
  original <- hierarchy_comparison_fixture()
  flat <- CohortContrast:::comparisonAsLegacy(original, "self")
  flat$comparisonSource <- data.table::copy(flat[c("data_patients", "data_initial", "data_person")])
  flat$comparisonSource$coverage <- list(mode = "full", complete = TRUE)
  flat$data_patients <- subset(flat$data_patients, CONCEPT_ID == 10)
  snapshot <- data.table::copy(flat)
  result <- automaticHierarchyCombineConcepts(flat)
  expect_identical(flat, snapshot)
  expect_true(CohortContrast:::hasComparisonStudy(result))
  expect_equal(result$activeComparison, "default")
  expect_equal(nrow(result$complementaryMappingTable), 2)
  expect_setequal(result$target$data_patients$HERITAGE, c("visit_occurrence", "visit_detail"))
  expect_false(any(result$target$data_patients$CONCEPT_ID == 30))
})

test_that("hierarchy failures are atomic and a nonreducing round stops", {
  original <- hierarchy_comparison_fixture()
  snapshot <- data.table::copy(original)
  local_mocked_bindings(applyConceptMapping = function(data, mappingTable) stop("branch failed"))
  expect_error(automaticHierarchyCombineConcepts(original), "branch failed")
  expect_identical(original, snapshot)
})

test_that("hierarchy progress guard prevents a repeated ineffective mapping", {
  original <- hierarchy_comparison_fixture()
  snapshot <- data.table::copy(original)
  local_mocked_bindings(applyConceptMapping = function(data, mappingTable) data)
  expect_error(automaticHierarchyCombineConcepts(original), "did not reduce")
  expect_identical(original, snapshot)
})
