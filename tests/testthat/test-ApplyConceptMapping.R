mapping_fixture <- function() {
  rows <- list()
  add <- function(ids, concept, domain = "condition_occurrence", level = -1) {
    cohort <- ifelse(substr(ids, 1, 1) == "t", "target", "control")
    rows[[length(rows) + 1L]] <<- data.frame(
      COHORT_DEFINITION_ID = cohort, PERSON_ID = ids, CONCEPT_ID = concept,
      CONCEPT_NAME = paste("Concept", concept), HERITAGE = domain,
      ABSTRACTION_LEVEL = level, PREVALENCE = 2,
      TIME_TO_EVENT = I(lapply(cohort, function(x) if (x == "target") c(-2, 3) else c(999, 1000)))
    )
  }
  add(c(paste0("t", 1:8), paste0("c", 1:4)), 1)
  add(c(paste0("t", 5:12), paste0("c", 3:6)), 2, "procedure_occurrence")
  add(c("t2", "c7"), 10, "observation")
  add(c("t15", "c15"), 50)
  add("t1", 1, level = 1)
  patients <- do.call(rbind, rows)
  features <- unique(patients[c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")])
  features$CHI2Y <- features$LOGITTEST <- FALSE
  features$CHI2Y_P_VALUE <- features$LOGITTEST_P_VALUE <- 1
  structure(list(
    data_patients = data.table::as.data.table(patients),
    data_initial = data.frame(SUBJECT_ID = c(paste0("t", 1:20), paste0("c", 1:20)),
                               COHORT_DEFINITION_ID = rep(c("target", "control"), each = 20)),
    data_features = features, data_person = data.frame(), conceptsData = NULL,
    complementaryMappingTable = data.frame(CONCEPT_ID = 99, CONCEPT_NAME = "Earlier source",
      NEW_CONCEPT_ID = 1, NEW_CONCEPT_NAME = "Concept 1", ABSTRACTION_LEVEL = -1, TYPE = "hierarchy"),
    config = list(runChi2YTests = TRUE, runLogitTests = TRUE, topK = FALSE, prevalenceCutOff = 0),
    selectedFeatureData = list(selectedFeatureIds = c(1, 2, 10, 50)),
    trajectoryDataList = list(selectedFeatureIds = c(1, 2, 10, 50))
  ), class = "CohortContrastObject")
}

mapping_table <- function(from = c(1, 2), to = c(10, 10), name = rep("Merged condition", length(from))) {
  data.frame(CONCEPT_ID = from, NEW_CONCEPT_ID = to, NEW_CONCEPT_NAME = name)
}

test_that("mapping merges patient presence, refreshes statistics and preserves the input", {
  original <- mapping_fixture()
  snapshot <- data.table::copy(original)
  result <- applyConceptMapping(original, mapping_table())
  expect_identical(original, snapshot)
  expect_s3_class(result, "CohortContrastObject")
  merged <- subset(result$data_features, CONCEPT_ID == 10 & ABSTRACTION_LEVEL == -1)
  expect_equal(merged$TARGET_SUBJECT_COUNT, 12)
  expect_equal(merged$CONTROL_SUBJECT_COUNT, 7)
  expect_equal(merged$TARGET_SUBJECT_PREVALENCE, .6)
  expect_equal(merged$PREVALENCE_DIFFERENCE_RATIO, 12/7)
  expect_equal(merged$HERITAGE, "observation")
  expect_false(any(unlist(merged$TIME_TO_EVENT) >= 999))
  patient <- subset(result$data_patients, PERSON_ID == "t5" & CONCEPT_ID == 10)
  expect_equal(patient$PREVALENCE, 4)
  expect_equal(patient$TIME_TO_EVENT[[1]], c(-2, -2, 3, 3))
  expect_type(result$data_patients$PERSON_ID, "character")
  expect_equal(subset(result$data_patients, CONCEPT_ID == 50),
               as.data.frame(subset(snapshot$data_patients, CONCEPT_ID == 50)), ignore_attr = TRUE)
  expect_equal(subset(result$data_patients, ABSTRACTION_LEVEL == 1),
               as.data.frame(subset(snapshot$data_patients, ABSTRACTION_LEVEL == 1)), ignore_attr = TRUE)
  expected_chi <- suppressWarnings(stats::prop.test(c(12, 7), c(20, 20), correct = TRUE)$p.value)
  expected_glm <- stats::glm(target ~ present, family = stats::binomial,
                             data = data.frame(target = c(1,0,1,0), present = c(1,1,0,0)),
                             weights = c(12,7,8,13))
  expect_equal(merged$CHI2Y_P_VALUE, expected_chi)
  expect_equal(merged$LOGITTEST_P_VALUE, summary(expected_glm)$coefficients[2,4], tolerance = 1e-6)
  expect_equal(merged$CHI2Y, expected_chi < .05/2)
  expect_false(any(result$selectedFeatureData$selectedFeatureIds %in% c(1,2)))
  expect_identical(result$selectedFeatureData, result$trajectoryDataList)
  history <- result$complementaryMappingTable
  expect_equal(history$NEW_CONCEPT_ID[history$CONCEPT_ID == 99], 10)
  expect_equal(history$NEW_CONCEPT_NAME[history$CONCEPT_ID == 99], "Merged condition")
})

test_that("successive mappings, chains and new IDs preserve provenance and settings", {
  original <- mapping_fixture()
  original$config$runChi2YTests <- original$config$runLogitTests <- FALSE
  original$complementaryMappingTable[] <- lapply(original$complementaryMappingTable, as.character)
  original$complementaryMappingTable$NEW_CONCEPT_NAME <- factor(original$complementaryMappingTable$NEW_CONCEPT_NAME)
  chain <- mapping_table(c(1,2,100), c(100,100,-7), c("Intermediate","Intermediate","Final"))
  result <- applyConceptMapping(original, chain)
  expect_true(all(c(-7,10,50) %in% result$data_features$CONCEPT_ID))
  expect_false(any(result$data_features$CHI2Y | result$data_features$LOGITTEST))
  expect_true(-7 %in% result$selectedFeatureData$selectedFeatureIds)
  again <- applyConceptMapping(result, mapping_table(-7, -8, "Second round"))
  expect_true(all(subset(again$complementaryMappingTable, CONCEPT_ID %in% c(99,1,2,-7))$NEW_CONCEPT_ID == -8))
  expect_true(all(subset(again$complementaryMappingTable, CONCEPT_ID %in% c(99,1,2,-7))$NEW_CONCEPT_NAME == "Second round"))
  separated <- original
  separated$config$runLogitTests <- TRUE
  separated$data_patients <- separated$data_patients[!(COHORT_DEFINITION_ID == "control" & CONCEPT_ID %in% c(1,2))]
  result <- applyConceptMapping(separated, mapping_table(to = c(-7,-7)))
  expect_true(is.na(subset(result$data_features, CONCEPT_ID == -7)$LOGITTEST_P_VALUE))
  expect_false(subset(result$data_features, CONCEPT_ID == -7)$LOGITTEST)
})

test_that("ambiguous mappings fail and absent sources are reported", {
  original <- mapping_fixture()
  expect_error(applyConceptMapping(original, mapping_table(c(1,1),c(10,20))), "conflicting")
  expect_error(applyConceptMapping(original, mapping_table(c(1,2),c(2,1),c("Concept 2","Concept 1"))), "cycle")
  expect_error(applyConceptMapping(original, mapping_table(1, -7, "Concept 50")), "more than one concept ID")
  expect_error(applyConceptMapping(original, mapping_table(12345, -7, "Absent")), "None of the mapping source")
  expect_error(applyConceptMapping(original, mapping_table(1.5, -7, "Invalid")), "whole numbers")
  expect_error(applyConceptMapping(structure(list(), class = "CohortContrastSummary"), mapping_table()), "patient records")
  expect_warning(result <- applyConceptMapping(original, mapping_table(c(1,12345), c(10,10))), "Ignoring mapping source")
  expect_true(10 %in% result$data_features$CONCEPT_ID)
  missing_patient <- mapping_fixture()
  missing_patient$data_initial <- missing_patient$data_initial[-1,]
  expect_error(applyConceptMapping(missing_patient, mapping_table()), "absent from data_initial")
})

initial_mapping <- function(data, mapping) {
  applyAbstractionMappings(data, cdm = NULL, complementaryMappingTable = mapping,
                           getAllAbstractions = FALSE, maximumAbstractionLevel = 0,
                           numCores = 1)
}

test_that("initial mappings share record merges and provenance without running the screen", {
  original <- mapping_fixture()
  original$data_patients <- as.data.frame(original$data_patients)
  ids <- setNames(2^40 + seq_len(nrow(original$data_initial)), original$data_initial$SUBJECT_ID)
  original$data_patients$PERSON_ID <- unname(ids[original$data_patients$PERSON_ID])
  original$data_initial$SUBJECT_ID <- unname(ids[original$data_initial$SUBJECT_ID])
  original$data_patients$COHORT_DEFINITION_ID <- ifelse(original$data_patients$COHORT_DEFINITION_ID == "target", 2L, 1L)
  original$data_initial$COHORT_DEFINITION_ID <- ifelse(original$data_initial$COHORT_DEFINITION_ID == "target", 2L, 1L)
  mapping <- mapping_table(c(1, 2, 1), c(10, 10, 100), c("Merged", "Merged", "Level one"))
  mapping$ABSTRACTION_LEVEL <- c(-1, -1, 1)
  names(mapping) <- tolower(names(mapping))
  before <- data.table::copy(original)
  initial <- initial_mapping(original, mapping)
  remapped <- applyConceptMapping(original, mapping)
  expect_identical(original, before)
  expect_identical(initial$data_features, original$data_features)
  expect_identical(initial$selectedFeatureData, original$selectedFeatureData)
  expect_type(initial$data_patients$COHORT_DEFINITION_ID, "integer")
  expect_setequal(initial$data_patients$PERSON_ID, original$data_patients$PERSON_ID)
  initial$data_patients$COHORT_DEFINITION_ID <- ifelse(initial$data_patients$COHORT_DEFINITION_ID == 2, "target", "control")
  sort_records <- function(x) x[order(x$ABSTRACTION_LEVEL, x$CONCEPT_ID, x$COHORT_DEFINITION_ID, x$PERSON_ID), ]
  expect_equal(sort_records(initial$data_patients), sort_records(remapped$data_patients), ignore_attr = TRUE)
  expect_equal(initial$complementaryMappingTable, remapped$complementaryMappingTable)
  expect_equal(subset(initial$data_patients, CONCEPT_ID == 10 & PERSON_ID == ids[["t5"]])$PREVALENCE, 4)
  expect_true(all(subset(initial$data_patients, CONCEPT_ID == 10)$HERITAGE == "observation"))
  expect_true(all(subset(initial$data_patients, ABSTRACTION_LEVEL == 1)$CONCEPT_ID == 100))
  expect_true(50 %in% initial$data_patients$CONCEPT_ID)
})

test_that("initial and later mappings reject the same invalid mappings and levels", {
  original <- mapping_fixture()
  invalid <- list(
    list(mapping_table(c(1, 1), c(10, 20)), "conflicting"),
    list(mapping_table(c(1, 2), c(2, 1), c("Concept 2", "Concept 1")), "cycle"),
    list(mapping_table(1, -7, "Concept 50"), "more than one concept ID"),
    list(mapping_table(1.5, -7, "Invalid"), "whole numbers"),
    list(data.frame(CONCEPT_ID = 1), "missing"),
    list(FALSE, "data frame")
  )
  absent_level <- mapping_table(1, 100, "Absent level")
  absent_level$ABSTRACTION_LEVEL <- 2
  invalid[[length(invalid) + 1]] <- list(absent_level, "None of the mapping source")
  for (case in invalid) {
    expect_error(initial_mapping(original, case[[1]]), case[[2]])
    expect_error(applyConceptMapping(original, case[[1]]), case[[2]])
  }
  chain <- mapping_table(c(1, 2, 100), c(100, 100, -7), c("Intermediate", "Intermediate", "Final"))
  expect_equal(initial_mapping(original, chain)$data_patients,
               applyConceptMapping(original, chain)$data_patients)
})

test_that("valid empty mappings are no-ops while malformed empty tables fail", {
  original <- mapping_fixture()
  empty <- mapping_table()[0, ]
  expect_identical(initial_mapping(original, NULL), original)
  expect_identical(initial_mapping(original, empty), original)
  expect_identical(applyConceptMapping(original, empty), original)
  expect_error(initial_mapping(original, data.frame()), "missing")
  expect_error(applyConceptMapping(original, data.frame()), "missing")
  expect_error(applyConceptMapping(original, NULL), "data frame")
})

test_that("custom mappings resolve concepts after generated abstraction levels", {
  # Run the real generation and merging steps in-process, without cluster sockets.
  local_mocked_bindings(makeCluster = function(...) NULL, stopCluster = function(...) NULL,
                        .package = "parallel")
  local_mocked_bindings(registerDoParallel = function(...) foreach::registerDoSEQ(),
                        .package = "doParallel")
  original <- mapping_fixture()
  original$data_patients <- as.data.frame(subset(original$data_patients, ABSTRACTION_LEVEL == -1))
  original$data_patients$PERSON_ID <- match(original$data_patients$PERSON_ID,
                                           original$data_initial$SUBJECT_ID) + 2^40
  original$conceptsData <- list(
    concept_ancestor = data.frame(ancestor_concept_id = c(100, 100, 100),
      descendant_concept_id = c(1, 2, 100), max_levels_of_separation = c(1, 1, 0)),
    concept = data.frame(concept_id = c(1, 2, 100),
      concept_name = c("Concept 1", "Concept 2", "Parent"), invalid_reason = NA_character_)
  )
  mapping <- mapping_table(100, -10, "Custom parent")
  mapping$ABSTRACTION_LEVEL <- 0
  result <- applyAbstractionMappings(original, original$conceptsData, mapping, TRUE, 1, 1)
  expect_true(any(result$data_patients$CONCEPT_ID == -10 & result$data_patients$ABSTRACTION_LEVEL == 0))
  expect_true(all(result$data_patients$PERSON_ID > .Machine$integer.max))
  expect_false(any(result$data_patients$ABSTRACTION_LEVEL == 1)) # empty generated mapping
  expect_equal(subset(result$complementaryMappingTable, CONCEPT_ID == 100)$NEW_CONCEPT_ID, -10)
})

test_that("unrelated preexisting duplicate names do not block mappings", {
  original <- mapping_fixture()
  duplicate <- as.data.frame(subset(original$data_patients, CONCEPT_ID == 50))
  duplicate$CONCEPT_ID <- 60
  original$data_patients <- dplyr::bind_rows(as.data.frame(original$data_patients), duplicate)
  for (apply_mapping in list(initial_mapping, applyConceptMapping)) {
    result <- apply_mapping(original, mapping_table())
    expect_setequal(subset(result$data_patients, CONCEPT_NAME == "Concept 50")$CONCEPT_ID,
                    c(50, 60))
    expect_error(apply_mapping(original, mapping_table(1, -7, "Concept 50")),
                 "more than one concept ID")
    reduced <- apply_mapping(original, mapping_table(60, 50, "Concept 50"))
    expect_equal(unique(subset(reduced$data_patients, CONCEPT_NAME == "Concept 50")$CONCEPT_ID), 50)
  }
})
