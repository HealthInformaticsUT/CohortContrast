library(testthat)
library(CohortContrast)

testthat::skip_on_cran()
skip_if_no_integration()

test_that("JSON workflow", {
  pathToResults <<- getwd() #pathToResults = paste(getwd(), "/tests",sep="")

  ################################################################################
  #
  # Database credentials
  #
  ################################################################################
  # GiBleed contains diclofenac eras, whereas the lung example has no members.
  pathToJSON <- system.file(
    "example", "example_json", "diclofenac", package = "CohortContrast", mustWork = TRUE
  )

  db <- DBI::dbConnect(duckdb::duckdb(), dbdir = CDMConnector::eunomiaDir("GiBleed"))

  cdm <- CDMConnector::cdmFromCon(con = db, cdmName = "eunomia", cdmSchema = "main", writeSchema = "main")

  targetTable <- cohortFromJSON(pathToJSON = pathToJSON, cdm = cdm)
  controlTable <- createControlCohortInverse(cdm = cdm, targetTable = targetTable)
  diclofenac_eras <- DBI::dbGetQuery(
    db, paste(
      "SELECT e.person_id, e.drug_era_start_date FROM drug_era e",
      "INNER JOIN observation_period o ON e.person_id = o.person_id",
      "WHERE e.drug_concept_id = 1124300",
      "AND e.drug_era_start_date BETWEEN o.observation_period_start_date AND o.observation_period_end_date"
    )
  )
  expected_starts <- aggregate(drug_era_start_date ~ person_id, diclofenac_eras, min)
  expected_starts <- expected_starts[order(expected_starts$person_id), ]
  actual_target <- targetTable[order(targetTable$subject_id), ]
  expect_equal(nrow(targetTable), 830L)
  expect_equal(as.numeric(actual_target$subject_id), as.numeric(expected_starts$person_id))
  expect_equal(actual_target$cohort_start_date, expected_starts$drug_era_start_date)

  raw_drugs <- DBI::dbGetQuery(
    db, "SELECT person_id, drug_concept_id, drug_exposure_start_date FROM drug_exposure"
  )
  # Independently join raw events to the supplied windows, rather than deriving
  # expected counts from the package's extracted patient table.
  drug_presence <- function(control) {
    windows <- rbind(
      dplyr::mutate(targetTable, cohort_definition_id = 2L),
      dplyr::mutate(control, cohort_definition_id = 1L)
    )
    records <- merge(windows, raw_drugs, by.x = "subject_id", by.y = "person_id")
    records <- records[
      records$drug_exposure_start_date >= records$cohort_start_date &
        records$drug_exposure_start_date <= records$cohort_end_date, ]
    unique(records[c("cohort_definition_id", "subject_id", "drug_concept_id")])
  }
  inverse_presence <- drug_presence(controlTable)

  ################################################################################
  #
  # Run the study
  #
  ################################################################################
  data = CohortContrast(
    cdm = cdm,
    targetTable = targetTable,
    controlTable = controlTable,
    pathToResults =  getwd(),
    domainsIncluded = c("Drug"),
    minEnrichmentRatio = 0,
    maxConcepts = 15, # Number of features to export
    minTargetPrevalence = FALSE, # Fraction used by optional correlation combining
    complementaryMappingTable = NULL, # A table for manual concept_id and concept_name mapping (merge)
    runChi2YTests = FALSE,
    runLogitTests = FALSE,
    createOutputFiles = FALSE,
    numCores = 1)

  expect_equal(length(data$selectedFeatureData$selectedFeatures$CONCEPT_NAME) == 15, TRUE)
  #expect_equal(as.numeric(data$data_features[data$data_features$CONCEPT_NAME == "Diclofenac", 4]) == 830, TRUE)
  expect_equal(nrow(data$data_initial) == nrow(targetTable) + nrow(controlTable), TRUE)
  expect_equal(nrow(data$data_person) == rbind(targetTable, controlTable) %>% dplyr::select(subject_id) %>% dplyr::distinct() %>% nrow(), TRUE)
  expected_presence <- inverse_presence[inverse_presence$drug_concept_id %in% data$data_features$CONCEPT_ID, ]
  expect_equal(nrow(expected_presence), 4838L)
  expect_equal(nrow(data$data_patients), nrow(expected_presence))
  for (cohort in c("target", "control")) {
    cohort_id <- if (cohort == "target") 2L else 1L
    expected_counts <- vapply(data$data_features$CONCEPT_ID, function(concept_id) {
      length(unique(inverse_presence$subject_id[
        inverse_presence$cohort_definition_id == cohort_id & inverse_presence$drug_concept_id == concept_id]))
    }, integer(1))
    count_column <- if (cohort == "target") "TARGET_SUBJECT_COUNT" else "CONTROL_SUBJECT_COUNT"
    expect_equal(as.integer(data$data_features[[count_column]]), unname(expected_counts))
  }
  expected_keys <- paste(ifelse(expected_presence$cohort_definition_id == 2L, "target", "control"),
                         expected_presence$subject_id, expected_presence$drug_concept_id, sep = ":")
  actual_keys <- paste(data$data_patients$COHORT_DEFINITION_ID, data$data_patients$PERSON_ID,
                       data$data_patients$CONCEPT_ID, sep = ":")
  expect_setequal(actual_keys, expected_keys)



  set.seed(20261208)
  controlTable <- createControlCohortMatching(cdm = cdm, targetTable = targetTable, ratio = 5)
  controlTable <- controlTable %>% dplyr::mutate(cohort_end_date = cohort_start_date + 10)
  controlTable <- resolveCohortTableOverlaps(cohortTable = controlTable, cdm = cdm)

  ################################################################################
  #
  # Run the study
  #
  ################################################################################
  data = CohortContrast(
    cdm = cdm,
    targetTable = targetTable,
    controlTable = controlTable,
    pathToResults =getwd(), #paste(getwd(), '/tests/testthat', sep = ''),
    domainsIncluded = c(
      "Drug",
      "Condition",
      "Measurement",
      "Observation",
      "Procedure",
      "Visit",
      "Visit detail"
    ),
    minEnrichmentRatio = 0,
    maxConcepts = FALSE, # Number of features to export
    minTargetPrevalence = FALSE, # Fraction used by optional correlation combining
    complementaryMappingTable = NULL, # A table for manual concept_id and concept_name mapping (merge)
    runChi2YTests = TRUE,
    runLogitTests = TRUE,
    createOutputFiles = FALSE,
    numCores = 1)

  expect_gt(nrow(controlTable), 0L)
  matched_presence <- drug_presence(controlTable)
  diclofenac_row <- which(data$data_features$CONCEPT_ID == 1124300 & data$data_features$ABSTRACTION_LEVEL == -1)
  expect_length(diclofenac_row, 1L)
  counts <- vapply(c(2L, 1L), function(cohort_id) {
    length(unique(matched_presence$subject_id[
      matched_presence$cohort_definition_id == cohort_id & matched_presence$drug_concept_id == 1124300]))
  }, integer(1))
  expect_equal(counts, c(830L, 0L))
  expect_equal(as.integer(data$data_features$TARGET_SUBJECT_COUNT[diclofenac_row]), counts[[1]])
  expect_equal(as.integer(data$data_features$CONTROL_SUBJECT_COUNT[diclofenac_row]), counts[[2]])
  expected_chi2 <- stats::prop.test(rev(counts), c(nrow(controlTable), nrow(targetTable)), correct = TRUE)
  expect_equal(data$data_features$CHI2Y_P_VALUE[[diclofenac_row]], expected_chi2$p.value)
  family_size <- length(unique(data$data_features$CONCEPT_ID[data$data_features$ABSTRACTION_LEVEL == -1]))
  expect_identical(data$data_features$CHI2Y[[diclofenac_row]], expected_chi2$p.value < .05 / family_size)

  # Matching can choose different controls across database versions. Choose a
  # tested drug with all four presence/absence cells nonzero from the raw-event
  # reference, avoiding the separation of target-defining Diclofenac.
  candidate_ids <- sort(intersect(
    unique(matched_presence$drug_concept_id),
    data$data_features$CONCEPT_ID[data$data_features$HERITAGE == "drug_exposure" & data$data_features$ABSTRACTION_LEVEL == -1]
  ))
  reference_counts <- function(concept_id) {
    vapply(c(2L, 1L), function(cohort_id) {
      length(unique(matched_presence$subject_id[
        matched_presence$cohort_definition_id == cohort_id & matched_presence$drug_concept_id == concept_id]))
    }, integer(1))
  }
  eligible <- vapply(candidate_ids, function(concept_id) {
    counts <- reference_counts(concept_id)
    all(counts > 0L & counts < c(nrow(targetTable), nrow(controlTable)))
  }, logical(1))
  expect_gt(sum(eligible), 0L)
  logit_concept_id <- candidate_ids[which(eligible)[[1L]]]
  logit_row <- which(data$data_features$CONCEPT_ID == logit_concept_id & data$data_features$ABSTRACTION_LEVEL == -1)
  expect_length(logit_row, 1L)
  logit_counts <- reference_counts(logit_concept_id)
  expect_equal(as.integer(data$data_features$TARGET_SUBJECT_COUNT[logit_row]), logit_counts[[1]])
  expect_equal(as.integer(data$data_features$CONTROL_SUBJECT_COUNT[logit_row]), logit_counts[[2]])
  model_input <- data.frame(
    target = c(rep(1L, nrow(targetTable)), rep(0L, nrow(controlTable))),
    present = c(rep(1L, logit_counts[[1]]), rep(0L, nrow(targetTable) - logit_counts[[1]]),
                rep(1L, logit_counts[[2]]), rep(0L, nrow(controlTable) - logit_counts[[2]]))
  )
  expected_logit <- stats::glm(target ~ present, data = model_input, family = stats::binomial())
  expect_true(expected_logit$converged)
  expected_logit_p <- summary(expected_logit)$coefficients["present", "Pr(>|z|)"]
  expect_equal(data$data_features$LOGITTEST_P_VALUE[[logit_row]], expected_logit_p, tolerance = 1e-7)
  expect_identical(data$data_features$LOGITTEST[[logit_row]], expected_logit_p < .05 / family_size)

  DBI::dbDisconnect(db)
})
#> Test passed 🥇
