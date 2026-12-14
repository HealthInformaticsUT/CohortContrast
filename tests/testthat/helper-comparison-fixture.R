comparison_fixture <- function() {
  records <- function(ids, concept, domain = "condition_occurrence") {
    data.frame(PERSON_ID = ids, COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
      CONCEPT_NAME = paste("Concept", concept), HERITAGE = domain, ABSTRACTION_LEVEL = -1,
      PREVALENCE = 2, TIME_TO_EVENT = I(lapply(ids, function(id) if (startsWith(id, "t")) c(0, 3) else c(999, 1000))))
  }
  cohort <- function(prefix) data.frame(SUBJECT_ID = paste0(prefix, 1:20),
    COHORT_DEFINITION_ID = "target", COHORT_START_DATE = as.Date("2020-01-01"),
    COHORT_END_DATE = as.Date("2021-01-01"))
  people <- function(prefix) data.frame(PERSON_ID = paste0(prefix, 1:20),
    YEAR_OF_BIRTH = 1960:1979, GENDER_CONCEPT_ID = rep(c(8507, 8532), 10))
  patients <- rbind(records(paste0("t", 1:10), 101),
                    records(paste0("t", 5:15), 102, "procedure_occurrence"), records("t20", 103))
  config <- list(complName = "Comparisons", patientLevelData = TRUE, domainsIncluded = c("Condition", "Procedure"),
    runChi2YTests = TRUE, runLogitTests = TRUE, topK = FALSE, prevalenceCutOff = 0)
  raw <- structure(list(data_patients = patients, data_initial = cohort("t"), data_person = people("t"),
    data_features = unique(patients[c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")]),
    config = config, complementaryMappingTable = CohortContrast:::emptyComplementaryMappingTable(),
    coverage = list(mode = "full", complete = TRUE)), class = "CohortContrastObject")
  list(target = CohortContrast:::initializeTargetStudy(raw),
    self = list(data_patients = rbind(records(paste0("c", 1:2), 101), records(paste0("c", 1:10), 102, "procedure_occurrence")),
      data_initial = cohort("c"), data_person = people("c")),
    matched = list(data_patients = rbind(records(paste0("m", 1:10), 101), records(paste0("m", 15:18), 102, "procedure_occurrence")),
      data_initial = cohort("m"), data_person = people("m")))
}
