ordinal_occurrence_fixture <- function(unknownTimes = c(NA_real_,Inf)) {
  ids <- paste0("p", seq_len(12L))
  records <- function(people, concept, times, level = -1, heritage = "condition_occurrence") {
    data.frame(PERSON_ID = people, COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
      CONCEPT_NAME = paste("Concept", concept), HERITAGE = heritage, ABSTRACTION_LEVEL = level,
      PREVALENCE = vapply(times, length, integer(1)), TIME_TO_EVENT = I(times))
  }
  target <- rbind(
    records(ids[1:6], 201, list(c(5,-3,5,0), c(1,1), c(2,8), unknownTimes, -10:-1, seq(2,20,2))),
    records("p1", 201, list(c(0,7))),
    records(ids, 202, rep(list(c(7,7)), 12L)),
    records(ids, 203, c(rep(list(c(0,4)), 8L), rep(list(0), 4L))),
    records("p1", 201, list(c(-100,-50)), level = 1),
    records("p1", 201, list(c(100,300)), heritage = "procedure_occurrence"))
  control <- rbind(
    records(ids[1:5], 201, list(c(-8,4,4), 1, 9, unknownTimes, 2)),
    records(ids, 202, rep(list(c(1,1)), 12L)),
    records("p1", 201, list(c(20,30)), level = 1),
    records("p1", 201, list(c(700,900)), heritage = "procedure_occurrence"))
  initial <- data.frame(SUBJECT_ID = ids, COHORT_DEFINITION_ID = "target",
    COHORT_START_DATE = as.Date("2020-01-01"), COHORT_END_DATE = as.Date("2021-01-01"))
  people <- data.frame(PERSON_ID = ids, YEAR_OF_BIRTH = 1960:1971,
    GENDER_CONCEPT_ID = rep(c(8507,8532), 6L))
  raw <- list(data_patients = target, data_initial = initial, data_person = people,
    data_features = CohortContrast:::comparisonConceptKeys(target),
    config = list(complName = "OrdinalReview", patientLevelData = TRUE, topK = FALSE,
      prevalenceCutOff = 0, runChi2YTests = TRUE, runLogitTests = TRUE),
    complementaryMappingTable = CohortContrast:::emptyComplementaryMappingTable())
  prepared <- CohortContrast:::initializeTargetStudy(raw)
  comparator <- list(data_patients = control, data_initial = initial, data_person = people)
  list(study = addComparison(prepared, "overlap", comparatorData = comparator),
       target = prepared, comparator = comparator)
}

ordinal_feature <- function(data, concept, level = -1, heritage = "condition_occurrence") {
  features <- getDataFeatures(data)
  features[features$CONCEPT_ID == concept & features$ABSTRACTION_LEVEL == level &
    features$HERITAGE == heritage, , drop = FALSE]
}

ordinal_patient <- function(data, role, person, concept, level = -1, heritage = "condition_occurrence") {
  rows <- data$data_patients
  rows[rows$COHORT_DEFINITION_ID == role & rows$PERSON_ID == person & rows$CONCEPT_ID == concept &
    rows$ABSTRACTION_LEVEL == level & rows$HERITAGE == heritage, , drop = FALSE]
}

# JSON-backed list columns may carry AsIs and represent []/null with different
# R storage types. Compare the numeric event vectors, retaining NULL distinctly.
ordinal_event_values <- function(frame) {
  if ("TIME_TO_EVENT" %in% names(frame)) {
    frame$TIME_TO_EVENT <- lapply(frame$TIME_TO_EVENT, function(times) {
      if (is.null(times)) NULL else as.numeric(unlist(times, use.names = FALSE))
    })
  }
  frame
}

test_that("ordinal views rank unique finite timings within each population and concept key", {
  study <- ordinal_occurrence_fixture()$study
  snapshot <- data.table::copy(study)
  second <- setOccurrenceMode(study, 2L)
  expect_identical(study, snapshot)
  expect_identical(second$target$data_patients, study$target$data_patients)
  expect_identical(second$comparisons$overlap$control$data_patients,
    study$comparisons$overlap$control$data_patients)
  cases <- list(list("target","p1",201,-1,"condition_occurrence",0),
    list("control","p1",201,-1,"condition_occurrence",4),
    list("target","p1",201,1,"condition_occurrence",-50),
    list("control","p1",201,1,"condition_occurrence",30),
    list("target","p1",201,-1,"procedure_occurrence",300))
  for (case in cases) {
    row <- do.call(ordinal_patient, c(list(data = second), stats::setNames(case[1:5],
      c("role","person","concept","level","heritage"))))
    expect_equal(nrow(row), 1L)
    expect_equal(row$TIME_TO_EVENT[[1L]], case[[6L]])
    expect_equal(row$PREVALENCE, 1)
  }
  expect_equal(nrow(ordinal_patient(second,"target","p2",201)), 0L)
  expect_equal(nrow(ordinal_patient(second,"target","p4",201)), 0L)
  expect_equal(nrow(second$data_initial), nrow(study$data_initial))
  feature <- ordinal_feature(second, 201)
  expect_equal(feature$TARGET_SUBJECT_COUNT, 4L)
  expect_equal(feature$CONTROL_SUBJECT_COUNT, 1L)
  expect_equal(feature$TARGET_SUBJECT_PREVALENCE, 4/12)
  expect_equal(feature$CONTROL_SUBJECT_PREVALENCE, 1/12)
  expect_equal(sort(feature$TIME_TO_EVENT[[1L]]), c(-9,0,4,8))
  absent <- ordinal_feature(second, 202)
  expect_equal(nrow(absent), 1L)
  expect_equal(absent$TARGET_SUBJECT_COUNT, 0L)
  expect_equal(absent$CONTROL_SUBJECT_COUNT, 0L)
  expect_equal(absent$TARGET_SUBJECT_PREVALENCE, 0)
  expect_equal(absent$CONTROL_SUBJECT_PREVALENCE, 0)
  expect_true(is.na(absent$CHI2Y_P_VALUE))
  expect_false(absent$CHI2Y)
  expect_length(absent$TIME_TO_EVENT[[1L]], 0L)
  expect_true(all(getDataFeatures(second)$OCCURRENCE == 2L))
  tenth <- setOccurrenceMode(study, 10L)
  expect_equal(ordinal_feature(tenth, 201)$TARGET_SUBJECT_COUNT, 2L)
  expect_equal(ordinal_feature(tenth, 201)$CONTROL_SUBJECT_COUNT, 0L)
  expect_equal(sort(ordinal_feature(tenth, 201)$TIME_TO_EVENT[[1L]]), c(-1,20))
  expect_equal(nrow(getDataFeatures(tenth)), nrow(getDataFeatures(study)))
  first <- setOccurrenceMode(study, 1L)
  unknown <- ordinal_patient(first,"target","p4",201)
  expect_equal(unknown$PREVALENCE, 1)
  expect_true(is.na(unknown$TIME_TO_EVENT[[1L]]))
})

test_that("ordinal statistics use full cohort denominators and the retained test family", {
  study <- ordinal_occurrence_fixture()$study
  tested <- study$comparisons$overlap$testedConcepts
  extra <- data.frame(CONCEPT_ID = 10000 + seq_len(1000L - sum(tested$ABSTRACTION_LEVEL == -1)),
    CONCEPT_NAME = "Previously tested concept", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  study$comparisons$overlap$testedConcepts <- rbind(tested, extra)
  first <- setOccurrenceMode(study, 1L)
  second <- setOccurrenceMode(first, 2L)
  row <- ordinal_feature(second, 203)
  expected <- suppressWarnings(stats::prop.test(c(8,0), c(12,12), correct = TRUE)$p.value)
  expect_equal(row$CHI2Y_P_VALUE, expected)
  expect_false(isTRUE(all.equal(row$CHI2Y_P_VALUE, ordinal_feature(first, 203)$CHI2Y_P_VALUE)))
  expect_true(expected < 0.05 / sum(tested$ABSTRACTION_LEVEL == -1))
  expect_true(expected >= 0.05 / 1000)
  expect_false(row$CHI2Y)
  # Fit independent binary patient outcomes rather than reusing the package's
  # count-table implementation of the logistic Wald test.
  outcomes <- c(rep(1,4), rep(0,8), 1, rep(0,11))
  population <- factor(rep(c("target","control"), each = 12L))
  fit <- stats::glm(outcomes ~ population, family = stats::binomial())
  expectedLogit <- summary(fit)$coefficients["populationtarget", "Pr(>|z|)"]
  expect_equal(ordinal_feature(second,201)$LOGITTEST_P_VALUE, expectedLogit, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(ordinal_feature(second,201)$LOGITTEST_P_VALUE,
    ordinal_feature(first,201)$LOGITTEST_P_VALUE)))
  expect_true(203 %in% first$comparisons$overlap$selectedFeatureData$selectedFeatures$CONCEPT_ID)
  expect_false(203 %in% second$comparisons$overlap$selectedFeatureData$selectedFeatures$CONCEPT_ID)
  expect_identical(second$comparisons$overlap$testedConcepts, study$comparisons$overlap$testedConcepts)
  removed <- removeConcepts(second, 202, "Preserve the original ordinal testing family")
  again <- setOccurrenceMode(removed, 2L)
  expect_equal(ordinal_feature(again, 203)$CHI2Y_P_VALUE, expected)
  expect_false(ordinal_feature(again, 203)$CHI2Y)
  restored <- setOccurrenceMode(second, NA)
  columns <- setdiff(names(getDataFeatures(study)), "OCCURRENCE")
  actual <- getDataFeatures(restored)[columns]
  expectedAll <- getDataFeatures(study)[columns]
  expect_equal(ordinal_event_values(actual), ordinal_event_values(expectedAll))
})

test_that("ordinal queries retain concept identity and explicit target subsets", {
  fixture <- ordinal_occurrence_fixture()
  study <- addComparison(fixture$target, "subset", comparatorData = fixture$comparator,
    targetIds = c("p1","p2","p7"))
  snapshot <- data.table::copy(study)
  stacked <- getDataFeatures(study, occurrence = c(NA,1L,2L,10L))
  expect_identical(study, snapshot)
  expect_equal(nrow(stacked), 4L * nrow(getDataFeatures(study)))
  expect_setequal(unique(stacked$OCCURRENCE), c(NA_integer_,1L,2L,10L))
  expect_setequal(unique(stacked$CONCEPT_ID), unique(getDataFeatures(study)$CONCEPT_ID))
  key <- paste(stacked$comparison, stacked$CONCEPT_ID, stacked$ABSTRACTION_LEVEL,
    stacked$HERITAGE, stacked$OCCURRENCE)
  expect_false(anyDuplicated(key) > 0L)
  second <- setOccurrenceMode(study, "2")
  expect_equal(ordinal_feature(second,201)$TARGET_SUBJECT_COUNT, 1L)
  expect_equal(ordinal_feature(second,201)$TARGET_SUBJECT_PREVALENCE, 1/3)
  expect_equal(ordinal_feature(second,201)$CONTROL_SUBJECT_PREVALENCE, 1/12)
  expect_setequal(second$data_initial$SUBJECT_ID[second$data_initial$COHORT_DEFINITION_ID == "target"],
    c("p1","p2","p7"))
  both <- addComparison(study, "full", comparatorData = fixture$comparator)
  wide <- getDataFeatures(both, comparison = c("subset","full"), format = "wide", occurrence = c(NA,2L))
  expect_setequal(unique(wide$OCCURRENCE), c(NA_integer_,2L))
  expect_equal(nrow(wide), 2L * nrow(getDataFeatures(study)))
  row <- wide[wide$CONCEPT_ID == 201 & wide$ABSTRACTION_LEVEL == -1 &
    wide$HERITAGE == "condition_occurrence" & !is.na(wide$OCCURRENCE) & wide$OCCURRENCE == 2L, , drop = FALSE]
  expect_equal(row$subset__TARGET_SUBJECT_COUNT, 1L)
  expect_equal(row$full__TARGET_SUBJECT_COUNT, 4L)
  expect_error(setOccurrenceMode(study, 11L), "10|[Oo]ccurrence|mode")
  expect_error(setOccurrenceMode(study, 2.5), "integer|[Oo]ccurrence|mode")
})

test_that("mapping ranks merged raw evidence and exclusions apply to every occurrence", {
  study <- ordinal_occurrence_fixture()$study
  mapping <- data.frame(CONCEPT_ID = c(201,202), ABSTRACTION_LEVEL = -1,
    NEW_CONCEPT_ID = -777, NEW_CONCEPT_NAME = "Combined retained events")
  before <- setOccurrenceMode(applyConceptMapping(study, mapping), 2L)
  after <- applyConceptMapping(setOccurrenceMode(study, 2L), mapping)
  expect_equal(getDataFeatures(after), getDataFeatures(before))
  expect_equal(after$target$data_patients, before$target$data_patients, ignore_attr = TRUE)
  mapped <- ordinal_patient(after,"target","p2",-777)
  expect_equal(mapped$TIME_TO_EVENT[[1L]], 7)
  raw <- subset(after$target$data_patients, PERSON_ID == "p2" & CONCEPT_ID == -777)
  expect_equal(sort(unique(unlist(raw$TIME_TO_EVENT))), c(1,7))
  expect_equal(ordinal_feature(after,-777)$TARGET_SUBJECT_COUNT, 5L)
  expect_equal(ordinal_feature(after,-777)$CONTROL_SUBJECT_COUNT, 3L)
  removed <- removeConcepts(after, -777, "Exclude the merged concept from every occurrence")
  for (mode in list(NA,1L,2L,10L)) {
    selected <- setOccurrenceMode(removed, mode)
    expect_false(-777 %in% getDataFeatures(selected)$CONCEPT_ID)
    expect_false(-777 %in% selected$target$data_patients$CONCEPT_ID)
    expect_false(-777 %in% selected$comparisons$overlap$control$data_patients$CONCEPT_ID)
  }
})

test_that("ordinal modes support new comparisons, target-only data and exact patient roundtrips", {
  # NA timing roundtrips exactly through JSON-backed Parquet timing lists.
  fixture <- ordinal_occurrence_fixture(unknownTimes = NA_real_)
  target <- setOccurrenceMode(fixture$target, 10L)
  expect_equal(ordinal_feature(target,201)$TARGET_SUBJECT_COUNT, 2L)
  expect_equal(ordinal_feature(target,202)$TARGET_SUBJECT_COUNT, 0L)
  study <- addComparison(setOccurrenceMode(fixture$study, 2L), "another",
    comparatorData = fixture$comparator, targetIds = c("p1","p2","p7"))
  expect_true(all(getDataFeatures(study, c("overlap","another"))$OCCURRENCE == 2L))
  expect_equal(ordinal_feature(study,201)$TARGET_SUBJECT_PREVALENCE, 1/3)
  path <- tempfile("cc-ordinal-roundtrip-")
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(study, path)
  loaded <- loadCohortContrastStudy(basename(path), dirname(path))
  expect_equal(ordinal_event_values(getDataFeatures(loaded, c("overlap","another"))),
    ordinal_event_values(getDataFeatures(study, c("overlap","another"))))
  expect_identical(loaded$comparisons$another$targetIds, c("p1","p2","p7"))
  restored <- setOccurrenceMode(loaded, NA)
  original <- setOccurrenceMode(study, NA)
  expect_equal(ordinal_event_values(getDataFeatures(restored, c("overlap","another"))),
    ordinal_event_values(getDataFeatures(original, c("overlap","another"))))
  expect_equal(ordinal_event_values(restored$target$data_patients),
    ordinal_event_values(fixture$study$target$data_patients))
  targetPath <- tempfile("cc-target-ordinal-roundtrip-")
  on.exit(unlink(targetPath, recursive = TRUE), add = TRUE)
  saveCohortContrastStudy(target, targetPath)
  loadedTarget <- loadCohortContrastStudy(basename(targetPath), dirname(targetPath))
  expect_true(all(getDataFeatures(loadedTarget)$OCCURRENCE == 10L))
  expect_equal(ordinal_feature(loadedTarget,201)$TARGET_SUBJECT_COUNT, 2L)
  expect_equal(loadedTarget$data_patients$TIME_TO_EVENT, target$data_patients$TIME_TO_EVENT)
  expect_equal(ordinal_event_values(setOccurrenceMode(loadedTarget, NA)$target$data_patients),
    ordinal_event_values(fixture$target$target$data_patients))
})

test_that("global concept decisions retain their occurrence context in aggregate logs", {
  fixture <- comparison_fixture()
  study <- setOccurrenceMode(addComparison(fixture$target, "self", comparatorData = fixture$self), 2)
  removed <- removeConcepts(study, 101, "Excluded after the second-occurrence comparison", sourceComparison = "self")
  expect_identical(removed$concept_log$OCCURRENCE, 2L)
  safe <- CohortContrast:::summaryConceptLog(removed$concept_log)
  expect_identical(safe$OCCURRENCE, 2L)
  expect_false("evidence" %in% names(safe))
  expect_false(101 %in% getDataFeatures(removed, occurrence = c(NA,1,2,10))$CONCEPT_ID)
})
