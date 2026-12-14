# Occurrence selection is a reversible view over retained patient evidence.
occurrence_mode_fixture <- function() {
  fixture <- comparison_fixture()
  target <- fixture$target
  rows <- target$target$data_patients
  first <- which(rows$PERSON_ID == "t1" & rows$CONCEPT_ID == 101)
  rows$TIME_TO_EVENT[[first]] <- c(-2, 4, 4)
  rows$PREVALENCE[first] <- 3
  duplicate <- rows[first, , drop = FALSE]
  duplicate$TIME_TO_EVENT <- I(list(c(-9, 9)))
  duplicate$PREVALENCE <- 2
  missing <- which(rows$PERSON_ID == "t2" & rows$CONCEPT_ID == 101)
  rows$TIME_TO_EVENT[[missing]] <- c(NA_real_, Inf)
  for (concept in c(101,102)) {
    i <- which(rows$PERSON_ID == "t5" & rows$CONCEPT_ID == concept)
    rows$TIME_TO_EVENT[[i]] <- if (concept == 101) c(-4,4) else c(-7,7)
  }
  level <- rows[first, , drop = FALSE]
  level$ABSTRACTION_LEVEL <- 1
  level$TIME_TO_EVENT <- I(list(c(-20,20)))
  heritage <- rows[first, , drop = FALSE]
  heritage$HERITAGE <- "observation"
  heritage$TIME_TO_EVENT <- I(list(c(-30,30)))
  target$target$data_patients <- rbind(rows, duplicate, level, heritage)
  target$data_patients <- target$target$data_patients
  control <- fixture$self
  for (component in c("data_patients", "data_initial", "data_person")) {
    column <- if (component == "data_initial") "SUBJECT_ID" else "PERSON_ID"
    control[[component]][[column]] <- sub("^c", "t", control[[component]][[column]])
  }
  i <- which(control$data_patients$PERSON_ID == "t1" & control$data_patients$CONCEPT_ID == 101)
  control$data_patients$TIME_TO_EVENT[[i]] <- c(7,-3,-3)
  control$data_patients$PREVALENCE[i] <- 3
  list(study = addComparison(target, "overlap", comparatorData = control),
       target = target, other = fixture$matched)
}

occurrence_mode_row <- function(data, cohort, person, concept, level = -1, heritage = "condition_occurrence") {
  rows <- as.data.frame(data$data_patients)
  rows[rows$COHORT_DEFINITION_ID == cohort & rows$PERSON_ID == person &
    rows$CONCEPT_ID == concept & rows$ABSTRACTION_LEVEL == level & rows$HERITAGE == heritage, , drop = FALSE]
}

test_that("first mode selects per population, patient and full concept key without losing raw evidence", {
  study <- occurrence_mode_fixture()$study
  snapshot <- data.table::copy(study)
  first <- setOccurrenceMode(study, "first")
  expect_identical(study, snapshot)
  expect_identical(first$occurrenceMode, "first")
  expect_identical(first$target$data_patients, snapshot$target$data_patients)
  expect_identical(first$comparisons$overlap$control$data_patients, snapshot$comparisons$overlap$control$data_patients)
  expected <- list(
    list("target", "t1", 101, -1, "condition_occurrence", -9),
    list("control", "t1", 101, -1, "condition_occurrence", -3),
    list("target", "t1", 101, 1, "condition_occurrence", -20),
    list("target", "t1", 101, -1, "observation", -30)
  )
  for (case in expected) {
    row <- do.call(occurrence_mode_row, c(list(data = first), stats::setNames(case[1:5],
      c("cohort", "person", "concept", "level", "heritage"))))
    expect_equal(nrow(row), 1L)
    expect_equal(row$TIME_TO_EVENT[[1]], case[[6]])
    expect_equal(row$PREVALENCE, 1)
  }
  missing <- occurrence_mode_row(first, "target", "t2", 101)
  expect_equal(missing$PREVALENCE, 1)
  expect_length(missing$TIME_TO_EVENT[[1]], 1L)
  expect_true(all(is.na(missing$TIME_TO_EVENT[[1]])))
  before <- getDataFeatures(study, "overlap", occurrence = "all")
  after <- getDataFeatures(first, "overlap")
  stable <- c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT",
    "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE", "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE")
  expect_equal(after[stable], before[stable])
  expect_true(all(after$OCCURRENCE == 1L))
  expect_true(all(is.na(before$OCCURRENCE)))
  expect_identical(first$comparisons$overlap$testedConcepts, study$comparisons$overlap$testedConcepts)
  restored <- setOccurrenceMode(first, "all")
  expect_equal(restored$data_patients, study$data_patients, ignore_attr = TRUE)
  expect_identical(restored$occurrenceMode, "all")
})

test_that("occurrence queries are nonmutating and target-only studies support both views", {
  fixture <- occurrence_mode_fixture()
  first <- setOccurrenceMode(fixture$study, "first")
  snapshot <- data.table::copy(first)
  allQuery <- getDataFeatures(first, "overlap", occurrence = "all")
  expect_true(all(is.na(allQuery$OCCURRENCE)))
  expect_equal(allQuery, getDataFeatures(fixture$study, "overlap", occurrence = "all"))
  expect_identical(first, snapshot)
  target <- setOccurrenceMode(fixture$target, "first")
  targetFeatures <- getDataFeatures(target)
  expect_true(all(targetFeatures$OCCURRENCE == 1L))
  count <- targetFeatures$TARGET_SUBJECT_COUNT[targetFeatures$CONCEPT_ID == 101 &
    targetFeatures$ABSTRACTION_LEVEL == -1 & targetFeatures$HERITAGE == "condition_occurrence"]
  expect_equal(count, 10L)
  expect_equal(occurrence_mode_row(target, "target", "t1", 101)$TIME_TO_EVENT[[1]], -9)
  expect_equal(setOccurrenceMode(target, "all")$data_patients, fixture$target$data_patients, ignore_attr = TRUE)
  expect_error(setOccurrenceMode(first, "second"), "all|first")
  expect_error(getDataFeatures(first, occurrence = 11L), "all|first|occurrence")
})

test_that("mapping uses raw lists before first selection and removal cannot resurrect events", {
  study <- occurrence_mode_fixture()$study
  mapping <- data.frame(CONCEPT_ID = c(101,102), NEW_CONCEPT_ID = -7,
                        NEW_CONCEPT_NAME = "Merged condition and procedure")
  mapThenFirst <- setOccurrenceMode(applyConceptMapping(study, mapping), "first")
  firstThenMap <- applyConceptMapping(setOccurrenceMode(study, "first"), mapping)
  expect_equal(firstThenMap$target$data_patients, mapThenFirst$target$data_patients, ignore_attr = TRUE)
  expect_equal(firstThenMap$data_patients, mapThenFirst$data_patients, ignore_attr = TRUE)
  expect_equal(getDataFeatures(firstThenMap), getDataFeatures(mapThenFirst))
  raw <- subset(firstThenMap$target$data_patients, PERSON_ID == "t5" & CONCEPT_ID == -7)
  expect_equal(sort(raw$TIME_TO_EVENT[[1]]), c(-7,-4,4,7))
  projected <- subset(firstThenMap$data_patients,
                       COHORT_DEFINITION_ID == "target" & PERSON_ID == "t5" & CONCEPT_ID == -7)
  expect_equal(projected$TIME_TO_EVENT[[1]], -7)
  expect_equal(projected$PREVALENCE, 1)
  removed <- removeConcepts(firstThenMap, -7, "Remove merged concept")
  restored <- setOccurrenceMode(removed, "all")
  expect_false(-7 %in% restored$target$data_patients$CONCEPT_ID)
  expect_false(-7 %in% restored$comparisons$overlap$control$data_patients$CONCEPT_ID)
  expect_false(-7 %in% getDataFeatures(restored)$CONCEPT_ID)
})

test_that("new comparisons inherit first mode while retaining complete comparator records", {
  fixture <- occurrence_mode_fixture()
  first <- setOccurrenceMode(fixture$study, "first")
  added <- addComparison(first, "other", comparatorData = fixture$other)
  expect_identical(added$occurrenceMode, "first")
  expect_true(all(getDataFeatures(added, c("overlap", "other"))$OCCURRENCE == 1L))
  expect_true(all(lengths(added$comparisons$other$control$data_patients$TIME_TO_EVENT) == 2L))
  controls <- subset(added$data_patients, COHORT_DEFINITION_ID == "control")
  expect_true(all(lengths(controls$TIME_TO_EVENT) == 1L))
  expect_true(all(controls$PREVALENCE == 1))
  restored <- setOccurrenceMode(added, "all")
  expect_true(all(lengths(subset(restored$data_patients, COHORT_DEFINITION_ID == "control")$TIME_TO_EVENT) == 2L))
})
