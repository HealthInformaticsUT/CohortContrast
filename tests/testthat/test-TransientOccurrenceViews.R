transient_view_fixture <- function() {
  ids <- c('9007199254740992', '9007199254740993', 't3', 't4')
  records <- data.frame(PERSON_ID = ids[c(1, 1, 2, 3, 4)], COHORT_DEFINITION_ID = 'target',
    CONCEPT_ID = c(101, 101, 101, 102, 103),
    CONCEPT_NAME = c('Condition', 'Same ID procedure', 'Abstract condition', 'Unknown timing', 'Last condition'),
    HERITAGE = c('condition_occurrence', 'procedure_occurrence', 'condition_occurrence', 'condition_occurrence', 'condition_occurrence'),
    ABSTRACTION_LEVEL = c(-1, -1, 1, -1, -1), PREVALENCE = c(11, 2, 3, 1, 2),
    TIME_TO_EVENT = I(list(c(0, 0, seq(3, 27, 3)), c(2, 5), c(1, 6, 9), NA, c(-5, 0))))
  role <- function(persons, shift = 0) {
    patients <- records
    patients$PERSON_ID <- persons[match(patients$PERSON_ID, ids)]
    patients$TIME_TO_EVENT <- I(lapply(patients$TIME_TO_EVENT, function(times) times + shift))
    list(data_patients = patients,
      data_initial = data.frame(SUBJECT_ID = persons, COHORT_DEFINITION_ID = 'target',
        COHORT_START_DATE = as.Date('2020-01-01'), COHORT_END_DATE = as.Date('2021-01-01')),
      data_person = data.frame(PERSON_ID = persons, YEAR_OF_BIRTH = 1960:1963,
        GENDER_CONCEPT_ID = c(8507, 8532, 8507, 8532)))
  }
  raw <- c(role(ids), list(data_features = unique(records[c('CONCEPT_ID', 'CONCEPT_NAME', 'ABSTRACTION_LEVEL', 'HERITAGE')]),
    config = list(complName = 'Transient test', patientLevelData = TRUE, domainsIncluded = c('Condition', 'Procedure'),
      runChi2YTests = FALSE, runLogitTests = FALSE, topK = FALSE, prevalenceCutOff = 0, presenceFilter = 0),
    complementaryMappingTable = CohortContrast:::emptyComplementaryMappingTable()))
  target <- CohortContrast:::initializeTargetStudy(CohortContrast:::createCohortContrastObject(raw))
  study <- addComparison(addComparison(target, 'self', comparatorData = role(ids, 100)),
    'matched', comparatorData = role(paste0('m', 1:4), 200), targetIds = ids[1:3])
  list(study = setOccurrenceMode(study, 2), target = target)
}

transient_fallback_get <- function(...) {
  testthat::with_mocked_bindings(getDataFeatures(...),
    prepareOccurrenceViews = function(data) list(data = data, fast = FALSE), .package = 'CohortContrast')
}

test_that('feature getters avoid whole-study copies while public setters retain them', {
  study <- transient_view_fixture()$study
  expected <- getDataFeatures(study, c('self', 'matched'), occurrence = NULL)
  actual <- testthat::with_mocked_bindings(getDataFeatures(study, c('self', 'matched'), occurrence = 2),
    ensureComparisonStudy = function(...) stop('whole canonical copy'), .package = 'CohortContrast')
  expect_identical(actual, expected)
  expect_error(testthat::with_mocked_bindings(setOccurrenceMode(study, 2),
    ensureComparisonStudy = function(...) stop('whole canonical copy'), .package = 'CohortContrast'), 'whole canonical copy')
})

test_that('private views and all getter formats retain complete exposed fields', {
  study <- transient_view_fixture()$study
  before <- data.table::copy(study)
  context <- CohortContrast:::prepareOccurrenceViews(study)
  expect_true(context$fast)
  for (mode in c('all', 'first', as.character(2:10))) {
    actual <- CohortContrast:::occurrenceView(context, mode)
    expected <- setOccurrenceMode(study, mode)
    expect_false('target' %in% names(actual))
    for (name in names(study$comparisons)) {
      expect_named(actual$comparisons[[name]], c('data_features', 'selectedFeatureData', 'config'))
      expect_identical(actual$comparisons[[name]], expected$comparisons[[name]][c('data_features', 'selectedFeatureData', 'config')])
    }
  }
  for (format in c('long', 'wide')) for (occurrence in list(NULL, 2, c(NA, 1, 2, 10))) {
    expect_identical(getDataFeatures(study, c('self', 'matched'), format, occurrence),
      transient_fallback_get(study, c('self', 'matched'), format, occurrence))
  }
  expect_identical(study, before)
})

test_that('unknown columns and public canonical frames stay independent by reference', {
  study <- transient_view_fixture()$study
  for (name in names(study$comparisons)) for (field in c('data_features', 'occurrenceBaseFeatures')) {
    table <- study$comparisons[[name]][[field]]
    table$UNKNOWN <- I(lapply(seq_len(nrow(table)), function(i) data.table::data.table(value = i, label = paste0('extra', i))))
    table$WHEN <- as.Date('2020-01-01') + seq_len(nrow(table))
    study$comparisons[[name]][[field]] <- table
  }
  expected <- transient_fallback_get(study, c('self', 'matched'), occurrence = 2)
  actual <- getDataFeatures(study, c('self', 'matched'), occurrence = 2)
  expect_equal(actual, expected, tolerance = 0)
  expect_s3_class(actual$UNKNOWN[[1L]], 'data.table')
  expect_s3_class(actual$WHEN, 'Date')
  original <- data.table::copy(study$comparisons$self$occurrenceBaseFeatures$UNKNOWN[[1L]]$value)
  data.table::set(actual$UNKNOWN[[1L]], j = 'value', value = 999L)
  data.table::set(actual, j = 'TARGET_SUBJECT_COUNT', value = 999L)
  expect_identical(study$comparisons$self$occurrenceBaseFeatures$UNKNOWN[[1L]]$value, original)
  public <- setOccurrenceMode(study, 2)
  targetPrevalence <- data.table::copy(study$target$data_patients$PREVALENCE)
  controlPrevalence <- data.table::copy(study$comparisons$self$control$data_patients$PREVALENCE)
  data.table::set(public$target$data_patients, j = 'PREVALENCE', value = 0)
  data.table::set(public$comparisons$self$control$data_patients, j = 'PREVALENCE', value = 0)
  expect_identical(study$target$data_patients$PREVALENCE, targetPrevalence)
  expect_identical(study$comparisons$self$control$data_patients$PREVALENCE, controlPrevalence)
})

test_that('unsupported structures fall back without weakening schema and name validation', {
  fixture <- transient_view_fixture()
  study <- fixture$study
  cases <- list(missingBase = study, classed = study, changedKeys = study,
    badActive = study, noActive = study, multiVersion = study, textVersion = study, customRaw = study)
  cases$missingBase$comparisons$self$occurrenceBaseFeatures <- NULL
  cases$classed$comparisons$self$control$data_patients <- data.table::as.data.table(cases$classed$comparisons$self$control$data_patients)
  cases$changedKeys$comparisons$matched$data_features <- cases$changedKeys$comparisons$matched$data_features[-1L, , drop = FALSE]
  cases$badActive$activeComparison <- 'unknown'
  cases$noActive$activeComparison <- NULL
  cases$multiVersion$schemaVersion <- c(2L, 3L)
  cases$textVersion$schemaVersion <- '2'
  cases$customRaw$target$data_patients$CUSTOM <- structure(seq_len(nrow(study$target$data_patients)), class = 'unsupported_raw_column')
  capture <- function(fn) {
    warnings <- messages <- character()
    value <- withCallingHandlers(tryCatch(fn(), error = conditionMessage),
      warning = function(w) {warnings <<- c(warnings, conditionMessage(w)); invokeRestart('muffleWarning')},
      message = function(m) {messages <<- c(messages, conditionMessage(m)); invokeRestart('muffleMessage')})
    list(value = value, warnings = warnings, messages = messages)
  }
  for (value in cases) {
    expect_false(CohortContrast:::prepareOccurrenceViews(value)$fast)
    expect_equal(capture(function() getDataFeatures(value, 'self', occurrence = 2)),
      capture(function() transient_fallback_get(value, 'self', occurrence = 2)), tolerance = 0)
  }
  for (kind in c('personType', 'unusedPatientType', 'duplicatePeople', 'nullPeople', 'emptyPeople')) {
    value <- study
    if (kind == 'personType') value$comparisons$self$control$data_person$YEAR_OF_BIRTH <- as.character(value$comparisons$self$control$data_person$YEAR_OF_BIRTH)
    if (kind == 'unusedPatientType') {
      value$target$data_patients$UNUSED <- 1
      value$comparisons$self$control$data_patients$UNUSED <- 'incompatible'
    }
    if (kind == 'duplicatePeople') names(value$target$data_person)[2L] <- 'PERSON_ID'
    if (kind == 'nullPeople') value$target$data_person <- NULL
    if (kind == 'emptyPeople') value$target$data_person <- data.frame()
    expect_equal(capture(function() getDataFeatures(value, 'self', occurrence = 2)),
      capture(function() transient_fallback_get(value, 'self', occurrence = 2)), tolerance = 0)
  }
  expect_false(CohortContrast:::prepareOccurrenceViews(fixture$target)$fast)
  expect_equal(getDataFeatures(fixture$target, occurrence = 2), transient_fallback_get(fixture$target, occurrence = 2), tolerance = 0)
  invalidMode <- study
  invalidMode$occurrenceMode <- 'invalid'
  expect_equal(capture(function() getDataFeatures(invalidMode, 'unknown')),
    capture(function() transient_fallback_get(invalidMode, 'unknown')), tolerance = 0)
})
