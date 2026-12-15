ivm_test_request <- function(study, mapping, mode = "2") {
  mapping$TYPE <- rep("viewer", nrow(mapping))
  modes <- CohortContrast:::comparisonOccurrenceModes()
  catalog <- study$target$data_patients
  for (branch in study$comparisons) catalog <- dplyr::bind_rows(catalog, branch$control$data_patients)
  keys <- CohortContrast:::comparisonKey(mapping)
  destination <- mapping
  destination$CONCEPT_ID <- destination$NEW_CONCEPT_ID
  keys <- unique(c(keys, CohortContrast:::comparisonKey(destination)))
  affected <- function(frame) frame[CohortContrast:::comparisonKey(frame) %in% keys, , drop = FALSE]
  context <- CohortContrast:::prepareOccurrenceViews(study)
  views <- lapply(modes, function(view) CohortContrast:::occurrenceView(context, view))
  names(views) <- modes
  comparisons <- lapply(names(study$comparisons), function(name) {
    branch <- study$comparisons[[name]]
    target <- study$target$data_patients
    if (!is.null(branch$targetIds)) target <- target[target$PERSON_ID %in% branch$targetIds, , drop = FALSE]
    target <- target[!is.na(target$PERSON_ID) & !is.na(target$CONCEPT_NAME) & !is.na(target$PREVALENCE), , drop = FALSE]
    tables <- lapply(views, function(view) CohortContrast:::ivmCompact(view$comparisons[[name]]$data_features))
    list(control_initial = branch$control$data_initial, target_ids = branch$targetIds,
      config = branch$config, features = tables, feature_schema = lapply(tables, function(frame) lapply(frame, typeof)),
      tested_concepts = branch$testedConcepts, revision = branch$revision, target_revision = branch$targetRevision,
      selection_catalog_all = CohortContrast:::comparisonConceptKeys(target))
  })
  names(comparisons) <- names(study$comparisons)
  list(schema_version = 1L, mapping_rows = mapping, affected = list(target = affected(study$target$data_patients),
    controls = lapply(study$comparisons, function(branch) affected(branch$control$data_patients))),
    target_initial = study$target$data_initial, comparisons = comparisons,
    mapping_history = study$complementaryMappingTable, concept_log = study$concept_log,
    concept_catalog = CohortContrast:::comparisonConceptKeys(catalog),
    revision = study$revision, target_revision = study$target$revision,
    active_comparison = study$activeComparison, occurrence = mode,
    available_occurrences = CohortContrast:::occurrenceAvailableModes(study))
}

ivm_test_normalize <- function(frame) {
  frame <- as.data.frame(frame)
  rownames(frame) <- NULL
  if ("TIME_TO_EVENT" %in% names(frame)) frame$TIME_TO_EVENT <- unclass(frame$TIME_TO_EVENT)
  frame
}

ivm_test_full <- function(study, request) {
  chosen <- setActiveComparison(study, request$active_comparison)
  chosen <- setOccurrenceMode(chosen, request$occurrence)
  applyConceptMapping(chosen, request$mapping_rows)
}

ivm_test_check <- function(study, request, result) {
  expected <- ivm_test_full(study, request)
  expect_true(result$success)
  expect_identical(result$revision, expected$revision)
  expect_identical(result$target_revision, expected$target$revision)
  expect_equal(result$mapping_history, expected$complementaryMappingTable)
  keys <- CohortContrast:::comparisonKey(result$removed_keys)
  restore <- function(before, replacement) {
    for (heritage in unlist(result$canonical_scope_order)) {
      other <- before[before$HERITAGE != heritage, , drop = FALSE]
      retained <- before[before$HERITAGE == heritage & !CohortContrast:::comparisonKey(before) %in% keys, , drop = FALSE]
      added <- replacement[replacement$HERITAGE == heritage, , drop = FALSE]
      before <- as.data.frame(dplyr::bind_rows(other, retained, added))
    }
    ivm_test_normalize(before)
  }
  expect_equal(restore(study$target$data_patients, result$canonical_affected$target), ivm_test_normalize(expected$target$data_patients))
  for (name in names(study$comparisons)) {
    expect_equal(restore(study$comparisons[[name]]$control$data_patients, result$canonical_affected$controls[[name]]),
      ivm_test_normalize(expected$comparisons[[name]]$control$data_patients))
    expect_identical(result$comparisons[[name]]$revision, expected$comparisons[[name]]$revision)
    expect_equal(result$comparisons[[name]]$config, expected$comparisons[[name]]$config)
    expect_equal(result$comparisons[[name]]$target_ids, if (is.null(expected$comparisons[[name]]$targetIds)) NULL else as.list(expected$comparisons[[name]]$targetIds))
    expect_equal(result$comparisons[[name]]$tested_concepts, expected$comparisons[[name]]$testedConcepts)
  }
  context <- CohortContrast:::prepareOccurrenceViews(expected)
  for (mode in CohortContrast:::comparisonOccurrenceModes()) {
    reference <- CohortContrast:::occurrenceView(context, mode)
    for (name in names(study$comparisons)) {
      branch <- result$comparisons[[name]]
      wanted <- reference$comparisons[[name]]
      expect_identical(branch$features[[mode]], CohortContrast:::ivmCompact(wanted$data_features), info = paste(name, mode))
      old <- CohortContrast:::occurrenceView(CohortContrast:::prepareOccurrenceViews(study), mode)$comparisons[[name]]$data_features
      actual <- branch$features[[mode]]
      values <- old$TIME_TO_EVENT[match(CohortContrast:::comparisonKey(actual), CohortContrast:::comparisonKey(old))]
      timing <- branch$timing_replacements[[mode]]
      match <- match(CohortContrast:::comparisonKey(actual), CohortContrast:::comparisonKey(timing))
      for (index in which(!is.na(match))) values[index] <- timing$TIME_TO_EVENT[match[index]]
      actual$TIME_TO_EVENT <- values
      actual <- actual[names(wanted$data_features)]
      expect_identical(ivm_test_normalize(actual), ivm_test_normalize(wanted$data_features), info = paste(name, mode, "timings"))
      expect_equal(branch$selections[[mode]]$selected_features, CohortContrast:::ivmCompact(wanted$selectedFeatureData$selectedFeatures))
      expect_equal(branch$selections[[mode]]$selected_feature_ids, as.list(unname(wanted$selectedFeatureData$selectedFeatureIds)))
      expect_equal(branch$selections[[mode]]$selected_feature_names, as.list(unname(wanted$selectedFeatureData$selectedFeatureNames)))
    }
  }
  invisible(expected)
}

test_that("incremental All and Nth merges match full R for both comparisons and all eleven views", {
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:10))
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "Merged condition", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  before <- data.table::copy(study)
  for (mode in c("all", "2")) {
    request <- ivm_test_request(study, mapping, mode)
    result <- CohortContrast:::incrementalViewerMapping(request)
    ivm_test_check(study, request, result)
  }
  expect_identical(study, before)
})

ivm_test_complex_study <- function() {
  fixture <- comparison_fixture()
  ids <- paste0("900719925474099", 1:20)
  rename <- function(role) {
    role$data_patients$PERSON_ID <- ids[as.integer(sub("^[a-z]", "", role$data_patients$PERSON_ID))]
    role$data_initial$SUBJECT_ID <- ids
    role$data_person$PERSON_ID <- ids
    role
  }
  target <- rename(fixture$target$target)
  self <- rename(fixture$self)
  matched <- rename(fixture$matched)
  records <- function(people, concept, times, level = -1, heritage = "condition_occurrence", prevalence = lengths(times)) {
    data.frame(PERSON_ID = people, COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
      CONCEPT_NAME = if (heritage == "condition_occurrence" && level == -1 && concept %in% c(101, 103)) paste("Concept", concept) else paste("Concept", concept, heritage, level), HERITAGE = heritage,
      ABSTRACTION_LEVEL = level, PREVALENCE = as.numeric(prevalence), TIME_TO_EVENT = I(times))
  }
  target$data_patients <- rbind(target$data_patients,
    records(ids[1:3], 103, list(c(-7, 0, 0, 1, 4), c(5, 8), NA_real_)),
    records(ids[1:4], 105, list(c(-4, 2), 1:10, numeric(), NULL), prevalence = c(2, 10, 0, 0)),
    records(ids[1:4], 101, rep(list(c(800, 900)), 4), heritage = "visit_detail"),
    records(ids[1:4], 101, rep(list(c(-100, -90)), 4), level = 1),
    records(ids[10:20], 107, rep(list(-2:8), 11)),
    records(ids[2], 108, list(NA_real_)))
  # The same exact person strings occur in both roles; ranks and denominators
  # must remain separate, even when source input rows are deliberately shuffled.
  self$data_patients <- rbind(self$data_patients,
    records(ids[1:5], 103, rep(list(c(40, 50)), 5)),
    records(ids[1], 105, list(60)),
    records(ids[1:4], 101, rep(list(c(900, 950)), 4), heritage = "visit_detail"),
    records(ids[1:4], 101, rep(list(c(100, 110)), 4), level = 1))
  matched$data_patients <- rbind(matched$data_patients,
    records(ids[6:9], 103, rep(list(c(20, 40)), 4)),
    records(ids[4], 105, list(70)))
  target$data_patients <- target$data_patients[rev(seq_len(nrow(target$data_patients))), , drop = FALSE]
  self$data_patients <- self$data_patients[rev(seq_len(nrow(self$data_patients))), , drop = FALSE]
  raw <- list(data_patients = target$data_patients, data_initial = target$data_initial,
    data_person = target$data_person, data_features = CohortContrast:::comparisonConceptKeys(target$data_patients),
    config = target$config, complementaryMappingTable = CohortContrast:::emptyComplementaryMappingTable())
  study <- CohortContrast:::initializeTargetStudy(raw)
  addComparison(addComparison(study, "self", comparatorData = self), "matched", comparatorData = matched, targetIds = ids[1:10])
}

test_that("incremental mapping preserves exact scoped arrays, shared large IDs and a newly eligible tenth occurrence", {
  study <- ivm_test_complex_study()
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = 105,
    NEW_CONCEPT_NAME = "Existing destination combined", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "2")
  before <- data.table::copy(request)
  result <- CohortContrast:::incrementalViewerMapping(request)
  expected <- ivm_test_check(study, request, result)
  expect_identical(request, before)
  expect_true("10" %in% unlist(result$available_occurrences))
  expect_true(any(nchar(result$canonical_affected$target$PERSON_ID) > 15))
  expect_equal(subset(result$comparisons$self$features$first, CONCEPT_ID == 105)$TARGET_SUBJECT_COUNT,
    subset(getDataFeatures(expected, "self", occurrence = 1), CONCEPT_ID == 105)$TARGET_SUBJECT_COUNT)
})

test_that("counts-only refresh preserves untouched levels and all selection and family settings", {
  study <- ivm_test_complex_study()
  study <- removeConcepts(study, 108, "Prior removal", heritage = "condition_occurrence", abstractionLevel = -1)
  for (name in names(study$comparisons)) {
    study$comparisons[[name]]$config$topK <- 2L
    # An old analysis may retain recorded tests at an unaffected level.
    base <- study$comparisons[[name]]$occurrenceBaseFeatures
    base$CHI2Y_P_VALUE[base$ABSTRACTION_LEVEL == 1] <- 0.000123
    base$CHI2Y[base$ABSTRACTION_LEVEL == 1] <- TRUE
    study$comparisons[[name]]$occurrenceBaseFeatures <- base
  }
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "Merged condition", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "first")
  result <- CohortContrast:::incrementalViewerMapping(request)
  ivm_test_check(study, request, result)
  expect_equal(result$concept_log, study$concept_log)
})

test_that("incremental chains and repeated mapping history match separate full native transactions", {
  study <- ivm_test_complex_study()
  first <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "First merge", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence", TYPE = "viewer")
  study <- ivm_test_full(study, ivm_test_request(study, first, "2"))
  mapping <- data.frame(CONCEPT_ID = c(-500, 105), NEW_CONCEPT_ID = c(105, -501),
    NEW_CONCEPT_NAME = c("Intermediate", "Final merge"), ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "all")
  result <- CohortContrast:::incrementalViewerMapping(request)
  ivm_test_check(study, request, result)
  expect_true(all(result$mapping_history$NEW_CONCEPT_ID == -501))
})

ivm_test_wire_request <- function(request) {
  wire <- CohortContrast:::ivmWire(request)
  for (index in seq_along(wire$mapping_rows)) for (column in c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) {
    wire$mapping_rows[[index]][[column]] <- sprintf("%.0f", wire$mapping_rows[[index]][[column]])
  }
  jsonlite::fromJSON(jsonlite::toJSON(wire, auto_unbox = TRUE, na = "null", null = "null", digits = 17), simplifyVector = FALSE)
}

test_that("stdin JSON scalar and array types preserve exact results and empty selections", {
  study <- ivm_test_complex_study()
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "JSON mapped", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "10")
  expected <- CohortContrast:::incrementalViewerMapping(request)
  wire <- ivm_test_wire_request(request)
  actual <- CohortContrast:::incrementalViewerMapping(wire)
  for (name in names(study$comparisons)) for (mode in CohortContrast:::comparisonOccurrenceModes()) {
    expect_equal(actual$comparisons[[name]]$features[[mode]], expected$comparisons[[name]]$features[[mode]])
    expect_equal(actual$comparisons[[name]]$timing_replacements[[mode]], expected$comparisons[[name]]$timing_replacements[[mode]])
    expect_equal(actual$comparisons[[name]]$selections[[mode]], expected$comparisons[[name]]$selections[[mode]])
  }
  expect_equal(actual$canonical_affected, expected$canonical_affected)
  expect_equal(actual$mapping_history, expected$mapping_history)
  output <- jsonlite::fromJSON(jsonlite::toJSON(CohortContrast:::ivmWire(actual), auto_unbox = TRUE, na = "null", null = "null", digits = 17), simplifyVector = FALSE)
  expect_type(output$comparisons$matched$selections[["10"]]$selected_feature_ids, "list")
  expect_type(output$comparisons$matched$selections[["10"]]$selected_feature_names, "list")
})

test_that("incremental requests reject incomplete scopes, cross-scope destinations and removed concepts atomically", {
  study <- ivm_test_complex_study()
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = 105,
    NEW_CONCEPT_NAME = "Existing destination combined", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping)
  before <- data.table::copy(request)
  incomplete <- request
  incomplete$affected$target <- subset(incomplete$affected$target, CONCEPT_ID != 105)
  for (name in names(incomplete$affected$controls)) incomplete$affected$controls[[name]] <- subset(incomplete$affected$controls[[name]], CONCEPT_ID != 105)
  expect_error(CohortContrast:::incrementalViewerMapping(incomplete), "every source and existing destination")
  mixed <- request
  mixed$mapping_rows$HERITAGE[[2]] <- "visit_detail"
  expect_error(CohortContrast:::incrementalViewerMapping(mixed), "one domain")
  absent <- request
  absent$mapping_rows$CONCEPT_ID[[1]] <- 987654
  expect_error(CohortContrast:::incrementalViewerMapping(absent), "Every mapping source")
  removed <- removeConcepts(study, 107, "Previously removed", heritage = "condition_occurrence", abstractionLevel = -1)
  forbidden <- mapping
  forbidden$NEW_CONCEPT_ID <- 107
  forbidden$NEW_CONCEPT_NAME <- "Removed concept"
  expect_error(CohortContrast:::incrementalViewerMapping(ivm_test_request(removed, forbidden)), "removed concept")
  numericIds <- ivm_test_wire_request(request)
  numericIds$mapping_rows[[1]]$CONCEPT_ID <- 101
  expect_error(CohortContrast:::incrementalViewerMapping(numericIds), "exact integer string")
  numericPatient <- ivm_test_wire_request(request)
  numericPatient$affected$target[[1]]$PERSON_ID <- 9007199254740991
  expect_error(CohortContrast:::incrementalViewerMapping(numericPatient), "Patient identifiers must be exact strings")
  expect_identical(request, before)
})

test_that("wire timing arrays keep null elements separate from null and empty cells", {
  rows <- list(list(TIME_TO_EVENT = list(2, NULL, NULL, -3)),
    list(TIME_TO_EVENT = list(NULL)), list(TIME_TO_EVENT = list()), list(TIME_TO_EVENT = NULL))
  actual <- CohortContrast:::ivmFrame(rows)$TIME_TO_EVENT
  expect_identical(actual[[1]], c(2, NA_real_, NA_real_, -3))
  expect_identical(actual[[2]], NA_real_)
  expect_identical(actual[[3]], numeric())
  expect_null(actual[[4]])
})

ivm_test_run_rscript <- function(rscript, script, input, output, error, env, timeout = 60) {
  previous <- Sys.getenv(names(env), unset = NA_character_)
  on.exit({
    for (name in names(previous)) {
      if (is.na(previous[[name]])) Sys.unsetenv(name)
      else do.call(Sys.setenv, stats::setNames(list(previous[[name]]), name))
    }
  }, add = TRUE)
  # Windows system2(env=) passes assignments as command arguments. Rscript
  # expects its script there, so use inherited environment values on every OS.
  do.call(Sys.setenv, as.list(env))
  status <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(script)),
    stdin = input, stdout = output, stderr = error, timeout = timeout))
  readOutput <- function(path) if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = "\n") else ""
  list(status = status, stdout = readOutput(output), stderr = readOutput(error))
}

test_that("native Rscript inherits exact environment values and reads redirected stdin", {
  io <- tempfile("incremental native io ")
  dir.create(io)
  on.exit(unlink(io, recursive = TRUE), add = TRUE)
  script <- file.path(io, "child with spaces.R")
  input <- file.path(io, "input with spaces.json")
  output <- file.path(io, "stdout.txt")
  error <- file.path(io, "stderr.txt")
  writeLines(c(
    "writeLines(c(Sys.getenv('CONTRAST_VIEWER_R_PACKAGE_DIR'),",
    "  Sys.getenv('CONTRAST_VIEWER_R_LIBRARIES'), readLines(file('stdin'), warn = FALSE)))"
  ), script)
  writeLines("stdin reached the child", input)
  env <- c(CONTRAST_VIEWER_R_PACKAGE_DIR = 'pin with spaces and "quotes"',
    CONTRAST_VIEWER_R_LIBRARIES = '["library with spaces","C:/library"]')
  previous <- Sys.getenv(names(env), unset = NA_character_)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  result <- ivm_test_run_rscript(rscript, script, input, output, error, env)
  expect_equal(result$status, 0L, info = result$stderr)
  expect_identical(strsplit(result$stdout, "\n", fixed = TRUE)[[1]],
    c(unname(env), "stdin reached the child"))
  expect_identical(Sys.getenv(names(env), unset = NA_character_), previous)
  writeLines("quit(status = 7L)", script)
  failure <- ivm_test_run_rscript(rscript, script, input, output, error, env)
  expect_equal(failure$status, 7L)
  expect_identical(Sys.getenv(names(env), unset = NA_character_), previous)
})

test_that("real stdin Rscript returns exact comparison views without publishing files", {
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target, "self", comparatorData = fixture$self),
    "matched", comparatorData = fixture$matched, targetIds = paste0("t", 1:10))
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "Native stdin merged", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "2")
  wire <- ivm_test_wire_request(request)
  package <- normalizePath(getNamespaceInfo(asNamespace("CohortContrast"), "path"), winslash = "/")
  script <- file.path(package, "inst", "r", "viewer_incremental_mapping.R")
  if (!file.exists(script)) script <- file.path(package, "r", "viewer_incremental_mapping.R")
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  scratch <- tempfile("incremental-stdin-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  io <- tempfile("incremental-stdio-")
  dir.create(io)
  on.exit(unlink(io, recursive = TRUE), add = TRUE)
  runNative <- function(value) {
    input <- file.path(io, "request.json")
    output <- file.path(io, "response.json")
    error <- file.path(io, "stderr.txt")
    writeLines(jsonlite::toJSON(value, auto_unbox = TRUE, na = "null", null = "null", digits = 17), input, useBytes = TRUE)
    old <- setwd(scratch)
    on.exit(setwd(old), add = TRUE)
    ivm_test_run_rscript(rscript, script, input, output, error,
      env = c(CONTRAST_VIEWER_R_PACKAGE_DIR = package,
        CONTRAST_VIEWER_R_LIBRARIES = jsonlite::toJSON(as.list(.libPaths()), auto_unbox = TRUE)))
  }
  result <- runNative(wire)
  if (result$status != 0L) stop("Native stdin Rscript exited with status ", result$status,
    "; stderr: ", result$stderr, call. = FALSE)
  expect_equal(result$status, 0L)
  response <- jsonlite::fromJSON(result$stdout, simplifyVector = FALSE)
  expect_true(response$success)
  expect_length(strsplit(trimws(result$stdout), "\n")[[1]], 1L)
  expect_length(list.files(scratch, all.files = TRUE, no.. = TRUE), 0L)
  reference <- CohortContrast:::incrementalViewerMapping(request)
  for (name in names(study$comparisons)) for (mode in CohortContrast:::comparisonOccurrenceModes()) {
    actual <- CohortContrast:::ivmFrame(response$comparisons[[name]]$features[[mode]],
      response$comparisons[[name]]$feature_schema[[mode]])
    expect_equal(actual, reference$comparisons[[name]]$features[[mode]])
  }
  invalid <- wire
  invalid$mapping_rows[[1]]$CONCEPT_ID <- 101
  failure <- runNative(invalid)
  expect_equal(failure$status, 1L)
  rejected <- jsonlite::fromJSON(failure$stdout, simplifyVector = FALSE)
  expect_false(rejected$success)
  expect_match(rejected$error, "exact integer string")
  expect_length(list.files(scratch, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("Nth baseline placeholders are never used as statistical authority", {
  study <- ivm_test_complex_study()
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "Counts-only baseline", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "2")
  for (name in names(request$comparisons)) for (mode in setdiff(CohortContrast:::comparisonOccurrenceModes(), "all")) {
    request$comparisons[[name]]$features[[mode]]$CHI2Y <- FALSE
    request$comparisons[[name]]$features[[mode]]$LOGITTEST <- FALSE
    request$comparisons[[name]]$features[[mode]]$CHI2Y_P_VALUE <- NA_real_
    request$comparisons[[name]]$features[[mode]]$LOGITTEST_P_VALUE <- NA_real_
  }
  result <- CohortContrast:::incrementalViewerMapping(request)
  ivm_test_check(study, request, result)
})

test_that("comparison settings retain explicit disabled and missing test settings", {
  study <- ivm_test_complex_study()
  study$comparisons$self$config$runChi2YTests <- FALSE
  study$comparisons$self$config$runLogitTests <- FALSE
  study$comparisons$matched$config[c("runChi2YTests", "runLogitTests")] <- NULL
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "Settings merge", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "2")
  result <- CohortContrast:::incrementalViewerMapping(request)
  ivm_test_check(study, request, result)
})

test_that("multiple scopes, maximum exact concept IDs and custom configuration remain independent", {
  study <- ivm_test_complex_study()
  mapping <- data.frame(CONCEPT_ID = c(101, 103, 101),
    NEW_CONCEPT_ID = c(-9007199254740991, -9007199254740991, 9007199254740990),
    NEW_CONCEPT_NAME = c("Exact large merged ID", "Exact large merged ID", "Independent visit rename"),
    ABSTRACTION_LEVEL = -1, HERITAGE = c("condition_occurrence", "condition_occurrence", "visit_detail"))
  study <- setTimeOrigin(study, 90)
  for (name in names(study$comparisons)) {
    study$comparisons[[name]]$config$customRetainedSetting <- list(label = "Kept", values = c(2, 4), enabled = FALSE)
  }
  request <- ivm_test_request(study, mapping, "all")
  result <- CohortContrast:::incrementalViewerMapping(request)
  ivm_test_check(study, request, result)
  expect_true(all(c(-9007199254740991, 9007199254740990) %in% result$comparisons$self$features$all$CONCEPT_ID))
  expect_equal(result$comparisons$self$config$timeOriginDays, 90)
  collision <- request
  collision$mapping_rows$NEW_CONCEPT_NAME[1:2] <- "Concept 107 condition_occurrence -1"
  expect_error(CohortContrast:::incrementalViewerMapping(collision), "mapped name belongs")
})

test_that("wire transport roundtrips binary doubles and very small p-values exactly", {
  values <- c(2.2857142857142856, 1e-200, pi, 0.1, 9007199254740991, 1.2345678901234567,
    -0.00000000000000017347234759768071)
  encoded <- jsonlite::toJSON(CohortContrast:::ivmWire(list(values = as.list(values))),
    auto_unbox = TRUE, na = "null", null = "null", digits = 17)
  actual <- jsonlite::fromJSON(encoded, simplifyVector = TRUE)$values
  expect_identical(actual, values)
  helper <- system.file("r", "viewer_incremental_mapping.R", package = "CohortContrast")
  if (!nzchar(helper)) helper <- file.path(getNamespaceInfo(asNamespace("CohortContrast"), "path"), "inst", "r", "viewer_incremental_mapping.R")
  expect_true(any(grepl("digits = 17", readLines(helper, warn = FALSE), fixed = TRUE)))
})

test_that("a comparison without affected patients and an empty comparison remain valid", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target, "self", comparatorData = fixture$self)
  unaffected <- fixture$self
  unaffected$data_patients <- subset(unaffected$data_patients, CONCEPT_ID == 102)
  study <- addComparison(study, "unaffected", comparatorData = unaffected, targetIds = paste0("t", 16:19))
  empty <- fixture$self
  empty$data_patients <- empty$data_patients[FALSE, , drop = FALSE]
  mapping <- data.frame(CONCEPT_ID = c(101, 103), NEW_CONCEPT_ID = -500,
    NEW_CONCEPT_NAME = "Global unaffected-branch merge", ABSTRACTION_LEVEL = -1, HERITAGE = "condition_occurrence")
  request <- ivm_test_request(study, mapping, "2")
  result <- CohortContrast:::incrementalViewerMapping(request)
  ivm_test_check(study, request, result)
  expect_equal(nrow(result$comparisons$unaffected$features$all), 1L)
  # The older full mapper cannot evaluate an entirely empty branch. Verify the
  # incremental empty representation directly, including JSON's typed schema.
  study <- addComparison(study, "empty", comparatorData = empty, targetIds = paste0("t", 16:19))
  request <- ivm_test_request(study, mapping, "2")
  result <- CohortContrast:::incrementalViewerMapping(request)
  expect_equal(nrow(result$comparisons$empty$features$all), 0L)
  wire <- ivm_test_wire_request(request)
  parsed <- CohortContrast:::incrementalViewerMapping(wire)
  expect_identical(parsed$comparisons$empty$features$all, result$comparisons$empty$features$all)
})
