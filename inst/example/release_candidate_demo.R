# CohortContrast 1.1.0 release-candidate demonstration, using bundled example data.
# No database, package installation, virtual environment or browser window is used.
#
# R-only:
#   source(system.file("example", "release_candidate_demo.R", package = "CohortContrast"))
# Optional: the R package reticulate and an existing Python environment with
# the bundled inst/python/requirements.txt dependencies must already be installed.
#   Sys.setenv(CC_DEMO_PYTHON = "true", CC_DEMO_PYTHON_PATH = "/path/to/python")
# Preserve outputs by choosing a NEW folder before sourcing:
#   Sys.setenv(CC_DEMO_OUTPUT = "/path/to/new/demo-output")
# Each run needs a fresh output folder. The default temporary folder lasts only
# for the current R session. Both comparisons below use independent-cohort tests;
# "control_subset" is an arbitrary subset, not a matched or paired comparator.

library(CohortContrast)

runReleaseCandidateDemo <- function(
    includePython = tolower(Sys.getenv("CC_DEMO_PYTHON", "false")) %in% c("true", "1", "yes"),
    outputPath = Sys.getenv("CC_DEMO_OUTPUT", "")) {
  required <- c("addComparison", "getDataFeatures", "setActiveComparison", "setOccurrenceMode", "removeConcepts",
                "applyConceptMapping", "saveCohortContrastStudy", "readSummary")
  if (!all(required %in% getNamespaceExports("CohortContrast"))) {
    stop("This example requires the CohortContrast 1.1.0 release candidate.")
  }
  if (!is.logical(includePython) || length(includePython) != 1L || is.na(includePython)) {
    stop("includePython must be TRUE or FALSE.")
  }
  if (!is.character(outputPath) || length(outputPath) != 1L || is.na(outputPath)) {
    stop("outputPath must be one folder path.")
  }
  if (!nzchar(outputPath)) outputPath <- tempfile("cohortcontrast_rc_demo_", tmpdir = tempdir())
  outputPath <- path.expand(outputPath)
  if (file.exists(outputPath)) stop("Demo output already exists. Choose a fresh CC_DEMO_OUTPUT folder.")
  if (!dir.create(outputPath, recursive = TRUE)) stop("Could not create the demo output folder.")
  outputPath <- normalizePath(outputPath, winslash = "/", mustWork = TRUE)

  # Loading a legacy bundled study gives it one named "default" comparison.
  exampleRoot <- system.file("example", "st", package = "CohortContrast")
  study <- loadCohortContrastStudy("lc500", pathToResults = exampleRoot)
  stopifnot(identical(names(study$comparisons), "default"))

  # Select alternating members of the ORIGINAL comparator, with their original
  # event records and demographics. This is a demonstration subset, not matching.
  controlInitial <- as.data.frame(study$data_initial)
  controlInitial <- controlInitial[as.character(controlInitial$COHORT_DEFINITION_ID) %in% c("control", "1"), , drop = FALSE]
  originalIds <- unique(as.character(controlInitial$SUBJECT_ID))
  stopifnot(length(originalIds) >= 2L)
  subsetIds <- originalIds[seq.int(1L, length(originalIds), by = 2L)]
  controlPatients <- as.data.frame(study$data_patients)
  controlPatients <- controlPatients[as.character(controlPatients$COHORT_DEFINITION_ID) %in% c("control", "1"), , drop = FALSE]
  comparatorData <- list(
    data_initial = controlInitial[as.character(controlInitial$SUBJECT_ID) %in% subsetIds, , drop = FALSE],
    data_patients = controlPatients[as.character(controlPatients$PERSON_ID) %in% subsetIds, , drop = FALSE],
    data_person = as.data.frame(study$data_person)[as.character(study$data_person$PERSON_ID) %in% subsetIds, , drop = FALSE]
  )
  study <- addComparison(study, "control_subset", comparatorData = comparatorData)
  comparisonNames <- c("default", "control_subset")
  stopifnot(identical(names(study$comparisons), comparisonNames),
    nrow(study$comparisons$default$control$data_initial) > nrow(study$comparisons$control_subset$control$data_initial))

  # Save readable scalar statistics; event arrays are deliberately omitted here.
  viewColumns <- c("comparison", "CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE",
    "OCCURRENCE", "TARGET_SUBJECT_COUNT",
    "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE",
    "PREVALENCE_DIFFERENCE_RATIO", "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE")
  showViews <- function(object, label, filename) {
    features <- getDataFeatures(object, comparison = comparisonNames)
    columns <- intersect(viewColumns, names(features))
    utils::write.csv(features[columns], file.path(outputPath, filename), row.names = FALSE)
    cat("\n", label, "\n", sep = "")
    for (name in comparisonNames) {
      cat("Comparison: ", name, "\n", sep = "")
      print(utils::head(features[features$comparison == name, columns, drop = FALSE], 3L))
    }
    invisible(features)
  }
  beforeMapping <- showViews(study, "Before mapping", "features_before_mapping.csv")

  # Select the first retained relative occurrence for every patient/concept key.
  # This is not a first-ever-history or per-episode definition. Canonical arrays
  # stay intact, and a getter can inspect all records without changing the mode.
  retainedTarget <- study$target$data_patients
  firstView <- setOccurrenceMode(study, "first")
  firstFeatures <- getDataFeatures(firstView, comparisonNames)
  binaryColumns <- c("comparison", "CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE",
    "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
    "CONTROL_SUBJECT_PREVALENCE", "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE")
  stopifnot(all(firstFeatures$OCCURRENCE == 1L), all(is.na(beforeMapping$OCCURRENCE)),
    identical(firstView$target$data_patients, retainedTarget),
    isTRUE(all.equal(firstFeatures[binaryColumns], beforeMapping[binaryColumns])),
    all(is.na(getDataFeatures(firstView, comparisonNames, occurrence = "all")$OCCURRENCE)),
    identical(setOccurrenceMode(firstView, "all")$data_patients, study$data_patients))

  # A second UNIQUE retained timing changes occurrence-specific prevalence.
  # People without it remain in the cohort denominator. Querying several views
  # keeps the original concept IDs, using OCCURRENCE to distinguish the rows.
  secondView <- setOccurrenceMode(study, 2L)
  secondFeatures <- showViews(secondView, "Second retained occurrences", "features_second_occurrence.csv")
  stopifnot(all(secondFeatures$OCCURRENCE == 2L),
    identical(secondView$target$data_patients, retainedTarget),
    identical(secondView$data_initial, study$data_initial),
    any(secondFeatures$TARGET_SUBJECT_PREVALENCE < firstFeatures$TARGET_SUBJECT_PREVALENCE),
    all(secondFeatures$TARGET_SUBJECT_PREVALENCE <= firstFeatures$TARGET_SUBJECT_PREVALENCE),
    all(secondFeatures$CONTROL_SUBJECT_PREVALENCE <= firstFeatures$CONTROL_SUBJECT_PREVALENCE))
  stacked <- getDataFeatures(secondView, comparisonNames, occurrence = c(NA,1L,2L))
  stopifnot(nrow(stacked) == 3L * nrow(beforeMapping),
    setequal(unique(stacked$OCCURRENCE), c(NA_integer_,1L,2L)),
    setequal(stacked$CONCEPT_ID, beforeMapping$CONCEPT_ID))
  restoredBeforeMapping <- getDataFeatures(setOccurrenceMode(secondView, NA), comparisonNames)
  stopifnot(isTRUE(all.equal(restoredBeforeMapping[binaryColumns], beforeMapping[binaryColumns])),
    identical(setOccurrenceMode(secondView, NA)$data_patients, study$data_patients))
  # Continue with the first view selected so the saved mode is explicit below.
  study <- firstView

  # Both source IDs occur in lc500: radiotherapy and treatment planning.
  sourceIds <- c(4008211, 4176729)
  destinationId <- -1001
  stopifnot(all(sourceIds %in% study$target$data_patients$CONCEPT_ID))
  expectedControl <- vapply(comparisonNames, function(name) {
    rows <- study$comparisons[[name]]$control$data_patients
    length(unique(rows$PERSON_ID[rows$CONCEPT_ID %in% sourceIds & rows$ABSTRACTION_LEVEL == -1]))
  }, integer(1))
  oldSettings <- lapply(study$comparisons, function(branch) branch$config[c("runChi2YTests", "runLogitTests")])
  study <- applyConceptMapping(study, data.frame(
    CONCEPT_ID = sourceIds, NEW_CONCEPT_ID = destinationId,
    NEW_CONCEPT_NAME = "Radiotherapy and planning"
  ))
  afterMapping <- showViews(study, "After the shared mapping", "features_after_mapping.csv")
  for (name in comparisonNames) {
    branch <- study$comparisons[[name]]
    mapped <- branch$data_features[branch$data_features$CONCEPT_ID == destinationId & branch$data_features$ABSTRACTION_LEVEL == -1, , drop = FALSE]
    stopifnot(nrow(mapped) == 1L, mapped$CONTROL_SUBJECT_COUNT == expectedControl[[name]],
      !any(sourceIds %in% branch$data_features$CONCEPT_ID),
      !any(sourceIds %in% branch$control$data_patients$CONCEPT_ID),
      identical(branch$config[c("runChi2YTests", "runLogitTests")], oldSettings[[name]]),
      any(is.finite(branch$data_features$CHI2Y_P_VALUE)))
  }
  stopifnot(!any(sourceIds %in% study$target$data_patients$CONCEPT_ID))

  # Remove ONE failed CHI2Y concept, if available. A missing test is not FALSE.
  # The explicitly named manual fallback keeps this example usable if the bundled
  # sample changes; its reason does not claim statistical support.
  features <- getDataFeatures(study, comparison = "control_subset")
  candidateRows <- which(!is.na(features$CHI2Y) & !features$CHI2Y & features$CONCEPT_ID != destinationId)
  sourceComparison <- "control_subset"
  reason <- "CHI2Y is FALSE in the control_subset demonstration comparison"
  if (!length(candidateRows)) {
    candidateRows <- which(features$CONCEPT_ID != destinationId)
    reason <- "Manual demonstration exclusion; no CHI2Y-FALSE concept was available"
    sourceComparison <- NULL
    message(reason)
  }
  if (!length(candidateRows)) stop("The bundled example needs another retained concept for the exclusion demonstration.")
  decision <- features[candidateRows[[1L]], c("CONCEPT_ID","ABSTRACTION_LEVEL","HERITAGE"), drop = FALSE]
  removedId <- decision$CONCEPT_ID[[1L]]
  fullKey <- function(frame) paste(frame$CONCEPT_ID, frame$ABSTRACTION_LEVEL, frame$HERITAGE, sep = "\r")
  removedKey <- fullKey(decision)
  targetMembers <- study$target$data_initial$SUBJECT_ID
  controlMembers <- lapply(study$comparisons, function(branch) branch$control$data_initial$SUBJECT_ID)
  survivingTests <- lapply(study$comparisons, function(branch) {
    branch$data_features[fullKey(branch$data_features) != removedKey, , drop = FALSE]
  })
  study <- removeConcepts(study, conceptIds = removedId, reason = reason, sourceComparison = sourceComparison,
    abstractionLevel = decision$ABSTRACTION_LEVEL[[1L]], heritage = decision$HERITAGE[[1L]])
  for (name in comparisonNames) {
    branch <- study$comparisons[[name]]
    stopifnot(!removedKey %in% fullKey(branch$data_features),
      !removedKey %in% fullKey(branch$control$data_patients),
      identical(branch$control$data_initial$SUBJECT_ID, controlMembers[[name]]),
      isTRUE(all.equal(branch$data_features, survivingTests[[name]], check.attributes = FALSE)))
  }
  stopifnot(!removedKey %in% fullKey(study$target$data_patients),
    identical(study$target$data_initial$SUBJECT_ID, targetMembers),
    any(fullKey(study$concept_log) == removedKey & study$concept_log$reason == reason &
      study$concept_log$OCCURRENCE == 1L))
  cat("\nRecorded concept decision\n")
  print(study$concept_log[setdiff(names(study$concept_log), "evidence")])
  showViews(study, "After the global exclusion", "features_after_removal.csv")

  # Switches update all compatible fields; both saved feature views remain intact.
  for (name in comparisonNames) {
    selected <- setActiveComparison(study, name)
    expected <- getDataFeatures(study, name)
    expected$comparison <- NULL
    observed <- selected$data_features
    rownames(observed) <- rownames(expected) <- NULL
    stopifnot(isTRUE(all.equal(observed, expected)))
  }
  study <- setActiveComparison(study, "control_subset")
  saveCohortContrastStudy(study, file.path(outputPath, "patient_study"))
  loaded <- loadCohortContrastStudy("patient_study", pathToResults = outputPath)
  stopifnot(identical(names(loaded$comparisons), comparisonNames),
    identical(loaded$occurrenceMode, "first"),
    isTRUE(all.equal(loaded$concept_log, study$concept_log, check.attributes = FALSE)))
  for (name in comparisonNames) {
    stopifnot(isTRUE(all.equal(loaded$comparisons[[name]]$data_features,
      study$comparisons[[name]]$data_features, check.attributes = FALSE)))
  }
  restoredAll <- setOccurrenceMode(loaded, "all")
  stopifnot(all(is.na(getDataFeatures(restoredAll, comparisonNames)$OCCURRENCE)),
    any(lengths(restoredAll$data_patients$TIME_TO_EVENT) > 1L),
    !removedKey %in% fullKey(restoredAll$target$data_patients))

  summary <- NULL
  if (includePython) {
    # Use an EXISTING Python environment. Nothing is installed or opened.
    python <- Sys.getenv("CC_DEMO_PYTHON_PATH", Sys.which("python3"))
    if (!nzchar(python)) stop("Set CC_DEMO_PYTHON_PATH to an existing Python with the package requirements.")
    configurePython(pythonPath = python, createVenv = FALSE)
    export <- precomputeSummary(loaded, outputPath = file.path(outputPath, "summary"),
      clusterKValues = 2, conceptLimit = Inf, minCellCount = 5)
    summary <- readSummary(export$outputPath)
    stopifnot(identical(names(summary$comparisons), comparisonNames),
      identical(summary$occurrenceMode, "first"),
      all(getDataFeatures(summary, comparisonNames)$OCCURRENCE == 1L),
      all(is.na(getDataFeatures(summary, comparisonNames, occurrence = "all")$OCCURRENCE)),
      !"evidence" %in% names(summary$concept_log),
      !removedKey %in% fullKey(getDataFeatures(summary, comparisonNames)))
    secondSummary <- setOccurrenceMode(summary, 2L)
    stopifnot(all(getDataFeatures(secondSummary, comparisonNames)$OCCURRENCE == 2L),
      identical(secondSummary$activeComparison, summary$activeComparison),
      !removedKey %in% fullKey(getDataFeatures(secondSummary, comparisonNames)))
    print(summary)
    html <- file.path(outputPath, "control_subset.html")
    plot <- createViewerCompositePlot(summary, comparison = "control_subset",
      timing = "first", showAge = TRUE, showMale = TRUE, outputPath = html, python = python)
    stopifnot(file.exists(html), identical(plot$comparison, "control_subset"))
    secondHtml <- file.path(outputPath, "control_subset_occurrence2.html")
    secondPlot <- createViewerCompositePlot(secondSummary, comparison = "control_subset",
      showAge = TRUE, showMale = TRUE, outputPath = secondHtml, python = python)
    stopifnot(file.exists(secondHtml), identical(secondPlot$comparison, "control_subset"),
      identical(as.integer(secondPlot$OCCURRENCE), 2L))
  } else {
    message("R-only demonstration passed. Set CC_DEMO_PYTHON=true and rerun into a fresh folder to add summaries and HTML.")
  }
  cat("\nDemonstration outputs: ", outputPath, "\n", sep = "")
  invisible(list(outputPath = outputPath, study = loaded, summary = summary,
    beforeMapping = beforeMapping, secondOccurrences = secondFeatures,
    afterMapping = afterMapping, removedConceptId = removedId, removedConceptKey = decision))
}

releaseCandidateDemo <- runReleaseCandidateDemo()
