# Versioned persistence helpers. Branch folders deliberately contain flat legacy
# projections, so older readers can inspect one comparison without recursion.
hasComparisonStudy <- function(data) {
  is.list(data) && isTRUE(as.integer(data$schemaVersion)[1] == 2L) &&
    is.list(data$target) && is.list(data$comparisons)
}

validateComparisonDiskName <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !grepl("^[A-Za-z][A-Za-z0-9_-]*$", name)) {
    stop("Invalid comparison name in study manifest.", call. = FALSE)
  }
  name
}

readComparisonManifest <- function(path, mode = NULL) {
  file <- file.path(path, "comparison_manifest.json")
  if (!file.exists(file)) return(NULL)
  rejectComparisonFileLinks(file)
  manifest <- tryCatch(jsonlite::fromJSON(file, simplifyVector = FALSE),
    error = function(e) stop("Could not read comparison_manifest.json: ", conditionMessage(e), call. = FALSE))
  if (!is.list(manifest) || !identical(as.integer(manifest$schema_version), 2L) ||
      !is.character(manifest$mode) || length(manifest$mode) != 1L ||
      !manifest$mode %in% c("patient", "summary") || !is.list(manifest$comparisons)) {
    stop("Invalid comparison manifest schema.", call. = FALSE)
  }
  if (!is.null(mode) && !identical(manifest$mode, mode)) {
    stop("Expected a ", mode, " comparison study, found ", manifest$mode, ".", call. = FALSE)
  }
  names <- vapply(manifest$comparisons, function(entry) {
    if (!is.list(entry)) stop("Invalid comparison manifest entry.", call. = FALSE)
    name <- validateComparisonDiskName(entry$name)
    if (!identical(entry$path, paste0("comparisons/", name))) {
      stop("Unsafe comparison path in study manifest.", call. = FALSE)
    }
    comparisonDiskFolder(path, name)
    name
  }, character(1))
  if (anyDuplicated(names)) stop("Duplicate comparison names in study manifest.", call. = FALSE)
  active <- manifest$active_comparison
  if (length(names) && (!is.character(active) || length(active) != 1L || !active %in% names)) {
    stop("The active comparison is absent from the study manifest.", call. = FALSE)
  }
  if (!length(names) && !is.null(active)) stop("An empty study cannot have an active comparison.", call. = FALSE)
  occurrence <- manifest$occurrence_mode
  if (!is.null(manifest$time_origin_days)) {
    manifest$time_origin_days <- validateTimeOriginDays(manifest$time_origin_days, "manifest time_origin_days")
  }
  if (!is.null(occurrence) && (!is.character(occurrence) || length(occurrence) != 1L ||
      !occurrence %in% comparisonOccurrenceModes())) stop("Invalid occurrence mode in study manifest.", call. = FALSE)
  views <- manifest$occurrence_views
  if (!is.null(views)) {
    if (!is.list(views) || is.null(names(views)) || anyDuplicated(names(views)) ||
        !all(c("all", "first") %in% names(views)) ||
        !all(names(views) %in% comparisonOccurrenceModes()) ||
        (is.null(occurrence) || !occurrence %in% names(views)) ||
        (manifest$mode == "patient" && !identical(manifest$occurrence_view_type, "features"))) {
      stop("Occurrence views must declare supported all and first folders, with feature-only views for patient studies.", call. = FALSE)
    }
    for (name in names(views)) {
      if (!identical(views[[name]], paste0("occurrences/", name))) {
        stop("Unsafe occurrence path in study manifest.", call. = FALSE)
      }
      occurrenceDiskFolder(path, name)
    }
  }
  manifest
}

comparisonOccurrenceModes <- function() c("all", "first", as.character(2:10))

occurrenceDiskFolder <- function(root, mode) {
  if (!is.character(mode) || length(mode) != 1L || is.na(mode) || !mode %in% comparisonOccurrenceModes()) {
    stop("Unknown occurrence mode.", call. = FALSE)
  }
  base <- normalizePath(root, winslash = "/", mustWork = TRUE)
  folder <- file.path(base, "occurrences", mode)
  rejectComparisonFileLinks(c(file.path(base, "occurrences"), folder))
  if (dir.exists(folder) && !startsWith(normalizePath(folder, winslash = "/", mustWork = TRUE),
                                        paste0(base, "/occurrences/"))) {
    stop("Occurrence folder escapes its study directory.", call. = FALSE)
  }
  folder
}

validateOccurrenceFeatures <- function(features, mode, required = TRUE) {
  if (!is.data.frame(features) || !"OCCURRENCE" %in% names(features)) {
    if (required) stop("Occurrence feature view is missing its OCCURRENCE column.", call. = FALSE)
    return(invisible(NULL))
  }
  expected <- occurrenceNumber(mode)
  actual <- features$OCCURRENCE
  valid <- if (is.na(expected)) is.na(actual) else !is.na(actual) & actual == expected
  if (!all(valid)) stop("Occurrence feature values do not match their manifest mode.", call. = FALSE)
  if ("ORDINAL" %in% names(features) && !isTRUE(all.equal(
      as.integer(features$ORDINAL), as.integer(actual), check.attributes = FALSE))) {
    stop("ORDINAL must agree with the public OCCURRENCE column.", call. = FALSE)
  }
  invisible(NULL)
}

rejectComparisonFileLinks <- function(paths) {
  links <- Sys.readlink(paths)
  if (any(!is.na(links) & nzchar(links))) {
    stop("Comparison study files must not be symbolic links.", call. = FALSE)
  }
  invisible(NULL)
}

comparisonDiskFolder <- function(root, name) {
  name <- validateComparisonDiskName(name)
  base <- normalizePath(root, winslash = "/", mustWork = TRUE)
  folder <- file.path(base, "comparisons", name)
  # Reject symlinks, including a symlinked comparisons directory. A syntactically
  # safe relative path must not resolve outside the selected study.
  for (part in c(file.path(base, "comparisons"), folder)) {
    link <- Sys.readlink(part)
    if (!is.na(link) && nzchar(link)) stop("Comparison folders must not be symbolic links.", call. = FALSE)
  }
  if (dir.exists(folder)) {
    actual <- normalizePath(folder, winslash = "/", mustWork = TRUE)
    if (!startsWith(actual, paste0(base, "/comparisons/"))) {
      stop("Comparison folder escapes its study directory.", call. = FALSE)
    }
  }
  folder
}

writeComparisonJson <- function(object, path) {
  jsonlite::write_json(object, path, auto_unbox = TRUE, pretty = TRUE,
                       null = "null", na = "null", dataframe = "rows", digits = NA)
}

readComparisonState <- function(path) {
  if (!file.exists(path)) stop("Comparison study is missing ", basename(path), ".", call. = FALSE)
  rejectComparisonFileLinks(path)
  state <- tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE),
    error = function(e) stop("Could not read ", basename(path), ": ", conditionMessage(e), call. = FALSE))
  if (!is.list(state)) stop("Invalid comparison state in ", basename(path), ".", call. = FALSE)
  state
}

serializeComparisonTiming <- function(column, chunkSize = 512L) {
  result <- rep(NA_character_, length(column))
  kind <- vapply(column, function(value) {
    if (is.null(value)) return("null")
    # Preserve the established serializer for named/classed/nested values.
    if (!is.null(attributes(value))) return("fallback")
    if (typeof(value) %in% c("integer", "double")) return("numeric")
    if (is.logical(value)) return("logical")
    "fallback"
  }, character(1))
  result[kind == "null"] <- "null"
  for (type in c("numeric", "logical")) {
    allRows <- which(kind == type)
    if (!length(allRows)) next
    for (offset in seq.int(1L, length(allRows), by = chunkSize)) {
      rows <- allRows[seq.int(offset, min(length(allRows), offset + chunkSize - 1L))]
      values <- unlist(column[rows], use.names = FALSE)
      sizes <- lengths(column[rows])
      ends <- cumsum(sizes)
      starts <- ends - sizes + 1L
      encoded <- tryCatch(as.character(jsonlite::toJSON(values, auto_unbox = FALSE, na = "null")),
        error = function(error) NULL, warning = function(warning) NULL)
      # Only plain numeric/logical scalars enter this batch. Their jsonlite
      # tokens contain no commas, so row boundaries follow the original sizes.
      tokens <- if (is.null(encoded) || length(encoded) != 1L) NULL else if (length(values)) {
        strsplit(substr(encoded, 2L, nchar(encoded) - 1L), ",", fixed = TRUE)[[1L]]
      } else character()
      if (is.null(tokens) || length(tokens) != length(values)) {
        result[rows] <- vapply(column[rows], function(value) {
          as.character(jsonlite::toJSON(value, auto_unbox = FALSE, na = "null"))
        }, character(1))
        next
      }
      encodedRows <- character(length(rows))
      encodedRows[sizes == 0L] <- "[]"
      singletons <- sizes == 1L
      encodedRows[singletons] <- paste0("[", tokens[starts[singletons]], "]")
      multiple <- which(sizes > 1L)
      encodedRows[multiple] <- vapply(multiple, function(i) {
        paste0("[", paste(tokens[seq.int(starts[[i]], ends[[i]])], collapse = ","), "]")
      }, character(1))
      result[rows] <- encodedRows
    }
  }
  for (i in which(kind == "fallback")) {
    result[[i]] <- as.character(jsonlite::toJSON(column[[i]], auto_unbox = FALSE, na = "null"))
  }
  names(result) <- names(column)
  result
}

prepareComparisonParquet <- function(table) {
  table <- data.table::copy(table)
  if ("TIME_TO_EVENT" %in% names(table) && is.list(table$TIME_TO_EVENT)) {
    table$TIME_TO_EVENT <- serializeComparisonTiming(table$TIME_TO_EVENT)
  }
  prepareForNanoparquet(table)
}

writeComparisonTable <- function(table, path) {
  if (is.data.frame(table) && length(names(table))) {
    prepared <- prepareComparisonParquet(table)
    nanoparquet::write_parquet(prepared, path,
      encoding = featureTimingParquetEncoding(prepared, path),
      row_groups = if (nrow(table) == 0L) 1L else NULL)
  }
}

writeLegacyStudyFolder <- function(data, path, studyName = NULL) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, mode = "0700")
  data <- data.table::copy(data)
  for (component in c("data_patients", "data_features")) {
    if (is.data.frame(data[[component]])) data[[component]] <- prepareComparisonParquet(data[[component]])
  }
  if (is.data.frame(data$selectedFeatureData$selectedFeatures)) {
    data$selectedFeatureData$selectedFeatures <- prepareComparisonParquet(data$selectedFeatureData$selectedFeatures)
  }
  emptySelection <- data$selectedFeatureData$selectedFeatures
  if (is.data.frame(emptySelection) && nrow(emptySelection) == 0L) {
    data$selectedFeatureData$selectedFeatures <- NULL
  }
  writeStudyStateArtifacts(data, studyPath = path, studyName = studyName)
  if (is.data.frame(emptySelection) && nrow(emptySelection) == 0L) {
    writeComparisonTable(emptySelection, file.path(path, "selected_features.parquet"))
  }
  writeParquetComponents(data, outputDir = path, verbose = FALSE)
  for (component in c("data_patients", "data_initial", "data_person", "data_features")) {
    if (is.data.frame(data[[component]]) && nrow(data[[component]]) == 0L) {
      writeComparisonTable(data[[component]], file.path(path, paste0(component, ".parquet")))
    }
  }
  invisible(path)
}

writeOccurrenceFeatureViews <- function(data, path) {
  modes <- occurrenceAvailableModes(data)
  active <- studyOccurrenceMode(data)
  if (!active %in% modes) modes <- comparisonOccurrenceModes()[comparisonOccurrenceModes() %in% c(modes, active)]
  views <- stats::setNames(as.list(paste0("occurrences/", modes)), modes)
  context <- prepareOccurrenceViews(data)
  reportStudyProgress("save_study", 0L, length(modes), "occurrence_views")
  for (mode in modes) {
    selected <- occurrenceView(context, mode)
    folder <- occurrenceDiskFolder(path, mode)
    dir.create(folder, recursive = TRUE, mode = "0700")
    entries <- lapply(names(selected$comparisons), function(name) {
      branch <- selected$comparisons[[name]]
      destination <- comparisonDiskFolder(folder, name)
      dir.create(destination, recursive = TRUE, mode = "0700")
      validateOccurrenceFeatures(branch$data_features, mode)
      writeComparisonTable(branch$data_features, file.path(destination, "data_features.parquet"))
      selection <- branch$selectedFeatureData
      selectedFeatures <- selection$selectedFeatures
      if (!is.data.frame(selectedFeatures) || !length(names(selectedFeatures))) {
        selectedFeatures <- branch$data_features[FALSE, , drop = FALSE]
      }
      writeComparisonTable(selectedFeatures, file.path(destination, "selected_features.parquet"))
      writeComparisonJson(list(selectedFeatureNames = unname(as.character(selection$selectedFeatureNames)),
        selectedFeatureIds = selection$selectedFeatureIds), file.path(destination, "selected_feature_data.json"))
      writeComparisonJson(branch$config, file.path(destination, "config.json"))
      list(name = name, path = paste0("comparisons/", name), revision = data$comparisons[[name]]$revision)
    })
    if (!length(entries)) {
      dir.create(file.path(folder, "target"), mode = "0700")
      writeComparisonTable(selected$data_features, file.path(folder, "target", "data_features.parquet"))
    }
    writeComparisonJson(list(schema_version = 2L, mode = "patient", feature_only = TRUE,
      active_comparison = data$activeComparison, comparisons = entries,
      time_origin_days = if (length(timeOriginSettings(data))) studyTimeOriginDays(data) else NULL,
      occurrence_mode = mode), file.path(folder, "comparison_manifest.json"))
    reportStudyProgress("save_study", match(mode, modes), length(modes), "occurrence_views")
    rm(selected)
  }
  views
}

readOccurrenceFeatureViews <- function(path, manifest) {
  if (is.null(manifest$occurrence_views)) return(NULL)
  views <- list()
  expectedNames <- vapply(manifest$comparisons, function(entry) entry$name, character(1))
  for (mode in names(manifest$occurrence_views)) {
    folder <- occurrenceDiskFolder(path, mode)
    sidecar <- readComparisonManifest(folder, "patient")
    if (is.null(sidecar) || !isTRUE(sidecar$feature_only) || !is.null(sidecar$occurrence_views) ||
        !identical(sidecar$occurrence_mode, mode) ||
        !setequal(vapply(sidecar$comparisons, function(entry) entry$name, character(1)), expectedNames)) {
      stop("Occurrence feature sidecars must match their mode and comparison names.", call. = FALSE)
    }
    if (!is.null(sidecar$time_origin_days) && !is.null(manifest$time_origin_days) &&
        sidecar$time_origin_days != manifest$time_origin_days) {
      stop("Occurrence feature time origin does not match its study manifest.", call. = FALSE)
    }
    branches <- list()
    for (name in expectedNames) {
      destination <- comparisonDiskFolder(folder, name)
      rejectComparisonFileLinks(list.files(destination, full.names = TRUE, all.files = TRUE, no.. = TRUE))
      features <- readStudyParquetComponent(destination, "data_features")
      validateOccurrenceFeatures(features, mode)
      selection <- loadSelectedFeatureData(destination)
      if (!is.list(selection)) stop("Occurrence feature sidecar is missing its selection.", call. = FALSE)
      validateOccurrenceFeatures(selection$selectedFeatures, mode)
      branches[[name]] <- list(data_features = features, selectedFeatureData = selection,
        config = readComparisonState(file.path(destination, "config.json")))
      studyTimeOriginDays(list(config = branches[[name]]$config,
        timeOriginDays = manifest$time_origin_days,
        metadata = list(time_origin_days = sidecar$time_origin_days)))
    }
    if (!length(expectedNames)) {
      rejectComparisonFileLinks(c(file.path(folder, "target"), file.path(folder, "target", "data_features.parquet")))
      features <- readStudyParquetComponent(file.path(folder, "target"), "data_features")
      validateOccurrenceFeatures(features, mode)
      branches$target <- list(data_features = features)
    }
    views[[mode]] <- branches
  }
  views
}

writeComparisonStudyArtifacts <- function(data, path, studyName, normalized = FALSE) {
  if (!isTRUE(normalized)) data <- ensureComparisonStudy(data)
  if (length(data$comparisons)) {
    writeLegacyStudyFolder(comparisonAsLegacy(data, data$activeComparison), path, studyName)
    # The root is exactly the active legacy projection. Reuse its prepared
    # files before adding canonical-only artifacts to the root directory.
    activeFolder <- comparisonDiskFolder(path, data$activeComparison)
    dir.create(activeFolder, recursive = TRUE, mode = "0700")
    prepared <- list.files(path, full.names = TRUE, all.files = TRUE, no.. = TRUE)
    prepared <- prepared[!dir.exists(prepared)]
    if (!all(file.copy(prepared, activeFolder, overwrite = FALSE))) {
      stop("Could not prepare the active comparison artifacts.", call. = FALSE)
    }
  }
  targetPath <- file.path(path, "target")
  dir.create(targetPath, mode = "0700", showWarnings = FALSE)
  for (component in c("data_patients", "data_initial", "data_person")) {
    writeComparisonTable(data$target[[component]], file.path(targetPath, paste0(component, ".parquet")))
  }
  if (!length(data$comparisons)) {
    writeComparisonTable(data$data_features, file.path(targetPath, "data_features.parquet"))
  }
  writeComparisonTable(data$target$cohort_table, file.path(targetPath, "cohort_table.parquet"))
  targetState <- data$target[setdiff(names(data$target), c("data_patients", "data_initial", "data_person", "cohort_table"))]
  writeComparisonJson(targetState, file.path(targetPath, "target_state.json"))
  writeComparisonTable(data$concept_log, file.path(path, "concept_log.parquet"))
  writeComparisonTable(data$complementaryMappingTable, file.path(path, "complementaryMappingTable.parquet"))
  # Concepts are shared even when the study has no comparison yet.
  if (is.list(data$conceptsData)) {
    for (name in intersect(c("concept", "concept_ancestor"), names(data$conceptsData))) {
      writeComparisonTable(data$conceptsData[[name]], file.path(path, paste0("concepts_", name, ".parquet")))
    }
  }
  entries <- lapply(names(data$comparisons), function(name) {
    branch <- data$comparisons[[name]]
    folder <- comparisonDiskFolder(path, name)
    if (!identical(name, data$activeComparison)) writeLegacyStudyFolder(comparisonAsLegacy(data, name), folder, studyName)
    writeComparisonTable(branch$control$data_patients, file.path(folder, "control_data_patients.parquet"))
    state <- branch[setdiff(names(branch), c("control", "data_features", "selectedFeatureData", "config", "testedConcepts",
      "occurrenceBaseFeatures", "occurrenceFeatures", "occurrenceSelections"))]
    writeComparisonJson(state, file.path(folder, "comparison_state.json"))
    writeComparisonTable(branch$testedConcepts, file.path(folder, "tested_concepts.parquet"))
    if (is.data.frame(branch$control$cohort_table)) {
      writeComparisonTable(branch$control$cohort_table, file.path(folder, "control_cohort_table.parquet"))
    }
    list(name = name, path = paste0("comparisons/", name), revision = branch$revision)
  })
  views <- writeOccurrenceFeatureViews(data, path)
  manifest <- list(schema_version = 2L, mode = "patient", active_comparison = data$activeComparison,
                   comparisons = entries, revision = data$revision,
                   target_revision = data$target$revision, coverage = data$target$coverage,
                   time_origin_days = if (length(timeOriginSettings(data))) studyTimeOriginDays(data) else NULL,
                   occurrence_mode = studyOccurrenceMode(data), occurrence_view_type = "features",
                   occurrence_views = views)
  writeComparisonJson(manifest, file.path(path, "comparison_manifest.json"))
  invisible(path)
}

readComparisonStudyFolder <- function(path) {
  manifest <- readComparisonManifest(path, "patient")
  if (is.null(manifest)) stop("Missing comparison manifest.", call. = FALSE)
  if (isTRUE(manifest$feature_only)) stop("This occurrence folder contains features only. Load its parent patient study.", call. = FALSE)
  targetPath <- file.path(path, "target")
  link <- Sys.readlink(targetPath)
  if (!is.na(link) && nzchar(link)) stop("The shared target folder must not be a symbolic link.", call. = FALSE)
  rejectComparisonFileLinks(list.files(targetPath, full.names = TRUE, all.files = TRUE, no.. = TRUE))
  rejectComparisonFileLinks(file.path(path, c("concept_log.parquet", "complementaryMappingTable.parquet",
    "concepts_concept.parquet", "concepts_concept_ancestor.parquet")))
  state <- readComparisonState(file.path(targetPath, "target_state.json"))
  target <- c(list(data_patients = readStudyParquetComponent(targetPath, "data_patients"),
                   data_initial = readStudyParquetComponent(targetPath, "data_initial"),
                   data_person = readStudyParquetComponent(targetPath, "data_person")), state)
  for (component in c("data_patients", "data_initial", "data_person")) {
    if (!is.data.frame(target[[component]])) stop("Shared target is missing ", component, ".parquet.", call. = FALSE)
  }
  cohort <- readStudyParquetComponent(targetPath, "cohort_table")
  if (!is.null(cohort)) target$cohort_table <- cohort
  originManifest <- manifest
  originManifest$time_origin_days <- studyTimeOriginDays(list(
    timeOriginDays = manifest$time_origin_days, target = target))
  occurrenceViews <- readOccurrenceFeatureViews(path, originManifest)
  comparisons <- list()
  activeFlat <- NULL
  for (entry in manifest$comparisons) {
    folder <- comparisonDiskFolder(path, entry$name)
    rejectComparisonFileLinks(list.files(folder, full.names = TRUE, all.files = TRUE, no.. = TRUE))
    flat <- readLegacyStudyFolder(folder, basename(path))
    if (identical(entry$name, manifest$active_comparison)) activeFlat <- flat
    branchState <- readComparisonState(file.path(folder, "comparison_state.json"))
    branchState$testedConcepts <- readStudyParquetComponent(folder, "tested_concepts")
    control <- list(
      data_patients = flat$data_patients[as.character(flat$data_patients$COHORT_DEFINITION_ID) %in% c("control", "1"), , drop = FALSE],
      data_initial = flat$data_initial[as.character(flat$data_initial$COHORT_DEFINITION_ID) %in% c("control", "1"), , drop = FALSE])
    canonicalControl <- readStudyParquetComponent(folder, "control_data_patients")
    if (!is.null(canonicalControl)) control$data_patients <- canonicalControl
    else if (!is.null(manifest$occurrence_mode) && manifest$occurrence_mode != "all") {
      stop("An occurrence study is missing canonical control patient records.", call. = FALSE)
    }
    ids <- as.character(control$data_initial$SUBJECT_ID)
    control$data_person <- flat$data_person[as.character(flat$data_person$PERSON_ID) %in% ids, , drop = FALSE]
    cohort <- readStudyParquetComponent(folder, "control_cohort_table")
    if (!is.null(cohort)) control$cohort_table <- cohort
    config <- readJsonFileIfExists(file.path(folder, "config.json"))
    if (!is.list(config)) config <- flat$config
    comparisons[[entry$name]] <- c(list(control = control, data_features = flat$data_features,
      selectedFeatureData = flat$selectedFeatureData, config = config), branchState)
    if (!is.null(occurrenceViews)) {
      selected <- occurrenceViews[[manifest$occurrence_mode]][[entry$name]]
      for (field in names(selected)) comparisons[[entry$name]][[field]] <- selected[[field]]
      comparisons[[entry$name]]$occurrenceBaseFeatures <- occurrenceViews$all[[entry$name]]$data_features
    }
  }
  active <- manifest$active_comparison
  if (length(comparisons)) {
    data <- activeFlat
  } else {
    features <- readStudyParquetComponent(targetPath, "data_features")
    if (!is.null(occurrenceViews)) features <- occurrenceViews[[manifest$occurrence_mode]]$target$data_features
    if (is.null(features)) features <- targetComparisonFeatures(target)
    data <- list(data_patients = target$data_patients, data_initial = target$data_initial,
      data_person = target$data_person, data_features = features, config = target$config)
  }
  data$schemaVersion <- 2L
  data$target <- target
  data$comparisons <- comparisons
  data$activeComparison <- active
  data$revision <- manifest$revision
  if (!is.null(manifest$time_origin_days)) data$timeOriginDays <- manifest$time_origin_days
  origin <- studyTimeOriginDays(data)
  if (length(timeOriginSettings(data))) {
    data <- updateTimeOriginSettings(data, origin)
    data$target <- updateTimeOriginSettings(data$target, origin)
    for (name in names(data$comparisons)) {
      data$comparisons[[name]]$control <- updateTimeOriginSettings(data$comparisons[[name]]$control, origin)
    }
  }
  data$occurrenceMode <- if (is.null(manifest$occurrence_mode)) "all" else manifest$occurrence_mode
  if (!length(comparisons)) {
    data$data_patients <- occurrencePatients(target$data_patients, data$occurrenceMode)
  }
  data$concept_log <- readStudyParquetComponent(path, "concept_log")
  if (is.null(data$concept_log)) data$concept_log <- data.frame()
  data$complementaryMappingTable <- readStudyParquetComponent(path, "complementaryMappingTable")
  if (is.null(data$complementaryMappingTable)) data$complementaryMappingTable <- emptyComplementaryMappingTable()
  data$conceptsData <- loadConceptsData(path)
  data <- createCohortContrastObject(data)
  if (length(comparisons)) projectActiveComparison(data) else data
}

# Summary log exports are concept decisions, never patient/event evidence.
summaryConceptLog <- function(log) {
  if (!is.data.frame(log)) return(data.frame())
  allowed <- c("operation_id", "operationId", "operation", "action", "timestamp", "createdAt",
    "CONCEPT_ID", "CONCEPT_NAME", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME", "ABSTRACTION_LEVEL",
    "HERITAGE", "OCCURRENCE", "reason", "scope", "comparison", "comparison_name", "source_comparison", "sourceComparison", "sourceRevision",
    "revision", "targetRevision", "comparisonRevision", "source_revision", "statistical_revision")
  log <- as.data.frame(log[intersect(allowed, names(log))])
  log[vapply(log, function(column) !is.list(column), logical(1))]
}

comparisonFeatureSummary <- function(flat, minCellCount) {
  features <- data.table::copy(as.data.frame(flat$data_features))
  allowed <- c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE",
    "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
    "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO", "CHI2Y", "CHI2Y_P_VALUE",
    "LOGITTEST", "LOGITTEST_P_VALUE", "OCCURRENCE")
  features <- features[intersect(allowed, names(features))]
  statistical <- setdiff(names(features), c("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE", "OCCURRENCE"))
  if (isTRUE(minCellCount > 1)) {
    redact <- rep(FALSE, nrow(features))
    for (cohort in c("target", "control")) {
      name <- paste0(toupper(cohort), "_SUBJECT_COUNT")
      if (!name %in% names(features)) next
      ids <- flat$data_initial$SUBJECT_ID[as.character(flat$data_initial$COHORT_DEFINITION_ID) %in%
        if (cohort == "target") c("target", "2") else c("control", "1")]
      count <- features[[name]]
      complement <- length(unique(as.character(ids))) - count
      redact <- redact | (!is.na(count) & count > 0 & count < minCellCount) |
        (!is.na(complement) & complement > 0 & complement < minCellCount)
    }
    for (name in statistical) features[[name]][redact] <- NA
  }
  features
}

validateComparisonSummaryDestination <- function(path) {
  if (!dir.exists(path)) return(invisible(NULL))
  if (any(file.exists(file.path(path, c("data_patients.parquet", "data_initial.parquet", "data_person.parquet"))))) {
    stop("`outputPath` contains patient-level study files. Choose a separate summary folder.", call. = FALSE)
  }
  manifest <- readComparisonManifest(path)
  if (!is.null(manifest) && manifest$mode != "summary") {
    stop("`outputPath` is a patient-level comparison study.", call. = FALSE)
  }
  known <- "^(concept_summaries|ordinal_summaries|first_occurrence_summaries|occurrence_counts|patient_burden|pairwise_timing|complementaryMappingTable|data_features_summary|concept_log|clustering_k[0-9]+_(summary|pairwise_overlap|patient_burden))\\.parquet$"
  files <- list.files(path, all.files = TRUE, no.. = TRUE)
  permitted <- grepl(known, files) | files %in% c("metadata.json", "desc.txt", "comparison_manifest.json", paste0(basename(path), ".csv"))
  if (!is.null(manifest)) permitted <- permitted | files == "comparisons"
  if (!is.null(manifest$occurrence_views)) permitted <- permitted | files == "occurrences"
  if (any(!permitted)) {
    stop("The output folder contains unrecognised files. Use an empty summary folder; existing files were not changed.", call. = FALSE)
  }
  invisible(NULL)
}

installComparisonDirectory <- function(stage, path) {
  backup <- NULL
  if (dir.exists(path)) {
    backup <- tempfile(paste0(".", basename(path), "-backup-"), tmpdir = dirname(path))
    if (!file.rename(path, backup)) stop("Could not preserve the previous summary folder.", call. = FALSE)
  }
  if (!file.rename(stage, path)) {
    if (!is.null(backup) && !file.rename(backup, path)) {
      stop("Summary replacement failed; previous data remains at ", backup, call. = FALSE)
    }
    stop("Could not install the new comparison summary folder.", call. = FALSE)
  }
  if (!is.null(backup)) unlink(backup, recursive = TRUE, force = TRUE)
}

rebaseSummaryPaths <- function(value, from, to, windows = .Platform$OS.type == "windows") {
  # Files may already have moved, so compare paths lexically rather than
  # normalizing nonexistent staging files. Windows accepts both separators.
  canonical <- function(path) if (windows) chartr("\\", "/", path) else path
  from <- sub("/+$", "", canonical(from))
  to <- sub("/+$", "", canonical(to))
  key <- function(path) if (windows) tolower(path) else path
  fromKey <- key(from)
  prefix <- paste0(fromKey, "/")
  rebase <- function(item) {
    if (is.list(item)) {
      result <- lapply(item, rebase)
      attributes(result) <- attributes(item)
      return(result)
    }
    if (is.character(item)) {
      paths <- canonical(item)
      keys <- key(paths)
      valid <- !is.na(paths)
      exact <- valid & keys == fromKey
      inside <- valid & startsWith(keys, prefix)
      item[exact] <- to
      item[inside] <- paste0(to, substring(paths[inside], nchar(from) + 1L))
    }
    item
  }
  rebase(value)
}

precomputeComparisonSummary <- function(data, outputPath, options, includeOccurrenceViews = TRUE) {
  if (isTRUE(includeOccurrenceViews)) return(precomputeOccurrenceSummaries(data, outputPath, options))
  options$preserveTargetPopulation <- TRUE
  options$occurrenceMode <- studyOccurrenceMode(data)
  options$timeOriginDays <- studyTimeOriginDays(data)
  data <- ensureComparisonStudy(data)
  validatePatientStudyObject(data)
  if (!length(data$comparisons)) stop("Add a comparison before exporting summaries.", call. = FALSE)
  validateStudyFolderPath(outputPath, "outputPath")
  outputPath <- path.expand(outputPath)
  if (file.exists(outputPath) && !dir.exists(outputPath)) stop("`outputPath` is an existing file.", call. = FALSE)
  validateComparisonSummaryDestination(outputPath)
  parent <- dirname(outputPath)
  if (!dir.exists(parent)) dir.create(parent, recursive = TRUE)
  outputPath <- file.path(normalizePath(parent, winslash = "/", mustWork = TRUE), basename(outputPath))
  stage <- tempfile(paste0(".", basename(outputPath), "-summary-staging-"), tmpdir = dirname(outputPath))
  dir.create(stage, mode = "0700")
  temporaryStudy <- tempfile("cohortcontrast-summary-input-")
  dir.create(temporaryStudy, mode = "0700")
  on.exit(unlink(c(stage, temporaryStudy), recursive = TRUE, force = TRUE), add = TRUE)
  results <- list()
  entries <- list()
  for (name in names(data$comparisons)) {
    flat <- comparisonAsLegacy(data, name)
    source <- file.path(temporaryStudy, name)
    writeLegacyStudyFolder(flat, source, data$config$complName)
    destination <- comparisonDiskFolder(stage, name)
    result <- do.call(precomputeSummaryLegacy, c(list(studyPath = source, outputPath = destination), options))
    # Legacy exports omit a concept table when the view is empty. A bundle needs
    # a typed empty table so its manifest remains readable after global removal.
    emptyView <- !file.exists(file.path(destination, "concept_summaries.parquet"))
    if (emptyView) {
      empty <- data.frame(CONCEPT_ID = character(), CONCEPT_NAME = character(), HERITAGE = character(),
        patient_count = integer(), TARGET_SUBJECT_PREVALENCE = numeric(), CONTROL_SUBJECT_PREVALENCE = numeric(),
        PREVALENCE_DIFFERENCE_RATIO = numeric(), time_min = numeric(), time_max = numeric(),
        time_mean = numeric(), time_median = numeric(), time_q1 = numeric(), time_q3 = numeric(),
        time_kde_x = character(), time_kde_y = character())
      writeComparisonTable(empty, file.path(destination, "concept_summaries.parquet"))
      empty$timing_basis <- character()
      writeComparisonTable(empty, file.path(destination, "first_occurrence_summaries.parquet"))
      result$files$concept_summaries <- file.path(destination, "concept_summaries.parquet")
      result$files$first_occurrence_summaries <- file.path(destination, "first_occurrence_summaries.parquet")
    }
    features <- comparisonFeatureSummary(flat, options$minCellCount)
    featurePath <- file.path(destination, "data_features_summary.parquet")
    writeComparisonTable(features, featurePath)
    metadata <- jsonlite::fromJSON(file.path(destination, "metadata.json"), simplifyVector = FALSE)
    metadata$comparison_name <- name
    metadata$comparison_revision <- data$comparisons[[name]]$revision
    metadata$target_revision <- data$target$revision
    metadata$occurrence_mode <- if (is.null(data$occurrenceMode)) "all" else data$occurrenceMode
    metadata$time_origin_days <- studyTimeOriginDays(data)
    cohortSize <- function(labels) {
      count <- length(unique(as.character(flat$data_initial$SUBJECT_ID[
        as.character(flat$data_initial$COHORT_DEFINITION_ID) %in% labels])))
      if (isTRUE(options$minCellCount > 1) && count > 0 && count < options$minCellCount) NA_integer_ else count
    }
    metadata$demographics$target_patients <- cohortSize(c("target", "2"))
    metadata$demographics$control_patients <- cohortSize(c("control", "1"))
    writeComparisonJson(metadata, file.path(destination, "metadata.json"))
    result$metadata <- metadata
    result$status <- metadata$export_status
    result$files$data_features_summary <- featurePath
    results[[name]] <- result
    entries[[length(entries) + 1L]] <- list(name = name, path = paste0("comparisons/", name),
                                          revision = data$comparisons[[name]]$revision)
  }
  active <- data$activeComparison
  activeFolder <- comparisonDiskFolder(stage, active)
  activeFiles <- list.files(activeFolder, full.names = TRUE, all.files = TRUE, no.. = TRUE)
  if (length(activeFiles) && !all(file.copy(activeFiles, stage, overwrite = TRUE))) {
    stop("Could not materialize the active comparison summary.", call. = FALSE)
  }
  # The legacy CSV filename is based on the branch folder; keep the root name
  # consistent with the root export rather than leaking temporary source names.
  for (csv in list.files(stage, pattern = "\\.csv$", full.names = TRUE)) {
    destination <- file.path(stage, paste0(basename(outputPath), ".csv"))
    if (!identical(csv, destination) && !file.rename(csv, destination)) stop("Could not name summary metadata CSV.", call. = FALSE)
    metadataCsv <- utils::read.csv(destination, stringsAsFactors = FALSE)
    if ("study" %in% names(metadataCsv)) metadataCsv$study <- basename(outputPath)
    utils::write.csv(metadataCsv, destination, row.names = FALSE)
  }
  rootMetadata <- results[[active]]$metadata
  rootMetadata$study_name <- basename(outputPath)
  rootMetadata$original_study_name <- data$config$complName
  rootMetadata$active_comparison <- active
  rootMetadata$export_status$state <- if (any(vapply(results, function(branch) identical(branch$status$state, "partial"), logical(1)))) "partial" else "complete"
  rootMetadata$export_status$comparisons <- lapply(results, function(branch) branch$status)
  writeComparisonJson(rootMetadata, file.path(stage, "metadata.json"))
  writeComparisonTable(summaryConceptLog(data$concept_log), file.path(stage, "concept_log.parquet"))
  manifest <- list(schema_version = 2L, mode = "summary", active_comparison = active,
    comparisons = entries, revision = data$revision, target_revision = data$target$revision,
    time_origin_days = studyTimeOriginDays(data),
    occurrence_mode = if (is.null(data$occurrenceMode)) "all" else data$occurrenceMode)
  writeComparisonJson(manifest, file.path(stage, "comparison_manifest.json"))
  installComparisonDirectory(stage, outputPath)
  results <- rebaseSummaryPaths(results, stage, outputPath)
  rootMetadata <- rebaseSummaryPaths(rootMetadata, stage, outputPath)
  for (name in names(results)) {
    results[[name]]$outputPath <- file.path(outputPath, "comparisons", name)
  }
  result <- results[[active]]
  result$outputPath <- outputPath
  result$metadata <- rootMetadata
  result$files <- lapply(result$files, function(path) file.path(outputPath, basename(path)))
  if (!is.null(result$files$csv)) result$files$csv <- file.path(outputPath, paste0(basename(outputPath), ".csv"))
  result$files$comparison_manifest <- file.path(outputPath, "comparison_manifest.json")
  if (file.exists(file.path(outputPath, "concept_log.parquet"))) result$files$concept_log <- file.path(outputPath, "concept_log.parquet")
  result$comparisons <- results
  result$activeComparison <- active
  result$manifest <- manifest
  result$status <- rootMetadata$export_status
  result$occurrenceMode <- manifest$occurrence_mode
  result
}

precomputeOccurrenceSummaries <- function(data, outputPath, options) {
  data <- ensureComparisonStudy(data)
  validatePatientStudyObject(data)
  if (!length(data$comparisons)) stop("Add a comparison before exporting summaries.", call. = FALSE)
  validateStudyFolderPath(outputPath, "outputPath")
  outputPath <- path.expand(outputPath)
  if (file.exists(outputPath) && !dir.exists(outputPath)) stop("`outputPath` is an existing file.", call. = FALSE)
  validateComparisonSummaryDestination(outputPath)
  parent <- dirname(outputPath)
  if (!dir.exists(parent)) dir.create(parent, recursive = TRUE)
  outputPath <- file.path(normalizePath(parent, winslash = "/", mustWork = TRUE), basename(outputPath))
  stage <- tempfile(paste0(".", basename(outputPath), "-occurrence-staging-"), tmpdir = dirname(outputPath))
  dir.create(stage, mode = "0700")
  on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)
  occurrence <- studyOccurrenceMode(data)
  views <- list()
  modes <- occurrenceAvailableModes(data)
  if (!occurrence %in% modes) modes <- comparisonOccurrenceModes()[comparisonOccurrenceModes() %in% c(modes, occurrence)]
  for (mode in modes) {
    selected <- setOccurrenceMode(data, mode)
    destination <- occurrenceDiskFolder(stage, mode)
    views[[mode]] <- precomputeComparisonSummary(selected, destination, options, includeOccurrenceViews = FALSE)
  }
  selectedPath <- occurrenceDiskFolder(stage, occurrence)
  selectedFiles <- list.files(selectedPath, full.names = TRUE, all.files = TRUE, no.. = TRUE)
  if (!all(file.copy(selectedFiles, stage, recursive = TRUE))) stop("Could not project the selected occurrence summary.", call. = FALSE)
  # Sidecars retain their own names; the root remains the user's named study.
  for (csv in list.files(stage, pattern = "\\.csv$", full.names = TRUE)) {
    destination <- file.path(stage, paste0(basename(outputPath), ".csv"))
    if (!identical(csv, destination) && !file.rename(csv, destination)) stop("Could not name summary metadata CSV.", call. = FALSE)
    metadataCsv <- utils::read.csv(destination, stringsAsFactors = FALSE)
    if ("study" %in% names(metadataCsv)) metadataCsv$study <- basename(outputPath)
    utils::write.csv(metadataCsv, destination, row.names = FALSE)
  }
  metadata <- views[[occurrence]]$metadata
  metadata$study_name <- basename(outputPath)
  metadata$occurrence_mode <- occurrence
  metadata$export_status$occurrence_views <- lapply(views, function(view) view$status)
  if (any(vapply(views, function(view) identical(view$status$state, "partial"), logical(1)))) {
    metadata$export_status$state <- "partial"
  }
  writeComparisonJson(metadata, file.path(stage, "metadata.json"))
  manifest <- views[[occurrence]]$manifest
  manifest$occurrence_views <- stats::setNames(as.list(paste0("occurrences/", modes)), modes)
  writeComparisonJson(manifest, file.path(stage, "comparison_manifest.json"))
  installComparisonDirectory(stage, outputPath)
  views <- rebaseSummaryPaths(views, stage, outputPath)
  prefix <- file.path(outputPath, "occurrences", occurrence)
  result <- rebaseSummaryPaths(views[[occurrence]], prefix, outputPath)
  metadata <- rebaseSummaryPaths(metadata, stage, outputPath)
  metadata <- rebaseSummaryPaths(metadata, prefix, outputPath)
  result$outputPath <- outputPath
  result$metadata <- metadata
  result$status <- metadata$export_status
  result$manifest <- manifest
  result$occurrenceMode <- occurrence
  result$occurrenceViews <- views
  result$files$comparison_manifest <- file.path(outputPath, "comparison_manifest.json")
  if (!is.null(result$files$csv)) result$files$csv <- file.path(outputPath, paste0(basename(outputPath), ".csv"))
  result
}
