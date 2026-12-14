# Private process boundary for viewer drafts. All transformations and saves use
# the public CohortContrast API; request/response JSON contains no patient IDs.
local({
  stageStarted <- proc.time()[["elapsed"]]
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 2L) stop("Usage: Rscript --vanilla viewer_mapping.R request.json response.json", call. = FALSE)
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("The R mapping backend requires the installed jsonlite dependency.", call. = FALSE)
  checkpoint <- function(name, completed = NULL, total = NULL, unit = NULL) {
    # Fixed aggregate labels only: diagnostics never contain study identifiers.
    allowed <- c("bootstrap", "load_study", "select_view", "validate_mapping",
      "apply_mapping", "validate_membership", "save_study", "reload_study",
      "validate_roundtrip", "publish_study", "complete")
    if (!is.character(name) || length(name) != 1L || is.na(name) || !name %in% allowed) return(invisible(NULL))
    elapsed <- max(0, unname(proc.time()[["elapsed"]] - stageStarted))
    payload <- list(stage = name, elapsed_seconds = elapsed)
    if (!all(vapply(list(completed, total, unit), is.null, logical(1)))) {
      count <- function(value) is.numeric(value) && !is.object(value) && length(value) == 1L &&
        is.finite(value) && value >= 0 && value <= 10000 && value == floor(value)
      if (!count(completed) || !count(total) || completed > total ||
          !is.character(unit) || length(unit) != 1L || is.na(unit) ||
          !unit %in% c("comparisons", "occurrence_views")) return(invisible(NULL))
      payload$completed <- as.integer(completed)
      payload$total <- as.integer(total)
      payload$unit <- unit
    }
    tryCatch({
      cat("COHORTCONTRAST_STAGE ", jsonlite::toJSON(payload,
        auto_unbox = TRUE, digits = 6), "\n", sep = "", file = stderr())
      flush(stderr())
    }, error = function(error) invisible(NULL), warning = function(warning) invisible(NULL))
    invisible(NULL)
  }
  withProgress <- function(code) {
    previous <- getOption("CohortContrast.progress")
    on.exit(options(CohortContrast.progress = previous), add = TRUE)
    options(CohortContrast.progress = function(stage, completed = NULL, total = NULL, unit = NULL) {
      checkpoint(stage, completed, total, unit)
    })
    force(code)
  }
  checkpoint("bootstrap")
  responsePath <- args[[2L]]
  stage <- NULL
  published <- FALSE
  transaction <- NULL
  output <- NULL
  fail <- function(message) stop(message, call. = FALSE)
  scalar <- function(value, label) {
    if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) fail(paste0(label, " must be non-empty text."))
    value
  }
  json <- function(path) jsonlite::fromJSON(path, simplifyVector = FALSE)
  normalPath <- function(path, exists = TRUE) normalizePath(path, winslash = "/", mustWork = exists)
  clean <- function() {
    if (!is.null(stage) && dir.exists(stage)) unlink(stage, recursive = TRUE, force = TRUE)
    if (published && !is.null(output)) {
      marker <- file.path(output, ".viewer-bridge-transaction.json")
      owned <- tryCatch(identical(json(marker)$transaction, transaction), error = function(e) FALSE)
      if (owned) unlink(output, recursive = TRUE, force = TRUE)
    }
  }
  result <- tryCatch(withProgress({
    request <- json(args[[1L]])
    if (!is.list(request) || !request$action %in% c("probe", "mapping", "save")) fail("Unknown viewer mapping action.")
    validation <- if (is.null(request$validation)) "full" else scalar(request$validation, "validation")
    if (!validation %in% c("full", "lean") || (validation == "lean" && request$action != "save")) fail("Lean validation is available only for explicit study saves.")
    batches <- request$mapping_batches
    if (!is.null(batches) && (request$action != "save" || !is.list(batches))) fail("Mapping batches are valid only for an explicit study save.")

    if (request$action == "save" && !tolower(trimws(Sys.getenv("CONTRAST_VIEWER_ALLOW_EXPORTS", unset = "1"))) %in% c("1", "true", "yes", "on")) fail("Saving studies is disabled for this viewer session.")
    fileArg <- grep("^--file=", commandArgs(), value = TRUE)
    helper <- normalPath(sub("^--file=", "", fileArg[[1L]]))
    trusted <- dirname(dirname(helper))
    development <- basename(trusted) == "inst" && file.exists(file.path(dirname(trusted), "DESCRIPTION"))
    if (development) trusted <- dirname(trusted)
    trusted <- normalPath(trusted)
    pinned <- Sys.getenv("CONTRAST_VIEWER_R_PACKAGE_DIR", unset = trusted)
    if (!identical(normalPath(pinned), trusted)) fail("The pinned R package differs from this viewer's trusted backend. Restart the viewer from the intended CohortContrast package.")
    libraries <- Sys.getenv("CONTRAST_VIEWER_R_LIBRARIES", unset = "")
    if (nzchar(libraries)) {
      paths <- jsonlite::fromJSON(libraries)
      if (!is.character(paths) || anyNA(paths) || any(!dir.exists(paths))) fail("The pinned R library paths are unavailable. Restart the viewer from R.")
      .libPaths(paths)
    }
    if (development) {
      if (!requireNamespace("pkgload", quietly = TRUE)) fail("The source viewer requires existing pkgload support. Install CohortContrast or start it from an R development session with pkgload available.")
      pkgload::load_all(trusted, helpers = FALSE, export_all = FALSE, quiet = TRUE)
      namespace <- asNamespace("CohortContrast")
    } else {
      namespace <- loadNamespace("CohortContrast", lib.loc = dirname(trusted))
    }
    if (!identical(normalPath(getNamespaceInfo(namespace, "path")), trusted)) fail("R loaded a different CohortContrast package. Restart the viewer with the matching installation.")
    exports <- c("loadCohortContrastStudy", "saveCohortContrastStudy", "applyConceptMapping", "setActiveComparison", "setOccurrenceMode", "getDataFeatures")
    if (!all(exports %in% getNamespaceExports(namespace))) fail("This CohortContrast package lacks the public mapping/study APIs. Update it and restart the viewer.")
    api <- lapply(exports, function(name) getExportedValue("CohortContrast", name))
    names(api) <- exports
    internal <- function(name) get(name, envir = namespace, inherits = FALSE)
    if (request$action == "probe") {
      list(success = TRUE, package_root = trusted, package_version = as.character(utils::packageVersion("CohortContrast")), rscript = normalPath(file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")))
    } else {
      transaction <- scalar(request$transaction, "transaction")
      if (!grepl("^[a-f0-9]{32}$", transaction)) fail("Invalid viewer transaction.")
      source <- normalPath(scalar(request$source_root, "source_root"))
      if (!dir.exists(source)) fail("The source patient study is unavailable.")
      outputInput <- scalar(request$output_root, "output_root")
      if (!dir.exists(dirname(outputInput))) fail("The output parent directory must already exist.")
      output <- file.path(normalPath(dirname(outputInput)), basename(outputInput))
      if (file.exists(output) || (!is.na(Sys.readlink(output)) && nzchar(Sys.readlink(output)))) fail("The output folder already exists; existing studies are never overwritten.")
      if (identical(source, output) || startsWith(output, paste0(source, "/")) || startsWith(source, paste0(output, "/"))) fail("Source and output study folders must be separate, without nesting.")
      expectedStage <- paste0(".", substr(basename(output), 1L, 60L), "-viewer-", transaction)
      candidateStage <- scalar(request$stage_root, "stage_root")
      if (!identical(normalPath(dirname(candidateStage)), dirname(output)) || !identical(basename(candidateStage), expectedStage) || !dir.exists(candidateStage) || (!is.na(Sys.readlink(candidateStage)) && nzchar(Sys.readlink(candidateStage)))) fail("Invalid private viewer staging folder.")
      stageToken <- tryCatch(json(file.path(candidateStage, ".viewer-bridge-transaction.json"))$transaction, error = function(e) NULL)
      if (!identical(stageToken, transaction)) fail("The private viewer staging folder is not owned by this transaction.")
      stage <- candidateStage
      savedFolder <- file.path(stage, "study")
      if (file.exists(savedFolder)) fail("The private viewer staging folder is not empty.")
      checkpoint("load_study")
      # Reject projected/aggregate folders before the public loader can upgrade
      # a flat single-comparison folder into a seemingly canonical study.
      manifestPath <- file.path(source, "comparison_manifest.json")
      if (file.exists(manifestPath)) {
        manifest <- json(manifestPath)
        if (!identical(manifest$mode, "patient") || isTRUE(manifest$feature_only)) fail("Mappings require the complete canonical patient study, not a summary or occurrence projection. Load the parent patient study.")
        required <- file.path(source, "target", paste0(c("data_patients", "data_initial", "data_person"), ".parquet"))
        if (!all(file.exists(required))) fail("The patient study is missing canonical All-occurrence target records.")
        for (entry in manifest$comparisons) {
          if (!is.character(entry$name) || !grepl("^[A-Za-z][A-Za-z0-9_-]*$", entry$name) || !identical(entry$path, paste0("comparisons/", entry$name))) fail("Invalid comparison folder in patient manifest.")
          if (!file.exists(file.path(source, entry$path, "control_data_patients.parquet"))) fail("The patient study is missing canonical All-occurrence comparator records. Re-save the complete patient study from R.")
        }
      } else {
        required <- file.path(source, paste0(c("data_patients", "data_initial", "data_person", "data_features"), ".parquet"))
        if (!all(file.exists(required))) fail("Mappings require a complete patient study; summary folders cannot reconstruct patient overlap.")
        declarations <- list()
        for (name in c("config.json", "metadata.json")) if (file.exists(file.path(source, name))) {
          value <- json(file.path(source, name))
          declarations <- c(declarations, value[c("occurrenceMode", "occurrence_mode")])
          if (is.list(value$metadata)) declarations <- c(declarations, value$metadata[c("occurrenceMode", "occurrence_mode")])
        }
        if (any(vapply(declarations, function(value) !is.null(value) && !identical(as.character(value), "all"), logical(1)))) fail("A projected legacy occurrence study has no canonical All records. Load or re-save the original All-occurrence patient study.")
        features <- nanoparquet::read_parquet(file.path(source, "data_features.parquet"))
        if ("OCCURRENCE" %in% names(features) && any(!is.na(features$OCCURRENCE))) fail("A projected legacy occurrence study has no canonical All records. Load the original All-occurrence patient study.")
      }
      study <- api$loadCohortContrastStudy(basename(source), pathToResults = dirname(source))
      comparisons <- names(study$comparisons)
      if (!length(comparisons)) fail("Add a comparison in R before using viewer mappings.")
      comparison <- if (is.null(request$comparison)) study$activeComparison else scalar(request$comparison, "comparison")
      if (!comparison %in% comparisons) fail("The requested comparison is not present in the patient study.")
      occurrence <- scalar(request$occurrence, "occurrence")
      if (!occurrence %in% c("all", "first", as.character(2:10))) fail("occurrence must be all, first, or an integer from 1 to 10.")
      selectView <- function(value, name, mode) {
        name <- scalar(name, "comparison")
        mode <- scalar(mode, "occurrence")
        if (!name %in% comparisons) fail("The requested comparison is not present in the patient study.")
        if (!mode %in% c("all", "first", as.character(2:10))) fail("occurrence must be all, first, or an integer from 1 to 10.")
        api$setOccurrenceMode(api$setActiveComparison(value, name), mode)
      }
      if (!length(batches)) {
        checkpoint("select_view")
        study <- selectView(study, comparison, occurrence)
      }
      # Retain exactly the immutable membership fields checked after mapping.
      # Keeping the entire pre-map study alive also retains all patient events.
      membershipComponents <- c("data_initial", "data_person", "cohort_table")
      before <- list(
        target = data.table::copy(study$target[intersect(membershipComponents, names(study$target))]),
        comparisons = lapply(study$comparisons, function(branch) list(
          control = data.table::copy(branch$control[intersect(membershipComponents, names(branch$control))]),
          targetIds = data.table::copy(branch$targetIds))))
      validateMapping <- function(value, rows) {
        allowed <- c("CONCEPT_ID", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL", "NEW_HERITAGE", "NEW_ABSTRACTION_LEVEL", "CONCEPT_NAME", "TYPE")
        required <- c("CONCEPT_ID", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL")
        if (!is.list(rows) || !length(rows)) fail("Choose at least one fully scoped concept mapping.")
        mapping <- lapply(rows, function(row) {
          if (!is.list(row) || !all(required %in% names(row)) || any(!names(row) %in% allowed)) fail("Mapping requests accept concept-only rows with explicit source IDs, heritage and abstraction level.")
          for (name in c("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")) {
            value <- row[[name]]
            if (!is.character(value) || length(value) != 1L || is.na(value) || !grepl("^-?(0|[1-9][0-9]*)$", value) || abs(as.numeric(value)) > 2^53 - 1) fail(paste0(name, " must be an exact integer string within R's concept-ID range."))
          }
          heritage <- scalar(row$HERITAGE, "HERITAGE")
          if (grepl("[\r\n]", heritage)) fail("HERITAGE must be an explicit source domain.")
          if ((!is.null(row$NEW_HERITAGE) && !identical(row$NEW_HERITAGE, heritage)) ||
              (!is.null(row$NEW_ABSTRACTION_LEVEL) && !identical(as.character(row$NEW_ABSTRACTION_LEVEL), row$ABSTRACTION_LEVEL))) fail("Viewer mappings cannot combine domains or abstraction levels.")
          data.frame(CONCEPT_ID = row$CONCEPT_ID, NEW_CONCEPT_ID = row$NEW_CONCEPT_ID,
            NEW_CONCEPT_NAME = scalar(row$NEW_CONCEPT_NAME, "NEW_CONCEPT_NAME"), HERITAGE = heritage,
            ABSTRACTION_LEVEL = row$ABSTRACTION_LEVEL, TYPE = "viewer", stringsAsFactors = FALSE)
        })
        mapping <- do.call(rbind, mapping)
        groups <- split(mapping, mapping$NEW_CONCEPT_ID)
        if (any(vapply(groups, function(group) length(unique(paste(group$HERITAGE, group$ABSTRACTION_LEVEL, group$NEW_CONCEPT_NAME, sep = "\r"))) != 1L, logical(1)))) fail("Each destination group must use one domain, abstraction level and name.")
        key <- function(frame) paste(as.character(frame$CONCEPT_ID), as.character(frame$ABSTRACTION_LEVEL), as.character(frame$HERITAGE), sep = "\r")
        keyColumns <- c("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
        available <- value$target$data_patients[keyColumns]
        for (branch in value$comparisons) available <- rbind(available, branch$control$data_patients[keyColumns])
        if (any(!key(mapping) %in% key(available))) fail("Every mapping source must still exist at its exact concept/domain/level in the canonical patient study. Refresh the mapping selection.")
        mapping
      }
      mappedRows <- 0L
      if (request$action == "mapping") {
        checkpoint("validate_mapping")
        mapping <- validateMapping(study, request$mapping_rows)
        checkpoint("apply_mapping")
        study <- api$applyConceptMapping(study, mapping)
        mappedRows <- nrow(mapping)
      }
      if (length(batches)) {
        for (batch in batches) {
          if (!is.list(batch) || length(batch) != 3L || anyDuplicated(names(batch)) || !setequal(names(batch), c("mapping_rows", "comparison", "occurrence"))) fail("Each saved mapping batch must contain its mapping rows, comparison and occurrence.")
          checkpoint("select_view")
          study <- selectView(study, batch$comparison, batch$occurrence)
          checkpoint("validate_mapping")
          mapping <- validateMapping(study, batch$mapping_rows)
          checkpoint("apply_mapping")
          study <- api$applyConceptMapping(study, mapping)
          mappedRows <- mappedRows + nrow(mapping)
        }
        checkpoint("select_view")
        study <- selectView(study, comparison, occurrence)
      }
      # Compare semantic content, ignoring only representation attributes such
      # as row names / AsIs list columns after Parquet deserialization.
      semantic <- function(value) {
        if (inherits(value, "integer64") || inherits(value, "Date") || inherits(value, "POSIXt")) return(as.character(value))
        if (is.data.frame(value)) return(lapply(value, semantic))
        if (is.list(value)) return(lapply(value, semantic))
        if (is.numeric(value)) return(as.numeric(value))
        if (is.factor(value)) return(as.character(value))
        unname(value)
      }
      equal <- function(a, b, label) {
        if (!isTRUE(all.equal(semantic(a), semantic(b), check.attributes = TRUE, tolerance = 1e-12))) fail(paste0("Saved draft validation failed for ", label, "; no draft was published."))
      }
      # Keep the existing public writer bodies in a private call environment.
      # Each table is verified against its already-prepared expected values;
      # no full study reload or second occurrence calculation is needed.
      saveWithReceipts <- function(value, path) {
        writers <- new.env(parent = namespace)
        state <- new.env(parent = emptyenv())
        state$root <- NULL
        state$files <- list()
        relative <- function(file) {
          file <- normalizePath(file, winslash = "/", mustWork = TRUE)
          prefix <- paste0(state$root, "/")
          if (!startsWith(file, prefix)) fail("Saved draft validation found a file outside its private staging folder.")
          substring(file, nchar(prefix) + 1L)
        }
        record <- function(file) {
          internal("rejectComparisonFileLinks")(file)
          hash <- unname(tools::md5sum(file))
          if (!file.exists(file) || is.na(hash)) fail("Saved draft validation could not verify a written file.")
          state$files[[relative(file)]] <- hash
          invisible(NULL)
        }
        tableReceipt <- function(expected, file) {
          actual <- tryCatch(as.data.frame(internal("readStudyParquet")(file), stringsAsFactors = FALSE),
            error = function(error) fail("Saved draft validation could not read a written table; no draft was published."))
          if (!identical(names(expected), names(actual)) || !identical(dim(expected), dim(actual)) ||
              !identical(lapply(expected, class), lapply(actual, class))) {
            fail("Saved draft validation failed for a written table schema; no draft was published.")
          }
          equal(expected, actual, "written table content")
          record(file)
        }
        jsonReceipt <- function(expected, file, ...) {
          text <- jsonlite::toJSON(expected, ...)
          equal(jsonlite::fromJSON(text, simplifyVector = FALSE),
            jsonlite::fromJSON(file, simplifyVector = FALSE), "written study settings")
          record(file)
        }
        clone <- function(name) {
          fn <- internal(name)
          environment(fn) <- writers
          fn
        }
        for (name in c("saveCohortContrastStudy", "writeLegacyStudyFolder", "writeOccurrenceFeatureViews")) {
          writers[[name]] <- clone(name)
        }
        # Preserve the normal progress hook and allow controlled observers to
        # inspect the writer without changing its calculations or namespace.
        writers$reportStudyProgress <- internal("reportStudyProgress")
        writeArtifacts <- clone("writeComparisonStudyArtifacts")
        writers$writeComparisonStudyArtifacts <- function(data, path, ...) {
          state$root <- normalizePath(path, winslash = "/", mustWork = TRUE)
          writeArtifacts(data, path, ...)
        }
        writers$writeComparisonTable <- function(table, path) {
          if (!is.data.frame(table) || !length(names(table))) return(invisible(NULL))
          expected <- NULL
          callEnv <- new.env(parent = writers)
          callEnv$prepareComparisonParquet <- function(table) {
            expected <<- internal("prepareComparisonParquet")(table)
            expected
          }
          write <- internal("writeComparisonTable")
          environment(write) <- callEnv
          write(table, path)
          tableReceipt(expected, path)
          invisible(NULL)
        }
        writeComponents <- clone("writeParquetComponents")
        writers$writeParquetComponents <- function(data, outputDir, ...) {
          paths <- writeComponents(data, outputDir, ...)
          for (file in paths) {
            component <- sub("\\.parquet$", "", basename(file))
            tableReceipt(internal("prepareForNanoparquet")(data[[component]]), file)
          }
          invisible(paths)
        }
        writeState <- clone("writeStudyStateArtifacts")
        writers$writeStudyStateArtifacts <- function(data, studyPath, studyName = NULL) {
          writeState(data, studyPath, studyName)
          if (is.null(studyName) || !nzchar(studyName)) {
            studyName <- if (is.list(data$config) && !is.null(data$config$complName) &&
              nzchar(data$config$complName)) data$config$complName else basename(normalizePath(studyPath, mustWork = FALSE))
          }
          jsonReceipt(internal("buildStudyMetadata")(data, studyName),
            file.path(studyPath, "metadata.json"), auto_unbox = TRUE, pretty = TRUE)
          if (is.list(data$config)) jsonReceipt(data$config, file.path(studyPath, "config.json"),
            auto_unbox = TRUE, pretty = TRUE, null = "null")
          selected <- data$selectedFeatureData
          if (is.null(selected) && !is.null(data$trajectoryDataList)) selected <- data$trajectoryDataList
          if (is.list(selected)) {
            jsonReceipt(list(selectedFeatureNames = unname(as.character(selected$selectedFeatureNames)),
              selectedFeatureIds = selected$selectedFeatureIds), file.path(studyPath, "selected_feature_data.json"),
              auto_unbox = FALSE, pretty = TRUE, null = "null")
            if (is.data.frame(selected$selectedFeatures)) tableReceipt(
              internal("prepareForNanoparquet")(selected$selectedFeatures), file.path(studyPath, "selected_features.parquet"))
            if (is.list(data$conceptsData)) for (name in intersect(c("concept_ancestor", "concept"), names(data$conceptsData))) {
              if (is.data.frame(data$conceptsData[[name]])) tableReceipt(
                internal("prepareForNanoparquet")(data$conceptsData[[name]]), file.path(studyPath, paste0("concepts_", name, ".parquet")))
            }
          }
          invisible(NULL)
        }
        writeJson <- internal("writeComparisonJson")
        writers$writeComparisonJson <- function(object, path) {
          writeJson(object, path)
          jsonReceipt(object, path, auto_unbox = TRUE, pretty = TRUE,
            null = "null", na = "null", dataframe = "rows", digits = NA)
          invisible(NULL)
        }
        writers$file.copy <- function(from, to, ...) {
          copied <- base::file.copy(from, to, ...)
          destinations <- if (length(to) == 1L && dir.exists(to)) file.path(to, basename(from)) else to
          for (index in which(copied)) {
            expected <- state$files[[relative(from[[index]])]]
            if (is.null(expected) || !identical(unname(tools::md5sum(destinations[[index]])), expected)) {
              fail("Saved draft validation failed for copied study content; no draft was published.")
            }
            record(destinations[[index]])
          }
          copied
        }
        writers$saveCohortContrastStudy(value, path = path, overwrite = FALSE)
        state$files
      }
      verifyReceipts <- function(receipts, path, modes) {
        entries <- list.files(path, recursive = TRUE, full.names = TRUE, all.files = TRUE,
          no.. = TRUE, include.dirs = TRUE)
        internal("rejectComparisonFileLinks")(entries)
        files <- entries[!dir.exists(entries)]
        root <- normalizePath(path, winslash = "/", mustWork = TRUE)
        normalized <- normalizePath(files, winslash = "/", mustWork = TRUE)
        if (any(!startsWith(normalized, paste0(root, "/")))) fail("Saved draft validation found an unsafe file path.")
        relative <- substring(normalized, nchar(root) + 2L)
        if (!setequal(relative, names(receipts))) fail("Saved draft validation failed for its complete file inventory; no draft was published.")
        legacy <- c("data_patients.parquet", "data_initial.parquet", "data_person.parquet",
          "data_features.parquet", "config.json", "metadata.json")
        required <- c(legacy, "comparison_manifest.json", file.path("target",
          c("data_patients.parquet", "data_initial.parquet", "data_person.parquet", "target_state.json")))
        if (is.data.frame(study$target$cohort_table)) required <- c(required, "target/cohort_table.parquet")
        for (name in comparisons) {
          branch <- study$comparisons[[name]]
          required <- c(required, file.path("comparisons", name, c(legacy,
            "control_data_patients.parquet", "comparison_state.json")))
          if (is.data.frame(branch$testedConcepts) && length(names(branch$testedConcepts))) {
            required <- c(required, file.path("comparisons", name, "tested_concepts.parquet"))
          }
          if (is.data.frame(branch$control$cohort_table)) required <- c(required,
            file.path("comparisons", name, "control_cohort_table.parquet"))
          for (mode in modes) required <- c(required, file.path("occurrences", mode,
            "comparisons", name, c("data_features.parquet", "selected_features.parquet",
              "selected_feature_data.json", "config.json")))
        }
        required <- c(required, file.path("occurrences", modes, "comparison_manifest.json"))
        if (any(!required %in% relative)) fail("Saved draft validation failed for required study components; no draft was published.")
        actual <- stats::setNames(unname(tools::md5sum(files)), relative)
        for (name in names(receipts)) if (is.na(actual[[name]]) || !identical(actual[[name]], receipts[[name]])) {
          fail("Saved draft validation failed for modified saved content; no draft was published.")
        }
        manifest <- internal("readComparisonManifest")(path, "patient")
        equal(comparisons, vapply(manifest$comparisons, function(entry) entry$name, character(1)), "comparison names")
        equal(comparison, manifest$active_comparison, "active comparison")
        equal(occurrence, manifest$occurrence_mode, "occurrence selection")
        if (!setequal(names(manifest$occurrence_views), modes)) fail("Saved draft validation failed for occurrence views; no draft was published.")
        for (mode in modes) {
          folder <- internal("occurrenceDiskFolder")(path, mode)
          sidecar <- internal("readComparisonManifest")(folder, "patient")
          if (is.null(sidecar) || !isTRUE(sidecar$feature_only) || !is.null(sidecar$occurrence_views) ||
              !identical(sidecar$occurrence_mode, mode) || !setequal(comparisons,
                vapply(sidecar$comparisons, function(entry) entry$name, character(1)))) {
            fail("Saved draft validation failed for an occurrence manifest; no draft was published.")
          }
          for (name in comparisons) {
            config <- internal("readComparisonState")(file.path(folder, "comparisons", name, "config.json"))
            internal("studyTimeOriginDays")(list(config = config,
              timeOriginDays = manifest$time_origin_days,
              metadata = list(time_origin_days = sidecar$time_origin_days)))
          }
        }
        invisible(NULL)
      }
      checkpoint("validate_membership")
      for (component in c("data_initial", "data_person", "cohort_table")) equal(before$target[[component]], study$target[[component]], paste("target", component))
      for (name in comparisons) {
        for (component in c("data_initial", "data_person", "cohort_table")) equal(before$comparisons[[name]]$control[[component]], study$comparisons[[name]]$control[[component]], paste(name, component))
        equal(before$comparisons[[name]]$targetIds, study$comparisons[[name]]$targetIds, paste(name, "target membership"))
      }
      rm(before)
      checkpoint("save_study")
      receipts <- NULL
      if (validation == "lean") {
        receipts <- saveWithReceipts(study, savedFolder)
      } else {
        api$saveCohortContrastStudy(study, path = savedFolder, overwrite = FALSE)
      }
      modes <- internal("occurrenceAvailableModes")(study)
      activeMode <- internal("studyOccurrenceMode")(study)
      if (!activeMode %in% modes) {
        availableOrder <- internal("comparisonOccurrenceModes")()
        modes <- availableOrder[availableOrder %in% c(modes, activeMode)]
      }
      if (validation == "lean") {
        checkpoint("validate_roundtrip")
        verifyReceipts(receipts, savedFolder, modes)
      } else {
      checkpoint("reload_study")
      restored <- api$loadCohortContrastStudy(basename(savedFolder), pathToResults = dirname(savedFolder))
      checkpoint("validate_roundtrip")
      equal(comparisons, names(restored$comparisons), "comparison names")
      equal(comparison, restored$activeComparison, "active comparison")
      equal(occurrence, restored$occurrenceMode, "occurrence selection")
      for (component in c("data_patients", "data_initial", "data_person", "cohort_table")) equal(study$target[[component]], restored$target[[component]], paste("canonical target", component))
      equal(study$complementaryMappingTable, restored$complementaryMappingTable, "mapping history")
      equal(study$concept_log, restored$concept_log, "decision log")
      equal(study$target$hierarchyMappingState, restored$target$hierarchyMappingState, "hierarchy baseline")
      savedManifest <- internal("readComparisonManifest")(savedFolder, "patient")
      if (!setequal(names(savedManifest$occurrence_views), modes)) {
        fail("Saved draft validation failed for occurrence views; no draft was published.")
      }
      config <- function(value) value[setdiff(names(value), "metadata")]
      equal(config(study$target$config), config(restored$target$config), "target settings")
      for (name in comparisons) {
        for (component in c("data_patients", "data_initial", "data_person", "cohort_table")) equal(study$comparisons[[name]]$control[[component]], restored$comparisons[[name]]$control[[component]], paste("canonical", name, component))
        equal(study$comparisons[[name]]$targetIds, restored$comparisons[[name]]$targetIds, paste(name, "saved target membership"))
        equal(config(study$comparisons[[name]]$config), config(restored$comparisons[[name]]$config), paste(name, "settings"))
        equal(study$comparisons[[name]]$testedConcepts, restored$comparisons[[name]]$testedConcepts, paste(name, "tested concept family"))
      }
      savedViews <- internal("readOccurrenceFeatureViews")(savedFolder, savedManifest)
      selection <- function(branch) {
        selected <- branch$selectedFeatureData
        features <- selected$selectedFeatures
        if (!is.data.frame(features) || !length(names(features))) features <- branch$data_features[FALSE, , drop = FALSE]
        ids <- selected$selectedFeatureIds
        if (is.null(ids)) ids <- numeric()
        featureNames <- unname(as.character(selected$selectedFeatureNames))
        if (!length(ids) && "CONCEPT_ID" %in% names(features)) ids <- features$CONCEPT_ID
        if (!length(featureNames) && "CONCEPT_NAME" %in% names(features)) featureNames <- unique(features$CONCEPT_NAME)
        list(selectedFeatures = features, selectedFeatureIds = ids, selectedFeatureNames = featureNames)
      }
      # Compute only the expected feature view, reusing one read-only context.
      # Inspect actual saved tables rather than reconstructing restored values.
      expectedContext <- internal("prepareOccurrenceViews")(study)
      internal("reportStudyProgress")("validate_roundtrip", 0L, length(modes), "occurrence_views")
      for (mode in modes) {
        expectedView <- internal("occurrenceView")(expectedContext, mode)
        for (name in comparisons) {
          expected <- expectedView$comparisons[[name]]
          actual <- savedViews[[mode]][[name]]
          equal(expected$data_features, actual$data_features, paste(name, "occurrence", mode, "features"))
          equal(selection(expected), selection(actual), paste(name, "occurrence", mode, "selection"))
          equal(config(expected$config), config(actual$config), paste(name, "occurrence", mode, "settings"))
        }
        internal("reportStudyProgress")("validate_roundtrip", match(mode, modes), length(modes), "occurrence_views")
        rm(expected, actual, expectedView)
      }
      }
      checkpoint("publish_study")
      jsonlite::write_json(list(transaction = transaction), file.path(savedFolder, ".viewer-bridge-transaction.json"), auto_unbox = TRUE)
      if (file.exists(output) || !file.rename(savedFolder, output)) fail("The draft destination became unavailable. No existing folder was replaced.")
      published <- TRUE
      unlink(stage, recursive = TRUE, force = TRUE)
      list(success = TRUE, output_root = output, comparison = comparison, comparisons = as.list(unname(comparisons)),
        occurrence = occurrence, occurrence_modes = as.list(modes), canonical = TRUE,
        mapping_rows = mappedRows, mapping_batches = length(batches), validation = validation,
        package_root = trusted, package_version = as.character(utils::packageVersion("CohortContrast")))
    }
  }), error = function(error) {
    clean()
    list(success = FALSE, error = conditionMessage(error))
  })
  jsonlite::write_json(result, responsePath, auto_unbox = TRUE, null = "null", na = "null")
  if (!isTRUE(result$success)) quit(status = 1L)
  checkpoint("complete")
})
