#' Export a Composite Plot from Patient Data or Summaries
#'
#' @param study A patient or summary folder, a CohortContrastObject/list, or
#'   an object returned by [readSummary()].
#' @param clusterAssignments Optional data frame with `cluster_id` and `subject_id`
#'   for patient data. Summary inputs use their stored clustering solutions.
#' @param clusterIds Optional cluster IDs to include in the right-side cluster
#'   breakdown columns. Default `NULL` includes all clusters.
#' @param conceptIds Optional concept IDs to include. Default `NULL` includes all
#'   available concepts.
#' @param selectedCluster Cluster to highlight with a selected-cluster overlay in the event,
#'   prevalence, age, and male percent columns. Use `"all"` for no overlay.
#' @param outputPath Output `.png` or `.html` path.
#' @param includeOrdinals Include ordinal concept rows.
#' @param showClusterOverlay Show selected-cluster overlay when `selectedCluster`
#'   is not `"all"`.
#' @param showAge Include the optional age column. Defaults to FALSE.
#' @param showMale Include the optional male percent column. Defaults to FALSE.
#' @param showClusterBreakdown Include the right-side cluster breakdown columns.
#' @param python Optional Python executable.
#' @param width PNG width in pixels.
#' @param scale PNG export scale.
#' @param clusterK Stored clustering solution to use with summary input. If omitted,
#'   uses the available solution with the highest silhouette score, or the smallest
#'   stored k when scores are unavailable.
#' @param comparison Named comparison to plot. Defaults to the active comparison.
#' @param occurrence Optional occurrence number 1 to 10 or NA for all records,
#'   with `"all"` and `"first"` retained as aliases, selected with
#'   [setOccurrenceMode()]. NULL uses the study's saved mode. Unlike `timing`,
#'   this also selects occurrence counts and stored cluster summaries.
#' @param timing `"all"` shows all recorded occurrences. `"first"` uses each
#'   patient's earliest recorded occurrence per concept and omits ordinal rows.
#'   Old summaries without first-occurrence aggregates must be re-exported to use
#'   this view. Changing timing alone omits all-occurrence cluster timing overlays;
#'   a complete first-occurrence analysis uses its stored first-occurrence clusters.
#' @return Invisibly returns the output path, timing view, displayed columns and
#'   cluster selection. HTML files are self-contained and do not open a browser.
#' @details
#' PNG export requires Plotly >= 6.1.1, Kaleido >= 1.0.0, and Chrome or Chromium.
#' `installPythonDeps()` installs the Python packages, not the browser.
#' Kaleido uses an existing browser in headless mode. Set `BROWSER_PATH` to
#' the browser executable if it is not detected. HTML export does not require
#' Chrome or Chromium.
#' @examples
#' \dontrun{
#' summary <- readSummary("my_study_summary")
#' summary$tables$occurrence_counts
#' createViewerCompositePlot(summary, clusterK = 3, timing = "first",
#'                           showAge = TRUE, showMale = TRUE,
#'                           outputPath = "composite.html")
#' }
#' @md
#' @export
createViewerCompositePlot <- function(study,
                                      clusterAssignments = NULL,
                                      clusterIds = NULL,
                                      conceptIds = NULL,
                                      selectedCluster = "all",
                                      outputPath = "viewer_composite.png",
                                      includeOrdinals = FALSE,
                                      showClusterOverlay = TRUE,
                                      showAge = FALSE,
                                      showMale = FALSE,
                                      showClusterBreakdown = TRUE,
                                      python = NULL,
                                      width = 1800,
                                      scale = 2,
                                      clusterK = NULL,
                                      timing = c("all", "first"),
                                      comparison = NULL,
                                      occurrence = NULL) {
  timing <- match.arg(timing)
  if (!is.null(occurrence)) occurrence <- normalizeOccurrenceMode(occurrence)
  selectedOccurrence <- if (is.list(study)) studyOccurrenceMode(study) else "all"
  selectedTimeOrigin <- if (is.list(study)) studyTimeOriginDays(study) else 0
  timeOriginRecorded <- is.list(study) && length(timeOriginSettings(study)) > 0L
  if (is.character(study) && length(study) == 1L && dir.exists(study)) {
    occurrenceManifest <- readComparisonManifest(study)
    if (!is.null(occurrenceManifest)) {
      selectedOccurrence <- if (is.null(occurrenceManifest$occurrence_mode)) "all" else occurrenceManifest$occurrence_mode
      if (!is.null(occurrence) || selectedOccurrence != "all") {
        study <- if (occurrenceManifest$mode == "summary") readSummary(study) else readComparisonStudyFolder(study)
      }
    } else if (!is.null(occurrence)) {
      study <- if (file.exists(file.path(study, "concept_summaries.parquet"))) readSummary(study) else readLegacyStudyFolder(study, basename(study))
    }
  }
  if (!is.null(occurrence)) {
    study <- setOccurrenceMode(study, occurrence)
    selectedOccurrence <- occurrence
  }
  if (selectedOccurrence == "first") timing <- "first"
  selectedComparison <- comparison
  selectedComparisonRevision <- NULL
  selectedStudyName <- NULL
  if (inherits(study, "CohortContrastSummary")) {
    selectedStudyName <- study$metadata$study_name
    if (is.null(selectedComparison)) selectedComparison <- study$activeComparison
    study <- comparisonSummary(study, selectedComparison)
    selectedComparisonRevision <- study$revision
  } else if (hasComparisonStudy(study)) {
    if (!length(study$comparisons)) stop("Add a comparison with addComparison() before plotting.", call. = FALSE)
    if (is.null(selectedComparison)) selectedComparison <- study$activeComparison
    selectedStudyName <- study$config$complName
    selectedComparisonRevision <- study$comparisons[[selectedComparison]]$revision
    study <- comparisonAsLegacy(study, selectedComparison)
  } else if (is.character(study) && length(study) == 1L && dir.exists(study)) {
    manifest <- readComparisonManifest(study)
    if (!is.null(manifest)) {
      selectedStudyName <- basename(normalizePath(study, mustWork = TRUE))
      if (is.null(selectedComparison)) selectedComparison <- manifest$active_comparison
      available <- vapply(manifest$comparisons, function(entry) entry$name, character(1))
      if (!length(available)) stop("Add a comparison with addComparison() before plotting.", call. = FALSE)
      if (!is.character(selectedComparison) || length(selectedComparison) != 1L || !selectedComparison %in% available) {
        stop("Unknown comparison: ", paste(selectedComparison, collapse = ", "), call. = FALSE)
      }
      selectedComparisonRevision <- manifest$comparisons[[match(selectedComparison, available)]]$revision
      study <- comparisonDiskFolder(study, selectedComparison)
    } else if (!is.null(comparison) && !identical(comparison, "default")) {
      stop("Unknown comparison: ", comparison, call. = FALSE)
    }
  } else if (!is.null(comparison) && !identical(comparison, "default")) {
    stop("Unknown comparison: ", comparison, call. = FALSE)
  }
  if (!timeOriginRecorded) {
    originSource <- if (is.list(study)) study else list(
      metadata = readJsonFileIfExists(file.path(study, "metadata.json")),
      config = readJsonFileIfExists(file.path(study, "config.json")))
    selectedTimeOrigin <- studyTimeOriginDays(originSource)
    timeOriginRecorded <- length(timeOriginSettings(originSource)) > 0L
  }
  if (!is.null(clusterK) && (length(clusterK) != 1L || !is.numeric(clusterK) ||
      is.na(clusterK) || !is.finite(clusterK) || clusterK < 1 || clusterK != floor(clusterK))) {
    stop("`clusterK` must be a positive whole number.", call. = FALSE)
  }
  assertPackagesAvailable(c("nanoparquet", "jsonlite"), "viewer composite export")

  tmpDir <- tempfile("cc_viewer_composite_")
  dir.create(tmpDir, recursive = TRUE)
  on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)

  write_export_table <- function(df, path) {
    prepared <- prepareForNanoparquet(data.table::copy(df))
    nanoparquet::write_parquet(prepared, path,
      encoding = featureTimingParquetEncoding(prepared, path),
      row_groups = if (nrow(df) == 0L) 1L else NULL)
  }

  if (is.character(study) && length(study) == 1 && dir.exists(study)) {
    studyPath <- normalizePath(study, mustWork = TRUE)
  } else if (inherits(study, "CohortContrastSummary")) {
    studyPath <- file.path(tmpDir, "summary")
    dir.create(studyPath)
    tableNames <- c("concept_summaries", "ordinal_summaries", "first_occurrence_summaries",
                    "complementaryMappingTable", "data_features_summary")
    if (!is.data.frame(study$tables$concept_summaries)) {
      stop("`study` is missing its concept_summaries table.", call. = FALSE)
    }
    for (nm in intersect(tableNames, names(study$tables))) {
      if (!is.data.frame(study$tables[[nm]])) stop("Invalid summary table: ", nm, call. = FALSE)
      write_export_table(study$tables[[nm]], file.path(studyPath, paste0(nm, ".parquet")))
    }
    for (k in names(study$clusters)) {
      if (!grepl("^[0-9]+$", k)) stop("Invalid summary cluster key: ", k, call. = FALSE)
      for (nm in intersect("summary", names(study$clusters[[k]]))) {
        write_export_table(study$clusters[[k]][[nm]],
          file.path(studyPath, paste0("clustering_k", k, "_", nm, ".parquet")))
      }
    }
    if (!is.null(selectedComparison)) study$metadata$comparison_name <- selectedComparison
    if (!is.null(selectedComparisonRevision)) study$metadata$comparison_revision <- selectedComparisonRevision
    if (!is.null(selectedStudyName)) study$metadata$study_name <- selectedStudyName
    study$metadata$occurrence_mode <- selectedOccurrence
    if (timeOriginRecorded) study$metadata$time_origin_days <- selectedTimeOrigin
    if (length(study$metadata)) {
      jsonlite::write_json(study$metadata, file.path(studyPath, "metadata.json"),
                           auto_unbox = TRUE, null = "null")
    } else {
      writeLines("{}", file.path(studyPath, "metadata.json"))
    }
  } else if (is.list(study)) {
    studyPath <- file.path(tmpDir, "patient")
    dir.create(studyPath)

    for (nm in c("data_patients", "data_initial", "data_features")) {
      if (!is.data.frame(study[[nm]])) {
        stop("`study` is missing data frame component: ", nm, call. = FALSE)
      }
      write_export_table(study[[nm]], file.path(studyPath, paste0(nm, ".parquet")))
    }

    if (is.data.frame(study$data_person) && nrow(study$data_person)) {
      write_export_table(study$data_person, file.path(studyPath, "data_person.parquet"))
    }
    if (is.data.frame(study$complementaryMappingTable) && nrow(study$complementaryMappingTable)) {
      write_export_table(study$complementaryMappingTable, file.path(studyPath, "complementaryMappingTable.parquet"))
    }
    if (!is.null(selectedComparison) || timeOriginRecorded) {
      metadata <- if (is.list(study$config$metadata)) study$config$metadata else list()
      metadata$comparison_name <- selectedComparison
      metadata$comparison_revision <- selectedComparisonRevision
      metadata$study_name <- selectedStudyName
      metadata$occurrence_mode <- selectedOccurrence
      if (timeOriginRecorded) metadata$time_origin_days <- selectedTimeOrigin
      jsonlite::write_json(metadata, file.path(studyPath, "metadata.json"), auto_unbox = TRUE, null = "null")
    }
  } else {
    stop("`study` must be a study folder, a CohortContrastObject/list or a readSummary() result.", call. = FALSE)
  }

  isSummary <- file.exists(file.path(studyPath, "concept_summaries.parquet"))
  if (isSummary && !is.null(clusterAssignments)) {
    stop("Summary plots use stored cluster summaries. Omit `clusterAssignments`.", call. = FALSE)
  }
  if (!is.null(clusterAssignments)) {
    if (!is.data.frame(clusterAssignments)) {
      stop("`clusterAssignments` must be a data frame.", call. = FALSE)
    }
    missingCols <- setdiff(c("cluster_id", "subject_id"), names(clusterAssignments))
    if (length(missingCols) > 0) {
      stop("`clusterAssignments` is missing columns: ", paste(missingCols, collapse = ", "), call. = FALSE)
    }
  }

  pythonDir <- .getPythonDir()
  scriptPath <- file.path(pythonDir, "export_viewer_composite.py")
  if (!file.exists(scriptPath)) {
    stop("Could not find Python export script: ", scriptPath, call. = FALSE)
  }

  if (is.null(python)) {
    if (requireNamespace("reticulate", quietly = TRUE)) {
      python <- reticulate::py_config()$python
    } else {
      python <- Sys.which("python3")
    }
  }
  if (!nzchar(python)) {
    stop("Could not find Python. Pass `python = '/path/to/python'`.", call. = FALSE)
  }

  clusterCsv <- NULL
  configJson <- file.path(tmpDir, "config.json")
  if (!is.null(clusterAssignments)) {
    clusterCsv <- file.path(tmpDir, "cluster_assignments.csv")
    utils::write.csv(clusterAssignments, clusterCsv, row.names = FALSE, na = "")
  }

  config <- list(
    study_path = studyPath,
    comparison_name = selectedComparison,
    comparison_revision = selectedComparisonRevision,
    study_name = selectedStudyName,
    cluster_assignments_csv = clusterCsv,
    cluster_k = clusterK,
    timing = timing,
    occurrence = selectedOccurrence,
    cluster_ids = if (is.null(clusterIds)) NULL else I(as.character(clusterIds)),
    concept_ids = if (is.null(conceptIds)) NULL else I(as.character(conceptIds)),
    selected_cluster = as.character(selectedCluster),
    output_path = normalizePath(outputPath, mustWork = FALSE),
    include_ordinals = isTRUE(includeOrdinals),
    show_cluster_overlay = isTRUE(showClusterOverlay),
    show_age = isTRUE(showAge),
    show_male = isTRUE(showMale),
    show_cluster_breakdown = isTRUE(showClusterBreakdown),
    width = as.integer(width),
    scale = as.numeric(scale)
  )
  if (timeOriginRecorded) config$time_origin_days <- selectedTimeOrigin
  jsonlite::write_json(config, configJson, auto_unbox = TRUE, null = "null")

  output <- system2(
    python,
    args = c(shQuote(scriptPath), shQuote(configJson)),
    stdout = TRUE,
    stderr = TRUE
  )

  if (!is.null(attr(output, "status")) && attr(output, "status") != 0) {
    stop(paste(output, collapse = "\n"), call. = FALSE)
  }

  startIdx <- which(output == "__RESULT_START__")
  endIdx <- which(output == "__RESULT_END__")
  if (length(startIdx) == 0 || length(endIdx) == 0 || endIdx <= startIdx) {
    stop("Failed to parse Python export output:\n", paste(output, collapse = "\n"), call. = FALSE)
  }

  result <- jsonlite::fromJSON(paste(output[(startIdx + 1):(endIdx - 1)], collapse = "\n"))
  message("Viewer-style composite saved to: ", result$output_path)
  invisible(result)
}
