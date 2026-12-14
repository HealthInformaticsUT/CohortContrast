# Process-local, opt-in observation. Progress must never change a study result.
reportStudyProgress <- function(stage, completed = NULL, total = NULL, unit = NULL) {
  callback <- getOption("CohortContrast.progress")
  if (!is.function(callback)) return(invisible(NULL))
  stages <- c("bootstrap", "load_study", "select_view", "validate_mapping",
    "apply_mapping", "validate_membership", "save_study", "reload_study",
    "validate_roundtrip", "publish_study", "complete")
  if (!is.character(stage) || length(stage) != 1L || is.na(stage) || !stage %in% stages) return(invisible(NULL))
  payload <- list(stage = stage)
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
  tryCatch(do.call(callback, payload), error = function(error) NULL, warning = function(warning) NULL)
  invisible(NULL)
}
