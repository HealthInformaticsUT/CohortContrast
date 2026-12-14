# Private stdin/stdout process boundary; merge never writes a study or request.
local({
  response <- tryCatch({
    if (!requireNamespace("jsonlite", quietly = TRUE)) stop("The R mapping backend requires jsonlite.", call. = FALSE)
    fileArg <- grep("^--file=", commandArgs(), value = TRUE)
    if (length(fileArg) != 1L) stop("Use Rscript --vanilla viewer_incremental_mapping.R.", call. = FALSE)
    normal <- function(path) normalizePath(path, winslash = "/", mustWork = TRUE)
    helper <- normal(sub("^--file=", "", fileArg[[1L]]))
    trusted <- dirname(dirname(helper))
    development <- basename(trusted) == "inst" && file.exists(file.path(dirname(trusted), "DESCRIPTION"))
    if (development) trusted <- dirname(trusted)
    trusted <- normal(trusted)
    if (!identical(normal(Sys.getenv("CONTRAST_VIEWER_R_PACKAGE_DIR", unset = trusted)), trusted)) stop("The pinned R package differs from this viewer.", call. = FALSE)
    libraries <- Sys.getenv("CONTRAST_VIEWER_R_LIBRARIES", unset = "")
    if (nzchar(libraries)) {
      paths <- jsonlite::fromJSON(libraries)
      if (!is.character(paths) || anyNA(paths) || any(!dir.exists(paths))) stop("The pinned R library paths are unavailable.", call. = FALSE)
      .libPaths(paths)
    }
    sink(stderr())
    on.exit(if (sink.number() > 0L) sink(), add = TRUE)
    if (development) {
      if (!requireNamespace("pkgload", quietly = TRUE)) stop("The source viewer requires existing pkgload support.", call. = FALSE)
      suppressPackageStartupMessages(pkgload::load_all(trusted, helpers = FALSE, export_all = FALSE, quiet = TRUE))
      namespace <- asNamespace("CohortContrast")
    } else namespace <- loadNamespace("CohortContrast", lib.loc = dirname(trusted))
    if (!identical(normal(getNamespaceInfo(namespace, "path")), trusted)) stop("R loaded a different CohortContrast package.", call. = FALSE)
    mapping <- get0("incrementalViewerMapping", envir = namespace, inherits = FALSE)
    wire <- get0("ivmWire", envir = namespace, inherits = FALSE)
    if (!is.function(mapping) || !is.function(wire)) stop("This package has no incremental mapping backend.", call. = FALSE)
    input <- file("stdin", open = "r")
    request <- jsonlite::fromJSON(paste(readLines(input, warn = FALSE), collapse = "\n"), simplifyVector = FALSE)
    close(input)
    if (identical(request$action, "probe")) {
      result <- list(success = TRUE, available = TRUE, schema_version = 1L, package_root = trusted,
        package_version = as.character(utils::packageVersion("CohortContrast")),
        rscript = normal(file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")))
    } else {
      if (!is.null(request$action) && !identical(request$action, "mapping")) stop("Unknown incremental mapping action.", call. = FALSE)
      cat('COHORTCONTRAST_STAGE {"stage":"apply_mapping","elapsed_seconds":0}\n', file = stderr())
      result <- mapping(request)
    }
    sink()
    wire(result)
  }, error = function(error) {
    while (sink.number() > 0L) sink()
    list(success = FALSE, error = conditionMessage(error), schema_version = 1L)
  })
  cat(jsonlite::toJSON(response, auto_unbox = TRUE, na = "null", null = "null", digits = 17), "\n", sep = "")
  if (!isTRUE(response$success)) quit(status = 1L)
})
