#' @title CohortContrast Viewer - Interactive Disease Cohort Visualization
#' @description Functions to configure Python environment and launch the CohortContrast Viewer dashboard
#' @name CohortContrastViewer
NULL

# Package-level variables to track state
.ccv_env <- new.env(parent = emptyenv())
.ccv_env$python_configured <- FALSE
.ccv_env$app_process <- NULL
.ccv_env$app_port <- NULL

#' Get the package's Python directory path
#'
#' @return Character string with the path to the Python code
#' @noRd
.getPythonDir <- function() {
  # Check multiple possible locations for the Python files

  # 1. Check inst/python in installed package
  pkg_path <- system.file("python", package = "CohortContrast")
  if (pkg_path != "" && dir.exists(pkg_path) && file.exists(file.path(pkg_path, "app.py"))) {
    return(pkg_path)
  }

  # 2. Check inst/python/ folder (development mode)
  if (file.exists("inst/python/app.py")) {
    return(normalizePath("inst/python"))
  }

  # 3. Check custom environment variable
  custom_path <- Sys.getenv("COHORT_CONTRAST_VIEWER_PATH")
  if (custom_path != "" && dir.exists(custom_path) && file.exists(file.path(custom_path, "app.py"))) {
    return(normalizePath(custom_path))
  }

  stop("Could not locate CohortContrast Viewer Python directory. ",
       "Set COHORT_CONTRAST_VIEWER_PATH environment variable or ensure the package is installed.")
}

#' Get the path to the requirements.txt file
#'
#' @return Character string with the path to requirements.txt
#' @noRd
.getRequirementsPath <- function() {
  python_dir <- .getPythonDir()
  req_path <- file.path(python_dir, "requirements.txt")

  if (!file.exists(req_path)) {
    stop("requirements.txt not found at: ", req_path)
  }

  return(req_path)
}

#' Configure Python Environment for CohortContrast Viewer
#'
#' Sets up the Python environment for running the CohortContrast Viewer dashboard.
#' This function can create a new virtual environment or use an existing Python installation.
#'
#' @param pythonPath Optional path to a specific Python executable. If NULL,
#'   reticulate will auto-detect Python.
#' @param virtualenvName Name for the virtual environment. Default is "r-cohortcontrast-viewer".
#' @param createVenv Logical. If TRUE, creates a new virtual environment.
#'   Default is TRUE. Set to FALSE on systems without python3-venv package.
#' @param force Logical. If TRUE, recreates the virtual environment even if it exists.
#'   Default is FALSE.
#'
#' @return Invisibly returns TRUE if configuration was successful.
#'
#' @examples
#' \dontrun{
#' # Requires a reticulate-compatible Python installation.
#' if (interactive() && requireNamespace("reticulate", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   getPythonInfo()
#' }
#' }
#'
#' @export
configurePython <- function(pythonPath = NULL,
                            virtualenvName = "r-cohortcontrast-viewer",
                            createVenv = TRUE,
                            force = FALSE) {
  assertPackagesAvailable("reticulate", "CohortContrast Viewer Python configuration")

  message("Configuring Python environment for CohortContrast Viewer...")

  if (createVenv) {
    # Check if virtual environment exists
    venv_exists <- virtualenvName %in% reticulate::virtualenv_list()

    if (venv_exists && !force) {
      message("Virtual environment '", virtualenvName, "' already exists. ",
              "Using existing environment. Set force=TRUE to recreate.")
    } else {
      if (venv_exists && force) {
        message("Removing existing virtual environment...")
        reticulate::virtualenv_remove(virtualenvName, confirm = FALSE)
      }

      message("Creating virtual environment '", virtualenvName, "'...")

      # Try to create venv, with helpful error message if it fails
      tryCatch({
        if (!is.null(pythonPath)) {
          reticulate::virtualenv_create(virtualenvName, python = pythonPath)
        } else {
          reticulate::virtualenv_create(virtualenvName)
        }
        message("Virtual environment created successfully.")
      }, error = function(e) {
        if (grepl("venv|ensurepip", e$message, ignore.case = TRUE)) {
          stop("Failed to create virtual environment. The python3-venv package ",
               "may not be installed.\n\n",
               "Solutions:\n",
               "1. Install python3-venv: sudo apt-get install python3-venv\n",
               "2. Use system Python directly:\n",
               "   configurePython(pythonPath = '/usr/bin/python3', createVenv = FALSE)\n\n",
               "Original error: ", e$message)
        } else {
          stop(e)
        }
      })
    }

    # Use the virtual environment
    reticulate::use_virtualenv(virtualenvName, required = TRUE)
    .ccv_env$virtualenvName <- virtualenvName

  } else {
    # Use system Python directly (no virtual environment)
    if (!is.null(pythonPath)) {
      message("Using system Python: ", pythonPath)
      reticulate::use_python(pythonPath, required = TRUE)
    } else {
      # Try to find Python automatically
      pythonPath <- Sys.which("python3")
      if (pythonPath == "") {
        pythonPath <- Sys.which("python")
      }
      if (pythonPath != "") {
        message("Using system Python: ", pythonPath)
        reticulate::use_python(pythonPath, required = TRUE)
      } else {
        stop("Could not find Python. Please specify `pythonPath`.")
      }
    }
    .ccv_env$virtualenvName <- NULL
  }

  .ccv_env$python_configured <- TRUE

  message("Python configuration complete.")
  message("Python version: ", reticulate::py_config()$version)
  message("Python path: ", reticulate::py_config()$python)

  invisible(TRUE)
}

#' Get Python Configuration Information
#'
#' Returns information about the current Python configuration for the CohortContrast Viewer.
#'
#' @return A list with Python configuration details
#'
#' @examples
#' \dontrun{
#' # Requires a reticulate-compatible Python installation.
#' if (interactive() && requireNamespace("reticulate", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   getPythonInfo()
#' }
#' }
#'
#' @export
getPythonInfo <- function() {
  assertPackagesAvailable("reticulate", "retrieving CohortContrast Viewer Python configuration")
  config <- reticulate::py_config()

  list(
    python_version = config$version,
    pythonPath = config$python,
    virtualenv = if (exists("virtualenvName", envir = .ccv_env)) .ccv_env$virtualenvName else NA,
    configured = .ccv_env$python_configured,
    numpy_available = reticulate::py_module_available("numpy"),
    pandas_available = reticulate::py_module_available("pandas"),
    dash_available = reticulate::py_module_available("dash")
  )
}

#' Install Python Dependencies
#'
#' Installs the required Python packages for the CohortContrast Viewer.
#'
#' @param upgrade Logical. If TRUE, upgrades existing packages. Default is FALSE.
#' @param quiet Logical. If TRUE, suppresses pip output. Default is FALSE.
#' @param user Logical. If TRUE, installs to user site-packages (--user flag).
#'   Useful when not using a virtual environment. Default is NULL (auto-detect).
#'
#' @return Invisibly returns TRUE if installation was successful.
#'
#' @examples
#' \dontrun{
#' if (interactive() &&
#'     requireNamespace("reticulate", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   installPythonDeps(user = TRUE)
#' }
#' }
#'
#' @export
installPythonDeps <- function(upgrade = FALSE, quiet = FALSE, user = NULL) {
  assertPackagesAvailable("reticulate", "CohortContrast Viewer Python dependency installation")

  if (!.ccv_env$python_configured) {
    message("Python not configured. Running configurePython() first...")
    configurePython()
  }

  req_path <- .getRequirementsPath()
  message("Installing Python dependencies from: ", req_path)

  # Auto-detect if we should use --user flag
  # Use --user when not in a virtual environment
  if (is.null(user)) {
    user <- is.null(.ccv_env$virtualenvName)
    if (user) {
      message("No virtual environment detected. Installing to user directory (--user).")
    }
  }

  # Build pip options
  pip_options <- c("-r", req_path)
  if (upgrade) pip_options <- c(pip_options, "--upgrade")
  if (user) pip_options <- c(pip_options, "--user")

  # Use reticulate to run pip
  tryCatch({
    reticulate::py_install(
      packages = NULL,
      pip = TRUE,
      pip_options = pip_options
    )
    message("Python dependencies installed successfully.")
    invisible(TRUE)
  }, error = function(e) {
    # Fallback: use system pip directly
    message("Trying alternative installation method...")
    pythonPath <- reticulate::py_config()$python
    pip_cmd <- paste(pythonPath, "-m pip install -r", shQuote(req_path))
    if (upgrade) pip_cmd <- paste(pip_cmd, "--upgrade")
    if (user) pip_cmd <- paste(pip_cmd, "--user")

    result <- system(pip_cmd, intern = FALSE)
    if (result != 0) {
      stop("Failed to install Python dependencies.\n",
           "Try running manually: ", pip_cmd, "\n",
           "Original error: ", e$message)
    }
    message("Python dependencies installed successfully.")
    invisible(TRUE)
  })
}

#' Check Python Dependencies
#'
#' Checks if all required Python packages are installed at compatible versions.
#'
#' @return A data frame with package names and their installation status.
#'   \code{installed} is FALSE when Plotly or Kaleido is below its required minimum.
#'
#' @examples
#' \dontrun{
#' # Run after choosing the Python environment used by the Viewer.
#' if (interactive() &&
#'     requireNamespace("reticulate", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   checkPythonDeps()
#' }
#' }
#'
#' @export
checkPythonDeps <- function() {
  assertPackagesAvailable("reticulate", "checking CohortContrast Viewer Python dependencies")
  required_packages <- c(
    "dash",
    "dash_bootstrap_components",
    "dash_ag_grid",
    "pandas",
    "numpy",
    "plotly",
    "kaleido",
    "scipy",
    "sklearn",
    "sklearn_extra",
    "diskcache"
  )

  status <- sapply(required_packages, function(pkg) {
    # Handle underscore vs hyphen in package names
    pkg_check <- gsub("_", "-", pkg)
    reticulate::py_module_available(pkg) || reticulate::py_module_available(pkg_check)
  })

  # Kaleido 1 requires Plotly >= 6.1.1. An importable older installation is
  # insufficient for PNG export, even though interactive HTML still works.
  minimum_versions <- c(plotly = "6.1.1", kaleido = "1.0.0")
  for (pkg in names(minimum_versions)) {
    if (!isTRUE(status[[pkg]])) next
    status[[pkg]] <- tryCatch({
      version <- reticulate::py_eval(sprintf(
        "__import__('importlib.metadata', fromlist=['version']).version('%s')", pkg
      ), convert = TRUE)
      utils::compareVersion(version, minimum_versions[[pkg]]) >= 0
    }, error = function(e) FALSE)
  }

  result <- data.frame(
    package = required_packages,
    installed = status,
    stringsAsFactors = FALSE
  )

  missing <- result[!result$installed, "package"]
  if (length(missing) > 0) {
    missing_labels <- vapply(missing, function(pkg) {
      if (pkg %in% names(minimum_versions)) {
        paste0(pkg, " (requires >= ", minimum_versions[[pkg]], ")")
      } else pkg
    }, character(1))
    message("Missing or incompatible packages: ", paste(missing_labels, collapse = ", "))
    message("Run installPythonDeps() to install compatible packages.")
  } else {
    message("All required Python packages are installed.")
  }
  message("PNG export also requires Chrome or Chromium; installPythonDeps() does not install a browser.")

  return(result)
}

#' Install Python Dependencies Offline
#'
#' Installs Python packages from pre-downloaded wheel files (offline installation).
#' This is useful for air-gapped servers without internet access.
#'
#' @param packagesDir Path to directory containing wheel files or a .zip archive.
#'   This argument is required in CRAN builds.
#' @param platform Platform identifier. Default is "linux_x86_64".
#' @param cleanup Logical. If TRUE, removes extracted files after installation.
#'   Default is TRUE.
#'
#' @return Invisibly returns TRUE if installation was successful.
#'
#' @details
#' The function supports two formats:
#' \itemize{
#'   \item A .zip file (e.g., "linux_x86_64.zip") containing wheel files
#'   \item A directory containing .whl files directly
#' }
#'
#' For offline installation:
#' \enumerate{
#'   \item Download wheel files on a machine with internet access
#'   \item Copy the packages folder to the offline server
#'   \item Run this function to install from local files
#' }
#'
#' @examples
#' \dontrun{
#' packagesDir <- Sys.getenv("COHORT_CONTRAST_WHEELS")
#' if (interactive() &&
#'     requireNamespace("reticulate", quietly = TRUE) &&
#'     nzchar(packagesDir) &&
#'     dir.exists(packagesDir)) {
#'   configurePython(createVenv = FALSE)
#'   installPythonDepsOffline(packagesDir = packagesDir)
#' }
#' }
#'
#' @export
installPythonDepsOffline <- function(packagesDir = NULL,
                                     platform = "linux_x86_64",
                                     cleanup = TRUE) {
  assertPackagesAvailable("reticulate", "offline CohortContrast Viewer Python dependency installation")

  if (!.ccv_env$python_configured) {
    message("Python not configured. Running configurePython() first...")
    configurePython(createVenv = FALSE)
  }

  if (is.null(packagesDir)) {
    stop(
      "`packagesDir` is required for offline installation. ",
      "Provide a directory containing either `", platform, ".zip` or `", platform, "/*.whl`."
    )
  }

  packagesDir <- normalizePath(packagesDir, mustWork = TRUE)
  message("Looking for packages in: ", packagesDir)

  # Determine the source (zip or folder)
  zip_file <- file.path(packagesDir, paste0(platform, ".zip"))
  folder_path <- file.path(packagesDir, platform)
  temp_extract_dir <- NULL

  if (file.exists(zip_file)) {
    message("Found compressed packages: ", basename(zip_file))
    message("Extracting...")

    # Extract to temp directory
    temp_extract_dir <- file.path(tempdir(), paste0("ccv_packages_", Sys.getpid()))
    dir.create(temp_extract_dir, showWarnings = FALSE, recursive = TRUE)

    utils::unzip(zip_file, exdir = temp_extract_dir)
    wheel_dir <- temp_extract_dir

    wheel_files <- list.files(wheel_dir, pattern = "\\.whl$", full.names = TRUE)
    message("Extracted ", length(wheel_files), " wheel files")

  } else if (dir.exists(folder_path)) {
    message("Found packages folder: ", platform)
    wheel_dir <- folder_path
    wheel_files <- list.files(wheel_dir, pattern = "\\.whl$", full.names = TRUE)
    message("Found ", length(wheel_files), " wheel files")

  } else {
    stop("No packages found!\n",
         "Expected: ", zip_file, "\n",
         "Or: ", folder_path, "\n",
         "Download packages first or specify `packagesDir`.")
  }

  if (length(wheel_files) == 0) {
    stop("No .whl files found in: ", wheel_dir)
  }

  # Install using pip with --find-links
  message("Installing packages offline...")

  pythonPath <- reticulate::py_config()$python
  pip_cmd <- paste(
    pythonPath, "-m pip install --user --no-index",
    "--find-links", shQuote(wheel_dir),
    "dash dash-bootstrap-components dash-ag-grid",
    "pandas pyarrow numpy scipy",
    "plotly diskcache psutil multiprocess",
    "scikit-learn scikit-learn-extra"
  )

  result <- system(pip_cmd, intern = FALSE)

  # Cleanup temp directory
  if (!is.null(temp_extract_dir) && cleanup && dir.exists(temp_extract_dir)) {
    message("Cleaning up temporary files...")
    unlink(temp_extract_dir, recursive = TRUE)
  }

  if (result != 0) {
    stop("Installation failed. Check the error messages above.")
  }

  message("Offline installation complete!")
  invisible(TRUE)
}

#' Run CohortContrast Viewer Dashboard
#'
#' Launches the CohortContrast Viewer interactive dashboard.
#'
#' @param dataDir Path to the directory containing parquet data files.
#'   If NULL, defaults to the current working directory (`getwd()`).
#' @param port Port number for the Dash server. Default is 8050.
#' @param host Host address. Default is "127.0.0.1" (localhost).
#' @param mode Run mode. One of `"simple"`, `"server"`, `"debug"`.
#'   `"simple"` hides debug-style output and is the default.
#'   `"server"` enables file logging suitable for hosted/server runs.
#'   `"debug"` enables maximum debug features.
#' @param logFile Optional log file path for `"server"` (or `"debug"`) mode.
#'   If NULL in `"server"` mode, defaults to `file.path(dataDir, "contrast_viewer.log")`.
#' @param allowExports Logical. If FALSE, disables export actions (TSV/PNG) in the UI.
#'   Default is TRUE.
#' @param openBrowser Logical. If TRUE, opens the dashboard in the default browser.
#'   Default is TRUE.
#' @param background Logical. If TRUE, runs the server in the background.
#'   Default is TRUE.
#'
#' @return If background is TRUE, invisibly returns the process object.
#'   If FALSE, blocks until the server is stopped.
#'
#' @examples
#' \dontrun{
#' # Requires a reticulate-compatible Python installation and Viewer dependencies.
#' if (interactive() &&
#'     requireNamespace("reticulate", quietly = TRUE) &&
#'     requireNamespace("processx", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   deps <- checkPythonDeps()
#'   if (all(deps$installed)) {
#'     summaryDir <- system.file("example", "st", "lc500s", package = "CohortContrast")
#'     runCohortContrastViewer(
#'       dataDir = summaryDir,
#'       openBrowser = FALSE,
#'       background = TRUE
#'     )
#'     stopCohortContrastViewer()
#'   }
#' }
#' }
#'
#' @export
runCohortContrastViewer <- function(dataDir = NULL,
                                port = 8050,
                                host = "127.0.0.1",
                                mode = c("simple", "server", "debug"),
                                logFile = NULL,
                                allowExports = TRUE,
                                openBrowser = TRUE,
                                background = TRUE) {
  assertPackagesAvailable("reticulate", "running CohortContrast Viewer")

  mode <- match.arg(mode)

  if (!is.logical(allowExports) || length(allowExports) != 1 || is.na(allowExports)) {
    stop("allowExports must be TRUE or FALSE.")
  }

  # Check Python configuration
  if (!.ccv_env$python_configured) {
    message("Python not configured. Running configurePython() first...")
    configurePython()
  }

  # Check if app is already running
  if (!is.null(.ccv_env$app_process) && .ccv_env$app_process$is_alive()) {
    message("CohortContrast Viewer is already running on port ", .ccv_env$app_port)
    message("URL: http://", host, ":", .ccv_env$app_port)
    message("Use stopCohortContrastViewer() to stop the current instance.")
    return(invisible(.ccv_env$app_process))
  }

  python_dir <- .getPythonDir()
  app_path <- file.path(python_dir, "app.py")

  if (!file.exists(app_path)) {
    stop("app.py not found at: ", app_path)
  }

  # Set environment variables for the app
  env_vars <- list(
    CONTRAST_VIEWER_PORT = as.character(port),
    CONTRAST_VIEWER_HOST = host
  )

  if (is.null(dataDir)) {
    dataDir <- getwd()
  }
  if (!dir.exists(dataDir)) {
    stop("Data directory does not exist: ", dataDir)
  }
  data_dir_abs <- normalizePath(dataDir)
  env_vars$CONTRAST_VIEWER_DATA_DIR <- data_dir_abs
  env_vars$CONTRAST_VIEWER_MODE <- mode
  env_vars$CONTRAST_VIEWER_ALLOW_EXPORTS <- if (isTRUE(allowExports)) "1" else "0"
  env_vars$CONTRAST_VIEWER_DEBUG <- if (identical(mode, "debug")) "1" else "0"
  # Draft mappings must use this R session's exact package and libraries.
  env_vars$CONTRAST_VIEWER_RSCRIPT <- normalizePath(file.path(R.home("bin"),
    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"), mustWork = TRUE)
  env_vars$CONTRAST_VIEWER_R_PACKAGE_DIR <- normalizePath(
    getNamespaceInfo(asNamespace("CohortContrast"), "path"), mustWork = TRUE)
  env_vars$CONTRAST_VIEWER_R_LIBRARIES <- as.character(jsonlite::toJSON(
    as.list(.libPaths()), auto_unbox = TRUE))

  if (identical(mode, "server") || identical(mode, "debug")) {
    if (is.null(logFile) || !nzchar(trimws(logFile))) {
      if (identical(mode, "server")) {
        logFile <- file.path(data_dir_abs, "contrast_viewer.log")
      }
    }
    if (!is.null(logFile) && nzchar(trimws(logFile))) {
      logFile <- normalizePath(path.expand(logFile), mustWork = FALSE)
      env_vars$CONTRAST_VIEWER_LOG_FILE <- logFile
    }
  }

  message("Starting CohortContrast Viewer...")
  message("App directory: ", python_dir)
  message("Data directory: ", data_dir_abs)
  message("Mode: ", mode)
  if (!isTRUE(allowExports)) {
    message("Exports are disabled for this run.")
  }
  if (!is.null(env_vars$CONTRAST_VIEWER_LOG_FILE)) {
    message("Log file: ", env_vars$CONTRAST_VIEWER_LOG_FILE)
  }
  message("Port: ", port)

  # Get Python path

  pythonPath <- reticulate::py_config()$python

  if (background) {
    # Run in background using processx
    if (!requireNamespace("processx", quietly = TRUE)) {
      stop("Package 'processx' is required for background execution.\n",
           "Install it with: install.packages('processx')")
    }

    # Set up environment
    env <- Sys.getenv()
    for (name in names(env_vars)) {
      env[name] <- env_vars[[name]]
    }

    .ccv_env$app_process <- processx::process$new(
      command = pythonPath,
      args = c(app_path),
      wd = python_dir,
      env = env,
      stdout = "",
      stderr = ""
    )

    .ccv_env$app_port <- port

    # Wait a moment for the server to start
    Sys.sleep(2)

    if (.ccv_env$app_process$is_alive()) {
      url <- paste0("http://", host, ":", port)
      message("CohortContrast Viewer is running!")
      message("URL: ", url)

      if (openBrowser) {
        utils::browseURL(url)
      }

      message("\nUse stopCohortContrastViewer() to stop the server.")
      return(invisible(.ccv_env$app_process))
    } else {
      # Check for errors
      err_msg <- tryCatch({
        paste(.ccv_env$app_process$read_all_error_lines(), collapse = "\n")
      }, error = function(e) "")
      exit_status <- tryCatch(.ccv_env$app_process$get_exit_status(), error = function(e) NA_integer_)
      if (nzchar(err_msg)) {
        stop("Failed to start CohortContrast Viewer. Exit status: ", exit_status, ". Error: ", err_msg)
      }
      stop("Failed to start CohortContrast Viewer. Exit status: ", exit_status, ".")
    }

  } else {
    # Run in foreground (blocking)
    message("Running in foreground mode. Press Ctrl+C to stop.")

    # Set environment variables
    old_env <- Sys.getenv(names(env_vars), unset = NA)
    do.call(Sys.setenv, env_vars)

    on.exit({
      # Restore old environment
      for (name in names(old_env)) {
        if (is.na(old_env[name])) {
          Sys.unsetenv(name)
        } else {
          do.call(Sys.setenv, as.list(stats::setNames(old_env[name], name)))
        }
      }
    })

    if (openBrowser) {
      utils::browseURL(paste0("http://", host, ":", port))
    }

    # Run the app
    system2(pythonPath, args = app_path, wait = TRUE)
  }
}

#' Stop CohortContrast Viewer Dashboard
#'
#' Stops a running CohortContrast Viewer dashboard instance.
#'
#' @return Invisibly returns TRUE if the server was stopped.
#'
#' @examples
#' \dontrun{
#' # Requires a reticulate-compatible Python installation and Viewer dependencies.
#' if (interactive() &&
#'     requireNamespace("reticulate", quietly = TRUE) &&
#'     requireNamespace("processx", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   deps <- checkPythonDeps()
#'   if (all(deps$installed)) {
#'     summaryDir <- system.file("example", "st", "lc500s", package = "CohortContrast")
#'     runCohortContrastViewer(
#'       dataDir = summaryDir,
#'       openBrowser = FALSE,
#'       background = TRUE
#'     )
#'     stopCohortContrastViewer()
#'   }
#' }
#' }
#'
#' @export
stopCohortContrastViewer <- function() {
  if (is.null(.ccv_env$app_process)) {
    message("No CohortContrast Viewer instance is running.")
    return(invisible(FALSE))
  }

  if (!.ccv_env$app_process$is_alive()) {
    message("CohortContrast Viewer has already stopped.")
    .ccv_env$app_process <- NULL
    .ccv_env$app_port <- NULL
    return(invisible(FALSE))
  }

  message("Stopping CohortContrast Viewer...")
  .ccv_env$app_process$kill()

  # Wait for process to stop
  Sys.sleep(1)

  if (!.ccv_env$app_process$is_alive()) {
    message("CohortContrast Viewer stopped successfully.")
    .ccv_env$app_process <- NULL
    .ccv_env$app_port <- NULL
    return(invisible(TRUE))
  } else {
    warning("Failed to stop CohortContrast Viewer gracefully. Forcing termination...")
    .ccv_env$app_process$kill_tree()
    .ccv_env$app_process <- NULL
    .ccv_env$app_port <- NULL
    return(invisible(TRUE))
  }
}


#' Pre-compute Summary Data for a Study
#'
#' Generates aggregated summary data from patient-level parquet files,
#' removing all individual patient information. This creates a "summary mode"
#' dataset without patient identifiers. Review the selected disclosure settings
#' before sharing the output.
#'
#' Named-comparison studies export complete all-record and applicable numbered
#' occurrence analyses (1 to 10) in separate folders, retaining every comparator.
#' Numbering uses distinct finite recorded relative times per patient/concept key.
#' Patients without the selected occurrence remain in the cohort denominator. The selected
#' analysis is also exposed at the root for older readers. Both views can be read
#' and switched without patient records using [readSummary()] and [setOccurrenceMode()].
#' Exporting several views requires more computation and disk space than one view.
#'
#' The function pre-computes:
#' - Concept-level timing for all occurrences and for the first record per patient
#' - Age and gender statistics per concept
#' - Ordinal concept summaries (1st, 2nd, 3rd occurrences)
#' - Clustering results for k=2,3,4,5 clusters
#' - Cluster overlap and differentiation metrics
#' - Occurrence-count, patient-burden and pair-timing tables for external analysis
#'
#' @param studyPath A patient-level `CohortContrastObject` or the path to a directory
#'   containing patient-level parquet files (data_patients.parquet,
#'   data_features.parquet, etc.). Objects are saved privately to a temporary
#'   study folder, which is removed when this function finishes or fails.
#' @param outputPath Summary output folder, separate from studyPath. Default is
#'   studyPath + "_summary" for path input. Required for object input. Use an empty
#'   folder for a new export. Unrelated CSVs already in an output folder are
#'   rejected rather than deleted. Folders containing patient-level study files
#'   are rejected to keep aggregate exports separate from patient data.
#' @param clusterKValues Vector of k values to pre-compute clustering for.
#'   Default is c(2, 3, 4, 5).
#' @param conceptLimit Maximum number of concepts to use for clustering.
#'   Default is 60.
#' @param minCellCount Minimum patient count for small cell suppression (privacy).
#'   Existing viewer tables round counts between 1 and (minCellCount-1) up to
#'   minCellCount. New occurrence and burden tables merge adjacent bands instead.
#'   Pair timing and numbered-occurrence timing always require at least
#'   max(minCellCount, 5) actual patients. Unsupported pair counts are missing;
#'   pairs with insufficient support are omitted. Pair medians and correlations
#'   require at least 20 patients. Counts are never raised to meet these rules.
#'   Default is 0, disabling legacy suppression while retaining these timing
#'   requirements. Set to e.g. 5 to apply suppression to the other tables.
#' @param maxParallelJobs Maximum number of parallel clustering jobs.
#'   Default is 1 (sequential) to avoid out-of-memory errors on servers.
#'   Set to 2-4 on machines with ample RAM for faster execution.
#' @param minibatchKMeansCutoffPatients If target patient count is greater than
#'   this value, clustering uses MiniBatchKMeans instead of KMedoids.
#'   Default is 50000.
#' @param generatorTables Include the additional aggregate tables. Default is TRUE.
#'   Cluster solutions with a cluster smaller than max(minCellCount, 20) are skipped.
#'   FALSE omits these additional tables and retains the earlier clustering
#'   rules. First-occurrence timing and export status are always generated.
#' @param overlapConceptLimit Maximum number of full clinical rows included in
#'   overlap pair calculations, independently of `conceptLimit`. A positive whole
#'   number or `Inf` for no limit. Default is 500. With automatic occurrence
#'   selection, main rows take priority within this limit. With explicit
#'   `overlapOccurrences`, insufficient capacity raises an error and preserves
#'   the previous complete export.
#' @param overlapOccurrences Numbered occurrence rows to include in overlap pairs
#'   in the all-record analysis, in addition to every retained main row. `NULL`
#'   keeps automatic selection with main rows first; `integer(0)` explicitly
#'   selects main rows only. Otherwise provide whole numbers from 1 to 10;
#'   duplicates are removed and ranks sorted. Numbered analysis views retain
#'   only their own selected occurrence. Larger selections require more memory
#'   and computation because the number of pairs grows quadratically.
#'
#' @return A list with:
#'   \item{outputPath}{Path to the generated summary directory.}
#'   \item{files}{Named list of generated file paths}
#'   \item{metadata}{Study metadata including demographics and clustering info}
#'   \item{status}{Export state (complete or partial) and a compact table of
#'     written, skipped and failed outputs with reasons.}
#'   \item{comparisons}{For a named-comparison study, exports for each saved
#'     comparison. All named views are exported, with the active view also
#'     materialized at the root for older readers.}
#'   \item{activeComparison}{The active named view, when exporting a comparison study.}
#'
#' @examples
#' \dontrun{
#' # Requires a reticulate-compatible Python installation and Viewer dependencies.
#' if (interactive() && requireNamespace("reticulate", quietly = TRUE) &&
#'     (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
#'   configurePython(createVenv = FALSE)
#'   deps <- checkPythonDeps()
#'   if (all(deps$installed)) {
#'     studyPath <- system.file("example", "st", "lc500", package = "CohortContrast")
#'     outputPath <- file.path(tempdir(), "lc500_summary")
#'     result <- precomputeSummary(
#'       studyPath = studyPath,
#'       outputPath = outputPath,
#'       clusterKValues = c(2, 3),
#'       conceptLimit = 20,
#'       maxParallelJobs = 1
#'     )
#'     result$outputPath
#'   }
#' }
#' }
#'
#' @md
#' @export
precomputeSummary <- function(studyPath,
                              outputPath = NULL,
                              clusterKValues = c(2, 3, 4, 5),
                              conceptLimit = 60,
                              minCellCount = 0,
                              maxParallelJobs = 1,
                              minibatchKMeansCutoffPatients = 50000,
                              generatorTables = TRUE,
                              overlapConceptLimit = 500,
                              overlapOccurrences = NULL) {
  overlapOptions <- normalizeSummaryOverlapOptions(overlapConceptLimit, overlapOccurrences)
  options <- list(clusterKValues = clusterKValues, conceptLimit = conceptLimit,
    minCellCount = minCellCount, maxParallelJobs = maxParallelJobs,
    minibatchKMeansCutoffPatients = minibatchKMeansCutoffPatients, generatorTables = generatorTables,
    overlapConceptLimit = overlapOptions$overlapConceptLimit,
    overlapOccurrences = overlapOptions$overlapOccurrences)
  if (!is.logical(generatorTables) || length(generatorTables) != 1L || is.na(generatorTables)) {
    stop("generatorTables must be TRUE or FALSE")
  }
  comparisonInput <- hasComparisonStudy(studyPath) || (is.list(studyPath) && is.list(studyPath$comparisonSource))
  if (is.character(studyPath) && length(studyPath) == 1L && dir.exists(studyPath)) {
    manifest <- readComparisonManifest(studyPath)
    if (!is.null(manifest)) {
      if (manifest$mode != "patient") stop("Summary precomputation requires patient-level input.", call. = FALSE)
      sourcePath <- normalizePath(studyPath, winslash = "/", mustWork = TRUE)
      if (is.null(outputPath)) outputPath <- paste0(sourcePath, "_summary")
      validateStudyFolderPath(outputPath, "outputPath")
      if (identical(normalizePath(outputPath, winslash = "/", mustWork = FALSE), sourcePath)) {
        stop("`outputPath` must be separate from the patient-level study folder.", call. = FALSE)
      }
      studyPath <- readComparisonStudyFolder(sourcePath)
      comparisonInput <- TRUE
    }
  }
  if (comparisonInput) {
    if (is.null(outputPath)) stop("`outputPath` is required when `studyPath` is a CohortContrastObject.", call. = FALSE)
    return(precomputeComparisonSummary(studyPath, outputPath, options))
  }
  do.call(precomputeSummaryLegacy, c(list(studyPath = studyPath, outputPath = outputPath), options))
}

normalizeSummaryOverlapOptions <- function(overlapConceptLimit, overlapOccurrences) {
  numericVector <- function(value) is.numeric(value) && !is.complex(value) && is.null(dim(value))
  if (!numericVector(overlapConceptLimit) || length(overlapConceptLimit) != 1L ||
      is.na(overlapConceptLimit) || overlapConceptLimit <= 0 ||
      (is.finite(overlapConceptLimit) && overlapConceptLimit != trunc(overlapConceptLimit))) {
    stop("overlapConceptLimit must be a positive whole number or Inf.", call. = FALSE)
  }
  if (!is.null(overlapOccurrences)) {
    if (!numericVector(overlapOccurrences) || any(!is.finite(overlapOccurrences)) ||
        any(overlapOccurrences != trunc(overlapOccurrences)) ||
        any(overlapOccurrences < 1 | overlapOccurrences > 10)) {
      stop("overlapOccurrences must be NULL, integer(0), or whole numbers from 1 to 10.", call. = FALSE)
    }
    overlapOccurrences <- sort(unique(as.integer(overlapOccurrences)))
  }
  list(overlapConceptLimit = unname(as.numeric(overlapConceptLimit)),
       overlapOccurrences = overlapOccurrences)
}

precomputeSummaryLegacy <- function(studyPath,
                              outputPath = NULL,
                              clusterKValues = c(2, 3, 4, 5),
                              conceptLimit = 60,
                              minCellCount = 0,
                              maxParallelJobs = 1,
                              minibatchKMeansCutoffPatients = 50000,
                              generatorTables = TRUE,
                              preserveTargetPopulation = FALSE,
                              occurrenceMode = "all",
                              timeOriginDays = NULL,
                              overlapConceptLimit = 500,
                              overlapOccurrences = NULL) {
  overlapOptions <- normalizeSummaryOverlapOptions(overlapConceptLimit, overlapOccurrences)
  occurrenceMode <- normalizeOccurrenceMode(occurrenceMode)
  if (!is.null(timeOriginDays)) timeOriginDays <- validateTimeOriginDays(timeOriginDays)
  if (!is.logical(generatorTables) || length(generatorTables) != 1L || is.na(generatorTables)) {
    stop("generatorTables must be TRUE or FALSE")
  }
  if (!is.numeric(minibatchKMeansCutoffPatients) || length(minibatchKMeansCutoffPatients) != 1 || is.na(minibatchKMeansCutoffPatients) || minibatchKMeansCutoffPatients < 1000) {
    stop("minibatchKMeansCutoffPatients must be a single numeric value >= 1000")
  }

  objectInput <- is.list(studyPath)
  if (objectInput) {
    validatePatientStudyObject(studyPath)
    if (is.null(outputPath)) {
      stop("`outputPath` is required when `studyPath` is a CohortContrastObject.", call. = FALSE)
    }
  } else {
    validateStudyFolderPath(studyPath, "studyPath")
    studyPath <- normalizePath(path.expand(studyPath), mustWork = TRUE)
    if (!file.exists(file.path(studyPath, "data_patients.parquet"))) {
      stop("data_patients.parquet not found in: ", studyPath)
    }
  }

  if (!is.null(outputPath)) {
    validateStudyFolderPath(outputPath, "outputPath")
    outputPath <- normalizePath(path.expand(outputPath), mustWork = FALSE)
    if (file.exists(outputPath) && !dir.exists(outputPath)) {
      stop("`outputPath` is an existing file: ", outputPath, call. = FALSE)
    }
    if (!objectInput && identical(outputPath, studyPath)) {
      stop("`outputPath` must be separate from the patient-level study folder.", call. = FALSE)
    }
  }
  summaryDestination <- if (is.null(outputPath)) paste0(studyPath, "_summary") else outputPath
  patientFiles <- c("data_patients.parquet", "data_initial.parquet", "data_person.parquet")
  if (any(file.exists(file.path(summaryDestination, patientFiles)))) {
    stop("`outputPath` contains patient-level study files. Choose a separate summary folder: ",
         summaryDestination, call. = FALSE)
  }

  if (objectInput) {
    temporaryStudy <- tempfile("cohortcontrast-summary-input-")
    on.exit(unlink(temporaryStudy, recursive = TRUE, force = TRUE), add = TRUE)
    studyPath <- saveCohortContrastStudy(studyPath, temporaryStudy)
  }

  assertPackagesAvailable("reticulate", "summary precomputation")
  if (!.ccv_env$python_configured) {
    message("Python not configured. Running configurePython() first...")
    configurePython()
  }

  # Get Python directory
  python_dir <- .getPythonDir()

  # Build Python command
  pythonPath <- reticulate::py_config()$python

  # Create the Python script call
  # Handle conceptLimit = Inf (use None in Python to mean "all concepts")
  concept_limit_py <- if (is.infinite(conceptLimit)) "None" else as.character(as.integer(conceptLimit))
  overlap_limit_py <- if (is.infinite(overlapOptions$overlapConceptLimit)) "None" else {
    sprintf("%.0f", overlapOptions$overlapConceptLimit)
  }
  overlap_occurrences_py <- if (is.null(overlapOptions$overlapOccurrences)) "None" else {
    as.character(jsonlite::toJSON(overlapOptions$overlapOccurrences, auto_unbox = FALSE))
  }

  script_code <- sprintf('
import sys
sys.path.insert(0, %s)
from precompute.summarize import precompute_study_summary
import json

result = precompute_study_summary(
    study_path=%s,
    output_path=%s,
    cluster_k_values=%s,
    concept_limit=%s,
    min_cell_count=%d,
    max_parallel_jobs=%d,
    minibatch_kmeans_cutoff_patients=%d,
    generator_tables=%s,
    preserve_target_population=%s,
    occurrence_mode=%s,
    time_origin_days=%s,
    overlap_concept_limit=%s,
    overlap_occurrences=%s
)

# Print result as JSON for R to parse
print("__RESULT_START__")
print(json.dumps(result, default=str))
print("__RESULT_END__")
',
    jsonlite::toJSON(python_dir, auto_unbox = TRUE),
    jsonlite::toJSON(studyPath, auto_unbox = TRUE),
    if (is.null(outputPath)) "None" else jsonlite::toJSON(outputPath, auto_unbox = TRUE),
    paste0("[", paste(clusterKValues, collapse = ", "), "]"),
    concept_limit_py,
    as.integer(minCellCount),
    as.integer(maxParallelJobs),
    as.integer(minibatchKMeansCutoffPatients),
    if (generatorTables) "True" else "False",
    if (preserveTargetPopulation) "True" else "False",
    jsonlite::toJSON(occurrenceMode, auto_unbox = TRUE),
    if (is.null(timeOriginDays)) "None" else as.character(timeOriginDays),
    overlap_limit_py,
    overlap_occurrences_py
  )

  message("Pre-computing summary data for: ", studyPath)
  message("This may take a few minutes for large datasets...")

  # Run Python script
  result <- tryCatch({
    output <- system2(
      pythonPath,
      args = c("-c", shQuote(script_code)),
      stdout = TRUE,
      stderr = TRUE
    )

    # Find and parse JSON result
    start_idx <- which(output == "__RESULT_START__")
    end_idx <- which(output == "__RESULT_END__")

    if (length(start_idx) > 0 && length(end_idx) > 0) {
      json_str <- paste(output[(start_idx + 1):(end_idx - 1)], collapse = "\n")
      result <- jsonlite::fromJSON(json_str)

      # Print progress messages (everything before __RESULT_START__)
      if (start_idx > 1) {
        cat(paste(output[1:(start_idx - 1)], collapse = "\n"), "\n")
      }

      result
    } else {
      # Print all output if parsing fails
      cat(paste(output, collapse = "\n"), "\n")
      detail <- if (length(output)) paste0(": ", utils::tail(output, 1L)) else ""
      stop("Failed to parse Python output", detail)
    }
  }, error = function(e) {
    stop("Pre-computation failed: ", e$message)
  })

  if (!is.null(result$output_path)) {
    if (is.null(result$outputPath)) {
      result$outputPath <- result$output_path
    }
    result$output_path <- NULL
  }

  if (identical(result$status$state, "partial")) {
    message("\nSummary generated with missing outputs. See result$status$outputs.")
  } else {
    message("\nSummary generation complete!")
  }
  outputDir <- result$outputPath
  message("Output directory: ", outputDir)
  message("Files generated: ", length(result$files))

  return(result)
}


#' Check if a Data Directory Contains Summary Mode Data
#'
#' Determines whether a data directory contains pre-computed summary data
#' (summary mode) or patient-level data (patient mode).
#'
#' @param dataDir Path to the data directory
#'
#' @return A list with:
#'   \item{mode}{"summary" or "patient"}
#'   \item{has_clustering}{Logical, whether clustering data is available}
#'   \item{clusterKValues}{Vector of available k values for clustering}
#'
#' @examples
#' studyPath <- system.file("example", "st", "lc500s", package = "CohortContrast")
#' info <- checkDataMode(studyPath)
#' info$mode
#'
#' @export
checkDataMode <- function(dataDir) {
  dataDir <- normalizePath(dataDir, mustWork = TRUE)
  manifest <- readComparisonManifest(dataDir)
  if (!is.null(manifest)) {
    if (!length(manifest$comparisons)) {
      return(list(mode = manifest$mode, has_clustering = FALSE, clusterKValues = integer(),
                  demographics = NULL, metadata = NULL, comparisons = character(), activeComparison = NULL))
    }
    result <- checkDataMode(comparisonDiskFolder(dataDir, manifest$active_comparison))
    result$comparisons <- vapply(manifest$comparisons, function(entry) entry$name, character(1))
    result$activeComparison <- manifest$active_comparison
    return(result)
  }

  # Check for summary mode indicators
  has_metadata <- file.exists(file.path(dataDir, "metadata.json"))
  has_concept_summaries <- file.exists(file.path(dataDir, "concept_summaries.parquet"))
  has_data_patients <- file.exists(file.path(dataDir, "data_patients.parquet"))

  if (has_metadata && has_concept_summaries) {
    # Read metadata
    metadata <- jsonlite::fromJSON(file.path(dataDir, "metadata.json"))

    # Find available clustering k values
    clustering_files <- list.files(dataDir, pattern = "clustering_k\\d+_summary\\.parquet")
    k_values <- as.integer(gsub("clustering_k(\\d+)_summary\\.parquet", "\\1", clustering_files))

    return(list(
      mode = "summary",
      has_clustering = length(k_values) > 0,
      clusterKValues = sort(k_values),
      demographics = metadata$demographics,
      metadata = metadata
    ))
  } else if (has_data_patients) {
    return(list(
      mode = "patient",
      has_clustering = TRUE,  # Can compute on-the-fly
      clusterKValues = 2:10,  # Any k is possible
      demographics = NULL,
      metadata = NULL
    ))
  } else {
    stop("Invalid data directory: neither summary nor patient data found")
  }
}
