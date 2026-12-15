# Stop CohortContrast Viewer Dashboard

Stops a running CohortContrast Viewer dashboard instance.

## Usage

``` r
stopCohortContrastViewer()
```

## Value

Invisibly returns TRUE if the server was stopped.

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires a reticulate-compatible Python installation and Viewer dependencies.
if (interactive() &&
    requireNamespace("reticulate", quietly = TRUE) &&
    requireNamespace("processx", quietly = TRUE) &&
    (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
  configurePython(createVenv = FALSE)
  deps <- checkPythonDeps()
  if (all(deps$installed)) {
    summaryDir <- system.file("example", "st", "lc500s", package = "CohortContrast")
    runCohortContrastViewer(
      dataDir = summaryDir,
      openBrowser = FALSE,
      background = TRUE
    )
    stopCohortContrastViewer()
  }
}
} # }
```
