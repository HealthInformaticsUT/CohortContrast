# Configure Python Environment for CohortContrast Viewer

Sets up the Python environment for running the CohortContrast Viewer
dashboard. This function can create a new virtual environment or use an
existing Python installation.

## Usage

``` r
configurePython(
  pythonPath = NULL,
  virtualenvName = "r-cohortcontrast-viewer",
  createVenv = TRUE,
  force = FALSE
)
```

## Arguments

- pythonPath:

  Optional path to a specific Python executable. If NULL, reticulate
  will auto-detect Python.

- virtualenvName:

  Name for the virtual environment. Default is
  "r-cohortcontrast-viewer".

- createVenv:

  Logical. If TRUE, creates a new virtual environment. Default is TRUE.
  Set to FALSE on systems without python3-venv package.

- force:

  Logical. If TRUE, recreates the virtual environment even if it exists.
  Default is FALSE.

## Value

Invisibly returns TRUE if configuration was successful.

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires a reticulate-compatible Python installation.
if (interactive() && requireNamespace("reticulate", quietly = TRUE) &&
    (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
  configurePython(createVenv = FALSE)
  getPythonInfo()
}
} # }
```
