# Get Python Configuration Information

Returns information about the current Python configuration for the
CohortContrast Viewer.

## Usage

``` r
getPythonInfo()
```

## Value

A list with Python configuration details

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
