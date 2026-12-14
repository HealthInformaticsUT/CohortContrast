# Check Python Dependencies

Checks if all required Python packages are installed at compatible
versions.

## Usage

``` r
checkPythonDeps()
```

## Value

A data frame with package names and their installation status.
`installed` is FALSE when Plotly or Kaleido is below its required
minimum.

## Examples

``` r
# \donttest{
if (requireNamespace("reticulate", quietly = TRUE) &&
    (nzchar(Sys.which("python3")) || nzchar(Sys.which("python")))) {
  configurePython(createVenv = FALSE)
  checkPythonDeps()
}
# }
```
