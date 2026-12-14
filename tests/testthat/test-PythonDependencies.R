test_that("PNG setup rejects incompatible Plotly and missing Kaleido", {
  skip_if_not_installed("reticulate")
  local_mocked_bindings(
    py_module_available = function(module) !module %in% c("kaleido"),
    py_eval = function(code, convert = TRUE) "5.24.1",
    .package = "reticulate"
  )
  expect_message(status <- checkPythonDeps(), "Missing or incompatible packages:.*plotly.*kaleido")
  expect_false(status$installed[status$package == "plotly"])
  expect_false(status$installed[status$package == "kaleido"])
})

test_that("PNG setup accepts supported versions without configuring a browser", {
  skip_if_not_installed("reticulate")
  local_mocked_bindings(
    py_module_available = function(module) TRUE,
    py_eval = function(code, convert = TRUE) {
      if (grepl("'plotly'", code, fixed = TRUE)) "6.1.1" else "1.0.0"
    },
    py_run_string = function(...) stop("Dependency checks must not launch or install a browser"),
    .package = "reticulate"
  )
  expect_message(status <- checkPythonDeps(), "All required Python packages are installed")
  expect_true(all(status$installed))
  expect_named(status, c("package", "installed"))
})
