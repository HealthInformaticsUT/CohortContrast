test_that("the viewer launcher pins the exact R executable, namespace and libraries", {
  skip_if_not_installed("reticulate")
  folder <- tempfile("cc-viewer-backend-launch-")
  dir.create(folder)
  file.create(file.path(folder, "app.py"))
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  state <- CohortContrast:::.ccv_env
  old <- state$python_configured
  state$python_configured <- TRUE
  on.exit(state$python_configured <- old, add = TRUE)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(.getPythonDir = function() folder)
  local_mocked_bindings(py_config = function() list(python = "unused-python"), .package = "reticulate")
  local_mocked_bindings(system2 = function(...) {
    seen$env <- Sys.getenv(c("CONTRAST_VIEWER_RSCRIPT", "CONTRAST_VIEWER_R_PACKAGE_DIR", "CONTRAST_VIEWER_R_LIBRARIES"))
    0L
  }, .package = "base")
  previous <- Sys.getenv("CONTRAST_VIEWER_R_PACKAGE_DIR", unset = NA_character_)
  runCohortContrastViewer(dataDir = folder, background = FALSE, openBrowser = FALSE)
  expect_identical(seen$env[["CONTRAST_VIEWER_RSCRIPT"]], normalizePath(file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")))
  expect_identical(seen$env[["CONTRAST_VIEWER_R_PACKAGE_DIR"]], normalizePath(getNamespaceInfo(asNamespace("CohortContrast"), "path")))
  expect_identical(jsonlite::fromJSON(seen$env[["CONTRAST_VIEWER_R_LIBRARIES"]]), .libPaths())
  expect_identical(Sys.getenv("CONTRAST_VIEWER_R_PACKAGE_DIR", unset = NA_character_), previous)
})

test_that("the launcher chooses Rscript.exe for a Windows R session", {
  skip_if_not_installed("reticulate")
  folder <- tempfile("cc-viewer-windows-bin-")
  dir.create(folder)
  file.create(file.path(folder, "app.py"), file.path(folder, "Rscript.exe"))
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  state <- CohortContrast:::.ccv_env
  old <- state$python_configured
  state$python_configured <- TRUE
  on.exit(state$python_configured <- old, add = TRUE)
  seen <- new.env(parent = emptyenv())
  originalHome <- R.home
  local_mocked_bindings(.getPythonDir = function() folder)
  local_mocked_bindings(py_config = function() list(python = "unused-python"), .package = "reticulate")
  local_mocked_bindings(
    .Platform = utils::modifyList(.Platform, list(OS.type = "windows")),
    R.home = function(component = "home", ...) if (component == "bin") folder else originalHome(component, ...),
    system2 = function(...) { seen$path <- Sys.getenv("CONTRAST_VIEWER_RSCRIPT"); 0L },
    .package = "base")
  runCohortContrastViewer(dataDir = folder, background = FALSE, openBrowser = FALSE)
  expect_identical(seen$path, normalizePath(file.path(folder, "Rscript.exe")))
})
