# Bundled example: no database connection is needed.
# Before the first HTML/summary export, install the Python dependencies:
# install.packages("reticulate")
# library(CohortContrast)
# configurePython()
# installPythonDeps()

library(CohortContrast)

# Load and inspect the bundled patient-level study.
result <- loadCohortContrastStudy(
  "lc500", pathToResults = system.file("example", "st", package = "CohortContrast")
)
print(result)
print(head(result$data_features[c("CONCEPT_ID", "CONCEPT_NAME", "TARGET_SUBJECT_PREVALENCE")]))

# Both source IDs occur in lc500: radiotherapy and its treatment planning.
mapping <- data.frame(
  CONCEPT_ID = c(4008211, 4176729),
  NEW_CONCEPT_ID = c(-1001, -1001),
  NEW_CONCEPT_NAME = "Radiotherapy and planning"
)
mapped <- applyConceptMapping(result, mapping)
print(mapped)

# A fresh output folder makes repeated runs safe. Nothing opens a browser.
outputDir <- tempfile("cohortcontrast_quick_start_", tmpdir = tempdir())
dir.create(outputDir)
configurePython()
createViewerCompositePlot(
  mapped, outputPath = file.path(outputDir, "mapped.html"), timing = "first"
)

# path is the complete destination study folder, not its parent directory.
studyPath <- saveCohortContrastStudy(mapped, file.path(outputDir, "lc500_mapped"))

# An in-memory result requires an explicit outputPath. studyPath also accepts
# the saved folder above; both inputs use the same summary computation.
summaryExport <- precomputeSummary(
  studyPath = mapped,
  outputPath = file.path(outputDir, "lc500_mapped_summary"),
  clusterKValues = 2, conceptLimit = 15, minCellCount = 5
)
summary <- readSummary(summaryExport$outputPath)
print(summary)
print(head(summary$tables$concept_summaries[c("CONCEPT_ID", "CONCEPT_NAME", "patient_count")]))
print(outputDir)
