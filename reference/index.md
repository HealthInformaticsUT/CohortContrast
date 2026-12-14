# Package index

## Prepare a target and compare cohorts

- [`prepareTarget()`](https://healthinformaticsut.github.io/CohortContrast/reference/prepareTarget.md)
  : Prepare a Target for Repeated Comparisons
- [`addComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/addComparison.md)
  : Add an Independent Named Comparison
- [`setActiveComparison()`](https://healthinformaticsut.github.io/CohortContrast/reference/setActiveComparison.md)
  : Select the Active Comparison
- [`getDataFeatures()`](https://healthinformaticsut.github.io/CohortContrast/reference/getDataFeatures.md)
  : Read Feature Statistics from Named Comparisons
- [`CohortContrast()`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrast.md)
  : Run CohortContrast Analysis

## Define cohort tables

- [`cohortFromCohortTable()`](https://healthinformaticsut.github.io/CohortContrast/reference/cohortFromCohortTable.md)
  : Read cohort from database cohort table
- [`cohortFromJSON()`](https://healthinformaticsut.github.io/CohortContrast/reference/cohortFromJSON.md)
  : Read cohort from JSON
- [`cohortFromCSV()`](https://healthinformaticsut.github.io/CohortContrast/reference/cohortFromCSV.md)
  : Read cohort from CSV
- [`cohortFromDataTable()`](https://healthinformaticsut.github.io/CohortContrast/reference/cohortFromDataTable.md)
  : Read cohort from data.frame object
- [`createControlCohortInverse()`](https://healthinformaticsut.github.io/CohortContrast/reference/createControlCohortInverse.md)
  : Function for creating automatic matches based on inverse control
  logic
- [`createControlCohortMatching()`](https://healthinformaticsut.github.io/CohortContrast/reference/createControlCohortMatching.md)
  : Function for creating automatic matches based on age and sex
- [`matchCohortsByAge()`](https://healthinformaticsut.github.io/CohortContrast/reference/matchCohortsByAge.md)
  : Function for matching the control to target by age
- [`resolveCohortTableOverlaps()`](https://healthinformaticsut.github.io/CohortContrast/reference/resolveCohortTableOverlaps.md)
  : Resolve overlaps inside the cohort table

## Record concept decisions and choose timing

- [`applyConceptMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/applyConceptMapping.md)
  : Apply a Concept Mapping to an Existing Result
- [`automaticHierarchyCombineConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/automaticHierarchyCombineConcepts.md)
  : Function for automatically combining concepts by hierarchy mapping
- [`automaticCorrelationCombineConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/automaticCorrelationCombineConcepts.md)
  : Combine concepts using patient-level correlation
- [`generateMappingTable()`](https://healthinformaticsut.github.io/CohortContrast/reference/generateMappingTable.md)
  : Create a mapping table with predefined maximum abstraction level
- [`removeConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/removeConcepts.md)
  : Remove Concepts Globally with Recorded Reasons
- [`removeTemporalBias()`](https://healthinformaticsut.github.io/CohortContrast/reference/removeTemporalBias.md)
  : Remove Temporal Bias from CohortContrast Analysis
- [`setOccurrenceMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/setOccurrenceMode.md)
  : Select an Occurrence Analysis Across a Study
- [`setTimeOrigin()`](https://healthinformaticsut.github.io/CohortContrast/reference/setTimeOrigin.md)
  : Set a Fixed Study Time Origin

## Save studies and export aggregates or plots

- [`saveCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveCohortContrastStudy.md)
  : Save a CohortContrast Study
- [`loadCohortContrastStudy()`](https://healthinformaticsut.github.io/CohortContrast/reference/loadCohortContrastStudy.md)
  : Load a Saved CohortContrast Study
- [`precomputeSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/precomputeSummary.md)
  : Pre-compute Summary Data for a Study
- [`readSummary()`](https://healthinformaticsut.github.io/CohortContrast/reference/readSummary.md)
  : Read CohortContrast Aggregate Results
- [`checkDataMode()`](https://healthinformaticsut.github.io/CohortContrast/reference/checkDataMode.md)
  : Check if a Data Directory Contains Summary Mode Data
- [`createViewerCompositePlot()`](https://healthinformaticsut.github.io/CohortContrast/reference/createViewerCompositePlot.md)
  : Export a Composite Plot from Patient Data or Summaries

## Run the Viewer and configure Python

- [`runCohortContrastViewer()`](https://healthinformaticsut.github.io/CohortContrast/reference/runCohortContrastViewer.md)
  : Run CohortContrast Viewer Dashboard
- [`stopCohortContrastViewer()`](https://healthinformaticsut.github.io/CohortContrast/reference/stopCohortContrastViewer.md)
  : Stop CohortContrast Viewer Dashboard
- [`configurePython()`](https://healthinformaticsut.github.io/CohortContrast/reference/configurePython.md)
  : Configure Python Environment for CohortContrast Viewer
- [`getPythonInfo()`](https://healthinformaticsut.github.io/CohortContrast/reference/getPythonInfo.md)
  : Get Python Configuration Information
- [`checkPythonDeps()`](https://healthinformaticsut.github.io/CohortContrast/reference/checkPythonDeps.md)
  : Check Python Dependencies
- [`installPythonDeps()`](https://healthinformaticsut.github.io/CohortContrast/reference/installPythonDeps.md)
  : Install Python Dependencies
- [`installPythonDepsOffline()`](https://healthinformaticsut.github.io/CohortContrast/reference/installPythonDepsOffline.md)
  : Install Python Dependencies Offline

## Additional concept analyses

- [`nGramDiscovery()`](https://healthinformaticsut.github.io/CohortContrast/reference/nGramDiscovery.md)
  : Function for discovering ngrams from the extracted data from
  CohortContrast function
- [`nGramClusterSummarization()`](https://healthinformaticsut.github.io/CohortContrast/reference/nGramClusterSummarization.md)
  : Function for summarizing ngrams from nGramDiscovery output
- [`getTopSeparatingConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/getTopSeparatingConcepts.md)
  : Get Top Concepts That Best Separate Clusters

## Implementation helpers

Lower-level helpers used by the package. Start new analyses with the
public workflow functions above.

- [`CohortContrastViewer`](https://healthinformaticsut.github.io/CohortContrast/reference/CohortContrastViewer.md)
  : CohortContrast Viewer - Interactive Disease Cohort Visualization
- [`buildStudyMetadata()`](https://healthinformaticsut.github.io/CohortContrast/reference/buildStudyMetadata.md)
  : Build study metadata for CSV/JSON sidecar files
- [`calculateDataFeatures()`](https://healthinformaticsut.github.io/CohortContrast/reference/calculateDataFeatures.md)
  : This filters data based on prevalence difference ratio and return
  the nHighestPrevalenceDifference greates differences
- [`convertToAbsolutePath()`](https://healthinformaticsut.github.io/CohortContrast/reference/convertToAbsolutePath.md)
  : Convert a relative path to an absolute path
- [`createCohortContrastCdm()`](https://healthinformaticsut.github.io/CohortContrast/reference/createCohortContrastCdm.md)
  : Insert cohort tables to CDM instance, preparing them from
  CohortContrast analysis
- [`createDataFeatures()`](https://healthinformaticsut.github.io/CohortContrast/reference/createDataFeatures.md)
  : Function for extracting n features
- [`createPathToResults()`](https://healthinformaticsut.github.io/CohortContrast/reference/createPathToResults.md)
  : Function to ensure that the path to results exists, creating
  mandatory subdirectories if necessary
- [`filterTemporalBiasConcepts()`](https://healthinformaticsut.github.io/CohortContrast/reference/filterTemporalBiasConcepts.md)
  : Filter temporal bias concepts from CohortContrast data
- [`generateSourceTables()`](https://healthinformaticsut.github.io/CohortContrast/reference/generateSourceTables.md)
  : Generate source code analysis tables
- [`generateTables()`](https://healthinformaticsut.github.io/CohortContrast/reference/generateTables.md)
  : Generate analysis tables Create relations of cohorts (target and
  control) to the database
- [`handleFeatureSelection()`](https://healthinformaticsut.github.io/CohortContrast/reference/handleFeatureSelection.md)
  : Function for handling feature selection
- [`handleMapping()`](https://healthinformaticsut.github.io/CohortContrast/reference/handleMapping.md)
  : This function uses complementaryMappingTable to map concepts to
  custom names
- [`handleTests()`](https://healthinformaticsut.github.io/CohortContrast/reference/handleTests.md)
  : Function for handling tests
- [`performPrevalenceAnalysis()`](https://healthinformaticsut.github.io/CohortContrast/reference/performPrevalenceAnalysis.md)
  : This function performs CHI2Y tests (chi-squared test for two
  proportions with Yates continuity correction) on patient prevalence
  data (target vs control).
- [`performPrevalenceAnalysisLogistic()`](https://healthinformaticsut.github.io/CohortContrast/reference/performPrevalenceAnalysisLogistic.md)
  : This function learns separate logistic regression models on the
  patient prevalence data target vs control
- [`printCustomMessage()`](https://healthinformaticsut.github.io/CohortContrast/reference/printCustomMessage.md)
  : Function for logging prints
- [`queryMatchedControlPrevalences()`](https://healthinformaticsut.github.io/CohortContrast/reference/queryMatchedControlPrevalences.md)
  : Query concept prevalences for matched control cohort
- [`resolveConceptNameOverlap()`](https://healthinformaticsut.github.io/CohortContrast/reference/resolveConceptNameOverlap.md)
  : This function resolves concept name/label overlaps
- [`sanitize()`](https://healthinformaticsut.github.io/CohortContrast/reference/sanitize.md)
  : Sanitize filenames not in correct format
- [`sanitizeSingle()`](https://healthinformaticsut.github.io/CohortContrast/reference/sanitizeSingle.md)
  : Function to sanitize a single string
- [`saveObjectMetadata()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveObjectMetadata.md)
  : Save study metadata to CSV
- [`saveObjectMetadataJson()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveObjectMetadataJson.md)
  : Save study metadata to JSON
- [`saveResult()`](https://healthinformaticsut.github.io/CohortContrast/reference/saveResult.md)
  : Save workflow outputs as parquet files
