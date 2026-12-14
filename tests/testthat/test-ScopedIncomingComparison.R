test_that("later comparator extraction applies scoped history without changing other visit domains", {
  fixture <- comparison_fixture()
  visitRows <- function(frame, domain) {
    frame <- frame[frame$CONCEPT_ID == 101, , drop = FALSE]
    frame$HERITAGE <- domain
    frame
  }
  target <- fixture$target
  target$target$data_patients <- rbind(
    visitRows(target$target$data_patients, "visit_occurrence"),
    visitRows(target$target$data_patients, "visit_detail"))
  control <- fixture$self
  control$data_patients <- rbind(
    visitRows(control$data_patients, "visit_occurrence"),
    visitRows(control$data_patients, "visit_detail"))
  study <- addComparison(target, "self", comparatorData = control)
  mapped <- applyConceptMapping(study, data.frame(
    CONCEPT_ID = 101, NEW_CONCEPT_ID = 201, NEW_CONCEPT_NAME = "Mapped visit",
    ABSTRACTION_LEVEL = -1, HERITAGE = "visit_occurrence"))
  later <- addComparison(mapped, "later", comparatorData = control)
  rows <- later$comparisons$later$control$data_patients
  expect_identical(unique(rows$CONCEPT_ID[rows$HERITAGE == "visit_occurrence"]), 201)
  expect_identical(unique(rows$CONCEPT_ID[rows$HERITAGE == "visit_detail"]), 101)
  expect_identical(unique(rows$CONCEPT_NAME[rows$HERITAGE == "visit_occurrence"]), "Mapped visit")
  expect_identical(unique(rows$CONCEPT_NAME[rows$HERITAGE == "visit_detail"]), "Concept 101")
  expect_equal(later$comparisons$self$data_features, mapped$comparisons$self$data_features)
  excluded <- removeConcepts(mapped, 201, "Excluded occurrence parent", heritage = "visit_occurrence", abstractionLevel = -1)
  newest <- addComparison(excluded, "newest", comparatorData = control)
  expect_false(201 %in% newest$comparisons$newest$control$data_patients$CONCEPT_ID)
  expect_identical(unique(newest$comparisons$newest$control$data_patients$HERITAGE), "visit_detail")
})
