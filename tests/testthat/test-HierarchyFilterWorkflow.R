hierarchy_filter_fixture <- function() {
  ids <- paste0("p", seq_len(40L))
  records <- function(people, concept, heritage, time, level = -1) {
    data.frame(PERSON_ID = people, COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
      CONCEPT_NAME = paste("Concept", concept), HERITAGE = heritage, ABSTRACTION_LEVEL = level,
      PREVALENCE = length(time), TIME_TO_EVENT = I(rep(list(time), length(people))))
  }
  visit <- "visit_occurrence"
  detail <- "visit_detail"
  target <- rbind(records(ids[1:15],100,visit,0), records(ids[6:20],101,visit,5),
    records(ids[21:30],102,visit,10), records(ids[1:15],100,detail,0),
    records(ids[6:15],101,detail,5), records(ids[16:20],102,detail,10),
    records(ids[1:30],100,detail,c(20,25),level=1),
    records(ids[1:30],200,visit,c(30,35)), records(ids[1:20],200,visit,c(40,45),level=1))
  control <- rbind(records("p1",100,visit,0), records("p2",101,visit,5),
    records("p3",102,visit,10), records("p4",103,visit,15),
    records(ids[1:15],100,detail,0), records(ids[6:15],101,detail,5),
    records(ids[16:20],102,detail,10), records(ids[1:3],100,detail,c(20,25),level=1),
    records(ids[1:3],200,visit,c(30,35)), records(ids[1:20],200,visit,c(40,45),level=1))
  initial <- data.frame(SUBJECT_ID=ids, COHORT_DEFINITION_ID="target",
    COHORT_START_DATE=as.Date("2020-01-01"), COHORT_END_DATE=as.Date("2021-01-01"))
  people <- data.frame(PERSON_ID=ids, YEAR_OF_BIRTH=1940:1979,
    GENDER_CONCEPT_ID=rep(c(8507,8532),20L))
  vocab <- list(concept=data.frame(concept_id=c(100,101,102,103,200),
    concept_name=paste("Concept",c(100,101,102,103,200)), invalid_reason=NA_character_),
    concept_ancestor=data.frame(ancestor_concept_id=c(100,101,102,103,200,100,100,100),
      descendant_concept_id=c(100,101,102,103,200,101,102,103),
      min_levels_of_separation=c(rep(0,5),rep(1,3)),
      max_levels_of_separation=c(rep(0,5),rep(1,3))))
  raw <- list(data_patients=target, data_initial=initial, data_person=people,
    data_features=CohortContrast:::comparisonConceptKeys(target), conceptsData=vocab,
    config=list(complName="HierarchyFilter", patientLevelData=TRUE, topK=FALSE,
      prevalenceCutOff=0, runChi2YTests=TRUE, runLogitTests=TRUE),
    complementaryMappingTable=CohortContrast:::emptyComplementaryMappingTable())
  study <- CohortContrast:::initializeTargetStudy(raw)
  primary <- list(data_patients=control, data_initial=initial, data_person=people)
  subset <- primary
  subset$data_patients <- subset$data_patients[!subset$data_patients$CONCEPT_ID %in% c(102,103),,drop=FALSE]
  study <- addComparison(study,"primary",comparatorData=primary)
  study <- addComparison(study,"subset",comparatorData=subset,targetIds=ids[1:5])
  incoming <- primary
  incoming$data_patients <- rbind(records("p1",100,visit,0), records("p1",101,visit,8),
    records("p2",102,visit,14), records("p3",103,visit,19),
    records("p1",100,detail,30), records("p1",101,detail,40),
    records(ids[1:3],100,detail,c(20,25),level=1),
    records(ids[1:3],200,visit,c(30,35)), records(ids[1:20],200,visit,c(40,45),level=1))
  list(study=setOccurrenceMode(study,2L), incoming=incoming)
}

hierarchy_filter_keys <- function(frame) {
  paste(frame$CONCEPT_ID,frame$ABSTRACTION_LEVEL,frame$HERITAGE,sep="/")
}

test_that("hierarchy mapping then full-key filtering preserves independent visit domains", {
  fixture <- hierarchy_filter_fixture()
  original <- data.table::copy(fixture$study)
  mapped <- automaticHierarchyCombineConcepts(fixture$study, abstractionLevel=-1,
    minDepthAllowed=0, allowOnlyMinors=TRUE)
  expect_identical(fixture$study,original)
  expect_identical(names(mapped$comparisons),c("primary","subset"))
  expect_identical(mapped$activeComparison,"subset")
  expect_identical(mapped$comparisons$subset$targetIds,paste0("p",1:5))
  expect_true(all(getDataFeatures(mapped,c("primary","subset"))$OCCURRENCE==2L))
  expect_false(any(mapped$target$data_patients$CONCEPT_ID %in% c(101,102,103)))
  for (branch in mapped$comparisons) {
    expect_false(any(branch$control$data_patients$CONCEPT_ID %in% c(101,102,103)))
  }
  history <- mapped$complementaryMappingTable
  expect_true("HERITAGE" %in% names(history))
  expect_setequal(unique(history$HERITAGE),c("visit_occurrence","visit_detail"))
  expect_true(any(history$CONCEPT_ID==103 & history$HERITAGE=="visit_occurrence"))
  features <- getDataFeatures(mapped,"primary")
  keys <- hierarchy_filter_keys(features)
  visit <- features[keys=="100/-1/visit_occurrence",,drop=FALSE]
  detail <- features[keys=="100/-1/visit_detail",,drop=FALSE]
  expect_equal(visit$TARGET_SUBJECT_COUNT,10L)
  expect_equal(visit$CONTROL_SUBJECT_COUNT,0L)
  expect_true(visit$CHI2Y)
  expect_equal(detail$TARGET_SUBJECT_COUNT,10L)
  expect_equal(detail$CONTROL_SUBJECT_COUNT,10L)
  expect_false(detail$CHI2Y)
  expect_equal(visit$TARGET_SUBJECT_PREVALENCE,10/40)
  raw <- subset(mapped$target$data_patients,PERSON_ID=="p6" & CONCEPT_ID==100 &
    ABSTRACTION_LEVEL==-1 & HERITAGE=="visit_occurrence")
  expect_equal(sort(unlist(raw$TIME_TO_EVENT)),c(0,5))

  decisions <- features[!is.na(features$CHI2Y) & !features$CHI2Y,
    c("CONCEPT_ID","ABSTRACTION_LEVEL","HERITAGE"),drop=FALSE]
  expect_setequal(hierarchy_filter_keys(decisions),
    c("100/-1/visit_detail","200/1/visit_occurrence"))
  reason <- "CHI2Y is FALSE in the primary second-occurrence comparison"
  decisions$reason <- reason
  groups <- dplyr::group_split(dplyr::group_by(decisions,.data$HERITAGE,.data$ABSTRACTION_LEVEL,.data$reason))
  filtered <- mapped
  for (group in groups) {
    filtered <- removeConcepts(filtered, conceptIds=group$CONCEPT_ID, reason=group$reason[[1L]],
      sourceComparison="primary", abstractionLevel=group$ABSTRACTION_LEVEL[[1L]],
      heritage=group$HERITAGE[[1L]])
  }
  surviving <- c("100/-1/visit_occurrence","100/1/visit_detail","200/-1/visit_occurrence")
  expect_setequal(hierarchy_filter_keys(getDataFeatures(filtered,"primary")),surviving)
  expect_setequal(hierarchy_filter_keys(filtered$target$data_patients),surviving)
  for (name in names(mapped$comparisons)) {
    expect_identical(filtered$comparisons[[name]]$testedConcepts,mapped$comparisons[[name]]$testedConcepts)
    expect_equal(filtered$comparisons[[name]]$control$data_initial,
      mapped$comparisons[[name]]$control$data_initial)
  }
  log <- filtered$concept_log
  expect_setequal(hierarchy_filter_keys(log),hierarchy_filter_keys(decisions))
  expect_true(all(log$sourceComparison=="primary"))
  expect_true(all(log$OCCURRENCE==2L))
  expect_true(all(log$reason==reason))
  expect_true(all(is.finite(log$sourceRevision)))
  for (mode in list(NA,1L,2L)) {
    restored <- setOccurrenceMode(filtered,mode)
    expect_setequal(hierarchy_filter_keys(getDataFeatures(restored,"primary")),surviving)
  }

  # A later scoped rename must rewrite only its own history chain. Rewriting
  # Visit Detail history too would bypass the recorded exclusion on new data.
  chained <- applyConceptMapping(filtered,data.frame(CONCEPT_ID=100,
    NEW_CONCEPT_ID=300, NEW_CONCEPT_NAME="Retained visit events", ABSTRACTION_LEVEL=-1,
    HERITAGE="visit_occurrence"))
  history <- chained$complementaryMappingTable
  expect_true(all(history$NEW_CONCEPT_ID[history$CONCEPT_ID %in% c(101,102,103) &
    history$HERITAGE=="visit_occurrence"]==300))
  expect_true(all(history$NEW_CONCEPT_ID[history$CONCEPT_ID %in% c(101,102) &
    history$HERITAGE=="visit_detail"]==100))
  expect_identical(chained$concept_log,filtered$concept_log)
  surviving <- c("300/-1/visit_occurrence","100/1/visit_detail","200/-1/visit_occurrence")
  path <- tempfile("cc-hierarchy-filter-workflow-")
  on.exit(unlink(path,recursive=TRUE),add=TRUE)
  saveCohortContrastStudy(chained,path)
  loaded <- loadCohortContrastStudy(basename(path),dirname(path))
  expect_equal(loaded$complementaryMappingTable,chained$complementaryMappingTable)
  expect_setequal(hierarchy_filter_keys(loaded$concept_log),hierarchy_filter_keys(decisions))
  expect_true(all(loaded$concept_log$OCCURRENCE==2L))
  expect_setequal(hierarchy_filter_keys(getDataFeatures(loaded,"primary")),surviving)
  added <- addComparison(loaded,"later",comparatorData=fixture$incoming)
  expect_true(all(getDataFeatures(added,c("primary","subset","later"))$OCCURRENCE==2L))
  expect_setequal(hierarchy_filter_keys(getDataFeatures(added,"later")),surviving)
  expect_false(any(added$comparisons$later$control$data_patients$CONCEPT_ID %in% c(101,102,103)))
  selected <- subset(added$data_patients,COHORT_DEFINITION_ID=="control" & PERSON_ID=="p1" &
    CONCEPT_ID==300 & ABSTRACTION_LEVEL==-1 & HERITAGE=="visit_occurrence")
  expect_equal(selected$TIME_TO_EVENT[[1L]],8)
  rawControl <- subset(added$comparisons$later$control$data_patients,PERSON_ID=="p1" &
    CONCEPT_ID==300 & ABSTRACTION_LEVEL==-1 & HERITAGE=="visit_occurrence")
  expect_equal(sort(unlist(rawControl$TIME_TO_EVENT)),c(0,8))
  expect_false("100/-1/visit_detail" %in% hierarchy_filter_keys(added$comparisons$later$control$data_patients))
  all <- setOccurrenceMode(added,NA)
  expect_equal(subset(getDataFeatures(all,"primary"),CONCEPT_ID==300 &
    ABSTRACTION_LEVEL==-1 & HERITAGE=="visit_occurrence")$TARGET_SUBJECT_COUNT,30L)
  expect_setequal(hierarchy_filter_keys(getDataFeatures(all,"later")),surviving)
})
