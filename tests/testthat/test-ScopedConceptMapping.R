scoped_mapping_fixture <- function() {
  fixture <- comparison_fixture()
  records <- function(ids, concept, heritage, name, times) data.frame(
    PERSON_ID = ids, COHORT_DEFINITION_ID = "target", CONCEPT_ID = concept,
    CONCEPT_NAME = name, HERITAGE = heritage, ABSTRACTION_LEVEL = -1,
    PREVALENCE = length(times), TIME_TO_EVENT = I(rep(list(times), length(ids))))
  patients <- rbind(
    records(paste0("t",1:8),101,"visit_occurrence","Occurrence child",c(-2,3)),
    records(paste0("t",5:12),101,"visit_detail","Detail child",c(50,90)),
    records(paste0("t",4:10),102,"visit_occurrence","Occurrence sibling",c(7,11)),
    records(paste0("t",8:15),102,"visit_detail","Detail sibling",c(100,110)),
    records("t1",900,"visit_detail","Detail parent",700))
  target <- fixture$target
  target$target$data_patients <- target$data_patients <- patients
  target$data_features <- CohortContrast:::targetComparisonFeatures(target$target)
  controls <- patients[patients$PERSON_ID %in% paste0("t",c(1:4,8:10)),,drop=FALSE]
  controls$PERSON_ID <- sub("^t","c",controls$PERSON_ID)
  control <- fixture$self
  control$data_patients <- controls
  study <- addComparison(target,"self",comparatorData=control)
  control$data_patients <- controls[controls$PERSON_ID != "c1",,drop=FALSE]
  addComparison(study,"matched",comparatorData=control)
}

scoped_map <- function(from,to,name,heritage,level=-1) data.frame(
  CONCEPT_ID=from,NEW_CONCEPT_ID=to,NEW_CONCEPT_NAME=name,
  ABSTRACTION_LEVEL=rep(level,length.out=length(from)),HERITAGE=heritage,
  TYPE=rep("hierarchy",length(from)))

test_that("one-domain mapping preserves another domain with the same child and parent IDs", {
  study <- scoped_mapping_fixture()
  snapshot <- data.table::copy(study)
  mapped <- applyConceptMapping(study,scoped_map(101,900,"Occurrence parent","visit_occurrence"))
  expect_identical(study,snapshot)
  for (name in c("self","matched")) {
    features <- getDataFeatures(mapped,name)
    occurrence <- subset(features,CONCEPT_ID==900 & HERITAGE=="visit_occurrence")
    detail <- subset(features,CONCEPT_ID==900 & HERITAGE=="visit_detail")
    expect_equal(nrow(occurrence),1L)
    expect_equal(occurrence$TARGET_SUBJECT_COUNT,8L)
    expect_equal(occurrence$CONCEPT_NAME,"Occurrence parent")
    expect_equal(detail$TARGET_SUBJECT_COUNT,1L)
    expect_equal(detail$CONCEPT_NAME,"Detail parent")
    expect_equal(subset(features,CONCEPT_ID==101 & HERITAGE=="visit_detail")$TARGET_SUBJECT_COUNT,8L)
  }
  row <- subset(mapped$target$data_patients,PERSON_ID=="t5" & CONCEPT_ID==900 & HERITAGE=="visit_occurrence")
  expect_equal(row$TIME_TO_EVENT[[1L]],c(-2,3))
  expect_equal(mapped$complementaryMappingTable$HERITAGE,"visit_occurrence")
  expect_no_error(applyConceptMapping(study,scoped_map(101,901,"Detail parent","visit_occurrence")))
})

test_that("domain-local merges use unique patients and preserve independent event arrays", {
  study <- scoped_mapping_fixture()
  mapping <- scoped_map(rep(c(101,102),2),rep(c(901,902),each=2),
    rep(c("Occurrence parent","Detail parent combined"),each=2),
    rep(c("visit_occurrence","visit_detail"),each=2))
  mapped <- applyConceptMapping(study,mapping)
  features <- getDataFeatures(mapped,"self")
  expect_equal(subset(features,CONCEPT_ID==901)$TARGET_SUBJECT_COUNT,10L)
  expect_equal(subset(features,CONCEPT_ID==902)$TARGET_SUBJECT_COUNT,11L)
  expect_equal(subset(features,CONCEPT_ID==901)$HERITAGE,"visit_occurrence")
  expect_equal(subset(features,CONCEPT_ID==902)$HERITAGE,"visit_detail")
  rows <- subset(mapped$target$data_patients,PERSON_ID=="t8")
  expect_equal(rows$TIME_TO_EVENT[[which(rows$CONCEPT_ID==901)]],c(-2,3,7,11))
  expect_equal(rows$TIME_TO_EVENT[[which(rows$CONCEPT_ID==902)]],c(50,90,100,110))
  again <- applyConceptMapping(mapped,scoped_map(c(901,902),c(911,912),
    c("Occurrence final","Detail final"),c("visit_occurrence","visit_detail")))
  old <- subset(again$complementaryMappingTable,CONCEPT_ID %in% c(101,102))
  expect_equal(old$NEW_CONCEPT_ID[old$HERITAGE=="visit_occurrence"],rep(911,2))
  expect_equal(old$NEW_CONCEPT_ID[old$HERITAGE=="visit_detail"],rep(912,2))
  expect_setequal(unique(old$HERITAGE),c("visit_occurrence","visit_detail"))
})

test_that("the same destination ID retains separate names and statistics in both domains", {
  study <- scoped_mapping_fixture()
  mapping <- scoped_map(rep(c(101,102),2),900,
    rep(c("Occurrence parent","Detail parent"),each=2),
    rep(c("visit_occurrence","visit_detail"),each=2))
  mapped <- applyConceptMapping(study,mapping)
  features <- subset(getDataFeatures(mapped),CONCEPT_ID==900)
  expect_equal(nrow(features),2L)
  expect_equal(subset(features,HERITAGE=="visit_occurrence")$TARGET_SUBJECT_COUNT,10L)
  expect_equal(subset(features,HERITAGE=="visit_detail")$TARGET_SUBJECT_COUNT,12L)
  expect_setequal(features$CONCEPT_NAME,c("Occurrence parent","Detail parent"))
  expect_equal(nrow(mapped$complementaryMappingTable),4L)
  records <- study$target$data_patients
  records$HERITAGE <- factor(records$HERITAGE)
  result <- CohortContrast:::remapConceptPatients(records,mapping)
  expect_setequal(result$mapping$HERITAGE,c("visit_occurrence","visit_detail"))
  expect_equal(nrow(subset(result$patients,PERSON_ID=="t8" & CONCEPT_ID==900)),2L)
})

test_that("mapping conflicts and cycles are checked within their heritage scope", {
  study <- scoped_mapping_fixture()
  expect_error(applyConceptMapping(study,scoped_map(c(101,101),c(901,902),
    c("A","B"),"visit_occurrence")),"conflicting")
  expect_error(applyConceptMapping(study,scoped_map(c(101,102),c(102,101),
    c("Occurrence sibling","Occurrence child"),"visit_occurrence")),"cycle")
  crossing <- scoped_map(c(101,102),c(102,101),
    c("Occurrence sibling","Detail child"),c("visit_occurrence","visit_detail"))
  expect_no_error(mapped <- applyConceptMapping(study,crossing))
  expect_equal(subset(getDataFeatures(mapped),CONCEPT_ID==102 & HERITAGE=="visit_occurrence")$TARGET_SUBJECT_COUNT,10)
  expect_equal(subset(getDataFeatures(mapped),CONCEPT_ID==101 & HERITAGE=="visit_detail")$TARGET_SUBJECT_COUNT,11)
  invalid <- scoped_map(101,901,"A","")
  expect_error(applyConceptMapping(study,invalid),"HERITAGE")
  empty <- scoped_map(numeric(),numeric(),character(),character())
  expect_identical(applyConceptMapping(study,empty),study)
})

test_that("disjoint legacy and scoped histories retain every compatible chain", {
  fixture <- comparison_fixture()
  study <- addComparison(fixture$target,"self",comparatorData=fixture$self)
  legacy <- data.frame(CONCEPT_ID=101,NEW_CONCEPT_ID=900,NEW_CONCEPT_NAME="Legacy parent")
  mapped <- applyConceptMapping(study,legacy)
  mapped <- applyConceptMapping(mapped,scoped_map(102,901,"Scoped parent","procedure_occurrence"))
  mapped <- applyConceptMapping(mapped,scoped_map(901,902,"Scoped final","procedure_occurrence"))
  mapped <- applyConceptMapping(mapped,data.frame(CONCEPT_ID=900,NEW_CONCEPT_ID=903,
    NEW_CONCEPT_NAME="Legacy final"))
  history <- mapped$complementaryMappingTable
  expect_true(is.na(history$HERITAGE[history$CONCEPT_ID==101]))
  expect_equal(history$NEW_CONCEPT_ID[history$CONCEPT_ID==101],903)
  expect_equal(history$NEW_CONCEPT_ID[history$CONCEPT_ID==102],902)
  expect_equal(history$HERITAGE[history$CONCEPT_ID==102],"procedure_occurrence")
  expect_equal(history$NEW_CONCEPT_ID[history$CONCEPT_ID==901],902)
  replay <- history[history$CONCEPT_ID %in% unique(study$target$data_patients$CONCEPT_ID),,drop=FALSE]
  records <- CohortContrast:::remapConceptPatients(study$target$data_patients,replay)$patients
  expect_setequal(records$CONCEPT_ID,mapped$target$data_patients$CONCEPT_ID)
  expect_setequal(records$HERITAGE,mapped$target$data_patients$HERITAGE)
  snapshot <- data.table::copy(mapped)
  expect_error(applyConceptMapping(mapped,scoped_map(903,904,"Ambiguous","condition_occurrence")),
    "history.*scoped|pre-mapping")
  expect_identical(mapped,snapshot)
})

test_that("unscoped updates cannot move scoped provenance into another domain", {
  patients <- data.frame(COHORT_DEFINITION_ID="target",PERSON_ID=c("p1","p2"),
    CONCEPT_ID=c(1,9),CONCEPT_NAME=c("Child","Existing destination"),
    HERITAGE=c("visit_occurrence","visit_detail"),ABSTRACTION_LEVEL=-1,PREVALENCE=1,
    TIME_TO_EVENT=I(list(1,9)))
  first <- CohortContrast:::remapConceptPatients(patients,scoped_map(1,5,"Scoped parent","visit_occurrence"))
  expect_error(CohortContrast:::remapConceptPatients(first$patients,
    data.frame(CONCEPT_ID=5,NEW_CONCEPT_ID=9,NEW_CONCEPT_NAME="Existing destination"),first$history),
    "history.*scoped|pre-mapping")
  same <- CohortContrast:::remapConceptPatients(first$patients,
    data.frame(CONCEPT_ID=5,NEW_CONCEPT_ID=6,NEW_CONCEPT_NAME="Same domain"),first$history)
  expect_equal(same$history$NEW_CONCEPT_ID[same$history$CONCEPT_ID==1],6)
  expect_equal(same$history$HERITAGE[same$history$CONCEPT_ID==1],"visit_occurrence")
})
