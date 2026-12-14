# Independent grouped reference retained to check the batched representation.
legacy_occurrence_projection <- function(patients, mode) {
  mode <- CohortContrast:::normalizeOccurrenceMode(mode)
  patients <- as.data.frame(data.table::copy(patients))
  if (mode == 'all') return(patients)
  ordinal <- CohortContrast:::occurrenceNumber(mode)
  if (!nrow(patients)) {patients$OCCURRENCE <- integer();return(patients)}
  rows <- CohortContrast:::occurrencePatientGroups(patients)
  selected <- patients[vapply(rows,function(index)index[[1L]],integer(1)),,drop=FALSE]
  present <- vapply(rows,function(index)any(patients$PREVALENCE[index]>0,na.rm=TRUE),logical(1))
  times <- lapply(rows,function(index)CohortContrast:::occurrenceTimes(patients$TIME_TO_EVENT[index]))
  eligible <- if(ordinal==1L)present else present & lengths(times)>=ordinal
  selected$PREVALENCE <- as.numeric(eligible)
  selected$TIME_TO_EVENT <- I(lapply(seq_along(rows),function(i){
    if(!eligible[[i]])return(numeric())
    if(length(times[[i]])>=ordinal)times[[i]][[ordinal]] else NA_real_
  }))
  selected$OCCURRENCE <- rep(ordinal,nrow(selected))
  selected <- selected[eligible,,drop=FALSE]
  rownames(selected)<-NULL
  selected
}

projection_fixture <- function() {
  data.frame(PERSON_ID=c('9007199254740992','9007199254740992','9007199254740992',
      '9007199254740993','9007199254740992','9007199254740992','absent'),
    COHORT_DEFINITION_ID=c('target','target','control','target','target','target','target'),
    CONCEPT_ID=10,CONCEPT_NAME=c('Condition','Condition','Condition','Condition','Procedure','Abstract','Absent'),
    HERITAGE=c('condition_occurrence','condition_occurrence','condition_occurrence',
      'condition_occurrence','procedure_occurrence','condition_occurrence','condition_occurrence'),
    ABSTRACTION_LEVEL=c(-1,-1,-1,-1,-1,1,-1),PREVALENCE=c(1,0,1,1,1,1,NA_real_),
    TIME_TO_EVENT=I(list(c(5,5,8),-3,c(100,200),NA_real_,c(20,30),c(-10,0),2)))
}

test_that('numeric projection keeps raw role, domain, level, large IDs and distinct times', {
  patients <- projection_fixture();before <- data.table::copy(patients)
  second <- CohortContrast:::occurrencePatients(patients,2)
  condition <- second[second$HERITAGE=='condition_occurrence' & second$ABSTRACTION_LEVEL == -1,,drop=FALSE]
  expect_identical(condition$PERSON_ID,c('9007199254740992','9007199254740992'))
  expect_identical(condition$TIME_TO_EVENT,I(list(200,5)))
  expect_equal(second$TIME_TO_EVENT[second$HERITAGE=='procedure_occurrence'],I(list(30)))
  expect_equal(second$TIME_TO_EVENT[second$ABSTRACTION_LEVEL==1],I(list(0)))
  first <- CohortContrast:::occurrencePatients(patients,1)
  unknown <- first[first$PERSON_ID=='9007199254740993',,drop=FALSE]
  expect_equal(unknown$PREVALENCE,1)
  expect_identical(unknown$TIME_TO_EVENT,I(list(NA_real_)))
  expect_false('absent' %in% first$PERSON_ID)
  expect_identical(patients,before)
})

test_that('plain numeric and logical timing uses bounded batch work instead of per-group sorting', {
  patients <- projection_fixture();patients$TIME_TO_EVENT[[4L]] <- NA
  expected <- legacy_occurrence_projection(patients,2)
  calls <- 0L;original <- CohortContrast:::occurrenceTimes
  testthat::local_mocked_bindings(occurrenceTimes=function(values){calls<<-calls+1L;original(values)},.package='CohortContrast')
  actual <- CohortContrast:::occurrencePatients(patients,2)
  expect_identical(actual,expected)
  expect_identical(calls,0L)
})

test_that('all eleven projections retain frames and attributes for duplicate, missing and factor keys', {
  modes <- c('all','first',as.character(2:10))
  for(seed in 1:5){
    set.seed(seed);patients <- projection_fixture()[sample(1:7,45,replace=TRUE),,drop=FALSE]
    patients$TIME_TO_EVENT <- I(lapply(seq_len(nrow(patients)),function(i)sample(c(-5,0,0,2,8,NA_real_,Inf),i%%7,replace=TRUE)))
    patients$PERSON_ID[[1L]] <- NA_character_;patients$ABSTRACTION_LEVEL[[2L]] <- NA_real_
    patients$HERITAGE <- factor(patients$HERITAGE,levels=c('unused','procedure_occurrence','condition_occurrence'))
    patients$metadata <- as.Date('2020-01-01')+seq_len(nrow(patients))
    for(mode in modes)expect_identical(CohortContrast:::occurrencePatients(patients,mode),legacy_occurrence_projection(patients,mode))
  }
})

test_that('plain logical NA and mixed logical timing retain unknown first presence', {
  patients <- projection_fixture();patients$TIME_TO_EVENT[[4L]] <- NA
  patients$TIME_TO_EVENT[[5L]] <- c(FALSE,TRUE,NA)
  for(mode in c('all','first',as.character(2:10)))
    expect_identical(CohortContrast:::occurrencePatients(patients,mode),legacy_occurrence_projection(patients,mode))
  logical <- patients;logical$PREVALENCE <- logical$PREVALENCE > 0
  expect_identical(CohortContrast:::occurrencePatients(logical,1),legacy_occurrence_projection(logical,1))
})

test_that('legacy timing classes including complex values retain conversion and warning behavior', {
  for(value in list(c(1+2i,7+0i),factor(c('a','b')),c('1','bad'),list(1,2),as.Date(c('2020-01-01','2020-01-02')))){
    patients <- projection_fixture();patients$TIME_TO_EVENT[[1L]] <- value
    for(mode in c('first','2','10')) {
      warnings <- character()
      actual <- withCallingHandlers(CohortContrast:::occurrencePatients(patients,mode),warning=function(w){warnings<<-c(warnings,conditionMessage(w));invokeRestart('muffleWarning')})
      referenceWarnings <- character()
      expected <- withCallingHandlers(legacy_occurrence_projection(patients,mode),warning=function(w){referenceWarnings<<-c(referenceWarnings,conditionMessage(w));invokeRestart('muffleWarning')})
      expect_identical(actual,expected);expect_identical(warnings,referenceWarnings)
    }
  }
})

test_that('empty projections and validation errors remain compatible', {
  empty <- projection_fixture()[FALSE,,drop=FALSE];empty$TIME_TO_EVENT<-NULL
  for(mode in c('all','first','2'))expect_identical(CohortContrast:::occurrencePatients(empty,mode),legacy_occurrence_projection(empty,mode))
  invalid <- projection_fixture();invalid$TIME_TO_EVENT<-NULL
  expect_error(CohortContrast:::occurrencePatients(invalid,2),'patient concept records with timing lists')
})

test_that('complete study projections and mappings keep statistics, selection, audit and configuration', {
  fixture <- comparison_fixture()
  study <- addComparison(addComparison(fixture$target,'self',comparatorData=fixture$self),
    'matched',comparatorData=fixture$matched,targetIds=paste0('t',1:15))
  study <- setOccurrenceMode(study,2);before <- data.table::copy(study)
  normalizeTime <- function(data){for(name in names(data$comparisons))data$comparisons[[name]]$updatedAt <- '<volatile>';data}
  for(mode in c('all','first',2,10)){
    expected <- testthat::with_mocked_bindings(setOccurrenceMode(study,mode),occurrencePatients=legacy_occurrence_projection,.package='CohortContrast')
    expect_identical(normalizeTime(setOccurrenceMode(study,mode)),normalizeTime(expected))
  }
  mapping <- data.frame(CONCEPT_ID=101,NEW_CONCEPT_ID=900,NEW_CONCEPT_NAME='Mapped condition')
  expected <- testthat::with_mocked_bindings(applyConceptMapping(study,mapping),occurrencePatients=legacy_occurrence_projection,.package='CohortContrast')
  expect_identical(normalizeTime(applyConceptMapping(study,mapping)),normalizeTime(expected))
  expect_identical(study,before)
})
