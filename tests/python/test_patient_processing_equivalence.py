"""Clinical equivalence to the original grouped/row-filter implementation."""
import copy
from collections import Counter
import os
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
sys.path.insert(0, os.environ.get('COHORTCONTRAST_PYTHON', str(Path(__file__).resolve().parents[2] / 'inst/python')))
from data import occurrences, processing
from utils.helpers import normalize_concept_id


def reference_project(patients, mode):
    """Frozen slow grouped reference, independent of the unique-record path."""
    number = occurrences.occurrence_number(mode)
    result = patients.copy(deep=True)
    if 'TIME_TO_EVENT' in result:
        result['TIME_TO_EVENT'] = result.TIME_TO_EVENT.map(lambda value: occurrences.event_times(value) or [np.nan])
    if number is not None and 'OCCURRENCE' in result and not result.empty and result.OCCURRENCE.eq(number).fillna(False).all():
        result['OCCURRENCE'] = pd.array([number] * len(result), dtype='Int64')
        return result
    if number is None or result.empty:
        result['OCCURRENCE'] = pd.array([number] * len(result), dtype='Int64')
        return result
    keys = [c for c in ('COHORT_DEFINITION_ID','PERSON_ID','CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE') if c in result]
    records = []
    for _, group in result.groupby(keys, dropna=False, sort=False):
        row = group.iloc[0].copy()
        values = sorted(set(time for recorded in group.TIME_TO_EVENT for time in occurrences.event_times(recorded)))
        if number > 1 and len(values) < number:
            continue
        present = pd.to_numeric(group.PREVALENCE,errors='coerce').gt(0).any() if 'PREVALENCE' in group else bool(values)
        row['TIME_TO_EVENT'] = [values[number-1]] if len(values)>=number else [np.nan]
        row['PREVALENCE'] = int(present); row['OCCURRENCE'] = number
        records.append(row)
    result = pd.DataFrame(records, columns=result.columns).reset_index(drop=True)
    if 'OCCURRENCE' not in result: result['OCCURRENCE'] = number
    result['OCCURRENCE'] = pd.array(result.OCCURRENCE,dtype='Int64')
    return result


def matching(patients, concept, original=False):
    selected = patients
    for column in ('CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE'):
        if column not in selected or column not in concept: continue
        value = concept.get('ORIGINAL_CONCEPT_ID',concept[column]) if original and column=='CONCEPT_ID' else concept[column]
        selected = selected.loc[selected[column].isna() if pd.isna(value) else selected[column].map(normalize_concept_id).eq(normalize_concept_id(value))]
    return selected


def reference_metrics(patients, initial, concepts):
    keys=[c for c in ('CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE') if c in patients and c in concepts]
    totals={role:initial.loc[initial.COHORT_DEFINITION_ID.astype(str).eq(role),'SUBJECT_ID'].astype(str).nunique() for role in ('target','control')}
    projections={None:patients}; rows=[]
    for concept in concepts.to_dict('records'):
        number=occurrences.row_occurrence(concept)
        if number not in projections:projections[number]=reference_project(patients,number)
        selected=matching(projections[number],concept,True)
        if 'PREVALENCE' in selected:selected=selected.loc[pd.to_numeric(selected.PREVALENCE,errors='coerce').gt(0)]
        counts={role:selected.loc[selected.COHORT_DEFINITION_ID.astype(str).eq(role),'PERSON_ID'].astype(str).nunique() for role in totals}
        prevalence={role:counts[role]/totals[role] if totals[role] else 0. for role in totals}
        ratio=prevalence['target']/prevalence['control'] if prevalence['control']>0 else 100. if prevalence['target']>0 else 0.
        rows.append({**{c:concept[c] for c in keys},'OCCURRENCE':number,'TARGET_SUBJECT_COUNT':counts['target'],'CONTROL_SUBJECT_COUNT':counts['control'],'TARGET_SUBJECT_PREVALENCE':prevalence['target'],'CONTROL_SUBJECT_PREVALENCE':prevalence['control'],'PREVALENCE_DIFFERENCE_RATIO':ratio})
    out=pd.DataFrame(rows,columns=keys+['OCCURRENCE','TARGET_SUBJECT_COUNT','CONTROL_SUBJECT_COUNT','TARGET_SUBJECT_PREVALENCE','CONTROL_SUBJECT_PREVALENCE','PREVALENCE_DIFFERENCE_RATIO'])
    out['OCCURRENCE']=pd.array(out.OCCURRENCE,dtype='Int64');return out


def reference_features(patients,initial,features,mode='all',include_ordinals=True,occurrence_features=None,canonical_patients=None):
    mode=occurrences.normalize_occurrence(mode);out=occurrences.occurrence_columns(features,mode)
    if mode=='all' and include_ordinals:out=processing.create_ordinal_concepts(patients,out,occurrence_features)
    metrics=reference_metrics(patients,initial,out)
    for column in ('TARGET_SUBJECT_COUNT','CONTROL_SUBJECT_COUNT','TARGET_SUBJECT_PREVALENCE','CONTROL_SUBJECT_PREVALENCE','PREVALENCE_DIFFERENCE_RATIO'):out[column]=metrics[column].to_numpy()
    first_source=canonical_patients if canonical_patients is not None else patients if mode in ('all','first') else None
    first=reference_project(first_source,'first') if first_source is not None else None
    medians=[];first_medians=[];projections={}
    for row in out.to_dict('records'):
        number=occurrences.row_occurrence(row)
        if number not in projections:
            already='OCCURRENCE' in patients and not patients.empty and patients.OCCURRENCE.eq(number).fillna(False).all()
            projections[number]=patients if number is None or already else reference_project(patients,number)
        target=projections[number].loc[projections[number].COHORT_DEFINITION_ID.astype(str).eq('target')]
        values=[v for recorded in matching(target,row).TIME_TO_EVENT for v in occurrences.event_times(recorded)]
        medians.append(float(np.median(values)) if values else np.nan)
        target=first.loc[first.COHORT_DEFINITION_ID.astype(str).eq('target')] if first is not None else None
        values=[v for recorded in matching(target,row).TIME_TO_EVENT for v in occurrences.event_times(recorded)] if target is not None else []
        first_medians.append(float(np.median(values)) if values else np.nan)
    out['MEDIAN_TIME_TO_EVENT']=medians;out['MEDIAN_FIRST_OCCURRENCE']=first_medians
    return occurrences.occurrence_columns(out)


def fixture(seed=0, size=48):
    rng=np.random.default_rng(seed)
    rows=[]
    for n in range(size):
        rows.append(dict(PERSON_ID=n//2,COHORT_DEFINITION_ID='target' if n%2 else 'control',
            CONCEPT_ID=np.int32(100+n%4),CONCEPT_NAME='Concept '+str(n%4),HERITAGE=('condition','visit')[n%2],
            ABSTRACTION_LEVEL=np.int32(n%3-1),PREVALENCE=(1,0,'1','bad',None)[n%5],
            TIME_TO_EVENT=[float(v) for v in rng.integers(-3,6,size=n%5)]))
    frame=pd.DataFrame(rows);frame.CONCEPT_ID=frame.CONCEPT_ID.astype('int32');frame.ABSTRACTION_LEVEL=frame.ABSTRACTION_LEVEL.astype('int32')
    return frame


class PatientProcessingEquivalenceTests(unittest.TestCase):
    def test_empty_legacy_tables_without_timing_keep_empty_result(self):
        raw=pd.DataFrame(columns=['PERSON_ID','COHORT_DEFINITION_ID','CONCEPT_ID'])
        initial=pd.DataFrame(columns=['SUBJECT_ID','COHORT_DEFINITION_ID'])
        features=pd.DataFrame(columns=['CONCEPT_ID','CONCEPT_NAME'])
        for mode in ('all','first',2):
            for canonical in (None,raw):
                with self.subTest(mode=mode,canonical=canonical is not None):
                    pd.testing.assert_frame_equal(
                        processing.patient_feature_rows(raw,initial,features,mode,canonical_patients=canonical),
                        reference_features(raw,initial,features,mode,canonical_patients=canonical),check_exact=True)

    def test_invalid_nonempty_timing_sources_still_raise_with_empty_or_nonempty_features(self):
        valid=fixture().iloc[:1].copy()
        invalid=valid.drop(columns='TIME_TO_EVENT')
        initial=pd.DataFrame({'SUBJECT_ID':[0],'COHORT_DEFINITION_ID':['target']})
        features=valid[['CONCEPT_ID','CONCEPT_NAME','HERITAGE','ABSTRACTION_LEVEL']]
        for patients,concepts,canonical in (
            (valid.iloc[:0],features.iloc[:0],invalid),
            (invalid,features,valid),
        ):
            messages=[]
            for implementation in (reference_features,processing.patient_feature_rows):
                with self.assertRaises(AttributeError) as raised:
                    implementation(patients,initial,concepts,2,canonical_patients=canonical)
                messages.append(str(raised.exception))
            self.assertEqual(messages[0],messages[1])

    def test_unique_records_all_modes_preserve_values_dtypes_order_and_input(self):
        for seed in range(5):
            raw=fixture(seed);raw.index=pd.Index(np.arange(len(raw))*3+7,name='original')
            raw['numeric_object']=pd.Series([n for n in range(len(raw))],index=raw.index,dtype=object)
            before=copy.deepcopy(raw)
            for mode in ('all','first',*range(2,11)):
                with self.subTest(seed=seed,mode=mode):pd.testing.assert_frame_equal(occurrences.project_occurrences(raw,mode),reference_project(raw,mode),check_exact=True)
            pd.testing.assert_frame_equal(raw,before,check_exact=True)

    def test_duplicate_raw_keys_nulls_mixed_ids_and_extensions_keep_grouped_semantics(self):
        for seed in range(5):
            raw=fixture(seed)
            raw['PERSON_ID']=raw.PERSON_ID.astype(object);raw.loc[0,'PERSON_ID']=0;raw.loc[1,'PERSON_ID']='0'
            raw['CONCEPT_ID']=raw.CONCEPT_ID.astype(object);raw.loc[2,'CONCEPT_ID']=None;raw.loc[3,'CONCEPT_ID']='nan';raw.loc[4,'HERITAGE']=None
            extra=raw.iloc[:12].copy();extra['TIME_TO_EVENT']=[[1,4,9]]*len(extra);extra['PREVALENCE']=1
            raw=pd.concat([raw,extra],ignore_index=True);raw['nullable']=pd.array(range(len(raw)),dtype='Int64')
            for mode in ('all','first',2,3,10):
                with self.subTest(seed=seed,mode=mode):pd.testing.assert_frame_equal(occurrences.project_occurrences(raw,mode),reference_project(raw,mode),check_exact=True)

    def test_ancillary_temporal_units_keep_legacy_constructor_dtypes(self):
        raw=fixture()
        raw['event_date']=pd.date_range('2020-01-01',periods=len(raw)).astype('datetime64[ms]')
        raw['elapsed']=pd.to_timedelta(range(len(raw)),unit='D').astype('timedelta64[ms]')
        for mode in ('first',2,10):
            pd.testing.assert_frame_equal(occurrences.project_occurrences(raw,mode),reference_project(raw,mode),check_exact=True)

    def test_raw_numeric_and_string_patient_groups_stay_distinct_until_counting(self):
        raw=fixture().iloc[:2].copy()
        raw['PERSON_ID']=pd.Series([0,'0'],dtype=object);raw['COHORT_DEFINITION_ID']='target'
        raw['CONCEPT_ID']=np.int32(100);raw['HERITAGE']='condition';raw['ABSTRACTION_LEVEL']=np.int32(-1)
        raw['TIME_TO_EVENT']=[[0],[3]];raw['PREVALENCE']=1
        first=occurrences.project_occurrences(raw,'first');second=occurrences.project_occurrences(raw,2)
        pd.testing.assert_frame_equal(first,reference_project(raw,'first'),check_exact=True)
        pd.testing.assert_frame_equal(second,reference_project(raw,2),check_exact=True)
        self.assertEqual(len(first),2);self.assertTrue(second.empty)
        initial=pd.DataFrame({'SUBJECT_ID':[0,'0'],'COHORT_DEFINITION_ID':'target'})
        concepts=raw[['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE']].iloc[:1]
        metrics=processing.calculate_concept_metrics_from_patients(raw,initial,concepts)
        self.assertEqual(metrics.TARGET_SUBJECT_COUNT.tolist(),[1])
        self.assertEqual(metrics.TARGET_SUBJECT_PREVALENCE.tolist(),[1.])

    def test_shared_person_ids_keep_roles_domain_level_and_full_denominators(self):
        raw=pd.DataFrame({'PERSON_ID':['same']*4,'COHORT_DEFINITION_ID':['target','control','target','target'],
            'CONCEPT_ID':[100]*4,'CONCEPT_NAME':['condition','condition','visit','abstract'],
            'HERITAGE':['condition','condition','visit','condition'],'ABSTRACTION_LEVEL':[-1,-1,-1,1],
            'PREVALENCE':[1]*4,'TIME_TO_EVENT':[[1,4],[100,200],[7],[-50,-20]]})
        initial=pd.DataFrame({'SUBJECT_ID':['same','absent-target','same','absent-control'],
            'COHORT_DEFINITION_ID':['target','target','control','control']})
        features=raw[['CONCEPT_ID','CONCEPT_NAME','HERITAGE','ABSTRACTION_LEVEL']].drop_duplicates()
        selected=occurrences.project_occurrences(raw,2)
        out=processing.patient_feature_rows(selected,initial,features,2,canonical_patients=raw)
        pd.testing.assert_frame_equal(out,reference_features(selected,initial,features,2,canonical_patients=raw),check_exact=True)
        direct=out.loc[out.HERITAGE.eq('condition')&out.ABSTRACTION_LEVEL.eq(-1)].iloc[0]
        self.assertEqual(direct.TARGET_SUBJECT_COUNT,1);self.assertEqual(direct.CONTROL_SUBJECT_COUNT,1)
        self.assertEqual(direct.TARGET_SUBJECT_PREVALENCE,.5);self.assertEqual(direct.CONTROL_SUBJECT_PREVALENCE,.5)
        self.assertEqual(direct.MEDIAN_TIME_TO_EVENT,4)
        self.assertEqual(out.loc[out.ABSTRACTION_LEVEL.eq(1),'MEDIAN_TIME_TO_EVENT'].tolist(),[-20.])

    def test_feature_pipeline_all_modes_matches_slow_full_scope_reference(self):
        raw=fixture(10);initial=pd.DataFrame({'SUBJECT_ID':list(range(30))*2,'COHORT_DEFINITION_ID':['target']*30+['control']*30})
        features=raw[['CONCEPT_ID','CONCEPT_NAME','ABSTRACTION_LEVEL','HERITAGE']].drop_duplicates().reset_index(drop=True)
        features['CHI2Y']=True;features['CHI2Y_P_VALUE']=.001;features['LOGITTEST']=False;features['LOGITTEST_P_VALUE']=.5
        before=copy.deepcopy(raw)
        for mode in ('all','first',*range(2,11)):
            selected=reference_project(raw,mode)
            with self.subTest(mode=mode):pd.testing.assert_frame_equal(processing.patient_feature_rows(selected,initial,features,mode,canonical_patients=raw),reference_features(selected,initial,features,mode,canonical_patients=raw),check_exact=True)
        pd.testing.assert_frame_equal(raw,before,check_exact=True)

    def test_null_literal_keys_original_ids_and_patient_role_denominators(self):
        raw=fixture();raw['CONCEPT_ID']=raw.CONCEPT_ID.astype(object)
        raw.loc[0,'CONCEPT_ID']=None;raw.loc[1,'CONCEPT_ID']=np.nan;raw.loc[2,'CONCEPT_ID']='nan';raw.loc[3,'CONCEPT_ID']=''
        concepts=pd.DataFrame({'CONCEPT_ID':[None,np.nan,'nan','',999],'ORIGINAL_CONCEPT_ID':[None,np.nan,'nan','',100]})
        initial=pd.DataFrame({'SUBJECT_ID':[0,'0',*range(1,30)]*2,'COHORT_DEFINITION_ID':['target']*31+['control']*31})
        pd.testing.assert_frame_equal(processing.calculate_concept_metrics_from_patients(raw,initial,concepts),reference_metrics(raw,initial,concepts),check_exact=True)

    def test_legacy_partial_keys_and_empty_high_rank_keep_values_and_dtypes(self):
        raw=fixture();initial=pd.DataFrame({'SUBJECT_ID':range(30),'COHORT_DEFINITION_ID':'target'})
        for columns in (['CONCEPT_ID'],[]):
            concepts=raw[columns].drop_duplicates() if columns else pd.DataFrame({'CONCEPT_NAME':['unspecified']})
            pd.testing.assert_frame_equal(processing.calculate_concept_metrics_from_patients(raw,initial,concepts),reference_metrics(raw,initial,concepts),check_exact=True)
        empty=raw.iloc[:1].copy();empty['TIME_TO_EVENT']=[[]]
        pd.testing.assert_frame_equal(occurrences.project_occurrences(empty,10),reference_project(empty,10),check_exact=True)
        for dropped in (['HERITAGE','ABSTRACTION_LEVEL'],['PREVALENCE']):
            partial=raw.drop(columns=dropped)
            for mode in ('first',2):
                pd.testing.assert_frame_equal(occurrences.project_occurrences(partial,mode),reference_project(partial,mode),check_exact=True)

    def test_projections_are_shared_within_call_but_never_cached_across_changes(self):
        raw=fixture();raw['PREVALENCE']=1
        features=raw[['CONCEPT_ID','CONCEPT_NAME','ABSTRACTION_LEVEL','HERITAGE']].drop_duplicates()
        initial=pd.DataFrame({'SUBJECT_ID':range(30),'COHORT_DEFINITION_ID':'target'})
        seen=[];project=occurrences.project_occurrences
        def tracked(data,mode):seen.append(occurrences.occurrence_number(mode));return project(data,mode)
        with patch.object(occurrences,'project_occurrences',side_effect=tracked):processing.patient_feature_rows(raw,initial,features,canonical_patients=raw)
        self.assertTrue(all(n==1 for n in Counter(seen).values()))  # Batched statistics need no projected frame.
        old=processing.patient_feature_rows(raw,initial,features,include_ordinals=False)
        changed=raw.copy();changed['PREVALENCE']=0;changed['TIME_TO_EVENT']=[[999]]*len(changed)
        new=processing.patient_feature_rows(changed,initial,features,include_ordinals=False)
        self.assertTrue(new.TARGET_SUBJECT_COUNT.eq(0).all());self.assertFalse(old.MEDIAN_TIME_TO_EVENT.equals(new.MEDIAN_TIME_TO_EVENT))


if __name__=='__main__':unittest.main()
